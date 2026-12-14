;;; pool.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Persistent worker thread pool and 64-byte-aligned scratch buffer cache
;;; shared across consutils utilities and programmatic Lisp callers.
;;;
;;; Callers acquire a `lease` of currently idle persistent workers (lazily
;;; spawned up to *MAX-POOL-WORKERS*). Foreign scratch buffers attached to
;;; checked-out workers are allocated lazily and reused across invocations
;;; without per-file thread creation or foreign malloc/free overhead.
;;;
;;; Nested or concurrent calls never deadlock: if fewer idle workers are
;;; available than requested, `checkout-workers` returns whatever is free and
;;; `run-parallel` executes across (1 + available) slots using the caller
;;; thread as worker 0.

;;; Code:

(in-package #:consutils.pool)

(declaim (optimize (speed 3) (safety 1)))


;;; Low-level foreign memory & CPU detection


(declaim (inline %round-up-64))
(defun %round-up-64 (n)
  (declare (type fixnum n))
  (the fixnum (logand (+ n 63) (lognot 63))))

(defun ncpus ()
  "Return the number of online processors (>= 1)."
  (online-processors))

(defvar *max-pool-workers* nil
  "Optional hard cap on background threads in the shared pool.
When NIL, defaults to (MAX 16 (* 2 (NCPUS))).")

(defun %pool-limit ()
  (or *max-pool-workers* (max 16 (* 2 (ncpus)))))


;;; Scratch buffer holder (reusable 64-byte aligned foreign allocation)

;; A SAP slot is boxed when read or written through its accessors.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defstruct (scratch (:copier nil))
  (raw (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
  (sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
  (cap 0 :type fixnum)
  (pad-before 0 :type fixnum))
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

(defun %ensure-scratch (sc body-size pad-before pad-after)
  "Ensure SC holds at least (+ (MAX 64 PAD-BEFORE) BODY-SIZE PAD-AFTER) bytes
aligned to 64 bytes, returning SC-SAP."
  (declare (type scratch sc) (type fixnum body-size pad-before pad-after)
           ;; The SAP slots of SC are boxed.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (<= body-size 0)
    (return-from %ensure-scratch (scratch-sap sc)))
  ;; Always keep at least 64 bytes of pre-padding so callers with smaller
  ;; lookbehind don't force a realloc later for wc/cat (64-byte lookbehind).
  ;; Rounded up, so that the SAP after it is aligned as well.
  (let* ((want-pre (%round-up-64 (max 64 pad-before)))
         (want-post (max 64 pad-after))
         (want-body body-size)
         (need-total (%round-up-64 (+ want-pre want-body want-post))))
    (declare (type fixnum want-pre want-post want-body need-total))
    (unless (and (not (sb-sys:sap= (scratch-raw sc) (sb-sys:int-sap 0)))
                 (>= (scratch-pad-before sc) want-pre)
                 (>= (- (scratch-cap sc) (scratch-pad-before sc))
                     (+ want-body want-post)))
      (unless (sb-sys:sap= (scratch-raw sc) (sb-sys:int-sap 0))
        (%free (scratch-raw sc)))
      (let ((raw (%aligned-alloc 64 need-total)))
        (when (sb-sys:sap= raw (sb-sys:int-sap 0))
          (setf (scratch-raw sc) (sb-sys:int-sap 0)
                (scratch-sap sc) (sb-sys:int-sap 0)
                (scratch-cap sc) 0
                (scratch-pad-before sc) 0)
          (error "consutils.pool: aligned_alloc(~d) failed" need-total))
        (setf (scratch-raw sc) raw
              (scratch-sap sc) (sb-sys:sap+ raw want-pre)
              (scratch-cap sc) need-total
              (scratch-pad-before sc) want-pre)))
    (scratch-sap sc)))

(defun %free-scratch (sc)
  (declare (type scratch sc)
           ;; The SAP slots of SC are boxed.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless (sb-sys:sap= (scratch-raw sc) (sb-sys:int-sap 0))
    (%free (scratch-raw sc))
    (setf (scratch-raw sc) (sb-sys:int-sap 0)
          (scratch-sap sc) (sb-sys:int-sap 0)
          (scratch-cap sc) 0
          (scratch-pad-before sc) 0)))


;;; Persistent worker threads & global pool

(defstruct (worker (:copier nil))
  (thread nil)
  (wake-sem (sb-thread:make-semaphore) :type sb-thread:semaphore)
  (done-sem nil :type (or null sb-thread:semaphore))
  (task nil :type (or null function))
  (err nil)
  (busy-p nil :type boolean)
  (stop-p nil :type boolean)
  (scratch (make-scratch) :type scratch))

(sb-ext:defglobal *pool-lock*
    (sb-thread:make-mutex :name "consutils-pool-lock"))
(sb-ext:defglobal *workers* nil)
(sb-ext:defglobal *caller-scratches* nil)
(declaim (type list *workers* *caller-scratches*))

(defun %run-task (w fn sap)
  "Call FN on SAP for worker W.  W is retired if the call neither returns nor
signals a condition it can keep, as the thread is then on its way out."
  (declare (type worker w) (type function fn)
           (type sb-sys:system-area-pointer sap))
  ;; The address is boxed for the call.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((done nil))
    (unwind-protect
         (progn
           (handler-case (funcall fn sap)
             (serious-condition (e)
               (setf (worker-err w) e)))
           (setf done t))
      (unless done
        (setf (worker-stop-p w) t)))))

(defun %free-worker-scratch (w)
  "Remove W from *WORKERS* under *POOL-LOCK* and free W's scratch buffer.
Only called by W's own thread upon exiting %WORKER-LOOP."
  (declare (type worker w))
  (sb-thread:with-mutex (*pool-lock*)
    (setf *workers* (delete w *workers*)))
  (%free-scratch (worker-scratch w)))

(defun %worker-loop (w)
  (declare (type worker w))
  (unwind-protect
       (loop
         (when (worker-stop-p w)
           (return))
         (sb-thread:wait-on-semaphore (worker-wake-sem w))
         (when (worker-stop-p w)
           (return))
         (let ((fn (worker-task w))
               (done (worker-done-sem w))
               (sap (scratch-sap (worker-scratch w))))
           (setf (worker-task w) nil
                 (worker-done-sem w) nil)
           (unwind-protect
                (when fn
                  (%run-task w fn sap))
             (when done
               (sb-thread:signal-semaphore done)))))
    (setf (worker-stop-p w) t)
    (%free-worker-scratch w)))

(defun %spawn-worker ()
  (let ((w (make-worker :busy-p t)))
    (setf (worker-thread w)
          (sb-thread:make-thread (lambda () (%worker-loop w))
                                 :name "consutils-worker"))
    w))


;;; Leases (per-job / per-round synchronization, concurrent-safe)

(defstruct (lease (:copier nil))
  (workers #() :type simple-vector)
  (count 0 :type fixnum)
  (caller-scratch nil :type (or null scratch))
  (done-sem (sb-thread:make-semaphore) :type sb-thread:semaphore)
  (dispatched 0 :type fixnum))

(declaim (inline lease-worker-count lease-worker-sap))
(defun lease-worker-count (lease)
  "Number of remote worker threads acquired in LEASE."
  (lease-count lease))

(defun lease-worker-sap (lease idx)
  "Foreign scratch SAP for leased worker IDX (0 <= IDX < LEASE-WORKER-COUNT)."
  (declare (type lease lease) (type fixnum idx))
  (scratch-sap (worker-scratch (svref (lease-workers lease) idx))))

(defun %lease-caller-sap (lease)
  "Foreign scratch SAP reserved for the calling thread in LEASE."
  (declare (type lease lease)
           ;; The SAP is boxed as the return value.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sc (lease-caller-scratch lease)))
    (if sc (scratch-sap sc) (sb-sys:int-sap 0))))

(defun %claim-workers (nremote)
  "Mark up to NREMOTE workers busy, spawning them as needed, and return them.
The caller holds *POOL-LOCK*."
  (declare (type fixnum nremote))
  ;; The pool limit is a number of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((acquired nil)
        (count 0))
    (declare (type fixnum count))
    (dolist (w *workers*)
      (when (>= count nremote)
        (return))
      (unless (or (worker-busy-p w) (worker-stop-p w))
        (setf (worker-busy-p w) t)
        (push w acquired)
        (incf count)))
    (loop with limit = (%pool-limit)
          with total fixnum = (length *workers*)
          while (and (< count nremote) (< total limit))
          do (let ((w (%spawn-worker)))
               (push w *workers*)
               (push w acquired)
               (incf count)
               (incf total)))
    (nreverse acquired)))

(defun %return-workers (workers scratch &optional still-running-p)
  "Give WORKERS and the caller's SCRATCH, if any, back to the pool.
If STILL-RUNNING-P is true or a worker already has STOP-P set, retire those
workers from *WORKERS* (their own threads free their scratch buffers on exit)
rather than marking them idle."
  (declare (type list workers))
  (sb-thread:with-mutex (*pool-lock*)
    (dolist (w workers)
      (cond
        ((or still-running-p (worker-stop-p w))
         (setf (worker-stop-p w) t
               *workers* (delete w *workers*))
         (unless still-running-p
           (setf (worker-err w) nil
                 (worker-task w) nil
                 (worker-done-sem w) nil
                 (worker-busy-p w) nil))
         (sb-thread:signal-semaphore (worker-wake-sem w)))
        (t
         (setf (worker-err w) nil
               (worker-task w) nil
               (worker-done-sem w) nil
               (worker-busy-p w) nil))))
    (when scratch
      (push scratch *caller-scratches*))))

(defun checkout-workers
    (nremote &key (buffer-size 0) (pad-before 64) (pad-after 64)
               caller-scratch-p)
  "Acquire up to NREMOTE idle persistent worker threads from the shared pool.
If BUFFER-SIZE > 0, ensures each leased worker's aligned scratch buffer holds
at least (+ (MAX 64 PAD-BEFORE) BUFFER-SIZE (MAX 64 PAD-AFTER)) bytes; when
CALLER-SCRATCH-P is true, also acquires a reusable scratch buffer for the
calling thread. Always pair with RELEASE-WORKERS inside UNWIND-PROTECT."
  (declare (type fixnum nremote buffer-size pad-before pad-after))
  (let ((acquired nil)
        (caller-sc nil)
        (done nil))
    (sb-thread:with-mutex (*pool-lock*)
      (when (and caller-scratch-p (> buffer-size 0))
        (setf caller-sc (or (pop *caller-scratches*) (make-scratch))))
      (setf acquired (%claim-workers nremote)))
    ;; Without a lease nobody else can give these back.
    (unwind-protect
         (progn
           (when (> buffer-size 0)
             (when caller-sc
               (%ensure-scratch caller-sc buffer-size pad-before pad-after))
             (dolist (w acquired)
               (%ensure-scratch (worker-scratch w) buffer-size pad-before
                                pad-after)))
           (let* ((count (length acquired))
                  (vector (make-array count :initial-contents acquired))
                  (lease (make-lease :workers vector :count count
                                     :caller-scratch caller-sc)))
             (setf done t)
             lease))
      (unless done
        (%return-workers acquired caller-sc)))))

(defun dispatch-worker (lease idx fn)
  "Schedule FN (lambda (buf-sap)) to run on leased worker IDX."
  (declare (type lease lease) (type fixnum idx) (type function fn))
  (let ((w (svref (lease-workers lease) idx)))
    (setf (worker-err w) nil
          (worker-task w) fn
          (worker-done-sem w) (lease-done-sem lease))
    (incf (lease-dispatched lease))
    (sb-thread:signal-semaphore (worker-wake-sem w))))

(defun wait-lease (lease)
  "Wait for all workers dispatched since the last WAIT-LEASE on LEASE.
Returns the first error signaled by any worker, or NIL."
  (declare (type lease lease))
  (let ((n (lease-dispatched lease))
        (sem (lease-done-sem lease))
        (first-err nil))
    ;; Counted one by one: a wait that is interrupted must not be repeated
    ;; for signals already taken.
    (dotimes (_ n)
      (sb-thread:wait-on-semaphore sem)
      (decf (lease-dispatched lease)))
    (let ((vec (lease-workers lease)))
      (dotimes (i (lease-count lease))
        (let* ((w (svref vec i))
               (e (worker-err w)))
          (when e
            (unless first-err (setf first-err e))
            (setf (worker-err w) nil)))))
    first-err))

(defun release-workers (lease)
  "Drain any still-in-flight dispatched tasks on LEASE and return its workers
and scratch buffers to the shared pool."
  (declare (type lease lease))
  (let ((workers (loop for i of-type fixnum below (lease-count lease)
                       collect (svref (lease-workers lease) i)))
        (caller-sc (lease-caller-scratch lease))
        (drained nil))
    (setf (lease-caller-scratch lease) nil
          (lease-count lease) 0)
    (unwind-protect
         (progn
           (when (> (lease-dispatched lease) 0)
             (handler-case (wait-lease lease)
               (error ()
                 (return-from release-workers nil))))
           (setf drained (zerop (lease-dispatched lease))))
      (%return-workers workers caller-sc (not drained)))))

(defun run-parallel
    (nthreads fn &key (buffer-size 0) (pad-before 64) (pad-after 64))
  "Execute FN across up to NTHREADS workers (caller executes TID 0; borrowed
pool workers execute TID 1..actual-1). FN is called with (TID ACTUAL-NTHREADS
BUF-SAP). Returns (VALUES ACTUAL-NTHREADS FIRST-WORKER-ERROR)."
  (declare (type fixnum nthreads buffer-size pad-before pad-after)
           (type function fn))
  (let* ((want-remote (max 0 (1- nthreads)))
         (lease (checkout-workers want-remote
                                  :buffer-size buffer-size
                                  :pad-before pad-before
                                  :pad-after pad-after
                                  :caller-scratch-p (> buffer-size 0))))
    (unwind-protect
         (let* ((k (lease-count lease))
                (actual (1+ k))
                (caller-err nil))
           (declare (type fixnum k actual))
           (dotimes (i k)
             (let ((tid (1+ i)))
               (dispatch-worker lease i
                                (lambda (sap)
                                  (funcall fn tid actual sap)))))
           (handler-case
               (funcall fn 0 actual (%lease-caller-sap lease))
             (serious-condition (e)
               (setf caller-err e)))
           (let ((remote-err (wait-lease lease)))
             (values actual (or caller-err remote-err))))
      (release-workers lease))))

(defun prewarm (nremote &key (buffer-size 0) (pad-before 64) (pad-after 64))
  "Pre-spawn up to NREMOTE persistent workers (and optionally pre-size their
scratch buffers plus one caller scratch buffer)."
  (declare (type fixnum nremote buffer-size pad-before pad-after))
  (let ((lease (checkout-workers nremote
                                 :buffer-size buffer-size
                                 :pad-before pad-before
                                 :pad-after pad-after
                                 :caller-scratch-p (> buffer-size 0))))
    (release-workers lease)
    t))

(defun shutdown-pool ()
  "Stop all idle/persistent worker threads in the shared pool and free all
cached foreign scratch buffers. Safe to call repeatedly and registered on
SB-EXT:*SAVE-HOOKS*."
  (let ((to-join nil)
        (scratches nil))
    (sb-thread:with-mutex (*pool-lock*)
      (setf to-join *workers*
            *workers* nil
            scratches *caller-scratches*
            *caller-scratches* nil)
      (dolist (w to-join)
        (setf (worker-stop-p w) t)
        (sb-thread:signal-semaphore (worker-wake-sem w))))
    (dolist (w to-join)
      (when (worker-thread w)
        (ignore-errors (sb-thread:join-thread (worker-thread w) :default nil))))
    (dolist (sc scratches)
      (%free-scratch sc))
    t))

(defun pool-stats ()
  "Return (VALUES LIVE-WORKERS BUSY-WORKERS CALLER-SCRATCHES) for diagnostics."
  (sb-thread:with-mutex (*pool-lock*)
    (values (length *workers*)
            (count-if #'worker-busy-p *workers*)
            (length *caller-scratches*))))

(pushnew #'shutdown-pool sb-ext:*save-hooks*)

;;; pool.cl ends here
