;;; copy.cl -- copy one descriptor to another, as GNU cat does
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

;;; The plain path: no options, so the bytes only have to get from one
;;; descriptor to the other.  Four mechanisms:
;;;
;;;   1. copy_file_range(2) when both ends are regular files: the kernel
;;;      copies (or on some file systems just links) the data and it is
;;;      never visible to the process.
;;;
;;;   2. splice(2) through a pipe of our own when copy_file_range failed
;;;      between two regular files (e.g. EXDEV across file systems) or
;;;      from a regular file into a pipe, as GNU cat does; directly when
;;;      the input is a pipe.
;;;
;;;   3. sendfile(2) when the input is a regular file and the output is
;;;      neither a regular file nor a pipe (/dev/null, a socket), with
;;;      our own pipe after it.
;;;
;;;   4. read(2)/write(2) through a buffer.
;;;
;;; Each faster path hands over to the next one when it fails, whatever
;;; the reason: copy_file_range, sendfile and splice update the
;;; descriptors' offsets just as read and write do, so the read/write
;;; loop can simply continue where they stopped, and it reports the real
;;; error (and tells a read error from a write error) if there is one.

;;; Code:

(in-package #:conslib.io)

(declaim (optimize (speed 3) (safety 1)))

;;; Aligned buffers
;;;
;;; Every buffer carries 64 bytes of slack in front (the chunk reader
;;; puts look-behind bytes there) and 192 behind (the kernels do 64-byte
;;; vector stores that may run past the logical end).  MAKE-BUFFER
;;; returns the address of the first *usable* byte.

(defconstant +buffer-front-slack+ 64)
(defconstant +buffer-back-slack+ 192)

(defun make-buffer (size)
  "Allocate SIZE usable bytes, 64-byte aligned.  Release with FREE-BUFFER."
  (declare (type fixnum size))
  ;; The buffer is raw aligned memory.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((total
          (logandc2 (+ size +buffer-front-slack+ +buffer-back-slack+ 63) 63))
         (raw (%aligned-alloc 64 total)))
    (when (zerop (sb-sys:sap-int raw))
      (error "out of memory allocating a ~d byte buffer" size))
    (sb-sys:sap+ raw +buffer-front-slack+)))

(defun free-buffer (sap)
  "Release the buffer at SAP; a null SAP, never allocated, is ignored."
  (unless (zerop (sb-sys:sap-int sap))
    (%free (sb-sys:sap+ sap (- +buffer-front-slack+)))))



;;; The copy

(defconstant +copy-buffer-size+ (* 256 1024))
(defconstant +transfer-size+ (ash 1 30)
  "Bytes per direct splice call; the kernel caps each call to what the
   pipe and input can accept.")
(defconstant +pipe-size+ (* 1024 1024)
  "Target pipe capacity (matches Linux's default pipe-max-size).")
(defconstant +copy-range-max+ (ash 1 30)
  "Bytes per copy_file_range/sendfile call; a large one lets the file
   system do the work in one piece (cat.c passes nearly SSIZE_MAX).")
(defconstant +splice-min-size+ 32768
  "cat.c: below this size splice has no advantage (and a pipe costs).")

(declaim (inline %sendfile))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("sendfile" %sendfile) sb-alien:long
    (out-fd sb-alien:int)
    (in-fd sb-alien:int)
    (offset sb-sys:system-area-pointer)
    (count sb-alien:unsigned-long)))

;;; What the inputs of one run share: a pipe of our own, kept from one input
;;; to the next as cat.c does, and a buffer.  Neither is made before it is
;;; needed.

(defstruct (shared (:copier nil))
  (rd -1 :type fixnum)
  (wr -1 :type fixnum)
  (chunk 0 :type fixnum)
  (left most-positive-fixnum :type fixnum) ; bytes still to be copied
  (buffer nil))

(defvar *shared* nil
  "What the inputs of the current run share, or NIL outside a run.")

(defun %copy-buffer ()
  "The run's buffer of +COPY-BUFFER-SIZE+ bytes."
  ;; The address comes back boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (shared-buffer *shared*)
      (setf (shared-buffer *shared*) (make-buffer +copy-buffer-size+))))

(defun %read-write-loop (in out buf size limit exactp before)
  "Read from IN into BUF (up to SIZE bytes per call, LIMIT in all) and write to
OUT.  BEFORE, if given, is called before the first byte is written.  With EXACTP
it is an error for the input to end before LIMIT bytes.

Returns the number of bytes copied, then NIL, or :READ or :WRITE and the errno."
  (declare (type fixnum in out size limit)
           (type sb-sys:system-area-pointer buf)
           (type (or null function) before)
           (optimize (speed 3) (safety 1)))
  (loop with total of-type fixnum = 0
        while (< total limit)
        for n of-type fixnum = (%read in buf (min (- limit total) size))
        do (cond ((> n 0)
                  (when (and before (zerop total))
                    (funcall before))
                  (let ((e (full-write out buf n)))
                    (when e (return (values total :write e))))
                  (setf total (the fixnum (+ total n))))
                 ((= n 0)
                  (return (if exactp
                              (values total :read sb-posix:eio)
                              (values total nil nil))))
                 (t
                  (let ((e (errno)))
                    (unless (= e sb-posix:eintr)
                      (return (values total :read e))))))
        finally (return (values total nil nil))))

(defun copy-read-write (in out buf size limit)
  "Plain read/write loop of at most LIMIT bytes.  Returns NIL when done or at end
of input, or the values :READ / :WRITE and the errno of the failing call."
  (declare (type fixnum in out size limit)
           (type sb-sys:system-area-pointer buf)
           (optimize (speed 3) (safety 1)))
  (multiple-value-bind (total kind errno)
      (%read-write-loop in out buf size limit nil nil)
    (declare (ignore total))
    (values kind errno)))

(defconstant +available-buffer-size+ (* 64 1024))

(defun copy-available (in out limit &optional before)
  "Copy what can be read from IN to OUT now, at most LIMIT bytes.
BEFORE, if given, is called before the first byte is written.  An IN that does
not block and has nothing more to give is not an error.

Returns the number of bytes copied, then NIL, or :READ or :WRITE and the errno."
  (declare (type fixnum in out limit)
           (type (or null function) before))
  ;; The buffer address and the errno are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (alloc-pages +available-buffer-size+)))
    (unwind-protect
         (multiple-value-bind (total kind errno)
             (%read-write-loop in out buf +available-buffer-size+ limit
                               nil before)
           (if (and (eq kind :read) (eql errno sb-posix:eagain))
               (values total nil nil)
               (values total kind errno)))
      (%free buf))))

(declaim (inline %want))
(defun %want (most)
  "Return how many bytes to ask for in one call, which is at most MOST."
  (declare (type fixnum most))
  (min most (shared-left *shared*)))

(declaim (inline %took))
(defun %took (n)
  "Count the N bytes read from the input and return true if that was the last."
  (declare (type fixnum n))
  (zerop (decf (shared-left *shared*) n)))

(defmacro %copy-syscall-loop ((no-sap) &body call)
  "Repeat CALL until EOF (:DONE), fatal write error ((VALUES :ERROR :WRITE E)),
   fallback (:FALLBACK), or a 0-byte answer on the very first call (:FALLBACK so
   read(2) can decide on files that do not report their size, such as procfs)."
  `(let ((,no-sap (null-sap)))
     (loop with progress = nil
           for r of-type fixnum = (progn ,@call) do
             (cond ((> r 0)
                    (setf progress t)
                    (when (%took r) (return :done)))
                   ((= r 0) (return (if progress :done :fallback)))
                   (t (let ((e (errno)))
                        (cond ((= e sb-posix:eintr))
                              ((or (= e sb-posix:epipe)
                                   (= e sb-posix:enospc)
                                   (= e sb-posix:efbig))
                               (return (values :error :write e)))
                              (t (return :fallback)))))))))

(defun copy-with-copy-file-range (in out)
  "Returns :DONE when the whole input was copied, :FALLBACK, or
   (VALUES :ERROR :WRITE ERRNO) on fatal write errors."
  (declare (type fixnum in out))
  (%copy-syscall-loop (no-sap)
    (%copy-file-range in no-sap out no-sap (%want +copy-range-max+) 0)))

(defun copy-with-sendfile (in out)
  "Copy regular input IN to OUT with sendfile(2).  Returns :DONE when
   the whole input was copied, :FALLBACK, or (VALUES :ERROR :WRITE ERRNO)."
  (declare (type fixnum in out))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%copy-syscall-loop (no-sap)
    (%sendfile out in no-sap (%want +copy-range-max+))))

(defun splice-direct (in out)
  "Splice IN to OUT, one of which is a pipe.  Returns :DONE, :FALLBACK, or
   (VALUES :ERROR :WRITE ERRNO)."
  (declare (type fixnum in out))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%copy-syscall-loop (no-sap)
    (%splice in no-sap out no-sap (%want +transfer-size+) 0)))

(defun drain-pipe (rd out n)
  "Copy N bytes from the pipe RD to OUT with read/write.  Returns NIL on
   success, or (VALUES :READ/:WRITE ERRNO) on failure."
  (declare (type fixnum rd out n))
  ;; Descriptors, buffers and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (total kind errno)
      (%read-write-loop rd out (%copy-buffer) +copy-buffer-size+ n t nil)
    (declare (ignore total))
    (values kind errno)))

(defun empty-pipe (rd out n)
  "Move the N bytes in the pipe RD to OUT with splice, or with read/write
   once splice fails.  Returns :OK, :FALLBACK (splice failed, the bytes
   went across anyway), or the values :ERROR, :READ/:WRITE and an errno."
  (declare (type fixnum rd out n))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with no-sap = (null-sap)
        while (> n 0)
        do (let ((m (%splice rd no-sap out no-sap n 0)))
             (declare (type fixnum m))
             (cond ((> m 0) (decf n m))
                   ((and (< m 0) (= (errno) sb-posix:eintr)))
                   (t (multiple-value-bind (kind err)
                          (drain-pipe rd out n)
                        (return (if kind
                                    (values :error kind err)
                                    :fallback))))))
        finally (return :ok)))

(defun %open-shared-pipe (p)
  "Open and enlarge the pipe of P unless it is open; false if there is none."
  (declare (type shared p))
  ;; The descriptors come back boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (>= (shared-rd p) 0)
      (handler-case
          (multiple-value-bind (rd wr) (sb-posix:pipe)
            (setf (shared-rd p) rd
                  (shared-wr p) wr
                  (shared-chunk p) (grow-pipe wr +pipe-size+))
            t)
        (sb-posix:syscall-error () nil))))

(defun %close-shared-pipe (p)
  "Close the pipe of P if it is open."
  (declare (type shared p))
  ;; The descriptors go to the syscall wrapper boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rd (shared-rd p))
        (wr (shared-wr p)))
    (when (>= rd 0)
      ;; Forget them first, so that nothing closes them a second time.
      (setf (shared-rd p) -1
            (shared-wr p) -1)
      ;; Nothing is lost if closing one of them fails.
      (ignore-errors (sb-posix:close rd))
      (ignore-errors (sb-posix:close wr)))))

(defun %release-shared (p)
  "Release what P holds."
  (declare (type shared p))
  ;; The buffer address is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%close-shared-pipe p)
  (when (shared-buffer p)
    (free-buffer (shared-buffer p))
    (setf (shared-buffer p) nil)))

(defmacro with-shared (&body body)
  "Run BODY with one pipe and one buffer for all of it, released afterwards."
  `(let ((*shared* (make-shared)))
     (unwind-protect (progn ,@body)
       (%release-shared *shared*))))

(defmacro ensuring-shared (&body body)
  "Run BODY within the current run, or within one of its own."
  `(flet ((body () ,@body))
     (declare (dynamic-extent #'body))
     (if *shared*
         (body)
         (with-shared (body)))))

(defun %splice-rounds (in p out)
  "Move IN to OUT through the open pipe of P.  Returns what SPLICE-THROUGH-PIPE
does, and a fourth value that is true if the pipe was left empty."
  (declare (type fixnum in out)
           (type shared p))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with no-sap = (null-sap)
        with rd = (shared-rd p)
        with wr = (shared-wr p)
        with chunk = (shared-chunk p)
        with progress = nil
        for r of-type fixnum = (%splice in no-sap wr no-sap (%want chunk) 0)
        do (cond ((> r 0)
                  (setf progress t)
                  (let ((last (%took r)))
                    (multiple-value-bind (state kind errno)
                        (empty-pipe rd out r)
                      (unless (eq state :ok)
                        ;; :FALLBACK means DRAIN-PIPE already emptied the pipe.
                        (return (values state kind errno
                                        (eq state :fallback))))
                      (when last
                        (return (values :done nil nil t))))))
                 ((= r 0)
                  (return (values (if progress :done :fallback) nil nil t)))
                 ((= (errno) sb-posix:eintr))
                 (t (return (values :fallback nil nil t))))))

(defun splice-through-pipe (in out)
  "Splice IN to OUT through a pipe of our own.
   Returns :DONE, :FALLBACK, or the values :ERROR, :READ/:WRITE and an errno."
  (declare (type fixnum in out))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ensuring-shared
    (let ((p *shared*)
          (empty nil))
      (if (%open-shared-pipe p)
          (unwind-protect
               (multiple-value-bind (state kind errno left-empty)
                   (%splice-rounds in p out)
                 (setf empty left-empty)
                 (values state kind errno))
            ;; A pipe with bytes left in it cannot serve the next input.
            (unless empty
              (%close-shared-pipe p)))
          :fallback))))

(defun copy-with-splice (in out via-pipe)
  "Move the input to OUT with splice(2).  With VIA-PIPE the data goes
   through a temporary pipe; without it one end must be a pipe.  Returns :DONE,
   :FALLBACK, or the values :ERROR, :READ/:WRITE and an errno (for a failure
   that happened while draining the temporary pipe)."
  (if via-pipe
      (splice-through-pipe in out)
      (splice-direct in out)))

(defun copy-descriptor (in out limit)
  "Copy at most LIMIT bytes from IN to OUT, whatever kind of files they are.
Returns NIL, or :READ or :WRITE and the errno."
  (declare (type fixnum in out limit))
  ;; A closed descriptor has no mode, and reading it then reports the error.
  (copy-plain in out (or (fd-mode in) 0) (or (fd-mode out) 0) nil limit))

(defun copy-plain (in out in-mode out-mode
                   &optional (in-size nil) (limit most-positive-fixnum))
  "Copy from descriptor IN to OUT using the best mechanism available.

IN-MODE and OUT-MODE are the st_mode values.
IN-SIZE is the size of the input if it is known.
LIMIT   is the most bytes to copy.

Returns NIL on success or :READ / :WRITE and an errno."
  (declare (type fixnum in out limit))
  ;; Descriptors, buffers and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ensuring-shared
    (let ((in-reg (sb-posix:s-isreg in-mode))
          (out-reg (sb-posix:s-isreg out-mode))
          (in-fifo (sb-posix:s-isfifo in-mode))
          (out-fifo (sb-posix:s-isfifo out-mode))
          ;; A pipe of our own costs more than it saves on a small input.
          (big (> (min limit (or in-size limit)) +splice-min-size+)))
      (setf (shared-left *shared*) limit)
      (macrolet ((try-copy (form)
                   `(multiple-value-bind (state kind errno)
                        ,form
                      (case state
                        (:done (return-from copy-plain nil))
                        (:error (return-from copy-plain
                                  (values kind errno)))))))
        (when (and in-reg out-reg)
          (try-copy (copy-with-copy-file-range in out))
          (when big
            (try-copy (copy-with-splice in out t)))
          (return-from copy-plain
            (copy-read-write in out (%copy-buffer) +copy-buffer-size+
                             (shared-left *shared*))))
        (when (or in-fifo out-fifo)
          (try-copy (copy-with-splice in out nil)))
        (when (and in-reg (not out-fifo) big)
          (try-copy (copy-with-sendfile in out))
          (try-copy (copy-with-splice in out t)))
        (copy-read-write in out (%copy-buffer) +copy-buffer-size+
                         (shared-left *shared*))))))

;;; copy.cl ends here
