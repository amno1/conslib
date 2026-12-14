;;; utmp.cl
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

;;; Linux utmp(5) parser shared by pinky, uptime, users and who. Handles the
;;; 384-byte record layout produced by glibc on x86-64/aarch64
;;; (__WORDSIZE_TIME64_COMPAT32):

;;;   offset  size  field
;;;     0       2   ut_type   (short)
;;;     2       2   padding
;;;     4       4   ut_pid    (int32)
;;;     8      32   ut_line   (char[32])
;;;    40       4   ut_id     (char[4])
;;;    44      32   ut_user   (char[32])
;;;    76     256   ut_host   (char[256])
;;;   332       2   ut_exit.e_termination (short)
;;;   334       2   ut_exit.e_exit        (short)
;;;   336       4   ut_session (int32)
;;;   340       4   ut_tv.tv_sec  (int32)
;;;   344       4   ut_tv.tv_usec (int32)
;;;   348      16   ut_addr_v6[4] (int32[4])
;;;   364      20   __glibc_reserved
;;;   ---
;;;   384 total

;;; Code:

(in-package #:consutils.utmp)

(declaim (optimize (speed 3) (safety 1)))

;;; utmp(5) record types. Values are the standard Linux ones.
(defconstant +empty+          0)
(defconstant +run-lvl+        1)
(defconstant +boot-time+      2)
(defconstant +new-time+       3)
(defconstant +old-time+       4)
(defconstant +init-process+   5)
(defconstant +login-process+  6)
(defconstant +user-process+   7)
(defconstant +dead-process+   8)

(defparameter +utmp-file+ "/var/run/utmp")
(defparameter +wtmp-file+ "/var/log/wtmp")

(defconstant +utmp-record-size+ 384)
(defconstant +utmp-line-len+   32)
(defconstant +utmp-id-len+      4)
(defconstant +utmp-user-len+   32)
(defconstant +utmp-host-len+  256)

(defconstant +user-offset+ 44
  "Where ut_user starts in a record.")

(defstruct (utmp-entry (:copier nil) (:constructor %make-utmp-entry))
  (ut-type    0  :type fixnum)
  (ut-pid     0  :type fixnum)
  (ut-line    "" :type string)
  (ut-id      "" :type string)
  (ut-user    "" :type string)
  (ut-host    "" :type string)
  (ut-term    0  :type fixnum)
  (ut-exit    0  :type fixnum)
  (ut-session 0  :type fixnum)
  (ut-tv-sec  0  :type (signed-byte 32))
  (ut-tv-usec 0  :type (signed-byte 32)))


;;; Low-level field readers (native-endian via sb-sys:sap-ref-*)

(defun %read-fixed-string (sap offset max-len)
  "Read a NUL-terminated UTF-8 string from SAP at OFFSET, up to MAX-LEN
   bytes. Invalid UTF-8 falls back to Latin-1 per character."
  (declare (type sb-sys:system-area-pointer sap)
           (type (integer 0 #.+utmp-record-size+) offset max-len))
  (let ((n (loop for i of-type fixnum from 0 below max-len
                 until (zerop (sb-sys:sap-ref-8 sap (+ offset i)))
                 finally (return i))))
    (declare (type (integer 0 #.+utmp-record-size+) n))
    (if (zerop n)
        ""
        (let ((bytes (make-array n :element-type '(unsigned-byte 8))))
          (dotimes (i n)
            (setf (aref bytes i) (sb-sys:sap-ref-8 sap (+ offset i))))
          (handler-case
              (sb-ext:octets-to-string bytes :external-format :utf-8)
            (error ()
              (sb-ext:octets-to-string bytes :external-format :latin-1)))))))

;; The numbers are signed: short and int32_t.
(defun %parse-utmp-record (sap)
  "Parse one 384-byte record from SAP and return a UTMP-ENTRY."
  (declare (type sb-sys:system-area-pointer sap))
  (%make-utmp-entry
   :ut-type    (sb-sys:signed-sap-ref-16 sap 0)
   :ut-pid     (sb-sys:signed-sap-ref-32 sap 4)
   :ut-line    (%read-fixed-string sap 8  +utmp-line-len+)
   :ut-id      (%read-fixed-string sap 40 +utmp-id-len+)
   :ut-user    (%read-fixed-string sap 44 +utmp-user-len+)
   :ut-host    (%read-fixed-string sap 76 +utmp-host-len+)
   :ut-term    (sb-sys:signed-sap-ref-16 sap 332)
   :ut-exit    (sb-sys:signed-sap-ref-16 sap 334)
   :ut-session (sb-sys:signed-sap-ref-32 sap 336)
   :ut-tv-sec  (sb-sys:signed-sap-ref-32 sap 340)
   :ut-tv-usec (sb-sys:signed-sap-ref-32 sap 344)))


;;; What counts as a user

(defun user-process-p (entry)
  "True if ENTRY is a user's login: a USER_PROCESS record with a name
(gnulib's IS_USER_PROCESS)."
  (declare (type utmp-entry entry))
  (and (= (utmp-entry-ut-type entry) +user-process+)
       (plusp (length (utmp-entry-ut-user entry)))))

(defun extract-trimmed-name (entry)
  "The user name of ENTRY without trailing spaces."
  (declare (type utmp-entry entry))
  ;; The name is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (string-right-trim " " (utmp-entry-ut-user entry)))


;;; The command line of users and uptime

(defun run-with-utmp-operand (operands driver)
  "Call DRIVER with the utmp file that OPERANDS name, the system's if none, and
with whether to check that its processes live, as is done for that one."
  (declare (type list operands)
           (type function driver))
  ;; DRIVER is dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case (length operands)
    ((0) (funcall driver +utmp-file+ t))
    ((1) (funcall driver (first operands) nil))
    (t (program-usage-failure "extra operand ~a"
                              (quote-arg (second operands))))))


;;; PID liveness check (mirrors READ_UTMP_CHECK_PIDS)

(defun %pid-alive-p (pid)
  (declare (type fixnum pid))
  (if (<= pid 0)
      t
      (handler-case
          (progn (sb-posix:kill pid 0) t)
        (sb-posix:syscall-error (e)
          (let ((errno (sb-posix:syscall-errno e)))
            ;; ESRCH = dead, EPERM = alive but not ours (still counts)
            (/= (the (signed-byte 32) errno) sb-posix:esrch))))))


;;; File reader

(defconstant +read-size+ (* 64 +utmp-record-size+))

(defun %read-to-end (fd)
  "All the bytes readable from FD."
  (declare (type (signed-byte 32) fd))
  ;; The count and errno of read come back boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buffer (make-array +read-size+ :element-type '(unsigned-byte 8)))
        (chunks '()))
    (loop
      (multiple-value-bind (n errno)
          (sb-sys:with-pinned-objects (buffer)
            (sb-unix:unix-read fd (sb-sys:vector-sap buffer) +read-size+))
        (cond ((null n)
               (unless (eql errno sb-unix:eintr)
                 (error 'sb-posix:syscall-error :name 'read :errno errno)))
              ((zerop n) (return))
              (t (push (subseq buffer 0 n) chunks)))))
    (apply #'concatenate '(vector (unsigned-byte 8)) (nreverse chunks))))

(defun %record-octets (filename)
  "Return the bytes of FILENAME.  If it cannot be read, return none and the
errno."
  (declare (type string filename))
  ;; The descriptor and the errno are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (let ((fd (sb-posix:open filename sb-posix:o-rdonly)))
        (unwind-protect (values (%read-to-end fd) nil)
          (sb-posix:close fd)))
    (sb-posix:syscall-error (e)
      (values (make-array 0 :element-type '(unsigned-byte 8))
              (sb-posix:syscall-errno e)))))

(defun %wanted-record-p (sap check-pids user-process-only)
  "True if the record at SAP is to be kept."
  (declare (type sb-sys:system-area-pointer sap))
  ;; As USER-PROCESS-P, before anything is made of the record.
  (let ((user (and (= (sb-sys:signed-sap-ref-16 sap 0) +user-process+)
                   (plusp (sb-sys:sap-ref-8 sap +user-offset+)))))
    (and (or user (not user-process-only))
         (not (and check-pids
                   user
                   (not (%pid-alive-p (sb-sys:signed-sap-ref-32 sap 4))))))))

(defun read-utmp (filename &key check-pids user-process-only)
  "Return the records of the utmp(5) database FILENAME as UTMP-ENTRY structs,
and the errno if it could not be read.

   CHECK-PIDS drops USER_PROCESS records whose process is dead
   (READ_UTMP_CHECK_PIDS). USER-PROCESS-ONLY keeps only USER_PROCESS
   records (READ_UTMP_USER_PROCESS).

   As in gnulib, a file that cannot be read has no records, and a partial
   record at the end is ignored."
  (declare (type string filename))
  ;; The mapped utmp records are walked through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (octets errno) (%record-octets filename)
    (let ((raw (coerce octets '(simple-array (unsigned-byte 8) (*))))
          (entries nil))
      (sb-sys:with-pinned-objects (raw)
        (dotimes (i (truncate (length raw) +utmp-record-size+))
          (let ((sap (sb-sys:sap+ (sb-sys:vector-sap raw)
                                  (* i +utmp-record-size+))))
            (when (%wanted-record-p sap check-pids user-process-only)
              (push (%parse-utmp-record sap) entries)))))
      (values (nreverse entries) errno))))

;;; What who and pinky show of a record

(defun utmp-line-status (line)
  "Return (VALUES MODE ATIME) of the terminal that the ut_line LINE names, or
NIL.

A line with a space names the device after it."
  (declare (type string line))
  (let* ((space (position #\Space line))
         (name (coerce (if space (subseq line (1+ space)) line)
                       'simple-string)))
    (declare (type simple-string name))
    ;; An empty name would otherwise find /dev itself.
    (when (plusp (length name))
      (let ((path (if (char= (char name 0) #\/)
                      name
                      (concatenate 'string "/dev/" name))))
        (with-file-status (status path)
          (values (st-mode status) (the fixnum (st-atime-sec status))))))))

;; struct addrinfo on 64-bit Linux: ai_flags comes first, ai_canonname is at
;; 32, and the whole is 48 bytes.
(defconstant +addrinfo-size+ 48)
(defconstant +ai-canonname-offset+ 32)
(defconstant +ai-canonname+ 2)

(defun %canon-host (host)
  "The canonical name of HOST, as gnulib's canon_host finds it, or NIL."
  ;; Pointers and names are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((hints (make-array +addrinfo-size+ :element-type '(unsigned-byte 8)
                                           :initial-element 0))
        (result (make-array 1 :element-type '(unsigned-byte 64)
                              :initial-element 0)))
    (setf (aref hints 0) +ai-canonname+)
    (sb-sys:with-pinned-objects (hints result)
      (when (zerop (%getaddrinfo host (sb-sys:int-sap 0)
                                 (sb-sys:vector-sap hints)
                                 (sb-sys:vector-sap result)))
        (let ((first (sb-sys:int-sap (aref result 0))))
          (unwind-protect
               (sap-byte-string
                (sb-sys:sap-ref-sap first +ai-canonname-offset+))
            (%freeaddrinfo first)))))))

(defun split-host (host lookup-p)
  "Return the machine and the X display, or NIL, of the ut_host HOST.

LOOKUP-P asks for the machine's canonical name."
  (declare (type string host))
  ;; The parts are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((colon (position #\: host))
         (machine (if colon (subseq host 0 colon) host)))
    (values (if (and lookup-p (plusp (length machine)))
                (or (%canon-host machine) machine)
                machine)
            (and colon (subseq host (1+ colon))))))

;;; utmp.cl ends here
