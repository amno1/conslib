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
           (type fixnum offset max-len))
  (let ((bytes (make-array max-len :element-type '(unsigned-byte 8)
                                    :fill-pointer 0)))
    (loop for i of-type fixnum from 0 below max-len
          for b = (sb-sys:sap-ref-8 sap (+ offset i))
          until (zerop b)
          do (vector-push b bytes))
    (handler-case
        (sb-ext:octets-to-string bytes :external-format :utf-8)
      (error ()
        (sb-ext:octets-to-string bytes :external-format :latin-1)))))

(defun %parse-utmp-record (sap)
  "Parse one 384-byte record from SAP and return a UTMP-ENTRY."
  (declare (type sb-sys:system-area-pointer sap))
  (%make-utmp-entry
   :ut-type    (sb-sys:sap-ref-16 sap 0)
   :ut-pid     (sb-sys:sap-ref-32 sap 4)
   :ut-line    (%read-fixed-string sap 8  +utmp-line-len+)
   :ut-id      (%read-fixed-string sap 40 +utmp-id-len+)
   :ut-user    (%read-fixed-string sap 44 +utmp-user-len+)
   :ut-host    (%read-fixed-string sap 76 +utmp-host-len+)
   :ut-term    (sb-sys:sap-ref-16 sap 332)
   :ut-exit    (sb-sys:sap-ref-16 sap 334)
   :ut-session (sb-sys:sap-ref-32 sap 336)
   :ut-tv-sec  (let ((v (sb-sys:sap-ref-32 sap 340)))
                 (if (logbitp 31 v) (- v #x100000000) v))
   :ut-tv-usec (let ((v (sb-sys:sap-ref-32 sap 344)))
                 (if (logbitp 31 v) (- v #x100000000) v))))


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

(defun %open-errno (filename)
  "Return the errno of opening FILENAME for reading, or NIL if it opens."
  (declare (type string filename))
  ;; The descriptor and the errno are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (progn (sb-posix:close (sb-posix:open filename sb-posix:o-rdonly)) nil)
    (sb-posix:syscall-error (e) (sb-posix:syscall-errno e))))

(defun %record-octets (filename)
  "Return the bytes of the whole records in FILENAME, none if unreadable."
  (declare (type string filename))
  ;; The size of the file is not typed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (with-open-file (in (sb-ext:parse-native-namestring filename)
                          :element-type '(unsigned-byte 8))
        (let* ((size (the fixnum (file-length in)))
               (raw (make-array (- size (mod size +utmp-record-size+))
                                :element-type '(unsigned-byte 8))))
          (read-sequence raw in)
          raw))
    (error () (make-array 0 :element-type '(unsigned-byte 8)))))

(defun read-utmp (filename &key check-pids user-process-only)
  "Return the records of the utmp(5) database FILENAME as UTMP-ENTRY structs,
and the errno if it could not be opened.

   CHECK-PIDS drops USER_PROCESS records whose process is dead
   (READ_UTMP_CHECK_PIDS). USER-PROCESS-ONLY keeps only USER_PROCESS
   records (READ_UTMP_USER_PROCESS).

   As in gnulib, a file that cannot be read has no records, and a partial
   record at the end is ignored."
  (declare (type string filename))
  ;; The mapped utmp records are walked through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((raw (%record-octets filename))
         (n-records (truncate (length raw) +utmp-record-size+))
         (entries nil))
    (sb-sys:with-pinned-objects (raw)
      (let ((base (sb-sys:vector-sap raw)))
        (dotimes (i n-records)
          (let* ((offset (* i +utmp-record-size+))
                 (entry (%parse-utmp-record (sb-sys:sap+ base offset)))
                 (is-user (= (utmp-entry-ut-type entry) +user-process+)))
            (when (or is-user (not user-process-only))
              (unless (and check-pids
                           is-user
                           (not (%pid-alive-p (utmp-entry-ut-pid entry))))
                (push entry entries)))))))
      (values (nreverse entries) (%open-errno filename))))

;;; utmp.cl ends here
