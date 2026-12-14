;;; io.cl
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

;;; Shared low-level fd write, splice(2), pipe sizing, and aligned
;;; foreign buffer helpers used across cat, tee, yes, basenc, and
;;; consutils.pool.

;;; Code:

(in-package #:consutils.io)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +page-size+ 4096)
(defconstant +f-setpipe-sz+ 1031)
(defconstant +f-getpipe-sz+ 1032)
(defconstant +splice-f-move+ 1)
(defconstant +splice-f-gift+ 8)

(declaim (inline %splice))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("splice" %splice) sb-alien:long
    (fd-in sb-alien:int)
    (off-in sb-sys:system-area-pointer)
    (fd-out sb-alien:int)
    (off-out sb-sys:system-area-pointer)
    (len sb-alien:unsigned-long)
    (flags sb-alien:unsigned-int)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("writev" %writev) sb-alien:long
    (fd sb-alien:int)
    (iov sb-sys:system-area-pointer)
    (iovcnt sb-alien:int)))

(defmacro null-sap ()
  "Return a null system-area-pointer."
  `(sb-sys:int-sap 0))

(defun alloc-pages (size)
  "Allocate SIZE bytes, at least one page, rounded up to +PAGE-SIZE+ and
   page-aligned.
   Release with %FREE."
  (declare (type fixnum size))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap (%aligned-alloc +page-size+
                             (* +page-size+
                                (max 1 (ceiling size +page-size+))))))
    (when (zerop (sb-sys:sap-int sap))
      (error "out of memory"))
    sap))

(defun full-write (fd sap n)
  "Write N bytes at SAP to FD, retrying short writes and EINTR.
   Returns NIL on success, or the errno of the failure."
  (declare (type fixnum fd n)
           (type sb-sys:system-area-pointer sap))
  (let ((done 0))
    (declare (type fixnum done))
    (loop while (< done n)
          do (let ((w (%write fd (sb-sys:sap+ sap done) (- n done))))
               (declare (type fixnum w))
               (cond ((> w 0) (incf done w))
                     ((= w 0) (return-from full-write sb-posix:enospc))
                     (t (let ((e (errno)))
                          (unless (= e sb-posix:eintr)
                            (return-from full-write e)))))))
    nil))

(defun repeat-pattern (sap pattern-size buffer-size)
  "Fill the BUFFER-SIZE bytes at SAP with copies of its first
   PATTERN-SIZE bytes, doubling the filled part each time.  Without a
   pattern nothing is written."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pattern-size buffer-size))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((filled pattern-size))
    (declare (type fixnum filled))
    (loop while (< 0 filled buffer-size)
          do (let ((chunk (min filled (- buffer-size filled))))
               (declare (type fixnum chunk))
               (sb-kernel:system-area-ub8-copy sap 0 sap filled chunk)
               (incf filled chunk)))))

(declaim (ftype (function (fixnum fixnum &key (:fallback fixnum))
                          (values fixnum &optional))
                set-pipe-size))
(defun set-pipe-size (fd wanted &key (fallback 0))
  "Ask for a WANTED-byte capacity on pipe FD via F_SETPIPE_SZ. Returns the
   resulting pipe size, falling back to F_GETPIPE_SZ and then FALLBACK."
  (let ((n (handler-case (sb-posix:fcntl fd +f-setpipe-sz+ wanted)
             (error () -1))))
    (declare (type fixnum n))
    (if (plusp n)
        n
        (handler-case (sb-posix:fcntl fd +f-getpipe-sz+)
          (error () fallback)))))

(defconstant +default-pipe-size+ 65536
  "Pipe capacity assumed when F_GETPIPE_SZ is unavailable.")

(defun grow-pipe (fd target)
  "Try to enlarge pipe FD up to TARGET bytes without shrinking it.
   Returns the resulting capacity, or +DEFAULT-PIPE-SIZE+ if unknown."
  (declare (type fixnum fd target))
  (let ((cur (handler-case (let ((n (sb-posix:fcntl fd +f-getpipe-sz+)))
                             (and (> n 0) n))
               (error () nil))))
    (when (null cur)
      (set-pipe-size fd target)
      (return-from grow-pipe +default-pipe-size+))
    (loop for want of-type fixnum = target then (ash want -1)
          while (> want cur)
          do (let ((now (set-pipe-size fd want)))
               (when (> now cur)
                 (return now)))
          finally (return cur))))

(defun full-writev (fd iov-sap count)
  "Write all COUNT 64-bit struct iovec entries at IOV-SAP to FD, handling
EINTR and partial writes.  Returns NIL on success or ERRNO."
  (declare (type fixnum fd count)
           (type sb-sys:system-area-pointer iov-sap)
           (optimize (speed 3) (safety 0))
           ;; The SAP is boxed at the full call to %WRITEV.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((idx 0))
    (declare (type fixnum idx))
    (loop while (< idx count)
          do (let ((n (%writev fd (sb-sys:sap+ iov-sap (ash idx 4))
                            (- count idx))))
               (declare (type fixnum n))
               (cond
                 ((> n 0)
                  (let ((rem n))
                    (declare (type fixnum rem))
                    (loop while (and (plusp rem) (< idx count))
                          for off of-type fixnum = (ash idx 4)
                          for ilen of-type fixnum
                              = (the fixnum
                                     (sb-sys:sap-ref-64 iov-sap (+ off 8)))
                          do (if (>= rem ilen)
                                 (progn
                                   (decf rem ilen)
                                   (incf idx))
                                 (let ((base (sb-sys:sap-ref-sap iov-sap off)))
                                   (setf (sb-sys:sap-ref-sap iov-sap off)
                                         (sb-sys:sap+ base rem)
                                         (sb-sys:sap-ref-64 iov-sap
                                                            (+ off 8))
                                         (- ilen rem)
                                         rem 0))))))
                 ((= n 0)
                  (return-from full-writev sb-posix:eio))
                 ((/= (errno) sb-posix:eintr)
                  (return-from full-writev (errno))))))
    nil))

;;; io.cl ends here
