;;; util.cl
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

;;; Shared runtime utilities: exit conditions, diagnostics, buffered output,
;;; C-locale quoting, getenv, and gnulib xstrtoul/xnumtoumax parsing.

;;; Code:

(in-package #:consutils.util)

(declaim (optimize (speed 3) (safety 1)))


;;; Constants, process state & environment

(defconstant +exit-success+ 0)
(defconstant +exit-failure+ 1)

(defconstant +einval+ sb-posix:einval)
(defconstant +eoverflow+ sb-posix:eoverflow)

(defconstant +ulong-max+ (1- (ash 1 64)))
(defconstant +uint32-max+ (1- (ash 1 32)))
(defconstant +int-max+ (1- (ash 1 31)))


;;; Buffered stdout & fd writing

(defconstant +out-buf-size+ 8192)
(declaim (type (simple-array (unsigned-byte 8) (*)) *out-buf*)
         (type fixnum *out-pos*))
(defvar *out-buf* (make-array +out-buf-size+ :element-type '(unsigned-byte 8)))
(defvar *out-pos* 0)

(defun out-flush ()
  "Flush buffered stdout octets to fd 1 (or *OUT-STREAM*), exiting on write
error."
  (let ((n *out-pos*))
    (when (plusp n)
      (setf *out-pos* 0)
      (let ((err (write-all 1 *out-buf* 0 n *out-stream*)))
        (when err
          (diag-errno err "write error")
          (maybe-exit +exit-failure+))))))

(defun out-push-byte (b)
  "Append one byte B to the stdout buffer, flushing when full."
  (declare (type (signed-byte 64) b))
  (setf (aref *out-buf* *out-pos*) (ldb (byte 8 0) b))
  (incf *out-pos*)
  (when (= *out-pos* +out-buf-size+)
    (out-flush)))

(defun out-push-string (s)
  "Append characters of S (low 8 bits) to the stdout buffer."
  (with-cstrings (s)
    (loop for ch across s
          do (out-push-byte (char-code ch)))))


;;; C-locale quoting

(defun %needs-shell-quote-p (string)
  (with-cstrings (string)
    (or (zerop (length string))
        (loop for ch across string
              for b = (ldb (byte 8 0) (char-code ch))
              thereis (or (<= b 32)
                          (= b 127)
                          (>= b 128)
                          (find ch "\"#$&'()*;<>?[\\]^`{|}")
                          (and (char= ch #\~) (char= ch (char string 0))))))))

(defun quotef (string)
  "gnulib's quotef() in C locale: quote only when shell-special characters
exist."
  (if (%needs-shell-quote-p string)
      (quote-arg string)
      string))


;;; Integer parsing (gnulib xstrtoul / xnumtoumax)

(declaim (ftype (function (string (unsigned-byte 64))
                          (values (unsigned-byte 64) &optional))
                integer-arg))

(defun %parse-xstrtoul-base0 (str suffixes-allowed)
  "Emulate xstrtoumax(str, NULL, 0, &val, suffixes-allowed) on 64-bit unsigned.
Returns (values val err-kind) where ERR-KIND is NIL, :INVALID, :INVALID-SUFFIX,
or :OVERFLOW."
  ;; Parses numbers up to unsigned long (and beyond, before clamping): generic
  ;; arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let ((len (length str))
          (i 0)
          (overflow-p nil))
      (loop while (and (< i len) (c-isspace-p (char str i)))
            do (incf i))
      (when (and (< i len) (char= (char str i) #\-))
        (return-from %parse-xstrtoul-base0 (values 0 :invalid)))
      (when (and (< i len) (char= (char str i) #\+))
        (incf i))
      (let ((radix 10))
        (when (and (< i len) (char= (char str i) #\0))
          (if (and (< (1+ i) len) (case (char str (1+ i)) ((#\x #\X) t)))
              (progn (setf radix 16) (incf i 2))
              (setf radix 8)))
        (let ((digit-start i))
          (loop while (and (< i len) (digit-char-p (char str i) radix))
                do (incf i))
          (let ((val 0))
            (cond
              ((= i digit-start)
               (if (and (= radix 8) (> digit-start 0)
                        (char= (char str (1- digit-start)) #\0))
                   ;; lone "0" consumed as radix prefix!
                   (setf val 0)
                   (progn
                     (when (or (>= i len)
                               (not (find (char str i) suffixes-allowed)))
                       (return-from %parse-xstrtoul-base0 (values 0 :invalid)))
                     (setf val 1))))
              (t
               (setf val
                     (parse-integer str :start digit-start :end i :radix radix))
               (when (> val +ulong-max+)
                 (setf val +ulong-max+
                       overflow-p t))))
            (when (< i len)
              (let ((ch (char str i)))
                (unless (find ch suffixes-allowed)
                  (return-from %parse-xstrtoul-base0
                    (values val :invalid-suffix)))
                (let ((mult (case ch (#\b 512) (#\B 1024) (t 1))))
                  (setf val (* val mult))
                  (when (> val +ulong-max+)
                    (setf val +ulong-max+
                          overflow-p t))
                  (incf i)
                  (when (< i len)
                    (return-from %parse-xstrtoul-base0
                      (values val :invalid-suffix))))))
            (values val (when overflow-p :overflow))))))))

(defun integer-arg (s maxval)
  "Emulate xnumtoumax(s, 0, 0, maxval, \"bB\", \"invalid integer argument\", 0,
0)."
  ;; Parses numbers up to unsigned long (and beyond, before clamping): generic
  ;; arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (val err) (%parse-xstrtoul-base0 s "bB")
    (cond
      ((eq err :overflow)
       (out-flush)
       (diag-errno +eoverflow+ "invalid integer argument: ~a" (quote-arg s))
       (maybe-exit +exit-failure+))
      (err
       (out-flush)
       (diag "invalid integer argument: ~a" (quote-arg s))
       (maybe-exit +exit-failure+))
      ((> val maxval)
       (out-flush)
       (diag-errno +eoverflow+ "invalid integer argument: ~a" (quote-arg s))
       (maybe-exit +exit-failure+))
      (t val))))

;;; util.cl ends here
