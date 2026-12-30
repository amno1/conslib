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

(in-package #:conslib.util)

(declaim (optimize (speed 3) (safety 1)))


;;; Constants, process state & environment


(defconstant +einval+ sb-posix:einval)
(defconstant +eoverflow+ sb-posix:eoverflow)



;;; Buffered stdout, flushed whenever it has grown full.  The bytes are kept
;;; in the buffer of CONSLIB.COMMON, so the two ways of writing mix.

(defconstant +out-buf-size+ 8192)

(defun out-flush ()
  "Flush buffered stdout octets to fd 1 (or *OUT-STREAM*), exiting on write
error."
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((err (flush-output-buffer 1)))
    (when err
      (diag-errno err "write error")
      (maybe-exit +exit-failure+))))

(declaim (inline %flush-if-full))
(defun %flush-if-full ()
  (when (>= (length *out*) +out-buf-size+)
    (out-flush)))

(defun out-push-byte (b)
  "Append one byte B to the stdout buffer, flushing when full."
  (declare (type (signed-byte 64) b))
  (out-byte (ldb (byte 8 0) b))
  (%flush-if-full))

(defun out-push-string (s)
  "Append characters of S (low 8 bits) to the stdout buffer."
  (with-cstrings (s)
    (loop for ch across s
          do (out-byte (ldb (byte 8 0) (char-code ch))))
    (%flush-if-full)))


;;; C-locale quoting

(defun quotef (string)
  "gnulib's quotef(), as QUOTE-NAME."
  (quote-name string))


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
      (loop while (and (< i len) (whitespace-char-p (char str i) :ascii))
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
          (loop while (and (< i len)
                           (let ((ch (char str i)))
                             (and (ascii-char-p ch) (digit-char-p ch radix))))
                do (incf i))
          (let ((val 0))
            (cond
              ((= i digit-start)
               ;; A suffix on its own counts one of it.
               (when (or (>= i len)
                         (not (find (char str i) suffixes-allowed)))
                 (return-from %parse-xstrtoul-base0 (values 0 :invalid)))
               (setf val 1))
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
      ((and err (not (eq err :overflow)))
       (out-flush)
       (diag "invalid integer argument: ~a" (quote-arg s))
       (maybe-exit +exit-failure+))
      ((or err (> val maxval))
       (out-flush)
       (diag-errno +eoverflow+ "invalid integer argument: ~a" (quote-arg s))
       (maybe-exit +exit-failure+))
      (t val))))

(defun write-file-header (fd name first)
  "Write to FD the line that head and tail put before the file NAME.

FIRST is true before any other header, and else an empty line comes before it.
Returns NIL, or the errno if it cannot be written."
  (declare (type fixnum fd)
           (type string name))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (write-string-fd
   fd (format nil "~:[~%~;~]==> ~a <==~%" first (quote-name name))))

;;; util.cl ends here
