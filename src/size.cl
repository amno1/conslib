;;; size.cl -- parse sizes with suffixes, such as 5K or 2MB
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

(in-package #:conslib.util)

(declaim (optimize (speed 3) (safety 1)))

;; These are the rules of gnulib's xstrtoumax when "0" is among the suffixes,
;; so that a suffix may be followed by "B", "D" or "iB".
(defparameter *size-suffix-powers*
  '((#\k . 1) (#\K . 1) (#\m . 2) (#\M . 2) (#\G . 3) (#\T . 4)
    (#\P . 5) (#\E . 6) (#\Z . 7) (#\Y . 8) (#\R . 9) (#\Q . 10))
  "Each size suffix letter and the power of its base that it stands for.")

(declaim (inline %skip-while))
(defun %skip-while (predicate str start)
  "Return the index of the first character of STR, from START on, that fails
PREDICATE."
  (declare (type function predicate)
           (type cstring str)
           (type fixnum start))
  (loop with i of-type fixnum = start
        while (and (< i (length str)) (funcall predicate (char str i)))
        do (incf i)
        finally (return i)))

(defun %digits-value (str start end)
  "Return the number written in STR between START and END, and overflow-p.
A number too big for 64 bits is returned as the largest size."
  (declare (type cstring str)
           (type fixnum start)
           (type fixnum end))
  ;; More than 20 digits cannot fit, so they are not even parsed.  Leading
  ;; zeros do not count among them.  The value may be a bignum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((first (or (position #\0 str :start start :end end :test-not #'char=)
                    (1- end)))
         (n (if (> (- end first) 20)
                (1+ +ulong-max+)
                (parse-integer str :start first :end end))))
    (declare (type integer n))
    (if (typep n '(unsigned-byte 64))
        (values n nil)
        (values +ulong-max+ t))))

;;; size.cl ends here
