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

(defun %suffix-scale (str i)
  "Return the base, power and length of the suffix at index I of STR, or NIL."
  (declare (type cstring str)
           (type fixnum i))
  (let ((len (length str))
        (entry (assoc (char str i) *size-suffix-powers*)))
    (cond ((char= (char str i) #\b) (values 512 1 1))
          ((null entry) nil)
          ((and (<= (+ i 3) len)
                (string= "iB" str :start2 (+ i 1) :end2 (+ i 3)))
           (values 1024 (cdr entry) 3))
          ((and (<= (+ i 2) len) (find (char str (+ i 1)) "BD"))
           (values 1000 (cdr entry) 2))
          (t (values 1024 (cdr entry) 1)))))

(defun %scale-size (val base power)
  "Return VAL times BASE to the POWER, or NIL if that does not fit in 64 bits."
  (declare (type (unsigned-byte 64) val)
           (type (integer 1 1024) base)
           (type (integer 0 10) power))
  ;; The size is any unsigned long, so it is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop repeat power
        do (if (> val (truncate +ulong-max+ base))
               (return-from %scale-size nil)
               (setf val (* val base))))
  val)

(defun %apply-suffix (str i val overflow-p suffixes)
  "Return VAL scaled by the suffix at index I of STR, and NIL, or NIL and what
is wrong."
  (declare (type cstring str)
           (type fixnum i)
           (type (unsigned-byte 64) val)
           (type simple-string suffixes))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (= i (length str))
    (return-from %apply-suffix
      (if overflow-p (values nil :overflow) (values val nil))))
  (multiple-value-bind (base power len)
      (and (find (char str i) suffixes) (%suffix-scale str i))
    (if (or (null base) (< (+ i len) (length str)))
        (values nil :invalid-suffix)
        (let ((scaled (%scale-size val base power)))
          (if (and scaled (not overflow-p))
              (values scaled nil)
              (values nil :overflow))))))

(defun parse-scaled-size (str suffixes)
  "Return the size that STR spells and NIL, or NIL and what is wrong with it.

STR      is a decimal number, a size suffix, or a number and then a suffix.
SUFFIXES holds the suffix letters that are allowed.

What is wrong is :INVALID, :INVALID-SUFFIX or :OVERFLOW."
  (declare (type string str)
           (type simple-string suffixes))
  ;; The size is any unsigned long, so it is boxed on return.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let* ((len (length str))
           (sign (%skip-while (lambda (c) (whitespace-char-p c :ascii)) str 0))
           (start (if (and (< sign len) (char= (char str sign) #\+))
                      (1+ sign)
                      sign))
           (end (%skip-while (lambda (c) (decimal-digit-char-p c :ascii))
                             str start)))
      (cond
        ((and (< sign len) (char= (char str sign) #\-))
         (values nil :invalid))
        ((< start end)
         (multiple-value-bind (val overflow-p) (%digits-value str start end)
           (%apply-suffix str end val overflow-p suffixes)))
        ;; A suffix on its own counts as one of it, but takes no '+'.
        ((and (= sign start) (< start len) (find (char str start) suffixes))
         (%apply-suffix str start 1 nil suffixes))
        (t (values nil :invalid))))))

(defun parse-count (string &optional (suffixes "bkKmMGTPEZYRQ"))
  "Return the count that STRING spells, such as a number of lines or bytes.

SUFFIXES holds the multiplier letters that are allowed, by default those of
head and tail.
A count too large to hold is MOST-POSITIVE-FIXNUM.

Returns NIL if STRING spells no count."
  (declare (type string string)
           (type simple-string suffixes))
  ;; The parsed size may be a bignum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (size problem) (parse-scaled-size string suffixes)
    (cond ((member problem '(:invalid :invalid-suffix)) nil)
          (problem most-positive-fixnum)
          (t (min size most-positive-fixnum)))))

;;; size.cl ends here
