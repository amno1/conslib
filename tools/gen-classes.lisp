;;; gen-classes.lisp
;;; Copyright (C) 2026  Arthur Miller

;;; Writes src/regex/regex-tables.cl: the characters beyond ASCII that are in
;;; each POSIX class, as glibc's C.UTF-8 locale has them, which is what GNU
;;; programs use.  glibc is asked here only; the engine reads the tables.
;;;
;;;   sbcl --script tools/gen-classes.lisp     from the directory common/

(defparameter *classes*
  '("alnum" "alpha" "blank" "cntrl" "digit" "graph" "lower" "print" "punct"
    "space" "upper" "xdigit")
  "The class names, in the order of their numbers in the engine.")

(defparameter *output*
  (merge-pathnames "../src/regex/regex-tables.cl" *load-truename*))

(sb-alien:define-alien-routine newlocale sb-alien:unsigned-long
  (mask sb-alien:int) (name sb-alien:c-string) (base sb-alien:unsigned-long))

(sb-alien:define-alien-routine wctype-l sb-alien:unsigned-long
  (name sb-alien:c-string) (locale sb-alien:unsigned-long))

(sb-alien:define-alien-routine iswctype-l sb-alien:int
  (code sb-alien:unsigned-int) (type sb-alien:unsigned-long)
  (locale sb-alien:unsigned-long))

(defun class-bounds (name locale)
  "The codes from 128 on where membership of the class NAME begins and ends."
  (loop with type = (wctype-l name locale)
        with inside = nil
        for code from 128 to char-code-limit
        for in = (and (< code char-code-limit)
                      (/= 0 (iswctype-l code type locale)))
        unless (eq in inside)
          collect code
          and do (setf inside in)))

(defun write-table (stream name bounds)
  (format stream "~%   ;; ~a~%   (make-array ~d :element-type ~
                  '(unsigned-byte 32)~%    :initial-contents~%    '("
          name (length bounds))
  (loop for (bound . more) on bounds
        for column from 0
        do (format stream "#x~x" bound)
           (when more
             (format stream (if (= (mod column 8) 7) "~%      " " "))))
  (format stream "))"))

(defun write-tables (stream locale)
  (format stream ";;; regex-tables.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Written by tools/gen-classes.lisp from glibc; do not edit.

(in-package #:cons-rg)

;;; Each table holds the codes where its class begins and ends, in turn, so a
;;; character is in the class if an odd number of them are at or below it.
\(sb-ext:defglobal **class-bounds**
  (vector")
  (dolist (name *classes*)
    (write-table stream name (class-bounds name locale)))
  (format stream "))~%~%;;; regex-tables.cl ends here~%"))

(let ((locale (newlocale 1 "C.UTF-8" 0)))   ; 1 is LC_CTYPE_MASK
  (when (zerop locale)
    (error "the C.UTF-8 locale is missing"))
  (with-open-file (stream *output* :direction :output :if-exists :supersede)
    (write-tables stream locale)))
