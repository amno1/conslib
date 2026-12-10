;;; test-search.lisp
;;; Copyright (C) 2026  Arthur Miller

;;; A search passes over start positions it can tell are hopeless, and the
;;; machine code keeps only the choices that may lead on.  On random patterns
;;; and lines it must find the same start as the interpreter tried at every
;;; position.
;;;
;;; Run: sbcl --script test-search.lisp

(require :asdf)
(dolist (dir '("../" "../../../character-classes/"))
  (push (truename (merge-pathnames
                   dir (make-pathname :name nil :type nil
                                      :defaults *load-truename*)))
        asdf:*central-registry*))
(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "cons-rg"))

(defpackage :test-search
  (:use :cl :cons-rg))
(in-package :test-search)

(defvar *atoms*
  #("a" "b" "c" "x" " " "-" "." "[ab]" "[^ab]" "[a-c]" "\\w" "\\W" "\\s" "é"
    "ab" "x "))

(defvar *edges* #("^" "$" "\\b" "\\B" "\\<" "\\>"))

(defun pick (vector)
  (aref vector (random (length vector))))

(defun random-pattern (depth)
  "A random ERE, nested DEPTH deep at most."
  (case (random (if (plusp depth) 11 3))
    ((0 1) (pick *atoms*))
    (2 (if (zerop (random 3)) (pick *edges*) (pick *atoms*)))
    ((3 4) (format nil "~a~a" (random-pattern (1- depth))
                   (random-pattern (1- depth))))
    (5 (format nil "(~a|~a)" (random-pattern (1- depth))
               (random-pattern (1- depth))))
    (6 (format nil "(~a)*" (random-pattern (1- depth))))
    (7 (format nil "(~a)+" (random-pattern (1- depth))))
    (8 (format nil "(~a){~d,~d}" (random-pattern (1- depth))
               (random 3) (+ 2 (random 3))))
    (9 (format nil "~a+~a" (pick *atoms*) (random-pattern (1- depth))))
    (t (format nil "((~a)+~a)+~a" (pick *atoms*) (random-pattern 0)
               (random-pattern (1- depth))))))

(defun random-line ()
  (let ((chars "aaabbbccxx  --é_1"))
    (coerce (loop repeat (random 24) collect (char chars (random 17)))
            'string)))

(defun first-start (regexp sap end registers)
  "The first position of SAP where REGEXP matches, or nil."
  (loop for position from 0 to end
        ;; not within a character
        unless (and (< position end)
                    (= #x80 (logand #xC0 (sb-sys:sap-ref-8 sap position))))
          when (>= (cons-rg::match-in-sap regexp sap position 0 end end
                                          registers)
                   0)
            return position))

(defun check (pattern case-fold lines)
  "Return the number of wrong answers for PATTERN on LINES."
  (flet ((compiled (longest)
           (compile-regexp pattern :dialect :ere :case-fold case-fold
                                   :longest longest)))
    (let ((searched (handler-case (compiled nil)
                      (invalid-regexp () (return-from check 0))))
          ;; the longest match is left to the interpreter
          (tried (compiled t))
          (wrong 0))
      (dolist (line lines wrong)
        (let* ((text (sb-ext:string-to-octets line :external-format :utf-8))
               (end (length text)))
          (sb-sys:with-pinned-objects (text)
            (let* ((sap (sb-sys:vector-sap text))
                   (said (search-sap searched sap 0 end 0 end end
                                     (make-regexp-registers searched)))
                   (real (first-start tried sap end
                                      (make-regexp-registers tried))))
              (unless (eql said real)
                (when (zerop wrong)
                  (format t "~s~:[~; -i~] on ~s: found ~a, not ~a~%"
                          pattern case-fold line said real))
                (incf wrong)))))))))

(defvar *checked* 0)
(defvar *spared* 0)

(defun check-suffix (pattern case-fold lines)
  "Return how many of LINES match PATTERN but are ruled out by reading back
from its last string, and count those it is for."
  (let* ((regexp (handler-case (compile-regexp pattern :dialect :ere
                                                       :case-fold case-fold)
                   (invalid-regexp () nil)))
         (check (and regexp (make-suffix-check regexp)))
         (wrong 0))
    (when check
      (incf *checked*)
      (dolist (line lines)
        (let* ((text (sb-ext:string-to-octets line :external-format :utf-8))
               (end (length text)))
          (sb-sys:with-pinned-objects (text)
            (let* ((sap (sb-sys:vector-sap text))
                   (real (search-sap regexp sap 0 end 0 end end
                                     (make-regexp-registers regexp)))
                   (said (suffix-may-match-p check sap 0 end)))
              (when (and said (not real))
                (incf *spared*))
              (when (and real (not said))
                (when (zerop wrong)
                  (format t "~s on ~s: ruled out a match~%" pattern line))
                (incf wrong)))))))
    wrong))


(setf *random-state* (sb-ext:seed-random-state 1))
(let ((wrong 0)
      (patterns 20000))
  (dotimes (i patterns)
    (incf wrong (check (random-pattern 3) (zerop (random 5))
                       (loop repeat 40 collect (random-line)))))
  (format t "~d patterns, ~d wrong answers~%" patterns wrong)
  ;; patterns that end with a string
  (dotimes (i patterns)
    (incf wrong (check-suffix
                 (format nil "~a~a~a" (random-pattern 2)
                         (pick #("a" "x" "ab" "é" " "))
                         (pick #("" "" "$" "\\b" "\\>")))
                 (zerop (random 5))
                 (loop repeat 40 collect (random-line)))))
  (format t "~d with a last string, ~d wrong, ~d lines let through for nothing~%"
          *checked* wrong *spared*)
  (sb-ext:exit :code (if (zerop wrong) 0 1)))
