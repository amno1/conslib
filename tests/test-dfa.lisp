;;; test-dfa.lisp
;;; Copyright (C) 2026  Arthur Miller

;;; The lazy DFA against the matching engine: on random patterns and lines it
;;; must not pass over a line the engine matches, and where it says that it is
;;; certain it must find no others.
;;;
;;; Run: sbcl --script test-dfa.lisp

(require :asdf)
(dolist (dir '("../" "../../../character-classes/"))
  (push (truename (merge-pathnames
                   dir (make-pathname :name nil :type nil
                                      :defaults *load-truename*)))
        asdf:*central-registry*))
(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "cons-rg"))

(defpackage :test-dfa
  (:use :cl :cons-rg))
(in-package :test-dfa)

(defvar *atoms*
  #("a" "b" "c" "x" " " "-" "." "[ab]" "[^ab]" "[a-c]" "[[:digit:]]" "\\w"
    "\\W" "\\s" "é" "[é]" "1" "\\S" "A" "[[:upper:]]" "[[:punct:]]"
    "[^[:space:]]" "[[:alpha:]_]"))

(defvar *edges* #("^" "$" "\\b" "\\B" "\\<" "\\>" "\\`" "\\'"))

(defun pick (vector)
  (aref vector (random (length vector))))

(defun random-pattern (depth)
  "A random ERE, nested DEPTH deep at most."
  (case (random (if (plusp depth) 10 3))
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
    (t (format nil "(~a)\\1?" (random-pattern 0)))))

(defun random-line ()
  (let ((chars "aabbccxx  --11.éß_AB"))
    (coerce (loop repeat (random 14) collect (char chars (random 20)))
            'string)))

(defun octets (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun engine-matches-p (regexp bytes)
  (let ((end (length bytes))
        (registers (make-regexp-registers regexp)))
    (sb-sys:with-pinned-objects (bytes)
      (and (search-sap regexp (sb-sys:vector-sap bytes) 0 end 0 end end
                       registers)
           t))))

(defun dfa-lines (dfa lines)
  "The numbers of the LINES that DFA says may match."
  (let* ((all (octets (format nil "~{~a~%~}" lines)))
         ;; the last line need not end with a newline
         (text (if (and (plusp (length (car (last lines)))) (zerop (random 2)))
                   (subseq all 0 (1- (length all)))
                   all))
         (end (length text))
         (found '()))
    (sb-sys:with-pinned-objects (text)
      (loop with sap = (sb-sys:vector-sap text)
            with start = 0
            while (< start end)
            do (let ((at (dfa-search dfa sap start end)))
                 (unless at (return-from dfa-lines :gave-up))
                 (when (= at end) (return))
                 (push (count 10 text :end at) found)
                 (setf start (1+ (or (position 10 text :start at) end))))))
    (nreverse found)))

(defun certain-p (dfa bytes)
  (sb-sys:with-pinned-objects (bytes)
    (dfa-certain-p dfa (sb-sys:vector-sap bytes) 0 (length bytes))))

(defvar *gave-up* 0)
(defvar *clears* 0)

(defun check (pattern case-fold lines &optional (size (ash 1 19)))
  "Return the number of wrong answers for PATTERN on LINES, with a DFA whose
table has SIZE entries."
  (let ((regexp (handler-case (compile-regexp pattern :dialect :ere
                                                      :case-fold case-fold)
                  (invalid-regexp () (return-from check 0)))))
    (let* ((dfa (make-line-dfa regexp size))
           (found (dfa-lines dfa lines))
           (wrong 0))
      (incf *clears* (cons-rg::dfa-clears dfa))
      (when (eq found :gave-up)
        (incf *gave-up*)
        (return-from check 0))
      (loop for line in lines
            for number from 0
            do (let ((real (engine-matches-p regexp (octets line)))
                     (said (and (member number found) t)))
                 (when (or (and real (not said))
                           (and said (not real) (certain-p dfa (octets line)))
                           ;; it should be, but for these two
                           (not (or (certain-p dfa (octets line))
                                    (search "\\1" pattern)
                                    (notevery (lambda (c) (< (char-code c) 128))
                                              line))))
                   (when (zerop wrong)
                     (format t "~s~:[~; -i~] on ~s: engine ~a, DFA ~a~%"
                             pattern case-fold line real said))
                   (incf wrong))))
      wrong)))

(setf *random-state* (sb-ext:seed-random-state 1))
(let ((wrong 0)
      (patterns 4000))
  (dotimes (i patterns)
    (incf wrong (check (random-pattern 3) (zerop (random 5))
                       (loop repeat 40 collect (random-line)))))
  ;; tables too small for the states, which then have to be made again
  (dotimes (i 1000)
    (incf wrong (check (random-pattern 3) nil
                       (loop repeat 40 collect (random-line)) 96)))
  ;; enough lines to be scanned in pieces side by side, few of them matching
  (dotimes (i 1500)
    (let ((lines (loop repeat (+ 20 (random 400))
                       collect (if (zerop (random 60)) (random-line) "zz"))))
      (incf wrong (check (random-pattern 3) nil
                         (append lines (list (random-line)))))))
  ;; a match on a last line without a newline, whatever is left for the last
  ;; window: little of it leaves some of the four pieces empty
  (let* ((regexp (compile-regexp "ab$" :dialect :ere))
         (dfa (make-line-dfa regexp)))
    (dotimes (before 4000)
      (let* ((text (octets (format nil "~v@{zz~%~}ab" before t)))
             (end (length text)))
        (sb-sys:with-pinned-objects (text)
          (let ((at (dfa-search dfa (sb-sys:vector-sap text) 0 end)))
            (unless (and at (< at end))
              (when (zerop wrong)
                (format t "~d lines before the match: not found~%" before))
              (incf wrong)))))))
  (format t "~d patterns, ~d wrong answers; ~d table clears, ~d gave up~%"
          (+ patterns 2500) wrong *clears* *gave-up*)
  (sb-ext:exit :code (if (zerop wrong) 0 1)))
