;;; test-set.lisp
;;; Copyright (C) 2026  Arthur Miller

;;; A set of strings is searched for with a table.  On random strings and
;;; texts it must find what trying every string at every position finds, with
;;; a full table, without one, and with a bit of each.
;;;
;;; Run: sbcl --script test-set.lisp

(require :asdf)
(dolist (dir '("../" "../../../character-classes/"))
  (push (truename (merge-pathnames
                   dir (make-pathname :name nil :type nil
                                      :defaults *load-truename*)))
        asdf:*central-registry*))
(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "cons-rg"))

(defpackage :test-set
  (:use :cl :cons-rg))
(in-package :test-set)

(defparameter *bytes*
  (coerce (loop for code below 256 unless (= code 10) collect (code-char code))
          'string)
  "Every byte a string of a set may hold, as characters.")

(defun random-string (alphabet low high)
  "LOW to HIGH characters of ALPHABET."
  (let ((string (make-string (+ low (random (1+ (- high low)))))))
    (dotimes (i (length string) string)
      (setf (char string i)
            (char alphabet (random (length alphabet)))))))

(defun fold (string)
  "STRING with its capital ASCII letters made small."
  (map 'string (lambda (c)
                 (if (char<= #\A c #\Z) (char-downcase c) c))
       string))

(defun longest-at (strings text at limit)
  "Where the longest of STRINGS at AT in TEXT ends by LIMIT, or -1."
  (loop with best = -1
        for string in strings
        for end = (+ at (length string))
        when (and (<= end limit) (> end best)
                  (string= string text :start2 at :end2 end))
          do (setf best end)
        finally (return best)))

(defun first-end (strings text from)
  "The last place of the first of STRINGS to end in TEXT, or its length."
  (loop for last from from below (length text)
        when (some (lambda (s)
                     (let ((start (- (1+ last) (length s))))
                       (and (>= start from)
                            (string= s text :start2 start :end2 (1+ last)))))
                   strings)
          return last
        finally (return (length text))))

(defun leftmost (strings text from)
  "Where the leftmost, longest of STRINGS in TEXT begins and ends."
  (loop for at from from below (length text)
        for end = (longest-at strings text at (length text))
        unless (< end 0)
          do (return (list at end))))

(defun scanner-differs-p (set sap from end match)
  "True if SET has a scanner and it does not find where MATCH begins."
  (and (cons-rg::set-fat set)
       (/= (cons-rg::fat-teddy-find (cons-rg::set-fat set) sap from end)
           (if match (first match) end))))

(defun check (set strings text case-fold)
  "The number of places where SET and the plain search of TEXT differ."
  (let* ((octets (map '(simple-array (unsigned-byte 8) (*)) #'char-code text))
         (strings (if case-fold (mapcar #'fold strings) strings))
         (text (if case-fold (fold text) text))
         (end (length text))
         (wrong 0))
    (sb-sys:with-pinned-objects (octets)
      (let ((sap (sb-sys:vector-sap octets)))
        (dotimes (from (1+ end))
          (let ((found (string-set-search set sap from end))
                (last (first-end strings text from))
                (match (leftmost strings text from)))
            (when (scanner-differs-p set sap from end match)
              (incf wrong))
            (unless (or (= found last)
                        (and match (<= (first match) found last)))
              (incf wrong)))
          (unless (equal (multiple-value-bind (at to)
                             (string-set-next set sap from end)
                           (and at (list at to)))
                         (leftmost strings text from))
            (incf wrong))
          (let ((limit (+ from (random (1+ (- end from))))))
            (unless (= (string-set-match set sap from limit)
                       (longest-at strings text from limit))
              (incf wrong))))))
    wrong))

(defun run (rounds)
  (let ((wrong 0)
        (sets 0))
    (dotimes (round rounds)
      (let* ((alphabet (svref (vector "ab" "abc" "abcAB " "abcdefghij"
                                      "@AZ[`az{" *bytes*)
                              (random 6)))
             ;; Teddy takes strings of two bytes and more, up to a number
             (shortest (1+ (random 6)))
             (case-fold (zerop (random 4)))
             (strings (loop repeat (+ 17 (random 130))
                            collect (random-string alphabet shortest
                                                   (+ shortest 2 (random 7)))))
             ;; a character is a byte, but ASCII alone folds
             (case-fold (and case-fold (not (eq alphabet *bytes*))))
             (set (make-string-set strings :case-fold case-fold :utf8 nil)))
        (when set
          (incf sets)
          (dotimes (i 4)
            (let ((text (random-string alphabet 0 300)))
              (incf wrong (check set strings text case-fold)))))))
    (values sets wrong)))

(defun utf8-bytes (string)
  "STRING as UTF-8, a character for each byte."
  (map 'string #'code-char
       (sb-ext:string-to-octets string :external-format :utf-8)))

(defun run-chosen ()
  "Search for strings that overlap, and for some beyond ASCII."
  (let ((fillers (loop for i from 10 below 27 collect (format nil "Q~d" i)))
        (wrong 0))
    (loop for (strings text)
            in '((("ab" "abcd" "bcde") "abcde")
                 (("a" "abcdefghi" "hz" "abcdefgh") "abcdefghz")
                 (("abcd" "b" "ce") "abce")
                 (("é" "éé" "aé" "€x" "𝔸b") "aaééé€x𝔸bé"))
          for all = (append strings fillers)
          for set = (make-string-set all)
          do (incf wrong (check set (mapcar #'utf8-bytes all)
                                (utf8-bytes text) nil)))
    ;; all the bytes at once, which takes every class
    (let* ((strings (loop for c across *bytes* collect (string c)))
           (set (make-string-set strings :utf8 nil)))
      (incf wrong (check set strings (random-string *bytes* 300 300) nil)))
    wrong))

(defun long-text (strings)
  "A long text with beginnings of STRINGS all over and a few whole ones."
  (let ((text (make-string (+ 800 (random 20000)) :initial-element #\.)))
    (loop for at from (random 20) below (length text) by (+ 1 (random 40))
          for string = (nth (random (length strings)) strings)
          do (replace text string :start1 at
                                  :end2 (random (length string))))
    (dotimes (i (random 3) text)
      (replace text (nth (random (length strings)) strings)
               :start1 (random (length text))))))

(defun run-long (rounds)
  "Search long texts, as they are read in windows and lanes."
  (let ((wrong 0))
    (dotimes (round rounds wrong)
      (let* (;; few first bytes, or many
             (head (if (zerop (random 3)) "Z" ""))
             (strings (loop repeat (+ 130 (random 100))
                            collect (concatenate
                                     'string head
                                     (random-string "abcdefghij" 3 12))))
             (set (make-string-set strings :utf8 nil))
             (text (long-text strings))
             (octets (map '(simple-array (unsigned-byte 8) (*))
                          #'char-code text))
             (end (length text)))
        (sb-sys:with-pinned-objects (octets)
          (loop for from in (list 0 (random end) (random end))
                for match = (leftmost strings text from)
                for found = (string-set-search
                             set (sb-sys:vector-sap octets) from end)
                unless (or (= found (first-end strings text from))
                           (and match (<= (first match) found
                                          (first-end strings text from))))
                  do (incf wrong)))))))

(setf *random-state* (sb-ext:seed-random-state 7))
(let ((failed nil))
  ;; rows for all, for the first alone, and for some
  (dolist (limit (list (ash 1 18) 0 200))
    (let ((cons-rg::*set-row-limit* limit))
      (multiple-value-bind (sets wrong) (run 600)
        (format t "row limit ~d: ~d sets, ~d wrong answers~%" limit sets wrong)
        (unless (and (plusp sets) (zerop wrong))
          (setf failed t)))))
  (dolist (limit (list (ash 1 18) 0 2000))
    (let* ((cons-rg::*set-row-limit* limit)
           (wrong (run-long 150)))
      (format t "long texts, row limit ~d: ~d wrong answers~%" limit wrong)
      (unless (zerop wrong)
        (setf failed t))))
  (let ((wrong (run-chosen)))
    (format t "chosen sets: ~d wrong answers~%" wrong)
    (unless (zerop wrong)
      (setf failed t)))
  (when failed
    (sb-ext:exit :code 1)))
