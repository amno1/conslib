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
      (let* ((alphabet (svref #("ab" "abc" "abcAB " "abcdefghij") (random 4)))
             ;; the scanner takes strings of two bytes and more
             (shortest (1+ (random 3)))
             (case-fold (zerop (random 4)))
             (strings (loop repeat (+ 17 (random 80))
                            collect (random-string alphabet shortest
                                                   (+ 3 (random 7)))))
             (set (make-string-set strings :case-fold case-fold)))
        (when set
          (incf sets)
          (dotimes (i 4)
            (let ((text (random-string alphabet 0 300)))
              (incf wrong (check set strings text case-fold)))))))
    (values sets wrong)))

(setf *random-state* (sb-ext:seed-random-state 7))
(let ((failed nil))
  ;; rows for all, for the first alone, and for some
  (dolist (limit (list (ash 1 18) 0 200))
    (let ((cons-rg::*set-row-limit* limit))
      (multiple-value-bind (sets wrong) (run 600)
        (format t "row limit ~d: ~d sets, ~d wrong answers~%" limit sets wrong)
        (unless (and (plusp sets) (zerop wrong))
          (setf failed t)))))
  (when failed
    (sb-ext:exit :code 1)))
