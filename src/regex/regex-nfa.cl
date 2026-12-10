;;; regex-nfa.cl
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

;;; A nondeterministic automaton over bytes, made from the parsed regexp, for
;;; the lazy DFA of regex-dfa.cl.
;;;
;;; It may accept more than the regexp does, never less: a back-reference is
;;; any string, and a character that is not ASCII is any run of high bytes.
;;; What it accepts is confirmed by the matching engine.

;;; Code:

(in-package #:cons-rg)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +nfa-limit+ 4000
  "The most states an automaton may have.")

(defstruct (nfa (:copier nil))
  "States by number.  KINDS holds :byte, :split, :assert or :match; ARGS the
byte set or the assertion; NEXT and OTHER the states that follow."
  (kinds (make-array 64 :adjustable t :fill-pointer 0) :type vector)
  (args (make-array 64 :adjustable t :fill-pointer 0) :type vector)
  (next (make-array 64 :adjustable t :fill-pointer 0) :type vector)
  (other (make-array 64 :adjustable t :fill-pointer 0) :type vector)
  (case-fold nil :type boolean)
  (utf8 t :type boolean))

(defun %nfa-state (nfa kind arg next &optional (other -1))
  "Add a state to NFA and return its number."
  (declare (type nfa nfa))
  (let ((number (length (nfa-kinds nfa))))
    (when (>= number +nfa-limit+)
      (throw 'too-large nil))
    (vector-push-extend kind (nfa-kinds nfa))
    (vector-push-extend arg (nfa-args nfa))
    (vector-push-extend next (nfa-next nfa))
    (vector-push-extend other (nfa-other nfa))
    number))

;;; Characters

(defun %byte-set (predicate)
  "The set of the bytes that satisfy PREDICATE."
  (declare (type function predicate))
  (let ((set (make-array 256 :element-type 'bit :initial-element 0)))
    (dotimes (byte 256 set)
      (when (funcall predicate byte)
        (setf (sbit set byte) 1)))))

(defun %bytes (nfa low high next)
  "A state that takes one byte from LOW to HIGH and goes on to NEXT."
  (declare (type fixnum low high))
  (%nfa-state nfa :byte (%byte-set (lambda (byte) (<= low byte high))) next))

(defun %high-run (nfa next)
  "States that take a high byte and any continuation bytes, then NEXT."
  (let ((again (%nfa-state nfa :split nil -1 next)))
    (setf (aref (nfa-next nfa) again) (%bytes nfa #x80 #xBF again))
    (%bytes nfa #x80 #xFF again)))

(defun %character (nfa ascii high next)
  "States that take the ASCII bytes satisfying ASCII, or, if HIGH, a
character that is not ASCII."
  (declare (type function ascii))
  (let ((one (%nfa-state nfa :byte
                         (%byte-set (lambda (byte)
                                      (and (< byte 128) (/= byte 10)
                                           (funcall ascii byte))))
                         next)))
    (if high
        (%nfa-state nfa :split nil one (%high-run nfa next))
        one)))

(defun %folds (nfa code)
  "The ASCII codes that CODE stands for, given the case folding of NFA."
  (declare (type fixnum code))
  (if (nfa-case-fold nfa)
      (list code (char-code (char-upcase (code-char code)))
            (char-code (char-downcase (code-char code))))
      (list code)))

(defun %literal (nfa code next)
  "States that take the character CODE, then NEXT."
  (declare (type fixnum code))
  (cond ((< code 128)
         (let ((codes (%folds nfa code)))
           ;; some characters that are not ASCII fold to ASCII letters
           (%character nfa
                       (lambda (byte) (member byte codes))
                       (and (nfa-case-fold nfa)
                            (alpha-char-p (code-char code)))
                       next)))
        ((nfa-case-fold nfa) (%high-run nfa next))
        (t (loop for byte in (reverse (code-to-utf8-bytes code (nfa-utf8 nfa)))
                 do (setf next (%bytes nfa byte byte next))
                 finally (return next)))))

(defun %set (nfa charset next)
  "States that take a character of CHARSET, then NEXT."
  (declare (type re-charset charset))
  (%character nfa
              (lambda (byte)
                (eq (charset-member charset
                                    (fold-code byte (nfa-case-fold nfa)
                                               (nfa-utf8 nfa))
                                    (nfa-utf8 nfa))
                    :yes))
              (or (cs-negated charset)
                  (plusp (length (cs-ranges charset)))
                  (plusp (cs-class-mask charset))
                  (nfa-case-fold nfa))
              next))

(defun %syntax (nfa class wanted next)
  "States that take a character in the syntax CLASS, or one outside it if
WANTED is nil, then NEXT."
  (declare (type fixnum class))
  (%character nfa
              (lambda (byte)
                (eq wanted
                    (not (not (if (= class +sword+)
                                  (word-code-p byte nil)
                                  (space-code-p byte nil))))))
              t
              next))

;;; The tree

(defun %repetition (node)
  "How the regexp NODE repeats: 0 not without bound, 1 so, 2 so with a
repetition inside."
  (declare (type list node))
  (flet ((most (nodes)
           (loop for part in nodes
                 maximize (the (integer 0 2) (%repetition part)))))
    (case (first node)
      (:group (%repetition (third node)))
      ((:seq :alt) (most (rest node)))
      (:repeat (let ((inside (%repetition (second node))))
                 (cond ((>= (the fixnum (fourth node)) 0) inside)
                       ((%repeats-p (second node)) 2)
                       (t 1))))
      (t 0))))

(defun %repeats-p (node)
  "True if there is a repetition anywhere in NODE."
  (declare (type list node))
  (case (first node)
    (:repeat t)
    (:group (%repeats-p (third node)))
    ((:seq :alt) (some #'%repeats-p (rest node)))))

(defun regexp-repetition (regexp)
  "NIL if REGEXP repeats nothing without bound, :NESTED if what it so repeats
repeats something itself, else :SIMPLE."
  (declare (type compiled-regexp regexp))
  (case (%repetition (re-ast regexp))
    (1 :simple)
    (2 :nested)))

(defun %nfa-star (nfa body next)
  "States that take BODY any number of times, then NEXT."
  (let ((again (%nfa-state nfa :split nil -1 next)))
    (setf (aref (nfa-next nfa) again) (%nfa-node nfa body again))
    again))

(defun %nfa-repeat (nfa body low high next)
  "States that take BODY from LOW to HIGH times, HIGH -1 for no end."
  (declare (type fixnum low high))
  (if (< high 0)
      (setf next (%nfa-star nfa body next))
      (let ((end next))
        (loop repeat (- high low)
              do (setf next (%nfa-state nfa :split nil
                                        (%nfa-node nfa body next) end)))))
  (loop repeat low
        do (setf next (%nfa-node nfa body next)))
  next)

(defun %nfa-choice (nfa nodes next)
  "States that take one of NODES, then NEXT."
  (declare (type list nodes))
  (let ((entry (%nfa-node nfa (first nodes) next)))
    (dolist (node (rest nodes) entry)
      (setf entry (%nfa-state nfa :split nil entry
                              (%nfa-node nfa node next))))))

(defun %nfa-node (nfa node next)
  "Add the states of NODE, followed by NEXT.  Return the first of them."
  (declare (type list node))
  (ecase (first node)
    (:char (%literal nfa (second node) next))
    (:any (%character nfa (constantly t) t next))
    (:set (%set nfa (second node) next))
    (:syntax (%syntax nfa (second node) t next))
    (:not-syntax (%syntax nfa (second node) nil next))
    (:assert (%nfa-state nfa :assert (second node) next))
    (:backref (%nfa-star nfa '(:any) next))
    (:empty next)
    (:group (%nfa-node nfa (third node) next))
    (:seq (loop for part in (reverse (rest node))
                do (setf next (%nfa-node nfa part next))
                finally (return next)))
    (:alt (%nfa-choice nfa (rest node) next))
    (:repeat (%nfa-repeat nfa (second node) (third node) (fourth node)
                          next))))

(defun build-nfa (ast case-fold utf8)
  "The automaton of the parsed regexp AST, and its first state, or nil if it
would be too large.  CASE-FOLD and UTF8 are as the regexp was compiled."
  (catch 'too-large
    (let ((nfa (make-nfa :case-fold (and case-fold t) :utf8 (and utf8 t))))
      (values nfa
              (%nfa-node nfa ast (%nfa-state nfa :match nil -1))))))

;;; regex-nfa.cl ends here
