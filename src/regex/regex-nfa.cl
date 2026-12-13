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
  (kinds (make-array 64 :adjustable t :fill-pointer 0) :type growable-vector)
  (args (make-array 64 :adjustable t :fill-pointer 0) :type growable-vector)
  (next (make-array 64 :adjustable t :fill-pointer 0) :type growable-vector)
  (other (make-array 64 :adjustable t :fill-pointer 0) :type growable-vector)
  (case-fold nil :type boolean)
  (utf8 t :type boolean)
  ;; the automaton reads from right to left
  (backward nil :type boolean))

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
    ;; read backwards, the first byte of a character comes last
    (setf (aref (nfa-next nfa) again)
          (%bytes nfa #x80 (if (nfa-backward nfa) #xFF #xBF) again))
    (%bytes nfa #x80 #xFF again)))

(defun %character (nfa ascii high next)
  "States that take the ASCII bytes satisfying ASCII, or, if HIGH, a
character that is not ASCII."
  (declare (type function ascii))
  (let ((one (%nfa-state nfa :byte
                         (%byte-set (lambda (byte)
                                      (declare (type (unsigned-byte 8) byte))
                                      (and (< byte 128) (/= byte 10)
                                           (funcall ascii byte))))
                         next)))
    (if high
        (%nfa-state nfa :split nil one (%high-run nfa next))
        one)))

(defun %folds (nfa code)
  "The ASCII codes that CODE stands for, given the case folding of NFA."
  (declare (type (integer 0 127) code))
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
                       (lambda (byte)
                         (declare (type (unsigned-byte 8) byte))
                         (member byte codes))
                       (and (nfa-case-fold nfa)
                            (alpha-char-p (code-char code)))
                       next)))
        ((nfa-case-fold nfa) (%high-run nfa next))
        (t (loop with bytes = (code-to-utf8-bytes code (nfa-utf8 nfa))
                 for byte in (if (nfa-backward nfa)
                                 bytes
                                 (reverse bytes))
                 do (setf next (%bytes nfa byte byte next))
                 finally (return next)))))

(defconstant +ascii-classes+ (logior (ash 1 4) (ash 1 11))
  "The classes digit and xdigit, which hold ASCII characters only.")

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
                  (logtest (cs-class-mask charset) (lognot +ascii-classes+))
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

(defun %repeatingp (node)
  "True if something in NODE may be repeated more than once."
  (declare (type list node))
  (case (first node)
    (:group (%repeatingp (third node)))
    ((:seq :alt) (some #'%repeatingp (rest node)))
    (:repeat (let ((most (fourth node)))
               (declare (type fixnum most))
               (or (< most 0)
                   (> most 1)
                   (%repeatingp (second node)))))))

(declaim (inline regexp-repeats-p))
(defun regexp-repeats-p (regexp)
  "True if REGEXP may repeat something more than once."
  (declare (type compiled-regexp regexp))
  (and (%repeatingp (re-ast regexp)) t))

(defun %empty-at-p (node edge)
  "True if NODE matches the empty string wherever EDGE holds, which is :bol or
:eol."
  (declare (type list node))
  (case (first node)
    (:seq (loop for part in (rest node)
                always (%empty-at-p part edge)))
    (:alt (loop for part in (rest node)
                thereis (%empty-at-p part edge)))
    (:group (%empty-at-p (third node) edge))
    (:repeat (or (zerop (the fixnum (third node)))
                 (%empty-at-p (second node) edge)))
    (:assert (or (eq (second node) edge)
                 (eq (second node) (if (eq edge :bol) :bos :eos))))
    (:empty t)))

(declaim (inline regexp-every-line-p))
(defun regexp-every-line-p (regexp)
  "True if REGEXP matches in every line there is."
  (declare (type compiled-regexp regexp))
  (let ((ast (re-ast regexp)))
    (or (%empty-at-p ast :bol)
        (%empty-at-p ast :eol))))

(declaim (inline regexp-empty-line-p))
(defun regexp-empty-line-p (regexp)
  "True if REGEXP is ^$, which matches the empty lines and no others."
  (declare (type compiled-regexp regexp))
  (equal (re-ast regexp) '(:seq (:assert :bol) (:assert :eol))))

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
      ;; A copy is left out by itself, not with all that follow, so what the
      ;; automaton may do from an earlier start it may from a later one too,
      ;; and the DFA need not tell them apart.
      (loop repeat (- high low)
            do (setf next (%nfa-state nfa :split nil
                                      (%nfa-node nfa body next) next))))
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

(defun %reversed (node)
  "The tree NODE with everything in the opposite order."
  (declare (type list node))
  (case (first node)
    (:seq (cons :seq (reverse (mapcar #'%reversed (rest node)))))
    (:alt (cons :alt (mapcar #'%reversed (rest node))))
    (:group (list :group (second node) (%reversed (third node))))
    (:repeat (list* :repeat (%reversed (second node)) (cddr node)))
    (:assert (list :assert (case (second node)
                             (:bol :eol)
                             (:eol :bol)
                             (:bos :eos)
                             (:eos :bos)
                             (:wordbeg :wordend)
                             (:wordend :wordbeg)
                             (t (second node)))))
    (t node)))

(defun build-nfa (ast case-fold utf8 &optional backward)
  "The automaton of the parsed regexp AST, and its first state, or nil if it
would be too large.  CASE-FOLD and UTF8 are as the regexp was compiled.  The
automaton reads from right to left if BACKWARD."
  (catch 'too-large
    (let ((nfa (make-nfa :case-fold (and case-fold t) :utf8 (and utf8 t)
                         :backward (and backward t))))
      (values nfa
              (%nfa-node nfa
                         (if backward (%reversed ast) ast)
                         (%nfa-state nfa :match nil -1))))))

;;; regex-nfa.cl ends here
