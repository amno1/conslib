;;; regex-dfa.cl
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

;;; A lazy DFA that finds the next line a regexp may match.  Its states are
;;; made as the input reaches them, and kept in a table of a fixed size.
;;;
;;; The ideas are those of GNU's dfa.c, which scans many lines at once and
;;; leaves what it cannot settle to another engine, and of the lazy DFA of
;;; Rust's regex-automata, which clears its states when they no longer fit and
;;; sees a match one byte late, so that what follows can decide $ and \b.

;;; Code:

(in-package #:cons-rg)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +dfa-table-size+ (ash 1 19)
  "The most entries a transition table grows to: 2 MiB.")

(defconstant +dfa-first-size+ 4096
  "The entries a transition table begins with.")

(defconstant +dfa-unknown+ 0)
(defconstant +dfa-match+ 1)

(defstruct (line-dfa (:conc-name dfa-) (:copier nil)
                     (:constructor %make-line-dfa))
  "The states made so far.  A state is a row of TABLE, and is known there by
where the row begins, plus two."
  (nfa nil :type nfa)
  (start 0 :type fixnum)
  ;; bytes that no state tells apart share a column
  (classes (make-array 256 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (256)))
  (width 1 :type (integer 1 256))
  (table (make-array 0 :element-type '(unsigned-byte 32))
   :type u32-vector)
  (limit +dfa-table-size+ :type fixnum)
  ;; for each row: the context, then the automaton's states
  (rows (make-array 64 :adjustable t :fill-pointer 0) :type vector)
  (numbers (make-hash-table :test 'equal) :type hash-table)
  ;; bytes scanned and states made since the table was last cleared
  (scanned 0 :type fixnum)
  (clears 0 :type fixnum))

;;; Byte classes

(defun %same-column-p (nfa one other)
  "True if no state of NFA tells the bytes ONE and OTHER apart."
  (declare (type nfa nfa)
           (type (unsigned-byte 8) one other))
  (flet ((context (byte)
           (cond ((= byte 10) :newline)
                 ((>= byte 128) :high)
                 ((word-code-p byte nil) :word)
                 (t :other))))
    (and (eq (context one) (context other))
         (loop for kind across (nfa-kinds nfa)
               for arg across (nfa-args nfa)
               always (or (not (eq kind :byte))
                          (= (sbit (the simple-bit-vector arg) one)
                             (sbit (the simple-bit-vector arg) other)))))))

(defun %byte-classes (nfa classes)
  "Number the columns of the bytes in CLASSES.  Return how many there are."
  (declare (type (simple-array (unsigned-byte 8) (256)) classes))
  (let ((firsts '()))
    (dotimes (byte 256 (length firsts))
      (let ((same (find-if (lambda (first) (%same-column-p nfa byte first))
                           firsts)))
        (cond (same (setf (aref classes byte) (aref classes same)))
              (t (setf (aref classes byte) (length firsts))
                 (setf firsts (append firsts (list byte)))))))))

(defun make-line-dfa (regexp &optional (size +dfa-table-size+) backward)
  "A DFA for REGEXP, or nil if it would be too large.  SIZE is how many entries
its transition table may grow to.  It is for one thread.  If BACKWARD, it
reads from where a match ends towards where it begins."
  (declare (type compiled-regexp regexp)
           (type fixnum size))
  (multiple-value-bind (nfa start)
      (build-nfa (re-ast regexp) (re-case-fold regexp) (re-utf8 regexp)
                 backward)
    (when nfa
      (let* ((classes (make-array 256 :element-type '(unsigned-byte 8)))
             (dfa (%make-line-dfa
                   :nfa nfa
                   :start start
                   :classes classes
                   :width (%byte-classes nfa classes)
                   :table (make-array (min size +dfa-first-size+)
                                      :element-type '(unsigned-byte 32)
                                      :initial-element +dfa-unknown+)
                   :limit size)))
        (%clear-states dfa)
        dfa))))

;;; States

(defun %holds-p (assertion before after)
  "True if ASSERTION holds between BEFORE and AFTER, which are :newline, for
a line's edge, :word, :other or :high."
  (let ((word-before (eq before :word))
        (word-after (eq after :word))
        ;; whether a high byte is part of a word is not looked into
        (unsure (or (eq before :high) (eq after :high))))
    (case assertion
      ((:bol :bos) (eq before :newline))
      ((:eol :eos) (eq after :newline))
      (:wordbound (or unsure (not (eq word-before word-after))))
      (:notwordbound (or unsure (eq word-before word-after)))
      (:wordbeg (or unsure (and word-after (not word-before))))
      (:wordend (or unsure (and word-before (not word-after))))
      (t t))))

(defun %closure (nfa states before after)
  "The states that take a byte, reached from STATES between BEFORE and AFTER.
The second value is true if the match state is reached."
  (declare (type nfa nfa)
           (type list states))
  (let ((seen (make-hash-table))
        (found '())
        (matched nil))
    (loop while states
          do (let ((state (pop states)))
               (unless (gethash state seen)
                 (setf (gethash state seen) t)
                 (ecase (aref (nfa-kinds nfa) state)
                   (:byte (push state found))
                   (:match (setf matched t))
                   (:split (push (aref (nfa-next nfa) state) states)
                           (push (aref (nfa-other nfa) state) states))
                   (:assert (when (%holds-p (aref (nfa-args nfa) state)
                                            before after)
                              (push (aref (nfa-next nfa) state)
                                    states)))))))
    (values found matched)))

(defun %state-key (context states)
  "A name for the set of STATES after a byte of CONTEXT."
  (let ((key (make-string (1+ (length states)))))
    (setf (char key 0) (char (symbol-name context) 0))
    (loop for state of-type fixnum in (sort (copy-list states) #'<)
          for i fixnum from 1
          do (setf (char key i) (code-char state)))
    key))

(defun %add-row (dfa context states)
  "The table entry of the state made of CONTEXT and STATES."
  (declare (type line-dfa dfa))
  (let ((key (%state-key context states)))
    (or (gethash key (dfa-numbers dfa))
        (let ((entry (+ 2 (* (length (dfa-rows dfa)) (dfa-width dfa)))))
          (vector-push-extend (cons context states) (dfa-rows dfa))
          (setf (gethash key (dfa-numbers dfa)) entry)))))

(defun %clear-states (dfa)
  "Forget every state but the one a line begins in, which is the first row."
  (declare (type line-dfa dfa))
  (fill (dfa-table dfa) +dfa-unknown+)
  (clrhash (dfa-numbers dfa))
  (setf (fill-pointer (dfa-rows dfa)) 0
        (dfa-scanned dfa) 0)
  (let ((start (list (dfa-start dfa))))
    (%add-row dfa :newline start)
    ;; reading backwards begins after a match, whatever follows it, and
    ;; ends in the state that has nowhere to go
    (when (nfa-backward (dfa-nfa dfa))
      (%add-row dfa :word start)
      (%add-row dfa :other start)
      (%add-row dfa :high start)
      (%add-row dfa :other '()))))

(defun %byte-context (byte)
  (declare (type (unsigned-byte 8) byte))
  (cond ((= byte 10) :newline)
        ((>= byte 128) :high)
        ((word-code-p byte nil) :word)
        (t :other)))

(declaim (inline %dead-entry))
(defun %dead-entry (dfa)
  "The entry of the state from which nothing matches, reading backwards."
  (declare (type line-dfa dfa))
  (+ 2 (* 4 (dfa-width dfa))))

(defun %next-entry (dfa entry byte)
  "What the state ENTRY becomes on BYTE: another entry, or +DFA-MATCH+."
  (declare (type line-dfa dfa)
           (type fixnum entry)
           (type (unsigned-byte 8) byte))
  (let* ((nfa (dfa-nfa dfa))
         (row (aref (dfa-rows dfa) (floor (- entry 2) (dfa-width dfa))))
         (after (%byte-context byte)))
    (multiple-value-bind (takers matched)
        (%closure nfa (cdr row) (car row) after)
      (cond (matched +dfa-match+)
            ((eq after :newline)
             (if (nfa-backward nfa) (%dead-entry dfa) 2))
            (t (let ((states
                       (loop for state in takers
                             when (= 1 (sbit (the simple-bit-vector
                                                  (aref (nfa-args nfa) state))
                                             byte))
                               collect (aref (nfa-next nfa) state))))
                 (cond ((not (nfa-backward nfa))
                        ;; a match may begin at any byte
                        (%add-row dfa after (adjoin (dfa-start dfa) states)))
                       (states (%add-row dfa after states))
                       (t (%dead-entry dfa)))))))))

(defun %full-p (dfa)
  "True if the table of DFA may have no room for another state."
  (declare (type line-dfa dfa))
  (> (* (+ 2 (length (dfa-rows dfa))) (dfa-width dfa))
     (length (dfa-table dfa))))

(defun %grow-table (dfa)
  "Make the table of DFA twice as large."
  (declare (type line-dfa dfa))
  (let ((table (dfa-table dfa)))
    (setf (dfa-table dfa)
          (replace (make-array (min (dfa-limit dfa) (* 2 (length table)))
                               :element-type '(unsigned-byte 32)
                               :initial-element +dfa-unknown+)
                   table))))

(defun %make-transition (dfa entry byte)
  "Fill in the transition of ENTRY on BYTE and return it, or nil if the table
had to be cleared so often that the DFA is not worth it."
  (declare (type line-dfa dfa)
           (type fixnum entry)
           (type (unsigned-byte 8) byte))
  (when (and (%full-p dfa) (< (length (dfa-table dfa)) (dfa-limit dfa)))
    (%grow-table dfa))
  (when (%full-p dfa)
    ;; keep the state we are in
    (let ((row (aref (dfa-rows dfa) (floor (- entry 2) (dfa-width dfa)))))
      (when (and (> (incf (dfa-clears dfa)) 3)
                 (< (dfa-scanned dfa) (* 10 (length (dfa-rows dfa)))))
        (return-from %make-transition nil))
      (%clear-states dfa)
      (setf entry (%add-row dfa (car row) (cdr row)))))
  (let ((column (aref (dfa-classes dfa) byte)))
    (setf (aref (dfa-table dfa) (+ entry -2 column))
          (%next-entry dfa entry byte))))

;;; Search

(defun %run-dfa (dfa sap start end)
  "Run DFA over SAP[START..END).  Return where it stopped and the entry there:
+DFA-MATCH+ at a match, a state's if END was reached, nil if it gave up."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((table (dfa-table dfa))
        (classes (dfa-classes dfa))
        (entry 2)
        (at start))
    (declare (type fixnum entry at))
    (loop while (< at end)
          do (let* ((byte (sb-sys:sap-ref-8 sap at))
                    (next (aref table (+ entry -2 (aref classes byte)))))
               (when (= next +dfa-unknown+)
                 (let ((made (%make-transition dfa entry byte)))
                   (unless made
                     (return-from %run-dfa (values at nil)))
                   ;; the table may have been replaced
                   (setf next made
                         table (dfa-table dfa))))
               (when (= next +dfa-match+)
                 (return-from %run-dfa (values at +dfa-match+)))
               (setf entry next)
               (incf at)))
    (values at entry)))

(defun dfa-search (dfa sap start end)
  "Look in SAP[START..END), whose lines end with newlines but maybe the last,
for a line the regexp of DFA may match.  START begins a line.

Return a position in the first such line, or END if there is none.  Return nil
if the DFA gave up, and cannot tell."
  (declare (type line-dfa dfa)
           (type fixnum start end))
  (multiple-value-bind (at entry) (%run-dfa dfa sap start end)
    (declare (type fixnum at))
    (incf (dfa-scanned dfa) (- at start))
    (cond ((not entry) nil)
          ((= (the fixnum entry) +dfa-match+) at)
          ;; the last line has no newline to show its end
          ((and (> end start)
                (/= (sb-sys:sap-ref-8 sap (1- end)) 10)
                (= (%next-entry dfa entry 10) +dfa-match+))
           (1- end))
          (t end))))

;;; regex-dfa.cl ends here
