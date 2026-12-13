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

(defconstant +dfa-first-window+ 512
  "The bytes scanned in one piece after a match.")

(defconstant +dfa-last-window+ (* 64 1024)
  "The most bytes scanned as four pieces side by side.")

(defconstant +dfa-unknown+ 0)
(defconstant +dfa-match+ 1)

(defstruct (line-dfa (:conc-name dfa-) (:copier nil)
                     (:constructor %make-line-dfa))
  "The states made so far.  A state is a row of TABLE, and is known there by
where the row begins, plus two."
  (nfa nil :type nfa)
  (start 0 :type fixnum)
  ;; a match found in an ASCII line is one the engine would find
  (exact nil :type boolean)
  ;; bytes that no state tells apart share a column
  (classes (make-array 256 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (256)))
  (width 1 :type (integer 1 256))
  (table (make-array 0 :element-type '(unsigned-byte 32))
   :type u32-vector)
  (limit +dfa-table-size+ :type fixnum)
  ;; how far to look at a time, more the longer nothing has matched
  (window +dfa-first-window+ :type fixnum)
  ;; for each row: the context, then the automaton's states
  (rows (make-array 64 :adjustable t :fill-pointer 0) :type growable-vector)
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
                   :exact (not (%has-backref-p (re-ast regexp)))
                   :classes classes
                   :width (%byte-classes nfa classes)
                   :table (make-array (min size +dfa-first-size+)
                                      :element-type '(unsigned-byte 32)
                                      :initial-element +dfa-unknown+)
                   :limit size)))
        (%clear-states dfa)
        dfa))))

;;; States

(defun %holdsp (assertion before after)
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
                   (:assert (when (%holdsp (aref (nfa-args nfa) state)
                                           before after)
                              (push (aref (nfa-next nfa) state)
                                    states)))))))
    (values found matched)))

(defun %state-key (context states)
  "A name for the set of STATES after a byte of CONTEXT."
  (declare (type symbol context)
           (type list states))
  (let ((key (make-string (1+ (length states)))))
    (setf (char key 0) (char (symbol-name context) 0))
    (loop for state of-type fixnum in (sort (copy-list states) #'<)
          for i fixnum from 1
          do (setf (char key i) (code-char state)))
    key))

(declaim (ftype (function (line-dfa symbol list)
                          (values (unsigned-byte 32) &optional))
                %add-row))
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

(declaim (inline %byte-context))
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

(declaim (ftype (function (line-dfa (unsigned-byte 32) (unsigned-byte 8))
                          (values (unsigned-byte 32) &optional))
                %next-entry))
(declaim (inline %entry-row))
(defun %entry-row (dfa entry)
  "The row of DFA that the state ENTRY is."
  (declare (type line-dfa dfa)
           (type (integer 2 #xFFFFFFFF) entry))
  (aref (dfa-rows dfa) (floor (- entry 2) (dfa-width dfa))))

(defun %next-entry (dfa entry byte)
  "What the state ENTRY becomes on BYTE: another entry, or +DFA-MATCH+."
  (declare (type line-dfa dfa)
           (type (unsigned-byte 32) entry)
           (type (unsigned-byte 8) byte))
  (let* ((nfa (dfa-nfa dfa))
         (row (%entry-row dfa entry))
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

(declaim (inline %fullp))
(defun %fullp (dfa)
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

(declaim (ftype (function (line-dfa (unsigned-byte 32) (unsigned-byte 8))
                          (values (or null (unsigned-byte 32)) &optional))
                %make-transition))
(defun %make-transition (dfa entry byte)
  "Fill in the transition of ENTRY on BYTE and return it, or nil if the table
had to be cleared so often that the DFA is not worth it."
  (declare (type line-dfa dfa)
           (type (unsigned-byte 32) entry)
           (type (unsigned-byte 8) byte))
  (when (and (%fullp dfa) (< (length (dfa-table dfa)) (dfa-limit dfa)))
    (%grow-table dfa))
  (when (%fullp dfa)
    ;; keep the state we are in
    (let ((row (%entry-row dfa entry)))
      (when (and (> (incf (dfa-clears dfa)) 3)
                 (< (dfa-scanned dfa) (* 10 (length (dfa-rows dfa)))))
        (return-from %make-transition nil))
      (%clear-states dfa)
      (setf entry (%add-row dfa (car row) (cdr row)))))
  (let ((column (aref (dfa-classes dfa) byte)))
    (setf (aref (dfa-table dfa) (+ entry -2 column))
          (%next-entry dfa entry byte))))

;;; A DFA for another thread

(defconstant +dfa-fork-rows+ 4096
  "The most states that are worth copying for another thread.")

(defun fork-line-dfa (dfa)
  "A DFA of the regexp of DFA, for another thread.  It begins with the states
DFA has made, unless there are so many that they are unlikely to come again."
  (declare (type line-dfa dfa))
  (let* ((count (length (dfa-rows dfa)))
         (copy (%make-line-dfa
                :nfa (dfa-nfa dfa)
                :start (dfa-start dfa)
                :exact (dfa-exact dfa)
                :classes (dfa-classes dfa)
                :width (dfa-width dfa)
                :limit (dfa-limit dfa))))
    (cond ((> count +dfa-fork-rows+)
           (setf (dfa-table copy)
                 (make-array (min (dfa-limit dfa) +dfa-first-size+)
                             :element-type '(unsigned-byte 32)
                             :initial-element +dfa-unknown+))
           (%clear-states copy))
          (t
           (setf (dfa-table copy) (copy-seq (dfa-table dfa))
                 (dfa-rows copy) (make-array (max 64 count) :adjustable t
                                                            :fill-pointer count))
           (replace (dfa-rows copy) (dfa-rows dfa))
           (maphash (lambda (key entry)
                      (setf (gethash key (dfa-numbers copy)) entry))
                    (dfa-numbers dfa))))
    copy))

;;; Search

(defun %run-dfa (dfa sap start end &optional (entry 2))
  "Run DFA over SAP[START..END), beginning in the state ENTRY.  Return where it
stopped and the entry there: +DFA-MATCH+ at a match, a state's if END was
reached, nil if it gave up."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end entry))
  (let ((table (dfa-table dfa))
        (classes (dfa-classes dfa))
        (at start))
    (declare (type fixnum at))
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

;;; Four pieces side by side
;;;
;;; Each step of the DFA waits for the one before it, so a processor has time
;;; to spare, which the steps of other lines can use.  The input is cut into
;;; four pieces at ends of lines, and a byte of each is taken in turn.

(defstruct (lanes (:conc-name lane-) (:copier nil) (:predicate nil))
  "Where each of the four pieces is, where it ends, and its state."
  (at (make-array 4 :element-type 'fixnum) :type (simple-array fixnum (4)))
  (end (make-array 4 :element-type 'fixnum) :type (simple-array fixnum (4)))
  (entry (make-array 4 :element-type 'fixnum :initial-element 2)
   :type (simple-array fixnum (4))))

(defun %cut (sap start stop)
  "Return the four pieces of the lines SAP[START..STOP)."
  (declare (type sb-sys:system-area-pointer sap)
           (type (unsigned-byte 48) start stop))
  (let ((lanes (make-lanes))
        (size (floor (the (unsigned-byte 48) (- stop start)) 4))
        (from start))
    (declare (type (unsigned-byte 48) size from))
    (dotimes (i 4 lanes)
      (let* ((aim (min stop (max from (+ start (* (1+ i) size)))))
             (newline (if (< i 3)
                          (simd-find-u8-sap-forward sap aim stop 10)
                          -1))
             (to (if (< newline 0) stop (1+ newline))))
        (declare (type (unsigned-byte 48) aim to)
                 (type fixnum newline))
        (setf (aref (lane-at lanes) i) from
              (aref (lane-end lanes) i) to
              from to)))))

(defun %steps-left (lanes)
  "The bytes that all four pieces still have."
  (declare (type lanes lanes))
  (loop for i of-type fixnum below 4
        minimize (the fixnum (- (aref (lane-end lanes) i)
                                (aref (lane-at lanes) i)))))

(defun %side-by-side (dfa sap lanes)
  "Step the four pieces of LANES while all are in states made before and none
has matched or ended."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type lanes lanes))
  (let* ((table (dfa-table dfa))
         (classes (dfa-classes dfa))
         (i (aref (lane-at lanes) 0))
         (j (aref (lane-at lanes) 1))
         (k (aref (lane-at lanes) 2))
         (l (aref (lane-at lanes) 3))
         (a (aref (lane-entry lanes) 0))
         (b (aref (lane-entry lanes) 1))
         (c (aref (lane-entry lanes) 2))
         (d (aref (lane-entry lanes) 3)))
    (declare (type fixnum i j k l a b c d))
    (macrolet ((next (entry at)
                 `(aref table (+ ,entry -2
                                 (aref classes (sb-sys:sap-ref-8 sap ,at))))))
      (loop repeat (the fixnum (%steps-left lanes))
            do (let ((w (next a i))
                     (x (next b j))
                     (y (next c k))
                     (z (next d l)))
                 (when (or (<= w +dfa-match+) (<= x +dfa-match+)
                           (<= y +dfa-match+) (<= z +dfa-match+))
                   (return))
                 (setf a w b x c y d z)
                 (incf i) (incf j) (incf k) (incf l))))
    (setf (aref (lane-at lanes) 0) i
          (aref (lane-at lanes) 1) j
          (aref (lane-at lanes) 2) k
          (aref (lane-at lanes) 3) l
          (aref (lane-entry lanes) 0) a
          (aref (lane-entry lanes) 1) b
          (aref (lane-entry lanes) 2) c
          (aref (lane-entry lanes) 3) d)))

(defun %finish-lanes (dfa sap lanes count)
  "Run the first COUNT pieces of LANES to their ends, one after another.  Return
where the first of them matched and +DFA-MATCH+, or else where the last ended
and its state, which is nil if the DFA gave up."
  (declare (type line-dfa dfa)
           (type lanes lanes)
           (type (integer 0 4) count))
  (let ((at 0)
        (entry 2)
        (clears (dfa-clears dfa)))
    (declare (type fixnum at clears))
    (dotimes (i count (values at entry))
      ;; a cleared table has forgotten the states of the other pieces
      (unless (= clears (dfa-clears dfa))
        (return (values (aref (lane-at lanes) i) nil)))
      (multiple-value-setq (at entry)
        (%run-dfa dfa sap (aref (lane-at lanes) i) (aref (lane-end lanes) i)
                  (aref (lane-entry lanes) i)))
      ;; the pieces after one that ends where the input does are empty, and
      ;; the state that counts at the end is its own
      (when (or (not entry)
                (= (the fixnum entry) +dfa-match+)
                (= (aref (lane-end lanes) i) (aref (lane-end lanes) 3)))
        (return (values at entry))))))

(defun %step-lanes (dfa sap lanes)
  "Take one byte of each of the pieces of LANES, making states as needed.
Return the number of a piece that matched, :lost if the states of LANES can no
longer be told, or nil."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type lanes lanes))
  (let ((clears (dfa-clears dfa)))
    (dotimes (i 4)
      (let* ((entry (aref (lane-entry lanes) i))
             (byte (sb-sys:sap-ref-8 sap (aref (lane-at lanes) i)))
             (next (aref (dfa-table dfa)
                         (+ entry -2 (aref (dfa-classes dfa) byte)))))
        (when (= next +dfa-unknown+)
          (setf next (%make-transition dfa entry byte))
          (unless (and next (= clears (dfa-clears dfa)))
            (return-from %step-lanes :lost)))
        (when (= next +dfa-match+)
          (return-from %step-lanes i))
        (setf (aref (lane-entry lanes) i) next)
        (incf (aref (lane-at lanes) i))))))

(defun %run-window (dfa sap start stop)
  "As %RUN-DFA over the lines SAP[START..STOP), four pieces at a time."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start stop))
  (let ((lanes (%cut sap start stop)))
    (declare (dynamic-extent lanes))
    (loop
      (%side-by-side dfa sap lanes)
      (when (zerop (the fixnum (%steps-left lanes)))
        (return (%finish-lanes dfa sap lanes 4)))
      (let ((event (%step-lanes dfa sap lanes)))
        (cond ((eq event :lost)
               (return (%run-dfa dfa sap start stop)))
              (event
               ;; only a match in an earlier piece comes before this one
               (let ((match (aref (lane-at lanes) event)))
                 (multiple-value-bind (at entry)
                     (%finish-lanes dfa sap lanes event)
                   (return (if (and (plusp (the fixnum event))
                                    (or (not entry)
                                        (= (the fixnum entry) +dfa-match+)))
                               (values at entry)
                               (values match +dfa-match+)))))))))))

(defun %window-end (sap start end size)
  "Where the line ends that is SIZE bytes or more past START, or END."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end size))
  (if (<= (- end start) size)
      end
      (let ((newline (simd-find-u8-sap-forward sap (the fixnum (+ start size))
                                                 end 10)))
        (declare (type fixnum newline))
        (if (< newline 0) end (1+ newline)))))

(defun dfa-search (dfa sap start end)
  "Look in SAP[START..END), whose lines end with newlines but maybe the last,
for a line the regexp of DFA may match.  START begins a line.

Return a position in the first such line, or END if there is none.  Return nil
if the DFA gave up, and cannot tell."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((from start))
    (declare (type fixnum from))
    (loop
      (let* ((size (dfa-window dfa))
             (stop (%window-end sap from end size)))
        (declare (type fixnum size stop))
        (multiple-value-bind (at entry)
            (if (> size +dfa-first-window+)
                (%run-window dfa sap from stop)
                (%run-dfa dfa sap from stop))
          (declare (type fixnum at))
          (incf (dfa-scanned dfa) (max 0 (- at from)))
          (unless entry
            (return nil))
          (when (= (the fixnum entry) +dfa-match+)
            (setf (dfa-window dfa) +dfa-first-window+)
            (return at))
          (setf (dfa-window dfa) (min +dfa-last-window+ (* 2 size)))
          (when (= stop end)
            ;; the last line has no newline to show its end
            (return (if (and (> end start)
                             (/= (sb-sys:sap-ref-8 sap (1- end)) 10)
                             (= (%next-entry dfa entry 10) +dfa-match+))
                        (1- end)
                        end)))
          (setf from stop))))))

;;; Certainty

(defun %asciip (sap start end)
  "True if SAP[START..END) holds ASCII bytes only."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((at start))
    (declare (type fixnum at))
    (loop while (<= (+ at 8) end)
          do (when (logtest (sb-sys:sap-ref-64 sap at) #x8080808080808080)
               (return-from %asciip nil))
             (incf at 8))
    (loop while (< at end)
          do (when (>= (sb-sys:sap-ref-8 sap at) 128)
               (return-from %asciip nil))
             (incf at))
    t))

(defun dfa-certain-p (dfa sap start end)
  "True if a match that DFA finds in the line SAP[START..END) is certain, so
that the engine need not confirm it."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (and (dfa-exact dfa)
       (%asciip sap start end)))

;;; regex-dfa.cl ends here
