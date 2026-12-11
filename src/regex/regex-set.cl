;;;; regex-set.cl --- many strings searched for at once
;;;; Copyright (C) 2026  Arthur Miller

;;;; This program is free software; you can redistribute it and/or modify
;;;; it under the terms of the GNU General Public License as published by
;;;; the Free Software Foundation, either version 3 of the License, or
;;;; (at your option) any later version.
;;;;
;;;; This program is distributed in the hope that it will be useful,
;;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;;; GNU General Public License for more details.
;;;;
;;;; You should have received a copy of the GNU General Public License
;;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; The Aho-Corasick automaton.  States are numbered by depth.  The shallow ones,
;;; where a search mostly is, have rows in a full table.  The others have the
;;; list of their children and the state to try next.  A state is handed about
;;; as an offset: of its row, or past the table, its place among the others.

(in-package :cons-rg)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +set-dense-limit+ (ash 1 20)
  "The most entries the full table has: 4 MiB.")

(defconstant +set-max-states+ (ash 1 23)
  "The most states the strings of a set may make.")

(defconstant +set-accept+ (ash 1 31)
  "The bit of a transition that says a string ends where it leads.")

(deftype set-index ()
  "A state, an offset in the table, or a position in a string."
  '(integer 0 #.(ash 1 30)))

(deftype set-entry ()
  "A transition: a set-index, with +SET-ACCEPT+ or without."
  '(unsigned-byte 32))

(deftype set-vector ()
  "A vector of states or transitions."
  '(simple-array (unsigned-byte 32) (*)))

(defstruct (string-set (:conc-name set-) (:constructor %make-set)
                       (:copier nil) (:predicate nil))
  "A table that finds any of many strings.  Threads may share it."
  (classes nil :type (simple-array (unsigned-byte 8) (256)))
  (width 1 :type (integer 1 256))
  ;; the full rows: how many, how long all of them are, and the entries
  (dense-count 1 :type set-index)
  (dense-end 1 :type set-index)
  (dense nil :type set-vector)
  ;; the children of state S are those from (START S) to before (START (1+ S))
  (start nil :type set-vector)
  (edges nil :type (simple-array (unsigned-byte 8) (*)))
  ;; the state to try next, for those without a row
  (fail nil :type set-vector)
  (accepts nil :type simple-bit-vector)
  (ends nil :type simple-bit-vector)
  (longest 0 :type set-index))

(defun %words (size)
  "SIZE zeros of 32 bits."
  (declare (type set-index size))
  (make-array size :element-type '(unsigned-byte 32) :initial-element 0))

(defun %octets (size)
  "SIZE zeros of 8 bits."
  (declare (type set-index size))
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

(defun %flags (size)
  "SIZE zero bits."
  (declare (type set-index size))
  (make-array size :element-type 'bit :initial-element 0))

;;; The strings

(defun %set-literal (codes case-fold utf8)
  "The bytes of CODES, or nil if they cannot be one of a set: if there are
none, one is a newline, or CASE-FOLD is set and one is not ASCII."
  (when (and codes
             (not (member 10 codes))
             (or (not case-fold)
                 (every (lambda (code) (< (the fixnum code) 128)) codes)))
    (make-literal codes case-fold utf8)))

(defun %whole-literal (branch case-fold utf8)
  "The bytes of BRANCH if it is one string and nothing else, or nil."
  (let ((items (flatten-node branch)))
    (when (every #'char-item-p items)
      (%set-literal (mapcar #'second items) case-fold utf8))))

;;; The tree, as it is made: each state has a first child and a next sibling

(defstruct (set-tree (:conc-name tree-) (:copier nil) (:predicate nil))
  (child nil :type set-vector)
  (sibling nil :type set-vector)
  (class nil :type (simple-array (unsigned-byte 8) (*)))
  (ends nil :type simple-bit-vector)
  (count 1 :type set-index))

(defun %tree-child (tree state class)
  "The child of STATE in TREE on CLASS, which is added if there is none."
  (declare (type set-tree tree)
           (type set-index state)
           (type (unsigned-byte 8) class))
  (let ((child (tree-child tree))
        (sibling (tree-sibling tree)))
    (loop for at of-type set-index = (aref child state) then (aref sibling at)
          until (zerop at)
          when (= (aref (tree-class tree) at) class)
            do (return-from %tree-child at))
    (let ((new (tree-count tree)))
      (setf (aref (tree-class tree) new) class
            (aref sibling new) (aref child state)
            (aref child state) new
            (tree-count tree) (1+ new))
      new)))

(defun %make-tree (strings classes size)
  "The tree of STRINGS, which has at most SIZE states."
  (declare (type (simple-array (unsigned-byte 8) (256)) classes)
           (type set-index size))
  (let ((tree (make-set-tree :child (%words size) :sibling (%words size)
                             :class (%octets size) :ends (%flags size))))
    (dolist (string strings tree)
      (declare (type ub8-vector string))
      (let ((state 0))
        (declare (type set-index state))
        (loop for byte across string
              do (setf state (%tree-child tree state (aref classes byte))))
        (setf (sbit (tree-ends tree) state) 1)))))

(defun %number-states (tree)
  "The children's starts, the classes and the ends of the states of TREE,
numbered anew so that the children of each state follow one another."
  (declare (type set-tree tree))
  (let* ((count (tree-count tree))
         (start (%words (1+ count)))
         (edges (%octets count))
         (ends (%flags count))
         (old (%words count))
         (tail 1))
    (declare (type set-index count tail))
    (dotimes (state count)
      (setf (aref start state) tail)
      (loop for at of-type set-index = (aref (tree-child tree) (aref old state))
              then (aref (tree-sibling tree) at)
            until (zerop at)
            do (setf (aref old tail) at
                     (aref edges tail) (aref (tree-class tree) at)
                     (sbit ends tail) (sbit (tree-ends tree) at))
               (incf tail)))
    (setf (aref start count) tail)
    (values start edges ends)))

;;; Where to go on a byte that no child is for

(declaim (inline %child-of))
(defun %child-of (start edges state class)
  "The child of STATE on CLASS, or 0."
  (declare (type set-vector start)
           (type (simple-array (unsigned-byte 8) (*)) edges)
           (type set-index state)
           (type (unsigned-byte 8) class))
  (loop for at of-type set-index
          from (aref start state) below (aref start (1+ state))
        when (= (aref edges at) class)
          return at
        finally (return 0)))

(defun %link (set state child to)
  "Have CHILD of STATE go on at TO, and accept if either does."
  (declare (type string-set set)
           (type set-index state child to))
  (let ((accepts (set-accepts set)))
    (setf (aref (set-fail set) child) (if (zerop state) 0 to)
          (sbit accepts child) (logior (sbit (set-ends set) child)
                                       (if (zerop state) 0 (sbit accepts to))))))

(defun %fill-row (set state)
  "Fill the row of STATE with states, and link its children."
  (declare (type string-set set)
           (type set-index state))
  (let* ((dense (set-dense set))
         (width (set-width set))
         (row (* state width))
         (other (* (aref (set-fail set) state) width)))
    (declare (type set-index row other))
    (when (plusp state)
      (replace dense dense :start1 row :start2 other :end2 (+ other width)))
    (loop for child of-type set-index
            from (aref (set-start set) state)
              below (aref (set-start set) (1+ state))
          for class = (aref (set-edges set) child)
          do (%link set state child (aref dense (+ row class)))
             (setf (aref dense (+ row class)) child))))

(defun %next-state (set state class)
  "The state after STATE on CLASS, while the rows still hold states."
  (declare (type string-set set)
           (type set-index state)
           (type (unsigned-byte 8) class))
  (loop
    (when (< state (set-dense-count set))
      (return (aref (set-dense set) (+ (* state (set-width set)) class))))
    (let ((child (%child-of (set-start set) (set-edges set) state class)))
      (when (plusp child)
        (return child)))
    (setf state (aref (set-fail set) state))))

(defun %link-sparse (set state)
  "Link the children of STATE, which has no row."
  (declare (type string-set set)
           (type set-index state))
  (loop for child of-type set-index
          from (aref (set-start set) state)
            below (aref (set-start set) (1+ state))
        do (%link set state child
                  (%next-state set (aref (set-fail set) state)
                               (aref (set-edges set) child)))))

;;; From states to offsets

(declaim (inline %offset))
(defun %offset (set state)
  "The offset of STATE."
  (declare (type string-set set)
           (type set-index state))
  (let ((count (set-dense-count set)))
    (the set-index (if (< state count)
                       (* state (set-width set))
                       (+ (set-dense-end set) (- state count))))))

(declaim (inline %number))
(defun %number (set offset)
  "The state at OFFSET."
  (declare (type string-set set)
           (type set-index offset))
  (let ((end (set-dense-end set)))
    (the set-index (if (< offset end)
                       (floor offset (set-width set))
                       (+ (set-dense-count set) (- offset end))))))

(declaim (inline %entry))
(defun %entry (set state)
  "The transition that leads to STATE."
  (declare (type string-set set)
           (type set-index state))
  (logior (%offset set state)
          (if (= (sbit (set-accepts set) state) 1) +set-accept+ 0)))

(defun %encode (set)
  "Turn the states in the table and the links of SET into offsets."
  (declare (type string-set set))
  (let ((dense (set-dense set))
        (fail (set-fail set)))
    (dotimes (i (set-dense-end set))
      (setf (aref dense i) (%entry set (aref dense i))))
    (dotimes (state (length fail))
      (setf (aref fail state) (%offset set (aref fail state))))))

;;; Building

(defun %set-classes (strings case-fold)
  "Number the bytes that STRINGS use; return the numbers and how many.  The
number 0 is for the others, and no string holds a newline."
  (let ((classes (%octets 256))
        (count 1))
    (declare (type (integer 1 256) count))
    (dolist (string strings)
      (loop for byte across (the ub8-vector string)
            when (zerop (aref classes byte))
              do (setf (aref classes byte) count)
                 (incf count)))
    (when case-fold
      (loop for upper from 65 to 90
            do (setf (aref classes upper) (aref classes (+ upper 32)))))
    (values classes count)))

(defun %empty-set (tree classes width longest)
  "A set with the states of TREE, not yet linked."
  (declare (type (integer 1 256) width)
           (type set-index longest))
  (multiple-value-bind (start edges ends) (%number-states tree)
    (let* ((count (tree-count tree))
           (rows (min count (floor +set-dense-limit+ width))))
      (%make-set
       :classes classes :width width :longest longest
       :dense-count rows :dense-end (* rows width)
       :dense (%words (* rows width))
       :start start :edges edges :ends ends
       :fail (%words count) :accepts (%flags count)))))

(defun %build-set (strings case-fold)
  "The set of STRINGS, or nil if they are too long together."
  (let ((size 1)
        (longest 0))
    (declare (type set-index size longest))
    (dolist (string strings)
      (let ((length (length (the ub8-vector string))))
        (setf size (min +set-max-states+ (+ size length))
              longest (max longest length))))
    (when (< size +set-max-states+)
      (multiple-value-bind (classes width) (%set-classes strings case-fold)
        (let ((set (%empty-set (%make-tree strings classes size)
                               classes width longest)))
          (dotimes (state (set-dense-count set))
            (%fill-row set state))
          (loop for state of-type set-index
                  from (set-dense-count set) below (length (set-fail set))
                do (%link-sparse set state))
          (%encode set)
          set)))))

(defun make-string-set (strings &key case-fold (utf8 t))
  "A set of STRINGS, if there are too many for the prefilter and all can be in
one; otherwise nil."
  (when (nthcdr +re-teddy-max-literals+ strings)
    (let ((literals (loop for string in strings
                          for bytes = (%set-literal (map 'list #'char-code string)
                                                case-fold utf8)
                          unless bytes do (return-from make-string-set nil)
                          collect bytes)))
      (%build-set literals case-fold))))

(defun make-regexp-string-set (regexp)
  "A string set for REGEXP if it is a choice among many strings, or nil."
  (declare (type compiled-regexp regexp))
  (let ((branches (unwrap-top-alt (re-ast regexp)))
        (case-fold (re-case-fold regexp)))
    (when (nthcdr +re-teddy-max-literals+ branches)
      (let ((literals (loop for branch in branches
                            for bytes = (%whole-literal branch case-fold
                                                        (re-utf8 regexp))
                            unless bytes
                              do (return-from make-regexp-string-set nil)
                            collect bytes)))
        (%build-set literals case-fold)))))

;;; Searching

(defun %sparse-step (set offset class)
  "The transition from OFFSET, which has no row, on CLASS."
  (declare (type string-set set)
           (type set-index offset)
           (type (unsigned-byte 8) class))
  (let ((end (set-dense-end set))
        (state (%number set offset)))
    (declare (type set-index state))
    (loop
      (let ((child (%child-of (set-start set) (set-edges set) state class)))
        (when (plusp child)
          (return (%entry set child))))
      (let ((next (aref (set-fail set) state)))
        (declare (type set-index next))
        (when (< next end)
          (return (aref (set-dense set) (+ next class))))
        (setf state (%number set next))))))

(defun %past-rows (set sap at end entry)
  "Go on from ENTRY, got by the byte at AT and not a state with a row, until
there is such a state again.  Return where that byte is and the transition: one
with +SET-ACCEPT+, or the state with a row, or any if END is reached."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum at end)
           (type set-entry entry))
  (let ((classes (set-classes set))
        (dense-end (set-dense-end set)))
    (loop
      (when (or (>= entry +set-accept+) (< entry dense-end) (>= (1+ at) end))
        (return (values at entry)))
      (incf at)
      (setf entry (%sparse-step
                   set entry (aref classes (sb-sys:sap-ref-8 sap at)))))))

(defun %run-rows (set sap at end state)
  "Go on from STATE, which has a row, while the states have one.  Return the
place and transition that leave the rows, or END and the state there."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum at end)
           (type set-entry state))
  ;; no calls here, so that all of it stays in registers
  (let ((classes (set-classes set))
        (dense (set-dense set))
        (dense-end (set-dense-end set)))
    (loop while (< at end)
          do (setf state (aref dense (+ state
                                        (aref classes
                                              (sb-sys:sap-ref-8 sap at)))))
             (when (>= state dense-end)
               (return))
             (incf at))
    (values at state)))

(defun string-set-search (set sap start end)
  "Where the first string of SET to end in SAP[START..END) has its last byte,
or END if there is none."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((state 0)
        (at start))
    (declare (type set-entry state)
             (type fixnum at))
    (loop
      (multiple-value-setq (at state) (%run-rows set sap at end state))
      (when (>= at end)
        (return end))
      ;; a match, or a state without a row
      (multiple-value-setq (at state) (%past-rows set sap at end state))
      (when (>= state +set-accept+)
        (return at))
      (incf at))))

(defun string-set-match (set sap at limit)
  "Where the longest string of SET that begins at AT and ends by LIMIT ends,
or -1."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum at limit))
  (let ((classes (set-classes set))
        (state 0)
        (found -1))
    (declare (type set-index state)
             (type fixnum found))
    (loop for i of-type fixnum from at below limit
          do (setf state (%child-of (set-start set) (set-edges set) state
                                    (aref classes (sb-sys:sap-ref-8 sap i))))
             (when (zerop state)
               (return))
             (when (= (sbit (set-ends set) state) 1)
               (setf found (1+ i))))
    found))

(defun string-set-next (set sap from end)
  "Where the leftmost string of SET in SAP[FROM..END) begins, and the longest
there ends; nil if there is none."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum from end))
  (let ((last (string-set-search set sap from end)))
    (when (< last end)
      ;; one that begins earlier ends later, but is no longer than the longest
      (loop for at of-type fixnum
              from (max from (- (1+ last) (set-longest set))) to last
            for to = (string-set-match set sap at end)
            unless (< to 0)
              do (return (values at to))))))

;;; regex-set.cl ends here
