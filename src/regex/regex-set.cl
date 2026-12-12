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

;;; The Aho-Corasick automaton, which finds the leftmost match and the longest
;;; there: a state where a string ends does not fail to another.  The states,
;;; numbered by depth, are kept in one vector.  The first have a full row, which
;;; holds a transition for each byte class and the length of a match that ends
;;; there.  The others hold that length with the number of their children, the
;;; state to try next, the classes of the children, four to a word, and the
;;; transitions to them.  A transition is the offset of a state, with
;;; +SET-ACCEPT+ if a match ends there, or +SET-DEAD+.

(in-package :cons-rg)

(declaim (optimize (speed 3) (safety 1)))

(defvar *set-row-limit* (ash 1 20)
  "The most entries the full rows of a string set have: 4 MiB.")

(defconstant +set-max-states+ (ash 1 22)
  "The most states the strings of a set may make.")

(defconstant +set-accept+ (ash 1 31)
  "The bit of a transition that says a match ends where it leads.")

(defconstant +set-dead+ (1- (ash 1 31))
  "The transition that no match can come after.")

(defconstant +set-lanes+ 8
  "How many spans of a window are read side by side.")

(defconstant +set-prefix+ 256
  "Bytes read in one lane first, where a match may well be.")

(defconstant +set-first-window+ 4096
  "Bytes four lanes first share.")

(defconstant +set-last-window+ (ash 1 16)
  "The most bytes four lanes share, as a window with a match is read for.")

(deftype set-index ()
  "A state, an offset in the table, or a position in a string."
  '(integer 0 #.(ash 1 30)))

(deftype set-entry ()
  "A transition: a set-index, with +SET-ACCEPT+ or without, or +SET-DEAD+."
  '(unsigned-byte 32))

(deftype set-vector ()
  "A vector of states or transitions."
  '(simple-array (unsigned-byte 32) (*)))

(deftype set-octets ()
  "A vector of byte classes."
  '(simple-array (unsigned-byte 8) (*)))

(defstruct (string-set (:conc-name set-) (:constructor %make-set)
                       (:copier nil) (:predicate nil))
  "A table that finds any of many strings.  Threads may share it."
  (classes nil :type (simple-array (unsigned-byte 8) (256)))
  (table nil :type set-vector)
  ;; where the full rows end
  (rows-end 0 :type set-index)
  (width 1 :type (integer 1 256))
  ;; for a few dozen strings, which are found faster without the table
  (fat nil :type (or null fat-teddy))
  ;; the bytes the strings begin with, if they are few enough to look for
  (first nil :type (or null re-prefilter))
  ;; enough states have rows for four lanes to be worth it
  (shallow nil :type boolean)
  ;; the length of the longest string
  (longest 1 :type set-index)
  ;; the tree of the strings, for matching at one place
  (start nil :type set-vector)
  (edges nil :type set-octets)
  (ends nil :type simple-bit-vector)
  ;; by class, the root's child or 0
  (root nil :type set-vector))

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

(defun %string-octets (string case-fold utf8)
  "As %SET-LITERAL for the characters of STRING."
  (declare (type string string))
  (let* ((simple (coerce string 'simple-string))
         (bytes (make-array (length simple) :element-type '(unsigned-byte 8))))
    (dotimes (i (length simple) (and (plusp (length bytes)) bytes))
      (let ((code (char-code (char simple i))))
        ;; all but ASCII is made the long way
        (when (>= code 128)
          (return (%set-literal (map 'list #'char-code string) case-fold utf8)))
        (when (= code 10)
          (return nil))
        (setf (aref bytes i)
              (if (and case-fold (<= 65 code 90)) (+ code 32) code))))))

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
                             :class (%octets size) :ends (%flags size)))
        ;; the root has many children, too many to look through for each
        (root (%words 256)))
    (dolist (string strings tree)
      (declare (type ub8-vector string))
      (let* ((class (aref classes (aref string 0)))
             (state (aref root class)))
        (when (zerop state)
          (setf state (%tree-child tree 0 class)
                (aref root class) state))
        (loop for i of-type set-index from 1 below (length string)
              do (setf state (%tree-child tree state
                                          (aref classes (aref string i)))))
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

(defstruct (set-links (:conc-name links-) (:copier nil) (:predicate nil))
  "The numbered tree, with where each state goes on when it has no child."
  (start nil :type set-vector)
  (edges nil :type set-octets)
  (ends nil :type simple-bit-vector)
  (count 1 :type set-index)
  (root nil :type set-vector)
  ;; by state: the one to try next, or COUNT for none, and the length of the
  ;; match that ends there, or 0
  (fail nil :type set-vector)
  (lengths nil :type set-vector))

(declaim (inline %child-of))
(defun %child-of (start edges state class)
  "The child of STATE on CLASS, or 0."
  (declare (type set-vector start)
           (type set-octets edges)
           (type set-index state)
           (type (unsigned-byte 8) class))
  (loop for at of-type set-index
          from (aref start state) below (aref start (1+ state))
        when (= (aref edges at) class)
          return at
        finally (return 0)))

(defun %root-table (start edges)
  "By class, the child of the root in the tree of START and EDGES, or 0."
  (declare (type set-vector start)
           (type set-octets edges))
  (let ((root (%words 256)))
    (loop for child of-type set-index from (aref start 0) below (aref start 1)
          do (setf (aref root (aref edges child)) child))
    root))

(defun %next-state (links state class)
  "The state after STATE, which may be none, on CLASS."
  (declare (type set-links links)
           (type set-index state)
           (type (unsigned-byte 8) class))
  (loop
    (when (= state (links-count links))
      (return state))
    (when (zerop state)
      (return (aref (links-root links) class)))
    (let ((child (%child-of (links-start links) (links-edges links)
                            state class)))
      (when (plusp child)
        (return child)))
    (setf state (aref (links-fail links) state))))

(defun %link-children (links state depth)
  "Say where the children of STATE, which are DEPTH deep, go on."
  (declare (type set-links links)
           (type set-index state depth))
  (let ((fail (links-fail links))
        (lengths (links-lengths links))
        (count (links-count links)))
    (loop for child of-type set-index
            from (aref (links-start links) state)
              below (aref (links-start links) (1+ state))
          do (cond ((= (sbit (links-ends links) child) 1)
                    ;; nothing that begins later may be taken now
                    (setf (aref fail child) count
                          (aref lengths child) depth))
                   ((plusp state)
                    (let ((next (%next-state links (aref fail state)
                                             (aref (links-edges links) child))))
                      (setf (aref fail child) next
                            (aref lengths child)
                            (if (< next count) (aref lengths next) 0))))))))

(defun %link (tree)
  "The links of the states of TREE."
  (declare (type set-tree tree))
  (multiple-value-bind (start edges ends) (%number-states tree)
    (let* ((count (tree-count tree))
           (links (make-set-links :start start :edges edges :ends ends
                                  :root (%root-table start edges)
                                  :count count :fail (%words count)
                                  :lengths (%words count)))
           (depth 1)
           (last 0))
      (declare (type set-index count depth last)
               (type set-vector start))
      (dotimes (state count links)
        ;; the states are in order of depth
        (when (> state last)
          (incf depth)
          (setf last (1- (the set-index (aref start state)))))
        (%link-children links state depth)))))

;;; The table

(defstruct (set-layout (:conc-name layout-) (:copier nil) (:predicate nil))
  "Where in the table each state goes."
  (links nil :type set-links)
  (width 1 :type (integer 1 256))
  (rows 1 :type set-index)
  (offsets nil :type set-vector)
  (size 0 :type set-index))

(defun %kids (links state)
  "How many children STATE has."
  (declare (type set-links links)
           (type set-index state))
  (the set-index (- (the set-index (aref (links-start links) (1+ state)))
                    (the set-index (aref (links-start links) state)))))

(defun %lay-out (links width)
  "Where the states of LINKS go, with WIDTH byte classes, or nil if too far."
  (declare (type set-links links)
           (type (integer 1 256) width))
  (let* ((count (links-count links))
         ;; the root and its children always have rows
         (rows (min count (max (1+ (%kids links 0))
                               (floor (the set-index *set-row-limit*)
                                      (1+ width)))))
         (offsets (%words count))
         (size 0))
    (declare (type set-index count rows size))
    (dotimes (state count)
      (setf (aref offsets state) size)
      (let ((kids (%kids links state)))
        (setf size (min (ash 1 30)
                        (+ size (if (< state rows)
                                    (1+ width)
                                    (+ 2 (ceiling kids 4) kids)))))))
    (when (< size (ash 1 30))
      (make-set-layout :links links :width width :rows rows
                       :offsets offsets :size size))))

(defun %entry (layout state)
  "The transition to STATE, which may be none."
  (declare (type set-layout layout)
           (type set-index state))
  (let ((links (layout-links layout)))
    (cond ((= state (links-count links)) +set-dead+)
          ((plusp (aref (links-lengths links) state))
           (logior (aref (layout-offsets layout) state) +set-accept+))
          (t (aref (layout-offsets layout) state)))))

(defun %write-row (layout table state)
  "Write the row of STATE in TABLE."
  (declare (type set-layout layout)
           (type set-vector table)
           (type set-index state))
  (let* ((links (layout-links layout))
         (offsets (layout-offsets layout))
         (row (aref offsets state))
         (end (+ row (layout-width layout)))
         (fail (aref (links-fail links) state)))
    (declare (type set-index row end fail))
    (cond ((= fail (links-count links))
           (fill table +set-dead+ :start row :end end))
          ((plusp state)
           (replace table table :start1 row :end1 end
                                :start2 (aref offsets fail))))
    (setf (aref table end) (ash (aref (links-lengths links) state) 8))
    (loop for child of-type set-index
            from (aref (links-start links) state)
              below (aref (links-start links) (1+ state))
          do (setf (aref table (+ row (aref (links-edges links) child)))
                   (%entry layout child)))))

(declaim (inline %packed-classes))
(defun %packed-classes (edges at last)
  "The classes in EDGES from AT, four to a word, with LAST for any after it."
  (declare (type set-octets edges)
           (type set-index at last))
  (let ((word 0))
    (declare (type (unsigned-byte 32) word))
    (dotimes (i 4 word)
      (setf word (logior word (ash (aref edges (min (+ at i) last))
                                   (* 8 i)))))))

(defun %write-list (layout table state)
  "Write STATE, which has no row, in TABLE."
  (declare (type set-layout layout)
           (type set-vector table)
           (type set-index state))
  (let* ((links (layout-links layout))
         (at (aref (layout-offsets layout) state))
         (first (aref (links-start links) state))
         (kids (%kids links state))
         (words (ceiling kids 4))
         (fail (aref (links-fail links) state)))
    (declare (type set-index at first kids words fail))
    (setf (aref table at)
          (logior kids (ash (aref (links-lengths links) state) 9))
          (aref table (1+ at))
          (if (= fail (links-count links))
              +set-dead+
              (aref (layout-offsets layout) fail)))
    ;; the last class fills the last word
    (dotimes (i words)
      (setf (aref table (+ at 2 i))
            (%packed-classes (links-edges links) (+ first (* 4 i))
                             (+ first kids -1))))
    (dotimes (i kids)
      (setf (aref table (+ at 2 words i)) (%entry layout (+ first i))))))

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

(defun %first-bytes (strings case-fold)
  "A prefilter for the first bytes of STRINGS, if at most four, or nil."
  (declare (type list strings)
           ;; a set of bytes is an integer of 128 bits
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((bits 0))
    (declare (type (unsigned-byte 128) bits))
    (dolist (string strings)
      (let ((byte (aref (the ub8-vector string) 0)))
        (when (>= byte 128)
          (return-from %first-bytes nil))
        (setf bits (logior bits (ash 1 byte)))
        (when (and case-fold (<= 97 byte 122))
          (setf bits (logior bits (ash 1 (- byte 32))))))
      ;; no prefilter looks for more than four bytes, in one case or two
      (when (> (logcount bits) (if case-fold 8 4))
        (return-from %first-bytes nil)))
    (let ((found (set-prefilter bits nil case-fold)))
      (and (member (pf-kind found) '(:byte :bytes2 :bytes4))
           found))))

(defun %longest (strings)
  "The length of the longest of STRINGS."
  (declare (type list strings))
  (let ((longest 1))
    (declare (type set-index longest))
    (dolist (string strings longest)
      (setf longest (max longest (length (the ub8-vector string)))))))

(defun %write-set (layout classes strings case-fold)
  "The set that LAYOUT lays out, which is that of STRINGS."
  (declare (type set-layout layout)
           (type list strings)
           (type (simple-array (unsigned-byte 8) (256)) classes))
  (let* ((links (layout-links layout))
         (table (%words (layout-size layout)))
         (rows (layout-rows layout)))
    (dotimes (state (links-count links))
      (if (< state rows)
          (%write-row layout table state)
          (%write-list layout table state)))
    (%make-set :classes classes :table table
               :first (%first-bytes strings case-fold)
               :longest (%longest strings)
               ;; with more lists the lanes keep stopping for one another
               :shallow (<= (links-count links) (* 8 rows))
               :width (layout-width layout)
               ;; each row is a length and WIDTH transitions
               :rows-end (* rows (1+ (layout-width layout)))
               :root (links-root links)
               :start (links-start links) :edges (links-edges links)
               :ends (links-ends links))))

(defun %scanned-set (tree classes fat)
  "The set that is scanned for with FAT, which needs TREE but no table."
  (declare (type set-tree tree)
           (type (simple-array (unsigned-byte 8) (256)) classes))
  (multiple-value-bind (start edges ends) (%number-states tree)
    (%make-set :classes classes :table (%words 0) :fat fat
               :root (%root-table start edges)
               :start start :edges edges :ends ends)))

(defun %build-set (strings case-fold)
  "The set of STRINGS, or nil if they are too long together."
  (let ((size 1))
    (declare (type set-index size))
    (dolist (string strings)
      (setf size (min +set-max-states+
                      (+ size (length (the ub8-vector string))))))
    (when (< size +set-max-states+)
      (multiple-value-bind (classes width) (%set-classes strings case-fold)
        (let ((tree (%make-tree strings classes size))
              (fat (make-fat-teddy strings case-fold)))
          (if fat
              (%scanned-set tree classes fat)
              (let ((layout (%lay-out (%link tree) width)))
                (when layout
                  (%write-set layout classes strings case-fold)))))))))

(defun make-string-set (strings &key case-fold (utf8 t))
  "A set of STRINGS, if there are too many for the prefilter and all can be in
one; otherwise nil."
  (when (nthcdr +re-teddy-max-literals+ strings)
    (let ((literals (loop for string in strings
                          for bytes = (%string-octets string case-fold utf8)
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

(defun %run-rows (set sap at end state)
  "Go on from STATE, which has a row, while the states have one.  Return the
place and transition that leave the rows, or END and the state there."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum at end)
           (type set-entry state))
  ;; no calls here, so that all of it stays in registers
  (let ((classes (set-classes set))
        (table (set-table set))
        (rows-end (set-rows-end set)))
    (loop while (< at end)
          do (setf state (aref table (+ state
                                        (aref classes
                                              (sb-sys:sap-ref-8 sap at)))))
             (when (>= state rows-end)
               (return))
             (incf at))
    (values at state)))

(declaim (inline %listed))
(defun %listed (table state class)
  "The transition of STATE, which has no row, to its child on CLASS, or nil."
  (declare (type set-vector table)
           (type set-index state)
           (type (unsigned-byte 8) class))
  (let* ((kids (logand (aref table state) 511))
         (words (ash (+ kids 3) -2))
         (to (+ state 2 words)))
    (declare (type set-index words to))
    (if (= kids 1)
        (and (= (logand (aref table (+ state 2)) 255) class)
             (aref table to))
        (dotimes (i words nil)
          (let ((word (aref table (+ state 2 i)))
                (base (+ to (* 4 i))))
            (declare (type set-index base))
            (macrolet ((try (k)
                         `(when (= (ldb (byte 8 ,(* 8 k)) word) class)
                            (return-from %listed (aref table (+ base ,k))))))
              (try 0)
              (try 1)
              (try 2)
              (try 3)))))))

(defun %list-step (set state class)
  "The transition from STATE, which has no row, on CLASS."
  (declare (type string-set set)
           (type set-index state)
           (type (unsigned-byte 8) class))
  (let ((table (set-table set))
        (rows-end (set-rows-end set)))
    (loop
      (let ((entry (%listed table state class)))
        (when entry
          (return entry)))
      (let ((next (aref table (1+ state))))
        (when (= next +set-dead+)
          (return next))
        (when (< next rows-end)
          (return (aref table (+ next class))))
        (setf state next)))))

(defun %advance (set sap at end state)
  "Read on from AT in STATE until a transition accepts or is dead.  Return
where that is and the transition, or END and anything."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum at end)
           (type set-entry state))
  (loop while (< at end)
        do (if (< state (set-rows-end set))
               (multiple-value-setq (at state)
                 (%run-rows set sap at end state))
               (setf state (%list-step
                            set state (aref (set-classes set)
                                            (sb-sys:sap-ref-8 sap at)))))
           (when (< at end)
             (when (>= state +set-dead+)
               (return))
             (incf at)))
  (values at state))

(declaim (inline %step))
(defun %step (set state class)
  "The transition from STATE on CLASS."
  (declare (type string-set set)
           (type set-index state)
           (type (unsigned-byte 8) class))
  (if (< state (set-rows-end set))
      (aref (set-table set) (+ state class))
      (%list-step set state class)))

;;; Eight lanes: eight parts of a window read side by side, so that the table
;;; is waited for in eight places at once.  Each begins as many bytes early as
;;; the longest string less one, from the root.

(deftype set-lanes ()
  '(simple-array (unsigned-byte 32) (#.+set-lanes+)))

(defun %dense-lanes (set sap states from stride n length)
  "Read on in the eight lanes, from their Nth byte of LENGTH, while STATES all
have rows.  Return the byte stopped at and true if STATES have read it."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type set-lanes states)
           (type set-index n length stride)
           (type fixnum from)
           (optimize (speed 3) (safety 0)))
  ;; no calls here, so that all of it stays in registers
  (let ((classes (set-classes set))
        (table (set-table set))
        (rows-end (set-rows-end set))
        (a0 (aref states 0)) (a1 (aref states 1))
        (a2 (aref states 2)) (a3 (aref states 3))
        (a4 (aref states 4)) (a5 (aref states 5))
        (a6 (aref states 6)) (a7 (aref states 7))
        (p (the fixnum (+ from n)))
        (p-end (the fixnum (+ from length)))
        (stepped nil))
    (declare (type set-entry a0 a1 a2 a3 a4 a5 a6 a7)
             (type fixnum p p-end))
    (macrolet ((next (state at)
                 `(aref table
                        (the fixnum
                             (+ ,state
                                (aref classes
                                      (sb-sys:sap-ref-8 sap ,at))))))
               (step-all ()
                 `(let ((q p))
                    (declare (type fixnum q))
                    (setf a0 (next a0 q) q (the fixnum (+ q stride))
                          a1 (next a1 q) q (the fixnum (+ q stride))
                          a2 (next a2 q) q (the fixnum (+ q stride))
                          a3 (next a3 q) q (the fixnum (+ q stride))
                          a4 (next a4 q) q (the fixnum (+ q stride))
                          a5 (next a5 q) q (the fixnum (+ q stride))
                          a6 (next a6 q) q (the fixnum (+ q stride))
                          a7 (next a7 q)))))
      (if (= rows-end (length table))
          ;; every state has a row, so a transition that leaves them has the
          ;; accept bit or is dead, and the others are less than 2^30
          (unless (logtest (logior a0 a1 a2 a3 a4 a5 a6 a7) #xc0000000)
            (loop while (< p p-end)
                  do (step-all)
                     (when (logtest (logior a0 a1 a2 a3 a4 a5 a6 a7)
                                    #xc0000000)
                       (setf stepped t)
                       (return))
                     (incf p)))
          (when (and (< a0 rows-end) (< a1 rows-end)
                     (< a2 rows-end) (< a3 rows-end)
                     (< a4 rows-end) (< a5 rows-end)
                     (< a6 rows-end) (< a7 rows-end))
            (loop while (< p p-end)
                  do (step-all)
                     (unless (and (< a0 rows-end) (< a1 rows-end)
                                  (< a2 rows-end) (< a3 rows-end)
                                  (< a4 rows-end) (< a5 rows-end)
                                  (< a6 rows-end) (< a7 rows-end))
                       (setf stepped t)
                       (return))
                     (incf p)))))
    (setf (aref states 0) a0 (aref states 1) a1
          (aref states 2) a2 (aref states 3) a3
          (aref states 4) a4 (aref states 5) a5
          (aref states 6) a6 (aref states 7) a7)
    (values (the set-index (- p from)) stepped)))

(defun %lane-hit (set sap states from stride n length)
  "After each lane has read its Nth byte: where the first string to end in the
lanes is, and the transition there; nil if no lane has found one."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type set-lanes states)
           (type fixnum from)
           (type set-index stride n length))
  (dotimes (lane +set-lanes+ nil)
    (when (>= (aref states lane) +set-accept+)
      ;; an earlier lane may yet find one before this
      (dotimes (earlier lane)
        (let* ((begin (the fixnum (+ from (the fixnum (* earlier stride)))))
               (end (the fixnum (+ begin length))))
          (declare (type fixnum begin end))
          (multiple-value-bind (at state)
              (%advance set sap (the fixnum (+ begin n 1)) end
                        (aref states earlier))
            (when (< (the fixnum at) end)
              (return-from %lane-hit (values at state))))))
      (return (values (the fixnum
                           (+ from (the fixnum (+ (the fixnum (* lane stride))
                                                  n))))
                      (aref states lane))))))

(defun %lanes (set sap from stop state)
  "As %ADVANCE from FROM to STOP in eight lanes, for a state that does not
accept, in a span much longer than the longest string."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum from stop)
           (type set-entry state))
  (let* ((overlap (1- (set-longest set)))
         (length (ash (the set-index (+ (the set-index (- stop from))
                                        (* (1- +set-lanes+) overlap)))
                      -3))
         (stride (- length overlap))
         (states (make-array +set-lanes+ :element-type '(unsigned-byte 32)
                                         :initial-element 0))
         (n 0))
    (declare (type set-index overlap length stride n)
             (dynamic-extent states))
    (setf (aref states 0) state)
    (loop
      (multiple-value-bind (next stepped)
          (%dense-lanes set sap states from stride n length)
        (declare (type set-index next))
        (setf n next)
        (when (>= n length)
          (return))
        ;; some lane is in a state with a list, or comes to a match
        (unless stepped
          (dotimes (lane +set-lanes+)
            (setf (aref states lane)
                  (%step set (aref states lane)
                         (aref (set-classes set)
                               (sb-sys:sap-ref-8
                                sap (+ from n (* lane stride)))))))))
      (multiple-value-bind (at hit)
          (%lane-hit set sap states from stride n length)
        (when at
          (return-from %lanes (values at hit))))
      (incf n))
    ;; the last lane stops short by the bytes that did not divide
    (%advance set sap (the fixnum (+ from (the set-index
                                              (+ (* (1- +set-lanes+) stride)
                                                 length))))
              stop (aref states (1- +set-lanes+)))))

(defun %windowed-search (set sap start end)
  "STRING-SET-SEARCH in windows that grow, each read in eight lanes."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((least (max 1024 (* 32 (set-longest set))))
        (size +set-first-window+)
        (from (min end (+ start +set-prefix+)))
        (state 0))
    (declare (type fixnum least size from)
             (type set-entry state))
    (multiple-value-bind (at next) (%advance set sap start from state)
      (when (< (the fixnum at) from)
        (return-from %windowed-search at))
      (setf state next))
    (loop while (< from end)
          do (let ((stop (min end (+ from size))))
               (multiple-value-bind (at next)
                   (if (>= (- stop from) least)
                       (%lanes set sap from stop state)
                       (%advance set sap from stop state))
                 (when (< (the fixnum at) stop)
                   (return-from %windowed-search at))
                 (setf state next
                       from stop
                       size (min +set-last-window+ (* 2 size))))))
    end))

(defun %first-search (set sap start end)
  "STRING-SET-SEARCH, skipping from the root to a byte a string begins with."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((kind (pf-kind (set-first set)))
        (bytes (pf-lit (set-first set)))
        (at start)
        (state 0))
    (declare (type fixnum at)
             (type set-entry state))
    (loop while (< at end)
          do (when (zerop state)
               (setf at (run-sap-byte-prefilter kind bytes sap at end t))
               (when (< at 0)
                 (return-from %first-search end)))
             (setf state (%step set state (aref (set-classes set)
                                                (sb-sys:sap-ref-8 sap at))))
             (when (>= state +set-accept+)
               (return-from %first-search at))
             (incf at))
    end))

(defun string-set-search (set sap start end)
  "Where a byte of an early string of SET in SAP[START..END) is: no string ends
before it begins.  END if there is none."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (cond ((set-fat set)
         (fat-teddy-find (set-fat set) sap start end))
        ((set-first set)
         (%first-search set sap start end))
        ((and (set-shallow set) (> (- end start) (+ +set-prefix+ 1024)))
         (%windowed-search set sap start end))
        ;; nothing is dead before a match
        (t (values (%advance set sap start end 0)))))

(declaim (inline %length-at))
(defun %length-at (set state)
  "The length of the match that ends at STATE."
  (declare (type string-set set)
           (type set-index state))
  (let ((table (set-table set)))
    (the set-index
         ;; a row holds it after its transitions, and one bit lower
         (if (< state (set-rows-end set))
             (ash (aref table (+ state (set-width set))) -8)
             (ash (aref table state) -9)))))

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
          for class of-type (unsigned-byte 8)
            = (aref classes (sb-sys:sap-ref-8 sap i))
          do (setf state (if (= i at)
                             (aref (set-root set) class)
                             (%child-of (set-start set) (set-edges set)
                                        state class)))
             (when (zerop state)
               (return))
             (when (= (sbit (set-ends set) state) 1)
               (setf found (1+ i))))
    found))

(defun %scanned-next (set sap from end)
  "As STRING-SET-NEXT, for a set with a scanner."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum from end))
  (let ((at (fat-teddy-find (set-fat set) sap from end)))
    (declare (type fixnum at))
    (when (< at end)
      (values at (string-set-match set sap at end)))))

(defun %walked-next (set sap from end)
  "As STRING-SET-NEXT, going through the table."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum from end))
  (let ((at from)
        (state 0)
        (begins -1)
        (ends -1))
    (declare (type fixnum at begins ends)
             (type set-entry state))
    (loop
      (multiple-value-setq (at state) (%advance set sap at end state))
      (when (or (>= at end) (= state +set-dead+))
        (return))
      (setf state (logand state +set-dead+))
      (setf ends (1+ at)
            begins (- ends (%length-at set state)))
      (incf at))
    (unless (< begins 0)
      (values begins ends))))

(defun string-set-next (set sap from end)
  "Where the leftmost string of SET in SAP[FROM..END) begins, and the longest
there ends; nil if there is none."
  (declare (type string-set set)
           (type sb-sys:system-area-pointer sap)
           (type fixnum from end))
  (if (set-fat set)
      (%scanned-next set sap from end)
      (%walked-next set sap from end)))

;;; regex-set.cl ends here
