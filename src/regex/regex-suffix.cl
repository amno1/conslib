;;; regex-suffix.cl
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

;;; Where every match ends with the same string, a line can be settled by
;;; reading backwards from each place the string is found, instead of trying
;;; every position of the line forwards.  The idea is the reverse suffix
;;; search of Rust's regex-automata.

;;; Code:

(in-package #:cons-rg)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (suffix-check (:conc-name sc-) (:copier nil)
                         (:constructor %make-suffix-check))
  "The string every match ends with, and the DFA that reads back from it."
  (literal nil :type re-prefilter)
  (dfa nil :type line-dfa)
  ;; the bytes a match takes at least
  (shortest 0 :type fixnum)
  ;; the lines of the sample, how many of them were ruled out, and how many
  ;; lines are yet to be let through unread
  (seen 0 :type fixnum)
  (ruled-out 0 :type fixnum)
  (idle 0 :type fixnum))

(defconstant +suffix-sample+ 256
  "The lines a check looks at to tell whether it rules out any.")

(defconstant +suffix-rest+ 4096
  "The lines a check lets through, once it ruled out none of a sample.")

(defun %suffix-codes (ast)
  "The characters every match of AST ends with, or nil."
  (declare (type list ast))
  (let ((items (reverse (ast-flat-items ast)))
        (codes '()))
    (loop while (and items (member (first (first items)) '(:assert :empty)))
          do (pop items))
    (loop while (and items (char-item-p (first items)))
          do (push (second (pop items)) codes))
    codes))

(defun %shortest (node)
  "The fewest bytes that a match of NODE takes."
  (declare (type list node))
  (case (first node)
    (:seq (loop for part in (rest node)
                sum (%shortest part) fixnum))
    (:alt (loop for part in (rest node)
                minimize (%shortest part) fixnum))
    (:group (%shortest (third node)))
    (:repeat (the fixnum (* (the (unsigned-byte 31) (third node))
                            (the (unsigned-byte 31)
                                 (%shortest (second node))))))
    ((:char :any :set :syntax :not-syntax) 1)
    (t 0)))

(defun make-suffix-check (regexp)
  "A check for REGEXP, or nil if its matches end with no one string.  It is for
one thread."
  (declare (type compiled-regexp regexp))
  (let* ((case-fold (re-case-fold regexp))
         (codes (%suffix-codes (re-ast regexp)))
         (literal (and codes
                       (literal-kind-prefilter
                        (cons (make-literal codes case-fold (re-utf8 regexp))
                              0)
                        case-fold)))
         (dfa (and literal
                   (make-line-dfa regexp +dfa-table-size+ t))))
    (when dfa
      (%make-suffix-check :literal literal
                          :dfa dfa
                          :shortest (%shortest (re-ast regexp))))))

(declaim (inline fork-suffix-check))
(defun fork-suffix-check (check)
  "A check like CHECK for another thread, with the states it has made."
  (declare (type suffix-check check))
  (%make-suffix-check :literal (sc-literal check)
                      :dfa (fork-line-dfa (sc-dfa check))
                      :shortest (sc-shortest check)))

(defun %byte-before-context (sap at end)
  "The row of the state in which reading back from AT begins."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum at end))
  (if (= at end)
      0
      (case (%byte-context (sb-sys:sap-ref-8 sap at))
        (:newline 0)
        (:word 1)
        (:other 2)
        (t 3))))

(defun %match-ending-p (dfa sap start at end)
  "Read back from AT towards START, the start of the line that ends at END.
Return (VALUES READ MATCHED): READ is the bytes read if no match ends at AT,
else nil with MATCHED true for a match and nil if the DFA gave up."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start at end))
  (let ((entry (+ 2 (* (%byte-before-context sap at end) (dfa-width dfa))))
        (classes (dfa-classes dfa))
        (pos at))
    (declare (type fixnum entry pos))
    (loop while (> pos start)
          do (let* ((byte (sb-sys:sap-ref-8 sap (1- pos)))
                    (next (aref (dfa-table dfa)
                                (+ entry -2 (aref classes byte)))))
               (when (= next +dfa-unknown+)
                 (let ((made (%make-transition dfa entry byte)))
                   (unless made
                     (return-from %match-ending-p (values nil nil)))
                   (setf next (the fixnum made))))
               (when (= next +dfa-match+)
                 (return-from %match-ending-p (values nil t)))
               (decf pos)
               (when (= next (%dead-entry dfa))
                 (return-from %match-ending-p
                   (values (the fixnum (- at pos)) nil)))
               (setf entry next)))
    ;; what is before the line is its edge
    (let ((next (aref (dfa-table dfa) (+ entry -2 (aref classes 10)))))
      (when (= next +dfa-unknown+)
        (let ((made (%make-transition dfa entry 10)))
          (unless made
            (return-from %match-ending-p (values nil nil)))
          (setf next (the fixnum made))))
      (if (= next +dfa-match+)
          (values nil t)
          (values (the fixnum (- at start)) nil)))))

(defun suffix-may-match-p (check sap start end)
  "Nil if the line SAP[START..END) cannot match, :YES if it does, else :MAYBE.
CHECK is of the regexp.  A check that rules out nothing lets lines through
unread for a while, as they would be read twice.  Ruling out even a few pays,
if they are costly ones."
  (declare (type suffix-check check)
           (type fixnum start end))
  (cond ((< (- end start) (sc-shortest check))
         nil)
        ((plusp (sc-idle check))
         (decf (sc-idle check))
         :maybe)
        (t (let ((passed (%read-back-p check sap start end)))
             (unless (eq passed :maybe)
               (incf (sc-ruled-out check)))
             (when (= (incf (sc-seen check)) +suffix-sample+)
               (when (zerop (sc-ruled-out check))
                 (setf (sc-idle check) +suffix-rest+))
               (setf (sc-seen check) 0
                     (sc-ruled-out check) 0))
             passed))))

(defun %read-back-p (check sap start end)
  "Nil if reading back shows that the line SAP[START..END) cannot match,
:YES if it shows that it does, else :MAYBE."
  (declare (type suffix-check check)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let* ((pf (sc-literal check))
         (literal (the ub8-vector (pf-lit pf)))
         (size (length literal))
         (to (- (1+ end) size))
         (from (max start (the fixnum (+ start (- (sc-shortest check) size)))))
         ;; reading back far from many places costs more than matching
         (left (+ 64 (* 4 (the (unsigned-byte 48) (- end start))))))
    (declare (type fixnum size to from left))
    (loop
      (let ((found (if (< from to)
                       (simd-find-pf-literal-sap-forward
                        sap from to literal (pf-rare-a pf) (pf-rare-b pf)
                        (pf-case-fold pf))
                       -1)))
        (declare (type fixnum found))
        (when (< found 0)
          (return nil))
        (multiple-value-bind (read matched)
            (%match-ending-p (sc-dfa check) sap start (+ found size) end)
          (when matched
            (return (if (dfa-certain-p (sc-dfa check) sap start end)
                        :yes
                        :maybe)))
          (unless read
            (return :maybe))
          (when (minusp (decf left (the fixnum read)))
            (return :maybe)))
        (setf from (1+ found))))))

;;; A regexp whose every match ends a line, such as ([a-z]+)+$, is read back
;;; from the end of each line, which often decides after a few bytes.

(defun %ends-line-p (node)
  "True if every match of NODE ends at the end of a line."
  (declare (type list node))
  (case (first node)
    (:assert (and (member (second node) '(:eol :eos)) t))
    (:group (%ends-line-p (third node)))
    (:alt (every #'%ends-line-p (rest node)))
    (:repeat (and (plusp (the fixnum (third node)))
                  (%ends-line-p (second node))))
    (:seq (loop for part in (reverse (rest node))
                ;; what takes no bytes may follow the end of the line
                do (cond ((%ends-line-p part) (return t))
                         ((not (member (first part) '(:assert :empty)))
                          (return nil)))))
    (t nil)))

(defun make-ending-dfa (regexp)
  "A DFA for LINE-END-SEARCH, or nil if a match of REGEXP can end within a
line, or the DFA would be too large.  It is for one thread."
  (declare (type compiled-regexp regexp))
  (and (%ends-line-p (re-ast regexp))
       (make-line-dfa regexp +dfa-table-size+ t)))

(defun line-end-search (dfa sap start end)
  "Return where in SAP[START..END), whose lines end with newlines but maybe the
last, a line begins that the regexp of DFA may match, or END if none does.
DFA is of MAKE-ENDING-DFA, and START begins a line."
  (declare (type line-dfa dfa)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((from start))
    (declare (type fixnum from))
    (loop while (< from end)
          do (let* ((newline (simd-find-u8-sap-forward sap from end 10))
                    (stop (if (< newline 0) end newline)))
               (declare (type fixnum newline stop))
               ;; nil when a match ends at the end of the line
               (unless (%match-ending-p dfa sap from stop stop)
                 (return-from line-end-search from))
               (setf from (1+ stop))))
    end))

;;; regex-suffix.cl ends here

