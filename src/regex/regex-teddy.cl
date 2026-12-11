;;;; regex-teddy.cl --- a few dozen strings found a vector at a time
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

;;; Teddy with sixteen buckets, for more strings than the eight buckets of the
;;; prefilter tell apart.  A place is looked at where, for one bucket, each of
;;; its first three bytes is one that a string of the bucket has there.

(in-package :cons-rg)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +fat-teddy-max+ 64
  "The most strings the sixteen buckets are used for.")

(defstruct (fat-teddy (:conc-name fat-) (:constructor %make-fat)
                      (:copier nil) (:predicate nil))
  "The tables that find the strings.  Threads may share them."
  ;; for the first eight buckets and then the others, one for each of three
  ;; bytes
  (tables nil :type simple-vector)
  ;; by first byte, the strings that begin with it
  (by-first nil :type simple-vector)
  (case-fold nil :type boolean))

(defun %fat-tables (literals case-fold length)
  "The three nibble tables of LITERALS, whose shortest has LENGTH bytes."
  (declare (type simple-vector literals)
           (type fixnum length))
  (loop for position from 0 below 3
        collect (if (< position length)
                    (teddy-fill-pos-tables literals position case-fold)
                    ;; every byte passes
                    (make-array 128 :element-type '(unsigned-byte 8)
                                    :initial-element 255))))

(defun %fat-by-first (literals case-fold)
  "By first byte, the LITERALS that begin with it, in either case if CASE-FOLD."
  (let ((by-first (make-array 256 :initial-element nil)))
    (dolist (literal literals by-first)
      (declare (type ub8-vector literal))
      (let ((byte (aref literal 0)))
        (push literal (svref by-first byte))
        (when (and case-fold (<= 97 byte 122))
          (push literal (svref by-first (- byte 32))))))))

(defun make-fat-teddy (literals case-fold)
  "A scanner for LITERALS, or nil if there are too many, or one is too short."
  (declare (type list literals))
  (let ((count (length literals))
        (shortest (loop for literal in literals
                        minimize (length (the ub8-vector literal)))))
    (when (and (<= count +fat-teddy-max+)
               (>= shortest 2)
               (plusp (the fixnum (regex-simd-width 1))))
      ;; those that begin alike share buckets, which then pass fewer places
      (let* ((sorted (sort (coerce literals 'simple-vector)
                           (lambda (a b)
                             (< (aref (the ub8-vector a) 0)
                                (aref (the ub8-vector b) 0)))))
             (half (ceiling count 2)))
        (%make-fat
         :case-fold (and case-fold t)
         :by-first (%fat-by-first literals case-fold)
         :tables (coerce (append (%fat-tables (subseq sorted 0 half)
                                              case-fold shortest)
                                 (%fat-tables (subseq sorted half)
                                              case-fold shortest))
                         'simple-vector))))))

(declaim (inline %fat-match-p))
(defun %fat-match-p (fat sap at end)
  "True if one of the strings of FAT is at AT and ends by END."
  (declare (type fat-teddy fat)
           (type sb-sys:system-area-pointer sap)
           (type fixnum at end))
  (loop for literal in (svref (fat-by-first fat) (sb-sys:sap-ref-8 sap at))
        thereis (and (<= (length (the ub8-vector literal)) (- end at))
                     (literal-at-sap sap at literal (fat-case-fold fat)))))

(defmacro %and-8 (a b)
  (if (simd-backend-p "avx512")
      `(avx512bw:u8.64-and ,a ,b)
      `(avx2:u8.32-and ,a ,b)))

(defmacro %fat-mask (sap at nibble tables)
  "A bit for each place of the vector at AT where some bucket passes."
  (destructuring-bind (l0 h0 l1 h1 l2 h2 m0 k0 m1 k1 m2 k2) tables
    `(let ((v0 (%load-8 ,sap ,at))
           (v1 (%load-8 ,sap (+ ,at 1)))
           (v2 (%load-8 ,sap (+ ,at 2))))
       (%nonzero-mask-8
        (%or-8 (%and-8 (%and-8 (%lut-nibble-and v0 ,l0 ,h0 ,nibble)
                               (%lut-nibble-and v1 ,l1 ,h1 ,nibble))
                       (%lut-nibble-and v2 ,l2 ,h2 ,nibble))
               (%and-8 (%and-8 (%lut-nibble-and v0 ,m0 ,k0 ,nibble)
                               (%lut-nibble-and v1 ,m1 ,k1 ,nibble))
                       (%lut-nibble-and v2 ,m2 ,k2 ,nibble)))))))

(defmacro %with-fat-tables ((fat nibble names) &body body)
  "Run BODY with the halves of the six tables of FAT loaded into NAMES."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((vectors (loop repeat 6 collect (gensym "TABLE")))
        (saps (loop repeat 6 collect (gensym "SAP"))))
    `(let ,(loop for vector in vectors
                 for i from 0
                 collect `(,vector (svref (fat-tables ,fat) ,i)))
       (declare (type (simple-array (unsigned-byte 8) (128)) ,@vectors))
       (sb-sys:with-pinned-objects ,vectors
         (let* (,@(loop for sap in saps
                        for vector in vectors
                        collect `(,sap (sb-sys:vector-sap ,vector)))
                ,@(loop for (low high) on names by #'cddr
                        for sap in saps
                        collect `(,low (%load-8 ,sap 0))
                        collect `(,high (%load-8 ,sap 64)))
                (,nibble (%broadcast-8 15)))
           ,@body)))))

(defun %fat-scan (fat sap start end)
  "The first place in whole vectors of SAP[START..END) where a string of FAT is.
Return it and true, or the place the vectors stopped at and nil."
  (declare (type fat-teddy fat)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((at start))
    (declare (type fixnum at))
    #.(let ((width (regex-simd-width 1))
            (names '(l0 h0 l1 h1 l2 h2 m0 k0 m1 k1 m2 k2)))
        (when (plusp width)
          `(%with-fat-tables (fat nibble ,names)
             ;; two bytes more are read for the second and third
             (loop while (<= (+ at ,(+ width 2)) end)
                   do (let ((mask (%fat-mask sap at nibble ,names)))
                        (declare (type (unsigned-byte 64) mask))
                        (loop while (plusp mask)
                              do (let ((place (+ at (the (mod 64)
                                                         (ftzcnt mask)))))
                                   (when (%fat-match-p fat sap place end)
                                     (return-from %fat-scan
                                       (values place t)))
                                   (setf mask (logand mask (1- mask))))))
                      (incf at ,width)))))
    (values at nil)))

(defun fat-teddy-find (fat sap start end)
  "Where the leftmost string of FAT in SAP[START..END) begins, or END."
  (declare (type fat-teddy fat)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (multiple-value-bind (at found) (%fat-scan fat sap start end)
    (declare (type fixnum at))
    (if found
        at
        (loop for place of-type fixnum from at below end
              when (%fat-match-p fat sap place end)
                return place
              finally (return end)))))

;;; regex-teddy.cl ends here
