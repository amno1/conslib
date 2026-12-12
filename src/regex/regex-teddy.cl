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
;;; its first bytes, three or else two, is one that a string of the bucket has
;;; there.

(in-package :cons-rg)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +fat-teddy-max+ 128
  "The most strings the sixteen buckets are used for.")

(defconstant +fat-teddy-long+ 100
  "The fewest strings of three bytes or more that the eight lanes of the
automaton read faster than Fat Teddy does.")

(defstruct (fat-teddy (:conc-name fat-) (:constructor %make-fat)
                      (:copier nil) (:predicate nil))
  "The tables that find the strings.  Threads may share them."
  ;; for the first eight buckets and then the others, one for each byte
  (tables nil :type simple-vector)
  ;; how many first bytes are looked at
  (bytes 3 :type (integer 2 4))
  ;; by first byte, the strings that begin with it
  (by-first nil :type simple-vector)
  (case-fold nil :type boolean))

(defun %fat-tables (literals case-fold bytes)
  "The nibble tables of the first BYTES bytes of LITERALS."
  (declare (type simple-vector literals)
           (type (integer 2 4) bytes))
  (loop for position from 0 below bytes
        collect (teddy-fill-pos-tables literals position case-fold t)))

(defun %literal< (a b)
  "True if the string A comes before B, going by their bytes."
  (declare (type ub8-vector a b))
  (let ((at (mismatch a b)))
    (and at
         (< at (length b))
         (or (= at (length a))
             (< (aref a at) (aref b at))))))

(defun %fat-by-first (literals case-fold)
  "By first byte, the LITERALS that begin with it, in either case if CASE-FOLD."
  (let ((by-first (make-array 256 :initial-element nil)))
    (dolist (literal literals)
      (declare (type ub8-vector literal))
      (let ((byte (aref literal 0)))
        (push literal (svref by-first byte))
        (when (and case-fold (<= 97 byte 122))
          (push literal (svref by-first (- byte 32))))))
    (dotimes (byte 256 by-first)
      (setf (svref by-first byte)
            (coerce (the list (svref by-first byte)) 'simple-vector)))))

(defun make-fat-teddy (literals case-fold)
  "A scanner for LITERALS, or nil if there are too many, or one is too short,
or the automaton is faster for them."
  (declare (type list literals))
  (let ((count (length literals))
        (width (the fixnum (regex-simd-width 1)))
        (shortest (loop for literal in literals
                        minimize (length (the ub8-vector literal)))))
    (when (and (<= count +fat-teddy-max+)
               (or (< count +fat-teddy-long+) (< shortest 3))
               (>= shortest 2)
               (plusp width))
      ;; those that begin alike share buckets, which then pass fewer places
      (let ((sorted (sort (coerce literals 'simple-vector) #'%literal<))
            (half (ceiling count 2))
            ;; four bytes need sixteen table registers, which only the wide
            ;; vectors have
            (bytes (cond ((= shortest 2) 2)
                         ((and (>= shortest 4) (= width 64)) 4)
                         (t 3))))
        (%make-fat
         :case-fold (and case-fold t)
         :bytes bytes
         :by-first (%fat-by-first literals case-fold)
         :tables (coerce (append (%fat-tables (subseq sorted 0 half)
                                              case-fold bytes)
                                 (%fat-tables (subseq sorted half)
                                              case-fold bytes))
                         'simple-vector))))))

(declaim (inline %fat-match-p))
(defun %fat-match-p (fat sap at end)
  "True if one of the strings of FAT is at AT and ends by END."
  (declare (type fat-teddy fat)
           (type sb-sys:system-area-pointer sap)
           (type fixnum at end))
  (let* ((second (if (< (1+ at) end) (sb-sys:sap-ref-8 sap (1+ at)) 0))
         (folded (if (and (fat-case-fold fat) (<= 65 second 90))
                     (+ second 32)
                     second)))
    (declare (type (unsigned-byte 8) second folded))
    (loop for literal across (the simple-vector
                                  (svref (fat-by-first fat)
                                         (sb-sys:sap-ref-8 sap at)))
          thereis (and (<= (length (the ub8-vector literal)) (- end at))
                       (= (aref (the ub8-vector literal) 1) folded)
                       (literal-at-sap sap at literal (fat-case-fold fat))))))

(defmacro %and-8 (a b)
  (cond
    ((simd-backend-p "avx512")
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     `(avx512bw:u8.64-and ,a ,b)
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     (error "AVX-512BW not available"))
    ((simd-backend-p "avx2")
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     `(avx2:u8.32-and ,a ,b)
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (error "AVX2 not available"))
    (t (error "Scalar backend"))))

(defmacro %high-nibbles (vector nibble)
  "The upper four bits of each byte of VECTOR, as the lower four."
  (cond
    ((simd-backend-p "avx512")
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     `(avx512bw:u8.64-and
       (avx512bw:u8.64!
        (avx512bw:u16.32-shiftr (avx512bw:u16.32! ,vector) 4))
       ,nibble)
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     (error "AVX-512BW not available"))
    ((simd-backend-p "avx2")
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     `(avx2:u8.32-and
       (avx2:u8.32! (avx2:u32.8-shiftr (avx2:u32.8! ,vector) 4))
       ,nibble)
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (error "AVX2 not available"))
    (t (error "Scalar backend"))))

(defmacro %lookup-8 (low high lows highs)
  "The bits of the buckets that LOW and HIGH, nibbles of bytes, are in."
  (cond
    ((simd-backend-p "avx512")
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     `(avx512bw:u8.64-and (avx512bw:u8.64-shuffle ,lows ,low)
                          (avx512bw:u8.64-shuffle ,highs ,high))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
     (error "AVX-512BW not available"))
    ((simd-backend-p "avx2")
     #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     `(avx2:u8.32-and (avx2:u8.32-shuffle ,lows ,low)
                      (avx2:u8.32-shuffle ,highs ,high))
     #-#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
     (error "AVX2 not available"))
    (t (error "Scalar backend"))))

(defmacro %with-nibbles ((low high vector nibble) &body body)
  "Run BODY with LOW and HIGH bound to the halves of the bytes of VECTOR."
  (let ((v (gensym "VECTOR")))
    `(let* ((,v ,vector)
            (,low (%and-8 ,v ,nibble))
            (,high (%high-nibbles ,v ,nibble)))
       ,@body)))

(defmacro %fat-mask (sap at nibble tables)
  "A bit for each place of the vector at AT where some bucket passes.  TABLES
has those of two to four bytes for one half, then for the other."
  (declare (type list tables))
  (let ((bytes (floor (length tables) 4))
        (lows (loop repeat 4 collect (gensym "LOW")))
        (highs (loop repeat 4 collect (gensym "HIGH"))))
    (flet ((half (names)
             (reduce (lambda (a b) `(%and-8 ,a ,b))
                     (loop for (low-table high-table) on names by #'cddr
                           for low in lows
                           for high in highs
                           collect `(%lookup-8 ,low ,high
                                               ,low-table ,high-table)))))
      (let ((form `(%nonzero-mask-8
                    (%or-8 ,(half (subseq tables 0 (* 2 bytes)))
                           ,(half (subseq tables (* 2 bytes)))))))
        (loop for i from (1- bytes) downto 0
              do (setf form `(%with-nibbles (,(nth i lows) ,(nth i highs)
                                             (%load-8 ,sap (+ ,at ,i))
                                             ,nibble)
                               ,form)))
        form))))

(defmacro %with-fat-tables ((fat nibble names) &body body)
  "Run BODY with the halves of the tables of FAT loaded into NAMES."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((count (floor (length names) 2))
         (vectors (loop repeat count collect (gensym "TABLE")))
         (saps (loop repeat count collect (gensym "SAP"))))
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

(defmacro %fat-vectors (fat sap start end names)
  "Return from %FAT-SCAN with the first place in SAP[START..END), which holds
a vector and the bytes read past it, where a string of FAT is, or END."
  (declare (type list names))
  (let* ((width (the fixnum (regex-simd-width 1)))
         (bytes (floor (length names) 4))
         (reach (the (mod 128) (+ width bytes -1))))
    `(%with-fat-tables (,fat nibble ,names)
       (let ((at ,start)
             (done ,start))
         (declare (type fixnum at done))
         (loop
           (let ((mask (%fat-mask ,sap at nibble ,names)))
             (declare (type (unsigned-byte 64) mask))
             (loop while (plusp mask)
                   do (let ((place (+ at (the (mod 64) (ftzcnt mask)))))
                        (when (and (>= place done)
                                   (%fat-match-p ,fat ,sap place ,end))
                          (return-from %fat-scan place))
                        (setf mask (logand mask (1- mask))))))
           (setf done (+ at ,width))
           (when (> (+ done ,(1- bytes)) (1- ,end))
             (return-from %fat-scan ,end))
           ;; the last vector may go over places already looked at
           (setf at (min done (- ,end ,reach))))))))

(defun %fat-scan (fat sap start end)
  "Where the first string of FAT in SAP[START..END) begins, or END; nil if
that span is too short for a vector."
  (declare (type fat-teddy fat)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (optimize (speed 3) (safety 0) (debug 0)))
  #.(let ((width (regex-simd-width 1)))
      (when (plusp width)
        `(case (fat-bytes fat)
           (2 (when (> (- end start) ,width)
                (%fat-vectors fat sap start end
                              (l0 h0 l1 h1 m0 k0 m1 k1))))
           (3 (when (> (- end start) ,(1+ width))
                (%fat-vectors fat sap start end
                              (l0 h0 l1 h1 l2 h2 m0 k0 m1 k1 m2 k2))))
           ,@(when (= width 64)
               `((t (when (> (- end start) ,(+ width 2))
                      (%fat-vectors fat sap start end
                                    (l0 h0 l1 h1 l2 h2 l3 h3
                                     m0 k0 m1 k1 m2 k2 m3 k3))))))))))

(defun fat-teddy-find (fat sap start end)
  "Where the leftmost string of FAT in SAP[START..END) begins, or END."
  (declare (type fat-teddy fat)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (or (%fat-scan fat sap start end)
      (loop for place of-type fixnum from start below end
            when (%fat-match-p fat sap place end)
              return place
            finally (return end))))

;;; regex-teddy.cl ends here
