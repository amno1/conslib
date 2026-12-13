;;; base.cl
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

;;; The vector types, the error and the UTF-8 helpers of the regexp engine.

;;; Code:

(in-package #:cons-rg)

(declaim (optimize (speed 3) (safety 1)))

(deftype ub8-vector () '(simple-array (unsigned-byte 8) (*)))
(deftype u32-vector () '(simple-array (unsigned-byte 32) (*)))

(deftype growable-vector ()
  "A vector of any objects that has a fill pointer and can be extended."
  '(and (vector t) (not simple-array)))

(deftype growable-u8-vector ()
  "A vector of bytes that has a fill pointer and can be extended."
  '(and (vector (unsigned-byte 8)) (not simple-array)))
(deftype fixnum-vector () '(simple-array fixnum (*)))

(define-condition invalid-regexp (error)
  ((message :initarg :message
            :initform "Invalid regular expression"
            :reader invalid-regexp-message))
  (:report (lambda (c s) (write-string (invalid-regexp-message c) s))))

;;; UTF-8 encoding & decoding helpers

(defun code-to-utf8-bytes (code &optional (utf8-p t))
  "Return a list of (UNSIGNED-BYTE 8) bytes for CODE.
When UTF8-P is nil or CODE < 128, emits one byte (low 8 bits)."
  (declare (type fixnum code))
  (cond
    ((or (not utf8-p) (< code 128))
     (list (logand code #xff)))
    ((< code #x800)
     (list (logior #xc0 (ash code -6))
           (logior #x80 (logand code #x3f))))
    ((< code #x10000)
     (list (logior #xe0 (ash code -12))
           (logior #x80 (logand (ash code -6) #x3f))
           (logior #x80 (logand code #x3f))))
    ((<= code #x10ffff)
     (list (logior #xf0 (ash code -18))
           (logior #x80 (logand (ash code -12) #x3f))
           (logior #x80 (logand (ash code -6) #x3f))
           (logior #x80 (logand code #x3f))))
    (t
     (list (logand code #xff)))))

(defun codes-to-utf8-vector (codes &optional (utf8-p t))
  "Encode a list of character codes CODES into a UB8-VECTOR."
  ;; Accumulates variable-length byte sequences.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((bytes nil))
    (dolist (code codes)
      (dolist (b (code-to-utf8-bytes code utf8-p))
        (push b bytes)))
    (let* ((list (nreverse bytes))
           (vec (make-array (length list) :element-type '(unsigned-byte 8))))
      (loop for b in list
            for i of-type fixnum from 0
            do (setf (aref vec i) b))
      vec)))

(declaim (inline utf8-cont-p utf8-decode-sap))
(defun utf8-cont-p (byte)
  (declare (type (unsigned-byte 8) byte))
  (= (logand byte #xc0) #x80))

(defun utf8-decode-sap (sap pos stop)
  "Decode one UTF-8 character starting at POS (< STOP) in SAP.
Returns (VALUES CODEPOINT NEXT-POS). Invalid or truncated sequences fall
back to a single raw byte."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pos stop)
           (optimize (speed 3) (safety 0)))
  (let ((b0 (sb-sys:sap-ref-8 sap pos)))
    (declare (type (unsigned-byte 8) b0))
    (when (< b0 128)
      (return-from utf8-decode-sap (values b0 (1+ pos))))
    (cond
      ((and (= (logand b0 #xe0) #xc0)
            (<= (+ pos 2) stop))
       (let ((b1 (sb-sys:sap-ref-8 sap (1+ pos))))
         (if (utf8-cont-p b1)
             (let ((cp (logior (ash (logand b0 #x1f) 6)
                               (logand b1 #x3f))))
               (if (>= cp #x80)
                   (values cp (+ pos 2))
                   (values b0 (1+ pos))))
             (values b0 (1+ pos)))))
      ((and (= (logand b0 #xf0) #xe0)
            (<= (+ pos 3) stop))
       (let ((b1 (sb-sys:sap-ref-8 sap (1+ pos)))
             (b2 (sb-sys:sap-ref-8 sap (+ pos 2))))
         (if (and (utf8-cont-p b1) (utf8-cont-p b2))
             (let ((cp (logior (ash (logand b0 #x0f) 12)
                               (ash (logand b1 #x3f) 6)
                               (logand b2 #x3f))))
               (if (and (>= cp #x800) (not (<= #xd800 cp #xdfff)))
                   (values cp (+ pos 3))
                   (values b0 (1+ pos))))
             (values b0 (1+ pos)))))
      ((and (= (logand b0 #xf8) #xf0)
            (<= (+ pos 4) stop))
       (let ((b1 (sb-sys:sap-ref-8 sap (1+ pos)))
             (b2 (sb-sys:sap-ref-8 sap (+ pos 2)))
             (b3 (sb-sys:sap-ref-8 sap (+ pos 3))))
         (if (and (utf8-cont-p b1) (utf8-cont-p b2) (utf8-cont-p b3))
             (let ((cp (logior (ash (logand b0 #x07) 18)
                               (ash (logand b1 #x3f) 12)
                               (ash (logand b2 #x3f) 6)
                               (logand b3 #x3f))))
               (if (<= #x10000 cp #x10ffff)
                   (values cp (+ pos 4))
                   (values b0 (1+ pos))))
             (values b0 (1+ pos)))))
      (t
       (values b0 (1+ pos))))))

;;; base.cl ends here
