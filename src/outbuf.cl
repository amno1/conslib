;;; outbuf.cl -- a buffer for output that is written in pieces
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

;;; An OUTBUF collects bytes and writes them to a descriptor when it is full.
;;; The first write that fails is kept in OUTBUF-ERROR.

;;; Code:

(in-package #:conslib.io)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %memcpy))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("memcpy" %memcpy) sb-alien:void
    (to sb-sys:system-area-pointer)
    (from sb-sys:system-area-pointer)
    (n sb-alien:unsigned-long)))

(defconstant +outbuf-size+ (* 128 1024)
  "How many bytes the output buffer holds at first, before it is written.")

(defstruct (outbuf (:copier nil)
                   (:constructor make-outbuf (fd))
                   (:constructor %make-borrowed-outbuf
                                 (fd sap size &aux (owned-p nil))))
  "Bytes that wait to be written to the descriptor FD. SAP points at the buffer,
which holds SIZE bytes, and the first FILL bytes are waiting. ERROR is the errno
of the first write that failed. After that nothing more is written. When OWNED-P
is NIL, SAP is borrowed and not freed. When WRITE-FN is non-NIL, it is called as
(FUNCALL WRITE-FN SAP N) instead of writing directly to FD."
  (fd 1 :type fixnum)
  (size +outbuf-size+ :type fixnum)
  (sap (alloc-pages +outbuf-size+) :type sb-sys:system-area-pointer)
  (fill 0 :type fixnum)
  (error nil :type (or null fixnum))
  (owned-p t :type boolean)
  (write-fn nil :type (or null function)))

(defun free-outbuf (out)
  "Release the foreign buffer owned by OUT."
  (declare (type outbuf out))
  ;; Storing a pointer in a slot boxes it.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (outbuf-owned-p out)
             (not (zerop (sb-sys:sap-int (outbuf-sap out)))))
    (%free (outbuf-sap out))
    (setf (outbuf-sap out) (sb-sys:int-sap 0)
          (outbuf-size out) 0
          (outbuf-fill out) 0))
  nil)

(defmacro with-outbuf ((var fd) &body body)
  "Bind VAR to a new OUTBUF for FD and free its pages when BODY exits."
  `(let ((,var (make-outbuf ,fd)))
     (unwind-protect
          (progn ,@body)
       (free-outbuf ,var))))

(defun outbuf-flush (out)
  "Write what OUT holds. Returns the errno if a write failed, or NIL."
  (declare (type outbuf out))
  (when (and (plusp (outbuf-fill out)) (null (outbuf-error out)))
    (let ((fn (outbuf-write-fn out)))
      (setf (outbuf-error out)
            (if fn
                (funcall fn (outbuf-sap out) (outbuf-fill out))
                (full-write (outbuf-fd out) (outbuf-sap out)
                            (outbuf-fill out))))))
  (setf (outbuf-fill out) 0)
  (outbuf-error out))

(defun outbuf-reserve (out n)
  "Make room in OUT for N more bytes: write what it holds, and make the buffer
bigger if N is more than it can hold."
  (declare (type outbuf out)
           (type fixnum n))
  (outbuf-flush out)
  (when (> n (outbuf-size out))
    (let ((size (max (* 2 (outbuf-size out))
                     (logand (+ n 4095) (lognot 4095)))))
      (declare (type fixnum size))
      (when (outbuf-owned-p out)
        (%free (outbuf-sap out)))
      (setf (outbuf-sap out) (alloc-pages size)
            (outbuf-size out) size
            (outbuf-owned-p out) t)))
  nil)

(declaim (inline %copy-small))
(defun %copy-small (from from-offset to to-offset n)
  "Copy N bytes, under 16 of them, from FROM at FROM-OFFSET to TO at TO-OFFSET
with one or two loads and stores."
  (declare (type sb-sys:system-area-pointer from to)
           (type fixnum from-offset to-offset n))
  (cond
    ((>= n 8)
     (let ((head (sb-sys:sap-ref-64 from from-offset))
           (tail (sb-sys:sap-ref-64 from (+ from-offset (- n 8)))))
       (setf (sb-sys:sap-ref-64 to to-offset) head
             (sb-sys:sap-ref-64 to (+ to-offset (- n 8))) tail)))
    ((>= n 4)
     (let ((head (sb-sys:sap-ref-32 from from-offset))
           (tail (sb-sys:sap-ref-32 from (+ from-offset (- n 4)))))
       (setf (sb-sys:sap-ref-32 to to-offset) head
             (sb-sys:sap-ref-32 to (+ to-offset (- n 4))) tail)))
    (t
     (loop for i of-type fixnum from 0 below n
           do (setf (sb-sys:sap-ref-8 to (+ to-offset i))
                    (sb-sys:sap-ref-8 from (+ from-offset i))))))
  nil)

(declaim (inline %copy-bytes))
(defun %copy-bytes (from from-offset to to-offset n)
  "Copy N bytes from FROM at FROM-OFFSET to TO at TO-OFFSET.  Spans of under 16
bytes, which are most of them, are copied with one or two loads and stores, and
longer ones with memcpy."
  (declare (type sb-sys:system-area-pointer from to)
           (type fixnum from-offset to-offset n))
  (if (>= n 16)
      (%memcpy (sb-sys:sap+ to to-offset) (sb-sys:sap+ from from-offset) n)
      (%copy-small from from-offset to to-offset n))
  nil)
;;; Unchecked inline primitives; callers ensure room beforehand.

(declaim (inline %put-byte-inline))
(defun %put-byte-inline (out-sap out-fill byte)
  "Write BYTE to OUT-SAP at OUT-FILL without checking capacity and return the
new fill."
  (declare (type sb-sys:system-area-pointer out-sap)
           (type fixnum out-fill)
           (type (unsigned-byte 8) byte))
  (setf (sb-sys:sap-ref-8 out-sap out-fill) byte)
  (the fixnum (1+ out-fill)))

(declaim (inline %put-octets-inline))
(defun %put-octets-inline (out-sap out-fill octets)
  "Copy OCTETS to OUT-SAP at OUT-FILL without checking capacity or making a
foreign call, and return the new fill."
  (declare (type sb-sys:system-area-pointer out-sap)
           (type fixnum out-fill)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((n (length octets)))
    (declare (type fixnum n))
    (cond
      ((= n 1)
       (setf (sb-sys:sap-ref-8 out-sap out-fill) (aref octets 0)))
      ((< n 16)
       (loop for i of-type fixnum from 0 below n
             do (setf (sb-sys:sap-ref-8 out-sap (+ out-fill i))
                      (aref octets i))))
      (t
       (sb-kernel:copy-ub8-to-system-area octets 0 out-sap out-fill n)))
    (the fixnum (+ out-fill n))))

;;; Checked writers

(declaim (inline outbuf-put-byte))
(defun outbuf-put-byte (out byte)
  "Add BYTE to OUT."
  (declare (type outbuf out)
           (type (unsigned-byte 8) byte))
  (when (= (outbuf-fill out) (outbuf-size out))
    (outbuf-flush out))
  (setf (outbuf-fill out)
        (%put-byte-inline (outbuf-sap out) (outbuf-fill out) byte)))

(defun %put-span-slow (out sap start end)
  "Add the bytes SAP[START..END) to OUT when they do not fit in what is left of
its buffer. Spans at least as large as OUT are written straight from SAP."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  ;; The pointer is boxed when it is passed on to the write function.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (- end start)))
    (declare (type fixnum n))
    (outbuf-flush out)
    (cond
      ((>= n (outbuf-size out))
       (when (null (outbuf-error out))
         (let ((fn (outbuf-write-fn out))
               (src (sb-sys:sap+ sap start)))
           (setf (outbuf-error out)
                 (if fn
                     (funcall fn src n)
                     (full-write (outbuf-fd out) src n))))))
      (t
       (%copy-bytes sap start (outbuf-sap out) 0 n)
       (setf (outbuf-fill out) n)))))

(declaim (inline outbuf-put-span))
(defun outbuf-put-span (out sap start end)
  "Add the bytes SAP[START..END) to OUT."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((n (- end start))
        (fill (outbuf-fill out)))
    (declare (type fixnum n fill))
    (cond
      ((<= n (- (outbuf-size out) fill))
       (setf (outbuf-fill out)
             (cond
               ((>= n 16)
                (%memcpy (sb-sys:sap+ (outbuf-sap out) fill)
                         (sb-sys:sap+ sap start) n)
                (the fixnum (+ fill n)))
               (t
                (%copy-small sap start (outbuf-sap out) fill n)
                (the fixnum (+ fill n))))))
      (t (%put-span-slow out sap start end)))))

(defun %put-octets-slow (out octets)
  "Add OCTETS to OUT when it does not fit in what is left of its buffer."
  (declare (type outbuf out)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((n (length octets)))
    (declare (type fixnum n))
    (outbuf-reserve out n)
    (when (plusp n)
      (sb-kernel:copy-ub8-to-system-area octets 0 (outbuf-sap out) 0 n))
    (setf (outbuf-fill out) n)))

(declaim (inline outbuf-put-octets))
(defun outbuf-put-octets (out octets)
  "Add the bytes in the vector OCTETS to OUT."
  (declare (type outbuf out)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((n (length octets))
        (fill (outbuf-fill out)))
    (declare (type fixnum n fill))
    (cond
      ((<= n (- (outbuf-size out) fill))
       (setf (outbuf-fill out)
             (%put-octets-inline (outbuf-sap out) fill octets)))
      (t (%put-octets-slow out octets)))))


;;; outbuf.cl ends here

