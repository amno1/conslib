;;; time-format.cl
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

;;; strftime with the extensions of GNU's nstrftime: widths and flags, %N, %q,
;;; %s and the %:z forms.

;;; Code:

(in-package :consutils.common)

(declaim (optimize (speed 3) (safety 1)))

(deftype sec () 'fixnum)
(deftype nsec () '(integer 0 999999999))
(deftype width () '(or null (integer 0 4096)))

(declaim (ftype (function (fixnum width character t &optional fixnum)
                          (values simple-string &optional))
                %pad-number)
         (ftype (function (nsec width) (values simple-string &optional))
                %format-nanoseconds)
         (ftype
          (function (fixnum (integer 0 3)) (values simple-string &optional))
          %format-timezone)
         (ftype (function (cstring sb-sys:system-area-pointer)
                          (values (or null simple-string) &optional))
                %call-strftime))

(defun %pad-number (val width pad-char plus-flag &optional (digits 4))
  "Return VAL padded to WIDTH with PAD-CHAR.  PLUS-FLAG asks for a + where VAL
or WIDTH is wider than the DIGITS the field usually has."
  (let* ((neg (minusp val))
         (abs-str (princ-to-string (abs val)))
         (sign (cond (neg "-")
                     ((and plus-flag (> (length abs-str) digits)) "+")
                     ((and plus-flag width (> width digits)) "+")
                     (t "")))
         (need (if width (max 0 (- width (length sign) (length abs-str))) 0)))
    (declare (type simple-string abs-str sign))
    (with-output-to-string (out)
      (declare (type fixnum need))
      (if (char= pad-char #\Space)
          (progn
            (dotimes (i need) (write-char #\Space out))
            (write-string sign out)
            (write-string abs-str out))
          (progn
            (write-string sign out)
            (dotimes (i need) (write-char pad-char out))
            (write-string abs-str out))))))

(defun %format-nanoseconds (nsec width)
  (let ((w (if (or (null width) (zerop width)) 9 width)))
    (declare (type (integer 0 4096) w))
    (cond
      ((= w 9) (format nil "~9,'0d" nsec))
      ((< w 9)
       (let ((div (expt 10 (the (integer 0 9) (- 9 w)))))
         (format nil "~v,'0d" w (floor nsec div))))
      (t
       (with-output-to-string (out)
         (format out "~9,'0d" nsec)
         (dotimes (i (- w 9)) (write-char #\0 out)))))))

(defun %format-timezone (gmtoff colons)
  (let* ((neg (minusp gmtoff))
         (total (abs gmtoff))
         (hrs (floor total 3600))
         (rem (mod total 3600))
         (mins (floor rem 60))
         (secs (mod rem 60))
         (sign (if neg #\- #\+)))
    (declare (type (integer 0 #.most-positive-fixnum) total hrs)
             (type (integer 0 3599) rem)
             (type (integer 0 59) mins secs))
    (ecase colons
      (0 (format nil "~c~2,'0d~2,'0d" sign hrs mins))
      (1 (format nil "~c~2,'0d:~2,'0d" sign hrs mins))
      (2 (format nil "~c~2,'0d:~2,'0d:~2,'0d" sign hrs mins secs))
      (3 (cond ((not (zerop secs))
                (format nil "~c~2,'0d:~2,'0d:~2,'0d" sign hrs mins secs))
               ((not (zerop mins))
                (format nil "~c~2,'0d:~2,'0d" sign hrs mins))
               (t (format nil "~c~2,'0d" sign hrs)))))))

(declaim (inline %upcase-ascii))
(defun %upcase-ascii (string)
  "Return STRING with its ASCII letters in upper case, as GNU does for %^."
  (declare (type string string))
  ;; The strings are of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (map 'string (lambda (c) (if (lowercase-char-p c :ascii) (char-upcase c) c)) string))

(defun %long-strftime (fmt tm-sap)
  "Return what strftime makes of FMT, # and a directive, or NIL, with room for
long or non-ASCII results."
  (declare (type cstring fmt)
           (type sb-sys:system-area-pointer tm-sap))
  ;; Sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for size = 256 then (* 2 size)
        while (<= size 8192)
        do (let* ((buf (make-array size :element-type '(unsigned-byte 8)))
                  (n (sb-sys:with-pinned-objects (buf)
                       (%strftime (sb-sys:vector-sap buf) size fmt tm-sap))))
             (when (plusp n)
               (return (system-string (subseq buf 1 n) (1- n)))))))

(declaim (inline %call-strftime))
(defun %call-strftime (directive tm-sap)
  "Return what glibc strftime makes of DIRECTIVE at TM-SAP, or NIL."
  (declare (type cstring directive)
           (type sb-sys:system-area-pointer tm-sap))
  ;; The name is encoded by the foreign call, and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; The # in front tells an empty result from a failure.
  (let ((fmt (concatenate 'cstring "#" directive)))
    (sb-alien:with-alien ((buffer (array sb-alien:unsigned-char 256)))
      (let* ((sap (sb-alien:alien-sap buffer))
             (n (%strftime sap 256 fmt tm-sap)))
        (if (plusp n)
            ;; Mostly digits and ASCII names, which need no decoding.
            (let ((text (make-string (1- n) :element-type 'character)))
              (if (loop for i of-type fixnum from 1 below n
                        for byte = (sb-sys:sap-ref-8 sap i)
                        always (< byte 128)
                        do (setf (schar text (1- i)) (code-char byte)))
                  text
                  (%long-strftime fmt tm-sap)))
            (%long-strftime fmt tm-sap))))))

(declaim (type cstring *strftime-convs*))
(defparameter *strftime-convs*
  "aAbBcCdDeFgGhHIjklmMpPrRStTuUVwWxXyYZ")

(declaim (inline %parse-directive %emit-directive)
         (ftype (function (cstring fixnum fixnum)
                          (values fixnum character boolean boolean
                                  (or null character)
                                  width (integer 0 100000) &optional))
                %parse-directive)
         (ftype
          (function (stream cstring fixnum fixnum sb-sys:system-area-pointer
                            sec nsec (signed-byte 32) (signed-byte 32) fixnum)
                    (values fixnum &optional))
          %emit-directive))

(defun %parse-directive (format start len)
  "Parse flags, width, colons, and E/O modifier of FORMAT starting at START
('%'). Returns (VALUES NEXT-POS PAD NO-PAD PLUS-FLAG CASE-FLAG WIDTH COLONS)."
  (declare (type cstring format)
           (type fixnum start len))
  (let ((i (1+ start))
        (pad #\0)
        (no-pad nil)
        (plus-flag nil)
        (case-flag nil)
        (width nil)
        (colons 0))
    (declare (type fixnum i)
             (type character pad)
             (type width width)
             (type (integer 0 100000) colons))
    (loop while (< i len)
          do (case (char format i)
               (#\- (setf no-pad t) (incf i))
               (#\_ (setf pad #\Space no-pad nil) (incf i))
               (#\0 (setf pad #\0 no-pad nil) (incf i))
               (#\+ (setf plus-flag t pad #\0 no-pad nil) (incf i))
               ((#\^ #\#) (setf case-flag (char format i)) (incf i))
               (t (return))))
    (let ((wstart i))
      (loop while (and (< i len) (digit-char-p (char format i)))
            do (incf i))
      (when (> i wstart)
        (setf width (loop with value of-type (integer 0 4096) = 0
                          for k from wstart below i
                          do (setf value
                                   (min 4096 (+ (* value 10)
                                                (digit-char-p
                                                 (char format k)))))
                          finally (return value)))))
    (loop while (and (< i len) (char= (char format i) #\:))
          do (incf colons) (incf i))
    (when (and (< i len) (or (char= (char format i) #\E)
                             (char= (char format i) #\O)))
      (incf i))
    (values i pad no-pad plus-flag case-flag width colons)))

(defun %emit-directive
    (out format start len tm-sap sec nsec tm-mon tm-year tm-gmtoff)
  "Emit one '%' directive from FORMAT[START..LEN) to OUT; return next index."
  (declare (type stream out)
           (type cstring format)
           (type fixnum start len tm-gmtoff)
           (type sec sec)
           (type nsec nsec)
           (type (signed-byte 32) tm-mon tm-year)
           (type sb-sys:system-area-pointer tm-sap))
  (multiple-value-bind (i pad no-pad plus-flag case-flag width colons)
      (%parse-directive format start len)
    (declare (type fixnum i)
             (type character pad)
             (type width width)
             (type (integer 0 100000) colons))
    (when (>= i len)
      (write-string format out :start start :end len)
      (return-from %emit-directive len))
    (let ((conv (char format i))
          (next (1+ i))
          (simple-p (= (1+ i) (+ start 2))))
      (declare (type fixnum next))
      (cond
        ((and simple-p (char= conv #\%))
         (write-char #\% out))
        ((and simple-p (char= conv #\n))
         (write-char #\Newline out))
        ((and simple-p (char= conv #\t))
         (write-char #\Tab out))
        ((and (zerop colons) (char= conv #\N))
         (write-string (%format-nanoseconds nsec width) out))
        ((and (zerop colons) (char= conv #\q))
         (write-string (%pad-number (1+ (floor tm-mon 3)) (if no-pad nil width)
                                    pad nil) out))
        ((and (zerop colons) (char= conv #\s))
         (write-string (%pad-number sec (if no-pad nil width) pad nil) out))
        ((and (<= colons 3) (char= conv #\z))
         (let ((tzs (%format-timezone tm-gmtoff colons)))
           (when (and width (> width (length tzs)))
             (dotimes (k (- width (length tzs)))
               (write-char (if (char= pad #\0) #\Space pad) out)))
           (write-string tzs out)))
        ((and plus-flag (char= conv #\Y))
         (write-string (%pad-number tm-year (or width 4) #\0 t) out))
        ((and plus-flag (char= conv #\C))
         (write-string (%pad-number (floor tm-year 100) (or width 2) #\0 t 2)
                       out))
        ((and (zerop colons) (find conv *strftime-convs*))
         (let ((res (%call-strftime (subseq format start next) tm-sap)))
           (if res
               (write-string (if (eql case-flag #\^) (%upcase-ascii res) res)
                             out)
               (write-string format out :start start :end next))))
        (t
         (write-string format out :start start :end next)))
      next)))

(defun write-time-format (out format tm-sap sec nsec)
  "Write to OUT the time as FORMAT says, with GNU's extensions to strftime.

TM-SAP points to the struct tm of the time, SEC and NSEC are the time since
the epoch."
  (declare (type stream out)
           (type cstring format)
           (type sb-sys:system-area-pointer tm-sap)
           (type sec sec)
           (type nsec nsec))
  ;; The zone offset is a signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((tm-mon (sb-sys:signed-sap-ref-32 tm-sap 16))
        (tm-year (+ 1900 (sb-sys:signed-sap-ref-32 tm-sap 20)))
        (tm-gmtoff (the fixnum (sb-sys:signed-sap-ref-64 tm-sap 40)))
        (len (length format))
        (i 0))
    (declare (type (signed-byte 32) tm-mon tm-year)
             (type fixnum len i))
    (loop while (< i len)
          for pct = (position #\% format :start i)
          for lit-end of-type fixnum = (or pct len)
          do (when (> lit-end i)
               (write-string format out :start i :end lit-end))
             (setf i (if pct
                         (%emit-directive out format pct len tm-sap sec nsec
                                          tm-mon tm-year tm-gmtoff)
                         lit-end)))))

;;; time-format.cl ends here
