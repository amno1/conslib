;;; duration.cl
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

;;; Durations as sleep and timeout take them: a C floating point number
;;; with an optional s, m, h or d suffix, rounded up as gnulib does, their
;;; conversion to a timespec, and sleeping that long.

;;; Code:

(in-package :conslib.duration)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +time-t-max+ +long-max+)
(defconstant +time-t-min+ (- -1 +long-max+))
(defconstant +lc-numeric-mask+ 2)

(sb-ext:defglobal *c-numeric-locale* nil)
(sb-ext:defglobal *c-locale-lock*
    (sb-thread:make-mutex :name "conslib-duration-c-locale"))

(defun %drop-c-locale ()
  "Free cached C numeric locale before saving an image."
  (let ((loc *c-numeric-locale*))
    (when (and loc (not (sb-sys:sap= loc (sb-sys:int-sap 0))))
      (%freelocale loc))
    (setf *c-numeric-locale* nil)))

(pushnew '%drop-c-locale sb-ext:*save-hooks*)

(defun %c-numeric-locale ()
  "Return a cached thread-safe LC_NUMERIC=\"C\" locale_t handle, or NIL."
  ;; The SAPs are boxed at the full call to %NEWLOCALE.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or *c-numeric-locale*
      (sb-thread:with-mutex (*c-locale-lock*)
        (or *c-numeric-locale*
            (let ((loc (%newlocale +lc-numeric-mask+ "C" (sb-sys:int-sap 0))))
              (unless (sb-sys:sap= loc (sb-sys:int-sap 0))
                (setf *c-numeric-locale* loc)))))))

;; C's DBL_EPSILON.  DOUBLE-FLOAT-EPSILON is about half of it.
(defconstant +dbl-epsilon+ (scale-float 1.0d0 -52))
(defconstant +dbl-true-min+ least-positive-double-float)

(declaim (ftype (function (double-float) (values boolean &optional))
                %nanp %signbitp)
         (ftype (function (double-float errno) (values double-float &optional))
                dtimespec-bound)
         (ftype (function (string) (values double-float fixnum errno &optional))
                cl-strtod)
         (ftype (function (double-float)
                         (values s64 (signed-byte 32) &optional))
                dtotimespec)
         (ftype (function (character)
                          (values (or null (integer 1 86400)) &optional))
                %suffix-multiplier)
         (ftype (function (string) (values (or null double-float) &optional))
                parse-duration))

(defmacro %with-traps-masked (&body body)
  "Run BODY with the floating point traps off, as C runs."
  `(sb-int:with-float-traps-masked
       (:overflow :underflow :invalid :divide-by-zero :inexact)
     ,@body))

(declaim (inline %nanp %signbitp))
(defun %nanp (x)
  (/= x x))

(defun %signbitp (x)
  (minusp (sb-kernel:double-float-bits x)))

(defun dtimespec-bound (c err)
  "C nudged upward, as gnulib dtimespec_bound; ERR is the errno strtod left."
  (%with-traps-masked
    (if (and (= err sb-posix:erange) (= c 0.0d0))
        (if (%signbitp c)
            (- +dbl-true-min+)
            +dbl-true-min+)
        (let ((phi (* (/ +dbl-epsilon+ 2.0d0) (+ 1.0d0 +dbl-epsilon+))))
          (+ c (* phi c))))))

(declaim (inline %strtod-at))
(defun %strtod-at (base)
  "Value, bytes used and errno of strtod on the C string at BASE."
  (declare (type sb-sys:system-area-pointer base))
  ;; Only the out-of-line copy returns the value boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((end sb-sys:system-area-pointer))
    (clear-errno)
    (let* ((value (%strtod base (sb-alien:addr end)))
           (err (errno)))
      (declare (type double-float value))
      (values value (the fixnum (sb-sys:sap- end base)) err))))

(declaim (inline %strtod-in-c-locale))
(defun %strtod-in-c-locale (base)
  "Like %STRTOD-AT, with a period as the decimal point (thread-safe via strtod_l)."
  (declare (type sb-sys:system-area-pointer base))
  ;; Only the out-of-line copy returns the value boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((loc (%c-numeric-locale)))
    (if loc
        (sb-alien:with-alien ((end sb-sys:system-area-pointer))
          (clear-errno)
          (let* ((value (%strtod-l base (sb-alien:addr end) loc))
                 (err (errno)))
            (declare (type double-float value))
            (values value (the fixnum (sb-sys:sap- end base)) err)))
        (let ((saved (%setlocale +lc-numeric+ nil)))
          (%setlocale +lc-numeric+ "C")
          (unwind-protect (%strtod-at base)
            (when saved
              (%setlocale +lc-numeric+ saved)))))))

(defun %c-bytes (string)
  "The low bytes of STRING followed by a NUL."
  (declare (type cstring string))
  (let* ((n (length string))
         (octets (make-array (1+ n) :element-type '(unsigned-byte 8)
                                    :initial-element 0)))
    (dotimes (i n octets)
      (setf (aref octets i) (ldb (byte 8 0) (char-code (char string i)))))))

(declaim (inline %suffix-multiplier %best-strtod))
(defun %suffix-multiplier (ch)
  (case ch
    (#\s 1)
    (#\m 60)
    (#\h 3600)
    (#\d 86400)
    (t nil)))

(defun %best-strtod (base length)
  "Value, bytes used and errno of the number at BASE, of LENGTH bytes."
  (declare (type sb-sys:system-area-pointer base)
           (type fixnum length))
  ;; Only the out-of-line copy returns the value boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (value used err) (%strtod-at base)
    (if (or (>= used length)
            (and (= (1+ used) length)
                 (%suffix-multiplier (code-char (sb-sys:sap-ref-8 base used)))))
        (values value used err)
        (multiple-value-bind (c-value c-used c-err) (%strtod-in-c-locale base)
          (if (> c-used used)
              (values c-value c-used c-err)
              (values value used err))))))

;; The locale's strtod, retried in the C locale when it stops early, so both
;; "1,5" and "1.5" work where the decimal point is a comma (gnulib cl_strtod).
(defun cl-strtod (str)
  "Value, end index and errno of the number leading STR."
  (with-cstrings (str)
    (let ((octets (%c-bytes str)))
      (sb-sys:with-pinned-objects (octets)
        (%with-traps-masked
          (%best-strtod (sb-sys:vector-sap octets) (length str)))))))

(defun %apply-suffix (seconds str index)
  "Return SECONDS in the unit written at INDEX of STR, or NIL if it is none."
  (declare (type double-float seconds)
           (type cstring str)
           (type fixnum index))
  ;; The duration is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((multiplier (case (- (length str) index)
                      (0 1)
                      (1 (%suffix-multiplier (char str index))))))
    ;; Rounded up again even where there is nothing to multiply, as GNU does.
    (and multiplier
         (dtimespec-bound (* seconds (float multiplier 0.0d0)) 0))))

(defun dtotimespec (sec)
  "Return SEC as (values tv_sec tv_nsec), rounded up and kept in range."
  ;; The seconds are returned as boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%with-traps-masked
    (cond
      ((not (< (float +time-t-min+ 0.0d0) sec))
       (values +time-t-min+ 0))
      ((not (< sec 9223372036854775808.0d0))
       (values +time-t-max+ 999999999))
      (t
       (let* ((s (truncate sec))
              (frac (* 1000000000.0d0 (- sec (float s 0.0d0))))
              (ns (truncate frac)))
         (when (< (float ns 0.0d0) frac)
           (incf ns))
         (incf s (floor ns 1000000000))
         (setf ns (mod ns 1000000000))
         (values s ns))))))

(defun parse-duration (arg)
  "Seconds meant by ARG, written NUMBER[SUFFIX], or NIL if it is invalid."
  ;; The duration is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (arg)
    (%with-traps-masked
      (multiple-value-bind (value end err) (cl-strtod arg)
        (when (plusp end)
          (let ((seconds (dtimespec-bound value err)))
            (declare (type double-float seconds))
            (unless (or (%nanp seconds) (not (<= 0.0d0 seconds)))
              (%apply-suffix seconds arg end))))))))

(defun %pause-while-interrupted ()
  "Wait for signals for as long as pause(2) is merely interrupted."
  (loop
    ;; pause(2) only ever returns by failing.
    (clear-errno)
    (%pause)
    (unless (= (errno) sb-posix:eintr)
      (return (values)))))

(defun xnanosleep (seconds)
  "Sleep for SECONDS, resuming across EINTR.
Returns NIL on success or errno on clock failure."
  ;; This is more than a timespec holds, so we pause.  If pause fails, we
  ;; sleep as long as we can, like gnulib.  FLOAT-NAN-P inspects the bits
  ;; without trapping.
  (when (and (not (sb-ext:float-nan-p seconds))
             (<= (float +time-t-max+ 0.0d0) seconds))
    (%pause-while-interrupted))
  (multiple-value-bind (sec nsec) (dtotimespec seconds)
    ;; 64-bit fields cover both LP64 and time64/x32 struct timespec.
    (sb-alien:with-alien ((ts (array (sb-alien:signed 64) 2)))
      (setf (sb-alien:deref ts 0) sec
            (sb-alien:deref ts 1) nsec)
      (loop with sap = (sb-alien:alien-sap ts)
            do (clear-errno)
               (when (zerop (%nanosleep sap sap))
                 (return nil))
               (let ((err (errno)))
                 (unless (= err sb-posix:eintr)
                   (return err)))))))

;;; duration.cl ends here
