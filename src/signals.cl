;;; signals.cl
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

;;; Signal names and numbers, as gnulib's sig2str and operand2sig have them.

;;; Code:

(in-package :consutils.common)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +signum-max+ 64)

;;; Linux x86_64 signals from gnulib sig2str.c & coreutils term-sig.h

(defparameter *signal-table*
  '((1 . "HUP")   (2 . "INT")    (3 . "QUIT")  (4 . "ILL")     (5 . "TRAP")
    (6 . "ABRT")  (8 . "FPE")    (9 . "KILL")  (11 . "SEGV")   (7 . "BUS")
    (13 . "PIPE") (14 . "ALRM")  (15 . "TERM") (10 . "USR1")   (12 . "USR2")
    (17 . "CHLD") (23 . "URG")   (19 . "STOP") (20 . "TSTP")   (18 . "CONT")
    (21 . "TTIN") (22 . "TTOU")  (31 . "SYS")  (29 . "POLL")   (26 . "VTALRM")
    (27 . "PROF") (24 . "XCPU")  (25 . "XFSZ") (6 . "IOT")     (17 . "CLD")
    (30 . "PWR")  (28 . "WINCH") (29 . "IO")   (16 . "STKFLT") (0 . "EXIT")))

(defun %numeric-sig (operand)
  "Signal number written in digits, as a number or a wait status, or -1."
  (declare (type cstring operand))
  ;; Signal numbers are parsed from arbitrary-length digit strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (val end) (parse-integer operand :junk-allowed t)
    (if (and val
             (= end (length operand))
             (typep val '(integer 0 #x7fffffffffffffff)))
        (logand val (if (>= val #xff) #xff #x7f))
        -1)))

(defun %ascii-upcase (string)
  "STRING with the letters a to z in upper case."
  (declare (type cstring string))
  ;; The result is built by the generic MAP.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (map 'string (lambda (c)
                 (if (lowercase-char-p c :ascii)
                     (code-char (- (char-code c) 32))
                     c))
       string))

(defun %listed-sig (name)
  "Number of the signal NAME in the table or written in digits, or NIL."
  ;; Names and numbers are of unknown length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((car (rassoc name *signal-table* :test #'string=)))
        ((and (plusp (length name))
              (every (lambda (c) (decimal-digit-char-p c :ascii)) name))
         (let ((v (parse-integer name)))
           (and (<= v +signum-max+) v)))))

(defun %rt-offset-sig (name base low high)
  "BASE plus the signed offset after the five letters of NAME, if the offset
is within LOW and HIGH."
  ;; Offsets are parsed from arbitrary-length digit strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((len (length name)))
    (cond ((= len 5) base)
          ((and (find (char name 5) "+-")
                (>= len 7)
                (loop for i from 6 below len
                      always (decimal-digit-char-p (char name i) :ascii)))
           (let ((offset (parse-integer name :start 5)))
             (and (<= low offset high)
                  (+ base offset)))))))

(defun %realtime-sig (name)
  "Number of the real-time signal NAME, such as RTMIN+2, or NIL."
  ;; The signal numbers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rtmin (%sigrtmin))
        (rtmax (%sigrtmax)))
    (flet ((prefix-p (prefix)
             (and (>= (length name) 5)
                  (string= name prefix :end1 5))))
      (cond ((and (> rtmin 0) (prefix-p "RTMIN"))
             (%rt-offset-sig name rtmin 0 (- rtmax rtmin)))
            ((and (> rtmax 0) (prefix-p "RTMAX"))
             (%rt-offset-sig name rtmax (- rtmin rtmax) 0))))))

(defun %named-sig (operand)
  "Signal number of the name OPERAND, with or without SIG, or -1."
  (declare (type cstring operand))
  ;; The signal number is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((name (%ascii-upcase operand)))
    (or (%listed-sig name)
        (%realtime-sig name)
        (and (>= (length name) 3)
             (string= name "SIG" :end1 3)
             (let ((short (subseq name 3)))
               (or (%listed-sig short)
                   (%realtime-sig short))))
        -1)))

(defun signal-number (operand)
  "Return the signal number, 0 to 64, that OPERAND means, or NIL.

OPERAND is a name, with or without SIG, or digits meaning a number or a wait
status."
  (declare (type string operand))
  ;; The signal number is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (operand)
    (let ((sig (if (and (plusp (length operand))
                        (decimal-digit-char-p (char operand 0) :ascii))
                   (%numeric-sig operand)
                   (%named-sig operand))))
      (and (<= 0 sig +signum-max+) sig))))

(defun sig-to-str (sig)
  "Return the name of the signal SIG as timeout writes it: \"0\", a name,
RTMIN+N, RTMAX-N, or its digits."
  ;; Signal names come from a table and from formatted numbers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (zerop sig)
    (return-from sig-to-str "0"))
  (let ((entry (assoc sig *signal-table*)))
    (when entry
      (return-from sig-to-str (cdr entry))))
  (let ((rtmin (%sigrtmin))
        (rtmax (%sigrtmax)))
    (cond
      ((and (<= rtmin sig) (<= sig rtmax))
       (let* ((mid (+ rtmin (truncate (- rtmax rtmin) 2)))
              (base (if (<= sig mid) rtmin rtmax))
              (prefix (if (<= sig mid) "RTMIN" "RTMAX"))
              (delta (- sig base)))
         (if (zerop delta)
             prefix
             (format nil "~a~@d" prefix delta))))
      (t (format nil "~d" sig)))))

;;; signals.cl ends here
