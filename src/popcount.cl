;;; popcount.cl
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

;;; LOGCOUNT of a 64-bit word is a full call into a generic assembly routine
;;; in SBCL, so FPOPCOUNT is given VOPs that are just the instruction.  POPCNT
;;; is on every x86-64 CPU since 2008.  Elsewhere FPOPCOUNT is LOGCOUNT.

;;; Code:

(in-package :consutils.common)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-c:defknown fpopcount ((unsigned-byte 64)) (integer 0 64)
      (sb-c:flushable sb-c:movable)
    :overwrite-fndb-silently t)
  (sb-c:defknown ftzcnt ((unsigned-byte 64)) (integer 0 64)
      (sb-c:flushable sb-c:movable)
    :overwrite-fndb-silently t))

#+x86-64 (in-package "SB-VM")

#+x86-64
(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-vop (consutils.common::fpopcount-unboxed)
    (:policy :fast-safe)
    (:translate consutils.common:fpopcount)
    (:args (x :scs (unsigned-reg)))
    (:arg-types unsigned-num)
    (:results (r :scs (unsigned-reg)))
    (:result-types unsigned-num)
    (:generator 2
      (inst popcnt r x)))

  (define-vop (consutils.common::fpopcount-boxed)
    (:policy :fast-safe)
    (:translate consutils.common:fpopcount)
    (:args (x :scs (unsigned-reg)))
    (:arg-types unsigned-num)
    (:results (r :scs (any-reg)))
    (:result-types fixnum)
    (:generator 2
      (inst popcnt r x)
      (inst shl r 1)))

  (define-vop (consutils.common::ftzcnt-unboxed)
    (:policy :fast-safe)
    (:translate consutils.common:ftzcnt)
    (:args (x :scs (unsigned-reg)))
    (:arg-types unsigned-num)
    (:temporary (:sc unsigned-reg) tmp)
    (:results (r :scs (unsigned-reg)))
    (:result-types unsigned-num)
    (:generator 4
      (inst mov tmp 64)
      (inst bsf r x)
      (inst cmov :z r tmp)))

  (define-vop (consutils.common::ftzcnt-boxed)
    (:policy :fast-safe)
    (:translate consutils.common:ftzcnt)
    (:args (x :scs (unsigned-reg)))
    (:arg-types unsigned-num)
    (:temporary (:sc unsigned-reg) tmp)
    (:results (r :scs (any-reg)))
    (:result-types fixnum)
    (:generator 5
      (inst mov tmp 64)
      (inst bsf r x)
      (inst cmov :z r tmp)
      (inst shl r 1))))

(in-package :consutils.common)

(declaim (optimize (speed 3) (safety 1)))

;; The out-of-line copy, for calls the compiler does not open-code.
(defun fpopcount (x)
  "Return the number of one bits in X."
  (declare (type (unsigned-byte 64) x))
  (logcount x))

(defun ftzcnt (x)
  "Return the trailing zero bit count of 64-bit unsigned X (64 when X is 0)."
  (declare (type (unsigned-byte 64) x))
  (if (zerop x)
      64
      (fpopcount (logand (lognot x) (1- x)))))

;;; popcount.cl ends here
