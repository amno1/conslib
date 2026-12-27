;;; lastn.cl -- tell the last N lines or bytes of an input from the rest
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

;;; head -n -N prints what comes before the last N lines and tail -n N prints
;;; the lines themselves.  Both need to know where those lines begin.
;;; LAST-LINES-OFFSET finds that in a file by reading it backwards from the
;;; end.  An input that cannot be read backwards is read forwards instead, and
;;; a HOLDBACK keeps its newest lines or bytes in memory until it is known
;;; whether they are among the last N.

;;; Code:

;; The package is defined here and not in packages.cl, which is loaded without
;; cons-re.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :conslib.lastn)
    (defpackage #:conslib.lastn
      (:use #:cl)
      (:import-from #:cons-re
       #:simd-count-u8-sap
       #:simd-find-nth-u8-sap-forward)
      (:import-from #:conslib.common
       #:%read
       #:%free)
      (:import-from #:conslib.io
       #:alloc-pages
       #:full-pread)
      (:export
       #:last-lines-offset
       #:make-holdback
       #:holdback-read
       #:holdback-release
       #:holdback-finish
       #:holdback-free))))

(in-package #:conslib.lastn)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +chunk-size+ (* 64 1024))

(deftype index ()
  "A count or a place in a file."
  '(and fixnum unsigned-byte))

(deftype block-index ()
  "A count or a place in a block."
  `(integer 0 ,+chunk-size+))

;;; lastn.cl ends here
