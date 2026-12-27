;;; size.cl -- parse sizes with suffixes, such as 5K or 2MB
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

(in-package #:conslib.util)

(declaim (optimize (speed 3) (safety 1)))

;; These are the rules of gnulib's xstrtoumax when "0" is among the suffixes,
;; so that a suffix may be followed by "B", "D" or "iB".
(defparameter *size-suffix-powers*
  '((#\k . 1) (#\K . 1) (#\m . 2) (#\M . 2) (#\G . 3) (#\T . 4)
    (#\P . 5) (#\E . 6) (#\Z . 7) (#\Y . 8) (#\R . 9) (#\Q . 10))
  "Each size suffix letter and the power of its base that it stands for.")

;;; size.cl ends here
