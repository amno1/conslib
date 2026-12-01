;;;; consutils-duration.asd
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

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (unless (find-package :consutils-duration.system)
    (defpackage :consutils-duration.system
      (:use :common-lisp :asdf))))

(in-package :consutils-duration.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :consutils-duration
  :description "Shared NUMBER[smhd] duration parsing for sleep and timeout"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "consutils-common")
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "duration")))))
