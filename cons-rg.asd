;;;; cons-rg.asd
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
  (require :sb-simd)
  (unless (find-package :cons-rg.system)
    (defpackage :cons-rg.system
      (:use :common-lisp :asdf))))

(in-package :cons-rg.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem :cons-rg
  :description "BRE and ERE regexp engine over octets, for sed and grep"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "sb-simd" "character-classes"
               "consutils-common" "consutils-io")
  :components ((:module "src/regex"
                :serial t
                :components ((src "packages")
                             (src "base")
                             (src "regex-tables")
                             (src "regex")
                             (src "regex-parse")
                             (src "regex-compile")
                             (src "regex-prefilter")
                             (src "regex-disasm")
                             (src "regex-simd")
                             (src "regex-jit")
                             (src "regex-vm")
                             (src "regex-nfa")
                             (src "regex-dfa")
                             (src "regex-teddy")
                             (src "regex-set")
                             (src "regex-suffix")))))
