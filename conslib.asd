;;;; conslib.asd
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
  (let ((this-file (or *load-truename* *compile-file-truename*)))
    (when this-file
      (let ((dir (make-pathname :name nil :type nil :defaults this-file)))
        (dolist (name '("character-classes" "cons-re"))
          (when (probe-file
                 (merge-pathnames
                  (make-pathname :directory (list :relative :up name)
                                 :name name :type "asd")
                  dir))
            (pushnew (merge-pathnames
                      (make-pathname :directory (list :relative :up name))
                      dir)
                     asdf:*central-registry* :test #'equal))))))
  (unless (find-package :conslib.system)
    (defpackage :conslib.system
      (:use :common-lisp :asdf))))

(in-package :conslib.system)

(defclass src (cl-source-file)
  ((type :initform "cl")))

(defsystem "conslib"
  :description "Shared libraries for consutils, cons-grep, and cons-sed"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common"
               "conslib/cli"
               "conslib/duration"
               "conslib/io"
               "conslib/pool"
               "conslib/selinux"
               "conslib/spawn"
               "conslib/terminal"
               "conslib/time"
               "conslib/util"
               "conslib/utmp"))

(defsystem "conslib/common"
  :description "The core of the shared libraries: system calls, status, quoting, locales"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "character-classes")
  :components ((:module "src"
                :serial t
                :components ((src "packages")
                             (src "ffi")
                             (src "common")
                             (src "signals")
                             (src "popcount")))))

(defsystem "conslib/cli"
  :description "Option scanning, usage, help and DEFINE-MAIN for command line programs"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "cli")))))

(defsystem "conslib/duration"
  :description "Shared NUMBER[smhd] duration parsing for sleep and timeout"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "duration")))))

(defsystem "conslib/lisp"
  :description "What the Lisp functions of the programs share"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "lisp-api")))))

(defsystem "conslib/filesystems"
  :description "The names of the Linux file system types, and which are local"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "filesystems")))))

(defsystem "conslib/io"
  :description "Shared low-level fd I/O, splice, pipe, and aligned buffer primitives"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "io")
                             (src "copy")
                             (src "outbuf")))))

(defsystem "conslib/pool"
  :description "Shared persistent SBCL worker thread and scratch-buffer pool"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common" "conslib/io")
  :components ((:module "src"
                :serial t
                :components ((src "pool")))))

(defsystem "conslib/selinux"
  :description "libselinux, loaded on demand, for stat and runcon"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common" "conslib/io")
  :components ((:module "src"
                :serial t
                :components ((src "selinux")))))

(defsystem "conslib/spawn"
  :description "Spawning processes from a multithreaded image"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "spawn")))))

(defsystem "conslib/terminal"
  :description "Portable TTY/window-size helpers for command line programs"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common" "conslib/util")
  :components ((:module "src"
                :serial t
                :components ((src "terminal")))))

(defsystem "conslib/time"
  :description "Time formatting as GNU date does it"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "time-format")))))

(defsystem "conslib/util"
  :description "Shared diagnostics, buffered output, quoting, and integer parsing utilities"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common" "conslib/io")
  :components ((:module "src"
                :serial t
                :components ((src "util")
                             (src "size")))))

(defsystem "conslib/utmp"
  :description "Shared Linux utmp(5) database reader"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("sb-posix" "conslib/common")
  :components ((:module "src"
                :serial t
                :components ((src "utmp")))))

(defsystem "conslib/lastn"
  :description "Finding and holding back the last lines or bytes of an input"
  :author "Arthur Miller <arthur.miller@live.com>"
  :licence "GPLv3.0"
  :version "0.1.0"
  :depends-on ("conslib/common" "conslib/io" "cons-re")
  :components ((:module "src"
                :serial t
                :components ((src "lastn")))))
