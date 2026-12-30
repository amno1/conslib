;;; gnu-run.cl -- run a program and GNU's, and compare all they did.
;;;
;;; A test loads this file, sets *GNU*, *OURS* and *PROGRAM*, and binds *DIR*
;;; to a directory of its own around the cases.

(load (merge-pathnames "gnu-test.cl" *load-truename*))

(defpackage #:conslib.gnu-run
  (:use #:cl #:conslib.gnu-test)
  (:export
   #:*gnu* #:*ours* #:*program* #:*dir* #:*environment*
   #:path #:put #:random-bytes #:slurp #:run #:check #:label
   #:differences
   #:check-args #:check-file #:check-output #:check-piped #:check-slow))

(in-package #:conslib.gnu-run)

(defvar *gnu*)          ; the program to compare with
(defvar *ours*)         ; the program under test
(defvar *program*)      ; its name in diagnostics
(defvar *dir*)          ; the directory the test files are in

(defparameter *environment* (build-env))

;;; Input files

(defun path (name)
  "Return the full name of the file NAME in the test directory."
  (path-join *dir* name))

(defun random-bytes (n)
  "Return N bytes read from /dev/urandom."
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
    (let ((buffer (make-array n :element-type '(unsigned-byte 8))))
      (read-sequence buffer in)
      buffer)))

(defun put (name data)
  "Write DATA, a string or a byte vector, into the test file NAME."
  (write-bytes-file (path name) data))

