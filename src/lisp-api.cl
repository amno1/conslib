;;; lisp-api.cl -- what the Lisp functions of the programs share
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

;;; The magic numbers that statfs gives, with the names coreutils has for them,
;;; and which of them coreutils takes to be remote.

;;; Code:
;;; A program's Lisp function takes Lisp objects and writes to a Lisp stream,
;;; while its subsystem works with bytes and descriptors.  These move between
;;; the two.

;;; Code:

(in-package #:conslib.lisp)

(declaim (optimize (speed 3) (safety 1)))


;;; Arguments

(defun ensure-list (x)
  "Return X if it is a list, and otherwise a list of it."
  (cond ((null x) nil)
        ((listp x) x)
        (t (list x))))

(defun operands (args)
  "Return ARGS, or the list that is all of them."
  (declare (type list args))
  (if (and (= (length args) 1) (listp (first args)))
      (first args)
      args))

(defun quoting-style (program style matcher)
  "Return the quoting style STYLE asks for, NIL for none.

MATCHER looks up the name of a style for PROGRAM."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((found
          (cond
            ((null style) nil)
            ((keywordp style) style)
            (t (multiple-value-bind (found problem)
                   (funcall matcher (string style))
                 (when problem
                   (error "~a: ~a" program problem))
                 found)))))
    (if (eq found :literal) nil found)))


;;; Text and bytes

(defun emit-text (text stream &optional newline)
  "Write TEXT to STREAM, if there is one, and return TEXT.

A true NEWLINE ends the line, and :ZERO ends it with NUL."
  (when stream
    (write-string text stream)
    (when newline
      (write-char (if (eq newline :zero) #\Nul #\Newline) stream)))
  text)

(defun text-format (&rest strings)
  "Return the external format that can hold every one of STRINGS."
  ;; Public Lisp API: the strings are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (every (lambda (s) (every (lambda (c) (< (char-code c) 256)) s))
             strings)
      (conslib.common:name-external-format)
      :utf-8))

(defun encode (string format)
  "Return the bytes of STRING in the external format FORMAT."
  ;; Public Lisp API: the string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:string-to-octets string :external-format format))

(defun decode (octets format)
  "Return OCTETS as a string in FORMAT, or in Latin-1 if they are not valid."
  ;; Public Lisp API: the vector is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case (sb-ext:octets-to-string octets :external-format format)
    (sb-int:character-decoding-error ()
      (sb-ext:octets-to-string octets :external-format :latin-1))))

(defun quoted-text (string formatter)
  "Return STRING as quoted by FORMATTER, a function of its bytes which gives
back a string of bytes."
  ;; Public Lisp API: the string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((format (text-format string)))
    (decode (conslib.common:string-bytes
             (funcall formatter (encode string format)))
            format)))


;;; Files in memory, for programs that only read files

(sb-alien:define-alien-routine ("memfd_create" %memfd-create) sb-alien:int
  (name sb-alien:c-string)
  (flags sb-alien:unsigned-int))

(defun %memory-file (octets)
  "Return a descriptor of a file in memory that holds OCTETS, or none."
  (declare (type (or null (simple-array (unsigned-byte 8) (*))) octets))
  (let ((fd (%memfd-create "consutils" 0)))
    (when (minusp fd)
      (error "consutils: cannot make a file in memory"))
    (when (and octets
               (conslib.common:write-all fd octets 0 (length octets)))
      (sb-posix:close fd)
      (error "consutils: cannot write to a file in memory"))
    fd))

(defun %file-octets (fd)
  "Return everything the file open on FD holds."
  (declare (type (unsigned-byte 31) fd))
  ;; Sizes and positions are returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((size (sb-posix:lseek fd 0 sb-posix:seek-end))
         (octets (make-array size :element-type '(unsigned-byte 8))))
    (sb-posix:lseek fd 0 sb-posix:seek-set)
    (read-sequence octets
                   (sb-sys:make-fd-stream fd :element-type '(unsigned-byte 8)))
    octets))

(defun call-with-memory-file (input function)
  "Call FUNCTION with the name of a file that holds INPUT, and return its values.

INPUT is a string, which is taken as its UTF-8 octets, or a vector of octets."
  (declare (type vector input)
           (type function function))
  ;; INPUT is whatever the caller passed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fd (%memory-file
             (if (stringp input)
                 (encode input :utf-8)
                 (coerce input '(simple-array (unsigned-byte 8) (*)))))))
    (unwind-protect
         (funcall function (format nil "/proc/self/fd/~d" fd))
      (sb-posix:close fd))))

(defun run-filter (input function)
  "Return what FUNCTION writes about INPUT, a string or a vector of octets.

FUNCTION is called with the name of a file that holds INPUT and with a stream
to write to.  A string is taken as its UTF-8 octets and gives a string, where
what is not UTF-8 becomes a question mark."
  (declare (type vector input)
           (type function function))
  ;; INPUT is whatever the caller passed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((out (%memory-file nil)))
    (unwind-protect
         (let ((stream (sb-sys:make-fd-stream
                        out :output t :element-type '(unsigned-byte 8))))
           (call-with-memory-file
            input (lambda (path) (funcall function path stream)))
           (finish-output stream)
           (let ((octets (%file-octets out)))
             (if (stringp input)
                 (sb-ext:octets-to-string
                  octets :external-format '(:utf-8 :replacement #\?))
                 octets)))
      (sb-posix:close out))))

;;; lisp-api.cl ends here
