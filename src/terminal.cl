;;; terminal.cl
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

;;; Small portable terminal surface shared across consutils programs:
;;; isatty-p, TIOCGWINSZ/TIOCSWINSZ ioctl window queries, and screen-columns.

;;; Code:

(in-package #:consutils.terminal)

(declaim (optimize (speed 3) (safety 1)))

(defparameter *sizeof-winsize* 8
  "Size in bytes of C struct winsize (4 unsigned short fields).")

#+linux (defconstant +tiocgwinsz+ #x5413)
#+linux (defconstant +tiocswinsz+ #x5414)
#+(or darwin freebsd openbsd netbsd dragonfly) (defconstant +tiocgwinsz+
                                                 #x40087468)
#+(or darwin freebsd openbsd netbsd dragonfly) (defconstant +tiocswinsz+
                                                 #x80087467)

(declaim (inline %ioctl-ptr))
(sb-alien:define-alien-routine ("ioctl" %ioctl-ptr) sb-alien:int
  (fd sb-alien:int)
  (request sb-alien:unsigned-long)
  (argp sb-sys:system-area-pointer))

(declaim (ftype (function (t) (values boolean &optional)) isatty-p)
         (ftype (function (t) (values (or null (unsigned-byte 16))
                                      (or null (unsigned-byte 16))
                                      (or null errno)
                                      &optional))
                get-window-size)
         (ftype (function () (values (unsigned-byte 32) &optional))
                screen-columns))

(defun isatty-p (fd)
  "Return T if file descriptor FD refers to a terminal."
  (declare (type (signed-byte 32) fd))
  (= (%isatty fd) 1))

(defun get-window-size (fd)
  "Return (values rows cols nil) or (values nil nil errno)."
  (declare (type (signed-byte 32) fd))
  (let ((wbuf (make-array (the (integer 8 64) *sizeof-winsize*)
                          :element-type '(unsigned-byte 8)
                          :initial-element 0)))
    (sb-sys:with-pinned-objects (wbuf)
      (clear-errno)
      (if (= (%ioctl-ptr fd +tiocgwinsz+ (sb-sys:vector-sap wbuf)) 0)
          (values (logior (aref wbuf 0) (ash (aref wbuf 1) 8))
                  (logior (aref wbuf 2) (ash (aref wbuf 3) 8))
                  nil)
          (values nil nil (errno))))))

(defun %xstrtol-columns (s)
  "Parse positive integer column count <= +INT-MAX+ from S, or NIL."
  (with-cstrings (s)
    (let ((len (length s))
          (i 0))
      (loop while (and (< i len) (c-isspace-p (char s i)))
            do (incf i))
      (when (or (= i len) (char= (char s i) #\-))
        (return-from %xstrtol-columns nil))
      (multiple-value-bind (val err) (%parse-xstrtoul-base0 s "")
        (when (and (null err) (plusp val) (<= val +int-max+))
          (the (unsigned-byte 32) val))))))

(defun screen-columns ()
  "Return current terminal width in columns from fd 1 winsize, COLUMNS, or 80."
  (multiple-value-bind (rows cols err) (get-window-size 1)
    (declare (ignore rows))
    (if (and (null err) cols (plusp cols))
        cols
        (let ((col-str (%getenv "COLUMNS")))
          (or (and col-str (%xstrtol-columns col-str))
              80)))))

;;; terminal.cl ends here
