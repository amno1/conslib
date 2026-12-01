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

(declaim (ftype (function ((signed-byte 32)) (values boolean &optional))
                isatty-p)
         (ftype (function ((signed-byte 32))
                         (values (or null (unsigned-byte 16))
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
  ;; struct winsize is four unsigned shorts.
  (sb-alien:with-alien ((size (array sb-alien:unsigned-short 4)))
    (clear-errno)
    (if (= (%ioctl-ptr fd +tiocgwinsz+ (sb-alien:alien-sap size)) 0)
        (values (sb-alien:deref size 0) (sb-alien:deref size 1) nil)
        (values nil nil (errno)))))

(defun change-window-size (fd rows cols)
  "Tell the kernel that the terminal on FD has ROWS and COLS, leaving alone
whichever is NIL.  Returns NIL, or the errno."
  (declare (type (signed-byte 32) fd)
           (type (or null (unsigned-byte 32)) rows cols))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((size (array sb-alien:unsigned-short 4)))
    (let ((sap (sb-alien:alien-sap size)))
      (clear-errno)
      (unless (zerop (%ioctl-ptr fd +tiocgwinsz+ sap))
        ;; As GNU: a terminal that cannot say is taken to have no size.
        (let ((err (errno)))
          (unless (= err sb-posix:einval)
            (return-from change-window-size err))
          (dotimes (i 4)
            (setf (sb-alien:deref size i) 0))))
      (when rows
        (setf (sb-alien:deref size 0) (ldb (byte 16 0) rows)))
      (when cols
        (setf (sb-alien:deref size 1) (ldb (byte 16 0) cols)))
      (clear-errno)
      (unless (zerop (%ioctl-ptr fd +tiocswinsz+ sap))
        (errno)))))

(defun %xstrtol-columns (s)
  "Parse positive integer column count <= +INT-MAX+ from S, or NIL."
  (with-cstrings (s)
    ;; The parser skips blanks and refuses a minus sign by itself.
    (multiple-value-bind (val err) (%parse-xstrtoul-base0 s "")
      (when (and (null err) (plusp val) (<= val +int-max+))
        (the (unsigned-byte 32) val)))))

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
