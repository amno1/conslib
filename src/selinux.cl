;;; selinux.cl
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

;;; libselinux, opened when first asked for, so that nothing links to it.

;;; Code:

(in-package :consutils.selinux)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +rtld-lazy+ 1)
(defconstant +enotsup+ 95)

(sb-ext:defglobal *library* nil)        ; NIL before the first attempt

(sb-ext:defglobal *functions*
    (make-hash-table :test #'equal :synchronized t))

(defun %forget-addresses ()
  "Drop what was found, which a saved core must not keep."
  (setf *library* nil)
  (clrhash *functions*))

(pushnew '%forget-addresses sb-ext:*save-hooks*)

(defun %library ()
  "Return the handle of libselinux, or NIL if there is none."
  ;; Handles are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless *library*
    (let ((handle (%dlopen "libselinux.so.1" +rtld-lazy+)))
      (setf *library*
            (if (sb-sys:sap= handle (null-sap)) :none handle))))
  (if (eq *library* :none) nil *library*))

(defun selinux-function (name)
  "Return the address of the libselinux function NAME, or NIL."
  ;; Addresses are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (address found) (gethash name *functions*)
    (if found
        address
        (setf (gethash name *functions*)
              (let ((library (%library)))
                (when library
                  (let ((symbol (%dlsym library name)))
                    (unless (sb-sys:sap= symbol (null-sap))
                      symbol))))))))

(defun selinux-enabled-p ()
  "Return T iff libselinux is available and is_selinux_enabled() == 1."
  (let ((fn (selinux-function "is_selinux_enabled")))
    (and fn
         (= 1 (sb-alien:alien-funcall
               (sb-alien:sap-alien fn (function sb-alien:int)))))))

(defun free-context (context)
  "Release the security context at CONTEXT, unless it is null."
  (declare (type sb-sys:system-area-pointer context))
  ;; The pointer is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (selinux-function "freecon")))
    (when (and fn (not (sb-sys:sap= context (null-sap))))
      (sb-alien:alien-funcall
       (sb-alien:sap-alien
        fn (function sb-alien:void sb-sys:system-area-pointer))
       context))))

(defun file-context (filename follow-links-p)
  "Return the security context of FILENAME and 0, or NIL and the errno.

FOLLOW-LINKS-P asks about what a symbolic link points to."
  ;; Raw C pointers and C buffers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (selinux-function
             (if follow-links-p "getfilecon" "lgetfilecon"))))
    (if (null fn)
        (values nil +enotsup+)
        (sb-alien:with-alien ((context sb-sys:system-area-pointer
                                       (null-sap)))
          (clear-errno)
          (let ((result (sb-alien:alien-funcall
                         (sb-alien:sap-alien
                          fn (function sb-alien:int sb-alien:c-string
                                       (* sb-sys:system-area-pointer)))
                         filename (sb-alien:addr context)))
                (err (errno)))
            (if (< result 0)
                (values nil (if (zerop err) +enotsup+ err))
                (prog1 (values (sap-byte-string context) 0)
                  (free-context context))))))))

;;; selinux.cl ends here
