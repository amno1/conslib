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
(sb-ext:defglobal *library-lock*
    (sb-thread:make-mutex :name "consutils-selinux-lock"))

(sb-ext:defglobal *functions*
    (make-hash-table :test #'equal :synchronized t))

(defun %forget-addresses ()
  "Drop what was found, which a saved core must not keep."
  (sb-thread:with-mutex (*library-lock*)
    (setf *library* nil))
  (clrhash *functions*))

(pushnew '%forget-addresses sb-ext:*save-hooks*)

(defun %library ()
  "Return the handle of libselinux, or NIL if there is none."
  ;; Handles are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (let ((lib *library*))
        (and lib (if (eq lib :none) nil lib)))
      (sb-thread:with-mutex (*library-lock*)
        (unless *library*
          (let ((handle (%dlopen "libselinux.so.1" +rtld-lazy+)))
            (setf *library*
                  (if (sb-sys:sap= handle (null-sap)) :none handle))))
        (if (eq *library* :none) nil *library*))))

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

(defmacro %with-selinux-context ((fn-name c-arg-type arg))
  (let ((fn (gensym "FN"))
        (ctx (gensym "CONTEXT"))
        (res (gensym "RESULT"))
        (err (gensym "ERR")))
    `(let ((,fn (selinux-function ,fn-name)))
       (if (null ,fn)
           (values nil +enotsup+)
           (sb-alien:with-alien ((,ctx sb-sys:system-area-pointer (null-sap)))
             (clear-errno)
             (let ((,res (sb-alien:alien-funcall
                          (sb-alien:sap-alien
                           ,fn (function sb-alien:int ,c-arg-type
                                         (* sb-sys:system-area-pointer)))
                          ,arg (sb-alien:addr ,ctx)))
                   (,err (errno)))
               (if (< ,res 0)
                   (values nil (if (zerop ,err) +enotsup+ ,err))
                   (unwind-protect (values (sap-byte-string ,ctx) 0)
                     (free-context ,ctx)))))))))

(defun file-context (filename follow-links-p)
  "Return the security context of FILENAME and 0, or NIL and the errno.

FOLLOW-LINKS-P asks about what a symbolic link points to."
  ;; Raw C pointers and C buffers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%with-selinux-context ((if follow-links-p "getfilecon" "lgetfilecon")
                          sb-alien:c-string filename)))

(defun fd-context (fd)
  "Return the security context of open descriptor FD and 0, or NIL and errno."
  ;; Raw C pointers and C buffers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%with-selinux-context ("fgetfilecon" sb-alien:int fd)))

;;; selinux.cl ends here
