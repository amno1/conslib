;;; ffi.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Shared POSIX and libc alien bindings lifted into consutils.common.

;;; Code:

(in-package #:consutils.common)

(declaim (optimize (speed 3) (safety 1)))

;; Linux's struct utsname.
(sb-alien:define-alien-type nil
    (sb-alien:struct utsname
      (sysname (array sb-alien:char 65))
      (nodename (array sb-alien:char 65))
      (release (array sb-alien:char 65))
      (version (array sb-alien:char 65))
      (machine (array sb-alien:char 65))
      (domainname (array sb-alien:char 65))))

(declaim (inline %read %write %open %close %dup2 %isatty %ttyname
                 %stat %lstat %readlink %execvp %sysconf %uname
                 %geteuid %getgroups %getgrouplist %getenv %free
                 %dlopen %dlsym
                 %sigemptyset %sigfillset %sigaddset %sigdelset
                 %sigismember %sigprocmask %sigaction
                 %setlocale %localeconv %tzset %localtime-r %strftime %strtod))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; FD, I/O, and filesystem bindings
  (sb-alien:define-alien-routine ("read" %read) sb-alien:long
    (fd sb-alien:int)
    (buf sb-sys:system-area-pointer)
    (count sb-alien:unsigned-long))

  (sb-alien:define-alien-routine ("write" %write) sb-alien:long
    (fd sb-alien:int)
    (buf sb-sys:system-area-pointer)
    (count sb-alien:unsigned-long))

  (sb-alien:define-alien-routine ("open" %open) sb-alien:int
    (path sb-alien:c-string)
    (flags sb-alien:int)
    (mode sb-alien:unsigned-int))

  (sb-alien:define-alien-routine ("close" %close) sb-alien:int
    (fd sb-alien:int))

  (sb-alien:define-alien-routine ("dup2" %dup2) sb-alien:int
    (oldfd sb-alien:int)
    (newfd sb-alien:int))

  (sb-alien:define-alien-routine ("isatty" %isatty) sb-alien:int
    (fd sb-alien:int))

  (sb-alien:define-alien-routine ("ttyname" %ttyname) sb-alien:c-string
    (fd sb-alien:int))

  (sb-alien:define-alien-routine ("stat" %stat) sb-alien:int
    (path sb-alien:c-string)
    (buf sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("lstat" %lstat) sb-alien:int
    (path sb-alien:c-string)
    (buf sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("readlink" %readlink) sb-alien:long
    (path sb-alien:c-string)
    (buf sb-sys:system-area-pointer)
    (bufsiz sb-alien:unsigned-long))

  ;; Process, execution, system, and dynamic-loading bindings
  (sb-alien:define-alien-routine ("execvp" %execvp) sb-alien:int
    (file sb-alien:c-string)
    (argv sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("sysconf" %sysconf) sb-alien:long
    (name sb-alien:int))

  (sb-alien:define-alien-routine ("uname" %uname) sb-alien:int
    (name (* (sb-alien:struct utsname))))

  (sb-alien:define-alien-routine ("geteuid" %geteuid) sb-alien:unsigned-int)

  (sb-alien:define-alien-routine ("getgroups" %getgroups) sb-alien:int
    (size sb-alien:int)
    (list sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("getgrouplist" %getgrouplist) sb-alien:int
    (user sb-alien:c-string)
    (group sb-alien:unsigned-int)
    (groups sb-sys:system-area-pointer)
    (ngroups (* sb-alien:int)))

  (sb-alien:define-alien-routine ("getenv" %getenv) sb-alien:c-string
    (name sb-alien:c-string))

  (sb-alien:define-alien-routine ("free" %free) sb-alien:void
    (ptr sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("dlopen" %dlopen) sb-sys:system-area-pointer
    (filename sb-alien:c-string)
    (flags sb-alien:int))

  (sb-alien:define-alien-routine ("dlsym" %dlsym) sb-sys:system-area-pointer
    (handle sb-sys:system-area-pointer)
    (symbol sb-alien:c-string))

  ;; Signal-set and signal-action bindings
  (sb-alien:define-alien-routine ("sigemptyset" %sigemptyset) sb-alien:int
    (set sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("sigfillset" %sigfillset) sb-alien:int
    (set sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("sigaddset" %sigaddset) sb-alien:int
    (set sb-sys:system-area-pointer)
    (signum sb-alien:int))

  (sb-alien:define-alien-routine ("sigdelset" %sigdelset) sb-alien:int
    (set sb-sys:system-area-pointer)
    (signum sb-alien:int))

  (sb-alien:define-alien-routine ("sigismember" %sigismember) sb-alien:int
    (set sb-sys:system-area-pointer)
    (signum sb-alien:int))

  (sb-alien:define-alien-routine ("sigprocmask" %sigprocmask) sb-alien:int
    (how sb-alien:int)
    (set sb-sys:system-area-pointer)
    (oldset sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("sigaction" %sigaction) sb-alien:int
    (signum sb-alien:int)
    (act sb-sys:system-area-pointer)
    (oldact sb-sys:system-area-pointer))

  ;; Locale, time, and numeric conversion bindings
  (sb-alien:define-alien-routine ("setlocale" %setlocale) sb-alien:c-string
    (category sb-alien:int)
    (locale sb-alien:c-string))

  (sb-alien:define-alien-routine ("localeconv" %localeconv)
      sb-sys:system-area-pointer)

  (sb-alien:define-alien-routine ("tzset" %tzset) sb-alien:void)

  (sb-alien:define-alien-routine ("localtime_r" %localtime-r)
      sb-sys:system-area-pointer
    (timep sb-sys:system-area-pointer)
    (result sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("strftime" %strftime) sb-alien:unsigned-long
    (s sb-sys:system-area-pointer)
    (max sb-alien:unsigned-long)
    (format sb-alien:c-string)
    (tm sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("strtod" %strtod) sb-alien:double-float
    (nptr sb-sys:system-area-pointer)
    (endptr (* sb-sys:system-area-pointer))))

;;; ffi.cl ends here
