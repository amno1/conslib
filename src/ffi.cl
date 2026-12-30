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

;;; Shared POSIX and libc alien bindings lifted into conslib.common.

;;; Code:

(in-package #:conslib.common)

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
                 %stat %lstat %fstat %readlink %execvp %execv %execve %sysconf %uname
                 %geteuid %getgroups %getgrouplist %getenv %free
                 %dlopen %dlsym
                 %sigemptyset %sigfillset %sigaddset %sigdelset
                 %sigismember %sigprocmask %sigaction
                 %openat %fstatat %fdopendir %readdir %closedir
                 %clock-gettime %clock-getres %clock-settime %gmtime-r %mktime
                 %timegm %nl-langinfo %pread %copy-file-range %posix-fadvise
                 %setgroups %canonicalize-file-name %setlocale %localeconv
                 %newlocale %freelocale %strtod-l %nl-langinfo-l
                 %tzset %fnmatch %localtime-r %strftime
                 %strtod
                 %tee %poll %errno-location %aligned-alloc
                 %sigrtmin %sigrtmax %sigwaitinfo %signal %raise
                 %timer-create %timer-settime %timer-delete %prctl2
                 %setrlimit
                 %pipe2 %waitpid %getlogin-r %setpgid %nanosleep
                 %lseek %pause))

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

  (sb-alien:define-alien-routine ("openat" %openat) sb-alien:int
    (dirfd sb-alien:int)
    (path sb-alien:c-string)
    (flags sb-alien:int))

  (sb-alien:define-alien-routine ("lseek" %lseek) sb-alien:long
    (fd sb-alien:int)
    (offset sb-alien:long)
    (whence sb-alien:int))

  (sb-alien:define-alien-routine ("fstatat" %fstatat) sb-alien:int
    (dirfd sb-alien:int)
    (path sb-alien:c-string)
    (status sb-sys:system-area-pointer)
    (flags sb-alien:int))

  (sb-alien:define-alien-routine ("fdopendir" %fdopendir)
      sb-sys:system-area-pointer
    (fd sb-alien:int))

  (sb-alien:define-alien-routine ("readdir" %readdir)
      sb-sys:system-area-pointer
    (dir sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("closedir" %closedir) sb-alien:int
    (dir sb-sys:system-area-pointer))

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

  (sb-alien:define-alien-routine ("fstat" %fstat) sb-alien:int
    (fd sb-alien:int)
    (buf sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("readlink" %readlink) sb-alien:long
    (path sb-alien:c-string)
    (buf sb-sys:system-area-pointer)
    (bufsiz sb-alien:unsigned-long))

  ;; Process, execution, system, and dynamic-loading bindings
  (sb-alien:define-alien-routine ("execvp" %execvp) sb-alien:int
    (file sb-alien:c-string)
    (argv sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("execv" %execv) sb-alien:int
    (path sb-alien:c-string)
    (argv sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("execve" %execve) sb-alien:int
    (path sb-sys:system-area-pointer)
    (argv sb-sys:system-area-pointer)
    (envp sb-sys:system-area-pointer))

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

  (sb-alien:define-alien-routine ("pread" %pread) sb-alien:long
    (fd sb-alien:int)
    (buf sb-sys:system-area-pointer)
    (count sb-alien:unsigned-long)
    (offset sb-alien:long))

  (sb-alien:define-alien-routine ("copy_file_range" %copy-file-range)
      sb-alien:long
    (fd-in sb-alien:int)
    (off-in sb-sys:system-area-pointer)
    (fd-out sb-alien:int)
    (off-out sb-sys:system-area-pointer)
    (len sb-alien:unsigned-long)
    (flags sb-alien:unsigned-int))

  (sb-alien:define-alien-routine ("posix_fadvise" %posix-fadvise) sb-alien:int
    (fd sb-alien:int)
    (offset sb-alien:long)
    (len sb-alien:long)
    (advice sb-alien:int))

  (sb-alien:define-alien-routine ("setgroups" %setgroups) sb-alien:int
    (size sb-alien:unsigned-long)
    (list sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine
      ("canonicalize_file_name" %canonicalize-file-name)
      sb-sys:system-area-pointer
    (path sb-alien:c-string))

  (sb-alien:define-alien-routine ("clock_gettime" %clock-gettime) sb-alien:int
    (clk-id sb-alien:int)
    (tp sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("clock_getres" %clock-getres) sb-alien:int
    (clk-id sb-alien:int)
    (res sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("clock_settime" %clock-settime) sb-alien:int
    (clk-id sb-alien:int)
    (tp sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("gmtime_r" %gmtime-r) 
      sb-sys:system-area-pointer
    (timep sb-sys:system-area-pointer)
    (result sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("mktime" %mktime) sb-alien:long
    (tm sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("timegm" %timegm) sb-alien:long
    (tm sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("nl_langinfo" %nl-langinfo) sb-alien:c-string
    (item sb-alien:int))

  (sb-alien:define-alien-routine ("fnmatch" %fnmatch) sb-alien:int
    (pattern sb-sys:system-area-pointer)
    (string sb-sys:system-area-pointer)
    (flags sb-alien:int))

  (sb-alien:define-alien-routine ("localtime_r" %localtime-r)
      sb-sys:system-area-pointer
    (timep sb-sys:system-area-pointer)
    (result sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("strftime" %strftime) sb-alien:unsigned-long
    (s sb-sys:system-area-pointer)
    (max sb-alien:unsigned-long)
    (format sb-alien:c-string)
    (tm sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("gethostid" %gethostid) sb-alien:long)

  (sb-alien:define-alien-routine ("euidaccess" %euidaccess) sb-alien:int
    (pathname sb-alien:c-string)
    (mode sb-alien:int))

  (sb-alien:define-alien-routine ("strcoll" %strcoll) sb-alien:int
    (s1 sb-alien:c-string)
    (s2 sb-alien:c-string))

  (sb-alien:define-alien-routine ("getlogin" %getlogin) sb-alien:c-string)

  (sb-alien:define-alien-routine ("getlogin_r" %getlogin-r) sb-alien:int
    (name sb-sys:system-area-pointer)
    (bufsize sb-alien:unsigned-long))

  (sb-alien:define-alien-routine ("getpriority" %getpriority) sb-alien:int
    (which sb-alien:int)
    (who sb-alien:unsigned-int))

  (sb-alien:define-alien-routine ("setpriority" %setpriority) sb-alien:int
    (which sb-alien:int)
    (who sb-alien:unsigned-int)
    (prio sb-alien:int))

  (sb-alien:define-alien-routine ("sched_getaffinity" %sched-getaffinity)
      sb-alien:int
    (pid sb-alien:int)
    (size sb-alien:unsigned-long)
    (mask sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("sched_getscheduler" %sched-getscheduler)
      sb-alien:int
    (pid sb-alien:int))

  (sb-alien:define-alien-routine ("pathconf" %pathconf) sb-alien:long
    (path sb-alien:c-string)
    (name sb-alien:int))

  (sb-alien:define-alien-routine ("mbrlen" %mbrlen) sb-alien:unsigned-long
    (s sb-sys:system-area-pointer)
    (n sb-alien:unsigned-long)
    (ps sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("getaddrinfo" %getaddrinfo) sb-alien:int
    (node sb-alien:c-string)
    (service sb-sys:system-area-pointer)
    (hints sb-sys:system-area-pointer)
    (result sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("freeaddrinfo" %freeaddrinfo) sb-alien:void
    (list sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("strtod" %strtod) sb-alien:double-float
    (nptr sb-sys:system-area-pointer)
    (endptr (* sb-sys:system-area-pointer))))

;; Signals, timers and limits
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("__libc_current_sigrtmin" %sigrtmin)
      sb-alien:int)

  (sb-alien:define-alien-routine ("__libc_current_sigrtmax" %sigrtmax)
      sb-alien:int)

  (sb-alien:define-alien-routine ("sigwaitinfo" %sigwaitinfo) sb-alien:int
    (set sb-sys:system-area-pointer)
    (info sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("signal" %signal) sb-sys:system-area-pointer
      (signum sb-alien:int)
      (handler sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("raise" %raise) sb-alien:int
    (sig sb-alien:int))

  (sb-alien:define-alien-routine ("timer_create" %timer-create) sb-alien:int
    (clockid sb-alien:int)
    (sevp sb-sys:system-area-pointer)
    (timerid sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("timer_settime" %timer-settime) sb-alien:int
    (timerid sb-sys:system-area-pointer)
    (flags sb-alien:int)
    (new-value sb-sys:system-area-pointer)
    (old-value sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("timer_delete" %timer-delete) sb-alien:int
    (timerid sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("prctl" %prctl2) sb-alien:int
    (op sb-alien:int)
    (arg2 sb-alien:unsigned-long))

  (sb-alien:define-alien-routine ("setrlimit" %setrlimit) sb-alien:int
    (resource sb-alien:int)
    (rlim sb-sys:system-area-pointer)))

;; tee(2) and poll(2)
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("tee" %tee) sb-alien:long
      (fd-in sb-alien:int)
      (fd-out sb-alien:int)
      (len sb-alien:unsigned-long)
      (flags sb-alien:unsigned-int))

  (sb-alien:define-alien-routine ("poll" %poll) sb-alien:int
    (fds sb-sys:system-area-pointer)
    (nfds sb-alien:unsigned-long)
    (timeout sb-alien:int)))

;; User and group database
;; The out-of-line copies return the SAP boxed.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(declaim (inline %getpwnam %getgrgid %getgrnam))
(sb-alien:define-alien-routine ("getpwnam" %getpwnam)
    sb-sys:system-area-pointer
  (name sb-alien:c-string))

(sb-alien:define-alien-routine ("getgrgid" %getgrgid)
    sb-sys:system-area-pointer
  (gid sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("getgrnam" %getgrnam)
    sb-sys:system-area-pointer
  (name sb-alien:c-string))
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

;; Terminal attributes
(declaim (inline %tcgetattr %tcsetattr %cfgetispeed %cfgetospeed
                 %cfsetispeed %cfsetospeed))
(sb-alien:define-alien-routine ("tcgetattr" %tcgetattr) sb-alien:int
  (fd sb-alien:int)
  (termios sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("tcsetattr" %tcsetattr) sb-alien:int
  (fd sb-alien:int)
  (action sb-alien:int)
  (termios sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("cfgetispeed" %cfgetispeed)
    sb-alien:unsigned-int
  (termios sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("cfgetospeed" %cfgetospeed)
    sb-alien:unsigned-int
  (termios sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("cfsetispeed" %cfsetispeed) sb-alien:int
  (termios sb-sys:system-area-pointer)
  (speed sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("cfsetospeed" %cfsetospeed) sb-alien:int
  (termios sb-sys:system-area-pointer)
  (speed sb-alien:unsigned-int))

;; System state
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("getloadavg" %getloadavg) sb-alien:int
    (loadavg sb-sys:system-area-pointer)
    (nelem sb-alien:int))

  (sb-alien:define-alien-routine
      ("getpwuid" %getpwuid) sb-sys:system-area-pointer
    (uid sb-alien:unsigned-int))

  (sb-alien:define-alien-routine ("newlocale" %newlocale)
      sb-sys:system-area-pointer
    (category-mask sb-alien:int)
    (locale sb-alien:c-string)
    (base sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("freelocale" %freelocale) sb-alien:void
    (loc sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("strtod_l" %strtod-l) sb-alien:double
    (nptr sb-sys:system-area-pointer)
    (endptr (* sb-sys:system-area-pointer))
    (loc sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("nl_langinfo_l" %nl-langinfo-l)
      sb-alien:c-string
    (item sb-alien:int)
    (loc sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("__errno_location" %errno-location)
      (* sb-alien:int))

  (sb-alien:define-alien-routine ("aligned_alloc" %aligned-alloc)
      sb-sys:system-area-pointer
    (alignment sb-alien:unsigned-long)
    (size sb-alien:unsigned-long))

  (sb-alien:define-alien-routine ("pipe2" %pipe2) sb-alien:int
    (pipefd sb-sys:system-area-pointer)
    (flags sb-alien:int))

  (sb-alien:define-alien-routine ("waitpid" %waitpid) sb-alien:int
    (pid sb-alien:int)
    (status sb-sys:system-area-pointer)
    (options sb-alien:int))

  (sb-alien:define-alien-routine ("setpgid" %setpgid) sb-alien:int
    (pid sb-alien:int)
    (pgid sb-alien:int))

  (sb-alien:define-alien-routine ("nanosleep" %nanosleep) sb-alien:int
    (req sb-sys:system-area-pointer)
    (rem sb-sys:system-area-pointer))

  (sb-alien:define-alien-routine ("pause" %pause) sb-alien:int)

  (sb-alien:define-alien-variable ("environ" %c-environ)
      sb-sys:system-area-pointer))

(defun %pidfd-open (pid flags)
  "Open a pidfd for PID when glibc exposes pidfd_open(2), else return -1."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((addr (sb-sys:find-foreign-symbol-address "pidfd_open")))
    (if addr
        (sb-alien:alien-funcall
         (sb-alien:sap-alien
          (sb-sys:int-sap addr)
          (function sb-alien:int sb-alien:int sb-alien:unsigned-int))
         pid flags)
        -1)))

(defun %pidfd-send-signal (pidfd sig info flags)
  "Send SIG to PIDFD when glibc exposes pidfd_send_signal(2), else return -1."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((addr (sb-sys:find-foreign-symbol-address "pidfd_send_signal")))
    (if addr
        (sb-alien:alien-funcall
         (sb-alien:sap-alien
          (sb-sys:int-sap addr)
          (function sb-alien:int sb-alien:int sb-alien:int
                    sb-sys:system-area-pointer sb-alien:unsigned-int))
         pidfd sig info flags)
        -1)))

;;; ffi.cl ends here
