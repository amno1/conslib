;;; packages.cl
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

(in-package #:cl-user)

(defpackage #:conslib.common
  (:use #:cl)
  (:import-from #:character-classes
   #:alphanumeric-char-p
   #:ascii-char-p
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:lowercase-char-p
   #:whitespace-char-p)
  (:export
   #:signal-number
   #:sig-to-str
   #:*signal-table*
   #:stop-finalizer-thread
   #:listing-quoting-style
   #:%gethostid
   #:group-name
   #:order-group-ids
   #:+s-ifmt+
   #:+s-ififo+
   #:+s-ifchr+
   #:+s-ifdir+
   #:+s-ifblk+
   #:+s-ifreg+
   #:+s-iflnk+
   #:+s-ifsock+
   #:with-file-status
   #:with-fd-status
   #:file-status-dev
   #:file-status-ino
   #:file-status-mode
   #:file-status-size
   #:file-status-blksize
   #:file-status-mtime-sec
   #:file-status-mtime-nsec
   #:file-status
   #:st-blksize
   #:fd-status
   #:path-status
   #:fd-mode
   #:mode-type-p
   #:file-type-p
   #:process-exists-p
   #:st-dev
   #:st-ino
   #:st-mode
   #:st-uid
   #:st-gid
   #:st-size
   #:st-atime-sec
   #:st-atime-nsec
   #:st-mtime-sec
   #:st-mtime-nsec
   #:%euidaccess
   #:%strcoll
   #:close-substitute-descriptor
   #:%getlogin
   #:%getlogin-r
   #:+erange+
   #:%getpriority
   #:%setpriority
   #:%sched-getaffinity
   #:%sched-getscheduler
   #:online-processors
   #:unescape-mount
   #:parse-mount-line
   #:fork-single-threaded
   #:%pathconf
   #:%mbrlen
   #:use-byte-output
   #:hard-locale-time-p
   #:format-local-time
   #:%getaddrinfo
   #:%freeaddrinfo
   #:default-quoting-style
   #:write-time-format
   #:write-name-lines
   #:out-name
   #:out-quoted
   #:integer-octets
   #:+sizeof-timespec+
   #:+clock-realtime+
   #:%clock-gettime
   #:%clock-getres
   #:%clock-settime
   #:%gmtime-r
   #:%mktime
   #:%timegm
   #:%nl-langinfo
   #:fpopcount
   #:ftzcnt
   #:split-string
   #:%pread
   #:%copy-file-range
   #:%posix-fadvise
   #:%setgroups
   #:%canonicalize-file-name
   #:read-all-fd
   #:+sizeof-stat+
   #:+at-fdcwd+
   #:+at-symlink-nofollow+
   #:+sizeof-tm+
   #:*help-header*
   #:*package-help-header*
   #:*copyright-header*
   #:print-version-info
   #:define-main
   #:with-help-and-version
   #:restore-sigpipe
   #:ignored-at-start-p
   #:restore-ignored-signals
   #:error-text
   #:read-names-as-bytes
   #:initialize-program-name
   #:cstring
   #:errno
   #:u32
   #:u64
   #:s64
   #:octets
   #:index
   #:+lc-ctype+
   #:+codeset+
   #:+lc-numeric+
   #:+lc-time+
   #:+lc-all+
   #:+exit-success+
   #:+exit-failure+
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:+ulong-max+
   #:+uint32-max+
   #:+int-max+
   #:+long-max+
   #:cstr
   #:with-boxing
   #:with-cstrings
   #:utsname-strings
   #:strerror
   #:clear-errno
   #:+unix-to-universal+
   #:path-separator-p
   #:utf8-locale-p
   #:to-octets
   #:needs-shell-quote-p
   #:quote-auto
   #:quote-arg
   #:quoteaf-arg
   #:quotef-arg
   #:quote-name
   #:shell-quote
   #:byte-string
   #:sap-byte-string
   #:*quoting-styles*
   #:match-quoting-style
   #:argmatch-message
   #:format-entry
   #:argmatch
   #:prefix-matches
   #:quote-string
   #:strip-slashes-end
   #:base-name-range
   #:dir-name
   #:dir-len
   #:last-component-start
   #:readlink-string
   #:decimal-point
   #:cached-decimal-point
   #:program-basename
   #:*program-name*
   #:*invocation-name*
   #:*usage-exit-code*
   #:*usage-prefix*
   #:*usage-help-name*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:string-bytes
   #:system-octets
   #:system-length
   #:system-string
   #:name-external-format
   #:write-names
   #:locale-numeric
   #:group-digits
   #:use-byte-error-output
   #:write-string-fd
   #:seek
   #:diag
   #:diag-errno
   #:lookup-pwuid
   #:lookup-pwnam
   #:lookup-grgid
   #:lookup-grnam
   #:user-entry-name
   #:user-entry-uid
   #:user-entry-gid
   #:user-entry-gecos
   #:user-entry-dir
   #:user-entry-shell
   #:group-entry-name
   #:group-entry-gid
   #:user-groups
   #:process-groups
   #:match-long-option
   #:match-long-option-arg
   #:usage-fail
   #:usage-error
   #:usage-error-message
   #:*signal-usage-errors*
   #:write-try-help
   #:try-help-and-exit
   #:program-usage-failure
   #:usage-failure
   #:parse-gnu-args
   #:with-cli-args
   #:parse-standard-args
   #:*out-stream*
   #:out-buffer
   #:*out*
   #:out-byte
   #:out-octets
   #:out-repeat
   #:out-string
   #:out
   #:flush-output-buffer
   #:write-all
   #:write-octets
   #:c-escape-byte
   #:alloc-c-argv
   #:free-c-argv
   #:with-c-argv
   #:%read
   #:%write
   #:%open
   #:%close
   #:%dup2
   #:%relocate-fd-above-2
   #:%isatty
   #:%ttyname
   #:%stat
   #:%lstat
   #:%fstat
   #:%readlink
   #:%execvp
   #:%execv
   #:exec-command
   #:%sysconf
   #:%uname
   #:%geteuid
   #:%getgroups
   #:%getgrouplist
   #:%getenv
   #:%free
   #:%dlopen
   #:%dlsym
   #:%sigemptyset
   #:%sigfillset
   #:%sigaddset
   #:%sigdelset
   #:%sigismember
   #:%sigprocmask
   #:%sigaction
   #:%setlocale
   #:%localeconv
   #:%newlocale
   #:%freelocale
   #:%strtod-l
   #:%nl-langinfo-l
   #:%tzset
   #:%localtime-r
   #:%strftime
   #:%fnmatch
   #:%openat
   #:%fstatat
   #:%fdopendir
   #:%readdir
   #:%closedir
   #:%strtod
   #:%sigrtmin
   #:%sigrtmax
   #:%sigwaitinfo
   #:%signal
   #:%raise
   #:%timer-create
   #:%timer-settime
   #:%timer-delete
   #:%prctl2
   #:%setrlimit
   #:%tee
   #:%poll
   #:poll-two
   #:+pollin+
   #:+pollout+
   #:+pollerr+
   #:+pollhup+
   #:+pollnval+
   #:+pollrdband+
   #:%getloadavg
   #:%getpwuid
   #:%getpwnam
   #:%getgrgid
   #:%getgrnam
   #:%tcgetattr
   #:%tcsetattr
   #:%cfgetispeed
   #:%cfgetospeed
   #:%cfsetispeed
   #:%cfsetospeed
   #:%errno-location
   #:%aligned-alloc
   #:%pipe2
   #:%waitpid
   #:%setpgid
   #:%nanosleep
   #:%pause
   #:%pidfd-open
   #:%pidfd-send-signal
   #:%c-environ
   #:+spawn-ignore-sighup+
   #:+spawn-set-priority+
   #:+spawn-reset-signals+
   #:+spawn-clear-umask+
   #:+spawn-sh-fallback+
   #:+spawn-open-devnull+
   #:+spawn-open-nohup+
   #:+spawn-nohup-dup-stdout+
   #:+spawn-nohup-dup-stderr+
   #:+spawn-setpgid+
   #:+spawn-chdir+
   #:+spawn-selinux-exec+
   #:spawn-child-already-reaped
   #:spawn-child-already-reaped-pid
   #:resolve-command-candidates
   #:read-environ-octets
   #:envp-get
   #:envp-set
   #:envp-unset
   #:spawn-process
   #:wait-process))

(defpackage #:conslib.lisp
  (:use #:cl)
  (:export
   #:ensure-list
   #:operands
   #:quoting-style
   #:emit-text
   #:text-format
   #:encode
   #:decode
   #:quoted-text
   #:call-with-memory-file
   #:run-filter))

(defpackage #:conslib.filesystems
  (:use #:cl)
  (:export
   #:filesystem-name
   #:local-filesystem-p))

(defpackage #:conslib.duration
  (:use #:cl)
  (:import-from #:conslib.common
   #:cstring
   #:errno
   #:with-cstrings
   #:clear-errno
   #:%setlocale
   #:%strtod
   #:%newlocale
   #:%freelocale
   #:%strtod-l
   #:s64
   #:+long-max+
   #:+lc-numeric+
   #:%nanosleep
   #:%pause)
  (:export
   #:parse-duration
   #:cl-strtod
   #:xnanosleep
   #:dtimespec-bound
   #:dtotimespec
   #:+time-t-max+))

(defpackage #:conslib.utmp
  (:use #:cl)
  (:import-from #:conslib.common
   #:process-exists-p
   #:with-file-status
   #:st-mode
   #:st-atime-sec
   #:%getaddrinfo
   #:%freeaddrinfo
   #:sap-byte-string
   #:program-usage-failure
   #:quote-arg)
  (:export
   #:utmp-entry
   #:utmp-entry-ut-type
   #:utmp-entry-ut-pid
   #:utmp-entry-ut-line
   #:utmp-entry-ut-id
   #:utmp-entry-ut-user
   #:utmp-entry-ut-host
   #:utmp-entry-ut-term
   #:utmp-entry-ut-exit
   #:utmp-entry-ut-session
   #:utmp-entry-ut-tv-sec
   #:utmp-entry-ut-tv-usec
   #:+empty+
   #:+run-lvl+
   #:+boot-time+
   #:+new-time+
   #:+old-time+
   #:+init-process+
   #:+login-process+
   #:+user-process+
   #:+dead-process+
   #:+utmp-file+
   #:+wtmp-file+
   #:read-utmp
   #:user-process-p
   #:utmp-line-status
   #:split-host
   #:extract-trimmed-name
   #:run-with-utmp-operand))

(defpackage #:conslib.io
  (:use #:cl)
  (:import-from #:conslib.common
   #:errno
   #:octets
   #:%read
   #:%write
   #:%pread
   #:%copy-file-range
   #:%posix-fadvise
   #:%free
   #:%aligned-alloc
   #:fd-mode)
  (:export
   ;; Constants
   #:+page-size+
   #:+io-buffer-size+
   #:+posix-fadv-sequential+
   #:+madv-willneed+
   #:+madv-dontneed+
   #:+madv-hugepage+
   #:+f-setpipe-sz+
   #:+f-getpipe-sz+
   #:+splice-f-move+
   #:+splice-f-gift+
   #:+outbuf-size+

   ;; The output buffer
   #:outbuf
   #:make-outbuf
   #:%make-borrowed-outbuf
   #:free-outbuf
   #:with-outbuf
   #:outbuf-flush
   #:outbuf-reserve
   #:outbuf-fd
   #:outbuf-size
   #:outbuf-sap
   #:outbuf-fill
   #:outbuf-error
   #:outbuf-owned-p
   #:outbuf-write-fn
   #:%copy-small
   #:%copy-bytes
   #:%put-byte-inline
   #:%put-octets-inline
   #:outbuf-put-byte
   #:outbuf-put-span
   #:outbuf-put-octets

   ;; Syscall / libc bindings
   #:%memcpy
   #:%write
   #:%splice
   #:%madvise
   #:%aligned-alloc
   #:%free

   ;; Helpers
   #:null-sap
   #:alloc-pages
   #:full-write
   #:full-writev
   #:full-pread
   #:full-pread-ub8
   #:copy-fd-range
   #:make-buffer
   #:free-buffer
   #:+buffer-back-slack+
   #:copy-plain
   #:copy-available
   #:copy-descriptor
   #:with-shared
   #:%copy-buffer
   #:+copy-buffer-size+
   #:+pipe-size+
   #:drain-pipe
   #:empty-pipe
   #:stream-fd-lines
   #:repeat-pattern
   #:set-pipe-size
   #:grow-pipe
   #:call-with-output-fd
   #:resolve-stream))

(defpackage #:conslib.pool
  (:use #:cl)
  (:import-from #:conslib.common
   #:online-processors
   #:%aligned-alloc)
  (:import-from #:conslib.io
   #:%free)
  (:export
   #:ncpus
   #:*max-pool-workers*
   #:lease
   #:lease-worker-count
   #:lease-worker-sap
   #:checkout-workers
   #:release-workers
   #:dispatch-worker
   #:wait-lease
   #:run-parallel
   #:prewarm
   #:shutdown-pool
   #:pool-stats))

(defpackage #:conslib.util
  (:use #:cl)
  (:import-from #:character-classes
   #:ascii-char-p
   #:whitespace-char-p
   #:decimal-digit-char-p)
  (:import-from #:conslib.common
   #:cstring
   #:quote-arg
   #:errno
   #:cstr
   #:with-cstrings
   #:utsname-strings
   #:strerror
   #:clear-errno
   #:%getenv
   #:%close
   #:program-basename
   #:match-long-option
   #:match-long-option-arg
   #:usage-fail
   #:program-usage-failure
   #:usage-failure
   #:parse-gnu-args
   #:with-cli-args
   #:*out-stream*
   #:write-all
   #:*program-name*
   #:*invocation-name*
   #:string-bytes
   #:write-string-fd
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:+exit-success+
   #:+exit-failure+
   #:+ulong-max+
   #:+uint32-max+
   #:+int-max+
   #:+long-max+
   #:quote-name
   #:flush-output-buffer
   #:out-byte
   #:*out*)
  (:import-from #:conslib.io
   #:%write)
  (:export

   ;; Standard exit, errno, and integer limit constants
   #:+einval+
   #:+eoverflow+


   ;; Buffered stdout and raw fd output
   #:+out-buf-size+
   #:out-flush
   #:out-push-byte
   #:out-push-string

   ;; Diagnostics & C-locale quoting
   #:quotef

   ;; gnulib-style unsigned integer parsing
   #:parse-scaled-size
   #:parse-count
   #:write-file-header
   #:throw-write-failed
   #:write-header-or-throw
   #:close-input-or-throw
   #:headers-wanted-p
   #:call-with-input-item
   #:%parse-xstrtoul-base0
   #:integer-arg))

(defpackage #:conslib.terminal
    (:use #:cl)
    (:import-from #:conslib.common
                  #:%isatty
                  #:errno
                  #:clear-errno
                  #:with-cstrings
                  #:%getenv
                  #:+int-max+)
    (:import-from #:conslib.util
                  #:%parse-xstrtoul-base0)
    (:export
     #:*sizeof-winsize*
     #:+tiocgwinsz+
     #:+tiocswinsz+
     #:%ioctl-ptr
     #:isattyp
     #:get-window-size
     #:change-window-size
     #:%xstrtol-columns
     #:screen-columns))

(defpackage #:conslib.selinux
  (:use #:cl)
  (:import-from #:conslib.common
   #:%dlopen
   #:%dlsym
   #:clear-errno
   #:errno
   #:sap-byte-string)
  (:import-from #:conslib.io
   #:null-sap)
  (:export
   #:+enotsup+
   #:selinux-function
   #:selinux-enabled-p
   #:free-context
   #:file-context
   #:fd-context))

;;; packages.cl ends here
