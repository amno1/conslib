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

(defpackage #:consutils.common
  (:use #:cl)
  (:export
   #:%default-quoting-style
   #:*help-header*
   #:*copyright-header*
   #:define-main
   #:restore-sigpipe
   #:error-text
   #:read-names-as-bytes
   #:initialize-program-name
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:utsname-strings
   #:strerror
   #:clear-errno
   #:c-isspace-p
   #:c-isspace-byte-p
   #:c-isdigit-p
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
   #:quote-string
   #:strip-slashes-end
   #:base-name-range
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
   #:system-string
   #:name-external-format
   #:write-names
   #:locale-numeric
   #:group-digits
   #:use-byte-error-output
   #:write-string-fd
   #:diag
   #:diag-errno
   #:lookup-pwuid
   #:lookup-pwnam
   #:lookup-grgid
   #:lookup-grnam
   #:user-groups
   #:process-groups
   #:match-long-option
   #:match-long-option-arg
   #:usage-fail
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
   #:out-string
   #:out
   #:flush-output-buffer
   #:write-all
   #:write-octets
   #:%hexp
   #:%octalp
   #:c-escape-byte
   #:alloc-c-argv
   #:free-c-argv
   #:with-c-argv
   #:%read
   #:%write
   #:%open
   #:%close
   #:%dup2
   #:%isatty
   #:%ttyname
   #:%stat
   #:%lstat
   #:%readlink
   #:%execvp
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
   #:%tzset
   #:%localtime-r
   #:%strftime
   #:%strtod))

(defpackage #:consutils.duration
  (:use #:cl)
  (:import-from #:consutils.common
   #:cstring
   #:errno
   #:with-cstrings
   #:clear-errno
   #:%setlocale
   #:%strtod)
  (:export
   #:parse-duration
   #:dtimespec-bound))

(defpackage #:consutils.utmp
  (:use #:cl)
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
   #:extract-trimmed-name))

(defpackage #:consutils.io
  (:use #:cl)
  (:import-from #:consutils.common
   #:errno
   #:%write
   #:%free)
  (:export
   ;; Constants
   #:+page-size+
   #:+f-setpipe-sz+
   #:+f-getpipe-sz+
   #:+splice-f-move+
   #:+splice-f-gift+

   ;; Syscall / libc bindings
   #:%write
   #:%splice
   #:%aligned-alloc
   #:%free

   ;; Helpers
   #:null-sap
   #:alloc-pages
   #:full-write
   #:repeat-pattern
   #:set-pipe-size))

(defpackage #:consutils.pool
  (:use #:cl)
  (:import-from #:consutils.common
   #:%sysconf)
  (:import-from #:consutils.io
   #:%aligned-alloc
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

(defpackage #:consutils.util
  (:use #:cl)
  (:import-from #:consutils.common
   #:cstring
   #:quote-arg
   #:errno
   #:cstr
   #:with-cstrings
   #:utsname-strings
   #:strerror
   #:clear-errno
   #:c-isspace-p
   #:c-isspace-byte-p
   #:c-isdigit-p
   #:%getenv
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
   #:maybe-exit)
  (:import-from #:consutils.io
   #:%write)
  (:export
   ;; Re-exported from consutils.common
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:utsname-strings
   #:strerror
   #:clear-errno
   #:c-isspace-p
   #:c-isspace-byte-p
   #:c-isdigit-p
   #:program-basename
   #:match-long-option
   #:match-long-option-arg
   #:usage-fail
   #:program-usage-failure
   #:usage-failure
   #:parse-gnu-args
   #:with-cli-args

   ;; Standard exit, errno, and integer limit constants
   #:+exit-success+
   #:+exit-failure+
   #:+einval+
   #:+eoverflow+
   #:+ulong-max+
   #:+uint32-max+
   #:+int-max+

   ;; Environment & process state
   #:*program-name*
   #:*invocation-name*
   #:*exit-on-error*
   #:*out-stream*
   #:exit-error
   #:exit-error-code
   #:%getenv
   #:maybe-exit

   ;; Buffered stdout and raw fd output
   #:+out-buf-size+
   #:*out-buf*
   #:*out-pos*
   #:string-bytes
   #:write-all
   #:write-string-fd
   #:out-flush
   #:out-push-byte
   #:out-push-string

   ;; Diagnostics & C-locale quoting
   #:diag
   #:diag-errno
   #:quote-arg
   #:quotef

   ;; gnulib-style unsigned integer parsing
   #:%parse-xstrtoul-base0
   #:integer-arg))

(defpackage #:consutils.terminal
    (:use #:cl)
    (:import-from #:consutils.common
                  #:%isatty)
    (:import-from #:consutils.util
                  #:errno
                  #:clear-errno
                  #:with-cstrings
                  #:%getenv
                  #:%parse-xstrtoul-base0
                  #:+int-max+)
    (:export
     #:*sizeof-winsize*
     #:+tiocgwinsz+
     #:+tiocswinsz+
     #:%ioctl-ptr
     #:isatty-p
     #:get-window-size
     #:%xstrtol-columns
     #:screen-columns))

;;; packages.cl ends here
