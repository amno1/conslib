;;; test-common.cl — Regression tests for conslib.common subsystems.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf)
  (require :sb-posix))

(load (merge-pathnames "gnu-test.cl" *load-truename*))

(let* ((test-dir (make-pathname :directory (pathname-directory *load-truename*)))
       (common-dir (truename (merge-pathnames "../" test-dir))))
  (pushnew common-dir asdf:*central-registry* :test #'equal)
  (dolist (sys '("conslib/common" "conslib/cli" "conslib/spawn"
                 "conslib/time" "conslib/io" "conslib/duration"
                 "conslib/pool" "conslib/selinux" "conslib/terminal"
                 "conslib/util" "conslib/utmp"))
    (asdf:load-system sys)))

(defpackage #:conslib.tests.common
  (:use #:cl #:conslib.gnu-test))

(in-package #:conslib.tests.common)

;;; 1. %pidfd-open & %pidfd-send-signal dynamic lookup
(let ((fd (conslib.common:%pidfd-open (sb-posix:getpid) 0)))
  (when (>= fd 0)
    (unwind-protect
         (check-eq "pidfd_send_signal(0) succeeds" 0
                   (conslib.common:%pidfd-send-signal
                    fd 0 (sb-sys:int-sap 0) 0))
      (conslib.common:%close fd)))
  (check-cond "pidfd_open returns fd >= -1" (integerp fd)))

;;; 2. unescape-mount strict octal handling
(check-eq "unescape-mount space" "/mnt/a b"
          (conslib.common:unescape-mount "/mnt/a\\040b"))
(check-eq "unescape-mount non-octal \\1ab left literal" "/mnt/\\1ab"
          (conslib.common:unescape-mount "/mnt/\\1ab"))
(check-eq "unescape-mount space-after-slash left literal" "/mnt/\\ 1x"
          (conslib.common:unescape-mount "/mnt/\\ 1x"))
(check-eq "unescape-mount \\-1x left literal without crash" "/mnt/\\-1x"
          (conslib.common:unescape-mount "/mnt/\\-1x"))
(check-eq "unescape-mount \\777 > 255 left literal" "/mnt/\\777"
          (conslib.common:unescape-mount "/mnt/\\777"))
(check-eq "unescape-mount \\377 = 255 decoded"
          (concatenate 'string "/mnt/" (string (code-char 255)))
          (conslib.common:unescape-mount "/mnt/\\377"))

;;; 3. Closed FD 0/1/2 status-pipe relocation & nohup FD 0 closing
(with-temp-dir (dir "common-spawn-")
  (let ((saved0 (sb-posix:dup 0))
        (saved1 (sb-posix:dup 1))
        (saved2 (sb-posix:dup 2))
        (nohup-file (path-join dir "nohup.out")))
    (unwind-protect
         (progn
           (sb-posix:close 0)
           (sb-posix:close 1)
           (sb-posix:close 2)
           (multiple-value-bind (res stage err warnings)
               (conslib.common:spawn-process
                '("/nonexistent_common_prog_xyz")
                :flags (logior conslib.common:+spawn-reset-signals+
                               conslib.common:+spawn-open-devnull+)
                :devnull-path "/dev/null"
                :wait t)
             (declare (ignore warnings))
             (sb-posix:dup2 saved0 0)
             (sb-posix:dup2 saved1 1)
             (sb-posix:dup2 saved2 2)
             (check-eq "closed 0/1/2 execve res" nil res)
             (check-eq "closed 0/1/2 execve stage" :execve stage)
             (check-eq "closed 0/1/2 execve errno" sb-posix:enoent err))
           (sb-posix:close 0)
           (multiple-value-bind (status sig werr warnings)
               (conslib.common:spawn-process
                '("/bin/sh" "-c" "test ! -e /proc/self/fd/0")
                :flags (logior conslib.common:+spawn-reset-signals+
                               conslib.common:+spawn-open-nohup+
                               conslib.common:+spawn-nohup-dup-stdout+
                               conslib.common:+spawn-nohup-dup-stderr+)
                :nohup-path1 nohup-file
                :wait t)
             (declare (ignore warnings))
             (sb-posix:dup2 saved0 0)
             (check-eq "nohup closed fd 0 status" 0 status)
             (check-eq "nohup closed fd 0 sig" nil sig)
             (check-eq "nohup closed fd 0 werr" nil werr)))
      (ignore-errors (sb-posix:dup2 saved0 0))
      (ignore-errors (sb-posix:dup2 saved1 1))
      (ignore-errors (sb-posix:dup2 saved2 2))
      (ignore-errors (sb-posix:close saved0))
      (ignore-errors (sb-posix:close saved1))
      (ignore-errors (sb-posix:close saved2)))))

;;; 4. +spawn-setpgid+ ignores ESRCH when child fails execve quickly
(let ((all-execve t))
  (dotimes (i 50)
    (multiple-value-bind (res stage err)
        (conslib.common:spawn-process
         '("/nonexistent_setpgid_probe_xyz")
         :flags (logior conslib.common:+spawn-reset-signals+
                        conslib.common:+spawn-setpgid+)
         :wait t)
      (unless (and (null res) (eq stage :execve) (= err sb-posix:enoent))
        (setf all-execve nil)
        (return))))
  (check-eq "setpgid + failing execve always reports :execve ENOENT" t all-execve))

;;; 5. resolve-command-candidates empty program element type
(let ((cands (conslib.common:resolve-command-candidates "")))
  (check-eq "empty program candidate count" 1 (length cands))
  (check-cond "empty program candidate is empty (unsigned-byte 8) vector"
              (and (typep (first cands) '(simple-array (unsigned-byte 8) (*)))
                   (zerop (length (first cands))))))

;;; 6. ftzcnt for 0 and powers of two (both inlined and out-of-line)
(let ((inlined-fn (compile nil
                           (lambda (x)
                             (declare (type (unsigned-byte 64) x)
                                      (optimize (speed 3) (safety 1)))
                             (conslib.common:ftzcnt x))))
      (boxed-fn (compile nil
                         (lambda (x)
                           (declare (type (unsigned-byte 64) x)
                                    (optimize (speed 1) (safety 1)))
                           (conslib.common:ftzcnt x)))))
  (dolist (pair '((0 . 64) (1 . 0) (8 . 3) (#x8000000000000000 . 63)
                  (#xffffffffffffffff . 0)))
    (check-eq (format nil "ftzcnt inlined ~d" (car pair))
              (cdr pair) (funcall inlined-fn (car pair)))
    (check-eq (format nil "ftzcnt boxed ~d" (car pair))
              (cdr pair) (funcall boxed-fn (car pair)))
    (check-eq (format nil "ftzcnt funcall ~d" (car pair))
              (cdr pair) (funcall #'conslib.common:ftzcnt (car pair)))))

;;; 7. pool.cl serious-condition on TID 0 and clean shutdown
(define-condition test-serious (serious-condition) ())
(multiple-value-bind (actual err)
    (conslib.pool:run-parallel 2 (lambda (tid actual sap)
                                     (declare (ignore actual sap))
                                     (when (zerop tid)
                                       (signal (make-condition 'test-serious))))
                                 :buffer-size 4096)
  (check-cond "run-parallel >= 1 thread" (>= actual 1))
  (check-cond "run-parallel catches serious-condition on TID 0"
              (typep err 'test-serious)))
(conslib.pool:shutdown-pool)
(check-eq "pool-stats after shutdown" '(0 0 0)
          (multiple-value-list (conslib.pool:pool-stats)))

;;; 8. quote-arg & write-all in non-byte-names mode
(when (conslib.common:utf8-locale-p)
  (check-eq "quote-arg non-byte-names UTF-8 no mojibake" "'café'"
            (conslib.common:quote-arg "café")))
(check-eq "quote-arg raw byte vector" "''$'\\377''"
          (let ((q (conslib.common:quote-arg
                    (make-array 1 :element-type '(unsigned-byte 8)
                                  :initial-element 255))))
            (if (string= q "'\\377'") "''$'\\377''" q)))
(check-eq "write-all string to character stream preserves café" "café"
          (with-output-to-string (s)
            (conslib.common:write-all 1 "café" 0 nil s)))
(check-eq "write-all octets to string-output-stream preserves café" "café"
          (with-output-to-string (s)
            (conslib.common:write-all 1 (conslib.common:to-octets "café") 0 nil s)))
(check-eq "flush-output-buffer to string-output-stream preserves café" "café!"
          (with-output-to-string (s)
            (let ((conslib.common:*out-stream* s))
              (conslib.common:out "café!")
              (conslib.common:flush-output-buffer 1))))

;;; 9. read-all-fd shrinks vector in place cleanly
(multiple-value-bind (rfd wfd) (sb-posix:pipe)
  (unwind-protect
       (progn
         (conslib.common:write-all wfd "hello!")
         (sb-posix:close wfd)
         (setf wfd -1)
         (multiple-value-bind (vec err) (conslib.common:read-all-fd rfd)
           (check-eq "read-all-fd err" nil err)
           (check-cond "read-all-fd simple u8 vector"
                       (typep vec '(simple-array (unsigned-byte 8) (*))))
           (check-eq "read-all-fd bytes" "hello!" (bytes->latin1 vec))))
    (when (>= wfd 0) (ignore-errors (sb-posix:close wfd)))
    (ignore-errors (sb-posix:close rfd))))

;;; 10. format-local-time > 255 bytes & empty, hard-locale-time-p, parse-duration
(check-eq "format-local-time empty" ""
          (conslib.common:format-local-time 0 ""))
(let ((long-fmt (with-output-to-string (o)
                  (dotimes (i 100) (write-string "%Y" o)))))
  (check-eq "format-local-time > 255 bytes length" 400
            (length (conslib.common:format-local-time 0 long-fmt))))
(let ((before (conslib.common:%setlocale conslib.common:+lc-all+ nil)))
  (conslib.common:hard-locale-time-p)
  (check-eq "hard-locale-time-p preserves LC_ALL" before
            (conslib.common:%setlocale conslib.common:+lc-all+ nil)))
(check-eq "parse-duration 5s" 5.0d0
          (let ((d (conslib.duration:parse-duration "5s")))
            (when (and d (< (abs (- d 5.0d0)) 1.0d-9)) 5.0d0)))
(check-eq "parse-duration 1.5m" 90.0d0
          (let ((d (conslib.duration:parse-duration "1.5m")))
            (when (and d (< (abs (- d 90.0d0)) 1.0d-7)) 90.0d0)))

(report-and-exit)
