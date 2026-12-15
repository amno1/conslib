;;; gnu-test.cl — Shared harness for GNU coreutils parity tests in Common Lisp.
;;; Copyright (C) 2026  Arthur Miller
;;;
;;; Provides octet-exact subprocess execution (via :latin-1), environment
;;; control, PTY helpers, temp-directory management, output normalization, and
;;; assertion/reporting helpers without external library dependencies.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defpackage #:conslib.gnu-test
  (:use #:cl)
  (:export
   ;; Counters & reporting
   #:*passed*
   #:*failed*
   #:*max-fail-prints*
   #:record-pass
   #:record-fail
   #:check-cond
   #:check-eq
   #:report-and-exit

   ;; Octet / latin-1 / file helpers
   #:bytes
   #:bytes->latin1
   #:latin1->bytes
   #:read-bytes-file
   #:write-bytes-file
   #:touch-file
   #:path-join

   ;; Text / normalization helpers
   #:replace-all
   #:starts-with-p
   #:ends-with-p
   #:split-lines
   #:split-before
   #:truncate-at
   #:normalize-prog-output

   ;; Subprocess & comparison
   #:cli-positional-args
   #:resolve-ours
   #:which
   #:unsharep
   #:build-env
   #:run-prog
   #:spawn-prog
   #:wait-prog
   #:check-gnu
   #:check-help-version

   ;; OS / FS / PTY / umask / RNG
   #:remove-tree
   #:with-temp-dir
   #:with-umask
   #:open-pty
   #:close-fd
   #:with-pty
   #:make-rng
   #:rng-int
   #:rng-range
   #:rng-float
   #:rng-choice))

(in-package #:conslib.gnu-test)

;;; ---------------------------------------------------------------------------
;;; Counters & reporting
;;; ---------------------------------------------------------------------------

(defvar *passed* 0)
(defvar *failed* 0)
(defvar *max-fail-prints* 15)

(defun record-pass ()
  "Record one passing check."
  (incf *passed*))

(defun record-fail (label &optional fmt &rest args)
  "Record one failing check and print diagnostics up to *MAX-FAIL-PRINTS*."
  (incf *failed*)
  (when (<= *failed* *max-fail-prints*)
    (format t "FAIL~@[ [~a]~]:" label)
    (when fmt
      (write-char #\Space)
      (apply #'format t fmt args))
    (terpri)
    (finish-output)))

(defun check-cond (ok &optional label fmt &rest args)
  "Assert boolean OK, recording pass or formatted failure."
  (if ok
      (record-pass)
      (apply #'record-fail label fmt args))
  ok)

(defun check-eq (label expected actual)
  "Assert EQUAL between EXPECTED and ACTUAL."
  (if (equal expected actual)
      (record-pass)
      (record-fail label "expected ~s, got ~s" expected actual)))

(defun report-and-exit ()
  "Print `N passed, M failed' and exit 0 on zero failures else 1."
  (format t "~d passed, ~d failed~%" *passed* *failed*)
  (finish-output)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

;;; ---------------------------------------------------------------------------
;;; Octet / latin-1 / file helpers
;;; ---------------------------------------------------------------------------

(defun bytes (&rest items)
  "Concatenate bytes (0..255), strings (latin-1 codes), or byte sequences."
  (let ((buf (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (labels ((emit (x)
               (etypecase x
                 (integer (vector-push-extend (logand x #xff) buf))
                 (character (vector-push-extend (logand (char-code x) #xff) buf))
                 (string (loop for ch across x
                               do (vector-push-extend (logand (char-code ch) #xff) buf)))
                 (sequence (map nil #'emit x)))))
      (dolist (item items) (emit item)))
    (coerce buf '(simple-array (unsigned-byte 8) (*)))))

(defun bytes->latin1 (octets)
  "Convert byte sequence OCTETS 1-to-1 into a Lisp string."
  (etypecase octets
    (string octets)
    (sequence
     (let ((s (make-string (length octets))))
       (map-into s #'code-char octets)
       s))))

(defun latin1->bytes (str)
  "Convert latin-1 string STR into a `(simple-array (unsigned-byte 8) (*))'."
  (let* ((n (length str))
         (out (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n out)
      (setf (aref out i) (logand (char-code (char str i)) #xff)))))

(defun read-bytes-file (path)
  "Read raw octets from PATH into a simple byte vector."
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence buf s)
      buf)))

(defun write-bytes-file (path data)
  "Write byte vector or latin-1 string DATA to PATH."
  (let ((octets (if (stringp data) (latin1->bytes data) data)))
    (with-open-file (s path :direction :output :if-exists :supersede
                       :if-does-not-exist :create
                       :element-type '(unsigned-byte 8))
      (write-sequence octets s))
    path))

(defun touch-file (path &optional mode)
  "Create/truncate empty file at PATH and optionally set MODE."
  (write-bytes-file path #())
  (when mode
    (sb-posix:chmod path mode))
  path)

(defun path-join (dir name)
  "Join directory namestring DIR and relative NAME with a single slash."
  (let ((d (if (and (plusp (length dir))
                    (char= (char dir (1- (length dir))) #\/))
               dir
               (concatenate 'string dir "/"))))
    (concatenate 'string d name)))

;;; ---------------------------------------------------------------------------
;;; Text / normalization helpers
;;; ---------------------------------------------------------------------------

(defun replace-all (haystack needle replacement)
  "Return HAYSTACK with every non-overlapping occurrence of NEEDLE replaced."
  (if (or (zerop (length needle)) (string= needle replacement))
      haystack
      (with-output-to-string (out)
        (loop with start = 0
              with nlen = (length needle)
              for pos = (search needle haystack :start2 start)
              while pos
              do (write-string haystack out :start start :end pos)
                 (write-string replacement out)
                 (setf start (+ pos nlen))
              finally (write-string haystack out :start start)))))

(defun starts-with-p (str prefix)
  "Return true if STR starts with PREFIX."
  (let ((plen (length prefix)))
    (and (>= (length str) plen)
         (string= str prefix :end1 plen))))

(defun ends-with-p (str suffix)
  "Return true if STR ends with SUFFIX."
  (let ((slen (length suffix))
        (len (length str)))
    (and (>= len slen)
         (string= str suffix :start1 (- len slen)))))

(defun split-lines (str)
  "Split STR on #\Newline (stripping optional trailing CR), matching Python splitlines()."
  (let ((n (length str))
        (lines nil)
        (start 0))
    (loop for i from 0 below n
          for ch = (char str i)
          when (char= ch #\Newline)
            do (let ((end (if (and (> i start) (char= (char str (1- i)) #\Return))
                              (1- i)
                              i)))
                 (push (subseq str start end) lines)
                 (setf start (1+ i)))
          finally (when (< start n)
                    (let ((end (if (and (> n start) (char= (char str (1- n)) #\Return))
                                   (1- n)
                                   n)))
                      (push (subseq str start end) lines))))
    (nreverse lines)))

(defun split-before (str marker)
  "Return prefix of STR before the first occurrence of MARKER, or STR."
  (let ((pos (search marker str)))
    (if pos (subseq str 0 pos) str)))

(defun truncate-at (str marker)
  "Alias for SPLIT-BEFORE."
  (split-before str marker))

(defun normalize-prog-output (text prog canonical &key strip-version strip-report-bugs)
  "Rewrite PROG full path and basename in TEXT to CANONICAL."
  (let* ((slash (position #\/ prog :from-end t))
         (bname (if slash (subseq prog (1+ slash)) prog))
         (res (replace-all text prog canonical)))
    (unless (string= bname canonical)
      (setf res (replace-all res bname canonical)))
    (when strip-report-bugs
      (setf res (split-before res (format nil "~%Report bugs "))))
    (when (and strip-version
               (starts-with-p res (concatenate 'string canonical " ("))
               (search "Copyright" res))
      (setf res "<version text>"))
    res))

;;; ---------------------------------------------------------------------------
;;; Environment & subprocess helpers
;;; ---------------------------------------------------------------------------

(defun cli-positional-args (&key (flags '("--no-pty")))
  "Return command-line arguments after `--' (for --load) or argv[0] (for --script),
excluding FLAGS."
  (let* ((tail (member "--" sb-ext:*posix-argv* :test #'string=))
         (args (if tail (rest tail) (rest sb-ext:*posix-argv*))))
    (loop for a in args
          unless (member a flags :test #'string=)
            collect a)))

(defun abspath (path &optional (base-dir (sb-posix:getcwd)))
  "Normalize PATH lexically against BASE-DIR without dereferencing symlinks."
  (let* ((raw (if (and (plusp (length path)) (char= (char path 0) #\/))
                  path
                  (path-join base-dir path)))
         (parts nil))
    (loop with start = 0
          with len = (length raw)
          for slash = (position #\/ raw :start start)
          for seg = (subseq raw start (or slash len))
          do (cond
               ((or (zerop (length seg)) (string= seg ".")) nil)
               ((string= seg "..") (pop parts))
               (t (push seg parts)))
             (if slash (setf start (1+ slash)) (return)))
    (if parts
        (format nil "/~{~a~^/~}" (nreverse parts))
        "/")))

(defun resolve-ours (prog-name relative-fallback test-file &optional arg)
  "Resolve target binary path lexically from ARG or RELATIVE-FALLBACK without dereferencing symlinks."
  (declare (ignore prog-name))
  (if (and arg (plusp (length arg)))
      (abspath arg)
      (let* ((test-dir (directory-namestring
                        (make-pathname :directory (pathname-directory test-file)))))
        (abspath relative-fallback test-dir))))

(defun which (cmd &optional (path-env (or (sb-ext:posix-getenv "PATH") "/usr/bin:/bin")))
  "Find executable CMD on PATH-ENV, or return NIL."
  (let ((start 0)
        (len (length path-env)))
    (loop while (<= start len)
          for colon = (position #\: path-env :start start)
          for dir = (subseq path-env start (or colon len))
          do (when (plusp (length dir))
               (let* ((full (path-join dir cmd))
                      (st (ignore-errors (sb-posix:stat full))))
                 (when (and st
                            (sb-posix:s-isreg (sb-posix:stat-mode st))
                            (plusp (logand (sb-posix:stat-mode st) #o111)))
                   (return-from which full))))
             (if colon
                 (setf start (1+ colon))
                 (return nil)))))

(defun unsharep (&optional (args '("-r" "true")))
  "Return true if `unshare` exists and succeeds with ARGS."
  (and (which "unshare")
       (let ((p (ignore-errors
                 (sb-ext:run-program "unshare" args :search t
                                     :output nil :error nil))))
         (and p (eql (sb-ext:process-exit-code p) 0)))))

(defun build-env (&key env extra-env unset-env minimal-env (locale "C"))
  "Build an SBCL :ENVIRONMENT list of \"K=V\" strings."
  (when env
    (return-from build-env
      (loop for entry in env
            collect (if (consp entry)
                        (format nil "~a=~a" (car entry) (cdr entry))
                        entry))))
  (let ((table (make-hash-table :test #'equal))
        (drop (cons "POSIXLY_CORRECT" unset-env)))
    (if minimal-env
        (progn
          (when locale (setf (gethash "LC_ALL" table) locale))
          (setf (gethash "PATH" table) "/usr/bin:/bin"))
        (progn
          (dolist (kv (sb-ext:posix-environ))
            (let ((eqpos (position #\= kv)))
              (when eqpos
                (let ((k (subseq kv 0 eqpos))
                      (v (subseq kv (1+ eqpos))))
                  (unless (member k drop :test #'string=)
                    (setf (gethash k table) v))))))
          (when locale
            (setf (gethash "LC_ALL" table) locale))))
    (dolist (kv extra-env)
      (destructuring-bind (k . v) kv
        (if v
            (setf (gethash k table) v)
            (remhash k table))))
    (dolist (k unset-env)
      (remhash k table))
    (let (out)
      (maphash (lambda (k v) (push (format nil "~a=~a" k v) out)) table)
      out)))

(defun %open-write-fd-stream (path)
  (let* ((dev-p (or (string= path "/dev/null") (string= path "/dev/full")))
         (flags (if dev-p
                    sb-posix:o-wronly
                    (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-trunc)))
         (fd (if dev-p
                 (sb-posix:open path flags)
                 (sb-posix:open path flags #o644))))
    (sb-sys:make-fd-stream fd :output t :auto-close t :external-format :latin-1)))

(defun %open-fd-input-stream (fd)
  (sb-sys:make-fd-stream fd :input t :element-type '(unsigned-byte 8) :auto-close nil))

(defun %process-rc (proc)
  (let ((code (sb-ext:process-exit-code proc)))
    (if (eq (sb-ext:process-status proc) :signaled)
        (- code)
        code)))

(defun %wait-with-timeout (proc timeout)
  (if (or (null timeout) (<= timeout 0))
      (sb-ext:process-wait proc)
      (let ((sem (sb-thread:make-semaphore))
            (done nil))
        (sb-thread:make-thread
         (lambda ()
           (unless (sb-thread:wait-on-semaphore sem :timeout timeout)
             (unless done
               (ignore-errors (sb-ext:process-kill proc sb-posix:sigkill)))))
         :name "gnu-test-timeout")
        (unwind-protect
             (sb-ext:process-wait proc)
          (setf done t)
          (sb-thread:signal-semaphore sem)))))

(defun spawn-prog (prog args &key env extra-env unset-env minimal-env (locale "C")
                               stdin-fd stdout-path stderr-path cwd wrap
                               (search nil))
  "Start PROG (under WRAP if provided) asynchronously and return PROCESS."
  (let* ((full-cmd (append wrap (list prog) args))
         (actual-prog (first full-cmd))
         (actual-args (rest full-cmd))
         (env-list (build-env :env env :extra-env extra-env :unset-env unset-env
                              :minimal-env minimal-env :locale locale))
         (in-arg (when stdin-fd (%open-fd-input-stream stdin-fd)))
         (out-stream (when stdout-path (%open-write-fd-stream stdout-path)))
         (err-stream (when stderr-path (%open-write-fd-stream stderr-path))))
    (sb-ext:run-program actual-prog actual-args
                        :environment env-list
                        :search (or search (and (not (position #\/ actual-prog)) t))
                        :wait nil
                        :directory cwd
                        :input (or in-arg nil)
                        :output (or out-stream nil)
                        :error (or err-stream nil)
                        :external-format :latin-1)))

(defun wait-prog (proc &key (timeout 15))
  "Wait up to TIMEOUT seconds for PROC; return Python-style exit code."
  (unwind-protect
       (progn
         (%wait-with-timeout proc timeout)
         (%process-rc proc))
    (sb-ext:process-close proc)))

(defun run-prog (prog args &key env extra-env unset-env minimal-env (locale "C")
                             stdin stdin-fd stdout-path stderr-path cwd wrap
                             (timeout 30) (search nil)
                             canonical (strip-version t) (strip-report-bugs t))
  "Run PROG synchronously with latin-1 raw-byte capture.
With CANONICAL, STRIP-REPORT-BUGS drops the footer of --help, which differs.
Returns (VALUES OUT-STR ERR-STR EXIT-CODE)."
  (let* ((full-cmd (append wrap (list prog) args))
         (actual-prog (first full-cmd))
         (actual-args (rest full-cmd))
         (env-list (build-env :env env :extra-env extra-env :unset-env unset-env
                              :minimal-env minimal-env :locale locale))
         (in-stream (cond
                      (stdin-fd (%open-fd-input-stream stdin-fd))
                      (stdin (make-string-input-stream (bytes->latin1 stdin)))
                      (t nil)))
         (out-file-stream (when stdout-path (%open-write-fd-stream stdout-path)))
         (err-file-stream (when stderr-path (%open-write-fd-stream stderr-path)))
         (out-cap (unless out-file-stream (make-string-output-stream)))
         (err-cap (unless err-file-stream (make-string-output-stream)))
         (proc nil))
    (unwind-protect
         (progn
           (setf proc (sb-ext:run-program actual-prog actual-args
                                          :environment env-list
                                          :search (or search
                                                      (and (not (position #\/ actual-prog)) t))
                                          :wait nil
                                          :directory cwd
                                          :input in-stream
                                          :output (or out-file-stream out-cap)
                                          :error (or err-file-stream err-cap)
                                          :external-format :latin-1))
           (%wait-with-timeout proc timeout)
           (let ((out (if out-cap (get-output-stream-string out-cap) ""))
                 (err (if err-cap (get-output-stream-string err-cap) ""))
                 (rc (%process-rc proc)))
             (when canonical
               (setf out (normalize-prog-output out prog canonical
                                                :strip-version strip-version
                                                :strip-report-bugs strip-report-bugs))
               (setf err (normalize-prog-output err prog canonical
                                                :strip-version nil
                                                :strip-report-bugs strip-report-bugs)))
             (values out err rc)))
      (when in-stream (close in-stream))
      (when out-file-stream (close out-file-stream))
      (when err-file-stream (close err-file-stream))
      (when proc (sb-ext:process-close proc)))))

(defun check-gnu (gnu ours args &key canonical label extra-env unset-env minimal-env
                                  (locale "C") stdin stdin-fd stdout-path stderr-path
                                  cwd wrap (timeout 30) (strip-version t)
                                  (strip-report-bugs t) setup transform-fn)
  "Compare GNU vs OURS on ARGS, recording pass/fail and printing first mismatches."
  (let ((g-out nil) (g-err nil) (g-rc nil)
        (o-out nil) (o-err nil) (o-rc nil))
    (when setup (funcall setup))
    (multiple-value-setq (g-out g-err g-rc)
      (run-prog gnu args :extra-env extra-env :unset-env unset-env
                         :minimal-env minimal-env :locale locale
                         :stdin stdin :stdin-fd stdin-fd
                         :stdout-path stdout-path :stderr-path stderr-path
                         :cwd cwd :wrap wrap :timeout timeout
                         :canonical canonical :strip-version strip-version
                         :strip-report-bugs strip-report-bugs))
    (when setup (funcall setup))
    (multiple-value-setq (o-out o-err o-rc)
      (run-prog ours args :extra-env extra-env :unset-env unset-env
                          :minimal-env minimal-env :locale locale
                          :stdin stdin :stdin-fd stdin-fd
                          :stdout-path stdout-path :stderr-path stderr-path
                          :cwd cwd :wrap wrap :timeout timeout
                          :canonical canonical :strip-version strip-version
                          :strip-report-bugs strip-report-bugs))
    (when transform-fn
      (multiple-value-setq (g-out g-err g-rc) (funcall transform-fn g-out g-err g-rc :gnu))
      (multiple-value-setq (o-out o-err o-rc) (funcall transform-fn o-out o-err o-rc :ours)))
    (if (and (string= g-out o-out) (string= g-err o-err) (eql g-rc o-rc))
        (record-pass)
        (progn
          (incf *failed*)
          (when (<= *failed* *max-fail-prints*)
            (format t "FAIL~@[ [~a]~]: ~s~%" label args)
            (unless (string= g-out o-out)
              (format t "  stdout gnu : ~s~%  stdout ours: ~s~%" g-out o-out))
            (unless (string= g-err o-err)
              (format t "  stderr gnu : ~s~%  stderr ours: ~s~%" g-err o-err))
            (unless (eql g-rc o-rc)
              (format t "  rc     gnu : ~s~%  rc     ours: ~s~%" g-rc o-rc))
            (finish-output))))))

(defun check-help-version (ours &key (flags '("--help" "--version")) (min-len 20))
  "Verify --help and --version on OURS exit 0 with non-trivial stdout and empty stderr."
  (dolist (flag flags)
    (multiple-value-bind (out err rc) (run-prog ours (list flag))
      (check-cond (and (eql rc 0) (> (length out) min-len) (zerop (length err)))
                  flag "rc=~a out-len=~a err=~s" rc (length out) err))))

;;; ---------------------------------------------------------------------------
;;; Filesystem / umask / PTY / PRNG helpers
;;; ---------------------------------------------------------------------------

(defun remove-tree (path)
  "Recursively remove directory or file PATH, fixing restrictive permissions first."
  (when (probe-file path)
    (labels ((walk (p)
               (let ((st (ignore-errors (sb-posix:lstat p))))
                 (when st
                   (cond
                     ((sb-posix:s-isdir (sb-posix:stat-mode st))
                      (ignore-errors (sb-posix:chmod p #o700))
                      (let ((dir (ignore-errors (sb-posix:opendir p))))
                        (when dir
                          (unwind-protect
                               (loop for ent = (sb-posix:readdir dir)
                                     while (and ent (not (sb-alien:null-alien ent)))
                                     for name = (sb-posix:dirent-name ent)
                                     unless (or (string= name ".") (string= name ".."))
                                       do (walk (path-join p name)))
                            (sb-posix:closedir dir))))
                      (ignore-errors (sb-posix:rmdir p)))
                     (t
                      (ignore-errors (sb-posix:unlink p))))))))
      (walk path))))

(defmacro with-temp-dir ((var &optional (prefix "conslib-test-")) &body body)
  "Create a unique temporary directory bound to VAR and delete it on exit."
  (let ((gprefix (gensym "PREFIX")))
    `(let* ((,gprefix ,prefix)
            (,var (loop for i from 0
                        for cand = (format nil "/tmp/~a~d-~d"
                                           ,gprefix (sb-posix:getpid) i)
                        thereis (handler-case
                                    (progn (sb-posix:mkdir cand #o700) cand)
                                  (sb-posix:syscall-error () nil)))))
       (unwind-protect
            (progn ,@body)
         (remove-tree ,var)))))

(defmacro with-umask (mode &body body)
  "Evaluate BODY with process umask temporarily set to MODE."
  (let ((old (gensym "OLD-UMASK")))
    `(let ((,old (sb-posix:umask ,mode)))
       (unwind-protect
            (progn ,@body)
         (sb-posix:umask ,old)))))

(sb-alien:define-alien-routine ("openpty" %openpty) sb-alien:int
  (amaster (* sb-alien:int))
  (aslave (* sb-alien:int))
  (name sb-sys:system-area-pointer)
  (termp sb-sys:system-area-pointer)
  (winp sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("ttyname" %ttyname) sb-alien:c-string
  (fd sb-alien:int))

(defun open-pty ()
  "Allocate a PTY; return (VALUES MASTER-FD SLAVE-FD SLAVE-PATH)."
  (sb-alien:with-alien ((m sb-alien:int)
                        (s sb-alien:int))
    (let ((rc (%openpty (sb-alien:addr m) (sb-alien:addr s)
                        (sb-sys:int-sap 0) (sb-sys:int-sap 0) (sb-sys:int-sap 0))))
      (unless (zerop rc)
        (error "openpty failed (~a)" rc))
      (values m s (%ttyname s)))))

(defun close-fd (fd)
  "Close FD if non-nil."
  (when fd
    (ignore-errors (sb-posix:close fd))))

(defmacro with-pty ((master slave &optional tty-path) &body body)
  "Allocate a PTY around BODY and close both fds on exit."
  (let ((path-var (or tty-path (gensym "TTY-PATH"))))
    `(multiple-value-bind (,master ,slave ,path-var) (open-pty)
       ,@(unless tty-path `((declare (ignore ,path-var))))
       (unwind-protect
            (progn ,@body)
         (close-fd ,master)
         (close-fd ,slave)))))

;;; Deterministic xorshift64* PRNG for seeded randomized test generation.
(defstruct (rng (:constructor %make-rng))
  (state 1 :type (unsigned-byte 64)))

(defun make-rng (&optional (seed 1))
  "Create a deterministic PRNG seeded with SEED."
  (%make-rng :state (let ((s (logand (abs seed) #xffffffffffffffff)))
                      (if (zerop s) 1 s))))

(defun %next-u64 (r)
  (let ((x (rng-state r)))
    (declare (type (unsigned-byte 64) x))
    (setf x (logxor x (logand #xffffffffffffffff (ash x -12))))
    (setf x (logxor x (logand #xffffffffffffffff (ash x 25))))
    (setf x (logxor x (logand #xffffffffffffffff (ash x -27))))
    (setf (rng-state r) x)
    (logand #xffffffffffffffff (* x #x2545F4914F6CDD1D))))

(defun rng-int (r limit)
  "Return random integer in [0, LIMIT)."
  (mod (%next-u64 r) limit))

(defun rng-range (r lo hi)
  "Return random integer in [LO, HI] inclusive."
  (+ lo (rng-int r (1+ (- hi lo)))))

(defun rng-float (r)
  "Return double-float in [0.0d0, 1.0d0)."
  (/ (float (logand (%next-u64 r) #x1fffffffffffff) 1.0d0)
     #.(float (ash 1 53) 1.0d0)))

(defun rng-choice (r seq)
  "Return a randomly chosen element of sequence SEQ."
  (elt seq (rng-int r (length seq))))

;;; gnu-test.cl ends here
