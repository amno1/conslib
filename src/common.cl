;;; common.cl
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

;;; Small helpers shared by standalone consutils programs and the
;;; multicall bundle.

;;; Code:

(in-package #:conslib.common)

(declaim (optimize (speed 3) (safety 1)))

(deftype cstring () 'sb-kernel:simple-character-string)
(deftype errno () '(signed-byte 32))

(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))
(deftype s64 () '(signed-byte 64))
(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; Exit statuses of GNU programs.  Some programs fail with other numbers.
(defconstant +exit-success+ 0)
(defconstant +exit-failure+ 1)
(defconstant +exit-canceled+ 125)
(defconstant +exit-cannot-invoke+ 126)
(defconstant +exit-enoent+ 127)
(defconstant +erange+ sb-posix:erange)

;;; Locale categories of glibc.
(defconstant +lc-ctype+ 0)
(defconstant +codeset+ 14)
(defconstant +lc-numeric+ 1)
(defconstant +lc-time+ 2)
(defconstant +at-fdcwd+ -100)
(defconstant +at-symlink-nofollow+ #x100)

(defconstant +sizeof-stat+ 144)
(defconstant +sizeof-tm+ 56)
(defconstant +sizeof-timespec+ 16)
(defconstant +clock-realtime+ 0)

(defconstant +lc-all+ 6)

(defconstant +ulong-max+ (1- (ash 1 64)))
(defconstant +uint32-max+ (1- (ash 1 32)))
(defconstant +int-max+ (1- (ash 1 31)))
(defconstant +long-max+ (1- (ash 1 63)))

;;; Seconds from 1900-01-01, where universal time starts, to 1970-01-01.
(defconstant +unix-to-universal+ 2208988800)

(defvar *invocation-name* "consutils"
  "Raw argv[0]: the name used in usage diagnostics.")

(defvar *program-name* "consutils"
  "argv[0] without its directory: the prefix of ordinary diagnostics.")

(defvar *usage-exit-code* 1
  "Default exit status for USAGE-FAILURE.")

(defvar *usage-prefix* nil
  "When non-NIL, overrides the diagnostic prefix in USAGE-FAILURE.")

(defvar *usage-help-name* nil
  "When non-NIL, overrides the Try '--help' name in USAGE-FAILURE.")

(defvar *signal-usage-errors* nil
  "When true, USAGE-FAIL signals a USAGE-ERROR instead of exiting.")

(define-condition usage-error (error)
  ((message :initarg :message :reader usage-error-message
            :documentation "What was wrong with the command line."))
  (:documentation "A command line that a program cannot accept.")
  (:report (lambda (condition stream)
             (write-string (usage-error-message condition) stream))))

(defvar *help-header*
  "Report bugs at git@github.com/amno1/consutils.
GNU coreutils home page: <https://www.gnu.org/software/coreutils/>
General help using GNU software: <https://www.gnu.org/gethelp/>
Full documentation <https://www.gnu.org/software/coreutils/~a>
or available locally via: info '(coreutils) ~:*~a invocation'
")

(defvar *package-help-header*
  "Report bugs at git@github.com/amno1/consutils.
GNU ~a home page: <https://www.gnu.org/software/~:*~a/>
General help using GNU software: <https://www.gnu.org/gethelp/>
Full documentation <https://www.gnu.org/software/~:*~a/manual/>
or available locally via: info ~:*~a
"
  "The end of --help for a program that is a GNU package of its own, which
the program's name is formatted into.  *HELP-HEADER* is the coreutils one.")

(defvar *copyright-header*
  "Copyright (C) 2026 A. Miller.
License GPLv3+: GNU GPL version 3 or later <https://gnu.org/licenses/gpl.html>.
This is free software: you are free to change and redistribute it.
There is NO WARRANTY, to the extent permitted by law.
")

(defvar *version* "0.1.0"
  "The version every program reports.")

(defun print-version-info (program authors &optional (stream *standard-output*))
  "Write PROGRAM's --version text to STREAM.  AUTHORS names who wrote the
original program."
  ;; The stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (format stream "~a (CL consutils) ~a~%~a~%~
                  Original coreutils version written by ~a.~%"
          program *version* *copyright-header* authors))

(defun initialize-program-name (&optional (default "consutils"))
  "Set *program-name* and *invocation-name* from argv[0], falling back to
DEFAULT."
  (let* ((argv0 (first sb-ext:*posix-argv*))
         (raw (if (and (stringp argv0) (plusp (length argv0))) argv0 default)))
    (setf *invocation-name* raw
          *program-name* (program-basename raw))))

(defmacro read-names-as-bytes ()
  "Make the program read names as bytes, one character each.

Arguments, the environment and file names need not be valid UTF-8, and a
program has to pass them on as they are.  Use it at top level."
  '(eval-when (:load-toplevel :execute)
     (setf sb-alien::*default-c-string-external-format* :latin-1)))

;;; SBCL ignores SIGPIPE while it starts, before any code of ours runs, so what
;;; the parent had set is noted just before that happens.

(defvar *ignored-at-start* 0
  "The signals the program was started with ignored: bit N - 1 for signal N.")

(defun %read-proc-status ()
  "Return the contents of /proc/self/status, or NIL.

Only calls that already work during SBCL's startup are used here."
  ;; The buffer address is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fd (sb-unix:unix-open "/proc/self/status" sb-unix:o_rdonly 0))
        (buf (make-array 4096 :element-type '(unsigned-byte 8)))
        (chunks '()))
    (when fd
      ;; The list of groups can be long, and SigIgn comes after it.
      (loop for n = (sb-sys:with-pinned-objects (buf)
                      (sb-unix:unix-read fd (sb-sys:vector-sap buf)
                                         (length buf)))
            while (and n (plusp n))
            do (push (map 'string #'code-char (subseq buf 0 n)) chunks))
      (sb-unix:unix-close fd)
      (apply #'concatenate 'string (nreverse chunks)))))

(defun %ignored-signals ()
  "The mask of signals ignored now, as /proc gives it."
  ;; The text is of unknown length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((text (%read-proc-status))
         (at (and text (search "SigIgn:" text)))
         (start (and at (position-if #'hex-digit-char-p
                                     text :start (+ at 7)))))
    (if start
        (values (parse-integer text :start start :radix 16 :junk-allowed t))
        0)))

(defun ignored-at-start-p (signal)
  "True if the program was started with SIGNAL ignored."
  (declare (type (integer 1 64) signal))
  ;; The mask is a whole word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (logbitp (1- signal) *ignored-at-start*))

(defun %note-signals (set-up-signals)
  "Record the inherited ignored signals, then call SET-UP-SIGNALS."
  (declare (type function set-up-signals))
  (setf *ignored-at-start* (%ignored-signals))
  (funcall set-up-signals))

(eval-when (:load-toplevel :execute)
  (let ((startup 'sb-kernel:signal-cold-init-or-reinit))
    (sb-ext:without-package-locks
      (unless (sb-int:encapsulated-p startup 'note-signals)
        (sb-int:encapsulate startup 'note-signals #'%note-signals)))))

(defun restore-sigpipe ()
  "Give SIGPIPE back the setting the program was started with."
  (unless (ignored-at-start-p sb-unix:sigpipe)
    (sb-sys:enable-interrupt sb-unix:sigpipe :default)))

(defun restore-sigterm ()
  "Make SIGTERM kill the program, as it does a C program.  SBCL's own handler
would make it exit with status 0 instead."
  (sb-sys:enable-interrupt sb-unix:sigterm :default))

(defun restore-ignored-signals ()
  "Ignore again those signals the program was started with ignored, where SBCL
puts handlers of its own in their place, so that what is run from here
inherits them.  The signals SBCL itself relies on are left alone."
  ;; SIGHUP, SIGINT, SIGQUIT, SIGUSR1 and SIGTERM.
  (dolist (signal '(1 2 3 10 15))
    (when (ignored-at-start-p signal)
      (sb-sys:enable-interrupt signal :ignore))))

(defun error-text (e)
  "The diagnostic for the error E, in GNU's words for a failed write to
standard output."
  ;; The condition's contents are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; Several streams may write to descriptor 1.
  (if (and (typep e '(and stream-error simple-condition))
           (let ((stream (stream-error-stream e)))
             (and (typep stream 'sb-sys:fd-stream)
                  (eql (sb-sys:fd-stream-fd stream) 1))))
      (format nil "write error: ~a"
              (car (last (simple-condition-format-arguments e))))
      (princ-to-string e)))

(defmacro with-help-and-version (action &body body)
  "Call PRINT-HELP or PRINT-VERSION of the current package if ACTION is :HELP
or :VERSION, with exit status 0; evaluate BODY for any other ACTION."
  (let ((value (gensym "ACTION")))
    `(let ((,value ,action))
       (case ,value
         ;; Written out here, so that a failure is not lost.
         (:help (,(intern "PRINT-HELP" *package*))
          (finish-output *standard-output*)
          0)
         (:version (,(intern "PRINT-VERSION" *package*))
          (finish-output *standard-output*)
          0)
         (t ,@body)))))

(defun close-substitute-descriptor ()
  "Close the standard descriptor that SBCL put the terminal on, if any.

SBCL opens /dev/tty as it starts, which takes the place of a standard
descriptor that was closed.  The program must see that one closed."
  ;; The stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((tty sb-sys:*tty*))
    (when (typep tty 'sb-sys:fd-stream)
      (let ((fd (sb-sys:fd-stream-fd tty)))
        (when (< -1 fd 3)
          (sb-ext:cancel-finalization tty)
          (%close fd))))))

(defmacro define-main ((name &key (error-code 1) (interrupt-code 130)
                              (usage-exit-code 1) usage-prefix usage-help-name
                              (handle-interrupt t) (reset-sigpipe t)
                              (reset-sigterm t)
                              extra-handlers (entry "MAIN"))
                       &body dispatch)
  "Define the program's `main', or the function called ENTRY instead.
NAME is the fallback program name (string or form).
DISPATCH is evaluated inside the standard prologue; its value is the exit
status. EXTRA-HANDLERS, if supplied, is a list of handler-clause forms
inserted into the outer HANDLER-CASE before the catch-all ERROR clause.
Unless RESET-SIGTERM is false, SIGTERM kills the program, as in a C program.
The program reads names as bytes."
  (let ((main-sym (intern entry *package*))
        (inv-sym  (find-symbol "*INVOCATION-NAME*" *package*)))
    `(progn
       (read-names-as-bytes)
       (defun ,main-sym ()
        (sb-ext:disable-debugger)
        (close-substitute-descriptor)
        (use-byte-error-output)
        ,@(when reset-sigpipe
            '((restore-sigpipe)))
        ,@(when reset-sigterm
            '((restore-sigterm)))
        (restore-ignored-signals)
        (initialize-program-name ,name)
        ,@(when (and inv-sym (not (eq inv-sym '*invocation-name*)))
            `((setf ,inv-sym *invocation-name*)))
        (let ((*usage-exit-code* ,usage-exit-code)
              (*usage-prefix* ,usage-prefix)
              (*usage-help-name* ,usage-help-name))
          (let ((status
                  (handler-case
                      (progn ,@dispatch)
                    ,@(when handle-interrupt
                        `((sb-sys:interactive-interrupt () ,interrupt-code)))
                    ,@extra-handlers
                    (error (e)
                      (ignore-errors (diag "~a" (error-text e)))
                      ,error-code))))
            (ignore-errors (finish-output *standard-output*))
            (ignore-errors (finish-output *error-output*))
            (sb-ext:exit :code status :abort t)))))))

(declaim (inline %byte-names-p))
(defun %byte-names-p ()
  "True when names are read as bytes, one character each."
  (eq sb-alien::*default-c-string-external-format* :latin-1))

(declaim
 (ftype (function (string)
                  (values (simple-array (unsigned-byte 8) (*)) &optional))
        system-octets))
(defun system-octets (string)
  "Return the bytes of the name STRING as the system gave it.

In consutils some programs read names as bytes, so the whole binary does; a
program built on its own may read them as UTF-8 instead."
  (declare (type string string))
  (if (%byte-names-p)
      (string-bytes string)
      (to-octets string)))

(declaim (ftype (function (string &optional fixnum fixnum)
                          (values fixnum &optional))
                system-length))
(defun system-length (string &optional (start 0) (end (length string)))
  "Return how many bytes STRING from START to END is to the system, as
system-octets would give them."
  (declare (type string string)
           (type fixnum start end))
  ;; The string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (%byte-names-p)
      (- end start)
      (loop for i of-type fixnum from start below end
            for code = (char-code (char string i))
            sum (cond ((< code #x80) 1)
                      ((< code #x800) 2)
                      ((< code #x10000) 3)
                      (t 4))
              of-type fixnum)))

(defun name-external-format ()
  "Return the external format that names are read in."
  (if (%byte-names-p) :latin-1 :utf-8))

(defun system-string (octets end &optional (start 0))
  "Return the name held by the bytes of OCTETS from START to END, as
system-octets expects it."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum end start))
  ;; The string is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:octets-to-string
   octets :start start :end end
   :external-format (name-external-format)))

(defun use-byte-output ()
  "Make *STANDARD-OUTPUT* write names as the system gave them."
  (when (%byte-names-p)
    (setf *standard-output*
          (sb-sys:make-fd-stream 1 :output t :buffering :full
                                   :external-format
                                   '(:latin-1 :replacement #\?)))))

(defun use-byte-error-output ()
  "Make *ERROR-OUTPUT* write names as the system gave them."
  (when (%byte-names-p)
    (setf *error-output*
          (sb-sys:make-fd-stream 2 :output t :buffering :line
                                   :external-format
                                   '(:latin-1 :replacement #\?)))))

(defun write-names (string)
  "Write STRING, which holds names, to standard output; return the exit status."
  (declare (type string string))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((err (write-all 1 (system-octets string))))
    (cond (err (diag-errno err "write error") 1)
          (t 0))))

(defun %source->octets (src)
  "Convert string or byte vector SRC to a simple (UNSIGNED-BYTE 8) vector
using SYSTEM-OCTETS rules for strings."
  (declare (type (or string (vector (unsigned-byte 8))) src))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((typep src '(simple-array (unsigned-byte 8) (*))) src)
        ((stringp src) (system-octets src))
        (t
         (make-array (length src)
                     :element-type '(unsigned-byte 8)
                     :initial-contents src))))

(defun %finish-quoted-string (quoted src)
  "Decode QUOTED back from raw bytes when SRC was a Lisp string and
names are not read as raw Latin-1 bytes."
  (declare (type simple-string quoted))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (or (%byte-names-p) (not (stringp src)))
      quoted
      (let ((out-octets (string-bytes quoted)))
        (system-string out-octets (length out-octets)))))

(defun %quoted-for-message (name style &key colon)
  "Return NAME quoted in STYLE, in the form messages take names.  COLON is as
for QUOTE-STRING."
  (declare (type (or string (vector (unsigned-byte 8))) name)
           (type keyword style))
  ;; The result is a boxed string.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((octets (%source->octets name))
         (quoted (quote-string octets style :colon colon)))
    (%finish-quoted-string quoted name)))

(defun default-quoting-style ()
  "The style used on a terminal when none was given: $QUOTING_STYLE if it
   names one, else shell-escape (getenv_quoting_style)."
  (let ((v (sb-ext:posix-getenv "QUOTING_STYLE")))
    (when v
      (multiple-value-bind (style problem) (match-quoting-style v)
        (if problem
            (let ((err *error-output*))
              (format err
                      "~a: ignoring invalid value of environment variable ~
                       QUOTING_STYLE: ~a~%"
                      *program-name* (%quoted-for-message v :locale))
              (finish-output err)
              (return-from default-quoting-style :shell-escape))
            (return-from default-quoting-style style))))
    :shell-escape))

(declaim (inline cstr))
(defun cstr (string)
  "STRING as a SIMPLE-CHARACTER-STRING (itself when it already is one)."
  (if (typep string 'cstring)
      string
      (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
        (coerce (the string string) 'cstring))))

(defmacro with-cstrings ((&rest vars) &body body)
  "Rebind each of VARS to its SIMPLE-CHARACTER-STRING form for BODY."
  `(let ,(loop for v in vars collect `(,v (cstr ,v)))
     (declare (type cstring ,@vars))
     ,@body))

(declaim (inline clear-errno strerror)
         (ftype (function () (values errno &optional)) errno)
         (ftype (function () (values (signed-byte 32) &optional)) clear-errno)
         (ftype (function (errno) (values simple-string &optional)) strerror))

(declaim (inline errno))
(defun errno ()
  "Return the thread-local C errno value."
  (sb-alien:get-errno))

(defun %utsname-string (name field)
  "Return the field FIELD, a keyword, of the struct utsname at NAME."
  ;; Alien values and new strings are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (macrolet ((text (slot)
               `(sb-alien:cast (sb-alien:slot name ',slot)
                               (sb-alien:c-string :external-format :utf-8))))
    (declare (type (sb-alien:alien (* (sb-alien:struct utsname))) name))
    (ecase field
      (:sysname (text sysname))
      (:nodename (text nodename))
      (:release (text release))
      (:version (text version))
      (:machine (text machine)))))

(defun utsname-strings (fields)
  "Return the uname(2) FIELDS as a list of strings, or NIL and the errno.

FIELDS is a list of :SYSNAME, :NODENAME, :RELEASE, :VERSION and :MACHINE.  Only
those asked for are decoded."
  ;; The structure is passed to C as an alien value.
  (declare (type list fields)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((name (sb-alien:struct utsname)))
    (if (zerop (%uname (sb-alien:addr name)))
        (values (loop for field in fields
                      collect (%utsname-string (sb-alien:addr name) field))
                nil)
        (values nil (errno)))))

(defun clear-errno ()
  "Reset the thread-local C errno to 0."
  (setf (sb-alien:deref (%errno-location)) 0))

(defun strerror (errno)
  "Return the system error message for ERRNO."
  (sb-int:strerror errno))

;; SBCL converts a c-string argument by itself, but execv wants an array of
;; pointers, which it does not build.  Every string needs a copy in foreign
;; memory: Lisp strings are mostly four bytes a character, non-ASCII ones have
;; to be encoded, and the collector may move them.  MAKE-ALIEN-STRING makes the
;; copy.
(defun %low-bytes (string)
  "Return STRING with each character cut down to its low eight bits."
  (declare (type string string))
  (with-cstrings (string)
    (map 'string
         (lambda (c) (code-char (ldb (byte 8 0) (char-code c))))
         string)))

(defun free-c-argv (ptrs bufs)
  "Free foreign buffers allocated by ALLOC-C-ARGV."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (dolist (b bufs)
    (sb-alien:free-alien b))
  (sb-alien:free-alien ptrs))

(defun alloc-c-argv (strings &optional (external-format :latin-1))
  "Allocate a NULL-terminated C string array from STRINGS.
Returns (VALUES PTRS-ALIEN PTRS-SAP BUFS)."
  ;; Allocating foreign C strings boxes their alien and SAP values.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length strings))
         (ptrs (sb-alien:make-alien sb-sys:system-area-pointer (1+ n)))
         (bufs nil))
    (let ((done nil))
      (unwind-protect
           (progn
             (loop for s in strings
                   for i of-type fixnum from 0
                   for buf = (sb-alien:make-alien-string
                              (if (eq external-format :latin-1)
                                  (%low-bytes s)
                                  s)
                              :external-format external-format)
                   do (push buf bufs)
                      (setf (sb-alien:deref ptrs i) (sb-alien:alien-sap buf)))
             (setf (sb-alien:deref ptrs n) (sb-sys:int-sap 0)
                   done t))
        ;; A string that cannot be encoded leaves the others to be freed.
        (unless done
          (free-c-argv ptrs bufs))))
    (values ptrs (sb-alien:alien-sap ptrs) bufs)))

(defmacro with-c-argv
    ((sap-var strings &optional (external-format :latin-1)) &body body)
  "Bind SAP-VAR to a NULL-terminated foreign argv array for BODY, freeing on
exit."
  (let ((ptrs (gensym "PTRS-"))
        (bufs (gensym "BUFS-")))
    `(multiple-value-bind (,ptrs ,sap-var ,bufs)
         (alloc-c-argv ,strings ,external-format)
       (unwind-protect (progn ,@body)
         (free-c-argv ,ptrs ,bufs)))))

(defun exec-command (argv-list &optional use-execv-p)
  "Replace the process with the command ARGV-LIST, searching PATH unless
USE-EXECV-P is true.  Returns the errno when that fails."
  ;; The arguments are a list of strings of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-c-argv (aptrs argv-list (name-external-format))
    (if use-execv-p
        (%execv (first argv-list) aptrs)
        (%execvp (first argv-list) aptrs))
    (errno)))

(defun split-string (string separator &optional keep-empty)
  "Return the pieces of STRING between the characters SEPARATOR, without the
empty ones unless KEEP-EMPTY is true."
  (declare (type string string)
           (type character separator))
  ;; The pieces are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for start = 0 then (1+ end)
        for end = (position separator string :start start)
        when (or keep-empty (< start (or end (length string))))
          collect (subseq string start end)
        while end))

(declaim (inline path-separator-p))

(defun path-separator-p (c)
  "Return T if C is the POSIX path separator."
  (declare (type character c))
  (char= c #\/))

(defun utf8-locale-p ()
  "True when the locale environment variables indicate UTF-8."
  (let ((v (or (let ((x (sb-ext:posix-getenv "LC_ALL")))
                 (and x (plusp (length x)) x))
               (let ((x (sb-ext:posix-getenv "LC_CTYPE")))
                 (and x (plusp (length x)) x))
               (sb-ext:posix-getenv "LANG")
               "")))
    (and (or (search "UTF-8" v :test #'char-equal)
             (search "utf8" v :test #'char-equal))
         t)))

(defun to-octets (string)
  "Encode STRING as UTF-8 octets."
  (with-cstrings (string)
    (sb-ext:string-to-octets string :external-format :utf-8)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %ascii-set (characters)
    "A bit for each of the 128 ASCII codes, set for those of CHARACTERS."
    ;; Run once, while compiling.
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((set (make-array 128 :element-type 'bit :initial-element 0)))
      (loop for c across characters
            do (setf (sbit set (char-code c)) 1))
      set))

  (declaim (inline %ascii-member-p))
  (defun %ascii-member-p (code set)
    "True if CODE is in SET, as made by %ASCII-SET."
    (declare (type (and fixnum unsigned-byte) code)
             (type (simple-bit-vector 128) set))
    (and (< code 128) (= (sbit set code) 1))))

(declaim (type (simple-bit-vector 128) +shell-special-bytes+))

(defun needs-shell-quote-p (s)
  "Return T if S requires shell quoting."
  (declare (type string s))
  ;; The strings are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (string/= s (quotef-arg s)))

(defun quote-auto (s)
  "S, quoted only if it needs to be."
  (declare (type string s))
  (quotef-arg s))

(defun quote-name (name)
  "Quote NAME the way GNU programs print file names in diagnostics."
  (declare (type string name))
  (cstr (quotef-arg name)))

(declaim
 (ftype (function (string) (values fixnum fixnum &optional)) base-name-range)
 (ftype (function (string &optional fixnum (or null fixnum))
                  (values fixnum &optional))
        strip-slashes-end)
 (ftype (function (string) (values cstring &optional)) program-basename))

(defun strip-slashes-end (string &optional (start 0) end)
  "Return END trimmed of trailing slashes in STRING[START,END), keeping at least
START + 1 characters when non-empty."
  (declare (type string string)
           (type fixnum start))
  (let* ((s (cstr string))
         (pos (or end (length s))))
    (declare (type cstring s)
             (type fixnum pos))
    (loop while (and (> pos (1+ start))
                     (path-separator-p (char s (1- pos))))
          do (decf pos))
    pos))

(defun base-name-range (name)
  "Return (VALUES START END) of the last component of NAME with trailing
slashes excluded, or (0, 1) for all-slash names and (0, 0) for empty."
  (declare (type string name))
  (let* ((p (cstr name))
         (n (length p)))
    (declare (type cstring p)
             (type fixnum n))
    (when (zerop n)
      (return-from base-name-range (values 0 0)))
    (let ((end (strip-slashes-end p 0 n)))
      (declare (type fixnum end))
      (when (path-separator-p (char p (1- end)))
        (return-from base-name-range (values 0 1)))
      (let ((start (1- end)))
        (declare (type fixnum start))
        (loop while (and (>= start 0) (not (path-separator-p (char p start))))
              do (decf start))
        (values (1+ start) end)))))

(defun program-basename (path)
  "Extract the last path component of PATH, ignoring trailing slashes."
  (declare (type string path))
  (with-cstrings (path)
    (multiple-value-bind (start end) (base-name-range path)
      (if (and (zerop start) (= end (length path)))
          path
          (subseq path start end)))))

(defun last-component-start (path)
  "Return the index within PATH where the final path component begins.
   Mirrors gnulib's `last_component (file) - file' on POSIX systems.

  (last-component-start \"foo\")      => 0
  (last-component-start \"a/b/c\")    => 4
  (last-component-start \"a/b/\")     => 2   ; trailing slash not a component
  (last-component-start \"/foo\")     => 1
  (last-component-start \"/\")        => 1   ; empty component after root
  (last-component-start \"//\")       => 2
  (last-component-start \"\")         => 0"
  (with-cstrings (path)
    (let* ((n (length path))
           (base 0))
      ;; Skip leading separators
      (loop while (and (< base n) (path-separator-p (char path base)))
            do (incf base))
      ;; Track the start of the run of non-separators that follows the
      ;; last separator encountered.
      (loop with last-was-slash
            for p of-type fixnum from base below n
            do (if (path-separator-p (char path p))
                   (setf last-was-slash t)
                   (when last-was-slash
                     (setf base p
                           last-was-slash nil))))
      base)))

(defun dir-len (path)
  "Return the length of the directory prefix of PATH, mirroring gnulib's
   `dir_len' on Linux (DOUBLE_SLASH_IS_DISTINCT_ROOT off, no drive letters).
   Returns 0 when PATH has no directory component.

  (dir-len \"/\")        => 1   ; root is its own directory
  (dir-len \"//\")       => 1
  (dir-len \"///\")      => 1
  (dir-len \"/foo\")     => 1
  (dir-len \"a/b\")      => 1
  (dir-len \"a//b\")     => 1
  (dir-len \"a/b/\")     => 1
  (dir-len \"foo\")      => 0
  (dir-len \"foo/\")     => 0
  (dir-len \"\")         => 0"
  (with-cstrings (path)
    (let* ((prefix-len (if (and (> (length path) 0)
                                (path-separator-p (char path 0)))
                           1
                           0))
           (length (last-component-start path)))
      ;; Strip trailing slashes from the prefix, but preserve the leading
      ;; root separator (prefix-len bytes).
      (loop while (and (< prefix-len length)
                       (path-separator-p (char path (1- length))))
            do (decf length))
      length)))

(defun dir-name (path)
  "The directory part of PATH, as gnulib's dir_name gives it; \".\" if it has
none."
  (with-cstrings (path)
    (let ((len (dir-len path)))
      (if (zerop len)
          "."
          (subseq path 0 len)))))

(defun %bytes-read (octets count)
  (byte-string octets 0 count))

(defun readlink-string (path &key (size 256) (decode #'%bytes-read))
  "The target of the symbolic link PATH.  SIZE is the first guess at its
length, and DECODE turns the bytes read and their count into the string.
Returns (VALUES TARGET NIL), or (VALUES NIL ERRNO)."
  (declare (type string path)
           (type (integer 1 #.(ash 1 40)) size)
           (type function decode))
  ;; The count and errno come back boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop
    (let ((buffer (make-array size :element-type '(unsigned-byte 8))))
      (sb-sys:with-pinned-objects (buffer)
        (let ((count (%readlink path (sb-sys:vector-sap buffer) size)))
          (cond ((minusp count) (return (values nil (errno))))
                ((< count size)
                 (return (values (funcall decode buffer count) nil)))))))
    ;; It may have been cut short, so try with more room.
    (setf size (* 2 size))))

(declaim (ftype (function (string list &key (:key function)
                                            (:fail (or null function))
                                            (:equiv (or null function))
                                            (:diag-arg (or null string)))
                          (values t &optional))
                match-long-option)
         (ftype (function (string list &key (:key function)
                                            (:has-arg (or null function))
                                            (:fail (or null function))
                                            (:equiv (or null function)))
                          (values t (or null cstring) &optional))
                match-long-option-arg))

(defun prefix-matches (name entries &optional (key #'car))
  "Return the entry of ENTRIES called NAME, if there is one, and else those
whose names start with NAME, in order.  KEY gives an entry's name."
  (declare (type string name)
           (type list entries))
  ;; KEY is dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (name)
    (let ((matches '()))
      (dolist (entry entries (values nil (nreverse matches)))
        (let ((full (cstr (funcall key entry))))
          (when (and (<= (length name) (length full))
                     (string= name full :end2 (length name)))
            (when (= (length name) (length full))
              (return (values entry nil)))
            (push entry matches)))))))

(defun argmatch (string entries &key (key #'car) (value #'cdr))
  "What STRING, a name of one of ENTRIES or an abbreviation of it, stands for,
as gnulib's argmatch has it.  KEY and VALUE give an entry's name and meaning;
names that mean the same do not make an abbreviation ambiguous.  Returns
(VALUES MEANING NIL), or (VALUES NIL :INVALID) or (VALUES NIL :AMBIGUOUS)."
  ;; KEY and VALUE are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (exact matches) (prefix-matches string entries key)
    (cond (exact (values (funcall value exact) nil))
          ((null matches) (values nil :invalid))
          ((every (lambda (m)
                    (equal (funcall value m) (funcall value (first matches))))
                  (rest matches))
           (values (funcall value (first matches)) nil))
          (t (values nil :ambiguous)))))

(defun match-long-option (name options &key (key #'first) fail equiv diag-arg)
  "Resolve possibly-abbreviated long option NAME against OPTIONS.
KEY maps each entry to its option name string. Returns the matched entry, or
NIL when FAIL is NIL and no unique match exists. When FAIL is non-NIL, calls it
with glibc getopt_long-compatible format string and arguments."
  ;; Option tables, callbacks, and error format arguments are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (name)
    (multiple-value-bind (exact matches) (prefix-matches name options key)
      (or exact
          (cond
            ((null matches)
             (when fail
               (if diag-arg
                   (funcall fail "unrecognized option '~a'" diag-arg)
                   (funcall fail "unrecognized option '--~a'" name)))
             nil)
            ((and (cdr matches)
                  (or (null equiv)
                      (notevery (lambda (m) (funcall equiv (first matches) m))
                                (cdr matches))))
             (when fail
               (if diag-arg
                   (funcall fail
                            "option '~a' is ambiguous; ~
                             possibilities:~{ '--~a'~}"
                            diag-arg (mapcar key matches))
                   (funcall fail
                            "option '--~a' is ambiguous; ~
                             possibilities:~{ '--~a'~}"
                            name (mapcar key matches))))
             nil)
            (t (first matches)))))))

(defun match-long-option-arg (name options &key (key #'first)
                                              (has-arg #'second)
                                              fail equiv)
  "Match long option \"NAME\" or \"NAME=VAL\" against OPTIONS.
HAS-ARG maps an entry to non-NIL when it accepts an argument, or NIL when no
option accepts one. Returns (VALUES ENTRY INLINE-VAL)."
  ;; Option tables and callbacks are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (name)
    (let* ((eq-pos (position #\= name))
           (opt-name (if eq-pos (subseq name 0 eq-pos) name))
           (val (when eq-pos (subseq name (1+ eq-pos))))
           (entry (match-long-option opt-name options
                                     :key key :fail fail :equiv equiv)))
      (unless entry
        (return-from match-long-option-arg (values nil nil)))
      (when (and eq-pos (or (null has-arg) (not (funcall has-arg entry))))
        (when fail
          (funcall fail "option '--~a' doesn't allow an argument"
                   (funcall key entry)))
        (return-from match-long-option-arg (values nil nil)))
      (values entry val))))

(defun write-try-help (&optional (help-name *invocation-name*)
                       (stream *error-output*))
  "Point to --help of HELP-NAME on STREAM, as GNU does after a usage error."
  ;; The stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (format stream "Try '~a --help' for more information.~%" help-name)
  (finish-output stream))

(defun try-help-and-exit (code)
  "Point to --help and exit with CODE, after a diagnostic already written."
  (write-try-help)
  (sb-ext:exit :code code :abort t))

(declaim (ftype (function (string string (signed-byte 32) string &rest t) nil)
                usage-fail))
(defun usage-fail (prefix help-name exit-code control &rest args)
  "Write GNU usage diagnostic `PREFIX: ...' plus `Try 'HELP-NAME --help' ...'
to *ERROR-OUTPUT*, flush, and exit via SB-EXT:EXIT with EXIT-CODE."
  ;; Format strings and rest args are dynamic at CLI error exit.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when *signal-usage-errors*
    (error 'usage-error :message (apply #'format nil control args)))
  (let ((err *error-output*))
    (format err "~a: " prefix)
    (apply #'format err control args)
    (terpri err)
    (write-try-help help-name err)
    (sb-ext:exit :code exit-code :abort t)))

(defun usage-failure (control &rest args)
  "Print a GNU usage diagnostic and try-help line, then exit with
*USAGE-EXIT-CODE*."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (apply #'usage-fail
         (or *usage-prefix* *invocation-name*)
         (or *usage-help-name* *invocation-name*)
         *usage-exit-code*
         control args))

(defun program-usage-failure (control &rest args)
  "Report a usage error of the program's own and exit.

The diagnostic names the program without its directory, and the --help hint
names it as typed, as GNU's error() and usage() do."
  ;; Format strings and rest args are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (apply #'usage-fail *program-name* *invocation-name* *usage-exit-code*
         control args))

;;; The scanner behind PARSE-GNU-ARGS

;; Option tables, callbacks, and operand strings are dynamic.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (gnu-scan (:copier nil))
    "The settings and the progress of one scan of a command line."
    (short "" :type cstring)
    (short-start 0 :type fixnum)
    long equiv diag-long-arg-p before-arg on-invalid-short on-option
    (fail nil :type (or null function))
    (scan-all nil :type boolean)
    (args nil :type list)               ; still to be looked at
    (operands nil :type list)           ; found so far, newest first
    splice))

(defun %scan-fail (scan control &rest args)
  "Report a usage error through SCAN's failure function."
  (declare (type gnu-scan scan))
  ;; Format strings and rest args are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (apply (the function (gnu-scan-fail scan)) control args))

(defun %scan-option (scan key value name)
  "Hand the option KEY with VALUE and NAME to SCAN's callback."
  (declare (type gnu-scan scan))
  ;; The callback is dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((on-option (gnu-scan-on-option scan)))
    (when on-option
      (funcall on-option key value name (gnu-scan-splice scan)))))

(defun %long-option-value (scan entry mode inline-value)
  "Return the argument of the long option ENTRY.

MODE         says whether it takes one.
INLINE-VALUE is what followed an = sign, or NIL."
  (declare (type gnu-scan scan))
  ;; Option entries are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((and inline-value (null mode))
     (%scan-fail scan "option '--~a' doesn't allow an argument" (first entry))
     nil)
    ((and (null inline-value) (or (eq mode :required) (eq mode t)))
     (cond ((gnu-scan-args scan) (cstr (pop (gnu-scan-args scan))))
           (t (%scan-fail scan "option '--~a' requires an argument"
                          (first entry))
              nil)))
    (t inline-value)))

(defun %scan-long (scan arg)
  "Scan the long option ARG."
  (declare (type gnu-scan scan)
           (type cstring arg))
  ;; Option tables are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((equals (position #\= arg))
         (long (gnu-scan-long scan))
         (entry (match-long-option
                 (subseq arg 2 equals)
                 (if (functionp long) (funcall long) long)
                 :equiv (gnu-scan-equiv scan)
                 :diag-arg (when (gnu-scan-diag-long-arg-p scan) arg)
                 :fail (gnu-scan-fail scan))))
    ;; The failure function may return.
    (unless entry
      (return-from %scan-long nil))
    ;; Entries are (NAME KEY) or (NAME ARG-MODE KEY).
    (let* ((has-mode (cddr entry))
           (key (if has-mode (third entry) (second entry)))
           (value (%long-option-value
                   scan entry (when has-mode (second entry))
                   (and equals (subseq arg (1+ equals))))))
      (%scan-option scan key value (first entry)))))

(defun %short-position (scan char)
  "Return where the short option CHAR is in SCAN's optstring, or NIL."
  (declare (type gnu-scan scan)
           (type character char))
  (and (char/= char #\:)
       (position char (gnu-scan-short scan)
                 :start (gnu-scan-short-start scan))))

(declaim (inline %colon-at-p))
(defun %colon-at-p (string index)
  "Return true if STRING has a colon at INDEX."
  (declare (type cstring string)
           (type fixnum index))
  (and (< index (length string))
       (char= (char string index) #\:)))

(defun %short-value (scan arg i position)
  "Return the argument of the short option at I of ARG.

POSITION is where the option is in SCAN's optstring."
  (declare (type gnu-scan scan)
           (type cstring arg)
           (type fixnum i)
           (type fixnum position))
  ;; Option strings are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((attached (when (< (1+ i) (length arg))
                    (subseq arg (1+ i)))))
    (cond
      ;; A double colon marks an argument that must be attached.
      ((%colon-at-p (gnu-scan-short scan) (+ position 2)) attached)
      (attached attached)
      ((gnu-scan-args scan) (cstr (pop (gnu-scan-args scan))))
      (t (%scan-fail scan "option requires an argument -- '~c'" (char arg i))
         nil))))

(defun %scan-cluster (scan arg)
  "Scan the bundle of short options ARG."
  (declare (type gnu-scan scan)
           (type cstring arg))
  ;; The failure functions are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for i of-type fixnum from 1 below (length arg)
        for char = (char arg i)
        for position = (%short-position scan char)
        do (cond
             ((null position)
              (let ((invalid (gnu-scan-on-invalid-short scan)))
                (if invalid
                    (funcall invalid char)
                    (%scan-fail scan "invalid option -- '~c'" char))))
             ((%colon-at-p (gnu-scan-short scan) (1+ position))
              (let ((value (%short-value scan arg i position)))
                ;; None for a required argument means the scan failed.
                (when (or value
                          (%colon-at-p (gnu-scan-short scan) (+ position 2)))
                  (%scan-option scan char value char)))
              (return))
             (t (%scan-option scan char nil char)))))

(defun %scan-argument (scan arg)
  "Deal with ARG, the next argument; return :STOP to end option scanning."
  (declare (type gnu-scan scan)
           (type cstring arg))
  ;; The BEFORE-ARG callback is dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((before (gnu-scan-before-arg scan))
         (verdict (when before (funcall before arg))))
    (cond
      ((eq verdict :stop) :stop)
      (t
       (pop (gnu-scan-args scan))
       (cond
         ((eq verdict :consumed) nil)
         ((string= arg "--") :stop)
         ((or (< (length arg) 2) (char/= (char arg 0) #\-))
          (push arg (gnu-scan-operands scan))
          (unless (gnu-scan-scan-all scan)
            :stop))
         ((char= (char arg 1) #\-)
          (%scan-long scan arg)
          nil)
         (t
          (%scan-cluster scan arg)
          nil))))))

(defun %default-fail (prefix help-name exit-code)
  "Return the failure function PARSE-GNU-ARGS uses when given none."
  ;; Format strings and rest args are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (lambda (control &rest args)
    (apply #'usage-fail prefix help-name exit-code control args)))

(declaim (ftype (function (list &key (:long (or list function))
                                     (:short string)
                                     (:stop-at-operand t)
                                     (:equiv (or null function))
                                     (:diag-long-arg-p t)
                                     (:before-arg (or null function))
                                     (:on-invalid-short (or null function))
                                     (:fail (or null function))
                                     (:prefix string)
                                     (:help-name string)
                                     (:exit-code (signed-byte 32))
                                     (:on-option (or null function)))
                          (values list &optional))
                parse-gnu-args))

(defun parse-gnu-args (args &key long (short "") stop-at-operand equiv
                                 diag-long-arg-p before-arg on-invalid-short
                                 fail (prefix "consutils") (help-name prefix)
                                 (exit-code 1) on-option)
  "Scan ARGS with GNU getopt_long semantics and return the operand list.
SHORT is a getopt optstring (leading '+' stops scanning at first operand; ':'
denotes a required argument; '::' denotes an optional attached argument).
LONG is a list (or 0-arg thunk returning a list) of 2-element (NAME KEY) or
3-element (NAME ARG-MODE KEY) option entries.
BEFORE-ARG, when given, is called on each raw argument token and may return
:STOP (halt option scanning keeping the token) or :CONSUMED (skip to next)."
  ;; Option tables, callbacks, and operand/error strings are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((short (cstr short))
         (plus-p (and (plusp (length short)) (char= (char short 0) #\+)))
         (scan (make-gnu-scan
                :short short
                :short-start (if plus-p 1 0)
                :long long
                :equiv equiv
                :diag-long-arg-p diag-long-arg-p
                :before-arg before-arg
                :on-invalid-short on-invalid-short
                :on-option on-option
                :fail (or fail (%default-fail prefix help-name exit-code))
                :scan-all (and (not stop-at-operand)
                               (not plus-p)
                               (null (sb-ext:posix-getenv "POSIXLY_CORRECT")))
                :args args)))
    (setf (gnu-scan-splice scan)
          (lambda (extra)
            (setf (gnu-scan-args scan) (append extra (gnu-scan-args scan)))))
    (loop while (gnu-scan-args scan)
          do (when (eq (%scan-argument scan
                                       (cstr (first (gnu-scan-args scan))))
                       :stop)
               (return)))
    (revappend (gnu-scan-operands scan) (gnu-scan-args scan))))

(defmacro with-cli-args ((args &key long short stop-at-operand equiv
                                    diag-long-arg-p before-arg on-invalid-short
                                    fail prefix help-name exit-code
                                    key value opt-name splice)
                         &body clauses)
  "Scan ARGS via PARSE-GNU-ARGS, dispatching option keys with CASE over
CLAUSES, and return the resulting operand list. Optional KEY, VALUE, OPT-NAME,
and SPLICE names are bound in CLAUSES to the option key, argument, matched
option name/char, and a 1-arg helper that prepends extra tokens ahead of
remaining ARGS."
  (let ((key-var (or key (gensym "KEY-")))
        (val-var (or value (gensym "VAL-")))
        (opt-var (or opt-name (gensym "OPT-")))
        (splice-var (or splice (gensym "SPLICE-")))
        (handler (gensym "ON-OPT-")))
    `(flet ((,handler (,key-var ,val-var ,opt-var ,splice-var)
              (declare (ignorable ,val-var ,opt-var ,splice-var))
              (case ,key-var
                ,@clauses)))
       (declare (dynamic-extent #',handler))
       (parse-gnu-args ,args
                       :long ,long
                       ,@(when short `(:short ,short))
                       ,@(when stop-at-operand
                           `(:stop-at-operand ,stop-at-operand))
                       ,@(when equiv `(:equiv ,equiv))
                       ,@(when diag-long-arg-p
                           `(:diag-long-arg-p ,diag-long-arg-p))
                       ,@(when before-arg `(:before-arg ,before-arg))
                       ,@(when on-invalid-short
                           `(:on-invalid-short ,on-invalid-short))
                       ,@(when fail `(:fail ,fail))
                       ,@(when prefix `(:prefix ,prefix))
                       ,@(when help-name `(:help-name ,help-name))
                       ,@(when exit-code `(:exit-code ,exit-code))
                       :on-option #',handler))))

(defparameter *standard-long-options*
  '(("help" :help)
    ("version" :version)))

(declaim (ftype (function (list &optional function) (values list symbol))
                parse-standard-args))
(defun parse-standard-args (args &optional (fail #'usage-failure))
  "Operands in ARGS, and :HELP or :VERSION when that option is given, for a
program that takes no other options.  FAIL reports a bad option."
  ;; The option keys and operands are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((operands (with-cli-args (args :long *standard-long-options*
                                       :diag-long-arg-p t
                                       :fail fail
                                       :key key)
                    ((:help :version)
                     (return-from parse-standard-args (values nil key))))))
    (values operands nil)))

(declaim (inline c-escape-byte)
         (ftype (function (character)
                          (values (or null (unsigned-byte 8)) &optional))
                c-escape-byte))

(defun c-escape-byte (ch)
  "Byte value for a single-character C backslash escape CH, or NIL."
  (declare (type character ch))
  (case ch
    (#\a 7)
    (#\b 8)
    (#\e 27)
    (#\f 12)
    (#\n 10)
    (#\r 13)
    (#\t 9)
    (#\v 11)
    (#\\ #.(char-code #\\))
    (#\" #.(char-code #\"))))

(declaim (type (or null stream) *out-stream*))
(defvar *out-stream* nil)

(deftype out-buffer () '(and (vector (unsigned-byte 8)) (not simple-array)))

(declaim (type out-buffer *out*))
(defvar *out*
  (make-array 8192 :element-type '(unsigned-byte 8) :adjustable t
              :fill-pointer 0))

(defvar *exit-on-error* t)

(define-condition exit-error (error)
  ((code :initarg :code :reader exit-error-code :initform 1))
  (:report (lambda (c s) (format s "Exit with status ~d" (exit-error-code c)))))

(defun maybe-exit (code)
  "Exit the process with CODE when *EXIT-ON-ERROR* is true; otherwise signal
EXIT-ERROR."
  (if *exit-on-error*
      (sb-ext:exit :code code :abort t)
      (error 'exit-error :code code)))

(declaim (ftype (function (string) (values (simple-array (unsigned-byte 8) (*))
                                           &optional))
                string-bytes)
         (ftype (function (errno string) (values (or null errno) &optional))
                write-string-fd)
         (ftype (function (string &rest t) (values (or null errno) &optional))
                diag)
         (ftype (function ((or null errno) string &rest t)
                          (values (or null errno) &optional))
                diag-errno)
         (ftype (function (errno t &optional (integer 0 #.(ash 1 40))
                                 (or null (integer 0 #.(ash 1 40)))
                                 (or null stream))
                          (values (or null errno) &optional))
                write-all)
         (ftype (function (errno (simple-array (unsigned-byte 8) (*)) &optional
                                 (or null stream))
                          (values (or null errno) &optional))
                write-octets)
         (ftype (function ((unsigned-byte 8)) (values t &optional))
                out-byte)
         (ftype (function ((simple-array (unsigned-byte 8) (*))
                           &key (:start fixnum) (:end (or null fixnum)))
                          (values null &optional))
                out-octets)
         (ftype (function (string) (values null &optional)) out-string)
         (ftype (function (string) (values null &optional)) out)
         (ftype (function (&optional errno) (values (or null errno) &optional))
                flush-output-buffer))

(defun string-bytes (string)
  "Return the low 8 bits of each character code in STRING as a byte vector."
  (with-cstrings (string)
    (let* ((n (length string))
           (vec (make-array n :element-type '(unsigned-byte 8))))
      (dotimes (i n vec)
        (setf (aref vec i) (ldb (byte 8 0) (char-code (char string i))))))))

(defun %write-vector (fd octets start end)
  "Write the bytes of OCTETS from START to END to FD; NIL or an errno."
  (declare (type errno fd)
           (type (vector (unsigned-byte 8)) octets)
           (type (integer 0 #.(ash 1 40)) start end))
  ;; A vector with a fill pointer is written from the one it is made of.
  (sb-kernel:with-array-data ((bytes octets) (from start) (to end))
    (declare (type (simple-array (unsigned-byte 8) (*)) bytes))
    (sb-sys:with-pinned-objects (bytes)
      (let ((sap (sb-sys:vector-sap bytes))
            (done from))
        (declare (type (integer 0 #.(ash 1 41)) done))
        (loop while (< done to)
              do (let ((w (the fixnum (%write fd (sb-sys:sap+ sap done)
                                              (- to done)))))
                   (cond ((> w 0) (incf done (the (integer 1 #.(ash 1 40)) w)))
                         ((= w 0) (return-from %write-vector sb-posix:enospc))
                         ((= (errno) sb-posix:eintr))
                         (t (return-from %write-vector (errno))))))
        nil))))

(defun write-all (fd data &optional (start 0) end out-stream)
  "Write DATA[START..END) to OUT-STREAM (or *OUT-STREAM* when FD=1), else FD
via write(2). DATA may be an octet vector or a string (encoded as UTF-8 bytes).
Retries EINTR and returns NIL on success or an errno."
  (declare (type errno fd)
           (type (integer 0 #.(ash 1 40)) start)
           (type (or null (integer 0 #.(ash 1 40))) end)
           (type (or null stream) out-stream))
  ;; A character stream is fed from a vector that may have a fill pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((octets (etypecase data
                   (string (to-octets data))
                   ((vector (unsigned-byte 8)) data)))
         (end (or end (length octets)))
         (stream (or out-stream (and (= fd 1) *out-stream*))))
    (declare (type (vector (unsigned-byte 8)) octets)
             (type (integer 0 #.(ash 1 40)) end)
             (type (or null stream) stream))
    (cond ((null stream) (%write-vector fd octets start end))
          ((subtypep (stream-element-type stream) 'character)
           (let* ((ef (when (typep stream 'file-stream)
                        (stream-external-format stream)))
                  (base-ef (if (consp ef) (first ef) ef)))
             (cond
               ((eq base-ef :latin-1)
                (loop for i of-type fixnum from start below end
                      do (write-char (code-char (aref octets i)) stream)))
               ((and (stringp data) (zerop start) (= end (length octets)))
                (write-string data stream))
               (t
                (handler-case
                    (write-string
                     (sb-ext:octets-to-string octets :start start :end end
                                                     :external-format :utf-8)
                     stream)
                  (error ()
                    (loop for i of-type fixnum from start below end
                          do (write-char (code-char (aref octets i))
                                         stream)))))))
           nil)
          (t (write-sequence octets stream :start start :end end)
             nil))))

(defun write-octets (fd octets &optional out-stream)
  "Write all of OCTETS to OUT-STREAM when non-NIL, else to FD via POSIX
write(2). Retries EINTR and returns NIL on success or an errno."
  (declare (type errno fd)
           (type (simple-array (unsigned-byte 8) (*)) octets)
           (type (or null stream) out-stream))
  (write-all fd octets 0 nil out-stream))

(declaim (inline %out-data %out-room out-byte out-octets))
(defun %out-data (buffer)
  "Return the simple vector that holds the bytes of the output BUFFER."
  (declare (type out-buffer buffer))
  ;; Storing into the adjustable vector itself goes through generic code.
  (the (simple-array (unsigned-byte 8) (*)) (sb-kernel:%array-data buffer)))

(defun %out-room (count)
  "Make room for COUNT more bytes in *OUT*, and count them as written.
Returns the vector to put them in and where."
  (declare (type (integer 0 #.(ash 1 40)) count))
  ;; The buffer is adjustable.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((buffer *out*)
         (fill (fill-pointer buffer))
         (new (+ fill count)))
    (when (> new (array-total-size buffer))
      (setf buffer (adjust-array buffer
                                 (max new (* 2 (array-total-size buffer)))
                                 :fill-pointer fill)
            *out* buffer))
    (setf (fill-pointer buffer) new)
    (values (%out-data buffer) fill)))

(defun out-byte (b)
  "Append byte B to *OUT*."
  (declare (type (unsigned-byte 8) b))
  (multiple-value-bind (data at) (%out-room 1)
    (setf (aref data at) b)))

(defun out-octets (octets &key (start 0) end)
  "Append OCTETS[START..END) to *OUT*."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type (or null fixnum) end))
  (let ((end (or end (length octets))))
    (multiple-value-bind (data at) (%out-room (- end start))
      (replace data octets :start1 at :start2 start :end2 end))
    nil))

(defun out-string (string)
  "Encode STRING as UTF-8 and append to *OUT*."
  (declare (type string string))
  (out-octets (to-octets string)))

(declaim (inline out))
(defun out (string)
  "Encode STRING as UTF-8 and append to *OUT*."
  (out-string string))

(defun out-repeat (byte count)
  "Append BYTE to *OUT* COUNT times."
  (declare (type (unsigned-byte 8) byte)
           (type (integer 0 #.(ash 1 40)) count))
  (multiple-value-bind (data at) (%out-room count)
    (fill data byte :start at :end (+ at count)))
  nil)

(defun flush-output-buffer (&optional (fd 1))
  "Write *OUT* to *OUT-STREAM* (when FD is 1) or FD, resetting *OUT*.
Returns NIL or an errno."
  (declare (type errno fd))
  (let* ((buf *out*)
         (n (length buf)))
    (when (zerop n)
      (return-from flush-output-buffer nil))
    ;; Emptied first, so that a failed write is not tried again.
    (setf (fill-pointer buf) 0)
    (write-all fd (%out-data buf) 0 n)))

(defun write-string-fd (fd string)
  "Write raw byte-string STRING to FD; returns NIL or errno."
  (declare (type errno fd))
  (write-all fd (string-bytes string)))

(defun diag-errno (errno control &rest args)
  "Write formatted diagnostic with optional strerror(ERRNO) suffix to stderr."
  (let ((msg (with-output-to-string (out)
               (write-string *program-name* out)
               (write-string ": " out)
               (apply #'format out control args)
               (when (and errno (not (zerop errno)))
                 (write-string ": " out)
                 (write-string (strerror errno) out))
               (write-char #\Newline out))))
    (write-all 2 (system-octets msg))))

(defun diag (control &rest args)
  "Write formatted diagnostic prefixed by *PROGRAM-NAME* to stderr."
  (apply #'diag-errno nil control args))

(defun integer-octets (n)
  "Return the integer N in decimal, as bytes."
  (declare (type integer n))
  ;; The integer is of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (string-bytes (write-to-string n :base 10 :radix nil)))

(defun out-quoted (octets style)
  "Append the bytes OCTETS to *OUT*, quoted in STYLE."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  ;; Quoting gives back a string of bytes of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (out-octets (string-bytes (quote-string octets style
                                          :escape-space nil))))

(defun out-name (name &optional style)
  "Append the name NAME to *OUT*, quoted in STYLE if there is one."
  (declare (type string name))
  ;; The name is of any kind, and quoting gives back a string of bytes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond (style (out-quoted (system-octets name) style))
        ;; ASCII needs no encoding, nor a vector of its own.
        ((every #'ascii-char-p name)
         (multiple-value-bind (data at) (%out-room (length name))
           (loop for c across name
                 for i fixnum from at
                 do (setf (aref data i) (char-code c)))))
        (t (out-octets (system-octets name)))))

(defun write-name-lines (names transform end style)
  "Write to standard output what TRANSFORM makes of each of NAMES, ended by
the byte END and quoted in STYLE if there is one; return the exit status."
  (declare (type list names)
           (type function transform)
           (type (unsigned-byte 8) end))
  ;; Names are strings of any length, and the errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((flush ()
           (let ((err (flush-output-buffer)))
             (when err
               (diag-errno err "write error")
               (return-from write-name-lines 1)))))
    (dolist (name names)
      (out-name (funcall transform name) style)
      (out-byte end)
      (when (>= (length *out*) 32768)
        (flush)))
    (flush)
    0))

(defun read-all-fd (fd)
  "Return all that can be read from FD, and NIL, or NIL and the errno."
  (declare (type (signed-byte 32) fd))
  ;; The buffer is read into through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (fill 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
             (type fixnum fill))
    (loop
      (when (= fill (length buffer))
        (setf buffer (replace (make-array (* 2 fill)
                                          :element-type '(unsigned-byte 8))
                              buffer)))
      (let ((n (sb-sys:with-pinned-objects (buffer)
                 (%read fd (sb-sys:sap+ (sb-sys:vector-sap buffer) fill)
                        (- (length buffer) fill)))))
        (cond ((plusp n) (incf fill n))
              ((zerop n) (return (values (sb-kernel:%shrink-vector buffer fill)
                                         nil)))
              ((/= (errno) sb-posix:eintr)
               (return (values nil (errno)))))))))

;; The leading members of struct passwd and struct group.
(sb-alien:define-alien-type nil
  (sb-alien:struct c-passwd
    (name sb-alien:c-string)
    (passwd sb-alien:c-string)
    (uid sb-alien:unsigned-int)
    (gid sb-alien:unsigned-int)
    (gecos sb-alien:c-string)
    (dir sb-alien:c-string)
    (shell sb-alien:c-string)))

(sb-alien:define-alien-type nil
  (sb-alien:struct c-group
    (name sb-alien:c-string)
    (passwd sb-alien:c-string)
    (gid sb-alien:unsigned-int)))

(defstruct (user-entry (:copier nil)
                       (:predicate nil))
  "An entry of the user database."
  (name nil :type (or null string))
  (uid 0 :type (unsigned-byte 32))
  (gid 0 :type (unsigned-byte 32))
  (gecos nil :type (or null string))
  (dir nil :type (or null string))
  (shell nil :type (or null string)))

(defstruct (group-entry (:copier nil)
                        (:predicate nil))
  "An entry of the group database."
  (name nil :type (or null string))
  (gid 0 :type (unsigned-byte 32)))

(declaim (inline %read-user-entry %read-group-entry))
(defun %read-user-entry (sap)
  "Return a USER-ENTRY of the struct passwd at SAP."
  (declare (type sb-sys:system-area-pointer sap))
  (let ((pw (sb-alien:sap-alien sap (* (sb-alien:struct c-passwd)))))
    (make-user-entry :name (sb-alien:slot pw 'name)
                     :uid (sb-alien:slot pw 'uid)
                     :gid (sb-alien:slot pw 'gid)
                     :gecos (sb-alien:slot pw 'gecos)
                     :dir (sb-alien:slot pw 'dir)
                     :shell (sb-alien:slot pw 'shell))))

(defun %read-group-entry (sap)
  "Return a GROUP-ENTRY of the struct group at SAP."
  (declare (type sb-sys:system-area-pointer sap))
  (let ((gr (sb-alien:sap-alien sap (* (sb-alien:struct c-group)))))
    (make-group-entry :name (sb-alien:slot gr 'name)
                      :gid (sb-alien:slot gr 'gid))))

(defun %lookup-errno ()
  "Return the errno of a failed database lookup, or NIL if none failed."
  (let ((err (errno)))
    (and (plusp err) (/= err sb-posix:enoent) err)))

(defun lookup-pwuid (uid)
  "Return (VALUES USER-ENTRY NIL) for UID, (VALUES NIL NIL) if absent, or
(VALUES NIL ERRNO)."
  (clear-errno)
  (let ((sap (%getpwuid uid)))
    (if (zerop (sb-sys:sap-int sap))
        (values nil (%lookup-errno))
        (values (%read-user-entry sap) nil))))

(defun lookup-pwnam (name)
  "Return (VALUES USER-ENTRY NIL) for NAME, (VALUES NIL NIL) if absent, or
(VALUES NIL ERRNO)."
  (with-cstrings (name)
    (when (zerop (length name))
      (return-from lookup-pwnam (values nil nil)))
    (clear-errno)
    (let ((sap (%getpwnam name)))
      (if (zerop (sb-sys:sap-int sap))
          (values nil (%lookup-errno))
          (values (%read-user-entry sap) nil)))))

(defun lookup-grgid (gid)
  "Return (VALUES GROUP-ENTRY NIL) for GID, (VALUES NIL NIL) if absent, or
(VALUES NIL ERRNO)."
  (clear-errno)
  (let ((sap (%getgrgid gid)))
    (if (zerop (sb-sys:sap-int sap))
        (values nil (%lookup-errno))
        (values (%read-group-entry sap) nil))))

(defun group-name (gid)
  "Return (VALUES NAME ERRNO) for the group GID, NAME being NIL if there is
none."
  (multiple-value-bind (group err) (lookup-grgid gid)
    (values (and group (group-entry-name group)) err)))

(defun lookup-grnam (name)
  "Return (VALUES GROUP-ENTRY NIL) for NAME, (VALUES NIL NIL) if absent, or
(VALUES NIL ERRNO)."
  (with-cstrings (name)
    (when (zerop (length name))
      (return-from lookup-grnam (values nil nil)))
    (clear-errno)
    (let ((sap (%getgrnam name)))
      (if (zerop (sb-sys:sap-int sap))
          (values nil (%lookup-errno))
          (values (%read-group-entry sap) nil)))))

(defun %dedupe-groups (raw)
  "Drop duplicates equal to (FIRST RAW) or adjacent identical GIDs (mgetgroups
rule)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when raw
    (let* ((first (first raw))
           (result (list first)))
      (dolist (next (rest raw) (nreverse result))
        (unless (or (= next first) (= next (first result)))
          (push next result))))))

(defun user-groups (name gid)
  "Return (VALUES GIDS NIL) via getgrouplist(NAME, GID), or (VALUES :ERROR
ERRNO)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with size = 10
        for gids = (make-array (max size 1) :element-type '(unsigned-byte 32))
        do (sb-alien:with-alien ((n sb-alien:int size))
             (clear-errno)
             (let ((r (sb-sys:with-pinned-objects (gids)
                        (%getgrouplist name gid (sb-sys:vector-sap gids)
                                       (sb-alien:addr n))))
                   (err (errno)))
               (cond ((>= r 0)
                      (return (values (%dedupe-groups
                                       (loop for i below n collect (aref gids i)))
                                      nil)))
                     ((and (<= n size) (not (zerop err)))
                      (return (values :error err)))
                     ((> size 1048576) (return (values :error err)))
                     ((<= n size) (setf size (* 2 size)))
                     (t (setf size n)))))))

(defun process-groups (egid)
  "Return (VALUES GIDS NIL) via mgetgroups(NULL, EGID), or (VALUES :ERROR
ERRNO)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (clear-errno)
  (let ((count (%getgroups 0 (sb-sys:int-sap 0))))
    (declare (type (signed-byte 32) count))
    (when (< count 0)
      (return-from process-groups (values :error (errno))))
    (let* ((gids (make-array (max count 1) :element-type '(unsigned-byte 32)))
           (ng (sb-sys:with-pinned-objects (gids)
                 (%getgroups count (sb-sys:vector-sap gids)))))
      (declare (type (signed-byte 32) ng))
      (when (< ng 0)
        (return-from process-groups (values :error (errno))))
      (let ((raw (cons egid (loop for i below ng collect (aref gids i)))))
        (values (%dedupe-groups raw) nil)))))

(declaim
 (ftype (function (string &key (:always t)) (values simple-string &optional))
        shell-quote))
(defun shell-quote (s &key always)
  "Quote S for shell output. Returns S unchanged if safe unless ALWAYS is true."
  (declare (type string s))
  (if always
      (quoteaf-arg s)
      (quotef-arg s)))

(declaim (ftype (function ((simple-array (unsigned-byte 8) (*))
                           &optional fixnum (or null fixnum))
                          (values simple-string &optional))
                byte-string))
(defun byte-string (octets &optional (start 0) end)
  "OCTETS[START..END) as a Latin-1 string (one character per byte < 256)."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start))
  ;; Start/end slice on Latin-1 octet vector.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:octets-to-string octets :external-format :latin-1
                                  :start start :end (or end (length octets))))

(declaim (inline sap-byte-string))
(defun sap-byte-string (sap)
  "NUL-terminated string at SAP as Latin-1, or NIL when SAP is null."
  (declare (type sb-sys:system-area-pointer sap))
  (sb-alien:cast (sb-alien:sap-alien sap (* sb-alien:char))
                 (sb-alien:c-string :external-format :latin-1)))

(defun locale-numeric ()
  "Return the decimal point, the thousands separator and the group sizes of the
locale.  The strings hold one byte of the locale's text in each character."
  ;; The locale data comes back through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lconv (%localeconv))
         (sizes (sb-sys:sap-ref-sap lconv 16)))
    (values (sap-byte-string (sb-sys:sap-ref-sap lconv 0))
            (sap-byte-string (sb-sys:sap-ref-sap lconv 8))
            ;; A 0 ends the list; CHAR_MAX means no further grouping.
            (loop for i from 0
                  for size = (sb-sys:sap-ref-8 sizes i)
                  until (zerop size)
                  collect size
                  until (>= size 127)))))

(defun decimal-point ()
  "The decimal point of the locale, one byte of its text in each character."
  ;; The locale data comes back through raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((point (sap-byte-string (sb-sys:sap-ref-sap (%localeconv) 0))))
    (if (and point (plusp (length point)))
        point
        ".")))

(defun cached-decimal-point (cache)
  "Return the decimal point of the locale.

CACHE is NIL, or a list whose first element holds it once it has been asked
for."
  (declare (type list cache))
  ;; The string is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if cache
      (or (car cache) (setf (car cache) (decimal-point)))
      (decimal-point)))

(defun group-digits (digits)
  "Return DIGITS with the locale's thousands separators put in."
  (declare (type string digits))
  ;; Lists of characters and group sizes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (point sep sizes) (locale-numeric)
    (declare (ignore point))
    (if (or (null sizes) (null sep) (zerop (length sep)))
        digits
        (loop with separator = (reverse (coerce sep 'list))
              with out = '()
              with size = (first sizes)
              with run = 0
              for i downfrom (1- (length digits)) to 0
              do (when (and (< size 127) (= run size))
                   (dolist (c separator)
                     (push c out))
                   (setf run 0
                         sizes (or (rest sizes) sizes)
                         size (first sizes)))
                 (push (char digits i) out)
                 (incf run)
              finally (return (coerce out 'string))))))

(defparameter *quoting-styles*
  '(("literal" . :literal)
    ("shell" . :shell)
    ("shell-always" . :shell-always)
    ("shell-escape" . :shell-escape)
    ("shell-escape-always" . :shell-escape-always)
    ("c" . :c)
    ("c-maybe" . :c-maybe)
    ("escape" . :escape)
    ("locale" . :locale)
    ("clocale" . :clocale))
  "quoting_style_args and quoting_style_vals of gnulib quotearg.c.")

(defun argmatch-message (problem value option names)
  "Return GNU's complaint that VALUE is no argument for OPTION.

PROBLEM is :INVALID or :AMBIGUOUS, as ARGMATCH returns it.  NAMES are what is
valid, each a name or a list of names that mean the same."
  ;; The values are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (format nil "~a argument ~a for '~a'~%Valid arguments are:~
               ~{~%  - ~{'~a'~^, ~}~}"
          (if (eq problem :ambiguous) "ambiguous" "invalid")
          (quote-arg value) option
          (mapcar (lambda (name) (if (listp name) name (list name)))
                  names)))

(defun match-quoting-style (string)
  "argmatch on *QUOTING-STYLES*: exact, else a unique prefix match.
Returns (VALUES STYLE NIL) or (VALUES NIL :INVALID/:AMBIGUOUS)."
  (argmatch string *quoting-styles*))

(defun %mb-length (octets i end utf8)
  "Length of the printable UTF-8 character at OCTETS[I..END), or NIL."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum i end))
  ;; Graphic check on decoded Unicode code point.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when utf8
    (let ((b (aref octets i)))
      (cond
        ((< b #xC2) nil)
        ((< b #xE0)
         (when (< (1+ i) end)
           (let ((b1 (aref octets (1+ i))))
             (when (= (logand b1 #xC0) #x80)
               (let ((cp (logior (ash (logand b #x1F) 6) (logand b1 #x3F))))
                 (declare (type fixnum cp))
                 (when (graphic-char-p (code-char cp)) 2))))))
        ((< b #xF0)
         (when (< (+ i 2) end)
           (let ((b1 (aref octets (1+ i)))
                 (b2 (aref octets (+ i 2))))
             (when (and (= (logand b1 #xC0) #x80)
                        (= (logand b2 #xC0) #x80)
                        (not (and (= b #xE0) (< b1 #xA0)))
                        (not (and (= b #xED) (>= b1 #xA0))))
               (let ((cp (logior (ash (logand b #x0F) 12)
                                 (ash (logand b1 #x3F) 6)
                                 (logand b2 #x3F))))
                 (declare (type fixnum cp))
                 (when (graphic-char-p (code-char cp)) 3))))))
        ((< b #xF5)
         (when (< (+ i 3) end)
           (let ((b1 (aref octets (1+ i)))
                 (b2 (aref octets (+ i 2)))
                 (b3 (aref octets (+ i 3))))
             (when (and (= (logand b1 #xC0) #x80)
                        (= (logand b2 #xC0) #x80)
                        (= (logand b3 #xC0) #x80)
                        (not (and (= b #xF0) (< b1 #x90)))
                        (not (and (= b #xF4) (>= b1 #x90))))
               (let ((cp (logior (ash (logand b #x07) 18)
                                 (ash (logand b1 #x3F) 12)
                                 (ash (logand b2 #x3F) 6)
                                 (logand b3 #x3F))))
                 (declare (type fixnum cp))
                 (when (graphic-char-p (code-char cp)) 4))))))))))

(defun %escape-byte (b out)
  "Write the C backslash escape (or 3-digit octal) for byte B to OUT."
  (declare (type (unsigned-byte 8) b)
           (type stream out))
  ;; Format stream dispatch on dynamic stream.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case b
    (7  (write-string "\\a" out))
    (8  (write-string "\\b" out))
    (12 (write-string "\\f" out))
    (10 (write-string "\\n" out))
    (13 (write-string "\\r" out))
    (9  (write-string "\\t" out))
    (11 (write-string "\\v" out))
    (t  (format out "\\~3,'0o" b))))

(declaim (ftype (function ((or string (vector (unsigned-byte 8))))
                          (values simple-string &optional))
                quote-arg))
(defun quote-arg (arg)
  "gnulib's quote() in the C locale: single quotes with C backslash escapes."
  ;; A string of any kind, or its bytes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((octets (%source->octets arg))
         (quoted (with-output-to-string (out)
                   (%c-like octets out :locale "'" "'" 0 (length octets)))))
    (declare (type (simple-array (unsigned-byte 8) (*)) octets))
    (%finish-quoted-string quoted arg)))

(defun %quote-at-p (octets i end quote)
  "True if the bytes of QUOTE start at OCTETS[I], before END."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum i end)
           (type cstring quote))
  (let ((n (length quote)))
    (and (plusp n)
         (<= n (- end i))
         (loop for k of-type fixnum below n
               always (= (aref octets (+ i k)) (char-code (char quote k)))))))

(declaim (inline %write-bytes))
(defun %write-bytes (octets start end out)
  "Write to OUT the bytes of OCTETS from START to END, one character each."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type fixnum end)
           (type stream out))
  ;; Dynamic string-output stream writes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for i of-type fixnum from start below end
        do (write-char (code-char (aref octets i)) out)))

(defun %write-c-byte (b out style escape-space)
  "Write byte B to OUT as STYLE does; return true if that calls for quotes."
  (declare (type (unsigned-byte 8) b)
           (type stream out))
  ;; Dynamic string-output stream writes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((= b 92)
     (write-string "\\\\" out)
     ;; c-maybe does not add quotes for a backslash alone.
     (not (eq style :c-maybe)))
    ((and escape-space (eq style :escape) (= b 32))
     (write-string "\\ " out)
     t)
    ((or (< b 32) (>= b 127))
     (%escape-byte b out)
     t)
    (t
     (write-char (code-char b) out)
     nil)))

(defun %c-like
    (octets out style left right start end &optional (escape-space t))
  "c, c-maybe, escape, locale and clocale: backslash escapes inside LEFT and
RIGHT.  Returns true if the quotes are needed."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type fixnum end))
  ;; Dynamic string-output stream writes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((right (and right (cstr right)))
        (utf8 (utf8-locale-p))
        (escaped nil))
    (declare (type (or null cstring) right))
    (write-string (cstr left) out)
    (loop with i of-type fixnum = start
          while (< i end)
          do (let* ((b (aref octets i))
                    (mb (and (>= b 128) (%mb-length octets i end utf8))))
               (cond
                 ((and right (%quote-at-p octets i end right))
                  (write-char #\\ out)
                  (write-string right out)
                  (setf escaped t)
                  (incf i (length right)))
                 (mb
                  (%write-bytes octets i (+ i (the fixnum mb)) out)
                  (incf i (the fixnum mb)))
                 (t
                  (when (%write-c-byte b out style escape-space)
                    (setf escaped t))
                  (incf i)))))
    (when right
      (write-string right out))
    escaped))

(defparameter +shell-special-bytes+
  #.(conslib.common::%ascii-set "!\"$&'()*;<=>?[\\^`|"))

(defparameter +utf8-lquote+
  #.(map 'string #'code-char '(#xE2 #x80 #x98)))

(defparameter +utf8-rquote+
  #.(map 'string #'code-char '(#xE2 #x80 #x99)))

(declaim (inline %dq-safe-byte-p))
(defun %dq-safe-byte-p (b first)
  "True if byte B lets a name holding ' be put in double quotes.  FIRST says
   that B starts the name."
  (declare (type (unsigned-byte 8) b))
  (case b
    ;; space % ' + , - . / : @ ] _
    ((32 37 39 43 44 45 46 47 58 64 93 95) t)
    ;; # ~
    ((35 126) first)
    (t (alphanumeric-char-p (code-char b) :ascii))))

(declaim (inline %shell-special-byte-p))
(defun %shell-special-byte-p (b)
  (declare (type (unsigned-byte 8) b))
  (or (whitespace-char-p (code-char b) :ascii)
      (%ascii-member-p b +shell-special-bytes+)))

(defun %scan-shell-name (octets start end escape utf8 colon)
  "Look at the bytes of OCTETS from START to END, to be quoted for a shell.

ESCAPE says that the style escapes control bytes, UTF8 that the locale is
UTF-8, and COLON that a colon is special.  Returns whether there is a byte special to the shell, a control byte to
escape, a single quote, and a byte unsafe between double quotes."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type fixnum end))
  ;; Locale lookups are dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with special = nil
        with control = nil
        with quote = nil
        with unsafe = nil
        with i of-type fixnum = start
        while (< i end)
        do (let* ((b (aref octets i))
                  (mb (and (>= b 128) (%mb-length octets i end utf8))))
             (cond
               (mb (incf i (the fixnum mb)))
               (t
                (when (and escape (or (< b 32) (>= b 127)))
                  (setf control t))
                (when (or (%shell-special-byte-p b) (and colon (= b 58)))
                  (setf special t))
                (when (= b 39)
                  (setf quote t))
                (unless (%dq-safe-byte-p b (= i start))
                  (setf unsafe t))
                (incf i))))
        finally (return (values special control quote unsafe))))

(defun %write-single-quoted (octets start end out)
  "Write the bytes of OCTETS from START to END to OUT in single quotes."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type fixnum end)
           (type stream out))
  ;; Dynamic string-output stream writes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (write-char #\' out)
  (loop for i of-type fixnum from start below end
        for b = (aref octets i)
        do (if (= b 39)
               (write-string "'\\''" out)
               (write-char (code-char b) out)))
  (write-char #\' out))

(declaim (inline %close-dollar))
(defun %close-dollar (dollar out)
  "If DOLLAR, go from a $'...' run on OUT back to plain quotes; return NIL."
  (declare (type stream out))
  ;; Dynamic string-output stream writes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when dollar
    (write-string "''" out))
  nil)

(defun %write-shell-byte (b dollar out)
  "Write byte B to OUT inside shell quotes.

DOLLAR says that a $'...' run is open; the new state is returned."
  (declare (type (unsigned-byte 8) b)
           (type stream out))
  ;; Dynamic string-output stream writes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((or (< b 32) (>= b 127))
     (unless dollar
       (write-string "'$'" out))
     (%escape-byte b out)
     t)
    ((= b 39)
     ;; Its first ' also closes a $'...' run.
     (write-string "'\\''" out)
     nil)
    (t
     (%close-dollar dollar out)
     (write-char (code-char b) out)
     nil)))

(defun %write-shell-escaped (octets start end utf8 out)
  "Write OCTETS from START to END to OUT, control bytes inside $'...'."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type fixnum end)
           (type stream out))
  ;; Dynamic string-output stream writes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (write-char #\' out)
  (loop with dollar = nil
        with i of-type fixnum = start
        while (< i end)
        do (let* ((b (aref octets i))
                  (mb (and (>= b 128) (%mb-length octets i end utf8))))
             (cond
               (mb
                (setf dollar (%close-dollar dollar out))
                (%write-bytes octets i (+ i (the fixnum mb)) out)
                (incf i (the fixnum mb)))
               (t
                (setf dollar (%write-shell-byte b dollar out))
                (incf i)))))
  (write-char #\' out))

(declaim (inline %leading-special-p))
(defun %leading-special-p (octets start end)
  "True if the name is empty, starts with ~ or #, or is one brace."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type fixnum end))
  (or (= start end)
      (let ((first (aref octets start)))
        (or (= first (char-code #\~))
            (= first (char-code #\#))
            ;; { and } are special only when they stand alone.
            (and (= end (1+ start))
                 (or (= first (char-code #\{)) (= first (char-code #\}))))))))

(defun %shell-quote-octets (octets style start end &key (locale t) colon)
  "shell, shell-always, shell-escape, shell-escape-always on OCTETS[START..END).
When LOCALE is NIL, forces C-locale behavior (no UTF-8 multibyte passthrough)."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start)
           (type fixnum end))
  ;; Builds strings from byte vectors of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((always (or (eq style :shell-always) (eq style :shell-escape-always)))
        (escape (or (eq style :shell-escape) (eq style :shell-escape-always)))
        (utf8 (and locale (utf8-locale-p))))
    (multiple-value-bind (special control quote unsafe)
        (%scan-shell-name octets start end escape utf8 colon)
      (cond
        (control
         (with-output-to-string (out)
           (%write-shell-escaped octets start end utf8 out)))
        ((not (or always special (%leading-special-p octets start end)))
         (byte-string octets start end))
        ((and quote (not unsafe))
         (concatenate 'string "\"" (byte-string octets start end) "\""))
        (t
         (with-output-to-string (out)
           (%write-single-quoted octets start end out)))))))

(declaim (ftype (function ((simple-array (unsigned-byte 8) (*)) t
                           &key (:start fixnum) (:end (or null fixnum))
                           (:locale t) (:escape-space t) (:colon t))
                          (values simple-string &optional))
                quote-string)
         (ftype (function ((or string (vector (unsigned-byte 8))))
                          (values simple-string &optional))
                quoteaf-arg quotef-arg))
(defun quote-string (octets style &key (start 0) end (locale t)
                                    (escape-space t) colon)
  "Return OCTETS[START..END) quoted in gnulib quoting STYLE as a string.
START is 0 and END is the length by default.  Pass :LOCALE NIL to force
C-locale behavior for shell styles, :ESCAPE-SPACE NIL to leave spaces bare in
the :ESCAPE style, and :COLON T to have the shell styles quote a name with a
colon."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start))
  (let ((end (or end (length octets))))
    (declare (type fixnum end))
    (ecase style
      (:literal (byte-string octets start end))
      ((:shell :shell-always :shell-escape :shell-escape-always)
       (%shell-quote-octets octets style start end :locale locale
                            :colon colon))
      (:c (with-output-to-string (out)
            (%c-like octets out style "\"" "\"" start end)))
      (:c-maybe
       (let* ((escaped nil)
              (quoted (with-output-to-string (out)
                        (setf escaped
                              (%c-like octets out style "\"" "\"" start end)))))
         (if escaped quoted (byte-string octets start end))))
      (:escape (with-output-to-string (out)
                 (%c-like octets out style "" nil start end escape-space)))
      (:locale (with-output-to-string (out)
                 (if (utf8-locale-p)
                     (%c-like octets out style +utf8-lquote+ +utf8-rquote+ start
                              end)
                     (%c-like octets out style "'" "'" start end))))
      (:clocale (with-output-to-string (out)
                  (if (utf8-locale-p)
                      (%c-like octets out style +utf8-lquote+ +utf8-rquote+
                               start end)
                      (%c-like octets out :c "\"" "\"" start end)))))))

(defun quoteaf-arg (string)
  "gnulib's quoteaf(): shell-escape-always quoting for a message."
  (%quoted-for-message string :shell-escape-always))

(defun quotef-arg (string)
  "gnulib's quotef(): shell-escape quoting, which also quotes a name with a
colon.  Plain names stay as they are."
  (%quoted-for-message string :shell-escape :colon t))

(defun format-entry (octets quote-style)
  "Return the environment entry OCTETS, NAME=value, as a byte string.

With a QUOTE-STYLE the name and the value are quoted separately, and an empty
value stays empty, as printenv and env list the environment."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  ;; Positions in vectors of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (null quote-style)
      (byte-string octets)
      (flet ((quoted (start end)
               (quote-string octets quote-style :start start :end end
                             :escape-space nil)))
        (let ((eq (position 61 octets))
              (len (length octets)))
          (if eq
              (concatenate 'string
                           (quoted 0 eq) "="
                           (if (< (1+ eq) len) (quoted (1+ eq) len) ""))
              (quoted 0 len))))))

(defconstant +lc-time-mask+ 4)
(defconstant +nl-locale-name-time+ #x2ffff)

(defun hard-locale-time-p ()
  "Return true if LC_TIME is a locale other than C and POSIX, as gnulib's
hard_locale says; C.UTF-8 is one."
  ;; The locale object and name are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((loc (%newlocale +lc-time-mask+ "" (sb-sys:int-sap 0)))
        (name nil))
    (unless (sb-sys:sap= loc (sb-sys:int-sap 0))
      (unwind-protect
           (setf name (%nl-langinfo-l +nl-locale-name-time+ loc))
        (%freelocale loc)))
    (not (or (null name)
             (string= name "")
             (string= name "C")
             (string= name "POSIX")))))

(defun format-local-time (seconds format)
  "Return the local time SECONDS after the Unix epoch as strftime writes it
with FORMAT, or SECONDS in decimal if there is no such calendar time."
  (declare (type (signed-byte 64) seconds)
           (type string format))
  ;; The result is a boxed string.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sentinel-fmt (concatenate 'string "x" format)))
    (sb-alien:with-alien ((time (array sb-alien:long 1))
                          ;; struct tm is 56 bytes.
                          (tm (array sb-alien:long 8))
                          (buffer (array sb-alien:unsigned-char 256)))
      (let ((time-sap (sb-alien:alien-sap time))
            (tm-sap (sb-alien:alien-sap tm))
            (buffer-sap (sb-alien:alien-sap buffer)))
        (setf (sb-alien:deref time 0) seconds)
        (%tzset)
        (when (zerop (sb-sys:sap-int (%localtime-r time-sap tm-sap)))
          (return-from format-local-time (format nil "~d" seconds)))
        (when (plusp (%strftime buffer-sap 256 sentinel-fmt tm-sap))
          (return-from format-local-time
            (sap-byte-string (sb-sys:sap+ buffer-sap 1))))
        (loop for cap of-type fixnum = 512 then (* cap 2)
              while (<= cap 65536)
              do (let ((heap (sb-alien:make-alien sb-alien:unsigned-char cap)))
                   (unwind-protect
                        (let ((hsap (sb-alien:alien-sap heap)))
                          (when (plusp (%strftime hsap cap sentinel-fmt tm-sap))
                            (return-from format-local-time
                              (sap-byte-string (sb-sys:sap+ hsap 1)))))
                     (sb-alien:free-alien heap))))
        ""))))

(defun stop-finalizer-thread ()
  "Leave the calling thread as the only one, by stopping SBCL's finalizer."
  ;; The thread is looked up as a boxed object.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  #+sb-thread
  (sb-int:with-system-mutex (sb-thread::*make-thread-lock*)
    (when sb-impl::*finalizer-thread*
      (sb-impl::finalizer-thread-stop))))

(defun fork-single-threaded ()
  "Fork, leaving the child with only the calling thread.  Returns what
sb-posix:fork does."
  ;; sb-posix returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; SB-POSIX:FORK stops the finalizer thread first and insists that there is
  ;; one, which there is not in a child made here.
  #+sb-thread
  (unless sb-impl::*finalizer-thread*
    (sb-impl::finalizer-thread-start))
  (let ((pid (sb-posix:fork)))
    ;; SBCL starts its finalizer thread again in the child.  A collection it
    ;; begins as the child calls exec leaves SIGUSR2, which stops threads for
    ;; GC, pending in the new program, which then dies of it.
    (when (zerop pid)
      (stop-finalizer-thread))
    pid))

(defconstant +sc-nprocessors-onln+ 84)

(declaim (ftype (function () (values (integer 1 1048576) &optional))
                online-processors))

(defun online-processors ()
  "Return the number of online processors, at least 1."
  (let ((n (%sysconf +sc-nprocessors-onln+)))
    (max 1 (min n 1048576))))

(defun %octal-digit-value (c)
  "Return 0..7 if C is an ASCII octal digit, else NIL."
  (declare (type character c))
  (let ((code (char-code c)))
    (when (<= #.(char-code #\0) code #.(char-code #\7))
      (- code #.(char-code #\0)))))

(defun unescape-mount (field)
  "Return FIELD of /proc/mounts with its octal escapes, such as \\040 for a
space, put back."
  (declare (type string field))
  ;; The result grows one character at a time.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (not (find #\\ field))
      field
      (coerce
       (with-output-to-string (out)
         (loop with i of-type fixnum = 0
               with len of-type fixnum = (length field)
               while (< i len)
               do (let ((code nil))
                    (when (and (char= (char field i) #\\)
                               (<= (+ i 4) len))
                      (let ((d0 (%octal-digit-value (char field (+ i 1))))
                            (d1 (%octal-digit-value (char field (+ i 2))))
                            (d2 (%octal-digit-value (char field (+ i 3)))))
                        (when (and d0 d1 d2)
                          (let ((val (+ (ash d0 6) (ash d1 3) d2)))
                            (when (<= val 255)
                              (setf code val))))))
                    (cond (code (write-char (code-char code) out)
                                (incf i 4))
                          (t (write-char (char field i) out)
                             (incf i))))))
       'simple-string)))

(defun parse-mount-line (line)
  "Return the device, directory and type of the /proc/mounts LINE, or NIL."
  (declare (type string line))
  ;; The fields are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((first (position #\Space line))
         (second (and first (position #\Space line :start (1+ first))))
         (third (and second
                     (or (position #\Space line :start (1+ second))
                         (length line)))))
    (when third
      (values (unescape-mount (subseq line 0 first))
              (unescape-mount (subseq line (1+ first) second))
              (subseq line (1+ second) third)))))

;;; File types and struct stat, as Linux has them

(defconstant +s-ifmt+ #xf000)
(defconstant +s-ififo+ #x1000)
(defconstant +s-ifchr+ #x2000)
(defconstant +s-ifdir+ #x4000)
(defconstant +s-ifblk+ #x6000)
(defconstant +s-ifreg+ #x8000)
(defconstant +s-iflnk+ #xa000)
(defconstant +s-ifsock+ #xc000)

;; x86-64 has a layout of its own; the others here have the generic one, where
;; only the mode and owners are elsewhere.
(defconstant +st-mode-offset+ #+x86-64 24 #-x86-64 16)
(defconstant +st-uid-offset+ #+x86-64 28 #-x86-64 24)
(defconstant +st-gid-offset+ #+x86-64 32 #-x86-64 28)

(declaim (inline st-dev st-ino st-mode st-uid st-gid st-size
                 st-atime-sec st-atime-nsec st-mtime-sec st-mtime-nsec))
;; 64-bit fields are boxed where these are not inlined.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defun st-dev (status)
    (declare (type sb-sys:system-area-pointer status))
    (sb-sys:sap-ref-64 status 0))
  (defun st-ino (status)
    (declare (type sb-sys:system-area-pointer status))
    (sb-sys:sap-ref-64 status 8)))

(defun st-mode (status)
  (declare (type sb-sys:system-area-pointer status))
  (sb-sys:sap-ref-32 status +st-mode-offset+))
(defun st-uid (status)
  (declare (type sb-sys:system-area-pointer status))
  (sb-sys:sap-ref-32 status +st-uid-offset+))
(defun st-gid (status)
  (declare (type sb-sys:system-area-pointer status))
  (sb-sys:sap-ref-32 status +st-gid-offset+))
;; 64-bit fields are boxed where these are not inlined.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defun st-size (status)
    (declare (type sb-sys:system-area-pointer status))
    (sb-sys:signed-sap-ref-64 status 48))
  (defun st-atime-sec (status)
    (declare (type sb-sys:system-area-pointer status))
    (sb-sys:signed-sap-ref-64 status 72))
  (defun st-atime-nsec (status)
    (declare (type sb-sys:system-area-pointer status))
    (sb-sys:signed-sap-ref-64 status 80))
  (defun st-mtime-sec (status)
    (declare (type sb-sys:system-area-pointer status))
    (sb-sys:signed-sap-ref-64 status 88))
  (defun st-mtime-nsec (status)
    (declare (type sb-sys:system-area-pointer status))
    (sb-sys:signed-sap-ref-64 status 96)))

(defmacro with-file-status ((status path &optional (follow-p t)) &body body)
  "Run BODY with STATUS pointing at the struct stat of the file PATH.

FOLLOW-P asks about what a symbolic link points to.  Returns what BODY does,
or NIL, leaving the errno, if there is no status."
  (let ((buffer (gensym "BUFFER-")))
    `(sb-alien:with-alien ((,buffer (array sb-alien:unsigned-char 256)))
       (let ((,status (sb-alien:alien-sap ,buffer)))
         (clear-errno)
         (when (zerop (if ,follow-p
                          (%stat ,path ,status)
                          (%lstat ,path ,status)))
           ,@body)))))

(defmacro with-fd-status ((status fd) &body body)
  "Run BODY with STATUS pointing at the struct stat of the open file FD.

Returns what BODY does, or NIL, leaving the errno, if there is no status."
  (let ((buffer (gensym "BUFFER-")))
    `(sb-alien:with-alien ((,buffer (array sb-alien:unsigned-char 256)))
       (let ((,status (sb-alien:alien-sap ,buffer)))
         (clear-errno)
         (when (zerop (%fstat ,fd ,status))
           ,@body)))))

;; The 64-bit slots are boxed when read through their accessors.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defstruct (file-status (:copier nil)
                        (:predicate nil))
  "The fields of struct stat that programs keep after the call."
  (dev 0 :type (unsigned-byte 64))
  (ino 0 :type (unsigned-byte 64))
  (mode 0 :type (unsigned-byte 32))
  (size 0 :type (signed-byte 64)))
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

(declaim (inline %read-file-status))
(defun %read-file-status (status)
  "Return a FILE-STATUS of the struct stat at STATUS."
  (declare (type sb-sys:system-area-pointer status)
           ;; The 64-bit fields are boxed into the structure.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (make-file-status :dev (st-dev status)
                    :ino (st-ino status)
                    :mode (st-mode status)
                    :size (st-size status)))

(defun fd-status (fd)
  "Return the FILE-STATUS of the open file FD, or NIL, leaving the errno."
  (with-fd-status (status fd)
    (%read-file-status status)))

(defun path-status (path)
  "Return the FILE-STATUS of the file PATH, or NIL, leaving the errno."
  (with-file-status (status path)
    (%read-file-status status)))

(defun fd-mode (fd)
  "Return the mode of the open file FD, or NIL, leaving the errno."
  (with-fd-status (status fd)
    (st-mode status)))

(declaim (inline mode-type-p))
(defun mode-type-p (mode type)
  "True if MODE, which may be NIL, is of a file of TYPE, an +S-IF...+ value."
  (declare (type (or null (unsigned-byte 32)) mode)
           (type fixnum type))
  (and mode (= (logand mode +s-ifmt+) type)))

(defun order-group-ids (rgid egid others)
  "Return RGID, EGID and those of OTHERS that are neither, as id and groups
list them."
  (declare (type list others))
  ;; Group ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((gids (if (/= egid rgid) (list egid rgid) (list rgid))))
    (dolist (g others)
      (when (and (/= g rgid) (/= g egid))
        (push g gids)))
    (nreverse gids)))

(defun listing-quoting-style (style fd)
  "Return how to quote the names written to FD, or NIL for as they are.

STYLE is the one asked for; without it a terminal gets the environment's."
  ;; The style is a keyword or NIL.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (null style) (= (%isatty fd) 1))
    (setf style (default-quoting-style)))
  (if (eq style :literal) nil style))

;;; common.cl ends here
