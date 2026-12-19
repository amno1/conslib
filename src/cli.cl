;;; cli.cl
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

;;; What only a command line program needs: the usage and help texts, the
;;; GNU option scanner, and DEFINE-MAIN.  The programs' APIs do not load this.

;;; Code:

(in-package #:conslib.common)

(declaim (optimize (speed 3) (safety 1)))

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

(defun print-version-info (program authors
                           &optional (stream *standard-output*)
                             (suite "CL consutils")
                             (origin "coreutils"))
  "Write PROGRAM's --version text to STREAM.  AUTHORS names who wrote the
original program, ORIGIN what that is a version of, and SUITE the collection
that PROGRAM belongs to."
  ;; The stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (format stream "~a (~a) ~a~%~a~%~
                  Original ~a version written by ~a.~%"
          program suite *version* *copyright-header* origin authors))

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

;;; cli.cl ends here
