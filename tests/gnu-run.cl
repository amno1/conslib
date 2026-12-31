;;; gnu-run.cl -- run a program and GNU's, and compare all they did.
;;;
;;; A test loads this file, sets *GNU*, *OURS* and *PROGRAM*, and binds *DIR*
;;; to a directory of its own around the cases.

(load (merge-pathnames "gnu-test.cl" *load-truename*))

(defpackage #:conslib.gnu-run
  (:use #:cl #:conslib.gnu-test)
  (:export
   #:*gnu* #:*ours* #:*program* #:*dir* #:*environment*
   #:path #:put #:random-bytes #:slurp #:run #:check #:label
   #:differences
   #:check-args #:check-file #:check-output #:check-piped #:check-slow))

(in-package #:conslib.gnu-run)

(defvar *gnu*)          ; the program to compare with
(defvar *ours*)         ; the program under test
(defvar *program*)      ; its name in diagnostics
(defvar *dir*)          ; the directory the test files are in

(defparameter *environment* (build-env))

;;; Input files

(defun path (name)
  "Return the full name of the file NAME in the test directory."
  (path-join *dir* name))

(defun random-bytes (n)
  "Return N bytes read from /dev/urandom."
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
    (let ((buffer (make-array n :element-type '(unsigned-byte 8))))
      (read-sequence buffer in)
      buffer)))

(defun put (name data)
  "Write DATA, a string or a byte vector, into the test file NAME."
  (write-bytes-file (path name) data))

;;; Running one program

(defun read-all (stream)
  "Return everything that is left in the character STREAM as a string."
  (with-output-to-string (out)
    (loop with buffer = (make-string 65536)
          for end = (read-sequence buffer stream)
          while (plusp end)
          do (write-string buffer out :end end))))

(defun slurp (name)
  "Return the contents of the test file NAME as a string."
  (bytes->latin1 (read-bytes-file (path name))))

(defun start-feeder (kind name)
  "Start a process that writes the file NAME into a pipe, and return it.
With KIND :SLOW the file is written twice, with a pause in between."
  (sb-ext:run-program
   "/bin/sh"
   (list "-c" (if (eq kind :slow)
                  "cat \"$1\"; sleep 0.1; cat \"$1\""
                  "exec cat \"$1\"")
         "sh" (path name))
   :output :stream :error nil :wait nil :external-format :latin-1))

(defun open-input (kind name)
  "Return a stream to be standard input and the process that feeds it.
KIND is :FILE, :PIPE or :SLOW for the file NAME.  Any other KIND gives no
stream."
  (case kind
    (:file (sb-sys:make-fd-stream
            (sb-posix:open (path name) sb-posix:o-rdonly) :input t))
    ((:pipe :slow)
     (let ((feeder (start-feeder kind name)))
       (values (sb-ext:process-output feeder) feeder)))))

(defun left-over (kind stream)
  "Return what is left of the standard input STREAM, which is of KIND.
For a file that is its position, and for a pipe the unread text."
  (case kind
    (:file (sb-posix:lseek (sb-sys:fd-stream-fd stream) 0 sb-posix:seek-cur))
    (:pipe (read-all stream))))

(defun open-sink (name append)
  "Empty the file NAME and return a stream that writes to it.
With APPEND the file is opened for appending."
  (sb-sys:make-fd-stream
   (sb-posix:open name
                  (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-trunc
                          (if append sb-posix:o-append 0))
                  #o644)
   :output t))

(defun make-sink (output)
  "Return the stream for OUTPUT as RUN takes it, or nil for a pipe."
  (case output
    ((:pipe :closed) nil)
    ((:file :append) (open-sink (path "out") (eq output :append)))
    (t (open-sink output nil))))

(defun command-line (program args input output)
  "Return PROGRAM and ARGS as a list.  Standard input or output is closed if
INPUT or OUTPUT says so."
  (let ((closing (format nil "~@[ <&-~*~]~@[ >&-~*~]"
                         (eq (first input) :closed)
                         (eq output :closed))))
    (if (string= closing "")
        (cons program args)
        (list* "/bin/sh" "-c"
               (concatenate 'string "exec \"$0\" \"$@\"" closing)
               program args))))

(defun execute (command in sink errors)
  "Run COMMAND and return its piped output and its exit status.
IN and ERRORS are its standard input and error.  Its output goes to SINK, or
through a pipe when SINK is nil."
  (let ((process (sb-ext:run-program (first command) (rest command)
                                     :input in :output (or sink :stream)
                                     :error errors :wait nil
                                     :directory *dir*
                                     :environment *environment*
                                     :external-format :latin-1)))
    (values (if sink "" (read-all (sb-ext:process-output process)))
            (wait-prog process :timeout 30))))

(defun run (program args &key input (output :file) rest)
  "Run PROGRAM with ARGS and return a list of what it did.
INPUT is nil, (:closed), or a kind and a file name for OPEN-INPUT.  OUTPUT is
:FILE, :APPEND, :PIPE, :CLOSED or the name of a device.  The list holds the
output, the diagnostics, the exit status, and with REST what was left of the
input."
  (multiple-value-bind (in feeder) (open-input (first input) (second input))
    (let ((sink (make-sink output))
          (errors (open-sink (path "err") nil)))
      (unwind-protect
           (multiple-value-bind (piped status)
               (execute (command-line program args input output)
                        in sink errors)
             (list (case output
                     (:pipe piped)
                     ((:file :append) (slurp "out"))
                     (t ""))
                   (replace-all (slurp "err") program *program*)
                   status
                   (and rest (left-over (first input) in))))
        (close errors)
        (when sink (close sink))
        (when in (close in))
        (when feeder
          (sb-ext:process-wait feeder)
          (sb-ext:process-close feeder))))))

;;; Comparing

(defun excerpt (value start)
  "Return a short part of the string VALUE from START, or VALUE if not one."
  (if (stringp value)
      (subseq value start (min (length value) (+ start 60)))
      value))

(defun differences (gnu ours)
  "Describe where the results GNU and OURS of RUN differ."
  (loop for name in '("stdout" "stderr" "status" "input left")
        for a in gnu
        for b in ours
        for at = (if (and (stringp a) (stringp b)) (or (mismatch a b) 0) 0)
        unless (equal a b)
          collect (format nil "~%  ~a at ~d: GNU ~s, ours ~s"
                          name at (excerpt a at) (excerpt b at))))

(defun check (label args &rest options)
  "Run GNU head and ours with ARGS and record whether they did the same.
LABEL names the case in a failure report.  OPTIONS are passed on to RUN."
  (let ((gnu (apply #'run *gnu* args options))
        (ours (apply #'run *ours* args options)))
    (if (equal gnu ours)
        (record-pass)
        (record-fail label "~{~a~}" (differences gnu ours)))))

(defun label (args &optional file)
  "Return the name of the case that runs head with ARGS, reading FILE."
  (format nil "~a~{ ~a~}~@[ < ~a~]" *program* args file))

(defun check-args (&rest args)
  "Check ARGS with nothing on standard input."
  (check (label args) args))

(defun check-file (name &rest args)
  "Check ARGS with the file NAME as standard input, and what is left of it."
  (check (label args name) args :input (list :file name) :rest t))

(defun check-output (name &rest args)
  "Like CHECK-FILE, but what is left of standard input may differ."
  (check (label args name) args :input (list :file name)))

(defun check-piped (name &rest args)
  "Check ARGS with the file NAME coming through a pipe."
  (check (format nil "cat ~a | ~a" name (label args))
         args :input (list :pipe name)))

(defun check-slow (name &rest args)
  "Check ARGS with the file NAME coming through a pipe in two parts."
  (check (format nil "slow ~a | ~a" name (label args))
         args :input (list :slow name)))

