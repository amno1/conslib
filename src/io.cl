;;; io.cl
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

;;; Shared low-level fd write, splice(2), pipe sizing, and aligned
;;; foreign buffer helpers used across cat, tee, yes, basenc, and
;;; conslib.pool.

;;; Code:

(in-package #:conslib.io)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +page-size+ 4096)
(defconstant +f-setpipe-sz+ 1031)
(defconstant +f-getpipe-sz+ 1032)
(defconstant +splice-f-move+ 1)
(defconstant +splice-f-gift+ 8)

(declaim (inline %splice))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("splice" %splice) sb-alien:long
    (fd-in sb-alien:int)
    (off-in sb-sys:system-area-pointer)
    (fd-out sb-alien:int)
    (off-out sb-sys:system-area-pointer)
    (len sb-alien:unsigned-long)
    (flags sb-alien:unsigned-int)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("writev" %writev) sb-alien:long
    (fd sb-alien:int)
    (iov sb-sys:system-area-pointer)
    (iovcnt sb-alien:int)))

(defmacro null-sap ()
  "Return a null system-area-pointer."
  `(sb-sys:int-sap 0))

(defun alloc-pages (size)
  "Allocate SIZE bytes, at least one page, rounded up to +PAGE-SIZE+ and
   page-aligned.
   Release with %FREE."
  (declare (type fixnum size))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap (%aligned-alloc +page-size+
                             (* +page-size+
                                (max 1 (ceiling size +page-size+))))))
    (when (zerop (sb-sys:sap-int sap))
      (error "out of memory"))
    sap))

(defun full-write (fd sap n)
  "Write N bytes at SAP to FD, retrying short writes and EINTR.
   Returns NIL on success, or the errno of the failure."
  (declare (type fixnum fd n)
           (type sb-sys:system-area-pointer sap))
  (loop with done of-type fixnum = 0
        while (< done n)
        do (let ((w (%write fd (sb-sys:sap+ sap done) (- n done))))
             (declare (type fixnum w))
             (cond ((> w 0) (incf done w))
                   ((= w 0) (return-from full-write sb-posix:enospc))
                   (t (let ((e (errno)))
                        (unless (= e sb-posix:eintr)
                          (return-from full-write e))))))
        finally (return nil)))

(defun repeat-pattern (sap pattern-size buffer-size)
  "Fill the BUFFER-SIZE bytes at SAP with copies of its first
   PATTERN-SIZE bytes, doubling the filled part each time.  Without a
   pattern nothing is written."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pattern-size buffer-size))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with filled of-type fixnum = pattern-size
        while (< 0 filled buffer-size)
        do (let ((chunk (min filled (- buffer-size filled))))
             (declare (type fixnum chunk))
             (sb-kernel:system-area-ub8-copy sap 0 sap filled chunk)
             (incf filled chunk))))

(declaim (ftype (function (fixnum fixnum &key (:fallback fixnum))
                          (values fixnum &optional))
                set-pipe-size))
(defun set-pipe-size (fd wanted &key (fallback 0))
  "Ask for a WANTED-byte capacity on pipe FD via F_SETPIPE_SZ. Returns the
   resulting pipe size, falling back to F_GETPIPE_SZ and then FALLBACK."
  (let ((n (handler-case (sb-posix:fcntl fd +f-setpipe-sz+ wanted)
             (error () -1))))
    (declare (type fixnum n))
    (if (plusp n)
        n
        (handler-case (sb-posix:fcntl fd +f-getpipe-sz+)
          (error () fallback)))))

(defconstant +default-pipe-size+ 65536
  "Pipe capacity assumed when F_GETPIPE_SZ is unavailable.")

(defun grow-pipe (fd target)
  "Try to enlarge pipe FD up to TARGET bytes without shrinking it.
   Returns the resulting capacity, or +DEFAULT-PIPE-SIZE+ if unknown."
  (declare (type fixnum fd target))
  (let ((cur (handler-case (let ((n (sb-posix:fcntl fd +f-getpipe-sz+)))
                             (and (> n 0) n))
               (error () nil))))
    (when (null cur)
      (set-pipe-size fd target)
      (return-from grow-pipe +default-pipe-size+))
    (loop for want of-type fixnum = target then (ash want -1)
          while (> want cur)
          do (let ((now (set-pipe-size fd want)))
               (when (> now cur)
                 (return now)))
          finally (return cur))))

(defun full-writev (fd iov-sap count)
  "Write all COUNT 64-bit struct iovec entries at IOV-SAP to FD, handling
EINTR and partial writes.  Returns NIL on success or ERRNO."
  (declare (type fixnum fd count)
           (type sb-sys:system-area-pointer iov-sap)
           (optimize (speed 3) (safety 0))
           ;; The SAP is boxed at the full call to %WRITEV.
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((idx 0))
    (declare (type fixnum idx))
    (loop while (< idx count)
          do (let ((n (%writev fd (sb-sys:sap+ iov-sap (ash idx 4))
                            (- count idx))))
               (declare (type fixnum n))
               (cond
                 ((> n 0)
                  (loop with rem of-type fixnum = n
                        while (and (plusp rem) (< idx count))
                        for off of-type fixnum = (ash idx 4)
                        for ilen of-type fixnum
                            = (the fixnum
                                   (sb-sys:sap-ref-64 iov-sap (+ off 8)))
                        do (if (>= rem ilen)
                               (progn
                                 (decf rem ilen)
                                 (incf idx))
                               (let ((base (sb-sys:sap-ref-sap iov-sap off)))
                                 (setf (sb-sys:sap-ref-sap iov-sap off)
                                       (sb-sys:sap+ base rem)
                                       (sb-sys:sap-ref-64 iov-sap
                                                          (+ off 8))
                                       (- ilen rem)
                                       rem 0)))))
                 ((= n 0)
                  (return-from full-writev sb-posix:eio))
                 ((/= (errno) sb-posix:eintr)
                  (return-from full-writev (errno))))))
    nil))

;;; Output to a Lisp stream

(defun resolve-stream (stream)
  "Return the stream STREAM stands for, following synonym streams."
  (loop while (typep stream 'synonym-stream)
        do (setf stream (symbol-value (synonym-stream-symbol stream))))
  stream)

(defun %copy-from-fd (fd stream)
  "Copy all that can be read from the descriptor FD to STREAM."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((bytes-p (subtypep (stream-element-type stream) 'integer))
         (type (if bytes-p '(unsigned-byte 8) 'character))
         (in (sb-sys:make-fd-stream
              fd :input t :auto-close nil :element-type type
                 :external-format
                 (if bytes-p
                     :default
                     (list (conslib.common:name-external-format)
                           :replacement (code-char #xfffd)))))
         (buffer (make-array 4096 :element-type type)))
    (loop for n = (read-sequence buffer in)
          while (plusp n)
          do (write-sequence buffer stream :end n))))

(defun %small-inputs-p (inputs)
  "True when INPUTS name regular files holding little between them."
  ;; Public Lisp API: the inputs are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for input in inputs
        for status = (and (stringp input)
                          (string/= input "-")
                          (ignore-errors (conslib.common:path-status input)))
        unless (and status
                    (conslib.common:mode-type-p
                     (conslib.common:file-status-mode status)
                     conslib.common:+s-ifreg+))
          return nil
        sum (conslib.common:file-status-size status) into total
        finally (return (< 0 total 65536))))

(defun %call-with-spool (stream fn)
  "Call FN with the descriptor of a temporary file, then copy that to STREAM."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (fd name)
      (sb-posix:mkstemp (format nil "~a/conslib-XXXXXX"
                                (or (sb-ext:posix-getenv "TMPDIR") "/tmp")))
    (sb-posix:unlink name)
    (unwind-protect
         (prog1 (funcall fn fd)
           (sb-posix:lseek fd 0 sb-posix:seek-set)
           (%copy-from-fd fd stream))
      (sb-posix:close fd))))

(defun %call-with-pipe (stream fn)
  "Call FN with the write end of a pipe which a thread copies to STREAM.

An error in writing to STREAM is signalled here."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (rfd wfd) (sb-posix:pipe)
    (let* ((failure nil)
           (reader (sb-thread:make-thread
                    (lambda ()
                      ;; Closing here makes the writer fail rather than wait.
                      (unwind-protect
                           (handler-case (%copy-from-fd rfd stream)
                             (error (e) (setf failure e)))
                        (sb-posix:close rfd)))
                    :name "conslib-pipe-reader")))
      (unwind-protect (funcall fn wfd)
        (sb-posix:close wfd)
        (sb-thread:join-thread reader)
        (when failure
          (error failure))))))

(defun call-with-output-fd (stream fn &optional inputs)
  "Call FN with a descriptor whose output ends up in STREAM, and return what FN
returns.  Nothing is written when STREAM is NIL.  INPUTS are the files FN reads,
where that is known, so that a small result is not sent through a thread."
  ;; Public Lisp API: accepts arbitrary Lisp stream targets.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((target (resolve-stream stream)))
    (cond
      ((null target)
       (let ((fd (sb-posix:open "/dev/null" sb-posix:o-wronly)))
         (unwind-protect (funcall fn fd)
           (sb-posix:close fd))))
      ((typep target 'sb-sys:fd-stream)
       (finish-output target)
       (funcall fn (sb-sys:fd-stream-fd target)))
      ((%small-inputs-p inputs)
       (%call-with-spool target fn))
      (t (%call-with-pipe target fn)))))

(defconstant +io-buffer-size+ (* 256 1024)
  "Default 256 KiB streaming read(2) chunk size.")

(defconstant +posix-fadv-sequential+ 2)
(defconstant +madv-willneed+ 3)
(defconstant +madv-dontneed+ 4)
(defconstant +madv-hugepage+ 14)

(declaim (inline %madvise))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("madvise" %madvise) sb-alien:int
    (addr sb-sys:system-area-pointer)
    (len sb-alien:unsigned-long)
    (advice sb-alien:int)))

(defun full-pread (fd sap count offset)
  "Read up to COUNT bytes from FD at OFFSET into SAP, retrying short reads and
EINTR.  Returns (VALUES BYTES-READ ERRNO-OR-NIL)."
  (declare (type fixnum fd count offset)
           (type sb-sys:system-area-pointer sap)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((done 0))
    (declare (type fixnum done))
    (loop while (< done count)
          do (let ((n (%pread fd (sb-sys:sap+ sap done)
                              (- count done) (+ offset done))))
               (declare (type fixnum n))
               (cond ((> n 0) (incf done n))
                     ((= n 0) (return-from full-pread (values done nil)))
                     ((/= (errno) sb-posix:eintr)
                      (return-from full-pread (values done (errno)))))))
    (values done nil)))

(defun full-pread-ub8 (fd offset buf max-bytes)
  "Read up to MAX-BYTES starting at OFFSET from FD into octet vector BUF.
Returns (VALUES BYTES-READ ERRNO-OR-NIL)."
  (declare (type fixnum fd offset max-bytes)
           (type octets buf)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-sys:with-pinned-objects (buf)
    (full-pread fd (sb-sys:vector-sap buf) max-bytes offset)))

(defun copy-fd-range (in-fd start out-fd len)
  "Copy LEN bytes from IN-FD at offset START to OUT-FD via copy_file_range(2).
Returns (VALUES COPIED-P ERRNO).  When COPIED-P is NIL and ERRNO is NIL,
no bytes were copied and caller should fall back to userspace write(2)."
  (declare (type fixnum in-fd start out-fd len)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  #-linux
  (declare (ignore in-fd start out-fd len))
  #-linux
  (values nil nil)
  #+linux
  (when (<= len 0)
    (return-from copy-fd-range (values t nil)))
  #+linux
  (let ((rem len)
        (copied 0))
    (declare (type fixnum rem copied))
    (sb-alien:with-alien ((off-buf (array (sb-alien:signed 64) 1)))
      (let ((off-sap (sb-alien:alien-sap off-buf)))
        (setf (sb-sys:signed-sap-ref-64 off-sap 0) start)
        (loop while (plusp rem)
              for n of-type fixnum
                = (%copy-file-range in-fd off-sap out-fd (null-sap) rem 0)
              do (cond ((> n 0)
                        (incf copied n)
                        (decf rem n))
                       ((= n 0)
                        (return-from copy-fd-range (values t nil)))
                       ((= (errno) sb-posix:eintr))
                       ((zerop copied)
                        (return-from copy-fd-range (values nil nil)))
                       (t
                        (return-from copy-fd-range (values t (errno)))))))
      (values t nil))))

(defun %swar-find-u8-sap-backward (sap start end byte)
  "Return the last offset of BYTE in SAP[START..END), or -1."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type (unsigned-byte 8) byte)
           (optimize (speed 3) (safety 0)))
  (let ((limit end))
    (declare (type fixnum limit))
    #+#.(cl:if (cl:eq sb-c:*backend-byte-order* :little-endian) '(and) '(or))
    (let ((splat (ldb (byte 64 0) (* byte #x0101010101010101))))
      (declare (type (unsigned-byte 64) splat))
      (loop while (>= (- limit 8) start)
            do (let* ((i (- limit 8))
                      (x (logxor (sb-sys:sap-ref-64 sap i) splat))
                      ;; Borrow-isolated per-lane zero check so backward
                      ;; integer-length never hits a false higher-lane carry.
                      (sub (ldb (byte 64 0)
                                (- (logior x #x8080808080808080)
                                   #x0101010101010101)))
                      (m (logandc2 #x8080808080808080 (logior sub x))))
                 (declare (type fixnum i)
                          (type (unsigned-byte 64) x sub m))
                 (when (plusp m)
                   (return-from %swar-find-u8-sap-backward
                     (+ i (ash (the (mod 64) (1- (integer-length m))) -3))))
                 (setf limit i))))
    (loop while (> limit start)
          do (decf limit)
             (when (= (sb-sys:sap-ref-8 sap limit) byte)
               (return-from %swar-find-u8-sap-backward limit)))
    -1))

(defun stream-fd-lines (fd delim fn &key (buffer-size +io-buffer-size+)
                                         hold-last-line
                                         (find-delim-backward
                                          #'%swar-find-u8-sap-backward))
  "Read FD in BUFFER-SIZE chunks and invoke (FN SAP START END EOF-P) on whole
DELIM-terminated slices.  When HOLD-LAST-LINE is true, at least one line is
kept until more bytes arrive or EOF is reached so EOF-P is exact for `$'.
If FN returns a non-NIL value, streaming stops and returns (VALUES VALUE NIL).
On read error, returns (VALUES NIL ERRNO); at normal EOF, (VALUES NIL NIL)."
  (declare (type fixnum fd buffer-size)
           (type (unsigned-byte 8) delim)
           (type function fn find-delim-backward)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (make-array (* 2 buffer-size) :element-type '(unsigned-byte 8)))
        (valid 0))
    (declare (type octets buf)
             (type fixnum valid))
    (loop
      (let ((need (+ valid buffer-size)))
        (declare (type fixnum need))
        (when (> need (length buf))
          (let ((new (make-array (max need (* 2 (length buf)))
                                 :element-type '(unsigned-byte 8))))
            (when (plusp valid)
              (replace new buf :end2 valid))
            (setf buf new))))
      (let ((n (sb-sys:with-pinned-objects (buf)
                 (%read fd (sb-sys:sap+ (sb-sys:vector-sap buf) valid)
                        buffer-size))))
        (declare (type fixnum n))
        (cond
          ((> n 0)
           (incf valid n)
           (let ((prefix 0))
             (declare (type fixnum prefix))
             (sb-sys:with-pinned-objects (buf)
               (let* ((sap (sb-sys:vector-sap buf))
                      (last (the fixnum
                                 (funcall find-delim-backward sap 0 valid delim))))
                 (declare (type fixnum last))
                 (setf prefix
                       (cond ((< last 0) 0)
                             ((or (not hold-last-line) (< (1+ last) valid))
                              (1+ last))
                             (t
                              (let ((prev (the fixnum
                                               (funcall find-delim-backward
                                                        sap 0 last delim))))
                                (if (< prev 0) 0 (1+ prev))))))
                 (when (plusp prefix)
                   (let ((stop (funcall fn sap 0 prefix nil)))
                     (when stop
                       (return-from stream-fd-lines (values stop nil)))))))
             (when (plusp prefix)
               (let ((rem (- valid prefix)))
                 (declare (type fixnum rem))
                 (when (plusp rem)
                   (replace buf buf :start2 prefix :end2 valid))
                 (setf valid rem)))))
          ((= n 0)
           (when (plusp valid)
             (let ((stop (sb-sys:with-pinned-objects (buf)
                           (funcall fn (sb-sys:vector-sap buf) 0 valid t))))
               (when stop
                 (return-from stream-fd-lines (values stop nil)))))
           (return-from stream-fd-lines (values nil nil)))
          ((/= (errno) sb-posix:eintr)
           (return-from stream-fd-lines (values nil (errno)))))))))

;;; io.cl ends here
