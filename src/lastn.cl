;;; lastn.cl -- tell the last N lines or bytes of an input from the rest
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

;;; head -n -N prints what comes before the last N lines and tail -n N prints
;;; the lines themselves, and HOLDBACK-COPY does either.  Both need to know
;;; where those lines begin.  For strings, which are in memory already,
;;; INPUT-PART gives the part that SKIP-UNITS and COUNT-UNITS find.
;;; LAST-LINES-OFFSET finds that in a file by reading it backwards from the
;;; end.  An input that cannot be read backwards is read forwards instead, and
;;; a HOLDBACK keeps its newest lines or bytes in memory until it is known
;;; whether they are among the last N.
;;;
;;; READ-THROUGH-UNITS goes the other way and reads past the first N, which
;;; head -n N and tail -n +N do.

;;; Code:

;; The package is defined here and not in packages.cl, which is loaded without
;; cons-re.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :conslib.lastn)
    (defpackage #:conslib.lastn
      (:use #:cl)
      (:import-from #:cons-re
       #:simd-count-u8-sap
       #:simd-find-nth-u8-sap-forward)
      (:import-from #:conslib.common
       #:%read
       #:%free
       #:errno
       #:index)
      (:import-from #:conslib.io
       #:alloc-pages
       #:full-write
       #:full-pread
       #:%aligned-alloc
       #:%madvise
       #:+madv-hugepage+)
      (:export
       #:*presume-input-pipe*
       #:last-lines-offset
       #:holdback-copy
       #:read-through-units
       #:skip-units
       #:count-units
       #:input-part))))

(in-package #:conslib.lastn)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +chunk-size+ (* 64 1024))

;; A slab is the size of a huge page, 2 MiB.  We cut each slab into chunks.
(defconstant +slab-size+ (* 2 1024 1024))
(defconstant +chunks-per-slab+ (floor +slab-size+ +chunk-size+))

;; The first chunks each have memory of their own, so that a queue which stays
;; small does not pay for clearing a huge page.
(defconstant +loose-chunks+ +chunks-per-slab+)

(defvar *presume-input-pipe* nil
  "True to read every input as if it could not be read backwards.")

(deftype block-index ()
  "A count or a place in a block."
  `(integer 0 ,+chunk-size+))


;;; Files

(defun %lines-before-block (sap size delim count)
  "Look for the place in SAP[0..SIZE) where the last COUNT lines begin.
Returns the offset of that place and 0, or NIL and how many of the COUNT
delimiters are still to be found before this block."
  (declare (type sb-sys:system-area-pointer sap)
           (type block-index size)
           (type index count)
           (type (unsigned-byte 8) delim))
  (let ((found (simd-count-u8-sap sap 0 size delim)))
    (declare (type block-index found))
    (if (< found count)
        (values nil (- count found))
        (values (simd-find-nth-u8-sap-forward
                 sap 0 size delim (1+ (- found count)))
                0))))

;; A file ending in DELIM has its last COUNT lines after the delimiter number
;; COUNT + 1 from the end.  Without it the last line is not terminated, and the
;; delimiter number COUNT is the one.
(defun %scan-backwards (fd start end count delim sap)
  "Do the work of LAST-LINES-OFFSET, reading blocks into SAP."
  (declare (type fixnum fd)
           (type index start)
           (type index end)
           (type index count)
           (type (unsigned-byte 8) delim)
           (type sb-sys:system-area-pointer sap))
  (loop with want of-type index = (1+ (min count (- end start)))
        with high of-type index = end
        while (> high start)
        for low of-type index = (max start (- high +chunk-size+))
        do (multiple-value-bind (got errno)
               (full-pread fd sap (- high low) low)
             (declare (type block-index got))
             (when (or errno (< got (- high low)))
               (return (values nil (or errno sb-posix:eio))))
             (when (and (= high end) (/= (sb-sys:sap-ref-8 sap (1- got)) delim))
               (setf want (max 0 (1- want))))
             (multiple-value-bind (offset left)
                 (%lines-before-block sap got delim want)
               (when offset
                 (return (values (the index (+ low (the block-index offset)))
                                 nil)))
               (setf want left
                     high low)))
        finally (return (values start nil))))

(defun last-lines-offset (fd start end count delim)
  "Return the offset in the file FD where the last COUNT lines begin, and NIL.

START and END bound the part of the file that is looked at.
DELIM         is the byte that ends a line.

START is returned if there are no more than COUNT lines.  If the file cannot be
read, the values are NIL and the errno."
  (declare (type fixnum fd)
           (type index start)
           (type index end)
           (type index count)
           (type (unsigned-byte 8) delim))
  ;; The buffer address is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (or (zerop count) (>= start end))
      (values (max start end) nil)
      (let ((sap (alloc-pages +chunk-size+)))
        (unwind-protect (%scan-backwards fd start end count delim sap)
          (%free sap)))))


;;; Streams

(defstruct (chunk (:copier nil)
                  (:predicate nil)
                  (:constructor make-chunk (sap loose)))
  "A block of held bytes.  The ones from START to FILL are still held, and
UNITS of them are counted: delimiters, or all the bytes.  LOOSE is true if SAP
is memory of its own and not part of a slab."
  (sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
  (loose nil :type boolean)
  (start 0 :type fixnum)
  (fill 0 :type fixnum)
  (units 0 :type fixnum)
  (next nil :type (or null chunk)))

(defstruct (holdback (:copier nil)
                     (:predicate nil)
                     (:constructor make-holdback (keep delim)))
  "The newest bytes of an input, at least its last KEEP lines or bytes.
DELIM is the byte that ends a line, or NIL to count bytes."
  (keep 0 :type index)
  (delim nil :type (or null (unsigned-byte 8)))
  (total 0 :type index)
  (last-byte -1 :type fixnum)
  (first nil :type (or null chunk))
  (last nil :type (or null chunk))
  (spare nil :type (or null chunk))     ; chunks to use again
  (made 0 :type index)                  ; chunks made so far
  (slabs nil :type list))

;;; Memory for the chunks

(defun %new-slab ()
  "Return +SLAB-SIZE+ bytes that the kernel may back with one huge page."
  ;; The address is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap (%aligned-alloc +slab-size+ +slab-size+)))
    (when (zerop (sb-sys:sap-int sap))
      (error "out of memory"))
    ;; If the kernel says no, we still get the memory, just without
    ;; huge pages.
    (%madvise sap +slab-size+ +madv-hugepage+)
    sap))

(defun %new-chunk (queue)
  "Return another chunk for QUEUE."
  (declare (type holdback queue))
  ;; The chunk addresses are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((in-slabs (- (holdback-made queue) +loose-chunks+)))
    (declare (type fixnum in-slabs))
    (incf (holdback-made queue))
    (if (minusp in-slabs)
        (make-chunk (alloc-pages +chunk-size+) t)
        (let ((place (mod in-slabs +chunks-per-slab+)))
          (when (zerop place)
            (push (%new-slab) (holdback-slabs queue)))
          (make-chunk (sb-sys:sap+ (first (holdback-slabs queue))
                                   (* place +chunk-size+))
                      nil)))))

(defun %spare-chunk (queue)
  "Take a chunk that QUEUE has finished with, or NIL if it has none."
  (declare (type holdback queue))
  (let ((chunk (holdback-spare queue)))
    (when chunk
      (setf (holdback-spare queue) (chunk-next chunk)))
    chunk))

;;; The queue

(defun %writable-chunk (queue)
  "Return the chunk of QUEUE that the next read goes into."
  (declare (type holdback queue))
  (let ((last (holdback-last queue)))
    (if (and last (< (chunk-fill last) +chunk-size+))
        last
        (let ((new (or (%spare-chunk queue) (%new-chunk queue))))
          (setf (chunk-start new) 0
                (chunk-fill new) 0
                (chunk-units new) 0
                (chunk-next new) nil)
          (if last
              (setf (chunk-next last) new)
              (setf (holdback-first queue) new))
          (setf (holdback-last queue) new)))))

(defun holdback-read (queue fd)
  "Read more of FD into QUEUE.
Returns the number of bytes read, which is 0 at the end of the input and
negative when the read failed."
  (declare (type holdback queue)
           (type fixnum fd))
  ;; The chunk address is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((chunk (%writable-chunk queue))
         (sap (chunk-sap chunk))
         (fill (chunk-fill chunk))
         (n (%read fd (sb-sys:sap+ sap fill) (- +chunk-size+ fill)))
         (delim (holdback-delim queue)))
    (declare (type fixnum fill n))
    (when (plusp n)
      (let ((units (if delim
                       (simd-count-u8-sap sap fill (+ fill n) delim)
                       n)))
        (declare (type fixnum units))
        (incf (chunk-fill chunk) n)
        (incf (chunk-units chunk) units)
        (incf (holdback-total queue) units)
        (setf (holdback-last-byte queue)
              (sb-sys:sap-ref-8 sap (+ fill n -1)))))
    n))

(defun %drop-first (queue)
  "Take the oldest chunk off QUEUE and keep it for reuse."
  (declare (type holdback queue))
  (let* ((chunk (holdback-first queue))
         (next (chunk-next chunk)))
    (setf (holdback-first queue) next)
    (unless next
      (setf (holdback-last queue) nil))
    (setf (chunk-next chunk) (holdback-spare queue)
          (holdback-spare queue) chunk)))

(defun %cut-chunk (queue chunk count emit)
  "Give the oldest COUNT units of CHUNK to EMIT.  CHUNK holds that many."
  (declare (type holdback queue)
           (type chunk chunk)
           (type fixnum count)
           (type function emit))
  ;; The chunk address is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((sap (chunk-sap chunk))
         (start (chunk-start chunk))
         (delim (holdback-delim queue))
         (cut (if delim
                  (simd-find-nth-u8-sap-forward
                     sap start (chunk-fill chunk) delim count)
                  (+ start count))))
    (declare (type fixnum start cut))
    (funcall emit sap start cut)
    (setf (chunk-start chunk) cut)
    (decf (chunk-units chunk) count)
    (decf (holdback-total queue) count)))

(defun %release (queue surplus emit)
  "Give the oldest SURPLUS units of QUEUE to EMIT and forget them."
  (declare (type holdback queue)
           (type fixnum surplus)
           (type function emit))
  ;; The chunk address is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for chunk = (holdback-first queue)
        while (and chunk (plusp surplus))
        do (let ((units (chunk-units chunk)))
             (declare (type fixnum units))
             (cond ((< units surplus)
                    (funcall emit (chunk-sap chunk)
                             (chunk-start chunk) (chunk-fill chunk))
                    (decf surplus units)
                    (decf (holdback-total queue) units)
                    (%drop-first queue))
                   (t
                    (%cut-chunk queue chunk surplus emit)
                    (setf surplus 0))))))

(defun holdback-release (queue emit)
  "Give away the bytes of QUEUE that cannot be among the last ones.
EMIT is called with a pointer and the bounds of each run of bytes."
  (declare (type holdback queue)
           (type function emit))
  (%release queue (- (holdback-total queue) (holdback-keep queue)) emit))

(defun holdback-finish (queue emit)
  "Give away all that comes before the last lines or bytes, at the end of input.
EMIT is called with a pointer and the bounds of each run of bytes."
  (declare (type holdback queue)
           (type function emit))
  ;; A last line without its delimiter is a line too.
  (let ((open (if (and (holdback-delim queue)
                       (>= (holdback-last-byte queue) 0)
                       (/= (holdback-last-byte queue) (holdback-delim queue)))
                  1
                  0)))
    (declare (type bit open))
    (%release queue
              (- (the index (+ (holdback-total queue) open))
                 (holdback-keep queue))
              emit)))

(defun %drain (queue emit)
  "Give all that QUEUE still holds to EMIT, and forget it."
  (declare (type holdback queue)
           (type function emit))
  ;; The chunk address is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for chunk = (holdback-first queue)
        while chunk
        do (funcall emit (chunk-sap chunk) (chunk-start chunk)
                    (chunk-fill chunk))
           (%drop-first queue))
  (setf (holdback-total queue) 0))

(defun holdback-free (queue)
  "Release the memory of QUEUE."
  (declare (type holdback queue))
  ;; The addresses are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop while (holdback-first queue)
        do (%drop-first queue))
  (loop for chunk = (%spare-chunk queue)
        while chunk
        when (chunk-loose chunk)
          do (%free (chunk-sap chunk)))
  (loop for slab in (shiftf (holdback-slabs queue) nil)
        do (%free slab))
  (setf (holdback-made queue) 0))

(defun %holdback-loop (queue in out last)
  "Do the work of HOLDBACK-COPY with QUEUE."
  (declare (type holdback queue)
           (type fixnum in out))
  ;; The pointers are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((written 0)
        (failed nil))
    (declare (type fixnum written))
    (flet ((emit (sap start end)
             (declare (type fixnum start end))
             (unless failed
               (setf failed (full-write out (sb-sys:sap+ sap start)
                                        (- end start)))
               (incf written (- end start))))
           (forget (sap start end)
             (declare (ignore sap start end))))
      (declare (dynamic-extent #'emit #'forget))
      (loop with release = (if last #'forget #'emit)
            for n of-type fixnum = (holdback-read queue in)
            do (cond (failed
                      (return (values written :write failed)))
                     ((plusp n)
                      (holdback-release queue release))
                     ;; A non-blocking input that is empty has ended too,
                     ;; where only its end is wanted.
                     ((or (zerop n) (and last (= (errno) sb-posix:eagain)))
                      (holdback-finish queue release)
                      (when last
                        (%drain queue #'emit))
                      (return (values written (and failed :write) failed)))
                     ((/= (errno) sb-posix:eintr)
                      (return (values written :read (errno)))))))))

(defun holdback-copy (in out count delim last)
  "Copy to OUT what IN holds before its last COUNT lines or bytes.

IN is read to its end, and only as much of it as needed is kept in memory.
DELIM is the byte that ends a line, or NIL to count bytes.
LAST means to copy those last lines or bytes instead of what comes before.

Returns the number of bytes written, then NIL, or :READ or :WRITE and the
errno."
  (declare (type fixnum in out)
           (type index count))
  (let ((queue (make-holdback count delim)))
    (unwind-protect (%holdback-loop queue in out last)
      (holdback-free queue))))

;;; Lines and bytes in memory

(defun skip-units (octets count delim)
  "Return where OCTETS go on after their first COUNT lines or bytes.
DELIM is the byte that ends a line, or NIL to count bytes."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type index count)
           (type (or null (unsigned-byte 8)) delim))
  ;; The pointer to the octets is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((size (length octets)))
    (cond ((or (null delim) (zerop count)) (min count size))
          (t (sb-sys:with-pinned-objects (octets)
               (multiple-value-bind (end missing)
                   (simd-find-nth-u8-sap-forward
                    (sb-sys:vector-sap octets) 0 size delim count)
                 (if (plusp missing) size end)))))))

(defun count-units (octets delim)
  "Return how many lines OCTETS hold, or how many bytes if DELIM is NIL."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type (or null (unsigned-byte 8)) delim))
  ;; The pointer to the octets is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((size (length octets)))
    (cond ((or (null delim) (zerop size)) size)
          ;; A last line without its delimiter is a line too.
          (t (+ (sb-sys:with-pinned-objects (octets)
                  (simd-count-u8-sap (sb-sys:vector-sap octets) 0 size delim))
                (if (= (aref octets (1- size)) delim) 0 1))))))

(defun input-part (input bounds)
  "Return the part of INPUT, a string or a vector of octets, that BOUNDS picks.

BOUNDS is called with the octets of INPUT and returns where the part starts and
ends in them.  A string is taken as its UTF-8 octets and gives a string, where
a character that is cut in two becomes a question mark."
  (declare (type vector input)
           (type function bounds))
  ;; INPUT is whatever the caller passed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((octets (if (stringp input)
                    (sb-ext:string-to-octets input :external-format :utf-8)
                    (coerce input '(simple-array (unsigned-byte 8) (*))))))
    (multiple-value-bind (start end) (funcall bounds octets)
      (let ((part (subseq octets start end)))
        (if (stringp input)
            (sb-ext:octets-to-string
             part :external-format '(:utf-8 :replacement #\?))
            part)))))

;;; The first part

(declaim (inline read-through-units))
(defun read-through-units (in count delim sap first largest visit)
  "Read IN a block at a time until COUNT lines or bytes have gone by.

DELIM is the byte that ends a line, or NIL to count bytes.  SAP is a buffer of
LARGEST bytes.  The first read asks for FIRST bytes and each later one for
twice as many, up to LARGEST.  VISIT is called with the length of each block,
where the counted part of it ends and whether the count is now complete.  It
returns NIL, or the errno of a write that failed.

Returns NIL when the count is complete, :END when IN ends before that, or :READ
or :WRITE and the errno."
  (declare (type fixnum in)
           (type index count)
           (type (or null (unsigned-byte 8)) delim)
           (type sb-sys:system-area-pointer sap)
           (type index first)
           (type index largest)
           (type function visit))
  (loop with left of-type index = count
        with size of-type index = first
        while (plusp left)
        for n of-type fixnum = (%read in sap size)
        do (cond ((> n 0)
                  (multiple-value-bind (end missing)
                      (if delim
                          (simd-find-nth-u8-sap-forward sap 0 n delim left)
                          (values (min n left) (max 0 (- left n))))
                    (declare (type index end)
                             (type index missing))
                    (let ((failed (funcall visit n end (zerop missing))))
                      (when failed
                        (return (values :write failed))))
                    (setf left missing
                          size (min (* 2 size) largest))))
                 ((= n 0) (return (values :end nil)))
                 ((/= (errno) sb-posix:eintr)
                  (return (values :read (errno)))))
        finally (return (values nil nil))))

;;; lastn.cl ends here
