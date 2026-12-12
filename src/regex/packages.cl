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

;;; Code:

(in-package #:cl-user)

(defpackage #:cons-rg
  (:use #:cl)
  (:import-from #:consutils.common
   #:fpopcount
   #:ftzcnt)
  (:import-from #:consutils.io
   #:null-sap)
  (:import-from #:character-classes
   #:alphabetic-char-p
   #:alphanumeric-char-p
   #:ascii-char-p
   #:blank-char-p
   #:control-char-p
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:lowercase-char-p
   #:printing-char-p
   #:punctuation-char-p
   #:uppercase-char-p
   #:visible-char-p
   #:whitespace-char-p
   #:word-char-p)
  (:local-nicknames
   #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
   (#:avx2 #:sb-simd-avx2)
   #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
   (#:avx512bw #:sb-simd-avx512bw))
  (:export
   #:%broadcast-8
   #:%call-regex-jit
   #:%next-start
   #:make-ending-dfa
   #:string-set
   #:make-regexp-string-set
   #:make-string-set
   #:string-set-search
   #:string-set-match
   #:string-set-next
   #:line-end-search
   #:%cr-match-mask
   #:%cr-scalar-match-p
   #:%load-8
   #:%lut-mask
   #:%mask-8=
   #:%match-in-sap-raw
   #:%nonascii-mask-8
   #:%regex-jit-enabled-p
   #:+re-exactn+
   #:+re-max-regnum+
   #:+re-skip-charset+
   #:+re-succeed+
   #:build-charset-run
   #:build-eol-suffix
   #:cached-compile-regexp
   #:charset-run
   #:code-to-utf8-bytes
   #:codes-to-utf8-vector
   #:compile-regexp
   #:compiled-regexp
   #:cr-ascii-hi
   #:cr-ascii-lo
   #:cr-b0
   #:cr-b1
   #:cr-delim
   #:cr-kind
   #:cr-lo0
   #:cr-lo1
   #:cr-lut-wide
   #:cr-span0
   #:cr-span1
   #:cr-utf8-syntax
   #:cs-hi
   #:cs-lo
   #:disassemble-regexp
   #:emit
   #:eol-suffix
   #:es-case-fold
   #:es-cs-hi
   #:es-cs-lo
   #:es-delim
   #:es-has-prefix
   #:es-lit
   #:es-min-prefix
   #:fixnum-vector
   #:invalid-regexp
   #:invalid-regexp-message
   #:literal-at-sap
   #:make-regexp-registers
   #:match-in-sap
   #:word-code-p
   #:space-code-p
   #:sap-prev-codepoint
   #:match-in-ub8
   #:pf-kind
   #:pf-rare-a
   #:pf-rare-b
   #:prefilter-candidate-sap
   #:rarest-two
   #:required-string-position
   #:required-string-p
   #:line-dfa
   #:make-line-dfa
   #:fork-line-dfa
   #:dfa-search
   #:dfa-certain-p
   #:suffix-check
   #:make-suffix-check
   #:fork-suffix-check
   #:suffix-may-match-p
   #:regexp-repeats-p
   #:regexp-every-line-p
   #:regexp-empty-line-p
   #:plain-string-p
   #:re-can-be-null
   #:re-case-fold
   #:re-consts
   #:re-jit-pf-sap
   #:re-jit-pf-skip
   #:re-jit-sap
   #:re-line-delim
   #:re-ops
   #:re-prefilter
   #:re-utf8
   #:re-word-op
   #:re-word-operand
   #:regex-simd-width
   #:search-sap
   #:search-ub8
   #:simd-count-u8-sap
   #:simd-count-u8-ub8
   #:simd-find-bytes2-u8-sap-backward
   #:simd-find-bytes4-u8-sap-forward
   #:simd-find-bytes2-u8-sap-forward
   #:simd-find-charset-run-end-sap
   #:simd-find-charset-run-start-sap
   #:simd-find-literal-sap-forward
   #:simd-find-pf-literal-sap-forward
   #:simd-find-nth-u8-sap-forward
   #:simd-find-u8-sap-backward
   #:simd-find-u8-sap-forward
   #:simd-count-empty-lines-sap
   #:make-line-counter
   #:simd-find-u8-ub8-forward
   #:simd-replace-u8-sap
   #:simd-translit-range-sap
   #:u32-vector
   #:ub8-vector
   #:utf8-cont-p
   #:utf8-decode-sap))

;;; packages.cl ends here
