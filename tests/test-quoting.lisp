;;; test-quoting.lisp --- Golden & differential tests for quoteaf-arg /
;;; quotef-arg / quote-string

(require :asdf)
(pushnew (merge-pathnames "common/" (uiop:getcwd)) asdf:*central-registry*
         :test #'equal)
(asdf:load-system "consutils-common")

(defpackage #:consutils.quoting-test
  (:use #:cl))

(in-package #:consutils.quoting-test)

(defparameter *passed* 0)
(defparameter *failed* 0)

(defun check (label actual expected)
  (cond
    ((string= actual expected)
     (incf *passed*))
    (t
     (incf *failed*)
     (format *error-output* "FAIL ~a:~%  actual:   ~s~%  expected: ~s~%"
             label actual expected))))

(defparameter *ascii-corpus*
  ;; (input  golden-quoteaf-arg  golden-quotef-arg)
  '((""                  "''"                "''")
    ("plain/path_123.-+" "'plain/path_123.-+'" "plain/path_123.-+")
    ("~foo"              "'~foo'"            "'~foo'")
    ("a~b"               "'a~b'"             "a~b")
    ("#foo"              "'#foo'"            "'#foo'")
    ("a#b"               "'a#b'"             "a#b")
    ("a=b"               "'a=b'"             "'a=b'")
    ("a[b"               "'a[b'"             "'a[b'")
    ("a]b"               "'a]b'"             "a]b")
    ("a{b"               "'a{b'"             "a{b")
    ("a}b"               "'a}b'"             "a}b")
    ("a^b"               "'a^b'"             "'a^b'")
    ("a!b"               "'a!b'"             "'a!b'")
    ("a'b"               "\"a'b\""           "\"a'b\"")
    ("a'b\""             "'a'\\''b\"'"       "'a'\\''b\"'")
    ("a'b$c"             "'a'\\''b$c'"       "'a'\\''b$c'")
    ("a'b`c"             "'a'\\''b`c'"       "'a'\\''b`c'")
    ("a'b\\c"            "'a'\\''b\\c'"      "'a'\\''b\\c'")
    ("a&b"               "'a&b'"             "'a&b'")
    ("a|b"               "'a|b'"             "'a|b'")
    ("a;b"               "'a;b'"             "'a;b'")
    ("a(b"               "'a(b'"             "'a(b'")
    ("a*b"               "'a*b'"             "'a*b'")
    ("a?b"               "'a?b'"             "'a?b'")
    ("a<b"               "'a<b'"             "'a<b'")
    ("a>b"               "'a>b'"             "'a>b'")
    ("a`b\""             "'a`b\"'"           "'a`b\"'")
    ("~'x"               "\"~'x\""           "\"~'x\"")))

(defparameter *ctrl-corpus*
  (list
   (list (string (code-char 0))   "''$'\\000'" "''$'\\000'")
   (list (string (code-char 7))   "''$'\\a'"   "''$'\\a'")
   (list (string (code-char 8))   "''$'\\b'"   "''$'\\b'")
   (list (string (code-char 9))   "''$'\\t'"   "''$'\\t'")
   (list (string (code-char 10))  "''$'\\n'"   "''$'\\n'")
   (list (string (code-char 11))  "''$'\\v'"   "''$'\\v'")
   (list (string (code-char 12))  "''$'\\f'"   "''$'\\f'")
   (list (string (code-char 13))  "''$'\\r'"   "''$'\\r'")
   (list (string (code-char 127)) "''$'\\177'" "''$'\\177'")
   (list (format nil "a~cb'c" #\Tab)
         "'a'$'\\t''b'\\''c'"
         "'a'$'\\t''b'\\''c'")
   (list (format nil "a'b~cc" (code-char 1))
         "'a'\\''b'$'\\001''c'"
         "'a'\\''b'$'\\001''c'")))

(defparameter *nonascii-corpus*
  (list
   (list (string (code-char 128)) "''$'\\200'"            "''$'\\200'")
   (list (string (code-char 255)) "''$'\\377'"            "''$'\\377'")
   (list "café"                   "'caf'$'\\351'"         "'caf'$'\\351'")
   (list "日本語"                 "''$'\\345'','$'\\236'"
         "''$'\\345'','$'\\236'")
   ;; Out-of-contract characters > 255: string-bytes masks low 8 bits.
   (list (string (code-char 295)) "\"'\""                 "\"'\"")
   (list (string (code-char 383)) "''$'\\177'"            "''$'\\177'")
   (list (string (code-char 511)) "''$'\\377'"            "''$'\\377'")))

(defun run-tests ()
  (dolist (row (append *ascii-corpus* *ctrl-corpus*))
    (destructuring-bind (s exp-af exp-f) row
      (let ((oct (consutils.common:to-octets s)))
        (check (format nil "quoteaf ~s" s) (consutils.common:quoteaf-arg s)
               exp-af)
        (check (format nil "quotef  ~s" s) (consutils.common:quotef-arg s)
               exp-f)
        (check (format nil "quote-string af ~s" s)
               (consutils.common:quote-string oct :shell-escape-always) exp-af)
        (check (format nil "quote-string f  ~s" s)
               (consutils.common:quote-string oct :shell-escape) exp-f))))
  ;; Verify C-locale raw-octet behavior of quoteaf-arg / quotef-arg.
  (dolist (row *nonascii-corpus*)
    (destructuring-bind (s exp-af exp-f) row
      (check (format nil "quoteaf nonascii ~s" s)
             (consutils.common:quoteaf-arg s) exp-af)
      (check (format nil "quotef nonascii  ~s" s)
             (consutils.common:quotef-arg s) exp-f)))
  ;; Verify :locale t (default) vs :locale nil on UTF-8 octets in quote-string.
  (let ((cafe (consutils.common:to-octets "café")))
    (check "quote-string :locale nil"
           (consutils.common:quote-string cafe :shell-escape-always 0 nil
                                          :locale nil)
           "'caf'$'\\303\\251'")
    (if (consutils.common:utf8-locale-p)
        (progn
          (check "quote-string utf8 :shell-escape-always"
                 (consutils.common:quote-string cafe :shell-escape-always)
                 "'cafÃ©'")
          (check "quote-string utf8 :shell-escape"
                 (consutils.common:quote-string cafe :shell-escape)
                 "cafÃ©"))
        (check "quote-string C :shell-escape-always"
               (consutils.common:quote-string cafe :shell-escape-always)
               "'caf'$'\\303\\251'")))
  ;; Verify other quote-string styles remain unaffected.
  (let ((sample (consutils.common:to-octets (format nil "a~cb" #\Tab))))
    (check "quote-string :c" (consutils.common:quote-string sample :c)
           "\"a\\tb\"")
    (check "quote-string :c-maybe"
           (consutils.common:quote-string sample :c-maybe) "\"a\\tb\"")
    (check "quote-string :escape" (consutils.common:quote-string sample :escape)
           "a\\tb")
    (check "quote-string :literal"
           (consutils.common:quote-string (consutils.common:to-octets "abc")
                                          :literal)
           "abc"))
  (format t "quoting-tests: ~d passed, ~d failed~%" *passed* *failed*)
  (zerop *failed*))

(sb-ext:exit :code (if (run-tests) 0 1))
