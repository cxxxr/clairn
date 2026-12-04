;;;; The adapter to the regular expression engine (clairn/regex).
;;;; Everything the engine needs from it goes through this file.

(defpackage :clairn/js/regex-adapter
  (:use :cl :clairn/util)
  (:import-from :clairn/regex)
  (:import-from :clairn/js/lexer #:js-syntax-error)
  (:import-from :clairn/js/function #:throw-range-error #:throw-syntax-error)
  (:export #:regex-compile-or-syntax-error #:regex-compile-or-throw #:regex-exec
           #:regex-group-count #:regex-group-names))
(in-package :clairn/js/regex-adapter)

(defun regex-compile (pattern flags)
  "Compile PATTERN with FLAGS (strings).  Two values: the compiled regex or
NIL, and the error message when the pattern or the flags are invalid."
  (handler-case (values (clairn/regex:compile-regex pattern flags) nil)
    (clairn/regex:regex-syntax-error (c)
      (values nil (clairn/regex:regex-error-message c)))))

(defun regex-compile-or-syntax-error (pattern flags)
  "For regular expression literals: a compiled regex, or a JS-SYNTAX-ERROR."
  (multiple-value-bind (regex message) (regex-compile pattern flags)
    (or regex
        (error 'js-syntax-error
               :message (format nil "Invalid regular expression: /~A/~A: ~A" pattern flags message)
               :line 0 :column 0 :pos 0))))

(defun regex-compile-or-throw (pattern flags)
  "For the RegExp constructor: a compiled regex, or a thrown SyntaxError."
  (multiple-value-bind (regex message) (regex-compile pattern flags)
    (or regex
        (throw-syntax-error "Invalid regular expression: /~A/~A: ~A" pattern flags message))))

(defun regex-exec (regex string start sticky)
  "Match REGEX against the simple string STRING from START.  NIL, or a
simple vector with the start and end of each group (-1 when unmatched)."
  (handler-case (clairn/regex:regex-match regex string start :sticky sticky)
    (clairn/regex:regex-backtrack-limit-exceeded ()
      (throw-range-error "Regular expression too complex: backtracking limit exceeded"))))

(defun regex-group-count (regex) (clairn/regex:regex-group-count regex))
(defun regex-group-names (regex) (clairn/regex:regex-group-names regex))
