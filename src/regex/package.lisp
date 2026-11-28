;;;; ECMAScript regular expressions (ECMA-262 RegExp, with Annex B).
;;;;
;;;; Strings are JavaScript strings: Lisp strings whose characters are UTF-16
;;;; code units (every char-code below #x10000; a character outside the BMP
;;;; is two characters, a surrogate pair).  Patterns and subjects alike.
;;;; Indexes are indexes of code units.
;;;;
;;;; (compile-regex pattern flags) => regex
;;;;     PATTERN and FLAGS are strings (FLAGS of the letters d g i m s u v y).
;;;;     Signals REGEX-SYNTAX-ERROR (a condition with REGEX-ERROR-MESSAGE)
;;;;     where `new RegExp(pattern, flags)` throws a SyntaxError.
;;;;
;;;; (regex-match regex string start &key sticky) => NIL or a simple-vector
;;;;     Searches STRING for the first match that begins at START or later;
;;;;     with :STICKY T the match must begin exactly at START.  STICKY
;;;;     defaults to whether REGEX has the y flag.  (The g flag changes
;;;;     nothing here: the caller keeps lastIndex.)
;;;;     The result has two fixnums for each group, group 0 being the whole
;;;;     match: element 2i is the start and element 2i+1 the end of group i,
;;;;     both -1 when the group did not take part.  Its length is
;;;;     2 * (1 + (regex-group-count regex)).
;;;;     A match that would need more than *BACKTRACK-LIMIT* entries of the
;;;;     backtracking stack signals REGEX-BACKTRACK-LIMIT-EXCEEDED; nothing
;;;;     overflows the Lisp stack.
;;;;
;;;; (regex-group-count regex) => the number of capture groups (without 0)
;;;; (regex-group-names regex) => ((name index ...) ...), in the order the
;;;;     names first appear; a name has several indexes when the pattern
;;;;     repeats it in different alternatives (at most one of them matched).
;;;; (regex-source regex) (regex-flags regex) => the strings given
;;;; (regex-flag-p regex char) => true if FLAGS had CHAR, e.g. #\g
;;;;
;;;; Files: unicode-data.lisp (generated tables), unicode.lisp (character
;;;; sets, properties, case), parser.lisp (pattern -> tree), compiler.lisp
;;;; (tree -> program of a backtracking machine), matcher.lisp (the machine
;;;; and the search).

(defpackage :clairn.regex
  (:use :cl :clairn.util)
  (:export #:compile-regex #:regex-match
           #:regex #:regex-p
           #:regex-group-count #:regex-group-names
           #:regex-source #:regex-flags #:regex-flag-p
           #:regex-error #:regex-error-message
           #:regex-syntax-error
           #:regex-backtrack-limit-exceeded #:*backtrack-limit*))
