;;;; clairn/regex against V8: tests/data/regex-cases.json, made by
;;;; scripts/gen-regex-tests.js.

(defpackage :clairn-tests/regex/cases
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/regex #:compile-regex #:regex #:regex-match #:regex-syntax-error)
  (:import-from :clairn/encoding)
  (:import-from :clairn/json)
  (:import-from :clairn/platform)
  (:export #:utf16)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; regex.lisp (which imports them from here).
  (:export #:match))

(in-package :clairn-tests/regex/cases)

(defun utf16 (string)
  "STRING with each character outside the BMP as a surrogate pair."
  (if (every (lambda (c) (< (char-code c) #x10000)) string)
      string
      (let ((out (make-buffer)))
        (loop for ch across string
              for c = (char-code ch)
              do (cond ((< c #x10000) (buffer-push ch out))
                       (t (let ((v (- c #x10000)))
                            (buffer-push (code-char (+ #xD800 (ash v -10))) out)
                            (buffer-push (code-char (+ #xDC00 (logand v #x3FF))) out)))))
        (buffer-string out))))

(defun v8-cases (&optional (file "tests/data/regex-cases.json"))
  (let ((json (clairn/json:parse-json
               (clairn/encoding:decode-utf8
                (clairn/platform:read-file-octets file)))))
    (values (map 'vector #'utf16 (clairn/json:json-get json "inputs"))
            (clairn/json:json-get json "cases"))))

(defun run-case (pattern flags input last-index)
  "What clairn/regex answers, in the form of the file."
  (handler-case
      (let ((regex (compile-regex pattern flags)))
        (if (null input)
            "ok"
            (let ((match (regex-match regex input last-index
                                      :sticky (and (find #\y flags) t))))
              (if match (coerce match 'list) :null))))
    (regex-syntax-error () "error")))

(defparameter *v8-differs*
  '(;; V8 13.6 folds a one-character \\q{} with the i flag but then matches
    ;; only the folded character: /[\\q{A}]/iv matches "a" and not "A".
    "[\\q{a}]" "[^\\q{a}]" "[\\q{a|}]" "[\\q{\\-}]" "[\\q{(}]" "[\\q{[}]"
    "[\\w--\\q{_}]"
    ;; V8 13.6: inside (?i:) of a pattern with u or v and without i, the
    ;; characters U+017F, U+212A and U+1E9E match only themselves.
    "(?i:\\u017f)")
  "Patterns of the corpus on which V8 does not follow ECMA-262; clairn/regex
does.  They are compared only when the flags have no i (first group) or
never (second).

Random patterns (gen-regex-tests.js --fuzz 150000 --seed 23) show more of
V8 13.6 around the modifiers, none of them in the corpus: with u, \\w, \\W
and \\b take the meaning they have with i in the whole pattern as soon as
it has a (?i:) somewhere (/(?i:b)x|\\W/u does not match U+212A); with v
and i, a class after a (?-i:) matches as if without i (/(?-i:c)|[ab]/iv
does not match \"A\"); and the interpreter and the compiled code of V8
disagree on some patterns with a backreference inside (?i:).")

(defun v8-differs-p (pattern flags)
  (and (member pattern *v8-differs* :test #'string=)
       (or (find #\i flags) (search "(?i:" pattern))))

(deftest v8-cases-agree
  (multiple-value-bind (inputs cases) (v8-cases)
    (let ((count 0) (failures 0))
      (dolist (c cases)
        (destructuring-bind (pattern flags input last-index expected) c
          (unless (v8-differs-p pattern flags) (incf count))
          (let* ((pattern (utf16 pattern))
                 (input (if (eq input :null) nil (aref inputs input)))
                 (got (handler-case (run-case pattern flags input last-index)
                        (error (e) (format nil "~A" e)))))
            (unless (or (equal got expected) (v8-differs-p pattern flags))
              (incf failures)
              (when (<= failures 60)
                (format t "~&  /~A/~A on ~S at ~D~%    expected ~S~%    got      ~S~%"
                        pattern flags input last-index expected got))))))
      (format t "~&  ~D cases of V8, ~D differ~%" count failures)
      (is (> count 1500))
      (is-equal 0 failures))))
