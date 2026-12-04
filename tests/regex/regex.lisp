;;;; The interface of clairn.regex, and subjects too long for a stack.

(defpackage :clairn-tests/regex/regex
  (:use :cl :clairn.util :clairn.test)
  (:import-from :clairn-tests/regex/cases #:match #:utf16)
  (:import-from :clairn/regex #:*backtrack-limit* #:compile-regex #:regex
                             #:regex-backtrack-limit-exceeded #:regex-error-message #:regex-flag-p
                             #:regex-flags #:regex-group-count #:regex-group-names #:regex-match
                             #:regex-p #:regex-source #:regex-syntax-error))

(in-package :clairn-tests/regex/regex)

(defun match (pattern flags string &optional (start 0) &rest args)
  (let ((m (apply #'regex-match (compile-regex pattern flags) (utf16 string) start args)))
    (and m (coerce m 'list))))

(deftest api-basics
  (let ((regex (compile-regex "(?<year>\\d{4})-(?<month>\\d\\d)|(x)" "gi")))
    (is (regex-p regex))
    (is-equal 3 (regex-group-count regex))
    (is-equal '(("year" 1) ("month" 2)) (regex-group-names regex))
    (is-equal "(?<year>\\d{4})-(?<month>\\d\\d)|(x)" (regex-source regex))
    (is-equal "gi" (regex-flags regex))
    (is (regex-flag-p regex #\g))
    (is (not (regex-flag-p regex #\y)))
    (is-equal #(3 10 3 7 8 10 -1 -1) (regex-match regex "on 2024-05-17" 0))
    (is-equal #(3 10 3 7 8 10 -1 -1) (regex-match regex "on 2024-05-17" 3))
    (is-equal nil (regex-match regex "on 2024-05-17" 4))
    (is-equal nil (regex-match regex "on 2024-05-17" 0 :sticky t))
    (is-equal #(3 10 3 7 8 10 -1 -1) (regex-match regex "on 2024-05-17" 3 :sticky t))
    (is-equal nil (regex-match regex "abc" 4))
    (is-equal #(1 2 -1 -1 -1 -1 1 2) (regex-match regex "aXb" 0)))
  (is-equal '(("n" 1 2)) (regex-group-names (compile-regex "(?<n>a)|(?<n>b)" "")))
  (is-equal '(0 1) (match "a" "y" "ab"))
  (is-equal nil (match "b" "y" "ab"))
  (is-equal '(1 2) (match "b" "y" "ab" 0 :sticky nil))
  (is-equal '(1 2) (match "b" "y" "ab" 1)))

(deftest syntax-errors
  (dolist (c '(("(" "") ("a**" "") ("[b-a]" "") ("\\" "") ("a" "gg") ("a" "x") ("a" "uv")
               ("(?<n>a)(?<n>b)" "") ("\\k<x>" "u") ("{" "u") ("\\p{Nope}" "u")))
    (is (handler-case (progn (compile-regex (first c) (second c)) nil)
          (regex-syntax-error (e) (stringp (regex-error-message e)))))))

(deftest base-strings
  ;; a subject that is not (simple-array character (*))
  (is-equal #(1 3) (regex-match (compile-regex "b+" "") (coerce "abbc" 'simple-base-string) 0))
  (let ((s (make-array 4 :element-type 'character :adjustable t :initial-contents "abbc")))
    (is-equal #(1 3) (regex-match (compile-regex "b+" "") s 0))))

(defun long-subject (size)
  ;; abab...abc; SIZE is odd
  (let ((s (make-string size)))
    (dotimes (i size) (setf (char s i) (if (evenp i) #\a #\b)))
    (setf (char s (1- size)) #\c)
    s))

(deftest long-subjects
  (let* ((n 1000001) (s (long-subject n)))
    (is-equal (list 0 n (- n 2) (- n 1)) (match "(a|b)*c" "" s))
    (is-equal (list 0 n -1 -1) (match "(?:(a)|b)*c" "" s))
    (is-equal (list 0 n (- n 3) (- n 2)) (match "(?:(a)|b)*bc" "" s))
    (is-equal (list 0 n) (match "[^x]*" "" s))
    (is-equal (list 0 n) (match ".*" "s" s))
    (is-equal (list 0 n) (match ".*" "u" s))
    (is-equal (list 0 n) (match "(?:a|b)*?c" "" s))
    (is-equal (list 0 n) (match "(?:ab)+c|(?:ab)+bc" "" s))
    (is-equal (list 0 n) (match "[^]*?c" "" s))
    (is-equal (list 0 n) (match "(?:[ab]|x)+c$" "" s))
    (is-equal (list 0 n (1- n) n) (match "\\w*(c)" "" s))
    (is-equal (list (1- n) n) (match "(?<=^[ab]*)c" "" s))
    (is-equal (list (1- n) n) (match "(?<=^(?:a|b)*)c" "" s))
    (is-equal (list 0 n) (match "(?=(?:a|b)*c)[^]*" "" s))
    (is-equal nil (match "^(?:a|b)*$" "" s))
    (is-equal (list (1- n) n) (match "c" "" s))
    (is-equal (list (- n 2) n) (match "bc" "" s))))

(deftest backtrack-limit
  (let ((*backtrack-limit* 1000))
    (is (handler-case (progn (match "(a|b)*c" "" (long-subject 100001)) nil)
          (regex-backtrack-limit-exceeded () t))))
  ;; the regex still works afterwards
  (is-equal '(0 3 1 2) (match "(a|b)*c" "" "abc")))

(deftest many-matches
  ;; walking a subject as String.prototype.replace with g does
  (let ((regex (compile-regex "\\b\\w+\\b" "g"))
        (text (with-output-to-string (out)
                (dotimes (i 2000) (format out "word~D, " i))))
        (count 0) (index 0))
    (loop
      (let ((m (regex-match regex text index)))
        (unless m (return))
        (incf count)
        (setf index (if (= (svref m 1) (svref m 0)) (1+ (svref m 1)) (svref m 1)))))
    (is-equal 2000 count)))

(deftest nesting
  (flet ((nested (n open close)
           (with-output-to-string (out)
             (dotimes (i n) (write-string open out))
             (write-string "a" out)
             (dotimes (i n) (write-string close out)))))
    (is-equal '(0 3) (subseq (match (nested 900 "(" ")*") "" "aaa") 0 2))
    (is-equal '(0 0) (match (nested 900 "(?=" ")") "" "aaa"))
    (is (handler-case (progn (compile-regex (nested 100000 "(" ")") "") nil)
          (regex-syntax-error () t)))
    (is (handler-case (progn (compile-regex (nested 100000 "[" "]") "v") nil)
          (regex-syntax-error () t)))))

(deftest slow-patterns-end
  ;; exponential for a backtracking matcher, but small
  (is-equal nil (match "^(a+)+$" "" "aaaaaaaaaaaaaaaaaaab"))
  (is-equal nil (match "(a|aa)+$" "" "aaaaaaaaaaaaaaaaaaaaaab"))
  (is-equal '(0 21 0 20) (match "(a*)*b" "" "aaaaaaaaaaaaaaaaaaaab")))
