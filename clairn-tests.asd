;;;; clairn-tests.asd — the files of the tests (tests/), one package for each
;;;; file (docs/packages.md): the system of the package clairn-tests/js/api
;;;; is tests/js/api.lisp.  The systems of the tests in clairn.asd
;;;; (clairn/js-tests, clairn/tests, clairn/app-tests...) depend on them;
;;;; load those.  The tests of the browser application (tests/app/) and of
;;;; Stele (tests/stele/) are here too: nothing of the core's tests refers
;;;; to them (scripts/lint).

;;; clairn.asd names the systems of the packages of the core (clairn.util,
;;; clairn.test...) that the files use.
(find-system "clairn" nil)

(defsystem "clairn-tests"
  :description "The files of Clairn's tests (the systems clairn/*-tests)"
  :class :package-inferred-system
  :license "MIT"
  :pathname "tests/")
