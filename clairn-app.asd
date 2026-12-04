;;;; clairn-app.asd — the files of Clairn's browser application (app/,
;;;; docs/architecture.md), one package for each file (docs/packages.md): the
;;;; system of the package clairn-app/tabs is app/tabs.lisp.  The system
;;;; clairn/app (clairn.asd) depends on them; load that one.

;;; clairn.asd names the systems of the packages of the core (clairn.util,
;;; clairn.browser...) that the files use.
(find-system "clairn" nil)

(defsystem "clairn-app"
  :description "The files of Clairn's browser application (the system clairn/app)"
  :class :package-inferred-system
  :license "MIT"
  :pathname "app/")
