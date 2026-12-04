;;;; stele.asd — Stele's GUI framework (stele/ui/; it was clysm's ui/), modelled
;;;; on CAPI and CLIM: interfaces, panes, layouts, commands, presentations,
;;;; dialogs and drawings over components and state.  An application uses the
;;;; package STELE/UI.  The framework has no backend; one of these adds it:
;;;;
;;;;   stele          the framework without a backend (SBCL and clysm)
;;;;   stele/sexp     + the S-expression backend (tests)
;;;;   stele/dom      + the backend for the browser's DOM (clysm: WebAssembly)
;;;;   stele/desktop  + the desktop application in Electron (clysm)
;;;;   stele/editor   the code editor, a pane of the framework (STELE/EDITOR)
;;;;   stele/dev      running a project from a REPL on SBCL, with Clairn's
;;;;                  backend: (stele/dev:run "notes") (stele/dev.lisp)
;;;;
;;;; Clairn's backend, which draws an application in a native window, is
;;;; clairn/stele (clairn.asd).  docs/stele/ is the manual.

;;; An application that is a package-inferred-system uses the package
;;; STELE/UI: ASDF infers the system stele from (:use #:stele/ui).
(register-system-packages "stele" '(#:stele/ui))

(defsystem "stele"
  :description "Stele's GUI framework, without a backend"
  :pathname "stele/ui/"
  :serial t
  :components ((:file "ui") (:file "command") (:file "present") (:file "pane")
               (:file "dialog") (:file "graphics") (:file "stream")
               (:static-file "ui.css")))

(defsystem "stele/sexp"
  :description "The framework with the backend of S-expressions (for tests)"
  :depends-on ("stele")
  :pathname "stele/ui/"
  :components ((:file "sexp")))

(defsystem "stele/dom"
  :description "The framework with the backend of the browser's DOM (clysm)"
  :depends-on ("stele")
  :pathname "stele/ui/"
  :components ((:file "dom")))

(defsystem "stele/desktop"
  :description "The framework in the desktop application (Electron; clysm)"
  :depends-on ("stele/dom")
  :pathname "stele/ui/"
  :components ((:file "desktop")))

(defsystem "stele/editor"
  :description "The code editor, a pane of the framework"
  :depends-on ("stele")
  :pathname "stele/ui/editor/"
  :serial t
  :components ((:file "buffer") (:file "syntax") (:file "commands") (:file "view")
               (:static-file "editor.css")))

(defsystem "stele/dev"
  :description "Running a project of Stele from a REPL on SBCL: (stele/dev:run \"notes\")"
  :depends-on ("clairn/stele")
  :pathname "stele/"
  :serial t
  :components ((:file "project") (:file "dev")))
