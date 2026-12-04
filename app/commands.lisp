;;;; The commands of the application, in the table of `clairn COMMAND`.

(defpackage :clairn-app/commands
  (:use :cl :clairn/util)
  (:import-from :clairn #:define-command #:*scripting*)
  (:import-from :clairn-app/window #:run-browser)
  (:import-from :clairn-app/script #:run-browser-script))

(in-package :clairn-app/commands)

(define-command "open" (url &rest script)
  "open URL: show the page in a window.  open URL COMMAND...: drive the
browser without a window (click X Y, scroll DY, back, forward, screenshot FILE,
print-url ...; see RUN-BROWSER-SCRIPT)"
  (if script
      (run-browser-script url script :scripting *scripting*)
      (run-browser url :scripting *scripting*)))
