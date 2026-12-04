;;;; Tests of clairn/script: the DOM and the Web APIs as scripts see them.
;;;; No network: documents come from strings.  This file has the helpers
;;;; of the other files of tests/script/.

(defpackage :clairn-tests/script/support
  (:use :cl :clairn.test)
  (:import-from :clairn/dom)
  (:import-from :clairn/js)
  (:import-from :clairn/loop)
  (:import-from :clairn/script)
  (:import-from :clairn/url)
  (:export #:js #:js-all #:make-test-window))

(in-package :clairn-tests/script/support)

(defun make-test-window (html &key (url "https://example.com/dir/page.html?q=1#frag"))
  "A window whose document is parsed from HTML with its scripts run, and
the event loop run until it is idle."
  (let* ((document (clairn.dom:make-document :url (clairn.url:parse-url url)))
         (window (clairn.script:make-window document))
         (clairn.script:*console-to-stderr* nil))
    (clairn.script:load-document-with-scripts window html)
    (clairn.loop:run-until-idle (clairn.script:window-loop window) :max-ms 2000)
    window))

(defun js (window source)
  "The value of the script SOURCE in WINDOW as a string; \"!\" and the
message when it throws.  The event loop runs afterwards."
  (let ((clairn.script:*console-to-stderr* nil))
    (prog1 (handler-case (clairn.script:window-eval-string window source)
             (clairn.js:js-condition (c)
               (format nil "!~A" (clairn.js:js-condition-message c))))
      (clairn.loop:run-until-idle (clairn.script:window-loop window) :max-ms 2000))))

(defmacro js-all (html &body pairs)
  "PAIRS: script and expected string, alternating; all in one window for HTML."
  (let ((w (gensym "W")))
    `(let ((,w (make-test-window ,html)))
       ,@(loop for (source expected) on pairs by #'cddr
               collect (if expected
                           `(is-equal ,expected (js ,w ,source))
                           `(js ,w ,source))))))
