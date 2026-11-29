;;;; Tests of the browser window without a window: BROWSER-EVENT and what
;;;; the page shows afterwards.  Pages come from data: URLs (no network).
;;;; Laying out a page needs fonts: on clysm they come from the canvas of
;;;; the Electron shell, which scripts/test-clysm does not have, so the
;;;; tests are for SBCL only.

(defpackage :clairn.browser.tests
  (:use :cl :clairn.test))

(in-package :clairn.browser.tests)

(defun open-test-browser (html)
  (let ((browser (clairn.browser:make-browser :width 800 :height 600 :scripting t))
        (clairn.script:*console-to-stderr* nil))
    (clairn.browser:browser-navigate browser (concatenate 'string "data:text/html," html))
    (is-equal nil (clairn.browser::browser-error browser))
    (clairn.browser::browser-run-loop browser)
    browser))

(defun browser-js (browser source)
  (clairn.browser:page-eval (clairn.browser:browser-page browser) source))

#-clysm
(deftest sticky-stays-when-scripts-change-the-page-on-scroll
  ;; a scroll listener changes the page, which is laid out again: the
  ;; sticky box stays where it sticks (it did go back to the top)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:3000px'><nav id=side style='position:sticky;top:0;height:50px'>side</nav><p id=mark></p></div><script>addEventListener('scroll', () => { mark.textContent = 'y' + scrollY })</script>")))
    (clairn.browser:browser-event browser '(:wheel 0 500))
    (clairn.browser::browser-run-loop browser)
    (is-equal "y500 side 0"
              (browser-js browser "mark.textContent + ' ' + document.elementFromPoint(10, 10).id + ' ' + side.getBoundingClientRect().top"))))
