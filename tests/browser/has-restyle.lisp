;;;; Restyling after a change of the page when the sheets have :has():
;;;; only the elements whose :has() the change can touch are restyled
;;;; again, and the result is that of restyling the whole document.

(in-package :clairn.browser.tests)

(defparameter *has-restyle-sheet*
  "<style>
.card:has(.on) { color: rgb(255, 0, 0) }
li:has(+ .next) { color: rgb(0, 128, 0) }
section:has(> p[data-x]) { color: rgb(0, 0, 255) }
:is(.wrap) a:not(:has(i)) > b { color: rgb(1, 2, 3) }
</style>")

#-(and clysm (not clysm-native))
(defun has-restyle-page (body)
  (let ((page (clairn.browser:load-page
               (test-data-url (clairn.util:concat *has-restyle-sheet* body))
               :width 400 :height 300 :scripting t)))
    (clairn.browser::page-flush page)
    page))

#-(and clysm (not clysm-native))
(defun has-restyle-colors (page)
  "The color of every element of PAGE with an id, as (id . color)."
  (let ((colors '()))
    (clairn.dom:do-descendants (node (clairn.browser:page-document page))
      (when (and (clairn.dom:element-p node) (clairn.dom:get-attribute node "id"))
        (push (cons (clairn.dom:get-attribute node "id")
                    (clairn.browser:page-eval
                     page (format nil "getComputedStyle(document.getElementById('~A')).color"
                                  (clairn.dom:get-attribute node "id"))))
              colors)))
    (nreverse colors)))

#-(and clysm (not clysm-native))
(defun has-restyle-check (page script)
  "Run SCRIPT in PAGE and flush: whether the restyle was not of the whole
document, and whether the colors are those of a whole restyle."
  (clairn.browser:page-eval page script)
  (let ((full (clairn.browser::page-style-dirty page)))
    (clairn.browser::page-flush page)
    (let ((incremental (has-restyle-colors page)))
      (clairn.browser::restyle-page page)
      (values (not full) (equal incremental (has-restyle-colors page)) incremental))))

#-(and clysm (not clysm-native))
(deftest has-restyle-touches-only-related-changes
  (let ((clairn.script:*console-to-stderr* nil)
        (body "<div class=card id=c><span id=s>x</span></div><div class=other id=o></div>
<ul><li id=l1>a</li><li id=l2>b</li></ul>
<section id=sec><p id=p>p</p></section>
<div class=wrap id=w><a id=a><b id=b>b</b></a></div>"))
    (flet ((check (script expected-colors)
             (let ((page (has-restyle-page body)))
               (multiple-value-bind (partial same colors) (has-restyle-check page script)
                 (is partial)
                 (is same)
                 (loop for (id . color) in expected-colors
                       do (is-equal color (cdr (assoc id colors :test #'string=))))))))
      ;; a class named in :has()
      (check "s.className = 'on'" '(("c" . "rgb(255, 0, 0)") ("s" . "rgb(255, 0, 0)")))
      ;; a class not named in :has()
      (check "o.className = 'unrelated'" '(("c" . "rgb(0, 0, 0)")))
      ;; a sibling after
      (check "l2.className = 'next'" '(("l1" . "rgb(0, 128, 0)") ("l2" . "rgb(0, 0, 0)")))
      ;; an attribute named in :has()
      (check "p.setAttribute('data-x', '1')" '(("sec" . "rgb(0, 0, 255)")))
      ;; a child inserted and removed
      (check "s.appendChild(document.createElement('span')).className = 'on'"
             '(("c" . "rgb(255, 0, 0)")))
      (check "a.appendChild(document.createElement('i'))" '(("b" . "rgb(0, 0, 0)")))
      (check "c.removeChild(s); o.appendChild(document.createElement('em')).className = 'on'"
             '(("c" . "rgb(0, 0, 0)"))))))
