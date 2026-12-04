;;;; Restyling after a change of the page when the sheets have :has():
;;;; only the elements whose :has() the change can touch are restyled
;;;; again, and the result is that of restyling the whole document.

(defpackage :clairn-tests/browser/has-restyle
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window #:test-data-url)
  (:import-from :clairn/browser)
  (:import-from :clairn/browser/loader)
  (:import-from :clairn/dom)
  (:import-from :clairn/script)
  (:import-from :clairn/util))

(in-package :clairn-tests/browser/has-restyle)

(defparameter *has-restyle-sheet*
  "<style>
.card:has(.on) { color: rgb(255, 0, 0) }
li:has(+ .next) { color: rgb(0, 128, 0) }
section:has(> p[data-x]) { color: rgb(0, 0, 255) }
:is(.wrap) a:not(:has(i)) > b { color: rgb(1, 2, 3) }
</style>")

#-(and clysm (not clysm-native))
(defun has-restyle-page (body)
  (let ((page (clairn/browser:load-page
               (test-data-url (clairn/util:concat *has-restyle-sheet* body))
               :width 400 :height 300 :scripting t)))
    (clairn/browser::page-flush page)
    page))

#-(and clysm (not clysm-native))
(defun has-restyle-colors (page)
  "The color of every element of PAGE with an id, as (id . color)."
  (let ((colors '()))
    (clairn/dom:do-descendants (node (clairn/browser:page-document page))
      (when (and (clairn/dom:element-p node) (clairn/dom:get-attribute node "id"))
        (push (cons (clairn/dom:get-attribute node "id")
                    (clairn/browser:page-eval
                     page (format nil "getComputedStyle(document.getElementById('~A')).color"
                                  (clairn/dom:get-attribute node "id"))))
              colors)))
    (nreverse colors)))

#-(and clysm (not clysm-native))
(defun has-restyle-check (page script)
  "Run SCRIPT in PAGE and flush: whether the restyle was not of the whole
document, and whether the colors are those of a whole restyle."
  (clairn/browser:page-eval page script)
  (let ((full (clairn/browser/loader::page-style-dirty page)))
    (clairn/browser::page-flush page)
    (let ((incremental (has-restyle-colors page)))
      (clairn/browser::restyle-page page)
      (values (not full) (equal incremental (has-restyle-colors page)) incremental))))

#-(and clysm (not clysm-native))
(deftest has-restyle-touches-only-related-changes
  (let ((clairn/script:*console-to-stderr* nil)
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

;;; Restyling without :has(): a change that no selector looks at above its
;;; subject restyles the children of the element only where a parent's
;;; style changed; a child inserted where only the children's places count
;;; restyles the children of the parent.

(defparameter *context-restyle-sheet*
  "<style>
.red { color: rgb(9, 9, 9) }
.ctx .in { color: rgb(0, 128, 0) }
.wrap > :first-child .deep { color: rgb(0, 0, 255) }
li:first-child { color: rgb(1, 2, 3) }
[data-c] span { color: rgb(4, 5, 6) }
</style>")

#-(and clysm (not clysm-native))
(deftest context-restyle-matches-the-whole-restyle
  (let ((clairn/script:*console-to-stderr* nil)
        (body "<div id=d><span id=ds>t</span></div>
<div id=c><p class=in id=cin>x</p></div>
<div class=wrap id=wr><div id=w1><i class=deep id=deep1>a</i></div><div id=w2><i class=deep id=deep2>b</i></div></div>
<ul id=ul><li id=li1>1</li><li id=li2>2</li></ul>
<div id=a><span id=as>s</span></div>"))
    (flet ((check (script expected-colors)
             (let ((page (clairn/browser:load-page
                          (test-data-url (clairn/util:concat *context-restyle-sheet* body))
                          :width 400 :height 300 :scripting t)))
               (clairn/browser::page-flush page)
               (multiple-value-bind (partial same colors) (has-restyle-check page script)
                 (is partial)
                 (is same)
                 (loop for (id . color) in expected-colors
                       do (is-equal color (cdr (assoc id colors :test #'string=))))))))
      ;; a class of the subject only: the children inherit
      (check "d.className = 'red'" '(("d" . "rgb(9, 9, 9)") ("ds" . "rgb(9, 9, 9)")))
      ;; a class above the subject
      (check "c.className = 'ctx'" '(("cin" . "rgb(0, 128, 0)")))
      ;; an attribute above the subject
      (check "a.setAttribute('data-c', '1')" '(("as" . "rgb(4, 5, 6)")))
      ;; the place of a child counts for its descendants
      (check "wr.insertBefore(document.createElement('div'), w1)"
             '(("deep1" . "rgb(0, 0, 0)") ("deep2" . "rgb(0, 0, 0)")))
      (check "wr.removeChild(w1)" '(("deep2" . "rgb(0, 0, 255)")))
      ;; the place of a child counts for itself
      (check "ul.insertBefore(document.createElement('li'), li1)"
             '(("li1" . "rgb(0, 0, 0)") ("li2" . "rgb(0, 0, 0)")))
      (check "ul.removeChild(li1)" '(("li2" . "rgb(1, 2, 3)"))))))

;;; :focus-within: a focus that moves restyles only the elements that the
;;; compounds with :focus-within can be about.

#-(and clysm (not clysm-native))
(deftest focus-within-restyles-its-compounds-only
  (let ((clairn/script:*console-to-stderr* nil))
    (flet ((page-with (sheet)
             (let ((page (clairn/browser:load-page
                          (test-data-url
                           (clairn/util:concat
                            "<style>" sheet "</style>
<div class=menu id=m><button id=b1>a</button><span id=s>s</span></div>
<div id=o><input id=i></div>"))
                          :width 400 :height 300 :scripting t)))
               (clairn/browser::page-flush page)
               page)))
      (let ((page (page-with ".menu:focus-within > span { color: rgb(255, 0, 0) }")))
        ;; (focus in the menu, then out of it)
        (dolist (script '("b1.focus()" "i.focus()" "b1.focus()"))
          (multiple-value-bind (partial same colors) (has-restyle-check page script)
            (is partial)
            (is same)
            (is-equal (if (string= script "i.focus()") "rgb(0, 0, 0)" "rgb(255, 0, 0)")
                      (cdr (assoc "s" colors :test #'string=))))))
      ;; a :focus-within about any element: the whole document
      (let ((page (page-with ":focus-within > span { color: rgb(255, 0, 0) }")))
        (multiple-value-bind (partial same) (has-restyle-check page "b1.focus()")
          (is (not partial))
          (is same))))))
