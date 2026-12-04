;;;; Text composed with an input method (src/script/composition.lisp).  The
;;;; events, values and carets expected are those of Chrome, driven through
;;;; the DevTools protocol (Input.imeSetComposition, Input.insertText).

(defpackage :clairn-tests/script/composition
  (:use :cl :clairn.test)
  (:import-from :clairn-tests/script/support #:js #:make-test-window)
  (:import-from :clairn/dom)
  (:import-from :clairn/script))

(in-package :clairn-tests/script/composition)

(defparameter *composition-page*
  "<!doctype html><body><input id=i value=ab><textarea id=t>xy</textarea><div id=d contenteditable>pq</div><div id=e contenteditable></div><input id=o>
<script>var log = [];
for (const id of ['i', 't', 'd', 'e']) { const e = document.getElementById(id);
  for (const type of ['keydown', 'keypress', 'keyup', 'compositionstart', 'compositionupdate', 'compositionend', 'beforeinput', 'input'])
    e.addEventListener(type, ev => log.push(type + ':' + ev.data + (ev.inputType ? ':' + ev.inputType + ':' + ev.isComposing + ':' + ev.cancelable : '')
                                            + '|' + (e.value ?? e.innerHTML) + (type == 'input' && e.value != null ? ',' + e.selectionStart : ''))) }
function take() { return log.splice(0).join(' ') }</script></body>")

(defun composition-window ()
  (let ((w (make-test-window *composition-page*)))
    (js w "var i = document.getElementById('i'), t = document.getElementById('t'), d = document.getElementById('d'), e = document.getElementById('e')")
    w))

(deftest composition-in-a-text-field
  ;; typing "k", "か", "かん", converting to "漢" (the caret after its first
  ;; character) and committing it, between "a" and "b"
  (let ((w (composition-window)))
    (js w "i.focus(); i.setSelectionRange(1, 1)")
    (is (clairn.script:user-compose w "k" :caret 1))
    (is (clairn.script:composing-p w))
    (is-equal "compositionstart:|ab compositionupdate:k|ab beforeinput:k:insertCompositionText:true:false|ab input:k:insertCompositionText:true:false|akb,2"
              (js w "take()"))
    (clairn.script:user-compose w "か" :caret 1)
    ;; (the same again: nothing)
    (is (not (clairn.script:user-compose w "か" :caret 1)))
    (clairn.script:user-compose w "かん" :caret 2)
    (is-equal "compositionupdate:か|akb beforeinput:か:insertCompositionText:true:false|akb input:か:insertCompositionText:true:false|aかb,2 compositionupdate:かん|aかb beforeinput:かん:insertCompositionText:true:false|aかb input:かん:insertCompositionText:true:false|aかんb,3"
              (js w "take()"))
    (clairn.script:user-compose w "漢" :caret 1)
    (is-equal "aかんb" (js w "log.length ? log[0].split('|')[1] : ''"))
    (js w "take()")
    ;; (the text that the input method commits takes its place: once)
    (is (clairn.script:user-type-text w "漢"))
    (is-equal "compositionupdate:漢|a漢b beforeinput:漢:insertCompositionText:true:false|a漢b input:漢:insertCompositionText:true:false|a漢b,2 compositionend:漢|a漢b"
              (js w "take()"))
    (is (not (clairn.script:composing-p w)))
    (is-equal "a漢b 2,2" (js w "i.value + ' ' + i.selectionStart + ',' + i.selectionEnd"))
    ;; an empty preedit when nothing is composed does nothing
    (is (not (clairn.script:user-compose w "")))
    (is-equal "" (js w "take()"))
    ;; what is typed after is typed as before
    (clairn.script:user-type-text w "c")
    (is-equal "a漢cb" (js w "i.value"))))

(deftest composition-canceled
  ;; an empty preedit takes the text away (as Chrome: the data of input is
  ;; null); so does Escape; the other keys are the input method's
  (let ((w (composition-window)))
    (js w "t.focus(); t.setSelectionRange(1, 1)")
    (clairn.script:user-compose w "か")
    (js w "take()")
    (is (clairn.script:user-compose w "" :caret 0))
    (is-equal "compositionupdate:|xかy beforeinput::insertCompositionText:true:false|xかy input:null:insertCompositionText:true:false|xy,1 compositionend:|xy"
              (js w "take()"))
    (is (not (clairn.script:composing-p w)))
    (clairn.script:user-compose w "ん")
    (js w "take()")
    (is (clairn.script:user-key w :backspace))
    (is-equal "xんy" (js w "t.value"))
    (is (clairn.script:user-key w :escape))
    (is-equal "compositionupdate:|xんy beforeinput::insertCompositionText:true:false|xんy input:null:insertCompositionText:true:false|xy,1 compositionend:|xy"
              (js w "take()"))
    (is-equal "xy 1" (js w "t.value + ' ' + t.selectionStart"))
    ;; the keys are the page's again
    (clairn.script:user-key w :backspace)
    (is-equal "y" (js w "t.value"))
    ;; what is composed goes over the selection
    (js w "t.value = 'abcd'; t.setSelectionRange(1, 3); take()")
    (clairn.script:user-compose w "x")
    (is-equal "axd 2" (js w "t.value + ' ' + t.selectionStart"))
    (clairn.script:user-cancel-composition w)
    (is-equal "ad" (js w "t.value"))))

(deftest composition-kept-when-the-focus-goes
  ;; as Chrome: the text stays, compositionend only
  (let ((w (composition-window)))
    (js w "i.focus(); i.setSelectionRange(1, 1)")
    (clairn.script:user-compose w "かん")
    (js w "take(); document.getElementById('o').focus()")
    (is-equal "compositionend:かん|aかんb" (js w "take()"))
    (is (not (clairn.script:composing-p w)))
    (clairn.script:user-type-text w "z")
    (is-equal "aかんb z" (js w "i.value + ' ' + document.getElementById('o').value"))))

(deftest composition-in-an-editing-host
  (let ((w (composition-window)))
    (js w "d.focus(); getSelection().collapse(d.firstChild, 1)")
    (clairn.script:user-compose w "か")
    (clairn.script:user-compose w "かな")
    (is-equal "compositionstart:|pq compositionupdate:か|pq beforeinput:か:insertCompositionText:true:false|pq input:か:insertCompositionText:true:false|pかq compositionupdate:かな|pかq beforeinput:かな:insertCompositionText:true:false|pかq input:かな:insertCompositionText:true:false|pかなq"
              (js w "take()"))
    (multiple-value-bind (node start end) (clairn.script:composition-spans w)
      (is (clairn.dom:text-p node))
      (is-equal '(1 3) (list start end)))
    (clairn.script:user-type-text w "仮名")
    (is-equal "compositionupdate:仮名|pかなq beforeinput:仮名:insertCompositionText:true:false|pかなq input:仮名:insertCompositionText:true:false|p仮名q compositionend:仮名|p仮名q"
              (js w "take()"))
    (is-equal "3" (js w "getSelection().anchorOffset"))
    ;; canceled: as it was
    (clairn.script:user-compose w "か")
    (clairn.script:user-compose w "")
    (is-equal "p仮名q" (js w "d.innerHTML"))
    ;; in an empty one: a line break stays, as Chrome
    (js w "e.focus(); take()")
    (clairn.script:user-compose w "あ")
    (is-equal "あ" (js w "take(); e.innerHTML"))
    (clairn.script:user-compose w "")
    (is-equal "compositionupdate:|あ beforeinput::insertCompositionText:true:false|あ input:null:insertCompositionText:true:false|<br> compositionend:|<br>"
              (js w "take()"))))
