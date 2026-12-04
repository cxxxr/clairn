;;;; Events: dispatch, listeners, default actions, the user's input.

(defpackage :clairn-tests/script/events
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/support #:js #:js-all #:make-test-window)
  (:import-from :clairn/dom)
  (:import-from :clairn/script)
  (:import-from :clairn/script/html))

(in-package :clairn-tests/script/events)

(defparameter *event-page*
  "<!doctype html><body><div id=outer><p id=inner><a id=link href='#x'>link</a>
<input id=cb type=checkbox><input id=txt><label id=lab for=cb>label</label>
<button id=b onclick='log.push(\"attr:\" + event.type + (this === event.currentTarget))'>b</button></p></div>
<form id=f><input id=fi name=n><input type=submit id=sub></form>
<script>var log = [];</script></body>")

(deftest event-dispatch
  (js-all *event-page*
    "var outer = document.getElementById('outer'), inner = document.getElementById('inner'), link = document.getElementById('link'); typeof log" "object"
    "outer.addEventListener('ping', e => log.push('outer-capture' + e.eventPhase), true);
     outer.addEventListener('ping', e => log.push('outer-bubble' + e.eventPhase));
     inner.addEventListener('ping', e => log.push('inner' + e.eventPhase + (e.target === inner) + (e.currentTarget === inner)));
     window.addEventListener('ping', e => log.push('window' + e.eventPhase));
     inner.dispatchEvent(new Event('ping', {bubbles: true})) + ':' + log.join()"
    "true:outer-capture1,inner2truetrue,outer-bubble3,window3"
    "log = []; inner.dispatchEvent(new Event('ping')); log.join()" "outer-capture1,inner2truetrue"
    "log = []; var stop = e => e.stopPropagation(); inner.addEventListener('ping', stop); inner.dispatchEvent(new Event('ping', {bubbles: true})); inner.removeEventListener('ping', stop); log.join()"
    "outer-capture1,inner2truetrue"
    "log = []; var once = () => log.push('once'); inner.addEventListener('q', once, {once: true}); inner.dispatchEvent(new Event('q')); inner.dispatchEvent(new Event('q')); log.join()" "once"
    "var ev = new Event('c', {cancelable: true}); inner.addEventListener('c', e => e.preventDefault()); inner.dispatchEvent(ev) + ',' + ev.defaultPrevented" "false,true"
    "var ev2 = new Event('c'); inner.dispatchEvent(ev2) + ',' + ev2.defaultPrevented" "true,false"
    "var ce = new CustomEvent('x', {detail: {a: 1}}); ce.detail.a + ce.type + (ce instanceof Event) + ce.isTrusted" "1xtruefalse"
    "var me = new MouseEvent('click', {clientX: 5, button: 1, ctrlKey: true, bubbles: true}); me.clientX + ',' + me.button + ',' + me.ctrlKey + ',' + me.bubbles + ',' + (me instanceof UIEvent)" "5,1,true,true,true"
    "var ke = new KeyboardEvent('keydown', {key: 'Enter', keyCode: 13}); ke.key + ke.keyCode + ke.which" "Enter1313"
    "log = []; inner.onclick = e => log.push('prop'); inner.click(); typeof inner.onclick + log.join()" "functionprop"
    "inner.onclick = null; log = []; document.getElementById('b').click(); log.join()" "attr:clicktrue"
    "var handler = {handleEvent(e) { log.push('object' + (this === handler)) }}; log = []; inner.addEventListener('h', handler); inner.dispatchEvent(new Event('h')); log.join()" "objecttrue"
    "var ac = new AbortController(); log = []; inner.addEventListener('s', () => log.push('s'), {signal: ac.signal}); inner.dispatchEvent(new Event('s')); ac.abort(); inner.dispatchEvent(new Event('s')); log.join() + ac.signal.aborted" "strue"
    "var et = new EventTarget(); log = []; et.addEventListener('z', e => log.push(e.target === et)); et.dispatchEvent(new Event('z')); log.join()" "true"
    "log = []; window.onerror = (m) => { log.push('onerror'); return true }; setTimeout(() => { throw new Error('boom') }, 0); 'ok'" "ok"
    "log.join()" "onerror"
    ;; as Chrome: lineno and colno are where it was thrown
    "log = []; window.onerror = (m, s, l, c) => { log.push(l + ':' + c); return true }; function deep() {
    null.x }
setTimeout(() => deep(), 0); window.addEventListener('error', e => log.push(e.lineno + '/' + e.colno)); 'ok'" "ok"
    "log.join()" "2:10,2/10"))

(deftest default-actions
  (js-all *event-page*
    "var cb = document.getElementById('cb'); log = []; cb.addEventListener('click', e => log.push('click' + cb.checked)); cb.addEventListener('change', e => log.push('change' + cb.checked)); cb.click(); log.join()"
    "clicktrue,changetrue"
    "log = []; var prevent = e => e.preventDefault(); cb.addEventListener('click', prevent); cb.click(); cb.removeEventListener('click', prevent); log.join() + cb.checked" "clickfalsetrue"
    "document.getElementById('lab').click(); cb.checked" "false"
    "log = []; var f = document.getElementById('f'); f.addEventListener('submit', e => { log.push('submit' + (e.submitter && e.submitter.id)); e.preventDefault() }); document.getElementById('sub').click(); log.join()" "submitsub"
    "log = []; f.requestSubmit(); log.join()" "submitnull"
    "log = []; window.addEventListener('hashchange', e => log.push(e.newURL)); document.getElementById('link').click(); location.hash" "#x"
    "log.join()" "https://example.com/dir/page.html?q=1#x"))

(deftest user-input
  (let* ((w (make-test-window *event-page*))
         (document (clairn/script:window-document w))
         (txt (clairn/dom:get-element-by-id document "txt"))
         (cb (clairn/dom:get-element-by-id document "cb")))
    (js w "var txt = document.getElementById('txt'); ['keydown', 'keypress', 'input', 'keyup', 'change', 'focus', 'blur'].forEach(t => txt.addEventListener(t, e => log.push(t + (e.key || ''))))")
    (clairn/script:user-click w txt 10 10)
    (is-equal "true" (js w "document.activeElement === txt"))
    (is (clairn/script:user-type-text w "ab"))
    (is-equal "ab" (clairn/script:control-value txt))
    (is-equal "focus,keydowna,keypressa,input,keyupa,keydownb,keypressb,input,keyupb"
              (js w "log.join()"))
    (js w "log = []")
    (is (clairn/script:user-key w :backspace))
    (is-equal "a" (js w "txt.value"))
    (is (clairn/script:user-key w :enter))
    (is-equal "keydownBackspace,input,keyupBackspace,keydownEnter,keypressEnter,change,keyupEnter"
              (js w "log.join()"))
    (js w "log = []")
    (clairn/script:user-click w cb 10 10)
    (is-equal "blur" (js w "log.join()"))
    (is-equal "true,true" (js w "cb.checked + ',' + (document.activeElement === cb)"))
    (is (clairn/script:control-checked-p cb))))

(deftest select-and-checked-state
  (let* ((w (make-test-window "<!doctype html><body><select id=s><option>A<option>B<option>C</select>
<input id=c type=checkbox checked><input id=u type=checkbox></body>"))
         (document (clairn/script:window-document w))
         (select (clairn/dom:get-element-by-id document "s")))
    (js w "var log = []; var s = document.getElementById('s'); s.addEventListener('change', () => log.push(s.value))")
    ;; a click opens the list; an entry is chosen; the list closes
    (clairn/script:user-click w select 5 5)
    (is (eq select (clairn/script:open-select w)))
    (is-equal '(("A" t nil) ("B" nil nil) ("C" nil nil))
              (clairn/script:select-option-labels select))
    (is (clairn/script:choose-select-option w select 1))
    (is (null (clairn/script:open-select w)))
    ;; the arrow keys choose too
    (clairn/script:user-key w :down)
    (clairn/script:user-key w :down)
    (clairn/script:choose-select-option w select "C")
    (is-equal "B,C|2" (js w "log.join() + '|' + s.selectedIndex"))
    (is-equal "c" (js w "[...document.querySelectorAll(':checked')].filter(e => e.localName == 'input').map(e => e.id).join()"))
    (is-equal "u" (js w "document.getElementById('c').checked = false; document.getElementById('u').checked = true; [...document.querySelectorAll('input:checked')].map(e => e.id).join()"))))

;; Issue #42: after the arrow keys moved in the open list, a click on the
;; select closes the list (as Chrome): the highlighted option is chosen and
;; the highlight goes, and the list does not open again.
(deftest select-click-closes-highlighted-list
  (let* ((w (make-test-window "<!doctype html><body><select id=s><option>A<option>B<option>C</select></body>"))
         (select (clairn/dom:get-element-by-id (clairn/script:window-document w) "s")))
    (js w "var log = []; var s = document.getElementById('s'); s.addEventListener('change', () => log.push(s.value))")
    (clairn/script:user-click w select 5 5)
    (is (eq select (clairn/script:open-select w)))
    (clairn/script:user-key w :down)
    (is-equal '(nil t nil) (mapcar #'second (clairn/script:select-option-labels select)))
    (clairn/script:user-click w select 5 5)
    (is (null (clairn/script:open-select w)))
    (is-equal "B|B" (js w "s.value + '|' + log.join()"))
    (is (null (getf (clairn/dom:node-plist select) :highlight)))
    ;; opened again: the chosen option is the highlighted one
    (clairn/script:user-click w select 5 5)
    (is (eq select (clairn/script:open-select w)))
    (is-equal '(nil t nil) (mapcar #'second (clairn/script:select-option-labels select)))
    (clairn/script:user-key w :up)
    (clairn/script:user-click w select 5 5)
    (is-equal "A|B,A" (js w "s.value + '|' + log.join()"))))

(deftest list-box-ctrl-and-shift-clicks
  ;; as Chrome: in a multiple list box a click chooses one option, Ctrl
  ;; adds or takes away the option clicked, and Shift chooses the options
  ;; from the last one clicked; without multiple, Ctrl and Shift do nothing more
  (let* ((w (make-test-window "<!doctype html><body><select id=s multiple><option>A<option>B<option>C<option>D<option>E</select><select id=t size=3><option>x<option>y<option>z</select></body>"))
         (document (clairn/script:window-document w))
         (options (clairn/script/html::select-options (clairn/dom:get-element-by-id document "s")))
         (single (clairn/script/html::select-options (clairn/dom:get-element-by-id document "t"))))
    (js w "var log = []; s.addEventListener('change', () => log.push([...s.selectedOptions].map(o => o.text).join('')))")
    (flet ((click (option &rest keys)
             (apply #'clairn/script:user-click w option 5 5 keys)))
      (click (nth 1 options))
      (click (nth 3 options) :ctrl t)
      (click (nth 4 options) :ctrl t)
      (click (nth 3 options) :ctrl t)
      (click (nth 2 options) :shift t)
      (click (nth 0 options) :shift t :ctrl t)
      (click (nth 2 options) :shift t :ctrl t)
      (click (nth 2 options))
      (is-equal "B,BD,BDE,BE,CD,ABCD,C" (js w "log.join()"))
      (click (nth 0 single))
      (click (nth 2 single) :ctrl t)
      (click (nth 1 single) :shift t)
      (is-equal "y" (js w "[...t.selectedOptions].map(o => o.text).join('')")))))

(deftest listener-options
  (js-all "<!doctype html><body><div id=d></div></body>"
    "var d = document.getElementById('d'), out = []; window.addEventListener('touchstart', e => { e.preventDefault(); out.push(e.defaultPrevented) }); d.addEventListener('touchstart', e => { e.preventDefault(); out.push(e.defaultPrevented) }); d.dispatchEvent(new Event('touchstart', {bubbles: true, cancelable: true})); out.join()" "true,true"
    "out = []; window.addEventListener('wheel', e => { e.preventDefault(); out.push(e.defaultPrevented) }); window.dispatchEvent(new Event('wheel', {cancelable: true})); out.join()" "false"
    "try { d.addEventListener('x', () => 0, {signal: null}) } catch (e) { e.constructor.name }" "TypeError"))

(deftest caret-and-active
  (let* ((w (make-test-window "<!doctype html><style>#b:active { color: red }</style><body><input id=t value='abcd'><button id=b>B</button><input id=dc type=checkbox disabled></body>"))
         (document (clairn/script:window-document w))
         (txt (clairn/dom:get-element-by-id document "t")))
    (js w "var t = document.getElementById('t'), log = []")
    (clairn/script:user-click w txt 5 5)
    (is-equal "4,4" (js w "t.selectionStart + ',' + t.selectionEnd"))
    (clairn/script:user-key w :left)
    (clairn/script:user-key w :left)
    (clairn/script:user-type-text w "XY")
    (is-equal "abXYcd|4" (js w "t.value + '|' + t.selectionStart"))
    (clairn/script:user-key w :backspace)
    (clairn/script:user-key w :delete)
    (is-equal "abXd|3" (js w "t.value + '|' + t.selectionStart"))
    (clairn/script:user-key w :home)
    (clairn/script:user-type-text w ">")
    (clairn/script:user-key w :end)
    (clairn/script:user-type-text w "<")
    (is-equal ">abXd<" (js w "t.value"))
    (js w "t.setSelectionRange(1, 5)")
    (clairn/script:user-type-text w "-")
    (is-equal ">-<|2" (js w "t.value + '|' + t.selectionEnd"))
    (js w "t.value = 'new'")
    (clairn/script:user-type-text w "!")
    (is-equal "new!" (js w "t.value"))
    ;; :active while the button is down; as Chrome, no more when the
    ;; click (after the release) is handled
    (js w "var b = document.getElementById('b'); b.addEventListener('mousedown', () => log.push(b.matches(':active') + ',' + document.body.matches(':active'))); b.addEventListener('click', () => log.push(b.matches(':active')))")
    (clairn/script:user-click w (clairn/dom:get-element-by-id document "b") 5 5)
    (is-equal "true,true,false|false" (js w "log.join() + '|' + b.matches(':active')"))
    ;; a disabled check box: no click from the user, but a dispatched click toggles it
    (js w "var dc = document.getElementById('dc'); log = []; dc.addEventListener('click', () => log.push('click'))")
    (clairn/script:user-click w (clairn/dom:get-element-by-id document "dc") 5 5)
    (is-equal "|false" (js w "log.join() + '|' + dc.checked"))
    (is-equal "click|true" (js w "dc.dispatchEvent(new MouseEvent('click')); log.join() + '|' + dc.checked"))))

(deftest dialog-show-modal-focus-escape-and-close
  ;; showModal(): the dialog is modal (:modal), takes the focus (its first
  ;; focusable descendant with autofocus), and the rest of the document is
  ;; inert; Escape cancels and closes it, and the focus goes back
  (let* ((w (make-test-window "<!doctype html><body><button id=b>b</button><dialog id=d><p>x</p><button id=c>c</button><input id=t autofocus><form method=dialog><button id=ok value=yes>ok</button><button id=no>no</button></form></dialog><dialog id=e><p>no control</p></dialog><script>var log = []; d.addEventListener('close', () => log.push('close:' + d.returnValue)); d.addEventListener('cancel', () => log.push('cancel'));</script>"))
         (document (clairn/script:window-document w)))
    (is-equal "true,t,true,false"
              (js w "b.focus(); d.showModal(); [d.open, document.activeElement.id, d.matches(':modal'), b.matches(':modal')].join()"))
    (is-equal "nothing,InvalidStateError"
              (js w "var r = []; try { d.showModal(); r.push('nothing') } catch (e) { r.push(e.name) } try { d.show() } catch (e) { r.push(e.name) } r.join()"))
    ;; outside the dialog: no focus, no click
    (is-equal "t" (js w "b.focus(); document.activeElement.id"))
    (js w "b.onclick = () => log.push('b')")
    (clairn/script:user-click w (clairn/dom:get-element-by-id document "b") 5 5)
    (is-equal "t" (js w "log.join() + document.activeElement.id"))
    ;; Escape: cancel, then close; the focus goes back to b
    (is (clairn/script:user-key w :escape))
    (js w "1")                          ; (close is fired by a task)
    (is-equal "cancel,close:|false,b,false"
              (js w "log.join() + '|' + [d.open, document.activeElement.id, d.matches(':modal')].join()"))
    ;; a canceled cancel event keeps it open
    (js w "log = []; d.showModal(); d.addEventListener('cancel', (e) => e.preventDefault(), {once: true})")
    (clairn/script:user-key w :escape)
    (is-equal "cancel|true" (js w "log.join() + '|' + d.open"))
    ;; a form with method=dialog closes it with the value of the button
    (js w "log = []; ok.click()")
    (is-equal "close:yes|false,b" (js w "log.join() + '|' + [d.open, document.activeElement.id].join()"))
    ;; a button without a value leaves the return value
    (js w "log = []; d.showModal(); no.click()")
    (is-equal "close:yes" (js w "log.join()"))
    ;; close(value); show() is not modal, and the page is not inert
    (is-equal "v,false,true"
              (js w "d.show(); d.close('v'); d.show(); var r = [d.returnValue, d.matches(':modal')]; b.focus(); r.push(document.activeElement === b); d.close(); r.join()"))
    ;; with nothing focusable inside, the dialog itself has the focus
    (is-equal "e" (js w "e.showModal(); document.activeElement.id"))
    ;; a modal dialog that leaves the document is no longer modal
    (is-equal "true,false"
              (js w "var ee = e; ee.remove(); document.body.append(ee); [ee.open, ee.matches(':modal')].join()"))))

(deftest dialog-toggle-and-beforetoggle-events
  ;; as Chrome: show(), showModal() and close() fire beforetoggle (it
  ;; cancels the opening) at once and toggle from a task; toggle events
  ;; that are still pending become one
  (js-all "<!doctype html><body><dialog id=d>x</dialog><script>var log = []; for (const t of ['beforetoggle', 'toggle', 'close']) d.addEventListener(t, e => log.push(t + ':' + (e.oldState || '') + '>' + (e.newState || '') + ':' + e.cancelable + ':' + e.constructor.name + ':' + d.open)); d.addEventListener('beforetoggle', e => { if (window.cancelIt && e.newState == 'open') e.preventDefault() });</script>"
    "d.show(); log.push('after show'); d.close(); 1" nil
    "log.join(' ')"
    "beforetoggle:closed>open:true:ToggleEvent:false after show beforetoggle:open>closed:false:ToggleEvent:true close:>:false:Event:false toggle:closed>closed:false:ToggleEvent:false"
    "log = []; d.showModal(); d.close(); d.show(); 1" nil
    "log.join(' ')"
    "beforetoggle:closed>open:true:ToggleEvent:false beforetoggle:open>closed:false:ToggleEvent:true beforetoggle:closed>open:true:ToggleEvent:false close:>:false:Event:true toggle:closed>open:false:ToggleEvent:true"
    "log = []; d.close(); cancelIt = true; d.showModal(); log.push('open=' + d.open); d.show(); log.push('open=' + d.open); 1" nil
    "log.join(' ')"
    "beforetoggle:open>closed:false:ToggleEvent:true beforetoggle:closed>open:true:ToggleEvent:false open=false beforetoggle:closed>open:true:ToggleEvent:false open=false toggle:open>closed:false:ToggleEvent:false close:>:false:Event:false"))

(deftest details-exclusive-accordion
  ;; as Chrome: opening a details closes the others with the same name
  ;; (an exclusive accordion); toggle is a ToggleEvent with the states,
  ;; fired from a task (one for the changes before it runs); a parsed
  ;; open details gets one too; changing the name closes a details
  ;; whose new group has an open one
  (js-all "<!doctype html><body><details name=acc id=x1><summary id=s1>A1</summary>one</details><details name=acc id=x2><summary>A2</summary>two</details><details name=acc id=x3 open><summary>A3</summary>three</details><details name=other id=y1 open><summary>B</summary>b</details><script>var L = []; for (const d of document.querySelectorAll('details')) d.addEventListener('toggle', e => L.push(e.target.id + ':' + e.constructor.name + ':' + e.oldState + '>' + e.newState)); function state() { return L.splice(0).join(' ') + ' | ' + [x1.open, x2.open, x3.open].join() }</script>"
    "1" nil
    "state()" "x3:ToggleEvent:closed>open y1:ToggleEvent:closed>open | false,false,true"
    "s1.click(); 1" nil
    "state()" "x1:ToggleEvent:closed>open x3:ToggleEvent:open>closed | true,false,false"
    "x2.open = true; 1" nil
    "state()" "x2:ToggleEvent:closed>open x1:ToggleEvent:open>closed | false,true,false"
    "x3.open = true; x3.open = false; x3.open = true; 1" nil
    "state()" "x2:ToggleEvent:open>closed x3:ToggleEvent:closed>open | false,false,true"
    "x1.setAttribute('open', ''); x1.name = 'other'; x1.open + ' ' + y1.open" "false true"
    "state()" "x3:ToggleEvent:open>closed x1:ToggleEvent:closed>closed | false,false,false"))

(deftest fragment-navigation-fires-popstate
  ;; as Chrome: going to a fragment (location.hash, a link) fires popstate
  ;; at once with no state (the new entry has none), then hashchange
  (js-all "<!doctype html><body><a id=l href='#two'>two</a><p id=two>2</p><script>var L = []; addEventListener('popstate', e => L.push('pop:' + JSON.stringify(e.state) + ':' + location.hash)); addEventListener('hashchange', e => L.push('hc:' + e.newURL.replace(/.*#/, '#')));</script>"
    "history.replaceState({k: 1}, ''); location.hash = 'aa'; L.push('state:' + JSON.stringify(history.state)); 1" nil
    "L.splice(0).join(' ')" "pop:null:#aa state:null hc:#aa"
    "l.click(); 1" nil
    "L.splice(0).join(' ')" "pop:null:#two hc:#two"
    "location.hash = 'two'; 1" nil
    "L.splice(0).join(' ')" "")
  ;; back or forward to an entry of the document: hashchange only when the
  ;; URLs differ in the fragment alone (not from an entry of pushState
  ;; with another query)
  (let ((w (make-test-window "<!doctype html><script>var L = []; addEventListener('popstate', e => L.push('pop:' + location.search + location.hash)); addEventListener('hashchange', e => L.push('hc'));</script>")))
    (clairn/script:notify-popstate w "https://example.com/dir/page.html?q=1#x" nil)
    (js w "1")
    (is-equal "pop:?q=1#x hc" (js w "L.splice(0).join(' ')"))
    (clairn/script:notify-popstate w "https://example.com/dir/page.html?a=2" nil)
    (js w "1")
    (is-equal "pop:?a=2" (js w "L.splice(0).join(' ')"))))

(deftest keyboard-selection-in-text-controls
  ;; as Chrome: Shift and the keys that move the caret select, from where
  ;; the selection began; Ctrl+A selects all; what is typed replaces the
  ;; selection, Backspace removes it
  (let* ((w (make-test-window "<!doctype html><body><input id=q value='0a1b'><textarea id=t>line1</textarea></body>"))
         (document (clairn/script:window-document w)))
    (flet ((state () (js w "q.value+'|'+q.selectionStart+','+q.selectionEnd+','+q.selectionDirection")))
      (js w "var q = document.getElementById('q'), t = document.getElementById('t')")
      (clairn/script:user-click w (clairn/dom:get-element-by-id document "q") 5 5)
      (clairn/script:user-key w :end)
      (clairn/script:user-key w :left)
      (clairn/script:user-key w :left)
      (clairn/script:user-key w :left :shift t)
      (is-equal "0a1b|1,2,backward" (state))
      (dotimes (i 3) (clairn/script:user-key w :right :shift t))
      (is-equal "0a1b|2,4,forward" (state))
      (clairn/script:user-key w :home :shift t)
      (is-equal "0a1b|0,2,backward" (state))
      (clairn/script:user-type-text w "Z")
      (is-equal "Z1b|1,1,forward" (state))
      (clairn/script:user-key w :end :shift t)
      (clairn/script:user-key w :backspace)
      (is-equal "Z|1,1,forward" (state))
      (clairn/script:user-type-text w "abc")
      (clairn/script:user-key w :a :ctrl t)
      (is-equal "Zabc|0,4,forward" (state))
      (clairn/script:user-type-text w "new")
      (is-equal "new|3,3,forward" (state))
      (clairn/script:user-key w :home)
      (clairn/script:user-key w :right :shift t)
      (clairn/script:user-key w :right)
      (is-equal "new|1,1,forward" (state))
      (clairn/script:user-click w (clairn/dom:get-element-by-id document "t") 5 5)
      (clairn/script:user-key w :a :ctrl t)
      (clairn/script:user-type-text w "x")
      (is-equal "x" (js w "t.value")))))

(defparameter *popover-page*
  "<!doctype html><body><button id=b1 popovertarget=p1>t1</button><form><button id=b2 popovertarget=p2 popovertargetaction=show>t2</button></form><input type=button id=b3 popovertarget=p1 popovertargetaction=hide value=h><div id=p1 popover>popover one <input id=in1 autofocus><div id=p1c popover>child</div></div><div id=p2 popover=manual>manual</div><div id=p3 popover=hint>hint</div><div id=p4 popover=bogus>bogus</div><div id=outside>outside</div><script>var log = []; function st() { return ['p1', 'p1c', 'p2', 'p3'].map(i => i + '=' + document.getElementById(i).matches(':popover-open')).join(',') } for (const p of [p1, p1c, p2, p3]) for (const t of ['beforetoggle', 'toggle']) p.addEventListener(t, e => log.push(p.id + ':' + t + ':' + e.oldState + '>' + e.newState));</script>")

(deftest popover-show-hide-toggle-and-events
  ;; as Chrome: the popover attribute (auto, manual, hint), showPopover(),
  ;; hidePopover(), togglePopover(), :popover-open, the events, and which
  ;; popovers an auto or hint popover closes
  (js-all *popover-page*
    "[p1.popover, p2.popover, p3.popover, p4.popover, outside.popover, b1.popoverTargetElement.id, b1.popoverTargetAction, b3.popoverTargetAction].join()"
    "auto,manual,hint,manual,,p1,toggle,hide"
    "p1.showPopover(); var r = [document.activeElement.id]; try { p1.showPopover(); r.push('ok') } catch (e) { r.push(e.name) } try { outside.showPopover() } catch (e) { r.push(e.name) } r.join()"
    "in1,ok,NotSupportedError"
    "p1c.showPopover(); r = [st()]; p2.showPopover(); r.push(st()); p3.showPopover(); r.push(st()); r.join(' ')"
    "p1=true,p1c=true,p2=false,p3=false p1=true,p1c=true,p2=true,p3=false p1=true,p1c=true,p2=true,p3=true"
    "log.join(' ')"
    "p1:beforetoggle:closed>open p1:toggle:closed>open p1c:beforetoggle:closed>open p2:beforetoggle:closed>open p3:beforetoggle:closed>open p1c:toggle:closed>open p2:toggle:closed>open p3:toggle:closed>open"
    "log = []; [p2.togglePopover(), p2.togglePopover(true), p2.togglePopover(true)].join()"
    "false,true,true"
    "p1.hidePopover(); st()"
    "p1=false,p1c=false,p2=true,p3=true"
    "log.join(' ')"
    "p2:beforetoggle:open>closed p2:beforetoggle:closed>open p2:toggle:open>open p1c:beforetoggle:open>closed p1:beforetoggle:open>closed p1c:toggle:open>closed p1:toggle:open>closed"
    ;; a hint leaves the auto popovers open; an auto popover closes the hints
    "p2.hidePopover(); p3.hidePopover(); p1.showPopover(); p3.showPopover(); r = [st()]; p1.hidePopover(); r.push(st()); p1.showPopover(); r.push(st()); r.join(' ')"
    "p1=true,p1c=false,p2=false,p3=true p1=false,p1c=false,p2=false,p3=true p1=true,p1c=false,p2=false,p3=false"
    ;; a beforetoggle listener cancels the opening
    "p1.hidePopover(); p2.addEventListener('beforetoggle', e => e.preventDefault(), {once: true}); p2.showPopover(); st()"
    "p1=false,p1c=false,p2=false,p3=false"
    ;; a showing popover that leaves the document is hidden
    "p2.showPopover(); var pp = p2; pp.remove(); document.body.append(pp); [pp.matches(':popover-open'), pp.popover].join()"
    "false,manual"))

(defparameter *popover-nesting-page*
  "<!doctype html><body><button id=out>out</button><div popover id=A>A <div popover=hint id=H>H <div popover id=A2>A2 <div popover=hint id=H3>H3</div></div><div popover id=A3>A3</div><div popover=hint id=H2>H2</div><dialog id=DN>in</dialog></div></div><div popover id=B>B</div><div popover=hint id=HB>HB</div><dialog popover id=D>dialog</dialog><dialog id=DO>dialog</dialog><script>function st() { return ['A', 'H', 'A2', 'A3', 'H2', 'H3', 'B', 'HB'].filter(i => document.getElementById(i).matches(':popover-open')).join() } function reset() { for (const e of document.querySelectorAll('[popover]')) if (e.matches(':popover-open')) e.hidePopover(); for (const d of document.querySelectorAll('dialog')) d.close() }</script>")

(deftest popover-hint-nesting
  ;; as Chrome: a hint popover in an auto popover closes with it; a popover
  ;; in a hint popover goes in the hint stack (an unrelated hint closes it,
  ;; an auto popover beside it does not); an unrelated hint stays when an
  ;; auto popover closes
  (js-all *popover-nesting-page*
    "var r = []; function t(f) { reset(); f(); r.push(st()) }
     t(() => { A.showPopover(); H.showPopover(); A.hidePopover() });
     t(() => { A.showPopover(); H.showPopover(); B.showPopover() });
     t(() => { A.showPopover(); H.showPopover(); HB.showPopover() });
     t(() => { A.showPopover(); H.showPopover(); A2.showPopover() });
     t(() => { A.showPopover(); H.showPopover(); A2.showPopover(); H.hidePopover() });
     t(() => { A.showPopover(); H.showPopover(); A2.showPopover(); HB.showPopover() });
     t(() => { A.showPopover(); H.showPopover(); A2.showPopover(); A3.showPopover() });
     t(() => { A.showPopover(); H.showPopover(); A2.showPopover(); H2.showPopover() });
     t(() => { A.showPopover(); H.showPopover(); A2.showPopover(); H3.showPopover() });
     t(() => { A.showPopover(); H.showPopover(); A2.showPopover(); H3.showPopover(); A2.hidePopover() });
     t(() => { A.showPopover(); H.showPopover(); A2.showPopover(); H3.showPopover(); A.hidePopover() });
     t(() => { A.showPopover(); HB.showPopover(); A.hidePopover() });
     t(() => { H.showPopover(); A2.showPopover() });
     t(() => { HB.showPopover({source: out}); A.showPopover() });
     t(() => { A.showPopover(); HB.showPopover({source: A}); B.showPopover() });
     r.join(' | ')"
    " | B | A,HB | A,H,A2 | A | A,HB | A,H,A3 | A,H,H2 | A,H,A2,H3 | A,H |  | HB | H,A2 | A | B"
    ;; a popover nested in the hint stack is removed with it
    "reset(); A.showPopover(); H.showPopover(); A2.showPopover(); var a = A; a.remove(); document.body.append(a); st()"
    ""))

(deftest dialog-popover
  ;; as Chrome: a <dialog popover> shows as a popover; only a modal dialog
  ;; cannot be shown as a popover; showModal() refuses a showing popover;
  ;; show() and showModal() hide the popovers the dialog is not in; removing
  ;; the popover attribute hides the popover
  (js-all *popover-nesting-page*
    "var r = []; function s() { return [D.open, D.matches(':popover-open'), D.matches(':modal')].join('/') }
     function tr(f) { try { f(); r.push(s()) } catch (e) { r.push(e.name + ' ' + s()) } }
     tr(() => D.show()); tr(() => D.showPopover()); tr(() => D.close()); tr(() => D.hidePopover());
     tr(() => D.showPopover()); tr(() => D.showModal()); tr(() => D.show()); tr(() => D.close());
     tr(() => D.showModal()); tr(() => D.showPopover()); tr(() => D.close());
     tr(() => D.showPopover()); tr(() => D.removeAttribute('popover'));
     r.join(' ')"
    "true/false/false true/true/false false/true/false false/false/false false/true/false InvalidStateError false/true/false true/false/false false/false/false true/false/true InvalidStateError true/false/true false/false/false false/true/false false/false/false"
    "D.setAttribute('popover', ''); reset(); var q = []; A.showPopover(); H.showPopover(); DN.show(); q.push(st()); DO.show(); q.push(st()); reset(); A.showPopover(); DN.showModal(); q.push(st()); q.join(' | ')"
    "A,H |  | A"
    "getComputedStyle(D).position + ' ' + getComputedStyle(D).padding"
    "fixed 4px"))

(deftest popover-buttons-and-light-dismiss
  ;; as Chrome: popovertarget buttons show, hide and toggle (not a submit
  ;; button of a form); Escape and a click outside hide the auto popovers
  ;; above the one clicked (pointerup), a click on the button that shows
  ;; it does not
  (let* ((w (make-test-window *popover-page*))
         (document (clairn/script:window-document w)))
    (flet ((click (id)
             (clairn/script:user-click w (clairn/dom:get-element-by-id document id) 5 5)
             (js w "1")))
      (click "b1")
      (is-equal "p1=true,p1c=false,p2=false,p3=false in1" (js w "st() + ' ' + document.activeElement.id"))
      (click "b1")
      (is-equal "p1=false,p1c=false,p2=false,p3=false b1" (js w "st() + ' ' + document.activeElement.id"))
      (click "b1")
      (js w "p1c.showPopover()")
      (click "p1")
      (is-equal "p1=true,p1c=false,p2=false,p3=false" (js w "st()"))
      (js w "p1c.showPopover()")
      (click "p1c")
      (is-equal "p1=true,p1c=true,p2=false,p3=false" (js w "st()"))
      (click "outside")
      (is-equal "p1=false,p1c=false,p2=false,p3=false" (js w "st()"))
      ;; a manual popover stays
      (js w "p2.showPopover(); p1.showPopover()")
      (click "outside")
      (is-equal "p1=false,p1c=false,p2=true,p3=false" (js w "st()"))
      (js w "p1.showPopover()")
      (clairn/script:user-key w :escape)
      (is-equal "p1=false,p1c=false,p2=true,p3=false" (js w "st()"))
      (clairn/script:user-key w :escape)
      (is-equal "p1=false,p1c=false,p2=true,p3=false" (js w "st()"))
      (is-equal "p1=false,p1c=false,p2=false,p3=false"
                (js w "p2.hidePopover(); b3.click(); p1.showPopover(); b3.click(); st()"))
      ;; the submit button of a form submits it
      (is-equal "p1=false,p1c=false,p2=false,p3=false"
                (js w "document.forms[0].onsubmit = e => e.preventDefault(); b2.click(); st()")))))

(deftest select-keyboard
  ;; as Chrome: on a closed drop-down, Home, End, PageUp, PageDown and
  ;; letters (type-ahead; the same letter again goes round) choose at once;
  ;; in the open list the keys only move the highlight, and Enter (or
  ;; Escape) chooses it, with one input and one change
  (let* ((w (make-test-window "<!doctype html><body><select id=s><option>apple<option>banana<option>cherry<option>blueberry<option disabled>date<option>elder</select><script>var log = []; s.oninput = () => log.push('input'); s.onchange = () => log.push('change ' + s.value);</script></body>"))
         (document (clairn/script:window-document w))
         (select (clairn/dom:get-element-by-id document "s")))
    (flet ((key (k) (clairn/script:user-key w k))
           (fresh () (setf (getf (clairn/dom:node-plist select) :type-ahead) nil)))
      (clairn/script:focus-element w select)
      (is (key :end))
      (is-equal "elder|input,change elder" (js w "s.value + '|' + log.join()"))
      (js w "log = []")
      (key :end)
      (key :page-up)
      (is-equal "cherry|input,change cherry" (js w "s.value + '|' + log.join()"))
      (key :page-down)
      (key :home)
      (is-equal "apple" (js w "log = []; s.value"))
      (key :c)
      (is-equal "cherry|input,change cherry" (js w "s.value + '|' + log.join()"))
      (fresh)
      (key :b)
      (is-equal "blueberry" (js w "s.value"))
      (key :b)
      (is-equal "banana" (js w "s.value"))
      (key :b)
      (is-equal "blueberry" (js w "s.value"))
      (fresh)
      (key :d)                          ; date is disabled
      (is-equal "blueberry" (js w "s.value"))
      (fresh)
      (key :e)
      (key :l)
      (is-equal "elder" (js w "s.value"))
      ;; letters as text (the window sends a letter as a key and as text:
      ;; it counts once)
      (fresh)
      (clairn/script:user-type-text w "c")
      (is-equal "cherry" (js w "s.value"))
      (fresh)
      (key :b)
      (clairn/script:user-type-text w "b")
      (is-equal "blueberry" (js w "s.value"))
      ;; the open list
      (js w "s.value = 'apple'; log = []")
      (is (key :return))
      (is (eq select (clairn/script:open-select w)))
      (key :down)
      (key :down)
      (is-equal "apple|" (js w "s.value + '|' + log.join()"))
      (is-equal '(nil nil t nil nil nil)
                (mapcar #'second (clairn/script:select-option-labels select)))
      (key :return)
      (is (null (clairn/script:open-select w)))
      (is-equal "cherry|input,change cherry" (js w "s.value + '|' + log.join()"))
      (js w "log = []")
      (key :space)
      (key :end)
      (key :escape)
      (is (null (clairn/script:open-select w)))
      (is-equal "elder|input,change elder" (js w "s.value + '|' + log.join()"))
      ;; a list closed without a click on an entry: what was highlighted
      (js w "log = []")
      (key :return)
      (key :home)
      (clairn/script:close-select w)
      (is-equal "apple|input,change apple" (js w "s.value + '|' + log.join()")))))

(deftest text-control-line-and-word-keys
  ;; as Chrome on Linux: Up and Down go by line in a textarea, keeping the
  ;; column of the first move; Home and End go to the ends of the line;
  ;; Ctrl and the arrows go by word (to the start of the word before, to
  ;; the end of the word after); Ctrl+Backspace and Ctrl+Delete delete one
  (let* ((w (make-test-window "<!doctype html><body><textarea id=ta>first line
second line
third</textarea><input id=i value='hello big world'></body>"))
         (document (clairn/script:window-document w)))
    (flet ((key (k &rest mods) (apply #'clairn/script:user-key w k mods))
           (text (s) (clairn/script:user-type-text w s))
           (sel (id) (js w (format nil "~A.selectionStart + ',' + ~:*~A.selectionEnd" id))))
      (js w "var ta = document.getElementById('ta'), i = document.getElementById('i')")
      (clairn/script:focus-element w (clairn/dom:get-element-by-id document "ta"))
      (js w "ta.setSelectionRange(3, 3)")
      (key :down) (text "X") (key :end) (text "E") (key :home) (text "H")
      (key :up) (text "U")
      (is-equal "\"fUirst line\\nHsecXond lineE\\nthird\"" (js w "JSON.stringify(ta.value)"))
      ;; Shift: by line; the column is kept
      (js w "ta.setSelectionRange(2, 2)")
      (key :down :shift t)
      (is-equal "2,14" (sel "ta"))
      (key :down :shift t)
      (key :down :shift t)
      (is-equal "2,32" (sel "ta"))
      (key :down)
      (key :up :shift t)
      (is-equal "14,32" (sel "ta"))
      (js w "ta.value = 'abc\\n\\nabcdef\\nxy'; ta.setSelectionRange(2, 2)")
      (key :down)
      (is-equal "4,4" (sel "ta"))
      (key :down)
      (is-equal "7,7" (sel "ta"))
      (key :down)
      (is-equal "14,14" (sel "ta"))
      (key :up)
      (is-equal "7,7" (sel "ta"))
      (key :home :ctrl t)
      (key :right :ctrl t :shift t)
      (is-equal "0,3" (sel "ta"))
      ;; words
      (clairn/script:focus-element w (clairn/dom:get-element-by-id document "i"))
      (js w "i.setSelectionRange(15, 15)")
      (key :left :ctrl t)
      (is-equal "10,10" (sel "i"))
      (js w "i.setSelectionRange(0, 0)")
      (key :right :ctrl t)
      (key :right :ctrl t)
      (is-equal "9,9" (sel "i"))
      (key :left :ctrl t :shift t)
      (is-equal "6,9" (sel "i"))
      (key :backspace :ctrl t)
      (is-equal "hello  world|6" (js w "i.value + '|' + i.selectionStart"))
      (key :home)
      (key :delete :ctrl t)
      (is-equal "  world|0" (js w "i.value + '|' + i.selectionStart"))
      (key :end)
      (key :backspace :ctrl t)
      (is-equal "  |2" (js w "i.value + '|' + i.selectionStart"))
      (js w "i.value = 'a, b.c d_e x'; i.setSelectionRange(12, 12)")
      (is-equal "11,7,5,4"
                (format nil "~{~A~^,~}"
                        (loop repeat 4
                              collect (progn (key :left :ctrl t) (js w "i.selectionStart")))))
      (is-equal "5,6,10"
                (format nil "~{~A~^,~}"
                        (loop repeat 3
                              collect (progn (key :right :ctrl t) (js w "i.selectionStart"))))))))

(deftest range-value-sanitized
  ;; as Chrome: a range field's value is a number within min and max on
  ;; the steps (the upper of two nearest), else the one in the middle
  (let ((w (make-test-window "<!doctype html><body><input type=range id=a><input type=range id=b value=50.0><input type=range id=c min=0 max=5 step=2><input type=range id=d value=abc min=10 max=20><input type=range id=e value=150><input type=range id=f value=35 step=10><input type=range id=h min=0.5 max=1.5 step=0.25><input type=range id=i min=20 max=10><input type=range id=l min=1 step=3></body>")))
    (is-equal "a=50 b=50 c=2 d=15 e=100 f=35 h=1 i=20 l=52"
              (js w "[...document.querySelectorAll('input')].map(e => e.id + '=' + e.value).join(' ')"))
    (is-equal "50 8 50 null"
              (js w "var r = []; a.value = 'abc'; r.push(a.value); a.value = '7.50'; r.push(a.value); a.value = ''; r.push(a.value); r.push(String(a.getAttribute('value'))); r.join(' ')"))))

(deftest number-range-and-search-keys
  ;; as Chrome: Up and Down step a number field onto its steps, within min
  ;; and max; the arrows, Home, End, PageUp and PageDown move a range;
  ;; each change fires input and change; Escape empties a search field
  (let* ((w (make-test-window "<!doctype html><body><input type=number id=n value=5 step=2 min=0 max=9><input type=range id=r min=0 max=100 value=50><input type=search id=s value=query><input type=number id=f step=0.1 value=0.2><script>var log = []; for (const e of document.querySelectorAll('input')) for (const t of ['input', 'change']) e.addEventListener(t, () => log.push(e.id + t + ':' + e.value));</script></body>"))
         (document (clairn/script:window-document w)))
    (flet ((key (k) (clairn/script:user-key w k))
           (focus (id) (clairn/script:focus-element w (clairn/dom:get-element-by-id document id)))
           (values-of (id keys)
             (format nil "~{~A~^,~}"
                     (loop for k in keys
                           collect (progn (clairn/script:user-key w k)
                                          (js w (format nil "~A.value" id)))))))
      (focus "n")
      (is (key :up))
      (is-equal "6|ninput:6,nchange:6" (js w "n.value + '|' + log.join()"))
      (is-equal "8,8,6,4,2,0,0" (values-of "n" '(:up :up :down :down :down :down :down)))
      (js w "log = []")
      (clairn/script:blur-focused w)
      (is-equal "" (js w "log.join()"))   ; no other change on blur
      (focus "n")
      (js w "n.value = ''")
      (is-equal "2" (values-of "n" '(:up)))
      (js w "n.value = ''")
      (is-equal "0" (values-of "n" '(:down)))
      (focus "f")
      (is-equal "0.3,0.4,0.3" (values-of "f" '(:up :up :down)))
      (focus "r")
      (js w "log = []")
      (is (key :right))
      (is-equal "51|rinput:51,rchange:51" (js w "r.value + '|' + log.join()"))
      (is-equal "52,62,100,0,0,10,0"
                (values-of "r" '(:up :page-up :end :home :left :page-up :page-down)))
      (focus "s")
      (js w "log = []")
      (is (key :escape))
      (is-equal "|sinput:" (js w "s.value + '|' + log.join()"))
      (key :escape)
      (is-equal "sinput:" (js w "log.join()")))))

(deftest contenteditable-editing
  ;; as Chrome: typing inserts at the caret (the selection), Backspace and
  ;; Delete remove, Enter makes a <div>, Shift+Enter a <br>, with
  ;; beforeinput and input and their inputType
  (let* ((w (make-test-window "<!doctype html><body><div id=e contenteditable>Hello <b id=bb>bold</b> world</div><div id=log></div><script>var log = []; e.addEventListener('input', ev => log.push(ev.inputType)); function at(node, offset) { getSelection().collapse(node, offset) } function reset(html, node, offset) { e.innerHTML = html; at(eval(node), offset) }</script></body>"))
         (document (clairn/script:window-document w))
         (e (clairn/dom:get-element-by-id document "e")))
    (flet ((key (k &rest mods) (apply #'clairn/script:user-key w k mods))
           (text (s) (clairn/script:user-type-text w s))
           (html () (js w "e.innerHTML")))
      ;; a click puts the caret at the end (there is no hit test of the text)
      (clairn/script:user-click w e 5 5)
      (is-equal "#text6|true" (js w "getSelection().anchorNode.nodeName + getSelection().anchorOffset + '|' + getSelection().isCollapsed"))
      (key :end)
      (is (text "XYZ"))
      (is-equal "Hello <b id=\"bb\">bold</b> worldXYZ" (html))
      (key :backspace)
      (key :return)
      (text "ab")
      (is-equal "Hello <b id=\"bb\">bold</b> worldXY<div>ab</div>" (html))
      (key :return :shift t)
      (is-equal "Hello <b id=\"bb\">bold</b> worldXY<div>ab<br><br></div>" (html))
      (text "cd")
      (is-equal "Hello <b id=\"bb\">bold</b> worldXY<div>ab<br>cd</div>" (html))
      (key :home)
      (key :backspace)
      (is-equal "Hello <b id=\"bb\">bold</b> worldXY<div>abcd</div>" (html))
      (key :delete)
      (is-equal "Hello <b id=\"bb\">bold</b> worldXY<div>abd</div>" (html))
      (is-equal "insertText,insertText,insertText,deleteContentBackward,insertParagraph,insertText,insertText,insertLineBreak,insertText,insertText,deleteContentBackward,deleteContentForward"
                (js w "log.join()"))
      ;; execCommand('insertText'); a canceled beforeinput
      (is-equal "true|Hello <b id=\"bb\">bold</b> worldXY<div>abQQd</div>"
                (js w "document.execCommand('insertText', false, 'QQ') + '|' + e.innerHTML"))
      (js w "e.addEventListener('beforeinput', ev => { if (ev.data === 'z') ev.preventDefault() })")
      (text "yz")
      (is-equal "Hello <b id=\"bb\">bold</b> worldXY<div>abQQyd</div>" (html))
      (key :left)
      (key :left)
      (key :left :shift t)
      (is-equal "Q|3,2" (js w "getSelection().toString() + '|' + getSelection().anchorOffset + ',' + getSelection().focusOffset"))
      ;; Enter in more places
      (flet ((after (html node offset keys)
               (js w (format nil "reset('~A', '~A', ~D)" html node offset))
               (dolist (k keys)
                 (if (stringp k)
                     (text k)
                     (apply #'clairn/script:user-key w (if (consp k) k (list k)))))
               (html)))
        (is-equal "Hello<div>&nbsp;world</div>" (after "Hello world" "e.firstChild" 5 '(:return)))
        (is-equal "Hello<div>X world</div>" (progn (text "X") (html)))
        (is-equal "<div><br></div>Hello world" (after "Hello world" "e.firstChild" 0 '(:return)))
        (is-equal "abcd" (after "ab<div>cd</div>" "e.lastChild.firstChild" 0 '(:backspace)))
        (is-equal "<div>abcd</div>" (after "<div>ab</div>cd" "e.lastChild" 0 '(:backspace)))
        (is-equal "<div>abcd</div>" (after "<div>ab</div><div>cd</div>" "e.firstChild.firstChild" 2 '(:delete)))
        (is-equal "<div>a</div><div>b</div><div>cd</div>"
                  (after "<div>ab</div><div>cd</div>" "e.firstChild.firstChild" 1 '(:return)))
        (is-equal "<div>ab</div><div><br></div>" (after "<div>ab</div>" "e.firstChild.firstChild" 2 '(:return)))
        (is-equal "\"ab cd&nbsp;\"" (progn (after "ab cd" "e.firstChild" 5 '(:space))
                                           (js w "JSON.stringify(e.innerHTML)")))
        (is-equal "ab cd x" (progn (text "x") (html)))
        (is-equal "ac" (after "a<b>b</b>c" "e.childNodes[1].firstChild" 1 '(:backspace)))
        (is-equal "<b>bo</b><div><b>ld</b></div>" (after "<b>bold</b>" "e.firstChild.firstChild" 2 '(:return)))
        (is-equal "hello&nbsp;" (after "hello world" "e.firstChild" 11 '((:backspace :ctrl t))))
        (is-equal "ab<div><br></div>" (after "ab" "e.firstChild" 2 '(:return :return :backspace)))
        (is-equal "ab" (progn (key :backspace) (html)))))))
(deftest deleting-across-blocks-joins-them
  ;; as Chrome: Delete over a selection from one block to another joins
  ;; the line after it to the line where it starts (the first block stays;
  ;; only the first line of the other moves); a space before a space
  ;; becomes a no-break space; the caret is where the selection started
  (let ((w (make-test-window "<!doctype html><body><div id=e contenteditable></div><script>function t(html, f) { e.innerHTML = html; e.focus(); f(getSelection()); document.execCommand('forwardDelete'); var a = getSelection(), n = a.anchorNode; return e.innerHTML + ' | ' + (n.nodeType == 3 ? JSON.stringify(n.data) : n.nodeName) + ':' + a.anchorOffset + ' | ' + [...e.querySelectorAll('p')].map(p => p.childNodes.length).join(','); }</script></body>")))
    (flet ((del (html start end)
             (js w (format nil "t('~A', s => s.setBaseAndExtent(~A, ~A))" html start end))))
      (is-equal (format nil "<p>aa&nbsp; dd</p> | \"aa~C dd\":3 | 1" (code-char #xA0))
                (del "<p>aa bb</p><p>cc dd</p>" "e.children[0].firstChild,3" "e.children[1].firstChild,2"))
      (is-equal (format nil "<p>&nbsp;dd</p> | \"~Cdd\":0 | 1" (code-char #xA0))
                (del "<p>aa bb</p><p>cc dd</p>" "e.children[0].firstChild,0" "e.children[1].firstChild,2"))
      (is-equal "<p>aa</p> | \"aa\":2 | 1"
                (del "<p>aa bb</p><p>cc dd</p>" "e.children[0].firstChild,2" "e.children[1].firstChild,5"))
      (is-equal "<p><br></p> | P:0 | 1"
                (del "<p>aa bb</p><p>cc dd</p>" "e.children[0].firstChild,0" "e.children[1].firstChild,5"))
      (is-equal "<p>ac <b>x</b>y</p> | \"ac \":1 | 3"
                (del "<p>aa</p><p>bb</p><p>cc <b>x</b>y</p>" "e.children[0].firstChild,1" "e.children[2].firstChild,1"))
      (is-equal "<p>a<b>x</b>c</p><p>dd</p> | \"x\":1 | 3,1"
                (del "<p>a<b>xy</b></p><p>cc<br>dd</p>" "e.querySelector(\"b\").firstChild,1" "e.children[1].firstChild,1"))
      (is-equal "ab<br>cc | \"ab\":1 | "
                (del "aa<p>bb</p>cc" "e.firstChild,1" "e.children[0].firstChild,1"))
      (is-equal "<p>bc</p>dd | \"bc\":1 | 1"
                (del "<p>bb</p>cc<br>dd" "e.children[0].firstChild,1" "e.childNodes[1],1"))
      (is-equal "<div><p>ab</p></div> | \"ab\":1 | 1"
                (del "<div><p>aa</p></div><p>bb</p>" "e.querySelector(\"p\").firstChild,1" "e.children[1].firstChild,1"))
      (is-equal "<p>ab</p><div>cc</div> | \"ab\":1 | 1"
                (del "<p>aa</p><div><p>bb</p>cc</div>" "e.querySelector(\"p\").firstChild,1" "e.querySelectorAll(\"p\")[1].firstChild,1"))
      (is-equal "<h1 id=\"x\">b</h1> | \"b\":0 | "
                (del "<h1 id=x>aa</h1><p id=y>bb</p>" "e.children[0].firstChild,0" "e.children[1].firstChild,1"))
      (is-equal "<h1 id=\"x\"><br></h1> | H1:0 | "
                (del "<h1 id=x>aa</h1><p id=y>bb</p>" "e.children[0].firstChild,0" "e.children[1].firstChild,2"))
      (is-equal "<p>acc</p> | \"acc\":1 | 1"
                (del "<p>aa</p><p>bb</p><p>cc</p>" "e.children[0].firstChild,1" "e,2"))
      (is-equal "<p>abb</p> | \"abb\":1 | 1"
                (del "<p>aa</p><p>bb</p>" "e.children[0].firstChild,1" "e.children[1],0"))
      ;; Backspace at the start of a block among inline content
      (is-equal "aabb<br>cc"
                (js w "e.innerHTML = 'aa<p>bb</p>cc'; getSelection().collapse(e.children[0].firstChild, 0); document.execCommand('delete'); e.innerHTML")))))

(deftest press-and-release-at-different-elements
  ;; the click goes to the nearest common ancestor of where the button was
  ;; pressed and where it was released; the double click with the second
  ;; release
  (let* ((w (make-test-window "<!doctype html><body><div id=p><span id=a>a</span><span id=b>b</span></div><script>var log = []; for (const t of ['mousedown', 'mouseup', 'click', 'dblclick']) addEventListener(t, e => log.push(t + ':' + e.target.id + ':' + e.detail))</script></body>"))
         (document (clairn/script:window-document w))
         (a (clairn/dom:get-element-by-id document "a"))
         (b (clairn/dom:get-element-by-id document "b")))
    (clairn/script:user-mouse-down w a 5 5)
    (is-equal "mousedown:a:1" (js w "log.splice(0).join(' ')"))
    (clairn/script:user-mouse-up w b 5 5)
    (is-equal "mouseup:b:1 click:p:1" (js w "log.splice(0).join(' ')"))
    (clairn/script:user-mouse-down w a 5 5 :count 2)
    (clairn/script:user-mouse-up w a 5 5 :count 2)
    (is-equal "mousedown:a:2 mouseup:a:2 click:a:2 dblclick:a:2" (js w "log.splice(0).join(' ')"))))

(deftest clipboard-copy-cut-paste
  ;; Ctrl+C, X, V: copy, cut and paste fire with clipboardData; the page
  ;; may cancel them or put its own text; navigator.clipboard
  (let ((w (make-test-window "<!doctype html><body><input id=t value='abcdef'><textarea id=ta></textarea><script>var log = []; for (const t of ['copy', 'cut', 'paste']) addEventListener(t, e => log.push(t + ':' + e.target.id + ':' + JSON.stringify(e.clipboardData.getData('text/plain'))))</script></body>")))
    (js w "t.focus(); t.setSelectionRange(1, 3)")
    (clairn/script:user-clipboard-key w :x)
    (is-equal "cut:t:\"\" adef" (js w "log.splice(0).join(' ') + ' ' + t.value"))
    (js w "ta.focus()")
    (clairn/script:user-clipboard-key w :v)
    (is-equal "paste:ta:\"bc\" bc" (js w "log.splice(0).join(' ') + ' ' + ta.value"))
    (js w "addEventListener('copy', e => { e.preventDefault(); e.clipboardData.setData('text/plain', 'mine') }, {once: true}); t.focus(); t.setSelectionRange(0, 2)")
    (clairn/script:user-clipboard-key w :c)
    (js w "addEventListener('paste', e => e.preventDefault(), {once: true}); ta.focus()")
    (clairn/script:user-clipboard-key w :v)
    (is-equal "copy:t:\"\" paste:ta:\"mine\" bc" (js w "log.splice(0).join(' ') + ' ' + ta.value"))
    (js w "navigator.clipboard.writeText('from js').then(() => navigator.clipboard.readText()).then(s => log.push(s))")
    (is-equal "from js" (js w "log.join()"))))

(deftest error-event-inline-script-position
  ;; as Chrome: an inline script reports lines and columns of the document,
  ;; the URL of the document as the filename, "Uncaught " before the message
  (js-all (format nil "<!doctype html><script>var out = [];
onerror = (m, s, l, c) => { out.push(l + ':' + c + ' ' + s.slice(0, 19) + ' ' + m) };
</script>
<p>x</p><script>  var o = {}; o.a.b;</script>
<script>
  function f() { return new Error('e').stack }
  out.push(f());</script>")
    "out.join('|')"
    (format nil "4:35 https://example.com Uncaught TypeError: Cannot read properties of undefined (reading 'b')|Error: e~%    at f (https://example.com/dir/page.html?q=1#frag:6:25)~%    at https://example.com/dir/page.html?q=1#frag:7:12")))
