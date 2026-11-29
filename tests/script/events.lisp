;;;; Events: dispatch, listeners, default actions, the user's input.

(in-package :clairn.script.tests)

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
    "log.join()" "onerror"))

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
         (document (clairn.script:window-document w))
         (txt (clairn.dom:get-element-by-id document "txt"))
         (cb (clairn.dom:get-element-by-id document "cb")))
    (js w "var txt = document.getElementById('txt'); ['keydown', 'keypress', 'input', 'keyup', 'change', 'focus', 'blur'].forEach(t => txt.addEventListener(t, e => log.push(t + (e.key || ''))))")
    (clairn.script:user-click w txt 10 10)
    (is-equal "true" (js w "document.activeElement === txt"))
    (is (clairn.script:user-type-text w "ab"))
    (is-equal "ab" (clairn.script:control-value txt))
    (is-equal "focus,keydowna,keypressa,input,keyupa,keydownb,keypressb,input,keyupb"
              (js w "log.join()"))
    (js w "log = []")
    (is (clairn.script:user-key w :backspace))
    (is-equal "a" (js w "txt.value"))
    (is (clairn.script:user-key w :enter))
    (is-equal "keydownBackspace,input,keyupBackspace,keydownEnter,keypressEnter,change,keyupEnter"
              (js w "log.join()"))
    (js w "log = []")
    (clairn.script:user-click w cb 10 10)
    (is-equal "blur" (js w "log.join()"))
    (is-equal "true,true" (js w "cb.checked + ',' + (document.activeElement === cb)"))
    (is (clairn.script:control-checked-p cb))))

(deftest select-and-checked-state
  (let* ((w (make-test-window "<!doctype html><body><select id=s><option>A<option>B<option>C</select>
<input id=c type=checkbox checked><input id=u type=checkbox></body>"))
         (document (clairn.script:window-document w))
         (select (clairn.dom:get-element-by-id document "s")))
    (js w "var log = []; var s = document.getElementById('s'); s.addEventListener('change', () => log.push(s.value))")
    (clairn.script:user-click w select 5 5)
    (clairn.script:user-click w select 5 5)
    (is-equal "B,C|2" (js w "log.join() + '|' + s.selectedIndex"))
    (is-equal "c" (js w "[...document.querySelectorAll(':checked')].filter(e => e.localName == 'input').map(e => e.id).join()"))
    (is-equal "u" (js w "document.getElementById('c').checked = false; document.getElementById('u').checked = true; [...document.querySelectorAll('input:checked')].map(e => e.id).join()"))))

(deftest listener-options
  (js-all "<!doctype html><body><div id=d></div></body>"
    "var d = document.getElementById('d'), out = []; window.addEventListener('touchstart', e => { e.preventDefault(); out.push(e.defaultPrevented) }); d.addEventListener('touchstart', e => { e.preventDefault(); out.push(e.defaultPrevented) }); d.dispatchEvent(new Event('touchstart', {bubbles: true, cancelable: true})); out.join()" "true,true"
    "out = []; window.addEventListener('wheel', e => { e.preventDefault(); out.push(e.defaultPrevented) }); window.dispatchEvent(new Event('wheel', {cancelable: true})); out.join()" "false"
    "try { d.addEventListener('x', () => 0, {signal: null}) } catch (e) { e.constructor.name }" "TypeError"))
