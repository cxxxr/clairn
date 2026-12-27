;;;; The window: timers, location, storage, URL, fetch, observers, scripts.

(defpackage :clairn-tests/script/window
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/dom #:fonts-available-p)
  (:import-from :clairn-tests/script/support #:js #:js-all #:make-test-window)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/encoding)
  (:import-from :clairn/loop)
  (:import-from :clairn/net)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/script/context)
  (:import-from :clairn/script/origin)
  (:import-from :clairn/script/loader)
  (:import-from :clairn/script/window)
  (:import-from :clairn/url)
  (:import-from :clairn/util))

(in-package :clairn-tests/script/window)

(deftest window-basics
  (js-all "<!doctype html><body><div id=named></div></body>"
    "(window === self) + ',' + (window === globalThis) + ',' + (window.window === window) + ',' + (top === window) + ',' + (this === window)" "true,true,true,true,true"
    "typeof setTimeout + typeof addEventListener + typeof innerWidth + typeof document + typeof navigator.userAgent" "functionfunctionnumberobjectstring"
    "named.id + ',' + typeof nothingAtAll + ',' + (window.nothingAtAll === undefined)" "named,undefined,true"
    "(window instanceof Window) + ',' + (window instanceof EventTarget) + ',' + Object.prototype.toString.call(window)" "true,true,[object Window]"
    "location.href + ' ' + location.protocol + ' ' + location.host + ' ' + location.pathname + ' ' + location.search + ' ' + location.hash + ' ' + location.origin"
    "https://example.com/dir/page.html?q=1#frag https: example.com /dir/page.html ?q=1 #frag https://example.com"
    "history.pushState({a: 1}, '', '/other?x'); location.href + history.state.a + document.URL" "https://example.com/other?x1https://example.com/other?x"
    "history.replaceState(null, '', '#h'); location.hash + history.state" "#hnull"
    "localStorage.setItem('k', 'v'); localStorage.x = 1; localStorage.getItem('k') + localStorage.x + localStorage.length + Object.keys(localStorage).join()" "v12k,x"
    "localStorage.removeItem('k'); delete localStorage.x; localStorage.length + ',' + localStorage.getItem('k') + ',' + sessionStorage.length" "0,null,0"
    "matchMedia('(min-width: 100px)').matches + ',' + matchMedia('(max-width: 100px)').matches + ',' + matchMedia('print').matches" "true,false,false"
    "btoa('abc') + atob('YWJj') + typeof structuredClone + typeof crypto.randomUUID() + crypto.getRandomValues(new Uint8Array(4)).length" "YWJjabcfunctionstring4"
    "performance.now() >= 0 && performance.mark('m').name" "m"
    "typeof requestAnimationFrame + typeof requestIdleCallback + typeof queueMicrotask + typeof getSelection + typeof IntersectionObserver + typeof ResizeObserver + typeof Worker + typeof MessageChannel" "functionfunctionfunctionfunctionfunctionfunctionfunctionfunction"))

(deftest replaceable-window-attributes
  ;; [Replaceable]: an assignment makes them plain properties, also in strict
  ;; mode (React 16 in development assigns window.event: it threw, and
  ;; nothing was rendered)
  (js-all "<!doctype html><body></body>"
    "(() => { 'use strict'; window.event = window.event; return typeof window.event })()" "undefined"
    "['event', 'innerWidth', 'innerHeight', 'outerWidth', 'outerHeight', 'scrollX', 'scrollY', 'pageXOffset', 'pageYOffset', 'screenX', 'screenY', 'screenLeft', 'screenTop', 'devicePixelRatio', 'length', 'origin'].filter((name) => { 'use strict'; window[name] = 'own'; const d = Object.getOwnPropertyDescriptor(window, name); return !(window[name] === 'own' && d.value === 'own' && d.writable && d.enumerable && d.configurable) }).join()" ""
    ;; the others stay read-only
    "['closed', 'document', 'history', 'localStorage', 'isSecureContext'].filter((name) => { 'use strict'; try { window[name] = 1; return true } catch (e) { return !(e instanceof TypeError) } }).join()" "")
  (js-all "<!doctype html><script>var length = 3, screenX = 'x'</script>"
    "length + screenX" "3x"))

(deftest local-storage-is-kept-in-the-profile
  (let* ((dir (format nil "~A/clairn-profile-~D-~D/"
                      (or (clairn/platform:getenv "TMPDIR") "/tmp")
                      ;; (a new directory each run: RANDOM starts the same each time)
                      (clairn/platform:current-time-ms) (random 1000000000)))
         (clairn/net:*profile-directory* dir)
         (clairn/script/window::*storages* (make-hash-table :test 'equal))
         (clairn/script/window::*local-storage-loaded-from* nil))
    (js-all "<!doctype html><body></body>"
      "localStorage.setItem('k', 'v\\n\\tw'); localStorage.setItem('a', '1'); localStorage.b = '日本'; sessionStorage.setItem('s', '1'); localStorage.length" "3")
    (clairn/net:save-profile)
    ;; a new run
    (setf clairn/script/window::*storages* (make-hash-table :test 'equal)
          clairn/script/window::*local-storage-loaded-from* nil)
    (js-all "<!doctype html><body></body>"
      "Object.keys(localStorage).join() + ',' + JSON.stringify(localStorage.getItem('k')) + ',' + localStorage.b + ',' + sessionStorage.length" "k,a,b,\"v\\n\\tw\",日本,0"
      "localStorage.removeItem('a'); localStorage.length" "2")
    (clairn/net:save-profile)
    (setf clairn/script/window::*storages* (make-hash-table :test 'equal)
          clairn/script/window::*local-storage-loaded-from* nil)
    (js-all "<!doctype html><body></body>"
      "Object.keys(localStorage).join()" "k,b")
    ;; another origin has its own
    (let ((w (make-test-window "<!doctype html><body></body>" :url "https://other.example/")))
      (is-equal "0" (js w "localStorage.length")))))

(deftest rendering-frame-delay
  ;; Idle requests and short callbacks keep their phase. A late callback
  ;; yields to the task queue without waiting for another display period.
  (is-equal 16 (clairn/script/window::frame-delay 32 nil nil))
  (is-equal 12 (clairn/script/window::frame-delay 36 32 nil))
  (is-equal 1 (clairn/script/window::frame-delay 32 16 nil))
  (is-equal 1 (clairn/script/window::frame-delay 100 51 nil))
  ;; Input waiting on a long frame can catch up until the next tick.
  (is-equal 1 (clairn/script/window::frame-delay 104 51 100))
  (is-equal 16 (clairn/script/window::frame-delay 112 51 100))
  (is-equal 8 (clairn/script/window::frame-delay 104 96 100)))

;;; The order of a timer and a frame (requestAnimationFrame) depends on the
;;; time between them, in Chrome as here: a frame due while the script runs
;;; comes first.  The timers are set before the frame is asked for, and the
;;; later timer is far enough that a pause (a GC) does not reorder them.
(deftest timers-and-microtasks
  (js-all "<!doctype html><body></body>"
    "var log = []; setTimeout(() => log.push('t2'), 100); setTimeout(() => log.push('t1'), 0); Promise.resolve().then(() => log.push('micro')); queueMicrotask(() => log.push('micro2')); log.push('sync'); 'x'" "x"
    "log.join()" "sync,micro,micro2,t1,t2"
    "log = []; var id = setTimeout(() => log.push('no'), 0); clearTimeout(id); var n = 0; var iv = setInterval(() => { log.push('i' + n); if (++n == 3) clearInterval(iv) }, 1); 'x'" "x"
    "log.join()" "i0,i1,i2"
    "log = []; setTimeout('log.push(\"str\")', 0); setTimeout((a, b) => log.push(a + b), 0, 1, 2); requestAnimationFrame(t => log.push(typeof t)); 'x'" "x"
    "log.join()" "str,3,number"
    "log = []; var mc = new MessageChannel(); mc.port1.onmessage = e => log.push('msg' + e.data.v); mc.port2.postMessage({v: 7}); window.addEventListener('message', e => log.push('win' + e.data)); postMessage('p', '*'); 'x'" "x"
    "log.join()" "msg7,winp"))

(deftest url-and-encoding
  (js-all "<!doctype html><body></body>"
    "var u = new URL('../a/b?x=1&y=2#h', 'https://user:pw@example.org:8080/dir/file'); u.href" "https://user:pw@example.org:8080/a/b?x=1&y=2#h"
    "[u.protocol, u.host, u.hostname, u.port, u.pathname, u.search, u.hash, u.origin, u.username].join(' ')" "https: example.org:8080 example.org 8080 /a/b ?x=1&y=2 #h https://example.org:8080 user"
    "u.searchParams.get('y') + u.searchParams.has('z'); " "2false"
    "u.searchParams.append('z', 'a b'); u.search + ' ' + u.href" "?x=1&y=2&z=a+b https://user:pw@example.org:8080/a/b?x=1&y=2&z=a+b#h"
    "u.hash = 'new'; u.pathname = '/p'; u.href" "https://user:pw@example.org:8080/p?x=1&y=2&z=a+b#new"
    "var v = new URL('https://a.test:8443/x'); var r = []; v.host = 'b.test'; r.push(v.host); v.host = 'c.test:'; r.push(v.host); v.host = 'd.test:9000'; r.push(v.host); v.host = 'e.test:443'; r.push(v.host); v.host = '[::1]'; r.push(v.host); r.join(' ')" "b.test:8443 c.test:8443 d.test:9000 e.test [::1]"
    "try { new URL('nope') } catch (e) { e.constructor.name + URL.canParse('nope') + URL.canParse('a', 'http://x/') }" "TypeErrorfalsetrue"
    "var p = new URLSearchParams({a: '1', b: 'あ'}); p.set('a', '2'); p.delete('zz'); [...p].join('|') + p.toString()" "a,2|b,あa=2&b=%E3%81%82"
    "new TextDecoder().decode(new TextEncoder().encode('日本語'))" "日本語"
    "var h = new Headers({'Content-Type': 'text/plain'}); h.append('X-A', '1'); h.get('content-type') + h.has('x-a') + [...h.keys()].join()" "text/plaintruecontent-type,x-a"
    ;; an iterable init is a sequence of pairs (a Headers of another window is one)
    "[...new Headers(new Map([['X-B', '2']]))].join()" "x-b,2"
    "new Blob(['ab', 'c']).size + new File(['x'], 'n.txt', {type: 'text/plain'}).name" "3n.txt"))

(deftest url-pattern
  (js-all "<!doctype html><body></body>"
    "var p = new URLPattern({pathname: '/books/:id'}); [p.protocol, p.hostname, p.pathname, p.search, p.hasRegExpGroups].join(' ')" "* * /books/:id * false"
    "p.test('https://example.com/books/123') + ',' + p.test('https://example.com/books') + ',' + p.exec('https://example.com/books/123').pathname.groups.id" "true,false,123"
    "var q = new URLPattern('https://*.example.com/:path(\\\\d+)/x?x=*'); [q.protocol, q.hostname, q.pathname, q.search, q.hasRegExpGroups].join(' ')" "https *.example.com /:path(\\d+)/x x=* true"
    "q.test('https://a.example.com/42/x?x=1') + ',' + q.test('https://a.example.com/a/x?x=1') + ',' + q.exec('https://a.b.example.com/7/x?x=y').hostname.groups[0]" "true,false,a.b"
    "var r = new URLPattern('/**/direct.txt', 'https://example.com/sw/sw.js'); [r.hostname, r.pathname, r.search].join(' ') + ' ' + r.test('https://example.com/a/b/direct.txt') + r.test('https://other.test/a/direct.txt')" "example.com /**/direct.txt * truefalse"
    "var c = new URLPattern({pathname: '/**/DiReCT.TxT'}, {ignoreCase: true}); c.test('https://x.test/a/direct.txt') + ',' + new URLPattern({pathname: '/*.txt'}).test({pathname: '/a/b.txt'})" "true,true"
    "new URLPattern({pathname: '/:a/:b?'}).exec({pathname: '/x'}).pathname.groups.b + ',' + new URLPattern({pathname: '/files/*'}).exec({pathname: '/files/a/b'}).pathname.groups[0]" "undefined,a/b"
    "try { new URLPattern('/relative') } catch (e) { e.constructor.name }" "TypeError"
    "try { new URLPattern({pathname: '/:a/:a'}) } catch (e) { e.constructor.name }" "TypeError"))

(deftest fetch-and-xhr
  (js-all "<!doctype html><body></body>"
    "var out = []; fetch('data:text/plain,hello%20fetch').then(r => { out.push(r.status + r.ok.toString()); return r.text() }).then(t => out.push(t)).catch(e => out.push('error ' + e)); 'x'" "x"
    "out.join()" "200true,hello fetch"
    "out = []; fetch('data:application/json,{\"a\":[1,2]}').then(r => r.json()).then(j => out.push(j.a.length)); 'x'" "x"
    "out.join()" "2"
    "out = []; var x = new XMLHttpRequest(); x.open('GET', 'data:text/plain,xhr-body'); x.onreadystatechange = () => out.push(x.readyState); x.onload = () => out.push(x.status + x.responseText); x.send(); 'x'" "x"
    "out.join()" "2,3,4,200xhr-body"
    "var s = new XMLHttpRequest(); s.open('GET', 'data:text/plain,sync', false); s.send(); s.responseText + s.readyState" "sync4"
    "out = []; fetch('data:text/plain,a?b#c').then(r => r.text()).then(t => out.push(t)); 'x'" "x"
    "out.join()" "a?b"
    "var q = new XMLHttpRequest(); q.open('GET', 'data:text/plain;base64,YWJj?', false); try { q.send(); 'sent' } catch (e) { e.name }" "NetworkError"
    "var q = new XMLHttpRequest(); q.open('GET', 'data:text/plain,q?1', false); q.send(); q.responseText" "q?1"
    "out = []; fetch('data:text/plain,a', {signal: AbortSignal.abort()}).catch(e => out.push(e.name)); 'x'" "x"
    "out.join()" "AbortError"
    "new Response('body', {status: 201}).status + new Request('/x', {method: 'post'}).method + new Request('/x').url" "201POSThttps://example.com/x"
    ;; only the standard methods are upper-cased; forbidden ones, bad tokens
    ;; and a body with GET are TypeErrors
    "new Request('/x', {method: 'patch'}).method + new Request('/x', {method: 'delete'}).method" "patchDELETE"
    "['connect', 'TRACE', 'track', 'a b', ''].map(m => { try { new Request('/x', {method: m}); return 'ok'; } catch (e) { return e.name; } }).join()" "TypeError,TypeError,TypeError,TypeError,TypeError"
    "try { new Request('/x', {body: 'b'}); 'ok' } catch (e) { e.name }" "TypeError"))

(deftest observers-and-custom-elements
  (js-all "<!doctype html><body><div id=a></div><x-early></x-early></body>"
    "var a = document.getElementById('a'), log = []; var mo = new MutationObserver(rs => rs.forEach(r => log.push(r.type + (r.attributeName || '') + r.addedNodes.length + r.removedNodes.length + (r.oldValue || '')))); mo.observe(a, {childList: true, attributes: true, attributeOldValue: true, characterData: true, subtree: true}); a.setAttribute('k', '1'); a.setAttribute('k', '2'); a.textContent = 'x'; a.firstChild.data = 'y'; a.firstChild.remove(); log.length" "0"
    "log.join()" "attributesk00,attributesk001,childList10,characterData00,childList01"
    "mo.disconnect(); a.setAttribute('k', '3'); mo.takeRecords().length" "0"
    "log = []; class XE extends HTMLElement { static observedAttributes = ['v']; constructor() { super(); log.push('ctor') } connectedCallback() { log.push('connected') } disconnectedCallback() { log.push('disconnected') } attributeChangedCallback(n, o, v) { log.push(n + o + v) } hello() { return 'hi' } }; customElements.define('x-early', XE); log.join()" "ctor,connected"
    "var e = document.querySelector('x-early'); (e instanceof XE) + e.hello() + (customElements.get('x-early') === XE)" "truehitrue"
    "log = []; var n = document.createElement('x-early'); n.setAttribute('v', '1'); a.appendChild(n); n.remove(); log.join()" "ctor,vnull1,connected,disconnected"
    "log = []; a.innerHTML = '<x-early v=q></x-early>'; log.join() + (a.firstChild instanceof XE)" "ctor,vnullq,connectedtrue"
    "var made = new XE(); made.localName + made.hello()" "x-earlyhi"
    "var done = ''; customElements.whenDefined('x-late').then(() => done = 'late'); customElements.define('x-late', class extends HTMLElement {}); 'x'" "x"
    "done" "late"
    "var host = document.createElement('div'); var root = host.attachShadow({mode: 'open'}); root.innerHTML = '<slot></slot>'; (host.shadowRoot === root) + root.host.tagName + root.childNodes.length + root.mode" "trueDIV1open"))

(deftest script-loading
  (let ((w (make-test-window "<!doctype html><head><script>var order = ['head']; document.addEventListener('DOMContentLoaded', () => order.push('DCL')); window.addEventListener('load', () => order.push('load')); document.addEventListener('readystatechange', () => order.push('rs-' + document.readyState));</script>
<script defer src='data:text/javascript,order.push(\"defer-\" + document.readyState)'></script>
<script src='data:text/javascript,order.push(\"external\" + (document.currentScript.src.length > 0))'></script></head>
<body><script>order.push('body' + document.body.childNodes.length + document.readyState); document.write('<p id=w>written</p>');</script>
<script type='text/template'>order.push('template')</script>
<script type=module>order.push('module' + (document.currentScript === null) + document.readyState)</script>
<script>order.push('after-write' + !!document.getElementById('w'))</script>
<script>throw new Error('one bad script')</script>
<script>order.push('still running')</script>
<noscript><p id=ns>no script</p></noscript></body>")))
    (is-equal "head,externaltrue,body1loading,after-writetrue,still running,rs-interactive,defer-interactive,moduletrueinteractive,DCL,rs-complete,load"
              (js w "order.join()"))
    (is-equal "null" (js w "String(document.getElementById('ns'))"))
    (is-equal 1 (length (clairn/script:window-errors w)))
    (is-equal "dyn" (progn
                      (js w "var s = document.createElement('script'); s.textContent = 'window.dyn = \"dyn\"'; document.body.appendChild(s);")
                      (js w "dyn")))
    (is-equal "1,loaded" (progn
                           (js w "var e = document.createElement('script'); e.src = 'data:text/javascript,window.ext = 1'; e.onload = () => window.extLoaded = 'loaded'; document.head.appendChild(e);")
                           (js w "ext + ',' + extLoaded")))
    (is-equal "undefined" (progn
                            (js w "document.body.insertAdjacentHTML('beforeend', '<script>window.inner = 1</scr' + 'ipt>')")
                            (js w "typeof inner")))))

(deftest document-write-in-a-loop
  ;; as Chrome: the writes of one script go in in the order they were made,
  ;; in the top document and in a srcdoc iframe
  (let ((w (make-test-window "<!doctype html><body><script>for (let i = 0; i < 4; i++) document.write('<p>' + i + '</p>')</script><b>after</b><iframe id=f srcdoc=\"<script>for (let i = 0; i < 3; i++) document.write('<p>' + i + '</p>')</script>\"></iframe>")))
    (is-equal "0,1,2,3,after"
              (js w "[...document.querySelectorAll('p, b')].map(p => p.textContent).join()"))
    (is-equal "0,1,2"
              (js w "[...f.contentDocument.querySelectorAll('p')].map(p => p.textContent).join()"))))

(deftest document-write-is-parsed-at-once
  ;; HTML: what a script writes is parsed before document.write returns;
  ;; an external script that it writes runs when the writer ends
  (let ((w (make-test-window "<!doctype html><body><script>var order = []; document.write('<p id=w>x</p><script src=\"data:text/javascript,order.push(2)\"></scr' + 'ipt>'); order.push(document.getElementById('w') ? 'found' : 'none'); order.push(1)</script><script>order.push(3)</script>")))
    (is-equal "found,1,2,3" (js w "order.join()"))))

(deftest document-write-one-character-at-a-time
  ;; a character reference, an end tag or "<![CDATA[" that one write cuts
  ;; is read when the next write completes it (WPT document-write/034, 042)
  (let ((w (make-test-window "<!doctype html><body><script>for (const c of '<svg><![CDATA[x]]></svg><textarea><b></textarea>') document.write(c); document.write('<p>&not')</script>in;abc</p>")))
    (is-equal "svg:x|textarea:<b>|p:∉abc"
              (js w "[...document.body.children].filter(e => e.localName != 'script').map(e => e.localName + ':' + e.textContent).join('|')"))))

(deftest document-open-write-close
  ;; open() empties the document, write() adds to a new parser, close()
  ;; ends it; a write after the load opens the document again
  (let ((w (make-test-window "<!doctype html><body><p>old</p><iframe id=f></iframe>")))
    (is-equal "<p id=\"n\">new</p>|complete"
              (js w "var d = f.contentDocument; d.open(); d.write('<p id=n>new'); d.write('</p>'); d.close(); d.body.innerHTML + '|' + d.readyState"))
    (is-equal "true" (js w "f.contentDocument.open() === f.contentDocument"))
    (is-equal "replaced"
              (js w "f.contentDocument.close(); f.contentDocument.write('<b>replaced</b>'); f.contentDocument.close(); f.contentDocument.body.textContent"))))

(deftest document-open-in-domcontentloaded-still-loads
  ;; open() and close() in DOMContentLoaded, before the load event of the
  ;; document: the load event still comes, and the document completes
  (let ((w (make-test-window "<!doctype html><body><script>var loads = 0</script><iframe id=f onload=\"loads++\" srcdoc=\"<script>document.addEventListener('DOMContentLoaded', () => { document.open(); document.write('<p>new</p>'); document.close(); })</script>\"></iframe>")))
    (is-equal "1|new|complete"
              (js w "loads + '|' + f.contentDocument.body.textContent + '|' + f.contentDocument.readyState"))))

(deftest unload-window-fires-pagehide-and-unload
  ;; pagehide then unload, the parent before its frames; document.open
  ;; does nothing while the document unloads
  (let ((w (make-test-window "<!doctype html><body><p id=p>kept</p><script>var log = []; addEventListener('pagehide', e => log.push('pagehide' + e.persisted)); addEventListener('unload', () => { document.open(); log.push('unload') })</script><iframe srcdoc=\"<script>addEventListener('unload', () => parent.log.push('child'))</script>\"></iframe>")))
    (clairn/script:unload-window w)
    (is-equal "pagehidefalse,unload,child|kept"
              (js w "log.join() + '|' + document.getElementById('p').textContent"))))

(deftest a-srcdoc-document-is-in-no-quirks-mode
  ;; the document of an iframe srcdoc is never in quirks mode, whatever its
  ;; doctype (Chrome: CSS1Compat)
  (let ((w (make-test-window "<!doctype html><iframe id=f srcdoc=\"<p>x\"></iframe><iframe id=g srcdoc=\"<!DOCTYPE html PUBLIC '-//W3C//DTD HTML 4.01 Transitional//EN'><p>x\"></iframe>")))
    (is-equal "CSS1Compat,CSS1Compat"
              (js w "f.contentDocument.compatMode + ',' + g.contentDocument.compatMode"))))

(deftest frames
  (js-all "<!doctype html><body><iframe id=f></iframe><div id=d></div></body>"
    "var f = document.getElementById('f'), w = f.contentWindow; (w !== window) + ',' + (w.parent === window) + ',' + (w.top === window) + ',' + (w.frameElement === f) + ',' + (f.contentDocument === w.document) + ',' + (w.document.defaultView === w)"
    "true,true,true,true,true,true"
    "var cd = w.document; cd.open(); cd.write('<p id=x>hi</p>'); cd.close(); cd.body.innerHTML + cd.getElementById('x').textContent" "<p id=\"x\">hi</p>hi"
    "w.eval('typeof document + (parent === top) + parent.document.getElementById(\"d\").id')" "objecttrued"
    "try { w.eval('throw new TypeError(\"inner\")') } catch (e) { 'caught ' + e.message }" "caught inner"
    "w.foo = 5; w.eval('foo + 1') + document.title + (document.defaultView === window)" "6true"
    "var l = []; w.setTimeout(() => l.push('t'), 0); w.addEventListener('message', e => l.push(e.data)); w.postMessage('m', '*'); 'x'" "x"
    "l.join()" "m,t"))

(deftest window-post-message-transfers-ports
  ;; postMessage(message, targetOrigin, transfer) of a window gives the
  ;; receiver the transferred MessagePorts, made in its realm (#141)
  (js-all "<!doctype html><body><iframe srcdoc=\"<script>onmessage = e => { const p = e.ports[0]; p.onmessage = m => p.postMessage('echo ' + m.data + ' ' + (m.target instanceof MessagePort)); p.postMessage('ready ' + e.ports.length + ' ' + (e.data.p === p) + ' ' + Object.isFrozen(e.ports)) }</script>\"></iframe></body>"
    "var log = []; var mc = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); frames[0].postMessage({p: mc.port2}, '*', [mc.port2]); 'x'" "x"
    "log.join()" "ready 1 true true"
    "mc.port1.postMessage('hi'); 'x'" "x"
    "log.join()" "ready 1 true true,echo hi true"
    "try { postMessage('', 'http://foo bar', []) } catch (e) { e.name }" "SyntaxError"
    "var c2 = new MessageChannel(); try { postMessage('', '*', [c2.port1, c2.port1]) } catch (e) { e.name }" "DataCloneError"
    "try { postMessage('', {transfer: null}) } catch (e) { e.name }" "TypeError"
    "log = []; onmessage = e => log.push(e.data + e.ports.length); postMessage('a', 'http://example.org'); postMessage('b', {targetOrigin: '/', transfer: [c2.port1]}); 'x'" "x"
    "log.join()" "b1"
    "try { structuredClone(0, {transfer: [c2.port1]}) } catch (e) { e.name }" "DataCloneError"
    "var c4 = new MessageChannel(); var q = structuredClone({q: c4.port1}, {transfer: [c4.port1]}).q; log = []; q.onmessage = e => log.push('q ' + e.data); c4.port2.postMessage('z'); String(q !== c4.port1 && q instanceof MessagePort)" "true"
    "log.join()" "q z"))

(deftest shadow-trees
  (js-all "<!doctype html><body><div id=host><span slot=a>light</span></div></body>"
    "var log = []; customElements.define('x-in', class extends HTMLElement { connectedCallback() { log.push('in connected ' + this.isConnected) } }); var host = document.getElementById('host'); var root = host.attachShadow({mode: 'open'}); root.innerHTML = '<p>shadow <slot name=a></slot><x-in></x-in></p>'; log.join()" "in connected true"
    "root.querySelector('p').isConnected + ',' + (root.querySelector('p').getRootNode() === root) + ',' + (root.querySelector('p').getRootNode({composed: true}) === document) + ',' + (document.querySelector('p') === null)" "true,true,true,true"
    "var path = []; host.addEventListener('ping', e => path.push('host')); root.addEventListener('ping', e => path.push('root')); root.querySelector('p').dispatchEvent(new Event('ping', {bubbles: true, composed: true})); root.querySelector('p').dispatchEvent(new Event('ping', {bubbles: true})); path.join()" "root,host,root"))

(deftest frame-documents
  (js-all "<!doctype html><body><script>var log = []; window.addEventListener('message', e => log.push('parent got ' + e.data + ' from child:' + (e.source === frames[0])));</script>
<iframe id=f name=kid srcdoc=\"<p id=x>inner</p><script>window.inner = 7; parent.log.push('child ran'); window.addEventListener('message', e => { parent.log.push('child got ' + e.data + (e.source === parent)); e.source.postMessage('pong', '*') });</script>\"></iframe>
<iframe id=g src='data:text/html,<title>G</title><b>data frame</b>'></iframe></body>"
    "var f = document.getElementById('f'); f.contentWindow.inner + f.contentDocument.getElementById('x').textContent + log.join()" "7innerchild ran"
    "window.length + ',' + (frames[0] === f.contentWindow) + ',' + (window.kid === f.contentWindow) + ',' + (f.contentWindow.frameElement === f) + ',' + f.contentWindow.location.href" "2,true,true,true,about:srcdoc"
    ;; (a data: URL is of another origin: as Chrome, no document)
    "String(document.getElementById('g').contentDocument)" "null"
    "log = []; f.contentWindow.postMessage('ping', '*'); 'x'" "x"
    "log.join()" "child got pingtrue,parent got pong from child:true"
    "var loads = 0; var g = document.getElementById('g'); g.onload = () => loads++; g.src = 'data:text/html,<i>second</i>'; 'x'" "x"
    "loads + String(g.contentDocument)" "1null"
    "g.srcdoc = '<u>third</u>'; 'x'" "x"
    "loads + g.contentDocument.body.innerHTML" "2<u>third</u>"
    "var h = document.createElement('iframe'); h.onload = () => loads += 10; document.body.appendChild(h); h.contentDocument.body.childNodes.length + h.contentWindow.location.href" "0about:blank"
    "loads" "12"))

(deftest location-ancestor-origins
  ;; (HTML) the origins of the documents a frame is in, from its parent up;
  ;; an iframe with referrerpolicy=no-referrer (same-origin, to a document
  ;; of another origin) hides its parent's origin, and the origins of that
  ;; origin just above it, from its document and the frames in it (#283)
  (js-all "<!doctype html><body><script>var got = []; onmessage = e => got.push(e.data)</script>
<iframe id=f srcdoc=\"<iframe id=g srcdoc='x'></iframe><iframe id=n referrerpolicy=no-referrer srcdoc='<iframe srcdoc=y></iframe>'></iframe>\"></iframe>
<iframe id=h referrerpolicy=no-referrer></iframe>
<iframe id=s referrerpolicy=same-origin srcdoc='x'></iframe>
<iframe id=d referrerpolicy=same-origin src=\"data:text/html,<script>parent.postMessage(Array.from(location.ancestorOrigins).join(), '*')</script>\"></iframe></body>"
    "location.ancestorOrigins.length + ',' + Object.prototype.toString.call(location.ancestorOrigins)" "0,[object DOMStringList]"
    "var fw = f.contentWindow; Array.from(fw.location.ancestorOrigins).join()" "https://example.com"
    "var fd = f.contentDocument; Array.from(fd.getElementById('g').contentWindow.location.ancestorOrigins).join()" "https://example.com,https://example.com"
    "Array.from(fd.getElementById('n').contentWindow.location.ancestorOrigins).join()" "null,null"
    "Array.from(fd.getElementById('n').contentWindow.frames[0].location.ancestorOrigins).join()" "https://example.com,null,null"
    "Array.from(h.contentWindow.location.ancestorOrigins).join() + ',' + Array.from(s.contentWindow.location.ancestorOrigins).join()" "null,https://example.com"
    "got.join()" "null"
    "var a = fw.location.ancestorOrigins; (a === fw.location.ancestorOrigins) + ',' + a.item(0) + ',' + a.item(1) + ',' + a.contains('https://example.com') + ',' + a[0]" "true,https://example.com,null,true,https://example.com"
    ;; (the referrerpolicy as the navigation began)
    "h.referrerPolicy = ''; Array.from(h.contentWindow.location.ancestorOrigins).join()" "null"
    ;; (a Location without a document: a new empty list)
    "var l = fw.location; f.remove(); (l.ancestorOrigins !== a) + ',' + l.ancestorOrigins.length + ',' + (l.ancestorOrigins === l.ancestorOrigins)" "true,0,true"))

(deftest object-elements-show-documents
  ;; (HTML) an object whose data is a document shows it in its nested
  ;; browsing context, loaded from a task (#283)
  (js-all "<!doctype html><body><script>var got = []; onmessage = e => got.push(e.data)</script>
<object id=d data=\"data:text/html,<script>parent.postMessage(location.ancestorOrigins[0] + ' ' + (parent === top), '*')</script>\"></object></body>"
    "got.join()" "https://example.com true"
    "var o = document.createElement('object'); o.setAttribute('referrerpolicy', 'no-referrer'); o.data = 'about:blank'; var loads = 0; o.onload = () => loads++; document.body.append(o); String(o.contentWindow)" "null"
    "loads + ' ' + Array.from(o.contentWindow.location.ancestorOrigins).join() + ' ' + (o.contentDocument.defaultView === o.contentWindow) + ' ' + (o.contentWindow.frameElement === o)" "1 https://example.com true true"
    "var w = o.contentWindow; o.remove(); String(o.contentWindow) + ' ' + w.closed" "null true"
    ;; (an embed too, from its src; its window is among those of the page)
    "var e = document.createElement('embed'); e.src = 'about:blank'; e.onload = () => loads++; document.body.append(e); frames.length" "1"
    "loads + ' ' + frames.length + ' ' + (frames[1].frameElement === e) + ' ' + frames[1].origin" "2 2 true https://example.com"))

(deftest removed-frames-are-let-go
  ;; the table of the WindowProxies of the frames (in the top-level window)
  ;; keeps no frame that is removed: it kept the element, and with it the
  ;; documents and windows of the frame, as long as the page (#286).  A
  ;; frame put back has a new browsing context and WindowProxy.
  (let* ((w (make-test-window "<!doctype html><body><iframe id=a></iframe><iframe id=b></iframe></body>"))
         (a (clairn/dom:get-element-by-id (clairn/script:window-document w) "a")))
    (flet ((proxies ()
             (let ((table (gethash :window-proxies (clairn/script:window-data w))))
               (if table (hash-table-count table) 0))))
      (is-equal "true,true" (js w "var a = document.getElementById('a'), b = document.getElementById('b'); var pa = a.contentWindow; String(pa === frames[0]) + ',' + String(b.contentWindow === frames[1])"))
      (is-equal 2 (proxies))
      (is-equal "null,1" (js w "a.remove(); String(a.contentWindow) + ',' + frames.length"))
      (is-equal 1 (proxies))
      ;; (nor does the element keep the window of the frame)
      (is-equal nil (getf (clairn/dom:node-plist a) :content-window))
      (is-equal "true,true,2,true,true" (js w "document.body.appendChild(a); [a.contentWindow !== null, a.contentWindow !== pa, frames.length, a.contentWindow === frames[1], a.contentWindow.frameElement === a].join()"))
      (is-equal 2 (proxies))
      (is-equal "0" (js w "document.body.textContent = ''; String(frames.length)"))
      (is-equal 0 (proxies)))))

(deftest frame-browsing-context-names
  ;; window.name of a frame: its name attribute, kept when the frame
  ;; navigates (a safeframe of ads reads its creative from window.name)
  (js-all "<!doctype html><body><iframe id=f name=kid srcdoc=\"<script>parent.seen = window.name</script>\"></iframe></body>"
    "var f = document.getElementById('f'); seen + ',' + f.contentWindow.name" "kid,kid"
    "f.name = 'other'; f.contentWindow.name" "other"
    "f.contentWindow.name = 'set'; f.getAttribute('name') + ',' + f.contentWindow.name" "other,set"
    ;; (a frame of another origin tells its name by a message)
    "onmessage = e => seen = e.data; f.removeAttribute('srcdoc'); f.src = 'data:text/html,<script>parent.postMessage(window.name, \"*\")</script>'; 'x'" "x"
    "seen" "set"
    "var g = document.createElement('iframe'); g.name = '1-0-45;5;hello{}'; g.srcdoc = '<script>parent.got = window.name; window.name = \"\"</script>'; document.body.appendChild(g); 'x'" "x"
    "got + ',' + g.contentWindow.name.length" "1-0-45;5;hello{},0"))

(deftest document-location-is-unforgeable
  ;; HTML: Document's location is [LegacyUnforgeable]: an own accessor of
  ;; each document, the same getter and setter for all; null out of a
  ;; browsing context
  (js-all "<!doctype html><body></body>"
    "var d = Object.getOwnPropertyDescriptor(document, 'location'), e = Object.getOwnPropertyDescriptor(new Document(), 'location'); [d.get === e.get, d.set === e.set, d.configurable, 'location' in Document.prototype].join()"
    "true,true,false,false"
    "[document.location === location, document.implementation.createHTMLDocument('').location].join()"
    "true,"))

(deftest frames-are-there-before-they-load
  ;; as Chrome (WPT location-protocol-setter): an iframe inserted has its
  ;; window at once, which shows about:blank until its document comes
  ;; (window.length was 0 and self[0] undefined until then)
  (js-all "<!doctype html><body><iframe src='data:text/html,<p>x'></iframe><iframe srcdoc='<p>y'></iframe><script>var early = [frames.length, typeof self[0], typeof self[1], self[0].location.href].join()</script></body>"
    "early" "2,object,object,about:blank"
    ;; (the data: URL is of another origin, once it is loaded)
    "[frames.length, (() => { try { return self[0].document } catch (e) { return e.name } })(), self[1].document.body.textContent, self[1] === document.querySelectorAll('iframe')[1].contentWindow].join()"
    "2,SecurityError,y,true"))

;; (T runs the function of the page: a value, "fn" or the name of the error)
(defparameter *cross-origin-page*
  "<!doctype html><body><iframe id=f></iframe><script>
function t(f) { try { var v = f(); return typeof v == 'function' ? 'fn' : String(v) } catch (e) { return e.name } }
var w = f.contentWindow, before = w.document.URL, got = [];
onmessage = e => got.push(e.data);
f.src = \"data:text/html,<script>parent.postMessage([String(frameElement), (() => { try { parent.document; return 'ok' } catch (e) { return e.name } })(), parent === top].join(), '*')<\\/script>\";
</script></body>")

(deftest cross-origin-window-proxy-shows-only-its-members
  ;; as Chrome (WPT cross-origin-objects): the WindowProxy of a frame of
  ;; another origin, kept from when it was of the same origin, gives only
  ;; the members that the spec lets through; others throw SecurityError;
  ;; the frame sees no frameElement and no document of its parent
  (js-all *cross-origin-page*
    "before" "about:blank"
    "[w === f.contentWindow, t(() => w.closed), t(() => w.frames === w), t(() => w.length), t(() => w.top === window), t(() => w.parent === window), t(() => w.self === w), t(() => w.window === w), t(() => w.postMessage), t(() => w.focus), t(() => w.blur), t(() => w.close), t(() => w.opener), t(() => w.then), t(() => w[Symbol.toStringTag])].join()"
    "true,false,true,0,true,true,true,true,fn,fn,fn,fn,null,undefined,undefined"
    "[t(() => w.document), t(() => w.name), t(() => w.foo), t(() => w.alert), t(() => { w.foo = 1 }), t(() => { w.name = 'x' }), t(() => Object.getPrototypeOf(w)), t(() => Object.defineProperty(w, 'q', {value: 1})), t(() => f.contentDocument)].join()"
    "SecurityError,SecurityError,SecurityError,SecurityError,SecurityError,SecurityError,null,SecurityError,null"
    "got.join()" "null,SecurityError,true"))

(deftest cross-origin-location-gives-only-href-and-replace
  ;; as Chrome: the Location of a frame of another origin is always the
  ;; same object; it lets set href and call replace, which navigate the
  ;; frame; reading anything throws SecurityError
  (js-all *cross-origin-page*
    "var l = w.location; [l === w.location, t(() => l.href), t(() => l.replace), t(() => l.toString()), t(() => l.host), t(() => { l.host = 'x' }), t(() => l.then), t(() => Object.getPrototypeOf(l)), Object.getOwnPropertyNames(l).join('/')].join()"
    "true,SecurityError,fn,SecurityError,SecurityError,SecurityError,undefined,null,href/replace/then"
    "l.href = \"data:text/html,<script>parent.postMessage('href', '*')<\\/script>\"; 'x'" "x"
    "got.slice(1).join()" "href"
    "w.location.replace(\"data:text/html,<script>parent.postMessage('replace', '*')<\\/script>\"); 'x'" "x"
    "got.slice(1).join()" "href,replace"
    "w.location = \"data:text/html,<script>parent.postMessage('assign', '*')<\\/script>\"; 'x'" "x"
    "got.slice(1).join()" "href,replace,assign"))

(deftest location-resolves-against-the-entry-document
  ;; HTML (entry settings object; WPT location_replace_session_history): a
  ;; listener of the parent that calls a function of its frame, which
  ;; sets the frame's location, resolves the URL against the parent; the
  ;; frame's own listener resolves it against the frame (whose base, data:,
  ;; takes no relative URL)
  (js-all "<!doctype html><body><iframe id=f srcdoc=\"<base href='data:,x'><script>function go() { try { location.assign('next'); return 'ok' } catch (e) { return e.name } }; var got = []; addEventListener('own', () => got.push(go()))</script>\"></iframe>"
    "var w = f.contentWindow; w.addEventListener('parent', () => w.got.push(w.go())); w.dispatchEvent(new w.Event('own')); w.dispatchEvent(new w.Event('parent')); w.got.join()"
    "SyntaxError,ok"))

(deftest location-keeps-its-prototype-and-stays-extensible
  ;; HTML (WPT location-prototype-setting-same-origin,
  ;; location-prevent-extensions): its prototype can be set only to the one
  ;; it has, and it cannot be made non-extensible
  (js-all "<p>x</p>"
    "Reflect.setPrototypeOf(location, {}) + ' ' + Reflect.setPrototypeOf(location, Location.prototype) + ' ' + (Object.getPrototypeOf(location) === Location.prototype)"
    "false true true"
    "try { Object.setPrototypeOf(location, null); 'no' } catch (e) { e.constructor.name }"
    "TypeError"
    "try { location.__proto__ = {}; 'no' } catch (e) { e.constructor.name }"
    "TypeError"
    "Reflect.preventExtensions(location) + ' ' + Object.isExtensible(location)"
    "false true"
    "try { Object.preventExtensions(location); 'no' } catch (e) { e.constructor.name }"
    "TypeError"))

(deftest location-members-are-unforgeable
  ;; HTML, WebIDL [LegacyUnforgeable] (WPT location-stringifier,
  ;; location-valueof, location-prototype-no-toString-valueOf): the members
  ;; are own properties of the instance that cannot be configured, valueOf
  ;; and Symbol.toPrimitive too; the prototype has none; the members throw
  ;; for another this, the window too
  (js-all "<p>x</p>"
    "var d = Object.getOwnPropertyDescriptor(location, 'href'); [typeof d.get, d.enumerable, d.configurable].join()"
    "function,true,false"
    "var d = Object.getOwnPropertyDescriptor(location, 'toString'); [d.enumerable, d.writable, d.configurable].join()"
    "true,false,false"
    "[location.valueOf === Object.prototype.valueOf, location[Symbol.toPrimitive], Object.getOwnPropertyDescriptor(location, 'valueOf').enumerable].join()"
    "true,,false"
    "Object.getOwnPropertyNames(Location.prototype).join()"
    "constructor"
    "try { Object.defineProperty(location, 'toString', { get() {}, configurable: true }); 'no' } catch (e) { e.name }"
    "TypeError"
    "[{}, window, null].map(v => { try { location.toString.call(v); return 'no' } catch (e) { return e.name } }).join()"
    "TypeError,TypeError,TypeError"
    "String(location)"
    "https://example.com/dir/page.html?q=1#frag"))

(deftest location-prototype-cycle
  ;; HTML (WPT allow_prototype_cycle_through_location): Location's
  ;; [[GetPrototypeOf]] is exotic, so Location.prototype may get location as
  ;; its prototype; a lookup around the cycle ends with a stack overflow
  (js-all "<p>x</p>"
    "var P = Location.prototype; Object.setPrototypeOf(P, location); [Object.getPrototypeOf(P) === location, Object.getPrototypeOf(location) === P].join()"
    "true,true"
    "try { P.nothing; 'no' } catch (e) { e.name }"
    "RangeError"
    "Object.setPrototypeOf(P, Object.prototype); String(location.nothing)"
    "undefined"))

(deftest pathname-setter-keeps-question-mark-and-hash-in-the-path
  ;; URL (WPT location-pathname-setter-question-mark): with the path start
  ;; state override, "?" and "#" are part of the path
  (js-all "<p>x</p>"
    "var a = document.createElement('a'); a.href = 'https://a.test/x?q#f'; a.pathname = '?'; a.href"
    "https://a.test/%3F?q#f"
    "a.pathname = 'b#c'; a.pathname"
    "/b%23c"))

(deftest location-hash-and-about-blank-query
  ;; HTML: setting the empty hash where there is none does nothing; a frame
  ;; of about:blank with a query keeps it (WPT location_search)
  (js-all "<p>x</p>"
    "var f = document.createElement('iframe'); f.src = 'about:blank?foo'; document.body.append(f); [f.contentWindow.location.search, f.contentWindow.location.href].join()"
    "?foo,about:blank?foo"
    "history.replaceState(null, '', 'page.html'); location.hash = ''; location.href"
    "https://example.com/dir/page.html"))

(deftest too-many-navigations-are-ignored
  ;; as Chrome (WPT history_*_too_many_calls): after 200 changes of the
  ;; history or navigations in 10 s, the others do nothing
  (js-all "<p>x</p>"
    "var n = 0; for (let i = 0; i < 300; i++) { history.replaceState(i, '', '#r' + i); if (history.state === i) n++ } n + ' ' + location.hash"
    "200 #r199"
    "location.hash = 'h'; history.pushState(1, ''); location.hash + ' ' + history.state"
    "#r199 199"))

(deftest push-state-checks-the-url-and-the-document
  ;; HTML: a URL of another origin cannot be pushed; the history of a frame
  ;; that was removed throws
  (js-all "<!doctype html><body></body>"
    "['https://other.example/', 'http://example.com/', 'https://example.com:8443/', '/other?q#f'].map(u => { try { history.pushState(1, '', u); return location.pathname } catch (e) { return e.name } }).join()"
    "SecurityError,SecurityError,SecurityError,/other"
    "var f = document.createElement('iframe'); document.body.appendChild(f); var h = f.contentWindow.history; f.remove(); ['pushState', 'replaceState', 'back', 'forward'].map(m => { try { h[m](1, ''); return 'ok' } catch (e) { return e.name } }).join()"
    "SecurityError,SecurityError,SecurityError,SecurityError"
    ;; the attributes too (WPT history_properties_only_fully_active)
    "['length', 'state', 'scrollRestoration'].map(p => { try { h[p]; return 'ok' } catch (e) { return e.name } }).join()"
    "SecurityError,SecurityError,SecurityError"))

(deftest push-state-with-the-empty-url-keeps-the-url
  ;; HTML (WPT pushstate-replacestate-empty-string): the empty string, as
  ;; null, keeps the document's URL, its fragment too, whatever the base
  (js-all "<!doctype html><base href='/the-base'><body></body>"
    "history.pushState(1, '', ''); location.href"
    "https://example.com/dir/page.html?q=1#frag"
    "history.replaceState(2, '', ''); location.href + ' ' + history.state"
    "https://example.com/dir/page.html?q=1#frag 2"))

(deftest location-protocol-setter-checks-the-scheme
  ;; as Chrome (WPT location-protocol-setter): a value that does not begin
  ;; with a scheme throws a SyntaxError; a scheme that is not HTTP(S), or
  ;; that the URL cannot take, does not navigate
  (js-all "<!doctype html><body></body>"
    "['\\x00', '\\x09', ' ', ':', 'x\\x00', '\\u2020x', 'x\\u2020', 'X\\x7F', ''].map(v => { try { location.protocol = v; return 'ok' } catch (e) { return e.name } }).join()"
    "SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError,SyntaxError"
    "location.protocol = 'file:'; location.protocol = 'ftp'; location.href"
    "https://example.com/dir/page.html?q=1#frag"
    "var u = new URL('http://a.example:21/'); u.protocol = 'ftp'; u.protocol = 'x\\x00'; u.href" "ftp://a.example/"))

(deftest frame-ranges-and-realms
  (js-all "<!doctype html><body></body>"
    ;; an iframe inserted without src has loaded about:blank when appendChild returns
    "var n = 0, h = document.createElement('iframe'); document.body.appendChild(h); h.onload = () => n++; 'x'" "x"
    "n" "0"
    ;; a range that the parent made on nodes of the frame follows the changes of the frame
    "var d = h.contentDocument, other = document.implementation.createHTMLDocument(''); other.body.innerHTML = '<p>abcdefghij</p>'; var p = other.body.firstChild.cloneNode(true); d.body.appendChild(p); var t = p.firstChild, r = d.createRange(); r.setStart(t, 2); r.setEnd(t, 8); t.deleteData(2, 6); r.startOffset + ',' + r.endOffset"
    "2,2"
    ;; a member of the frame's interfaces throws the frame's DOMException
    "try { d.createElement('a b') } catch (e) { (e instanceof h.contentWindow.DOMException) + ',' + (e instanceof DOMException) }"
    "true,false"
    ;; the parent reads a live list of the frame's nodes after the frame changed them
    "var q = d.createElement('div'); q.innerHTML = '<i></i><b></b>'; var cn = q.childNodes; cn.length; h.contentWindow.eval('document').body.appendChild(q); h.contentWindow.Node.prototype.removeChild.call(q, q.firstChild); cn.length + ',' + q.firstChild.nodeName"
    "1,B"
    ;; the objects of the frame's nodes, its ranges and the documents its
    ;; members make are of the frame's realm, even when the parent first reads them
    "var r2 = d.createRange(), od = d.implementation.createHTMLDocument(''), fr = od.createRange(); (d.body instanceof h.contentWindow.HTMLBodyElement) + ',' + (r2 instanceof h.contentWindow.Range) + ',' + (od.body instanceof h.contentWindow.HTMLBodyElement) + ',' + (fr instanceof h.contentWindow.Range)"
    "true,true,true,true"
    "try { fr.setStart(od.body, 5) } catch (e) { (e instanceof h.contentWindow.DOMException) + e.name }"
    "trueIndexSizeError"
    ;; surroundContents with a text node throws (it cannot take the contents)
    "var tp = d.createElement('p'); tp.textContent = 'abc'; var sr = d.createRange(); sr.setStart(tp.firstChild, 0); try { sr.surroundContents(d.createTextNode('x')); 'none' } catch (e) { e.name }"
    "HierarchyRequestError"
    ;; a node moved to another document before it had an object keeps the
    ;; realm it was made in; createHTMLDocument makes the document in the
    ;; realm of the DOMImplementation
    "var fp = d.createElement('div'); fp.innerHTML = '<i></i>'; document.body.appendChild(fp); (fp.firstChild instanceof h.contentWindow.HTMLElement) + ',' + (h.contentWindow.DOMImplementation.prototype.createHTMLDocument.call(document.implementation, '') instanceof Document)"
    "true,true"))

(deftest frames-delay-the-load-of-the-page
  ;; as Chrome: the load event of the page comes after those of its frames
  ;; (and of the frames in them); a frame removed no longer delays it (the
  ;; page's load came first)
  (js-all "<!doctype html><body><script>var log = []; addEventListener('load', () => log.push('load'))</script><iframe src='data:text/html,d' onload=\"log.push('d')\"></iframe><iframe src=\"data:text/html,<iframe src='data:text/html,x'></iframe>\" onload=\"log.push('n')\"></iframe><script>var r = document.createElement('iframe'); r.src = 'data:text/html,r'; r.onload = () => log.push('r'); document.body.appendChild(r); r.remove(); var f = document.createElement('iframe'); f.onload = () => log.push('blank'); document.body.appendChild(f)</script></body>"
    "log.join()" "blank,d,n,load"))

(deftest body-onload-with-iframe
  ;; the load event of an iframe passing the body does not make the body's
  ;; onload a handler of the body: it stays the window's
  (js-all "<!doctype html><body onload='window.loaded = 1'><iframe></iframe><script>window.a = typeof window.onload</script></body>"
    "document.body.onload === window.onload" "true"
    "a + ',' + typeof window.onload" "function,function"))

(deftest post-connection-steps
  (js-all "<!doctype html><body></body>"
    ;; the scripts inserted together run after all the nodes are in, in tree
    ;; order; a script's source is the text of its text children only
    "var log = []; window.rec = x => log.push(x); var s1 = document.createElement('script'), s2 = document.createElement('script'); s1.textContent = 'rec(1)'; s2.textContent = 'rec(2)'; s1.appendChild(s2); var div = document.createElement('div'); div.appendChild(s1); document.body.appendChild(div); log.join()"
    "1,2"
    ;; a script that had no text runs when it gets one (children changed)
    "log = []; var e = document.createElement('script'); document.body.appendChild(e); e.appendChild(document.createTextNode('rec(3)')); log.join()"
    "3"
    ;; an earlier script does not see the window of a later iframe; a later one does
    "var ifr = document.createElement('iframe'), s3 = document.createElement('script'); s3.textContent = 'rec(String(ifr.contentWindow))'; var f = document.createDocumentFragment(); f.append(s3, ifr); log = []; document.body.append(f); log.join() + ',' + (ifr.contentWindow !== null)"
    "null,true"
    "var ifr2 = document.createElement('iframe'), s4 = document.createElement('script'); s4.textContent = 'rec(ifr2.contentWindow !== null)'; log = []; document.body.append(ifr2, s4); log.join()"
    "true"
    ;; a script inserted into a frame's document runs in the frame; window[i]
    ;; follows the frames that are removed
    "var d = ifr2.contentDocument, w = ifr2.contentWindow; w.rec = rec; var s5 = d.createElement('script'); s5.textContent = 'rec(typeof frameElement)'; log = []; d.body.append(s5); log.join()"
    "object"
    "window.length + ',' + (window[1] === ifr2.contentWindow)" "2,true"
    "ifr.remove(); window.length + ',' + (window[0] === ifr2.contentWindow) + ',' + (1 in window)" "1,true,false"))

(deftest shadow-scoping-and-retargeting
  (js-all "<!doctype html><style>p { color: red }</style><body><div id=host><b>light</b></div><div id=closed></div></body>"
    "var host = document.getElementById('host'), root = host.attachShadow({mode: 'open'}); root.innerHTML = '<style>:host { display: block } p { margin-top: 7px }</style><p id=in>in</p><slot></slot>'; var inner = root.getElementById('in'); var log = []; host.addEventListener('ping', e => log.push('host:' + e.target.id + e.eventPhase + (e.composedPath()[0] === inner))); inner.addEventListener('ping', e => log.push('inner:' + e.target.id + e.eventPhase + (window.event === undefined))); document.addEventListener('ping', e => log.push('doc:' + e.target.id + (window.event === e))); inner.dispatchEvent(new Event('ping', {bubbles: true, composed: true})); log.join()"
    "inner:in2true,host:host2true,doc:hosttrue"
    "log = []; inner.dispatchEvent(new Event('ping', {composed: true})); inner.dispatchEvent(new Event('ping', {bubbles: true})); log.join()" "inner:in2true,host:host2true,inner:in2true"
    "var c = document.getElementById('closed'), cr = c.attachShadow({mode: 'closed'}); cr.innerHTML = '<i id=ci>x</i>'; var seen; c.addEventListener('ping', e => seen = e.composedPath().length + ':' + (e.composedPath()[0] === c) + ':' + e.target.id); cr.firstChild.dispatchEvent(new Event('ping', {bubbles: true, composed: true})); seen + ',' + c.shadowRoot" "5:true:closed,null"
    "var related; host.addEventListener('mouseover', e => related = e.relatedTarget.id); document.body.dispatchEvent(new MouseEvent('mouseover', {relatedTarget: inner})); host.dispatchEvent(new MouseEvent('mouseover', {relatedTarget: cr.firstChild, bubbles: true})); related" "closed")
  (when (fonts-available-p)
    (js-all "<!doctype html><style>p { color: rgb(255, 0, 0) } .t { font-size: 30px }</style><body><p id=out>doc</p><div id=host class=big><b slot=t>slotted</b></div></body>"
      "var host = document.getElementById('host'), root = host.attachShadow({mode: 'open'}); root.innerHTML = '<style>:host { display: block; border: 2px solid blue } :host(.big) p { font-weight: bold } p { color: rgb(0, 0, 255) } ::slotted(b) { text-decoration: underline } :host > h2 { font-size: 10px }</style><h2>h <slot name=t></slot></h2><p class=t>shadow</p>'; var g = (e, p) => getComputedStyle(e)[p], sp = root.querySelector('p'); [g(sp, 'color'), g(sp, 'fontWeight'), g(sp, 'fontSize'), g(host, 'display'), g(host, 'borderTopWidth'), g(root.querySelector('h2'), 'fontSize'), g(host.firstChild, 'textDecorationLine'), g(host.firstChild, 'fontSize'), g(document.getElementById('out'), 'color')].join('|')"
      "rgb(0, 0, 255)|700|16px|block|2px|10px|underline|10px|rgb(255, 0, 0)")))

(deftest shadow-part-selector
  ;; ::part() rules of the outer tree apply to the elements of the shadow
  ;; tree with that part name; they win over the shadow tree's own rules
  ;; unless those are important
  (js-all "<!doctype html><style>.x::part(btn) { color: rgb(0, 128, 0); font-weight: 700 } div::part(btn lbl) { letter-spacing: 2px } ::part(lbl) { word-spacing: 3px !important } div::part(btn):hover { color: red } ::part(nope) { color: red }</style><body><div id=h class=x></div><div id=h2></div></body>"
    "['h', 'h2'].forEach(id => { document.getElementById(id).attachShadow({mode: 'open'}).innerHTML = '<style>b { color: rgb(0, 0, 255); font-weight: 100; word-spacing: 9px !important }</style><b part=\"btn lbl\">b</b><b part=lbl>c</b>'; }); ['h', 'h2'].map(id => [...document.getElementById(id).shadowRoot.querySelectorAll('b')].map(b => { var s = getComputedStyle(b); return [s.color, s.fontWeight, s.letterSpacing, s.wordSpacing].join(); }).join(';')).join(' | ')"
    "rgb(0, 128, 0),700,2px,9px;rgb(0, 0, 255),100,normal,9px | rgb(0, 0, 255),100,2px,9px;rgb(0, 0, 255),100,normal,9px"))

(deftest shadow-part-pseudo-classes-and-exportparts
  ;; pseudo-classes after ::part() test the element of the shadow tree (the
  ;; structural ones and attribute selectors make the rule invalid);
  ;; exportparts gives the parts of a nested shadow tree names in the outer
  ;; tree, where the outer rules win over the inner ones (#193)
  (js-all "<!doctype html><style>#h::part(btn):disabled { color: rgb(0, 128, 0) } #h::part(lbl):first-child { color: red } #h::part(lbl)[x] { color: red } #h::part(lbl):not(:disabled) { letter-spacing: 2px } #o::part(outer-a) { color: rgb(1, 2, 3) } #o::part(b) { word-spacing: 4px } #o::part(c) { color: red } #o::part(in) { text-decoration-line: underline }</style><body><div id=h></div><div id=o></div></body>"
    "var r = document.getElementById('h').attachShadow({mode: 'open'}); r.innerHTML = '<button part=btn disabled>a</button><button part=btn>b</button><span part=lbl x>c</span>'; var o = document.getElementById('o').attachShadow({mode: 'open'}); o.innerHTML = '<style>#i::part(in) { text-decoration-line: line-through; color: rgb(9, 9, 9) }</style><div id=i exportparts=\"a : outer-a, b, c:, in\"></div>'; o.getElementById('i').attachShadow({mode: 'open'}).innerHTML = '<style>span { color: rgb(200, 0, 0) }</style><span part=a>a</span><span part=b>b</span><span part=c>c</span><span part=in>in</span>'; var g = e => { var s = getComputedStyle(e); return [s.color, s.letterSpacing, s.wordSpacing, s.textDecorationLine].join(); }; [...r.children].map(g).join(';') + ' | ' + [...o.getElementById('i').shadowRoot.querySelectorAll('span')].map(g).join(';')"
    "rgb(0, 128, 0),normal,0px,none;rgb(0, 0, 0),normal,0px,none;rgb(0, 0, 0),2px,0px,none | rgb(1, 2, 3),normal,0px,none;rgb(200, 0, 0),normal,4px,none;rgb(200, 0, 0),normal,0px,none;rgb(9, 9, 9),normal,0px,underline"))

(deftest shadow-focus-active-element
  ;; focus() in a shadow tree: the element matches :focus, the hosts too
  ;; and :focus-within goes up the flat tree (through the slot); the
  ;; activeElement of the document is the host, of the shadow root the
  ;; element (#196)
  (js-all "<!doctype html><body><div id=h></div></body>"
    "var h = document.getElementById('h'); var r = h.attachShadow({mode: 'open'}); r.innerHTML = '<style>button:focus { font-style: italic } div:focus-within { color: rgb(0, 128, 0) }</style><div id=w><button id=f>b</button></div><div id=sw><slot></slot></div>'; var f = r.getElementById('f'); f.focus(); var a = [r.activeElement && r.activeElement.id, document.activeElement.id, f.matches(':focus'), getComputedStyle(f).fontStyle, h.matches(':focus'), h.matches(':focus-within'), h.matches(':focus-visible'), getComputedStyle(r.getElementById('w')).color, document.body.matches(':focus-within')]; var l = document.createElement('button'); l.id = 'l'; h.appendChild(l); l.focus(); a.push(document.activeElement.id, r.activeElement, h.matches(':focus'), r.getElementById('sw').matches(':focus-within'), getComputedStyle(r.getElementById('w')).color); f.focus(); f.remove(); a.push(document.activeElement.tagName, h.matches(':focus'), h.matches(':focus-within')); a.join()"
    "f,h,true,italic,true,true,false,rgb(0, 128, 0),true,l,,false,true,rgb(0, 0, 0),BODY,false,false"))

(deftest shadow-part-pseudo-elements
  ;; a pseudo-element after ::part() is the pseudo-element of the part (#197)
  (js-all "<!doctype html><style>#h::part(a)::before { content: 'B'; color: rgb(255, 0, 0) } #h::part(a)::after { content: 'A' } #h::part(a):disabled::after { content: 'D' } #h::part(i)::placeholder { color: rgb(0, 128, 0) } #h::part(a)::part(b)::before { content: 'X' }</style><body><div id=h></div></body>"
    "var r = document.getElementById('h').attachShadow({mode: 'open'}); r.innerHTML = '<span id=a part=a>t</span><input id=i part=i placeholder=p><button id=d part=a disabled>d</button>'; var a = r.getElementById('a'); var b = getComputedStyle(a, '::before'); [b.content, b.color, getComputedStyle(a, '::after').content, getComputedStyle(r.getElementById('d'), '::after').content, getComputedStyle(r.getElementById('i'), '::placeholder').color].join()"
    "\"B\",rgb(255, 0, 0),\"A\",\"D\",rgb(0, 128, 0)"))

(deftest send-beacon
  ;; the beacon goes through the fetch of the host, as a POST
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://example.com/a/")))
         (requests '())
         (host (clairn/script:make-host
                :fetch (lambda (url &key method headers body cache referrer destination
                                  &allow-other-keys)
                         (declare (ignore cache referrer destination))
                         (push (list url method (cdr (assoc "Content-Type" headers :test #'string=))
                                     (and body (length body)))
                               requests)
                         (values 204 "No Content" '() (make-array 0 :element-type '(unsigned-byte 8))
                                 url))))
         (window (clairn/script:make-window document :host host)))
    (clairn/script:load-document-with-scripts window "<!doctype html><body></body>")
    (is-equal "true" (js window "String(navigator.sendBeacon('/log?x=1', 'abc'))"))
    (clairn/loop:run-until-idle (clairn/script:window-loop window) :max-ms 2000)
    (is-equal '(("https://example.com/log?x=1" "POST" "text/plain;charset=UTF-8" 3)) requests)))

(deftest iframe-request-says-its-destination
  ;; Sec-Fetch-Dest: iframe and the referrer (MDN's runner.html is a warning
  ;; page without the one and forbidden without the other)
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://example.com/a/")))
         (requests '())
         (host (clairn/script:make-host
                :fetch (lambda (url &key method headers body cache referrer destination
                                  &allow-other-keys)
                         (declare (ignore method body cache))
                         (push (list url (cdr (assoc "Sec-Fetch-Dest" headers :test #'string=))
                                     (clairn/url:url-string referrer) destination)
                               requests)
                         (values 200 "OK" '(("content-type" . "text/html"))
                                 (clairn/util:string-to-utf8 "<!doctype html><p>in frame")
                                 url))))
         (window (clairn/script:make-window document :host host)))
    (clairn/script:load-document-with-scripts window "<!doctype html><body><iframe src=f.html></iframe></body>")
    (clairn/loop:run-until-idle (clairn/script:window-loop window) :max-ms 2000)
    (is-equal '(("https://example.com/a/f.html" "iframe" "https://example.com/a/" :iframe)) requests)
    (is-equal "in frame" (js window "document.querySelector('iframe').contentDocument.body.textContent"))))

(deftest frame-javascript-url-document
  ;; as Chrome: a javascript: URL that gives a string makes a document of
  ;; it at the URL of the document it replaces; one that gives none fires
  ;; load only for a frame just inserted; pushState to javascript: throws
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://example.com/a/")))
         (window (clairn/script:make-window document :host (clairn/script:make-host)))
         (clairn/script:*console-to-stderr* nil))
    (clairn/script:load-document-with-scripts
     window "<!doctype html><body><script>var log = [];
function make(src, name) { var f = document.createElement('iframe'); f.src = src;
  f.onload = () => log.push(name + ':' + f.contentWindow.location.href + ':' + f.contentDocument.body.textContent);
  document.body.append(f); return f; }
make(\"javascript:'foo'\", 'a'); make('javascript:void 0', 'b');
var c = make('about:blank', 'c'); c.contentWindow.location.href = \"javascript:'<b>bar</b>'\";
</script></body>")
    (clairn/loop:run-until-idle (clairn/script:window-loop window) :max-ms 2000)
    (is-equal "a:about:blank:foo,b:about:blank:,c:about:blank:,c:about:blank:bar"
              (js window "log.slice().sort().join()"))
    (is-equal "SecurityError"
              (js window "try { c.contentWindow.history.pushState(null, '', \"javascript:'x'\"); 'none' } catch (e) { e.name }"))))

(deftest form-submission-sends-crlf-line-breaks
  ;; HTML: the line breaks of the names and values of a form are CR LF when
  ;; it is sent, in each encoding; a textarea's value has LF
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://example.com/a/")))
         (requests '())
         (host (clairn/script:make-host
                :navigate (lambda (url &key replace method body content-type referrer
                                           referrer-policy)
                            (declare (ignore replace referrer referrer-policy))
                            (push (list url method
                                        (and content-type
                                             (subseq content-type 0 (position #\; content-type)))
                                        (and body (clairn/encoding:decode-utf8 body)))
                                  requests))))
         (window (clairn/script:make-window document :host host))
         (clairn/script:*console-to-stderr* nil)
         (crlf (format nil "~C~C" #\Return #\Newline)))
    (clairn/script:load-document-with-scripts
     window "<!doctype html><body><form action=/s><textarea name=t></textarea><input type=hidden name=h></form></body>")
    (is-equal "a\\nb\\nc,e\\r\\nf"
              (js window "var f = document.forms[0]; f.t.value = 'a\\nb\\r\\nc'; f.h.value = 'e\\r\\nf'; f.h.name = 'h\\r'; JSON.stringify(f.t.value).slice(1, -1) + ',' + JSON.stringify(new FormData(f).get('h\\r')).slice(1, -1)"))
    (flet ((submit (method enctype)
             (setf requests '())
             (js window (format nil "f.method = '~A'; f.enctype = '~A'; f.submit()" method enctype))
             (first requests)))
      (is-equal '("https://example.com/s?t=a%0D%0Ab%0D%0Ac&h%0D%0A=e%0D%0Af" nil nil nil)
                (submit "get" "multipart/form-data"))
      (is-equal '("https://example.com/s" "POST" "application/x-www-form-urlencoded"
                  "t=a%0D%0Ab%0D%0Ac&h%0D%0A=e%0D%0Af")
                (submit "post" ""))
      (is-equal (list "https://example.com/s" "POST" "text/plain"
                      (format nil "t=a~Ab~Ac~Ah~A=e~Af~A" crlf crlf crlf crlf crlf crlf))
                (submit "post" "text/plain"))
      (let* ((request (submit "post" "multipart/form-data"))
             (body (fourth request)))
        (is-equal "multipart/form-data" (third request))
        (is (search (format nil "name=\"t\"~A~Aa~Ab~Ac~A" crlf crlf crlf crlf crlf) body))
        (is (search (format nil "name=\"h%0D%0A\"~A~Ae~Af~A" crlf crlf crlf crlf) body))))))

(deftest form-submission-sends-file-inputs
  ;; HTML: a file input without files is an entry with an empty file (no
  ;; name, application/octet-stream); multipart/form-data sends it as a
  ;; part with filename, the other encodings as its name
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://example.com/a/")))
         (requests '())
         (host (clairn/script:make-host
                :navigate (lambda (url &key replace method body content-type referrer
                                           referrer-policy)
                            (declare (ignore replace referrer referrer-policy))
                            (push (list url method
                                        (and content-type
                                             (subseq content-type 0 (position #\; content-type)))
                                        (and body (clairn/encoding:decode-utf8 body)))
                                  requests))))
         (window (clairn/script:make-window document :host host))
         (clairn/script:*console-to-stderr* nil)
         (crlf (format nil "~C~C" #\Return #\Newline)))
    (clairn/script:load-document-with-scripts
     window "<!doctype html><body><form action=/s><input name=a value=1><input type=file name=f><input type=file name=g disabled></form></body>")
    (is-equal "true,,application/octet-stream,0,false"
              (js window "var f = document.forms[0], d = new FormData(f), v = d.get('f'); [v instanceof File, v.name, v.type, v.size, d.has('g')].join()"))
    (flet ((submit (method enctype)
             (setf requests '())
             (js window (format nil "f.method = '~A'; f.enctype = '~A'; f.submit()" method enctype))
             (first requests)))
      (is-equal '("https://example.com/s?a=1&f=" nil nil nil) (submit "get" ""))
      (is-equal '("https://example.com/s" "POST" "application/x-www-form-urlencoded" "a=1&f=")
                (submit "post" ""))
      (is-equal (list "https://example.com/s" "POST" "text/plain"
                      (format nil "a=1~Af=~A" crlf crlf))
                (submit "post" "text/plain"))
      (let* ((request (submit "post" "multipart/form-data"))
             (body (fourth request)))
        (is-equal "multipart/form-data" (third request))
        (is (search (format nil "name=\"a\"~A~A1~A" crlf crlf crlf) body))
        (is (search (format nil "name=\"f\"; filename=\"\"~AContent-Type: application/octet-stream~A~A~A--"
                            crlf crlf crlf crlf)
                    body))
        (is (not (search "name=\"g\"" body))))
      ;; (#138) the files the user chose are sent as they are
      (is (clairn/script:user-choose-files window (clairn/css:query-selector document "[name=f]")
                                           '("tests/data/files/hello.txt")))
      (let ((body (fourth (submit "post" "multipart/form-data"))))
        (is (search (format nil "name=\"f\"; filename=\"hello.txt\"~AContent-Type: text/plain~A~Ahello~A~A--"
                            crlf crlf crlf #\Newline crlf)
                    body))))))

(deftest image-events-without-a-browser
  ;; an img of the HTML fires load (it fired nothing), its attribute's
  ;; handler before a listener added later, and before the window's load;
  ;; src="" fires error
  (js-all "<!doctype html><body><img id=a src='data:text/plain,x' onload=\"log.push('a-load')\"><script>var log = []; a.addEventListener('load', () => log.push('a-listener')); addEventListener('load', () => log.push('win'))</script></body>"
    "log.join()" "a-load,a-listener,win"
    "var e = new Image(); e.onerror = () => log.push('e-err'); e.onload = () => log.push('e-load'); e.src = ''; log = []; 'x'" "x"
    "log.join() + ' ' + e.complete + ' ' + new Image().complete" "e-err true true"
    ;; an image that fails while loading rejects decode() before its error
    ;; event, which comes in a later task (as Chrome)
    "var f = new Image(); f.onerror = () => { log.push('f-err ' + f.complete); Promise.resolve().then(() => log.push('f-micro')) }; f.src = 'file:///nonexistent/clairn-missing.png'; f.decode().then(() => log.push('ok'), x => log.push(x.name + ' ' + x.message + ' ' + f.complete)); log = []; 'x'" "x"
    "log.join()" "EncodingError The source image cannot be decoded. true,f-err true,f-micro"
    "log = []; new Image().decode().catch(x => log.push(x.name)); 'x'" "x"
    "log.join()" "EncodingError"))

(deftest declarative-shadow-dom
  (js-all "<!doctype html><body><div id=host><template shadowrootmode=open><p id=in>shadow <slot></slot></p></template><b>light</b></div><div id=c><template shadowrootmode=closed><i>x</i></template></div></body>"
    "var host = document.getElementById('host'), root = host.shadowRoot; root.mode + root.host.id + root.innerHTML + ',' + host.innerHTML + ',' + document.querySelectorAll('template').length + ',' + document.getElementById('c').shadowRoot"
    "openhost<p id=\"in\">shadow <slot></slot></p>,<b>light</b>,0,null"
    "root.getElementById('in').isConnected + ',' + (root.getElementById('in').getRootNode() === root)" "true,true"
    ;; attachShadow with the same mode takes over the declarative root, emptied
    "var r2 = host.attachShadow({mode: 'open'}); (r2 === root) + ',' + r2.childNodes.length" "true,0"
    "try { host.attachShadow({mode: 'open'}); 'no' } catch (e) { e.name }" "NotSupportedError"
    "try { document.getElementById('c').attachShadow({mode: 'open'}); 'no' } catch (e) { e.name }" "NotSupportedError"
    ;; innerHTML does not make declarative shadow roots
    "var d = document.createElement('div'); d.innerHTML = '<div><template shadowrootmode=open>x</template></div>'; d.firstChild.shadowRoot + ',' + d.querySelectorAll('template').length" "null,1"
    "new DOMParser().parseFromString('<div><template shadowrootmode=open>x</template></div>', 'text/html').querySelectorAll('template').length" "1"))

(deftest computed-time-shorthands
  ;; transition and animation leave out the parts at their initial values
  (js-all "<!doctype html><style>#a1 { animation: foo 2s ease-in-out 1s infinite alternate both paused }
#a2 { animation: foo 1s linear, bar 2s steps(2) } #a3 { animation: foo 1s ease 0s 1 normal none running }
#t1 { transition: all 1s } #t2 { transition: opacity .3s ease-in 1s, color 1s } #t3 { transition: none }
#m { mask: url(a.png) no-repeat center / contain }</style><div id=a1></div><div id=a2></div><div id=a3></div><div id=t1></div><div id=t2></div><div id=t3></div><div id=t4></div><div id=m></div>"
    "['a1', 'a2', 'a3', 't4'].map(id => getComputedStyle(document.getElementById(id)).animation).join('|')"
    "2s ease-in-out 1s infinite alternate both paused foo|1s linear foo, 2s steps(2) bar|1s foo|none"
    "['t1', 't2', 't3', 't4'].map(id => getComputedStyle(document.getElementById(id)).transition).join('|')"
    "1s|opacity 0.3s ease-in 1s, color 1s|none|all"
    "getComputedStyle(document.getElementById('m')).mask.replace(/url\\(.*\\)/, 'url()') + '|' + getComputedStyle(document.getElementById('t4')).mask"
    "url() 50% 50% / contain no-repeat|none"))

(deftest computed-mask-layers
  ;; the boxes, the operator and the mode of each layer; -webkit-mask-composite
  (js-all "<!doctype html><style>#a { mask: linear-gradient(red, red) subtract, url(a.png) 0 0 / 50% 50% no-repeat padding-box content-box luminance }
#b { mask: url(a.png), url(b.png); -webkit-mask-composite: source-in } #c { mask: url(a.png) no-clip }</style><div id=a></div><div id=b></div><div id=c></div>"
    "['a', 'b', 'c'].map(id => getComputedStyle(document.getElementById(id)).mask.replace(/url\\([^)]*\\)/g, 'url()')).join('|')"
    "linear-gradient(rgb(255, 0, 0), rgb(255, 0, 0)) subtract, url() 0px 0px / 50% 50% no-repeat padding-box content-box luminance|url() intersect, url() intersect|url() border-box no-clip"
    "['maskComposite', 'maskMode', 'maskClip', 'maskOrigin'].map(p => getComputedStyle(document.getElementById('a'))[p]).join('|')"
    "subtract, add|match-source, luminance|border-box, content-box|border-box, padding-box"))

(deftest element-from-point-on-the-canvas
  ;; CSSOM View: a point of the viewport where no box is hit gives the root
  ;; element (as Chrome does below a short page); one outside the viewport
  ;; gives null, and a non-finite coordinate is a TypeError
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://example.com/")))
         (window nil)
         (host (clairn/script:make-host
                :viewport-size (lambda () (values 800 600))
                :hit-test (lambda (x y)
                            (declare (ignore x))
                            (and (< y 50)
                                 (clairn/dom:get-element-by-id
                                  (clairn/script:window-document window) "d"))))))
    (setf window (clairn/script:make-window document :host host))
    (clairn/script:load-document-with-scripts window "<!doctype html><body><div id=d>a</div></body>")
    (is-equal "DIV HTML HTML null null null null HTML"
              (js window "[[10, 10], [10, 300], [0, 599], [-1, 10], [10, -1], [800, 10], [10, 600]].map(([x, y]) => { var e = document.elementFromPoint(x, y); return e ? e.tagName : 'null' }).concat(document.elementsFromPoint(10, 300).map(e => e.tagName).join()).join(' ')"))
    (is-equal "TypeError" (js window "try { document.elementFromPoint(NaN, 0) } catch (e) { e.name }"))))

(defun make-opening-context (window opened)
  "A browsing context for WINDOW (a tab) whose window.open makes another
test window for the URL and pushes it on the list in the cons OPENED."
  (clairn/script:make-browsing-context
   :current (lambda () window)
   :find-fn (lambda (name)
              (loop for w in (car opened)
                    for context = (clairn/script/context::window-context w)
                    when (equal (clairn/script:context-name context) name)
                      return context))
   :open-fn (lambda (url &key name opener &allow-other-keys)
              (let* ((new (make-test-window "<p>two</p>" :url url))
                     (context (make-opening-context new opened)))
                (setf (clairn/script:context-name context) name
                      (clairn/script:context-opener context) opener)
                (clairn/script:attach-context new context)
                (push new (car opened))
                context))))

(deftest window-open-gives-the-window-proxy-of-the-tab
  ;; window.open makes a tab (the browser's open-fn) and gives its
  ;; WindowProxy; without a press of the user the popup blocker gives null;
  ;; noopener gives null and the tab has no opener; a cross-origin tab
  ;; shows only the cross-origin members
  (let ((w1 (make-test-window "<p>one</p>"))
         (opened (list '())))
    (clairn/script:attach-context w1 (make-opening-context w1 opened))
    (is-equal "null" (js w1 "String(window.open('https://example.com/two'))"))
    (is-equal 0 (length (car opened)))
    (clairn/script/context::note-user-activation w1)
    (is-equal "true,two,w,true,true,false"
              (js w1 "p = window.open('https://example.com/two', 'w'); [p !== null, p.document.body.textContent, p.name, p.opener === window, p === p.window, p.closed].join()"))
    (let ((w2 (first (car opened))))
      (is-equal "one,true" (js w2 "[opener.document.body.textContent, opener.p === window].join()"))
      ;; a named target that is open: the same tab, no new one
      (is-equal "true" (js w1 "String(window.open('', 'w') === p)"))
      (is-equal 1 (length (car opened)))
      ;; the opener may be let go
      (is-equal "null" (js w2 "opener = null; String(opener)")))
    (clairn/script/context::note-user-activation w1)
    (is-equal "null" (js w1 "String(window.open('https://example.com/three', '_blank', 'noopener'))"))
    (is-equal "null" (js (first (car opened)) "String(window.opener)"))
    (clairn/script/context::note-user-activation w1)
    (is-equal "SecurityError,false,true"
              (js w1 "q = window.open('https://other.example/'); [(() => { try { q.document; return 'no' } catch (e) { return e.name } })(), q.closed, typeof q.postMessage === 'function'].join()"))
    ;; window.close() of a tab that a script opened
    (is-equal "true" (js w1 "q.close(); String(q.closed)"))))

(deftest window-open-features
  (is-equal '(("noopener" . "") ("width" . "100") ("noreferrer" . "yes"))
            (clairn/script/context::window-features " noopener, width = 100 noreferrer=YES"))
  (let ((tokens (clairn/script/context::window-features "noopener=0,noreferrer=1")))
    (is (not (clairn/script/context::feature-true-p tokens "noopener")))
    (is (clairn/script/context::feature-true-p tokens "noreferrer")))
  ;; without a browser, window.open opens nothing
  (let ((w (make-test-window "<p>x</p>")))
    (clairn/script/context::note-user-activation w)
    (is-equal "null,false,null" (js w "[String(window.open('https://example.com/')), window.closed, String(window.opener)].join()"))))

(deftest frame-function-realm
  ;; a function of a frame called by the page runs in the frame's realm:
  ;; the objects and the exceptions it makes are the frame's (#112)
  (js-all "<!doctype html><body><iframe></iframe></body>"
    "var fw = frames[0]; fw.eval('function mk() { return {} } function bad() { null.x } function rng() { return document.createRange() } async function af() { await 0; return [] }'); 'x'" "x"
    "Object.getPrototypeOf(fw.mk()) === fw.Object.prototype" "true"
    "try { fw.bad() } catch (e) { (e instanceof fw.TypeError) + ',' + (e instanceof TypeError) }" "true,false"
    "fw.rng() instanceof fw.Range" "true"
    "var r = new fw.Range(); r.selectNodeContents(fw.document.body); try { r.insertNode(fw.document) } catch (e) { (e instanceof fw.DOMException) + ',' + (e instanceof DOMException) + ',' + e.name }"
    "true,false,HierarchyRequestError"
    "Object.getPrototypeOf(fw.JSON.parse('{}')) === fw.Object.prototype" "true"
    "out = []; fw.af().then(a => out.push(a instanceof fw.Array, a instanceof Array)); 'x'" "x"
    "out.join()" "true,false")
  ;; the page's promise resolved by a frame: the page goes on as the page
  ;; (the source of its postMessage is the page)
  (js-all "<!doctype html><body></body>"
    "function mk() { const f = document.createElement('iframe');
       f.srcdoc = \"<script>onmessage = e => { parent.out.push('got ' + (e.source === window.parent)); if (e.data === 'call') parent.r(); };<\" + \"/script>\";
       document.body.append(f); return new Promise(r => { f.onload = () => r(f.contentWindow); }); }
     window.out = [];
     (async () => { const a = await mk(), b = await mk();
       const p = new Promise(res => { window.r = res; }); a.postMessage('call', '*'); await p; b.postMessage('after', '*'); })(); 'x'" "x"
    "out.join()" "got true,got true")
  ;; the frames of a page share one microtask queue (as Chrome)
  (js-all "<!doctype html><body><iframe></iframe></body>"
    "out = []; const ac = new frames[0].AbortController(); ac.signal.addEventListener('abort', () => out.push('abort')); const p = new ReadableStream({ pull() { return new Promise(() => {}); } }).pipeTo(new WritableStream(), { signal: ac.signal }); ac.abort(); out.push('after'); p.catch(e => out.push(e.name)); Promise.resolve().then(() => out.push('t1')).then(() => out.push('t2')); frames[0].Promise.resolve().then(() => out.push('f1')); 'x'" "x"
    "out.join()" "abort,after,t1,f1,t2,AbortError"))

(deftest an-iframe-inserted-from-lisp-gets-its-window
  ;; an iframe that Lisp (Stele's update, outside the scripts of the page)
  ;; inserts gets its window, as one a script inserts (#314)
  (let* ((w (make-test-window "<!doctype html><body></body>"))
         (document (clairn/script:window-document w))
         (frame (clairn/dom:make-element document "iframe")))
    (clairn/dom:set-attribute frame "srcdoc" "<p>hello</p>")
    (clairn/dom:append-child (clairn/dom:document-body document) frame)
    (clairn/loop:run-until-idle (clairn/script:window-loop w) :max-ms 2000)
    (is-equal "1 hello" (js w "frames.length + ' ' + frames[0].document.body.textContent"))))

(deftest sandboxed-frames-have-opaque-origins
  ;; (HTML: sandboxing) an iframe sandboxed without allow-same-origin has a
  ;; new opaque origin; without allow-scripts its scripts do not run, and
  ;; its noscript is parsed as markup (#298)
  (js-all "<!doctype html><body><script>var got = []; onmessage = e => got.push(e.data)</script>
<iframe id=a sandbox=allow-scripts srcdoc=\"<script>parent.postMessage('a ' + self.origin + ' [' + document.domain + '] ' + originAgentCluster, '*')</script><iframe id=i></iframe>\"></iframe>
<iframe id=b sandbox='allow-scripts allow-same-origin' srcdoc=\"<script>parent.postMessage('b ' + self.origin + ' [' + document.domain + '] ' + originAgentCluster, '*')</script>\"></iframe>
<iframe id=c sandbox srcdoc=\"<script>parent.ran = 1</script><noscript><p id=n>no</p></noscript>\"></iframe>
<iframe id=d sandbox=allow-same-origin srcdoc=\"<script>parent.ran = 2</script><p id=p>x</p><noscript><p id=n>no</p></noscript>\"></iframe></body>"
    "got.sort().join('|')" "a null [] true|b https://example.com [example.com] false"
    "typeof ran" "undefined"
    "String(a.contentDocument) + ' ' + String(b.contentDocument === b.contentWindow.document)" "null true"
    "try { a.contentWindow.document; 'no' } catch (e) { e.name }" "SecurityError"
    "d.contentDocument.getElementById('p').textContent + ' ' + d.contentDocument.getElementById('n').localName" "x p"
    "String(c.contentDocument)" "null"
    "[a.sandbox.supports('allow-popups'), a.sandbox.supports('allow-bogus'), String(a.sandbox)].join()" "true,false,allow-scripts"
    ;; (a change of the attribute counts from the next navigation)
    "b.sandbox = 'allow-scripts'; String(b.contentDocument !== null)" "true"))

(deftest wasm-modules-stay-in-their-agent-cluster
  ;; (HTML: StructuredDeserialize) a WebAssembly.Module posted to a window
  ;; of another agent cluster (here the opaque origin of a sandboxed frame)
  ;; is a messageerror; one of the same cluster gets it (#298)
  (js-all "<!doctype html><body><script>var got = []; onmessage = e => got.push(e.data)</script>
<iframe id=a sandbox=allow-scripts srcdoc=\"<script>onmessage = e => parent.postMessage('a ' + (e.data instanceof WebAssembly.Module), '*'); onmessageerror = () => parent.postMessage('a error', '*')</script>\"></iframe>
<iframe id=b sandbox='allow-scripts allow-same-origin' srcdoc=\"<script>onmessage = e => parent.postMessage('b ' + (e.data instanceof WebAssembly.Module), '*'); onmessageerror = () => parent.postMessage('b error', '*')</script>\"></iframe></body>"
    "var m = new WebAssembly.Module(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])); a.contentWindow.postMessage(m, '*'); b.contentWindow.postMessage(m, '*'); 'x'" "x"
    "got.sort().join('|')" "a error|b true"))

(deftest iframe-csp-attribute-sandboxes-the-frame
  ;; (CSP Embedded Enforcement, as Chrome) a sandbox directive in the csp
  ;; attribute of an iframe sandboxes its document as the sandbox
  ;; attribute does (#298)
  (js-all "<!doctype html><body><script>var got = []; onmessage = e => got.push(e.data)</script>
<iframe id=a csp=\"sandbox allow-scripts\" srcdoc=\"<script>parent.postMessage('a ' + self.origin, '*')</script>\"></iframe>
<iframe id=b csp=\"sandbox allow-scripts allow-same-origin\" srcdoc=\"<script>parent.postMessage('b ' + self.origin, '*')</script>\"></iframe></body>"
    "got.sort().join('|')" "a null|b https://example.com"
    "a.csp" "sandbox allow-scripts"))

(deftest sandboxing-directives-are-parsed
  (let ((flags (clairn/script/origin::parse-sandboxing-directive "  ALLOW-SCRIPTS allow-forms bogus")))
    (is (member :origin flags))
    (is (member :navigation flags))
    (is (member :auxiliary-navigation flags))
    (is (not (member :scripts flags)))
    (is (not (member :forms flags))))
  (let ((flags (clairn/script/origin::csp-sandbox-flags
                '(("content-type" . "text/html")
                  ("content-security-policy" . "default-src 'self'; sandbox allow-same-origin")))))
    (is (member :scripts flags))
    (is (not (member :origin flags))))
  (is-equal nil (clairn/script/origin::csp-sandbox-flags
                 '(("content-security-policy-report-only" . "sandbox")
                   ("content-security-policy" . "default-src 'self'")))))

(deftest document-domain-is-a-registrable-suffix
  ;; (HTML) document.domain may be set to the host or a registrable domain
  ;; suffix of it (#298)
  (is (clairn/script/origin::registrable-domain-suffix-p "example.com" "www.example.com"))
  (is (clairn/script/origin::registrable-domain-suffix-p "WWW.example.com" "www.example.com"))
  (is (not (clairn/script/origin::registrable-domain-suffix-p "com" "www.example.com")))
  (is (not (clairn/script/origin::registrable-domain-suffix-p "co.jp" "www.example.co.jp")))
  (is (not (clairn/script/origin::registrable-domain-suffix-p "ample.com" "www.example.com")))
  (is (not (clairn/script/origin::registrable-domain-suffix-p "0.1" "127.0.0.1")))
  (is (clairn/script/origin::registrable-domain-suffix-p "127.0.0.1" "127.0.0.1"))
  (let ((w (make-test-window "<!doctype html><body>" :url "https://www.example.com/")))
    (is-equal "www.example.com" (js w "document.domain"))
    (is-equal "SecurityError" (js w "try { document.domain = 'com'; 'no' } catch (e) { e.name }"))
    (is-equal "SecurityError" (js w "try { document.domain = 'other.org'; 'no' } catch (e) { e.name }"))
    (is-equal "example.com false" (js w "document.domain = 'example.com'; document.domain + ' ' + originAgentCluster"))
    (is-equal "SecurityError" (js w "try { document.implementation.createHTMLDocument('').domain = 'example.com'; 'no' } catch (e) { e.name }"))))

(deftest same-origin-domain-follows-document-domain
  ;; a window of the same origin that set document.domain is of another
  ;; origin-domain until the other sets it too; a srcdoc or about:blank
  ;; frame shares the origin of its parent, and with it the domain (#298)
  (js-all "<!doctype html><body><iframe id=f srcdoc=x></iframe>"
    "f.contentDocument.body.textContent" "x"
    "document.domain = 'example.com'; f.contentDocument.domain" "example.com"))

(deftest origin-agent-cluster-is-kept-for-the-group
  ;; (HTML) Origin-Agent-Cluster: ?1 makes the origin origin-keyed in the
  ;; browsing context group, for the documents of that origin after it; an
  ;; origin-keyed document does not set document.domain (#298)
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://www.example.com/")))
         (w (clairn/script:make-window document)))
    (clairn/script:apply-document-policies w '(("origin-agent-cluster" . "?1")))
    (clairn/script:load-document-with-scripts w "<!doctype html><body><iframe id=f></iframe>")
    (clairn/loop:run-until-idle (clairn/script:window-loop w) :max-ms 2000)
    (is-equal "true true" (js w "originAgentCluster + ' ' + f.contentWindow.originAgentCluster"))
    (is-equal "www.example.com" (js w "document.domain = 'example.com'; document.domain")))
  ;; (not on http:, which is not a secure context)
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "http://www.example.com/")))
         (w (clairn/script:make-window document)))
    (clairn/script:apply-document-policies w '(("origin-agent-cluster" . "?1")))
    (is-equal "false" (js w "originAgentCluster"))))

(deftest meta-refresh-content-is-parsed
  ;; the seconds and the URL of <meta http-equiv=refresh content=...>
  (flet ((parse (content)
           (multiple-value-list (clairn/script/loader::parse-refresh content))))
    (is-equal '(0 nil) (parse "0"))
    (is-equal '(5 nil) (parse " 5.5 "))
    (is-equal '(3 "a.html") (parse "3; url=a.html"))
    (is-equal '(3 "a b.html") (parse "3, URL = 'a b.html' x"))
    (is-equal '(1 "b.html") (parse "1;b.html"))
    (is-equal '(0 "c.html") (parse ".5;url=c.html"))
    (is-equal '(nil) (parse "x; url=a.html"))
    (is-equal '(nil) (parse "3 a.html"))))

(deftest outer-tree-rules-win-over-host-rules
  ;; CSS Cascade (#341): the normal rules of the tree that the host is in win
  ;; over :host of its own tree, whatever the specificity; those of ::slotted
  ;; are between the two; !important ones the other way around
  (js-all "<!doctype html><style>x-a { height: 36px } x-c { height: 30px !important }</style><body><x-a id=a></x-a><x-c id=c></x-c><x-o id=o></x-o><x-w id=w><x-s id=s></x-s></x-w></body>"
    "function tree(e, css, html) { const r = e.attachShadow({mode: 'open'}), s = new CSSStyleSheet(); s.replaceSync(css); r.adoptedStyleSheets = [s]; r.innerHTML = html || '<slot></slot>'; return r }
function g(e) { const c = getComputedStyle(e); return c.height + ' ' + c.width }
tree(a, ':host { display: block; height: 48px; width: 50px }'); tree(c, ':host { display: block; height: 48px !important; width: 50px }');
var inner = tree(o, 'x-b { height: 36px }', '<x-b></x-b>').firstChild; tree(inner, ':host { display: block; height: 48px; width: 48px }');
tree(w, '::slotted(x-s) { display: block; height: 20px }'); tree(s, ':host { height: 40px; width: 40px }');
[a, c, inner, s].map(g).join()"
    "36px 50px,48px 50px,36px 48px,20px 40px"))

(deftest old-names-of-logical-properties
  ;; #342: -webkit-padding-start and the like
  (js-all "<!doctype html><style>div { padding: 0 32px; -webkit-padding-start: 24px; -webkit-margin-after: 7px; -webkit-border-start: 3px solid red; -webkit-logical-height: 20px }</style><body><div id=l></div><div id=r dir=rtl></div></body>"
    "[l, r].map(e => { const c = getComputedStyle(e); return [c.padding, c.marginBottom, c.borderLeftWidth, c.borderRightWidth, c.height].join(' ') }).join()"
    "0px 32px 0px 24px 7px 3px 0px 20px,0px 24px 0px 32px 7px 0px 3px 20px"
    "CSS.supports('-webkit-border-before-color', 'red') + ',' + CSS.supports('-webkit-min-logical-width', '1px')"
    "true,true"))

(deftest dynamic-import-resolves-in-a-task
  ;; as Chrome (#337): the promise of import() is settled after the
  ;; microtasks that were queued, also for a module that is loaded; a
  ;; specifier that cannot be resolved rejects at once
  (js-all "<!doctype html><body></body>"
    "var log = []; const url = 'data:text/javascript,export default 1'; const chain = () => { let p = Promise.resolve(); for (let i = 1; i <= 9; i++) p = p.then(() => log.push(i)) };
import(url).then(() => { log = []; import(url).then(m => log.push('import' + m.default)); chain() }); 'x'" "x"
    "log.join()" "1,2,3,4,5,6,7,8,9,import1"
    "log = []; import('bare').catch(e => log.push(e.name)); chain(); 'x'" "x"
    "log.slice(0, 4).includes('TypeError')" "true"))
