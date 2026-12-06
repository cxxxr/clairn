;;;; Dedicated and shared workers: a realm of their own, messages both ways, errors.

(defpackage :clairn-tests/script/worker
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/support #:js #:js-all)
  (:import-from :clairn/dom)
  (:import-from :clairn/loop)
  (:import-from :clairn/net)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/script/cache)
  (:import-from :clairn/script/host)
  (:import-from :clairn/script/worker)
  (:import-from :clairn/url))

(in-package :clairn-tests/script/worker)

(defparameter *worker-page*
  "<!doctype html><body><script>
var log = [];
function mk(src, opts) { return new Worker(URL.createObjectURL(new Blob([src], {type: 'text/javascript'})), opts); }
function listen(w) { w.onmessage = e => log.push(typeof e.data === 'string' ? e.data : JSON.stringify(e.data)); w.onerror = e => log.push('error:' + e.type); return w; }
</script></body>")

(deftest worker-global-scope
  (js-all *worker-page*
    "var w = listen(mk(\"onmessage = e => postMessage({echo: e.data.n * 2, self: self === globalThis, win: typeof window, doc: typeof document, imp: typeof importScripts, scope: self instanceof WorkerGlobalScope, ded: self instanceof DedicatedWorkerGlobalScope, tag: Object.prototype.toString.call(self), et: self instanceof EventTarget, loc: location.protocol + (location instanceof WorkerLocation), nav: typeof navigator.userAgent, name: self.name, kinds: [typeof setTimeout, typeof fetch, typeof TextEncoder, typeof URL, typeof console.log, typeof structuredClone, typeof addEventListener, typeof close, typeof Worker].join(), own: [self.hasOwnProperty('fetch'), self.hasOwnProperty('postMessage'), WorkerGlobalScope.prototype.hasOwnProperty('setTimeout')].join()})\", {name: 'nm'})); w.postMessage({n: 21}); log.length" "0"
    "log.join()" "{\"echo\":42,\"self\":true,\"win\":\"undefined\",\"doc\":\"undefined\",\"imp\":\"function\",\"scope\":true,\"ded\":true,\"tag\":\"[object DedicatedWorkerGlobalScope]\",\"et\":true,\"loc\":\"blob:true\",\"nav\":\"string\",\"name\":\"nm\",\"kinds\":\"function,function,function,function,function,function,function,function,function\",\"own\":\"false,true,true\"}"
    "typeof window + typeof document + (globalThis === window)" "objectobjecttrue"))

(deftest worker-messages
  (js-all *worker-page*
    ;; messages posted before the script ran come after it, in order
    "log = []; var w = listen(mk(\"postMessage('ready'); self.addEventListener('message', e => postMessage('got' + e.data + (e instanceof MessageEvent)))\")); w.postMessage('a'); w.postMessage('b'); log.length" "0"
    "log.join()" "ready,gotatrue,gotbtrue"
    ;; the page gets a copy made in its own realm, the worker one made in its realm
    "log = []; var w2 = mk(\"onmessage = e => postMessage({proto: Object.getPrototypeOf(e.data) === Object.prototype, arr: e.data.list instanceof Array, d: e.data.d instanceof Date, m: e.data.m.get('k'), list: e.data.list})\"); w2.onmessage = e => log.push((Object.getPrototypeOf(e.data) === Object.prototype) + ',' + (e.data.list instanceof Array) + ',' + JSON.stringify(e.data)); w2.postMessage({list: [1, 2], d: new Date(0), m: new Map([['k', 'v']])}); 'x'" "x"
    "log.join()" "true,true,{\"proto\":true,\"arr\":true,\"d\":true,\"m\":\"v\",\"list\":[1,2]}"
    ;; what cannot be cloned throws in the sender
    "try { w.postMessage(() => 1); 'no' } catch (e) { e.name }" "DataCloneError"
    ;; transferred ArrayBuffer and MessagePort
    "log = []; var w3 = listen(mk(\"onmessage = e => { if (e.ports.length) e.ports[0].postMessage('via port'); else postMessage(e.data.byteLength + ',' + (e.data instanceof ArrayBuffer)) }\")); var b = new ArrayBuffer(8); w3.postMessage(b, [b]); var mc = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); w3.postMessage('p', [mc.port2]); b.byteLength" "0"
    "log.join()" "8,true,via port"))

(deftest worker-apis
  (js-all *worker-page*
    "log = []; listen(mk(\"setTimeout(() => postMessage(new TextEncoder().encode('h\\u00e9').length + new TextDecoder().decode(new Uint8Array([104, 105]))), 100); Promise.resolve().then(() => postMessage('micro')); fetch('data:text/plain,hello').then(r => r.text()).then(t => postMessage('fetched ' + t)); postMessage('sync')\")); 'x'" "x"
    "log.join()" "sync,micro,fetched hello,3hi"
    "log = []; listen(mk(\"var before = 1; importScripts('data:text/javascript,var imported = before + 1', URL.createObjectURL(new Blob(['imported *= 10']))); postMessage('imported ' + imported); try { importScripts('blob:https://example.com/none') } catch (e) { postMessage(e.name) }\")); 'x'" "x"
    "log.join()" "imported 20,NetworkError"
    "log = []; listen(mk(\"import('data:text/javascript,export default 5').then(m => postMessage('module ' + m.default + ' ' + typeof import.meta.url))\", {type: 'module'})); 'x'" "x"
    "log.join()" "module 5 string"
    "log = []; listen(new Worker('data:text/javascript,postMessage(location.protocol)')); 'x'" "x"
    "log.join()" "data:"))

(deftest worker-errors
  (js-all *worker-page*
    "log = []; var w = mk(\"throw new Error('boom')\"); w.onerror = e => log.push(e.type + ',' + (e instanceof ErrorEvent) + ',' + e.message + ',' + (e.filename.slice(0, 5))); 'x'" "x"
    "log.join()" "error,true,Uncaught Error: boom,blob:"
    ;; an error in a later task; one that the worker cancels does not reach the page
    "log = []; var w2 = listen(mk(\"onmessage = e => { if (e.data === 'quiet') self.addEventListener('error', ev => ev.preventDefault()); throw new TypeError('in ' + e.data) }\")); w2.addEventListener('error', e => log.push(e.message)); w2.postMessage('loud'); 'x'" "x"
    "log.join()" "error:error,Uncaught TypeError: in loud"
    "log = []; w2.postMessage('quiet'); 'x'" "x"
    "log.length" "0"
    ;; a script that cannot be fetched: a simple error event
    "log = []; var u = URL.createObjectURL(new Blob(['postMessage(1)'])); URL.revokeObjectURL(u); var w3 = new Worker(u); w3.onerror = e => log.push(e.type + ',' + (e instanceof ErrorEvent)); 'x'" "x"
    "log.join()" "error,false"
    "try { new Worker('http://[bad') } catch (e) { e.name }" "SyntaxError"
    "try { new Worker('data:,', {type: 'shared'}) } catch (e) { e.name }" "TypeError"))

(deftest worker-terminate
  (js-all *worker-page*
    "log = []; var w = mk(\"var n = 0; setInterval(() => postMessage('tick' + n++), 1)\"); w.onmessage = e => { log.push(e.data); w.terminate() }; 'x'" "x"
    "log.join()" "tick0"
    "log = []; var w2 = listen(mk(\"onmessage = e => { postMessage('last'); close(); setTimeout(() => postMessage('never'), 0) }\")); w2.postMessage(1); 'x'" "x"
    "log.join()" "last"
    "w2.postMessage(2); log.join()" "last"))

(deftest worker-ports-in-the-message
  ;; as Chrome: a MessagePort in the message itself goes over when it is
  ;; transferred (the same port as in ports), both ways; one that is not
  ;; transferred cannot be cloned
  (js-all *worker-page*
    "log = []; var w = mk(\"onmessage = e => { e.data.list[1].postMessage('second'); e.data.port.postMessage('via ' + (e.data.port instanceof MessagePort) + ' ' + e.ports.length + ' ' + (e.ports[0] === e.data.port) + ' ' + e.data.n) }\"); var mc = new MessageChannel(), mc2 = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); mc2.port1.onmessage = e => log.push(e.data); w.postMessage({port: mc.port2, n: 5, list: [1, mc2.port2]}, [mc.port2, mc2.port2]); try { w.postMessage({p: new MessageChannel().port1}); log.push('no throw') } catch (e) { log.push(e.name) } 'x'" "x"
    "log.join()" "DataCloneError,second,via true 2 true 5"
    "log = []; var w2 = mk(\"onmessage = e => { const c = new MessageChannel(); c.port1.onmessage = ev => postMessage('back ' + ev.data); postMessage({p: c.port2}, [c.port2]) }\"); w2.onmessage = e => { if (typeof e.data === 'string') log.push(e.data); else { log.push('page got ' + (e.data.p instanceof MessagePort) + ' ' + (e.ports[0] === e.data.p)); e.data.p.postMessage('hi') } }; w2.postMessage(1); 'x'" "x"
    "log.join()" "page got true true,back hi"))

(deftest worker-error-event-fields-and-rejections
  ;; as Chrome: the error event of the Worker has the line of the error
  ;; (the engine tells it for a syntax error) and error null; inside the
  ;; worker, onerror gets the exception; an unhandled rejection in a
  ;; worker is its own (unhandledrejection there), not an error of the Worker
  (js-all *worker-page*
    "log = []; var w = mk('1;\\n  a b'); w.onerror = e => log.push([e.message.slice(0, 20), e.lineno, e.error].join('|')); var w2 = mk(\"onerror = (m, s, l, c, err) => { postMessage('inside ' + String(err)) }; throw new Error('x')\"); w2.onmessage = e => log.push(e.data); w2.onerror = e => log.push('outside ' + e.message + ' ' + e.error); 'x'" "x"
    "log.join()" "Uncaught SyntaxError|2|,inside Error: x,outside Uncaught Error: x null"
    "log = []; var w3 = mk(\"Promise.reject(new Error('rej2'))\"); w3.onerror = e => log.push('w3 error'); var w4 = mk(\"Promise.reject(new Error('rej')); self.onunhandledrejection = e => postMessage('worker saw ' + e.reason.message)\"); w4.onerror = e => log.push('w4 error'); w4.onmessage = e => log.push(e.data); 'x'" "x"
    "log.join()" "worker saw rej"
    "log = []; var w5 = mk(\"var a = 1;\\n  throw new Error('x')\"); w5.onerror = e => log.push(e.lineno + ':' + e.colno); 'x'" "x"
    "log.join()" "2:3"))

(deftest worker-in-a-srcdoc-frame
  ;; as Chrome: a frame from srcdoc (or about:blank) resolves relative URLs
  ;; by the base URL of its parent and has the origin of its parent, so it
  ;; can start a worker from a relative URL; a worker of another origin is
  ;; a SecurityError; the origin of a blob: URL is that inside it
  (js-all "<iframe srcdoc=\"<script>var w; try { w = new Worker('w.js'); parent.made = 'ok' } catch (e) { parent.made = e.name }</script><img src=a.png>\"></iframe><iframe></iframe>"
    "made" "ok"
    "frames[0].document.baseURI + ' ' + frames[0].document.images[0].src + ' ' + frames[1].document.baseURI" "https://example.com/dir/page.html?q=1#frag https://example.com/dir/a.png https://example.com/dir/page.html?q=1#frag"
    "frames[0].origin + ' ' + frames[1].origin + ' ' + frames[0].location.origin" "https://example.com https://example.com null"
    "frames[0].URL.createObjectURL(new Blob([])).slice(0, 25)" "blob:https://example.com/"
    "new URL('blob:https://example.com/x').origin + ' ' + new URL('blob:data:x').origin" "https://example.com null"
    "try { new Worker('https://other.example/w.js'); 'no' } catch (e) { e.name + ': ' + e.message }" "SecurityError: Failed to construct 'Worker': Script at 'https://other.example/w.js' cannot be accessed from origin 'https://example.com'."
    "new Worker('data:text/javascript,1') instanceof Worker" "true"))

(deftest shared-worker-connections
  ;; as Chrome: one shared worker per URL and name; each SharedWorker
  ;; connects to it with its port (the connect event: data null, source and
  ;; ports[0] the port); its global has no postMessage
  (js-all *worker-page*
    "log = []; var src = URL.createObjectURL(new Blob([\"var n = 0; onconnect = e => { var p = e.ports[0]; n++; p.onmessage = ev => p.postMessage([ev.data, n, name, e.ports.length, e.data === null, e.source === p, typeof postMessage, self instanceof SharedWorkerGlobalScope, typeof DedicatedWorkerGlobalScope, typeof SharedWorker, e.constructor.name].join(' ')) }\"])); var s1 = new SharedWorker(src, 'nm'), s2 = new SharedWorker(src, {name: 'nm'}), s3 = new SharedWorker(src); [s1, s2, s3].forEach((s, i) => { s.port.onmessage = e => log.push(i + ':' + e.data); s.port.postMessage('m' + i) }); (s1.port instanceof MessagePort) + ' ' + (s1.port === s1.port) + ' ' + Object.prototype.toString.call(s1)" "true true [object SharedWorker]"
    "log.sort().join('|')" "0:m0 2 nm 1 true true undefined true undefined undefined MessageEvent|1:m1 2 nm 1 true true undefined true undefined undefined MessageEvent|2:m2 1  1 true true undefined true undefined undefined MessageEvent"
    "try { new SharedWorker('https://other.example/x.js'); 'no' } catch (e) { e.name }" "SecurityError"
    "try { new SharedWorker(); 'no' } catch (e) { e.name }" "TypeError"
    "log = []; var bad = new SharedWorker('missing.js'); bad.onerror = e => log.push('bad ' + e.type); 'x'" "x"
    "log.join()" "bad error"
    "typeof new Worker(src).port" "undefined"))

(defparameter *service-worker-script*
  "var seen = [];
self.addEventListener('install', e => { seen.push('install ' + (e instanceof ExtendableEvent)); e.waitUntil(new Promise(r => setTimeout(r, 20))); });
self.addEventListener('activate', e => seen.push('activate'));
self.addEventListener('message', e => { seen.push('msg ' + e.data); e.ports[0].postMessage(seen.join('|')); });
seen.push([self instanceof ServiceWorkerGlobalScope, typeof postMessage, registration.scope, typeof clients.matchAll, typeof skipWaiting, typeof close, typeof navigator.serviceWorker].join(' '));")

(deftest service-worker-registration
  ;; register runs the script, then install (waitUntil) and
  ;; activate; the states reach the page; the messages of the errors as Chrome
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url "https://example.com/a/page.html")))
         (host (clairn/script:make-host
                :fetch (lambda (url &key method headers body cache referrer destination
                                  &allow-other-keys)
                         (declare (ignore method headers body cache referrer destination))
                         (flet ((reply (status text)
                                  (values status "" '(("Content-Type" . "text/javascript"))
                                          (map '(vector (unsigned-byte 8)) #'char-code text) url)))
                           (cond ((search "/sw.js" url) (reply 200 *service-worker-script*))
                                 ((search "/throw.js" url) (reply 200 "throw new Error('bad')"))
                                 (t (reply 404 "")))))))
         (window (clairn/script:make-window document :host host))
         (clairn/script:*console-to-stderr* nil))
    (clairn/script:load-document-with-scripts window "<!doctype html><body></body>")
    (flet ((run (source) (js window source)))
      (is-equal "true null" (run "var log = [], st = [], c = navigator.serviceWorker; c.ready.then(r => st.push('ready ' + r.active.state)); c.register('sw.js').then(reg => { log.push('reg ' + reg.scope + ' ' + (reg.installing && reg.installing.state)); var w = reg.installing; w.onstatechange = () => st.push(w.state); }); c.register('sw.js', {scope: '/'}).catch(e => log.push('scope ' + e.name)); c.register('https://other.example/sw.js').catch(e => log.push('other ' + e.name)); c.register('none.js', {scope: 'x/'}).catch(e => log.push('missing ' + e.message)); c.register('throw.js', {scope: 'y/'}).catch(e => log.push('throw ' + e.name + ' ' + e.message)); (c instanceof ServiceWorkerContainer) + ' ' + c.controller"))
      (is-equal "missing Failed to register a ServiceWorker for scope ('https://example.com/a/x/') with script ('https://example.com/a/none.js'): A bad HTTP response code (404) was received when fetching the script.|other SecurityError|reg https://example.com/a/ installing|scope SecurityError|throw TypeError Failed to register a ServiceWorker for scope ('https://example.com/a/y/') with script ('https://example.com/a/throw.js'): ServiceWorker script evaluation failed"
                (run "log.sort().join('|')"))
      (is-equal "installed|activating|ready activating|activated" (run "st.join('|')"))
      (is-equal "x"
                (run "log = []; c.getRegistration().then(r => { log.push((r instanceof ServiceWorkerRegistration) + ' ' + r.scope); return c.getRegistrations() }).then(l => log.push(l.length)); var mc = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); c.getRegistration().then(r => r.active.postMessage('hi', [mc.port2])); 'x'"))
      (is-equal "true https://example.com/a/|1|true undefined https://example.com/a/ function function undefined undefined|install true|activate|msg hi"
                (run "log.join('|')"))
      (is-equal "x" (run "log = []; c.getRegistration().then(r => r.unregister()).then(v => { log.push(v); return c.getRegistration() }).then(r => log.push(r)); 'x'"))
      (is-equal "true,|redundant" (run "log.join() + '|' + st.pop()")))))

(defvar *sw-version* "1")

(defun sw-test-window (&optional (url "https://example.com/a/page.html"))
  "A window of URL whose network serves /sw.js: a service worker that
answers a message with its version (*SW-VERSION*) and its events."
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url url)))
         (host (clairn/script:make-host
                :fetch (lambda (url &key method headers body cache referrer destination
                                  &allow-other-keys)
                         (declare (ignore method headers body cache referrer destination))
                         (let ((text (format nil "var v = '~A', seen = [];
self.addEventListener('install', e => { seen.push('install'); if (v === '2') skipWaiting(); });
self.addEventListener('activate', e => seen.push('activate'));
self.addEventListener('message', e => e.ports[0].postMessage(v + ' ' + seen.join('+')));" *sw-version*)))
                           (if (search "/sw.js" url)
                               (values 200 "" '(("Content-Type" . "text/javascript"))
                                       (map '(vector (unsigned-byte 8)) #'char-code text) url)
                               (values 404 "" '() (make-array 0 :element-type '(unsigned-byte 8)) url))))))
         (window (clairn/script:make-window document :host host)))
    (clairn/script:load-document-with-scripts window "<!doctype html><body></body>")
    window))

(deftest service-worker-versions
  ;; as Chrome: update() fetches the script again; the same bytes make no
  ;; new version; other bytes install one (updatefound), which replaces the
  ;; active one (no page is controlled, or skipWaiting); the active version
  ;; is kept in the profile and runs again when a page posts to it
  (let* ((dir (format nil "~A/clairn-profile-~D-~D/"
                      (or (clairn/platform:getenv "TMPDIR") "/tmp")
                      (clairn/platform:current-time-ms) (random 1000000000)))
         (clairn/net:*profile-directory* dir)
         (clairn/script/worker::*service-worker-registrations* '())
         (clairn/script/worker::*service-workers-loaded-from* nil)
         (clairn/script:*console-to-stderr* nil)
         (window (progn (setf *sw-version* "1") ; (not bound: the fetch may run in a thread)
                        (sw-test-window))))
    (flet ((run (source) (js window source)))
      ;; (register() and update() resolve before the updatefound event of the new version)
      (is-equal "x" (run "var log = [], c = navigator.serviceWorker, reg; c.register('sw.js').then(r => { reg = r; r.onupdatefound = () => log.push('found ' + r.installing.state); }); c.ready.then(r => log.push('ready ' + r.active.state)); 'x'"))
      (is-equal "found installing,ready activating|null null https://example.com/a/sw.js" (run "log.join() + '|' + reg.installing + ' ' + reg.waiting + ' ' + reg.active.scriptURL"))
      (is-equal "x" (run "log = []; var a1 = reg.active; reg.update().then(r => log.push('same ' + (r === reg) + ' ' + (reg.active === a1))); 'x'"))
      (is-equal "same true true" (run "log.join('|')"))
      (setf *sw-version* "2")
      (is-equal "x" (run "log = []; a1.onstatechange = () => log.push('old ' + a1.state); reg.update().then(() => { var w = reg.installing; log.push('updated ' + (w && w.state)); if (w) w.onstatechange = () => log.push('new ' + w.state); }); 'x'"))
      (is-equal "updated installing|found installing|new installed|old redundant|new activating|new activated|true"
                (run "log.join('|') + '|' + (reg.active !== a1)"))
      (is-equal "x" (run "log = []; var mc = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); reg.active.postMessage('hi', [mc.port2]); 'x'"))
      (is-equal "2 install+activate" (run "log.join()")))
    (clairn/net:save-profile)
    ;; a new run: the registration comes from the profile; its script runs
    ;; again (no install event) when a page posts to it
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))
    (setf clairn/script/worker::*service-worker-registrations* '()
          clairn/script/worker::*service-workers-loaded-from* nil)
    (let ((w (sw-test-window "https://example.com/a/other.html")))
      (is-equal "x" (js w "var log = []; navigator.serviceWorker.getRegistration().then(r => { log.push(r.scope + ' ' + r.active.state); var mc = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); r.active.postMessage('hi', [mc.port2]); }); 'x'"))
      (is-equal "https://example.com/a/ activated|2 " (js w "log.join('|')"))
      (is-equal "x" (js w "log = []; navigator.serviceWorker.getRegistration().then(r => r.unregister()).then(v => { log.push(v); return navigator.serviceWorker.getRegistrations() }).then(l => log.push(l.length)); 'x'"))
      (is-equal "true,0" (js w "log.join()")))
    (clairn/net:save-profile)
    (setf clairn/script/worker::*service-worker-registrations* '()
          clairn/script/worker::*service-workers-loaded-from* nil)
    (let ((w (sw-test-window)))
      (is-equal "x" (js w "navigator.serviceWorker.getRegistrations().then(l => window.n = l.length); 'x'"))
      (is-equal "0" (js w "String(n)")))
    ;; the workers that went no longer run
    (is-equal 0 (length clairn/loop::*background-loops*))))

(defparameter *fetch-service-worker-script*
  "self.addEventListener('install', e => { skipWaiting(); e.waitUntil(caches.open('sw').then(c => c.put('pre', new Response('precached')))); });
self.addEventListener('fetch', e => {
  const path = new URL(e.request.url).pathname;
  if (path.endsWith('/pre') || path.endsWith('/put')) e.respondWith(caches.match(e.request).then(r => r || new Response('miss')));
  else if (path.endsWith('/hello')) {
    e.respondWith(e.request.text().then(body => new Response('from sw ' + e.request.method + ' ' + body + ' ' + e.request.mode + ' ' + (e.clientId.length > 0) + ' ' + (e instanceof FetchEvent), {status: 201, statusText: 'Made', headers: {'x-sw': '1'}})));
    try { e.respondWith(new Response('twice')); } catch (x) { self.twice = x.name; }
  }
  else if (path.endsWith('/s.js')) e.respondWith(new Response('log.push(\\'script ' + e.request.destination + ' ' + e.request.mode + '\\')'));
  else if (path.endsWith('/micro')) Promise.resolve().then(() => e.respondWith(new Response('in a microtask')));
  else if (path.endsWith('/err')) e.respondWith(Promise.reject(new Error('no')));
  else if (path.endsWith('/cancel')) e.preventDefault();
  else if (path.endsWith('/redirected')) e.respondWith(Object.assign(new Response('moved'), {redirected: true}));
  else if (path.endsWith('/gen')) e.respondWith(Response.redirect(new URL('net.txt', e.request.url).href));
  else if (path.endsWith('/proxy')) e.respondWith(fetch('net.txt').then(r => r.text()).then(t => new Response('proxied ' + t)));
  else if (path.endsWith('/frame.html')) e.respondWith(new Response('<p>framed ' + e.request.mode + ' ' + e.request.destination + ' ' + (e.resultingClientId === ''), {headers: {'content-type': 'text/html'}}));
  else if (path.endsWith('/client.html')) e.respondWith(new Response('<p>' + e.resultingClientId, {headers: {'content-type': 'text/html'}}));
});")

(defun fetch-sw-window (&key controlled (url "https://example.com/a/page.html")
                             (script *fetch-service-worker-script*))
  "A window of URL whose network serves sw.js (SCRIPT) and net.txt;
CONTROLLED: its navigation went through the service worker of its scope."
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url url)))
         (host (clairn/script:make-host
                :fetch (lambda (url &key method headers body cache referrer destination
                                  &allow-other-keys)
                         (declare (ignore method headers body cache referrer destination))
                         (flet ((reply (status text &optional (type "text/plain") headers)
                                  (values status "" (list* (cons "content-type" type) headers)
                                          (map '(vector (unsigned-byte 8)) #'char-code text) url)))
                           (cond ((search "/sw.js" url)
                                  (reply 200 script "text/javascript"))
                                 ((search "/net.txt" url) (reply 200 "net"))
                                 ((search "/events" url)
                                  (reply 200 (format nil ": c~%id: 7~%data: a~%data: b~%~%event: e~%data:c~%~%retry: 0~%")
                                         "text/event-stream"))
                                 ;; (a redirect out of the scope /a/)
                                 ((search "/a/away" url)
                                  (reply 302 "" "text/plain"
                                         (list (cons "location" "https://example.com/out.html"))))
                                 ((search "/out.html" url) (reply 200 "<p>out" "text/html"))
                                 (t (reply 404 "none")))))))
         (window (let ((clairn/script:*navigation-controller*
                         (and controlled (clairn/script:service-worker-for-navigation url))))
                   (clairn/script:make-window document :host host))))
    (clairn/script:load-document-with-scripts window "<!doctype html><body></body>")
    window))

(deftest service-worker-fetch-event
  ;; as Chrome: the requests of a controlled page (fetch, XMLHttpRequest,
  ;; the navigation of an iframe) go to the fetch event; respondWith gives
  ;; the response; a rejected promise or a canceled event is a network
  ;; error; without respondWith the request goes to the network
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        (clairn/script/cache::*caches* '())
        (clairn/script/cache::*caches-loaded-from* nil)
        (first (fetch-sw-window)))
    (is-equal "x" (js first "navigator.serviceWorker.register('sw.js'); 'x'"))
    (is-equal "null" (js first "window.log = []; fetch('hello').then(r => log.push(r.status)); String(navigator.serviceWorker.controller)"))
    (is-equal "404" (js first "log.join()"))
    (let ((page (fetch-sw-window :controlled t)))
      (flet ((run (source) (js page source)))
        (is-equal "https://example.com/a/sw.js activated"
                  (run "var log = [], c = navigator.serviceWorker.controller; c.scriptURL + ' ' + c.state"))
        (is-equal "x" (run "fetch('hello', {method: 'POST', body: 'b'}).then(r => r.text().then(t => log.push(r.status + ' ' + r.statusText + ' ' + r.headers.get('x-sw') + ' ' + r.url + ' ' + t))); 'x'"))
        (is-equal "201 Made 1 https://example.com/a/hello from sw POST b cors true true" (run "log.join('|')"))
        (is-equal "x" (run "log = []; for (const p of ['net.txt', 'err', 'cancel', 'proxy']) fetch(p).then(r => r.text()).then(t => log.push(p + ':' + t), e => log.push(p + ':' + e.name)); 'x'"))
        (is-equal "cancel:TypeError|err:TypeError|net.txt:net|proxy:proxied net" (run "log.sort().join('|')"))
        ;; a redirected response of the worker is a network error when the
        ;; request does not follow redirects; a redirect that the worker
        ;; makes is followed, given as opaqueredirect, or an error, as the
        ;; redirect mode of the request says
        (is-equal "x" (run "log = []; for (const [p, mode] of [['redirected', 'error'], ['redirected', 'follow'], ['gen', 'error'], ['gen', 'manual'], ['gen', 'follow']]) fetch(p, {redirect: mode}).then(r => r.type === 'opaqueredirect' ? r.type : r.text().then(t => p === 'gen' ? t + ' ' + r.redirected : t)).then(t => log.push(p + ' ' + mode + ':' + t), e => log.push(p + ' ' + mode + ':' + e.name)); 'x'"))
        (is-equal "gen error:TypeError|gen follow:net true|gen manual:opaqueredirect|redirected error:TypeError|redirected follow:moved"
                  (run "log.sort().join('|')"))
        (is-equal "x" (run "log = []; fetch('micro').then(r => r.text()).then(t => log.push(t)); var s = document.createElement('script'); s.src = 's.js'; document.body.append(s); 'x'"))
        (is-equal "in a microtask|script script no-cors" (run "log.sort().join('|')"))
        (is-equal "x" (run "log = []; var x = new XMLHttpRequest(); x.open('GET', 'hello'); x.onload = () => log.push(x.status + ' ' + x.responseText); x.send(); 'x'"))
        (is-equal "201 from sw GET  cors true true" (run "log.join()"))
        (is-equal "x" (run "var f = document.createElement('iframe'); f.src = 'frame.html'; f.onload = () => log.push(f.contentDocument.body.textContent + ' ' + (f.contentWindow.navigator.serviceWorker.controller !== null)); document.body.append(f); 'x'"))
        (is-equal "201 from sw GET  cors true true,framed navigate iframe false true" (run "log.join()"))
        ;; the window of the frame (that of its initial about:blank) is the
        ;; client whose id was the resultingClientId of the navigation; a
        ;; redirect out of the scope leaves the frame without a controller
        (is-equal "x" (run "log = []; var g = document.createElement('iframe'); g.src = 'client.html'; g.onload = () => log.push(g.contentDocument.body.textContent); document.body.append(g); 'x'"))
        (is-equal (clairn/script/worker::window-client-id
                   (find-if (lambda (w)
                              (search "client.html"
                                      (clairn/url:url-string (clairn/script/host:window-url w))))
                            (clairn/script/host:wdata :frames page)))
                  (run "log.join()"))
        (is-equal "x" (run "log = []; var h = document.createElement('iframe'); h.src = 'away'; h.onload = () => log.push(h.contentWindow.location.pathname + ' ' + h.contentDocument.body.textContent + ' ' + h.contentWindow.navigator.serviceWorker.controller); document.body.append(h); 'x'"))
        (is-equal "/out.html out null" (run "log.join()"))
        ;; the caches of the origin, filled by the worker or by the page
        (is-equal "x" (run "log = []; caches.open('page').then(c => c.put('put', new Response('put by the page'))).then(() => Promise.all(['pre', 'put', 'none'].map(p => fetch(p).then(r => r.text())))).then(l => log.push(l.join())); 'x'"))
        (is-equal "precached,put by the page,none" (run "log.join()"))
        ;; (an opaqueredirect stays one in a cache, with its redirect)
        (is-equal "x" (run "log = []; fetch('gen', {redirect: 'manual'}).then(r => caches.open('r').then(c => c.put('k', r).then(() => c.match('k')))).then(r => log.push(r.type + ' ' + r.status + ' ' + r._internal[0])); 'x'"))
        (is-equal "opaqueredirect 0 302" (run "log.join()"))))
    (setf clairn/script/cache::*caches* '())
    (is-equal 1 (length clairn/loop::*background-loops*))
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))))

(defparameter *request-fields-service-worker-script*
  "self.addEventListener('install', e => skipWaiting());
self.addEventListener('fetch', e => {
  const r = e.request, path = new URL(r.url).pathname;
  if (path.endsWith('/fields')) e.respondWith(new Response([r.cache, r.integrity, r.keepalive, r.credentials, r.destination].join(' ')));
  else if (path.endsWith('/opaque')) e.respondWith(fetch('https://other.example/net.txt', {mode: 'no-cors'}));
  else if (path.endsWith('/plain')) e.respondWith(new Response('just text', {headers: {'content-type': 'text/plain'}}));
  else if (path.endsWith('/post') || path.endsWith('/frame.html'))
    e.respondWith(r.text().then(b => new Response('<p>' + [r.method, b, r.isReloadNavigation, r.isHistoryNavigation].join(' '), {headers: {'content-type': 'text/html'}})));
});")

(deftest service-worker-request-fields
  ;; Fetch: the fetch event sees cache, integrity, keepalive and the
  ;; credentials of the request; a no-cors request to another origin gives
  ;; an opaque response (and a cors request may not use one); the POST of
  ;; a form into an iframe and its reload go to the fetch event (the reload
  ;; with isReloadNavigation); a text/plain response is a text document
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        (first (fetch-sw-window :script *request-fields-service-worker-script*)))
    (is-equal "x" (js first "navigator.serviceWorker.register('sw.js'); 'x'"))
    (let ((page (fetch-sw-window :controlled t :script *request-fields-service-worker-script*)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "window.log = []; fetch('fields', {cache: 'no-store', integrity: 'sha256-x', keepalive: true, credentials: 'omit'}).then(r => r.text()).then(t => log.push(t)); 'x'"))
        (is-equal "no-store sha256-x true omit " (run "log.join()"))
        (is-equal "x" (run "log = []; fetch('opaque', {mode: 'no-cors'}).then(r => log.push(r.type + ' ' + r.status)).then(() => fetch('opaque')).then(r => log.push('cors ' + r.type), e => log.push(e.name)); 'x'"))
        (is-equal "opaque 0,TypeError" (run "log.join()"))
        (is-equal "x" (run "log = []; var f = document.createElement('iframe'); f.name = 'target'; f.src = 'frame.html'; f.onload = () => log.push(f.contentDocument.body.textContent); document.body.append(f); 'x'"))
        (is-equal "GET  false false" (run "log.join()"))
        (is-equal "x" (run "log = []; var form = document.createElement('form'); form.method = 'post'; form.action = 'post'; form.target = 'target'; form.innerHTML = '<input name=a value=1>'; document.body.append(form); form.submit(); 'x'"))
        (is-equal "POST a=1 false false" (run "log.join()"))
        (is-equal "x" (run "log = []; f.contentWindow.location.reload(); 'x'"))
        (is-equal "POST a=1 true false" (run "log.join()"))
        (is-equal "x" (run "log = []; f.src = 'plain'; 'x'"))
        (is-equal "text/plain just text" (run "f.contentDocument.contentType + ' ' + f.contentDocument.body.textContent"))))
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))))

(defparameter *router-service-worker-script*
  "self.addEventListener('install', e => {
  self.errors = [];
  for (const bad of [{source: 'network'}, {condition: {}, source: 'network'},
                     {condition: {urlPattern: '/:x(\\\\d+)'}, source: 'network'},
                     {condition: {requestMethod: 'CONNECT'}, source: 'network'},
                     {condition: {or: [], requestMode: 'cors'}, source: 'network'},
                     {condition: Array.from({length: 100000}).reduce(c => ({not: c}), {requestMode: 'cors'}), source: 'network'}])
    e.addRoutes(bad).catch(x => errors.push(x.name));
  e.waitUntil(caches.open('c').then(c => c.put('cached', new Response('from the cache'))));
  e.addRoutes([{condition: {urlPattern: '/**/net.txt'}, source: 'network'},
               {condition: {or: [{urlPattern: {pathname: '/**/cached'}}, {urlPattern: '/**/gone'}]}, source: {cacheName: 'c'}},
               {condition: {not: {requestMethod: 'get'}}, source: 'network'}]);
  skipWaiting();
});
self.addEventListener('fetch', e => {
  if (new URL(e.request.url).pathname.endsWith('/errors')) e.respondWith(new Response(errors.join()));
  else e.respondWith(new Response('from the handler'));
});")

(deftest service-worker-static-router
  ;; Service Workers: the rules of InstallEvent.addRoutes() send a request
  ;; to the network or to a cache (a miss goes to the network) before the
  ;; fetch event; rules that are not valid reject with a TypeError
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        (clairn/script/cache::*caches* '())
        (clairn/script/cache::*caches-loaded-from* nil)
        (first (fetch-sw-window :script *router-service-worker-script*)))
    (is-equal "x" (js first "navigator.serviceWorker.register('sw.js'); 'x'"))
    (let ((page (fetch-sw-window :controlled t :script *router-service-worker-script*)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "window.log = []; for (const p of ['net.txt', 'cached', 'gone', 'other', 'errors']) fetch(p).then(r => r.text()).then(t => log.push(p + ':' + t)); fetch('other', {method: 'POST', body: 'b'}).then(r => log.push('post:' + r.status)); 'x'"))
        (is-equal "cached:from the cache|errors:TypeError,TypeError,TypeError,TypeError,TypeError,TypeError|gone:none|net.txt:net|other:from the handler|post:404"
                  (run "log.sort().join('|')"))))
    (setf clairn/script/cache::*caches* '())
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))))

(defparameter *race-service-worker-script*
  "self.addEventListener('install', e => {
  e.addRoutes({condition: {urlPattern: '/**/race/*'}, source: 'race-network-and-fetch-handler'});
  skipWaiting();
});
self.seen = [];
self.addEventListener('fetch', e => {
  const url = new URL(e.request.url);
  seen.push(url.pathname.split('/').pop() + url.search);
  if (url.search === '?none') return;
  const start = Date.now();
  while (Date.now() - start < 50);
  e.respondWith(new Response('from the handler'));
});
self.addEventListener('message', e => e.source.postMessage(seen.sort().join()));")

(deftest service-worker-race-network-and-fetch-handler
  ;; Service Workers: a rule whose source is race-network-and-fetch-handler
  ;; sends the request to the network and to the fetch event at once: an ok
  ;; response of the network that comes first wins (the worker took longer),
  ;; one that is not ok leaves the worker's; without the worker's response,
  ;; that of the network.  The fetch event fires each time
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        (first (fetch-sw-window :script *race-service-worker-script*)))
    (is-equal "x" (js first "navigator.serviceWorker.register('sw.js'); 'x'"))
    (let ((page (fetch-sw-window :controlled t :script *race-service-worker-script*)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "window.log = []; Promise.all(['race/net.txt', 'race/missing', 'race/net.txt?none'].map(p => fetch(p).then(r => r.status + ' ' + p + ':').then(s => fetch(p).then(r => r.text()).then(t => s + t))))
  .then(l => { log.push(...l); navigator.serviceWorker.onmessage = e => log.push(e.data); navigator.serviceWorker.controller.postMessage('seen'); }); 'x'"))
        (is-equal "200 race/net.txt:net|200 race/missing:from the handler|200 race/net.txt?none:net|missing,missing,net.txt,net.txt,net.txt?none,net.txt?none"
                  (run "log.join('|')"))))
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))))

(defparameter *about-blank-service-worker-script*
  "self.addEventListener('install', e => skipWaiting());
self.addEventListener('fetch', e => {
  if (new URL(e.request.url).pathname.endsWith('/blank-id'))
    e.respondWith(clients.matchAll().then(l => {
      const c = l.find(c => c.url === 'about:blank');
      return new Response(c ? c.id : 'none', {headers: {'content-type': 'text/html'}});
    }));
});
self.addEventListener('message', e => e.source.postMessage(e.source.id));")

(deftest service-worker-client-of-the-initial-about-blank
  ;; as Chrome: the initial about:blank of a frame is a client that the
  ;; service worker sees while the frame's document loads, and the document
  ;; (of its origin) is the same client (WPT about-blank-replacement)
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        (first (fetch-sw-window :script *about-blank-service-worker-script*)))
    (is-equal "x" (js first "navigator.serviceWorker.register('sw.js'); 'x'"))
    (let ((page (fetch-sw-window :controlled t :script *about-blank-service-worker-script*)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "window.log = []; var f = document.createElement('iframe'); f.src = 'blank-id'; f.onload = () => { const s = f.contentWindow.navigator.serviceWorker; s.onmessage = e => log.push(e.data === f.contentDocument.body.textContent); s.controller.postMessage('id'); }; document.body.append(f); 'x'"))
        (is-equal "true" (run "log.join()"))))
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))))

(deftest cache-storage-api
  ;; as Chrome: the caches of an origin (CacheStorage, Cache): put, match
  ;; (the fragment, ignoreSearch, Vary), keys, delete; a Cache object of a
  ;; deleted cache still works; the caches are kept in the profile; a page
  ;; of another origin has others
  (let* ((dir (format nil "~A/clairn-profile-~D-~D/"
                      (or (clairn/platform:getenv "TMPDIR") "/tmp")
                      (clairn/platform:current-time-ms) (random 1000000000)))
         (clairn/net:*profile-directory* dir)
         (clairn/script/cache::*caches* '())
         (clairn/script/cache::*caches-loaded-from* nil)
         (clairn/script:*console-to-stderr* nil)
         (window (fetch-sw-window)))
    (flet ((run (source) (js window source)))
      (is-equal "x" (run "var log = [], c; caches.open('v1').then(x => { c = x; return c.put('a?q=1#f', new Response('A', {status: 203, statusText: 'ok', headers: {'x-a': '1'}})); }).then(() => c.put(new Request('b', {headers: {'x-v': 'one'}}), new Response('B', {headers: {vary: 'x-v'}}))).then(() => log.push('put')); 'x'"))
      (is-equal "put" (run "log.join()"))
      (is-equal "x" (run "log = []; Promise.all([c.match('a?q=1').then(r => r.status + ' ' + r.statusText + ' ' + r.headers.get('x-a') + ' ' + r.type), c.match('a').then(String), c.match('a', {ignoreSearch: true}).then(r => r.text()), c.match('b').then(String), c.match(new Request('b', {headers: {'x-v': 'one'}})).then(r => r.text()), c.match('b', {ignoreVary: true}).then(r => r.text()), c.match('a?q=1', {method: 'POST'}).then(r => r && r.status), c.keys().then(k => k.map(r => r.url).join(' ')), caches.match('b', {ignoreVary: true}).then(r => r.text()), caches.keys()]).then(l => log.push(...l)); 'x'"))
      (is-equal "203 ok 1 default|undefined|A|undefined|B|B|203|https://example.com/a/a?q=1#f https://example.com/a/b|B|v1"
                (run "log.join('|')"))
      (is-equal "x" (run "log = []; c.delete('a?q=1').then(v => log.push(v)).then(() => c.delete('a')).then(v => log.push(v)).then(() => caches.delete('v1')).then(v => log.push(v)).then(() => caches.has('v1')).then(v => log.push(v)).then(() => c.put('later', new Response('L'))).then(() => c.match('later')).then(r => r.text()).then(t => log.push(t)); 'x'"))
      (is-equal "true,false,true,false,L" (run "log.join()"))
      ;; (a response that came through a redirect stays redirected)
      (is-equal "x" (run "log = []; caches.open('kept').then(x => x.put('k', Object.assign(new Response(new Uint8Array([0, 255, 10, 9])), {redirected: true}))).then(() => log.push('ok')); 'x'"))
      (is-equal "ok" (run "log.join()")))
    (clairn/net:save-profile)
    ;; a new run: the caches come from the profile
    (setf clairn/script/cache::*caches* '()
          clairn/script/cache::*caches-loaded-from* nil)
    (let ((w (fetch-sw-window)))
      (is-equal "x" (js w "var log = []; caches.keys().then(k => log.push(k.join())).then(() => caches.match('k')).then(r => { log.push(r.redirected); return r.arrayBuffer(); }).then(b => log.push(Array.from(new Uint8Array(b)).join(' '))); 'x'"))
      (is-equal "kept|true|0 255 10 9" (js w "log.join('|')")))
    (let ((other (fetch-sw-window :url "https://other.example/")))
      (is-equal "x" (js other "var log = []; caches.keys().then(k => log.push(k.length)); 'x'"))
      (is-equal "0" (js other "log.join()")))))

(defparameter *clients-service-worker-script*
  "self.addEventListener('message', e => {
  const reply = (v) => e.source.postMessage(v);
  if (e.data === 'who') reply(e.constructor.name + ' ' + e.source.constructor.name + ' ' + e.source.type + ' ' + e.source.frameType + ' ' + new URL(e.source.url).pathname + ' ' + e.origin);
  else if (e.data === 'claim') e.waitUntil(clients.claim().then(() => reply('claimed')));
  else if (e.data === 'list') e.waitUntil(Promise.all([clients.matchAll(), clients.matchAll({includeUncontrolled: true}), clients.get(e.source.id)]).then(([a, b, c]) => reply(a.length + ' ' + b.map(c => new URL(c.url).pathname).join(' ') + ' ' + (c.id === e.source.id))));
  else if (e.data === 'errors') e.waitUntil(Promise.all([clients.openWindow('about:blank'), clients.openWindow('/x'), e.source.focus(), e.source.navigate('about:blank'), e.source.navigate('ftp://example.com/')].map(p => p.then(() => 'ok', x => x.name))).then(a => reply(a.join(' '))));
});")

(deftest service-worker-clients
  ;; as Chrome: the message event of the worker is an ExtendableMessageEvent
  ;; whose source is the WindowClient of the page; clients.matchAll() gives
  ;; the pages it controls (includeUncontrolled: all of the origin);
  ;; clients.claim() makes it control the pages under its scope
  ;; (controllerchange); Client.postMessage() posts to
  ;; navigator.serviceWorker, whose source is the ServiceWorker
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        (script *fetch-service-worker-script*))
    ;; (set, not bound: the script is fetched in another thread)
    (setf clairn/script/worker::*service-worker-clients* '()
          *fetch-service-worker-script* *clients-service-worker-script*)
    (let ((page (fetch-sw-window))
          (other (fetch-sw-window :url "https://example.com/a/other.html")))
      ;; (a page is a client once it uses navigator.serviceWorker, or when
      ;; its origin has registrations: the list keeps them until they go)
      (is-equal "null" (js other "String(navigator.serviceWorker.controller)"))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = []; navigator.serviceWorker.onmessage = e => log.push(e.data + ' ' + (e.source === reg.active) + ' ' + e.origin); navigator.serviceWorker.oncontrollerchange = () => log.push('change ' + navigator.serviceWorker.controller.state); var reg; navigator.serviceWorker.register('sw.js').then(r => reg = r); 'x'"))
        (is-equal "null" (run "String(navigator.serviceWorker.controller)"))
        (is-equal "x" (run "reg.active.postMessage('who'); 'x'"))
        (is-equal "ExtendableMessageEvent WindowClient window top-level /a/page.html https://example.com true https://example.com"
                  (run "log.join('|')"))
        (is-equal "x" (run "log = []; reg.active.postMessage('list'); 'x'"))
        (is-equal "0 /a/page.html /a/other.html true true https://example.com" (run "log.join('|')"))
        (is-equal "x" (run "log = []; reg.active.postMessage('claim'); 'x'"))
        (is-equal "change activated|claimed true https://example.com" (run "log.sort().join('|')"))
        (is-equal "activated" (js other "navigator.serviceWorker.controller.state"))
        ;; (as Chrome: about:blank and a URL that is not http(s) are a
        ;; TypeError; openWindow() and focus() need a notificationclick)
        (is-equal "x" (run "log = []; reg.active.postMessage('errors'); 'x'"))
        (is-equal "TypeError InvalidAccessError InvalidAccessError TypeError TypeError true https://example.com"
                  (run "log.join('|')"))
        (is-equal "x" (run "log = []; reg.active.postMessage('list'); 'x'"))
        (is-equal "2 /a/page.html /a/other.html true true https://example.com" (run "log.join('|')"))
        (fetch-sw-window :url "https://example.com/b.html")
        (is-equal "x" (run "log = []; reg.active.postMessage('list'); 'x'"))
        (is-equal "2 /a/page.html /a/other.html /b.html true true https://example.com"
                  (run "log.join('|')"))
        ;; (those that had the focus last come first; a window that a frame
        ;; in it had the focus with comes before the frame: WPT
        ;; clients-matchall-order)
        (is-equal "x" (run "var f1 = document.createElement('iframe'), f2 = document.createElement('iframe'); f1.src = 'f1.html'; f2.src = 'f2.html'; document.body.append(f1, f2); 'x'"))
        (is-equal "x" (run "log = []; f2.contentWindow.focus(); f1.contentWindow.focus(); reg.active.postMessage('list'); 'x'"))
        (is-equal "4 /a/page.html /a/f1.html /a/f2.html /a/other.html /b.html true true https://example.com"
                  (run "log.join('|')"))))
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))
    (setf clairn/script/worker::*service-worker-clients* '()
          *fetch-service-worker-script* script)))

(defparameter *client-types-service-worker-script*
  "self.addEventListener('install', e => skipWaiting());
self.addEventListener('message', e => {
  const show = (c) => [c.type, c.frameType, c.url.startsWith('blob:') ? 'blob' : new URL(c.url).pathname, c.constructor.name, c.focused === undefined].join(':');
  e.waitUntil(Promise.all(['window', 'worker', 'sharedworker', 'all', undefined].map(t => clients.matchAll({includeUncontrolled: t !== undefined, type: t || 'all'})))
    .then(ls => e.source.postMessage(ls.map(l => l.map(show).sort().join(',')).join(' | '))));
});")

(deftest service-worker-clients-of-each-type
  ;; as Chrome: clients.matchAll() gives the dedicated and the shared
  ;; workers of the origin too (also those of blob: URLs), as Clients of
  ;; the type "worker" or "sharedworker" (frameType "none", no focused);
  ;; the type selects them; without includeUncontrolled only those it
  ;; controls.  The url of a client is its creation URL, not one that
  ;; pushState gave it (WPT clients-matchall-client-types,
  ;; clients-matchall-blob-url-worker, clients-matchall-include-uncontrolled)
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        ;; (not the shared workers of other tests)
        (clairn/script/worker::*shared-workers* '())
        (script *fetch-service-worker-script*))
    ;; (set, not bound: the script is fetched in another thread)
    (setf clairn/script/worker::*service-worker-clients* '()
          *fetch-service-worker-script* *client-types-service-worker-script*)
    (let ((page (fetch-sw-window)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = [], reg; navigator.serviceWorker.onmessage = e => log.push(e.data); navigator.serviceWorker.register('sw.js').then(r => reg = r); var blob = (s) => URL.createObjectURL(new Blob([s])); var w = new Worker(blob('onmessage = e => postMessage(e.data)')); w.onmessage = e => log.push(e.data); w.postMessage('ready'); var s = new SharedWorker(blob('onconnect = e => e.ports[0].postMessage(1)')); s.port.onmessage = e => log.push('shared'); history.pushState(null, '', 'moved.html'); 'x'"))
        (is-equal "ready|shared" (run "log.sort().join('|')"))
        (is-equal "x" (run "log = []; reg.active.postMessage('types'); 'x'"))
        (is-equal "window:top-level:/a/page.html:WindowClient:false | worker:none:blob:Client:true | sharedworker:none:blob:Client:true | sharedworker:none:blob:Client:true,window:top-level:/a/page.html:WindowClient:false,worker:none:blob:Client:true | "
                  (run "log.join('|')"))))
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))
    (setf clairn/script/worker::*service-worker-clients* '()
          *fetch-service-worker-script* script)))

(defparameter *post-to-worker-clients-service-worker-script*
  "self.addEventListener('install', e => skipWaiting());
self.addEventListener('fetch', e => {
  if (!e.request.url.endsWith('/w.js')) return;
  e.respondWith(clients.get(e.resultingClientId).then(c => {
    c.postMessage('early ' + c.type);
    return new Response('navigator.serviceWorker.onmessage = e => postMessage(e.data + \\':\\' + (e.source instanceof ServiceWorker) + \\':\\' + e.origin);', {headers: {'content-type': 'text/javascript'}});
  }));
});
self.addEventListener('message', e => {
  e.waitUntil(clients.matchAll({includeUncontrolled: true, type: 'all'})
    .then(cs => cs.forEach(c => c.postMessage('to ' + c.type))));
});")

(deftest service-worker-posts-to-worker-clients
  ;; Client.postMessage() to a dedicated or shared worker: the message
  ;; event of navigator.serviceWorker of its global, whose source is the
  ;; ServiceWorker; posted to a worker whose script is being fetched
  ;; (clients.get() of the resultingClientId), it comes after its script
  ;; ran (WPT controlled-dedicatedworker-postMessage)
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        (clairn/script/worker::*shared-workers* '())
        (script *fetch-service-worker-script*))
    ;; (set, not bound: the script is fetched in another thread)
    (setf clairn/script/worker::*service-worker-clients* '()
          *fetch-service-worker-script* *post-to-worker-clients-service-worker-script*)
    (let ((page (fetch-sw-window)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = [], reg; navigator.serviceWorker.onmessage = e => log.push('page ' + e.data); navigator.serviceWorker.register('sw.js').then(r => reg = r); 'x'"))
        (is-equal "x" (run "var w = new Worker('w.js'); w.onmessage = e => log.push(e.data); var b = new Worker(URL.createObjectURL(new Blob(['navigator.serviceWorker.onmessage = e => postMessage(\\'blob \\' + e.data)']))); b.onmessage = e => log.push(e.data); var s = new SharedWorker(URL.createObjectURL(new Blob(['var ports = []; onconnect = e => ports.push(e.ports[0]); navigator.serviceWorker.onmessage = e => ports.forEach(p => p.postMessage(\\'shared \\' + e.data))']))); s.port.onmessage = e => log.push(e.data); 'x'"))
        (is-equal "early worker:true:https://example.com" (run "log.join('|')"))
        (is-equal "x" (run "log = []; reg.active.postMessage('go'); 'x'"))
        (is-equal "blob to worker|page to window|shared to sharedworker|to worker:true:https://example.com"
                  (run "log.sort().join('|')"))))
    (dolist (reg clairn/script/worker::*service-worker-registrations*)
      (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))
    (setf clairn/script/worker::*service-worker-clients* '()
          *fetch-service-worker-script* script)))

(deftest worker-close-closes-its-indexeddb-connections
  ;; a worker that closes (or is terminated) closes its connections of
  ;; IndexedDB and aborts their transactions: an upgrade it started is not
  ;; kept, and the page opens the database from version 0 (WPT
  ;; worker-termination-aborts-upgrade, transaction-inflight-worker-terminate)
  (js-all *worker-page*
    "log = []; listen(mk(\"setTimeout(() => { const r = indexedDB.open('w-closed', 1); r.onupgradeneeded = () => r.result.createObjectStore('lost'); postMessage('ran'); close(); }, 0)\")); 'x'" "x"
    "log.join()" "ran"
    "var r = indexedDB.open('w-closed', 1); r.onupgradeneeded = e => log.push('upgrade ' + e.oldVersion + ' ' + r.result.objectStoreNames.length); r.onsuccess = () => { log.push('open'); r.result.close() }; 'x'" "x"
    "log.join()" "ran,upgrade 0 0,open"))

(defun js-all-last (window &rest sources)
  "Run SOURCES in WINDOW, one after another: the value of the last."
  (let (value)
    (dolist (source sources value)
      (setf value (js window source)))))

(defvar *sw-files* '()
  "The files of FILES-WINDOW's network: (path type text [headers [final
[status]]]), TEXT a string or a function of no arguments that gives it,
HEADERS more headers, FINAL the URL that a redirect ended at, STATUS that
of the response (200).")

(defun files-window (&key controlled (url "https://example.com/a/page.html"))
  "A window of URL whose network serves *SW-FILES* (others are 404);
CONTROLLED: its navigation went through the service worker of its scope."
  (let* ((document (clairn/dom:make-document :url (clairn/url:parse-url url)))
         (host (clairn/script:make-host
                :fetch (lambda (url &key method headers body cache referrer destination
                                  &allow-other-keys)
                         (declare (ignore method headers body cache referrer destination))
                         (let* ((path (clairn/url:url-path-string (clairn/url:parse-url url)))
                                (file (find path *sw-files* :key #'first :test #'string=))
                                (text (if file (third file) "none")))
                           (values (if file (or (sixth file) 200) 404) ""
                                   (cons (cons "content-type" (if file (second file) "text/plain"))
                                         (fourth file))
                                   (map '(vector (unsigned-byte 8)) #'char-code
                                        (if (functionp text) (funcall text) text))
                                   (or (fifth file) url))))))
         (window (let ((clairn/script:*navigation-controller*
                         (and controlled (clairn/script:service-worker-for-navigation url))))
                   (clairn/script:make-window document :host host))))
    (clairn/script:load-document-with-scripts window "<!doctype html><body></body>")
    window))

(defmacro with-service-workers (() &body body)
  "BODY with no registrations nor caches of service workers; the workers
that it registered go when it ends."
  `(let ((clairn/script/worker::*service-worker-registrations* '())
         (clairn/script/worker::*service-workers-loaded-from* nil)
         (clairn/net:*profile-directory* nil)
         (clairn/script:*console-to-stderr* nil)
         (clairn/script/cache::*caches* '())
         (clairn/script/cache::*caches-loaded-from* nil))
     ;; (set, not bound: the scripts are fetched in another thread)
     (setf clairn/script/worker::*service-worker-clients* '())
     (unwind-protect (progn ,@body)
       (dolist (reg clairn/script/worker::*service-worker-registrations*)
         (clairn/script/worker::make-redundant
          (clairn/script/worker::registration-active reg)))
       (setf clairn/script/worker::*service-worker-clients* '()))))

(deftest module-service-worker-and-its-workers
  ;; as Chrome: a service worker of type 'module' imports its modules; one
  ;; that awaits at its top level fails to register; the scripts of the
  ;; Worker and the SharedWorker of a controlled page go to its fetch
  ;; event (destination worker, sharedworker), and the requests of those
  ;; workers too; importScripts() of a module worker is a TypeError
  (setf *sw-files*
        '(("/a/sw.mjs" "text/javascript" "import { v } from './dep.mjs';
self.addEventListener('install', e => skipWaiting());
self.addEventListener('fetch', e => {
  const r = e.request, path = new URL(r.url).pathname;
  if (path.endsWith('/hello')) e.respondWith(new Response(v + ' ' + r.destination + ' ' + r.mode));
  else if (path.endsWith('/w.js')) e.respondWith(new Response(`fetch('hello').then(r => r.text()).then(t => postMessage('${r.destination} ${r.mode} ' + t))`, {headers: {'content-type': 'text/javascript'}}));
  else if (path.endsWith('/s.js')) e.respondWith(new Response(`onconnect = e => fetch('hello').then(r => r.text()).then(t => e.ports[0].postMessage('${r.destination} ' + t))`, {headers: {'content-type': 'text/javascript'}}));
  else if (path.endsWith('/m.js')) e.respondWith(new Response(`try { importScripts('x.js'); postMessage('imported') } catch (x) { postMessage('${r.destination} ' + x.name) }`, {headers: {'content-type': 'text/javascript'}}));
});")
          ("/a/dep.mjs" "text/javascript" "export const v = 'module';")
          ("/a/tla.mjs" "text/javascript" "await Promise.resolve();")))
  (with-service-workers ()
    (let ((first (files-window)))
      (is-equal "x" (js first "var log = [], c = navigator.serviceWorker; c.register('sw.mjs', {type: 'module'}).then(r => log.push('reg ' + r.scope)); c.register('tla.mjs', {type: 'module', scope: 't/'}).catch(e => log.push('tla ' + e.name)); 'x'"))
      (is-equal "reg https://example.com/a/|tla TypeError" (js first "log.sort().join('|')")))
    (let ((page (files-window :controlled t)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = []; fetch('hello').then(r => r.text()).then(t => log.push(t)); 'x'"))
        (is-equal "module  cors" (run "log.join('|')"))
        (is-equal "x" (run "log = []; new Worker('w.js').onmessage = e => log.push(e.data); 'x'"))
        (is-equal "worker same-origin module  cors" (run "log.join('|')"))
        (is-equal "x" (run "log = []; var s = new SharedWorker('s.js'); s.port.onmessage = e => log.push(e.data); 'x'"))
        (is-equal "sharedworker module  cors" (run "log.join('|')"))
        (is-equal "x" (run "log = []; new Worker('m.js', {type: 'module'}).onmessage = e => log.push(e.data); 'x'"))
        (is-equal "worker TypeError" (run "log.join('|')"))))))

(defvar *held-version* "1")

(deftest service-worker-activation-waits-for-the-active-one
  ;; as Chrome: a waiting version (even one that called skipWaiting) is not
  ;; activated while the active version has a message event whose
  ;; waitUntil() has not settled; it is once that settles
  (setf *held-version* "1"
        *sw-files*
        (list (list "/a/sw.js" "text/javascript"
                    (lambda ()
                      (format nil "var v = '~A';
self.addEventListener('install', e => skipWaiting());
self.addEventListener('message', e => {
  if (e.data === 'hold') e.waitUntil(new Promise(r => self.release = r));
  else if (e.data === 'release') self.release();
  else e.ports[0].postMessage(v);
});" *held-version*)))))
  (with-service-workers ()
    (let ((page (files-window)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = [], reg; navigator.serviceWorker.register('sw.js').then(r => reg = r); 'x'"))
        (is-equal "activated" (run "reg.active.state"))
        (is-equal "x" (run "var a1 = reg.active; a1.postMessage('hold'); 'x'"))
        (setf *held-version* "2")
        (is-equal "x" (run "reg.update(); 'x'"))
        (is-equal "installed true" (run "reg.waiting.state + ' ' + (reg.active === a1)"))
        (is-equal "x" (run "a1.postMessage('release'); 'x'"))
        (is-equal "activated null redundant" (run "reg.active.state + ' ' + reg.waiting + ' ' + a1.state"))
        (is-equal "x" (run "var mc = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); reg.active.postMessage('v', [mc.port2]); 'x'"))
        (is-equal "2" (run "log.join()"))))))

(deftest claim-takes-the-dedicated-workers-of-the-page
  ;; as Chrome: clients.claim() makes the service worker the controller of
  ;; the page and of its dedicated workers (also of a blob: URL, and their
  ;; nested workers): their fetches go to it from then on
  (setf *sw-files*
        '(("/a/sw.js" "text/javascript" "
self.addEventListener('message', e => clients.claim().then(() => e.source.postMessage('claimed')));
self.addEventListener('fetch', e => { if (e.request.url.endsWith('/t.txt')) e.respondWith(new Response('sw')); });")
          ("/a/t.txt" "text/plain" "net")
          ("/a/w.js" "text/javascript"
           "onmessage = () => fetch('t.txt').then(r => r.text()).then(t => postMessage(t));")))
  (with-service-workers ()
    (let ((page (files-window)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = [], w = new Worker('w.js'); w.onmessage = e => log.push('w ' + e.data);
var b = new Worker(URL.createObjectURL(new Blob([`var n = new Worker('${new URL('w.js', location.href)}'); n.onmessage = e => postMessage(e.data); onmessage = () => n.postMessage(1);`])));
b.onmessage = e => log.push('b ' + e.data); w.postMessage(1); b.postMessage(1); 'x'"))
        ;; (the workers, the nested one too, run before the registration)
        (is-equal "b net,w net" (run "log.sort().join()"))
        (is-equal "x" (run "log = []; var c = navigator.serviceWorker; c.register('sw.js').then(r => { r.installing.onstatechange = (e) => { if (e.target.state == 'activated') log.push('activated') } }); 'x'"))
        (is-equal "activated" (run "log.join()"))
        (is-equal "x" (run "log = []; c.onmessage = () => log.push('claimed'); c.getRegistration().then(r => r.active.postMessage(1)); 'x'"))
        (is-equal "claimed true" (run "log.join() + ' ' + !!c.controller"))
        (is-equal "x" (run "log = []; w.postMessage(1); b.postMessage(1); 'x'"))
        (is-equal "b sw,w sw" (run "log.sort().join()"))))))

(deftest service-worker-allowed-header-sets-the-max-scope
  ;; as Chrome: the Service-Worker-Allowed header of the script sets the max
  ;; scope (by default the script's directory); one cross-origin to the
  ;; script fails with a SecurityError; a scope that is not http(s) or has
  ;; an encoded slash fails with a TypeError
  (setf *sw-files*
        '(("/a/w/sw.js" "text/javascript" "" (("Service-Worker-Allowed" . "../")))
          ("/a/w/other.js" "text/javascript" ""
           (("service-worker-allowed" . "https://other.test/a/")))
          ("/a/w/plain.js" "text/javascript" "")))
  (with-service-workers ()
    (let ((page (files-window)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = [], c = navigator.serviceWorker, put = (n) => [(r) => log.push(n + ' ' + r.scope), (e) => log.push(n + ' ' + e.name)];
c.register('w/sw.js', {scope: './'}).then(...put('sw'));
c.register('w/plain.js', {scope: './p/'}).then(...put('plain'));
c.register('w/other.js', {scope: './w/'}).then(...put('other'));
c.register('w/plain.js', {scope: './w/x%2Fy'}).then(...put('slash'));
c.register('w/plain.js', {scope: 'ftp://example.com/a/w/'}).then(...put('ftp')); 'x'"))
        (is-equal "ftp TypeError,other SecurityError,plain SecurityError,slash TypeError,sw https://example.com/a/"
                  (run "log.sort().join()"))))))

(deftest service-worker-posts-to-itself-while-its-script-runs
  ;; as Chrome: a message that the service worker posts to itself while its
  ;; script runs the first time (before it is a version of the registration)
  ;; comes once the script has run, with the service worker as its source.
  ;; The members of WorkerGlobalScope and WindowOrWorkerGlobalScope are on
  ;; WorkerGlobalScope.prototype, not on the global
  (setf *sw-files*
        '(("/a/sw.js" "text/javascript"
           "var got = [];
addEventListener('message', e => {
  if (e.data === 'self') got.push('self ' + (e.source === serviceWorker));
  else e.ports[0].postMessage(got.join());
});
serviceWorker.postMessage('self');
const proto = Object.getPrototypeOf(Object.getPrototypeOf(self));
got.push(['fetch', 'setTimeout', 'self', 'location', 'importScripts', 'atob']
  .map(n => self.hasOwnProperty(n) + ' ' + proto.hasOwnProperty(n)).join(' '));
got.push(proto === WorkerGlobalScope.prototype, self.hasOwnProperty('skipWaiting'), typeof setTimeout);")))
  (with-service-workers ()
    (let ((page (files-window)))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = []; navigator.serviceWorker.register('sw.js').then(r => { var w = r.installing || r.waiting || r.active; var mc = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); w.postMessage('ask', [mc.port2]); }); 'x'"))
        (is-equal "false true false true false true false true false true false true,true,true,function,self true"
                  (run "log.join()"))))))

(deftest service-worker-script-behind-a-redirect
  ;; as Chrome: a script that a redirect gave is a SecurityError, also when
  ;; the redirect's target is not found
  (setf *sw-files* '(("/a/moved.js" "text/javascript" "" nil "https://example.com/a/sw.js")
                     ("/a/lost.js" "text/plain" "" nil "https://example.com/none.js" 404)))
  (with-service-workers ()
    (is-equal "SecurityError SecurityError"
              (js-all-last (files-window)
                           "var log = []; navigator.serviceWorker.register('moved.js').catch(e => log.push(e.name)).then(() => navigator.serviceWorker.register('lost.js', {scope: 'l/'})).catch(e => log.push(e.name)); 'x'"
                           "log.join(' ')"))))

(deftest service-worker-network-fallback-of-a-request-body
  ;; as Chrome: a ReadableStream body is a stream in the fetch event too; a
  ;; worker that read it and gave no response leaves a network error, else
  ;; the body goes to the network and the worker's request is canceled
  ;; (clone() throws).  The upload events of XMLHttpRequest come when the
  ;; body goes to the network, none when the worker answers
  (let ((clairn/script/worker::*service-worker-registrations* '())
        (clairn/script/worker::*service-workers-loaded-from* nil)
        (clairn/net:*profile-directory* nil)
        (clairn/script:*console-to-stderr* nil)
        (first (fetch-sw-window
                :script "self.addEventListener('install', () => skipWaiting());
self.addEventListener('activate', e => e.waitUntil(clients.claim()));
self.got = [];
self.addEventListener('fetch', e => {
  const q = new URL(e.request.url).search;
  if (q === '?use') e.request.text();
  else if (q === '?later') setTimeout(() => { try { e.request.clone(); self.got.push('cloned'); } catch (x) { self.got.push(x.name); } }, 0);
  else if (q === '?sw') e.respondWith(new Response('from sw'));
});
self.addEventListener('message', e => e.ports[0].postMessage(self.got.join()));")))
    (is-equal "x" (js first "navigator.serviceWorker.register('sw.js'); 'x'"))
    (let ((page (fetch-sw-window :controlled t
                                 :script "")))
      (flet ((run (source) (js page source)))
        (is-equal "x" (run "var log = []; var body = () => new ReadableStream({start(c) { c.enqueue(new TextEncoder().encode('b')); c.close(); }});
for (const q of ['use', 'later', 'none']) fetch('net.txt?' + q, {method: 'POST', body: body(), duplex: 'half'}).then(r => r.text()).then(t => log.push(q + ':' + t), e => log.push(q + ':' + e.name)); 'x'"))
        (is-equal "later:net|none:net|use:TypeError" (run "log.sort().join('|')"))
        (is-equal "x" (run "log = []; var mc = new MessageChannel(); mc.port1.onmessage = e => log.push(e.data); navigator.serviceWorker.controller.postMessage('', [mc.port2]); 'x'"))
        (is-equal "TypeError" (run "log.join()"))
        (is-equal "x" (run "log = []; for (const q of ['sw', 'none']) { const x = new XMLHttpRequest(); x.open('POST', 'net.txt?' + q); for (const t of ['loadstart', 'progress', 'load', 'loadend']) x.upload.addEventListener(t, () => log.push(q + ' ' + t)); x.onload = () => log.push(q + ' ' + x.responseText); x.send('body'); } 'x'"))
        (is-equal "none load|none loadend|none loadstart|none net|none progress|sw from sw|sw loadstart"
                  (run "log.sort().join('|')"))))))

(deftest event-source-dispatches-the-events-of-the-stream
  ;; HTML server-sent events: data lines join with a newline, the event
  ;; field names the event, id is the last event ID; the end of the
  ;; response is an error and the connection is made again (retry: 0)
  ;; with Last-Event-ID, until close()
  (let ((page (fetch-sw-window :script "")))
    (is-equal "x" (js page "var log = []; var es = new EventSource('events');
es.onopen = () => log.push('open ' + es.readyState);
es.onmessage = e => log.push(e.data.replace('\\n', '+') + ' ' + e.lastEventId + ' ' + e.origin);
es.addEventListener('e', e => log.push('e ' + e.data));
es.onerror = () => { log.push('error ' + es.readyState); if (log.length > 5) es.close(); }; 'x'"))
    (is-equal "open 1|a+b 7 https://example.com|e c|error 0|open 1|a+b 7 https://example.com|e c|error 0"
              (js page "log.slice(0, 8).join('|')"))
    (is-equal "2 false" (js page "es.readyState + ' ' + es.withCredentials"))
    (is-equal "SyntaxError" (js page "try { new EventSource('http://[x'); } catch (e) { e.name }"))))
