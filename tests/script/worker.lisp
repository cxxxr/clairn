;;;; Dedicated workers: a realm of their own, messages both ways, errors.

(in-package :clairn.script.tests)

(defparameter *worker-page*
  "<!doctype html><body><script>
var log = [];
function mk(src, opts) { return new Worker(URL.createObjectURL(new Blob([src], {type: 'text/javascript'})), opts); }
function listen(w) { w.onmessage = e => log.push(typeof e.data === 'string' ? e.data : JSON.stringify(e.data)); w.onerror = e => log.push('error:' + e.type); return w; }
</script></body>")

(deftest worker-global-scope
  (js-all *worker-page*
    "var w = listen(mk(\"onmessage = e => postMessage({echo: e.data.n * 2, self: self === globalThis, win: typeof window, doc: typeof document, imp: typeof importScripts, scope: self instanceof WorkerGlobalScope, ded: self instanceof DedicatedWorkerGlobalScope, tag: Object.prototype.toString.call(self), et: self instanceof EventTarget, loc: location.protocol + (location instanceof WorkerLocation), nav: typeof navigator.userAgent, name: self.name, kinds: [typeof setTimeout, typeof fetch, typeof TextEncoder, typeof URL, typeof console.log, typeof structuredClone, typeof addEventListener, typeof close, typeof Worker].join()})\", {name: 'nm'})); w.postMessage({n: 21}); log.length" "0"
    "log.join()" "{\"echo\":42,\"self\":true,\"win\":\"undefined\",\"doc\":\"undefined\",\"imp\":\"function\",\"scope\":true,\"ded\":true,\"tag\":\"[object DedicatedWorkerGlobalScope]\",\"et\":true,\"loc\":\"blob:true\",\"nav\":\"string\",\"name\":\"nm\",\"kinds\":\"function,function,function,function,function,function,function,function,function\"}"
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
