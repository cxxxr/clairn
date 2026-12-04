;;;; Streams: ReadableStream (default and byte controllers, readers, tee,
;;;; pipes, async iteration), WritableStream, TransformStream, the queuing
;;;; strategies, TextEncoderStream and TextDecoderStream, and the bodies of
;;;; Response, Request, Blob and fetch as streams.

(defpackage :clairn-tests/script/streams
  (:use :cl :clairn.test)
  (:import-from :clairn-tests/script/support #:js-all))

(in-package :clairn-tests/script/streams)

(defparameter *streams-helpers*
  "var out = [];
   var collect = async (rs) => { const a = []; for await (const c of rs) a.push(typeof c === 'string' ? c : Array.from(c).join('.')); return a.join('|'); };
   'x'")

(deftest readable-stream-source
  (js-all "<!doctype html><body></body>"
    *streams-helpers* "x"
    ;; start, enqueue and close of the underlying source (the minimal stream ignored them)
    "let ctl; const rs = new ReadableStream({ start(c) { ctl = c; } }); ctl.enqueue('a'); ctl.enqueue('b'); ctl.close(); collect(rs).then(v => out.push(v)); 'x'" "x"
    "out.join()" "a|b"
    "out = []; let i = 0; collect(new ReadableStream({ pull(c) { if (i < 3) c.enqueue('p' + i++); else c.close(); } })).then(v => out.push(v)); 'x'" "x"
    "out.join()" "p0|p1|p2"
    "let c2; new ReadableStream({ start(x) { c2 = x; } }, { highWaterMark: 3 }); const a = [c2.desiredSize]; c2.enqueue(1); a.push(c2.desiredSize); c2.close(); a.push(c2.desiredSize); a.join()" "3,2,2"
    "out = []; new ReadableStream({ start(c) { c.error(new RangeError('x')); } }).getReader().read().catch(e => out.push(e.name)); 'x'" "x"
    "out.join()" "RangeError"
    "const r3 = new ReadableStream(); const rd = r3.getReader(); const l = [r3.locked]; rd.releaseLock(); l.push(r3.locked); try { r3.getReader(); r3.getReader(); } catch (e) { l.push(e.name); } l.join()" "true,false,TypeError"
    "out = []; let why; const r4 = new ReadableStream({ cancel(r) { why = r; } }); r4.cancel('because').then(() => r4.getReader().read()).then(r => out.push(why + r.done)); 'x'" "x"
    "out.join()" "becausetrue"
    "out = []; const [t1, t2] = new ReadableStream({ start(c) { c.enqueue('a'); c.enqueue('b'); c.close(); } }).tee(); collect(t1).then(v => collect(t2).then(w => out.push(v + '/' + w))); 'x'" "x"
    "out.join()" "a|b/a|b"
    "out = []; collect(ReadableStream.from(['x', 'y'])).then(v => out.push(v)); 'x'" "x"
    "out.join()" "x|y"
    "out = []; let canceled = false; const r5 = new ReadableStream({ pull(c) { c.enqueue('z'); }, cancel() { canceled = true; } }); (async () => { for await (const c of r5) break; out.push(canceled + ',' + r5.locked); })(); 'x'" "x"
    "out.join()" "true,false"
    "const e = []; for (const f of [() => new ReadableStream(null), () => new ReadableStream({ type: 'x' }), () => new ReadableStream({}, { highWaterMark: -1 }), () => new ReadableStreamDefaultController()]) { try { f(); e.push('ok'); } catch (x) { e.push(x.name); } } e.join()" "TypeError,TypeError,RangeError,TypeError"
    "const s = new CountQueuingStrategy({ highWaterMark: 4 }); s.highWaterMark + ',' + s.size() + ',' + new ByteLengthQueuingStrategy({ highWaterMark: 1 }).size(new Uint8Array(5))" "4,1,5"))

(deftest readable-byte-stream
  (js-all "<!doctype html><body></body>"
    *streams-helpers* "x"
    "out = []; (async () => { const rs = new ReadableStream({ type: 'bytes', start(c) { c.enqueue(new Uint8Array([1, 2, 3, 4, 5])); c.close(); } }); const r = rs.getReader({ mode: 'byob' }); let res = await r.read(new Uint8Array(2)); out.push(Array.from(res.value).join('.') + res.done); res = await r.read(new Uint8Array(4)); out.push(Array.from(res.value).join('.') + res.done); res = await r.read(new Uint8Array(4)); out.push(res.value.length + '' + res.done); })(); 'x'" "x"
    "out.join()" "1.2false,3.4.5false,0true"
    "out = []; new ReadableStream({ type: 'bytes', pull(c) { const v = c.byobRequest.view; v[0] = 9; v[1] = 8; c.byobRequest.respond(2); c.close(); } }).getReader({ mode: 'byob' }).read(new Uint8Array(4)).then(res => out.push(Array.from(res.value).join('.') + res.done)); 'x'" "x"
    "out.join()" "9.8false"
    "out = []; new ReadableStream({ type: 'bytes', autoAllocateChunkSize: 8, pull(c) { c.byobRequest.view[0] = 7; c.byobRequest.respond(1); c.close(); } }).getReader().read().then(res => out.push(res.value.constructor.name + res.value.length + res.value[0])); 'x'" "x"
    "out.join()" "Uint8Array17"
    "out = []; const [b1, b2] = new ReadableStream({ type: 'bytes', start(c) { c.enqueue(new Uint8Array([1, 2])); c.close(); } }).tee(); b1.getReader({ mode: 'byob' }).read(new Uint8Array(4)).then(r => collect(b2).then(v => out.push(Array.from(r.value).join('.') + '/' + v))); 'x'" "x"
    "out.join()" "1.2/1.2"))

(deftest streams-transfer-patched-then-and-realms
  (js-all "<!doctype html><body><iframe id=f></iframe></body>"
    *streams-helpers* "x"
    ;; the buffers given to enqueue() and read(view) are transferred (detached), not copied
    "out = []; (async () => { const rs = new ReadableStream({ type: 'bytes', start(c) { const ch = new Uint8Array([1, 2, 3]); c.enqueue(ch); out.push(ch.buffer.detached); c.close(); } }); const r = rs.getReader({ mode: 'byob' }); const v = new Uint8Array(new ArrayBuffer(8), 2, 4); const p = r.read(v); out.push(v.buffer.detached); const res = await p; out.push(res.value.byteOffset + ':' + res.value.byteLength + ':' + res.value.buffer.byteLength); })(); 'x'" "x"
    "out.join()" "true,true,2:3:8"
    ;; a Blob's bytes stay when it is read as a stream
    "out = []; const b = new Blob(['ab']); collect(b.stream()).then(() => b.text()).then(t => out.push(t)); 'x'" "x"
    "out.join()" "ab"
    ;; the streams do not call a patched Promise.prototype.then
    "out = []; const then = Promise.prototype.then; let calls = 0; Promise.prototype.then = function (...a) { calls++; return then.apply(this, a); }; const [t1, t2] = new ReadableStream({ start(c) { c.enqueue('a'); c.close(); } }).tee(); const r1 = t1.getReader(), r2 = t2.getReader(); r1.read(); r2.read(); new ReadableStream({ start(c) { c.enqueue(1); c.close(); } }).pipeTo(new WritableStream()); Promise.prototype.then = then; setTimeout(() => out.push(calls), 0); 'x'" "x"
    "out.join()" "0"
    ;; a reader of this realm on a stream of a frame, and the jobs the frame queues
    "out = []; const FW = f.contentWindow; const fs = new FW.ReadableStream({ start(c) { c.enqueue('z'); c.close(); } }); const fr = ReadableStream.prototype.getReader.call(fs); out.push(fr instanceof FW.ReadableStreamDefaultReader); fr.read().then(r => out.push(r.value + r.done)); const ts = new FW.TransformStream(); ts.readable.getReader().read().then(r => out.push(r.value)); ts.writable.getWriter().write('w'); 'x'" "x"
    "out.join()" "true,zfalse,w"))

(deftest writable-and-transform-streams
  (js-all "<!doctype html><body></body>"
    *streams-helpers* "x"
    "out = []; const got = []; new ReadableStream({ start(c) { c.enqueue(1); c.enqueue(2); c.close(); } }).pipeTo(new WritableStream({ write(ch) { got.push(ch); }, close() { got.push('closed'); } })).then(() => out.push(got.join())); 'x'" "x"
    "out.join()" "1,2,closed"
    "out = []; const ts = new TransformStream({ transform(ch, c) { c.enqueue(ch.toUpperCase()); }, flush(c) { c.enqueue('!'); } }); collect(new ReadableStream({ start(c) { c.enqueue('ab'); c.enqueue('cd'); c.close(); } }).pipeThrough(ts)).then(v => out.push(v)); 'x'" "x"
    "out.join()" "AB|CD|!"
    "out = []; const log = []; const w = new WritableStream({ write(c) { log.push('w' + c); return new Promise(r => setTimeout(r, 5)); }, close() { log.push('c'); } }, { highWaterMark: 2 }).getWriter(); log.push(w.desiredSize); w.write(1); log.push(w.desiredSize); w.write(2); w.write(3); log.push(w.desiredSize); w.close().then(() => { log.push(w.desiredSize); out.push(log.join()); }); 'x'" "x"
    "out.join()" "2,1,-1,w1,w2,w3,c,0"
    "out = []; let why; const ws = new WritableStream({ abort(r) { why = r; } }); ws.abort('stop').then(() => ws.getWriter().write(1)).catch(e => out.push(why + ':' + e)); 'x'" "x"
    "out.join()" "stop:stop"
    "out = []; const w2 = new WritableStream({ write() { throw new TypeError('bad'); } }).getWriter(); w2.write(1).catch(e => w2.closed.catch(e2 => out.push(e.message + e2.message))); 'x'" "x"
    "out.join()" "badbad"
    "out = []; const ac = new AbortController(); const p = new ReadableStream({ pull() { return new Promise(() => {}); } }).pipeTo(new WritableStream(), { signal: ac.signal }); ac.abort(); p.catch(e => out.push(e.name)); 'x'" "x"
    "out.join()" "AbortError"
    "out = []; const tes = new TextEncoderStream(); const tw = tes.writable.getWriter(); tw.write('\\u3042'); tw.write('\\ud83d'); tw.write('\\ude00'); tw.close(); collect(tes.readable).then(v => out.push(v)); 'x'" "x"
    "out.join()" "227.129.130|240.159.152.128"
    "out = []; const tds = new TextDecoderStream(); const dw = tds.writable.getWriter(); const bs = new TextEncoder().encode('\\u65e5\\u672c'); dw.write(bs.slice(0, 2)); dw.write(bs.slice(2)); dw.close(); collect(tds.readable).then(v => out.push(tds.encoding + ':' + (v === '\\u65e5\\u672c'))); 'x'" "x"
    "out.join()" "utf-8:true"))

(deftest bodies-as-streams
  (js-all "<!doctype html><body></body>"
    *streams-helpers* "x"
    ;; new Response(readableStream) reads the stream (it gave an empty body)
    "out = []; const enc = new TextEncoder(); new Response(new ReadableStream({ start(c) { c.enqueue(enc.encode('xy')); c.enqueue(enc.encode('z')); c.close(); } })).text().then(t => out.push(t)); 'x'" "x"
    "out.join()" "xyz"
    "out = []; const r = new Response('hello'); const b = r.body; const a = [b === r.body, b instanceof ReadableStream, r.bodyUsed]; b.getReader().read().then(c => { a.push(c.value.constructor.name, r.bodyUsed); return r.text(); }).catch(e => { a.push(e.name); out.push(a.join()); }); 'x'" "x"
    "out.join()" "true,true,false,Uint8Array,true,TypeError"
    "out = []; const r2 = new Response(new ReadableStream({ start(c) { c.enqueue(new Uint8Array([97, 98])); c.close(); } })); const r3 = r2.clone(); r2.text().then(t => r3.text().then(u => out.push(t + u + r2.bodyUsed))); 'x'" "x"
    "out.join()" "ababtrue"
    "out = []; new Response(new Blob(['blob', '!']).stream()).text().then(t => out.push(t)); 'x'" "x"
    "out.join()" "blob!"
    "out = []; fetch('data:text/plain,abc').then(r => { const rd = r.body.getReader(); return rd.read().then(c => rd.read().then(d => out.push(new TextDecoder().decode(c.value) + d.done))); }); 'x'" "x"
    "out.join()" "abctrue"
    "out = []; new Request('https://example.com/', { method: 'POST', body: new ReadableStream({ start(c) { c.enqueue(new Uint8Array([104, 105])); c.close(); } }), duplex: 'half' }).text().then(t => out.push(t)); 'x'" "x"
    "out.join()" "hi"
    ;; reading a body takes a task, as in browsers: the stream read first finishes first
    "out = []; let ctl; const rs = new ReadableStream({ start(c) { ctl = c; } }); ctl.enqueue('a'); ctl.close(); (async () => { const rd = rs.getReader(); let s = ''; for (;;) { const { done, value } = await rd.read(); if (done) break; s += value; } out.push('rs:' + s); })(); new Response(new ReadableStream({ start(c) { c.enqueue(new Uint8Array([120])); c.close(); } })).text().then(t => out.push('resp:' + t)); 'x'" "x"
    "out.join()" "rs:a,resp:x"))

(deftest compression-streams
  (js-all "<!doctype html><body></body>"
    "var out = []; var dec = (fmt, arr) => new Response(new Blob([new Uint8Array(arr)]).stream().pipeThrough(new DecompressionStream(fmt))).text(); var round = (fmt, s) => new Response(new Blob([s]).stream().pipeThrough(new CompressionStream(fmt)).pipeThrough(new DecompressionStream(fmt))).text(); 'x'" "x"
    ;; data that zlib compressed
    "dec('deflate', [120, 156, 203, 72, 205, 201, 201, 87, 200, 64, 39, 1, 104, 3, 8, 177]).then(t => out.push(t)); 'x'" "x"
    "dec('deflate-raw', [203, 72, 205, 201, 201, 87, 200, 64, 39, 1]).then(t => out.push(t)); 'x'" "x"
    "dec('gzip', [31, 139, 8, 0, 0, 0, 0, 0, 2, 255, 203, 72, 205, 201, 201, 87, 200, 64, 39, 1, 227, 81, 61, 141, 23, 0, 0, 0]).then(t => out.push(t)); 'x'" "x"
    "out.join()" "hello hello hello hello,hello hello hello hello,hello hello hello hello"
    ;; (more than one stored block of 65535 bytes)
    "out = []; (async () => { for (const f of ['gzip', 'deflate', 'deflate-raw']) { const t = await round(f, '\\u3042' + 'x'.repeat(70000)); out.push(t.length + t.slice(0, 2)); } out.push(await round('gzip', '') === ''); })(); 'x'" "x"
    "out.join()" "70001あx,70001あx,70001あx,true"
    "out = []; dec('gzip', [1, 2, 3]).catch(e => out.push(e.name)); 'x'" "x"
    "out.join()" "TypeError"
    ;; the output comes before the error of the bytes after the end
    "out = []; var ds = new DecompressionStream('deflate-raw'); var rd = ds.readable.getReader(); ds.writable.getWriter().write(new Uint8Array([203, 72, 205, 201, 201, 87, 200, 64, 39, 1, 7, 7])).catch(() => {}); rd.read().then(r => { out.push(r.value.length); return rd.read(); }).catch(e => out.push(e.name)); 'x'" "x"
    "out.join()" "23,TypeError"
    "try { new CompressionStream('zip') } catch (e) { e.name + typeof CompressionStream + typeof DecompressionStream }" "TypeErrorfunctionfunction"))

(deftest crypto-digest
  (js-all "<!doctype html><body></body>"
    "var out = []; var hex = (b) => [...new Uint8Array(b)].map(x => x.toString(16).padStart(2, '0')).join(''); (async () => { const d = new TextEncoder().encode('abc'); out.push(hex(await crypto.subtle.digest('SHA-256', d))); out.push(hex(await crypto.subtle.digest({ name: 'sha-1' }, d.buffer))); out.push(hex(await crypto.subtle.digest('SHA-256', new Uint8Array(56))).slice(0, 16)); try { await crypto.subtle.digest('MD5', d); } catch (e) { out.push(e.name); } })(); 'x'" "x"
    "out.join()" "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad,a9993e364706816aba3e25717850c26c9cd0d89d,d4817aa5497628e7,NotSupportedError"))

(deftest streams-webidl-details
  (js-all "<!doctype html><body><iframe></iframe></body>"
    *streams-helpers* "x"
    ;; the iterator's return() is named return; next() then return() without waiting
    "const it = new ReadableStream()[Symbol.asyncIterator](); Object.getPrototypeOf(it).return.name" "return"
    "out = []; let pulled = 0; const it2 = new ReadableStream({ pull(c) { c.enqueue(pulled++); } })[Symbol.asyncIterator](); Promise.all([it2.next(), it2.return('r')]).then(([a, b]) => out.push(a.value, b.value, b.done, pulled)); 'x'" "x"
    "out.join()" "0,r,true,2"
    ;; a signal of another realm, and something that is not a signal
    "out = []; const ac = new frames[0].AbortController(); const p = new ReadableStream({ pull() { return new Promise(() => {}); } }).pipeTo(new WritableStream(), { signal: ac.signal }); ac.abort(); p.catch(e => out.push(e.name)); new ReadableStream().pipeTo(new WritableStream(), { signal: Object.create(AbortSignal.prototype) }).catch(e => out.push(e.name)); 'x'" "x"
    "out.join()" "TypeError,AbortError"
    ;; controller.error() right after readable.cancel(): the cancel settles first
    "out = []; let tc; const ts = new TransformStream({ start(c) { tc = c; } }); ts.readable.cancel('c').then(() => out.push('ok'), e => out.push('rej:' + e)); tc.error('e'); ts.writable.getWriter().closed.catch(e => out.push('closed:' + e)); 'x'" "x"
    "out.sort().join()" "closed:e,ok"
    ;; WebIDL: members are enumerable, getters check their object
    "[Object.keys(ReadableStream.prototype).join(), Object.keys(ReadableStream).join()].join('/')" "locked,cancel,getReader,pipeThrough,pipeTo,tee,values/from"
    "try { ReadableStream.prototype.locked; 'no' } catch (e) { e.name }" "TypeError"))

(deftest streams-of-removed-frame
  ;; the promises of a removed frame's realm still settle (its microtasks
  ;; go to the page)
  (js-all "<!doctype html><body><iframe></iframe></body>"
    *streams-helpers* "x"
    "const f = document.querySelector('iframe'); const ts = new frames[0].TransformStream(); const rp = ts.readable.getReader().read(); const w = ts.writable.getWriter(); f.remove(); Promise.all([w.write('A'), rp]).then(([, r]) => out.push(r.value)); 'x'" "x"
    "out.join()" "A"))

(deftest streams-transferred
  ;; a transferred stream is a stream of the receiver that sends its chunks
  ;; over a MessageChannel; errors keep their DOMException
  (js-all "<!doctype html><body><iframe></iframe></body>"
    *streams-helpers* "x"
    "const rs = new ReadableStream({ start(c) { c.enqueue('a'); c.enqueue('b'); c.close(); } }); const t = structuredClone(rs, { transfer: [rs] }); const locked = rs.locked; collect(t).then(v => out.push(v + ',' + locked + ',' + (t instanceof ReadableStream))); 'x'" "x"
    "out.join()" "a|b,true,true"
    "out = []; const got = []; const ws = new WritableStream({ write(c) { got.push(c); }, close() { out.push(got.join()); } }); const w2 = structuredClone(ws, { transfer: [ws] }); const wr = w2.getWriter(); wr.write('x'); wr.write('y'); wr.close(); 'x'" "x"
    "out.join()" "x,y"
    "out = []; const ts = new TransformStream({ transform(c, ctl) { ctl.enqueue(c.toUpperCase()); } }); addEventListener('message', (m) => { const t2 = m.data; const w = t2.writable.getWriter(); w.write('q'); w.close(); collect(t2.readable).then(v => out.push(v)); }, { once: true }); postMessage(ts, '*', [ts]); 'x'" "x"
    "out.join()" "Q"
    "const e = []; const r2 = new ReadableStream(); r2.getReader(); try { structuredClone(r2, { transfer: [r2] }); } catch (x) { e.push(x.name); } const r3 = new ReadableStream(); try { structuredClone(r3); } catch (x) { e.push(x.name); } e.join()" "DataCloneError,DataCloneError"
    "out = []; const r4 = new ReadableStream({ start(c) { c.enqueue(() => 1); } }); const t4 = structuredClone(r4, { transfer: [r4] }); t4.getReader().read().catch(x => out.push(x.name + (x instanceof DOMException))); 'x'" "x"
    "out.join()" "DataCloneErrortrue"
    "const d = structuredClone(new frames[0].DOMException('m', 'AbortError')); [d instanceof DOMException, d.name, d.message, d.code].join()" "true,AbortError,m,20"))
