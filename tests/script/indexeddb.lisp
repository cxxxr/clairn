;;;; IndexedDB as scripts see it: opening and upgrading, object stores,
;;;; indexes, cursors, key ranges, transactions and the order of the events
;;;; (as Chrome gives them).

(defpackage :clairn-tests/script/indexeddb
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/support #:js #:make-test-window))

(in-package :clairn-tests/script/indexeddb)

(defmacro idb-script (window source)
  "Run SOURCE (the body of a function of OPEN, which opens a database with
an upgrade function, and DONE, which gives the result) and the event loop:
the string given to DONE."
  `(progn
     (js ,window ,(concatenate 'string
                               "globalThis.result = 'pending'; (() => {
const done = (v) => { result = String(v); };
const req = (r) => new Promise((ok, no) => { r.onsuccess = () => ok(r.result); r.onerror = () => no(r.error); });
const open = (name, version, upgrade) => new Promise((ok, no) => {
  const r = indexedDB.open(name, version);
  r.onupgradeneeded = (e) => upgrade && upgrade(r.result, r.transaction, e);
  r.onsuccess = () => ok(r.result); r.onerror = () => no(r.error); });
const fail = (e) => done('!' + (e && e.name));
" source "
})()"))
     (js ,window "result")))

(deftest idb-open-and-upgrade
  (let ((w (make-test-window "<p>")))
    (is-equal "object function true [object IDBFactory]"
              (js w "[typeof indexedDB, typeof IDBKeyRange, indexedDB instanceof IDBFactory, String(indexedDB)].join(' ')"))
    (is-equal "upgradeneeded 0 2,success 2 s"
              (idb-script w "const log = [];
const r = indexedDB.open('t-open', 2);
r.onupgradeneeded = (e) => { log.push(e.type + ' ' + e.oldVersion + ' ' + e.newVersion); r.result.createObjectStore('s'); };
r.onsuccess = () => { const db = r.result; log.push('success ' + db.version + ' ' + [...db.objectStoreNames]); db.close(); done(log); };"))
    (is-equal "!VersionError"
              (idb-script w "open('t-open', 1).then(done, fail);"))
    (is-equal "t-open 2"
              (idb-script w "indexedDB.databases().then((l) => done(l.filter((d) => d.name === 't-open').map((d) => d.name + ' ' + d.version)));"))
    (is-equal "versionchange,close-old,blocked?no,upgrade 2 3"
              (idb-script w "const log = [];
open('t-open').then((db) => {
  db.onversionchange = () => { log.push('versionchange'); db.close(); log.push('close-old'); };
  const r = indexedDB.open('t-open', 3);
  r.onblocked = () => log.push('blocked');
  r.onupgradeneeded = (e) => log.push('blocked?no', 'upgrade ' + e.oldVersion + ' ' + e.newVersion);
  r.onsuccess = () => { r.result.close(); done(log); };
});"))
    (is-equal "true 3"
              (idb-script w "const r = indexedDB.deleteDatabase('t-open');
r.onsuccess = (e) => done([r.result === undefined, e.oldVersion].join(' '));"))))

(deftest idb-records-and-keys
  (let ((w (make-test-window "<p>")))
    (is-equal "x,1,x|y|z,true,3,2"
              (idb-script w "open('t-rec', 1, (db) => { db.createObjectStore('s'); db.createObjectStore('auto', { keyPath: 'id', autoIncrement: true }); })
.then(async (db) => {
  const tx = db.transaction(['s', 'auto'], 'readwrite');
  const s = tx.objectStore('s'), a = tx.objectStore('auto');
  s.put('x', 1); s.put('y', 'k'); s.put('z', [1, 2]);
  const out = [];
  out.push(await req(s.get(1)));
  a.add({ v: 'p' }); const id = await req(a.add({ v: 'q' }));
  out.push(id - 1);
  out.push((await req(s.getAll())).join('|'));
  s.delete('k');
  out.push(await req(s.get('k')) === undefined);
  out.push(await req(s.count()) + 1);
  out.push((await req(a.get(2))).id);
  done(out); db.close();
}).catch(fail);"))
    ;; the order of keys: numbers < dates < strings < binaries < arrays
    (is-equal "-1 1 0 1 -1 1"
              (js w "[indexedDB.cmp(1, 2), indexedDB.cmp('a', 1), indexedDB.cmp([1], [1]), indexedDB.cmp(new Date(0), 99999),
indexedDB.cmp('a', new Uint8Array([0])), indexedDB.cmp([], 'z')].join(' ')"))
    (is-equal "!DataError"
              (js w "try { indexedDB.cmp({}, 1) } catch (e) { '!' + e.name }"))
    (is-equal "ConstraintError prevented"
              (idb-script w "open('t-rec').then((db) => {
  const tx = db.transaction('s', 'readwrite');
  const r = tx.objectStore('s').add('again', 1);
  r.onerror = (e) => { e.preventDefault(); };
  tx.oncomplete = () => { done(r.error.name + ' prevented'); db.close(); };
});"))
    (is-equal "x"
              (idb-script w "open('t-rec').then(async (db) => { done(await req(db.transaction('s').objectStore('s').get(1))); db.close(); });"))))

(deftest idb-index-cursor-range
  (let ((w (make-test-window "<p>")))
    (is-equal "2,3|2|a:1,b:2,c:3|c:3,b:2,a:1|ann,b|ConstraintError"
              (idb-script w "open('t-idx', 1, (db) => {
  const s = db.createObjectStore('people', { keyPath: 'id' });
  s.createIndex('name', 'name', { unique: true });
  s.createIndex('tags', 'tags', { multiEntry: true });
}).then(async (db) => {
  let tx = db.transaction('people', 'readwrite');
  const s = tx.objectStore('people');
  s.put({ id: 1, name: 'a', tags: ['x', 'y'] }); s.put({ id: 2, name: 'b', tags: ['y'] }); s.put({ id: 3, name: 'c', tags: [] });
  const out = [];
  out.push((await req(s.index('name').getAllKeys(IDBKeyRange.lowerBound('a', true)))).join(','));
  out.push(await req(s.index('tags').count('y')));
  const walk = (dir) => new Promise((ok) => { const l = []; const c = s.openCursor(null, dir);
    c.onsuccess = () => { const k = c.result; if (!k) return ok(l.join(',')); l.push(k.value.name + ':' + k.key); k.continue(); }; });
  out.push(await walk('next')); out.push(await walk('prev'));
  await new Promise((ok) => { const c = s.index('name').openCursor('a'); c.onsuccess = () => { const k = c.result; if (k) { const v = k.value; v.name = 'ann'; k.update(v); } ok(); }; });
  out.push((await req(s.index('name').getAll(IDBKeyRange.bound('ann', 'bob')))).map((p) => p.name).join(','));
  try { await req(s.add({ id: 4, name: 'b' })); } catch (e) { out.push(e.name); }
  done(out.join('|')); db.close();
}).catch(fail);"))))

(deftest idb-transactions
  (let ((w (make-test-window "<p>")))
    (is-equal "abort AbortError true"
              (idb-script w "open('t-tx', 1, (db) => db.createObjectStore('s')).then((db) => {
  const tx = db.transaction('s', 'readwrite');
  tx.objectStore('s').put(1, 'a');
  tx.onabort = () => {
    const r = db.transaction('s').objectStore('s').get('a');
    r.onsuccess = () => { done(['abort', tx.error && tx.error.name || 'AbortError', r.result === undefined].join(' ')); db.close(); };
  };
  tx.objectStore('s').put(2, 'b').onsuccess = () => tx.abort();
});"))
    (is-equal "TransactionInactiveError"
              (idb-script w "open('t-tx').then((db) => {
  const s = db.transaction('s').objectStore('s');
  setTimeout(() => { try { s.get(1); done('no'); } catch (e) { done(e.name); } db.close(); }, 0);
});"))
    ;; requests succeed in order, then complete; microtasks run between listeners
    (is-equal "r1,m1,r2,m2,complete"
              (idb-script w "open('t-tx').then((db) => {
  const log = [];
  const tx = db.transaction('s', 'readwrite'), s = tx.objectStore('s');
  s.put(1, 'x').onsuccess = () => { log.push('r1'); Promise.resolve().then(() => log.push('m1')); };
  s.put(2, 'y').onsuccess = () => { log.push('r2'); Promise.resolve().then(() => log.push('m2')); };
  tx.oncomplete = () => { log.push('complete'); done(log); db.close(); };
});"))
    (is-equal "1 2"
              (idb-script w "open('t-tx').then(async (db) => { const s = db.transaction('s').objectStore('s');
done([await req(s.get('x')), await req(s.get('y'))].join(' ')); db.close(); });"))
    ;; a timer runs while requests keep the transaction alive
    (is-equal "timer"
              (idb-script w "open('t-tx').then((db) => {
  const tx = db.transaction('s'); let spin = true;
  const again = () => { if (spin) tx.objectStore('s').get(0).onsuccess = again; };
  again();
  setTimeout(() => { spin = false; done('timer'); db.close(); }, 0);
});"))
    ;; after commit(), a failed request still aborts the transaction
    (is-equal "abort"
              (idb-script w "open('t-tx').then((db) => {
  const tx = db.transaction('s', 'readwrite');
  tx.objectStore('s').add(3, 'x');
  tx.commit();
  tx.oncomplete = () => { done('complete'); db.close(); };
  tx.onabort = () => { done('abort'); db.close(); };
});"))
    ;; the requests run in order with the changes to the schema
    (is-equal "a1,a2:ConstraintError,a3,complete"
              (idb-script w "const log = [];
const r = indexedDB.open('t-order', 1);
r.onupgradeneeded = () => {
  const db = r.result, s = db.createObjectStore('s');
  s.add({ a: 1 }, 1).onsuccess = () => log.push('a1');
  s.createIndex('i', 'a', { unique: true });
  const a2 = s.add({ a: 1 }, 2);
  a2.onerror = (e) => { log.push('a2:' + a2.error.name); e.preventDefault(); };
  s.deleteIndex('i');
  s.add({ a: 1 }, 3).onsuccess = () => log.push('a3');
  r.transaction.oncomplete = () => log.push('complete');
};
r.onsuccess = () => { done(log); r.result.close(); };"))
    ;; a cursor moves when the event of its request comes
    (is-equal "a a b"
              (idb-script w "open('t-cursor', 1, (db) => { const s = db.createObjectStore('s'); s.put(1, 'a'); s.put(2, 'b'); }).then((db) => {
  const r = db.transaction('s').objectStore('s').openCursor(); let first = true;
  r.onsuccess = () => {
    const c = r.result;
    if (first) { first = false; c.continue(); const k = c.key; Promise.resolve().then(() => { r.log = [k, c.key]; }); }
    else { done([...r.log, c.key].join(' ')); db.close(); }
  };
});"))
    ;; a put that fails does not use a number of the key generator
    (is-equal "1,2"
              (idb-script w "open('t-gen', 1, (db) => { const s = db.createObjectStore('s', { autoIncrement: true, keyPath: 'id' }); s.createIndex('u', 'u', { unique: true }); }).then((db) => {
  const tx = db.transaction('s', 'readwrite'), s = tx.objectStore('s'), keys = [];
  s.add({ u: 1 }).onsuccess = (e) => keys.push(e.target.result);
  s.add({ u: 1 }).onerror = (e) => e.preventDefault();
  s.add({ u: 2 }).onsuccess = (e) => keys.push(e.target.result);
  tx.oncomplete = () => { done(keys); db.close(); };
});"))))

(deftest idb-values
  (let ((w (make-test-window "<p>")))
    (is-equal "true 3 Map 2 ü true 1"
              (idb-script w "open('t-val', 1, (db) => db.createObjectStore('s')).then(async (db) => {
  const v = { d: new Date(5), a: [1, 2, 3], m: new Map([[1, 2]]), s: 'ü', u: new Uint8Array([1]) };
  v.self = v;
  const s = db.transaction('s', 'readwrite').objectStore('s');
  s.put(v, 1);
  const r = await req(s.get(1));
  done([r.d instanceof Date && r.d.getTime() === 5, r.a.length, r.m.constructor.name, r.m.get(1), r.s, r.self === r, r.u[0]].join(' '));
  db.close();
}).catch(fail);"))))

(deftest idb-keys-of-proxies-and-key-path-cycles
  (let ((w (make-test-window "<p>")))
    ;; a proxy of an array is not an Array exotic object: not a key
    (is-equal "!DataError 0"
              (js w "[(() => { try { indexedDB.cmp(new Proxy([1], {}), 1) } catch (e) { return '!' + e.name } })(),
indexedDB.cmp([1], [1])].join(' ')"))
    ;; a key path array that contains itself does not convert (no end, as
    ;; ECMA-262's join): RangeError, not the key path [\"\"]
    (is-equal "RangeError a"
              (idb-script w "open('t-loop', 1, (db) => {
  const loop = []; loop.push(loop);
  let r;
  try { db.createObjectStore('s', { keyPath: loop }); r = 'created'; } catch (e) { r = e.name; }
  const nested = [['a']];
  done(r + ' ' + db.createObjectStore('t', { keyPath: nested }).keyPath);
}).then((db) => db.close()).catch(fail);"))))

(deftest idb-platform-values
  (let ((w (make-test-window "<p>")))
    ;; the geometry objects and ImageData are serializable: structuredClone
    ;; and a store keep their interface and their data
    (is-equal "DOMRect 4 DOMPoint 7 DOMMatrix 5 ImageData 2 9"
              (js w "const c = structuredClone([new DOMRect(1, 2, 3, 4), new DOMPoint(7), new DOMMatrix([1, 0, 0, 1, 5, 6]), new ImageData(new Uint8ClampedArray([9, 0, 0, 0, 0, 0, 0, 0]), 2)]);
[c[0].constructor.name, c[0].height, c[1].constructor.name, c[1].x, c[2].constructor.name, c[2].e, c[3].constructor.name, c[3].width, c[3].data[0]].join(' ')"))
    (is-equal "true true 3 true 2 9"
              (idb-script w "open('t-platform', 1, (db) => db.createObjectStore('s')).then(async (db) => {
  const s = db.transaction('s', 'readwrite').objectStore('s');
  s.put({ r: new DOMRectReadOnly(0, 0, 3, 1), m: new DOMMatrix(), i: new ImageData(new Uint8ClampedArray([9, 0, 0, 0, 0, 0, 0, 0]), 2) }, 1);
  const v = await req(s.get(1));
  done([Object.getPrototypeOf(v.r) === DOMRectReadOnly.prototype, v.r instanceof DOMRectReadOnly, v.r.width,
        v.m.isIdentity, v.i.width, v.i.data[0]].join(' '));
  db.close();
}).catch(fail);"))))

(deftest idb-methods-of-another-realm
  ;; a method of IDBObjectStore.prototype of an iframe called on a store of
  ;; the page works as the one of the page (and makes a request of the page)
  (let ((w (make-test-window "<!doctype html><body><iframe id=f></iframe>")))
    (is-equal "true b 2 true"
              (idb-script w "const fw = document.getElementById('f').contentWindow;
const put = fw.IDBObjectStore.prototype.put, count = fw.IDBObjectStore.prototype.count;
open('t-realm', 1, (db) => db.createObjectStore('s')).then(async (db) => {
  const s = db.transaction('s', 'readwrite').objectStore('s');
  s.put('a', 1);
  const r = put.call(s, 'b', 2);
  const got = await req(s.get(2));
  const n = await req(count.call(s));
  done([r instanceof IDBRequest, got, n, Object.getPrototypeOf(r) !== fw.IDBRequest.prototype].join(' '));
  db.close();
}).catch(fail);"))))

(deftest idb-interfaces-have-the-webidl-shape
  ;; WebIDL (WPT IndexedDB/idlharness): the members are enumerable, the
  ;; constructors have length 0 (IDBVersionChangeEvent 1), an operation
  ;; counts its required arguments, the members and the on* properties
  ;; throw on the prototype, indexedDB is a getter of the window
  (let ((w (make-test-window "<p>")))
    (is-equal "true,true,true,0,1,1,0,1,0"
              (js w "const d = (o, k) => Object.getOwnPropertyDescriptor(o, k);
[d(IDBRequest.prototype, 'result').enumerable, d(IDBFactory.prototype, 'open').enumerable, d(IDBKeyRange, 'only').enumerable,
 IDBRequest.length, IDBVersionChangeEvent.length, indexedDB.open.length, IDBObjectStore.prototype.getAll.length,
 IDBObjectStore.prototype.put.length, IDBCursor.prototype.continue.length].join()"))
    (is-equal "TypeError,TypeError,TypeError,function"
              (js w "const t = (f) => { try { f(); return 'no' } catch (e) { return e.name } };
[t(() => IDBRequest.prototype.onsuccess), t(() => IDBTransaction.prototype.oncomplete), t(() => indexedDB.deleteDatabase.call(null, 'x')),
 typeof Object.getOwnPropertyDescriptor(window, 'indexedDB').get].join()"))
    (is-equal "TypeError"
              (idb-script w "indexedDB.databases.call({}).then(() => done('no'), (e) => done(e.name));"))))

(deftest idb-databases-resolves-in-a-task
  ;; IndexedDB: databases() resolves from a task, after the microtasks
  ;; (WPT idbfactory-origin-isolation awaits it in the head, then uses the body)
  (let ((w (make-test-window "<p>")))
    (is-equal "micro,task"
              (idb-script w "const log = []; indexedDB.databases().then(() => { log.push('task'); done(log); }); Promise.resolve().then(() => log.push('micro'));"))))

(deftest idb-transactions-of-a-frame-become-inactive
  ;; the cleanup of a microtask checkpoint deactivates the transactions that
  ;; a frame made, whose microtasks the page runs (WPT idb-partitioned-coverage)
  (let ((w (make-test-window "<!doctype html><body><iframe id=f></iframe>")))
    (is-equal "TransactionInactiveError"
              (idb-script w "const fw = document.getElementById('f').contentWindow;
const r = fw.indexedDB.open('t-frame-inactive', 1);
r.onupgradeneeded = () => r.result.createObjectStore('s');
r.onsuccess = () => { const s = r.result.transaction('s').objectStore('s');
  setTimeout(() => { try { s.openKeyCursor(); done('active') } catch (e) { done(e.name) } r.result.close(); }, 0); };"))))
