// IndexedDB (W3C Indexed Database API 3.0): the IDB* interfaces on top of
// the store of src/script/indexeddb.lisp ($host.idb*).  The prelude
// evaluates this the first time a script uses indexedDB or an IDB* name and
// calls it with $host and P, what it needs of the prelude; it returns the
// globals.  scripts/gen-script-prelude turns this file into
// indexeddb-source.lisp.
//
// Keys go to the store encoded as strings that compare as the keys do
// (encodeKey); values go serialized (serialize), after structuredClone.
// The state that the connections to a database share, in every realm (the
// connections, the queue of open and delete requests, the transactions), is
// a plain object that the store keeps ($host.idbShared); the steps that
// touch it use only its plain fields and the functions in it.
//
// The events of requests and transactions are fired by tasks that
// $host.idbQueueEvent queues: BEFORE runs first (it may run the operation
// of the request and give the type of the event, or false for none), then
// the listeners, with the microtasks after each one, then AFTER with
// whether a listener threw and whether the event was canceled.
(function ($host, P) {
  "use strict";
  const G = globalThis;
  const { DOMException, EventTarget } = P;
  const TOKEN = {};
  const illegal = () => { throw new TypeError("Illegal constructor"); };
  const err = (name, message) => new DOMException(message, name);
  const isObj = (x) => (typeof x === "object" && x !== null) || typeof x === "function";
  const hasOwn = (o, k) => Object.prototype.hasOwnProperty.call(o, k);
  const toStr = (x) => `${x}`;
  // the internal slots of the objects of this realm; OWNERS (shared by the
  // realms) gives the methods of the realm of an object (IMPL, see the end)
  const ownSlots = new WeakMap();
  // (without a prototype: the map outlives the realm that made it, and must
  // not keep that realm alive)
  const owners = $host.idbOwners(() => Object.setPrototypeOf(new WeakMap(), null));
  const { get: wmGet, set: wmSet, has: wmHas } = WeakMap.prototype;
  const impl = {};
  const slotsOf = { get: (o) => ownSlots.get(o), set: (o, s) => { ownSlots.set(o, s); wmSet.call(owners, o, impl); } };
  const slot = (o, kind) => {
    const s = isObj(o) && slotsOf.get(o);
    if (!s || (kind && s.kind !== kind && !(kind === "request" && s.kind === "open"))) throw new TypeError("Illegal invocation");
    return s;
  };
  const make = (C, s) => { const o = Object.create(C.prototype); slotsOf.set(o, s); s.obj = o; return o; };
  const makeTarget = (C, s) => { const o = new C(TOKEN); slotsOf.set(o, s); s.obj = o; return o; };
  const MAX_KEY = 9007199254740992;   // 2^53

  // ---- keys: number "1", date "2", string "3", binary "4", array "5";
  // strings, binaries and arrays end with a space, numbers are 16 digits
  const HEX = [];
  for (let i = 0; i < 256; i++) HEX.push((i < 16 ? "0" : "") + i.toString(16));
  const f64 = new Float64Array(1), u8 = new Uint8Array(f64.buffer);
  const LE = new Uint8Array(new Uint16Array([1]).buffer)[0] === 1;
  const encodeNumber = (n) => {
    f64[0] = n === 0 ? 0 : n;
    const neg = (u8[LE ? 7 : 0] & 0x80) !== 0;
    let s = "";
    for (let i = 0; i < 8; i++) {
      const b = u8[LE ? 7 - i : i];
      s += HEX[neg ? 255 - b : (i === 0 ? b | 0x80 : b)];
    }
    return s;
  };
  const decodeNumber = (s, at) => {
    const neg = (parseInt(s.substr(at, 2), 16) & 0x80) === 0;
    for (let i = 0; i < 8; i++) {
      const b = parseInt(s.substr(at + 2 * i, 2), 16);
      u8[LE ? 7 - i : i] = neg ? 255 - b : (i === 0 ? b & 0x7f : b);
    }
    return f64[0];
  };
  const byteLength = Object.getOwnPropertyDescriptor(ArrayBuffer.prototype, "byteLength").get;
  const detachedGetter = (Object.getOwnPropertyDescriptor(ArrayBuffer.prototype, "detached") || {}).get;
  const isDetached = (buffer) => detachedGetter ? detachedGetter.call(buffer) : false;
  const dateTime = Date.prototype.getTime;
  const isArrayBuffer = (v) => { try { byteLength.call(v); return true; } catch (e) { return false; } };
  const isDate = (v) => { try { dateTime.call(v); return true; } catch (e) { return false; } };
  // the bytes of a buffer source (a copy), or null when it is detached
  const sourceBytes = (v) => {
    if (ArrayBuffer.isView(v)) {
      if (isDetached(v.buffer)) return null;
      return new Uint8Array(v.buffer, v.byteOffset, v.byteLength).slice();
    }
    if (isDetached(v)) return null;
    return new Uint8Array(v).slice();
  };
  // the encoding of the key that V is, or null when it is not one
  const encodeKey = (v, seen) => {
    if (typeof v === "number") return Number.isNaN(v) ? null : "1" + encodeNumber(v);
    if (typeof v === "string") {
      let s = "3";
      for (let i = 0; i < v.length; i++) { const c = v.charCodeAt(i); s += HEX[c >> 8] + HEX[c & 255]; }
      return s + " ";
    }
    if (!isObj(v)) return null;
    // (an Array exotic object: not a proxy of one)
    if ($host.idbIsArray(v)) {
      if (seen.includes(v)) return null;
      seen.push(v);
      const n = v.length;
      let s = "5";
      for (let i = 0; i < n; i++) {
        if (!hasOwn(v, i)) return null;
        const k = encodeKey(v[i], seen);
        if (k === null) return null;
        s += k;
      }
      return s + " ";
    }
    if (ArrayBuffer.isView(v) || isArrayBuffer(v)) {
      const bytes = sourceBytes(v);
      if (bytes === null) return null;
      let s = "4";
      for (let i = 0; i < bytes.length; i++) s += HEX[bytes[i]];
      return s + " ";
    }
    if (isDate(v)) {
      const t = dateTime.call(v);
      return Number.isNaN(t) ? null : "2" + encodeNumber(t);
    }
    return null;
  };
  let at = 0;
  const readKey = (s) => {
    const tag = s[at++];
    if (tag === "1" || tag === "2") {
      const n = decodeNumber(s, at);
      at += 16;
      return tag === "1" ? n : new Date(n);
    }
    if (tag === "3") {
      const end = s.indexOf(" ", at);
      let out = "";
      for (let i = at; i < end; i += 4) out += String.fromCharCode(parseInt(s.substr(i, 4), 16));
      at = end + 1;
      return out;
    }
    if (tag === "4") {
      const end = s.indexOf(" ", at);
      const bytes = new Uint8Array((end - at) / 2);
      for (let i = 0; i < bytes.length; i++) bytes[i] = parseInt(s.substr(at + 2 * i, 2), 16);
      at = end + 1;
      return bytes.buffer;
    }
    const a = [];
    while (s[at] !== " ") define(a, a.length, readKey(s));
    at++;
    return a;
  };
  const decodeKey = (s) => { at = 0; return readKey(s); };
  const toKey = (v, message) => {
    const k = encodeKey(v, []);
    if (k === null) throw err("DataError", message || "The parameter is not a valid key.");
    return k;
  };
  const cmpEnc = (a, b) => a < b ? -1 : a > b ? 1 : 0;

  // ---- values: structuredClone, then a JSON text of the clone (all ASCII)
  const clone = P.structuredClone;
  const b64 = (bytes) => $host.base64url(bytes);
  const unb64 = (s) => s.length ? new Uint8Array($host.base64urlDecode(s)) : new Uint8Array(0);
  const typedNames = ["Int8Array", "Uint8Array", "Uint8ClampedArray", "Int16Array", "Uint16Array", "Int32Array",
    "Uint32Array", "Float32Array", "Float64Array", "BigInt64Array", "BigUint64Array", "Float16Array", "DataView"];
  const tagOf = Object.prototype.toString;
  const serialize = (root) => {
    const ids = new Map();
    let next = 0;
    const enc = (v) => {
      switch (typeof v) {
        case "string": case "boolean": return v;
        case "number": return Number.isFinite(v) && !Object.is(v, -0) ? v : ["N", Object.is(v, -0) ? "-0" : String(v)];
        case "undefined": return ["U"];
        case "bigint": return ["I", String(v)];
      }
      if (v === null) return null;
      if (ids.has(v)) return ["R", ids.get(v)];
      const id = next++;
      ids.set(v, id);
      const props = (keys) => { const p = []; for (const k of keys) p.push(k, enc(v[k])); return p; };
      if (Array.isArray(v)) return ["A", id, v.length, props(Object.keys(v))];
      if (v instanceof Date) return ["D", id, dateTime.call(v)];
      if (v instanceof RegExp) return ["X", id, v.source, v.flags];
      if (isArrayBuffer(v)) return ["B", id, b64(new Uint8Array(v))];
      if (ArrayBuffer.isView(v)) {
        const name = tagOf.call(v).slice(8, -1);
        return ["V", id, name, enc(v.buffer), v.byteOffset, name === "DataView" ? v.byteLength : v.length];
      }
      if (v instanceof Map) { const p = []; for (const [k, x] of v) p.push(enc(k), enc(x)); return ["M", id, p]; }
      if (v instanceof Set) { const p = []; for (const x of v) p.push(enc(x)); return ["S", id, p]; }
      if (v instanceof Error) return ["E", id, String(v.name), hasOwn(v, "message") ? String(v.message) : null];
      if (v instanceof Boolean) return ["W", id, "b", Boolean.prototype.valueOf.call(v)];
      if (v instanceof Number) return ["W", id, "n", enc(Number.prototype.valueOf.call(v))];
      if (v instanceof String) return ["W", id, "s", String.prototype.valueOf.call(v)];
      if (typeof BigInt === "function" && v instanceof BigInt) return ["W", id, "i", String(BigInt.prototype.valueOf.call(v))];
      const key = P.cryptoKeySlots(v);
      if (key) return ["K", id, enc({ type: key.type, extractable: key.extractable, algorithm: key.algorithm, usages: key.usages, data: key.data })];
      if (v instanceof P.File) return ["F", id, v.type, b64(v._bytes), v.name, v.lastModified];
      if (v instanceof P.Blob) return ["F", id, v.type, b64(v._bytes)];
      if (v instanceof P.FileList) return ["L", id, Array.from(v, enc)];
      if (typeof WebAssembly === "object" && v instanceof WebAssembly.Module) throw err("DataCloneError", "A WebAssembly.Module could not be stored.");
      const parts = P.platformParts(v);
      if (parts) return ["P", id, parts[0], enc(parts[1])];
      return ["O", id, props(Object.keys(v))];
    };
    return JSON.stringify(enc(root)).replace(/[\u007f-￿]/g, (c) => "\\u" + HEX[c.charCodeAt(0) >> 8] + HEX[c.charCodeAt(0) & 255]);
  };
  const define = (o, k, v) => Object.defineProperty(o, k, { value: v, writable: true, enumerable: true, configurable: true });
  const deserialize = (text) => {
    const refs = [];
    const dec = (x) => {
      if (!Array.isArray(x)) return x;
      switch (x[0]) {
        case "U": return undefined;
        case "N": return Number(x[1]);
        case "I": return BigInt(x[1]);
        case "R": return refs[x[1]];
        case "A": {
          const a = new Array(x[2]);
          refs[x[1]] = a;
          const p = x[3];
          for (let i = 0; i < p.length; i += 2) define(a, p[i], dec(p[i + 1]));
          return a;
        }
        case "O": {
          const o = {};
          refs[x[1]] = o;
          const p = x[2];
          for (let i = 0; i < p.length; i += 2) define(o, p[i], dec(p[i + 1]));
          return o;
        }
        case "D": return (refs[x[1]] = new Date(x[2]));
        case "X": return (refs[x[1]] = new RegExp(x[2], x[3]));
        case "B": return (refs[x[1]] = unb64(x[2]).buffer);
        case "V": {
          const buffer = dec(x[3]);
          const C = G[x[2]] || Uint8Array;
          return (refs[x[1]] = new C(buffer, x[4], x[5]));
        }
        case "M": {
          const m = new Map();
          refs[x[1]] = m;
          for (let i = 0; i < x[2].length; i += 2) m.set(dec(x[2][i]), dec(x[2][i + 1]));
          return m;
        }
        case "S": {
          const s = new Set();
          refs[x[1]] = s;
          for (const e of x[2]) s.add(dec(e));
          return s;
        }
        case "E": {
          const C = { EvalError, RangeError, ReferenceError, SyntaxError, TypeError, URIError }[x[2]] || Error;
          const e = x[3] === null ? new C() : new C(x[3]);
          return (refs[x[1]] = e);
        }
        case "W": {
          const v = x[3];
          return (refs[x[1]] = Object(x[2] === "n" ? dec(v) : x[2] === "i" ? BigInt(v) : v));
        }
        case "K": {
          refs[x[1]] = null;
          const s = dec(x[2]);
          return (refs[x[1]] = P.makeCryptoKey(s.type, s.extractable, s.algorithm, s.usages, s.data));
        }
        case "F": {
          const f = x.length > 4 ? new P.File([], x[4], { type: x[2], lastModified: x[5] }) : new P.Blob([], { type: x[2] });
          f._bytes = unb64(x[3]);
          return (refs[x[1]] = f);
        }
        case "L": return (refs[x[1]] = P.fileList(x[2].map(dec)));
        case "P": return (refs[x[1]] = P.platformMake(x[2], dec(x[3])));
      }
      return undefined;
    };
    return dec(JSON.parse(text));
  };

  // ---- key paths
  const identifier = /^[A-Za-z_$ª-￿][\w$ª-￿]*$/;
  const validPath = (p) => p === "" || p.split(".").every((x) => identifier.test(x));
  const validKeyPath = (kp) => Array.isArray(kp) ? kp.length > 0 && kp.every(validPath) : validPath(kp);
  // (DOMString or sequence<DOMString>)
  // (an array that contains itself, at any depth, converts with no end:
  // Array.prototype.join has no cycle detection in ECMA-262, and the
  // conversion runs out of stack where the join of the engine, as V8's,
  // would give "" for the repeat)
  const joinsItself = (a) => {
    if (!Array.isArray(a)) return false;
    const path = [a], next = [0];
    while (path.length) {
      const top = path[path.length - 1], i = next[next.length - 1];
      if (i >= top.length) { path.pop(); next.pop(); continue; }
      next[next.length - 1] = i + 1;
      const x = top[i];
      if (Array.isArray(x)) {
        if (path.includes(x)) return true;
        path.push(x); next.push(0);
      }
    }
    return false;
  };
  const toKeyPathItem = (x) => {
    if (joinsItself(x)) throw new RangeError("Maximum call stack size exceeded");
    return toStr(x);
  };
  const toKeyPath = (kp) => isObj(kp) && typeof kp[Symbol.iterator] === "function" ? Array.from(kp, toKeyPathItem) : toStr(kp);
  const FAIL = {};
  const evalPath = (value, kp) => {
    if (Array.isArray(kp)) {
      const r = [];
      for (const p of kp) { const v = evalPath(value, p); if (v === FAIL) return FAIL; r.push(v); }
      return r;
    }
    if (kp === "") return value;
    for (const id of kp.split(".")) {
      if ((typeof value === "string" || Array.isArray(value)) && id === "length") value = value.length;
      else if (value instanceof P.Blob && (id === "size" || id === "type")) value = value[id];
      else if (value instanceof P.File && (id === "name" || id === "lastModified")) value = value[id];
      else if (value instanceof P.File && id === "lastModifiedDate") value = new Date(value.lastModified);
      else {
        if (!isObj(value) || !hasOwn(value, id)) return FAIL;
        value = value[id];
      }
    }
    return value;
  };
  // the encoded key at KP in VALUE: FAIL, null (not a key), a string; for a
  // multiEntry index an array of strings
  const extractKey = (value, kp, multiEntry) => {
    const r = evalPath(value, kp);
    if (r === FAIL) return FAIL;
    if (multiEntry && Array.isArray(r)) {
      const keys = [];
      for (let i = 0; i < r.length; i++) {
        if (!hasOwn(r, i)) continue;
        const k = encodeKey(r[i], [r]);
        if (k !== null && !keys.includes(k)) keys.push(k);
      }
      return keys;
    }
    return encodeKey(r, []);
  };
  const canInject = (value, kp) => {
    const ids = kp.split(".");
    ids.pop();
    for (const id of ids) {
      if (!isObj(value)) return false;
      if (!hasOwn(value, id)) return true;
      value = value[id];
    }
    return isObj(value);
  };
  const inject = (value, kp, key) => {
    const ids = kp.split(".");
    const last = ids.pop();
    for (const id of ids) {
      if (!hasOwn(value, id)) define(value, id, {});
      value = value[id];
    }
    define(value, last, key);
  };
  const keyPathValue = (kp) => Array.isArray(kp) ? kp.slice() : kp;

  // ---- DOMStringList
  class DOMStringList {
    constructor() { illegal(); }
    get length() { return slot(this, "list").names.length; }
    item(i) { const n = slot(this, "list").names; i = i >>> 0; return i < n.length ? n[i] : null; }
    contains(s) { return slot(this, "list").names.includes(toStr(s)); }
    *[Symbol.iterator]() { yield* slot(this, "list").names; }
  }
  const stringList = (names) => {
    const l = make(DOMStringList, { kind: "list", names: names.slice().sort((a, b) => a < b ? -1 : a > b ? 1 : 0) });
    slotsOf.get(l).names.forEach((n, i) => Object.defineProperty(l, i, { value: n, enumerable: true }));
    return l;
  };

  // ---- IDBKeyRange
  const arity = (args, n, method) => {
    if (args.length < n) throw new TypeError("Failed to execute '" + method + "' on 'IDBKeyRange': " + n + " argument" + (n > 1 ? "s" : "") + " required, but only " + args.length + " present.");
  };
  class IDBKeyRange {
    constructor(tok) { if (tok !== TOKEN) illegal(); }
    get lower() { const s = slot(this, "range"); return s.l === null ? undefined : decodeKey(s.l); }
    get upper() { const s = slot(this, "range"); return s.u === null ? undefined : decodeKey(s.u); }
    get lowerOpen() { return slot(this, "range").lo; }
    get upperOpen() { return slot(this, "range").uo; }
    includes(key) {
      const s = slot(this, "range");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'includes' on 'IDBKeyRange': 1 argument required, but only 0 present.");
      const k = toKey(key);
      if (s.l !== null && (k < s.l || (s.lo && k === s.l))) return false;
      if (s.u !== null && (k > s.u || (s.uo && k === s.u))) return false;
      return true;
    }
    static only(v) { arity(arguments, 1, "only"); const k = toKey(v); return newRange(k, k, false, false); }
    static lowerBound(v, open = false) { arity(arguments, 1, "lowerBound"); return newRange(toKey(v), null, !!open, true); }
    static upperBound(v, open = false) { arity(arguments, 1, "upperBound"); return newRange(null, toKey(v), true, !!open); }
    static bound(l, u, lo = false, uo = false) {
      arity(arguments, 2, "bound");
      const a = toKey(l), b = toKey(u);
      if (a > b || (a === b && (lo || uo))) throw err("DataError", "The lower key is greater than the upper key.");
      return newRange(a, b, !!lo, !!uo);
    }
  }
  const newRange = (l, u, lo, uo) => { const r = new IDBKeyRange(TOKEN); slotsOf.set(r, { kind: "range", l, u, lo, uo }); return r; };
  // a range { l, u, lo, uo } (encoded) of a query
  const toRange = (q, nullDisallowed) => {
    if (q instanceof IDBKeyRange) return slot(q, "range");
    if (q === undefined || q === null) {
      if (nullDisallowed) throw err("DataError", "No key or key range specified.");
      return { l: null, u: null, lo: false, uo: false };
    }
    const k = toKey(q);
    return { l: k, u: k, lo: false, uo: false };
  };
  // bounds for $host.idbEntries: [lower, lowerOpen, upper, upperOpen]
  const storeBounds = (r) => [r.l === null ? "" : r.l, r.l === null ? false : r.lo,
                              r.u === null ? "~" : r.u, r.u === null ? false : r.uo];
  const indexBounds = (r) => [r.l === null ? "" : r.lo ? r.l + "~" : r.l, r.l !== null && r.lo,
                              r.u === null ? "~" : r.uo ? r.u : r.u + "~", r.u !== null && r.uo];
  const maxLower = (b, l, lo) => l > b[0] ? [l, lo, b[2], b[3]] : l === b[0] ? [l, lo || b[1], b[2], b[3]] : b;
  const minUpper = (b, u, uo) => u < b[2] ? [b[0], b[1], u, uo] : u === b[2] ? [b[0], b[1], u, uo || b[3]] : b;

  // ---- events
  const queueEvent = (target, type, options, before, after) =>
    $host.idbQueueEvent(target, type, options.iface || "Event", !!options.bubbles, !!options.cancelable,
                        options.fields || null, before || null, after || null);
  const versionEvent = (oldVersion, newVersion) => ({ iface: "IDBVersionChangeEvent", fields: { oldVersion, newVersion } });

  // ---- IDBRequest, IDBOpenDBRequest
  class IDBRequest extends EventTarget {
    constructor(tok) { if (tok !== TOKEN) illegal(); super(); }
    get result() { const s = slot(this, "request"); if (!s.done) throw err("InvalidStateError", "The request has not finished."); return s.result; }
    get error() { const s = slot(this, "request"); if (!s.done) throw err("InvalidStateError", "The request has not finished."); return s.error; }
    get source() { const s = slot(this, "request"); return s.source ? s.source.obj : null; }
    get transaction() { const s = slot(this, "request"); return s.tx ? s.tx.obj : null; }
    get readyState() { return slot(this, "request").done ? "done" : "pending"; }
  }
  $host.setHandlers(IDBRequest.prototype, ["success", "error"]);
  class IDBOpenDBRequest extends IDBRequest {}
  $host.setHandlers(IDBOpenDBRequest.prototype, ["blocked", "upgradeneeded"]);
  const newRequest = (source, tx) => {
    const s = { kind: "request", done: false, result: undefined, error: null, source, tx };
    makeTarget(IDBRequest, s);
    if (tx) $host.idbSetParent(s.obj, tx.obj);
    return s;
  };

  // ---- the shared state of a database
  const sharedOf = (origin, name) => $host.idbShared(origin, name, () => ({ origin, name, connections: [], queue: [], txs: [], waiters: [] }));
  const forgetIfIdle = (shared) => {
    if (!shared.connections.length && !shared.queue.length && !shared.txs.length && !shared.waiters.length)
      $host.idbForgetShared(shared.origin, shared.name);
  };
  const REALM = {};
  const enqueue = (shared, item) => { item.realm = REALM; shared.queue.push(item); if (shared.queue.length === 1) item.run(); };
  const dequeue = (shared) => { shared.queue.shift(); if (shared.queue.length) shared.queue[0].run(); else forgetIfIdle(shared); };
  // the connections of this realm, closed when its window is left
  const realmConnections = [];
  const touched = new Set();
  $host.idbOnDestroy(() => {
    for (const c of realmConnections.splice(0)) {
      for (const t of c.txs.slice()) if (live(t)) abortTx(t, err("AbortError", "The connection was closed."));
      c.closePending = c.rec.closePending = c.rec.closed = true;
      const i = c.shared.connections.indexOf(c.rec);
      if (i >= 0) c.shared.connections.splice(i, 1);
    }
    for (const shared of touched) {
      shared.txs = shared.txs.filter((r) => r.realm !== REALM);
      const head = shared.queue[0];
      shared.queue = shared.queue.filter((item) => item.realm !== REALM);
      shared.waiters = shared.waiters.filter((w) => w.realm !== REALM);
      if (shared.queue.length && shared.queue[0] !== head) shared.queue[0].run();
      notifyWaiters(shared);
      schedule(shared);
      forgetIfIdle(shared);
    }
  });
  const notifyWaiters = (shared) => { const w = shared.waiters.splice(0); for (const f of w) f(); };
  const overlap = (a, b) => { for (const x of a) if (b.includes(x)) return true; return false; };
  const schedule = (shared) => {
    for (let i = 0; i < shared.txs.length; i++) {
      const t = shared.txs[i];
      if (t.started) continue;
      // (a transaction of a connection starts after the open request has
      // its result)
      let ok = !(t.conn && t.conn.opening);
      for (let j = 0; j < i && ok; j++) {
        const e = shared.txs[j];
        if (overlap(e.scope, t.scope) && (e.mode !== "readonly" || t.mode !== "readonly")) ok = false;
      }
      if (ok) { t.started = true; t.start(); }
    }
  };
  // when the connections other than CONN are closed (after versionchange
  // and blocked), run PROCEED
  const whenOthersClosed = (shared, conn, oldVersion, newVersion, request) => new Promise((proceed) => {
    const open = () => shared.connections.filter((c) => c !== conn && !c.closed);
    for (const c of open()) if (!c.closePending) c.versionchange(oldVersion, newVersion);
    $host.queueTask(() => {
      if (!open().length) { proceed(); return; }
      queueEvent(request.obj, "blocked", versionEvent(oldVersion, newVersion), null, () => {
        const check = () => { if (open().length) shared.waiters.push(check); else proceed(); };
        check.realm = REALM;
        check();
      });
    });
  });

  // ---- IDBFactory
  class IDBFactory {
    constructor(tok) { if (tok !== TOKEN) illegal(); }
    open(name, version) {
      if (arguments.length < 1) throw new TypeError("Failed to execute 'open' on 'IDBFactory': 1 argument required, but only 0 present.");
      name = toStr(name);
      if (version !== undefined) {
        let n = Number(version);
        if (!Number.isFinite(n) || (n = Math.trunc(n)) < 0 || n > 9007199254740991)
          throw new TypeError("Failed to execute 'open' on 'IDBFactory': Value is outside the 'unsigned long long' value range.");
        if (n === 0) throw new TypeError("Failed to execute 'open' on 'IDBFactory': The version provided must not be 0.");
        version = n;
      }
      const origin = checkOrigin("open");
      const shared = sharedOf(origin, name);
      touched.add(shared);
      const rs = { kind: "open", done: false, result: undefined, error: null, source: null, tx: null };
      makeTarget(IDBOpenDBRequest, rs);
      enqueue(shared, { run: () => $host.queueTask(() => openDatabase(rs, origin, name, version, shared)) });
      return rs.obj;
    }
    deleteDatabase(name) {
      if (arguments.length < 1) throw new TypeError("Failed to execute 'deleteDatabase' on 'IDBFactory': 1 argument required, but only 0 present.");
      name = toStr(name);
      const origin = checkOrigin("deleteDatabase");
      const shared = sharedOf(origin, name);
      touched.add(shared);
      const rs = { kind: "open", done: false, result: undefined, error: null, source: null, tx: null };
      makeTarget(IDBOpenDBRequest, rs);
      enqueue(shared, { run: () => $host.queueTask(() => deleteDatabase(rs, origin, name, shared)) });
      return rs.obj;
    }
    databases() {
      let origin;
      try { origin = checkOrigin("databases"); } catch (e) { return Promise.reject(e); }
      // (as they were before the upgrades that run)
      const list = [];
      for (const [name, version] of $host.idbDatabases(origin)) {
        const shared = $host.idbShared(origin, name, null);
        const v = shared && shared.upgradeFrom !== undefined ? shared.upgradeFrom : version;
        if (v > 0) list.push({ name, version: v });
      }
      // (the promise is resolved by a task, as the steps run in parallel)
      return new Promise((resolve) => $host.queueTask(() => resolve(list)));
    }
    cmp(a, b) {
      if (arguments.length < 2) throw new TypeError("Failed to execute 'cmp' on 'IDBFactory': 2 arguments required, but only " + arguments.length + " present.");
      return cmpEnc(toKey(a), toKey(b));
    }
  }
  const checkOrigin = (method) => {
    const origin = $host.idbOrigin();
    if (origin === "null") throw err("SecurityError", "Failed to execute '" + method + "' on 'IDBFactory': access to the Indexed Database API is denied in this context.");
    return origin;
  };
  const openDatabase = (rs, origin, name, version, shared) => {
    const current = $host.idbVersion(origin, name);
    const old = current === null ? 0 : current;
    const v = version === undefined ? (old === 0 ? 1 : old) : version;
    if (old > v) {
      fireRequestError(rs, err("VersionError", "The requested version (" + v + ") is less than the existing version (" + old + ")."), () => dequeue(shared));
      return;
    }
    const conn = newConnection(origin, name, shared);
    if (old === v) {
      queueEvent(rs.obj, "success", {}, () => { rs.done = true; rs.result = conn.obj; }, () => dequeue(shared));
      return;
    }
    whenOthersClosed(shared, conn.rec, old, v, rs).then(() => $host.queueTask(() => upgrade(rs, conn, old, v, shared)));
  };
  const fireRequestError = (rs, error, then) =>
    queueEvent(rs.obj, "error", { bubbles: true, cancelable: true },
               () => { rs.done = true; rs.result = undefined; rs.error = error; }, then);
  const deleteDatabase = (rs, origin, name, shared) => {
    const current = $host.idbVersion(origin, name);
    const old = current === null ? 0 : current;
    const finish = () => {
      $host.idbDeleteDb(origin, name);
      queueEvent(rs.obj, "success", versionEvent(old, null), () => { rs.done = true; rs.result = undefined; }, () => dequeue(shared));
    };
    if (current === null) finish();
    else whenOthersClosed(shared, null, old, null, rs).then(() => $host.queueTask(finish));
  };

  // ---- IDBDatabase (a connection)
  const loadMeta = (origin, name) => {
    const meta = new Map();
    const m = $host.idbMeta(origin, name);
    if (m) for (const [sname, kp, auto, indexes] of m[1]) {
      const store = { name: sname, keyPath: JSON.parse(kp), autoIncrement: auto, indexes: new Map(), deleted: false };
      for (const [iname, ikp, unique, multiEntry] of indexes)
        store.indexes.set(iname, { name: iname, keyPath: JSON.parse(ikp), unique, multiEntry, deleted: false });
      meta.set(sname, store);
    }
    return meta;
  };
  const newConnection = (origin, name, shared) => {
    const c = { kind: "db", origin, name, shared, version: $host.idbVersion(origin, name) || 0, meta: loadMeta(origin, name),
                closePending: false, txs: [], upgradeTx: null };
    makeTarget(IDBDatabase, c);
    c.rec = {
      closePending: false, closed: false,
      versionchange: (oldVersion, newVersion) =>
        queueEvent(c.obj, "versionchange", versionEvent(oldVersion, newVersion), () => !c.closePending ? undefined : false),
    };
    shared.connections.push(c.rec);
    realmConnections.push(c);
    return c;
  };
  const checkClosed = (c) => {
    if (c.closePending && !c.rec.closed && c.txs.length === 0) {
      c.rec.closed = true;
      const i = c.shared.connections.indexOf(c.rec);
      if (i >= 0) c.shared.connections.splice(i, 1);
      const j = realmConnections.indexOf(c);
      if (j >= 0) realmConnections.splice(j, 1);
      notifyWaiters(c.shared);
      forgetIfIdle(c.shared);
    }
  };
  const closeConnection = (c) => { c.closePending = true; c.rec.closePending = true; checkClosed(c); };
  const storeNames = (c) => [...c.meta.keys()];

  class IDBDatabase extends EventTarget {
    constructor(tok) { if (tok !== TOKEN) illegal(); super(); }
    get name() { return slot(this, "db").name; }
    get version() { return slot(this, "db").version; }
    get objectStoreNames() { return stringList(storeNames(slot(this, "db"))); }
    close() { closeConnection(slot(this, "db")); }
    transaction(names, mode = "readonly", options = {}) {
      const c = slot(this, "db");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'transaction' on 'IDBDatabase': 1 argument required, but only 0 present.");
      const list = typeof names !== "string" && isObj(names) && typeof names[Symbol.iterator] === "function" ? Array.from(names, toStr) : [toStr(names)];
      mode = toStr(mode);
      if (mode !== "readonly" && mode !== "readwrite" && mode !== "versionchange")
        throw new TypeError("Failed to execute 'transaction' on 'IDBDatabase': The provided value '" + mode + "' is not a valid enum value of type IDBTransactionMode.");
      const durability = options && options.durability !== undefined ? toStr(options.durability) : "default";
      if (!["default", "strict", "relaxed"].includes(durability))
        throw new TypeError("Failed to execute 'transaction' on 'IDBDatabase': The provided value '" + durability + "' is not a valid enum value of type IDBTransactionDurability.");
      if (c.upgradeTx && c.upgradeTx.state !== "finished") throw err("InvalidStateError", "Failed to execute 'transaction' on 'IDBDatabase': A version change transaction is running.");
      if (c.closePending) throw err("InvalidStateError", "Failed to execute 'transaction' on 'IDBDatabase': The database connection is closing.");
      const scope = [];
      for (const n of list) {
        if (!c.meta.has(n)) throw err("NotFoundError", "Failed to execute 'transaction' on 'IDBDatabase': One of the specified object stores was not found.");
        if (!scope.includes(n)) scope.push(n);
      }
      if (!scope.length) throw err("InvalidAccessError", "Failed to execute 'transaction' on 'IDBDatabase': The transaction scope must not be empty.");
      if (mode === "versionchange") throw new TypeError("Failed to execute 'transaction' on 'IDBDatabase': The mode provided ('versionchange') is not one of 'readonly' or 'readwrite'.");
      const t = newTransaction(c, mode, scope.sort(), durability);
      $host.idbAfterCheckpoint(() => deactivate(t));
      c.shared.txs.push(t.rec);
      schedule(c.shared);
      return t.obj;
    }
    createObjectStore(name, options = {}) {
      const c = slot(this, "db");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'createObjectStore' on 'IDBDatabase': 1 argument required, but only 0 present.");
      name = toStr(name);
      const kpIn = options === null || options === undefined ? undefined : options.keyPath;
      const keyPath = kpIn === undefined || kpIn === null ? null : toKeyPath(kpIn);
      const autoIncrement = !!(options && options.autoIncrement);
      const t = upgradeOf(c, "createObjectStore");
      if (t.state !== "active") throw err("TransactionInactiveError", "Failed to execute 'createObjectStore' on 'IDBDatabase': The transaction is not active.");
      if (keyPath !== null && !validKeyPath(keyPath)) throw err("SyntaxError", "Failed to execute 'createObjectStore' on 'IDBDatabase': The keyPath option is not a valid key path.");
      if (c.meta.has(name)) throw err("ConstraintError", "Failed to execute 'createObjectStore' on 'IDBDatabase': An object store with the specified name already exists.");
      if (autoIncrement && (keyPath === "" || Array.isArray(keyPath)))
        throw err("InvalidAccessError", "Failed to execute 'createObjectStore' on 'IDBDatabase': The autoIncrement option was set but the keyPath option was empty or an array.");
      $host.idbCreateStore(t.id, c.origin, c.name, name, JSON.stringify(keyPath), autoIncrement);
      const meta = { name, keyPath, autoIncrement, indexes: new Map(), deleted: false };
      c.meta.set(name, meta);
      t.created.push(meta);
      return storeObject(t, meta);
    }
    deleteObjectStore(name) {
      const c = slot(this, "db");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'deleteObjectStore' on 'IDBDatabase': 1 argument required, but only 0 present.");
      name = toStr(name);
      const t = upgradeOf(c, "deleteObjectStore");
      if (t.state !== "active") throw err("TransactionInactiveError", "Failed to execute 'deleteObjectStore' on 'IDBDatabase': The transaction is not active.");
      const meta = c.meta.get(name);
      if (!meta) throw err("NotFoundError", "Failed to execute 'deleteObjectStore' on 'IDBDatabase': The specified object store was not found.");
      $host.idbDeleteStore(t.id, c.origin, c.name, name);
      c.meta.delete(name);
      meta.deleted = true;
      for (const i of meta.indexes.values()) i.deleted = true;
      meta.indexes = new Map();
    }
  }
  $host.setHandlers(IDBDatabase.prototype, ["abort", "close", "error", "versionchange"]);
  const upgradeOf = (c, method) => {
    const t = c.upgradeTx;
    // (it is the upgrade transaction until the open request has its result)
    if (!t || t.upgradeOver) throw err("InvalidStateError", "Failed to execute '" + method + "' on 'IDBDatabase': The database is not running a version change transaction.");
    return t;
  };

  // ---- IDBTransaction
  const newTransaction = (c, mode, scope, durability, openRequest) => {
    const t = { kind: "tx", conn: c, mode, scope, durability, state: "active", id: null, requests: [], inFlight: null,
                error: null, stores: new Map(), created: [], openRequest: openRequest || null };
    makeTarget(IDBTransaction, t);
    $host.idbSetParent(t.obj, c.obj);
    t.rec = { mode, scope, started: false, realm: REALM, conn: openRequest ? null : c, start: () => { t.id = $host.idbBegin(); pump(t); } };
    c.txs.push(t);
    return t;
  };
  const deactivate = (t) => {
    if (t.state === "active") t.state = "inactive";
    pump(t);
  };
  const live = (t) => t.state !== "finished";
  const finishTx = (t) => {
    const shared = t.conn.shared;
    const i = shared.txs.indexOf(t.rec);
    if (i >= 0) shared.txs.splice(i, 1);
    const j = t.conn.txs.indexOf(t);
    if (j >= 0) t.conn.txs.splice(j, 1);
    schedule(shared);
    forgetIfIdle(shared);
  };
  // run the next request of T, or commit T when it has none and is not active
  // The operations of the requests run as soon as the transaction has
  // started, in order (so in order with the changes to the schema of an
  // upgrade, which are made at once); the events of their results come one
  // by one, each in a task of its own.  An abort undoes them all.
  // a result that is made when its event comes
  class Delivery { constructor(deliver) { this.deliver = deliver; } }
  const execute = (t) => {
    if (!t.rec.started || !live(t)) return;
    for (const r of t.requests) {
      if (r.ran || !r.op) continue;
      r.ran = true;
      try { r.result = r.op(); } catch (e) { r.error = e; }
    }
  };
  // fire the event of the next request of T, or commit T when it has none
  // and is not active
  const pump = (t) => {
    execute(t);
    if (!t.rec.started || t.inFlight || !live(t)) return;
    const r = t.requests.shift();
    if (!r) {
      if (t.state !== "active") commit(t);
      return;
    }
    if (r.abortWith) { abortTx(t, r.abortWith); return; }
    t.inFlight = r;
    const rs = r.request;
    queueEvent(rs.obj, "success", {}, () => {
      if (!live(t) || t.inFlight !== r) return false;
      r.delivered = true;
      rs.done = true;
      rs.result = r.error ? undefined : r.result instanceof Delivery ? r.result.deliver() : r.result;
      rs.error = r.error || null;
      if (t.state === "inactive") t.state = "active";
      return r.error ? "error" : undefined;
    }, (threw, canceled) => {
      if (t.inFlight === r) t.inFlight = null;
      if (live(t)) {
        if (t.state === "active") t.state = "inactive";
        // (after commit(), only an exception does not abort it)
        if (threw && t.state !== "committing") abortTx(t, err("AbortError", "Uncaught exception in event handler."));
        else if (r.error && !canceled) abortTx(t, r.error);
      }
      pump(t);
    });
  };
  // a request of T for OP
  const addRequest = (t, source, op, request) => {
    const rs = request || newRequest(source, t);
    t.requests.push({ request: rs, op, ran: false, result: undefined, error: null });
    pump(t);
    return rs;
  };
  const commit = (t) => {
    if (t.commitQueued) return;
    t.commitQueued = true;
    t.state = "committing";
    queueEvent(t.obj, "complete", {}, () => {
      if (t.state !== "committing") return false;
      t.state = "finished";
      t.upgradeOver = true;
      $host.idbEnd(t.id, false);
      if (t.openRequest) delete t.conn.shared.upgradeFrom;
      finishTx(t);
      return undefined;
    }, () => {
      if (t.state !== "finished" || t.error) return;
      checkClosed(t.conn);
      if (t.openRequest) upgradeDone(t, true);
    });
  };
  const abortTx = (t, error) => {
    if (!live(t)) return;
    if (t.id !== null) $host.idbEnd(t.id, true);
    t.state = "finished";
    t.error = error;
    if (t.openRequest) delete t.conn.shared.upgradeFrom;
    const c = t.conn;
    if (t.openRequest) {
      // the connection goes back to what the database was
      const v = $host.idbVersion(c.origin, c.name);
      c.version = v === null ? 0 : v;
      for (const m of t.created) {
        m.deleted = true;
        for (const i of m.indexes.values()) i.deleted = true;
        m.indexes = new Map();
      }
      c.meta = new Map();
      for (const e of t.snapshot)
        for (const i of e.meta.indexes.values()) if (!e.indexes.some(([x]) => x === i)) i.deleted = true;
      for (const e of t.snapshot) {
        e.meta.name = e.name;
        e.meta.deleted = false;
        e.meta.indexes = new Map();
        for (const [i, name] of e.indexes) { i.name = name; i.deleted = false; e.meta.indexes.set(name, i); }
        c.meta.set(e.name, e.meta);
      }
    }
    const pending = (t.inFlight ? [t.inFlight] : []).concat(t.requests).filter((r) => r.request && !r.delivered);
    t.inFlight = null;
    t.requests = [];
    for (const r of pending) {
      const rs = r.request;
      queueEvent(rs.obj, "error", { bubbles: true, cancelable: true },
                 () => { rs.done = true; rs.result = undefined; rs.error = err("AbortError", "The transaction was aborted, so the request cannot be fulfilled."); });
    }
    finishTx(t);
    // (in its listeners, the database has no upgrade transaction)
    queueEvent(t.obj, "abort", { bubbles: true }, () => { t.upgradeOver = true; }, () => {
      if (t.openRequest) upgradeDone(t, false);
      else checkClosed(c);
    });
  };

  class IDBTransaction extends EventTarget {
    constructor(tok) { if (tok !== TOKEN) illegal(); super(); }
    get objectStoreNames() { const t = slot(this, "tx"); return stringList(t.openRequest ? storeNames(t.conn) : t.scope); }
    get mode() { const t = slot(this, "tx"); return t.openRequest ? "versionchange" : t.mode; }
    get durability() { return slot(this, "tx").durability; }
    get db() { return slot(this, "tx").conn.obj; }
    get error() { return slot(this, "tx").error; }
    objectStore(name) {
      const t = slot(this, "tx");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'objectStore' on 'IDBTransaction': 1 argument required, but only 0 present.");
      name = toStr(name);
      if (!live(t)) throw err("InvalidStateError", "Failed to execute 'objectStore' on 'IDBTransaction': The transaction has finished.");
      const meta = t.conn.meta.get(name);
      if (!meta || (!t.openRequest && !t.scope.includes(name)))
        throw err("NotFoundError", "Failed to execute 'objectStore' on 'IDBTransaction': The specified object store was not found.");
      return storeObject(t, meta);
    }
    commit() {
      const t = slot(this, "tx");
      if (t.state !== "active") throw err("InvalidStateError", "Failed to execute 'commit' on 'IDBTransaction': The transaction is not active.");
      t.state = "committing";
      pump(t);
    }
    abort() {
      const t = slot(this, "tx");
      if (t.state === "committing" || t.state === "finished") throw err("InvalidStateError", "Failed to execute 'abort' on 'IDBTransaction': The transaction has finished.");
      abortTx(t, null);
    }
  }
  $host.setHandlers(IDBTransaction.prototype, ["abort", "complete", "error"]);

  // ---- upgrades
  const upgrade = (rs, conn, old, v, shared) => {
    const t = newTransaction(conn, "versionchange", [], "default", rs);
    t.scope = t.rec.scope = ["\u0000all"];
    t.snapshot = [];
    conn.upgradeTx = t;
    conn.opening = true;
    t.rec.started = true;
    t.id = $host.idbBegin();
    $host.idbCreateDb(t.id, conn.origin, conn.name);
    $host.idbSetVersion(t.id, conn.origin, conn.name, v);
    conn.meta = loadMeta(conn.origin, conn.name);
    for (const meta of conn.meta.values())
      t.snapshot.push({ meta, name: meta.name, indexes: [...meta.indexes.values()].map((i) => [i, i.name]) });
    conn.version = v;
    shared.upgradeFrom = old;
    shared.txs.push(t.rec);
    t.state = "inactive";
    queueEvent(rs.obj, "upgradeneeded", versionEvent(old, v), () => {
      rs.done = true; rs.result = conn.obj; rs.tx = t; rs.error = null;
      if (live(t)) t.state = "active";
    }, (threw) => {
      if (live(t)) {
        if (t.state === "active") t.state = "inactive";
        if (threw) abortTx(t, err("AbortError", "Uncaught exception in event handler."));
      }
      pump(t);
    });
  };
  // the upgrade transaction T is done: the open request succeeds or fails
  const upgradeDone = (t, committed) => {
    const rs = t.openRequest, c = t.conn;
    rs.tx = null;
    t.upgradeOver = true;
    delete c.shared.upgradeFrom;
    if (committed && !c.closePending) {
      queueEvent(rs.obj, "success", {}, () => { rs.done = true; rs.result = c.obj; c.opening = false; },
                 () => { schedule(c.shared); dequeue(c.shared); });
    } else {
      closeConnection(c);
      const error = err("AbortError", committed ? "The connection was closed." : "Version change transaction was aborted in upgradeneeded event handler.");
      queueEvent(rs.obj, "error", { bubbles: true, cancelable: true },
                 () => { rs.done = true; rs.result = undefined; rs.error = error; c.opening = false; },
                 () => { schedule(c.shared); dequeue(c.shared); });
    }
  };

  // ---- IDBObjectStore
  const storeObject = (t, meta) => {
    let s = t.stores.get(meta);
    if (!s) {
      s = { kind: "store", tx: t, meta, indexes: new Map() };
      make(IDBObjectStore, s);
      t.stores.set(meta, s);
    }
    return s.obj;
  };
  const checkStore = (s, method, write) => {
    if (s.meta.deleted) throw err("InvalidStateError", "Failed to execute '" + method + "' on 'IDBObjectStore': The object store has been deleted.");
    if (s.tx.state !== "active") throw err("TransactionInactiveError", "Failed to execute '" + method + "' on 'IDBObjectStore': The transaction is not active.");
    if (write && s.tx.mode === "readonly") throw err("ReadOnlyError", "Failed to execute '" + method + "' on 'IDBObjectStore': The transaction is read-only.");
  };
  const db = (t) => [t.conn.origin, t.conn.name];
  // StructuredSerializeForStorage, with the transaction inactive meanwhile
  const cloneForStorage = (t, value) => {
    const state = t.state;
    t.state = "inactive";
    let c;
    try { c = clone(value); } finally { t.state = state; }
    // (what the storage cannot hold, such as a WebAssembly.Module, throws a DataCloneError)
    serialize(c);
    return c;
  };
  const toCount = (count, method) => {
    if (count === undefined) return 0;
    const n = Number(count);
    if (!Number.isFinite(n) || n < 0 || n > 4294967295)
      throw new TypeError("Failed to execute '" + method + "': Value is outside the 'unsigned long' value range.");
    return Math.trunc(n);
  };
  const directions = ["next", "nextunique", "prev", "prevunique"];
  const toDirection = (d, method) => {
    d = d === undefined ? "next" : toStr(d);
    if (!directions.includes(d)) throw new TypeError("Failed to execute '" + method + "': The provided value '" + d + "' is not a valid enum value of type IDBCursorDirection.");
    return d;
  };
  // getAll(query, count) or getAll({query, count, direction})
  const getAllArgs = (q, count, method) => {
    if (isObj(q) && !(q instanceof IDBKeyRange) && encodeKey(q, []) === null && !Array.isArray(q) && !ArrayBuffer.isView(q) && !isArrayBuffer(q) && !isDate(q)) {
      const range = toRange(q.query, false);
      return { range, count: toCount(q.count, method), direction: toDirection(q.direction, method) };
    }
    return { range: toRange(q, false), count: toCount(count, method), direction: "next" };
  };
  // the index keys of VALUE for the indexes of the store META: [[name, [keys]]...]
  const indexKeys = (meta, value) => {
    const out = [];
    for (const i of meta.indexes.values()) {
      const k = extractKey(value, i.keyPath, i.multiEntry);
      if (k === FAIL || k === null) continue;
      out.push([i.name, Array.isArray(k) ? k : [k]]);
    }
    return out;
  };
  // store VALUE (a clone) in the store S under KEY (encoded, or null)
  const storeRecord = (s, value, key, noOverwrite) => {
    const t = s.tx, m = s.meta, [o, n] = db(t);
    let current;
    if (m.autoIncrement) {
      current = $host.idbCurrent(o, n, m.name);
      if (key === null) {
        if (current > MAX_KEY) throw err("ConstraintError", "Key generator overflow.");
        key = "1" + encodeNumber(current);
        $host.idbSetCurrent(t.id, o, n, m.name, current + 1);
        if (m.keyPath !== null) inject(value, m.keyPath, current);
      } else if (key[0] === "1") {
        const k = Math.floor(Math.min(decodeNumber(key, 1), MAX_KEY));
        // (past 2^53, k + 1 is k: the generator is used up)
        if (k >= current) $host.idbSetCurrent(t.id, o, n, m.name, k >= MAX_KEY ? MAX_KEY + 2 : k + 1);
      }
    }
    const e = $host.idbPut(t.id, o, n, m.name, key, serialize(value), noOverwrite, indexKeys(m, value));
    // (a record that is not stored leaves the key generator as it was)
    if (e && m.autoIncrement) $host.idbSetCurrent(t.id, o, n, m.name, current);
    if (e) throw err(e, noOverwrite && e === "ConstraintError" && $host.idbCount(o, n, m.name, null, key, false, key, false)
                       ? "Key already exists in the object store." : "Unable to add key to index: at least one key does not satisfy the uniqueness requirements.");
    return decodeKey(key);
  };
  const putOrAdd = (s, value, key, keyGiven, noOverwrite, method) => {
    checkStore(s, method, true);
    const m = s.meta;
    if (m.keyPath !== null && keyGiven)
      throw err("DataError", "Failed to execute '" + method + "' on 'IDBObjectStore': The object store uses in-line keys and the key parameter was provided.");
    if (m.keyPath === null && !m.autoIncrement && !keyGiven)
      throw err("DataError", "Failed to execute '" + method + "' on 'IDBObjectStore': The object store uses out-of-line keys and has no key generator and the key parameter was not provided.");
    let k = null;
    if (keyGiven) k = toKey(key, "Failed to execute '" + method + "' on 'IDBObjectStore': The parameter is not a valid key.");
    const copy = cloneForStorage(s.tx, value);
    if (m.keyPath !== null) {
      const kk = extractKey(copy, m.keyPath, false);
      if (kk === null) throw err("DataError", "Failed to execute '" + method + "' on 'IDBObjectStore': Evaluating the object store's key path yielded a value that is not a valid key.");
      if (kk === FAIL) {
        if (!m.autoIncrement) throw err("DataError", "Failed to execute '" + method + "' on 'IDBObjectStore': Evaluating the object store's key path did not yield a value.");
        if (!canInject(copy, m.keyPath)) throw err("DataError", "Failed to execute '" + method + "' on 'IDBObjectStore': A generated key could not be inserted into the value.");
      } else k = kk;
    }
    return addRequest(s.tx, s, () => storeRecord(s, copy, k, noOverwrite)).obj;
  };
  // the entries of the store S (or of its index I) in R: a flat array
  const entries = (s, i, r, reverse, count, values) => {
    const [o, n] = db(s.tx);
    const b = i ? indexBounds(r) : storeBounds(r);
    return $host.idbEntries(o, n, s.meta.name, i ? i.meta.name : null, b[0], b[1], b[2], b[3], reverse, count, values);
  };
  const countIn = (s, i, r) => {
    const [o, n] = db(s.tx);
    const b = i ? indexBounds(r) : storeBounds(r);
    return $host.idbCount(o, n, s.meta.name, i ? i.meta.name : null, b[0], b[1], b[2], b[3]);
  };
  // getAll and the like of S (or its index I): what is "value", "key"
  // (the primary key), "record"
  const getAllOp = (s, i, a, what) => () => {
    const reverse = a.direction === "prev" || a.direction === "prevunique";
    const unique = a.direction.endsWith("unique") && i;
    const e = entries(s, i, a.range, reverse, unique ? 0 : a.count, what !== "key");
    const stride = (i ? 2 : 1) + (what !== "key" ? 1 : 0);
    const out = [];
    let last = null;
    for (let j = 0; j < e.length && (!a.count || out.length < a.count); j += stride) {
      if (unique) {
        if (e[j] === last) continue;
        last = e[j];
      }
      const pk = i ? e[j + 1] : e[j];
      if (what === "value") out.push(deserialize(e[j + stride - 1]));
      else if (what === "key") out.push(decodeKey(pk));
      else out.push(newRecord(decodeKey(e[j]), decodeKey(pk), deserialize(e[j + stride - 1])));
    }
    if (unique && reverse) {
      // (prevunique gives the first record of each key)
      return getAllOp(s, i, { range: a.range, count: 0, direction: "next" }, what)().filter((x, j, all) => true) && prevUnique(s, i, a, what);
    }
    return out;
  };
  const prevUnique = (s, i, a, what) => {
    const e = entries(s, i, a.range, false, 0, what !== "key");
    const stride = 2 + (what !== "key" ? 1 : 0);
    const firsts = [];
    for (let j = 0; j < e.length; j += stride) if (j === 0 || e[j] !== e[j - stride]) firsts.push(j);
    firsts.reverse();
    const out = [];
    for (const j of a.count ? firsts.slice(0, a.count) : firsts) {
      if (what === "value") out.push(deserialize(e[j + 2]));
      else if (what === "key") out.push(decodeKey(e[j + 1]));
      else out.push(newRecord(decodeKey(e[j]), decodeKey(e[j + 1]), deserialize(e[j + 2])));
    }
    return out;
  };
  class IDBRecord {
    constructor() { illegal(); }
    get key() { return slot(this, "record").key; }
    get primaryKey() { return slot(this, "record").primaryKey; }
    get value() { return slot(this, "record").value; }
  }
  const newRecord = (key, primaryKey, value) => make(IDBRecord, { kind: "record", key, primaryKey, value });

  class IDBObjectStore {
    constructor() { illegal(); }
    get name() { return slot(this, "store").meta.name; }
    set name(value) {
      const s = slot(this, "store"), t = s.tx;
      value = toStr(value);
      if (!t.openRequest) throw err("InvalidStateError", "Failed to set the 'name' property on 'IDBObjectStore': The object store's transaction is not a version change transaction.");
      if (s.meta.deleted) throw err("InvalidStateError", "Failed to set the 'name' property on 'IDBObjectStore': The object store has been deleted.");
      if (t.state !== "active") throw err("TransactionInactiveError", "Failed to set the 'name' property on 'IDBObjectStore': The transaction is not active.");
      if (s.meta.name === value) return;
      if (t.conn.meta.has(value)) throw err("ConstraintError", "Failed to set the 'name' property on 'IDBObjectStore': An object store with the specified name already exists.");
      $host.idbRenameStore(t.id, t.conn.origin, t.conn.name, s.meta.name, value);
      t.conn.meta.delete(s.meta.name);
      s.meta.name = value;
      t.conn.meta.set(value, s.meta);
    }
    get keyPath() { const s = slot(this, "store"); if (!("keyPathValue" in s)) s.keyPathValue = keyPathValue(s.meta.keyPath); return s.keyPathValue; }
    get indexNames() { const s = slot(this, "store"); return stringList(s.meta.deleted && !s.tx.openRequest ? [] : [...s.meta.indexes.keys()]); }
    get transaction() { return slot(this, "store").tx.obj; }
    get autoIncrement() { return slot(this, "store").meta.autoIncrement; }
    put(value, key) {
      const s = slot(this, "store");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'put' on 'IDBObjectStore': 1 argument required, but only 0 present.");
      return putOrAdd(s, value, key, arguments.length > 1 && key !== undefined, false, "put");
    }
    add(value, key) {
      const s = slot(this, "store");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'add' on 'IDBObjectStore': 1 argument required, but only 0 present.");
      return putOrAdd(s, value, key, arguments.length > 1 && key !== undefined, true, "add");
    }
    delete(query) {
      const s = slot(this, "store");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'delete' on 'IDBObjectStore': 1 argument required, but only 0 present.");
      checkStore(s, "delete", true);
      const r = toRange(query, true);
      return addRequest(s.tx, s, () => {
        const [o, n] = db(s.tx), b = storeBounds(r);
        $host.idbDeleteRange(s.tx.id, o, n, s.meta.name, b[0], b[1], b[2], b[3]);
        return undefined;
      }).obj;
    }
    clear() {
      const s = slot(this, "store");
      checkStore(s, "clear", true);
      return addRequest(s.tx, s, () => {
        const [o, n] = db(s.tx);
        $host.idbDeleteRange(s.tx.id, o, n, s.meta.name, "", false, "~", false);
        return undefined;
      }).obj;
    }
    get(query) {
      const s = slot(this, "store");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'get' on 'IDBObjectStore': 1 argument required, but only 0 present.");
      checkStore(s, "get");
      const r = toRange(query, true);
      return addRequest(s.tx, s, () => { const e = entries(s, null, r, false, 1, true); return e.length ? deserialize(e[1]) : undefined; }).obj;
    }
    getKey(query) {
      const s = slot(this, "store");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'getKey' on 'IDBObjectStore': 1 argument required, but only 0 present.");
      checkStore(s, "getKey");
      const r = toRange(query, true);
      return addRequest(s.tx, s, () => { const e = entries(s, null, r, false, 1, false); return e.length ? decodeKey(e[0]) : undefined; }).obj;
    }
    getAll(query, count) {
      const s = slot(this, "store");
      checkStore(s, "getAll");
      const a = getAllArgs(query, count, "getAll");
      return addRequest(s.tx, s, getAllOp(s, null, a, "value")).obj;
    }
    getAllKeys(query, count) {
      const s = slot(this, "store");
      checkStore(s, "getAllKeys");
      const a = getAllArgs(query, count, "getAllKeys");
      return addRequest(s.tx, s, getAllOp(s, null, a, "key")).obj;
    }
    getAllRecords(options = {}) {
      const s = slot(this, "store");
      checkStore(s, "getAllRecords");
      const a = { range: toRange(options && options.query, false), count: toCount(options && options.count, "getAllRecords"),
                  direction: toDirection(options && options.direction, "getAllRecords") };
      return addRequest(s.tx, s, getAllOp(s, null, a, "record")).obj;
    }
    count(query) {
      const s = slot(this, "store");
      checkStore(s, "count");
      const r = toRange(query, false);
      return addRequest(s.tx, s, () => countIn(s, null, r)).obj;
    }
    openCursor(query, direction) {
      const s = slot(this, "store");
      checkStore(s, "openCursor");
      const r = toRange(query, false);
      return openCursor(s, null, r, toDirection(direction, "openCursor"), false);
    }
    openKeyCursor(query, direction) {
      const s = slot(this, "store");
      checkStore(s, "openKeyCursor");
      const r = toRange(query, false);
      return openCursor(s, null, r, toDirection(direction, "openKeyCursor"), true);
    }
    index(name) {
      const s = slot(this, "store");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'index' on 'IDBObjectStore': 1 argument required, but only 0 present.");
      name = toStr(name);
      if (s.meta.deleted) throw err("InvalidStateError", "Failed to execute 'index' on 'IDBObjectStore': The object store has been deleted.");
      if (!live(s.tx)) throw err("InvalidStateError", "Failed to execute 'index' on 'IDBObjectStore': The transaction has finished.");
      const meta = s.meta.indexes.get(name);
      if (!meta) throw err("NotFoundError", "Failed to execute 'index' on 'IDBObjectStore': The specified index was not found.");
      return indexObject(s, meta);
    }
    createIndex(name, keyPath, options = {}) {
      const s = slot(this, "store"), t = s.tx;
      if (arguments.length < 2) throw new TypeError("Failed to execute 'createIndex' on 'IDBObjectStore': 2 arguments required, but only " + arguments.length + " present.");
      name = toStr(name);
      keyPath = toKeyPath(keyPath);
      const unique = !!(options && options.unique), multiEntry = !!(options && options.multiEntry);
      if (!t.openRequest) throw err("InvalidStateError", "Failed to execute 'createIndex' on 'IDBObjectStore': The database is not running a version change transaction.");
      if (s.meta.deleted) throw err("InvalidStateError", "Failed to execute 'createIndex' on 'IDBObjectStore': The object store has been deleted.");
      if (t.state !== "active") throw err("TransactionInactiveError", "Failed to execute 'createIndex' on 'IDBObjectStore': The transaction is not active.");
      if (s.meta.indexes.has(name)) throw err("ConstraintError", "Failed to execute 'createIndex' on 'IDBObjectStore': An index with the specified name already exists.");
      if (!validKeyPath(keyPath)) throw err("SyntaxError", "Failed to execute 'createIndex' on 'IDBObjectStore': The keyPath argument contains an invalid key path.");
      if (Array.isArray(keyPath) && multiEntry) throw err("InvalidAccessError", "Failed to execute 'createIndex' on 'IDBObjectStore': The keyPath argument was an array and the multiEntry option is true.");
      const [o, n] = db(t);
      $host.idbCreateIndex(t.id, o, n, s.meta.name, name, JSON.stringify(keyPath), unique, multiEntry);
      const meta = { name, keyPath, unique, multiEntry, deleted: false };
      s.meta.indexes.set(name, meta);
      // the index of the records there are
      const e = $host.idbEntries(o, n, s.meta.name, null, "", false, "~", false, false, 0, true);
      let ok = true;
      for (let j = 0; j < e.length && ok; j += 2) {
        const k = extractKey(deserialize(e[j + 1]), keyPath, multiEntry);
        if (k === FAIL || k === null) continue;
        ok = $host.idbIndexAdd(t.id, o, n, s.meta.name, name, e[j], Array.isArray(k) ? k : [k]);
      }
      // (the transaction aborts when the requests before are done)
      if (!ok) {
        t.requests.push({ abortWith: err("ConstraintError", "Unable to add key to index: at least one key does not satisfy the uniqueness requirements.") });
        pump(t);
      }
      return indexObject(s, meta);
    }
    deleteIndex(name) {
      const s = slot(this, "store"), t = s.tx;
      if (arguments.length < 1) throw new TypeError("Failed to execute 'deleteIndex' on 'IDBObjectStore': 1 argument required, but only 0 present.");
      name = toStr(name);
      if (!t.openRequest) throw err("InvalidStateError", "Failed to execute 'deleteIndex' on 'IDBObjectStore': The database is not running a version change transaction.");
      if (s.meta.deleted) throw err("InvalidStateError", "Failed to execute 'deleteIndex' on 'IDBObjectStore': The object store has been deleted.");
      if (t.state !== "active") throw err("TransactionInactiveError", "Failed to execute 'deleteIndex' on 'IDBObjectStore': The transaction is not active.");
      const meta = s.meta.indexes.get(name);
      if (!meta) throw err("NotFoundError", "Failed to execute 'deleteIndex' on 'IDBObjectStore': The specified index was not found.");
      $host.idbDeleteIndex(t.id, t.conn.origin, t.conn.name, s.meta.name, name);
      s.meta.indexes.delete(name);
      meta.deleted = true;
    }
  }
  // ---- IDBIndex
  const indexObject = (s, meta) => {
    let i = s.indexes.get(meta);
    if (!i) {
      i = { kind: "index", store: s, meta };
      make(IDBIndex, i);
      s.indexes.set(meta, i);
    }
    return i.obj;
  };
  const checkIndex = (i, method) => {
    if (i.meta.deleted || i.store.meta.deleted) throw err("InvalidStateError", "Failed to execute '" + method + "' on 'IDBIndex': The index or its object store has been deleted.");
    if (i.store.tx.state !== "active") throw err("TransactionInactiveError", "Failed to execute '" + method + "' on 'IDBIndex': The transaction is not active.");
  };
  class IDBIndex {
    constructor() { illegal(); }
    get name() { return slot(this, "index").meta.name; }
    set name(value) {
      const i = slot(this, "index"), s = i.store, t = s.tx;
      value = toStr(value);
      if (!t.openRequest) throw err("InvalidStateError", "Failed to set the 'name' property on 'IDBIndex': The index's transaction is not a version change transaction.");
      if (i.meta.deleted || s.meta.deleted) throw err("InvalidStateError", "Failed to set the 'name' property on 'IDBIndex': The index or its object store has been deleted.");
      if (t.state !== "active") throw err("TransactionInactiveError", "Failed to set the 'name' property on 'IDBIndex': The transaction is not active.");
      if (i.meta.name === value) return;
      if (s.meta.indexes.has(value)) throw err("ConstraintError", "Failed to set the 'name' property on 'IDBIndex': An index with the specified name already exists.");
      $host.idbRenameIndex(t.id, t.conn.origin, t.conn.name, s.meta.name, i.meta.name, value);
      s.meta.indexes.delete(i.meta.name);
      i.meta.name = value;
      s.meta.indexes.set(value, i.meta);
    }
    get objectStore() { return slot(this, "index").store.obj; }
    get keyPath() { const i = slot(this, "index"); if (!("keyPathValue" in i)) i.keyPathValue = keyPathValue(i.meta.keyPath); return i.keyPathValue; }
    get multiEntry() { return slot(this, "index").meta.multiEntry; }
    get unique() { return slot(this, "index").meta.unique; }
    get(query) {
      const i = slot(this, "index");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'get' on 'IDBIndex': 1 argument required, but only 0 present.");
      checkIndex(i, "get");
      const r = toRange(query, true);
      return addRequest(i.store.tx, i, () => { const e = entries(i.store, i, r, false, 1, true); return e.length ? deserialize(e[2]) : undefined; }).obj;
    }
    getKey(query) {
      const i = slot(this, "index");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'getKey' on 'IDBIndex': 1 argument required, but only 0 present.");
      checkIndex(i, "getKey");
      const r = toRange(query, true);
      return addRequest(i.store.tx, i, () => { const e = entries(i.store, i, r, false, 1, false); return e.length ? decodeKey(e[1]) : undefined; }).obj;
    }
    getAll(query, count) {
      const i = slot(this, "index");
      checkIndex(i, "getAll");
      const a = getAllArgs(query, count, "getAll");
      return addRequest(i.store.tx, i, getAllOp(i.store, i, a, "value")).obj;
    }
    getAllKeys(query, count) {
      const i = slot(this, "index");
      checkIndex(i, "getAllKeys");
      const a = getAllArgs(query, count, "getAllKeys");
      return addRequest(i.store.tx, i, getAllOp(i.store, i, a, "key")).obj;
    }
    getAllRecords(options = {}) {
      const i = slot(this, "index");
      checkIndex(i, "getAllRecords");
      const a = { range: toRange(options && options.query, false), count: toCount(options && options.count, "getAllRecords"),
                  direction: toDirection(options && options.direction, "getAllRecords") };
      return addRequest(i.store.tx, i, getAllOp(i.store, i, a, "record")).obj;
    }
    count(query) {
      const i = slot(this, "index");
      checkIndex(i, "count");
      const r = toRange(query, false);
      return addRequest(i.store.tx, i, () => countIn(i.store, i, r)).obj;
    }
    openCursor(query, direction) {
      const i = slot(this, "index");
      checkIndex(i, "openCursor");
      const r = toRange(query, false);
      return openCursor(i.store, i, r, toDirection(direction, "openCursor"), false);
    }
    openKeyCursor(query, direction) {
      const i = slot(this, "index");
      checkIndex(i, "openKeyCursor");
      const r = toRange(query, false);
      return openCursor(i.store, i, r, toDirection(direction, "openKeyCursor"), true);
    }
  }

  // ---- IDBCursor
  const openCursor = (s, i, range, direction, keyOnly) => {
    const c = { kind: "cursor", store: s, index: i, range, direction, keyOnly, position: null, objectPosition: null,
                key: undefined, primaryKey: undefined, value: undefined, gotValue: false, request: null };
    make(keyOnly ? IDBCursor : IDBCursorWithValue, c);
    const rs = addRequest(s.tx, i || s, () => iterate(c, null, null, 1));
    c.request = rs;
    return rs.obj;
  };
  // the next entry of the cursor C after its position (KEY, PRIMARYKEY: at
  // or after them): [key, primary key, value] or null
  const nextEntry = (c, key, primaryKey) => {
    const s = c.store, i = c.index, values = !c.keyOnly;
    const [o, n] = db(s.tx);
    const stride = (i ? 2 : 1) + (values ? 1 : 0);
    const get = (b, reverse) => {
      const e = $host.idbEntries(o, n, s.meta.name, i ? i.meta.name : null, b[0], b[1], b[2], b[3], reverse, 1, values);
      if (!e.length) return null;
      return i ? [e[0], e[1], values ? e[2] : undefined] : [e[0], e[0], values ? e[1] : undefined];
    };
    let b = i ? indexBounds(c.range) : storeBounds(c.range);
    const pos = c.position === null ? null : i ? c.position + c.objectPosition : c.position;
    switch (c.direction) {
      case "next":
        if (pos !== null) b = maxLower(b, pos, true);
        if (key !== null) b = maxLower(b, primaryKey !== null ? key + primaryKey : key, false);
        return get(b, false);
      case "nextunique":
        if (pos !== null) b = maxLower(b, i ? c.position + "~" : pos, true);
        if (key !== null) b = maxLower(b, key, false);
        return get(b, false);
      case "prev":
        if (pos !== null) b = minUpper(b, pos, true);
        if (key !== null) b = minUpper(b, i ? (primaryKey !== null ? key + primaryKey : key + "~") : key, false);
        return get(b, true);
      default: {   // prevunique: the first entry of the key before
        if (pos !== null) b = minUpper(b, i ? c.position : pos, true);
        if (key !== null) b = minUpper(b, i ? key + "~" : key, false);
        const last = get(b, true);
        if (!last || !i) return last;
        const all = i ? indexBounds(c.range) : storeBounds(c.range);
        return get(minUpper(maxLower(all, last[0], false), last[0] + "~", false), false);
      }
    }
  };
  // move the cursor C COUNT times (to KEY, PRIMARYKEY when given): the
  // result of its request
  // (the cursor moves when the event of the request comes)
  const iterate = (c, key, primaryKey, count) => {
    let found = null;
    const at = [c.position, c.objectPosition];
    for (let k = 0; k < count; k++) {
      found = nextEntry(c, k === 0 ? key : null, k === 0 ? primaryKey : null);
      if (!found) break;
      c.position = found[0];
      c.objectPosition = found[1];
    }
    [c.position, c.objectPosition] = at;
    return new Delivery(() => {
      if (!found) {
        c.position = c.objectPosition = null;
        c.key = c.primaryKey = c.value = undefined;
        c.gotValue = false;
        c.done = true;
        return null;
      }
      c.position = found[0];
      c.objectPosition = found[1];
      c.key = decodeKey(found[0]);
      c.primaryKey = c.index ? decodeKey(found[1]) : c.key;
      if (c.index === null && Array.isArray(c.key)) c.primaryKey = decodeKey(found[1]);
      c.value = c.keyOnly ? undefined : deserialize(found[2]);
      c.gotValue = true;
      return c.obj;
    });
  };
  const checkCursor = (c, method) => {
    if (c.store.tx.state !== "active") throw err("TransactionInactiveError", "Failed to execute '" + method + "' on 'IDBCursor': The transaction is not active.");
    if (c.store.meta.deleted || (c.index && c.index.meta.deleted)) throw err("InvalidStateError", "Failed to execute '" + method + "' on 'IDBCursor': The cursor's source or effective object store has been deleted.");
  };
  const again = (c, op) => {
    c.gotValue = false;
    const rs = c.request;
    rs.done = false;
    rs.result = undefined;
    rs.error = null;
    addRequest(c.store.tx, c.index || c.store, op, rs);
  };
  class IDBCursor {
    constructor() { illegal(); }
    get source() { const c = slot(this, "cursor"); return (c.index || c.store).obj; }
    get direction() { return slot(this, "cursor").direction; }
    get key() { return slot(this, "cursor").key; }
    get primaryKey() { return slot(this, "cursor").primaryKey; }
    get request() { return slot(this, "cursor").request.obj; }
    advance(count) {
      const c = slot(this, "cursor");
      if (arguments.length < 1) throw new TypeError("Failed to execute 'advance' on 'IDBCursor': 1 argument required, but only 0 present.");
      const n = Number(count);
      if (!Number.isFinite(n) || n < 0 || n > 4294967295) throw new TypeError("Failed to execute 'advance' on 'IDBCursor': Value is outside the 'unsigned long' value range.");
      if (Math.trunc(n) === 0) throw new TypeError("Failed to execute 'advance' on 'IDBCursor': A count argument with value 0 (zero) was supplied, must be greater than 0.");
      checkCursor(c, "advance");
      if (!c.gotValue) throw err("InvalidStateError", "Failed to execute 'advance' on 'IDBCursor': The cursor is being iterated or has iterated past its end.");
      again(c, () => iterate(c, null, null, Math.trunc(n)));
    }
    continue(key) {
      const c = slot(this, "cursor");
      checkCursor(c, "continue");
      if (!c.gotValue) throw err("InvalidStateError", "Failed to execute 'continue' on 'IDBCursor': The cursor is being iterated or has iterated past its end.");
      let k = null;
      if (key !== undefined) {
        k = toKey(key, "Failed to execute 'continue' on 'IDBCursor': The parameter is not a valid key.");
        const forward = c.direction === "next" || c.direction === "nextunique";
        if (forward ? k <= c.position : k >= c.position)
          throw err("DataError", "Failed to execute 'continue' on 'IDBCursor': The parameter is " + (forward ? "less than or equal to" : "greater than or equal to") + " this cursor's position.");
      }
      again(c, () => iterate(c, k, null, 1));
    }
    continuePrimaryKey(key, primaryKey) {
      const c = slot(this, "cursor");
      if (arguments.length < 2) throw new TypeError("Failed to execute 'continuePrimaryKey' on 'IDBCursor': 2 arguments required, but only " + arguments.length + " present.");
      checkCursor(c, "continuePrimaryKey");
      if (!c.index) throw err("InvalidAccessError", "Failed to execute 'continuePrimaryKey' on 'IDBCursor': The cursor's source is not an index.");
      if (c.direction !== "next" && c.direction !== "prev") throw err("InvalidAccessError", "Failed to execute 'continuePrimaryKey' on 'IDBCursor': The cursor's direction is not 'next' or 'prev'.");
      if (!c.gotValue) throw err("InvalidStateError", "Failed to execute 'continuePrimaryKey' on 'IDBCursor': The cursor is being iterated or has iterated past its end.");
      const k = toKey(key, "Failed to execute 'continuePrimaryKey' on 'IDBCursor': The parameter is not a valid key.");
      const pk = toKey(primaryKey, "Failed to execute 'continuePrimaryKey' on 'IDBCursor': The parameter is not a valid key.");
      if (c.direction === "next" ? (k < c.position || (k === c.position && pk <= c.objectPosition))
                                 : (k > c.position || (k === c.position && pk >= c.objectPosition)))
        throw err("DataError", "Failed to execute 'continuePrimaryKey' on 'IDBCursor': The parameter is " + (c.direction === "next" ? "less than or equal to" : "greater than or equal to") + " this cursor's position.");
      again(c, () => iterate(c, k, pk, 1));
    }
    update(value) {
      const c = slot(this, "cursor"), s = c.store;
      if (arguments.length < 1) throw new TypeError("Failed to execute 'update' on 'IDBCursor': 1 argument required, but only 0 present.");
      if (s.tx.state !== "active") throw err("TransactionInactiveError", "Failed to execute 'update' on 'IDBCursor': The transaction is not active.");
      if (s.tx.mode === "readonly") throw err("ReadOnlyError", "Failed to execute 'update' on 'IDBCursor': The record may not be updated inside a read-only transaction.");
      checkCursor(c, "update");
      if (!c.gotValue || c.keyOnly) throw err("InvalidStateError", "Failed to execute 'update' on 'IDBCursor': The cursor is being iterated or has iterated past its end.");
      const copy = cloneForStorage(s.tx, value);
      const pk = c.index ? c.objectPosition : c.position;
      if (s.meta.keyPath !== null) {
        const k = extractKey(copy, s.meta.keyPath, false);
        if (k === FAIL || k === null || k !== pk)
          throw err("DataError", "Failed to execute 'update' on 'IDBCursor': The effective object store of this cursor uses in-line keys and evaluating the key path of the value parameter results in a different value than the cursor's effective key.");
      }
      return addRequest(s.tx, c, () => storeRecord(s, copy, pk, false)).obj;
    }
    delete() {
      const c = slot(this, "cursor"), s = c.store;
      if (s.tx.state !== "active") throw err("TransactionInactiveError", "Failed to execute 'delete' on 'IDBCursor': The transaction is not active.");
      if (s.tx.mode === "readonly") throw err("ReadOnlyError", "Failed to execute 'delete' on 'IDBCursor': The record may not be deleted inside a read-only transaction.");
      checkCursor(c, "delete");
      if (!c.gotValue || c.keyOnly) throw err("InvalidStateError", "Failed to execute 'delete' on 'IDBCursor': The cursor is being iterated or has iterated past its end.");
      const pk = c.index ? c.objectPosition : c.position;
      return addRequest(s.tx, c, () => {
        const [o, n] = db(s.tx);
        $host.idbDeleteRange(s.tx.id, o, n, s.meta.name, pk, false, pk, false);
        return undefined;
      }).obj;
    }
  }
  class IDBCursorWithValue extends IDBCursor {
    get value() { return slot(this, "cursor").value; }
  }

  // A method or accessor of this realm called on an object of another one
  // (one that a script took from an iframe) runs as the one of the realm
  // of the object, which makes what it gives in that realm.
  const classes = { IDBFactory, IDBDatabase, IDBTransaction, IDBObjectStore, IDBIndex, IDBCursor,
    IDBCursorWithValue, IDBKeyRange, IDBRequest, IDBOpenDBRequest, IDBRecord, DOMStringList };
  // (WebIDL: the members are enumerable, and the constructors, which
  // throw, have length 0; the length of an operation counts its required
  // arguments, which ARITY gives where the function has more parameters)
  const opArity = { open: 1, put: 1, add: 1, getAll: 0, getAllKeys: 0, getAllRecords: 0, count: 0,
    openCursor: 0, openKeyCursor: 0, continue: 0, transaction: 1, createObjectStore: 1, createIndex: 2,
    advance: 1, continuePrimaryKey: 2, lowerBound: 1, upperBound: 1, bound: 2, only: 1, includes: 1 };
  for (const iface of Object.keys(classes)) {
    const C = classes[iface];
    Object.defineProperty(C, "length", { value: 0, configurable: true });
    for (const key of Object.getOwnPropertyNames(C))
      if (!["length", "name", "prototype"].includes(key)) {
        const d = Object.getOwnPropertyDescriptor(C, key);
        d.enumerable = true;
        if (typeof d.value === "function" && key in opArity)
          Object.defineProperty(d.value, "length", { value: opArity[key], configurable: true });
        Object.defineProperty(C, key, d);
      }
    const proto = C.prototype, table = impl[iface] = {};
    for (const key of Reflect.ownKeys(proto)) {
      if (key === "constructor") continue;
      const d = Object.getOwnPropertyDescriptor(proto, key);
      for (const part of ["value", "get", "set"]) {
        const f = d[part];
        if (typeof f !== "function") continue;
        const id = part + " " + String(key);
        table[id] = f;
        const w = { m(...args) {
          // (an IDBFactory method called on anything else throws, or rejects)
          if (iface === "IDBFactory" && !(isObj(this) && wmHas.call(owners, this))) {
            const e = new TypeError("Illegal invocation");
            if (key === "databases") return Promise.reject(e);
            throw e;
          }
          if (isObj(this) && !ownSlots.has(this)) {
            const other = wmGet.call(owners, this);
            if (other && other !== impl && other[iface]) return Reflect.apply(other[iface][id], this, args);
          }
          return Reflect.apply(f, this, args);
        } }.m;
        Object.defineProperty(w, "length", { value: part === "value" && key in opArity ? opArity[key] : f.length, configurable: true });
        Object.defineProperty(w, "name", { value: f.name, configurable: true });
        d[part] = w;
      }
      if (typeof key === "string") d.enumerable = true;
      Object.defineProperty(proto, key, d);
    }
  }

  const factory = new IDBFactory(TOKEN);
  slotsOf.set(factory, { kind: "factory" });
  return {
    indexedDB: factory, IDBFactory, IDBDatabase, IDBTransaction, IDBObjectStore, IDBIndex, IDBCursor,
    IDBCursorWithValue, IDBKeyRange, IDBRequest, IDBOpenDBRequest, IDBRecord, DOMStringList,
  };
})
