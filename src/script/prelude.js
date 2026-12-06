// The parts of the Web APIs that Clairn writes in JavaScript, on top of the
// natives of $host (src/script/window.lisp, net.lisp) and of the DOM
// bindings.  Run once in each new realm; returns the helpers that the Lisp
// side calls.  scripts/gen-script-prelude turns this file into
// prelude-source.lisp.
(function ($host) {
  "use strict";
  const G = globalThis;
  const def = (name, value) => {
    // Object.prototype.toString.call(x) names the interface, as scripts expect
    if (typeof value === "function" && value.prototype && /^[A-Z]/.test(name) && value.name === name &&
        !Object.prototype.hasOwnProperty.call(value.prototype, Symbol.toStringTag))
      Object.defineProperty(value.prototype, Symbol.toStringTag, { value: name, configurable: true });
    Object.defineProperty(G, name, { value, writable: true, configurable: true, enumerable: false });
  };
  const defGetter = (name, get) =>
    Object.defineProperty(G, name, { get, set(v) { Object.defineProperty(G, name, { value: v, writable: true, configurable: true, enumerable: true }); }, configurable: true, enumerable: true });
  const helpers = {};
  const noop = () => {};

  // ---- DOMException
  const codes = {
    IndexSizeError: 1, HierarchyRequestError: 3, WrongDocumentError: 4, InvalidCharacterError: 5,
    NoModificationAllowedError: 7, NotFoundError: 8, NotSupportedError: 9, InUseAttributeError: 10,
    InvalidStateError: 11, SyntaxError: 12, InvalidModificationError: 13, NamespaceError: 14,
    InvalidAccessError: 15, TypeMismatchError: 17, SecurityError: 18, NetworkError: 19,
    AbortError: 20, URLMismatchError: 21, QuotaExceededError: 22, TimeoutError: 23,
    InvalidNodeTypeError: 24, DataCloneError: 25,
  };
  class DOMException extends Error {
    constructor(message = "", name = "Error") {
      super(message);
      Object.defineProperty(this, "name", { value: String(name), configurable: true, writable: true });
      Object.defineProperty(this, "code", { value: codes[name] || 0, configurable: true });
    }
  }
  const constNames = {
    INDEX_SIZE_ERR: 1, DOMSTRING_SIZE_ERR: 2, HIERARCHY_REQUEST_ERR: 3, WRONG_DOCUMENT_ERR: 4,
    INVALID_CHARACTER_ERR: 5, NO_DATA_ALLOWED_ERR: 6, NO_MODIFICATION_ALLOWED_ERR: 7,
    NOT_FOUND_ERR: 8, NOT_SUPPORTED_ERR: 9, INUSE_ATTRIBUTE_ERR: 10, INVALID_STATE_ERR: 11,
    SYNTAX_ERR: 12, INVALID_MODIFICATION_ERR: 13, NAMESPACE_ERR: 14, INVALID_ACCESS_ERR: 15,
    VALIDATION_ERR: 16, TYPE_MISMATCH_ERR: 17, SECURITY_ERR: 18, NETWORK_ERR: 19, ABORT_ERR: 20,
    URL_MISMATCH_ERR: 21, QUOTA_EXCEEDED_ERR: 22, TIMEOUT_ERR: 23, INVALID_NODE_TYPE_ERR: 24,
    DATA_CLONE_ERR: 25,
  };
  for (const k in constNames) {
    Object.defineProperty(DOMException, k, { value: constNames[k], enumerable: true });
    Object.defineProperty(DOMException.prototype, k, { value: constNames[k], enumerable: true });
  }
  def("DOMException", DOMException);
  // a DOMException of any realm
  const isDOMException = (v) => {
    for (let p = Object.getPrototypeOf(v); p; p = Object.getPrototypeOf(p)) {
      const c = Object.getOwnPropertyDescriptor(p, "constructor");
      if (Object.getOwnPropertyDescriptor(p, "DATA_CLONE_ERR") && c && typeof c.value === "function" && c.value.name === "DOMException") return true;
    }
    return false;
  };

  // ---- helpers for the bindings
  helpers.newPromise = () => {
    let resolve, reject;
    const p = new Promise((a, b) => { resolve = a; reject = b; });
    return [p, resolve, reject];
  };
  helpers.rejectedPromise = (name) => Promise.reject(new DOMException("The operation is not supported", name));
  helpers.compileHandler = (body) => new Function("event", body);
  helpers.nan = NaN;
  helpers.toArray = (x) => Array.from(x);
  helpers.emptyList = () => { const a = []; a.item = () => null; return a; };
  // A DOMStringList of NAMES (location.ancestorOrigins); that of IndexedDB
  // (src/script/indexeddb.js) is loaded only when a script uses it
  {
    const lists = new WeakMap();
    const names = (list) => { const n = lists.get(list); if (!n) throw new TypeError("Illegal invocation"); return n; };
    const proto = {
      get length() { return names(this).length; },
      item(i) { const n = names(this); i = i >>> 0; return i < n.length ? n[i] : null; },
      contains(s) { return names(this).includes(String(s)); },
      [Symbol.iterator]() { return names(this)[Symbol.iterator](); },
      [Symbol.toStringTag]: "DOMStringList",
    };
    helpers.domStringList = (list) => {
      const l = Object.create(proto);
      const n = Array.from(list);
      lists.set(l, n);
      n.forEach((name, i) => Object.defineProperty(l, i, { value: name, enumerable: true }));
      return Object.preventExtensions(l);
    };
  }
  // The WindowProxy of a tab or a frame (src/script/context.lisp): it
  // stands for the window that the tab or the frame shows now, also after
  // it navigates.  RESOLVE() gives that window's global object, or null
  // when the tab is closed (the frame is gone); SAME_ORIGIN() tells whether
  // the calling script may see all of it (else, as HTML and Chrome, only
  // the cross-origin members, the frames by index and a Location that
  // only navigates).  LOCALIZE(v) gives the global object of the calling
  // script for its own WindowProxy (so that popup.opener.popup === window).
  helpers.windowProxy = (resolve, sameOrigin, localize) => {
    const R = Reflect;
    const crossNames = new Set(["closed", "close", "focus", "blur", "postMessage", "window",
                                "self", "frames", "length", "opener", "parent", "top"]);
    const blocked = (k) => {
      throw new DOMException(`Blocked a frame from accessing a cross-origin frame (${String(k)}).`,
                             "SecurityError");
    };
    // (HTML, CrossOriginPropertyFallback: then and the well-known symbols
    // are undefined, not an error)
    const fallback = (k) => typeof k === "symbol" || k === "then";
    const isIndex = (k) => typeof k === "string" && /^(0|[1-9][0-9]*)$/.test(k) && +k < 4294967295;
    let proxy;
    const own = (w, v) => v === w ? proxy : (typeof v === "object" && v !== null ? localize(v) : v);
    // the Location of a window of another origin: href can be set, and
    // replace() called; the rest throws (also for a Location taken
    // before the window went to another origin: it asks every time)
    let crossLocation;
    const location = () => {
      const w = resolve();
      return w === null ? null : R.get(w, "location", proxy);
    };
    const navigate = (v, replace) => {
      const l = location();
      if (l !== null) { if (replace) l.replace(v); else R.set(l, "href", v); }
    };
    const crossLocationMembers = {
      set href(v) { navigate(String(v), false); },
      replace(v) { navigate(String(v), true); },
    };
    const crossLocationObject = () => crossLocation || (crossLocation = new Proxy({}, {
      get(t, k) {
        if (k === "replace") return crossLocationMembers.replace;
        if (fallback(k)) return undefined;
        return blocked(k);
      },
      set(t, k, v) {
        if (k === "href") { navigate(String(v), false); return true; }
        return blocked(k);
      },
      has(t, k) { return k === "href" || k === "replace"; },
      ownKeys() { return ["href", "replace", "then", Symbol.toStringTag, Symbol.hasInstance, Symbol.isConcatSpreadable]; },
      getOwnPropertyDescriptor(t, k) {
        if (k === "replace") return { value: crossLocationMembers.replace, writable: false, enumerable: false, configurable: true };
        if (k === "href") return { get: undefined, set: R.getOwnPropertyDescriptor(crossLocationMembers, "href").set, enumerable: false, configurable: true };
        if (fallback(k)) return undefined;
        return blocked(k);
      },
      defineProperty(t, k) { return blocked(k); },
      deleteProperty(t, k) { return blocked(k); },
      getPrototypeOf() { return null; },
      setPrototypeOf(t, p) { return p === null; },
      isExtensible() { return true; },
      preventExtensions() { return false; },
    }));
    const closedValue = (k) => {
      if (k === "closed") return true;
      if (k === "window" || k === "self" || k === "frames") return proxy;
      if (k === "length") return 0;
      if (k === "opener" || k === "parent" || k === "top") return null;
      if (k === "close" || k === "focus" || k === "blur" || k === "postMessage") return noop;
      return undefined;
    };
    const crossKeys = (w) => {
      const keys = [];
      const n = R.get(w, "length", proxy);
      for (let i = 0; i < n; i++) keys.push(String(i));
      return [...keys, ...crossNames, "location", "then", Symbol.toStringTag,
              Symbol.hasInstance, Symbol.isConcatSpreadable];
    };
    const handler = {
      get(t, k) {
        const w = resolve();
        if (w === null) return closedValue(k);
        if (!sameOrigin()) {
          if (k === "location") return crossLocationObject();
          if (fallback(k)) return undefined;
          if (!(crossNames.has(k) || isIndex(k))) blocked(k);
        }
        return own(w, R.get(w, k, proxy));
      },
      set(t, k, v) {
        const w = resolve();
        if (w === null) return true;
        if (!sameOrigin()) {
          if (k === "location") { navigate(String(v), false); return true; }
          blocked(k);
        }
        return R.set(w, k, v, proxy);
      },
      has(t, k) {
        const w = resolve();
        if (w === null) return false;
        if (!sameOrigin()) {
          if (crossNames.has(k) || k === "location") return true;
          if (isIndex(k)) return +k < R.get(w, "length", proxy);
          return blocked(k);
        }
        return R.has(w, k);
      },
      deleteProperty(t, k) {
        const w = resolve();
        if (w === null) return true;
        if (!sameOrigin()) blocked(k);
        return R.deleteProperty(w, k);
      },
      ownKeys() {
        const w = resolve();
        if (w === null) return [];
        if (!sameOrigin()) return crossKeys(w);
        return R.ownKeys(w);
      },
      getOwnPropertyDescriptor(t, k) {
        const w = resolve();
        if (w === null) return undefined;
        if (!sameOrigin()) {
          if (isIndex(k)) {
            const v = R.get(w, k, proxy);
            return v === undefined ? undefined
              : { value: own(w, v), writable: false, enumerable: true, configurable: true };
          }
          if (fallback(k)) return undefined;
          if (!(crossNames.has(k) || k === "location")) blocked(k);
          return { value: handler.get(t, k), writable: false, enumerable: false, configurable: true };
        }
        const d = R.getOwnPropertyDescriptor(w, k);
        if (d) { d.configurable = true; if ("value" in d) d.value = own(w, d.value); }
        return d;
      },
      defineProperty(t, k, d) {
        const w = resolve();
        if (w === null) return false;
        if (!sameOrigin()) blocked(k);
        return R.defineProperty(w, k, { ...d, configurable: true }) && true;
      },
      getPrototypeOf() {
        const w = resolve();
        return w === null || !sameOrigin() ? null : R.getPrototypeOf(w);
      },
      setPrototypeOf() { return false; },
      preventExtensions() { return false; },
    };
    proxy = new Proxy({}, handler);
    return proxy;
  };

  class DOMRectReadOnly {
    constructor(x = 0, y = 0, width = 0, height = 0) {
      this.x = +x; this.y = +y; this.width = +width; this.height = +height;
    }
    get top() { return Math.min(this.y, this.y + this.height); }
    get left() { return Math.min(this.x, this.x + this.width); }
    get right() { return Math.max(this.x, this.x + this.width); }
    get bottom() { return Math.max(this.y, this.y + this.height); }
    toJSON() { return { x: this.x, y: this.y, width: this.width, height: this.height, top: this.top, right: this.right, bottom: this.bottom, left: this.left }; }
    static fromRect(r = {}) { return new this(r.x, r.y, r.width, r.height); }
  }
  class DOMRect extends DOMRectReadOnly {}
  def("DOMRectReadOnly", DOMRectReadOnly);
  def("DOMRect", DOMRect);
  helpers.makeRect = (x, y, w, h) => new DOMRect(x, y, w, h);
  class DOMPointReadOnly {
    constructor(x = 0, y = 0, z = 0, w = 1) { this.x = x; this.y = y; this.z = z; this.w = w; }
    static fromPoint(p = {}) { return new this(p.x, p.y, p.z, p.w); }
  }
  class DOMPoint extends DOMPointReadOnly {}
  def("DOMPoint", DOMPoint);
  def("DOMPointReadOnly", DOMPointReadOnly);

  helpers.mediaList = (text) => ({
    mediaText: text, length: text ? 1 : 0, item(i) { return i === 0 && text ? text : null; },
    appendMedium: noop, deleteMedium: noop, toString() { return text; },
  });
  helpers.styleSheetList = (sheets) => { sheets.item = (i) => sheets[i] || null; return sheets; };
  // The text that Chrome's JSON viewer shows with Pretty-print checked, or
  // null when TEXT is not JSON (Chrome then leaves it as it is).  As Chrome:
  // the keys in the order of the text (the value of a key that comes again
  // is the last one), numbers as JavaScript writes them but with an exponent
  // from 1e18 on, "<", ">" and control characters as \uXXXX, an array of numbers,
  // booleans and nulls on one line, at most 200 levels, no lone surrogates.
  helpers.prettyJSON = (text) => {
    const n = text.length;
    let i = 0;
    const fail = () => { throw fail; };
    const ws = () => {
      while (i < n) {
        const c = text.charCodeAt(i);
        if (c === 32 || c === 9 || c === 10 || c === 13) i++; else break;
      }
    };
    const escapes = { '"': '"', "\\": "\\", "/": "/", b: "\b", f: "\f", n: "\n", r: "\r", t: "\t" };
    const hex4 = /[0-9a-fA-F]{4}/y;
    const str = () => {
      let s = "";
      i++;
      for (;;) {
        if (i >= n) fail();
        const c = text[i++];
        if (c === '"') {
          // (a surrogate without its other half is not JSON to Chrome)
          for (let k = 0; k < s.length; k++) {
            const u = s.charCodeAt(k);
            if (u >= 0xD800 && u <= 0xDBFF) {
              const v = s.charCodeAt(k + 1);
              if (v >= 0xDC00 && v <= 0xDFFF) k++; else fail();
            } else if (u >= 0xDC00 && u <= 0xDFFF) fail();
          }
          return s;
        }
        if (c === "\\") {
          const e = text[i++];
          if (e === "u") {
            hex4.lastIndex = i;
            if (!hex4.test(text)) fail();
            s += String.fromCharCode(parseInt(text.slice(i, i + 4), 16));
            i += 4;
          } else {
            const m = escapes[e];
            if (m === undefined) fail();
            s += m;
          }
        } else if (c < " ") fail();
        else s += c;
      }
    };
    const num = /-?(?:0|[1-9][0-9]*)(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?/y;
    const value = (depth) => {
      if (depth > 200) fail();
      ws();
      const c = text[i];
      if (c === "{" || c === "[") {
        const object = c === "{", close = object ? "}" : "]";
        const items = object ? new Map() : [];
        i++;
        ws();
        if (text[i] === close) { i++; return items; }
        for (;;) {
          if (object) {
            ws();
            if (text[i] !== '"') fail();
            const key = str();
            ws();
            if (text[i++] !== ":") fail();
            items.set(key, value(depth + 1));
          } else items.push(value(depth + 1));
          ws();
          const d = text[i++];
          if (d === close) return items;
          if (d !== ",") fail();
        }
      }
      if (c === '"') return str();
      for (const [word, v] of [["true", true], ["false", false], ["null", null]])
        if (text.startsWith(word, i)) { i += word.length; return v; }
      num.lastIndex = i;
      const m = num.exec(text);
      if (!m) fail();
      i += m[0].length;
      const x = Number(m[0]);
      if (!isFinite(x)) fail();
      return x;
    };
    const quote = (s) => {
      let o = '"';
      for (let k = 0; k < s.length; k++) {
        const c = s.charCodeAt(k);
        if (c === 34) o += '\\"';
        else if (c === 92) o += "\\\\";
        else if (c === 8) o += "\\b";
        else if (c === 12) o += "\\f";
        else if (c === 10) o += "\\n";
        else if (c === 13) o += "\\r";
        else if (c === 9) o += "\\t";
        else if (c < 32 || c === 60 || c === 62) o += "\\u" + c.toString(16).toUpperCase().padStart(4, "0");
        else o += s[k];
      }
      return o + '"';
    };
    const number = (x) => {
      const s = String(x);
      if (Math.abs(x) < 1e18 || s.includes("e")) return s;
      const sign = x < 0 ? "-" : "", whole = sign ? s.slice(1) : s;
      const digits = whole.replace(/0+$/, "");
      return sign + digits[0] + (digits.length > 1 ? "." + digits.slice(1) : "") + "e+" + (whole.length - 1);
    };
    // strings, arrays and objects are put on lines of their own in an array
    const block = (v) => typeof v === "string" || (v !== null && typeof v === "object");
    const format = (v, indent) => {
      const inner = indent + "  ";
      if (v instanceof Map) {
        let s = "{\n", first = true;
        for (const [key, item] of v) {
          s += (first ? "" : ",\n") + inner + quote(key) + ": " + format(item, inner);
          first = false;
        }
        return s + "\n" + indent + "}";
      }
      if (Array.isArray(v)) {
        if (v.length === 0) return "[]";
        let s = "[";
        for (let k = 0; k < v.length; k++) {
          if (k === 0) s += block(v[k]) ? "\n" + inner : "";
          else s += block(v[k - 1]) ? ",\n" + inner : ", ";
          s += format(v[k], inner);
        }
        return s + (block(v[v.length - 1]) ? "\n" + indent : "") + "]";
      }
      if (typeof v === "string") return quote(v);
      if (typeof v === "number") return number(v);
      return String(v);
    };
    try {
      const v = value(0);
      ws();
      if (i < n) return null;
      return format(v, "") + "\n";
    } catch (e) {
      if (e === fail) return null;
      throw e;
    }
  };
  helpers.styleMap = (element) => ({
    get(name) { const v = G.getComputedStyle(element).getPropertyValue(name); return v === "" ? null : { toString() { return v; }, value: parseFloat(v), unit: "px" }; },
    has(name) { return G.getComputedStyle(element).getPropertyValue(name) !== ""; },
  });
  helpers.validity = (el) => {
    const missing = el.required && (el.type === "checkbox" || el.type === "radio" ? !el.checked : el.value === "");
    return { valueMissing: !!missing, typeMismatch: false, patternMismatch: false, tooLong: false, tooShort: false, rangeUnderflow: false, rangeOverflow: false, stepMismatch: false, badInput: false, customError: false, valid: !missing };
  };
  helpers.makeInternals = (el) => ({
    shadowRoot: el.shadowRoot, form: null, states: new Set(), labels: [], willValidate: false,
    validity: { valid: true }, validationMessage: "", role: null, ariaLabel: null,
    setFormValue: noop, setValidity: noop, checkValidity: () => true, reportValidity: () => true,
  });
  // ---- events of plain objects
  const EventTarget = G.EventTarget;
  const Event = G.Event;
  const handlers = (C, types) => $host.setHandlers(C.prototype, types);
  const fire = (target, type, init, EventClass) => target.dispatchEvent(new (EventClass || Event)(type, init));
  // a message event of the browser: its data is what was sent, also
  // undefined (which the init dictionary of MessageEvent makes null)
  const fireMessage = (target, init) => {
    const event = new G.MessageEvent("message", init);
    if (init.data === undefined) Object.defineProperty(event, "data", { get: () => undefined, configurable: true });
    return target.dispatchEvent(event);
  };

  const AbortSignal = G.AbortSignal;

  // ---- URLSearchParams and URL
  class URLSearchParams {
    constructor(init = "") {
      this._list = [];
      this._url = null;
      if (init === null || init === undefined) return;
      if (typeof init === "object" || typeof init === "function") {
        if (typeof init[Symbol.iterator] === "function") {
          for (const pair of init) {
            const p = Array.from(pair);
            if (p.length !== 2) throw new TypeError("Each pair must have a name and a value");
            this._list.push([String(p[0]), String(p[1])]);
          }
        } else {
          for (const k of Object.keys(init)) this._list.push([k, String(init[k])]);
        }
      } else {
        let s = String(init);
        if (s[0] === "?") s = s.slice(1);
        this._list = $host.decodeForm(s);
      }
    }
    _update() { if (this._url) this._url._setSearch(this.toString()); }
    get size() { return this._list.length; }
    append(name, value) { this._list.push([String(name), String(value)]); this._update(); }
    delete(name, value) {
      name = String(name);
      this._list = this._list.filter((p) => !(p[0] === name && (value === undefined || p[1] === String(value))));
      this._update();
    }
    get(name) { name = String(name); const p = this._list.find((p) => p[0] === name); return p ? p[1] : null; }
    getAll(name) { name = String(name); return this._list.filter((p) => p[0] === name).map((p) => p[1]); }
    has(name, value) { name = String(name); return this._list.some((p) => p[0] === name && (value === undefined || p[1] === String(value))); }
    set(name, value) {
      name = String(name); value = String(value);
      const i = this._list.findIndex((p) => p[0] === name);
      if (i < 0) this._list.push([name, value]);
      else {
        this._list[i][1] = value;
        this._list = this._list.filter((p, j) => j <= i || p[0] !== name);
      }
      this._update();
    }
    sort() { this._list.sort((a, b) => (a[0] < b[0] ? -1 : a[0] > b[0] ? 1 : 0)); this._update(); }
    forEach(f, thisArg) { for (const [k, v] of this._list) f.call(thisArg, v, k, this); }
    keys() { return this._list.map((p) => p[0])[Symbol.iterator](); }
    values() { return this._list.map((p) => p[1])[Symbol.iterator](); }
    entries() { return this._list.map((p) => [p[0], p[1]])[Symbol.iterator](); }
    [Symbol.iterator]() { return this.entries(); }
    toString() { return $host.encodeForm(this._list); }
  }
  def("URLSearchParams", URLSearchParams);

  const blobURLs = new Map();
  const urlParts = ["href", "protocol", "username", "password", "host", "hostname", "port", "pathname", "search", "hash", "origin"];
  class URL {
    constructor(url, base) {
      const parts = $host.parseURL(String(url), base === undefined ? undefined : String(base));
      if (!parts) throw new TypeError("Failed to construct 'URL': Invalid URL");
      this._parts = parts;
      this._params = null;
    }
    static canParse(url, base) { return !!$host.parseURL(String(url), base === undefined ? undefined : String(base)); }
    static parse(url, base) { try { return new URL(url, base); } catch (e) { return null; } }
    // (File API: the blob URL store is the browser's, so that a navigation
    // or another window finds the URL; blobURLs keeps the Blob objects of this realm)
    static createObjectURL(blob) {
      const u = "blob:" + G.origin + "/" + G.crypto.randomUUID();
      blobURLs.set(u, blob);
      if (blob instanceof Blob) $host.registerBlobURL(u, blob.type, blob._bytes);
      return u;
    }
    static revokeObjectURL(u) { u = String(u); blobURLs.delete(u); $host.revokeBlobURL(u); }
    _set(part, value) {
      const href = $host.setURLPart(this._parts[0], part, String(value));
      if (href) { this._parts = $host.parseURL(href); if (this._params && part !== "search") this._params._list = $host.decodeForm(this._parts[8].slice(1)); }
    }
    _setSearch(s) { const href = $host.setURLPart(this._parts[0], "search", s); if (href) this._parts = $host.parseURL(href); }
    get href() { return this._parts[0]; }
    set href(v) { const parts = $host.parseURL(String(v)); if (!parts) throw new TypeError("Invalid URL"); this._parts = parts; if (this._params) this._params._list = $host.decodeForm(parts[8].slice(1)); }
    get origin() { return this._parts[10]; }
    get searchParams() {
      if (!this._params) { this._params = new URLSearchParams(this._parts[8]); this._params._url = this; }
      return this._params;
    }
    toString() { return this._parts[0]; }
    toJSON() { return this._parts[0]; }
  }
  for (let i = 1; i < 10; i++) {
    const part = urlParts[i];
    Object.defineProperty(URL.prototype, part, {
      get() { return this._parts[i]; },
      set(v) { this._set(part, v); if (part === "search" && this._params) this._params._list = $host.decodeForm(this._parts[8].slice(1)); },
      enumerable: true, configurable: true,
    });
  }
  def("URL", URL);
  def("webkitURL", URL);

  // ---- Blob, File, FileReader
  const encoder = new G.TextEncoder();
  // (an instance of the class C, or of the class of that name of another
  // realm: a frame's fetch() given a Blob or a stream of its parent)
  const isKind = (o, C) => {
    if (o instanceof C) return true;
    if (o === null || (typeof o !== "object" && typeof o !== "function")) return false;
    for (let p = Object.getPrototypeOf(o); p && p !== Object.prototype; p = Object.getPrototypeOf(p)) {
      const c = Object.getOwnPropertyDescriptor(p, "constructor");
      if (c && typeof c.value === "function" && c.value.name === C.name) return true;
    }
    return false;
  };
  const isArrayBuffer = (o) => o instanceof ArrayBuffer || Object.prototype.toString.call(o) === "[object ArrayBuffer]";
  const toBytes = (part) => {
    if (isKind(part, Blob)) return part._bytes;
    if (isArrayBuffer(part)) return new Uint8Array(part);
    if (ArrayBuffer.isView(part)) return new Uint8Array(part.buffer, part.byteOffset, part.byteLength);
    return encoder.encode(String(part));
  };
  class Blob {
    constructor(parts = [], options = {}) {
      const chunks = Array.from(parts, toBytes);
      let n = 0;
      for (const c of chunks) n += c.length;
      const bytes = new Uint8Array(n);
      let o = 0;
      for (const c of chunks) { bytes.set(c, o); o += c.length; }
      this._bytes = bytes;
      this.type = options && options.type ? String(options.type).toLowerCase() : "";
    }
    get size() { return this._bytes.length; }
    slice(start = 0, end = this.size, type = "") { const b = new Blob([], { type }); b._bytes = this._bytes.slice(start, end); return b; }
    arrayBuffer() { return Promise.resolve(this._bytes.slice().buffer); }
    bytes() { return Promise.resolve(this._bytes.slice()); }
    text() { return Promise.resolve($host.decodeText(this._bytes, "utf-8")); }
    stream() { return bytesStream(this._bytes); }
  }
  class File extends Blob {
    constructor(parts, name, options = {}) {
      super(parts, options);
      this.name = String(name);
      this.lastModified = options.lastModified === undefined ? Date.now() : options.lastModified;
      this.webkitRelativePath = "";
    }
  }
  class FileReader extends EventTarget {
    constructor() { super(); this.readyState = 0; this.result = null; this.error = null; }
    _read(blob, convert) {
      this.readyState = 1;
      $host.queueTask(() => {
        try { this.result = convert(blob._bytes); } catch (e) { this.error = e; }
        this.readyState = 2;
        fire(this, this.error ? "error" : "load", {}, G.ProgressEvent);
        fire(this, "loadend", {}, G.ProgressEvent);
      });
    }
    readAsText(blob, label) { this._read(blob, (b) => $host.decodeText(b, label || "utf-8")); }
    readAsArrayBuffer(blob) { this._read(blob, (b) => b.slice().buffer); }
    readAsDataURL(blob) { this._read(blob, (b) => "data:" + (blob.type || "application/octet-stream") + ";base64," + bytesToBase64(b)); }
    readAsBinaryString(blob) { this._read(blob, (b) => Array.from(b, (c) => String.fromCharCode(c)).join("")); }
    abort() { this.readyState = 2; }
  }
  FileReader.EMPTY = 0; FileReader.LOADING = 1; FileReader.DONE = 2;
  handlers(FileReader, ["load", "error", "loadend", "loadstart", "progress", "abort"]);
  const bytesToBase64 = (b) => { let s = ""; for (let i = 0; i < b.length; i++) s += String.fromCharCode(b[i]); return G.btoa(s); };
  def("Blob", Blob);
  def("File", File);
  def("FileReader", FileReader);
  // the files of a file input or of a drop: _files, an array of File
  class FileList {
    constructor() { throw new TypeError("Illegal constructor"); }
    get length() { return this._files ? this._files.length : 0; }
    item(i) { return (this._files && this._files[i >>> 0]) || null; }
    *[Symbol.iterator]() { if (this._files) yield* this._files; }
  }
  def("FileList", FileList);
  helpers.fileList = (files) => {
    const l = Object.create(FileList.prototype);
    if (files) {
      Object.defineProperty(l, "_files", { value: Array.from(files) });
      files.forEach((f, i) => Object.defineProperty(l, i, { value: f, enumerable: true }));
    }
    return l;
  };
  // (the files of a FileList given to input.files, or null)
  helpers.fileListFiles = (l) => l instanceof FileList ? Array.from(l) : null;
  // a file that the user gave (a file chooser, a drop): BYTES a Uint8Array
  // (PATH: where it is, which the application reads: FILE-PATHS)
  helpers.makeFile = (name, bytes, type, path) => {
    const f = new File([], name, { type });
    f._bytes = bytes;
    if (path) Object.defineProperty(f, "_path", { value: path });
    return f;
  };

  // ---- Streams (the WHATWG Streams Standard).  The abstract operations
  // follow the specification; their names are shortened (rs = ReadableStream,
  // rsdc = its default controller, rbc = the byte controller, ws, wsdc, ts,
  // tsdc).  The promises are reacted to with the original
  // Promise.prototype.then, which a page may replace.  The buffers of a byte
  // stream are transferred (ArrayBuffer.prototype.transfer), as the
  // specification's TransferArrayBuffer, not copied.
  const isObj = (x) => x !== null && (typeof x === "object" || typeof x === "function");
  const PromiseCtor = Promise, promiseThen = Promise.prototype.then, promiseResolve = Promise.resolve, promiseReject = Promise.reject;
  const pthen = (p, f, r) => Reflect.apply(promiseThen, p, [f, r]);
  const resolved = (v) => Reflect.apply(promiseResolve, PromiseCtor, [v]);
  // (WebIDL's "a promise resolved with": a new promise, also for a promise)
  const newResolved = (v) => Reflect.construct(PromiseCtor, [(resolve) => resolve(v)]);
  const rejected = (e) => Reflect.apply(promiseReject, PromiseCtor, [e]);
  const abTransfer = ArrayBuffer.prototype.transfer;
  const abDetached = Object.getOwnPropertyDescriptor(ArrayBuffer.prototype, "detached").get;
  const isDetached = (b) => Reflect.apply(abDetached, b, []);
  const transferBuffer = (b) => Reflect.apply(abTransfer, b, []);
  const markHandled = (p) => { pthen(p, undefined, noop); return p; };
  const deferred = () => {
    const d = { settled: false };
    d.promise = new PromiseCtor((a, b) => {
      d.resolve = (v) => { if (!d.settled) { d.settled = true; a(v); } };
      d.reject = (e) => { if (!d.settled) { d.settled = true; b(e); } };
    });
    return d;
  };
  const promiseCall = (f, thisArg, ...args) => {
    if (f === undefined) return resolved(undefined);
    try { return newResolved(Reflect.apply(f, thisArg, args)); } catch (e) { return rejected(e); }
  };
  const getMethod = (o, name) => {
    const m = o[name];
    if (m === undefined || m === null) return undefined;
    if (typeof m !== "function") throw new TypeError("'" + name + "' is not a function");
    return m;
  };
  const hwmOf = (strategy, dflt) => {
    const h = strategy.highWaterMark;
    if (h === undefined) return dflt;
    const n = Number(h);
    if (Number.isNaN(n) || n < 0) throw new RangeError("Invalid highWaterMark");
    return n;
  };
  const sizeOf = (strategy) => {
    const s = strategy.size;
    if (s === undefined) return () => 1;
    if (typeof s !== "function") throw new TypeError("The size of a queuing strategy must be a function");
    return (chunk) => s(chunk);
  };
  const enqueueSized = (c, value, size) => {
    size = Number(size);
    if (!(size >= 0) || size === Infinity) throw new RangeError("The size must be a finite, non-negative number");
    c._queue.push({ value, size });
    c._queueTotalSize += size;
  };
  const dequeueValue = (c) => {
    const p = c._queue.shift();
    if (!p) return undefined;
    c._queueTotalSize -= p.size;
    if (c._queueTotalSize < 0) c._queueTotalSize = 0;
    return p.value;
  };
  const resetQueue = (c) => { c._queue = []; c._queueTotalSize = 0; };
  const nothing = () => resolved(undefined);
  // The objects of the streams of every realm work together (a reader of a
  // frame on a stream of the page): the steps are found by keys that all the
  // realms share, and the brands are checked by the internal fields, not by
  // instanceof.
  const CancelSteps = Symbol.for("clairn.streams.CancelSteps"), PullSteps = Symbol.for("clairn.streams.PullSteps"), ReleaseSteps = Symbol.for("clairn.streams.ReleaseSteps");
  const hasOwn = (x, k) => isObj(x) && Object.prototype.hasOwnProperty.call(x, k);
  const isRBC = (x) => hasOwn(x, "_pendingPullIntos");
  const isBYOBReader = (x) => hasOwn(x, "_readIntoRequests");
  const typedArrayTag = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(Uint8Array.prototype), Symbol.toStringTag).get;
  const typedArrayCtors = { Int8Array, Uint8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float32Array, Float64Array };
  if (typeof BigInt64Array === "function") { typedArrayCtors.BigInt64Array = BigInt64Array; typedArrayCtors.BigUint64Array = BigUint64Array; }
  if (typeof Float16Array === "function") typedArrayCtors.Float16Array = Float16Array;
  // the constructor of a view (of this realm, whichever realm made the view)
  const viewCtor = (v) => { const t = Reflect.apply(typedArrayTag, v, []); return t === undefined ? DataView : typedArrayCtors[t]; };
  // the result of a read, made in the realm whose code fulfills the request
  const iterResult = (value, done) => ({ value, done });
  const illegal = () => { throw new TypeError("Illegal constructor"); };

  // -- ReadableStream
  const isRS = (x) => hasOwn(x, "_disturbed");
  const isWS = (x) => hasOwn(x, "_writeRequests");
  // the readers and the branches of a stream are made in the realm of the
  // stream (as Chrome), whichever realm's getReader() or tee() is called
  let streamRealm;
  const initRS = (s) => { s._state = "readable"; s._reader = undefined; s._storedError = undefined; s._disturbed = false; s._controller = undefined; s._realm = streamRealm; };
  class ReadableStream {
    constructor(source = undefined, strategy = undefined) {
      if (source === null) throw new TypeError("Failed to construct 'ReadableStream': The underlying source is null");
      const src = source === undefined ? {} : source;
      strategy = strategy == null ? {} : strategy;
      initRS(this);
      const type = src.type;
      if (type !== undefined && String(type) === "bytes") {
        if (strategy.size !== undefined) throw new RangeError("The strategy for a byte stream cannot have a size function");
        rbcSetupFromSource(this, src, hwmOf(strategy, 0));
      } else if (type !== undefined) {
        throw new TypeError("Failed to construct 'ReadableStream': The provided value '" + type + "' is not a valid enum value of type ReadableStreamType.");
      } else {
        const size = sizeOf(strategy);
        rsdcSetupFromSource(this, src, hwmOf(strategy, 1), size);
      }
    }
    get locked() { if (!isRS(this)) throw new TypeError("Illegal invocation"); return this._reader !== undefined; }
    cancel(reason = undefined) {
      if (!isRS(this)) return rejected(new TypeError("Illegal invocation"));
      if (this._reader) return rejected(new TypeError("Cannot cancel a locked stream"));
      return rsCancel(this, reason);
    }
    getReader(options = undefined) {
      if (options !== undefined && options !== null && !isObj(options)) throw new TypeError("Failed to execute 'getReader' on 'ReadableStream': The provided value is not of type 'ReadableStreamGetReaderOptions'.");
      const mode = options == null ? undefined : options.mode;
      const realm = isRS(this) && this._realm ? this._realm : streamRealm;
      if (mode === undefined) return realm.defaultReader(this);
      if (String(mode) === "byob") return realm.byobReader(this);
      throw new TypeError("Failed to execute 'getReader' on 'ReadableStream': The provided value '" + mode + "' is not a valid enum value of type ReadableStreamReaderMode.");
    }
    pipeThrough(transform, options = {}) {
      if (!isRS(this)) throw new TypeError("Illegal invocation");
      if (!isObj(transform) || !isRS(transform.readable)) throw new TypeError("Failed to execute 'pipeThrough' on 'ReadableStream': readable is not a ReadableStream");
      if (!isWS(transform.writable)) throw new TypeError("Failed to execute 'pipeThrough' on 'ReadableStream': writable is not a WritableStream");
      if (this.locked) throw new TypeError("Failed to execute 'pipeThrough' on 'ReadableStream': Cannot pipe a locked stream");
      if (transform.writable.locked) throw new TypeError("Failed to execute 'pipeThrough' on 'ReadableStream': Cannot pipe to a locked stream");
      const o = pipeOptions(options);
      markHandled(rsPipeTo(this, transform.writable, o[0], o[1], o[2], o[3]));
      return transform.readable;
    }
    pipeTo(dest, options = {}) {
      if (!isRS(this)) return rejected(new TypeError("Illegal invocation"));
      if (!isWS(dest)) return rejected(new TypeError("Failed to execute 'pipeTo' on 'ReadableStream': parameter 1 is not of type 'WritableStream'."));
      let o;
      try { o = pipeOptions(options); } catch (e) { return rejected(e); }
      if (this.locked) return rejected(new TypeError("Failed to execute 'pipeTo' on 'ReadableStream': Cannot pipe a locked stream"));
      if (dest.locked) return rejected(new TypeError("Failed to execute 'pipeTo' on 'ReadableStream': Cannot pipe to a locked stream"));
      return rsPipeTo(this, dest, o[0], o[1], o[2], o[3]);
    }
    tee() { return (isRS(this) && this._realm ? this._realm : streamRealm).tee(this); }
    values(options = undefined) { return rsIterator(this, !!(options != null && options.preventCancel)); }
    static from(asyncIterable) { return rsFrom(asyncIterable); }
  }
  Object.defineProperty(ReadableStream.prototype, Symbol.asyncIterator, { value: ReadableStream.prototype.values, writable: true, configurable: true });
  // (an AbortSignal of any realm)
  const abortedGetter = Object.getOwnPropertyDescriptor(AbortSignal.prototype, "aborted").get;
  const isAbortSignal = (x) => {
    if (!isObj(x)) return false;
    try { Reflect.apply(abortedGetter, x, []); return true; } catch (e) { return false; }
  };
  const pipeOptions = (options) => {
    if (options == null) options = {};
    const preventAbort = !!options.preventAbort, preventCancel = !!options.preventCancel, preventClose = !!options.preventClose;
    const signal = options.signal;
    if (signal !== undefined && !isAbortSignal(signal)) throw new TypeError("Failed to execute 'pipeTo' on 'ReadableStream': Failed to read the 'signal' property from 'StreamPipeOptions': Failed to convert value to 'AbortSignal'.");
    return [preventClose, preventAbort, preventCancel, signal];
  };
  const rsCreate = (start, pull, cancel, hwm = 1, size = () => 1) => {
    const s = Object.create(ReadableStream.prototype);
    initRS(s);
    rsdcSetup(s, start, pull, cancel, hwm, size);
    return s;
  };
  const rsCreateBytes = (start, pull, cancel) => {
    const s = Object.create(ReadableStream.prototype);
    initRS(s);
    rbcSetup(s, start, pull, cancel, 0, undefined);
    return s;
  };
  const rsCancel = (s, reason) => {
    s._disturbed = true;
    if (s._state === "closed") return resolved(undefined);
    if (s._state === "errored") return rejected(s._storedError);
    rsClose(s);
    const r = s._reader;
    if (r && r._readIntoRequests) { const reqs = r._readIntoRequests; r._readIntoRequests = []; for (const q of reqs) q.close(undefined); }
    return pthen(s._controller[CancelSteps](reason), noop);
  };
  const rsClose = (s) => {
    s._state = "closed";
    const r = s._reader;
    if (!r) return;
    r._closed.resolve(undefined);
    if (r._readRequests) { const reqs = r._readRequests; r._readRequests = []; for (const q of reqs) q.close(undefined, iterResult); }
  };
  const rsError = (s, e) => {
    s._state = "errored";
    s._storedError = e;
    const r = s._reader;
    if (!r) return;
    r._closed.reject(e);
    markHandled(r._closed.promise);
    if (r._readRequests) { const reqs = r._readRequests; r._readRequests = []; for (const q of reqs) q.error(e); }
    else { const reqs = r._readIntoRequests; r._readIntoRequests = []; for (const q of reqs) q.error(e); }
  };
  const hasDefaultReader = (s) => !!(s._reader && s._reader._readRequests);
  const hasBYOBReader = (s) => !!(s._reader && s._reader._readIntoRequests);
  const numReadRequests = (s) => (hasDefaultReader(s) ? s._reader._readRequests.length : 0);
  const numReadIntoRequests = (s) => (hasBYOBReader(s) ? s._reader._readIntoRequests.length : 0);
  const rsFulfillReadRequest = (s, chunk, done) => {
    const req = s._reader._readRequests.shift();
    if (done) req.close(undefined, iterResult); else req.chunk(chunk, iterResult);
  };
  const rsFulfillReadIntoRequest = (s, chunk, done) => {
    const req = s._reader._readIntoRequests.shift();
    if (done) req.close(chunk, iterResult); else req.chunk(chunk, iterResult);
  };

  // -- readers
  const readerInit = (r, s) => {
    if (s._reader) throw new TypeError("ReadableStreamReader constructor can only accept readable streams that are not yet locked to a reader");
    r._stream = s;
    s._reader = r;
    r._closed = deferred();
    if (s._state === "closed") r._closed.resolve(undefined);
    else if (s._state === "errored") { r._closed.reject(s._storedError); markHandled(r._closed.promise); }
  };
  const readerRelease = (r) => {
    const s = r._stream;
    const e = new TypeError("Releasing reader");
    if (r._closed.settled) r._closed = deferred();
    r._closed.reject(e);
    markHandled(r._closed.promise);
    s._controller[ReleaseSteps]();
    s._reader = undefined;
    r._stream = undefined;
  };
  const readerCancel = (r, reason) => rsCancel(r._stream, reason);
  const defaultReaderRead = (r, req) => {
    const s = r._stream;
    s._disturbed = true;
    if (s._state === "closed") req.close();
    else if (s._state === "errored") req.error(s._storedError);
    else s._controller[PullSteps](req);
  };
  const defaultReaderRelease = (r) => {
    readerRelease(r);
    const reqs = r._readRequests;
    r._readRequests = [];
    const e = new TypeError("Releasing reader");
    for (const q of reqs) q.error(e);
  };
  const readRequest = (d) => ({
    chunk: (value, make = iterResult) => d.resolve(make(value, false)),
    close: (value, make = iterResult) => d.resolve(make(value, true)),
    error: (e) => d.reject(e),
  });
  class ReadableStreamDefaultReader {
    constructor(stream) {
      if (!isRS(stream)) throw new TypeError("Failed to construct 'ReadableStreamDefaultReader': parameter 1 is not of type 'ReadableStream'.");
      readerInit(this, stream);
      this._readRequests = [];
    }
    get closed() { return hasOwn(this, "_readRequests") ? this._closed.promise : rejected(new TypeError("Illegal invocation")); }
    cancel(reason = undefined) {
      if (!hasOwn(this, "_readRequests")) return rejected(new TypeError("Illegal invocation"));
      if (!this._stream) return rejected(new TypeError("This readable stream reader has been released and cannot be used to cancel its previous owner stream"));
      return readerCancel(this, reason);
    }
    read() {
      if (!hasOwn(this, "_readRequests")) return rejected(new TypeError("Illegal invocation"));
      if (!this._stream) return rejected(new TypeError("This readable stream reader has been released and cannot be used to read from its previous owner stream"));
      const d = deferred();
      defaultReaderRead(this, readRequest(d));
      return d.promise;
    }
    releaseLock() { if (!hasOwn(this, "_readRequests")) throw new TypeError("Illegal invocation"); if (this._stream) defaultReaderRelease(this); }
  }
  class ReadableStreamBYOBReader {
    constructor(stream) {
      if (!isRS(stream)) throw new TypeError("Failed to construct 'ReadableStreamBYOBReader': parameter 1 is not of type 'ReadableStream'.");
      if (!isRBC(stream._controller)) throw new TypeError("Cannot use a BYOB reader with a non-byte stream");
      readerInit(this, stream);
      this._readIntoRequests = [];
    }
    get closed() { return isBYOBReader(this) ? this._closed.promise : rejected(new TypeError("Illegal invocation")); }
    cancel(reason = undefined) {
      if (!isBYOBReader(this)) return rejected(new TypeError("Illegal invocation"));
      if (!this._stream) return rejected(new TypeError("This readable stream reader has been released and cannot be used to cancel its previous owner stream"));
      return readerCancel(this, reason);
    }
    read(view, options = undefined) {
      if (!ArrayBuffer.isView(view)) return rejected(new TypeError("Failed to execute 'read' on 'ReadableStreamBYOBReader': parameter 1 is not of type 'ArrayBufferView'."));
      if (view.byteLength === 0) return rejected(new TypeError("This readable stream reader cannot be used to read as the view has byte length equal to 0"));
      if (view.buffer.byteLength === 0) return rejected(new TypeError("This readable stream reader cannot be used to read as the viewed array buffer has a byte length equal to 0"));
      if (isDetached(view.buffer)) return rejected(new TypeError("This readable stream reader cannot be used to read as the viewed array buffer is detached"));
      const min = options == null || options.min === undefined ? 1 : Number(options.min);
      if (!(min > 0)) return rejected(new TypeError("options.min must be greater than 0"));
      if (viewCtor(view) === DataView ? min > view.byteLength : min > view.length) return rejected(new RangeError("options.min must be less than or equal to the view's length"));
      if (!this._stream) return rejected(new TypeError("This readable stream reader has been released and cannot be used to read from its previous owner stream"));
      const d = deferred();
      const s = this._stream;
      s._disturbed = true;
      if (s._state === "errored") d.reject(s._storedError);
      else rbcPullInto(s._controller, view, min, readRequest(d));
      return d.promise;
    }
    releaseLock() {
      if (!isBYOBReader(this)) throw new TypeError("Illegal invocation");
      if (!this._stream) return;
      readerRelease(this);
      const reqs = this._readIntoRequests;
      this._readIntoRequests = [];
      const e = new TypeError("Releasing reader");
      for (const q of reqs) q.error(e);
    }
  }

  // -- ReadableStreamDefaultController
  class ReadableStreamDefaultController {
    constructor() { illegal(); }
    get desiredSize() { return rsdcDesiredSize(this); }
    close() {
      if (!rsdcCanClose(this)) throw new TypeError("Failed to execute 'close' on 'ReadableStreamDefaultController': Cannot close a readable stream that has already been requested to be closed");
      rsdcClose(this);
    }
    enqueue(chunk = undefined) {
      if (!rsdcCanClose(this)) throw new TypeError("Failed to execute 'enqueue' on 'ReadableStreamDefaultController': Cannot enqueue a chunk into a readable stream that is closed or has been requested to be closed");
      rsdcEnqueue(this, chunk);
    }
    error(e = undefined) { rsdcError(this, e); }
    [CancelSteps](reason) { resetQueue(this); const r = this._cancelAlgorithm(reason); rsdcClearAlgorithms(this); return r; }
    [PullSteps](req) {
      const s = this._stream;
      if (this._queue.length > 0) {
        const chunk = dequeueValue(this);
        if (this._closeRequested && this._queue.length === 0) { rsdcClearAlgorithms(this); rsClose(s); }
        else rsdcPullIfNeeded(this);
        req.chunk(chunk);
      } else {
        s._reader._readRequests.push(req);
        rsdcPullIfNeeded(this);
      }
    }
    [ReleaseSteps]() {}
  }
  const rsdcCanClose = (c) => !c._closeRequested && c._stream._state === "readable";
  const rsdcDesiredSize = (c) => {
    const st = c._stream._state;
    if (st === "errored") return null;
    if (st === "closed") return 0;
    return c._hwm - c._queueTotalSize;
  };
  const rsdcShouldPull = (c) => {
    if (!rsdcCanClose(c) || !c._started) return false;
    if (numReadRequests(c._stream) > 0) return true;
    return rsdcDesiredSize(c) > 0;
  };
  const rsdcPullIfNeeded = (c) => {
    if (!rsdcShouldPull(c)) return;
    if (c._pulling) { c._pullAgain = true; return; }
    c._pulling = true;
    pthen(c._pullAlgorithm(), () => {
      c._pulling = false;
      if (c._pullAgain) { c._pullAgain = false; rsdcPullIfNeeded(c); }
    }, (e) => rsdcError(c, e));
  };
  const rsdcClearAlgorithms = (c) => { c._pullAlgorithm = nothing; c._cancelAlgorithm = nothing; c._strategySize = () => 1; };
  const rsdcClose = (c) => {
    if (!rsdcCanClose(c)) return;
    c._closeRequested = true;
    if (c._queue.length === 0) { rsdcClearAlgorithms(c); rsClose(c._stream); }
  };
  const rsdcEnqueue = (c, chunk) => {
    if (!rsdcCanClose(c)) return;
    const s = c._stream;
    if (numReadRequests(s) > 0) rsFulfillReadRequest(s, chunk, false);
    else {
      try { enqueueSized(c, chunk, c._strategySize(chunk)); } catch (e) { rsdcError(c, e); throw e; }
    }
    rsdcPullIfNeeded(c);
  };
  const rsdcError = (c, e) => {
    if (c._stream._state !== "readable") return;
    resetQueue(c);
    rsdcClearAlgorithms(c);
    rsError(c._stream, e);
  };
  const rsdcSetup = (s, start, pull, cancel, hwm, size) => {
    const c = Object.create(ReadableStreamDefaultController.prototype);
    c._stream = s;
    resetQueue(c);
    c._started = c._closeRequested = c._pullAgain = c._pulling = false;
    c._strategySize = size; c._hwm = hwm;
    c._pullAlgorithm = pull; c._cancelAlgorithm = cancel;
    s._controller = c;
    const r = start(c);
    pthen(newResolved(r), () => { c._started = true; rsdcPullIfNeeded(c); }, (e) => rsdcError(c, e));
  };
  const rsdcSetupFromSource = (s, src, hwm, size) => {
    const cancel = getMethod(src, "cancel"), pull = getMethod(src, "pull"), start = getMethod(src, "start");
    rsdcSetup(s, (c) => (start ? Reflect.apply(start, src, [c]) : undefined), () => promiseCall(pull, src, s._controller), (r) => promiseCall(cancel, src, r), hwm, size);
  };

  // -- ReadableByteStreamController
  class ReadableStreamBYOBRequest {
    constructor() { illegal(); }
    get view() { if (!hasOwn(this, "_view")) throw new TypeError("Illegal invocation"); return this._view; }
    respond(bytesWritten) {
      if (arguments.length < 1) throw new TypeError("Failed to execute 'respond' on 'ReadableStreamBYOBRequest': 1 argument required, but only 0 present.");
      if (!this._controller) throw new TypeError("This BYOB request has been invalidated");
      if (isDetached(this._view.buffer)) throw new TypeError("The BYOB request's buffer has been detached and so cannot be used as a response");
      rbcRespond(this._controller, Number(bytesWritten));
    }
    respondWithNewView(view) {
      if (!ArrayBuffer.isView(view)) throw new TypeError("Failed to execute 'respondWithNewView' on 'ReadableStreamBYOBRequest': parameter 1 is not of type 'ArrayBufferView'.");
      if (!this._controller) throw new TypeError("This BYOB request has been invalidated");
      if (isDetached(view.buffer)) throw new TypeError("The given view's buffer has been detached and so cannot be used as a response");
      rbcRespondWithNewView(this._controller, view);
    }
  }
  class ReadableByteStreamController {
    constructor() { illegal(); }
    get byobRequest() { if (!isRBC(this)) throw new TypeError("Illegal invocation"); return rbcGetBYOBRequest(this); }
    get desiredSize() { return rbcDesiredSize(this); }
    close() {
      if (this._closeRequested) throw new TypeError("The stream has already been closed; do not close it again!");
      if (this._stream._state !== "readable") throw new TypeError("The stream (in " + this._stream._state + " state) is not in the readable state and cannot be closed");
      rbcClose(this);
    }
    enqueue(chunk) {
      if (!ArrayBuffer.isView(chunk)) throw new TypeError("Failed to execute 'enqueue' on 'ReadableByteStreamController': parameter 1 is not of type 'ArrayBufferView'.");
      if (chunk.byteLength === 0) throw new TypeError("chunk must have non-zero byteLength");
      if (chunk.buffer.byteLength === 0) throw new TypeError("chunk's buffer must have non-zero byteLength");
      if (this._closeRequested) throw new TypeError("stream is closed or draining");
      if (this._stream._state !== "readable") throw new TypeError("The stream (in " + this._stream._state + " state) is not in the readable state and cannot be enqueued to");
      rbcEnqueue(this, chunk);
    }
    error(e = undefined) { rbcError(this, e); }
    [CancelSteps](reason) {
      rbcClearPendingPullIntos(this);
      resetQueue(this);
      const r = this._cancelAlgorithm(reason);
      rbcClearAlgorithms(this);
      return r;
    }
    [PullSteps](req) {
      const s = this._stream;
      if (this._queueTotalSize > 0) { rbcFillReadRequestFromQueue(this, req); return; }
      const auto = this._autoAllocateChunkSize;
      if (auto !== undefined) {
        let buffer;
        try { buffer = new ArrayBuffer(auto); } catch (e) { req.error(e); return; }
        this._pendingPullIntos.push({ buffer, bufferByteLength: auto, byteOffset: 0, byteLength: auto, bytesFilled: 0, minimumFill: 1, elementSize: 1, ctor: Uint8Array, readerType: "default" });
      }
      s._reader._readRequests.push(req);
      rbcPullIfNeeded(this);
    }
    [ReleaseSteps]() {
      if (this._pendingPullIntos.length > 0) {
        const first = this._pendingPullIntos[0];
        first.readerType = "none";
        this._pendingPullIntos = [first];
      }
    }
  }
  // the queue of a byte controller holds Uint8Arrays; _queueTotalSize is in bytes
  const rbcSetup = (s, start, pull, cancel, hwm, auto) => {
    const c = Object.create(ReadableByteStreamController.prototype);
    c._stream = s;
    c._pullAgain = c._pulling = false;
    c._byobRequest = null;
    resetQueue(c);
    c._closeRequested = c._started = false;
    c._hwm = hwm;
    c._pullAlgorithm = pull; c._cancelAlgorithm = cancel;
    c._autoAllocateChunkSize = auto;
    c._pendingPullIntos = [];
    s._controller = c;
    const r = start(c);
    pthen(newResolved(r), () => { c._started = true; rbcPullIfNeeded(c); }, (e) => rbcError(c, e));
  };
  const rbcSetupFromSource = (s, src, hwm) => {
    const autoValue = src.autoAllocateChunkSize;
    const cancel = getMethod(src, "cancel"), pull = getMethod(src, "pull"), start = getMethod(src, "start");
    let auto;
    if (autoValue !== undefined) {
      auto = Number(autoValue);
      if (!(auto > 0) || !Number.isFinite(auto)) throw new TypeError("autoAllocateChunkSize must be greater than 0");
      auto = Math.floor(auto);
    }
    rbcSetup(s, (c) => (start ? Reflect.apply(start, src, [c]) : undefined), () => promiseCall(pull, src, s._controller), (r) => promiseCall(cancel, src, r), hwm, auto);
  };
  const rbcClearAlgorithms = (c) => { c._pullAlgorithm = nothing; c._cancelAlgorithm = nothing; };
  const rbcInvalidateBYOBRequest = (c) => {
    if (!c._byobRequest) return;
    c._byobRequest._controller = undefined;
    c._byobRequest._view = null;
    c._byobRequest = null;
  };
  const rbcClearPendingPullIntos = (c) => { rbcInvalidateBYOBRequest(c); c._pendingPullIntos = []; };
  const rbcDesiredSize = (c) => {
    const st = c._stream._state;
    if (st === "errored") return null;
    if (st === "closed") return 0;
    return c._hwm - c._queueTotalSize;
  };
  const rbcShouldPull = (c) => {
    const s = c._stream;
    if (s._state !== "readable" || c._closeRequested || !c._started) return false;
    if (numReadRequests(s) > 0 || numReadIntoRequests(s) > 0) return true;
    return rbcDesiredSize(c) > 0;
  };
  const rbcPullIfNeeded = (c) => {
    if (!rbcShouldPull(c)) return;
    if (c._pulling) { c._pullAgain = true; return; }
    c._pulling = true;
    pthen(c._pullAlgorithm(), () => {
      c._pulling = false;
      if (c._pullAgain) { c._pullAgain = false; rbcPullIfNeeded(c); }
    }, (e) => rbcError(c, e));
  };
  const rbcError = (c, e) => {
    if (c._stream._state !== "readable") return;
    rbcClearPendingPullIntos(c);
    resetQueue(c);
    rbcClearAlgorithms(c);
    rsError(c._stream, e);
  };
  const rbcClose = (c) => {
    const s = c._stream;
    if (c._closeRequested || s._state !== "readable") return;
    if (c._queueTotalSize > 0) { c._closeRequested = true; return; }
    if (c._pendingPullIntos.length > 0) {
      const first = c._pendingPullIntos[0];
      if (first.bytesFilled % first.elementSize !== 0) {
        const e = new TypeError("Insufficient bytes to fill elements in the given buffer");
        rbcError(c, e);
        throw e;
      }
    }
    rbcClearAlgorithms(c);
    rsClose(s);
  };
  const rbcEnqueueChunk = (c, bytes) => { c._queue.push(bytes); c._queueTotalSize += bytes.length; };
  const rbcEnqueueClonedChunk = (c, buffer, offset, length) => rbcEnqueueChunk(c, new Uint8Array(buffer, offset, length).slice());
  const rbcEnqueueDetachedPullInto = (c, desc) => {
    if (desc.bytesFilled > 0) rbcEnqueueClonedChunk(c, desc.buffer, desc.byteOffset, desc.bytesFilled);
    rbcShiftPendingPullInto(c);
  };
  const rbcShiftPendingPullInto = (c) => c._pendingPullIntos.shift();
  const rbcEnqueue = (c, chunk) => {
    const s = c._stream;
    if (c._closeRequested || s._state !== "readable") return;
    if (isDetached(chunk.buffer)) throw new TypeError("chunk's buffer is detached and so cannot be enqueued");
    const byteOffset = chunk.byteOffset, byteLength = chunk.byteLength;
    const bytes = new Uint8Array(transferBuffer(chunk.buffer), byteOffset, byteLength);
    if (c._pendingPullIntos.length > 0) {
      const first = c._pendingPullIntos[0];
      if (isDetached(first.buffer)) throw new TypeError("The BYOB request's buffer has been detached and so cannot be filled with an enqueued chunk");
      rbcInvalidateBYOBRequest(c);
      first.buffer = transferBuffer(first.buffer);
      if (first.readerType === "none") rbcEnqueueDetachedPullInto(c, first);
    }
    if (hasDefaultReader(s)) {
      rbcProcessReadRequestsUsingQueue(c);
      if (numReadRequests(s) === 0) rbcEnqueueChunk(c, bytes);
      else {
        if (c._pendingPullIntos.length > 0) rbcShiftPendingPullInto(c);
        rsFulfillReadRequest(s, bytes, false);
      }
    } else if (hasBYOBReader(s)) {
      rbcEnqueueChunk(c, bytes);
      for (const desc of rbcProcessPullIntosUsingQueue(c)) rbcCommitPullInto(s, desc);
    } else rbcEnqueueChunk(c, bytes);
    rbcPullIfNeeded(c);
  };
  const rbcFillPullIntoFromQueue = (c, desc) => {
    const maxBytesToCopy = Math.min(c._queueTotalSize, desc.byteLength - desc.bytesFilled);
    const maxBytesFilled = desc.bytesFilled + maxBytesToCopy;
    let remaining = maxBytesToCopy, ready = false;
    const maxAligned = maxBytesFilled - (maxBytesFilled % desc.elementSize);
    if (maxAligned >= desc.minimumFill) { remaining = maxAligned - desc.bytesFilled; ready = true; }
    while (remaining > 0) {
      const head = c._queue[0];
      const n = Math.min(remaining, head.length);
      new Uint8Array(desc.buffer, desc.byteOffset + desc.bytesFilled, n).set(head.subarray(0, n));
      if (head.length === n) c._queue.shift(); else c._queue[0] = head.subarray(n);
      c._queueTotalSize -= n;
      rbcInvalidateBYOBRequest(c);
      desc.bytesFilled += n;
      remaining -= n;
    }
    return ready;
  };
  const rbcConvertPullInto = (desc) => new desc.ctor(desc.buffer, desc.byteOffset, desc.bytesFilled / desc.elementSize);
  const rbcCommitPullInto = (s, desc) => {
    const done = s._state === "closed";
    const view = rbcConvertPullInto(desc);
    if (desc.readerType === "default") rsFulfillReadRequest(s, view, done);
    else rsFulfillReadIntoRequest(s, view, done);
  };
  const rbcProcessPullIntosUsingQueue = (c) => {
    const filled = [];
    while (c._pendingPullIntos.length > 0 && c._queueTotalSize > 0) {
      const desc = c._pendingPullIntos[0];
      if (rbcFillPullIntoFromQueue(c, desc)) { rbcShiftPendingPullInto(c); filled.push(desc); }
      else break;
    }
    return filled;
  };
  const rbcHandleQueueDrain = (c) => {
    if (c._queueTotalSize === 0 && c._closeRequested) { rbcClearAlgorithms(c); rsClose(c._stream); }
    else rbcPullIfNeeded(c);
  };
  const rbcFillReadRequestFromQueue = (c, req) => {
    const entry = c._queue.shift();
    c._queueTotalSize -= entry.length;
    rbcHandleQueueDrain(c);
    req.chunk(entry);
  };
  const rbcProcessReadRequestsUsingQueue = (c) => {
    const r = c._stream._reader;
    while (r._readRequests.length > 0 && c._queueTotalSize > 0) rbcFillReadRequestFromQueue(c, r._readRequests.shift());
  };
  const rbcPullInto = (c, view, min, req) => {
    const s = c._stream;
    const ctor = viewCtor(view);
    const elementSize = ctor === DataView ? 1 : ctor.BYTES_PER_ELEMENT;
    const byteOffset = view.byteOffset, byteLength = view.byteLength;
    let buffer;
    try { buffer = transferBuffer(view.buffer); } catch (e) { req.error(e); return; }
    const desc = { buffer, bufferByteLength: buffer.byteLength, byteOffset, byteLength, bytesFilled: 0, minimumFill: min * elementSize, elementSize, ctor, readerType: "byob" };
    if (c._pendingPullIntos.length > 0) { c._pendingPullIntos.push(desc); s._reader._readIntoRequests.push(req); return; }
    if (s._state === "closed") { req.close(new ctor(desc.buffer, desc.byteOffset, 0)); return; }
    if (c._queueTotalSize > 0) {
      if (rbcFillPullIntoFromQueue(c, desc)) { const filled = rbcConvertPullInto(desc); rbcHandleQueueDrain(c); req.chunk(filled); return; }
      if (c._closeRequested) { const e = new TypeError("Insufficient bytes to fill elements in the given buffer"); rbcError(c, e); req.error(e); return; }
    }
    c._pendingPullIntos.push(desc);
    s._reader._readIntoRequests.push(req);
    rbcPullIfNeeded(c);
  };
  const rbcGetBYOBRequest = (c) => {
    if (c._byobRequest === null && c._pendingPullIntos.length > 0) {
      const first = c._pendingPullIntos[0];
      const req = Object.create(ReadableStreamBYOBRequest.prototype);
      req._controller = c;
      req._view = new Uint8Array(first.buffer, first.byteOffset + first.bytesFilled, first.byteLength - first.bytesFilled);
      c._byobRequest = req;
    }
    return c._byobRequest;
  };
  const rbcRespond = (c, n) => {
    const first = c._pendingPullIntos[0];
    if (c._stream._state === "closed") { if (n !== 0) throw new TypeError("bytesWritten must be 0 when calling respond() on a closed stream"); }
    else {
      if (n === 0) throw new TypeError("bytesWritten must be greater than 0 when calling respond() on a readable stream");
      if (!(first.bytesFilled + n <= first.byteLength)) throw new RangeError("bytesWritten out of range");
    }
    first.buffer = transferBuffer(first.buffer);
    rbcRespondInternal(c, n);
  };
  const rbcRespondWithNewView = (c, view) => {
    const first = c._pendingPullIntos[0];
    const st = c._stream._state;
    if (st === "closed") { if (view.byteLength !== 0) throw new TypeError("The view's length must be 0 when calling respondWithNewView() on a closed stream"); }
    else if (view.byteLength === 0) throw new TypeError("The view's length must be greater than 0 when calling respondWithNewView() on a readable stream");
    if (first.byteOffset + first.bytesFilled !== view.byteOffset) throw new RangeError("The region specified by view does not match byobRequest");
    if (first.bufferByteLength !== view.buffer.byteLength) throw new RangeError("The buffer of view has different capacity than byobRequest");
    if (first.bytesFilled + view.byteLength > first.byteLength) throw new RangeError("The region specified by view is larger than byobRequest");
    const viewByteLength = view.byteLength;
    first.buffer = transferBuffer(view.buffer);
    rbcRespondInternal(c, viewByteLength);
  };
  const rbcRespondInternal = (c, n) => {
    const first = c._pendingPullIntos[0];
    const s = c._stream;
    rbcInvalidateBYOBRequest(c);
    if (s._state === "closed") {
      if (first.readerType === "none") rbcShiftPendingPullInto(c);
      if (hasBYOBReader(s)) while (numReadIntoRequests(s) > 0) rbcCommitPullInto(s, rbcShiftPendingPullInto(c));
    } else {
      first.bytesFilled += n;
      if (first.readerType === "none") {
        rbcEnqueueDetachedPullInto(c, first);
        for (const desc of rbcProcessPullIntosUsingQueue(c)) rbcCommitPullInto(s, desc);
      } else if (first.bytesFilled >= first.minimumFill) {
        rbcShiftPendingPullInto(c);
        const remainder = first.bytesFilled % first.elementSize;
        if (remainder > 0) rbcEnqueueClonedChunk(c, first.buffer, first.byteOffset + first.bytesFilled - remainder, remainder);
        first.bytesFilled -= remainder;
        const filled = rbcProcessPullIntosUsingQueue(c);
        rbcCommitPullInto(s, first);
        for (const desc of filled) rbcCommitPullInto(s, desc);
      }
    }
    rbcPullIfNeeded(c);
  };
  // -- tee, async iteration, from
  const rsTee = (s) => {
    if (isRBC(s._controller)) return rbcTee(s);
    const reader = new ReadableStreamDefaultReader(s);
    let reading = false, readAgain = false, canceled1 = false, canceled2 = false, reason1, reason2, b1, b2;
    const cancelDone = deferred();
    const pull = () => {
      if (reading) { readAgain = true; return resolved(undefined); }
      reading = true;
      defaultReaderRead(reader, {
        chunk: (chunk) => {
          G.queueMicrotask(() => {
            readAgain = false;
            if (!canceled1) rsdcEnqueue(b1._controller, chunk);
            if (!canceled2) rsdcEnqueue(b2._controller, chunk);
            reading = false;
            if (readAgain) pull();
          });
        },
        close: () => {
          reading = false;
          if (!canceled1) rsdcClose(b1._controller);
          if (!canceled2) rsdcClose(b2._controller);
          if (!canceled1 || !canceled2) cancelDone.resolve(undefined);
        },
        error: () => { reading = false; },
      });
      return resolved(undefined);
    };
    const cancel = (branch) => (reason) => {
      if (branch === 1) { canceled1 = true; reason1 = reason; } else { canceled2 = true; reason2 = reason; }
      if (canceled1 && canceled2) cancelDone.resolve(rsCancel(s, [reason1, reason2]));
      return cancelDone.promise;
    };
    b1 = rsCreate(noop, pull, cancel(1));
    b2 = rsCreate(noop, pull, cancel(2));
    pthen(reader._closed.promise, undefined, (e) => {
      rsdcError(b1._controller, e);
      rsdcError(b2._controller, e);
      if (!canceled1 || !canceled2) cancelDone.resolve(undefined);
    });
    return [b1, b2];
  };
  // (ReadableByteStreamTee) a branch with a BYOB request reads into its view
  const cloneAsUint8Array = (o) => new Uint8Array(o.buffer.slice(o.byteOffset, o.byteOffset + o.byteLength));
  const rbcTee = (s) => {
    let reader = new ReadableStreamDefaultReader(s);
    let reading = false, readAgain1 = false, readAgain2 = false, canceled1 = false, canceled2 = false, reason1, reason2, b1, b2;
    const cancelDone = deferred();
    const forwardReaderError = (r) => {
      pthen(r._closed.promise, undefined, (e) => {
        if (r !== reader) return;
        rbcError(b1._controller, e);
        rbcError(b2._controller, e);
        if (!canceled1 || !canceled2) cancelDone.resolve(undefined);
      });
    };
    const pullAgain = () => { if (readAgain1) pull1(); else if (readAgain2) pull2(); };
    const pullWithDefaultReader = () => {
      if (isBYOBReader(reader)) {
        reader.releaseLock();
        reader = new ReadableStreamDefaultReader(s);
        forwardReaderError(reader);
      }
      defaultReaderRead(reader, {
        chunk: (chunk) => G.queueMicrotask(() => {
          readAgain1 = readAgain2 = false;
          let chunk2 = chunk;
          if (!canceled1 && !canceled2) chunk2 = cloneAsUint8Array(chunk);
          if (!canceled1) rbcEnqueue(b1._controller, chunk);
          if (!canceled2) rbcEnqueue(b2._controller, chunk2);
          reading = false;
          pullAgain();
        }),
        close: () => {
          reading = false;
          if (!canceled1) rbcClose(b1._controller);
          if (!canceled2) rbcClose(b2._controller);
          if (b1._controller._pendingPullIntos.length > 0) rbcRespond(b1._controller, 0);
          if (b2._controller._pendingPullIntos.length > 0) rbcRespond(b2._controller, 0);
          if (!canceled1 || !canceled2) cancelDone.resolve(undefined);
        },
        error: () => { reading = false; },
      });
    };
    const pullWithBYOBReader = (view, forBranch2) => {
      if (!isBYOBReader(reader)) {
        reader.releaseLock();
        reader = new ReadableStreamBYOBReader(s);
        forwardReaderError(reader);
      }
      const byobBranch = forBranch2 ? b2 : b1, otherBranch = forBranch2 ? b1 : b2;
      const req = {
        chunk: (chunk) => G.queueMicrotask(() => {
          readAgain1 = readAgain2 = false;
          const byobCanceled = forBranch2 ? canceled2 : canceled1, otherCanceled = forBranch2 ? canceled1 : canceled2;
          if (!otherCanceled) {
            const clone = cloneAsUint8Array(chunk);
            if (!byobCanceled) rbcRespondWithNewView(byobBranch._controller, chunk);
            rbcEnqueue(otherBranch._controller, clone);
          } else if (!byobCanceled) rbcRespondWithNewView(byobBranch._controller, chunk);
          reading = false;
          pullAgain();
        }),
        close: (chunk) => {
          reading = false;
          const byobCanceled = forBranch2 ? canceled2 : canceled1, otherCanceled = forBranch2 ? canceled1 : canceled2;
          if (!byobCanceled) rbcClose(byobBranch._controller);
          if (!otherCanceled) rbcClose(otherBranch._controller);
          if (chunk !== undefined) {
            if (!byobCanceled) rbcRespondWithNewView(byobBranch._controller, chunk);
            if (!otherCanceled && otherBranch._controller._pendingPullIntos.length > 0) rbcRespond(otherBranch._controller, 0);
          }
          if (!byobCanceled || !otherCanceled) cancelDone.resolve(undefined);
        },
        error: () => { reading = false; },
      };
      s._disturbed = true;
      if (s._state === "errored") req.error(s._storedError);
      else rbcPullInto(s._controller, view, 1, req);
    };
    const pullBranch = (forBranch2) => {
      if (reading) { if (forBranch2) readAgain2 = true; else readAgain1 = true; return resolved(undefined); }
      reading = true;
      const req = rbcGetBYOBRequest((forBranch2 ? b2 : b1)._controller);
      if (req === null) pullWithDefaultReader(); else pullWithBYOBReader(req._view, forBranch2);
      return resolved(undefined);
    };
    const pull1 = () => pullBranch(false), pull2 = () => pullBranch(true);
    const cancel = (branch) => (reason) => {
      if (branch === 1) { canceled1 = true; reason1 = reason; } else { canceled2 = true; reason2 = reason; }
      if (canceled1 && canceled2) cancelDone.resolve(rsCancel(s, [reason1, reason2]));
      return cancelDone.promise;
    };
    b1 = rsCreateBytes(noop, pull1, cancel(1));
    b2 = rsCreateBytes(noop, pull2, cancel(2));
    forwardReaderError(reader);
    return [b1, b2];
  };
  streamRealm = { defaultReader: (s) => new ReadableStreamDefaultReader(s), byobReader: (s) => new ReadableStreamBYOBReader(s), tee: rsTee };
  let asyncIteratorPrototype = Object.prototype;
  try { asyncIteratorPrototype = Object.getPrototypeOf(Object.getPrototypeOf((async function* () {}).prototype)); } catch (e) {}
  const rsIteratorPrototype = Object.create(asyncIteratorPrototype);
  // (the steps of WebIDL's asynchronous iterators: next() and return() wait
  // for the call before them)
  Object.defineProperties(rsIteratorPrototype, {
    next: {
      value: function next() {
        const step = () => {
          if (this._finished) return resolved({ value: undefined, done: true });
          const reader = this._reader;
          const d = deferred();
          defaultReaderRead(reader, {
            chunk: (value) => d.resolve({ value, done: false }),
            close: () => { defaultReaderRelease(reader); d.resolve({ value: undefined, done: true }); },
            error: (e) => { defaultReaderRelease(reader); d.reject(e); },
          });
          return pthen(d.promise,
            (r) => { this._ongoing = undefined; if (r.done) this._finished = true; return r; },
            (e) => { this._ongoing = undefined; this._finished = true; throw e; });
        };
        this._ongoing = this._ongoing ? pthen(this._ongoing, step, step) : step();
        return this._ongoing;
      },
      writable: true, configurable: true, enumerable: true,
    },
    return: {
      value: {
        return(value) {
          const step = () => {
            if (this._finished) return resolved(undefined);
            this._finished = true;
            const reader = this._reader;
            if (!this._preventCancel) {
              const r = readerCancel(reader, value);
              defaultReaderRelease(reader);
              return r;
            }
            defaultReaderRelease(reader);
            return resolved(undefined);
          };
          this._ongoing = this._ongoing ? pthen(this._ongoing, step, step) : step();
          return pthen(this._ongoing, () => ({ value, done: true }));
        },
      }.return,
      writable: true, configurable: true, enumerable: true,
    },
    [Symbol.toStringTag]: { value: "ReadableStream AsyncIterator", configurable: true },
  });
  const rsIterator = (s, preventCancel) => {
    const it = Object.create(rsIteratorPrototype);
    it._reader = new ReadableStreamDefaultReader(s);
    it._preventCancel = preventCancel;
    it._ongoing = undefined;
    it._finished = false;
    return it;
  };
  const rsFrom = (iterable) => {
    if (!isObj(iterable)) throw new TypeError("Failed to execute 'from' on 'ReadableStream': The provided value is not iterable");
    let iterator;
    const am = iterable[Symbol.asyncIterator];
    if (am != null) iterator = Reflect.apply(am, iterable, []);
    else {
      const sm = iterable[Symbol.iterator];
      if (sm == null) throw new TypeError("Failed to execute 'from' on 'ReadableStream': The provided value is not iterable");
      const it = Reflect.apply(sm, iterable, []);
      if (!isObj(it)) throw new TypeError("The iterator is not an object");
      const next = it.next;
      iterator = {
        next() { try { const r = Reflect.apply(next, it, []); return pthen(resolved(r.value), (value) => ({ value, done: !!r.done })); } catch (e) { return rejected(e); } },
        return(v) { const m = it.return; if (m == null) return resolved({ value: v, done: true }); return promiseCall(m, it, v); },
      };
    }
    if (!isObj(iterator)) throw new TypeError("The iterator is not an object");
    const next = iterator.next;
    let s;
    s = rsCreate(noop, () => {
      let p;
      try { p = resolved(Reflect.apply(next, iterator, [])); } catch (e) { return rejected(e); }
      return pthen(p, (r) => {
        if (!isObj(r)) throw new TypeError("The iterator result is not an object");
        if (r.done) rsdcClose(s._controller); else rsdcEnqueue(s._controller, r.value);
      });
    }, (reason) => {
      let m;
      try { m = iterator.return; } catch (e) { return rejected(e); }
      if (m == null) return resolved(undefined);
      return pthen(promiseCall(m, iterator, reason), (r) => { if (!isObj(r)) throw new TypeError("The iterator result is not an object"); });
    }, 0);
    return s;
  };

  // -- WritableStream
  const initWS = (s) => {
    s._state = "writable"; s._storedError = undefined; s._writer = undefined; s._controller = undefined;
    s._inFlightWriteRequest = undefined; s._closeRequest = undefined; s._inFlightCloseRequest = undefined;
    s._pendingAbortRequest = undefined; s._writeRequests = []; s._backpressure = false;
    s._realm = streamRealm;
  };
  class WritableStream {
    constructor(sink = undefined, strategy = undefined) {
      if (sink === null) throw new TypeError("Failed to construct 'WritableStream': The underlying sink is null");
      const snk = sink === undefined ? {} : sink;
      strategy = strategy == null ? {} : strategy;
      // the strategy is converted before the sink
      strategy = { highWaterMark: strategy.highWaterMark, size: strategy.size };
      const abort = getMethod(snk, "abort"), close = getMethod(snk, "close"), start = getMethod(snk, "start"), write = getMethod(snk, "write");
      if (snk.type !== undefined) throw new RangeError("Failed to construct 'WritableStream': Invalid type is specified");
      const size = sizeOf(strategy), hwm = hwmOf(strategy, 1);
      initWS(this);
      wsdcSetup(this, (c) => (start ? Reflect.apply(start, snk, [c]) : undefined), (chunk) => promiseCall(write, snk, chunk, this._controller),
                () => promiseCall(close, snk), (r) => promiseCall(abort, snk, r), hwm, size);
    }
    get locked() { if (!isWS(this)) throw new TypeError("Illegal invocation"); return this._writer !== undefined; }
    abort(reason = undefined) {
      if (!isWS(this)) return rejected(new TypeError("Illegal invocation"));
      if (this._writer) return rejected(new TypeError("Failed to execute 'abort' on 'WritableStream': Cannot abort a locked stream"));
      return wsAbort(this, reason);
    }
    close() {
      if (!isWS(this)) return rejected(new TypeError("Illegal invocation"));
      if (this._writer) return rejected(new TypeError("Failed to execute 'close' on 'WritableStream': Cannot close a locked stream"));
      if (wsCloseQueuedOrInFlight(this)) return rejected(new TypeError("Failed to execute 'close' on 'WritableStream': Cannot close a stream that has already been closed"));
      return wsClose(this);
    }
    getWriter() { return new WritableStreamDefaultWriter(this); }
  }
  const wsCreate = (start, write, close, abort, hwm = 1, size = () => 1) => {
    const s = Object.create(WritableStream.prototype);
    initWS(s);
    wsdcSetup(s, start, write, close, abort, hwm, size);
    return s;
  };
  const wsAbort = (s, reason) => {
    if (s._state === "closed" || s._state === "errored") return resolved(undefined);
    s._controller._abortController.abort(reason);
    const state = s._state;
    if (state === "closed" || state === "errored") return resolved(undefined);
    if (s._pendingAbortRequest) return s._pendingAbortRequest.d.promise;
    let wasAlreadyErroring = false;
    if (state === "erroring") { wasAlreadyErroring = true; reason = undefined; }
    const d = deferred();
    s._pendingAbortRequest = { d, reason, wasAlreadyErroring };
    if (!wasAlreadyErroring) wsStartErroring(s, reason);
    return d.promise;
  };
  const wsClose = (s) => {
    const state = s._state;
    if (state === "closed" || state === "errored") return rejected(new TypeError("The stream (in " + state + " state) is not in the writable state and cannot be closed"));
    const d = deferred();
    s._closeRequest = d;
    if (s._writer && s._backpressure && state === "writable") s._writer._ready.resolve(undefined);
    wsdcClose(s._controller);
    return d.promise;
  };
  const wsDealWithRejection = (s, e) => { if (s._state === "writable") wsStartErroring(s, e); else wsFinishErroring(s); };
  const wsStartErroring = (s, reason) => {
    s._state = "erroring";
    s._storedError = reason;
    if (s._writer) writerEnsureReadyRejected(s._writer, reason);
    if (!wsHasOperationMarkedInFlight(s) && s._controller._started) wsFinishErroring(s);
  };
  const wsFinishErroring = (s) => {
    s._state = "errored";
    resetQueue(s._controller);
    const e = s._storedError;
    const reqs = s._writeRequests;
    s._writeRequests = [];
    for (const r of reqs) r.reject(e);
    const ar = s._pendingAbortRequest;
    if (!ar) { wsRejectCloseAndClosedPromiseIfNeeded(s); return; }
    s._pendingAbortRequest = undefined;
    if (ar.wasAlreadyErroring) { ar.d.reject(e); wsRejectCloseAndClosedPromiseIfNeeded(s); return; }
    const c = s._controller;
    const p = c._abortAlgorithm(ar.reason);
    wsdcClearAlgorithms(c);
    pthen(p, () => { ar.d.resolve(undefined); wsRejectCloseAndClosedPromiseIfNeeded(s); },
           (r) => { ar.d.reject(r); wsRejectCloseAndClosedPromiseIfNeeded(s); });
  };
  const wsFinishInFlightWrite = (s) => { s._inFlightWriteRequest.resolve(undefined); s._inFlightWriteRequest = undefined; };
  const wsFinishInFlightWriteWithError = (s, e) => { s._inFlightWriteRequest.reject(e); s._inFlightWriteRequest = undefined; wsDealWithRejection(s, e); };
  const wsFinishInFlightClose = (s) => {
    s._inFlightCloseRequest.resolve(undefined);
    s._inFlightCloseRequest = undefined;
    if (s._state === "erroring") {
      s._storedError = undefined;
      if (s._pendingAbortRequest) { s._pendingAbortRequest.d.resolve(undefined); s._pendingAbortRequest = undefined; }
    }
    s._state = "closed";
    if (s._writer) s._writer._closed.resolve(undefined);
  };
  const wsFinishInFlightCloseWithError = (s, e) => {
    s._inFlightCloseRequest.reject(e);
    s._inFlightCloseRequest = undefined;
    if (s._pendingAbortRequest) { s._pendingAbortRequest.d.reject(e); s._pendingAbortRequest = undefined; }
    wsDealWithRejection(s, e);
  };
  const wsCloseQueuedOrInFlight = (s) => !!(s._closeRequest || s._inFlightCloseRequest);
  const wsHasOperationMarkedInFlight = (s) => !!(s._inFlightWriteRequest || s._inFlightCloseRequest);
  const wsRejectCloseAndClosedPromiseIfNeeded = (s) => {
    if (s._closeRequest) { s._closeRequest.reject(s._storedError); s._closeRequest = undefined; }
    const w = s._writer;
    if (w) { w._closed.reject(s._storedError); markHandled(w._closed.promise); }
  };
  const wsUpdateBackpressure = (s, bp) => {
    const w = s._writer;
    if (w && bp !== s._backpressure) { if (bp) w._ready = deferred(); else w._ready.resolve(undefined); }
    s._backpressure = bp;
  };

  // -- WritableStreamDefaultWriter
  const rejectedDeferred = (e) => { const d = deferred(); d.reject(e); markHandled(d.promise); return d; };
  const resolvedDeferred = () => { const d = deferred(); d.resolve(undefined); return d; };
  class WritableStreamDefaultWriter {
    constructor(stream) {
      if (!isWS(stream)) throw new TypeError("Failed to construct 'WritableStreamDefaultWriter': parameter 1 is not of type 'WritableStream'.");
      if (stream._writer) throw new TypeError("Failed to construct 'WritableStreamDefaultWriter': Cannot create writer when WritableStream is locked");
      this._stream = stream;
      stream._writer = this;
      const state = stream._state;
      if (state === "writable") {
        this._ready = !wsCloseQueuedOrInFlight(stream) && stream._backpressure ? deferred() : resolvedDeferred();
        this._closed = deferred();
      } else if (state === "erroring") {
        this._ready = rejectedDeferred(stream._storedError);
        this._closed = deferred();
      } else if (state === "closed") {
        this._ready = resolvedDeferred();
        this._closed = resolvedDeferred();
      } else {
        this._ready = rejectedDeferred(stream._storedError);
        this._closed = rejectedDeferred(stream._storedError);
      }
    }
    get closed() { return hasOwn(this, "_ready") ? this._closed.promise : rejected(new TypeError("Illegal invocation")); }
    get desiredSize() {
      if (!this._stream) throw new TypeError("Failed to read the 'desiredSize' property from 'WritableStreamDefaultWriter': This writable stream writer has been released and cannot be used to get the desired size");
      return writerGetDesiredSize(this);
    }
    get ready() { return hasOwn(this, "_ready") ? this._ready.promise : rejected(new TypeError("Illegal invocation")); }
    abort(reason = undefined) {
      if (!hasOwn(this, "_ready")) return rejected(new TypeError("Illegal invocation"));
      if (!this._stream) return rejected(new TypeError("This writable stream writer has been released and cannot be used to abort"));
      return wsAbort(this._stream, reason);
    }
    close() {
      if (!hasOwn(this, "_ready")) return rejected(new TypeError("Illegal invocation"));
      const s = this._stream;
      if (!s) return rejected(new TypeError("This writable stream writer has been released and cannot be used to close"));
      if (wsCloseQueuedOrInFlight(s)) return rejected(new TypeError("Cannot close an already-closing stream"));
      return wsClose(s);
    }
    releaseLock() { if (!hasOwn(this, "_ready")) throw new TypeError("Illegal invocation"); if (this._stream) writerRelease(this); }
    write(chunk = undefined) {
      if (!hasOwn(this, "_ready")) return rejected(new TypeError("Illegal invocation"));
      if (!this._stream) return rejected(new TypeError("This writable stream writer has been released and cannot be used to write"));
      return writerWrite(this, chunk);
    }
  }
  const writerEnsureReadyRejected = (w, e) => { if (w._ready.settled) w._ready = deferred(); w._ready.reject(e); markHandled(w._ready.promise); };
  const writerEnsureClosedRejected = (w, e) => { if (w._closed.settled) w._closed = deferred(); w._closed.reject(e); markHandled(w._closed.promise); };
  const writerGetDesiredSize = (w) => {
    const s = w._stream, st = s._state;
    if (st === "errored" || st === "erroring") return null;
    if (st === "closed") return 0;
    return s._controller._hwm - s._controller._queueTotalSize;
  };
  const writerRelease = (w) => {
    const s = w._stream;
    const e = new TypeError("This writable stream writer has been released");
    writerEnsureReadyRejected(w, e);
    writerEnsureClosedRejected(w, e);
    s._writer = undefined;
    w._stream = undefined;
  };
  const writerWrite = (w, chunk) => {
    const s = w._stream, c = s._controller;
    const size = wsdcGetChunkSize(c, chunk);
    if (s !== w._stream) return rejected(new TypeError("The writer was released"));
    const st = s._state;
    if (st === "errored") return rejected(s._storedError);
    if (wsCloseQueuedOrInFlight(s) || st === "closed") return rejected(new TypeError("The stream is closing or closed and cannot be written to"));
    if (st === "erroring") return rejected(s._storedError);
    const d = deferred();
    s._writeRequests.push(d);
    wsdcWrite(c, chunk, size);
    return d.promise;
  };
  const writerCloseWithErrorPropagation = (w) => {
    const s = w._stream, st = s._state;
    if (wsCloseQueuedOrInFlight(s) || st === "closed") return resolved(undefined);
    if (st === "errored") return rejected(s._storedError);
    return wsClose(s);
  };

  // -- WritableStreamDefaultController
  const closeSentinel = {};
  class WritableStreamDefaultController {
    constructor() { illegal(); }
    get signal() { return this._abortController.signal; }
    error(e = undefined) { if (this._stream._state === "writable") wsdcError(this, e); }
  }
  const wsdcSetup = (s, start, write, close, abort, hwm, size) => {
    const c = Object.create(WritableStreamDefaultController.prototype);
    c._stream = s;
    s._controller = c;
    resetQueue(c);
    c._abortController = new G.AbortController();
    c._started = false;
    c._strategySize = size; c._hwm = hwm;
    c._writeAlgorithm = write; c._closeAlgorithm = close; c._abortAlgorithm = abort;
    wsUpdateBackpressure(s, wsdcGetBackpressure(c));
    const r = start(c);
    pthen(newResolved(r), () => { c._started = true; wsdcAdvanceQueueIfNeeded(c); }, (e) => { c._started = true; wsDealWithRejection(s, e); });
  };
  const wsdcClearAlgorithms = (c) => { c._writeAlgorithm = nothing; c._closeAlgorithm = nothing; c._abortAlgorithm = nothing; c._strategySize = undefined; };
  const wsdcClose = (c) => { enqueueSized(c, closeSentinel, 0); wsdcAdvanceQueueIfNeeded(c); };
  const wsdcGetChunkSize = (c, chunk) => {
    if (!c._strategySize) return 1;
    try { return c._strategySize(chunk); } catch (e) { wsdcErrorIfNeeded(c, e); return 1; }
  };
  const wsdcGetBackpressure = (c) => c._hwm - c._queueTotalSize <= 0;
  const wsdcWrite = (c, chunk, size) => {
    try { enqueueSized(c, chunk, size); } catch (e) { wsdcErrorIfNeeded(c, e); return; }
    const s = c._stream;
    if (!wsCloseQueuedOrInFlight(s) && s._state === "writable") wsUpdateBackpressure(s, wsdcGetBackpressure(c));
    wsdcAdvanceQueueIfNeeded(c);
  };
  const wsdcAdvanceQueueIfNeeded = (c) => {
    const s = c._stream;
    if (!c._started || s._inFlightWriteRequest) return;
    if (s._state === "erroring") { wsFinishErroring(s); return; }
    if (s._state !== "writable" || c._queue.length === 0) return;
    const value = c._queue[0].value;
    if (value === closeSentinel) wsdcProcessClose(c); else wsdcProcessWrite(c, value);
  };
  const wsdcErrorIfNeeded = (c, e) => { if (c._stream._state === "writable") wsdcError(c, e); };
  const wsdcProcessClose = (c) => {
    const s = c._stream;
    s._inFlightCloseRequest = s._closeRequest;
    s._closeRequest = undefined;
    dequeueValue(c);
    const p = c._closeAlgorithm();
    wsdcClearAlgorithms(c);
    pthen(p, () => wsFinishInFlightClose(s), (r) => wsFinishInFlightCloseWithError(s, r));
  };
  const wsdcProcessWrite = (c, chunk) => {
    const s = c._stream;
    s._inFlightWriteRequest = s._writeRequests.shift();
    pthen(c._writeAlgorithm(chunk), () => {
      wsFinishInFlightWrite(s);
      const st = s._state;
      dequeueValue(c);
      if (!wsCloseQueuedOrInFlight(s) && st === "writable") wsUpdateBackpressure(s, wsdcGetBackpressure(c));
      wsdcAdvanceQueueIfNeeded(c);
    }, (r) => {
      if (s._state === "writable") wsdcClearAlgorithms(c);
      wsFinishInFlightWriteWithError(s, r);
    });
  };
  const wsdcError = (c, e) => { wsdcClearAlgorithms(c); wsStartErroring(c._stream, e); };

  // -- pipeTo
  const rsPipeTo = (source, dest, preventClose, preventAbort, preventCancel, signal) => {
    const reader = new ReadableStreamDefaultReader(source);
    const writer = new WritableStreamDefaultWriter(dest);
    source._disturbed = true;
    let shuttingDown = false, currentWrite = resolved(undefined), abortAlgorithm;
    const d = deferred();
    const finalize = (isError, error) => {
      writerRelease(writer);
      defaultReaderRelease(reader);
      if (signal) signal.removeEventListener("abort", abortAlgorithm);
      if (isError) d.reject(error); else d.resolve(undefined);
    };
    const waitForWrites = () => { const old = currentWrite; return pthen(old, () => (old !== currentWrite ? waitForWrites() : undefined)); };
    const afterWrites = (f) => {
      if (dest._state === "writable" && !wsCloseQueuedOrInFlight(dest)) pthen(waitForWrites(), f); else f();
    };
    const shutdownWithAction = (action, isError, error) => {
      if (shuttingDown) return;
      shuttingDown = true;
      afterWrites(() => {
        let p;
        try { p = resolved(action()); } catch (e) { p = rejected(e); }
        pthen(p, () => finalize(isError, error), (e) => finalize(true, e));
      });
    };
    const shutdown = (isError, error) => {
      if (shuttingDown) return;
      shuttingDown = true;
      afterWrites(() => finalize(isError, error));
    };
    if (signal) {
      abortAlgorithm = () => {
        const error = signal.reason;
        shutdownWithAction(() => Promise.all([
          !preventAbort && dest._state === "writable" ? wsAbort(dest, error) : undefined,
          !preventCancel && source._state === "readable" ? rsCancel(source, error) : undefined,
        ]), true, error);
      };
      if (signal.aborted) { abortAlgorithm(); return d.promise; }
      signal.addEventListener("abort", abortAlgorithm);
    }
    const sourceErrored = (e) => { if (!preventAbort) shutdownWithAction(() => wsAbort(dest, e), true, e); else shutdown(true, e); };
    const destErrored = (e) => { if (!preventCancel) shutdownWithAction(() => rsCancel(source, e), true, e); else shutdown(true, e); };
    const sourceClosed = () => { if (!preventClose) shutdownWithAction(() => writerCloseWithErrorPropagation(writer)); else shutdown(); };
    const destClosed = () => {
      const e = new TypeError("the destination writable stream closed before all data could be piped to it");
      if (!preventCancel) shutdownWithAction(() => rsCancel(source, e), true, e); else shutdown(true, e);
    };
    if (source._state === "errored") sourceErrored(source._storedError);
    else if (dest._state === "errored" || dest._state === "erroring") destErrored(dest._storedError);
    else if (source._state === "closed") sourceClosed();
    else if (wsCloseQueuedOrInFlight(dest) || dest._state === "closed") destClosed();
    if (shuttingDown) return d.promise;
    pthen(reader._closed.promise, () => { if (!shuttingDown) sourceClosed(); }, (e) => { if (!shuttingDown) sourceErrored(e); });
    pthen(writer._closed.promise, undefined, (e) => { if (!shuttingDown && writer._stream) destErrored(e); });
    const read = () => {
      if (shuttingDown || !reader._stream) return;
      defaultReaderRead(reader, {
        // (a microtask: enqueue() must not call the sink's write synchronously)
        chunk: (chunk) => G.queueMicrotask(() => { currentWrite = pthen(writerWrite(writer, chunk), noop, noop); step(); }),
        close: noop,
        error: noop,
      });
    };
    const step = () => { if (!shuttingDown) pthen(writer._ready.promise, read, noop); };
    // (the first read is at once when the destination has room, as in
    // Chrome: a source that starts later is pulled only once)
    const size = writerGetDesiredSize(writer);
    if (size !== null && size > 0) read(); else step();
    return d.promise;
  };

  // -- TransformStream
  class TransformStream {
    constructor(transformer = undefined, writableStrategy = undefined, readableStrategy = undefined) {
      if (transformer === null) throw new TypeError("Failed to construct 'TransformStream': The transformer is null");
      const t = transformer === undefined ? {} : transformer;
      writableStrategy = writableStrategy == null ? {} : writableStrategy;
      readableStrategy = readableStrategy == null ? {} : readableStrategy;
      const cancel = getMethod(t, "cancel"), flush = getMethod(t, "flush"), start = getMethod(t, "start"), transform = getMethod(t, "transform");
      if (t.readableType !== undefined) throw new RangeError("Failed to construct 'TransformStream': Invalid readableType is specified");
      if (t.writableType !== undefined) throw new RangeError("Failed to construct 'TransformStream': Invalid writableType is specified");
      const rHwm = hwmOf(readableStrategy, 0), rSize = sizeOf(readableStrategy);
      const wHwm = hwmOf(writableStrategy, 1), wSize = sizeOf(writableStrategy);
      const startDone = deferred();
      tsInit(this, startDone.promise, wHwm, wSize, rHwm, rSize);
      const c = Object.create(TransformStreamDefaultController.prototype);
      tsdcSetup(this, c,
                transform ? (chunk) => promiseCall(transform, t, chunk, c) : (chunk) => { try { tsdcEnqueue(c, chunk); return resolved(undefined); } catch (e) { return rejected(e); } },
                () => promiseCall(flush, t, c), (r) => promiseCall(cancel, t, r));
      if (start) startDone.resolve(Reflect.apply(start, t, [c])); else startDone.resolve(undefined);
    }
    get readable() { if (!hasOwn(this, "_readable")) throw new TypeError("Illegal invocation"); return this._readable; }
    get writable() { if (!hasOwn(this, "_readable")) throw new TypeError("Illegal invocation"); return this._writable; }
  }
  const tsInit = (s, startPromise, wHwm, wSize, rHwm, rSize) => {
    s._writable = wsCreate(() => startPromise, (chunk) => tsSinkWrite(s, chunk), () => tsSinkClose(s), (r) => tsSinkAbort(s, r), wHwm, wSize);
    s._readable = rsCreate(() => startPromise, () => tsSourcePull(s), (r) => tsSourceCancel(s, r), rHwm, rSize);
    s._backpressure = undefined; s._backpressureChange = undefined;
    tsSetBackpressure(s, true);
    s._controller = undefined;
  };
  const tsError = (s, e) => { rsdcError(s._readable._controller, e); tsErrorWritableAndUnblockWrite(s, e); };
  const tsErrorWritableAndUnblockWrite = (s, e) => { tsdcClearAlgorithms(s._controller); wsdcErrorIfNeeded(s._writable._controller, e); tsUnblockWrite(s); };
  const tsUnblockWrite = (s) => { if (s._backpressure) tsSetBackpressure(s, false); };
  const tsSetBackpressure = (s, bp) => {
    if (s._backpressureChange) s._backpressureChange.resolve(undefined);
    s._backpressureChange = deferred();
    s._backpressure = bp;
  };
  class TransformStreamDefaultController {
    constructor() { illegal(); }
    get desiredSize() { return rsdcDesiredSize(this._stream._readable._controller); }
    enqueue(chunk = undefined) { tsdcEnqueue(this, chunk); }
    error(e = undefined) { tsError(this._stream, e); }
    terminate() { tsdcTerminate(this); }
  }
  const tsdcSetup = (s, c, transform, flush, cancel) => {
    c._stream = s;
    s._controller = c;
    c._transformAlgorithm = transform; c._flushAlgorithm = flush; c._cancelAlgorithm = cancel;
    c._finish = undefined;
  };
  const tsdcClearAlgorithms = (c) => { c._transformAlgorithm = nothing; c._flushAlgorithm = nothing; c._cancelAlgorithm = nothing; };
  const tsdcEnqueue = (c, chunk) => {
    const s = c._stream, rc = s._readable._controller;
    if (!rsdcCanClose(rc)) throw new TypeError("Failed to execute 'enqueue' on 'TransformStreamDefaultController': Readable side is not in a state that permits enqueue");
    try { rsdcEnqueue(rc, chunk); } catch (e) { tsErrorWritableAndUnblockWrite(s, e); throw s._readable._storedError; }
    if (!rsdcShouldPull(rc) !== s._backpressure) tsSetBackpressure(s, true);
  };
  const tsdcTerminate = (c) => {
    const s = c._stream;
    rsdcClose(s._readable._controller);
    tsErrorWritableAndUnblockWrite(s, new TypeError("The transform stream has been terminated"));
  };
  const tsdcPerformTransform = (c, chunk) => pthen(c._transformAlgorithm(chunk), undefined, (r) => { tsError(c._stream, r); throw r; });
  const tsSinkWrite = (s, chunk) => {
    const c = s._controller;
    if (s._backpressure) {
      return pthen(s._backpressureChange.promise, () => {
        const w = s._writable;
        if (w._state === "erroring") throw w._storedError;
        return tsdcPerformTransform(c, chunk);
      });
    }
    return tsdcPerformTransform(c, chunk);
  };
  const tsFinish = (c, algorithm, onDone, onError) => {
    if (c._finish) return c._finish.promise;
    const f = c._finish = deferred();
    const p = algorithm();
    tsdcClearAlgorithms(c);
    pthen(p, () => onDone(f), (e) => { onError(e); f.reject(e); });
    return f.promise;
  };
  const tsSinkAbort = (s, reason) => {
    const c = s._controller, r = s._readable;
    return tsFinish(c, () => c._cancelAlgorithm(reason),
                    (f) => { if (r._state === "errored") f.reject(r._storedError); else { rsdcError(r._controller, reason); f.resolve(undefined); } },
                    (e) => rsdcError(r._controller, e));
  };
  const tsSinkClose = (s) => {
    const c = s._controller, r = s._readable;
    return tsFinish(c, () => c._flushAlgorithm(),
                    (f) => { if (r._state === "errored") f.reject(r._storedError); else { rsdcClose(r._controller); f.resolve(undefined); } },
                    (e) => rsdcError(r._controller, e));
  };
  const tsSourcePull = (s) => { tsSetBackpressure(s, false); return s._backpressureChange.promise; };
  const tsSourceCancel = (s, reason) => {
    const c = s._controller, w = s._writable;
    return tsFinish(c, () => c._cancelAlgorithm(reason),
                    (f) => { if (w._state === "errored") f.reject(w._storedError); else { wsdcErrorIfNeeded(w._controller, reason); tsUnblockWrite(s); f.resolve(undefined); } },
                    (e) => { wsdcErrorIfNeeded(w._controller, e); tsUnblockWrite(s); });
  };

  // -- queuing strategies
  // (methods: no prototype, not constructors)
  const countSize = { size() { return 1; } }.size;
  const byteLengthSize = { size(chunk) { return chunk.byteLength; } }.size;
  const strategyInit = (o, init, name) => {
    if (!isObj(init) || init.highWaterMark === undefined) throw new TypeError("Failed to construct '" + name + "': Failed to read the 'highWaterMark' property from 'QueuingStrategyInit': Required member is undefined.");
    o._hwm = Number(init.highWaterMark);
  };
  class CountQueuingStrategy {
    constructor(init) { strategyInit(this, init, "CountQueuingStrategy"); }
    get highWaterMark() { if (!hasOwn(this, "_hwm")) throw new TypeError("Illegal invocation"); return this._hwm; }
    get size() { if (!hasOwn(this, "_hwm")) throw new TypeError("Illegal invocation"); return countSize; }
  }
  class ByteLengthQueuingStrategy {
    constructor(init) { strategyInit(this, init, "ByteLengthQueuingStrategy"); }
    get highWaterMark() { if (!hasOwn(this, "_hwm")) throw new TypeError("Illegal invocation"); return this._hwm; }
    get size() { if (!hasOwn(this, "_hwm")) throw new TypeError("Illegal invocation"); return byteLengthSize; }
  }

  // -- TextEncoderStream, TextDecoderStream
  class TextEncoderStream {
    constructor() {
      let pending = "";
      this._ts = new TransformStream({
        transform(chunk, c) {
          let s = pending + String(chunk);
          pending = "";
          const last = s.length ? s.charCodeAt(s.length - 1) : 0;
          if (last >= 0xd800 && last <= 0xdbff) { pending = s.slice(-1); s = s.slice(0, -1); }
          if (s.length) c.enqueue(encoder.encode(s));
        },
        flush(c) { if (pending) c.enqueue(new Uint8Array([0xef, 0xbf, 0xbd])); },
      });
    }
    get encoding() { return "utf-8"; }
    get readable() { return this._ts.readable; }
    get writable() { return this._ts.writable; }
  }
  class TextDecoderStream {
    constructor(label = "utf-8", options = {}) {
      const decoder = new G.TextDecoder(label, options);
      this._decoder = decoder;
      this._ts = new TransformStream({
        transform(chunk, c) {
          if (!(chunk instanceof ArrayBuffer || ArrayBuffer.isView(chunk))) throw new TypeError("Failed to execute 'decode' on 'TextDecoder': parameter 1 is not of type '(ArrayBuffer or ArrayBufferView)'.");
          const s = decoder.decode(chunk, { stream: true });
          if (s) c.enqueue(s);
        },
        flush(c) { const s = decoder.decode(); if (s) c.enqueue(s); },
      });
    }
    get encoding() { return this._decoder.encoding; }
    get fatal() { return this._decoder.fatal; }
    get ignoreBOM() { return this._decoder.ignoreBOM; }
    get readable() { return this._ts.readable; }
    get writable() { return this._ts.writable; }
  }

  // -- CompressionStream, DecompressionStream: each chunk is compressed
  // ($host.deflater) or decompressed ($host.inflater) as it comes.
  const checkCompressionFormat = (format, name) => {
    format = String(format);
    if (format !== "gzip" && format !== "deflate" && format !== "deflate-raw" && format !== "brotli")
      throw new TypeError("Failed to construct '" + name + "': Unsupported compression format: '" + format + "'");
    return format;
  };
  const chunkBytes = (chunk) => {
    if (chunk instanceof ArrayBuffer) return new Uint8Array(chunk);
    if (ArrayBuffer.isView(chunk)) return new Uint8Array(chunk.buffer, chunk.byteOffset, chunk.byteLength);
    throw new TypeError("The provided value is not of type '(ArrayBuffer or ArrayBufferView)'");
  };
  class CompressionStream {
    constructor(format) {
      if (arguments.length < 1) throw new TypeError("Failed to construct 'CompressionStream': 1 argument required, but only 0 present.");
      format = checkCompressionFormat(format, "CompressionStream");
      const deflate = $host.deflater(format);
      this._ts = new TransformStream({
        transform(chunk, c) {
          const out = deflate(chunkBytes(chunk), false);
          if (out.length) c.enqueue(out);
        },
        flush(c) { c.enqueue(deflate(new Uint8Array(0), true)); },
      });
    }
    get readable() { return this._ts.readable; }
    get writable() { return this._ts.writable; }
  }
  class DecompressionStream {
    constructor(format) {
      if (arguments.length < 1) throw new TypeError("Failed to construct 'DecompressionStream': 1 argument required, but only 0 present.");
      format = checkCompressionFormat(format, "DecompressionStream");
      const inflate = $host.inflater(format);
      const step = (c, bytes, end) => {
        const [out, failed] = inflate(bytes, end);
        if (out.length) c.enqueue(out);
        if (failed) throw new TypeError("Failed to decompress: the input is not valid " + format + " data");
      };
      this._ts = new TransformStream({
        transform(chunk, c) { step(c, chunkBytes(chunk), false); },
        flush(c) { step(c, new Uint8Array(0), true); },
      });
    }
    get readable() { return this._ts.readable; }
    get writable() { return this._ts.writable; }
  }

  for (const C of [CompressionStream, DecompressionStream, ReadableStream, ReadableStreamDefaultReader, ReadableStreamBYOBReader, ReadableStreamDefaultController,
                   ReadableByteStreamController, ReadableStreamBYOBRequest, WritableStream, WritableStreamDefaultWriter,
                   WritableStreamDefaultController, TransformStream, TransformStreamDefaultController,
                   CountQueuingStrategy, ByteLengthQueuingStrategy, TextEncoderStream, TextDecoderStream]) {
    // (the members of a WebIDL interface are enumerable)
    for (const o of [C, C.prototype])
      for (const k of Object.getOwnPropertyNames(o))
        if (k !== "constructor" && k !== "prototype" && k !== "length" && k !== "name")
          Object.defineProperty(o, k, { enumerable: true });
    def(C.name, C);
  }

  // a byte stream over bytes that are all there (Blob.stream(), the bodies);
  // a copy is enqueued, since enqueueing transfers the buffer
  const bytesStream = (bytes) => rsCreateBytes((c) => { if (bytes.length) rbcEnqueue(c, bytes.slice()); rbcClose(c); }, nothing, nothing);
  // all the bytes of STREAM, which must give Uint8Arrays; a loop, not a
  // recursion, while the chunks are there
  const readAllBytes = (stream) => new Promise((resolve, reject) => {
    const reader = new ReadableStreamDefaultReader(stream);
    const chunks = [];
    let inLoop = false, again = false;
    const req = {
      chunk: (c) => {
        if (!(c instanceof Uint8Array || Object.prototype.toString.call(c) === "[object Uint8Array]")) { reject(new TypeError("Received non-Uint8Array chunk")); readerCancel(reader, undefined); return; }
        chunks.push(c);
        if (inLoop) again = true; else loop();
      },
      close: () => {
        let n = 0;
        for (const c of chunks) n += c.length;
        const out = new Uint8Array(n);
        let o = 0;
        for (const c of chunks) { out.set(c, o); o += c.length; }
        resolve(out);
      },
      error: reject,
    };
    const loop = () => {
      inLoop = true;
      do { again = false; defaultReaderRead(reader, req); } while (again);
      inLoop = false;
    };
    loop();
  });

  // ---- FormData
  class FormData {
    constructor(form, submitter) {
      this._list = [];
      if (form) {
        for (const el of Array.from(form.elements)) {
          if (!el.name || el.disabled) continue;
          const tag = el.localName, type = el.type;
          if (tag === "button" || type === "submit" || type === "button" || type === "reset" || type === "image") {
            if (el !== submitter) continue;
          }
          if ((type === "checkbox" || type === "radio") && !el.checked) continue;
          // (HTML: constructing the entry list) a file input sends each of its
          // files, or with none an empty file without a name
          if (type === "file") {
            const files = Array.from(el.files || []);
            if (files.length === 0) this._list.push([el.name, new File([], "", { type: "application/octet-stream" })]);
            for (const f of files) this._list.push([el.name, f]);
            continue;
          }
          if (tag === "select") { for (const o of Array.from(el.options)) if (o.selected && !o.disabled) this._list.push([el.name, o.value]); continue; }
          if (tag === "fieldset" || tag === "object" || tag === "output") continue;
          if (tag === "textarea" && String(el.getAttribute("wrap")).toLowerCase() === "hard") { this._list.push([el.name, $host.textareaHardValue(el)]); continue; }
          this._list.push([el.name, el.value]);
        }
      }
    }
    append(name, value, filename) { this._list.push([String(name), this._value(value, filename)]); }
    _value(value, filename) { if (value instanceof Blob) return filename === undefined && value instanceof File ? value : new File([value], filename === undefined ? "blob" : filename, { type: value.type }); return String(value); }
    delete(name) { name = String(name); this._list = this._list.filter((p) => p[0] !== name); }
    get(name) { name = String(name); const p = this._list.find((p) => p[0] === name); return p ? p[1] : null; }
    getAll(name) { name = String(name); return this._list.filter((p) => p[0] === name).map((p) => p[1]); }
    has(name) { name = String(name); return this._list.some((p) => p[0] === name); }
    set(name, value, filename) {
      name = String(name); value = this._value(value, filename);
      const i = this._list.findIndex((p) => p[0] === name);
      if (i < 0) this._list.push([name, value]);
      else { this._list[i][1] = value; this._list = this._list.filter((p, j) => j <= i || p[0] !== name); }
    }
    forEach(f, thisArg) { for (const [k, v] of this._list) f.call(thisArg, v, k, this); }
    keys() { return this._list.map((p) => p[0])[Symbol.iterator](); }
    values() { return this._list.map((p) => p[1])[Symbol.iterator](); }
    entries() { return this._list.map((p) => [p[0], p[1]])[Symbol.iterator](); }
    [Symbol.iterator]() { return this.entries(); }
  }
  def("FormData", FormData);
  // [name, value] of a string; [name, file name, bytes, type] of a file
  // (the formData of the navigate event of a form POST: Navigation API)
  helpers.formDataOf = (form, submitter) => new FormData(form, submitter);
  helpers.formEntries = (form, submitter) => new FormData(form, submitter)._list.map((p) =>
    typeof p[1] === "string" ? p : [p[0], p[1].name, p[1]._bytes, p[1].type || "application/octet-stream"]);

  // ---- Headers, Request, Response, fetch
  class Headers {
    constructor(init) {
      this._list = [];
      if (init instanceof Headers) this._list = init._list.map((p) => [p[0], p[1]]);
      else if (Array.isArray(init)) for (const p of init) this.append(p[0], p[1]);
      // (an iterable is a sequence of pairs: the Headers of another window too)
      else if (init && typeof init === "object" && typeof init[Symbol.iterator] === "function") for (const p of init) this.append(p[0], p[1]);
      else if (init && typeof init === "object") for (const k of Object.keys(init)) this.append(k, init[k]);
    }
    append(name, value) { this._list.push([String(name).toLowerCase(), String(value).trim()]); }
    delete(name) { name = String(name).toLowerCase(); this._list = this._list.filter((p) => p[0] !== name); }
    get(name) { name = String(name).toLowerCase(); const v = this._list.filter((p) => p[0] === name).map((p) => p[1]); return v.length ? v.join(", ") : null; }
    getSetCookie() { return this._list.filter((p) => p[0] === "set-cookie").map((p) => p[1]); }
    has(name) { name = String(name).toLowerCase(); return this._list.some((p) => p[0] === name); }
    set(name, value) { this.delete(name); this.append(name, value); }
    _sorted() { const names = [...new Set(this._list.map((p) => p[0]))].sort(); return names.map((n) => [n, this.get(n)]); }
    forEach(f, thisArg) { for (const [k, v] of this._sorted()) f.call(thisArg, v, k, this); }
    keys() { return this._sorted().map((p) => p[0])[Symbol.iterator](); }
    values() { return this._sorted().map((p) => p[1])[Symbol.iterator](); }
    entries() { return this._sorted()[Symbol.iterator](); }
    [Symbol.iterator]() { return this.entries(); }
  }
  def("Headers", Headers);

  // [bytes or string or null, content type or null] of a body
  const extractBody = (body) => {
    if (body === null || body === undefined) return [null, null];
    if (typeof body === "string") return [body, "text/plain;charset=UTF-8"];
    if (isKind(body, URLSearchParams)) return [body.toString(), "application/x-www-form-urlencoded;charset=UTF-8"];
    if (isKind(body, FormData)) {
      const boundary = "----ClairnFormBoundary" + Math.random().toString(36).slice(2);
      const parts = [];
      // (HTML: multipart/form-data encoding) line breaks are CR LF; in the header, " CR LF are escaped
      const crlf = (s) => s.replace(/\r\n|\r|\n/g, "\r\n");
      const quote = (s) => s.replace(/\n/g, "%0A").replace(/\r/g, "%0D").replace(/"/g, "%22");
      for (const [name, value] of body._list) {
        const n = quote(crlf(name));
        if (typeof value === "string") parts.push("--" + boundary + '\r\nContent-Disposition: form-data; name="' + n + '"\r\n\r\n' + crlf(value) + "\r\n");
        else { parts.push("--" + boundary + '\r\nContent-Disposition: form-data; name="' + n + '"; filename="' + quote(value.name) + '"\r\nContent-Type: ' + (value.type || "application/octet-stream") + "\r\n\r\n"); parts.push(value); parts.push("\r\n"); }
      }
      parts.push("--" + boundary + "--\r\n");
      return [new Blob(parts)._bytes, "multipart/form-data; boundary=" + boundary];
    }
    if (isKind(body, Blob)) return [body._bytes, body.type || null];
    if (isArrayBuffer(body) || ArrayBuffer.isView(body)) return [toBytes(body), null];
    if (isKind(body, ReadableStream)) return [null, null];
    return [String(body), "text/plain;charset=UTF-8"];
  };
  const bodyMixin = (C) => {
    Object.assign(C.prototype, {
      // the body is _bytes (all there) until something asks for .body, or _stream.
      // (Fetch: fully read) the bytes come in a task, as in browsers
      _consume() {
        if (this.bodyUsed) return Promise.reject(new TypeError("body stream already read"));
        let p;
        if (this._stream) {
          if (this._stream.locked) return Promise.reject(new TypeError("body stream is locked"));
          p = readAllBytes(this._stream);
        } else {
          // (a null body is not used by reading it)
          if (this._bytes !== null && this._bytes !== undefined) this._used = true;
          p = Promise.resolve(this._bytes || new Uint8Array(0));
        }
        return p.then((b) => new Promise((resolve) => $host.queueTask(() => resolve(b))));
      },
      _cloneBody(to) {
        if (this.bodyUsed || (this._stream && this._stream.locked)) throw new TypeError("Response body is already used");
        if (this._stream) { const [a, b] = rsTee(this._stream); this._stream = a; to._stream = b; to._bytes = null; }
        else to._bytes = this._bytes;
      },
      arrayBuffer() { return this._consume().then((b) => b.slice().buffer); },
      bytes() { return this._consume().then((b) => b.slice()); },
      blob() { return this._consume().then((b) => new Blob([b], { type: this.headers.get("content-type") || "" })); },
      text() { return this._consume().then((b) => $host.decodeText(b, "utf-8")); },
      json() { return this.text().then(JSON.parse); },
      formData() { return this.text().then((t) => { const f = new FormData(); for (const [k, v] of $host.decodeForm(t)) f.append(k, v); return f; }); },
    });
    Object.defineProperty(C.prototype, "body", {
      get() { if (!this._stream && this._bytes && !this._used) this._stream = bytesStream(this._bytes); return this._stream || null; },
      configurable: true, enumerable: true,
    });
    Object.defineProperty(C.prototype, "bodyUsed", {
      get() { return this._stream ? this._stream._disturbed : !!this._used; },
      configurable: true, enumerable: true,
    });
  };
  const bodyBytes = (b) => (b === null ? null : typeof b === "string" ? encoder.encode(b) : b);
  class Request {
    constructor(input, init = {}) {
      // (also a Request of another window: a frame's fetch(new Request(...)))
      const from = input instanceof Request || (input !== null && typeof input === "object" && typeof input.url === "string" && Object.getPrototypeOf(input) && Object.getPrototypeOf(input).constructor && Object.getPrototypeOf(input).constructor.name === "Request") ? input : null;
      this.url = from ? from.url : $host.resolveURL(String(input));
      if (this.url === null) throw new TypeError("Failed to parse URL from " + input);
      if (!from && /^[a-z][a-z0-9+.-]*:\/\/[^\/?#]*@/i.test(this.url)) throw new TypeError("Failed to construct 'Request': Request cannot be constructed from a URL that includes credentials: " + input);
      if (init.method !== undefined) {
        // (Fetch: a method is a token; CONNECT, TRACE and TRACK are
        // forbidden; the standard ones are normalized to upper case)
        const m = String(init.method), up = m.toUpperCase();
        if (!/^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/.test(m)) throw new TypeError("Failed to construct 'Request': '" + m + "' is not a valid HTTP method.");
        if (up === "CONNECT" || up === "TRACE" || up === "TRACK") throw new TypeError("Failed to construct 'Request': '" + m + "' HTTP method is unsupported.");
        this.method = ["DELETE", "GET", "HEAD", "OPTIONS", "POST", "PUT"].includes(up) ? up : m;
      } else this.method = from ? from.method : "GET";
      if ((this.method === "GET" || this.method === "HEAD")
          && ((init.body !== undefined && init.body !== null) || (from && (from._bytes != null || from._stream))))
        throw new TypeError("Failed to construct 'Request': Request with GET/HEAD method cannot have body.");
      this.headers = new Headers(init.headers || (from ? from.headers : undefined));
      this.credentials = init.credentials || (from ? from.credentials : "same-origin");
      this.mode = init.mode || (from ? from.mode : "cors");
      this.cache = init.cache || (from ? from.cache : "default");
      this.redirect = init.redirect || (from ? from.redirect : "follow");
      // (Fetch: an init that is not empty resets the referrer and its policy)
      const initEmpty = Object.keys(init).length === 0;
      this.referrer = from && initEmpty ? from.referrer : "about:client";
      if (init.referrer !== undefined) {
        // (Fetch: "" is no referrer; a URL of another origin is the client)
        const r = String(init.referrer);
        if (r === "") this.referrer = "";
        else {
          const parsed = $host.resolveURL(r);
          if (parsed === null) throw new TypeError("Failed to construct 'Request': Referrer '" + r + "' is not a valid URL.");
          this.referrer = parsed === "about:client" || new URL(parsed).origin !== G.origin ? "about:client" : parsed;
        }
      }
      this.referrerPolicy = init.referrerPolicy !== undefined ? String(init.referrerPolicy) : from && initEmpty ? from.referrerPolicy : "";
      this.integrity = init.integrity !== undefined ? String(init.integrity) : from ? from.integrity : "";
      this.keepalive = init.keepalive !== undefined ? !!init.keepalive : from ? from.keepalive : false;
      this.signal = init.signal || (from ? from.signal : new G.AbortController().signal);
      this.destination = from ? from.destination : "";
      // (Fetch: an init that is not empty clears the navigation flags)
      const kept = from && Object.keys(init).length === 0;
      this.isReloadNavigation = kept ? from.isReloadNavigation : false;
      this.isHistoryNavigation = kept ? from.isHistoryNavigation : false;
      // (Fetch Metadata of the navigation of a fetch event, hidden)
      this._site = kept ? from._site : undefined;
      this._origin = kept ? from._origin : undefined;
      this._dest = kept ? from._dest : undefined;
      this._bytes = null; this._stream = null; this._used = false;
      if (init.body !== undefined && init.body !== null) {
        if (isKind(init.body, ReadableStream)) {
          if (init.body.locked || init.body._disturbed) throw new TypeError("Failed to construct 'Request': The body stream is locked or disturbed");
          this._stream = init.body;
        } else {
          const [b, type] = extractBody(init.body);
          this._bytes = bodyBytes(b);
          if (type && !this.headers.has("content-type")) this.headers.set("content-type", type);
        }
      } else if (from) from._cloneBody(this);
    }
    clone() { return new Request(this); }
  }
  bodyMixin(Request);
  class Response {
    constructor(body = null, init = {}) {
      this.status = init.status === undefined ? 200 : init.status;
      if (this.status < 200 || this.status > 599) throw new RangeError("The status is out of range");
      this.statusText = init.statusText === undefined ? "" : String(init.statusText);
      this.headers = new Headers(init.headers);
      this.type = "default"; this.url = ""; this.redirected = false;
      this._bytes = null; this._stream = null; this._used = false;
      if (body instanceof ReadableStream) {
        if (body.locked || body._disturbed) throw new TypeError("Failed to construct 'Response': Response body object should not be disturbed or locked");
        this._stream = body;
      } else {
        const [b, type] = extractBody(body);
        this._bytes = bodyBytes(b);
        if (type && !this.headers.has("content-type")) this.headers.set("content-type", type);
      }
    }
    get ok() { return this.status >= 200 && this.status <= 299; }
    clone() { const r = new Response(null, { statusText: this.statusText, headers: this.headers }); r.status = this.status; this._cloneBody(r); r.url = this.url; r.type = this.type; r.redirected = this.redirected; if (this._internal) r._internal = this._internal; return r; }
    static error() { const r = new Response(null, { status: 200 }); r.status = 0; r.type = "error"; return r; }
    // (Fetch) the opaque filtered response of a no-cors request to another
    // origin: nothing of it shows; INTERNAL ([status, statusText,
    // [[name, value]...], bytes, url]) is what a service worker gives the
    // page, and what a cache keeps
    static _opaque(internal) { const r = new Response(null, { status: 200 }); r.status = 0; r.type = "opaque"; r._internal = internal; return r; }
    static redirect(url, status = 302) {
      // (Fetch: the URL parsed against the base URL of the realm)
      const parsed = $host.resolveURL(String(url));
      if (parsed === null) throw new TypeError("Failed to execute 'redirect' on 'Response': Invalid URL");
      status = Number(status);
      if (![301, 302, 303, 307, 308].includes(status)) throw new RangeError("Failed to execute 'redirect' on 'Response': Invalid status code");
      return new Response(null, { status, headers: { location: parsed } });
    }
    static json(data, init = {}) { const r = new Response(JSON.stringify(data), init); if (!r.headers.has("content-type") || init.headers === undefined) r.headers.set("content-type", "application/json"); return r; }
  }
  bodyMixin(Response);
  def("Request", Request);
  def("Response", Response);

  // -- the Cache API (Service Workers): the entries are kept by cache.lisp,
  // shared by the windows and the workers of the origin; an entry there is
  // [id, url, method, requestHeaders, status, statusText, headers,
  // responseURL, type, redirected], its body apart ($host.cacheBody)
  const cacheToken = {};
  const cacheKeyURL = (url, ignoreSearch) => {
    let u = url.replace(/#[^]*$/, "");
    if (ignoreSearch) u = u.replace(/\?[^]*$/, "");
    return u;
  };
  const cacheRequest = (request) => request instanceof Request ? request : new Request(request);
  // the entries of ENTRIES that match REQUEST (all of them when it is undefined)
  const queryCache = (entries, request, options) => {
    if (request === undefined) return entries;
    const o = options || {};
    if (!o.ignoreMethod && request.method !== "GET") return [];
    const url = cacheKeyURL(request.url, o.ignoreSearch);
    return entries.filter((e) => {
      if (cacheKeyURL(e[1], o.ignoreSearch) !== url) return false;
      if (o.ignoreVary) return true;
      const vary = new Headers(e[6]).get("vary");
      if (!vary) return true;
      const cached = new Headers(e[3]);
      for (const name of vary.split(",").map((s) => s.trim()).filter((s) => s !== "")) {
        if (name === "*" || cached.get(name) !== request.headers.get(name)) return false;
      }
      return true;
    });
  };
  const varyStar = (response) => (response.headers.get("vary") || "").split(",").some((s) => s.trim() === "*");
  const httpURL = (url) => /^https?:/i.test(url);
  const cacheFailure = (message) => Promise.reject(new TypeError(message));
  class Cache {
    constructor(token, id) {
      if (token !== cacheToken) illegal();
      this._id = id;
    }
    _entries() { return $host.cacheEntries(this._id); }
    _response(e) {
      if (e[8] === "opaque") return Response._opaque([e[4], e[5], e[6], $host.cacheBody(this._id, e[0]), e[7]]);
      if (e[8] === "opaqueredirect") {
        // (the redirect that a request of the manual redirect mode got:
        // a navigation that a service worker gives it to follows it)
        const o = new Response(null, { status: 200 });
        o.status = 0; o.type = "opaqueredirect"; o.url = e[7];
        o._internal = [e[4], e[5], e[6], $host.cacheBody(this._id, e[0]), e[7]];
        return o;
      }
      const r = new Response(null, { status: e[4] < 200 || e[4] > 599 ? 200 : e[4], statusText: e[5], headers: e[6] });
      r.status = e[4]; r.url = e[7]; r.type = e[8]; r.redirected = !!e[9];
      r._bytes = r.status === 204 || r.status === 304 ? null : $host.cacheBody(this._id, e[0]);
      return r;
    }
    _request(e) { const r = new Request(e[1], { method: e[2], headers: e[3] }); return r; }
    match(request, options) {
      if (arguments.length === 0) return cacheFailure("Failed to execute 'match' on 'Cache': 1 argument required, but only 0 present.");
      return this.matchAll(request, options).then((rs) => rs[0]);
    }
    matchAll(request, options) {
      try {
        let r;
        if (request !== undefined) {
          r = cacheRequest(request);
          if (r.method !== "GET" && !(options && options.ignoreMethod)) return Promise.resolve([]);
        }
        return Promise.resolve(queryCache(this._entries(), r, options).map((e) => this._response(e)));
      } catch (e) { return Promise.reject(e); }
    }
    add(request) {
      if (arguments.length === 0) return cacheFailure("Failed to execute 'add' on 'Cache': 1 argument required, but only 0 present.");
      return this.addAll([request]).then(() => undefined);
    }
    addAll(requests) {
      let list;
      try {
        list = Array.from(requests, (x) => cacheRequest(x));
      } catch (e) { return Promise.reject(e); }
      for (const r of list) {
        if (!httpURL(r.url) || r.method !== "GET") return cacheFailure("Failed to execute 'addAll' on 'Cache': Request scheme '" + r.url.split(":")[0] + "' is unsupported");
      }
      return Promise.all(list.map((r) => G.fetch(r).then((response) => {
        if (!response.ok) throw new TypeError("Failed to execute 'addAll' on 'Cache': Request failed");
        if (varyStar(response)) throw new TypeError("Failed to execute 'addAll' on 'Cache': Vary header contains *");
        return response;
      }))).then((responses) => this._putAll(list.map((r, i) => [r, responses[i]]), "addAll"));
    }
    put(request, response) {
      if (arguments.length < 2) return cacheFailure("Failed to execute 'put' on 'Cache': 2 arguments required, but only " + arguments.length + " present.");
      let r;
      try {
        r = cacheRequest(request);
        // (a Response of another window of the origin is a Response too)
        if (Object.prototype.toString.call(response) !== "[object Response]") throw new TypeError("Failed to execute 'put' on 'Cache': parameter 2 is not of type 'Response'.");
      } catch (e) { return Promise.reject(e); }
      if (!httpURL(r.url)) return cacheFailure("Failed to execute 'put' on 'Cache': Request scheme '" + r.url.split(":")[0] + "' is unsupported");
      if (r.method !== "GET") return cacheFailure("Failed to execute 'put' on 'Cache': Request method '" + r.method + "' is unsupported");
      if (response.status === 206) return cacheFailure("Failed to execute 'put' on 'Cache': Partial response (status code 206) is unsupported");
      if (varyStar(response)) return cacheFailure("Failed to execute 'put' on 'Cache': Vary header contains *");
      if (response.bodyUsed || (response._stream && response._stream.locked)) return cacheFailure("Failed to execute 'put' on 'Cache': Response body is already used");
      return this._putAll([[r, response]], "put");
    }
    // read the bodies, then put the pairs at once
    _putAll(pairs, what) {
      return Promise.all(pairs.map(([, response]) => response._bytes === null && !response._stream
        ? Promise.resolve(new Uint8Array(0))
        : response.arrayBuffer().then((b) => new Uint8Array(b)))).then((bodies) => {
        let entries = this._entries();
        const remove = [];
        const add = [];
        pairs.forEach(([r, response], i) => {
          // (a pair replaces what its request matches; two pairs of an
          // addAll may not match each other)
          if (what === "addAll" && queryCache(add.map((a) => [0, a[0], a[1], a[2], 0, "", a[5]]), r).length > 0) throw new DOMException("Failed to execute 'addAll' on 'Cache': duplicate requests (" + r.url + ")", "InvalidStateError");
          for (const e of queryCache(entries, r)) remove.push(e[0]);
          entries = entries.filter((e) => !remove.includes(e[0]));
          const o = response._internal;
          if ((response.type === "opaque" || response.type === "opaqueredirect") && o)
            add.push([r.url, r.method, r.headers._list, o[0], o[1], o[2], o[3] || new Uint8Array(0), o[4], response.type]);
          else add.push([r.url, r.method, r.headers._list, response.status, response.statusText, response.headers._list, bodies[i], response.url, response.type, response.redirected ? 1 : 0]);
        });
        $host.cacheWrite(this._id, remove, add);
      });
    }
    delete(request, options) {
      if (arguments.length === 0) return cacheFailure("Failed to execute 'delete' on 'Cache': 1 argument required, but only 0 present.");
      try {
        const r = cacheRequest(request);
        if (r.method !== "GET" && !(options && options.ignoreMethod)) return Promise.resolve(false);
        const found = queryCache(this._entries(), r, options);
        if (found.length === 0) return Promise.resolve(false);
        $host.cacheWrite(this._id, found.map((e) => e[0]), []);
        return Promise.resolve(true);
      } catch (e) { return Promise.reject(e); }
    }
    keys(request, options) {
      try {
        let r;
        if (request !== undefined) {
          r = cacheRequest(request);
          if (r.method !== "GET" && !(options && options.ignoreMethod)) return Promise.resolve([]);
        }
        return Promise.resolve(queryCache(this._entries(), r, options).map((e) => this._request(e)));
      } catch (e) { return Promise.reject(e); }
    }
  }
  Object.defineProperty(Cache.prototype, Symbol.toStringTag, { value: "Cache", configurable: true });
  // the names of the caches of the origin; an opaque origin has no caches
  const cacheNames = (what) => {
    const names = $host.cacheNames();
    if (names === null) throw new DOMException("Failed to execute '" + what + "' on 'CacheStorage': An attempt was made to break through the security policy of the user agent.", "SecurityError");
    return names;
  };
  const storageCall = (what, n, args, f) => {
    if (args.length < n) return cacheFailure("Failed to execute '" + what + "' on 'CacheStorage': 1 argument required, but only 0 present.");
    try { return Promise.resolve(f()); } catch (e) { return Promise.reject(e); }
  };
  class CacheStorage {
    constructor(token) { if (token !== cacheToken) illegal(); }
    match(request, options) {
      return storageCall("match", 1, arguments, () => {
        const r = cacheRequest(request);
        const all = cacheNames("match");
        if (r.method !== "GET" && !(options && options.ignoreMethod)) return undefined;
        const names = options && options.cacheName !== undefined
          ? (all.includes(String(options.cacheName)) ? [String(options.cacheName)] : [])
          : all;
        for (const name of names) {
          const cache = new Cache(cacheToken, $host.cacheOpen(name));
          const found = queryCache(cache._entries(), r, options);
          if (found.length > 0) return cache._response(found[0]);
        }
        return undefined;
      });
    }
    has(name) { return storageCall("has", 1, arguments, () => cacheNames("has").includes(String(name))); }
    open(name) {
      return storageCall("open", 1, arguments, () => {
        cacheNames("open");
        return new Cache(cacheToken, $host.cacheOpen(String(name)));
      });
    }
    delete(name) {
      return storageCall("delete", 1, arguments, () => {
        cacheNames("delete");
        return !!$host.cacheDelete(String(name));
      });
    }
    keys() { return storageCall("keys", 0, arguments, () => cacheNames("keys")); }
  }
  Object.defineProperty(CacheStorage.prototype, Symbol.toStringTag, { value: "CacheStorage", configurable: true });
  def("Cache", Cache);
  def("CacheStorage", CacheStorage);
  {
    let storage = null;
    Object.defineProperty(G, "caches", {
      get() {
        if (!storage) storage = new CacheStorage(cacheToken);
        return storage;
      },
      enumerable: true, configurable: true
    });
  }

  const blobResult = (url) => {
    const b = blobURLs.get(url), e = b ? [b.type, b._bytes] : $host.blobURLEntry(url);
    return e ? [200, "OK", [["content-type", e[0]], ["content-length", String(e[1].length)]], e[1], url] : null;
  };
  const sameOriginURL = (url) => {
    try { return new G.URL(url).origin === G.location.origin; } catch (e) { return true; }
  };
  // the referrer that a request sends (Referrer Policy: determine request's
  // referrer), as a string ("" for none)
  // (the referrer policy of a request: its own, else its client's)
  const requestPolicy = (request) => request.referrerPolicy || $host.documentReferrerPolicy() || "strict-origin-when-cross-origin";
  const requestReferrer = (request) => {
    let source = request.referrer;
    if (source === "") return "";
    if (source === "about:client") source = G.location.href;
    let from, to;
    try { from = new URL(source); to = new URL(request.url); } catch (e) { return ""; }
    if (from.protocol !== "http:" && from.protocol !== "https:") return "";
    from.username = ""; from.password = ""; from.hash = "";
    const full = from.href.split("#")[0], origin = from.origin + "/";
    const same = from.origin === to.origin;
    const downgrade = from.protocol === "https:" && to.protocol === "http:";
    switch (requestPolicy(request)) {
      case "no-referrer": return "";
      case "unsafe-url": return full;
      case "origin": return origin;
      case "same-origin": return same ? full : "";
      case "origin-when-cross-origin": return same ? full : origin;
      case "strict-origin": return downgrade ? "" : origin;
      case "no-referrer-when-downgrade": return downgrade ? "" : full;
      default: return same ? full : downgrade ? "" : origin;
    }
  };
  def("fetch", function fetch(input, init) {
    return new Promise((resolve, reject) => {
      let request;
      try { request = new Request(input, init); } catch (e) { reject(e); return; }
      if (input instanceof Request && input._redirects) request._redirects = input._redirects;
      const signal = request.signal;
      if (signal && signal.aborted) { reject(signal.reason); return; }
      // (Fetch, main fetch: a request in the same-origin mode to another
      // origin is a network error, before a service worker sees it)
      if (request.mode === "same-origin" && /^https?:/i.test(request.url) && !sameOriginURL(request.url)) {
        reject(new TypeError("Failed to fetch")); return;
      }
      let settled = false;
      const done = (r) => {
        if (settled) return;
        settled = true;
        if (!r) { reject(new TypeError("Failed to fetch")); return; }
        // (Fetch: a redirect that a service worker gave: the redirect mode
        // of the request says what is done with it; the network follows its
        // own)
        const location = r[5] !== undefined && [301, 302, 303, 307, 308].includes(r[0])
          ? new Headers(r[2]).get("location") : null;
        if (location !== null) {
          if (request.redirect === "error") { reject(new TypeError("Failed to fetch")); return; }
          if (request.redirect === "manual") {
            const o = new Response(null, { status: 200 });
            o.status = 0; o.type = "opaqueredirect"; o.url = request.url;
            o._internal = [r[0], r[1], r[2], r[3], request.url];
            resolve(o);
            return;
          }
          const count = (request._redirects || 0) + 1;
          let next = null;
          try { next = new URL(location, r[4]).href; } catch (e) { next = null; }
          if (count > 20 || next === null) { reject(new TypeError("Failed to fetch")); return; }
          const toGet = r[0] === 303 && request.method !== "GET" && request.method !== "HEAD"
            || (r[0] === 301 || r[0] === 302) && request.method === "POST";
          let nextRequest;
          try {
            nextRequest = new Request(next, { method: toGet ? "GET" : request.method, headers: request.headers,
                                             mode: request.mode === "navigate" ? "same-origin" : request.mode,
                                             credentials: request.credentials, cache: request.cache, redirect: "follow",
                                             integrity: request.integrity, referrerPolicy: request.referrerPolicy,
                                             signal: request.signal,
                                             body: toGet || request.method === "GET" || request.method === "HEAD" ? undefined : request._bytes });
          } catch (e) { reject(new TypeError("Failed to fetch")); return; }
          nextRequest.referrer = request.referrer;
          nextRequest._redirects = count;
          G.fetch(nextRequest).then((response) => { response.redirected = true; resolve(response); }, reject);
          return;
        }
        // (a no-cors request that ends at another origin, but for the cors
        // response of a service worker; or the opaque response of one)
        if (r[5] === "opaque" || (request.mode === "no-cors" && r[5] !== "cors" && !sameOriginURL(r[4]))) {
          resolve(Response._opaque([r[0], r[1], r[2], r[3], r[4]]));
          return;
        }
        // (Fetch: the response to a redirect of a request whose redirect
        // mode is manual; a service worker may give it to a navigation)
        if (r[5] === "opaqueredirect") {
          const o = new Response(null, { status: 200 });
          o.status = 0; o.type = "opaqueredirect"; o.url = r[4];
          o._internal = [r[0], r[1], r[2], r[3], r[4]];
          resolve(o);
          return;
        }
        const response = new Response(null, { status: r[0] === 204 || r[0] < 200 ? 200 : r[0], statusText: r[1], headers: r[2] });
        response.status = r[0];
        response._bytes = r[0] === 101 || r[0] === 204 || r[0] === 205 || r[0] === 304 ? null : r[3];
        response.url = r[4];
        response.redirected = r[4] !== request.url;
        response.type = r[5] === "cors" ? "cors" : "basic";
        resolve(response);
      };
      if (signal) signal.addEventListener("abort", () => { if (!settled) { settled = true; reject(signal.reason); } }, { once: true });
      if (request.url.startsWith("blob:")) { $host.queueTask(() => done(blobResult(request.url))); return; }
      // (what the fetch event of a service worker sees of the request)
      const fields = [["mode", request.mode], ["destination", request.destination], ["cache", request.cache],
                    ["credentials", request.credentials], ["redirect", request.redirect],
                    ["integrity", request.integrity], ["keepalive", String(request.keepalive)],
                    ["referrerPolicy", requestPolicy(request)],
                    ["referrer", requestReferrer(request)]];
      if (request.mode === "navigate" && request._site) fields.push(["_site", request._site]);
      if (request.mode === "navigate" && request._origin) fields.push(["_origin", request._origin]);
      if (request.mode === "navigate" && request._dest) fields.push(["_dest", request._dest]);
      if (request._stream) { fields.push(["_streamBody", "true"]); readAllBytes(request._stream).then((bytes) => $host.fetch(request.url, request.method, request.headers._list, bytes, false, done, fields), reject); }
      else $host.fetch(request.url, request.method, request.headers._list, request._bytes, false, done, fields);
    });
  });

  // ---- WebAssembly.compileStreaming and instantiateStreaming (WebAssembly Web API)
  if (G.WebAssembly) {
    const W = G.WebAssembly, compile = W.compile, instantiate = W.instantiate;
    const wasmBytes = (source) => Promise.resolve(source).then((response) => {
      if (!(response instanceof Response))
        throw new TypeError("WebAssembly: Argument 0 must be provided and must be a Response or Response promise");
      const type = response.headers.get("content-type");
      if (type === null || type.trim().toLowerCase() !== "application/wasm")
        throw new TypeError("WebAssembly: Incorrect response MIME type. Expected 'application/wasm'.");
      if (response.type !== "basic" && response.type !== "cors" && response.type !== "default")
        throw new TypeError("WebAssembly: Response type is not allowed");
      if (!response.ok) throw new TypeError("WebAssembly: HTTP status code is not ok");
      if (response.bodyUsed) throw new TypeError("WebAssembly: Response body has already been used");
      return response.arrayBuffer();
    });
    const methods = {
      compileStreaming(source) { return wasmBytes(source).then((b) => compile(b)); },
      instantiateStreaming(source, importObject = undefined) {
        return wasmBytes(source).then((b) => instantiate(b, importObject));
      },
    };
    for (const name of ["compileStreaming", "instantiateStreaming"])
      Object.defineProperty(W, name, { value: methods[name], writable: true, enumerable: true, configurable: true });
  }

  // ---- XMLHttpRequest
  class XMLHttpRequestEventTarget extends EventTarget {}
  const xhrEvents = ["loadstart", "progress", "abort", "error", "load", "timeout", "loadend"];
  handlers(XMLHttpRequestEventTarget, xhrEvents);
  class XMLHttpRequestUpload extends XMLHttpRequestEventTarget {
    addEventListener(type, listener, options) { this._listened = true; return super.addEventListener(type, listener, options); }
  }
  const forbiddenHeaders = new Set(["accept-charset", "accept-encoding", "connection", "content-length", "cookie", "cookie2", "date", "dnt", "expect", "host", "keep-alive", "origin", "referer", "te", "trailer", "transfer-encoding", "upgrade", "via"]);
  class XMLHttpRequest extends XMLHttpRequestEventTarget {
    constructor() {
      super();
      this.readyState = 0; this.status = 0; this.statusText = ""; this.responseURL = "";
      this.responseType = ""; this.timeout = 0; this._withCredentials = false;
      this.upload = new XMLHttpRequestUpload();
      this._headers = []; this._response = null; this._bytes = null; this._sent = false;
      this._generation = 0; this._override = null; this._text = null;
    }
    _state(n) { this.readyState = n; fire(this, "readystatechange"); }
    get withCredentials() { return this._withCredentials; }
    set withCredentials(v) {
      if ((this.readyState !== 0 && this.readyState !== 1) || this._sent) throw new DOMException("The value may only be set if the object's state is UNSENT or OPENED.", "InvalidStateError");
      this._withCredentials = !!v;
    }
    open(method, url, async = true, username = null, password = null) {
      let resolved = $host.resolveURL(String(url));
      if (resolved === null) throw new DOMException("Invalid URL", "SyntaxError");
      // (XHR: a user name and password go in the URL, for a 401 to ask with)
      if ((username !== null || password !== null) && /^https?:/i.test(resolved)) {
        const u = new G.URL(resolved);
        if (username !== null) u.username = String(username);
        if (password !== null) u.password = String(password);
        resolved = u.href;
      }
      this._method = String(method).toUpperCase(); this._url = resolved; this._async = async !== false;
      this._headers = []; this._response = null; this._bytes = null; this._text = null; this._sent = false;
      this.status = 0; this.statusText = ""; this._generation++;
      this._state(1);
    }
    setRequestHeader(name, value) {
      if (this.readyState !== 1 || this._sent) throw new DOMException("The object is in an invalid state", "InvalidStateError");
      name = String(name);
      if (forbiddenHeaders.has(name.toLowerCase())) return;
      const old = this._headers.find((p) => p[0].toLowerCase() === name.toLowerCase());
      if (old) old[1] += ", " + value; else this._headers.push([name, String(value)]);
    }
    overrideMimeType(type) { this._override = String(type); }
    send(body = null) {
      if (this.readyState !== 1 || this._sent) throw new DOMException("The object is in an invalid state", "InvalidStateError");
      this._sent = true;
      let bytes = null;
      if (body !== null && this._method !== "GET" && this._method !== "HEAD") {
        if (body && typeof body === "object" && body.nodeType === 9) body = $host.serializeNode(body);
        const [b, type] = extractBody(body);
        bytes = b;
        if (type && !this._headers.some((p) => p[0].toLowerCase() === "content-type")) this._headers.push(["Content-Type", type]);
      }
      const generation = this._generation;
      // (XHR: the upload listener flag: the events of xhr.upload, for a
      // body that the network is sent; a service worker that answers it
      // does not send it)
      const u = this.upload;
      const uploading = this._async && bytes !== null && (!!u._listened || xhrEvents.some((t) => typeof u["on" + t] === "function"));
      const finish = (r) => {
        if (generation !== this._generation) return;
        if (uploading && r && r[6]) {
          const p = { lengthComputable: true, loaded: bytes.length, total: bytes.length };
          fire(u, "progress", p, G.ProgressEvent); fire(u, "load", p, G.ProgressEvent); fire(u, "loadend", p, G.ProgressEvent);
          if (generation !== this._generation) return;
        }
        if (!r) {
          if (uploading) { fire(u, "error", {}, G.ProgressEvent); fire(u, "loadend", {}, G.ProgressEvent); }
          this._sent = false; this.readyState = 4; this.status = 0;
          fire(this, "readystatechange");
          fire(this, "error", {}, G.ProgressEvent); fire(this, "loadend", {}, G.ProgressEvent);
          return;
        }
        this.status = r[0]; this.statusText = r[1]; this._response = r[2]; this._bytes = r[3]; this.responseURL = r[4];
        this._state(2); this._state(3);
        const p = { lengthComputable: true, loaded: r[3].length, total: r[3].length };
        fire(this, "progress", p, G.ProgressEvent);
        this._sent = false; this.readyState = 4; fire(this, "readystatechange");
        fire(this, "load", p, G.ProgressEvent); fire(this, "loadend", p, G.ProgressEvent);
      };
      if (this._url.startsWith("blob:")) { const r = blobResult(this._url); if (this._async) $host.queueTask(() => finish(r)); else finish(r); return; }
      // (XHR: a CORS request; listeners on upload force a preflight)
      const fields = [["mode", "cors"], ["credentials", this._withCredentials ? "include" : "same-origin"],
                      ["forcePreflight", String(bytes !== null && (!!u._listened || xhrEvents.some((t) => typeof u["on" + t] === "function")))]];
      if (this._async) {
        fire(this, "loadstart", {}, G.ProgressEvent);
        if (uploading) fire(u, "loadstart", { lengthComputable: true, loaded: 0, total: bytes.length }, G.ProgressEvent);
        if (this.timeout > 0) G.setTimeout(() => { if (generation === this._generation && this.readyState !== 4) { this._generation++; this.readyState = 4; fire(this, "readystatechange"); fire(this, "timeout", {}, G.ProgressEvent); fire(this, "loadend", {}, G.ProgressEvent); } }, this.timeout);
        $host.fetch(this._url, this._method, this._headers, bytes, false, finish, fields);
      } else {
        const r = $host.fetch(this._url, this._method, this._headers, bytes, true, undefined, fields);
        finish(r);
        if (!r) throw new DOMException("Failed to load " + this._url, "NetworkError");
      }
    }
    abort() {
      this._generation++;
      if (this._sent) { this._sent = false; this.readyState = 4; fire(this, "readystatechange"); fire(this, "abort", {}, G.ProgressEvent); fire(this, "loadend", {}, G.ProgressEvent); }
      this.readyState = 0; this.status = 0;
    }
    getResponseHeader(name) {
      if (!this._response) return null;
      name = String(name).toLowerCase();
      const v = this._response.filter((p) => p[0].toLowerCase() === name).map((p) => p[1]);
      return v.length ? v.join(", ") : null;
    }
    getAllResponseHeaders() { return this._response ? this._response.map((p) => p[0].toLowerCase() + ": " + p[1] + "\r\n").join("") : ""; }
    _charset() {
      const type = this._override || this.getResponseHeader("content-type") || "";
      const m = /charset=["']?([^;"'\s]+)/i.exec(type);
      return m ? m[1] : "utf-8";
    }
    get responseText() {
      if (this.responseType !== "" && this.responseType !== "text") throw new DOMException("responseText is only available for the text response type", "InvalidStateError");
      if (this.readyState < 3 || !this._bytes) return "";
      if (this._text === null) this._text = $host.decodeText(this._bytes, this._charset());
      return this._text;
    }
    get response() {
      if (this.readyState !== 4 || !this._bytes) return this.responseType === "" || this.responseType === "text" ? "" : null;
      switch (this.responseType) {
        case "": case "text": return this.responseText;
        case "json": try { return JSON.parse($host.decodeText(this._bytes, "utf-8")); } catch (e) { return null; }
        case "arraybuffer": return this._bytes.slice().buffer;
        case "blob": return new Blob([this._bytes], { type: this.getResponseHeader("content-type") || "" });
        case "document": return this.responseXML;
        default: return null;
      }
    }
    get responseXML() {
      if (this.readyState !== 4 || !this._bytes) return null;
      const type = (this._override || this.getResponseHeader("content-type") || "").split(";")[0].trim();
      if (this.responseType !== "document" && !/xml|html/.test(type)) return null;
      return $host.parseHTML($host.decodeText(this._bytes, this._charset()), /html/.test(type) ? "text/html" : "application/xml");
    }
  }
  for (const [k, v] of [["UNSENT", 0], ["OPENED", 1], ["HEADERS_RECEIVED", 2], ["LOADING", 3], ["DONE", 4]]) {
    XMLHttpRequest[k] = v; XMLHttpRequest.prototype[k] = v;
  }
  handlers(XMLHttpRequest, ["readystatechange"]);
  def("XMLHttpRequestEventTarget", XMLHttpRequestEventTarget);
  def("XMLHttpRequestUpload", XMLHttpRequestUpload);
  def("XMLHttpRequest", XMLHttpRequest);

  // ---- messaging
  // A port queues its messages as tasks of the realm it is in (a port sent
  // to a worker goes on in the worker).  A message is a record { data,
  // sent }: DATA cloned in the realm of the sender, and SENT, what was
  // transferred (see prepareMessage); the port copies it into its own realm
  // (_receive) when the task runs.
  const queueTaskHere = $host.taskQueuer();
  const nativeClone = G.structuredClone;
  const isPort = (x) => hasOwn(x, "_receive");
  const dataCloneError = (message) => new DOMException(message, "DataCloneError");
  const deliverToPort = (port, record) => {
    if (port._started) port._enqueue(() => { if (!port._closed && !port._detached) port._receive(port, record); });
    else port._queue.push(record);
  };
  const disentangle = (port) => { const o = port._other; if (o && o._other === port) o._other = null; port._other = null; };
  // Transferring a port: it is detached, and a holder keeps its entangled
  // port and its queue until the receiver makes a port of its realm from it
  // (adoptPort).  What the other port posts meanwhile waits in the holder.
  const detachPort = (port) => {
    const holder = { _other: port._other, _queue: port._queue, _started: false, _closed: port._closed, _detached: false };
    if (holder._other) holder._other._other = holder;
    port._other = null; port._queue = []; port._detached = true;
    return holder;
  };
  const receiveHere = (port, record) => {
    let r;
    try { r = helpers.receiveMessage(record.data, record.sent); }
    catch (e) { fire(port, "messageerror", { data: null, ports: [] }, G.MessageEvent); return; }
    fireMessage(port, { data: r[0], ports: r[1] });
  };
  class MessagePort extends EventTarget {
    constructor() {
      super();
      this._other = null; this._started = false; this._queue = []; this._closed = false; this._detached = false;
      this._enqueue = queueTaskHere; this._receive = receiveHere;
    }
    postMessage(message, transfer = undefined) {
      if (!isPort(this)) throw new TypeError("Illegal invocation");
      const target = this._other;
      const list = transferList(transfer, "MessagePort");
      if (list.includes(this)) throw dataCloneError("Failed to execute 'postMessage' on 'MessagePort': Port at index " + list.indexOf(this) + " contains the source port.");
      const [data, sent] = prepareMessage(message, list);
      // (a message to a port that it transfers is lost)
      if (!target || this._closed || this._detached || target._detached) return;
      deliverToPort(target, { data, sent });
    }
    start() {
      if (this._started || this._detached) return;
      this._started = true;
      const q = this._queue; this._queue = [];
      for (const record of q) deliverToPort(this, record);
    }
    close() { this._closed = true; this._detached = true; disentangle(this); }
    get onmessage() { return this._onmessage || null; }
    set onmessage(f) {
      if (this._onmessage) this.removeEventListener("message", this._onmessage);
      this._onmessage = typeof f === "function" ? f : null;
      if (this._onmessage) this.addEventListener("message", this._onmessage);
      this.start();
    }
  }
  handlers(MessagePort, ["messageerror"]);
  // a port of this realm for the HOLDER of a transferred port
  const adoptPort = (holder) => {
    const p = new MessagePort();
    p._queue = holder._queue; p._other = holder._other; p._closed = holder._closed;
    if (p._other) p._other._other = p;
    holder._other = null; holder._queue = [];
    return p;
  };
  class MessageChannel {
    constructor() { this.port1 = new MessagePort(); this.port2 = new MessagePort(); this.port1._other = this.port2; this.port2._other = this.port1; }
  }
  const channels = new Map();
  class BroadcastChannel extends EventTarget {
    constructor(name) { super(); this.name = String(name); if (!channels.has(this.name)) channels.set(this.name, new Set()); channels.get(this.name).add(this); }
    postMessage(message) {
      const data = G.structuredClone(message);
      for (const c of channels.get(this.name) || []) if (c !== this) $host.queueTask(() => fire(c, "message", { data }, G.MessageEvent));
    }
    close() { const s = channels.get(this.name); if (s) s.delete(this); }
  }
  handlers(BroadcastChannel, ["message", "messageerror"]);
  // The transfer argument of postMessage(message, transfer) (a sequence, or
  // StructuredSerializeOptions): a list
  const notSequence = (iface, what) => new TypeError("Failed to execute 'postMessage' on '" + iface + "': " + what + "The provided value cannot be converted to a sequence.");
  const transferList = (transfer, iface) => {
    let list = transfer;
    if (list === undefined || list === null) return [];
    if (typeof list !== "object" && typeof list !== "function") throw notSequence(iface, "");
    if (typeof list[Symbol.iterator] !== "function") {
      list = list.transfer;
      if (list === undefined) return [];
      if (!isObj(list) || typeof list[Symbol.iterator] !== "function")
        throw notSequence(iface, "Failed to read the 'transfer' property from 'StructuredSerializeOptions': ");
    }
    return Array.from(list);
  };
  // A transferred port in the message itself goes as it is: the clone has a
  // mark in its place (in plain objects and arrays), which the receiver
  // replaces (helpers.receiveMessage)
  const portMark = "\u0000clairn-port";
  const isTS = (x) => hasOwn(x, "_readable") && hasOwn(x, "_writable") && isRS(x._readable);
  const transferKind = (t) => (isPort(t) ? "port" : isRS(t) ? "rs" : isWS(t) ? "ws" : isTS(t) ? "ts" : null);
  const kindName = { port: "MessagePort", rs: "ReadableStream", ws: "WritableStream", ts: "TransformStream" };
  // (an object of another realm too: a frame posts its objects)
  const isPlainObject = (v) => { const p = Object.getPrototypeOf(v); return p === null || Object.getPrototypeOf(p) === null; };
  const markPorts = (value, items, seen) => {
    if (value === null || typeof value !== "object") return value;
    const kind = transferKind(value);
    if (kind !== null) {
      const i = items.indexOf(value);
      if (i < 0) throw dataCloneError("Failed to execute 'postMessage': A " + kindName[kind] + " could not be cloned because it was not transferred.");
      return { [portMark]: i };
    }
    if (seen.has(value)) return seen.get(value);
    let copy;
    if (Array.isArray(value)) { copy = []; seen.set(value, copy); for (let i = 0; i < value.length; i++) copy[i] = markPorts(value[i], items, seen); }
    else if (isPlainObject(value)) { copy = {}; seen.set(value, copy); for (const k of Object.keys(value)) copy[k] = markPorts(value[k], items, seen); }
    else return value;
    return copy;
  };
  const unmarkPorts = (value, items, seen) => {
    if (value === null || typeof value !== "object" || seen.has(value)) return value;
    seen.add(value);
    if (Array.isArray(value)) { for (let i = 0; i < value.length; i++) value[i] = unmarkPorts(value[i], items, seen); return value; }
    if (!isPlainObject(value)) return value;
    const keys = Object.keys(value);
    if (keys.length === 1 && keys[0] === portMark && value[portMark] in items) return items[value[portMark]];
    for (const k of keys) value[k] = unmarkPorts(value[k], items, seen);
    return value;
  };
  // StructuredSerializeWithTransfer: [the clone, what is sent for each port
  // of LIST]; the buffers of LIST are transferred into the clone
  const prepareMessage = (message, list) => {
    const buffers = [], items = [];
    list.forEach((t, i) => {
      const kind = isObj(t) ? transferKind(t) : null;
      if (kind === null) { buffers.push(t); return; }
      if (items.includes(t)) throw dataCloneError("Failed to execute 'postMessage': Message port at index " + i + " is a duplicate of an earlier port.");
      if (kind === "port" && t._detached) throw dataCloneError("Failed to execute 'postMessage': Port at index " + i + " is already neutered.");
      if ((kind === "rs" || kind === "ts") && (kind === "rs" ? t : t._readable)._reader !== undefined
          || (kind === "ws" || kind === "ts") && (kind === "ws" ? t : t._writable)._writer !== undefined)
        throw dataCloneError("Failed to execute 'postMessage': A " + kindName[kind] + " could not be cloned because it was locked");
      items.push(t);
    });
    const marked = items.length ? markPorts(message, items, new Map()) : message;
    const data = Reflect.apply(nativeClone, undefined, [marked, { transfer: buffers }]);
    // (a stream is transferred by the code of its realm)
    // (transferring a TransformStream locks its streams: they may be in the
    // list too)
    const out = (stream, kind) => {
      if ((kind === "rs" ? stream._reader : stream._writer) !== undefined)
        throw dataCloneError("Failed to execute 'postMessage': A " + kindName[kind] + " could not be cloned because it was locked");
      return (stream._realm || streamRealm).transfer(stream, kind);
    };
    return [data, items.map((t) => {
      const kind = transferKind(t);
      if (kind === "port") return { kind, port: detachPort(t) };
      if (kind === "ts") return { kind, readable: out(t._readable, "rs"), writable: out(t._writable, "ws") };
      return { kind, port: out(t, kind) };
    })];
  };
  // -- transferable streams: a stream that is transferred is piped to (or
  // from) a stream of its realm that sends its chunks over a MessageChannel;
  // the receiver makes a stream of its realm for the other port (Streams:
  // the cross-realm transform streams)
  const packAndPost = (port, type, value) => {
    const target = port._other;
    if (!target) return;
    const message = Object.create(null);
    message.type = type; message.value = value;
    const [data, sent] = prepareMessage(message, []);
    deliverToPort(target, { data, sent });
  };
  const sendError = (port, e) => { try { packAndPost(port, "error", e); } catch (e2) {} };
  // null, or { error } after sending it
  const packAndPostHandlingError = (port, type, value) => {
    try { packAndPost(port, type, value); return null; } catch (e) { sendError(port, e); return { error: e }; }
  };
  // ON-MESSAGE (data, error) for each message of PORT; ERROR when it could
  // not be deserialized
  const listenPort = (port, onMessage) => {
    port._receive = (p, record) => {
      let r;
      try { r = helpers.receiveMessage(record.data, record.sent); }
      catch (e) { onMessage(null, dataCloneError("Failed to deserialize the message of a transferred stream")); return; }
      onMessage(r[0], null);
    };
    port.start();
  };
  const crossRealmReadable = (port) => {
    let c;
    const s = rsCreate((ctl) => { c = ctl; },
      () => { packAndPost(port, "pull", undefined); return resolved(undefined); },
      (reason) => { const r = packAndPostHandlingError(port, "error", reason); disentangle(port); return r ? rejected(r.error) : resolved(undefined); },
      0);
    listenPort(port, (data, err) => {
      if (err) { sendError(port, err); rsdcError(c, err); disentangle(port); return; }
      const type = data.type, value = data.value;
      if (type === "chunk") rsdcEnqueue(c, value);
      else if (type === "close") { rsdcClose(c); disentangle(port); }
      else if (type === "error") { rsdcError(c, value); disentangle(port); }
    });
    return s;
  };
  const crossRealmWritable = (port) => {
    let c, backpressure = deferred();
    const relieve = () => { if (backpressure) { backpressure.resolve(undefined); backpressure = undefined; } };
    const s = wsCreate((ctl) => { c = ctl; },
      (chunk) => {
        const wait = backpressure ? backpressure.promise : resolved(undefined);
        return pthen(wait, () => {
          backpressure = deferred();
          const r = packAndPostHandlingError(port, "chunk", chunk);
          if (r) { disentangle(port); throw r.error; }
        });
      },
      () => { packAndPost(port, "close", undefined); disentangle(port); return resolved(undefined); },
      (reason) => { const r = packAndPostHandlingError(port, "error", reason); disentangle(port); return r ? rejected(r.error) : resolved(undefined); });
    listenPort(port, (data, err) => {
      if (err) { sendError(port, err); wsdcErrorIfNeeded(c, err); disentangle(port); return; }
      if (data.type === "pull") relieve();
      else if (data.type === "error") { wsdcErrorIfNeeded(c, data.value); relieve(); }
    });
    return s;
  };
  // the transfer steps of a stream of this realm: the holder of the port
  // that is sent
  streamRealm.transfer = (t, kind) => {
    const mc = new MessageChannel();
    if (kind === "rs") markHandled(rsPipeTo(t, crossRealmWritable(mc.port1), false, false, false, undefined));
    else markHandled(rsPipeTo(crossRealmReadable(mc.port1), t, false, false, false, undefined));
    return detachPort(mc.port2);
  };
  // StructuredDeserializeWithTransfer in this realm: [the copy, the ports]
  helpers.receiveMessage = (data, sent) => {
    const items = [], ports = [];
    for (const s of sent) {
      if (s.kind === "port") { const p = adoptPort(s.port); items.push(p); ports.push(p); }
      else if (s.kind === "rs") items.push(crossRealmReadable(adoptPort(s.port)));
      else if (s.kind === "ws") items.push(crossRealmWritable(adoptPort(s.port)));
      else {
        const ts = Object.create(TransformStream.prototype);
        ts._readable = crossRealmReadable(adoptPort(s.readable));
        ts._writable = crossRealmWritable(adoptPort(s.writable));
        items.push(ts);
      }
    }
    const copy = Reflect.apply(nativeClone, undefined, [data]);
    return [items.length ? unmarkPorts(copy, items, new Set()) : copy, Object.freeze(ports)];
  };
  // postMessage of a window (src/script/window.lisp), with ARGS the arguments
  // after the message: [the clone, what is sent, the target origin ("*",
  // "/" or an origin)]
  helpers.windowPostMessage = (message, args) => {
    let targetOrigin, transfer;
    if (args.length < 2 && (args.length === 0 || args[0] == null || isObj(args[0]))) {
      const options = args.length === 0 || args[0] == null ? {} : args[0];
      const t = options.transfer;
      if (t !== undefined && (!isObj(t) || typeof t[Symbol.iterator] !== "function"))
        throw notSequence("Window", "Failed to read the 'transfer' property from 'StructuredSerializeOptions': ");
      transfer = t === undefined ? [] : Array.from(t);
      targetOrigin = options.targetOrigin === undefined ? "/" : String(options.targetOrigin);
    } else {
      targetOrigin = String(args[0]);
      const t = args.length > 1 ? args[1] : undefined;
      if (t !== undefined && (!isObj(t) || typeof t[Symbol.iterator] !== "function")) throw notSequence("Window", "");
      transfer = t === undefined ? [] : Array.from(t);
    }
    if (targetOrigin !== "*" && targetOrigin !== "/") {
      let url;
      try { url = new URL(targetOrigin); } catch (e) {
        throw new DOMException("Failed to execute 'postMessage' on 'Window': Invalid target origin '" + targetOrigin + "' in a call to 'postMessage'.", "SyntaxError");
      }
      targetOrigin = url.origin;
    }
    const [data, sent] = prepareMessage(message, transfer);
    return [data, sent, targetOrigin];
  };
  // structuredClone(value, { transfer }) with ports in the transfer list
  {
    const clone = {
      structuredClone(value, options = undefined) {
        if (arguments.length > 1 && isObj(options)) {
          const t = options.transfer;
          if (isObj(t) && typeof t[Symbol.iterator] === "function") {
            const list = Array.from(t);
            if (list.some((x) => isObj(x) && transferKind(x) !== null)) {
              const [data, sent] = prepareMessage(value, list);
              return helpers.receiveMessage(data, sent)[0];
            }
            return Reflect.apply(nativeClone, undefined, [value, { transfer: list }]);
          }
        }
        return Reflect.apply(nativeClone, undefined, arguments);
      },
    }.structuredClone;
    Object.defineProperty(G, "structuredClone", { value: clone, writable: true, configurable: true, enumerable: true });
  }
  // a dedicated worker (src/script/worker.lisp): its script runs in a realm
  // of its own, on the event loop of the page
  class Worker extends EventTarget {
    constructor(url, options) {
      super();
      if (arguments.length < 1) throw new TypeError("Failed to construct 'Worker': 1 argument required, but only 0 present.");
      const resolved = workerScriptURL("Worker", url);
      const opts = options === undefined || options === null ? {} : options;
      const type = opts.type === undefined ? "classic" : String(opts.type);
      if (type !== "classic" && type !== "module") throw new TypeError("Failed to construct 'Worker': The provided value '" + type + "' is not a valid enum value of type WorkerType.");
      const blob = resolved.startsWith("blob:") ? blobURLs.get(resolved) : undefined;
      const source = blob ? $host.decodeText(blob._bytes, "utf-8") : undefined;
      const onEvent = (kind, a, b, c, d) => {
        if (kind === "message") {
          let r;
          try { r = helpers.receiveMessage(a, Array.from(b)); } catch (e) { fire(this, "messageerror", { data: null, ports: [] }, G.MessageEvent); return; }
          fireMessage(this, { data: r[0], ports: r[1] });
        }
        else if (kind === "error") fire(this, "error", { message: a, filename: b, lineno: c, colno: d, error: null, cancelable: true }, G.ErrorEvent);
        else fire(this, "error");
      };
      this._id = $host.workerStart(resolved, source, type, opts.name === undefined ? "" : String(opts.name), onEvent);
    }
    postMessage(message, transfer) {
      const [data, ports] = prepareMessage(message, transferList(transfer, "Worker"));
      $host.workerPost(this._id, data, ports);
    }
    terminate() { $host.workerTerminate(this._id); }
  }
  handlers(Worker, ["message", "messageerror", "error"]);
  const workerScriptURL = (what, url) => {
    const resolved = $host.resolveURL(String(url));
    if (resolved === null) throw new DOMException("Failed to construct '" + what + "': The URL '" + String(url) + "' is invalid.", "SyntaxError");
    if (!resolved.startsWith("data:") && new URL(resolved).origin !== G.origin)
      throw new DOMException("Failed to construct '" + what + "': Script at '" + resolved + "' cannot be accessed from origin '" + G.origin + "'.", "SecurityError");
    return resolved;
  };
  // a shared worker (src/script/worker.lisp): one per origin, URL and name;
  // this object talks with it through port
  class SharedWorker extends EventTarget {
    constructor(url, options) {
      super();
      if (arguments.length < 1) throw new TypeError("Failed to construct 'SharedWorker': 1 argument required, but only 0 present.");
      const resolved = workerScriptURL("SharedWorker", url);
      const opts = typeof options === "string" ? { name: options } : options === undefined || options === null ? {} : options;
      const type = opts.type === undefined ? "classic" : String(opts.type);
      if (type !== "classic" && type !== "module") throw new TypeError("Failed to construct 'SharedWorker': The provided value '" + type + "' is not a valid enum value of type WorkerType.");
      const blob = resolved.startsWith("blob:") ? blobURLs.get(resolved) : undefined;
      const source = blob ? $host.decodeText(blob._bytes, "utf-8") : undefined;
      const channel = new MessageChannel();
      Object.defineProperty(this, "_port", { value: channel.port1 });
      $host.sharedWorkerConnect(resolved, source, type, opts.name === undefined ? "" : String(opts.name), { kind: "port", port: detachPort(channel.port2) }, () => fire(this, "error"));
    }
    get port() { return this._port; }
  }
  handlers(SharedWorker, ["error"]);
  // the navigation preload of a registration (Service Workers): its state
  // is kept with the registration (worker.lisp), for the pages and the
  // worker alike
  const preloadToken = {};
  class NavigationPreloadManager {
    constructor(token, scope) { if (token !== preloadToken) throw new TypeError("Illegal constructor"); this._scope = scope; }
    _set(what, value) {
      const kind = $host.serviceWorkerSetPreload(this._scope, what, value);
      if (kind === "inactive") return Promise.reject(new DOMException("Failed to execute '" + what + "' on 'NavigationPreloadManager': The registration does not have an active worker.", "InvalidStateError"));
      if (kind === "gone") return Promise.reject(new DOMException("Failed to execute '" + what + "' on 'NavigationPreloadManager': The registration does not exist.", "InvalidStateError"));
      return Promise.resolve(undefined);
    }
    enable() { return this._set("enable", ""); }
    disable() { return this._set("disable", ""); }
    setHeaderValue(value) {
      if (arguments.length === 0) return Promise.reject(new TypeError("Failed to execute 'setHeaderValue' on 'NavigationPreloadManager': 1 argument required, but only 0 present."));
      const s = String(value);
      if (/[^\x00-\xff]/.test(s)) return Promise.reject(new TypeError("Failed to execute 'setHeaderValue' on 'NavigationPreloadManager': Value is not a valid ByteString."));
      if (/[\0\r\n]/.test(s) || /^[ \t]|[ \t]$/.test(s)) return Promise.reject(new TypeError("Failed to execute 'setHeaderValue' on 'NavigationPreloadManager': The string provided cannot be used as a header value."));
      return this._set("setHeaderValue", s);
    }
    getState() {
      const s = $host.serviceWorkerPreloadState(this._scope);
      return Promise.resolve(s ? { enabled: s[0], headerValue: s[1] } : { enabled: false, headerValue: "true" });
    }
  }
  def("NavigationPreloadManager", NavigationPreloadManager);
  // the global of a worker: called in the realm of the worker once the
  // members of windows that workers lack are gone
  helpers.workerScope = (href, kind, scope, module) => {
    const shared = kind !== "dedicated";
    class WorkerGlobalScope extends EventTarget {
      constructor() { throw new TypeError("Illegal constructor"); }
    }
    def("WorkerGlobalScope", WorkerGlobalScope);
    // (WorkerNavigator.serviceWorker: dedicated and shared workers)
    if (kind === "service") delete navigator.serviceWorker;
    if (kind === "service") {
      class ServiceWorkerGlobalScope extends WorkerGlobalScope {}
      handlers(ServiceWorkerGlobalScope, ["install", "activate", "fetch", "push", "sync", "notificationclick", "notificationclose"]);
      def("ServiceWorkerGlobalScope", ServiceWorkerGlobalScope);
      Object.setPrototypeOf(G, ServiceWorkerGlobalScope.prototype);
      class ExtendableEvent extends Event {
        waitUntil(promise) {
          if (!this._extend) throw new DOMException("Failed to execute 'waitUntil' on 'ExtendableEvent': The event handler is already finished and no extend lifetime promises are outstanding.", "InvalidStateError");
          this._extend(promise);
        }
      }
      def("ExtendableEvent", ExtendableEvent);
      // ---- the static router (Service Workers: InstallEvent.addRoutes()):
      // the rules of this version, kept by the browser as JSON
      // ($host.serviceWorkerRoutes) for when its script runs again; a
      // pattern is kept as its components and options (patternInit)
      let routes = JSON.parse($host.serviceWorkerRoutes() || "[]");
      const patterns = new WeakMap();
      const patternOf = (kept) => {
        let p = patterns.get(kept);
        if (!p) { p = new (helpers.urlPattern().URLPattern)(kept.init, { ignoreCase: kept.ignoreCase }); patterns.set(kept, p); }
        return p;
      };
      const routeError = (what) => new TypeError("Failed to execute 'addRoutes' on 'InstallEvent': " + what);
      const enumMember = (value, values, what) => {
        const v = String(value);
        if (!values.includes(v)) throw routeError("The provided value '" + v + "' is not a valid enum value of type " + what + ".");
        return v;
      };
      const destinations = ["", "audio", "audioworklet", "document", "embed", "font", "frame", "iframe", "image", "json", "manifest", "object",
                            "paintworklet", "report", "script", "sharedworker", "style", "track", "video", "worker", "xslt"];
      const isObj = (x) => x !== null && (typeof x === "object" || typeof x === "function");
      // (the condition as the router keeps it; a TypeError when it is not valid)
      // (the depth is checked as it goes: the nesting of a condition that
      // is too deep may not exhaust the stack)
      const routerCondition = (c, depth = 1) => {
        if (depth > 10) throw routeError("The router rules exceed the limit.");
        if (c === undefined || c === null) c = {};
        if (!isObj(c)) throw routeError("The condition is not an object.");
        const out = {};
        let has = false;
        if (c.urlPattern !== undefined) {
          const { URLPattern, patternInit } = helpers.urlPattern();
          let p;
          try {
            if (c.urlPattern instanceof URLPattern) p = c.urlPattern;
            else if (isObj(c.urlPattern)) {
              const init = {};
              for (const k of ["protocol", "username", "password", "hostname", "port", "pathname", "search", "hash", "baseURL"])
                if (c.urlPattern[k] !== undefined) init[k] = String(c.urlPattern[k]);
              if (init.baseURL === undefined) init.baseURL = G.location.href;
              p = new URLPattern(init);
            } else p = new URLPattern(String(c.urlPattern), G.location.href);
          } catch (e) { throw routeError("The URL pattern is not valid."); }
          if (p.hasRegExpGroups) throw routeError("The URL pattern has regular expression groups.");
          out.urlPattern = patternInit(p);
          has = true;
        }
        if (c.requestMethod !== undefined) {
          let m = String(c.requestMethod);
          if (/[^\x00-\xff]/.test(m) || !/^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/.test(m)) throw routeError("The request method is not valid.");
          if (/^(?:delete|get|head|options|post|put)$/i.test(m)) m = m.toUpperCase();
          if (/^(?:connect|trace|track)$/i.test(m)) throw routeError("The request method is forbidden.");
          out.requestMethod = m;
          has = true;
        }
        if (c.requestMode !== undefined) { out.requestMode = enumMember(c.requestMode, ["navigate", "same-origin", "no-cors", "cors"], "RequestMode"); has = true; }
        if (c.requestDestination !== undefined) { out.requestDestination = enumMember(c.requestDestination, destinations, "RequestDestination"); has = true; }
        if (c.runningStatus !== undefined) { out.runningStatus = enumMember(c.runningStatus, ["running", "not-running"], "RunningStatus"); has = true; }
        if (c.or !== undefined) {
          if (has || !isObj(c.or) || typeof c.or[Symbol.iterator] !== "function") throw routeError("The or condition is not valid.");
          out.or = Array.from(c.or, (x) => routerCondition(x, depth + 1));
          return out;
        }
        if (c.not !== undefined) {
          if (has) throw routeError("The not condition is not valid.");
          out.not = routerCondition(c.not, depth + 1);
          return out;
        }
        if (!has) throw routeError("The condition is empty.");
        return out;
      };
      const routerRule = (r) => {
        if (!isObj(r)) throw routeError("The rule is not an object.");
        if (r.condition === undefined) throw routeError("required member condition is undefined.");
        if (r.source === undefined) throw routeError("required member source is undefined.");
        const condition = routerCondition(r.condition);
        let source;
        if (isObj(r.source)) source = r.source.cacheName === undefined ? {} : { cacheName: String(r.source.cacheName) };
        else source = enumMember(r.source, ["cache", "fetch-event", "network", "race-network-and-fetch-handler"], "RouterSourceEnum");
        if ((source === "fetch-event" || source === "race-network-and-fetch-handler") && !$host.serviceWorkerHasFetchHandler())
          throw routeError("The fetch-event source needs a fetch event handler.");
        return { condition, source: source === "cache" ? {} : source };
      };
      // (Service Workers: check router registration limit)
      const withinLimit = (rules) => {
        let total = 0;
        const count = (c, depth) => {
          if (++total > 1024 || depth > 10) return false;
          if (c.or) return c.or.every((x) => count(x, depth + 1));
          if (c.not) return count(c.not, depth + 1);
          return true;
        };
        return rules.every((r) => count(r.condition, 1));
      };
      const routeMatches = (c, request) => {
        if (c.or) return c.or.some((x) => routeMatches(x, request));
        if (c.not) return !routeMatches(c.not, request);
        if (c.urlPattern && !patternOf(c.urlPattern).test(request.url)) return false;
        if (c.requestMethod !== undefined && request.method !== c.requestMethod) return false;
        if (c.requestMode !== undefined && request.mode !== c.requestMode) return false;
        if (c.requestDestination !== undefined && request.destination !== c.requestDestination) return false;
        // (the worker runs while the fetch event is evaluated)
        if (c.runningStatus !== undefined && c.runningStatus !== "running") return false;
        return true;
      };
      class InstallEvent extends ExtendableEvent {
        addRoutes(rules) {
          if (!this._extend) return Promise.reject(new DOMException("Failed to execute 'addRoutes' on 'InstallEvent': The event is not active.", "InvalidStateError"));
          let added;
          try {
            const list = isObj(rules) && typeof rules[Symbol.iterator] === "function" ? Array.from(rules) : [rules];
            added = list.map(routerRule);
          } catch (e) { return Promise.reject(e); }
          const all = routes.concat(added);
          if (!withinLimit(all)) return Promise.reject(routeError("The router rules exceed the limit."));
          routes = all;
          $host.serviceWorkerSetRoutes(JSON.stringify(routes));
          return Promise.resolve();
        }
      }
      def("InstallEvent", InstallEvent);
      class ExtendableMessageEvent extends ExtendableEvent {
        constructor(type, init) {
          super(type, init);
          const i = init || {};
          this._data = i.data === undefined ? null : i.data;
          this._origin = i.origin === undefined ? "" : String(i.origin);
          this._lastEventId = i.lastEventId === undefined ? "" : String(i.lastEventId);
          this._source = i.source === undefined ? null : i.source;
          this._ports = Object.freeze(i.ports === undefined ? [] : Array.from(i.ports));
        }
        get data() { return this._data; }
        get origin() { return this._origin; }
        get lastEventId() { return this._lastEventId; }
        get source() { return this._source; }
        get ports() { return this._ports; }
      }
      def("ExtendableMessageEvent", ExtendableMessageEvent);
      // a message posted by the client INFO
      helpers.serviceWorkerMessageEvent = (data, ports, info, origin, fromWorker) => {
        const event = new ExtendableMessageEvent("message", { data, ports, origin, source: fromWorker ? swObject(info) : makeClient(info) });
        // (a version waiting to activate waits for its waitUntil())
        $host.serviceWorkerBusy(1);
        const finished = () => $host.serviceWorkerBusy(-1);
        extend(event).then(finished, finished);
      };
      // dispatch EVENT; the promise settles once the promises given to
      // waitUntil() have (rejected when one of them was).  The microtasks
      // that the listeners queued run before the dispatch ends (as the
      // checkpoint after each callback): they may still call waitUntil()
      // and respondWith(); then AFTER is called.
      const extend = (event, after) => new Promise((resolve, reject) => {
        let pending = 0, failed = false, dispatching = true;
        const settle = () => { event._extend = null; if (failed) reject(); else resolve(); };
        const done = () => { if (--pending === 0 && !dispatching) settle(); };
        event._extend = (p) => { pending++; Promise.resolve(p).then(done, () => { failed = true; done(); }); };
        event._dispatching = true;
        const end = () => {
          dispatching = false; event._dispatching = false;
          if (pending === 0) settle();
          if (after) after();
        };
        try { G.dispatchEvent(event); } catch (e) { end(); throw e; }
        Promise.resolve().then(end);
      });
      class FetchEvent extends ExtendableEvent {
        constructor(type, init) {
          super(type, init);
          if (!init || !(init.request instanceof Request)) throw new TypeError("Failed to construct 'FetchEvent': required member request is undefined.");
          this._request = init.request;
          this._clientId = init.clientId === undefined ? "" : String(init.clientId);
          this._resultingClientId = init.resultingClientId === undefined ? "" : String(init.resultingClientId);
          this._handled = new Promise((resolve, reject) => { this._settleHandled = [resolve, reject]; });
          this._handled.catch(noop);
        }
        get request() { return this._request; }
        get clientId() { return this._clientId; }
        get resultingClientId() { return this._resultingClientId; }
        get replacesClientId() { return ""; }
        get preloadResponse() { return this._preload || (this._preload = Promise.resolve(undefined)); }
        get handled() { return this._handled; }
        respondWith(r) {
          if (!this._dispatching) throw new DOMException("Failed to execute 'respondWith' on 'FetchEvent': The event handler is already finished.", "InvalidStateError");
          if (this._responded) throw new DOMException("Failed to execute 'respondWith' on 'FetchEvent': The event has already been responded to.", "InvalidStateError");
          const p = Promise.resolve(r);
          this._responded = p;
          this.waitUntil(p);
          this.stopImmediatePropagation();
        }
      }
      def("FetchEvent", FetchEvent);
      // the fetch event of a request of a page (worker.lisp): the response
      // goes back with serviceWorkerRespond (undefined: to the network;
      // null: a network error)
      // a promise of the Response R as serviceWorkerRespond takes it
      const responseArray = (r) => {
        if ((r.type === "opaque" || r.type === "opaqueredirect") && r._internal) {
          const o = r._internal;
          return Promise.resolve([o[0], o[1], o[2], o[3] || new Uint8Array(0), o[4], r.type]);
        }
        return r.arrayBuffer().then((buffer) => [r.status, r.statusText, r.headers._list, new Uint8Array(buffer), r.url, r.type]);
      };
      helpers.serviceWorkerFetch = (id, url, method, headers, body, mode, destination, clientId, resultingClientId, referrer, init) => {
        let respond = (r) => $host.serviceWorkerRespond(id, r);
        let request;
        try {
          // (a body that the page gave as a ReadableStream is a stream
          // here too: the worker may read it only once)
          const streamed = (init || []).some((p) => p[0] === "_streamBody");
          const b = body === null || method === "GET" || method === "HEAD" ? undefined : body;
          request = new Request(url, { method, headers, body: b !== undefined && streamed ? bytesStream(b) : b });
        } catch (e) { respond(undefined); return; }
        request.mode = mode; request.destination = destination;
        request.referrer = referrer;
        if (mode === "navigate") request.redirect = "manual";
        for (const [k, v] of init || []) {
          if (k === "_streamBody") continue;
          if (k === "keepalive" || k === "isReloadNavigation" || k === "isHistoryNavigation") request[k] = v === "true";
          else request[k] = v;
        }
        // (the policy of the client when the request has none: the default)
        if (!request.referrerPolicy) request.referrerPolicy = "strict-origin-when-cross-origin";
        // (the static router: the network, or a cache, without the fetch event)
        const rule = routes.find((r) => routeMatches(r.condition, request));
        if (rule && rule.source === "network") { respond(undefined); return; }
        // (race-network-and-fetch-handler: the network and the fetch event
        // at once; an ok response of the network that comes first wins,
        // else the worker's answer; when the worker gives none, that of the
        // network.  The worker's response waits a task: a network response
        // that came while the worker ran comes before it)
        if (rule && rule.source === "race-network-and-fetch-handler") {
          const send = respond;
          let answered = false, handler, network;
          const answer = (r) => { if (!answered) { answered = true; send(r); } };
          const decide = () => {
            if (answered) return;
            if (network && network.ok) return answer(network.array);
            if (handler === undefined) return;
            if (Array.isArray(handler)) return answer(handler);
            if (network === undefined) return;
            answer(network ? network.array : handler);
          };
          respond = (r) => {
            if (Array.isArray(r)) G.setTimeout(() => { handler = r; decide(); }, 0);
            else { handler = r; decide(); }
          };
          let raced = null;
          try { raced = request.clone(); } catch (e) { raced = null; }
          if (raced) {
            G.fetch(raced).then((r) => responseArray(r).then((array) => { network = { ok: r.ok, array }; decide(); }))
              .catch(() => { network = null; decide(); });
          } else network = null;
        }
        if (rule && isObj(rule.source)) {
          const options = rule.source.cacheName === undefined ? undefined : { cacheName: rule.source.cacheName };
          G.caches.match(request, options).then((r) => {
            if (!r) return respond(undefined);
            return responseArray(r).then(respond);
          }).catch(() => respond(undefined));
          return;
        }
        const event = new FetchEvent("fetch",{ request, clientId, resultingClientId, cancelable: true });
        // (navigation preload: the network's response to the navigation,
        // sent with Service-Worker-Navigation-Preload)
        const preload = (init || []).find((p) => p[0] === "navigationPreload");
        if (preload) {
          let r;
          try {
            r = new Request(url, { headers: [...headers, ["Service-Worker-Navigation-Preload", preload[1]]], mode: "same-origin",
                                   credentials: "include", redirect: "manual", referrerPolicy: request.referrerPolicy });
            r.referrer = referrer;
            // (a navigation request, with its Fetch Metadata)
            r.mode = "navigate"; r._site = request._site; r._origin = request._origin; r._dest = request.destination;
          } catch (e) { r = null; }
          event._preload = r ? G.fetch(r) : Promise.resolve(undefined);
          event._preload.catch(noop);
        }
        extend(event, () => {
          const responded = event._responded;
          if (!responded) {
            // (Service Workers: handle fetch: a stream body that the worker
            // used cannot go to the network; else it is canceled, as the
            // network has it)
            if (!event.defaultPrevented && request._stream) {
              if (request._stream._disturbed || request._stream.locked) {
                event._settleHandled[0]();
                respond(null);
                return;
              }
              request._stream.cancel().catch(noop);
            }
            // (canceled without a response: a network error)
            if (event.defaultPrevented) event._settleHandled[1](new DOMException("The fetch event was canceled.", "NetworkError"));
            else event._settleHandled[0]();
            respond(event.defaultPrevented ? null : undefined);
            return;
          }
          const fail = (e) => { event._settleHandled[1](e); respond(null); };
          responded.then((r) => {
            if (!(r instanceof Response) || r.type === "error" || r.bodyUsed) return fail(new TypeError("The response is not usable."));
            // (Service Workers: handle fetch: a redirected response is a
            // network error when the request does not follow redirects;
            // Fetch: a relative Location of a response without a URL cannot
            // be followed)
            if (r.redirected && request.redirect !== "follow") return fail(new TypeError("The response is redirected."));
            if (request.redirect === "follow" && r.url === "" && [301, 302, 303, 307, 308].includes(r.status)) {
              const location = r.headers.get("location");
              let absolute = true;
              try { new URL(location); } catch (e) { absolute = false; }
              if (location !== null && !absolute) return fail(new TypeError("The redirect cannot be followed."));
            }
            return responseArray(r).then((array) => {
              event._settleHandled[0]();
              respond(array);
            }, fail);
          }, fail);
        }).catch(noop);
      };
      // (self.registration follows the registration from now on: its
      // versions while the script first runs are not shown; self.serviceWorker
      // is this version, "parsed" until its state changes)
      const registration = swRegistration(scope);
      const selfInfo = $host.serviceWorkerSelf();
      const serviceWorker = selfInfo ? swObject([selfInfo[0], selfInfo[1], "parsed"]) : null;
      if (serviceWorker) serviceWorker._fresh = false;
      // (the changes come in tasks, after the events that showVersions
      // showed them for: those older than what this realm shows are dropped)
      const swRank = ["parsed", "installing", "installed", "activating", "activated", "redundant"];
      const stale = (info) => info && swObjects.has(info[0]) && swRank.indexOf(swObjects.get(info[0])._state) > swRank.indexOf(info[2]);
      const now = $host.serviceWorkerWatch(scope, (kind, a, b, c, mode) => {
        if (kind === "update" && (stale(a) || stale(b) || stale(c))) return;
        registration._onState(kind, a, b, c, mode);
      });
      // (the versions before this one)
      if (now) swStateChanged(registration, "update", now[0], now[1], now[2], now[3]);
      // the clients (src/script/worker.lisp): the windows of the origin,
      // each [id, url, frameType, focused, visibilityState]
      const clientToken = {};
      class Client {
        constructor(token) { if (token !== clientToken) illegal(); }
        get id() { return this._info[0]; }
        get url() { return this._info[1]; }
        get frameType() { return this._info[2]; }
        get type() { return this._info[5]; }
        postMessage(message, transfer) {
          const [data, ports] = prepareMessage(message, transferList(transfer, "Client"));
          $host.serviceWorkerClientPost(this._info[0], data, ports);
        }
      }
      class WindowClient extends Client {
        get focused() { return this._info[3]; }
        get visibilityState() { return this._info[4]; }
        get ancestorOrigins() { return Object.freeze([]); }
        focus() {
          const info = $host.serviceWorkerClientFocus(this._info[0]);
          if (!info) return Promise.reject(new DOMException("Failed to execute 'focus' on 'WindowClient': Not allowed to focus a window.", "InvalidAccessError"));
          return new Promise((resolve) => $host.queueTask(() => resolve(makeClient(info))));
        }
        navigate(url) {
          if (arguments.length === 0) return Promise.reject(new TypeError("Failed to execute 'navigate' on 'WindowClient': 1 argument required, but only 0 present."));
          const href = resolveClientURL(url, "navigate", "WindowClient");
          if (href instanceof TypeError) return Promise.reject(href);
          return awaitClient($host.serviceWorkerClientNavigate(this._info[0], href), "navigate", "WindowClient");
        }
      }
      // (the URL of navigate() and openWindow(), resolved against the
      // script of the worker: a TypeError when it is not one, or about:blank)
      const resolveClientURL = (url, method, iface) => {
        let href;
        try { href = new URL(String(url), G.location.href).href; } catch (e) { href = null; }
        if (href === null || href === "about:blank")
          return new TypeError("Failed to execute '" + method + "' on '" + iface + "': Cannot navigate to URL: " + String(url));
        return href;
      };
      // (the token of serviceWorkerClientNavigate or serviceWorkerOpenWindow:
      // the promise waits until the navigable shows the new document)
      const awaitClient = (token, method, iface) => {
        if (typeof token === "string") return Promise.reject(new TypeError("Failed to execute '" + method + "' on '" + iface + "': " + token));
        return new Promise((resolve, reject) => {
          const poll = () => {
            const r = $host.serviceWorkerNavigated(token);
            if (r === undefined) G.setTimeout(poll, 10);
            else if (r === false) reject(new TypeError("Failed to execute '" + method + "' on '" + iface + "': The navigation failed."));
            else resolve(r === null ? null : makeClient(r));
          };
          G.setTimeout(poll, 0);
        });
      };
      const makeClient = (info) => { const c = info[5] === "window" ? new WindowClient(clientToken) : new Client(clientToken); c._info = info; return c; };
      helpers.serviceWorkerClient = makeClient;
      class Clients {
        constructor(token) { if (token !== clientToken) illegal(); }
        get(id) {
          if (arguments.length === 0) return Promise.reject(new TypeError("Failed to execute 'get' on 'Clients': 1 argument required, but only 0 present."));
          const info = $host.serviceWorkerClientGet(String(id));
          return new Promise((resolve) => $host.queueTask(() => resolve(info === null ? undefined : makeClient(info))));
        }
        matchAll(options) {
          const o = options === undefined || options === null ? {} : options;
          const type = o.type === undefined ? "window" : String(o.type);
          if (!["window", "worker", "sharedworker", "all"].includes(type)) return Promise.reject(new TypeError("Failed to execute 'matchAll' on 'Clients': The provided value '" + type + "' is not a valid enum value of type ClientType."));
          const infos = $host.serviceWorkerClients(!!o.includeUncontrolled, type);
          return new Promise((resolve) => $host.queueTask(() => resolve(infos.map(makeClient))));
        }
        claim() {
          if (!$host.serviceWorkerClaim()) return Promise.reject(new DOMException("Failed to execute 'claim' on 'Clients': Only the active worker can claim clients.", "InvalidStateError"));
          return Promise.resolve();
        }
        openWindow(url) {
          if (arguments.length === 0) return Promise.reject(new TypeError("Failed to execute 'openWindow' on 'Clients': 1 argument required, but only 0 present."));
          const href = resolveClientURL(url, "openWindow", "Clients");
          if (href instanceof TypeError) return Promise.reject(href);
          const token = $host.serviceWorkerOpenWindow(href);
          if (token === false) return Promise.reject(new DOMException("Failed to execute 'openWindow' on 'Clients': Not allowed to open a window.", "InvalidAccessError"));
          return awaitClient(token, "openWindow", "Clients");
        }
      }
      for (const [name, C] of [["Client", Client], ["WindowClient", WindowClient], ["Clients", Clients]]) {
        Object.defineProperty(C.prototype, Symbol.toStringTag, { value: name, configurable: true });
        def(name, C);
      }
      const clients = new Clients(clientToken);
      const skipWaiting = () => { $host.serviceWorkerSkipWaiting(); return Promise.resolve(); };
      for (const [name, value] of [["registration", registration], ["clients", clients], ["skipWaiting", skipWaiting]])
        Object.defineProperty(G, name, { value, writable: true, configurable: true, enumerable: true });
      Object.defineProperty(ServiceWorkerGlobalScope.prototype, "serviceWorker", { get() { return serviceWorker; }, configurable: true, enumerable: true });
      // (SNAP: the versions of the registration now, which self.registration
      // shows before the event; the first one shows this version installing
      // with the updatefound event)
      const showVersions = (snap) => {
        if (!snap) return;
        if (serviceWorker && serviceWorker._state === "parsed") { serviceWorker._state = "installing"; serviceWorker._fresh = true; }
        // (installed before activating, when the task that shows it has not come yet)
        const info = (sw) => sw ? [sw._id, sw._url, sw._state] : null;
        if (serviceWorker && serviceWorker._state === "installing" && snap[2] && snap[2][0] === serviceWorker._id)
          swStateChanged(registration, "update", null, [serviceWorker._id, serviceWorker._url, "installed"], info(registration.active), snap[3]);
        swStateChanged(registration, "update", ...snap);
      };
      helpers.serviceWorkerInstall = (snap) => {
        showVersions(snap);
        extend(new InstallEvent("install")).then(() => $host.serviceWorkerInstalled(true), () => $host.serviceWorkerInstalled(false));
      };
      helpers.serviceWorkerActivate = (snap) => {
        showVersions(snap);
        extend(new ExtendableEvent("activate")).then(() => $host.serviceWorkerActivated(), () => $host.serviceWorkerActivated());
      };
    } else if (shared) {
      class SharedWorkerGlobalScope extends WorkerGlobalScope {}
      handlers(SharedWorkerGlobalScope, ["connect"]);
      def("SharedWorkerGlobalScope", SharedWorkerGlobalScope);
      Object.setPrototypeOf(G, SharedWorkerGlobalScope.prototype);
    } else {
      class DedicatedWorkerGlobalScope extends WorkerGlobalScope {}
      def("DedicatedWorkerGlobalScope", DedicatedWorkerGlobalScope);
      Object.setPrototypeOf(G, DedicatedWorkerGlobalScope.prototype);
    }
    class WorkerLocation {
      constructor() { throw new TypeError("Illegal constructor"); }
      toString() { return this.href; }
    }
    for (const p of ["href", "origin", "protocol", "host", "hostname", "port", "pathname", "search", "hash"])
      Object.defineProperty(WorkerLocation.prototype, p, { get() { return this._url[p]; }, enumerable: true, configurable: true });
    def("WorkerLocation", WorkerLocation);
    const location = Object.create(WorkerLocation.prototype);
    Object.defineProperty(location, "_url", { value: new URL(href) });
    Object.defineProperty(G, "location", { get: () => location, configurable: true, enumerable: true });
    const methods = {
      postMessage(message, transfer) {
        const [data, ports] = prepareMessage(message, transferList(transfer, "DedicatedWorkerGlobalScope"));
        $host.workerPostMessage(data, ports);
      },
      close() { $host.workerClose(); },
      importScripts(...urls) {
        if (module) throw new TypeError("Failed to execute 'importScripts' on 'WorkerGlobalScope': Module scripts don't support importScripts().");
        // (an HTTP response needs a JavaScript MIME type as the essence of its Content-Type)
        const jsMimeType = /^(?:text\/(?:javascript(?:1\.[0-5])?|ecmascript|jscript|livescript|x-javascript|x-ecmascript)|application\/(?:x-)?(?:javascript|ecmascript))$/i;
        const resolved = urls.map((u) => {
          const r = $host.resolveURL(String(u));
          if (r === null) throw new DOMException("Failed to execute 'importScripts': The URL '" + String(u) + "' is invalid.", "SyntaxError");
          return r;
        });
        for (const url of resolved) {
          // (a service worker keeps the scripts it imported)
          const kept = kind === "service" ? $host.serviceWorkerImportedScript(url) : null;
          if (kept !== null) { $host.workerEvaluate(kept, url); continue; }
          const xhr = new XMLHttpRequest();
          xhr.open("GET", url, false);
          try { xhr.send(); } catch (e) { xhr._failed = true; }
          if (xhr._failed || xhr.status === 0 || xhr.status >= 400 || (/^https?:/.test(url) && !jsMimeType.test(String(xhr.getResponseHeader("content-type")).split(";")[0].trim())))
            throw new DOMException("Failed to execute 'importScripts': The script at '" + url + "' failed to load.", "NetworkError");
          if (kind === "service") $host.serviceWorkerImported(url, xhr.responseText, String(xhr.getResponseHeader("cache-control") || ""));
          $host.workerEvaluate(xhr.responseText, url);
        }
      },
    };
    if (shared) delete methods.postMessage;
    if (kind === "service") { delete methods.close; delete G.close; }
    for (const name in methods) Object.defineProperty(G, name, { value: methods[name], writable: true, configurable: true, enumerable: true });
    // (Web IDL: the members of WorkerGlobalScope and of the mixins it
    // includes, such as WindowOrWorkerGlobalScope, are on its prototype; only
    // those of the [Global] interface itself, DedicatedWorkerGlobalScope and
    // the others, are on the global.  Window is [Global]: its members stay.)
    for (const name of ["self", "location", "navigator", "importScripts", "onerror", "onlanguagechange",
                        "onoffline", "ononline", "onrejectionhandled", "onunhandledrejection",
                        "origin", "isSecureContext", "crossOriginIsolated", "reportError", "btoa", "atob",
                        "setTimeout", "clearTimeout", "setInterval", "clearInterval", "queueMicrotask",
                        "createImageBitmap", "structuredClone", "fetch", "caches", "indexedDB", "crypto",
                        "performance", "scheduler", "trustedTypes", "fonts"]) {
      const d = Object.getOwnPropertyDescriptor(G, name);
      if (!d || !d.configurable) continue;
      Object.defineProperty(WorkerGlobalScope.prototype, name, d);
      delete G[name];
    }
  };
  class WebSocket extends EventTarget {
    constructor(url, protocols) {
      super();
      this.url = String(url); this.readyState = 0; this.protocol = ""; this.extensions = ""; this.bufferedAmount = 0; this.binaryType = "blob";
      $host.queueTask(() => { this.readyState = 3; fire(this, "error"); fire(this, "close", { code: 1006, reason: "", wasClean: false }, G.CloseEvent); });
    }
    send() { if (this.readyState === 0) throw new DOMException("Still in CONNECTING state", "InvalidStateError"); }
    close() { this.readyState = 3; }
  }
  for (const [k, v] of [["CONNECTING", 0], ["OPEN", 1], ["CLOSING", 2], ["CLOSED", 3]]) { WebSocket[k] = v; WebSocket.prototype[k] = v; }
  handlers(WebSocket, ["open", "message", "error", "close"]);
  // (HTML server-sent events) the body comes a part at a time ($host.fetch
  // with _stream): the events of each part are dispatched as it arrives;
  // at the end the connection is made again after the reconnection time
  const asciiLower = (s) => s.replace(/[A-Z]/g, (c) => String.fromCharCode(c.charCodeAt(0) + 32));
  class EventSource extends EventTarget {
    constructor(url, init = {}) {
      super();
      const resolved = $host.resolveURL(String(url));
      if (resolved === null) throw new DOMException("Failed to construct 'EventSource': Cannot open an EventSource to '" + url + "'. The URL is invalid.", "SyntaxError");
      this.url = resolved;
      this.withCredentials = !!(init && init.withCredentials);
      this.readyState = 0;
      this._lastId = ""; this._retry = 3000; this._stop = null;
      this._connect();
    }
    _connect() {
      const headers = [["Accept", "text/event-stream"], ["Cache-Control", "no-cache"]];
      if (this._lastId !== "") headers.push(["Last-Event-ID", this._lastId]);
      const fields = [["mode", "cors"], ["credentials", this.withCredentials ? "include" : "same-origin"],
                      ["cache", "no-store"], ["destination", ""], ["_stream", "true"]];
      // (the state of the parser: the line not ended, the event being made)
      this._decoder = new G.TextDecoder(); this._line = ""; this._data = ""; this._type = "";
      this._failed = false;
      this._stop = $host.fetch(this.url, "GET", headers, null, false, (kind, v) => this._part(kind, v), fields);
    }
    _part(kind, v) {
      if (this.readyState === 2 || this._failed) return;
      if (kind === "response") {
        if (!v) { this._reconnect(); return; }
        const type = (v[2].find((p) => asciiLower(p[0]) === "content-type") || [, ""])[1];
        if (v[0] !== 200 || asciiLower(type.split(";")[0].trim()) !== "text/event-stream") {
          this._failed = true; this._end();
          this.readyState = 2; fire(this, "error"); return;
        }
        this.readyState = 1; fire(this, "open");
      } else if (kind === "data") {
        this._parse(this._decoder.decode(v, { stream: true }), false);
      } else {
        this._parse(this._decoder.decode(), true);
        if (this.readyState !== 2) this._reconnect();
      }
    }
    _end() { if (this._stop) { const stop = this._stop; this._stop = null; stop(); } }
    _reconnect() {
      this._end();
      this.readyState = 0; fire(this, "error");
      if (this.readyState !== 0) return;
      G.setTimeout(() => { if (this.readyState === 0) this._connect(); }, this._retry);
    }
    _parse(text, end) {
      // (TextDecoder takes the BOM off)
      const buffer = this._line + text;
      let start = 0;
      for (;;) {
        if (this.readyState === 2) return;
        let i = start;
        while (i < buffer.length && buffer[i] !== "\n" && buffer[i] !== "\r") i++;
        // (the last line: it ends in a later part; a CR may be followed by an LF there)
        if (i >= buffer.length || (buffer[i] === "\r" && i + 1 >= buffer.length && !end)) break;
        this._field(buffer.slice(start, i));
        start = i + (buffer[i] === "\r" && buffer[i + 1] === "\n" ? 2 : 1);
      }
      // (at the end, the event not ended is dropped)
      this._line = end ? "" : buffer.slice(start);
    }
    _field(line) {
      if (line === "") {
        if (this._data !== "") {
          const data = this._data.endsWith("\n") ? this._data.slice(0, -1) : this._data;
          const event = new G.MessageEvent(this._type || "message", { data, origin: new URL(this.url).origin, lastEventId: this._lastId });
          this._data = ""; this._type = "";
          this.dispatchEvent(event);
        }
        this._data = ""; this._type = "";
        return;
      }
      if (line[0] === ":") return;
      const colon = line.indexOf(":");
      const field = colon < 0 ? line : line.slice(0, colon);
      let value = colon < 0 ? "" : line.slice(colon + 1);
      if (value[0] === " ") value = value.slice(1);
      if (field === "event") this._type = value;
      else if (field === "data") this._data += value + "\n";
      else if (field === "id") { if (!value.includes("\0")) this._lastId = value; }
      else if (field === "retry") { if (/^[0-9]+$/.test(value)) this._retry = Number(value); }
    }
    close() { this.readyState = 2; this._end(); }
  }
  for (const [k, v] of [["CONNECTING", 0], ["OPEN", 1], ["CLOSED", 2]]) { EventSource[k] = v; EventSource.prototype[k] = v; }
  handlers(EventSource, ["open", "message", "error"]);
  def("MessagePort", MessagePort);
  def("MessageChannel", MessageChannel);
  def("BroadcastChannel", BroadcastChannel);
  def("Worker", Worker);
  def("SharedWorker", SharedWorker);
  // service workers (src/script/worker.lisp): a registration has up to
  // three versions (installing, waiting, active), each a worker with its
  // own event loop; this window follows the registrations it has objects for
  const swToken = {};
  class ServiceWorker extends EventTarget {
    constructor(token) { if (token !== swToken) throw new TypeError("Illegal constructor"); super(); }
    get scriptURL() { return this._url; }
    get state() { return this._state; }
    postMessage(message, transfer) {
      const [data, ports] = prepareMessage(message, transferList(transfer, "ServiceWorker"));
      $host.serviceWorkerPost(this._id, data, ports);
    }
  }
  handlers(ServiceWorker, ["statechange", "error"]);
  class ServiceWorkerRegistration extends EventTarget {
    constructor(token, scope) {
      if (token !== swToken) throw new TypeError("Illegal constructor");
      super();
      this._scope = scope; this._pending = [];
      this.installing = null; this.waiting = null; this.active = null;
      this.updateViaCache = "imports";
      this.navigationPreload = new NavigationPreloadManager(preloadToken, scope);
      this._onState = (kind, a, b, c, mode) => swStateChanged(this, kind, a, b, c, mode);
    }
    get scope() { return this._scope; }
    update() {
      return new Promise((resolve, reject) => {
        const newest = this.installing || this.waiting || this.active;
        $host.serviceWorkerUpdate(this._scope, (kind, status, installing) => {
          // (a new version: resolved with it as installing, before its updatefound event)
          if (kind === null && installing) return this._pending.push({ resolve, reject, url: "", at: swArrivals });
          if (kind === null) return resolve(this);
          const what = "Failed to update a ServiceWorker for scope ('" + this._scope + "') with script ('" + (newest ? newest._url : "Unknown") + "'): ";
          if (kind === "gone" && !newest) reject(new DOMException(what + "The registration does not exist.", "InvalidStateError"));
          else if (kind === "gone") reject(new TypeError(what + "The registration is uninstalling."));
          else reject(swError(what, kind, status));
        });
      });
    }
    unregister() { const done = $host.serviceWorkerUnregister(this._scope); if (done) swRegistrations.delete(this._scope); return Promise.resolve(done); }
    showNotification() { return Promise.reject(new TypeError("No notification permission has been granted for this origin.")); }
    getNotifications() { return Promise.resolve([]); }
  }
  handlers(ServiceWorkerRegistration, ["updatefound"]);
  const swRegistrations = new Map();
  const swRegistration = (scope) => {
    let r = swRegistrations.get(scope);
    if (!r) { r = new ServiceWorkerRegistration(swToken, scope); swRegistrations.set(scope, r); }
    return r;
  };
  const swFailure = (kind, status) =>
    kind === "evalerror" ? "ServiceWorker script evaluation failed"
      : kind === "mimeerror" ? "The script has an unsupported MIME type."
      : kind === "redirect" ? "The script resource is behind a redirect, which is disallowed."
      : kind === "scope" ? status
      : status !== null && status !== undefined ? "A bad HTTP response code (" + status + ") was received when fetching the script."
      : "An unknown error occurred when fetching the script.";
  // (as Chrome: a script behind a redirect is a SecurityError too)
  const swError = (what, kind, status) =>
    kind === "mimeerror" || kind === "scope" || kind === "redirect" ? new DOMException(what + swFailure(kind, status), "SecurityError") : new TypeError(what + swFailure(kind, status));
  // the ServiceWorker objects of this window, by the id of the worker
  const swObjects = new Map();
  const swObject = (info) => {
    if (!info) return null;
    let sw = swObjects.get(info[0]);
    if (!sw) {
      sw = new ServiceWorker(swToken);
      sw._id = info[0]; sw._url = info[1]; sw._state = info[2]; sw._fresh = true;
      swObjects.set(info[0], sw);
    }
    return sw;
  };
  // KIND "update": A, B, C are the installing, waiting and active versions
  // ([id, url, state] or null); "loaderror" (A the URL, B the status) and
  // "evalerror": a register() failed
  // (while the events of a new version wait for the task after the one
  // that resolves register(), the changes after it wait too)
  // (a register() or update() is settled only by the changes that came
  // after it: SW-ARRIVALS counts them)
  let swArrivals = 0;
  const swStateChanged = (reg, ...args) => {
    const n = ++swArrivals;
    if (reg._held) reg._held.push([n, ...args]);
    else swApply(reg, n, ...args);
  };
  const swSettled = (reg, n) => {
    const settled = reg._pending.filter((p) => p.at < n);
    reg._pending = reg._pending.filter((p) => p.at >= n);
    return settled;
  };
  const swApply = (reg, n, kind, a, b, c, mode) => {
    if (kind !== "update") {
      const pending = swSettled(reg, n);
      const what = "Failed to register a ServiceWorker for scope ('" + reg._scope + "') with script ('";
      for (const p of pending) p.reject(swError(what + p.url + "'): ", kind, b));
      if (!(reg.installing || reg.waiting || reg.active)) swRegistrations.delete(reg._scope);
      return;
    }
    const infos = [a, b, c];
    if (mode !== undefined) reg.updateViaCache = mode;
    const old = [reg.installing, reg.waiting, reg.active];
    const now = infos.map(swObject);
    reg.installing = now[0]; reg.waiting = now[1]; reg.active = now[2];
    // (the version replaced becomes redundant first)
    const changed = [];
    for (const sw of old)
      if (sw && !now.includes(sw) && sw._state !== "redundant") {
        sw._state = "redundant"; changed.push(sw); swObjects.delete(sw._id);
      }
    for (let i = 0; i < 3; i++) {
      const sw = now[i];
      if (sw && !sw._fresh && sw._state !== infos[i][2]) { sw._state = infos[i][2]; changed.push(sw); }
    }
    const found = now[0] && now[0]._fresh;
    for (const sw of now) if (sw) sw._fresh = false;
    const pending = now[0] || now[1] || now[2] ? swSettled(reg, n) : [];
    if (found && pending.length) {
      // (register() resolves first, then the updatefound event is fired)
      reg._held = reg._held || [];
      for (const p of pending) p.resolve(reg);
      // (and each change after it in a task of its own)
      const drain = () => {
        if (reg._held.length === 0) { reg._held = null; return; }
        swApply(reg, ...reg._held.shift());
        if (reg._held) G.setTimeout(drain, 0);
      };
      G.setTimeout(() => {
        fire(reg, "updatefound");
        for (const sw of changed) fire(sw, "statechange");
        G.setTimeout(drain, 0);
      }, 0);
      if (reg.active) swContainer._registrationActive(reg);
      return;
    }
    if (found) fire(reg, "updatefound");
    for (const sw of changed) fire(sw, "statechange");
    for (const p of pending) p.resolve(reg);
    if (reg.active) swContainer._registrationActive(reg);
  };
  helpers.controllerChanged = () => fire(swContainer, "controllerchange");
  // a message posted by Client.postMessage() of the service worker INFO
  helpers.serviceWorkerMessage = (data, sent, info, origin) => {
    let r;
    try { r = helpers.receiveMessage(data, Array.from(sent)); } catch (e) { fire(swContainer, "messageerror", { data: null, ports: [], origin }, G.MessageEvent); return; }
    fireMessage(swContainer, { data: r[0], ports: r[1], origin, source: swObject(info) });
  };
  class ServiceWorkerContainer extends EventTarget {
    constructor(token) {
      if (token !== swToken) throw new TypeError("Illegal constructor");
      super();
      this._ready = new Promise((resolve) => { this._resolveReady = resolve; });
    }
    get controller() { return swObject($host.serviceWorkerController()); }
    get ready() { return this._ready; }
    _registrationActive(reg) {
      if (this._resolveReady && String($host.resolveURL("")).startsWith(reg._scope)) { this._resolveReady(reg); this._resolveReady = null; }
    }
    register(url, options) {
      return new Promise((resolve, reject) => {
        const fail = (message, name) => reject(name ? new DOMException("Failed to register a ServiceWorker: " + message, name) : new TypeError("Failed to register a ServiceWorker: " + message));
        if (G.origin === "null") return fail("The URL protocol of the current origin ('null') is not supported.", "SecurityError");
        const script = $host.resolveURL(String(url));
        if (script === null) return fail("The provided scriptURL ('" + String(url) + "') is invalid.");
        const scriptURL = new URL(script);
        if (scriptURL.protocol !== "http:" && scriptURL.protocol !== "https:") return fail("The URL protocol of the script ('" + script + "') is not supported.");
        if (scriptURL.origin !== G.origin) return fail("The origin of the provided scriptURL ('" + scriptURL.origin + "') does not match the current origin ('" + G.origin + "').", "SecurityError");
        const opts = options === undefined || options === null ? {} : options;
        const scope = opts.scope === undefined ? new URL("./", script).href : $host.resolveURL(String(opts.scope));
        if (scope === null) return fail("The provided scope ('" + String(opts.scope) + "') is invalid.");
        const scopeURL = new URL(scope);
        if (scopeURL.protocol !== "http:" && scopeURL.protocol !== "https:") return fail("The URL protocol of the scope ('" + scope + "') is not supported.");
        if (/%2f|%5c/i.test(scopeURL.pathname)) return fail("The provided scope ('" + scope + "') or scriptURL ('" + script + "') includes a disallowed escape character.");
        if (scopeURL.origin !== G.origin) return fail("The origin of the provided scope ('" + scopeURL.origin + "') does not match the current origin ('" + G.origin + "').", "SecurityError");
        const mode = opts.updateViaCache === undefined ? "imports" : String(opts.updateViaCache);
        if (!["imports", "all", "none"].includes(mode)) return reject(new TypeError("Failed to read the 'updateViaCache' property from 'RegistrationOptions': The provided value '" + mode + "' is not a valid enum value of type ServiceWorkerUpdateViaCache."));
        const type = opts.type === undefined ? "classic" : String(opts.type);
        if (!["classic", "module"].includes(type)) return reject(new TypeError("Failed to read the 'type' property from 'RegistrationOptions': The provided value '" + type + "' is not a valid enum value of type WorkerType."));
        const reg = swRegistration(scope);
        $host.serviceWorkerRegister(script, scope, reg._onState, mode, type, (kind, status, installing) => {
          // (a new version: resolved with it as installing, before its updatefound event)
          if (kind === null && installing) return reg._pending.push({ resolve, reject, url: script, at: swArrivals });
          if (kind === null) {
            const now = $host.serviceWorkerWatch(scope, reg._onState);
            if (now) swStateChanged(reg, "update", now[0], now[1], now[2], now[3]);
            return resolve(reg);
          }
          reject(swError("Failed to register a ServiceWorker for scope ('" + scope + "') with script ('" + script + "'): ", kind, status));
          if (!(reg.installing || reg.waiting || reg.active)) swRegistrations.delete(scope);
        });
      });
    }
    getRegistration(url) {
      const target = $host.resolveURL(url === undefined ? "" : String(url));
      let best = null;
      for (const scope of $host.serviceWorkerScopes())
        if (target !== null && target.startsWith(scope) && (best === null || scope.length > best.length)) best = scope;
      return Promise.resolve(best === null ? undefined : this._watch(best));
    }
    getRegistrations() { return Promise.resolve(Array.from($host.serviceWorkerScopes(), (scope) => this._watch(scope))); }
    _watch(scope) {
      const reg = swRegistration(scope);
      const now = $host.serviceWorkerWatch(scope, reg._onState);
      if (now) swStateChanged(reg, "update", now[0], now[1], now[2], now[3]);
      return reg;
    }
    startMessages() {}
  }
  handlers(ServiceWorkerContainer, ["controllerchange", "message", "messageerror"]);
  const swContainer = new ServiceWorkerContainer(swToken);
  def("ServiceWorker", ServiceWorker);
  def("ServiceWorkerRegistration", ServiceWorkerRegistration);
  def("ServiceWorkerContainer", ServiceWorkerContainer);

  def("WebSocket", WebSocket);
  def("EventSource", EventSource);

  // ---- navigator, screen, performance
  const ua = $host.userAgent();
  class Navigator {}
  class Screen {}
  def("Navigator", Navigator);
  def("Screen", Screen);
  const navigator = Object.assign(Object.create(Navigator.prototype), {
    userAgent: ua, appVersion: ua.replace(/^Mozilla\//, ""), appName: "Netscape", appCodeName: "Mozilla",
    product: "Gecko", productSub: "20030107", vendor: "Google Inc.", vendorSub: "", platform: "Linux x86_64",
    language: "ja", languages: ["ja", "en-US", "en"], onLine: true, cookieEnabled: true, doNotTrack: null,
    hardwareConcurrency: 4, deviceMemory: 8, maxTouchPoints: 0, webdriver: false, pdfViewerEnabled: false,
    plugins: helpers.emptyList(), mimeTypes: helpers.emptyList(),
    javaEnabled: () => false, vibrate: () => false,
    sendBeacon(url, data) {
      const resolved = $host.resolveURL(String(url));
      if (resolved === null) throw new TypeError("sendBeacon: invalid URL");
      const [body, type] = extractBody(data === undefined ? null : data);
      // (Beacon: no-cors unless the Content-Type is not CORS-safelisted)
      const safe = !type || /^(application\/x-www-form-urlencoded|multipart\/form-data|text\/plain)(;|$)/i.test(type);
      $host.fetch(resolved, "POST", type ? [["Content-Type", type]] : [], body, false, noop,
                  [["mode", safe ? "no-cors" : "cors"], ["credentials", "include"]]);
      return true;
    },
    userAgentData: {
      brands: [{ brand: "Chromium", version: "131" }, { brand: "Not_A Brand", version: "24" }], mobile: false, platform: "Linux",
      getHighEntropyValues: () => Promise.resolve({ platform: "Linux", platformVersion: "6.0.0", architecture: "x86", model: "", uaFullVersion: "131.0.0.0" }),
      toJSON() { return { brands: this.brands, mobile: false, platform: "Linux" }; },
    },
    connection: { effectiveType: "4g", downlink: 10, rtt: 50, saveData: false, addEventListener: noop, removeEventListener: noop },
    permissions: { query: () => Promise.resolve({ state: "denied", addEventListener: noop, removeEventListener: noop }) },
    // (the browser's clipboard: clipboard-text of src/platform)
    clipboard: {
      writeText: (text) => { $host.clipboardWrite(String(text)); return Promise.resolve(); },
      readText: () => Promise.resolve($host.clipboardRead()),
      addEventListener: noop, removeEventListener: noop,
    },
    storage: { estimate: () => Promise.resolve({ quota: 1e9, usage: 0 }), persist: () => Promise.resolve(false), persisted: () => Promise.resolve(false) },
    locks: { request: (name, a, b) => Promise.resolve((typeof a === "function" ? a : b)({ name, mode: "exclusive" })) },
    mediaSession: { metadata: null, setActionHandler: noop, playbackState: "none" },
    geolocation: { getCurrentPosition: (ok, err) => { if (err) $host.queueTask(() => err({ code: 1, message: "denied" })); }, watchPosition: () => 0, clearWatch: noop },
    getBattery: () => Promise.reject(new DOMException("Not supported", "NotSupportedError")),
  });
  Object.defineProperty(navigator, "serviceWorker", { value: swContainer, configurable: true, enumerable: true });
  def("navigator", navigator);
  def("clientInformation", navigator);
  const screen = Object.create(Screen.prototype, Object.getOwnPropertyDescriptors({
    // in CSS px, as Chrome: the screen (in device px) divided by the zoom of the page
    get width() { const z = G.devicePixelRatio || 1; return Math.round(Math.max(1280, $host.viewportWidth() * z) / z); },
    get height() { const z = G.devicePixelRatio || 1; return Math.round(Math.max(800, $host.viewportHeight() * z + 80) / z); },
    get availWidth() { return this.width; }, get availHeight() { return this.height; },
    colorDepth: 24, pixelDepth: 24, availLeft: 0, availTop: 0,
    orientation: { type: "landscape-primary", angle: 0, addEventListener: noop, removeEventListener: noop },
  }));
  def("screen", screen);
  class VisualViewport extends EventTarget {
    get width() { return $host.viewportWidth(); } get height() { return $host.viewportHeight(); }
    get offsetLeft() { return 0; } get offsetTop() { return 0; }
    get pageLeft() { return G.scrollX; } get pageTop() { return G.scrollY; } get scale() { return 1; }
  }
  handlers(VisualViewport, ["resize", "scroll"]);
  def("visualViewport", new VisualViewport());

  const entries = [];
  const perfObservers = [];
  class PerformanceEntry {
    constructor(name, entryType, startTime, duration, detail) { this.name = name; this.entryType = entryType; this.startTime = startTime; this.duration = duration; if (detail !== undefined) this.detail = detail; }
    toJSON() { return { name: this.name, entryType: this.entryType, startTime: this.startTime, duration: this.duration }; }
  }
  const addEntry = (e) => {
    entries.push(e);
    if (entries.length > 2000) entries.splice(0, 1000);
    for (const o of perfObservers) if (o._types.has(e.entryType)) { o._pending.push(e); if (!o._scheduled) { o._scheduled = true; $host.queueTask(() => o._deliver()); } }
    return e;
  };
  // (Navigation Timing: the entry of the navigation that loaded the
  // document, whose type is that of navigation.activation)
  class PerformanceNavigationTiming extends PerformanceEntry {}
  let navigationEntry = null;
  const withNavigation = () => {
    if (!navigationEntry) {
      const a = $host.navActivation();
      if (!a) return entries;
      const type = a[2] === "reload" ? "reload" : a[2] === "traverse" ? "back_forward" : "navigate";
      navigationEntry = new PerformanceNavigationTiming(String(G.location.href), "navigation", 0, 0);
      navigationEntry.type = type;
      navigationEntry.redirectCount = 0;
    }
    return [navigationEntry, ...entries];
  };
  const timeOrigin = $host.timeOrigin();
  const timing = { navigationStart: timeOrigin, fetchStart: timeOrigin, domainLookupStart: timeOrigin, domainLookupEnd: timeOrigin, connectStart: timeOrigin, connectEnd: timeOrigin, secureConnectionStart: timeOrigin, requestStart: timeOrigin, responseStart: timeOrigin, responseEnd: timeOrigin, domLoading: timeOrigin, domInteractive: 0, domContentLoadedEventStart: 0, domContentLoadedEventEnd: 0, domComplete: 0, loadEventStart: 0, loadEventEnd: 0, unloadEventStart: 0, unloadEventEnd: 0, redirectStart: 0, redirectEnd: 0 };
  class Performance extends EventTarget {
    get timeOrigin() { return timeOrigin; }
    get timing() { return timing; }
    get navigation() { return { type: 0, redirectCount: 0 }; }
    get memory() { return { jsHeapSizeLimit: 2e9, totalJSHeapSize: 5e7, usedJSHeapSize: 3e7 }; }
    get eventCounts() { return new Map(); }
    now() { return $host.now(); }
    mark(name, options = {}) { return addEntry(new PerformanceEntry(String(name), "mark", options.startTime === undefined ? $host.now() : options.startTime, 0, options.detail === undefined ? null : options.detail)); }
    measure(name, a, b) {
      const at = (x, fallback) => { if (x === undefined) return fallback; if (typeof x === "number") return x; const m = entries.filter((e) => e.entryType === "mark" && e.name === String(x)).pop(); if (m) return m.startTime; if (x in timing) return Math.max(0, timing[x] - timeOrigin); throw new DOMException("The mark '" + x + "' does not exist", "SyntaxError"); };
      let start = 0, end = $host.now(), detail = null;
      if (a && typeof a === "object") { start = at(a.start, 0); end = a.end !== undefined ? at(a.end) : a.duration !== undefined ? start + a.duration : end; detail = a.detail === undefined ? null : a.detail; }
      else { start = at(a, 0); end = at(b, end); }
      return addEntry(new PerformanceEntry(String(name), "measure", start, end - start, detail));
    }
    clearMarks(name) { for (let i = entries.length - 1; i >= 0; i--) if (entries[i].entryType === "mark" && (name === undefined || entries[i].name === name)) entries.splice(i, 1); }
    clearMeasures(name) { for (let i = entries.length - 1; i >= 0; i--) if (entries[i].entryType === "measure" && (name === undefined || entries[i].name === name)) entries.splice(i, 1); }
    clearResourceTimings() {}
    setResourceTimingBufferSize() {}
    getEntries() { return withNavigation().slice(); }
    getEntriesByType(type) { return withNavigation().filter((e) => e.entryType === type); }
    getEntriesByName(name, type) { return withNavigation().filter((e) => e.name === name && (type === undefined || e.entryType === type)); }
    toJSON() { return { timeOrigin, timing }; }
  }
  handlers(Performance, ["resourcetimingbufferfull"]);
  class PerformanceObserver {
    constructor(callback) { this._callback = callback; this._types = new Set(); this._pending = []; this._scheduled = false; }
    observe(options = {}) { for (const t of options.entryTypes || (options.type ? [options.type] : [])) this._types.add(t); if (!perfObservers.includes(this)) perfObservers.push(this); }
    disconnect() { const i = perfObservers.indexOf(this); if (i >= 0) perfObservers.splice(i, 1); this._pending = []; }
    takeRecords() { const p = this._pending; this._pending = []; return p; }
    _deliver() { this._scheduled = false; const list = this.takeRecords(); if (!list.length) return; this._callback({ getEntries: () => list, getEntriesByType: (t) => list.filter((e) => e.entryType === t), getEntriesByName: (n) => list.filter((e) => e.name === n) }, this); }
  }
  PerformanceObserver.supportedEntryTypes = ["mark", "measure"];
  def("Performance", Performance);
  def("PerformanceEntry", PerformanceEntry);
  def("PerformanceMark", PerformanceEntry);
  def("PerformanceNavigationTiming", PerformanceNavigationTiming);
  def("PerformanceMeasure", PerformanceEntry);
  def("PerformanceObserver", PerformanceObserver);
  def("performance", new Performance());
  helpers.setTiming = (name) => { timing[name] = Date.now(); };

  // ---- media queries, CSS
  const mediaLists = [];
  class MediaQueryList extends EventTarget {
    constructor(media) { super(); this.media = media; this._last = $host.mediaMatches(media); }
    get matches() { return $host.mediaMatches(this.media); }
    addListener(f) { this.addEventListener("change", f); }
    removeListener(f) { this.removeEventListener("change", f); }
  }
  handlers(MediaQueryList, ["change"]);
  def("MediaQueryList", MediaQueryList);
  def("matchMedia", (query) => { const m = new MediaQueryList(String(query)); mediaLists.push(m); if (mediaLists.length > 500) mediaLists.shift(); return m; });
  helpers.viewportChanged = () => {
    for (const m of mediaLists) { const now = m.matches; if (now !== m._last) { m._last = now; fire(m, "change", { media: m.media, matches: now }, G.MediaQueryListEvent); } }
  };
  def("CSS", {
    supports(a, b) { return b === undefined ? $host.cssSupports(String(a)) : $host.cssSupports(String(a), String(b)); },
    escape(s) { return $host.cssEscape(String(s)); },
    px: (n) => ({ value: n, unit: "px", toString: () => n + "px" }),
    registerProperty(d) {
      const fail = (m) => { throw new TypeError("Failed to execute 'registerProperty' on 'CSS': " + m); };
      if (d === null || (typeof d !== "object" && typeof d !== "function")) fail("parameter 1 is not of type 'PropertyDefinition'.");
      if (d.name === undefined) fail("required member name is undefined.");
      if (d.inherits === undefined) fail("required member inherits is undefined.");
      $host.cssRegisterProperty(String(d.name), d.syntax === undefined ? "*" : String(d.syntax), !!d.inherits,
                                d.initialValue === undefined ? undefined : String(d.initialValue));
    },
  });

  // ---- the CSS Custom Highlight API: Highlight (a set of ranges, live
  // ranges or OpaqueRanges) and the registry CSS.highlights, with
  // highlightsFromPoint ($host.rangeHit: the point is in a rectangle of the
  // range, which is in the document or in one of the shadow roots given).
  class Highlight extends Set {
    constructor(...ranges) {
      super();
      this._priority = 0;
      this._type = "highlight";
      for (const r of ranges) this.add(r);
    }
    add(range) {
      if (!(range instanceof G.AbstractRange))
        throw new TypeError("Failed to execute 'add' on 'Highlight': parameter 1 is not of type 'AbstractRange'.");
      return super.add(range);
    }
    get priority() { return this._priority; }
    set priority(v) { this._priority = Number(v) | 0; }
    get type() { return this._type; }
    set type(v) {
      v = String(v);
      if (v === "highlight" || v === "spelling-error" || v === "grammar-error") this._type = v;
    }
  }
  def("Highlight", Highlight);
  class HighlightRegistry extends Map {
    set(name, highlight) {
      if (!(highlight instanceof Highlight))
        throw new TypeError("Failed to execute 'set' on 'HighlightRegistry': parameter 2 is not of type 'Highlight'.");
      return super.set(String(name), highlight);
    }
    highlightsFromPoint(x, y, options) {
      x = Number(x); y = Number(y);
      if (!Number.isFinite(x) || !Number.isFinite(y))
        throw new TypeError("Failed to execute 'highlightsFromPoint' on 'HighlightRegistry': The provided double value is non-finite.");
      const roots = options && options.shadowRoots ? Array.from(options.shadowRoots) : [];
      const hits = [];
      let order = 0;
      for (const highlight of this.values()) {
        const ranges = [];
        for (const r of highlight) if ($host.rangeHit(r, x, y, roots)) ranges.push(r);
        if (ranges.length) hits.push({ highlight, ranges, order });
        order++;
      }
      // the highest priority first; of the same, the one registered last
      hits.sort((a, b) => (b.highlight.priority - a.highlight.priority) || (b.order - a.order));
      return hits.map(({ highlight, ranges }) => ({ highlight, ranges }));
    }
  }
  def("HighlightRegistry", HighlightRegistry);
  G.CSS.highlights = new HighlightRegistry();

  // ---- crypto: Crypto, SubtleCrypto and CryptoKey (W3C Web Cryptography).
  // The arithmetic is in Lisp ($host.crypto*, src/script/crypto.lisp); a key
  // keeps its parts as octets, named as in a JWK.
  const hex = (n, w) => n.toString(16).padStart(w, "0");
  const cryptoError = (name, message) => new DOMException(message || "The operation failed for an operation-specific reason", name);
  const bufferBytes = (x) => {
    if (x instanceof ArrayBuffer) return new Uint8Array(x.slice(0));
    if (ArrayBuffer.isView(x)) return new Uint8Array(x.buffer.slice(x.byteOffset, x.byteOffset + x.byteLength));
    throw new TypeError("The provided value is not of type '(ArrayBuffer or ArrayBufferView)'");
  };
  const algNames = ["RSASSA-PKCS1-v1_5", "RSA-PSS", "RSA-OAEP", "ECDSA", "ECDH", "Ed25519", "X25519", "AES-CTR", "AES-CBC",
    "AES-GCM", "AES-KW", "HMAC", "SHA-1", "SHA-256", "SHA-384", "SHA-512", "HKDF", "PBKDF2"];
  const hashNames = ["SHA-1", "SHA-256", "SHA-384", "SHA-512"];
  const canonicalName = (name, names) => {
    const upper = String(name).toUpperCase();
    const found = names.find((n) => n.toUpperCase() === upper);
    if (!found) throw cryptoError("NotSupportedError", "Algorithm: Unrecognized name");
    return found;
  };
  const normalizeAlgorithm = (alg) => {
    if (typeof alg === "string") alg = { name: alg };
    else if (!isObj(alg)) throw new TypeError("Algorithm: Not an object");
    if (alg.name === undefined) throw new TypeError("Algorithm: name: Missing or not a string");
    const out = {};
    for (const k in alg) out[k] = alg[k];
    out.name = canonicalName(alg.name, algNames);
    if (out.hash !== undefined) out.hash = { name: canonicalName(typeof out.hash === "string" ? out.hash : isObj(out.hash) ? out.hash.name : out.hash, hashNames) };
    return out;
  };
  const needHash = (alg) => { if (!alg.hash) throw new TypeError("Algorithm: hash: Missing"); return alg.hash.name; };
  const hashBits = (h) => (h === "SHA-1" ? 160 : +h.slice(4));
  const blockBits = (h) => (h === "SHA-384" || h === "SHA-512" ? 1024 : 512);
  // the usages a key of each algorithm may have: [public or secret, private]
  const usageSets = {
    "RSASSA-PKCS1-v1_5": [["verify"], ["sign"]], "RSA-PSS": [["verify"], ["sign"]],
    "RSA-OAEP": [["encrypt", "wrapKey"], ["decrypt", "unwrapKey"]],
    ECDSA: [["verify"], ["sign"]], Ed25519: [["verify"], ["sign"]],
    ECDH: [[], ["deriveKey", "deriveBits"]], X25519: [[], ["deriveKey", "deriveBits"]],
    "AES-CTR": [["encrypt", "decrypt", "wrapKey", "unwrapKey"]], "AES-CBC": [["encrypt", "decrypt", "wrapKey", "unwrapKey"]],
    "AES-GCM": [["encrypt", "decrypt", "wrapKey", "unwrapKey"]], "AES-KW": [["wrapKey", "unwrapKey"]],
    HMAC: [["sign", "verify"]], HKDF: [["deriveKey", "deriveBits"]], PBKDF2: [["deriveKey", "deriveBits"]],
  };
  const usageOrder = ["encrypt", "decrypt", "sign", "verify", "deriveKey", "deriveBits", "wrapKey", "unwrapKey"];
  const checkUsages = (usages, allowed) => {
    const list = [...usages].map(String);
    for (const u of list) if (!allowed.includes(u)) throw cryptoError("SyntaxError", "Cannot create a key using the specified key usages.");
    return usageOrder.filter((u) => list.includes(u));
  };
  const keySlots = new WeakMap();
  class CryptoKey {
    constructor() { throw new TypeError("Illegal constructor"); }
    get type() { return keySlots.get(this).type; }
    get extractable() { return keySlots.get(this).extractable; }
    get algorithm() { return keySlots.get(this).algorithm; }
    get usages() { return keySlots.get(this).usages; }
  }
  def("CryptoKey", CryptoKey);
  const makeKey = (type, extractable, algorithm, usages, data) => {
    const key = Object.create(CryptoKey.prototype);
    keySlots.set(key, { type, extractable, algorithm, usages, data });
    return key;
  };
  const slots = (key) => { const s = isObj(key) && keySlots.get(key); if (!s) throw new TypeError("parameter is not of type 'CryptoKey'."); return s; };
  helpers.cryptoKeySlots = (key) => keySlots.get(key);
  helpers.makeCryptoKey = makeKey;
  // the serializable platform objects of the prelude, for structuredClone
  // (and so postMessage and history.state): the copy, or undefined
  // the serializable geometry objects and ImageData as [interface, data],
  // and back (structuredClone, IndexedDB)
  helpers.platformParts = (v) => {
    const p = Object.getPrototypeOf(v);
    if (p === DOMRect.prototype || p === DOMRectReadOnly.prototype)
      return [p === DOMRect.prototype ? "DOMRect" : "DOMRectReadOnly", [+v.x, +v.y, +v.width, +v.height]];
    if (p === DOMPoint.prototype || p === DOMPointReadOnly.prototype)
      return [p === DOMPoint.prototype ? "DOMPoint" : "DOMPointReadOnly", [+v.x, +v.y, +v.z, +v.w]];
    if (p === DOMMatrix.prototype || p === DOMMatrixReadOnly.prototype)
      return [p === DOMMatrix.prototype ? "DOMMatrix" : "DOMMatrixReadOnly", [+v.a, +v.b, +v.c, +v.d, +v.e, +v.f]];
    if (p === ImageData.prototype) return ["ImageData", [v.width, v.height, new Uint8ClampedArray(v.data)]];
    return null;
  };
  helpers.platformMake = (kind, data) => {
    switch (kind) {
      case "DOMRect": return new DOMRect(...data);
      case "DOMRectReadOnly": return new DOMRectReadOnly(...data);
      case "DOMPoint": return new DOMPoint(...data);
      case "DOMPointReadOnly": return new DOMPointReadOnly(...data);
      case "DOMMatrix": return new DOMMatrix(data);
      case "DOMMatrixReadOnly": return new DOMMatrixReadOnly(data);
      case "ImageData": return new ImageData(data[2], data[0], data[1]);
    }
    return undefined;
  };
  helpers.cloneSerializable = (v) => {
    const s = keySlots.get(v);
    if (s) return makeKey(s.type, s.extractable, G.structuredClone(s.algorithm), s.usages.slice(), s.data);
    if (v instanceof File) {
      const f = new File([], v.name, { type: v.type, lastModified: v.lastModified });
      f._bytes = v._bytes.slice();
      return f;
    }
    if (v instanceof Blob) {
      const b = new Blob([], { type: v.type });
      b._bytes = v._bytes.slice();
      return b;
    }
    if (v instanceof FileList) return helpers.fileList(Array.from(v, (f) => helpers.cloneSerializable(f)));
    const parts = helpers.platformParts(v);
    if (parts) return helpers.platformMake(parts[0], parts[1]);
    if (isDOMException(v)) {
      const get = (k) => { const d = Object.getOwnPropertyDescriptor(v, k); return d && "value" in d ? String(d.value) : ""; };
      const e = new DOMException(get("message"), get("name"));
      const stack = Object.getOwnPropertyDescriptor(v, "stack");
      if (stack && typeof stack.value === "string") Object.defineProperty(e, "stack", { value: stack.value, writable: true, configurable: true });
      return e;
    }
    return undefined;
  };
  const useKey = (key, alg, usage) => {
    const s = slots(key);
    if (s.algorithm.name !== alg.name) throw cryptoError("InvalidAccessError", "The requested operation is not valid for the provided key");
    if (!s.usages.includes(usage)) throw cryptoError("InvalidAccessError", "key.usages does not permit this operation");
    return s;
  };
  const curves = ["P-256", "P-384", "P-521"];
  const curveBytes = { "P-256": 32, "P-384": 48, "P-521": 66 };
  const checkCurve = (alg) => {
    if (!curves.includes(alg.namedCurve)) throw cryptoError("NotSupportedError", "Unsupported namedCurve");
    return alg.namedCurve;
  };
  const isRSA = (n) => n === "RSASSA-PKCS1-v1_5" || n === "RSA-PSS" || n === "RSA-OAEP";
  const isAES = (n) => n.startsWith("AES-");
  const isOKP = (n) => n === "Ed25519" || n === "X25519";
  const rsaParts = ["n", "e", "d", "p", "q", "dp", "dq", "qi"];
  // the public key of a private one (shares the parts that are public)
  const publicData = (data) => (data.kind === "RSA" ? { kind: "RSA", rsa: data.rsa.slice(0, 2).concat([null, null, null, null, null, null]) }
                                : { kind: data.kind, crv: data.crv, d: null, x: data.x, y: data.y });
  const rsaAlgorithm = (alg, n, e) => ({ name: alg.name, modulusLength: n, publicExponent: e, hash: alg.hash });
  const bitLength = (bytes) => { let i = 0; while (i < bytes.length && bytes[i] === 0) i++; return i === bytes.length ? 0 : (bytes.length - i - 1) * 8 + (32 - Math.clz32(bytes[i])); };
  const secretAlgorithm = (alg, bits) => (alg.name === "HMAC" ? { name: "HMAC", hash: alg.hash, length: bits } : { name: alg.name, length: bits });
  const secretKey = (alg, bytes, extractable, usages, bits) => {
    if (isAES(alg.name) && bytes.length === 24) throw cryptoError("OperationError", "192-bit AES keys are not supported");
    if (isAES(alg.name) && bytes.length !== 16 && bytes.length !== 32) throw cryptoError("DataError", "AES key data must be 128 or 256 bits");
    if (alg.name === "HMAC") {
      if (alg.length !== undefined && (alg.length > bytes.length * 8 || alg.length <= (bytes.length - 1) * 8)) throw cryptoError("DataError", "Invalid key length");
      if (!bytes.length) throw cryptoError("DataError", "HMAC key data must not be empty");
    }
    const kdf = alg.name === "HKDF" || alg.name === "PBKDF2";
    if (kdf && extractable) throw cryptoError("SyntaxError", "KDF keys must set extractable=false");
    const list = checkUsages(usages, usageSets[alg.name][0]);
    if (!list.length) throw cryptoError("SyntaxError", "Usages cannot be empty when creating a key.");
    const algorithm = kdf ? { name: alg.name } : secretAlgorithm(alg, alg.name === "HMAC" && alg.length !== undefined ? alg.length : bits || bytes.length * 8);
    return makeKey("secret", !!extractable, algorithm, list, { kind: "oct", k: bytes });
  };
  // a key from its parts (DATA), checked against ALG; TYPE "public" or "private"
  const asymmetricKey = (alg, data, type, extractable, usages) => {
    const name = alg.name;
    const sets = usageSets[name];
    if (!sets || sets.length < 2) throw cryptoError("NotSupportedError", "The algorithm does not support this format");
    const list = checkUsages(usages, sets[type === "public" ? 0 : 1]);
    if (type === "private" && !list.length) throw cryptoError("SyntaxError", "Usages cannot be empty when creating a key.");
    let algorithm;
    if (isRSA(name)) {
      if (data.kind !== "RSA") throw cryptoError("DataError", "The key is not an RSA key");
      needHash(alg);
      algorithm = rsaAlgorithm(alg, bitLength(data.rsa[0]), data.rsa[1]);
    } else if (isOKP(name)) {
      if (data.kind !== "OKP" || data.crv !== name) throw cryptoError("DataError", "The key is not an " + name + " key");
      algorithm = { name };
    } else {
      if (data.kind !== "EC") throw cryptoError("DataError", "The key is not an EC key");
      const crv = checkCurve(alg);
      if (data.crv !== crv) throw cryptoError("DataError", "The namedCurve does not match the key");
      algorithm = { name, namedCurve: crv };
    }
    return makeKey(type, !!extractable, algorithm, list, data);
  };
  const completeKey = (data) => {
    const parts = data.kind === "RSA" ? data.rsa : data.kind === "EC" ? [data.d, data.x, data.y] : [data.d, data.x];
    const out = $host.cryptoCompleteKey(data.kind, data.crv || "", parts);
    if (data.kind === "RSA") return { kind: "RSA", rsa: out };
    return data.kind === "EC" ? { kind: "EC", crv: data.crv, d: out[0], x: out[1], y: out[2] } : { kind: "OKP", crv: data.crv, d: out[0], x: out[1] };
  };
  const b64u = (bytes) => $host.base64url(bytes);
  const unb64u = (s, what) => {
    if (typeof s !== "string") throw cryptoError("DataError", "The JWK member \"" + what + "\" was missing or not a string");
    const b = $host.base64urlDecode(s);
    if (!b) throw cryptoError("DataError", "The JWK member \"" + what + "\" could not be base64url decoded");
    return b;
  };
  const jwkAlg = (algorithm) => {
    const n = algorithm.name, h = algorithm.hash && algorithm.hash.name;
    const bits = h && h.slice(4) === "1" ? "1" : h && h.slice(4);
    if (isAES(n)) return "A" + algorithm.length + n.slice(4);
    if (n === "HMAC") return "HS" + bits;
    if (n === "RSASSA-PKCS1-v1_5") return "RS" + bits;
    if (n === "RSA-PSS") return "PS" + bits;
    if (n === "RSA-OAEP") return h === "SHA-1" ? "RSA-OAEP" : "RSA-OAEP-" + bits;
    return undefined;
  };
  const importJwk = (jwk, alg, extractable, usages) => {
    if (!isObj(jwk)) throw new TypeError("Key data must be an object for JWK import");
    const name = alg.name;
    if (typeof jwk.kty !== "string") throw cryptoError("DataError", "The required JWK member \"kty\" was missing");
    if (jwk.ext === false && extractable) throw cryptoError("DataError", "The JWK \"ext\" member was inconsistent with that specified by the Web Crypto call");
    if (jwk.key_ops !== undefined) {
      if (!Array.isArray(jwk.key_ops)) throw cryptoError("DataError", "The JWK \"key_ops\" member was not an array");
      for (const u of usages) if (!jwk.key_ops.includes(u)) throw cryptoError("DataError", "The JWK \"key_ops\" member was inconsistent with that specified by the Web Crypto call");
    }
    if (isAES(name) || name === "HMAC" || name === "HKDF" || name === "PBKDF2") {
      if (jwk.kty !== "oct") throw cryptoError("DataError", "The JWK \"kty\" member was not \"oct\"");
      const k = unb64u(jwk.k, "k");
      const expected = isAES(name) ? "A" + k.length * 8 + name.slice(4) : name === "HMAC" ? jwkAlg({ name, hash: { name: needHash(alg) } }) : undefined;
      if (jwk.alg !== undefined && expected !== undefined && jwk.alg !== expected) throw cryptoError("DataError", "The JWK \"alg\" member was inconsistent with that specified by the Web Crypto call");
      return secretKey(alg, k, extractable, usages);
    }
    let data, priv;
    if (isRSA(name)) {
      if (jwk.kty !== "RSA") throw cryptoError("DataError", "The JWK \"kty\" member was not \"RSA\"");
      const expected = jwkAlg({ name, hash: { name: needHash(alg) } });
      if (jwk.alg !== undefined && jwk.alg !== expected) throw cryptoError("DataError", "The JWK \"alg\" member was inconsistent with that specified by the Web Crypto call");
      priv = jwk.d !== undefined;
      data = { kind: "RSA", rsa: rsaParts.map((p, i) => (i < 2 || priv && jwk[p] !== undefined ? unb64u(jwk[p], p) : null)) };
    } else if (isOKP(name)) {
      if (jwk.kty !== "OKP" || jwk.crv !== name) throw cryptoError("DataError", "The JWK \"crv\" member was inconsistent");
      priv = jwk.d !== undefined;
      data = { kind: "OKP", crv: name, d: priv ? unb64u(jwk.d, "d") : null, x: unb64u(jwk.x, "x") };
    } else {
      if (jwk.kty !== "EC") throw cryptoError("DataError", "The JWK \"kty\" member was not \"EC\"");
      const crv = checkCurve(alg);
      if (jwk.crv !== crv) throw cryptoError("DataError", "The JWK's \"crv\" member specified a different curve than requested");
      priv = jwk.d !== undefined;
      const n = curveBytes[crv];
      const d = priv ? unb64u(jwk.d, "d") : null, x = unb64u(jwk.x, "x"), y = unb64u(jwk.y, "y");
      if (x.length !== n || y.length !== n || d && d.length !== n) throw cryptoError("DataError", "The JWK member has the wrong length");
      data = { kind: "EC", crv, d, x, y };
    }
    return asymmetricKey(alg, completeKey(data), priv ? "private" : "public", extractable, usages);
  };
  const exportJwk = (s) => {
    const d = s.data, jwk = {};
    const put = (k, v) => { if (v !== undefined && v !== null) jwk[k] = v; };
    if (d.kind === "oct") {
      put("alg", jwkAlg(s.algorithm)); jwk.ext = s.extractable; jwk.k = b64u(d.k); jwk.key_ops = s.usages.slice(); jwk.kty = "oct";
    } else if (d.kind === "RSA") {
      put("alg", jwkAlg(s.algorithm));
      const parts = {};
      rsaParts.forEach((p, i) => { if (d.rsa[i]) parts[p] = b64u(d.rsa[i]); });
      if (s.type === "private") { jwk.d = parts.d; jwk.dp = parts.dp; jwk.dq = parts.dq; }
      jwk.e = parts.e; jwk.ext = s.extractable; jwk.key_ops = s.usages.slice(); jwk.kty = "RSA"; jwk.n = parts.n;
      if (s.type === "private") { jwk.p = parts.p; jwk.q = parts.q; jwk.qi = parts.qi; }
    } else {
      jwk.crv = d.crv;
      if (s.type === "private") jwk.d = b64u(d.d);
      jwk.ext = s.extractable; jwk.key_ops = s.usages.slice(); jwk.kty = d.kind; jwk.x = b64u(d.x);
      if (d.kind === "EC") jwk.y = b64u(d.y);
    }
    return jwk;
  };
  const derParts = (d) => (d.kind === "RSA" ? d.rsa : d.kind === "EC" ? [d.d, d.x, d.y] : [d.d, d.x]);
  const fromDer = (r) => (r[0] === "RSA" ? { kind: "RSA", rsa: r[2] }
                          : r[0] === "EC" ? { kind: "EC", crv: r[1], d: r[2][0], x: r[2][1], y: r[2][2] }
                          : { kind: "OKP", crv: r[1], d: r[2][0], x: r[2][1] });
  const importKey = (format, keyData, alg, extractable, usages) => {
    format = String(format);
    if (!["raw", "jwk", "spki", "pkcs8"].includes(format)) throw new TypeError("The provided value '" + format + "' is not a valid enum value of type KeyFormat.");
    if (alg.name.startsWith("SHA-")) throw cryptoError("NotSupportedError", "Algorithm: Unrecognized name");
    if (format === "jwk") return importJwk(keyData, alg, extractable, usages);
    const bytes = bufferBytes(keyData);
    const name = alg.name;
    if (format === "raw") {
      if (usageSets[name].length === 1) return secretKey(alg, bytes, extractable, usages);
      if (isRSA(name)) throw cryptoError("NotSupportedError", "The algorithm does not support this format");
      if (isOKP(name)) {
        if (bytes.length !== 32) throw cryptoError("DataError", "The key data has the wrong length");
        return asymmetricKey(alg, { kind: "OKP", crv: name, d: null, x: bytes }, "public", extractable, usages);
      }
      const crv = checkCurve(alg);
      const xy = $host.cryptoEcPoint(crv, bytes);
      if (!xy) throw cryptoError("DataError", "The key data is not a valid point");
      return asymmetricKey(alg, { kind: "EC", crv, d: null, x: xy[0], y: xy[1] }, "public", extractable, usages);
    }
    if (usageSets[name].length === 1) throw cryptoError("NotSupportedError", "The algorithm does not support this format");
    const data = fromDer($host.cryptoImportDer(format, bytes));
    return asymmetricKey(alg, data, format === "spki" ? "public" : "private", extractable, usages);
  };
  const exportKey = (format, key) => {
    format = String(format);
    if (!["raw", "jwk", "spki", "pkcs8"].includes(format)) throw new TypeError("The provided value '" + format + "' is not a valid enum value of type KeyFormat.");
    const s = slots(key);
    if (!s.extractable) throw cryptoError("InvalidAccessError", "key is not extractable");
    const d = s.data;
    if (format === "jwk") return exportJwk(s);
    if (format === "raw") {
      if (d.kind === "oct") return d.k.slice().buffer;
      if (s.type !== "public" || d.kind === "RSA") throw cryptoError("InvalidAccessError", "The key is not of the expected type");
      if (d.kind === "OKP") return d.x.slice().buffer;
      const out = new Uint8Array(1 + d.x.length * 2);
      out[0] = 4; out.set(d.x, 1); out.set(d.y, 1 + d.x.length);
      return out.buffer;
    }
    if (d.kind === "oct" || (format === "spki") !== (s.type === "public")) throw cryptoError("InvalidAccessError", "The key is not of the expected type");
    return $host.cryptoExportDer(format, d.kind, d.crv || "", derParts(d)).buffer;
  };
  const randomKey = (bytes) => $host.randomBytes(bytes);
  const generateKey = (alg, extractable, usages) => {
    const name = alg.name;
    if (name.startsWith("SHA-") || name === "HKDF" || name === "PBKDF2") throw cryptoError("NotSupportedError", "Algorithm: Unrecognized name");
    if (isAES(name)) {
      if (alg.length === 192) throw cryptoError("OperationError", "192-bit AES keys are not supported");
      if (alg.length !== 128 && alg.length !== 256) throw cryptoError("OperationError", "AES key length must be 128 or 256 bits");
      return secretKey(alg, randomKey(alg.length / 8), extractable, usages);
    }
    if (name === "HMAC") {
      const h = needHash(alg);
      const bits = alg.length === undefined ? blockBits(h) : alg.length >>> 0;
      if (!bits) throw cryptoError("OperationError", "Invalid key length");
      return secretKey(alg, randomKey(Math.ceil(bits / 8)), extractable, usages, bits);
    }
    const sets = usageSets[name];
    const pub = checkUsages([...usages].filter((u) => sets[0].includes(u)), sets[0]);
    checkUsages(usages, sets[0].concat(sets[1]));
    let data;
    if (isRSA(name)) {
      needHash(alg);
      const bits = alg.modulusLength >>> 0;
      const e = bufferBytes(alg.publicExponent);
      const ev = e.reduce((a, b) => a * 256 + b, 0);
      if (bits < 256 || bits > 16384 || bits % 8) throw cryptoError("OperationError", "The modulus length is not supported");
      if (ev !== 3 && ev !== 65537) throw cryptoError("OperationError", "The \"publicExponent\" must be either 3 or 65537");
      data = { kind: "RSA", rsa: $host.cryptoGenerate("RSA", "", bits, e) };
    } else if (isOKP(name)) {
      const r = $host.cryptoGenerate("OKP", name);
      data = { kind: "OKP", crv: name, d: r[0], x: r[1] };
    } else {
      const crv = checkCurve(alg);
      const r = $host.cryptoGenerate("EC", crv);
      data = { kind: "EC", crv, d: r[0], x: r[1], y: r[2] };
    }
    const privateKey = asymmetricKey(alg, data, "private", extractable, [...usages].filter((u) => sets[1].includes(u)));
    const publicKey = asymmetricKey(alg, publicData(data), "public", true, pub);
    return { publicKey, privateKey };
  };
  const signParams = (alg, s) => {
    const name = alg.name;
    if (name === "ECDSA") return [needHash(alg), 0];
    if (name === "RSA-PSS") {
      if (alg.saltLength === undefined) throw new TypeError("RsaPssParams: saltLength: Missing required property");
      return [s.algorithm.hash.name, alg.saltLength >>> 0];
    }
    return [s.algorithm.hash && s.algorithm.hash.name, 0];
  };
  const asymmetricKeyArg = (s, alg) => (alg.name === "ECDSA" ? (s.type === "private" ? [s.data.crv, s.data.d] : [s.data.crv, s.data.x, s.data.y])
                                       : alg.name === "Ed25519" ? (s.type === "private" ? s.data.d : s.data.x) : s.data.rsa);
  const sign = (alg, key, data) => {
    const s = useKey(key, alg, "sign");
    if (alg.name === "HMAC") return $host.cryptoHmac(s.algorithm.hash.name, s.data.k, data).buffer;
    const [hash, salt] = signParams(alg, s);
    return $host.cryptoSign(alg.name, asymmetricKeyArg(s, alg), data, hash, salt).buffer;
  };
  const verify = (alg, key, signature, data) => {
    const s = useKey(key, alg, "verify");
    if (alg.name === "HMAC") {
      const mac = $host.cryptoHmac(s.algorithm.hash.name, s.data.k, data);
      return mac.length === signature.length && mac.every((b, i) => b === signature[i]);
    }
    const [hash, salt] = signParams(alg, s);
    return $host.cryptoVerify(alg.name, asymmetricKeyArg(s, alg), signature, data, hash, salt);
  };
  const cipher = (alg, key, data, encrypt) => {
    const s = useKey(key, alg, encrypt ? "encrypt" : "decrypt");
    const name = alg.name;
    let out;
    if (name === "RSA-OAEP") {
      out = $host.cryptoOaep(encrypt, s.data.rsa, s.algorithm.hash.name, alg.label === undefined ? new Uint8Array(0) : bufferBytes(alg.label), data);
    } else if (name === "AES-GCM") {
      const iv = bufferBytes(alg.iv);
      const tag = alg.tagLength === undefined ? 128 : alg.tagLength;
      if (![32, 64, 96, 104, 112, 120, 128].includes(tag)) throw cryptoError("OperationError", "The tag length is not supported");
      if (!iv.length) throw cryptoError("OperationError", "The iv must not be empty");
      out = $host.cryptoAes(name, encrypt, s.data.k, iv, data, alg.additionalData === undefined ? new Uint8Array(0) : bufferBytes(alg.additionalData), tag / 8);
    } else if (name === "AES-CBC") {
      const iv = bufferBytes(alg.iv);
      if (iv.length !== 16) throw cryptoError("OperationError", "The \"iv\" has an unexpected length -- must be 16 bytes");
      out = $host.cryptoAes(name, encrypt, s.data.k, iv, data);
    } else if (name === "AES-CTR") {
      const counter = bufferBytes(alg.counter);
      const length = alg.length >>> 0;
      if (counter.length !== 16) throw cryptoError("OperationError", "The \"counter\" has an unexpected length -- must be 16 bytes");
      if (length < 1 || length > 128) throw cryptoError("OperationError", "The \"length\" property must be >= 1 and <= 128");
      out = $host.cryptoAes(name, encrypt, s.data.k, counter, data, null, length);
    } else throw cryptoError("NotSupportedError", "The algorithm does not support this operation");
    if (!out) throw cryptoError("OperationError");
    return out.buffer;
  };
  const deriveBits = (alg, key, length) => {
    const s = useKey(key, alg, "deriveBits");
    return deriveWith(alg, s, length);
  };
  const deriveWith = (alg, s, length) => {
    const name = alg.name;
    let out;
    if (name === "ECDH" || name === "X25519") {
      const ps = slots(alg.public);
      if (ps.type !== "public" || ps.algorithm.name !== name || ps.data.crv !== s.data.crv) throw cryptoError("InvalidAccessError", "The public key is not valid for this operation");
      out = $host.cryptoAgree(name, s.data.crv, s.data.d, name === "X25519" ? ps.data.x : [ps.data.x, ps.data.y]);
      if (!out) throw cryptoError("OperationError");
      if (length === null || length === undefined) return out.buffer;
      length = length >>> 0;
      if (length > out.length * 8) throw cryptoError("OperationError", "Length specified for ECDH key derivation is too large.");
      const bytes = out.slice(0, Math.ceil(length / 8));
      if (length % 8) bytes[bytes.length - 1] &= 0xff << (8 - length % 8);
      return bytes.buffer;
    }
    if (length === null || length === undefined) throw cryptoError("OperationError", "The length provided is not valid");
    length = length >>> 0;
    if (length % 8) throw cryptoError("OperationError", "The length provided for HKDF is not a multiple of 8 bits.");
    if (name === "HKDF") {
      out = $host.cryptoHkdf(needHash(alg), s.data.k, bufferBytes(alg.salt), bufferBytes(alg.info), length / 8);
      if (!out) throw cryptoError("OperationError", "The length provided for HKDF is too large.");
      return out.buffer;
    }
    if (name === "PBKDF2") {
      const iterations = alg.iterations >>> 0;
      if (!iterations) throw cryptoError("OperationError", "PBKDF2 requires iterations > 0");
      if (!length) throw cryptoError("OperationError", "The length provided is not valid");
      return $host.cryptoPbkdf2(needHash(alg), s.data.k, bufferBytes(alg.salt), iterations, length / 8).buffer;
    }
    throw cryptoError("NotSupportedError", "The algorithm does not support this operation");
  };
  const derivedLength = (alg) => {
    if (isAES(alg.name)) {
      if (alg.length === 192) throw cryptoError("OperationError", "192-bit AES keys are not supported");
      if (alg.length !== 128 && alg.length !== 256) throw cryptoError("OperationError", "AES key length must be 128 or 256 bits");
      return alg.length;
    }
    if (alg.name === "HMAC") return alg.length === undefined ? blockBits(needHash(alg)) : alg.length >>> 0;
    if (alg.name === "HKDF" || alg.name === "PBKDF2") return null;
    throw cryptoError("NotSupportedError", "The algorithm does not support this operation");
  };
  const wrapJson = (s) => new TextEncoder().encode(JSON.stringify(s));
  const tryPromise = (f) => new Promise((resolve) => resolve(f()));
  const argCount = (args, n, what) => { if (args.length < n) throw new TypeError("Failed to execute '" + what + "' on 'SubtleCrypto': " + n + " arguments required, but only " + args.length + " present."); };
  class SubtleCrypto {
    constructor() { throw new TypeError("Illegal constructor"); }
    digest(algorithm, data) {
      return tryPromise(() => {
        argCount(arguments, 2, "digest");
        const alg = normalizeAlgorithm(algorithm);
        if (!hashNames.includes(alg.name)) throw cryptoError("NotSupportedError", "Algorithm: Unrecognized name");
        return $host.cryptoDigest(alg.name, bufferBytes(data)).buffer;
      });
    }
    generateKey(algorithm, extractable, usages) {
      return tryPromise(() => { argCount(arguments, 3, "generateKey"); return generateKey(normalizeAlgorithm(algorithm), extractable, usages); });
    }
    importKey(format, keyData, algorithm, extractable, usages) {
      return tryPromise(() => { argCount(arguments, 5, "importKey"); return importKey(format, format === "jwk" ? keyData : bufferBytes(keyData), normalizeAlgorithm(algorithm), extractable, usages); });
    }
    exportKey(format, key) { return tryPromise(() => { argCount(arguments, 2, "exportKey"); return exportKey(format, key); }); }
    sign(algorithm, key, data) {
      return tryPromise(() => { argCount(arguments, 3, "sign"); return sign(normalizeAlgorithm(algorithm), key, bufferBytes(data)); });
    }
    verify(algorithm, key, signature, data) {
      return tryPromise(() => { argCount(arguments, 4, "verify"); return verify(normalizeAlgorithm(algorithm), key, bufferBytes(signature), bufferBytes(data)); });
    }
    encrypt(algorithm, key, data) {
      return tryPromise(() => { argCount(arguments, 3, "encrypt"); return cipher(normalizeAlgorithm(algorithm), key, bufferBytes(data), true); });
    }
    decrypt(algorithm, key, data) {
      return tryPromise(() => { argCount(arguments, 3, "decrypt"); return cipher(normalizeAlgorithm(algorithm), key, bufferBytes(data), false); });
    }
    deriveBits(algorithm, key, length) {
      return tryPromise(() => { argCount(arguments, 2, "deriveBits"); return deriveBits(normalizeAlgorithm(algorithm), key, length); });
    }
    deriveKey(algorithm, key, derivedKeyType, extractable, usages) {
      return tryPromise(() => {
        argCount(arguments, 5, "deriveKey");
        const alg = normalizeAlgorithm(algorithm), type = normalizeAlgorithm(derivedKeyType);
        const s = useKey(key, alg, "deriveKey");
        const bits = deriveWith(alg, s, derivedLength(type));
        return importKey("raw", new Uint8Array(bits), type, extractable, usages);
      });
    }
    wrapKey(format, key, wrappingKey, wrapAlgorithm) {
      return tryPromise(() => {
        argCount(arguments, 4, "wrapKey");
        const alg = normalizeAlgorithm(wrapAlgorithm);
        useKey(wrappingKey, alg, "wrapKey");
        const exported = exportKey(format, key);
        const bytes = format === "jwk" ? wrapJson(exported) : new Uint8Array(exported);
        const s = keySlots.get(wrappingKey);
        if (alg.name === "AES-KW") {
          if (bytes.length % 8) throw cryptoError("OperationError", "The data must be a multiple of 8 bytes");
          return $host.cryptoAes("AES-KW", true, s.data.k, null, bytes).buffer;
        }
        const saved = s.usages;
        s.usages = saved.concat(["encrypt"]);
        try { return cipher(alg, wrappingKey, bytes, true); } finally { s.usages = saved; }
      });
    }
    unwrapKey(format, wrappedKey, unwrappingKey, unwrapAlgorithm, unwrappedKeyAlgorithm, extractable, usages) {
      return tryPromise(() => {
        argCount(arguments, 7, "unwrapKey");
        const alg = normalizeAlgorithm(unwrapAlgorithm);
        useKey(unwrappingKey, alg, "unwrapKey");
        const s = keySlots.get(unwrappingKey);
        const data = bufferBytes(wrappedKey);
        let bytes;
        if (alg.name === "AES-KW") {
          bytes = $host.cryptoAes("AES-KW", false, s.data.k, null, data);
          if (!bytes) throw cryptoError("OperationError");
        } else {
          const saved = s.usages;
          s.usages = saved.concat(["decrypt"]);
          try { bytes = new Uint8Array(cipher(alg, unwrappingKey, data, false)); } finally { s.usages = saved; }
        }
        let keyData = bytes;
        if (format === "jwk") {
          try { keyData = JSON.parse(new TextDecoder().decode(bytes)); } catch (e) { throw cryptoError("DataError", "The JWK could not be parsed"); }
        }
        return importKey(format, keyData, normalizeAlgorithm(unwrappedKeyAlgorithm), extractable, usages);
      });
    }
  }
  def("SubtleCrypto", SubtleCrypto);
  const subtle = Object.create(SubtleCrypto.prototype);
  class Crypto {
    constructor() { throw new TypeError("Illegal constructor"); }
    get subtle() { return subtle; }
    getRandomValues(array) {
      if (!ArrayBuffer.isView(array) || array instanceof DataView || array instanceof Float32Array || array instanceof Float64Array ||
          typeof Float16Array !== "undefined" && array instanceof Float16Array)
        throw new DOMException("The provided ArrayBufferView is of type '" + (array && array.constructor ? array.constructor.name : typeof array) + "', which is not an integer array type.", "TypeMismatchError");
      if (array.byteLength > 65536) throw new DOMException("The ArrayBufferView's byte length (" + array.byteLength + ") exceeds the number of bytes of entropy available via this API (65536).", "QuotaExceededError");
      new Uint8Array(array.buffer, array.byteOffset, array.byteLength).set($host.randomBytes(array.byteLength));
      return array;
    }
    randomUUID() {
      const b = $host.randomBytes(16);
      b[6] = (b[6] & 0x0f) | 0x40; b[8] = (b[8] & 0x3f) | 0x80;
      const h = [...b].map((x) => hex(x, 2));
      return h.slice(0, 4).join("") + "-" + h.slice(4, 6).join("") + "-" + h.slice(6, 8).join("") + "-" + h.slice(8, 10).join("") + "-" + h.slice(10).join("");
    }
  }
  def("Crypto", Crypto);
  def("crypto", Object.create(Crypto.prototype));

  // ---- idle callbacks, misc
  def("requestIdleCallback", (f, options) => G.setTimeout(() => { const start = $host.now(); f({ didTimeout: false, timeRemaining: () => Math.max(0, 50 - ($host.now() - start)) }); }, 1));
  def("cancelIdleCallback", (id) => G.clearTimeout(id));
  def("reportError", (e) => { G.setTimeout(() => { throw e; }, 0); });

  // ---- observers that depend on layout
  const intersectionObservers = new Set();
  class IntersectionObserverEntry {
    constructor(init) { Object.assign(this, init); }
  }
  class IntersectionObserver {
    constructor(callback, options = {}) {
      this._callback = callback; this._targets = new Map();
      this.root = options.root || null; this.rootMargin = options.rootMargin || "0px 0px 0px 0px";
      const t = options.threshold; this.thresholds = Array.isArray(t) ? t : [t === undefined ? 0 : t];
      const m = String(this.rootMargin).split(/\s+/).map((x) => parseFloat(x) || 0);
      this._margin = [m[0], m[1] === undefined ? m[0] : m[1], m[2] === undefined ? m[0] : m[2], m[3] === undefined ? (m[1] === undefined ? m[0] : m[1]) : m[3]];
    }
    observe(target) { if (!this._targets.has(target)) { this._targets.set(target, undefined); intersectionObservers.add(this); scheduleLayoutCheck(); } }
    unobserve(target) { this._targets.delete(target); if (!this._targets.size) intersectionObservers.delete(this); }
    disconnect() { this._targets.clear(); intersectionObservers.delete(this); }
    takeRecords() { return []; }
    _check() {
      const entries = [];
      const vw = G.innerWidth, vh = G.innerHeight, m = this._margin;
      const rootRect = this.root && this.root.getBoundingClientRect ? this.root.getBoundingClientRect() : new DOMRect(0, 0, vw, vh);
      const top = rootRect.top - m[0], right = rootRect.right + m[1], bottom = rootRect.bottom + m[2], left = rootRect.left - m[3];
      for (const [target, was] of this._targets) {
        if (!target.isConnected) continue;
        const r = target.getBoundingClientRect();
        const ix = Math.max(left, r.left), iy = Math.max(top, r.top);
        const iw = Math.min(right, r.right) - ix, ih = Math.min(bottom, r.bottom) - iy;
        const visible = iw >= 0 && ih >= 0 && (r.width > 0 || r.height > 0 || target.getClientRects().length > 0);
        const area = r.width * r.height;
        const ratio = visible ? (area > 0 ? Math.max(0, iw) * Math.max(0, ih) / area : 1) : 0;
        const state = visible ? 1 + this.thresholds.filter((t) => ratio >= t).length : 0;
        if (state !== was) {
          this._targets.set(target, state);
          entries.push(new IntersectionObserverEntry({ target, time: $host.now(), isIntersecting: visible, intersectionRatio: ratio, boundingClientRect: r, rootBounds: rootRect, intersectionRect: visible ? new DOMRect(ix, iy, Math.max(0, iw), Math.max(0, ih)) : new DOMRect(0, 0, 0, 0), isVisible: visible }));
        }
      }
      if (entries.length) this._callback(entries, this);
    }
  }
  const resizeObservers = new Set();
  class ResizeObserver {
    constructor(callback) { this._callback = callback; this._targets = new Map(); }
    observe(target) { if (!this._targets.has(target)) { this._targets.set(target, null); resizeObservers.add(this); scheduleLayoutCheck(); } }
    unobserve(target) { this._targets.delete(target); if (!this._targets.size) resizeObservers.delete(this); }
    disconnect() { this._targets.clear(); resizeObservers.delete(this); }
    _check() {
      const entries = [];
      for (const [target, was] of this._targets) {
        if (!target.isConnected) continue;
        const r = target.getBoundingClientRect();
        const key = r.width + "x" + r.height;
        if (key !== was) {
          this._targets.set(target, key);
          const size = [{ inlineSize: r.width, blockSize: r.height }];
          entries.push({ target, contentRect: new DOMRect(0, 0, r.width, r.height), borderBoxSize: size, contentBoxSize: size, devicePixelContentBoxSize: size });
        }
      }
      if (entries.length) this._callback(entries, this);
    }
  }
  let layoutCheckScheduled = false;
  const layoutCheck = () => {
    layoutCheckScheduled = false;
    for (const o of Array.from(resizeObservers)) { try { o._check(); } catch (e) { G.reportError(e); } }
    for (const o of Array.from(intersectionObservers)) { try { o._check(); } catch (e) { G.reportError(e); } }
  };
  const scheduleLayoutCheck = () => { if (!layoutCheckScheduled) { layoutCheckScheduled = true; G.setTimeout(layoutCheck, 0); } };
  helpers.layoutChanged = () => { if (resizeObservers.size || intersectionObservers.size) scheduleLayoutCheck(); };
  helpers.hasLayoutObservers = () => resizeObservers.size + intersectionObservers.size > 0;
  def("IntersectionObserver", IntersectionObserver);
  def("IntersectionObserverEntry", IntersectionObserverEntry);
  def("ResizeObserver", ResizeObserver);

  // ---- constructors of elements
  const doc = G.document;
  const elementConstructor = (name, tag, init) => {
    const f = function (...args) { const e = doc.createElement(tag); init(e, ...args); return e; };
    f.prototype = G[name].prototype;
    def(tag === "img" ? "Image" : tag === "audio" ? "Audio" : "Option", f);
  };
  elementConstructor("HTMLImageElement", "img", (e, w, h) => { if (w !== undefined) e.width = w; if (h !== undefined) e.height = h; });
  elementConstructor("HTMLAudioElement", "audio", (e, src) => { if (src !== undefined) e.src = src; });
  elementConstructor("HTMLOptionElement", "option", (e, text, value, defaultSelected, selected) => { if (text !== undefined) e.text = text; if (value !== undefined) e.value = value; if (defaultSelected) e.defaultSelected = true; if (selected) e.selected = true; });

  // ---- <video> and <audio> (HTML, 4.8.11): the state of a media element,
  // the load and resource selection algorithms, playing and seeking with
  // a clock, and their events.  $host.mediaParse reads the data (WebM, MP4,
  // Ogg, MP3, WAV) and keeps them on the element; $host.mediaShow tells
  // paint the frame to show.  No sound is played: an audio track plays
  // silently with the clock.
  // (the text tracks, below: a media element waits for those that load
  // before it has its metadata)
  const textTrackWait = { pending: () => false, wait: (e, f) => f() };
  // (the text tracks follow the clock of their media element: the media
  // element fills time, showPoster, pause and queue, the text tracks run,
  // seeking and reset; run is "time marches on", NORMAL when the position
  // moved by playing)
  const cueClock = { time: () => 0, showPoster: () => true, pause: noop, queue: (e, f) => $host.queueTask(f),
                     run: noop, seeking: noop, reset: noop };
  if (G.HTMLMediaElement) {
    const MP = G.HTMLMediaElement.prototype;
    const mediaNames = ["MEDIA_ERR_ABORTED", "MEDIA_ERR_NETWORK", "MEDIA_ERR_DECODE", "MEDIA_ERR_SRC_NOT_SUPPORTED"];
    const mediaErrors = new WeakMap();
    class MediaError {
      constructor() { illegal(); }
      get code() { return mediaErrors.get(this).code; }
      get message() { return mediaErrors.get(this).message; }
    }
    mediaNames.forEach((k, i) => {
      Object.defineProperty(MediaError, k, { value: i + 1, enumerable: true });
      Object.defineProperty(MediaError.prototype, k, { value: i + 1, enumerable: true });
    });
    def("MediaError", MediaError);
    const mediaError = (code, message) => { const m = Object.create(MediaError.prototype); mediaErrors.set(m, { code, message: message || "" }); return m; };

    const rangeLists = new WeakMap();
    class TimeRanges {
      constructor() { illegal(); }
      get length() { return rangeLists.get(this).length; }
      start(i) { return rangeAt(this, i, 0, "start"); }
      end(i) { return rangeAt(this, i, 1, "end"); }
    }
    const rangeAt = (t, i, k, name) => {
      const r = rangeLists.get(t); i = i >>> 0;
      if (i >= r.length) throw new DOMException(`Failed to execute '${name}' on 'TimeRanges': The index provided (${i}) is greater than or equal to the maximum bound (${r.length}).`, "IndexSizeError");
      return r[i][k];
    };
    def("TimeRanges", TimeRanges);
    const timeRanges = (list) => { const t = Object.create(TimeRanges.prototype); rangeLists.set(t, list); return t; };

    // canPlayType: as Chrome answers for the containers and codecs that
    // Clairn reads
    const containers = {
      "video/webm": ["vp8", "vp8.0", "vp9", "vp9.0", "vp09", "av01", "opus", "vorbis"],
      "audio/webm": ["opus", "vorbis"],
      "video/mp4": ["avc1", "avc3", "mp4a", "vp09", "av01", "opus", "flac", "mp3"],
      "audio/mp4": ["mp4a", "opus", "flac", "mp3"],
      "video/ogg": ["opus", "vorbis", "flac"], "audio/ogg": ["opus", "vorbis", "flac"],
      "application/ogg": ["opus", "vorbis", "flac"],
      "audio/wav": ["1"], "audio/wave": ["1"], "audio/x-wav": ["1"],
    };
    const probable = ["audio/mpeg", "audio/mp3", "audio/aac", "audio/flac", "audio/x-m4a"];
    const canPlay = (type) => {
      const parts = String(type).split(";");
      const mime = parts[0].trim().toLowerCase();
      let codecs = null;
      for (const p of parts.slice(1)) {
        const eq = p.indexOf("=");
        if (eq < 0) continue;
        if (p.slice(0, eq).trim().toLowerCase() === "codecs")
          codecs = p.slice(eq + 1).trim().replace(/^"|"$/g, "").split(",").map((c) => c.trim()).filter((c) => c);
      }
      if (probable.includes(mime)) return codecs && codecs.length && !codecs.every((c) => mime === "audio/mpeg" && c === "mp3") ? "" : "probably";
      const known = containers[mime];
      if (!known) return "";
      if (!codecs) return "maybe";
      return codecs.every((c) => known.some((k) => c === k || (k.length === 4 && c.startsWith(k + ".")) || (k === "mp4a" && c.startsWith("mp4a.")))) ? "probably" : "";
    };

    const states = new WeakMap();
    const S = (e) => {
      let s = states.get(e);
      if (!s) {
        s = { network: 0, ready: 0, paused: true, seeking: false, time: 0, official: null, defaultStart: 0,
              duration: NaN, error: null, volume: 1, muted: e.hasAttribute("muted"), rate: 1, defaultRate: 1,
              preservesPitch: true, autoplaying: true, showPoster: true, pending: [], tasks: [], gen: 0,
              currentSrc: "", width: 0, height: 0, hasVideo: false, hasAudio: false, sound: false, clockAt: null, clockTime: 0, timer: null,
              lastUpdate: 0, played: [], seekGen: 0, resume: null, waiting: null, ended: false };
        states.set(e, s);
      }
      return s;
    };
    const now = () => G.performance.now() / 1000;
    // a media element task: dropped when the load algorithm runs again;
    // SETTLE settles its play promises then
    const queue = (e, s, f, settle) => {
      const task = { f, settle };
      s.tasks.push(task);
      $host.queueTask(() => {
        const i = s.tasks.indexOf(task);
        if (i < 0) return;
        s.tasks.splice(i, 1);
        f();
      });
    };
    const queueEvent = (e, s, type, target) => queue(e, s, () => fire(target || e, type));
    const takePromises = (s) => s.pending.splice(0);
    const rejectAll = (list, name, message) => { for (const [, reject] of list) reject(new DOMException(message, name)); };
    const resolveAll = (list) => { for (const [resolve] of list) resolve(undefined); };
    const abortMessage = "The play() request was interrupted by a call to pause().";

    // the current playback position: the clock runs while the element is
    // potentially playing
    const position = (s) => {
      if (s.clockAt === null) return s.time;
      let t = s.clockTime + (now() - s.clockAt) * s.rate;
      if (isFinite(s.duration)) t = Math.min(t, s.duration);
      return Math.max(0, t);
    };
    const official = (s) => {
      // (stable while a script runs)
      if (s.official === null) { s.official = position(s); queueMicrotask(() => { s.official = null; }); }
      return s.official;
    };
    const potentiallyPlaying = (e, s) => !s.paused && !endedPlayback(e, s) && s.ready >= 3 && !s.seeking;
    const endedPlayback = (e, s) => s.ready >= 1 && isFinite(s.duration) && s.rate >= 0 &&
      position(s) >= s.duration && !e.hasAttribute("loop");
    // (the size of the video changes where a key frame of another size
    // starts: videoWidth and videoHeight follow, and resize fires)
    const show = (e, s) => {
      const size = $host.mediaShow(e, position(s), s.showPoster);
      if (size && s.hasVideo && s.ready >= 1 && (size[0] !== s.width || size[1] !== s.height)) {
        s.width = size[0]; s.height = size[1];
        if (e.localName === "video") queueEvent(e, s, "resize");
      }
    };
    const stopClock = (e, s) => {
      if (s.sound) { s.sound = false; $host.mediaAudioStop(e); }
      if (s.clockAt !== null) {
        s.time = position(s);
        if (s.time > s.clockTime) s.played.push([s.clockTime, s.time]);
        s.clockAt = null;
      }
      if (s.timer) { G.clearTimeout(s.timer); s.timer = null; }
    };
    // start or stop the clock as the state says
    const updateClock = (e, s) => {
      if (potentiallyPlaying(e, s) && s.rate !== 0) {
        if (s.clockAt === null) { s.clockTime = s.time; s.clockAt = now(); s.lastUpdate = now(); }
        startSound(e, s);
        if (!s.timer) schedule(e, s);
      } else stopClock(e, s);
    };
    // the sound: played while the clock runs at the normal rate; the clock
    // then follows what the output has played (tick)
    const gain = (s) => s.muted ? 0 : s.volume;
    const startSound = (e, s) => {
      if (!s.sound && s.hasAudio && s.rate === 1 && s.clockAt !== null) {
        s.sound = $host.mediaAudioStart(e, position(s), gain(s));
        s.soundTime = -1; s.soundAt = now();
      }
    };
    const schedule = (e, s) => {
      const left = isFinite(s.duration) && s.rate > 0 ? (s.duration - position(s)) / s.rate : Infinity;
      const step = Math.min(s.hasVideo ? 1 / 30 : s.sound ? 0.1 : 0.25, Math.max(left, 0));
      s.timer = G.setTimeout(() => { s.timer = null; tick(e, s); }, step * 1000);
    };
    const tick = (e, s) => {
      if (s.clockAt === null) return;
      if (s.sound) {
        // (-1: the sound has all been played, or it failed; an output that
        // plays nothing for a second is stuck: the clock goes on alone)
        const t = $host.mediaAudioPump(e);
        if (t > s.soundTime) { s.soundTime = t; s.soundAt = now(); }
        if (t >= 0 && now() - s.soundAt < 1) s.clockAt = now() - (t - s.clockTime) / s.rate;
        else { s.sound = false; $host.mediaAudioStop(e); }
      }
      show(e, s);
      const t = position(s);
      if (isFinite(s.duration) && s.rate > 0 && t >= s.duration) { reachedEnd(e, s); return; }
      cueClock.run(e, true);
      if (now() - s.lastUpdate >= 0.25) { s.lastUpdate = now(); fire(e, "timeupdate"); }
      if (s.clockAt !== null && !s.timer) schedule(e, s);
    };
    const reachedEnd = (e, s) => {
      if (e.hasAttribute("loop")) { stopClock(e, s); seek(e, s, 0); return; }
      stopClock(e, s);
      s.time = s.duration;
      cueClock.run(e, true);
      queue(e, s, () => {
        fire(e, "timeupdate");
        if (endedPlayback(e, s) && !s.paused) {
          s.paused = true;
          fire(e, "pause");
          rejectAll(takePromises(s), "AbortError", abortMessage);
        }
        fire(e, "ended");
      });
    };

    const seek = (e, s, t) => {
      if (s.ready === 0) return;
      const playing = s.clockAt !== null;
      stopClock(e, s);
      if (isFinite(s.duration)) t = Math.min(t, s.duration);
      t = Math.max(0, t);
      s.time = t;
      s.seeking = true;
      s.showPoster = false;
      // (as Chrome: the data at the new position are not there until the
      // seek ends; canplay and canplaythrough follow seeked)
      if (s.ready > 1) s.ready = 1;
      const g = ++s.seekGen;
      cueClock.seeking(e);
      show(e, s);
      queueEvent(e, s, "seeking");
      // (the seek ends in a later task than the tasks queued by the script
      // that seeked, as play's)
      queue(e, s, () => queue(e, s, () => {
        if (g !== s.seekGen) return;
        s.seeking = false;
        cueClock.run(e, false);
        fire(e, "timeupdate");
        queueEvent(e, s, "seeked");
        setReady(e, s, 4);
      }));
      if (playing) updateClock(e, s);
    };

    // the readyState goes up to NEW (4.8.11.7)
    const setReady = (e, s, ready) => {
      const old = s.ready;
      s.ready = ready;
      if (old === 0 && ready >= 1) {
        queueEvent(e, s, "loadedmetadata");
      }
      if (old <= 1 && ready >= 2 && !s.loadedData) {
        s.loadedData = true;
        queueEvent(e, s, "loadeddata");
      }
      if (old <= 2 && ready >= 3) {
        queueEvent(e, s, "canplay");
        if (!s.paused) notifyPlaying(e, s);
      }
      if (ready === 4) {
        if (s.paused && s.autoplaying && e.hasAttribute("autoplay")) {
          s.paused = false;
          s.showPoster = false;
          queueEvent(e, s, "play");
          notifyPlaying(e, s);
        }
        queueEvent(e, s, "canplaythrough");
      }
      updateClock(e, s);
    };
    const notifyPlaying = (e, s) => {
      const list = takePromises(s);
      queue(e, s, () => { fire(e, "playing"); resolveAll(list); }, () => resolveAll(list));
    };

    // the data are here: the metadata, then (all the data being here) the
    // states up to HAVE_ENOUGH_DATA
    const loaded = (e, s, info) => {
      if (textTrackWait.pending(e)) {
        const g = s.gen;
        textTrackWait.wait(e, () => { if (g === s.gen) loaded(e, s, info); });
        return;
      }
      s.duration = info[0] < 0 ? Infinity : info[0];
      s.hasVideo = !!info[3];
      s.hasAudio = !!info[4];
      s.width = info[1]; s.height = info[2];
      s.time = 0;
      queueEvent(e, s, "durationchange");
      if (s.hasVideo && s.width && s.height && e.localName === "video") queueEvent(e, s, "resize");
      setReady(e, s, 1);
      if (s.defaultStart > 0) { const t = s.defaultStart; s.defaultStart = 0; seek(e, s, t); }
      show(e, s);
      queueEvent(e, s, "progress");
      s.network = 1;
      queueEvent(e, s, "suspend");
      s.delayingLoad = false;
      setReady(e, s, 4);
    };

    // the dedicated media source failure steps
    const failed = (e, s, message) => {
      s.error = mediaError(4, message || "MEDIA_ELEMENT_ERROR: Format error");
      s.network = 3;
      s.showPoster = true;
      show(e, s);
      const list = takePromises(s);
      queue(e, s, () => {
        fire(e, "error");
        rejectAll(list, "NotSupportedError", "The element has no supported sources.");
      }, () => rejectAll(list, "NotSupportedError", "The element has no supported sources."));
    };

    // (what a service worker sees of the request: HTML's CORS settings of
    // the crossorigin attribute)
    const mediaRequestFields = (e) => {
      const c = e.getAttribute("crossorigin");
      const v = c === null ? null : c.toLowerCase();
      return [["mode", c === null ? "no-cors" : "cors"],
              ["destination", e.localName === "video" ? "video" : "audio"],
              ["credentials", c === null || v === "use-credentials" ? "include" : "same-origin"]];
    };

    // the Content-Range of a response: [first, last, complete length or
    // null], or null
    const contentRange = (r) => {
      const h = r[2].find(([name]) => asciiLower(name) === "content-range");
      const m = h && /^bytes[ \t]+(\d+)-(\d+)\/(\d+|\*)$/.exec(h[1].trim());
      return m && Number(m[2]) >= Number(m[1]) ? [Number(m[1]), Number(m[2]), m[3] === "*" ? null : Number(m[3])] : null;
    };
    const originOf = (url) => { try { return new G.URL(url).origin; } catch (x) { return ""; } };
    // (HTML, verify a media response: the responses of the ranges of one
    // resource may not mix opaque and other responses, nor opaque ones of
    // other origins)
    const sameSource = (first, r) => (first[5] === "opaque") === (r[5] === "opaque") &&
      (r[5] !== "opaque" || originOf(first[4]) === originOf(r[4]));
    // fetch URL; DONE gets the info of mediaParse, or null when the data
    // do not come or are not media.  A server that answers with 206 and a
    // part of the resource is asked for the rest, range after range.
    const fetchMedia = (e, s, url, done) => {
      const g = s.gen;
      // (the data come in a later task than loadstart)
      const go = () => queue(e, s, () => {
        s.resume = null;
        const fields = mediaRequestFields(e);
        const parts = [];
        let first = null, size = 0, rounds = 0;
        const parse = (bytes) => done($host.mediaParse(e, bytes, first[5] === "opaque"));
        const request = (from) => $host.fetch(url, "GET", from ? [["Range", `bytes=${from}-`]] : [], null, false, (r) => {
          if (g !== s.gen) return;
          const ok = r && (r[0] === 0 || (r[0] >= 200 && r[0] < 300)) && (!first || sameSource(first, r));
          if (!ok) { done(null); return; }
          if (!first) first = r;
          if (r[0] !== 206) { if (from) done(null); else parse(r[3]); return; }
          const range = contentRange(r);
          const bytes = r[3];
          if (!range || range[0] !== size) { done(null); return; }
          parts.push(bytes);
          size += bytes.length;
          // (the complete length "*": until a range comes empty)
          if (range[2] !== null ? size < range[2] : bytes.length > 0) {
            if (++rounds > 4096) done(null);
            else request(size);
            return;
          }
          const all = new Uint8Array(size);
          let at = 0;
          for (const p of parts) { all.set(p, at); at += p.length; }
          parse(all);
        }, fields);
        request(0);
      });
      if (e.getAttribute("preload") !== null && e.getAttribute("preload").toLowerCase() === "none" &&
          !e.hasAttribute("autoplay")) {
        // (preload=none: no data until it is played)
        s.network = 1;
        queueEvent(e, s, "suspend");
        s.resume = () => { s.network = 2; go(); };
        return;
      }
      go();
    };

    const selectResource = (e, s) => {
      s.network = 3;
      s.showPoster = true;
      s.delayingLoad = true;
      const g = s.gen;
      queueMicrotask(() => {
        if (g !== s.gen) return;
        const sources = [...e.children].filter((c) => c.localName === "source" && c.namespaceURI === e.namespaceURI);
        let mode;
        if (e.hasAttribute("src")) mode = "attribute";
        else if (sources.length) mode = "children";
        else { s.network = 0; s.delayingLoad = false; return; }
        s.network = 2;
        queueEvent(e, s, "loadstart");
        if (mode === "attribute") {
          const src = e.getAttribute("src");
          if (src === "") { failed(e, s, "MEDIA_ELEMENT_ERROR: Empty src attribute"); return; }
          let url;
          try { url = new URL(src, document.baseURI).href; } catch (x) { failed(e, s); return; }
          s.currentSrc = url;
          fetchMedia(e, s, url, (info) => { if (info) loaded(e, s, info); else failed(e, s); });
          return;
        }
        // the <source> children, one after the other
        const tried = new Set();
        const next = () => {
          if (g !== s.gen) return;
          const source = [...e.children].find((c) => c.localName === "source" && c.namespaceURI === e.namespaceURI && !tried.has(c));
          if (!source) {
            // waiting for another <source>
            s.network = 3;
            s.showPoster = true;
            s.delayingLoad = false;
            s.waiting = next;
            return;
          }
          tried.add(source);
          const sourceFailed = () => { queueEvent(e, s, "error", source); next(); };
          const src = source.getAttribute("src");
          if (src === null || src === "") { sourceFailed(); return; }
          let url;
          try { url = new URL(src, document.baseURI).href; } catch (x) { sourceFailed(); return; }
          const type = source.getAttribute("type");
          if (type !== null && type !== "" && canPlay(type) === "") { sourceFailed(); return; }
          s.currentSrc = url;
          fetchMedia(e, s, url, (info) => { if (info) loaded(e, s, info); else { s.currentSrc = ""; sourceFailed(); } });
        };
        next();
      });
    };

    // the media element load algorithm
    const load = (e, s) => {
      s.gen++;
      s.waiting = null; s.resume = null;
      // the tasks of the element go; their play promises settle now
      for (const t of s.tasks.splice(0)) if (t.settle) t.settle();
      if (s.network === 2 || s.network === 1) queueEvent(e, s, "abort");
      if (s.network !== 0) {
        queueEvent(e, s, "emptied");
        $host.mediaForget(e);
        s.network = 0;
        s.ready = 0;
        s.loadedData = false;
        if (!s.paused) { s.paused = true; rejectAll(takePromises(s), "AbortError", "The play() request was interrupted by a new load request."); }
        stopClock(e, s);
        s.seeking = false; s.seekGen++;
        const was = s.time;
        s.time = 0; s.played = [];
        cueClock.reset(e);
        if (was !== 0) queueEvent(e, s, "timeupdate");
        s.duration = NaN; s.width = 0; s.height = 0; s.hasVideo = false; s.hasAudio = false;
        s.currentSrc = "";
      }
      s.rate = s.defaultRate;
      s.error = null;
      s.autoplaying = true;
      selectResource(e, s);
    };

    const internalPlay = (e, s) => {
      if (s.network === 0) selectResource(e, s);
      if (s.resume) s.resume();
      if (endedPlayback(e, s)) seek(e, s, 0);
      if (s.paused) {
        s.paused = false;
        if (s.showPoster) { s.showPoster = false; show(e, s); }
        queueEvent(e, s, "play");
        if (s.ready <= 2) queueEvent(e, s, "waiting");
        else notifyPlaying(e, s);
      } else if (s.ready >= 3) {
        const list = takePromises(s);
        queue(e, s, () => resolveAll(list), () => resolveAll(list));
      }
      s.autoplaying = false;
      updateClock(e, s);
    };
    const internalPause = (e, s) => {
      s.autoplaying = false;
      if (!s.paused) {
        s.paused = true;
        stopClock(e, s);
        cueClock.run(e, true);
        show(e, s);
        const list = takePromises(s);
        queue(e, s, () => {
          fire(e, "timeupdate");
          fire(e, "pause");
          rejectAll(list, "AbortError", abortMessage);
        }, () => rejectAll(list, "AbortError", abortMessage));
      }
    };

    cueClock.time = (e) => position(S(e));
    cueClock.showPoster = (e) => S(e).showPoster;
    cueClock.pause = (e) => internalPause(e, S(e));
    cueClock.queue = (e, f) => queue(e, S(e), f);

    const finiteNumber = (v, what) => {
      v = Number(v);
      if (!isFinite(v)) throw new TypeError(`Failed to set the '${what}' property on 'HTMLMediaElement': The provided double value is non-finite.`);
      return v;
    };
    const checkRate = (v, what) => {
      v = finiteNumber(v, what);
      if (v !== 0 && (v < 0.0625 || v > 16))
        throw new DOMException(`Failed to set the '${what}' property on 'HTMLMediaElement': The provided playback rate (${v}) is not in the supported playback range.`, "NotSupportedError");
      return v;
    };
    const accessors = (proto, table) => {
      for (const name in table) {
        const [get, set] = table[name];
        Object.defineProperty(proto, name, {
          get: Object.defineProperty(function () { return get(this, S(this)); }, "name", { value: "get " + name }),
          set: set ? Object.defineProperty(function (v) { set(this, S(this), v); }, "name", { value: "set " + name }) : undefined,
          enumerable: true, configurable: true,
        });
      }
    };
    const merged = (list) => {
      const sorted = list.filter(([a, b]) => b > a).sort((x, y) => x[0] - y[0]);
      const out = [];
      for (const [a, b] of sorted) {
        if (out.length && a <= out[out.length - 1][1]) out[out.length - 1][1] = Math.max(out[out.length - 1][1], b);
        else out.push([a, b]);
      }
      return out;
    };
    accessors(MP, {
      error: [(e, s) => s.error],
      currentSrc: [(e, s) => s.currentSrc],
      networkState: [(e, s) => s.network],
      readyState: [(e, s) => s.ready],
      seeking: [(e, s) => s.seeking],
      paused: [(e, s) => s.paused],
      ended: [(e, s) => endedPlayback(e, s) && s.rate >= 0],
      duration: [(e, s) => s.duration],
      currentTime: [(e, s) => s.ready === 0 ? s.defaultStart : official(s),
                    (e, s, v) => {
                      v = finiteNumber(v, "currentTime");
                      if (s.ready === 0) { s.defaultStart = v; return; }
                      if (s.resume) s.resume();
                      seek(e, s, v);
                    }],
      volume: [(e, s) => s.volume, (e, s, v) => {
        v = finiteNumber(v, "volume");
        if (v < 0 || v > 1) throw new DOMException(`Failed to set the 'volume' property on 'HTMLMediaElement': The volume provided (${v}) is outside the range [0, 1].`, "IndexSizeError");
        if (v !== s.volume) { s.volume = v; queueEvent(e, s, "volumechange"); if (s.sound) $host.mediaAudioGain(e, gain(s)); }
      }],
      muted: [(e, s) => s.muted, (e, s, v) => { v = !!v; if (v !== s.muted) { s.muted = v; queueEvent(e, s, "volumechange"); if (s.sound) $host.mediaAudioGain(e, gain(s)); } }],
      playbackRate: [(e, s) => s.rate, (e, s, v) => {
        v = checkRate(v, "playbackRate");
        if (v !== s.rate) { stopClock(e, s); s.rate = v; queueEvent(e, s, "ratechange"); updateClock(e, s); }
      }],
      defaultPlaybackRate: [(e, s) => s.defaultRate, (e, s, v) => {
        v = checkRate(v, "defaultPlaybackRate");
        if (v !== s.defaultRate) { s.defaultRate = v; queueEvent(e, s, "ratechange"); }
      }],
      preservesPitch: [(e, s) => s.preservesPitch, (e, s, v) => { s.preservesPitch = !!v; }],
      // (an enumerated attribute: Chrome's default is auto)
      preload: [(e) => {
        const v = (e.getAttribute("preload") || "auto").toLowerCase();
        return v === "none" || v === "metadata" ? v : "auto";
      }, (e, s, v) => e.setAttribute("preload", v)],
      buffered: [(e, s) => timeRanges(s.ready >= 1 && isFinite(s.duration) ? [[0, s.duration]] : [])],
      seekable: [(e, s) => timeRanges(s.ready >= 1 ? [[0, s.duration]] : [])],
      played: [(e, s) => {
        const list = s.played.slice();
        if (s.clockAt !== null) list.push([s.clockTime, position(s)]);
        return timeRanges(merged(list));
      }],
    });
    const methods = (proto, table) => {
      for (const name in table)
        Object.defineProperty(proto, name, { value: Object.defineProperty(table[name], "name", { value: name }), writable: true, enumerable: true, configurable: true });
    };
    methods(MP, {
      load() { load(this, S(this)); },
      play() {
        const e = this, s = S(e);
        if (s.error && s.error.code === 4)
          return Promise.reject(new DOMException("The element has no supported sources.", "NotSupportedError"));
        const p = new Promise((resolve, reject) => s.pending.push([resolve, reject]));
        internalPlay(e, s);
        return p;
      },
      pause() { const s = S(this); if (s.network === 0) selectResource(this, s); internalPause(this, s); },
      canPlayType(type) {
        if (arguments.length < 1) throw new TypeError("Failed to execute 'canPlayType' on 'HTMLMediaElement': 1 argument required, but only 0 present.");
        return canPlay(type);
      },
      fastSeek(time) {
        const s = S(this);
        const t = Number(time);
        if (!isFinite(t)) throw new TypeError("Failed to execute 'fastSeek' on 'HTMLMediaElement': The provided double value is non-finite.");
        if (s.ready === 0) s.defaultStart = t; else seek(this, s, t);
      },
      getStartDate() { return new Date(NaN); },
    });
    if (G.HTMLVideoElement)
      accessors(G.HTMLVideoElement.prototype, {
        videoWidth: [(e, s) => s.ready >= 1 ? s.width : 0],
        videoHeight: [(e, s) => s.ready >= 1 ? s.height : 0],
      });

    // from the DOM (src/script/node.lisp)
    helpers.mediaSrcChanged = (e) => load(e, S(e));
    helpers.mediaConnected = (e) => {
      // (an element of the parser, its src attribute there from the start)
      const s = S(e);
      if (s.network === 0 && s.gen === 0 && e.hasAttribute("src")) load(e, s);
    };
    helpers.mediaSourceInserted = (e) => {
      const s = S(e);
      if (s.network === 0 && !e.hasAttribute("src")) selectResource(e, s);
      else if (s.waiting) { const next = s.waiting; s.waiting = null; s.network = 2; s.delayingLoad = true; next(); }
    };
    helpers.mediaRemoved = (e) => {
      queueMicrotask(() => { if (!e.isConnected) internalPause(e, S(e)); });
    };
  }

  // ---- text tracks (HTML, 4.8.11.11): TextTrack, the lists of tracks and
  // cues, VTTCue, and the <track> element, whose WebVTT file is fetched
  // (through the service worker) once its track's mode is not disabled
  if (G.HTMLMediaElement && G.HTMLTrackElement) {
    const kinds = ["subtitles", "captions", "descriptions", "chapters", "metadata"];
    const modes = ["disabled", "hidden", "showing"];
    const isMedia = (n) => !!n && n.namespaceURI === "http://www.w3.org/1999/xhtml" && (n.localName === "video" || n.localName === "audio");
    const trackData = new WeakMap();
    const cueData = new WeakMap();
    // (the indexed properties of a list follow its items)
    const listSizes = new WeakMap();
    const syncIndexes = (list, items) => {
      const old = listSizes.get(list) || 0;
      for (let i = items.length; i < old; i++) delete list[i];
      items.forEach((v, i) => Object.defineProperty(list, i, { value: v, enumerable: true, configurable: true }));
      listSizes.set(list, items.length);
    };

    const cueListTracks = new WeakMap();
    class TextTrackCueList {
      constructor() { illegal(); }
      get length() { const items = cueListTracks.get(this)(); syncIndexes(this, items); return items.length; }
      getCueById(id) { id = String(id); return cueListTracks.get(this)().find((c) => c.id === id && id !== "") || null; }
    }
    TextTrackCueList.prototype[Symbol.iterator] = Array.prototype.values;
    def("TextTrackCueList", TextTrackCueList);
    const cueList = (items) => {
      const l = Object.create(TextTrackCueList.prototype);
      cueListTracks.set(l, items);
      syncIndexes(l, items());
      return l;
    };

    // (the objects that scripts may not construct are made with this)
    const token = {};
    class TextTrackCue extends EventTarget {
      constructor(t) { if (t !== token) illegal(); super(); }
    }
    for (const [name, check] of [["id", String], ["startTime", Number], ["endTime", Number], ["pauseOnExit", Boolean]])
      Object.defineProperty(TextTrackCue.prototype, name, {
        get() { return cueData.get(this)[name]; },
        set(v) {
          v = check(v);
          if (check === Number && !isFinite(v)) throw new TypeError(`Failed to set the '${name}' property on 'TextTrackCue': The provided double value is non-finite.`);
          const d = cueData.get(this);
          d[name] = v;
          if (check === Number && d.track) { sortCues(trackData.get(d.track)); cuesChanged(d.track); }
        },
        enumerable: true, configurable: true,
      });
    Object.defineProperty(TextTrackCue.prototype, "track", { get() { return cueData.get(this).track || null; }, enumerable: true, configurable: true });
    handlers(TextTrackCue, ["enter", "exit"]);
    def("TextTrackCue", TextTrackCue);

    // VTTRegion (WebVTT, 7.2)
    const regionData = new WeakMap();
    class VTTRegion {
      constructor() {
        regionData.set(this, { id: "", width: 100, lines: 3, regionAnchorX: 0, regionAnchorY: 100,
                               viewportAnchorX: 0, viewportAnchorY: 100, scroll: "" });
      }
      get id() { return regionData.get(this).id; }
      set id(v) { regionData.get(this).id = String(v); }
      get lines() { return regionData.get(this).lines; }
      set lines(v) { v = Number(v); regionData.get(this).lines = isFinite(v) ? Math.trunc(v) >>> 0 : 0; }
      get scroll() { return regionData.get(this).scroll; }
      set scroll(v) { v = String(v); if (v === "" || v === "up") regionData.get(this).scroll = v; }
    }
    for (const name of ["width", "regionAnchorX", "regionAnchorY", "viewportAnchorX", "viewportAnchorY"])
      Object.defineProperty(VTTRegion.prototype, name, {
        get() { return regionData.get(this)[name]; },
        set(v) {
          v = Number(v);
          if (!isFinite(v)) throw new TypeError(`Failed to set the '${name}' property on 'VTTRegion': The provided double value is non-finite.`);
          if (v < 0 || v > 100) throw new DOMException(`Failed to set the '${name}' property on 'VTTRegion': The value provided (${v}) is outside the range [0, 100].`, "IndexSizeError");
          regionData.get(this)[name] = v;
        },
        enumerable: true, configurable: true,
      });
    def("VTTRegion", VTTRegion);

    const alignments = { vertical: ["", "rl", "lr"], lineAlign: ["start", "center", "end"],
                         positionAlign: ["line-left", "center", "line-right", "auto"],
                         align: ["start", "center", "end", "left", "right"] };
    const cueFields = (start, end, text) => ({
      id: "", startTime: start, endTime: end, pauseOnExit: false, track: null, order: 0,
      vertical: "", snapToLines: true, line: "auto", lineAlign: "start", position: "auto",
      positionAlign: "auto", size: 100, align: "center", text: String(text), region: null, active: false });
    class VTTCue extends TextTrackCue {
      constructor(startTime, endTime, text) {
        if (arguments.length < 3) throw new TypeError(`Failed to construct 'VTTCue': 3 arguments required, but only ${arguments.length} present.`);
        const s = Number(startTime), e = Number(endTime);
        if (!isFinite(s) || !isFinite(e)) throw new TypeError("Failed to construct 'VTTCue': The provided double value is non-finite.");
        super(token);
        cueData.set(this, cueFields(s, e, text));
      }
      get text() { return cueData.get(this).text; }
      set text(v) { cueData.get(this).text = String(v); }
      get snapToLines() { return cueData.get(this).snapToLines; }
      set snapToLines(v) { cueData.get(this).snapToLines = !!v; }
      get line() { return cueData.get(this).line; }
      set line(v) {
        if (v !== "auto") { v = Number(v); if (!isFinite(v)) throw new TypeError("Failed to set the 'line' property on 'VTTCue': The provided double value is non-finite."); }
        cueData.get(this).line = v;
      }
      get position() { return cueData.get(this).position; }
      set position(v) {
        if (v !== "auto") {
          v = Number(v);
          if (!(v >= 0 && v <= 100)) throw new DOMException(`Failed to set the 'position' property on 'VTTCue': The value provided (${v}) is outside the range [0, 100].`, "IndexSizeError");
        }
        cueData.get(this).position = v;
      }
      get size() { return cueData.get(this).size; }
      set size(v) {
        v = Number(v);
        if (!(v >= 0 && v <= 100)) throw new DOMException(`Failed to set the 'size' property on 'VTTCue': The value provided (${v}) is outside the range [0, 100].`, "IndexSizeError");
        cueData.get(this).size = v;
      }
      get region() { return cueData.get(this).region; }
      set region(v) {
        if (v !== null && v !== undefined && !(v instanceof VTTRegion)) throw new TypeError("Failed to set the 'region' property on 'VTTCue': The provided value is not of type 'VTTRegion'.");
        cueData.get(this).region = v || null;
      }
      getCueAsHTML() { return cueFragment(cueData.get(this).text, document); }
    }
    // the WebVTT cue text: its tokens (WebVTT, 6.4: strings, start tags
    // with their classes and annotation, end tags, timestamps), then the
    // DOM of getCueAsHTML() (6.5)
    const decodeRefs = (doc, text) => {
      if (!text.includes("&")) return text;
      const t = doc.createElement("textarea");
      t.innerHTML = text;
      return t.value;
    };
    const cueTokens = (text) => {
      const tokens = [], n = text.length, ws = /[ \t\n\f\r]/;
      let i = 0;
      while (i < n) {
        if (text[i] !== "<") {
          const j = text.indexOf("<", i);
          tokens.push({ type: "string", value: text.slice(i, j < 0 ? n : j) });
          i = j < 0 ? n : j;
          continue;
        }
        i++;
        const c = text[i];
        if (c === "/") {
          const j = text.indexOf(">", i);
          tokens.push({ type: "end", name: text.slice(i + 1, j < 0 ? n : j) });
          i = j < 0 ? n : j + 1;
        } else if (c !== undefined && c >= "0" && c <= "9") {
          const j = text.indexOf(">", i);
          tokens.push({ type: "timestamp", value: text.slice(i, j < 0 ? n : j) });
          i = j < 0 ? n : j + 1;
        } else {
          // (the name, then .classes, then the annotation after a space)
          let name = "", classes = [], annotation = "", state = "name", buffer = "";
          for (; i < n && text[i] !== ">"; i++) {
            const ch = text[i];
            if (state === "annotation") annotation += ch;
            else if (ws.test(ch)) { if (state === "class") classes.push(buffer); state = "annotation"; }
            else if (ch === ".") { if (state === "class") classes.push(buffer); state = "class"; buffer = ""; }
            else if (state === "class") buffer += ch;
            else name += ch;
          }
          if (state === "class") classes.push(buffer);
          i++;
          tokens.push({ type: "start", name, classes: classes.filter((x) => x !== ""),
                        annotation: annotation.replace(/[ \t\n\f\r]+/g, " ").trim() });
        }
      }
      return tokens;
    };
    const cueTags = { c: "span", i: "i", b: "b", u: "u", ruby: "ruby", rt: "rt", v: "span", lang: "span" };
    // (MATCH: a tree for ::cue() selectors instead, under ROOT: the
    // elements by their WebVTT names, a voice in a voice attribute)
    const cueFragment = (text, doc, root) => {
      const f = root || doc.createDocumentFragment();
      const stack = [[null, f]];
      const top = () => stack[stack.length - 1];
      for (const tok of cueTokens(text)) {
        if (tok.type === "string") top()[1].appendChild(doc.createTextNode(decodeRefs(doc, tok.value)));
        else if (tok.type === "start") {
          if (!Object.prototype.hasOwnProperty.call(cueTags, tok.name) || (tok.name === "rt" && top()[0] !== "ruby")) continue;
          const e = doc.createElementNS("http://www.w3.org/1999/xhtml", root ? tok.name : cueTags[tok.name]);
          if (tok.classes.length) e.setAttribute("class", tok.classes.join(" "));
          if (tok.name === "v") e.setAttribute(root ? "voice" : "title", decodeRefs(doc, tok.annotation));
          if (tok.name === "lang") e.setAttribute("lang", decodeRefs(doc, tok.annotation));
          top()[1].appendChild(e);
          stack.push([tok.name, e]);
        } else if (tok.type === "end") {
          if (stack.length > 1 && top()[0] === tok.name) stack.pop();
          else if (tok.name === "ruby" && top()[0] === "rt" && stack.length > 2) { stack.pop(); stack.pop(); }
        } else {
          const t = timestamp(tok.value);
          if (t !== null && !root) top()[1].appendChild(doc.createProcessingInstruction("timestamp", tok.value));
        }
      }
      // (as Chrome: the fragment of an empty cue holds an empty Text)
      if (text === "" && !root) f.appendChild(doc.createTextNode(""));
      return f;
    };

    for (const name in alignments)
      Object.defineProperty(VTTCue.prototype, name, {
        get() { return cueData.get(this)[name]; },
        set(v) { v = String(v); if (alignments[name].includes(v)) cueData.get(this)[name] = v; },
        enumerable: true, configurable: true,
      });
    def("VTTCue", VTTCue);
    const newCue = (start, end, text) => new VTTCue(start, end, text);

    // the cues in their order: by start time, then by end time the later
    // first, then in the order they were added
    let added = 0;
    const sortCues = (d) => {
      d.cues.sort((a, b) => {
        const x = cueData.get(a), y = cueData.get(b);
        return x.startTime - y.startTime || y.endTime - x.endTime || x.order - y.order;
      });
      syncIndexes(d.cueList, d.cues);
    };
    const addCue = (track, cue) => {
      const d = trackData.get(track), c = cueData.get(cue);
      if (c.track) {
        const old = trackData.get(c.track).cues, i = old.indexOf(cue);
        if (i >= 0) { old.splice(i, 1); syncIndexes(trackData.get(c.track).cueList, old); }
      }
      c.track = track; c.order = ++added;
      d.cues.push(cue);
      sortCues(d);
      cuesChanged(track);
    };

    class TextTrack extends EventTarget {
      constructor(t) { if (t !== token) illegal(); super(); }
      get kind() { return trackData.get(this).kind(); }
      get label() { return trackData.get(this).label(); }
      get language() { return trackData.get(this).language(); }
      get id() { return trackData.get(this).id(); }
      get inBandMetadataTrackDispatchType() { return ""; }
      get mode() { return trackData.get(this).mode; }
      set mode(v) {
        v = String(v);
        if (!modes.includes(v)) return;
        const d = trackData.get(this);
        if (d.mode === v) return;
        d.mode = v;
        const media = d.media();
        if (v === "disabled") for (const c of d.cues) cueData.get(c).active = false;
        if (media) { const list = media.textTracks; $host.queueTask(() => fire(list, "change")); }
        cuesChanged(this);
        if (d.element && v !== "disabled") startProcessing(d.element);
      }
      get cues() { const d = trackData.get(this); return d.mode === "disabled" ? null : d.cueList; }
      // (the cues that were active when time marches on last ran)
      get activeCues() {
        const d = trackData.get(this);
        if (d.mode === "disabled") return null;
        if (!d.activeList) d.activeList = cueList(() => d.cues.filter((c) => cueData.get(c).active));
        else syncIndexes(d.activeList, d.cues.filter((c) => cueData.get(c).active));
        return d.activeList;
      }
      addCue(cue) {
        if (!(cue instanceof TextTrackCue)) throw new TypeError("Failed to execute 'addCue' on 'TextTrack': parameter 1 is not of type 'TextTrackCue'.");
        addCue(this, cue);
      }
      removeCue(cue) {
        if (!(cue instanceof TextTrackCue)) throw new TypeError("Failed to execute 'removeCue' on 'TextTrack': parameter 1 is not of type 'TextTrackCue'.");
        const d = trackData.get(this), i = d.cues.indexOf(cue);
        if (i < 0) throw new DOMException("Failed to execute 'removeCue' on 'TextTrack': The specified cue is not listed in the TextTrack's list of cues.", "NotFoundError");
        d.cues.splice(i, 1);
        syncIndexes(d.cueList, d.cues);
        cueData.get(cue).track = null;
        cueData.get(cue).active = false;
        cuesChanged(this);
      }
    }
    handlers(TextTrack, ["cuechange"]);
    def("TextTrack", TextTrack);
    const newTrack = (fields) => {
      const t = new TextTrack(token);
      const d = Object.assign({ cues: [], mode: "disabled", element: null, media: () => null }, fields);
      d.cueList = cueList(() => d.cues);
      trackData.set(t, d);
      return t;
    };

    const listMedia = new WeakMap();
    class TextTrackList extends EventTarget {
      constructor(t) { if (t !== token) illegal(); super(); }
      get length() { const items = tracksOf(listMedia.get(this)); syncIndexes(this, items); return items.length; }
      getTrackById(id) { id = String(id); return tracksOf(listMedia.get(this)).find((t) => t.id === id) || null; }
    }
    TextTrackList.prototype[Symbol.iterator] = Array.prototype.values;
    handlers(TextTrackList, ["change", "addtrack", "removetrack"]);
    def("TextTrackList", TextTrackList);
    const mediaTracks = new WeakMap();
    const mediaTrackState = (media) => {
      let m = mediaTracks.get(media);
      if (!m) {
        const list = new TextTrackList(token);
        listMedia.set(list, media);
        m = { list, added: [] };
        mediaTracks.set(media, m);
      }
      return m;
    };
    // the media element's list of text tracks: those of its <track>
    // children, then those of addTextTrack()
    const tracksOf = (media) =>
      [...media.children].filter((c) => c instanceof G.HTMLTrackElement).map((c) => c.track)
        .concat(mediaTrackState(media).added);
    const syncList = (media) => syncIndexes(mediaTrackState(media).list, tracksOf(media));
    Object.defineProperty(G.HTMLMediaElement.prototype, "textTracks", {
      get: Object.defineProperty(function () { const l = mediaTrackState(this).list; syncList(this); return l; }, "name", { value: "get textTracks" }),
      enumerable: true, configurable: true,
    });
    if (!G.TrackEvent) {
      const trackOfEvent = new WeakMap();
      class TrackEvent extends Event {
        constructor(type, init) {
          if (arguments.length < 1) throw new TypeError("Failed to construct 'TrackEvent': 1 argument required, but only 0 present.");
          super(type, init);
          trackOfEvent.set(this, init && init.track !== undefined ? init.track : null);
        }
        get track() { return trackOfEvent.get(this); }
      }
      def("TrackEvent", TrackEvent);
    }
    Object.defineProperty(G.HTMLMediaElement.prototype, "addTextTrack", {
      value: function addTextTrack(kind, label = "", language = "") {
        if (arguments.length < 1) throw new TypeError("Failed to execute 'addTextTrack' on 'HTMLMediaElement': 1 argument required, but only 0 present.");
        kind = String(kind);
        if (!kinds.includes(kind)) throw new TypeError(`Failed to execute 'addTextTrack' on 'HTMLMediaElement': The provided value '${kind}' is not a valid enum value of type TextTrackKind.`);
        label = String(label); language = String(language);
        const media = this;
        const t = newTrack({ kind: () => kind, label: () => label, language: () => language, id: () => "",
                             mode: "hidden", readiness: 2, media: () => media });
        const m = mediaTrackState(media);
        m.added.push(t);
        syncList(media);
        $host.queueTask(() => fire(m.list, "addtrack", { track: t }, G.TrackEvent));
        return t;
      },
      writable: true, enumerable: true, configurable: true,
    });

    // ---- time marches on (4.8.11.8): the cues of the hidden and showing
    // tracks that the current playback position is in are active; enter and
    // exit fire as they change (and for the cues that normal playback went
    // past), then cuechange at their tracks
    const clocks = new WeakMap();
    const clockOf = (media) => {
      let c = clocks.get(media);
      if (!c) clocks.set(media, (c = { last: null, seeked: false, pending: false, running: false }));
      return c;
    };
    cueClock.seeking = (media) => { clockOf(media).seeked = true; };
    cueClock.reset = (media) => {
      const c = clockOf(media);
      c.last = null; c.seeked = false;
      for (const t of tracksOf(media)) for (const cue of trackData.get(t).cues) cueData.get(cue).active = false;
      cueRendering(media);
    };
    cueClock.run = (media, normal) => {
      const c = clockOf(media);
      if (c.running) return;
      const now = cueClock.time(media);
      normal = normal && !c.seeked && c.last !== null && c.last <= now;
      const last = c.last;
      c.last = now; c.seeked = false;
      const tracks = tracksOf(media);
      const current = [], other = [], missed = [];
      tracks.forEach((t, ti) => {
        const d = trackData.get(t);
        if (d.mode === "disabled") return;
        d.cues.forEach((cue, ci) => {
          // (as Chrome, a cue that ends before it starts ends where it
          // starts)
          const x = cueData.get(cue), end = Math.max(x.startTime, x.endTime);
          const item = { cue, x, track: t, ti, ci, end };
          if (x.startTime <= now && now < end) current.push(item);
          else {
            other.push(item);
            if (normal && x.startTime >= last && end <= now) missed.push(item);
          }
        });
      });
      if (current.every((i) => i.x.active) && other.every((i) => !i.x.active) && !missed.length) return;
      c.running = true;
      try {
        if (normal && other.some((i) => i.x.pauseOnExit && (i.x.active || missed.includes(i)))) cueClock.pause(media);
      } finally { c.running = false; }
      const events = [];
      for (const i of missed) events.push([i.x.startTime, i, "enter"], [i.end, i, "exit"]);
      for (const i of other) if (i.x.active) events.push([i.end, i, "exit"]);
      for (const i of current) if (!i.x.active) events.push([i.x.startTime, i, "enter"]);
      events.sort((a, b) => a[0] - b[0] || a[1].ti - b[1].ti || a[1].ci - b[1].ci ||
                            (a[2] === b[2] ? 0 : a[2] === "enter" ? -1 : 1));
      for (const [, i, type] of events) cueClock.queue(media, () => fire(i.cue, type));
      const affected = [...new Set(events.map((v) => v[1].ti))].sort((a, b) => a - b).map((ti) => tracks[ti]);
      for (const t of affected)
        cueClock.queue(media, () => {
          fire(t, "cuechange");
          const e = trackData.get(t).element;
          if (e) fire(e, "cuechange");
        });
      for (const i of current) i.x.active = true;
      for (const i of other) i.x.active = false;
      cueRendering(media);
    };
    // (a cue added or removed, its times changed, the mode of its track
    // changed: time marches on in a task, unless the poster is shown)
    const cuesChanged = (t) => {
      const media = trackData.get(t).media();
      if (!media) return;
      const c = clockOf(media);
      if (c.pending) return;
      c.pending = true;
      $host.queueTask(() => {
        c.pending = false;
        if (!cueClock.showPoster(media)) cueClock.run(media, false);
        cueRendering(media);
      });
    };
    // the ::cue rules of the document's style sheets and of the STYLE
    // blocks of the track (whose selectors have no element before ::cue):
    // each [the selector of the cue's nodes or null for the cue, its style]
    const splitSelectors = (text) => {
      const out = [];
      let depth = 0, start = 0;
      for (let i = 0; i < text.length; i++) {
        const c = text[i];
        if (c === "(" || c === "[") depth++;
        else if (c === ")" || c === "]") depth--;
        else if (c === "," && depth === 0) { out.push(text.slice(start, i).trim()); start = i + 1; }
      }
      out.push(text.slice(start).trim());
      return out;
    };
    const cueRulesOf = (list, media, own, out) => {
      for (const r of Array.from(list)) {
        if (r.type !== 1) continue;
        for (const sel of splitSelectors(r.selectorText)) {
          const m = /^(.*?)::cue(?:\((.*)\))?$/.exec(sel);
          if (!m || (own && m[1] !== "")) continue;
          try { if (m[1] !== "" && !media.matches(m[1])) continue; } catch (x) { continue; }
          out.push([m[2] === undefined ? null : m[2], r.style]);
        }
      }
    };
    const styleSheetsOf = new WeakMap();
    const cueRules = (media, d) => {
      const out = [];
      for (const sheet of Array.from(media.ownerDocument.styleSheets || [])) {
        let rules = null;
        try { rules = sheet.cssRules; } catch (x) { rules = null; }
        if (rules) cueRulesOf(rules, media, false, out);
      }
      if (d.styles && d.styles.length) {
        let sheets = styleSheetsOf.get(d.styles);
        if (!sheets) {
          sheets = d.styles.map((text) => {
            const s = new G.CSSStyleSheet();
            try { s.replaceSync(text); } catch (x) { /* (no rules) */ }
            return s;
          });
          styleSheetsOf.set(d.styles, sheets);
        }
        for (const s of sheets) cueRulesOf(s.cssRules, media, true, out);
      }
      return out;
    };
    // the text of a cue as runs of one style each: [text, color, background,
    // bold, italic, underline, the annotation of a ruby (whose base is the
    // text)], as WebVTT's rendering (b, i and u as in HTML) and the ::cue
    // rules say
    const cueRuns = (media, x, rules) => {
      const doc = media.ownerDocument;
      const root = doc.createElementNS("http://www.w3.org/1999/xhtml", "cue");
      if (x.id !== "") root.setAttribute("id", x.id);
      cueFragment(x.text, doc, root);
      const runs = [];
      const styled = (node, up) => {
        const s = Object.assign({}, up);
        const name = node === root ? "" : node.localName;
        if (name === "b") s.bold = 1;
        else if (name === "i") s.italic = 1;
        else if (name === "u") s.underline = 1;
        for (const [sel, style] of rules) {
          let hit = false;
          try { hit = sel === null ? node === root : node.matches(sel); } catch (e) { hit = false; }
          if (!hit) continue;
          const v = (p) => style.getPropertyValue(p);
          if (v("color")) s.color = v("color");
          if (v("background-color")) s.background = v("background-color");
          const w = v("font-weight");
          if (w === "bold" || w === "bolder" || Number(w) >= 600) s.bold = 1;
          else if (w === "normal" || w === "lighter" || Number(w) > 0) s.bold = 0;
          if (v("font-style")) s.italic = v("font-style") === "normal" ? 0 : 1;
          if (/underline/.test(v("text-decoration-line") || v("text-decoration"))) s.underline = 1;
        }
        return s;
      };
      const run = (s, text, ruby) => runs.push([text, s.color, s.background, s.bold, s.italic, s.underline, ruby]);
      // (in document order with a stack of [node, its parent's style]:
      // the markup may nest deeply)
      const stack = [[root, { color: "rgb(255, 255, 255)", background: "rgba(0, 0, 0, 0.8)", bold: 0, italic: 0, underline: 0 }]];
      while (stack.length) {
        const [node, up] = stack.pop();
        if (node.nodeType === 3) { run(up, node.data, ""); continue; }
        if (node.nodeType !== 1) continue;
        const s = styled(node, up);
        if (node !== root && node.localName === "ruby") {
          let base = "", note = "";
          for (const k of Array.from(node.childNodes)) {
            if (k.nodeType === 1 && k.localName === "rt") note += k.textContent;
            else base += k.textContent;
          }
          run(s, base, note);
          continue;
        }
        const kids = Array.from(node.childNodes);
        for (let i = kids.length - 1; i >= 0; i--) stack.push([kids[i], s]);
      }
      return runs;
    };
    // the cues to show on a video: the active ones of its showing
    // subtitles and captions, each [runs (cueRuns), left and width of its
    // box (% of the video's width, or of its region's), its text's
    // alignment (0 left, 1 center, 2 right), how it is placed (0 auto, 1 a
    // line number, 2 a percentage), line, line alignment (0 start, 1
    // center, 2 end), its direction (0 horizontal, 1 vertical growing
    // left, 2 growing right: then left and width are top and height), its region (0 none, else the same number for the
    // cues of one region), the region's width (%), lines, anchor x and y
    // (% of the region), viewport anchor x and y (% of the video), and
    // whether it scrolls up (1)]; paint draws them
    const cueRendering = (media) => {
      if (!(media instanceof G.HTMLVideoElement)) return;
      const out = [], regions = [];
      for (const t of tracksOf(media)) {
        const d = trackData.get(t);
        if (d.mode !== "showing" || (t.kind !== "subtitles" && t.kind !== "captions")) continue;
        let rules = null;
        for (const cue of d.cues) {
          const x = cueData.get(cue);
          if (!x.active || !(cue instanceof VTTCue)) continue;
          if (!rules) rules = cueRules(media, d);
          const left = x.align === "left" || x.align === "start", right = x.align === "right" || x.align === "end";
          const pos = x.position !== "auto" ? x.position : left ? 0 : right ? 100 : 50;
          const pa = x.positionAlign !== "auto" ? x.positionAlign : left ? "line-left" : right ? "line-right" : "center";
          const max = pa === "line-left" ? 100 - pos : pa === "line-right" ? pos : pos <= 50 ? pos * 2 : (100 - pos) * 2;
          const size = Math.min(x.size, max);
          const start = pa === "line-left" ? pos : pa === "line-right" ? pos - size : pos - size / 2;
          const region = x.region && x.line === "auto" && x.size === 100 && x.vertical === "" ? x.region : null;
          let where = [0, 100, 3, 0, 100, 0, 100, 0];
          if (region) {
            let k = regions.indexOf(region);
            if (k < 0) { regions.push(region); k = regions.length - 1; }
            const r = regionData.get(region);
            where = [k + 1, r.width, r.lines, r.regionAnchorX, r.regionAnchorY, r.viewportAnchorX, r.viewportAnchorY,
                     r.scroll === "up" ? 1 : 0];
          }
          out.push([cueRuns(media, x, rules), start, size,
                    left ? 0 : right ? 2 : 1, x.line === "auto" ? (x.snapToLines ? 0 : 2) : x.snapToLines ? 1 : 2,
                    x.line === "auto" ? 100 : x.line, alignments.lineAlign.indexOf(x.lineAlign),
                    x.vertical === "rl" ? 1 : x.vertical === "lr" ? 2 : 0, ...where]);
        }
      }
      $host.mediaCues(media, out);
    };

    // ---- <track>
    const TP = G.HTMLTrackElement.prototype;
    ["NONE", "LOADING", "LOADED", "ERROR"].forEach((k, i) => {
      Object.defineProperty(G.HTMLTrackElement, k, { value: i, enumerable: true });
      Object.defineProperty(TP, k, { value: i, enumerable: true });
    });
    const kindOf = (e) => {
      const v = e.getAttribute("kind");
      if (v === null) return "subtitles";
      const k = asciiLower(v);
      return kinds.includes(k) ? k : "metadata";
    };
    const elementTracks = new WeakMap();
    const elementTrack = (e) => {
      let t = elementTracks.get(e);
      if (!t) {
        t = newTrack({ kind: () => kindOf(e), label: () => e.getAttribute("label") || "",
                       language: () => e.getAttribute("srclang") || "", id: () => e.getAttribute("id") || "",
                       readiness: 0, element: e, gen: 0, running: false,
                       media: () => (isMedia(e.parentNode) ? e.parentNode : null) });
        elementTracks.set(e, t);
      }
      return t;
    };
    const reflect = (name, get, set) => Object.defineProperty(TP, name, {
      get: Object.defineProperty(function () { return get(this); }, "name", { value: "get " + name }),
      set: Object.defineProperty(function (v) { set(this, v); }, "name", { value: "set " + name }),
      enumerable: true, configurable: true,
    });
    const reflectString = (name) => reflect(name, (e) => e.getAttribute(name) || "", (e, v) => e.setAttribute(name, String(v)));
    reflect("kind", kindOf, (e, v) => e.setAttribute("kind", String(v)));
    reflect("src", (e) => {
      const v = e.getAttribute("src");
      if (v === null) return "";
      try { return new G.URL(v, document.baseURI).href; } catch (x) { return v; }
    }, (e, v) => e.setAttribute("src", String(v)));
    reflectString("srclang");
    reflectString("label");
    reflect("default", (e) => e.hasAttribute("default"), (e, v) => { if (v) e.setAttribute("default", ""); else e.removeAttribute("default"); });
    Object.defineProperty(TP, "readyState", { get() { return trackData.get(elementTrack(this)).readiness; }, enumerable: true, configurable: true });
    Object.defineProperty(TP, "track", { get() { return elementTrack(this); }, enumerable: true, configurable: true });

    // the WebVTT parser: the cues and their settings, the regions and the
    // style sheets of the header (the blocks before the first cue)
    const timestamp = (s) => {
      const m = /^(?:(\d{2,}):)?([0-5]\d):([0-5]\d)\.(\d{3})$/.exec(s);
      return m ? (m[1] ? Number(m[1]) * 3600 : 0) + Number(m[2]) * 60 + Number(m[3]) + Number(m[4]) / 1000 : null;
    };
    const percent = (s) => /^\d+(\.\d+)?%$/.test(s) ? Number(s.slice(0, -1)) : null;
    const settingsOf = (text) => {
      const list = [];
      for (const setting of text.split(/[ \t\n]+/)) {
        const i = setting.indexOf(":");
        if (i > 0 && i < setting.length - 1) list.push([setting.slice(0, i), setting.slice(i + 1)]);
      }
      return list;
    };
    const anchor = (value) => {
      const i = value.indexOf(",");
      if (i < 0) return null;
      const x = percent(value.slice(0, i)), y = percent(value.slice(i + 1));
      return x === null || y === null || x > 100 || y > 100 ? null : [x, y];
    };
    const parseRegion = (text) => {
      const r = new VTTRegion(), d = regionData.get(r);
      for (const [name, value] of settingsOf(text)) {
        if (name === "id") d.id = value;
        else if (name === "width") { const p = percent(value); if (p !== null && p <= 100) d.width = p; }
        else if (name === "lines") { if (/^\d+$/.test(value)) d.lines = Number(value) >>> 0; }
        else if (name === "regionanchor") { const a = anchor(value); if (a) [d.regionAnchorX, d.regionAnchorY] = a; }
        else if (name === "viewportanchor") { const a = anchor(value); if (a) [d.viewportAnchorX, d.viewportAnchorY] = a; }
        else if (name === "scroll" && value === "up") d.scroll = "up";
      }
      return r;
    };
    const cueSettings = (d, settings, regions) => {
      for (const setting of settings.split(/[ \t]+/)) {
        const i = setting.indexOf(":");
        if (i <= 0 || i === setting.length - 1) continue;
        const name = setting.slice(0, i), value = setting.slice(i + 1);
        if (name === "vertical" && (value === "rl" || value === "lr")) d.vertical = value;
        else if (name === "line") {
          const [n, a] = value.split(",");
          if (a !== undefined && !alignments.lineAlign.includes(a)) continue;
          const p = percent(n);
          if (/^-?\d+(\.\d+)?$/.test(n)) { d.line = Number(n); d.snapToLines = true; }
          else if (p !== null && p <= 100) { d.line = p; d.snapToLines = false; }
          else continue;
          if (a !== undefined) d.lineAlign = a;
        } else if (name === "position") {
          const [n, a] = value.split(",");
          const p = percent(n);
          if (p === null || p > 100 || (a !== undefined && !["line-left", "center", "line-right"].includes(a))) continue;
          d.position = p;
          if (a !== undefined) d.positionAlign = a;
        } else if (name === "size") {
          const p = percent(value);
          if (p !== null && p <= 100) d.size = p;
        } else if (name === "align" && alignments.align.includes(value)) d.align = value;
        else if (name === "region") d.region = [...regions].reverse().find((r) => r.id === value) || null;
      }
      // (a cue placed by its line, its size or a vertical direction is not
      // in a region)
      if (d.line !== "auto" || d.size !== 100 || d.vertical !== "") d.region = null;
    };
    const parseVTT = (text) => {
      const lines = text.replace(/\r\n?/g, "\n").replace(/\0/g, "�").split("\n");
      if (!/^WEBVTT([ \t].*)?$/.test(lines[0])) return null;
      const cues = [], regions = [], styles = [];
      let i = 1;
      // (the header)
      while (i < lines.length && lines[i] !== "" && !lines[i].includes("-->")) i++;
      while (i < lines.length) {
        while (i < lines.length && lines[i] === "") i++;
        if (i >= lines.length) break;
        let id = "";
        if (!lines[i].includes("-->")) {
          id = lines[i++];
          if (i >= lines.length || !lines[i].includes("-->")) {
            // (a block that is not a cue: NOTE, STYLE, REGION ...)
            const start = i;
            while (i < lines.length && lines[i] !== "" && !lines[i].includes("-->")) i++;
            const block = lines.slice(start, i).join("\n");
            if (!cues.length && /^REGION[ \t]*$/.test(id)) {
              const r = parseRegion(block);
              if (r.id !== "") {
                const j = regions.findIndex((o) => o.id === r.id);
                if (j >= 0) regions.splice(j, 1);
              }
              regions.push(r);
            } else if (!cues.length && /^STYLE[ \t]*$/.test(id)) styles.push(block);
            continue;
          }
        }
        const m = /^([^ \t\f]+?)[ \t\f]*-->[ \t\f]*([^ \t\f]+)(?:[ \t\f]+(.*))?$/.exec(lines[i++].replace(/^[ \t\f]+|[ \t\f]+$/g, ""));
        const start = m && timestamp(m[1]), end = m && timestamp(m[2]);
        const body = [];
        while (i < lines.length && lines[i] !== "" && !lines[i].includes("-->")) body.push(lines[i++]);
        if (start === null || end === null) continue;
        const cue = newCue(start, end, body.join("\n"));
        const d = cueData.get(cue);
        d.id = id;
        if (m[3]) cueSettings(d, m[3], regions);
        cues.push(cue);
      }
      cues.styles = styles;
      return cues;
    };

    // the track processing model: the file of the src attribute is
    // fetched as a potential-CORS request with the same-origin fallback
    // (a request that the media element's crossorigin attribute does not
    // make a CORS one is in the same-origin mode)
    const trackRequestFields = (media) => {
      const c = media.getAttribute("crossorigin");
      const v = c === null ? null : asciiLower(c);
      return [["mode", c === null ? "same-origin" : "cors"], ["destination", "track"],
              ["credentials", c === null || v === "use-credentials" ? "include" : "same-origin"]];
    };
    const startProcessing = (e) => {
      const t = elementTrack(e), d = trackData.get(t);
      if (d.running || d.mode === "disabled") return;
      const media = d.media();
      if (!media) return;
      d.running = true;
      const g = ++d.gen;
      queueMicrotask(() => {
        if (g !== d.gen) return;
        d.readiness = 1;
        const src = e.getAttribute("src");
        let url = null;
        try { if (src !== null && src !== "") url = new G.URL(src, document.baseURI).href; } catch (x) { url = null; }
        const finish = (cues) => {
          if (g !== d.gen) return;
          if (cues) { for (const c of cues) addCue(t, c); d.styles = cues.styles; d.readiness = 2; fire(e, "load"); }
          else { d.readiness = 3; fire(e, "error"); }
          tracksSettled(media);
        };
        if (url === null) { $host.queueTask(() => finish(null)); return; }
        const fields = trackRequestFields(media);
        $host.queueTask(() => {
          if (g !== d.gen) return;
          $host.fetch(url, "GET", [], null, false, (r) => {
            const ok = r && r[0] >= 200 && r[0] < 300 && r[5] !== "opaque";
            finish(ok ? parseVTT($host.decodeText(r[3], "utf-8")) : null);
          }, fields);
        });
      });
    };
    // the media element's pending text tracks: those that load
    const waiting = new WeakMap();
    textTrackWait.pending = (media) => tracksOf(media).some((t) => {
      const d = trackData.get(t);
      return d.element && d.running && d.readiness < 2 && d.media() === media;
    });
    textTrackWait.wait = (media, f) => {
      if (!waiting.has(media)) waiting.set(media, []);
      waiting.get(media).push(f);
    };
    const tracksSettled = (media) => {
      const list = waiting.get(media);
      if (!list || textTrackWait.pending(media)) return;
      waiting.delete(media);
      for (const f of list) f();
    };
    // (from the DOM: src/script/node.lisp and media.lisp)
    helpers.trackSrcChanged = (e) => {
      const t = elementTracks.get(e);
      if (!t) return;
      const d = trackData.get(t);
      for (const c of d.cues) { cueData.get(c).track = null; cueData.get(c).active = false; }
      d.cues.length = 0;
      d.styles = null;
      syncIndexes(d.cueList, d.cues);
      if (!d.running) return;
      // (as Chrome and Firefox: the load of the old URL, when it has not
      // ended, ends in an error; an empty URL fires its own error)
      if (d.readiness === 1 && e.getAttribute("src")) {
        d.readiness = 3;
        $host.queueTask(() => fire(e, "error"));
      }
      // the algorithm starts again for the new URL
      d.running = false;
      d.gen++;
      startProcessing(e);
    };
    helpers.trackRemoved = (e, media) => {
      const t = elementTracks.get(e);
      if (!t) return;
      const m = mediaTrackState(media);
      syncList(media);
      for (const c of trackData.get(t).cues) cueData.get(c).active = false;
      cueRendering(media);
      $host.queueTask(() => fire(m.list, "removetrack", { track: t }, G.TrackEvent));
    };
    helpers.trackInserted = (e) => {
      const media = e.parentNode;
      if (!isMedia(media)) return;
      const t = elementTrack(e), m = mediaTrackState(media);
      syncList(media);
      $host.queueTask(() => fire(m.list, "addtrack", { track: t }, G.TrackEvent));
      // (the user's preferences, in a task: a default track is shown, a
      // default metadata track hidden)
      $host.queueTask(() => {
        if (e.parentNode !== media || t.mode !== "disabled" || !e.hasAttribute("default")) return;
        const k = kindOf(e);
        if (k === "metadata") t.mode = "hidden";
        else if (!tracksOf(media).some((o) => o !== t && o.mode === "showing" && o.kind === k)) t.mode = "showing";
      });
      startProcessing(e);
    };
  }

  // ---- fonts
  class FontFace {
    constructor(family, source, descriptors = {}) { this.family = family; this.source = source; this.status = "unloaded"; Object.assign(this, { style: "normal", weight: "normal", stretch: "normal", display: "auto" }, descriptors); this.loaded = Promise.resolve(this); }
    // (the font file of a url() source is fetched as Fetch says, so a
    // service worker sees the request: cors, same-origin, destination
    // "font"; the font is not used)
    load() {
      if (this._load) return this._load;
      const m = typeof this.source === "string" && /url\(\s*(['"]?)([^'")]*)\1\s*\)/.exec(this.source);
      let url = null;
      try { if (m) url = new G.URL(m[2], G.document ? G.document.baseURI : undefined).href; } catch (e) { url = null; }
      if (!url) { this.status = "loaded"; return (this._load = Promise.resolve(this)); }
      this.status = "loading";
      this._load = this.loaded = new Promise((resolve, reject) => {
        $host.fetch(url, "GET", [], null, false, (r) => {
          if (r && r[0] >= 200 && r[0] < 300) { this.status = "loaded"; resolve(this); }
          else { this.status = "error"; reject(new G.DOMException("A network error occurred.", "NetworkError")); }
        }, [["mode", "cors"], ["destination", "font"], ["credentials", "same-origin"]]);
      });
      return this._load;
    }
  }
  class FontFaceSet extends EventTarget {
    constructor() { super(); this._set = new Set(); this.status = "loaded"; this.ready = Promise.resolve(this); }
    add(f) { this._set.add(f); return this; } delete(f) { return this._set.delete(f); } clear() { this._set.clear(); }
    has(f) { return this._set.has(f); } get size() { return this._set.size; }
    check() { return true; } load() { return Promise.resolve([]); }
    forEach(f, t) { this._set.forEach(f, t); } [Symbol.iterator]() { return this._set[Symbol.iterator](); }
    values() { return this._set.values(); } keys() { return this._set.keys(); } entries() { return this._set.entries(); }
  }
  handlers(FontFaceSet, ["loading", "loadingdone", "loadingerror"]);
  def("FontFace", FontFace);
  const fonts = new FontFaceSet();
  Object.defineProperty(G.Document.prototype, "fonts", { get() { return fonts; }, configurable: true, enumerable: true });

  // ---- animations (Web Animations).  The timing model and the effects are in
  // Lisp (src/css/animation.lisp); an Animation knows its animation there by
  // its id.  CSS animations and transitions get their objects when
  // getAnimations() lists them.
  const animObjects = new Map();       // id -> Animation
  let adopting = null;                 // the id of a CSS animation getting its object
  const FOREVER = 1e100;
  const toMs = (v) => v === Infinity ? FOREVER : v;
  const cssName = (k) => k === "cssFloat" ? "float" : k === "cssOffset" ? "offset" : k.startsWith("--") ? k : k.replace(/[A-Z]/g, (c) => "-" + c.toLowerCase());
  const timingKeys = ["delay", "endDelay", "duration", "iterations", "iterationStart", "direction", "fill", "easing"];
  const timingDefaults = { delay: 0, endDelay: 0, duration: "auto", iterations: 1, iterationStart: 0, direction: "normal", fill: "auto", easing: "linear" };
  const timingOf = (options) => {
    const t = Object.assign({}, timingDefaults);
    if (typeof options === "number") t.duration = options;
    else if (options && typeof options === "object") {
      for (const k of timingKeys) if (options[k] !== undefined) t[k] = options[k];
    }
    if (typeof t.duration === "number" && (t.duration < 0 || t.duration !== t.duration)) throw new TypeError("The duration must be a non-negative number");
    if (t.iterations < 0 || t.iterations !== t.iterations) throw new TypeError("The iterations must be a non-negative number");
    return t;
  };
  const compositeOf = (v, auto) => {
    const c = String(v);
    if (c === "replace" || c === "add" || c === "accumulate" || (auto && c === "auto")) return c;
    throw new TypeError("The provided value '" + c + "' is not a valid enum value of type CompositeOperation");
  };
  const pseudoOf = (v) => {
    if (v === null || v === undefined) return null;
    const p = String(v);
    const lower = (x) => x.replace(/[A-Z]/g, (c) => String.fromCharCode(c.charCodeAt(0) + 32));
    // (the names are ASCII case-insensitive; the argument of a functional one keeps its case)
    let m = /^(::?)([a-zA-Z-]+)$/.exec(p);
    if (m) {
      const name = lower(m[2]);
      if (m[1] === ":" ? ["before", "after", "first-line", "first-letter"].includes(name)
                       : ["before", "after", "marker", "placeholder", "selection", "first-line", "first-letter", "backdrop", "file-selector-button", "grammar-error", "spelling-error", "target-text", "cue", "details-content", "view-transition", "checkmark", "picker-icon", "scroll-marker", "scroll-marker-group", "column"].includes(name))
        return "::" + name;
    }
    m = /^::([a-zA-Z-]+)\(([^()]*)\)$/.exec(p);
    if (m && ["highlight", "view-transition-group", "view-transition-image-pair", "view-transition-old", "view-transition-new", "part", "slotted", "picker", "cue"].includes(lower(m[1])))
      return "::" + lower(m[1]) + "(" + m[2] + ")";
    throw new DOMException("'" + p + "' is not a valid pseudo-element", "SyntaxError");
  };
  const lispTiming = (t, composite, pseudo) => ({ pseudo: pseudo || null, composite: composite || "replace", delay: toMs(Number(t.delay)), endDelay: toMs(Number(t.endDelay)), duration: t.duration === "auto" ? 0 : toMs(Number(t.duration)), iterations: toMs(Number(t.iterations)), iterationStart: Number(t.iterationStart), direction: String(t.direction), fill: String(t.fill), easing: String(t.easing) });
  const normalizeKeyframes = (input) => {
    if (input === null || input === undefined) return [];
    let frames = [];
    if (typeof input[Symbol.iterator] === "function") {
      for (const k of input) {
        if (k === null || typeof k !== "object") throw new TypeError("A keyframe must be an object");
        const f = { offset: k.offset === undefined || k.offset === null ? null : Number(k.offset), easing: k.easing === undefined ? "linear" : String(k.easing), composite: k.composite === undefined || k.composite === null ? "auto" : compositeOf(k.composite, true), props: {} };
        if (f.offset !== null && (f.offset < 0 || f.offset > 1 || f.offset !== f.offset)) throw new TypeError("Offsets must be between 0 and 1");
        for (const p of Object.keys(k)) if (p !== "offset" && p !== "easing" && p !== "composite") f.props[p] = String(k[p]);
        frames.push(f);
      }
      let last = -Infinity;
      for (const f of frames) if (f.offset !== null) { if (f.offset < last) throw new TypeError("Offsets must be in order"); last = f.offset; }
    } else {
      // property-indexed: each property's values spread evenly
      const byOffset = new Map();
      const easings = input.easing === undefined ? [] : Array.isArray(input.easing) ? input.easing : [input.easing];
      const offsets = input.offset === undefined ? [] : Array.isArray(input.offset) ? input.offset : [input.offset];
      const composites = input.composite === undefined || input.composite === null ? [] : (Array.isArray(input.composite) ? input.composite : [input.composite]).map((c) => compositeOf(c, true));
      for (const p of Object.keys(input)) {
        if (p === "offset" || p === "easing" || p === "composite") continue;
        const values = Array.isArray(input[p]) ? input[p] : [input[p]];
        values.forEach((v, i) => {
          const o = offsets[i] !== undefined && offsets[i] !== null ? Number(offsets[i]) : values.length === 1 ? 1 : i / (values.length - 1);
          let f = byOffset.get(o);
          if (!f) { f = { offset: o, easing: easings.length ? String(easings[i % easings.length]) : "linear", composite: composites.length ? composites[i % composites.length] : "auto", props: {} }; byOffset.set(o, f); }
          f.props[p] = String(v);
        });
      }
      frames = Array.from(byOffset.values()).sort((a, b) => a.offset - b.offset);
    }
    // the offsets left out
    if (frames.length) {
      frames.forEach((f) => { f.computedOffset = f.offset; });
      if (frames.length > 1 && frames[0].computedOffset === null) frames[0].computedOffset = 0;
      if (frames[frames.length - 1].computedOffset === null) frames[frames.length - 1].computedOffset = 1;
      let i = 0;
      while (i < frames.length) {
        if (frames[i].computedOffset !== null) { i++; continue; }
        let j = i; while (frames[j].computedOffset === null) j++;
        const a = frames[i - 1].computedOffset, b = frames[j].computedOffset, n = j - i + 1;
        for (let k = i; k < j; k++) frames[k].computedOffset = a + (b - a) * (k - i + 1) / n;
        i = j;
      }
    }
    return frames;
  };
  const lispFrames = (frames) => frames.map((f) => {
    const out = [f.computedOffset, f.easing, f.composite];
    for (const p in f.props) out.push(cssName(p), f.props[p]);
    return out;
  });
  const timeOut = (v) => v === null || v === undefined ? null : v;
  const animErr = (name) => { if (name) throw new DOMException("The animation cannot do that in its state", name); };

  class AnimationTimeline {
    get currentTime() { return $host.animNow(); }
    get duration() { return null; }
  }
  class DocumentTimeline extends AnimationTimeline {
    constructor(options) { super(); this._origin = (options && Number(options.originTime)) || 0; }
    get currentTime() { return $host.animNow() - this._origin; }
  }
  const timeline = Object.create(DocumentTimeline.prototype);
  timeline._origin = 0;
  def("AnimationTimeline", AnimationTimeline);
  def("DocumentTimeline", DocumentTimeline);
  Object.defineProperty(G.Document.prototype, "timeline", { get() { return timeline; }, configurable: true, enumerable: true });

  class AnimationEffect {
    getTiming() {
      if (this._cssId) return $host.animTiming(this._cssId);
      return Object.assign({}, this._timing);
    }
    getComputedTiming() {
      const a = this._animation;
      const t = this.getTiming();
      const id = a ? a._id : this._cssId;
      const c = id ? $host.animComputedTiming(id) : { localTime: null, progress: null, currentIteration: null };
      const duration = t.duration === "auto" ? 0 : t.duration;
      return Object.assign({}, t, { duration, fill: t.fill === "auto" ? "none" : t.fill, activeDuration: duration * t.iterations, endTime: Math.max(0, t.delay + duration * t.iterations + t.endDelay) }, c);
    }
    updateTiming(changes) {
      if (this._cssId) {
        // (only the keys given: the style no longer sets them)
        const c = {};
        timingOf(Object.assign({}, $host.animTiming(this._cssId), changes || {}));
        for (const k of timingKeys) if (changes && changes[k] !== undefined) c[k] = k === "duration" && changes[k] === "auto" ? 0 : typeof changes[k] === "number" ? toMs(changes[k]) : changes[k];
        $host.animSetTiming(this._cssId, c);
        if (this._animation) this._animation._sync();
        return;
      }
      const t = timingOf(Object.assign({}, this._timing, changes || {}));
      this._timing = t;
      if (this._animation) $host.animSetTiming(this._animation._id, lispTiming(t, this._composite, this._pseudo));
    }
  }
  class KeyframeEffect extends AnimationEffect {
    constructor(target, keyframes, options) {
      super();
      if (target instanceof KeyframeEffect) {
        const source = target;
        this._target = source.target; this._frames = normalizeKeyframes(source.getKeyframes()); this._timing = timingOf(source.getTiming());
      } else {
        this._target = target === undefined ? null : target; this._frames = normalizeKeyframes(keyframes); this._timing = timingOf(options);
      }
      this._pseudo = target instanceof KeyframeEffect ? target.pseudoElement : pseudoOf(options && typeof options === "object" ? options.pseudoElement : null);
      this._composite = target instanceof KeyframeEffect ? target.composite : options && typeof options === "object" && options.composite !== undefined ? compositeOf(options.composite) : "replace";
      this.iterationComposite = "replace";
      this._animation = null;
    }
    get target() { return this._target; }
    set target(t) { this._target = t; this._sync(); }
    get composite() { return this._composite; }
    set composite(v) { this._composite = compositeOf(v); this._sync(); }
    get pseudoElement() { return this._pseudo === undefined ? null : this._pseudo; }
    set pseudoElement(v) { this._pseudo = pseudoOf(v); this._sync(); }
    getKeyframes() {
      if (this._cssId) return $host.animKeyframes(this._cssId);
      return this._frames.map((f) => Object.assign({ offset: f.offset, computedOffset: f.computedOffset, easing: f.easing, composite: f.composite }, f.props));
    }
    setKeyframes(k) { if (this._cssId) return; this._frames = normalizeKeyframes(k); this._sync(); }
    _sync() { if (this._animation && !this._cssId) $host.animSetEffect(this._animation._id, this._target, lispFrames(this._frames), lispTiming(this._timing, this._composite, this._pseudo)); }
  }
  def("AnimationEffect", AnimationEffect);
  def("KeyframeEffect", KeyframeEffect);

  class Animation extends EventTarget {
    constructor(effect = null, tl) {
      super();
      this._effect = effect;
      this._timeline = timeline;
      if (adopting !== null) { this._id = adopting; adopting = null; this._init(); return; }
      this._id = $host.animNew(effect ? effect._target : null, effect ? lispFrames(effect._frames) : [], lispTiming(effect ? effect._timing : timingDefaults, effect && effect._composite, effect && effect._pseudo));
      if (effect) effect._animation = this;
      animObjects.set(this._id, this);
      this._init();
      if (tl !== undefined && tl !== timeline) this.timeline = tl;
    }
    _init() { this._finished = null; this._finishedState = null; this._wasFinished = false; this._ready = null; this._name = ""; }
    get id() { return this._name; }
    set id(v) { this._name = String(v); }
    get effect() { return this._effect; }
    set effect(e) {
      if (this._effect && this._effect._animation === this) this._effect._animation = null;
      this._effect = e;
      if (e) { e._animation = this; e._sync(); } else $host.animSetEffect(this._id, null, [], lispTiming(timingDefaults));
    }
    get timeline() { return this._timeline; }
    set timeline(v) {
      if (v === undefined) v = null;
      if (v === this._timeline) return;
      this._timeline = v;
      $host.animSetTimeline(this._id, v === null ? null : v._origin || 0);
      this._sync();
    }
    get playState() { return $host.animGet(this._id, "playState"); }
    get pending() { return $host.animGet(this._id, "pending"); }
    get replaceState() { return $host.animGet(this._id, "replaceState"); }
    get currentTime() { return timeOut($host.animGet(this._id, "currentTime")); }
    set currentTime(v) { $host.animSet(this._id, "currentTime", v === null ? null : toMs(Number(v))); this._sync(); }
    get startTime() { return timeOut($host.animGet(this._id, "startTime")); }
    set startTime(v) { $host.animSet(this._id, "startTime", v === null ? null : Number(v)); this._sync(); }
    get playbackRate() { return $host.animGet(this._id, "playbackRate"); }
    set playbackRate(v) { $host.animSet(this._id, "playbackRate", Number(v)); this._sync(); }
    updatePlaybackRate(v) { this.playbackRate = v; }
    get finished() {
      if (!this._finished || (this._finishedState === "resolved" && this.playState !== "finished")) this._newFinished();
      return this._finished;
    }
    // the ready promise: resolved when the animation is not pending (at the
    // next frame after play() or pause()), rejected when it is cancelled then
    get ready() {
      if (!this._ready) { this._ready = deferred(); this._ready.promise.catch(noop); if (!this.pending) this._ready.resolve(this); }
      return this._ready.promise;
    }
    _readyNow() { if (this._ready && !this._ready.settled) this._ready.resolve(this); }
    _op(name) { animErr($host.animOp(this._id, name)); if (this.pending && this._ready && this._ready.settled) this._ready = null; this._sync(); }
    _newFinished() {
      let resolve, reject;
      this._finished = new Promise((a, b) => { resolve = a; reject = b; });
      this._finished.catch(noop);
      this._resolve = resolve; this._reject = reject; this._finishedState = "pending";
    }
    play() { this._op("play"); }
    pause() { this._op("pause"); }
    finish() { this._op("finish"); }
    reverse() { this._op("reverse"); }
    cancel() { const was = this.playState; $host.animOp(this._id, "cancel"); if (was !== "idle") this._canceled(); }
    persist() { $host.animOp(this._id, "persist"); }
    commitStyles() {
      const t = this._effect && this._effect._target;
      if (!t || !t.style) return;
      for (const [name, value] of $host.animCommit(this._id)) t.style.setProperty(name, value);
    }
    // the finished state: its promise and the finish event
    _sync() {
      const finished = this.playState === "finished";
      if (finished && !this._wasFinished) {
        this._wasFinished = true;
        if (!this._finished || this._finishedState !== "pending") this._newFinished();
        this._finishedState = "resolved";
        this._resolve(this);
        const currentTime = this.currentTime, timelineTime = timeline.currentTime;
        $host.queueTask(() => fire(this, "finish", { currentTime, timelineTime }, AnimationPlaybackEvent));
      } else if (!finished) {
        this._wasFinished = false;
        if (this._finishedState === "resolved") this._newFinished();
      }
    }
    _canceled() {
      if (this._finished && this._finishedState === "pending") this._reject(new DOMException("The animation was cancelled", "AbortError"));
      this._newFinished();
      this._wasFinished = false;
      if (this._ready && !this._ready.settled) this._ready.reject(new DOMException("The animation was cancelled", "AbortError"));
      this._ready = null;
      const timelineTime = timeline.currentTime;
      $host.queueTask(() => fire(this, "cancel", { currentTime: null, timelineTime }, AnimationPlaybackEvent));
    }
  }
  handlers(Animation, ["finish", "cancel", "remove"]);
  def("Animation", Animation);
  class CSSAnimation extends Animation {
    get animationName() { return this._cssName; }
  }
  class CSSTransition extends Animation {
    get transitionProperty() { return this._cssName; }
  }
  def("CSSAnimation", CSSAnimation);
  def("CSSTransition", CSSTransition);
  class AnimationPlaybackEvent extends Event {
    constructor(type, init = {}) { super(type, init); this.currentTime = init.currentTime === undefined ? null : init.currentTime; this.timelineTime = init.timelineTime === undefined ? null : init.timelineTime; }
  }
  def("AnimationPlaybackEvent", AnimationPlaybackEvent);
  // the object of an animation that getAnimations() lists
  const animationObject = ([id, kind, name, target, pseudo]) => {
    let a = animObjects.get(id);
    if (a) return a;
    if (kind === "script") return null;
    adopting = id;
    a = kind === "css-transition" ? new CSSTransition() : new CSSAnimation();
    a._cssName = name;
    const effect = Object.create(KeyframeEffect.prototype);
    effect._cssId = id; effect._target = target; effect._animation = a; effect._pseudo = pseudo; effect._composite = "replace"; effect.iterationComposite = "replace";
    a._effect = effect;
    animObjects.set(id, a);
    return a;
  };
  const listAnimations = (target, subtree) => $host.animList(target, subtree).map(animationObject).filter((a) => a);
  helpers.animationEvent = (id, type) => {
    const a = animObjects.get(id);
    if (!a) return;
    if (type === "finish") a._sync();
    else if (type === "ready") a._readyNow();
    else if (type === "remove") {
      const currentTime = a.currentTime, timelineTime = timeline.currentTime;
      $host.queueTask(() => fire(a, "remove", { currentTime, timelineTime }, AnimationPlaybackEvent));
    } else if (type === "cancel") {
      if (a._finishedState !== "resolved") a._canceled();
    }
  };
  G.Element.prototype.animate = function (keyframes, options) {
    const effect = new KeyframeEffect(this, keyframes, options);
    const a = new Animation(effect);
    if (options && typeof options === "object" && options.id !== undefined) a.id = options.id;
    a.play();
    return a;
  };
  G.Element.prototype.getAnimations = function (options) {
    const subtree = !!(options && options.subtree);
    if (options && options.pseudoElement !== undefined && options.pseudoElement !== null) {
      // (those of that pseudo-element of this element)
      const p = pseudoOf(options.pseudoElement);
      return $host.animList(this, true).filter(([, , , target, pseudo]) => target === this && pseudo === p).map(animationObject).filter((a) => a);
    }
    return listAnimations(this, subtree);
  };
  G.Document.prototype.getAnimations = function () { return listAnimations(null, true); };

  // ---- stubs that scripts probe
  class Notification extends EventTarget {
    constructor(title) { super(); this.title = title; }
    static requestPermission(f) { if (f) f("denied"); return Promise.resolve("denied"); }
    close() {}
  }
  Notification.permission = "denied";
  def("Notification", Notification);
  // _mode: "rw" (dragstart, and one made by a script), "ro" (drop) or
  // "protected" (the other drag events: the types only)
  // (as Chrome: "text" is "text/plain", "url" is "text/uri-list")
  const dataType = (type) => {
    const t = String(type).toLowerCase();
    return t === "text" ? "text/plain" : t === "url" ? "text/uri-list" : t;
  };
  const effectsAllowed = ["none", "copy", "copyLink", "copyMove", "link", "linkMove", "move", "all", "uninitialized"];
  // an item of the drag data store: a string of a type, or a file
  class DataTransferItem {
    constructor() { throw new TypeError("Illegal constructor"); }
    get kind() { return this._file ? "file" : "string"; }
    get type() { return this._file ? this._file.type : this._type; }
    getAsString(callback) {
      if (this._file || typeof callback !== "function" || this._dt._mode === "protected") return;
      const value = this._dt._data.get(this._type);
      if (value !== undefined) $host.queueTask(() => callback(value));
    }
    getAsFile() { return this._file && this._dt._mode !== "protected" ? this._file : null; }
  }
  def("DataTransferItem", DataTransferItem);
  const dataItem = (dt, type, file) => {
    const item = Object.create(DataTransferItem.prototype);
    item._dt = dt; item._type = type; item._file = file;
    return item;
  };
  // the items: a list made again when the store changes
  class DataTransferItemList {
    constructor() { throw new TypeError("Illegal constructor"); }
    get length() { return this._dt._itemsArray().length; }
    add(data, type) {
      const dt = this._dt;
      if (dt._mode !== "rw") return null;
      if (data instanceof File) {
        (dt._files || (dt._files = [])).push(data);
        dt._fileList = null;
        return dataItem(dt, "", data);
      }
      const t = dataType(type);
      if (dt._data.has(t)) throw new DOMException("An item already exists for type '" + t + "'.", "NotSupportedError");
      dt._data.set(t, String(data));
      return dataItem(dt, t, null);
    }
    remove(index) {
      const dt = this._dt;
      if (dt._mode !== "rw") throw new DOMException("The list is not in read/write mode.", "InvalidStateError");
      const item = dt._itemsArray()[index >>> 0];
      if (!item) return;
      if (item._file) { dt._files.splice(dt._files.indexOf(item._file), 1); dt._fileList = null; }
      else dt._data.delete(item._type);
    }
    clear() { const dt = this._dt; if (dt._mode !== "rw") return; dt._data.clear(); dt._files = dt._files && []; dt._fileList = null; }
    item(i) { return this._dt._itemsArray()[i >>> 0] || null; }
    *[Symbol.iterator]() { yield* this._dt._itemsArray(); }
  }
  def("DataTransferItemList", DataTransferItemList);
  class DataTransfer {
    constructor() {
      this._data = new Map(); this._mode = "rw"; this._dropEffect = "none"; this._effectAllowed = "none";
      this._files = null; this._fileList = null; this._image = null; this._dropEffectSet = false; this._items = null;
    }
    get dropEffect() { return this._dropEffect; }
    // (as Chrome, only that of a drag: not that of new DataTransfer() nor a clipboard event)
    set dropEffect(v) { v = String(v); if (this._dnd && (v === "none" || v === "copy" || v === "link" || v === "move")) { this._dropEffect = v; this._dropEffectSet = true; } }
    get effectAllowed() { return this._effectAllowed; }
    set effectAllowed(v) { v = String(v); if (this._dnd && this._mode === "rw" && effectsAllowed.includes(v)) this._effectAllowed = v; }
    get types() {
      let t = Array.from(this._data.keys());
      // (as Chrome, the events at the target see the data in this order)
      if (this._targetOrder) {
        const first = ["text/plain", "text/uri-list", "text/html"];
        t = first.filter((k) => this._data.has(k)).concat(t.filter((k) => !first.includes(k)).sort());
      }
      if (this._files) t.push("Files");
      return Object.freeze(t);
    }
    get files() {
      if (this._mode === "protected" || !this._files) return this._emptyFiles || (this._emptyFiles = helpers.fileList());
      return this._fileList || (this._fileList = helpers.fileList(this._files));
    }
    get items() {
      if (!this._items) {
        const items = Object.create(DataTransferItemList.prototype);
        items._dt = this;
        // (items[0]...: a proxy reads them from the store)
        this._items = new Proxy(items, {
          get: (o, k) => typeof k === "string" && /^[0-9]+$/.test(k) ? o.item(+k) || undefined : Reflect.get(o, k, o),
          has: (o, k) => typeof k === "string" && /^[0-9]+$/.test(k) ? +k < o.length : Reflect.has(o, k) });
      }
      return this._items;
    }
    _itemsArray() {
      const a = Array.from(this._data.keys(), (t) => dataItem(this, t, null));
      if (this._files) for (const f of this._files) a.push(dataItem(this, "", f));
      return a;
    }
    getData(type) { return this._mode === "protected" ? "" : this._data.get(dataType(type)) || ""; }
    setData(type, data) { if (this._mode === "rw") this._data.set(dataType(type), String(data)); }
    clearData(type) { if (this._mode !== "rw") return; if (type === undefined) this._data.clear(); else this._data.delete(dataType(type)); }
    setDragImage(image, x, y) { if (this._mode === "rw" && image instanceof G.Element) this._image = [image, Math.trunc(+x || 0), Math.trunc(+y || 0)]; }
  }
  def("DataTransfer", DataTransfer);
  // the dataTransfer of a drag of the selection (TEXT: its text)
  helpers.makeDragData = (text) => {
    const d = new DataTransfer();
    try {
      const s = G.getSelection();
      if (s.rangeCount) {
        const div = G.document.createElement("div");
        div.appendChild(s.getRangeAt(0).cloneContents());
        d.setData("text/html", div.innerHTML);
      }
    } catch (e) {}
    d.setData("text/plain", text);
    d._effectAllowed = "uninitialized";
    return d;
  };
  // the dataTransfer of a drag of an element (as Chrome): a link has its
  // URL and its markup, an image its URL and its markup, another element
  // nothing (the page gives it in dragstart)
  helpers.makeElementDragData = (kind, element) => {
    const d = new DataTransfer();
    const url = kind === "link" ? element.href : kind === "image" ? element.currentSrc || element.src : "";
    if (kind === "link") {
      d.setData("text/uri-list", url); d.setData("text/plain", url); d.setData("text/html", element.outerHTML);
    } else if (kind === "image") {
      d.setData("text/uri-list", url); d.setData("text/html", element.outerHTML);
    }
    d._effectAllowed = "uninitialized";
    return d;
  };
  // the dataTransfer of what is dragged from outside the page: FILES (in
  // the drop, else none: only that there are files) or TEXT
  helpers.makeOutsideDragData = (files, text) => {
    const d = new DataTransfer();
    if (files) d._files = files;
    if (typeof text === "string") d._data.set("text/plain", text);
    return d;
  };
  helpers.makeFileDragData = (files) => helpers.makeOutsideDragData(files, null);
  // (TARGET: for an event at the target, which sees the data as Chrome
  // gives it there)
  helpers.setDragState = (d, mode, effectAllowed, dropEffect, target) => {
    d._mode = mode; d._effectAllowed = effectAllowed; d._dropEffect = dropEffect; d._dropEffectSet = false;
    d._targetOrder = !!target; d._dnd = true;
  };
  // after a dragenter or a dragover: [effectAllowed, dropEffect, whether the page set it]
  helpers.dragResult = (d) => [d._effectAllowed, d._dropEffect, d._dropEffectSet];
  // the image that dragstart gave (setDragImage): [element, x, y], or null
  helpers.dragImage = (d) => d._image;
  // the paths of the files of a drop (FILE-PATHS)
  helpers.filePaths = (d) => d._files ? d._files.map((f) => f._path || f.name) : [];
  // the text that a drop gives a text control or an editing host, or null
  helpers.dragText = (d) => d._data.has("text/plain") ? d._data.get("text/plain") : d._data.has("text/uri-list") ? d._data.get("text/uri-list") : null;
  // the clipboardData of copy, cut and paste (TEXT: what is pasted, or null)
  helpers.makeClipboardData = (text) => {
    const d = new DataTransfer();
    if (text !== null) d.setData("text/plain", text);
    return d;
  };
  helpers.clipboardDataText = (d) => d._data.has("text/plain") ? d._data.get("text/plain") : null;
  class CustomStateSet extends Set {}
  def("CustomStateSet", CustomStateSet);
  class DOMMatrixReadOnly {
    constructor(init) {
      let v = [1, 0, 0, 1, 0, 0];
      if (Array.isArray(init) && init.length === 6) v = init.map(Number);
      else if (Array.isArray(init) && init.length === 16) v = [init[0], init[1], init[4], init[5], init[12], init[13]].map(Number);
      [this.a, this.b, this.c, this.d, this.e, this.f] = v;
      this.is2D = true;
    }
    get m11() { return this.a; } set m11(v) { this.a = v; }
    get m12() { return this.b; } set m12(v) { this.b = v; }
    get m21() { return this.c; } set m21(v) { this.c = v; }
    get m22() { return this.d; } set m22(v) { this.d = v; }
    get m41() { return this.e; } set m41(v) { this.e = v; }
    get m42() { return this.f; } set m42(v) { this.f = v; }
    get isIdentity() { return this.a === 1 && this.b === 0 && this.c === 0 && this.d === 1 && this.e === 0 && this.f === 0; }
    multiply(o) {
      const m = o instanceof DOMMatrixReadOnly ? o : new DOMMatrix([o.a ?? 1, o.b ?? 0, o.c ?? 0, o.d ?? 1, o.e ?? 0, o.f ?? 0]);
      return new DOMMatrix([this.a * m.a + this.c * m.b, this.b * m.a + this.d * m.b,
        this.a * m.c + this.c * m.d, this.b * m.c + this.d * m.d,
        this.a * m.e + this.c * m.f + this.e, this.b * m.e + this.d * m.f + this.f]);
    }
    translate(x = 0, y = 0) { return this.multiply(new DOMMatrix([1, 0, 0, 1, x, y])); }
    scale(x = 1, y = x) { return this.multiply(new DOMMatrix([x, 0, 0, y, 0, 0])); }
    rotate(deg = 0) {
      const r = deg * Math.PI / 180, c = Math.cos(r), s = Math.sin(r);
      return this.multiply(new DOMMatrix([c, s, -s, c, 0, 0]));
    }
    inverse() {
      const det = this.a * this.d - this.b * this.c;
      if (!det) return new DOMMatrix([NaN, NaN, NaN, NaN, NaN, NaN]);
      return new DOMMatrix([this.d / det, -this.b / det, -this.c / det, this.a / det,
        (this.c * this.f - this.d * this.e) / det, (this.b * this.e - this.a * this.f) / det]);
    }
    transformPoint(p = {}) {
      const x = p.x || 0, y = p.y || 0;
      return new DOMPoint(this.a * x + this.c * y + this.e, this.b * x + this.d * y + this.f, p.z || 0, p.w ?? 1);
    }
    toString() { return `matrix(${this.a}, ${this.b}, ${this.c}, ${this.d}, ${this.e}, ${this.f})`; }
  }
  class DOMMatrix extends DOMMatrixReadOnly {}
  def("DOMMatrix", DOMMatrix);
  def("DOMMatrixReadOnly", DOMMatrixReadOnly);
  def("WebKitCSSMatrix", DOMMatrix);
  helpers.makeMatrix = (a, b, c, d, e, f) => new DOMMatrix([a, b, c, d, e, f]);

  // ---- canvas: ImageData, TextMetrics, ImageBitmap, OffscreenCanvas
  // (CanvasRenderingContext2D, CanvasGradient, CanvasPattern and Path2D
  // are in src/script/canvas.lisp)
  class ImageData {
    constructor(a, b, c, settings) {
      if (a instanceof Uint8ClampedArray) {
        const w = b >>> 0;
        if (!w || a.length === 0 || a.length % (4 * w)) throw new DOMException("The data does not fit the width", "IndexSizeError");
        const h = c === undefined ? a.length / (4 * w) : c >>> 0;
        if (a.length !== 4 * w * h) throw new DOMException("The data does not fit the size", "IndexSizeError");
        this._init(a, w, h);
      } else {
        const w = a >>> 0, h = b >>> 0;
        if (!w || !h) throw new DOMException("The size is 0", "IndexSizeError");
        this._init(new Uint8ClampedArray(4 * w * h), w, h);
      }
    }
    _init(data, w, h) {
      Object.defineProperty(this, "data", { value: data, enumerable: true });
      Object.defineProperty(this, "width", { value: w, enumerable: true });
      Object.defineProperty(this, "height", { value: h, enumerable: true });
      Object.defineProperty(this, "colorSpace", { value: "srgb", enumerable: true });
    }
  }
  def("ImageData", ImageData);
  helpers.makeImageData = (bytes, w, h) => new ImageData(new Uint8ClampedArray(bytes.buffer), w, h);
  class TextMetrics {}
  def("TextMetrics", TextMetrics);
  helpers.makeTextMetrics = (v) => {
    const m = Object.create(TextMetrics.prototype);
    ["width", "actualBoundingBoxLeft", "actualBoundingBoxRight", "actualBoundingBoxAscent",
      "actualBoundingBoxDescent", "fontBoundingBoxAscent", "fontBoundingBoxDescent",
      "emHeightAscent", "emHeightDescent", "hangingBaseline", "alphabeticBaseline",
      "ideographicBaseline"].forEach((k, i) => { m[k] = v[i]; });
    return m;
  };
  helpers.makeBlob = (bytes, type) => new G.Blob([bytes], { type });
  // an ImageBitmap and an OffscreenCanvas keep their pixels in a canvas
  // element of their own
  const newCanvas = (w, h) => {
    const c = G.document.createElement("canvas");
    c.width = w; c.height = h;
    return c;
  };
  class ImageBitmap {
    constructor() { throw new TypeError("Illegal constructor"); }
    get width() { return this._canvas ? this._canvas.width : 0; }
    get height() { return this._canvas ? this._canvas.height : 0; }
    close() { if (this._canvas) { this._canvas.width = 0; this._canvas.height = 0; } this._canvas = null; }
  }
  def("ImageBitmap", ImageBitmap);
  const makeBitmap = (canvas) => { const b = Object.create(ImageBitmap.prototype); b._canvas = canvas; return b; };
  const sourceSize = (src) => {
    if (src instanceof ImageData) return [src.width, src.height];
    if (src instanceof ImageBitmap || src instanceof OffscreenCanvas) return [src.width, src.height];
    if (G.HTMLImageElement && src instanceof G.HTMLImageElement) return [src.naturalWidth, src.naturalHeight];
    if (G.HTMLVideoElement && src instanceof G.HTMLVideoElement) return [src.videoWidth, src.videoHeight];
    return [src.width, src.height];
  };
  const unwrapSource = (src) => (src instanceof ImageBitmap || src instanceof OffscreenCanvas) ? src._canvas : src;
  def("createImageBitmap", function createImageBitmap(src, ...args) {
    return new Promise((resolve, reject) => {
      const draw = (source) => {
        let [w, h] = sourceSize(source);
        let sx = 0, sy = 0, sw = w, sh = h;
        if (args.length >= 4) [sx, sy, sw, sh] = args;
        const options = args.length >= 4 ? args[4] : args[0];
        const ow = (options && options.resizeWidth) || Math.abs(sw), oh = (options && options.resizeHeight) || Math.abs(sh);
        if (!ow || !oh) { reject(new DOMException("The source has no pixels", "InvalidStateError")); return; }
        const canvas = newCanvas(ow, oh), ctx = canvas.getContext("2d");
        if (source instanceof ImageData) ctx.putImageData(source, -sx, -sy);
        else ctx.drawImage(unwrapSource(source), sx, sy, sw, sh, 0, 0, ow, oh);
        resolve(makeBitmap(canvas));
      };
      try {
        if (src instanceof G.Blob) {
          const url = G.URL.createObjectURL(src), img = new G.Image();
          img.onload = () => { G.URL.revokeObjectURL(url); try { draw(img); } catch (e) { reject(e); } };
          img.onerror = () => { G.URL.revokeObjectURL(url); reject(new DOMException("The image cannot be decoded", "InvalidStateError")); };
          img.src = url;
        } else if (G.HTMLImageElement && src instanceof G.HTMLImageElement && !src.complete) {
          src.addEventListener("load", () => { try { draw(src); } catch (e) { reject(e); } }, { once: true });
          src.addEventListener("error", () => reject(new DOMException("The image cannot be decoded", "InvalidStateError")), { once: true });
        } else draw(src);
      } catch (e) { reject(e); }
    });
  });
  class OffscreenCanvas extends EventTarget {
    constructor(w, h) {
      super();
      this._canvas = newCanvas(w >>> 0, h >>> 0);
    }
    get width() { return this._canvas.width; } set width(v) { this._canvas.width = v; }
    get height() { return this._canvas.height; } set height(v) { this._canvas.height = v; }
    getContext(kind, options) {
      const ctx = this._canvas.getContext(kind, options);
      if (ctx && !Object.prototype.hasOwnProperty.call(ctx, "canvas"))
        Object.defineProperty(ctx, "canvas", { value: this, configurable: true });
      return ctx;
    }
    transferToImageBitmap() {
      const copy = newCanvas(this.width, this.height);
      if (this.width && this.height) copy.getContext("2d").drawImage(this._canvas, 0, 0);
      const ctx = this._canvas.getContext("2d");
      if (ctx) ctx.clearRect(0, 0, this.width, this.height);
      return makeBitmap(copy);
    }
    convertToBlob(options) {
      return new Promise((resolve) => this._canvas.toBlob(resolve, options && options.type));
    }
  }
  def("OffscreenCanvas", OffscreenCanvas);
  if (G.CanvasRenderingContext2D) def("OffscreenCanvasRenderingContext2D", G.CanvasRenderingContext2D);
  helpers.offscreenFor = (canvas) => { const o = Object.create(OffscreenCanvas.prototype); o._canvas = canvas; return o; };
  if (G.CanvasRenderingContext2D) {
    const proto = G.CanvasRenderingContext2D.prototype;
    const draw = proto.drawImage, pattern = proto.createPattern;
    Object.defineProperty(proto, "drawImage", { value: function drawImage(image, ...rest) {
      if (image instanceof ImageData) throw new TypeError("drawImage: an ImageData is not an image source");
      return draw.call(this, unwrapSource(image), ...rest);
    }, writable: true, configurable: true });
    Object.defineProperty(proto, "createPattern", { value: function createPattern(image, repetition) {
      return pattern.call(this, unwrapSource(image), repetition);
    }, writable: true, configurable: true });
  }

  // ---- URLPattern (src/script/urlpattern.js), evaluated the first time a
  // script uses it
  {
    let module = null;
    helpers.urlPattern = () => module || (module = $host.urlPatternModule()($host));
    if (!Object.prototype.hasOwnProperty.call(G, "URLPattern"))
      defGetter("URLPattern", () => { const U = helpers.urlPattern().URLPattern; def("URLPattern", U); return U; });
  }

  // ---- IndexedDB (src/script/indexeddb.js), evaluated the first time a
  // script uses one of its names
  {
    const names = ["indexedDB", "IDBFactory", "IDBDatabase", "IDBTransaction", "IDBObjectStore", "IDBIndex", "IDBCursor",
                   "IDBCursorWithValue", "IDBKeyRange", "IDBRequest", "IDBOpenDBRequest", "IDBRecord", "IDBVersionChangeEvent", "DOMStringList"];
    const getters = new Map();
    let module = null;
    const load = () => {
      if (!module) {
        module = $host.idbModule()($host, {
          DOMException, EventTarget, structuredClone: G.structuredClone, Blob, File, FileList,
          fileList: helpers.fileList, cryptoKeySlots: helpers.cryptoKeySlots, makeCryptoKey: helpers.makeCryptoKey,
          platformParts: helpers.platformParts, platformMake: helpers.platformMake,
        });
        module.IDBVersionChangeEvent = G.IDBVersionChangeEvent;
        for (const name of names) {
          const d = Object.getOwnPropertyDescriptor(G, name);
          if (d && d.get === getters.get(name)) {
            // (indexedDB, a readonly attribute, keeps its getter)
            if (name !== "indexedDB") def(name, module[name]);
          }
        }
      }
      return module;
    };
    for (const name of names) {
      if (name === "IDBVersionChangeEvent" && !G.IDBVersionChangeEvent) continue;
      if (name !== "indexedDB" && name !== "IDBVersionChangeEvent" && Object.prototype.hasOwnProperty.call(G, name)) continue;
      const get = () => load()[name];
      getters.set(name, get);
      if (name === "indexedDB")
        Object.defineProperty(G, name, Object.assign(
          Object.getOwnPropertyDescriptor({ get indexedDB() {
            // (WebIDL: on anything but a window, the getter throws)
            if (this != null && this !== G && Object.prototype.toString.call(this) !== "[object Window]")
              throw new TypeError("Illegal invocation");
            return load().indexedDB;
          } }, "indexedDB"),
          { configurable: true, enumerable: true }));
      else if (name !== "IDBVersionChangeEvent") defGetter(name, get);
    }
  }

  // ---- the Navigation API (src/script/navigation.lisp keeps the entries
  // and fires the navigate event through helpers.navFire)
  if ($host.navCurrent) {
    const navToken = {};
    const entryObjects = new Map();          // id -> NavigationHistoryEntry
    const entryFor = (id) => {
      if (id === null || id === undefined || id === "") return null;
      let e = entryObjects.get(id);
      if (!e) { e = new NavigationHistoryEntry(navToken, id); entryObjects.set(id, e); }
      return e;
    };
    class NavigationHistoryEntry extends EventTarget {
      constructor(token, id) {
        if (token !== navToken) throw new TypeError("Illegal constructor");
        super();
        this._id = id;
      }
      get url() {
        if (!$host.navActive()) return "";
        const i = $host.navInfo(this._id);
        return i ? i[0] : null;
      }
      get key() { const i = $host.navInfo(this._id); return i ? i[1] : ""; }
      get id() { const i = $host.navInfo(this._id); return i ? i[2] : ""; }
      get index() { const i = $host.navInfo(this._id); return i ? i[3] : -1; }
      get sameDocument() { const i = $host.navInfo(this._id); return i ? i[4] : false; }
      getState() { return $host.navGetState(this._id); }
    }
    handlers(NavigationHistoryEntry, ["dispose"]);
    class NavigationDestination {
      constructor(token, url, key, id, index, sameDocument, getState) {
        if (token !== navToken) throw new TypeError("Illegal constructor");
        this._url = url; this._key = key; this._id = id; this._index = index;
        this._sameDocument = sameDocument; this._getState = getState;
      }
      get url() { return this._url; }
      // (the entry of a traversal: its key and id, while the document is
      // fully active; its index, while it is in the entries)
      get key() { return $host.navActive() ? this._key : ""; }
      get id() { return $host.navActive() ? this._id : ""; }
      get index() {
        if (this._id === "" || !$host.navActive()) return -1;
        const i = $host.navInfo(this._id);
        return i ? i[3] : -1;
      }
      get sameDocument() { return this._sameDocument; }
      getState() { return this._getState(); }
    }
    class NavigationTransition {
      constructor(token, type, from, to, finished, committed) {
        if (token !== navToken) throw new TypeError("Illegal constructor");
        this._type = type; this._from = from; this._to = to; this._finished = finished; this._committed = committed;
      }
      get navigationType() { return this._type; }
      get from() { return this._from; }
      get to() { return this._to; }
      get finished() { return this._finished; }
      get committed() { return this._committed; }
    }
    class NavigationActivation {
      constructor(token, from, entry, type) {
        if (token !== navToken) throw new TypeError("Illegal constructor");
        this._from = from; this._entry = entry; this._type = type;
      }
      get from() { return this._from; }
      get entry() { return this._entry; }
      get navigationType() { return this._type; }
    }
    class NavigationCurrentEntryChangeEvent extends Event {
      constructor(type, init) {
        if (arguments.length < 2) throw new TypeError("Failed to construct 'NavigationCurrentEntryChangeEvent': 2 arguments required, but only " + arguments.length + " present.");
        if (init === null || typeof init !== "object" || !(init.from instanceof NavigationHistoryEntry))
          throw new TypeError("Failed to construct 'NavigationCurrentEntryChangeEvent': required member from is undefined.");
        super(type, init);
        this._from = init.from;
        this._type = init.navigationType === undefined || init.navigationType === null ? null : navTypeOf(init.navigationType);
      }
      get from() { return this._from; }
      get navigationType() { return this._type; }
    }
    const navTypes = ["push", "replace", "reload", "traverse"];
    const navTypeOf = (v) => {
      const s = String(v);
      if (!navTypes.includes(s)) throw new TypeError("The provided value '" + s + "' is not a valid enum value of type NavigationType.");
      return s;
    };
    // the state of a NavigateEvent that scripts do not see
    const eventStates = new WeakMap();
    const isDispatching = (e) => e.eventPhase !== 0;
    class NavigateEvent extends Event {
      constructor(type, init) {
        if (arguments.length < 2) throw new TypeError("Failed to construct 'NavigateEvent': 2 arguments required, but only " + arguments.length + " present.");
        if (init === null || typeof init !== "object") throw new TypeError("Failed to construct 'NavigateEvent': The provided value is not of type 'NavigateEventInit'.");
        if (!(init.destination instanceof NavigationDestination)) throw new TypeError("Failed to construct 'NavigateEvent': required member destination is undefined.");
        if (!(init.signal instanceof AbortSignal)) throw new TypeError("Failed to construct 'NavigateEvent': required member signal is undefined.");
        super(type, init);
        this._type = init.navigationType === undefined ? "push" : navTypeOf(init.navigationType);
        this._destination = init.destination;
        this._canIntercept = !!init.canIntercept;
        this._userInitiated = !!init.userInitiated;
        this._hashChange = !!init.hashChange;
        this._signal = init.signal;
        this._formData = init.formData === undefined ? null : init.formData;
        this._download = init.downloadRequest === undefined ? null : init.downloadRequest;
        this._info = init.info;
        this._uaTransition = !!init.hasUAVisualTransition;
        this._source = init.sourceElement === undefined ? null : init.sourceElement;
        eventStates.set(this, { state: "none", handlers: [], precommit: [], precommitPhase: false,
                                focusReset: undefined, scroll: undefined });
      }
      get navigationType() { return this._type; }
      get destination() { return this._destination; }
      get canIntercept() { return this._canIntercept; }
      get userInitiated() { return this._userInitiated; }
      get hashChange() { return this._hashChange; }
      get signal() { return this._signal; }
      get formData() { return this._formData; }
      get downloadRequest() { return this._download; }
      get info() { return this._info; }
      get hasUAVisualTransition() { return this._uaTransition; }
      get sourceElement() { return this._source; }
      intercept(options = {}) {
        const st = eventStates.get(this);
        sharedChecks(this);
        if (!this._canIntercept) throw new DOMException("Failed to execute 'intercept' on 'NavigateEvent': A navigation with URL '" + this._destination.url + "' cannot be intercepted by in a window with origin '" + G.location.origin + "' and URL '" + G.location.href + "'.", "SecurityError");
        if (!isDispatching(this)) throw new DOMException("Failed to execute 'intercept' on 'NavigateEvent': intercept() may only be called while the navigate event is being dispatched.", "InvalidStateError");
        if (options === null || options === undefined) options = {};
        const handler = options.handler;
        if (handler !== undefined && typeof handler !== "function") throw new TypeError("Failed to execute 'intercept' on 'NavigateEvent': The provided value is not a function.");
        const precommit = options.precommitHandler;
        if (precommit !== undefined) {
          if (typeof precommit !== "function") throw new TypeError("Failed to execute 'intercept' on 'NavigateEvent': The provided value is not a function.");
          if (!this.cancelable) throw new DOMException("Failed to execute 'intercept' on 'NavigateEvent': Cannot use precommitHandler for non-cancelable navigations.", "InvalidStateError");
          st.precommit.push(precommit);
        }
        if (handler !== undefined) st.handlers.push(handler);
        if (options.focusReset !== undefined) {
          const v = String(options.focusReset);
          if (v !== "after-transition" && v !== "manual") throw new TypeError("The provided value '" + v + "' is not a valid enum value of type NavigationFocusReset.");
          st.focusReset = v;
        }
        if (options.scroll !== undefined) {
          const v = String(options.scroll);
          if (v !== "after-transition" && v !== "manual") throw new TypeError("The provided value '" + v + "' is not a valid enum value of type NavigationScrollBehavior.");
          st.scroll = v;
        }
        st.state = "intercepted";
      }
      scroll() {
        const st = eventStates.get(this);
        sharedChecks(this);
        if (st.state !== "committed") throw new DOMException("Failed to execute 'scroll' on 'NavigateEvent': scroll() must be called after commit() and may not be called more than once.", "InvalidStateError");
        processScroll(this, st);
      }
    }
    // NavigationPrecommitController: what a precommitHandler gets
    class NavigationPrecommitController {
      constructor(token, event, tracker) {
        if (token !== navToken) throw new TypeError("Illegal constructor");
        this._event = event; this._tracker = tracker;
      }
      redirect(url, options = {}) {
        const e = this._event, st = eventStates.get(e);
        const fail = (m) => new DOMException("Failed to execute 'redirect' on 'NavigationPrecommitController': " + m, "InvalidStateError");
        if (!$host.navActive()) throw fail("The document is not fully active.");
        if (!st.precommitPhase) throw fail("redirect() may only be called before the navigation commits.");
        if (e._type === "reload" || e._type === "traverse") throw fail("redirect() cannot be called for a " + e._type + " navigation.");
        url = String(url);
        const resolved = $host.navResolve(url);
        if (resolved === null) throw new DOMException("Failed to execute 'redirect' on 'NavigationPrecommitController': Invalid URL '" + url + "'.", "SyntaxError");
        if (!$host.navRewritable(resolved)) throw new DOMException("Failed to execute 'redirect' on 'NavigationPrecommitController': A navigation with URL '" + resolved + "' cannot be redirected to in a document with URL '" + G.location.href + "'.", "SecurityError");
        if (options === null || options === undefined) options = {};
        let history = "auto";
        if (options.history !== undefined) {
          history = String(options.history);
          if (!["auto", "push", "replace"].includes(history))
            throw new TypeError("The provided value '" + history + "' is not a valid enum value of type NavigationHistoryBehavior.");
        }
        let state, hasState = false;
        if (options.state !== undefined) { state = $host.navSerialize(options.state); hasState = true; }
        const t = this._tracker;
        if (hasState) {
          // (a navigation that no method of navigation started keeps none)
          if (t) { t.state = state; t.hasState = true; }
          e._destination._getState = () => $host.navSerialize(state);
        }
        if (options.info !== undefined) { e._info = options.info; if (t) t.info = options.info; }
        if (history !== "auto") e._type = history;
        e._destination._url = resolved;
      }
      addHandler(handler) {
        const st = eventStates.get(this._event);
        if (!$host.navActive()) throw new DOMException("Failed to execute 'addHandler' on 'NavigationPrecommitController': The document is not fully active.", "InvalidStateError");
        if (!st.precommitPhase) throw new DOMException("Failed to execute 'addHandler' on 'NavigationPrecommitController': addHandler() may only be called before the navigation commits.", "InvalidStateError");
        if (typeof handler !== "function") throw new TypeError("Failed to execute 'addHandler' on 'NavigationPrecommitController': The provided value is not a function.");
        st.handlers.push(handler);
      }
    }
    const sharedChecks = (e) => {
      if (!$host.navActive()) throw new DOMException("The document is not fully active.", "InvalidStateError");
      if (!e.isTrusted) throw new DOMException("intercept() may only be called on a trusted event.", "SecurityError");
      if (e.defaultPrevented) throw new DOMException("intercept() may not be called on a canceled event.", "InvalidStateError");
    };
    const processScroll = (e, st) => {
      st.state = "scrolled";
      $host.navScroll(e._type, e._destination._url);
    };
    const finishEvent = (e, didFulfill) => {
      const st = eventStates.get(e);
      if (!st || st.state === "none" || st.state === "finished") { if (st) st.state = "finished"; return; }
      // potentially reset the focus
      // (unless the focus moved during the navigation: HTML, potentially
      // reset the focus)
      if ((st.state === "committed" || st.state === "scrolled") && st.focusReset !== "manual" && $host.navActive()
          && $host.navFocusChanges() === st.focusChanges)
        $host.navFocusReset();
      if (didFulfill && st.state === "committed" && st.scroll !== "manual") processScroll(e, st);
      st.state = "finished";
    };

    // the navigation API method trackers: the promises that navigate(),
    // reload(), traverseTo() ... return
    const makeTracker = (info, state) => {
      const committed = deferred(), finished = deferred();
      markHandled(finished.promise);
      return { info, state, hasState: false, key: null, entry: null, committed, finished, finishedValue: false };
    };
    const trackerResult = (t) => ({ committed: t.committed.promise, finished: t.finished.promise });
    const earlyError = (error) => {
      const committed = rejected(error), finished = rejected(error);
      markHandled(committed); markHandled(finished);
      return { committed, finished };
    };
    let upcoming = null;                     // the upcoming non-traverse tracker
    const traverseTrackers = new Map();      // key -> tracker
    let ongoingTracker = null;
    let ongoingEvent = null;
    // (a navigation to another document after its navigate event, until
    // the document goes: window.stop() aborts it)
    let crossDocument = null;
    let ongoingController = null;
    let transition = null;
    let theNavigation = null;
    const cleanUp = (t) => {
      if (ongoingTracker === t) ongoingTracker = null;
      else if (t && t.key !== null) traverseTrackers.delete(t.key);
      else if (upcoming === t) upcoming = null;
    };
    const committedTo = (t, entry) => {
      t.entry = entry;
      t.committed.resolve(entry);
      if (t.finishedValue) { t.finished.resolve(entry); cleanUp(t); }
    };
    const resolveFinished = (t) => {
      if (t.entry) { t.finished.resolve(t.entry); cleanUp(t); }
      else t.finishedValue = true;
    };
    const rejectFinished = (t, error) => {
      // (one that committed while currententrychange is dispatched)
      if (t.committing) { t.committing = false; t.committed.resolve(t.entry); }
      else t.committed.reject(error);
      t.finished.reject(error);
      cleanUp(t);
    };
    // (OURS: the browser made ERROR (an abort), not a script: as Chrome,
    // its place is the document)
    const fireNavError = (nav, error, ours) => {
      let info = ["", "", 0, 0];
      if (ours) info = [String(error), String(G.location.href), 0, 0];
      else try { info = $host.navErrorInfo(error); } catch (e) { }
      const ev = new G.ErrorEvent("navigateerror", { error, message: info[0], filename: info[1], lineno: info[2], colno: info[3] });
      $host.navDispatch(nav, ev);
    };
    const abortOngoing = (nav, error) => {
      const event = ongoingEvent;
      if (!event) return;
      const ours = !error;
      error = error || new DOMException("Navigation was aborted", "AbortError");
      ongoingEvent = null;
      const controller = ongoingController;
      ongoingController = null;
      // (taken now: a listener of abort may start another navigation)
      const tracker = ongoingTracker;
      ongoingTracker = null;
      if (isDispatching(event)) $host.navCancel(event);
      controller.abort(error);
      finishEvent(event, false);
      fireNavError(nav, error, ours);
      if (tracker) rejectFinished(tracker, error);
      if (transition) { transition._finishedDeferred.reject(error); transition = null; }
    };
    // the navigation to another document after its navigate event is
    // aborted (window.stop(), another navigation, the frame removed)
    const abortCrossDocument = (nav) => {
      const pending = crossDocument;
      crossDocument = null;
      if (!pending) return;
      const error = new DOMException("Navigation was aborted", "AbortError");
      pending.controller.abort(error);
      fireNavError(nav, error, true);
      // (as Chrome, the promises of the method are rejected later, from a
      // task: the navigation is stopped away from the document)
      const tracker = pending.tracker;
      if (tracker) $host.queueTask(() => rejectFinished(tracker, error));
    };
    const disabled = () => $host.navCurrent() === null;

    class Navigation extends EventTarget {
      constructor(token) {
        if (token !== navToken) throw new TypeError("Illegal constructor");
        super();
      }
      entries() {
        if (!$host.navActive()) return [];
        return $host.navEntries().map(entryFor);
      }
      get currentEntry() { return entryFor($host.navCurrent()); }
      updateCurrentEntry(options) {
        if (options === null || typeof options !== "object" || !("state" in options))
          throw new TypeError("Failed to execute 'updateCurrentEntry' on 'Navigation': required member state is undefined.");
        const current = this.currentEntry;
        if (!current || !$host.navActive()) throw new DOMException("Failed to execute 'updateCurrentEntry' on 'Navigation': updateCurrentEntry() cannot be called when navigation.currentEntry is null.", "InvalidStateError");
        const state = $host.navSerialize(options.state);
        $host.navSetState(state);
        $host.navDispatch(this, new NavigationCurrentEntryChangeEvent("currententrychange", { navigationType: null, from: current }));
      }
      get transition() { return transition; }
      get activation() {
        const a = $host.navActivation();
        if (!a) return null;
        const from = entryFor(a[0]), entry = entryFor(a[1]);
        if (!this._activation || this._activation._from !== from || this._activation._entry !== entry || this._activation._type !== a[2])
          this._activation = new NavigationActivation(navToken, from, entry, a[2]);
        return this._activation;
      }
      get canGoBack() {
        if (disabled()) return false;
        const current = this.currentEntry;
        return current.index > 0;
      }
      get canGoForward() {
        if (disabled()) return false;
        const current = this.currentEntry;
        return current.index !== -1 && current.index < $host.navEntries().length - 1;
      }
      navigate(url, options = {}) {
        if (options === null || options === undefined) options = {};
        url = String(url);
        const history = options.history === undefined ? "auto" : String(options.history);
        if (!["auto", "push", "replace"].includes(history))
          throw new TypeError("The provided value '" + history + "' is not a valid enum value of type NavigationHistoryBehavior.");
        const resolvedURL = $host.navResolve(url);
        if (resolvedURL === null) return earlyError(new DOMException("Failed to execute 'navigate' on 'Navigation': Invalid URL '" + url + "'.", "SyntaxError"));
        if (/^javascript:/i.test(resolvedURL)) return earlyError(new DOMException("Failed to execute 'navigate' on 'Navigation': A navigation with URL '" + resolvedURL + "' cannot be performed with navigate().", "NotSupportedError"));
        if (history === "push" && $host.navMustReplace(resolvedURL))
          return earlyError(new DOMException("Failed to execute 'navigate' on 'Navigation': A \"push\" navigation was explicitly requested, but only a \"replace\" navigation is possible when navigating to " + resolvedURL + ".", "NotSupportedError"));
        const hasState = options.state !== undefined;
        let state;
        if (hasState) {
          try { state = $host.navSerialize(options.state); } catch (e) { return earlyError(e); }
        }
        if (!$host.navActive() || $host.navUnloading()) return earlyError(new DOMException("Failed to execute 'navigate' on 'Navigation': Cannot navigate in a detached window.", "InvalidStateError"));
        const tracker = makeTracker(options.info, hasState ? state : undefined);
        tracker.hasState = hasState;
        if (!disabled()) upcoming = tracker;
        $host.navNavigate(resolvedURL, history, hasState, state);
        if (upcoming === tracker) {
          upcoming = null;
          return earlyError(new DOMException("Navigation was aborted", "AbortError"));
        }
        return trackerResult(tracker);
      }
      reload(options = {}) {
        if (options === null || options === undefined) options = {};
        const hasState = options.state !== undefined;
        let state;
        if (hasState) {
          try { state = $host.navSerialize(options.state); } catch (e) { return earlyError(e); }
        }
        if (!$host.navActive() || $host.navUnloading()) return earlyError(new DOMException("Failed to execute 'reload' on 'Navigation': Cannot navigate in a detached window.", "InvalidStateError"));
        const tracker = makeTracker(options.info, hasState ? state : undefined);
        tracker.hasState = hasState;
        if (!disabled()) upcoming = tracker;
        $host.navReload(hasState, state);
        if (upcoming === tracker) {
          upcoming = null;
          return earlyError(new DOMException("Navigation was aborted", "AbortError"));
        }
        return trackerResult(tracker);
      }
      traverseTo(key, options = {}) {
        key = String(key);
        if (options === null || options === undefined) options = {};
        if (!$host.navActive() || $host.navUnloading() || disabled()) return earlyError(new DOMException("Failed to execute 'traverseTo' on 'Navigation': Invalid state.", "InvalidStateError"));
        const current = this.currentEntry;
        if (!this.entries().some((e) => e.key === key))
          return earlyError(new DOMException("Failed to execute 'traverseTo' on 'Navigation': Invalid key", "InvalidStateError"));
        return traverseToKey(key, options.info, current);
      }
      back(options = {}) {
        if (options === null || options === undefined) options = {};
        if (!$host.navActive() || $host.navUnloading() || disabled()) return earlyError(new DOMException("Failed to execute 'back' on 'Navigation': Invalid state.", "InvalidStateError"));
        const entries = this.entries(), i = this.currentEntry.index;
        if (i <= 0) return earlyError(new DOMException("Failed to execute 'back' on 'Navigation': Cannot go back", "InvalidStateError"));
        return traverseToKey(entries[i - 1].key, options.info, this.currentEntry);
      }
      forward(options = {}) {
        if (options === null || options === undefined) options = {};
        if (!$host.navActive() || $host.navUnloading() || disabled()) return earlyError(new DOMException("Failed to execute 'forward' on 'Navigation': Invalid state.", "InvalidStateError"));
        const entries = this.entries(), i = this.currentEntry.index;
        if (i < 0 || i >= entries.length - 1) return earlyError(new DOMException("Failed to execute 'forward' on 'Navigation': Cannot go forward", "InvalidStateError"));
        return traverseToKey(entries[i + 1].key, options.info, this.currentEntry);
      }
    }
    const traverseToKey = (key, info, current) => {
      if (current.key === key) {
        const entry = current;
        return { committed: newResolved(entry), finished: newResolved(entry) };
      }
      const existing = traverseTrackers.get(key);
      if (existing) return trackerResult(existing);
      const tracker = makeTracker(info, undefined);
      tracker.key = key;
      traverseTrackers.set(key, tracker);
      if ($host.navTraverse(key) === "forbidden") {
        // (HTML: a navigable that the traversal changes is one that this
        // document is not allowed by sandboxing to navigate)
        traverseTrackers.delete(key);
        rejectFinished(tracker, new DOMException("Failed to execute 'traverseTo' on 'Navigation': Navigation is not allowed", "SecurityError"));
      }
      return trackerResult(tracker);
    };
    handlers(Navigation, ["navigate", "navigatesuccess", "navigateerror", "currententrychange"]);
    def("Navigation", Navigation);
    def("NavigationHistoryEntry", NavigationHistoryEntry);
    def("NavigationDestination", NavigationDestination);
    def("NavigationTransition", NavigationTransition);
    def("NavigationActivation", NavigationActivation);
    def("NavigationCurrentEntryChangeEvent", NavigationCurrentEntryChangeEvent);
    def("NavigateEvent", NavigateEvent);
    def("NavigationPrecommitController", NavigationPrecommitController);
    const theNav = () => theNavigation || (theNavigation = new Navigation(navToken));
    defGetter("navigation", theNav);

    // a navigation of the document (navigation.lisp: NAVIGATION-FIRE):
    // "continue", "intercept" (the scripts took it over) or "cancel"
    helpers.navFire = (type, url, key, id, index, sameDocument, cancelable, canIntercept, userInitiated,
                       hashChange, formData, download, source, classicState, stateId) => {
      const nav = theNav();
      // (HTML, the inner navigate event firing algorithm; a listener of
      // navigateerror may start another, which is aborted in turn)
      // (the tracker of the method that asked for it is taken first: a
      // listener of the abort below may call another method)
      let tracker = null;
      if (type === "traverse") {
        tracker = traverseTrackers.get(key) || null;
        if (tracker) traverseTrackers.delete(key);
      } else {
        tracker = upcoming;
        upcoming = null;
      }
      const loading = crossDocument !== null;
      for (let i = 0; i < 100 && (ongoingEvent || crossDocument); i++) {
        abortOngoing(nav);
        abortCrossDocument(nav);
      }
      ongoingTracker = tracker;
      let getState;
      if (type === "traverse") getState = () => $host.navGetState(id);
      else if (tracker && tracker.hasState) { const s = tracker.state; getState = () => $host.navSerialize(s); }
      else if (type !== "traverse" && stateId !== null) getState = () => $host.navGetState(stateId);
      else getState = () => undefined;
      const destination = new NavigationDestination(navToken, url, type === "traverse" ? key : "", type === "traverse" ? id : "",
                                                    type === "traverse" ? index : -1, sameDocument, getState);
      const controller = new G.AbortController();
      const event = new NavigateEvent("navigate", {
        cancelable, navigationType: type, destination, canIntercept, userInitiated, hashChange,
        signal: controller.signal, formData, downloadRequest: download, info: tracker ? tracker.info : undefined,
        sourceElement: source,
      });
      const st = eventStates.get(event);
      ongoingEvent = event;
      ongoingController = controller;
      const notCanceled = $host.navDispatch(nav, event);
      if (!notCanceled) {
        if (!controller.signal.aborted) abortOngoing(nav);
        return "cancel";
      }
      if (ongoingEvent !== event) {
        // (another navigation started from a listener: this one was aborted)
        return st.state === "none" ? "continue" : "cancel";
      }
      const sameDocumentEnd = st.state !== "none" || sameDocument;
      const intercepted = st.state !== "none";
      if (intercepted) {
        // (a focus change from now on keeps the focus where it is at the end)
        st.focusChanges = $host.navFocusChanges();
        const finished = deferred();
        markHandled(finished.promise);
        transition = new NavigationTransition(navToken, type, nav.currentEntry, destination, finished.promise,
                                              tracker ? tracker.committed.promise : newResolved(undefined));
        transition._finishedDeferred = finished;
      }
      // the URL and the entry change (a traversal: navigation.lisp does it)
      const commit = () => {
        st.state = "committed";
        st.precommitPhase = false;
        const t = event._type, dest = event._destination._url;
        const hasState = !!(tracker && tracker.hasState);
        if (t === "push" || t === "replace") $host.navUpdate(dest, t, classicState, hasState, hasState ? tracker.state : undefined);
        else if (t === "reload") $host.navUpdate(dest, t, null, hasState, hasState ? tracker.state : undefined);
      };
      let run = null;
      if (sameDocumentEnd) {
        run = () => {
          if (ongoingEvent !== event) return;
          const promises = [];
          for (const h of st.handlers) {
            try { promises.push(resolved(h())); } catch (e) { promises.push(rejected(e)); }
          }
          if (promises.length === 0) promises.push(resolved(undefined));
          let remaining = promises.length, done = false;
          const success = () => {
            if (done || !$host.navActive() || controller.signal.aborted || ongoingEvent !== event) return;
            done = true;
            ongoingEvent = null; ongoingController = null;
            finishEvent(event, true);
            if (tracker) resolveFinished(tracker);
            if (ongoingTracker === tracker) ongoingTracker = null;
            $host.navDispatch(nav, new Event("navigatesuccess"));
            if (transition) { transition._finishedDeferred.resolve(undefined); transition = null; }
          };
          const failure = (reason) => {
            if (done || !$host.navActive() || controller.signal.aborted || ongoingEvent !== event) return;
            done = true;
            ongoingEvent = null; ongoingController = null;
            finishEvent(event, false);
            controller.abort(reason);
            fireNavError(nav, reason);
            if (tracker) rejectFinished(tracker, reason);
            if (ongoingTracker === tracker) ongoingTracker = null;
            if (transition) { transition._finishedDeferred.reject(reason); transition = null; }
          };
          for (const p of promises) pthen(p, () => { if (--remaining === 0) success(); }, failure);
        };
      }
      if (intercepted && st.precommit.length > 0) {
        // the precommit handlers run first: the navigation commits once
        // they all fulfill (a traversal is done again then, without this
        // event: navTraverseCommit), and is aborted when one rejects
        st.precommitPhase = true;
        const pc = new NavigationPrecommitController(navToken, event, tracker);
        const promises = st.precommit.map((h) => {
          try { return resolved(h(pc)); } catch (e) { return rejected(e); }
        });
        let remaining = promises.length, done = false;
        const fulfilled = () => {
          if (done || ongoingEvent !== event || controller.signal.aborted || !$host.navActive()) return;
          done = true;
          if (type === "traverse") {
            st.state = "committed";
            st.precommitPhase = false;
            st.run = run;
            $host.navTraverseCommit(key);
          } else {
            commit();
            run();
          }
        };
        const failed = (reason) => {
          if (done || ongoingEvent !== event || controller.signal.aborted) return;
          done = true;
          st.precommitPhase = false;
          abortOngoing(nav, reason);
        };
        for (const p of promises) pthen(p, () => { if (--remaining === 0) fulfilled(); }, failed);
        return type === "traverse" ? "defer" : "intercept";
      }
      if (intercepted) {
        if (type === "traverse") st.state = "committed";
        else commit();
      }
      if (sameDocumentEnd) {
        // (a traversal, and a navigation that was not intercepted, commit
        // after the event: then, helpers.navCommitted)
        if (type === "traverse" || !intercepted) st.run = run;
        else run();
      } else {
        // (to another document: the promises never settle, unless
        // window.stop() aborts it)
        if (tracker) {
          cleanUp(tracker);
          if (ongoingTracker === tracker) ongoingTracker = null;
        }
        // (a 204 or 205 response, or one to save as a file, ends it
        // later without a document: nothing more happens then)
        if (!intercepted) crossDocument = { controller, tracker };
        // (HTML: a download that a link asked for ends the navigation, which
        // was aborted)
        if (!intercepted && download !== null) abortCrossDocument(nav);
      }
      // (a navigation that the scripts took over stops the load of the
      // one it aborted: that document does not come)
      if (loading && intercepted) $host.navStopLoad();
      if (!sameDocumentEnd) { ongoingEvent = null; ongoingController = null; }
      return intercepted ? "intercept" : "continue";
    };
    // window.stop(): the navigation in progress is aborted
    helpers.navStop = () => {
      if (ongoingEvent) { abortOngoing(theNav()); return; }
      if (crossDocument) { $host.navStopLoad(); abortCrossDocument(theNav()); }
    };
    // the traversal to KEY that traverseTo() asked for was canceled by the
    // navigate event of the top-level document (navigation.lisp,
    // TRAVERSAL-CANCELED): its promises are rejected, from a task
    helpers.navTraverseCanceled = (key) => {
      const tracker = traverseTrackers.get(key);
      if (!tracker) return;
      traverseTrackers.delete(key);
      const error = new DOMException("Navigation was aborted", "AbortError");
      $host.queueTask(() => rejectFinished(tracker, error));
    };
    // the document is left for another and kept (the back/forward cache):
    // the navigation that left it is over (its promises never settle)
    helpers.navLeft = () => { crossDocument = null; };
    // the frame is removed (HTML, inform the navigation API about child
    // navigable destruction): the ongoing navigation is aborted, and the
    // promises of the methods that wait are rejected
    helpers.navDetached = () => {
      const nav = theNav();
      if (ongoingEvent) abortOngoing(nav);
      abortCrossDocument(nav);
      const error = new DOMException("Navigation was aborted", "AbortError");
      if (upcoming) rejectFinished(upcoming, error);
      for (const t of [...traverseTrackers.values()]) rejectFinished(t, error);
    };
    // dispose, once, at the entries with the ids DISPOSED that went
    const disposedIds = new Set();
    const disposeEntries = (disposed) => {
      for (const id of disposed) {
        const e = entryObjects.get(id);
        if (e && !disposedIds.has(id)) {
          disposedIds.add(id);
          $host.navDispatch(e, new Event("dispose"));
        }
      }
      // (a traversal whose entry went is aborted: before its navigate event)
      if (disposed.length > 0 && traverseTrackers.size > 0) {
        const keys = new Set(theNav().entries().map((e) => e.key));
        for (const [key, t] of [...traverseTrackers]) {
          if (!keys.has(key)) {
            traverseTrackers.delete(key);
            rejectFinished(t, new DOMException("Navigation was aborted", "AbortError"));
          }
        }
      }
    };
    // entries that a navigation elsewhere removed (a frame's push)
    helpers.navDispose = disposeEntries;
    // the document came back from the back/forward cache: the entries that
    // it knew and that went meanwhile
    helpers.navDisposeGone = () => {
      const live = new Set(theNav().entries().map((e) => e.id));
      disposeEntries([...entryObjects.keys()].filter((id) => !live.has(id)));
    };
    // the current entry changed within the document: the promise of the
    // method, currententrychange, then dispose for the entries that went
    helpers.navCommitted = (type, fromId, disposed) => {
      const nav = theNav();
      const current = nav.currentEntry;
      // (as Chrome, the committed promise is resolved after
      // currententrychange: its listeners do not see it settle before the
      // handlers start)
      const tracker = ongoingTracker;
      const from = entryFor(fromId);
      if (tracker && current) { tracker.entry = current; tracker.committing = true; }
      if (from) $host.navDispatch(nav, new NavigationCurrentEntryChangeEvent("currententrychange", { navigationType: type, from }));
      if (tracker && tracker.committing) { tracker.committing = false; committedTo(tracker, current); }
      disposeEntries(disposed);
      if (ongoingEvent) {
        const st = eventStates.get(ongoingEvent);
        if (st && st.run) { const run = st.run; st.run = null; run(); }
      }
    };
  }

  // ---- Location: its members are [LegacyUnforgeable], own properties of
  // the instance that cannot be configured; its prototype keeps none of
  // them.  HTML adds valueOf (Object.prototype.valueOf) and
  // Symbol.toPrimitive (undefined), also non-configurable.
  if (typeof G.Location === "function" && G.location instanceof G.Location) {
    const P = G.Location.prototype, loc = G.location;
    for (const k of Reflect.ownKeys(P)) {
      if (k === "constructor" || k === Symbol.toStringTag) continue;
      const d = Object.getOwnPropertyDescriptor(P, k);
      d.enumerable = true;
      d.configurable = false;
      if ("value" in d) d.writable = false;
      Object.defineProperty(loc, k, d);
      delete P[k];
    }
    for (const [k, value] of [["valueOf", Object.prototype.valueOf], [Symbol.toPrimitive, undefined]])
      Object.defineProperty(loc, k, { value, writable: false, enumerable: false, configurable: false });
  }

  return helpers;
})
