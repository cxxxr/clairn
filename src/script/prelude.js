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
  helpers.timeRanges = () => ({ length: 0, start() { throw new DOMException("", "IndexSizeError"); }, end() { throw new DOMException("", "IndexSizeError"); } });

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
  class DOMPoint {
    constructor(x = 0, y = 0, z = 0, w = 1) { this.x = x; this.y = y; this.z = z; this.w = w; }
    static fromPoint(p = {}) { return new DOMPoint(p.x, p.y, p.z, p.w); }
  }
  def("DOMPoint", DOMPoint);
  def("DOMPointReadOnly", DOMPoint);

  helpers.mediaList = (text) => ({
    mediaText: text, length: text ? 1 : 0, item(i) { return i === 0 && text ? text : null; },
    appendMedium: noop, deleteMedium: noop, toString() { return text; },
  });
  helpers.styleSheetList = (sheets) => { sheets.item = (i) => sheets[i] || null; return sheets; };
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
  helpers.canvasContext = (canvas) => {
    const gradient = { addColorStop: noop };
    const ctx = {
      canvas, fillStyle: "#000000", strokeStyle: "#000000", lineWidth: 1, font: "10px sans-serif",
      globalAlpha: 1, globalCompositeOperation: "source-over", textAlign: "start", textBaseline: "alphabetic",
      lineCap: "butt", lineJoin: "miter", miterLimit: 10, shadowBlur: 0, shadowColor: "rgba(0, 0, 0, 0)",
      imageSmoothingEnabled: true,
      measureText(text) { return { width: String(text).length * 6, actualBoundingBoxAscent: 8, actualBoundingBoxDescent: 2, actualBoundingBoxLeft: 0, actualBoundingBoxRight: String(text).length * 6 }; },
      getImageData(x, y, w, h) { return { width: w, height: h, data: new Uint8ClampedArray(Math.max(0, w * h * 4)) }; },
      createImageData(w, h) { return { width: w, height: h, data: new Uint8ClampedArray(Math.max(0, w * h * 4)) }; },
      createLinearGradient() { return gradient; }, createRadialGradient() { return gradient; },
      createConicGradient() { return gradient; }, createPattern() { return null; },
      getLineDash() { return []; }, isPointInPath() { return false; }, isPointInStroke() { return false; },
      getTransform() { return { a: 1, b: 0, c: 0, d: 1, e: 0, f: 0 }; },
      getContextAttributes() { return { alpha: true }; },
    };
    for (const m of ["fillRect", "clearRect", "strokeRect", "beginPath", "closePath", "moveTo", "lineTo",
      "bezierCurveTo", "quadraticCurveTo", "arc", "arcTo", "ellipse", "rect", "roundRect", "fill", "stroke",
      "clip", "save", "restore", "scale", "rotate", "translate", "transform", "setTransform",
      "resetTransform", "drawImage", "putImageData", "fillText", "strokeText", "setLineDash", "reset"])
      ctx[m] = noop;
    return ctx;
  };

  // ---- events of plain objects
  const EventTarget = G.EventTarget;
  const Event = G.Event;
  const handlers = (C, types) => $host.setHandlers(C.prototype, types);
  const fire = (target, type, init, EventClass) => target.dispatchEvent(new (EventClass || Event)(type, init));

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
    static createObjectURL(blob) { const u = "blob:" + G.location.origin + "/" + G.crypto.randomUUID(); blobURLs.set(u, blob); return u; }
    static revokeObjectURL(u) { blobURLs.delete(u); }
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
  const toBytes = (part) => {
    if (part instanceof Blob) return part._bytes;
    if (part instanceof ArrayBuffer) return new Uint8Array(part);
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

  // a minimal ReadableStream over bytes that are all there
  const bytesStream = (bytes) => {
    let done = false;
    const reader = {
      read() { if (done) return Promise.resolve({ done: true, value: undefined }); done = true; return Promise.resolve({ done: bytes.length === 0, value: bytes.length ? bytes : undefined }); },
      cancel() { done = true; return Promise.resolve(); },
      releaseLock: noop, closed: Promise.resolve(),
    };
    return new ReadableStream(reader);
  };
  class ReadableStream {
    constructor(reader) { this._reader = reader && reader.read ? reader : { read: () => Promise.resolve({ done: true }), cancel: () => Promise.resolve(), releaseLock: noop, closed: Promise.resolve() }; this.locked = false; }
    getReader() { this.locked = true; return this._reader; }
    cancel() { return this._reader.cancel(); }
    async *[Symbol.asyncIterator]() { for (;;) { const r = await this._reader.read(); if (r.done) return; yield r.value; } }
  }
  def("ReadableStream", ReadableStream);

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
          if (type === "file") continue;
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
  helpers.formEntries = (form, submitter) => new FormData(form, submitter)._list.filter((p) => typeof p[1] === "string");

  // ---- Headers, Request, Response, fetch
  class Headers {
    constructor(init) {
      this._list = [];
      if (init instanceof Headers) this._list = init._list.map((p) => [p[0], p[1]]);
      else if (Array.isArray(init)) for (const p of init) this.append(p[0], p[1]);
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
    if (body instanceof URLSearchParams) return [body.toString(), "application/x-www-form-urlencoded;charset=UTF-8"];
    if (body instanceof FormData) {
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
    if (body instanceof Blob) return [body._bytes, body.type || null];
    if (body instanceof ArrayBuffer || ArrayBuffer.isView(body)) return [toBytes(body), null];
    if (body instanceof ReadableStream) return [null, null];
    return [String(body), "text/plain;charset=UTF-8"];
  };
  const bodyMixin = (C) => {
    Object.assign(C.prototype, {
      _consume() { if (this.bodyUsed) return Promise.reject(new TypeError("body stream already read")); this.bodyUsed = true; return Promise.resolve(this._bytes || new Uint8Array(0)); },
      arrayBuffer() { return this._consume().then((b) => b.slice().buffer); },
      bytes() { return this._consume().then((b) => b.slice()); },
      blob() { return this._consume().then((b) => new Blob([b], { type: this.headers.get("content-type") || "" })); },
      text() { return this._consume().then((b) => $host.decodeText(b, "utf-8")); },
      json() { return this.text().then(JSON.parse); },
      formData() { return this.text().then((t) => { const f = new FormData(); for (const [k, v] of $host.decodeForm(t)) f.append(k, v); return f; }); },
    });
    Object.defineProperty(C.prototype, "body", { get() { return this._bytes ? bytesStream(this._bytes) : null; }, configurable: true });
  };
  const bodyBytes = (b) => (b === null ? null : typeof b === "string" ? encoder.encode(b) : b);
  class Request {
    constructor(input, init = {}) {
      const from = input instanceof Request ? input : null;
      this.url = from ? from.url : $host.resolveURL(String(input));
      if (this.url === null) throw new TypeError("Failed to parse URL from " + input);
      this.method = String(init.method || (from ? from.method : "GET")).toUpperCase();
      this.headers = new Headers(init.headers || (from ? from.headers : undefined));
      this.credentials = init.credentials || (from ? from.credentials : "same-origin");
      this.mode = init.mode || (from ? from.mode : "cors");
      this.cache = init.cache || (from ? from.cache : "default");
      this.redirect = init.redirect || (from ? from.redirect : "follow");
      this.referrer = "about:client"; this.referrerPolicy = init.referrerPolicy || "";
      this.integrity = init.integrity || ""; this.keepalive = !!init.keepalive;
      this.signal = init.signal || (from ? from.signal : new G.AbortController().signal);
      this.destination = ""; this.bodyUsed = false;
      let bytes = from ? from._bytes : null;
      if (init.body !== undefined && init.body !== null) {
        const [b, type] = extractBody(init.body);
        bytes = bodyBytes(b);
        if (type && !this.headers.has("content-type")) this.headers.set("content-type", type);
      }
      this._bytes = bytes;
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
      this.type = "default"; this.url = ""; this.redirected = false; this.bodyUsed = false;
      const [b, type] = extractBody(body);
      this._bytes = bodyBytes(b);
      if (type && !this.headers.has("content-type")) this.headers.set("content-type", type);
    }
    get ok() { return this.status >= 200 && this.status <= 299; }
    clone() { const r = new Response(null, { status: this.status, statusText: this.statusText, headers: this.headers }); r._bytes = this._bytes; r.url = this.url; r.type = this.type; r.redirected = this.redirected; return r; }
    static error() { const r = new Response(null, { status: 200 }); r.status = 0; r.type = "error"; return r; }
    static redirect(url, status = 302) { return new Response(null, { status, headers: { location: String(url) } }); }
    static json(data, init = {}) { const r = new Response(JSON.stringify(data), init); if (!r.headers.has("content-type") || init.headers === undefined) r.headers.set("content-type", "application/json"); return r; }
  }
  bodyMixin(Response);
  def("Request", Request);
  def("Response", Response);

  const blobResult = (url) => { const b = blobURLs.get(url); return b ? [200, "OK", [["content-type", b.type], ["content-length", String(b.size)]], b._bytes, url] : null; };
  def("fetch", function fetch(input, init) {
    return new Promise((resolve, reject) => {
      let request;
      try { request = new Request(input, init); } catch (e) { reject(e); return; }
      const signal = request.signal;
      if (signal && signal.aborted) { reject(signal.reason); return; }
      let settled = false;
      const done = (r) => {
        if (settled) return;
        settled = true;
        if (!r) { reject(new TypeError("Failed to fetch")); return; }
        const response = new Response(null, { status: r[0] === 204 || r[0] < 200 ? 200 : r[0], statusText: r[1], headers: r[2] });
        response.status = r[0];
        response._bytes = r[3];
        response.url = r[4];
        response.redirected = r[4] !== request.url;
        response.type = "basic";
        resolve(response);
      };
      if (signal) signal.addEventListener("abort", () => { if (!settled) { settled = true; reject(signal.reason); } }, { once: true });
      if (request.url.startsWith("blob:")) { $host.queueTask(() => done(blobResult(request.url))); return; }
      $host.fetch(request.url, request.method, request.headers._list, request._bytes, false, done);
    });
  });

  // ---- XMLHttpRequest
  class XMLHttpRequestEventTarget extends EventTarget {}
  const xhrEvents = ["loadstart", "progress", "abort", "error", "load", "timeout", "loadend"];
  handlers(XMLHttpRequestEventTarget, xhrEvents);
  class XMLHttpRequestUpload extends XMLHttpRequestEventTarget {}
  const forbiddenHeaders = new Set(["accept-charset", "accept-encoding", "connection", "content-length", "cookie", "cookie2", "date", "dnt", "expect", "host", "keep-alive", "origin", "referer", "te", "trailer", "transfer-encoding", "upgrade", "via"]);
  class XMLHttpRequest extends XMLHttpRequestEventTarget {
    constructor() {
      super();
      this.readyState = 0; this.status = 0; this.statusText = ""; this.responseURL = "";
      this.responseType = ""; this.timeout = 0; this.withCredentials = false;
      this.upload = new XMLHttpRequestUpload();
      this._headers = []; this._response = null; this._bytes = null; this._sent = false;
      this._generation = 0; this._override = null; this._text = null;
    }
    _state(n) { this.readyState = n; fire(this, "readystatechange"); }
    open(method, url, async = true) {
      const resolved = $host.resolveURL(String(url));
      if (resolved === null) throw new DOMException("Invalid URL", "SyntaxError");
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
      const finish = (r) => {
        if (generation !== this._generation) return;
        if (!r) {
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
      if (this._async) {
        fire(this, "loadstart", {}, G.ProgressEvent);
        if (this.timeout > 0) G.setTimeout(() => { if (generation === this._generation && this.readyState !== 4) { this._generation++; this.readyState = 4; fire(this, "readystatechange"); fire(this, "timeout", {}, G.ProgressEvent); fire(this, "loadend", {}, G.ProgressEvent); } }, this.timeout);
        $host.fetch(this._url, this._method, this._headers, bytes, false, finish);
      } else {
        const r = $host.fetch(this._url, this._method, this._headers, bytes, true);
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
  // (a port queues its messages as tasks of the realm it is in: a port
  // sent to a worker goes on in the worker)
  const queueTaskHere = $host.taskQueuer();
  class MessagePort extends EventTarget {
    constructor() { super(); this._other = null; this._started = false; this._queue = []; this._closed = false; this._enqueue = queueTaskHere; }
    postMessage(message) {
      const other = this._other;
      if (!other || this._closed) return;
      const data = G.structuredClone(message);
      const deliver = () => { if (!other._closed) fire(other, "message", { data, ports: [] }, G.MessageEvent); };
      if (other._started) other._enqueue(deliver); else other._queue.push(deliver);
    }
    start() { if (this._started) return; this._started = true; const q = this._queue; this._queue = []; for (const d of q) this._enqueue(d); }
    close() { this._closed = true; }
    get onmessage() { return this._onmessage || null; }
    set onmessage(f) {
      if (this._onmessage) this.removeEventListener("message", this._onmessage);
      this._onmessage = typeof f === "function" ? f : null;
      if (this._onmessage) this.addEventListener("message", this._onmessage);
      this.start();
    }
  }
  handlers(MessagePort, ["messageerror"]);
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
  // postMessage(message, transfer) of workers: the clone made in the
  // realm of the sender (the receiver copies it into its own realm), and
  // the transferred ports, which go as they are
  // A port in the message itself must be transferred; it goes as it is:
  // the clone has a mark in its place (in plain objects and arrays), which
  // the receiver puts back (helpers.receiveMessage)
  const portMark = "\u0000clairn-port";
  const markPorts = (value, ports, seen) => {
    if (value instanceof MessagePort) {
      const i = ports.indexOf(value);
      if (i < 0) throw new DOMException("Failed to execute 'postMessage': A MessagePort could not be cloned because it was not transferred.", "DataCloneError");
      return { [portMark]: i };
    }
    if (value === null || typeof value !== "object") return value;
    if (seen.has(value)) return seen.get(value);
    let copy;
    if (Array.isArray(value)) { copy = []; seen.set(value, copy); for (let i = 0; i < value.length; i++) copy[i] = markPorts(value[i], ports, seen); }
    else if (Object.getPrototypeOf(value) === Object.prototype) { copy = {}; seen.set(value, copy); for (const k of Object.keys(value)) copy[k] = markPorts(value[k], ports, seen); }
    else return value;
    return copy;
  };
  const unmarkPorts = (value, ports, seen) => {
    if (value === null || typeof value !== "object" || seen.has(value)) return value;
    seen.add(value);
    if (Array.isArray(value)) { for (let i = 0; i < value.length; i++) value[i] = unmarkPorts(value[i], ports, seen); return value; }
    if (Object.getPrototypeOf(value) !== Object.prototype) return value;
    const keys = Object.keys(value);
    if (keys.length === 1 && keys[0] === portMark && ports[value[portMark]]) return ports[value[portMark]];
    for (const k of keys) value[k] = unmarkPorts(value[k], ports, seen);
    return value;
  };
  helpers.receiveMessage = (data, ports) => {
    // (a port made in another realm becomes a MessagePort of this one)
    for (const p of ports) if (typeof p === "object" && p !== null && p._enqueue && Object.getPrototypeOf(p) !== MessagePort.prototype) { Object.setPrototypeOf(p, MessagePort.prototype); p._enqueue = queueTaskHere; }
    const copy = G.structuredClone(data);
    return ports.length ? unmarkPorts(copy, ports, new Set()) : copy;
  };
  const prepareMessage = (message, transfer) => {
    let list = transfer;
    if (list !== null && typeof list === "object" && typeof list[Symbol.iterator] !== "function") list = list.transfer;
    list = list === undefined || list === null ? [] : Array.from(list);
    const buffers = [], ports = [];
    for (const t of list) (t instanceof MessagePort ? ports : buffers).push(t);
    const marked = markPorts(message, ports, new Map());
    return [G.structuredClone(marked, { transfer: buffers }), ports];
  };
  // a dedicated worker (src/script/worker.lisp): its script runs in a realm
  // of its own, on the event loop of the page
  class Worker extends EventTarget {
    constructor(url, options) {
      super();
      if (arguments.length < 1) throw new TypeError("Failed to construct 'Worker': 1 argument required, but only 0 present.");
      const resolved = $host.resolveURL(String(url));
      if (resolved === null) throw new DOMException("Failed to construct 'Worker': The URL '" + String(url) + "' is invalid.", "SyntaxError");
      const opts = options === undefined || options === null ? {} : options;
      const type = opts.type === undefined ? "classic" : String(opts.type);
      if (type !== "classic" && type !== "module") throw new TypeError("Failed to construct 'Worker': The provided value '" + type + "' is not a valid enum value of type WorkerType.");
      const blob = resolved.startsWith("blob:") ? blobURLs.get(resolved) : undefined;
      const source = blob ? $host.decodeText(blob._bytes, "utf-8") : undefined;
      const onEvent = (kind, a, b, c, d) => {
        if (kind === "message") { const ports = Array.from(b); fire(this, "message", { data: helpers.receiveMessage(a, ports), ports }, G.MessageEvent); }
        else if (kind === "error") fire(this, "error", { message: a, filename: b, lineno: c, colno: d, error: null, cancelable: true }, G.ErrorEvent);
        else fire(this, "error");
      };
      this._id = $host.workerStart(resolved, source, type, opts.name === undefined ? "" : String(opts.name), onEvent);
    }
    postMessage(message, transfer) {
      const [data, ports] = prepareMessage(message, transfer);
      $host.workerPost(this._id, data, ports);
    }
    terminate() { $host.workerTerminate(this._id); }
  }
  handlers(Worker, ["message", "messageerror", "error"]);
  // the global of a worker: called in the realm of the worker once the
  // members of windows that workers lack are gone
  helpers.workerScope = (href) => {
    class WorkerGlobalScope extends EventTarget {
      constructor() { throw new TypeError("Illegal constructor"); }
    }
    class DedicatedWorkerGlobalScope extends WorkerGlobalScope {}
    def("WorkerGlobalScope", WorkerGlobalScope);
    def("DedicatedWorkerGlobalScope", DedicatedWorkerGlobalScope);
    Object.setPrototypeOf(G, DedicatedWorkerGlobalScope.prototype);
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
        const [data, ports] = prepareMessage(message, transfer);
        $host.workerPostMessage(data, ports);
      },
      close() { $host.workerClose(); },
      importScripts(...urls) {
        const resolved = urls.map((u) => {
          const r = $host.resolveURL(String(u));
          if (r === null) throw new DOMException("Failed to execute 'importScripts': The URL '" + String(u) + "' is invalid.", "SyntaxError");
          return r;
        });
        for (const url of resolved) {
          const xhr = new XMLHttpRequest();
          xhr.open("GET", url, false);
          try { xhr.send(); } catch (e) { xhr._failed = true; }
          if (xhr._failed || xhr.status === 0 || xhr.status >= 400)
            throw new DOMException("Failed to execute 'importScripts': The script at '" + url + "' failed to load.", "NetworkError");
          (0, eval)(xhr.responseText);
        }
      },
    };
    for (const name in methods) Object.defineProperty(G, name, { value: methods[name], writable: true, configurable: true, enumerable: true });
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
  class EventSource extends EventTarget {
    constructor(url) { super(); this.url = String(url); this.readyState = 2; this.withCredentials = false; $host.queueTask(() => fire(this, "error")); }
    close() { this.readyState = 2; }
  }
  for (const [k, v] of [["CONNECTING", 0], ["OPEN", 1], ["CLOSED", 2]]) { EventSource[k] = v; EventSource.prototype[k] = v; }
  handlers(EventSource, ["open", "message", "error"]);
  def("MessagePort", MessagePort);
  def("MessageChannel", MessageChannel);
  def("BroadcastChannel", BroadcastChannel);
  def("Worker", Worker);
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
      $host.fetch(resolved, "POST", type ? [["Content-Type", type]] : [], body, false, noop);
      return true;
    },
    userAgentData: {
      brands: [{ brand: "Chromium", version: "131" }, { brand: "Not_A Brand", version: "24" }], mobile: false, platform: "Linux",
      getHighEntropyValues: () => Promise.resolve({ platform: "Linux", platformVersion: "6.0.0", architecture: "x86", model: "", uaFullVersion: "131.0.0.0" }),
      toJSON() { return { brands: this.brands, mobile: false, platform: "Linux" }; },
    },
    connection: { effectiveType: "4g", downlink: 10, rtt: 50, saveData: false, addEventListener: noop, removeEventListener: noop },
    permissions: { query: () => Promise.resolve({ state: "denied", addEventListener: noop, removeEventListener: noop }) },
    clipboard: { writeText: () => Promise.reject(new DOMException("Not allowed", "NotAllowedError")), readText: () => Promise.reject(new DOMException("Not allowed", "NotAllowedError")) },
    storage: { estimate: () => Promise.resolve({ quota: 1e9, usage: 0 }), persist: () => Promise.resolve(false), persisted: () => Promise.resolve(false) },
    locks: { request: (name, a, b) => Promise.resolve((typeof a === "function" ? a : b)({ name, mode: "exclusive" })) },
    mediaSession: { metadata: null, setActionHandler: noop, playbackState: "none" },
    geolocation: { getCurrentPosition: (ok, err) => { if (err) $host.queueTask(() => err({ code: 1, message: "denied" })); }, watchPosition: () => 0, clearWatch: noop },
    getBattery: () => Promise.reject(new DOMException("Not supported", "NotSupportedError")),
  });
  def("navigator", navigator);
  def("clientInformation", navigator);
  const screen = Object.create(Screen.prototype, Object.getOwnPropertyDescriptors({
    get width() { return Math.max(1280, $host.viewportWidth()); }, get height() { return Math.max(800, $host.viewportHeight() + 80); },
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
    getEntries() { return entries.slice(); }
    getEntriesByType(type) { return entries.filter((e) => e.entryType === type); }
    getEntriesByName(name, type) { return entries.filter((e) => e.name === name && (type === undefined || e.entryType === type)); }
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
    registerProperty: noop, highlights: new Map(),
  });

  // ---- crypto
  const hex = (n, w) => n.toString(16).padStart(w, "0");
  def("crypto", {
    getRandomValues(array) {
      if (!ArrayBuffer.isView(array) || array instanceof Float32Array || array instanceof Float64Array) throw new DOMException("The argument is not an integer typed array", "TypeMismatchError");
      if (array.byteLength > 65536) throw new DOMException("Too many bytes requested", "QuotaExceededError");
      const bytes = new Uint8Array(array.buffer, array.byteOffset, array.byteLength);
      const random = $host.randomBytes(bytes.length);
      for (let i = 0; i < bytes.length; i++) bytes[i] = random[i];
      return array;
    },
    randomUUID() {
      const b = $host.randomBytes(16);
      b[6] = (b[6] & 0x0f) | 0x40; b[8] = (b[8] & 0x3f) | 0x80;
      const h = b.map((x) => hex(x, 2));
      return h.slice(0, 4).join("") + "-" + h.slice(4, 6).join("") + "-" + h.slice(6, 8).join("") + "-" + h.slice(8, 10).join("") + "-" + h.slice(10).join("");
    },
    subtle: { digest: () => Promise.reject(new DOMException("Not supported", "NotSupportedError")) },
  });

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

  // ---- fonts
  class FontFace {
    constructor(family, source, descriptors = {}) { this.family = family; this.source = source; this.status = "unloaded"; Object.assign(this, { style: "normal", weight: "normal", stretch: "normal", display: "auto" }, descriptors); this.loaded = Promise.resolve(this); }
    load() { this.status = "loaded"; return Promise.resolve(this); }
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

  // ---- animations (nothing moves: an animation is finished at once)
  class Animation extends EventTarget {
    constructor(effect) { super(); this.effect = effect || null; this.playState = "finished"; this.currentTime = 0; this.startTime = 0; this.playbackRate = 1; this.pending = false; this.id = ""; this.finished = Promise.resolve(this); this.ready = Promise.resolve(this); }
    play() {} pause() {} finish() {} reverse() {} updatePlaybackRate() {} persist() {} commitStyles() {}
    cancel() { this.playState = "idle"; }
  }
  handlers(Animation, ["finish", "cancel", "remove"]);
  def("Animation", Animation);
  G.Element.prototype.animate = function (keyframes, options) {
    const a = new Animation({ target: this, getKeyframes: () => [], getTiming: () => ({}), getComputedTiming: () => ({}) });
    $host.queueTask(() => fire(a, "finish"));
    return a;
  };
  G.Document.prototype.getAnimations = function () { return []; };

  // ---- stubs that scripts probe
  class Notification extends EventTarget {
    constructor(title) { super(); this.title = title; }
    static requestPermission(f) { if (f) f("denied"); return Promise.resolve("denied"); }
    close() {}
  }
  Notification.permission = "denied";
  def("Notification", Notification);
  class DataTransfer {
    constructor() { this._data = new Map(); this.dropEffect = "none"; this.effectAllowed = "none"; this.files = helpers.emptyList(); this.items = helpers.emptyList(); }
    get types() { return Array.from(this._data.keys()); }
    getData(type) { return this._data.get(type) || ""; }
    setData(type, data) { this._data.set(String(type), String(data)); }
    clearData(type) { if (type === undefined) this._data.clear(); else this._data.delete(type); }
    setDragImage() {}
  }
  def("DataTransfer", DataTransfer);
  class CustomStateSet extends Set {}
  def("CustomStateSet", CustomStateSet);
  class DOMMatrix {
    constructor() { this.a = 1; this.b = 0; this.c = 0; this.d = 1; this.e = 0; this.f = 0; this.m41 = 0; this.m42 = 0; this.is2D = true; this.isIdentity = true; }
    translate() { return this; } scale() { return this; } rotate() { return this; } multiply() { return this; } inverse() { return this; }
    transformPoint(p) { return new DOMPoint(p && p.x, p && p.y); }
  }
  def("DOMMatrix", DOMMatrix);
  def("DOMMatrixReadOnly", DOMMatrix);
  def("WebKitCSSMatrix", DOMMatrix);

  return helpers;
})
