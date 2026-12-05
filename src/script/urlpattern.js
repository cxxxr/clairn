// URLPattern (the URL Pattern Standard).  The prelude evaluates this the
// first time a script uses URLPattern and calls it with $host; it returns
// the globals.  scripts/gen-script-prelude turns this file into
// urlpattern-source.lisp.
//
// A pattern string is tokenized, parsed into parts and each component
// becomes a RegExp, as the standard says; the fixed text of a pattern is
// canonicalized with the URL parser of the host ($host.parseURL and
// $host.setURLPart on a dummy URL).
(function ($host) {
  "use strict";
  const components = ["protocol", "username", "password", "hostname", "port", "pathname", "search", "hash"];
  const specialSchemes = ["ftp", "file", "http", "https", "ws", "wss"];
  const defaultPorts = { ftp: "21", http: "80", https: "443", ws: "80", wss: "443" };
  const fail = (what) => { throw new TypeError("Failed to construct 'URLPattern': " + what); };

  // ---- canonicalizing the fixed text (encoding callbacks)
  const dummy = "https://dummy.test/";
  const part = (href, i) => { const p = href === null ? null : $host.parseURL(href); if (!p) fail("Invalid URL part."); return p[i]; };
  const setPart = (base, name, value, i) => part($host.setURLPart(base, name, value), i);
  const canonical = {
    protocol: (v) => {
      if (v === "") return v;
      const p = $host.parseURL(v + "://dummy.test");
      if (!p) fail("Invalid protocol '" + v + "'.");
      return p[1].slice(0, -1);
    },
    username: (v) => v === "" ? v : setPart(dummy, "username", v, 2),
    password: (v) => v === "" ? v : setPart(dummy, "password", v, 3),
    hostname: (v) => {
      if (v === "") return v;
      if (/[\s#%/:<>?@[\\\]^|]/.test(v)) fail("Invalid hostname '" + v + "'.");
      return setPart(dummy, "hostname", v, 5);
    },
    ipv6Hostname: (v) => {
      if (!/^[0-9a-fA-F:[\]]*$/.test(v)) fail("Invalid IPv6 hostname '" + v + "'.");
      return v.toLowerCase();
    },
    port: (v, protocol) => {
      if (v === "") return v;
      if (!/^[0-9]+$/.test(v)) fail("Invalid port '" + v + "'.");
      const base = protocol ? protocol + "://dummy.test/" : dummy;
      if (protocol && !$host.parseURL(base)) fail("Invalid port '" + v + "'.");
      if (Number(v) > 65535) fail("Invalid port '" + v + "'.");
      return setPart(base, "port", v, 6);
    },
    pathname: (v) => {
      if (v === "") return v;
      const leading = v[0] === "/";
      const p = setPart(dummy, "pathname", leading ? v : "/-" + v, 7);
      return leading ? p : p.slice(2);
    },
    opaquePathname: (v) => {
      if (v === "") return v;
      return part("data:" + v.replace(/[?#]/g, encodeURIComponent), 7);
    },
    search: (v) => v === "" ? v : setPart(dummy, "search", v, 8).slice(1),
    hash: (v) => v === "" ? v : setPart(dummy, "hash", v, 9).slice(1),
  };

  // ---- tokenizing
  let idStart, idContinue;
  try {
    idStart = new RegExp("^[$_\\p{ID_Start}]$", "u");
    idContinue = new RegExp("^[$\\u200C\\u200D\\p{ID_Continue}]$", "u");
  } catch (e) {
    idStart = /^[$_A-Za-zª-￿]$/;
    idContinue = /^[$_A-Za-z0-9ª-￿]$/;
  }
  const validNameChar = (c, first) => (first ? idStart : idContinue).test(c);
  const tokenize = (input, strict) => {
    const tokens = [];
    let index = 0;
    const add = (type, next, valueAt, length) => {
      tokens.push({ type, index, value: input.slice(valueAt, valueAt + length) });
      index = next;
    };
    const error = (next, valueAt) => {
      if (strict) throw new TypeError("Failed to construct 'URLPattern': Invalid pattern '" + input + "'.");
      add("invalid-char", next, valueAt, next - valueAt);
    };
    const at = (i) => String.fromCodePoint(input.codePointAt(i));
    while (index < input.length) {
      const c = at(index);
      let next = index + c.length;
      if (c === "*") { add("asterisk", next, index, next - index); continue; }
      if (c === "+" || c === "?") { add("other-modifier", next, index, next - index); continue; }
      if (c === "\\") {
        if (next >= input.length) { error(next, index); continue; }
        const e = at(next);
        add("escaped-char", next + e.length, next, e.length);
        continue;
      }
      if (c === "{") { add("open", next, index, 1); continue; }
      if (c === "}") { add("close", next, index, 1); continue; }
      if (c === ":") {
        let pos = next;
        const start = pos;
        while (pos < input.length) {
          const n = at(pos);
          if (!validNameChar(n, pos === start)) break;
          pos += n.length;
        }
        if (pos <= start) { error(start, index); continue; }
        add("name", pos, start, pos - start);
        continue;
      }
      if (c === "(") {
        let depth = 1, pos = next, bad = false;
        const start = pos;
        while (pos < input.length) {
          const n = at(pos);
          if (n.codePointAt(0) > 0x7f || (pos === start && n === "?")) { error(start, index); bad = true; break; }
          if (n === "\\") {
            if (pos === input.length - 1) { error(start, index); bad = true; break; }
            const e = at(pos + 1);
            if (e.codePointAt(0) > 0x7f) { error(start, index); bad = true; break; }
            pos += 1 + e.length;
            continue;
          }
          if (n === ")") {
            depth--;
            if (depth === 0) { pos++; break; }
          } else if (n === "(") {
            depth++;
            if (pos === input.length - 1 || input[pos + 1] !== "?") { error(start, index); bad = true; break; }
          }
          pos += n.length;
        }
        if (bad) continue;
        if (depth !== 0) { error(start, index); continue; }
        const length = pos - start - 1;
        if (length === 0) { error(start, index); continue; }
        add("regexp", pos, start, length);
        continue;
      }
      add("char", next, index, next - index);
    }
    tokens.push({ type: "end", index, value: "" });
    return tokens;
  };

  // ---- parsing a pattern string into parts
  const escapeRegexp = (s) => s.replace(/[.+*?^${}()[\]|/\\]/g, "\\$&");
  const escapePattern = (s) => s.replace(/[+*?:{}()\\]/g, "\\$&");
  const segmentWildcard = (options) => "[^" + escapeRegexp(options.delimiter) + "]+?";
  const modifierString = (m) => m === "optional" ? "?" : m === "zero-or-more" ? "*" : m === "one-or-more" ? "+" : "";
  const parsePattern = (input, options, encode) => {
    const tokens = tokenize(input, true);
    const parts = [];
    const wildcard = segmentWildcard(options);
    let pending = "", index = 0, nextNumber = 0;
    const tryConsume = (type) => {
      const t = tokens[index];
      if (t.type !== type) return null;
      index++;
      return t;
    };
    const consumeRequired = (type) => {
      const t = tryConsume(type);
      if (!t) fail("Invalid pattern '" + input + "'.");
      return t;
    };
    const consumeRegexpOrWildcard = (name) => tryConsume("regexp") || (name ? null : tryConsume("asterisk"));
    const consumeModifier = () => tryConsume("other-modifier") || tryConsume("asterisk");
    const consumeText = () => {
      let s = "";
      for (;;) {
        const t = tryConsume("char") || tryConsume("escaped-char");
        if (!t) return s;
        s += t.value;
      }
    };
    const flushPending = () => {
      if (pending === "") return;
      parts.push({ type: "fixed-text", value: encode(pending), modifier: "none", name: "", prefix: "", suffix: "" });
      pending = "";
    };
    const addPart = (prefix, nameToken, regexpToken, suffix, modifierToken) => {
      const modifier = !modifierToken ? "none"
        : modifierToken.value === "?" ? "optional" : modifierToken.value === "*" ? "zero-or-more" : "one-or-more";
      if (!nameToken && !regexpToken && modifier === "none") { pending += prefix; return; }
      flushPending();
      if (!nameToken && !regexpToken) {
        if (prefix === "") return;
        parts.push({ type: "fixed-text", value: encode(prefix), modifier, name: "", prefix: "", suffix: "" });
        return;
      }
      let value = !regexpToken ? wildcard : regexpToken.type === "asterisk" ? ".*" : regexpToken.value;
      let type = "regexp";
      if (value === wildcard) { type = "segment-wildcard"; value = ""; }
      else if (value === ".*") { type = "full-wildcard"; value = ""; }
      const name = nameToken ? nameToken.value : String(nextNumber++);
      if (parts.some((p) => p.type !== "fixed-text" && p.name === name)) fail("Duplicate name '" + name + "'.");
      parts.push({ type, value, modifier, name, prefix: encode(prefix), suffix: encode(suffix) });
    };
    while (index < tokens.length) {
      const charToken = tryConsume("char");
      let nameToken = tryConsume("name");
      let regexpToken = consumeRegexpOrWildcard(nameToken);
      if (nameToken || regexpToken) {
        let prefix = charToken ? charToken.value : "";
        if (prefix !== "" && prefix !== options.prefix) { pending += prefix; prefix = ""; }
        flushPending();
        addPart(prefix, nameToken, regexpToken, "", consumeModifier());
        continue;
      }
      const fixed = charToken || tryConsume("escaped-char");
      if (fixed) { pending += fixed.value; continue; }
      if (tryConsume("open")) {
        const prefix = consumeText();
        nameToken = tryConsume("name");
        regexpToken = consumeRegexpOrWildcard(nameToken);
        const suffix = consumeText();
        consumeRequired("close");
        addPart(prefix, nameToken, regexpToken, suffix, consumeModifier());
        continue;
      }
      flushPending();
      consumeRequired("end");
    }
    return parts;
  };
  const regexpOf = (parts, options) => {
    let s = "^";
    for (const p of parts) {
      const m = modifierString(p.modifier);
      if (p.type === "fixed-text") {
        s += p.modifier === "none" ? escapeRegexp(p.value) : "(?:" + escapeRegexp(p.value) + ")" + m;
        continue;
      }
      const v = p.type === "segment-wildcard" ? segmentWildcard(options) : p.type === "full-wildcard" ? ".*" : p.value;
      const single = p.modifier === "none" || p.modifier === "optional";
      if (p.prefix === "" && p.suffix === "") s += single ? "(" + v + ")" + m : "((?:" + v + ")" + m + ")";
      else if (single) s += "(?:" + escapeRegexp(p.prefix) + "(" + v + ")" + escapeRegexp(p.suffix) + ")" + m;
      else {
        const pre = escapeRegexp(p.prefix), suf = escapeRegexp(p.suffix);
        s += "(?:" + pre + "((?:" + v + ")(?:" + suf + pre + "(?:" + v + "))*)" + suf + ")";
        if (p.modifier === "zero-or-more") s += "?";
      }
    }
    return s + "$";
  };
  const isDigit = (c) => c >= "0" && c <= "9";
  const patternStringOf = (parts, options) => {
    let s = "";
    parts.forEach((p, i) => {
      const previous = i > 0 ? parts[i - 1] : null, next = parts[i + 1] || null;
      const m = modifierString(p.modifier);
      if (p.type === "fixed-text") {
        s += p.modifier === "none" ? escapePattern(p.value) : "{" + escapePattern(p.value) + "}" + m;
        return;
      }
      const custom = !isDigit(p.name[0]);
      let group = p.suffix !== "" || (p.prefix !== "" && p.prefix !== options.prefix);
      if (!group && custom && p.type === "segment-wildcard" && p.modifier === "none" && next && next.prefix === "" && next.suffix === "") {
        if (next.type === "fixed-text") group = next.value !== "" && validNameChar(String.fromCodePoint(next.value.codePointAt(0)), false);
        else group = isDigit(next.name[0]);
      }
      if (!group && p.prefix === "" && previous && previous.type === "fixed-text" && previous.value.slice(-1) === options.prefix) group = true;
      if (group) s += "{";
      s += escapePattern(p.prefix);
      if (custom) s += ":" + p.name;
      if (p.type === "regexp") s += "(" + p.value + ")";
      else if (p.type === "segment-wildcard" && !custom) s += "(" + segmentWildcard(options) + ")";
      else if (p.type === "full-wildcard") {
        if (!custom && (!previous || previous.type === "fixed-text" || previous.modifier !== "none" || group || p.prefix !== "")) s += "*";
        else s += "(.*)";
      }
      if (p.type === "segment-wildcard" && custom && p.suffix !== "" && validNameChar(String.fromCodePoint(p.suffix.codePointAt(0)), false)) s += "\\";
      s += escapePattern(p.suffix);
      if (group) s += "}";
      s += m;
    });
    return s;
  };
  const compile = (input, encode, options) => {
    const parts = parsePattern(input, options, encode);
    let regexp;
    try { regexp = new RegExp(regexpOf(parts, options), options.ignoreCase ? "ui" : "u"); }
    catch (e) { fail("Invalid regular expression in '" + input + "'."); }
    return { pattern: patternStringOf(parts, options), regexp, names: parts.filter((p) => p.type !== "fixed-text").map((p) => p.name),
             hasGroups: parts.some((p) => p.type === "regexp") };
  };
  const defaultOptions = { delimiter: "", prefix: "", ignoreCase: false };
  const matchesSpecialScheme = (c) => specialSchemes.some((s) => c.regexp.test(s));

  // ---- parsing a constructor string ("https://*.example.com/:id")
  const parseConstructorString = (input) => {
    const tokens = tokenize(input, false);
    const result = {};
    let state = "init", start = 0, index = 0, increment = 1, groupDepth = 0, ipv6Depth = 0, special = false;
    const safe = (i) => i < tokens.length ? tokens[i] : tokens[tokens.length - 1];
    const plain = (i, v) => {
      const t = safe(i);
      return t.value === v && (t.type === "char" || t.type === "escaped-char" || t.type === "invalid-char");
    };
    const componentString = () => input.slice(safe(start).index, tokens[index].index);
    const searchPrefix = () => {
      if (plain(index, "?")) return true;
      if (tokens[index].value !== "?") return false;
      if (index - 1 < 0) return true;
      return !["name", "regexp", "close", "asterisk"].includes(safe(index - 1).type);
    };
    const rewind = () => { index = start; increment = 0; };
    const rewindTo = (s) => { rewind(); state = s; };
    const change = (s, skip) => {
      if (!["init", "authority", "done"].includes(state)) result[state] = componentString();
      if (state !== "init" && s !== "done") {
        if (["protocol", "authority", "username", "password"].includes(state) && ["port", "pathname", "search", "hash"].includes(s) && !("hostname" in result))
          result.hostname = "";
        if (["protocol", "authority", "username", "password", "hostname", "port"].includes(state) && ["search", "hash"].includes(s) && !("pathname" in result))
          result.pathname = special ? "/" : "";
        if (["protocol", "authority", "username", "password", "hostname", "port", "pathname"].includes(state) && s === "hash" && !("search" in result))
          result.search = "";
      }
      state = s; index += skip; start = index; increment = 0;
    };
    while (index < tokens.length) {
      increment = 1;
      const t = tokens[index];
      if (t.type === "end") {
        if (state === "init") {
          rewind();
          if (plain(index, "#")) change("hash", 1);
          else if (searchPrefix()) change("search", 1);
          else change("pathname", 0);
          index += increment;
          continue;
        }
        if (state === "authority") { rewindTo("hostname"); index += increment; continue; }
        change("done", 0);
        break;
      }
      if (t.type === "open") { groupDepth++; index += increment; continue; }
      if (groupDepth > 0) {
        if (t.type === "close") groupDepth--;
        else { index += increment; continue; }
      }
      switch (state) {
      case "init":
        if (plain(index, ":")) rewindTo("protocol");
        break;
      case "protocol":
        if (plain(index, ":")) {
          if (matchesSpecialScheme(compile(componentString(), canonical.protocol, defaultOptions))) special = true;
          let next = "pathname", skip = 1;
          if (plain(index + 1, "/") && plain(index + 2, "/")) { next = "authority"; skip = 3; }
          else if (special) next = "authority";
          change(next, skip);
        }
        break;
      case "authority":
        if (plain(index, "@")) rewindTo("username");
        else if (plain(index, "/") || searchPrefix() || plain(index, "#")) rewindTo("hostname");
        break;
      case "username":
        if (plain(index, ":")) change("password", 1);
        else if (plain(index, "@")) change("hostname", 1);
        break;
      case "password":
        if (plain(index, "@")) change("hostname", 1);
        break;
      case "hostname":
        if (plain(index, "[")) ipv6Depth++;
        else if (plain(index, "]")) ipv6Depth--;
        else if (plain(index, ":") && ipv6Depth === 0) change("port", 1);
        else if (plain(index, "/")) change("pathname", 0);
        else if (searchPrefix()) change("search", 1);
        else if (plain(index, "#")) change("hash", 1);
        break;
      case "port":
        if (plain(index, "/")) change("pathname", 0);
        else if (searchPrefix()) change("search", 1);
        else if (plain(index, "#")) change("hash", 1);
        break;
      case "pathname":
        if (searchPrefix()) change("search", 1);
        else if (plain(index, "#")) change("hash", 1);
        break;
      case "search":
        if (plain(index, "#")) change("hash", 1);
        break;
      }
      index += increment;
    }
    if ("hostname" in result && !("port" in result)) result.port = "";
    return result;
  };

  // ---- URLPatternInit
  const isAbsolutePathname = (s, type) =>
    s !== "" && (s[0] === "/" || (type !== "url" && s.length >= 2 && s[0] === "\\" && s[1] === "/"));
  const processInit = (init, type, defaults) => {
    const result = Object.assign({}, defaults);
    const has = (k) => init[k] !== undefined;
    const str = (k) => String(init[k]);
    const base = (s) => type === "pattern" ? escapePattern(s) : s;
    const pick = (v, f) => type === "pattern" ? v : f(v);
    let baseParts = null;
    if (has("baseURL")) {
      baseParts = $host.parseURL(str("baseURL"));
      if (!baseParts) throw new TypeError("Failed to construct 'URLPattern': Invalid baseURL '" + str("baseURL") + "'.");
      const any = (...ks) => ks.some(has);
      if (!has("protocol")) result.protocol = base(baseParts[1].slice(0, -1));
      if (type !== "pattern" && !any("protocol", "hostname", "port", "username")) result.username = base(baseParts[2]);
      if (type !== "pattern" && !any("protocol", "hostname", "port", "username", "password")) result.password = base(baseParts[3]);
      if (!any("protocol", "hostname")) result.hostname = base(baseParts[5]);
      if (!any("protocol", "hostname", "port")) result.port = base(baseParts[6]);
      if (!any("protocol", "hostname", "port", "pathname")) result.pathname = base(baseParts[7]);
      if (!any("protocol", "hostname", "port", "pathname", "search")) result.search = base(baseParts[8].slice(1));
      if (!any("protocol", "hostname", "port", "pathname", "search", "hash")) result.hash = base(baseParts[9].slice(1));
    }
    if (has("protocol")) result.protocol = pick(str("protocol").replace(/:$/, ""), canonical.protocol);
    if (has("username")) result.username = pick(str("username"), canonical.username);
    if (has("password")) result.password = pick(str("password"), canonical.password);
    if (has("hostname")) result.hostname = pick(str("hostname"), canonical.hostname);
    if (has("port")) {
      const port = str("port");
      if (type === "pattern") result.port = port;
      else {
        const p = canonical.port(port, result.protocol);
        result.port = defaultPorts[result.protocol] === p ? "" : p;
      }
    }
    if (has("pathname")) {
      let p = str("pathname");
      // (a relative pathname goes after the directory of the base URL)
      if (baseParts && baseParts[7][0] === "/" && !isAbsolutePathname(p, type)) {
        const b = base(baseParts[7]);
        const slash = b.lastIndexOf("/");
        if (slash >= 0) p = b.slice(0, slash + 1) + p;
      }
      if (type !== "pattern")
        p = result.protocol === "" || specialSchemes.includes(result.protocol) ? canonical.pathname(p) : canonical.opaquePathname(p);
      result.pathname = p;
    }
    if (has("search")) result.search = pick(str("search").replace(/^\?/, ""), canonical.search);
    if (has("hash")) result.hash = pick(str("hash").replace(/^#/, ""), canonical.hash);
    return result;
  };

  const slots = new WeakMap();
  const slot = (p) => {
    const s = slots.get(p);
    if (!s) throw new TypeError("Illegal invocation");
    return s;
  };
  const isObject = (x) => x !== null && (typeof x === "object" || typeof x === "function");
  const toInit = (x) => {
    const init = {};
    for (const k of [...components, "baseURL"]) {
      const v = x[k];
      if (v !== undefined) init[k] = String(v);
    }
    return init;
  };
  class URLPattern {
    constructor(input, baseURL, options) {
      if (input === undefined) input = {};
      // (URLPattern(input, options) or URLPattern(input, baseURL, options))
      if (isObject(baseURL)) { options = baseURL; baseURL = undefined; }
      const ignoreCase = isObject(options) && !!options.ignoreCase;
      let init;
      if (isObject(input)) {
        if (baseURL !== undefined) fail("Invalid second argument baseURL provided with a URLPatternInit input.");
        init = toInit(input);
      } else {
        const s = String(input);
        init = parseConstructorString(s);
        if (baseURL === undefined && !("protocol" in init)) fail("Relative constructor string '" + s + "' must have a base URL passed as the second argument.");
        if (baseURL !== undefined) init.baseURL = String(baseURL);
      }
      const processed = processInit(init, "pattern", {});
      for (const c of components) if (processed[c] === undefined) processed[c] = "*";
      if (specialSchemes.includes(processed.protocol) && processed.port === defaultPorts[processed.protocol]) processed.port = "";
      const protocol = compile(processed.protocol, canonical.protocol, defaultOptions);
      const special = matchesSpecialScheme(protocol);
      const ipv6 = /^(?:\[|\\\[|\{\[)/.test(processed.hostname);
      const withCase = { delimiter: "", prefix: "", ignoreCase };
      const c = {
        protocol,
        username: compile(processed.username, canonical.username, defaultOptions),
        password: compile(processed.password, canonical.password, defaultOptions),
        hostname: compile(processed.hostname, ipv6 ? canonical.ipv6Hostname : canonical.hostname, { delimiter: ".", prefix: "", ignoreCase: false }),
        port: compile(processed.port, (v) => canonical.port(v, ""), defaultOptions),
        pathname: special ? compile(processed.pathname, canonical.pathname, { delimiter: "/", prefix: "/", ignoreCase })
          : compile(processed.pathname, canonical.opaquePathname, withCase),
        search: compile(processed.search, canonical.search, withCase),
        hash: compile(processed.hash, canonical.hash, withCase),
      };
      c.ignoreCase = ignoreCase;
      slots.set(this, c);
    }
    get hasRegExpGroups() { const c = slot(this); return components.some((k) => c[k].hasGroups); }
    test(input, baseURL) { return match(slot(this), input, baseURL, arguments.length > 1) !== null; }
    exec(input, baseURL) { return match(slot(this), input, baseURL, arguments.length > 1); }
  }
  for (const k of components)
    Object.defineProperty(URLPattern.prototype, k, { get() { return slot(this)[k].pattern; }, enumerable: true, configurable: true });
  Object.defineProperty(URLPattern.prototype, Symbol.toStringTag, { value: "URLPattern", configurable: true });

  const match = (c, input, baseURL, hasBase) => {
    if (input === undefined) input = {};
    const inputs = [input];
    let values;
    if (isObject(input)) {
      if (hasBase && baseURL !== undefined) throw new TypeError("Failed to execute 'exec' on 'URLPattern': Invalid second argument baseURL provided with a URLPatternInit input.");
      try { values = processInit(toInit(input), "url", { protocol: "", username: "", password: "", hostname: "", port: "", pathname: "", search: "", hash: "" }); }
      catch (e) { return null; }
    } else {
      const s = String(input);
      if (baseURL !== undefined) inputs.push(String(baseURL));
      let base;
      if (baseURL !== undefined) { base = $host.parseURL(String(baseURL)); if (!base) return null; }
      const p = $host.parseURL(s, base ? base[0] : undefined);
      if (!p) return null;
      values = { protocol: p[1].slice(0, -1), username: p[2], password: p[3], hostname: p[5], port: p[6], pathname: p[7],
                 search: p[8].slice(1), hash: p[9].slice(1) };
    }
    const result = { inputs };
    for (const k of components) {
      const m = c[k].regexp.exec(values[k]);
      if (!m) return null;
      const groups = {};
      c[k].names.forEach((name, i) => { groups[name] = m[i + 1]; });
      result[k] = { input: values[k], groups };
    }
    return result;
  };
  // (the component patterns and the options of a URLPattern, from which
  // another one that matches the same is made: the static router of
  // service workers keeps its patterns as these)
  const patternInit = (p) => {
    const c = slot(p), init = {};
    for (const k of components) init[k] = c[k].pattern;
    return { init, ignoreCase: c.ignoreCase };
  };
  return { URLPattern, patternInit };
})
