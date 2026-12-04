#!/usr/bin/env node
// Reference data from Chrome, to compare Clairn against.
//
//   scripts/chrome-ref.mjs styles URL [WIDTH HEIGHT] [--nojs]      computed styles, JSON lines
//   scripts/chrome-ref.mjs rects URL [WIDTH HEIGHT] [--nojs]       border boxes, JSON lines
//   scripts/chrome-ref.mjs screenshot URL OUT.png [WIDTH HEIGHT] [--nojs] [--full]
//   scripts/chrome-ref.mjs eval URL EXPRESSION [WIDTH HEIGHT] [--nojs]
//   scripts/chrome-ref.mjs scenario URL STEPS.json [WIDTH HEIGHT]
//       runs the commands of STEPS.json (a JSON array of strings) with real
//       input events, as `clairn open URL COMMAND...` does:
//         scroll DY | hscroll DX | click-on SELECTOR | back | forward | wait MS
//         eval JS (prints its value) | screenshot FILE
//         key NAME (Clairn's names: Return, Space, Tab, Page-Down, Up, End,
//           ... with Ctrl+, Shift+, Alt+) | type TEXT | click X Y
//         hover-on SELECTOR | dblclick-on SELECTOR | focus-on SELECTOR
//         mouse-down X Y [left|middle|right] [ctrl] [shift] [alt] [meta] [count=N]
//         mouse-up X Y [BUTTON] [MODIFIERS] | mouse-move X Y [MODIFIERS]
//         drag X1 Y1 X2 Y2 (X Y in Clairn's window, as click)
//         drag-files X Y [PATH...] | drop-files X Y PATH... | drop-text X Y TEXT
//         | drag-leave (dragged from another application)
//         select-option SELECTOR VALUE | reload | goto URL
//         resize W H (Clairn's window: the page area is H less the toolbar)
//         zoom Z (as Clairn's Ctrl+plus: see --zoom)
//         print-url | print-title | print-scroll | print-value SELECTOR
//         print-text SELECTOR | print-count SELECTOR
//       WIDTH HEIGHT is the page area (Clairn's window less its toolbar).
//
// styles, rects, screenshot and eval show the animations as Clairn's commands
// without a window do (clairn/css:anim-sample-time): one that ends at its end,
// one that repeats forever not at all (cancelled), so that the result does not
// depend on when it is taken.  --live-animations leaves them running.
//
// --zoom=Z shows the page as Clairn zoomed to Z (Ctrl+plus): WIDTH HEIGHT
// stay the page area in device px, the viewport is that over Z in CSS px
// and devicePixelRatio is Z (a screenshot is in device px).
//
// Chrome is started headless and driven through the DevTools protocol.
import { spawn } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';

const argv = process.argv.slice(2);
const flags = new Set(argv.filter((a) => a.startsWith('--')));
const args = argv.filter((a) => !a.startsWith('--'));
const [command, url] = args;
let rest = args.slice(2);
let out = null, expression = null, steps = null;
if (command === 'screenshot') out = rest.shift();
if (command === 'scenario') steps = JSON.parse(readFileSync(rest.shift(), 'utf8'));
if (command === 'eval') expression = rest.shift();
const width = parseInt(rest[0] || '1280', 10);
const height = parseInt(rest[1] || '720', 10);
const nojs = flags.has('--nojs');
const liveAnimations = flags.has('--live-animations');
const zoomFlag = argv.find((a) => a.startsWith('--zoom='));
let zoom = zoomFlag ? parseFloat(zoomFlag.slice(7)) : 1;
// the viewport in CSS px for a page area of W x H device px
const metrics = (w, h) => ({ width: Math.round(w / zoom), height: Math.round(h / zoom),
                             deviceScaleFactor: zoom, mobile: false });

// (paused ones stay where they are, as in Clairn; a backward one ends at its start;
// one on a scroll or view timeline stays where the scrolling puts it)
const settleAnimations = `(() => { for (const a of document.getAnimations()) {
    if (a.playState !== 'running' && a.playState !== 'finished') continue;
    if (a.timeline && !(a.timeline instanceof DocumentTimeline)) continue;  // scroll-driven
    const end = a.effect ? a.effect.getComputedTiming().endTime : 0;
    if (end === Infinity) { a.cancel(); continue; }
    a.pause(); a.currentTime = a.playbackRate < 0 ? 0 : end; } })();`;

const PROPERTIES = ["display", "position", "float", "clear", "visibility", "box-sizing", "overflow-x", "overflow-y",
  "color", "background-color", "font-family", "font-size", "font-weight", "font-style",
  "line-height", "text-align", "text-decoration-line", "text-transform", "text-indent",
  "white-space", "letter-spacing", "word-spacing", "vertical-align", "list-style-type",
  "margin-top", "margin-right", "margin-bottom", "margin-left",
  "padding-top", "padding-right", "padding-bottom", "padding-left",
  "border-top-width", "border-right-width", "border-bottom-width", "border-left-width",
  "border-top-style", "border-right-style", "border-bottom-style", "border-left-style",
  "border-top-color", "border-right-color", "border-bottom-color", "border-left-color",
  "width", "height", "min-width", "max-width", "min-height", "max-height",
  "border-collapse", "opacity", "z-index", "cursor"];

const label = `(e) => e.localName + (e.id ? '#' + e.id : '') + [...e.classList].map((c) => '.' + c).join('')`;

const scripts = {
  styles: `(() => { const label = ${label}; const props = ${JSON.stringify(PROPERTIES)};
    return [...document.querySelectorAll('*')].map((e, i) => {
      const cs = getComputedStyle(e); const o = { i, el: label(e) };
      for (const p of props) o[p] = cs.getPropertyValue(p);
      return JSON.stringify(o); }).join('\\n'); })()`,
  rects: `(() => { const label = ${label};
    return [...document.querySelectorAll('*')].map((e, i) => {
      // (what is inside content-visibility: hidden, such as a closed <details>, is not rendered: no box)
      // (as checkVisibility tells; an element that is display: none has no rects anyway)
      const skipped = !e.checkVisibility();
      const r = skipped ? { x: -scrollX, y: -scrollY, width: 0, height: 0 } : e.getBoundingClientRect();
      const round = (x) => Math.round(x * 100) / 100;
      let d = 0;
      for (let p = e.parentElement; p; p = p.parentElement) d++;
      return JSON.stringify({ i, d, el: label(e), x: round(r.x + scrollX), y: round(r.y + scrollY),
                              w: round(r.width), h: round(r.height) }); }).join('\\n'); })()`,
};

const dir = mkdtempSync(join(tmpdir(), 'clairn-chrome-'));
const chrome = spawn(process.env.CHROME || 'google-chrome', [
  '--headless=new', '--remote-debugging-port=0', `--user-data-dir=${dir}`,
  '--no-first-run', '--no-default-browser-check', '--disable-gpu', '--hide-scrollbars',
  // (sites serve a headless browser other content, such as no advertisements:
  // the reference says it is an ordinary Chrome)
  '--user-agent=Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/158.0.0.0 Safari/537.36',
  // headless Chrome ignores the locale's minimum font size (10 in Japanese),
  // which Clairn applies (clairn/layout:*minimum-font-size*)
  `--window-size=${width},${height}`, 'about:blank',
], {
  stdio: ['ignore', 'ignore', 'pipe'],
  // With the desktop session's D-Bus address, headless Chrome fails every
  // http/https load with net::ERR_BLOCKED_BY_CLIENT (data: and file: still load).
  // Its temporary files (.com.google.Chrome.*, left in /tmp when it is
  // killed) go into DIR, which is removed after it.
  env: { ...Object.fromEntries(Object.entries(process.env)
                               .filter(([k]) => k !== 'DBUS_SESSION_BUS_ADDRESS')),
         TMPDIR: dir },
});

const finish = (code) => {
  chrome.kill();
  setTimeout(() => { try { rmSync(dir, { recursive: true, force: true }); } catch {} process.exit(code); }, 200);
};

const endpoint = await new Promise((resolve, reject) => {
  let text = '';
  chrome.stderr.on('data', (d) => {
    text += d;
    const m = text.match(/DevTools listening on (ws:\/\/\S+)/);
    if (m) resolve(m[1]);
  });
  chrome.on('exit', () => reject(new Error('chrome exited: ' + text)));
  setTimeout(() => reject(new Error('timeout starting chrome')), 20000);
});

const ws = new WebSocket(endpoint);
await new Promise((r) => ws.addEventListener('open', r));
let nextId = 1;
const pending = new Map();
const listeners = [];
ws.addEventListener('message', (ev) => {
  const msg = JSON.parse(ev.data);
  if (msg.id && pending.has(msg.id)) {
    const { resolve, reject } = pending.get(msg.id);
    pending.delete(msg.id);
    msg.error ? reject(new Error(msg.error.message)) : resolve(msg.result);
  } else for (const l of listeners) l(msg);
});
const send = (method, params = {}, sessionId) => new Promise((resolve, reject) => {
  const id = nextId++;
  pending.set(id, { resolve, reject });
  ws.send(JSON.stringify({ id, method, params, sessionId }));
});
const waitFor = (method, sessionId, ms) => new Promise((resolve) => {
  const l = (msg) => { if (msg.method === method && msg.sessionId === sessionId) { listeners.splice(listeners.indexOf(l), 1); resolve(true); } };
  listeners.push(l);
  setTimeout(() => resolve(false), ms);
});

try {
  const { targetId } = await send('Target.createTarget', { url: 'about:blank' });
  const { sessionId } = await send('Target.attachToTarget', { targetId, flatten: true });
  await send('Page.enable', {}, sessionId);
  await send('Emulation.setDeviceMetricsOverride', metrics(width, height), sessionId);
  if (nojs) await send('Emulation.setScriptExecutionDisabled', { value: true }, sessionId);
  // requests in flight, for pages that scripts build
  // (requestId -> when it started)
  const open = new Map();
  let lastNetwork = Date.now();
  if (!nojs) {
    await send('Network.enable', {}, sessionId);
    listeners.push((msg) => {
      if (msg.sessionId !== sessionId || !msg.params) return;
      if (msg.method === 'Network.requestWillBeSent') open.set(msg.params.requestId, Date.now());
      else if (msg.method === 'Network.loadingFinished' || msg.method === 'Network.loadingFailed') open.delete(msg.params.requestId);
      else return;
      lastNetwork = Date.now();
    });
  }
  // a request that started less than OPEN ms ago and has not ended (one
  // open for longer is a long poll or a stream, which stays open)
  const OPEN = 5000;
  const young = () => { const now = Date.now(); for (const t of open.values()) if (now - t < OPEN) return true; return false; };
  const loaded = waitFor('Page.loadEventFired', sessionId, 20000);
  // (not awaited: navigating to a host that does not answer never returns)
  send('Page.navigate', { url }, sessionId).catch(() => {});
  await loaded;
  await new Promise((r) => setTimeout(r, nojs ? 300 : 1500));
  const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
  const evaluate = async (expression) => {
    // (while a navigation replaces the document, there is no context for a moment)
    for (let i = 0; ; i++) {
      try {
        const { result, exceptionDetails } = await send('Runtime.evaluate',
          { expression, returnByValue: true, awaitPromise: true }, sessionId);
        if (exceptionDetails) return 'error: ' + (exceptionDetails.exception?.description || exceptionDetails.text);
        return result.value;
      } catch (e) {
        if (i >= 20) throw e;
        await sleep(250);
      }
    }
  };
  // pages that scripts build: wait until the document (its URL, the
  // number of elements, the scrolling) has not changed for QUIET ms (at
  // most LIMIT ms), no request has started or ended for QUIET ms and none
  // that started recently is still open.  (A router that changes the
  // page after a click, as Next.js does, fetches first and changes the
  // URL and the page when the answer is there; a smooth scroll moves the
  // page for a while.)
  const settle = async (quiet, limit) => {
    let last = -1, since = Date.now();
    const start = Date.now();
    while (Date.now() - start < limit &&
           (Date.now() - since < quiet || Date.now() - lastNetwork < quiet || young())) {
      const value = await evaluate('[document.readyState, location.href, document.getElementsByTagName("*").length,'
                                   + ' Math.round(scrollY)].join(" ")');
      if (value !== last) { last = value; since = Date.now(); }
      await sleep(100);
    }
  };
  if (!nojs) await settle(3000, 30000);
  // (Chrome starts at about:blank: "back" must not go there, as Clairn has
  // no entry before the page)
  await send('Page.resetNavigationHistory', {}, sessionId).catch(() => {});
  if (command === 'scenario') {
    let outside = null, outsideAt = [0, 0];  // what another application drags over the page (drag-files)
    const mouse = (type, x, y, extra = {}) =>
      send('Input.dispatchMouseEvent', { type, x, y, button: 'none', ...extra }, sessionId);
    // Clairn's key names (src/platform/sbcl-window.lisp) -> DOM key, code, key code, text
    const KEYS = {
      return: ['Enter', 'Enter', 13, '\r'], enter: ['Enter', 'Enter', 13, '\r'],
      escape: ['Escape', 'Escape', 27], backspace: ['Backspace', 'Backspace', 8],
      tab: ['Tab', 'Tab', 9], space: [' ', 'Space', 32, ' '], delete: ['Delete', 'Delete', 46],
      left: ['ArrowLeft', 'ArrowLeft', 37], right: ['ArrowRight', 'ArrowRight', 39],
      up: ['ArrowUp', 'ArrowUp', 38], down: ['ArrowDown', 'ArrowDown', 40],
      'page-up': ['PageUp', 'PageUp', 33], 'page-down': ['PageDown', 'PageDown', 34],
      home: ['Home', 'Home', 36], end: ['End', 'End', 35], f5: ['F5', 'F5', 116],
    };
    const pressKey = async (spec) => {
      const parts = spec.split('+');
      const base = parts.pop();
      const mods = (parts.includes('Alt') ? 1 : 0) | (parts.includes('Ctrl') ? 2 : 0) |
                   (parts.includes('Meta') ? 4 : 0) | (parts.includes('Shift') ? 8 : 0);
      let k = KEYS[base.toLowerCase()];
      if (!k && base.length === 1) {
        const c = base.toLowerCase();
        k = [parts.includes('Shift') ? c.toUpperCase() : c, 'Key' + c.toUpperCase(),
             c.toUpperCase().charCodeAt(0), (mods & 7) ? undefined : (parts.includes('Shift') ? c.toUpperCase() : c)];
      }
      if (!k) { process.stdout.write(`unknown key ${spec}\n`); return; }
      const [key, code, vk, text] = k;
      const common = { key, code, windowsVirtualKeyCode: vk, nativeVirtualKeyCode: vk, modifiers: mods };
      const t = (mods & 3) ? undefined : text;
      // (the editing commands of the shortcuts are not run without being named)
      const command = (mods & 2) && { c: 'copy', x: 'cut', v: 'paste', a: 'selectAll' }[base.toLowerCase()];
      await send('Input.dispatchKeyEvent', { type: t ? 'keyDown' : 'rawKeyDown', ...common,
                                             ...(t ? { text: t, unmodifiedText: t } : {}),
                                             ...(command ? { commands: [command] } : {}) }, sessionId);
      await send('Input.dispatchKeyEvent', { type: 'keyUp', ...common }, sessionId);
    };
    // the middle of the first matching element with an area, brought into view (as Clairn)
    const middleOf = (selector) => evaluate(`(() => {
          const e = [...document.querySelectorAll(${JSON.stringify(selector)})].find((e) => {
            const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; });
          if (!e) return null;
          let r = e.getBoundingClientRect();
          const middle = r.top + r.height / 2;
          if (!(middle > 0 && middle < innerHeight)) {
            scrollTo(scrollX, scrollY + middle - innerHeight / 2); r = e.getBoundingClientRect(); }
          return [r.left + r.width / 2, r.top + r.height / 2]; })()`);
    const navigation = async (start) => {
      const loaded = waitFor('Page.loadEventFired', sessionId, 20000);
      await start();
      await loaded;
      await sleep(1000);
    };
    // the buttons held (mouse-down without mouse-up)
    const held = new Set();
    const heldButtons = () => (held.has('left') ? 1 : 0) | (held.has('right') ? 2 : 0) |
                              (held.has('middle') ? 4 : 0);
    let pageHeight = height, pageWidth = width;
    let pointer = null;           // the last position of mouse-move, mouse-down, mouse-up
    for (const step of steps) {
      const space = step.indexOf(' ');
      const name = space < 0 ? step : step.slice(0, space);
      const arg = space < 0 ? '' : step.slice(space + 1).trim();
      let input = true;
      if (name === 'scroll') {
        // (where the pointer is, as Clairn; at first the middle)
        const [wx, wy] = pointer || [width / 2, height / 2];
        await mouse('mouseMoved', wx, wy);
        await mouse('mouseWheel', wx, wy, { deltaX: 0, deltaY: parseFloat(arg) });
      } else if (name === 'hscroll') {
        // (where the pointer is, as Clairn; at first the middle)
        const [wx, wy] = pointer || [width / 2, height / 2];
        await mouse('mouseMoved', wx, wy);
        await mouse('mouseWheel', wx, wy, { deltaX: parseFloat(arg), deltaY: 0 });
      } else if (name === 'click-on') {
        // as Clairn: the first matching element with an area, its middle
        // brought into view when it is not in view.  (The scroll is
        // instant, whatever scroll-behavior says: a smooth scroll would
        // still move the element when it is clicked.  The click waits
        // until the element stays where it is.)
        const where = `(() => {
          const e = [...document.querySelectorAll(${JSON.stringify(arg)})].find((e) => {
            const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; });
          if (!e) return null;
          let r = e.getBoundingClientRect();
          const middle = r.top + r.height / 2;
          if (!(middle > 0 && middle < innerHeight)) {
            scrollTo({ left: scrollX, top: scrollY + middle - innerHeight / 2, behavior: 'instant' });
            r = e.getBoundingClientRect(); }
          return [Math.round(r.left + r.width / 2), Math.round(r.top + r.height / 2)]; })()`;
        let at = await evaluate(where);
        for (let i = 0; at && i < 30; i++) {
          await sleep(100);
          const again = await evaluate(where);
          if (!again || (again[0] === at[0] && again[1] === at[1])) { at = again; break; }
          at = again;
        }
        if (!at) { process.stdout.write(`no element ${arg}\n`); continue; }
        await mouse('mouseMoved', at[0], at[1]);
        await mouse('mousePressed', at[0], at[1], { button: 'left', clickCount: 1 });
        await mouse('mouseReleased', at[0], at[1], { button: 'left', clickCount: 1 });
      } else if (name === 'back' || name === 'forward') {
        await evaluate(`history.${name}()`);
      } else if (name === 'key' && /^(Ctrl\+R|F5|Ctrl\+r)$/.test(arg)) {
        // (the browser's own shortcuts do not reach the page through the protocol)
        await navigation(() => send('Page.reload', {}, sessionId));
      } else if (name === 'key' && /^Alt\+(Left|Right)$/.test(arg)) {
        await evaluate(`history.${arg.endsWith('Left') ? 'back' : 'forward'}()`);
      } else if (name === 'key') {
        await pressKey(arg);
      } else if (name === 'type') {
        await send('Input.insertText', { text: arg }, sessionId);
      } else if (name === 'click') {
        // Clairn's X Y is in its window: the page starts below the toolbar (36 px)
        const [x, y] = arg.split(/\s+/).map(Number);
        await mouse('mouseMoved', x, y - 36);
        await mouse('mousePressed', x, y - 36, { button: 'left', clickCount: 1 });
        await mouse('mouseReleased', x, y - 36, { button: 'left', clickCount: 1 });
      } else if (name === 'mouse-down' || name === 'mouse-up' || name === 'mouse-move') {
        const words = arg.split(/\s+/);
        // (drag-leave: where it was)
        const [x, y] = name === 'drag-leave' ? outsideAt : words.slice(0, 2).map(Number);
        outsideAt = [x, y];
        const button = words.includes('right') ? 'right' : words.includes('middle') ? 'middle' : 'left';
        const count = Number((words.find((w) => w.startsWith('count=')) || 'count=1').slice(6));
        const modifiers = (words.includes('alt') ? 1 : 0) | (words.includes('ctrl') ? 2 : 0) |
                          (words.includes('meta') ? 4 : 0) | (words.includes('shift') ? 8 : 0);
        pointer = [x, y - 36];
        if (name === 'mouse-move') {
          await mouse('mouseMoved', x, y - 36, { modifiers, buttons: heldButtons(),
                                                 button: held.size ? [...held][0] : 'none' });
        } else {
          if (name === 'mouse-down') held.add(button); else held.delete(button);
          await mouse(name === 'mouse-down' ? 'mousePressed' : 'mouseReleased', x, y - 36,
                      { button, clickCount: count, modifiers, buttons: heldButtons() });
        }
      } else if (['drag-files', 'drop-files', 'drop-text', 'drag-leave'].includes(name)) {
        // dragged from another application (Input.dispatchDragEvent), as
        // Clairn's commands: drag-files X Y [PATH...] (over the page),
        // drop-files X Y PATH..., drop-text X Y TEXT, drag-leave
        const words = arg.split(/\s+/);
        // (drag-leave: where it was)
        const [x, y] = name === 'drag-leave' ? outsideAt : words.slice(0, 2).map(Number);
        outsideAt = [x, y];
        const data = name === 'drop-text'
          ? { items: [{ mimeType: 'text/plain', data: arg.split(' ').slice(2).join(' ') }], dragOperationsMask: 19 }
          : { items: [], files: words.slice(2).filter((w) => w).map((w) => resolve(w)), dragOperationsMask: 19 };
        const drag = (type, d) => send('Input.dispatchDragEvent', { type, x, y: y - 36, data: d }, sessionId);
        if (name === 'drag-leave') {
          if (outside) await drag('dragCancel', outside);
          outside = null;
        } else {
          // (where it enters, dragenter then dragover, as Chrome on Linux
          // gets them from the system; a drop here fires a dragover first)
          if (!outside) { await drag('dragEnter', data); outside = data; }
          if (name === 'drag-files') await drag('dragOver', outside);
          else { await drag('drop', data); outside = null; }
        }
      } else if (name === 'drag') {
        // press, move in five steps, release (as Clairn)
        const [x1, y1, x2, y2] = arg.split(/\s+/).map(Number);
        await mouse('mouseMoved', x1, y1 - 36);
        await mouse('mousePressed', x1, y1 - 36, { button: 'left', clickCount: 1, buttons: 1 });
        for (let i = 1; i <= 5; i++)
          await mouse('mouseMoved', Math.round(x1 + (x2 - x1) * i / 5),
                      Math.round(y1 + (y2 - y1) * i / 5) - 36, { button: 'left', buttons: 1 });
        await mouse('mouseReleased', x2, y2 - 36, { button: 'left', clickCount: 1, buttons: 0 });
      } else if (name === 'hover-on' || name === 'dblclick-on') {
        const at = await middleOf(arg);
        if (!at) { process.stdout.write(`no element ${arg}\n`); continue; }
        await mouse('mouseMoved', at[0], at[1]);
        if (name === 'dblclick-on') {
          for (const clickCount of [1, 2]) {
            await mouse('mousePressed', at[0], at[1], { button: 'left', clickCount });
            await mouse('mouseReleased', at[0], at[1], { button: 'left', clickCount });
          }
        }
      } else if (name === 'focus-on') {
        const ok = await evaluate(`(() => { const e = document.querySelector(${JSON.stringify(arg)});
          if (!e) return false; e.focus(); return true; })()`);
        if (!ok) process.stdout.write(`no element ${arg}\n`);
      } else if (name === 'select-option') {
        // as the user chooses in the list: the value changes, then input and change
        const cut = arg.lastIndexOf(' ');
        const ok = await evaluate(`(() => { const e = document.querySelector(${JSON.stringify(arg.slice(0, cut))});
          if (!e) return false; const v = ${JSON.stringify(arg.slice(cut + 1))};
          const i = /^[0-9]+$/.test(v) && ![...e.options].some((o) => o.value === v) ? +v
                    : [...e.options].findIndex((o) => o.value === v);
          if (i < 0 || i >= e.options.length) return false;
          if (e.selectedIndex !== i) { e.selectedIndex = i;
            e.dispatchEvent(new Event('input', { bubbles: true, composed: true }));
            e.dispatchEvent(new Event('change', { bubbles: true })); }
          return true; })()`);
        if (!ok) process.stdout.write(`no option ${arg}\n`);
      } else if (name === 'reload') {
        await navigation(() => send('Page.reload', {}, sessionId));
      } else if (name === 'goto') {
        await navigation(() => { send('Page.navigate', { url: arg }, sessionId).catch(() => {}); });
      } else if (name === 'resize') {
        const [w, h] = arg.split(/\s+/).map(Number);
        pageHeight = h - 36; pageWidth = w;
        await send('Emulation.setDeviceMetricsOverride', metrics(w, pageHeight), sessionId);
      } else if (name === 'zoom') {
        zoom = parseFloat(arg);
        await send('Emulation.setDeviceMetricsOverride', metrics(pageWidth, pageHeight), sessionId);
      } else {
        input = false;
        if (name === 'wait') await sleep(parseInt(arg, 10) || 100);
        else if (name === 'eval') process.stdout.write(String(await evaluate(arg)) + '\n');
        else if (name === 'screenshot') {
          const { data } = await send('Page.captureScreenshot', { format: 'png' }, sessionId);
          writeFileSync(arg, Buffer.from(data, 'base64'));
          process.stdout.write(`screenshot ${arg}\n`);
        } else if (name === 'print-url') process.stdout.write(`url ${await evaluate('location.href')}\n`);
        else if (name === 'print-title') process.stdout.write(`title ${await evaluate('document.title')}\n`);
        else if (name === 'print-scroll') process.stdout.write(`scroll ${await evaluate(
          'Math.round(scrollY) + " of " + Math.round(document.documentElement.scrollHeight - innerHeight)')}\n`);
        else if (name === 'print-value') process.stdout.write(`value ${await evaluate(
          `(() => { const e = document.querySelector(${JSON.stringify(arg)}); return e ? e.value : '(no element)'; })()`)}\n`);
        else if (name === 'print-text') process.stdout.write(`text ${await evaluate(
          `(() => { const e = document.querySelector(${JSON.stringify(arg)});
                    return e ? e.textContent.replace(/\\s+/g, ' ').trim() : '(no element)'; })()`)}\n`);
        else if (name === 'print-count') process.stdout.write(`count ${await evaluate(
          `document.querySelectorAll(${JSON.stringify(arg)}).length`)}\n`);
        else process.stdout.write(`unknown command ${step}\n`);
      }
      // after an input: the page settles (a navigation loads its page)
      if (input) { await sleep(300); await settle(1000, 10000); }
    }
  } else if (command === 'screenshot') {
    if (!liveAnimations) {
      if (nojs) await send('Emulation.setScriptExecutionDisabled', { value: false }, sessionId);
      await send('Runtime.evaluate', { expression: settleAnimations }, sessionId);
      if (nojs) await send('Emulation.setScriptExecutionDisabled', { value: true }, sessionId);
      // (the next frame paints them so; with the scripts off, no
      // requestAnimationFrame comes back)
      await sleep(100);
    }
    const params = { format: 'png' };
    if (flags.has('--full')) {
      const { cssContentSize } = await send('Page.getLayoutMetrics', {}, sessionId);
      params.captureBeyondViewport = true;
      params.clip = { x: 0, y: 0, width: cssContentSize.width, height: Math.min(cssContentSize.height, 16000), scale: 1 };
    }
    const { data } = await send('Page.captureScreenshot', params, sessionId);
    writeFileSync(out, Buffer.from(data, 'base64'));
  } else {
    if (nojs) await send('Emulation.setScriptExecutionDisabled', { value: false }, sessionId);
    const { result, exceptionDetails } = await send('Runtime.evaluate',
      { expression: (liveAnimations ? '' : settleAnimations) + (scripts[command] || expression),
        returnByValue: true, awaitPromise: true }, sessionId);
    if (exceptionDetails) throw new Error(JSON.stringify(exceptionDetails));
    process.stdout.write(String(typeof result.value === 'string' ? result.value : JSON.stringify(result.value)) + '\n');
  }
  finish(0);
} catch (e) {
  console.error(e);
  finish(1);
}
