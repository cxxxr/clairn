#!/usr/bin/env node
// Reference data from Chrome, to compare Clairn against.
//
//   scripts/chrome-ref.mjs styles URL [WIDTH HEIGHT] [--nojs]      computed styles, JSON lines
//   scripts/chrome-ref.mjs rects URL [WIDTH HEIGHT] [--nojs]       border boxes, JSON lines
//   scripts/chrome-ref.mjs screenshot URL OUT.png [WIDTH HEIGHT] [--nojs] [--full]
//   scripts/chrome-ref.mjs eval URL EXPRESSION [WIDTH HEIGHT] [--nojs]
//
// Chrome is started headless and driven through the DevTools protocol.
import { spawn } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';

const argv = process.argv.slice(2);
const flags = new Set(argv.filter((a) => a.startsWith('--')));
const args = argv.filter((a) => !a.startsWith('--'));
const [command, url] = args;
let rest = args.slice(2);
let out = null, expression = null;
if (command === 'screenshot') out = rest.shift();
if (command === 'eval') expression = rest.shift();
const width = parseInt(rest[0] || '1280', 10);
const height = parseInt(rest[1] || '720', 10);
const nojs = flags.has('--nojs');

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
  // which Clairn applies (clairn.layout:*minimum-font-size*)
  `--window-size=${width},${height}`, 'about:blank',
], { stdio: ['ignore', 'ignore', 'pipe'] });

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
  await send('Emulation.setDeviceMetricsOverride', { width, height, deviceScaleFactor: 1, mobile: false }, sessionId);
  if (nojs) await send('Emulation.setScriptExecutionDisabled', { value: true }, sessionId);
  // requests in flight, for pages that scripts build
  let inflight = 0, lastNetwork = Date.now();
  if (!nojs) {
    await send('Network.enable', {}, sessionId);
    const open = new Set();
    listeners.push((msg) => {
      if (msg.sessionId !== sessionId || !msg.params) return;
      if (msg.method === 'Network.requestWillBeSent') open.add(msg.params.requestId);
      else if (msg.method === 'Network.loadingFinished' || msg.method === 'Network.loadingFailed') open.delete(msg.params.requestId);
      else return;
      inflight = open.size; lastNetwork = Date.now();
    });
  }
  const loaded = waitFor('Page.loadEventFired', sessionId, 20000);
  // (not awaited: navigating to a host that does not answer never returns)
  send('Page.navigate', { url }, sessionId).catch(() => {});
  await loaded;
  await new Promise((r) => setTimeout(r, nojs ? 300 : 1500));
  if (!nojs) {
    // pages that scripts build: wait until the number of elements has not
    // changed for 2 s (at most 20 s)
    let last = -1, since = Date.now();
    const start = Date.now();
    // ... and no request has started or ended for 1.5 s (a few may stay open)
    while (Date.now() - start < 20000 &&
           (Date.now() - since < 2000 || Date.now() - lastNetwork < 1500)) {
      const { result } = await send('Runtime.evaluate',
        { expression: 'document.getElementsByTagName("*").length', returnByValue: true }, sessionId);
      if (result.value !== last) { last = result.value; since = Date.now(); }
      await new Promise((r) => setTimeout(r, 250));
    }
  }
  if (command === 'screenshot') {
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
      { expression: scripts[command] || expression, returnByValue: true }, sessionId);
    if (exceptionDetails) throw new Error(JSON.stringify(exceptionDetails));
    process.stdout.write(String(typeof result.value === 'string' ? result.value : JSON.stringify(result.value)) + '\n');
  }
  finish(0);
} catch (e) {
  console.error(e);
  finish(1);
}
