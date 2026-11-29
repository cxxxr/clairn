// The Electron shell of Clairn on clysm.
//
// Clairn itself (URL, HTTP, HTML, CSS, layout, paint, JavaScript) is the
// WebAssembly module build/clairn.wasm, compiled from Common Lisp by clysm.
// This process only opens a window whose page has one <canvas>; the module
// runs in that page and uses the host for what docs/tech-stack.md allows:
// the window and input, text measuring and rasterizing (Canvas 2D), image
// decoding, and TLS sockets (Node.js).  The page's own HTML parser, CSS,
// layout and JavaScript engine take no part in showing web pages.
//
//   electron . -- COMMAND ARGS...        e.g.  open URL, screenshot URL out.png
//
// Commands other than "open" run without showing the window.
const { app, BrowserWindow, ipcMain } = require('electron');
const path = require('node:path');
const { execFileSync } = require('node:child_process');

const dash = process.argv.indexOf('--');
const args = dash >= 0 ? process.argv.slice(dash + 1) : ['open', 'about:blank'];
const interactive = args[0] === 'open' && args.length <= 2;

// For tests: CLAIRN_WINDOW_TEST holds steps separated by ";" that are sent
// to the page as real input events, as scripts/check-window does:
//   wheel N (notches down) | click X Y | key NAME [ctrl|alt|shift] | wait MS | shot FILE | quit
const testSteps = interactive && process.env.CLAIRN_WINDOW_TEST
  ? process.env.CLAIRN_WINDOW_TEST.split(';').map((s) => s.trim()).filter(Boolean)
  : null;

app.commandLine.appendSwitch('js-flags', '--stack-size=3900');
if (!interactive) app.disableHardwareAcceleration();

// the families that fontconfig gives for the generic names, as in SBCL
function fcFamily(pattern) {
  try {
    return execFileSync('fc-match', ['-f', '%{family[0]}', pattern], { encoding: 'utf8' }) || undefined;
  } catch { return undefined; }
}

let exitCode = 0;

app.whenReady().then(() => {
  const standard = fcFamily('clairn nonexistent font');
  const win = new BrowserWindow({
    width: 1280, height: 800,
    show: interactive && !testSteps,
    backgroundColor: '#ffffff',
    title: 'Clairn',
    webPreferences: {
      nodeIntegration: true, contextIsolation: false, sandbox: false,
      backgroundThrottling: false,
      ...(testSteps ? { offscreen: true } : {}),
      minimumFontSize: 0,
      defaultFontFamily: {
        standard, serif: fcFamily('serif'), sansSerif: fcFamily('sans-serif'),
        monospace: fcFamily('monospace'),
      },
      defaultFontSize: 16, defaultMonospaceFontSize: 13,
    },
  });
  win.setMenuBarVisibility(false);
  ipcMain.on('clairn-args', (event) => {
    event.returnValue = {
      args,
      // system-ui is the family that fontconfig gives for sans-serif, as on SBCL
      // and in Chrome without a desktop's settings
      systemUi: fcFamily('sans-serif'),
      wasm: process.env.CLAIRN_WASM || path.join(__dirname, '..', 'build', 'clairn.wasm'),
      clysmRoot: process.env.CLYSM_ROOT || path.join(process.env.HOME, 'src', 'clysm'),
      cwd: process.cwd(),
    };
  });
  ipcMain.on('clairn-output', (event, fd, text) => {
    (fd === 2 ? process.stderr : process.stdout).write(text);
    event.returnValue = null;
  });
  ipcMain.on('clairn-exit', (event, code) => {
    exitCode = code;
    event.returnValue = null;
    setImmediate(() => app.exit(code));
  });
  ipcMain.on('clairn-title', (event, title) => { win.setTitle(title); });
  win.webContents.on('console-message', (event) => {
    if (process.env.CLAIRN_CONSOLE) process.stderr.write(`[console] ${event.message}\n`);
  });
  win.webContents.on('render-process-gone', (event, details) => {
    process.stderr.write(`renderer gone: ${details.reason}\n`);
    app.exit(70);
  });
  win.loadFile(path.join(__dirname, 'index.html'));
  if (testSteps) runTest(win, testSteps);
  win.on('closed', () => app.exit(exitCode));
});

app.on('window-all-closed', () => app.exit(exitCode));

// ---- tests of the window (CLAIRN_WINDOW_TEST)

async function runTest(win, steps) {
  const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
  const contents = win.webContents;
  await new Promise((r) => contents.once('did-finish-load', r));
  // the page says "clairn-ready" on the console when it handled an event
  let idle = 0;
  ipcMain.on('clairn-idle', () => { idle++; });
  const settle = async () => {
    // wait until the page has handled what it was sent (it reports each event)
    const seen = idle;
    for (let i = 0; i < 600 && idle === seen; i++) await sleep(50);
    await sleep(100);
  };
  await settle();     // the first page
  const keys = { left: 'Left', right: 'Right', up: 'Up', down: 'Down', pagedown: 'PageDown',
                 end: 'End', home: 'Home', return: 'Return' };
  const held = new Set();
  for (const step of [...steps, 'quit']) {
    const [name, ...rest] = step.split(/\s+/);
    const n = rest.map((x) => parseInt(x, 10));
    if (name === 'wheel') {
      contents.sendInputEvent({ type: 'mouseWheel', x: 400, y: 400, deltaX: 0, deltaY: -n[0] * 100 });
      await settle();
    } else if (name === 'click' || name === 'down' || name === 'up') {
      // click X Y | down X Y [right|middle] | up X Y [right|middle]
      const button = rest.includes('right') ? 'right' : rest.includes('middle') ? 'middle' : 'left';
      if (name !== 'up') contents.sendInputEvent({ type: 'mouseDown', x: n[0], y: n[1], button, clickCount: 1 });
      if (name !== 'down') contents.sendInputEvent({ type: 'mouseUp', x: n[0], y: n[1], button, clickCount: 1 });
      if (name === 'down') held.add(button); else held.delete(button);
      await settle();
    } else if (name === 'move') {
      // (with the buttons that are held: a drag)
      contents.sendInputEvent({ type: 'mouseMove', x: n[0], y: n[1],
                                modifiers: [...held].map((b) => b + 'ButtonDown') });
      await settle();
    } else if (name === 'key') {
      const modifiers = rest.slice(1).map((m) => ({ ctrl: 'control' }[m] || m));
      contents.sendInputEvent({ type: 'keyDown', keyCode: keys[rest[0]] || rest[0], modifiers });
      contents.sendInputEvent({ type: 'keyUp', keyCode: keys[rest[0]] || rest[0], modifiers });
      await settle();
    } else if (name === 'wait') {
      await sleep(n[0] || 100);
    } else if (name === 'shot') {
      await sleep(200);
      const image = await contents.capturePage();
      require('node:fs').writeFileSync(rest[0], image.toPNG());
      process.stdout.write(`shot ${rest[0]}\n`);
    } else if (name === 'quit') {
      app.exit(0);
    }
  }
}
