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
const interactive = args[0] === 'open';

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
    show: interactive,
    backgroundColor: '#ffffff',
    title: 'Clairn',
    webPreferences: {
      nodeIntegration: true, contextIsolation: false, sandbox: false,
      backgroundThrottling: false,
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
  win.on('closed', () => app.exit(exitCode));
});

app.on('window-all-closed', () => app.exit(exitCode));
