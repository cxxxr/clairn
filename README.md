# Clairn

A web browser written from scratch in Common Lisp. Goals and assumptions are in [docs/tech-stack.md](docs/tech-stack.md) (Japanese).

URL parsing, HTTP, decompression (gzip, Brotli), text encodings, HTML parsing, CSS, DOM, style computation, layout, painting, and the JavaScript engine are all Common Lisp code in this repository. The same code runs on both **clysm** (Common Lisp → WebAssembly GC) and **SBCL**. Only TLS, windowing and input, font rasterization and shaping, and image decoding use existing implementations.

| | clysm | SBCL |
|---|---|---|
| TLS and sockets | Node.js `node:tls` / `node:net` | OpenSSL (cl+ssl), sb-bsd-sockets |
| Window and input | An Electron window (just one `<canvas>`) | SDL3 |
| Fonts | Canvas 2D (`measureText`, `fillText`) | fontconfig, FreeType, HarfBuzz |
| Drawing | Canvas 2D | Own software rasterizer |
| Image decoding | `createImageBitmap` | SDL3_image |

## Running

Requirements: SBCL with Quicklisp, Node.js 24, and a clysm checkout (`~/src/clysm`, or set `CLYSM` to the path of `bin/clysm`). The SBCL build uses the shared libraries libssl, libSDL3, libSDL3_image, libfreetype, libharfbuzz, libz, and `fc-match`. The clysm build installs Electron from npm into `electron/` on first run.

```sh
# Open a window
scripts/clairn-sbcl open https://ja.wikipedia.org/wiki/Common_Lisp
scripts/clysm-build && scripts/clairn-clysm open https://ja.wikipedia.org/wiki/Common_Lisp
```

In the window you can click links, scroll with the wheel or arrow keys, go back (Alt+←, Backspace, or ◀ on the toolbar), go forward (Alt+→), reload (F5), and enter a URL (Ctrl+L).

Page scripts run on Clairn's own JavaScript engine. Pass `--nojs` to disable them.

Headless commands (the same for `scripts/clairn-sbcl` and `scripts/clairn-clysm`):

| Command | Output |
|---|---|
| `fetch URL` | The fetched and decoded HTML |
| `dump-dom URL` | The DOM tree (html5lib-tests format) |
| `style URL` | Computed style of each element (JSON Lines) |
| `rects URL [WIDTH HEIGHT]` | Border box of each element (JSON Lines) |
| `boxes URL` | The box tree after layout |
| `shown URL` | Visible text, images, and links |
| `screenshot URL FILE.png [WIDTH HEIGHT [full]]` | Render to PNG |
| `time URL` | Time of each stage from fetch to paint |
| `eval URL EXPR` | Load the page, then evaluate a JavaScript expression |
| `open URL COMMAND...` | Drive the browser without a window (`click X Y`, `click-on SELECTOR`, `type TEXT`, `key Enter`, `scroll DY`, `back`, `forward`, `eval EXPR`, `screenshot FILE`, `print-url`, ...) |

### Local code maps

For gzip-packed HTML exported by [code-map](https://github.com/rooms-dev/code-contractor) (data version 9), open the file with Python 3 and the SBCL browser:

```sh
scripts/clairn-code-map repo-map.html
scripts/clairn-code-map repo-map.html -o expanded.html
```

The first command opens a temporary HTML file and removes it when Clairn exits. The second saves a standalone copy for repeated viewing. The original stays intact. The copy takes more space because the tool expands the compressed JSON and the viewer's embedded XZ module, and prepares source rows for repository maps. Use the original for sharing or importing into code-map. The copy has its own file URL.

## Desktop applications

**Stele**: programs written with Stele's GUI framework (`stele/ui/`, modelled on CAPI and CLIM; it was clysm's `ui`) can be built into one executable drawn by Clairn, with no browser, Electron or Node.js at run time: `bin/stele new`, `run --watch`, `build` and `package`. See [docs/desktop-apps.md](docs/desktop-apps.md) and, for a new machine, [docs/stele-setup.md](docs/stele-setup.md) (Japanese) and [chapter 18 of Stele's manual](docs/stele/guide/18-native.md) (Japanese; the whole manual is [docs/stele/](docs/stele/README.md)).

## Testing

```sh
scripts/test-sbcl            # Tests (SBCL). For one part: scripts/test-sbcl clairn/html-tests, etc.
scripts/test-clysm           # Tests (clysm)
```

Checks for each milestone (section 3.1 of docs/tech-stack.md), using Chrome (`google-chrome`) as the reference. Each runs on both clysm and SBCL.

| | Script | What it checks |
|---|---|---|
| M1 Fetch | `scripts/clairn-* fetch URL` | HTML of 4 pages matches curl |
| M2 Parse | `scripts/test-* clairn/html-tests`, `dump-dom` | html5lib-tests: 7032 tokenizer and 1784 tree construction tests |
| M3 Style | `scripts/check-m3` | Computed styles against Chrome's `getComputedStyle` |
| M4 Display | `scripts/check-m4`, `scripts/check-window` | All text, images, and links are shown, with nothing overlapping or hidden, compared with Chrome. The window is driven by real input events |
| M5 Browsing | `scripts/check-m5`, `scripts/check-window` | Following links, scrolling, back, forward |
| M6 Layout | `scripts/check-m6` (`scripts/layout-diff URL`) | Rectangles of all elements against Chrome's `getBoundingClientRect` (no JavaScript) |
| M7 JavaScript | `scripts/check-m7`, `scripts/check-m7-sites` | Adding, completing, and deleting in TodoMVC. NHK, GitHub, Yahoo! JAPAN, and Zenn with JavaScript, compared with Chrome (readable, layout, following links and going back) |

### Results (2026-11-29, both clysm and SBCL)

| | Result |
|---|---|
| M1 Fetch | All 4 pages are fetched |
| M2 Parse | Passes 7032 tokenizer and 1784 tree construction tests from html5lib-tests |
| M3 Style | Computed styles of all elements on 3 sites match Chrome (0 differences) |
| M4 Display, M5 Browsing | All target pages pass the "readable" check. Links, scrolling, back, and forward work in the window |
| M6 Layout | Rectangle match: gigamonkeys 100%, cliki.net 99.5%, Hacker News 99.7%, paulgraham 100%, lisp-lang 98%, lem-project 100%, common-lisp.net 100%, Wikipedia 99.1% (95.4% on clysm). Every site passes "readable". The float target was switched from `www.gnu.org/software/emacs/`, which was unreachable, to `www.cliki.net` (an archived copy of the gnu.org page scores 100% on both) |
| M7 JavaScript | TodoMVC (ES6, React) add, complete, and delete give the same result as Chrome. Rectangle match with JavaScript is in the table below. Every site passes "readable", and links can be followed and returned from |

The four final-goal sites (Wikipedia, GitHub, Yahoo! JAPAN, and the Zenn top page and an article) and NHK pass "readable", "same layout", and "navigable" in `scripts/check-m7-sites` on both clysm and SBCL. Rectangle match against Chrome with JavaScript:

| Site | SBCL | clysm |
|---|---|---|
| Wikipedia (Common Lisp) | 99.2% | 98.0% |
| NHK | 99.6% | 99.6% |
| GitHub (cxxxr/clysm) | 99.5% | 99.4% |
| Yahoo! JAPAN | 88–93% | 91% |
| Zenn top | 98.9% | 98.7% |
| Zenn article | 96.9% | 96.9% |

To compare the same content, use `scripts/snapshot-diff URL`. It saves the document Chrome builds after running scripts, then both browsers lay it out without scripts. With this method: Yahoo! JAPAN 98.9% (98.9% on clysm too), Zenn 99.9%, GitHub 99.6%, NHK 99.6%, Wikipedia 99.2%.

Yahoo! JAPAN changes its ads and news feed on every load. Ads are excluded (`--ignore`); the remaining difference comes from different articles (e.g. headline line counts). Two loads in Chrome compared with each other also give only 91–94%.

`scripts/chrome-ref.mjs` gets Chrome's computed styles, rectangles, and screenshots over the DevTools protocol. Set `CLAIRN_CACHE` to a directory to store fetched responses there and reuse them (for development).

## Source

| Path | Contents |
|---|---|
| `src/url.lisp`, `src/encoding/`, `src/net/` | URL (WHATWG), text encodings (WHATWG Encoding), HTTP/1.1 and fetching |
| `src/dom.lisp`, `src/html/` | DOM, HTML tokenizer and tree construction |
| `src/css/` | CSS syntax, selectors, values, properties, cascade, computed style |
| `src/layout/` | Box generation, block, inline, float, positioning, tables, flex, grid |
| `src/paint/` | Display list |
| `src/regex/`, `src/js/` | ECMAScript regular expressions, JavaScript engine |
| `src/script/` | DOM and Web API bindings |
| `src/browser/`, `src/main.lisp` | Page loading, window control, commands |
| `src/platform/` | Implementation- and host-specific code (`sbcl*.lisp` and `clysm*.lisp` define the same functions) |
| `electron/` | A minimal Electron shell that only opens the window for the clysm build |
| `tests/`, `scripts/` | Tests and comparison with Chrome |

## License

MIT. See [LICENSE](LICENSE).
