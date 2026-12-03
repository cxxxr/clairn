# __TITLE__

A desktop application written with clysm's GUI framework `ui` and drawn by
Clairn: one executable for Linux (or macOS) that needs no browser and no
Node.js. During development it runs on SBCL and starts in a few seconds.

## Files

| file | what it is |
|---|---|
| `__NAME__.asd` | the ASDF system: its source files, its style sheets, and `:entry-point`, the function that shows the window |
| `src/package.lisp` | the package (it uses `ui`) |
| `src/main.lisp` | the state, the commands (menu items and keys), the interface and `main` |
| `css/app.css` | the look: the theme in `--ui-*` custom properties, and classes of panes |
| `clairn-ui.sexp` | the window: `:title`, `:width`, `:height`; `:app-id`, the class of the window (default: the name of the system, or of the executable) |

Add a source file to the `src` module of `__NAME__.asd` and a style sheet to
its `css` module.

## Run it (SBCL)

```sh
clairn-ui run                 # in this directory
clairn-ui run --watch         # and reload the Lisp files when they are saved
clairn-ui run --swank 4005    # and a REPL server (SLIME: M-x slime-connect)
```

- Saving a style sheet of `css/` changes the window at once.
- With `--watch`, saving a Lisp file compiles and loads it into the running
  application and renders every component again. If it does not compile,
  the errors are printed (file, form and message) and the window goes on with
  the code it had.
- With `--swank PORT`, what SLIME evaluates (`C-c C-c`, `C-x C-e`, the REPL)
  runs while the window waits between two frames, and then the window is
  rendered again. From a shell: `clairn-ui eval '(setf *status* "hello")'`
  (evaluated in the package of the entry point).
- A redefined function takes effect when it is called by name: give
  callbacks as symbols (`:print-function 'item-title`), not `#'item-title`.
- When the interface's panes or layouts change, `(clairn-ui/dev:restart-application)`
  shows it again (the state in `defstate` variables stays).

## Build it (native executable)

```sh
clairn-ui build               # build/__NAME__ (takes several minutes and a few GB of memory)
clairn-ui build -O 1          # compiles the C in about half the time (development)
./build/__NAME__
```

The style sheets are part of the executable. At run time it loads SDL3,
SDL3_image, FreeType, HarfBuzz, fontconfig and OpenSSL with `dlopen`.

## Style it

`css/app.css` sets ui.css's custom properties (`--ui-accent`, `--ui-bg`,
`--ui-surface`, `--ui-fg`, `--ui-font`, `--ui-radius`...) and styles panes by
the `:class` given to them. `color-scheme: dark` on an element gives the dark
values of the `light-dark()` colors below it. `CLAIRN_UI_CSS=extra.css`
adds more style sheets (separated by colons), also read again when saved.
