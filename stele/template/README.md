# __TITLE__

A desktop application written with Stele's GUI framework (`stele/ui`) and drawn by
Clairn: one executable for Linux (or macOS) that needs no browser and no
Node.js. During development it runs on SBCL and starts in a few seconds.

## Files

| file | what it is |
|---|---|
| `__NAME__.asd` | the ASDF system: its source files, its style sheets, and `:entry-point`, the function that shows the window |
| `src/package.lisp` | the package (it uses `stele/ui`) |
| `src/main.lisp` | the state (`*clicks*`), the window's interface (a greeting, a button, a count) and `main` |
| `css/app.css` | the look: the theme in `--ui-*` custom properties, and classes of panes |
| `stele.sexp` | the window: `:title`, `:width`, `:height`; `:app-id`, the class of the window (default: the name of the system, or of the executable) |
| `asdf.conf` | where Stele (Clairn, with `stele.asd`) is on this machine (not in git; `stele run` and `stele build` write it when it is missing). The `.asd` reads it when ASDF does not know the system `stele`, so SLIME, Lem or a plain SBCL can load the system with `(asdf:load-asd ".../__NAME__.asd")` and `(asdf:load-system "__NAME__")` |

Add a source file to the `src` module of `__NAME__.asd` and a style sheet to
its `css` module.

## Run it (SBCL)

```sh
stele run                 # in this directory
stele run --watch         # and reload the Lisp files when they are saved
stele run --swank 4005    # and a REPL server (SLIME: M-x slime-connect)
```

From a REPL (SLIME, Lem, a plain SBCL): the window runs in the main thread
of the Lisp (where GNOME draws its title bar on Wayland, and where macOS has
its windows), and SLIME's or Lem's REPL stays usable; from a REPL in a
terminal, `run` returns when the window is closed:

```lisp
(asdf:load-asd #p"/path/to/__NAME__/__NAME__.asd")
(asdf:load-system "__NAME__")
(asdf:load-system "stele/dev")      ; Clairn's backend
(stele/dev:run "__NAME__" :watch t)
```

- Saving a style sheet of `css/` changes the window at once.
- With `--watch`, saving a Lisp file compiles and loads it into the running
  application and renders every component again. If it does not compile,
  the errors are printed (file, form and message) and the window goes on with
  the code it had.
- With `--swank PORT`, what SLIME evaluates (`C-c C-c`, `C-x C-e`, the REPL)
  runs while the window waits between two frames, and then the window is
  rendered again. From a shell: `stele eval '(setf *clicks* 100)'`
  (evaluated in the package of the entry point).
- A redefined function takes effect when it is called by name: give
  callbacks as symbols (`:callback 'click`), not `#'click`.
- When a `define-interface` changes (its panes, layouts or their initargs,
  as `:text`), saving or evaluating it starts the application again: the
  entry point is called again; `defstate` variables keep their values.
  `(stele/dev:restart-application)` does it by hand.

## Build it (native executable)

```sh
stele build               # build/__NAME__ (takes several minutes and a few GB of memory)
stele build -O 1          # compiles the C in about half the time (development)
./build/__NAME__
```

The style sheets are part of the executable. At run time it loads SDL3,
SDL3_image, FreeType, HarfBuzz, fontconfig and OpenSSL with `dlopen`.

## Style it

`css/app.css` sets ui.css's custom properties (`--ui-accent`, `--ui-bg`,
`--ui-surface`, `--ui-fg`, `--ui-font`, `--ui-radius`...) and styles panes by
the `:class` given to them. `color-scheme: dark` on an element gives the dark
values of the `light-dark()` colors below it. `STELE_CSS=extra.css`
adds more style sheets (separated by colons), also read again when saved.
