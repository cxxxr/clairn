# Stele's GUI framework: how it works

This is how Stele's GUI framework (`stele/ui/`, the package `STELE/UI`) is
made; it was the part "GUI framework" of clysm's
[docs/INTERNALS.md](https://github.com/cxxxr/clysm/blob/main/docs/INTERNALS.md),
when the framework was clysm's `ui/`.  The manual for those who write
applications is [README.md](README.md) (in Japanese).  The commands are run in
the root of Clairn; `$CLYSM` is clysm's `bin/clysm`.

`scripts/test-stele-ui` reads the table "What of CAPI and CLIM is here" below
(every name it gives must be in the package `STELE/UI`).

## GUI framework

The complete manual — a user guide (in Japanese) and a reference of every
exported symbol — is [docs/stele/README.md](README.md).
`scripts/stele-web-new DIRECTORY` makes a new application for a browser or
Electron anywhere; `bin/stele new` one that Clairn draws (chapter 18 of the
manual).

`stele/ui/` is a framework for graphical applications. The state of an application
is ordinary CLOS objects and variables, and the screen follows them: a
component is rendered again when a slot or variable that it read is set. No
code tells the screen to update.

```lisp
(stele/ui:defmodel todo ()                       ; DEFCLASS, with observed slots
  ((text :initarg :text :accessor todo-text)
   (done :initform nil :accessor todo-done)))

(stele/ui:defstate *todos* nil)                  ; an observed global variable

(stele/ui:defcomponent todo-item (todo &state (hover nil))
  (:li :class (if (todo-done todo) "done" nil)
       :on-mouseenter (lambda (e) (setf hover t))
       :on-mouseleave (lambda (e) (setf hover nil))
    (:input :type "checkbox" :checked (todo-done todo)
            :on-change (lambda (e) (setf (todo-done todo) (not (todo-done todo)))))
    (todo-text todo)
    (when hover
      (:button :on-click (lambda (e) (setf *todos* (remove todo *todos*))) "×"))))

(stele/ui:defcomponent todo-list ()
  (:div
    (:ul (mapcar (lambda (todo) (stele/ui:keyed todo (todo-item todo))) *todos*))
    (:p (count-if-not #'todo-done *todos*) " left")))

(stele/ui:mount (todo-list) "#app")
(push (make-instance 'todo :text "write Lisp") *todos*)    ; the list shows it
```

* **Markup** — in the body of `defcomponent` (and in `stele/ui:html`), a list that
  starts with a keyword is an element: `(:tag :property value ... child ...)`.
  Everything else is Lisp, so conditions and loops are `if`, `when`, `mapcar`
  or `loop`. A child is a node, a string or number, `nil` (nothing) or a list
  of children. `:on-<event>` properties are functions called with the event,
  `:on-mount` one called with the node once it is on the screen.
* **`defmodel`** is `defclass` with the metaclass `stele/ui:model-class`, whose
  `slot-value-using-class` methods record the component that reads a slot and
  invalidate it when the slot is written. **`defstate`** defines a global place
  with the same behaviour (a symbol macro, so `setf`, `push`, `incf` work).
  Only assignments are seen: replace a list instead of modifying its conses.
* **`defcomponent`** defines a function that returns a node and a class for
  the instances on the screen; `stele/ui:render` is a generic function, and
  `stele/ui:mounted` / `stele/ui:unmounted` are called when an instance appears and
  disappears. Variables after `&state` belong to the instance. A component
  called again with `equal` arguments is not rendered again, and `stele/ui:keyed`
  children keep their instance when the list is reordered.
* **Updates** are collected and applied once after the event handler has
  returned (`stele/ui:flush`), by comparing the new description of each invalidated
  component with the previous one and changing only what differs.
  `(stele/ui:autorun function)` runs a function again whenever state it read
  changes (saving, the window title).
* **Backends** — the framework changes the screen through a dozen generic
  functions (`stele/ui:make-element-node`, `stele/ui:set-property`, `stele/ui:insert-node`…).
  `stele/ui/dom.lisp` implements them for the browser's DOM; `stele/ui/sexp.lisp` builds
  S-expressions and records every change, so components are tested without a
  browser (`scripts/test-stele-ui`, `tests/stele/ui/`).

An application is compiled together with the framework (`stele/ui/desktop.lisp`
only if it is also a desktop application):

```
$ $CLYSM compile stele/ui/ui.lisp stele/ui/command.lisp stele/ui/dom.lisp stele/ui/desktop.lisp app.lisp -o app.wasm
```

### Panes, layouts and interfaces

On top of the components, `stele/ui/pane.lisp` has ready-made panes in the manner
of CAPI: an application describes its window as an interface of panes in
layouts, without markup.

```lisp
(stele/ui:define-interface greeter ()
  ((count :initform 0 :accessor greeter-count))             ; observed slots
  (:panes
   (name-input stele/ui:text-input-pane :placeholder "Your name")
   (greet stele/ui:push-button :text "Greet"
          :callback (lambda (data interface) (incf (greeter-count interface))))
   (message stele/ui:title-pane
            :text (stele/ui:computed (format nil "Hello, ~A! (~D)"
                                       (stele/ui:text-input-pane-text name-input)
                                       (greeter-count stele/ui:interface)))))
  (:layouts
   (main stele/ui:column-layout '(top message))
   (top stele/ui:row-layout '(name-input greet)))
  (:default-initargs :title "Greeter"))

(stele/ui:display (make-instance 'greeter))                       ; in "#app"
```

* **Panes are models**: what a pane shows is in its slots, and the screen
  follows `setf` of an accessor — `(setf (stele/ui:button-text button) "Again")`,
  `(setf (stele/ui:collection-items list) items)`, `(setf (stele/ui:pane-enabled pane) nil)`.
  A slot of any model can be given `(stele/ui:computed form)`, a value that follows
  the state `form` reads, or `(stele/ui:binding place)`, which makes the slot that
  place in both directions: `:text (stele/ui:binding (contact-name contact))` is a
  field that edits the name.
* **The panes**: `title-pane`, `display-pane`, `text-input-pane`,
  `multi-line-text-input-pane`, `push-button` (with `:callback`, or
  `:command` for a [command](#commands)), `check-button`, the choices
  `list-panel`, `multi-column-list-panel`, `option-pane`, `radio-button-panel`,
  `check-button-panel` and `tree-view` (`:items`, `:print-function`,
  `:interaction`, `:selection-callback`, `:action-callback`;
  `stele/ui:choice-selected-item`; the arrow keys select, and a click on the title
  of a table column with `:sort` sorts by it), `slider`, `progress-bar`, `toolbar` (buttons
  for commands) and `application-pane`, whose `:display-function` returns
  markup; also `password-pane`, `editor-pane`, `radio-button`,
  `push-button-panel`, `text-input-choice` (a field with texts to choose
  from), `color-pane`, `image-pane` and `browser-pane`. A `list-panel` with
  `:filter` has a field that narrows it. Callbacks get what `:callback-type` says, by default the data and
  the interface.
* **The layouts**: `column-layout`, `row-layout` (with `:ratios`, and
  `:divider` in the description for a border the user drags), `grid-layout`,
  `tab-layout`, `switchable-layout`, `simple-layout` and `pinboard-layout`
  (panes at given positions). A description names panes of the
  interface, or contains panes and strings.
* **`define-interface`** is `defmodel` plus `:panes` and `:layouts`; the
  initarg forms see `stele/ui:interface` and the panes made before them.
  `stele/ui:display` shows an interface in an element of the page (`stele/ui:contain` a
  single pane), with `:menu-bar t` under the menus of the commands (in the
  desktop application they are in its menu bar instead).
* **A new kind of pane** is a class and a method of `stele/ui:render-pane` that
  returns markup; `(stele/ui:pane-node pane)` puts a pane into markup.
* **The look** is `stele/ui/ui.css`, linked from the page: light and dark, and
  custom properties (`--ui-accent`, `--ui-radius`, `--ui-font`…) to change it.

```
$ $CLYSM compile stele/ui/ui.lisp stele/ui/command.lisp stele/ui/present.lisp stele/ui/pane.lisp \
    stele/ui/dialog.lisp stele/ui/graphics.lisp stele/ui/stream.lisp stele/ui/dom.lisp app.lisp -o app.wasm
```

The framework is also a set of ASDF systems (`stele.asd`, at the root of
Clairn): `stele` is the framework without a backend, `stele/sexp`,
`stele/dom` and `stele/desktop` add a backend, and `stele/editor` is the code
editor (`stele/ui/editor/`, a pane).  A program, or a backend of another
program (Clairn's `clairn/stele`, which draws the application itself),
depends on them, also natively:

```
$ $CLYSM build --asd stele.asd --system stele/dom app.lisp -o app.wasm
$ $CLYSM build --target native --asd stele.asd --system stele/sexp tests/stele/ui/pane.lisp -o pane
```

### Menus

An interface has menus of its own, besides those of the [commands](#commands):

```lisp
(stele/ui:define-interface editor ()
  ((wrap :initform nil :accessor editor-wrap))
  (:panes (text stele/ui:editor-pane :pane-menu 'edit-menu))     ; the menu of a right click
  (:menus
   (file-menu "&File" (("&Save" :key "CmdOrCtrl+S" :enabled (stele/ui:computed (dirty-p stele/ui:interface))
                                :callback (lambda (data interface) (save interface)))
                       export-menu                          ; a menu in the menu
                       :separator
                       quit))                               ; a command
   (export-menu "&Export" (("as &Text" :data :text :callback 'export) ("as &HTML" :data :html :callback 'export)))
   (edit-menu "&Edit" (("&Wrap lines" :checked (stele/ui:binding (editor-wrap stele/ui:interface))))))
  (:menu-bar file-menu edit-menu :commands))               ; then the menus of the commands
```

An entry has a title (the character after `&` is its mnemonic: Alt and the
mnemonic of a menu opens it, the mnemonic of an entry chooses it), a
`:callback`, a `:key`, `:enabled`, and with `:checked` a check mark that is
a slot — all of which may be `computed` or `binding`. In the desktop
application the same menus, with their check marks and menus in menus, are
in the menu bar of the application. `:pane-menu` of a pane is a menu, the
name of one or a function that returns the items for `stele/ui:popup-menu`.

### Windows

`(stele/ui:display interface :window t)` shows an interface in a window above the
application: the user moves it by its title, resizes it at its corner,
maximizes it (a double click on the title) and closes it; a click brings it
to the top. `stele/ui:raise-interface`, `stele/ui:tile-windows` and `stele/ui:cascade-windows`
arrange the windows, `(stele/ui:interface-window interface)` is the window with
its `window-x`, `-y`, `-width`, `-height`, and the `:destroy-callback` of an
interface is called when it is closed. A `stele/ui:docking-layout` shows panes
with a title bar each, `(title pane)`, that the user takes out into windows
of their own and back.

### Stream panes and the interactor

A `stele/ui:stream-pane` (`stele/ui/stream.lisp`) is a character output stream, as the
panes of CLIM are: what is written to it is what it shows.

```lisp
(format pane "~D contacts, the first is " (length *contacts*))
(stele/ui:present (first *contacts*) 'contact :stream pane)       ; a presentation in the text
(stele/ui:with-text-style (pane :bold t) (princ "Total" pane))
(stele/ui:formatting-table (pane)
  (dolist (contact *contacts*)
    (stele/ui:formatting-row (pane)
      (stele/ui:formatting-cell (pane) (stele/ui:present contact 'contact :stream pane))
      (stele/ui:formatting-cell (pane :align :right) (princ (contact-age contact) pane)))))
```

`(stele/ui:with-output-as-presentation (pane object type) ...)` makes what is
written a presentation, `stele/ui:formatting-item-list` lays cells out in columns,
`stele/ui:write-markup` writes markup and `stele/ui:window-clear` forgets everything.
With a `:display-function`, the pane shows what that function writes and
calls it again when state it read has changed.

A `stele/ui:interactor-pane` also has a line for commands, typed by their names
with their arguments (`Rename contact Ada "Ada Lovelace"`): Tab completes the
name of a command and what an argument can be, the arrows recall earlier
lines, and what the command prints is in the pane (`*standard-output*` is
the interactor while a command runs). An argument that is missing is asked
for in that line — whoever invoked the command, a menu too — and the user
types it or clicks a presentation, also one in the output of the interactor.
For the objects of an application to be typed, it defines how they are read:

```lisp
(defmethod stele/ui:accept-from-string ((name (eql 'contact)) type string)
  (let ((contact (find string *contacts* :key #'contact-name :test #'string-equal)))
    (values contact (and contact t))))
(defmethod stele/ui:presentation-type-choices ((name (eql 'contact)) type)   ; for completion
  (mapcar #'contact-name *contacts*))
```

### Drawing

An `stele/ui:output-pane` (`stele/ui/graphics.lisp`) shows what its `:display-callback`
draws with `stele/ui:draw-line`, `draw-lines`, `draw-rectangle`, `draw-circle`,
`draw-ellipse`, `draw-arc`, `draw-polygon`, `draw-path` and `draw-string`:

```lisp
(make-instance 'stele/ui:output-pane
  :view-width 200 :view-height 100                 ; its coordinates, scaled to the pane
  :press-callback (lambda (pane x y) ...)          ; also :motion-callback, :release-callback
  :display-callback
  (lambda (pane)
    (stele/ui:with-graphics-state (pane :foreground "steelblue" :thickness 2)
      (stele/ui:draw-lines pane (route-points *route*)))
    (dolist (city *cities*)
      (stele/ui:with-output-as-presentation (city 'city) ; a shape that is a city
        (stele/ui:draw-circle pane (city-x city) (city-y city) 4 :filled t)))))
```

`stele/ui:graph-pane` draws items and what its `:children-function` returns for
them as boxes joined by edges (`:direction :left-right` or `:top-down`),
selected and activated like the items of a list, and `stele/ui:draw-image` draws an
image.

The graphics state is keyword arguments (`:foreground`, `:filled`, `:fill`,
`:thickness`, `:dashes`, `:opacity`, `:class`) with the defaults of
`stele/ui:with-graphics-state`; `with-graphics-translation`, `-rotation` and
`-scale` transform, and `with-drawing-group` makes one shape of several. A
drawing is a tree of shapes (SVG), not pixels: the callback runs again when
state it read has changed and only the shapes that differ change, and a
shape can be a presentation like anything else on the screen.

### Presentations and commands with typed arguments

After CLIM (`stele/ui/present.lisp`): what is shown with `stele/ui:present` or
`stele/ui:with-output-as-presentation` remembers the object it stands for and its
presentation type, and a command says what its arguments are.

```lisp
(stele/ui:define-command (delete-contact :menu "Contact" :label "Delete…")
    ((contact 'contact :prompt "Click the contact to delete"))
  ...)
(stele/ui:define-command (rename-contact :menu "Contact") ((contact 'contact) (name 'string))
  (setf (contact-name contact) name))

(stele/ui:defcomponent favourites ()
  (:p (mapcar #'stele/ui:present *favourites*)))                  ; contacts on the screen
(make-instance 'stele/ui:list-panel :items *contacts* :presentation-type 'contact ...)

(stele/ui:define-presentation-to-command-translator click-contact (contact show-contact) (object)
  (list object))                                            ; a click calls SHOW-CONTACT
```

* Invoked without its arguments (from a menu, a button, its key),
  a command asks for them one after the other (`stele/ui:accept`): for a
  contact, the presentations of contacts anywhere on the screen are
  highlighted and a click on one supplies it (Escape cancels); a `string`,
  `integer`, `number`, `boolean` or `(member ...)` is asked for in a dialog.
  `stele/ui:accept-presentation-type` has a method for each way of asking.
* A right click on a presentation shows the commands that apply to it: its
  translators, and the commands whose first parameter has its type.
* A presentation type is the name of a class or another type specifier;
  `stele/ui:define-presentation-type` gives one supertypes and a description, and
  methods of `stele/ui:present-object` say how objects are shown.

* `stele/ui:define-drag-and-drop-translator` says what dragging a presentation of
  one type onto one of another does: `(contact group move-to-group)` moves a
  contact that is dropped on a group.
* An interface with `:pointer-documentation t` has a line that says what the
  pointer can do where it is (the command of a click, the menu, dragging).

`stele/ui:command-palette` (Ctrl+Shift+P) is a dialog in which a command is chosen
by typing part of its name — every command of the application, which then
asks for its arguments.

### Dialogs

`stele/ui/dialog.lisp`: `stele/ui:display-message`, `stele/ui:prompt-for-string`,
`stele/ui:prompt-for-number`, `stele/ui:prompt-for-confirmation` and
`stele/ui:prompt-with-list` show a modal dialog, and `(stele/ui:display-dialog interface)`
makes any interface one, answered by its callbacks with
`(stele/ui:exit-dialog value)` or `(stele/ui:abort-dialog)`. `stele/ui:prompt-for-values` asks for several typed values in one form,
`stele/ui:prompt-for-color` for a colour, `stele/ui:popup-confirmer` shows any pane with
OK and Cancel, and `stele/ui:prompt-for-file` lets the user choose a file and gives
its name and text (in the desktop application with the native dialog);
`stele/ui:set-clipboard` and `stele/ui:clipboard` write and read the clipboard (in a
browser that does not let a page read it, the user pastes it into a dialog). With
`:modal nil`, `display-dialog` shows a window above the application that can
be used meanwhile. A page cannot wait inside a function, so these return at
once and call their `:continuation` with the answer and whether there is one:

```lisp
(stele/ui:prompt-for-confirmation "Delete it?"
                            :continuation (lambda (yes okp) (when yes (delete-it))))
```

### What of CAPI and CLIM is here

| CAPI | here |
|---|---|
| `define-interface`, `display`, `contain`, `quit-interface` | the same names; a window is an element of the page, or (`display-dialog … :modal nil`) a window above it |
| `title-pane`, `display-pane`, `text-input-pane`, `password-pane`, `multi-line-text-input-pane`, `editor-pane`, `text-input-choice` | the same names (`editor-pane` is plain text in a fixed-width font) |
| `push-button`, `check-button`, `radio-button`, `push-button-panel`, `radio-button-panel`, `check-button-panel` | the same names |
| `list-panel` (`:filter`), `multi-column-list-panel` (sorted by its headers), `tree-view`, `option-pane`, `graph-pane` | the same names |
| `slider`, `progress-bar`, `toolbar`, `browser-pane`, `output-pane` | the same names |
| `column-layout`, `row-layout` (`:ratios`, `:divider`, `:separator`), `grid-layout`, `tab-layout`, `switchable-layout`, `simple-layout`, `pinboard-layout` | the same names |
| collections and choices: `:items`, `:print-function`, `:interaction`, `:selection-callback`, `:action-callback`, `:callback-type`, `choice-selected-item(s)` | the same |
| `:menus` and `:menu-bar` of `define-interface`, menus in menus, check items, mnemonics, accelerators, `:pane-menu` | the same; also commands with `:menu` and `:key`, and `popup-menu` |
| several top-level windows, `docking-layout` | `display … :window t` (moved, resized, raised, maximized, tiled), `display … :window :system` (a window of the system where the backend has them: Clairn's; `raise-interface`, `interface-system-window`), `docking-layout` |
| `display-dialog`, `exit-dialog`, `abort-dialog`, `popup-confirmer`, `display-message`, `prompt-for-string` / `-number` / `-confirmation` / `-file` / `-color`, `prompt-with-list` | the same names, with `:continuation` (as CAPI has for window-modal dialogs) |
| graphics ports: `gp:draw-line`…, `with-graphics-state`, translation, rotation, scale, `draw-image` | `stele/ui:draw-line`…, the same macros; shapes instead of pixels |
| `:input-model` of output panes | `:press-callback`, `:motion-callback`, `:release-callback` |
| `set-clipboard`, `clipboard` | the same names |
| geometry hints (`:visible-min-width`…) | `:width`, `:height`, `:min-`, `:max-` and `:stretch`, in CSS |

| CLIM | here |
|---|---|
| `define-application-frame`, panes, layouts | `define-interface` |
| `define-command` with typed arguments, command tables | `define-command`, `:table` |
| `present`, `with-output-as-presentation`, `define-presentation-type`, presentation methods | the same names; `present-object` is the `present` method |
| `accept`, input contexts, highlighting of acceptable presentations | `accept`; a click, or a dialog for strings, numbers and members |
| `accepting-values` | `prompt-for-values` |
| `define-presentation-to-command-translator`, the presentation menu, `define-drag-and-drop-translator` | the same names |
| stream panes: `format`, `present … :stream`, `with-output-as-presentation (stream …)`, `with-text-style`, `window-clear` | `stream-pane`, the same names |
| the interactor: commands typed by name, arguments typed (with completion) or clicked | `interactor-pane`, `accept-from-string`; also `command-palette` |
| the pointer documentation pane | `:pointer-documentation t` |
| application panes with a display function, incremental redisplay, `updating-output` | `application-pane`; every pane is redisplayed incrementally, from the state it read |
| `formatting-table`, `formatting-row`, `formatting-cell`, `formatting-item-list`, output records | the same names on stream panes; elsewhere markup (`(:table …)`) |
| `draw-line*`…, `with-drawing-options`, transformations | `draw-line`…, `with-graphics-state` |
| `format-graph-from-roots` | `graph-pane` |
| `menu-choose`, `notify-user` | `popup-menu` / `prompt-with-list`, `display-message` |
| the debugger with restarts | the dialog of restarts |

Not here, because the page or the browser does it: fonts, colours and cursors
(CSS), scrolling, printing, text editing commands, and processes (a page has
one thread; `js:await` is how a computation waits).

### Commands

A command (`stele/ui/command.lisp`) is a function with a label and, optionally, a
menu, a key and a condition under which it is enabled:

```lisp
(stele/ui:define-command (open-list :menu "File" :label "Open…" :key "CmdOrCtrl+O") ()
  ...)
(stele/ui:define-command (clear-completed :menu "List" :label "Clear completed"
                                    :enabled (some #'todo-done *todos*)) ()
  (setf *todos* (remove-if #'todo-done *todos*)))
```

With `:table 'name`, a command belongs to a command table: it is in the
menus and has its key only while an interface made with
`:command-table 'name` is on the screen.

The same command is used everywhere: `(stele/ui:command clear-completed)` is a
listener for a button (and `(stele/ui:command-button 'clear-completed)` a button
that is disabled while the command is), `(stele/ui:install-commands stele/ui:*backend*)`
binds the keys in a browser and builds the menu bar of the desktop
application, and `(clear-completed)` calls it from the REPL. The `:enabled`
form is observed like the state read by a component, so buttons and menu
items follow it.

### Errors and restarts

Listeners, commands and rendering run inside `stele/ui:with-error-dialog`. An
error there does not stop the application: the user is shown the message
and the restarts that are active — those the program established around the
failing operation, and `abort` — and the one they choose is invoked.

```lisp
(defun save ()
  (restart-case (stele/ui:write-file *file* (todos-json))
    (retry () :report "Try again" (save))
    (save-elsewhere () :report "Save to another file…" (save-list-as))))
```

The desktop application asks with a native message box whose buttons are the
restarts. A browser asks, with `stele/ui/dialog.lisp`, in a dialog of the page that
has a button for every restart: the failing computation — a listener, a
command, even rendering — waits there until the user has chosen, while the
page goes on, and then continues with the restart. This suspends the
WebAssembly stack with [`js:await`](https://github.com/cxxxr/clysm/blob/main/docs/INTERNALS.md#javascript-interoperability-spec-externref-ラッパー構造体);
a browser that cannot do that asks with `prompt`. (`stele/ui:wait-for-answer` is
how a program of its own waits for the user in the middle of a function.)
An error that has no restart to choose is shown in a dialog of the page, and the S-expression backend calls
`(stele/ui:backend-chooser backend)`. A component that fails to render keeps what
it showed.

### Desktop applications

`stele/ui/electron/` is an [Electron](https://www.electronjs.org/) shell without
anything specific to an application: it opens the window described in the
application's `package.json` and shows its page. When a program runs in it,
`stele/ui/desktop.lisp` makes `stele/ui:desktop-backend` the backend — the DOM backend,
plus the menu bar built from the commands, native dialogs
(`stele/ui:choose-file-to-open`, `stele/ui:choose-file-to-save`, `stele/ui:message-box`) and
files (`stele/ui:read-file`, `stele/ui:write-file`, `stele/ui:user-data-file`). `(stele/ui:desktop-p)`
tells whether it does, so one program can be a web page and a desktop
application.

### Development with a REPL

`scripts/stele-web-dev-build OUT.wasm APP.lisp...` builds a development image:
clysm's compiler, the framework and the application. A page that loads it
docks a REPL (clysm's `host/web/repl.mjs`, see
`stele/examples/web/todo/index.html`), and what is
evaluated there is compiled in the page and changes the running application:

* a redefined component is shown at once, with the state of its instances
  (`&state` variables can be added);
* a redefined function is used from then on (the functions of a development
  image are compiled `notinline`), and every component is rendered again
  after each evaluation;
* the instances of a redefined `defmodel` class get its new slots
  (`sys::track-instances` is on);
* a command defined or changed there appears in the menu bar.

### The examples: a browser and desktop application

`stele/examples/web/todo/` is a TODO list written entirely in Lisp with the
[UI framework](#gui-framework): `todo.lisp` describes the page with
components, defines its operations as commands, and saves through the `JS`
package. It is compiled ahead of time to `todo.wasm`, which `index.html`
loads with clysm's browser host (`host/web/clysm.mjs`).

```
$ stele/examples/web/todo/build.sh          # build/todo/
$ python3 -m http.server -d build/todo      # open http://localhost:8000/
```

The same program is a desktop application in the Electron shell
`stele/ui/electron/`: there it saves the list to a JSON file, its commands are in
the menu bar, files are chosen with the native dialogs, and a file that
cannot be read or written is reported with the restarts to choose from. In a
browser it uses `localStorage`.

```
$ stele/examples/web/todo/build-desktop.sh  # build/todo-desktop/, installs Electron with npm
$ (cd build/todo-desktop && npm start)
```

`stele/examples/web/contacts/` is an address book written with the
[panes](#panes-layouts-and-interfaces) of the framework: its window is an
interface of lists, a tree, a table, tabs and a form whose fields are the
slots of the selected contact, and its contacts are
[presentations](#presentations-and-commands-with-typed-arguments) — "Delete…"
in the menu asks the user to click a contact, and a right click on a contact
offers the commands for it.

```
$ stele/examples/web/contacts/build.sh          # build/contacts/
$ python3 -m http.server -d build/contacts
$ stele/examples/web/contacts/build-desktop.sh  # build/contacts-desktop/, the desktop application
```

With `--dev`, these scripts build the [development version](#development-with-a-repl),
which has a REPL in its window:

```
TODO> (push (make-instance 'todo :text "from the REPL") *todos*)
TODO> (defcomponent filter-button (filter label) ...)     ; the buttons change
```

`stele/examples/web/editor/` is the code editor (`stele/ui/editor/`) in a page
and in Electron, and `stele/examples/web/ide/` an IDE for Common Lisp built
with it (its README).
