;;;; Clairn: a web browser written from scratch in Common Lisp.
;;;; The core runs on both clysm and SBCL; src/platform/ holds what differs.
;;;;
;;;; Each part is a system of its own (clairn/core, clairn/html, ...), with
;;;; its tests (clairn/core-tests, ...); "clairn" is the whole browser and
;;;; "clairn/tests" every test.

;;; One package for each file (docs/packages.md): "clairn" is a
;;; package-inferred system, and the system of a file is the name of its
;;; package, clairn/ and its path under src/ (clairn/encoding/decode is
;;; src/encoding/decode.lisp).  The tests are the same, in the system
;;; clairn-tests (clairn-tests.asd, tests/): the systems clairn/*-tests below
;;; keep their names for the scripts and depend on the files in the order
;;; they run.  register-system-packages names the system of the old names
;;; of the packages (clairn.util, ...).  The package clairn (src/main.lisp,
;;; clairn/main) is not registered: (:import-from :clairn) loads the whole
;;; system clairn.

(register-system-packages "clairn/util" '(:clairn.util))
(register-system-packages "clairn/platform" '(:clairn.platform))
(register-system-packages "clairn/dom" '(:clairn.dom))
(register-system-packages "clairn/stages" '(:clairn.stages))
(register-system-packages "clairn/loop" '(:clairn.loop))
(register-system-packages "clairn/test" '(:clairn.test))
(register-system-packages "clairn/css" '(:clairn.css))
(register-system-packages "clairn/layout" '(:clairn.layout))
(register-system-packages "clairn/paint" '(:clairn.paint))
(register-system-packages "clairn/browser" '(:clairn.browser))

;;; The platform layer (package-inferred: src/platform.lisp, whose host files
;;; follow the features), the DOM, the event loop, the stages and the test
;;; harness.  The systems that use them still name this one.
(defsystem "clairn/core"
  :description "The platform layer, the DOM and the event loop"
  :depends-on ("clairn/util" "clairn/url" "clairn/json" "clairn/encoding" "clairn/bidi"
               "clairn/compress" "clairn/stages" "clairn/test" "clairn/platform" "clairn/dom"
               "clairn/loop"))

(defsystem "clairn/core-tests"
  :depends-on ("clairn/core" "clairn/net" "clairn/wpt"
               "clairn-tests/url" "clairn-tests/encoding" "clairn-tests/http"
               "clairn-tests/compress" "clairn-tests/bidi" "clairn-tests/svg-colors"
               "clairn-tests/platform-keys" "clairn-tests/stages" "clairn-tests/background"
               "clairn-tests/octets" "clairn-tests/wpt"))

;;; ---- HTML parser (package-inferred: src/html.lisp)

(defsystem "clairn/html-tests"
  :depends-on ("clairn/html"
               "clairn-tests/html/tokenizer" "clairn-tests/html/tree-construction"
               "clairn-tests/html/xml"))

;;; ---- regular expressions of ECMAScript (package-inferred: src/regex.lisp)

(defsystem "clairn/regex-tests"
  :depends-on ("clairn/regex"
               "clairn-tests/regex/cases" "clairn-tests/regex/regex"))

;;; ---- JavaScript engine (package-inferred: src/js.lisp)

(defsystem "clairn/js-tests"
  :depends-on ("clairn/js"
               "clairn-tests/js/numconv" "clairn-tests/js/unicode" "clairn-tests/js/parser"
               "clairn-tests/js/engine" "clairn-tests/js/api" "clairn-tests/js/builtins-symbol"
               "clairn-tests/js/builtins-number" "clairn-tests/js/builtins-math"
               "clairn-tests/js/builtins-array" "clairn-tests/js/builtins-string"
               "clairn-tests/js/builtins-regexp" "clairn-tests/js/builtins-typedarray"
               "clairn-tests/js/builtins-wasm" "clairn-tests/js/builtins-json"
               "clairn-tests/js/builtins-date" "clairn-tests/js/builtins-intl"
               "clairn-tests/js/builtins-collections" "clairn-tests/js/builtins-promise"
               "clairn-tests/js/builtins-reflect" "clairn-tests/js/shapes"))

;;; ---- cryptography for crypto.subtle

;;; ---- audio and video files (package-inferred: src/media.lisp)

(defsystem "clairn/media-tests"
  :depends-on ("clairn/media" "clairn/core"
               "clairn-tests/media/demux" "clairn-tests/media/vp8"))

(defsystem "clairn/crypto-tests"
  :depends-on ("clairn/crypto"
               "clairn-tests/crypto"))

;;; ---- CSS: syntax, selectors, the cascade and computed styles

(defsystem "clairn/css-tests"
  :depends-on ("clairn/css" "clairn/html"
               "clairn-tests/css/syntax"))

;;; ---- layout (package-inferred: src/layout.lisp)

;;; ---- paint (package-inferred: src/paint.lisp)

;;; ---- the 2D context of <canvas> (package-inferred: src/canvas.lisp)

;;; ---- scripting: the DOM and the Web APIs for JavaScript (package-inferred:
;;; src/script.lisp)

(defsystem "clairn/script-tests"
  :depends-on ("clairn/script"
               "clairn-tests/script/support" "clairn-tests/script/dom" "clairn-tests/script/events"
               "clairn-tests/script/composition" "clairn-tests/script/window"
               "clairn-tests/script/traversal" "clairn-tests/script/worker"
               "clairn-tests/script/streams" "clairn-tests/script/canvas"
               "clairn-tests/script/crypto" "clairn-tests/script/media"
               "clairn-tests/script/indexeddb"))

;;; ---- the browser

(defsystem "clairn"
  :description "A web browser written from scratch in Common Lisp"
  :class :package-inferred-system
  :license "MIT"
  :pathname "src/"
  :depends-on ("clairn/core" "clairn/browser" "clairn/main" "clairn/check"))

(defsystem "clairn/tests"
  :depends-on ("clairn" "clairn/core-tests" "clairn/html-tests" "clairn/css-tests"
               "clairn/crypto-tests" "clairn/script-tests" "clairn/media-tests"
               "clairn-tests/browser/window" "clairn-tests/browser/navigation"
               "clairn-tests/browser/stacking" "clairn-tests/browser/canvas"
               "clairn-tests/browser/svg-text" "clairn-tests/browser/svg-image"
               "clairn-tests/browser/svg-geometry" "clairn-tests/browser/fonts"
               "clairn-tests/browser/media" "clairn-tests/browser/bidi"
               "clairn-tests/browser/cjk-spacing" "clairn-tests/browser/writing-mode"
               "clairn-tests/browser/xml-documents" "clairn-tests/browser/borders"
               "clairn-tests/browser/small-caps" "clairn-tests/browser/image-alt"
               "clairn-tests/browser/quirks" "clairn-tests/browser/has-restyle"
               "clairn-tests/browser/lisp-document" "clairn-tests/browser/native-element"
               "clairn-tests/browser/partial-layout" "clairn-tests/browser/content-visibility"
               "clairn-tests/browser/editor-frames" "clairn-tests/browser/scroll-container-at"
               (:feature (:or :sbcl :clysm-native) "clairn-tests/browser/gpu")))

;;; The application (docs/architecture.md): the window with its tabs and
;;; toolbar, on the core above.  Nothing of the core refers to it.  Its files
;;; are the package-inferred system clairn-app (clairn-app.asd, app/): the
;;; package clairn-app/tabs is app/tabs.lisp.

(defsystem "clairn/app"
  :description "The browser application: its window, tabs and toolbar"
  :depends-on ("clairn-app/profile" "clairn-app/downloads" "clairn-app/zoom"
               "clairn-app/tabs" "clairn-app/toolbar" "clairn-app/window"
               "clairn-app/script" "clairn-app/commands"))

(defsystem "clairn/app-tests"
  :depends-on ("clairn/app" "clairn/tests"
               "clairn-tests/app/window"))

;;; Stele's backend for Clairn (docs/gui-engine.md): applications written with
;;; Stele's GUI framework (the system stele, stele.asd), drawn by the core in
;;; a native window.  Nothing of the core nor of the browser application
;;; refers to it.  Its files are systems of the package-inferred system stele
;;; (stele.asd, stele/): the package stele/backend is stele/backend.lisp.

(defsystem "clairn/stele"
  :description "Stele's backend for Clairn"
  :depends-on ("stele/recent" "stele/backend" "stele/window" "stele/menus"))

(defsystem "clairn/stele-tests"
  :depends-on ("clairn/stele" "clairn/core"
               "clairn-tests/stele/backend" "clairn-tests/stele/lifecycle"
               "clairn-tests/stele/windows" "clairn-tests/stele/desktop" "clairn-tests/stele/drag"
               "clairn-tests/stele/menus" "clairn-tests/stele/native"))

;;; the projects of Stele's applications (stele/project.lisp; SBCL only)
(defsystem "clairn/stele-dev-tests"
  :depends-on ("stele/dev" "clairn/core"
               "clairn-tests/stele/project"))
