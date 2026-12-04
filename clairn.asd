;;;; Clairn: a web browser written from scratch in Common Lisp.
;;;; The core runs on both clysm and SBCL; src/platform/ holds what differs.
;;;;
;;;; Each part is a system of its own (clairn/core, clairn/html, ...), with
;;;; its tests (clairn/core-tests, ...); "clairn" is the whole browser and
;;;; "clairn/tests" every test.

;;;
;;; The source is moving to one package for each file (docs/packages.md):
;;; "clairn" is a package-inferred system, and the system of a file is the
;;; name of its package, clairn/ and its path under src/ (clairn/encoding/decode
;;; is src/encoding/decode.lisp).  The parts not moved yet are listed below as
;;; ever; register-system-packages names the system of their packages.

(register-system-packages "clairn/util" '(:clairn.util))
(register-system-packages "clairn/core" '(:clairn.platform :clairn.dom :clairn.stages))
(register-system-packages "clairn/css" '(:clairn.css))

(defsystem "clairn/core"
  :description "The platform layer, the DOM and the event loop"
  :depends-on ((:feature (:or :sbcl :clysm-native) "cl+ssl")
               (:feature (:or :sbcl :clysm-native) "cffi")
               (:feature :sbcl "sb-bsd-sockets")
               "clairn/util"
               "clairn/url"
               "clairn/json"
               "clairn/encoding"
               "clairn/bidi"
               "clairn/compress")
  :pathname "src/"
  :serial t
  :components ((:file "stages")
               (:file "test")
               (:module "platform"
                :serial t
                :components ((:file "package")
                             (:file "svg-colors")
                             (:file "sbcl" :if-feature :sbcl)
                             (:file "native" :if-feature :clysm-native)
                             (:file "sbcl-font" :if-feature (:or :sbcl :clysm-native))
                             (:file "sbcl-canvas" :if-feature (:or :sbcl :clysm-native))
                             (:file "sbcl-window" :if-feature (:or :sbcl :clysm-native))
                             (:file "gpu-shaders" :if-feature (:or :sbcl :clysm-native))
                             (:file "gpu" :if-feature (:or :sbcl :clysm-native))
                             (:file "clysm" :if-feature (:and :clysm (:not :clysm-native)))
                             (:file "clysm-canvas" :if-feature (:and :clysm (:not :clysm-native)))))
               (:file "dom")
               (:file "loop")))

(defsystem "clairn/core-tests"
  :depends-on ("clairn/core" "clairn/net" "clairn/wpt")
  :pathname "tests/"
  :serial t
  :components ((:file "url")
               (:file "encoding")
               (:file "http")
               (:file "compress")
               (:file "bidi")
               (:file "svg-colors")
               (:file "platform-keys")
               (:file "stages")
               (:file "background")
               (:file "octets")
               (:file "wpt")))

;;; ---- HTML parser (package-inferred: src/html.lisp)

(defsystem "clairn/html-tests"
  :depends-on ("clairn/html")
  :pathname "tests/html/"
  :serial t
  :components ((:file "tokenizer")
               (:file "tree-construction")
               (:file "xml")))

;;; ---- regular expressions of ECMAScript (package-inferred: src/regex.lisp)

(defsystem "clairn/regex-tests"
  :depends-on ("clairn/regex")
  :pathname "tests/regex/"
  :serial t
  :components ((:file "cases")
               (:file "regex")))

;;; ---- JavaScript engine

(defsystem "clairn/js"
  :description "The JavaScript engine"
  :depends-on ("clairn/core" "clairn/regex")
  :pathname "src/js/"
  :serial t
  :components ((:file "package")
               (:file "float")
               (:file "unicode-data")
               (:file "unicode")
               (:file "numconv")
               (:file "unicode-id")
               (:file "ast")
               (:file "lexer")
               (:file "parser")
               (:file "parser-stmt")
               (:file "types")
               (:file "shapes")
               (:file "objects")
               (:file "convert")
               (:file "function")
               (:file "operators")
               (:file "iteration")
               (:file "exotics")
               (:file "regex-adapter")
               (:file "stubs")
               (:file "promise")
               (:file "realm")
               (:file "lift")
               (:file "scope")
               (:file "compile-core")
               (:file "compile-expr")
               (:file "compile-pattern")
               (:file "compile-stmt")
               (:file "compile-class")
               (:file "compile-resumable")
               (:file "eval")
               (:file "module")
               (:file "builtins-object")
               (:file "builtins-function")
               (:file "builtins-error")
               (:file "builtins-iterator")
               (:file "builtins-global")
               (:file "builtins-symbol")
               (:file "builtins-number")
               (:file "builtins-math")
               (:file "builtins-array")
               (:file "builtins-string")
               (:file "builtins-regexp")
               (:file "builtins-typedarray")
               (:file "wasm-module")
               (:file "wasm-exec")
               (:file "builtins-wasm")
               (:file "builtins-json")
               (:file "builtins-date")
               (:file "builtins-intl")
               (:file "builtins-collections")
               (:file "builtins-promise")
               (:file "builtins-reflect")
               (:file "api")))

(defsystem "clairn/js-tests"
  :depends-on ("clairn/js")
  :pathname "tests/js/"
  :serial t
  :components ((:file "package")
               (:file "numconv")
               (:file "unicode")
               (:file "parser")
               (:file "engine")
               (:file "api")
               (:file "builtins-symbol")
               (:file "builtins-number")
               (:file "builtins-math")
               (:file "builtins-array")
               (:file "builtins-string")
               (:file "builtins-regexp")
               (:file "builtins-typedarray")
               (:file "builtins-wasm")
               (:file "builtins-json")
               (:file "builtins-date")
               (:file "builtins-intl")
               (:file "builtins-collections")
               (:file "builtins-promise")
               (:file "builtins-reflect")
               (:file "shapes")))

;;; ---- cryptography for crypto.subtle

;;; ---- audio and video files (package-inferred: src/media.lisp)

(defsystem "clairn/media-tests"
  :depends-on ("clairn/media" "clairn/core")
  :pathname "tests/media/"
  :serial t
  :components ((:file "demux")
               (:file "vp8")))

(defsystem "clairn/crypto-tests"
  :depends-on ("clairn/crypto")
  :pathname "tests/"
  :serial t
  :components ((:file "crypto")))

;;; ---- CSS: syntax, selectors, the cascade and computed styles

(defsystem "clairn/css-tests"
  :depends-on ("clairn/css" "clairn/html")
  :pathname "tests/css/"
  :serial t
  :components ((:file "syntax")))

;;; ---- layout

(defsystem "clairn/layout"
  :description "The box tree and layout"
  :depends-on ("clairn/core" "clairn/css" "clairn/native-element")
  :pathname "src/layout/"
  :serial t
  :components ((:file "box")
               (:file "tree")
               (:file "sizing")
               (:file "transform")
               (:file "stacking")
               (:file "dump")
               (:file "intrinsic")
               (:file "block")
               (:file "flex")
               (:file "grid")
               (:file "inline")
               (:file "table")
               (:file "vertical")
               (:file "content-visibility")))

;;; ---- paint

(defsystem "clairn/paint"
  :description "Display lists"
  :depends-on ("clairn/core" "clairn/css" "clairn/layout" "clairn/native-element")
  :pathname "src/paint/"
  :serial t
  :components ((:file "paint") (:file "gradient-color")))

;;; ---- the 2D context of <canvas> (package-inferred: src/canvas.lisp)

;;; ---- scripting: the DOM and the Web APIs for JavaScript

(defsystem "clairn/script"
  :description "The bindings between the JavaScript engine and the DOM; the Web APIs"
  :depends-on ("clairn/core" "clairn/net" "clairn/html" "clairn/css" "clairn/js"
               "clairn/canvas" "clairn/crypto" "clairn/media")
  :pathname "src/script/"
  :serial t
  :components ((:file "package")
               (:file "binding")
               (:file "events")
               (:file "node")
               (:file "collections")
               (:file "element")
               (:file "html")
               (:file "style")
               (:file "context")
               (:file "origin")
               (:file "window")
               (:file "observers")
               (:file "animations")
               (:file "traversal")
               (:file "range")
               (:file "opaque-range")
               (:file "net")
               (:file "crypto")
               (:file "indexeddb-source")
               (:file "indexeddb")
               (:file "prelude-source")
               (:file "loader")
               (:file "worker")
               (:file "cache")
               (:file "interaction")
               (:file "navigation")
               (:file "editing")
               (:file "composition")
               (:file "canvas")
               (:file "media")))

(defsystem "clairn/script-tests"
  :depends-on ("clairn/script")
  :pathname "tests/script/"
  :serial t
  :components ((:file "package")
               (:file "dom")
               (:file "events")
               (:file "composition")
               (:file "window")
               (:file "traversal")
               (:file "worker")
               (:file "streams")
               (:file "canvas")
               (:file "crypto")
               (:file "media")
               (:file "indexeddb")))

;;; ---- the browser

(defsystem "clairn"
  :description "A web browser written from scratch in Common Lisp"
  :class :package-inferred-system
  :license "MIT"
  :depends-on ("clairn/core" "clairn/net" "clairn/html" "clairn/css" "clairn/layout"
               "clairn/paint" "clairn/script")
  :pathname "src/"
  :serial t
  :components ((:module "browser"
                :serial t
                :components ((:file "loader")
                             (:file "scripting")
                             (:file "embedder")
                             (:file "window")
                             (:file "document")
                             (:file "native")
                             (:file "fonts")
                             (:file "media")
                             (:file "svg-text")
                             (:file "svg-image")
                             (:file "svg-paint")
                             (:file "svg-filter")
                             (:file "svg-geometry")
                             (:file "bench")))
               (:file "main")
               (:file "check")))

(defsystem "clairn/tests"
  :depends-on ("clairn" "clairn/core-tests" "clairn/html-tests" "clairn/css-tests"
               "clairn/crypto-tests" "clairn/script-tests" "clairn/media-tests")
  :pathname "tests/browser/"
  :serial t
  :components ((:file "window")
               (:file "navigation")
               (:file "stacking")
               (:file "canvas")
               (:file "svg-text")
               (:file "svg-image")
               (:file "svg-geometry")
               (:file "fonts")
               (:file "media")
               (:file "bidi")
               (:file "cjk-spacing")
               (:file "writing-mode")
               (:file "xml-documents")
               (:file "borders")
               (:file "small-caps")
               (:file "image-alt")
               (:file "quirks")
               (:file "has-restyle")
               (:file "lisp-document")
               (:file "native-element")
               (:file "partial-layout")
               (:file "content-visibility")
               (:file "editor-frames")
               (:file "scroll-container-at")
               (:file "gpu" :if-feature (:or :sbcl :clysm-native))))

;;; The application (docs/architecture.md): the window with its tabs and
;;; toolbar, on the core above.  Nothing of the core refers to it.

(defsystem "clairn/app"
  :depends-on ("clairn")
  :pathname "app/"
  :serial t
  :components ((:file "profile")
               (:file "downloads")
               (:file "zoom")
               (:file "tabs")
               (:file "toolbar")
               (:file "window")
               (:file "script")
               (:file "commands")))

(defsystem "clairn/app-tests"
  :depends-on ("clairn/app" "clairn/tests")
  :pathname "tests/app/"
  :serial t
  :components ((:file "window")))

;;; Stele's backend for Clairn (docs/gui-engine.md): applications written with
;;; Stele's GUI framework (the system stele, stele.asd), drawn by the core in
;;; a native window.  Nothing of the core nor of the browser application
;;; refers to it.

(defsystem "clairn/stele"
  :depends-on ("clairn" "stele")
  :pathname "stele/"
  :serial t
  :components ((:file "recent")
               (:file "backend")
               (:file "window")
               (:file "menus")))

(defsystem "clairn/stele-tests"
  :depends-on ("clairn/stele" "clairn/core")
  :pathname "tests/stele/"
  :serial t
  :components ((:file "backend")
               (:file "lifecycle")
               (:file "windows")
               (:file "desktop")
               (:file "drag")
               (:file "menus")
               (:file "native")))

;;; the projects of Stele's applications (stele/project.lisp; SBCL only)
(defsystem "clairn/stele-dev-tests"
  :depends-on ("stele/dev" "clairn/core")
  :pathname "tests/stele/"
  :components ((:file "project")))
