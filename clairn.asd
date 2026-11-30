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

(defsystem "clairn/util"
  :description "Small utilities shared by every part"
  :pathname "src/"
  :components ((:file "util")))

(register-system-packages "clairn/util" '(:clairn.util))

(defsystem "clairn/core"
  :description "Utilities, URL, encodings, HTTP, the platform layer and the DOM"
  :depends-on ((:feature :sbcl "cl+ssl")
               (:feature :sbcl "cffi")
               (:feature :sbcl "sb-bsd-sockets")
               "clairn/util"
               "clairn/encoding")
  :pathname "src/"
  :serial t
  :components ((:file "test")
               (:file "url")
               (:file "json")
               (:module "platform"
                :serial t
                :components ((:file "package")
                             (:file "svg-colors")
                             (:file "sbcl" :if-feature :sbcl)
                             (:file "sbcl-font" :if-feature :sbcl)
                             (:file "sbcl-canvas" :if-feature :sbcl)
                             (:file "sbcl-window" :if-feature :sbcl)
                             (:file "clysm" :if-feature :clysm)
                             (:file "clysm-canvas" :if-feature :clysm)))
               (:module "compress"
                :serial t
                :components ((:file "package")
                             (:file "common")
                             (:file "inflate")
                             (:file "brotli-data")
                             (:file "brotli")
                             (:file "deflate")))
               (:module "net"
                :serial t
                :components ((:file "http")
                             (:file "profile")
                             (:file "public-suffix-data")
                             (:file "fetch")))
               (:file "dom")
               (:file "loop")
               (:module "bidi"
                :serial t
                :components ((:file "package")
                             (:file "data")
                             (:file "bidi")))))

(defsystem "clairn/core-tests"
  :depends-on ("clairn/core")
  :pathname "tests/"
  :serial t
  :components ((:file "url")
               (:file "encoding")
               (:file "http")
               (:file "compress")
               (:file "bidi")
               (:file "svg-colors")))

;;; ---- HTML parser

(defsystem "clairn/html"
  :description "The HTML tokenizer and tree construction"
  :depends-on ("clairn/core")
  :pathname "src/html/"
  :serial t
  :components ((:file "package")
               (:file "entities")
               (:file "parser")
               (:file "tokenizer")
               (:file "tree")
               (:file "xml")))

(defsystem "clairn/html-tests"
  :depends-on ("clairn/html")
  :pathname "tests/html/"
  :serial t
  :components ((:file "tokenizer")
               (:file "tree-construction")
               (:file "xml")))

;;; ---- regular expressions of ECMAScript

(defsystem "clairn/regex"
  :description "ECMAScript regular expressions"
  :depends-on ("clairn/core")
  :pathname "src/regex/"
  :serial t
  :components ((:file "package")
               (:file "unicode-data")
               (:file "unicode")
               (:file "parser")
               (:file "compiler")
               (:file "matcher")))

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
               (:file "builtins-json")
               (:file "builtins-date")
               (:file "builtins-intl")
               (:file "builtins-collections")
               (:file "builtins-promise")
               (:file "builtins-reflect")
               (:file "shapes")))

;;; ---- cryptography for crypto.subtle

(defsystem "clairn/crypto"
  :description "Hashes, AES, elliptic curves, RSA and the DER of keys"
  :depends-on ("clairn/core")
  :pathname "src/crypto/"
  :serial t
  :components ((:file "package")
               (:file "hash")
               (:file "aes")
               (:file "pk")
               (:file "der")))

(defsystem "clairn/crypto-tests"
  :depends-on ("clairn/crypto")
  :pathname "tests/"
  :serial t
  :components ((:file "crypto")))

;;; ---- CSS: syntax, selectors, the cascade and computed styles

(defsystem "clairn/css"
  :description "CSS syntax, selectors, the cascade and computed styles"
  :depends-on ("clairn/core")
  :pathname "src/css/"
  :serial t
  :components ((:file "syntax")
               (:file "selector")
               (:file "values")
               (:file "properties")
               (:file "media")
               (:file "container")
               (:file "ua")
               (:file "cascade")
               (:file "animation")
               (:file "fontface")))

(defsystem "clairn/css-tests"
  :depends-on ("clairn/css" "clairn/html")
  :pathname "tests/css/"
  :serial t
  :components ((:file "syntax")))

;;; ---- layout

(defsystem "clairn/layout"
  :description "The box tree and layout"
  :depends-on ("clairn/core" "clairn/css")
  :pathname "src/layout/"
  :serial t
  :components ((:file "box")
               (:file "tree")
               (:file "block")
               (:file "inline")
               (:file "intrinsic")
               (:file "table")
               (:file "flex")
               (:file "grid")
               (:file "dump")
               (:file "stacking")))

;;; ---- paint

(defsystem "clairn/paint"
  :description "Display lists"
  :depends-on ("clairn/core" "clairn/css" "clairn/layout")
  :pathname "src/paint/"
  :serial t
  :components ((:file "paint") (:file "gradient-color")))

;;; ---- the 2D context of <canvas>

(defsystem "clairn/canvas"
  :description "Bitmaps and the 2D context of <canvas>: paths, strokes, text, images"
  :depends-on ("clairn/core" "clairn/css")
  :pathname "src/canvas/"
  :serial t
  :components ((:file "package")
               (:file "raster")
               (:file "path")
               (:file "filter")
               (:file "context")
               (:file "png")))

;;; ---- scripting: the DOM and the Web APIs for JavaScript

(defsystem "clairn/script"
  :description "The bindings between the JavaScript engine and the DOM; the Web APIs"
  :depends-on ("clairn/core" "clairn/html" "clairn/css" "clairn/js" "clairn/canvas"
               "clairn/crypto")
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
               (:file "window")
               (:file "observers")
               (:file "animations")
               (:file "traversal")
               (:file "range")
               (:file "net")
               (:file "crypto")
               (:file "prelude-source")
               (:file "loader")
               (:file "worker")
               (:file "interaction")
               (:file "editing")
               (:file "canvas")))

(defsystem "clairn/script-tests"
  :depends-on ("clairn/script")
  :pathname "tests/script/"
  :serial t
  :components ((:file "package")
               (:file "dom")
               (:file "events")
               (:file "window")
               (:file "traversal")
               (:file "worker")
               (:file "streams")
               (:file "canvas")
               (:file "crypto")))

;;; ---- the browser

(defsystem "clairn"
  :description "A web browser written from scratch in Common Lisp"
  :class :package-inferred-system
  :license "MIT"
  :depends-on ("clairn/core" "clairn/html" "clairn/css" "clairn/layout" "clairn/paint"
               "clairn/script")
  :pathname "src/"
  :serial t
  :components ((:module "browser"
                :serial t
                :components ((:file "loader")
                             (:file "scripting")
                             (:file "window")
                             (:file "fonts")
                             (:file "media")
                             (:file "svg-text")
                             (:file "svg-image")
                             (:file "svg-paint")
                             (:file "svg-filter")
                             (:file "svg-geometry")))
               (:file "main")
               (:file "check")))

(defsystem "clairn/tests"
  :depends-on ("clairn" "clairn/core-tests" "clairn/html-tests" "clairn/css-tests"
               "clairn/crypto-tests" "clairn/script-tests")
  :pathname "tests/browser/"
  :serial t
  :components ((:file "window")
               (:file "stacking")
               (:file "canvas")
               (:file "svg-text")
               (:file "svg-image")
               (:file "svg-geometry")
               (:file "fonts")
               (:file "media")
               (:file "bidi")
               (:file "cjk-spacing")
               (:file "xml-documents")
               (:file "borders")
               (:file "small-caps")))
