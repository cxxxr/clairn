;;;; The JavaScript engine: the entry of the part (docs/packages.md).
;;;;
;;;; Each file of src/js/ is a package of its own (clairn/js/objects, ...).
;;;; This file only imports the names the rest of Clairn uses and exports
;;;; them again; the embedding API is documented in src/js/api.lisp.

(defpackage :clairn/js
  (:use)
  (:import-from :clairn/js/float)
  (:import-from :clairn/js/unicode-data)
  (:import-from :clairn/js/unicode #:lisp-string-to-utf16 #:utf16-to-lisp-string)
  (:import-from :clairn/js/numconv)
  (:import-from :clairn/js/unicode-id)
  (:import-from :clairn/js/ast)
  (:import-from :clairn/js/lexer)
  (:import-from :clairn/js/parser)
  (:import-from :clairn/js/parser-stmt)
  (:import-from :clairn/js/types #:host-object-class #:host-object-data #:host-object-p
                #:js-array-p #:js-object-p #:js-symbol-p)
  (:import-from :clairn/js/shapes)
  (:import-from :clairn/js/objects #:callable-p)
  (:import-from :clairn/js/convert)
  (:import-from :clairn/js/function #:make-native-function #:native)
  (:import-from :clairn/js/operators)
  (:import-from :clairn/js/iteration)
  (:import-from :clairn/js/exotics)
  (:import-from :clairn/js/regex-adapter)
  (:import-from :clairn/js/promise)
  (:import-from :clairn/js/realm #:exception-location #:js-condition #:js-condition-message
                #:js-condition-stack #:js-condition-value #:make-realm #:with-realm)
  (:import-from :clairn/js/lift)
  (:import-from :clairn/js/scope)
  (:import-from :clairn/js/compile-core)
  (:import-from :clairn/js/compile-expr)
  (:import-from :clairn/js/compile-pattern)
  (:import-from :clairn/js/compile-stmt)
  (:import-from :clairn/js/compile-class)
  (:import-from :clairn/js/compile-resumable)
  (:import-from :clairn/js/eval)
  (:import-from :clairn/js/module)
  (:import-from :clairn/js/builtins-object)
  (:import-from :clairn/js/builtins-function)
  (:import-from :clairn/js/builtins-error)
  (:import-from :clairn/js/builtins-iterator)
  (:import-from :clairn/js/builtins-global #:*console-output* #:inspect-value)
  (:import-from :clairn/js/builtins-symbol)
  (:import-from :clairn/js/builtins-number)
  (:import-from :clairn/js/builtins-math)
  (:import-from :clairn/js/builtins-array)
  (:import-from :clairn/js/builtins-string)
  (:import-from :clairn/js/builtins-regexp)
  (:import-from :clairn/js/builtins-typedarray #:*structured-clone-for-storage*
                #:buffer-source-bytes #:detach-array-buffer #:make-array-buffer #:make-typed-array
                #:make-uint8-array #:structured-clone)
  (:import-from :clairn/js/wasm-module)
  (:import-from :clairn/js/wasm-exec)
  (:import-from :clairn/js/wasm-compile)
  (:import-from :clairn/js/builtins-wasm)
  (:import-from :clairn/js/builtins-json)
  (:import-from :clairn/js/builtins-date)
  (:import-from :clairn/js/builtins-intl)
  (:import-from :clairn/js/builtins-collections)
  (:import-from :clairn/js/builtins-promise)
  (:import-from :clairn/js/builtins-reflect)
  (:import-from :clairn/js/api #:call-function #:catching-js-exceptions #:construct
                #:define-accessor #:define-host-class #:define-method #:define-property
                #:delete-property #:evaluate #:evaluate-module #:forget-finished-calls
                #:global-object #:has-property-p #:host-class #:host-class-constructor
                #:host-class-prototype #:host-instance-p #:interrupt-hook #:invoke-method
                #:js-array-to-list #:js-array-to-vector #:js-number #:js-string #:js-symbol
                #:lisp-string #:make-function #:make-host-object #:make-js-array #:make-js-object
                #:max-call-depth #:module-loader #:object-prototype #:own-property-names #:property
                #:realm-hook #:run-jobs #:step-budget #:throw-js-error #:throw-js-value
                #:time-zone-hook #:type-of-value #:value-to-boolean #:value-to-number
                #:value-to-object #:value-to-string)
  (:export #:*console-output* #:*structured-clone-for-storage* #:buffer-source-bytes
           #:call-function #:callable-p #:catching-js-exceptions #:construct #:define-accessor
           #:define-host-class #:define-method #:define-property #:delete-property
           #:detach-array-buffer #:evaluate #:evaluate-module #:exception-location
           #:forget-finished-calls #:global-object #:has-property-p #:host-class
           #:host-class-constructor #:host-class-prototype #:host-instance-p #:host-object-class
           #:host-object-data #:host-object-p #:inspect-value #:interrupt-hook #:invoke-method
           #:js-array-p #:js-array-to-list #:js-array-to-vector #:js-condition
           #:js-condition-message #:js-condition-stack #:js-condition-value #:js-number
           #:js-object-p #:js-string #:js-symbol #:js-symbol-p #:lisp-string #:lisp-string-to-utf16
           #:make-array-buffer #:make-function #:make-host-object #:make-js-array #:make-js-object
           #:make-native-function #:make-realm #:make-typed-array #:make-uint8-array
           #:max-call-depth #:module-loader #:native #:object-prototype #:own-property-names
           #:property #:realm-hook #:run-jobs #:step-budget #:structured-clone #:throw-js-error
           #:throw-js-value #:time-zone-hook #:type-of-value #:utf16-to-lisp-string
           #:value-to-boolean #:value-to-number #:value-to-object #:value-to-string #:with-realm))
