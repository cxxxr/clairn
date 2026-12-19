;;;; Built-ins: the WebAssembly namespace (WebAssembly JavaScript Interface).
;;;;
;;;; WebAssembly 3.0 without shared memories, memory64, multiple memories
;;;; and most of SIMD: the decoder and validator are in wasm-module.lisp
;;;; (the types in wasm-types.lisp), the runtime in wasm-exec.lisp and the compiler
;;;; of function bodies to closures in wasm-compile.lisp.
;;;; Here: Module, Instance, validate, compile, instantiate, Memory, Table,
;;;; Global, Tag, Exception and the errors CompileError, LinkError and
;;;; RuntimeError.  instantiateStreaming and compileStreaming are in the
;;;; prelude of the scripting (they need fetch's Response).  The structures
;;;; and arrays of GC are opaque to JavaScript (no properties, no
;;;; prototype).
;;;;
;;;; A memory's buffer is an ArrayBuffer that cannot be transferred (its
;;;; detach key is :wasm-memory), and that grow() detaches and replaces.

(defpackage :clairn/js/builtins-wasm
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:infinite-p #:nan-p)
  (:import-from :clairn/js/compile-core #:*hot-call-threshold*)
  (:import-from :clairn/js/types #:clo-code #:code-kind #:code-node #:code-async #:code-generator
                #:js-closure-p #:fn-realm #:*symbol-to-string-tag* #:+attr-accessor+ #:+attr-configurable+
                #:+attr-default+ #:+attr-enumerable+ #:+no-slots+ #:accessor-p #:descriptor
                #:intrinsic #:js-bigint-p #:js-native-p #:js-number #:js-object-p
                #:js-wasm-global-p #:js-wasm-instance-p #:js-wasm-memory-p #:js-wasm-module-p
                #:js-wasm-table-p #:key #:make-js-wasm-global #:make-js-wasm-instance
                #:make-js-wasm-memory #:make-js-wasm-module #:make-js-wasm-table #:native-data
                #:realm #:realm-error-prototype #:source #:wasm-global-mutable #:wasm-global-type
                #:wasm-global-value #:wasm-instance-object-exports #:wasm-memory-buffer
                #:wasm-memory-maximum #:wasm-module-object-module #:wasm-table-entries
                #:wasm-table-maximum #:wasm-table-type)
  (:import-from :clairn/js/shapes #:get-slot-value #:make-array-from-list #:make-object #:put
                #:root-shape)
  (:import-from :clairn/js/objects #:callable-p #:create-data-property #:js-get #:js-throw #:js-try
                #:set-integrity-level)
  (:import-from :clairn/js/convert #:flat #:string-to-key #:to-boolean #:to-number #:to-string)
  (:import-from :clairn/js/function #:&argc #:&args #:*native-frame* #:defgetter #:defnative
                #:compile-code-entry #:defsetter #:get-prototype-from-constructor #:make-error-object #:make-js-error-of
                #:make-native-constructor #:make-native-function #:native #:throw-range-error
                #:throw-type-error)
  (:import-from :clairn/js/promise #:enqueue-microtask #:new-promise #:reject-promise
                #:resolve-promise)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:import-from :clairn/js/builtins-error #:make-error-constructor)
  (:import-from :clairn/js/builtins-typedarray #:buffer-source-bytes #:make-array-buffer-object
                #:wasm-new-module-object)
  (:import-from :clairn/js/wasm-module #:+wasm-max-pages+ #:+wasm-max-table-size+ #:wasm-compile
                #:wasm-import-desc #:wasm-import-kind #:wasm-import-module #:wasm-import-name
                #:wasm-module-customs #:wasm-module-exports #:wasm-module-imports)
  (:import-from :clairn/js/wasm-exec #:+wasm-memory-limit+ #:js-to-wasm-value #:make-wasm-func
                #:make-wasm-global-object #:make-wasm-memory-object #:make-wasm-table-object
                #:wasm-exported-function #:wasm-func-index #:wasm-func-js #:wasm-func-p
                #:wasm-func-type #:wasm-instance-funcs #:wasm-instance-globals
                #:wasm-instance-memories #:wasm-instance-module #:wasm-instance-tables
                #:wasm-instantiate-module #:wasm-invoke #:wasm-memory-grow #:wasm-memory-new-buffer
                #:wasm-memory-pages #:wasm-table-grow #:wasm-to-js-value #:make-wasm-exception-object
                #:make-wasm-tag-object #:wasm-exception-p #:wasm-exception-payload
                #:wasm-exception-tag #:wasm-instance-tags #:wasm-tag-p #:wasm-tag-type)
  (:import-from :clairn/js/wasm-compile #:make-js-entry)
  (:import-from :clairn/js/wasm-native)
  (:import-from :clairn/js/wasm-types #:deftype-params #:deftype-results #:deftype-subtype-p
                #:wasm-func-deftype #:wasm-ref-type-p #:wasm-subtype-p #:wasm-type-string)
  (:import-from :clairn/js/iteration #:iterable-to-list))
(in-package :clairn/js/builtins-wasm)

;;; ---- conversions

(defun flat-string (value)
  (flat (to-string value)))

(defun wasm-enforce-range (value what &optional (context "WebAssembly.Memory()"))
  "WebIDL's [EnforceRange] unsigned long."
  (let ((n (to-number value)))
    (when (or (nan-p n) (infinite-p n))
      (throw-type-error "~A: ~A must be convertible to a valid number" context what))
    (let ((i (truncate n)))
      (unless (<= 0 i 4294967295)
        (throw-type-error "~A: ~A must be in the unsigned long range" context what))
      i)))

(defun wasm-bytes-argument (value context)
  "The octets of the BufferSource VALUE (a copy), or a TypeError."
  (or (buffer-source-bytes value)
      (throw-type-error "~A: Argument 0 must be a buffer source" context)))

(defun wasm-throw (key context message)
  "Throw a new WebAssembly error of the intrinsic prototype KEY."
  (js-throw (make-error-object (intrinsic key)
                               (if context (format nil "~A: ~A" context message) message))))

(defun wasm-compile-or-throw (bytes context)
  (multiple-value-bind (module message) (wasm-compile bytes)
    (or module (wasm-throw :wasm-compile-error-prototype context message))))

(defun wasm-type-name (type)
  (wasm-type-string type))

(defun wasm-parse-ref-type (s)
  "The reference type named S in the JavaScript API, or NIL."
  (cond ((or (string= s "anyfunc") (string= s "funcref")) :funcref)
        ((string= s "externref") :externref)
        ((string= s "anyref") :anyref)
        ((string= s "eqref") :eqref)
        ((string= s "i31ref") :i31ref)
        ((string= s "structref") :structref)
        ((string= s "arrayref") :arrayref)
        (t nil)))

(defun wasm-parse-value-type (value context)
  (let ((s (flat-string value)))
    (cond ((string= s "i32") :i32)
          ((string= s "i64") :i64)
          ((string= s "f32") :f32)
          ((string= s "f64") :f64)
          ((wasm-parse-ref-type s))
          (t (throw-type-error "~A: Descriptor property 'value' must be a WebAssembly type" context)))))

(defun wasm-default-value (type)
  (case type
    ((:i32 :i64) 0)
    ((:f32 :f64) 0d0)
    (:externref :undefined)
    (t :null)))

;;; ---- objects for the runtime stores

(defun make-wasm-memory-object (pages maximum &optional (proto (intrinsic :wasm-memory-prototype)))
  (make-js-wasm-memory :shape (root-shape proto) :slots +no-slots+
                       :buffer (wasm-memory-new-buffer pages) :maximum maximum))

(defun make-wasm-table-object (type size maximum init
                               &optional (proto (intrinsic :wasm-table-prototype)))
  (make-js-wasm-table :shape (root-shape proto) :slots +no-slots+
                      :entries (make-array size :initial-element init)
                      :type type :maximum maximum))

(defun make-wasm-global-object (type mutable value &optional (proto (intrinsic :wasm-global-prototype)))
  (make-js-wasm-global :shape (root-shape proto) :slots +no-slots+
                       :type type :mutable mutable :value value))

(defun wasm-exported-function (func)
  "The Exported Function of the WASM-FUNC FUNC (always the same object)."
  (or (wasm-func-js func)
      (setf (wasm-func-js func)
            (let* ((type (wasm-func-type func))
                   (params (deftype-params type))
                   (results (deftype-results type)))
              (make-native-function
               (princ-to-string (wasm-func-index func)) (length params)
               (let ((entry (make-js-entry func)))
                 (if entry
                     (lambda (fn this argc a0 a1 a2 a3 rest)
                       (declare (ignore fn this))
                       (funcall (the function entry) argc a0 a1 a2 a3 rest))
                     (native (this &args args)
                       (let* ((wasm-args (loop for type across params
                                               for i from 0
                                               collect (js-to-wasm-value
                                                        type (if (< i (length args)) (svref args i) :undefined))))
                              (ret (wasm-invoke func wasm-args)))
                         (case (length results)
                           (0 :undefined)
                           (1 (wasm-to-js-value (svref results 0) (first ret)))
                           (t (make-array-from-list
                               (loop for type across results
                                     for v in ret
                                     collect (wasm-to-js-value type v)))))))))
               :data func)))))

;;; ---- instantiation

(defun wasm-link-error (context control &rest args)
  (wasm-throw :wasm-link-error-prototype context (apply #'format nil control args)))

(defun import-body (host)
  "Prepare the JS form on the VM thread. Leave complex parameters,
constructors and resumable functions to the regular call machinery."
  (when (and *hot-call-threshold* (js-closure-p host))
    (let ((code (clo-code host)))
      (when (and (member (code-kind code) '(:normal :arrow))
                 (not (or (code-async code) (code-generator code)))
                 (every (lambda (p) (eq (car p) :id)) (third (code-node code))))
        (compile-code-entry code (fn-realm host) t)))))

(defun wasm-read-imports (module import-object context)
  "Read the imports of the WASM-MODULE from IMPORT-OBJECT: a vector of
externs for WASM-INSTANTIATE-MODULE."
  (let ((imports (wasm-module-imports module)))
    (when (and (> (length imports) 0) (eq import-object :undefined))
      (throw-type-error "~A: Imports argument must be present and must be an object" context))
    (unless (or (eq import-object :undefined) (js-object-p import-object))
      (throw-type-error "~A: Argument 1 must be an object" context))
    (let ((externs (make-array (length imports))))
      (loop
        for import across imports
        for i from 0
        do (let* ((mod-name (wasm-import-module import))
                  (name (wasm-import-name import))
                  (o (js-get import-object (string-to-key mod-name))))
             (unless (js-object-p o)
               (throw-type-error "~A: Import #~D \"~A\": module is not an object or function"
                                 context i mod-name))
             (let ((v (js-get o (string-to-key name)))
                   (desc (wasm-import-desc import)))
               (setf
                (svref externs i)
                (ecase (wasm-import-kind import)
                  (:function
                   (unless (callable-p v)
                     (wasm-link-error context "Import #~D \"~A\" \"~A\": function import requires a callable"
                                      i mod-name name))
                   (let ((f (and (js-native-p v) (native-data v))))
                     (if (wasm-func-p f)
                         (if (deftype-subtype-p (wasm-func-type f) desc)
                             f
                             (wasm-link-error context "Import #~D \"~A\" \"~A\": imported function does not match the expected type"
                                              i mod-name name))
                         (make-wasm-func :type desc :host v :index i :host-form (import-body v)))))
                  (:global
                   (let ((type (car desc)) (mutable (cdr desc)))
                     (cond ((js-wasm-global-p v)
                            (unless (eq (and (wasm-global-mutable v) t) (and mutable t))
                              (wasm-link-error context "Import #~D \"~A\" \"~A\": imported global does not match the expected mutability"
                                               i mod-name name))
                            (unless (if mutable
                                        (eq (wasm-global-type v) type)
                                        (wasm-subtype-p (wasm-global-type v) type))
                              (wasm-link-error context "Import #~D \"~A\" \"~A\": imported global does not match the expected type"
                                               i mod-name name))
                            v)
                           (mutable
                            (wasm-link-error context "Import #~D \"~A\" \"~A\": imported mutable global must be a WebAssembly.Global object"
                                             i mod-name name))
                           ((and (eq type :i64) (js-bigint-p v))
                            (make-wasm-global-object type nil (js-to-wasm-value type v)))
                           ((and (member type '(:i32 :f32 :f64)) (typep v 'js-number))
                            (make-wasm-global-object type nil (js-to-wasm-value type v)))
                           ((wasm-ref-type-p type)
                            (let ((value (js-try (js-to-wasm-value type v)
                                                 (e) (progn e (wasm-link-error context "Import #~D \"~A\" \"~A\": global import must be a function or null"
                                                                               i mod-name name)))))
                              (make-wasm-global-object type nil value)))
                           (t (wasm-link-error context "Import #~D \"~A\" \"~A\": global import must be a number, valid Wasm reference, or WebAssembly.Global object"
                                               i mod-name name)))))
                  (:memory
                   (unless (js-wasm-memory-p v)
                     (wasm-link-error context "Import #~D \"~A\" \"~A\": memory import must be a WebAssembly.Memory object"
                                      i mod-name name))
                   (let ((pages (wasm-memory-pages v))
                         (max (wasm-memory-maximum v)))
                     (when (< pages (car desc))
                       (wasm-link-error context "Import #~D \"~A\" \"~A\": memory import has ~D pages which is smaller than the declared initial of ~D"
                                        i mod-name name pages (car desc)))
                     (when (cdr desc)
                       (unless max
                         (wasm-link-error context "Import #~D \"~A\" \"~A\": memory import has no maximum limit, expected at most ~D"
                                          i mod-name name (cdr desc)))
                       (when (> max (cdr desc))
                         (wasm-link-error context "Import #~D \"~A\" \"~A\": memory import has a larger maximum size ~D than the module's declared maximum ~D"
                                          i mod-name name max (cdr desc)))))
                   v)
                  (:table
                   (unless (js-wasm-table-p v)
                     (wasm-link-error context "Import #~D \"~A\" \"~A\": table import requires a WebAssembly.Table"
                                      i mod-name name))
                   (destructuring-bind (type min max) desc
                     (let ((size (length (wasm-table-entries v))))
                       (unless (eq (wasm-table-type v) type)
                         (wasm-link-error context "Import #~D \"~A\" \"~A\": imported table does not match the expected type"
                                          i mod-name name))
                       (when (< size min)
                         (wasm-link-error context "Import #~D \"~A\" \"~A\": table import has ~D elements which is smaller than the declared initial of ~D"
                                          i mod-name name size min))
                       (when max
                         (unless (wasm-table-maximum v)
                           (wasm-link-error context "Import #~D \"~A\" \"~A\": table import has no maximum length, expected ~D"
                                            i mod-name name max))
                         (when (> (wasm-table-maximum v) max)
                           (wasm-link-error context "Import #~D \"~A\" \"~A\": table import has a larger maximum size ~D than the module's declared maximum ~D"
                                            i mod-name name (wasm-table-maximum v) max)))))
                   v)
                  (:tag
                   (unless (wasm-tag-p v)
                     (wasm-link-error context "Import #~D \"~A\" \"~A\": tag import requires a WebAssembly.Tag"
                                      i mod-name name))
                   (unless (eq (wasm-tag-type v) desc)
                     (wasm-link-error context "Import #~D \"~A\" \"~A\": imported tag does not match the expected type"
                                      i mod-name name))
                   v))))))
      externs)))

(defun wasm-exports-object (inst)
  (let ((exports (make-object :null)))
    (loop for (name kind index) across (wasm-module-exports (wasm-instance-module inst))
          do (create-data-property
                  exports (string-to-key name)
                  (ecase kind
                    (:function (wasm-exported-function (svref (wasm-instance-funcs inst) index)))
                    (:table (svref (wasm-instance-tables inst) index))
                    (:memory (svref (wasm-instance-memories inst) index))
                    (:global (svref (wasm-instance-globals inst) index))
                    (:tag (svref (wasm-instance-tags inst) index)))))
    (set-integrity-level exports t)
    exports))

(defun wasm-new-instance (module-object externs &optional (proto (intrinsic :wasm-instance-prototype)))
  "Instantiate the JS-WASM-MODULE with the externs read: a JS-WASM-INSTANCE."
  (let ((inst (wasm-instantiate-module (wasm-module-object-module module-object) externs)))
    (make-js-wasm-instance :shape (root-shape proto) :slots +no-slots+
                           :instance inst :exports (wasm-exports-object inst))))

(defun wasm-new-module-object (module &optional (proto (intrinsic :wasm-module-prototype)))
  (make-js-wasm-module :shape (root-shape proto) :slots +no-slots+ :module module))

(defun wasm-settle (promise thunk)
  "Resolve PROMISE with the value of THUNK, or reject it with what it throws."
  (js-try (resolve-promise promise (funcall (the function thunk)))
          (e) (reject-promise promise e)))

(defun wasm-instantiate-later (module-object import-object promise wrap)
  "Asynchronously instantiate: the imports are read now, the instance made
in a job; PROMISE gets the result of WRAP on the instance."
  (js-try (let ((externs (wasm-read-imports (wasm-module-object-module module-object) import-object
                                            "WebAssembly.instantiate()")))
            (enqueue-microtask
             (lambda ()
               (wasm-settle promise (lambda ()
                                      (funcall (the function wrap)
                                               (wasm-new-instance module-object externs)))))))
          (e) (reject-promise promise e)))

(defun this-wasm (this predicate interface name)
  (unless (funcall (the function predicate) this)
    (throw-type-error "WebAssembly.~A.~A: Receiver is not a WebAssembly.~A" interface name interface))
  this)

(defun wasm-module-argument (value context)
  (unless (js-wasm-module-p value)
    (throw-type-error "~A: Argument 0 must be a WebAssembly.Module" context))
  (wasm-module-object-module value))

(defun wasm-kind-name (kind)
  (ecase kind (:function "function") (:table "table") (:memory "memory") (:global "global")
    (:tag "tag")))

;;; ---- the realm

(defun make-wasm-interface (namespace name length function proto)
  (let ((ctor (make-native-constructor name length function proto)))
    (put namespace name ctor)
    (put proto *symbol-to-string-tag* (concatenate 'string "WebAssembly." name) +attr-configurable+)
    ctor))

(defun wasm-enumerable-members (object &rest names)
  "Make the members NAMES of OBJECT enumerable, as WebIDL defines them."
  (dolist (name names)
    (let ((v (get-slot-value object name)))
      (put object name v (if (accessor-p v)
                             (logior +attr-configurable+ +attr-enumerable+ +attr-accessor+)
                             +attr-default+)))))

(defmacro wasm-constructor-guard (new-target name)
  `(when (eq ,new-target :undefined)
     (throw-type-error "WebAssembly.~A must be invoked with 'new'" ,name)))

(define-realm-initializer init-webassembly (realm)
  (let ((namespace (make-object))
        (memory-proto (make-object))
        (table-proto (make-object))
        (global-proto (make-object))
        (module-proto (make-object))
        (instance-proto (make-object))
        (tag-proto (make-object))
        (exception-proto (make-object)))
    (setf (intrinsic :wasm-memory-prototype realm) memory-proto
          (intrinsic :wasm-table-prototype realm) table-proto
          (intrinsic :wasm-global-prototype realm) global-proto
          (intrinsic :wasm-module-prototype realm) module-proto
          (intrinsic :wasm-instance-prototype realm) instance-proto
          (intrinsic :wasm-tag-prototype realm) tag-proto
          (intrinsic :wasm-exception-prototype realm) exception-proto)
    (defglobal "WebAssembly" namespace)
    (put namespace *symbol-to-string-tag* "WebAssembly" +attr-configurable+)
    ;; the errors
    (let ((*native-frame* nil)
          (error-ctor (intrinsic :error-constructor realm)))
      (loop for (name key) in '(("CompileError" :wasm-compile-error-prototype)
                                ("LinkError" :wasm-link-error-prototype)
                                ("RuntimeError" :wasm-runtime-error-prototype))
            do (put namespace name
                    (make-error-constructor realm name (make-object (realm-error-prototype realm))
                                            key error-ctor nil))))
    ;; Module
    (let ((ctor (make-wasm-interface
                 namespace "Module" 1
                 (native (new-target bytes)
                   (wasm-constructor-guard new-target "Module")
                   (let ((bytes (wasm-bytes-argument bytes "WebAssembly.Module()")))
                     (wasm-new-module-object
                      (wasm-compile-or-throw bytes "WebAssembly.Module()")
                      (get-prototype-from-constructor new-target :wasm-module-prototype))))
                 module-proto)))
      (defnative ctor "exports" 1 (this module)
        (let ((m (wasm-module-argument module "WebAssembly.Module.exports()")))
          (make-array-from-list
           (loop for (name kind) across (wasm-module-exports m)
                 collect (let ((o (make-object)))
                           (put o "name" name +attr-default+)
                           (put o "kind" (wasm-kind-name kind) +attr-default+)
                           o)))))
      (defnative ctor "imports" 1 (this module)
        (let ((m (wasm-module-argument module "WebAssembly.Module.imports()")))
          (make-array-from-list
           (loop for import across (wasm-module-imports m)
                 collect (let ((o (make-object)))
                           (put o "module" (wasm-import-module import) +attr-default+)
                           (put o "name" (wasm-import-name import) +attr-default+)
                           (put o "kind" (wasm-kind-name (wasm-import-kind import)) +attr-default+)
                           o)))))
      (defnative ctor "customSections" 2 (this module section-name &argc argc)
        (let ((m (wasm-module-argument module "WebAssembly.Module.customSections()")))
          (when (< argc 2)
            (throw-type-error "WebAssembly.Module.customSections(): Argument 1 is required"))
          (let ((name (flat-string section-name)))
            (make-array-from-list
             (loop for (n . octets) in (wasm-module-customs m)
                   when (string= n name)
                     collect (make-array-buffer-object (intrinsic :arraybuffer-prototype)
                                                       (copy-seq octets))))))))
    ;; Instance
    (make-wasm-interface
     namespace "Instance" 1
     (native (new-target module import-object)
       (wasm-constructor-guard new-target "Instance")
       (unless (js-wasm-module-p module)
         (throw-type-error "WebAssembly.Instance(): Argument 0 must be a WebAssembly.Module"))
       (let ((externs (wasm-read-imports (wasm-module-object-module module) import-object
                                         "WebAssembly.Instance()")))
         (wasm-new-instance module externs
                            (get-prototype-from-constructor new-target :wasm-instance-prototype))))
     instance-proto)
    (defgetter instance-proto "exports" (this)
      (wasm-instance-object-exports (this-wasm this #'js-wasm-instance-p "Instance" "exports")))
    ;; validate, compile, instantiate
    (defnative namespace "validate" 1 (this bytes)
      (let ((bytes (wasm-bytes-argument bytes "WebAssembly.validate()")))
        (if (wasm-compile bytes) t nil)))
    (defnative namespace "compile" 1 (this bytes)
      (let ((promise (new-promise))
            (bytes (buffer-source-bytes bytes)))
        (if (null bytes)
            (reject-promise promise (make-js-error-of :type-error "WebAssembly.compile(): Argument 0 must be a buffer source"))
            (enqueue-microtask
             (lambda ()
               (wasm-settle promise
                            (lambda ()
                              (wasm-new-module-object
                               (wasm-compile-or-throw bytes "WebAssembly.compile()")))))))
        promise))
    (defnative namespace "instantiate" 1 (this source import-object)
      (let ((promise (new-promise)))
        (if (js-wasm-module-p source)
            (wasm-instantiate-later source import-object promise #'identity)
            (let ((bytes (buffer-source-bytes source)))
              (if (null bytes)
                  (reject-promise promise (make-js-error-of :type-error "WebAssembly.instantiate(): Argument 0 must be a buffer source or a WebAssembly.Module object"))
                  (enqueue-microtask
                   (lambda ()
                     (multiple-value-bind (module message) (wasm-compile bytes)
                       (if (null module)
                           (reject-promise promise
                                           (make-error-object (intrinsic :wasm-compile-error-prototype)
                                                              (format nil "WebAssembly.instantiate(): ~A" message)))
                           (let ((module-object (wasm-new-module-object module)))
                             (wasm-instantiate-later
                              module-object import-object promise
                              (lambda (instance)
                                (let ((result (make-object)))
                                  (put result "module" module-object +attr-default+)
                                  (put result "instance" instance +attr-default+)
                                  result)))))))))))
        promise))
    ;; Memory
    (make-wasm-interface
     namespace "Memory" 1
     (native (new-target descriptor)
       (wasm-constructor-guard new-target "Memory")
       (unless (js-object-p descriptor)
         (throw-type-error "WebAssembly.Memory(): Argument 0 must be a memory descriptor"))
       ;; the members are read in the order of their names
       (let* ((initial-value (js-get descriptor (key "initial")))
              (initial (if (eq initial-value :undefined)
                           (throw-type-error "WebAssembly.Memory(): Property 'initial' is required")
                           (wasm-enforce-range initial-value "Property 'initial'")))
              (maximum-value (js-get descriptor (key "maximum")))
              (maximum (if (eq maximum-value :undefined)
                           nil
                           (wasm-enforce-range maximum-value "Property 'maximum'")))
              (shared (to-boolean (js-get descriptor (key "shared")))))
         (when (> initial +wasm-max-pages+)
           (throw-range-error "WebAssembly.Memory(): Property 'initial': value ~A is above the upper bound ~A"
                              initial +wasm-max-pages+))
         (when maximum
           (when (> maximum +wasm-max-pages+)
             (throw-range-error "WebAssembly.Memory(): Property 'maximum': value ~A is above the upper bound ~A"
                                maximum +wasm-max-pages+))
           (when (< maximum initial)
             (throw-range-error "WebAssembly.Memory(): Property 'maximum': value ~A is below the lower bound ~A"
                                maximum initial)))
         (when shared
           (throw-type-error "WebAssembly.Memory(): a shared memory is not supported"))
         (when (> initial +wasm-memory-limit+)
           (throw-range-error "WebAssembly.Memory(): could not allocate memory"))
         (make-wasm-memory-object initial maximum
                                  (get-prototype-from-constructor new-target :wasm-memory-prototype))))
     memory-proto)
    (defgetter memory-proto "buffer" (this)
      (wasm-memory-buffer (this-wasm this #'js-wasm-memory-p "Memory" "buffer")))
    (defnative memory-proto "grow" 1 (this delta)
      (this-wasm this #'js-wasm-memory-p "Memory" "grow")
      (let ((delta (wasm-enforce-range delta "Argument 0" "WebAssembly.Memory.grow()")))
        (or (wasm-memory-grow this delta)
            (throw-range-error "WebAssembly.Memory.grow(): Maximum memory size exceeded"))))
    ;; Table
    (make-wasm-interface
     namespace "Table" 1
     (native (new-target descriptor value &argc argc)
       (wasm-constructor-guard new-target "Table")
       (unless (js-object-p descriptor)
         (throw-type-error "WebAssembly.Table(): Argument 0 must be a table descriptor"))
       (let* ((context "WebAssembly.Table()")
              (element-value (js-get descriptor (key "element")))
              (type (if (eq element-value :undefined)
                        (throw-type-error "~A: Descriptor property 'element' is required" context)
                        (or (wasm-parse-ref-type (flat-string element-value))
                            (throw-type-error "~A: Descriptor property 'element' must be a WebAssembly reference type" context))))
              (initial-value (js-get descriptor (key "initial")))
              (initial (if (eq initial-value :undefined)
                           (throw-type-error "~A: Property 'initial' is required" context)
                           (wasm-enforce-range initial-value "Property 'initial'" context)))
              (maximum-value (js-get descriptor (key "maximum")))
              (maximum (if (eq maximum-value :undefined)
                           nil
                           (wasm-enforce-range maximum-value "Property 'maximum'" context))))
         (when (> initial +wasm-max-table-size+)
           (throw-range-error "~A: Property 'initial': value ~A is above the upper bound ~A"
                              context initial +wasm-max-table-size+))
         (when (and maximum (< maximum initial))
           (throw-range-error "~A: Property 'maximum': value ~A is below the lower bound ~A"
                              context maximum initial))
         (let ((init (if (or (< argc 2) (eq value :undefined))
                         (wasm-default-value type)
                         (js-to-wasm-value type value))))
           (make-wasm-table-object type initial maximum init
                                   (get-prototype-from-constructor new-target :wasm-table-prototype)))))
     table-proto)
    (defgetter table-proto "length" (this)
      (length (wasm-table-entries (this-wasm this #'js-wasm-table-p "Table" "length"))))
    (defnative table-proto "grow" 1 (this delta value &argc argc)
      (this-wasm this #'js-wasm-table-p "Table" "grow")
      (let* ((delta (wasm-enforce-range delta "Argument 0" "WebAssembly.Table.grow()"))
             (type (wasm-table-type this))
             (init (if (< argc 2) (wasm-default-value type) (js-to-wasm-value type value))))
        (or (wasm-table-grow this delta init)
            (throw-range-error "WebAssembly.Table.grow(): failed to grow table by ~A" delta))))
    (defnative table-proto "get" 1 (this index)
      (this-wasm this #'js-wasm-table-p "Table" "get")
      (let ((i (wasm-enforce-range index "Argument 0" "WebAssembly.Table.get()"))
            (elements (wasm-table-entries this)))
        (when (>= i (length elements))
          (throw-range-error "WebAssembly.Table.get(): invalid address ~A in ~A table of size ~A"
                             i (wasm-type-name (wasm-table-type this)) (length elements)))
        (wasm-to-js-value (wasm-table-type this) (svref elements i))))
    (defnative table-proto "set" 1 (this index value &argc argc)
      (this-wasm this #'js-wasm-table-p "Table" "set")
      (let ((i (wasm-enforce-range index "Argument 0" "WebAssembly.Table.set()"))
            (elements (wasm-table-entries this))
            (type (wasm-table-type this)))
        (when (>= i (length elements))
          (throw-range-error "WebAssembly.Table.set(): invalid address ~A in ~A table of size ~A"
                             i (wasm-type-name type) (length elements)))
        (setf (svref elements i)
              (if (< argc 2) (wasm-default-value type) (js-to-wasm-value type value)))
        :undefined))
    ;; Global
    (make-wasm-interface
     namespace "Global" 1
     (native (new-target descriptor value &argc argc)
       (wasm-constructor-guard new-target "Global")
       (unless (js-object-p descriptor)
         (throw-type-error "WebAssembly.Global(): Argument 0 must be a global descriptor"))
       (let* ((mutable (to-boolean (js-get descriptor (key "mutable"))))
              (type (wasm-parse-value-type (js-get descriptor (key "value")) "WebAssembly.Global()"))
              (v (if (or (< argc 2) (eq value :undefined))
                     (wasm-default-value type)
                     (js-to-wasm-value type value))))
         (make-wasm-global-object type mutable v
                                  (get-prototype-from-constructor new-target :wasm-global-prototype))))
     global-proto)
    (defnative global-proto "valueOf" 0 (this)
      (this-wasm this #'js-wasm-global-p "Global" "valueOf")
      (wasm-to-js-value (wasm-global-type this) (wasm-global-value this)))
    (defgetter global-proto "value" (this)
      (this-wasm this #'js-wasm-global-p "Global" "value")
      (wasm-to-js-value (wasm-global-type this) (wasm-global-value this)))
    (defsetter global-proto "value" (this value)
      (this-wasm this #'js-wasm-global-p "Global" "value")
      (unless (wasm-global-mutable this)
        (throw-type-error "WebAssembly.Global.value: Can't set the value of an immutable global."))
      (setf (wasm-global-value this) (js-to-wasm-value (wasm-global-type this) value))
      :undefined)
    ;; Tag
    (make-wasm-interface
     namespace "Tag" 1
     (native (new-target descriptor)
       (wasm-constructor-guard new-target "Tag")
       (unless (js-object-p descriptor)
         (throw-type-error "WebAssembly.Tag(): Argument 0 must be a tag type"))
       (let ((parameters (js-get descriptor (key "parameters"))))
         (unless (js-object-p parameters)
           (throw-type-error "WebAssembly.Tag(): Argument 0 must be a tag type with 'parameters'"))
         (make-wasm-tag-object
          (wasm-func-deftype (mapcar (lambda (v) (wasm-parse-value-type v "WebAssembly.Tag()"))
                                     (iterable-to-list parameters))
                             '())
          (get-prototype-from-constructor new-target :wasm-tag-prototype))))
     tag-proto)
    ;; Exception
    (make-wasm-interface
     namespace "Exception" 1
     (native (new-target tag payload)
       (wasm-constructor-guard new-target "Exception")
       (unless (wasm-tag-p tag)
         (throw-type-error "WebAssembly.Exception(): Argument 0 must be a WebAssembly tag"))
       (unless (js-object-p payload)
         (throw-type-error "WebAssembly.Exception(): Argument 1 must be an iterable object"))
       (let ((values (iterable-to-list payload))
             (params (deftype-params (wasm-tag-type tag))))
         (unless (= (length values) (length params))
           (throw-type-error "WebAssembly.Exception(): Number of exception values does not match signature length"))
         (make-wasm-exception-object
          tag
          (map 'simple-vector #'js-to-wasm-value params values)
          (get-prototype-from-constructor new-target :wasm-exception-prototype))))
     exception-proto)
    (defnative exception-proto "getArg" 2 (this tag index)
      (unless (wasm-exception-p this)
        (throw-type-error "WebAssembly.Exception.getArg(): Receiver is not a WebAssembly.Exception"))
      (unless (wasm-tag-p tag)
        (throw-type-error "WebAssembly.Exception.getArg(): Argument 0 must be a WebAssembly.Tag"))
      (unless (eq (wasm-exception-tag this) tag)
        (throw-type-error "WebAssembly.Exception.getArg(): First argument does not match the exception tag"))
      (let ((i (wasm-enforce-range index "Argument 1" "WebAssembly.Exception.getArg()"))
            (payload (wasm-exception-payload this)))
        (unless (< i (length payload))
          (throw-range-error "WebAssembly.Exception.getArg(): Index out of range"))
        (wasm-to-js-value (svref (deftype-params (wasm-tag-type tag)) i) (svref payload i))))
    (defnative exception-proto "is" 1 (this tag)
      (unless (wasm-exception-p this)
        (throw-type-error "WebAssembly.Exception.is(): Receiver is not a WebAssembly.Exception"))
      (unless (wasm-tag-p tag)
        (throw-type-error "WebAssembly.Exception.is(): Argument 0 must be a WebAssembly.Tag"))
      (eq (wasm-exception-tag this) tag))
    (wasm-enumerable-members namespace "validate" "compile" "instantiate")
    (wasm-enumerable-members exception-proto "getArg" "is")
    (wasm-enumerable-members (js-get namespace (key "Module")) "exports" "imports" "customSections")
    (wasm-enumerable-members instance-proto "exports")
    (wasm-enumerable-members memory-proto "grow" "buffer")
    (wasm-enumerable-members table-proto "grow" "get" "set" "length")
    (wasm-enumerable-members global-proto "valueOf" "value")))
