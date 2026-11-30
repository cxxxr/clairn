;;;; Built-ins: the WebAssembly namespace (WebAssembly JavaScript Interface).
;;;;
;;;; Only WebAssembly.Memory is here: a memory of 64 KiB pages whose buffer
;;;; is an ArrayBuffer that cannot be transferred (its detach key is
;;;; :wasm-memory), and that grow() detaches and replaces.  Modules cannot be
;;;; compiled or instantiated, so WebAssembly.Module, Instance, compile,
;;;; instantiate and validate are absent (a page that tests for them falls
;;;; back to its JavaScript code).  A shared memory is not supported.

(in-package :clairn.js)

(defconstant +wasm-page-size+ 65536)
(defconstant +wasm-max-pages+ 65536)

(defun wasm-enforce-range (value what)
  "WebIDL's [EnforceRange] unsigned long."
  (let ((n (to-number value)))
    (when (or (nan-p n) (infinite-p n))
      (throw-type-error "WebAssembly.Memory(): ~A must be convertible to a valid number" what))
    (let ((i (truncate n)))
      (unless (<= 0 i 4294967295)
        (throw-type-error "WebAssembly.Memory(): ~A must be in the unsigned long range" what))
      i)))

(defun wasm-memory-new-buffer (pages)
  (let ((buffer (make-array-buffer-object (intrinsic :arraybuffer-prototype)
                                          (make-byte-block (* pages +wasm-page-size+)))))
    (setf (arraybuffer-detach-key buffer) :wasm-memory)
    buffer))

(defun this-wasm-memory (this name)
  (unless (js-wasm-memory-p this)
    (throw-type-error "WebAssembly.Memory.~A: Receiver is not a WebAssembly.Memory" name))
  this)

(define-realm-initializer init-webassembly (realm)
  (let* ((namespace (make-object))
         (proto (make-object))
         (ctor (make-native-constructor
                "Memory" 1
                (native (new-target descriptor)
                  (when (eq new-target :undefined)
                    (throw-type-error "WebAssembly.Memory must be invoked with 'new'"))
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
                    (make-js-wasm-memory
                     :shape (root-shape (get-prototype-from-constructor new-target :wasm-memory-prototype))
                     :slots +no-slots+
                     :buffer (wasm-memory-new-buffer initial)
                     :maximum maximum)))
                proto)))
    (setf (intrinsic :wasm-memory-prototype realm) proto)
    (defglobal "WebAssembly" namespace)
    (put namespace *symbol-to-string-tag* "WebAssembly" +attr-configurable+)
    (put namespace "Memory" ctor)
    (defgetter proto "buffer" (this)
      (wasm-memory-buffer (this-wasm-memory this "buffer")))
    (defnative proto "grow" 1 (this delta)
      (this-wasm-memory this "grow")
      (let* ((delta (wasm-enforce-range delta "Argument 0"))
             (old (wasm-memory-buffer this))
             (old-pages (floor (buffer-length old) +wasm-page-size+))
             (new-pages (+ old-pages delta)))
        (when (> new-pages (or (wasm-memory-maximum this) +wasm-max-pages+))
          (throw-range-error "WebAssembly.Memory.grow(): Maximum memory size exceeded"))
        (let ((new (wasm-memory-new-buffer new-pages)))
          (replace (the ta-bytes (arraybuffer-data new)) (the ta-bytes (arraybuffer-data old)))
          (detach-array-buffer old :wasm-memory)
          (setf (wasm-memory-buffer this) new))
        old-pages))
    (put proto *symbol-to-string-tag* "WebAssembly.Memory" +attr-configurable+)))
