;;;; The values of JavaScript and the structures of the engine.
;;;;
;;;; A JavaScript value is one of:
;;;;   :undefined  :null
;;;;   T  NIL                       true and false
;;;;   a number                     a double-float, or an integer in the smi
;;;;                                range (an integral value that is not -0)
;;;;   a string                     a simple Lisp string of UTF-16 code units,
;;;;                                or a ROPE (a lazy concatenation; see FLAT)
;;;;   a JS-SYMBOL
;;;;   a JS-BIGINT
;;;;   a JS-OBJECT (or a structure that includes it)
;;;; No other Lisp object is a JavaScript value.  The symbols %HOLE, %TDZ and
;;;; %LAZY are internal markers that never escape to JavaScript code.

(in-package :clairn.js)

;;; ---- numbers

(deftype smi () '(integer -536870912 536870911))
(deftype js-number () '(or smi double-float))

(defmacro smi-p (x) `(typep ,x 'smi))

;;; ---- property keys
;;;
;;; A property key is a non-negative integer below 2^32 - 1 (an array
;;; index), a PKEY (an interned string) or a JS-SYMBOL.  Two equal string
;;; keys are the same PKEY, so keys compare with EQ (EQL with the integers).

(defstruct (pkey (:constructor %make-pkey (name hash)))
  (name nil)                            ; the string (the description for symbols)
  (hash 0 :type fixnum))

(defstruct (js-symbol (:include pkey)
                      (:constructor %make-js-symbol (name hash)))
  (registry-key nil))                   ; the key of Symbol.for, or NIL

(defmethod print-object ((k pkey) stream)
  (print-unreadable-object (k stream)
    (format stream "~A ~S" (if (js-symbol-p k) "symbol" "key") (pkey-name k))))

(defvar *key-table* (make-hash-table :test 'equal :size 4096))
(defvar *key-counter* 0)
(declaim (type fixnum *key-counter*))

(defun next-key-hash ()
  (setf *key-counter* (logand (+ *key-counter* 1) #xFFFFFFF)))

(declaim (inline intern-key))
(defun intern-key (string)
  "The PKEY of the simple string STRING (which is not an array index)."
  (or (gethash string *key-table*)
      (setf (gethash string *key-table*) (%make-pkey string (next-key-hash)))))

(defun make-js-symbol (&optional (description :undefined))
  (%make-js-symbol description (next-key-hash)))

(defmacro key (string)
  "The PKEY of the literal STRING, interned once at load time."
  `(load-time-value (intern-key ,string)))

;;; ---- other primitive values

(defstruct (js-bigint (:constructor make-js-bigint (value)))
  (value 0 :type integer))

(defmethod print-object ((b js-bigint) stream)
  (format stream "#<bigint ~D>" (js-bigint-value b)))

;;; A rope is the lazy concatenation of two strings.  FLAT turns it into a
;;; simple string and remembers the result.
(defstruct (rope (:constructor %make-rope (left right length depth)))
  left right
  (length 0 :type fixnum)
  (depth 0 :type fixnum))

(deftype js-string () '(or string rope))
(defmacro js-string-p (x)
  (let ((v (gensym)))
    `(let ((,v ,x)) (or (stringp ,v) (rope-p ,v)))))

;;; ---- shapes (hidden classes)

(defconstant +attr-writable+ 1)
(defconstant +attr-enumerable+ 2)
(defconstant +attr-configurable+ 4)
(defconstant +attr-accessor+ 8)
(defconstant +attr-default+ 7)
(defconstant +attr-hidden+ 5 "writable and configurable, not enumerable")
(defconstant +attr-none+ 0)

(defstruct (shape (:constructor %make-shape))
  (proto :null)                 ; the prototype of the objects: a JS-OBJECT or :NULL
  (parent nil)                  ; the shape this one adds a property to
  (key nil)                     ; that property
  (info 0 :type fixnum)         ; (logior (ash slot-index 4) attributes) of that property
  (count 0 :type fixnum)        ; the number of slots
  (table nil)                   ; key -> info (a hash table); always present in dictionaries
  (transitions nil)             ; list of child shapes, or a hash table key -> list
  (dict nil)                    ; true: the shape of one object only, modified in place
  (keys nil)                    ; dictionaries: adjustable vector of the keys by slot (NIL: deleted)
  (deleted 0 :type fixnum)      ; dictionaries: the number of NILs in KEYS
  (lazy nil)                    ; a slot may hold %LAZY (the prototype of a function)
  (extensible t)
  (vtable nil)                  ; the internal methods of an exotic object, or NIL
  (child-roots nil))            ; alist vtable -> root shape of the objects whose prototype
                                ; has this shape (so: only in dictionaries)

(defstruct (accessor (:constructor make-accessor (getter setter)))
  (getter :undefined)
  (setter :undefined))

;;; A property of a sparse element table that is not a plain data property.
(defstruct (prop-cell (:constructor make-prop-cell (value attrs)))
  value                         ; the value, or an ACCESSOR
  (attrs 0 :type fixnum))

;;; ---- objects

(defvar +no-slots+ (vector))

(defstruct (js-object (:conc-name obj-)
                      (:constructor %make-object (shape slots)))
  (shape nil)
  (slots +no-slots+ :type simple-vector)
  (elements nil))               ; the properties with integer keys: NIL, a simple vector
                                ; (%HOLE marks absent ones) or a hash table index ->
                                ; value | PROP-CELL

(defmethod print-object ((o js-object) stream)
  (print-unreadable-object (o stream :type t)))

(defstruct (js-array (:include js-object)
                     (:constructor %make-array (shape slots elements length)))
  (length 0)                    ; integer in [0, 2^32 - 1]
  (length-writable t))

(defstruct (js-function (:include js-object) (:conc-name fn-))
  (call nil)                    ; (lambda (fn this argc a0 a1 a2 a3 rest))
  (construct nil)               ; NIL, or (lambda (fn new-target argc a0 a1 a2 a3 rest))
  (realm nil))

;;; What the closures of one function literal share.
(defstruct (code (:constructor %make-code))
  (name "")                     ; a string
  (node nil)                    ; the :function node
  (scope nil)                   ; its analyzed scope
  (entry nil)                   ; the compiled entry, made at the first call
  (kind :normal)
  (strict nil)
  (generator nil)
  (async nil)
  (param-count 0)               ; the "length" of the function
  (source nil)                  ; the SOURCE structure
  (start 0) (end 0) (line 0)
  (shape-cache nil)             ; (prototype-object . root-shape) of the last `new`
  (uses-new-target nil)
  (data nil))

(defvar *realm* nil "The current realm.")

(defstruct (source (:constructor make-source (text name &optional (realm *realm*)))
                   (:constructor %make-source-with-offsets (text name offsets &optional (realm *realm*))))
  (text "")
  (name "")
  (line-starts nil)             ; a vector of the offsets where the lines start, once needed
  (offsets nil)                 ; the OFFSET-LOG of its nodes (see *PS-OFFSETS*)
  (realm nil)                   ; the realm whose code this is
  ;; where the text starts in its file (an inline script in its HTML): the
  ;; lines before it, and the columns before it on its first line
  (line-offset 0)
  (column-offset 0))

(defun make-source-with-offsets (text name &optional (offsets (make-offset-log)))
  "A source whose parse records the offsets of its statements (bind
*PS-OFFSETS* to its SOURCE-OFFSETS around the parse)."
  (%make-source-with-offsets text name offsets))

(defstruct (js-closure (:include js-function) (:conc-name clo-))
  (code nil)
  (env nil)
  (home nil)                    ; the home object, for super
  (fields nil)                  ; class constructors: list of field definitions
  (class-data nil))             ; class constructors: brand, heritage kind ...

(defstruct (js-native (:include js-function) (:conc-name native-))
  (data nil))

(defstruct (js-bound (:include js-function) (:conc-name bound-))
  target this args)

;;; Objects with internal slots.

(defstruct (js-wrapper (:include js-object) (:conc-name wrapper-))
  value)                        ; Boolean, Number, String, Symbol and BigInt objects

(defstruct (js-error (:include js-object) (:conc-name error-))
  (stack nil)                   ; the stack trace captured at construction (a string) or NIL
  (data nil))

(defstruct (js-date (:include js-object) (:conc-name date-))
  (time 0d0))                   ; time value: a number, NaN when invalid

(defstruct (js-regexp (:include js-object) (:conc-name regexp-))
  source flags matcher (data nil))

(defstruct (js-map (:include js-object) (:conc-name map-))
  table                         ; see collections
  (data nil))

(defstruct (js-set (:include js-object) (:conc-name set-))
  table (data nil))

(defstruct (js-weakmap (:include js-object) (:conc-name weakmap-))
  table)
(defstruct (js-weakset (:include js-object) (:conc-name weakset-))
  table)
(defstruct (js-weakref (:include js-object) (:conc-name weakref-))
  target)
(defstruct (js-finalization-registry (:include js-object) (:conc-name finreg-))
  callback (cells nil))

(defstruct (js-promise (:include js-object) (:conc-name promise-))
  (state :pending)              ; :pending :fulfilled :rejected
  (result :undefined)
  (fulfill-reactions nil)
  (reject-reactions nil)
  (handled nil))

(defstruct (js-proxy (:include js-function) (:conc-name proxy-))
  ;; A proxy includes JS-FUNCTION so that a callable proxy is a function;
  ;; CALL is NIL when the target is not callable.
  target handler)

(defstruct (js-arguments (:include js-object) (:conc-name arguments-))
  (env nil)                     ; mapped arguments: the frame of the function
  (map nil))                    ; and a vector: argument index -> frame slot or NIL

(defstruct (js-arraybuffer (:include js-object) (:conc-name arraybuffer-))
  ;; DATA is always a (simple-array (unsigned-byte 8) (*)) whose length is the
  ;; byte length of the buffer; a detached buffer has an empty one (and
  ;; DETACHED true).  Resizing replaces the vector, so never keep it.
  (data nil)
  (max-length nil)              ; resizable buffers: the maximum byte length (an integer)
  (shared nil)
  (detached nil)
  ;; [[ArrayBufferDetachKey]]: NIL (undefined), or the key that DETACH-ARRAY-BUFFER
  ;; must be given (the buffer of a WebAssembly.Memory cannot be transferred)
  (detach-key nil))

(defstruct (js-wasm-memory (:include js-object) (:conc-name wasm-memory-))
  ;; a WebAssembly.Memory: BUFFER is its current ArrayBuffer (detach key
  ;; :wasm-memory), MAXIMUM the maximum number of pages or NIL
  buffer (maximum nil))

(defstruct (js-wasm-module (:include js-object) (:conc-name wasm-module-object-))
  ;; a WebAssembly.Module: MODULE is the decoded and validated WASM-MODULE
  module)

(defstruct (js-wasm-instance (:include js-object) (:conc-name wasm-instance-object-))
  ;; a WebAssembly.Instance: INSTANCE is the WASM-INSTANCE, EXPORTS the
  ;; frozen exports object
  instance exports)

(defstruct (js-wasm-table (:include js-object) (:conc-name wasm-table-))
  ;; a WebAssembly.Table, which is also the table of the instances that
  ;; import or define it: ELEMENTS a simple vector (:null for a null
  ;; reference), TYPE :funcref or :externref, MAXIMUM NIL or a number
  (entries #()) (type :funcref) (maximum nil))

(defstruct (js-wasm-global (:include js-object) (:conc-name wasm-global-))
  ;; a WebAssembly.Global, which is also the global of the instances:
  ;; TYPE :i32 :i64 :f32 :f64 :funcref :externref, VALUE in the
  ;; representation of the interpreter (see wasm-exec.lisp)
  (type :i32) (mutable nil) (value 0))

(defstruct (js-typed-array (:include js-object) (:conc-name ta-))
  (kind :uint8)                 ; :int8 :uint8 :uint8c :int16 :uint16 :int32 :uint32
                                ; :float32 :float64 :bigint64 :biguint64
  (buffer nil)
  (offset 0)                    ; in bytes
  (length 0)                    ; in elements; NIL when it tracks the length of the buffer
  (byte-length nil)             ; in bytes; NIL when it tracks the length of the buffer
  (shift 0 :type fixnum)        ; log2 of the element size
  (simple nil))                 ; true: fixed length on a buffer that is not resizable (an
                                ; element I exists iff I < LENGTH and its bytes are in DATA)

(defstruct (js-dataview (:include js-object) (:conc-name dataview-))
  buffer (offset 0)
  (length 0))                   ; in bytes; NIL when it tracks the length of the buffer

(defstruct (js-generator (:include js-object) (:conc-name generator-))
  (state :suspended-start)      ; :suspended-start :suspended-yield :executing :completed
  (continuation nil)
  (data nil)
  (queue nil)                   ; async generators: the pending requests
  (brand nil))

(defstruct (js-iterator-object (:include js-object) (:conc-name iterobj-))
  ;; The built-in iterators (array, string, map, set, regexp string, helpers).
  (kind nil) (target nil) (index 0) (data nil) (done nil))

(defstruct (js-module-namespace (:include js-object) (:conc-name namespace-))
  module (exports nil))

(defstruct (host-object (:include js-object) (:conc-name host-object-)
                        (:constructor make-host-object-raw))
  "An object of the embedder.  DATA is whatever the embedder wants."
  (data nil)
  (class nil))

(defstruct (host-function (:include js-native))
  "A native function of the embedder that also carries a host class."
  (class nil))

;;; ---- the internal methods of exotic objects
;;;
;;; A NIL entry means the ordinary behaviour.  Keys are property keys.

(defstruct vtable
  (name nil)
  (get-own-property nil)        ; (object key) -> descriptor or NIL
  (define-own-property nil)     ; (object key descriptor throw) -> boolean
  (has-property nil)            ; (object key) -> boolean
  (get nil)                     ; (object key receiver) -> value
  (set nil)                     ; (object key value receiver) -> boolean
  (delete nil)                  ; (object key) -> boolean
  (own-keys nil)                ; (object) -> list of keys
  (get-prototype-of nil)        ; (object) -> object or :null
  (set-prototype-of nil)        ; (object proto) -> boolean
  (is-extensible nil)           ; (object) -> boolean
  (prevent-extensions nil))     ; (object) -> boolean

;;; ---- property descriptors

(defstruct (descriptor (:constructor make-descriptor
                           (&key (value '%absent) (getter '%absent) (setter '%absent)
                                 (writable '%absent) (enumerable '%absent)
                                 (configurable '%absent)))
                       (:conc-name desc-))
  value getter setter writable enumerable configurable)

(defmacro present-p (x) `(not (eq ,x '%absent)))

(defun accessor-descriptor-p (d)
  (or (present-p (desc-getter d)) (present-p (desc-setter d))))
(defun data-descriptor-p (d)
  (or (present-p (desc-value d)) (present-p (desc-writable d))))

;;; ---- realms

(defstruct (realm (:constructor %make-realm))
  (global nil)                          ; the global object
  (global-this nil)                     ; the value of `this` at the top level
  (lexicals (make-hash-table :test 'eq)) ; global let/const/class: pkey -> BINDING cell
  (intrinsics (make-hash-table :test 'eq)) ; keyword -> object
  ;; The prototypes the engine itself needs quickly.
  object-prototype function-prototype array-prototype
  error-prototype type-error-prototype range-error-prototype
  reference-error-prototype syntax-error-prototype eval-error-prototype
  uri-error-prototype aggregate-error-prototype
  string-prototype number-prototype boolean-prototype symbol-prototype
  bigint-prototype
  iterator-prototype array-iterator-prototype generator-prototype
  async-generator-prototype async-iterator-prototype
  promise-prototype promise-constructor regexp-prototype
  generator-function-prototype async-function-prototype
  async-generator-function-prototype
  ;; Root shapes.
  object-shape array-shape function-shape closure-shape closure-ctor-shape
  arguments-shape
  ;; Jobs.
  (microtasks-head nil) (microtasks-tail nil)
  (symbol-registry (make-hash-table :test 'equal))
  (template-cache nil)
  (modules (make-hash-table :test 'equal))
  (module-loader nil)                   ; (lambda (specifier referrer-name)) -> (values source name)
  (hooks nil)                           ; plist of embedder hooks
  ;; NIL, or (lambda (thunk native)): how the embedder enters this realm
  ;; when a function of it is called from another (see CALL-IN-REALM)
  (enter nil)
  (time-zone-offset-hook nil)
  (data nil))

(defmacro intrinsic (name &optional (realm '*realm*))
  `(gethash ,name (realm-intrinsics ,realm)))

;;; A binding of the global lexical environment, of a module, or one made
;;; by eval: a box.
(defstruct (binding (:constructor make-binding (value &optional mutable)))
  value
  (mutable t))

;;; ---- well-known symbols

(defmacro define-well-known-symbols (&rest names)
  `(progn
     ,@(loop for (var description) in names
             collect `(defvar ,var (make-js-symbol ,description)))
     (defvar *well-known-symbols*
       (list ,@(loop for (var description) in names
                     collect `(cons ,(subseq description 7) ,var))))))

(define-well-known-symbols
  (*symbol-iterator* "Symbol.iterator")
  (*symbol-async-iterator* "Symbol.asyncIterator")
  (*symbol-has-instance* "Symbol.hasInstance")
  (*symbol-to-primitive* "Symbol.toPrimitive")
  (*symbol-to-string-tag* "Symbol.toStringTag")
  (*symbol-species* "Symbol.species")
  (*symbol-is-concat-spreadable* "Symbol.isConcatSpreadable")
  (*symbol-unscopables* "Symbol.unscopables")
  (*symbol-match* "Symbol.match")
  (*symbol-match-all* "Symbol.matchAll")
  (*symbol-replace* "Symbol.replace")
  (*symbol-search* "Symbol.search")
  (*symbol-split* "Symbol.split"))

;;; ---- the dynamic state of execution
;;;
;;; One structure rather than several special variables: reading a special
;;; variable costs more than reading a slot.

(defconstant +max-depth-default+ 1200)

(defstruct (vm (:constructor %make-vm))
  ;; The slots that change at every call are untyped: clysm checks the type
  ;; of a typed slot at every write.
  (depth 0)                             ; the number of active calls of JavaScript functions
  (max-depth +max-depth-default+)
  (stack (make-array 8192 :initial-element nil) :type simple-vector) ; the active functions, by depth
  ;; by depth: the position (SOURCE . offset) of the statement that runs in
  ;; that call, or NIL before its first statement
  (positions (make-array 8192 :initial-element nil) :type simple-vector)
  ;; by depth: the this value of that call (for the stack trace), :undefined
  ;; when none, %CONSTRUCT for a native constructor
  (receivers (make-array 8192 :initial-element :undefined) :type simple-vector)
  (throw-value nil)                     ; the value of the last throw
  (throw-position nil)                  ; and the position where it was thrown
  (budget 536870911)                    ; steps left before the interrupt hook runs
  (exception nil)                       ; the value being thrown (see JS-THROW)
  (new-target :undefined)               ; from a construct to the entry of the function
  (proto-epoch 0)                       ; see BUMP-PROTO-EPOCH
  (coroutine nil)                       ; the running generator or async function
  (multi-realm nil)                     ; more than one realm has been made
  (realm-count 0)
  (interrupt-hook nil))                 ; called when the budget runs out

(defvar *vm* (%make-vm))

(define-symbol-macro *depth* (vm-depth *vm*))
(define-symbol-macro *max-depth* (vm-max-depth *vm*))
(define-symbol-macro *call-stack* (vm-stack *vm*))
(define-symbol-macro *positions* (vm-positions *vm*))
(define-symbol-macro *receivers* (vm-receivers *vm*))
(define-symbol-macro *budget* (vm-budget *vm*))
(define-symbol-macro *exception* (vm-exception *vm*))
(define-symbol-macro *new-target* (vm-new-target *vm*))
(define-symbol-macro *interrupt-hook* (vm-interrupt-hook *vm*))
