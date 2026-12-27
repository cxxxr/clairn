;;;; The embedding API of the JavaScript engine.
;;;;
;;;; Everything an embedder (the browser) needs is exported from CLAIRN/JS
;;;; here.  A short tour:
;;;;
;;;;   (defvar *realm* (js:make-realm))            ; a global object with all built-ins
;;;;   (js:with-realm (*realm*)                    ; JavaScript runs only inside WITH-REALM
;;;;     (js:evaluate "1 + 2")                     ; => 3
;;;;     (js:run-jobs))                            ; the microtask checkpoint
;;;;
;;;; (JS is not a nickname of the package; the examples abbreviate.)
;;;;
;;;; VALUES.  undefined is :UNDEFINED, null is :NULL, true is T, false is NIL.
;;;; Numbers are double-floats or integers below 2^29 in magnitude; give the
;;;; engine any Lisp real with (js:js-number x).  Strings are Lisp strings of
;;;; UTF-16 code units (a character outside the BMP is two characters) and
;;;; possibly ropes: convert with (js:js-string lisp-string) and
;;;; (js:lisp-string value), which also flattens ropes.  Objects are opaque
;;;; structures (js:js-object-p).
;;;;
;;;; RUNNING CODE.
;;;;   (evaluate source &key name)        run a script; returns its completion value
;;;;   (evaluate-module source &key name) run a module; returns its namespace object
;;;;                                      and, when it awaits at top level, a promise
;;;;   (run-jobs)                         run the queued microtasks (promise jobs)
;;;;   (setf (module-loader realm) fn)    fn: (lambda (specifier referrer-name))
;;;;                                      -> source (Lisp string), resolved name
;;;;   SOURCE is a Lisp string, of code points or of UTF-16 code units.
;;;;
;;;; EXCEPTIONS.  A JavaScript exception that leaves WITH-REALM is signalled
;;;; as the Lisp condition JS-CONDITION (JS-CONDITION-VALUE: the thrown value;
;;;; JS-CONDITION-MESSAGE: "TypeError: x is not a function"; JS-CONDITION-STACK:
;;;; the stack trace text).  Inside native code, throw with
;;;; (throw-js-error :type-error "message ~A" arg) or (throw-js-value value),
;;;; and catch with (catching-js-exceptions (form) (lambda (value) ...)).
;;;;
;;;; CALLING.  (call-function f this &rest args)   (invoke-method object "name" &rest args)
;;;;           (construct f &rest args)            (callable-p value)
;;;;
;;;; PROPERTIES.  A property name is a Lisp string, a non-negative integer or
;;;; a JS-SYMBOL.
;;;;   (property object name)  (setf (property object name) value)
;;;;   (has-property-p object name)  (delete-property object name)
;;;;   (own-property-names object)   (define-property object name value &key ...)
;;;;   (make-js-object &optional prototype)  (object-prototype object) (setf-able)
;;;;   (global-object realm)
;;;;
;;;; ARRAYS.  (make-js-array sequence)  (js-array-to-list a)  (js-array-to-vector a)
;;;;
;;;; NATIVE FUNCTIONS.
;;;;   (make-function name arity (lambda (this args) ...))   ARGS: a simple vector
;;;;   For the hot ones, the allocation-free form of the engine itself:
;;;;   (make-native-function name arity (native (this a b) ...))  — see function.lisp.
;;;;   (define-method object name arity function)       function as for MAKE-FUNCTION
;;;;   (define-accessor object name getter &optional setter)
;;;;        getter: (lambda (this)), setter: (lambda (this value))
;;;;
;;;; HOST OBJECTS (the wrappers of DOM nodes and the like).
;;;;   (define-host-class realm name &key parent constructor get set has delete
;;;;                                       own-keys override get-prototype-of
;;;;                                       set-prototype-of prevent-extensions)  -> HOST-CLASS
;;;;        Makes the constructor function NAME (a global is not defined:
;;;;        do (setf (property (global-object realm) name) (host-class-constructor c)))
;;;;        and its prototype object, which inherits from the prototype of
;;;;        PARENT (a HOST-CLASS) or from Object.prototype.
;;;;        CONSTRUCTOR: (lambda (new-target args)) -> object, called by `new`
;;;;        (LENGTH: the length of the constructor function, 0 by default);
;;;;        without it `new Name` throws "Illegal constructor".
;;;;        The hooks make the instances exotic; all are optional.  KEY is a
;;;;        string (UTF-16) or a non-negative integer; symbols never reach them:
;;;;          GET      (lambda (object key)) -> value, or :ABSENT
;;;;          SET      (lambda (object key value)) -> true when handled
;;;;          HAS      (lambda (object key)) -> boolean
;;;;          DELETE   (lambda (object key)) -> boolean, or :ABSENT
;;;;          OWN-KEYS (lambda (object)) -> list of keys, listed before the others
;;;;          GET-PROTOTYPE-OF (lambda (object)) -> an object or :NULL, or NIL for
;;;;                   the ordinary prototype: [[GetPrototypeOf]] (also ends the
;;;;                   check for cycles of Object.setPrototypeOf, as a Proxy)
;;;;          SET-PROTOTYPE-OF (lambda (object prototype)) -> boolean: [[SetPrototypeOf]]
;;;;                   (PROTOTYPE an object or :NULL; false makes
;;;;                   Object.setPrototypeOf throw)
;;;;          PREVENT-EXTENSIONS (lambda (object)) -> boolean: [[PreventExtensions]]
;;;;        For an integer KEY the hooks come first.  For a string KEY the
;;;;        ordinary properties (own and inherited) come first and the hooks
;;;;        serve the names that are not otherwise defined (the named
;;;;        properties of WebIDL); with OVERRIDE true the hooks come first.
;;;;   (make-host-object class data)   an instance; (host-object-data o) is DATA.
;;;;        The embedder keeps the association data -> wrapper itself.
;;;;   (host-class-prototype class) (host-class-constructor class)
;;;;   (host-object-p x) (host-object-class o) (host-instance-p object class)
;;;;
;;;; THE GLOBAL OBJECT is an ordinary object: define properties and accessors
;;;; on it, and set its prototype to that of a host class if wanted.  For
;;;; names that are not defined (named access on window):
;;;;   (setf (realm-hook realm :global-missing) (lambda (name) ...)) -> value or :ABSENT
;;;; Other hooks: :promise-rejection (lambda (promise operation)), with
;;;; OPERATION :reject or :handle; :uncaught-exception (lambda (value)) for
;;;; errors of microtasks; :import-meta (lambda (meta-object module-name));
;;;; :dynamic-import (lambda ()) -> false when import() rejects (with a
;;;; TypeError) in the realm, as in a service worker;
;;;; :queue-module-task (lambda (specifier referrer-name thunk)): calls THUNK,
;;;; which loads and evaluates the module of an import() and settles its
;;;; promise, in a later task (without the hook, at once); it may throw when
;;;; SPECIFIER cannot be resolved;
;;;; :structured-clone (lambda (object)) -> the copy that structuredClone
;;;; makes of OBJECT, a serializable platform object of the embedder, or NIL
;;;; for an ordinary object (asked only when the prototype is not
;;;; Object.prototype).
;;;;
;;;; RUNAWAY SCRIPTS.  (setf (step-budget) n) allows N steps (calls and loop
;;;; iterations); when they are used up, the function set with
;;;; (setf (interrupt-hook) fn) is called without arguments (the budget is
;;;; reset first): it may return to let the script go on, or leave with a
;;;; non-local exit, e.g. (throw-js-error :error "Script terminated").
;;;; Recursion deeper than (max-call-depth) (setf-able) throws a RangeError.
;;;;
;;;; BINARY DATA.  (make-array-buffer octets) (make-uint8-array octets)
;;;; (buffer-source-bytes value) -> the octets of an ArrayBuffer or a view;
;;;; (structured-clone value); see builtins-typedarray.lisp.  Bind
;;;; *STRUCTURED-CLONE-FOR-STORAGE* to T around a clone that is kept beyond the
;;;; agent cluster (history.pushState's state): a WebAssembly.Module then throws.
;;;;
;;;; TIME.  (setf (time-zone-hook realm) fn): see builtins-date.lisp.
;;;; CONSOLE.  The default console prints; bind or set *CONSOLE-OUTPUT* to a
;;;; (lambda (level text)), or replace the global `console`.

(defpackage :clairn/js/api
  (:use :cl :clairn/util)
  (:import-from :clairn/js/unicode #:lisp-string-to-utf16 #:utf16-to-lisp-string)
  (:import-from :clairn/js/numconv #:integer-to-double)
  (:import-from :clairn/js/types #:*realm* #:*symbol-to-string-tag* #:*vm* #:+attr-accessor+
                #:+attr-configurable+ #:+attr-default+ #:+attr-enumerable+ #:+attr-writable+
                #:+no-slots+ #:accessor-setter #:host-object-class #:host-object-data
                #:host-object-p #:js-number #:js-object-p #:js-promise-p #:js-string #:js-symbol
                #:js-symbol-p #:key #:make-descriptor #:make-host-object-raw #:make-js-symbol
                #:make-vtable #:obj-shape #:pkey-name #:pkey-p #:realm #:realm-function-prototype
                #:realm-global #:realm-hooks #:realm-module-loader #:realm-object-prototype
                #:realm-time-zone-offset-hook #:shape #:shape-proto #:smi-p #:source #:vm
                #:vm-budget #:vm-coroutine #:vm-depth #:vm-exception #:vm-interrupt-hook
                #:vm-max-depth #:vm-new-target #:vm-positions #:vm-receivers #:vm-stack
                #:vm-throw-position #:vm-throw-value #:vtable)
  (:import-from :clairn/js/shapes #:make-array-from-list #:make-array-from-vector #:make-object
                #:put #:put-accessor #:root-shape)
  (:import-from :clairn/js/objects #:call-getter #:call1 #:define-data-property #:descriptor-from
                #:js-delete #:js-get #:js-get-prototype-of #:js-has-property #:js-own-keys #:js-set
                #:js-set-prototype-of #:js-throw #:js-try #:key-to-value #:ordinary-delete
                #:ordinary-own #:ordinary-own-keys #:ordinary-store #:set-on-receiver)
  (:import-from :clairn/js/convert #:get-value #:js-typeof #:put-value #:string-to-key #:to-number
                #:to-object #:to-property-key #:to-string #:truthy)
  (:import-from :clairn/js/function #:apply-vector #:collect-args #:construct-vector
                #:make-js-error-of #:make-native-constructor #:make-native-function
                #:throw-stack-overflow #:throw-type-error)
  (:import-from :clairn/js/iteration #:array-to-vector)
  (:import-from :clairn/js/promise #:run-microtasks)
  (:import-from :clairn/js/eval #:run-script)
  (:import-from :clairn/js/module #:module-namespace-object #:run-module)
  (:import-from :clairn/js/builtins-regexp #:*rx-state*)
  (:import-from :clairn/js/builtins-json #:*json-shape-cache*)
  (:import-from :clairn/js/builtins-intl #:*intl-date-format-cache* #:*intl-number-format-cache*)
  (:export #:call-function #:catching-js-exceptions #:construct #:define-accessor
           #:define-host-class #:define-method #:define-property #:delete-property #:evaluate
           #:evaluate-module #:forget-finished-calls #:global-object #:has-property-p #:host-class
           #:host-class-constructor #:host-class-prototype #:host-instance-p #:interrupt-hook
           #:invoke-method #:js-array-to-list #:js-array-to-vector #:js-number #:js-string
           #:js-symbol #:lisp-string #:make-function #:make-host-object #:make-js-array
           #:make-js-object #:max-call-depth #:module-loader #:object-prototype
           #:own-property-names #:property #:realm-hook #:run-jobs #:step-budget #:throw-js-error
           #:throw-js-value #:time-zone-hook #:type-of-value #:value-to-boolean #:value-to-number
           #:value-to-object #:value-to-string))
(in-package :clairn/js/api)

;;; ---- values

(defun js-string (string)
  "The JavaScript string of the Lisp string STRING."
  (let ((s (lisp-string-to-utf16 string)))
    (if (simple-string-p s) s (coerce s 'simple-string))))

(defun lisp-string (value)
  "The Lisp string (of code points) of the JavaScript string VALUE; any
other value is converted with ToString."
  (utf16-to-lisp-string (to-string value)))

(defun js-number (x)
  "The JavaScript number of the Lisp real X."
  (cond ((smi-p x) x)
        ((integerp x) (integer-to-double x))
        ((typep x 'double-float) x)
        (t (float x 1d0))))

(defun value-to-string (value) (to-string value))
(defun value-to-number (value) (to-number value))
(defun value-to-boolean (value) (truthy value))
(defun value-to-object (value) (to-object value))
(defun type-of-value (value)
  "The typeof of VALUE, as a keyword: :undefined :object :boolean :number
:string :symbol :bigint :function."
  (intern (string-upcase (js-typeof value)) :keyword))

(defun js-symbol (&optional description)
  "A new JavaScript symbol."
  (make-js-symbol (if description (js-string description) :undefined)))

;;; ---- running code

(defun source-string (source)
  (js-string source))

(defun evaluate (source &key (name "script") (line 1) (column 1))
  "Run the script SOURCE in the current realm; its completion value.
LINE and COLUMN: where SOURCE starts in its file (for the positions of
exceptions and stack traces)."
  (run-script (source-string source) :name name :realm *realm* :line line :column column))

(defun evaluate-module (source &key (name "module") (line 1) (column 1))
  "Run the module SOURCE in the current realm.  Two values: its namespace
object, and a promise when its evaluation is still pending, else NIL.
LINE and COLUMN: as for EVALUATE."
  (multiple-value-bind (m result) (run-module (source-string source) :name name :realm *realm*
                                                                     :line line :column column)
    (values (module-namespace-object m) (if (js-promise-p result) result nil))))

(defun run-jobs (&optional (realm *realm*))
  "The microtask checkpoint: run the promise jobs until none is left."
  (run-microtasks realm))

(defun module-loader (realm) (realm-module-loader realm))
(defun (setf module-loader) (function realm) (setf (realm-module-loader realm) function))

(defun global-object (&optional (realm *realm*)) (realm-global realm))

(defun realm-hook (realm name) (getf (realm-hooks realm) name))
(defun (setf realm-hook) (function realm name)
  (setf (getf (realm-hooks realm) name) function))

(defun time-zone-hook (realm) (realm-time-zone-offset-hook realm))
(defun (setf time-zone-hook) (function realm)
  (setf (realm-time-zone-offset-hook realm) function))

;;; ---- exceptions

(defun throw-js-error (type control &rest args)
  "Throw a new error object.  TYPE: :error :type-error :range-error
:reference-error :syntax-error :eval-error :uri-error."
  (js-throw (make-js-error-of type (js-string (apply #'format nil control args)))))

(defun throw-js-value (value) (js-throw value))

(defmacro catching-js-exceptions ((form) handler)
  "The value of FORM; when FORM throws a JavaScript exception, the value
of the function HANDLER called with the thrown value."
  (let ((e (gensym)))
    `(js-try ,form (,e) (funcall ,handler ,e))))

;;; ---- properties

(defun api-key (name)
  (cond ((integerp name) name)
        ((stringp name) (string-to-key (js-string name)))
        ((js-symbol-p name) name)
        ((pkey-p name) name)
        (t (to-property-key name))))

(defun property (object name)
  "The value of the property NAME of OBJECT (any value but undefined and null)."
  (get-value object (api-key name)))

(defun (setf property) (value object name)
  (put-value object (api-key name) value t)
  value)

(defun has-property-p (object name)
  (and (js-object-p object) (js-has-property object (api-key name)) t))

(defun delete-property (object name)
  (js-delete object (api-key name)))

(defun own-property-names (object)
  "The own string-keyed property names of OBJECT, as Lisp strings."
  (loop for k in (js-own-keys object)
        unless (js-symbol-p k) collect (utf16-to-lisp-string (key-to-value k))))

(defun define-property (object name value &key (writable t) (enumerable nil) (configurable t))
  "Define the data property NAME of OBJECT."
  (define-data-property object (api-key name) value
    (logior (if writable +attr-writable+ 0) (if enumerable +attr-enumerable+ 0)
            (if configurable +attr-configurable+ 0))
    t)
  value)

(defun make-js-object (&optional (prototype (realm-object-prototype *realm*)))
  (make-object prototype))

(defun object-prototype (object) (js-get-prototype-of object))
(defun (setf object-prototype) (prototype object)
  (unless (js-set-prototype-of object prototype)
    (throw-type-error "Cannot set the prototype"))
  prototype)

;;; ---- arrays

(defun make-js-array (sequence)
  "A new Array with the elements of the Lisp list or vector SEQUENCE."
  (if (listp sequence)
      (make-array-from-list sequence)
      (make-array-from-vector (coerce sequence 'simple-vector))))

(defun js-array-to-vector (array)
  "The elements of the Array (or array-like object) ARRAY as a fresh simple vector."
  (array-to-vector array))

(defun js-array-to-list (array)
  (coerce (array-to-vector array) 'list))

;;; ---- calling

(defun call-function (function this &rest args)
  "Call FUNCTION with THIS and ARGS."
  (apply-vector function this (coerce args 'simple-vector)))

(defun invoke-method (object name &rest args)
  "Call the method NAME of OBJECT with ARGS."
  (apply-vector (get-value object (api-key name)) object (coerce args 'simple-vector)))

(defun construct (constructor &rest args)
  "new CONSTRUCTOR(ARGS...)"
  (construct-vector constructor (coerce args 'simple-vector)))

;;; ---- native functions

(defun make-function (name arity function)
  "A function object that calls FUNCTION with the this value and a simple
vector of the arguments."
  (make-native-function (js-string name) arity
                        (lambda (fn this argc a0 a1 a2 a3 rest)
                          (declare (ignore fn))
                          (funcall function this (collect-args argc a0 a1 a2 a3 rest)))
                        :frame nil))

(defun define-method (object name arity function)
  "Define the method NAME of OBJECT; FUNCTION as for MAKE-FUNCTION."
  (let ((f (make-function name arity function)))
    (put object (api-key name) f)
    f))

(defun define-accessor (object name getter &optional setter)
  "Define the accessor property NAME of OBJECT.  GETTER: (lambda (this));
SETTER: (lambda (this value)) or NIL."
  (let ((name (js-string name)))
    (put-accessor object (api-key name)
                  (and getter
                       (make-native-function (concatenate 'string "get " name) 0
                                             (lambda (fn this argc a0 a1 a2 a3 rest)
                                               (declare (ignore fn argc a0 a1 a2 a3 rest))
                                               (funcall getter this))
                                             :frame nil))
                  (and setter
                       (make-native-function (concatenate 'string "set " name) 1
                                             (lambda (fn this argc a0 a1 a2 a3 rest)
                                               (declare (ignore fn argc a1 a2 a3 rest))
                                               (funcall setter this a0)
                                               :undefined)
                                             :frame nil))
                  (logior +attr-configurable+ +attr-enumerable+))))

;;; ---- host objects

(defstruct (host-class (:constructor %make-host-class))
  name prototype constructor parent vtable
  get set has delete own-keys override get-prototype-of set-prototype-of prevent-extensions)

(defun host-key (key)
  "The key given to the hooks: an integer, or a string for a string key; NIL for a symbol."
  (cond ((integerp key) key)
        ((js-symbol-p key) nil)
        (t (pkey-name key))))

(defun host-lookup (object key)
  "The value the GET hook of the class of OBJECT gives for KEY, or :ABSENT."
  (let* ((class (host-object-class object))
         (get (host-class-get class))
         (k (host-key key)))
    (if (and get k)
        (funcall get object k)
        :absent)))

(defvar *prototype-hops* 0
  "How many host objects deep a lookup has gone to their prototypes.")

(defmacro via-prototype (form)
  "FORM, a lookup that a host object passes on to its prototype.  An exotic
[[GetPrototypeOf]] lets the prototypes make a cycle (Location.prototype
whose prototype is location): a lookup around it ends as the recursion of
the spec does, with a stack overflow, not in an endless loop."
  `(let ((*prototype-hops* (1+ *prototype-hops*)))
     (when (> *prototype-hops* 1000) (throw-stack-overflow))
     ,form))

(defun make-host-vtable (class)
  (flet ((hooks-first-p (key)
           (or (integerp key) (host-class-override class))))
    (make-vtable
     :name (host-class-name class)
     :get-own-property
     (lambda (object key)
       (flet ((ordinary ()
                (multiple-value-bind (value attrs) (ordinary-own object key)
                  (and attrs (descriptor-from value attrs))))
              (hooked ()
                (let ((v (host-lookup object key)))
                  (if (eq v :absent)
                      nil
                      (make-descriptor :value v :writable t :enumerable t :configurable t)))))
         (if (hooks-first-p key)
             (or (hooked) (ordinary))
             (or (ordinary)
                 ;; a named property is not seen when the prototype chain has the name
                 (let ((proto (shape-proto (obj-shape object))))
                   (if (and (js-object-p proto) (js-has-property proto key))
                       nil
                       (hooked)))))))
     :get
     (lambda (object key receiver)
       (block get
         (when (hooks-first-p key)
           (let ((v (host-lookup object key)))
             (unless (eq v :absent) (return-from get v))))
         (multiple-value-bind (value attrs) (ordinary-own object key)
           (when attrs
             (return-from get
               (if (logtest attrs +attr-accessor+) (call-getter value receiver) value))))
         (let ((proto (shape-proto (obj-shape object))))
           (when (and (js-object-p proto) (via-prototype (js-has-property proto key)))
             (return-from get (via-prototype (js-get proto key receiver)))))
         (unless (hooks-first-p key)
           (let ((v (host-lookup object key)))
             (unless (eq v :absent) (return-from get v))))
         :undefined))
     :set
     (lambda (object key value receiver)
       (block set
         (let ((set (host-class-set class))
               (k (host-key key)))
           (when (and set k (eq receiver object)
                      (or (hooks-first-p key)
                          (not (or (nth-value 1 (ordinary-own object key))
                                   (let ((proto (shape-proto (obj-shape object))))
                                     (and (js-object-p proto) (js-has-property proto key)))))))
             (when (funcall set object k value)
               (return-from set t))))
         ;; the ordinary [[Set]]
         (multiple-value-bind (cur attrs) (ordinary-own object key)
           (cond ((null attrs)
                  (let ((proto (shape-proto (obj-shape object))))
                    (if (eq proto :null)
                        (host-set-own receiver object key value)
                        (if (js-has-property proto key)
                            (js-set proto key value receiver)
                            (host-set-own receiver object key value)))))
                 ((logtest attrs +attr-accessor+)
                  (let ((setter (accessor-setter cur)))
                    (if (eq setter :undefined)
                        nil
                        (progn (call1 setter receiver value) t))))
                 ((not (logtest attrs +attr-writable+)) nil)
                 (t (host-set-own receiver object key value))))))
     :has-property
     (lambda (object key)
       (or (and (nth-value 1 (ordinary-own object key)) t)
           (let ((has (host-class-has class))
                 (k (host-key key)))
             (cond ((null k) nil)
                   (has (and (funcall has object k) t))
                   (t (not (eq (host-lookup object key) :absent)))))
           (let ((proto (shape-proto (obj-shape object))))
             (and (js-object-p proto) (via-prototype (js-has-property proto key))))))
     :delete
     (lambda (object key)
       (let* ((delete (host-class-delete class))
              (k (host-key key))
              (r (if (and delete k) (funcall delete object k) :absent)))
         (if (eq r :absent)
             (ordinary-delete object key)
             (and r t))))
     :get-prototype-of
     (let ((hook (host-class-get-prototype-of class)))
       (and hook
            (lambda (object)
              (or (funcall hook object) (shape-proto (obj-shape object))))))
     ;; (NIL: the ordinary ones)
     :set-prototype-of (host-class-set-prototype-of class)
     :prevent-extensions (host-class-prevent-extensions class)
     :own-keys
     (lambda (object)
       (let* ((own-keys (host-class-own-keys class))
              (hooked (and own-keys
                           (mapcar (lambda (k) (if (integerp k) k (string-to-key (js-string k))))
                                   (funcall own-keys object))))
              (ordinary (ordinary-own-keys object)))
         (append (remove-if-not #'integerp hooked)
                 (remove-if-not #'integerp ordinary)
                 (remove-if #'integerp hooked)
                 (remove-if (lambda (k) (or (integerp k) (member k hooked))) ordinary)))))))

(defun host-set-own (receiver object key value)
  (if (eq receiver object)
      (progn (ordinary-store object key value +attr-default+) t)
      (set-on-receiver receiver key value)))

(defun define-host-class (realm name &key parent constructor get set has delete own-keys override
                                          get-prototype-of set-prototype-of prevent-extensions
                                          (length 0))
  "Define a class of host objects; see the head of this file."
  (let* ((*realm* realm)
         (name (js-string name))
         (proto (make-object (if parent
                                 (host-class-prototype parent)
                                 (realm-object-prototype realm))))
         (class (%make-host-class :name name :prototype proto :parent parent
                                  :get get :set set :has has :delete delete
                                  :own-keys own-keys :override override
                                  :get-prototype-of get-prototype-of
                                  :set-prototype-of set-prototype-of
                                  :prevent-extensions prevent-extensions))
         (ctor (make-native-constructor
                name length
                (lambda (fn new-target argc a0 a1 a2 a3 rest)
                  (declare (ignore fn))
                  (cond ((eq new-target :undefined)
                         (throw-type-error "Failed to construct '~A': Please use the 'new' operator" name))
                        (constructor
                         (funcall constructor new-target (collect-args argc a0 a1 a2 a3 rest)))
                        (t (throw-type-error "Illegal constructor"))))
                proto
                :proto (if parent
                           (host-class-constructor parent)
                           (realm-function-prototype realm)))))
    (put proto *symbol-to-string-tag* name +attr-configurable+)
    (setf (host-class-constructor class) ctor)
    (when (or get set has delete own-keys get-prototype-of set-prototype-of prevent-extensions)
      (setf (host-class-vtable class) (make-host-vtable class)))
    class))

(defun make-host-object (class data &optional (prototype (host-class-prototype class)))
  "A new instance of the host CLASS carrying DATA."
  (let ((o (make-host-object-struct class data prototype)))
    o))

(defun make-host-object-struct (class data prototype)
  (let ((o (%make-host-object (root-shape prototype (host-class-vtable class)))))
    (setf (host-object-data o) data
          (host-object-class o) class)
    o))

(defun %make-host-object (shape)
  (let ((o (make-host-object-raw :shape shape :slots +no-slots+)))
    o))

(defun host-instance-p (object class)
  "True when OBJECT is a host object of CLASS or of a class derived from it."
  (and (host-object-p object)
       (loop for c = (host-object-class object) then (host-class-parent c)
             while (host-class-p c)
             do (when (eq c class) (return t)))))

;;; ---- limits

(defun step-budget () (vm-budget *vm*))
(defun (setf step-budget) (n) (setf (vm-budget *vm*) n))
(defun interrupt-hook () (vm-interrupt-hook *vm*))
(defun (setf interrupt-hook) (function) (setf (vm-interrupt-hook *vm*) function))
(defun max-call-depth () (vm-max-depth *vm*))
(defun (setf max-call-depth) (n)
  (setf (vm-max-depth *vm*) (min n (- (length (vm-stack *vm*)) 16))))

(defun forget-finished-calls ()
  "Drop what the engine still refers to of calls that have returned (the
functions on the unused part of the call stack, a pending exception value):
they would keep a realm alive that the embedder has let go of."
  (let ((vm *vm*))
    (fill (vm-stack vm) nil :start (min (max 0 (vm-depth vm)) (length (vm-stack vm))))
    (fill (vm-receivers vm) :undefined
          :start (min (max 0 (vm-depth vm)) (length (vm-receivers vm))))
    ;; (the position of the running call stays: it is the current one; at
    ;; depth 0 no call runs)
    (let ((d (vm-depth vm)))
      (fill (vm-positions vm) nil
            :start (min (if (> d 0) (1+ d) 0) (length (vm-positions vm)))))
    (when (zerop (vm-depth vm))
      (setf (vm-throw-value vm) nil
            (vm-throw-position vm) nil)
      (setf (vm-exception vm) nil
            (vm-new-target vm) :undefined
            (vm-coroutine vm) nil))
    ;; one-entry caches whose keys name a realm
    (setf *intl-date-format-cache* nil
          *intl-number-format-cache* nil
          *rx-state* nil)
    (fill *json-shape-cache* nil)
    nil))
