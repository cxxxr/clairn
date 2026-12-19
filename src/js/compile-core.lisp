;;;; The compiler, part 1: the context, variables, the entries of functions.
;;;;
;;;; The compiler turns the analyzed tree into Lisp closures.  An expression
;;;; becomes (lambda (env) ...) returning its value; a statement becomes
;;;; (lambda (env) ...) returning its completion: NIL when it completed
;;;; normally, or
;;;;     %BREAK %CONTINUE          an unlabelled break / continue
;;;;     a LABEL structure         break to that label
;;;;     (:continue . LABEL)       continue that label (the cons is unique per label)
;;;;     %RETURN                   return; the value is in the return cell of the function
;;;; ENV is the current environment: a simple vector whose element 0 is the
;;;; enclosing environment.

(defpackage :clairn/js/compile-core
  (:use :cl :clairn/util)
  (:import-from :clairn/platform #:compile-native #:compile-native-later)
  (:import-from :clairn/js/types #:%absent #:*realm* #:*symbol-iterator* #:*symbol-unscopables*
                #:*vm* #:+attr-accessor+ #:+attr-hidden+ #:+attr-writable+ #:arguments-env
                #:arguments-map #:binding #:binding-mutable #:binding-value #:clo-env #:code
                #:code-async #:code-data #:code-generator #:code-kind #:code-name #:code-node
                #:code-scope #:code-source #:code-strict #:code-uses-new-target #:intrinsic
                #:js-object-p #:key #:make-accessor #:make-js-arguments #:obj-elements #:obj-shape
                #:obj-slots #:pkey-name #:pkey-p #:realm #:realm-global #:realm-global-this
                #:realm-hooks #:realm-lexicals #:realm-object-prototype #:shape #:shape-dict
                #:shape-keys #:shape-vtable #:source #:source-realm #:vm #:vm-depth #:vm-max-depth
                #:vm-multi-realm #:vm-new-target #:vm-positions #:vm-receivers #:vm-stack)
  (:import-from :clairn/js/shapes #:info-index #:make-array-from-vector #:make-array-object
                #:root-shape #:shape-extend #:shape-lookup)
  (:import-from :clairn/js/objects #:js-get #:js-has-property #:js-set #:mark-position-if)
  (:import-from :clairn/js/convert #:put-value #:to-object #:truthy)
  (:import-from :clairn/js/function #:collect-args #:compile-code-entry #:make-closure
                #:throw-reference-error #:throw-stack-overflow #:throw-type-error)
  (:import-from :clairn/js/exotics #:*arguments-vtable*)
  (:import-from :clairn/js/realm #:call-in-realm)
  (:import-from :clairn/js/scope #:function-node-code #:id-check #:id-dynamics #:id-var #:name-key
                #:scope #:scope-body-copies #:scope-body-scope #:scope-depth #:scope-dynamic-slot
                #:scope-env-scope #:scope-find #:scope-fname #:scope-function #:scope-functions
                #:scope-has-env #:scope-kind #:scope-param-count #:scope-parent #:scope-size
                #:scope-tdz-slots #:special-var #:var #:var-depth #:var-index #:var-kind
                #:var-name)
  (:export #:%make-ctx #:%return #:%tdz #:*cscope* #:*ctx* #:*labels* #:*pending-labels*
           #:*set-position* #:anonymous-function-definition-p #:compile-block
           #:compile-function-expression #:compile-global-set #:compile-id-get
           #:compile-id-get-with-this #:compile-id-reference #:compile-id-set #:compile-named-expr
           #:compile-special-get #:compile-statements #:compile-var-get #:compile-var-set
           #:ctx-code #:ctx-completion #:ctx-realm #:ctx-ret #:ctx-source #:depth-lambda
           #:do-dynamic-steps #:dynamic-steps #:e #:env #:env-up #:label #:label-continue-marker
           #:make-label #:obj #:outermost-scope #:scope-entry-actions #:sequence-closure #:strict-p
           #:throw-not-defined #:throw-tdz #:with-compile-scope)
  ;; Forward declarations: this file calls these first; their definitions are in compile-expr.lisp,
  ;; compile-pattern.lisp, compile-stmt.lisp, compile-class.lisp, compile-resumable.lisp,
  ;; module.lisp (which import them from here).
  (:export #:*hot-call-threshold* #:hot-body-form #:compile-binding-pattern #:compile-class #:compile-expr #:compile-resumable-entry
           #:compile-stmt #:node-position #:resolve-import-var #:statement-position))
(in-package :clairn/js/compile-core)

(defstruct (ctx (:constructor %make-ctx))
  code                  ; the CODE being compiled (NIL for a script)
  fscope                ; its function-like scope
  strict
  realm
  ret                   ; the return cell: a cons whose car receives the value of `return`
  (completion nil)      ; scripts and evals: a cons whose car is the completion value
  (resumable nil)       ; a generator or async function
  (source nil))

(defvar *ctx* nil)
(defvar *cscope* nil "The scope of the code being compiled.")

(defstruct (label (:constructor make-label (name)))
  name
  (continue-marker nil))

(defvar *labels* nil "The labels around the statement being compiled: alist name -> LABEL.")
(defvar *pending-labels* nil "The labels directly on the statement being compiled.")

(defmacro strict-p () `(ctx-strict *ctx*))

;;; ---- environments

(declaim (inline env-up))
(defun env-up (env depth)
  (declare (fixnum depth))
  (loop repeat depth do (setf env (svref env 0)))
  env)

(defmacro depth-lambda ((depth env-var) &body body)
  "A (lambda (env) ...) whose BODY sees ENV-VAR bound to the environment
DEPTH levels up, specialized for the small depths."
  `(case ,depth
     (0 (lambda (env) (let ((,env-var env)) ,@body)))
     (1 (lambda (env) (let ((,env-var (svref env 0))) ,@body)))
     (2 (lambda (env) (let ((,env-var (svref (svref env 0) 0))) ,@body)))
     (t (let ((%depth ,depth))
          (lambda (env) (let ((,env-var (env-up env %depth))) ,@body))))))

(defmacro depth-lambda2 ((depth env-var arg) &body body)
  "Like DEPTH-LAMBDA for a (lambda (env ARG) ...)."
  `(case ,depth
     (0 (lambda (env ,arg) (let ((,env-var env)) ,@body)))
     (1 (lambda (env ,arg) (let ((,env-var (svref env 0))) ,@body)))
     (t (let ((%depth ,depth))
          (lambda (env ,arg) (let ((,env-var (env-up env %depth))) ,@body))))))

(defun throw-tdz (name)
  (throw-reference-error "Cannot access '~A' before initialization"
                         (if (pkey-p name) (pkey-name name) name)))

(defun throw-not-defined (key)
  (throw-reference-error "~A is not defined" (pkey-name key)))

(defvar *set-position* nil
  "While compiling an assignment to an identifier: the position V8 reports
for an assignment to a constant (the operator, or the identifier).")

(defun throw-const-assign (name &optional position)
  (declare (ignore name))
  (mark-position-if position)
  (throw-type-error "Assignment to constant variable."))

;;; ---- global variables

(defstruct (global-site (:constructor make-global-site (key realm)))
  key realm
  (cell nil)            ; the BINDING of a global lexical, once found
  (shape nil)           ; the shape of the global object when the property was found
  (index 0 :type fixnum)
  (writable nil)        ; and it is a writable data property
  (position nil))       ; where the reference is (for a ReferenceError), or
                        ; for an assignment, see *SET-POSITION*

(defun global-site-lookup (site)
  "Find where the global variable of SITE is.  Returns :cell, :property or NIL."
  (let* ((realm (global-site-realm site))
         (key (global-site-key site))
         (cell (gethash key (realm-lexicals realm))))
    (cond (cell (setf (global-site-cell site) cell) :cell)
          (t
           (let* ((global (realm-global realm))
                  (shape (obj-shape global)))
             (cond ((and (null (shape-vtable shape)) (shape-dict shape))
                    (let ((info (shape-lookup shape key)))
                      (cond ((and (>= info 0) (not (logtest info +attr-accessor+)))
                             (setf (global-site-shape site) shape
                                   (global-site-index site) (info-index info)
                                   (global-site-writable site)
                                   (logtest info +attr-writable+))
                             :property)
                            ((js-has-property global key) :slow)
                            (t nil))))
                   ((js-has-property global key) :slow)
                   (t nil)))))))

(defun global-missing (site)
  "The value of a global variable that does not exist, from the embedder, or %ABSENT."
  (let ((hook (getf (realm-hooks (global-site-realm site)) :global-missing)))
    (if hook
        (let ((v (funcall hook (pkey-name (global-site-key site)))))
          (if (eq v :absent) '%absent v))
        '%absent)))

(defun global-get-slow (site typeof)
  (let ((where (global-site-lookup site)))
    (case where
      (:cell (let ((v (binding-value (global-site-cell site))))
               (if (eq v '%tdz) (throw-tdz (global-site-key site)) v)))
      ((:property :slow)
       (let ((global (realm-global (global-site-realm site))))
         (js-get global (global-site-key site) global)))
      (t (let ((v (global-missing site)))
           (cond ((not (eq v '%absent)) v)
                 (typeof :undefined)
                 (t (mark-position-if (global-site-position site))
                    (throw-not-defined (global-site-key site)))))))))

(defun compile-global-get (key &optional typeof position)
  (let* ((realm (ctx-realm *ctx*))
         (site (make-global-site key realm))
         (global (realm-global realm)))
    (setf (global-site-position site) position)
    (lambda (env)
      (declare (ignore env))
      (let ((cell (global-site-cell site)))
        (if cell
            (let ((v (binding-value cell)))
              (if (eq v '%tdz) (throw-tdz key) v))
            (let ((shape (obj-shape global)))
              (if (and (eq shape (global-site-shape site))
                       (eq (svref (shape-keys shape) (global-site-index site)) key))
                  (svref (obj-slots global) (global-site-index site))
                  (global-get-slow site typeof))))))))

(defun global-set (site value strict)
  (let ((where (or (and (global-site-cell site) :cell) (global-site-lookup site)))
        (key (global-site-key site))
        (global (realm-global (global-site-realm site))))
    (case where
      (:cell (let ((cell (global-site-cell site)))
               (cond ((eq (binding-value cell) '%tdz) (throw-tdz key))
                     ((not (binding-mutable cell)) (throw-const-assign key (global-site-position site)))
                     (t (setf (binding-value cell) value)))))
      ((:property :slow)
       (unless (js-set global key value global)
         (when strict
           (throw-type-error "Cannot assign to read only property '~A' of object"
                             (pkey-name key)))))
      (t (if strict
             (progn (mark-position-if (global-site-position site))
                    (throw-not-defined key))
             (js-set global key value global))))
    value))

(defun compile-global-set (key)
  (let* ((realm (ctx-realm *ctx*))
         (site (make-global-site key realm))
         (global (realm-global realm))
         (strict (strict-p)))
    (setf (global-site-position site) *set-position*)
    (lambda (env value)
      (declare (ignore env))
      (let ((shape (obj-shape global)))
        (if (and (eq shape (global-site-shape site))
                 (global-site-writable site)
                 (eq (svref (shape-keys shape) (global-site-index site)) key))
            (setf (svref (obj-slots global) (global-site-index site)) value)
            (global-set site value strict))))))

;;; ---- lookups that pass `with` scopes and functions with a sloppy eval

(defun with-object-has (object key)
  "True when the with-object OBJECT provides the variable KEY."
  (and (js-has-property object key)
       (let ((unscopables (js-get object *symbol-unscopables*)))
         (not (and (js-object-p unscopables)
                   (truthy (js-get unscopables key)))))))

(defun dynamic-steps (dynamics)
  "For each scope of DYNAMICS: (depth . slot), slot NIL for a with scope."
  (mapcar (lambda (s)
            (cons (scope-depth s *cscope*)
                  (if (eq (scope-kind s) :with) nil (scope-dynamic-slot s))))
          dynamics))

(defmacro do-dynamic-steps ((steps env key &key object binding) &body fallback)
  "Look for KEY in the scopes of STEPS; evaluate OBJECT (with OBJ bound to
the with-object that has it) or BINDING (with B bound to the eval-made
BINDING); when none has it, FALLBACK."
  `(dolist (step ,steps (progn ,@fallback))
     (let ((e (env-up ,env (the fixnum (car step)))))
       (if (cdr step)
           (let ((table (svref e (cdr step))))
             (when table
               (let ((b (gethash ,key table)))
                 (when b (return ,binding)))))
           (let ((obj (svref e 1)))
             (when (with-object-has obj ,key)
               (return ,object)))))))

;;; ---- reading a variable

(defun global-lexical-cell (var)
  "The BINDING of the global let, const or class VAR in the realm compiled
for (the scope of a cached script is that of every realm that runs it)."
  (values (gethash (var-name var) (realm-lexicals (ctx-realm *ctx*)))))

(defun compile-var-get (var depth check)
  (let ((i (var-index var))
        (name (var-name var)))
    (declare (type (or null fixnum) i))
    (ecase (var-kind var)
      (:global-lexical
       (let ((cell (global-lexical-cell var)))
         (if cell
             (lambda (env)
               (declare (ignore env))
               (let ((v (binding-value cell)))
                 (if (eq v '%tdz) (throw-tdz name) v)))
             (compile-global-get name))))
      (:import
       (multiple-value-bind (menv index) (resolve-import-var var)
         (if (eq menv :namespace)
             (lambda (env) (declare (ignore env)) index)
             (lambda (env)
               (declare (ignore env))
               (let ((v (svref menv index)))
                 (if (eq v '%tdz) (throw-tdz name) v))))))
      ((:var :param :let :const :class :function :block-function :catch :catch-pattern :fname
        :arguments :this :this-derived :new-target :fn :temp :private)
       (if check
           (depth-lambda (depth e)
             (let ((v (svref e i)))
               (if (eq v '%tdz) (throw-tdz name) v)))
           (depth-lambda (depth e) (svref e i)))))))

(defun compile-id-get (node &optional typeof)
  (let ((var (id-var node))
        (dynamics (id-dynamics node))
        (key (name-key (second node))))
    (let ((static (if var
                      (compile-var-get var (var-depth var *cscope*) (id-check node))
                      (compile-global-get key typeof (node-position node)))))
      (if dynamics
          (let ((steps (dynamic-steps dynamics)))
            (lambda (env)
              (do-dynamic-steps (steps env key
                                 :object (js-get obj key obj)
                                 :binding (binding-value b))
                (funcall (the function static) env))))
          static))))

(defun compile-id-get-with-this (node)
  "For a call f(...): a closure returning two values, the function and the
this value (the with-object when F comes from one)."
  (let ((dynamics (id-dynamics node))
        (key (name-key (second node)))
        (static (compile-id-get (list* :id (second node)
                                       (let ((var (id-var node)))
                                         (if (id-check node) (list var t nil) var))))))
    (let ((steps (dynamic-steps dynamics)))
      (lambda (env)
        (do-dynamic-steps (steps env key
                           :object (values (js-get obj key obj) obj)
                           :binding (values (binding-value b) :undefined))
          (values (funcall (the function static) env) :undefined))))))

;;; ---- writing a variable

(defun compile-var-set (var depth check init)
  "A (lambda (env value)) that stores into VAR and returns the value.
INIT: this is the initialization of the binding (no checks)."
  (let ((i (var-index var))
        (name (var-name var))
        (strict (strict-p))
        (pos *set-position*))
    (ecase (var-kind var)
      (:global-lexical
       (let ((cell (global-lexical-cell var)))
         (cond ((null cell) (compile-global-set name))
               (init (lambda (env value) (declare (ignore env))
                       (setf (binding-value cell) value)))
               (t (lambda (env value)
                    (declare (ignore env))
                    (cond ((eq (binding-value cell) '%tdz) (throw-tdz name))
                          ((not (binding-mutable cell)) (throw-const-assign name pos))
                          (t (setf (binding-value cell) value))))))))
      (:import
       (if init
           (multiple-value-bind (menv index) (resolve-import-var var)
             (lambda (env value) (declare (ignore env)) (setf (svref menv index) value)))
           (lambda (env value) (declare (ignore env value)) (throw-const-assign name pos))))
      ((:const)
       (cond (init (depth-lambda2 (depth e value) (setf (svref e i) value)))
             (check (depth-lambda2 (depth e value)
                      (if (eq (svref e i) '%tdz) (throw-tdz name) (throw-const-assign name pos))
                      value))
             (t (lambda (env value) (declare (ignore env value)) (throw-const-assign name pos)))))
      (:fname
       (cond (init (depth-lambda2 (depth e value) (setf (svref e i) value)))
             (strict (lambda (env value) (declare (ignore env value)) (throw-const-assign name pos)))
             (t (lambda (env value) (declare (ignore env)) value))))
      ((:var :param :let :class :function :block-function :catch :catch-pattern :arguments :temp
        :this :this-derived :new-target :fn :private)
       (if (and check (not init))
           (depth-lambda2 (depth e value)
             (if (eq (svref e i) '%tdz)
                 (throw-tdz name)
                 (setf (svref e i) value)))
           (depth-lambda2 (depth e value) (setf (svref e i) value)))))))

(defun compile-id-set (node &optional init)
  "A (lambda (env value)) that assigns to the identifier NODE."
  (let ((var (id-var node))
        (dynamics (id-dynamics node))
        (key (name-key (second node)))
        (strict (strict-p)))
    (let ((static (let ((*set-position* (or *set-position* (node-position node))))
                    (if var
                        (compile-var-set var (var-depth var *cscope*) (id-check node) init)
                        (compile-global-set key)))))
      (if (and dynamics (not init))
          (let ((steps (dynamic-steps dynamics)))
            (lambda (env value)
              (do-dynamic-steps (steps env key
                                 :object (progn (put-value obj key value strict) value)
                                 :binding (setf (binding-value b) value))
                (funcall (the function static) env value))))
          static))))

(defun compile-id-reference (node)
  "For assignments that must resolve the identifier before the right-hand
side is evaluated (`with` scopes): a (lambda (env)) returning the
with-object that holds the variable now, or NIL."
  (let ((dynamics (id-dynamics node))
        (key (name-key (second node))))
    (and (some (lambda (s) (eq (scope-kind s) :with)) dynamics)
         (let ((steps (dynamic-steps dynamics)))
           (lambda (env)
             (do-dynamic-steps (steps env key :object obj :binding nil)
               nil))))))

;;; ---- this, new.target, the active function

(defun compile-special-get (which)
  (let ((var (special-var which *cscope* nil)))
    (cond ((null var)
           (ecase which
             (:this (let ((this (if (eq (scope-kind (scope-function (outermost-scope *cscope*))) :module)
                                    :undefined
                                    (realm-global-this (ctx-realm *ctx*)))))
                      (if (in-module-p *cscope*)
                          (lambda (env) (declare (ignore env)) :undefined)
                          (lambda (env) (declare (ignore env)) this))))
             (:new-target (lambda (env) (declare (ignore env)) :undefined))
             (:fn (lambda (env) (declare (ignore env)) :undefined))))
          ((eq (var-kind var) :this-derived)
           (let ((i (var-index var)))
             (depth-lambda ((var-depth var *cscope*) e)
               (let ((v (svref e i)))
                 (if (eq v '%tdz)
                     (throw-reference-error "Must call super constructor in derived class before accessing 'this' or returning from derived constructor")
                     v)))))
          (t (compile-var-get var (var-depth var *cscope*) nil)))))

(defun outermost-scope (scope)
  (loop while (scope-parent scope) do (setf scope (scope-parent scope)))
  scope)

(defun in-module-p (scope)
  (loop for s = scope then (scope-parent s)
        while s
        do (when (eq (scope-kind s) :module) (return t))
           (when (eq (scope-kind s) :script) (return nil))))

;;; ---- sequences of statements

(defun compile-statements (stmts)
  "A statement closure running the statements STMTS in order."
  (let ((fns (remove nil (mapcar #'compile-stmt stmts))))
    (sequence-closure fns)))

(defun sequence-closure (fns)
  (case (length fns)
    (0 (lambda (env) (declare (ignore env)) nil))
    (1 (first fns))
    (2 (let ((a (first fns)) (b (second fns)))
         (declare (function a b))
         (lambda (env) (or (funcall a env) (funcall b env)))))
    (3 (let ((a (first fns)) (b (second fns)) (c (third fns)))
         (declare (function a b c))
         (lambda (env) (or (funcall a env) (funcall b env) (funcall c env)))))
    (4 (let ((a (first fns)) (b (second fns)) (c (third fns)) (d (fourth fns)))
         (declare (function a b c d))
         (lambda (env) (or (funcall a env) (funcall b env) (funcall c env) (funcall d env)))))
    (t (let ((v (coerce fns 'simple-vector)))
         (lambda (env)
           (let ((n (length v)))
             (dotimes (i n nil)
               (let ((c (funcall (the function (svref v i)) env)))
                 (when c (return c))))))))))

;;; ---- entering a scope

(defun scope-entry-actions (scope)
  "A (lambda (env)) that prepares the environment of SCOPE (already made):
marks the uninitialized bindings and makes the functions; or NIL."
  (let ((tdz (remove-duplicates (scope-tdz-slots scope)))
        (functions (loop for (var . node) in (scope-functions scope)
                         collect (cons (var-index var) (function-node-code node)))))
    ;; the variables of SCOPE live in the environment of its env-scope
    (let ((depth (scope-depth (scope-env-scope scope) *cscope*))
          (realm (ctx-realm *ctx*)))
      (cond ((and (null tdz) (null functions)) nil)
            (t (lambda (env)
                 (let ((e (env-up env depth)))
                   (dolist (i tdz) (setf (svref e i) '%tdz))
                   (dolist (f functions)
                     (setf (svref e (car f)) (make-closure (cdr f) env realm))))))))))

(defmacro with-compile-scope ((scope) &body body)
  `(let ((*cscope* (or ,scope *cscope*))) ,@body))

(defun wrap-scope (scope body-fn &optional copy-from-parent)
  "The statement closure for a block whose scope is SCOPE and whose
compiled contents (compiled inside SCOPE) are BODY-FN."
  (declare (ignore copy-from-parent))
  (cond ((null scope) body-fn)
        (t
         (let ((actions (let ((*cscope* scope)) (scope-entry-actions scope)))
               (size (scope-size scope)))
           (cond ((scope-has-env scope)
                  (if actions
                      (lambda (env)
                        (let ((new (make-array size :initial-element :undefined)))
                          (setf (svref new 0) env)
                          (funcall (the function actions) new)
                          (funcall (the function body-fn) new)))
                      (lambda (env)
                        (let ((new (make-array size :initial-element :undefined)))
                          (setf (svref new 0) env)
                          (funcall (the function body-fn) new)))))
                 (actions
                  (lambda (env)
                    (funcall (the function actions) env)
                    (funcall (the function body-fn) env)))
                 (t body-fn))))))

(defun compile-block (stmts scope)
  (wrap-scope scope (with-compile-scope (scope) (compile-statements stmts))))

;;; ---- function literals

(defun compile-function-expression (node &optional name-hint)
  "The closure that makes the function object of the :function NODE."
  (let ((code (function-node-code node)))
    (when (and name-hint (equal (code-name code) "") (null (second node)))
      (setf (code-name code) name-hint))
    (let ((realm (ctx-realm *ctx*)))
      (lambda (env) (make-closure code env realm)))))

(defun anonymous-function-definition-p (node)
  (or (and (eq (car node) :function) (null (second node)))
      (and (eq (car node) :class) (null (second node)))))

(defun compile-named-expr (node name)
  "Compile the expression NODE; when it is an anonymous function or class,
NAME (a string) becomes its name."
  (cond ((and (eq (car node) :function) (null (second node)))
         (compile-function-expression node name))
        ((and (eq (car node) :class) (null (second node)))
         (compile-class node name))
        (t (compile-expr node))))

;;; ---- the entry of a function

(defun arguments-object-shape (realm mapped strict)
  "The shape of arguments objects: the properties length, @@iterator, callee."
  (let ((name (if mapped :mapped-arguments-shape
                  (if strict :strict-arguments-shape :sloppy-arguments-shape))))
    (or (intrinsic name realm)
        (setf (intrinsic name realm)
              (let ((s (root-shape (realm-object-prototype realm)
                                   (if mapped *arguments-vtable* nil))))
                (setf s (shape-extend s (key "length") +attr-hidden+))
                (setf s (shape-extend s *symbol-iterator* +attr-hidden+))
                (shape-extend s (key "callee")
                              (if strict +attr-accessor+ +attr-hidden+)))))))

(defun make-arguments-object (realm args env mapped-count callee strict)
  "The arguments object for the argument vector ARGS (owned by the object
from now on)."
  (declare (simple-vector args) (fixnum mapped-count))
  (let* ((n (length args))
         (mapped (and env (> mapped-count 0) (> n 0)))
         (object (make-js-arguments
                  :shape (arguments-object-shape realm mapped strict)
                  :slots (vector n
                                 (intrinsic :array-values realm)
                                 (if strict
                                     (or (intrinsic :arguments-callee-thrower realm)
                                         (setf (intrinsic :arguments-callee-thrower realm)
                                               (let ((thrower (intrinsic :throw-type-error realm)))
                                                 (make-accessor thrower thrower))))
                                     callee)))))
    (when mapped
      (setf (arguments-env object) env
            (arguments-map object)
            (let ((map (make-array (min n mapped-count))))
              (dotimes (i (length map) map)
                (setf (svref map i) (1+ i))))))
    (setf (obj-elements object) (if (= n 0) nil args))
    object))

(defun coerce-this-sloppy (this realm)
  (cond ((js-object-p this) this)
        ((or (eq this :undefined) (eq this :null)) (realm-global-this realm))
        (t (to-object this))))

(defun compile-prologue (code scope)
  "A (lambda (env fn this argc a0 a1 a2 a3 rest)) that finishes setting up
the frame of a call, or NIL when there is nothing to do."
  (let* ((node (code-node code))
         (params (third node))
         (plist (cddddr node))
         (strict (code-strict code))
         (realm (ctx-realm *ctx*))
         (kind (code-kind code))
         (steps '())
         (nparams (scope-param-count scope))
         (simple (every (lambda (p) (eq (car p) :id)) params)))
    (declare (ignorable plist))
    (flet ((add (f) (push f steps)))
      (when (scope-dynamic-slot scope)
        (let ((i (scope-dynamic-slot scope)))
          (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                 (declare (ignore fn this argc a0 a1 a2 a3 rest))
                 (setf (svref env i) nil)))))
      ;; this
      (let ((this-var (scope-find scope (key "%this"))))
        (when (and this-var (not (eq kind :arrow)))
          (let ((i (var-index this-var)))
            (cond ((eq (var-kind this-var) :this-derived)
                   (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                          (declare (ignore fn argc a0 a1 a2 a3 rest))
                          ;; THIS is %TDZ, or the object when called through Reflect.construct
                          (setf (svref env i) this))))
                  (strict
                   (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                          (declare (ignore fn argc a0 a1 a2 a3 rest))
                          (setf (svref env i) this))))
                  (t
                   (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                          (declare (ignore fn argc a0 a1 a2 a3 rest))
                          (setf (svref env i) (coerce-this-sloppy this realm)))))))))
      (let ((nt-var (scope-find scope (key "%new.target"))))
        (when nt-var
          (let ((i (var-index nt-var)) (vm *vm*))
            (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                   (declare (ignore fn this argc a0 a1 a2 a3 rest))
                   (setf (svref env i) (vm-new-target vm))
                   (setf (vm-new-target vm) :undefined))))))
      (when (and (null (scope-find scope (key "%new.target")))
                 (code-uses-new-target code))
        (let ((vm *vm*))
          (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                 (declare (ignore env fn this argc a0 a1 a2 a3 rest))
                 (setf (vm-new-target vm) :undefined)))))
      (let ((fn-var (scope-find scope (key "%fn"))))
        (when fn-var
          (let ((i (var-index fn-var)))
            (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                   (declare (ignore this argc a0 a1 a2 a3 rest))
                   (setf (svref env i) fn))))))
      (let ((fname (and (scope-fname scope) (scope-find scope (scope-fname scope)))))
        (when (and fname (eq (var-kind fname) :fname))
          (let ((i (var-index fname)))
            (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                   (declare (ignore this argc a0 a1 a2 a3 rest))
                   (setf (svref env i) fn))))))
      ;; uninitialized lexical bindings
      (let ((tdz (remove-duplicates
                  (remove-if (lambda (i)
                               (let ((v (scope-find scope (key "%this"))))
                                 (and v (eql (var-index v) i))))
                             (scope-tdz-slots scope)))))
        (when tdz
          (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                 (declare (ignore fn this argc a0 a1 a2 a3 rest))
                 (dolist (i tdz) (setf (svref env i) '%tdz))))))
      ;; the arguments object
      (let ((args-var (scope-find scope (key "arguments"))))
        (when (and args-var (eq (var-kind args-var) :arguments))
          (let ((i (var-index args-var))
                (mapped (if (and simple (not strict)) nparams 0)))
            (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                   (declare (ignore this))
                   (setf (svref env i)
                         (make-arguments-object realm (collect-args argc a0 a1 a2 a3 rest)
                                                env mapped fn strict)))))))
      ;; parameters beyond the fourth
      (when (> nparams 4)
        (add (lambda (env fn this argc a0 a1 a2 a3 rest)
               (declare (ignore fn this a0 a1 a2 a3) (fixnum argc))
               (loop for j from 4 below (min argc nparams)
                     do (setf (svref env (1+ j)) (svref rest (- j 4)))))))
      ;; parameters that are not plain names
      (unless simple
        (let ((j 0))
          (dolist (p params)
            (let ((slot (1+ j)) (index j))
              (case (car p)
                (:rest
                 (let ((bind (compile-binding-pattern (second p) :init)))
                   (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                          (declare (ignore fn this) (fixnum argc))
                          (let ((all (collect-args argc a0 a1 a2 a3 rest)))
                            (funcall (the function bind) env
                                     (cond ((<= argc index) (make-array-object 0 nil))
                                           ;; (ALL is fresh: the Array takes it)
                                           ((= index 0) (make-array-object argc all))
                                           (t (make-array-from-vector all index argc)))))))))
                (t
                 (let ((bind (compile-binding-pattern p :init)))
                   (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                          (declare (ignore fn this argc a0 a1 a2 a3 rest))
                          (funcall (the function bind) env (svref env slot))))))))
            (incf j))))
      ;; a sloppy function with a direct eval: the table of the vars it makes
      ;; hoisted function declarations
      (let ((functions (loop for (var . fnode) in (scope-functions scope)
                             collect (cons (var-index var) (function-node-code fnode)))))
        (when functions
          (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                 (declare (ignore fn this argc a0 a1 a2 a3 rest))
                 (dolist (f functions)
                   (setf (svref env (car f)) (make-closure (cdr f) env realm)))))))
      ;; the scope of the body of a function with parameter expressions
      (let ((bscope (scope-body-scope scope)))
        (when bscope
          (let ((copies (loop for (v . param) in (scope-body-copies scope)
                              collect (cons (var-index v) (var-index param))))
                (actions (let ((*cscope* bscope)) (scope-entry-actions bscope))))
            (when (or copies actions)
              (add (lambda (env fn this argc a0 a1 a2 a3 rest)
                     (declare (ignore fn this argc a0 a1 a2 a3 rest))
                     (dolist (c copies)
                       (setf (svref env (car c)) (svref env (cdr c))))
                     (when actions (funcall (the function actions) env)))))))))
    (setf steps (nreverse steps))
    (case (length steps)
      (0 nil)
      (1 (first steps))
      (t (lambda (env fn this argc a0 a1 a2 a3 rest)
           (dolist (s steps)
             (funcall (the function s) env fn this argc a0 a1 a2 a3 rest)))))))

(defun compile-function-body (code body)
  "A (lambda (env)) that runs the statements BODY and returns the value of
the function."
  (let ((ret (ctx-ret *ctx*))
        (kind (code-kind code)))
    (cond
      ((eq kind :derived-constructor)
       (let ((stmts (compile-statements body))
             (this-get (compile-special-get :this)))
         (lambda (env)
           (let ((c (funcall (the function stmts) env)))
             (if (eq c '%return)
                 (let ((v (car ret)))
                   (cond ((js-object-p v) v)
                         ((eq v :undefined) (funcall (the function this-get) env))
                         (t (throw-type-error "Derived constructors may only return object or undefined"))))
                 (funcall (the function this-get) env))))))
      ((and (= (length body) 1) (eq (car (first body)) :return))
       (cond ((null (second (first body)))
              (lambda (env) (declare (ignore env)) :undefined))
             ((eq kind :field-init)
              (compile-named-expr (second (first body)) (or (code-data code) "")))
             (t (let ((f (compile-expr (second (first body))))
                      (position (statement-position (first body))))
                  (declare (function f))
                  (if position
                      (lambda (env)
                        (let ((vm *vm*))
                          (setf (svref (vm-positions vm) (vm-depth vm)) position))
                        (funcall f env))
                      f)))))
      (t
       (let ((stmts (compile-statements body)))
         (lambda (env)
           (if (eq (funcall (the function stmts) env) '%return)
               (car ret)
               :undefined)))))))

(defvar *hot-call-threshold* (and (compile-native '(lambda () nil)) 1024)
  "Calls before requesting compilation of a small local function.
NIL disables compilation, zero compiles synchronously for testing.")

(defmacro define-plain-entry (name &rest params)
  (flet ((entry (with-prologue)
           `(let ((self nil))
              (setf self
                    (lambda (fn this argc a0 a1 a2 a3 rest)
                      (declare (ignorable this argc a0 a1 a2 a3 rest) (optimize speed))
                      (block entry
                        ;; a function of another realm runs in its own realm
                        (when (and (vm-multi-realm vm) (not (eq *realm* realm)))
                          (return-from entry
                            (call-in-realm realm
                                           (lambda ()
                                             (funcall (the function self)
                                                      fn this argc a0 a1 a2 a3 rest)))))
                        ;; A function with only parameters needs no loop to
                        ;; initialize locals. Missing arguments are :undefined.
                        ;; The compiler publishes the new body asynchronously.
                        ;; Use one snapshot for both allocation and invocation.
                        (let* ((direct ,(unless with-prologue 'native))
                               (env (cond (direct nil)
                                          ((= size ,(1+ (length params)))
                                           (vector (clo-env fn) ,@params))
                                          (t
                                           (let ((v (make-array size)))
                                             (setf (svref v 0) (clo-env fn))
                                             ,@(loop for arg in params for i from 1
                                                     collect `(setf (svref v ,i) ,arg))
                                             (loop for i of-type fixnum from ,(1+ (length params))
                                                   below size do (setf (svref v i) :undefined))
                                             v))))
                               (d (vm-depth vm)))
                          (declare (type (integer 0 100000) d))
                          (when (>= d (the fixnum (vm-max-depth vm))) (throw-stack-overflow))
                          (setf (vm-depth vm) (1+ d))
                          (setf (svref (vm-stack vm) (1+ d)) fn
                                (svref (vm-positions vm) (1+ d)) nil
                                (svref (vm-receivers vm) (1+ d)) this)
                          ,@(when with-prologue
                              '((funcall (the function prologue) env fn this argc a0 a1 a2 a3 rest)))
                          ,@(unless with-prologue
                              '((when (and form (zerop (decf remaining)))
                                  (let ((request form))
                                    (setf form nil)
                                    (compile-native-later request
                                      (lambda (results) (setf native (first results))))))))
                          (let ((result ,(if with-prologue '(funcall body env)
                                             '(if direct
                                                  (funcall (the function direct) vm a0 a1 a2 a3)
                                                  (funcall body env)))))
                            (setf (vm-depth vm) d)
                            result)))))
              self)))
    `(defun ,name (size prologue body vm realm form)
       (declare (fixnum size) (function body))
       (if prologue
           ,(entry t)
           (let* ((remaining *hot-call-threshold*)
                  (maker (and form (zerop remaining) (compile-native form)))
                  (native (and maker (funcall maker))))
             (when maker (setf form nil))
             ,(entry nil))))))

(define-plain-entry make-entry-0)
(define-plain-entry make-entry-1 a0)
(define-plain-entry make-entry-2 a0 a1)
(define-plain-entry make-entry-3 a0 a1 a2)
(define-plain-entry make-entry-4 a0 a1 a2 a3)

(defun make-plain-entry (size nparams prologue body form)
  (let ((vm *vm*)
        (realm (ctx-realm *ctx*)))
    (case nparams
      (0 (make-entry-0 size prologue body vm realm form))
      (1 (make-entry-1 size prologue body vm realm form))
      (2 (make-entry-2 size prologue body vm realm form))
      (3 (make-entry-3 size prologue body vm realm form))
      (t (make-entry-4 size prologue body vm realm form)))))

(defun compile-code-entry (code &optional realm for-import)
  "Compile the function CODE: its CALL function, for the closures of REALM
\(by default that of its source). For an import, only produce a small
lambda suitable for embedding in a native caller, or NIL."
  (let* ((node (code-node code))
         (scope (code-scope code))
         (*ctx* (%make-ctx :code code :fscope scope :strict (code-strict code)
                           :realm (or realm
                                      (and (code-source code) (source-realm (code-source code)))
                                      *realm*)
                           :ret (list nil)
                           :resumable (or (code-generator code) (code-async code))
                           :source (code-source code)))
         (*cscope* scope)
         (*labels* nil)
         (*pending-labels* nil)
         (body (fourth node))
         (prologue (compile-prologue code scope))
         (size (scope-size scope))
         (nparams (scope-param-count scope)))
    (let ((*cscope* (or (scope-body-scope scope) scope)))
      (cond (for-import
             (and (null prologue) (<= nparams 4) (= size (1+ nparams))
                  (hot-body-form body size nparams t)))
            ((or (code-generator code) (code-async code))
             (compile-resumable-entry code scope prologue body))
            (t
             (make-plain-entry size nparams prologue (compile-function-body code body)
                               (and *hot-call-threshold* (null prologue) (<= nparams 4) (<= size 16)
                                    (not (member (code-kind code) '(:derived-constructor :field-init)))
                                    (hot-body-form body size nparams))))))))
