;;;; The compiler, part 5: classes.

(defpackage :clairn/js/compile-class
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:%make-code #:%make-object #:*new-target* #:+attr-accessor+
                #:+attr-hidden+ #:+attr-none+ #:+attr-writable+ #:+no-slots+ #:accessor
                #:accessor-getter #:accessor-setter #:clo-code #:clo-fields #:code #:code-data
                #:code-end #:code-param-count #:code-shape-cache #:code-start #:fn-construct
                #:js-closure-p #:js-object-p #:js-symbol-p #:js-symbol-registry-key #:key
                #:make-accessor #:make-descriptor #:make-js-closure #:make-js-symbol #:pkey-name
                #:realm #:realm-object-prototype #:source)
  (:import-from :clairn/js/shapes #:add-property #:root-shape #:set-object-shape-proto)
  (:import-from :clairn/js/objects #:%private #:call0 #:constructor-p
                #:create-data-property-or-throw #:js-define-own-property #:js-get
                #:js-get-prototype-of)
  (:import-from :clairn/js/convert #:display)
  (:import-from :clairn/js/function #:closure-shape #:ensure-code-entry #:function-name-for-key
                #:function-name-string #:get-prototype-from-constructor #:set-function-name
                #:throw-type-error)
  (:import-from :clairn/js/scope #:function-node-code #:name-key #:scope #:scope-find
                #:scope-has-env #:scope-size #:scope-vars #:var-index #:var-kind #:var-name)
  (:import-from :clairn/js/compile-core #:%tdz #:*cscope* #:*ctx* #:compile-class
                #:compile-function-expression #:ctx-realm #:ctx-source #:with-compile-scope)
  (:import-from :clairn/js/compile-expr #:compile-expr #:compile-private-name
                #:compile-property-key #:initialize-instance-elements #:private-add
                #:property-key-string #:set-home-object)
  (:export #:make-private-name))
(in-package :clairn/js/compile-class)

(defun make-private-name (description)
  "A private name: a symbol that reflection never shows."
  (let ((s (make-js-symbol description)))
    (setf (js-symbol-registry-key s) '%private)
    s))

(declaim (inline private-name-p))
(defun private-name-p (key)
  (and (js-symbol-p key) (eq (js-symbol-registry-key key) '%private)))

;;; A field definition of a class: what INITIALIZE-INSTANCE-ELEMENTS does
;;; for each instance.
(defstruct (field-definition (:constructor make-field-definition (kind key value)))
  kind                          ; :field :private-field :private-method :private-accessor
  key                           ; a property key or a private name
  value)                        ; :field, :private-field: the initializer function or NIL;
                                ; :private-method: the function; :private-accessor: an ACCESSOR

(defun initialize-instance-elements (object constructor)
  "Add the private methods and the fields of the class CONSTRUCTOR to OBJECT."
  (let ((fields (and (js-closure-p constructor) (clo-fields constructor))))
    (when fields
      (dolist (f fields)
        (case (field-definition-kind f)
          (:private-method
           (private-add object (field-definition-key f) (field-definition-value f) +attr-none+))
          (:private-accessor
           (private-add object (field-definition-key f) (field-definition-value f)
                        +attr-accessor+))))
      (dolist (f fields)
        (case (field-definition-kind f)
          (:field
           (let ((init (field-definition-value f)))
             (create-data-property-or-throw
              object (field-definition-key f)
              (if init (call0 init object) :undefined))))
          (:private-field
           (let ((init (field-definition-value f)))
             (private-add object (field-definition-key f)
                          (if init (call0 init object) :undefined)
                          +attr-writable+))))))
    object))

(defun class-call-thrower (fn this argc a0 a1 a2 a3 rest)
  (declare (ignore this argc a0 a1 a2 a3 rest))
  (throw-type-error "Class constructor ~A cannot be invoked without 'new'"
                    (function-name-string fn)))

(defun class-instance (fn new-target)
  (let* ((code (clo-code fn))
         (proto (get-prototype-from-constructor new-target :object))
         (cache (code-shape-cache code)))
    (%make-object (if (and cache (eq (car cache) proto))
                      (cdr cache)
                      (let ((s (root-shape proto)))
                        (setf (code-shape-cache code) (cons proto s))
                        s))
                  +no-slots+)))

(defun construct-base-class (fn new-target argc a0 a1 a2 a3 rest)
  (let ((object (class-instance fn new-target)))
    (when (clo-fields fn) (initialize-instance-elements object fn))
    (setf *new-target* new-target)
    (let ((result (funcall (the function (ensure-code-entry (clo-code fn)))
                           fn object argc a0 a1 a2 a3 rest)))
      (if (js-object-p result) result object))))

(defun construct-derived-class (fn new-target argc a0 a1 a2 a3 rest)
  (setf *new-target* new-target)
  (funcall (the function (ensure-code-entry (clo-code fn)))
           fn '%tdz argc a0 a1 a2 a3 rest))

(defun construct-default-base (fn new-target argc a0 a1 a2 a3 rest)
  (declare (ignore argc a0 a1 a2 a3 rest))
  (let ((object (class-instance fn new-target)))
    (when (clo-fields fn) (initialize-instance-elements object fn))
    object))

(defun construct-default-derived (fn new-target argc a0 a1 a2 a3 rest)
  (let ((parent (js-get-prototype-of fn)))
    (unless (constructor-p parent)
      (throw-type-error "Super constructor is not a constructor"))
    (let ((result (funcall (the function (fn-construct parent))
                           parent new-target argc a0 a1 a2 a3 rest)))
      (initialize-instance-elements result fn)
      result)))

(defun compile-class (node name-hint)
  "The closure that evaluates the class definition NODE."
  (destructuring-bind (name heritage members &rest plist) (cdr node)
    (let ((scope (getf plist :scope))
          (realm (ctx-realm *ctx*))
          (source (ctx-source *ctx*))
          (class-name (or name name-hint ""))
          (outer-scope *cscope*))
      (declare (ignorable outer-scope))
      (with-compile-scope (scope)
        (let* ((has-env (scope-has-env scope))
               (size (scope-size scope))
               (name-var (and name (scope-find scope (name-key name))))
               (name-index (and name-var (var-index name-var)))
               (privates (loop for v in (scope-vars scope)
                               when (eq (var-kind v) :private)
                                 collect (cons (var-index v) (pkey-name (var-name v)))))
               (heritage-fn (and heritage (compile-expr heritage)))
               (constructor-member (find :constructor members :key #'second))
               (constructor-code
                 (if constructor-member
                     (let ((code (function-node-code (fourth constructor-member))))
                       (setf (code-start code) (getf plist :start 0)
                             (code-end code) (getf plist :end 0))
                       code)
                     (%make-code :name class-name :kind (if heritage :derived-constructor :constructor)
                                 :strict t :param-count 0 :source source
                                 :start (getf plist :start 0) :end (getf plist :end 0))))
               (steps (remove nil (mapcar (lambda (m) (compile-class-member m class-name))
                                          members))))
          (lambda (env)
            (let ((e (if has-env
                         (let ((new (make-array size :initial-element :undefined)))
                           (setf (svref new 0) env)
                           new)
                         env)))
              (when name-index (setf (svref e name-index) '%tdz))
              (dolist (p privates)
                (setf (svref e (car p)) (make-private-name (cdr p))))
              (let* ((parent (if heritage-fn (funcall (the function heritage-fn) e) nil))
                     (proto-parent
                       (cond ((null heritage-fn) (realm-object-prototype realm))
                             ((eq parent :null) :null)
                             ((not (constructor-p parent))
                              (throw-type-error "Class extends value ~A is not a constructor or null"
                                                (display parent)))
                             (t (let ((p (js-get parent (key "prototype"))))
                                  (unless (or (js-object-p p) (eq p :null))
                                    (throw-type-error "Class extends value does not have valid prototype property"))
                                  p))))
                     (proto (%make-object (root-shape proto-parent) +no-slots+))
                     (f (make-js-closure
                         :shape (closure-shape realm 5)
                         :slots (vector (code-param-count constructor-code) class-name proto)
                         :call #'class-call-thrower
                         :construct (cond ((and constructor-member heritage-fn)
                                           #'construct-derived-class)
                                          (constructor-member #'construct-base-class)
                                          (heritage-fn #'construct-default-derived)
                                          (t #'construct-default-base))
                         :realm realm :code constructor-code :env e :home proto))
                     (state (list nil nil nil))) ; instance fields, static steps, accessors
                (when (and heritage-fn (not (eq parent :null)))
                  (set-object-shape-proto f parent))
                (add-property proto (key "constructor") f +attr-hidden+)
                (dolist (s steps)
                  (funcall (the function s) e f proto state))
                (when name-index (setf (svref e name-index) f))
                (setf (clo-fields f) (reverse (first state)))
                ;; static fields and blocks, in order
                (dolist (s (reverse (second state)))
                  (funcall (the function s) f))
                f))))))))

(defun compile-class-member (member class-name)
  "A (lambda (env constructor prototype state)) that defines MEMBER, or NIL."
  (declare (ignorable class-name))
  (destructuring-bind (kind key value static) (cdr member)
    (let ((private (and (consp key) (eq (car key) :private))))
      (multiple-value-bind (constant-key key-fn)
          (cond (private (values nil (compile-private-name (second key))))
                ((null key) (values nil nil))
                (t (compile-property-key key)))
        (flet ((key-of (env)
                 (or constant-key (funcall (the function key-fn) env))))
          (ecase kind
            (:constructor nil)
            ((:method :get :set)
             (let ((make (compile-function-expression
                          value
                          (cond (constant-key
                                 (function-name-for-key constant-key
                                                        (case kind (:get "get") (:set "set"))))
                                (private
                                 (function-name-for-key (concatenate 'string "#" (second key))
                                                        (case kind (:get "get") (:set "set"))))))))
               (declare (function make))
               (lambda (env constructor prototype state)
                 (let ((target (if static constructor prototype))
                       (k (key-of env))
                       (f (funcall make env)))
                   (set-home-object f target)
                   (when (and (null constant-key) (not private))
                     (set-function-name f k (case kind (:get "get") (:set "set"))))
                   (cond
                     ((not private)
                      (ecase kind
                        (:method (js-define-own-property
                                  target k (make-descriptor :value f :writable t :enumerable nil
                                                            :configurable t)
                                  t))
                        (:get (js-define-own-property
                               target k (make-descriptor :getter f :enumerable nil :configurable t)
                               t))
                        (:set (js-define-own-property
                               target k (make-descriptor :setter f :enumerable nil :configurable t)
                               t))))
                     ((eq kind :method)
                      (if static
                          (private-add constructor k f +attr-none+)
                          (push (make-field-definition :private-method k f) (first state))))
                     (t
                      ;; a private getter or setter: both halves share an ACCESSOR
                      (let ((accessor (cdr (assoc k (third state)))))
                        (unless accessor
                          (setf accessor (make-accessor :undefined :undefined))
                          (push (cons k accessor) (third state))
                          (if static
                              (private-add constructor k accessor +attr-accessor+)
                              (push (make-field-definition :private-accessor k accessor)
                                    (first state))))
                        (if (eq kind :get)
                            (setf (accessor-getter accessor) f)
                            (setf (accessor-setter accessor) f)))))))))
            (:field
             (let* ((has-init (let ((body (fourth value)))
                                ;; ((:return expr)); (:%undefined) means no initializer
                                (not (equal (second (first body)) '(:%undefined)))))
                    (code (function-node-code value))
                    (make (progn
                            (when constant-key
                              (setf (code-data code) (property-key-string constant-key)))
                            (when private
                              (setf (code-data code) (concatenate 'string "#" (second key))))
                            (compile-function-expression value))))
               (declare (function make))
               (lambda (env constructor prototype state)
                 (let ((k (key-of env))
                       (init (and has-init
                                  (set-home-object (funcall make env)
                                                   (if static constructor prototype)))))
                   (if static
                       (push (lambda (c)
                               (let ((v (if init (call0 init c) :undefined)))
                                 (if private
                                     (private-add c k v +attr-writable+)
                                     (create-data-property-or-throw c k v))))
                             (second state))
                       (push (make-field-definition (if private :private-field :field) k init)
                             (first state)))))))
            (:static-block
             (let ((make (compile-function-expression value)))
               (declare (function make))
               (lambda (env constructor prototype state)
                 (declare (ignore prototype))
                 (let ((f (set-home-object (funcall make env) constructor)))
                   (push (lambda (c) (call0 f c)) (second state))))))))))))
