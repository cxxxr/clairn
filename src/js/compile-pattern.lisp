;;;; The compiler, part 3: destructuring patterns.

(defpackage :clairn/js/compile-pattern
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:%make-object #:*depth* #:*exception* #:*vm* #:+no-slots+
                #:js-array-length #:js-array-p #:key #:realm #:realm-object-shape #:vm)
  (:import-from :clairn/js/shapes #:make-array-from-vector #:make-array-object)
  (:import-from :clairn/js/objects #:%js-throw #:%thrown #:js-throw)
  (:import-from :clairn/js/convert #:display #:get-value #:string-to-key #:to-property-key)
  (:import-from :clairn/js/function #:throw-type-error)
  (:import-from :clairn/js/iteration #:array-iteration-pristine-p #:get-iterator #:iterator-close
                #:iterator-close-quietly #:iterator-step)
  (:import-from :clairn/js/scope #:name-key)
  (:import-from :clairn/js/compile-core #:*ctx* #:compile-binding-pattern #:compile-id-set
                #:compile-named-expr #:compile-special-get #:ctx-realm #:node-position #:strict-p)
  (:import-from :clairn/js/compile-expr #:compile-expr #:compile-invalid-target
                #:compile-private-name #:compile-reference #:copy-data-properties #:ic #:ic-load
                #:ic-store #:index-load #:index-store #:iterable-site #:make-ic #:private-set
                #:super-set)
  (:export #:*pattern-initializer* #:compile-binding-pattern #:iterable-site))
(in-package :clairn/js/compile-pattern)

(defun compile-target-set (target)
  "A (lambda (env value)) assigning to the simple assignment target TARGET."
  (let ((strict (strict-p))
        (vm *vm*))
    (ecase (car target)
      (:id (compile-id-set target))
      (:call (let ((f (compile-invalid-target target)))
               (lambda (env value) (declare (ignore value)) (funcall f env))))
      (:member
       (let ((object (compile-expr (second target)))
             (ic (make-ic (name-key (third target)))))
         (declare (function object))
         (lambda (env value)
           (ic-store ic (funcall object env) value strict vm))))
      (:index
       (let ((object (compile-expr (second target)))
             (key (compile-expr (third target))))
         (declare (function object key))
         (lambda (env value)
           (let ((o (funcall object env))
                 (k (funcall key env)))
             (index-store o k value strict)))))
      (:private-member
       (let ((object (compile-expr (second target)))
             (name (compile-private-name (third target))))
         (declare (function object name))
         (lambda (env value)
           (private-set (funcall object env) (funcall name env) value))))
      (:super-member
       (let ((fn (compile-special-get :fn))
             (this (compile-special-get :this))
             (key (name-key (second target))))
         (declare (function fn this))
         (lambda (env value)
           (super-set (funcall fn env) (funcall this env) key value strict))))
      (:super-index
       (let ((fn (compile-special-get :fn))
             (this (compile-special-get :this))
             (key (compile-expr (second target))))
         (declare (function fn this key))
         (lambda (env value)
           (let ((this (funcall this env)))
             (super-set (funcall fn env) this (to-property-key (funcall key env)) value strict))))))))

(defvar *pattern-initializer* nil
  "While compiling the pattern of a declaration: the initializer expression,
which an exception of the pattern names (see ITERABLE-SITE).")

(defun render-call-site (node)
  "The text with which V8 shows the expression NODE in a message, or NIL
when it does not show it."
  (case (car node)
    (:id (and (stringp (second node)) (second node)))
    (:this "this")
    (:null "null")
    (:true "true")
    (:false "false")
    (:num (display (second node)))
    (:member (let ((o (render-call-site (second node))))
               (and o (stringp (third node)) (concatenate 'string o "." (third node)))))
    (:index (let ((o (render-call-site (second node)))
                  (k (third node)))
              (and o
                   (case (car k)
                     (:str (and (stringp (second k)) (concatenate 'string o "." (second k))))
                     (t (let ((kt (render-call-site k)))
                          (and kt (concatenate 'string o "[" kt "]"))))))))
    (:array (let ((parts (mapcar #'render-call-site (second node))))
              (and (notany #'null parts)
                   (format nil "[~{~A~^,~}]" parts))))
    (:object "{(intermediate value)}")
    (:bigint "(intermediate value)")
    (:seq (let ((parts (mapcar #'render-call-site (second node))))
            (and (notany #'null parts)
                 (format nil "(~{~A~^ , ~})" parts))))
    (t nil)))

(defun iterable-site (node &optional (position (node-position
                                                (if (eq (car node) :seq)
                                                    (car (last (second node)))
                                                    node)))
                                      simple)
  "For GET-ITERATOR: where and how V8 reports that the value of the
expression NODE is not iterable.  SIMPLE: show only an identifier, a call or
a literal (in a destructuring)."
  (let ((message
          (case (car node)
            ((:call :new)
             (let ((callee (render-call-site (second node))))
               (and callee
                    (concatenate 'string callee
                                 " is not a function or its return value is not iterable"))))
            ((:member :index :array)
             (let ((text (and (not simple) (render-call-site node))))
               (and text (concatenate 'string text " is not iterable"))))
            (t (let ((text (render-call-site node)))
                 (and text (concatenate 'string text " is not iterable")))))))
    (and (or position message) (cons position message))))

(defun compile-binding-pattern (pattern mode)
  "A (lambda (env value)) that binds or assigns VALUE to PATTERN.  MODE is
:init (the targets are bindings being initialized) or :assign."
  (let ((initializer *pattern-initializer*)
        (*pattern-initializer* nil))
    (compile-binding-pattern-1 pattern mode initializer)))

(defun compile-binding-pattern-1 (pattern mode initializer)
  (the function
       (case (car pattern)
         (:id (compile-id-set pattern (eq mode :init)))
         (:default
          (let* ((target (second pattern))
                 (inner (compile-binding-pattern target mode))
                 (default (if (and (eq (car target) :id) (stringp (second target)))
                              (compile-named-expr (third pattern) (second target))
                              (compile-expr (third pattern)))))
            (declare (function inner default))
            (lambda (env value)
              (funcall inner env (if (eq value :undefined) (funcall default env) value)))))
         (:array-pattern (compile-array-pattern pattern mode initializer))
         (:object-pattern (compile-object-pattern pattern mode))
         (t (compile-target-set pattern)))))

(defun compile-pattern-element (element mode)
  "A (lambda (env value)) that binds VALUE to ELEMENT of a pattern, and,
when ELEMENT is a property reference being assigned (whose object and key
must be evaluated before the value is fetched), a (lambda (env)) to call
first: the binder then is a (lambda (env place value))."
  (let* ((default (and (eq (car element) :default) (third element)))
         (target (if default (second element) element)))
    (if (and (eq mode :assign)
             (member (car target) '(:member :index :private-member :super-member :super-index)))
        (multiple-value-bind (place get set) (compile-reference target)
          (declare (ignore get) (function set))
          (let ((default-fn (and default (compile-expr default))))
            (values (lambda (env place-value value)
                      (funcall set env place-value
                               (if (and default-fn (eq value :undefined))
                                   (funcall (the function default-fn) env)
                                   value)))
                    place)))
        (values (compile-binding-pattern element mode) nil))))

(defun compile-array-pattern (pattern mode &optional initializer)
  "INITIALIZER: the expression whose value the pattern takes apart, if known."
  (let* ((elements (second pattern))
         (site (if initializer
                   (iterable-site initializer (node-position pattern) t)
                   (let ((p (node-position pattern))) (and p (list p)))))
         (steps (mapcar (lambda (e)
                          (case (car e)
                            (:hole (cons :hole nil))
                            (:rest (multiple-value-bind (bind place)
                                       (compile-pattern-element (second e) mode)
                                     (if place
                                         (list :rest-ref bind place)
                                         (cons :rest bind))))
                            (t (multiple-value-bind (bind place) (compile-pattern-element e mode)
                                 (if place
                                     (list :element-ref bind place)
                                     (cons :element bind))))))
                        elements))
         (realm (ctx-realm *ctx*)))
    (declare (ignorable realm))
    (lambda (env value)
      (if (and (js-array-p value) (array-iteration-pristine-p value))
          ;; read the elements directly
          (let ((i 0))
            (declare (fixnum i))
            (dolist (s steps)
              (ecase (car s)
                (:hole (incf i))
                (:element
                 (funcall (the function (cdr s)) env
                          (if (< i (js-array-length value))
                              (index-load value i)
                              :undefined))
                 (incf i))
                (:element-ref
                 (let ((place (funcall (the function (third s)) env)))
                   (funcall (the function (second s)) env place
                            (if (< i (js-array-length value))
                                (index-load value i)
                                :undefined)))
                 (incf i))
                ((:rest :rest-ref)
                 (let* ((place (and (eq (car s) :rest-ref) (funcall (the function (third s)) env)))
                        (n (js-array-length value))
                        (out (make-array (max 0 (- n i)))))
                   (loop for j from i below n
                         do (setf (svref out (- j i)) (index-load value j)))
                   (if (eq (car s) :rest-ref)
                       (funcall (the function (second s)) env place
                                (make-array-object (length out) out))
                       (funcall (the function (cdr s)) env
                                (make-array-object (length out) out))))))))
          (multiple-value-bind (iterator next) (get-iterator value nil site)
            (let ((done nil))
              (flet ((next-value ()
                       (if done
                           :undefined
                           (let ((ok nil))
                             ;; an error of the iterator itself: do not close it
                             (unwind-protect
                                  (multiple-value-bind (v d) (iterator-step iterator next)
                                    (setf ok t)
                                    (when d (setf done t))
                                    v)
                               (unless ok (setf done t)))))))
                (let ((depth *depth*)
                      (r (catch '%js-throw
                           (dolist (s steps nil)
                             (ecase (car s)
                               (:hole (next-value))
                               (:element
                                (funcall (the function (cdr s)) env (next-value)))
                               (:element-ref
                                (let ((place (funcall (the function (third s)) env)))
                                  (funcall (the function (second s)) env place (next-value))))
                               ((:rest :rest-ref)
                                (let ((place (and (eq (car s) :rest-ref)
                                                  (funcall (the function (third s)) env)))
                                      (out (make-array 4 :adjustable t :fill-pointer 0)))
                                  (loop
                                    (let ((v (next-value)))
                                      (when done (return))
                                      (vector-push-extend v out)))
                                  (let ((array (make-array-from-vector
                                                (coerce out 'simple-vector))))
                                    (if (eq (car s) :rest-ref)
                                        (funcall (the function (second s)) env place array)
                                        (funcall (the function (cdr s)) env array))))))))))
                  (cond ((eq r '%thrown)
                         (let ((e *exception*))
                           (setf *depth* depth)
                           (unless done (iterator-close-quietly iterator))
                           (js-throw e)))
                        ((not done) (iterator-close iterator))))))))
      value)))

(defun compile-object-pattern (pattern mode)
  (let* ((props (second pattern))
         (vm *vm*)
         (has-rest (some (lambda (p) (eq (car p) :rest)) props))
         (steps
           (mapcar
            (lambda (p)
              (if (eq (car p) :rest)
                  (cons :rest (compile-binding-pattern (second p) mode))
                  (let ((key (second p)))
                    (multiple-value-bind (bind place) (compile-pattern-element (third p) mode)
                      (if (consp key)
                          (list :computed (compile-expr (second key)) bind place)
                          (let ((k (string-to-key key)))
                            (list :static k (make-ic k) bind place)))))))
            props))
         (realm (ctx-realm *ctx*)))
    (lambda (env value)
      (when (or (eq value :undefined) (eq value :null))
        (throw-type-error "Cannot destructure '~A' as it is ~A."
                          (display value) (if (eq value :null) "null" "undefined")))
      (let ((seen '()))
        (dolist (s steps)
          (ecase (car s)
            (:static
             (destructuring-bind (key ic bind place) (cdr s)
               (when has-rest (push key seen))
               (if place
                   (let ((p (funcall (the function place) env)))
                     (funcall (the function bind) env p
                              (if (integerp key)
                                  (get-value value key)
                                  (ic-load ic value vm))))
                   (funcall (the function bind) env
                            (if (integerp key)
                                (get-value value key)
                                (ic-load ic value vm))))))
            (:computed
             (destructuring-bind (key-fn bind place) (cdr s)
               (let ((key (to-property-key (funcall (the function key-fn) env))))
                 (when has-rest (push key seen))
                 (if place
                     (let ((p (funcall (the function place) env)))
                       (funcall (the function bind) env p (get-value value key)))
                     (funcall (the function bind) env (get-value value key))))))
            (:rest
             (funcall (the function (cdr s)) env
                      (copy-data-properties
                       (%make-object (realm-object-shape realm) +no-slots+)
                       value seen))))))
      value)))
