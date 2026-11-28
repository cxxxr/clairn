;;;; The compiler, part 3: destructuring patterns.

(in-package :clairn.js)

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
           (let* ((o (funcall object env))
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

(defun compile-binding-pattern (pattern mode)
  "A (lambda (env value)) that binds or assigns VALUE to PATTERN.  MODE is
:init (the targets are bindings being initialized) or :assign."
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
         (:array-pattern (compile-array-pattern pattern mode))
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

(defun compile-array-pattern (pattern mode)
  (let* ((elements (second pattern))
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
          (multiple-value-bind (iterator next) (get-iterator value)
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
                (let* ((depth *depth*)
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
