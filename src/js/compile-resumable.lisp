;;;; The compiler, part 6: the bodies of generators and async functions.
;;;;
;;;; After lifting (lift.lisp), yield and await are statements.  A statement
;;;; that contains one is compiled to a resumable closure
;;;;
;;;;     (lambda (env k) ...)
;;;;
;;;; which returns the completion of the statement, like a direct statement
;;;; closure, when it ran to its end without suspending; or %SUSPEND, when
;;;; the coroutine suspended inside: then the rest of the statement runs
;;;; later, from the continuation saved in the coroutine, and finally calls
;;;; K with the completion.  A continuation returns %SUSPEND or %DONE.
;;;; Statements without yield are compiled directly, as everywhere else.
;;;;
;;;; There is no Lisp stack to keep across a suspension, so a loop that
;;;; suspends is re-entered through its continuation and runs on as a Lisp
;;;; loop: the stack does not grow with the iterations.  The handlers of
;;;; the try statements active at a suspension are kept in the coroutine;
;;;; the driver (CO-RUN) gives them the exceptions of the resumed code.

(defpackage :clairn/js/compile-resumable
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:*vm* #:+no-slots+ #:clo-env #:code #:code-async #:code-generator
                #:generator-continuation #:js-generator-p #:js-object-p #:key #:make-js-generator
                #:obj-shape #:realm #:realm-async-generator-prototype #:realm-generator-prototype
                #:vm #:vm-coroutine #:vm-depth #:vm-exception #:vm-max-depth #:vm-positions
                #:vm-receivers #:vm-stack)
  (:import-from :clairn/js/shapes #:root-shape)
  (:import-from :clairn/js/objects #:%js-throw #:%thrown #:call0 #:call1 #:get-method #:js-get
                #:js-throw #:js-try #:key-to-value)
  (:import-from :clairn/js/convert #:display #:js-strict-equal #:to-object #:truthy)
  (:import-from :clairn/js/function #:function-realm #:make-js-error-of #:throw-stack-overflow
                #:throw-type-error)
  (:import-from :clairn/js/iteration #:%done #:get-iterator #:iterator-close
                #:iterator-close-quietly #:make-iter-result)
  (:import-from :clairn/js/promise #:new-promise #:promise-resolve-value #:promise-then-native
                #:reject-promise #:resolve-promise)
  (:import-from :clairn/js/realm #:with-function-realm)
  (:import-from :clairn/js/scope #:scope #:scope-has-env #:scope-param-count #:scope-size)
  (:import-from :clairn/js/compile-core #:%return #:*cscope* #:*ctx* #:*labels* #:*pending-labels*
                #:compile-resumable-entry #:ctx-code #:ctx-realm #:ctx-ret #:label #:make-label
                #:scope-entry-actions #:sequence-closure #:with-compile-scope)
  (:import-from :clairn/js/compile-expr #:compile-expr)
  (:import-from :clairn/js/compile-pattern #:compile-binding-pattern #:iterable-site)
  (:import-from :clairn/js/compile-stmt #:%break #:%continue #:compile-for-head #:compile-stmt
                #:continue-markers #:for-in-key-present-p #:for-in-keys #:node-position
                #:noop-statement #:with-iteration-env)
  (:export #:%failed #:*suspend-memo* #:async-generator-enqueue #:async-step #:co-kind #:co-object
           #:co-ret #:compile-rstatements #:contains-suspend-in-list #:coroutine-p
           #:generator-resume #:make-body-starter #:make-coroutine))
(in-package :clairn/js/compile-resumable)

(defstruct (coroutine (:conc-name co-) (:constructor make-coroutine (kind)))
  kind                          ; :generator :async :async-generator
  (state :start)                ; :start :suspended :running :done
  (handlers nil)                ; the handlers of the active try statements, innermost first
  (resume nil)                  ; (lambda (mode value)): continues after the suspension;
                                ; MODE is :next, :throw or :return
  (suspend-kind :yield)         ; :yield or :await: why it is suspended
  (yielded :undefined)          ; the value given out by the suspension
  (ret nil)                     ; the return cell of the function
  (start nil)                   ; (lambda ()): runs the body from its beginning
  (object nil)                  ; the generator object, or the promise of an async function
  (queue nil)                   ; async generators: the pending requests
  (data nil))

(defmacro to-k (form k)
  "Give the result of FORM (a completion or %SUSPEND) to the continuation K."
  (let ((r (gensym)))
    `(let ((,r ,form))
       (if (eq ,r '%suspend) ,r (funcall (the function ,k) ,r)))))

(defmacro rcall (fn resumable env k)
  "Call the statement closure FN, resumable or direct."
  `(if ,resumable
       (funcall (the function ,fn) ,env ,k)
       (funcall (the function ,fn) ,env)))

(defun current-coroutine ()
  (vm-coroutine *vm*))

;;; ---- which statements suspend

(defvar *suspend-memo* nil)

(defun contains-suspend-p (node)
  (cond ((atom node) nil)
        ((not (keywordp (car node)))
         (loop for x on node
               do (when (atom x) (return nil))
                  (when (and (consp (car x)) (contains-suspend-p (car x))) (return t))))
        (t (case (car node)
             ((:%yield :%await) t)
             ((:function :num :str :id :regex :bigint :class) nil)
             (:for-of (or (fifth node) (contains-suspend-in-list (cdr node))))
             (t (multiple-value-bind (value found) (gethash node *suspend-memo*)
                  (if found
                      value
                      (setf (gethash node *suspend-memo*)
                            (contains-suspend-in-list (cdr node))))))))))

(defun contains-suspend-in-list (list)
  (loop for x on list
        do (when (atom x) (return nil))
           (when (and (consp (car x)) (contains-suspend-p (car x))) (return t))))

;;; ---- suspension points

(defun suspend-await (value on-value)
  "Suspend the running coroutine until the promise VALUE settles; then
ON-VALUE (lambda (v)) continues (and returns %SUSPEND or %DONE)."
  (let ((co (current-coroutine)))
    (setf (co-resume co)
          (lambda (mode v)
            (if (eq mode :next)
                (funcall (the function on-value) v)
                (js-throw v))))
    (setf (co-suspend-kind co) :await
          (co-yielded co) value)
    '%suspend))

(defun compile-await-statement (node)
  (destructuring-bind (target expr) (cdr node)
    (let ((value (compile-expr expr))
          (set (and target (compile-binding-pattern target :assign))))
      (declare (function value))
      (lambda (env k)
        (suspend-await (funcall value env)
                       (lambda (v)
                         (when set (funcall (the function set) env v))
                         (funcall (the function k) nil)))))))

(defun compile-yield-statement (node)
  (destructuring-bind (target expr delegate) (cdr node)
    (let ((value (if expr (compile-expr expr) (lambda (env) (declare (ignore env)) :undefined)))
          (set (and target (compile-binding-pattern target :assign)))
          (ret (ctx-ret *ctx*))
          (async (code-async (ctx-code *ctx*))))
      (declare (function value))
      (cond
        (delegate (compile-yield-star value set ret async
                                     (let ((p (node-position node))) (and p (list p)))))
        (async
         ;; in an async generator, yield awaits its operand first, and a
         ;; return() request awaits its value
         (lambda (env k)
           (suspend-await
            (funcall value env)
            (lambda (v)
              (let ((co (current-coroutine)))
                (setf (co-resume co)
                      (lambda (mode sent)
                        (ecase mode
                          (:next (when set (funcall (the function set) env sent))
                           (funcall (the function k) nil))
                          (:throw (js-throw sent))
                          (:return
                            (suspend-await sent
                                           (lambda (awaited)
                                             (setf (car ret) awaited)
                                             (funcall (the function k) '%return)))))))
                (setf (co-suspend-kind co) :yield
                      (co-yielded co) v)
                '%suspend)))))
        (t
         (lambda (env k)
           (let ((v (funcall value env))
                 (co (current-coroutine)))
             (setf (co-resume co)
                   (lambda (mode sent)
                     (ecase mode
                       (:next (when set (funcall (the function set) env sent))
                        (funcall (the function k) nil))
                       (:throw (js-throw sent))
                       (:return (setf (car ret) sent)
                        (funcall (the function k) '%return)))))
             (setf (co-suspend-kind co) :yield
                   (co-yielded co) v)
             '%suspend)))))))

(defun compile-yield-star (value set ret async &optional site)
  "yield* : delegate to another iterator."
  (declare (function value))
  (lambda (env k)
    (multiple-value-bind (iterator next) (get-iterator (funcall value env) async site)
      (let ((co (current-coroutine)))
        (labels ((handle-result (result mode sync)
                   ;; RESULT: what the inner iterator returned (awaited when
                   ;; async).  SYNC: we are still in the first call of the
                   ;; statement, which returns its completion; otherwise the
                   ;; completion goes to K.
                   (unless (js-object-p result)
                     (throw-type-error "Iterator result ~A is not an object" (display result)))
                   (cond ((truthy (js-get result (key "done")))
                          (let* ((v (js-get result (key "value")))
                                 (completion
                                   (cond ((eq mode :return) (setf (car ret) v) '%return)
                                         (t (when set (funcall (the function set) env v))
                                            nil))))
                            (if sync completion (funcall (the function k) completion))))
                         (async
                          (suspend-yield (js-get result (key "value"))))
                         (t (suspend-yield-raw result))))
                 (received (mode sent)
                   (ecase mode
                     (:next (step-with (call1 next iterator sent) :next nil))
                     (:throw
                      (let ((method (get-method iterator (key "throw"))))
                        (cond ((eq method :undefined)
                               (if async
                                   (let ((m (get-method iterator (key "return"))))
                                     (if (eq m :undefined)
                                         (throw-type-error "The iterator does not provide a 'throw' method")
                                         (suspend-await
                                          (call0 m iterator)
                                          (lambda (r)
                                            (declare (ignore r))
                                            (throw-type-error "The iterator does not provide a 'throw' method")))))
                                   (progn
                                     (iterator-close iterator)
                                     (throw-type-error "The iterator does not provide a 'throw' method"))))
                              (t (step-with (call1 method iterator sent) :throw nil)))))
                     (:return
                       (let ((method (get-method iterator (key "return"))))
                         (cond ((eq method :undefined)
                                (if async
                                    (suspend-await sent
                                                   (lambda (v)
                                                     (setf (car ret) v)
                                                     (funcall (the function k) '%return)))
                                    (progn (setf (car ret) sent)
                                           (funcall (the function k) '%return))))
                               (t (step-with (call1 method iterator sent) :return nil)))))))
                 (step-with (result mode sync)
                   (if async
                       (suspend-await result (lambda (r) (handle-result r mode nil)))
                       (handle-result result mode sync)))
                 (suspend-yield (v)
                   (setf (co-resume co) #'received
                         (co-suspend-kind co) :yield
                         (co-yielded co) v)
                   '%suspend)
                 (suspend-yield-raw (result)
                   ;; a sync generator passes the inner result object through
                   (setf (co-resume co) #'received
                         (co-suspend-kind co) :yield-raw
                         (co-yielded co) result)
                   '%suspend))
          (step-with (call1 next iterator :undefined) :next t))))))

;;; ---- statements

(defun compile-rstatements (stmts)
  "Two values: a closure for the statements STMTS and whether it is resumable."
  (let* ((compiled (loop for s in stmts
                         for (fn resumable) = (multiple-value-list (compile-rstmt s))
                         when fn collect (cons fn resumable)))
         (n (length compiled)))
    (if (notany #'cdr compiled)
        (values (sequence-closure (mapcar #'car compiled)) nil)
        (let ((fns (coerce (mapcar #'car compiled) 'simple-vector))
              (flags (coerce (mapcar #'cdr compiled) 'simple-vector)))
          (labels ((run-from (i env k)
                     (declare (fixnum i))
                     (loop
                       (when (>= i n) (return nil))
                       (let ((r (if (svref flags i)
                                    (let ((j (1+ i)))
                                      (funcall (the function (svref fns i)) env
                                               (lambda (c)
                                                 (if c
                                                     (funcall (the function k) c)
                                                     (to-k (run-from j env k) k)))))
                                    (funcall (the function (svref fns i)) env))))
                         (when r (return r)))
                       (incf i))))
            (values (lambda (env k) (run-from 0 env k)) t))))))

(defun compile-rsub (stmt)
  "Like COMPILE-RSTMT, never returning NIL for the closure."
  (multiple-value-bind (fn resumable) (compile-rstmt stmt)
    (if fn (values fn resumable) (values (noop-statement) nil))))

(defun compile-rstmt (node)
  "Two values: the closure of the statement NODE and whether it is
resumable (takes a continuation)."
  (if (not (contains-suspend-p node))
      (values (compile-stmt node) nil)
      (let ((mine *pending-labels*)
            (*pending-labels* nil))
        (ecase (car node)
          (:%await (values (compile-await-statement node) t))
          (:%yield (values (compile-yield-statement node) t))
          (:%stmts (compile-rstatements (second node)))
          (:block
           (let ((scope (third node)))
             (multiple-value-bind (body resumable)
                 (with-compile-scope (scope) (compile-rstatements (second node)))
               (values (wrap-rscope scope body resumable) t))))
          (:if
           (let ((test (compile-expr (second node))))
             (declare (function test))
             (multiple-value-bind (then then-r) (compile-rsub (third node))
               (multiple-value-bind (else else-r)
                   (if (fourth node) (compile-rsub (fourth node)) (values (noop-statement) nil))
                 (values (lambda (env k)
                           (if (truthy (funcall test env))
                               (rcall then then-r env k)
                               (rcall else else-r env k)))
                         t)))))
          (:labeled
           (let* ((label (make-label (second node)))
                  (*labels* (acons (second node) label *labels*))
                  (*pending-labels* (cons label mine)))
             (multiple-value-bind (body resumable) (compile-rsub (third node))
               (declare (ignore resumable))
               (values (lambda (env k)
                         (let ((r (funcall (the function body) env
                                           (lambda (c)
                                             (funcall (the function k) (if (eq c label) nil c))))))
                           (if (eq r label) nil r)))
                       t))))
          (:with
           (destructuring-bind (object body scope) (cdr node)
             (let ((o (compile-expr object)))
               (declare (function o))
               (multiple-value-bind (b resumable)
                   (with-compile-scope (scope) (compile-rsub body))
                 (let ((size (scope-size scope)))
                   (values (lambda (env k)
                             (let ((new (make-array size :initial-element :undefined)))
                               (setf (svref new 0) env
                                     (svref new 1) (to-object (funcall o env)))
                               (rcall b resumable new k)))
                           t))))))
          (:while
           (values (compile-rloop nil nil (second node) nil (third node) mine nil) t))
          (:do-while
           ;; do body while (test): the test is the "update" part
           (values (compile-rloop nil nil nil
                                  (list (list :if (list :unary "!" (third node))
                                              (list :break nil) nil))
                                  (second node) mine nil)
                   t))
          (:for
           (destructuring-bind (init test update body scope) (cdr node)
             (values (with-compile-scope (scope)
                       (compile-rloop (and init (list (if (eq (car init) :var)
                                                          init
                                                          (list :expr init))))
                                      nil test
                                      (and update (list (list :expr update)))
                                      body mine scope))
                     t)))
          (:%loop
           (destructuring-bind (init test-stmts test update-stmts body) (cdr node)
             (values (compile-rloop init test-stmts test update-stmts body mine nil) t)))
          (:for-in (values (compile-rfor-in node mine) t))
          (:for-of (values (compile-rfor-of node mine) t))
          (:try (values (compile-rtry node) t))
          (:switch (values (compile-rswitch node) t))
          (:export-declaration (compile-rstmt (second node)))))))

(defun wrap-rscope (scope body resumable)
  (if (null scope)
      (if resumable body (lambda (env k) (declare (ignore k)) (funcall (the function body) env)))
      (let ((actions (let ((*cscope* scope)) (scope-entry-actions scope)))
            (size (scope-size scope))
            (has-env (scope-has-env scope)))
        (lambda (env k)
          (let ((e (if has-env
                       (let ((new (make-array size :initial-element :undefined)))
                         (setf (svref new 0) env)
                         new)
                       env)))
            (when actions (funcall (the function actions) e))
            (rcall body resumable e k))))))

;;; ---- loops

(defmacro classify-body-completion (c markers)
  "NIL when the loop goes on after the completion C of its body; otherwise
a cons (exit . completion-of-the-loop)."
  `(cond ((null ,c) nil)
         ((eq ,c '%continue) nil)
         ((eq ,c '%break) '(t))
         ((and ,markers (member ,c ,markers)) nil)
         (t (cons t ,c))))

(defun compile-rloop (init test-stmts test update-stmts body labels scope)
  "The general loop: INIT statements, then repeatedly TEST-STMTS, the
expression TEST, BODY, UPDATE-STMTS.  SCOPE is the scope of a for
statement with let declarations (already the compile scope) or NIL."
  (let ((markers (continue-markers labels))
        (test-fn (and test (compile-expr test)))
        (per-iteration (and scope (scope-has-env scope)))
        (size (if scope (scope-size scope) 0))
        (actions (and scope (scope-entry-actions scope))))
    (multiple-value-bind (init-fn init-r) (compile-rstatements init)
      (multiple-value-bind (pre-fn pre-r) (compile-rstatements test-stmts)
        (multiple-value-bind (update-fn update-r) (compile-rstatements update-stmts)
          (multiple-value-bind (body-fn body-r) (compile-rsub body)
            (let ((has-pre (and test-stmts t))
                  (has-update (and update-stmts t)))
              (lambda (env k)
                (let ((e (if per-iteration
                             (let ((new (make-array size :initial-element :undefined)))
                               (setf (svref new 0) env)
                               new)
                             env)))
                  (when actions (funcall (the function actions) e))
                  (labels ((run (phase)
                             ;; returns the completion of the loop, or %SUSPEND
                             (declare (fixnum phase))
                             (loop
                               (case phase
                                 (0 (when has-pre
                                      (let ((r (rcall pre-fn pre-r e #'after-pre)))
                                        (when r (return r))))
                                  (setf phase 1))
                                 (1 (when (and test-fn
                                               (not (truthy (funcall (the function test-fn) e))))
                                      (return nil))
                                  (let ((r (rcall body-fn body-r e #'after-body)))
                                    (when (eq r '%suspend) (return r))
                                    (let ((x (classify-body-completion r markers)))
                                      (when x (return (cdr x)))))
                                  (setf phase 2))
                                 (t (when per-iteration (setf e (copy-seq e)))
                                  (when has-update
                                    (let ((r (rcall update-fn update-r e #'after-update)))
                                      (when r (return (if (eq r '%break) nil r)))))
                                  (setf phase 0)))))
                           (after-pre (c)
                             (if c (funcall (the function k) c) (to-k (run 1) k)))
                           (after-body (c)
                             (let ((x (classify-body-completion c markers)))
                               (if x
                                   (funcall (the function k) (cdr x))
                                   (to-k (run 2) k))))
                           (after-update (c)
                             (cond ((eq c '%break) (funcall (the function k) nil))
                                   (c (funcall (the function k) c))
                                   (t (to-k (run 0) k)))))
                    (let ((c (rcall init-fn init-r e
                                    (lambda (c)
                                      (if c (funcall (the function k) c) (to-k (run 0) k))))))
                      (if c c (run 0)))))))))))))

(defun compile-rfor-in (node labels)
  (destructuring-bind (left right body scope) (cdr node)
    (let ((markers (continue-markers labels))
          (right-fn (with-compile-scope (scope) (compile-expr right)))
          (bind (with-compile-scope (scope) (compile-for-head left scope)))
          (size (if scope (scope-size scope) 0))
          (actions (and scope (with-compile-scope (scope) (scope-entry-actions scope)))))
      (declare (function right-fn bind))
      (multiple-value-bind (body-fn body-r) (with-compile-scope (scope) (compile-rsub body))
        (lambda (env k)
          (let* ((value (with-iteration-env (e env scope size actions) (funcall right-fn e)))
                 (keys (for-in-keys value))
                 (object (if keys (to-object value) nil)))
            (labels ((run ()
                       (loop
                         (when (null keys) (return nil))
                         (let ((key (pop keys)))
                           (when (for-in-key-present-p object key)
                             (with-iteration-env (e env scope size actions)
                               (funcall bind e (key-to-value key))
                               (let ((r (rcall body-fn body-r e #'after-body)))
                                 (when (eq r '%suspend) (return r))
                                 (let ((x (classify-body-completion r markers)))
                                   (when x (return (cdr x))))))))))
                     (after-body (c)
                       (let ((x (classify-body-completion c markers)))
                         (if x
                             (funcall (the function k) (cdr x))
                             (to-k (run) k)))))
              (run))))))))

(defun compile-rfor-of (node labels)
  (destructuring-bind (left right body await scope) (cdr node)
    (let ((markers (continue-markers labels))
          (right-fn (with-compile-scope (scope) (compile-expr right)))
          (site (iterable-site right))
          (bind (with-compile-scope (scope) (compile-for-head left scope)))
          (size (if scope (scope-size scope) 0))
          (actions (and scope (with-compile-scope (scope) (scope-entry-actions scope))))
          (vm *vm*))
      (declare (function right-fn bind))
      (multiple-value-bind (body-fn body-r) (with-compile-scope (scope) (compile-rsub body))
        (lambda (env k)
          (let ((iterable (with-iteration-env (e env scope size actions) (funcall right-fn e)))
                (co (current-coroutine)))
            (multiple-value-bind (iterator next) (get-iterator iterable await site)
              (let ((saved (co-handlers co)))
                (labels ((close-then (c)
                           ;; the loop ends with the abrupt completion C: close the iterator
                           (if await
                               (let ((method (get-method iterator (key "return"))))
                                 (if (eq method :undefined)
                                     c
                                     (suspend-await
                                      (call0 method iterator)
                                      (lambda (r)
                                        (unless (js-object-p r)
                                          (throw-type-error "Iterator result ~A is not an object"
                                                            (display r)))
                                        (funcall (the function k) c)))))
                               (progn (iterator-close iterator) c)))
                         (on-throw (exception)
                           ;; the body threw while it was resumed
                           (setf (co-handlers co) saved)
                           (if await
                               (let ((method (js-try (get-method iterator (key "return"))
                                                     (e) (declare (ignore e)) :undefined)))
                                 (if (eq method :undefined)
                                     (js-throw exception)
                                     (let ((result (js-try (call0 method iterator)
                                                           (e) (declare (ignore e)) '%failed)))
                                       (if (eq result '%failed)
                                           (js-throw exception)
                                           (progn
                                             ;; wait for it, then rethrow whatever happens
                                             (let ((co (current-coroutine)))
                                               (setf (co-resume co)
                                                     (lambda (mode v)
                                                       (declare (ignore mode v))
                                                       (js-throw exception)))
                                               (setf (co-suspend-kind co) :await
                                                     (co-yielded co) result)
                                               '%suspend))))))
                               (progn (iterator-close-quietly iterator)
                                      (js-throw exception))))
                         (with-result (result)
                           ;; one step: :continue, a completion of the loop, or %SUSPEND
                           (unless (js-object-p result)
                             (throw-type-error "Iterator result ~A is not an object"
                                               (display result)))
                           (if (truthy (js-get result (key "done")))
                               nil
                               (let ((value (js-get result (key "value"))))
                                 (setf (co-handlers co) (cons #'on-throw saved))
                                 (let ((depth (vm-depth vm))
                                       (r (catch '%js-throw
                                            (with-iteration-env (e env scope size actions)
                                              (funcall bind e value)
                                              (rcall body-fn body-r e #'after-body)))))
                                   (cond ((eq r '%thrown)
                                          (let ((exception (vm-exception vm)))
                                            (setf (vm-depth vm) depth)
                                            (on-throw exception)))
                                         ((eq r '%suspend) r)
                                         (t
                                          (setf (co-handlers co) saved)
                                          (let ((x (classify-body-completion r markers)))
                                            (cond ((null x) :continue)
                                                  ((null (cdr x)) (close-then nil))
                                                  (t (close-then (cdr x)))))))))))
                         (run ()
                           (loop
                             (let ((result (call0 next iterator)))
                               (if await
                                   (return
                                     (suspend-await
                                      result
                                      (lambda (r)
                                        (let ((x (with-result r)))
                                          (cond ((eq x :continue) (to-k (run) k))
                                                ((eq x '%suspend) x)
                                                (t (funcall (the function k) x)))))))
                                   (let ((x (with-result result)))
                                     (unless (eq x :continue) (return x)))))))
                         (after-body (c)
                           (setf (co-handlers co) saved)
                           (let ((x (classify-body-completion c markers)))
                             (cond ((null x) (to-k (run) k))
                                   (t (to-k (close-then (cdr x)) k))))))
                  (run))))))))))

;;; ---- try

(defun compile-rcatch-clause (handler catch-scope)
  "Two values: a (lambda (env exception k)) and whether it is resumable
 (when not, it is a (lambda (env exception)))."
  (with-compile-scope (catch-scope)
    (let* ((param (car handler))
           (bind (and param (compile-binding-pattern param :init)))
           (size (scope-size catch-scope))
           (has-env (scope-has-env catch-scope))
           (actions (scope-entry-actions catch-scope)))
      (multiple-value-bind (body resumable) (compile-rstatements (cdr handler))
        (values
         (lambda (env exception k)
           (let ((e (if has-env
                        (let ((new (make-array size :initial-element :undefined)))
                          (setf (svref new 0) env)
                          new)
                        env)))
             (when actions (funcall (the function actions) e))
             (when bind (funcall (the function bind) e exception))
             (rcall body resumable e k)))
         t)))))

(defun compile-rtry (node)
  (destructuring-bind (block handler finalizer block-scope catch-scope finally-scope) (cdr node)
    (let ((ret (ctx-ret *ctx*))
          (vm *vm*))
      (multiple-value-bind (block-fn block-r)
          (with-compile-scope (block-scope) (compile-rstatements block))
        (let ((block-fn (wrap-rscope block-scope block-fn block-r))
              (catch-fn (and handler (compile-rcatch-clause handler catch-scope))))
          (multiple-value-bind (finally-fn finally-r)
              (if finalizer
                  (with-compile-scope (finally-scope) (compile-rstatements (cdr finalizer)))
                  (values nil nil))
            (let ((finally-fn (and finally-fn (wrap-rscope finally-scope finally-fn finally-r))))
              (lambda (env k)
                (let* ((co (current-coroutine))
                       (saved (co-handlers co)))
                  (labels ((do-finally (c)
                             ;; after the try block or the catch clause completed with C
                             (if (null finally-fn)
                                 c
                                 (let* ((saved-ret (car ret))
                                        (r (funcall (the function finally-fn) env
                                                    (lambda (fc)
                                                      (funcall (the function k)
                                                               (or fc
                                                                   (progn (setf (car ret) saved-ret)
                                                                          c)))))))
                                   (cond ((eq r '%suspend) r)
                                         (r r)
                                         (t (setf (car ret) saved-ret) c)))))
                           (do-finally-throw (exception)
                             (if (null finally-fn)
                                 (js-throw exception)
                                 (let ((r (funcall (the function finally-fn) env
                                                   (lambda (fc)
                                                     (if fc
                                                         (funcall (the function k) fc)
                                                         (js-throw exception))))))
                                   (cond ((eq r '%suspend) r)
                                         (r r)
                                         (t (js-throw exception))))))
                           (do-catch (exception)
                             (when finally-fn
                               (setf (co-handlers co)
                                     (cons (lambda (e2)
                                             (setf (co-handlers co) saved)
                                             (to-k (do-finally-throw e2) k))
                                           saved)))
                             (let ((depth (vm-depth vm))
                                   (r (catch '%js-throw
                                        (funcall (the function catch-fn) env exception
                                                 (lambda (c)
                                                   (setf (co-handlers co) saved)
                                                   (to-k (do-finally c) k))))))
                               (cond ((eq r '%thrown)
                                      (let ((e2 (vm-exception vm)))
                                        (setf (vm-depth vm) depth)
                                        (setf (co-handlers co) saved)
                                        (do-finally-throw e2)))
                                     ((eq r '%suspend) r)
                                     (t (setf (co-handlers co) saved)
                                        (do-finally r)))))
                           (on-throw (exception)
                             (setf (co-handlers co) saved)
                             (if catch-fn (do-catch exception) (do-finally-throw exception))))
                    (setf (co-handlers co)
                          (cons (lambda (e) (to-k (on-throw e) k)) saved))
                    (let ((depth (vm-depth vm))
                          (r (catch '%js-throw
                               (funcall (the function block-fn) env
                                        (lambda (c)
                                          (setf (co-handlers co) saved)
                                          (to-k (do-finally c) k))))))
                      (cond ((eq r '%thrown)
                             (let ((exception (vm-exception vm)))
                               (setf (vm-depth vm) depth)
                               (on-throw exception)))
                            ((eq r '%suspend) r)
                            (t (setf (co-handlers co) saved)
                               (do-finally r))))))))))))))

;;; ---- switch

(defun compile-rswitch (node)
  (destructuring-bind (discriminant cases scope) (cdr node)
    (let* ((disc (compile-expr discriminant))
           (n (length cases))
           (tests (make-array n))
           (bodies (make-array n))
           (flags (make-array n))
           (default nil))
      (declare (function disc))
      (with-compile-scope (scope)
        (let ((i 0))
          (dolist (c cases)
            (setf (svref tests i) (and (car c) (compile-expr (car c))))
            (unless (car c) (setf default i))
            (multiple-value-bind (fn resumable) (compile-rstatements (cdr c))
              (setf (svref bodies i) fn (svref flags i) resumable))
            (incf i))))
      (let ((actions (and scope (with-compile-scope (scope) (scope-entry-actions scope))))
            (size (if scope (scope-size scope) 0))
            (has-env (and scope (scope-has-env scope))))
        (lambda (env k)
          (let ((value (funcall disc env))
                (e (if has-env
                       (let ((new (make-array size :initial-element :undefined)))
                         (setf (svref new 0) env)
                         new)
                       env))
                (start nil))
            (when actions (funcall (the function actions) e))
            (dotimes (i n)
              (let ((test (svref tests i)))
                (when (and test (js-strict-equal value (funcall (the function test) e)))
                  (setf start i)
                  (return))))
            (unless start (setf start default))
            (labels ((run-from (i)
                       (declare (fixnum i))
                       (loop
                         (when (>= i n) (return nil))
                         (let ((r (if (svref flags i)
                                      (let ((j (1+ i)))
                                        (funcall (the function (svref bodies i)) e
                                                 (lambda (c)
                                                   (cond ((eq c '%break)
                                                          (funcall (the function k) nil))
                                                         (c (funcall (the function k) c))
                                                         (t (to-k (run-from j) k))))))
                                      (funcall (the function (svref bodies i)) e))))
                           (cond ((eq r '%break) (return nil))
                                 (r (return r))))
                         (incf i))))
              (if start (run-from start) nil))))))))

;;; ---- the driver

(defun co-run (co thunk)
  "Run THUNK, which starts or continues the coroutine CO, until the
coroutine suspends or ends.  Two values: :suspend and the value given out;
:return and the value; or :throw and the exception."
  (let* ((vm *vm*)
         (outer (vm-coroutine vm))
         (depth (vm-depth vm)))
    (when (>= depth (vm-max-depth vm)) (throw-stack-overflow))
    (setf (vm-depth vm) (1+ depth))
    (setf (svref (vm-stack vm) (1+ depth)) (co-object co)
          (svref (vm-positions vm) (1+ depth)) nil
          (svref (vm-receivers vm) (1+ depth)) :undefined)
    (setf (vm-coroutine vm) co
          (co-state co) :running)
    (loop
      (let ((r (catch '%js-throw (funcall (the function thunk)))))
        (cond ((eq r '%thrown)
               (let ((exception (vm-exception vm))
                     (handler (pop (co-handlers co))))
                 (setf (vm-depth vm) (1+ depth))
                 (cond (handler
                        (setf thunk (lambda () (funcall (the function handler) exception))))
                       (t
                        (setf (co-state co) :done
                              (vm-coroutine vm) outer
                              (vm-depth vm) depth)
                        (return (values :throw exception))))))
              ((eq r '%suspend)
               (setf (co-state co) :suspended
                     (vm-coroutine vm) outer
                     (vm-depth vm) depth)
               (return (values :suspend (co-yielded co))))
              (t
               ;; %DONE: the continuation of the body ran
               (setf (co-state co) :done
                     (vm-coroutine vm) outer
                     (vm-depth vm) depth)
               (return (values :return (co-yielded co)))))))))

(defun make-body-starter (co body resumable env ret)
  "The thunk that runs the BODY of the function of the coroutine CO."
  (flet ((finish (c)
           (setf (co-yielded co) (if (eq c '%return) (car ret) :undefined))
           '%done))
    (lambda ()
      (if resumable
          (let ((r (funcall (the function body) env #'finish)))
            (if (eq r '%suspend) r (finish r)))
          (finish (funcall (the function body) env))))))

;;; ---- generators

(defun generator-resume (generator mode value)
  "The next, throw and return methods of generator objects."
  (let ((co (generator-continuation generator)))
    (case (co-state co)
      (:running (throw-type-error "Generator is already running"))
      (:done
       (ecase mode
         (:next (make-iter-result :undefined t))
         (:return (make-iter-result value t))
         (:throw (js-throw value))))
      (:start
       (ecase mode
         (:next (generator-step co (co-start co)))
         (:return (setf (co-state co) :done) (make-iter-result value t))
         (:throw (setf (co-state co) :done) (js-throw value))))
      (t
       (let ((resume (co-resume co)))
         (generator-step co (lambda () (funcall (the function resume) mode value))))))))

(defun generator-step (co thunk)
  (multiple-value-bind (status value) (co-run co thunk)
    (ecase status
      (:suspend (if (eq (co-suspend-kind co) :yield-raw)
                    value
                    (make-iter-result value nil)))
      (:return (make-iter-result value t))
      (:throw (js-throw value)))))

(defun make-generator-object (fn co)
  (let* ((proto (let ((p (js-get fn (key "prototype"))))
                  (if (js-object-p p) p (realm-generator-prototype (function-realm fn)))))
         (g (make-js-generator :shape (root-shape proto) :slots +no-slots+)))
    (setf (generator-continuation g) co
          (co-object co) g)
    g))

;;; ---- async functions

(defun async-step (co thunk)
  "Run the async function of CO until its next await, and arrange for it to
continue when the awaited promise settles."
  (multiple-value-bind (status value) (co-run co thunk)
    (ecase status
      (:return (resolve-promise (co-object co) value))
      (:throw (reject-promise (co-object co) value))
      (:suspend (await-then co value #'async-step)))))

(defun await-then (co value step)
  "Continue the coroutine CO through STEP when VALUE settles."
  (let ((promise (js-try (promise-resolve-value value)
                         (e)
                         ;; getting `constructor` of a promise can throw
                         (let ((p (new-promise)))
                           (reject-promise p e)
                           p))))
    (promise-then-native
     promise
     (lambda (v)
       (let ((resume (co-resume co)))
         (funcall (the function step) co (lambda () (funcall (the function resume) :next v)))))
     (lambda (e)
       (let ((resume (co-resume co)))
         (funcall (the function step) co (lambda () (funcall (the function resume) :throw e))))))))

;;; ---- async generators

(defstruct (async-request (:constructor make-async-request (mode value promise)))
  mode value promise)

(defun async-generator-enqueue (generator mode value)
  "The next, throw and return methods of async generator objects."
  (let ((promise (new-promise)))
    (if (not (and (js-generator-p generator)
                  (coroutine-p (generator-continuation generator))
                  (eq (co-kind (generator-continuation generator)) :async-generator)))
        (reject-promise promise (make-js-error-of :type-error "not an async generator"))
        (let ((co (generator-continuation generator)))
          (setf (co-queue co)
                (nconc (co-queue co) (list (make-async-request mode value promise))))
          (unless (member (co-state co) '(:running :awaiting-return))
            (when (or (not (eq (co-state co) :suspended))
                      (not (eq (co-suspend-kind co) :await)))
              (async-generator-drain co)))))
    promise))

(defun async-generator-settle (co status value)
  "Settle the oldest request of CO."
  (let ((request (pop (co-queue co))))
    (when request
      (if (eq status :throw)
          (reject-promise (async-request-promise request) value)
          (resolve-promise (async-request-promise request)
                           (make-iter-result value (eq status :return)))))))

(defun async-generator-drain (co)
  "Serve the requests of CO while it can run."
  (loop
    (let ((request (first (co-queue co))))
      (when (null request) (return))
      (let ((mode (async-request-mode request))
            (value (async-request-value request)))
        (case (co-state co)
          (:done
           (ecase mode
             (:next (async-generator-settle co :return :undefined))
             (:throw (async-generator-settle co :throw value))
             (:return
               ;; await the value, then settle
               (setf (co-state co) :awaiting-return)
               (let ((promise (js-try (promise-resolve-value value)
                                      (e) (let ((p (new-promise))) (reject-promise p e) p))))
                 (promise-then-native
                  promise
                  (lambda (v)
                    (setf (co-state co) :done)
                    (async-generator-settle co :return v)
                    (async-generator-drain co))
                  (lambda (e)
                    (setf (co-state co) :done)
                    (async-generator-settle co :throw e)
                    (async-generator-drain co))))
               (return))))
          (:start
           (ecase mode
             (:next (async-generator-step co (co-start co)) (return))
             (:throw (setf (co-state co) :done))
             (:return (setf (co-state co) :done))))
          (:suspended
           (let ((resume (co-resume co)))
             (async-generator-step co (lambda () (funcall (the function resume) mode value))))
           (return))
          (t (return)))))))

(defun async-generator-step (co thunk)
  (multiple-value-bind (status value) (co-run co thunk)
    (ecase status
      (:return (async-generator-settle co :return value)
       (async-generator-drain co))
      (:throw (async-generator-settle co :throw value)
       (async-generator-drain co))
      (:suspend
       (if (eq (co-suspend-kind co) :await)
           (await-then co value #'async-generator-step)
           (progn
             (async-generator-settle co :yield value)
             (async-generator-drain co)))))))

;;; ---- the entries of generators and async functions

(defun compile-resumable-entry (code scope prologue body)
  (let* ((size (scope-size scope))
         (nparams (scope-param-count scope))
         (ret (ctx-ret *ctx*))
         (*suspend-memo* (make-hash-table :test 'eq))
         (generator (code-generator code))
         (async (code-async code))
         (vm *vm*)
         (realm (ctx-realm *ctx*)))
    (multiple-value-bind (body-fn resumable) (compile-rstatements body)
      (flet ((make-env (fn this argc a0 a1 a2 a3 rest)
               (let ((env (make-array size :initial-element :undefined)))
                 (setf (svref env 0) (clo-env fn))
                 (when (> nparams 0) (setf (svref env 1) a0))
                 (when (> nparams 1) (setf (svref env 2) a1))
                 (when (> nparams 2) (setf (svref env 3) a2))
                 (when (> nparams 3) (setf (svref env 4) a3))
                 (when prologue
                   (funcall (the function prologue) env fn this argc a0 a1 a2 a3 rest))
                 env)))
        (cond
          ((and generator async)
           (lambda (fn this argc a0 a1 a2 a3 rest)
            (with-function-realm (vm realm)
             (let* ((env (make-env fn this argc a0 a1 a2 a3 rest))
                    (co (make-coroutine :async-generator))
                    (g (make-generator-object fn co)))
               (declare (ignorable g))
               (let ((proto (js-get fn (key "prototype"))))
                 (unless (js-object-p proto)
                   (setf (obj-shape g)
                         (root-shape (realm-async-generator-prototype (function-realm fn))))))
               (setf (co-ret co) ret
                     (co-start co) (make-body-starter co body-fn resumable env ret))
               g))))
          (generator
           (lambda (fn this argc a0 a1 a2 a3 rest)
            (with-function-realm (vm realm)
             (let* ((env (make-env fn this argc a0 a1 a2 a3 rest))
                    (co (make-coroutine :generator))
                    (g (make-generator-object fn co)))
               (setf (co-ret co) ret
                     (co-start co) (make-body-starter co body-fn resumable env ret))
               g))))
          (t
           (lambda (fn this argc a0 a1 a2 a3 rest)
            (with-function-realm (vm realm)
             (let ((promise (new-promise))
                   (co (make-coroutine :async))
                   (depth (vm-depth vm))
                   (env (catch '%js-throw (make-env fn this argc a0 a1 a2 a3 rest))))
               (setf (co-object co) promise
                     (co-ret co) ret)
               (cond ((eq env '%thrown)
                      (setf (vm-depth vm) depth)
                      (reject-promise promise (vm-exception vm)))
                     (t
                      (async-step co (make-body-starter co body-fn resumable env ret))))
               promise)))))))))
