;;;; Built-ins: the Promise constructor and its methods, on top of the core
;;;; in promise.lisp (states, reactions as Lisp closures, microtasks).
;;;;
;;;; A promise capability is three values here: the promise, its resolve
;;;; function and its reject function (function objects).  When the
;;;; constructor is the intrinsic Promise nothing of NewPromiseCapability is
;;;; observable, so the promise and its resolving functions are made directly;
;;;; `then` goes further and, for the intrinsic constructor, makes no
;;;; function object at all.

(defpackage :clairn/js/builtins-promise
  (:use :cl :clairn/util)
  (:import-from :clairn/js/types #:*realm* #:*symbol-species* #:*symbol-to-string-tag*
                #:+attr-configurable+ #:+attr-hidden+ #:intrinsic #:js-object-p #:js-promise-p
                #:key #:realm #:realm-aggregate-error-prototype #:realm-promise-constructor
                #:realm-promise-prototype)
  (:import-from :clairn/js/shapes #:make-array-from-vector #:make-object #:put)
  (:import-from :clairn/js/objects #:call0 #:call1 #:call2 #:callable-p #:constructor-p
                #:create-data-property-or-throw #:define-data-property #:js-get #:js-throw #:js-try)
  (:import-from :clairn/js/convert #:display #:get-value #:truthy)
  (:import-from :clairn/js/function #:%construct #:&args #:&fn #:apply-vector #:defgetter
                #:defnative #:display-callee #:get-prototype-from-constructor #:make-error-object
                #:make-native-constructor #:make-native-function #:native #:species-constructor
                #:throw-type-error)
  (:import-from :clairn/js/iteration #:get-iterator #:iterator-close-quietly)
  (:import-from :clairn/js/promise #:make-resolving-functions #:new-promise #:promise-then-native
                #:reject-promise #:resolve-promise)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer))
(in-package :clairn/js/builtins-promise)

(defun promise-capability (constructor)
  "NewPromiseCapability: three values, the promise and its resolve and
reject functions."
  (cond
    ((eq constructor (realm-promise-constructor *realm*))
     (let ((promise (new-promise)))
       (multiple-value-bind (resolve reject) (make-resolving-functions promise)
         (values promise resolve reject))))
    ((not (constructor-p constructor))
     (throw-type-error "~A is not a constructor" (display-callee constructor)))
    (t
     (let* ((resolve :undefined)
            (reject :undefined)
            (executor (make-native-function
                       "" 2
                       (native (this res rej)
                         (unless (eq resolve :undefined)
                           (throw-type-error "Promise executor has already been invoked with non-undefined arguments"))
                         (unless (eq reject :undefined)
                           (throw-type-error "Promise executor has already been invoked with non-undefined arguments"))
                         (setf resolve res
                               reject rej)
                         :undefined)))
            (promise (%construct constructor constructor 1 executor)))
       (unless (callable-p resolve)
         (throw-type-error "Promise resolve or reject function is not callable"))
       (unless (callable-p reject)
         (throw-type-error "Promise resolve or reject function is not callable"))
       (values promise resolve reject)))))

(defun promise-resolve (constructor value)
  "PromiseResolve(C, x)."
  (cond ((and (js-promise-p value)
              (eq (js-get value (key "constructor")) constructor))
         value)
        ((eq constructor (realm-promise-constructor *realm*))
         (let ((promise (new-promise)))
           (resolve-promise promise value)
           promise))
        (t
         (multiple-value-bind (promise resolve) (promise-capability constructor)
           (call1 resolve :undefined value)
           promise))))

(defun run-promise-reaction (handler argument resolve reject rejected)
  "The body of a PromiseReactionJob whose capability is the functions
RESOLVE and REJECT."
  (let ((threw rejected)
        (result argument))
    (when (callable-p handler)
      (setf threw nil)
      (setf result (js-try (call1 handler :undefined argument)
                           (e) (progn (setf threw t) e))))
    (if threw
        (call1 reject :undefined result)
        (call1 resolve :undefined result))))

(defun promise-then (promise on-fulfilled on-rejected)
  "Promise.prototype.then for the promise object PROMISE."
  (let* ((intrinsic (realm-promise-constructor *realm*))
         (constructor (species-constructor promise intrinsic)))
    (if (eq constructor intrinsic)
        ;; the derived promise is an ordinary one: no capability, no functions
        (let ((derived (new-promise)))
          (promise-then-native
           promise
           (if (callable-p on-fulfilled)
               (lambda (value)
                 (let* ((threw nil)
                        (result (js-try (call1 on-fulfilled :undefined value)
                                        (e) (progn (setf threw t) e))))
                   (if threw
                       (reject-promise derived result)
                       (resolve-promise derived result))))
               (lambda (value) (resolve-promise derived value)))
           (if (callable-p on-rejected)
               (lambda (reason)
                 (let* ((threw nil)
                        (result (js-try (call1 on-rejected :undefined reason)
                                        (e) (progn (setf threw t) e))))
                   (if threw
                       (reject-promise derived result)
                       (resolve-promise derived result))))
               (lambda (reason) (reject-promise derived reason))))
          derived)
        (multiple-value-bind (derived resolve reject) (promise-capability constructor)
          (promise-then-native
           promise
           (lambda (value) (run-promise-reaction on-fulfilled value resolve reject nil))
           (lambda (reason) (run-promise-reaction on-rejected reason resolve reject t)))
          derived))))

(defun invoke-then (value on-fulfilled &optional (on-rejected nil two))
  "Invoke(value, \"then\", ...)."
  (let ((then (get-value value (key "then"))))
    (if two
        (call2 then value on-fulfilled on-rejected)
        (call1 then value on-fulfilled))))

(defun make-aggregate-error (errors)
  (let ((e (make-error-object (realm-aggregate-error-prototype *realm*)
                              "All promises were rejected")))
    (define-data-property e (key "errors") (make-array-from-vector errors) +attr-hidden+)
    e))

(defun promise-combinator (constructor iterable perform)
  "The common part of Promise.all, allSettled, any and race.  PERFORM is
called with the constructor, its resolve method, a function that steps the
iterator (two values: the value and whether it is done), and the capability;
it returns the result."
  (multiple-value-bind (promise resolve reject) (promise-capability constructor)
    (let ((done nil)
          (iterator nil))
      (js-try
       (let ((promise-resolve (js-get constructor (key "resolve"))))
         (unless (callable-p promise-resolve)
           (throw-type-error "Promise resolve or reject function is not callable"))
         (multiple-value-bind (it next) (get-iterator iterable)
           (setf iterator it)
           (funcall perform constructor promise-resolve
                    (lambda ()
                      ;; IteratorStepValue: the iterator counts as done as
                      ;; soon as it fails
                      (setf done t)
                      (let ((result (call0 next it)))
                        (unless (js-object-p result)
                          (throw-type-error "Iterator result ~A is not an object" (display result)))
                        (if (truthy (js-get result (key "done")))
                            (values :undefined t)
                            (let ((value (js-get result (key "value"))))
                              (setf done nil)
                              (values value nil)))))
                    promise resolve reject)))
       (e)
       (progn
         (when (and iterator (not done))
           (iterator-close-quietly iterator))
         (call1 reject :undefined e)
         promise)))))

(defmacro define-promise-combinator (constructor name
                                     (c promise-resolve step promise resolve reject)
                                     &body body)
  `(defnative ,constructor ,name 1 (this iterable)
     (promise-combinator
      this iterable
      (lambda (,c ,promise-resolve ,step ,promise ,resolve ,reject)
        (declare (ignorable ,c ,promise-resolve ,promise ,resolve ,reject)
                 (function ,step))
        ,@body))))

(define-realm-initializer init-promise (realm)
  (let* ((proto (realm-promise-prototype realm))
         (ctor (make-native-constructor
                "Promise" 1
                (native (new-target executor &fn fn)
                  (when (eq new-target :undefined)
                    (throw-type-error "Promise constructor cannot be invoked without 'new'"))
                  (unless (callable-p executor)
                    (throw-type-error "Promise resolver ~A is not a function" (display executor)))
                  (let ((promise (if (eq new-target fn)
                                     (new-promise)
                                     (new-promise (get-prototype-from-constructor new-target :promise)))))
                    (multiple-value-bind (resolve reject) (make-resolving-functions promise)
                      (js-try (call2 executor :undefined resolve reject)
                              (e) (call1 reject :undefined e)))
                    promise))
                proto)))
    (setf (realm-promise-constructor realm) ctor
          (intrinsic :promise realm) ctor)
    (defglobal "Promise" ctor)
    (defgetter ctor *symbol-species* (this) this)
    (put proto *symbol-to-string-tag* "Promise" +attr-configurable+)

    ;; ---- Promise.prototype
    (setf (intrinsic :promise-then realm)
          (defnative proto "then" 2 (this on-fulfilled on-rejected)
            (unless (js-promise-p this)
              (throw-type-error "Method Promise.prototype.then called on incompatible receiver ~A"
                                (display this)))
            (promise-then this on-fulfilled on-rejected)))
    (defnative proto "catch" 1 (this on-rejected)
      (invoke-then this :undefined on-rejected))
    (defnative proto "finally" 1 (this on-finally)
      (unless (js-object-p this)
        (throw-type-error "Method Promise.prototype.finally called on incompatible receiver ~A"
                          (display this)))
      (let ((c (species-constructor this ctor)))
        (if (not (callable-p on-finally))
            (invoke-then this on-finally on-finally)
            (invoke-then
             this
             (make-native-function
              "" 1
              (native (this2 value)
                (let* ((result (call0 on-finally :undefined))
                       (p (promise-resolve c result)))
                  (invoke-then p (make-native-function "" 0 (native (this3) value))))))
             (make-native-function
              "" 1
              (native (this2 reason)
                (let* ((result (call0 on-finally :undefined))
                       (p (promise-resolve c result)))
                  (invoke-then p (make-native-function "" 0 (native (this3) (js-throw reason)))))))))))

    ;; ---- Promise
    (defnative ctor "resolve" 1 (this value)
      (unless (js-object-p this)
        (throw-type-error "PromiseResolve called on non-object"))
      (promise-resolve this value))
    (defnative ctor "reject" 1 (this reason)
      (if (eq this ctor)
          (let ((promise (new-promise)))
            (reject-promise promise reason)
            promise)
          (multiple-value-bind (promise resolve reject) (promise-capability this)
            (declare (ignore resolve))
            (call1 reject :undefined reason)
            promise)))
    (defnative ctor "withResolvers" 0 (this)
      (multiple-value-bind (promise resolve reject) (promise-capability this)
        (let ((o (make-object)))
          (create-data-property-or-throw o (key "promise") promise)
          (create-data-property-or-throw o (key "resolve") resolve)
          (create-data-property-or-throw o (key "reject") reject)
          o)))
    (defnative ctor "try" 1 (this callback &args args)
      (unless (js-object-p this)
        (throw-type-error "Promise.try called on non-object"))
      (let* ((threw nil)
             (result (js-try (if (> (length args) 1)
                                 (apply-vector callback :undefined args 1)
                                 (call0 callback :undefined))
                             (e) (progn (setf threw t) e))))
        (if threw
            (multiple-value-bind (promise resolve reject) (promise-capability this)
              (declare (ignore resolve))
              (call1 reject :undefined result)
              promise)
            ;; a promise of this constructor is returned as it is
            (promise-resolve this result))))

    (define-promise-combinator ctor "all" (c promise-resolve next-value promise resolve reject)
      (let ((values (make-array 8 :adjustable t :fill-pointer 0))
            (remaining 1)
            (index 0))
        (loop
          (multiple-value-bind (value done) (funcall next-value)
            (when done
              (decf remaining)
              (when (= remaining 0)
                (call1 resolve :undefined (make-array-from-vector values)))
              (return promise))
            (vector-push-extend :undefined values)
            (let* ((next-promise (call1 promise-resolve c value))
                   (i index)
                   (called nil)
                   (on-fulfilled
                     (make-native-function
                      "" 1
                      (native (this x)
                        (cond (called :undefined)
                              (t (setf called t)
                                 (setf (aref values i) x)
                                 (decf remaining)
                                 (if (= remaining 0)
                                     (call1 resolve :undefined (make-array-from-vector values))
                                     :undefined)))))))
              (incf remaining)
              (invoke-then next-promise on-fulfilled reject)
              (incf index))))))

    (define-promise-combinator ctor "allSettled" (c promise-resolve next-value promise resolve reject)
      (let ((values (make-array 8 :adjustable t :fill-pointer 0))
            (remaining 1)
            (index 0))
        (loop
          (multiple-value-bind (value done) (funcall next-value)
            (when done
              (decf remaining)
              (when (= remaining 0)
                (call1 resolve :undefined (make-array-from-vector values)))
              (return promise))
            (vector-push-extend :undefined values)
            (let ((next-promise (call1 promise-resolve c value))
                  (i index)
                  (called nil))
              (flet ((element-function (status-name value-key)
                       (make-native-function
                        "" 1
                        (native (this x)
                          (cond (called :undefined)
                                (t (setf called t)
                                   (let ((o (make-object)))
                                     (create-data-property-or-throw o (key "status") status-name)
                                     (create-data-property-or-throw o value-key x)
                                     (setf (aref values i) o))
                                   (decf remaining)
                                   (if (= remaining 0)
                                       (call1 resolve :undefined (make-array-from-vector values))
                                       :undefined)))))))
                (let ((on-fulfilled (element-function "fulfilled" (key "value")))
                      (on-rejected (element-function "rejected" (key "reason"))))
                  (incf remaining)
                  (invoke-then next-promise on-fulfilled on-rejected)
                  (incf index))))))))

    (define-promise-combinator ctor "any" (c promise-resolve next-value promise resolve reject)
      (let ((errors (make-array 8 :adjustable t :fill-pointer 0))
            (remaining 1)
            (index 0))
        (loop
          (multiple-value-bind (value done) (funcall next-value)
            (when done
              (decf remaining)
              (when (= remaining 0)
                ;; thrown: the caller rejects the promise (the iterator is done)
                (js-throw (make-aggregate-error errors)))
              (return promise))
            (vector-push-extend :undefined errors)
            (let* ((next-promise (call1 promise-resolve c value))
                   (i index)
                   (called nil)
                   (on-rejected
                     (make-native-function
                      "" 1
                      (native (this x)
                        (cond (called :undefined)
                              (t (setf called t)
                                 (setf (aref errors i) x)
                                 (decf remaining)
                                 (if (= remaining 0)
                                     (call1 reject :undefined (make-aggregate-error errors))
                                     :undefined)))))))
              (incf remaining)
              (invoke-then next-promise resolve on-rejected)
              (incf index))))))

    (define-promise-combinator ctor "race" (c promise-resolve next-value promise resolve reject)
      (loop
        (multiple-value-bind (value done) (funcall next-value)
          (when done (return promise))
          (invoke-then (call1 promise-resolve c value) resolve reject))))))
