;;;; Built-ins: the iterator prototypes, array iterators, generator objects.

(defpackage :clairn/js/builtins-iterator
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:*realm* #:*symbol-async-iterator* #:*symbol-iterator*
                #:*symbol-to-string-tag* #:+attr-configurable+ #:+no-slots+
                #:generator-continuation #:intrinsic #:iterobj-data #:iterobj-index #:iterobj-kind
                #:iterobj-target #:js-array-length #:js-array-p #:js-generator-p
                #:js-iterator-object-p #:js-object-p #:js-typed-array-p #:key
                #:make-js-iterator-object #:realm #:realm-array-iterator-prototype
                #:realm-array-prototype #:realm-async-generator-prototype
                #:realm-async-iterator-prototype #:realm-generator-prototype
                #:realm-iterator-prototype)
  (:import-from :clairn/js/shapes #:make-array-from-list #:make-object #:put #:root-shape)
  (:import-from :clairn/js/objects #:call0 #:call1 #:get-method #:js-get #:js-throw #:js-try)
  (:import-from :clairn/js/convert #:display #:length-of #:norm-int #:to-object #:truthy)
  (:import-from :clairn/js/function #:&argc #:defnative #:make-native-function #:native
                #:throw-type-error)
  (:import-from :clairn/js/iteration #:iterator-close-quietly #:make-async-from-sync-iterator
                #:make-iter-result)
  (:import-from :clairn/js/promise #:new-promise #:promise-resolve-value #:promise-then-native
                #:reject-promise #:resolve-promise)
  (:import-from :clairn/js/realm #:define-realm-initializer)
  (:import-from :clairn/js/compile-resumable #:async-generator-enqueue #:co-kind #:coroutine-p
                #:generator-resume)
  (:export #:make-array-iterator #:make-async-from-sync-iterator)
  ;; Forward declarations: this file calls these first; their definitions are in
  ;; builtins-typedarray.lisp (which import them from here).
  (:export #:typed-array-length-or-throw))
(in-package :clairn/js/builtins-iterator)

(defun make-array-iterator (target kind)
  "An Array Iterator over TARGET; KIND is :values, :keys or :entries."
  (make-js-iterator-object :shape (root-shape (realm-array-iterator-prototype *realm*))
                           :slots +no-slots+
                           :kind kind :target target :index 0))

(defun array-iterator-next (iterator)
  (unless (and (js-iterator-object-p iterator)
               (member (iterobj-kind iterator) '(:values :keys :entries)))
    (throw-type-error "next method called on an object that is not an Array Iterator"))
  (let ((target (iterobj-target iterator)))
    (if (null target)
        (make-iter-result :undefined t)
        (let ((index (iterobj-index iterator))
              (length (cond ((js-array-p target) (js-array-length target))
                            ((js-typed-array-p target) (typed-array-length-or-throw target))
                            (t (length-of target)))))
          (cond ((>= index length)
                 (setf (iterobj-target iterator) nil)
                 (make-iter-result :undefined t))
                (t
                 (setf (iterobj-index iterator) (1+ index))
                 (ecase (iterobj-kind iterator)
                   (:keys (make-iter-result (norm-int index) nil))
                   (:values (make-iter-result (js-get target index target) nil))
                   (:entries (make-iter-result
                              (make-array-from-list (list (norm-int index)
                                                          (js-get target index target)))
                              nil)))))))))

;;; An async iterator over a sync one (for await ... of a sync iterable).
(defun make-async-from-sync-iterator (iterator next)
  (let ((o (make-js-iterator-object
            :shape (root-shape (intrinsic :async-from-sync-iterator-prototype))
            :slots +no-slots+ :kind :async-from-sync :target iterator :data next)))
    o))

(defun async-from-sync-continuation (result promise close-iterator)
  "AsyncFromSyncIteratorContinuation: settle PROMISE with the awaited value of RESULT."
  (js-try
   (progn
     (unless (js-object-p result)
       (throw-type-error "Iterator result ~A is not an object" (display result)))
     (let* ((done (truthy (js-get result (key "done"))))
            (value (js-get result (key "value")))
            (value-promise (js-try (promise-resolve-value value)
                                   (e)
                                   (progn
                                     (when (and close-iterator (not done))
                                       (iterator-close-quietly close-iterator))
                                     (js-throw e)))))
       (promise-then-native
        value-promise
        (lambda (v) (resolve-promise promise (make-iter-result v done)))
        (lambda (e)
          (when (and close-iterator (not done))
            (iterator-close-quietly close-iterator))
          (reject-promise promise e)))))
   (e) (reject-promise promise e))
  promise)

(define-realm-initializer init-iterators (realm)
  (let ((iterator-proto (realm-iterator-prototype realm))
        (array-iterator-proto (realm-array-iterator-prototype realm))
        (array-proto (realm-array-prototype realm))
        (generator-proto (realm-generator-prototype realm))
        (async-iterator-proto (realm-async-iterator-prototype realm))
        (async-generator-proto (realm-async-generator-prototype realm)))
    (put iterator-proto *symbol-iterator*
         (make-native-function "[Symbol.iterator]" 0 (native (this) this)))
    (put async-iterator-proto *symbol-async-iterator*
         (make-native-function "[Symbol.asyncIterator]" 0 (native (this) this)))
    ;; array iterators
    (setf (intrinsic :array-iterator-next realm)
          (defnative array-iterator-proto "next" 0 (this) (array-iterator-next this)))
    (put array-iterator-proto *symbol-to-string-tag* "Array Iterator" +attr-configurable+)
    (let ((values (defnative array-proto "values" 0 (this)
                    (make-array-iterator (to-object this) :values))))
      (setf (intrinsic :array-values realm) values)
      (put array-proto *symbol-iterator* values))
    (defnative array-proto "keys" 0 (this) (make-array-iterator (to-object this) :keys))
    (defnative array-proto "entries" 0 (this) (make-array-iterator (to-object this) :entries))
    ;; generators
    (flet ((check (this)
             (unless (and (js-generator-p this)
                          (coroutine-p (generator-continuation this))
                          (eq (co-kind (generator-continuation this)) :generator))
               (throw-type-error "next method called on an object that is not a generator"))))
      (defnative generator-proto "next" 1 (this value)
        (check this) (generator-resume this :next value))
      (defnative generator-proto "return" 1 (this value)
        (check this) (generator-resume this :return value))
      (defnative generator-proto "throw" 1 (this value)
        (check this) (generator-resume this :throw value)))
    (put generator-proto *symbol-to-string-tag* "Generator" +attr-configurable+)
    ;; async generators
    (defnative async-generator-proto "next" 1 (this value)
      (async-generator-enqueue this :next value))
    (defnative async-generator-proto "return" 1 (this value)
      (async-generator-enqueue this :return value))
    (defnative async-generator-proto "throw" 1 (this value)
      (async-generator-enqueue this :throw value))
    (put async-generator-proto *symbol-to-string-tag* "AsyncGenerator" +attr-configurable+)
    ;; %AsyncFromSyncIteratorPrototype%
    (let ((proto (make-object async-iterator-proto)))
      (setf (intrinsic :async-from-sync-iterator-prototype realm) proto)
      (defnative proto "next" 1 (this value &argc argc)
        (let ((promise (new-promise))
              (iterator (iterobj-target this)))
          (js-try
           (async-from-sync-continuation
            (if (> argc 0)
                (call1 (iterobj-data this) iterator value)
                (call0 (iterobj-data this) iterator))
            promise iterator)
           (e) (progn (reject-promise promise e) promise))))
      (defnative proto "return" 1 (this value &argc argc)
        (let ((promise (new-promise))
              (iterator (iterobj-target this)))
          (js-try
           (let ((method (get-method iterator (key "return"))))
             (if (eq method :undefined)
                 (progn (resolve-promise promise (make-iter-result value t)) promise)
                 (let ((result (if (> argc 0)
                                   (call1 method iterator value)
                                   (call0 method iterator))))
                   (unless (js-object-p result)
                     (throw-type-error "Iterator result ~A is not an object" (display result)))
                   (async-from-sync-continuation result promise nil))))
           (e) (progn (reject-promise promise e) promise))))
      (defnative proto "throw" 1 (this value &argc argc)
        (let ((promise (new-promise))
              (iterator (iterobj-target this)))
          (js-try
           (let ((method (get-method iterator (key "throw"))))
             (if (eq method :undefined)
                 (progn
                   (iterator-close-quietly iterator)
                   (throw-type-error "The iterator does not provide a 'throw' method"))
                 (let ((result (if (> argc 0)
                                   (call1 method iterator value)
                                   (call0 method iterator))))
                   (unless (js-object-p result)
                     (throw-type-error "Iterator result ~A is not an object" (display result)))
                   (async-from-sync-continuation result promise iterator))))
           (e) (progn (reject-promise promise e) promise)))))))
