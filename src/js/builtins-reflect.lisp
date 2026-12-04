;;;; Built-ins: Proxy, Reflect, and the iterator helpers (the Iterator
;;;; constructor, Iterator.from, Iterator.prototype.map ...).

(defpackage :clairn/js/builtins-reflect
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:finite-p #:nan-p)
  (:import-from :clairn/js/types #:*realm* #:*symbol-iterator* #:*symbol-to-string-tag*
                #:+attr-accessor+ #:+attr-configurable+ #:+attr-enumerable+ #:+attr-none+
                #:+attr-writable+ #:+no-slots+ #:accessor-descriptor-p #:data-descriptor-p
                #:desc-configurable #:desc-enumerable #:desc-getter #:desc-setter #:desc-value
                #:desc-writable #:fn-call #:fn-construct #:intrinsic #:iterobj-data #:iterobj-kind
                #:iterobj-target #:js-iterator-object-p #:js-object-p #:js-string-p #:js-symbol-p
                #:key #:make-accessor #:make-js-iterator-object #:make-js-proxy #:make-vtable
                #:present-p #:proxy-handler #:proxy-target #:realm #:realm-iterator-prototype)
  (:import-from :clairn/js/shapes #:make-array-from-list #:make-array-from-vector
                #:make-array-object #:make-object #:put #:put-accessor #:root-shape)
  (:import-from :clairn/js/objects #:call0 #:call1 #:call2 #:call3 #:callable-p #:constructor-p
                #:create-data-property-or-throw #:get-method #:js-define-own-property #:js-delete
                #:js-get #:js-get-own-property #:js-get-prototype-of #:js-has-property
                #:js-is-extensible #:js-own-keys #:js-prevent-extensions #:js-put #:js-set
                #:js-set-prototype-of #:js-throw #:js-try #:key-display #:key-to-value
                #:validate-and-apply-descriptor)
  (:import-from :clairn/js/convert #:display #:length-of #:norm-int #:ordinary-has-instance
                #:same-value #:to-integer-or-infinity #:to-number #:to-property-key #:truthy)
  (:import-from :clairn/js/function #:&argc #:&args #:&fn #:*native-frame* #:apply-vector
                #:collect-args #:construct-vector #:defnative #:display-callee
                #:make-native-constructor #:make-native-function #:native
                #:ordinary-create-from-constructor #:throw-range-error #:throw-type-error
                #:with-call-depth)
  (:import-from :clairn/js/iteration #:%done #:array-to-vector #:iterator-close
                #:iterator-close-quietly #:iterator-step #:make-iter-result)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:import-from :clairn/js/builtins-object #:from-property-descriptor #:to-property-descriptor))
(in-package :clairn/js/builtins-reflect)

;;; ---- proxies
;;;
;;; A proxy is a JS-PROXY (a JS-FUNCTION: CALL and CONSTRUCT are set when
;;; the target is callable / a constructor).  All proxies share one root
;;; shape whose vtable intercepts the eleven internal methods; the only
;;; properties a proxy object itself can get are private names (class
;;; fields of a constructor that returns a proxy, weak side tables), which
;;; are found through the shape as for any object and never reach a trap.

(defun proxy-live-handler (proxy operation)
  (let ((handler (proxy-handler proxy)))
    (when (eq handler :null)
      (throw-type-error "Cannot perform '~A' on a proxy that has been revoked" operation))
    handler))

(defmacro with-proxy-trap ((proxy handler target trap name) &body body)
  "Evaluate BODY with the handler and the target of PROXY and its trap NAME
 (a function or :undefined)."
  `(with-call-depth ()
     (let* ((,handler (proxy-live-handler ,proxy ,name))
            (,target (proxy-target ,proxy))
            (,trap (get-method ,handler (key ,name))))
       (declare (ignorable ,handler ,target))
       ,@body)))

(defun descriptor-value-and-attrs (d)
  "The complete descriptor D as the two values of ORDINARY-OWN."
  (let ((attrs (logior (if (eq (desc-enumerable d) t) +attr-enumerable+ 0)
                       (if (eq (desc-configurable d) t) +attr-configurable+ 0))))
    (if (accessor-descriptor-p d)
        (values (make-accessor (if (present-p (desc-getter d)) (desc-getter d) :undefined)
                               (if (present-p (desc-setter d)) (desc-setter d) :undefined))
                (logior attrs +attr-accessor+))
        (values (if (present-p (desc-value d)) (desc-value d) :undefined)
                (logior attrs (if (eq (desc-writable d) t) +attr-writable+ 0))))))

(defun compatible-descriptor-p (extensible desc current)
  "IsCompatiblePropertyDescriptor; CURRENT is a descriptor or NIL."
  (if current
      (multiple-value-bind (value attrs) (descriptor-value-and-attrs current)
        (validate-and-apply-descriptor nil nil desc value attrs extensible))
      (validate-and-apply-descriptor nil nil desc nil nil extensible)))

(defun complete-descriptor (d)
  "CompletePropertyDescriptor."
  (if (accessor-descriptor-p d)
      (progn
        (unless (present-p (desc-getter d)) (setf (desc-getter d) :undefined))
        (unless (present-p (desc-setter d)) (setf (desc-setter d) :undefined)))
      (progn
        (unless (present-p (desc-value d)) (setf (desc-value d) :undefined))
        (unless (present-p (desc-writable d)) (setf (desc-writable d) nil))))
  (unless (present-p (desc-enumerable d)) (setf (desc-enumerable d) nil))
  (unless (present-p (desc-configurable d)) (setf (desc-configurable d) nil))
  d)

(defun desc-non-configurable-p (d)
  (not (eq (desc-configurable d) t)))

(defun proxy-get-prototype-of (proxy)
  (with-proxy-trap (proxy handler target trap "getPrototypeOf")
    (if (eq trap :undefined)
        (js-get-prototype-of target)
        (let ((proto (call1 trap handler target)))
          (unless (or (js-object-p proto) (eq proto :null))
            (throw-type-error "'getPrototypeOf' on proxy: trap returned neither object nor null"))
          (cond ((js-is-extensible target) proto)
                ((eq proto (js-get-prototype-of target)) proto)
                (t (throw-type-error "'getPrototypeOf' on proxy: proxy target is non-extensible but the trap did not return its actual prototype")))))))

(defun proxy-set-prototype-of (proxy proto)
  (with-proxy-trap (proxy handler target trap "setPrototypeOf")
    (cond ((eq trap :undefined) (js-set-prototype-of target proto))
          ((not (truthy (call2 trap handler target proto))) nil)
          ((js-is-extensible target) t)
          ((eq proto (js-get-prototype-of target)) t)
          (t (throw-type-error "'setPrototypeOf' on proxy: trap returned truish for setting a new prototype on the non-extensible proxy target")))))

(defun proxy-is-extensible (proxy)
  (with-proxy-trap (proxy handler target trap "isExtensible")
    (if (eq trap :undefined)
        (and (js-is-extensible target) t)
        (let ((result (truthy (call1 trap handler target))))
          (unless (eq result (and (js-is-extensible target) t))
            (throw-type-error "'isExtensible' on proxy: trap result does not reflect extensibility of proxy target (which is '~A')"
                              (if result "false" "true")))
          result))))

(defun proxy-prevent-extensions (proxy)
  (with-proxy-trap (proxy handler target trap "preventExtensions")
    (if (eq trap :undefined)
        (js-prevent-extensions target)
        (let ((result (truthy (call1 trap handler target))))
          (when (and result (js-is-extensible target))
            (throw-type-error "'preventExtensions' on proxy: trap returned truish but the proxy target is extensible"))
          result))))

(defun proxy-get-own-property (proxy key)
  (with-proxy-trap (proxy handler target trap "getOwnPropertyDescriptor")
    (if (eq trap :undefined)
        (js-get-own-property target key)
        (let ((result (call2 trap handler target (key-to-value key))))
          (unless (or (js-object-p result) (eq result :undefined))
            (throw-type-error "'getOwnPropertyDescriptor' on proxy: trap returned neither object nor undefined for property '~A'"
                              (key-display key)))
          (let ((target-desc (js-get-own-property target key)))
            (cond
              ((eq result :undefined)
               (cond ((null target-desc) nil)
                     ((desc-non-configurable-p target-desc)
                      (throw-type-error "'getOwnPropertyDescriptor' on proxy: trap returned undefined for property '~A' which is non-configurable in the proxy target"
                                        (key-display key)))
                     ((not (js-is-extensible target))
                      (throw-type-error "'getOwnPropertyDescriptor' on proxy: trap returned undefined for property '~A' which exists in the non-extensible proxy target"
                                        (key-display key)))
                     (t nil)))
              (t
               (let ((extensible (js-is-extensible target))
                     (desc (complete-descriptor (to-property-descriptor result))))
                 (unless (compatible-descriptor-p extensible desc target-desc)
                   (throw-type-error "'getOwnPropertyDescriptor' on proxy: trap returned descriptor for property '~A' that is incompatible with the existing property in the proxy target"
                                     (key-display key)))
                 (when (desc-non-configurable-p desc)
                   (when (or (null target-desc) (not (desc-non-configurable-p target-desc)))
                     (throw-type-error "'getOwnPropertyDescriptor' on proxy: trap reported non-configurability for property '~A' which is either non-existent or configurable in the proxy target"
                                       (key-display key)))
                   (when (and (present-p (desc-writable desc)) (not (desc-writable desc))
                              (eq (desc-writable target-desc) t))
                     (throw-type-error "'getOwnPropertyDescriptor' on proxy: trap reported non-configurable and writable for property '~A' which is non-configurable, non-writable in the proxy target"
                                       (key-display key))))
                 desc))))))))

(defun proxy-define-own-property (proxy key desc)
  (with-proxy-trap (proxy handler target trap "defineProperty")
    (cond
      ((eq trap :undefined) (js-define-own-property target key desc))
      ((not (truthy (call3 trap handler target (key-to-value key) (from-property-descriptor desc))))
       nil)
      (t
       (let ((target-desc (js-get-own-property target key))
             (extensible (js-is-extensible target))
             (setting-non-configurable (and (present-p (desc-configurable desc))
                                            (not (desc-configurable desc)))))
         (cond
           ((null target-desc)
            (unless extensible
              (throw-type-error "'defineProperty' on proxy: trap returned truish for adding property '~A'  to the non-extensible proxy target"
                                (key-display key)))
            (when setting-non-configurable
              (throw-type-error "'defineProperty' on proxy: trap returned truish for defining non-configurable property '~A' which is either non-existent or configurable in the proxy target"
                                (key-display key))))
           (t
            (unless (compatible-descriptor-p extensible desc target-desc)
              (throw-type-error "'defineProperty' on proxy: trap returned truish for adding property '~A'  that is incompatible with the existing property in the proxy target"
                                (key-display key)))
            (when (and setting-non-configurable (not (desc-non-configurable-p target-desc)))
              (throw-type-error "'defineProperty' on proxy: trap returned truish for defining non-configurable property '~A' which is either non-existent or configurable in the proxy target"
                                (key-display key)))
            (when (and (data-descriptor-p target-desc)
                       (desc-non-configurable-p target-desc)
                       (eq (desc-writable target-desc) t)
                       (present-p (desc-writable desc))
                       (not (desc-writable desc)))
              (throw-type-error "'defineProperty' on proxy: trap returned truish for defining non-configurable property '~A' which cannot be non-writable, unless there exists a corresponding non-configurable, non-writable own property of the target object."
                                (key-display key)))))
         t)))))

(defun proxy-has-property (proxy key)
  (with-proxy-trap (proxy handler target trap "has")
    (if (eq trap :undefined)
        (js-has-property target key)
        (let ((result (truthy (call2 trap handler target (key-to-value key)))))
          (unless result
            (let ((target-desc (js-get-own-property target key)))
              (when target-desc
                (when (desc-non-configurable-p target-desc)
                  (throw-type-error "'has' on proxy: trap returned falsish for property '~A' which exists in the proxy target as non-configurable"
                                    (key-display key)))
                (unless (js-is-extensible target)
                  (throw-type-error "'has' on proxy: trap returned falsish for property '~A' but the proxy target is not extensible"
                                    (key-display key))))))
          result))))

(defun proxy-get (proxy key receiver)
  (with-proxy-trap (proxy handler target trap "get")
    (if (eq trap :undefined)
        (js-get target key receiver)
        (let ((result (call3 trap handler target (key-to-value key) receiver))
              (target-desc (js-get-own-property target key)))
          (when (and target-desc (desc-non-configurable-p target-desc))
            (cond ((accessor-descriptor-p target-desc)
                   (when (and (eq (desc-getter target-desc) :undefined)
                              (not (eq result :undefined)))
                     (throw-type-error "'get' on proxy: property '~A' is a non-configurable accessor property on the proxy target and does not have a getter function, but the trap did not return 'undefined'"
                                       (key-display key))))
                  ((not (eq (desc-writable target-desc) t))
                   (unless (same-value result (desc-value target-desc))
                     (throw-type-error "'get' on proxy: property '~A' is a read-only and non-configurable data property on the proxy target but the proxy did not return its actual value"
                                       (key-display key))))))
          result))))

(defun proxy-set (proxy key value receiver)
  (with-proxy-trap (proxy handler target trap "set")
    (cond
      ((eq trap :undefined) (js-set target key value receiver))
      ((not (truthy (funcall (the function (fn-call trap)) trap handler 4
                             target (key-to-value key) value receiver nil)))
       nil)
      (t
       (let ((target-desc (js-get-own-property target key)))
         (when (and target-desc (desc-non-configurable-p target-desc))
           (cond ((accessor-descriptor-p target-desc)
                  (when (eq (desc-setter target-desc) :undefined)
                    (throw-type-error "'set' on proxy: trap returned truish for property '~A' which exists in the proxy target as a non-configurable and non-writable accessor property without a setter"
                                      (key-display key))))
                 ((not (eq (desc-writable target-desc) t))
                  (unless (same-value value (desc-value target-desc))
                    (throw-type-error "'set' on proxy: trap returned truish for property '~A' which exists in the proxy target as a non-configurable and non-writable data property with a different value"
                                      (key-display key))))))
         t)))))

(defun proxy-delete (proxy key)
  (with-proxy-trap (proxy handler target trap "deleteProperty")
    (cond
      ((eq trap :undefined) (js-delete target key))
      ((not (truthy (call2 trap handler target (key-to-value key)))) nil)
      (t
       (let ((target-desc (js-get-own-property target key)))
         (when target-desc
           (when (desc-non-configurable-p target-desc)
             (throw-type-error "'deleteProperty' on proxy: trap returned truish for property '~A' which is non-configurable in the proxy target"
                               (key-display key)))
           (unless (js-is-extensible target)
             (throw-type-error "'deleteProperty' on proxy: trap returned truish for property '~A' but the proxy target is non-extensible"
                               (key-display key))))
         t)))))

(defun proxy-own-keys (proxy)
  (with-proxy-trap (proxy handler target trap "ownKeys")
    (if (eq trap :undefined)
        (js-own-keys target)
        (let ((array (call1 trap handler target))
              (keys '())
              (seen (make-hash-table :test 'eql)))
          (unless (js-object-p array)
            (throw-type-error "CreateListFromArrayLike called on non-object"))
          (let ((n (length-of array)))
            (dotimes (i n)
              (let ((element (js-get array i)))
                (unless (or (js-string-p element) (js-symbol-p element))
                  (throw-type-error "~A is not a valid property name" (display element)))
                (let ((key (to-property-key element)))
                  (when (gethash key seen)
                    (throw-type-error "'ownKeys' on proxy: trap returned duplicate entries"))
                  (setf (gethash key seen) t)
                  (push key keys)))))
          (setf keys (nreverse keys))
          (let ((extensible (js-is-extensible target))
                (configurable '())
                (non-configurable '()))
            (dolist (k (js-own-keys target))
              (let ((d (js-get-own-property target k)))
                (if (and d (desc-non-configurable-p d))
                    (push k non-configurable)
                    (push k configurable))))
            (unless (and extensible (null non-configurable))
              ;; SEEN becomes the set of the unchecked keys
              (dolist (k non-configurable)
                (unless (gethash k seen)
                  (throw-type-error "'ownKeys' on proxy: trap result did not include '~A'" (key-display k)))
                (remhash k seen))
              (unless extensible
                (dolist (k configurable)
                  (unless (gethash k seen)
                    (throw-type-error "'ownKeys' on proxy: trap result did not include '~A'" (key-display k)))
                  (remhash k seen))
                (unless (= (hash-table-count seen) 0)
                  (throw-type-error "'ownKeys' on proxy: trap returned extra keys but proxy target is non-extensible")))))
          keys))))

(defvar *proxy-vtable*
  (make-vtable
   :name "Proxy"
   :get-own-property #'proxy-get-own-property
   :define-own-property #'proxy-define-own-property
   :has-property #'proxy-has-property
   :get #'proxy-get
   :set #'proxy-set
   :delete #'proxy-delete
   :own-keys #'proxy-own-keys
   :get-prototype-of #'proxy-get-prototype-of
   :set-prototype-of #'proxy-set-prototype-of
   :is-extensible #'proxy-is-extensible
   :prevent-extensions #'proxy-prevent-extensions))

(defun proxy-call-method (proxy this argc a0 a1 a2 a3 rest)
  (with-proxy-trap (proxy handler target trap "apply")
    (if (eq trap :undefined)
        (funcall (the function (fn-call target)) target this argc a0 a1 a2 a3 rest)
        (call3 trap handler target this
               (make-array-object argc (collect-args argc a0 a1 a2 a3 rest))))))

(defun proxy-construct-method (proxy new-target argc a0 a1 a2 a3 rest)
  (with-proxy-trap (proxy handler target trap "construct")
    (if (eq trap :undefined)
        (funcall (the function (fn-construct target)) target new-target argc a0 a1 a2 a3 rest)
        (let ((result (call3 trap handler target
                             (make-array-object argc (collect-args argc a0 a1 a2 a3 rest))
                             new-target)))
          (unless (js-object-p result)
            (throw-type-error "proxy [[Construct]] must return an object"))
          result))))

(defun make-proxy (target handler)
  "ProxyCreate."
  (unless (js-object-p target)
    (throw-type-error "Cannot create proxy with a non-object as target or handler"))
  (unless (js-object-p handler)
    (throw-type-error "Cannot create proxy with a non-object as target or handler"))
  (make-js-proxy :shape (root-shape :null *proxy-vtable*) :slots +no-slots+
                 :call (and (callable-p target) #'proxy-call-method)
                 :construct (and (constructor-p target) #'proxy-construct-method)
                 :realm *realm*
                 :target target :handler handler))

;;; ---- iterator helpers
;;;
;;; An Iterator Helper is a JS-ITERATOR-OBJECT of kind :HELPER whose DATA
;;; is an IHELPER: the state of the generator the specification describes,
;;; with the body of the generator as a Lisp closure STEP that returns the
;;; next value, or %DONE.

(defstruct (ihelper (:constructor make-ihelper (iterator next step)))
  iterator next                         ; the underlying iterator (NIL for Iterator.concat)
                                        ; and its next method
  step                                  ; (lambda ()) -> the next value, or %DONE
  (state :suspended-start)              ; :suspended-start :suspended-yield :executing :completed
  (inner nil))                          ; flatMap: the inner iterator being consumed, or NIL

(defun make-iterator-helper (iterator next step)
  (make-js-iterator-object :shape (root-shape (intrinsic :iterator-helper-prototype))
                           :slots +no-slots+ :kind :helper
                           :data (make-ihelper iterator next step)))

(defun this-iterator-helper (this name)
  (if (and (js-iterator-object-p this) (eq (iterobj-kind this) :helper))
      (iterobj-data this)
      (throw-type-error "Method Iterator Helper.prototype.~A called on incompatible receiver ~A"
                        name (display this))))

(defmacro closing-on-throw ((iterator) &body body)
  "IfAbruptCloseIterator: evaluate BODY (one value); when it throws, close
ITERATOR and throw again."
  `(js-try (progn ,@body)
           (e) (progn (iterator-close-quietly ,iterator) (js-throw e))))

(defun iterator-step-value (iterator next)
  "IteratorStepValue: the value, or %DONE."
  (multiple-value-bind (value done) (iterator-step iterator next)
    (if done '%done value)))

(defun iterator-helper-next (this)
  (let ((h (this-iterator-helper this "next")))
    (ecase (ihelper-state h)
      (:executing (throw-type-error "Generator is already running"))
      (:completed (make-iter-result :undefined t))
      ((:suspended-start :suspended-yield)
       (setf (ihelper-state h) :executing)
       (let* ((threw nil)
              (value (js-try (funcall (the function (ihelper-step h)))
                             (e) (progn (setf threw t) e))))
         (cond (threw
                (setf (ihelper-state h) :completed)
                (js-throw value))
               ((eq value '%done)
                (setf (ihelper-state h) :completed)
                (make-iter-result :undefined t))
               (t
                (setf (ihelper-state h) :suspended-yield)
                (make-iter-result value nil))))))))

(defun iterator-helper-return (this)
  (let ((h (this-iterator-helper this "return")))
    (ecase (ihelper-state h)
      (:executing (throw-type-error "Generator is already running"))
      (:completed (make-iter-result :undefined t))
      (:suspended-start
       (setf (ihelper-state h) :completed)
       (when (ihelper-iterator h)
         (iterator-close (ihelper-iterator h)))
       (make-iter-result :undefined t))
      (:suspended-yield
       (setf (ihelper-state h) :executing)
       (unwind-protect
            (let ((inner (ihelper-inner h))
                  (outer (ihelper-iterator h)))
              (cond ((null outer)       ; Iterator.concat
                     (when inner (iterator-close inner)))
                    (t
                     (when inner
                       (closing-on-throw (outer)
                         (iterator-close inner)))
                     (iterator-close outer))))
         (setf (ihelper-state h) :completed))
       (make-iter-result :undefined t)))))

(defun get-iterator-flattenable (value strings)
  "GetIteratorFlattenable: two values, the iterator and its next method.
STRINGS true: iterate-string-primitives."
  (unless (js-object-p value)
    (unless (and strings (js-string-p value))
      (throw-type-error "~A is not an object" (display value))))
  (let* ((method (get-method value *symbol-iterator*))
         (iterator (if (eq method :undefined) value (call0 method value))))
    (unless (js-object-p iterator)
      (throw-type-error "~A is not an object" (display iterator)))
    (values iterator (js-get iterator (key "next")))))

(defun iterator-method-this (this name)
  (unless (js-object-p this)
    (throw-type-error "Iterator.prototype.~A called on non-object" name))
  this)

(defun iterator-callback (this callback)
  "The validation of a callback argument: the iterator THIS is closed when
it fails."
  (unless (callable-p callback)
    (iterator-close-quietly this)
    (throw-type-error "~A is not a function" (display callback)))
  callback)

(defun iterator-limit (this limit)
  "The validation of the argument of take and drop: an integer or +infinity+."
  (let ((number (closing-on-throw (this) (to-number limit))))
    (when (or (nan-p number)
              (and (finite-p number) (> number 9007199254740991)))
      (iterator-close-quietly this)
      (throw-range-error "~A must be positive" (display limit)))
    (let ((integer (to-integer-or-infinity number)))
      (when (< integer 0)
        (iterator-close-quietly this)
        (throw-range-error "~A must be positive" (display limit)))
      integer)))

(defun setter-ignoring-prototype-properties (this home key value)
  "SetterThatIgnoresPrototypeProperties."
  (unless (js-object-p this)
    (throw-type-error "Iterator.prototype setter called on non-object"))
  (when (eq this home)
    (throw-type-error "Cannot assign to read only property '~A' of object" (key-display key)))
  (if (js-get-own-property this key)
      (js-put this key value)
      (create-data-property-or-throw this key value))
  :undefined)

(defun init-iterator-helpers (realm)
  (let* ((proto (realm-iterator-prototype realm))
         (helper-proto (make-object proto))
         (wrap-proto (make-object proto))
         (ctor (make-native-constructor
                "Iterator" 0
                (native (new-target &fn fn)
                  (when (or (eq new-target :undefined) (eq new-target fn))
                    (throw-type-error "Abstract class Iterator not directly constructable"))
                  (ordinary-create-from-constructor new-target :iterator))
                nil)))
    (setf (intrinsic :iterator realm) proto
          (intrinsic :iterator-constructor realm) ctor
          (intrinsic :iterator-helper-prototype realm) helper-proto
          (intrinsic :wrap-for-valid-iterator-prototype realm) wrap-proto)
    (put ctor "prototype" proto +attr-none+)
    (defglobal "Iterator" ctor)
    (put-accessor proto "constructor"
                  (make-native-function "get constructor" 0 (native (this) ctor))
                  (make-native-function
                   "set constructor" 1
                   (native (this value)
                     (setter-ignoring-prototype-properties this proto (key "constructor") value))))
    (put-accessor proto *symbol-to-string-tag*
                  (make-native-function "get [Symbol.toStringTag]" 0 (native (this) "Iterator"))
                  (make-native-function
                   "set [Symbol.toStringTag]" 1
                   (native (this value)
                     (setter-ignoring-prototype-properties this proto *symbol-to-string-tag* value))))

    ;; ---- Iterator.from and %WrapForValidIteratorPrototype%
    (defnative ctor "from" 1 (this value)
      (multiple-value-bind (iterator next) (get-iterator-flattenable value t)
        (if (ordinary-has-instance ctor iterator)
            iterator
            (make-js-iterator-object :shape (root-shape wrap-proto) :slots +no-slots+
                                     :kind :wrap-valid :target iterator :data next))))
    ;; Iterator.concat (ES2026)
    (defnative ctor "concat" 0 (this &args items)
      (let ((iterables '())
            (inner-next nil)
            (helper nil))
        (loop for item across items
              do (unless (js-object-p item)
                   (throw-type-error "~A is not an object" (display item)))
                 (let ((method (get-method item *symbol-iterator*)))
                   (when (eq method :undefined)
                     (throw-type-error "~A is not iterable" (display item)))
                   (push (cons method item) iterables)))
        (setf iterables (nreverse iterables))
        (setf helper
              (make-iterator-helper
               nil nil
               (lambda ()
                 (let ((h (iterobj-data helper)))
                   (loop
                     (let ((inner (ihelper-inner h)))
                       (cond (inner
                              (let ((value (iterator-step-value inner inner-next)))
                                (if (eq value '%done)
                                    (setf (ihelper-inner h) nil)
                                    (return value))))
                             ((null iterables) (return '%done))
                             (t
                              (let* ((entry (pop iterables))
                                     (iterator (call0 (car entry) (cdr entry))))
                                (unless (js-object-p iterator)
                                  (throw-type-error "~A is not an object" (display iterator)))
                                (setf inner-next (js-get iterator (key "next"))
                                      (ihelper-inner h) iterator))))))))))
        helper))
    (flet ((check (this)
             (unless (and (js-iterator-object-p this) (eq (iterobj-kind this) :wrap-valid))
               (throw-type-error "Method called on an object that is not a wrapped iterator"))))
      (defnative wrap-proto "next" 0 (this)
        (check this)
        (call0 (iterobj-data this) (iterobj-target this)))
      (defnative wrap-proto "return" 0 (this)
        (check this)
        (let* ((iterator (iterobj-target this))
               (method (get-method iterator (key "return"))))
          (if (eq method :undefined)
              (make-iter-result :undefined t)
              (call0 method iterator)))))

    ;; ---- %IteratorHelperPrototype%
    (defnative helper-proto "next" 0 (this) (iterator-helper-next this))
    (defnative helper-proto "return" 0 (this) (iterator-helper-return this))
    (put helper-proto *symbol-to-string-tag* "Iterator Helper" +attr-configurable+)

    ;; ---- the methods that make a helper
    (defnative proto "map" 1 (this mapper)
      (iterator-method-this this "map")
      (iterator-callback this mapper)
      (let ((next (js-get this (key "next")))
            (counter 0))
        (make-iterator-helper
         this next
         (lambda ()
           (let ((value (iterator-step-value this next)))
             (if (eq value '%done)
                 '%done
                 (let ((i counter))
                   (incf counter)
                   (closing-on-throw (this)
                     (call2 mapper :undefined value (norm-int i))))))))))
    (defnative proto "filter" 1 (this predicate)
      (iterator-method-this this "filter")
      (iterator-callback this predicate)
      (let ((next (js-get this (key "next")))
            (counter 0))
        (make-iterator-helper
         this next
         (lambda ()
           (loop
             (let ((value (iterator-step-value this next)))
               (when (eq value '%done) (return '%done))
               (let ((i counter))
                 (incf counter)
                 (when (closing-on-throw (this)
                         (truthy (call2 predicate :undefined value (norm-int i))))
                   (return value)))))))))
    (defnative proto "take" 1 (this limit)
      (iterator-method-this this "take")
      (let ((remaining (iterator-limit this limit))
            (next (js-get this (key "next"))))
        (make-iterator-helper
         this next
         (lambda ()
           (cond ((eql remaining 0)
                  (iterator-close this)
                  '%done)
                 (t
                  (when (integerp remaining) (decf remaining))
                  (iterator-step-value this next)))))))
    (defnative proto "drop" 1 (this limit)
      (iterator-method-this this "drop")
      (let ((remaining (iterator-limit this limit))
            (next (js-get this (key "next"))))
        (make-iterator-helper
         this next
         (lambda ()
           (block step
             (loop
               (when (eql remaining 0) (return))
               (when (integerp remaining) (decf remaining))
               (let ((result (call0 next this)))
                 (unless (js-object-p result)
                   (throw-type-error "Iterator result ~A is not an object" (display result)))
                 (when (truthy (js-get result (key "done")))
                   (return-from step '%done))))
             (iterator-step-value this next))))))
    (defnative proto "flatMap" 1 (this mapper)
      (iterator-method-this this "flatMap")
      (iterator-callback this mapper)
      (let ((next (js-get this (key "next")))
            (counter 0)
            (inner-next nil)
            (helper nil))
        (setf helper
              (make-iterator-helper
               this next
               (lambda ()
                 (let ((h (iterobj-data helper)))
                   (loop
                     (let ((inner (ihelper-inner h)))
                       (if inner
                           (let ((value (closing-on-throw (this)
                                          (iterator-step-value inner inner-next))))
                             (if (eq value '%done)
                                 (setf (ihelper-inner h) nil)
                                 (return value)))
                           (let ((value (iterator-step-value this next)))
                             (when (eq value '%done) (return '%done))
                             (let ((i counter))
                               (incf counter)
                               (closing-on-throw (this)
                                 (let ((mapped (call2 mapper :undefined value (norm-int i))))
                                   (multiple-value-bind (iterator inext)
                                       (get-iterator-flattenable mapped nil)
                                     (setf inner-next inext
                                           (ihelper-inner h) iterator)
                                     nil))))))))))))
        helper))

    ;; ---- the methods that consume the iterator
    (defnative proto "reduce" 1 (this reducer initial &argc argc)
      (iterator-method-this this "reduce")
      (iterator-callback this reducer)
      (let ((next (js-get this (key "next")))
            (accumulator initial)
            (counter 0))
        (when (< argc 2)
          (setf accumulator (iterator-step-value this next))
          (when (eq accumulator '%done)
            (throw-type-error "Reduce of a done iterator with no initial value"))
          (setf counter 1))
        (loop
          (let ((value (iterator-step-value this next)))
            (when (eq value '%done) (return accumulator))
            (setf accumulator
                  (closing-on-throw (this)
                    (call3 reducer :undefined accumulator value (norm-int counter))))
            (incf counter)))))
    (defnative proto "toArray" 0 (this)
      (iterator-method-this this "toArray")
      (let ((next (js-get this (key "next")))
            (items (make-array 8 :adjustable t :fill-pointer 0)))
        (loop
          (let ((value (iterator-step-value this next)))
            (when (eq value '%done) (return (make-array-from-vector items)))
            (vector-push-extend value items)))))
    (defnative proto "forEach" 1 (this procedure)
      (iterator-method-this this "forEach")
      (iterator-callback this procedure)
      (let ((next (js-get this (key "next")))
            (counter 0))
        (loop
          (let ((value (iterator-step-value this next)))
            (when (eq value '%done) (return :undefined))
            (closing-on-throw (this)
              (call2 procedure :undefined value (norm-int counter)))
            (incf counter)))))
    (defnative proto "some" 1 (this predicate)
      (iterator-method-this this "some")
      (iterator-callback this predicate)
      (let ((next (js-get this (key "next")))
            (counter 0))
        (loop
          (let ((value (iterator-step-value this next)))
            (when (eq value '%done) (return nil))
            (when (closing-on-throw (this)
                    (truthy (call2 predicate :undefined value (norm-int counter))))
              (iterator-close this)
              (return t))
            (incf counter)))))
    (defnative proto "every" 1 (this predicate)
      (iterator-method-this this "every")
      (iterator-callback this predicate)
      (let ((next (js-get this (key "next")))
            (counter 0))
        (loop
          (let ((value (iterator-step-value this next)))
            (when (eq value '%done) (return t))
            (unless (closing-on-throw (this)
                      (truthy (call2 predicate :undefined value (norm-int counter))))
              (iterator-close this)
              (return nil))
            (incf counter)))))
    (defnative proto "find" 1 (this predicate)
      (iterator-method-this this "find")
      (iterator-callback this predicate)
      (let ((next (js-get this (key "next")))
            (counter 0))
        (loop
          (let ((value (iterator-step-value this next)))
            (when (eq value '%done) (return :undefined))
            (when (closing-on-throw (this)
                    (truthy (call2 predicate :undefined value (norm-int counter))))
              (iterator-close this)
              (return value))
            (incf counter)))))))

;;; ---- the realm

(define-realm-initializer init-reflect (realm)
  ;; ---- Proxy
  (let ((ctor (make-native-constructor
               "Proxy" 2
               (native (new-target target handler)
                 (when (eq new-target :undefined)
                   (throw-type-error "Constructor Proxy requires 'new'"))
                 (make-proxy target handler))
               nil)))
    (setf (intrinsic :proxy-constructor realm) ctor)
    (defglobal "Proxy" ctor)
    (defnative ctor "revocable" 2 (this target handler)
      (let* ((proxy (make-proxy target handler))
             (revoke (make-native-function
                      "" 0
                      (native (this)
                        (when proxy
                          (setf (proxy-target proxy) :null
                                (proxy-handler proxy) :null
                                proxy nil))
                        :undefined)))
             (result (make-object)))
        (create-data-property-or-throw result (key "proxy") proxy)
        (create-data-property-or-throw result (key "revoke") revoke)
        result)))

  ;; ---- Reflect
  (let ((reflect (make-object)))
    (setf (intrinsic :reflect realm) reflect)
    (defglobal "Reflect" reflect)
    (put reflect *symbol-to-string-tag* "Reflect" +attr-configurable+)
    (flet ((target-object (target name)
             (unless (js-object-p target)
               (throw-type-error "Reflect.~A called on non-object" name))
             target))
      (let ((*native-frame* nil))
      (defnative reflect "apply" 3 (this target this-argument arguments)
        (unless (callable-p target)
          (throw-type-error "~A is not a function" (display-callee target)))
        (apply-vector target this-argument (array-to-vector arguments))))
      (let ((*native-frame* nil))
      (defnative reflect "construct" 2 (this target arguments new-target &argc argc)
        (unless (constructor-p target)
          (throw-type-error "~A is not a constructor" (display-callee target)))
        (let ((new-target (if (< argc 3) target new-target)))
          (unless (constructor-p new-target)
            (throw-type-error "~A is not a constructor" (display-callee new-target)))
          (construct-vector target (array-to-vector arguments) new-target))))
      (defnative reflect "defineProperty" 3 (this target property attributes)
        (target-object target "defineProperty")
        (let ((key (to-property-key property))
              (desc (to-property-descriptor attributes)))
          (and (js-define-own-property target key desc) t)))
      (defnative reflect "deleteProperty" 2 (this target property)
        (target-object target "deleteProperty")
        (and (js-delete target (to-property-key property)) t))
      (defnative reflect "get" 2 (this target property receiver &argc argc)
        (target-object target "get")
        (js-get target (to-property-key property) (if (< argc 3) target receiver)))
      (defnative reflect "getOwnPropertyDescriptor" 2 (this target property)
        (target-object target "getOwnPropertyDescriptor")
        (from-property-descriptor (js-get-own-property target (to-property-key property))))
      (defnative reflect "getPrototypeOf" 1 (this target)
        (target-object target "getPrototypeOf")
        (js-get-prototype-of target))
      (defnative reflect "has" 2 (this target property)
        (target-object target "has")
        (and (js-has-property target (to-property-key property)) t))
      (defnative reflect "isExtensible" 1 (this target)
        (target-object target "isExtensible")
        (and (js-is-extensible target) t))
      (defnative reflect "ownKeys" 1 (this target)
        (target-object target "ownKeys")
        (make-array-from-list (mapcar #'key-to-value (js-own-keys target))))
      (defnative reflect "preventExtensions" 1 (this target)
        (target-object target "preventExtensions")
        (and (js-prevent-extensions target) t))
      (defnative reflect "set" 3 (this target property value receiver &argc argc)
        (target-object target "set")
        (and (js-set target (to-property-key property) value (if (< argc 4) target receiver)) t))
      (defnative reflect "setPrototypeOf" 2 (this target proto)
        (target-object target "setPrototypeOf")
        (unless (or (js-object-p proto) (eq proto :null))
          (throw-type-error "Object prototype may only be an Object or null: ~A" (display proto)))
        (and (js-set-prototype-of target proto) t))))

  (init-iterator-helpers realm))
