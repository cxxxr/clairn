;;;; Built-ins: Function, bound functions, the constructors of generator
;;;; and async functions.

(defpackage :clairn/js/builtins-function
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:infinite-p #:nan-p)
  (:import-from :clairn/js/types #:*realm* #:*symbol-has-instance* #:*symbol-to-string-tag*
                #:+attr-configurable+ #:+attr-none+ #:+no-slots+ #:bound-args #:bound-target
                #:bound-this #:clo-code #:code #:code-async #:code-end #:code-generator #:code-kind
                #:code-source #:code-start #:code-strict #:fn-call #:fn-construct #:intrinsic
                #:js-closure-p #:js-function-p #:js-string-p #:key #:make-js-bound #:realm
                #:realm-async-function-prototype #:realm-async-generator-function-prototype
                #:realm-async-generator-prototype #:realm-function-prototype
                #:realm-generator-function-prototype #:realm-generator-prototype #:source
                #:source-text)
  (:import-from :clairn/js/shapes #:add-property #:put #:put-accessor #:root-shape)
  (:import-from :clairn/js/objects #:call0 #:callable-p #:has-own-property #:js-get
                #:js-get-prototype-of #:js-prevent-extensions)
  (:import-from :clairn/js/convert #:flat #:norm-int #:ordinary-has-instance
                #:to-integer-or-infinity)
  (:import-from :clairn/js/function #:%a1 #:%a2 #:%a3 #:%rest #:&argc #:&args #:*native-frame*
                #:apply-vector #:collect-args #:construct-vector #:defnative #:function-name-string
                #:make-native-constructor #:make-native-function #:native #:throw-type-error)
  (:import-from :clairn/js/iteration #:array-to-vector)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:import-from :clairn/js/eval #:create-dynamic-function))
(in-package :clairn/js/builtins-function)

(defun function-source-text (f)
  "The text of Function.prototype.toString for F."
  (cond ((js-closure-p f)
         (let* ((code (clo-code f))
                (source (code-source code)))
           (if (and source (< (code-start code) (code-end code))
                    (<= (code-end code) (length (source-text source))))
               (subseq (source-text source) (code-start code) (code-end code))
               (concatenate 'string "function " (function-name-string f) "() { [native code] }"))))
        ((and (js-function-p f) (fn-call f))
         (concatenate 'string "function " (function-name-string f) "() { [native code] }"))
        (t (throw-type-error "Function.prototype.toString requires that 'this' be a Function"))))

(defun call-bound-function (fn this argc a0 a1 a2 a3 rest)
  (declare (ignore this))
  (let ((target (bound-target fn))
        (bound-args (bound-args fn)))
    (declare (simple-vector bound-args))
    (if (= (length bound-args) 0)
        (funcall (the function (fn-call target)) target (bound-this fn) argc a0 a1 a2 a3 rest)
        (let ((args (collect-args argc a0 a1 a2 a3 rest)))
          (apply-vector target (bound-this fn) (concatenate 'simple-vector bound-args args))))))

(defun construct-bound-function (fn new-target argc a0 a1 a2 a3 rest)
  (let* ((target (bound-target fn))
         (bound-args (bound-args fn))
         (nt (if (eq new-target fn) target new-target)))
    (declare (simple-vector bound-args))
    (if (= (length bound-args) 0)
        (funcall (the function (fn-construct target)) target nt argc a0 a1 a2 a3 rest)
        (construct-vector target
                          (concatenate 'simple-vector bound-args
                                       (collect-args argc a0 a1 a2 a3 rest))
                          nt))))

(defun make-bound-function (target this args)
  (let* ((proto (js-get-prototype-of target))
         (f (make-js-bound :shape (root-shape proto) :slots +no-slots+
                           :call #'call-bound-function
                           :construct (and (fn-construct target) #'construct-bound-function)
                           :realm *realm* :target target :this this :args args)))
    f))

(define-realm-initializer init-function (realm)
  (let* ((proto (realm-function-prototype realm))
         (ctor (make-native-constructor
                "Function" 1
                (native (new-target &args args)
                  (if (eq realm *realm*)
                      (create-dynamic-function :normal args new-target)
                      (let ((*realm* realm)) (create-dynamic-function :normal args new-target))))
                proto)))
    (setf (intrinsic :function realm) ctor)
    (defglobal "Function" ctor)
    (let ((*native-frame* nil))
      (defnative proto "call" 1 (this this-arg &argc argc)
      (let ((c (if (js-function-p this) (fn-call this) nil)))
        (unless c (throw-type-error "Function.prototype.call called on a non-function"))
        (if (<= argc 5)
            (funcall (the function c) this this-arg (max 0 (1- argc))
                     %a1 %a2 %a3 (if (> argc 4) (svref %rest 0) :undefined) nil)
            (funcall (the function c) this this-arg (1- argc)
                     %a1 %a2 %a3 (svref %rest 0) (subseq %rest 1))))))
    (let ((*native-frame* nil))
      (defnative proto "apply" 2 (this this-arg arg-array)
      (unless (callable-p this)
        (throw-type-error "Function.prototype.apply was called on a non-function"))
      (if (or (eq arg-array :undefined) (eq arg-array :null))
          (call0 this this-arg)
          (apply-vector this this-arg (array-to-vector arg-array)))))
    (let ((*native-frame* nil))
      (defnative proto "bind" 1 (this this-arg &args args)
      (unless (callable-p this) (throw-type-error "Bind must be called on a function"))
      (let* ((bound-args (if (> (length args) 1) (subseq args 1) (vector)))
             (f (make-bound-function this this-arg bound-args))
             (length 0))
        (when (has-own-property this (key "length"))
          (let ((target-length (js-get this (key "length"))))
            (when (numberp target-length)
              (cond ((and (floatp target-length) (infinite-p target-length))
                     (setf length (if (> target-length 0) target-length 0)))
                    ((nan-p target-length) (setf length 0))
                    (t (let ((n (to-integer-or-infinity target-length)))
                         (setf length (norm-int (max 0 (- n (length bound-args)))))))))))
        (add-property f (key "length") length +attr-configurable+)
        (let ((name (js-get this (key "name"))))
          (add-property f (key "name")
                        (concatenate 'string "bound " (if (js-string-p name) (flat name) ""))
                        +attr-configurable+))
        f)))
    (defnative proto "toString" 0 (this) (function-source-text this))
    (put proto *symbol-has-instance*
         (setf (intrinsic :function-has-instance realm)
               (make-native-function "[Symbol.hasInstance]" 1
                                     (native (this v) (ordinary-has-instance this v))))
         +attr-none+)
    ;; %ThrowTypeError%
    (let ((thrower (make-native-function
                    "" 0
                    (native (this)
                      ;; As the accessor of Function.prototype.caller and
                      ;; .arguments it gives null for a sloppy function, which
                      ;; old code expects to be able to read.
                      (if (and (js-closure-p this)
                               (clo-code this)
                               (not (code-strict (clo-code this)))
                               (eq (code-kind (clo-code this)) :normal)
                               (not (code-generator (clo-code this)))
                               (not (code-async (clo-code this))))
                          :null
                          (throw-type-error "'caller', 'callee', and 'arguments' properties may not be accessed on strict mode functions or the arguments objects for calls to them"))))))
      (put thrower "length" 0 +attr-none+)
      (put thrower "name" "" +attr-none+)
      (js-prevent-extensions thrower)
      (setf (intrinsic :throw-type-error realm) thrower)
      (put-accessor proto "caller" thrower thrower)
      (put-accessor proto "arguments" thrower thrower))
    ;; GeneratorFunction, AsyncFunction, AsyncGeneratorFunction
    (flet ((dynamic-constructor (name kind proto-object instance-proto key)
             (let ((c (make-native-constructor
                       name 1
                       (native (new-target &args args)
                         (if (eq realm *realm*)
                             (create-dynamic-function kind args new-target)
                             (let ((*realm* realm))
                               (create-dynamic-function kind args new-target))))
                       nil :proto ctor)))
               (put c "prototype" proto-object +attr-none+)
               (put proto-object "constructor" c +attr-configurable+)
               (put proto-object *symbol-to-string-tag* name +attr-configurable+)
               (when instance-proto
                 (put proto-object "prototype" instance-proto +attr-configurable+)
                 (put instance-proto "constructor" proto-object +attr-configurable+))
               (setf (intrinsic key realm) c)
               (setf (intrinsic (intern (concatenate 'string (symbol-name key) "-PROTOTYPE")
                                        :keyword)
                                realm)
                     proto-object)
               c)))
      (dynamic-constructor "GeneratorFunction" :generator
                           (realm-generator-function-prototype realm)
                           (realm-generator-prototype realm) :generator-function)
      (dynamic-constructor "AsyncFunction" :async
                           (realm-async-function-prototype realm) nil :async-function)
      (dynamic-constructor "AsyncGeneratorFunction" :async-generator
                           (realm-async-generator-function-prototype realm)
                           (realm-async-generator-prototype realm) :async-generator-function))))
