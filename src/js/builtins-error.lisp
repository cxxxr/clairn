;;;; Built-ins: Error and its subclasses.

(defpackage :clairn/js/builtins-error
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:+attr-hidden+ #:intrinsic #:js-error-p #:js-object-p #:key
                #:realm #:realm-aggregate-error-prototype #:realm-error-prototype
                #:realm-eval-error-prototype #:realm-function-prototype
                #:realm-range-error-prototype #:realm-reference-error-prototype
                #:realm-syntax-error-prototype #:realm-type-error-prototype
                #:realm-uri-error-prototype)
  (:import-from :clairn/js/shapes #:make-array-from-list #:put #:put-accessor)
  (:import-from :clairn/js/objects #:define-data-property #:js-get #:js-has-property)
  (:import-from :clairn/js/convert #:to-string)
  (:import-from :clairn/js/function #:&fn #:*native-frame* #:defnative #:error-stack-string
                #:get-prototype-from-constructor #:make-error-object #:make-native-constructor
                #:make-native-function #:native #:throw-type-error)
  (:import-from :clairn/js/iteration #:iterable-to-list)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:export #:make-error-constructor))
(in-package :clairn/js/builtins-error)

(defun install-error-cause (error options)
  (when (and (js-object-p options) (js-has-property options (key "cause")))
    (define-data-property error (key "cause") (js-get options (key "cause")) +attr-hidden+)))

(defun make-error-constructor (realm name proto default-key parent &optional (global t))
  (let ((ctor (make-native-constructor
               name 1
               (native (new-target message options &fn fn)
                 (let* ((nt (if (eq new-target :undefined) fn new-target))
                        (proto (get-prototype-from-constructor nt default-key))
                        (e (make-error-object
                            proto
                            (if (eq message :undefined) :undefined (to-string message)))))
                   (install-error-cause e options)
                   e))
               proto
               :proto (or parent (realm-function-prototype realm)))))
    (put proto "name" name +attr-hidden+)
    (put proto "message" "" +attr-hidden+)
    (setf (intrinsic default-key realm) proto)
    (when global (defglobal name ctor))
    ctor))

(define-realm-initializer init-error (realm)
  ;; V8 leaves the calls of the error constructors out of the stack trace
  (let* ((*native-frame* nil)
         (proto (realm-error-prototype realm))
         (ctor (make-error-constructor realm "Error" proto :error nil)))
    (setf (intrinsic :error-constructor realm) ctor)
    (defnative proto "toString" 0 (this)
      (unless (js-object-p this)
        (throw-type-error "Error.prototype.toString requires that 'this' be an Object"))
      (let* ((name (js-get this (key "name")))
             (message (js-get this (key "message")))
             (name (if (eq name :undefined) "Error" (to-string name)))
             (message (if (eq message :undefined) "" (to-string message))))
        (cond ((= (length name) 0) message)
              ((= (length message) 0) name)
              (t (concatenate 'string name ": " message)))))
    ;; stack: an accessor on the prototype; assigning makes an own property
    (put-accessor proto "stack"
                  (make-native-function
                   "get stack" 0
                   (native (this)
                     (if (js-error-p this) (error-stack-string this) :undefined)))
                  (make-native-function
                   "set stack" 1
                   (native (this value)
                     (when (js-object-p this)
                       (define-data-property this (key "stack") value +attr-hidden+))
                     :undefined)))
    (defnative ctor "captureStackTrace" 1 (this object)
      (when (js-object-p object)
        (define-data-property object (key "stack") "" +attr-hidden+))
      :undefined)
    (make-error-constructor realm "TypeError" (realm-type-error-prototype realm) :type-error ctor)
    (make-error-constructor realm "RangeError" (realm-range-error-prototype realm) :range-error ctor)
    (make-error-constructor realm "ReferenceError" (realm-reference-error-prototype realm)
                            :reference-error ctor)
    (make-error-constructor realm "SyntaxError" (realm-syntax-error-prototype realm)
                            :syntax-error ctor)
    (make-error-constructor realm "EvalError" (realm-eval-error-prototype realm) :eval-error ctor)
    (make-error-constructor realm "URIError" (realm-uri-error-prototype realm) :uri-error ctor)
    ;; AggregateError(errors, message, options)
    (let* ((aproto (realm-aggregate-error-prototype realm))
           (actor (make-native-constructor
                   "AggregateError" 2
                   (native (new-target errors message options &fn fn)
                     (let* ((nt (if (eq new-target :undefined) fn new-target))
                            (proto (get-prototype-from-constructor nt :aggregate-error))
                            (e (make-error-object
                                proto
                                (if (eq message :undefined) :undefined (to-string message)))))
                       (install-error-cause e options)
                       (define-data-property e (key "errors")
                         (make-array-from-list (iterable-to-list errors)) +attr-hidden+)
                       e))
                   aproto :proto ctor)))
      (put aproto "name" "AggregateError" +attr-hidden+)
      (put aproto "message" "" +attr-hidden+)
      (setf (intrinsic :aggregate-error realm) aproto)
      (defglobal "AggregateError" actor))))
