;;;; Built-ins: Symbol and Boolean.

(defpackage :clairn/js/builtins-symbol
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:*symbol-to-primitive* #:*symbol-to-string-tag*
                #:*well-known-symbols* #:+attr-configurable+ #:+attr-none+ #:intrinsic
                #:js-symbol-p #:js-symbol-registry-key #:js-wrapper-p #:key #:make-js-symbol
                #:pkey-name #:realm #:realm-boolean-prototype #:realm-symbol-prototype
                #:wrapper-value)
  (:import-from :clairn/js/shapes #:put)
  (:import-from :clairn/js/convert #:display #:make-wrapper #:to-string #:truthy)
  (:import-from :clairn/js/function #:defgetter #:defnative #:get-prototype-from-constructor
                #:make-native-constructor #:make-native-function #:native #:throw-type-error)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer))
(in-package :clairn/js/builtins-symbol)

;;; ---- Symbol

(defvar *global-symbol-registry* (make-hash-table :test 'equal)
  "The GlobalSymbolRegistry: key string -> symbol.  One for all the realms.")

(defun this-symbol-value (this method)
  "thisSymbolValue."
  (cond ((js-symbol-p this) this)
        ((and (js-wrapper-p this) (js-symbol-p (wrapper-value this)))
         (wrapper-value this))
        (t (throw-type-error "~A requires that 'this' be a Symbol" method))))

(defun symbol-descriptive-string (symbol)
  "SymbolDescriptiveString."
  (let ((description (pkey-name symbol)))
    (if (stringp description)
        (concatenate 'simple-string "Symbol(" description ")")
        "Symbol()")))

(defun symbol-for (string)
  "Symbol.for: the symbol registered under the simple string STRING."
  (or (gethash string *global-symbol-registry*)
      (let ((symbol (make-js-symbol string)))
        (setf (js-symbol-registry-key symbol) string)
        (setf (gethash string *global-symbol-registry*) symbol))))

(define-realm-initializer init-symbol (realm)
  (let* ((proto (realm-symbol-prototype realm))
         (ctor (make-native-constructor
                "Symbol" 0
                (native (new-target description)
                  (unless (eq new-target :undefined)
                    (throw-type-error "Symbol is not a constructor"))
                  (make-js-symbol (if (eq description :undefined)
                                      :undefined
                                      (to-string description))))
                proto)))
    (setf (intrinsic :symbol realm) proto
          (intrinsic :symbol-constructor realm) ctor)
    (defglobal "Symbol" ctor)
    (defnative ctor "for" 1 (this key)
      (symbol-for (to-string key)))
    (defnative ctor "keyFor" 1 (this symbol)
      (unless (js-symbol-p symbol)
        (throw-type-error "~A is not a symbol" (display symbol)))
      (let ((key (js-symbol-registry-key symbol)))
        (if (stringp key) key :undefined)))
    (loop for (name . symbol) in *well-known-symbols*
          do (put ctor name symbol +attr-none+))
    (defnative proto "toString" 0 (this)
      (symbol-descriptive-string (this-symbol-value this "Symbol.prototype.toString")))
    (defnative proto "valueOf" 0 (this)
      (this-symbol-value this "Symbol.prototype.valueOf"))
    (defgetter proto "description" (this)
      (let ((description (pkey-name (this-symbol-value this "Symbol.prototype.description"))))
        (if (stringp description) description :undefined)))
    (put proto *symbol-to-primitive*
         (make-native-function
          *symbol-to-primitive* 1
          (native (this hint)
            (this-symbol-value this "Symbol.prototype [ @@toPrimitive ]")))
         +attr-configurable+)
    (put proto *symbol-to-string-tag* "Symbol" +attr-configurable+)))

;;; ---- Boolean

(defun this-boolean-value (this method)
  "thisBooleanValue."
  (cond ((eq this t) t)
        ((eq this nil) nil)
        ((and (js-wrapper-p this)
              (let ((v (wrapper-value this))) (or (eq v t) (eq v nil))))
         (wrapper-value this))
        (t (throw-type-error "~A requires that 'this' be a Boolean" method))))

(define-realm-initializer init-boolean (realm)
  (let* ((proto (realm-boolean-prototype realm))
         (ctor (make-native-constructor
                "Boolean" 1
                (native (new-target value)
                  (let ((b (truthy value)))
                    (if (eq new-target :undefined)
                        b
                        (make-wrapper (get-prototype-from-constructor new-target :boolean)
                                      b))))
                proto)))
    (setf (intrinsic :boolean-constructor realm) ctor)
    (defglobal "Boolean" ctor)
    (defnative proto "toString" 0 (this)
      (if (this-boolean-value this "Boolean.prototype.toString") "true" "false"))
    (defnative proto "valueOf" 0 (this)
      (this-boolean-value this "Boolean.prototype.valueOf"))))
