;;;; Realms: the global object and the intrinsic objects.
;;;;
;;;; MAKE-REALM creates the bare intrinsic objects that the engine itself
;;;; needs, then runs the realm initializers: each file of built-ins
;;;; registers one with DEFINE-REALM-INITIALIZER to add its constructors,
;;;; prototypes and functions.

(defpackage :clairn/js/realm
  (:use :cl :clairn.util)
  (:import-from :clairn/js/float #:with-float-traps-masked-portably)
  (:import-from :clairn/js/unicode #:utf16-to-lisp-string)
  (:import-from :clairn/js/types #:%make-array #:%make-object #:%make-realm #:*max-depth* #:*realm*
                #:*vm* #:+attr-configurable+ #:+attr-hidden+ #:+no-slots+ #:js-error-p
                #:js-object-p #:js-symbol-p #:key #:make-js-native #:realm
                #:realm-aggregate-error-prototype #:realm-array-iterator-prototype
                #:realm-array-prototype #:realm-array-shape #:realm-async-function-prototype
                #:realm-async-generator-function-prototype #:realm-async-generator-prototype
                #:realm-async-iterator-prototype #:realm-bigint-prototype #:realm-boolean-prototype
                #:realm-enter #:realm-error-prototype #:realm-eval-error-prototype
                #:realm-function-prototype #:realm-function-shape
                #:realm-generator-function-prototype #:realm-generator-prototype #:realm-global
                #:realm-global-this #:realm-iterator-prototype #:realm-number-prototype
                #:realm-object-prototype #:realm-object-shape #:realm-promise-prototype
                #:realm-range-error-prototype #:realm-reference-error-prototype
                #:realm-regexp-prototype #:realm-string-prototype #:realm-symbol-prototype
                #:realm-syntax-error-prototype #:realm-type-error-prototype
                #:realm-uri-error-prototype #:source #:source-column-offset #:source-line-offset
                #:source-line-starts #:source-name #:source-text #:vm #:vm-coroutine #:vm-depth
                #:vm-exception #:vm-multi-realm #:vm-positions #:vm-realm-count #:vm-throw-position
                #:vm-throw-value)
  (:import-from :clairn/js/shapes #:make-dictionary-shape #:object-to-dictionary #:put #:root-shape)
  (:import-from :clairn/js/objects #:%js-throw #:%thrown #:js-get #:js-try #:key-display)
  (:import-from :clairn/js/convert #:make-wrapper #:to-string)
  (:import-from :clairn/js/function #:call-in-realm #:error-stack-string #:function-shape-for
                #:native #:source-line-column #:throw-range-error)
  (:import-from :clairn/js/exotics #:make-string-wrapper-with-proto)
  (:export #:call-in-realm #:defglobal #:define-realm-initializer #:exception-location
           #:js-condition #:js-condition-message #:js-condition-stack #:js-condition-value
           #:make-realm #:with-function-realm #:with-realm))
(in-package :clairn/js/realm)

(defvar *realm-initializers* '() "alist name -> function of the realm, in order of definition")

(defmacro define-realm-initializer (name (realm) &body body)
  "Define what the built-ins of one family add to a new realm.  BODY runs
with *REALM* bound to the new realm, also in the variable REALM."
  `(progn
     (defun ,name (,realm)
       (declare (ignorable ,realm))
       ,@body)
     (let ((entry (assoc ',name *realm-initializers*)))
       (if entry
           (setf (cdr entry) #',name)
           (setf *realm-initializers*
                 (append *realm-initializers* (list (cons ',name #',name))))))
     ',name))

(defun defglobal (name value &optional (attrs +attr-hidden+))
  "Define the global variable NAME (a property of the global object)."
  (put (realm-global *realm*) name value attrs))

(defun make-realm (&key (max-depth nil))
  "A new realm with all the built-ins."
  (when max-depth (setf *max-depth* max-depth))
  (with-float-traps-masked-portably
    (let* ((realm (%make-realm))
           (*realm* realm))
      (when (> (incf (vm-realm-count *vm*)) 1)
        (setf (vm-multi-realm *vm*) t))
      (let ((op (%make-object (make-dictionary-shape :null) +no-slots+)))
        (setf (realm-object-prototype realm) op
              (realm-object-shape realm) (root-shape op))
        (let ((fp (make-js-native :shape (make-dictionary-shape op) :slots +no-slots+
                                  :call (native (this) :undefined)
                                  :realm realm)))
          (setf (realm-function-prototype realm) fp)
          (put fp "length" 0 +attr-configurable+)
          (put fp "name" "" +attr-configurable+)
          (setf (realm-function-shape realm) (function-shape-for fp)))
        (let ((ap (%make-array (make-dictionary-shape op) +no-slots+ nil 0)))
          (setf (realm-array-prototype realm) ap
                (realm-array-shape realm) (root-shape ap)))
        (flet ((plain (&optional (proto op)) (%make-object (root-shape proto) +no-slots+)))
          (let ((ep (plain)))
            (setf (realm-error-prototype realm) ep
                  (realm-type-error-prototype realm) (plain ep)
                  (realm-range-error-prototype realm) (plain ep)
                  (realm-reference-error-prototype realm) (plain ep)
                  (realm-syntax-error-prototype realm) (plain ep)
                  (realm-eval-error-prototype realm) (plain ep)
                  (realm-uri-error-prototype realm) (plain ep)
                  (realm-aggregate-error-prototype realm) (plain ep)))
          (setf (realm-string-prototype realm) (make-string-wrapper-with-proto "" op)
                (realm-number-prototype realm) (make-wrapper op 0)
                (realm-boolean-prototype realm) (make-wrapper op nil)
                (realm-symbol-prototype realm) (plain)
                (realm-bigint-prototype realm) (plain)
                (realm-promise-prototype realm) (plain)
                (realm-regexp-prototype realm) (plain))
          (let ((ip (plain)))
            (setf (realm-iterator-prototype realm) ip
                  (realm-array-iterator-prototype realm) (plain ip)
                  (realm-generator-prototype realm) (plain ip)))
          (let ((aip (plain)))
            (setf (realm-async-iterator-prototype realm) aip
                  (realm-async-generator-prototype realm) (plain aip)))
          (let ((fp (realm-function-prototype realm)))
            (setf (realm-generator-function-prototype realm) (plain fp)
                  (realm-async-function-prototype realm) (plain fp)
                  (realm-async-generator-function-prototype realm) (plain fp)))
          (let ((global (plain)))
            (object-to-dictionary global)
            (setf (realm-global realm) global
                  (realm-global-this realm) global))))
      (dolist (entry *realm-initializers*)
        (funcall (cdr entry) realm))
      realm)))

(defmacro with-realm ((realm) &body body)
  "Evaluate BODY with REALM current, where JavaScript code can run: float
traps are masked, and a JavaScript exception that BODY does not catch is
signalled as the Lisp condition JS-CONDITION."
  `(call-with-realm ,realm (lambda () ,@body)))

(define-condition js-condition (error)
  ((value :initarg :value :reader js-condition-value)
   (message :initarg :message :reader js-condition-message)
   (stack :initarg :stack :reader js-condition-stack))
  (:report (lambda (c stream)
             (format stream "JavaScript exception: ~A" (js-condition-message c)))))

(defvar *in-javascript* nil "True inside CALL-WITH-REALM.")

(defun source-line-column (source offset)
  "Two values: the 1-based line and column (in UTF-16 code units) of the
OFFSET into the text of SOURCE.  Lines end with LF, CR, CRLF, U+2028 or U+2029."
  (let ((starts (source-line-starts source)))
    (unless starts
      (let* ((text (source-text source))
             (n (length text))
             (list (list 0)))
        (dotimes (i n)
          (let ((c (char-code (char text i))))
            (when (or (= c 10) (= c #x2028) (= c #x2029)
                      (and (= c 13) (not (and (< (1+ i) n) (= (char-code (char text (1+ i))) 10)))))
              (push (1+ i) list))))
        (setf starts (coerce (nreverse list) 'simple-vector)
              (source-line-starts source) starts)))
    ;; the last line start <= OFFSET
    (let ((lo 0) (hi (1- (length starts))))
      (declare (fixnum lo hi))
      (loop while (< lo hi)
            do (let ((mid (ceiling (+ lo hi) 2)))
                 (if (<= (svref starts mid) offset)
                     (setf lo mid)
                     (setf hi (1- mid)))))
      (values (+ 1 lo (source-line-offset source))
              (+ 1 (- offset (svref starts lo))
                 (if (= lo 0) (source-column-offset source) 0))))))

(defun exception-location (value)
  "Where the exception VALUE was thrown, if it is the last value thrown and
that was in code with recorded positions: three values, the 1-based line
and column and the name of the source.  NIL otherwise."
  (let* ((vm *vm*)
         (position (and (eq value (vm-throw-value vm)) (vm-throw-position vm))))
    (when position
      (multiple-value-bind (line column) (source-line-column (car position) (cdr position))
        (values line column (source-name (car position)))))))

(defun describe-exception (value)
  "Two values: a Lisp string describing the thrown VALUE and its stack."
  (let ((message
          (js-try
           (cond ((js-error-p value)
                  (let ((name (js-get value (key "name")))
                        (message (js-get value (key "message"))))
                    (format nil "~A: ~A"
                            (utf16-to-lisp-string (to-string name))
                            (utf16-to-lisp-string (to-string message)))))
                 ((js-object-p value)
                  (utf16-to-lisp-string (to-string value)))
                 (t (utf16-to-lisp-string (to-string (if (js-symbol-p value)
                                                         (key-display value)
                                                         value)))))
           (e) (declare (ignore e)) "(an exception whose description throws)"))
        (stack (if (js-error-p value)
                   (js-try (utf16-to-lisp-string (error-stack-string value))
                           (e) (declare (ignore e)) "")
                   "")))
    (values message stack)))

(defun call-in-realm (realm thunk &optional native)
  "Call THUNK, the body of a function of REALM called from the code of
another realm, with REALM current, as the embedder enters it (its window).
NATIVE: the function is a built-in one (the caller is still the incumbent)."
  (declare (function thunk))
  (let ((*realm* realm)
        (enter (realm-enter realm)))
    (if enter
        (funcall (the function enter) thunk native)
        (funcall thunk))))

(defmacro with-function-realm ((vm realm &optional native) &body body)
  "BODY, the body of a function of REALM: in REALM when it is not the
current one (once more than one realm has been made)."
  `(flet ((%body () ,@body))
     (declare (inline %body))
     (if (and (vm-multi-realm ,vm) (not (eq *realm* ,realm)))
         (call-in-realm ,realm #'%body ,native)
         (%body))))

(defun call-with-realm (realm function)
  (if (and *in-javascript* (eq realm *realm*))
      (funcall function)
      (let ((*realm* realm)
            (vm *vm*))
        ;; (what ran at this depth before is not the caller of what runs now)
        (unless *in-javascript*
          (let ((d (vm-depth vm)))
            (when (< -1 d (length (vm-positions vm)))
              (setf (svref (vm-positions vm) d) nil))))
        (let ((*in-javascript* t))
        (with-float-traps-masked-portably
          (let* ((depth (vm-depth vm))
                 (coroutine (vm-coroutine vm))
                 (values (multiple-value-list
                          (catch '%js-throw
                            (handler-case (funcall function)
                              ;; the Lisp stack ran out before the depth
                              ;; limit of the engine was reached
                              (storage-condition ()
                                (setf (vm-depth vm) depth)
                                (throw-range-error "Maximum call stack size exceeded")))))))
            (cond ((eq (first values) '%thrown)
                   (setf (vm-depth vm) depth
                         (vm-coroutine vm) coroutine)
                   (let ((value (vm-exception vm)))
                     (multiple-value-bind (message stack) (describe-exception value)
                       (error 'js-condition :value value :message message :stack stack))))
                  (t (values-list values)))))))))
