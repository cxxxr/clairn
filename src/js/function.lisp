;;;; Functions: the calling convention, native functions, closures, errors.
;;;;
;;;; The calling convention.  Every function object has a CALL slot holding
;;;; a Lisp function of eight arguments:
;;;;
;;;;     (lambda (fn this argc a0 a1 a2 a3 rest) ...)
;;;;
;;;; FN is the function object itself, ARGC the number of arguments, A0..A3
;;;; the first four (:undefined when absent: the caller must pass
;;;; :undefined for the ones it does not have), REST a simple vector with
;;;; the arguments from the fifth on (NIL when ARGC <= 4; otherwise at least
;;;; ARGC - 4 long).  So a call with at most four arguments allocates nothing.
;;;;
;;;; A constructor also has a CONSTRUCT slot:
;;;;
;;;;     (lambda (fn new-target argc a0 a1 a2 a3 rest) ...) -> object

(defpackage :clairn/js/function
  (:use :cl :clairn/util)
  (:import-from :clairn/js/types #:%make-object #:*budget* #:*call-stack* #:*depth*
                #:*interrupt-hook* #:*max-depth* #:*new-target* #:*positions* #:*realm*
                #:*receivers* #:*symbol-species* #:*symbol-to-string-tag* #:*vm*
                #:+attr-configurable+ #:+attr-hidden+ #:+attr-none+ #:+attr-writable+ #:+no-slots+
                #:accessor-getter #:accessor-p #:accessor-setter #:bound-target #:clo-code #:code
                #:code-async #:code-entry #:code-generator #:code-kind #:code-line #:code-name
                #:code-param-count #:code-shape-cache #:code-shared #:code-source #:code-uses-new-target
                #:error-stack #:fn-call #:fn-construct #:fn-realm #:intrinsic #:js-bound-p
                #:js-closure-p #:js-function-p #:js-object-p #:js-proxy-p #:js-string-p
                #:js-symbol-p #:key #:make-js-closure #:make-js-error #:make-js-native #:obj-shape
                #:obj-slots #:pkey-name #:pkey-p #:proxy-handler #:proxy-target #:realm
                #:realm-array-prototype #:realm-async-function-prototype
                #:realm-async-generator-function-prototype #:realm-async-generator-prototype
                #:realm-boolean-prototype #:realm-closure-shape #:realm-code-entries #:realm-error-prototype
                #:realm-eval-error-prototype #:realm-function-prototype #:realm-function-shape
                #:realm-generator-function-prototype #:realm-generator-prototype #:realm-global
                #:realm-number-prototype #:realm-object-prototype #:realm-promise-prototype
                #:realm-range-error-prototype #:realm-reference-error-prototype
                #:realm-regexp-prototype #:realm-string-prototype #:realm-syntax-error-prototype
                #:realm-type-error-prototype #:realm-uri-error-prototype #:rope #:shape
                #:shape-lazy #:source #:source-name #:vm #:vm-depth #:vm-max-depth #:vm-multi-realm
                #:vm-positions #:vm-receivers #:vm-stack)
  (:import-from :clairn/js/shapes #:add-property #:get-slot-value #:info-index #:make-object
                #:obj-proto #:put #:put-accessor #:root-shape #:shape-extend #:shape-lookup)
  (:import-from :clairn/js/objects #:%lazy #:call0 #:constructor-p #:js-get #:js-throw
                #:materialize-lazy #:ordinary-own-keys #:throw-not-callable #:throw-range-error
                #:throw-type-error)
  (:import-from :clairn/js/convert #:display #:flat #:integer-to-js-string #:js-string-length
                #:js-typeof)
  (:export #:%a0 #:%a1 #:%a2 #:%a3 #:%argc #:%construct #:%rest #:&argc #:&args #:&fn
           #:*native-frame* #:apply-vector #:closure-shape #:collect-args #:construct-vector
           #:constructed-shape #:count-step #:defgetter #:defnative #:defsetter #:display-callee
           #:ensure-code-entry #:error-stack-string #:function-name-for-key #:function-name-string #:function-realm
           #:function-shape-for #:get-prototype-from-constructor #:make-closure #:make-error-object
           #:make-js-error-of #:make-native-constructor #:make-native-function #:materialize-lazy
           #:native #:ordinary-create-from-constructor #:run-interrupt-hook #:set-function-name
           #:species-constructor #:throw-error #:throw-range-error #:throw-reference-error
           #:throw-stack-overflow #:throw-syntax-error #:throw-type-error #:with-call-depth #:with-native-frame)
  ;; Forward declarations: this file calls these first; their definitions are in realm.lisp,
  ;; compile-core.lisp (which import them from here).
  (:export #:call-in-realm #:compile-code-entry #:source-line-column))
(in-package :clairn/js/function)

;;; ---- defining native functions

(defmacro native ((&rest lambda-list) &body body)
  "A Lisp function following the calling convention.  LAMBDA-LIST is
  (THIS ARG...) followed by any of: &ARGS VAR (a fresh simple vector of all
the arguments), &ARGC VAR, &FN VAR (the function object), &REST-FROM VAR
 (a fresh list of the arguments after the named ones).  THIS and the ARGs
are variable names; missing arguments are :undefined."
  (let ((this (or (first lambda-list) (gensym "THIS")))
        (positional '()) (args-var nil) (argc-var nil) (fn-var nil) (rest-var nil)
        (ll (rest lambda-list)))
    (loop while ll
          do (let ((x (pop ll)))
               (cond ((eq x '&args) (setf args-var (pop ll)))
                     ((eq x '&argc) (setf argc-var (pop ll)))
                     ((eq x '&fn) (setf fn-var (pop ll)))
                     ((eq x '&rest-from) (setf rest-var (pop ll)))
                     (t (push x positional)))))
    (setf positional (nreverse positional))
    (let ((fixed (list '%a0 '%a1 '%a2 '%a3)))
      `(lambda (%fn ,this %argc %a0 %a1 %a2 %a3 %rest)
         (declare (ignorable %fn ,this %argc %a0 %a1 %a2 %a3 %rest)
                  (type fixnum %argc))
         (let* (,@(loop for name in positional
                        for i from 0
                        collect (if (< i 4)
                                    `(,name ,(nth i fixed))
                                    `(,name (if (> %argc ,i) (svref %rest ,(- i 4)) :undefined))))
                ,@(when args-var `((,args-var (collect-args %argc %a0 %a1 %a2 %a3 %rest))))
                ,@(when argc-var `((,argc-var %argc)))
                ,@(when fn-var `((,fn-var %fn)))
                ,@(when rest-var
                    `((,rest-var (let ((all (collect-args %argc %a0 %a1 %a2 %a3 %rest)))
                                   (loop for i from ,(length positional) below %argc
                                         collect (svref all i)))))))
           (declare (ignorable ,@positional))
           ,@body)))))

(defun collect-args (argc a0 a1 a2 a3 rest)
  "The arguments of a call as a fresh simple vector."
  (declare (optimize speed) (fixnum argc))
  (let ((v (make-array argc)))
    (when (> argc 0) (setf (svref v 0) a0)
      (when (> argc 1) (setf (svref v 1) a1)
        (when (> argc 2) (setf (svref v 2) a2)
          (when (> argc 3) (setf (svref v 3) a3)
            (when (> argc 4)
              (replace v (the simple-vector rest) :start1 4 :end2 (- argc 4)))))))
    v))

(defun apply-vector (f this args &optional (start 0) (end (length args)))
  "Call F with the arguments in the simple vector ARGS (from START)."
  (declare (simple-vector args) (fixnum start end))
  (let ((n (- end start))
        (c (if (js-function-p f) (fn-call f) nil)))
    (unless c (throw-not-callable f))
    (macrolet ((arg (i) `(if (> n ,i) (svref args (+ start ,i)) :undefined)))
      (funcall (the function c) f this n (arg 0) (arg 1) (arg 2) (arg 3)
               (if (> n 4) (subseq args (+ start 4) end) nil)))))

(defun apply-list (f this list)
  (apply-vector f this (coerce list 'simple-vector)))

(defun js-call (f this &rest args)
  "Call the JavaScript function F with THIS and ARGS."
  (declare (dynamic-extent args))
  (if (null args)
      (call0 f this)
      (apply-vector f this (coerce args 'simple-vector))))

(defun construct-vector (f args &optional (new-target f) (start 0) (end (length args)))
  "Construct(F, args, newTarget)."
  (declare (simple-vector args) (fixnum start end))
  (let ((n (- end start))
        (c (if (js-function-p f) (fn-construct f) nil)))
    (unless c (throw-type-error "~A is not a constructor" (display-callee f)))
    (macrolet ((arg (i) `(if (> n ,i) (svref args (+ start ,i)) :undefined)))
      (funcall (the function c) f new-target n (arg 0) (arg 1) (arg 2) (arg 3)
               (if (> n 4) (subseq args (+ start 4) end) nil)))))

(defun js-construct (f &rest args)
  (construct-vector f (coerce args 'simple-vector)))

(defmacro %construct (f new-target argc &optional (a0 :undefined) (a1 :undefined)
                                          (a2 :undefined) (a3 :undefined) (rest nil))
  (let ((fn (gensym)) (c (gensym)))
    `(let* ((,fn ,f)
            (,c (if (js-function-p ,fn) (fn-construct ,fn) nil)))
       (if ,c
           (funcall (the function ,c) ,fn ,new-target ,argc ,a0 ,a1 ,a2 ,a3 ,rest)
           (throw-type-error "~A is not a constructor" (display-callee ,fn))))))

(defun display-callee (f)
  (cond ((js-function-p f)
         (let ((name (function-name-string f)))
           (if (string= name "") "function" name)))
        (t (display f))))

(defun throw-not-callable (f)
  (throw-type-error "~A is not a function" (display-callee f)))

(defun function-name-string (f)
  (let ((name (get-slot-value f (key "name"))))
    (if (stringp name) name "")))

;;; ---- native function objects

(defun function-name-for-key (name &optional prefix)
  "The name of a function that is the value of the property NAME."
  (let ((base (cond ((stringp name) name)
                    ((js-symbol-p name)
                     (if (stringp (pkey-name name))
                         (concatenate 'string "[" (pkey-name name) "]")
                         ""))
                    ((pkey-p name) (pkey-name name))
                    ((integerp name) (integer-to-js-string name))
                    (t ""))))
    (if prefix (concatenate 'string prefix " " base) base)))

(defvar *native-frame* t
  "The default of the FRAME argument of MAKE-NATIVE-FUNCTION: whether the
calls of a native function are frames of the stack trace (as those of V8's
builtins are; not those of Function.prototype.call, nor of the DOM).")

(defun make-native-function (name length function &key (realm *realm*) data
                                                    (proto (realm-function-prototype realm))
                                                    (frame *native-frame*))
  "A function object whose behaviour is FUNCTION (see NATIVE).  NAME is a
string (or a symbol key), LENGTH its number of expected arguments.  FRAME:
its calls appear in stack traces."
  (make-js-native :shape (if (eq proto (realm-function-prototype realm))
                             (realm-function-shape realm)
                             (function-shape-for proto))
                  :slots (vector length (function-name-for-key name))
                  :call (native-in-realm function realm frame) :realm realm :data data))

(defmacro with-native-frame ((vm fn receiver) &body body)
  "Evaluate BODY as the call of the native function FN with this RECEIVER:
one level of the call stack, which a stack trace shows."
  `(let ((%d (vm-depth ,vm)))
     (declare (fixnum %d))
     (when (>= %d (the fixnum (vm-max-depth ,vm))) (throw-stack-overflow))
     (setf (vm-depth ,vm) (1+ %d)
           (svref (vm-stack ,vm) (1+ %d)) ,fn
           (svref (vm-positions ,vm) (1+ %d)) nil
           (svref (vm-receivers ,vm) (1+ %d)) ,receiver)
     (multiple-value-prog1 (progn ,@body)
       (setf (vm-depth ,vm) %d))))

(defun native-in-realm (function realm &optional frame construct)
  "FUNCTION, the behaviour of a native function of REALM (see NATIVE), that
runs in REALM when the code of another realm calls it: the objects and the
exceptions it makes are those of REALM.  FRAME: its calls are frames of the
call stack; CONSTRUCT: they are those of new."
  (declare (function function))
  (let ((vm *vm*))
    (macrolet ((run ()
                 `(if (and (vm-multi-realm vm) (not (eq *realm* realm)))
                      (call-in-realm realm
                                     (lambda () (funcall function fn this argc a0 a1 a2 a3 rest))
                                     t)
                      (funcall function fn this argc a0 a1 a2 a3 rest))))
      (cond ((not frame)
             (lambda (fn this argc a0 a1 a2 a3 rest) (run)))
            (construct
             (lambda (fn this argc a0 a1 a2 a3 rest)
               (with-native-frame (vm fn '%construct) (run))))
            (t
             (lambda (fn this argc a0 a1 a2 a3 rest)
               (with-native-frame (vm fn this) (run))))))))

(defun function-shape-for (proto)
  "The shape of a function with the properties length and name whose
prototype is PROTO."
  (let* ((root (root-shape proto))
         (s1 (shape-extend root (key "length") +attr-configurable+)))
    (shape-extend s1 (key "name") +attr-configurable+)))

(defun make-native-constructor (name length function prototype
                                &key (realm *realm*) call
                                  (proto (realm-function-prototype realm))
                                  (prototype-attrs +attr-none+))
  "A constructor.  FUNCTION is (native (new-target arg...) ...): called
with new.target (or :undefined when the constructor is called as a
function, unless CALL, a NATIVE function for that case, is given).
PROTOTYPE becomes its prototype property (and gets a constructor property)."
  (let ((f (make-native-function name length
                                 (or call
                                     (lambda (fn this argc a0 a1 a2 a3 rest)
                                       (declare (ignore this))
                                       (funcall function fn :undefined argc a0 a1 a2 a3 rest)))
                                 :realm realm :proto proto)))
    (setf (fn-construct f) (native-in-realm function realm *native-frame* t))
    (when prototype
      (put f "prototype" prototype prototype-attrs)
      (put prototype "constructor" f +attr-hidden+))
    f))

(defmacro defnative (object name length (&rest lambda-list) &body body)
  "Define the method NAME (a string or a form giving a symbol key) of
OBJECT (evaluated)."
  (let ((n (gensym)))
    `(let ((,n ,name))
       (put ,object ,n (make-native-function ,n ,length (native ,lambda-list ,@body))))))

(defmacro defgetter (object name (&rest lambda-list) &body body)
  (let ((n (gensym)))
    `(let ((,n ,name))
       (put-accessor ,object ,n
                     (make-native-function (function-name-for-key ,n "get") 0
                                           (native ,lambda-list ,@body))
                     (let ((old (get-slot-value ,object ,n)))
                       (and (accessor-p old) (accessor-setter old)))))))

(defmacro defsetter (object name (&rest lambda-list) &body body)
  (let ((n (gensym)))
    `(let ((,n ,name))
       (put-accessor ,object ,n
                     (let ((old (get-slot-value ,object ,n)))
                       (and (accessor-p old) (accessor-getter old)))
                     (make-native-function (function-name-for-key ,n "set") 1
                                           (native ,lambda-list ,@body))))))

;;; ---- errors

(defconstant +stack-trace-limit+ 10 "The frames a stack trace shows (V8's default).")

(defun capture-stack ()
  "The active calls, innermost first (at most +STACK-TRACE-LIMIT+): a list of
(function . position), where the function is NIL for the code of a script,
and the position (SOURCE . offset) is where that call is, or NIL."
  (let* ((frames '())
         (vm *vm*)
         (stack (vm-stack vm))
         (positions (vm-positions vm))
         (n 0))
    (declare (fixnum n))
    (loop for d of-type fixnum from (min (vm-depth vm) (1- (length stack))) downto 0
          while (< n +stack-trace-limit+)
          do (let ((fn (if (> d 0) (svref stack d) nil))
                   (position (svref positions d)))
               (when (or (js-function-p fn) position)
                 (push (list* (and (js-function-p fn) fn) position
                              (if (> d 0) (svref (vm-receivers vm) d) :undefined))
                       frames)
                 (incf n))))
    (nreverse frames)))

(defun make-error-object (proto message)
  (let ((e (make-js-error :shape (root-shape proto) :slots +no-slots+)))
    (setf (error-stack e) (capture-stack))
    (unless (eq message :undefined)
      (add-property e (key "message") message +attr-hidden+))
    e))

(defun make-js-error-of (type message)
  "A new error object of TYPE: :error :type-error :range-error
:reference-error :syntax-error :eval-error :uri-error."
  (make-error-object
   (ecase type
     (:error (realm-error-prototype *realm*))
     (:type-error (realm-type-error-prototype *realm*))
     (:range-error (realm-range-error-prototype *realm*))
     (:reference-error (realm-reference-error-prototype *realm*))
     (:syntax-error (realm-syntax-error-prototype *realm*))
     (:eval-error (realm-eval-error-prototype *realm*))
     (:uri-error (realm-uri-error-prototype *realm*)))
   message))

(defun throw-error (type control &rest args)
  (js-throw (make-js-error-of type (if args (apply #'format nil control args) control))))

(defun throw-type-error (control &rest args)
  (apply #'throw-error :type-error control args))
(defun throw-range-error (control &rest args)
  (apply #'throw-error :range-error control args))
(defun throw-reference-error (control &rest args)
  (apply #'throw-error :reference-error control args))
(defun throw-syntax-error (control &rest args)
  (apply #'throw-error :syntax-error control args))

(defun throw-stack-overflow ()
  (setf *depth* (- *depth* 8))          ; room to build the error
  (let ((e (make-js-error-of :range-error "Maximum call stack size exceeded")))
    (setf *depth* (+ *depth* 8))
    (js-throw e)))

(defun run-interrupt-hook ()
  (setf *budget* 536870911)
  (when *interrupt-hook* (funcall *interrupt-hook*)))

(defmacro count-step ()
  "Count one step of execution against the budget."
  `(when (< (setf *budget* (1- *budget*)) 0) (run-interrupt-hook)))

(defmacro with-call-depth ((&optional fn) &body body)
  "Evaluate BODY as one level of the JavaScript call stack: for the native
functions that can recurse without calling a closure."
  `(progn
     (when (>= *depth* *max-depth*) (throw-stack-overflow))
     (incf *depth*)
     (setf (svref *positions* *depth*) nil)
     (setf (svref *receivers* *depth*) :undefined)
     (setf (svref *call-stack* *depth*) ,fn)
     (multiple-value-prog1 (progn ,@body)
       (decf *depth*))))

(defun error-stack-string (error)
  "The text of the stack property of the error object ERROR."
  (let ((stack (error-stack error)))
    (if (stringp stack)
        stack
        (setf (error-stack error)
              (with-output-to-string (out)
                (let ((name (js-get error (key "name")))
                      (message (js-get error (key "message"))))
                  (write-string (if (js-string-p name) (flat name) "Error") out)
                  (when (and (js-string-p message) (> (js-string-length message) 0))
                    (write-string ": " out)
                    (write-string (flat message) out)))
                (dolist (f stack)
                  (let ((text (frame-description (car f) (cadr f) (cddr f))))
                    (when text
                      (write-string (string #\Newline) out)
                      (write-string "    at " out)
                      (write-string text out)))))))))

(defun position-description (position)
  "URL:line:column of the POSITION (SOURCE . offset)."
  (let ((source (car position)))
    (multiple-value-bind (line column) (source-line-column source (cdr position))
      (format nil "~A:~D:~D" (source-name source) line column))))

(defun chain-data-value (object key)
  "The value of the data property KEY of OBJECT or of an object of its
prototype chain, or NIL (without running a getter or a proxy trap)."
  (loop repeat 100
        while (and (js-object-p object) (not (js-proxy-p object)))
        do (let ((v (get-slot-value object key)))
             (cond ((accessor-p v) (return nil))
                   (v (return v))
                   (t (setf object (obj-proto object)))))))

(defun receiver-type-name (this fn)
  "How V8 names the type of the receiver THIS of a call of FN in a stack
trace, or NIL for a call at top level."
  (cond ((member this '(:undefined :null)) nil)
        ((eq this t) "Boolean")
        ((null this) "Boolean")
        ((not (js-object-p this))
         (let ((type (js-typeof this)))
           (cond ((string= type "number") "Number")
                 ((string= type "string") "String")
                 ((string= type "symbol") "Symbol")
                 ((string= type "bigint") "BigInt")
                 (t nil))))
        ((and (js-function-p fn) (fn-realm fn) (eq this (realm-global (fn-realm fn)))) nil)
        ((js-proxy-p this) "Object")
        ((js-function-p this)
         (let ((name (function-name-string this)))
           (if (string= name "") "Function" name)))
        (t (let ((ctor (chain-data-value this (key "constructor")))
                 (tag (chain-data-value this *symbol-to-string-tag*)))
             (cond ((and (js-function-p ctor) (not (js-proxy-p ctor))
                         (let ((name (function-name-string ctor)))
                           (and (string/= name "") (string/= name "Object"))))
                    (function-name-string ctor))
                   ((typep tag (quote (or string rope))) (flat tag))
                   (t "Object"))))))

(defun receiver-method-name (this fn)
  "The name of the property by which the receiver THIS has FN, or NIL."
  (when (and (js-object-p this) (not (js-proxy-p this)))
    (let ((name (function-name-string fn)))
      (if (and (string/= name "") (eq (chain-data-value this name) fn))
          name
          (let ((found nil) (object this))
            (loop repeat 100
                  while (and (js-object-p object) (not (js-proxy-p object)))
                  do (dolist (k (ordinary-own-keys object))
                       (when (and (pkey-p k) (not (js-symbol-p k))
                                  (eq (get-slot-value object k) fn))
                         (when (and found (string/= found (pkey-name k)))
                           (return-from receiver-method-name nil))
                         (setf found (pkey-name k))))
                     (setf object (obj-proto object)))
            found)))))

(defun method-call-description (fn receiver)
  "The name of a frame of the call of FN with this RECEIVER, as V8 writes it
(\"Array.map\", \"A.m [as n]\", \"new Map\"), or NIL for its own name."
  (let ((name (function-name-string fn)))
    (cond ((eq receiver '%construct)
           (concatenate 'string "new " (if (string= name "") "<anonymous>" name)))
          ((or (eql (search "get " name) 0) (eql (search "set " name) 0)) nil)
          (t
           (let ((type (receiver-type-name receiver fn)))
             (cond ((null type) nil)
                   ((and (js-closure-p fn)
                         (eq (chain-data-value receiver (key "constructor")) fn))
                    ;; a function called with new
                    (concatenate 'string "new " (if (string= name "") "<anonymous>" name)))
                   (t
                    (let ((method (receiver-method-name receiver fn)))
                      (cond ((string= name "")
                             (concatenate 'string type "." (or method "<anonymous>")))
                            (t
                             (concatenate
                              'string type "." name
                              (if (and method (string/= method name))
                                  (concatenate 'string " [as " method "]")
                                  ""))))))))))))

(defun frame-description (fn position &optional (receiver :undefined))
  "The text of a frame of a stack trace, as V8 writes it, or NIL to leave it out.
RECEIVER: the this value of the call."
  (cond ((js-closure-p fn)
         (let* ((code (clo-code fn))
                (name (function-name-string fn))
                (source (code-source code))
                (where (cond (position (position-description position))
                             (source (format nil "~A:~D" (source-name source) (code-line code)))
                             (t "<anonymous>")))
                (method (and (not (member (code-kind code)
                                          '(:arrow :constructor :derived-constructor)))
                             (not (code-generator code))
                             (not (code-async code))
                             (method-call-description fn receiver))))
           (cond ((member (code-kind code) '(:constructor :derived-constructor))
                  (format nil "new ~A (~A)" (if (string= name "") "<anonymous>" name) where))
                 (method (format nil "~A (~A)" method where))
                 ((string= name "") where)
                 (t (format nil "~A (~A)" name where)))))
        ((js-function-p fn)
         (format nil "~A (<anonymous>)" (or (method-call-description fn receiver)
                                            (function-name-string fn))))
        (position (position-description position))
        (t nil)))

;;; ---- closures

(defun closure-kind-index (code)
  (cond ((code-generator code) (if (code-async code) 3 2))
        ((code-async code) 1)
        ((member (code-kind code) '(:normal)) 4) ; has a prototype property
        (t 0)))

(defun closure-shape (realm index)
  "0: plain function without prototype; 1: async; 2: generator; 3: async
generator; 4: constructor; 5: class."
  (let ((cache (or (realm-closure-shape realm)
                   (setf (realm-closure-shape realm) (make-array 6 :initial-element nil)))))
    (or (svref cache index)
        (setf (svref cache index)
              (let* ((proto (ecase index
                              ((0 4 5) (realm-function-prototype realm))
                              (1 (realm-async-function-prototype realm))
                              (2 (realm-generator-function-prototype realm))
                              (3 (realm-async-generator-function-prototype realm))))
                     (s (shape-extend (shape-extend (root-shape proto)
                                                    (key "length") +attr-configurable+)
                                      (key "name") +attr-configurable+)))
                (ecase index
                  ((0 1) s)
                  ((2 3 4)
                   (let ((s2 (shape-extend s (key "prototype") +attr-writable+)))
                     (setf (shape-lazy s2) t)
                     s2))
                  (5 (shape-extend s (key "prototype") +attr-none+))))))))

(defun lazy-closure-entry (fn this argc a0 a1 a2 a3 rest)
  "The CALL of a closure whose code is not compiled yet."
  (let ((entry (ensure-code-entry (clo-code fn) (fn-realm fn))))
    (when (eq (fn-call fn) #'lazy-closure-entry)
      (setf (fn-call fn) entry))
    (funcall (the function entry) fn this argc a0 a1 a2 a3 rest)))

(defun code-entry-in (code realm)
  "The compiled entry of CODE for the closures of REALM; NIL before it is compiled."
  (if (code-shared code)
      (let ((table (realm-code-entries realm)))
        (and table (gethash code table)))
      (code-entry code)))

(defun ensure-code-entry (code &optional (realm *realm*))
  "The compiled entry of CODE for the closures of REALM, compiled at the first call."
  (cond ((not (code-shared code))
         (or (code-entry code)
             (setf (code-entry code) (compile-code-entry code))))
        ((code-entry-in code realm))
        (t
         (let ((entry (compile-code-entry code realm)))
           (setf (gethash code (or (realm-code-entries realm)
                                   (setf (realm-code-entries realm)
                                         (make-hash-table :test 'eq))))
                 entry)))))

(defun constructed-shape (code proto)
  "The shape of a new object of the constructor CODE whose prototype is PROTO."
  (if (code-shared code)
      ;; (the code of the cache of scripts keeps no object of a realm)
      (root-shape proto)
      (let ((cache (code-shape-cache code)))
        (if (and cache (eq (car cache) proto))
            (cdr cache)
            (let ((s (root-shape proto)))
              (setf (code-shape-cache code) (cons proto s))
              s)))))

(defun construct-closure (fn new-target argc a0 a1 a2 a3 rest)
  "[[Construct]] of an ordinary function (not a class)."
  (let* ((code (clo-code fn))
         (proto (if (eq new-target fn)
                    (let ((p (svref (obj-slots fn) 2)))
                      (when (eq p '%lazy) (setf p (materialize-lazy fn (key "prototype"))))
                      (if (js-object-p p) p (realm-object-prototype (fn-realm fn))))
                    (get-prototype-from-constructor new-target :object)))
         (object (%make-object (constructed-shape code proto) +no-slots+)))
    (when (code-uses-new-target code) (setf *new-target* new-target))
    (let ((result (funcall (the function (ensure-code-entry code (fn-realm fn)))
                           fn object argc a0 a1 a2 a3 rest)))
      (if (js-object-p result) result object))))

(defun make-closure (code env &optional (realm *realm*))
  "The function object of the function literal CODE closed over ENV."
  (declare (optimize speed))
  (let* ((index (closure-kind-index code))
         (shape (closure-shape realm index)))
    (make-js-closure :shape shape
                     :slots (if (>= index 2)
                                (vector (code-param-count code) (code-name code) '%lazy)
                                (vector (code-param-count code) (code-name code)))
                     :call (or (code-entry-in code realm) #'lazy-closure-entry)
                     :construct (if (= index 4) #'construct-closure nil)
                     :realm realm :code code :env env)))

(defun materialize-lazy (function key)
  "Create the prototype object of FUNCTION, whose prototype slot holds %LAZY."
  (declare (ignore key))
  (let* ((realm (or (fn-realm function) *realm*))
         (code (and (js-closure-p function) (clo-code function)))
         (proto (cond ((and code (code-generator code))
                       (make-object (if (code-async code)
                                        (realm-async-generator-prototype realm)
                                        (realm-generator-prototype realm))))
                      (t (let ((p (make-object (realm-object-prototype realm))))
                           (add-property p (key "constructor") function +attr-hidden+)
                           p)))))
    (setf (svref (obj-slots function) 2) proto)
    proto))

(defun get-prototype-from-constructor (constructor default)
  "GetPrototypeFromConstructor.  DEFAULT is a keyword naming an intrinsic
prototype (:object, :array, :error, ... see INTRINSIC-PROTOTYPE)."
  (let ((proto (if (js-object-p constructor)
                   (js-get constructor (key "prototype"))
                   :undefined)))
    (if (js-object-p proto)
        proto
        (intrinsic-prototype default (if (js-function-p constructor)
                                         (function-realm constructor)
                                         *realm*)))))

(defun function-realm (f)
  "GetFunctionRealm."
  (cond ((js-bound-p f) (function-realm (bound-target f)))
        ((js-proxy-p f)
         (when (eq (proxy-handler f) :null)
           (throw-type-error "Cannot perform 'GetFunctionRealm' on a proxy that has been revoked"))
         (function-realm (proxy-target f)))
        ((and (js-function-p f) (fn-realm f)))
        (t *realm*)))

(defun intrinsic-prototype (name &optional (realm *realm*))
  (case name
    (:object (realm-object-prototype realm))
    (:function (realm-function-prototype realm))
    (:array (realm-array-prototype realm))
    (:error (realm-error-prototype realm))
    (:promise (realm-promise-prototype realm))
    (:regexp (realm-regexp-prototype realm))
    (:string (realm-string-prototype realm))
    (:number (realm-number-prototype realm))
    (:boolean (realm-boolean-prototype realm))
    (t (or (intrinsic name realm)
           (error "no intrinsic prototype ~S" name)))))

(defun ordinary-create-from-constructor (new-target default)
  "A new ordinary object whose prototype comes from NEW-TARGET."
  (make-object (if (eq new-target :undefined)
                   (intrinsic-prototype default)
                   (get-prototype-from-constructor new-target default))))

(defun set-function-name (function name &optional prefix)
  "SetFunctionName for a function that has the standard name slot."
  (let ((info (shape-lookup (obj-shape function) (key "name")))
        (string (function-name-for-key name prefix)))
    (if (>= info 0)
        (setf (svref (obj-slots function) (info-index info)) string)
        (add-property function (key "name") string +attr-configurable+))
    function))

;;; ---- species

(defun species-constructor (object default)
  "SpeciesConstructor: DEFAULT is a function object."
  (let ((c (js-get object (key "constructor"))))
    (cond ((eq c :undefined) default)
          ((not (js-object-p c)) (throw-type-error "constructor is not an object"))
          (t (let ((s (js-get c *symbol-species*)))
               (cond ((or (eq s :undefined) (eq s :null)) default)
                     ((constructor-p s) s)
                     (t (throw-type-error "object.constructor[Symbol.species] is not a constructor"))))))))
