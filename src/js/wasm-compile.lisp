;;;; WebAssembly: compiling the functions to closures, and running them.
;;;;
;;;; A function is compiled when it is first called, from the code that
;;;; wasm-module.lisp made of its body, to a simple vector of statements:
;;;; closures of the frame.  A statement returns NIL to go on with the next
;;;; one, the place of another one to go there, -1 when the function returns
;;;; and -2 for a tail call.  The loop that runs them (MAKE-RUNNER) does not
;;;; recurse; nor do the blocks, which are only places in the vector, so a
;;;; body of many nested blocks (a switch of Emscripten) takes no Lisp stack.
;;;;
;;;; The frame of a call is a simple vector: its depth (in calls of
;;;; WebAssembly), the function and the frame of a tail call, the locals,
;;;; then a slot for each height of the stack of operands.  The validation
;;;; bounds every place of the frame that the code uses, so they are not
;;;; checked (FREF).  A function returns its results in the places of its
;;;; first locals.
;;;;
;;;; While compiling, the stack of operands holds what each operand is: a
;;;; constant, a place of the frame (a local, or the slot of an operand), or
;;;; an expression (a closure that computes it) not computed yet.  So
;;;; local.get 0, i32.const 1, i32.add, local.set 0 is one statement.  The
;;;; expressions are computed in their order: before each statement, the
;;;; ones on the stack under its operands are stored in their slots
;;;; (FLUSH-EXPRS); before local.set, the operands that are that local are.
;;;; A call with one result is an expression too.
;;;;
;;;; A call between functions of WebAssembly is a call of Lisp: its depth is
;;;; bounded (+WASM-MAX-DEPTH+, then the RangeError of JavaScript), and a
;;;; tail call returns to WASM-EXECUTE, which calls the callee, so it takes
;;;; no stack.  A step is counted (*BUDGET*) for each call and each branch
;;;; back to a loop: what the watchdog throws there is not caught by the
;;;; handlers of WebAssembly.
;;;;
;;;; try_table: its statements are a region of the vector; a function that
;;;; has regions runs its statements in a JS-TRY, and a thrown exception
;;;; goes to the handler of the innermost region around the statement that
;;;; ran (WASM-CATCH).

(defpackage :clairn/js/wasm-compile
  (:use :cl :clairn/util)
  (:export #:make-js-entry)
  ;; for wasm-native.lisp, which compiles the hot functions by the Lisp
  (:export #:+wasm-max-depth+ #:*wasm-depth* #:*wasm-native-later* #:*wasm-native-threshold* #:frame-size
           #:non-null #:run-call #:wasm-step #:wasm-table-func #:with-callee-frame)
  ;; Forward declaration: defined in wasm-native.lisp, which imports it from here.
  (:export #:wasm-native-compile #:wasm-native-compile-later)
  (:import-from :clairn/platform #:compile-native)
  (:import-from :clairn/js/float #:double-to-float32-bits #:f64* #:f64+ #:f64- #:f64/
                #:float32-bits-to-double #:js-fround #:nan-p)
  (:import-from :clairn/js/types #:*budget* #:arraybuffer-data #:fn-call #:js-function-p
                #:wasm-global-mutable #:wasm-global-value #:wasm-memory-buffer
                #:wasm-table-entries)
  (:import-from :clairn/js/objects #:js-throw #:js-try)
  (:import-from :clairn/js/convert #:norm-int #:to-int32)
  (:import-from :clairn/js/function #:apply-vector #:run-interrupt-hook)
  (:import-from :clairn/js/builtins-typedarray #:*no-bytes* #:ta-bytes)
  (:import-from :clairn/js/wasm-types #:float-box-type-p #:deftype-defaults #:deftype-fields #:deftype-p
                #:deftype-params #:deftype-results #:deftype-subtype-p)
  (:import-from :clairn/js/wasm-module #:wasm-code-code #:wasm-code-local-inits
                #:wasm-code-max-height #:wasm-code-nlocals #:wasm-code-nparams)
  (:import-from :clairn/js/wasm-exec #:*wasm-uncatchable* #:js-to-wasm-value
                #:make-wasm-exception-object #:make-wasm-gc-array #:make-wasm-record #:make-float-box
                #:make-wasm-struct #:wasm-field #:wasm-struct-from-vector
                #:wasm-any-from-extern
                #:wasm-array-data #:wasm-bits-f64 #:wasm-call-host #:wasm-ctz #:wasm-div-s
                #:wasm-div-u #:wasm-exception-of #:wasm-exception-payload #:wasm-exception-tag
                #:wasm-f64-bits #:wasm-fabs #:wasm-fcopysign #:wasm-fint #:wasm-fmax #:wasm-fmin
                #:wasm-fneg #:wasm-fsqrt #:wasm-func-code #:wasm-func-p #:wasm-gc-p #:wasm-gc-type
                #:wasm-func-host #:wasm-func-native #:wasm-func-run
                #:wasm-func-type #:wasm-gc-array-data #:wasm-i32 #:wasm-i64 #:wasm-instance-datas
                #:wasm-instance-elems #:wasm-instance-funcs #:wasm-instance-globals
                #:wasm-instance-memories #:wasm-instance-tables #:wasm-instance-tags
                #:wasm-integer-to-f32 #:wasm-integer-to-f64 #:wasm-invoke #:wasm-memory-grow
                #:wasm-memory-pages #:wasm-pack #:wasm-packed-bits #:wasm-read-elements
                #:wasm-ref-test #:wasm-rem-s #:wasm-rem-u #:wasm-rethrow #:wasm-rotl
                #:wasm-sign-extend #:wasm-stack-overflow #:wasm-storage-size #:wasm-table-grow
                #:wasm-tag-type #:wasm-to-js-value #:wasm-trap #:wasm-trunc #:wasm-u32 #:wasm-u64
                #:wasm-func-instance))
(in-package :clairn/js/wasm-compile)

;;; ---- frames

(defconstant +wasm-max-depth+ 1000
  "The most calls of WebAssembly at once (each takes Lisp stack): beyond, a RangeError.")

(defvar *wasm-depth* 0
  "The depth of the frame of WebAssembly that called the host function that runs.")

(defmacro fref (f k)
  "The place K of the frame F, not checked: the validation bounds it."
  `(locally (declare (optimize (safety 0))) (svref (the simple-vector ,f) ,k)))

(defmacro set-fref (f k v)
  "Set the place K of the frame F (see FREF); NIL."
  (let ((fv (gensym "F")) (kv (gensym "K")) (vv (gensym "V")))
    `(let ((,fv ,f) (,kv ,k) (,vv ,v))
       (locally (declare (optimize (safety 0))) (setf (svref (the simple-vector ,fv) ,kv) ,vv))
       nil)))

(defmacro argv (g f)
  "The value of the getter G in the frame F: a place of F, a closure of F or
the list of a constant."
  (let ((gv (gensym "G")))
    `(let ((,gv ,g))
       (cond ((typep ,gv 'fixnum) (fref ,f ,gv))
             ((functionp ,gv) (funcall ,gv ,f))
             (t (car ,gv))))))

(defun wasm-interrupt ()
  ;; what the hook throws (the watchdog) is not caught by WebAssembly
  (js-try (run-interrupt-hook)
    (e)
    (setf *wasm-uncatchable* e)
    (js-throw e)))

(defmacro wasm-step ()
  `(let ((b (1- (the fixnum *budget*))))
     (declare (fixnum b))
     (setf *budget* b)
     (when (< b 0) (wasm-interrupt))))

(declaim (inline frame-size))
(defun frame-size (code)
  (the fixnum (+ 3 (the fixnum (wasm-code-nlocals code)) (the fixnum (wasm-code-max-height code)))))

(defun wasm-execute (func frame)
  "Run the WASM-FUNC FUNC (of a module) in FRAME, its arguments set, and its
tail calls: the frame of the results."
  (loop
    (let ((run (or (wasm-func-run func) (wasm-compile-function func))))
      (if (eql (funcall (the function run) frame) -2)
          (setf func (svref frame 1) frame (svref frame 2))
          (return frame)))))

(defmacro run-call (func nf)
  "Run the WASM-FUNC FUNC in the frame NF (variables) as WASM-EXECUTE does,
its first function without a call."
  `(if (eql (funcall (the function (or (wasm-func-run ,func) (wasm-compile-function ,func))) ,nf) -2)
       (wasm-execute (svref ,nf 1) (svref ,nf 2))
       ,nf))

(defun wasm-invoke (func args)
  "Call the WASM-FUNC FUNC with the list ARGS: the list of its results."
  (let ((c (wasm-func-code func)))
    (if (null c)
        (wasm-call-host func args)
        (let ((d (1+ *wasm-depth*))
              (nf (make-array (frame-size c) :initial-element 0)))
          (when (> d +wasm-max-depth+) (wasm-stack-overflow))
          (setf (svref nf 0) d)
          (loop for a in args for i from 3 do (setf (svref nf i) a))
          (replace nf (the simple-vector (wasm-code-local-inits c))
                   :start1 (+ 3 (wasm-code-nparams c)))
          (let ((rf (wasm-execute func nf)))
            (loop for i from 3 below (+ 3 (length (deftype-results (wasm-func-type func))))
                  collect (svref rf i)))))))

;;; ---- calls

(defun zero-inits-p (inits)
  (every (lambda (x) (eql x 0)) inits))

(defmacro with-callee-frame ((nf callee depth) &body body)
  "Make the frame NF of a call of the WASM-FUNC CALLEE at DEPTH, evaluate BODY
(which sets the arguments), set the depth and the other locals."
  `(let* ((c (wasm-func-code ,callee))
          (,nf (make-array (frame-size c) :initial-element 0)))
     ,@body
     (setf (svref ,nf 0) ,depth)
     (let ((inits (wasm-code-local-inits c)))
       (declare (simple-vector inits))
       (unless (= (length inits) 0)
         (replace ,nf inits :start1 (+ 3 (the fixnum (wasm-code-nparams c))))))
     ,nf))

(defun make-wasm-caller (callee args &optional value)
  "A closure of the frame F that calls the WASM-FUNC CALLEE (of a module)
with the values of the getters ARGS: the frame of its results, or (VALUE)
its first result."
  (let* ((c (wasm-func-code callee))
         (size (frame-size c))
         (inits (wasm-code-local-inits c))
         (start (+ 3 (wasm-code-nparams c)))
         (zero (zero-inits-p inits))
         (n (length args)))
    (declare (simple-vector args inits) (fixnum size start n))
    (macrolet ((framed (&rest sets)
                 `(let ((nf (make-array size :initial-element 0)))
                    ,@sets
                    (when (> d +wasm-max-depth+) (wasm-stack-overflow))
                    (setf (svref nf 0) d)
                    (unless zero (replace nf inits :start1 start))
                    (wasm-step)
                    (let ((rf (run-call callee nf)))
                      (if value (svref rf 3) rf))))
               (caller (arity)
                 ;; A compiled single-result callee needs no frame. Evaluate
                 ;; arguments once, in order, before checking the depth.
                 (let ((gs (loop repeat arity collect (gensym "GET")))
                       (vs (loop repeat arity collect (gensym "ARG"))))
                   `(let ,(loop for g in gs for i from 0 collect `(,g (svref args ,i)))
                      (lambda (f)
                        (let* ((d (1+ (the fixnum (fref f 0))))
                               ,@(loop for g in gs for v in vs collect `(,v (argv ,g f)))
                               (nat (and value (wasm-func-native callee))))
                          (declare (fixnum d))
                          (if nat
                              (progn
                                (when (> d +wasm-max-depth+) (wasm-stack-overflow))
                                (wasm-step)
                                (values (funcall (the function nat) d ,@vs)))
                              (framed ,@(loop for v in vs for i from 3
                                              collect `(setf (svref nf ,i) ,v))))))))))
      (case n
        (0 (caller 0))
        (1 (caller 1))
        (2 (caller 2))
        (3 (caller 3))
        (4 (caller 4))
        (t (lambda (f)
             (let ((d (1+ (the fixnum (fref f 0)))))
               (declare (fixnum d))
               (framed (dotimes (i n) (setf (svref nf (+ 3 i)) (argv (svref args i) f)))))))))))

(defun value-kind (type)
  "What TO-JS and TO-WASM do with a value of the value TYPE."
  (case type
    (:i32 :i32)
    (:externref :extern)
    (t :other)))

(defmacro to-js (kind type v)
  "ToJSValue of V of the TYPE of KIND (VALUE-KIND)."
  `(let ((v ,v))
     (case ,kind
       (:i32 (norm-int v))
       (:extern v)
       (t (wasm-to-js-value ,type v)))))

(defmacro to-wasm (kind type v)
  "ToWebAssemblyValue of V to the TYPE of KIND (VALUE-KIND)."
  `(let ((v ,v))
     (case ,kind
       (:i32 (to-int32 v))
       (:extern v)
       (t (js-to-wasm-value ,type v)))))

(defun make-js-entry (func)
  "The function of the arguments of a call from JavaScript (ARGC A0 A1 A2 A3
REST, as a native function gets them) that calls the WASM-FUNC FUNC: its
result in JavaScript.  NIL when FUNC is a host function or has more than one
result."
  (let* ((type (wasm-func-type func))
         (params (deftype-params type))
         (results (deftype-results type))
         (kinds (map 'simple-vector #'value-kind params))
         (np (length params))
         (rtype (if (= (length results) 1) (svref results 0) nil))
         (rkind (value-kind rtype))
         (c (wasm-func-code func)))
    (declare (simple-vector params results kinds) (fixnum np))
    (if (or (null c) (> (length results) 1))
        nil
        (let ((size (frame-size c))
              (inits (wasm-code-local-inits c))
              (start (+ 3 (wasm-code-nparams c))))
          (declare (simple-vector inits) (fixnum size start))
          (macrolet ((arg (i)
                       ;; the argument I converted
                       `(to-wasm (svref kinds ,i) (svref params ,i)
                                 (cond ((>= ,i argc) :undefined)
                                       ,@(loop for k below 4 for a in '(a0 a1 a2 a3)
                                               collect `((= ,i ,k) ,a))
                                       (t (svref rest (- ,i 4))))))
                     (result (form)
                       ;; FORM computed, its value in JavaScript
                       `(let ((r ,form)) (if rtype (to-js rkind rtype r) :undefined)))
                     (entry (n)
                       ;; N arguments: the compiled function of FUNC is
                       ;; called without a frame when it has one
                       (let ((vars (loop for i below n collect (gensym "X"))))
                         `(lambda (argc a0 a1 a2 a3 rest)
                            (declare (fixnum argc) (ignorable a0 a1 a2 a3 rest))
                            (let* (,@(loop for v in vars for i from 0 collect `(,v (arg ,i)))
                                   (d (1+ (the fixnum *wasm-depth*)))
                                   (nat (wasm-func-native func)))
                              (declare (fixnum d))
                              (if nat
                                  ;; (it checks the depth)
                                  (result (values (funcall (the function nat) d ,@vars)))
                                  (let ((nf (make-array size :initial-element 0)))
                                    (setf ,@(loop for v in vars for i from 3 append `((svref nf ,i) ,v)))
                                    (when (> d +wasm-max-depth+) (wasm-stack-overflow))
                                    (setf (svref nf 0) d)
                                    (replace nf inits :start1 start)
                                    (result (let ((rf (run-call func nf))) (and rtype (svref rf 3)))))))))))
            (case np
              (0 (entry 0))
              (1 (entry 1))
              (2 (entry 2))
              (3 (entry 3))
              (4 (entry 4))
              (t (lambda (argc a0 a1 a2 a3 rest)
                   (declare (fixnum argc) (ignorable a0 a1 a2 a3 rest))
                   (let ((nf (make-array size :initial-element 0))
                         (d (1+ (the fixnum *wasm-depth*))))
                     (declare (fixnum d))
                     (dotimes (i np) (setf (svref nf (+ 3 i)) (arg i)))
                     (when (> d +wasm-max-depth+) (wasm-stack-overflow))
                     (setf (svref nf 0) d)
                     (replace nf inits :start1 start)
                     (result (let ((rf (run-call func nf))) (and rtype (svref rf 3)))))))))))))

(defun make-host-caller (callee args)
  "A closure of the frame F that calls the host function CALLEE with the
values of the getters ARGS: its result (NIL without one, a list of them
when more)."
  (let* ((type (wasm-func-type callee))
         (params (deftype-params type))
         (results (deftype-results type))
         (n (length args))
         (host (wasm-func-host callee)))
    (declare (simple-vector args params results) (fixnum n))
    (if (or (> n 4) (> (length results) 1))
        (let ((one (= (length results) 1)))
          (lambda (f)
            (let ((vals (loop for g across args collect (argv g f))))
              (let ((rs (let ((*wasm-depth* (fref f 0))) (wasm-call-host callee vals))))
                (if one (first rs) rs)))))
        (let* ((rtype (if (= (length results) 1) (svref results 0) nil))
               (rkind (value-kind rtype))
               (t0 (if (> n 0) (svref params 0) nil))
               (t1 (if (> n 1) (svref params 1) nil))
               (t2 (if (> n 2) (svref params 2) nil))
               (t3 (if (> n 3) (svref params 3) nil))
               (g0 (if (> n 0) (svref args 0) nil))
               (g1 (if (> n 1) (svref args 1) nil))
               (g2 (if (> n 2) (svref args 2) nil))
               (g3 (if (> n 3) (svref args 3) nil))
               (k0 (value-kind t0)) (k1 (value-kind t1)) (k2 (value-kind t2)) (k3 (value-kind t3)))
          (lambda (f)
            (let* ((a0 (if g0 (to-js k0 t0 (argv g0 f)) :undefined))
                   (a1 (if g1 (to-js k1 t1 (argv g1 f)) :undefined))
                   (a2 (if g2 (to-js k2 t2 (argv g2 f)) :undefined))
                   (a3 (if g3 (to-js k3 t3 (argv g3 f)) :undefined))
                   (ret (let ((*wasm-depth* (fref f 0))
                              (c (and (js-function-p host) (fn-call host))))
                          (if c
                              (funcall (the function c) host :undefined n a0 a1 a2 a3 nil)
                              (apply-vector host :undefined (subseq (vector a0 a1 a2 a3) 0 n))))))
              (and rtype (to-wasm rkind rtype ret))))))))

(defun host-results-frame (rs nres)
  "A frame of the results of a host function (what MAKE-HOST-CALLER returns)."
  (let ((rf (make-array (+ 3 nres) :initial-element 0)))
    (if (= nres 1)
        (setf (svref rf 3) rs)
        (loop for r in rs for i from 3 do (setf (svref rf i) r)))
    rf))

(defun wasm-call-func (callee f args)
  "Call the WASM-FUNC CALLEE (known when it runs) from the frame F with the
values of the getters ARGS: the frame of its results."
  (declare (simple-vector args))
  (if (wasm-func-code callee)
      (let* ((d (1+ (the fixnum (fref f 0))))
             (nf (with-callee-frame (nf callee d)
                   (dotimes (i (length args)) (setf (svref nf (+ 3 i)) (argv (svref args i) f))))))
        (when (> d +wasm-max-depth+) (wasm-stack-overflow))
        (wasm-step)
        (run-call callee nf))
      (host-results-frame (funcall (the function (make-host-caller callee args)) f)
                          (length (deftype-results (wasm-func-type callee))))))

(defun wasm-tail-call-func (callee f args)
  "A tail call of the WASM-FUNC CALLEE from the frame F: -2 (WASM-EXECUTE
calls it), or -1 when it is a host function (called, its results set)."
  (declare (simple-vector args))
  (if (wasm-func-code callee)
      (let ((nf (with-callee-frame (nf callee (fref f 0))
                  (dotimes (i (length args)) (setf (svref nf (+ 3 i)) (argv (svref args i) f))))))
        (set-fref f 1 callee)
        (set-fref f 2 nf)
        (wasm-step)
        -2)
      (let ((nres (length (deftype-results (wasm-func-type callee))))
            (rs (funcall (the function (make-host-caller callee args)) f)))
        (if (= nres 1)
            (set-fref f 3 rs)
            (loop for r in rs for i from 3 do (set-fref f i r)))
        -1)))

(defun wasm-table-func (table i type)
  "The function at I of the table, of the DEFTYPE TYPE (call_indirect)."
  (let ((elements (wasm-table-entries table))
        (i (wasm-u32 i)))
    (declare (simple-vector elements))
    (when (>= i (length elements)) (wasm-trap "table index is out of bounds"))
    (let ((fn (svref elements i)))
      (when (or (eq fn :null) (not (deftype-subtype-p (wasm-func-type fn) type)))
        (wasm-trap "null function or function signature mismatch"))
      fn)))

(declaim (inline non-null))
(defun non-null (r)
  (if (eq r :null) (wasm-trap "dereferencing a null pointer") r))

;;; ---- the hot functions compiled by the Lisp
;;;
;;; Where the Lisp compiles at run time (SBCL), a function called more than
;;; *WASM-NATIVE-THRESHOLD* times is compiled again by wasm-native.lisp, to
;;; Lisp code that the Lisp compiles: its RUN becomes the call of that.

(defvar *wasm-native-threshold* 1000
  "The calls of a function before it is compiled by the Lisp.")

(defvar *wasm-native-later* t
  "Whether a hot function is compiled on another thread (where there is
one: see COMPILE-NATIVE-LATER), else at once.")

(defvar *native-compiler* :unknown
  "Whether the Lisp compiles at run time (:UNKNOWN until it is asked).")

(defconstant +wasm-native-loops+ 20000
  "The branches back to loops of a function (not yet compiled by the Lisp)
before it is compiled by the Lisp on another thread: a function called
seldom that loops long (its next calls run compiled).")

(defmacro count-loop (loops)
  "Count a branch back to a loop of the function of LOOPS, (count . func)."
  `(let* ((loops ,loops)
          (n (car loops)))
     (declare (fixnum n))
     (when (< n +wasm-native-loops+)
       (setf (car loops) (1+ n))
       (when (= (1+ n) +wasm-native-loops+)
         (wasm-native-compile-later (cdr loops))))))

(defun native-compiler-p ()
  (when (eq *native-compiler* :unknown)
    (setf *native-compiler* (and (compile-native '(lambda () nil)) t)))
  *native-compiler*)

(defun counting-runner (func run)
  "RUN, which counts the calls of FUNC: past the threshold, FUNC is compiled
by the Lisp, on another thread where there is one (meanwhile, or when it
cannot be, it runs RUN without counting)."
  (declare (function run))
  (let ((calls 0)
        (threshold *wasm-native-threshold*))
    (declare (fixnum calls threshold))
    (lambda (f)
      (if (< calls threshold)
          (progn (incf calls) (funcall run f))
          (progn (unless (wasm-func-native func) ; (compiled meanwhile on another thread)
                   (setf (wasm-func-run func) run))
                 (if *wasm-native-later*
                     (wasm-native-compile-later func)
                     (wasm-native-compile func))
                 (funcall (the function (wasm-func-run func)) f))))))

;;; ---- running the statements

(defun wasm-catch (e pc regions f)
  "The place to go on at for the exception E thrown while the statement PC
ran: of the handler of the innermost region of try_table around PC that
catches it (its values set in F), or -1 to return.  Else E goes on."
  (declare (fixnum pc))
  (when (eq e *wasm-uncatchable*) (js-throw e))
  (let* ((exn (wasm-exception-of e))
         (tag (wasm-exception-tag exn)))
    (dolist (r regions)
      (when (and (<= (the fixnum (svref r 0)) pc) (< pc (the fixnum (svref r 1))))
        (dolist (h (svref r 2))
          ;; #(kind tag base target)
          (let ((kind (svref h 0)))
            (when (or (>= kind 2) (eq tag (svref h 1)))
              (let ((k (svref h 2)))
                (when (< kind 2)
                  (loop for v across (wasm-exception-payload exn)
                        do (set-fref f k v) (incf k)))
                (when (oddp kind) (set-fref f k exn)))
              (let ((target (svref h 3)))
                (return-from wasm-catch (if (eq target :return) -1 (car target)))))))))
    (js-throw e)))

(defun make-runner (code regions)
  "The closure of a frame that runs the statements CODE (see the head of the file)."
  (declare (simple-vector code))
  (macrolet ((run ()
               `(loop
                  (let ((r (funcall (the function (svref code pc)) f)))
                    (cond ((null r) (incf pc))
                          ((< (the fixnum r) 0) (return r))
                          (t (setf pc r)))))))
    (if (null regions)
        (lambda (f)
          (let ((pc 0))
            (declare (fixnum pc))
            (run)))
        (lambda (f)
          (let ((pc 0))
            (declare (fixnum pc))
            (loop
              (let ((r (js-try (run) (e) (wasm-catch e pc regions f))))
                (declare (fixnum r))
                (if (< r 0) (return r) (setf pc r)))))))))

;;; ---- compiling: the operands

(defstruct (opnd (:constructor %opnd (kind value test depth)))
  kind                                  ; :const, :ref (a place of the frame) or :expr
  value                                 ; the constant, the place or the closure
  test                                  ; of a comparison: a closure of the frame, true or NIL
  (depth 0 :type fixnum))               ; of the nested closures of an :expr

(defconstant +max-expr-depth+ 8
  "The deepest expression kept: a deeper one is computed in its slot.")

(defun const (v) (%opnd :const v nil 0))
(defun ref (k) (%opnd :ref k nil 0))

(defun getter (o)
  "A closure of the frame that computes the operand O."
  (ecase (opnd-kind o)
    (:const (let ((v (opnd-value o))) (lambda (f) (declare (ignore f)) v)))
    (:ref (let ((k (opnd-value o))) (lambda (f) (fref f k))))
    (:expr (opnd-value o))))

(defun arg-getter (o)
  "A getter (see ARGV) of the operand O."
  (case (opnd-kind o)
    (:ref (opnd-value o))
    (:const (list (opnd-value o)))
    (t (opnd-value o))))

(defun tester (o)
  "A closure of the frame: whether the i32 operand O is not 0."
  (or (opnd-test o)
      (if (eq (opnd-kind o) :ref)
          (let ((k (opnd-value o))) (lambda (f) (not (eql (fref f k) 0))))
          (let ((g (getter o))) (declare (function g)) (lambda (f) (not (eql (funcall g f) 0)))))))

(defun max-depth (opnds)
  (let ((d 0))
    (dolist (o opnds d) (setf d (max d (opnd-depth o))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun type-decl (type vars)
    (case type
      (:i32 `((declare (type (signed-byte 32) ,@vars))))
      (:i64 `((declare (type (signed-byte 64) ,@vars))))
      (:f `((declare (type double-float ,@vars))))
      (t nil))))

(defmacro lambda1 ((a o type) &body body)
  "A closure of the frame F: BODY with A the value of the operand O."
  (let ((k (gensym "K")) (g (gensym "G")) (oo (gensym "O")))
    `(let ((,oo ,o))
       (case (opnd-kind ,oo)
         (:ref (let ((,k (opnd-value ,oo)))
                 (lambda (f) (let ((,a (fref f ,k))) ,@(type-decl type (list a)) ,@body))))
         (:const (let ((,k (opnd-value ,oo)))
                   (lambda (f)
                     (declare (ignorable f))
                     (let ((,a ,k)) ,@(type-decl type (list a)) ,@body))))
         (t (let ((,g (opnd-value ,oo)))
              (declare (function ,g))
              (lambda (f) (let ((,a (funcall ,g f))) ,@(type-decl type (list a)) ,@body))))))))

(defmacro lambda2 ((a b oa ob type) &body body)
  "A closure of the frame F: BODY with A and B the values of the operands OA and OB."
  (let ((o1 (gensym "O1")) (o2 (gensym "O2")) (x (gensym "X")) (y (gensym "Y")))
    (labels ((access (kind v)
               (ecase kind (:ref `(fref f ,v)) (:const v) (:expr `(funcall ,v f))))
             (bind (kind o v form)
               `(let ((,v (opnd-value ,o)))
                  ,@(if (eq kind :expr) `((declare (function ,v))) '())
                  ,form))
             (fn (ka kb)
               (bind ka o1 x
                     (bind kb o2 y
                           `(lambda (f)
                              (declare (ignorable f))
                              (let ((,a ,(access ka x)) (,b ,(access kb y)))
                                ,@(type-decl type (list a b))
                                ,@body)))))
             (inner (ka)
               `(case (opnd-kind ,o2)
                  (:ref ,(fn ka :ref))
                  (:const ,(fn ka :const))
                  (t ,(fn ka :expr)))))
      `(let ((,o1 ,oa) (,o2 ,ob))
         (case (opnd-kind ,o1)
           (:ref ,(inner :ref))
           (:const ,(inner :const))
           (t ,(inner :expr)))))))

;;; ---- compiling: the state

(defstruct (ctl (:constructor make-ctl (kind height np nr cell)))
  kind                                  ; :func :block :loop :if :try
  (height 0 :type fixnum)               ; of the stack, its parameters popped
  (np 0 :type fixnum) (nr 0 :type fixnum)
  cell                                  ; (place): of its end, of the start of a loop
  (else-cell nil) (else-seen nil)       ; of if
  (start 0) (handlers '()))             ; of try_table

(defstruct (cc (:constructor make-cc (inst ir base)))
  inst
  (ir #() :type simple-vector)          ; the code of wasm-module.lisp
  (ip 0 :type fixnum)
  (base 0 :type fixnum)                 ; the place of the slot of the operand at height 0
  (stmts (make-array 64 :adjustable t :fill-pointer 0))
  (jumps (make-array 64 :adjustable t :fill-pointer 0)) ; whether each statement may jump
  (stack (make-array 16 :adjustable t :fill-pointer 0)) ; OPNDs
  (ctrls (make-array 8 :adjustable t :fill-pointer 0))  ; CTLs
  (cells '())
  (regions '())                         ; #(start end handlers), the innermost first
  (reachable t)
  (loops nil))                          ; (count . func): see COUNT-LOOP, or NIL

(defun next (cc)
  (let ((ip (cc-ip cc)))
    (setf (cc-ip cc) (1+ ip))
    (svref (cc-ir cc) ip)))

(defun pc (cc) (fill-pointer (cc-stmts cc)))

(defun emit (cc stmt &optional jumps)
  (vector-push-extend stmt (cc-stmts cc))
  (vector-push-extend jumps (cc-jumps cc))
  nil)

(defun new-cell (cc)
  (let ((cell (list 0)))
    (push cell (cc-cells cc))
    cell))

(defun height (cc) (fill-pointer (cc-stack cc)))
(defun slot (cc h) (+ (cc-base cc) h))
(defun push-opnd (cc o) (vector-push-extend o (cc-stack cc)))
(defun pop-opnd (cc) (vector-pop (cc-stack cc)))

(defun pop-opnds (cc n)
  "The N operands on the top, popped, the deepest first."
  (let ((l '()))
    (dotimes (i n l) (push (pop-opnd cc) l))))

(defun opnds-at (cc start end)
  (loop for i from start below end collect (aref (cc-stack cc) i)))

(defun top-opnds (cc n)
  (opnds-at cc (- (height cc) n) (height cc)))

(defun label (cc depth)
  (let ((ctrls (cc-ctrls cc)))
    (aref ctrls (- (length ctrls) 1 depth))))

(defun top-ctl (cc) (label cc 0))

(defun mover (k o)
  "A statement: the place K of the frame gets the value of the operand O."
  (ecase (opnd-kind o)
    (:const (let ((v (opnd-value o))) (lambda (f) (set-fref f k v))))
    (:ref (let ((j (opnd-value o))) (lambda (f) (set-fref f k (fref f j)))))
    (:expr (let ((g (opnd-value o)))
             (declare (function g))
             (lambda (f) (set-fref f k (funcall g f)))))))

(defun movers (dests srcs)
  "A statement that sets the places DESTS to the operands SRCS (all computed
first), or NIL when there is nothing to do."
  (let ((pairs (loop for d in dests
                     for o in srcs
                     unless (and (eq (opnd-kind o) :ref) (eql (opnd-value o) d))
                       collect (cons d o))))
    (cond ((null pairs) nil)
          ((null (cdr pairs)) (mover (car (first pairs)) (cdr (first pairs))))
          (t (let ((ds (map 'simple-vector #'car pairs))
                   (gs (map 'simple-vector (lambda (p) (arg-getter (cdr p))) pairs))
                   (n (length pairs)))
               (lambda (f)
                 (let ((vals (make-array n)))
                   (dotimes (i n) (setf (svref vals i) (argv (svref gs i) f)))
                   (dotimes (i n) (set-fref f (svref ds i) (svref vals i)))
                   nil)))))))

(defun materialize (cc i)
  "The operand at the height I computed in its slot."
  (let* ((stack (cc-stack cc))
         (o (aref stack i))
         (k (slot cc i)))
    (unless (and (eq (opnd-kind o) :ref) (eql (opnd-value o) k))
      (emit cc (mover k o))
      (setf (aref stack i) (ref k)))))

(defun flush-exprs (cc)
  "The expressions on the stack computed, in order (before a statement)."
  (let ((stack (cc-stack cc)))
    (dotimes (i (length stack))
      (when (eq (opnd-kind (aref stack i)) :expr) (materialize cc i)))))

(defun flush-place (cc k)
  "The operands that are the place K copied to their slots (before K is set)."
  (let ((stack (cc-stack cc)))
    (dotimes (i (length stack))
      (let ((o (aref stack i)))
        (when (and (eq (opnd-kind o) :ref) (eql (opnd-value o) k)) (materialize cc i))))))

(defun prepare-block (cc np)
  "Before a block: the operands are constants or their slots (each path in
the block keeps them so), the NP parameters their slots."
  (let* ((stack (cc-stack cc))
         (n (length stack)))
    (dotimes (i n)
      (let ((o (aref stack i)))
        (when (or (>= i (- n np))
                  (eq (opnd-kind o) :expr)
                  (and (eq (opnd-kind o) :ref) (< (opnd-value o) (cc-base cc))))
          (materialize cc i))))))

(defun reset-stack (cc h n)
  (setf (fill-pointer (cc-stack cc)) h)
  (dotimes (i n) (push-opnd cc (ref (slot cc (+ h i))))))

(defun push-expr (cc fn depth &optional test)
  (push-opnd cc (%opnd :expr fn test depth))
  (when (>= depth +max-expr-depth+) (flush-exprs cc)))

(defun push-test (cc test depth)
  (declare (function test))
  (push-expr cc (lambda (f) (if (funcall test f) 1 0)) depth test))

(defmacro un (type (a) &body body)
  "Pop an operand, push the expression BODY of its value A."
  `(let ((o (pop-opnd cc)))
     (push-expr cc (lambda1 (,a o ,type) ,@body) (1+ (opnd-depth o)))))

(defmacro bin (type (a b) &body body)
  `(let ((ob (pop-opnd cc)) (oa (pop-opnd cc)))
     (push-expr cc (lambda2 (,a ,b oa ob ,type) ,@body)
                (1+ (max (opnd-depth oa) (opnd-depth ob))))))

(defmacro cmp1 (type (a) &body body)
  `(let ((o (pop-opnd cc)))
     (push-test cc (lambda1 (,a o ,type) ,@body) (1+ (opnd-depth o)))))

(defmacro cmp2 (type (a b) &body body)
  `(let ((ob (pop-opnd cc)) (oa (pop-opnd cc)))
     (push-test cc (lambda2 (,a ,b oa ob ,type) ,@body)
                (1+ (max (opnd-depth oa) (opnd-depth ob))))))

(defmacro stmt1 (type (a) &body body)
  "Pop an operand; emit the statement BODY of its value A."
  `(let ((o (pop-opnd cc)))
     (flush-exprs cc)
     (emit cc (lambda1 (,a o ,type) ,@body nil))))

(defmacro stmt2 (type (a b) &body body)
  `(let ((ob (pop-opnd cc)) (oa (pop-opnd cc)))
     (flush-exprs cc)
     (emit cc (lambda2 (,a ,b oa ob ,type) ,@body nil))))

(defmacro stmt-n (n (&rest vars) &body body)
  "Pop N operands; emit the statement BODY of their values VARS (the deepest first)."
  (let ((gs (loop repeat n collect (gensym "G"))))
    `(destructuring-bind ,gs (mapcar #'arg-getter (pop-opnds cc ,n))
       (flush-exprs cc)
       (emit cc (lambda (f)
                  (let* ,(loop for v in vars for g in gs collect `(,v (argv ,g f)))
                    ,@body)
                  nil)))))

(defvar *ops* (make-array #x147 :initial-element nil)
  "The function that compiles each instruction (of its code in wasm-module.lisp).")

(defmacro defop (name ops &body body)
  "Define NAME, the function of CC and OP that compiles the instructions OPS.
Each is a function of its own: in SBCL the closures of a function share the
size of its frame of the stack, and a big one made each call of WebAssembly
take more of the stack."
  `(progn
     (defun ,name (cc op)
       (declare (ignorable op))
       (let* ((inst (cc-inst cc))
              (ctrls (cc-ctrls cc))
              (memories (wasm-instance-memories inst))
              (mem (if (> (length memories) 0) (svref memories 0) nil)))
         (declare (ignorable inst ctrls mem))
         ,@body
         nil))
     ,@(loop for op in ops collect `(setf (svref *ops* ,op) #',name))))

(defmacro with-offset (&body body)
  "BODY with OFFSET, the offset of an access to memory."
  `(let ((offset (next cc)))
     (declare (type (integer 0 #xFFFFFFFF) offset))
     ,@body))

(defmacro with-ref-test ((heap nullable) &body body)
  "BODY (that makes closures) with (TEST V), whether the reference V is of
the type (ref NULLABLE HEAP): of a defined type or an i31 without a call."
  `(let ((heap ,heap) (nullable ,nullable))
     (cond ((deftype-p heap)
            (macrolet ((test (v)
                         `(let ((v ,v))
                            (cond ((wasm-gc-p v)
                                   (let ((d (wasm-gc-type v))) (or (eq d heap) (deftype-subtype-p d heap))))
                                  ((eq v :null) nullable)
                                  ((wasm-func-p v) (deftype-subtype-p (wasm-func-type v) heap))
                                  (t nil)))))
              ,@body))
           ((eq heap :i31)
            (macrolet ((test (v) `(let ((v ,v)) (if (eq v :null) nullable (integerp v)))))
              ,@body))
           (t (macrolet ((test (v) `(wasm-ref-test ,v heap nullable)))
                ,@body)))))

;;; ---- compiling: branches

(defun label-arity (ctl)
  (if (eq (ctl-kind ctl) :loop) (ctl-np ctl) (ctl-nr ctl)))

(defun label-base (cc ctl)
  "The place of the first value of a branch to CTL."
  (if (eq (ctl-kind ctl) :func) 3 (slot cc (ctl-height ctl))))

(defmacro move1-lambda (o k &body tail)
  "A closure of the frame F that sets its place K to the operand O, then TAIL."
  `(let ((o ,o) (k ,k))
     (ecase (opnd-kind o)
       (:const (let ((v (opnd-value o))) (lambda (f) (set-fref f k v) ,@tail)))
       (:ref (let ((j (opnd-value o))) (lambda (f) (set-fref f k (fref f j)) ,@tail)))
       (:expr (let ((g (opnd-value o)))
                (declare (function g))
                (lambda (f) (set-fref f k (funcall g f)) ,@tail))))))

(defun branch-to (cc ctl srcs)
  "A closure of the frame that moves the operands SRCS to the label CTL and
returns the place to go on at (-1: return)."
  (let* ((base (label-base cc ctl))
         (mv (movers (loop for i from 0 below (length srcs) collect (+ base i)) srcs))
         (cell (ctl-cell ctl))
         (o (first srcs)))
    (when (and mv (null (rest srcs)))
      ;; one value: moved by the closure itself
      (return-from branch-to
        (case (ctl-kind ctl)
          (:func (move1-lambda o base -1))
          (:loop (let ((loops (cc-loops cc)))
                   (if loops
                       (move1-lambda o base (wasm-step) (count-loop loops) (car cell))
                       (move1-lambda o base (wasm-step) (car cell)))))
          (t (move1-lambda o base (car cell))))))
    (case (ctl-kind ctl)
      (:func (if mv
                 (lambda (f) (funcall (the function mv) f) -1)
                 (lambda (f) (declare (ignore f)) -1)))
      (:loop (let ((loops (cc-loops cc)))
               (cond ((and mv loops)
                      (lambda (f) (funcall (the function mv) f) (wasm-step) (count-loop loops) (car cell)))
                     (mv (lambda (f) (funcall (the function mv) f) (wasm-step) (car cell)))
                     (loops (lambda (f) (declare (ignore f)) (wasm-step) (count-loop loops) (car cell)))
                     (t (lambda (f) (declare (ignore f)) (wasm-step) (car cell))))))
      (t (if mv
             (lambda (f) (funcall (the function mv) f) (car cell))
             (lambda (f) (declare (ignore f)) (car cell)))))))

(defun end-moves (cc ctl)
  "At the end of the block CTL (reached): its results to their slots."
  (let* ((n (ctl-nr ctl))
         (h (ctl-height ctl))
         (mv (movers (loop for i below n collect (slot cc (+ h i))) (pop-opnds cc n))))
    (when mv (emit cc mv))))

(defun unreachable (cc)
  (setf (cc-reachable cc) nil))

(defun call-result (cc caller nres frame-p depth)
  "The results of the call CALLER (a closure of the frame): it returns the
frame of the results (FRAME-P), else what MAKE-HOST-CALLER returns."
  (declare (function caller))
  (case nres
    (0 (flush-exprs cc)
     (emit cc (lambda (f) (funcall caller f) nil)))
    (1 (push-expr cc (if frame-p (lambda (f) (svref (funcall caller f) 3)) caller) depth))
    (t (flush-exprs cc)
     (let ((k (slot cc (height cc))))
       (emit cc (if frame-p
                    (lambda (f)
                      (let ((rf (funcall caller f)))
                        (dotimes (i nres) (set-fref f (+ k i) (svref rf (+ 3 i))))))
                    (lambda (f)
                      (loop for r in (funcall caller f) for i from k do (set-fref f i r)))))
       (dotimes (i nres) (push-opnd cc (ref (+ k i))))))))

(defop op-00 (#x00) (flush-exprs cc)
       (emit cc (lambda (f) (declare (ignore f)) (wasm-trap "unreachable")) t)
       (unreachable cc))

(defop op-02 (#x02 #x03)
       (let ((np (next cc)) (nr (next cc)))
         (prepare-block cc np)
         (let ((ctl (make-ctl (if (= op #x02) :block :loop) (- (height cc) np) np nr (new-cell cc))))
           (when (= op #x03) (setf (car (ctl-cell ctl)) (pc cc)))
           (vector-push-extend ctl ctrls))))

(defop op-04 (#x04)
       (let ((np (next cc)) (nr (next cc)) (c (pop-opnd cc)))
         (prepare-block cc np)
         (let ((test (tester c))
               (else-cell (new-cell cc)))
           (declare (function test))
           (emit cc (lambda (f) (if (funcall test f) nil (car else-cell))) t)
           (let ((ctl (make-ctl :if (- (height cc) np) np nr (new-cell cc))))
             (setf (ctl-else-cell ctl) else-cell)
             (vector-push-extend ctl ctrls)))))

(defop op-05 (#x05)
       (let ((ctl (top-ctl cc)))
         (when (cc-reachable cc)
           (end-moves cc ctl)
           (let ((cell (ctl-cell ctl)))
             (emit cc (lambda (f) (declare (ignore f)) (car cell)) t)))
         (setf (car (ctl-else-cell ctl)) (pc cc)
               (ctl-else-seen ctl) t)
         (reset-stack cc (ctl-height ctl) (ctl-np ctl))
         (setf (cc-reachable cc) t)))

(defop op-0b (#x0B)
       (let ((ctl (vector-pop ctrls)))
         (if (eq (ctl-kind ctl) :func)
             (when (cc-reachable cc)
               (emit cc (branch-to cc ctl (pop-opnds cc (ctl-nr ctl))) t))
             (progn
               (when (cc-reachable cc) (end-moves cc ctl))
               (when (eq (ctl-kind ctl) :try)
                 (push (vector (ctl-start ctl) (pc cc) (ctl-handlers ctl)) (cc-regions cc)))
               (unless (eq (ctl-kind ctl) :loop) (setf (car (ctl-cell ctl)) (pc cc)))
               (when (and (eq (ctl-kind ctl) :if) (not (ctl-else-seen ctl)))
                 (setf (car (ctl-else-cell ctl)) (pc cc)))
               (reset-stack cc (ctl-height ctl) (ctl-nr ctl))
               (setf (cc-reachable cc) t)))))

(defop op-0c (#x0C)
       (let* ((ctl (label cc (next cc)))
              (srcs (pop-opnds cc (label-arity ctl))))
         (flush-exprs cc)
         (emit cc (branch-to cc ctl srcs) t)
         (unreachable cc)))

(defop op-0d (#x0D)
       (let ((ctl (label cc (next cc)))
              (c (pop-opnd cc)))
         (flush-exprs cc)
         (let ((test (tester c))
               (br (branch-to cc ctl (top-opnds cc (label-arity ctl)))))
           (declare (function test br))
           (emit cc (lambda (f) (if (funcall test f) (funcall br f) nil)) t))))

(defop op-0e (#x0E)
       (let* ((n (next cc))
              (depths (loop repeat (1+ n) collect (next cc)))
              (g (arg-getter (pop-opnd cc))))
         (declare (fixnum n))
         (flush-exprs cc)
         (let ((brs (map 'simple-vector
                         (lambda (d)
                           (let ((ctl (label cc d)))
                             (branch-to cc ctl (top-opnds cc (label-arity ctl)))))
                         depths)))
           (emit cc (lambda (f)
                      (let ((k (wasm-u32 (argv g f))))
                        (funcall (the function (svref brs (if (< k n) k n))) f)))
                 t))
         (unreachable cc)))

(defop op-0f (#x0F)
       (let* ((ctl (aref ctrls 0))
              (srcs (pop-opnds cc (ctl-nr ctl))))
         (flush-exprs cc)
         (emit cc (branch-to cc ctl srcs) t)
         (unreachable cc)))

(defop op-08 (#x08)
       (let* ((tag (svref (wasm-instance-tags inst) (next cc)))
              (n (length (deftype-params (wasm-tag-type tag))))
              (gs (map 'simple-vector #'arg-getter (pop-opnds cc n))))
         (flush-exprs cc)
         (emit cc (lambda (f)
                    (let ((payload (make-array n)))
                      (dotimes (i n) (setf (svref payload i) (argv (svref gs i) f)))
                      (js-throw (make-wasm-exception-object tag payload))))
               t)
         (unreachable cc)))

(defop op-0a (#x0A)
       (let ((g (arg-getter (pop-opnd cc))))
         (flush-exprs cc)
         (emit cc (lambda (f) (wasm-rethrow (non-null (argv g f)))) t)
         (unreachable cc)))

(defop op-1f (#x1F)
       (let* ((np (next cc)) (nr (next cc)) (n (next cc))
              (handlers (loop repeat n
                              collect (let ((kind (next cc))
                                             (index (next cc))
                                             (ctl (label cc (next cc))))
                                        (vector kind
                                                (and index (svref (wasm-instance-tags inst) index))
                                                (label-base cc ctl)
                                                (if (eq (ctl-kind ctl) :func) :return (ctl-cell ctl)))))))
         (prepare-block cc np)
         (let ((ctl (make-ctl :try (- (height cc) np) np nr (new-cell cc))))
           (setf (ctl-start ctl) (pc cc)
                 (ctl-handlers ctl) handlers)
           (vector-push-extend ctl ctrls))))

(defop op-d5 (#xD5 #xD6 #x118 #x119)
       (let* ((ctl (label cc (next cc)))
              (heap (if (> op #xFF) (next cc) nil))
              (nullable (if (> op #xFF) (next cc) nil))
              (arity (label-arity ctl)))
         (flush-exprs cc)
         (let* ((h (height cc))
                (r (arg-getter (aref (cc-stack cc) (1- h)))))
           (if (= op #xD5)
               (let ((br (branch-to cc ctl (opnds-at cc (- h 1 arity) (1- h)))))
                 (declare (function br))
                 (emit cc (lambda (f) (if (eq (argv r f) :null) (funcall br f) nil)) t))
               (let ((br (branch-to cc ctl (top-opnds cc arity))))
                 (declare (function br))
                 (emit cc (case op
                            (#xD6 (lambda (f) (if (eq (argv r f) :null) nil (funcall br f))))
                            (#x118 (with-ref-test (heap nullable)
                                     (lambda (f) (if (test (argv r f)) (funcall br f) nil))))
                            (t (with-ref-test (heap nullable)
                                 (lambda (f) (if (test (argv r f)) nil (funcall br f))))))
                       t)
                 (when (= op #xD6) (pop-opnd cc)))))))

(defop op-1a (#x1A)
       (let ((o (pop-opnd cc)))
         (when (eq (opnd-kind o) :expr)
           (flush-exprs cc)
           (let ((g (opnd-value o)))
             (declare (function g))
             (emit cc (lambda (f) (funcall g f) nil))))))

(defop op-1b (#x1B)
       (let* ((c (pop-opnd cc)) (ob (pop-opnd cc)) (oa (pop-opnd cc))
              (test (tester c))
              (ga (arg-getter oa)) (gb (arg-getter ob)))
         (declare (function test))
         (push-expr cc (lambda (f)
                         (let ((x (argv ga f)) (y (argv gb f)))
                           (if (funcall test f) x y)))
                    (1+ (max-depth (list c oa ob))))))

(defop op-10 (#x10)
       (let* ((callee (svref (wasm-instance-funcs inst) (next cc)))
              (type (wasm-func-type callee))
              (args (pop-opnds cc (length (deftype-params type))))
              (gs (map 'simple-vector #'arg-getter args))
              (code (wasm-func-code callee)))
         (call-result cc (if code
                             (make-wasm-caller callee gs (= (length (deftype-results type)) 1))
                             (make-host-caller callee gs))
                      (length (deftype-results type))
                      (and code (/= (length (deftype-results type)) 1))
                      (1+ (max-depth args)))))

(defop op-11 (#x11 #x14)
       (let ((type (next cc))
              (table (if (= op #x11) (svref (wasm-instance-tables inst) (next cc)) nil))
              (o (pop-opnd cc)))
         ;; the arguments to their slots (they are computed before the function)
         (flush-exprs cc)
         (let ((gs (map 'simple-vector #'arg-getter (pop-opnds cc (length (deftype-params type))))))
           (call-result cc
                        (let ((g (arg-getter o)))
                          (if table
                              (lambda (f) (wasm-call-func (wasm-table-func table (argv g f) type) f gs))
                              (lambda (f) (wasm-call-func (non-null (argv g f)) f gs))))
                        ;; the getter of the function is nested in the call
                        (length (deftype-results type)) t (1+ (opnd-depth o))))))

(defop op-12 (#x12)
       (let* ((callee (svref (wasm-instance-funcs inst) (next cc)))
              (gs (map 'simple-vector #'arg-getter
                       (pop-opnds cc (length (deftype-params (wasm-func-type callee)))))))
         (flush-exprs cc)
         (emit cc (if (wasm-func-code callee)
                      (let* ((c (wasm-func-code callee))
                             (size (frame-size c))
                             (inits (wasm-code-local-inits c))
                             (zero (zero-inits-p inits))
                             (start (+ 3 (wasm-code-nparams c)))
                             (n (length gs)))
                        (declare (simple-vector inits) (fixnum size start n))
                        (lambda (f)
                          (let ((nf (make-array size :initial-element 0)))
                            (dotimes (i n) (setf (svref nf (+ 3 i)) (argv (svref gs i) f)))
                            (setf (svref nf 0) (fref f 0))
                            (unless zero (replace nf inits :start1 start))
                            (set-fref f 1 callee)
                            (set-fref f 2 nf)
                            (wasm-step)
                            -2)))
                      (lambda (f) (wasm-tail-call-func callee f gs)))
               t)
         (unreachable cc)))

(defop op-13 (#x13 #x15)
       (let ((type (next cc))
              (table (if (= op #x13) (svref (wasm-instance-tables inst) (next cc)) nil))
              (g (arg-getter (pop-opnd cc))))
         (flush-exprs cc)
         (let ((gs (map 'simple-vector #'arg-getter (pop-opnds cc (length (deftype-params type))))))
           (emit cc (if table
                        (lambda (f) (wasm-tail-call-func (wasm-table-func table (argv g f) type) f gs))
                        (lambda (f) (wasm-tail-call-func (non-null (argv g f)) f gs)))
                 t))
         (unreachable cc)))

;;; ---- compiling: locals, globals, tables, references

(defop op-20 (#x20) (push-opnd cc (ref (+ 3 (next cc)))))

(defop op-21 (#x21 #x22)
       (let ((k (+ 3 (next cc)))
              (o (pop-opnd cc)))
         (flush-exprs cc)
         (flush-place cc k)
         (emit cc (ecase (opnd-kind o)
                    (:const (let ((v (opnd-value o))) (lambda (f) (set-fref f k v))))
                    (:ref (let ((j (opnd-value o))) (lambda (f) (set-fref f k (fref f j)))))
                    (:expr (let ((g (opnd-value o)))
                             (declare (function g))
                             (lambda (f) (set-fref f k (funcall g f)))))))
         (when (= op #x22) (push-opnd cc (ref k)))))

(defop op-23 (#x23)
       (let ((g (svref (wasm-instance-globals inst) (next cc))))
         (if (wasm-global-mutable g)
             (push-expr cc (lambda (f) (declare (ignore f)) (wasm-global-value g)) 1)
             (push-opnd cc (const (wasm-global-value g))))))

(defop op-24 (#x24)
       (let ((g (svref (wasm-instance-globals inst) (next cc))))
         (stmt1 nil (v) (setf (wasm-global-value g) v))))

(defop op-25 (#x25)
       (let ((table (svref (wasm-instance-tables inst) (next cc))))
         (un :i32 (i)
           (let ((elements (wasm-table-entries table))
                 (i (wasm-u32 i)))
             (declare (simple-vector elements))
             (when (>= i (length elements)) (wasm-trap "table index is out of bounds"))
             (svref elements i)))))

(defop op-26 (#x26)
       (let ((table (svref (wasm-instance-tables inst) (next cc))))
         (stmt2 nil (i v)
           (let ((elements (wasm-table-entries table))
                 (i (wasm-u32 i)))
             (declare (simple-vector elements))
             (when (>= i (length elements)) (wasm-trap "table index is out of bounds"))
             (setf (svref elements i) v)))))

(defop op-41 (#x41 #x42 #x43 #x44) (push-opnd cc (const (next cc))))

(defop op-d0 (#xD0) (push-opnd cc (const :null)))

(defop op-d1 (#xD1) (cmp1 nil (a) (eq a :null)))

(defop op-d2 (#xD2) (push-opnd cc (const (svref (wasm-instance-funcs inst) (next cc)))))

(defop op-d3 (#xD3) (cmp2 nil (a b) (eql a b)))

(defop op-d4 (#xD4) (un nil (a) (non-null a)))

(defop op-ec (#xEC)
       (let ((elem (next cc))
             (table (svref (wasm-instance-tables inst) (next cc))))
         (stmt-n 3 (d s n)
           (let ((segment (svref (wasm-instance-elems inst) elem))
                 (entries (wasm-table-entries table))
                 (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
             (declare (simple-vector segment entries))
             (when (> (+ s n) (length segment)) (wasm-trap "table index is out of bounds"))
             (when (> (+ d n) (length entries)) (wasm-trap "table index is out of bounds"))
             (replace entries segment :start1 d :start2 s :end2 (+ s n))))))

(defop op-ed (#xED)
       (let ((elem (next cc)))
         (flush-exprs cc)
         (emit cc (lambda (f)
                    (declare (ignore f))
                    (setf (svref (wasm-instance-elems inst) elem) #())
                    nil))))

(defop op-ee (#xEE)
       (let ((dst (svref (wasm-instance-tables inst) (next cc)))
             (src (svref (wasm-instance-tables inst) (next cc))))
         (stmt-n 3 (d s n)
           (let ((dst (wasm-table-entries dst))
                 (src (wasm-table-entries src))
                 (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
             (declare (simple-vector dst src))
             (when (> (+ s n) (length src)) (wasm-trap "table index is out of bounds"))
             (when (> (+ d n) (length dst)) (wasm-trap "table index is out of bounds"))
             (replace dst src :start1 d :start2 s :end2 (+ s n))))))

(defop op-ef (#xEF)
       (let ((table (svref (wasm-instance-tables inst) (next cc)))
              (k (slot cc (- (height cc) 2))))
         (stmt2 nil (init n) (set-fref f k (or (wasm-table-grow table (wasm-u32 n) init) -1)))
         (push-opnd cc (ref k))))

(defop op-f0 (#xF0)
       (let ((table (svref (wasm-instance-tables inst) (next cc))))
         (push-expr cc (lambda (f) (declare (ignore f)) (length (wasm-table-entries table))) 1)))

(defop op-f1 (#xF1)
       (let ((table (svref (wasm-instance-tables inst) (next cc))))
         (stmt-n 3 (i v n)
           (let ((elements (wasm-table-entries table))
                 (n (wasm-u32 n)) (i (wasm-u32 i)))
             (declare (simple-vector elements))
             (when (> (+ i n) (length elements)) (wasm-trap "table index is out of bounds"))
             (fill elements v :start i :end (+ i n))))))

;;; ---- compiling: memory

(defmacro memory-bytes ()
  `(the ta-bytes (arraybuffer-data (wasm-memory-buffer mem))))

(defmacro with-address ((ea d size) addr &body body)
  "BODY with D the octets of the memory and EA the address of an access of
SIZE octets at ADDR + OFFSET, checked."
  `(let ((,d (memory-bytes))
         (,ea (+ (wasm-u32 ,addr) offset)))
     (when (> (+ ,ea ,size) (length ,d)) (wasm-trap "memory access out of bounds"))
     ,@body))

(defmacro load-u (size)
  "The unsigned of SIZE octets at EA in D (checked by WITH-ADDRESS)."
  `(locally (declare (optimize (safety 0)))
     (logior ,@(loop for k below size
                     collect (if (= k 0) `(aref d ea) `(ash (aref d (+ ea ,k)) ,(* 8 k)))))))

(defmacro store-u (size v)
  `(locally (declare (optimize (safety 0)))
     ,@(loop for k below size
             collect `(setf (aref d (+ ea ,k)) (ldb (byte 8 ,(* 8 k)) ,v)))))

(defmacro mem-load (size form)
  `(un :i32 (a) (with-address (ea d ,size) a (let ((u (load-u ,size))) ,form))))

(defmacro mem-store (type size form)
  `(stmt2 nil (a v)
     (let ((v v)) ,@(type-decl type '(v)) (with-address (ea d ,size) a (let ((u ,form)) (store-u ,size u))))))

(defop op-28 (#x28) (with-offset (mem-load 4 (wasm-i32 u))))

(defop op-29 (#x29) (with-offset (mem-load 8 (wasm-i64 u))))

(defop op-2a (#x2A) (with-offset (mem-load 4 (float32-bits-to-double u))))

(defop op-2b (#x2B) (with-offset (mem-load 8 (wasm-bits-f64 u))))

(defop op-2c (#x2C #x30) (with-offset (mem-load 1 (wasm-sign-extend u 8))))

(defop op-2d (#x2D #x31) (with-offset (mem-load 1 u)))

(defop op-2e (#x2E #x32) (with-offset (mem-load 2 (wasm-sign-extend u 16))))

(defop op-2f (#x2F #x33) (with-offset (mem-load 2 u)))

(defop op-34 (#x34) (with-offset (mem-load 4 (wasm-sign-extend u 32))))

(defop op-35 (#x35) (with-offset (mem-load 4 u)))

(defop op-36 (#x36) (with-offset (mem-store :i32 4 v)))

(defop op-37 (#x37) (with-offset (mem-store :i64 8 v)))

(defop op-38 (#x38) (with-offset (mem-store :f 4 (double-to-float32-bits v))))

(defop op-39 (#x39) (with-offset (mem-store :f 8 (wasm-f64-bits v))))

(defop op-3a (#x3A #x3C) (with-offset (mem-store nil 1 v)))

(defop op-3b (#x3B #x3D) (with-offset (mem-store nil 2 v)))

(defop op-3e (#x3E) (with-offset (mem-store nil 4 v)))

(defop op-140 (#x140) (with-offset (mem-load 16 u)))

(defop op-3f (#x3F) (push-expr cc (lambda (f) (declare (ignore f)) (wasm-memory-pages mem)) 1))

(defop op-40 (#x40) (let ((k (slot cc (1- (height cc)))))
                  (stmt1 nil (n) (set-fref f k (or (wasm-memory-grow mem (wasm-u32 n)) -1)))
                  (push-opnd cc (ref k))))

(defop op-e8 (#xE8) (let ((index (next cc)))
                  (stmt-n 3 (d s n)
                    (let ((segment (svref (wasm-instance-datas inst) index))
                          (data (memory-bytes))
                          (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
                      (declare (type ta-bytes segment))
                      (when (> (+ s n) (length segment)) (wasm-trap "memory access out of bounds"))
                      (when (> (+ d n) (length data)) (wasm-trap "memory access out of bounds"))
                      (replace data segment :start1 d :start2 s :end2 (+ s n))))))

(defop op-e9 (#xE9) (let ((index (next cc)))
                  (flush-exprs cc)
                  (emit cc (lambda (f)
                             (declare (ignore f))
                             (setf (svref (wasm-instance-datas inst) index) *no-bytes*)
                             nil))))

(defop op-ea (#xEA) (stmt-n 3 (d s n)
                  (let ((data (memory-bytes))
                        (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
                    (when (> (+ s n) (length data)) (wasm-trap "memory access out of bounds"))
                    (when (> (+ d n) (length data)) (wasm-trap "memory access out of bounds"))
                    (replace data data :start1 d :start2 s :end2 (+ s n)))))

(defop op-eb (#xEB) (stmt-n 3 (d v n)
                  (let ((data (memory-bytes))
                        (n (wasm-u32 n)) (v (logand v #xFF)) (d (wasm-u32 d)))
                    (when (> (+ d n) (length data)) (wasm-trap "memory access out of bounds"))
                    (fill data v :start d :end (+ d n)))))

;;; ---- compiling: numbers

(defop op-45 (#x45) (let ((o (pop-opnd cc)))
            (if (opnd-test o)
                (let ((test (opnd-test o)))
                  (declare (function test))
                  (push-test cc (lambda (f) (not (funcall test f))) (1+ (opnd-depth o))))
                (progn (push-opnd cc o) (cmp1 :i32 (a) (eql a 0))))))

(defop op-46 (#x46) (cmp2 :i32 (a b) (= a b)))

(defop op-47 (#x47) (cmp2 :i32 (a b) (/= a b)))

(defop op-48 (#x48) (cmp2 :i32 (a b) (< a b)))

(defop op-49 (#x49) (cmp2 :i32 (a b) (< (wasm-u32 a) (wasm-u32 b))))

(defop op-4a (#x4A) (cmp2 :i32 (a b) (> a b)))

(defop op-4b (#x4B) (cmp2 :i32 (a b) (> (wasm-u32 a) (wasm-u32 b))))

(defop op-4c (#x4C) (cmp2 :i32 (a b) (<= a b)))

(defop op-4d (#x4D) (cmp2 :i32 (a b) (<= (wasm-u32 a) (wasm-u32 b))))

(defop op-4e (#x4E) (cmp2 :i32 (a b) (>= a b)))

(defop op-4f (#x4F) (cmp2 :i32 (a b) (>= (wasm-u32 a) (wasm-u32 b))))

(defop op-67 (#x67) (un :i32 (a) (- 32 (integer-length (wasm-u32 a)))))

(defop op-68 (#x68) (un :i32 (a) (wasm-ctz a 32)))

(defop op-69 (#x69) (un :i32 (a) (logcount (wasm-u32 a))))

(defop op-6a (#x6A) (bin :i32 (a b) (wasm-i32 (+ a b))))

(defop op-6b (#x6B) (bin :i32 (a b) (wasm-i32 (- a b))))

(defop op-6c (#x6C) (bin :i32 (a b) (wasm-i32 (* a b))))

(defop op-6d (#x6D) (bin :i32 (a b) (wasm-div-s a b 32)))

(defop op-6e (#x6E) (bin :i32 (a b) (wasm-div-u a b 32)))

(defop op-6f (#x6F) (bin :i32 (a b) (wasm-rem-s a b)))

(defop op-70 (#x70) (bin :i32 (a b) (wasm-rem-u a b 32)))

(defop op-71 (#x71) (bin :i32 (a b) (logand a b)))

(defop op-72 (#x72) (bin :i32 (a b) (logior a b)))

(defop op-73 (#x73) (bin :i32 (a b) (logxor a b)))

(defop op-74 (#x74) (bin :i32 (a b) (wasm-i32 (ash (logand a (ash #xFFFFFFFF (- (logand b 31)))) (logand b 31)))))

(defop op-75 (#x75) (bin :i32 (a b) (ash a (- (logand b 31)))))

(defop op-76 (#x76) (bin :i32 (a b) (wasm-i32 (ash (wasm-u32 a) (- (logand b 31))))))

(defop op-77 (#x77) (bin :i32 (a b) (wasm-rotl a (logand b 31) 32)))

(defop op-78 (#x78) (bin :i32 (a b) (wasm-rotl a (- 32 (logand b 31)) 32)))

(defop op-a7 (#xA7) (un :i64 (a) (wasm-i32 a)))

(defop op-c0 (#xC0) (un :i32 (a) (wasm-sign-extend a 8)))

(defop op-c1 (#xC1) (un :i32 (a) (wasm-sign-extend a 16)))

(defop op-50 (#x50) (cmp1 :i64 (a) (eql a 0)))

(defop op-51 (#x51) (cmp2 :i64 (a b) (= a b)))

(defop op-52 (#x52) (cmp2 :i64 (a b) (/= a b)))

(defop op-53 (#x53) (cmp2 :i64 (a b) (< a b)))

(defop op-54 (#x54) (cmp2 :i64 (a b) (< (wasm-u64 a) (wasm-u64 b))))

(defop op-55 (#x55) (cmp2 :i64 (a b) (> a b)))

(defop op-56 (#x56) (cmp2 :i64 (a b) (> (wasm-u64 a) (wasm-u64 b))))

(defop op-57 (#x57) (cmp2 :i64 (a b) (<= a b)))

(defop op-58 (#x58) (cmp2 :i64 (a b) (<= (wasm-u64 a) (wasm-u64 b))))

(defop op-59 (#x59) (cmp2 :i64 (a b) (>= a b)))

(defop op-5a (#x5A) (cmp2 :i64 (a b) (>= (wasm-u64 a) (wasm-u64 b))))

(defop op-79 (#x79) (un :i64 (a) (- 64 (integer-length (wasm-u64 a)))))

(defop op-7a (#x7A) (un :i64 (a) (wasm-ctz a 64)))

(defop op-7b (#x7B) (un :i64 (a) (logcount (wasm-u64 a))))

(defop op-7c (#x7C) (bin :i64 (a b) (wasm-i64 (+ a b))))

(defop op-7d (#x7D) (bin :i64 (a b) (wasm-i64 (- a b))))

(defop op-7e (#x7E) (bin :i64 (a b) (wasm-i64 (* a b))))

(defop op-7f (#x7F) (bin :i64 (a b) (wasm-div-s a b 64)))

(defop op-80 (#x80) (bin :i64 (a b) (wasm-div-u a b 64)))

(defop op-81 (#x81) (bin :i64 (a b) (wasm-rem-s a b)))

(defop op-82 (#x82) (bin :i64 (a b) (wasm-rem-u a b 64)))

(defop op-83 (#x83) (bin :i64 (a b) (logand a b)))

(defop op-84 (#x84) (bin :i64 (a b) (logior a b)))

(defop op-85 (#x85) (bin :i64 (a b) (logxor a b)))

(defop op-86 (#x86) (bin :i64 (a b) (wasm-i64 (ash (logand a (ash #xFFFFFFFFFFFFFFFF (- (logand b 63))))
                                         (logand b 63)))))

(defop op-87 (#x87) (bin :i64 (a b) (ash a (- (logand b 63)))))

(defop op-88 (#x88) (bin :i64 (a b) (wasm-i64 (ash (wasm-u64 a) (- (logand b 63))))))

(defop op-89 (#x89) (bin :i64 (a b) (wasm-rotl a (logand b 63) 64)))

(defop op-8a (#x8A) (bin :i64 (a b) (wasm-rotl a (- 64 (logand b 63)) 64)))

(defop op-ac (#xAC))

(defop op-ad (#xAD) (un :i32 (a) (wasm-u32 a)))

(defop op-c2 (#xC2 #xC3 #xC4) (let ((bits (case op (#xC2 8) (#xC3 16) (t 32))))
                        (un :i64 (a) (wasm-sign-extend a bits))))

(defop op-5b (#x5B #x61) (cmp2 :f (a b) (and (not (nan-p a)) (not (nan-p b)) (= a b))))

(defop op-5c (#x5C #x62) (cmp2 :f (a b) (or (nan-p a) (nan-p b) (/= a b))))

(defop op-5d (#x5D #x63) (cmp2 :f (a b) (and (not (nan-p a)) (not (nan-p b)) (< a b))))

(defop op-5e (#x5E #x64) (cmp2 :f (a b) (and (not (nan-p a)) (not (nan-p b)) (> a b))))

(defop op-5f (#x5F #x65) (cmp2 :f (a b) (and (not (nan-p a)) (not (nan-p b)) (<= a b))))

(defop op-60 (#x60 #x66) (cmp2 :f (a b) (and (not (nan-p a)) (not (nan-p b)) (>= a b))))

(defop op-8b (#x8B #x99) (un :f (a) (wasm-fabs a)))

(defop op-8c (#x8C #x9A) (un :f (a) (wasm-fneg a)))

(defop op-8d (#x8D #x9B) (un :f (a) (wasm-fint a :ceil)))

(defop op-8e (#x8E #x9C) (un :f (a) (wasm-fint a :floor)))

(defop op-8f (#x8F #x9D) (un :f (a) (wasm-fint a :trunc)))

(defop op-90 (#x90 #x9E) (un :f (a) (wasm-fint a :nearest)))

(defop op-91 (#x91) (un :f (a) (js-fround (wasm-fsqrt a))))

(defop op-92 (#x92) (bin :f (a b) (js-fround (f64+ a b))))

(defop op-93 (#x93) (bin :f (a b) (js-fround (f64- a b))))

(defop op-94 (#x94) (bin :f (a b) (js-fround (f64* a b))))

(defop op-95 (#x95) (bin :f (a b) (js-fround (f64/ a b))))

(defop op-96 (#x96 #xA4) (bin :f (a b) (wasm-fmin a b)))

(defop op-97 (#x97 #xA5) (bin :f (a b) (wasm-fmax a b)))

(defop op-98 (#x98 #xA6) (bin :f (a b) (wasm-fcopysign a b)))

(defop op-9f (#x9F) (un :f (a) (wasm-fsqrt a)))

(defop op-a0 (#xA0) (bin :f (a b) (f64+ a b)))

(defop op-a1 (#xA1) (bin :f (a b) (f64- a b)))

(defop op-a2 (#xA2) (bin :f (a b) (f64* a b)))

(defop op-a3 (#xA3) (bin :f (a b) (f64/ a b)))

(defop op-a8 (#xA8 #xAA) (un :f (a) (wasm-trunc a -2147483648 2147483647 nil)))

(defop op-a9 (#xA9 #xAB) (un :f (a) (wasm-i32 (wasm-trunc a 0 4294967295 nil))))

(defop op-ae (#xAE #xB0) (un :f (a) (wasm-trunc a -9223372036854775808 9223372036854775807 nil)))

(defop op-af (#xAF #xB1) (un :f (a) (wasm-i64 (wasm-trunc a 0 18446744073709551615 nil))))

(defop op-b2 (#xB2) (un :i32 (a) (wasm-integer-to-f32 a)))

(defop op-b3 (#xB3) (un :i32 (a) (wasm-integer-to-f32 (wasm-u32 a))))

(defop op-b4 (#xB4) (un :i64 (a) (wasm-integer-to-f32 a)))

(defop op-b5 (#xB5) (un :i64 (a) (wasm-integer-to-f32 (wasm-u64 a))))

(defop op-b6 (#xB6) (un :f (a) (js-fround a)))

(defop op-b7 (#xB7) (un :i32 (a) (wasm-integer-to-f64 a)))

(defop op-b8 (#xB8) (un :i32 (a) (wasm-integer-to-f64 (wasm-u32 a))))

(defop op-b9 (#xB9) (un :i64 (a) (wasm-integer-to-f64 a)))

(defop op-ba (#xBA) (un :i64 (a) (wasm-integer-to-f64 (wasm-u64 a))))

(defop op-bb (#xBB))

(defop op-bc (#xBC) (un :f (a) (wasm-i32 (double-to-float32-bits a))))

(defop op-bd (#xBD) (un :f (a) (wasm-f64-bits a)))

(defop op-be (#xBE) (un :i32 (a) (float32-bits-to-double (wasm-u32 a))))

(defop op-bf (#xBF) (un :i64 (a) (wasm-bits-f64 a)))

(defop op-e0 (#xE0 #xE2) (un :f (a) (wasm-trunc a -2147483648 2147483647 t)))

(defop op-e1 (#xE1 #xE3) (un :f (a) (wasm-i32 (wasm-trunc a 0 4294967295 t))))

(defop op-e4 (#xE4 #xE6) (un :f (a) (wasm-trunc a -9223372036854775808 9223372036854775807 t)))

(defop op-e5 (#xE5 #xE7) (un :f (a) (wasm-i64 (wasm-trunc a 0 18446744073709551615 t))))

;;; ---- compiling: GC and SIMD

(defmacro gc-data (form)
  `(wasm-gc-array-data (non-null ,form)))

(defun array-bounds (start n length)
  (when (> (+ start n) length) (wasm-trap "array element access out of bounds")))

(defop op-100 (#x100 #x108)
       (let* ((type (next cc))
              (n (if (= op #x100) (length (deftype-fields type)) (next cc)))
              (args (pop-opnds cc n))
              (gs (map 'simple-vector #'arg-getter args))
              (struct-p (= op #x100))
              (bits (if struct-p
                        (map 'simple-vector (lambda (i) (wasm-packed-bits type i))
                             (loop for i below n collect i))
                        (make-array n :initial-element (wasm-packed-bits type 0)))))
         (macrolet ((small (count)
                      (let* ((vars (loop repeat count collect (gensym "GET")))
                             (vals (loop for v in vars collect `(argv ,v f))))
                        `(let ,(loop for v in vars for i from 0 collect `(,v (svref gs ,i)))
                           (if struct-p
                               (lambda (f)
                                 ,(if (= count 1)
                                      `(make-wasm-struct type ,(first vals))
                                      `(make-wasm-record type ,(first vals) ,(second vals)
                                                         ,(if (cddr vals) `(vector ,@(cddr vals)) #()))))
                               (lambda (f) (make-wasm-gc-array type (vector ,@vals))))))))
           (push-expr cc
                      (cond ((and struct-p (float-box-type-p type))
                             (let ((g (svref gs 0)))
                               (lambda (f) (make-float-box type (argv g f)))))
                            ((and (<= 1 n 4) (every #'null bits))
                             (case n (1 (small 1)) (2 (small 2)) (3 (small 3)) (t (small 4))))
                            (struct-p
                             (lambda (f)
                               (flet ((field (i) (wasm-pack (argv (svref gs i) f) (svref bits i))))
                                 (case n
                                   (0 (make-wasm-struct type nil))
                                   (1 (make-wasm-struct type (field 0)))
                                   (t (let ((a (field 0)) (b (field 1))
                                            (rest (if (= n 2) #() (make-array (- n 2)))))
                                        (loop for i from 2 below n do (setf (svref rest (- i 2)) (field i)))
                                        (make-wasm-record type a b rest)))))))
                            (t (lambda (f)
                                 (let ((data (make-array n)))
                                   (dotimes (i n)
                                     (setf (svref data i)
                                           (wasm-pack (argv (svref gs i) f) (svref bits i))))
                                   (make-wasm-gc-array type data)))))
                      (1+ (max-depth args))))))

(defop op-101 (#x101) (let ((type (next cc)))
               (push-expr cc (lambda (f)
                               (declare (ignore f))
                               (wasm-struct-from-vector type (deftype-defaults type)))
                          1)))

(defop op-102 (#x102 #x104) (let ((i (next cc))) (un nil (a) (wasm-field (non-null a) i))))

(defop op-103 (#x103) (let ((i (next cc)) (bits (next cc)))
               (un nil (a) (wasm-sign-extend (wasm-field (non-null a) i) bits))))

(defop op-105 (#x105) (let ((i (next cc)) (bits (next cc)))
               (stmt2 nil (r v) (setf (wasm-field (non-null r) i) (wasm-pack v bits)))))

(defop op-106 (#x106) (let* ((type (next cc)) (bits (wasm-packed-bits type 0)))
               (bin nil (init n) (make-wasm-gc-array type (wasm-array-data (wasm-u32 n) (wasm-pack init bits))))))

(defop op-107 (#x107) (let ((type (next cc)))
               (un nil (n) (make-wasm-gc-array type (wasm-array-data (wasm-u32 n)
                                                               (svref (deftype-defaults type) 0))))))

(defop op-109 (#x109) (let* ((type (next cc))
                    (index (next cc))
                    (storage (svref (deftype-fields type) 0)))
               (bin nil (s n)
                 (let ((segment (svref (wasm-instance-datas inst) index))
                       (n (wasm-u32 n)) (s (wasm-u32 s)))
                   (when (> (+ s (* n (wasm-storage-size storage))) (length segment))
                     (wasm-trap "data segment out of bounds"))
                   (wasm-array-data n 0)
                   (make-wasm-gc-array type (wasm-read-elements segment s n storage))))))

(defop op-10a (#x10A) (let ((type (next cc))
                    (index (next cc)))
               (bin nil (s n)
                 (let ((segment (svref (wasm-instance-elems inst) index))
                       (n (wasm-u32 n)) (s (wasm-u32 s)))
                   (declare (simple-vector segment))
                   (when (> (+ s n) (length segment)) (wasm-trap "element segment out of bounds"))
                   (make-wasm-gc-array type (subseq segment s (+ s n)))))))

(defop op-10b (#x10B #x10D)
       (bin nil (r i)
         (let ((data (gc-data r)) (i (wasm-u32 i)))
           (array-bounds i 1 (length data))
           (svref data i))))

(defop op-10c (#x10C) (let ((bits (next cc)))
               (bin nil (r i)
                 (let ((data (gc-data r)) (i (wasm-u32 i)))
                   (array-bounds i 1 (length data))
                   (wasm-sign-extend (svref data i) bits)))))

(defop op-10e (#x10E) (let ((bits (next cc)))
               (stmt-n 3 (r i v)
                 (let ((data (gc-data r)) (i (wasm-u32 i)))
                   (array-bounds i 1 (length data))
                   (setf (svref data i) (wasm-pack v bits))))))

(defop op-10f (#x10F) (un nil (a) (length (gc-data a))))

(defop op-110 (#x110) (let ((bits (next cc)))
               (stmt-n 4 (r i v n)
                 (let ((data (gc-data r)) (i (wasm-u32 i)) (n (wasm-u32 n)))
                   (array-bounds i n (length data))
                   (fill data (wasm-pack v bits) :start i :end (+ i n))))))

(defop op-111 (#x111) (stmt-n 5 (dr d sr s n)
               (let ((dst (gc-data dr)) (d (wasm-u32 d))
                     (src (gc-data sr)) (s (wasm-u32 s))
                     (n (wasm-u32 n)))
                 (array-bounds s n (length src))
                 (array-bounds d n (length dst))
                 (replace dst src :start1 d :start2 s :end2 (+ s n)))))

(defop op-112 (#x112) (let* ((type (next cc))
                    (index (next cc))
                    (storage (svref (deftype-fields type) 0)))
               (stmt-n 4 (r d s n)
                 (let ((data (gc-data r))
                       (segment (svref (wasm-instance-datas inst) index))
                       (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
                   (array-bounds d n (length data))
                   (when (> (+ s (* n (wasm-storage-size storage))) (length segment))
                     (wasm-trap "data segment out of bounds"))
                   (replace data (wasm-read-elements segment s n storage) :start1 d)))))

(defop op-113 (#x113) (let ((index (next cc)))
               (stmt-n 4 (r d s n)
                 (let ((data (gc-data r))
                       (segment (svref (wasm-instance-elems inst) index))
                       (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
                   (declare (simple-vector segment))
                   (array-bounds d n (length data))
                   (when (> (+ s n) (length segment)) (wasm-trap "element segment out of bounds"))
                   (replace data segment :start1 d :start2 s :end2 (+ s n))))))

(defop op-114 (#x114) (with-ref-test ((next cc) (next cc)) (cmp1 nil (a) (test a))))

(defop op-116 (#x116) (with-ref-test ((next cc) (next cc))
                        (un nil (a) (unless (test a) (wasm-trap "illegal cast")) a)))

(defop op-11a (#x11A) (un nil (a) (wasm-any-from-extern a)))

(defop op-11b (#x11B))

(defop op-11c (#x11C) (un :i32 (a) (wasm-sign-extend a 31)))

(defop op-11d (#x11D) (un nil (a) (non-null a)))

(defop op-11e (#x11E) (un nil (a) (logand (non-null a) #x7FFFFFFF)))

(defop op-141 (#x141) (push-opnd cc (const (next cc))))

(defop op-142 (#x142) (let ((lane (next cc)))
               (un nil (a) (wasm-i64 (ldb (byte 64 (* 64 lane)) a)))))

(defop op-143 (#x143) (bin nil (a s)
               (let ((s (logand s 63)))
                 (logior (ash (ldb (byte 64 0) a) (- s))
                         (ash (ash (ldb (byte 64 64) a) (- s)) 64)))))

(defop op-144 (#x144) (bin nil (a b)
               (logior (ldb (byte 64 0) (+ (ldb (byte 64 0) a) (ldb (byte 64 0) b)))
                       (ash (ldb (byte 64 0) (+ (ldb (byte 64 64) a) (ldb (byte 64 64) b))) 64))))

(defop op-145 (#x145 #x146)
       (let ((k (if (= op #x145) 0 64)))
         (bin nil (a b)
           (logior (* (ldb (byte 32 k) a) (ldb (byte 32 k) b))
                   (ash (* (ldb (byte 32 (+ k 32)) a) (ldb (byte 32 (+ k 32)) b)) 64)))))

;;; ---- compiling a function

(defun seq (stmts)
  "One statement of the statements STMTS (only the last may jump)."
  (let ((n (length stmts)))
    (declare (simple-vector stmts))
    (case n
      (1 (svref stmts 0))
      (2 (let ((a (svref stmts 0)) (b (svref stmts 1)))
           (declare (function a b))
           (lambda (f) (funcall a f) (funcall b f))))
      (3 (let ((a (svref stmts 0)) (b (svref stmts 1)) (c (svref stmts 2)))
           (declare (function a b c))
           (lambda (f) (funcall a f) (funcall b f) (funcall c f))))
      (4 (let ((a (svref stmts 0)) (b (svref stmts 1)) (c (svref stmts 2)) (d (svref stmts 3)))
           (declare (function a b c d))
           (lambda (f) (funcall a f) (funcall b f) (funcall c f) (funcall d f))))
      (5 (let ((a (svref stmts 0)) (b (svref stmts 1)) (c (svref stmts 2)) (d (svref stmts 3))
               (e (svref stmts 4)))
           (declare (function a b c d e))
           (lambda (f) (funcall a f) (funcall b f) (funcall c f) (funcall d f) (funcall e f))))
      (t (let ((last (svref stmts (1- n)))
               (m (1- n)))
           (declare (function last))
           (lambda (f)
             (dotimes (i m) (funcall (the function (svref stmts i)) f))
             (funcall last f)))))))

(defun assemble (cc)
  "The statements of CC joined in basic blocks; the places of the cells and
of the regions renumbered: (values statements regions)."
  (let* ((stmts (cc-stmts cc))
         (jumps (cc-jumps cc))
         (n (length stmts))
         (leader (make-array (1+ n) :initial-element nil))
         (map (make-array (1+ n) :initial-element 0))
         (blocks '()))
    (setf (svref leader 0) t (svref leader n) t)
    (dolist (c (cc-cells cc)) (setf (svref leader (car c)) t))
    (dolist (r (cc-regions cc)) (setf (svref leader (svref r 0)) t (svref leader (svref r 1)) t))
    (dotimes (i n) (when (aref jumps i) (setf (svref leader (1+ i)) t)))
    (let ((b -1))
      (dotimes (i (1+ n))
        (when (svref leader i) (incf b))
        (setf (svref map i) b)))
    (let ((start 0))
      (loop for i from 1 to n
            when (svref leader i)
              do (push (seq (subseq stmts start i)) blocks)
                 (setf start i)))
    (dolist (c (cc-cells cc)) (setf (car c) (svref map (car c))))
    (values (coerce (nreverse blocks) 'simple-vector)
            (mapcar (lambda (r) (vector (svref map (svref r 0)) (svref map (svref r 1)) (svref r 2)))
                    (reverse (cc-regions cc))))))

(defun wasm-compile-function (func)
  "Compile the WASM-FUNC FUNC (of a module): the closure of a frame that runs it."
  (let* ((code (wasm-func-code func))
         (type (wasm-func-type func))
         (cc (make-cc (wasm-func-instance func) (wasm-code-code code) (+ 3 (wasm-code-nlocals code)))))
    (when (and *wasm-native-later* (native-compiler-p))
      (setf (cc-loops cc) (cons 0 func)))
    (vector-push-extend (make-ctl :func 0 0 (length (deftype-results type)) nil) (cc-ctrls cc))
    (loop while (> (length (cc-ctrls cc)) 0)
          do (let* ((op (next cc))
                    (fn (and (< op (length *ops*)) (svref *ops* op))))
               (unless fn (error "wasm: unknown instruction ~X" op))
               (funcall (the function fn) cc op)))
    (emit cc (lambda (f) (declare (ignore f)) (error "wasm: the end of the code was run")) t)
    (multiple-value-bind (stmts regions) (assemble cc)
      (let ((run (if (and (= (length stmts) 2) (null regions)
                          (notany (lambda (c) (eql (car c) 0)) (cc-cells cc)))
                     ;; one block that does not jump back: it returns
                     (svref stmts 0)
                     (make-runner stmts regions))))
        (setf (wasm-func-run func)
              (if (native-compiler-p) (counting-runner func run) run))))))
