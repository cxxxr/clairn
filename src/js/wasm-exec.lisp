;;;; WebAssembly: instances and the interpreter.
;;;;
;;;; The values while running: i32 and i64 are Lisp integers in the signed
;;;; range of their width (so they may be bignums on clysm, whose fixnums
;;;; have 31 bits: never declare them fixnums), f32 and f64 are double
;;;; floats (an f32 is a double that a single represents exactly: every
;;;; operation on f32 rounds with JS-FROUND), a null reference is :null, a
;;;; funcref a WASM-FUNC, an externref the JavaScript value itself.
;;;;
;;;; WASM-RUN executes the code that wasm-module.lisp compiled with a stack
;;;; of values (the locals of each frame, then its operands) and a stack of
;;;; frames, both simple vectors: a call between WebAssembly functions does
;;;; not recurse in Lisp (the stack of Wasm, where clysm runs, is shallow).
;;;; A call of an imported JavaScript function goes through JavaScript and
;;;; may come back here: that is a new WASM-RUN.

(defpackage :clairn/js/wasm-exec
  (:use :cl :clairn.util)
  (:import-from :clairn/js/float #:+nan+ #:double-bits #:double-to-float32-bits #:f64* #:f64+
                #:f64- #:f64/ #:finite-p #:float32-bits-to-double #:infinite-p #:js-fround
                #:make-double-from-bits #:nan-p)
  (:import-from :clairn/js/numconv #:integer-to-double)
  (:import-from :clairn/js/types #:arraybuffer-data #:arraybuffer-detach-key #:code #:intrinsic
                #:js-bigint-value #:js-native-p #:js-object-p #:js-wasm-table #:make-js-bigint
                #:native-data #:wasm-global-value #:wasm-memory-buffer #:wasm-memory-maximum
                #:wasm-table-entries #:wasm-table-maximum)
  (:import-from :clairn/js/objects #:js-throw)
  (:import-from :clairn/js/convert #:norm-int #:norm-number #:to-double #:to-int32)
  (:import-from :clairn/js/function #:apply-vector #:count-step #:make-error-object
                #:throw-range-error #:throw-type-error)
  (:import-from :clairn/js/iteration #:iterable-to-list)
  (:import-from :clairn/js/builtins-number #:to-bigint)
  (:import-from :clairn/js/builtins-string #:vpush)
  (:import-from :clairn/js/builtins-typedarray #:*no-bytes* #:buffer-length #:detach-array-buffer
                #:make-array-buffer-object #:make-byte-block #:ta-bytes)
  (:import-from :clairn/js/wasm-module #:+wasm-max-pages+ #:+wasm-max-table-size+
                #:+wasm-page-size+ #:wasm-code-code #:wasm-code-local-inits #:wasm-code-max-height
                #:wasm-code-nlocals #:wasm-code-nparams #:wasm-code-type #:wasm-data-bytes
                #:wasm-data-memory #:wasm-data-mode #:wasm-data-offset #:wasm-elem-inits
                #:wasm-elem-mode #:wasm-elem-offset #:wasm-elem-table #:wasm-functype-key
                #:wasm-functype-params #:wasm-functype-results #:wasm-import-kind
                #:wasm-module-codes #:wasm-module-datas #:wasm-module-elems
                #:wasm-module-func-types #:wasm-module-globals #:wasm-module-imports
                #:wasm-module-memories #:wasm-module-start #:wasm-module-tables #:wasm-module-types)
  (:export #:+wasm-memory-limit+ #:js-to-wasm-value #:make-wasm-func #:wasm-func-index
           #:wasm-func-js #:wasm-func-p #:wasm-func-type #:wasm-instance-funcs
           #:wasm-instance-globals #:wasm-instance-memories #:wasm-instance-module
           #:wasm-instance-tables #:wasm-instantiate-module #:wasm-invoke #:wasm-memory-grow
           #:wasm-memory-new-buffer #:wasm-memory-pages #:wasm-table-grow #:wasm-to-js-value)
  ;; Forward declarations: this file calls these first; their definitions are in builtins-wasm.lisp
  ;; (which import them from here).
  (:export #:make-wasm-global-object #:make-wasm-memory-object #:make-wasm-table-object
           #:wasm-exported-function))
(in-package :clairn/js/wasm-exec)

(defstruct wasm-func
  type                                  ; WASM-FUNCTYPE
  instance                              ; the WASM-INSTANCE (NIL for a host function)
  code                                  ; WASM-CODE, or NIL for a host function
  host                                  ; the JavaScript function of a host function
  (index 0)                             ; its index where it was made (the name of its JS function)
  (js nil))                             ; the Exported Function, once made

(defstruct wasm-instance
  module
  (types #())
  (funcs #())                           ; WASM-FUNCs
  (tables #())                          ; JS-WASM-TABLEs
  (memories #())                        ; JS-WASM-MEMORYs
  (globals #())                         ; JS-WASM-GLOBALs
  (elems #())                           ; the element segments: simple vectors of references
  (datas #()))                          ; the data segments: octet vectors

(defconstant +wasm-max-frames+ 40000 "The depth of the calls between WebAssembly functions.")
(defconstant +wasm-memory-limit+ 16384
  "The most pages a memory may have here (1 GiB): beyond, memory.grow fails.")

;;; ---- traps

(defun wasm-trap (message)
  (js-throw (make-error-object (intrinsic :wasm-runtime-error-prototype) message)))

;;; ---- integers

(declaim (inline wasm-i32 wasm-i64 wasm-u32 wasm-u64))
(defun wasm-i32 (x)
  "X modulo 2^32, signed."
  (let ((u (logand x #xFFFFFFFF)))
    (if (logbitp 31 u) (- u #x100000000) u)))
(defun wasm-i64 (x)
  (let ((u (logand x #xFFFFFFFFFFFFFFFF)))
    (if (logbitp 63 u) (- u #x10000000000000000) u)))
(defun wasm-u32 (x) (logand x #xFFFFFFFF))
(defun wasm-u64 (x) (logand x #xFFFFFFFFFFFFFFFF))

(defun wasm-sign-extend (x bits)
  (let ((u (ldb (byte bits 0) x)))
    (if (logbitp (1- bits) u) (- u (ash 1 bits)) u)))

(defun wasm-ctz (x bits)
  (let ((u (ldb (byte bits 0) x)))
    (if (= u 0) bits (1- (integer-length (logand u (- u)))))))

(defun wasm-rotl (x k bits)
  (let* ((u (ldb (byte bits 0) x))
         (k (mod k bits))
         (r (ldb (byte bits 0) (logior (ash u k) (ash u (- k bits))))))
    (if (logbitp (1- bits) r) (- r (ash 1 bits)) r)))

(defun wasm-div-s (a b bits)
  (when (eql b 0) (wasm-trap "divide by zero"))
  (when (and (eql b -1) (= a (- (ash 1 (1- bits)))))
    (wasm-trap "divide result unrepresentable"))
  (values (truncate a b)))

(defun wasm-div-u (a b bits)
  (when (eql b 0) (wasm-trap "divide by zero"))
  (let ((q (truncate (ldb (byte bits 0) a) (ldb (byte bits 0) b))))
    (if (logbitp (1- bits) q) (- q (ash 1 bits)) q)))

(defun wasm-rem-s (a b)
  (when (eql b 0) (wasm-trap "remainder by zero"))
  (rem a b))

(defun wasm-rem-u (a b bits)
  (when (eql b 0) (wasm-trap "remainder by zero"))
  (let ((r (rem (ldb (byte bits 0) a) (ldb (byte bits 0) b))))
    (if (logbitp (1- bits) r) (- r (ash 1 bits)) r)))

;;; ---- floats (doubles)

(defun wasm-sign-bit-p (x)
  (logbitp 31 (nth-value 0 (double-bits x))))

(defun wasm-with-sign (x negative)
  (multiple-value-bind (hi lo) (double-bits x)
    (make-double-from-bits (if negative (logior hi #x80000000) (logand hi #x7FFFFFFF)) lo)))

(defun wasm-fneg (x) (wasm-with-sign x (not (wasm-sign-bit-p x))))
(defun wasm-fabs (x) (wasm-with-sign x nil))
(defun wasm-fcopysign (a b) (wasm-with-sign a (wasm-sign-bit-p b)))

(defun wasm-fmin (a b)
  (cond ((nan-p a) a)
        ((nan-p b) b)
        ((and (zerop a) (zerop b)) (if (or (wasm-sign-bit-p a) (wasm-sign-bit-p b)) -0d0 0d0))
        ((< a b) a)
        (t b)))

(defun wasm-fmax (a b)
  (cond ((nan-p a) a)
        ((nan-p b) b)
        ((and (zerop a) (zerop b)) (if (and (wasm-sign-bit-p a) (wasm-sign-bit-p b)) -0d0 0d0))
        ((> a b) a)
        (t b)))

(defun wasm-fsqrt (x)
  (cond ((nan-p x) x)
        ((< x 0d0) +nan+)
        ((or (zerop x) (infinite-p x)) x)
        (t (sqrt x))))

(defun wasm-fint (x kind)
  "ceil, floor, trunc or nearest of the double X."
  (if (or (not (finite-p x)) (zerop x) (>= (abs x) 4503599627370496d0))
      x
      (let ((n (ecase kind
                 (:ceil (ceiling x))
                 (:floor (floor x))
                 (:trunc (truncate x))
                 (:nearest (round x)))))
        (if (zerop n)
            (if (minusp x) -0d0 0d0)
            (float n 1d0)))))

(defmacro wasm-fcmp (test a b)
  `(let ((a ,a) (b ,b))
     (if (or (nan-p a) (nan-p b)) 0 (if (,test a b) 1 0))))

(defun wasm-trunc (x lo hi saturate)
  "The integer part of the double X, in [LO, HI]: a trap or the nearest bound (SATURATE) beyond."
  (cond ((nan-p x) (if saturate 0 (wasm-trap "float unrepresentable in integer range")))
        ((infinite-p x)
         (if saturate (if (plusp x) hi lo) (wasm-trap "float unrepresentable in integer range")))
        (t (let ((n (truncate x)))
             (cond ((< n lo) (if saturate lo (wasm-trap "float unrepresentable in integer range")))
                   ((> n hi) (if saturate hi (wasm-trap "float unrepresentable in integer range")))
                   (t n))))))

(defun wasm-integer-to-f32 (n)
  "The single nearest to the integer N, as a double."
  (if (< (abs n) 16777216)
      (float n 1d0)
      (let* ((m (abs n))
             (len (integer-length m))
             (drop (- len 24))
             (q (ash m (- drop)))
             (r (- m (ash q drop)))
             (half (ash 1 (1- drop)))
             (q (if (or (> r half) (and (= r half) (oddp q))) (1+ q) q))
             (d (integer-to-double (ash q drop))))
        (if (minusp n) (- d) d))))

(defun wasm-integer-to-f64 (n)
  (if (typep n 'fixnum) (float n 1d0) (integer-to-double n)))

(defun wasm-f64-bits (x)
  (multiple-value-bind (hi lo) (double-bits x)
    (wasm-i64 (logior (ash hi 32) lo))))

(defun wasm-bits-f64 (n)
  (let ((u (wasm-u64 n)))
    (make-double-from-bits (ldb (byte 32 32) u) (ldb (byte 32 0) u))))

;;; ---- memories

(defun wasm-memory-new-buffer (pages)
  (let ((buffer (make-array-buffer-object (intrinsic :arraybuffer-prototype)
                                          (make-byte-block (* pages +wasm-page-size+)))))
    (setf (arraybuffer-detach-key buffer) :wasm-memory)
    buffer))

(defun wasm-memory-pages (memory)
  (floor (buffer-length (wasm-memory-buffer memory)) +wasm-page-size+))

(defun wasm-memory-grow (memory delta)
  "Grow the JS-WASM-MEMORY by DELTA pages: the old number of pages, or NIL
when it cannot.  The old buffer is detached."
  (let* ((old (wasm-memory-buffer memory))
         (old-pages (floor (buffer-length old) +wasm-page-size+))
         (new-pages (+ old-pages delta)))
    (if (or (> new-pages (or (wasm-memory-maximum memory) +wasm-max-pages+))
            (> new-pages +wasm-memory-limit+))
        nil
        (let ((new (wasm-memory-new-buffer new-pages)))
          (replace (the ta-bytes (arraybuffer-data new)) (the ta-bytes (arraybuffer-data old)))
          (detach-array-buffer old :wasm-memory)
          (setf (wasm-memory-buffer memory) new)
          old-pages))))

;;; ---- tables

(defun wasm-table-grow (table delta init)
  "The old size of the JS-WASM-TABLE, or NIL when it cannot grow by DELTA."
  (let* ((old (wasm-table-entries table))
         (n (length old))
         (new-size (+ n delta)))
    (if (> new-size (min (or (wasm-table-maximum table) +wasm-max-table-size+)
                         +wasm-max-table-size+))
        nil
        (let ((new (make-array new-size :initial-element init)))
          (replace new old)
          (setf (wasm-table-entries table) new)
          n))))

;;; ---- values between JavaScript and WebAssembly

(defun js-to-wasm-value (type value)
  "ToWebAssemblyValue."
  (ecase type
    (:i32 (to-int32 value))
    (:i64 (wasm-i64 (js-bigint-value (to-bigint value))))
    (:f32 (js-fround (to-double value)))
    (:f64 (to-double value))
    (:funcref
     (cond ((eq value :null) :null)
           ((and (js-native-p value) (wasm-func-p (native-data value))) (native-data value))
           (t (throw-type-error "type incompatibility when transforming from/to JS"))))
    (:externref value)))

(defun wasm-to-js-value (type value)
  "ToJSValue."
  (ecase type
    (:i32 (norm-int value))
    (:i64 (make-js-bigint value))
    ((:f32 :f64) (norm-number value))
    (:funcref (if (eq value :null) :null (wasm-exported-function value)))
    (:externref value)))

(defun wasm-call-host (func args)
  "Call the host function FUNC with ARGS (values of WebAssembly): the list of its results."
  (let* ((type (wasm-func-type func))
         (params (wasm-functype-params type))
         (results (wasm-functype-results type))
         (vector (make-array (length args))))
    (loop for a in args
          for i from 0
          do (setf (svref vector i) (wasm-to-js-value (svref params i) a)))
    (let ((ret (apply-vector (wasm-func-host func) :undefined vector)))
      (case (length results)
        (0 '())
        (1 (list (js-to-wasm-value (svref results 0) ret)))
        (t (unless (js-object-p ret)
             (throw-type-error "multi-return value must be iterable"))
           (let ((values (iterable-to-list ret)))
             (unless (= (length values) (length results))
               (throw-type-error "multi-return length mismatch"))
             (loop for v in values
                   for type across results
                   collect (js-to-wasm-value type v))))))))

(defun wasm-invoke (func args)
  "Call the WASM-FUNC FUNC with the list ARGS: the list of its results."
  (if (wasm-func-code func)
      (wasm-run func args)
      (wasm-call-host func args)))

;;; ---- the interpreter

(defun wasm-grow-vector (vector need)
  (let ((new (make-array (max need (* 2 (length vector))) :initial-element 0)))
    (replace new vector)
    new))

(defun wasm-run (func args)
  (let ((stack (make-array 256 :initial-element 0))
        (frames (make-array 64 :initial-element 0))
        (sp 0) (fp 0) (pc 0) (fsp 0)
        (inst (wasm-func-instance func))
        (mem nil)
        (code #()))
    (declare (simple-vector stack frames code) (fixnum sp fp pc fsp))
    (macrolet ((vpush (x) `(let ((v ,x)) (setf (svref stack sp) v) (incf sp)))
               (vpop () `(svref stack (decf sp)))
               (vtop () `(svref stack (1- sp)))
               (imm () `(prog1 (svref code pc) (incf pc)))
               (unop (form) `(let ((a (vtop))) (setf (vtop) ,form)))
               (binop (form) `(let ((b (vpop)) (a (vtop))) (setf (vtop) ,form)))
               (bool (form) `(if ,form 1 0))
               (refresh-memory ()
                 `(let ((m (wasm-instance-memories inst)))
                    (setf mem (if (> (length m) 0) (svref m 0) nil))))
               (data () `(the ta-bytes (arraybuffer-data (wasm-memory-buffer mem))))
               (enter (c)
                 ;; the arguments are on the stack
                 `(let ((c ,c))
                    (setf fp (- sp (the fixnum (wasm-code-nparams c))))
                    (let ((need (+ fp (the fixnum (wasm-code-nlocals c))
                                   (the fixnum (wasm-code-max-height c)) 1)))
                      (when (> need (length stack)) (setf stack (wasm-grow-vector stack need))))
                    (let ((inits (wasm-code-local-inits c)))
                      (declare (simple-vector inits))
                      (dotimes (i (length inits)) (vpush (svref inits i))))
                    (setf code (wasm-code-code c) pc 0)))
               (do-call (f)
                 `(let* ((f ,f)
                         (c (wasm-func-code f)))
                    (if (null c)
                        (let* ((n (length (wasm-functype-params (wasm-func-type f))))
                               (args (loop for i from (- sp n) below sp collect (svref stack i))))
                          (decf sp n)
                          (dolist (v (wasm-call-host f args))
                            (when (>= sp (length stack)) (setf stack (wasm-grow-vector stack (1+ sp))))
                            (vpush v)))
                        (progn
                          (when (>= fsp (* 4 +wasm-max-frames+))
                            (throw-range-error "Maximum call stack size exceeded"))
                          (when (> (+ fsp 4) (length frames))
                            (setf frames (wasm-grow-vector frames (+ fsp 4))))
                          (setf (svref frames fsp) code
                                (svref frames (+ fsp 1)) pc
                                (svref frames (+ fsp 2)) fp
                                (svref frames (+ fsp 3)) inst)
                          (incf fsp 4)
                          (unless (eq inst (wasm-func-instance f))
                            (setf inst (wasm-func-instance f))
                            (refresh-memory))
                          (enter c)
                          (count-step)))))
               (branch (p)
                 `(let* ((p ,p)
                         (target (svref code p))
                         (arity (svref code (+ p 1)))
                         (dest (+ fp (the fixnum (svref code (+ p 2))))))
                    (declare (fixnum p target arity dest))
                    (unless (= dest (- sp arity))
                      (replace stack stack :start1 dest :start2 (- sp arity) :end2 sp))
                    (setf sp (+ dest arity))
                    (when (< target pc) (count-step))
                    (setf pc target)))
               (address (size)
                 ;; the effective address of an access of SIZE bytes, checked
                 `(let ((ea (+ (wasm-u32 (vpop)) (imm))))
                    (when (> (+ ea ,size) (length (data)))
                      (wasm-trap "memory access out of bounds"))
                    ea))
               (load-u (size)
                 `(let ((ea (address ,size))
                        (d (data)))
                    (logior ,@(loop for k below size
                                    collect `(ash (aref d (+ ea ,k)) ,(* 8 k))))))
               (store (size value)
                 `(let ((v ,value)
                        (ea (address ,size))
                        (d (data)))
                    ,@(loop for k below size
                            collect `(setf (aref d (+ ea ,k)) (ldb (byte 8 ,(* 8 k)) v)))))
               (f32op (form) `(js-fround ,form))
               (table (index) `(the js-wasm-table (svref (wasm-instance-tables inst) ,index)))
               (bounds (start n length message)
                 `(when (> (+ ,start ,n) ,length) (wasm-trap ,message))))
      (refresh-memory)
      (when (> (length args) (length stack))
        (setf stack (wasm-grow-vector stack (length args))))
      (dolist (a args) (vpush a))
      (enter (wasm-func-code func))
      (loop
        (let ((op (svref code pc)))
          (declare (fixnum op))
          (incf pc)
          (case op
            (#x00 (wasm-trap "unreachable"))
            (#x04 (if (eql (vpop) 0) (setf pc (svref code pc)) (incf pc)))
            (#x05 (setf pc (svref code pc)))
            (#x0C (branch pc))
            (#x0D (if (eql (vpop) 0) (incf pc 3) (branch pc)))
            (#x0E (let* ((n (svref code pc))
                         (i (wasm-u32 (vpop)))
                         (k (if (< i n) i n)))
                    (branch (+ pc 1 (* 3 k)))))
            (#x0F (let ((arity (svref code pc)))
                    (declare (fixnum arity))
                    (unless (= fp (- sp arity))
                      (replace stack stack :start1 fp :start2 (- sp arity) :end2 sp))
                    (setf sp (+ fp arity))
                    (when (= fsp 0)
                      (return (loop for i from 0 below sp collect (svref stack i))))
                    (decf fsp 4)
                    (setf code (svref frames fsp)
                          pc (svref frames (+ fsp 1))
                          fp (svref frames (+ fsp 2)))
                    (let ((caller (svref frames (+ fsp 3))))
                      (unless (eq caller inst)
                        (setf inst caller)
                        (refresh-memory)))))
            (#x10 (do-call (svref (wasm-instance-funcs inst) (imm))))
            (#x11 (let ((type (svref (wasm-instance-types inst) (imm)))
                        (elements (wasm-table-entries (table (imm))))
                        (i (wasm-u32 (vpop))))
                    (declare (simple-vector elements))
                    (when (>= i (length elements)) (wasm-trap "table index is out of bounds"))
                    (let ((f (svref elements i)))
                      (when (or (eq f :null)
                                (not (eq (wasm-functype-key (wasm-func-type f)) (wasm-functype-key type))))
                        (wasm-trap "null function or function signature mismatch"))
                      (do-call f))))
            (#x1A (decf sp))
            (#x1B (let ((c (vpop)) (b (vpop)))
                    (when (eql c 0) (setf (vtop) b))))
            (#x20 (vpush (svref stack (+ fp (the fixnum (imm))))))
            (#x21 (setf (svref stack (+ fp (the fixnum (imm)))) (vpop)))
            (#x22 (setf (svref stack (+ fp (the fixnum (imm)))) (vtop)))
            (#x23 (vpush (wasm-global-value (svref (wasm-instance-globals inst) (imm)))))
            (#x24 (setf (wasm-global-value (svref (wasm-instance-globals inst) (imm))) (vpop)))
            (#x25 (let ((elements (wasm-table-entries (table (imm))))
                        (i (wasm-u32 (vtop))))
                    (declare (simple-vector elements))
                    (when (>= i (length elements)) (wasm-trap "table index is out of bounds"))
                    (setf (vtop) (svref elements i))))
            (#x26 (let ((elements (wasm-table-entries (table (imm))))
                        (v (vpop))
                        (i (wasm-u32 (vpop))))
                    (declare (simple-vector elements))
                    (when (>= i (length elements)) (wasm-trap "table index is out of bounds"))
                    (setf (svref elements i) v)))
            ;; loads
            (#x28 (vpush (wasm-i32 (load-u 4))))
            (#x29 (vpush (wasm-i64 (load-u 8))))
            (#x2A (vpush (float32-bits-to-double (load-u 4))))
            (#x2B (vpush (wasm-bits-f64 (load-u 8))))
            (#x2C (vpush (wasm-sign-extend (load-u 1) 8)))
            (#x2D (vpush (load-u 1)))
            (#x2E (vpush (wasm-sign-extend (load-u 2) 16)))
            (#x2F (vpush (load-u 2)))
            (#x30 (vpush (wasm-sign-extend (load-u 1) 8)))
            (#x31 (vpush (load-u 1)))
            (#x32 (vpush (wasm-sign-extend (load-u 2) 16)))
            (#x33 (vpush (load-u 2)))
            (#x34 (vpush (wasm-sign-extend (load-u 4) 32)))
            (#x35 (vpush (load-u 4)))
            ;; stores
            (#x36 (store 4 (vpop)))
            (#x37 (store 8 (vpop)))
            (#x38 (store 4 (double-to-float32-bits (vpop))))
            (#x39 (store 8 (wasm-f64-bits (vpop))))
            ((#x3A #x3C) (store 1 (vpop)))
            ((#x3B #x3D) (store 2 (vpop)))
            (#x3E (store 4 (vpop)))
            (#x3F (vpush (wasm-memory-pages mem)))
            (#x40 (let ((old (wasm-memory-grow mem (wasm-u32 (vtop)))))
                    (setf (vtop) (or old -1))))
            ((#x41 #x42 #x43 #x44) (vpush (imm)))
            ;; i32 comparisons
            (#x45 (unop (bool (eql a 0))))
            (#x46 (binop (bool (= a b))))
            (#x47 (binop (bool (/= a b))))
            (#x48 (binop (bool (< a b))))
            (#x49 (binop (bool (< (wasm-u32 a) (wasm-u32 b)))))
            (#x4A (binop (bool (> a b))))
            (#x4B (binop (bool (> (wasm-u32 a) (wasm-u32 b)))))
            (#x4C (binop (bool (<= a b))))
            (#x4D (binop (bool (<= (wasm-u32 a) (wasm-u32 b)))))
            (#x4E (binop (bool (>= a b))))
            (#x4F (binop (bool (>= (wasm-u32 a) (wasm-u32 b)))))
            ;; i64 comparisons
            (#x50 (unop (bool (eql a 0))))
            (#x51 (binop (bool (= a b))))
            (#x52 (binop (bool (/= a b))))
            (#x53 (binop (bool (< a b))))
            (#x54 (binop (bool (< (wasm-u64 a) (wasm-u64 b)))))
            (#x55 (binop (bool (> a b))))
            (#x56 (binop (bool (> (wasm-u64 a) (wasm-u64 b)))))
            (#x57 (binop (bool (<= a b))))
            (#x58 (binop (bool (<= (wasm-u64 a) (wasm-u64 b)))))
            (#x59 (binop (bool (>= a b))))
            (#x5A (binop (bool (>= (wasm-u64 a) (wasm-u64 b)))))
            ;; float comparisons
            ((#x5B #x61) (binop (wasm-fcmp = a b)))
            ((#x5C #x62) (binop (if (or (nan-p a) (nan-p b)) 1 (bool (/= a b)))))
            ((#x5D #x63) (binop (wasm-fcmp < a b)))
            ((#x5E #x64) (binop (wasm-fcmp > a b)))
            ((#x5F #x65) (binop (wasm-fcmp <= a b)))
            ((#x60 #x66) (binop (wasm-fcmp >= a b)))
            ;; i32 arithmetic
            (#x67 (unop (- 32 (integer-length (wasm-u32 a)))))
            (#x68 (unop (wasm-ctz a 32)))
            (#x69 (unop (logcount (wasm-u32 a))))
            (#x6A (binop (wasm-i32 (+ a b))))
            (#x6B (binop (wasm-i32 (- a b))))
            (#x6C (binop (wasm-i32 (* a b))))
            (#x6D (binop (wasm-div-s a b 32)))
            (#x6E (binop (wasm-div-u a b 32)))
            (#x6F (binop (wasm-rem-s a b)))
            (#x70 (binop (wasm-rem-u a b 32)))
            ((#x71 #x83) (binop (logand a b)))
            ((#x72 #x84) (binop (logior a b)))
            ((#x73 #x85) (binop (logxor a b)))
            (#x74 (binop (wasm-i32 (ash a (logand b 31)))))
            (#x75 (binop (ash a (- (logand b 31)))))
            (#x76 (binop (wasm-i32 (ash (wasm-u32 a) (- (logand b 31))))))
            (#x77 (binop (wasm-rotl a (logand b 31) 32)))
            (#x78 (binop (wasm-rotl a (- 32 (logand b 31)) 32)))
            ;; i64 arithmetic
            (#x79 (unop (- 64 (integer-length (wasm-u64 a)))))
            (#x7A (unop (wasm-ctz a 64)))
            (#x7B (unop (logcount (wasm-u64 a))))
            (#x7C (binop (wasm-i64 (+ a b))))
            (#x7D (binop (wasm-i64 (- a b))))
            (#x7E (binop (wasm-i64 (* a b))))
            (#x7F (binop (wasm-div-s a b 64)))
            (#x80 (binop (wasm-div-u a b 64)))
            (#x81 (binop (wasm-rem-s a b)))
            (#x82 (binop (wasm-rem-u a b 64)))
            (#x86 (binop (wasm-i64 (ash a (logand b 63)))))
            (#x87 (binop (ash a (- (logand b 63)))))
            (#x88 (binop (wasm-i64 (ash (wasm-u64 a) (- (logand b 63))))))
            (#x89 (binop (wasm-rotl a (logand b 63) 64)))
            (#x8A (binop (wasm-rotl a (- 64 (logand b 63)) 64)))
            ;; float arithmetic
            ((#x8B #x99) (unop (wasm-fabs a)))
            ((#x8C #x9A) (unop (wasm-fneg a)))
            ((#x8D #x9B) (unop (wasm-fint a :ceil)))
            ((#x8E #x9C) (unop (wasm-fint a :floor)))
            ((#x8F #x9D) (unop (wasm-fint a :trunc)))
            ((#x90 #x9E) (unop (wasm-fint a :nearest)))
            (#x91 (unop (f32op (wasm-fsqrt a))))
            (#x92 (binop (f32op (f64+ a b))))
            (#x93 (binop (f32op (f64- a b))))
            (#x94 (binop (f32op (f64* a b))))
            (#x95 (binop (f32op (f64/ a b))))
            ((#x96 #xA4) (binop (wasm-fmin a b)))
            ((#x97 #xA5) (binop (wasm-fmax a b)))
            ((#x98 #xA6) (binop (wasm-fcopysign a b)))
            (#x9F (unop (wasm-fsqrt a)))
            (#xA0 (binop (f64+ a b)))
            (#xA1 (binop (f64- a b)))
            (#xA2 (binop (f64* a b)))
            (#xA3 (binop (f64/ a b)))
            ;; conversions
            (#xA7 (unop (wasm-i32 a)))
            ((#xA8 #xAA) (unop (wasm-trunc a -2147483648 2147483647 nil)))
            ((#xA9 #xAB) (unop (wasm-i32 (wasm-trunc a 0 4294967295 nil))))
            (#xAC nil)
            (#xAD (unop (wasm-u32 a)))
            ((#xAE #xB0) (unop (wasm-trunc a -9223372036854775808 9223372036854775807 nil)))
            ((#xAF #xB1) (unop (wasm-i64 (wasm-trunc a 0 18446744073709551615 nil))))
            ((#xB2 #xB4) (unop (wasm-integer-to-f32 a)))
            (#xB3 (unop (wasm-integer-to-f32 (wasm-u32 a))))
            (#xB5 (unop (wasm-integer-to-f32 (wasm-u64 a))))
            (#xB6 (unop (js-fround a)))
            ((#xB7 #xB9) (unop (wasm-integer-to-f64 a)))
            (#xB8 (unop (wasm-integer-to-f64 (wasm-u32 a))))
            (#xBA (unop (wasm-integer-to-f64 (wasm-u64 a))))
            (#xBB nil)
            (#xBC (unop (wasm-i32 (double-to-float32-bits a))))
            (#xBD (unop (wasm-f64-bits a)))
            (#xBE (unop (float32-bits-to-double (wasm-u32 a))))
            (#xBF (unop (wasm-bits-f64 a)))
            ((#xC0 #xC2) (unop (wasm-sign-extend a 8)))
            ((#xC1 #xC3) (unop (wasm-sign-extend a 16)))
            (#xC4 (unop (wasm-sign-extend a 32)))
            ;; references
            (#xD0 (vpush :null))
            (#xD1 (unop (bool (eq a :null))))
            (#xD2 (vpush (svref (wasm-instance-funcs inst) (imm))))
            ;; 0xFC: saturating truncation
            (#xE0 (unop (wasm-trunc a -2147483648 2147483647 t)))
            (#xE1 (unop (wasm-i32 (wasm-trunc a 0 4294967295 t))))
            (#xE2 (unop (wasm-trunc a -2147483648 2147483647 t)))
            (#xE3 (unop (wasm-i32 (wasm-trunc a 0 4294967295 t))))
            ((#xE4 #xE6) (unop (wasm-trunc a -9223372036854775808 9223372036854775807 t)))
            ((#xE5 #xE7) (unop (wasm-i64 (wasm-trunc a 0 18446744073709551615 t))))
            ;; bulk memory
            (#xE8 (let ((segment (svref (wasm-instance-datas inst) (imm)))
                        (n (wasm-u32 (vpop)))
                        (s (wasm-u32 (vpop)))
                        (d (wasm-u32 (vpop)))
                        (data (data)))
                    (bounds s n (length segment) "memory access out of bounds")
                    (bounds d n (length data) "memory access out of bounds")
                    (replace data segment :start1 d :start2 s :end2 (+ s n))))
            (#xE9 (setf (svref (wasm-instance-datas inst) (imm)) *no-bytes*))
            (#xEA (let ((n (wasm-u32 (vpop)))
                        (s (wasm-u32 (vpop)))
                        (d (wasm-u32 (vpop)))
                        (data (data)))
                    (bounds s n (length data) "memory access out of bounds")
                    (bounds d n (length data) "memory access out of bounds")
                    (replace data data :start1 d :start2 s :end2 (+ s n))))
            (#xEB (let ((n (wasm-u32 (vpop)))
                        (v (logand (vpop) #xFF))
                        (d (wasm-u32 (vpop)))
                        (data (data)))
                    (bounds d n (length data) "memory access out of bounds")
                    (fill data v :start d :end (+ d n))))
            (#xEC (let ((segment (svref (wasm-instance-elems inst) (imm)))
                        (tbl (table (imm)))
                        (n (wasm-u32 (vpop)))
                        (s (wasm-u32 (vpop)))
                        (d (wasm-u32 (vpop))))
                    (declare (simple-vector segment))
                    (bounds s n (length segment) "table index is out of bounds")
                    (bounds d n (length (wasm-table-entries tbl)) "table index is out of bounds")
                    (replace (wasm-table-entries tbl) segment :start1 d :start2 s :end2 (+ s n))))
            (#xED (setf (svref (wasm-instance-elems inst) (imm)) #()))
            (#xEE (let ((dst (wasm-table-entries (table (imm))))
                        (src (wasm-table-entries (table (imm))))
                        (n (wasm-u32 (vpop)))
                        (s (wasm-u32 (vpop)))
                        (d (wasm-u32 (vpop))))
                    (declare (simple-vector dst src))
                    (bounds s n (length src) "table index is out of bounds")
                    (bounds d n (length dst) "table index is out of bounds")
                    (replace dst src :start1 d :start2 s :end2 (+ s n))))
            (#xEF (let ((tbl (table (imm)))
                        (n (wasm-u32 (vpop)))
                        (init (vtop)))
                    (setf (vtop) (or (wasm-table-grow tbl n init) -1))))
            (#xF0 (vpush (length (wasm-table-entries (table (imm))))))
            (#xF1 (let ((elements (wasm-table-entries (table (imm))))
                        (n (wasm-u32 (vpop)))
                        (v (vpop))
                        (i (wasm-u32 (vpop))))
                    (declare (simple-vector elements))
                    (bounds i n (length elements) "table index is out of bounds")
                    (fill elements v :start i :end (+ i n))))
            (t (error "wasm: unknown internal opcode ~X" op))))))))

;;; ---- instantiation

(defun wasm-eval-const (expr inst)
  (let ((stack '()))
    (dolist (op expr (car stack))
      (case (car op)
        ((#x41 #x42 #x43 #x44) (push (cdr op) stack))
        (#x23 (push (wasm-global-value (svref (wasm-instance-globals inst) (cdr op))) stack))
        (#xD0 (push :null stack))
        (#xD2 (push (svref (wasm-instance-funcs inst) (cdr op)) stack))
        (t (let ((b (pop stack)) (a (pop stack)))
             (push (ecase (car op)
                     (#x6A (wasm-i32 (+ a b))) (#x6B (wasm-i32 (- a b))) (#x6C (wasm-i32 (* a b)))
                     (#x7C (wasm-i64 (+ a b))) (#x7D (wasm-i64 (- a b))) (#x7E (wasm-i64 (* a b))))
                   stack)))))))

(defun wasm-instantiate-module (module externs)
  "Instantiate the WASM-MODULE with EXTERNS, a vector of the resolved imports
 (a WASM-FUNC, JS-WASM-TABLE, JS-WASM-MEMORY or JS-WASM-GLOBAL each), and
run its start function: the WASM-INSTANCE.  Traps (a RuntimeError) when a
segment is out of bounds."
  (let* ((imports (wasm-module-imports module))
         (inst (make-wasm-instance :module module :types (wasm-module-types module)))
         (func-types (wasm-module-func-types module))
         (funcs (make-array (length func-types)))
         (tables (make-array (length (wasm-module-tables module))))
         (memories (make-array (length (wasm-module-memories module))))
         (globals (make-array (length (wasm-module-globals module))))
         (nf 0) (nt 0) (nm 0) (ng 0))
    (setf (wasm-instance-funcs inst) funcs
          (wasm-instance-tables inst) tables
          (wasm-instance-memories inst) memories
          (wasm-instance-globals inst) globals)
    (loop for import across imports
          for extern across externs
          do (ecase (wasm-import-kind import)
               (:function (setf (svref funcs nf) extern) (incf nf))
               (:table (setf (svref tables nt) extern) (incf nt))
               (:memory (setf (svref memories nm) extern) (incf nm))
               (:global (setf (svref globals ng) extern) (incf ng))))
    (loop for c across (wasm-module-codes module)
          do (setf (svref funcs nf)
                   (make-wasm-func :type (wasm-code-type c) :instance inst :code c :index nf))
             (incf nf))
    (loop for i from ng below (length globals)
          do (destructuring-bind (type mutable init) (aref (wasm-module-globals module) i)
               (setf (svref globals i)
                     (make-wasm-global-object type mutable (wasm-eval-const init inst)))))
    (loop for i from nt below (length tables)
          do (destructuring-bind (type min max) (aref (wasm-module-tables module) i)
               (setf (svref tables i) (make-wasm-table-object type min max :null))))
    (loop for i from nm below (length memories)
          do (let ((limits (aref (wasm-module-memories module) i)))
               (setf (svref memories i) (make-wasm-memory-object (car limits) (cdr limits)))))
    (setf (wasm-instance-elems inst)
          (map 'simple-vector
               (lambda (elem)
                 (if (eq (wasm-elem-mode elem) :passive)
                     (map 'simple-vector (lambda (e) (wasm-eval-const e inst)) (wasm-elem-inits elem))
                     #()))
               (wasm-module-elems module))
          (wasm-instance-datas inst)
          (map 'simple-vector
               (lambda (data)
                 (if (eq (wasm-data-mode data) :passive) (wasm-data-bytes data) *no-bytes*))
               (wasm-module-datas module)))
    ;; the active segments, in order (what is written before a segment out
    ;; of bounds stays)
    (loop for elem across (wasm-module-elems module)
          when (eq (wasm-elem-mode elem) :active)
            do (let ((offset (wasm-u32 (wasm-eval-const (wasm-elem-offset elem) inst)))
                     (inits (wasm-elem-inits elem))
                     (elements (wasm-table-entries (svref tables (wasm-elem-table elem)))))
                 (when (> (+ offset (length inits)) (length elements))
                   (wasm-trap "table index is out of bounds"))
                 (loop for e across inits
                       for i from offset
                       do (setf (svref elements i) (wasm-eval-const e inst)))))
    (loop for data across (wasm-module-datas module)
          when (eq (wasm-data-mode data) :active)
            do (let ((offset (wasm-u32 (wasm-eval-const (wasm-data-offset data) inst)))
                     (bytes (wasm-data-bytes data))
                     (memory (the ta-bytes (arraybuffer-data
                                            (wasm-memory-buffer (svref memories (wasm-data-memory data)))))))
                 (when (> (+ offset (length bytes)) (length memory))
                   (wasm-trap "data segment is out of bounds"))
                 (replace memory bytes :start1 offset)))
    (when (wasm-module-start module)
      (wasm-invoke (svref funcs (wasm-module-start module)) '()))
    inst))
