;;;; WebAssembly: the hot functions compiled by the Lisp.
;;;;
;;;; Where the Lisp has a compiler at run time (COMPILE-NATIVE: SBCL), a
;;;; function that wasm-compile.lisp has run many times is translated to a
;;;; lambda expression and compiled: the locals and the slots of the stack
;;;; of operands become variables (declared of their types: the validation
;;;; guarantees them), the blocks BLOCK, the loops TAGBODY.  Elsewhere
;;;; (clysm) COMPILE-NATIVE gives NIL and the closures stay.
;;;;
;;;; The compiled function takes the depth of its caller and its arguments,
;;;; and returns its results as multiple values; a call of WebAssembly is a
;;;; call of Lisp, of the compiled function of the callee when it has one
;;;; (WASM-FUNC-NATIVE), else through a frame of wasm-compile.lisp.  The
;;;; callee checks the depth (+WASM-MAX-DEPTH+) and counts a step, as each
;;;; branch back to a loop does.  A tail call is a call of Lisp in the tail
;;;; position (the compiler of SBCL makes it a jump); in a try_table it goes
;;;; first out of the handler, to the end of the function.
;;;;
;;;; As in wasm-compile.lisp, the stack of operands holds what each operand
;;;; is while translating: a constant, a variable, or an expression not
;;;; computed yet (a form), and the expressions are computed in their order:
;;;; before each statement, the ones under its operands are set to the
;;;; variables of their slots.
;;;;
;;;; A function with an instruction not translated here (SIMD) stays a
;;;; closure.

(defpackage :clairn/js/wasm-native
  (:use :cl :clairn/util)
  (:import-from :clairn/platform #:compile-native #:compile-native-later)
  (:import-from :clairn/js/float #:double-to-float32-bits #:f64* #:f64+ #:f64- #:f64/
                #:float32-bits-to-double #:js-fround #:nan-p)
  (:import-from :clairn/js/types #:%absent #:*realm* #:*vm* #:fn-realm #:vm-depth #:vm-max-depth
                #:arraybuffer-data #:fn-call #:js-function-p #:wasm-global-mutable #:wasm-global-type
                #:wasm-global-value #:wasm-memory-buffer #:wasm-table-entries)
  (:import-from :clairn/js/objects #:js-throw #:js-try)
  (:import-from :clairn/js/convert #:norm-int #:norm-number #:to-double #:to-int32)
  (:import-from :clairn/js/function #:apply-vector #:with-native-frame #:throw-stack-overflow)
  (:import-from :clairn/js/builtins-typedarray #:*no-bytes* #:ta-bytes)
  (:import-from :clairn/js/wasm-types #:float-box-type-p #:deftype-defaults #:deftype-fields #:deftype-final
                #:deftype-func-p #:deftype-p
                #:deftype-params #:deftype-results #:deftype-subtype-p)
  (:import-from :clairn/js/wasm-module #:wasm-code-code #:wasm-code-local-inits
                #:wasm-code-local-types #:wasm-code-nparams)
  (:import-from :clairn/js/wasm-exec #:*wasm-uncatchable* #:make-wasm-exception-object
                #:make-wasm-gc-array #:make-wasm-record #:make-float-box
                #:make-wasm-struct #:wasm-field #:wasm-struct-from-vector
                #:wasm-any-from-extern #:wasm-array-data #:wasm-bits-f64
                #:wasm-call-host #:wasm-ctz #:wasm-div-s #:wasm-div-u #:wasm-exception-of
                #:wasm-exception-payload #:wasm-exception-tag #:wasm-f64-bits #:wasm-fabs
                #:wasm-fcopysign #:wasm-fint #:wasm-fmax #:wasm-fmin #:wasm-fneg #:wasm-fsqrt
                #:js-to-wasm-value #:wasm-func-code #:wasm-func-host #:wasm-func-host-form #:wasm-func-instance #:wasm-func-native #:wasm-func-native-later #:wasm-func-p
                #:wasm-func-run #:wasm-func-type #:wasm-gc-array-data #:wasm-gc-p #:wasm-gc-type
                #:wasm-instance-datas #:wasm-instance-elems #:wasm-instance-funcs
                #:wasm-instance-globals #:wasm-instance-memories #:wasm-instance-tables
                #:wasm-instance-tags #:wasm-integer-to-f32 #:wasm-integer-to-f64
                #:wasm-memory-grow #:wasm-memory-pages #:wasm-pack #:wasm-packed-bits
                #:wasm-read-elements #:wasm-ref-test #:wasm-rem-s #:wasm-rem-u #:wasm-rethrow
                #:wasm-rotl #:wasm-stack-overflow #:wasm-storage-size
                #:wasm-table-grow #:wasm-tag-type #:wasm-to-js-value #:wasm-trap #:wasm-trunc #:wasm-u32 #:wasm-u64)
  (:import-from :clairn/js/wasm-compile #:+wasm-max-depth+ #:*wasm-depth* #:non-null #:run-call
                #:wasm-native-compile #:wasm-native-compile-later #:wasm-step #:wasm-table-func #:with-callee-frame))
(in-package :clairn/js/wasm-native)

;;; ---- what the compiled code uses

(defmacro w32 (x)
  "X modulo 2^32, signed."
  (let ((u (gensym "U")))
    `(let ((,u (logand ,x #xFFFFFFFF)))
       (declare (type (unsigned-byte 32) ,u))
       (- (logxor ,u #x80000000) #x80000000))))

(defmacro w64 (x)
  "X modulo 2^64, signed."
  (let ((u (gensym "U")))
    `(let ((,u (logand ,x #xFFFFFFFFFFFFFFFF)))
       (declare (type (unsigned-byte 64) ,u))
       (if (logbitp 63 ,u) (- ,u #x10000000000000000) ,u))))

(defmacro sign-extend (x bits)
  "The integer X sign-extended from its BITS (a constant) low bits: as
WASM-SIGN-EXTEND, open-coded."
  (let ((u (gensym "U")))
    `(let ((,u (ldb (byte ,bits 0) (the integer ,x))))
       (declare (type (unsigned-byte ,bits) ,u))
       (if (logbitp ,(1- bits) ,u) (- ,u ,(ash 1 bits)) ,u))))

(defmacro fcmp (op a b)
  "The comparison OP of the floats A and B: false with a NaN (but /=)."
  (let ((x (gensym "X")) (y (gensym "Y")))
    `(let ((,x ,a) (,y ,b))
       (declare (double-float ,x ,y))
       ,(if (eq op '/=)
            `(or (nan-p ,x) (nan-p ,y) (/= ,x ,y))
            `(and (not (nan-p ,x)) (not (nan-p ,y)) (,op ,x ,y))))))

(defmacro select3 (a b c)
  "A when C (a test) is true, else B: the three computed in their order."
  (let ((x (gensym "X")) (y (gensym "Y")))
    `(let ((,x ,a) (,y ,b)) (if ,c ,x ,y))))

(defmacro memory-bytes (mem)
  `(the ta-bytes (arraybuffer-data (wasm-memory-buffer ,mem))))

(defmacro mload (mem offset size addr)
  "The unsigned of SIZE octets at ADDR + OFFSET of the memory MEM, checked."
  (let ((d (gensym "D")) (ea (gensym "EA")))
    `(let* ((,d (memory-bytes ,mem))
            (,ea (+ (logand ,addr #xFFFFFFFF) ,offset)))
       (declare (type (unsigned-byte 34) ,ea))
       (when (> (+ ,ea ,size) (length ,d)) (wasm-trap "memory access out of bounds"))
       (locally (declare (optimize (safety 0)))
         (logior ,@(loop for k below size
                         collect (if (= k 0)
                                     `(aref ,d ,ea)
                                     `(ash (aref ,d (+ ,ea ,k)) ,(* 8 k)))))))))

(defmacro mstore (mem offset size addr value)
  "Store the SIZE octets of the integer VALUE at ADDR + OFFSET of the memory MEM, checked."
  (let ((d (gensym "D")) (ea (gensym "EA")) (v (gensym "V")) (a (gensym "A")))
    `(let* ((,a ,addr)
            (,v ,value)
            (,d (memory-bytes ,mem))
            (,ea (+ (logand ,a #xFFFFFFFF) ,offset)))
       (declare (type (unsigned-byte 34) ,ea) (integer ,v))
       (when (> (+ ,ea ,size) (length ,d)) (wasm-trap "memory access out of bounds"))
       (locally (declare (optimize (safety 0)))
         ,@(loop for k below size
                 collect `(setf (aref ,d (+ ,ea ,k)) (ldb (byte 8 ,(* 8 k)) ,v))))
       nil)))

(defmacro gc-data (form)
  `(the simple-vector (wasm-gc-array-data (non-null ,form))))

(defmacro array-get (r i)
  (let ((d (gensym "D")) (k (gensym "K")))
    `(let ((,d (gc-data ,r)) (,k (logand ,i #xFFFFFFFF)))
       (when (>= ,k (length ,d)) (wasm-trap "array element access out of bounds"))
       (svref ,d ,k))))

(defmacro array-set (r i v bits)
  (let ((d (gensym "D")) (k (gensym "K")) (x (gensym "X")))
    `(let ((,d (gc-data ,r)) (,k (logand ,i #xFFFFFFFF)) (,x ,v))
       (when (>= ,k (length ,d)) (wasm-trap "array element access out of bounds"))
       (setf (svref ,d ,k) ,(if bits `(ldb (byte ,bits 0) ,x) x))
       nil)))

(defmacro ref-test (form heap nullable)
  "Whether the reference FORM is of the type (ref NULLABLE HEAP) (HEAP and
NULLABLE constants)."
  ;; The target determines the family. A final type has no subtypes,
  ;; so its canonical identity suffices even for a failed cast.
  (let* ((v (gensym "V"))
         (test (cond ((deftype-p heap)
                      (let ((check (if (deftype-final heap) 'eq 'deftype-subtype-p)))
                        (if (deftype-func-p heap)
                            `(and (wasm-func-p ,v) (,check (wasm-func-type ,v) ',heap))
                            `(and (wasm-gc-p ,v) (,check (wasm-gc-type ,v) ',heap)))))
                     ((eq heap :i31) `(integerp ,v)))))
    (if test
        `(let ((,v ,form)) ,(if nullable `(or (eq ,v :null) ,test) test))
        `(wasm-ref-test ,form ',heap ,nullable))))

(defun call-slow (callee d &rest args)
  "Call the WASM-FUNC CALLEE, which has no compiled function, from the depth D
with ARGS: its results."
  (declare (dynamic-extent args) (fixnum d))
  (let ((nres (length (deftype-results (wasm-func-type callee)))))
    (if (wasm-func-code callee)
        (let* ((d (1+ d))
               (nf (with-callee-frame (nf callee d)
                     (loop for a in args for i from 3 do (setf (svref nf i) a)))))
          (when (> d +wasm-max-depth+) (wasm-stack-overflow))
          (wasm-step)
          (let ((rf (run-call callee nf)))
            (declare (simple-vector rf))
            (case nres
              (0 (values))
              (1 (svref rf 3))
              (t (values-list (loop for i from 3 below (+ 3 nres) collect (svref rf i)))))))
        (let ((rs (let ((*wasm-depth* d)) (wasm-call-host callee (copy-list args)))))
          (if (= nres 1) (first rs) (values-list rs))))))

(defun tail-slow (callee d &rest args)
  "A tail call of the WASM-FUNC CALLEE, which has no compiled function, from
the depth D: compiled now, or called with a frame (one more deep: an endless
loop of tail calls through a function that cannot be compiled ends with the
RangeError, not by filling the stack of the Lisp)."
  (declare (dynamic-extent args))
  (if (and (wasm-func-code callee) (wasm-native-compile callee))
      (apply (the function (wasm-func-native callee)) d args)
      (apply #'call-slow callee d args)))

(defmacro call-native (fn d tail &rest args)
  "Call the WASM-FUNC that the form FN gives (computed after ARGS) from the depth D."
  (let ((vars (loop repeat (length args) collect (gensym "A")))
        (f (gensym "F")) (nf (gensym "NF")))
    `(let* (,@(mapcar #'list vars args)
            (,f ,fn)
            (,nf (wasm-func-native ,f)))
       (if ,nf
           (funcall (the function ,nf) ,(if tail d `(1+ ,d)) ,@vars)
           (,(if tail 'tail-slow 'call-slow) ,f ,d ,@vars)))))

(defun call-js (host n a0 a1 a2 a3)
  "Call the JavaScript function HOST (of a host function) with the N first of
A0 to A3: its value."
  (declare (fixnum n))
  (let ((c (and (js-function-p host) (fn-call host))))
    (if c
        (funcall (the function c) host :undefined n a0 a1 a2 a3 nil)
        (apply-vector host :undefined (subseq (vector a0 a1 a2 a3) 0 n)))))

(defun to-js-form (type form)
  "The form of the JavaScript value of FORM, a value of WebAssembly of TYPE."
  (case type
    (:i32 `(norm-int ,form))
    ((:f32 :f64) `(norm-number ,form))
    (:externref form)
    (t `(wasm-to-js-value ',type ,form))))

(defun to-wasm-form (type form)
  (case type
    (:i32 `(to-int32 ,form))
    ((:f32 :f64)
     ;; Evaluate the JS call once, including any observable coercion.
     (let ((value (gensym "NUMBER")))
       `(let ((,value ,form))
          (let ((number (if (typep ,value 'double-float) ,value (to-double ,value))))
            ,(if (eq type :f32) '(js-fround number) 'number)))))
    (:externref form)
    (t `(js-to-wasm-value ',type ,form))))

(defun table-get (table i)
  (let ((elements (wasm-table-entries table))
        (i (wasm-u32 i)))
    (declare (simple-vector elements))
    (when (>= i (length elements)) (wasm-trap "table index is out of bounds"))
    (svref elements i)))

(defun table-set (table i v)
  (let ((elements (wasm-table-entries table))
        (i (wasm-u32 i)))
    (declare (simple-vector elements))
    (when (>= i (length elements)) (wasm-trap "table index is out of bounds"))
    (setf (svref elements i) v)
    nil))

(defun table-init (inst elem table d s n)
  (let ((segment (svref (wasm-instance-elems inst) elem))
        (entries (wasm-table-entries table))
        (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
    (declare (simple-vector segment entries))
    (when (> (+ s n) (length segment)) (wasm-trap "table index is out of bounds"))
    (when (> (+ d n) (length entries)) (wasm-trap "table index is out of bounds"))
    (replace entries segment :start1 d :start2 s :end2 (+ s n))
    nil))

(defun table-copy (dst src d s n)
  (let ((dst (wasm-table-entries dst))
        (src (wasm-table-entries src))
        (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
    (declare (simple-vector dst src))
    (when (> (+ s n) (length src)) (wasm-trap "table index is out of bounds"))
    (when (> (+ d n) (length dst)) (wasm-trap "table index is out of bounds"))
    (replace dst src :start1 d :start2 s :end2 (+ s n))
    nil))

(defun table-fill (table i v n)
  (let ((elements (wasm-table-entries table))
        (n (wasm-u32 n)) (i (wasm-u32 i)))
    (declare (simple-vector elements))
    (when (> (+ i n) (length elements)) (wasm-trap "table index is out of bounds"))
    (fill elements v :start i :end (+ i n))
    nil))

(defun memory-init (inst index mem d s n)
  (let ((segment (svref (wasm-instance-datas inst) index))
        (data (memory-bytes mem))
        (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
    (declare (type ta-bytes segment))
    (when (> (+ s n) (length segment)) (wasm-trap "memory access out of bounds"))
    (when (> (+ d n) (length data)) (wasm-trap "memory access out of bounds"))
    (replace data segment :start1 d :start2 s :end2 (+ s n))
    nil))

(defun memory-copy (mem d s n)
  (let ((data (memory-bytes mem))
        (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
    (when (> (+ s n) (length data)) (wasm-trap "memory access out of bounds"))
    (when (> (+ d n) (length data)) (wasm-trap "memory access out of bounds"))
    (replace data data :start1 d :start2 s :end2 (+ s n))
    nil))

(defun memory-fill (mem d v n)
  (let ((data (memory-bytes mem))
        (n (wasm-u32 n)) (v (logand v #xFF)) (d (wasm-u32 d)))
    (when (> (+ d n) (length data)) (wasm-trap "memory access out of bounds"))
    (fill data v :start d :end (+ d n))
    nil))

(defun array-bounds (start n length)
  (when (> (+ start n) length) (wasm-trap "array element access out of bounds")))

(defun array-new-data (inst type index s n)
  (let ((segment (svref (wasm-instance-datas inst) index))
        (storage (svref (deftype-fields type) 0))
        (n (wasm-u32 n)) (s (wasm-u32 s)))
    (when (> (+ s (* n (wasm-storage-size storage))) (length segment))
      (wasm-trap "data segment out of bounds"))
    (wasm-array-data n 0)
    (make-wasm-gc-array type (wasm-read-elements segment s n storage))))

(defun array-new-elem (inst type index s n)
  (let ((segment (svref (wasm-instance-elems inst) index))
        (n (wasm-u32 n)) (s (wasm-u32 s)))
    (declare (simple-vector segment))
    (when (> (+ s n) (length segment)) (wasm-trap "element segment out of bounds"))
    (make-wasm-gc-array type (subseq segment s (+ s n)))))

(defun array-fill (r i v n bits)
  (let ((data (gc-data r)) (i (wasm-u32 i)) (n (wasm-u32 n)))
    (array-bounds i n (length data))
    (fill data (wasm-pack v bits) :start i :end (+ i n))
    nil))

(defun array-copy (dr d sr s n)
  (let ((dst (gc-data dr)) (d (wasm-u32 d))
        (src (gc-data sr)) (s (wasm-u32 s))
        (n (wasm-u32 n)))
    (array-bounds s n (length src))
    (array-bounds d n (length dst))
    (replace dst src :start1 d :start2 s :end2 (+ s n))
    nil))

(defun array-init-data (inst type index r d s n)
  (let ((data (gc-data r))
        (segment (svref (wasm-instance-datas inst) index))
        (storage (svref (deftype-fields type) 0))
        (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
    (array-bounds d n (length data))
    (when (> (+ s (* n (wasm-storage-size storage))) (length segment))
      (wasm-trap "data segment out of bounds"))
    (replace data (wasm-read-elements segment s n storage) :start1 d)
    nil))

(defun array-init-elem (inst index r d s n)
  (let ((data (gc-data r))
        (segment (svref (wasm-instance-elems inst) index))
        (n (wasm-u32 n)) (s (wasm-u32 s)) (d (wasm-u32 d)))
    (declare (simple-vector segment))
    (array-bounds d n (length data))
    (when (> (+ s n) (length segment)) (wasm-trap "element segment out of bounds"))
    (replace data segment :start1 d :start2 s :end2 (+ s n))
    nil))

(defun throw-uncaught (e)
  "In a handler of try_table: E goes on when it is not for WebAssembly; its exnref."
  (when (eq e *wasm-uncatchable*) (js-throw e))
  (wasm-exception-of e))

;;; ---- translating: the operands

;;; The kind of a value: :i an i32, :l an i64, :f an f32 or f64 (a double),
;;; :r anything else (a reference, a v128, or not known).

(defun kind-of (type)
  (case type
    (:i32 :i)
    (:i64 :l)
    ((:f32 :f64) :f)
    (t :r)))

(defun kind-type (kind)
  (ecase kind
    (:i '(signed-byte 32))
    (:l '(signed-byte 64))
    (:f 'double-float)
    (:r t)))

(defun kind-zero (kind)
  (if (eq kind :f) 0d0 0))

;;; An operand: (CLASS FORM KIND TEST): CLASS :const (FORM the value), :var
;;; (a variable) or :expr (a form); TEST the form of whether an i32 that a
;;; comparison computes is not 0 (FORM is 1 or 0 of it).

(defun opnd (class form kind &optional test) (list class form kind test))
(defun opnd-class (o) (first o))
(defun opnd-kind (o) (third o))
(defun opnd-test (o) (fourth o))

(defun opnd-form (o)
  (let ((v (second o)))
    (if (and (eq (opnd-class o) :const) (not (or (numberp v) (keywordp v))))
        `',v
        v)))

(defun val (o kind)
  "The form of the operand O as a value of KIND."
  (let ((form (opnd-form o)))
    (if (or (eq kind :r) (eq kind (opnd-kind o)))
        form
        `(the ,(kind-type kind) ,form))))

(defun test-form (o)
  "The form of whether the i32 operand O is not 0."
  (or (opnd-test o)
      `(not (eql ,(val o :i) 0))))

;;; ---- translating: the state

(defstruct (ctl (:constructor make-ctl (kind height np nr)))
  kind                                  ; :func :block :loop :if :try
  height np nr
  (name (gensym "B"))                   ; of its BLOCK, or the tag of a loop
  (forms '())                           ; its statements, the last first
  (then-forms nil) (else-seen nil) (test nil) ; of if (the statements of then, after else)
  (pvars '())                           ; the variables of the parameters (of a loop)
  (rvars nil)                           ; the variables of the results, once known
  (handlers '()))                       ; of try_table: (kind tag target-ctl)

(defstruct (gen (:constructor make-gen (func inst ir)))
  func inst
  (ir #() :type simple-vector)
  (ip 0 :type fixnum)
  (stack (make-array 16 :adjustable t :fill-pointer 0))
  (ctrls (make-array 8 :adjustable t :fill-pointer 0))
  (known-ref nil)                       ; last successful local ref.test on this path
  (locals #())                          ; the variables of the locals
  (local-kinds #())
  (vars (make-hash-table :test 'equal)) ; (height . kind) -> the variable of the slot
  (decls '())                           ; (variable kind initial-form) of every variable
  (tails '())                           ; (tag form) of the tail calls in try_table
  (tries 0)                             ; the try_tables around
  (done nil)                            ; the CTL of the function, at its end
  ;; Frame setup and retry paths generate substantially more code than
  ;; pure imports. Bound expansion to three full calls or nine pure ones.
  (host-budget 9)
  (inline-budget 64)                    ; IR words of small callees per caller
  (exprs 0)                             ; the expressions pushed since the last flush
  (reachable t))

(defun next (g)
  (let ((ip (gen-ip g)))
    (setf (gen-ip g) (1+ ip))
    (svref (gen-ir g) ip)))

(defun new-var (g name kind &optional (init (kind-zero kind)))
  (let ((v (make-symbol name)))
    (push (list v kind init) (gen-decls g))
    v))

(defun slot-var (g h kind)
  "The variable of the slot of the operand at the height H, of KIND."
  (let ((key (cons h kind)))
    (or (gethash key (gen-vars g))
        (setf (gethash key (gen-vars g))
              (new-var g (format nil "S~D~(~A~)" h kind) kind)))))

(defun height (g) (fill-pointer (gen-stack g)))
(defun push-opnd (g o) (vector-push-extend o (gen-stack g)))
(defun pop-opnd (g) (vector-pop (gen-stack g)))

(defun pop-opnds (g n)
  "The N operands on the top, popped, the deepest first."
  (let ((l '()))
    (dotimes (i n l) (push (pop-opnd g) l))))

(defun opnds-at (g start end)
  (loop for i from start below end collect (aref (gen-stack g) i)))

(defun top-opnds (g n)
  (opnds-at g (- (height g) n) (height g)))

(defun label (g depth)
  (let ((ctrls (gen-ctrls g)))
    (aref ctrls (- (length ctrls) 1 depth))))

(defun top-ctl (g) (label g 0))

(defun emit (g form)
  (push form (ctl-forms (top-ctl g)))
  nil)

(defun push-expr (g form kind &optional test)
  "Push the expression FORM: the expressions computed when there are many
(the forms nested so deep that the compiler runs out of stack)."
  (push-opnd g (opnd :expr form kind test))
  (when (> (incf (gen-exprs g)) 32) (flush-exprs g)))

(defun push-test (g test)
  (push-expr g `(if ,test 1 0) :i test))

(defun local-var-p (g v)
  (find v (gen-locals g)))

(defun materialize (g i)
  "The operand at the height I computed in the variable of its slot."
  (let* ((stack (gen-stack g))
         (o (aref stack i))
         (kind (opnd-kind o))
         (var (slot-var g i kind)))
    (unless (and (eq (opnd-class o) :var) (eq (second o) var))
      (emit g `(setq ,var ,(opnd-form o)))
      (setf (aref stack i) (opnd :var var kind)))))

(defun flush-exprs (g)
  "The expressions on the stack computed, in order (before a statement)."
  (setf (gen-exprs g) 0)
  (let ((stack (gen-stack g)))
    (dotimes (i (length stack))
      (when (eq (opnd-class (aref stack i)) :expr) (materialize g i)))))

(defun flush-var (g var)
  "The operands that are the variable VAR copied to their slots (before VAR is set)."
  (let ((stack (gen-stack g)))
    (dotimes (i (length stack))
      (let ((o (aref stack i)))
        (when (and (eq (opnd-class o) :var) (eq (second o) var)) (materialize g i))))))

(defun prepare-block (g np)
  "Before a block: the operands are constants or the variables of their
slots, the NP parameters too."
  (let* ((stack (gen-stack g))
         (n (length stack)))
    (dotimes (i n)
      (let ((o (aref stack i)))
        (when (or (>= i (- n np))
                  (eq (opnd-class o) :expr)
                  (and (eq (opnd-class o) :var) (local-var-p g (second o))))
          (materialize g i))))))

(defun stmt (g form)
  "Emit the statement FORM (of operands popped): the expressions under it first."
  (flush-exprs g)
  (emit g form))

(defun unreachable (g)
  (setf (gen-reachable g) nil))

;;; ---- translating: branches

(defun label-vars (g ctl srcs)
  "The variables of the values of a branch to CTL (of the kinds of SRCS the first time)."
  (if (eq (ctl-kind ctl) :loop)
      (ctl-pvars ctl)
      (or (ctl-rvars ctl)
          (setf (ctl-rvars ctl)
                (loop for o in srcs
                      for i from (ctl-height ctl)
                      collect (slot-var g i (opnd-kind o)))))))

(defun var-kind (g var)
  (let ((k (position var (gen-locals g))))
    (if k
        (svref (gen-local-kinds g) k)
        (second (find var (gen-decls g) :key #'first)))))

(defun moves (g vars srcs)
  "The form that sets VARS to the operands SRCS (all computed first), or NIL."
  (let ((pairs (loop for v in vars
                     for o in srcs
                     unless (and (eq (opnd-class o) :var) (eq (second o) v))
                       append (list v (val o (var-kind g v))))))
    (cond ((null pairs) nil)
          ((= (length pairs) 2) `(setq ,@pairs))
          (t `(psetq ,@pairs)))))

(defun branch-form (g ctl srcs)
  "The form of a branch to CTL with the values SRCS."
  (case (ctl-kind ctl)
    (:func (let ((types (deftype-results (wasm-func-type (gen-func g)))))
             `(return-from fn (values ,@(loop for o in srcs
                                              for type across types
                                              collect (val o (kind-of type)))))))
    (:loop `(progn ,@(remove nil (list (moves g (label-vars g ctl srcs) srcs)))
                   (wasm-step)
                   (go ,(ctl-name ctl))))
    (t `(progn ,@(remove nil (list (moves g (label-vars g ctl srcs) srcs)))
               (return-from ,(ctl-name ctl) nil)))))

(defun label-arity (ctl)
  (if (eq (ctl-kind ctl) :loop) (ctl-np ctl) (ctl-nr ctl)))

(defun end-moves (g ctl)
  "At the end of the block CTL (reached): its results to their variables."
  (let* ((srcs (pop-opnds g (ctl-nr ctl)))
         (mv (moves g (label-vars g ctl srcs) srcs)))
    (when mv (emit g mv))))

(defun reset-stack (g h vars)
  (setf (fill-pointer (gen-stack g)) h)
  (dolist (v vars) (push-opnd g (opnd :var v (var-kind g v)))))

(defun result-vars (g ctl)
  "The variables of the results of CTL after it (of the kinds :r when no
path reaches its end)."
  (or (ctl-rvars ctl)
      (setf (ctl-rvars ctl)
            (loop for i from (ctl-height ctl) repeat (ctl-nr ctl) collect (slot-var g i :r)))))

;;; ---- translating: the instructions

(defvar *gens* (make-array #x147 :initial-element nil)
  "The function that translates each instruction (of its code in wasm-module.lisp).")

(defmacro defgen (name ops &body body)
  "Define NAME, the function of G and OP that translates the instructions OPS."
  `(progn
     (defun ,name (g op)
       (declare (ignorable op))
       (let* ((inst (gen-inst g))
              (memories (wasm-instance-memories inst))
              (mem (if (> (length memories) 0) (svref memories 0) nil)))
         (declare (ignorable inst mem))
         ,@body
         nil))
     ,@(loop for op in ops collect `(setf (svref *gens* ,op) #',name))))

(defmacro un (in out (a) form)
  "Pop an operand, push the expression FORM of its form A (as IN)."
  `(let ((,a (val (pop-opnd g) ,in)))
     (push-expr g ,form ,out)))

(defmacro bin (in out (a b) form)
  `(let* ((,b (val (pop-opnd g) ,in))
          (,a (val (pop-opnd g) ,in)))
     (push-expr g ,form ,out)))

(defmacro cmp1 (in (a) test)
  `(let ((,a (val (pop-opnd g) ,in)))
     (push-test g ,test)))

(defmacro cmp2 (in (a b) test)
  `(let* ((,b (val (pop-opnd g) ,in))
          (,a (val (pop-opnd g) ,in)))
     (push-test g ,test)))

(defmacro stmt-n (kinds (&rest vars) form)
  "Pop the operands (of KINDS, the deepest first); emit the statement FORM of their forms VARS."
  `(destructuring-bind ,vars (mapcar #'val (pop-opnds g ,(length kinds)) ',kinds)
     (stmt g ,form)))

(defgen gen-00 (#x00)
  (stmt g '(wasm-trap "unreachable"))
  (unreachable g))

(defun remember-ref-test (g test)
  ;; Only local variables have stable identities across stack operations.
  ;; Remember one exact test, including its nullability. No inference about
  ;; subtypes or values in mutable globals, fields or operand slots.
  (when (and (consp test) (eq (car test) 'ref-test)
             (symbolp (second test)) (local-var-p g (second test)))
    (setf (gen-known-ref g) test)))

(defun known-ref-p (g value heap nullable)
  (let ((test (gen-known-ref g)))
    (and test (eq value (second test)) (eq heap (third test))
         (eq nullable (fourth test)))))

(defgen gen-02 (#x02 #x03)
  ;; A back edge can bring a different value into a loop.
  (when (= op #x03) (setf (gen-known-ref g) nil))
  (let ((np (next g)) (nr (next g)))
    (prepare-block g np)
    (let ((ctl (make-ctl (if (= op #x02) :block :loop) (- (height g) np) np nr)))
      (setf (ctl-pvars ctl) (mapcar #'second (top-opnds g np)))
      (vector-push-extend ctl (gen-ctrls g)))))

(defgen gen-04 (#x04)
  (let ((np (next g)) (nr (next g)) (c (pop-opnd g)))
    (prepare-block g np)
    (let ((ctl (make-ctl :if (- (height g) np) np nr)))
      (remember-ref-test g (test-form c))
      (setf (ctl-test ctl) (test-form c)
            (ctl-pvars ctl) (mapcar #'second (top-opnds g np)))
      (vector-push-extend ctl (gen-ctrls g)))))

(defgen gen-05 (#x05)
  (setf (gen-known-ref g) nil)
  (let ((ctl (top-ctl g)))
    (when (gen-reachable g) (end-moves g ctl))
    ;; the forms of then are done: those of else follow
    (setf (ctl-then-forms ctl) (ctl-forms ctl)
          (ctl-forms ctl) '()
          (ctl-else-seen ctl) t)
    (reset-stack g (ctl-height ctl) (ctl-pvars ctl))
    (setf (gen-reachable g) t)))

(defun end-form (g ctl)
  "The form of the block CTL, ended."
  (let ((forms (reverse (ctl-forms ctl))))
    (ecase (ctl-kind ctl)
      (:block `(block ,(ctl-name ctl) ,@forms))
      (:loop `(tagbody ,(ctl-name ctl) (progn ,@forms nil)))
      (:if (if (ctl-else-seen ctl)
               `(block ,(ctl-name ctl)
                  (if ,(ctl-test ctl)
                      (progn ,@(reverse (ctl-then-forms ctl)))
                      (progn ,@forms)))
               `(block ,(ctl-name ctl) (when ,(ctl-test ctl) ,@forms))))
      (:try (let ((e (gensym "E")) (exn (gensym "EXN")))
              `(block ,(ctl-name ctl)
                 (js-try (progn ,@forms nil)
                   (,e)
                   (let ((,exn (throw-uncaught ,e)))
                     (declare (ignorable ,exn))
                     (cond ,@(loop for (kind tag target) in (ctl-handlers ctl)
                                   collect (handler-clause g kind tag target exn))
                           (t (js-throw ,e)))))))))))

(defun handler-clause (g kind tag target exn)
  "The clause of COND of a handler of try_table (KIND as in wasm-module.lisp)."
  (let* ((payload (if (< kind 2)
                      (loop for type across (deftype-params (wasm-tag-type tag))
                            for i from 0
                            collect (opnd :expr `(svref (wasm-exception-payload ,exn) ,i)
                                          (kind-of type)))
                      '()))
         (srcs (if (oddp kind) (append payload (list (opnd :var exn :r))) payload)))
    `(,(if (>= kind 2) t `(eq (wasm-exception-tag ,exn) ',tag))
      ,(branch-form g target srcs))))

(defgen gen-0b (#x0B)
  ;; The end of a block can join several paths.
  (setf (gen-known-ref g) nil)
  (let ((ctl (top-ctl g)))
    (if (eq (ctl-kind ctl) :func)
        (progn
          (when (gen-reachable g)
            (emit g (branch-form g ctl (pop-opnds g (ctl-nr ctl)))))
          (setf (gen-done g) ctl))
        (progn
          (when (gen-reachable g) (end-moves g ctl))
          (vector-pop (gen-ctrls g))
          (when (eq (ctl-kind ctl) :try) (decf (gen-tries g)))
          (let ((vars (result-vars g ctl)))
            (when (and (eq (ctl-kind ctl) :if) (not (ctl-else-seen ctl))
                       (not (equal vars (ctl-pvars ctl))))
              ;; without else: the parameters are the results when the test is false
              (setf (ctl-then-forms ctl) (ctl-forms ctl)
                    (ctl-forms ctl) (list (moves g vars (mapcar (lambda (v) (opnd :var v (var-kind g v)))
                                                                (ctl-pvars ctl))))
                    (ctl-else-seen ctl) t))
            (emit g (end-form g ctl))
            (reset-stack g (ctl-height ctl) vars)
            (setf (gen-reachable g) t))))))

(defgen gen-0c (#x0C)
  (let* ((ctl (label g (next g)))
         (srcs (pop-opnds g (label-arity ctl))))
    (stmt g (branch-form g ctl srcs))
    (unreachable g)))

(defgen gen-0d (#x0D)
  (let ((ctl (label g (next g)))
         (c (pop-opnd g)))
    (flush-exprs g)
    (let ((test (test-form c)))
      (when (and (consp test) (eq (car test) 'not))
        (remember-ref-test g (second test))))
    (emit g `(when ,(test-form c) ,(branch-form g ctl (top-opnds g (label-arity ctl)))))))

(defgen gen-0e (#x0E)
  (let* ((n (next g))
         (depths (loop repeat (1+ n) collect (next g)))
         (k (val (pop-opnd g) :i)))
    (flush-exprs g)
    (emit g `(case (logand ,k #xFFFFFFFF)
               ,@(loop for d in depths
                       for i from 0
                       collect (let ((ctl (label g d)))
                                 `(,(if (= i n) t i)
                                   ,(branch-form g ctl (top-opnds g (label-arity ctl))))))))
    (unreachable g)))

(defgen gen-0f (#x0F)
  (let* ((ctl (aref (gen-ctrls g) 0))
         (srcs (pop-opnds g (ctl-nr ctl))))
    (stmt g (branch-form g ctl srcs))
    (unreachable g)))

(defgen gen-08 (#x08)
  (let* ((tag (svref (wasm-instance-tags inst) (next g)))
         (types (deftype-params (wasm-tag-type tag)))
         (args (pop-opnds g (length types))))
    (stmt g `(js-throw (make-wasm-exception-object
                        ',tag (vector ,@(map 'list (lambda (o type) (val o (kind-of type)))
                                             args types)))))
    (unreachable g)))

(defgen gen-0a (#x0A)
  (let ((r (val (pop-opnd g) :r)))
    (stmt g `(wasm-rethrow (non-null ,r)))
    (unreachable g)))

(defgen gen-1f (#x1F)
  (let* ((np (next g)) (nr (next g)) (n (next g))
         (handlers (loop repeat n
                         collect (let ((kind (next g))
                                        (index (next g))
                                        (ctl (label g (next g))))
                                   (list kind (and index (svref (wasm-instance-tags inst) index))
                                         ctl)))))
    (prepare-block g np)
    (let ((ctl (make-ctl :try (- (height g) np) np nr)))
      (setf (ctl-handlers ctl) handlers
            (ctl-pvars ctl) (mapcar #'second (top-opnds g np)))
      (incf (gen-tries g))
      (vector-push-extend ctl (gen-ctrls g)))))

(defgen gen-d5 (#xD5 #xD6 #x118 #x119)
  (let* ((ctl (label g (next g)))
         (heap (if (> op #xFF) (next g) nil))
         (nullable (if (> op #xFF) (next g) nil))
         (arity (label-arity ctl)))
    (flush-exprs g)
    (let* ((h (height g))
           (r (opnd-form (aref (gen-stack g) (1- h)))))
      (when (= op #x119)
        ;; br_on_cast_fail falls through only when the cast succeeds.
        (when (known-ref-p g r heap nullable) (return-from gen-d5 nil))
        (remember-ref-test g `(ref-test ,r ,heap ,nullable)))
      (if (= op #xD5)
          (emit g `(when (eq ,r :null)
                     ,(branch-form g ctl (opnds-at g (- h 1 arity) (1- h)))))
          (let ((br (branch-form g ctl (top-opnds g arity))))
            (emit g (case op
                      (#xD6 `(unless (eq ,r :null) ,br))
                      (#x118 `(when (ref-test ,r ,heap ,nullable) ,br))
                      (t `(unless (ref-test ,r ,heap ,nullable) ,br))))
            (when (= op #xD6) (pop-opnd g)))))))

(defgen gen-1a (#x1A)
  (let ((o (pop-opnd g)))
    (when (eq (opnd-class o) :expr)
      (stmt g (opnd-form o)))))

(defgen gen-1b (#x1B)
  (let* ((c (pop-opnd g)) (ob (pop-opnd g)) (oa (pop-opnd g))
         (kind (if (eq (opnd-kind oa) (opnd-kind ob)) (opnd-kind oa) :r)))
    (push-expr g `(select3 ,(opnd-form oa) ,(opnd-form ob) ,(test-form c)) kind)))

;;; calls

(defun inline-leaf (g callee forms)
  "Translate a small direct callee as a local lambda. Retain the depth
check and the step, with arguments evaluated once in the caller. The
leaf translation rejects calls before dispatch, so cannot recurse."
  (let* ((code (wasm-func-code callee))
         (size (and code (length (wasm-code-code code)))))
    (when (and size (<= size 24) (<= size (gen-inline-budget g))
               (<= (length (wasm-code-local-types code)) 8))
      (decf (gen-inline-budget g) size)
      (let ((leaf (translate callee t)))
        (when leaf `(,leaf (1+ d) ,@forms))))))

(defun call-form (g fn-form type args tail)
  "The form of a call of the function FN-FORM gives (the WASM-FUNC itself
when it is known), of the DEFTYPE TYPE, with the operands ARGS."
  (let ((forms (loop for o in args
                     for p across (deftype-params type)
                     collect (val o (kind-of p)))))
    (cond ((eq fn-form (gen-func g))
           `(nat ,(if tail 'd '(1+ d)) ,@forms))
          ((and (wasm-func-p fn-form) (null (wasm-func-code fn-form))
                (<= (length forms) 4) (<= (length (deftype-results type)) 1))
           (host-call-form g fn-form type forms))
          ((and (not tail) (wasm-func-p fn-form) (inline-leaf g fn-form forms)))
          (t `(call-native ,(if (wasm-func-p fn-form) `',fn-form fn-form) d ,tail ,@forms)))))

(defun js-invocation (g callee n args)
  "ARGS have already been converted in order. A pure body has no way to
observe a JS frame or to reenter Wasm. Keep the depth check even then."
  (let* ((host (wasm-func-host callee))
         (slow `(let ((*wasm-depth* d)) (call-js ',host ,n ,@args)))
         (template (wasm-func-host-form callee))
         (cost (if (eq (first template) :pure) 1 3)))
    (if (and template (>= (gen-host-budget g) cost))
        (destructuring-bind (mode body) template
          (decf (gen-host-budget g) cost)
          (let ((call `(,body vm ,@args)))
            `(if (eq *realm* ',(fn-realm host))
                 (let ((vm *vm*))
                   ,(if (member mode '(:pure :retry))
                        `(progn
                           (when (>= (the fixnum (vm-depth vm)) (the fixnum (vm-max-depth vm)))
                             (throw-stack-overflow))
                           ,(if (eq mode :retry)
                                `(let ((value ,call))
                                   (if (eq value '%absent) ,slow value))
                                call))
                        `(let ((*wasm-depth* d))
                           (with-native-frame (vm ',host :undefined) ,call))))
                 ,slow)))
        slow)))

(defun host-call-form (g callee type forms)
  "The form of a call of the host function CALLEE (of no more than 4
parameters and 1 result) with the values of FORMS."
  (let* ((params (deftype-params type))
         (results (deftype-results type))
         (vars (loop repeat 4 collect (gensym "A")))
         (call `(let* (,@(loop for f in forms
                               for v in vars
                               for p across params
                               collect (list v (to-js-form p f)))
                       (ret ,(js-invocation g callee (length forms)
                                            (loop for v in vars for i from 0
                                                  collect (if (< i (length forms)) v :undefined)))))
                  (declare (ignorable ret))
                  ,(if (= (length results) 1) (to-wasm-form (svref results 0) 'ret) '(values)))))
    call))

(defun call-results (g form type)
  "Push the results of the call FORM, of the DEFTYPE TYPE."
  (let* ((results (deftype-results type))
         (n (length results)))
    (case n
      (0 (stmt g form))
      (1 (let ((kind (kind-of (svref results 0))))
           (push-expr g (if (eq kind :r) form `(the ,(kind-type kind) ,form)) kind)))
      (t (flush-exprs g)
       (let* ((h (height g))
              (vars (loop for type across results
                          for i from h
                          collect (slot-var g i (kind-of type)))))
         (emit g `(multiple-value-setq ,vars ,form))
         (dolist (v vars) (push-opnd g (opnd :var v (var-kind g v)))))))))

(defun tail-call (g fn-form type args)
  (progn
    (if (= (gen-tries g) 0)
        (stmt g `(return-from fn ,(call-form g fn-form type args t)))
        ;; out of the handlers first: to the end of the function
        (let* ((tag (gensym "TAIL"))
               (fvar (and (not (wasm-func-p fn-form)) (new-var g "TAILFN" :r)))
               (vars (loop for p across (deftype-params type)
                           collect (new-var g "TAILARG" (kind-of p))))
               (sets (append (and fvar (list fvar fn-form))
                             (loop for v in vars for o in args
                                   append (list v (val o (var-kind g v)))))))
          (stmt g `(progn ,@(and sets `((setq ,@sets))) (go ,tag)))
          (push (list tag `(return-from fn
                             ,(call-form g (or fvar fn-form) type
                                         (mapcar (lambda (v) (opnd :var v (var-kind g v))) vars)
                                         t)))
                (gen-tails g)))))
  (unreachable g))

(defgen gen-10 (#x10 #x12)
  (let* ((callee (svref (wasm-instance-funcs inst) (next g)))
         (type (wasm-func-type callee))
         (args (pop-opnds g (length (deftype-params type)))))
    (if (= op #x10)
        (call-results g (call-form g callee type args nil) type)
        (tail-call g callee type args))))

(defgen gen-11 (#x11 #x13 #x14 #x15)
  (let ((type (next g))
         (table (if (member op '(#x11 #x13)) (svref (wasm-instance-tables inst) (next g)) nil))
         (o (pop-opnd g)))
    ;; the arguments to their slots (they are computed before the function)
    (flush-exprs g)
    (let* ((args (pop-opnds g (length (deftype-params type))))
           (f (val o :r))
           (fn (if table `(wasm-table-func ',table ,f ',type) `(non-null ,f))))
      (if (member op '(#x11 #x14))
          (call-results g (call-form g fn type args nil) type)
          (tail-call g fn type args)))))

;;; locals, globals, tables, references

(defgen gen-20 (#x20)
  (let ((k (next g)))
    (push-opnd g (opnd :var (svref (gen-locals g) k) (svref (gen-local-kinds g) k)))))

(defgen gen-21 (#x21 #x22)
  (let* ((k (next g))
         (var (svref (gen-locals g) k))
         (kind (svref (gen-local-kinds g) k))
         (o (pop-opnd g)))
    (flush-exprs g)
    (when (eq var (second (gen-known-ref g))) (setf (gen-known-ref g) nil))
    (flush-var g var)
    (emit g `(setq ,var ,(val o kind)))
    (when (= op #x22) (push-opnd g (opnd :var var kind)))))

(defgen gen-23 (#x23)
  (let* ((gl (svref (wasm-instance-globals inst) (next g)))
         (kind (kind-of (wasm-global-type gl))))
    (if (wasm-global-mutable gl)
        (push-expr g (if (eq kind :r)
                         `(wasm-global-value ',gl)
                         `(the ,(kind-type kind) (wasm-global-value ',gl)))
                   kind)
        (push-opnd g (opnd :const (wasm-global-value gl) kind)))))

(defgen gen-24 (#x24)
  (let ((gl (svref (wasm-instance-globals inst) (next g))))
    (stmt-n (:r) (v) `(setf (wasm-global-value ',gl) ,v))))

(defgen gen-25 (#x25)
  (let ((table (svref (wasm-instance-tables inst) (next g))))
    (un :i :r (i) `(table-get ',table ,i))))

(defgen gen-26 (#x26)
  (let ((table (svref (wasm-instance-tables inst) (next g))))
    (stmt-n (:i :r) (i v) `(table-set ',table ,i ,v))))

(defgen gen-41 (#x41 #x42 #x43 #x44)
  (push-opnd g (opnd :const (next g) (case op (#x41 :i) (#x42 :l) (t :f)))))

(defgen gen-d0 (#xD0) (push-opnd g (opnd :const :null :r)))

(defgen gen-d1 (#xD1) (cmp1 :r (a) `(eq ,a :null)))

(defgen gen-d2 (#xD2)
  (push-opnd g (opnd :const (svref (wasm-instance-funcs inst) (next g)) :r)))

(defgen gen-d3 (#xD3) (cmp2 :r (a b) `(eql ,a ,b)))

(defgen gen-d4 (#xD4 #x11D) (un :r (if (= op #xD4) :r :i) (a) `(non-null ,a)))

(defgen gen-ec (#xEC)
  (let ((elem (next g))
        (table (svref (wasm-instance-tables inst) (next g))))
    (stmt-n (:i :i :i) (d s n) `(table-init ',inst ,elem ',table ,d ,s ,n))))

(defgen gen-ed (#xED)
  (stmt g `(progn (setf (svref (wasm-instance-elems ',inst) ,(next g)) #()) nil)))

(defgen gen-ee (#xEE)
  (let ((dst (svref (wasm-instance-tables inst) (next g)))
        (src (svref (wasm-instance-tables inst) (next g))))
    (stmt-n (:i :i :i) (d s n) `(table-copy ',dst ',src ,d ,s ,n))))

(defgen gen-ef (#xEF)
  (let ((table (svref (wasm-instance-tables inst) (next g))))
    (bin :r :i (init n) `(or (wasm-table-grow ',table (wasm-u32 (the (signed-byte 32) ,n)) ,init) -1))))

(defgen gen-f0 (#xF0)
  (push-expr g `(length (the simple-vector (wasm-table-entries ',(svref (wasm-instance-tables inst) (next g)))))
             :i))

(defgen gen-f1 (#xF1)
  (let ((table (svref (wasm-instance-tables inst) (next g))))
    (stmt-n (:i :r :i) (i v n) `(table-fill ',table ,i ,v ,n))))

;;; memory

(defmacro defload (name op size kind form)
  "Translate the load OP of SIZE octets: FORM of U, the unsigned read, of KIND."
  `(defgen ,name (,op)
     (let ((offset (next g)))
       (un :i ,kind (a) (subst `(mload ',mem ,offset ,,size ,a) 'u ',form)))))

(defload gen-28 #x28 4 :i (w32 u))
(defload gen-29 #x29 8 :l (w64 u))
(defload gen-2a #x2A 4 :f (float32-bits-to-double u))
(defload gen-2b #x2B 8 :f (wasm-bits-f64 u))
(defload gen-2c #x2C 1 :i (sign-extend u 8))
(defload gen-30 #x30 1 :l (sign-extend u 8))
(defload gen-2d #x2D 1 :i u)
(defload gen-31 #x31 1 :l u)
(defload gen-2e #x2E 2 :i (sign-extend u 16))
(defload gen-32 #x32 2 :l (sign-extend u 16))
(defload gen-2f #x2F 2 :i u)
(defload gen-33 #x33 2 :l u)
(defload gen-34 #x34 4 :l (sign-extend u 32))
(defload gen-35 #x35 4 :l u)

(defmacro defstore (name ops size kind form)
  "Translate the stores OPS of SIZE octets of a value V of KIND: FORM of V, the unsigned."
  `(defgen ,name ,ops
     (let ((offset (next g)))
       (stmt-n (:i ,kind) (a v) `(mstore ',mem ,offset ,,size ,a ,(subst v 'v ',form))))))

(defstore gen-36 (#x36) 4 :i v)
(defstore gen-37 (#x37) 8 :l v)
(defstore gen-38 (#x38) 4 :f (double-to-float32-bits v))
(defstore gen-39 (#x39) 8 :f (wasm-f64-bits v))
(defstore gen-3a (#x3A #x3C) 1 :r v)
(defstore gen-3b (#x3B #x3D) 2 :r v)
(defstore gen-3e (#x3E) 4 :r v)

(defgen gen-3f (#x3F) (push-expr g `(wasm-memory-pages ',mem) :i))

(defgen gen-40 (#x40)
  (un :i :i (n) `(or (wasm-memory-grow ',mem (logand ,n #xFFFFFFFF)) -1)))

(defgen gen-e8 (#xE8)
  (let ((index (next g)))
    (stmt-n (:i :i :i) (d s n) `(memory-init ',inst ,index ',mem ,d ,s ,n))))

(defgen gen-e9 (#xE9)
  (stmt g `(progn (setf (svref (wasm-instance-datas ',inst) ,(next g)) *no-bytes*) nil)))

(defgen gen-ea (#xEA) (stmt-n (:i :i :i) (d s n) `(memory-copy ',mem ,d ,s ,n)))

(defgen gen-eb (#xEB) (stmt-n (:i :i :i) (d v n) `(memory-fill ',mem ,d ,v ,n)))

;;; numbers

(defgen gen-45 (#x45)
  (let ((o (pop-opnd g)))
    (push-test g (if (opnd-test o) `(not ,(opnd-test o)) `(eql ,(val o :i) 0)))))

(defgen gen-50 (#x50) (cmp1 :l (a) `(eql ,a 0)))

(defmacro defcmps (kind &rest specs)
  "Translate the comparisons SPECS (OP TEST-TEMPLATE) of operands of KIND."
  `(progn
     ,@(loop for (op template) in specs
             collect `(defgen ,(intern (format nil "GEN-~X" op)) (,op)
                        (cmp2 ,kind (a b) (subst b 'b (subst a 'a ',template)))))))

(defcmps :i (#x46 (= a b)) (#x47 (/= a b)) (#x48 (< a b)) (#x49 (< (wasm-u32 a) (wasm-u32 b)))
  (#x4A (> a b)) (#x4B (> (wasm-u32 a) (wasm-u32 b))) (#x4C (<= a b))
  (#x4D (<= (wasm-u32 a) (wasm-u32 b))) (#x4E (>= a b)) (#x4F (>= (wasm-u32 a) (wasm-u32 b))))

(defcmps :l (#x51 (= a b)) (#x52 (/= a b)) (#x53 (< a b)) (#x54 (< (wasm-u64 a) (wasm-u64 b)))
  (#x55 (> a b)) (#x56 (> (wasm-u64 a) (wasm-u64 b))) (#x57 (<= a b))
  (#x58 (<= (wasm-u64 a) (wasm-u64 b))) (#x59 (>= a b)) (#x5A (>= (wasm-u64 a) (wasm-u64 b))))

(defcmps :f (#x5B (fcmp = a b)) (#x5C (fcmp /= a b)) (#x5D (fcmp < a b)) (#x5E (fcmp > a b))
  (#x5F (fcmp <= a b)) (#x60 (fcmp >= a b)) (#x61 (fcmp = a b)) (#x62 (fcmp /= a b))
  (#x63 (fcmp < a b)) (#x64 (fcmp > a b)) (#x65 (fcmp <= a b)) (#x66 (fcmp >= a b)))

(defmacro defnums (in out &rest specs)
  "Translate the operations SPECS (OP TEMPLATE) of operands of IN to a value
of OUT: of one operand A, or two A and B as the template uses B."
  `(progn
     ,@(loop for (op template) in specs
             collect `(defgen ,(intern (format nil "GEN-~X" op)) (,op)
                        ,(if (tree-find 'b template)
                             `(bin ,in ,out (a b) (subst b 'b (subst a 'a ',template)))
                             `(un ,in ,out (a) (subst a 'a ',template)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun tree-find (x tree)
    (cond ((eq x tree) t)
          ((consp tree) (or (tree-find x (car tree)) (tree-find x (cdr tree))))
          (t nil))))

(defmacro ref-in (value &rest heaps)
  "Test non-null final GC types with a single type lookup."
  (let ((type (gensym "TYPE")))
    `(and (wasm-gc-p ,value)
          (let ((,type (wasm-gc-type ,value)))
            (or ,@(loop for heap in heaps collect `(eq ,type ',heap)))))))

(defun final-gc-tests (test)
  (when (consp test)
    (case (car test)
      (ref-in (cddr test))
      (ref-test
       (let ((heap (third test)))
         (when (and (not (fourth test)) (deftype-p heap)
                    (deftype-final heap) (not (deftype-func-p heap)))
           (list heap)))))))

(defgen gen-72 (#x72)
  ;; i32.or evaluates both inputs. Only merge tests of the very same
  ;; variable: neither input can trap or have observable side effects.
  (let* ((b (pop-opnd g)) (a (pop-opnd g))
         (left (opnd-test a)) (right (opnd-test b))
         (x (final-gc-tests left)) (y (final-gc-tests right)))
    (if (and x y (symbolp (second left)) (eq (second left) (second right)))
        (push-test g `(ref-in ,(second left) ,@x ,@y))
        (push-expr g `(logior ,(val a :i) ,(val b :i)) :i))))

(defnums :i :i (#x67 (- 32 (integer-length (wasm-u32 a)))) (#x68 (wasm-ctz a 32))
  (#x69 (logcount (wasm-u32 a))) (#x6A (w32 (+ a b))) (#x6B (w32 (- a b))) (#x6C (w32 (* a b)))
  (#x6D (wasm-div-s a b 32)) (#x6E (wasm-div-u a b 32)) (#x6F (wasm-rem-s a b))
  (#x70 (wasm-rem-u a b 32)) (#x71 (logand a b)) (#x73 (logxor a b))
  (#x74 (w32 (ash (logand a #xFFFFFFFF) (logand b 31)))) (#x75 (ash a (- (logand b 31))))
  (#x76 (w32 (ash (logand a #xFFFFFFFF) (- (logand b 31)))))
  (#x77 (wasm-rotl a (logand b 31) 32)) (#x78 (wasm-rotl a (- 32 (logand b 31)) 32))
  (#xC0 (sign-extend a 8)) (#xC1 (sign-extend a 16)))

(defnums :l :i (#xA7 (w32 a)))

(defnums :l :l (#x79 (- 64 (integer-length (wasm-u64 a)))) (#x7A (wasm-ctz a 64))
  (#x7B (logcount (wasm-u64 a))) (#x7C (w64 (+ a b))) (#x7D (w64 (- a b))) (#x7E (w64 (* a b)))
  (#x7F (wasm-div-s a b 64)) (#x80 (wasm-div-u a b 64)) (#x81 (wasm-rem-s a b))
  (#x82 (wasm-rem-u a b 64)) (#x83 (logand a b)) (#x84 (logior a b)) (#x85 (logxor a b))
  (#x86 (w64 (ash (logand a #xFFFFFFFFFFFFFFFF) (logand b 63)))) (#x87 (ash a (- (logand b 63))))
  (#x88 (w64 (ash (logand a #xFFFFFFFFFFFFFFFF) (- (logand b 63)))))
  (#x89 (wasm-rotl a (logand b 63) 64)) (#x8A (wasm-rotl a (- 64 (logand b 63)) 64))
  (#xC2 (sign-extend a 8)) (#xC3 (sign-extend a 16)) (#xC4 (sign-extend a 32)))

(defnums :i :l (#xAC a) (#xAD (logand a #xFFFFFFFF)))

(defnums :f :f (#x8B (wasm-fabs a)) (#x99 (wasm-fabs a)) (#x8C (wasm-fneg a)) (#x9A (wasm-fneg a))
  (#x8D (wasm-fint a :ceil)) (#x9B (wasm-fint a :ceil)) (#x8E (wasm-fint a :floor))
  (#x9C (wasm-fint a :floor)) (#x8F (wasm-fint a :trunc)) (#x9D (wasm-fint a :trunc))
  (#x90 (wasm-fint a :nearest)) (#x9E (wasm-fint a :nearest)) (#x91 (js-fround (wasm-fsqrt a)))
  (#x92 (js-fround (f64+ a b))) (#x93 (js-fround (f64- a b))) (#x94 (js-fround (f64* a b)))
  (#x95 (js-fround (f64/ a b))) (#x96 (wasm-fmin a b)) (#xA4 (wasm-fmin a b))
  (#x97 (wasm-fmax a b)) (#xA5 (wasm-fmax a b)) (#x98 (wasm-fcopysign a b))
  (#xA6 (wasm-fcopysign a b)) (#x9F (wasm-fsqrt a)) (#xA0 (f64+ a b)) (#xA1 (f64- a b))
  (#xA2 (f64* a b)) (#xA3 (f64/ a b)) (#xB6 (js-fround a)) (#xBB a))

(defnums :f :i (#xA8 (wasm-trunc a -2147483648 2147483647 nil))
  (#xAA (wasm-trunc a -2147483648 2147483647 nil))
  (#xA9 (w32 (wasm-trunc a 0 4294967295 nil))) (#xAB (w32 (wasm-trunc a 0 4294967295 nil)))
  (#xBC (w32 (double-to-float32-bits a)))
  (#xE0 (wasm-trunc a -2147483648 2147483647 t)) (#xE2 (wasm-trunc a -2147483648 2147483647 t))
  (#xE1 (w32 (wasm-trunc a 0 4294967295 t))) (#xE3 (w32 (wasm-trunc a 0 4294967295 t))))

(defnums :f :l (#xAE (wasm-trunc a -9223372036854775808 9223372036854775807 nil))
  (#xB0 (wasm-trunc a -9223372036854775808 9223372036854775807 nil))
  (#xAF (w64 (wasm-trunc a 0 18446744073709551615 nil)))
  (#xB1 (w64 (wasm-trunc a 0 18446744073709551615 nil)))
  (#xBD (wasm-f64-bits a))
  (#xE4 (wasm-trunc a -9223372036854775808 9223372036854775807 t))
  (#xE6 (wasm-trunc a -9223372036854775808 9223372036854775807 t))
  (#xE5 (w64 (wasm-trunc a 0 18446744073709551615 t)))
  (#xE7 (w64 (wasm-trunc a 0 18446744073709551615 t))))

(defnums :i :f (#xB2 (wasm-integer-to-f32 a)) (#xB3 (wasm-integer-to-f32 (logand a #xFFFFFFFF)))
  ;; Both signed and unsigned i32 fit exactly in the f64 significand.
  (#xB7 (float a 1d0)) (#xB8 (float (logand a #xFFFFFFFF) 1d0))
  (#xBE (float32-bits-to-double (logand a #xFFFFFFFF))))

(defnums :l :f (#xB4 (wasm-integer-to-f32 a)) (#xB5 (wasm-integer-to-f32 (wasm-u64 a)))
  (#xB9 (wasm-integer-to-f64 a)) (#xBA (wasm-integer-to-f64 (wasm-u64 a)))
  (#xBF (wasm-bits-f64 a)))

;;; GC

(defun packed (form bits)
  (if bits `(ldb (byte ,bits 0) ,form) form))

(defgen gen-100 (#x100 #x108)
  (let* ((type (next g))
         (n (if (= op #x100) (length (deftype-fields type)) (next g)))
         (args (loop for o in (pop-opnds g n) for i from 0
                     collect (packed (val o :r) (wasm-packed-bits type (if (= op #x100) i 0))))))
    (push-expr g (cond ((= op #x108) `(make-wasm-gc-array ',type (vector ,@args)))
                       ((float-box-type-p type) `(make-float-box ',type ,(first args)))
                       ((< n 2) `(make-wasm-struct ',type ,(first args)))
                       (t `(make-wasm-record ',type ,(first args) ,(second args)
                                             ,(if (cddr args) `(vector ,@(cddr args)) #()))))
               :r)))

(defgen gen-101 (#x101)
  (let ((type (next g)))
    (push-expr g `(wasm-struct-from-vector ',type (deftype-defaults ',type)) :r)))

(defgen gen-102 (#x102 #x104)
  (let ((i (next g)))
    (un :r (if (eq i :float) :f :r) (a) `(wasm-field (non-null ,a) ,i))))

(defgen gen-103 (#x103)
  (let ((i (next g)) (bits (next g)))
    (un :r :i (a) `(sign-extend (wasm-field (non-null ,a) ,i) ,bits))))

(defgen gen-105 (#x105)
  (let ((i (next g)) (bits (next g)))
    (stmt-n (:r :r) (r v) `(progn (setf (wasm-field (non-null ,r) ,i) ,(packed v bits)) nil))))

(defgen gen-106 (#x106)
  (let* ((type (next g)) (bits (wasm-packed-bits type 0)))
    (bin :r :r (init n)
         `(make-wasm-gc-array ',type (wasm-array-data (logand (the (signed-byte 32) ,n) #xFFFFFFFF)
                                                ,(packed init bits))))))

(defgen gen-107 (#x107)
  (let ((type (next g)))
    (un :i :r (n) `(make-wasm-gc-array ',type (wasm-array-data (logand ,n #xFFFFFFFF)
                                                         (svref (deftype-defaults ',type) 0))))))

(defgen gen-109 (#x109)
  (let ((type (next g)) (index (next g)))
    (bin :i :r (s n) `(array-new-data ',inst ',type ,index ,s ,n))))

(defgen gen-10a (#x10A)
  (let ((type (next g)) (index (next g)))
    (bin :i :r (s n) `(array-new-elem ',inst ',type ,index ,s ,n))))

(defgen gen-10b (#x10B #x10D)
  (let ((i (val (pop-opnd g) :i)) (r (val (pop-opnd g) :r)))
    (push-expr g `(array-get ,r ,i) :r)))

(defgen gen-10c (#x10C)
  (let ((bits (next g)) (i (val (pop-opnd g) :i)) (r (val (pop-opnd g) :r)))
    (push-expr g `(sign-extend (array-get ,r ,i) ,bits) :i)))

(defgen gen-10e (#x10E)
  (let ((bits (next g)))
    (stmt-n (:r :i :r) (r i v) `(array-set ,r ,i ,v ,bits))))

(defgen gen-10f (#x10F) (un :r :i (a) `(length (gc-data ,a))))

(defgen gen-110 (#x110)
  (let ((bits (next g)))
    (stmt-n (:r :i :r :i) (r i v n) `(array-fill ,r ,i ,v ,n ,bits))))

(defgen gen-111 (#x111) (stmt-n (:r :i :r :i :i) (dr d sr s n) `(array-copy ,dr ,d ,sr ,s ,n)))

(defgen gen-112 (#x112)
  (let ((type (next g)) (index (next g)))
    (stmt-n (:r :i :i :i) (r d s n) `(array-init-data ',inst ',type ,index ,r ,d ,s ,n))))

(defgen gen-113 (#x113)
  (let ((index (next g)))
    (stmt-n (:r :i :i :i) (r d s n) `(array-init-elem ',inst ,index ,r ,d ,s ,n))))

(defgen gen-114 (#x114)
  (let ((heap (next g)) (nullable (next g)))
    (let ((a (val (pop-opnd g) :r)))
      (if (known-ref-p g a heap nullable)
          (push-opnd g (opnd :const 1 :i))
          (push-test g `(ref-test ,a ,heap ,nullable))))))

(defgen gen-116 (#x116)
  (let ((heap (next g)) (nullable (next g)) (v (gensym "V")))
    (when (known-ref-p g (opnd-form (aref (gen-stack g) (1- (height g)))) heap nullable)
      (return-from gen-116 nil))
    (un :r :r (a) `(let ((,v ,a))
                     (unless (ref-test ,v ,heap ,nullable) (wasm-trap "illegal cast"))
                     ,v))))

(defgen gen-11a (#x11A) (un :r :r (a) `(wasm-any-from-extern ,a)))

(defgen gen-11b (#x11B))

(defgen gen-11c (#x11C) (un :i :r (a) `(sign-extend ,a 31)))

(defgen gen-11e (#x11E) (un :r :i (a) `(logand (the integer (non-null ,a)) #x7FFFFFFF)))

;;; ---- translating a function

(defun translate (func &optional leaf)
  "The lambda expression of the WASM-FUNC FUNC (of a module): of no
arguments, it returns the compiled function and the closure of a frame of
wasm-compile.lisp that calls it. For LEAF return the inner lambda itself,
accepting only straight-line code. NIL for an unsupported instruction."
  (let* ((code (wasm-func-code func))
         (type (wasm-func-type func))
         (g (make-gen func (wasm-func-instance func) (wasm-code-code code)))
         (types (wasm-code-local-types code))
         (np (wasm-code-nparams code))
         (nres (length (deftype-results type)))
         (inits (wasm-code-local-inits code)))
    (setf (gen-local-kinds g) (map 'simple-vector #'kind-of types)
          (gen-locals g) (map 'simple-vector
                              (lambda (k) (make-symbol (format nil "L~D" k)))
                              (loop for k below (length types) collect k)))
    (vector-push-extend (make-ctl :func 0 0 nres) (gen-ctrls g))
    (loop until (gen-done g)
          do (let* ((op (next g))
                    (fn (and (< op (length *gens*)) (svref *gens* op))))
               (when (and leaf (not (or (= op #x0B) (<= #x1A op #x24)
                                        (<= #x28 op #x3F) (<= #x41 op #xC4)
                                        (<= #x102 op #x104))))
                 (return-from translate nil))
               (unless fn (return-from translate nil))
               (funcall (the function fn) g op)))
    (let* ((ctl (gen-done g))
           (locals (gen-locals g))
           (kinds (gen-local-kinds g))
           (params (loop for k below np collect (svref locals k)))
           (decl (lambda (vars-kinds)
                   (loop for kind in '(:i :l :f)
                         for vs = (loop for (v k) in vars-kinds when (eq k kind) collect v)
                         when vs collect `(type ,(kind-type kind) ,@vs))))
           (body `(block fn
                    ,@(if (gen-tails g)
                          `((tagbody
                               (return-from fn (progn ,@(reverse (ctl-forms ctl))))
                               ,@(loop for (tag form) in (gen-tails g) append (list tag form))))
                          (reverse (ctl-forms ctl)))))
           (lets (append (loop for k from np below (length locals)
                               collect (list (svref locals k) (svref kinds k)
                                             (let ((v (svref inits (- k np))))
                                               (if (or (numberp v) (keywordp v)) v `',v))))
                         (gen-decls g)))
           (results (loop for i below nres collect (gensym "R")))
           (definition
             `(,(if leaf 'lambda 'nat) (d ,@params)
                    (declare (optimize (speed 3) (safety 1) (debug 0) (compilation-speed 1))
                             (fixnum d)
                             ,@(funcall decl (loop for k below np
                                                   collect (list (svref locals k) (svref kinds k)))))
                    (when (> d +wasm-max-depth+) (wasm-stack-overflow))
                    (wasm-step)
                    (let ,(loop for (v nil init) in lets collect (list v init))
                      (declare ,@(funcall decl lets) (ignorable ,@(mapcar #'first lets)))
                      ,body))))
      (when leaf (return-from translate definition))
      `(lambda ()
         (labels (,definition)
           (values #'nat
                   (lambda (f)
                     (declare (simple-vector f))
                     (multiple-value-bind ,results
                         (nat (svref f 0) ,@(loop for k below np collect `(svref f ,(+ 3 k))))
                       ,@(loop for r in results for i from 3 collect `(setf (svref f ,i) ,r))
                       -1))))))))

(defconstant +max-ir+ 20000
  "The longest code (of the words of the IR) compiled: the compiler of the
Lisp takes long on longer ones, which are seldom hot.")

(defconstant +max-background-ir+ 5000
  "Limit speculative compilation. Large functions can keep the compiler
busy for seconds and cause long GC pauses on the rendering thread.
Synchronous compilation (including tail calls) retains the full limit.")

(defun native-form (func &optional (limit +max-ir+))
  "The lambda expression that makes the compiled function of the WASM-FUNC
FUNC (see TRANSLATE), or NIL when it is not translated."
  (and (<= (length (wasm-code-code (wasm-func-code func))) limit)
       (translate func)))

(defun install-native (func nat run)
  "Make NAT and RUN (what the lambda of NATIVE-FORM gives) the compiled
function of FUNC, unless it has one already (compiled twice: once later,
once at once for a tail call)."
  (unless (wasm-func-native func)
    (setf (wasm-func-native func) nat
          (wasm-func-run func) run))
  t)

(defun wasm-native-compile (func)
  "Compile the WASM-FUNC FUNC (of a module) by the Lisp, if it can be: its
WASM-FUNC-NATIVE and its RUN set; whether it was."
  (or (and (wasm-func-native func) t)
      (let* ((form (native-form func))
             (maker (and form (compile-native form))))
        (when maker
          (multiple-value-bind (nat run) (funcall maker)
            (install-native func nat run))))))

(defun wasm-native-compile-later (func)
  "Compile FUNC as WASM-NATIVE-COMPILE does, but on another thread where
there is one: FUNC runs as before until its compiled function is set."
  (unless (or (wasm-func-native func) (wasm-func-native-later func))
    (setf (wasm-func-native-later func) t)
    (let ((form (native-form func +max-background-ir+)))
      (when form
        (compile-native-later form
                              (lambda (values)
                                (when values
                                  (install-native func (first values) (second values)))))))))
