;;;; WebAssembly: instances, and what their code uses while it runs.
;;;;
;;;; The values while running: i32 and i64 are Lisp integers in the signed
;;;; range of their width (so they may be bignums on clysm, whose fixnums
;;;; have 31 bits: never declare them fixnums), f32 and f64 are double
;;;; floats (an f32 is a double that a single represents exactly: every
;;;; operation on f32 rounds with JS-FROUND), a v128 an unsigned integer of
;;;; 128 bits, a null reference is :null, a funcref a WASM-FUNC, an
;;;; externref the JavaScript value itself.  In the hierarchy of anyref: an
;;;; i31 is a Lisp integer in [-2^30, 2^30 - 1], a structure or an array a
;;;; WASM-GC (a JavaScript object without properties and prototype: opaque
;;;; to JavaScript, as the JS API wants), and a value of JavaScript that
;;;; any.convert_extern brought is itself (a number that an i31 represents
;;;; becomes one).  An exnref is a WASM-EXCEPTION.
;;;;
;;;; wasm-compile.lisp compiles the functions to closures and runs them.
;;;;
;;;; Exceptions: throw makes a WASM-EXCEPTION (the WebAssembly.Exception of
;;;; JavaScript) and throws it with JS-THROW, like any exception of
;;;; JavaScript.  Traps and the overflow of the stack are not caught by the
;;;; handlers of WebAssembly (*WASM-UNCATCHABLE*).

(defpackage :clairn/js/wasm-exec
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:+nan+ #:double-bits #:finite-p #:float32-bits-to-double #:infinite-p #:js-fround
                #:make-double-from-bits #:nan-p)
  (:import-from :clairn/js/numconv #:integer-to-double)
  (:import-from :clairn/js/types #:+no-slots+ #:js-object #:arraybuffer-data #:arraybuffer-detach-key #:code #:intrinsic
                #:js-bigint-value #:js-native-p #:js-object-p #:make-js-bigint
                #:native-data #:wasm-global-value #:wasm-memory-buffer #:wasm-memory-maximum
                #:wasm-table-entries #:wasm-table-maximum)
  (:import-from :clairn/js/objects #:js-throw)
  (:import-from :clairn/js/convert #:norm-int #:norm-number #:to-double #:to-int32)
  (:import-from :clairn/js/function #:apply-vector #:make-error-object
                #:make-js-error-of #:throw-type-error)
  (:import-from :clairn/js/shapes #:make-closed-root-shape #:root-shape)
  (:import-from :clairn/js/iteration #:iterable-to-list)
  (:import-from :clairn/js/builtins-number #:to-bigint)
  (:import-from :clairn/js/builtins-typedarray #:*no-bytes* #:buffer-length #:detach-array-buffer
                #:make-array-buffer-object #:make-byte-block #:ta-bytes)
  (:import-from :clairn/js/wasm-module #:+wasm-max-pages+ #:+wasm-max-table-size+
                #:+wasm-page-size+ #:wasm-code-type #:wasm-data-bytes
                #:wasm-data-memory #:wasm-data-mode #:wasm-data-offset #:wasm-elem-inits
                #:wasm-elem-mode #:wasm-elem-offset #:wasm-elem-table
                #:wasm-import-kind #:wasm-module-codes #:wasm-module-datas #:wasm-module-elems
                #:wasm-module-func-types #:wasm-module-globals #:wasm-module-imports
                #:wasm-module-memories #:wasm-module-start #:wasm-module-tables #:wasm-module-tags
                #:wasm-module-types)
  (:import-from :clairn/js/wasm-types #:float-box-type-p #:deftype-array-p #:deftype-defaults #:deftype-fields
                #:deftype-p #:deftype-packed #:deftype-params #:deftype-results
                #:deftype-struct-p #:deftype-subtype-p #:ref-type-heap #:ref-type-nullable
                #:wasm-heap-top)
  (:export #:+wasm-memory-limit+ #:js-to-wasm-value #:make-wasm-func #:wasm-func-index
           #:wasm-func-js #:wasm-func-p #:wasm-func-type #:wasm-instance-funcs
           #:wasm-func-code #:wasm-func-host #:wasm-func-host-form #:wasm-func-instance #:wasm-func-run
           #:wasm-func-native #:wasm-func-native-later
           #:wasm-instance-elems #:wasm-instance-datas #:wasm-gc-array-data #:wasm-gc-p #:wasm-gc-type
           #:make-wasm-struct #:make-wasm-record #:make-float-box #:wasm-struct-from-vector #:wasm-field
           #:make-wasm-gc-array #:wasm-tag-type #:wasm-exception-of #:wasm-rethrow #:*wasm-uncatchable*
           #:wasm-trap #:wasm-stack-overflow #:wasm-i32 #:wasm-i64 #:wasm-u32 #:wasm-u64
           #:wasm-sign-extend #:wasm-ctz #:wasm-rotl #:wasm-div-s #:wasm-div-u #:wasm-rem-s
           #:wasm-rem-u #:wasm-fneg #:wasm-fabs #:wasm-fcopysign #:wasm-fmin #:wasm-fmax
           #:wasm-fsqrt #:wasm-fint #:wasm-fcmp #:wasm-trunc #:wasm-integer-to-f32
           #:wasm-integer-to-f64 #:wasm-f64-bits #:wasm-bits-f64 #:wasm-any-from-extern
           #:wasm-ref-test #:wasm-pack #:wasm-packed-bits #:wasm-array-data #:wasm-storage-size
           #:wasm-read-elements #:wasm-call-host
           #:wasm-instance-globals #:wasm-instance-memories #:wasm-instance-module
           #:wasm-instance-tables #:wasm-instantiate-module #:wasm-memory-grow
           #:wasm-memory-new-buffer #:wasm-memory-pages #:wasm-table-grow #:wasm-to-js-value
           #:make-wasm-exception-object #:make-wasm-tag-object #:wasm-exception-p
           #:wasm-exception-payload #:wasm-exception-tag #:wasm-instance-tags #:wasm-tag-p
           #:wasm-tag-type)
  ;; Forward declarations: this file calls these first; their definitions are in builtins-wasm.lisp
  ;; (which import them from here).
  (:export #:make-wasm-global-object #:make-wasm-memory-object #:make-wasm-table-object
           #:wasm-exported-function)
  ;; Forward declaration: defined in wasm-compile.lisp, which imports it from here.
  (:export #:wasm-invoke))
(in-package :clairn/js/wasm-exec)

(defstruct wasm-func
  type                                  ; its DEFTYPE
  instance                              ; the WASM-INSTANCE (NIL for a host function)
  code                                  ; WASM-CODE, or NIL for a host function
  host                                  ; the JavaScript function of a host function
  host-form                             ; optional inline JS body for direct calls
  (index 0)                             ; its index where it was made (the name of its JS function)
  (js nil)                              ; the Exported Function, once made
  (run nil)                             ; its code compiled (wasm-compile.lisp), once called
  (native nil)                          ; its code compiled by the Lisp (wasm-native.lisp), once hot
  (native-later nil))                   ; whether that compilation was started on another thread

(defstruct wasm-instance
  module
  (types #())
  (funcs #())                           ; WASM-FUNCs
  (tables #())                          ; JS-WASM-TABLEs
  (memories #())                        ; JS-WASM-MEMORYs
  (globals #())                         ; JS-WASM-GLOBALs
  (tags #())                            ; WASM-TAGs
  (elems #())                           ; the element segments: simple vectors of references
  (datas #()))                          ; the data segments: octet vectors

(defconstant +wasm-memory-limit+ 16384
  "The most pages a memory may have here (1 GiB): beyond, memory.grow fails.")

;;; ---- objects of GC and of the exceptions

(defstruct (wasm-gc (:include js-object) (:constructor nil))
  type)                                ; its DEFTYPE

(defvar *wasm-gc-shape* nil
  "The shape of every WASM-GC: no prototype, no properties, not extensible.")

(declaim (inline gc-shape))
(defun gc-shape ()
  (or *wasm-gc-shape* (setf *wasm-gc-shape* (make-closed-root-shape :null))))

(declaim (inline %make-wasm-gc-array %make-wasm-struct %make-wasm-record
                 make-wasm-gc-array make-wasm-struct make-wasm-record))

;; Arrays always have a vector, even when their length happens to be one.
(defstruct (wasm-gc-array (:include wasm-gc)
                          (:constructor %make-wasm-gc-array (shape slots type data)))
  (data #() :type simple-vector))

(defun make-wasm-gc-array (type data)
  (%make-wasm-gc-array (gc-shape) +no-slots+ type data))

;; Keep the common boxes and pairs in one allocation. A subtype can add
;; fields, so the first two offsets must be independent of the total size.
(defstruct (wasm-struct (:include wasm-gc)
                        (:constructor %make-wasm-struct (shape slots type first)))
  first)

(defun make-wasm-struct (type first)
  (%make-wasm-struct (gc-shape) +no-slots+ type first))

(defstruct (wasm-record (:include wasm-struct)
                        (:constructor %make-wasm-record (shape slots type first second rest)))
  second
  (rest #() :type simple-vector))

(defun make-wasm-record (type first second rest)
  (%make-wasm-record (gc-shape) +no-slots+ type first second rest))

(declaim (inline %make-float-box make-float-box))
(defstruct (float-box (:include wasm-gc)
                      (:constructor %make-float-box (shape slots type value)))
  (value 0d0 :type double-float))

(defun make-float-box (type value)
  (%make-float-box (gc-shape) +no-slots+ type value))

(defun wasm-struct-from-vector (type data)
  (declare (simple-vector data))
  (case (length data)
    (0 (make-wasm-struct type nil))
    (1 (if (float-box-type-p type)
           (make-float-box type (svref data 0))
           (make-wasm-struct type (svref data 0))))
    (t (make-wasm-record type (svref data 0) (svref data 1)
                         (if (= (length data) 2) #() (subseq data 2))))))

(declaim (inline wasm-field (setf wasm-field)))
(defun wasm-field (object i)
  (case i
    (:float (float-box-value object))
    (0 (wasm-struct-first object))
    (1 (wasm-record-second object))
    (t (svref (wasm-record-rest object) (- i 2)))))

(defun (setf wasm-field) (value object i)
  (case i
    (:float (setf (float-box-value object) value))
    (0 (setf (wasm-struct-first object) value))
    (1 (setf (wasm-record-second object) value))
    (t (setf (svref (wasm-record-rest object) (- i 2)) value))))

(defstruct (wasm-tag (:include js-object) (:constructor %make-wasm-tag (shape slots type)))
  ;; a WebAssembly.Tag: TYPE is a DEFTYPE of a function without results
  type)

(defstruct (wasm-exception (:include js-object)
                           (:constructor %make-wasm-exception (shape slots tag payload)))
  ;; a WebAssembly.Exception, or a value of JavaScript caught by WebAssembly
  ;; (TAG :js, PAYLOAD the value alone)
  tag
  (payload #() :type simple-vector))    ; the arguments, values of WebAssembly

(defun make-wasm-tag-object (type &optional (proto (intrinsic :wasm-tag-prototype)))
  (%make-wasm-tag (root-shape proto) +no-slots+ type))

(defun make-wasm-exception-object (tag payload &optional (proto (intrinsic :wasm-exception-prototype)))
  (%make-wasm-exception (root-shape proto) +no-slots+ tag payload))

(defun wasm-exception-of (value)
  "The exnref of the thrown VALUE."
  (if (wasm-exception-p value)
      value
      (%make-wasm-exception (or *wasm-gc-shape*
                                (setf *wasm-gc-shape* (make-closed-root-shape :null)))
                            +no-slots+ :js (vector value))))

(defun wasm-rethrow (exn)
  (if (eq (wasm-exception-tag exn) :js)
      (js-throw (svref (wasm-exception-payload exn) 0))
      (js-throw exn)))

;;; ---- traps

(defvar *wasm-uncatchable* nil
  "The last error thrown by a trap: the handlers of WebAssembly let it pass.")

(defun wasm-trap (message)
  (let ((e (make-error-object (intrinsic :wasm-runtime-error-prototype) message)))
    (setf *wasm-uncatchable* e)
    (js-throw e)))

(defun wasm-stack-overflow ()
  (let ((e (make-js-error-of :range-error "Maximum call stack size exceeded")))
    (setf *wasm-uncatchable* e)
    (js-throw e)))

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

(declaim (inline wasm-fint))
(defun wasm-fint (x kind)
  "ceil, floor, trunc or nearest of the double X."
  (declare (double-float x))
  (if (or (not (finite-p x)) (zerop x) (>= (abs x) 4503599627370496d0))
      x
      (let ((n (ecase kind
                 (:ceil (ceiling x))
                 (:floor (floor x))
                 (:trunc (truncate x))
                 (:nearest (round x)))))
        (declare (type (integer -4503599627370496 4503599627370496) n))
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

(declaim (inline wasm-f64-bits wasm-bits-f64))
(defun wasm-f64-bits (x)
  (multiple-value-bind (hi lo) (double-bits x)
    ;; Sign-extend before shifting so the result stays in signed 64 bits.
    (let ((signed-hi (- (logxor hi #x80000000) #x80000000)))
      (logior (ash signed-hi 32) lo))))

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


;;; ---- references

(defun wasm-any-from-extern (value)
  "any.convert_extern: a number that an i31 represents becomes the i31."
  (cond ((integerp value)
         (if (<= -1073741824 value 1073741823) value (integer-to-double value)))
        ((and (typep value 'double-float)
              (not (nan-p value))
              (<= -1073741824d0 value 1073741823d0)
              (= value (ffloor value))
              (not (and (zerop value) (wasm-sign-bit-p value))))
         (values (truncate value)))
        (t value)))

(defun wasm-ref-test (value heap nullable)
  "Whether the reference VALUE is of the reference type (ref NULLABLE HEAP)."
  (cond ((eq value :null) nullable)
        ((deftype-p heap)
         (cond ((wasm-gc-p value) (deftype-subtype-p (wasm-gc-type value) heap))
               ((wasm-func-p value) (deftype-subtype-p (wasm-func-type value) heap))
               (t nil)))
        (t (case heap
             ((:any :extern :exn) t)
             (:func (wasm-func-p value))
             (:eq (or (integerp value) (wasm-gc-p value)))
             (:i31 (integerp value))
             (:struct (and (wasm-gc-p value) (deftype-struct-p (wasm-gc-type value))))
             (:array (and (wasm-gc-p value) (deftype-array-p (wasm-gc-type value))))
             (t nil)))))

(declaim (inline wasm-pack))
(defun wasm-pack (value bits)
  "VALUE stored in a field of BITS bits (NIL: not packed)."
  (if bits (ldb (byte bits 0) value) value))

(defun wasm-packed-bits (type index)
  (let ((packed (deftype-packed type)))
    (and packed (svref packed index))))

(defconstant +wasm-max-array-length+ 134217728)

(defun wasm-array-data (n init)
  (when (> n +wasm-max-array-length+)
    (wasm-trap "requested new array is too large"))
  (make-array n :initial-element init))

(defun wasm-storage-size (storage)
  (case storage (:i8 1) (:i16 2) ((:i32 :f32) 4) ((:i64 :f64) 8) (t 16)))

(defun wasm-read-elements (bytes start n storage)
  "N elements of STORAGE read from the octets BYTES at START."
  (let ((size (wasm-storage-size storage))
        (v (make-array n)))
    (dotimes (i n v)
      (let* ((at (+ start (* i size)))
             (u (let ((x 0))
                  (dotimes (k size x)
                    (setf x (logior x (ash (aref bytes (+ at k)) (* 8 k))))))))
        (setf (svref v i)
              (case storage
                (:i32 (wasm-i32 u))
                (:i64 (wasm-i64 u))
                (:f32 (float32-bits-to-double u))
                (:f64 (wasm-bits-f64 u))
                (t u)))))))

;;; ---- values between JavaScript and WebAssembly

(defun wasm-type-error ()
  (throw-type-error "type incompatibility when transforming from/to JS"))

(defun js-to-wasm-value (type value)
  "ToWebAssemblyValue."
  (case type
    (:i32 (to-int32 value))
    (:i64 (wasm-i64 (js-bigint-value (to-bigint value))))
    (:f32 (js-fround (to-double value)))
    (:f64 (to-double value))
    (:v128 (wasm-type-error))
    (:externref value)
    (t
     (let ((heap (ref-type-heap type)))
       (if (eq value :null)
           (if (ref-type-nullable type) :null (wasm-type-error))
           (let ((v (case (wasm-heap-top heap)
                      (:func (if (and (js-native-p value) (wasm-func-p (native-data value)))
                                 (native-data value)
                                 (wasm-type-error)))
                      (:any (wasm-any-from-extern value))
                      (:extern value)
                      (t (wasm-type-error)))))
             (unless (wasm-ref-test v heap nil) (wasm-type-error))
             v))))))

(defun wasm-to-js-value (type value)
  "ToJSValue."
  (case type
    (:i32 (norm-int value))
    (:i64 (make-js-bigint value))
    ((:f32 :f64) (norm-number value))
    (:v128 (wasm-type-error))
    (t (cond ((eq value :null) :null)
             ((wasm-func-p value) (wasm-exported-function value))
             ((eq (wasm-heap-top (ref-type-heap type)) :exn) (wasm-type-error))
             (t value)))))

(defun wasm-call-host (func args)
  "Call the host function FUNC with ARGS (values of WebAssembly): the list of its results."
  (let* ((type (wasm-func-type func))
         (params (deftype-params type))
         (results (deftype-results type))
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

;;; ---- instantiation

(defun wasm-eval-const (expr inst)
  (let ((stack '()))
    (dolist (op expr (car stack))
      (let ((x (cdr op)))
        (case (car op)
          ((#x41 #x42 #x43 #x44) (push x stack))
          (#x23 (push (wasm-global-value (svref (wasm-instance-globals inst) x)) stack))
          (#xD0 (push :null stack))
          (#xD2 (push (svref (wasm-instance-funcs inst) x) stack))
          (#x100 (let* ((n (length (deftype-fields x)))
                        (data (make-array n)))
                   (loop for i from (1- n) downto 0
                         do (setf (svref data i) (wasm-pack (pop stack) (wasm-packed-bits x i))))
                   (push (wasm-struct-from-vector x data) stack)))
          (#x101 (push (wasm-struct-from-vector x (deftype-defaults x)) stack))
          (#x106 (let  ((n (wasm-u32 (pop stack)))
                        (init (wasm-pack (pop stack) (wasm-packed-bits x 0))))
                   (push (make-wasm-gc-array x (wasm-array-data n init)) stack)))
          (#x107 (let ((n (wasm-u32 (pop stack))))
                   (push (make-wasm-gc-array x (wasm-array-data n (svref (deftype-defaults x) 0))) stack)))
          (#x108 (let* ((type (car x))
                        (n (cdr x))
                        (bits (wasm-packed-bits type 0))
                        (data (make-array n)))
                   (loop for i from (1- n) downto 0
                         do (setf (svref data i) (wasm-pack (pop stack) bits)))
                   (push (make-wasm-gc-array type data) stack)))
          (#x11A (push (wasm-any-from-extern (pop stack)) stack))
          (#x11B nil)
          (#x11C (push (wasm-sign-extend (pop stack) 31) stack))
          (t (let ((b (pop stack)) (a (pop stack)))
               (push (ecase (car op)
                       (#x6A (wasm-i32 (+ a b))) (#x6B (wasm-i32 (- a b))) (#x6C (wasm-i32 (* a b)))
                       (#x7C (wasm-i64 (+ a b))) (#x7D (wasm-i64 (- a b))) (#x7E (wasm-i64 (* a b))))
                     stack))))))))

(defun wasm-instantiate-module (module externs)
  "Instantiate the WASM-MODULE with EXTERNS, a vector of the resolved imports
 (a WASM-FUNC, JS-WASM-TABLE, JS-WASM-MEMORY, JS-WASM-GLOBAL or WASM-TAG
each), and run its start function: the WASM-INSTANCE.  Traps (a
RuntimeError) when a segment is out of bounds."
  (let* ((imports (wasm-module-imports module))
         (inst (make-wasm-instance :module module :types (wasm-module-types module)))
         (func-types (wasm-module-func-types module))
         (funcs (make-array (length func-types)))
         (tables (make-array (length (wasm-module-tables module))))
         (memories (make-array (length (wasm-module-memories module))))
         (globals (make-array (length (wasm-module-globals module))))
         (tags (make-array (length (wasm-module-tags module))))
         (nf 0) (nt 0) (nm 0) (ng 0) (ntag 0))
    (setf (wasm-instance-funcs inst) funcs
          (wasm-instance-tables inst) tables
          (wasm-instance-memories inst) memories
          (wasm-instance-globals inst) globals
          (wasm-instance-tags inst) tags)
    (loop for import across imports
          for extern across externs
          do (ecase (wasm-import-kind import)
               (:function (setf (svref funcs nf) extern) (incf nf))
               (:table (setf (svref tables nt) extern) (incf nt))
               (:memory (setf (svref memories nm) extern) (incf nm))
               (:global (setf (svref globals ng) extern) (incf ng))
               (:tag (setf (svref tags ntag) extern) (incf ntag))))
    (loop for c across (wasm-module-codes module)
          do (setf (svref funcs nf)
                   (make-wasm-func :type (wasm-code-type c) :instance inst :code c :index nf))
             (incf nf))
    (loop for i from ntag below (length tags)
          do (setf (svref tags i) (make-wasm-tag-object (svref (wasm-module-tags module) i))))
    (loop for i from ng below (length globals)
          do (destructuring-bind (type mutable init) (aref (wasm-module-globals module) i)
               (setf (svref globals i)
                     (make-wasm-global-object type mutable (wasm-eval-const init inst)))))
    (loop for i from nt below (length tables)
          do (destructuring-bind (type min max init) (aref (wasm-module-tables module) i)
               (setf (svref tables i)
                     (make-wasm-table-object type min max (if init (wasm-eval-const init inst) :null)))))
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
