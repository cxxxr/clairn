;;;; Built-ins: ArrayBuffer, the typed arrays, DataView, structuredClone,
;;;; TextEncoder/TextDecoder, atob/btoa.
;;;;
;;;; The bytes of an ArrayBuffer are a (simple-array (unsigned-byte 8) (*))
;;;; whose length is the byte length of the buffer; resizing replaces the
;;;; vector and detaching installs an empty one, so the vector is fetched
;;;; from the buffer at every access.  Elements are little-endian.

(defpackage :clairn/js/builtins-typedarray
  (:use :cl :clairn/util)
  (:import-from :clairn/encoding #:get-encoding #:make-stream-decoder #:stream-decode
                #:stream-decoder-reset)
  (:import-from :clairn/js/float #:+-infinity+ #:+infinity+ #:+nan+ #:double-bits
                #:double-to-float32-bits #:infinite-p #:make-double-from-bits #:minus-zero-p
                #:nan-p)
  (:import-from :clairn/js/unicode #:combine-surrogates #:high-surrogate-code-p
                #:lisp-string-to-utf16 #:low-surrogate-code-p #:surrogate-code-p
                #:utf16-to-lisp-string #:utf8-decode-to-utf16 #:utf8-decode-to-utf16-lenient
                #:utf8-encode-utf16)
  (:import-from :clairn/js/numconv #:string-to-js-bigint #:string-to-js-number)
  (:import-from :clairn/js/types #:*realm* #:*symbol-iterator* #:*symbol-species*
                #:*symbol-to-string-tag* #:+attr-accessor+ #:+attr-configurable+ #:+attr-hidden+
                #:+attr-none+ #:+attr-writable+ #:+no-slots+ #:accessor-descriptor-p
                #:accessor-setter #:arraybuffer-data #:arraybuffer-detach-key
                #:arraybuffer-detached #:arraybuffer-max-length #:arraybuffer-shared #:code
                #:dataview-buffer #:dataview-length #:dataview-offset #:date-time
                #:desc-configurable #:desc-enumerable #:desc-value #:desc-writable #:error-stack
                #:host-object-p #:intern-key #:intrinsic #:js-arguments-p #:js-array-length
                #:js-array-p #:js-arraybuffer-p #:js-bigint-p #:js-bigint-value #:js-dataview-p
                #:js-date-p #:js-error-p #:js-finalization-registry-p #:js-function-p
                #:js-generator-p #:js-iterator-object-p #:js-map-p #:js-module-namespace-p
                #:js-object #:js-object-p #:js-promise-p #:js-proxy-p #:js-regexp-p #:js-set-p
                #:js-string-p #:js-symbol-p #:js-typed-array-p #:js-wasm-global-p
                #:js-wasm-instance-p #:js-wasm-memory-p #:js-wasm-module-p #:js-wasm-table-p
                #:js-weakmap-p #:js-weakref-p #:js-weakset-p #:js-wrapper-p #:key #:make-descriptor
                #:make-js-arraybuffer #:make-js-bigint #:make-js-dataview #:make-js-typed-array
                #:make-vtable #:obj-elements #:obj-shape #:obj-slots #:pkey-name #:present-p
                #:realm #:realm-array-prototype #:realm-bigint-prototype #:realm-boolean-prototype
                #:realm-error-prototype #:realm-eval-error-prototype #:realm-global #:realm-hooks
                #:realm-number-prototype #:realm-object-prototype #:realm-range-error-prototype
                #:realm-reference-error-prototype #:realm-syntax-error-prototype
                #:realm-type-error-prototype #:realm-uri-error-prototype #:regexp-flags
                #:regexp-source #:shape #:shape-proto #:source #:ta-buffer #:ta-kind #:ta-length
                #:ta-offset #:ta-shift #:ta-simple #:wasm-module-object-module #:wrapper-value)
  (:import-from :clairn/js/shapes #:add-property #:array-dense-p #:get-slot-value #:info-index
                #:make-array-object #:make-object #:put #:root-shape #:shape-lookup)
  (:import-from :clairn/js/objects #:%call #:call-getter #:call0 #:call1 #:call2 #:call3
                #:callable-p #:constructor-p #:create-data-property #:define-data-property
                #:descriptor-from #:get-method #:has-own-property #:js-get #:js-get-prototype-of
                #:js-has-property #:js-put #:js-set #:js-throw #:ordinary-define-own-property
                #:ordinary-delete #:ordinary-own #:ordinary-own-keys #:ordinary-prevent-extensions
                #:own-enumerable-string-keys #:own-property #:set-on-receiver)
  (:import-from :clairn/js/convert #:char-string #:display #:double-to-int32 #:flat #:get-value #:js-strict-equal
                #:length-of #:make-wrapper #:norm-int #:norm-number #:relative-index
                #:same-value-zero #:to-double #:to-index #:to-integer-or-infinity #:to-number
                #:to-object #:to-primitive #:to-string #:truthy)
  (:import-from :clairn/js/function #:&argc #:&args #:construct-vector #:defgetter #:defnative
                #:error-stack-string #:get-prototype-from-constructor #:make-error-object
                #:make-native-constructor #:make-native-function #:native #:species-constructor
                #:throw-range-error #:throw-syntax-error #:throw-type-error #:with-call-depth)
  (:import-from :clairn/js/iteration #:array-iteration-pristine-p #:get-iterator-from-method
                #:iterable-to-list #:iterator-step)
  (:import-from :clairn/js/exotics #:make-string-wrapper)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:import-from :clairn/js/compile-core #:label)
  (:import-from :clairn/js/compile-expr #:typed-array-get #:typed-array-set)
  (:import-from :clairn/js/builtins-object #:object-to-string)
  (:import-from :clairn/js/builtins-iterator #:make-array-iterator #:typed-array-length-or-throw)
  (:export #:*no-bytes* #:*structured-clone-for-storage* #:buffer-length #:buffer-source-bytes
           #:detach-array-buffer #:make-array-buffer #:make-array-buffer-object #:make-byte-block
           #:make-typed-array #:make-uint8-array #:structured-clone #:ta-bytes)
  ;; Forward declarations: this file calls these first; their definitions are in builtins-wasm.lisp
  ;; (which import them from here).
  (:export #:wasm-new-module-object))
(in-package :clairn/js/builtins-typedarray)

(deftype ta-bytes () '(simple-array (unsigned-byte 8) (*)))

(defconstant +max-buffer-length+ 536870000
  "The largest byte length of an ArrayBuffer (a fixnum on every implementation).")

(defvar *no-bytes* (make-array 0 :element-type '(unsigned-byte 8)))

(defun make-byte-block (n)
  "CreateByteDataBlock."
  (when (> n +max-buffer-length+)
    (throw-range-error "Array buffer allocation failed"))
  (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun copy-bytes (from from-start to to-start count)
  "Copy COUNT bytes; the vectors may be the same and the regions overlap."
  (declare (optimize speed) (type ta-bytes from to) (fixnum from-start to-start count))
  (if (and (eq from to) (< from-start to-start))
      (loop for i of-type fixnum from (1- count) downto 0
            do (setf (aref to (+ to-start i)) (aref from (+ from-start i))))
      (dotimes (i count)
        (setf (aref to (+ to-start i)) (aref from (+ from-start i)))))
  to)

;;; ---- element kinds

(defun kind-shift (kind)
  "log2 of the element size."
  (ecase kind
    ((:int8 :uint8 :uint8c) 0)
    ((:int16 :uint16 :float16) 1)
    ((:int32 :uint32 :float32) 2)
    ((:float64 :bigint64 :biguint64) 3)))

(defmacro bigint-kind-p (kind)
  (let ((k (gensym)))
    `(let ((,k ,kind)) (or (eq ,k :bigint64) (eq ,k :biguint64)))))

(defun kind-name (kind)
  (ecase kind
    (:int8 "Int8Array") (:uint8 "Uint8Array") (:uint8c "Uint8ClampedArray")
    (:int16 "Int16Array") (:uint16 "Uint16Array") (:int32 "Int32Array")
    (:uint32 "Uint32Array") (:float32 "Float32Array") (:float64 "Float64Array")
    (:bigint64 "BigInt64Array") (:biguint64 "BigUint64Array") (:float16 "Float16Array")))

(defun kind-prototype-key (kind)
  (ecase kind
    (:int8 :int8array-prototype) (:uint8 :uint8array-prototype)
    (:uint8c :uint8clampedarray-prototype)
    (:int16 :int16array-prototype) (:uint16 :uint16array-prototype)
    (:int32 :int32array-prototype) (:uint32 :uint32array-prototype)
    (:float32 :float32array-prototype) (:float64 :float64array-prototype)
    (:bigint64 :bigint64array-prototype) (:biguint64 :biguint64array-prototype)
    (:float16 :float16array-prototype)))

(defun kind-constructor-key (kind)
  (ecase kind
    (:int8 :int8array) (:uint8 :uint8array) (:uint8c :uint8clampedarray)
    (:int16 :int16array) (:uint16 :uint16array) (:int32 :int32array)
    (:uint32 :uint32array) (:float32 :float32array) (:float64 :float64array)
    (:bigint64 :bigint64array) (:biguint64 :biguint64array) (:float16 :float16array)))

(defvar *typed-array-kinds*
  '(:int8 :uint8 :uint8c :int16 :uint16 :int32 :uint32 :float16 :float32 :float64
    :bigint64 :biguint64))

;;; ---- conversions of the values to store

(defun ta-to-bigint (value)
  "ToBigInt: a JS-BIGINT."
  (let ((p (to-primitive value :number)))
    (cond ((js-bigint-p p) p)
          ((eq p t) (make-js-bigint 1))
          ((eq p nil) (make-js-bigint 0))
          ((js-string-p p)
           (let ((n (string-to-js-bigint (flat p))))
             (if n
                 (make-js-bigint n)
                 (throw-syntax-error "Cannot convert ~A to a BigInt" (display p)))))
          (t (throw-type-error "Cannot convert ~A to a BigInt" (display p))))))

(defun ta-convert-value (kind value)
  "ToBigInt or ToNumber of VALUE, as an element of KIND wants."
  (if (bigint-kind-p kind) (ta-to-bigint value) (to-number value)))

(defun %clamp-uint8 (v)
  (if (typep v 'fixnum)
      (cond ((< v 0) 0) ((> v 255) 255) (t v))
      (let ((x v))
        (declare (double-float x))
        (cond ((nan-p x) 0)
              ((<= x 0d0) 0)
              ((>= x 255d0) 255)
              (t (multiple-value-bind (f d) (floor x)
                   (declare (fixnum f) (double-float d))
                   (cond ((< d 0.5d0) f)
                         ((> d 0.5d0) (1+ f))
                         ((evenp f) f)
                         (t (1+ f)))))))))

(defun %float32-from-halves (hi lo)
  "The double of the IEEE 754 single whose high and low 16 bits are HI and LO."
  (declare (optimize speed) (type (integer 0 65535) hi lo))
  (let ((negative (>= hi #x8000))
        (expo (logand (ash hi -7) 255))
        (m (logior (ash (logand hi 127) 16) lo)))
    (declare (fixnum expo m))
    (cond ((= expo 255)
           (cond ((/= m 0) +nan+) (negative +-infinity+) (t +infinity+)))
          ((= expo 0)
           (if (= m 0)
               (if negative -0d0 0d0)
               (let ((d (scale-float (float m 1d0) -149)))
                 (if negative (- d) d))))
          (t
           (let ((d (scale-float (float (+ m #x800000) 1d0) (- expo 150))))
             (if negative (- d) d))))))

(defun double-to-float16-bits (x)
  "The IEEE 754 half nearest to the double X (ties to even), as its 16 bits."
  (declare (double-float x))
  (cond ((nan-p x) #x7E00)
        ((infinite-p x) (if (plusp x) #x7C00 #xFC00))
        (t
         (multiple-value-bind (f e s) (integer-decode-float x)
           (let ((sign (if (minusp s) #x8000 0)))
             (if (zerop f)
                 sign
                 (let* ((n (integer-length f))
                        (top (+ e n -1))
                        (drop (if (>= top -14) (- n 11) (- (+ e 24))))
                        (m (cond ((<= drop 0) (ash f (- drop)))
                                 ((> drop (+ n 1)) 0)
                                 (t
                                  (let* ((q (ash f (- drop)))
                                         (r (- f (ash q drop)))
                                         (half (ash 1 (1- drop))))
                                    (if (or (> r half) (and (= r half) (oddp q)))
                                        (1+ q)
                                        q))))))
                   (cond ((< top -14) (+ sign m))
                         (t
                          (when (= m #x800)
                            (setf m #x400 top (1+ top)))
                          (if (> top 15)
                              (+ sign #x7C00)
                              (+ sign (* (+ top 15) #x400) (- m #x400))))))))))))

(defun float16-bits-to-double (bits)
  (let ((negative (>= bits #x8000))
        (expo (logand (ash bits -10) 31))
        (m (logand bits #x3FF)))
    (cond ((= expo 31)
           (cond ((/= m 0) +nan+) (negative +-infinity+) (t +infinity+)))
          ((and (= expo 0) (= m 0)) (if negative -0d0 0d0))
          (t
           (let ((d (if (= expo 0)
                        (scale-float (float m 1d0) -24)
                        (scale-float (float (+ m #x400) 1d0) (- expo 25)))))
             (if negative (- d) d))))))

;;; ---- reading and writing the bytes of an element
;;;
;;; 32-bit integers are assembled from two 16-bit halves so that no bignum is
;;; made where fixnums have 30 bits; a value outside the smi range becomes a
;;; double directly.

(defmacro %bytes-ref-body (kind data pos)
  `(macrolet ((b (i) `(aref ,',data (+ ,',pos ,i)))
              (u16 (i) `(logior (b ,i) (ash (b ,(1+ i)) 8)))
              (u32 (i) `(logior (b ,i) (ash (b ,(+ i 1)) 8) (ash (b ,(+ i 2)) 16)
                                (ash (b ,(+ i 3)) 24))))
     (case ,kind
       (:uint8 (b 0))
       (:int32
        (let ((lo (u16 0)) (hi (u16 2)))
          (declare (type (integer 0 65535) lo hi))
          (cond ((< hi #x2000) (logior (ash hi 16) lo))
                ((>= hi #xE000) (logior (ash (- hi #x10000) 16) lo))
                (t (+ (* (float (if (>= hi #x8000) (- hi #x10000) hi) 1d0) 65536d0)
                      (float lo 1d0))))))
       (:float64 (make-double-from-bits (u32 4) (u32 0)))
       (:uint8c (b 0))
       (:int8 (let ((v (b 0))) (if (>= v 128) (- v 256) v)))
       (:int16 (let ((v (u16 0))) (if (>= v #x8000) (- v #x10000) v)))
       (:uint16 (u16 0))
       (:uint32
        (let ((lo (u16 0)) (hi (u16 2)))
          (declare (type (integer 0 65535) lo hi))
          (if (< hi #x2000)
              (logior (ash hi 16) lo)
              (+ (* (float hi 1d0) 65536d0) (float lo 1d0)))))
       (:float32 (%float32-from-halves (u16 2) (u16 0)))
       (:bigint64
        (let ((v (logior (u32 0) (ash (u32 4) 32))))
          (make-js-bigint (if (>= v #x8000000000000000) (- v #x10000000000000000) v))))
       (:biguint64 (make-js-bigint (logior (u32 0) (ash (u32 4) 32))))
       (t (float16-bits-to-double (u16 0))))))

(declaim (inline %number-to-integer))
(defun %number-to-integer (v)
  "The JavaScript number V as an integer with the low 32 bits of ToInt32."
  (if (typep v 'fixnum) v (double-to-int32 v)))

;;; Storing a single.  DOUBLE-TO-FLOAT32-BITS computes with bignums where
;;; fixnums are narrower than 54 bits; for the normal numbers the bytes are
;;; derived here from DECODE-FLOAT with fixnums and doubles only (about twice
;;; as fast on clysm; the same for doubles is not faster than DOUBLE-BITS).

(defun store-float32-by-decoding (data pos x)
  "Store the IEEE 754 single nearest to the double X at POS of DATA when
that is a normal number or an overflow, and return true; otherwise do
nothing and return false."
  (declare (optimize speed) (type ta-bytes data) (type index pos) (double-float x))
  (let ((a (abs x)))
    (declare (double-float a))
    ;; from the least normalized single up
    (when (and (>= a 1.1754943508222875d-38) (<= a most-positive-double-float))
      (multiple-value-bind (sig e) (decode-float a)
        (declare (double-float sig) (fixnum e))
        ;; 24 bits, rounding to nearest, ties to even (ROUND does that)
        (let ((m (round (* sig 16777216d0)))
              (sign (if (< x 0d0) #x8000 0)))
          (declare (fixnum m sign))
          (when (= m #x1000000)
            (setf m #x800000 e (1+ e)))
          (let* ((biased (+ e 126))
                 (fraction (- m #x800000))
                 (hi (if (>= biased 255)
                         (logior sign #x7F80)
                         (logior sign (ash biased 7) (ash fraction -16))))
                 (lo (if (>= biased 255) 0 (logand fraction #xFFFF))))
            (declare (fixnum biased fraction hi lo))
            (setf (aref data pos) (logand lo #xFF)
                  (aref data (+ pos 1)) (ash lo -8)
                  (aref data (+ pos 2)) (logand hi #xFF)
                  (aref data (+ pos 3)) (ash hi -8))
            t))))))

(defmacro %bytes-set-body (kind data pos value)
  "VALUE is a JavaScript number, or a JS-BIGINT for the BigInt kinds."
  `(macrolet ((b (i) `(aref ,',data (+ ,',pos ,i)))
              (put16 (i form)
                `(let ((n ,form))
                   (setf (b ,i) (logand n #xFF)
                         (b ,(1+ i)) (logand (ash n -8) #xFF))))
              (put32 (i form)
                ;; two 16-bit halves first: N may be a bignum
                `(let* ((n ,form)
                        (lo (logand n #xFFFF))
                        (hi (logand (ash n -16) #xFFFF)))
                   (declare (type (integer 0 65535) lo hi))
                   (setf (b ,i) (logand lo #xFF)
                         (b ,(+ i 1)) (ash lo -8)
                         (b ,(+ i 2)) (logand hi #xFF)
                         (b ,(+ i 3)) (ash hi -8)))))
     (let ((v ,value))
       (case ,kind
         ((:uint8 :int8) (setf (b 0) (logand (%number-to-integer v) #xFF)))
         ((:int32 :uint32) (put32 0 (%number-to-integer v)))
         (:float64
          (multiple-value-bind (hi lo)
              (double-bits (if (typep v 'double-float) v (float (the fixnum v) 1d0)))
            (put32 0 lo)
            (put32 4 hi)))
         (:uint8c (setf (b 0) (%clamp-uint8 v)))
         ((:int16 :uint16) (put16 0 (%number-to-integer v)))
         (:float32
          (let ((x (if (typep v 'double-float) v (float (the fixnum v) 1d0))))
            (unless (store-float32-by-decoding ,data ,pos x)
              (put32 0 (double-to-float32-bits x)))))
         ((:bigint64 :biguint64)
          (let ((n (js-bigint-value v)))
            (put32 0 (ldb (byte 32 0) n))
            (put32 4 (ldb (byte 32 32) n))))
         (t (put16 0 (double-to-float16-bits
                      (if (typep v 'double-float) v (float (the fixnum v) 1d0))))))
       nil)))

(defun bytes-ref (kind data pos)
  "The element of KIND whose bytes start at POS of DATA, as a JavaScript value."
  (declare (optimize speed) (type ta-bytes data) (type index pos))
  (%bytes-ref-body kind data pos))

(defun bytes-set (kind data pos value)
  "Store VALUE (already converted: see TA-CONVERT-VALUE) at POS of DATA."
  (declare (optimize speed) (type ta-bytes data) (type index pos))
  (%bytes-set-body kind data pos value))

;;; ---- buffers

(defun make-array-buffer-object (proto data &optional max-length)
  (make-js-arraybuffer :shape (root-shape proto) :slots +no-slots+
                       :data data :max-length max-length))

(defun make-array-buffer (bytes)
  "A new ArrayBuffer of the current realm that owns the octet vector BYTES
 (or, for an integer, that many zero bytes).  For the embedder."
  (make-array-buffer-object
   (intrinsic :arraybuffer-prototype)
   (cond ((integerp bytes) (make-byte-block bytes))
         ((typep bytes 'ta-bytes) bytes)
         (t (coerce bytes 'ta-bytes)))))

(defun detach-array-buffer (buffer &optional key)
  "DetachArrayBuffer.  KEY must be the detach key of BUFFER (NIL for an
ordinary ArrayBuffer)."
  (unless (js-arraybuffer-p buffer)
    (throw-type-error "not an ArrayBuffer"))
  (unless (eq key (arraybuffer-detach-key buffer))
    (throw-type-error "Cannot detach an ArrayBuffer that is not transferable"))
  (setf (arraybuffer-data buffer) *no-bytes*
        (arraybuffer-detached buffer) t)
  :null)

(declaim (inline buffer-length))
(defun buffer-length (buffer)
  (length (the ta-bytes (arraybuffer-data buffer))))

;;; ---- typed array objects

(defun ta-len (ta)
  "The current length (in elements) of the typed array TA, or NIL when its
buffer is detached or TA is out of bounds."
  (let* ((buffer (ta-buffer ta))
         (blen (buffer-length buffer))
         (offset (ta-offset ta))
         (length (ta-length ta)))
    (cond ((arraybuffer-detached buffer) nil)
          (length (if (> (+ offset (ash length (ta-shift ta))) blen) nil length))
          ((> offset blen) nil)
          (t (ash (- blen offset) (- (ta-shift ta)))))))

(defun typed-array-length-or-throw (ta)
  (or (ta-len ta)
      (throw-type-error "Cannot perform the operation on a detached or out-of-bounds typed array")))

(defun validate-typed-array (value)
  "ValidateTypedArray: the current length of the typed array VALUE."
  (unless (js-typed-array-p value)
    (throw-type-error "this is not a typed array"))
  (typed-array-length-or-throw value))

(defun typed-array-get-slow (ta index)
  (let ((len (ta-len ta)))
    (if (and len (<= 0 index) (< index len))
        (bytes-ref (ta-kind ta) (arraybuffer-data (ta-buffer ta))
                   (+ (ta-offset ta) (ash index (ta-shift ta))))
        :undefined)))

(defun typed-array-get (ta index)
  "TA[INDEX] for a fixnum INDEX: the element, or :undefined out of bounds."
  (declare (optimize speed) (fixnum index))
  (if (ta-simple ta)
      (if (and (<= 0 index) (< index (the fixnum (ta-length ta))))
          (let* ((data (arraybuffer-data (ta-buffer ta)))
                 (shift (ta-shift ta))
                 (pos (+ (the index (ta-offset ta)) (the index (ash index shift)))))
            (declare (type ta-bytes data) (type (integer 0 3) shift) (type index pos))
            (if (<= (+ pos (the fixnum (ash 1 shift))) (length data))
                (%bytes-ref-body (ta-kind ta) data pos)
                :undefined))            ; detached
          :undefined)
      (typed-array-get-slow ta index)))

(defun typed-array-store-slow (ta index v)
  (let ((len (ta-len ta)))
    (when (and len (<= 0 index) (< index len))
      (bytes-set (ta-kind ta) (arraybuffer-data (ta-buffer ta))
                 (+ (ta-offset ta) (ash index (ta-shift ta)))
                 v))))

(defun typed-array-set (ta index value)
  "TA[INDEX] = VALUE for a fixnum INDEX (TypedArraySetElement): converts
VALUE, stores it when INDEX is in bounds, returns VALUE."
  (declare (optimize speed) (fixnum index))
  (let* ((kind (ta-kind ta))
         (v (if (and (numberp value) (not (bigint-kind-p kind)))
                value
                (ta-convert-value kind value))))
    ;; the conversion may have detached or resized the buffer
    (if (ta-simple ta)
        (when (and (<= 0 index) (< index (the fixnum (ta-length ta))))
          (let* ((data (arraybuffer-data (ta-buffer ta)))
                 (shift (ta-shift ta))
                 (pos (+ (the index (ta-offset ta)) (the index (ash index shift)))))
            (declare (type ta-bytes data) (type (integer 0 3) shift) (type index pos))
            (when (<= (+ pos (the fixnum (ash 1 shift))) (length data))
              (%bytes-set-body kind data pos v))))
        (typed-array-store-slow ta index v))
    value))

(defun ta-ref (ta index)
  "Get(TA, INDEX) for any integer INDEX."
  (if (typep index 'index) (typed-array-get ta index) :undefined))

(defun ta-put (ta index value)
  "Set(TA, INDEX, VALUE, true) for any integer INDEX."
  (if (typep index 'index)
      (typed-array-set ta index value)
      (ta-convert-value (ta-kind ta) value)))

;;; ---- the integer-indexed exotic object
;;;
;;; The keys reaching the vtable are integers (canonical array indices),
;;; PKEYs and symbols.  A PKEY whose name is a canonical numeric string
;;; ("-0", "1.5", "Infinity", "4294967295" ...) is a numeric key that is
;;; never a valid index.

(defvar *canonical-numeric-keys* (make-hash-table :test 'eq)
  "PKEY -> :yes or :no, for the names that start like a number.")

(defun numeric-pkey-slow (key)
  (let ((known (gethash key *canonical-numeric-keys*)))
    (if known
        (eq known :yes)
        (let* ((name (pkey-name key))
               (yes (or (string= name "-0")
                        (let ((n (string-to-js-number name)))
                          (string= (to-string n) name)))))
          (when (> (hash-table-count *canonical-numeric-keys*) 4096)
            (clrhash *canonical-numeric-keys*))
          (setf (gethash key *canonical-numeric-keys*) (if yes :yes :no))
          yes))))

(declaim (inline numeric-pkey-p))
(defun numeric-pkey-p (key)
  "True when the PKEY or symbol KEY is a CanonicalNumericIndexString."
  (let ((name (pkey-name key)))
    (and (stringp name)
         (> (length name) 0)
         (let ((c (char name 0)))
           (or (char<= #\0 c #\9) (char= c #\-) (char= c #\I) (char= c #\N)))
         (not (js-symbol-p key))
         (numeric-pkey-slow key))))

(defun ta-valid-index-p (ta key)
  "IsValidIntegerIndex for a numeric KEY (an integer or a numeric PKEY)."
  (and (typep key 'index)
       (let ((len (ta-len ta)))
         (and len (< key len)))))

(defun ta-vt-get-own-property (o key)
  (cond ((integerp key)
         (let ((v (ta-ref o key)))
           (if (eq v :undefined)
               nil
               (make-descriptor :value v :writable t :enumerable t :configurable t))))
        ((numeric-pkey-p key) nil)
        (t (multiple-value-bind (value attrs) (ordinary-own o key)
             (and attrs (descriptor-from value attrs))))))

(defun ta-vt-has-property (o key)
  (cond ((integerp key) (ta-valid-index-p o key))
        ((numeric-pkey-p key) nil)
        ((>= (shape-lookup (obj-shape o) key) 0) t)
        (t (let ((p (shape-proto (obj-shape o))))
             (and (not (eq p :null)) (js-has-property p key))))))

(defun ta-vt-define-own-property (o key desc)
  (cond ((or (integerp key) (numeric-pkey-p key))
         (cond ((not (ta-valid-index-p o key)) nil)
               ((and (present-p (desc-configurable desc)) (not (desc-configurable desc))) nil)
               ((and (present-p (desc-enumerable desc)) (not (desc-enumerable desc))) nil)
               ((accessor-descriptor-p desc) nil)
               ((and (present-p (desc-writable desc)) (not (desc-writable desc))) nil)
               (t (when (present-p (desc-value desc))
                    (typed-array-set o key (desc-value desc)))
                  t)))
        (t (ordinary-define-own-property o key desc))))

(defun ta-vt-get (o key receiver)
  (declare (optimize speed))
  (cond ((integerp key) (ta-ref o key))
        ((numeric-pkey-p key) :undefined)
        (t
         (let* ((shape (obj-shape o))
                (info (shape-lookup shape key)))
           (declare (fixnum info))
           (if (>= info 0)
               (let ((v (svref (obj-slots o) (info-index info))))
                 (if (logtest info +attr-accessor+) (call-getter v receiver) v))
               (let ((p (shape-proto shape)))
                 (if (eq p :null) :undefined (js-get p key receiver))))))))

(defun ta-vt-set (o key value receiver)
  (cond ((or (integerp key) (numeric-pkey-p key))
         (cond ((eq o receiver) (ta-put o (if (integerp key) key -1) value) t)
               ((not (ta-valid-index-p o key)) t)
               (t (set-on-receiver receiver key value))))
        (t
         (let* ((shape (obj-shape o))
                (info (shape-lookup shape key)))
           (cond ((< info 0)
                  (let ((p (shape-proto shape)))
                    (if (eq p :null)
                        (set-on-receiver receiver key value)
                        (js-set p key value receiver))))
                 ((logtest info +attr-accessor+)
                  (let ((setter (accessor-setter (svref (obj-slots o) (info-index info)))))
                    (if (eq setter :undefined)
                        nil
                        (progn (call1 setter receiver value) t))))
                 ((not (logtest info +attr-writable+)) nil)
                 ((eq o receiver)
                  (setf (svref (obj-slots o) (info-index info)) value)
                  t)
                 (t (set-on-receiver receiver key value)))))))

(defun ta-vt-delete (o key)
  (cond ((integerp key) (not (ta-valid-index-p o key)))
        ((numeric-pkey-p key) t)
        (t (ordinary-delete o key))))

(defun ta-vt-own-keys (o)
  (nconc (loop for i from 0 below (or (ta-len o) 0) collect i)
         (ordinary-own-keys o)))

(defun ta-vt-prevent-extensions (o)
  ;; false unless IsTypedArrayFixedLength: the elements of the others come and go
  (and (ta-length o)
       (null (arraybuffer-max-length (ta-buffer o)))
       (ordinary-prevent-extensions o)))

(defvar *typed-array-vtable*
  (make-vtable :name "TypedArray"
               :prevent-extensions #'ta-vt-prevent-extensions
               :get-own-property #'ta-vt-get-own-property
               :define-own-property #'ta-vt-define-own-property
               :has-property #'ta-vt-has-property
               :get #'ta-vt-get
               :set #'ta-vt-set
               :delete #'ta-vt-delete
               :own-keys #'ta-vt-own-keys))

(defun make-typed-array-object (kind proto buffer offset length)
  "LENGTH is NIL for a typed array that tracks the length of its buffer."
  (let ((shift (kind-shift kind)))
    (make-js-typed-array :shape (root-shape proto *typed-array-vtable*)
                         :slots +no-slots+
                         :kind kind :buffer buffer :offset offset :length length
                         :byte-length (and length (ash length shift))
                         :shift shift
                         :simple (and length (null (arraybuffer-max-length buffer)) t))))

(defun allocate-typed-array (kind proto length)
  "A new typed array of LENGTH zero elements with its own buffer."
  (when (> length +max-buffer-length+)
    (throw-range-error "Invalid typed array length: ~D" length))
  (let ((data (make-byte-block (ash length (kind-shift kind)))))
    (make-typed-array-object
     kind proto
     (make-array-buffer-object (intrinsic :arraybuffer-prototype) data)
     0 length)))

(defun make-typed-array (kind length)
  "A new typed array of KIND of the current realm.  For the embedder."
  (allocate-typed-array kind (intrinsic (kind-prototype-key kind)) length))

(defun make-uint8-array (bytes)
  "A new Uint8Array over a new buffer that owns the octet vector BYTES."
  (let ((buffer (make-array-buffer bytes)))
    (make-typed-array-object :uint8 (intrinsic :uint8array-prototype) buffer 0
                             (buffer-length buffer))))

(defun typed-array-create-from-constructor (constructor args)
  "TypedArrayCreateFromCtor.  ARGS is a simple vector."
  (let ((new (construct-vector constructor args)))
    (let ((len (validate-typed-array new)))
      (when (and (= (length args) 1) (numberp (svref args 0))
                 (< len (svref args 0)))
        (throw-type-error "The typed array made by the constructor is too short")))
    new))

(defun typed-array-species-create (exemplar args)
  "TypedArraySpeciesCreate."
  (let* ((default (intrinsic (kind-constructor-key (ta-kind exemplar))))
         (constructor (species-constructor exemplar default))
         (result (typed-array-create-from-constructor constructor args)))
    (unless (eq (bigint-kind-p (ta-kind result)) (bigint-kind-p (ta-kind exemplar)))
      (throw-type-error "Cannot mix BigInt and Number typed arrays"))
    result))

(defun typed-array-create-same-type (exemplar length)
  (make-typed-array (ta-kind exemplar) length))

;;; ---- initializing a new typed array

(defun init-typed-array-from-typed-array (kind proto source)
  (let* ((len (or (ta-len source)
                  (throw-type-error "The source typed array is detached or out of bounds")))
         (result (allocate-typed-array kind proto len))
         (source-kind (ta-kind source))
         (from (arraybuffer-data (ta-buffer source)))
         (to (arraybuffer-data (ta-buffer result)))
         (offset (ta-offset source)))
    (cond ((eq kind source-kind)
           (copy-bytes from offset to 0 (ash len (ta-shift source))))
          ((not (eq (bigint-kind-p kind) (bigint-kind-p source-kind)))
           (throw-type-error "Cannot mix BigInt and Number typed arrays"))
          (t
           (let ((source-shift (ta-shift source))
                 (shift (ta-shift result)))
             (dotimes (i len)
               (bytes-set kind to (ash i shift)
                          (bytes-ref source-kind from (+ offset (ash i source-shift))))))))
    result))

(defun init-typed-array-from-buffer (kind proto buffer byte-offset length)
  (let* ((shift (kind-shift kind))
         (size (ash 1 shift))
         (offset (to-index byte-offset))
         (fixed (null (arraybuffer-max-length buffer)))
         (new-length nil))
    (unless (= 0 (mod offset size))
      (throw-range-error "Start offset of ~A should be a multiple of ~D" (kind-name kind) size))
    (unless (eq length :undefined)
      (setf new-length (to-index length)))
    (when (arraybuffer-detached buffer)
      (throw-type-error "Cannot make a typed array on a detached ArrayBuffer"))
    (let ((blen (buffer-length buffer)))
      (cond ((and (eq length :undefined) (not fixed))
             (when (> offset blen)
               (throw-range-error "Start offset ~D is outside the bounds of the buffer" offset))
             (make-typed-array-object kind proto buffer offset nil))
            ((eq length :undefined)
             (unless (= 0 (mod blen size))
               (throw-range-error "Byte length of ~A should be a multiple of ~D"
                                  (kind-name kind) size))
             (when (> offset blen)
               (throw-range-error "Start offset ~D is outside the bounds of the buffer" offset))
             (make-typed-array-object kind proto buffer offset (ash (- blen offset) (- shift))))
            (t
             (when (> (+ offset (* new-length size)) blen)
               (throw-range-error "Invalid typed array length: ~D" new-length))
             (make-typed-array-object kind proto buffer offset new-length))))))

(defun init-typed-array-from-values (kind proto values)
  "VALUES is a simple vector."
  (let* ((n (length values))
         (result (allocate-typed-array kind proto n)))
    (dotimes (i n)
      (typed-array-set result i (svref values i)))
    result))

(defun iterator-method-to-vector (object method)
  "The values of the iterator that METHOD makes for OBJECT, as a simple vector."
  (multiple-value-bind (iterator next) (get-iterator-from-method object method)
    (let ((values (make-array 8 :adjustable t :fill-pointer 0)))
      (loop
        (multiple-value-bind (value done) (iterator-step iterator next)
          (when done (return))
          (vector-push-extend value values)))
      (coerce values 'simple-vector))))

(defun string-iteration-pristine-p (method)
  (let ((realm *realm*))
    (and (eq method (intrinsic :string-iterator realm))
         (eq (get-slot-value (intrinsic :string-iterator-prototype realm) (key "next"))
             (intrinsic :string-iterator-next realm)))))

(defun typed-array-from-string (constructor source mapfn this-arg)
  "The built-in iterator of a string has no side effects and the string
cannot change. Count the code points before calling the constructor, then
read them directly instead of keeping a vector of one string per point."
  (declare (simple-string source) (optimize speed))
  (let* ((n (length source))
         (len n)
         (mapping (not (eq mapfn :undefined))))
    (declare (fixnum n len))
    (loop for i of-type fixnum from 1 below n
          when (and (low-surrogate-code-p (char-code (schar source i)))
                    (high-surrogate-code-p (char-code (schar source (1- i)))))
            do (decf len))
    (let ((target (typed-array-create-from-constructor constructor (vector len)))
          (i 0))
      (declare (fixnum i))
      (dotimes (k len target)
        (let* ((c (schar source i))
               (v (if (and (/= len n) (high-surrogate-code-p (char-code c))
                           (< (1+ i) n)
                           (low-surrogate-code-p (char-code (schar source (1+ i)))))
                      (prog1 (subseq source i (+ i 2)) (incf i 2))
                      (prog1 (char-string c) (incf i)))))
          (ta-put target k (if mapping (call2 mapfn this-arg v k) v)))))))

(defun init-typed-array-from-object (kind proto object)
  (let ((using-iterator (get-method object *symbol-iterator*)))
    (cond ((eq using-iterator :undefined)
           (let* ((n (length-of object))
                  (result (allocate-typed-array kind proto n)))
             (dotimes (i n)
               (typed-array-set result i (js-get object i object)))
             result))
          ((and (js-array-p object)
                (eq using-iterator (intrinsic :array-values))
                (array-iteration-pristine-p object)
                (array-dense-p object))
           (let ((n (js-array-length object)))
             (init-typed-array-from-values
              kind proto (if (eql n 0) (vector) (subseq (obj-elements object) 0 n)))))
          (t
           (init-typed-array-from-values
            kind proto (iterator-method-to-vector object using-iterator))))))

(defun construct-typed-array (kind new-target argc arg byte-offset length)
  (when (eq new-target :undefined)
    (throw-type-error "Constructor ~A requires 'new'" (kind-name kind)))
  (let ((key (kind-prototype-key kind)))
    (cond ((not (js-object-p arg))
           (let ((length (if (= argc 0) 0 (to-index arg))))
             (allocate-typed-array kind (get-prototype-from-constructor new-target key) length)))
          (t
           (let ((proto (get-prototype-from-constructor new-target key)))
             (cond ((js-typed-array-p arg)
                    (init-typed-array-from-typed-array kind proto arg))
                   ((js-arraybuffer-p arg)
                    (init-typed-array-from-buffer kind proto arg byte-offset length))
                   (t (init-typed-array-from-object kind proto arg))))))))

;;; ---- sorting

(defun merge-sort-vector (v less)
  "Sort the simple vector V in place, stably.  LESS is a function of two
elements that may throw."
  (declare (simple-vector v) (function less))
  (let* ((n (length v))
         (from v)
         (to (make-array n))
         (width 1))
    (declare (fixnum n width))
    (loop while (< width n)
          do (let ((start 0))
               (declare (fixnum start))
               (loop while (< start n)
                     do (let* ((mid (min n (+ start width)))
                               (end (min n (+ mid width)))
                               (i start) (j mid) (k start))
                          (declare (fixnum mid end i j k))
                          (loop
                            (cond ((and (< i mid) (< j end))
                                   (if (funcall less (svref from j) (svref from i))
                                       (progn (setf (svref to k) (svref from j)) (incf j))
                                       (progn (setf (svref to k) (svref from i)) (incf i))))
                                  ((< i mid) (setf (svref to k) (svref from i)) (incf i))
                                  ((< j end) (setf (svref to k) (svref from j)) (incf j))
                                  (t (return)))
                            (incf k))
                          (setf start end))))
             (rotatef from to)
             (setf width (* width 2)))
    (unless (eq from v) (replace v from))
    v))

(defun ta-default-less (a b)
  "The default order of %TypedArray%.prototype.sort: -0 before +0, NaN last."
  (if (js-bigint-p a)
      (< (js-bigint-value a) (js-bigint-value b))
      (let ((x (if (typep a 'double-float) a (float a 1d0)))
            (y (if (typep b 'double-float) b (float b 1d0))))
        (declare (double-float x y))
        (cond ((nan-p x) nil)
              ((nan-p y) t)
              ((< x y) t)
              ((> x y) nil)
              (t (and (= x 0d0) (minus-zero-p x) (not (minus-zero-p y))))))))

(defun ta-sorted-values (ta len comparefn)
  "The elements of TA below LEN, sorted, in a new simple vector."
  (let ((values (make-array len)))
    (dotimes (i len)
      (setf (svref values i) (typed-array-get ta i)))
    (merge-sort-vector
     values
     (if (eq comparefn :undefined)
         #'ta-default-less
         (lambda (a b)
           (let ((v (to-number (call2 comparefn :undefined a b))))
             (and (not (nan-p v)) (< v 0))))))))

(defun join-string-list (parts separator)
  "The strings of the list PARTS joined with SEPARATOR, as a simple string."
  (let ((total 0) (count 0) (sep-length (length separator)))
    (dolist (p parts)
      (incf total (length p))
      (incf count))
    (when (> count 1) (incf total (* sep-length (1- count))))
    (when (>= total 536870000) (throw-range-error "Invalid string length"))
    (let ((result (make-string total)) (pos 0) (first-p t))
      (dolist (p parts)
        (if first-p
            (setf first-p nil)
            (progn (replace result separator :start1 pos) (incf pos sep-length)))
        (replace result p :start1 pos)
        (incf pos (length p)))
      result)))

(defun array-prototype-to-string-function (realm)
  "The function object of Array.prototype.toString (made here when the
Array built-ins have not defined it)."
  (let ((existing (get-slot-value (realm-array-prototype realm) (key "toString"))))
    (if (js-function-p existing)
        existing
        (make-native-function
         "toString" 0
         (native (this)
           (let* ((array (to-object this))
                  (join (js-get array (key "join"))))
             (if (callable-p join)
                 (call0 join array)
                 (object-to-string array))))))))

;;; ---- ArrayBuffer

(defun this-array-buffer (this name)
  (unless (and (js-arraybuffer-p this) (not (arraybuffer-shared this)))
    (throw-type-error "Method ArrayBuffer.prototype.~A called on incompatible receiver" name))
  this)

(defun array-buffer-copy-and-detach (buffer new-length preserve)
  "ArrayBufferCopyAndDetach."
  (this-array-buffer buffer (if preserve "transfer" "transferToFixedLength"))
  (let ((new-byte-length (if (eq new-length :undefined)
                             (buffer-length buffer)
                             (to-index new-length))))
    (when (arraybuffer-detached buffer)
      (throw-type-error "Cannot transfer a detached ArrayBuffer"))
    (when (arraybuffer-detach-key buffer)
      (throw-type-error "Cannot transfer an ArrayBuffer that is not transferable"))
    (let ((max (and preserve (arraybuffer-max-length buffer)))
          (old (arraybuffer-data buffer)))
      (when (and max (> new-byte-length max))
        (throw-range-error "Invalid array buffer length"))
      (let ((data (if (= new-byte-length (length old))
                      old
                      (let ((block (make-byte-block new-byte-length)))
                        (replace block old :end2 (min new-byte-length (length old)))
                        block))))
        (detach-array-buffer buffer)
        (make-array-buffer-object (intrinsic :arraybuffer-prototype) data max)))))

(define-realm-initializer init-array-buffer (realm)
  (let* ((proto (make-object))
         (ctor (make-native-constructor
                "ArrayBuffer" 1
                (native (new-target length options)
                  (when (eq new-target :undefined)
                    (throw-type-error "Constructor ArrayBuffer requires 'new'"))
                  (let ((byte-length (to-index length))
                        (max (and (js-object-p options)
                                  (let ((m (js-get options (key "maxByteLength"))))
                                    (if (eq m :undefined) nil (to-index m))))))
                    (when (and max (> byte-length max))
                      (throw-range-error "Invalid array buffer max length"))
                    (let ((proto (get-prototype-from-constructor new-target :arraybuffer-prototype)))
                      (when (and max (> max +max-buffer-length+))
                        (throw-range-error "Invalid array buffer max length"))
                      (make-array-buffer-object proto (make-byte-block byte-length) max))))
                proto)))
    (setf (intrinsic :arraybuffer-prototype realm) proto
          (intrinsic :arraybuffer realm) ctor)
    (defglobal "ArrayBuffer" ctor)
    (defnative ctor "isView" 1 (this value)
      (or (js-typed-array-p value) (js-dataview-p value)))
    (defgetter ctor *symbol-species* (this) this)
    (defgetter proto "byteLength" (this)
      (this-array-buffer this "byteLength")
      (buffer-length this))
    (defgetter proto "maxByteLength" (this)
      (this-array-buffer this "maxByteLength")
      (cond ((arraybuffer-detached this) 0)
            ((arraybuffer-max-length this) (norm-int (arraybuffer-max-length this)))
            (t (buffer-length this))))
    (defgetter proto "resizable" (this)
      (this-array-buffer this "resizable")
      (and (arraybuffer-max-length this) t))
    (defgetter proto "detached" (this)
      (this-array-buffer this "detached")
      (and (arraybuffer-detached this) t))
    (defnative proto "slice" 2 (this start end)
      (this-array-buffer this "slice")
      (when (arraybuffer-detached this)
        (throw-type-error "Cannot slice a detached ArrayBuffer"))
      (let* ((len (buffer-length this))
             (begin (relative-index start len 0))
             (final (relative-index end len len))
             (new-len (max (- final begin) 0))
             (constructor (species-constructor this (intrinsic :arraybuffer)))
             (new (construct-vector constructor (vector new-len))))
        (unless (and (js-arraybuffer-p new) (not (arraybuffer-shared new)))
          (throw-type-error "The species constructor did not return an ArrayBuffer"))
        (when (arraybuffer-detached new)
          (throw-type-error "The species constructor returned a detached ArrayBuffer"))
        (when (eq new this)
          (throw-type-error "The species constructor returned the same ArrayBuffer"))
        (when (< (buffer-length new) new-len)
          (throw-type-error "The species constructor returned a too small ArrayBuffer"))
        (when (arraybuffer-detached this)
          (throw-type-error "Cannot slice a detached ArrayBuffer"))
        (let ((current (buffer-length this)))
          (when (< begin current)
            (copy-bytes (arraybuffer-data this) begin (arraybuffer-data new) 0
                        (min new-len (- current begin)))))
        new))
    (defnative proto "resize" 1 (this new-length)
      (this-array-buffer this "resize")
      (unless (arraybuffer-max-length this)
        (throw-type-error "Method ArrayBuffer.prototype.resize called on a fixed-length ArrayBuffer"))
      (let ((new (to-index new-length)))
        (when (arraybuffer-detached this)
          (throw-type-error "Cannot resize a detached ArrayBuffer"))
        (when (> new (arraybuffer-max-length this))
          (throw-range-error "Invalid array buffer length"))
        (let ((old (arraybuffer-data this)))
          (unless (= new (length old))
            (let ((block (make-byte-block new)))
              (replace block old :end2 (min new (length old)))
              (setf (arraybuffer-data this) block))))
        :undefined))
    (defnative proto "transfer" 0 (this new-length)
      (array-buffer-copy-and-detach this new-length t))
    (defnative proto "transferToFixedLength" 0 (this new-length)
      (array-buffer-copy-and-detach this new-length nil))
    (put proto *symbol-to-string-tag* "ArrayBuffer" +attr-configurable+)))

;;; ---- %TypedArray%

(defun require-callback (f)
  (unless (callable-p f)
    (throw-type-error "~A is not a function" (display f)))
  f)

(defun typed-array-from (constructor source mapfn this-arg)
  (unless (constructor-p constructor)
    (throw-type-error "%TypedArray%.from: this is not a constructor"))
  (let ((mapping (not (eq mapfn :undefined))))
    (when mapping (require-callback mapfn))
    (let ((using-iterator (get-method source *symbol-iterator*)))
      (when (and (simple-string-p source) (string-iteration-pristine-p using-iterator))
        (return-from typed-array-from
          (typed-array-from-string constructor source mapfn this-arg)))
      (if (not (eq using-iterator :undefined))
          (let* ((values (iterator-method-to-vector source using-iterator))
                 (len (length values))
                 (target (typed-array-create-from-constructor constructor (vector len))))
            (dotimes (k len)
              (let ((v (svref values k)))
                (ta-put target k (if mapping (call2 mapfn this-arg v k) v))))
            target)
          (let* ((array-like (to-object source))
                 (len (length-of array-like))
                 (target (typed-array-create-from-constructor constructor (vector (norm-int len)))))
            (dotimes (k len)
              (let ((v (js-get array-like k array-like)))
                (ta-put target k (if mapping (call2 mapfn this-arg v k) v))))
            target)))))

(defun typed-array-copy-within (this target start end)
  (let* ((len (validate-typed-array this))
         (to (relative-index target len 0))
         (from (relative-index start len 0))
         (final (relative-index end len len))
         (count (min (- final from) (- len to))))
    (when (> count 0)
      ;; the conversions above may have shrunk the array: copy the longest
      ;; prefix that still applies
      (let* ((len2 (typed-array-length-or-throw this))
             (count (min count (- len2 from) (- len2 to)))
             (shift (ta-shift this))
             (offset (ta-offset this))
             (data (arraybuffer-data (ta-buffer this))))
        (when (> count 0)
          (copy-bytes data (+ (ash from shift) offset) data (+ (ash to shift) offset)
                      (ash count shift)))))
    this))

(defun typed-array-fill (this value start end)
  (let* ((len (validate-typed-array this))
         (kind (ta-kind this))
         (v (ta-convert-value kind value))
         (k (relative-index start len 0))
         (final (relative-index end len len))
         (len2 (typed-array-length-or-throw this))
         (final (min final len2))
         (shift (ta-shift this))
         (offset (ta-offset this))
         (data (arraybuffer-data (ta-buffer this))))
    (if (and (eq kind :uint8) (< k final))
        (fill (the ta-bytes data) (logand (%number-to-integer v) #xFF)
              :start (+ offset k) :end (+ offset final))
        (loop for i from k below final
              do (bytes-set kind data (+ offset (ash i shift)) v)))
    this))

(defun typed-array-set-from-typed-array (target target-offset source)
  (let ((target-length (typed-array-length-or-throw target))
        (source-length (typed-array-length-or-throw source))
        (target-kind (ta-kind target))
        (source-kind (ta-kind source)))
    (unless (eq (bigint-kind-p target-kind) (bigint-kind-p source-kind))
      (throw-type-error "Cannot mix BigInt and Number typed arrays"))
    (when (or (not (integerp target-offset))
              (> (+ source-length target-offset) target-length))
      (throw-range-error "offset is out of bounds"))
    (let* ((source-data (arraybuffer-data (ta-buffer source)))
           (target-data (arraybuffer-data (ta-buffer target)))
           (source-byte (ta-offset source))
           (target-shift (ta-shift target))
           (source-shift (ta-shift source))
           (target-byte (+ (ta-offset target) (ash target-offset target-shift))))
      (cond ((eq target-kind source-kind)
             (copy-bytes source-data source-byte target-data target-byte
                         (ash source-length source-shift)))
            (t
             (when (eq source-data target-data)
               (setf source-data (subseq source-data source-byte
                                         (+ source-byte (ash source-length source-shift)))
                     source-byte 0))
             (dotimes (i source-length)
               (bytes-set target-kind target-data (+ target-byte (ash i target-shift))
                          (bytes-ref source-kind source-data
                                     (+ source-byte (ash i source-shift))))))))))

(defun typed-array-set-from-array-like (target target-offset source)
  (let* ((target-length (typed-array-length-or-throw target))
         (src (to-object source))
         (source-length (length-of src)))
    (when (or (not (integerp target-offset))
              (> (+ source-length target-offset) target-length))
      (throw-range-error "offset is out of bounds"))
    (dotimes (k source-length)
      (ta-put target (+ target-offset k) (js-get src k src)))))

(defun typed-array-slice (this start end)
  (let* ((len (validate-typed-array this))
         (start (relative-index start len 0))
         (end (relative-index end len len))
         (count (max (- end start) 0))
         (a (typed-array-species-create this (vector count))))
    (when (> count 0)
      (let* ((len2 (typed-array-length-or-throw this))
             (end (min end len2))
             (count (max (- end start) 0)))
        (if (eq (ta-kind this) (ta-kind a))
            (let* ((src (arraybuffer-data (ta-buffer this)))
                   (dst (arraybuffer-data (ta-buffer a)))
                   (shift (ta-shift this))
                   (src-byte (+ (ta-offset this) (ash start shift)))
                   (dst-byte (ta-offset a))
                   (n (min (ash count shift) (- (length src) src-byte) (- (length dst) dst-byte))))
              (declare (type ta-bytes src dst))
              ;; always forwards, byte by byte, as the specification says
              (dotimes (i (max n 0))
                (setf (aref dst (+ dst-byte i)) (aref src (+ src-byte i)))))
            (loop for k from start below end
                  for n from 0
                  do (typed-array-set a n (typed-array-get this k))))))
    a))

(defun typed-array-index-of (this search from-index argc)
  (let ((len (validate-typed-array this)))
    (if (= len 0)
        -1
        (let ((n (if (> argc 1) (to-integer-or-infinity from-index) 0)))
          (cond ((and (not (integerp n)) (> n 0)) -1)
                (t
                 (let ((k (cond ((not (integerp n)) 0)
                                ((>= n 0) n)
                                (t (max 0 (+ len n))))))
                   (loop for i from k below len
                         do (let ((v (typed-array-get this i)))
                              (when (and (not (eq v :undefined)) (js-strict-equal v search))
                                (return i)))
                         finally (return -1)))))))))

(defun typed-array-last-index-of (this search from-index argc)
  (let ((len (validate-typed-array this)))
    (if (= len 0)
        -1
        (let ((n (if (> argc 1) (to-integer-or-infinity from-index) (1- len))))
          (cond ((and (not (integerp n)) (< n 0)) -1)
                (t
                 (let ((k (cond ((not (integerp n)) (1- len))
                                ((>= n 0) (min n (1- len)))
                                (t (+ len n)))))
                   (loop for i from k downto 0
                         do (let ((v (typed-array-get this i)))
                              (when (and (not (eq v :undefined)) (js-strict-equal v search))
                                (return i)))
                         finally (return -1)))))))))

(defun typed-array-reduce (this callback initial argc right)
  (let ((len (validate-typed-array this)))
    (require-callback callback)
    (when (and (= len 0) (< argc 2))
      (throw-type-error "Reduce of empty array with no initial value"))
    (let ((k (if right (1- len) 0))
          (step (if right -1 1))
          (acc initial))
      (when (< argc 2)
        (setf acc (typed-array-get this k))
        (incf k step))
      (loop while (if right (>= k 0) (< k len))
            do (setf acc (%call callback :undefined 4 acc (typed-array-get this k) k this))
               (incf k step))
      acc)))

(defun define-typed-array-accessors (ctor proto)
  (defgetter ctor *symbol-species* (this) this)
  (defgetter proto "buffer" (this)
    (unless (js-typed-array-p this) (throw-type-error "this is not a typed array"))
    (ta-buffer this))
  (defgetter proto "byteLength" (this)
    (unless (js-typed-array-p this) (throw-type-error "this is not a typed array"))
    (let ((len (ta-len this)))
      (if len (ash len (ta-shift this)) 0)))
  (defgetter proto "byteOffset" (this)
    (unless (js-typed-array-p this) (throw-type-error "this is not a typed array"))
    (if (ta-len this) (ta-offset this) 0))
  (defgetter proto "length" (this)
    (unless (js-typed-array-p this) (throw-type-error "this is not a typed array"))
    (or (ta-len this) 0))
  (defgetter proto *symbol-to-string-tag* (this)
    (if (js-typed-array-p this) (kind-name (ta-kind this)) :undefined)))

(defun define-typed-array-iteration-methods (proto)
  (defnative proto "at" 1 (this index)
    (let ((len (validate-typed-array this))
          (rel (to-integer-or-infinity index)))
      (if (integerp rel)
          (let ((k (if (>= rel 0) rel (+ len rel))))
            (if (and (<= 0 k) (< k len)) (typed-array-get this k) :undefined))
          :undefined)))
  (defnative proto "every" 1 (this callback this-arg)
    (let ((len (validate-typed-array this)))
      (require-callback callback)
      (dotimes (k len t)
        (unless (truthy (call3 callback this-arg (typed-array-get this k) k this))
          (return nil)))))
  (defnative proto "some" 1 (this callback this-arg)
    (let ((len (validate-typed-array this)))
      (require-callback callback)
      (dotimes (k len nil)
        (when (truthy (call3 callback this-arg (typed-array-get this k) k this))
          (return t)))))
  (defnative proto "forEach" 1 (this callback this-arg)
    (let ((len (validate-typed-array this)))
      (require-callback callback)
      (dotimes (k len :undefined)
        (call3 callback this-arg (typed-array-get this k) k this))))
  (defnative proto "find" 1 (this callback this-arg)
    (let ((len (validate-typed-array this)))
      (require-callback callback)
      (dotimes (k len :undefined)
        (let ((v (typed-array-get this k)))
          (when (truthy (call3 callback this-arg v k this))
            (return v))))))
  (defnative proto "findIndex" 1 (this callback this-arg)
    (let ((len (validate-typed-array this)))
      (require-callback callback)
      (dotimes (k len -1)
        (when (truthy (call3 callback this-arg (typed-array-get this k) k this))
          (return k)))))
  (defnative proto "findLast" 1 (this callback this-arg)
    (let ((len (validate-typed-array this)))
      (require-callback callback)
      (loop for k from (1- len) downto 0
            do (let ((v (typed-array-get this k)))
                 (when (truthy (call3 callback this-arg v k this))
                   (return v)))
            finally (return :undefined))))
  (defnative proto "findLastIndex" 1 (this callback this-arg)
    (let ((len (validate-typed-array this)))
      (require-callback callback)
      (loop for k from (1- len) downto 0
            do (when (truthy (call3 callback this-arg (typed-array-get this k) k this))
                 (return k))
            finally (return -1))))
  (defnative proto "filter" 1 (this callback this-arg)
    (let ((len (validate-typed-array this))
          (kept '()))
      (require-callback callback)
      (dotimes (k len)
        (let ((v (typed-array-get this k)))
          (when (truthy (call3 callback this-arg v k this))
            (push v kept))))
      (let* ((kept (nreverse kept))
             (a (typed-array-species-create this (vector (length kept)))))
        (loop for v in kept
              for n from 0
              do (ta-put a n v))
        a)))
  (defnative proto "map" 1 (this callback this-arg)
    (let ((len (validate-typed-array this)))
      (require-callback callback)
      (let ((a (typed-array-species-create this (vector len))))
        (dotimes (k len)
          (ta-put a k (call3 callback this-arg (typed-array-get this k) k this)))
        a)))
  (defnative proto "reduce" 1 (this callback initial &argc argc)
    (typed-array-reduce this callback initial argc nil))
  (defnative proto "reduceRight" 1 (this callback initial &argc argc)
    (typed-array-reduce this callback initial argc t))
  (defnative proto "includes" 1 (this search from-index)
    (let ((len (validate-typed-array this)))
      (if (= len 0)
          nil
          (let ((n (to-integer-or-infinity from-index)))
            (cond ((and (not (integerp n)) (> n 0)) nil)
                  (t
                   (let ((k (cond ((not (integerp n)) 0)
                                  ((>= n 0) n)
                                  (t (max 0 (+ len n))))))
                     (loop for i from k below len
                           do (when (same-value-zero (typed-array-get this i) search)
                                (return t))
                           finally (return nil)))))))))
  (defnative proto "indexOf" 1 (this search from-index &argc argc)
    (typed-array-index-of this search from-index argc))
  (defnative proto "lastIndexOf" 1 (this search from-index &argc argc)
    (typed-array-last-index-of this search from-index argc))
  (defnative proto "join" 1 (this separator)
    (let ((len (validate-typed-array this))
          (sep (if (eq separator :undefined) "," (to-string separator)))
          (parts '()))
      (dotimes (k len)
        (let ((v (typed-array-get this k)))
          (push (if (eq v :undefined) "" (to-string v)) parts)))
      (join-string-list (nreverse parts) sep)))
  (defnative proto "toLocaleString" 0 (this)
    (let ((len (validate-typed-array this))
          (parts '()))
      (dotimes (k len)
        (let ((v (typed-array-get this k)))
          (push (if (or (eq v :undefined) (eq v :null))
                    ""
                    (to-string (call0 (get-value v (key "toLocaleString")) v)))
                parts)))
      (join-string-list (nreverse parts) ","))))

(defun define-typed-array-mutation-methods (proto)
  (defnative proto "copyWithin" 2 (this target start end)
    (typed-array-copy-within this target start end))
  (defnative proto "fill" 1 (this value start end)
    (typed-array-fill this value start end))
  (defnative proto "reverse" 0 (this)
    (let* ((len (validate-typed-array this))
           (middle (floor len 2)))
      (dotimes (lower middle)
        (let* ((upper (- len lower 1))
               (a (typed-array-get this lower))
               (b (typed-array-get this upper)))
          (typed-array-set this lower b)
          (typed-array-set this upper a)))
      this))
  (defnative proto "set" 1 (this source offset)
    (unless (js-typed-array-p this) (throw-type-error "this is not a typed array"))
    (let ((target-offset (to-integer-or-infinity offset)))
      (when (< target-offset 0)
        (throw-range-error "offset is out of bounds"))
      (if (js-typed-array-p source)
          (typed-array-set-from-typed-array this target-offset source)
          (typed-array-set-from-array-like this target-offset source))
      :undefined))
  (defnative proto "slice" 2 (this start end)
    (typed-array-slice this start end))
  (defnative proto "sort" 1 (this comparefn)
    (unless (or (eq comparefn :undefined) (callable-p comparefn))
      (throw-type-error "The comparison function must be either a function or undefined"))
    (let* ((len (validate-typed-array this))
           (sorted (ta-sorted-values this len comparefn)))
      (dotimes (i len)
        (typed-array-set this i (svref sorted i)))
      this))
  (defnative proto "subarray" 2 (this begin end)
    (unless (js-typed-array-p this) (throw-type-error "this is not a typed array"))
    (let* ((buffer (ta-buffer this))
           (src-length (or (ta-len this) 0))
           (begin-index (relative-index begin src-length 0))
           (begin-byte (+ (ta-offset this) (ash begin-index (ta-shift this)))))
      (typed-array-species-create
       this
       (if (and (null (ta-length this)) (eq end :undefined))
           (vector buffer (norm-int begin-byte))
           (let* ((end-index (relative-index end src-length src-length))
                  (new-length (max (- end-index begin-index) 0)))
             (vector buffer (norm-int begin-byte) (norm-int new-length)))))))
  (defnative proto "toReversed" 0 (this)
    (let* ((len (validate-typed-array this))
           (a (typed-array-create-same-type this len)))
      (dotimes (k len)
        (typed-array-set a k (typed-array-get this (- len k 1))))
      a))
  (defnative proto "toSorted" 1 (this comparefn)
    (unless (or (eq comparefn :undefined) (callable-p comparefn))
      (throw-type-error "The comparison function must be either a function or undefined"))
    (let* ((len (validate-typed-array this))
           (a (typed-array-create-same-type this len))
           (sorted (ta-sorted-values this len comparefn)))
      (dotimes (i len)
        (typed-array-set a i (svref sorted i)))
      a))
  (defnative proto "with" 2 (this index value)
    (let* ((len (validate-typed-array this))
           (rel (to-integer-or-infinity index))
           (actual (if (and (integerp rel) (< rel 0)) (+ len rel) rel))
           (v (ta-convert-value (ta-kind this) value)))
      (unless (and (integerp actual) (ta-valid-index-p this actual))
        (throw-range-error "Invalid typed array index"))
      (let ((a (typed-array-create-same-type this len)))
        (dotimes (k len)
          (typed-array-set a k (if (= k actual) v (typed-array-get this k))))
        a))))

(define-realm-initializer init-typed-arrays (realm)
  (let* ((proto (make-object))
         (ctor (make-native-constructor
                "TypedArray" 0
                (native (new-target)
                  (throw-type-error "Abstract class TypedArray not directly constructable"))
                proto)))
    (setf (intrinsic :typed-array-prototype realm) proto
          (intrinsic :typed-array realm) ctor)
    (defnative ctor "from" 1 (this source mapfn this-arg)
      (typed-array-from this source mapfn this-arg))
    (defnative ctor "of" 0 (this &args items)
      (unless (constructor-p this)
        (throw-type-error "%TypedArray%.of: this is not a constructor"))
      (let* ((len (length items))
             (new (typed-array-create-from-constructor this (vector len))))
        (dotimes (k len)
          (ta-put new k (svref items k)))
        new))
    (define-typed-array-accessors ctor proto)
    (define-typed-array-iteration-methods proto)
    (define-typed-array-mutation-methods proto)
    (defnative proto "entries" 0 (this)
      (validate-typed-array this)
      (make-array-iterator this :entries))
    (defnative proto "keys" 0 (this)
      (validate-typed-array this)
      (make-array-iterator this :keys))
    (let ((values (defnative proto "values" 0 (this)
                    (validate-typed-array this)
                    (make-array-iterator this :values))))
      (put proto *symbol-iterator* values))
    (put proto "toString" (array-prototype-to-string-function realm))
    (dolist (kind *typed-array-kinds*)
      (let* ((kind kind)
             (size (ash 1 (kind-shift kind)))
             (kind-proto (make-object proto))
             (kind-ctor (make-native-constructor
                         (kind-name kind) 3
                         (native (new-target a b c &argc argc)
                           (construct-typed-array kind new-target argc a b c))
                         kind-proto :proto ctor)))
        (put kind-ctor "BYTES_PER_ELEMENT" size +attr-none+)
        (put kind-proto "BYTES_PER_ELEMENT" size +attr-none+)
        (setf (intrinsic (kind-prototype-key kind) realm) kind-proto
              (intrinsic (kind-constructor-key kind) realm) kind-ctor)
        (defglobal (kind-name kind) kind-ctor)))))

;;; ---- DataView

(defun dataview-current-length (view)
  "The byte length of VIEW, or NIL when it is out of bounds or detached."
  (let* ((buffer (dataview-buffer view))
         (blen (buffer-length buffer))
         (offset (dataview-offset view))
         (length (dataview-length view)))
    (cond ((arraybuffer-detached buffer) nil)
          (length (if (> (+ offset length) blen) nil length))
          ((> offset blen) nil)
          (t (- blen offset)))))

(defvar *dataview-scratch* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))

(defun dataview-access (view request-index little-endian kind set-p value)
  "GetViewValue and SetViewValue."
  (unless (js-dataview-p view)
    (throw-type-error "this is not a DataView"))
  (let ((index (to-index request-index))
        (v (and set-p (ta-convert-value kind value)))
        (little (truthy little-endian))
        (size (ash 1 (kind-shift kind)))
        (view-size (or (dataview-current-length view)
                       (throw-type-error "The DataView is detached or out of bounds"))))
    (when (> (+ index size) view-size)
      (throw-range-error "Offset is outside the bounds of the DataView"))
    (let ((data (arraybuffer-data (dataview-buffer view)))
          (pos (+ index (dataview-offset view)))
          (scratch *dataview-scratch*))
      (declare (type ta-bytes data scratch))
      (cond ((or little (= size 1))
             (if set-p
                 (progn (bytes-set kind data pos v) :undefined)
                 (bytes-ref kind data pos)))
            (set-p
             (bytes-set kind scratch 0 v)
             (dotimes (i size)
               (setf (aref data (+ pos i)) (aref scratch (- size i 1))))
             :undefined)
            (t
             (dotimes (i size)
               (setf (aref scratch (- size i 1)) (aref data (+ pos i))))
             (bytes-ref kind scratch 0))))))

(define-realm-initializer init-dataview (realm)
  (let* ((proto (make-object))
         (ctor (make-native-constructor
                "DataView" 1
                (native (new-target buffer byte-offset byte-length)
                  (when (eq new-target :undefined)
                    (throw-type-error "Constructor DataView requires 'new'"))
                  (unless (js-arraybuffer-p buffer)
                    (throw-type-error "First argument to DataView constructor must be an ArrayBuffer"))
                  (let ((offset (to-index byte-offset)))
                    (when (arraybuffer-detached buffer)
                      (throw-type-error "Cannot make a DataView on a detached ArrayBuffer"))
                    (let ((blen (buffer-length buffer))
                          (fixed (null (arraybuffer-max-length buffer)))
                          (view-length nil))
                      (when (> offset blen)
                        (throw-range-error "Start offset ~D is outside the bounds of the buffer" offset))
                      (cond ((eq byte-length :undefined)
                             (when fixed (setf view-length (- blen offset))))
                            (t
                             (setf view-length (to-index byte-length))
                             (when (> (+ offset view-length) blen)
                               (throw-range-error "Invalid DataView length ~D" view-length))))
                      (let ((proto (get-prototype-from-constructor new-target :dataview-prototype)))
                        (when (arraybuffer-detached buffer)
                          (throw-type-error "Cannot make a DataView on a detached ArrayBuffer"))
                        (let ((blen (buffer-length buffer)))
                          (when (> offset blen)
                            (throw-range-error "Start offset ~D is outside the bounds of the buffer"
                                               offset))
                          (when (and (not (eq byte-length :undefined))
                                     (> (+ offset view-length) blen))
                            (throw-range-error "Invalid DataView length ~D" view-length)))
                        (make-js-dataview :shape (root-shape proto) :slots +no-slots+
                                          :buffer buffer :offset offset :length view-length)))))
                proto)))
    (setf (intrinsic :dataview-prototype realm) proto
          (intrinsic :dataview realm) ctor)
    (defglobal "DataView" ctor)
    (defgetter proto "buffer" (this)
      (unless (js-dataview-p this) (throw-type-error "this is not a DataView"))
      (dataview-buffer this))
    (defgetter proto "byteLength" (this)
      (unless (js-dataview-p this) (throw-type-error "this is not a DataView"))
      ;; +0 when the view is out of bounds or detached (ECMA-262 as of 2026)
      (or (dataview-current-length this) 0))
    (defgetter proto "byteOffset" (this)
      (unless (js-dataview-p this) (throw-type-error "this is not a DataView"))
      (if (dataview-current-length this) (dataview-offset this) 0))
    (dolist (entry '(("BigInt64" :bigint64) ("BigUint64" :biguint64) ("Float16" :float16)
                     ("Float32" :float32) ("Float64" :float64) ("Int8" :int8)
                     ("Int16" :int16) ("Int32" :int32) ("Uint8" :uint8)
                     ("Uint16" :uint16) ("Uint32" :uint32)))
      (let ((kind (second entry)))
        (defnative proto (concatenate 'string "get" (first entry)) 1 (this index little-endian)
          (dataview-access this index little-endian kind nil nil))
        (defnative proto (concatenate 'string "set" (first entry)) 2 (this index value little-endian)
          (dataview-access this index little-endian kind t value))))
    (put proto *symbol-to-string-tag* "DataView" +attr-configurable+)))

;;; ---- structuredClone

(defvar *structured-clone-for-storage* nil
  "True while StructuredSerializeForStorage runs (a WebAssembly.Module cannot be cloned).")

;;;
;;; Serialization and deserialization in one pass over the object graph,
;;; with the memory map of the HTML Standard (cycles and shared references
;;; are preserved).

(defun make-dom-exception (name message code)
  "An error object like the DOMException NAME (the real DOMException of the
embedder when the global object has one)."
  (let ((ctor (js-get (realm-global *realm*) (key "DOMException"))))
    (if (constructor-p ctor)
        (construct-vector ctor (vector message name))
        (let ((e (make-error-object (realm-error-prototype *realm*) message)))
          (add-property e (key "name") name +attr-hidden+)
          (add-property e (key "code") code +attr-hidden+)
          e))))

(defun throw-data-clone-error (control &rest args)
  (js-throw (make-dom-exception "DataCloneError" (apply #'format nil control args) 25)))

(defun global-constructor (name)
  (let ((ctor (js-get (realm-global *realm*) (intern-key name))))
    (unless (constructor-p ctor)
      (throw-data-clone-error "~A is not available" name))
    ctor))

(defun global-prototype-method (ctor name)
  (let ((proto (js-get ctor (key "prototype"))))
    (unless (js-object-p proto) (throw-data-clone-error "The prototype is not available"))
    (js-get proto (intern-key name))))

(defun sc-collection-entries (collection ctor)
  "The entries of a Map (key value key value ...) or a Set, as a list."
  (let ((items '()))
    (call1 (global-prototype-method ctor "forEach") collection
           (make-native-function
            "" 2
            (if (js-map-p collection)
                (native (this value key) (push key items) (push value items) :undefined)
                (native (this value) (push value items) :undefined))))
    (nreverse items)))

(defun sc-copy-properties (value new memory)
  (dolist (k (own-enumerable-string-keys value))
    (when (has-own-property value k)
      (create-data-property new k (sc-clone (js-get value k value) memory))))
  new)

(defun sc-clone-error (value memory)
  (let* ((name (js-get value (key "name")))
         (name (if (js-string-p name) (flat name) ""))
         (realm *realm*)
         (proto (cond ((string= name "EvalError") (realm-eval-error-prototype realm))
                      ((string= name "RangeError") (realm-range-error-prototype realm))
                      ((string= name "ReferenceError") (realm-reference-error-prototype realm))
                      ((string= name "SyntaxError") (realm-syntax-error-prototype realm))
                      ((string= name "TypeError") (realm-type-error-prototype realm))
                      ((string= name "URIError") (realm-uri-error-prototype realm))
                      (t (realm-error-prototype realm))))
         (message (multiple-value-bind (v attrs) (own-property value (key "message"))
                    (if (and attrs (not (logtest attrs +attr-accessor+)))
                        (to-string v)
                        :undefined)))
         (new (make-error-object proto message)))
    (setf (gethash value memory) new)
    (multiple-value-bind (v attrs) (own-property value (key "stack"))
      (cond ((and attrs (not (logtest attrs +attr-accessor+)))
             (when (js-string-p v)
               (define-data-property new (key "stack") v +attr-hidden+)))
            (t (setf (error-stack new) (error-stack-string value)))))
    (multiple-value-bind (v attrs) (own-property value (key "cause"))
      (when (and attrs (not (logtest attrs +attr-accessor+)))
        (define-data-property new (key "cause") (sc-clone v memory) +attr-hidden+)))
    new))

(defun sc-clone-object (value memory)
  (flet ((remember (new) (setf (gethash value memory) new) new))
    (cond
      ((or (js-function-p value) (js-proxy-p value))
       (throw-data-clone-error "~A could not be cloned"
                               (if (callable-p value) "A function" "A proxy")))
      ((js-wrapper-p value)
       (let ((v (wrapper-value value)))
         (cond ((js-symbol-p v) (throw-data-clone-error "A Symbol object could not be cloned"))
               ((js-string-p v) (remember (make-string-wrapper (flat v))))
               ((numberp v) (remember (make-wrapper (realm-number-prototype *realm*) v)))
               ((js-bigint-p v) (remember (make-wrapper (realm-bigint-prototype *realm*) v)))
               (t (remember (make-wrapper (realm-boolean-prototype *realm*) v))))))
      ((js-date-p value)
       (remember (construct-vector (global-constructor "Date") (vector (date-time value)))))
      ((js-regexp-p value)
       (let ((source (regexp-source value))
             (flags (regexp-flags value)))
         (remember (construct-vector
                    (global-constructor "RegExp")
                    (vector (if (js-string-p source) source (js-get value (key "source")))
                            (if (js-string-p flags) flags (js-get value (key "flags"))))))))
      ((js-arraybuffer-p value)
       (when (arraybuffer-detached value)
         (throw-data-clone-error "A detached ArrayBuffer could not be cloned"))
       (remember (make-array-buffer-object (intrinsic :arraybuffer-prototype)
                                           (copy-seq (the ta-bytes (arraybuffer-data value)))
                                           (arraybuffer-max-length value))))
      ((js-typed-array-p value)
       (unless (ta-len value)
         (throw-data-clone-error "An out-of-bounds typed array could not be cloned"))
       (let ((buffer (sc-clone (ta-buffer value) memory))
             (kind (ta-kind value)))
         (remember (make-typed-array-object kind (intrinsic (kind-prototype-key kind))
                                            buffer (ta-offset value) (ta-length value)))))
      ((js-dataview-p value)
       (unless (dataview-current-length value)
         (throw-data-clone-error "An out-of-bounds DataView could not be cloned"))
       (let ((buffer (sc-clone (dataview-buffer value) memory)))
         (remember (make-js-dataview :shape (root-shape (intrinsic :dataview-prototype))
                                     :slots +no-slots+ :buffer buffer
                                     :offset (dataview-offset value)
                                     :length (dataview-length value)))))
      ((js-map-p value)
       (let* ((ctor (global-constructor "Map"))
              (new (remember (construct-vector ctor (vector))))
              (entries (sc-collection-entries value ctor))
              (setter (global-prototype-method ctor "set")))
         (loop for (k v) on entries by #'cddr
               do (call2 setter new (sc-clone k memory) (sc-clone v memory)))
         new))
      ((js-set-p value)
       (let* ((ctor (global-constructor "Set"))
              (new (remember (construct-vector ctor (vector))))
              (entries (sc-collection-entries value ctor))
              (adder (global-prototype-method ctor "add")))
         (dolist (v entries)
           (call1 adder new (sc-clone v memory)))
         new))
      ;; (an error may be a platform object, such as a DOMException)
      ((js-error-p value)
       (let ((copy (sc-platform-clone value)))
         (if copy (remember copy) (sc-clone-error value memory))))
      ((js-array-p value)
       (let ((new (remember (make-array-object 0 nil))))
         (js-put new (key "length") (norm-int (js-array-length value)))
         (sc-copy-properties value new memory)))
      ((or (js-promise-p value) (js-weakmap-p value) (js-weakset-p value) (js-weakref-p value)
           (js-finalization-registry-p value) (js-generator-p value)
           (js-iterator-object-p value) (js-module-namespace-p value) (host-object-p value)
           (js-text-codec-p value) (js-arguments-p value) (js-wasm-memory-p value)
           (js-wasm-instance-p value) (js-wasm-table-p value) (js-wasm-global-p value))
       (throw-data-clone-error "~A could not be cloned" (object-to-string value)))
      ;; a WebAssembly.Module shares its compiled code (the same agent cluster)
      ((js-wasm-module-p value)
       (when *structured-clone-for-storage*
         (throw-data-clone-error "A WebAssembly.Module could not be stored"))
       (remember (wasm-new-module-object (wasm-module-object-module value))))
      ((let ((copy (sc-platform-clone value))) (and copy (remember copy))))
      (t (sc-copy-properties value (remember (make-object)) memory)))))

(defun sc-platform-clone (value)
  "The copy that the :structured-clone hook of the realm makes of VALUE (a
serializable platform object of the embedder, such as a CryptoKey), or NIL.
The hook is asked only for an object whose prototype is not
Object.prototype."
  (let ((hook (getf (realm-hooks *realm*) :structured-clone))
        (proto (js-get-prototype-of value)))
    (and hook
         (js-object-p proto)
         (not (eq proto (realm-object-prototype *realm*)))
         (let ((copy (funcall hook value)))
           (and (js-object-p copy) copy)))))

(defun sc-clone (value memory)
  (cond ((js-object-p value)
         (multiple-value-bind (known found) (gethash value memory)
           (if found
               known
               (with-call-depth () (sc-clone-object value memory)))))
        ((js-symbol-p value) (throw-data-clone-error "A Symbol could not be cloned"))
        (t value)))

(defun structured-clone (value &optional transfer)
  "StructuredSerializeWithTransfer then StructuredDeserializeWithTransfer.
TRANSFER is a list of JavaScript values."
  (let ((memory (make-hash-table :test 'eq))
        (moved '()))
    (dolist (buffer transfer)
      (unless (and (js-arraybuffer-p buffer) (not (arraybuffer-shared buffer)))
        (throw-data-clone-error "Value not transferable"))
      (when (arraybuffer-detached buffer)
        (throw-data-clone-error "A detached ArrayBuffer could not be transferred"))
      (when (arraybuffer-detach-key buffer)
        (throw-type-error "An ArrayBuffer that is not transferable could not be transferred"))
      (when (nth-value 1 (gethash buffer memory))
        (throw-data-clone-error "An ArrayBuffer is duplicated in the transfer list"))
      (let ((new (make-array-buffer-object (intrinsic :arraybuffer-prototype)
                                           (arraybuffer-data buffer)
                                           (arraybuffer-max-length buffer))))
        (setf (gethash buffer memory) new)
        (push (cons buffer new) moved)))
    (let ((result (sc-clone value memory)))
      (dolist (pair moved)
        (unless (arraybuffer-detached (car pair))
          (setf (arraybuffer-data (cdr pair)) (arraybuffer-data (car pair)))
          (detach-array-buffer (car pair))))
      result)))

;;; ---- TextEncoder, TextDecoder

(defstruct (js-text-codec (:include js-object) (:conc-name text-codec-))
  "A TextEncoder (STATE is NIL) or a TextDecoder."
  (state nil))

(defstruct (text-decoder-state (:conc-name tds-))
  (fatal nil) (ignore-bom nil) (pending nil) (bom-seen nil)
  ;; the name of the encoding, and for one other than UTF-8 its decoder
  (encoding "UTF-8") (decoder nil))

(defun buffer-source-bytes (value)
  "The bytes that the ArrayBuffer or view VALUE designates, as a fresh
vector, or NIL when VALUE is not a BufferSource."
  (flet ((part (buffer offset length)
           (let ((data (arraybuffer-data buffer)))
             (subseq (the ta-bytes data) offset (+ offset length)))))
    (cond ((js-arraybuffer-p value) (part value 0 (buffer-length value)))
          ((js-typed-array-p value)
           (let ((len (ta-len value)))
             (if len
                 (part (ta-buffer value) (ta-offset value) (ash len (ta-shift value)))
                 (copy-seq *no-bytes*))))
          ((js-dataview-p value)
           (let ((len (dataview-current-length value)))
             (if len
                 (part (dataview-buffer value) (dataview-offset value) len)
                 (copy-seq *no-bytes*))))
          (t nil))))

(defun utf8-incomplete-tail-length (bytes)
  "The number of bytes at the end of BYTES that start a UTF-8 sequence
which more bytes could complete."
  (declare (type ta-bytes bytes))
  (let ((n (length bytes)))
    (loop for back from 1 to (min 3 n)
          do (let ((b (aref bytes (- n back))))
               (cond ((<= #x80 b #xBF))        ; a continuation byte: look further back
                     (t
                      (let ((need (cond ((<= #xC2 b #xDF) 1)
                                        ((<= #xE0 b #xEF) 2)
                                        ((<= #xF0 b #xF4) 3)
                                        (t 0))))
                        (return-from utf8-incomplete-tail-length
                          (if (and (>= need back)
                                   (or (= back 1)
                                       (let ((c (aref bytes (- n back -1))))
                                         (case b
                                           (#xE0 (<= #xA0 c #xBF))
                                           (#xED (<= #x80 c #x9F))
                                           (#xF0 (<= #x90 c #xBF))
                                           (#xF4 (<= #x80 c #x8F))
                                           (t t)))))
                              back
                              0)))))))
    0))

(defun text-decoder-decode-other (state bytes stream)
  "Decode BYTES with the decoder of clairn/encoding that STATE has."
  (multiple-value-bind (string errors)
      (stream-decode (tds-decoder state) bytes :stream stream)
    (when (and errors (tds-fatal state))
      (stream-decoder-reset (tds-decoder state))
      (setf (tds-bom-seen state) nil)
      (throw-type-error "The encoded data was not valid for encoding ~A"
                        (ascii-downcase (tds-encoding state))))
    (let ((string (lisp-string-to-utf16 string)))
      ;; a byte order mark of UTF-16 is dropped
      (when (and (not (tds-bom-seen state)) (> (length string) 0))
        (setf (tds-bom-seen state) t)
        (when (and (not (tds-ignore-bom state))
                   (member (tds-encoding state) '("UTF-16LE" "UTF-16BE") :test #'string=)
                   (char= (char string 0) (code-char #xFEFF)))
          (setf string (subseq string 1))))
      (unless stream (setf (tds-bom-seen state) nil))
      string)))

(defun text-decoder-decode (state input options)
  (let ((bytes (cond ((eq input :undefined) (copy-seq *no-bytes*))
                     ((buffer-source-bytes input))
                     (t (throw-type-error "The input of TextDecoder.decode must be an ArrayBuffer or a view"))))
        (stream (and (js-object-p options) (truthy (js-get options (key "stream")))))
        (start 0))
    (declare (type ta-bytes bytes))
    (unless (or (js-object-p options) (eq options :undefined) (eq options :null))
      (throw-type-error "The options of TextDecoder.decode must be an object"))
    (when (tds-pending state)
      (setf bytes (concatenate 'ta-bytes (tds-pending state) bytes)
            (tds-pending state) nil))
    (when (tds-decoder state)
      (return-from text-decoder-decode (text-decoder-decode-other state bytes stream)))
    (let ((n (length bytes)))
      ;; the byte order mark
      (unless (tds-bom-seen state)
        (cond ((and (>= n 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF))
               (unless (tds-ignore-bom state) (setf start 3))
               (setf (tds-bom-seen state) t))
              ((and stream (< n 3)
                    (or (= n 0)
                        (and (= (aref bytes 0) #xEF) (or (= n 1) (= (aref bytes 1) #xBB)))))
               ;; maybe the beginning of a mark: wait for more
               (setf (tds-pending state) (and (> n 0) bytes))
               (return-from text-decoder-decode ""))
              (t (setf (tds-bom-seen state) t))))
      (let ((end n))
        (cond (stream
               (let ((tail (utf8-incomplete-tail-length bytes)))
                 (when (> tail (- n start)) (setf tail 0))
                 (when (> tail 0)
                   (setf end (- n tail)
                         (tds-pending state) (subseq bytes end)))))
              (t (setf (tds-bom-seen state) nil)))
        (if (tds-fatal state)
            (or (utf8-decode-to-utf16 bytes :start start :end end)
                (progn
                  (setf (tds-pending state) nil (tds-bom-seen state) nil)
                  (throw-type-error "The encoded data was not valid for encoding utf-8")))
            (utf8-decode-to-utf16-lenient bytes :start start :end end))))))

(defun text-encoder-encode-into (string target)
  "Two values: the code units read and the bytes written."
  (declare (simple-string string))
  (let ((len (or (ta-len target) 0))
        (data (arraybuffer-data (ta-buffer target)))
        (offset (ta-offset target))
        (n (length string))
        (read 0) (written 0) (i 0))
    (declare (type ta-bytes data) (fixnum len n read written i))
    (macrolet ((out (byte) `(progn (setf (aref data (+ offset written)) ,byte) (incf written))))
      (loop while (< i n)
            do (let ((c (char-code (schar string i)))
                     (units 1))
                 (cond ((and (high-surrogate-code-p c) (< (1+ i) n)
                             (low-surrogate-code-p (char-code (schar string (1+ i)))))
                        (setf c (combine-surrogates c (char-code (schar string (1+ i))))
                              units 2))
                       ((surrogate-code-p c) (setf c #xFFFD)))
                 (let ((size (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4))))
                   (when (> (+ written size) len) (return))
                   (case size
                     (1 (out c))
                     (2 (out (logior #xC0 (ash c -6)))
                        (out (logior #x80 (logand c #x3F))))
                     (3 (out (logior #xE0 (ash c -12)))
                        (out (logior #x80 (logand (ash c -6) #x3F)))
                        (out (logior #x80 (logand c #x3F))))
                     (t (out (logior #xF0 (ash c -18)))
                        (out (logior #x80 (logand (ash c -12) #x3F)))
                        (out (logior #x80 (logand (ash c -6) #x3F)))
                        (out (logior #x80 (logand c #x3F)))))
                   (incf read units)
                   (incf i units)))))
    (values read written)))

(defun text-decoder-encoding (label)
  "The name of the encoding that LABEL names, or NIL when TextDecoder does
not take it (an unknown label or one of the replacement encoding)."
  (let ((name (get-encoding
               (string-trim '(#\Tab #\Newline #\Page #\Return #\Space) label))))
    (and name (string/= name "replacement") name)))

(define-realm-initializer init-text-coding (realm)
  (let ((global (realm-global realm)))
    (defnative global "structuredClone" 1 (this value options &argc argc)
      (when (= argc 0)
        (throw-type-error "structuredClone requires 1 argument, but only 0 present"))
      (let ((transfer '()))
        (cond ((or (eq options :undefined) (eq options :null)))
              ((js-object-p options)
               (let ((list (js-get options (key "transfer"))))
                 (unless (eq list :undefined)
                   (setf transfer (iterable-to-list list)))))
              (t (throw-type-error "The options of structuredClone must be an object")))
        (structured-clone value transfer)))
    ;; TextEncoder
    (let* ((proto (make-object))
           (ctor (make-native-constructor
                  "TextEncoder" 0
                  (native (new-target)
                    (when (eq new-target :undefined)
                      (throw-type-error "Constructor TextEncoder requires 'new'"))
                    (make-js-text-codec
                     :shape (root-shape (get-prototype-from-constructor
                                         new-target :textencoder-prototype))
                     :slots +no-slots+))
                  proto)))
      (setf (intrinsic :textencoder-prototype realm) proto)
      (defglobal "TextEncoder" ctor)
      (flet ((check (this)
               (unless (and (js-text-codec-p this) (null (text-codec-state this)))
                 (throw-type-error "this is not a TextEncoder"))))
        (defgetter proto "encoding" (this) (check this) "utf-8")
        (defnative proto "encode" 0 (this input)
          (check this)
          (make-uint8-array (utf8-encode-utf16 (if (eq input :undefined) "" (to-string input)))))
        (defnative proto "encodeInto" 2 (this source destination)
          (check this)
          (let ((string (to-string source)))
            (unless (and (js-typed-array-p destination) (eq (ta-kind destination) :uint8))
              (throw-type-error "The destination of TextEncoder.encodeInto must be a Uint8Array"))
            (multiple-value-bind (read written) (text-encoder-encode-into string destination)
              (let ((result (make-object)))
                (create-data-property result (key "read") read)
                (create-data-property result (key "written") written)
                result)))))
      (put proto *symbol-to-string-tag* "TextEncoder" +attr-configurable+))
    ;; TextDecoder
    (let* ((proto (make-object))
           (ctor (make-native-constructor
                  "TextDecoder" 0
                  (native (new-target label options)
                    (when (eq new-target :undefined)
                      (throw-type-error "Constructor TextDecoder requires 'new'"))
                    (let ((encoding (if (eq label :undefined)
                                        "UTF-8"
                                        (text-decoder-encoding (utf16-to-lisp-string (to-string label))))))
                      (unless encoding
                        (throw-range-error "The encoding label ~A is not supported" (display label)))
                    (unless (or (js-object-p options) (eq options :undefined) (eq options :null))
                      (throw-type-error "The options of TextDecoder must be an object"))
                    (let ((state (make-text-decoder-state
                                  :encoding encoding
                                  :decoder (and (string/= encoding "UTF-8")
                                                (make-stream-decoder encoding)))))
                      (when (js-object-p options)
                        (setf (tds-fatal state) (truthy (js-get options (key "fatal")))
                              (tds-ignore-bom state) (truthy (js-get options (key "ignoreBOM")))))
                      (make-js-text-codec
                       :shape (root-shape (get-prototype-from-constructor
                                           new-target :textdecoder-prototype))
                       :slots +no-slots+ :state state))))
                  proto)))
      (setf (intrinsic :textdecoder-prototype realm) proto)
      (defglobal "TextDecoder" ctor)
      (flet ((state (this)
               (unless (and (js-text-codec-p this) (text-codec-state this))
                 (throw-type-error "this is not a TextDecoder"))
               (text-codec-state this)))
        (defgetter proto "encoding" (this) (ascii-downcase (tds-encoding (state this))))
        (defgetter proto "fatal" (this) (tds-fatal (state this)))
        (defgetter proto "ignoreBOM" (this) (tds-ignore-bom (state this)))
        (defnative proto "decode" 0 (this input options)
          (text-decoder-decode (state this) input options)))
      (put proto *symbol-to-string-tag* "TextDecoder" +attr-configurable+))
    ;; base64
    (defnative global "btoa" 1 (this data &argc argc)
      (when (= argc 0)
        (throw-type-error "btoa requires 1 argument, but only 0 present"))
      (base64-encode-binary-string (to-string data)))
    (defnative global "atob" 1 (this data &argc argc)
      (when (= argc 0)
        (throw-type-error "atob requires 1 argument, but only 0 present"))
      (base64-forgiving-decode (to-string data)))))

;;; ---- atob, btoa

(defvar *base64-alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun throw-invalid-character-error (message)
  (js-throw (make-dom-exception "InvalidCharacterError" message 5)))

(defun base64-encode-binary-string (string)
  (declare (simple-string string))
  (let* ((n (length string))
         (out (make-string (* 4 (ceiling n 3))))
         (alphabet *base64-alphabet*)
         (o 0))
    (declare (simple-string alphabet) (fixnum n o))
    (dotimes (i n)
      (when (> (char-code (schar string i)) 255)
        (throw-invalid-character-error
         "The string to be encoded contains characters outside of the Latin1 range.")))
    (flet ((code (i) (if (< i n) (char-code (schar string i)) 0)))
      (loop for i of-type fixnum from 0 below n by 3
            do (let ((a (code i)) (b (code (+ i 1))) (c (code (+ i 2))))
                 (setf (schar out o) (schar alphabet (ash a -2))
                       (schar out (+ o 1)) (schar alphabet (logior (ash (logand a 3) 4) (ash b -4)))
                       (schar out (+ o 2)) (if (< (+ i 1) n)
                                               (schar alphabet (logior (ash (logand b 15) 2) (ash c -6)))
                                               #\=)
                       (schar out (+ o 3)) (if (< (+ i 2) n)
                                               (schar alphabet (logand c 63))
                                               #\=))
                 (incf o 4))))
    out))

(defvar *base64-digits*
  (let ((table (make-array 128 :element-type '(unsigned-byte 8) :initial-element 255)))
    (dotimes (i 64 table)
      (setf (aref table (char-code (char *base64-alphabet* i))) i))))

(defun base64-forgiving-decode (string)
  "The forgiving-base64 decode of the Infra Standard, as a binary string."
  (declare (simple-string string) (optimize speed))
  (flet ((fail ()
           (throw-invalid-character-error "The string to be decoded is not correctly encoded."))
         (space-p (c) (member c '(#\Tab #\Newline #\Page #\Return #\Space))))
    ;; Most data has no whitespace. Avoid building a copy of it.
    (let* ((data (if (find-if #'space-p string) (remove-if #'space-p string) string))
           (n (length data))
           (digits *base64-digits*))
      (declare (simple-string data) (fixnum n)
               (type (simple-array (unsigned-byte 8) (*)) digits))
      (when (and (plusp n) (zerop (mod n 4)) (char= (schar data (1- n)) #\=))
        (decf n)
        (when (char= (schar data (1- n)) #\=) (decf n)))
      (when (= 1 (mod n 4)) (fail))
      (let ((out (make-string (- n (ceiling n 4))))
            (o 0))
        (declare (fixnum o))
        (flet ((digit-at (i)
                 (let ((c (char-code (schar data i))))
                   (if (< c 128) (aref digits c) 255))))
          (declare (inline digit-at))
          (loop for i of-type fixnum from 0 below n by 4
                for a = (digit-at i)
                for b = (digit-at (1+ i))
                for c = (if (< (+ i 2) n) (digit-at (+ i 2)) 0)
                for d = (if (< (+ i 3) n) (digit-at (+ i 3)) 0)
                do (when (> (logior a b c d) 63) (fail))
                   (setf (schar out o) (code-char (logior (ash a 2) (ash b -4))))
                   (when (< (+ i 2) n)
                     (setf (schar out (1+ o)) (code-char (logior (ash (logand b 15) 4) (ash c -2)))))
                   (when (< (+ i 3) n)
                     (setf (schar out (+ o 2)) (code-char (logior (ash (logand c 3) 6) d))))
                   (incf o 3)))
        out))))

;;; Math.f16round lives here because the half-precision conversions do.
(define-realm-initializer init-math-f16round (realm)
  (let ((math (intrinsic :math realm)))
    (when (js-object-p math)
      (defnative math "f16round" 1 (this x)
        (let ((n (to-double x)))
          (norm-number (float16-bits-to-double (double-to-float16-bits n))))))))
