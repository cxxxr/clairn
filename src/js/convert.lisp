;;;; Strings (ropes), type conversions, equality and typeof.

(defpackage :clairn/js/convert
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:+nan+ #:finite-p #:infinite-p #:minus-zero-p #:nan-p)
  (:import-from :clairn/js/numconv #:integer-to-double #:number-to-js-string #:string-to-js-bigint
                #:string-to-js-number)
  (:import-from :clairn/js/types #:%make-rope #:*realm* #:*symbol-has-instance*
                #:*symbol-to-primitive* #:+no-slots+ #:bound-target #:code #:fn-call
                #:host-object-class #:host-object-p #:intern-key #:intrinsic #:js-array
                #:js-array-length #:js-array-p #:js-bigint #:js-bigint-p #:js-bigint-value
                #:js-bound-p #:js-function #:js-object #:js-object-p #:js-proxy-p #:js-string-p
                #:js-symbol #:js-symbol-p #:key #:make-js-wrapper #:obj-shape #:proxy-handler
                #:proxy-target #:realm-bigint-prototype #:realm-boolean-prototype
                #:realm-number-prototype #:realm-string-prototype #:realm-symbol-prototype #:rope
                #:rope-left #:rope-length #:rope-p #:rope-right #:shape-vtable #:smi-p
                #:wrapper-value)
  (:import-from :clairn/js/shapes #:root-shape)
  (:import-from :clairn/js/objects #:call0 #:call1 #:callable-p #:get-method #:get-value
                #:integer-to-js-string #:js-get #:js-get-prototype-of #:js-set #:key-display
                #:norm-int #:same-value #:throw-range-error #:throw-type-error #:to-number
                #:to-uint32)
  (:export #:+two31+ #:+two32+ #:char-string #:display #:double-to-int32 #:flat #:flatten-rope
           #:get-value #:get-value-primitive #:integer-to-js-string #:is-array #:is-htmldda
           #:js-concat #:js-instance-of #:js-loose-equal #:js-strict-equal #:js-string-compare
           #:js-string-length #:js-string< #:js-string= #:js-typeof #:js-type-tag #:typeof-tag #:length-of #:make-wrapper
           #:norm-int #:norm-number #:ordinary-has-instance #:ordinary-to-primitive #:put-value
           #:relative-index #:same-value #:same-value-zero #:string-to-key #:throw-not-coercible
           #:to-boolean #:to-double #:to-index #:to-int32 #:to-integer-or-infinity #:to-js-string
           #:to-length #:to-number #:to-numeric #:to-object #:to-primitive #:to-property-key
           #:to-string #:to-uint16 #:to-uint32 #:truthy)
  ;; Forward declarations: this file calls these first; their definitions are in exotics.lisp
  ;; (which import them from here).
  (:export #:make-string-wrapper))
(in-package :clairn/js/convert)

;;; ---- strings

(defun flatten-rope (rope)
  (declare (optimize speed))
  (if (null (rope-right rope))
      (rope-left rope)
      (let* ((n (rope-length rope))
             (result (make-string n))
             (pos n)
             (stack (list rope)))
        (declare (fixnum n pos))
        (loop
          (when (null stack) (return))
          (let ((x (pop stack)))
            (loop
              ;; X is a string or a rope; go down its right spine
              (cond ((stringp x)
                     (let ((len (length (the simple-string x))))
                       (decf pos len)
                       (replace result (the simple-string x) :start1 pos))
                     (return))
                    ((null (rope-right x))
                     (setf x (rope-left x)))
                    (t (push (rope-left x) stack)
                       (setf x (rope-right x)))))))
        (setf (rope-left rope) result
              (rope-right rope) nil)
        result)))

(declaim (inline flat))
(defun flat (x)
  "The simple string of the JavaScript string X."
  (if (stringp x) x (flatten-rope x)))

(declaim (inline js-string-length))
(defun js-string-length (x)
  (if (stringp x) (length (the simple-string x)) (rope-length x)))

(defvar *rope-threshold* 48
  "Concatenations at least this long make a rope instead of a new string.")
(declaim (type fixnum *rope-threshold*))

(defun js-concat (a b)
  "The concatenation of the JavaScript strings A and B."
  (declare (optimize speed))
  (let* ((la (js-string-length a))
         (lb (js-string-length b))
         (n (+ la lb)))
    (declare (fixnum la lb n))
    (cond ((= la 0) b)
          ((= lb 0) a)
          ((>= n 536870000) (throw-range-error "Invalid string length"))
          ((and (< n *rope-threshold*) (stringp a) (stringp b))
           (let ((result (make-string n)))
             (replace result (the simple-string a))
             (replace result (the simple-string b) :start1 la)
             result))
          (t (%make-rope a b n 0)))))

(defun js-string= (a b)
  (declare (optimize speed) (simple-string a b))
  (or (eq a b)
      (let ((n (length a)))
        (and (= n (length b))
             (dotimes (i n t)
               (unless (char= (schar a i) (schar b i)) (return nil)))))))

(defun js-string< (a b)
  "True when A sorts before B by code units."
  (declare (optimize speed) (simple-string a b))
  (let ((la (length a)) (lb (length b)))
    (dotimes (i (min la lb) (< la lb))
      (let ((ca (schar a i)) (cb (schar b i)))
        (unless (char= ca cb)
          (return (char< ca cb)))))))

(defun js-string-compare (a b)
  "-1, 0 or 1 by code units."
  (declare (optimize speed) (simple-string a b))
  (let ((la (length a)) (lb (length b)))
    (dotimes (i (min la lb) (cond ((< la lb) -1) ((> la lb) 1) (t 0)))
      (let ((ca (schar a i)) (cb (schar b i)))
        (unless (char= ca cb)
          (return (if (char< ca cb) -1 1)))))))

(defvar *char-strings*
  (let ((v (make-array 256)))
    (dotimes (i 256 v) (setf (svref v i) (string (code-char i))))))

(declaim (inline char-string))
(defun char-string (char)
  "The one-character string of CHAR."
  (let ((code (char-code char)))
    (if (< code 256)
        (svref *char-strings* code)
        (string char))))

(defvar *small-integer-strings* (make-array 1024 :initial-element nil))

(defun integer-to-js-string (n)
  "The decimal string of the integer N."
  (flet ((digits (n)
           (if (and (typep n 'fixnum) (>= n 0))
               (let* ((len (cond ((< n 10) 1) ((< n 100) 2) ((< n 1000) 3) ((< n 10000) 4)
                                 ((< n 100000) 5) ((< n 1000000) 6) ((< n 10000000) 7)
                                 ((< n 100000000) 8) ((< n 1000000000) 9)
                                 (t (length (format nil "~D" n)))))
                      (s (make-string len)))
                 (if (> len 9)
                     (format nil "~D" n)
                     (let ((x n))
                       (declare (fixnum x))
                       (loop for i from (1- len) downto 0
                             do (multiple-value-bind (q r) (floor x 10)
                                  (setf (schar s i) (code-char (+ 48 r)))
                                  (setf x q)))
                       s)))
               (coerce (format nil "~D" n) 'simple-string))))
    (if (and (typep n 'fixnum) (<= 0 n 1023))
        (or (svref *small-integer-strings* n)
            (setf (svref *small-integer-strings* n) (digits n)))
        (digits n))))

;;; ---- errors (the constructors are in errors.lisp)

(defun display (value)
  "A short text for VALUE in an error message."
  (typecase value
    (string (if (> (length value) 40)
                (format nil "\"~A...\"" (subseq value 0 40))
                (format nil "\"~A\"" value)))
    (rope (display (flat value)))
    (js-symbol (key-display value))
    (js-function "function")
    (js-array "[object Array]")
    (js-object "#<Object>")
    (js-bigint (format nil "~Dn" (js-bigint-value value)))
    (t (case value
         ((t) "true") ((nil) "false") (:undefined "undefined") (:null "null")
         (t (if (numberp value) (number-to-js-string value) "?"))))))

;;; ---- ToPrimitive

(defun ordinary-to-primitive (object hint)
  (flet ((try (name)
           (let ((f (js-get object name)))
             (when (callable-p f)
               (let ((r (call0 f object)))
                 (unless (js-object-p r)
                   (return-from ordinary-to-primitive r)))))))
    (if (eq hint :string)
        (progn (try (key "toString")) (try (key "valueOf")))
        (progn (try (key "valueOf")) (try (key "toString"))))
    (throw-type-error "Cannot convert object to primitive value")))

(defun to-primitive (value &optional (hint :default))
  "ToPrimitive.  HINT is :default, :number or :string."
  (if (js-object-p value)
      (let ((exotic (js-get value *symbol-to-primitive*)))
        (cond ((or (eq exotic :undefined) (eq exotic :null))
               (ordinary-to-primitive value (if (eq hint :default) :number hint)))
              ((callable-p exotic)
               (let ((r (call1 exotic value (ecase hint
                                              (:default "default")
                                              (:number "number")
                                              (:string "string")))))
                 (if (js-object-p r)
                     (throw-type-error "Cannot convert object to primitive value")
                     r)))
              (t (throw-type-error "Symbol.toPrimitive is not a function"))))
      value))

;;; ---- ToBoolean

(defun truthy-slow (x)
  (typecase x
    (fixnum (/= x 0))
    (double-float (not (or (= x 0d0) (nan-p x))))
    (string (> (length x) 0))
    (symbol nil)                        ; :undefined and :null
    (rope (> (rope-length x) 0))
    (js-bigint (/= 0 (js-bigint-value x)))
    (t t)))

(defmacro truthy (form)
  "ToBoolean as a Lisp boolean."
  (let ((x (gensym)))
    `(let ((,x ,form))
       (cond ((eq ,x t) t)
             ((eq ,x nil) nil)
             (t (truthy-slow ,x))))))

(defun to-boolean (x) (truthy x))

;;; ---- ToNumber and friends

(defun to-number-slow (value)
  (typecase value
    (string (string-to-js-number value))
    (rope (string-to-js-number (flat value)))
    (js-symbol (throw-type-error "Cannot convert a Symbol value to a number"))
    (js-bigint (throw-type-error "Cannot convert a BigInt value to a number"))
    (js-object (to-number (to-primitive value :number)))
    (t (case value
         ((t) 1) ((nil) 0) (:null 0)
         (t +nan+)))))

(declaim (inline to-number))
(defun to-number (value)
  "ToNumber: a smi or a double."
  (if (numberp value) value (to-number-slow value)))

(defun to-numeric (value)
  "ToNumeric: a number or a JS-BIGINT."
  (cond ((numberp value) value)
        ((js-bigint-p value) value)
        (t (let ((p (to-primitive value :number)))
             (if (js-bigint-p p) p (to-number p))))))

(declaim (inline to-double))
(defun to-double (value)
  "ToNumber as a double-float."
  (let ((n (to-number value)))
    (if (typep n 'double-float) n (float (the fixnum n) 1d0))))

(declaim (inline norm-int))
(defun norm-int (i)
  "The JavaScript number of the Lisp integer I (below 2^53 in magnitude)."
  (if (smi-p i) i (float i 1d0)))

(defun norm-number (x)
  "The number X, as a smi when it is integral, small and not -0."
  (cond ((smi-p x) x)
        ((and (typep x 'double-float)
              (< -536870912d0 x 536870912d0)
              (= x (ffloor x))
              (not (and (= x 0d0) (minus-zero-p x))))
         (truncate x))
        ((integerp x) (integer-to-double x))
        (t x)))

(defconstant +two32+ 4294967296)
(defconstant +two31+ 2147483648)

(defun double-to-int32 (x)
  (declare (double-float x))
  (cond ((not (finite-p x)) 0)
        (t (let ((m (logand (truncate x) #xFFFFFFFF)))
             (if (>= m +two31+) (- m +two32+) m)))))

(defun to-int32-slow (value)
  (let ((n (to-number value)))
    (if (smi-p n) n (double-to-int32 n))))

(declaim (inline to-int32))
(defun to-int32 (value)
  "ToInt32: a Lisp integer in [-2^31, 2^31)."
  (if (smi-p value) value (to-int32-slow value)))

(defun to-uint32 (value)
  "ToUint32: a Lisp integer in [0, 2^32)."
  (let ((n (to-number value)))
    (cond ((smi-p n) (if (>= n 0) n (+ n +two32+)))
          ((not (finite-p n)) 0)
          (t (logand (truncate n) #xFFFFFFFF)))))

(defun to-uint16 (value) (logand (to-uint32 value) #xFFFF))

(defun to-integer-or-infinity (value)
  "ToIntegerOrInfinity: a Lisp integer (any size), or +infinity+ or +-infinity+."
  (let ((n (to-number value)))
    (cond ((integerp n) n)
          ((nan-p n) 0)
          ((infinite-p n) n)
          (t (truncate n)))))

(defun to-length (value)
  "ToLength: a Lisp integer in [0, 2^53 - 1]."
  (let ((n (to-integer-or-infinity value)))
    (cond ((not (integerp n)) (if (> n 0) 9007199254740991 0))
          ((<= n 0) 0)
          (t (min n 9007199254740991)))))

(defun to-index (value)
  "ToIndex: a Lisp integer, or a RangeError."
  (if (eq value :undefined)
      0
      (let ((n (to-integer-or-infinity value)))
        (if (and (integerp n) (<= 0 n 9007199254740991))
            n
            (throw-range-error "Invalid index")))))

(defun relative-index (value length default)
  "The index that VALUE (relative to LENGTH when negative) means in the
methods like slice; DEFAULT when VALUE is undefined."
  (if (eq value :undefined)
      default
      (let ((n (to-integer-or-infinity value)))
        (cond ((not (integerp n)) (if (> n 0) length 0))
              ((< n 0) (max 0 (+ length n)))
              (t (min n length))))))

;;; ---- ToString

(defun to-string-slow (value)
  (typecase value
    (rope (flatten-rope value))
    (fixnum (integer-to-js-string value))
    (double-float (number-to-js-string value))
    (js-symbol (throw-type-error "Cannot convert a Symbol value to a string"))
    (js-bigint (integer-to-js-string (js-bigint-value value)))
    (js-object (to-string (to-primitive value :string)))
    (t (case value
         ((t) "true") ((nil) "false") (:undefined "undefined") (:null "null")
         (t (if (integerp value)
                (integer-to-js-string value)
                (error "not a JavaScript value: ~S" value)))))))

(declaim (inline to-string))
(defun to-string (value)
  "ToString: a simple string."
  (if (stringp value) value (to-string-slow value)))

(defun to-js-string (value)
  "ToString that may return a rope."
  (if (js-string-p value) value (to-string-slow value)))

;;; ---- property keys

(defun string-to-key (string)
  "The property key of the string STRING."
  (declare (optimize speed) (simple-string string))
  (let ((n (length string)))
    (if (and (< 0 n 11)
             (let ((c (schar string 0)))
               (and (char<= #\0 c #\9)
                    (or (= n 1) (char/= c #\0)))))
        (let ((value 0))
          (declare (type (integer 0 99999999999) value))
          (dotimes (i n (if (< value 4294967295) value (intern-key string)))
            (let ((d (- (char-code (schar string i)) 48)))
              (if (<= 0 d 9)
                  (setf value (+ (* value 10) d))
                  (return (intern-key string))))))
        (intern-key string))))

(defun to-property-key-slow (value)
  (typecase value
    (js-symbol value)
    (rope (string-to-key (flatten-rope value)))
    (double-float
     (if (and (<= 0d0 value 4294967294d0) (= value (ffloor value)))
         (truncate value)               ; -0 too: its string is "0"
         (intern-key (number-to-js-string value))))
    (fixnum (intern-key (integer-to-js-string value)))
    (js-object (let ((p (to-primitive value :string)))
                 (if (js-symbol-p p) p (to-property-key p))))
    (t (intern-key (to-string value)))))

(declaim (inline to-property-key))
(defun to-property-key (value)
  "ToPropertyKey: an integer, a PKEY or a JS-SYMBOL."
  (cond ((and (typep value 'fixnum) (>= value 0)) value)
        ((stringp value) (string-to-key value))
        (t (to-property-key-slow value))))

;;; ---- ToObject and property access on any value

(defun throw-not-coercible (value &optional key)
  (if key
      (throw-type-error "Cannot read properties of ~A (reading '~A')"
                        (if (eq value :null) "null" "undefined") (key-display key))
      (throw-type-error "Cannot convert undefined or null to object")))

(defun to-object (value)
  "ToObject."
  (cond ((js-object-p value) value)
        (t (typecase value
             (string (make-string-wrapper value))
             (rope (make-string-wrapper (flatten-rope value)))
             (number (make-wrapper (realm-number-prototype *realm*) value))
             (js-symbol (make-wrapper (realm-symbol-prototype *realm*) value))
             (js-bigint (make-wrapper (realm-bigint-prototype *realm*) value))
             (t (case value
                  ((t nil) (make-wrapper (realm-boolean-prototype *realm*) value))
                  (t (throw-not-coercible value))))))))

(defun make-wrapper (proto value)
  (let ((o (make-js-wrapper :shape (root-shape proto) :slots +no-slots+)))
    (setf (wrapper-value o) value)
    o))

(defun primitive-prototype (value &optional key)
  "The object where the properties of the primitive VALUE are looked up."
  (typecase value
    (string (realm-string-prototype *realm*))
    (number (realm-number-prototype *realm*))
    (rope (realm-string-prototype *realm*))
    (js-symbol (realm-symbol-prototype *realm*))
    (js-bigint (realm-bigint-prototype *realm*))
    (t (case value
         ((t nil) (realm-boolean-prototype *realm*))
         (t (throw-not-coercible value key))))))

(defun get-value-primitive (base key)
  (cond ((stringp base)
         (cond ((integerp key)
                (if (< key (length base))
                    (char-string (char base key))
                    (js-get (realm-string-prototype *realm*) key base)))
               ((eq key (key "length")) (length base))
               (t (js-get (realm-string-prototype *realm*) key base))))
        ((rope-p base)
         (if (eq key (key "length"))
             (rope-length base)
             (get-value-primitive (flatten-rope base) key)))
        (t (js-get (primitive-prototype base key) key base))))

(declaim (inline get-value))
(defun get-value (base key)
  "GetV: the property KEY (a property key) of any value BASE."
  (if (js-object-p base)
      (js-get base key base)
      (get-value-primitive base key)))

(defun put-value (base key value strict)
  "base[key] = value for any BASE."
  (cond ((js-object-p base)
         (or (js-set base key value base)
             (and strict
                  (throw-type-error "Cannot assign to read only property '~A' of object"
                                    (key-display key)))))
        ((or (eq base :undefined) (eq base :null))
         (throw-type-error "Cannot set properties of ~A (setting '~A')"
                           (if (eq base :null) "null" "undefined") (key-display key)))
        (t
         ;; a primitive: only a setter on the prototype can do something
         (let ((ok (and (not (and (js-string-p base)
                                  (or (eq key (key "length"))
                                      (and (integerp key) (< key (js-string-length base))))))
                        (js-set (primitive-prototype base) key value base))))
           (when (and strict (not ok))
             (throw-type-error "Cannot create property '~A' on ~A"
                               (key-display key) (display base))))))
  value)

;;; ---- typeof

(defparameter *typeof-names*
  #("number" "string" "function" "object" "symbol" "bigint" "boolean" "undefined"))

(defun typeof-tag (name)
  "The internal tag of a possible typeof result, or NIL."
  (position name *typeof-names* :test #'equal))

(declaim (inline js-type-tag))
(defun js-type-tag (value)
  "Index in *TYPEOF-NAMES*, for dispatch without string comparisons."
  (typecase value
    (number 0)
    (string 1)
    (js-function (if (fn-call value) 2 3))
    (js-object 3)
    (rope 1)
    (js-symbol 4)
    (js-bigint 5)
    (t (case value
         ((t nil) 6)
         (:undefined 7)
         (t 3)))))

(defun js-typeof (value)
  (svref *typeof-names* (js-type-tag value)))

;;; ---- equality

(defun js-strict-equal (a b)
  "a === b"
  (declare (optimize speed))
  (cond ((numberp a) (and (numberp b) (= a b)))
        ((stringp a)
         (cond ((stringp b) (js-string= a b))
               ((rope-p b) (js-string= a (flatten-rope b)))
               (t nil)))
        ((rope-p a)
         (cond ((stringp b) (js-string= (flatten-rope a) b))
               ((rope-p b) (js-string= (flatten-rope a) (flatten-rope b)))
               (t nil)))
        ((js-bigint-p a) (and (js-bigint-p b) (= (js-bigint-value a) (js-bigint-value b))))
        (t (eq a b))))

(defun bigint-equals-number (big number)
  (cond ((integerp number) (= (js-bigint-value big) number))
        ((not (finite-p number)) nil)
        (t (and (= number (ffloor number))
                (= (js-bigint-value big) (truncate number))))))

(defun js-loose-equal (a b)
  "a == b"
  (cond ((numberp a)
         (cond ((numberp b) (= a b))
               ((js-string-p b) (= a (to-number b)))
               ((js-bigint-p b) (bigint-equals-number b a))
               ((or (eq b t) (eq b nil)) (= a (if b 1 0)))
               ((js-object-p b) (js-loose-equal a (to-primitive b)))
               (t nil)))
        ((js-string-p a)
         (cond ((js-string-p b) (js-string= (flat a) (flat b)))
               ((numberp b) (= (to-number a) b))
               ((js-bigint-p b)
                (let ((n (string-to-js-bigint (flat a))))
                  (and n (= n (js-bigint-value b)))))
               ((or (eq b t) (eq b nil)) (= (to-number a) (if b 1 0)))
               ((js-object-p b) (js-loose-equal a (to-primitive b)))
               (t nil)))
        ((or (eq a :undefined) (eq a :null))
         (or (eq b :undefined) (eq b :null)
             (and (js-object-p b) (is-htmldda b))))
        ((or (eq a t) (eq a nil))
         (if (or (eq b t) (eq b nil))
             (eq a b)
             (js-loose-equal (if a 1 0) b)))
        ((js-bigint-p a)
         (cond ((js-bigint-p b) (= (js-bigint-value a) (js-bigint-value b)))
               ((numberp b) (bigint-equals-number a b))
               ((js-string-p b)
                (let ((n (string-to-js-bigint (flat b))))
                  (and n (= n (js-bigint-value a)))))
               ((or (eq b t) (eq b nil)) (= (js-bigint-value a) (if b 1 0)))
               ((js-object-p b) (js-loose-equal a (to-primitive b)))
               (t nil)))
        ((js-symbol-p a)
         (cond ((js-object-p b) (js-loose-equal a (to-primitive b)))
               (t (eq a b))))
        ((js-object-p a)
         (cond ((js-object-p b) (eq a b))
               ((or (eq b :undefined) (eq b :null)) (is-htmldda a))
               (t (js-loose-equal (to-primitive a) b))))
        (t (eq a b))))

(defun is-htmldda (object)
  "True for the object that behaves like undefined (document.all)."
  (and (host-object-p object)
       (eq (host-object-class object) :htmldda)))

(defun same-value (a b)
  "SameValue (Object.is)."
  (cond ((numberp a)
         (and (numberp b)
              (cond ((and (integerp a) (integerp b)) (= a b))
                    (t (let ((x (float a 1d0)) (y (float b 1d0)))
                         (cond ((nan-p x) (nan-p y))
                               ((nan-p y) nil)
                               ((= x y) (or (/= x 0d0)
                                            (eq (minus-zero-p x) (minus-zero-p y))))
                               (t nil)))))))
        (t (js-strict-equal a b))))

(defun same-value-zero (a b)
  "SameValueZero (Map, Set, includes)."
  (cond ((numberp a)
         (and (numberp b)
              (or (= a b)
                  (and (nan-p a) (nan-p b)))))
        (t (js-strict-equal a b))))

;;; ---- iteration helpers used everywhere

(defun js-instance-of (value constructor)
  "value instanceof constructor"
  (unless (js-object-p constructor)
    (throw-type-error "Right-hand side of 'instanceof' is not callable"))
  (let ((method (get-method constructor *symbol-has-instance*)))
    (if (not (eq method :undefined))
        (if (eq method (intrinsic :function-has-instance))
            (ordinary-has-instance constructor value)
            (truthy (call1 method constructor value)))
        (progn
          (unless (callable-p constructor)
            (throw-type-error "Right-hand side of 'instanceof' is not callable"))
          (ordinary-has-instance constructor value)))))

(defun ordinary-has-instance (constructor value)
  (cond ((not (callable-p constructor)) nil)
        ((js-bound-p constructor)
         (js-instance-of value (bound-target constructor)))
        ((not (js-object-p value)) nil)
        (t (let ((proto (js-get constructor (key "prototype"))))
             (unless (js-object-p proto)
               (throw-type-error "Function has non-object prototype in instanceof check"))
             (let ((o value))
               (loop
                 (setf o (js-get-prototype-of o))
                 (cond ((eq o :null) (return nil))
                       ((eq o proto) (return t)))))))))

(defun is-array (value)
  "IsArray."
  (cond ((js-array-p value) t)
        ((js-proxy-p value)
         (when (eq (proxy-handler value) :null)
           (throw-type-error "Cannot perform 'IsArray' on a proxy that has been revoked"))
         (is-array (proxy-target value)))
        (t nil)))

(defun length-of (object)
  "LengthOfArrayLike: a Lisp integer."
  (if (and (js-array-p object) (null (shape-vtable (obj-shape object))))
      (js-array-length object)
      (to-length (js-get object (key "length")))))
