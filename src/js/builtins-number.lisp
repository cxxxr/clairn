;;;; Built-ins: Number, BigInt, the global functions on numbers (parseInt,
;;;; parseFloat, isNaN, isFinite) and on URIs (encodeURI..., escape, unescape).

(defpackage :clairn/js/builtins-number
  (:use :cl :clairn.util)
  (:import-from :clairn/js/float #:+-infinity+ #:+infinity+ #:+nan+ #:finite-p #:infinite-p
                #:make-double-from-bits #:minus-zero-p #:nan-p)
  (:import-from :clairn/js/numconv #:%integer-to-decimal-string #:%shortest-digits
                #:bigint-to-js-string #:integer-to-double #:number-to-exponential #:number-to-fixed
                #:number-to-js-string #:number-to-precision #:number-to-radix-string
                #:parse-js-float #:parse-js-int #:string-to-js-bigint)
  (:import-from :clairn/js/types #:*symbol-to-string-tag* #:+attr-configurable+ #:+attr-none+
                #:intrinsic #:js-bigint-p #:js-bigint-value #:js-string-p #:js-wrapper-p
                #:make-js-bigint #:realm #:realm-bigint-prototype #:realm-global
                #:realm-number-prototype #:smi-p #:wrapper-value)
  (:import-from :clairn/js/shapes #:put)
  (:import-from :clairn/js/convert #:display #:flat #:make-wrapper #:norm-number #:to-index
                #:to-int32 #:to-integer-or-infinity #:to-number #:to-numeric #:to-primitive
                #:to-string)
  (:import-from :clairn/js/function #:&argc #:defnative #:get-prototype-from-constructor
                #:make-native-constructor #:native #:throw-error #:throw-range-error
                #:throw-syntax-error #:throw-type-error)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:export #:to-bigint))
(in-package :clairn/js/builtins-number)

;;; ---- helpers

(defun this-number-value (this method)
  "thisNumberValue."
  (cond ((numberp this) this)
        ((and (js-wrapper-p this) (numberp (wrapper-value this)))
         (wrapper-value this))
        (t (throw-type-error "~A requires that 'this' be a Number" method))))

(defun integral-number-p (x)
  "True when the number X is finite and has no fraction."
  (cond ((integerp x) t)
        ((not (finite-p x)) nil)
        ((>= (abs x) 4503599627370496d0) t)
        (t (= x (ffloor x)))))

(defun group-digits (digits)
  "The decimal DIGITS with a comma between the groups of three."
  (declare (simple-string digits))
  (let ((n (length digits)))
    (if (<= n 3)
        digits
        (let* ((commas (floor (1- n) 3))
               (out (make-string (+ n commas)))
               (o 0))
          (declare (fixnum o))
          (dotimes (i n)
            (when (and (> i 0) (zerop (mod (- n i) 3)))
              (setf (schar out o) #\,)
              (incf o))
            (setf (schar out o) (schar digits i))
            (incf o))
          out))))

(defun number-to-locale-string (x)
  "Number.prototype.toLocaleString without Intl: the en-US format, groups
of three digits and at most three digits of fraction."
  (cond ((nan-p x) "NaN")
        ((infinite-p x)
         (if (plusp x) (string (code-char #x221E)) (coerce (list #\- (code-char #x221E)) 'simple-string)))
        (t
         (let* ((negative (if (integerp x) (minusp x) (or (minusp x) (minus-zero-p x))))
                ;; the value times 1000, rounded half away from zero, from
                ;; the shortest digits of the number (as ICU does)
                (scaled
                  (cond ((integerp x) (* (abs x) 1000))
                        ((zerop x) 0)
                        (t (multiple-value-bind (digits k n) (%shortest-digits (abs x))
                             (let ((m (parse-integer digits :end k))
                                   (p (+ (- n k) 3)))
                               (if (>= p 0)
                                   (* m (expt 10 p))
                                   (let ((d (expt 10 (- p))))
                                     (multiple-value-bind (q r) (floor m d)
                                       (if (>= (* 2 r) d) (1+ q) q)))))))))
                (int (group-digits (%integer-to-decimal-string (floor scaled 1000))))
                (frac (mod scaled 1000))
                (frac-string
                  (if (zerop frac)
                      ""
                      (let ((s (make-string 4 :initial-element #\0)))
                        (setf (schar s 0) #\.)
                        (setf (schar s 1) (code-char (+ 48 (floor frac 100)))
                              (schar s 2) (code-char (+ 48 (mod (floor frac 10) 10)))
                              (schar s 3) (code-char (+ 48 (mod frac 10))))
                        (subseq s 0 (1+ (position #\0 s :test #'char/= :from-end t)))))))
           (coerce (concatenate 'string (if negative "-" "") int frac-string) 'simple-string)))))

;;; ---- BigInt conversions

(defun number-to-bigint (number)
  "NumberToBigInt: a JS-BIGINT, or a RangeError."
  (cond ((integerp number) (make-js-bigint number))
        ((integral-number-p number) (make-js-bigint (truncate number)))
        (t (throw-range-error
            "The number ~A cannot be converted to a BigInt because it is not an integer"
            (number-to-js-string number)))))

(defun to-bigint (value)
  "ToBigInt: a JS-BIGINT."
  (let ((prim (to-primitive value :number)))
    (cond ((js-bigint-p prim) prim)
          ((eq prim t) (make-js-bigint 1))
          ((eq prim nil) (make-js-bigint 0))
          ((js-string-p prim)
           (let ((n (string-to-js-bigint (flat prim))))
             (if n
                 (make-js-bigint n)
                 (throw-syntax-error "Cannot convert ~A to a BigInt" (display prim)))))
          (t (throw-type-error "Cannot convert ~A to a BigInt" (display prim))))))

(defun this-bigint-value (this method)
  "thisBigIntValue."
  (cond ((js-bigint-p this) this)
        ((and (js-wrapper-p this) (js-bigint-p (wrapper-value this)))
         (wrapper-value this))
        (t (throw-type-error "~A requires that 'this' be a BigInt" method))))

(defconstant +max-bigint-bits+ 67108864)

(defun bigint-as-uint-n (bits n)
  (cond ((and (>= n 0) (<= (integer-length n) bits)) n)
        ((> bits +max-bigint-bits+) (throw-range-error "Maximum BigInt size exceeded"))
        (t (ldb (byte bits 0) n))))

(defun bigint-as-int-n (bits n)
  (cond ((= bits 0) 0)
        ((< (integer-length n) bits) n)
        ;; here BITS is at most the length of N
        (t (let ((m (ldb (byte bits 0) n)))
             (if (logbitp (1- bits) m) (- m (ash 1 bits)) m)))))

;;; ---- URIs

(defun make-uri-set (characters)
  "A bit vector over the ASCII codes: 1 for the CHARACTERS."
  (let ((set (make-array 128 :element-type 'bit :initial-element 0)))
    (loop for c across characters do (setf (sbit set (char-code c)) 1))
    set))

(defvar *uri-unescaped*
  (make-uri-set "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_.!~*'()"))
(defvar *uri-unescaped-and-reserved*
  (make-uri-set "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_.!~*'();/?:@&=+$,#"))
(defvar *uri-reserved-and-hash* (make-uri-set ";/?:@&=+$,#"))
(defvar *uri-none* (make-uri-set ""))
(defvar *escape-unescaped*
  (make-uri-set "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789@*_+-./"))

(defun throw-uri-error ()
  (throw-error :uri-error "URI malformed"))

(declaim (inline hex-digit-char))
(defun hex-digit-char (n)
  (schar "0123456789ABCDEF" n))

(defun uri-encode (string unescaped)
  "Encode of ECMAScript: STRING with the characters outside the set
UNESCAPED as the %XX of their UTF-8 octets."
  (declare (optimize speed) (simple-string string) (simple-bit-vector unescaped))
  (let ((n (length string)) (size 0) (i 0))
    (declare (fixnum n size i))
    ;; the size of the result (and the lone surrogates)
    (loop while (< i n)
          do (let ((c (char-code (schar string i))))
               (cond ((< c #x80) (incf size (if (= 1 (sbit unescaped c)) 1 3)))
                     ((< c #x800) (incf size 6))
                     ((<= #xD800 c #xDBFF)
                      (incf i)
                      (unless (and (< i n) (<= #xDC00 (char-code (schar string i)) #xDFFF))
                        (throw-uri-error))
                      (incf size 12))
                     ((<= #xDC00 c #xDFFF) (throw-uri-error))
                     (t (incf size 9)))
               (incf i)))
    (if (= size n)
        string
        (let ((out (make-string size)) (o 0))
          (declare (fixnum o))
          (flet ((octet (b)
                   (declare (fixnum b))
                   (setf (schar out o) #\%
                         (schar out (+ o 1)) (hex-digit-char (ash b -4))
                         (schar out (+ o 2)) (hex-digit-char (logand b 15)))
                   (incf o 3)))
            (declare (inline octet))
            (setf i 0)
            (loop while (< i n)
                  do (let ((c (char-code (schar string i))))
                       (declare (fixnum c))
                       (incf i)
                       (cond ((< c #x80)
                              (if (= 1 (sbit unescaped c))
                                  (progn (setf (schar out o) (code-char c)) (incf o))
                                  (octet c)))
                             ((< c #x800)
                              (octet (logior #xC0 (ash c -6)))
                              (octet (logior #x80 (logand c #x3F))))
                             ((<= #xD800 c #xDBFF)
                              (let ((cp (+ #x10000 (ash (- c #xD800) 10)
                                           (- (char-code (schar string i)) #xDC00))))
                                (declare (fixnum cp))
                                (incf i)
                                (octet (logior #xF0 (ash cp -18)))
                                (octet (logior #x80 (logand (ash cp -12) #x3F)))
                                (octet (logior #x80 (logand (ash cp -6) #x3F)))
                                (octet (logior #x80 (logand cp #x3F)))))
                             (t
                              (octet (logior #xE0 (ash c -12)))
                              (octet (logior #x80 (logand (ash c -6) #x3F)))
                              (octet (logior #x80 (logand c #x3F))))))))
          out))))

(declaim (inline hex-value))
(defun hex-value (char)
  "The value of the hexadecimal digit CHAR, or -1."
  (let ((c (char-code char)))
    (cond ((<= 48 c 57) (- c 48))
          ((<= 65 c 70) (- c 55))
          ((<= 97 c 102) (- c 87))
          (t -1))))

(defun uri-decode (string preserved)
  "Decode of ECMAScript: STRING with its %XX escapes decoded as UTF-8,
except the escapes of the ASCII characters in the set PRESERVED."
  (declare (optimize speed) (simple-string string) (simple-bit-vector preserved))
  (let ((n (length string)))
    (declare (fixnum n))
    (if (not (find #\% string))
        string
        (let ((out (make-string n)) (o 0) (k 0))
          (declare (fixnum o k))
          (flet ((octet-at (k)
                   ;; the octet of the escape at K
                   (declare (fixnum k))
                   (unless (and (<= (+ k 3) n) (char= (schar string k) #\%))
                     (throw-uri-error))
                   (let ((h (hex-value (schar string (+ k 1))))
                         (l (hex-value (schar string (+ k 2)))))
                     (declare (fixnum h l))
                     (when (or (< h 0) (< l 0)) (throw-uri-error))
                     (+ (* h 16) l))))
            (declare (inline octet-at))
            (loop while (< k n)
                  do (let ((c (schar string k)))
                       (cond ((char/= c #\%)
                              (setf (schar out o) c)
                              (incf o) (incf k))
                             (t
                              (let ((b (octet-at k)))
                                (declare (fixnum b))
                                (cond ((< b #x80)
                                       (cond ((= 1 (sbit preserved b))
                                              (replace out string :start1 o :start2 k :end2 (+ k 3))
                                              (incf o 3))
                                             (t (setf (schar out o) (code-char b))
                                                (incf o)))
                                       (incf k 3))
                                      (t
                                       (let ((need 0) (cp 0) (lower #x80) (upper #xBF))
                                         (declare (fixnum need cp lower upper))
                                         (cond ((<= #xC2 b #xDF) (setf need 1 cp (logand b #x1F)))
                                               ((<= #xE0 b #xEF)
                                                (setf need 2 cp (logand b #x0F))
                                                (cond ((= b #xE0) (setf lower #xA0))
                                                      ((= b #xED) (setf upper #x9F))))
                                               ((<= #xF0 b #xF4)
                                                (setf need 3 cp (logand b #x07))
                                                (cond ((= b #xF0) (setf lower #x90))
                                                      ((= b #xF4) (setf upper #x8F))))
                                               (t (throw-uri-error)))
                                         (incf k 3)
                                         (dotimes (j need)
                                           (let ((c2 (octet-at k)))
                                             (declare (fixnum c2))
                                             (unless (<= lower c2 upper) (throw-uri-error))
                                             (setf cp (logior (ash cp 6) (logand c2 #x3F))
                                                   lower #x80 upper #xBF)
                                             (incf k 3)))
                                         (cond ((< cp #x10000)
                                                (setf (schar out o) (code-char cp))
                                                (incf o))
                                               (t
                                                (let ((v (- cp #x10000)))
                                                  (setf (schar out o) (code-char (+ #xD800 (ash v -10)))
                                                        (schar out (1+ o))
                                                        (code-char (+ #xDC00 (logand v #x3FF))))
                                                  (incf o 2)))))))))))))
          (subseq out 0 o)))))

(defun js-escape (string)
  "The escape function of Annex B."
  (declare (simple-string string))
  (let ((n (length string)) (size 0))
    (declare (fixnum n size))
    (dotimes (i n)
      (let ((c (char-code (schar string i))))
        (incf size (cond ((and (< c 128) (= 1 (sbit *escape-unescaped* c))) 1)
                         ((< c 256) 3)
                         (t 6)))))
    (if (= size n)
        string
        (let ((out (make-string size)) (o 0))
          (declare (fixnum o))
          (dotimes (i n)
            (let ((c (char-code (schar string i))))
              (cond ((and (< c 128) (= 1 (sbit *escape-unescaped* c)))
                     (setf (schar out o) (code-char c))
                     (incf o))
                    ((< c 256)
                     (setf (schar out o) #\%
                           (schar out (+ o 1)) (hex-digit-char (ash c -4))
                           (schar out (+ o 2)) (hex-digit-char (logand c 15)))
                     (incf o 3))
                    (t
                     (setf (schar out o) #\%
                           (schar out (+ o 1)) #\u
                           (schar out (+ o 2)) (hex-digit-char (ash c -12))
                           (schar out (+ o 3)) (hex-digit-char (logand (ash c -8) 15))
                           (schar out (+ o 4)) (hex-digit-char (logand (ash c -4) 15))
                           (schar out (+ o 5)) (hex-digit-char (logand c 15)))
                     (incf o 6)))))
          out))))

(defun js-unescape (string)
  "The unescape function of Annex B."
  (declare (simple-string string))
  (let ((n (length string)))
    (if (not (find #\% string))
        string
        (let ((out (make-string n)) (o 0) (k 0))
          (declare (fixnum o k))
          (flet ((hex (start count)
                   ;; the value of COUNT hexadecimal digits at START, or NIL
                   (and (<= (+ start count) n)
                        (let ((v 0))
                          (dotimes (j count v)
                            (let ((d (hex-value (schar string (+ start j)))))
                              (when (< d 0) (return nil))
                              (setf v (+ (* v 16) d))))))))
            (loop while (< k n)
                  do (let ((c (schar string k)) (v nil))
                       (cond ((char/= c #\%) (incf k))
                             ((and (< (1+ k) n) (char= (schar string (1+ k)) #\u)
                                   (setf v (hex (+ k 2) 4)))
                              (setf c (code-char v))
                              (incf k 6))
                             ((setf v (hex (1+ k) 2))
                              (setf c (code-char v))
                              (incf k 3))
                             (t (incf k)))
                       (setf (schar out o) c)
                       (incf o))))
          (subseq out 0 o)))))

;;; ---- the realm

(define-realm-initializer init-number (realm)
  (let* ((global (realm-global realm))
         (proto (realm-number-prototype realm))
         (ctor (make-native-constructor
                "Number" 1
                (native (new-target value &argc argc)
                  (let ((n (if (= argc 0)
                               0
                               (let ((prim (to-numeric value)))
                                 (if (js-bigint-p prim)
                                     (norm-number (integer-to-double (js-bigint-value prim)))
                                     prim)))))
                    (if (eq new-target :undefined)
                        n
                        (make-wrapper (get-prototype-from-constructor new-target :number) n))))
                proto)))
    (setf (intrinsic :number-constructor realm) ctor)
    (defglobal "Number" ctor)
    ;; the constants
    (put ctor "EPSILON" (scale-float 1d0 -52) +attr-none+)
    (put ctor "MAX_SAFE_INTEGER" 9007199254740991d0 +attr-none+)
    (put ctor "MIN_SAFE_INTEGER" -9007199254740991d0 +attr-none+)
    (put ctor "MAX_VALUE" (make-double-from-bits #x7FEFFFFF #xFFFFFFFF) +attr-none+)
    (put ctor "MIN_VALUE" (make-double-from-bits 0 1) +attr-none+)
    (put ctor "NaN" +nan+ +attr-none+)
    (put ctor "NEGATIVE_INFINITY" +-infinity+ +attr-none+)
    (put ctor "POSITIVE_INFINITY" +infinity+ +attr-none+)
    ;; the global functions
    (let ((parse-float (defnative global "parseFloat" 1 (this string)
                         (parse-js-float (to-string string))))
          (parse-int (defnative global "parseInt" 2 (this string radix)
                       (if (and (smi-p string) (or (eq radix :undefined) (eql radix 10)))
                           string
                           (let ((s (to-string string)))
                             (parse-js-int s (to-int32 radix)))))))
      (put ctor "parseFloat" parse-float)
      (put ctor "parseInt" parse-int)
      (setf (intrinsic :parse-float realm) parse-float
            (intrinsic :parse-int realm) parse-int))
    (defnative global "isNaN" 1 (this number)
      (and (nan-p (to-number number)) t))
    (defnative global "isFinite" 1 (this number)
      (and (finite-p (to-number number)) t))
    (defnative ctor "isFinite" 1 (this number)
      (and (numberp number) (finite-p number) t))
    (defnative ctor "isInteger" 1 (this number)
      (and (numberp number) (integral-number-p number) t))
    (defnative ctor "isNaN" 1 (this number)
      (and (numberp number) (nan-p number) t))
    (defnative ctor "isSafeInteger" 1 (this number)
      (and (numberp number) (integral-number-p number)
           (<= (abs number) 9007199254740991d0)))
    ;; the prototype
    (defnative proto "toString" 1 (this radix)
      (let ((x (this-number-value this "Number.prototype.toString")))
        (if (or (eq radix :undefined) (eql radix 10))
            (number-to-js-string x)
            (let ((r (to-integer-or-infinity radix)))
              (unless (and (integerp r) (<= 2 r 36))
                (throw-range-error "toString() radix must be between 2 and 36"))
              (number-to-radix-string x r)))))
    (defnative proto "toLocaleString" 0 (this)
      (number-to-locale-string (this-number-value this "Number.prototype.toLocaleString")))
    (defnative proto "valueOf" 0 (this)
      (this-number-value this "Number.prototype.valueOf"))
    (defnative proto "toFixed" 1 (this fraction-digits)
      (let ((x (this-number-value this "Number.prototype.toFixed"))
            (f (to-integer-or-infinity fraction-digits)))
        (unless (and (integerp f) (<= 0 f 100))
          (throw-range-error "toFixed() digits argument must be between 0 and 100"))
        (if (finite-p x)
            (number-to-fixed x f)
            (number-to-js-string x))))
    (defnative proto "toExponential" 1 (this fraction-digits)
      (let ((x (this-number-value this "Number.prototype.toExponential"))
            (f (to-integer-or-infinity fraction-digits)))
        (cond ((not (finite-p x)) (number-to-js-string x))
              ((not (and (integerp f) (<= 0 f 100)))
               (throw-range-error "toExponential() argument must be between 0 and 100"))
              (t (number-to-exponential x (if (eq fraction-digits :undefined) nil f))))))
    (defnative proto "toPrecision" 1 (this precision)
      (let ((x (this-number-value this "Number.prototype.toPrecision")))
        (if (eq precision :undefined)
            (number-to-js-string x)
            (let ((p (to-integer-or-infinity precision)))
              (cond ((not (finite-p x)) (number-to-js-string x))
                    ((not (and (integerp p) (<= 1 p 100)))
                     (throw-range-error "toPrecision() argument must be between 1 and 100"))
                    (t (number-to-precision x p)))))))))

(define-realm-initializer init-bigint (realm)
  (let* ((proto (realm-bigint-prototype realm))
         (ctor (make-native-constructor
                "BigInt" 1
                (native (new-target value)
                  (unless (eq new-target :undefined)
                    (throw-type-error "BigInt is not a constructor"))
                  (let ((prim (to-primitive value :number)))
                    (if (numberp prim)
                        (number-to-bigint prim)
                        (to-bigint prim))))
                proto)))
    (setf (intrinsic :bigint realm) proto
          (intrinsic :bigint-constructor realm) ctor)
    (defglobal "BigInt" ctor)
    (defnative ctor "asIntN" 2 (this bits bigint)
      (let ((bits (to-index bits))
            (n (js-bigint-value (to-bigint bigint))))
        (make-js-bigint (bigint-as-int-n bits n))))
    (defnative ctor "asUintN" 2 (this bits bigint)
      (let ((bits (to-index bits))
            (n (js-bigint-value (to-bigint bigint))))
        (make-js-bigint (bigint-as-uint-n bits n))))
    (defnative proto "toString" 0 (this radix)
      (let ((x (this-bigint-value this "BigInt.prototype.toString")))
        (if (eq radix :undefined)
            (bigint-to-js-string (js-bigint-value x) 10)
            (let ((r (to-integer-or-infinity radix)))
              (unless (and (integerp r) (<= 2 r 36))
                (throw-range-error "toString() radix must be between 2 and 36"))
              (bigint-to-js-string (js-bigint-value x) r)))))
    (defnative proto "toLocaleString" 0 (this)
      (let ((n (js-bigint-value (this-bigint-value this "BigInt.prototype.toLocaleString"))))
        (if (minusp n)
            (concatenate 'simple-string "-" (group-digits (bigint-to-js-string (- n) 10)))
            (group-digits (bigint-to-js-string n 10)))))
    (defnative proto "valueOf" 0 (this)
      (this-bigint-value this "BigInt.prototype.valueOf"))
    (put proto *symbol-to-string-tag* "BigInt" +attr-configurable+)))

(define-realm-initializer init-uri (realm)
  (let ((global (realm-global realm)))
    (defnative global "encodeURI" 1 (this uri)
      (uri-encode (to-string uri) *uri-unescaped-and-reserved*))
    (defnative global "encodeURIComponent" 1 (this component)
      (uri-encode (to-string component) *uri-unescaped*))
    (defnative global "decodeURI" 1 (this uri)
      (uri-decode (to-string uri) *uri-reserved-and-hash*))
    (defnative global "decodeURIComponent" 1 (this component)
      (uri-decode (to-string component) *uri-none*))
    (defnative global "escape" 1 (this string)
      (js-escape (to-string string)))
    (defnative global "unescape" 1 (this string)
      (js-unescape (to-string string)))))
