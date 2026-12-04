;;;; IEEE 754 doubles for the JavaScript engine: NaN, the infinities, -0,
;;;; arithmetic that never signals, and the bits of doubles and singles.
;;;;
;;;; This is the only file of the engine with #+sbcl / #+clysm.
;;;;
;;;; What the engine must do so that JavaScript arithmetic never signals:
;;;;
;;;;  1. Wrap each entry point of the embedding API (whatever runs JavaScript
;;;;     code or calls into numconv) in WITH-FLOAT-TRAPS-MASKED-PORTABLY.
;;;;     SBCL: it masks the traps for the dynamic extent of the body (the
;;;;     state is per thread; saving and restoring it costs some tens of
;;;;     nanoseconds, so do it once at the entry, not around each operation).
;;;;     Inside, + - * / on doubles give the IEEE results.  clysm: it is
;;;;     PROGN; clysm has no trap mask.
;;;;
;;;;  2. Compute sums, differences, products and quotients of doubles whose
;;;;     result may be an infinity or NaN with F64+ F64- F64* F64/ (both
;;;;     arguments must be DOUBLE-FLOATs).  SBCL: the plain operators.
;;;;     clysm: the Wasm instructions, which never trap -- the generic
;;;;     operators of clysm signal FLOATING-POINT-OVERFLOW when finite
;;;;     operands give an infinity and DIVISION-BY-ZERO /
;;;;     FLOATING-POINT-INVALID-OPERATION for a zero divisor, at every
;;;;     safety level.  (Its generic operators applied to an operand that is
;;;;     already an infinity or NaN give the IEEE result, and comparisons
;;;;     with NaN are false, as on SBCL with the traps masked.)
;;;;
;;;;  3. Never give an infinity or NaN to FLOOR, TRUNCATE, ROUND, RATIONAL,
;;;;     INTEGER-DECODE-FLOAT, SCALE-FLOAT...: test with FINITE-P first.
;;;;     SQRT of a negative double is a complex in Common Lisp, and EXP,
;;;;     EXPT, LOG signal at the edges on both implementations: the Math
;;;;     functions must test their arguments.
;;;;
;;;;  4. Test for NaN with NAN-P, not with (/= x x): outside the masked
;;;;     region SBCL signals for a comparison with NaN.
;;;;
;;;;  5. Do not write (f64- x x) with one variable twice: SBCL simplifies
;;;;     it to 0 although it is NaN for an infinity.  Two variables holding
;;;;     the same value are computed properly, which is what an interpreter
;;;;     has anyway.
;;;;
;;;; Without #+sbcl or #+clysm the definitions are ANSI Common Lisp, good
;;;; for an implementation whose arithmetic does not trap (they were run on
;;;; SBCL with the traps masked).

(defpackage :clairn/js/float
  (:use :cl :clairn/util)
  (:export #:+-infinity+ #:+infinity+ #:+nan+ #:double-bits #:double-to-float32-bits #:f64* #:f64+
           #:f64- #:f64/ #:finite-p #:float32-bits-to-double #:infinite-p #:js-fround
           #:make-double-from-bits #:minus-zero-p #:nan-p #:with-float-traps-masked-portably))
(in-package :clairn/js/float)

;;; ---- the special values

#+sbcl
(progn
  (defconstant +infinity+ sb-ext:double-float-positive-infinity)
  (defconstant +-infinity+ sb-ext:double-float-negative-infinity)
  ;; the canonical quiet NaN, 7FF8000000000000
  (defconstant +nan+ (sb-kernel:make-double-float #x7FF80000 0)))

#+clysm
(progn
  (defconstant +infinity+ (sys::%make-double-from-parts 0 2047 0 0))
  (defconstant +-infinity+ (sys::%make-double-from-parts 1 2047 0 0))
  (defconstant +nan+ (sys::%make-double-from-parts 0 2047 #x2000000 0)))

#-(or sbcl clysm)
(progn
  ;; ANSI has no way to name these values; this works where the arithmetic
  ;; of the implementation does not trap.
  (defvar +infinity+
    (or (handler-case (* most-positive-double-float 2d0) (error () nil))
        (error "clairn/js: no way to make an infinity on this implementation")))
  (defvar +-infinity+ (- +infinity+))
  (defvar +nan+
    (or (handler-case (- +infinity+ +infinity+) (error () nil))
        (error "clairn/js: no way to make NaN on this implementation"))))

;;; ---- predicates (any JavaScript number: an integer or a double)

(declaim (inline nan-p infinite-p finite-p minus-zero-p))

(defun nan-p (x)
  "True when X is NaN."
  #+sbcl (and (floatp x) (sb-ext:float-nan-p x))
  #+clysm (and (floatp x) (sys::%double-nan-p x))
  #-(or sbcl clysm) (and (floatp x) (/= x x)))

(defun infinite-p (x)
  "True when X is +Infinity or -Infinity."
  #+sbcl (and (floatp x) (sb-ext:float-infinity-p x))
  #+clysm (and (floatp x)
               (= (the fixnum (sys::%double-exponent x)) 2047)
               (not (sys::%double-nan-p x)))
  #-(or sbcl clysm) (and (floatp x) (> (abs x) most-positive-double-float)))

(defun finite-p (x)
  "True when X is neither NaN nor an infinity."
  #+sbcl (or (not (floatp x))
             (not (or (sb-ext:float-infinity-p x) (sb-ext:float-nan-p x))))
  #+clysm (or (not (floatp x))
              (/= (the fixnum (sys::%double-exponent x)) 2047))
  #-(or sbcl clysm) (or (not (floatp x)) (<= (abs x) most-positive-double-float)))

(defun minus-zero-p (x)
  "True when X is -0."
  (eql x -0d0))

;;; ---- arithmetic that never signals

(defmacro with-float-traps-masked-portably (&body body)
  "Run BODY so that double arithmetic gives the IEEE results instead of
signalling (see the head of this file: clysm also needs F64+ and friends)."
  #+sbcl `(sb-int:with-float-traps-masked
              (:overflow :invalid :divide-by-zero :inexact :underflow)
            ,@body)
  #-sbcl `(progn ,@body))

#+sbcl
(progn
  (defmacro f64+ (a b) `(+ (the double-float ,a) (the double-float ,b)))
  (defmacro f64- (a b) `(- (the double-float ,a) (the double-float ,b)))
  (defmacro f64* (a b) `(* (the double-float ,a) (the double-float ,b)))
  (defmacro f64/ (a b) `(/ (the double-float ,a) (the double-float ,b))))

#+clysm
(progn
  (defmacro f64+ (a b) `(sys::%d+ (the double-float ,a) (the double-float ,b)))
  (defmacro f64- (a b) `(sys::%d- (the double-float ,a) (the double-float ,b)))
  (defmacro f64* (a b) `(sys::%d* (the double-float ,a) (the double-float ,b)))
  (defmacro f64/ (a b) `(sys::%d/ (the double-float ,a) (the double-float ,b))))

#-(or sbcl clysm)
(progn
  (defun %f64-sign (x) (if (minusp (float-sign x)) -1 1))
  (defun %f64-fallback (op a b)
    ;; the IEEE result of an operation that signalled
    (cond ((or (nan-p a) (nan-p b)) +nan+)
          ((eq op '/)
           (cond ((and (zerop b) (or (zerop a) (nan-p a))) +nan+)
                 ((and (infinite-p a) (infinite-p b)) +nan+)
                 ((or (zerop b) (infinite-p a))
                  (if (= (%f64-sign a) (%f64-sign b)) +infinity+ +-infinity+))
                 ((infinite-p b) (if (= (%f64-sign a) (%f64-sign b)) 0d0 -0d0))
                 (t (if (= (%f64-sign a) (%f64-sign b)) +infinity+ +-infinity+))))
          ((eq op '*)
           (cond ((or (and (zerop a) (infinite-p b)) (and (infinite-p a) (zerop b)))
                  +nan+)
                 (t (if (= (%f64-sign a) (%f64-sign b)) +infinity+ +-infinity+))))
          (t
           (let ((b (if (eq op '-) (- b) b)))
             (cond ((and (infinite-p a) (infinite-p b))
                    (if (= (%f64-sign a) (%f64-sign b)) a +nan+))
                   ((infinite-p a) a)
                   ((infinite-p b) b)
                   (t (if (plusp a) +infinity+ +-infinity+)))))))
  (defun f64+ (a b) (handler-case (+ a b) (arithmetic-error () (%f64-fallback '+ a b))))
  (defun f64- (a b) (handler-case (- a b) (arithmetic-error () (%f64-fallback '- a b))))
  (defun f64* (a b) (handler-case (* a b) (arithmetic-error () (%f64-fallback '* a b))))
  (defun f64/ (a b) (handler-case (/ a b) (arithmetic-error () (%f64-fallback '/ a b)))))

;;; ---- the bits of a double

(declaim (inline double-bits make-double-from-bits))

(defun double-bits (x)
  "The IEEE 754 representation of the double X: its high and its low 32
bits, as two non-negative integers."
  (declare (double-float x))
  #+sbcl
  (values (ldb (byte 32 0) (sb-kernel:double-float-high-bits x))
          (sb-kernel:double-float-low-bits x))
  #+clysm
  (let ((mant-hi (sys::%double-mant-hi x)))
    (declare (fixnum mant-hi))
    ;; the fields are fixnums; only the two results may be larger
    (values (+ (* (+ (* (the fixnum (sys::%double-sign x)) 2048)
                     (the fixnum (sys::%double-exponent x)))
                  1048576)
               (ash mant-hi -6))
            (+ (* (logand mant-hi 63) 67108864)
               (the fixnum (sys::%double-mant-lo x)))))
  #-(or sbcl clysm)
  (cond ((nan-p x) (values #x7FF80000 0))
        ((infinite-p x) (values (if (plusp x) #x7FF00000 #xFFF00000) 0))
        (t
         (multiple-value-bind (f e s) (integer-decode-float x)
           (let ((sign (if (minusp s) #x80000000 0)))
             (if (zerop f)
                 (values sign 0)
                 (let* ((n (integer-length f))
                        ;; the value is in [2^top, 2^(top+1))
                        (top (+ e n -1)))
                   (if (< top -1022)
                       ;; denormalized: the unit is 2^-1074
                       (let ((m (ash f (+ e 1074))))
                         (values (logior sign (ash m -32)) (logand m #xFFFFFFFF)))
                       (let ((m (logand (ash f (- 53 n)) #xFFFFFFFFFFFFF)))
                         (values (logior sign (ash (+ top 1023) 20) (ash m -32))
                                 (logand m #xFFFFFFFF)))))))))))

(defun make-double-from-bits (hi lo)
  "The double whose IEEE 754 representation has the high 32 bits HI and the
low 32 bits LO."
  #+sbcl
  (sb-kernel:make-double-float (if (>= hi #x80000000) (- hi #x100000000) hi) lo)
  #+clysm
  (sys::%make-double-from-parts
   (ash hi -31)
   (logand (ash hi -20) 2047)
   (+ (* (logand hi #xFFFFF) 64) (ash lo -26))
   (logand lo #x3FFFFFF))
  #-(or sbcl clysm)
  (let ((negative (>= hi #x80000000))
        (expo (logand (ash hi -20) 2047))
        (m (+ (* (logand hi #xFFFFF) #x100000000) lo)))
    (cond ((= expo 2047)
           (cond ((/= m 0) +nan+) (negative +-infinity+) (t +infinity+)))
          (t
           (let ((d (if (= expo 0)
                        (scale-float (float m 1d0) -1074)
                        (scale-float (float (+ m #x10000000000000) 1d0)
                                     (- expo 1075)))))
             (if negative (- d) d))))))

;;; ---- single floats (Float32Array, Math.fround)

(defun double-to-float32-bits (x)
  "The IEEE 754 single nearest to the double X (round to nearest, ties to
even; overflow to an infinity), as its 32 bits.  NaN is 7FC00000."
  (declare (double-float x))
  (cond ((nan-p x) #x7FC00000)
        ((infinite-p x) (if (plusp x) #x7F800000 #xFF800000))
        (t
         (multiple-value-bind (f e s) (integer-decode-float x)
           (let ((sign (if (minusp s) #x80000000 0)))
             (if (zerop f)
                 sign
                 (let* ((n (integer-length f))
                        (top (+ e n -1))  ; the value is in [2^top, 2^(top+1))
                        ;; bits to drop: keep 24, or the unit 2^-149 if denormalized
                        (drop (if (>= top -126) (- n 24) (- (+ e 149))))
                        (m (cond ((<= drop 0) (ash f (- drop)))
                                 ((> drop (+ n 1)) 0)
                                 (t
                                  (let* ((q (ash f (- drop)))
                                         (r (- f (ash q drop)))
                                         (half (ash 1 (1- drop))))
                                    (if (or (> r half) (and (= r half) (oddp q)))
                                        (1+ q)
                                        q))))))
                   (cond ((< top -126)
                          ;; M = 2^23 is the least normalized single
                          (+ sign m))
                         (t
                          (when (= m #x1000000)
                            (setf m #x800000 top (1+ top)))
                          (if (> top 127)
                              (+ sign #x7F800000)
                              (+ sign (* (+ top 127) #x800000) (- m #x800000))))))))))))

(defun float32-bits-to-double (bits)
  "The value, as a double, of the IEEE 754 single with the 32 bits BITS."
  (let ((negative (>= bits #x80000000))
        (expo (logand (ash bits -23) 255))
        (m (logand bits #x7FFFFF)))
    (declare (fixnum expo m))
    (cond ((= expo 255)
           (cond ((/= m 0) +nan+) (negative +-infinity+) (t +infinity+)))
          ((and (= expo 0) (= m 0)) (if negative -0d0 0d0))
          (t
           ;; exact: at most 24 bits, and every single is a normalized double
           (let ((d (if (= expo 0)
                        (scale-float (float m 1d0) -149)
                        (scale-float (float (+ m #x800000) 1d0) (- expo 150)))))
             (if negative (- d) d))))))

(defun js-fround (x)
  "Math.fround: the double X rounded to the nearest single, as a double."
  (declare (double-float x))
  #+clysm (sys::%single-to-double (sys::%double-to-single x))
  #+sbcl
  (cond ((not (finite-p x)) x)
        ;; 2^128 - 2^103, where rounding to nearest gives an infinity
        ((>= (abs x) 3.4028235677973366d38) (if (plusp x) +infinity+ +-infinity+))
        ;; an underflow is not trapped by default
        (t (coerce (coerce x 'single-float) 'double-float)))
  #-(or sbcl clysm) (float32-bits-to-double (double-to-float32-bits x)))
