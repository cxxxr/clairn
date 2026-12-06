;;;; The operators: arithmetic, comparison, bitwise; on numbers and BigInts.

(defpackage :clairn/js/operators
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:+-infinity+ #:+infinity+ #:+nan+ #:f64* #:f64+ #:f64- #:f64/
                #:infinite-p #:minus-zero-p #:nan-p)
  (:import-from :clairn/js/numconv #:string-to-js-bigint)
  (:import-from :clairn/js/types #:js-bigint-p #:js-bigint-value #:js-object-p #:js-string-p
                #:js-symbol-p #:key #:make-js-bigint #:smi-p)
  (:import-from :clairn/js/objects #:js-has-property)
  (:import-from :clairn/js/convert #:+two31+ #:+two32+ #:display #:flat #:js-concat #:js-string<
                #:norm-int #:norm-number #:to-int32 #:to-js-string #:to-number #:to-numeric
                #:to-primitive #:to-property-key #:to-string #:to-uint32)
  (:import-from :clairn/js/function #:throw-range-error #:throw-type-error)
  (:export #:expt-by-squaring #:js-add #:js-add-generic #:js-bitand #:js-bitnot #:js-bitor
           #:js-bitxor #:js-div #:js-expt #:js-greater #:js-greater-equal
           #:js-greater-equal-generic #:js-greater-generic #:js-in #:js-increment #:js-less
           #:js-less-equal #:js-less-equal-generic #:js-less-generic #:js-mul #:js-mul-generic
           #:js-negate #:js-rem #:js-sar #:js-shl #:js-shr #:js-sub)
  ;; Forward declarations: this file calls these first; their definitions are in builtins-math.lisp
  ;; (which import them from here).
  (:export #:math-pow))
(in-package :clairn/js/operators)

(defun throw-mixed-bigint ()
  (throw-type-error "Cannot mix BigInt and other types, use explicit conversions"))

(defmacro define-numeric-slow (name (a b) number-form bigint-form)
  "The slow path of a binary numeric operator: A and B are converted with
ToNumeric; NUMBER-FORM computes with two numbers, BIGINT-FORM with two
Lisp integers (and returns a Lisp integer)."
  `(defun ,name (,a ,b)
     (let* ((,a (to-numeric ,a))
            (,b (to-numeric ,b)))
       (cond ((js-bigint-p ,a)
              (if (js-bigint-p ,b)
                  (let ((,a (js-bigint-value ,a)) (,b (js-bigint-value ,b)))
                    (make-js-bigint ,bigint-form))
                  (throw-mixed-bigint)))
             ((js-bigint-p ,b) (throw-mixed-bigint))
             (t ,number-form)))))

;;; ---- addition

(defun js-add-slow (a b)
  (let ((a (to-primitive a))
        (b (to-primitive b)))
    (cond ((or (js-string-p a) (js-string-p b))
           (js-concat (to-js-string a) (to-js-string b)))
          (t (let ((a (to-numeric a)) (b (to-numeric b)))
               (cond ((js-bigint-p a)
                      (if (js-bigint-p b)
                          (make-js-bigint (+ (js-bigint-value a) (js-bigint-value b)))
                          (throw-mixed-bigint)))
                     ((js-bigint-p b) (throw-mixed-bigint))
                     (t (js-add a b))))))))

(declaim (inline js-add))
(defun js-add (a b)
  (cond ((and (smi-p a) (smi-p b))
         (if (and (< -268435456 a 268435456) (< -268435456 b 268435456))
             (+ a b)                    ; cannot leave the smi range
             (let ((r (f64+ (float a 1d0) (float b 1d0))))
               (if (< -536870912d0 r 536870912d0) (values (truncate r)) r))))
        ((and (typep a 'double-float) (typep b 'double-float)) (f64+ a b))
        (t (js-add-generic a b))))

(defun js-add-generic (a b)
  (cond ((and (numberp a) (numberp b))
         (f64+ (float a 1d0) (float b 1d0)))
        ((and (stringp a) (stringp b)) (js-concat a b))
        ((and (js-string-p a) (js-string-p b)) (js-concat a b))
        (t (js-add-slow a b))))

;;; ---- subtraction, multiplication, division, remainder, exponentiation

(define-numeric-slow js-sub-slow (a b) (js-sub a b) (- a b))

(declaim (inline js-sub))
(defun js-sub (a b)
  (cond ((and (smi-p a) (smi-p b))
         (if (and (< -268435456 a 268435456) (< -268435456 b 268435456))
             (- a b)                    ; cannot leave the smi range
             (let ((r (f64- (float a 1d0) (float b 1d0))))
               (if (< -536870912d0 r 536870912d0) (values (truncate r)) r))))
        ((and (typep a 'double-float) (typep b 'double-float)) (f64- a b))
        ((and (numberp a) (numberp b)) (f64- (float a 1d0) (float b 1d0)))
        (t (js-sub-slow a b))))

(define-numeric-slow js-mul-slow (a b) (js-mul a b) (* a b))

(defun js-mul-generic (a b)
  (cond ((and (numberp a) (numberp b)) (f64* (float a 1d0) (float b 1d0)))
        (t (js-mul-slow a b))))

(declaim (inline js-mul))
(defun js-mul (a b)
  (cond ((and (smi-p a) (smi-p b))
         (if (and (< -23170 a 23170) (< -23170 b 23170))
             (let ((r (* a b)))
               (if (eql r 0)
                   (if (or (< a 0) (< b 0)) -0d0 0)
                   r))
             ;; the product may leave the smi range: multiply as doubles
             ;; (no bignum where fixnums are small)
             (let ((r (f64* (float a 1d0) (float b 1d0))))
               (cond ((= r 0d0) (if (or (< a 0) (< b 0)) -0d0 0))
                     ((< -536870912d0 r 536870912d0) (values (truncate r)))
                     (t r)))))
        ((and (typep a 'double-float) (typep b 'double-float)) (f64* a b))
        (t (js-mul-generic a b))))

(defun bigint-divide (a b)
  (when (zerop b) (throw-range-error "Division by zero"))
  (values (truncate a b)))

(defun bigint-remainder (a b)
  (when (zerop b) (throw-range-error "Division by zero"))
  (rem a b))

(define-numeric-slow js-div-slow (a b) (js-div a b) (bigint-divide a b))

(defun js-div (a b)
  (cond ((and (smi-p a) (smi-p b))
         (if (and (not (eql b 0)) (not (eql a 0)))
             (multiple-value-bind (q r) (truncate a b)
               (if (eql r 0) q (f64/ (float a 1d0) (float b 1d0))))
             (f64/ (float a 1d0) (float b 1d0))))
        ((and (numberp a) (numberp b)) (f64/ (float a 1d0) (float b 1d0)))
        (t (js-div-slow a b))))

(defun double-rem (x y)
  "The IEEE fmod of the doubles X and Y, exact."
  (declare (double-float x y))
  (cond ((or (nan-p x) (nan-p y) (infinite-p x) (= y 0d0)) +nan+)
        ((infinite-p y) x)
        ((= x 0d0) x)
        ((< (abs x) (abs y)) x)
        ((and (< (abs x) 9.007199254740992d15) (= x (ffloor x)) (= y (ffloor y)))
         ;; two integers: the remainder of integers
         (let ((r (rem (truncate x) (truncate y))))
           (if (and (eql r 0) (< x 0d0)) -0d0 (float r 1d0))))
        (t
         (multiple-value-bind (mx ex sx) (integer-decode-float x)
           (multiple-value-bind (my ey) (integer-decode-float y)
             (let* ((e (min ex ey))
                    (r (rem (ash mx (- ex e)) (ash my (- ey e)))))
               ;; R < MY * 2^(ey - e), exactly representable
               (let ((result (if (zerop r)
                                 0d0
                                 (let ((len (integer-length r)))
                                   (if (<= len 53)
                                       (scale-float (float r 1d0) e)
                                       ;; drop the zero low bits first
                                       (let ((shift (- len 53)))
                                         (scale-float (float (ash r (- shift)) 1d0)
                                                      (+ e shift))))))))
                 (if (< sx 0) (- result) result))))))))

(define-numeric-slow js-rem-slow (a b) (js-rem a b) (bigint-remainder a b))

(defun js-rem (a b)
  (cond ((and (smi-p a) (smi-p b))
         (cond ((eql b 0) +nan+)
               (t (let ((r (rem a b)))
                    (if (and (eql r 0) (< a 0)) -0d0 r)))))
        ((and (typep a 'double-float) (smi-p b) (> b 0)
              (< -9.007199254740992d15 a 9.007199254740992d15))
         ;; (an integral double and a positive integer, as once a sum
         ;; leaves the smi range: the remainder of integers)
         (let ((i (truncate (the (double-float -9.007199254740992d15 9.007199254740992d15) a))))
           (if (= (float i 1d0) a)
               (let ((r (rem i b)))
                 (if (eql r 0)
                     (if (minusp (float-sign a)) -0d0 0d0)
                     (float r 1d0)))
               (double-rem a (float b 1d0)))))
        ((and (numberp a) (numberp b))
         (double-rem (float a 1d0) (float b 1d0)))
        (t (js-rem-slow a b))))

(defun double-expt (x y)
  "Number::exponentiate on doubles."
  (declare (double-float x y))
  (cond ((nan-p y) +nan+)
        ((= y 0d0) 1d0)
        ((nan-p x) +nan+)
        ((infinite-p y)
         (let ((ax (abs x)))
           (cond ((= ax 1d0) +nan+)
                 ((> ax 1d0) (if (> y 0d0) +infinity+ 0d0))
                 (t (if (> y 0d0) 0d0 +infinity+)))))
        ((infinite-p x)
         (if (> x 0d0)
             (if (> y 0d0) +infinity+ 0d0)
             (let ((odd (and (= y (ffloor y)) (< (abs y) 9.007199254740992d15)
                             (oddp (truncate y)))))
               (if (> y 0d0)
                   (if odd +-infinity+ +infinity+)
                   (if odd -0d0 0d0)))))
        ((= x 0d0)
         (let ((odd (and (= y (ffloor y)) (< (abs y) 9.007199254740992d15)
                         (oddp (truncate y)))))
           (if (minus-zero-p x)
               (if (> y 0d0)
                   (if odd -0d0 0d0)
                   (if odd +-infinity+ +infinity+))
               (if (> y 0d0) 0d0 +infinity+))))
        ((and (< x 0d0) (/= y (ffloor y))) +nan+)
        ((and (= y (ffloor y)) (< (abs y) 1024d0))
         ;; an integral exponent: repeated squaring is exact when the result is
         (let* ((n (truncate y))
                (r (expt-by-squaring x (abs n))))
           (if (< n 0) (f64/ 1d0 r) r)))
        ((< x 0d0)
         ;; a large integral exponent
         (let ((r (float-expt (- x) y)))
           (if (and (< (abs y) 9.007199254740992d15) (oddp (truncate y))) (- r) r)))
        (t (float-expt x y))))

(defun expt-by-squaring (x n)
  (declare (double-float x) (fixnum n))
  (let ((result 1d0))
    (declare (double-float result))
    (loop
      (when (oddp n) (setf result (f64* result x)))
      (setf n (ash n -1))
      (when (= n 0) (return result))
      (setf x (f64* x x)))))

(defun float-expt (x y)
  "x^y for a positive finite X and a finite Y."
  (declare (double-float x y))
  (let ((l (* y (log x))))
    (cond ((> l 709.8d0) +infinity+)
          ((< l -745.2d0) 0d0)
          (t (let ((r (expt x y)))
               (if (realp r) (float r 1d0) +nan+))))))

(defun bigint-expt (a b)
  (when (< b 0) (throw-range-error "Exponent must be non-negative"))
  (when (and (> b 100000000) (not (<= -1 a 1)))
    (throw-range-error "Maximum BigInt size exceeded"))
  (expt a b))

(define-numeric-slow js-expt-slow (a b) (js-expt a b) (bigint-expt a b))

(defun js-expt (a b)
  (cond ((and (numberp a) (numberp b))
         ;; MATH-POW (builtins-math.lisp) is the same function as Math.pow
         (norm-number (math-pow (float a 1d0) (float b 1d0))))
        (t (js-expt-slow a b))))

;;; ---- unary

(defun js-negate (a)
  (cond ((smi-p a) (cond ((eql a 0) -0d0)
                         ((eql a -536870912) 536870912d0)
                         (t (- a))))
        ((typep a 'double-float) (- a))
        (t (let ((n (to-numeric a)))
             (if (js-bigint-p n)
                 (make-js-bigint (- (js-bigint-value n)))
                 (js-negate n))))))

(defun js-bitnot (a)
  (if (smi-p a)
      (lognot a)
      (let ((n (to-numeric a)))
        (if (js-bigint-p n)
            (make-js-bigint (lognot (js-bigint-value n)))
            (norm-int (lognot (to-int32 n)))))))

(defun js-increment (a delta)
  "a + delta for ++ and --: A is already ToNumeric'd."
  (cond ((smi-p a) (let ((r (+ a delta))) (if (smi-p r) r (float r 1d0))))
        ((typep a 'double-float) (f64+ a (float delta 1d0)))
        ((js-bigint-p a) (make-js-bigint (+ (js-bigint-value a) delta)))
        (t (js-add (to-number a) delta))))

;;; ---- bitwise

(declaim (inline wrap-int32))
(defun wrap-int32 (i)
  "The JavaScript number of the integer I taken modulo 2^32 as an int32."
  (if (smi-p i)
      i
      (let ((m (logand i #xFFFFFFFF)))
        (norm-int (if (>= m +two31+) (- m +two32+) m)))))

(defmacro define-bitwise (name slow-name (a b) int-form bigint-form)
  `(progn
     (define-numeric-slow ,slow-name (,a ,b)
       (let ((,a (to-int32 ,a)) (,b (to-int32 ,b)))
         (norm-int ,int-form))
       ,bigint-form)
     (declaim (inline ,name))
     (defun ,name (,a ,b)
       (if (and (smi-p ,a) (smi-p ,b))
           ,int-form
           (,slow-name ,a ,b)))))

(define-bitwise js-bitand js-bitand-slow (a b) (logand a b) (logand a b))
(define-bitwise js-bitor js-bitor-slow (a b) (logior a b) (logior a b))
(define-bitwise js-bitxor js-bitxor-slow (a b) (logxor a b) (logxor a b))

(defun bigint-shift (a count)
  (when (> count 1000000000)
    (unless (zerop a) (throw-range-error "Maximum BigInt size exceeded")))
  (ash a count))

(define-numeric-slow js-shl-slow (a b)
  (wrap-int32 (ash (to-int32 a) (logand (to-uint32 b) 31)))
  (bigint-shift a b))

(defun js-shl (a b)
  (if (and (smi-p a) (smi-p b))
      (wrap-int32 (ash a (logand b 31)))
      (js-shl-slow a b)))

(define-numeric-slow js-sar-slow (a b)
  (norm-int (ash (to-int32 a) (- (logand (to-uint32 b) 31))))
  (bigint-shift a (- b)))

(defun js-sar (a b)
  (if (and (smi-p a) (smi-p b))
      (ash a (- (logand b 31)))
      (js-sar-slow a b)))

(defun js-shr (a b)
  (if (and (smi-p a) (smi-p b) (>= a 0))
      (ash a (- (logand b 31)))
      (let ((a (to-numeric a)) (b (to-numeric b)))
        (when (or (js-bigint-p a) (js-bigint-p b))
          (throw-type-error "BigInts have no unsigned right shift, use >> instead"))
        (norm-int (ash (to-uint32 a) (- (logand (to-uint32 b) 31)))))))

;;; ---- comparison

(defun compare-bigint-number (big number)
  "-1, 0, 1, or NIL when NUMBER is NaN: BIG (a Lisp integer) against NUMBER."
  (cond ((integerp number) (cond ((< big number) -1) ((> big number) 1) (t 0)))
        ((nan-p number) nil)
        ((infinite-p number) (if (> number 0d0) -1 1))
        (t (let ((r (rational number)))
             (cond ((< big r) -1) ((> big r) 1) (t 0))))))

(defun js-compare-slow (a b left-first)
  "The abstract relational comparison a < b: T, NIL, or :undefined."
  (let (pa pb)
    (if left-first
        (setf pa (to-primitive a :number) pb (to-primitive b :number))
        (setf pb (to-primitive b :number) pa (to-primitive a :number)))
    (cond ((and (js-string-p pa) (js-string-p pb))
           (js-string< (flat pa) (flat pb)))
          ((and (js-bigint-p pa) (js-string-p pb))
           (let ((n (string-to-js-bigint (flat pb))))
             (if n (< (js-bigint-value pa) n) :undefined)))
          ((and (js-string-p pa) (js-bigint-p pb))
           (let ((n (string-to-js-bigint (flat pa))))
             (if n (< n (js-bigint-value pb)) :undefined)))
          (t
           (let ((na (to-numeric pa)) (nb (to-numeric pb)))
             (cond ((js-bigint-p na)
                    (if (js-bigint-p nb)
                        (< (js-bigint-value na) (js-bigint-value nb))
                        (let ((c (compare-bigint-number (js-bigint-value na) nb)))
                          (if c (< c 0) :undefined))))
                   ((js-bigint-p nb)
                    (let ((c (compare-bigint-number (js-bigint-value nb) na)))
                      (if c (> c 0) :undefined)))
                   ((or (nan-p na) (nan-p nb))
                    :undefined)
                   (t (< na nb))))))))

(declaim (inline js-less js-greater js-less-equal js-greater-equal))
(defun js-less (a b)
  (if (and (smi-p a) (smi-p b))
      (< a b)
      (js-less-generic a b)))
(defun js-greater (a b)
  (if (and (smi-p a) (smi-p b))
      (> a b)
      (js-greater-generic a b)))
(defun js-less-equal (a b)
  (if (and (smi-p a) (smi-p b))
      (<= a b)
      (js-less-equal-generic a b)))
(defun js-greater-equal (a b)
  (if (and (smi-p a) (smi-p b))
      (>= a b)
      (js-greater-equal-generic a b)))

(defun js-less-generic (a b)
  (if (and (numberp a) (numberp b))
      (< a b)
      (eq (js-compare-slow a b t) t)))
(defun js-greater-generic (a b)
  (if (and (numberp a) (numberp b))
      (> a b)
      (eq (js-compare-slow b a nil) t)))
(defun js-less-equal-generic (a b)
  (if (and (numberp a) (numberp b))
      (<= a b)
      (eq (js-compare-slow b a nil) nil)))
(defun js-greater-equal-generic (a b)
  (if (and (numberp a) (numberp b))
      (>= a b)
      (eq (js-compare-slow a b t) nil)))

;;; ---- in

(defun js-in (key object)
  (unless (js-object-p object)
    (throw-type-error "Cannot use 'in' operator to search for '~A' in ~A"
                      (if (js-symbol-p key) "symbol" (to-string key)) (display object)))
  (js-has-property object (to-property-key key)))
