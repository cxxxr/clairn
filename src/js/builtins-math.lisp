;;;; Built-ins: Math.
;;;;
;;;; The elementary functions are computed here, with the algorithms of
;;;; fdlibm as V8 has them (src/base/ieee754.cc), from double additions,
;;;; subtractions, multiplications, divisions and square roots only: each of
;;;; those is correctly rounded on SBCL and on clysm, so both give the same
;;;; bits, and the same as V8 (compared on 12,000 arguments per function;
;;;; the exceptions are below).  The Lisp functions EXP, LOG, SIN... are not
;;;; used: they differ between implementations, signal at the edges, or
;;;; return complex numbers.
;;;;
;;;;  - sin, cos, tan of arguments above 2^20 pi/2 are reduced with integers
;;;;    (REM-PIO2-LARGE); about one result in a thousand there differs from
;;;;    V8's by one ulp.
;;;;  - pow is fdlibm's e_pow.c (error below 0.7 ulp) where V8 calls the C
;;;;    library: for an exponent that is not an integer, about one result in
;;;;    twenty differs from V8's by one ulp.  For an integral exponent it is
;;;;    correctly rounded (POW-INTEGRAL).
;;;;
;;;; Where fdlibm looks at the high word of a double, the code compares the
;;;; absolute value with the double that has that high word (the macros
;;;; HI<, HI<=, HI>=, HI>, HI=): taking a double apart costs bignums on clysm.
;;;; The constants are written as their bits, not in decimal, so that they
;;;; do not depend on the reader.

(defpackage :clairn/js/builtins-math
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:+-infinity+ #:+infinity+ #:+nan+ #:double-bits #:f64* #:f64+
                #:f64- #:f64/ #:finite-p #:infinite-p #:js-fround #:make-double-from-bits
                #:minus-zero-p #:nan-p)
  (:import-from :clairn/js/numconv #:%ratio-to-double #:%round-to-double)
  (:import-from :clairn/js/types #:*symbol-to-string-tag* #:+attr-configurable+ #:+attr-none+
                #:intrinsic #:realm #:smi-p)
  (:import-from :clairn/js/shapes #:make-object #:put)
  (:import-from :clairn/js/convert #:norm-int #:norm-number #:to-double #:to-int32 #:to-number
                #:to-uint32)
  (:import-from :clairn/js/function #:&argc #:&args #:defnative)
  (:import-from :clairn/js/operators #:expt-by-squaring #:math-pow)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer))
(in-package :clairn/js/builtins-math)

;;; ---- notation

(defmacro dbl (hi &optional (lo 0))
  "The double with the high word HI and the low word LO, as a literal."
  (make-double-from-bits hi lo))

(defmacro fd+ (a &rest more)
  (reduce (lambda (x y) `(f64+ ,x ,y)) more :initial-value a))
(defmacro fd- (a &rest more)
  (if more
      (reduce (lambda (x y) `(f64- ,x ,y)) more :initial-value a)
      `(- (the double-float ,a))))
(defmacro fd* (a &rest more)
  (reduce (lambda (x y) `(f64* ,x ,y)) more :initial-value a))
(defmacro fd/ (a b) `(f64/ ,a ,b))

(defmacro horner (x &rest coefficients)
  "c0 + x * (c1 + x * (c2 + ...))"
  (if (rest coefficients)
      `(fd+ ,(first coefficients) (fd* ,x (horner ,x ,@(rest coefficients))))
      (first coefficients)))

;;; AX is the absolute value of a double that is not NaN; WORD is a high word.
(defmacro hi< (ax word) `(< ,ax ,(make-double-from-bits word 0)))
(defmacro hi>= (ax word) `(>= ,ax ,(make-double-from-bits word 0)))
(defmacro hi<= (ax word) `(< ,ax ,(make-double-from-bits (1+ word) 0)))
(defmacro hi> (ax word) `(>= ,ax ,(make-double-from-bits (1+ word) 0)))
(defmacro hi= (ax word)
  `(and (>= ,ax ,(make-double-from-bits word 0))
        (< ,ax ,(make-double-from-bits (1+ word) 0))))

(declaim (inline math-negative-p))
(defun math-negative-p (x)
  "The sign bit of the double X (which is not NaN)."
  (declare (double-float x))
  (or (< x 0d0) (minus-zero-p x)))

(defun clear-low-word (x)
  "The double X with the low 32 bits of its representation cleared."
  (declare (double-float x))
  (multiple-value-bind (hi lo) (double-bits x)
    (declare (ignore lo))
    (make-double-from-bits hi 0)))

;;; The powers of two, 2^-1074 to 2^1023.
(defvar *pow2-table*
  (let ((table (make-array 2098 :element-type 'double-float :initial-element 1d0)))
    (loop for k from 1 to 1023
          do (setf (aref table (+ k 1074)) (f64* (aref table (+ k 1073)) 2d0)))
    (loop for k from -1 downto -1074
          do (setf (aref table (+ k 1074)) (f64* (aref table (+ k 1075)) 0.5d0)))
    table))
(declaim (type (simple-array double-float (2098)) *pow2-table*))

(defmacro pow2 (k)
  "2^K as a double, for K from -1074 to 1023."
  `(aref *pow2-table* (+ (the fixnum ,k) 1074)))

;;; ---- exp, expm1

(defmacro %ln2-hi () '(dbl #x3fe62e42 #xfee00000))
(defmacro %ln2-lo () '(dbl #x3dea39ef #x35793c76))
(defmacro %invln2 () '(dbl #x3ff71547 #x652b82fe))

(defun math-exp (x)
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((> x (dbl #x40862E42 #xFEFA39EF)) +infinity+)
        ((< x (dbl #xc0874910 #xD52D3051)) 0d0)
        (t
         (let ((ax (abs x)) (hi 0d0) (lo 0d0) (k 0))
           (declare (double-float ax hi lo) (fixnum k))
           (cond ((hi> ax #x3fd62e42)   ; |x| > 0.5 ln2
                  (if (hi< ax #x3FF0A2B2) ; and |x| < 1.5 ln2
                      (if (= x 1d0)
                          ;; the computation below gets the last bit of e
                          ;; wrong (V8 has the same special case)
                          (return-from math-exp (dbl #x4005BF0A #x8B145769))
                          (setf k (if (< x 0d0) -1 1)))
                      (setf k (truncate (fd+ (fd* (%invln2) x) (if (< x 0d0) -0.5d0 0.5d0)))))
                  (let ((dk (float k 1d0)))
                    (setf hi (fd- x (fd* dk (%ln2-hi)))
                          lo (fd* dk (%ln2-lo))
                          x (fd- hi lo))))
                 ((hi< ax #x3e300000)   ; |x| < 2^-28
                  (return-from math-exp (fd+ 1d0 x))))
           (let* ((tt (fd* x x))
                  (c (fd- x (fd* tt (horner tt
                                            (dbl #x3FC55555 #x5555553E)
                                            (dbl #xBF66C16C #x16BEBD93)
                                            (dbl #x3F11566A #xAF25DE2C)
                                            (dbl #xBEBBBD41 #xC5D26BF1)
                                            (dbl #x3E663769 #x72BEA4D0))))))
             (declare (double-float tt c))
             (if (= k 0)
                 (fd- 1d0 (fd- (fd/ (fd* x c) (fd- c 2d0)) x))
                 (let ((y (fd- 1d0 (fd- (fd- lo (fd/ (fd* x c) (fd- 2d0 c))) hi))))
                   (declare (double-float y))
                   (cond ((= k 1024) (fd* y 2d0 (pow2 1023)))
                         ((>= k -1021) (fd* y (pow2 k)))
                         (t (fd* y (pow2 (+ k 1000)) (pow2 -1000)))))))))))

(defun math-expm1 (x)
  (declare (double-float x))
  (when (nan-p x) (return-from math-expm1 x))
  (let ((ax (abs x)) (negative (math-negative-p x))
        (hi 0d0) (lo 0d0) (c 0d0) (k 0))
    (declare (double-float ax hi lo c) (fixnum k))
    (when (hi>= ax #x4043687A)          ; |x| >= 56 ln2
      (when negative (return-from math-expm1 -1d0))
      (when (> x (dbl #x40862E42 #xFEFA39EF))
        (return-from math-expm1 +infinity+)))
    (cond ((hi> ax #x3fd62e42)
           (cond ((hi< ax #x3FF0A2B2)
                  (if negative
                      (setf hi (fd+ x (%ln2-hi)) lo (fd- (%ln2-lo)) k -1)
                      (setf hi (fd- x (%ln2-hi)) lo (%ln2-lo) k 1)))
                 (t
                  (setf k (truncate (fd+ (fd* (%invln2) x) (if negative -0.5d0 0.5d0))))
                  (let ((dk (float k 1d0)))
                    (setf hi (fd- x (fd* dk (%ln2-hi)))
                          lo (fd* dk (%ln2-lo))))))
           (setf x (fd- hi lo)
                 c (fd- (fd- hi x) lo)))
          ((hi< ax #x3c900000)          ; |x| < 2^-54
           (return-from math-expm1 x)))
    (let* ((hfx (fd* 0.5d0 x))
           (hxs (fd* x hfx))
           (r1 (horner hxs 1d0
                       (dbl #xBFA11111 #x111110F4)
                       (dbl #x3F5A01A0 #x19FE5585)
                       (dbl #xBF14CE19 #x9EAADBB7)
                       (dbl #x3ED0CFCA #x86E65239)
                       (dbl #xBE8AFDB7 #x6E09C32D)))
           (tt (fd- 3d0 (fd* r1 hfx)))
           (e (fd* hxs (fd/ (fd- r1 tt) (fd- 6d0 (fd* x tt))))))
      (declare (double-float hfx hxs r1 tt e))
      (when (= k 0)
        (return-from math-expm1 (fd- x (fd- (fd* x e) hxs))))
      (setf e (fd- (fd* x (fd- e c)) c))
      (setf e (fd- e hxs))
      (cond ((= k -1) (fd- (fd* 0.5d0 (fd- x e)) 0.5d0))
            ((= k 1)
             (if (< x -0.25d0)
                 (fd* -2d0 (fd- e (fd+ x 0.5d0)))
                 (fd+ 1d0 (fd* 2d0 (fd- x e)))))
            ((or (< k 0) (> k 56))
             (let ((y (fd+ (fd- x e) 1d0)))
               (declare (double-float y))
               (setf y (if (= k 1024)
                           (fd* y 2d0 (pow2 1023))
                           (fd* y (pow2 k))))
               (fd- y 1d0)))
            ((< k 20)
             (fd* (fd+ (fd- x e) (fd- 1d0 (pow2 (- k)))) (pow2 k)))
            (t
             (fd* (fd+ (fd- x (fd+ e (pow2 (- k)))) 1d0) (pow2 k)))))))

;;; ---- log, log1p, log2, log10

(defmacro with-log-polynomial ((f hfsq s r) &body body)
  "With HFSQ = f^2/2, S = f/(2+f) and R, the polynomial of fdlibm's log."
  (let ((z (gensym)) (w (gensym)) (t1 (gensym)) (t2 (gensym)))
    `(let* ((,hfsq (fd* 0.5d0 ,f ,f))
            (,s (fd/ ,f (fd+ 2d0 ,f)))
            (,z (fd* ,s ,s))
            (,w (fd* ,z ,z))
            (,t1 (fd* ,w (horner ,w
                                 (dbl #x3FD99999 #x9997FA04)
                                 (dbl #x3FCC71C5 #x1D8E78AF)
                                 (dbl #x3FC39A09 #xD078C69F))))
            (,t2 (fd* ,z (horner ,w
                                 (dbl #x3FE55555 #x55555593)
                                 (dbl #x3FD24924 #x94229359)
                                 (dbl #x3FC74664 #x96CB03DE)
                                 (dbl #x3FC2F112 #xDF3E5244))))
            (,r (fd+ ,t2 ,t1)))
       (declare (double-float ,hfsq ,s ,z ,w ,t1 ,t2 ,r))
       ,@body)))

(defmacro with-log-argument ((x1 k) x threshold-word &body body)
  "For the positive finite double X = X1 * 2^K, with X1 in [T/2, T) where
T is the double of high word THRESHOLD-WORD (about the square root of 2)."
  (let ((m (gensym)) (e (gensym)))
    `(multiple-value-bind (,m ,e) (decode-float ,x)
       (declare (double-float ,m) (fixnum ,e))
       (let ((,x1 (fd* 2d0 ,m)) (,k (1- ,e)))
         (declare (double-float ,x1) (fixnum ,k))
         (when (>= ,x1 ,(make-double-from-bits threshold-word 0))
           (setf ,x1 ,m ,k ,e))
         ,@body))))

(defun math-log (x)
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((= x 0d0) +-infinity+)
        ((< x 0d0) +nan+)
        ((infinite-p x) x)
        (t
         (multiple-value-bind (m e) (decode-float x)
           (declare (double-float m) (fixnum e))
           ;; X0 in [1, 2) has the fraction bits of X
           (let* ((x0 (fd* 2d0 m)) (k (1- e)) (xn x0))
             (declare (double-float x0 xn) (fixnum k))
             (when (>= x0 (dbl #x3ff6a09c))
               (setf xn m k e))
             (let ((f (fd- xn 1d0)) (dk (float k 1d0)))
               (declare (double-float f dk))
               (if (or (< x0 (dbl #x3ff00001)) (>= x0 (dbl #x3ffffffe)))
                   ;; |f| < 2^-20
                   (if (= f 0d0)
                       (if (= k 0)
                           0d0
                           (fd+ (fd* dk (%ln2-hi)) (fd* dk (%ln2-lo))))
                       (let ((r (fd* f f (fd- 0.5d0 (fd* (dbl #x3fd55555 #x55555555) f)))))
                         (declare (double-float r))
                         (if (= k 0)
                             (fd- f r)
                             (fd- (fd* dk (%ln2-hi)) (fd- (fd- r (fd* dk (%ln2-lo))) f)))))
                   (let* ((s (fd/ f (fd+ 2d0 f)))
                          (z (fd* s s))
                          (w (fd* z z))
                          (t1 (fd* w (horner w
                                             (dbl #x3FD99999 #x9997FA04)
                                             (dbl #x3FCC71C5 #x1D8E78AF)
                                             (dbl #x3FC39A09 #xD078C69F))))
                          (t2 (fd* z (horner w
                                             (dbl #x3FE55555 #x55555593)
                                             (dbl #x3FD24924 #x94229359)
                                             (dbl #x3FC74664 #x96CB03DE)
                                             (dbl #x3FC2F112 #xDF3E5244))))
                          (r (fd+ t2 t1)))
                     (declare (double-float s z w t1 t2 r))
                     (if (and (>= x0 (dbl #x3ff6147a)) (< x0 (dbl #x3ff6b852)))
                         (let ((hfsq (fd* 0.5d0 f f)))
                           (declare (double-float hfsq))
                           (if (= k 0)
                               (fd- f (fd- hfsq (fd* s (fd+ hfsq r))))
                               (fd- (fd* dk (%ln2-hi))
                                    (fd- (fd- hfsq (fd+ (fd* s (fd+ hfsq r)) (fd* dk (%ln2-lo))))
                                         f))))
                         (if (= k 0)
                             (fd- f (fd* s (fd- f r)))
                             (fd- (fd* dk (%ln2-hi))
                                  (fd- (fd- (fd* s (fd- f r)) (fd* dk (%ln2-lo))) f))))))))))))

(defun math-log1p (x)
  (declare (double-float x))
  (when (nan-p x) (return-from math-log1p x))
  (let ((ax (abs x)) (k 1) (f 0d0) (c 0d0)
        (small nil))                    ; |f| < 2^-20 (fdlibm's hu = 0)
    (declare (double-float ax f c) (fixnum k))
    (when (< x (dbl #x3FDA827A))        ; 1 + x < sqrt(2)
      (cond ((>= ax 1d0)
             (return-from math-log1p (if (= x -1d0) +-infinity+ +nan+)))
            ((hi< ax #x3e200000)        ; |x| < 2^-29
             (return-from math-log1p
               (if (hi< ax #x3c900000)
                   x
                   (fd- x (fd* x x 0.5d0)))))
            ((or (> x 0d0) (hi<= ax #x3fd2bec4)) ; sqrt(2)/2 <= 1 + x
             (setf k 0 f x))))
    (when (infinite-p x) (return-from math-log1p x))
    (when (/= k 0)
      (let ((u (if (hi< ax #x43400000) (fd+ 1d0 x) x)))
        (declare (double-float u))
        (multiple-value-bind (m e) (decode-float u)
          (declare (double-float m) (fixnum e))
          ;; U = U0 * 2^K with U0 in [1, 2)
          (let ((u0 (fd* 2d0 m)))
            (declare (double-float u0))
            (setf k (1- e))
            (when (hi< ax #x43400000)
              (setf c (fd/ (if (> k 0)
                               (fd- 1d0 (fd- u x))
                               (fd- x (fd- u 1d0)))
                           u)))
            (cond ((< u0 (dbl #x3ff6a09e))
                   (setf f (fd- u0 1d0)
                         small (< u0 (dbl #x3ff00001))))
                  (t
                   (incf k)
                   (setf f (fd- m 1d0)
                         small (>= u0 (dbl #x3ffffffd)))))))))
    (let ((hfsq (fd* 0.5d0 f f)) (dk (float k 1d0)))
      (declare (double-float hfsq dk))
      (if small
          (if (= f 0d0)
              (if (= k 0)
                  0d0
                  (fd+ (fd* dk (%ln2-hi)) (fd+ c (fd* dk (%ln2-lo)))))
              (let ((r (fd* hfsq (fd- 1d0 (fd* (dbl #x3fe55555 #x55555555) f)))))
                (declare (double-float r))
                (if (= k 0)
                    (fd- f r)
                    (fd- (fd* dk (%ln2-hi)) (fd- (fd- r (fd+ (fd* dk (%ln2-lo)) c)) f)))))
          (let* ((s (fd/ f (fd+ 2d0 f)))
                 (z (fd* s s))
                 (r (fd* z (horner z
                                   (dbl #x3FE55555 #x55555593)
                                   (dbl #x3FD99999 #x9997FA04)
                                   (dbl #x3FD24924 #x94229359)
                                   (dbl #x3FCC71C5 #x1D8E78AF)
                                   (dbl #x3FC74664 #x96CB03DE)
                                   (dbl #x3FC39A09 #xD078C69F)
                                   (dbl #x3FC2F112 #xDF3E5244)))))
            (declare (double-float s z r))
            (if (= k 0)
                (fd- f (fd- hfsq (fd* s (fd+ hfsq r))))
                (fd- (fd* dk (%ln2-hi))
                     (fd- (fd- hfsq (fd+ (fd* s (fd+ hfsq r)) (fd+ (fd* dk (%ln2-lo)) c)))
                          f))))))))

(defmacro define-log-base (name (hi lo f hfsq s r k) &body body)
  "A logarithm computed as fdlibm's log2 and log10: BODY has HI + LO = log(X1)
(HI with its low word clear) and the exponent K."
  `(defun ,name (x)
     (declare (double-float x))
     (cond ((nan-p x) x)
           ((= x 0d0) +-infinity+)
           ((< x 0d0) +nan+)
           ((infinite-p x) x)
           ((= x 1d0) 0d0)
           (t
            (with-log-argument (x1 ,k) x #x3ff6a09e
              (let ((,f (fd- x1 1d0)))
                (declare (double-float ,f))
                (with-log-polynomial (,f ,hfsq ,s ,r)
                  (let* ((,hi (clear-low-word (fd- ,f ,hfsq)))
                         (,lo (fd+ (fd- ,f ,hi ,hfsq) (fd* ,s (fd+ ,hfsq ,r)))))
                    (declare (double-float ,hi ,lo))
                    ,@body))))))))

(define-log-base math-log2 (hi lo f hfsq s r k)
  (let* ((ivln2hi (dbl #x3ff71547 #x65200000))
         (ivln2lo (dbl #x3de705fc #x2eefa200))
         (val-hi (fd* hi ivln2hi))
         (val-lo (fd+ (fd* (fd+ lo hi) ivln2lo) (fd* lo ivln2hi)))
         (y (float k 1d0))
         (w (fd+ y val-hi)))
    (declare (double-float val-hi val-lo y w))
    (setf val-lo (fd+ val-lo (fd+ (fd- y w) val-hi)))
    (fd+ val-lo w)))

(defun math-log10 (x)
  "log10 as fdlibm's e_log10.c (what V8 has)."
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((= x 0d0) +-infinity+)
        ((< x 0d0) +nan+)
        ((infinite-p x) x)
        (t
         (multiple-value-bind (m e) (decode-float x)
           (declare (double-float m) (fixnum e))
           ;; x = 2m * 2^(e-1): the argument of log is in [1, 2) when the
           ;; exponent is not negative, else in [1/2, 1)
           (let* ((xn (if (>= e 1) (fd* 2d0 m) m))
                  (y (float (if (>= e 1) (1- e) e) 1d0))
                  (z (fd+ (fd* y (dbl #x3D59FEF3 #x11F12B36))
                          (fd* (dbl #x3FDBCB7B #x1526E50E)
                               (the double-float (math-log xn))))))
             (declare (double-float xn y z))
             (fd+ z (fd* y (dbl #x3FD34413 #x509F6000))))))))

;;; ---- sin, cos, tan

(defun kernel-sin (x y iy)
  "sin(X + Y) for |X| <= pi/4, Y the tail of X (ignored when IY is false)."
  (declare (double-float x y))
  (let* ((z (fd* x x))
         (r (horner z
                    (dbl #x3F811111 #x1110F8A6)
                    (dbl #xBF2A01A0 #x19C161D5)
                    (dbl #x3EC71DE3 #x57B1FE7D)
                    (dbl #xBE5AE5E6 #x8A2B9CEB)
                    (dbl #x3DE5D93A #x5ACFD57C)))
         (v (fd* z x))
         (s1 (dbl #xBFC55555 #x55555549)))
    (declare (double-float z r v s1))
    (if iy
        (fd- x (fd- (fd- (fd* z (fd- (fd* 0.5d0 y) (fd* v r))) y) (fd* v s1)))
        (fd+ x (fd* v (fd+ s1 (fd* z r)))))))

(defun kernel-cos (x y)
  "cos(X + Y) for |X| <= pi/4."
  (declare (double-float x y))
  (let ((ax (abs x)))
    (declare (double-float ax))
    (if (hi< ax #x3e400000)             ; |x| < 2^-27
        1d0
        (let* ((z (fd* x x))
               (r (fd* z (horner z
                                 (dbl #x3FA55555 #x5555554C)
                                 (dbl #xBF56C16C #x16C15177)
                                 (dbl #x3EFA01A0 #x19CB1590)
                                 (dbl #xBE927E4F #x809C52AD)
                                 (dbl #x3E21EE9E #xBDB4B1C4)
                                 (dbl #xBDA8FAE9 #xBE8838D4)))))
          (declare (double-float z r))
          (if (hi< ax #x3FD33333)       ; |x| < 0.3
              (fd- 1d0 (fd- (fd* 0.5d0 z) (fd- (fd* z r) (fd* x y))))
              ;; QX is about |x|/4: |x| without its low word, by 4
              (let* ((qx (cond ((hi> ax #x3fe90000) 0.28125d0)
                               ((< ax 0.5d0)
                                (fd* (float (the fixnum (truncate (fd* ax 4194304d0))) 1d0)
                                     (dbl #x3e700000))) ; 2^-24
                               (t
                                (fd* (float (the fixnum (truncate (fd* ax 2097152d0))) 1d0)
                                     (dbl #x3e800000))))) ; 2^-23
                     (hz (fd- (fd* 0.5d0 z) qx))
                     (a (fd- 1d0 qx)))
                (declare (double-float qx hz a))
                (fd- a (fd- hz (fd- (fd* z r) (fd* x y))))))))))

(defun kernel-tan (x y odd)
  "tan(X + Y) for |X| <= pi/4, or -1/tan(X + Y) when ODD."
  (declare (double-float x y))
  (let ((negative (math-negative-p x))
        (big (hi>= (abs x) #x3FE59428))) ; |x| >= 0.6744
    (when big
      (when negative
        (setf x (fd- x) y (fd- y)))
      (setf x (fd+ (fd- (dbl #x3FE921FB #x54442D18) x)
                   (fd- (dbl #x3C81A626 #x33145C07) y))
            y 0d0))
    (let* ((z (fd* x x))
           (w (fd* z z))
           (r (horner w
                      (dbl #x3FC11111 #x1110FE7A)
                      (dbl #x3F9664F4 #x8406D637)
                      (dbl #x3F6D6D22 #xC9560328)
                      (dbl #x3F4344D8 #xF2F26501)
                      (dbl #x3F147E88 #xA03792A6)
                      (dbl #xBEF375CB #xDB605373)))
           (v (fd* z (horner w
                             (dbl #x3FABA1BA #x1BB341FE)
                             (dbl #x3F8226E3 #xE96E8493)
                             (dbl #x3F57DBC8 #xFEE08315)
                             (dbl #x3F3026F7 #x1A8D1068)
                             (dbl #x3F12B80F #x32F0A7E9)
                             (dbl #x3EFB2A70 #x74BF7AD4))))
           (s (fd* z x)))
      (declare (double-float z w r v s))
      (setf r (fd+ y
                   (fd* z (fd+ (fd* s (fd+ r v)) y))
                   (fd* s (dbl #x3FD55555 #x55555563))))
      (setf w (fd+ x r))
      (cond (big
             (let* ((s (if odd -1d0 1d0))
                    (v (fd- s (fd* 2d0 (fd+ x (fd- r (fd/ (fd* w w) (fd+ w s))))))))
               (declare (double-float s v))
               (if negative (fd- v) v)))
            ((not odd) w)
            (t
             ;; -1/(x + r) accurately
             (let* ((w0 (clear-low-word w))
                    (v (fd- r (fd- w0 x)))
                    (a (fd/ -1d0 w))
                    (a0 (clear-low-word a)))
               (declare (double-float w0 v a a0))
               (fd+ a0 (fd* a (fd+ 1d0 (fd* a0 w0) (fd* a0 v))))))))))

;;; 2/pi and pi, for the reduction of the large arguments.
(defconstant +two-over-pi-bits+ 1320)
(defvar *two-over-pi* nil "floor(2/pi * 2^1320)")
(defvar *pi-194* #x3243F6A8885A308D313198A2E03707344A4093822299F31D0 "floor(pi * 2^192)")

(defun two-over-pi ()
  (or *two-over-pi*
      (setf *two-over-pi*
            (parse-integer
             (concatenate
              'string
              "A2F9836E4E441529FC2757D1F534DDC0DB6295993C439041FE5163ABDEBBC561B7"
              "246E3A424DD2E006492EEA09D1921CFE1DEB1CB129A73EE88235F52EBB4484E99C"
              "7026B45F7E413991D639835339F49C845F8BBDF9283B1FF897FFDE05980FEF2F11"
              "8B5A0A6D1F6D367ECF27CB09B74F463F669E5FEA2D7527BAC7EBE5F17B3D0739F7"
              "8A5292EA6BFB5FB11F8D5D0856033046FC7B6BABF0CFBC209AF4361DA9E391615E")
             :radix 16))))

(defun rem-pio2-large (ax)
  "The reduction of the finite double AX >= 2^20 modulo pi/2, with integers:
the values N (modulo 8), Y0 and Y1, where AX = N pi/2 + Y0 + Y1, |Y0| <= pi/4
and Y0 is the double nearest to the remainder."
  (declare (double-float ax))
  (multiple-value-bind (m e) (integer-decode-float ax)
    ;; ax * 2/pi = q / 2^shift
    (let* ((q (* m (two-over-pi)))
           (shift (- +two-over-pi-bits+ e))
           (n (logand (ash q (- shift)) 7))
           (fraction (ldb (byte shift 0) q))
           (negative nil))
      (when (logbitp (1- shift) fraction) ; the fraction is at least 1/2
        (setf n (logand (1+ n) 7)
              fraction (- (ash 1 shift) fraction)
              negative t))
      ;; the remainder is +-fraction / 2^shift * pi/2: 128 bits of the fraction
      (let* ((drop (max 0 (- (integer-length fraction) 128)))
             (product (* (ash fraction (- drop)) *pi-194*))
             (scale (- drop shift 193))
             (y0 (%round-to-double product nil scale)))
        (declare (double-float y0))
        (multiple-value-bind (m0 e0) (integer-decode-float y0)
          (let* ((emin (min scale e0))
                 (rest (- (ash product (- scale emin)) (ash m0 (- e0 emin))))
                 (y1 (if (minusp rest)
                         (- (the double-float (%round-to-double (- rest) nil emin)))
                         (%round-to-double rest nil emin))))
            (declare (double-float y1))
            (if negative
                (values n (fd- y0) (fd- y1))
                (values n y0 y1))))))))

(defun rem-pio2-medium (x ax)
  (declare (double-float x ax))
  (let* ((to-int 6755399441055744d0)    ; 1.5 * 2^52
         (tmp (fd+ (fd* x (dbl #x3FE45F30 #x6DC9C883)) to-int))
         (fn (fd- tmp to-int))
         (n (truncate fn))
         (r (fd- x (fd* fn (dbl #x3FF921FB #x54400000))))
         (w (fd* fn (dbl #x3DD0B461 #x1A626331)))
         (y0 (fd- r w))
         ;; AX is in [2^(e-1), 2^e)
         (e (let ((e 0)) (loop (when (< ax (pow2 e)) (return e)) (incf e)))))
    (declare (double-float tmp fn r w y0) (fixnum n e))
    (when (< (abs y0) (pow2 (- e 17)))  ; the exponents differ by more than 16
      (let ((tt r))
        (declare (double-float tt))
        (setf w (fd* fn (dbl #x3DD0B461 #x1A600000))
              r (fd- tt w)
              w (fd- (fd* fn (dbl #x3BA3198A #x2E037073)) (fd- (fd- tt r) w))
              y0 (fd- r w))
        (when (< (abs y0) (pow2 (- e 50)))
          (let ((tt r))
            (declare (double-float tt))
            (setf w (fd* fn (dbl #x3BA3198A #x2E000000))
                  r (fd- tt w)
                  w (fd- (fd* fn (dbl #x397B839A #x252049C1)) (fd- (fd- tt r) w))
                  y0 (fd- r w))))))
    (values n y0 (fd- (fd- r y0) w))))

(defun rem-pio2 (x)
  "The values N, Y0, Y1 with X = N pi/2 + Y0 + Y1 and |Y0 + Y1| <= pi/4, for
a finite X with |X| > pi/4.  Only N modulo 4 is meaningful."
  (declare (double-float x))
  (let ((ax (abs x)) (negative (< x 0d0))
        (pio2-1 (dbl #x3FF921FB #x54400000))
        (pio2-1t (dbl #x3DD0B461 #x1A626331)))
    (declare (double-float ax pio2-1 pio2-1t))
    (flet ((small (count)
             ;; one round, good to 85 bits
             (let ((c (float count 1d0)))
               (if negative
                   (let* ((z (fd+ x (fd* c pio2-1)))
                          (y0 (fd+ z (fd* c pio2-1t))))
                     (values (- count) y0 (fd+ (fd- z y0) (fd* c pio2-1t))))
                   (let* ((z (fd- x (fd* c pio2-1)))
                          (y0 (fd- z (fd* c pio2-1t))))
                     (values count y0 (fd- (fd- z y0) (fd* c pio2-1t))))))))
      (declare (inline small))
      (cond ((hi<= ax #x400f6a7a)       ; |x| ~<= 5pi/4
             (cond ((or (hi= ax #x3ff921fb) (hi= ax #x400921fb))
                    (rem-pio2-medium x ax)) ; near pi/2 or pi: cancellation
                   ((hi<= ax #x4002d97c) (small 1))
                   (t (small 2))))
            ((hi<= ax #x401c463b)       ; |x| ~<= 9pi/4
             (cond ((hi<= ax #x4015fdbc)
                    (if (hi= ax #x4012d97c) (rem-pio2-medium x ax) (small 3)))
                   (t
                    (if (hi= ax #x401921fb) (rem-pio2-medium x ax) (small 4)))))
            ((hi< ax #x413921fb) (rem-pio2-medium x ax))
            (t
             (multiple-value-bind (n y0 y1) (rem-pio2-large ax)
               (declare (fixnum n) (double-float y0 y1))
               (if negative
                   (values (- n) (fd- y0) (fd- y1))
                   (values n y0 y1))))))))

(defun math-sin (x)
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((infinite-p x) +nan+)
        (t
         (let ((ax (abs x)))
           (declare (double-float ax))
           (cond ((hi<= ax #x3fe921fb)
                  (if (hi< ax #x3e500000) x (kernel-sin x 0d0 nil)))
                 (t
                  (multiple-value-bind (n y0 y1) (rem-pio2 x)
                    (declare (fixnum n) (double-float y0 y1))
                    (case (logand n 3)
                      (0 (kernel-sin y0 y1 t))
                      (1 (kernel-cos y0 y1))
                      (2 (fd- (kernel-sin y0 y1 t)))
                      (t (fd- (kernel-cos y0 y1)))))))))))

(defun math-cos (x)
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((infinite-p x) +nan+)
        (t
         (let ((ax (abs x)))
           (declare (double-float ax))
           (cond ((hi<= ax #x3fe921fb)
                  (if (hi< ax #x3e46a09e) 1d0 (kernel-cos x 0d0)))
                 (t
                  (multiple-value-bind (n y0 y1) (rem-pio2 x)
                    (declare (fixnum n) (double-float y0 y1))
                    (case (logand n 3)
                      (0 (kernel-cos y0 y1))
                      (1 (fd- (kernel-sin y0 y1 t)))
                      (2 (fd- (kernel-cos y0 y1)))
                      (t (kernel-sin y0 y1 t))))))))))

(defun math-tan (x)
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((infinite-p x) +nan+)
        (t
         (let ((ax (abs x)))
           (declare (double-float ax))
           (cond ((hi<= ax #x3fe921fb)
                  (if (hi< ax #x3e400000) x (kernel-tan x 0d0 nil)))
                 (t
                  (multiple-value-bind (n y0 y1) (rem-pio2 x)
                    (declare (fixnum n) (double-float y0 y1))
                    (kernel-tan y0 y1 (oddp n)))))))))

;;; ---- atan, atan2, asin, acos

(defmacro %pi () '(dbl #x400921FB #x54442D18))
(defmacro %pi-lo () '(dbl #x3CA1A626 #x33145C07))
(defmacro %pio2-hi () '(dbl #x3FF921FB #x54442D18))
(defmacro %pio2-lo () '(dbl #x3C91A626 #x33145C07))

(defun math-atan (x)
  (declare (double-float x))
  (when (nan-p x) (return-from math-atan x))
  (let ((ax (abs x)) (negative (math-negative-p x))
        (hi 0d0) (lo 0d0) (reduced t))
    (declare (double-float ax hi lo))
    (cond ((hi>= ax #x44100000)         ; |x| >= 2^66
           (return-from math-atan (if negative (fd- (%pio2-hi)) (%pio2-hi))))
          ((hi< ax #x3fdc0000)          ; |x| < 0.4375
           (when (hi< ax #x3e400000)
             (return-from math-atan x))
           (setf reduced nil))
          ((hi< ax #x3ff30000)          ; |x| < 1.1875
           (if (hi< ax #x3fe60000)
               (setf x (fd/ (fd- (fd* 2d0 ax) 1d0) (fd+ 2d0 ax))
                     hi (dbl #x3FDDAC67 #x0561BB4F) lo (dbl #x3C7A2B7F #x222F65E2))
               (setf x (fd/ (fd- ax 1d0) (fd+ ax 1d0))
                     hi (dbl #x3FE921FB #x54442D18) lo (dbl #x3C81A626 #x33145C07))))
          ((hi< ax #x40038000)          ; |x| < 2.4375
           (setf x (fd/ (fd- ax 1.5d0) (fd+ 1d0 (fd* 1.5d0 ax)))
                 hi (dbl #x3FEF730B #xD281F69B) lo (dbl #x3C700788 #x7AF0CBBD)))
          (t
           (setf x (fd/ -1d0 ax)
                 hi (%pio2-hi) lo (%pio2-lo))))
    (let* ((z (fd* x x))
           (w (fd* z z))
           (s1 (fd* z (horner w
                              (dbl #x3FD55555 #x5555550D)
                              (dbl #x3FC24924 #x920083FF)
                              (dbl #x3FB745CD #xC54C206E)
                              (dbl #x3FB10D66 #xA0D03D51)
                              (dbl #x3FA97B4B #x24760DEB)
                              (dbl #x3F90AD3A #xE322DA11))))
           (s2 (fd* w (horner w
                              (dbl #xBFC99999 #x9998EBC4)
                              (dbl #xBFBC71C6 #xFE231671)
                              (dbl #xBFB3B0F2 #xAF749A6D)
                              (dbl #xBFADDE2D #x52DEFD9A)
                              (dbl #xBFA2B444 #x2C6A6C2F)))))
      (declare (double-float z w s1 s2))
      (if (not reduced)
          (fd- x (fd* x (fd+ s1 s2)))
          (let ((z (fd- hi (fd- (fd- (fd* x (fd+ s1 s2)) lo) x))))
            (declare (double-float z))
            (if negative (fd- z) z))))))

(defun math-atan2 (y x)
  (declare (double-float y x))
  (cond ((or (nan-p x) (nan-p y)) +nan+)
        ((= x 1d0) (math-atan y))
        (t
         (let ((y-negative (math-negative-p y))
               (x-negative (math-negative-p x))
               (ax (abs x)) (ay (abs y))
               (pi/2 (%pio2-hi)))
           (declare (double-float ax ay pi/2))
           (flet ((signed (v) (if y-negative (fd- v) v)))
             (declare (inline signed))
             (cond ((= ay 0d0) (if x-negative (signed (%pi)) y))
                   ((= ax 0d0) (signed pi/2))
                   ((infinite-p ax)
                    (if (infinite-p ay)
                        (signed (if x-negative
                                    (dbl #x4002D97C #x7F3321D2) ; 3 pi/4
                                    (dbl #x3FE921FB #x54442D18)))
                        (signed (if x-negative (%pi) 0d0))))
                   ((or (infinite-p ay)
                        ;; fdlibm: the high words differ by more than 60 in
                        ;; the exponent, so |y/x| > 2^60
                        (and (if (< ax 1d0)
                                 (>= ay (fd* ax (pow2 60)))
                                 (>= (fd* ay (pow2 -60)) ax))
                             (>= (- (the integer (values (double-bits ay)))
                                    (the integer (values (double-bits ax))))
                                 (* 61 1048576))))
                    (signed pi/2))
                   (t
                    (let ((z (if (and x-negative
                                      ;; |y/x| < 2^-60
                                      (if (< ay 1d0)
                                          (>= ax (fd* ay (pow2 59)))
                                          (>= (fd* ax (pow2 -59)) ay))
                                      (> (- (the integer (values (double-bits ax)))
                                            (the integer (values (double-bits ay))))
                                         (* 60 1048576)))
                                 0d0
                                 (math-atan (abs (fd/ y x))))))
                      (declare (double-float z))
                      (cond ((not x-negative) (signed z))
                            (y-negative (fd- (fd- z (%pi-lo)) (%pi)))
                            (t (fd- (%pi) (fd- z (%pi-lo)))))))))))))

(declaim (inline asin-ratio))
(defun asin-ratio (z)
  "The rational function R(z) of fdlibm's asin and acos."
  (declare (double-float z))
  (fd/ (fd* z (horner z
                      (dbl #x3FC55555 #x55555555)
                      (dbl #xBFD4D612 #x03EB6F7D)
                      (dbl #x3FC9C155 #x0E884455)
                      (dbl #xBFA48228 #xB5688F3B)
                      (dbl #x3F49EFE0 #x7501B288)
                      (dbl #x3F023DE1 #x0DFDF709)))
       (horner z 1d0
               (dbl #xC0033A27 #x1C8A2D4B)
               (dbl #x40002AE5 #x9C598AC8)
               (dbl #xBFE6066C #x1B8D0159)
               (dbl #x3FB3B8C5 #xB12E9282))))

(defun math-asin (x)
  (declare (double-float x))
  (when (nan-p x) (return-from math-asin x))
  (let ((ax (abs x)))
    (declare (double-float ax))
    (cond ((> ax 1d0) +nan+)
          ((= ax 1d0) (fd* x (%pio2-hi)))
          ((< ax 0.5d0)
           (if (and (hi>= ax #x00100000) (hi< ax #x3e500000))
               x
               (fd+ x (fd* x (asin-ratio (fd* x x))))))
          (t
           (let* ((z (fd* (fd- 1d0 ax) 0.5d0))
                  (s (sqrt z))
                  (r (asin-ratio z))
                  (result
                    (if (hi>= ax #x3fef3333) ; |x| > 0.975
                        (fd- (%pio2-hi) (fd- (fd* 2d0 (fd+ s (fd* s r))) (%pio2-lo)))
                        (let* ((f (clear-low-word s))
                               (c (fd/ (fd- z (fd* f f)) (fd+ s f)))
                               (pio4 (fd* 0.5d0 (%pio2-hi))))
                          (declare (double-float f c pio4))
                          (fd- pio4
                               (fd- (fd- (fd* 2d0 s r) (fd- (%pio2-lo) (fd* 2d0 c)))
                                    (fd- pio4 (fd* 2d0 f))))))))
             (declare (double-float z s r result))
             (if (< x 0d0) (fd- result) result))))))

(defun math-acos (x)
  (declare (double-float x))
  (when (nan-p x) (return-from math-acos x))
  (let ((ax (abs x)))
    (declare (double-float ax))
    (cond ((> ax 1d0) +nan+)
          ((= x 1d0) 0d0)
          ((= x -1d0) (%pi))
          ((< ax 0.5d0)
           (if (hi<= ax #x3c600000)
               (%pio2-hi)
               (fd- (%pio2-hi) (fd- x (fd- (%pio2-lo) (fd* x (asin-ratio (fd* x x))))))))
          ((< x 0d0)
           (let* ((z (fd* (fd+ 1d0 x) 0.5d0))
                  (s (sqrt z))
                  (w (fd- (fd* (asin-ratio z) s) (%pio2-lo))))
             (declare (double-float z s w))
             (fd* 2d0 (fd- (%pio2-hi) (fd+ s w)))))
          (t
           (let* ((z (fd* (fd- 1d0 x) 0.5d0))
                  (s (sqrt z))
                  (df (clear-low-word s))
                  (c (fd/ (fd- z (fd* df df)) (fd+ s df)))
                  (w (fd+ (fd* (asin-ratio z) s) c)))
             (declare (double-float z s df c w))
             (fd* 2d0 (fd+ df w)))))))

;;; ---- the hyperbolic functions

(defun math-sinh (x)
  (declare (double-float x))
  (cond ((or (nan-p x) (infinite-p x)) x)
        (t
         (let ((ax (abs x)) (h (if (< x 0d0) -0.5d0 0.5d0)))
           (declare (double-float ax h))
           (cond ((hi< ax #x40360000)   ; |x| < 22
                  (if (hi< ax #x3e300000)
                      x
                      (let ((tt (math-expm1 ax)))
                        (declare (double-float tt))
                        (if (< ax 1d0)
                            (fd* h (fd- (fd* 2d0 tt) (fd/ (fd* tt tt) (fd+ tt 1d0))))
                            (fd* h (fd+ tt (fd/ tt (fd+ tt 1d0))))))))
                 ((hi< ax #x40862E42)   ; |x| < log(maxdouble)
                  (fd* h (the double-float (math-exp ax))))
                 ((<= ax (dbl #x408633ce #x8fb9f87d)) ; the overflow threshold
                  (let ((w (math-exp (fd* 0.5d0 ax))))
                    (declare (double-float w))
                    (fd* (fd* h w) w)))
                 (t (if (< x 0d0) +-infinity+ +infinity+)))))))

(defun math-cosh (x)
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((infinite-p x) +infinity+)
        (t
         (let ((ax (abs x)))
           (declare (double-float ax))
           (cond ((hi< ax #x3fd62e43)   ; |x| < 0.5 ln2
                  (let* ((tt (math-expm1 ax))
                         (w (fd+ 1d0 tt)))
                    (declare (double-float tt w))
                    (if (hi< ax #x3c800000)
                        w
                        (fd+ 1d0 (fd/ (fd* tt tt) (fd+ w w))))))
                 ((hi< ax #x40360000)   ; |x| < 22
                  (let ((tt (math-exp ax)))
                    (declare (double-float tt))
                    (fd+ (fd* 0.5d0 tt) (fd/ 0.5d0 tt))))
                 ((hi< ax #x40862E42)
                  (fd* 0.5d0 (the double-float (math-exp ax))))
                 ((<= ax (dbl #x408633ce #x8fb9f87d))
                  (let ((w (math-exp (fd* 0.5d0 ax))))
                    (declare (double-float w))
                    (fd* (fd* 0.5d0 w) w)))
                 (t +infinity+))))))

(defun math-tanh (x)
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((infinite-p x) (if (> x 0d0) 1d0 -1d0))
        (t
         (let ((ax (abs x)) (z 1d0))
           (declare (double-float ax z))
           (when (hi< ax #x40360000)    ; |x| < 22
             (cond ((hi< ax #x3e300000) ; |x| < 2^-28
                    (return-from math-tanh x))
                   ((>= ax 1d0)
                    (let ((tt (math-expm1 (fd* 2d0 ax))))
                      (declare (double-float tt))
                      (setf z (fd- 1d0 (fd/ 2d0 (fd+ tt 2d0))))))
                   (t
                    (let ((tt (math-expm1 (fd* -2d0 ax))))
                      (declare (double-float tt))
                      (setf z (fd/ (fd- tt) (fd+ tt 2d0)))))))
           (if (< x 0d0) (fd- z) z)))))

(defmacro %ln2 () '(dbl #x3FE62E42 #xFEFA39EF))

(defun math-asinh (x)
  (declare (double-float x))
  (cond ((or (nan-p x) (infinite-p x)) x)
        (t
         (let ((ax (abs x)) (w 0d0))
           (declare (double-float ax w))
           (cond ((hi< ax #x3e300000)   ; |x| < 2^-28
                  (return-from math-asinh x))
                 ((hi> ax #x41b00000)   ; |x| > 2^28
                  (setf w (fd+ (the double-float (math-log ax)) (%ln2))))
                 ((hi> ax #x40000000)   ; |x| > 2
                  (setf w (math-log (fd+ (fd* 2d0 ax)
                                         (fd/ 1d0 (fd+ (sqrt (fd+ (fd* x x) 1d0)) ax))))))
                 (t
                  (let ((tt (fd* x x)))
                    (declare (double-float tt))
                    (setf w (math-log1p (fd+ ax (fd/ tt (fd+ 1d0 (sqrt (fd+ 1d0 tt))))))))))
           (if (< x 0d0) (fd- w) w)))))

(defun math-acosh (x)
  (declare (double-float x))
  (cond ((nan-p x) x)
        ((< x 1d0) +nan+)
        ((infinite-p x) x)
        ((hi>= x #x41b00000)            ; x >= 2^28
         (fd+ (the double-float (math-log x)) (%ln2)))
        ((= x 1d0) 0d0)
        ((hi> x #x40000000)             ; x > 2
         (math-log (fd- (fd* 2d0 x) (fd/ 1d0 (fd+ x (sqrt (fd- (fd* x x) 1d0)))))))
        (t
         (let ((tt (fd- x 1d0)))
           (declare (double-float tt))
           (math-log1p (fd+ tt (sqrt (fd+ (fd* 2d0 tt) (fd* tt tt)))))))))

(defun math-atanh (x)
  (declare (double-float x))
  (when (nan-p x) (return-from math-atanh x))
  (let ((ax (abs x)) (tt 0d0))
    (declare (double-float ax tt))
    (cond ((> ax 1d0) +nan+)
          ((= ax 1d0) (if (< x 0d0) +-infinity+ +infinity+))
          ((hi< ax #x3e300000) x)       ; |x| < 2^-28
          (t
           (if (< ax 0.5d0)
               (let ((u (fd+ ax ax)))
                 (declare (double-float u))
                 (setf tt (fd* 0.5d0 (the double-float
                                          (math-log1p (fd+ u (fd/ (fd* u ax) (fd- 1d0 ax))))))))
               (setf tt (fd* 0.5d0 (the double-float
                                        (math-log1p (fd/ (fd+ ax ax) (fd- 1d0 ax)))))))
           (if (< x 0d0) (fd- tt) tt)))))

;;; ---- pow

(defun math-pow (x y)
  "Number::exponentiate(X, Y) for doubles: the special cases of ECMAScript,
then fdlibm's e_pow.c (error below 0.7 ulp)."
  (declare (double-float x y))
  (cond ((nan-p y) +nan+)
        ((= y 0d0) 1d0)
        ((nan-p x) +nan+)
        ((= y 1d0) x)
        ((= y 2d0) (fd* x x))
        ((= y -1d0) (fd/ 1d0 x))
        ((and (= y 0.5d0) (>= x 0d0) (not (minus-zero-p x)))
         (if (infinite-p x) x (sqrt x)))
        ((infinite-p y)
         (let ((ax (abs x)))
           (cond ((= ax 1d0) +nan+)
                 ((> ax 1d0) (if (> y 0d0) +infinity+ 0d0))
                 (t (if (> y 0d0) 0d0 +infinity+)))))
        (t
         (let* ((ax (abs x))
                (x-negative (math-negative-p x))
                (y-integral (or (>= (abs y) 9007199254740992d0) (= y (ffloor y))))
                (y-odd (and y-integral (< (abs y) 9007199254740992d0)
                            (oddp (truncate y)))))
           (declare (double-float ax))
           (cond
             ;; x is +-0, +-Infinity or +-1
             ((or (= ax 0d0) (infinite-p ax) (= ax 1d0))
              (let ((z (if (< y 0d0) (fd/ 1d0 ax) ax)))
                (declare (double-float z))
                (cond ((not x-negative) z)
                      ((and (= ax 1d0) (not y-integral)) +nan+)
                      (y-odd (fd- z))
                      (t z))))
             ((and x-negative (not y-integral)) +nan+)
             ;; an integral power of an integer that is exact: every product
             ;; of the repeated squaring is below 2^53
             ((and y-integral (< 0d0 y 64d0)
                   (< ax 94906266d0) (= ax (ffloor ax))
                   (let ((r (expt-by-squaring x (truncate y))))
                     (declare (double-float r))
                     (and (<= (abs r) 9007199254740992d0) r))))
             (t
              (let ((z (or (and y-integral (<= (abs y) 4096d0)
                                (pow-integral ax (truncate y)))
                           (pow-general ax y))))
                (declare (double-float z))
                (if (and x-negative y-odd) (fd- z) z))))))))

(defun pow-integral (ax n)
  "AX^N correctly rounded, for a finite AX > 0 and an integer N, computed
with integers; or NIL when the integers would be too large."
  (declare (double-float ax) (fixnum n))
  (multiple-value-bind (m e) (integer-decode-float ax)
    ;; ax = m * 2^e with m odd
    (let* ((zeros (1- (integer-length (logand m (- m)))))
           (m (ash m (- zeros)))
           (e (+ e zeros))
           (bits (integer-length m))
           (count (abs n))
           ;; the binary exponent of the result, within COUNT
           (magnitude (* count (+ e bits -1))))
      (cond ((> (* bits count) 4096) nil)
            ((> (- (abs magnitude) count) 1100)
             ;; far beyond the doubles
             (if (eq (> magnitude 0) (> n 0)) +infinity+ 0d0))
            (t
             (let ((p (expt m count))
                   (scale (* e count)))
               (cond ((> n 0)
                      (if (> (+ scale (integer-length p)) 1024)
                          +infinity+
                          (%round-to-double p nil scale)))
                     ((<= scale 0) (%ratio-to-double (ash 1 (- scale)) p))
                     (t (%ratio-to-double 1 (ash p scale))))))))))

(defun pow-general (ax y)
  "AX^Y by fdlibm, for a finite AX > 0 that is not 1 and a finite Y /= 0."
  (declare (double-float ax y))
  (let ((ay (abs y)) (t1 0d0) (t2 0d0))
    (declare (double-float ay t1 t2))
    (cond
      ((hi> ay #x41e00000)              ; |y| > 2^31
       (when (hi> ay #x43f00000)        ; |y| > 2^64: over- or underflow
         (return-from pow-general
           (if (eq (< ax 1d0) (< y 0d0)) +infinity+ 0d0)))
       (when (hi< ax #x3fefffff)
         (return-from pow-general (if (< y 0d0) +infinity+ 0d0)))
       (when (hi> ax #x3ff00000)
         (return-from pow-general (if (> y 0d0) +infinity+ 0d0)))
       ;; |1 - x| <= 2^-20: log(x) by x - x^2/2 + x^3/3 - x^4/4
       (let* ((tt (fd- ax 1d0))
              (w (fd* (fd* tt tt)
                      (fd- 0.5d0 (fd* tt (fd- (dbl #x3fd55555 #x55555555) (fd* tt 0.25d0))))))
              (u (fd* (dbl #x3ff71547 #x60000000) tt))
              (v (fd- (fd* tt (dbl #x3e54ae0b #xf85ddf44))
                      (fd* w (dbl #x3ff71547 #x652b82fe)))))
         (declare (double-float tt w u v))
         (setf t1 (clear-low-word (fd+ u v))
               t2 (fd- v (fd- t1 u)))))
      (t
       (let ((n 0) (k 0) (ix 0) (lx 0))
         (declare (fixnum n k) (integer ix lx))
         (multiple-value-setq (ix lx) (double-bits ax))
         (when (< ix #x00100000)        ; subnormal
           (setf ax (fd* ax 9007199254740992d0))
           (decf n 53)
           (multiple-value-setq (ix lx) (double-bits ax)))
         (incf n (- (ash ix -20) #x3ff))
         (let ((j (logand ix #x000fffff)))
           (setf ix (logior j #x3ff00000))
           (cond ((<= j #x3988E) (setf k 0))   ; |x| < sqrt(3/2)
                 ((< j #xBB67A) (setf k 1))    ; |x| < sqrt(3)
                 (t (setf k 0)
                    (incf n)
                    (decf ix #x00100000))))
         (setf ax (make-double-from-bits ix lx))
         ;; ss = s_h + s_l = (x - 1)/(x + 1) or (x - 1.5)/(x + 1.5)
         (let* ((bp (if (= k 0) 1d0 1.5d0))
                (dp-h (if (= k 0) 0d0 (dbl #x3fe2b803 #x40000000)))
                (dp-l (if (= k 0) 0d0 (dbl #x3E4CFDEB #x43CFD006)))
                (u (fd- ax bp))
                (v (fd/ 1d0 (fd+ ax bp)))
                (ss (fd* u v))
                (s-h (clear-low-word ss))
                (t-h (make-double-from-bits
                      (+ (logior (ash ix -1) #x20000000) #x00080000 (ash k 18))
                      0))
                (t-l (fd- ax (fd- t-h bp)))
                (s-l (fd* v (fd- (fd- u (fd* s-h t-h)) (fd* s-h t-l))))
                ;; log(ax)
                (s2 (fd* ss ss))
                (r (fd+ (fd* s2 s2 (horner s2
                                           (dbl #x3fe33333 #x33333303)
                                           (dbl #x3fdb6db6 #xdb6fabff)
                                           (dbl #x3fd55555 #x518f264d)
                                           (dbl #x3fd17460 #xa91d4101)
                                           (dbl #x3fcd864a #x93c9db65)
                                           (dbl #x3fca7e28 #x4a454eef)))
                        (fd* s-l (fd+ s-h ss))))
                (s2 (fd* s-h s-h))
                (t-h (clear-low-word (fd+ 3d0 s2 r)))
                (t-l (fd- r (fd- (fd- t-h 3d0) s2)))
                ;; u + v = ss * (1 + ...)
                (u (fd* s-h t-h))
                (v (fd+ (fd* s-l t-h) (fd* t-l ss)))
                ;; 2/(3 log 2) * (ss + ...)
                (p-h (clear-low-word (fd+ u v)))
                (p-l (fd- v (fd- p-h u)))
                (z-h (fd* (dbl #x3feec709 #xe0000000) p-h))
                (z-l (fd+ (fd* (dbl #xbe3e2fe0 #x145b01f5) p-h)
                          (fd* p-l (dbl #x3feec709 #xdc3a03fd))
                          dp-l))
                ;; log2(ax) = n + dp_h + z_h + z_l
                (tn (float n 1d0)))
           (declare (double-float bp dp-h dp-l u v ss s-h t-h t-l s-l s2 r p-h p-l z-h z-l tn))
           (setf t1 (clear-low-word (fd+ (fd+ (fd+ z-h z-l) dp-h) tn))
                 t2 (fd- z-l (fd- (fd- (fd- t1 tn) dp-h) z-h)))))))
    ;; split y into y1 + y2 and compute (y1 + y2) * (t1 + t2)
    (let* ((y1 (clear-low-word y))
           (p-l (fd+ (fd* (fd- y y1) t1) (fd* y t2)))
           (p-h (fd* y1 t1))
           (z (fd+ p-l p-h))
           (az (abs z))
           (n 0))
      (declare (double-float y1 p-l p-h z az) (fixnum n))
      (cond ((> z 1024d0) (return-from pow-general +infinity+))
            ((= z 1024d0)
             (when (> (fd+ p-l (dbl #x3c971547 #x652b82fe)) (fd- z p-h))
               (return-from pow-general +infinity+)))
            ((< z -1075d0) (return-from pow-general 0d0))
            ((= z -1075d0)
             (when (<= p-l (fd- z p-h))
               (return-from pow-general 0d0))))
      ;; 2^(p_h + p_l)
      (when (hi> az #x3fe00000)         ; |z| > 0.5: n = [z + 0.5]
        (setf n (floor (fd+ az 0.5d0)))
        (when (< z 0d0) (setf n (- n)))
        (setf p-h (fd- p-h (float n 1d0))))
      (let* ((tt (clear-low-word (fd+ p-l p-h)))
             (u (fd* tt (dbl #x3fe62e43 #x00000000)))
             (v (fd+ (fd* (fd- p-l (fd- tt p-h)) (dbl #x3fe62e42 #xfefa39ef))
                     (fd* tt (dbl #xbe205c61 #x0ca86c39))))
             (z (fd+ u v))
             (w (fd- v (fd- z u)))
             (tt (fd* z z))
             (t1 (fd- z (fd* tt (horner tt
                                        (dbl #x3FC55555 #x5555553E)
                                        (dbl #xBF66C16C #x16BEBD93)
                                        (dbl #x3F11566A #xAF25DE2C)
                                        (dbl #xBEBBBD41 #xC5D26BF1)
                                        (dbl #x3E663769 #x72BEA4D0)))))
             (r (fd- (fd/ (fd* z t1) (fd- t1 2d0)) (fd+ w (fd* z w))))
             (z (fd- 1d0 (fd- r z))))
        (declare (double-float tt u v z w t1 r))
        (cond ((>= n 1024) (fd* z 2d0 (pow2 (1- n))))
              ((>= n -1022) (fd* z (pow2 n)))
              (t (fd* z (pow2 -969) (pow2 (+ n 969)))))))))

;;; ---- cbrt, hypot

(defun math-cbrt (x)
  (declare (double-float x))
  (cond ((or (nan-p x) (infinite-p x) (= x 0d0)) x)
        (t
         (let ((tt 0d0))
           (declare (double-float tt))
           ;; a rough cube root, to 5 bits
           (multiple-value-bind (hi lo) (double-bits x)
             (declare (ignore lo))
             (let ((sign (logand hi #x80000000))
                   (hx (logand hi #x7fffffff)))
               (if (< hx #x00100000)
                   ;; subnormal
                   (let ((high (logand (double-bits (fd* (pow2 54) x)) #x7fffffff)))
                     (setf tt (make-double-from-bits (logior sign (+ (floor high 3) 696219795)) 0)))
                   (setf tt (make-double-from-bits (logior sign (+ (floor hx 3) 715094163)) 0)))))
           ;; to 23 bits
           (let ((r (fd* (fd* tt tt) (fd/ tt x))))
             (declare (double-float r))
             (setf tt (fd* tt (fd+ (fd+ (dbl #x3ffe03e6 #x0f61e692)
                                        (fd* r (fd+ (dbl #xbffe28e0 #x92f02420)
                                                    (fd* r (dbl #x3ff9f160 #x4a49d6c2)))))
                                   (fd* (fd* (fd* r r) r)
                                        (fd+ (dbl #xbfe844cb #xbee751d9)
                                             (fd* r (dbl #x3fc2b000 #xd4e4edd7))))))))
           ;; round to 23 bits, away from zero
           (multiple-value-bind (hi lo) (double-bits tt)
             (let ((lo (+ lo #x80000000)))
               (when (>= lo #x100000000)
                 (setf lo (- lo #x100000000)
                       hi (1+ hi)))
               (setf tt (make-double-from-bits hi (logand lo #xC0000000)))))
           ;; one step of Newton's iteration to 53 bits
           (let* ((s (fd* tt tt))
                  (r (fd/ x s))
                  (w (fd+ tt tt)))
             (declare (double-float s r w))
             (setf r (fd/ (fd- r tt) (fd+ w r)))
             (fd+ tt (fd* tt r)))))))

(defun math-hypot (values)
  "Math.hypot of the numbers in the simple vector VALUES (as V8 computes it)."
  (declare (simple-vector values))
  (let ((n (length values)) (max 0d0) (nan nil))
    (declare (double-float max))
    (dotimes (i n)
      (let ((v (float (svref values i) 1d0)))
        (declare (double-float v))
        (cond ((nan-p v) (setf nan t))
              (t (let ((a (abs v)))
                   (setf (svref values i) a)
                   (when (> a max) (setf max a)))))))
    (cond ((infinite-p max) +infinity+)
          (nan +nan+)
          ((= max 0d0) 0)
          (t
           ;; Kahan summation of the squares of the scaled values
           (let ((sum 0d0) (compensation 0d0))
             (declare (double-float sum compensation))
             (dotimes (i n)
               (let* ((v (fd/ (svref values i) max))
                      (summand (fd- (fd* v v) compensation))
                      (preliminary (fd+ sum summand)))
                 (declare (double-float v summand preliminary))
                 (setf compensation (fd- (fd- preliminary sum) summand)
                       sum preliminary)))
             (norm-number (fd* (sqrt sum) max)))))))

;;; ---- rounding

(defmacro define-math-rounding (name (x) small-form float-form)
  "A rounding function: SMALL-FORM gives the integer for a double X below
2^29 in magnitude, FLOAT-FORM the double for a larger one below 2^52."
  `(defun ,name (,x)
     (cond ((integerp ,x) ,x)
           ((< -536870912d0 ,x 536870912d0)
            (let ((i ,small-form))
              (declare (integer i))
              (cond ((and (= i 0) (math-negative-p ,x)) -0d0)
                    (t (norm-int i)))))
           ;; NaN, the infinities and the large numbers
           ((or (not (finite-p ,x)) (>= (abs ,x) 4503599627370496d0)) ,x)
           (t ,float-form))))

(define-math-rounding math-floor (x) (values (floor x)) (values (ffloor x)))
(define-math-rounding math-ceil (x) (values (ceiling x)) (values (fceiling x)))
(define-math-rounding math-trunc (x) (values (truncate x)) (values (ftruncate x)))
(define-math-rounding math-round (x)
  (multiple-value-bind (f r) (floor x)
    (if (>= r 0.5d0) (1+ f) f))
  (multiple-value-bind (f r) (ffloor x)
    (if (>= r 0.5d0) (fd+ f 1d0) f)))

;;; ---- integers

(defun math-imul (a b)
  "The low 32 bits of the product of the int32 A and B, as a signed integer
 (a JavaScript number), without integers above 2^29."
  (declare (integer a b))
  (if (and (< -16384 a 16384) (< -16384 b 16384))
      (* a b)
      (let* ((al (logand a #xFFFF)) (ah (logand (ash a -16) #xFFFF))
             (bll (logand b #xFF)) (blh (logand (ash b -8) #xFF))
             (bh (logand (ash b -16) #xFFFF))
             (p0 (* al bll))            ; below 2^24
             (p1 (* al blh))            ; below 2^24
             (low (+ p0 (ash (logand p1 #xFF) 8)))
             ;; the three cross products modulo 2^16
             (cross (+ (* ah bll) (ash (logand (* ah blh) #xFF) 8)
                       (* al (logand bh #xFF)) (ash (logand (* al (ash bh -8)) #xFF) 8)))
             (high (logand (+ (ash low -16) (ash p1 -8) cross) #xFFFF))
             (low (logand low #xFFFF)))
        (declare (fixnum al ah bll blh bh p0 p1 low cross high))
        (when (>= high #x8000) (decf high #x10000))
        (if (< -8192 high 8191)
            (+ (* high 65536) low)
            (fd+ (fd* (float high 1d0) 65536d0) (float low 1d0))))))

(defun math-clz32 (x)
  (cond ((smi-p x) (if (< x 0) 0 (- 32 (integer-length x))))
        (t (- 32 (integer-length (to-uint32 x))))))

;;; ---- random numbers: xorshift128+ on 16-bit limbs (the state is two
;;; 64-bit words; nothing exceeds 2^27).

(defvar *random-state-limbs* nil "eight 16-bit limbs: state0 then state1, low limbs first")

(defun seed-math-random ()
  (let ((limbs (make-array 8 :initial-element 0))
        (state (make-random-state t))
        (time (logxor (get-universal-time) (* 7919 (get-internal-real-time)))))
    (dotimes (i 8)
      (setf (svref limbs i)
            (logxor (random 65536 state)
                    (logand (ash time (- (* 11 i))) #xFFFF))))
    (when (every #'zerop limbs) (setf (svref limbs 0) 1))
    (setf *random-state-limbs* limbs)
    ;; mix
    (dotimes (i 16) (math-random))
    limbs))

(defun math-random ()
  "A double in [0, 1) with 53 random bits."
  (declare (optimize speed))
  (let ((limbs (or *random-state-limbs* (seed-math-random))))
    (declare (simple-vector limbs))
    (let ((a0 (svref limbs 0)) (a1 (svref limbs 1)) (a2 (svref limbs 2)) (a3 (svref limbs 3))
          (b0 (svref limbs 4)) (b1 (svref limbs 5)) (b2 (svref limbs 6)) (b3 (svref limbs 7)))
      (declare (type (integer 0 65535) a0 a1 a2 a3 b0 b1 b2 b3))
      ;; s1 = state0 (a), s0 = state1 (b); state0 = s0
      (setf (svref limbs 0) b0 (svref limbs 1) b1 (svref limbs 2) b2 (svref limbs 3) b3)
      ;; s1 ^= s1 << 23
      (let ((t1 (ash (logand a0 511) 7))
            (t2 (logior (ash (logand a1 511) 7) (ash a0 -9)))
            (t3 (logior (ash (logand a2 511) 7) (ash a1 -9))))
        (setf a1 (logxor a1 t1) a2 (logxor a2 t2) a3 (logxor a3 t3)))
      ;; s1 ^= s1 >> 17
      (let ((t0 (logior (ash a1 -1) (ash (logand a2 1) 15)))
            (t1 (logior (ash a2 -1) (ash (logand a3 1) 15)))
            (t2 (ash a3 -1)))
        (setf a0 (logxor a0 t0) a1 (logxor a1 t1) a2 (logxor a2 t2)))
      ;; s1 ^= s0; s1 ^= s0 >> 26
      (setf a0 (logxor a0 b0 (logior (ash b1 -10) (ash (logand b2 1023) 6)))
            a1 (logxor a1 b1 (logior (ash b2 -10) (ash (logand b3 1023) 6)))
            a2 (logxor a2 b2 (ash b3 -10))
            a3 (logxor a3 b3))
      (setf (svref limbs 4) a0 (svref limbs 5) a1 (svref limbs 6) a2 (svref limbs 7) a3)
      ;; the 53 high bits of s0 + s1, without the carries from below (they
      ;; are not worth their cost): the sum of the two 26-bit and 27-bit halves
      (let ((high (logand (+ (logior (ash a3 10) (ash a2 -6))
                             (logior (ash b3 10) (ash b2 -6)))
                          #x3FFFFFF))
            (low (logand (+ (logior (ash (logand a2 63) 21) (ash a1 5) (ash a0 -11))
                            (logior (ash (logand b2 63) 21) (ash b1 5) (ash b0 -11)))
                         #x7FFFFFF)))
        (declare (fixnum high low))
        (fd+ (fd* (float high 1d0) (dbl #x3E500000)) ; 2^-26
             (fd* (float low 1d0) (dbl #x3CA00000))))))) ; 2^-53

;;; ---- the Math object

(defmacro define-math-function (object name lisp-function)
  "A Math function of one argument computed on doubles."
  `(defnative ,object ,name 1 (this x)
     (norm-number (,lisp-function (to-double x)))))

(defun math-max (a b)
  "The larger of the numbers A and B, neither NaN."
  (cond ((> a b) a)
        ((> b a) b)
        ((and (eql a 0) (not (eql b 0))) a) ; b is 0.0 or -0.0
        ((minus-zero-p a) b)
        (t a)))

(defun math-min (a b)
  (cond ((< a b) a)
        ((< b a) b)
        ((minus-zero-p a) a)
        ((minus-zero-p b) b)
        (t a)))

(define-realm-initializer init-math (realm)
  (let ((math (make-object)))
    (defglobal "Math" math)
    (setf (intrinsic :math realm) math)
    (put math *symbol-to-string-tag* "Math" +attr-configurable+)
    (put math "E" (dbl #x4005BF0A #x8B145769) +attr-none+)
    (put math "LN10" (dbl #x40026BB1 #xBBB55516) +attr-none+)
    (put math "LN2" (dbl #x3FE62E42 #xFEFA39EF) +attr-none+)
    (put math "LOG10E" (dbl #x3FDBCB7B #x1526E50E) +attr-none+)
    (put math "LOG2E" (dbl #x3FF71547 #x652B82FE) +attr-none+)
    (put math "PI" (dbl #x400921FB #x54442D18) +attr-none+)
    (put math "SQRT1_2" (dbl #x3FE6A09E #x667F3BCD) +attr-none+)
    (put math "SQRT2" (dbl #x3FF6A09E #x667F3BCD) +attr-none+)
    (defnative math "abs" 1 (this x)
      (let ((n (to-number x)))
        (cond ((smi-p n) (if (< n 0) (norm-int (- n)) n))
              ((math-negative-p n) (- n))
              (t n))))
    (define-math-function math "acos" math-acos)
    (define-math-function math "acosh" math-acosh)
    (define-math-function math "asin" math-asin)
    (define-math-function math "asinh" math-asinh)
    (define-math-function math "atan" math-atan)
    (define-math-function math "atanh" math-atanh)
    (defnative math "atan2" 2 (this y x)
      (let ((y (to-double y)) (x (to-double x)))
        (norm-number (math-atan2 y x))))
    (define-math-function math "cbrt" math-cbrt)
    (defnative math "ceil" 1 (this x) (math-ceil (to-number x)))
    (defnative math "clz32" 1 (this x) (math-clz32 (to-number x)))
    (define-math-function math "cos" math-cos)
    (define-math-function math "cosh" math-cosh)
    (define-math-function math "exp" math-exp)
    (define-math-function math "expm1" math-expm1)
    (defnative math "floor" 1 (this x) (math-floor (to-number x)))
    (defnative math "fround" 1 (this x)
      (let ((n (to-number x)))
        (if (and (smi-p n) (< -16777216 n 16777216))
            n
            (norm-number (js-fround (float n 1d0))))))
    (defnative math "hypot" 2 (this a b &args args &argc argc)
      (dotimes (i argc)
        (setf (svref args i) (to-number (svref args i))))
      (math-hypot args))
    (defnative math "imul" 2 (this a b)
      (let ((a (to-int32 a)) (b (to-int32 b)))
        (math-imul a b)))
    (define-math-function math "log" math-log)
    (define-math-function math "log1p" math-log1p)
    (define-math-function math "log10" math-log10)
    (define-math-function math "log2" math-log2)
    (defnative math "max" 2 (this a b &args args &argc argc)
      (if (and (= argc 2) (smi-p a) (smi-p b))
          (if (> a b) a b)
          (let ((result +-infinity+) (nan nil))
            (dotimes (i argc)
              (let ((n (to-number (svref args i))))
                (cond ((nan-p n) (setf nan t))
                      (t (setf result (math-max result n))))))
            (if nan +nan+ result))))
    (defnative math "min" 2 (this a b &args args &argc argc)
      (if (and (= argc 2) (smi-p a) (smi-p b))
          (if (< a b) a b)
          (let ((result +infinity+) (nan nil))
            (dotimes (i argc)
              (let ((n (to-number (svref args i))))
                (cond ((nan-p n) (setf nan t))
                      (t (setf result (math-min result n))))))
            (if nan +nan+ result))))
    (defnative math "pow" 2 (this base exponent)
      (let ((base (to-double base)) (exponent (to-double exponent)))
        (norm-number (math-pow base exponent))))
    (defnative math "random" 0 (this) (math-random))
    (defnative math "round" 1 (this x) (math-round (to-number x)))
    (defnative math "sign" 1 (this x)
      (let ((n (to-number x)))
        (cond ((smi-p n) (signum n))
              ((nan-p n) n)
              ((> n 0d0) 1)
              ((< n 0d0) -1)
              (t n))))
    (define-math-function math "sin" math-sin)
    (define-math-function math "sinh" math-sinh)
    (defnative math "sqrt" 1 (this x)
      (let ((n (to-double x)))
        (cond ((nan-p n) n)
              ((< n 0d0) +nan+)
              ((or (= n 0d0) (infinite-p n)) (norm-number n))
              (t (norm-number (sqrt n))))))
    (define-math-function math "tan" math-tan)
    (define-math-function math "tanh" math-tanh)
    (defnative math "trunc" 1 (this x) (math-trunc (to-number x)))))
