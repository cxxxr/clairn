;;;; How the colors of a CSS gradient are mixed between its stops (CSS
;;;; Images 4, CSS Color 4): with premultiplied alpha, in the color space
;;;; of `in <space>' (sRGB for legacy colors, else Oklab), bent by the
;;;; color hints.  The canvases mix the colors of two stops linearly in
;;;; sRGB without premultiplying, so a segment that is mixed otherwise is
;;;; cut into short ones (EXPAND-GRADIENT-STOPS).

(defpackage :clairn/paint/gradient-color
  (:use :cl :clairn.util)
  (:export #:expand-gradient-stops))
(in-package :clairn/paint/gradient-color)

;;; ---- color spaces

(defun mat3* (m x y z)
  "The 3 x 3 matrix M (a vector of 9, by rows) times (X Y Z)."
  (values (+ (* (svref m 0) x) (* (svref m 1) y) (* (svref m 2) z))
          (+ (* (svref m 3) x) (* (svref m 4) y) (* (svref m 5) z))
          (+ (* (svref m 6) x) (* (svref m 7) y) (* (svref m 8) z))))

(defun mat3-inverse (m)
  (let* ((a (svref m 0)) (b (svref m 1)) (c (svref m 2))
         (d (svref m 3)) (e (svref m 4)) (f (svref m 5))
         (g (svref m 6)) (h (svref m 7)) (i (svref m 8))
         (det (+ (* a (- (* e i) (* f h))) (- (* b (- (* d i) (* f g))))
                 (* c (- (* d h) (* e g))))))
    (map 'simple-vector (lambda (v) (/ v det))
         (list (- (* e i) (* f h)) (- (* c h) (* b i)) (- (* b f) (* c e))
               (- (* f g) (* d i)) (- (* a i) (* c g)) (- (* c d) (* a f))
               (- (* d h) (* e g)) (- (* b g) (* a h)) (- (* a e) (* b d))))))

(defun mat3 (&rest numbers)
  (map 'simple-vector (lambda (v) (coerce v 'double-float)) numbers))

;; (the matrices of the sample code of CSS Color 4)
(defvar +linear-srgb-to-xyz+
  (mat3 0.41239079926595934d0 0.357584339383878d0 0.1804807884018343d0
        0.21263900587151027d0 0.715168678767756d0 0.07219231536073371d0
        0.01933081871559182d0 0.11919477979462598d0 0.9505321522496607d0))
(defvar +xyz-to-linear-srgb+ (mat3-inverse +linear-srgb-to-xyz+))
(defvar +xyz-to-linear-p3+
  (mat3 446124/178915 -333277/357830 -72051/178915
        -14852/17905 63121/35810 423/17905
        11284/330415 -50337/660830 316169/330415))
(defvar +xyz-to-linear-a98+
  (mat3 1829569/896150 -506331/896150 -308931/896150
        -851781/878810 1648619/878810 36519/878810
        16779/1248040 -147721/1248040 1266979/1248040))
(defvar +xyz-to-linear-rec2020+
  (mat3 30757411/17917100 -6372589/17917100 -4539589/17917100
        -19765991/29648200 47925759/29648200 467509/29648200
        792561/44930125 -1921689/44930125 42328811/44930125))
(defvar +d65-to-d50+
  (mat3 1.0479298208405488d0 0.022946793341019088d0 -0.05019222954313557d0
        0.029627815688159344d0 0.990434484573249d0 -0.01707382502938514d0
        -0.009243058152591178d0 0.015055144896577895d0 0.7518742899580008d0))
(defvar +d50-to-d65+ (mat3-inverse +d65-to-d50+))
(defvar +xyz-d50-to-linear-prophoto+
  (mat3 1.3457868816471583d0 -0.25557208737979464d0 -0.05110186497554526d0
        -0.5446307051249019d0 1.5082477428451468d0 0.02052744743642139d0
        0d0 0d0 1.2119675456389452d0))
(defvar +xyz-to-lms+
  (mat3 0.8190224379967030d0 0.3619062600528904d0 -0.1288737815209879d0
        0.0329836539323885d0 0.9292868615863434d0 0.0361446663506424d0
        0.0481771893596242d0 0.2642395317527308d0 0.6335478284694309d0))
(defvar +lms-to-oklab+
  (mat3 0.2104542683093140d0 0.7936177747023054d0 -0.0040720430116193d0
        1.9779985324311684d0 -2.4285922420485799d0 0.4505937096174110d0
        0.0259040424655478d0 0.7827717124575296d0 -0.8086757548766769d0))
(defvar +linear-matrices+
  ;; space -> (from XYZ D65 to linear, its inverse)
  (list (list :display-p3 +xyz-to-linear-p3+ (mat3-inverse +xyz-to-linear-p3+))
        (list :a98-rgb +xyz-to-linear-a98+ (mat3-inverse +xyz-to-linear-a98+))
        (list :rec2020 +xyz-to-linear-rec2020+ (mat3-inverse +xyz-to-linear-rec2020+))))

(defun signed-expt (x power)
  (if (minusp x) (- (expt (- x) power)) (if (zerop x) 0d0 (expt x power))))

(defun srgb-decode (x)
  (let ((a (abs x)))
    (* (if (minusp x) -1 1)
       (if (<= a 0.04045d0) (/ a 12.92d0) (expt (/ (+ a 0.055d0) 1.055d0) 2.4d0)))))

(defun srgb-encode (x)
  (let ((a (abs x)))
    (* (if (minusp x) -1 1)
       (if (<= a 0.0031308d0) (* 12.92d0 a) (- (* 1.055d0 (expt a (/ 1 2.4d0))) 0.055d0)))))

(defparameter +rec2020-alpha+ 1.09929682680944d0)
(defparameter +rec2020-beta+ 0.018053968510807d0)

(defun transfer-decode (space x)
  "The linear light of the component X of the RGB SPACE."
  (case space
    (:a98-rgb (signed-expt x (/ 563d0 256d0)))
    (:prophoto-rgb (if (<= (abs x) (/ 16d0 512d0)) (/ x 16d0) (signed-expt x 1.8d0)))
    (:rec2020 (let ((a (abs x)))
                (* (if (minusp x) -1 1)
                   (if (< a (* +rec2020-beta+ 4.5d0))
                       (/ a 4.5d0)
                       (expt (/ (+ a +rec2020-alpha+ -1) +rec2020-alpha+) (/ 1 0.45d0))))))
    (t (srgb-decode x))))

(defun transfer-encode (space x)
  (case space
    (:a98-rgb (signed-expt x (/ 256d0 563d0)))
    (:prophoto-rgb (if (>= (abs x) (/ 1d0 512d0)) (signed-expt x (/ 1 1.8d0)) (* 16d0 x)))
    (:rec2020 (let ((a (abs x)))
                (* (if (minusp x) -1 1)
                   (if (> a +rec2020-beta+)
                       (- (* +rec2020-alpha+ (expt a 0.45d0)) (- +rec2020-alpha+ 1))
                       (* 4.5d0 a)))))
    (t (srgb-encode x))))

(defvar +d50-white+ (list (/ 0.3457d0 0.3585d0) 1d0 (/ (- 1 0.3457d0 0.3585d0) 0.3585d0)))

(defun xyz-d50-to-lab (x y z)
  (let ((e (/ 216d0 24389)) (k (/ 24389d0 27)))
    (flet ((f (v) (if (> v e) (signed-expt v (/ 1d0 3)) (/ (+ (* k v) 16) 116))))
      (destructuring-bind (wx wy wz) +d50-white+
        (let ((f0 (f (/ x wx))) (f1 (f (/ y wy))) (f2 (f (/ z wz))))
          (values (- (* 116 f1) 16) (* 500 (- f0 f1)) (* 200 (- f1 f2))))))))

(defun lab-to-xyz-d50 (l a b)
  (let* ((e (/ 216d0 24389)) (k (/ 24389d0 27))
         (f1 (/ (+ l 16) 116)) (f0 (+ (/ a 500) f1)) (f2 (- f1 (/ b 200))))
    (destructuring-bind (wx wy wz) +d50-white+
      (values (* wx (if (> (expt f0 3) e) (expt f0 3) (/ (- (* 116 f0) 16) k)))
              (* wy (if (> l (* k e)) (expt f1 3) (/ l k)))
              (* wz (if (> (expt f2 3) e) (expt f2 3) (/ (- (* 116 f2) 16) k)))))))

(defun to-polar (l a b)
  (values l (sqrt (+ (* a a) (* b b))) (mod (* (atan b a) (/ 180 pi)) 360d0)))

(defun from-polar (l c h)
  (let ((r (* h (/ pi 180))))
    (values l (* c (cos r)) (* c (sin r)))))

(defun srgb-to-hsl (r g b)
  (let* ((max (max r g b)) (min (min r g b)) (d (- max min)) (l (/ (+ max min) 2))
         (s (if (or (zerop d) (<= l 0) (>= l 1)) 0d0 (/ (- max l) (min l (- 1 l)))))
         (h (cond ((zerop d) 0d0)
                  ((= max r) (+ (/ (- g b) d) (if (< g b) 6 0)))
                  ((= max g) (+ (/ (- b r) d) 2))
                  (t (+ (/ (- r g) d) 4)))))
    (values (* h 60) s l)))

(defun hsl-to-srgb (h s l)
  (let ((h (mod h 360d0)) (a (* s (min l (- 1 l)))))
    (flet ((f (n)
             (let ((k (mod (+ n (/ h 30)) 12)))
               (- l (* a (max -1 (min (- k 3) (- 9 k) 1)))))))
      (values (f 0) (f 8) (f 4)))))

(defun xyz-of (r g b)
  "XYZ D65 of the sRGB color R G B (0..1)."
  (mat3* +linear-srgb-to-xyz+ (srgb-decode r) (srgb-decode g) (srgb-decode b)))

(defun srgb-of (x y z)
  (multiple-value-bind (r g b) (mat3* +xyz-to-linear-srgb+ x y z)
    (values (srgb-encode r) (srgb-encode g) (srgb-encode b))))

(defun srgb-to-space (space r g b)
  "The components in SPACE of the sRGB color R G B (0..1).  The hue (of
:hsl :hwb :lch :oklch) is in degrees."
  (ecase space
    (:srgb (values r g b))
    (:srgb-linear (values (srgb-decode r) (srgb-decode g) (srgb-decode b)))
    ((:display-p3 :a98-rgb :rec2020)
     (multiple-value-bind (x y z) (xyz-of r g b)
       (multiple-value-bind (p q s)
           (mat3* (second (assoc (if (eq space :display-p3) :display-p3 space)
                                 +linear-matrices+))
                  x y z)
         (let ((tf (if (eq space :display-p3) :srgb space)))
           (values (transfer-encode tf p) (transfer-encode tf q) (transfer-encode tf s))))))
    (:prophoto-rgb
     (multiple-value-bind (x y z) (multiple-value-call #'mat3* +d65-to-d50+ (xyz-of r g b))
       (multiple-value-bind (p q s) (mat3* +xyz-d50-to-linear-prophoto+ x y z)
         (values (transfer-encode space p) (transfer-encode space q)
                 (transfer-encode space s)))))
    (:xyz (xyz-of r g b))
    (:xyz-d50 (multiple-value-call #'mat3* +d65-to-d50+ (xyz-of r g b)))
    ((:lab :lch)
     (multiple-value-bind (l a bb)
         (multiple-value-call #'xyz-d50-to-lab
           (multiple-value-call #'mat3* +d65-to-d50+ (xyz-of r g b)))
       (if (eq space :lab) (values l a bb) (to-polar l a bb))))
    ((:oklab :oklch)
     (multiple-value-bind (l m s) (multiple-value-call #'mat3* +xyz-to-lms+ (xyz-of r g b))
       (multiple-value-bind (ll a bb)
           (mat3* +lms-to-oklab+ (signed-expt l (/ 1d0 3)) (signed-expt m (/ 1d0 3))
                  (signed-expt s (/ 1d0 3)))
         (if (eq space :oklab) (values ll a bb) (to-polar ll a bb)))))
    (:hsl (srgb-to-hsl r g b))
    (:hwb (let ((h (srgb-to-hsl r g b)))
            (values h (min r g b) (- 1 (max r g b)))))))

(defun space-to-srgb (space c0 c1 c2)
  "The sRGB color (0..1, not clipped) of the components C0 C1 C2 in SPACE."
  (ecase space
    (:srgb (values c0 c1 c2))
    (:srgb-linear (values (srgb-encode c0) (srgb-encode c1) (srgb-encode c2)))
    ((:display-p3 :a98-rgb :rec2020)
     (let ((tf (if (eq space :display-p3) :srgb space)))
       (multiple-value-call #'srgb-of
         (mat3* (third (assoc space +linear-matrices+))
                (transfer-decode tf c0) (transfer-decode tf c1) (transfer-decode tf c2)))))
    (:prophoto-rgb
     (multiple-value-call #'srgb-of
       (multiple-value-call #'mat3* +d50-to-d65+
         (mat3* (mat3-inverse +xyz-d50-to-linear-prophoto+)
                (transfer-decode space c0) (transfer-decode space c1)
                (transfer-decode space c2)))))
    (:xyz (srgb-of c0 c1 c2))
    (:xyz-d50 (multiple-value-call #'srgb-of (mat3* +d50-to-d65+ c0 c1 c2)))
    ((:lab :lch)
     (multiple-value-call #'srgb-of
       (multiple-value-call #'mat3* +d50-to-d65+
         (if (eq space :lab)
             (lab-to-xyz-d50 c0 c1 c2)
             (multiple-value-call #'lab-to-xyz-d50 (from-polar c0 c1 c2))))))
    ((:oklab :oklch)
     (multiple-value-bind (l a b) (if (eq space :oklab) (values c0 c1 c2) (from-polar c0 c1 c2))
       (multiple-value-bind (l_ m_ s_) (mat3* (mat3-inverse +lms-to-oklab+) l a b)
         (multiple-value-call #'srgb-of
           (mat3* (mat3-inverse +xyz-to-lms+) (* l_ l_ l_) (* m_ m_ m_) (* s_ s_ s_))))))
    (:hsl (hsl-to-srgb c0 c1 c2))
    (:hwb (if (>= (+ c1 c2) 1)
              (let ((gray (/ c1 (+ c1 c2)))) (values gray gray gray))
              (multiple-value-bind (r g b) (hsl-to-srgb c0 1d0 0.5d0)
                (let ((k (- 1 c1 c2)))
                  (values (+ c1 (* r k)) (+ c1 (* g k)) (+ c1 (* b k)))))))))

(defun hue-index (space)
  "Which component of SPACE is a hue (0 or 2), or NIL."
  (case space ((:hsl :hwb) 0) ((:lch :oklch) 2) (t nil)))

(defun powerless-hue-p (space c0 c1 c2)
  "True when the color C0 C1 C2 of SPACE has no hue (a gray)."
  (declare (ignore c0))
  (case space
    (:hsl (< (abs c1) 1d-6))
    (:hwb (>= (+ c1 c2) (- 1 1d-6)))
    (:lch (< c1 1d-2))
    (:oklch (< c1 1d-4))
    (t nil)))

;;; ---- mixing

(defun color-mixer (from to interpolation)
  "A function of t (0..1) that gives the color (values r g b a), r g b
0..255, between the stop colors FROM and TO, (r g b a) with r g b 0..255,
mixed as INTERPOLATION (space . hue method) says, premultiplied."
  (let* ((space (car interpolation))
         (method (cdr interpolation))
         (hue (hue-index space))
         (a0 (coerce (fourth from) 'double-float)) (a1 (coerce (fourth to) 'double-float)))
    (flet ((components (c)
             (multiple-value-list
              (srgb-to-space space (/ (first c) 255d0) (/ (second c) 255d0)
                             (/ (third c) 255d0)))))
      (let ((p (components from)) (q (components to)))
        (when hue
          (let ((none-p (apply #'powerless-hue-p space p))
                (none-q (apply #'powerless-hue-p space q)))
            (cond ((and none-p none-q) (setf (nth hue p) 0d0 (nth hue q) 0d0))
                  (none-p (setf (nth hue p) (nth hue q)))
                  (none-q (setf (nth hue q) (nth hue p)))))
          (let* ((h0 (mod (nth hue p) 360d0)) (h1 (mod (nth hue q) 360d0)) (d (- h1 h0)))
            (case method
              (:shorter (cond ((> d 180) (incf h0 360)) ((< d -180) (incf h1 360))))
              (:longer (cond ((< 0 d 180) (incf h0 360)) ((and (<= d 0) (> d -180)) (incf h1 360))))
              (:increasing (when (< d 0) (incf h1 360)))
              (:decreasing (when (> d 0) (incf h0 360))))
            (setf (nth hue p) h0 (nth hue q) h1)))
        ;; premultiplied (not the hue)
        (loop for i from 0 below 3
              unless (eql i hue)
                do (setf (nth i p) (* (nth i p) a0) (nth i q) (* (nth i q) a1)))
        (lambda (tt)
          (let* ((a (+ a0 (* tt (- a1 a0))))
                 (c (loop for i from 0 below 3
                          collect (let ((v (+ (nth i p) (* tt (- (nth i q) (nth i p))))))
                                    (if (and (not (eql i hue)) (plusp a)) (/ v a) v)))))
            (multiple-value-bind (r g b) (apply #'space-to-srgb space c)
              (flet ((level (v) (* 255 (max 0d0 (min 1d0 v)))))
                (values (level r) (level g) (level b) a)))))))))

(defparameter *gradient-segment-samples* 64
  "Into how many pieces a segment of a gradient that is not mixed linearly
in sRGB is cut.")

(defun simplify-stops (stops)
  "STOPS ((position r g b a) ...) of one segment without the ones that
lie, within a fraction of a level, on the line between their neighbors."
  (let* ((v (coerce stops 'simple-vector))
         (n (length v))
         ;; the numbers of stop I at 5I .. 5I+4, as doubles (no boxing in
         ;; the loops: the test is cubic in the number of stops)
         (d (make-array (* 5 n) :element-type 'double-float))
         (out '()) (i 0))
    (declare (fixnum n i))
    (dotimes (k n)
      (loop for x in (svref v k) for j from 0 below 5
            do (setf (aref d (+ (* 5 k) j)) (float x 1d0))))
    (flet ((on-line-p (a b k)
             ;; is stop K on the straight line from A to B?
             (declare (fixnum a b k))
             (let* ((a5 (* 5 a)) (b5 (* 5 b)) (k5 (* 5 k))
                    (span (- (aref d b5) (aref d a5)))
                    (f (if (plusp span) (/ (- (aref d k5) (aref d a5)) span) 0d0)))
               (declare (fixnum a5 b5 k5) (double-float span f))
               (loop for j fixnum from 1 to 4
                     always (<= (abs (- (+ (aref d (+ a5 j))
                                           (* f (- (aref d (+ b5 j)) (aref d (+ a5 j)))))
                                        (aref d (+ k5 j))))
                                (if (= j 4) 0.002d0 0.4d0))))))
      (push (svref v 0) out)
      (loop while (< i (1- n))
            do (let ((j (1+ i)))
                 (declare (fixnum j))
                 ;; the farthest stop the line from I can reach
                 (loop while (and (< (1+ j) n)
                                  (loop for k fixnum from (1+ i) to j always (on-line-p i (1+ j) k)))
                       do (incf j))
                 (push (svref v j) out)
                 (setf i j))))
    (nreverse out)))

(defun mix-segment (from to hint interpolation)
  "The stops (position r g b a) from the stop FROM to the stop TO (position
r g b a, positions 0..1 of the gradient line): HINT the position of the
color hint between them or NIL."
  (let* ((p0 (first from)) (p1 (first to)) (span (- p1 p0))
         (c0 (rest from)) (c1 (rest to)))
    (cond
      ((<= span 1d-9) (list from to))
      ;; a hint at either end: a hard stop there
      ((and hint (<= hint p0)) (list from (cons p0 c1) to))
      ((and hint (>= hint p1)) (list from (cons p1 c0) to))
      ((and (null hint)
            (or (equal c0 c1)
                (and (null interpolation) (= (fourth c0) (fourth c1)))))
       (list from to))
      (t
       (let* ((mixer (color-mixer c0 c1 (or interpolation '(:srgb . :shorter))))
              (h (and hint (/ (- hint p0) span)))
              ;; (f tt): the fractions of the segment where the colors are
              ;; computed and how far they are mixed there
              (points
                (if h
                    ;; as Chrome: 9 stops in the segment, the colors bent
                    ;; by the hint (t^(log 0.5 / log h)), mixed linearly
                    ;; between them
                    (let ((exponent (/ (log 0.5d0) (log h))))
                      (mapcar (lambda (f) (list f (if (plusp f) (expt f exponent) 0d0)))
                              (append '(0d0)
                                      (if (> h (- 1 h))
                                          (append (loop for y from 0 below 7
                                                        collect (* h (/ (+ 7 y) 13d0)))
                                                  (list (+ h (/ (- 1 h) 3))
                                                        (+ h (* 2 (/ (- 1 h) 3)))))
                                          (append (list (/ h 3) (* 2 (/ h 3)))
                                                  (loop for y from 0 below 7
                                                        collect (+ h (* (- 1 h) (/ y 13d0))))))
                                      '(1d0))))
                    '((0d0 0d0) (1d0 1d0))))
              ;; between them the colors are mixed as the gradient says:
              ;; cut into pieces unless that is linear in sRGB
              (pieces (if (and (null interpolation) (= (fourth c0) (fourth c1)))
                          1
                          (ceiling *gradient-segment-samples* (1- (length points))))))
         (simplify-stops
          (append
           (loop for (a b) on points
                 while b
                 append (loop for k from 0 below pieces
                              collect (let ((u (/ k (coerce pieces 'double-float))))
                                        (multiple-value-call #'list
                                          (+ p0 (* span (+ (first a) (* u (- (first b) (first a))))))
                                          (funcall mixer (+ (second a)
                                                            (* u (- (second b) (second a)))))))))
           (list (multiple-value-call #'list p1 (funcall mixer 1d0))))))))))

(defun expand-gradient-stops (stops interpolation)
  "STOPS (position r g b a) and hints (:hint position), positions 0..1 of
the gradient line in order, as stops (position r g b a) that a canvas
can mix linearly in sRGB without premultiplying: a segment mixed
otherwise (INTERPOLATION, see GRADIENT-INTERPOLATION; NIL sRGB) is cut
into short ones."
  (let ((out '()) (previous nil) (hint nil))
    (dolist (stop stops)
      (cond ((eq (first stop) :hint) (setf hint (second stop)))
            (previous
             (let ((segment (mix-segment previous stop hint interpolation)))
               ;; (the first is the end of the segment before)
               (setf out (revappend (rest segment) out)))
             (setf previous stop hint nil))
            (t (push stop out) (setf previous stop))))
    (nreverse out)))
