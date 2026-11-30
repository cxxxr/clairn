;;;; The filter of the 2D context (CSS filter functions): what a drawing
;;;; operation draws is drawn on a layer first, filtered, and then drawn
;;;; on the bitmap (with the shadow, the global alpha, the operation and
;;;; the clip).  The color filters work in sRGB, as Chrome's do.

(defpackage :clairn/canvas/filter
  (:use :cl :clairn.util)
  (:import-from :clairn/canvas/raster #:div255 #:color-paint #:mask #:make-mask #:mask-x #:mask-y
                #:mask-width #:mask-height #:mask-data #:blur-mask)
  (:import-from :clairn.css)
  (:export #:parse-canvas-filter #:filtered-mask))
(in-package :clairn/canvas/filter)

;;; ---- parsing

(defun filter-length (value em allow-negative)
  "The length VALUE in px (em relative to EM), or NIL."
  (let ((length (handler-case (clairn/css/values::parse-length value allow-negative) (error () nil))))
    (and length
         (let ((px (let ((clairn/css/values::*em* em) (clairn/css/values::*rem* 16d0))
                     (handler-case (clairn.css:compute-length length) (error () nil)))))
           (and (realp px) (or allow-negative (>= px 0)) (coerce px 'double-float))))))

(defun filter-amount (value)
  "The number or percentage VALUE (not negative) as a number, or NIL."
  (cond ((clairn/css/syntax::token-number-p value)
         (and (>= (cdr value) 0) (coerce (cdr value) 'double-float)))
        ((clairn/css/syntax::token-percentage-p value)
         (and (>= (cdr value) 0) (/ (cdr value) 100d0)))
        (t nil)))

(defun filter-angle (value)
  "The angle VALUE in degrees (a plain 0 too), or NIL."
  (cond ((clairn/css/syntax::token-number-p value) (and (zerop (cdr value)) 0d0))
        ((clairn/css/syntax::token-dimension-p value)
         (let ((unit (clairn/css/values::keyword-of (cddr value))))
           (and (member unit '(:deg :rad :grad :turn))
                (clairn/css/values::dim-px (clairn/css/values::make-dim (cadr value) unit)))))
        (t nil)))

(defun saturate-matrix (s)
  (vector (+ 0.213d0 (* 0.787d0 s)) (- 0.715d0 (* 0.715d0 s)) (- 0.072d0 (* 0.072d0 s))
          (- 0.213d0 (* 0.213d0 s)) (+ 0.715d0 (* 0.285d0 s)) (- 0.072d0 (* 0.072d0 s))
          (- 0.213d0 (* 0.213d0 s)) (- 0.715d0 (* 0.715d0 s)) (+ 0.072d0 (* 0.928d0 s))))

(defun grayscale-matrix (n)
  (let ((s (- 1 n)))
    (vector (+ 0.2126d0 (* 0.7874d0 s)) (- 0.7152d0 (* 0.7152d0 s)) (- 0.0722d0 (* 0.0722d0 s))
            (- 0.2126d0 (* 0.2126d0 s)) (+ 0.7152d0 (* 0.2848d0 s)) (- 0.0722d0 (* 0.0722d0 s))
            (- 0.2126d0 (* 0.2126d0 s)) (- 0.7152d0 (* 0.7152d0 s)) (+ 0.0722d0 (* 0.9278d0 s)))))

(defun sepia-matrix (n)
  (let ((s (- 1 n)))
    (vector (+ 0.393d0 (* 0.607d0 s)) (- 0.769d0 (* 0.769d0 s)) (- 0.189d0 (* 0.189d0 s))
            (- 0.349d0 (* 0.349d0 s)) (+ 0.686d0 (* 0.314d0 s)) (- 0.168d0 (* 0.168d0 s))
            (- 0.272d0 (* 0.272d0 s)) (- 0.534d0 (* 0.534d0 s)) (+ 0.131d0 (* 0.869d0 s)))))

(defun hue-rotate-matrix (degrees)
  (let* ((a (* degrees (/ pi 180))) (c (cos a)) (s (sin a)))
    (vector (+ 0.213d0 (* c 0.787d0) (* s -0.213d0))
            (+ 0.715d0 (* c -0.715d0) (* s -0.715d0))
            (+ 0.072d0 (* c -0.072d0) (* s 0.928d0))
            (+ 0.213d0 (* c -0.213d0) (* s 0.143d0))
            (+ 0.715d0 (* c 0.285d0) (* s 0.140d0))
            (+ 0.072d0 (* c -0.072d0) (* s -0.283d0))
            (+ 0.213d0 (* c -0.213d0) (* s -0.787d0))
            (+ 0.715d0 (* c -0.715d0) (* s 0.715d0))
            (+ 0.072d0 (* c 0.928d0) (* s 0.072d0)))))

(defun parse-filter-function (value em)
  "One step of a filter, or :invalid.  A step: (:matrix m) with M the 3 x 3
matrix of the color, (:linear slope intercept) of the color channels,
(:opacity n), (:blur sigma), (:drop-shadow color dx dy sigma), or NIL
(nothing to do: url())."
  (cond
    ((and (consp value) (eq (car value) :url)) nil)
    ((clairn/css/syntax::fn-p value)
     (let* ((name (ascii-downcase (clairn/css/syntax::fn-name value)))
            (args (remove :ws (clairn/css/syntax::fn-args value)))
            (arg (first args)))
       (flet ((amount (default clamp)
                (cond ((null args) default)
                      ((cdr args) nil)
                      (t (let ((n (filter-amount arg)))
                           (and n (if clamp (min 1d0 n) n)))))))
         (or
          (cond
            ((string= name "url") nil)
            ((string= name "blur")
             (let ((sigma (cond ((null args) 0d0)
                                ((cdr args) nil)
                                (t (filter-length arg em nil)))))
               (and sigma (list :blur sigma))))
            ((string= name "brightness")
             (let ((n (amount 1d0 nil))) (and n (list :linear n 0d0))))
            ((string= name "contrast")
             (let ((n (amount 1d0 nil))) (and n (list :linear n (- 0.5d0 (* 0.5d0 n))))))
            ((string= name "invert")
             (let ((n (amount 1d0 t))) (and n (list :linear (- 1 (* 2 n)) n))))
            ((string= name "opacity")
             (let ((n (amount 1d0 t))) (and n (list :opacity n))))
            ((string= name "saturate")
             (let ((n (amount 1d0 nil))) (and n (list :matrix (saturate-matrix n)))))
            ((string= name "grayscale")
             (let ((n (amount 1d0 t))) (and n (list :matrix (grayscale-matrix n)))))
            ((string= name "sepia")
             (let ((n (amount 1d0 t))) (and n (list :matrix (sepia-matrix n)))))
            ((string= name "hue-rotate")
             (let ((a (cond ((null args) 0d0) ((cdr args) nil) (t (filter-angle arg)))))
               (and a (list :matrix (hue-rotate-matrix a)))))
            ((string= name "drop-shadow")
             (let ((color nil) (lengths '()) (ok t))
               (dolist (a args)
                 (let ((length (and (< (length lengths) 3)
                                    (filter-length a em (< (length lengths) 2)))))
                   (cond (length
                          (when (and color (eq color :after)) (setf ok nil))
                          (push length lengths))
                         ((and (null color) (not (eq color :after)))
                          (let ((c (handler-case (clairn.css:parse-color a) (error () nil))))
                            (cond ((eq c :currentcolor) (setf c (clairn/css/values::make-color 0 0 0 1)))
                                  ((not (clairn/css/values::color-p c)) (setf ok nil c nil)))
                            ;; a color after the lengths ends them
                            (when (and c lengths (< (length lengths) 2)) (setf ok nil))
                            (setf color c)))
                         (t (setf ok nil)))))
               (setf lengths (nreverse lengths))
               (and ok (<= 2 (length lengths) 3)
                    (list :drop-shadow (or color (clairn/css/values::make-color 0 0 0 1))
                          (first lengths) (second lengths)
                          (/ (or (third lengths) 0d0) 2)))))
            (t nil))
          :invalid))))
    (t :invalid)))

(defun parse-canvas-filter (string em)
  "The filter STRING as a list of steps (NIL for none), and true when it
is one (else the filter does not change)."
  (let ((values (remove :ws (handler-case (clairn.css:component-values-from-string string)
                              (error () nil)))))
    (cond ((null values) (values nil nil))
          ((and (null (cdr values)) (clairn/css/syntax::ident-is (first values) "none"))
           (values nil t))
          (t
           (let ((steps '()))
             (dolist (value values (values (nreverse steps) t))
               (let ((step (parse-filter-function value em)))
                 (cond ((eq step :invalid) (return (values nil nil)))
                       (step (push step steps))))))))))

;;; ---- layers: premultiplied RGBA over a rectangle of the bitmap

(defstruct (layer (:constructor make-layer (x y width height data)))
  (x 0 :type fixnum) (y 0 :type fixnum)
  (width 0 :type fixnum) (height 0 :type fixnum)
  (data (make-octets 0) :type octets))

(defun mask-layer (mask paint)
  "The pixels that PAINT gives where MASK covers."
  (let* ((w (mask-width mask)) (h (mask-height mask))
         (md (mask-data mask)) (data (make-octets (* 4 w h)))
         (solid (and (vectorp paint) paint)))
    (dotimes (row h)
      (dotimes (col w)
        (let ((c (aref md (+ (* row w) col))) (o (* 4 (+ (* row w) col))))
          (when (plusp c)
            (multiple-value-bind (r g b a)
                (if solid
                    (values (svref solid 0) (svref solid 1) (svref solid 2) (svref solid 3))
                    (funcall paint (+ (mask-x mask) col) (+ (mask-y mask) row)))
              (setf (aref data o) (div255 (* r c)) (aref data (+ o 1)) (div255 (* g c))
                    (aref data (+ o 2)) (div255 (* b c)) (aref data (+ o 3)) (div255 (* a c))))))))
    (make-layer (mask-x mask) (mask-y mask) w h data)))

(defun map-colors (layer function)
  "Each pixel of LAYER through FUNCTION of r g b a (0..1, not
premultiplied) giving r g b a, clamped."
  (let ((data (layer-data layer)))
    (loop for o from 0 below (length data) by 4
          do (let ((a (aref data (+ o 3))))
               (multiple-value-bind (r g b na)
                   (if (plusp a)
                       (funcall function (/ (aref data o) (* 1d0 a)) (/ (aref data (+ o 1)) (* 1d0 a))
                                (/ (aref data (+ o 2)) (* 1d0 a)) (/ a 255d0))
                       (funcall function 0d0 0d0 0d0 0d0))
                 (let ((na (max 0d0 (min 1d0 na))))
                   (flet ((channel (c) (round (* 255 na (max 0d0 (min 1d0 c))))))
                     (setf (aref data o) (channel r) (aref data (+ o 1)) (channel g)
                           (aref data (+ o 2)) (channel b)
                           (aref data (+ o 3)) (round (* 255 na))))))))
    layer))

(defun blur-layer (layer sigma)
  "LAYER blurred (a Gaussian of SIGMA, as three box blurs), grown to hold it."
  (if (<= sigma 0)
      layer
      (let* ((channels (loop for k below 4
                             collect (let ((mask (make-mask (layer-x layer) (layer-y layer)
                                                            (layer-width layer) (layer-height layer)
                                                            (make-octets (* (layer-width layer)
                                                                            (layer-height layer)))))
                                           (data (layer-data layer)))
                                       (dotimes (i (length (mask-data mask)) (blur-mask mask sigma))
                                         (setf (aref (mask-data mask) i)
                                               (aref data (+ (* 4 i) k)))))))
             (first (first channels))
             (w (mask-width first)) (h (mask-height first))
             (data (make-octets (* 4 w h))))
        (loop for mask in channels
              for k from 0
              do (let ((md (mask-data mask)))
                   (dotimes (i (* w h))
                     (setf (aref data (+ (* 4 i) k)) (aref md i)))))
        ;; (a premultiplied color has no channel above its alpha)
        (loop for o from 0 below (length data) by 4
              do (let ((a (aref data (+ o 3))))
                   (dotimes (k 3)
                     (setf (aref data (+ o k)) (min a (aref data (+ o k)))))))
        (make-layer (mask-x first) (mask-y first) w h data))))

(defun layer-over (top bottom)
  "TOP drawn over BOTTOM (source-over): a layer holding both."
  (let* ((x0 (min (layer-x top) (layer-x bottom))) (y0 (min (layer-y top) (layer-y bottom)))
         (x1 (max (+ (layer-x top) (layer-width top)) (+ (layer-x bottom) (layer-width bottom))))
         (y1 (max (+ (layer-y top) (layer-height top)) (+ (layer-y bottom) (layer-height bottom))))
         (w (- x1 x0)) (h (- y1 y0))
         (data (make-octets (* 4 w h))))
    (flet ((put (layer over)
             (let ((ld (layer-data layer)) (lw (layer-width layer)))
               (dotimes (row (layer-height layer))
                 (dotimes (col lw)
                   (let ((i (* 4 (+ (* row lw) col)))
                         (o (* 4 (+ (* (+ row (- (layer-y layer) y0)) w)
                                    col (- (layer-x layer) x0)))))
                     (if over
                         (let ((inverse (- 255 (aref ld (+ i 3)))))
                           (dotimes (k 4)
                             (setf (aref data (+ o k))
                                   (min 255 (+ (aref ld (+ i k))
                                               (div255 (* (aref data (+ o k)) inverse)))))))
                         (replace data ld :start1 o :start2 i :end2 (+ i 4)))))))))
      (put bottom nil)
      (put top t))
    (make-layer x0 y0 w h data)))

(defun drop-shadow-layer (layer color dx dy sigma)
  (let* ((w (layer-width layer)) (h (layer-height layer))
         (paint (color-paint color 1))
         (data (make-octets (* 4 w h)))
         (source (layer-data layer)))
    (dotimes (i (* w h))
      (let ((a (aref source (+ (* 4 i) 3))))
        (dotimes (k 4)
          (setf (aref data (+ (* 4 i) k)) (div255 (* a (svref paint k)))))))
    (let ((shadow (blur-layer (make-layer (+ (layer-x layer) (round dx)) (+ (layer-y layer) (round dy))
                                          w h data)
                              sigma)))
      (layer-over layer shadow))))

(defun filter-layer (layer steps)
  "LAYER through the filter STEPS."
  (dolist (step steps layer)
    (setf layer
          (ecase (first step)
            (:matrix
             (let ((m (second step)))
               (map-colors layer
                           (lambda (r g b a)
                             (values (+ (* (svref m 0) r) (* (svref m 1) g) (* (svref m 2) b))
                                     (+ (* (svref m 3) r) (* (svref m 4) g) (* (svref m 5) b))
                                     (+ (* (svref m 6) r) (* (svref m 7) g) (* (svref m 8) b))
                                     a)))))
            (:linear
             (destructuring-bind (slope intercept) (rest step)
               (map-colors layer
                           (lambda (r g b a)
                             (values (+ (* slope r) intercept) (+ (* slope g) intercept)
                                     (+ (* slope b) intercept) a)))))
            (:opacity
             (let ((n (second step)))
               (map-colors layer (lambda (r g b a) (values r g b (* a n))))))
            (:blur (blur-layer layer (second step)))
            (:drop-shadow (apply #'drop-shadow-layer layer (rest step)))))))

(defun filtered-mask (mask paint steps)
  "What MASK and PAINT draw, through the filter STEPS: a new mask and paint."
  (let* ((layer (filter-layer (mask-layer mask paint) steps))
         (w (layer-width layer)) (lx (layer-x layer)) (ly (layer-y layer))
         (data (layer-data layer)))
    (values (make-mask lx ly w (layer-height layer)
                       (make-octets (* w (layer-height layer)) 255))
            (lambda (px py)
              (let ((o (* 4 (+ (* (- py ly) w) (- px lx)))))
                (values (aref data o) (aref data (+ o 1)) (aref data (+ o 2))
                        (aref data (+ o 3))))))))
