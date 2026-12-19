;;;; The 2D context: its state, its styles (colors, gradients, patterns),
;;;; and what it draws (paths, rectangles, text, images, image data).

(defpackage :clairn/canvas/context
  (:use :cl :clairn/util)
  (:import-from :clairn/canvas/raster #:bitmap #:bitmap-width #:bitmap-height #:div255
                #:bitmap-rgba #:fill-bitmap #:put-rgba #:color-paint #:mask #:make-mask #:mask-x #:mask-y
                #:mask-width #:mask-height #:mask-data #:polygon-mask #:point-in-polygons-p
                #:intersect-clip #:blur-mask #:*unbounded-operations* #:composite)
  (:import-from :clairn/canvas/path #:identity-transform #:multiply-transform #:invert-transform
                #:apply-transform #:transform-scale #:transform-polygon #:path #:make-path
                #:path-current #:path-last-point #:path-move-to #:path-line-to #:path-close
                #:flatten-cubic #:arc-segments #:arc-sweep #:path-polygons #:stroke-polygons)
  (:import-from :clairn/canvas/filter #:parse-canvas-filter #:filtered-mask)
  (:import-from :clairn/css)
  (:import-from :clairn/platform)
  (:export #:canvas-gradient-p #:canvas-gradient-js #:make-linear-gradient #:make-radial-gradient
           #:make-conic-gradient #:gradient-add-stop #:canvas-pattern-p #:canvas-pattern-js
           #:canvas-pattern-origin-clean
           #:make-pattern #:pattern-set-transform #:style-string #:context #:make-context
           #:context-p #:context-bitmap #:context-owner #:reset-context #:set-context-filter
           #:set-letter-spacing #:set-word-spacing #:set-fill-style #:set-stroke-style
           #:set-shadow-color #:line-dash #:set-line-dash #:save-state #:restore-state
           #:set-transform #:transform-by #:translate #:scale-by #:rotate-by #:reset-transform
           #:begin-path #:swap-path #:close-path #:move-to #:line-to #:quadratic-curve-to
           #:bezier-curve-to #:ellipse #:arc #:arc-to #:rect #:round-rect #:fill-path
           #:stroke-path #:clip-path #:point-in-path-p #:point-in-stroke-p #:fill-rect
           #:stroke-rect #:clear-rect #:draw-image #:draw-rgba-polygon #:get-image-data
           #:put-image-data #:set-context-font #:fill-text #:stroke-text #:measure-text
           #:fill-style #:stroke-style #:line-width #:line-cap #:line-join #:miter-limit
           #:line-dash-offset #:global-alpha #:composite-operation #:context-font #:text-align
           #:text-baseline #:text-direction #:shadow-blur #:shadow-color #:shadow-offset-x
           #:shadow-offset-y #:image-smoothing #:context-transform #:context-filter
           #:letter-spacing #:word-spacing))
(in-package :clairn/canvas/context)

;;; ---- styles

(defstruct (canvas-gradient (:constructor %make-gradient (kind params)))
  kind                       ; :linear :radial :conic
  params                     ; linear: x0 y0 x1 y1; radial: x0 y0 r0 x1 y1 r1; conic: angle x y
  (stops '())                ; (offset r g b a) in the order they were added
  (table nil)                ; 256 premultiplied colors, made when needed
  (js nil))                  ; what the binding keeps (its JavaScript object)

(defun make-linear-gradient (x0 y0 x1 y1) (%make-gradient :linear (list x0 y0 x1 y1)))
(defun make-radial-gradient (x0 y0 r0 x1 y1 r1)
  (%make-gradient :radial (list x0 y0 r0 x1 y1 r1)))
(defun make-conic-gradient (angle x y) (%make-gradient :conic (list angle x y)))

(defun parse-canvas-color (string)
  "The clairn/css color of STRING, or NIL when it is not a color."
  (let ((values (clairn/css:strip-ws (clairn/css:component-values-from-string string))))
    (and values (null (cdr values))
         (let ((color (clairn/css:light-color
                       (handler-case (clairn/css:parse-color (first values)) (error () nil)))))
           (cond ((eq color :currentcolor) (clairn/css/values::make-color 0 0 0 1))
                 ((clairn/css/values::color-p color) color)
                 (t nil))))))

(defun gradient-add-stop (gradient offset color-string)
  "addColorStop: :index-size or :syntax when they are wrong, else NIL."
  (let ((color (parse-canvas-color color-string)))
    (cond ((not (<= 0 offset 1)) :index-size)
          ((null color) :syntax)
          (t
           (setf (canvas-gradient-stops gradient)
                 (stable-sort (append (canvas-gradient-stops gradient)
                                      (list (list offset (clairn/css/values::color-r color)
                                                  (clairn/css/values::color-g color)
                                                  (clairn/css/values::color-b color)
                                                  (clairn/css/values::color-a color))))
                              #'< :key #'first)
                 (canvas-gradient-table gradient) nil)
           nil))))

(defun gradient-table (gradient)
  "256 premultiplied colors (r g b a ...) from offset 0 to 1."
  (or (canvas-gradient-table gradient)
      (setf (canvas-gradient-table gradient)
            (let ((table (make-array (* 4 256)))
                  (stops (canvas-gradient-stops gradient)))
              (dotimes (i 256 table)
                (let ((tt (/ i 255d0))
                       (lower (first stops)) (upper nil))
                  (dolist (stop stops)
                    (if (<= (first stop) tt)
                        (setf lower stop)
                        (progn (setf upper stop) (return))))
                  (let* ((upper (or upper lower))
                         (span (- (first upper) (first lower)))
                         (f (if (and (plusp span) (> tt (first lower)))
                                (min 1d0 (/ (- tt (first lower)) span))
                                0d0))
                         (a (+ (fifth lower) (* f (- (fifth upper) (fifth lower)))))
                         (alpha (floor (+ (* 255 a) 1/2))))
                    (flet ((channel (k)
                             (round (* (+ (nth k lower) (* f (- (nth k upper) (nth k lower))))
                                       a))))
                      (setf (svref table (* 4 i)) (min alpha (channel 1))
                            (svref table (+ 1 (* 4 i))) (min alpha (channel 2))
                            (svref table (+ 2 (* 4 i))) (min alpha (channel 3))
                            (svref table (+ 3 (* 4 i))) alpha)))))))))

(defstruct (canvas-pattern (:constructor %make-pattern))
  data width height          ; premultiplied RGBA
  (repeat-x t) (repeat-y t)
  (transform (identity-transform))
  (js nil)
  ;; (HTML: false when made from an image that is not CORS-same-origin)
  (origin-clean t))

(defun make-pattern (data width height repetition)
  "createPattern: REPETITION repeat, repeat-x, repeat-y or no-repeat."
  (%make-pattern :data data :width width :height height
                 :repeat-x (member repetition '("repeat" "repeat-x" "") :test #'string=)
                 :repeat-y (member repetition '("repeat" "repeat-y" "") :test #'string=)))

(defun pattern-set-transform (pattern a b c d e f)
  (setf (canvas-pattern-transform pattern) (vector a b c d e f)))

(defun color-style-string (color)
  "A color as fillStyle gives it back: #rrggbb, or rgba() when not opaque."
  (if (>= (clairn/css/values::color-a color) 1)
      (format nil "#~(~2,'0X~2,'0X~2,'0X~)" (clairn/css/values::color-r color)
              (clairn/css/values::color-g color) (clairn/css/values::color-b color))
      (format nil "rgba(~D, ~D, ~D, ~A)" (clairn/css/values::color-r color) (clairn/css/values::color-g color)
              (clairn/css/values::color-b color)
              (let ((a (clairn/css/values::color-a color)))
                (if (zerop a) "0" (clairn/css/values::format-alpha a))))))

(defun style-string (style)
  "The string of a color style, or NIL for a gradient or a pattern."
  (and (clairn/css/values::color-p style) (color-style-string style)))

;;; ---- state

(defstruct (state (:copier copy-state))
  (transform (identity-transform))
  (fill-style (clairn/css/values::make-color 0 0 0 1))
  (stroke-style (clairn/css/values::make-color 0 0 0 1))
  (line-width 1d0) (line-cap :butt) (line-join :miter) (miter-limit 10d0)
  (dashes #()) (dash-offset 0d0)
  (global-alpha 1d0) (composite :source-over)
  (font "10px sans-serif") (font-spec nil)
  (text-align :start) (text-baseline :alphabetic) (direction :ltr)
  (shadow-blur 0d0) (shadow-color (clairn/css/values::make-color 0 0 0 0))
  (shadow-offset-x 0d0) (shadow-offset-y 0d0)
  (smoothing t)
  (filter "none") (filter-steps nil)          ; as set, and parsed (PARSE-CANVAS-FILTER)
  (letter-spacing "0px") (letter-spacing-length 0d0) ; as given back, and a length
  (word-spacing "0px") (word-spacing-length 0d0)
  (clip nil))                ; a MASK (nothing passes outside it), or NIL

(defstruct (context (:constructor %make-context (bitmap)))
  bitmap
  (state (make-state))
  (stack '())
  (path (make-path))
  (colors (make-hash-table :test 'equal))
  (fonts (make-hash-table :test 'equal))
  (text-masks (make-hash-table :test 'equal))
  (mask-bytes 0)
  owner)                     ; what the binding keeps (its canvas object)

(defun make-context (bitmap) (%make-context bitmap))

(defun reset-context (context)
  "reset(), and what a new size of the canvas does: the state and the path
are the initial ones."
  (setf (context-state context) (make-state)
        (context-stack context) '()
        (context-path context) (make-path))
  context)

(defmacro define-state-accessor (name slot)
  `(progn
     (defun ,name (context) (,slot (context-state context)))
     (defun (setf ,name) (value context) (setf (,slot (context-state context)) value))))

(define-state-accessor fill-style state-fill-style)
(define-state-accessor stroke-style state-stroke-style)
(define-state-accessor line-width state-line-width)
(define-state-accessor line-cap state-line-cap)
(define-state-accessor line-join state-line-join)
(define-state-accessor miter-limit state-miter-limit)
(define-state-accessor line-dash-offset state-dash-offset)
(define-state-accessor global-alpha state-global-alpha)
(define-state-accessor composite-operation state-composite)
(define-state-accessor context-font state-font)
(define-state-accessor text-align state-text-align)
(define-state-accessor text-baseline state-text-baseline)
(define-state-accessor text-direction state-direction)
(define-state-accessor shadow-blur state-shadow-blur)
(define-state-accessor shadow-color state-shadow-color)
(define-state-accessor shadow-offset-x state-shadow-offset-x)
(define-state-accessor shadow-offset-y state-shadow-offset-y)
(define-state-accessor image-smoothing state-smoothing)
(define-state-accessor context-transform state-transform)
(define-state-accessor context-filter state-filter)
(define-state-accessor letter-spacing state-letter-spacing)
(define-state-accessor word-spacing state-word-spacing)

(defun set-context-filter (context string)
  "filter = STRING: kept when it is a filter (none, or CSS filter functions)."
  (multiple-value-bind (steps ok)
      (parse-canvas-filter string (getf (font-spec context) :size 10d0))
    (when ok
      (setf (state-filter (context-state context)) string
            (state-filter-steps (context-state context)) steps))))

(defun parse-spacing (string)
  "The CSS length STRING (with a unit, nothing around it) as a length to
compute, and as it is given back; NIL when it is not one."
  (let ((values (handler-case (clairn/css:component-values-from-string string)
                  (error () nil))))
    (when (and values (null (cdr values)) (clairn/css/syntax::token-dimension-p (first values)))
      (let ((length (handler-case (clairn/css/values::parse-length (first values) t)
                      (error () nil))))
        (when length
          (values length
                  (with-output-to-string (out)
                    (clairn/css/syntax::serialize-number (cadr (first values)) out)
                    (write-string (ascii-downcase (cddr (first values))) out))))))))

(defun spacing-px (length font-size)
  "The spacing LENGTH in px for text of FONT-SIZE px (em is the font size)."
  (if (realp length)
      (coerce length 'double-float)
      (let ((px (let ((clairn/css/values::*em* font-size) (clairn/css/values::*rem* 16d0))
                  (handler-case (clairn/css:compute-length length) (error () 0d0)))))
        (if (realp px) (coerce px 'double-float) 0d0))))

(defun set-letter-spacing (context string)
  (multiple-value-bind (length text) (parse-spacing string)
    (when length
      (setf (state-letter-spacing (context-state context)) text
            (state-letter-spacing-length (context-state context)) length))))

(defun set-word-spacing (context string)
  (multiple-value-bind (length text) (parse-spacing string)
    (when length
      (setf (state-word-spacing (context-state context)) text
            (state-word-spacing-length (context-state context)) length))))

(defun cached-style (table string parse)
  ;; Style setters often alternate between a handful of colors and fonts.
  (if (> (length string) 256)
      (funcall parse string)
      (or (gethash string table)
          (when-let (style (funcall parse string))
            (when (>= (hash-table-count table) 128) (clrhash table))
            (setf (gethash (copy-seq string) table) style)))))

(defun set-fill-style (context value)
  "VALUE: a color string, a CANVAS-GRADIENT or a CANVAS-PATTERN; anything
else is ignored."
  (let ((style (if (stringp value)
                   (cached-style (context-colors context) value #'parse-canvas-color)
                   value)))
    (when style (setf (fill-style context) style))))

(defun set-stroke-style (context value)
  (let ((style (if (stringp value)
                   (cached-style (context-colors context) value #'parse-canvas-color)
                   value)))
    (when style (setf (stroke-style context) style))))

(defun set-shadow-color (context string)
  (let ((color (parse-canvas-color string)))
    (when color (setf (shadow-color context) color))))

(defun line-dash (context) (state-dashes (context-state context)))

(defun set-line-dash (context dashes)
  "setLineDash: DASHES a list of numbers; ignored when one is negative or
not finite.  An odd list is repeated."
  (when (every (lambda (d) (and (realp d) (>= d 0) (< d 1d300))) dashes)
    (setf (state-dashes (context-state context))
          (coerce (if (oddp (length dashes)) (append dashes dashes) dashes) 'simple-vector))))

(defun save-state (context)
  (push (copy-state (context-state context)) (context-stack context))
  (setf (context-state context) (copy-state (context-state context))))

(defun restore-state (context)
  (when (context-stack context)
    (setf (context-state context) (pop (context-stack context)))))

;;; ---- transforms

(defun set-transform (context a b c d e f)
  (setf (context-transform context) (vector a b c d e f)))

(defun transform-by (context a b c d e f)
  (setf (context-transform context)
        (multiply-transform (context-transform context) (vector a b c d e f))))

(defun translate (context x y) (transform-by context 1d0 0d0 0d0 1d0 x y))
(defun scale-by (context x y) (transform-by context x 0d0 0d0 y 0d0 0d0))
(defun rotate-by (context angle)
  (let ((c (cos angle)) (s (sin angle)))
    (transform-by context c s (- s) c 0d0 0d0)))
(defun reset-transform (context) (setf (context-transform context) (identity-transform)))

;;; ---- building the path

(defun device (context x y)
  (apply-transform (context-transform context) x y))

(defun begin-path (context) (setf (context-path context) (make-path)))

(defun swap-path (context path)
  "Make PATH (or a new one) the current path; give back the one there was."
  (prog1 (context-path context)
    (setf (context-path context) (or path (make-path)))))

(defun close-path (context) (path-close (context-path context)))

(defun move-to (context x y)
  (multiple-value-bind (dx dy) (device context x y)
    (path-move-to (context-path context) dx dy)))

(defun line-to (context x y)
  (multiple-value-bind (dx dy) (device context x y)
    (path-line-to (context-path context) dx dy)))

(defun ensure-subpath (context x y)
  (unless (path-current (context-path context))
    (move-to context x y)))

(defun quadratic-curve-to (context cpx cpy x y)
  (ensure-subpath context cpx cpy)
  (multiple-value-bind (x0 y0) (path-last-point (context-path context))
    (multiple-value-bind (x1 y1) (device context cpx cpy)
      (multiple-value-bind (x3 y3) (device context x y)
        (flatten-cubic (context-path context) x0 y0
                       (+ x0 (* 2/3 (- x1 x0))) (+ y0 (* 2/3 (- y1 y0)))
                       (+ x3 (* 2/3 (- x1 x3))) (+ y3 (* 2/3 (- y1 y3)))
                       x3 y3)))))

(defun bezier-curve-to (context cp1x cp1y cp2x cp2y x y)
  (ensure-subpath context cp1x cp1y)
  (multiple-value-bind (x0 y0) (path-last-point (context-path context))
    (multiple-value-bind (x1 y1) (device context cp1x cp1y)
      (multiple-value-bind (x2 y2) (device context cp2x cp2y)
        (multiple-value-bind (x3 y3) (device context x y)
          (flatten-cubic (context-path context) x0 y0 x1 y1 x2 y2 x3 y3))))))

(defun ellipse (context x y rx ry rotation start end anticlockwise)
  "ellipse(); NIL when a radius is negative (an IndexSizeError)."
  (when (or (minusp rx) (minusp ry)) (return-from ellipse nil))
  (let* ((sweep (arc-sweep start end anticlockwise))
         (n (arc-segments (* (max rx ry) (transform-scale (context-transform context))) sweep))
         (cr (cos rotation)) (sr (sin rotation)))
    (flet ((point (angle)
             (let ((px (* rx (cos angle))) (py (* ry (sin angle))))
               (values (+ x (* cr px) (- (* sr py))) (+ y (* sr px) (* cr py))))))
      (multiple-value-bind (sx sy) (point start)
        (if (path-current (context-path context))
            (line-to context sx sy)
            (move-to context sx sy)))
      (loop for i from 1 to n
            do (multiple-value-bind (px py) (point (+ start (* sweep (/ i n))))
                 (line-to context px py)))))
  t)

(defun arc (context x y r start end anticlockwise)
  (ellipse context x y r r 0d0 start end anticlockwise))

(defun arc-to (context x1 y1 x2 y2 r)
  "arcTo(); NIL when the radius is negative."
  (when (minusp r) (return-from arc-to nil))
  (ensure-subpath context x1 y1)
  (let ((inverse (invert-transform (context-transform context))))
    (multiple-value-bind (dx0 dy0) (path-last-point (context-path context))
      (multiple-value-bind (x0 y0) (if inverse (apply-transform inverse dx0 dy0) (values x1 y1))
        (let* ((ax (- x0 x1)) (ay (- y0 y1)) (bx (- x2 x1)) (by (- y2 y1))
               (la (sqrt (+ (* ax ax) (* ay ay)))) (lb (sqrt (+ (* bx bx) (* by by))))
               (cross (- (* ax by) (* ay bx))))
          (cond
            ((or (and (= x0 x1) (= y0 y1)) (and (= x1 x2) (= y1 y2)) (zerop r)
                 (< (abs cross) (* 1d-9 la lb)))
             (line-to context x1 y1))
            (t
             (let* ((cos-angle (/ (+ (* ax bx) (* ay by)) (* la lb)))
                    (angle (acos (max -1d0 (min 1d0 cos-angle))))
                    (distance (/ r (tan (/ angle 2))))
                    (tx0 (+ x1 (* (/ ax la) distance))) (ty0 (+ y1 (* (/ ay la) distance)))
                    (tx1 (+ x1 (* (/ bx lb) distance))) (ty1 (+ y1 (* (/ by lb) distance)))
                    ;; the center: from the first tangent point along the normal
                    ;; toward the inside of the corner
                    (side (if (> cross 0) 1 -1))
                    (nx (* side (- (/ ay la)))) (ny (* side (/ ax la)))
                    (cx (+ tx0 (* nx r))) (cy (+ ty0 (* ny r)))
                    (a0 (atan (- ty0 cy) (- tx0 cx)))
                    (a1 (atan (- ty1 cy) (- tx1 cx))))
               (line-to context tx0 ty0)
               ;; the short way round from one tangent point to the other
               (arc context cx cy r a0 a1 (> (mod (- a1 a0) (* 2 pi)) pi))))))))
    t))

(defun rect (context x y w h)
  (move-to context x y)
  (line-to context (+ x w) y)
  (line-to context (+ x w) (+ y h))
  (line-to context x (+ y h))
  (close-path context))

(defun round-rect (context x y w h radii)
  "roundRect(): RADII a list of 1 to 4 radii, each a number or (rx . ry).
NIL when they are wrong (a RangeError)."
  (unless (<= 1 (length radii) 4) (return-from round-rect nil))
  (let ((radii (mapcar (lambda (r) (if (consp r) r (cons r r))) radii)))
    (when (some (lambda (r) (or (minusp (car r)) (minusp (cdr r)))) radii)
      (return-from round-rect nil))
    (destructuring-bind (tl tr br bl)
        (ecase (length radii)
          (1 (list (first radii) (first radii) (first radii) (first radii)))
          (2 (list (first radii) (second radii) (first radii) (second radii)))
          (3 (list (first radii) (second radii) (third radii) (second radii)))
          (4 radii))
      ;; a negative width or height mirrors the corners
      (when (minusp w)
        (setf x (+ x w) w (- w))
        (rotatef tl tr) (rotatef bl br))
      (when (minusp h)
        (setf y (+ y h) h (- h))
        (rotatef tl bl) (rotatef tr br))
      ;; radii too large for the sides are scaled down together
      (let ((scale (min 1d0
                        (let ((s (+ (car tl) (car tr)))) (if (plusp s) (/ w s) 1d0))
                        (let ((s (+ (car bl) (car br)))) (if (plusp s) (/ w s) 1d0))
                        (let ((s (+ (cdr tl) (cdr bl)))) (if (plusp s) (/ h s) 1d0))
                        (let ((s (+ (cdr tr) (cdr br)))) (if (plusp s) (/ h s) 1d0)))))
        (flet ((scaled (r) (cons (* scale (car r)) (* scale (cdr r)))))
          (setf tl (scaled tl) tr (scaled tr) br (scaled br) bl (scaled bl))))
      (let ((half-pi (/ pi 2)))
        (move-to context (+ x (car tl)) y)
        (line-to context (- (+ x w) (car tr)) y)
        (ellipse context (- (+ x w) (car tr)) (+ y (cdr tr)) (car tr) (cdr tr) 0d0
                 (- half-pi) 0d0 nil)
        (line-to context (+ x w) (- (+ y h) (cdr br)))
        (ellipse context (- (+ x w) (car br)) (- (+ y h) (cdr br)) (car br) (cdr br) 0d0
                 0d0 half-pi nil)
        (line-to context (+ x (car bl)) (+ y h))
        (ellipse context (+ x (car bl)) (- (+ y h) (cdr bl)) (car bl) (cdr bl) 0d0
                 half-pi pi nil)
        (line-to context x (+ y (cdr tl)))
        (ellipse context (+ x (car tl)) (+ y (cdr tl)) (car tl) (cdr tl) 0d0
                 pi (* 3 half-pi) nil)
        (close-path context))))
  t)

;;; ---- paints

(defun gradient-paint (gradient transform)
  "A function of a pixel giving the premultiplied color of GRADIENT
there, or NIL when it paints nothing."
  (let ((stops (canvas-gradient-stops gradient))
        (inverse (invert-transform transform)))
    (when (and stops inverse)
      (let ((table (gradient-table gradient))
            (params (canvas-gradient-params gradient)))
        (flet ((color-at (tt)
                 (let ((i (* 4 (max 0 (min 255 (round (* 255 tt)))))))
                   (values (svref table i) (svref table (+ i 1))
                           (svref table (+ i 2)) (svref table (+ i 3))))))
          (ecase (canvas-gradient-kind gradient)
            (:linear
             (destructuring-bind (x0 y0 x1 y1) params
               (let* ((dx (- x1 x0)) (dy (- y1 y0)) (d2 (+ (* dx dx) (* dy dy))))
                 (and (plusp d2)
                      (lambda (px py)
                        (multiple-value-bind (ux uy) (apply-transform inverse (+ px 0.5d0)
                                                                      (+ py 0.5d0))
                          (color-at (/ (+ (* (- ux x0) dx) (* (- uy y0) dy)) d2))))))))
            (:radial
             (destructuring-bind (x0 y0 r0 x1 y1 r1) params
               (let* ((cdx (- x1 x0)) (cdy (- y1 y0)) (dr (- r1 r0))
                      (a (- (+ (* cdx cdx) (* cdy cdy)) (* dr dr))))
                 (and (not (and (= x0 x1) (= y0 y1) (= r0 r1)))
                      (lambda (px py)
                        (multiple-value-bind (ux uy) (apply-transform inverse (+ px 0.5d0)
                                                                      (+ py 0.5d0))
                          (let* ((pdx (- ux x0)) (pdy (- uy y0))
                                 (b (+ (* pdx cdx) (* pdy cdy) (* r0 dr)))
                                 (c (- (+ (* pdx pdx) (* pdy pdy)) (* r0 r0)))
                                 (tt
                                   (if (< (abs a) 1d-9)
                                       (and (/= b 0)
                                            (let ((tt (/ c (* 2 b))))
                                              (and (>= (+ r0 (* tt dr)) 0) tt)))
                                       (let ((disc (- (* b b) (* a c))))
                                         (and (>= disc 0)
                                              (let* ((root (sqrt disc))
                                                     (t1 (/ (+ b root) a))
                                                     (t2 (/ (- b root) a)))
                                                (cond ((>= (+ r0 (* (max t1 t2) dr)) 0)
                                                       (max t1 t2))
                                                      ((>= (+ r0 (* (min t1 t2) dr)) 0)
                                                       (min t1 t2))
                                                      (t nil))))))))
                            (if tt
                                (color-at (max 0d0 (min 1d0 tt)))
                                (values 0 0 0 0)))))))))
            (:conic
             (destructuring-bind (angle cx cy) params
               (lambda (px py)
                 (multiple-value-bind (ux uy) (apply-transform inverse (+ px 0.5d0) (+ py 0.5d0))
                   (let ((a (- (atan (- uy cy) (- ux cx)) angle)))
                     (color-at (mod (/ a (* 2 pi)) 1d0)))))))))))))

(defun sample-premultiplied (data w h u v smooth)
  "The color of the premultiplied image DATA (W x H) at U V (pixels;
texel centers at half pixels), clamped to its edges."
  (if (not smooth)
      (let* ((x (max 0 (min (1- w) (floor u)))) (y (max 0 (min (1- h) (floor v))))
             (i (* 4 (+ (* y w) x))))
        (values (aref data i) (aref data (+ i 1)) (aref data (+ i 2)) (aref data (+ i 3))))
      (let* ((fu (- u 0.5d0)) (fv (- v 0.5d0))
             (x0 (floor fu)) (y0 (floor fv))
             (ax (- fu x0)) (ay (- fv y0))
             (xa (max 0 (min (1- w) x0))) (xb (max 0 (min (1- w) (1+ x0))))
             (ya (max 0 (min (1- h) y0))) (yb (max 0 (min (1- h) (1+ y0))))
             (i00 (* 4 (+ (* ya w) xa))) (i10 (* 4 (+ (* ya w) xb)))
             (i01 (* 4 (+ (* yb w) xa))) (i11 (* 4 (+ (* yb w) xb)))
             (w00 (* (- 1 ax) (- 1 ay))) (w10 (* ax (- 1 ay)))
             (w01 (* (- 1 ax) ay)) (w11 (* ax ay)))
        (flet ((channel (k)
                 (min 255 (round (+ (* w00 (aref data (+ i00 k))) (* w10 (aref data (+ i10 k)))
                                    (* w01 (aref data (+ i01 k))) (* w11 (aref data (+ i11 k))))))))
          (values (channel 0) (channel 1) (channel 2) (channel 3))))))

(defun pattern-paint (pattern transform smooth)
  (let ((inverse (invert-transform (multiply-transform transform
                                                       (canvas-pattern-transform pattern))))
        (w (canvas-pattern-width pattern)) (h (canvas-pattern-height pattern))
        (data (canvas-pattern-data pattern))
        (repeat-x (canvas-pattern-repeat-x pattern))
        (repeat-y (canvas-pattern-repeat-y pattern)))
    (and inverse (plusp w) (plusp h)
         (lambda (px py)
           (multiple-value-bind (u v) (apply-transform inverse (+ px 0.5d0) (+ py 0.5d0))
             (if (or (and (not repeat-x) (not (< -1d-9 u w)))
                     (and (not repeat-y) (not (< -1d-9 v h))))
                 (values 0 0 0 0)
                 (sample-premultiplied data w h (if repeat-x (mod u w) u)
                                       (if repeat-y (mod v h) v)
                                       (and smooth (not repeat-x) (not repeat-y)))))))))

(defun style-paint (context style)
  "The paint of STYLE with the current transform, or NIL for nothing."
  (cond ((clairn/css/values::color-p style) (color-paint style 1))
        ((canvas-gradient-p style)
         (let ((stops (canvas-gradient-stops style)))
           (if (and stops (null (cdr stops)) (not (eq (canvas-gradient-kind style) :conic)))
               ;; one stop: its color everywhere
               (let ((stop (first stops)))
                 (color-paint (clairn/css/values::make-color (second stop) (third stop) (fourth stop)
                                                      (fifth stop))
                              1))
               (gradient-paint style (context-transform context)))))
        ((canvas-pattern-p style)
         (pattern-paint style (context-transform context) (image-smoothing context)))
        (t nil)))

;;; ---- drawing a mask

(defun shadow-visible-p (state)
  (and (plusp (clairn/css/values::color-a (state-shadow-color state)))
       (or (plusp (state-shadow-blur state))
           (/= 0 (state-shadow-offset-x state)) (/= 0 (state-shadow-offset-y state)))))

(defun paint-alpha-mask (mask paint)
  "MASK times the alpha of PAINT."
  (let ((data (copy-seq (mask-data mask)))
        (w (mask-width mask)))
    (unless (and (vectorp paint) (= (svref paint 3) 255))
      (dotimes (i (length data))
        (when (plusp (aref data i))
          (let ((a (if (vectorp paint)
                       (svref paint 3)
                       (nth-value 3 (funcall paint (+ (mask-x mask) (mod i w))
                                             (+ (mask-y mask) (floor i w)))))))
            (setf (aref data i) (div255 (* (aref data i) a)))))))
    (make-mask (mask-x mask) (mask-y mask) w (mask-height mask) data)))

(defun draw-mask (context mask paint)
  "Draw PAINT where MASK covers, with the shadow, the clip, the global
alpha and the operation of the state."
  (let* ((state (context-state context))
         (bitmap (context-bitmap context))
         (alpha (floor (+ 1/2 (* 255 (max 0 (min 1 (state-global-alpha state)))))))
         (op (state-composite state)))
    (when (and paint mask (state-filter-steps state))
      ;; the filter: on what is drawn, before the shadow and the compositing
      (multiple-value-setq (mask paint) (filtered-mask mask paint (state-filter-steps state))))
    (when (and paint (or mask (member op *unbounded-operations*)))
      (when (and mask (shadow-visible-p state))
        (let* ((shadow (paint-alpha-mask mask paint))
               (blur (state-shadow-blur state))
               (shadow (if (plusp blur) (blur-mask shadow (/ blur 2d0)) shadow)))
          (setf (mask-x shadow) (+ (mask-x shadow) (round (state-shadow-offset-x state)))
                (mask-y shadow) (+ (mask-y shadow) (round (state-shadow-offset-y state))))
          (composite bitmap shadow (color-paint (state-shadow-color state) 1)
                     (if (member op *unbounded-operations*) :source-over op)
                     alpha (state-clip state))))
      (composite bitmap mask paint op alpha (state-clip state)))))

;;; ---- paths: fill, stroke, clip, hit tests

(defun draw-path-mask (context mask style)
  ;; A clipped-out path needs no paint conversion. Unbounded compositing
  ;; (e.g. copy) can still clear the destination with an empty source.
  (when (or mask (member (composite-operation context) *unbounded-operations*))
    (draw-mask context mask (style-paint context style))))

(defun fill-path (context rule)
  (let ((bitmap (context-bitmap context)))
    (draw-path-mask context
                    (polygon-mask (path-polygons (context-path context)) rule
                                  (bitmap-width bitmap) (bitmap-height bitmap))
                    (fill-style context))))

(defun current-stroke-polygons (context &optional bitmap)
  (let ((state (context-state context)))
    (stroke-polygons (context-path context) (state-transform state) (state-line-width state)
                     (state-line-cap state) (state-line-join state) (state-miter-limit state)
                     (state-dashes state) (state-dash-offset state)
                     (and bitmap (bitmap-width bitmap)) (and bitmap (bitmap-height bitmap)))))

(defun stroke-path (context)
  (let* ((bitmap (context-bitmap context))
         (polygons (current-stroke-polygons context bitmap)))
    (draw-path-mask context
                    (and polygons (polygon-mask polygons :nonzero
                                                (bitmap-width bitmap) (bitmap-height bitmap)))
                    (stroke-style context))))

(defun clip-path (context rule)
  (let* ((bitmap (context-bitmap context))
         (w (bitmap-width bitmap)) (h (bitmap-height bitmap))
         (mask (polygon-mask (path-polygons (context-path context)) rule w h)))
    (setf (state-clip (context-state context))
          (intersect-clip (state-clip (context-state context)) mask))))

(defun point-in-path-p (context x y rule)
  "isPointInPath: X Y in the pixels of the canvas (not transformed)."
  (point-in-polygons-p (path-polygons (context-path context)) rule (+ x 0d0) (+ y 0d0)))

(defun point-in-stroke-p (context x y)
  (point-in-polygons-p (current-stroke-polygons context) :nonzero (+ x 0d0) (+ y 0d0)))

;;; ---- rectangles

(defun rect-polygon (context x y w h)
  (let ((m (context-transform context)) (out (make-array 8)))
    (loop for (px py) in (list (list x y) (list (+ x w) y) (list (+ x w) (+ y h)) (list x (+ y h)))
          for i from 0 by 2
          do (multiple-value-bind (dx dy) (apply-transform m px py)
               (setf (svref out i) dx (svref out (1+ i)) dy)))
    out))

(defun fill-rect (context x y w h)
  (unless (or (zerop w) (zerop h))
    (let* ((bitmap (context-bitmap context))
           (bw (bitmap-width bitmap)) (bh (bitmap-height bitmap))
           (state (context-state context))
           (paint (style-paint context (fill-style context)))
           (rect (rect-polygon context x y w h)))
      ;; A new frame often starts by painting the entire background.
      (if (and (plusp bw) (plusp bh)
               (vectorp paint) (= (svref paint 3) 255)
               (eq (state-composite state) :source-over) (= (state-global-alpha state) 1)
               (not (or (state-clip state) (state-filter-steps state) (shadow-visible-p state)))
               (= (svref rect 0) (svref rect 6) 0) (= (svref rect 1) (svref rect 3) 0)
               (= (svref rect 2) (svref rect 4) bw) (= (svref rect 5) (svref rect 7) bh))
          (fill-bitmap bitmap paint)
          (draw-mask context (polygon-mask (list rect) :nonzero bw bh) paint)))))

(defun stroke-rect (context x y w h)
  (let ((saved (swap-path context nil)))
    (unwind-protect
         (progn
           (if (or (zerop w) (zerop h))
               (progn (move-to context x y) (line-to context (+ x w) (+ y h)))
               (rect context x y w h))
           (stroke-path context))
      (swap-path context saved))))

(defun clear-rect (context x y w h)
  (let* ((bitmap (context-bitmap context))
         (mask (polygon-mask (list (rect-polygon context x y w h)) :nonzero
                             (bitmap-width bitmap) (bitmap-height bitmap))))
    (when mask
      (composite bitmap mask (vector 0 0 0 255) :destination-out 255
                 (state-clip (context-state context))))))

;;; ---- images

(defun draw-image (context data iw ih sx sy sw sh dx dy dw dh)
  "drawImage of the premultiplied image DATA (IW x IH): its part SX SY SW
SH into DX DY DW DH."
  (when (or (zerop sw) (zerop sh) (zerop dw) (zerop dh) (zerop iw) (zerop ih))
    (return-from draw-image nil))
  ;; negative sizes flip the rectangles
  (when (minusp sw) (setf sx (+ sx sw) sw (- sw)))
  (when (minusp sh) (setf sy (+ sy sh) sh (- sh)))
  (when (minusp dw) (setf dx (+ dx dw) dw (- dw)))
  (when (minusp dh) (setf dy (+ dy dh) dh (- dh)))
  ;; the source rectangle is cut to the image, and the destination with it
  (let ((x0 (max sx 0)) (y0 (max sy 0)) (x1 (min (+ sx sw) iw)) (y1 (min (+ sy sh) ih)))
    (when (or (<= x1 x0) (<= y1 y0)) (return-from draw-image nil))
    (let ((kx (/ dw sw)) (ky (/ dh sh)))
      (setf dx (+ dx (* (- x0 sx) kx)) dy (+ dy (* (- y0 sy) ky))
            dw (* (- x1 x0) kx) dh (* (- y1 y0) ky)
            sx x0 sy y0 sw (- x1 x0) sh (- y1 y0))))
  (let* ((bitmap (context-bitmap context))
         (transform (context-transform context))
         ;; image pixels -> canvas pixels
         (m (multiply-transform transform
                                (vector (/ dw sw) 0d0 0d0 (/ dh sh)
                                        (- dx (* sx (/ dw sw))) (- dy (* sy (/ dh sh))))))
         (inverse (invert-transform m))
         (smooth (image-smoothing context))
         (mask (polygon-mask (list (rect-polygon context dx dy dw dh)) :nonzero
                             (bitmap-width bitmap) (bitmap-height bitmap))))
    (when (and inverse mask)
      (let ((x0 sx) (y0 sy) (x1 (+ sx sw)) (y1 (+ sy sh)))
        (draw-mask context mask
                   (lambda (px py)
                     (multiple-value-bind (u v) (apply-transform inverse (+ px 0.5d0) (+ py 0.5d0))
                       ;; (within the source rectangle: its edges are not blurred
                       ;; with the pixels next to it)
                       (sample-premultiplied data iw ih
                                             (max (+ x0 0.5d0) (min (- x1 0.5d0) u))
                                             (max (+ y0 0.5d0) (min (- y1 0.5d0) v))
                                             smooth))))))))

(defun draw-rgba-polygon (bitmap polygons rule color)
  "Fill POLYGONS (pixels) on BITMAP with COLOR (r g b a, a 0..1): for
pictures that Clairn draws itself."
  (let ((mask (polygon-mask polygons rule (bitmap-width bitmap) (bitmap-height bitmap))))
    (when mask
      (composite bitmap mask (color-paint (apply #'clairn/css/values::make-color color) 1)
                 :source-over 255 nil))))

;;; ---- image data

(defun get-image-data (context x y w h)
  (bitmap-rgba (context-bitmap context) x y w h))

(defun put-image-data (context octets w h dx dy &optional (x0 0) (y0 0) (x1 w) (y1 h))
  (put-rgba (context-bitmap context) octets w h dx dy x0 y0 x1 y1))

;;; ---- text

(defun parse-font (string)
  "The font shorthand STRING as a plist (:families :size :weight :italic),
or NIL when it is not one."
  (let* ((values (handler-case (clairn/css:component-values-from-string string) (error () nil)))
         (parsed (and values
                      (not (clairn/css/properties::contains-var-p values))
                      (handler-case (clairn/css/properties::parse-property-value "font" values) (error () nil)))))
    (flet ((value (name)
             (cdr (assoc (clairn/css/properties::find-prop name) parsed))))
      (let ((size (value "font-size"))
            (families (value "font-family"))
            (weight (value "font-weight"))
            (style (value "font-style")))
        (when (and parsed (consp families))
          (let ((px (cond ((keywordp size)
                           (let ((entry (assoc size clairn/css/cascade::*font-size-keywords*)))
                             (cond (entry (* (cdr entry) 16d0))
                                   ((eq size :larger) 12d0)
                                   ((eq size :smaller) 8.333333d0)
                                   (t nil))))
                          ((clairn/css/values::pct-p size) (* (clairn/css/values::pct-value size) 0.1d0))
                          (t (let ((clairn/css/values::*em* 10d0) (clairn/css/values::*rem* 16d0))
                               (let ((v (handler-case (clairn/css:compute-length size) (error () nil))))
                                 (and (realp v) v)))))))
            (when (and px (>= px 0))
              (list :families families :size (coerce px 'double-float)
                    :weight (cond ((realp weight) weight)
                                  ((eq weight :bolder) 700)
                                  ((eq weight :lighter) 100)
                                  (t 400))
                    :italic (and (member style '(:italic :oblique)) t)))))))))

(defun font-serialization (string)
  "STRING as font gives it back: without the line height."
  (let* ((string (collapse-ascii-whitespace (strip-ascii-whitespace string)))
         (slash (position #\/ string)))
    (if slash
        (let* ((after (string-left-trim " " (subseq string (1+ slash))))
               (end (or (position #\Space after) (length after))))
          (concat (string-right-trim " " (subseq string 0 slash)) (subseq after end)))
        string)))

(defun set-context-font (context string)
  (let ((spec (cached-style (context-fonts context) string #'parse-font)))
    (when spec
      (setf (state-font (context-state context)) (font-serialization string)
            (state-font-spec (context-state context)) spec))))

(defun font-spec (context)
  (or (state-font-spec (context-state context))
      (setf (state-font-spec (context-state context)) (parse-font "10px sans-serif"))))

(defun open-spec-font (spec scale)
  (handler-case
   (clairn/platform:open-font (getf spec :families) (* (getf spec :size) scale)
                              (getf spec :weight) (getf spec :italic)) (error () nil)))

(defun text-for-canvas (text)
  "TEXT with its whitespace characters as spaces (Canvas: replace them)."
  (substitute-if #\Space (lambda (c) (member c '(#\Tab #\Newline #\Page #\Return
                                                 #.(code-char 11))))
                 text))

(defun cluster-continues-p (code)
  "True when the character CODE stays with the one before it (a
combining mark, a joiner, a variation selector)."
  (or (<= #x300 code #x36F) (<= #x1AB0 code #x1AFF) (<= #x1DC0 code #x1DFF)
      (<= #x20D0 code #x20FF) (<= #xFE20 code #xFE2F) (<= #xFE00 code #xFE0F)
      (= code #x200C) (= code #x200D) (<= #xDC00 code #xDFFF) (<= #xE0100 code #xE01EF)))

(defun text-clusters (text)
  "The characters of TEXT that letter-spacing goes after: (start . end)s."
  (let ((clusters '()) (start 0))
    (loop for i from 1 below (length text)
          do (let ((code (char-code (char text i))))
               (unless (or (cluster-continues-p code)
                           (= (char-code (char text (1- i))) #x200D))
                 (push (cons start i) clusters)
                 (setf start i))))
    (when (plusp (length text)) (push (cons start (length text)) clusters))
    (nreverse clusters)))

(defun spaced-width (font text letter-spacing word-spacing)
  "The advance of TEXT in FONT with LETTER-SPACING after each character
and WORD-SPACING after each space (px of FONT)."
  (if (and (zerop letter-spacing) (zerop word-spacing))
      (clairn/platform:text-width font text)
      (+ (clairn/platform:text-width font text)
         (loop for (start) in (text-clusters text)
               sum (+ letter-spacing
                      (if (char= (char text start) #\Space) word-spacing 0))))))

(defun text-mask (font text &key (letter-spacing 0) (word-spacing 0) stroke)
  "The coverage of TEXT set in FONT: octets W H and the origin X Y (where
the baseline starts) in them; NIL when the platform cannot draw text.
STROKE: (line-width join miter-limit) to draw the outline of the glyphs
instead; NIL when the platform cannot stroke them."
  (handler-case
   (let* ((width (spaced-width font text letter-spacing word-spacing))
          (ascent (clairn/platform:font-ascent font))
          (descent (clairn/platform:font-descent font))
          (pad (+ (ceiling (* 0.5d0 (clairn/platform:font-size font)))
                  (if stroke
                      (ceiling (* (first stroke) 0.5d0
                                  (if (eq (second stroke) :miter) (min 4 (third stroke)) 1)))
                      0)))
          (w (+ (ceiling (max 0 width)) (* 2 pad)))
          (h (+ (ceiling ascent) (ceiling descent) (* 2 pad)))
          (ox pad) (oy (+ pad (ceiling ascent)))
          (whole (and (zerop letter-spacing) (zerop word-spacing))))
     (when (and (plusp (length text)) (< (* w h) 16000000))
       (let ((canvas (clairn/platform:make-canvas w h))
             (spacing 0d0))
         (clairn/platform:canvas-clear canvas 255 255 255)
         (dolist (cluster (if whole (list (cons 0 (length text))) (text-clusters text)))
           (destructuring-bind (start . end) cluster
             ;; (where the character is without the spacing, kerned)
             (let ((pen (+ ox spacing (if (zerop start)
                                          0d0
                                          (clairn/platform:text-width font text 0 start)))))
               (if stroke
                   (unless (clairn/platform:canvas-stroke-text
                            canvas font (subseq text start end) pen oy
                            (first stroke) (second stroke) (third stroke))
                     (return-from text-mask nil))
                   (clairn/platform:canvas-draw-text canvas font text start end pen oy 0 0 0 1)))
             (incf spacing (+ letter-spacing
                              (if (char= (char text start) #\Space) word-spacing 0)))))
         (let ((coverage (clairn/platform:canvas-coverage canvas)))
           (and coverage (values coverage w h ox oy)))))) (error () nil)))

(defun em-box (font)
  "How far the em box of FONT reaches above and below the baseline."
  (let* ((ascent (clairn/platform:font-ascent font))
         (descent (clairn/platform:font-descent font))
         (size (clairn/platform:font-size font))
         (total (max 1d0 (+ ascent descent))))
    (values (* size (/ ascent total)) (* size (/ descent total)))))

(defun baseline-offset (context font)
  "How far below the given y the alphabetic baseline lies (pixels of FONT)."
  (multiple-value-bind (em-ascent em-descent) (em-box font)
    (ecase (text-baseline context)
      (:alphabetic 0d0)
      (:top em-ascent)
      (:hanging (* 0.8d0 (clairn/platform:font-ascent font)))
      (:middle (/ (- em-ascent em-descent) 2d0))
      ((:bottom :ideographic) (- em-descent)))))

(defun align-offset (context width)
  (let ((rtl (eq (text-direction context) :rtl)))
    (ecase (text-align context)
      (:left 0d0)
      (:right (- width))
      (:center (- (/ width 2d0)))
      (:start (if rtl (- width) 0d0))
      (:end (if rtl 0d0 (- width))))))

(defun dilate-mask (data w h radius erode)
  "DATA (W x H coverage) grown (or, ERODE, shrunk) by RADIUS pixels."
  (let ((out (make-octets (length data))))
    (dotimes (y h out)
      (dotimes (x w)
        (let ((best (if erode 255 0)))
          (loop for dy from (- radius) to radius
                do (loop for dx from (- radius) to radius
                         do (when (<= (+ (* dx dx) (* dy dy)) (* radius radius))
                              (let* ((sx (+ x dx)) (sy (+ y dy))
                                     (v (if (and (< -1 sx w) (< -1 sy h))
                                            (aref data (+ (* sy w) sx))
                                            0)))
                                (setf best (if erode (min best v) (max best v)))))))
          (setf (aref out (+ (* y w) x)) best))))))

(defun text-spacing (context font-size)
  "The letter and word spacing of the state for text of FONT-SIZE px."
  (let ((state (context-state context)))
    (values (spacing-px (state-letter-spacing-length state) font-size)
            (spacing-px (state-word-spacing-length state) font-size))))

(defun fill-text-mask (context font text letter word)
  ;; Keep untransformed coverage only. Color, alignment, clipping and the
  ;; destination may all change when the same label moves across the canvas.
  (let* ((cache (context-text-masks context))
         (key (and (<= (length text) 256) (list font text letter word)))
         (hit (and key (gethash key cache))))
    (if hit
        (values-list hit)
        (multiple-value-bind (data w h x y)
            (text-mask font text :letter-spacing letter :word-spacing word)
          (when (and key data (<= (length data) 65536))
            (when (or (>= (hash-table-count cache) 512)
                      (> (+ (context-mask-bytes context) (length data)) 1048576))
              (clrhash cache)
              (setf (context-mask-bytes context) 0))
            (incf (context-mask-bytes context) (length data))
            (setf (gethash key cache) (list data w h x y)))
          (values data w h x y)))))

(defun draw-text (context text x y max-width stroke)
  (let* ((text (text-for-canvas text))
         (spec (font-spec context))
         (transform (context-transform context))
         (scale (max 0.01d0 (transform-scale transform)))
         (font (and spec (open-spec-font spec scale)))
         (base-font (and spec (open-spec-font spec 1))))
    (when (and font base-font (plusp (length text)))
     (multiple-value-bind (letter-spacing word-spacing) (text-spacing context (getf spec :size))
      (multiple-value-bind (data mw mh ox oy)
          (values-list
           (or (and stroke
                    ;; the outline of the glyphs, stroked by the platform
                    (let ((mask (multiple-value-list
                                 (text-mask font text :letter-spacing (* scale letter-spacing)
                                                      :word-spacing (* scale word-spacing)
                                                      :stroke (list (* scale (line-width context))
                                                                    (line-join context)
                                                                    (miter-limit context))))))
                      (and (first mask) mask)))
               (multiple-value-list
              (let ((stroke-width (and stroke (* scale (line-width context)))))
                (multiple-value-bind (data mw mh ox oy)
                    (fill-text-mask context font text (* scale letter-spacing) (* scale word-spacing))
                  (when (and data stroke-width)
                    ;; no outlines: a ring around the glyphs as wide as the line
                    (let* ((out (max 1 (floor (+ (/ stroke-width 2) 1/2))))
                           (in (floor stroke-width 2))
                           (outer (dilate-mask data mw mh out nil))
                           (inner (if (plusp in) (dilate-mask data mw mh in t) data)))
                      (dotimes (i (length data))
                        (setf (aref outer i) (max 0 (- (aref outer i) (aref inner i)))))
                      (setf data outer)))
                  (values data mw mh ox oy))))))
        (when data
          (let* ((width (spaced-width base-font text letter-spacing word-spacing))
                 (squeeze (if (and max-width (> width max-width) (plusp width))
                              (/ max-width width)
                              1d0))
                 (left (+ x (* squeeze (align-offset context width))))
                 (baseline (+ y (baseline-offset context base-font)))
                 ;; mask pixels -> canvas pixels
                 (m (multiply-transform
                     transform
                     (vector (/ squeeze scale) 0d0 0d0 (/ 1 scale)
                             (- left (* ox (/ squeeze scale))) (- baseline (/ oy scale)))))
                 (bitmap (context-bitmap context))
                 (paint (style-paint context (if stroke (stroke-style context)
                                                 (fill-style context)))))
            (if (and (< (abs (- (svref m 0) 1)) 1d-6) (< (abs (- (svref m 3) 1)) 1d-6)
                     (< (abs (svref m 1)) 1d-9) (< (abs (svref m 2)) 1d-9))
                ;; not scaled: the mask as it is, at whole pixels
                (draw-mask context (make-mask (round (svref m 4)) (round (svref m 5)) mw mh data)
                           paint)
                (let* ((inverse (invert-transform m))
                       (quad (transform-polygon m (vector 0 0 mw 0 mw mh 0 mh)))
                       (mask (and inverse (polygon-mask (list quad) :nonzero
                                                        (bitmap-width bitmap)
                                                        (bitmap-height bitmap)))))
                  (when mask
                    (let ((md (mask-data mask)) (w (mask-width mask)))
                      (dotimes (i (length md))
                        (when (plusp (aref md i))
                          (multiple-value-bind (u v)
                              (apply-transform inverse (+ (mask-x mask) (mod i w) 0.5d0)
                                               (+ (mask-y mask) (floor i w) 0.5d0))
                            (let* ((fu (- u 0.5d0)) (fv (- v 0.5d0))
                                   (x0 (floor fu)) (y0 (floor fv))
                                   (ax (- fu x0)) (ay (- fv y0)))
                              (flet ((at (px py)
                                       (if (and (< -1 px mw) (< -1 py mh))
                                           (aref data (+ (* py mw) px))
                                           0)))
                                (let ((c (+ (* (- 1 ax) (- 1 ay) (at x0 y0))
                                            (* ax (- 1 ay) (at (1+ x0) y0))
                                            (* (- 1 ax) ay (at x0 (1+ y0)))
                                            (* ax ay (at (1+ x0) (1+ y0))))))
                                  (setf (aref md i) (div255 (* (aref md i)
                                                               (min 255 (round c)))))))))))
                      (draw-mask context mask paint))))))))))))

(defun fill-text (context text x y &optional max-width)
  (draw-text context text x y max-width nil))

(defun stroke-text (context text x y &optional max-width)
  (draw-text context text x y max-width t))

(defvar *ink-cache* (make-hash-table :test 'equal))

(defun ink-bounds (font text &optional (letter-spacing 0) (word-spacing 0))
  "LEFT RIGHT ASCENT DESCENT of the ink of TEXT in FONT, from the baseline
origin; NIL when the platform cannot tell."
  (let ((key (list (clairn/platform:font-key font) text letter-spacing word-spacing)))
    (multiple-value-bind (cached found) (gethash key *ink-cache*)
      (if found
          (values-list cached)
          (let ((result
                  (multiple-value-bind (data w h ox oy)
                      (text-mask font text :letter-spacing letter-spacing
                                           :word-spacing word-spacing)
                    (when data
                      (let ((min-x nil) (max-x nil) (min-y nil) (max-y nil))
                        (dotimes (y h)
                          (dotimes (x w)
                            (when (> (aref data (+ (* y w) x)) 0)
                              (when (or (null min-x) (< x min-x)) (setf min-x x))
                              (when (or (null max-x) (> x max-x)) (setf max-x x))
                              (when (or (null min-y) (< y min-y)) (setf min-y y))
                              (when (or (null max-y) (> y max-y)) (setf max-y y)))))
                        (and min-x
                             (list (- ox min-x) (- (1+ max-x) ox)
                                   (- oy min-y) (- (1+ max-y) oy))))))))
            (when (> (hash-table-count *ink-cache*) 2000) (clrhash *ink-cache*))
            (setf (gethash key *ink-cache*) result)
            (values-list result))))))

(defun measure-text (context text &key defer-ink)
  "measureText: a plist of the TextMetrics, or NIL when there is no font.
With DEFER-INK, return the actual bounds separately as a thunk, so that
reading just the advance width never has to rasterize the glyphs."
  (let* ((text (text-for-canvas text))
         (spec (font-spec context))
         (font (and spec (open-spec-font spec 1))))
    (when font
     (multiple-value-bind (letter-spacing word-spacing) (text-spacing context (getf spec :size))
      (let* ((width (spaced-width font text letter-spacing word-spacing))
             (ascent (clairn/platform:font-ascent font))
             (descent (clairn/platform:font-descent font))
             (shift (baseline-offset context font))
             (align (align-offset context width)))
        ;; Capture all state at measurement time, including alignment and baseline.
        (flet ((bounds ()
                 (multiple-value-bind (left right top bottom)
                     (if (plusp (length text))
                         (ink-bounds font text letter-spacing word-spacing)
                         (values 0 0 0 0))
                   (list :actual-left (- (or left 0) align)
                         :actual-right (+ (or right width) align)
                         :actual-ascent (- (or top ascent) shift)
                         :actual-descent (+ (or bottom descent) shift)))))
          (multiple-value-bind (em-ascent em-descent) (em-box font)
            (let ((metrics (list :width width
                                 :font-ascent (- ascent shift) :font-descent (+ descent shift)
                                 :em-ascent (- em-ascent shift) :em-descent (+ em-descent shift)
                                 :hanging (- (* 0.8d0 ascent) shift) :alphabetic (- shift)
                                 :ideographic (- (- em-descent) shift))))
              (if defer-ink (values metrics #'bounds) (nconc metrics (bounds)))))))))))
