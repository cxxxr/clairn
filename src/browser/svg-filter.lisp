;;;; SVG filters (<filter> and its primitives), applied by Clairn to a
;;;; picture when the platform's rasterizer does not draw them (SBCL:
;;;; nanosvg ignores them).  A filter works on the pixels of its region in
;;;; premultiplied RGBA floats (0 to 1), in linearRGB unless
;;;; color-interpolation-filters says sRGB.  Supported: feGaussianBlur,
;;;; feOffset, feDropShadow, feFlood, feColorMatrix, feComponentTransfer,
;;;; feComposite, feMerge, feBlend, feMorphology, feTurbulence,
;;;; feDisplacementMap, feTile, feConvolveMatrix, feDiffuseLighting,
;;;; feSpecularLighting and feImage; another primitive passes its input
;;;; on.  The result of each is clipped to its subregion (x, y, width,
;;;; height).

(defpackage :clairn/browser/svg-filter
  (:use :cl :clairn.util)
  (:import-from :clairn/browser/loader #:draw-svg-image-element #:svg-image-url #:svg-multiply)
  (:import-from :clairn/browser/media #:+svg-identity+ #:svg-apply-filter #:svg-blank-image
                #:svg-bounding-fraction #:svg-file-element #:svg-filter-target #:svg-length
                #:svg-numbers #:svg-property #:svg-resource-markup #:svg-transformed-rect
                #:svg-url-target #:svg-viewport-length)
  (:import-from :clairn/browser/svg-text #:svg-alpha-box #:svg-invert #:svg-opacity #:svg-paint
                #:svg-scan-number)
  (:import-from :clairn/browser/svg-image #:svg-image-href)
  (:import-from :clairn/browser/svg-paint #:svg-gradient-attribute)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/platform))
(in-package :clairn/browser/svg-filter)

(defun svg-filter-target (element)
  "The <filter> element that the filter property of ELEMENT refers to, or
NIL."
  (let* ((value (svg-property element "filter"))
         (target (and value (search "url(" value)
                      (svg-url-target (clairn.dom:node-document element) value))))
    (and target (string= (clairn.dom:element-local-name target) "filter") target)))

;;; ---- buffers: 4 floats a pixel (r g b a, premultiplied)

(defstruct (svg-fbuf (:conc-name svg-fbuf-))
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  data)

(defun svg-new-fbuf (width height)
  (make-svg-fbuf :width width :height height
                 :data (make-array (* 4 width height) :element-type 'single-float
                                                      :initial-element 0f0)))

(defun svg-copy-fbuf (buf)
  (make-svg-fbuf :width (svg-fbuf-width buf) :height (svg-fbuf-height buf)
                 :data (copy-seq (svg-fbuf-data buf))))

(defun svg-srgb-to-linear (c)
  (if (<= c 0.04045f0) (/ c 12.92f0) (expt (/ (+ c 0.055f0) 1.055f0) 2.4f0)))

(defun svg-linear-to-srgb (c)
  (let ((c (max 0f0 (min 1f0 c))))
    (if (<= c 0.0031308f0) (* c 12.92f0) (- (* 1.055f0 (expt c (/ 1 2.4f0))) 0.055f0))))

(defvar *svg-srgb-table* nil)

(defun svg-srgb-table ()
  "The linear values of the 256 sRGB octets."
  (or *svg-srgb-table*
      (setf *svg-srgb-table*
            (let ((table (make-array 256 :element-type 'single-float :initial-element 0f0)))
              (dotimes (i 256 table)
                (setf (aref table i) (svg-srgb-to-linear (/ i 255f0))))))))

(defun svg-image-fbuf (image x0 y0 width height linear)
  "The pixels of IMAGE (#xAARRGGBB, not premultiplied) in the box at
X0,Y0 of WIDTH x HEIGHT, as a buffer (in linearRGB when LINEAR)."
  (let* ((buf (svg-new-fbuf width height))
         (out (svg-fbuf-data buf))
         (data (clairn.platform:image-data image))
         (iw (clairn.platform:image-width image))
         (ih (clairn.platform:image-height image))
         (table (svg-srgb-table)))
    (loop for y from (max 0 (- y0)) below (min height (- ih y0))
          do (loop for x from (max 0 (- x0)) below (min width (- iw x0))
                   do (let* ((p (aref data (+ (* (+ y y0) iw) x x0)))
                             (a (ldb (byte 8 24) p)))
                        (when (plusp a)
                          (let ((alpha (/ a 255f0)) (o (* 4 (+ (* y width) x))))
                            (flet ((channel (position)
                                     (let ((v (ldb (byte 8 position) p)))
                                       (* alpha (if linear (aref table v) (/ v 255f0))))))
                              (setf (aref out o) (channel 16)
                                    (aref out (+ o 1)) (channel 8)
                                    (aref out (+ o 2)) (channel 0)
                                    (aref out (+ o 3)) alpha)))))))
    buf))

(defun svg-fbuf-to-image (buf image x0 y0 linear)
  "Put the pixels of BUF in the box at X0,Y0 of IMAGE (the rest of IMAGE
transparent)."
  (let ((data (clairn.platform:image-data image))
         (iw (clairn.platform:image-width image))
         (ih (clairn.platform:image-height image))
         (width (svg-fbuf-width buf)) (height (svg-fbuf-height buf))
         (in (svg-fbuf-data buf)))
    (fill data 0)
    (loop for y from (max 0 (- y0)) below (min height (- ih y0))
          do (loop for x from (max 0 (- x0)) below (min width (- iw x0))
                   do (let* ((o (* 4 (+ (* y width) x)))
                             (alpha (max 0f0 (min 1f0 (aref in (+ o 3))))))
                        (when (> alpha (/ 0.5f0 255))
                          (flet ((channel (k)
                                   (let ((v (max 0f0 (min 1f0 (/ (aref in (+ o k)) alpha)))))
                                     (round (* 255 (if linear (svg-linear-to-srgb v) v))))))
                            (setf (aref data (+ (* (+ y y0) iw) x x0))
                                  (logior (ash (round (* 255 alpha)) 24)
                                          (ash (channel 0) 16) (ash (channel 1) 8)
                                          (channel 2))))))))
    image))

(defun svg-alpha-box (image)
  "The box (x0 y0 x1 y1) of the pixels of IMAGE that are not transparent,
or NIL."
  (let ((data (clairn.platform:image-data image))
        (w (clairn.platform:image-width image)) (h (clairn.platform:image-height image))
        (x0 nil) (y0 nil) (x1 0) (y1 0))
    (dotimes (y h)
      (dotimes (x w)
        (when (plusp (ldb (byte 8 24) (aref data (+ (* y w) x))))
          (setf x0 (min (or x0 x) x) y0 (or y0 y) x1 (max x1 (1+ x)) y1 (1+ y)))))
    (and x0 (list x0 y0 x1 y1))))

;;; ---- primitives

(defun svg-box-blur (buf radius horizontal)
  "Blur BUF with a box of 2 RADIUS + 1 pixels along one axis."
  (let* ((w (svg-fbuf-width buf)) (h (svg-fbuf-height buf))
         (in (svg-fbuf-data buf))
         (out (make-array (length in) :element-type 'single-float :initial-element 0f0))
         (size (float (1+ (* 2 radius)) 1f0))
         (lines (if horizontal h w))
         (count (if horizontal w h)))
    (dotimes (line lines)
      (flet ((index (i) (* 4 (if horizontal (+ (* line w) i) (+ (* i w) line)))))
        (dotimes (k 4)
          (let ((sum 0f0))
            (loop for i from 0 below (min count radius)
                  do (incf sum (aref in (+ (index i) k))))
            (dotimes (i count)
              (let ((enter (+ i radius)) (leave (- i radius 1)))
                (when (< enter count) (incf sum (aref in (+ (index enter) k))))
                (when (>= leave 0) (decf sum (aref in (+ (index leave) k))))
                (setf (aref out (+ (index i) k)) (/ sum size))))))))
    (make-svg-fbuf :width w :height h :data out)))

(defun svg-gaussian-blur (buf sx sy)
  "BUF blurred with the standard deviations SX and SY (px): three box
blurs on each axis, as the filter spec suggests."
  (flet ((pass (buf s horizontal)
           (if (< s 0.25)
               buf
               (let ((radius (max 1 (round (* s 3 (sqrt (* 2 pi)) 1/4 1/2)))))
                 (dotimes (i 3 buf)
                   (setf buf (svg-box-blur buf radius horizontal)))))))
    (pass (pass buf sx t) sy nil)))

(defun svg-offset-fbuf (buf dx dy)
  (let* ((w (svg-fbuf-width buf)) (h (svg-fbuf-height buf))
         (in (svg-fbuf-data buf))
         (result (svg-new-fbuf w h)) (out (svg-fbuf-data result))
         (dx (round dx)) (dy (round dy)))
    (loop for y from (max 0 dy) below (min h (+ h dy))
          do (loop for x from (max 0 dx) below (min w (+ w dx))
                   do (let ((o (* 4 (+ (* y w) x))) (i (* 4 (+ (* (- y dy) w) (- x dx)))))
                        (dotimes (k 4)
                          (setf (aref out (+ o k)) (aref in (+ i k)))))))
    result))

(defun svg-flood-fbuf (w h color opacity linear)
  (let* ((result (svg-new-fbuf w h)) (out (svg-fbuf-data result))
         (a (* opacity (clairn.css:color-a color))))
    (flet ((channel (v)
             (let ((v (/ v 255f0))) (float (* a (if linear (svg-srgb-to-linear v) v)) 1f0))))
      (let ((r (channel (clairn.css:color-r color))) (g (channel (clairn.css:color-g color)))
            (b (channel (clairn.css:color-b color))))
        (dotimes (i (* w h) result)
          (let ((o (* 4 i)))
            (setf (aref out o) r (aref out (+ o 1)) g (aref out (+ o 2)) b
                  (aref out (+ o 3)) (float a 1f0))))))))

(defun svg-alpha-fbuf (buf)
  "The alpha of BUF, black."
  (let* ((result (svg-copy-fbuf buf)) (out (svg-fbuf-data result)))
    (dotimes (i (* (svg-fbuf-width buf) (svg-fbuf-height buf)) result)
      (let ((o (* 4 i)))
        (setf (aref out o) 0f0 (aref out (+ o 1)) 0f0 (aref out (+ o 2)) 0f0)))))

(defun svg-map-unpremultiplied (buf function)
  "BUF with FUNCTION (of r g b a, giving r g b a, not premultiplied)
applied to each pixel."
  (let* ((result (svg-copy-fbuf buf)) (out (svg-fbuf-data result)))
    (dotimes (i (* (svg-fbuf-width buf) (svg-fbuf-height buf)) result)
      (let* ((o (* 4 i)) (a (aref out (+ o 3))))
        (multiple-value-bind (r g b na)
            (if (> a 1f-6)
                (funcall function (/ (aref out o) a) (/ (aref out (+ o 1)) a)
                         (/ (aref out (+ o 2)) a) a)
                (funcall function 0f0 0f0 0f0 0f0))
          (let ((na (float (max 0 (min 1 na)) 1f0)))
            (setf (aref out o) (float (* na (max 0 (min 1 r))) 1f0)
                  (aref out (+ o 1)) (float (* na (max 0 (min 1 g))) 1f0)
                  (aref out (+ o 2)) (float (* na (max 0 (min 1 b))) 1f0)
                  (aref out (+ o 3)) na)))))))

(defun svg-color-matrix (element)
  "The 20 values of the feColorMatrix ELEMENT, or NIL for the identity."
  (let ((type (or (clairn.dom:get-attribute element "type") "matrix"))
        (values (svg-numbers (or (clairn.dom:get-attribute element "values") ""))))
    (cond
      ((string= type "saturate")
       (let ((s (if values (first values) 1d0)))
         (list (+ 0.213 (* 0.787 s)) (- 0.715 (* 0.715 s)) (- 0.072 (* 0.072 s)) 0 0
               (- 0.213 (* 0.213 s)) (+ 0.715 (* 0.285 s)) (- 0.072 (* 0.072 s)) 0 0
               (- 0.213 (* 0.213 s)) (- 0.715 (* 0.715 s)) (+ 0.072 (* 0.928 s)) 0 0
               0 0 0 1 0)))
      ((string= type "hueRotate")
       (let* ((angle (* (if values (first values) 0d0) (/ pi 180)))
              (c (cos angle)) (s (sin angle)))
         (list (+ 0.213 (* c 0.787) (* s -0.213)) (+ 0.715 (* c -0.715) (* s -0.715))
               (+ 0.072 (* c -0.072) (* s 0.928)) 0 0
               (+ 0.213 (* c -0.213) (* s 0.143)) (+ 0.715 (* c 0.285) (* s 0.140))
               (+ 0.072 (* c -0.072) (* s -0.283)) 0 0
               (+ 0.213 (* c -0.213) (* s -0.787)) (+ 0.715 (* c -0.715) (* s 0.715))
               (+ 0.072 (* c 0.928) (* s 0.072)) 0 0
               0 0 0 1 0)))
      ((string= type "luminanceToAlpha")
       (list 0 0 0 0 0  0 0 0 0 0  0 0 0 0 0  0.2125 0.7154 0.0721 0 0))
      ((= (length values) 20) values)
      (t nil))))

(defun svg-transfer-function (element channel)
  "The function (of a value 0..1) of the feFuncR, G, B or A (CHANNEL) in
the feComponentTransfer ELEMENT; NIL for the identity."
  (let ((func nil))
    (clairn.dom:do-children (child element)
      (when (and (clairn.dom:element-p child)
                 (string= (clairn.dom:element-local-name child) (concat "feFunc" channel)))
        (setf func child)))
    (when func
      (let* ((type (or (clairn.dom:get-attribute func "type") "identity"))
             (table (coerce (svg-numbers (or (clairn.dom:get-attribute func "tableValues") ""))
                            'vector))
             (n (length table)))
        (flet ((number (name default)
                 (let ((v (clairn.dom:get-attribute func name)))
                   (or (and v (svg-scan-number v 0)) default))))
          (cond
            ((and (string= type "table") (plusp n))
             (lambda (c)
               (if (= n 1)
                   (aref table 0)
                   (let* ((k (min (- n 2) (floor (* c (1- n)))))
                          (f (- (* c (1- n)) k)))
                     (+ (aref table k) (* f (- (aref table (1+ k)) (aref table k))))))))
            ((and (string= type "discrete") (plusp n))
             (lambda (c) (aref table (min (1- n) (floor (* c n))))))
            ((string= type "linear")
             (let ((slope (number "slope" 1d0)) (intercept (number "intercept" 0d0)))
               (lambda (c) (+ (* slope c) intercept))))
            ((string= type "gamma")
             (let ((amplitude (number "amplitude" 1d0)) (exponent (number "exponent" 1d0))
                   (offset (number "offset" 0d0)))
               (lambda (c) (+ (* amplitude (expt (max 0 c) exponent)) offset))))
            (t nil)))))))

(defun svg-combine-fbufs (a b function)
  "A new buffer with FUNCTION (of the premultiplied r g b a of a pixel of
A and of B, giving one channel; called with the channel's index) for each
channel."
  (let* ((result (svg-new-fbuf (svg-fbuf-width a) (svg-fbuf-height a)))
         (out (svg-fbuf-data result)) (da (svg-fbuf-data a)) (db (svg-fbuf-data b)))
    (dotimes (i (* (svg-fbuf-width a) (svg-fbuf-height a)) result)
      (let* ((o (* 4 i)) (aa (aref da (+ o 3))) (ba (aref db (+ o 3))))
        (dotimes (k 4)
          (setf (aref out (+ o k))
                (float (max 0 (min 1 (funcall function k (aref da (+ o k)) aa
                                              (aref db (+ o k)) ba)))
                       1f0)))))))

(defun svg-composite-fbufs (a b operator &optional (k1 0) (k2 0) (k3 0) (k4 0))
  "A composited over (or OPERATOR) B."
  (svg-combine-fbufs
   a b
   (cond
     ((string= operator "in") (lambda (k c ca d da) (declare (ignore k ca d)) (* c da)))
     ((string= operator "out") (lambda (k c ca d da) (declare (ignore k ca d)) (* c (- 1 da))))
     ((string= operator "atop")
      (lambda (k c ca d da) (if (= k 3) da (+ (* c da) (* d (- 1 ca))))))
     ((string= operator "xor")
      (lambda (k c ca d da) (declare (ignore k)) (+ (* c (- 1 da)) (* d (- 1 ca)))))
     ((string= operator "arithmetic")
      (lambda (k c ca d da) (declare (ignore k ca da)) (+ (* k1 c d) (* k2 c) (* k3 d) k4)))
     (t (lambda (k c ca d da) (declare (ignore k da)) (+ c (* d (- 1 ca))))))))

(defun svg-blend-fbufs (a b mode)
  "A blended over B with the feBlend MODE."
  (svg-combine-fbufs
   a b
   (lambda (k c ca d da)
     (if (= k 3)
         (+ ca (* da (- 1 ca)))
         (let ((mixed (cond ((string= mode "multiply") (* c d))
                            ((string= mode "screen") (- (+ c d) (* c d)))
                            ((string= mode "darken") (min (* c da) (* d ca)))
                            ((string= mode "lighten") (max (* c da) (* d ca)))
                            (t (* c da)))))
           (+ mixed (* c (- 1 da)) (* d (- 1 ca))))))))

(defun svg-morphology-fbuf (buf rx ry dilate)
  (flet ((pass (buf radius horizontal)
           (if (< radius 1)
               buf
               (let* ((w (svg-fbuf-width buf)) (h (svg-fbuf-height buf))
                      (in (svg-fbuf-data buf)) (result (svg-new-fbuf w h))
                      (out (svg-fbuf-data result)))
                 (dotimes (y h result)
                   (dotimes (x w)
                     (dotimes (k 4)
                       (let ((v (if dilate 0f0 1f0)))
                         (loop for d from (- radius) to radius
                               do (let ((sx (if horizontal (+ x d) x))
                                        (sy (if horizontal y (+ y d))))
                                    (let ((s (if (and (< -1 sx w) (< -1 sy h))
                                                 (aref in (+ (* 4 (+ (* sy w) sx)) k))
                                                 0f0)))
                                      (setf v (if dilate (max v s) (min v s))))))
                         (setf (aref out (+ (* 4 (+ (* y w) x)) k)) v)))))))))
    (pass (pass buf (round rx) t) (round ry) nil)))

;;; ---- feTurbulence (the reference code of the filter spec)

(defstruct (svg-noise (:conc-name svg-noise-))
  (lattice nil)                         ; 514 fixnums
  (gradients nil))                      ; 4 x 514 x 2 doubles

(defun svg-noise-random (seed)
  "The next number of the generator of the spec (16807 mod 2^31 - 1)."
  (let ((result (- (* 16807 (mod seed 127773)) (* 2836 (floor seed 127773)))))
    (if (<= result 0) (+ result 2147483647) result)))

(defun svg-make-noise (seed)
  "The lattice and gradients of feTurbulence for SEED (an integer)."
  (let ((seed (cond ((<= seed 0) (1+ (- (rem seed 2147483646))))
                     ((> seed 2147483646) 2147483646)
                     (t seed)))
         (lattice (make-array 514 :initial-element 0))
         (gradients (make-array (* 4 514 2) :element-type 'double-float
                                            :initial-element 0d0)))
    (dotimes (k 4)
      (dotimes (i 256)
        (setf (aref lattice i) i)
        (dotimes (j 2)
          (setf seed (svg-noise-random seed))
          (setf (aref gradients (+ (* (+ (* k 514) i) 2) j))
                (/ (float (- (mod seed 512) 256) 1d0) 256d0)))
        (let* ((o (* (+ (* k 514) i) 2))
               (s (sqrt (+ (expt (aref gradients o) 2) (expt (aref gradients (1+ o)) 2)))))
          (when (plusp s)
            (setf (aref gradients o) (/ (aref gradients o) s)
                  (aref gradients (1+ o)) (/ (aref gradients (1+ o)) s))))))
    (loop for i from 255 downto 1
          do (setf seed (svg-noise-random seed))
             (let ((j (mod seed 256)))
               (rotatef (aref lattice i) (aref lattice j))))
    (dotimes (i 258)
      (setf (aref lattice (+ 256 i)) (aref lattice i))
      (dotimes (k 4)
        (dotimes (j 2)
          (setf (aref gradients (+ (* (+ (* k 514) 256 i) 2) j))
                (aref gradients (+ (* (+ (* k 514) i) 2) j))))))
    (make-svg-noise :lattice lattice :gradients gradients)))

(defun svg-noise2 (noise channel x y stitch)
  "The noise of CHANNEL at X, Y; STITCH NIL or (width wrap-x height wrap-y)."
  (let* ((lattice (svg-noise-lattice noise))
         (gradients (svg-noise-gradients noise))
         (tx (+ x 4096)) (ty (+ y 4096))
         (bx0 (truncate tx)) (bx1 (1+ bx0))
         (by0 (truncate ty)) (by1 (1+ by0))
         (rx0 (- tx (truncate tx))) (rx1 (- rx0 1))
         (ry0 (- ty (truncate ty))) (ry1 (- ry0 1)))
    (when stitch
      (destructuring-bind (width wrap-x height wrap-y) stitch
        (when (>= bx0 wrap-x) (decf bx0 width))
        (when (>= bx1 wrap-x) (decf bx1 width))
        (when (>= by0 wrap-y) (decf by0 height))
        (when (>= by1 wrap-y) (decf by1 height))))
    (setf bx0 (logand bx0 255) bx1 (logand bx1 255)
          by0 (logand by0 255) by1 (logand by1 255))
    (let* ((i (aref lattice bx0)) (j (aref lattice bx1))
           (b00 (aref lattice (+ i by0))) (b10 (aref lattice (+ j by0)))
           (b01 (aref lattice (+ i by1))) (b11 (aref lattice (+ j by1)))
           (sx (* rx0 rx0 (- 3 (* 2 rx0)))) (sy (* ry0 ry0 (- 3 (* 2 ry0)))))
      (flet ((dot (b rx ry)
               (let ((o (* (+ (* channel 514) b) 2)))
                 (+ (* rx (aref gradients o)) (* ry (aref gradients (1+ o))))))
             (lerp (s a b) (+ a (* s (- b a)))))
        (lerp sy
              (lerp sx (dot b00 rx0 ry0) (dot b10 rx1 ry0))
              (lerp sx (dot b01 rx0 ry1) (dot b11 rx1 ry1)))))))

(defun svg-turbulence (noise channel x y fx fy octaves fractal tile)
  "The turbulence of CHANNEL at the point X, Y (user units); TILE NIL or
the rectangle (x y w h) to stitch."
  (let ((stitch nil))
    (when tile
      (destructuring-bind (tx ty tw th) tile
        (flet ((adjust (f size)
                 (if (or (zerop f) (<= size 0))
                     f
                     (let ((lo (/ (ffloor (* size f)) size))
                           (hi (/ (fceiling (* size f)) size)))
                       (if (and (plusp lo) (< (/ f lo) (/ hi f))) lo hi)))))
          (setf fx (adjust fx tw) fy (adjust fy th))
          (let ((w (floor (+ (* tw fx) 0.5d0))) (h (floor (+ (* th fy) 0.5d0))))
            (setf stitch (list w (truncate (+ (* tx fx) 4096 w))
                               h (truncate (+ (* ty fy) 4096 h))))))))
    (let ((sum 0d0) (vx (* x fx)) (vy (* y fy)) (ratio 1d0))
      (dotimes (octave octaves sum)
        (let ((n (svg-noise2 noise channel vx vy stitch)))
          (incf sum (/ (if fractal n (abs n)) ratio)))
        (setf vx (* vx 2) vy (* vy 2) ratio (* ratio 2))
        (when stitch
          (destructuring-bind (width wrap-x height wrap-y) stitch
            (setf stitch (list (* 2 width) (- (* 2 wrap-x) 4096)
                               (* 2 height) (- (* 2 wrap-y) 4096)))))))))

(defun svg-turbulence-fbuf (w h to-user fx fy octaves seed fractal tile)
  "The feTurbulence image of W x H pixels, TO-USER mapping a pixel's
corner to user units."
  (let* ((noise (svg-make-noise seed))
         (result (svg-new-fbuf w h)) (out (svg-fbuf-data result))
         (octaves (max 0 (min 24 octaves))))
    (destructuring-bind (a b c d e f) to-user
      (dotimes (py h result)
        (dotimes (px w)
          (let ((x (+ (* a px) (* c py) e)) (y (+ (* b px) (* d py) f))
                 (o (* 4 (+ (* py w) px))))
            (flet ((channel (k)
                     (let ((v (svg-turbulence noise k x y fx fy octaves fractal tile)))
                       (max 0d0 (min 1d0 (if fractal (/ (+ v 1) 2) v))))))
              (let ((alpha (channel 3)))
                (setf (aref out o) (float (* alpha (channel 0)) 1f0)
                      (aref out (+ o 1)) (float (* alpha (channel 1)) 1f0)
                      (aref out (+ o 2)) (float (* alpha (channel 2)) 1f0)
                      (aref out (+ o 3)) (float alpha 1f0))))))))))

;;; ---- feDisplacementMap, feTile, feConvolveMatrix

(defun svg-displacement-fbuf (buf map sx sy x-channel y-channel)
  "BUF with each pixel taken from the place moved by SX, SY times the
channels X-CHANNEL and Y-CHANNEL (0 to 3) of MAP (not premultiplied)
minus 0.5."
  (let* ((w (svg-fbuf-width buf)) (h (svg-fbuf-height buf))
         (in (svg-fbuf-data buf)) (m (svg-fbuf-data map))
         (result (svg-new-fbuf w h)) (out (svg-fbuf-data result)))
    (dotimes (y h result)
      (dotimes (x w)
        (let* ((o (* 4 (+ (* y w) x)))
               (alpha (aref m (+ o 3))))
          (flet ((value (k)
                   (cond ((= k 3) alpha)
                         ((> alpha 1f-6) (/ (aref m (+ o k)) alpha))
                         (t 0f0))))
            (let ((fx (floor (+ x (* sx (- (value x-channel) 0.5d0)))))
                  (fy (floor (+ y (* sy (- (value y-channel) 0.5d0))))))
              (when (and (< -1 fx w) (< -1 fy h))
                (let ((i (* 4 (+ (* fy w) fx))))
                  (dotimes (k 4)
                    (setf (aref out (+ o k)) (aref in (+ i k)))))))))))))

(defun svg-tile-fbuf (buf rect)
  "The part RECT (x0 y0 x1 y1, in pixels) of BUF repeated over it."
  (destructuring-bind (x0 y0 x1 y1) rect
    (let* ((w (svg-fbuf-width buf)) (h (svg-fbuf-height buf))
           (tw (- x1 x0)) (th (- y1 y0))
           (in (svg-fbuf-data buf))
           (result (svg-new-fbuf w h)) (out (svg-fbuf-data result)))
      (when (and (plusp tw) (plusp th))
        (dotimes (y h)
          (dotimes (x w)
            (let ((sx (+ x0 (mod (- x x0) tw))) (sy (+ y0 (mod (- y y0) th))))
              (when (and (< -1 sx w) (< -1 sy h))
                (let ((o (* 4 (+ (* y w) x))) (i (* 4 (+ (* sy w) sx))))
                  (dotimes (k 4)
                    (setf (aref out (+ o k)) (aref in (+ i k))))))))))
      result)))

(defun svg-convolve-fbuf (buf order-x order-y kernel divisor bias target-x target-y
                          edge-mode preserve-alpha)
  "BUF convolved with KERNEL (ORDER-X x ORDER-Y numbers, row by row), as
feConvolveMatrix."
  (let* ((w (svg-fbuf-width buf)) (h (svg-fbuf-height buf))
         (source (if preserve-alpha
                     ;; (the colors not premultiplied)
                     (let* ((copy (svg-copy-fbuf buf)) (data (svg-fbuf-data copy)))
                       (dotimes (i (* w h) copy)
                         (let* ((o (* 4 i)) (a (aref data (+ o 3))))
                           (dotimes (k 3)
                             (setf (aref data (+ o k))
                                   (if (> a 1f-6) (/ (aref data (+ o k)) a) 0f0))))))
                     buf))
         (in (svg-fbuf-data source))
         (kernel (coerce kernel 'vector))
         (result (svg-new-fbuf w h)) (out (svg-fbuf-data result)))
    (dotimes (y h result)
      (dotimes (x w)
        (let ((sums (list 0d0 0d0 0d0 0d0)) (o (* 4 (+ (* y w) x))))
          (dotimes (i order-y)
            (dotimes (j order-x)
              (let ((sx (+ x (- target-x) j)) (sy (+ y (- target-y) i))
                    (weight (aref kernel (+ (* (- order-y i 1) order-x) (- order-x j 1)))))
                (cond ((string= edge-mode "wrap") (setf sx (mod sx w) sy (mod sy h)))
                      ((string= edge-mode "none"))
                      (t (setf sx (max 0 (min (1- w) sx)) sy (max 0 (min (1- h) sy)))))
                (when (and (< -1 sx w) (< -1 sy h))
                  (let ((s (* 4 (+ (* sy w) sx))))
                    (loop for cell on sums
                          for k from 0
                          do (incf (car cell) (* weight (aref in (+ s k))))))))))
          (let ((alpha (if preserve-alpha
                           (aref in (+ o 3))
                           (max 0d0 (min 1d0 (+ (/ (fourth sums) divisor) bias))))))
            (dotimes (k 3)
              (let ((v (+ (/ (nth k sums) divisor) (* bias (if preserve-alpha 1 alpha)))))
                (setf (aref out (+ o k))
                      (float (if preserve-alpha
                                 (* alpha (max 0d0 (min 1d0 v)))
                                 (max 0d0 (min alpha v)))
                             1f0))))
            (setf (aref out (+ o 3)) (float alpha 1f0))))))))

;;; ---- feDiffuseLighting and feSpecularLighting

(defun svg-lighting-fbuf (buf surface-scale light color specular constant exponent)
  "The light of the surface whose height is the alpha of BUF times
SURFACE-SCALE.  LIGHT: (:distant x y z) a unit vector, (:point x y z), or
(:spot x y z sx sy sz exponent cos-cone) (pixels; S the unit vector to
where it points).  COLOR: (r g b) 0 to 1.  SPECULAR: feSpecularLighting
(with EXPONENT), else feDiffuseLighting; CONSTANT: ks or kd."
  (let* ((w (svg-fbuf-width buf)) (h (svg-fbuf-height buf))
         (in (svg-fbuf-data buf))
         (result (svg-new-fbuf w h)) (out (svg-fbuf-data result)))
    (flet ((alpha (x y)
             (aref in (+ 3 (* 4 (+ (* (max 0 (min (1- h) y)) w) (max 0 (min (1- w) x))))))))
      (dotimes (y h result)
        (dotimes (x w)
          (let* ((nx (* -1/4 surface-scale
                        (- (+ (alpha (1+ x) (1- y)) (* 2 (alpha (1+ x) y)) (alpha (1+ x) (1+ y)))
                           (+ (alpha (1- x) (1- y)) (* 2 (alpha (1- x) y)) (alpha (1- x) (1+ y))))))
                 (ny (* -1/4 surface-scale
                        (- (+ (alpha (1- x) (1+ y)) (* 2 (alpha x (1+ y))) (alpha (1+ x) (1+ y)))
                           (+ (alpha (1- x) (1- y)) (* 2 (alpha x (1- y))) (alpha (1+ x) (1- y))))))
                 (nl (sqrt (+ (* nx nx) (* ny ny) 1)))
                 (z (* surface-scale (alpha x y)))
                 (lx 0d0) (ly 0d0) (lz 1d0) (factor 1d0))
            (setf nx (/ nx nl) ny (/ ny nl))
            (ecase (first light)
              (:distant (destructuring-bind (dx dy dz) (rest light)
                          (setf lx dx ly dy lz dz)))
              ((:point :spot)
               (destructuring-bind (px py pz &optional sx sy sz spot-exponent cone) (rest light)
                 (let* ((dx (- px x)) (dy (- py y)) (dz (- pz z))
                        (l (sqrt (+ (* dx dx) (* dy dy) (* dz dz)))))
                   (when (plusp l)
                     (setf lx (/ dx l) ly (/ dy l) lz (/ dz l)))
                   (when sx
                     (let ((minus-l-dot-s (- (+ (* lx sx) (* ly sy) (* lz sz)))))
                       (setf factor
                             (if (or (<= minus-l-dot-s 0) (and cone (< minus-l-dot-s cone)))
                                 0d0
                                 (expt minus-l-dot-s spot-exponent)))))))))
            (let* ((nz (/ 1 nl))
                   (intensity
                     (if specular
                         (let* ((hx lx) (hy ly) (hz (+ lz 1))
                                (hl (sqrt (+ (* hx hx) (* hy hy) (* hz hz))))
                                (n-dot-h (if (plusp hl)
                                             (/ (+ (* nx hx) (* ny hy) (* nz hz)) hl)
                                             0d0)))
                           (* constant (expt (max 0d0 n-dot-h) exponent)))
                         (* constant (max 0d0 (+ (* nx lx) (* ny ly) (* nz lz))))))
                   (o (* 4 (+ (* y w) x)))
                   (rgb (mapcar (lambda (c) (max 0d0 (min 1d0 (* intensity factor c)))) color)))
              (setf (aref out o) (float (first rgb) 1f0)
                    (aref out (+ o 1)) (float (second rgb) 1f0)
                    (aref out (+ o 2)) (float (third rgb) 1f0)
                    (aref out (+ o 3)) (float (if specular (reduce #'max rgb) 1d0) 1f0)))))))))

;;; ---- the filter

(defun svg-filter-linear-p (primitive filter)
  "True when PRIMITIVE of FILTER works in linearRGB."
  (let ((v (or (svg-property primitive "color-interpolation-filters")
               (svg-property filter "color-interpolation-filters"))))
    (not (and v (member (ascii-downcase v) '("srgb") :test #'string=)))))

(defun svg-filter-region (filter matrix box)
  "The region (x0 y0 x1 y1) in px of the FILTER of an element whose box in
px is BOX, MATRIX mapping its user space to px."
  (let* ((user (not (equal (svg-gradient-attribute filter "filterUnits") "userSpaceOnUse")))
         (inverse (or (svg-invert matrix) +svg-identity+))
         ;; the element's box in its user space
         (ub (svg-transformed-rect inverse (first box) (second box)
                                   (- (third box) (first box)) (- (fourth box) (second box))))
         (bx (first ub)) (by (second ub))
         (bw (- (third ub) bx)) (bh (- (fourth ub) by)))
    (flet ((n (name default reference origin)
             (let* ((v (svg-gradient-attribute filter name))
                    (number (and v (svg-scan-number v 0))))
               (cond ((null number) default)
                     (user (+ origin (* reference (if (search "%" v) (/ number 100) number))))
                     ((search "%" v) (* number reference 1/100))
                     (t (or (svg-length v 16d0) number))))))
      (let ((x (n "x" (- bx (* 0.1d0 bw)) bw bx))
            (y (n "y" (- by (* 0.1d0 bh)) bh by))
            (w (n "width" (* 1.2d0 bw) bw 0))
            (h (n "height" (* 1.2d0 bh) bh 0)))
        (svg-transformed-rect matrix x y w h)))))

(defun svg-apply-filter (image filter matrix &optional boxes)
  "IMAGE (#xAARRGGBB, not premultiplied) with the <filter> element FILTER
applied to its pixels, MATRIX mapping the user space of the filtered
element to them.  The box of the element is that of the pixels and of
BOXES (x0 y0 x1 y1 in px).  IMAGE is changed."
  (let ((box (reduce (lambda (a b)
                       (if a
                           (list (min (first a) (first b)) (min (second a) (second b))
                                 (max (third a) (third b)) (max (fourth a) (fourth b)))
                           b))
                     boxes :initial-value (svg-alpha-box image))))
    (unless box
      (return-from svg-apply-filter image))
    (let* ((region (svg-filter-region filter matrix box))
           (iw (clairn.platform:image-width image)) (ih (clairn.platform:image-height image))
           (x0 (max 0 (floor (first region)))) (y0 (max 0 (floor (second region))))
           (x1 (min iw (ceiling (third region)))) (y1 (min ih (ceiling (fourth region))))
           (w (- x1 x0)) (h (- y1 y0))
           (sx (sqrt (+ (expt (first matrix) 2) (expt (second matrix) 2))))
           (sy (sqrt (+ (expt (third matrix) 2) (expt (fourth matrix) 2))))
           (bounding (equal (svg-gradient-attribute filter "primitiveUnits")
                            "objectBoundingBox"))
           ;; user units of the box, for primitiveUnits="objectBoundingBox"
           (bw (/ (- (third box) (first box)) (max sx 1d-6)))
           (bh (/ (- (fourth box) (second box)) (max sy 1d-6)))
           (inverse (or (svg-invert matrix) +svg-identity+))
           ;; the element's box in its user space
           (ub (svg-transformed-rect inverse (first box) (second box)
                                     (- (third box) (first box)) (- (fourth box) (second box))))
           (results (make-hash-table :test 'equal)) ; name -> (buf linear rect)
           (last nil) (last-linear t) (last-rect nil)
           (full (list 0 0 w h)))
      (when (or (<= w 0) (<= h 0) (> (* w h) 4000000))
        (return-from svg-apply-filter
          (if (or (<= w 0) (<= h 0)) (progn (fill (clairn.platform:image-data image) 0) image)
              image)))
      (let ((sources (make-hash-table :test 'eq)))
        (labels ((source (linear)
                   (or (gethash linear sources)
                       (setf (gethash linear sources) (svg-image-fbuf image x0 y0 w h linear))))
                 (input (name linear)
                   (let ((buf (cond ((or (null name) (string= name ""))
                                     (if last
                                         (convert last last-linear linear)
                                         (source linear)))
                                    ((string= name "SourceGraphic") (source linear))
                                    ((string= name "SourceAlpha") (svg-alpha-fbuf (source linear)))
                                    (t (let ((r (gethash name results)))
                                         (if r
                                             (convert (first r) (second r) linear)
                                             (if last
                                                 (convert last last-linear linear)
                                                 (source linear))))))))
                     buf))
                 (input-rect (name)
                   ;; the subregion (x0 y0 x1 y1) of the input NAME, in
                   ;; pixels of the buffers
                   (cond ((or (null name) (string= name "")) (or last-rect full))
                         ((member name '("SourceGraphic" "SourceAlpha" "BackgroundImage"
                                         "BackgroundAlpha" "FillPaint" "StrokePaint")
                                  :test #'string=)
                          full)
                         (t (let ((r (gethash name results)))
                              (if r (third r) (or last-rect full))))))
                 (subregion (element)
                   ;; the subregion of the primitive ELEMENT: its x, y,
                   ;; width and height, by default the union of those of
                   ;; its inputs (or the filter region)
                   (let* ((name (clairn.dom:element-local-name element))
                          (default
                            (if (member name '("feFlood" "feImage" "feTurbulence" "feTile")
                                        :test #'string=)
                                full
                                (let ((names (if (string= name "feMerge")
                                                 (let ((ins '()))
                                                   (clairn.dom:do-children (node element)
                                                     (when (clairn.dom:element-p node)
                                                       (push (clairn.dom:get-attribute node "in")
                                                             ins)))
                                                   ins)
                                                 (list* (clairn.dom:get-attribute element "in")
                                                        (let ((in2 (clairn.dom:get-attribute
                                                                    element "in2")))
                                                          (and in2 (list in2)))))))
                                  (reduce (lambda (a b)
                                            (list (min (first a) (first b))
                                                  (min (second a) (second b))
                                                  (max (third a) (third b))
                                                  (max (fourth a) (fourth b))))
                                          (mapcar #'input-rect (or names (list nil))))))))
                     (if (notany (lambda (a) (clairn.dom:get-attribute element a))
                                 '("x" "y" "width" "height"))
                         default
                         ;; in user units, then back to pixels
                         (destructuring-bind (ux0 uy0 ux1 uy1)
                             (svg-transformed-rect inverse (+ x0 (first default))
                                                   (+ y0 (second default))
                                                   (- (third default) (first default))
                                                   (- (fourth default) (second default)))
                           (flet ((value (attribute default origin reference)
                                    (let ((v (clairn.dom:get-attribute element attribute)))
                                      (or (and v
                                               (if bounding
                                                   (let ((n (svg-bounding-fraction v reference)))
                                                     (and n (+ origin n)))
                                                   (svg-viewport-length v reference)))
                                          default))))
                             (let* ((bx (first ub)) (by (second ub))
                                    (bw (- (third ub) bx)) (bh (- (fourth ub) by))
                                    (x (value "x" ux0 (if bounding bx 0) bw))
                                    (y (value "y" uy0 (if bounding by 0) bh))
                                    (rw (value "width" (- ux1 ux0) 0 bw))
                                    (rh (value "height" (- uy1 uy0) 0 bh)))
                               (if (or (<= rw 0) (<= rh 0))
                                   (list 0 0 0 0)
                                   (destructuring-bind (px0 py0 px1 py1)
                                       (svg-transformed-rect matrix x y rw rh)
                                     (list (max 0 (round (- px0 x0))) (max 0 (round (- py0 y0)))
                                           (min w (round (- px1 x0)))
                                           (min h (round (- py1 y0))))))))))))
                 (clip-to (buf rect)
                   ;; BUF transparent out of RECT
                   (destructuring-bind (rx0 ry0 rx1 ry1) rect
                     (unless (and (<= rx0 0) (<= ry0 0) (>= rx1 w) (>= ry1 h))
                       (let ((data (svg-fbuf-data buf)))
                         (dotimes (y h)
                           (dotimes (x w)
                             (unless (and (<= rx0 x) (< x rx1) (<= ry0 y) (< y ry1))
                               (let ((o (* 4 (+ (* y w) x))))
                                 (dotimes (k 4) (setf (aref data (+ o k)) 0f0))))))))
                     buf))
                 (light-color (element linear)
                   (let ((c (or (svg-paint (or (svg-property element "lighting-color") "white")
                                           (or (svg-paint (or (svg-property element "color")
                                                              "black")
                                                          clairn.css:+black+)
                                               clairn.css:+black+))
                                clairn.css:+white+)))
                     (mapcar (lambda (v)
                               (let ((v (/ v 255d0))) (if linear (svg-srgb-to-linear v) v)))
                             (list (clairn.css:color-r c) (clairn.css:color-g c)
                                   (clairn.css:color-b c)))))
                 (light (element)
                   ;; the light source of a lighting primitive, in pixels
                   (let ((source (clairn.dom:find-element
                                  element (lambda (e)
                                            (member (clairn.dom:element-local-name e)
                                                    '("feDistantLight" "fePointLight"
                                                      "feSpotLight")
                                                    :test #'string=))))
                         (scale (sqrt (abs (- (* (first matrix) (fourth matrix))
                                              (* (second matrix) (third matrix)))))))
                     (flet ((n (name default)
                              (or (first (number-list source name nil)) default))
                            (point (x y)
                              (list (- (+ (* (first matrix) x) (* (third matrix) y) (fifth matrix))
                                       x0)
                                    (- (+ (* (second matrix) x) (* (fourth matrix) y)
                                          (sixth matrix))
                                       y0))))
                       (cond
                         ((null source) (list :distant 0d0 0d0 1d0))
                         ((string= (clairn.dom:element-local-name source) "feDistantLight")
                          (let ((azimuth (* (n "azimuth" 0) (/ pi 180)))
                                (elevation (* (n "elevation" 0) (/ pi 180))))
                            (list :distant (* (cos azimuth) (cos elevation))
                                  (* (sin azimuth) (cos elevation)) (sin elevation))))
                         (t
                          (destructuring-bind (lx ly) (point (n "x" 0) (n "y" 0))
                            (let ((lz (* scale (n "z" 0))))
                              (if (string= (clairn.dom:element-local-name source) "fePointLight")
                                  (list :point lx ly lz)
                                  (destructuring-bind (px py)
                                      (point (n "pointsAtX" 0) (n "pointsAtY" 0))
                                    (let* ((pz (* scale (n "pointsAtZ" 0)))
                                           (sx (- px lx)) (sy (- py ly)) (sz (- pz lz))
                                           (l (sqrt (+ (* sx sx) (* sy sy) (* sz sz))))
                                           (cone (first (number-list source "limitingConeAngle"
                                                                     nil))))
                                      (if (zerop l)
                                          (list :point lx ly lz)
                                          (list :spot lx ly lz (/ sx l) (/ sy l) (/ sz l)
                                                (n "specularExponent" 1)
                                                (and cone (cos (* (abs cone) (/ pi 180))))))))))))))))
                 (fe-image (element rect linear)
                   ;; the picture of the element or the image that the
                   ;; feImage ELEMENT refers to, in its subregion RECT
                   (let* ((href (svg-image-href element))
                          (href (and href (strip-ascii-whitespace href)))
                          (to-buffer (svg-multiply (list 1 0 0 1 (- x0) (- y0)) matrix))
                          (image (svg-blank-image w h))
                          (document (clairn.dom:node-document element)))
                     (cond
                       ((or (null href) (zerop (length href))))
                       ((char= (char href 0) #\#)
                        ;; (moved to the corner of the subregion, as Chrome)
                        (let ((target (clairn.dom:get-element-by-id document (subseq href 1)))
                              (corner (svg-transformed-rect
                                       inverse (+ x0 (first rect)) (+ y0 (second rect)) 0 0)))
                          (setf to-buffer (svg-multiply to-buffer
                                                        (list 1 0 0 1 (first corner)
                                                              (second corner))))
                          (when (and target (eq (clairn.dom:element-namespace target) :svg))
                            (let ((picture
                                    (clairn.platform:decode-svg
                                     (string-to-utf8
                                      (format nil "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"~D\" height=\"~D\"><defs>~A</defs><g transform=\"matrix(~{~,6F~^ ~})\">~A</g></svg>"
                                              w h (svg-resource-markup target)
                                              (mapcar (lambda (v) (coerce v 'double-float))
                                                      to-buffer)
                                              (clairn.dom:outer-html target)))
                                     w h)))
                              (when picture (setf image picture))))))
                       (t
                        ;; as an <image> over the subregion
                        (destructuring-bind (ux0 uy0 ux1 uy1)
                            (svg-transformed-rect inverse (+ x0 (first rect)) (+ y0 (second rect))
                                                  (- (third rect) (first rect))
                                                  (- (fourth rect) (second rect)))
                          (let ((proxy (svg-file-element
                                        (string-to-utf8
                                         (with-output-to-string (out)
                                           (format out "<svg><image x=\"~F\" y=\"~F\" width=\"~F\" height=\"~F\" preserveAspectRatio=\""
                                                   (coerce ux0 'double-float)
                                                   (coerce uy0 'double-float)
                                                   (coerce (- ux1 ux0) 'double-float)
                                                   (coerce (- uy1 uy0) 'double-float))
                                           (clairn.dom:escape-html-text
                                            (or (clairn.dom:get-attribute element
                                                                          "preserveAspectRatio")
                                                "xMidYMid meet")
                                            out t)
                                           (write-string "\" href=\"" out)
                                           (clairn.dom:escape-html-text
                                            (or (svg-image-url element document) "") out t)
                                           (write-string "\"/></svg>" out))))))
                            (let ((proxy-image (and proxy (clairn.dom:find-element
                                                           proxy
                                                           (lambda (e)
                                                             (string= (clairn.dom:element-local-name e)
                                                                      "image"))))))
                              (when proxy-image
                                (draw-svg-image-element image proxy-image to-buffer 1d0
                                                        document)))))))
                     (svg-image-fbuf image 0 0 w h linear)))
                 (convert (buf from to)
                   (if (eq from to)
                       buf
                       (svg-map-unpremultiplied
                        buf (lambda (r g b a)
                              (if to
                                  (values (svg-srgb-to-linear r) (svg-srgb-to-linear g)
                                          (svg-srgb-to-linear b) a)
                                  (values (svg-linear-to-srgb r) (svg-linear-to-srgb g)
                                          (svg-linear-to-srgb b) a))))))
                 (number-list (element name default)
                   (let ((v (svg-numbers (or (clairn.dom:get-attribute element name) ""))))
                     (if v v default)))
                 (lengths (element name default)
                   ;; the pair of lengths NAME in px (x, y)
                   (let* ((v (number-list element name (list default)))
                          (x (first v)) (y (or (second v) x)))
                     (if bounding
                         (list (* x bw sx) (* y bh sy))
                         (list (* x sx) (* y sy)))))
                 (offset (element dx-name dy-name)
                   (let* ((dx (or (first (number-list element dx-name nil)) 0d0))
                          (dy (or (first (number-list element dy-name nil)) 0d0))
                          (dx (if bounding (* dx bw) dx)) (dy (if bounding (* dy bh) dy)))
                     (list (+ (* (first matrix) dx) (* (third matrix) dy))
                           (+ (* (second matrix) dx) (* (fourth matrix) dy)))))
                 (flood (element linear)
                   (svg-flood-fbuf w h
                                   (or (svg-paint (or (svg-property element "flood-color") "black")
                                                  (or (svg-paint (or (svg-property element "color")
                                                                     "black")
                                                                 clairn.css:+black+)
                                                      clairn.css:+black+))
                                       clairn.css:+black+)
                                   (svg-opacity (svg-property element "flood-opacity"))
                                   linear))
                 (primitive (element linear rect)
                   (let ((name (clairn.dom:element-local-name element))
                         (in (clairn.dom:get-attribute element "in")))
                     (cond
                       ((string= name "feGaussianBlur")
                        (destructuring-bind (bx by) (lengths element "stdDeviation" 0d0)
                          (svg-gaussian-blur (input in linear) bx by)))
                       ((string= name "feOffset")
                        (destructuring-bind (dx dy) (offset element "dx" "dy")
                          (svg-offset-fbuf (input in linear) dx dy)))
                       ((string= name "feFlood") (flood element linear))
                       ((string= name "feDropShadow")
                        (let ((source (input in linear)))
                          (destructuring-bind (bx by) (lengths element "stdDeviation" 2d0)
                            (destructuring-bind (dx dy)
                                (let ((o (offset element "dx" "dy")))
                                  (list (if (clairn.dom:get-attribute element "dx")
                                            (first o) (* 2 (first matrix)))
                                        (if (clairn.dom:get-attribute element "dy")
                                            (second o) (* 2 (fourth matrix)))))
                              (let ((shadow (svg-offset-fbuf
                                             (svg-gaussian-blur (svg-alpha-fbuf source) bx by)
                                             dx dy)))
                                (svg-composite-fbufs
                                 source
                                 (svg-composite-fbufs (flood element linear) shadow "in")
                                 "over"))))))
                       ((string= name "feColorMatrix")
                        (let ((m (svg-color-matrix element)) (buf (input in linear)))
                          (if (null m)
                              buf
                              (let ((m (coerce (mapcar (lambda (v) (float v 1f0)) m) 'vector)))
                                (svg-map-unpremultiplied
                                 buf
                                 (lambda (r g b a)
                                   (flet ((row (i)
                                            (+ (* (aref m i) r) (* (aref m (+ i 1)) g)
                                               (* (aref m (+ i 2)) b) (* (aref m (+ i 3)) a)
                                               (aref m (+ i 4)))))
                                     (values (row 0) (row 5) (row 10) (row 15)))))))))
                       ((string= name "feComponentTransfer")
                        (let ((fr (svg-transfer-function element "R"))
                              (fg (svg-transfer-function element "G"))
                              (fb (svg-transfer-function element "B"))
                              (fa (svg-transfer-function element "A")))
                          (svg-map-unpremultiplied
                           (input in linear)
                           (lambda (r g b a)
                             (values (if fr (funcall fr r) r) (if fg (funcall fg g) g)
                                     (if fb (funcall fb b) b) (if fa (funcall fa a) a))))))
                       ((string= name "feComposite")
                        (let ((k (lambda (name)
                                   (float (or (first (number-list element name nil)) 0) 1f0))))
                          (svg-composite-fbufs
                           (input in linear)
                           (input (clairn.dom:get-attribute element "in2") linear)
                           (or (clairn.dom:get-attribute element "operator") "over")
                           (funcall k "k1") (funcall k "k2") (funcall k "k3") (funcall k "k4"))))
                       ((string= name "feBlend")
                        (svg-blend-fbufs (input in linear)
                                         (input (clairn.dom:get-attribute element "in2") linear)
                                         (or (clairn.dom:get-attribute element "mode") "normal")))
                       ((string= name "feMerge")
                        (let ((result (svg-new-fbuf w h)))
                          (clairn.dom:do-children (node element)
                            (when (and (clairn.dom:element-p node)
                                       (string= (clairn.dom:element-local-name node)
                                                "feMergeNode"))
                              (setf result (svg-composite-fbufs
                                            (input (clairn.dom:get-attribute node "in") linear)
                                            result "over"))))
                          result))
                       ((string= name "feMorphology")
                        (destructuring-bind (rx ry) (lengths element "radius" 0d0)
                          (svg-morphology-fbuf
                           (input in linear) rx ry
                           (equal (clairn.dom:get-attribute element "operator") "dilate"))))
                       ((string= name "feTurbulence")
                        (let* ((frequency (number-list element "baseFrequency" '(0)))
                               (fx (float (max 0 (first frequency)) 1d0))
                               (fy (float (max 0 (or (second frequency) (first frequency))) 1d0))
                               (to-user (svg-multiply inverse (list 1 0 0 1 x0 y0)))
                               (tile (and (equal (clairn.dom:get-attribute element "stitchTiles")
                                                 "stitch")
                                          (destructuring-bind (ux0 uy0 ux1 uy1)
                                              (svg-transformed-rect
                                               inverse (+ x0 (first rect)) (+ y0 (second rect))
                                               (- (third rect) (first rect))
                                               (- (fourth rect) (second rect)))
                                            (list ux0 uy0 (- ux1 ux0) (- uy1 uy0))))))
                          (svg-turbulence-fbuf
                           w h (mapcar (lambda (v) (coerce v 'double-float)) to-user) fx fy
                           (round (first (number-list element "numOctaves" '(1))))
                           (round (first (number-list element "seed" '(0))))
                           (equal (clairn.dom:get-attribute element "type") "fractalNoise")
                           tile)))
                       ((string= name "feDisplacementMap")
                        (let ((scale (float (first (number-list element "scale" '(0))) 1d0))
                              (channel (lambda (attribute)
                                         (let ((v (clairn.dom:get-attribute element attribute)))
                                           (or (position v '("R" "G" "B" "A") :test #'equal) 3)))))
                          (when bounding (setf scale (* scale (/ (+ bw bh) 2))))
                          (svg-displacement-fbuf
                           (input in linear)
                           (input (clairn.dom:get-attribute element "in2") linear)
                           (* scale sx) (* scale sy)
                           (funcall channel "xChannelSelector")
                           (funcall channel "yChannelSelector"))))
                       ((string= name "feTile")
                        (svg-tile-fbuf (input in linear) (input-rect in)))
                       ((string= name "feConvolveMatrix")
                        (let* ((order (number-list element "order" '(3)))
                               (ox (round (first order))) (oy (round (or (second order) ox)))
                               (kernel (number-list element "kernelMatrix" nil))
                               (divisor (first (number-list element "divisor" nil)))
                               (tx (first (number-list element "targetX" nil)))
                               (ty (first (number-list element "targetY" nil)))
                               (buf (input in linear)))
                          (if (or (< ox 1) (< oy 1) (/= (length kernel) (* ox oy))
                                  (and tx (not (< -1 tx ox))) (and ty (not (< -1 ty oy))))
                              ;; (in error: transparent)
                              (svg-new-fbuf w h)
                              (svg-convolve-fbuf
                               buf ox oy kernel
                               (let ((d (or divisor (reduce #'+ kernel))))
                                 (if (zerop d) 1d0 (float d 1d0)))
                               (float (first (number-list element "bias" '(0))) 1d0)
                               (if tx (round tx) (floor ox 2)) (if ty (round ty) (floor oy 2))
                               (or (clairn.dom:get-attribute element "edgeMode") "duplicate")
                               (equal (clairn.dom:get-attribute element "preserveAlpha")
                                      "true")))))
                       ((member name '("feDiffuseLighting" "feSpecularLighting")
                                :test #'string=)
                        (let ((specular (string= name "feSpecularLighting")))
                          (svg-lighting-fbuf
                           (input in linear)
                           (float (first (number-list element "surfaceScale" '(1))) 1d0)
                           (light element)
                           (light-color element linear)
                           specular
                           (float (first (number-list element (if specular
                                                                  "specularConstant"
                                                                  "diffuseConstant")
                                                      '(1)))
                                  1d0)
                           (float (max 1 (min 128 (first (number-list element "specularExponent"
                                                                      '(1)))))
                                  1d0))))
                       ((string= name "feImage") (fe-image element rect linear))
                       ;; not supported: the input as it is
                       (t (input in linear))))))
          (clairn.dom:do-children (element filter)
            (when (and (clairn.dom:element-p element)
                       (string-prefix-p "fe" (clairn.dom:element-local-name element)))
              (let* ((linear (svg-filter-linear-p element filter))
                     (rect (subregion element))
                     (result (clip-to (primitive element linear rect) rect))
                     (name (clairn.dom:get-attribute element "result")))
                (setf last result last-linear linear last-rect rect)
                (when name (setf (gethash name results) (list result linear rect))))))
          (if last
              (svg-fbuf-to-image last image x0 y0 last-linear)
              ;; a filter without primitives: nothing is drawn
              (progn (fill (clairn.platform:image-data image) 0) image)))))))
