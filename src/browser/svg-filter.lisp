;;;; SVG filters (<filter> and its primitives), applied by Clairn to a
;;;; picture when the platform's rasterizer does not draw them (SBCL:
;;;; nanosvg ignores them).  A filter works on the pixels of its region in
;;;; premultiplied RGBA floats (0 to 1), in linearRGB unless
;;;; color-interpolation-filters says sRGB.  Supported: feGaussianBlur,
;;;; feOffset, feDropShadow, feFlood, feColorMatrix, feComponentTransfer,
;;;; feComposite, feMerge, feBlend and feMorphology; another primitive
;;;; passes its input on.  The subregions of the primitives are not
;;;; applied.

(in-package :clairn.browser)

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
           (results (make-hash-table :test 'equal))
           (last nil) (last-linear t))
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
                                             (convert (car r) (cdr r) linear)
                                             (if last
                                                 (convert last last-linear linear)
                                                 (source linear))))))))
                     buf))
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
                 (primitive (element linear)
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
                       ;; not supported: the input as it is
                       (t (input in linear))))))
          (clairn.dom:do-children (element filter)
            (when (and (clairn.dom:element-p element)
                       (string-prefix-p "fe" (clairn.dom:element-local-name element)))
              (let* ((linear (svg-filter-linear-p element filter))
                     (result (primitive element linear))
                     (name (clairn.dom:get-attribute element "result")))
                (setf last result last-linear linear)
                (when name (setf (gethash name results) (cons result linear))))))
          (if last
              (svg-fbuf-to-image last image x0 y0 last-linear)
              ;; a filter without primitives: nothing is drawn
              (progn (fill (clairn.platform:image-data image) 0) image)))))))
