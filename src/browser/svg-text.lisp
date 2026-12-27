;;;; The <text> of an SVG image, drawn over the picture by Clairn itself
;;;; when the platform's rasterizer does not draw text (SBCL: SDL_image's
;;;; nanosvg draws shapes only).  The text is positioned as SVG 1.1 says:
;;;; the lists of x, y, dx, dy and rotate, text-anchor, textLength (both
;;;; lengthAdjust), the transforms of the ancestors and the viewBox of the
;;;; root; the fill is a color or a gradient.

(defpackage :clairn/browser/svg-text
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:*svg-css-engine* #:add-svg-file-text
                #:draw-svg-text-placement #:svg-multiply)
  (:import-from :clairn/browser/media #:+svg-hidden-elements+ #:+svg-identity+
                #:composite-pixels-clipped #:make-svg-text-style #:svg-apply-filter
                #:svg-attribute-value #:svg-bbox #:svg-element-transform #:svg-file-css-engine
                #:svg-file-element #:svg-filter-target #:svg-length #:svg-numbers #:svg-property
                #:svg-symbol-view-box #:svg-transformed-rect #:svg-viewport-length
                #:svg-viewport-matrix)
  (:import-from :clairn/css)
  (:import-from :clairn/css/animation)
  (:import-from :clairn/dom)
  (:import-from :clairn/platform)
  (:export #:copy-svg-text-style #:svg-apply-text-length #:svg-child-style #:svg-glyph-owner
           #:svg-glyphs-box #:svg-layout-glyphs #:svg-measure-glyphs #:svg-opacity #:svg-paint
           #:svg-scan-number #:svg-text-glyphs #:svg-transform #:svg-ts-matrix #:svg-ts-opacity
           #:svg-ts-viewport #:svg-ts-visible #:svg-view-box-matrix)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; svg-image.lisp, svg-paint.lisp, svg-filter.lisp (which import them from here).
  (:export #:svg-alpha-box #:svg-blend #:svg-css-value #:svg-gradient-color #:svg-invert
           #:svg-paint-gradient))
(in-package :clairn/browser/svg-text)

;;; ---- numbers, lengths and transforms

(defun svg-scan-number (string start)
  "The number written at START of STRING (after separators) and the index
after it; NIL when there is none."
  (declare (string string) (fixnum start))
  (let ((n (length string)) (i start))
    (loop while (and (< i n) (find (char string i) '(#\Space #\Tab #\Newline #\Return #\,)))
          do (incf i))
    (let ((sign 1) (mantissa 0) (scale 0) (digits 0) (exponent 0) (exponent-sign 1))
      (when (and (< i n) (find (char string i) "+-"))
        (when (char= (char string i) #\-) (setf sign -1))
        (incf i))
      (loop while (and (< i n) (digit-char-p (char string i)))
            do (setf mantissa (+ (* mantissa 10) (digit-char-p (char string i))))
               (incf digits) (incf i))
      (when (and (< i n) (char= (char string i) #\.))
        (incf i)
        (loop while (and (< i n) (digit-char-p (char string i)))
              do (setf mantissa (+ (* mantissa 10) (digit-char-p (char string i))))
                 (incf digits) (decf scale) (incf i)))
      (when (zerop digits)
        (return-from svg-scan-number nil))
      (when (and (< (1+ i) n) (char= (ascii-downcase-char (char string i)) #\e)
                 (or (digit-char-p (char string (1+ i)))
                     (and (< (+ i 2) n) (find (char string (1+ i)) "+-")
                          (digit-char-p (char string (+ i 2))))))
        (incf i)
        (when (find (char string i) "+-")
          (when (char= (char string i) #\-) (setf exponent-sign -1))
          (incf i))
        (loop while (and (< i n) (digit-char-p (char string i)))
              do (setf exponent (+ (* exponent 10) (digit-char-p (char string i))))
                 (incf i)))
      (values (* sign (coerce mantissa 'double-float)
                 (expt 10d0 (max -300 (min 300 (+ scale (* exponent-sign exponent))))))
              i))))

(defun svg-numbers (string)
  "The numbers of the list STRING (\"1 2,3\")."
  (let ((out '()) (i 0))
    (loop
      (multiple-value-bind (number end) (svg-scan-number string i)
        (unless number (return (nreverse out)))
        (push number out)
        (setf i end)))))

(defun svg-length (string font-size)
  "The SVG length STRING in user units (the first of a list), or NIL.
FONT-SIZE is for em and ex; percentages are not known here (NIL)."
  (when string
    (multiple-value-bind (number end) (svg-scan-number string 0)
      (when number
        (let* ((rest (string-trim '(#\Space #\Tab #\Newline #\Return)
                                  (subseq string end (or (position #\, string :start end)
                                                         (length string)))))
               (space (position #\Space rest))
               (unit (ascii-downcase (if space (subseq rest 0 space) rest))))
          (cond ((or (string= unit "") (string= unit "px")) number)
                ((string= unit "pt") (* number 4/3))
                ((string= unit "pc") (* number 16))
                ((string= unit "in") (* number 96))
                ((string= unit "cm") (* number (/ 96 2.54d0)))
                ((string= unit "mm") (* number (/ 96 25.4d0)))
                ((string= unit "em") (* number font-size))
                ((string= unit "ex") (* number font-size 1/2))
                ((string= unit "rem") (* number 16))
                (t nil)))))))

(defun svg-multiply (m n)
  "The matrix (a b c d e f) of applying N, then M."
  (destructuring-bind (a1 b1 c1 d1 e1 f1) m
    (destructuring-bind (a2 b2 c2 d2 e2 f2) n
      (list (+ (* a1 a2) (* c1 b2)) (+ (* b1 a2) (* d1 b2))
            (+ (* a1 c2) (* c1 d2)) (+ (* b1 c2) (* d1 d2))
            (+ (* a1 e2) (* c1 f2) e1) (+ (* b1 e2) (* d1 f2) f1)))))

(defparameter +svg-identity+ '(1d0 0d0 0d0 1d0 0d0 0d0))

(defun svg-transform (string)
  "The matrix of the transform attribute STRING (identity when invalid)."
  (let ((matrix +svg-identity+) (i 0) (n (length string)))
    (loop
      (let* ((open (position #\( string :start i))
             (close (and open (position #\) string :start open))))
        (unless close (return matrix))
        (let* ((name (string-trim '(#\Space #\Tab #\Newline #\Return #\,)
                                  (subseq string i open)))
               (args (svg-numbers (subseq string (1+ open) close)))
               (a1 (or (first args) 0d0)) (a2 (second args)) (a3 (third args))
               (step
                 (cond
                   ((string= name "matrix")
                    (and (= (length args) 6) args))
                   ((string= name "translate") (list 1d0 0d0 0d0 1d0 a1 (or a2 0d0)))
                   ((string= name "scale") (list a1 0d0 0d0 (or a2 a1) 0d0 0d0))
                   ((string= name "rotate")
                    (let* ((angle (* a1 (/ pi 180))) (cos (cos angle)) (sin (sin angle))
                           (cx (or a2 0d0)) (cy (or a3 0d0)))
                      (svg-multiply (list 1d0 0d0 0d0 1d0 cx cy)
                                    (svg-multiply (list cos sin (- sin) cos 0d0 0d0)
                                                  (list 1d0 0d0 0d0 1d0 (- cx) (- cy))))))
                   ((string= name "skewX") (list 1d0 0d0 (tan (* a1 (/ pi 180))) 1d0 0d0 0d0))
                   ((string= name "skewY") (list 1d0 (tan (* a1 (/ pi 180))) 0d0 1d0 0d0 0d0))
                   (t nil))))
          (unless step (return +svg-identity+))
          (setf matrix (svg-multiply matrix (mapcar (lambda (x) (coerce x 'double-float)) step))
                i (min n (1+ close))))))))

(defun svg-viewport-matrix (view-box preserve-aspect-ratio width height)
  "The matrix from the user space given by the viewBox attribute VIEW-BOX
to a viewport of WIDTH x HEIGHT px, aligned as the preserveAspectRatio
attribute PRESERVE-ASPECT-RATIO says (NIL for the default xMidYMid meet).
NIL when VIEW-BOX is missing or invalid."
  (let ((view-box (and view-box (svg-numbers view-box))))
    (when (and (= (length view-box) 4) (plusp (third view-box)) (plusp (fourth view-box)))
      (destructuring-bind (x y w h) view-box
        (let* ((par (split-ascii-whitespace (or preserve-aspect-ratio "")))
               (par (if (equal (first par) "defer") (rest par) par))
               (align (or (first par) "xMidYMid"))
               (slice (equal (second par) "slice"))
               (sx (/ width w)) (sy (/ height h)))
          (if (string= align "none")
              (list sx 0d0 0d0 sy (- (* x sx)) (- (* y sy)))
              (let ((s (if slice (max sx sy) (min sx sy)))
                     (fx (cond ((search "xMin" align) 0) ((search "xMax" align) 1) (t 1/2)))
                     (fy (cond ((search "YMin" align) 0) ((search "YMax" align) 1) (t 1/2))))
                (list s 0d0 0d0 s
                      (+ (* fx (- width (* w s))) (- (* x s)))
                      (+ (* fy (- height (* h s))) (- (* y s)))))))))))

(defun svg-view-box-matrix (element width height)
  "The matrix from the user space of the root ELEMENT to its picture of
WIDTH x HEIGHT px (viewBox and preserveAspectRatio, or the width and
height attributes)."
  (or (svg-viewport-matrix (or (clairn/dom:get-attribute element "viewBox")
                               (svg-symbol-view-box element))
                           (clairn/dom:get-attribute element "preserveAspectRatio")
                           width height)
      (let ((w (svg-length (clairn/dom:get-attribute element "width") 16d0))
            (h (svg-length (clairn/dom:get-attribute element "height") 16d0)))
        (list (if (and w (plusp w)) (/ width w) 1d0) 0d0 0d0
              (if (and h (plusp h)) (/ height h) 1d0) 0d0 0d0))))

;;; ---- properties

(defstruct (svg-text-style (:conc-name svg-ts-))
  (families '(:standard))       ; the initial value: the default font
  (size 16d0)
  (weight 400)
  (italic nil)
  (fill clairn/css:+black+)        ; a COLOR, or NIL (none; the fallback of a paint server)
  (fill-server nil)                ; the url(...) of a paint server, or NIL
  (fill-opacity 1d0)
  (stroke nil)                     ; as FILL
  (stroke-server nil)
  (stroke-opacity 1d0)
  (stroke-width 1d0)               ; in user units
  (stroke-first nil)               ; paint-order: the stroke under the fill
  (opacity 1d0)                    ; the product of the ancestors' opacity
  (color clairn/css:+black+)
  (anchor :start)
  (baseline nil)                   ; dominant-baseline: a string (inherited), or NIL
  (alignment nil)                  ; alignment-baseline of the element itself, or NIL
  (visible t)
  (matrix +svg-identity+)
  ;; the size (w h) of the viewport in user units (for percentages)
  (viewport '(300d0 150d0)))

(defun svg-style-declaration (style name)
  "The value of the property NAME in the declarations STYLE (a style
attribute), or NIL."
  (and style (search name style)
       (let ((value nil))
         ;; (the last one wins)
         (dolist (declaration (split-string style #\;) value)
           (let ((colon (position #\: declaration)))
             (when (and colon
                        (string= (ascii-downcase (strip-ascii-whitespace
                                                  (subseq declaration 0 colon)))
                                 name))
               (setf value (strip-ascii-whitespace (subseq declaration (1+ colon))))))))))

(defun svg-declared-property (element name)
  "The value of the property NAME that the style attribute of ELEMENT or
the style sheets (*SVG-CSS-ENGINE*) give it, or NIL."
  (or (svg-style-declaration (clairn/dom:get-attribute element "style") name)
      (svg-css-value element name)))

(defun svg-property (element name)
  "The value of the property NAME of ELEMENT: from its style attribute,
the style sheets (*SVG-CSS-ENGINE*), or its presentation attribute."
  (or (svg-declared-property element name)
      (let ((attribute (clairn/dom:find-attr element name)))
        (and attribute
             ;; (var() in it: the computed value, svg-paint.lisp)
             (strip-ascii-whitespace (svg-attribute-value element attribute))))))

;;; ---- the transform of an element

(defun svg-css-length (value reference)
  "The length VALUE of a parsed CSS value in px (a percentage of
REFERENCE), or NIL."
  (cond ((realp value) (coerce value 'double-float))
        ((clairn/css:pct-p value) (* (clairn/css:pct-value value) reference 1/100))
        ((and (clairn/css:dim-p value) (eq (clairn/css:dim-unit value) :em))
         (* 16d0 (clairn/css:dim-value value)))
        (t nil)))

(defun svg-reference-box (element viewport)
  "The reference box (x y w h) of the transform of ELEMENT: its viewport
(VIEWPORT, w h) or, with transform-box: fill-box, its bounding box."
  (let ((box (ascii-downcase (or (svg-property element "transform-box") ""))))
    (or (and (member box '("fill-box" "stroke-box") :test #'string=)
             (fboundp 'svg-bbox)
             (let ((bbox (handler-case
                             (funcall 'svg-bbox element viewport
                                      (make-svg-text-style :viewport viewport))
                           (error () nil))))
               (and bbox (destructuring-bind (x0 y0 x1 y1) bbox
                           (list x0 y0 (- x1 x0) (- y1 y0))))))
        (list 0d0 0d0 (first viewport) (second viewport)))))

(defun svg-css-transform-matrix (value box)
  "The matrix of the CSS transform VALUE (a string) in the reference BOX
(x y w h); NIL when it is not valid or not known."
  (let ((parsed (cdar (clairn/css:parse-property-value
                       "transform" (clairn/css:component-values-from-string value)))))
    (cond ((eq parsed :none) +svg-identity+)
          ((consp parsed)
           ;; the lengths of translations in px (percentages of the box)
           (let ((list (mapcar
                        (lambda (fn)
                          (if (member (first fn) '(:translate :translatex :translatey))
                              (cons (first fn)
                                    (loop for v in (rest fn)
                                          for i from 0
                                          collect (or (svg-css-length
                                                       v (if (or (eq (first fn) :translatey)
                                                                 (= i 1))
                                                             (fourth box)
                                                             (third box)))
                                                      (return-from svg-css-transform-matrix
                                                        nil))))
                              fn))
                        parsed)))
             (clairn/css/animation::transform-list-matrix list)))
          (t nil))))

(defun svg-element-transform (element &optional (viewport '(300d0 150d0)))
  "The matrix of the transform of ELEMENT, or NIL when it has none: its
CSS transform property (from its style or the style sheets) or else its
transform attribute, about its transform-origin.  VIEWPORT (w h) is the
viewport it is in, for percentages."
  (let* ((css (svg-declared-property element "transform"))
         (box nil)
         (matrix (or (and css
                          (svg-css-transform-matrix
                           css (setf box (svg-reference-box element viewport))))
                     (let ((v (clairn/dom:get-attribute element "transform")))
                       (and v (svg-transform v)))))
         (origin (and matrix (svg-property element "transform-origin"))))
    (if (and origin matrix)
        (let ((position (cdar (clairn/css:parse-property-value
                               "transform-origin"
                               (clairn/css:component-values-from-string origin)))))
          (if (consp position)
              (let* ((box (or box (svg-reference-box element viewport)))
                     (ox (+ (first box) (or (svg-css-length (clairn/css:origin-x position) (third box)) 0d0)))
                     (oy (+ (second box) (or (svg-css-length (clairn/css:origin-y position) (fourth box)) 0d0))))
                (svg-multiply (list 1d0 0d0 0d0 1d0 ox oy)
                              (svg-multiply matrix (list 1d0 0d0 0d0 1d0 (- ox) (- oy)))))
              matrix))
        matrix)))

(defun svg-paint (value current)
  "The color of the paint VALUE (CURRENT for currentColor); NIL for none
and paint servers."
  (let ((values (clairn/css:strip-ws (clairn/css:component-values-from-string value))))
    (when values
      (let ((color (clairn/css:light-color (clairn/css:parse-color (first values)))))
        (cond ((eq color :currentcolor) current)
              ((clairn/css:color-p color) color)
              (t nil))))))

(defun svg-opacity (value)
  (let ((n (and value (svg-scan-number value 0))))
    (cond ((null n) 1d0)
          ((and (plusp (length value)) (char= (char value (1- (length value))) #\%))
           (max 0d0 (min 1d0 (/ n 100))))
          (t (max 0d0 (min 1d0 n))))))

(defun svg-child-style (element parent)
  "The style of ELEMENT, inheriting from the style PARENT."
  (let ((style (copy-svg-text-style parent)))
    (flet ((property (name) (svg-property element name)))
      (let ((v (property "font-family")))
        (when v
          (let ((parsed (clairn/css:parse-property-value
                         "font-family" (clairn/css:component-values-from-string v))))
            (when (and parsed (consp (cdr (first parsed))))
              (setf (svg-ts-families style) (cdr (first parsed)))))))
      (let ((v (property "font-size")))
        (when v
          (let ((size (if (and (plusp (length v)) (char= (char v (1- (length v))) #\%))
                          (let ((n (svg-scan-number v 0)))
                            (and n (* n 1/100 (svg-ts-size parent))))
                          (svg-length v (svg-ts-size parent)))))
            (when (and size (>= size 0))
              (setf (svg-ts-size style) (coerce size 'double-float))))))
      (let ((v (property "font-weight")))
        (when v
          (let ((v (ascii-downcase v)))
            (setf (svg-ts-weight style)
                  (cond ((string= v "bold") 700)
                        ((string= v "normal") 400)
                        ((string= v "bolder") (min 900 (+ (svg-ts-weight parent) 300)))
                        ((string= v "lighter") (max 100 (- (svg-ts-weight parent) 300)))
                        (t (let ((n (svg-scan-number v 0)))
                             (if n (max 1 (min 1000 (round n))) (svg-ts-weight parent)))))))))
      (let ((v (property "font-style")))
        (when v
          (setf (svg-ts-italic style) (and (member (ascii-downcase v) '("italic" "oblique")
                                                   :test #'string=)
                                           t))))
      (let ((v (property "color")))
        (when v
          (let ((c (svg-paint v (svg-ts-color parent))))
            (when c (setf (svg-ts-color style) c)))))
      (let ((v (property "fill")))
        (when v
          (let ((url (search "url(" v)))
            (if url
                ;; a paint server, and the color after it for when it is missing
                (let ((close (position #\) v :start url)))
                  (setf (svg-ts-fill-server style) v
                        (svg-ts-fill style)
                        (and close (svg-paint (subseq v (1+ close)) (svg-ts-color style)))))
                (setf (svg-ts-fill-server style) nil
                      (svg-ts-fill style) (svg-paint v (svg-ts-color style)))))))
      (let ((v (property "fill-opacity")))
        (when v (setf (svg-ts-fill-opacity style) (svg-opacity v))))
      (let ((v (property "stroke")))
        (when v
          (let ((url (search "url(" v)))
            (if url
                (let ((close (position #\) v :start url)))
                  (setf (svg-ts-stroke-server style) v
                        (svg-ts-stroke style)
                        (and close (svg-paint (subseq v (1+ close)) (svg-ts-color style)))))
                (setf (svg-ts-stroke-server style) nil
                      (svg-ts-stroke style) (svg-paint v (svg-ts-color style)))))))
      (let ((v (property "stroke-opacity")))
        (when v (setf (svg-ts-stroke-opacity style) (svg-opacity v))))
      (let ((v (property "stroke-width")))
        (when v
          (let* ((viewport (svg-ts-viewport style))
                 (width (if (and (plusp (length v)) (char= (char v (1- (length v))) #\%))
                            (svg-viewport-length
                             v (/ (sqrt (+ (expt (first viewport) 2) (expt (second viewport) 2)))
                                  (sqrt 2d0)))
                            (svg-length v (svg-ts-size style)))))
            (when (and width (>= width 0))
              (setf (svg-ts-stroke-width style) (coerce width 'double-float))))))
      (let ((v (property "paint-order")))
        (when v
          (let* ((words (split-ascii-whitespace (ascii-downcase v)))
                 (stroke (position "stroke" words :test #'string=))
                 (fill (position "fill" words :test #'string=)))
            ;; (a fill not named comes after the ones named)
            (setf (svg-ts-stroke-first style) (and stroke (or (null fill) (< stroke fill)))))))
      (let ((v (property "opacity")))
        (when v (setf (svg-ts-opacity style) (* (svg-ts-opacity parent) (svg-opacity v)))))
      (let ((v (property "text-anchor")))
        (when v
          (let ((v (ascii-downcase v)))
            (setf (svg-ts-anchor style)
                  (cond ((string= v "middle") :middle)
                        ((string= v "end") :end)
                        (t :start))))))
      (let ((v (property "dominant-baseline")))
        (when v (setf (svg-ts-baseline style) (ascii-downcase v))))
      (let ((v (property "alignment-baseline")))
        (setf (svg-ts-alignment style) (and v (ascii-downcase v))))
      (let ((v (property "visibility")))
        (when v
          (setf (svg-ts-visible style)
                (not (member (ascii-downcase v) '("hidden" "collapse") :test #'string=)))))
      (let ((m (svg-element-transform element (svg-ts-viewport parent))))
        (when m
          (setf (svg-ts-matrix style) (svg-multiply (svg-ts-matrix parent) m)))))
    style))

;;; ---- drawing

(defun svg-matrix-scale (matrix)
  "How much MATRIX scales lengths (the square root of its determinant)."
  (destructuring-bind (a b c d e f) matrix
    (declare (ignore e f))
    (sqrt (abs (- (* a d) (* b c))))))

(defun svg-paint-pixel (data index paint x y coverage)
  "Paint PAINT (a COLOR, or a function of the pixel X,Y giving r g b and
an alpha 0..1) over pixel INDEX of DATA with COVERAGE (0..1)."
  (multiple-value-bind (r g b a)
      (if (functionp paint)
          (funcall paint x y)
          (values (clairn/css:color-r paint) (clairn/css:color-g paint)
                  (clairn/css:color-b paint) (clairn/css:color-a paint)))
    (let ((alpha (round (* 255 (max 0 (min 1 (* a coverage)))))))
      (when (plusp alpha)
        (svg-blend data index alpha r g b)))))

(defun svg-composite-mask (image mask ox oy paint alpha)
  "Paint PAINT (as for SVG-PAINT-PIXEL) with ALPHA (0 to 1) over IMAGE
(#xAARRGGBB pixels, not premultiplied) through the coverage of MASK (white
drawn on black) put at OX,OY."
  (let ((data (clairn/platform:image-data image))
        (iw (clairn/platform:image-width image)) (ih (clairn/platform:image-height image))
        (mw (clairn/platform:canvas-width mask)) (mh (clairn/platform:canvas-height mask))
        (pixels (clairn/platform:canvas-pixels mask)))
    (when (plusp alpha)
      (loop for my from (max 0 (- oy)) below (min mh (- ih oy))
            do (loop for mx from (max 0 (- ox)) below (min mw (- iw ox))
                     do (let ((coverage (logand (aref pixels (+ (* my mw) mx)) 255)))
                          (when (plusp coverage)
                            (svg-paint-pixel data (+ (* (+ oy my) iw) ox mx) paint
                                             (+ ox mx) (+ oy my)
                                             (* alpha (/ coverage 255d0))))))))
    image))

(defun svg-composite-mask-transformed (image mask matrix paint alpha)
  "As SVG-COMPOSITE-MASK, with MASK put where MATRIX maps it (from its
pixels to those of IMAGE), sampled bilinearly."
  (let* ((inverse (svg-invert matrix))
         (data (clairn/platform:image-data image))
         (iw (clairn/platform:image-width image)) (ih (clairn/platform:image-height image))
         (mw (clairn/platform:canvas-width mask)) (mh (clairn/platform:canvas-height mask))
         (pixels (clairn/platform:canvas-pixels mask))
         (box (svg-transformed-rect matrix 0 0 mw mh)))
    (when (and inverse (plusp alpha))
      (destructuring-bind (a b c d e f) inverse
        (flet ((coverage (x y)
                 (if (and (< -1 x mw) (< -1 y mh))
                     (logand (aref pixels (+ (* y mw) x)) 255)
                     0)))
          (loop for py from (max 0 (floor (second box))) below (min ih (ceiling (fourth box)))
                do (loop for px from (max 0 (floor (first box))) below (min iw (ceiling (third box)))
                         do (let* ((cx (+ px 0.5d0)) (cy (+ py 0.5d0))
                                   (u (- (+ (* a cx) (* c cy) e) 0.5d0))
                                   (v (- (+ (* b cx) (* d cy) f) 0.5d0))
                                   (u0 (floor u)) (v0 (floor v))
                                   (fu (- u u0)) (fv (- v v0))
                                   (value (+ (* (- 1 fu) (- 1 fv) (coverage u0 v0))
                                             (* fu (- 1 fv) (coverage (1+ u0) v0))
                                             (* (- 1 fu) fv (coverage u0 (1+ v0)))
                                             (* fu fv (coverage (1+ u0) (1+ v0))))))
                              (when (> value 0.5d0)
                                (svg-paint-pixel data (+ (* py iw) px) paint px py
                                                 (* alpha (/ value 255d0))))))))))
    image))

(defun svg-text-font (style scale)
  (clairn/platform:open-font (svg-ts-families style) (* scale (svg-ts-size style))
                             (svg-ts-weight style) (svg-ts-italic style)))

(defun svg-baseline-shift (style)
  "How far under the y of a character its alphabetic baseline is, in user
units: what the alignment-baseline or the dominant-baseline of STYLE names
is at the y, measured in the font of STYLE (as Chrome)."
  (let ((scale (svg-matrix-scale (svg-ts-matrix style)))
        (name (let ((own (svg-ts-alignment style)))
                (cond ((or (null own) (member own '("auto" "baseline") :test #'string=))
                       (svg-ts-baseline style))
                      ((string= own "before-edge") "text-before-edge")
                      ((string= own "after-edge") "text-after-edge")
                      (t own)))))
    (if (or (null name) (not (plusp scale)) (not (plusp (svg-ts-size style)))
            (member name '("auto" "alphabetic") :test #'string=))
        0d0
        (let* ((font (svg-text-font style scale))
               (ascent (/ (clairn/platform:font-ascent font) scale))
               (descent (/ (clairn/platform:font-descent font) scale)))
          (coerce (cond ((string= name "central") (/ (- ascent descent) 2))
                        ((string= name "middle")
                         (/ (clairn/platform:font-x-height font) scale 2))
                        ((string= name "hanging") (* ascent 8/10))
                        ((string= name "mathematical") (/ ascent 2))
                        ((string= name "text-before-edge") ascent)
                        ((member name '("text-after-edge" "ideographic") :test #'string=)
                         (- descent))
                        (t 0))
                  'double-float)))))

(defun svg-stroke-mask (mask radius)
  "The coverage (in a new canvas of the size of MASK) of a stroke RADIUS
px wide on each side of the outline of the coverage MASK.  The distance
of a pixel to the outline is estimated from the pixels the outline
crosses: a partly covered pixel is |coverage - 1/2| from it, a covered
pixel beside an uncovered one 1/2."
  (let* ((w (clairn/platform:canvas-width mask)) (h (clairn/platform:canvas-height mask))
         (from (clairn/platform:canvas-pixels mask))
         (stroke (clairn/platform:make-canvas w h))
         (to (clairn/platform:canvas-pixels stroke))
         (reach (ceiling (+ radius 1)))
         (edge (make-array (* w h) :initial-element nil))
         (edges '())
         (offsets '()))
    (clairn/platform:canvas-clear stroke 0 0 0)
    (flet ((inside (x y)
             (and (< -1 x w) (< -1 y h)
                  (>= (logand (aref from (+ (* y w) x)) 255) 128))))
      (dotimes (y h)
        (dotimes (x w)
          (let ((c (/ (logand (aref from (+ (* y w) x)) 255) 255d0))
                (in (inside x y)))
            (let ((e (cond ((< 0 c 1) (abs (- c 0.5d0)))
                           ((or (not (eq in (inside (1- x) y))) (not (eq in (inside (1+ x) y)))
                                (not (eq in (inside x (1- y)))) (not (eq in (inside x (1+ y)))))
                            0.5d0))))
              (when e
                (setf (aref edge (+ (* y w) x)) e)
                (push (+ (* y w) x) edges)))))))
    (when edges
      (loop for dy from (- reach) to reach
            do (loop for dx from (- reach) to reach
                     do (let ((d (sqrt (+ (* dx dx) (* dy dy)))))
                          (when (< d (+ radius 1))
                            (push (list dx dy d) offsets)))))
      ;; the nearest outline of each pixel near one, as coverage
      (let ((distance (make-array (* w h) :initial-element nil)))
        (dolist (i edges)
          (let ((ex (mod i w)) (ey (floor i w)) (e (aref edge i)))
            (loop for (dx dy d) in offsets
                  do (let ((x (+ ex dx)) (y (+ ey dy)))
                       (when (and (< -1 x w) (< -1 y h))
                         (let* ((j (+ (* y w) x)) (u (+ d e)) (old (aref distance j)))
                           (when (or (null old) (< u old))
                             (setf (aref distance j) u))))))))
        (dotimes (j (* w h))
          (let ((u (aref distance j)))
            (when u
              (let ((value (round (* 255 (max 0d0 (min 1d0 (- (+ radius 0.5d0) u)))))))
                (when (plusp value) (setf (aref to j) value))))))))
    stroke))

(defun svg-draw-run (image string style x y &key (angle 0d0) (stretch 1d0) (spacing 0d0)
                                                 (paint (svg-ts-fill style))
                                                 (stroke-paint (svg-ts-stroke style)))
  "Draw STRING of STYLE over IMAGE with its origin at the user-space point
X,Y, rotated by ANGLE degrees about it and STRETCH times as wide, adding
SPACING user units after each character.  PAINT (the fill) and
STROKE-PAINT are a COLOR, a function as for SVG-PAINT-PIXEL, or NIL."
  (let* ((matrix (svg-ts-matrix style))
         (scale (svg-matrix-scale matrix))
         (size (* scale (svg-ts-size style)))
         (radius (if stroke-paint (min 64d0 (/ (* scale (svg-ts-stroke-width style)) 2)) 0d0))
         (stroke-paint (and (plusp radius) stroke-paint)))
    (when (and (or paint stroke-paint) (svg-ts-visible style) (> size 0.5d0) (< size 2000)
               (plusp (length string)))
      (let* ((font (svg-text-font style scale))
             (device-spacing (* spacing scale))
             (advance (+ (clairn/platform:text-width font string)
                         (* device-spacing (length string))))
             (ascent (clairn/platform:font-ascent font))
             (descent (clairn/platform:font-descent font))
             (pad (+ 2 (ceiling size 2) (ceiling radius)))
             (opacity (svg-ts-opacity style))
             ;; from the run's own space (device-sized units, origin at the
             ;; pen) to the picture
             (local (svg-multiply
                     matrix
                     (svg-multiply
                      (svg-transform (format nil "translate(~F ~F) rotate(~F) scale(~F 1)"
                                             (coerce x 'double-float)
                                             (coerce y 'double-float)
                                             (coerce angle 'double-float)
                                             (coerce stretch 'double-float)))
                      (list (/ 1 scale) 0d0 0d0 (/ 1 scale) 0d0 0d0))))
             (upright (destructuring-bind (a b c d e f) local
                        (declare (ignore e f))
                        (and (< (abs (- a 1)) 1d-6) (< (abs b) 1d-6) (< (abs c) 1d-6)
                             (< (abs (- d 1)) 1d-6))))
             (dx (fifth local)) (dy (sixth local))
             (ox (if upright (- (floor dx) pad) 0))
             (oy (if upright (- (round (- dy ascent)) pad) 0))
             ;; the pen in the mask
             (pen-x (if upright (- dx ox) pad))
             (baseline (if upright (- dy oy) (+ pad (round ascent))))
             (mask (clairn/platform:make-canvas (+ (ceiling (max 0 advance)) (* 2 pad) 1)
                                                (+ (ceiling (+ ascent descent)) (* 2 pad)))))
        (clairn/platform:canvas-clear mask 0 0 0)
        (if (zerop device-spacing)
            (clairn/platform:canvas-draw-text mask font string 0 (length string)
                                              pen-x baseline 255 255 255)
            (let ((pen pen-x))
              (dotimes (i (length string))
                (clairn/platform:canvas-draw-text mask font string i (1+ i)
                                                  pen baseline 255 255 255)
                (incf pen (+ (clairn/platform:char-width font (char string i))
                             device-spacing)))))
        (flet ((put (mask paint alpha)
                 (if upright
                     (svg-composite-mask image mask ox oy paint alpha)
                     (svg-composite-mask-transformed
                      image mask
                      (svg-multiply local (list 1d0 0d0 0d0 1d0 (- pad) (- baseline)))
                      paint alpha))))
          (let ((stroke (and stroke-paint (svg-stroke-mask mask radius))))
            (when (and stroke (svg-ts-stroke-first style))
              (put stroke stroke-paint (* (svg-ts-stroke-opacity style) opacity)))
            (when paint
              (put mask paint (* (svg-ts-fill-opacity style) opacity)))
            (when (and stroke (not (svg-ts-stroke-first style)))
              (put stroke stroke-paint (* (svg-ts-stroke-opacity style) opacity)))))))))

(defun svg-run-width (string style)
  "The advance of STRING in the user units of STYLE."
  (let* ((scale (svg-matrix-scale (svg-ts-matrix style)))
         (size (* scale (svg-ts-size style))))
    (if (or (<= scale 0) (<= size 0) (zerop (length string)))
        0d0
        (/ (clairn/platform:text-width (svg-text-font style scale) string) scale))))

;;; ---- the characters of a <text> and their positions

(defstruct (svg-glyph (:conc-name svg-glyph-))
  (char #\Space)
  style
  owner                            ; the text or tspan it is in
  ;; from the attributes (NIL: not given for this character)
  x y dx dy rotate
  ;; textLength: space after it, and how much wider it is drawn
  (spacing 0d0) (stretch 1d0)
  ;; the layout: its advance and origin, in user units
  (advance 0d0) (px 0d0) (py 0d0))

(defun svg-length-list (string font-size &optional (reference 0d0))
  "The lengths of the list STRING (\"10 20,30\"), a percentage being of
REFERENCE; NIL when one is invalid."
  (when string
    (let ((items (split-ascii-whitespace (substitute #\Space #\, string))))
      (loop for item in items
            for n = (if (char= (char item (1- (length item))) #\%)
                        (svg-viewport-length item reference)
                        (svg-length item font-size))
            unless n return nil
            collect n))))

(defun svg-text-glyphs (text style)
  "The characters of the <text> element TEXT, a vector of SVG-GLYPH with
the values of the x, y, dx, dy and rotate lists of the elements around
them (the innermost element with a value for the character wins).  Spaces
are collapsed as by white-space: normal."
  (let ((glyphs (make-array 16 :adjustable t :fill-pointer 0))
        (space-before t))
    (labels ((fill-in (start end values getter setter &optional extend)
               ;; VALUES for the characters START..END of an element, the
               ;; last one for the rest when EXTEND (rotate)
               (when values
                 (let ((values (coerce values 'vector)))
                   (loop for i from start below end
                         for k from 0
                         do (let ((glyph (aref glyphs i))
                                  (v (cond ((< k (length values)) (aref values k))
                                           (extend (aref values (1- (length values)))))))
                              (when (and v (null (funcall getter glyph)))
                                (funcall setter v glyph)))))))
             (visit (element style depth)
               (let ((start (fill-pointer glyphs)))
                 (clairn/dom:do-children (child element)
                   (cond
                     ((clairn/dom:text-p child)
                      (loop for ch across (clairn/dom:text-data child)
                            do (if (find ch '(#\Space #\Tab #\Newline #\Return))
                                   (unless space-before
                                     (vector-push-extend
                                      (make-svg-glyph :char #\Space :style style :owner element)
                                      glyphs)
                                     (setf space-before t))
                                   (progn
                                     (vector-push-extend
                                      (make-svg-glyph :char ch :style style :owner element)
                                      glyphs)
                                     (setf space-before nil)))))
                     ((and (clairn/dom:element-p child) (< depth 16)
                           (member (clairn/dom:element-local-name child) '("tspan" "a" "textPath")
                                   :test #'string=)
                           (not (equal (svg-property child "display") "none")))
                      (visit child (svg-child-style child style) (1+ depth)))))
                 ;; (inner elements are done first: their values win)
                 (let ((end (fill-pointer glyphs)) (size (svg-ts-size style))
                       (viewport (svg-ts-viewport style)))
                   (flet ((lengths (name)
                            ;; (x and dx: percentages of the width; y and dy:
                            ;; of the height)
                            (svg-length-list (clairn/dom:get-attribute element name) size
                                             (if (find #\x name)
                                                 (first viewport)
                                                 (second viewport)))))
                     (fill-in start end (lengths "x") #'svg-glyph-x
                              (lambda (v g) (setf (svg-glyph-x g) v)))
                     (fill-in start end (lengths "y") #'svg-glyph-y
                              (lambda (v g) (setf (svg-glyph-y g) v)))
                     (fill-in start end (lengths "dx") #'svg-glyph-dx
                              (lambda (v g) (setf (svg-glyph-dx g) v)))
                     (fill-in start end (lengths "dy") #'svg-glyph-dy
                              (lambda (v g) (setf (svg-glyph-dy g) v)))
                     (fill-in start end (svg-numbers (or (clairn/dom:get-attribute element "rotate")
                                                         ""))
                              #'svg-glyph-rotate (lambda (v g) (setf (svg-glyph-rotate g) v))
                              t))))))
      (visit text style 0))
    ;; the last space of the text is not drawn
    (when (and (plusp (fill-pointer glyphs))
               (char= (svg-glyph-char (aref glyphs (1- (fill-pointer glyphs)))) #\Space))
      (vector-pop glyphs))
    glyphs))

(defun svg-glyph-runs (glyphs)
  "GLYPHS cut into runs (START . END) of the same style set together: a
run ends where a character is positioned by an attribute."
  (let ((runs '()) (start 0) (n (length glyphs)))
    (loop for i from 1 to n
          do (when (or (= i n)
                       (let ((g (aref glyphs i)))
                         (or (not (eq (svg-glyph-style g) (svg-glyph-style (aref glyphs (1- i)))))
                             (svg-glyph-x g) (svg-glyph-y g) (svg-glyph-dx g) (svg-glyph-dy g))))
               (push (cons start i) runs)
               (setf start i)))
    (nreverse runs)))

(defun svg-measure-glyphs (glyphs)
  "Set the advance of each of GLYPHS: its share of the width of its run
(so that a run keeps the width the font gives it, kerning included)."
  (loop for (start . end) in (svg-glyph-runs glyphs)
        do (let* ((style (svg-glyph-style (aref glyphs start)))
                  (string (map 'string #'svg-glyph-char (subseq glyphs start end)))
                  (total (svg-run-width string style))
                  (widths (loop for i from start below end
                                collect (svg-run-width (string (svg-glyph-char (aref glyphs i)))
                                                       style)))
                  (sum (reduce #'+ widths)))
             (loop for i from start below end
                   for w in widths
                   do (setf (svg-glyph-advance (aref glyphs i))
                            (if (plusp sum) (* w (/ total sum)) w))))))

(defun svg-apply-text-length (text glyphs)
  "The textLength of TEXT and its tspans: with lengthAdjust=\"spacing\",
space after each character but the last of the element so that its text
is as long as textLength; with \"spacingAndGlyphs\", the characters drawn
wider or narrower (SVG 2, \"resolve text length\")."
  (let ((owners (remove-duplicates (cons text (map 'list #'svg-glyph-owner glyphs)))))
    (dolist (owner owners)
      (let ((length (svg-length (clairn/dom:get-attribute owner "textLength") 16d0)))
        (when (and length (>= length 0))
          (let* ((mine (remove-if-not
                        (lambda (g)
                          (loop for node = (svg-glyph-owner g) then (clairn/dom:node-parent node)
                                while node
                                thereis (eq node owner)
                                until (eq node text)))
                        glyphs))
                 (natural (reduce #'+ (map 'list #'svg-glyph-advance mine)))
                 (count (length mine)))
            (if (equal (clairn/dom:get-attribute owner "lengthAdjust") "spacingAndGlyphs")
                (when (and (plusp count) (plusp natural))
                  (loop for g across mine
                        do (setf (svg-glyph-stretch g) (/ length natural))))
                (when (> count 1)
                  (let ((delta (/ (- length natural) (1- count))))
                    (loop for g across mine
                          for i from 0
                          do (setf (svg-glyph-spacing g) (if (< i (1- count)) delta 0d0))))))))))))

(defun svg-layout-glyphs (glyphs)
  "Set the origin of each of GLYPHS (SVG 2 text layout: absolute x and y
start text chunks, which are moved by their text-anchor)."
  (let ((x 0d0) (y 0d0) (chunks '()))          ; (start . end), reversed
    (loop for i from 0 below (length glyphs)
          do (let ((g (aref glyphs i)))
               (when (or (zerop i) (svg-glyph-x g) (svg-glyph-y g))
                 (push (cons i i) chunks))
               (when (svg-glyph-x g) (setf x (svg-glyph-x g)))
               (when (svg-glyph-y g) (setf y (svg-glyph-y g)))
               (when (svg-glyph-dx g) (incf x (svg-glyph-dx g)))
               (when (svg-glyph-dy g) (incf y (svg-glyph-dy g)))
               (setf (svg-glyph-px g) x (svg-glyph-py g) y)
               (incf x (+ (* (svg-glyph-advance g) (svg-glyph-stretch g)) (svg-glyph-spacing g)))
               (setf (cdr (first chunks)) (1+ i))))
    (loop for (start . end) in chunks
          do (let* ((first (aref glyphs start)) (last (aref glyphs (1- end)))
                    (low (svg-glyph-px first))
                    (high (+ (svg-glyph-px last)
                             (* (svg-glyph-advance last) (svg-glyph-stretch last))))
                    (shift (case (svg-ts-anchor (svg-glyph-style first))
                             (:middle (/ (- high low) -2))
                             (:end (- low high))
                             (t 0d0))))
               (loop for i from start below end
                     do (incf (svg-glyph-px (aref glyphs i)) shift))))
    ;; (the characters of an element share their style)
    (let ((style nil) (shift 0d0))
      (loop for g across glyphs
            do (unless (eq (svg-glyph-style g) style)
                 (setf style (svg-glyph-style g)
                       shift (svg-baseline-shift style)))
               (incf (svg-glyph-py g) shift)))
    glyphs))

(defun svg-glyphs-box (glyphs)
  "The bounding box (x y w h) of GLYPHS in user units (their advances, and
the ascent and descent of their fonts)."
  (let ((x0 nil) (y0 nil) (x1 nil) (y1 nil))
    (loop for g across glyphs
          do (let* ((style (svg-glyph-style g))
                    (scale (svg-matrix-scale (svg-ts-matrix style))))
               (when (and (plusp scale) (plusp (svg-ts-size style)))
                 (let* ((font (svg-text-font style scale))
                        (ascent (/ (clairn/platform:font-ascent font) scale))
                        (descent (/ (clairn/platform:font-descent font) scale))
                        (left (svg-glyph-px g))
                        (right (+ left (* (svg-glyph-advance g) (svg-glyph-stretch g))))
                        (top (- (svg-glyph-py g) ascent))
                        (bottom (+ (svg-glyph-py g) descent)))
                   (setf x0 (min (or x0 left) left) x1 (max (or x1 right) right)
                         y0 (min (or y0 top) top) y1 (max (or y1 bottom) bottom))))))
    (if x0 (list x0 y0 (- x1 x0) (- y1 y0)) (list 0d0 0d0 0d0 0d0))))

(defun svg-glyph-paint (style box text viewport &optional stroke)
  "The paint of the fill (the stroke when STROKE) of STYLE for the text
TEXT whose box is BOX: its color, a function giving the colors of its
gradient, or NIL for none."
  (let ((server (if stroke (svg-ts-stroke-server style) (svg-ts-fill-server style))))
    (or (and server
             (let ((gradient (svg-paint-gradient text server (svg-ts-color style)
                                                 (first viewport) (second viewport)))
                   (inverse (svg-invert (svg-ts-matrix style))))
               (and gradient inverse
                    (destructuring-bind (a b c d e f) inverse
                      (lambda (x y)
                        (let ((cx (+ x 0.5d0)) (cy (+ y 0.5d0)))
                          (svg-gradient-color gradient (+ (* a cx) (* c cy) e)
                                              (+ (* b cx) (* d cy) f) box)))))))
        (if stroke (svg-ts-stroke style) (svg-ts-fill style)))))

(defvar *svg-text-boxes* :none
  "A list that the boxes (x0 y0 x1 y1, px) of the text drawn are pushed on,
or :NONE.")

(defun svg-draw-text-element (image text style &optional (viewport '(300d0 150d0)))
  "Draw the <text> element TEXT (of STYLE) over IMAGE.  VIEWPORT is the
size (w h) of the viewport in user units (for percentages of gradients)."
  (let ((glyphs (svg-text-glyphs text style)))
    (when (plusp (length glyphs))
      (svg-measure-glyphs glyphs)
      (svg-apply-text-length text glyphs)
      (svg-layout-glyphs glyphs)
      (let ((box (svg-glyphs-box glyphs))
            (paints (make-hash-table :test 'eq)))
        (unless (eq *svg-text-boxes* :none)
          (push (destructuring-bind (x y w h) box
                  (svg-transformed-rect (svg-ts-matrix style) x y w h))
                *svg-text-boxes*))
        (flet ((paint (style &optional stroke)
                 ;; (the paints of each style, fill and stroke, made once)
                 (let ((pair (or (gethash style paints)
                                 (setf (gethash style paints)
                                       (cons (svg-glyph-paint style box text viewport)
                                             (svg-glyph-paint style box text viewport t))))))
                   (if stroke (cdr pair) (car pair)))))
          ;; runs of characters set together, each character on its own when
          ;; it is rotated or spaced
          (loop for (start . end) in (svg-glyph-runs glyphs)
                do (let* ((first (aref glyphs start))
                          (style (svg-glyph-style first)))
                     (if (loop for i from start below end
                               for g = (aref glyphs i)
                               always (and (zerop (or (svg-glyph-rotate g) 0))
                                           (zerop (svg-glyph-spacing g))
                                           (= (svg-glyph-stretch g) (svg-glyph-stretch first))))
                         (svg-draw-run image (map 'string #'svg-glyph-char (subseq glyphs start end))
                                       style (svg-glyph-px first) (svg-glyph-py first)
                                       :stretch (svg-glyph-stretch first) :paint (paint style)
                                       :stroke-paint (paint style t))
                         (loop for i from start below end
                               for g = (aref glyphs i)
                               do (unless (char= (svg-glyph-char g) #\Space)
                                    (svg-draw-run image (string (svg-glyph-char g)) style
                                                  (svg-glyph-px g) (svg-glyph-py g)
                                                  :angle (or (svg-glyph-rotate g) 0d0)
                                                  :stretch (svg-glyph-stretch g)
                                                  :paint (paint style)
                                                  :stroke-paint (paint style t))))))))))))

(defun draw-svg-text (image svg &key (fill clairn/css:+black+) (color clairn/css:+black+)
                                     select)
  "Draw the <text> elements of the <svg> element SVG over IMAGE, its
picture (only those for which the function SELECT is true, when given).
FILL and COLOR are the root's inherited fill and color.  The
text of an element with a filter is drawn on a layer that is filtered
(svg-filter.lisp) when the platform does not apply filters."
  (let* ((view-box (svg-numbers (or (clairn/dom:get-attribute svg "viewBox") "")))
         (viewport (if (= (length view-box) 4)
                       (list (third view-box) (fourth view-box))
                       (list (coerce (clairn/platform:image-width image) 'double-float)
                             (coerce (clairn/platform:image-height image) 'double-float))))
         (root (make-svg-text-style
                :fill fill :color color :viewport viewport
                :matrix (svg-view-box-matrix svg (clairn/platform:image-width image)
                                             (clairn/platform:image-height image)))))
    (progn
    (labels ((walk (image element style depth &optional filtered)
               (let ((name (clairn/dom:element-local-name element))
                     (filter (and (not filtered)
                                  (not (clairn/platform:svg-filter-supported-p))
                                  (svg-filter-target element))))
                 (unless (or (member name +svg-hidden-elements+ :test #'string=)
                             (> depth 64)
                             (equal (svg-property element "display") "none"))
                   (if filter
                       ;; its text on a layer of its own, filtered
                       (let* ((w (clairn/platform:image-width image))
                              (h (clairn/platform:image-height image))
                              (layer (clairn/platform:make-image
                                      :width w :height h
                                      :data (make-array (* w h) :element-type '(unsigned-byte 32)
                                                                :initial-element 0))))
                         (let ((*svg-text-boxes* '()))
                           (walk layer element style depth t)
                           (when (svg-alpha-box layer)
                             (composite-pixels-clipped
                              image
                              (svg-apply-filter layer filter
                                                (svg-ts-matrix (svg-child-style element style))
                                                *svg-text-boxes*)
                              nil))))
                       (let ((style (svg-child-style element style)))
                         (when (and (string= name "svg") (not (eq element svg)))
                           ;; a nested <svg>: its x and y (its viewBox is not applied)
                           (setf (svg-ts-matrix style)
                                 (svg-multiply (svg-ts-matrix style)
                                               (list 1d0 0d0 0d0 1d0
                                                     (or (svg-length (clairn/dom:get-attribute
                                                                      element "x")
                                                                     (svg-ts-size style))
                                                         0d0)
                                                     (or (svg-length (clairn/dom:get-attribute
                                                                      element "y")
                                                                     (svg-ts-size style))
                                                         0d0)))))
                         (if (string= name "text")
                             (when (or (null select) (funcall select element))
                               (svg-draw-text-element image element style viewport))
                             (when (member name '("svg" "g" "a" "switch") :test #'string=)
                               (clairn/dom:do-children (child element)
                                 (when (clairn/dom:element-p child)
                                   (walk image child style (1+ depth))))))))))))
      (walk image svg root 0)))
    image))

(defun draw-svg-text-placement (image text matrix opacity path viewport
                                &key (fill clairn/css:+black+) (color clairn/css:+black+)
                                     (families '(:standard)) (size 16d0))
  "Draw the <text> element TEXT over IMAGE where SVG-MARKUP placed it:
MATRIX maps the user space of its parent to IMAGE's pixels, OPACITY is
that of TEXT and its ancestors, PATH lists the elements it inherits
from, outermost first (the root, whose inherited FILL and COLOR are
given, as are the FAMILIES and the SIZE of its font, through a <use>
or a marker), and VIEWPORT is the size (w h) of its viewport."
  (unless (some (lambda (e) (equal (svg-property e "display") "none")) (cons text path))
    (let* ((view-box (let ((svg (find "svg" (reverse path)
                                      :key #'clairn/dom:element-local-name :test #'string=)))
                       (and svg (svg-numbers (or (clairn/dom:get-attribute svg "viewBox") "")))))
           (viewport (if (= (length view-box) 4)
                         (list (third view-box) (fourth view-box))
                         (mapcar (lambda (v) (coerce v 'double-float)) viewport)))
           (style (make-svg-text-style :fill fill :color color :viewport viewport
                                       :families families :size size)))
      (dolist (e path)
        (setf style (svg-child-style e style)))
      (setf (svg-ts-matrix style) matrix
            (svg-ts-viewport style) viewport)
      (let ((style (svg-child-style text style)))
        (setf (svg-ts-opacity style) opacity)
        (svg-draw-text-element image text style viewport)))))

(defun svg-has-text-p (element)
  (and (clairn/dom:find-element
        element (lambda (e) (string= (clairn/dom:element-local-name e) "text")))
       t))

(defun add-svg-file-text (image octets)
  "IMAGE, decoded from the file OCTETS: when that is an SVG file with
<text> and the platform's rasterizer does not draw text, with its text
drawn over it."
  (when (and image (not (clairn/platform:svg-text-supported-p))
             (svg-octets-with-text-p octets))
    (let ((svg (svg-file-element octets)))
      (when svg
        (let ((*svg-css-engine* (svg-file-css-engine svg)))
          (draw-svg-text image svg)))))
  image)

(defun svg-octets-with-text-p (octets)
  (let ((svg (map '(vector (unsigned-byte 8)) #'char-code "<svg"))
        (text (map '(vector (unsigned-byte 8)) #'char-code "<text")))
    (and (search-octets svg octets :end (min (length octets) 1024))
         (search-octets text octets)
         t)))
