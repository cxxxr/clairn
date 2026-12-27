;;;; What an SVG rasterizer that knows only attributes is not told: the
;;;; properties that style sheets give SVG elements (the <style> of an SVG
;;;; file, the page's sheets for an inline <svg>), and the gradients that
;;;; paint the <text> Clairn draws itself (svg-text.lisp).

(defpackage :clairn/browser/svg-paint
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:*svg-css-engine*)
  (:import-from :clairn/browser/media #:*svg-use-style* #:+svg-identity+ #:svg-attribute-value #:svg-file-css-engine
                #:svg-length #:svg-property #:svg-root-style #:svg-style-attribute-with-css
                #:svg-url-target #:svg-use-target)
  (:import-from :clairn/browser/svg-text #:svg-css-value #:svg-gradient-color #:svg-opacity
                #:svg-paint #:svg-paint-gradient #:svg-scan-number #:svg-transform)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:export #:svg-gradient-attribute))
(in-package :clairn/browser/svg-paint)

;;; ---- properties from style sheets

;;; (*SVG-CSS-ENGINE* is in loader.lisp, which binds it)

(defparameter +svg-css-properties+
  '("fill" "fill-opacity" "fill-rule" "stroke" "stroke-width" "stroke-opacity"
    "stroke-linecap" "stroke-linejoin" "stroke-miterlimit" "stroke-dasharray"
    "stroke-dashoffset" "opacity" "color" "display" "visibility" "stop-color"
    "stop-opacity" "flood-color" "flood-opacity" "font-family" "font-size" "font-weight"
    "font-style" "text-anchor" "dominant-baseline" "alignment-baseline" "filter" "clip-path" "clip-rule" "mask"
    "color-interpolation-filters" "transform" "transform-origin" "transform-box"
    "paint-order" "marker" "marker-start" "marker-mid" "marker-end" "mask-type")
  "The properties of SVG elements that are taken from style sheets.")

(defun svg-css-resolved (engine element name value)
  "VALUE of the property NAME declared for ELEMENT, as a rasterizer reads
it: with var() substituted by the cascade (the computed value), NIL for
the keywords of the cascade (the attribute or the parent's value counts)."
  (let ((lower (ascii-downcase value)))
    (cond ((member lower '("inherit" "initial" "unset" "revert" "revert-layer")
                   :test #'string=)
           nil)
          ((search "var(" lower)
           (handler-case
               (let ((style (clairn/css:element-computed-style engine element)))
                 (and style (clairn/css:property-value-string style name)))
             (error () nil)))
          (t value))))

(defun svg-css-declarations (element)
  "The properties of +SVG-CSS-PROPERTIES+ that the author's rules of
*SVG-CSS-ENGINE* give ELEMENT, as (NAME . VALUE) in increasing precedence.
Kept in the plist of the element with its computed style (a new style is
computed when its rules may have changed).  An element of an SVG file that a
<use> refers to has the style sheets of its file only."
  (let* ((document (and (clairn/dom:element-p element) (clairn/dom:node-document element)))
         (engine (if (and document (getf (clairn/dom:node-plist document) :svg-file))
                     (getf (clairn/dom:node-plist document) :svg-css-engine)
                     *svg-css-engine*)))
    (when (and engine (clairn/dom:element-p element))
      (let ((style (clairn/dom:element-style element))
            (cache (getf (clairn/dom:node-plist element) :svg-css)))
        (if (and style cache (eq (first cache) style) (eq (second cache) engine))
            (cddr cache)
            (let ((declarations
                    (handler-case
                        (loop for (name . value) in (clairn/css:author-declarations
                                                     engine element)
                              for resolved = (and (member name +svg-css-properties+
                                                          :test #'string=)
                                                  (svg-css-resolved engine element
                                                                    name value))
                              when resolved collect (cons name resolved))
                      (error () nil))))
              (when style
                (setf (getf (clairn/dom:node-plist element) :svg-css)
                      (list* style engine declarations)))
              declarations))))))

(defun svg-css-value (element name)
  "The value of the property NAME that the style sheets give ELEMENT, or NIL."
  (let ((pair (find name (svg-css-declarations element) :key #'car :test #'string=
                                                        :from-end t)))
    (and pair (cdr pair))))

(defun svg-attribute-value (element attribute)
  "The value of ATTRIBUTE of ELEMENT for the rasterizer: a presentation
attribute with var() (fill=\"var(--accent)\") as its computed value, which
the cascade substituted (clairn/css presentational hints); else as written.
An element of another SVG file has no style: it inherits the custom
properties of the <use> that shows it."
  (let ((name (clairn/dom:attr-name attribute))
        (value (clairn/dom:attr-value attribute)))
    (or (and (search "var(" value)
             (member name +svg-css-properties+ :test #'string=)
             (let ((style (clairn/dom:element-style element)))
               (if style
                   (handler-case (clairn/css:property-value-string style name)
                     (error () nil))
                   (clairn/css:style-substitute-var-text *svg-use-style* value))))
        value)))

(defun svg-style-attribute-with-css (element)
  "The style attribute of ELEMENT with the properties of the style sheets
written before its own declarations (which win); NIL when neither has
any."
  (let ((declarations (remove-if (lambda (pair) (svg-transform-property-p (car pair)))
                                  (svg-css-declarations element)))
        (own (clairn/dom:get-attribute element "style")))
    ;; (the transform is written as an attribute: svg-markup)
    (when (and own (search "transform" own))
      (setf own (with-output-to-string (out)
                  (dolist (declaration (split-string own #\;))
                    (let ((colon (position #\: declaration)))
                      (unless (and colon
                                   (svg-transform-property-p
                                    (ascii-downcase (strip-ascii-whitespace
                                                     (subseq declaration 0 colon)))))
                        (write-string declaration out)
                        (write-char #\; out)))))))
    (if (null declarations)
        own
        (with-output-to-string (out)
          (dolist (pair declarations)
            (format out "~A:~A;" (car pair) (cdr pair)))
          (when own (write-string own out))))))

(defparameter +svg-root-style-prefixes+
  '("fill" "stroke" "color" "font" "text-" "letter-spacing" "word-spacing" "visibility"
    "paint-order" "marker" "shape-rendering" "dominant-baseline" "alignment-baseline"
    "baseline-shift" "clip-rule" "image-rendering" "direction" "writing-mode"
    "white-space" "vector-effect" "--")
  "The properties of the style of the root <svg> that the rasterizer gets:
those its content inherits.  (The box properties -- position, margin,
opacity, transform, background... -- are the box's, which Clairn paints;
the rasterizer would apply them again, or move the picture out of its
image.)")

(defun svg-root-style (style)
  "STYLE (a style attribute of the root <svg>) with only the declarations
of +SVG-ROOT-STYLE-PREFIXES+, or NIL when none is left."
  (when style
    (let ((kept (with-output-to-string (out)
                  (dolist (declaration (split-string style #\;))
                    (let* ((colon (position #\: declaration))
                           (name (and colon (ascii-downcase
                                             (strip-ascii-whitespace
                                              (subseq declaration 0 colon))))))
                      (when (and name
                                 (some (lambda (prefix) (string-prefix-p prefix name))
                                       +svg-root-style-prefixes+))
                        (write-string declaration out)
                        (write-char #\; out)))))))
      (and (plusp (length kept)) kept))))

(defun svg-transform-property-p (name)
  (member name '("transform" "transform-origin" "transform-box") :test #'string=))

(defun svg-style-elements (element)
  "The <style> elements of the SVG ELEMENT."
  (clairn/dom:find-elements
   element (lambda (e) (string= (clairn/dom:element-local-name e) "style"))))

(defun svg-file-css-engine (element)
  "A style engine with the <style> elements of the SVG file whose root is
ELEMENT as its author sheets, or NIL when it has none."
  (let ((styles (svg-style-elements element)))
    (when styles
      (handler-case
          (clairn/css:make-style-engine
           (clairn/dom:node-document element)
           :author-sheets (mapcar (lambda (style)
                                    (clairn/css:parse-stylesheet
                                     (clairn/dom:text-content style)))
                                  styles))
        (error () nil)))))

;;; ---- gradients (paint servers) for the text Clairn draws

(defstruct (svg-gradient (:conc-name svg-gradient-))
  (kind :linear)                   ; :linear or :radial
  (bounding-box t)                 ; gradientUnits="objectBoundingBox"
  (matrix +svg-identity+)          ; gradientTransform
  (spread :pad)                    ; :pad, :reflect or :repeat
  ;; linear: x1 y1 x2 y2; radial: cx cy r fx fy fr
  (geometry '())
  ;; a vector of (offset r g b a): offsets 0..1, channels 0..255, a 0..1
  (stops #()))

(defun svg-gradient-attribute (element name)
  "The attribute NAME of the gradient ELEMENT, or of the gradients it
refers to with href."
  (loop repeat 8
        while element
        do (let ((v (clairn/dom:get-attribute element name)))
             (when v (return v))
             (setf element (svg-gradient-href element)))))

(defun svg-gradient-href (element)
  (let ((target (svg-use-target element)))
    (and target (member (clairn/dom:element-local-name target)
                        '("linearGradient" "radialGradient") :test #'string=)
         target)))

(defun svg-gradient-element-stops (element color)
  "The stops of the gradient ELEMENT (or of the one it refers to when it
has none), as in the STOPS of SVG-GRADIENT.  COLOR is for currentColor."
  (loop repeat 8
        while element
        do (let ((stops '()) (last 0d0))
             (clairn/dom:do-children (child element)
               (when (and (clairn/dom:element-p child)
                          (string= (clairn/dom:element-local-name child) "stop"))
                 (let* ((v (or (clairn/dom:get-attribute child "offset") "0"))
                        (n (or (svg-scan-number v 0) 0d0))
                        (offset (max last (min 1d0 (max 0d0
                                                        (if (search "%" v) (/ n 100) n)))))
                        (paint (svg-paint (or (svg-property child "stop-color") "black")
                                          color))
                        (opacity (svg-opacity (svg-property child "stop-opacity"))))
                   (setf last offset)
                   (push (if paint
                             (list offset (clairn/css:color-r paint) (clairn/css:color-g paint)
                                   (clairn/css:color-b paint)
                                   (* opacity (clairn/css:color-a paint)))
                             (list offset 0 0 0 0d0))
                         stops))))
             (when stops (return (coerce (nreverse stops) 'vector)))
             (setf element (svg-gradient-href element)))
        finally (return #())))

(defun svg-gradient-number (string default bounding-box reference)
  "The coordinate STRING of a gradient: a fraction of the box for
objectBoundingBox (\"50%\" or 0.5), user units else (a percentage of
REFERENCE)."
  (let ((n (and string (svg-scan-number string 0))))
    (cond ((null n) default)
          ((search "%" string) (if bounding-box (/ n 100) (* n reference 1/100)))
          (bounding-box n)
          (t (or (svg-length string 16d0) n)))))

(defun svg-paint-gradient (element value color viewport-width viewport-height)
  "The SVG-GRADIENT that the paint VALUE (url(#id) of a gradient) of
ELEMENT refers to, or NIL.  COLOR is for currentColor; percentages of
userSpaceOnUse are of the viewport VIEWPORT-WIDTH x VIEWPORT-HEIGHT."
  (let ((target (and value (search "url(" value)
                     (svg-url-target (clairn/dom:node-document element) value))))
    (when (and target (member (clairn/dom:element-local-name target)
                              '("linearGradient" "radialGradient") :test #'string=))
      (let* ((radial (string= (clairn/dom:element-local-name target) "radialGradient"))
             (units (svg-gradient-attribute target "gradientUnits"))
             (box (not (equal units "userSpaceOnUse")))
             (diagonal (/ (sqrt (+ (* viewport-width viewport-width)
                                   (* viewport-height viewport-height)))
                          (sqrt 2d0)))
             (spread (svg-gradient-attribute target "spreadMethod"))
             (transform (svg-gradient-attribute target "gradientTransform")))
        (flet ((n (name default reference)
                 (coerce (svg-gradient-number (svg-gradient-attribute target name) default box
                                              reference)
                         'double-float)))
          (make-svg-gradient
           :kind (if radial :radial :linear)
           :bounding-box box
           :matrix (if transform (svg-transform transform) +svg-identity+)
           :spread (cond ((equal spread "reflect") :reflect)
                         ((equal spread "repeat") :repeat)
                         (t :pad))
           :geometry (if radial
                         (let ((cx (n "cx" (if box 0.5d0 (* viewport-width 1/2))
                                      viewport-width))
                               (cy (n "cy" (if box 0.5d0 (* viewport-height 1/2))
                                      viewport-height))
                               (r (n "r" (if box 0.5d0 (* diagonal 1/2)) diagonal)))
                           (list cx cy r (n "fx" cx viewport-width) (n "fy" cy viewport-height)
                                 (n "fr" 0d0 diagonal)))
                         (list (n "x1" 0d0 viewport-width) (n "y1" 0d0 viewport-height)
                               (n "x2" (if box 1d0 viewport-width) viewport-width)
                               (n "y2" 0d0 viewport-height)))
           :stops (svg-gradient-element-stops target color)))))))

(defun svg-gradient-offset (gradient x y)
  "The offset (not yet spread) of the gradient at the point X,Y of its
own space (after the bounding box and gradientTransform)."
  (if (eq (svg-gradient-kind gradient) :linear)
      (destructuring-bind (x1 y1 x2 y2) (svg-gradient-geometry gradient)
        (let* ((dx (- x2 x1)) (dy (- y2 y1)) (length2 (+ (* dx dx) (* dy dy))))
          (if (zerop length2)
              1d0
              (/ (+ (* (- x x1) dx) (* (- y y1) dy)) length2))))
      (destructuring-bind (cx cy r fx fy fr) (svg-gradient-geometry gradient)
        ;; the largest t with the point on the circle at f + t (c - f) of
        ;; radius fr + t (r - fr), that radius not negative
        (let* ((dx (- cx fx)) (dy (- cy fy)) (dr (- r fr))
               (qx (- x fx)) (qy (- y fy))
               (a (- (+ (* dx dx) (* dy dy)) (* dr dr)))
               (b (+ (* qx dx) (* qy dy) (* fr dr)))
               (c (- (+ (* qx qx) (* qy qy)) (* fr fr))))
          (if (< (abs a) 1d-9)
              (if (zerop b) 0d0 (/ c (* 2 b)))
              (let ((discriminant (- (* b b) (* a c))))
                (if (minusp discriminant)
                    0d0
                    (let* ((root (sqrt discriminant))
                           (t1 (/ (+ b root) a)) (t2 (/ (- b root) a)))
                      (cond ((>= (+ fr (* (max t1 t2) dr)) 0) (max t1 t2))
                            ((>= (+ fr (* (min t1 t2) dr)) 0) (min t1 t2))
                            (t 0d0))))))))))

(defun svg-gradient-color (gradient x y box)
  "The color (values r g b a: 0..255, a 0..1) of GRADIENT at the user
space point X,Y of an element whose bounding box is BOX (x y w h)."
  (let ((stops (svg-gradient-stops gradient)))
    (when (zerop (length stops))
      (return-from svg-gradient-color (values 0 0 0 0d0)))
    (when (svg-gradient-bounding-box gradient)
      (destructuring-bind (bx by bw bh) box
        (if (or (<= bw 0) (<= bh 0))
            (return-from svg-gradient-color (values 0 0 0 0d0))
            (setf x (/ (- x bx) bw) y (/ (- y by) bh)))))
    (destructuring-bind (px py) (svg-apply-inverse (svg-gradient-matrix gradient) x y)
      (let* ((offset (svg-gradient-offset gradient px py))
             (offset (case (svg-gradient-spread gradient)
                       (:repeat (- offset (floor offset)))
                       (:reflect (let ((m (mod offset 2d0))) (if (> m 1) (- 2 m) m)))
                       (t (max 0d0 (min 1d0 offset)))))
             (n (length stops)))
        (cond
          ((<= offset (first (aref stops 0))) (values-list (rest (aref stops 0))))
          ((>= offset (first (aref stops (1- n)))) (values-list (rest (aref stops (1- n)))))
          (t
           (let* ((i (position-if (lambda (stop) (> (first stop) offset)) stops))
                  (from (aref stops (1- i))) (to (aref stops i))
                  (span (- (first to) (first from)))
                  (f (if (plusp span) (/ (- offset (first from)) span) 1d0)))
             (flet ((mix (k) (+ (* (- 1 f) (nth k from)) (* f (nth k to)))))
               (values (round (mix 1)) (round (mix 2)) (round (mix 3)) (mix 4))))))))))

(defun svg-apply-inverse (matrix x y)
  "The point (x y) that MATRIX maps to X,Y ((0 0) when it has no inverse)."
  (destructuring-bind (a b c d e f) matrix
    (let ((det (- (* a d) (* b c))))
      (if (< (abs det) 1d-12)
          (list 0d0 0d0)
          (let ((x (- x e)) (y (- y f)))
            (list (/ (- (* d x) (* c y)) det) (/ (- (* a y) (* b x)) det)))))))
