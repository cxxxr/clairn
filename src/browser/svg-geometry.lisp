;;;; The geometry of the elements of an inline <svg>: their bounding boxes
;;;; (getBBox()) and where they are drawn in the picture
;;;; (getBoundingClientRect(), the rectangles of layout-diff).  The boxes
;;;; are those of the geometry, without the stroke, as in Chrome.

(defpackage :clairn/browser/svg-geometry
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:svg-multiply)
  (:import-from :clairn/browser/scripting #:svg-element-bbox #:svg-root-content-size)
  (:import-from :clairn/browser/media #:+svg-hidden-elements+ #:+svg-identity+
                #:make-svg-text-style #:svg-bbox #:svg-element-transform #:svg-numbers
                #:svg-property #:svg-transformed-rect #:svg-use-target #:svg-viewport-length
                #:svg-viewport-matrix)
  (:import-from :clairn/browser/svg-text #:copy-svg-text-style #:svg-apply-text-length
                #:svg-child-style #:svg-glyph-owner #:svg-glyphs-box #:svg-layout-glyphs
                #:svg-measure-glyphs #:svg-text-glyphs #:svg-ts-viewport)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout)
  (:import-from :clairn/script/canvas))
(in-package :clairn/browser/svg-geometry)

;;; ---- the extent of paths

(defun svg-extend-box (box x y)
  "BOX (x0 y0 x1 y1, or NIL) grown to hold the point X, Y."
  (if box
      (list (min (first box) x) (min (second box) y) (max (third box) x) (max (fourth box) y))
      (list x y x y)))

(defun svg-bezier-extrema (p0 p1 p2 &optional p3)
  "The parameters in (0 1) where the quadratic (P0 P1 P2) or cubic (P0 P1
P2 P3) Bezier coordinate turns."
  (flet ((inside (ts) (remove-if-not (lambda (v) (< 0 v 1)) ts)))
    (if (null p3)
        (let ((den (+ (- p0 (* 2 p1)) p2)))
          (if (< (abs den) 1d-12) '() (inside (list (/ (- p0 p1) den)))))
        ;; the derivative / 3: a t^2 + b t + c
        (let ((a (+ (- p0) (* 3 p1) (* -3 p2) p3))
              (b (* 2 (+ p0 (* -2 p1) p2)))
              (c (- p1 p0)))
          (if (< (abs a) 1d-12)
              (if (< (abs b) 1d-12) '() (inside (list (/ (- c) b))))
              (let ((d (- (* b b) (* 4 a c))))
                (if (minusp d)
                    '()
                    (let ((r (sqrt d)))
                      (inside (list (/ (+ (- b) r) (* 2 a)) (/ (- (- b) r) (* 2 a))))))))))))

(defun svg-bezier-point (ts p0 p1 p2 &optional p3)
  (let ((u (- 1 ts)))
    (if p3
        (+ (* u u u p0) (* 3 u u ts p1) (* 3 u ts ts p2) (* ts ts ts p3))
        (+ (* u u p0) (* 2 u ts p1) (* ts ts p2)))))

(defun svg-arc-angles (start end ccw)
  "The angles of the arc from START to END (radians, counterclockwise when
CCW) as (from . sweep), SWEEP signed."
  (let ((two-pi (* 2 pi)))
    (cons start
          (if ccw
              (let ((d (mod (- start end) two-pi)))
                (- (if (and (< d 1d-12) (/= start end)) two-pi d)))
              (let ((d (mod (- end start) two-pi)))
                (if (and (< d 1d-12) (/= start end)) two-pi d))))))

(defun svg-path-extent (data)
  "The bounding box (x0 y0 x1 y1) of the SVG path DATA, or NIL when it
has no segment."
  (let ((box nil) (x 0d0) (y 0d0))
    (flet ((add (px py) (setf box (svg-extend-box box px py))))
      (dolist (command (clairn/script/canvas::parse-svg-path data))
        (case (first command)
          (:move-to
           (destructuring-bind (nx ny) (rest command)
             (add nx ny) (setf x nx y ny)))
          (:line-to
           (destructuring-bind (nx ny) (rest command)
             (add nx ny) (setf x nx y ny)))
          (:quadratic-curve-to
           (destructuring-bind (cx cy nx ny) (rest command)
             (dolist (ts (svg-bezier-extrema x cx nx))
               (add (svg-bezier-point ts x cx nx) (svg-bezier-point ts y cy ny)))
             (dolist (ts (svg-bezier-extrema y cy ny))
               (add (svg-bezier-point ts x cx nx) (svg-bezier-point ts y cy ny)))
             (add nx ny) (setf x nx y ny)))
          (:bezier-curve-to
           (destructuring-bind (c1x c1y c2x c2y nx ny) (rest command)
             (dolist (ts (append (svg-bezier-extrema x c1x c2x nx)
                                 (svg-bezier-extrema y c1y c2y ny)))
               (add (svg-bezier-point ts x c1x c2x nx) (svg-bezier-point ts y c1y c2y ny)))
             (add nx ny) (setf x nx y ny)))
          (:ellipse
           (destructuring-bind (cx cy rx ry phi t1 t2 ccw) (rest command)
             (let* ((cos (cos phi)) (sin (sin phi))
                    (arc (svg-arc-angles t1 t2 ccw))
                    (from (car arc)) (sweep (cdr arc))
                    (tx (atan (- (* ry sin)) (* rx cos)))
                    (ty (atan (* ry cos) (* rx sin))))
               (flet ((point (th)
                        (add (+ cx (* rx (cos th) cos) (- (* ry (sin th) sin)))
                             (+ cy (* rx (cos th) sin) (* ry (sin th) cos)))))
                 (point t1) (point (+ from sweep))
                 ;; the angles where x or y turns, when the arc passes them
                 (dolist (th (list tx (+ tx pi) ty (+ ty pi)))
                   (let ((offset (if (minusp sweep)
                                     (mod (- from th) (* 2 pi))
                                     (mod (- th from) (* 2 pi)))))
                     (when (<= offset (abs sweep))
                       (point th))))
                 (let ((end (+ from sweep)))
                   (setf x (+ cx (* rx (cos end) cos) (- (* ry (sin end) sin)))
                         y (+ cy (* rx (cos end) sin) (* ry (sin end) cos))))))))
          (:close-path nil))))
    box))

;;; ---- user spaces

(defun svg-nested-viewport (element viewport)
  "For the nested <svg> ELEMENT in the VIEWPORT (w h): the matrix from its
content's user space to its parent's (x and y, then the viewBox; its
transform not included), and the viewport (w h) of its content."
  (flet ((n (name reference)
           (or (svg-viewport-length (clairn/dom:get-attribute element name) reference) 0d0))
         (size (name reference)
           (let ((v (svg-viewport-length (clairn/dom:get-attribute element name) reference)))
             (if (and v (>= v 0)) v reference))))
    (let* ((w (size "width" (first viewport))) (h (size "height" (second viewport)))
           (view (svg-viewport-matrix (clairn/dom:get-attribute element "viewBox")
                                      (clairn/dom:get-attribute element "preserveAspectRatio")
                                      w h))
           (view-box (svg-numbers (or (clairn/dom:get-attribute element "viewBox") ""))))
      (values (svg-multiply (list 1d0 0d0 0d0 1d0
                                  (coerce (n "x" (first viewport)) 'double-float)
                                  (coerce (n "y" (second viewport)) 'double-float))
                            (or view +svg-identity+))
              (if (and view (= (length view-box) 4))
                  (list (third view-box) (fourth view-box))
                  (list w h))))))

(defun svg-local-space (element viewport)
  "The matrix from the user space of the content of ELEMENT to that of
its parent (its transform, and for a nested <svg> its viewport), and the
viewport (w h) of its content, ELEMENT being in VIEWPORT."
  (let ((transform (or (svg-element-transform element viewport) +svg-identity+)))
    (if (string= (clairn/dom:element-local-name element) "svg")
        (multiple-value-bind (inner content) (svg-nested-viewport element viewport)
          (values (svg-multiply transform inner) content))
        (values transform viewport))))

(defun svg-root-space (svg width height)
  "The matrix from the user space of the outer <svg> element SVG to its
picture of WIDTH x HEIGHT px, and the viewport (w h) of its content."
  (let ((view (svg-viewport-matrix (clairn/dom:get-attribute svg "viewBox")
                                   (clairn/dom:get-attribute svg "preserveAspectRatio")
                                   width height))
        (view-box (svg-numbers (or (clairn/dom:get-attribute svg "viewBox") ""))))
    (if view
        (values view (list (third view-box) (fourth view-box)))
        (values +svg-identity+ (list (coerce width 'double-float)
                                     (coerce height 'double-float))))))

(defun svg-ancestry (element)
  "The elements from the outermost <svg> around ELEMENT (in the SVG
namespace) down to ELEMENT."
  (let ((chain '()))
    (do ((node element (clairn/dom:node-parent node)))
        ((not (and (clairn/dom:element-p node) (eq (clairn/dom:element-namespace node) :svg))))
      (push node chain))
    ;; (an <svg> in a foreignObject is a root of its own)
    (let ((root (position "svg" chain :key #'clairn/dom:element-local-name :test #'string=
                                      :from-end nil)))
      (and root (nthcdr root chain)))))

(defun svg-displayed-p (element)
  (not (equal (ascii-downcase (or (svg-property element "display") "")) "none")))

;;; ---- bounding boxes

(defun svg-text-element-glyphs (text style viewport)
  "The glyphs of the <text> TEXT of STYLE, laid out, in VIEWPORT (w h)."
  (let* ((style (let ((copy (copy-svg-text-style style)))
                  (setf (svg-ts-viewport copy) viewport)
                  copy))
         (glyphs (svg-text-glyphs text style)))
    (when (plusp (length glyphs))
      (svg-measure-glyphs glyphs)
      (svg-apply-text-length text glyphs)
      (svg-layout-glyphs glyphs))
    glyphs))

(defun svg-glyphs-extent (glyphs)
  (when (plusp (length glyphs))
    (destructuring-bind (x y w h) (svg-glyphs-box glyphs)
      (list x y (+ x w) (+ y h)))))

(defun svg-inside-p (node ancestor)
  (loop for n = node then (clairn/dom:node-parent n)
        while n
        thereis (eq n ancestor)))

(defun svg-bbox (element viewport style &optional (depth 0))
  "The bounding box (x0 y0 x1 y1) of ELEMENT in the user space of its
content, ELEMENT being in VIEWPORT (w h) with the text STYLE (its own);
NIL when it has no geometry.  The second value is false when the box does
not count in the box of a group (a rectangle or circle of no size)."
  (let ((name (clairn/dom:element-local-name element)))
    (flet ((n (attribute reference)
             (coerce (or (svg-viewport-length (clairn/dom:get-attribute element attribute)
                                              reference)
                         0d0)
                     'double-float))
           (diagonal ()
             (/ (sqrt (+ (expt (first viewport) 2) (expt (second viewport) 2))) (sqrt 2d0))))
      (cond
        ((> depth 32) nil)
        ((string= name "rect")
         (let ((x (n "x" (first viewport))) (y (n "y" (second viewport)))
               (w (max 0d0 (n "width" (first viewport))))
               (h (max 0d0 (n "height" (second viewport)))))
           (values (list x y (+ x w) (+ y h)) (and (plusp w) (plusp h)))))
        ((string= name "circle")
         (let ((cx (n "cx" (first viewport))) (cy (n "cy" (second viewport)))
               (r (max 0d0 (n "r" (diagonal)))))
           (values (list (- cx r) (- cy r) (+ cx r) (+ cy r)) (plusp r))))
        ((string= name "ellipse")
         (let* ((cx (n "cx" (first viewport))) (cy (n "cy" (second viewport)))
                (rx (max 0d0 (n "rx" (first viewport)))) (ry (max 0d0 (n "ry" (second viewport))))
                ;; (auto: the other one)
                (rx (if (clairn/dom:get-attribute element "rx") rx ry))
                (ry (if (clairn/dom:get-attribute element "ry") ry rx)))
           (values (list (- cx rx) (- cy ry) (+ cx rx) (+ cy ry)) (and (plusp rx) (plusp ry)))))
        ((string= name "line")
         (let ((x1 (n "x1" (first viewport))) (y1 (n "y1" (second viewport)))
               (x2 (n "x2" (first viewport))) (y2 (n "y2" (second viewport))))
           (values (list (min x1 x2) (min y1 y2) (max x1 x2) (max y1 y2)) t)))
        ((member name '("polyline" "polygon") :test #'string=)
         (let ((box nil))
           (loop for (x y) on (svg-numbers (or (clairn/dom:get-attribute element "points") ""))
                   by #'cddr
                 while y
                 do (setf box (svg-extend-box box x y)))
           (values box t)))
        ((string= name "path")
         (values (svg-path-extent (or (clairn/dom:get-attribute element "d") "")) t))
        ((member name '("image" "foreignObject") :test #'string=)
         (let ((x (n "x" (first viewport))) (y (n "y" (second viewport)))
               (w (max 0d0 (n "width" (first viewport))))
               (h (max 0d0 (n "height" (second viewport)))))
           (values (list x y (+ x w) (+ y h)) t)))
        ((string= name "text")
         (values (svg-glyphs-extent (svg-text-element-glyphs element style viewport)) t))
        ((member name '("tspan" "textPath") :test #'string=)
         (let ((text (do ((p (clairn/dom:node-parent element) (clairn/dom:node-parent p)))
                         ((not (clairn/dom:element-p p)) nil)
                       (when (string= (clairn/dom:element-local-name p) "text") (return p)))))
           (when text
             (let ((glyphs (svg-text-element-glyphs text (svg-text-style-of text) viewport)))
               (values (svg-glyphs-extent
                        (remove-if-not (lambda (g) (svg-inside-p (svg-glyph-owner g) element))
                                       glyphs))
                       t)))))
        ((string= name "use")
         (let ((target (svg-use-target (clairn/dom:node-document element) element)))
           (when (and target (< depth 8) (svg-displayed-p target))
             (let ((move (list 1d0 0d0 0d0 1d0 (n "x" (first viewport))
                               (n "y" (second viewport)))))
               (if (string= (clairn/dom:element-local-name target) "symbol")
                   (let* ((w (let ((v (svg-viewport-length
                                       (clairn/dom:get-attribute element "width")
                                       (first viewport))))
                               (if (and v (>= v 0)) v (first viewport))))
                          (h (let ((v (svg-viewport-length
                                       (clairn/dom:get-attribute element "height")
                                       (second viewport))))
                               (if (and v (>= v 0)) v (second viewport))))
                          (view (svg-viewport-matrix
                                 (clairn/dom:get-attribute target "viewBox")
                                 (clairn/dom:get-attribute target "preserveAspectRatio") w h))
                          (view-box (svg-numbers (or (clairn/dom:get-attribute target "viewBox")
                                                     ""))))
                     (svg-children-bbox target
                                        (if view (list (third view-box) (fourth view-box))
                                            (list w h))
                                        (svg-child-style target style)
                                        (svg-multiply move (or view +svg-identity+))
                                        (1+ depth)))
                   (multiple-value-bind (local inner) (svg-local-space target viewport)
                     (multiple-value-bind (box valid)
                         (svg-bbox target inner (svg-child-style target style) (1+ depth))
                       (values (and box
                                    (destructuring-bind (x0 y0 x1 y1) box
                                      (svg-transformed-rect (svg-multiply move local)
                                                            x0 y0 (- x1 x0) (- y1 y0))))
                               valid))))))))
        (t (svg-children-bbox element viewport style +svg-identity+ depth))))))

(defun svg-children-bbox (element viewport style matrix depth)
  "The union of the boxes of the children of ELEMENT that are drawn, in
its content's user space mapped by MATRIX; NIL when none counts."
  (let ((box nil))
    (clairn/dom:do-children (child element)
      (when (and (clairn/dom:element-p child)
                 (not (member (clairn/dom:element-local-name child) +svg-hidden-elements+
                              :test #'string=))
                 (svg-displayed-p child))
        (multiple-value-bind (local inner) (svg-local-space child viewport)
          (multiple-value-bind (child-box valid)
              (svg-bbox child inner (svg-child-style child style) (1+ depth))
            (when (and child-box valid)
              (destructuring-bind (x0 y0 x1 y1) child-box
                (let ((r (svg-transformed-rect (svg-multiply matrix local)
                                               x0 y0 (- x1 x0) (- y1 y0))))
                  (setf box (if box
                                (list (min (first box) (first r)) (min (second box) (second r))
                                      (max (third box) (third r)) (max (fourth box) (fourth r)))
                                r)))))))))
    (values box (and box t))))

(defun svg-text-style-of (element)
  "The text style of ELEMENT, inherited down from its outermost <svg>."
  (let ((style (make-svg-text-style)))
    (dolist (node (or (svg-ancestry element) (list element)) style)
      (setf style (svg-child-style node style)))))

(defun svg-element-space (element width height)
  "For ELEMENT in an inline <svg> pictured at WIDTH x HEIGHT px: the
matrix from the user space of its content to the picture, the viewport
(w h) it is in, and whether it is drawn (not display: none, not in a
resource such as <defs>).  NIL when it is not in an <svg>."
  (let ((chain (svg-ancestry element)))
    (when chain
      (multiple-value-bind (matrix viewport) (svg-root-space (first chain) width height)
        (let ((drawn (svg-displayed-p (first chain))))
          (dolist (node (rest chain))
            (when (or (not (svg-displayed-p node))
                      (member (clairn/dom:element-local-name node) +svg-hidden-elements+
                              :test #'string=))
              (setf drawn nil))
            (multiple-value-bind (local inner) (svg-local-space node viewport)
              (setf matrix (svg-multiply matrix local))
              (if (eq node element)
                  (return)
                  (setf viewport inner))))
          (values matrix viewport drawn))))))

(defun svg-root-content-size (element)
  "The size in px of the content box of the outer <svg> around ELEMENT
(300 x 150 when it has no box)."
  (let* ((root (first (svg-ancestry element)))
         (box (and root (clairn/dom:element-box root))))
    (if box
        (values (clairn/layout:box-content-width box) (clairn/layout:box-content-height box))
        (values 300d0 150d0))))

(defun svg-element-bbox (element width height)
  "getBBox() of the SVG ELEMENT, its outer <svg> being WIDTH x HEIGHT px:
(x y w h) in its user space, zeros when it has no geometry."
  (let* ((chain (svg-ancestry element))
         (viewport (and chain
                        (if (eq (first chain) element)
                            (nth-value 1 (svg-root-space element width height))
                            (nth-value 1 (svg-element-space element width height)))))
         (box (and chain (svg-displayed-p element)
                   (handler-case (svg-bbox element viewport (svg-text-style-of element))
                     (error () nil)))))
    (if box
        (destructuring-bind (x0 y0 x1 y1) box (list x0 y0 (- x1 x0) (- y1 y0)))
        (list 0d0 0d0 0d0 0d0))))

(defun svg-drawn-rect (element svg width height)
  "Where ELEMENT, inside the outer <svg> SVG whose content box is WIDTH x
HEIGHT px, is drawn: the rectangle (x0 y0 x1 y1) in px of that box, or
NIL (not drawn)."
  (declare (ignore svg))
  (handler-case
      (multiple-value-bind (matrix viewport drawn) (svg-element-space element width height)
        (when drawn
          (let ((box (svg-bbox element viewport (svg-text-style-of element))))
            (destructuring-bind (x0 y0 x1 y1) (or box '(0d0 0d0 0d0 0d0))
              (svg-transformed-rect matrix x0 y0 (- x1 x0) (- y1 y0))))))
    (error () nil)))

(setf clairn/layout:*svg-element-rect* #'svg-drawn-rect)
