;;;; The markers and the <image> elements of SVG pictures, for rasterizers
;;;; that do not draw them (SBCL: SDL_image's nanosvg draws shapes only).
;;;;
;;;; Markers are written into the SVG text as groups of the marker's
;;;; content placed at the vertices of the shape (SVG-MARKUP calls
;;;; WRITE-SVG-MARKERS).  Images are drawn by Clairn over the rasterized
;;;; picture, or under it when no shape comes before them (a picture in the
;;;; back with shapes over it).

(defpackage :clairn/browser/svg-image
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:add-svg-file-images #:document-site-for-cookies
                #:draw-svg-image-element #:draw-svg-images #:fetch-image #:fetch-image-resource
                #:resolve-url #:svg-has-image-p #:svg-image-at-scale #:svg-image-href #:svg-image-url
                #:svg-multiply
                #:svg-octets-search)
  (:import-from :clairn/browser/media #:+svg-hidden-elements+ #:+svg-identity+
                #:make-svg-text-style #:svg-context-paint #:svg-element-transform
                #:svg-file-element #:svg-image-data-url #:svg-length #:svg-marker-placements
                #:svg-numbers #:svg-own-opacity #:svg-property #:svg-url-target
                #:svg-viewport-matrix #:write-svg-marker-group)
  (:import-from :clairn/browser/svg-text #:svg-blend #:svg-child-style #:svg-invert
                #:svg-scan-number #:svg-ts-matrix #:svg-ts-opacity #:svg-ts-visible
                #:svg-view-box-matrix)
  (:import-from :clairn/canvas)
  (:import-from :clairn/dom)
  (:import-from :clairn/net)
  (:import-from :clairn/platform)
  (:import-from :clairn/script/canvas)
  (:import-from :clairn/url))
(in-package :clairn/browser/svg-image)

;;; ---- the vertices of shapes

(defun svg-direction (dx dy)
  "The angle in degrees of the direction DX, DY; NIL when it is none."
  (if (and (< (abs dx) 1d-9) (< (abs dy) 1d-9))
      nil
      (* (atan (coerce dy 'double-float) (coerce dx 'double-float)) (/ 180 pi))))

(defun svg-path-vertices (data)
  "The vertices of the SVG path DATA: a list of (x y in out), where IN is
the direction (degrees) of the segment that arrives at the vertex and OUT
of the one that leaves it (NIL when there is none)."
  (let ((vertices (make-array 0 :adjustable t :fill-pointer t))
        (x 0d0) (y 0d0) (start nil))
    (flet ((arrive (nx ny in out-of-last)
             ;; a segment from the current point to NX, NY that leaves it in
             ;; the direction OUT-OF-LAST and arrives in the direction IN
             (when (plusp (length vertices))
               (let ((last (aref vertices (1- (length vertices)))))
                 (unless (fourth last) (setf (fourth last) out-of-last))))
             (vector-push-extend (list nx ny in nil) vertices)
             (setf x nx y ny)))
      (dolist (command (clairn/script/canvas::parse-svg-path data))
        (case (first command)
          (:move-to
           (destructuring-bind (nx ny) (rest command)
             (vector-push-extend (list nx ny nil nil) vertices)
             (setf x nx y ny start (1- (length vertices)))))
          (:line-to
           (destructuring-bind (nx ny) (rest command)
             (let ((d (svg-direction (- nx x) (- ny y))))
               (arrive nx ny d d))))
          (:bezier-curve-to
           (destructuring-bind (c1x c1y c2x c2y nx ny) (rest command)
             (arrive nx ny
                     (or (svg-direction (- nx c2x) (- ny c2y))
                         (svg-direction (- nx c1x) (- ny c1y))
                         (svg-direction (- nx x) (- ny y)))
                     (or (svg-direction (- c1x x) (- c1y y))
                         (svg-direction (- c2x x) (- c2y y))
                         (svg-direction (- nx x) (- ny y))))))
          (:quadratic-curve-to
           (destructuring-bind (cx cy nx ny) (rest command)
             (arrive nx ny
                     (or (svg-direction (- nx cx) (- ny cy)) (svg-direction (- nx x) (- ny y)))
                     (or (svg-direction (- cx x) (- cy y)) (svg-direction (- nx x) (- ny y))))))
          (:ellipse
           (destructuring-bind (cx cy rx ry phi t1 t2 ccw) (rest command)
             (let ((cos (cos phi)) (sin (sin phi)) (sign (if ccw -1 1)))
               (flet ((tangent (th)
                        (let ((dx (* sign (- (* rx (sin th)))))
                              (dy (* sign ry (cos th))))
                          (svg-direction (- (* dx cos) (* dy sin)) (+ (* dx sin) (* dy cos))))))
                 (let ((nx (+ cx (* rx (cos t2) cos) (- (* ry (sin t2) sin))))
                       (ny (+ cy (* rx (cos t2) sin) (* ry (sin t2) cos))))
                   (arrive nx ny (tangent t2) (tangent t1)))))))
          (:close-path
           (when start
             (let* ((first (aref vertices start))
                    (d (svg-direction (- (first first) x) (- (second first) y)))
                    (d (or d (third (aref vertices (1- (length vertices)))))))
               (arrive (first first) (second first) d d)
               ;; a closed subpath: its start and end vertices are joined
               (setf (fourth (aref vertices (1- (length vertices)))) (fourth first)
                     (third first) d)))))))
    (coerce vertices 'list)))

(defun svg-points-vertices (points closed)
  "The vertices (as SVG-PATH-VERTICES) of the points attribute POINTS of
a polyline, or of a polygon when CLOSED."
  (let ((numbers (svg-numbers (or points ""))) (out (make-string-output-stream)))
    (loop for (x y) on numbers by #'cddr
          for first = t then nil
          while y
          do (format out "~:[L~;M~]~F ~F " first x y))
    (when closed (write-string "Z" out))
    (svg-path-vertices (get-output-stream-string out))))

(defun svg-shape-vertices (element)
  "The vertices of the shape ELEMENT that markers are put on, or NIL."
  (let ((name (clairn/dom:element-local-name element)))
    (flet ((n (attribute)
             (or (svg-length (clairn/dom:get-attribute element attribute) 16d0) 0d0)))
      (cond ((string= name "path")
             (svg-path-vertices (or (clairn/dom:get-attribute element "d") "")))
            ((string= name "line")
             (svg-path-vertices (format nil "M~F ~F L~F ~F" (n "x1") (n "y1") (n "x2") (n "y2"))))
            ((string= name "polyline")
             (svg-points-vertices (clairn/dom:get-attribute element "points") nil))
            ((string= name "polygon")
             (svg-points-vertices (clairn/dom:get-attribute element "points") t))))))

(defun svg-bisect (in out)
  "The angle halfway between the directions IN and OUT (degrees)."
  (cond ((null in) out)
        ((null out) in)
        (t (let ((angle (/ (+ in out) 2)))
             (if (> (abs (- in out)) 180) (+ angle 180) angle)))))

;;; ---- markers

(defun svg-inherited-property (element name)
  "The value of the inherited property NAME of ELEMENT (from it or its
ancestors in the SVG tree), or NIL."
  (let ((node element))
    (loop while (and node (clairn/dom:element-p node)
                     (eq (clairn/dom:element-namespace node) :svg))
          do (let ((v (svg-property node name)))
               (when (and v (not (string= (ascii-downcase v) "inherit")))
                 (return-from svg-inherited-property v)))
             (setf node (clairn/dom:node-parent node)))
    nil))

(defun svg-url-target (document value)
  "The element of DOCUMENT that the url(#id) VALUE refers to, or NIL."
  (when value
    (let* ((start (search "url(" value))
           (hash (and start (position #\# value :start start)))
           (end (and hash (position-if (lambda (c) (find c ")\"' ")) value :start hash))))
      (and hash end (> end (1+ hash))
           (clairn/dom:get-element-by-id document (subseq value (1+ hash) end))))))

(defun svg-shape-markers (element)
  "The markers of the shape ELEMENT: (start mid end), each a <marker>
element or NIL."
  (let ((document (clairn/dom:node-document element))
        (all (svg-inherited-property element "marker")))
    (mapcar (lambda (name)
              (let ((target (svg-url-target document (or (svg-inherited-property element name)
                                                         all))))
                (and target (string= (clairn/dom:element-local-name target) "marker")
                     target)))
            '("marker-start" "marker-mid" "marker-end"))))

(defun svg-marker-matrix (marker x y angle stroke-width)
  "The matrix that puts the content of the <marker> MARKER at X, Y,
turned by ANGLE (degrees), for a stroke STROKE-WIDTH wide.  The second
value is the marker's viewport (x y w h) in the user space of its
content (it clips the content), or NIL."
  (flet ((attribute (name default)
           (let ((v (svg-length (clairn/dom:get-attribute marker name) 16d0)))
             (if v (coerce v 'double-float) default))))
    (let* ((width (attribute "markerWidth" 3d0))
           (height (attribute "markerHeight" 3d0))
           (scale (if (equal (clairn/dom:get-attribute marker "markerUnits") "userSpaceOnUse")
                      1d0
                      stroke-width))
           (view (or (svg-viewport-matrix (clairn/dom:get-attribute marker "viewBox")
                                          (clairn/dom:get-attribute marker "preserveAspectRatio")
                                          width height)
                     +svg-identity+))
           (ref-x (attribute "refX" 0d0)) (ref-y (attribute "refY" 0d0))
           ;; the reference point in the marker's viewport
           (rx (+ (* (first view) ref-x) (* (third view) ref-y) (fifth view)))
           (ry (+ (* (second view) ref-x) (* (fourth view) ref-y) (sixth view)))
           (radians (* angle (/ pi 180))))
      (values
       (svg-multiply (list 1d0 0d0 0d0 1d0 x y)
                     (svg-multiply (list (cos radians) (sin radians) (- (sin radians))
                                         (cos radians) 0d0 0d0)
                                   (svg-multiply (list scale 0d0 0d0 scale 0d0 0d0)
                                                 (svg-multiply (list 1d0 0d0 0d0 1d0
                                                                     (- rx) (- ry))
                                                               view))))
       ;; (a viewBox only scales and moves)
       (let ((sx (first view)) (sy (fourth view)))
         (unless (or (zerop sx) (zerop sy))
           (list (/ (- (fifth view)) sx) (/ (- (sixth view)) sy)
                 (/ width sx) (/ height sy))))))))

(defun svg-marker-angle (marker vertex role)
  "The angle (degrees) of MARKER at VERTEX (x y in out), the ROLE (:start,
:mid or :end) vertex of its shape."
  (let ((orient (strip-ascii-whitespace (or (clairn/dom:get-attribute marker "orient") ""))))
    (cond ((or (string= orient "auto") (string= orient "auto-start-reverse"))
           (destructuring-bind (in out) (cddr vertex)
             (let ((angle (or (svg-bisect in out) 0d0)))
               (if (and (eq role :start) (string= orient "auto-start-reverse"))
                   (+ angle 180)
                   angle))))
          (t (let ((n (svg-scan-number orient 0)))
               (cond ((null n) 0d0)
                     ((search "rad" orient) (* n (/ 180 pi)))
                     ((search "grad" orient) (* n 9/10))
                     ((search "turn" orient) (* n 360))
                     (t n)))))))

(defun svg-marker-placements (element)
  "The markers to draw for the shape ELEMENT: a list of (marker matrix
viewport), the matrices in the user space of ELEMENT's parent, each
VIEWPORT (x y w h) in the user space of the marker's content, or NIL."
  (when (member (clairn/dom:element-local-name element) '("path" "line" "polyline" "polygon")
                :test #'string=)
    (destructuring-bind (start mid end) (svg-shape-markers element)
      (when (or start mid end)
        (let* ((vertices (svg-shape-vertices element))
               (stroke-width (let ((v (svg-length (svg-inherited-property element "stroke-width")
                                                  16d0)))
                               (if (and v (>= v 0)) (coerce v 'double-float) 1d0)))
               (transform (or (svg-element-transform element) +svg-identity+))
               (last (1- (length vertices)))
               (placements '()))
          (loop for vertex in vertices
                for i from 0
                do (dolist (role (cond ((= i 0) (if (= last 0) '(:start :end) '(:start)))
                                       ((= i last) '(:end))
                                       (t '(:mid))))
                     (let ((marker (ecase role (:start start) (:mid mid) (:end end))))
                       (when marker
                         (multiple-value-bind (matrix viewport)
                             (svg-marker-matrix marker (first vertex) (second vertex)
                                                (svg-marker-angle marker vertex role)
                                                stroke-width)
                           (push (list marker (svg-multiply transform matrix) viewport)
                                 placements))))))
          (nreverse placements))))))

(defparameter +svg-marker-geometry-attributes+
  '("id" "viewBox" "preserveAspectRatio" "refX" "refY" "markerWidth" "markerHeight"
    "markerUnits" "orient" "x" "y" "width" "height" "transform"))

(defun write-svg-marker-group (marker matrix out)
  "Write the start tag of the group that holds the content of MARKER:
its MATRIX, and the properties the content inherits from MARKER and its
ancestors (not from the shape, as a group beside the shape would): those
with a default are always written, the others when set."
  (format out "<g transform=\"matrix(~{~,6F~^ ~})\""
          (mapcar (lambda (x) (coerce x 'double-float)) matrix))
  (loop for (name default) in '(("fill" "black") ("stroke" "none") ("stroke-width" "1")
                                ("fill-opacity" "1") ("stroke-opacity" "1")
                                ("stroke-linecap" "butt") ("stroke-linejoin" "miter")
                                ("stroke-dasharray" "none") ("stroke-dashoffset" "0")
                                ("stroke-miterlimit" "4") ("fill-rule" "nonzero")
                                ("clip-rule" "nonzero") ("visibility" "visible")
                                ("paint-order" "normal") ("font-family" nil) ("font-size" nil)
                                ("font-weight" nil) ("font-style" nil) ("text-anchor" nil)
                                ("dominant-baseline" nil))
        do (let ((value (or (svg-inherited-property marker name) default)))
             (when (and value (not (clairn/dom:get-attribute marker name)))
               (format out " ~A=\"" name)
               (clairn/dom:escape-html-text value out t)
               (write-char #\" out))))
  (dolist (a (clairn/dom:element-attributes marker))
    (unless (member (clairn/dom:attr-name a) +svg-marker-geometry-attributes+
                    :test #'string=)
      (format out " ~A=\"" (clairn/dom:attr-name a))
      (clairn/dom:escape-html-text (clairn/dom:attr-value a) out t)
      (write-char #\" out)))
  (write-char #\> out))

(defun svg-context-paint (element)
  "The paint (fill stroke) of the shape ELEMENT, for context-fill and
context-stroke in its markers."
  (list (or (svg-inherited-property element "fill") "black")
        (or (svg-inherited-property element "stroke") "none")))

;;; ---- images

(defun svg-image-href (element)
  (or (clairn/dom:get-attribute element "href")
      (clairn/dom:get-attribute element "xlink:href")
      (let ((a (find "href" (clairn/dom:element-attributes element)
                     :key #'clairn/dom:attr-local-name :test #'equal)))
        (and a (clairn/dom:attr-value a)))))

(defun svg-image-url (element document)
  "The URL string of the picture of the SVG <image> ELEMENT: any URL
resolved against DOCUMENT, or with DOCUMENT NIL (an SVG file shown as an
image, which loads nothing) only a data: URL."
  (let ((href (svg-image-href element)))
    (when href
      (let ((href (strip-ascii-whitespace href)))
        (cond ((zerop (length href)) nil)
              ((and (>= (length href) 5) (string= (ascii-downcase (subseq href 0 5)) "data:"))
               href)
              (document (let ((url (resolve-url document href)))
                          (and url (clairn/url:url-string url)))))))))

(defvar *svg-image-data-urls* (make-hash-table :test 'equal)
  "URL string -> the data: URL of the picture there (NIL: not loaded).")

(defun svg-image-data-url (element document)
  "The href of the <image> ELEMENT for a rasterizer that draws images but
reads nothing but the markup (clysm: the host renders the SVG text apart
from the document): a data: URL with the picture Clairn loaded.  NIL when
it cannot be loaded."
  (let ((url (svg-image-url element document)))
    (cond ((null url) nil)
          ((ascii-prefix-p "data:" url) url)
          (t
           (multiple-value-bind (cached found) (gethash url *svg-image-data-urls*)
             (if found
                 cached
                 (let* ((response (fetch-image-resource
                                   url (clairn/dom:document-url document)
                                   (document-site-for-cookies document)))
                        (body (and response
                                   (< (clairn/net:response-status response) 400)
                                   (clairn/net:response-body response)))
                        (data (and body (plusp (length body))
                                   (concat (if (svg-octets-search "<svg" body)
                                               "data:image/svg+xml;base64,"
                                               "data:image/png;base64,")
                                           (clairn/canvas:base64-encode body)))))
                   (when (> (hash-table-count *svg-image-data-urls*) 200)
                     (clrhash *svg-image-data-urls*))
                   (setf (gethash url *svg-image-data-urls*) data))))))))

(defun svg-image-urls (svg document)
  "The URL strings of the <image> elements in the inline <svg> SVG."
  (let ((urls '()))
    (clairn/dom:do-descendants (node svg)
      (when (and (clairn/dom:element-p node)
                 (string= (clairn/dom:element-local-name node) "image"))
        (let ((url (svg-image-url node document)))
          (when url (pushnew url urls :test #'string=)))))
    urls))

(defparameter +svg-painted-elements+
  '("path" "rect" "circle" "ellipse" "line" "polyline" "polygon" "text" "use"))

(defun svg-image-placement (element matrix opacity document)
  "Where the <image> ELEMENT is drawn, MATRIX mapping its user space
(its transform applied) to the picture's pixels: (picture matrix opacity
clip), MATRIX now mapping the image's pixels, CLIP (u0 v0 u1 v1) the part
of the image shown; NIL when nothing is drawn."
  (let* ((url (svg-image-url element document))
         (picture (and url (fetch-image
                            url :referrer (and document (clairn/dom:document-url document))
                                :site-for-cookies (and document
                                                       (document-site-for-cookies document))))))
    (when (and picture (vectorp (clairn/platform:image-data picture)))
      (let* ((iw (clairn/platform:image-width picture))
             (ih (clairn/platform:image-height picture))
             (x (or (svg-length (clairn/dom:get-attribute element "x") 16d0) 0d0))
             (y (or (svg-length (clairn/dom:get-attribute element "y") 16d0) 0d0))
             (w (svg-length (clairn/dom:get-attribute element "width") 16d0))
             (h (svg-length (clairn/dom:get-attribute element "height") 16d0))
             (w (cond (w) (h (if (plusp ih) (/ (* h iw) ih) 0)) (t iw)))
             (h (cond (h) ((plusp iw) (/ (* w ih) iw)) (t ih))))
        (when (and (plusp iw) (plusp ih) (plusp w) (plusp h))
          (let* ((view (svg-viewport-matrix
                        (format nil "0 0 ~D ~D" iw ih)
                        (clairn/dom:get-attribute element "preserveAspectRatio")
                        w h))
                 ;; the box in the image's pixels (slice crops it)
                 (u0 (/ (- (fifth view)) (first view)))
                 (v0 (/ (- (sixth view)) (fourth view)))
                 (u1 (+ u0 (/ w (first view))))
                 (v1 (+ v0 (/ h (fourth view)))))
            (svg-sharp-placement
             picture
             (svg-multiply matrix (svg-multiply (list 1d0 0d0 0d0 1d0 x y) view))
             opacity
             (list (max 0d0 u0) (max 0d0 v0) (min iw u1) (min ih v1)))))))))

(defun svg-sharp-placement (picture matrix opacity clip)
  "The placement (picture matrix opacity clip) of SVG-IMAGE-PLACEMENT, with
a PICTURE of an SVG file rasterized again at the size it is drawn at (as
Chrome; scaled, it would be blurred), MATRIX and CLIP then of its pixels."
  (destructuring-bind (a b c d e f) matrix
    (let* ((iw (clairn/platform:image-width picture))
           (ih (clairn/platform:image-height picture))
           (sharp (svg-image-at-scale picture        ; (loader.lisp)
                                      (* iw (sqrt (+ (* a a) (* b b))))
                                      (* ih (sqrt (+ (* c c) (* d d)))))))
      (if (and sharp (vectorp (clairn/platform:image-data sharp)))
          (let ((kx (/ iw (clairn/platform:image-width sharp)))
                (ky (/ ih (clairn/platform:image-height sharp))))
            (destructuring-bind (u0 v0 u1 v1) clip
              (list sharp
                    (list (* a kx) (* b kx) (* c ky) (* d ky) e f)
                    opacity
                    (list (/ u0 kx) (/ v0 ky) (/ u1 kx) (/ v1 ky)))))
          (list picture matrix opacity clip)))))

(defun svg-own-opacity (element)
  "The opacity property of ELEMENT, 0 to 1."
  (let* ((v (svg-property element "opacity"))
         (n (and v (svg-scan-number v 0))))
    (cond ((null n) 1d0)
          ((search "%" v) (max 0d0 (min 1d0 (/ n 100d0))))
          (t (max 0d0 (min 1d0 (coerce n 'double-float)))))))

(defun draw-svg-image-element (target element matrix opacity document &optional clip (own t))
  "Draw the <image> ELEMENT over the image TARGET, MATRIX mapping the
user space of its parent to TARGET's pixels and OPACITY that of its
ancestors (and of ELEMENT, when OWN is false); only inside the box CLIP
(x0 y0 x1 y1) when given."
  (unless (or (member (ascii-downcase (or (svg-inherited-property element "visibility") ""))
                      '("hidden" "collapse") :test #'string=)
              (equal (svg-property element "display") "none"))
    (let ((placement (svg-image-placement
                      element
                      (svg-multiply matrix (or (svg-element-transform element) +svg-identity+))
                      (if own (* opacity (svg-own-opacity element)) opacity)
                      document)))
      (when placement
        (destructuring-bind (picture matrix opacity part) placement
          (svg-draw-image target picture matrix opacity part clip))))))

(defun svg-image-placements (svg width height document)
  "The images to draw for the <svg> element SVG pictured at WIDTH x
HEIGHT px: a list of (image matrix opacity clip below element), where
MATRIX maps the image's pixels to the picture's, CLIP (u0 v0 u1 v1) is
the part of the image shown, and BELOW is true when no shape is painted
before it."
  (let ((root (make-svg-text-style :matrix (svg-view-box-matrix svg width height)))
        (painted nil) (placements '()))
    (labels ((image (element style)
               (let ((placement (and (svg-ts-visible style)
                                     (svg-image-placement element (svg-ts-matrix style)
                                                          (svg-ts-opacity style) document))))
                 (when placement
                   (push (append placement (list (not painted) element)) placements))))
             (walk (element style depth)
               (let ((name (clairn/dom:element-local-name element)))
                 (unless (or (member name +svg-hidden-elements+ :test #'string=)
                             (> depth 64)
                             (equal (svg-property element "display") "none"))
                   (let ((style (svg-child-style element style)))
                     (when (and (string= name "svg") (not (eq element svg)))
                       ;; a nested <svg>: its x and y (as draw-svg-text)
                       (setf (svg-ts-matrix style)
                             (svg-multiply (svg-ts-matrix style)
                                           (list 1d0 0d0 0d0 1d0
                                                 (or (svg-length (clairn/dom:get-attribute
                                                                  element "x")
                                                                 16d0)
                                                     0d0)
                                                 (or (svg-length (clairn/dom:get-attribute
                                                                  element "y")
                                                                 16d0)
                                                     0d0)))))
                     (cond ((string= name "image") (image element style))
                           ((member name +svg-painted-elements+ :test #'string=)
                            (setf painted t))
                           ((member name '("svg" "g" "a" "switch") :test #'string=)
                            (clairn/dom:do-children (child element)
                              (when (clairn/dom:element-p child)
                                (walk child style (1+ depth)))))))))))
      (walk svg root 0))
    (nreverse placements)))

(defun svg-invert (matrix)
  "The inverse of MATRIX, or NIL when it has none."
  (destructuring-bind (a b c d e f) matrix
    (let ((det (- (* a d) (* b c))))
      (unless (< (abs det) 1d-12)
        (list (/ d det) (/ (- b) det) (/ (- c) det) (/ a det)
              (/ (- (* c f) (* d e)) det) (/ (- (* b e) (* a f)) det))))))

(defun svg-blend (data index a r g b)
  "Paint the color A R G B (not premultiplied) over pixel INDEX of DATA."
  (let* ((dst (aref data index))
         (da (ldb (byte 8 24) dst))
         (db (floor (* da (- 255 a)) 255))
         (oa (+ a db)))
    (when (plusp oa)
      (flet ((mix (s d) (min 255 (round (+ (* s a) (* d db)) oa))))
        (setf (aref data index)
              (logior (ash oa 24)
                      (ash (mix r (ldb (byte 8 16) dst)) 16)
                      (ash (mix g (ldb (byte 8 8) dst)) 8)
                      (mix b (ldb (byte 8 0) dst))))))))

(defun svg-draw-image (target picture matrix opacity clip &optional bounds)
  "Paint the part CLIP (u0 v0 u1 v1) of the image PICTURE over the image
TARGET through MATRIX (from PICTURE's pixels to TARGET's), with OPACITY,
inside the box BOUNDS (x0 y0 x1 y1) of TARGET when given.
Both hold #xAARRGGBB pixels (not premultiplied); PICTURE is sampled
bilinearly (and several times per pixel when it is made smaller)."
  (let ((inverse (svg-invert matrix))
        (data (clairn/platform:image-data target))
        (tw (clairn/platform:image-width target)) (th (clairn/platform:image-height target))
        (source (clairn/platform:image-data picture))
        (iw (clairn/platform:image-width picture)) (ih (clairn/platform:image-height picture))
        (alpha (max 0d0 (min 1d0 opacity))))
    (destructuring-bind (u0 v0 u1 v1) clip
      (when (and inverse (plusp alpha) (< u0 u1) (< v0 v1))
        (let* ((corners (mapcar (lambda (p)
                                  (destructuring-bind (u v) p
                                    (list (+ (* (first matrix) u) (* (third matrix) v)
                                             (fifth matrix))
                                          (+ (* (second matrix) u) (* (fourth matrix) v)
                                             (sixth matrix)))))
                                (list (list u0 v0) (list u1 v0) (list u0 v1) (list u1 v1))))
               (x0 (max 0 (floor (reduce #'min (mapcar #'first corners)))
                        (if bounds (round (first bounds)) 0)))
               (x1 (min tw (ceiling (reduce #'max (mapcar #'first corners)))
                        (if bounds (round (third bounds)) tw)))
               (y0 (max 0 (floor (reduce #'min (mapcar #'second corners)))
                        (if bounds (round (second bounds)) 0)))
               (y1 (min th (ceiling (reduce #'max (mapcar #'second corners)))
                        (if bounds (round (fourth bounds)) th)))
               ;; samples per pixel on each axis: more when the image is smaller
               (samples (max 1 (min 4 (ceiling (sqrt (abs (- (* (first inverse)
                                                                  (fourth inverse))
                                                               (* (second inverse)
                                                                  (third inverse))))))))))
          (destructuring-bind (a b c d e f) inverse
            (flet ((texel (x y)
                     (aref source (+ (* (max 0 (min (1- ih) y)) iw) (max 0 (min (1- iw) x))))))
              (loop for py from y0 below y1
                    do (loop for px from x0 below x1
                             do (let ((sa 0d0) (sr 0d0) (sg 0d0) (sb 0d0) (n 0))
                                  (dotimes (sy samples)
                                    (dotimes (sx samples)
                                      (let* ((qx (+ px (/ (+ sx 0.5d0) samples)))
                                             (qy (+ py (/ (+ sy 0.5d0) samples)))
                                             (u (+ (* a qx) (* c qy) e))
                                             (v (+ (* b qx) (* d qy) f)))
                                        (incf n)
                                        (when (and (<= u0 u) (< u u1) (<= v0 v) (< v v1))
                                          ;; bilinear, on premultiplied values
                                          (let* ((fu (- u 0.5d0)) (fv (- v 0.5d0))
                                                 (ix (floor fu)) (iy (floor fv))
                                                 (wx (- fu ix)) (wy (- fv iy)))
                                            (flet ((add (tx ty w)
                                                     (let* ((p (texel tx ty))
                                                            (pa (* w (ldb (byte 8 24) p))))
                                                       (incf sa pa)
                                                       (incf sr (* pa (ldb (byte 8 16) p)))
                                                       (incf sg (* pa (ldb (byte 8 8) p)))
                                                       (incf sb (* pa (ldb (byte 8 0) p))))))
                                              (add ix iy (* (- 1 wx) (- 1 wy)))
                                              (add (1+ ix) iy (* wx (- 1 wy)))
                                              (add ix (1+ iy) (* (- 1 wx) wy))
                                              (add (1+ ix) (1+ iy) (* wx wy))))))))
                                  (when (> sa 0d0)
                                    (svg-blend data (+ (* py tw) px)
                                               (min 255 (round (* alpha sa) n))
                                               (min 255 (round sr sa))
                                               (min 255 (round sg sa))
                                               (min 255 (round sb sa)))))))))))))
  target)

(defun draw-svg-images (image svg &optional document skip)
  "Draw the <image> elements of the <svg> element SVG on IMAGE, its
picture: under the picture those that come before every shape, over it
the others.  DOCUMENT resolves their URLs (NIL: only data: URLs).  The
elements in the list SKIP are left out (they are drawn already)."
  (when (and image (vectorp (clairn/platform:image-data image)))
    (let ((placements (remove-if (lambda (p) (member (sixth p) skip))
                                 (svg-image-placements svg (clairn/platform:image-width image)
                                                       (clairn/platform:image-height image)
                                                       document))))
      (when (some #'fifth placements)
        ;; the picture goes over the images below it
        (let* ((data (clairn/platform:image-data image))
               (under (clairn/platform:make-image
                       :width (clairn/platform:image-width image)
                       :height (clairn/platform:image-height image)
                       :data (make-array (length data) :element-type '(unsigned-byte 32)
                                                       :initial-element 0))))
          (dolist (p placements)
            (when (fifth p) (svg-draw-image under (first p) (second p) (third p) (fourth p))))
          (let ((below (clairn/platform:image-data under)))
            (dotimes (i (length data))
              (let ((p (aref data i)))
                (svg-blend below i (ldb (byte 8 24) p) (ldb (byte 8 16) p) (ldb (byte 8 8) p)
                           (ldb (byte 8 0) p))))
            (replace data below))))
      (dolist (p placements)
        (unless (fifth p) (svg-draw-image image (first p) (second p) (third p) (fourth p))))))
  image)

(defun svg-has-image-p (element)
  (and (clairn/dom:find-element
        element (lambda (e) (string= (clairn/dom:element-local-name e) "image")))
       t))

(defun add-svg-file-images (image octets)
  "IMAGE, decoded from the file OCTETS: when that is an SVG file with
<image> elements and the platform's rasterizer does not draw them, with
them drawn (only data: URLs: an SVG shown as an image loads nothing)."
  (when (and image (not (clairn/platform:svg-image-supported-p))
             (svg-file-with-p octets "<image"))
    (let ((svg (svg-file-element octets)))
      (when svg
        (draw-svg-images image svg))))
  image)

(defun svg-file-with-p (octets tag)
  "True when OCTETS look like an SVG file that contains TAG (\"<image\")."
  (let ((svg (map '(vector (unsigned-byte 8)) #'char-code "<svg"))
        (tag (map '(vector (unsigned-byte 8)) #'char-code tag)))
    (and (search-octets svg octets :end (min (length octets) 1024))
         (search-octets tag octets)
         t)))
