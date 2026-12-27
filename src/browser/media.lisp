;;;; Which image an element shows (srcset, sizes, <picture>) and the SVG
;;;; text of an inline <svg> element.

(defpackage :clairn/browser/media
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:*svg-css-engine* #:*svg-root-box* #:*viewport-for-images*
                #:element-image-source #:expand-svg-file #:svg-css-mask #:svg-element-image
                #:svg-file-document #:svg-file-proportions #:svg-file-target #:svg-file-viewports-image #:svg-has-image-p #:svg-markup #:svg-multiply
                #:svg-octets-search #:svg-scale-clip #:svg-segments-affordable-p
                #:svg-segments-image)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/encoding)
  (:import-from :clairn/html)
  (:import-from :clairn/platform)
  (:import-from :clairn/url)
  (:export #:*svg-use-style* #:+svg-hidden-elements+ #:composite-pixels-clipped #:svg-blank-image
           #:svg-bounding-fraction #:svg-file-element #:svg-resource-markup #:svg-symbol-view-box
           #:svg-transformed-rect #:svg-use-target #:svg-viewport-length)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; svg-text.lisp, svg-image.lisp, svg-paint.lisp, svg-filter.lisp, svg-geometry.lisp
  ;; (which import them from here).
  (:export #:+svg-identity+ #:make-svg-text-style #:svg-apply-filter #:svg-attribute-value
           #:svg-bbox #:svg-context-paint #:svg-element-transform #:svg-file-css-engine
           #:svg-filter-target #:svg-image-data-url #:svg-length #:svg-marker-placements
           #:svg-numbers #:svg-own-opacity #:svg-property #:svg-root-style
           #:svg-style-attribute-with-css #:svg-url-target #:svg-viewport-matrix
           #:write-svg-marker-group))
(in-package :clairn/browser/media)

;;; ---- srcset and <picture>

(defvar *viewport-for-images* (cons 1280d0 720d0)
  "Width and height of the viewport, for media conditions and sizes.")

(defun parse-srcset (srcset)
  "The candidates of a srcset attribute: a list of (url kind . number),
KIND :x (pixel density) or :w (width).  As the HTML standard: a URL runs to
whitespace (a data: URL keeps its commas), less the commas that end it."
  (let ((result '()) (i 0) (n (length srcset)))
    (loop
      (loop while (and (< i n) (or (ascii-whitespace-p (char srcset i))
                                   (char= (char srcset i) #\,)))
            do (incf i))
      (when (>= i n) (return (nreverse result)))
      (let* ((start i)
             (end (progn (loop while (and (< i n) (not (ascii-whitespace-p (char srcset i))))
                               do (incf i))
                         i))
             (url-end (or (position #\, srcset :start start :end end
                                                 :from-end t :test-not #'char=)
                          start))
             (descriptors
               (if (< (1+ url-end) end)
                   '()                  ; (the URL ended with a comma)
                   (let ((d-start i))
                     (loop while (and (< i n) (char/= (char srcset i) #\,)) do (incf i))
                     (split-ascii-whitespace (subseq srcset d-start i)))))
             (url (subseq srcset start (min end (1+ url-end))))
             (descriptor (or (first descriptors) "1x")))
        (when (and (plusp (length url)) (plusp (length descriptor)))
          (let ((kind (cond ((string-suffix-p "w" descriptor) :w)
                            ((string-suffix-p "x" descriptor) :x)
                            (t nil)))
                (number (handler-case (let ((*read-default-float-format* 'double-float))
                                        (let ((n (read-from-string
                                                  (subseq descriptor 0 (1- (length descriptor))))))
                                          (and (realp n) n)))
                          (error () nil))))
            (when (and kind number (plusp number))
              (push (list* url kind number) result))))))))

(defun sizes-width (sizes)
  "The px that a sizes attribute gives for the current viewport."
  (let ((clairn/css:*media-width* (car *viewport-for-images*))
        (clairn/css:*media-height* (cdr *viewport-for-images*))
        (clairn/css:*vw* (car *viewport-for-images*))
        (clairn/css:*vh* (cdr *viewport-for-images*)))
    (or (and sizes
             (dolist (entry (clairn/css:split-on-comma
                             (clairn/css:component-values-from-string sizes))
                            nil)
               (let* ((values (clairn/css:strip-ws entry))
                      (length-value (lastcar values))
                      (condition (butlast values))
                      (length (and length-value
                                   (clairn/css:parse-length length-value nil))))
                 (when (and length
                            (or (null (clairn/css:strip-ws condition))
                                (clairn/css:media-matches-p condition)))
                   (let ((px (clairn/css:compute-length length)))
                     (when (realp px) (return (coerce px 'double-float))))))))
        (car *viewport-for-images*))))

(defun srcset-candidate-densities (srcset sizes src)
  "The candidates of SRCSET as (url . density), sorted by density, as the
HTML standard makes the source set: a width descriptor's density is its
width over the width SIZES gives; SRC (the src attribute of the img, or
NIL) is the 1x candidate when there is none and no width descriptor."
  (let* ((candidates (parse-srcset srcset))
         (widths (find :w candidates :key #'cadr))
         (wanted (and widths (max 1d-6 (sizes-width sizes))))
         (result '()))
    (dolist (c candidates)
      ;; (as Chrome: with width descriptors, those with x are dropped)
      (unless (and widths (eq (cadr c) :x))
        (let ((density (if (eq (cadr c) :w) (/ (cddr c) wanted) (coerce (cddr c) 'double-float))))
          ;; (a density given twice: the first)
          (unless (find density result :key #'cdr :test #'=)
            (push (cons (car c) density) result)))))
    (when (and src (plusp (length (strip-ascii-whitespace src))) (not widths)
               (not (find 1d0 result :key #'cdr :test #'=)))
      (push (cons src 1d0) result))
    (stable-sort (nreverse result) #'< :key #'cdr)))

(defun best-srcset-candidate (srcset &optional sizes src loaded-p)
  "The URL of the candidate of SRCSET for the devicePixelRatio (the zoom of
the page), and its density (image px per CSS px); NIL when it has none.
As Chrome: the lowest density that is enough, else the highest; but a
higher density whose image is loaded already (the function LOADED-P of a
URL as written is true) is kept: the image is not made worse (#179)."
  (let* ((candidates (srcset-candidate-densities srcset sizes src))
         (winner (or (find-if (lambda (c) (>= (cdr c) clairn/css:*device-pixel-ratio*))
                              candidates)
                     (lastcar candidates))))
    (when (and winner loaded-p)
      (let ((loaded (find-if (lambda (c)
                               (and (> (cdr c) (cdr winner)) (funcall loaded-p (car c))))
                             candidates :from-end t)))
        (when loaded (setf winner loaded))))
    (and winner (values (car winner) (cdr winner)))))

(defun picture-source (element)
  "For an img in a <picture>: the srcset and sizes of the first <source>
that applies, or NIL."
  (let ((parent (clairn/dom:node-parent element)))
    (when (and (clairn/dom:element-p parent)
               (string= (clairn/dom:element-local-name parent) "picture"))
      (let ((clairn/css:*media-width* (car *viewport-for-images*))
            (clairn/css:*media-height* (cdr *viewport-for-images*)))
        (clairn/dom:do-children (child parent nil)
          (when (eq child element) (return nil))
          (when (and (clairn/dom:element-p child)
                     (string= (clairn/dom:element-local-name child) "source")
                     (clairn/dom:get-attribute child "srcset"))
            (let ((media (clairn/dom:get-attribute child "media"))
                  (type (clairn/dom:get-attribute child "type")))
              (when (and (or (null media)
                             (clairn/css:media-matches-p
                              (clairn/css:component-values-from-string media)))
                         (or (null type)
                             (member (ascii-downcase (strip-ascii-whitespace type))
                                     '("image/png" "image/jpeg" "image/gif" "image/webp"
                                       "image/svg+xml")
                                     :test #'string=)))
                (return (values (clairn/dom:get-attribute child "srcset")
                                (clairn/dom:get-attribute child "sizes")))))))))))

(defun element-image-source (element &optional loaded-p)
  "The URL (as written) of the image that the img ELEMENT shows, and its
density: image px per CSS px (of a srcset candidate).  LOADED-P: as for
BEST-SRCSET-CANDIDATE."
  (multiple-value-bind (srcset sizes) (picture-source element)
    (multiple-value-bind (url density)
        (if srcset
            (best-srcset-candidate srcset sizes nil loaded-p)
            (let ((srcset (clairn/dom:get-attribute element "srcset")))
              (and srcset
                   (best-srcset-candidate srcset (clairn/dom:get-attribute element "sizes")
                                          (clairn/dom:get-attribute element "src")
                                          loaded-p))))
      (if url
          (values url density)
          (values (clairn/dom:get-attribute element "src") 1d0)))))

;;; ---- inline SVG

(defvar *svg-use-style* nil
  "While the element of another SVG file that a <use> refers to is written:
the computed style of the <use>.")

(defun svg-use-target (element)
  "The element that the <use> ELEMENT refers to, in its document or in
another SVG file (of the same origin, loaded with the images); or NIL."
  (let ((href (or (clairn/dom:get-attribute element "href")
                  (clairn/dom:get-attribute element "xlink:href")
                  (let ((a (find "href" (clairn/dom:element-attributes element)
                                 :key #'clairn/dom:attr-local-name :test #'equal)))
                    (and a (clairn/dom:attr-value a))))))
    (cond ((or (null href) (< (length href) 2)) nil)
          ((char= (char href 0) #\#)
           (clairn/dom:get-element-by-id (clairn/dom:node-document element) (subseq href 1)))
          (t (svg-file-target element href)))))

(defun svg-viewport-length (string reference)
  "The SVG length STRING in px, where a percentage is of REFERENCE; NIL
when it is missing or invalid."
  (when string
    (let ((string (strip-ascii-whitespace string)))
      (if (and (plusp (length string)) (char= (char string (1- (length string))) #\%))
          (let ((n (first (svg-numbers (subseq string 0 (1- (length string)))))))
            (and n (* n reference 1/100)))
          (svg-length string 16d0)))))

(defun write-svg-matrix (matrix out)
  (format out "<g transform=\"matrix(~{~,6F~^ ~})\">"
          (mapcar (lambda (x) (coerce x 'double-float)) matrix)))

(defparameter +svg-hidden-elements+
  '("defs" "clipPath" "mask" "symbol" "pattern" "marker" "linearGradient" "radialGradient"
    "filter" "title" "desc" "metadata" "style" "script" "foreignObject")
  "The elements that are not drawn where they are (resources, metadata).")

(defparameter +svg-container-elements+ '("svg" "g" "a" "switch")
  "The elements whose children SVG-MARKUP writes one by one.")

(defun svg-viewport-clips-p (element)
  "True when the viewport of the nested <svg> or <symbol> ELEMENT clips its
content (overflow: hidden by the UA style sheet; visible and auto do not)."
  (not (member (ascii-downcase (or (svg-property element "overflow") ""))
               '("visible" "auto") :test #'string=)))

(defun svg-transformed-rect (matrix x y w h)
  "The bounding box (x0 y0 x1 y1) of the rectangle X, Y, W, H mapped by MATRIX."
  (destructuring-bind (a b c d e f) matrix
    (let ((xs '()) (ys '()))
      (dolist (corner (list (cons x y) (cons (+ x w) y) (cons x (+ y h))
                            (cons (+ x w) (+ y h))))
        (push (+ (* a (car corner)) (* c (cdr corner)) e) xs)
        (push (+ (* b (car corner)) (* d (cdr corner)) f) ys))
      (list (reduce #'min xs) (reduce #'min ys) (reduce #'max xs) (reduce #'max ys)))))

(defun svg-intersect-rects (r s)
  "The intersection of the boxes (x0 y0 x1 y1) R and S; NIL stands for no clip."
  (cond ((null r) s)
        ((null s) r)
        (t (list (max (first r) (first s)) (max (second r) (second s))
                 (min (third r) (third s)) (min (fourth r) (fourth s))))))

;;; ---- clips of the segments: a box (x0 y0 x1 y1) in px, or a convex
;;; polygon (:polygon (x . y) ...) when the box is rotated or skewed

(defun svg-axis-aligned-p (matrix)
  (and (< (abs (second matrix)) 1d-9) (< (abs (third matrix)) 1d-9)))

(defun svg-transformed-clip (matrix x y w h)
  "The clip of the rectangle X, Y, W, H mapped by MATRIX: its box when
MATRIX keeps it aligned to the axes, else the polygon of its corners."
  (if (svg-axis-aligned-p matrix)
      (svg-transformed-rect matrix x y w h)
      (destructuring-bind (a b c d e f) matrix
        (cons :polygon
              (loop for (px . py) in (list (cons x y) (cons (+ x w) y)
                                           (cons (+ x w) (+ y h)) (cons x (+ y h)))
                    collect (cons (+ (* a px) (* c py) e) (+ (* b px) (* d py) f)))))))

(defun svg-clip-polygon-p (clip)
  (and (consp clip) (eq (first clip) :polygon)))

(defun svg-clip-points (clip)
  (if (svg-clip-polygon-p clip)
      (rest clip)
      (destructuring-bind (x0 y0 x1 y1) clip
        (list (cons x0 y0) (cons x1 y0) (cons x1 y1) (cons x0 y1)))))

(defun svg-clip-box (clip)
  "The box (x0 y0 x1 y1) around CLIP (NIL for NIL)."
  (if (svg-clip-polygon-p clip)
      (let ((points (rest clip)))
        (if points
            (list (reduce #'min points :key #'car) (reduce #'min points :key #'cdr)
                  (reduce #'max points :key #'car) (reduce #'max points :key #'cdr))
            (list 0 0 0 0)))
      clip))

(defun svg-polygon-area (points)
  "Twice the signed area of the polygon POINTS."
  (let ((sum 0))
    (loop for (p . rest) on points
          for q = (or (first rest) (first points))
          do (incf sum (- (* (car p) (cdr q)) (* (car q) (cdr p)))))
    sum))

(defun svg-clip-empty-p (clip)
  (and clip
       (if (svg-clip-polygon-p clip)
           (or (< (length (rest clip)) 3) (< (abs (svg-polygon-area (rest clip))) 1d-6))
           (not (and (< (first clip) (third clip)) (< (second clip) (fourth clip)))))))

(defun svg-cut-polygon (subject clipper)
  "The polygon SUBJECT cut to the convex polygon CLIPPER (Sutherland and
Hodgman)."
  (let ((sign (if (minusp (svg-polygon-area clipper)) -1 1))
        (output subject))
    (loop for (p . rest) on clipper
          for q = (or (first rest) (first clipper))
          while output
          do (let ((input output))
               (setf output '())
               (flet ((side (point)
                        (* sign (- (* (- (car q) (car p)) (- (cdr point) (cdr p)))
                                   (* (- (cdr q) (cdr p)) (- (car point) (car p))))))
                      (meet (s e se ee)
                        (let ((k (/ se (- se ee))))
                          (cons (+ (car s) (* k (- (car e) (car s))))
                                (+ (cdr s) (* k (- (cdr e) (cdr s))))))))
                 (let ((s (car (last input))))
                   (dolist (e input)
                     (let ((se (side s)) (ee (side e)))
                       (cond ((>= ee 0)
                              (when (< se 0) (push (meet s e se ee) output))
                              (push e output))
                             ((>= se 0) (push (meet s e se ee) output))))
                     (setf s e))))
               (setf output (nreverse output))))
    output))

(defun svg-intersect-clips (r s)
  "The intersection of the clips R and S; NIL stands for no clip."
  (cond ((null r) s)
        ((null s) r)
        ((or (svg-clip-empty-p r) (svg-clip-empty-p s)) (list 0 0 0 0))
        ((not (or (svg-clip-polygon-p r) (svg-clip-polygon-p s))) (svg-intersect-rects r s))
        (t (cons :polygon (svg-cut-polygon (svg-clip-points r) (svg-clip-points s))))))

(defun svg-scale-clip (clip k)
  (cond ((null clip) nil)
        ((svg-clip-polygon-p clip)
         (cons :polygon (mapcar (lambda (p) (cons (* (car p) k) (* (cdr p) k))) (rest clip))))
        (t (mapcar (lambda (v) (* v k)) clip))))

(defun svg-clip-edges (clip)
  "The edges of the polygon CLIP as (nx ny c): the distance of a point
(x y) inside it from the edge is nx x + ny y + c."
  (let* ((points (rest clip))
         (sign (if (minusp (svg-polygon-area points)) -1d0 1d0))
         (edges '()))
    (loop for (p . rest) on points
          for q = (or (first rest) (first points))
          do (let* ((dx (- (car q) (car p))) (dy (- (cdr q) (cdr p)))
                    (len (sqrt (+ (* dx dx) (* dy dy)))))
               (when (> len 1d-9)
                 (let ((nx (/ (* sign (- dy)) len)) (ny (/ (* sign dx) len)))
                   (push (list nx ny (- (+ (* nx (car p)) (* ny (cdr p))))) edges)))))
    edges))

;;; ---- the SVG text for the rasterizer

(defun svg-markup (element &optional width height (segment t))
  "The SVG text of the inline <svg> ELEMENT.  A <use> of an element of
the document is replaced by a copy of that element's content (rasterizers
do not see the rest of the document).  With WIDTH and HEIGHT, the root is
written WIDTH x HEIGHT px with its viewBox and preserveAspectRatio turned
into a transform, and so is every nested <svg> and <symbol> (rasterizers
stretch the picture to the size, and do not know nested viewports); the
content of such a viewport is clipped to it by a clip-path.

For a rasterizer without clip paths the picture is cut into segments in
painting order.  The second value is a vector of the segments, each a
list (CLIP SHAPES OP OVERLAYS).  CLIP is the clip in px (SVG-INTERSECT-
CLIPS; NIL: none).  OP is NIL for a segment of SHAPES shapes, drawn on
the layer it is in, clipped; (:PUSH) starts a layer, and (:POP . EFFECTS)
ends it: EFFECTS, in order, are (:FILTER FILTER-ELEMENT MATRIX) for a
filter the rasterizer does not draw (svg-filter.lisp; MATRIX maps the
user space of the element to px), (:CLIP ID), (:MASK ID) or (:ALPHA-MASK
ID) for a clip-path or mask, (:OPACITY O) for the opacity of a group, and
(:STORE ID) for the layer of the content of a <clipPath> or <mask>, kept
(clipped to CLIP: the mask's region) as the mask ID instead of drawn.
The layer is drawn on the one under it clipped to CLIP.  OVERLAYS lists,
in reverse order, what the rasterizer does not draw and is drawn over the
segment's shapes: (:IMAGE ELEMENT MATRIX OPACITY) for an <image> (MATRIX
maps the user space of its parent to px, OPACITY is that of the element
and its ancestors in the layer), and (:TEXT ELEMENT MATRIX OPACITY PATH
VIEWPORT) for a <text> in a layer or a clip, or when the picture has
images: PATH lists the elements it inherits from, outermost first, and
VIEWPORT is the size (w h) of its viewport.  The third value lists the
other texts, as overlays, in order: they are drawn over the picture.
With a SEGMENT number, only the shapes of that segment are written."
  (let ((viewport-width (or width 300)) (viewport-height (or height 150))
        ;; markers are written as groups of their content where they are
        ;; drawn (svg-image.lisp) when the rasterizer does not draw them
        (expand-markers (not (clairn/platform:svg-marker-supported-p)))
        (context nil)
        (matrix +svg-identity+)
        (segments (make-array 1 :adjustable t :fill-pointer 1
                                :initial-element (list nil 0 nil nil)))
        (current 0)
        (area nil)                      ; the clip of the shapes now
        (filters (not (clairn/platform:svg-filter-supported-p)))
        (clips (not (clairn/platform:svg-clip-supported-p)))
        (images (not (clairn/platform:svg-image-supported-p)))
        (draw-texts (not (clairn/platform:svg-text-supported-p)))
        (texts (and (not (clairn/platform:svg-text-supported-p))
                    (not (clairn/platform:svg-image-supported-p))
                    (svg-has-image-p element)))
        (late '())                      ; the texts drawn over the picture
        (split nil)                     ; the next shape starts a segment
        (opacity 1d0)                   ; of the ancestors in the layer
        (layers 0)                      ; the layers around
        (layered '())                   ; the elements whose layer is open
        (path '())                      ; the elements around, innermost first
        (clip-count 0)
        (hidden 0))                     ; > 0 inside a resource such as <defs>
    (values
     (with-output-to-string (stream)
      (let ((out stream))          ; (a sink while nothing is written)
       (labels ((own-opacity (node)
                  ;; (a layer applies the opacity of its element)
                  (if (member node layered) 1d0 (svg-own-opacity node)))
                (style-attribute (node)
                  (let ((style (svg-style-attribute-with-css node)))
                    (when (and width (eq node element))
                      ;; the root: what its content inherits (its box is
                      ;; Clairn's)
                      (setf style (svg-root-style style)))
                    (cond ((not (member node layered)) style)
                          (style (concat style ";opacity:1"))
                          (t "opacity:1"))))
                (attributes (node &optional skip)
                  ;; the transform as a matrix (it may come from CSS, which
                  ;; rasterizers do not read)
                  (unless (member "transform" skip :test #'string=)
                    (let ((transform (svg-element-transform
                                      node (list viewport-width viewport-height))))
                      (when transform
                        (format out " transform=\"matrix(~{~,6F~^ ~})\""
                                (mapcar (lambda (x) (coerce x 'double-float)) transform)))))
                  (dolist (a (clairn/dom:element-attributes node))
                    (unless (or (member (clairn/dom:attr-name a) skip :test #'string=)
                                (member (clairn/dom:attr-name a)
                                        '("style" "transform" "transform-origin" "transform-box")
                                        :test #'string=)
                                (and (string= (clairn/dom:attr-name a) "opacity")
                                     (member node layered)))
                      (write-char #\Space out)
                      (write-string (clairn/dom:attr-name a) out)
                      (write-string "=\"" out)
                      (clairn/dom:escape-html-text
                       (if (and (not images)
                                (string= (clairn/dom:element-local-name node) "image")
                                (member (clairn/dom:attr-name a) '("href" "xlink:href")
                                        :test #'string=))
                           ;; the rasterizer reads only the markup: the
                           ;; picture as a data: URL
                           (or (svg-image-data-url node (clairn/dom:node-document node)) "")
                           (context-paint (svg-attribute-value node a)))
                       out t)
                      (write-char #\" out)))
                  ;; the style attribute last (it wins over the presentation
                  ;; attributes), with what the style sheets say (svg-paint.lisp)
                  (let ((style (style-attribute node)))
                    (when style
                      (write-string " style=\"" out)
                      (clairn/dom:escape-html-text (context-paint style) out t)
                      (write-char #\" out))))
                (context-paint (value)
                  ;; context-fill and context-stroke in the content of a marker
                  (let ((v (and context (ascii-downcase (strip-ascii-whitespace value)))))
                    (cond ((null v) value)
                          ((string= v "context-fill") (first context))
                          ((string= v "context-stroke") (second context))
                          (t value))))
                (markers (node depth)
                  ;; the markers of the shape NODE, as groups beside it,
                  ;; their content clipped to the marker's viewport
                  (dolist (placement (svg-marker-placements node))
                    (destructuring-bind (marker local view) placement
                      (let ((saved context) (saved-matrix matrix) (saved-path path))
                        (setf context (svg-context-paint node)
                              matrix (svg-multiply matrix local)
                              ;; (its content inherits from the marker)
                              path (let ((chain '()))
                                     (do ((e marker (clairn/dom:parent-element e)))
                                         ((or (null e) (eq e element))
                                          (nreverse (if e (cons e chain) chain)))
                                       (push e chain))))
                        (write-svg-marker-group marker local out)
                        (flet ((content ()
                                 (clairn/dom:do-children (child marker)
                                   (emit child (1+ depth)))))
                          (if view
                              (destructuring-bind (x y w h) view
                                (clipped marker x y w h #'content))
                              (content)))
                        (write-string "</g>" out)
                        (setf context saved matrix saved-matrix path saved-path)))))
                (number (node name)
                  (let ((v (clairn/dom:get-attribute node name)))
                    (and v (svg-viewport-length v 0))))
                (new-segment (clip &optional op)
                  ;; (an empty segment of shapes is used again)
                  (let ((s (aref segments current)))
                    (if (and (null (third s)) (zerop (second s)) (null (fourth s)))
                        (setf (first s) clip (third s) op)
                        (progn (vector-push-extend (list clip 0 op nil) segments)
                               (setf current (1- (fill-pointer segments))))))
                  (setf split nil))
                (plain ()
                  ;; the segment of shapes that the next shape or overlay is in
                  (let ((s (aref segments current)))
                    (when (or split (third s) (not (eq (first s) area)))
                      (new-segment area))))
                (overlay-kind (name)
                  ;; :IMAGE or :TEXT when the element NAME is drawn over the
                  ;; segment; :LATE for a text drawn over the picture
                  (cond ((plusp hidden) nil)
                        ((and images (string= name "image")) :image)
                        ((and draw-texts (string= name "text"))
                         (if (or texts area (plusp layers)) :text :late))))
                (effect (node)
                  ;; (:CLIP, :MASK or :ALPHA-MASK, the <clipPath> or <mask>)
                  ;; of NODE
                  (let* ((document (clairn/dom:node-document node))
                         (clip (svg-url-target document (svg-property node "clip-path")))
                         (mask (svg-url-target document (svg-property node "mask"))))
                    (cond ((and clip (string= (clairn/dom:element-local-name clip) "clipPath"))
                           (list :clip clip))
                          ((and mask (string= (clairn/dom:element-local-name mask) "mask"))
                           (list (if (equal (svg-property mask "mask-type") "alpha")
                                     :alpha-mask
                                     :mask)
                                 mask)))))
                (bbox (node)
                  (let ((viewport (list viewport-width viewport-height)))
                    (handler-case
                        (svg-bbox node viewport (make-svg-text-style :viewport viewport))
                      (error () nil))))
                (effect-space (node source)
                  ;; the matrix from the content of SOURCE (the <clipPath> or
                  ;; <mask> of NODE) to the user space of NODE's parent
                  (let* ((viewport (list viewport-width viewport-height))
                         (clip-path (string= (clairn/dom:element-local-name source) "clipPath"))
                         (units (clairn/dom:get-attribute
                                 source (if clip-path "clipPathUnits" "maskContentUnits")))
                         (box (and (equal units "objectBoundingBox") (bbox node))))
                    (svg-multiply
                     (or (svg-element-transform node viewport) +svg-identity+)
                     (svg-multiply
                      (if box
                          (destructuring-bind (x0 y0 x1 y1) box
                            (list (- x1 x0) 0d0 0d0 (- y1 y0) x0 y0))
                          +svg-identity+)
                      (or (and clip-path (svg-element-transform source viewport))
                          +svg-identity+)))))
                (mask-region (node source)
                  ;; the region of the <mask> SOURCE of NODE in px (a clip),
                  ;; or NIL
                  (let* ((user (equal (clairn/dom:get-attribute source "maskUnits")
                                      "userSpaceOnUse"))
                         (box (and (not user) (bbox node)))
                         (local (svg-multiply
                                 matrix
                                 (or (svg-element-transform
                                      node (list viewport-width viewport-height))
                                     +svg-identity+))))
                    (flet ((value (name default reference origin)
                             (let ((v (clairn/dom:get-attribute source name)))
                               (+ origin
                                  (or (if user
                                          (svg-viewport-length v reference)
                                          (and v (svg-bounding-fraction v reference)))
                                      (* default reference))))))
                      (cond
                        (user
                         (svg-transformed-clip
                          local
                          (value "x" -1/10 viewport-width 0) (value "y" -1/10 viewport-height 0)
                          (value "width" 12/10 viewport-width 0)
                          (value "height" 12/10 viewport-height 0)))
                        (box
                         (destructuring-bind (x0 y0 x1 y1) box
                           (let ((bw (- x1 x0)) (bh (- y1 y0)))
                             (svg-transformed-clip
                              local (value "x" -1/10 bw x0) (value "y" -1/10 bh y0)
                              (value "width" 12/10 bw 0) (value "height" 12/10 bh 0)))))))))
                (painted-count (node)
                  ;; how many elements NODE paints, up to 2
                  (let ((count 0)
                        (root (if (string= (clairn/dom:element-local-name node) "use")
                                  (svg-use-target node)
                                  node)))
                    (when root
                      (clairn/dom:find-element
                       root (lambda (e)
                              (and (member (clairn/dom:element-local-name e)
                                           '("path" "rect" "circle" "ellipse" "line" "polyline"
                                             "polygon" "text" "use" "image")
                                           :test #'string=)
                                   (>= (incf count) 2)))))
                    count))
                (layer-p (node depth)
                  ;; NODE is drawn on a layer of its own: for a filter, a
                  ;; clip-path or mask, or the opacity of a group (which
                  ;; the rasterizer gives each shape)
                  (let ((name (clairn/dom:element-local-name node)))
                    (and clips (< 0 depth 8) (zerop hidden)
                         (not (member node layered))
                         (not (member name +svg-hidden-elements+ :test #'string=))
                         (or (and filters (svg-filter-target node))
                             (effect node)
                             (and (< (svg-own-opacity node) 1)
                                  (or (member name +svg-container-elements+ :test #'string=)
                                      (string= name "use"))
                                  (>= (painted-count node) 2))))))
                (layer (node depth)
                  ;; NODE on a layer: the content of its <clipPath> or <mask>
                  ;; first, kept as the mask; then NODE, and its effects
                  (let ((filter (and filters (svg-filter-target node)))
                        (own (svg-own-opacity node))
                        (saved-area area) (saved-opacity opacity)
                        (effects '()))
                    (when (effect node)
                      (destructuring-bind (kind source) (effect node)
                        (let ((id (incf clip-count))
                              (local (effect-space node source))
                              (saved-matrix matrix) (saved-out out) (saved-path path))
                          (new-segment area '(:push))
                          (incf layers)
                          (setf opacity 1d0)
                          ;; (written only for its own segments)
                          (unless (integerp segment)
                            (setf out (make-broadcast-stream)))
                          (format out "<g transform=\"matrix(~{~,6F~^ ~})\"~A>"
                                  (mapcar (lambda (x) (coerce x 'double-float)) local)
                                  (if (eq kind :clip)
                                      (format nil " fill=\"#fff\" stroke=\"none\" fill-rule=\"~A\""
                                              (if (equal (svg-property source "clip-rule")
                                                         "evenodd")
                                                  "evenodd" "nonzero"))
                                      ""))
                          (setf matrix (svg-multiply matrix local))
                          (push source path)
                          (clairn/dom:do-children (child source) (emit child (1+ depth)))
                          (setf matrix saved-matrix path saved-path)
                          (write-string "</g>" out)
                          (setf out saved-out opacity saved-opacity)
                          (decf layers)
                          (new-segment (if (eq kind :clip)
                                           area
                                           (svg-intersect-clips area (mask-region node source)))
                                       (list :pop (list :store id)))
                          (setf effects (list (list kind id))))))
                    ;; (in order: the filter, the clip or mask, the opacity)
                    (when filter
                      (push (list :filter filter
                                  (svg-multiply matrix
                                                (or (svg-element-transform
                                                     node (list viewport-width viewport-height))
                                                    +svg-identity+)))
                            effects))
                    (when (< own 1)
                      (setf effects (append effects (list (list :opacity own)))))
                    (new-segment area '(:push))
                    (incf layers)
                    (push node layered)
                    (setf opacity 1d0)
                    (emit node depth)
                    (pop layered)
                    (setf opacity saved-opacity area saved-area)
                    (decf layers)
                    (new-segment area (cons :pop effects))))
                (clipped (node x y w h thunk)
                  ;; THUNK writes the content of the viewport X, Y, W, H (in the
                  ;; current user space) of NODE, clipped to it unless NODE says
                  ;; overflow: visible
                  (if (or (not (svg-viewport-clips-p node)) (plusp hidden))
                      (funcall thunk)
                      (let ((id (format nil "clairn-viewport-clip-~D" (incf clip-count)))
                            (saved area))
                        (format out "<defs><clipPath id=\"~A\"><rect x=\"~F\" y=\"~F\" width=\"~F\" height=\"~F\"/></clipPath></defs><g clip-path=\"url(#~A)\">"
                                id (coerce x 'double-float) (coerce y 'double-float)
                                (coerce w 'double-float) (coerce h 'double-float) id)
                        (setf area (svg-intersect-clips saved
                                                        (svg-transformed-clip matrix x y w h)))
                        (funcall thunk)
                        (setf area saved)
                        (write-string "</g>" out))))
                (viewport (node view-box-node x y w h depth children)
                  ;; the content of NODE in a viewport of W x H at X, Y, as a
                  ;; group with the transform of the viewBox of VIEW-BOX-NODE,
                  ;; whose size the percentages of the content are of
                  (let* ((view-box (clairn/dom:get-attribute view-box-node "viewBox"))
                         (view (svg-viewport-matrix
                                view-box
                                (clairn/dom:get-attribute view-box-node "preserveAspectRatio")
                                w h))
                         (local (svg-multiply (list 1d0 0d0 0d0 1d0
                                                    (coerce x 'double-float)
                                                    (coerce y 'double-float))
                                              (or view +svg-identity+)))
                         (saved-matrix matrix)
                         (saved-width viewport-width) (saved-height viewport-height))
                    (write-svg-matrix local out)
                    (destructuring-bind (content-width content-height)
                        (if view (cddr (svg-numbers view-box)) (list w h))
                      (setf viewport-width content-width viewport-height content-height))
                    (setf matrix (svg-multiply matrix local))
                    (dolist (child children) (emit child depth))
                    (setf viewport-width saved-width viewport-height saved-height
                          matrix saved-matrix)
                    (write-string "</g>" out)))
                (children (node)
                  (let ((list '()))
                    (clairn/dom:do-children (child node) (push child list))
                    (nreverse list)))
                (size (node name reference)
                  (let ((v (svg-viewport-length (clairn/dom:get-attribute node name) reference)))
                    (if (and v (>= v 0)) v reference)))
                (transformed (node thunk)
                  ;; THUNK, with the transform of NODE applied to MATRIX
                  (let ((transform (svg-element-transform
                                    node (list viewport-width viewport-height)))
                        (saved matrix))
                    (when transform
                      (setf matrix (svg-multiply matrix transform)))
                    (funcall thunk)
                    (setf matrix saved)))
                (emit (node depth)
                  (cond
                    ((clairn/dom:text-p node)
                     (clairn/dom:escape-html-text (clairn/dom:text-data node) out))
                    ((not (clairn/dom:element-p node)))
                    ((layer-p node depth) (layer node depth))
                    (t
                     (push node path)
                     (emit-element node depth)
                     (pop path))))
                (symbol-group (symbol function)
                  ;; a <symbol> is a nested <svg>: what it draws (written by
                  ;; FUNCTION) inherits its properties
                  (let ((saved opacity))
                    (setf opacity (* opacity (own-opacity symbol)))
                    (write-string "<g" out)
                    (attributes symbol '("id" "x" "y" "width" "height" "viewBox"
                                         "preserveAspectRatio" "xmlns" "xmlns:xlink"))
                    (write-char #\> out)
                    (funcall function)
                    (write-string "</g>" out)
                    (setf opacity saved)))
                (emit-element (node depth)
                  (cond
                    ((and (string= (clairn/dom:element-local-name node) "use")
                          (< depth 8)
                          (svg-use-target node))
                     (let* ((target (svg-use-target node))
                            (*svg-use-style* (or (clairn/dom:element-style node)
                                                 *svg-use-style*))
                            (x (or (number node "x") 0)) (y (or (number node "y") 0))
                            (target-name (clairn/dom:element-local-name target))
                            (symbol (string= target-name "symbol"))
                            (saved matrix) (saved-opacity opacity))
                       (setf opacity (* opacity (own-opacity node)))
                       ;; its transform, then its x and y
                       (let ((local (svg-multiply
                                     (or (svg-element-transform
                                          node (list viewport-width viewport-height))
                                         +svg-identity+)
                                     (list 1d0 0d0 0d0 1d0
                                           (coerce x 'double-float) (coerce y 'double-float)))))
                         (format out "<g transform=\"matrix(~{~,6F~^ ~})\"" local)
                         (setf matrix (svg-multiply matrix local)))
                       (dolist (name '("fill" "stroke" "opacity" "class" "style"))
                         (let ((v (cond ((string= name "style") (style-attribute node))
                                        ((and (string= name "opacity") (member node layered))
                                         nil)
                                        (t (clairn/dom:get-attribute node name)))))
                           (when v
                             (format out " ~A=\"" name)
                             (clairn/dom:escape-html-text v out t)
                             (write-char #\" out))))
                       (write-char #\> out)
                       ;; (in another file: its resources come along)
                       (unless (eq (clairn/dom:node-document target)
                                   (clairn/dom:node-document node))
                         (dolist (resource (svg-file-resources target))
                           (emit resource (1+ depth))))
                       (cond ((and symbol width)
                              ;; the symbol's viewBox maps it to the use's size
                              (let ((w (size node "width" viewport-width))
                                    (h (size node "height" viewport-height)))
                                (push target path)
                                (symbol-group
                                 target
                                 (lambda ()
                                   (clipped target 0d0 0d0 w h
                                            (lambda ()
                                              (viewport target target 0d0 0d0 w h
                                                        (1+ depth) (children target))))))
                                (pop path)))
                             (symbol
                              (push target path)
                              (symbol-group
                               target
                               (lambda ()
                                 (clairn/dom:do-children (child target)
                                   (emit child (1+ depth)))))
                              (pop path))
                             (t (emit target (1+ depth))))
                       (setf matrix saved opacity saved-opacity)
                       (write-string "</g>" out)))
                    ((and width (> depth 0) (string= (clairn/dom:element-local-name node) "svg"))
                     ;; a nested <svg>: a group, clipped to its viewport
                     (write-string "<g" out)
                     (attributes node '("x" "y" "width" "height" "viewBox"
                                        "preserveAspectRatio" "xmlns" "xmlns:xlink"))
                     (write-char #\> out)
                     (let* ((x (or (number node "x") 0d0)) (y (or (number node "y") 0d0))
                            ;; (the size that a <use> gives wins)
                            (around (or (second path) node))
                            (use (and (string= (clairn/dom:element-local-name around) "use")
                                      around))
                            (w (size (if (and use (number use "width")) use node)
                                     "width" viewport-width))
                            (h (size (if (and use (number use "height")) use node)
                                     "height" viewport-height))
                            (saved-opacity opacity))
                       (setf opacity (* opacity (own-opacity node)))
                       (transformed
                        node
                        (lambda ()
                          (clipped node x y w h
                                   (lambda ()
                                     (viewport node node x y w h (1+ depth)
                                               (children node))))))
                       (setf opacity saved-opacity))
                     (write-string "</g>" out))
                    ((and width (= depth 0))
                     ;; the root at its size
                     (write-string "<svg" out)
                     (attributes node (if *svg-root-box*
                                          '("width" "height" "viewBox" "preserveAspectRatio"
                                            "xmlns" "opacity")
                                          '("width" "height" "viewBox" "preserveAspectRatio"
                                            "xmlns")))
                     (format out " width=\"~D\" height=\"~D\">" (max 1 (round width))
                             (max 1 (round height)))
                     (viewport node node 0d0 0d0 width height (1+ depth) (children node))
                     (write-string "</svg>" out))
                    ((and expand-markers (string= (clairn/dom:element-local-name node) "marker")))
                    (t
                     (let* ((name (clairn/dom:element-local-name node))
                            (resource (member name +svg-hidden-elements+ :test #'string=))
                            (container (member name +svg-container-elements+ :test #'string=))
                            (kind (and (< depth 8) (overlay-kind name)))
                            (overlay (and (member kind '(:image :text)) kind))
                            (shape (and (zerop hidden) (not resource) (not container)
                                        (not kind))))
                       (when shape
                         (plain)
                         (incf (second (aref segments current))))
                       (when kind
                         (let ((record (list kind node matrix (* opacity (own-opacity node))
                                             (reverse (rest path))
                                             (list viewport-width viewport-height))))
                           (if overlay
                               ;; drawn over the shapes so far; the next shape
                               ;; is drawn over it
                               (progn
                                 (plain)
                                 (push (if (eq overlay :image) (subseq record 0 4) record)
                                       (fourth (aref segments current)))
                                 (setf split t))
                               (push record late))))
                       (when (or (not shape) (eq segment t) (eql segment current))
                         ;; the rasterizer draws the content of a <clipPath>,
                         ;; <mask>, <marker>... where it is: it is written as
                         ;; <defs> (whose gradients it still reads)
                         (when (and resource
                                    (not (member name '("linearGradient" "radialGradient")
                                                 :test #'string=)))
                           (setf name "defs"))
                         (write-char #\< out)
                         (write-string name out)
                         (attributes node)
                         (write-char #\> out)
                         (when resource (incf hidden))
                         (if container
                             (let ((saved-opacity opacity))
                               (setf opacity (* opacity (own-opacity node)))
                               (transformed node
                                            (lambda ()
                                              (clairn/dom:do-children (child node)
                                                (emit child depth))))
                               (setf opacity saved-opacity))
                             (clairn/dom:do-children (child node) (emit child depth)))
                         (when resource (decf hidden))
                         (format out "</~A>" name))
                       (when (and expand-markers shape (< depth 8))
                         ;; (their shapes are counted in the segment of NODE)
                         (markers node depth)))))))
         (emit element 0))))
     segments
     (nreverse late))))

(defun svg-bounding-fraction (string reference)
  "The length STRING in objectBoundingBox units (a fraction or a
percentage) times REFERENCE, or NIL."
  (let* ((string (strip-ascii-whitespace string))
         (percent (and (plusp (length string))
                       (char= (char string (1- (length string))) #\%)))
         (n (first (svg-numbers (if percent (subseq string 0 (1- (length string))) string)))))
    (and n (* n reference (if percent 1/100 1)))))

(defun svg-segments-affordable-p (segments width height markup)
  "True when the picture of WIDTH x HEIGHT px is drawn in its SEGMENTS (of
SVG-MARKUP, whose text is MARKUP) at a cost near that of a few hundred
small rasterizations: each segment of shapes is rasterized on its own."
  (let ((rasterized (count-if (lambda (s) (and (null (third s)) (plusp (second s))))
                              segments))
        (layers (count-if (lambda (s) (eq (first (third s)) :push)) segments)))
    (and (or (> (length segments) 1) (first (aref segments 0)))
         (<= (+ (* rasterized (+ (* width height) (* 4 (length markup))))
                (* layers width height))
             60000000))))

(defun composite-pixels-clipped (destination source clip)
  "Draw the pixels of the image SOURCE (#xAARRGGBB, not premultiplied) over
DESTINATION, of the same size, inside the clip CLIP (a box x0 y0 x1 y1, a
polygon, or NIL for all of it)."
  (let* ((w (clairn/platform:image-width destination))
         (h (clairn/platform:image-height destination))
         (to (clairn/platform:image-data destination))
         (from (clairn/platform:image-data source))
         (polygon (svg-clip-polygon-p clip))
         (edges (and polygon (svg-clip-edges clip)))
         (box (svg-clip-box clip))
         (x0 (if box (max 0 (if polygon (floor (first box)) (round (first box)))) 0))
         (y0 (if box (max 0 (if polygon (floor (second box)) (round (second box)))) 0))
         (x1 (if box (min w (if polygon (ceiling (third box)) (round (third box)))) w))
         (y1 (if box (min h (if polygon (ceiling (fourth box)) (round (fourth box)))) h)))
    (when (and (= w (clairn/platform:image-width source))
               (= h (clairn/platform:image-height source)))
      (when (and polygon (< (length (rest clip)) 3))
        (return-from composite-pixels-clipped destination))
      (loop for y from y0 below y1
            do (loop for x from x0 below x1
                     do (let* ((i (+ (* y w) x))
                               (s (aref from i))
                               (sa (ldb (byte 8 24) s)))
                          (when (and edges (plusp sa))
                            ;; how much of the pixel is inside the polygon
                            (let ((cx (+ x 0.5d0)) (cy (+ y 0.5d0)) (inside 1d0))
                              (dolist (e edges)
                                (setf inside
                                      (min inside (+ 0.5d0 (* (first e) cx) (* (second e) cy)
                                                     (third e)))))
                              (setf sa (if (<= inside 0) 0 (round (* sa (min 1d0 inside)))))))
                          (cond
                            ((zerop sa))
                            ((= sa 255) (setf (aref to i) s))
                            (t
                             (let* ((d (aref to i))
                                    (da (floor (* (ldb (byte 8 24) d) (- 255 sa)) 255))
                                    (a (+ sa da)))
                               (flet ((channel (position)
                                        (floor (+ (* (ldb (byte 8 position) s) sa)
                                                  (* (ldb (byte 8 position) d) da))
                                               a)))
                                 (setf (aref to i)
                                       (logior (ash a 24) (ash (channel 16) 16)
                                               (ash (channel 8) 8) (channel 0))))))))))
      destination)))

(defun svg-mask-layer (layer mask luminance)
  "LAYER with the alpha of each pixel multiplied by that of the same
pixel of the image MASK (NIL: transparent), and by its luminance when
LUMINANCE is true (a <mask>; else a clip path)."
  (let ((data (clairn/platform:image-data layer))
        (source (and mask (clairn/platform:image-data mask))))
    (dotimes (i (length data) layer)
      (let* ((p (aref data i))
             (m (if (and source (< i (length source))) (aref source i) 0))
             (factor (if luminance
                         ;; sRGB luminance (as color-interpolation: sRGB)
                         (* (/ (ldb (byte 8 24) m) 255d0)
                            (/ (+ (* 0.2125d0 (ldb (byte 8 16) m))
                                  (* 0.7154d0 (ldb (byte 8 8) m))
                                  (* 0.0721d0 (ldb (byte 8 0) m)))
                               255d0))
                         (/ (ldb (byte 8 24) m) 255d0))))
        (setf (aref data i)
              (dpb (min 255 (round (* (ldb (byte 8 24) p) factor))) (byte 8 24) p))))))

(defun svg-fade-layer (layer opacity)
  "LAYER with the alpha of each pixel multiplied by OPACITY."
  (let ((data (clairn/platform:image-data layer)))
    (dotimes (i (length data) layer)
      (let ((p (aref data i)))
        (when (plusp (ldb (byte 8 24) p))
          (setf (aref data i)
                (dpb (round (* (ldb (byte 8 24) p) opacity)) (byte 8 24) p)))))))

(defun svg-blank-image (width height)
  (clairn/platform:make-image
   :width (max 1 (round width)) :height (max 1 (round height))
   :data (make-array (* (max 1 (round width)) (max 1 (round height)))
                     :element-type '(unsigned-byte 32) :initial-element 0)))

(defun svg-segments-image (segments width height rasterize &optional overlay)
  "The picture of WIDTH x HEIGHT px made of the SEGMENTS of SVG-MARKUP:
each segment with shapes rasterized by the function RASTERIZE (called with
its number), its overlays drawn over it by the function OVERLAY (called
with the layer, the overlays in order and the segment's clip) when given,
and drawn on the layer it is in, clipped; each layer with its effects
applied, drawn on the one under it (or kept as a mask)."
  (let ((stack (list (svg-blank-image width height)))
        (masks '()))                    ; (id . image)
    (dotimes (i (length segments) (car (last stack)))
      (destructuring-bind (clip shapes &optional op overlays) (aref segments i)
        (case (first op)
          (:push (push (svg-blank-image width height) stack))
          (:pop
           (let ((layer (if (rest stack) (pop stack) (svg-blank-image width height))))
             (dolist (effect (rest op))
               (case (first effect)
                 (:filter
                  (setf layer (svg-apply-filter layer (second effect) (third effect))))
                 ((:clip :mask :alpha-mask)
                  (svg-mask-layer layer (cdr (assoc (second effect) masks))
                                  (eq (first effect) :mask)))
                 (:opacity (svg-fade-layer layer (second effect)))
                 (:store
                  (let ((mask (svg-blank-image width height)))
                    (composite-pixels-clipped mask layer clip)
                    (push (cons (second effect) mask) masks)
                    (setf layer nil)))))
             (when layer
               (composite-pixels-clipped (first stack) layer clip))))
          (t
           (unless (svg-clip-empty-p clip)
             (let ((layer (and (plusp shapes) (funcall rasterize i))))
               (when (and overlay overlays)
                 (unless layer (setf layer (svg-blank-image width height)))
                 (funcall overlay layer (reverse overlays) (svg-clip-box clip)))
               (when layer
                 (composite-pixels-clipped (first stack) layer clip))))))))))

(defun svg-symbol-view-box (element)
  "When the only content of the <svg> ELEMENT is a <use> of a <symbol>
with a viewBox (and the svg has none): that viewBox."
  (unless (clairn/dom:get-attribute element "viewBox")
    (let ((use (clairn/dom:find-element
                element (lambda (e) (string= (clairn/dom:element-local-name e) "use")))))
      (when use
        (let ((target (svg-use-target use)))
          (and target (clairn/dom:get-attribute target "viewBox")))))))

(defun svg-file-element (octets)
  "The <svg> element of the SVG file in OCTETS, read by the HTML parser
(as an <svg> element in a body); NIL on failure."
  (handler-case (let* ((text (clairn/encoding:decode-utf8 octets))
          (start (search "<svg" text))
          (document (clairn/html:parse-html
                     (concat "<!DOCTYPE html><body>" (subseq text start)))))
     (clairn/dom:find-element
      document
      (lambda (e) (string= (clairn/dom:element-local-name e) "svg")))) (error () nil)))

(defun svg-file-document (octets url)
  "The document of the SVG file in OCTETS, from URL, for the <use>s of other
documents; NIL on failure.  Its style sheets apply to it alone
(SVG-CSS-DECLARATIONS)."
  (let ((svg (svg-file-element octets)))
    (when svg
      (let ((document (clairn/dom:node-document svg)))
        (setf (clairn/dom:document-url document) (clairn/url:parse-url url)
              (getf (clairn/dom:node-plist document) :svg-file) t
              (getf (clairn/dom:node-plist document) :svg-css-engine)
              (svg-file-css-engine svg))
        document))))

(defun svg-file-resources (element)
  "What the content of the SVG file of ELEMENT may refer to with url(#id)."
  (clairn/dom:find-elements
   (clairn/dom:node-document element)
   (lambda (e)
     (member (clairn/dom:element-local-name e)
             '("linearGradient" "radialGradient" "pattern" "clipPath" "mask" "filter" "marker")
             :test #'string=))))

(defun svg-file-with-uses-expanded (octets)
  "The SVG file in OCTETS written again with every <use> replaced; NIL on
failure."
  (handler-case (let ((element (svg-file-element octets)))
     (when element
       (let ((markup (svg-markup element)))
         (string-to-utf8
          ;; (the root needs its namespace again)
          (if (search "xmlns=" markup :end2 (or (position #\> markup) 0))
              markup
              (concat "<svg xmlns=\"http://www.w3.org/2000/svg\"" (subseq markup 4))))))) (error () nil)))

(defun svg-octets-search (string octets &key (start 0))
  (search-octets (map '(vector (unsigned-byte 8)) #'char-code string) octets :start start))

(defun svg-file-viewports-p (octets)
  "True when OCTETS may be an SVG file that SVG-FILE-VIEWPORTS-IMAGE draws."
  (and (not (clairn/platform:svg-clip-supported-p))
       (or (let ((first (svg-octets-search "<svg" octets)))
             (and first (svg-octets-search "<svg" octets :start (1+ first))))
           (svg-octets-search "<style" octets)
           (and (not (clairn/platform:svg-filter-supported-p))
                (svg-octets-search "filter" octets)))
       t))

(defun svg-file-size (element)
  "The width and height in px of the picture of the root ELEMENT of an SVG
file: its attributes, else the size of its viewBox, else 300 x 150."
  (let ((view-box (svg-numbers (or (clairn/dom:get-attribute element "viewBox") ""))))
    (values (or (svg-length (clairn/dom:get-attribute element "width") 16d0)
                (and (= (length view-box) 4) (third view-box))
                300)
            (or (svg-length (clairn/dom:get-attribute element "height") 16d0)
                (and (= (length view-box) 4) (fourth view-box))
                150))))

(defun svg-file-root (octets)
  "The root element of the SVG file in OCTETS, of which only the start tag
is read; or NIL."
  (let* ((start (svg-octets-search "<svg" octets))
         (end (and start (position (char-code #\>) octets :start start))))
    (and end (svg-file-element (subseq octets start (1+ end))))))

(defun svg-file-proportions (octets)
  "When the root element of the SVG file in OCTETS has a viewBox but lacks
a width or a height (or has it in percent): (values ratio width height),
those it lacks NIL.  Else NIL."
  (let* ((root (svg-file-root octets))
         (view-box (and root (svg-numbers (or (clairn/dom:get-attribute root "viewBox") ""))))
         (aspect (and root (clairn/dom:get-attribute root "preserveAspectRatio"))))
    (when (and (= (length view-box) 4) (plusp (third view-box)) (plusp (fourth view-box))
               (not (and aspect (search "none" aspect))))
      (flet ((given (name)
               (let ((value (clairn/dom:get-attribute root name)))
                 (and value (not (find #\% value)) (svg-length value 16d0)))))
        (let ((width (given "width")) (height (given "height")))
          (unless (and width height)
            (values (/ (coerce (third view-box) 'double-float) (fourth view-box))
                    width height)))))))

(defun svg-file-stretched-p (octets to-width to-height)
  "True when a rasterizer that stretches the viewBox of the SVG file in
OCTETS to TO-WIDTH x TO-HEIGHT px (NIL: its size) would distort it: they
are not of the same proportions."
  (let* ((root (svg-file-root octets))
         (view-box (and root (svg-numbers
                              (or (clairn/dom:get-attribute root "viewBox") "")))))
    (when (and (= (length view-box) 4) (plusp (third view-box)) (plusp (fourth view-box)))
      (multiple-value-bind (width height) (svg-file-size root)
        (let ((across (* (or to-width width) (fourth view-box)))
              (down (* (or to-height height) (third view-box))))
          (and (plusp across) (plusp down)
               (> (abs (- (/ across down) 1)) 1/50)))))))

(defun svg-scaled-segments (segments sx sy)
  "The SEGMENTS of SVG-MARKUP for its picture scaled by SX across and SY
down: their clips and the matrices of their filters and overlays too."
  (let ((scale (list sx 0d0 0d0 sy 0d0 0d0)))
    (map 'vector
         (lambda (segment)
           (destructuring-bind (clip shapes &optional op overlays) segment
             (list (cond ((null clip) nil)
                         ((svg-clip-polygon-p clip)
                          (cons :polygon (mapcar (lambda (p) (cons (* (car p) sx) (* (cdr p) sy)))
                                                 (rest clip))))
                         (t (list (* (first clip) sx) (* (second clip) sy)
                                  (* (third clip) sx) (* (fourth clip) sy))))
                   shapes
                   (if (eq (first op) :pop)
                       (cons :pop
                             (mapcar (lambda (e)
                                       (if (eq (first e) :filter)
                                           (list :filter (second e)
                                                 (svg-multiply scale (third e)))
                                           e))
                                     (rest op)))
                       op)
                   (mapcar (lambda (o)
                             (list* (first o) (second o) (svg-multiply scale (third o))
                                    (cdddr o)))
                           overlays))))
         segments)))

(defun svg-file-viewports-image (octets &optional to-width to-height)
  "When OCTETS is an SVG file with a nested <svg>, a <style> or a filter
that the platform's rasterizer does not know, or a viewBox that it would
distort (SVG-FILE-STRETCHED-P): its picture at its size (or
stretched to TO-WIDTH x TO-HEIGHT px, rasterized at that size), with the
content of each nested viewport clipped to it, the properties of its
style sheets written in style attributes and its filters applied
(SVG-SEGMENTS-IMAGE); :TOO-COSTLY when it is too costly to draw so at
TO-WIDTH x TO-HEIGHT (not at its size); else NIL."
  (let ((stretched (and (not (clairn/platform:svg-clip-supported-p))
                        (svg-file-stretched-p octets to-width to-height))))
    (when (or stretched (svg-file-viewports-p octets))
      (handler-case
          (let* ((element (svg-file-element octets))
                 (*svg-css-engine* (and element (svg-file-css-engine element))))
            (when (and element
                       (or *svg-css-engine* stretched
                           (clairn/dom:find-element
                            element (lambda (e)
                                      (or (and (not (eq e element))
                                               (string= (clairn/dom:element-local-name e) "svg"))
                                          (and (not (clairn/platform:svg-filter-supported-p))
                                               (svg-filter-target e)))))))
              (multiple-value-bind (width height)
                  ;; (the viewBox fitted in the size it is drawn at)
                  (if (and stretched to-width to-height)
                      (values to-width to-height)
                      (svg-file-size element))
                (setf to-width (or to-width width) to-height (or to-height height))
                (when (and (plusp width) (plusp height) (plusp to-width) (plusp to-height)
                           (<= (* to-width to-height) 16000000))
                  (flet ((rasterize (markup)
                           (clairn/platform:decode-svg
                            (string-to-utf8
                             ;; (the root needs its namespace again)
                             (if (search "xmlns=" markup :end2 (or (position #\> markup) 0))
                                 markup
                                 (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                                         (subseq markup 4))))
                            to-width to-height)))
                    ;; (the markup is of the picture at its size: the segments
                    ;; are scaled to the size it is rasterized at)
                    (multiple-value-bind (markup segments) (svg-markup element width height)
                      (cond ((svg-segments-affordable-p segments to-width to-height markup)
                             (svg-segments-image
                              (if (and (= to-width width) (= to-height height))
                                  segments
                                  (svg-scaled-segments segments
                                                       (/ to-width width) (/ to-height height)))
                              to-width to-height
                              (lambda (i)
                                (rasterize (svg-markup element width height i)))))
                            ((and (or (/= to-width width) (/= to-height height))
                                  (svg-segments-affordable-p segments width height markup))
                             ;; (too costly at that size: the picture at its
                             ;; size is drawn scaled)
                             :too-costly)
                            (t (rasterize markup)))))))))
        (error () nil)))))

(defun expand-svg-file (octets)
  "The SVG file in OCTETS with every <use> replaced by what it refers to,
and its markers written where they are drawn, when the platform's
rasterizer does not do that itself; else OCTETS."
  (let ((use (map '(vector (unsigned-byte 8)) #'char-code "<use"))
        (svg (map '(vector (unsigned-byte 8)) #'char-code "<svg")))
    (if (and (search-octets svg octets :end (min (length octets) 1024))
             (or (and (not (clairn/platform:svg-use-supported-p)) (search-octets use octets))
                 (and (not (clairn/platform:svg-marker-supported-p))
                      (search-octets (map '(vector (unsigned-byte 8)) #'char-code "<marker")
                                     octets))))
        (or (svg-file-with-uses-expanded octets) octets)
        octets)))

;;; ---- an SVG <mask> as the mask of a CSS box (mask-image: url(#id))

(defun svg-referenced-ids (node)
  "The ids that NODE and its descendants refer to by url(#id) or href=\"#id\"."
  (let ((ids '()))
    (flet ((scan (value)
             (let ((start 0))
               (loop
                 (let ((at (search "url(#" value :start2 start)))
                   (unless at (return))
                   (let* ((from (+ at 5))
                          (end (or (position-if (lambda (c) (find c ")\"' ")) value
                                                :start from)
                                   (length value))))
                     (pushnew (subseq value from end) ids :test #'string=)
                     (setf start end)))))))
      (clairn/dom:do-descendants (e node)
        (when (clairn/dom:element-p e)
          (dolist (a (clairn/dom:element-attributes e))
            (let ((name (clairn/dom:attr-name a)) (value (clairn/dom:attr-value a)))
              (if (and (member name '("href" "xlink:href") :test #'string=)
                       (string-prefix-p "#" value))
                  (pushnew (subseq value 1) ids :test #'string=)
                  (scan value))))))
      (when (clairn/dom:element-p node)
        (dolist (a (clairn/dom:element-attributes node))
          (scan (clairn/dom:attr-value a)))))
    ids))

(defun svg-resource-markup (element)
  "The markup of the SVG elements that ELEMENT refers to by url(#id) or
href (gradients, patterns...), and of those they refer to, to put in the
<defs> of an <svg> drawing ELEMENT's content alone."
  (let ((document (clairn/dom:node-document element))
        (queue (svg-referenced-ids element))
        (seen '()))
    (with-output-to-string (out)
      (loop while (and queue (< (length seen) 64))
            do (let* ((id (pop queue))
                      (target (and (not (member id seen :test #'string=))
                                   (clairn/dom:get-element-by-id document id))))
                 (push id seen)
                 (when (and target (not (eq target element))
                            (eq (clairn/dom:element-namespace target) :svg))
                   (write-string (clairn/dom:outer-html target) out)
                   (setf queue (append queue (svg-referenced-ids target)))))))))

(defvar *svg-mask-elements* (make-hash-table :test 'equal)
  "The markup of a <mask> made into an <svg> (SVG-CSS-MASK) -> its element.")

(defun svg-css-mask-markup (mask w h)
  "The <mask> MASK, for a W x H px box, as the text of an <svg> over the
mask's region, and that region in px from the corner of the box: (values
text x y width height).  The elements its content refers to (gradients,
patterns...) are copied into its <defs>."
  (let ((bounding (not (equal (clairn/dom:get-attribute mask "maskUnits") "userSpaceOnUse")))
        (content-bounding (equal (clairn/dom:get-attribute mask "maskContentUnits")
                                 "objectBoundingBox")))
    (flet ((region (name default reference)
             (let ((v (clairn/dom:get-attribute mask name)))
               (coerce (or (and v (if bounding
                                      (svg-bounding-fraction v reference)
                                      (svg-viewport-length v reference)))
                           (* default reference))
                       'double-float))))
      (let ((x (region "x" -1/10 w)) (y (region "y" -1/10 h))
            (rw (region "width" 12/10 w)) (rh (region "height" 12/10 h))
            (resources (svg-resource-markup mask)))
        (values
         (with-output-to-string (out)
           (format out "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~,3F\" height=\"~,3F\" viewBox=\"~,3F ~,3F ~,3F ~,3F\" preserveAspectRatio=\"none\"><defs>"
                   rw rh x y rw rh)
           (write-string resources out)
           (write-string "</defs><g" out)
           ;; the presentation attributes of the <mask> (its content
           ;; inherits them)
           (dolist (a (clairn/dom:element-attributes mask))
             (unless (member (clairn/dom:attr-name a)
                             '("id" "x" "y" "width" "height" "maskUnits" "maskContentUnits"
                               "transform" "class")
                             :test #'string=)
               (write-char #\Space out)
               (write-string (clairn/dom:attr-name a) out)
               (write-string "=\"" out)
               (clairn/dom:escape-html-text (clairn/dom:attr-value a) out t)
               (write-char #\" out)))
           (when content-bounding
             (format out " transform=\"matrix(~,6F 0 0 ~,6F 0 0)\"" w h))
           (write-string ">" out)
           (write-string (clairn/dom:inner-html mask) out)
           (write-string "</g></svg>" out))
         x y rw rh)))))

(defun svg-css-mask (element id w h style)
  "The SVG <mask> whose id is ID as the mask of ELEMENT, whose border box
is W x H px (STYLE: its style): clairn/paint:*svg-mask*."
  (let* ((document (clairn/dom:node-document element))
         (mask (and document (clairn/dom:get-element-by-id document id))))
    (when (and mask (eq (clairn/dom:element-namespace mask) :svg)
               (string= (clairn/dom:element-local-name mask) "mask"))
      (multiple-value-bind (text x y rw rh) (svg-css-mask-markup mask w h)
        (let ((type (let ((v (svg-property mask "mask-type")))
                      (if (and v (string= (ascii-downcase v) "alpha")) :alpha :luminance))))
          (if (or (<= rw 0) (<= rh 0))
              (values :transparent type x y 1d0 1d0)
              (let ((svg (or (gethash text *svg-mask-elements*)
                             (progn
                               (when (> (hash-table-count *svg-mask-elements*) 200)
                                 (clrhash *svg-mask-elements*))
                               (setf (gethash text *svg-mask-elements*)
                                     (svg-file-element (string-to-utf8 text)))))))
                (values (or (and svg (svg-element-image svg style rw rh)) :transparent)
                        type x y rw rh))))))))
