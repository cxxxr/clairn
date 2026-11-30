;;;; Which image an element shows (srcset, sizes, <picture>) and the SVG
;;;; text of an inline <svg> element.

(in-package :clairn.browser)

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
  (let ((clairn.css:*media-width* (car *viewport-for-images*))
        (clairn.css:*media-height* (cdr *viewport-for-images*))
        (clairn.css:*vw* (car *viewport-for-images*))
        (clairn.css:*vh* (cdr *viewport-for-images*)))
    (or (and sizes
             (dolist (entry (clairn.css:split-on-comma
                             (clairn.css:component-values-from-string sizes))
                            nil)
               (let* ((values (clairn.css:strip-ws entry))
                      (length-value (lastcar values))
                      (condition (butlast values))
                      (length (and length-value
                                   (clairn.css:parse-length length-value nil))))
                 (when (and length
                            (or (null (clairn.css:strip-ws condition))
                                (clairn.css:media-matches-p condition)))
                   (let ((px (clairn.css:compute-length length)))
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

(defun best-srcset-candidate (srcset &optional sizes src)
  "The URL of the candidate of SRCSET for the devicePixelRatio (the zoom of
the page), and its density (image px per CSS px); NIL when it has none.
As Chrome: the lowest density that is enough, else the highest."
  (let* ((candidates (srcset-candidate-densities srcset sizes src))
         (winner (or (find-if (lambda (c) (>= (cdr c) clairn.css:*device-pixel-ratio*))
                              candidates)
                     (lastcar candidates))))
    (and winner (values (car winner) (cdr winner)))))

(defun picture-source (element)
  "For an img in a <picture>: the srcset and sizes of the first <source>
that applies, or NIL."
  (let ((parent (clairn.dom:node-parent element)))
    (when (and (clairn.dom:element-p parent)
               (string= (clairn.dom:element-local-name parent) "picture"))
      (let ((clairn.css:*media-width* (car *viewport-for-images*))
            (clairn.css:*media-height* (cdr *viewport-for-images*)))
        (clairn.dom:do-children (child parent nil)
          (when (eq child element) (return nil))
          (when (and (clairn.dom:element-p child)
                     (string= (clairn.dom:element-local-name child) "source")
                     (clairn.dom:get-attribute child "srcset"))
            (let ((media (clairn.dom:get-attribute child "media"))
                  (type (clairn.dom:get-attribute child "type")))
              (when (and (or (null media)
                             (clairn.css:media-matches-p
                              (clairn.css:component-values-from-string media)))
                         (or (null type)
                             (member (ascii-downcase (strip-ascii-whitespace type))
                                     '("image/png" "image/jpeg" "image/gif" "image/webp"
                                       "image/svg+xml")
                                     :test #'string=)))
                (return (values (clairn.dom:get-attribute child "srcset")
                                (clairn.dom:get-attribute child "sizes")))))))))))

(defun element-image-source (element)
  "The URL (as written) of the image that the img ELEMENT shows, and its
density: image px per CSS px (of a srcset candidate)."
  (multiple-value-bind (srcset sizes) (picture-source element)
    (multiple-value-bind (url density)
        (if srcset
            (best-srcset-candidate srcset sizes)
            (let ((srcset (clairn.dom:get-attribute element "srcset")))
              (and srcset
                   (best-srcset-candidate srcset (clairn.dom:get-attribute element "sizes")
                                          (clairn.dom:get-attribute element "src")))))
      (if url
          (values url density)
          (values (clairn.dom:get-attribute element "src") 1d0)))))

;;; ---- inline SVG

(defun svg-use-target (document element)
  "The element that the <use> ELEMENT refers to in DOCUMENT, or NIL."
  (let ((href (or (clairn.dom:get-attribute element "href")
                  (clairn.dom:get-attribute element "xlink:href")
                  (let ((a (find "href" (clairn.dom:element-attributes element)
                                 :key #'clairn.dom:attr-local-name :test #'equal)))
                    (and a (clairn.dom:attr-value a))))))
    (and href (> (length href) 1) (char= (char href 0) #\#)
         (clairn.dom:get-element-by-id document (subseq href 1)))))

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

(defun svg-markup (element &optional width height (segment t))
  "The SVG text of the inline <svg> ELEMENT.  A <use> of an element of
the document is replaced by a copy of that element's content (rasterizers
do not see the rest of the document).  With WIDTH and HEIGHT, the root is
written WIDTH x HEIGHT px with its viewBox and preserveAspectRatio turned
into a transform, and so is every nested <svg> and <symbol> (rasterizers
stretch the picture to the size, and do not know nested viewports); the
content of such a viewport is clipped to it by a clip-path.

For a rasterizer without clip paths the picture is cut into segments in
painting order: the shapes outside every clipping viewport, and the shapes
of each viewport, in turn.  The second value is a vector of the segments,
each a list (CLIP SHAPES FILTER OVERLAYS): CLIP is the box (x0 y0 x1 y1)
in px of the picture to clip to (NIL: none), SHAPES the number of shapes,
and FILTER NIL or (FILTER-ELEMENT MATRIX) when the shapes are those of an
element with a filter that the rasterizer does not draw (svg-filter.lisp),
MATRIX mapping its user space to px.  For a clip-path or a mask the
rasterizer does not apply, FILTER is (:CLIP-SOURCE ID) or (:MASK-SOURCE
ID) for the segments of the content of the <clipPath> or <mask> (not
drawn: they make the mask), and (:CLIP ID), (:MASK ID) or (:ALPHA-MASK ID)
for those of the element it applies to.  OVERLAYS lists, in reverse order, what the
rasterizer does not draw and is drawn over the segment's shapes: (:IMAGE
ELEMENT MATRIX OPACITY) for an <image> (MATRIX maps the user space of
its parent to px, OPACITY is that of its ancestors), and (:TEXT ELEMENT
MATRIX OPACITY) for a <text> when the picture has images or the text is
clipped or masked (else the text is drawn over the picture).  With a
SEGMENT number, only the shapes of that segment are written."
  (let ((document (clairn.dom:node-document element))
        (viewport-width (or width 300)) (viewport-height (or height 150))
        ;; markers are written as groups of their content where they are
        ;; drawn (svg-image.lisp) when the rasterizer does not draw them
        (expand-markers (not (clairn.platform:svg-marker-supported-p)))
        (context nil)
        (matrix +svg-identity+)
        (segments (make-array 1 :adjustable t :fill-pointer 1
                                :initial-element (list nil 0 nil nil)))
        (current 0)
        (filters (not (clairn.platform:svg-filter-supported-p)))
        (filter nil)                    ; the (FILTER-ELEMENT MATRIX) around
        (clips (not (clairn.platform:svg-clip-supported-p)))
        (images (not (clairn.platform:svg-image-supported-p)))
        (texts (and (not (clairn.platform:svg-text-supported-p))
                    (not (clairn.platform:svg-image-supported-p))
                    (svg-has-image-p element)))
        (split nil)                     ; the next shape starts a segment
        (opacity 1d0)                   ; of the ancestors
        (clip-count 0)
        (hidden 0))                     ; > 0 inside a resource such as <defs>
    (values
     (with-output-to-string (stream)
      (let ((out stream))          ; (a sink while nothing is written)
       (labels ((attributes (node &optional skip)
                  ;; the transform as a matrix (it may come from CSS, which
                  ;; rasterizers do not read)
                  (unless (member "transform" skip :test #'string=)
                    (let ((transform (svg-element-transform
                                      node (list viewport-width viewport-height))))
                      (when transform
                        (format out " transform=\"matrix(~{~,6F~^ ~})\""
                                (mapcar (lambda (x) (coerce x 'double-float)) transform)))))
                  (dolist (a (clairn.dom:element-attributes node))
                    (unless (or (member (clairn.dom:attr-name a) skip :test #'string=)
                                (member (clairn.dom:attr-name a)
                                        '("style" "transform" "transform-origin" "transform-box")
                                        :test #'string=))
                      (write-char #\Space out)
                      (write-string (clairn.dom:attr-name a) out)
                      (write-string "=\"" out)
                      (clairn.dom:escape-html-text (context-paint (clairn.dom:attr-value a))
                                                   out t)
                      (write-char #\" out)))
                  ;; the style attribute last (it wins over the presentation
                  ;; attributes), with what the style sheets say (svg-paint.lisp)
                  (let ((style (svg-style-attribute-with-css node)))
                    (when style
                      (write-string " style=\"" out)
                      (clairn.dom:escape-html-text (context-paint style) out t)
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
                      (let ((saved context) (saved-matrix matrix))
                        (setf context (svg-context-paint node)
                              matrix (svg-multiply matrix local))
                        (write-svg-marker-group marker local out)
                        (flet ((content ()
                                 (clairn.dom:do-children (child marker)
                                   (emit child (1+ depth)))))
                          (if view
                              (destructuring-bind (x y w h) view
                                (clipped marker x y w h #'content))
                              (content)))
                        (write-string "</g>" out)
                        (setf context saved matrix saved-matrix)))))
                (number (node name)
                  (let ((v (clairn.dom:get-attribute node name)))
                    (and v (svg-viewport-length v 0))))
                (new-segment (clip)
                  (vector-push-extend (list clip 0 filter nil) segments)
                  (setf current (1- (fill-pointer segments))
                        split nil))
                (overlay-kind (name)
                  ;; :IMAGE or :TEXT when the element NAME is drawn over the
                  ;; segment
                  (cond ((plusp hidden) nil)
                        ((and images (string= name "image")) :image)
                        ((and (string= name "text")
                              (not (clairn.platform:svg-text-supported-p))
                              (if (and filter (not (keywordp (first filter))))
                                  nil   ; (draw-svg-text filters it)
                                  (or texts filter)))
                         :text)))
                (effect (node)
                  ;; (:CLIP, :MASK or :ALPHA-MASK, the <clipPath> or <mask>)
                  ;; of NODE
                  (let ((clip (svg-url-target document (svg-property node "clip-path")))
                        (mask (svg-url-target document (svg-property node "mask"))))
                    (cond ((and clip (string= (clairn.dom:element-local-name clip) "clipPath"))
                           (list :clip clip))
                          ((and mask (string= (clairn.dom:element-local-name mask) "mask"))
                           (list (if (equal (svg-property mask "mask-type") "alpha")
                                     :alpha-mask
                                     :mask)
                                 mask)))))
                (effect-space (node source)
                  ;; the matrix from the content of SOURCE (the <clipPath> or
                  ;; <mask> of NODE) to the user space of NODE's parent
                  (let* ((viewport (list viewport-width viewport-height))
                         (clip-path (string= (clairn.dom:element-local-name source) "clipPath"))
                         (units (clairn.dom:get-attribute
                                 source (if clip-path "clipPathUnits" "maskContentUnits")))
                         (box (and (equal units "objectBoundingBox")
                                   (handler-case
                                       (svg-bbox node viewport (make-svg-text-style
                                                                :viewport viewport))
                                     (error () nil)))))
                    (svg-multiply
                     (or (svg-element-transform node viewport) +svg-identity+)
                     (svg-multiply
                      (if box
                          (destructuring-bind (x0 y0 x1 y1) box
                            (list (- x1 x0) 0d0 0d0 (- y1 y0) x0 y0))
                          +svg-identity+)
                      (or (and clip-path (svg-element-transform source viewport))
                          +svg-identity+)))))
                (clipped (node x y w h thunk)
                  ;; THUNK writes the content of the viewport X, Y, W, H (in the
                  ;; current user space) of NODE, clipped to it unless NODE says
                  ;; overflow: visible
                  (if (or (not (svg-viewport-clips-p node)) (plusp hidden))
                      (funcall thunk)
                      (let* ((id (format nil "clairn-viewport-clip-~D" (incf clip-count)))
                             (outer (first (aref segments current)))
                             (clip (svg-intersect-rects
                                    outer (svg-transformed-rect matrix x y w h))))
                        (format out "<defs><clipPath id=\"~A\"><rect x=\"~F\" y=\"~F\" width=\"~F\" height=\"~F\"/></clipPath></defs><g clip-path=\"url(#~A)\">"
                                id (coerce x 'double-float) (coerce y 'double-float)
                                (coerce w 'double-float) (coerce h 'double-float) id)
                        (new-segment clip)
                        (funcall thunk)
                        (new-segment outer)
                        (write-string "</g>" out))))
                (viewport (node view-box-node x y w h depth children)
                  ;; the content of NODE in a viewport of W x H at X, Y, as a
                  ;; group with the transform of the viewBox of VIEW-BOX-NODE
                  (let ((local (svg-multiply (list 1d0 0d0 0d0 1d0
                                                   (coerce x 'double-float)
                                                   (coerce y 'double-float))
                                             (or (svg-viewport-matrix
                                                  (clairn.dom:get-attribute view-box-node
                                                                            "viewBox")
                                                  (clairn.dom:get-attribute
                                                   view-box-node "preserveAspectRatio")
                                                  w h)
                                                 +svg-identity+)))
                        (saved-matrix matrix)
                        (saved-width viewport-width) (saved-height viewport-height))
                    (write-svg-matrix local out)
                    (setf viewport-width w viewport-height h
                          matrix (svg-multiply matrix local))
                    (dolist (child children) (emit child depth))
                    (setf viewport-width saved-width viewport-height saved-height
                          matrix saved-matrix)
                    (write-string "</g>" out)))
                (children (node)
                  (let ((list '()))
                    (clairn.dom:do-children (child node) (push child list))
                    (nreverse list)))
                (size (node name reference)
                  (let ((v (svg-viewport-length (clairn.dom:get-attribute node name) reference)))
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
                    ((clairn.dom:text-p node)
                     (clairn.dom:escape-html-text (clairn.dom:text-data node) out))
                    ((not (clairn.dom:element-p node)))
                    ((and (string= (clairn.dom:element-local-name node) "use")
                          (< depth 8)
                          (svg-use-target document node))
                     (let* ((target (svg-use-target document node))
                            (x (or (number node "x") 0)) (y (or (number node "y") 0))
                            (target-name (clairn.dom:element-local-name target))
                            (symbol (string= target-name "symbol"))
                            (saved matrix) (saved-opacity opacity))
                       (setf opacity (* opacity (svg-own-opacity node)))
                       ;; its transform, then its x and y
                       (let ((local (svg-multiply
                                     (or (svg-element-transform
                                          node (list viewport-width viewport-height))
                                         +svg-identity+)
                                     (list 1d0 0d0 0d0 1d0
                                           (coerce x 'double-float) (coerce y 'double-float)))))
                         (format out "<g transform=\"matrix(~{~,6F~^ ~})\"" local)
                         (setf matrix (svg-multiply matrix local)))
                       (dolist (name '("fill" "stroke" "class" "style"))
                         (let ((v (if (string= name "style")
                                      (svg-style-attribute-with-css node)
                                      (clairn.dom:get-attribute node name))))
                           (when v
                             (format out " ~A=\"" name)
                             (clairn.dom:escape-html-text v out t)
                             (write-char #\" out))))
                       (write-char #\> out)
                       (cond ((and symbol width)
                              ;; the symbol's viewBox maps it to the use's size
                              (let ((w (size node "width" viewport-width))
                                    (h (size node "height" viewport-height)))
                                (clipped target 0d0 0d0 w h
                                         (lambda ()
                                           (viewport target target 0d0 0d0 w h
                                                     (1+ depth) (children target))))))
                             (symbol
                              (clairn.dom:do-children (child target) (emit child (1+ depth))))
                             (t (emit target (1+ depth))))
                       (setf matrix saved opacity saved-opacity)
                       (write-string "</g>" out)))
                    ((and width (> depth 0) (string= (clairn.dom:element-local-name node) "svg"))
                     ;; a nested <svg>: a group, clipped to its viewport
                     (write-string "<g" out)
                     (attributes node '("x" "y" "width" "height" "viewBox"
                                        "preserveAspectRatio" "xmlns" "xmlns:xlink"))
                     (write-char #\> out)
                     (let ((x (or (number node "x") 0d0)) (y (or (number node "y") 0d0))
                           (w (size node "width" viewport-width))
                           (h (size node "height" viewport-height))
                           (saved-opacity opacity))
                       (setf opacity (* opacity (svg-own-opacity node)))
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
                     (attributes node '("width" "height" "viewBox" "preserveAspectRatio" "xmlns"))
                     (format out " width=\"~D\" height=\"~D\">" (max 1 (round width))
                             (max 1 (round height)))
                     (viewport node node 0d0 0d0 width height (1+ depth) (children node))
                     (write-string "</svg>" out))
                    ((and expand-markers (string= (clairn.dom:element-local-name node) "marker")))
                    ((and filters (null filter) (zerop hidden) (< depth 8)
                          (svg-filter-target node))
                     ;; an element with a filter: its shapes in a segment of
                     ;; their own, filtered when it is put together
                     (let ((outer (first (aref segments current))))
                       (setf filter (list (svg-filter-target node)
                                          (svg-multiply
                                           matrix
                                           (or (svg-element-transform
                                                node (list viewport-width viewport-height))
                                               +svg-identity+))))
                       (new-segment outer)
                       (emit node depth)
                       (setf filter nil)
                       (new-segment outer)))
                    ((and clips (null filter) (zerop hidden) (< depth 8) (effect node))
                     ;; a clip-path or mask: the content of the <clipPath> or
                     ;; <mask> in segments of its own (written only for them),
                     ;; then NODE in segments that it masks
                     (destructuring-bind (kind source) (effect node)
                       (let ((outer (first (aref segments current)))
                             (id (incf clip-count))
                             (local (effect-space node source))
                             (saved-matrix matrix) (saved-out out))
                         (setf filter (list (if (eq kind :clip) :clip-source :mask-source) id))
                         (new-segment outer)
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
                         (clairn.dom:do-children (child source) (emit child (1+ depth)))
                         (setf matrix saved-matrix)
                         (write-string "</g>" out)
                         (setf out saved-out
                               filter (list kind id))
                         (new-segment outer)
                         (emit node depth)
                         (setf filter nil)
                         (new-segment outer))))
                    (t
                     (let* ((name (clairn.dom:element-local-name node))
                            (resource (member name +svg-hidden-elements+ :test #'string=))
                            (container (member name +svg-container-elements+ :test #'string=))
                            (overlay (and (< depth 8) (overlay-kind name)))
                            (shape (and (zerop hidden) (not resource) (not container)
                                        (not overlay))))
                       (when (and shape split)
                         (new-segment (first (aref segments current))))
                       (when shape
                         (incf (second (aref segments current))))
                       (when overlay
                         ;; drawn over the shapes so far; the next shape is
                         ;; drawn over it
                         (push (list overlay node matrix opacity)
                               (fourth (aref segments current)))
                         (setf split t))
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
                               (setf opacity (* opacity (svg-own-opacity node)))
                               (transformed node
                                            (lambda ()
                                              (clairn.dom:do-children (child node)
                                                (emit child depth))))
                               (setf opacity saved-opacity))
                             (clairn.dom:do-children (child node) (emit child depth)))
                         (when resource (decf hidden))
                         (format out "</~A>" name))
                       (when (and expand-markers shape (< depth 8))
                         ;; (their shapes are counted in the segment of NODE)
                         (markers node depth)))))))
         (emit element 0))))
     segments)))

(defun composite-pixels-clipped (destination source clip)
  "Draw the pixels of the image SOURCE (#xAARRGGBB, not premultiplied) over
DESTINATION, of the same size, inside the box CLIP (x0 y0 x1 y1, or NIL
for all of it)."
  (let* ((w (clairn.platform:image-width destination))
         (h (clairn.platform:image-height destination))
         (to (clairn.platform:image-data destination))
         (from (clairn.platform:image-data source))
         (x0 (if clip (max 0 (round (first clip))) 0))
         (y0 (if clip (max 0 (round (second clip))) 0))
         (x1 (if clip (min w (round (third clip))) w))
         (y1 (if clip (min h (round (fourth clip))) h)))
    (when (and (= w (clairn.platform:image-width source))
               (= h (clairn.platform:image-height source)))
      (loop for y from y0 below y1
            do (loop for x from x0 below x1
                     do (let* ((i (+ (* y w) x))
                               (s (aref from i))
                               (sa (ldb (byte 8 24) s)))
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
  (let ((data (clairn.platform:image-data layer))
        (source (and mask (clairn.platform:image-data mask))))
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

(defun svg-blank-image (width height)
  (clairn.platform:make-image
   :width (max 1 (round width)) :height (max 1 (round height))
   :data (make-array (* (max 1 (round width)) (max 1 (round height)))
                     :element-type '(unsigned-byte 32) :initial-element 0)))

(defun svg-segments-image (segments width height rasterize &optional overlay)
  "The picture of WIDTH x HEIGHT px made of the SEGMENTS of SVG-MARKUP:
each segment with shapes rasterized by the function RASTERIZE (called with
its number), its overlays drawn over it by the function OVERLAY (called
with the layer, the overlays in order and the segment's box) when given,
and drawn over the others, clipped to its box (or kept as the mask of the
segments of a clip-path or mask)."
  (let ((image (svg-blank-image width height))
        (masks '()))                    ; (id . image)
    (dotimes (i (length segments) image)
      (destructuring-bind (clip shapes &optional filter overlays) (aref segments i)
        (when (or (null clip)
                  (and (< (first clip) (third clip)) (< (second clip) (fourth clip))))
          (let ((layer (and (plusp shapes) (funcall rasterize i)))
                (kind (and filter (keywordp (first filter)) (first filter))))
            (when (and overlay overlays)
              (unless layer (setf layer (svg-blank-image width height)))
              (funcall overlay layer (reverse overlays) clip))
            (when layer
              (case kind
                ((:clip-source :mask-source)
                 (let ((mask (cdr (assoc (second filter) masks))))
                   (if mask
                       (composite-pixels-clipped mask layer clip)
                       (push (cons (second filter) layer) masks))))
                (t
                 (cond ((member kind '(:clip :mask :alpha-mask))
                        (svg-mask-layer layer (cdr (assoc (second filter) masks))
                                        (eq kind :mask)))
                       (filter
                        (setf layer (svg-apply-filter layer (first filter) (second filter)))))
                 (composite-pixels-clipped image layer clip))))))))))

(defun svg-symbol-view-box (element)
  "When the only content of the <svg> ELEMENT is a <use> of a <symbol>
with a viewBox (and the svg has none): that viewBox."
  (unless (clairn.dom:get-attribute element "viewBox")
    (let ((use (clairn.dom:find-element
                element (lambda (e) (string= (clairn.dom:element-local-name e) "use")))))
      (when use
        (let ((target (svg-use-target (clairn.dom:node-document element) use)))
          (and target (clairn.dom:get-attribute target "viewBox")))))))

(defun svg-file-element (octets)
  "The <svg> element of the SVG file in OCTETS, read by the HTML parser
(as an <svg> element in a body); NIL on failure."
  (handler-case (let* ((text (clairn.encoding:decode-utf8 octets))
          (start (search "<svg" text))
          (document (clairn.html:parse-html
                     (concat "<!DOCTYPE html><body>" (subseq text start)))))
     (clairn.dom:find-element
      document
      (lambda (e) (string= (clairn.dom:element-local-name e) "svg")))) (error () nil)))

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
  (search (map '(vector (unsigned-byte 8)) #'char-code string) octets :start2 start))

(defun svg-file-viewports-p (octets)
  "True when OCTETS may be an SVG file that SVG-FILE-VIEWPORTS-IMAGE draws."
  (and (not (clairn.platform:svg-clip-supported-p))
       (or (let ((first (svg-octets-search "<svg" octets)))
             (and first (svg-octets-search "<svg" octets :start (1+ first))))
           (svg-octets-search "<style" octets)
           (and (not (clairn.platform:svg-filter-supported-p))
                (svg-octets-search "filter" octets)))
       t))

(defun svg-file-viewports-image (octets)
  "When OCTETS is an SVG file with a nested <svg>, a <style> or a filter
that the platform's rasterizer does not know: its picture at its size,
with the content of each nested viewport clipped to it, the properties of
its style sheets written in style attributes and its filters applied
(SVG-SEGMENTS-IMAGE); else NIL."
  (when (svg-file-viewports-p octets)
    (handler-case
        (let* ((element (svg-file-element octets))
               (*svg-css-engine* (and element (svg-file-css-engine element))))
          (when (and element
                     (or *svg-css-engine*
                         (clairn.dom:find-element
                          element (lambda (e)
                                    (or (and (not (eq e element))
                                             (string= (clairn.dom:element-local-name e) "svg"))
                                        (and (not (clairn.platform:svg-filter-supported-p))
                                             (svg-filter-target e)))))))
            (let* ((view-box (svg-numbers (or (clairn.dom:get-attribute element "viewBox") "")))
                   (width (or (svg-length (clairn.dom:get-attribute element "width") 16d0)
                              (and (= (length view-box) 4) (third view-box))
                              300))
                   (height (or (svg-length (clairn.dom:get-attribute element "height") 16d0)
                               (and (= (length view-box) 4) (fourth view-box))
                               150)))
              (when (and (plusp width) (plusp height) (<= (* width height) 16000000))
                (flet ((rasterize (markup)
                         (clairn.platform:decode-svg
                          (string-to-utf8
                           ;; (the root needs its namespace again)
                           (if (search "xmlns=" markup :end2 (or (position #\> markup) 0))
                               markup
                               (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                                       (subseq markup 4))))
                          width height)))
                  (multiple-value-bind (markup segments) (svg-markup element width height)
                    (if (and (> (length segments) 1) (<= (length segments) 64))
                        (svg-segments-image segments width height
                                            (lambda (i)
                                              (rasterize (svg-markup element width height i))))
                        (rasterize markup))))))))
      (error () nil))))

(defun expand-svg-file (octets)
  "The SVG file in OCTETS with every <use> replaced by what it refers to,
and its markers written where they are drawn, when the platform's
rasterizer does not do that itself; else OCTETS."
  (let ((use (map '(vector (unsigned-byte 8)) #'char-code "<use"))
        (svg (map '(vector (unsigned-byte 8)) #'char-code "<svg")))
    (if (and (search svg octets :end2 (min (length octets) 1024))
             (or (and (not (clairn.platform:svg-use-supported-p)) (search use octets))
                 (and (not (clairn.platform:svg-marker-supported-p))
                      (search (map '(vector (unsigned-byte 8)) #'char-code "<marker")
                              octets))))
        (or (svg-file-with-uses-expanded octets) octets)
        octets)))
