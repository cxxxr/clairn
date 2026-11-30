;;;; Which image an element shows (srcset, sizes, <picture>) and the SVG
;;;; text of an inline <svg> element.

(in-package :clairn.browser)

;;; ---- srcset and <picture>

(defvar *viewport-for-images* (cons 1280d0 720d0)
  "Width and height of the viewport, for media conditions and sizes.")

(defun parse-srcset (srcset)
  "The candidates of a srcset attribute: a list of (url kind . number),
KIND :x (pixel density) or :w (width)."
  (let ((result '()))
    (dolist (candidate (split-string srcset #\,) (nreverse result))
      (let ((parts (split-ascii-whitespace candidate)))
        (when parts
          (let* ((descriptor (or (second parts) "1x"))
                 (kind (cond ((string-suffix-p "w" descriptor) :w)
                             ((string-suffix-p "x" descriptor) :x)
                             (t nil)))
                 (number (handler-case (let ((*read-default-float-format* 'double-float))
                            (let ((n (read-from-string
                                      (subseq descriptor 0 (1- (length descriptor))))))
                              (and (realp n) n))) (error () nil))))
            (when (and kind number (plusp number))
              (push (list* (first parts) kind number) result))))))))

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

(defun best-srcset-candidate (srcset &optional sizes)
  "The URL of the candidate of SRCSET to use on a screen of density 1."
  (let ((candidates (parse-srcset srcset)))
    (cond
      ((null candidates) nil)
      ((eq (cadr (first candidates)) :w)
       ;; the narrowest image that is wide enough
       (let* ((wanted (sizes-width sizes))
              (sorted (sort (remove :x candidates :key #'cadr) #'< :key #'cddr))
              (enough (find-if (lambda (c) (>= (cddr c) (- wanted 0.5d0))) sorted)))
         (car (or enough (lastcar sorted)))))
      (t
       (let ((sorted (sort (copy-list candidates) #'< :key #'cddr)))
         (car (or (find-if (lambda (c) (>= (cddr c) 1)) sorted) (lastcar sorted))))))))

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
  "The URL (as written) of the image that the img ELEMENT shows."
  (multiple-value-bind (srcset sizes) (picture-source element)
    (or (and srcset (best-srcset-candidate srcset sizes))
        (let ((srcset (clairn.dom:get-attribute element "srcset")))
          (and srcset
               (best-srcset-candidate srcset (clairn.dom:get-attribute element "sizes"))))
        (clairn.dom:get-attribute element "src"))))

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

(defun svg-markup (element &optional width height)
  "The SVG text of the inline <svg> ELEMENT.  A <use> of an element of
the document is replaced by a copy of that element's content (rasterizers
do not see the rest of the document).  With WIDTH and HEIGHT, the root is
written WIDTH x HEIGHT px with its viewBox and preserveAspectRatio turned
into a transform, and so is every nested <svg> and <symbol> (rasterizers
stretch the picture to the size, and do not know nested viewports)."
  (let ((document (clairn.dom:node-document element))
        (viewport-width (or width 300)) (viewport-height (or height 150))
        ;; markers are written as groups of their content where they are
        ;; drawn (svg-image.lisp) when the rasterizer does not draw them
        (expand-markers (not (clairn.platform:svg-marker-supported-p)))
        (context nil))
    (with-output-to-string (out)
      (labels ((attributes (node &optional skip)
                 (dolist (a (clairn.dom:element-attributes node))
                   (unless (member (clairn.dom:attr-name a) skip :test #'string=)
                     (write-char #\Space out)
                     (write-string (clairn.dom:attr-name a) out)
                     (write-string "=\"" out)
                     (clairn.dom:escape-html-text (context-paint (clairn.dom:attr-value a))
                                                  out t)
                     (write-char #\" out))))
               (context-paint (value)
                 ;; context-fill and context-stroke in the content of a marker
                 (let ((v (and context (ascii-downcase (strip-ascii-whitespace value)))))
                   (cond ((null v) value)
                         ((string= v "context-fill") (first context))
                         ((string= v "context-stroke") (second context))
                         (t value))))
               (markers (node depth)
                 ;; the markers of the shape NODE, as groups beside it
                 (dolist (placement (svg-marker-placements node))
                   (destructuring-bind (marker matrix) placement
                     (let ((saved context))
                       (setf context (svg-context-paint node))
                       (write-svg-marker-group marker matrix out)
                       (clairn.dom:do-children (child marker) (emit child (1+ depth)))
                       (write-string "</g>" out)
                       (setf context saved)))))
               (number (node name)
                 (let ((v (clairn.dom:get-attribute node name)))
                   (and v (svg-viewport-length v 0))))
               (viewport (node view-box-node x y w h depth children)
                 ;; the content of NODE in a viewport of W x H at X, Y, as a
                 ;; group with the transform of the viewBox of VIEW-BOX-NODE
                 (let ((matrix (svg-viewport-matrix
                                (clairn.dom:get-attribute view-box-node "viewBox")
                                (clairn.dom:get-attribute view-box-node
                                                          "preserveAspectRatio")
                                w h)))
                   (write-svg-matrix (svg-multiply (list 1d0 0d0 0d0 1d0 x y)
                                                   (or matrix +svg-identity+))
                                     out)
                   (let ((saved-width viewport-width) (saved-height viewport-height))
                     (setf viewport-width w viewport-height h)
                     (dolist (child children) (emit child depth))
                     (setf viewport-width saved-width viewport-height saved-height))
                   (write-string "</g>" out)))
               (children (node)
                 (let ((list '()))
                   (clairn.dom:do-children (child node) (push child list))
                   (nreverse list)))
               (size (node name reference)
                 (let ((v (svg-viewport-length (clairn.dom:get-attribute node name) reference)))
                   (if (and v (>= v 0)) v reference)))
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
                           (symbol (string= target-name "symbol")))
                      (format out "<g transform=\"translate(~F ~F)\"" x y)
                      (dolist (name '("fill" "stroke" "class" "style"))
                        (let ((v (clairn.dom:get-attribute node name)))
                          (when v
                            (format out " ~A=\"" name)
                            (clairn.dom:escape-html-text v out t)
                            (write-char #\" out))))
                      (write-char #\> out)
                      (cond ((and symbol width)
                             ;; the symbol's viewBox maps it to the use's size
                             (viewport target target 0d0 0d0
                                       (size node "width" viewport-width)
                                       (size node "height" viewport-height)
                                       (1+ depth) (children target)))
                            (symbol
                             (clairn.dom:do-children (child target) (emit child (1+ depth))))
                            (t (emit target (1+ depth))))
                      (write-string "</g>" out)))
                   ((and width (> depth 0) (string= (clairn.dom:element-local-name node) "svg"))
                    ;; a nested <svg>: a group (its viewport is not clipped)
                    (write-string "<g" out)
                    (attributes node '("x" "y" "width" "height" "viewBox"
                                       "preserveAspectRatio" "xmlns" "xmlns:xlink"))
                    (write-char #\> out)
                    (viewport node node (or (number node "x") 0d0) (or (number node "y") 0d0)
                              (size node "width" viewport-width)
                              (size node "height" viewport-height)
                              (1+ depth) (children node))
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
                   (t
                    (let ((name (clairn.dom:element-local-name node)))
                      (write-char #\< out)
                      (write-string name out)
                      (attributes node)
                      (write-char #\> out)
                      (clairn.dom:do-children (child node) (emit child depth))
                      (format out "</~A>" name)
                      (when (and expand-markers (< depth 8))
                        (markers node depth)))))))
        (emit element 0)))))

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
