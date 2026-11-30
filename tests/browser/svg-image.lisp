;;;; Tests of the markers and <image> elements of SVG pictures
;;;; (src/browser/svg-image.lisp).  On SBCL the rasterizer draws neither and
;;;; Clairn does; on clysm the host draws them (and the tests have no canvas).

(defpackage :clairn.svg-image.tests
  (:use :cl :clairn.test))

(in-package :clairn.svg-image.tests)

(defun rounded-vertices (data)
  (mapcar (lambda (v) (mapcar (lambda (x) (and x (round x))) v))
          (clairn.browser::svg-path-vertices data)))

(deftest svg-path-vertices-and-directions
  ;; (x y in out): the directions of the segments around each vertex
  (is-equal '((0 0 nil 0) (10 0 0 90) (10 10 90 nil))
            (rounded-vertices "M0 0 L10 0 L10 10"))
  ;; a closed subpath joins its first and last vertices
  (is-equal '((0 0 -135 0) (10 0 0 90) (10 10 90 -135) (0 0 -135 0))
            (rounded-vertices "M0 0 h10 v10 z"))
  ;; a curve leaves toward its first control point and arrives from its last
  (is-equal '((0 0 nil -90) (20 0 90 nil))
            (rounded-vertices "M0 0 C0 -10 20 -10 20 0"))
  ;; an arc (clockwise, from the left of a circle to its right)
  (is-equal '((0 0 nil -90) (20 0 90 nil))
            (rounded-vertices "M0 0 A10 10 0 0 1 20 0"))
  (is-equal 45 (round (clairn.browser::svg-bisect 0d0 90d0)))
  (is-equal 180 (round (clairn.browser::svg-bisect 170d0 -170d0))))

(defparameter +marked-line+
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"20\">
<marker id=\"m\" markerWidth=\"4\" markerHeight=\"4\" refX=\"0\" refY=\"2\" orient=\"auto\">
<rect width=\"4\" height=\"4\" fill=\"context-stroke\"/></marker>
<line x1=\"4\" y1=\"10\" x2=\"20\" y2=\"10\" stroke=\"blue\" stroke-width=\"2\" marker-end=\"url(#m)\"/>
</svg>")

(defun file-image (text)
  (let ((octets (clairn.util:string-to-utf8 text)))
    (clairn.browser::add-svg-file-images
     (clairn.platform:decode-image (clairn.browser::expand-svg-file octets))
     octets)))

(defun pixel (image x y)
  (aref (clairn.platform:image-data image) (+ (* y (clairn.platform:image-width image)) x)))

#-clysm
(deftest svg-marker-is-drawn-at-the-end-of-a-line
  (let ((image (file-image +marked-line+)))
    (is image)
    ;; the marker: 8 x 8 (stroke-width 2), from x = 20, centered on y = 10,
    ;; in the color of the stroke; nothing at the origin (where the content
    ;; of the <marker> element itself would be)
    (is-equal #xFF0000FF (pixel image 24 10))
    (is-equal #xFF0000FF (pixel image 26 7))
    (is-equal #xFF0000FF (pixel image 12 10))
    (is-equal 0 (ldb (byte 8 24) (pixel image 30 10)))
    (is-equal 0 (ldb (byte 8 24) (pixel image 1 1)))))

(defparameter +square+
  ;; a picture in a data: URL: red on the left half, green on the right
  "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='20' height='10'%3E%3Crect width='10' height='10' fill='red'/%3E%3Crect x='10' width='10' height='10' fill='%2300ff00'/%3E%3C/svg%3E")

(defun image-svg (attributes after)
  (format nil "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"40\">
<image href=\"~A\" ~A/>~A</svg>" +square+ attributes after))

#-clysm
(deftest svg-image-is-drawn
  (let ((image (file-image (image-svg "x=\"0\" y=\"0\" width=\"40\" height=\"20\"" ""))))
    (is image)
    (is-equal #xFFFF0000 (pixel image 5 5))
    (is-equal #xFF00FF00 (pixel image 35 15))
    (is-equal 0 (ldb (byte 8 24) (pixel image 20 30))))
  ;; preserveAspectRatio (xMidYMid meet): 40 x 20 centered in 40 x 40
  (let ((image (file-image (image-svg "width=\"40\" height=\"40\"" ""))))
    (is-equal 0 (ldb (byte 8 24) (pixel image 5 5)))
    (is-equal #xFFFF0000 (pixel image 5 15))
    (is-equal #xFF00FF00 (pixel image 35 25)))
  ;; slice: the middle of the picture fills the box
  (let ((image (file-image (image-svg "width=\"40\" height=\"40\" preserveAspectRatio=\"xMidYMid slice\""
                                      ""))))
    (is-equal #xFFFF0000 (pixel image 5 5))
    (is-equal #xFF00FF00 (pixel image 35 35)))
  ;; a transform, and no width or height: the picture's own size
  (let ((image (file-image (image-svg "transform=\"translate(10 20)\"" ""))))
    (is-equal 0 (ldb (byte 8 24) (pixel image 5 25)))
    (is-equal #xFFFF0000 (pixel image 12 25))
    (is-equal 0 (ldb (byte 8 24) (pixel image 12 15)))))

#-clysm
(deftest svg-shapes-after-an-image-are-drawn-over-it
  (let ((image (file-image (image-svg "width=\"40\" height=\"20\""
                                      "<rect x=\"0\" y=\"0\" width=\"4\" height=\"4\" fill=\"blue\"/>"))))
    (is-equal #xFF0000FF (pixel image 2 2))
    (is-equal #xFFFF0000 (pixel image 6 6))))

#-clysm
(deftest svg-image-of-an-svg-file-loads-only-data-urls
  ;; an SVG shown as an image loads nothing else
  (let ((svg (clairn.browser::svg-file-element
               (clairn.util:string-to-utf8
                "<svg xmlns=\"http://www.w3.org/2000/svg\"><image href=\"a.png\"/></svg>"))))
    (is-equal '() (clairn.browser::svg-image-urls svg nil))))
