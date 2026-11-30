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

;;; ---- in an inline <svg> (drawn in segments with the shapes)

(defun page-pixel (browser x y)
  (logand #xffffff (clairn.browser.tests::window-pixel browser x y)))

(defun open-svg (content)
  ;; (the page is a data: URL: a "%" in it is written %25)
  (clairn.browser.tests::open-test-browser
   (format nil "<body style='margin:0'><svg width=200 height=100 style='display:block'>~{~A~^%25~}</svg>"
           (clairn.util:split-string content #\%))))

#-clysm
(deftest svg-marker-content-is-clipped-to-its-viewport
  ;; the content is clipped to markerWidth x markerHeight, inherits from
  ;; the marker's ancestors, and marker-end may come from a style sheet
  (let ((browser (open-svg "<style>.mk { marker-end: url(#m) }</style><g fill='#0000ff'><marker id=m markerWidth=10 markerHeight=10 refX=5 refY=5 markerUnits=userSpaceOnUse><circle cx=5 cy=5 r=9 /></marker></g><path class=mk d='M10 30 L50 30' stroke='#000' />")))
    (is-equal #x0000ff (page-pixel browser 52 33))
    (is-equal #xffffff (page-pixel browser 50 23))
    (is-equal #xffffff (page-pixel browser 57 30))))

#-clysm
(deftest svg-images-are-drawn-in-painting-order
  ;; an image between shapes is over the one before and under the one
  ;; after; an image after a text is over it
  (let ((browser (open-svg (format nil "<rect width=30 height=30 fill='#0000ff' /><image x=10 y=10 width=40 height=20 href=\"~A\" /><rect x=40 y=0 width=20 height=40 fill='#ffff00' /><text x=110 y=55 font-size=20>W</text><image x=105 y=30 width=45 height=30 preserveAspectRatio=none href=\"~A\" />"
                                   +square+ +square+))))
    (is-equal #x0000ff (page-pixel browser 5 5))
    (is-equal #xff0000 (page-pixel browser 20 15))
    (is-equal #xffff00 (page-pixel browser 45 15))
    (is-equal #xff0000 (page-pixel browser 115 48))
    (is-equal #xff0000 (page-pixel browser 120 45))))

#-clysm
(deftest svg-images-in-nested-viewports-and-uses
  ;; the viewBox of a nested <svg> scales the image; a <use> of an
  ;; <image> draws it
  (let ((browser (open-svg (format nil "<svg width=40 height=40 viewBox='0 0 20 20'><image width=10 height=5 href=\"~A\" /></svg><defs><image id=i width=20 height=10 href=\"~A\" /></defs><use href='#i' x=50 y=0 />"
                                   +square+ +square+))))
    (is-equal #xff0000 (page-pixel browser 5 5))
    (is-equal #x00ff00 (page-pixel browser 15 5))
    (is-equal #xffffff (page-pixel browser 25 5))
    (is-equal #xff0000 (page-pixel browser 55 5))
    (is-equal #x00ff00 (page-pixel browser 65 5))))

#-clysm
(deftest svg-clip-paths-and-masks-of-shapes-and-images
  (let ((browser (open-svg (format nil "<clipPath id=c><rect width=10 height=10 /></clipPath><clipPath id=b clipPathUnits=objectBoundingBox><rect width=0.5 height=1 /></clipPath><mask id=k><rect x=50 width=10 height=10 fill='#fff' /></mask><image width=40 height=20 clip-path='url(#c)' href=\"~A\" /><rect x=50 width=20 height=10 fill='#0000ff' mask='url(#k)' /><rect x=100 y=0 width=40 height=10 fill='#0000ff' clip-path='url(#b)' /><g clip-path='url(#c)' transform='translate(0 50)'><rect width=20 height=20 fill='#0000ff' /></g>"
                                   +square+))))
    (is-equal #xff0000 (page-pixel browser 5 5))
    (is-equal #xffffff (page-pixel browser 15 5))
    (is-equal #x0000ff (page-pixel browser 55 5))
    (is-equal #xffffff (page-pixel browser 65 5))
    (is-equal #x0000ff (page-pixel browser 115 5))
    (is-equal #xffffff (page-pixel browser 125 5))
    (is-equal #x0000ff (page-pixel browser 5 55))
    (is-equal #xffffff (page-pixel browser 15 55))))

#-clysm
(deftest svg-images-in-segments-on-zoomed-pages
  ;; at 200 %, the images between the shapes and the clips are scaled too
  (clairn.browser.tests::with-fresh-zooms
    (let ((browser (open-svg (format nil "<clipPath id=c><rect width=10 height=10 /></clipPath><rect width=30 height=30 fill='#0000ff' /><image x=10 y=10 width=40 height=20 href=\"~A\" /><rect x=40 y=0 width=20 height=40 fill='#ffff00' /><image width=40 height=20 clip-path='url(#c)' transform='translate(100 50)' href=\"~A\" />"
                                     +square+ +square+))))
      (dotimes (k 5) (clairn.browser.tests::press-key browser :+ :ctrl t))
      (is-equal #x0000ff (page-pixel browser 10 10))
      (is-equal #xff0000 (page-pixel browser 40 30))
      (is-equal #xffff00 (page-pixel browser 90 30))
      (is-equal #xff0000 (page-pixel browser 210 110))
      (is-equal #xffffff (page-pixel browser 230 110))
      (clairn.browser.tests::press-key browser :|0| :ctrl t))))
