;;;; Tests of the markers and <image> elements of SVG pictures
;;;; (src/browser/svg-image.lisp).  On SBCL the rasterizer draws neither and
;;;; Clairn does; on clysm the host draws them (and the tests have no canvas).

(defpackage :clairn-tests/browser/svg-image
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/stacking)
  (:import-from :clairn-tests/browser/window)
  (:import-from :clairn/browser/loader)
  (:import-from :clairn/browser/media)
  (:import-from :clairn/browser/svg-image)
  (:import-from :clairn/canvas)
  (:import-from :clairn/dom)
  (:import-from :clairn/html)
  (:import-from :clairn/net)
  (:import-from :clairn/platform)
  (:import-from :clairn/url)
  (:import-from :clairn/util))

(in-package :clairn-tests/browser/svg-image)

(defun rounded-vertices (data)
  (mapcar (lambda (v) (mapcar (lambda (x) (and x (round x))) v))
          (clairn/browser/svg-image::svg-path-vertices data)))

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
  (is-equal 45 (round (clairn/browser/svg-image::svg-bisect 0d0 90d0)))
  (is-equal 180 (round (clairn/browser/svg-image::svg-bisect 170d0 -170d0))))

(defparameter +marked-line+
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"20\">
<marker id=\"m\" markerWidth=\"4\" markerHeight=\"4\" refX=\"0\" refY=\"2\" orient=\"auto\">
<rect width=\"4\" height=\"4\" fill=\"context-stroke\"/></marker>
<line x1=\"4\" y1=\"10\" x2=\"20\" y2=\"10\" stroke=\"blue\" stroke-width=\"2\" marker-end=\"url(#m)\"/>
</svg>")

(defun file-image (text)
  (let ((octets (clairn/util:string-to-utf8 text)))
    (clairn/browser/svg-image::add-svg-file-images
     (clairn/platform:decode-image (clairn/browser/media::expand-svg-file octets))
     octets)))

(defun pixel (image x y)
  (aref (clairn/platform:image-data image) (+ (* y (clairn/platform:image-width image)) x)))

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
(deftest svg-file-keeps-the-proportions-of-its-viewbox
  ;; the viewBox is fitted in the size of the picture (preserveAspectRatio),
  ;; and in the size it is drawn at, not stretched to it
  (flet ((green-columns (attributes &optional width height)
           (let* ((octets (clairn/util:string-to-utf8
                           (format nil "<svg xmlns=\"http://www.w3.org/2000/svg\" ~A><rect width=\"40\" height=\"80\" fill=\"#00ff00\"/></svg>"
                                   attributes)))
                  (image (or (clairn/browser/media::svg-file-viewports-image octets width height)
                             (clairn/platform:decode-svg octets width height)))
                  (w (clairn/platform:image-width image)))
             (list w (count-if (lambda (x) (plusp (ldb (byte 8 24) (pixel image x 20))))
                               (loop for x below w collect x))
                   (plusp (ldb (byte 8 24) (pixel image (floor w 2) 20)))))))
    (is-equal '(40 20 t) (green-columns "width=\"40\" height=\"40\" viewBox=\"0 0 40 80\""))
    (is-equal '(40 40 t)
              (green-columns "width=\"40\" height=\"40\" viewBox=\"0 0 40 80\" preserveAspectRatio=\"none\""))
    (is-equal '(100 20 t) (green-columns "width=\"40\" height=\"80\" viewBox=\"0 0 40 80\"" 100 40))
    (is-equal '(20 20 t) (green-columns "viewBox=\"0 0 40 80\"" 20 40))))

(defparameter +square+
  ;; a picture in a data: URL: red on the left half, green on the right
  "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='20' height='10'%3E%3Crect width='10' height='10' fill='red'/%3E%3Crect x='10' width='10' height='10' fill='%2300ff00'/%3E%3C/svg%3E")

(defun image-svg (attributes after)
  (format nil "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"40\">
<image href=\"~A\" ~A/>~A</svg>" +square+ attributes after))

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
(deftest svg-shapes-after-an-image-are-drawn-over-it
  (let ((image (file-image (image-svg "width=\"40\" height=\"20\""
                                      "<rect x=\"0\" y=\"0\" width=\"4\" height=\"4\" fill=\"blue\"/>"))))
    (is-equal #xFF0000FF (pixel image 2 2))
    (is-equal #xFFFF0000 (pixel image 6 6))))

#-(and clysm (not clysm-native))
(deftest svg-image-of-an-svg-file-loads-only-data-urls
  ;; an SVG shown as an image loads nothing else
  (let ((svg (clairn/browser/media::svg-file-element
               (clairn/util:string-to-utf8
                "<svg xmlns=\"http://www.w3.org/2000/svg\"><image href=\"a.png\"/></svg>"))))
    (is-equal '() (clairn/browser/svg-image::svg-image-urls svg nil))))

;;; ---- in an inline <svg> (drawn in segments with the shapes)

(defun page-pixel (browser x y)
  (logand #xffffff (clairn-tests/browser/window::window-pixel browser x y)))

(defun open-svg (content)
  ;; (the page is a data: URL: a "%" in it is written %25)
  (clairn-tests/browser/window::open-test-browser
   (format nil "<body style='margin:0'><svg width=200 height=100 style='display:block'>~{~A~^%25~}</svg>"
           (clairn/util:split-string content #\%))))

#-(and clysm (not clysm-native))
(deftest svg-marker-content-is-clipped-to-its-viewport
  ;; the content is clipped to markerWidth x markerHeight, inherits from
  ;; the marker's ancestors, and marker-end may come from a style sheet
  (let ((browser (open-svg "<style>.mk { marker-end: url(#m) }</style><g fill='#0000ff'><marker id=m markerWidth=10 markerHeight=10 refX=5 refY=5 markerUnits=userSpaceOnUse><circle cx=5 cy=5 r=9 /></marker></g><path class=mk d='M10 30 L50 30' stroke='#000' />")))
    (is-equal #x0000ff (page-pixel browser 52 33))
    (is-equal #xffffff (page-pixel browser 50 23))
    (is-equal #xffffff (page-pixel browser 57 30))))

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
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

;;; ---- layers, clips and texts of the segments

(defun pixels-in (browser x0 y0 x1 y1 predicate)
  "How many pixels in the box X0 Y0 X1 Y1 the color of which PREDICATE accepts."
  (let ((count 0))
    (loop for y from y0 below y1
          do (loop for x from x0 below x1
                   do (when (funcall predicate (page-pixel browser x y)) (incf count))))
    count))

(defun color-near-p (color r g b)
  (and (<= (abs (- (ldb (byte 8 16) color) r)) 3)
       (<= (abs (- (ldb (byte 8 8) color) g)) 3)
       (<= (abs (- (ldb (byte 8 0) color) b)) 3)))

(defun bluish-p (color)
  (> (ldb (byte 8 0) color) (+ 60 (ldb (byte 8 16) color))))

(defun reddish-p (color)
  (> (ldb (byte 8 16) color) (+ 60 (ldb (byte 8 0) color))))

(defun dark-p (color)
  (< (+ (ldb (byte 8 16) color) (ldb (byte 8 8) color) (ldb (byte 8 0) color)) 300))

#-(and clysm (not clysm-native))
(deftest svg-group-opacity-applies-to-the-group
  ;; the shapes of a group with opacity are drawn together, then faded:
  ;; where they overlap, only the one on top shows
  (let ((browser (open-svg "<g opacity=0.5><rect width=60 height=60 fill='#ff0000' /><rect x=20 y=20 width=60 height=60 fill='#0000ff' /></g>")))
    (is (color-near-p (page-pixel browser 30 30) 128 128 255))
    (is (color-near-p (page-pixel browser 10 10) 255 128 128))))

#-(and clysm (not clysm-native))
(deftest svg-rotated-marker-is-clipped-to-its-rotated-viewport
  (let ((browser (open-svg "<marker id=m markerWidth=20 markerHeight=20 refX=10 refY=10 markerUnits=userSpaceOnUse orient=45><rect x=-10 y=-10 width=40 height=40 fill='#00ff00' /></marker><path d='M10 50 L60 50' stroke='#000' marker-end='url(#m)' />")))
    (is-equal #x00ff00 (page-pixel browser 70 50))
    (is-equal #xffffff (page-pixel browser 69 59))
    (is-equal #xffffff (page-pixel browser 51 41))))

#-(and clysm (not clysm-native))
(deftest svg-mask-is-clipped-to-its-region
  (let ((browser (open-svg "<mask id=k x=0 y=0 width=0.5 height=1><rect width=200 height=100 fill='#fff' /></mask><rect x=10 y=10 width=100 height=80 fill='#0000ff' mask='url(#k)' /><mask id=u maskUnits=userSpaceOnUse x=150 y=0 width=10 height=100><rect width=200 height=100 fill='#fff' /></mask><rect x=130 y=10 width=60 height=80 fill='#0000ff' mask='url(#u)' />")))
    (is-equal #x0000ff (page-pixel browser 30 50))
    (is-equal #xffffff (page-pixel browser 90 50))
    (is-equal #xffffff (page-pixel browser 140 50))
    (is-equal #x0000ff (page-pixel browser 155 50))
    (is-equal #xffffff (page-pixel browser 170 50))))

#-(and clysm (not clysm-native))
(deftest svg-filter-and-clip-path-of-one-element
  ;; the filter, then the clip-path
  (let ((browser (open-svg "<filter id=f><feFlood flood-color='#ffa500' /><feComposite in2=SourceGraphic operator=in /></filter><clipPath id=c><rect width=50 height=100 /></clipPath><rect x=10 y=10 width=100 height=80 fill='#000' filter='url(#f)' clip-path='url(#c)' />")))
    (is-equal #xffa500 (page-pixel browser 30 50))
    (is-equal #xffffff (page-pixel browser 90 50))))

#-(and clysm (not clysm-native))
(deftest svg-text-in-nested-viewports-uses-and-markers
  ;; the viewBox of a nested <svg> moves and scales its text; the text of
  ;; a <use> and of a marker is drawn
  (let ((browser (open-svg "<svg width=100 height=100 viewBox='50 0 25 25'><text x=55 y=20 font-size=5 fill='#0000ff'>M</text></svg><defs><text id=t x=0 y=0 font-size=20 fill='#0000ff'>W</text></defs><use href='#t' x=110 y=40 /><marker id=mt markerWidth=40 markerHeight=20 refX=0 refY=10 markerUnits=userSpaceOnUse overflow=visible><text x=0 y=15 font-size=16 fill='#ff0000'>M</text></marker><path d='M110 80 L150 80' stroke='#000' marker-end='url(#mt)' />")))
    (is (> (pixels-in browser 15 50 60 85 #'bluish-p) 50))
    (is (zerop (pixels-in browser 50 5 70 25 #'bluish-p)))
    (is (> (pixels-in browser 108 20 140 45 #'bluish-p) 20))
    (is (> (pixels-in browser 148 70 175 90 #'reddish-p) 20))))

#-(and clysm (not clysm-native))
(deftest svg-many-segments-keep-their-clips
  ;; more than 64 nested viewports: each still clips its content
  (let ((browser (open-svg (format nil "~{~A~}~A"
                                   (loop for i below 70
                                         collect (format nil "<svg x=~D y=~D width=2 height=10><rect x=-5 y=-5 width=20 height=20 fill='#0000ff' /></svg>"
                                                         (* 3 (mod i 35)) (* 20 (floor i 35))))
                                   "<text x=10 y=80 font-size=20>W</text>"))))
    (is-equal #x0000ff (page-pixel browser 1 5))
    (is-equal #xffffff (page-pixel browser 2 5))
    (is-equal #x0000ff (page-pixel browser 103 25))
    (is-equal #xffffff (page-pixel browser 104 25))
    (is (> (pixels-in browser 10 60 40 85 #'dark-p) 20))))

(deftest svg-image-href-as-a-data-url
  ;; for a rasterizer that reads only the markup (clysm), the picture of an
  ;; <image> is given as a data: URL of what Clairn loaded
  (let* ((doc (clairn/html:parse-html
               "<!DOCTYPE html><svg><image href='pic.svg'/><image href='data:image/png;base64,AA=='/><image href='missing.png'/></svg>"))
         (images (clairn/dom:find-elements
                  doc (lambda (e) (string= (clairn/dom:element-local-name e) "image"))))
         (body (clairn/util:string-to-utf8 "<svg xmlns='http://www.w3.org/2000/svg'/>")))
    (setf (clairn/dom:document-url doc) (clairn/url:parse-url "http://svg-image.test/a/"))
    (clrhash clairn/browser/svg-image::*svg-image-data-urls*)
    (setf (gethash "http://svg-image.test/a/pic.svg" clairn/browser/loader::*resource-cache*)
          (clairn/net:make-response :status 200 :headers '() :body body))
    (is-equal (concat-base64 "data:image/svg+xml;base64," body)
              (clairn/browser/svg-image::svg-image-data-url (first images) doc))
    (is-equal "data:image/png;base64,AA=="
              (clairn/browser/svg-image::svg-image-data-url (second images) doc))
    (setf (gethash "http://svg-image.test/a/missing.png" clairn/browser/loader::*resource-cache*)
          (clairn/net:make-response :status 404 :headers '() :body body))
    (is-equal nil (clairn/browser/svg-image::svg-image-data-url (third images) doc))
    (remhash "http://svg-image.test/a/pic.svg" clairn/browser/loader::*resource-cache*)
    (remhash "http://svg-image.test/a/missing.png" clairn/browser/loader::*resource-cache*)
    (clrhash clairn/browser/svg-image::*svg-image-data-urls*)))

(defun concat-base64 (prefix octets)
  (concatenate 'string prefix (clairn/canvas:base64-encode octets)))

#-(and clysm (not clysm-native))
(deftest svg-opacity-attribute-is-the-opacity-of-its-box
  ;; as in Chrome: the opacity attribute of the outer <svg> fades its
  ;; box, the border too, and the picture is not faded again
  (let ((browser (clairn-tests/browser/window::open-test-browser
                  "<body style='margin:0'><svg width=60 height=60 opacity=0.5 style='display:block;border:2px solid black'><rect width=50 height=50 fill=blue /></svg>")))
    (is (color-near-p (clairn-tests/browser/stacking::page-pixel browser 1 1) 127 127 127))
    (is (color-near-p (clairn-tests/browser/stacking::page-pixel browser 20 20) 127 127 255))
    (is-equal "0.5" (clairn-tests/browser/window::browser-js
                     browser "getComputedStyle(document.querySelector('svg')).opacity"))))

#-(and clysm (not clysm-native))
(deftest svg-presentation-attributes-with-variables-are-drawn
  ;; fill="var(--a)" (as clysm's ui draws in the colors of its theme): the
  ;; rasterizer gets the computed color
  (let ((browser (open-svg "<style>svg { --a: #b4532a; --b: #0000ff }</style><rect width=40 height=40 fill='var(--a)' /><circle cx=100 cy=20 r=15 fill='none' stroke='var(--b)' stroke-width=6 /><rect x=150 width=40 height=40 fill='var(--a)' opacity='0.5' />")))
    (is (color-near-p (page-pixel browser 20 20) 180 83 42))
    (is (bluish-p (page-pixel browser 100 5)))
    (is-equal #xffffff (page-pixel browser 100 20))
    (is (color-near-p (page-pixel browser 170 20) 218 169 149))))

#-(and clysm (not clysm-native))
(deftest svg-text-fill-with-a-variable-is-drawn
  ;; the text of a shape, filled with var() (the letters in the dots of
  ;; clysm's ui charts)
  (let ((browser (open-svg "<style>svg { --fg: #0000ff }</style><text x=10 y=60 font-size=60 fill='var(--fg)'>H</text>")))
    (is (plusp (pixels-in browser 0 0 80 80 #'bluish-p)))
    (is (zerop (pixels-in browser 0 0 80 80 (lambda (c) (and (dark-p c) (not (bluish-p c)))))))))
