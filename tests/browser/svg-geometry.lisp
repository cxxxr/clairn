;;;; Tests of the geometry of the elements of inline <svg> pictures
;;;; (src/browser/svg-geometry.lisp): getBBox() and getBoundingClientRect().
;;;; The expected values are Chrome's.

(defpackage :clairn-tests/browser/svg-geometry
  (:use :cl :clairn.test)
  (:import-from :clairn-tests/browser/window)
  (:import-from :clairn/browser/media)
  (:import-from :clairn/browser/svg-geometry)
  (:import-from :clairn/browser/svg-paint)
  (:import-from :clairn/css)
  (:import-from :clairn/css/values)
  (:import-from :clairn/dom)
  (:import-from :clairn/html)
  (:import-from :clairn/url))

(in-package :clairn-tests/browser/svg-geometry)

(defun rounded-extent (data)
  (mapcar (lambda (v) (/ (round (* v 100)) 100))
          (clairn/browser/svg-geometry::svg-path-extent data)))

(deftest svg-path-extent-of-curves
  ;; the extremes of the curves, not their control points
  (is-equal '(0 20 40 30) (rounded-extent "M0 20 Q20 40 40 20"))
  (is-equal '(0 0 10 15/2) (rounded-extent "M0 0 C0 10 10 10 10 0"))
  (is-equal '(10 5 20 10) (rounded-extent "M10 10 A5 5 0 0 1 20 10"))
  (is-equal '(10 10 20 15) (rounded-extent "M10 10 A5 5 0 0 0 20 10"))
  (is-equal nil (clairn/browser/svg-geometry::svg-path-extent "")))

#-(and clysm (not clysm-native))
(defparameter +svg-geometry-page+
  "<body style='margin:8px'><svg id='a' width='200' height='100' viewBox='0 0 100 50'
 style='border:3px solid;padding:5px'>
<g id='g' transform='translate(10 5)'>
 <circle id='c' cx='10' cy='10' r='5' stroke='black' stroke-width='4'/>
 <path id='p' d='M0 20 Q20 40 40 20'/>
 <line id='l' x1='50' y1='0' x2='60' y2='30'/>
 <use id='u' href='#c' x='30'/>
</g>
<rect id='r2' x='10%' y='20%' width='50%' height='10' transform='rotate(45)'/>
<g id='g1'><rect x='50' y='50' width='10' height='0'/><rect x='10' y='10' width='5' height='5'/></g>
<g id='empty'></g>
<defs><rect id='dr' width='5' height='5'/></defs>
<rect id='hid' width='5' height='5' style='display:none'/>
<svg id='n' x='70' y='2' width='8' height='8' viewBox='0 0 4 4'><rect id='r3' x='1' y='1' width='2' height='2'/></svg>
</svg>")

#-(and clysm (not clysm-native))
(deftest svg-element-boxes
  (let ((browser (clairn-tests/browser/window::open-test-browser +svg-geometry-page+)))
    (flet ((box (id method)
             (clairn-tests/browser/window::browser-js
              browser
              (format nil "(b => [b.x, b.y, b.width, b.height].map(v => Math.round(v * 100) / 100).join(','))(document.getElementById('~A').~A())"
                      id method))))
      ;; getBBox(): in the user space of the element, without the stroke
      (is-equal "-7.07,4,83.07,52.57" (box "a" "getBBox"))
      (is-equal "5,5,10,10" (box "c" "getBBox"))
      (is-equal "0,20,40,10" (box "p" "getBBox"))
      (is-equal "35,5,10,10" (box "u" "getBBox"))
      (is-equal "0,0,60,30" (box "g" "getBBox"))
      (is-equal "10,10,50,10" (box "r2" "getBBox"))
      ;; a rectangle of no size does not count in its group
      (is-equal "10,10,5,5" (box "g1" "getBBox"))
      (is-equal "0,0,5,5" (box "dr" "getBBox"))
      (is-equal "0,0,0,0" (box "hid" "getBBox"))
      (is-equal "1,1,2,2" (box "r3" "getBBox"))
      ;; getBoundingClientRect(): where it is drawn (the picture is twice
      ;; the viewBox, its content box at 16,16; the outer svg: its border box)
      (is-equal "8,8,216,116" (box "a" "getBoundingClientRect"))
      (is-equal "46,36,20,20" (box "c" "getBoundingClientRect"))
      (is-equal "36,66,80,20" (box "p" "getBoundingClientRect"))
      (is-equal "136,26,20,60" (box "l" "getBoundingClientRect"))
      (is-equal "106,36,20,20" (box "u" "getBoundingClientRect"))
      (is-equal "16,16,0,0" (box "empty" "getBoundingClientRect"))
      (is-equal "0,0,0,0" (box "dr" "getBoundingClientRect"))
      (is-equal "0,0,0,0" (box "hid" "getBoundingClientRect"))
      (is-equal "160,24,8,8" (box "r3" "getBoundingClientRect")))))

(deftest svg-root-style-keeps-what-the-content-inherits
  ;; the box properties of the root <svg> are not given to the rasterizer
  ;; (position: absolute moved the picture out of its image on clysm)
  (is-equal "fill:red; stroke-width:2;"
            (clairn/browser/svg-paint::svg-root-style
             "position:absolute;left:100px;fill:red; stroke-width:2;opacity:.5"))
  (is-equal nil (clairn/browser/svg-paint::svg-root-style "position:relative;top:3px"))
  (let* ((doc (clairn.html:parse-html
               "<!DOCTYPE html><svg width=100 height=100 style='position:absolute;left:100px;color:blue'><rect width=50 height=50 fill=blue /></svg>"))
         (svg (clairn.dom:find-element
               doc (lambda (e) (string= (clairn.dom:element-local-name e) "svg"))))
         (markup (clairn/browser/media::svg-markup svg 100d0 100d0)))
    (is (not (search "position" markup)))
    (is (search "color:blue" markup))))

(deftest svg-mask-markup-over-its-region
  ;; the region of a <mask> (-10%/120% of the border box by default) is
  ;; the viewBox; the gradients it uses go in <defs>; url(#id) is kept
  (let* ((doc (clairn.html:parse-html
               "<!DOCTYPE html><svg><linearGradient id=g><stop offset=0 stop-color=white /></linearGradient><mask id=m><rect width=10 height=10 fill='url(#g)' /></mask><mask id=u maskUnits=userSpaceOnUse x=5 y=6 width=20 height=30 maskContentUnits=objectBoundingBox><rect width=1 height=1 /></mask></svg>"))
         (m (clairn.dom:get-element-by-id doc "m"))
         (u (clairn.dom:get-element-by-id doc "u")))
    (multiple-value-bind (text x y w h) (clairn/browser/media::svg-css-mask-markup m 100 50)
      (is-equal '(-10d0 -5d0 120d0 60d0) (list x y w h))
      (is (search "viewBox=\"-10.000 -5.000 120.000 60.000\"" text))
      (is (search "<defs><linearGradient id=\"g\">" text)))
    (multiple-value-bind (text x y w h) (clairn/browser/media::svg-css-mask-markup u 100 50)
      (is-equal '(5d0 6d0 20d0 30d0) (list x y w h))
      (is (search "matrix(100.000000 0 0 50.000000 0 0)" text))))
  (let ((clairn/css/values::*base-url* (clairn.url:parse-url "https://example.com/a/b.html")))
    (is-equal "#m" (clairn.css:css-url-string (clairn/css/values::resolve-css-url "#m")))
    (is-equal "https://example.com/a/c.png"
              (clairn.css:css-url-string (clairn/css/values::resolve-css-url "c.png")))))
