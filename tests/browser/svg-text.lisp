;;;; Tests of the <text> of SVG images (src/browser/svg-text.lisp).  On
;;;; SBCL the rasterizer draws no text and Clairn draws it over the
;;;; picture; on clysm the host draws it (and the tests have no canvas).

(defpackage :clairn.svg-text.tests
  (:use :cl :clairn.test))

(in-package :clairn.svg-text.tests)

(defparameter +badge+
  ;; as shields.io writes it: font-size 110 scaled by .1, a textLength,
  ;; text-anchor and the font on the parent group
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"20\">
<rect width=\"100\" height=\"20\" fill=\"#fff\"/>
<g fill=\"#000\" text-anchor=\"middle\" font-family=\"Verdana,Geneva,DejaVu Sans,sans-serif\" font-size=\"110\">
<text x=\"500\" y=\"140\" transform=\"scale(.1)\" textLength=\"200\">Hi</text>
<text x=\"500\" y=\"140\" transform=\"scale(.1)\" filter=\"url(#blur)\">blurred</text>
</g></svg>")

(defun badge-image ()
  (let ((octets (clairn.util:string-to-utf8 +badge+)))
    (clairn.browser::add-svg-file-text (clairn.platform:decode-image octets) octets)))

(defun dark-columns (image)
  "The columns of IMAGE (#xAARRGGBB) with a dark pixel, and the rows."
  (let ((columns '()) (rows '())
        (w (clairn.platform:image-width image)))
    (dotimes (y (clairn.platform:image-height image))
      (dotimes (x w)
        (when (< (ldb (byte 8 8) (aref (clairn.platform:image-data image) (+ (* y w) x))) 128)
          (pushnew x columns)
          (pushnew y rows))))
    (values columns rows)))

#-clysm
(deftest svg-text-in-a-scaled-group
  (let ((image (badge-image)))
    (is image)
    (is-equal '(100 20) (list (clairn.platform:image-width image)
                              (clairn.platform:image-height image)))
    (multiple-value-bind (columns rows) (dark-columns image)
      ;; "Hi" is drawn 20 px long (textLength), centered on x = 50, on the
      ;; baseline y = 14 at 11 px
      (is columns)
      (is (<= 38 (reduce #'min columns)))
      (is (<= (reduce #'max columns) 62))
      (is (< (- (reduce #'max columns) (reduce #'min columns)) 24))
      (is (> (- (reduce #'max columns) (reduce #'min columns)) 14))
      (is (<= 4 (reduce #'min rows)))
      (is (<= (reduce #'max rows) 15)))))

#-clysm
(deftest svg-text-attributes
  (let ((style (clairn.browser::make-svg-text-style)))
    (is-equal '(0.1d0 0d0 0d0 0.1d0 0d0 0d0) (clairn.browser::svg-transform "scale(.1)"))
    (is-equal '(1d0 0d0 0d0 1d0 57d0 0d0) (clairn.browser::svg-transform "translate(57)"))
    (is-equal 11d0 (clairn.browser::svg-length "11" 16d0))
    (is-equal 32d0 (clairn.browser::svg-length "2em" 16d0))
    (is-equal '(1d0 2d0 -3d0 4.5d0 1d-3) (clairn.browser::svg-numbers "1,2 -3 4.5 1e-3"))
    (is-equal :start (clairn.browser::svg-ts-anchor style))))

;;; ---- inline <svg>: its size and viewport

(defun open-svg-page (html)
  (clairn.browser.tests::open-test-browser html))

(defun svg-pixel (browser x y)
  (clairn.browser.tests::window-pixel browser x y))

(defun svg-js (browser source)
  (clairn.browser.tests::browser-js browser source))

#-clysm
(deftest svg-size-attributes-are-css-lengths
  ;; width="1em" was read as 1 px (react-icons, note.com's icons)
  (let ((browser (open-svg-page
                  "<body style='margin:0;font-size:16px'><svg id=a width=1em height=1em viewBox='0 0 24 24' style='font-size:24px'></svg><br><svg id=b width=2rem height=1.5em viewBox='0 0 24 24'></svg><br><svg id=c width=30 height=10mm></svg><div style='width:200px'><svg id=d width=50% height=20></svg></div>")))
    (is-equal "24 24 32 24 30 38 100 20"
              (svg-js browser "[a, b, c, d].map(e => { const r = e.getBoundingClientRect(); return Math.round(r.width) + ' ' + Math.round(r.height) }).join(' ')"))))
