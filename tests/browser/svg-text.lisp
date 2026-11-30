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
(deftest images-without-sdl-image-are-not-decoded
  ;; without SDL2_image an image is not decoded (NIL, a broken image); the
  ;; call failed with the error of the foreign library, and the later
  ;; images failed without telling why
  (let ((octets (clairn.util:string-to-utf8 +badge+)))
    (is (clairn.platform:image-decoder-available-p))
    (let ((clairn.platform::*sdl-image-loaded* :no))
      (is (not (clairn.platform:image-decoder-available-p)))
      (is (null (clairn.platform:decode-image octets)))
      (is (null (clairn.platform:decode-svg octets 100 20))))))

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

#-clysm
(deftest svg-view-box-keeps-its-aspect-ratio
  ;; the picture was stretched to the box: preserveAspectRatio (xMidYMid
  ;; meet by default) places the viewBox in it
  (let ((browser (open-svg-page
                  "<body style='margin:0'><svg viewBox='0 0 180 50' style='display:block;width:300px;height:50px'><rect width=180 height=50 /></svg><svg viewBox='0 0 180 50' preserveAspectRatio=none style='display:block;width:300px;height:50px'><rect width=180 height=50 /></svg><svg viewBox='0 0 180 50' preserveAspectRatio='xMaxYMax meet' style='display:block;width:300px;height:50px'><rect width=180 height=50 /></svg><svg viewBox='0 0 50 50' preserveAspectRatio='xMinYMin slice' style='display:block;width:100px;height:50px'><rect width=25 height=50 /></svg>")))
    (flet ((black (x y) (< (logand (svg-pixel browser x y) #xff) 64)))
      ;; meet: 180 x 50 in the middle of 300 x 50
      (is (not (black 30 25)))
      (is (black 150 25))
      (is (not (black 270 25)))
      ;; none: stretched
      (is (black 30 75))
      (is (black 270 75))
      ;; xMax: at the right
      (is (not (black 100 125)))
      (is (black 270 125))
      ;; slice: 50 x 50 scaled by 2 to cover 100 x 50, at the top left
      (is (black 40 160))
      (is (not (black 60 160))))))

#-clysm
(deftest nested-svg-and-symbol-viewports
  ;; a nested <svg> and a <symbol> used with a size map their viewBox to
  ;; their viewport (the rasterizer read the nested viewBox as the root's)
  (let ((browser (open-svg-page
                  "<body style='margin:0'><svg width=100 height=100 style='display:block'><svg x=50 width=50 height=50 viewBox='0 0 10 10'><rect width=10 height=10 /></svg></svg><svg width=100 height=100 style='display:block'><symbol id=s viewBox='0 0 10 10'><rect width=10 height=10 /></symbol><use href='#s' y=50 width=50 height=50 /></svg>")))
    (flet ((black (x y) (< (logand (svg-pixel browser x y) #xff) 64)))
      (is (black 75 25))
      (is (not (black 25 25)))
      (is (not (black 75 75)))
      (is (black 25 175))
      (is (not (black 75 175)))
      (is (not (black 25 125))))))

#-clysm
(deftest nested-svg-viewports-clip-their-content
  ;; a nested <svg> and a used <symbol> clip their content to their
  ;; viewport (overflow: hidden), unless overflow is visible; what follows
  ;; the viewport is still drawn over it (in painting order)
  (let ((browser (open-svg-page
                  "<body style='margin:0'><svg width=100 height=100 style='display:block'><svg x=25 y=25 width=50 height=50><rect x=-25 y=-25 width=100 height=100 /></svg><rect x=40 y=40 width=20 height=20 fill=red /></svg><svg width=100 height=100 style='display:block'><svg x=25 y=25 width=50 height=50 overflow=visible><rect x=-25 y=-25 width=100 height=100 /></svg></svg><svg width=100 height=100 style='display:block'><symbol id=big viewBox='0 0 10 10'><rect x=-10 y=-10 width=30 height=30 /></symbol><g transform='translate(10 10)'><use href='#big' x=40 y=40 width=40 height=40 /></g></svg>")))
    (flet ((black (x y) (< (logand (svg-pixel browser x y) #xffffff) #x404040))
           (red (x y) (= (logand (svg-pixel browser x y) #xffffff) #xff0000)))
      ;; clipped to 25..75
      (is (black 30 30))
      (is (black 70 70))
      (is (not (black 10 10)))
      (is (not (black 90 50)))
      (is (red 50 50))
      ;; overflow: visible
      (is (black 10 110))
      (is (black 90 190))
      ;; the symbol: its viewport is 50..90 after the group's translate
      (is (black 55 255))
      (is (black 85 285))
      (is (not (black 45 245)))
      (is (not (black 95 295))))))

#-clysm
(deftest nested-svg-viewports-in-svg-files
  ;; an SVG file with a nested <svg>: the rasterizer read the nested
  ;; viewBox as the root's and drew nothing after it
  (let* ((octets (clairn.util:string-to-utf8
                  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><svg x=\"25\" y=\"25\" width=\"50\" height=\"50\" viewBox=\"0 0 10 10\"><rect x=\"-5\" y=\"-5\" width=\"20\" height=\"20\" fill=\"blue\"/></svg><rect x=\"40\" y=\"40\" width=\"20\" height=\"20\" fill=\"red\"/></svg>"))
         (image (clairn.browser::svg-file-viewports-image octets)))
    (is image)
    (when image
      (flet ((pixel (x y) (logand (aref (clairn.platform:image-data image) (+ (* y 100) x))
                                  #xffffffff)))
        (is-equal 100 (clairn.platform:image-width image))
        (is-equal 0 (ldb (byte 8 24) (pixel 10 10)))
        (is-equal #xff0000ff (pixel 30 30))
        (is-equal #xff0000ff (pixel 70 70))
        (is-equal 0 (ldb (byte 8 24) (pixel 90 90)))
        (is-equal #xffff0000 (pixel 50 50))))))

#-clysm
(deftest svg-with-a-percentage-max-width-is-compressible
  ;; jp.mercari.com's logo: the svg is 182 px by its attribute in a link
  ;; of 110 px; with max-width: 100% it contributes no min-content width,
  ;; so the flex item around it shrinks (the logo overflowed to "merc")
  (let ((browser (open-svg-page
                  "<body style='margin:0'><div style='display:flex;width:600px'><a style='display:flex;width:110px'><div style='display:flex'><svg id=logo viewBox='0 0 182 49' width=182 height=49 style='display:block;min-width:100%;max-width:100%'></svg></div></a><div style='flex:1'></div></div>")))
    (is-equal "110 49" (svg-js browser "const r = logo.getBoundingClientRect(); Math.round(r.width) + ' ' + Math.round(r.height)"))))
