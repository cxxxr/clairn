;;;; Tests of the <text> of SVG images (src/browser/svg-text.lisp).  On
;;;; SBCL the rasterizer draws no text and Clairn draws it over the
;;;; picture; on clysm the host draws it (and the tests have no canvas).

(defpackage :clairn-tests/browser/svg-text
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window)
  (:import-from :clairn/browser/media)
  (:import-from :clairn/browser/svg-filter)
  (:import-from :clairn/browser/svg-image)
  (:import-from :clairn/browser/svg-text)
  (:import-from :clairn/dom)
  (:import-from :clairn/html)
  (:import-from :clairn/platform)
  (:import-from :clairn/util))

(in-package :clairn-tests/browser/svg-text)

(defparameter +badge+
  ;; as shields.io writes it: font-size 110 scaled by .1, a textLength,
  ;; text-anchor and the font on the parent group
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"20\">
<rect width=\"100\" height=\"20\" fill=\"#fff\"/>
<g fill=\"#000\" text-anchor=\"middle\" font-family=\"Verdana,Geneva,DejaVu Sans,sans-serif\" font-size=\"110\">
<text x=\"500\" y=\"140\" transform=\"scale(.1)\" textLength=\"200\">Hi</text>
</g></svg>")

(defun badge-image ()
  (let ((octets (clairn/util:string-to-utf8 +badge+)))
    (clairn/browser/svg-text::add-svg-file-text (clairn/platform:decode-image octets) octets)))

(defun dark-columns (image)
  "The columns of IMAGE (#xAARRGGBB) with a dark pixel, and the rows."
  (let ((columns '()) (rows '())
        (w (clairn/platform:image-width image)))
    (dotimes (y (clairn/platform:image-height image))
      (dotimes (x w)
        (when (< (ldb (byte 8 8) (aref (clairn/platform:image-data image) (+ (* y w) x))) 128)
          (pushnew x columns)
          (pushnew y rows))))
    (values columns rows)))

#-(and clysm (not clysm-native))
(deftest svg-text-in-a-scaled-group
  (let ((image (badge-image)))
    (is image)
    (is-equal '(100 20) (list (clairn/platform:image-width image)
                              (clairn/platform:image-height image)))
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

#-(and clysm (not clysm-native))
(deftest images-without-sdl-image-are-not-decoded
  ;; without SDL3_image an image is not decoded (NIL, a broken image); the
  ;; call failed with the error of the foreign library, and the later
  ;; images failed without telling why
  (let ((octets (clairn/util:string-to-utf8 +badge+)))
    (is (clairn/platform:image-decoder-available-p))
    (let ((clairn/platform/sbcl-canvas::*sdl-image-loaded* :no))
      (is (not (clairn/platform:image-decoder-available-p)))
      (is (null (clairn/platform:decode-image octets)))
      (is (null (clairn/platform:decode-svg octets 100 20))))))

#-(and clysm (not clysm-native))
(deftest svg-text-attributes
  (let ((style (clairn/browser/svg-text::make-svg-text-style)))
    (is-equal '(0.1d0 0d0 0d0 0.1d0 0d0 0d0) (clairn/browser/svg-text::svg-transform "scale(.1)"))
    (is-equal '(1d0 0d0 0d0 1d0 57d0 0d0) (clairn/browser/svg-text::svg-transform "translate(57)"))
    (is-equal 11d0 (clairn/browser/svg-text::svg-length "11" 16d0))
    (is-equal 32d0 (clairn/browser/svg-text::svg-length "2em" 16d0))
    (is-equal '(1d0 2d0 -3d0 4.5d0 1d-3) (clairn/browser/svg-text::svg-numbers "1,2 -3 4.5 1e-3"))
    (is-equal :start (clairn/browser/svg-text::svg-ts-anchor style))))

;;; ---- inline <svg>: its size and viewport

(defun open-svg-page (html)
  (clairn-tests/browser/window::open-test-browser html))

(defun svg-pixel (browser x y)
  (clairn-tests/browser/window::window-pixel browser x y))

(defun svg-js (browser source)
  (clairn-tests/browser/window::browser-js browser source))

#-(and clysm (not clysm-native))
(deftest svg-size-attributes-are-css-lengths
  ;; width="1em" was read as 1 px (react-icons, note.com's icons)
  (let ((browser (open-svg-page
                  "<body style='margin:0;font-size:16px'><svg id=a width=1em height=1em viewBox='0 0 24 24' style='font-size:24px'></svg><br><svg id=b width=2rem height=1.5em viewBox='0 0 24 24'></svg><br><svg id=c width=30 height=10mm></svg><div style='width:200px'><svg id=d width=50% height=20></svg></div>")))
    (is-equal "24 24 32 24 30 38 100 20"
              (svg-js browser "[a, b, c, d].map(e => { const r = e.getBoundingClientRect(); return Math.round(r.width) + ' ' + Math.round(r.height) }).join(' ')"))))

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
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

#-(and clysm (not clysm-native))
(deftest nested-svg-viewports-in-svg-files
  ;; an SVG file with a nested <svg>: the rasterizer read the nested
  ;; viewBox as the root's and drew nothing after it
  (let* ((octets (clairn/util:string-to-utf8
                  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><svg x=\"25\" y=\"25\" width=\"50\" height=\"50\" viewBox=\"0 0 10 10\"><rect x=\"-5\" y=\"-5\" width=\"20\" height=\"20\" fill=\"blue\"/></svg><rect x=\"40\" y=\"40\" width=\"20\" height=\"20\" fill=\"red\"/></svg>"))
         (image (clairn/browser/media::svg-file-viewports-image octets)))
    (is image)
    (when image
      (flet ((pixel (x y) (logand (aref (clairn/platform:image-data image) (+ (* y 100) x))
                                  #xffffffff)))
        (is-equal 100 (clairn/platform:image-width image))
        (is-equal 0 (ldb (byte 8 24) (pixel 10 10)))
        (is-equal #xff0000ff (pixel 30 30))
        (is-equal #xff0000ff (pixel 70 70))
        (is-equal 0 (ldb (byte 8 24) (pixel 90 90)))
        (is-equal #xffff0000 (pixel 50 50))))))

#-(and clysm (not clysm-native))
(deftest svg-with-a-percentage-max-width-is-compressible
  ;; jp.mercari.com's logo: the svg is 182 px by its attribute in a link
  ;; of 110 px; with max-width: 100% it contributes no min-content width,
  ;; so the flex item around it shrinks (the logo overflowed to "merc")
  (let ((browser (open-svg-page
                  "<body style='margin:0'><div style='display:flex;width:600px'><a style='display:flex;width:110px'><div style='display:flex'><svg id=logo viewBox='0 0 182 49' width=182 height=49 style='display:block;min-width:100%;max-width:100%'></svg></div></a><div style='flex:1'></div></div>")))
    (is-equal "110 49" (svg-js browser "const r = logo.getBoundingClientRect(); Math.round(r.width) + ' ' + Math.round(r.height)"))))

;;; ---- #24: lists of positions, rotated glyphs, textLength, gradients,
;;; <style> and filters

(defun svg-file-image (markup)
  "The picture of the SVG file MARKUP, as the loader makes it."
  (let ((octets (clairn/util:string-to-utf8
                 (clairn/util:concat "<svg xmlns=\"http://www.w3.org/2000/svg\" " markup))))
    (clairn/browser/svg-text::add-svg-file-text
     (clairn/browser/svg-image::add-svg-file-images
      (or (clairn/browser/media::svg-file-viewports-image octets)
          (clairn/platform:decode-image (clairn/browser/media::expand-svg-file octets)))
      octets)
     octets)))

(defun image-pixel (image x y)
  (logand (aref (clairn/platform:image-data image)
                (+ (* y (clairn/platform:image-width image)) x))
          #xffffffff))

(defun inked-box (image &optional (test (lambda (p) (< (ldb (byte 8 8) p) 128))))
  "The box (x0 y0 x1 y1) of the opaque pixels of IMAGE that pass TEST (dark
ones), with how many there are; NIL when there are none."
  (let ((x0 nil) (y0 nil) (x1 0) (y1 0) (count 0)
        (w (clairn/platform:image-width image)))
    (dotimes (y (clairn/platform:image-height image))
      (dotimes (x w)
        (let ((p (image-pixel image x y)))
          (when (and (> (ldb (byte 8 24) p) 128) (funcall test p))
            (incf count)
            (setf x0 (min (or x0 x) x) y0 (min (or y0 y) y) x1 (max x1 x) y1 (max y1 y))))))
    (and x0 (list x0 y0 x1 y1 count))))

(defun region-inked-p (image x0 y0 x1 y1)
  (loop for y from y0 below y1
        thereis (loop for x from x0 below x1
                      thereis (let ((p (image-pixel image x y)))
                                (and (> (ldb (byte 8 24) p) 128) (< (ldb (byte 8 8) p) 128))))))

#-(and clysm (not clysm-native))
(deftest svg-text-position-lists
  ;; x="10 40 70" places each character (the text was not drawn: the list
  ;; was not a length); rotate's last value is for the rest
  (let* ((doc (clairn/html:parse-html
               "<!DOCTYPE html><svg><text x='10 40 70' y='20 30' dy='0 0 5' rotate='0 90'>ABCD</text></svg>"))
         (text (clairn/dom:find-element
                doc (lambda (e) (string= (clairn/dom:element-local-name e) "text"))))
         (glyphs (clairn/browser/svg-text::svg-text-glyphs text (clairn/browser/svg-text::make-svg-text-style))))
    (clairn/browser/svg-text::svg-measure-glyphs glyphs)
    (clairn/browser/svg-text::svg-layout-glyphs glyphs)
    (is-equal '(10d0 40d0 70d0) (map 'list #'clairn/browser/svg-text::svg-glyph-px (subseq glyphs 0 3)))
    (is-equal '(20d0 30d0 35d0 35d0) (map 'list #'clairn/browser/svg-text::svg-glyph-py glyphs))
    (is (> (clairn/browser/svg-text::svg-glyph-px (aref glyphs 3)) 70d0))
    (is-equal '(0d0 90d0 90d0 90d0) (map 'list #'clairn/browser/svg-text::svg-glyph-rotate glyphs)))
  (let ((image (svg-file-image "width='120' height='60'><text x='10 50 90' y='20 35 50' font-size='16'>ABC</text></svg>")))
    (is (region-inked-p image 8 4 30 22))
    (is (region-inked-p image 48 19 70 37))
    (is (region-inked-p image 88 34 110 52))
    (is (not (region-inked-p image 30 0 48 60)))))

#-(and clysm (not clysm-native))
(deftest svg-text-rotated-glyphs
  ;; a glyph turned by rotate="90" or by a rotate() transform is drawn
  ;; turned (it was drawn upright)
  (flet ((size (markup)
           (let ((box (inked-box (svg-file-image markup))))
             (is box)
             (and box (list (- (third box) (first box)) (- (fourth box) (second box)))))))
    (let ((upright (size "width='100' height='100'><text x='20' y='50' font-size='40'>-</text></svg>"))
          (turned (size "width='100' height='100'><text x='50' y='30' font-size='40' rotate='90'>-</text></svg>"))
          (transformed (size "width='100' height='100'><text x='20' y='50' font-size='40' transform='rotate(90 50 50)'>-</text></svg>")))
      (when (and upright turned transformed)
        (is (> (first upright) (second upright)))
        (is (< (first turned) (second turned)))
        (is (< (first transformed) (second transformed)))))))

#-(and clysm (not clysm-native))
(deftest svg-text-length-with-spacing-and-glyphs
  ;; lengthAdjust="spacingAndGlyphs" stretches the glyphs to textLength
  ;; (it was left as it was)
  (let ((natural (inked-box (svg-file-image "width='200' height='50'><text x='10' y='35' font-size='30' font-family='serif'>II</text></svg>")))
        (spacing (inked-box (svg-file-image "width='200' height='50'><text x='10' y='35' font-size='30' font-family='serif' textLength='150'>II</text></svg>")))
        (stretched (inked-box (svg-file-image "width='200' height='50'><text x='10' y='35' font-size='30' font-family='serif' textLength='150' lengthAdjust='spacingAndGlyphs'>II</text></svg>"))))
    (is (and natural spacing stretched))
    (when (and natural spacing stretched)
      (is (< (- (third natural) (first natural)) 40))
      (is (> (- (third stretched) (first stretched)) 120))
      (is (<= (third stretched) 162))
      ;; the glyphs are wider, not only further apart
      (is (> (fifth stretched) (* 2 (fifth spacing)))))))

#-(and clysm (not clysm-native))
(deftest svg-text-gradient-fill
  ;; fill="url(#g)" on text paints the gradient over its box (the text was
  ;; not drawn)
  (let* ((image (svg-file-image "width='200' height='60'><defs><linearGradient id='g'><stop offset='0' stop-color='#f00'/><stop offset='1' stop-color='#00f'/></linearGradient></defs><text x='10' y='45' font-size='40' font-weight='bold' fill='url(#g)'>MMMM</text></svg>"))
         (box (inked-box image (lambda (p) (> (+ (ldb (byte 8 16) p) (ldb (byte 8 0) p)) 200)))))
    (is box)
    (when box
      (flet ((column-color (x)
               (loop for y from (second box) to (fourth box)
                     for p = (image-pixel image x y)
                     when (> (ldb (byte 8 24) p) 200) return p)))
        (let ((left (column-color (+ (first box) 2)))
              (right (column-color (- (third box) 2))))
          (is (and left right))
          (when (and left right)
            (is (> (ldb (byte 8 16) left) (ldb (byte 8 0) left)))
            (is (< (ldb (byte 8 16) right) (ldb (byte 8 0) right)))))))))

#-(and clysm (not clysm-native))
(deftest svg-style-elements-style-shapes-and-text
  ;; the rules of a <style> in an SVG file and in an inline <svg> (it was
  ;; ignored: the rasterizer reads attributes only)
  (let ((image (svg-file-image "width='100' height='60'><style>.c { fill: #00ff00 } #r { fill: #0000ff !important }</style><rect class='c' width='40' height='20'/><rect id='r' x='50' width='40' height='20' fill='red'/><text class='c' x='10' y='50' font-size='24'>T</text></svg>")))
    (is-equal #xff00ff00 (image-pixel image 20 10))
    (is-equal #xff0000ff (image-pixel image 70 10))
    (is (inked-box image (lambda (p) (and (> (ldb (byte 8 8) p) 128) (< (ldb (byte 8 16) p) 64)
                                          (> (ldb (byte 8 24) p) 200)
                                          (> (ldb (byte 8 8) p) (ldb (byte 8 0) p)))))))
  (let ((browser (open-svg-page "<body style='margin:0'><svg width=100 height=50 style='display:block'><style>.c { fill: #00ff00 }</style><rect class=c width=50 height=50 /></svg>")))
    (is-equal #x00ff00 (logand (svg-pixel browser 25 25) #xffffff))))

#-(and clysm (not clysm-native))
(deftest svg-filters-on-shapes-and-text
  ;; a filter is applied to the shapes and text of its element (it was
  ;; ignored, and the text under it was not drawn)
  (let ((image (svg-file-image "width='100' height='100'><defs><filter id='b'><feGaussianBlur stdDeviation='4'/></filter><filter id='o' x='0' y='0' width='5' height='1'><feOffset dx='30' dy='0'/></filter></defs><rect x='20' y='20' width='20' height='20' fill='#f00' filter='url(#b)'/><rect x='10' y='60' width='10' height='10' fill='#00f' filter='url(#o)'/></svg>")))
    ;; blurred: the edge is soft, and spreads out of the rect
    (let ((outside (image-pixel image 18 30)) (edge (image-pixel image 20 30)))
      (is (< 0 (ldb (byte 8 24) outside) 200))
      (is (< (ldb (byte 8 24) edge) 230)))
    (is (> (ldb (byte 8 24) (image-pixel image 30 30)) 200))
    ;; moved by the offset
    (is-equal 0 (ldb (byte 8 24) (image-pixel image 15 65)))
    (is-equal #xff0000ff (image-pixel image 45 65)))
  (let ((plain (inked-box (svg-file-image "width='120' height='50'><text x='10' y='35' font-size='24'>Hi</text></svg>")))
        (moved (inked-box (svg-file-image "width='120' height='50'><defs><filter id='o' x='0' y='0' width='3' height='1'><feOffset dx='40'/></filter></defs><text x='10' y='35' font-size='24' filter='url(#o)'>Hi</text></svg>")))
        (missing (inked-box (svg-file-image "width='120' height='50'><text x='10' y='35' font-size='24' filter='url(#none)'>Hi</text></svg>"))))
    (is (and plain moved))
    (when (and plain moved)
      (is (<= 38 (- (first moved) (first plain)) 42)))
    ;; a filter that is not there: drawn without one
    (is-equal plain missing))
  (let ((browser (open-svg-page "<body style='margin:0'><svg width=100 height=50 style='display:block'><filter id=f><feFlood flood-color='#00ff00'/></filter><rect width=50 height=50 fill=red filter='url(#f)' /></svg>")))
    ;; the flood fills the filter region (the box and 10 % around it)
    (is-equal #x00ff00 (logand (svg-pixel browser 25 25) #xffffff))
    (is-equal #x00ff00 (logand (svg-pixel browser 53 25) #xffffff))
    (is-equal #xffffff (logand (svg-pixel browser 60 25) #xffffff))))

#-(and clysm (not clysm-native))
(deftest svg-filter-primitives-and-subregions
  ;; the subregion (x y width height) of a primitive clips its result
  (let ((image (svg-file-image "width='100' height='100'><filter id='f' x='0' y='0' width='1' height='1'><feFlood flood-color='#00ff00' x='20' y='20' width='40' height='30'/><feComposite in2='SourceGraphic'/></filter><rect width='100' height='100' fill='#f00' filter='url(#f)'/></svg>")))
    (is-equal #xff00ff00 (image-pixel image 30 30))
    (is-equal #xffff0000 (image-pixel image 70 30))
    (is-equal #xffff0000 (image-pixel image 30 60)))
  ;; feTile repeats the subregion of its input (the union of those of a
  ;; feMerge's inputs)
  (let ((image (svg-file-image "width='100' height='100'><filter id='f' x='0' y='0' width='1' height='1'><feFlood flood-color='#f00' x='10' y='10' width='10' height='10' result='a'/><feFlood flood-color='#00f' x='20' y='10' width='10' height='10' result='b'/><feMerge><feMergeNode in='a'/><feMergeNode in='b'/></feMerge><feTile/></filter><rect width='100' height='100' fill='#000' filter='url(#f)'/></svg>")))
    (is-equal #xffff0000 (image-pixel image 35 35))
    (is-equal #xff0000ff (image-pixel image 45 75))
    (is-equal #xff0000ff (image-pixel image 5 5))
    (is-equal #xffff0000 (image-pixel image 55 5)))
  ;; feConvolveMatrix: the identity kernel; an edge detector leaves a
  ;; flat area transparent
  (let ((image (svg-file-image "width='100' height='50'><filter id='i' x='0' y='0' width='1' height='1'><feConvolveMatrix order='3' kernelMatrix='0 0 0 0 1 0 0 0 0'/></filter><filter id='e' x='0' y='0' width='1' height='1'><feConvolveMatrix order='3' kernelMatrix='1 1 1 1 -8 1 1 1 1' edgeMode='none'/></filter><rect width='50' height='50' fill='#f00' filter='url(#i)'/><rect x='50' width='50' height='50' fill='#f00' filter='url(#e)'/></svg>")))
    (is-equal #xffff0000 (image-pixel image 25 25))
    (is-equal 0 (ldb (byte 8 24) (image-pixel image 75 25))))
  ;; feDiffuseLighting: a flat surface lit from above has the light's
  ;; color; feSpecularLighting's alpha is that of its brightest channel
  (let ((image (svg-file-image "width='100' height='50'><filter id='d' x='0' y='0' width='1' height='1' color-interpolation-filters='sRGB'><feDiffuseLighting lighting-color='#00ff00'><feDistantLight elevation='90'/></feDiffuseLighting></filter><filter id='s' x='0' y='0' width='1' height='1' color-interpolation-filters='sRGB'><feSpecularLighting lighting-color='#0000ff'><feDistantLight elevation='90'/></feSpecularLighting></filter><rect width='50' height='50' fill='#f00' filter='url(#d)'/><rect x='50' width='50' height='50' fill='#f00' filter='url(#s)'/></svg>")))
    (is-equal #xff00ff00 (image-pixel image 25 25))
    (is-equal #xff0000ff (image-pixel image 75 25)))
  ;; feImage of an element, at the corner of its subregion; feTurbulence
  ;; draws something
  (let ((image (svg-file-image "width='100' height='50'><defs><rect id='r' width='10' height='10' fill='#00f'/></defs><filter id='m' x='0' y='0' width='1' height='1'><feImage href='#r'/></filter><filter id='t' x='0' y='0' width='1' height='1'><feTurbulence baseFrequency='0.1'/></filter><rect x='10' y='10' width='30' height='30' fill='#f00' filter='url(#m)'/><rect x='50' width='50' height='50' fill='#f00' filter='url(#t)'/></svg>")))
    (is-equal #xff0000ff (image-pixel image 15 15))
    (is-equal 0 (ldb (byte 8 24) (image-pixel image 30 30)))
    (is (> (count-if (lambda (x) (plusp (ldb (byte 8 24) (image-pixel image x 25))))
                     '(55 60 65 70 75 80 85 90 95))
           4))))

(deftest svg-turbulence-stitched-tiles-repeat
  ;; with stitchTiles, the noise is the same a tile's width away
  (let ((noise (clairn/browser/svg-filter::svg-make-noise 3)))
    (flet ((at (x y)
             (clairn/browser/svg-filter::svg-turbulence noise 0 x y 0.07d0 0.07d0 2 nil
                                             '(10d0 10d0 40d0 40d0))))
      (is (< (abs (- (at 12.5d0 17.25d0) (at 52.5d0 17.25d0))) 1d-9))
      (is (< (abs (- (at 12.5d0 17.25d0) (at 12.5d0 57.25d0))) 1d-9))
      (is (> (abs (- (at 12.5d0 17.25d0) (at 22.5d0 17.25d0))) 1d-6)))))

#-(and clysm (not clysm-native))
(deftest svg-text-stroke
  ;; stroke and stroke-width outline the glyphs (only the fill was drawn)
  (flet ((red-p (p) (and (> (ldb (byte 8 16) p) 200) (< (ldb (byte 8 8) p) 100)))
         (blue-p (p) (and (> (ldb (byte 8 0) p) 200) (< (ldb (byte 8 16) p) 100))))
    (let* ((outline (svg-file-image "width='100' height='60'><text x='10' y='45' font-size='40' fill='none' stroke='#f00' stroke-width='2'>O</text></svg>"))
           (box (inked-box outline #'red-p)))
      (is box)
      (when box
        ;; the inside of the O is not painted
        (let ((cx (floor (+ (first box) (third box)) 2))
              (cy (floor (+ (second box) (fourth box)) 2)))
          (is-equal 0 (ldb (byte 8 24) (image-pixel outline cx cy))))))
    (let ((filled (inked-box (svg-file-image "width='100' height='60'><text x='10' y='45' font-size='40' fill='#00f'>I</text></svg>")
                             #'blue-p))
          (stroked (inked-box (svg-file-image "width='100' height='60'><text x='10' y='45' font-size='40' fill='#00f' stroke='#f00' stroke-width='6'>I</text></svg>")
                              #'red-p)))
      (is (and filled stroked))
      (when (and filled stroked)
        ;; the stroke reaches 3 px out of the glyph
        (is (<= 2 (- (first filled) (first stroked)) 4))
        (is (<= 2 (- (third stroked) (third filled)) 4))))))

#-(and clysm (not clysm-native))
(deftest svg-text-percentage-positions
  ;; x, y, dx and dy in % of the viewport (the text was put at 0)
  (let ((box (inked-box (svg-file-image "width='200' height='100'><text x='50%' y='50%' dx='5%' dy='10%' font-size='20'>I</text></svg>"))))
    (is box)
    (when box
      (is (<= 110 (first box) 114))
      (is (<= 55 (fourth box) 61)))))

#-(and clysm (not clysm-native))
(deftest svg-css-transform-property
  ;; the CSS transform property of shapes and text (only the attribute
  ;; was read); it wins over the attribute
  (let ((browser (open-svg-page "<body style='margin:0'><style>.m { transform: translate(50px, 0) } .s { transform: rotate(90deg); transform-box: fill-box; transform-origin: center }</style><svg width=200 height=100 style='display:block'><rect class=m width=20 height=20 fill='#00f' /><rect transform='translate(0 40)' style='transform: none' width=20 height=20 fill='#0f0' /><rect class=s x=100 y=40 width=40 height=10 fill='#f00' /><text class=m x=0 y=90 font-size=20 fill='#00f'>I</text></svg>")))
    (is-equal #x0000ff (logand (svg-pixel browser 60 10) #xffffff))
    ;; transform: none: the attribute does not count either
    (is-equal #x00ff00 (logand (svg-pixel browser 10 10) #xffffff))
    (is-equal #xffffff (logand (svg-pixel browser 10 50) #xffffff))
    ;; turned about its center: 10 wide and 40 high around 120,45
    (is-equal #xff0000 (logand (svg-pixel browser 120 30) #xffffff))
    (is-equal #xffffff (logand (svg-pixel browser 105 45) #xffffff))
    (is-equal "true" (svg-js browser "(r => String(r.x >= 49 && r.x < 52))(document.querySelector('text').getBoundingClientRect())"))))

(deftest svg-text-default-font-is-the-standard-font
  ;; as in Chrome: font-family is inherited from the page, and its
  ;; initial value is the standard font (not serif)
  (is-equal '(:standard)
            (clairn/browser/svg-text::svg-ts-families (clairn/browser/svg-text::make-svg-text-style))))

#-(and clysm (not clysm-native))
(defun svg-text-right-edge (family)
  "The rightmost column with a dark pixel of a line of i in FAMILY."
  (let ((browser (open-svg-page
                  (format nil "<body style='margin:0;font-family:~A'><svg width=300 height=40 style='display:block'><text x=0 y=30 font-size=20>iiiiiiii</text></svg>"
                          family))))
    (loop for x from 299 downto 0
          when (loop for y from 5 below 35
                     thereis (< (ldb (byte 8 8) (svg-pixel browser x y)) 128))
            return x)))

#-(and clysm (not clysm-native))
(deftest inline-svg-text-inherits-the-page-font
  ;; i is as wide as any letter in monospace and narrow in the others
  (is (> (svg-text-right-edge "monospace") (+ 20 (svg-text-right-edge "sans-serif")))))

#-(and clysm (not clysm-native))
(deftest svg-text-baselines
  ;; #338: dominant-baseline is inherited, alignment-baseline is not
  (flet ((rows (text)
           ;; the first and the last dark row of TEXT at y = 50
           (let* ((octets (clairn/util:string-to-utf8
                           (format nil "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"100\" height=\"100\"><rect width=\"100\" height=\"100\" fill=\"#fff\"/>~A</svg>" text)))
                  (rows (nth-value 1 (dark-columns
                                      (clairn/browser/svg-text::add-svg-file-text
                                       (clairn/platform:decode-image octets) octets)))))
             (cons (reduce #'min rows) (reduce #'max rows)))))
    (let ((plain (rows "<text y=\"50\" font-size=\"40\">H</text>"))
          (central (rows "<g dominant-baseline=\"central\"><text y=\"50\" font-size=\"40\">H</text></g>"))
          (hanging (rows "<text y=\"50\" font-size=\"40\" dominant-baseline=\"hanging\">H</text>"))
          (aligned (rows "<text y=\"50\" font-size=\"40\"><tspan alignment-baseline=\"central\">H</tspan></text>"))
          (not-inherited (rows "<text y=\"50\" font-size=\"40\" alignment-baseline=\"central\"><tspan>H</tspan></text>")))
      (is (<= 48 (cdr plain) 50))
      ;; the middle of the letter is about at y
      (is (<= 45 (/ (+ (car central) (cdr central)) 2) 55))
      (is (< (car central) (car hanging) 62))
      (is-equal central aligned)
      (is-equal plain not-inherited))))
