;;;; Tests of an image that could not be loaded and has alt text
;;;; (src/layout/tree.lisp): as Chrome, the icon of a broken image and the
;;;; text.  SBCL only: the pages are laid out and drawn, which needs the
;;;; fonts and the canvas of the host.

(in-package :clairn.browser.tests)

(defparameter *image-rect-js*
  "[...document.images].map(i => { const r = i.getBoundingClientRect(); return Math.round(r.top) + ',' + Math.round(r.width) + 'x' + Math.round(r.height); }).join(' ')")

#-clysm
(deftest broken-image-icon-before-alt-text
  ;; an inline-block 16px wider than the text, on the line of the text;
  ;; its width and height attributes do not count; right to left, the
  ;; icon is on the right
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0;font:16px/20px sans-serif'>
<div><img id=a src=none.png alt='hello world' width=300 height=200></div>
<div><span id=c>hello world</span></div>
<div dir=rtl><img id=d src=none.png alt='hello world'></div>")))
    (let ((text (second (span-box browser "c")))
          (image (span-box browser "a")))
      (is-equal 0 (first image))
      (is (< (abs (- (second image) text 16)) 0.11)))
    (is-equal "0,100x20 40,100x20" (browser-js browser *image-rect-js*))
    ;; the icon: its gray frame at the top left, its blue sky inside
    (is-equal #xA3A3A3 (page-pixel browser 0 0))
    (is-equal #xF1F6FE (page-pixel browser 2 1))
    ;; right to left: at the right end of the line
    (is-equal #xA3A3A3 (page-pixel browser 784 40))))

#-clysm
(deftest broken-image-keeps-its-size-in-quirks-mode
  ;; in quirks mode a width or a height is kept (one gives the other), in
  ;; a 1px silver frame; smaller than 18px, without the frame and the icon
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:16px/20px sans-serif'>
<div><img src=none.png alt='hello world' width=200 height=60></div>
<div><img src=none.png alt='hello world' height=50></div>
<div><img src=none.png alt='hello world' width=30 height=10></div>")))
    (is-equal "0,200x60 60,50x50 110,30x10" (browser-js browser *image-rect-js*))
    (is-equal #xC0C0C0 (page-pixel browser 0 0))
    (is-equal #xA3A3A3 (page-pixel browser 2 2))
    (is (/= #xC0C0C0 (page-pixel browser 0 110)))))
