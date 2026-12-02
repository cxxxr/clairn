;;;; Tests of drawing with the GPU (src/platform/gpu.lisp): what a canvas
;;;; records is what it would have rasterized, and the GPU draws it as the
;;;; software rasterizer does (when a GPU device can be made: a window
;;;; system and SDL3's GPU API).

(defpackage :clairn.browser.gpu-tests
  (:use :cl :clairn.test)
  (:import-from :clairn.browser
                #:make-browser #:browser-show-document #:browser-settle
                #:browser-draw #:make-blank-document))

(in-package :clairn.browser.gpu-tests)

(defparameter *gpu-sheet*
  "body { margin: 0; font: 16px/20px sans-serif }
   .card { margin: 8px; padding: 8px; border: 2px solid #357; border-radius: 10px;
           background: #eef; box-shadow: 0 2px 6px rgba(0,0,0,.4) }
   .fade { opacity: .5; background: linear-gradient(to right, #f80, #08f); height: 20px }
   .round { width: 60px; height: 30px; border-radius: 15px; background: #c33 }
   .t { transform: rotate(10deg); width: 80px; background: #3c3 }")

(defparameter *gpu-html*
  "<div class=card>Hello <b>bold</b> <i>italic</i> text, a line that wraps
   a few times in the card of the test page.</div>
   <div class=fade>faded</div><div class=round></div><div class=t>turned</div>
   <p style='color: #a00'>red text</p>")

(defun gpu-test-browser ()
  (let ((browser (make-browser :width 400 :height 300))
        (document (make-blank-document)))
    (browser-show-document browser document :app-sheets (list *gpu-sheet*))
    (clairn.script:with-window ((clairn.browser:browser-window-of-page browser))
      (clairn.script::set-inner-html (clairn.dom:document-body document) *gpu-html*))
    (browser-settle browser)
    browser))

(defun pixel-difference (a b)
  "How many pixels of the canvases A and B differ by more than 2 and 32."
  (let ((pa (clairn.platform:canvas-pixels a)) (pb (clairn.platform:canvas-pixels b))
        (small 0) (big 0))
    (dotimes (i (length pa))
      (let ((d (max (abs (- (ldb (byte 8 16) (aref pa i)) (ldb (byte 8 16) (aref pb i))))
                    (abs (- (ldb (byte 8 8) (aref pa i)) (ldb (byte 8 8) (aref pb i))))
                    (abs (- (ldb (byte 8 0) (aref pa i)) (ldb (byte 8 0) (aref pb i)))))))
        (when (> d 2) (incf small))
        (when (> d 32) (incf big))))
    (values small big)))

(defun recorded (browser)
  (let ((canvas (clairn.platform:make-canvas 400 300)))
    (clairn.platform:canvas-start-recording canvas)
    (browser-draw browser canvas)
    (clairn.platform:canvas-stop-recording canvas)))

(deftest recording-replays-as-drawn
  (let ((browser (gpu-test-browser))
         (direct (clairn.platform:make-canvas 400 300))
         (replayed (clairn.platform:make-canvas 400 300)))
    (browser-draw browser direct)
    (clairn.platform:canvas-replay-recording replayed (recorded browser))
    (is-equal 0 (pixel-difference direct replayed))))

(deftest gpu-draws-as-the-rasterizer
  ;; (only where a GPU device can be made)
  (when (and (clairn.platform:getenv "DISPLAY") (clairn.platform:gpu-available-p))
    (let ((browser (gpu-test-browser))
           (direct (clairn.platform:make-canvas 400 300))
           (drawn (clairn.platform:make-canvas 400 300)))
      (browser-draw browser direct)
      (clairn.platform:gpu-render-to-canvas (recorded browser) drawn)
      (multiple-value-bind (small big) (pixel-difference direct drawn)
        ;; (antialiased edges of rounded rectangles may differ a little)
        (is (< small (* 0.01 400 300)))
        (is-equal 0 big)))))
