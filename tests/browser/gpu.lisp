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

(defun gpu-test-browser (&optional (sheet *gpu-sheet*) (html *gpu-html*))
  (let ((browser (make-browser :width 400 :height 300))
        (document (make-blank-document)))
    (browser-show-document browser document :app-sheets (list sheet))
    (clairn.script:with-window ((clairn.browser:browser-window-of-page browser))
      (clairn.script::set-inner-html (clairn.dom:document-body document) html))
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
  (when (clairn.platform:gpu-available-p)
    (let ((browser (gpu-test-browser))
           (direct (clairn.platform:make-canvas 400 300))
           (drawn (clairn.platform:make-canvas 400 300)))
      (browser-draw browser direct)
      (clairn.platform:gpu-render-to-canvas (recorded browser) drawn)
      (multiple-value-bind (small big) (pixel-difference direct drawn)
        ;; (antialiased edges of rounded rectangles may differ a little)
        (is (< small (* 0.001 400 300)))
        (is-equal 0 big)))))

;;; What the shaders draw (and not FALLBACK-OP): borders with radii, box
;;; shadows (blurred, spread, inset), gradients, groups with an opacity.

(defun gpu-compare (draw &key (width 240) (height 160))
  "Call DRAW with a canvas, once rasterized and once recorded and drawn by
the GPU: (values pixels differing by more than 2, by more than 32, how
many operations went through FALLBACK-OP)."
  (let ((direct (clairn.platform:make-canvas width height))
        (recording (clairn.platform:make-canvas width height))
        (drawn (clairn.platform:make-canvas width height))
        (clairn.platform:*gpu-fallbacks* (make-hash-table :test 'eq)))
    (funcall draw direct)
    (clairn.platform:canvas-start-recording recording)
    (funcall draw recording)
    (clairn.platform:gpu-render-to-canvas (clairn.platform:canvas-stop-recording recording) drawn)
    (multiple-value-bind (small big) (pixel-difference direct drawn)
      (values small big
              (loop for count being the hash-values of clairn.platform:*gpu-fallbacks*
                    sum count)))))

(defmacro gpu-check ((canvas &rest options) &body body)
  "BODY draws on CANVAS: the GPU draws it as the rasterizer does, without
the fallback (when a GPU device can be made)."
  `(when (clairn.platform:gpu-available-p)
     (multiple-value-bind (small big fallbacks)
         (gpu-compare (lambda (,canvas) ,@body) ,@options)
       (is (< small (* 0.001 240 160)))
       (is-equal 0 big)
       (is-equal 0 fallbacks))))

(deftest gpu-draws-rounded-borders
  (gpu-check (c)
    ;; a ring of radius 12 (border 3), one of radii that differ, one thin
    (clairn.platform:canvas-fill-rounded-rect c 10.5 10 100 60 '(12 12 12 12) 30 60 120 1 0d0
                                              (list 13.5 13 94 54 '(9 9 9 9)))
    (clairn.platform:canvas-fill-rounded-rect c 120 10 100 60 '(30 0 20 5) 200 40 40 0.8 0d0
                                              (list 125 18 90 44 '(25 0 12 0)))
    (clairn.platform:canvas-fill-rounded-rect c 10 90 60 40 '(20 20 20 20) 0 0 0 1 0d0
                                              (list 11 91 58 38 '(19 19 19 19)))))

(deftest gpu-draws-box-shadows
  (gpu-check (c)
    ;; blurred (6 px), spread, with the box cut out; an inset one; one
    ;; without the cut-out
    (clairn.platform:canvas-fill-rounded-rect c 16 14 92 52 '(10 10 10 10) 0 0 0 0.4 6d0
                                              (list 20 16 84 44 '(8 8 8 8)))
    (clairn.platform:canvas-push-clip c 130 10 90 60)
    (clairn.platform:canvas-fill-rounded-rect c 110 -10 130 100 '(0 0 0 0) 20 20 80 0.6 8d0
                                              (list 134 14 82 52 '(4 4 4 4)))
    (clairn.platform:canvas-pop-clip c)
    (clairn.platform:canvas-fill-rounded-rect c 30 95 120 40 '(20 20 20 20) 120 0 0 0.5 12.5d0)))

(deftest gpu-draws-gradients
  (gpu-check (c)
    (clairn.platform:canvas-fill-gradient c 10 10 100 40 90 '((0 255 136 0 1) (1 0 136 255 1)))
    (clairn.platform:canvas-fill-gradient c 120 10 100 40 135
                                          '((0 255 0 0 1) (0.5 255 0 0 1) (0.5 0 0 255 0.5)
                                            (1 0 200 0 1)))
    ;; tiles: repeated stripes, a radial and a conic gradient
    (clairn.platform:canvas-fill-gradient-tiles
     c 10 60 100 40 '(:linear 10 60 20 20 20 20 45 ((0 0 0 0 1) (0.5 0 0 0 1) (0.5 255 255 0 1)
                                                      (1 255 255 0 1))
                      nil))
    (clairn.platform:canvas-fill-gradient-tiles
     c 120 60 100 40 '(:linear 120 60 100 40 nil nil 0
                       ((0 255 0 0 1) (0.1 0 255 0 1) (0.2 255 0 0 1)) t))
    (clairn.platform:canvas-fill-gradient-tiles
     c 10 110 100 40 '(:radial 10 110 100 40 nil nil 50 20 50 20 ((0 255 255 255 1) (1 0 0 80 1))
                       nil))
    (clairn.platform:canvas-fill-gradient-tiles
     c 120 110 100 40 '(:conic 120 110 100 40 nil nil 50 20 0
                        ((0 255 0 0 1) (0.5 0 255 0 1) (1 0 0 255 1)) nil))))

(deftest gpu-draws-opacity-groups
  (gpu-check (c)
    (clairn.platform:canvas-fill-rect c 0 0 240 160 250 240 200)
    (clairn.platform:canvas-push-layer c 10 10 120 80 nil 0.5)
    (clairn.platform:canvas-fill-rect c 10 10 120 80 0 100 200)
    (clairn.platform:canvas-fill-rect c 40 30 60 40 200 0 0 0.7)
    ;; a group in the group
    (clairn.platform:canvas-push-layer c 60 40 100 80 nil 0.6)
    (clairn.platform:canvas-fill-rounded-rect c 60 40 100 80 '(10 10 10 10) 0 150 0)
    (clairn.platform:canvas-pop-layer c)
    (clairn.platform:canvas-pop-layer c)
    ;; rounded (overflow: hidden with radii)
    (clairn.platform:canvas-push-layer c 150 20 80 80 '(40 40 40 40) 0.8)
    (clairn.platform:canvas-fill-rect c 150 20 80 80 200 100 0)
    (clairn.platform:canvas-pop-layer c)))

(defparameter *gpu-styles-sheet*
  "body { margin: 0; font: 14px/18px sans-serif; background: #fafaf0 }
   div { margin: 10px; height: 30px }
   .b { border: 3px solid #357; border-radius: 12px }
   .s { box-shadow: 2px 4px 8px 3px rgba(0,0,0,.4); border-radius: 6px; background: #fff }
   .i { box-shadow: inset 0 0 10px 2px #a33; border-radius: 8px }
   .g { background: linear-gradient(30deg, #f80, #08f 60%, #fff) }
   .r { background: repeating-linear-gradient(45deg, #333 0 6px, #ee0 6px 12px) }
   .o { opacity: .6; background: #3a3 }")

(deftest gpu-draws-page-styles-without-fallback
  (when (clairn.platform:gpu-available-p)
    (let ((browser (gpu-test-browser
                    *gpu-styles-sheet*
                    "<div class=b>border</div><div class=s>shadow</div><div class=i>inset</div>
                     <div class=g>gradient</div><div class=r>stripes</div>
                     <div class=o>faded <b>text</b></div>"))
          (direct (clairn.platform:make-canvas 400 300))
          (drawn (clairn.platform:make-canvas 400 300))
          (clairn.platform:*gpu-fallbacks* (make-hash-table :test 'eq)))
      (browser-draw browser direct)
      (clairn.platform:gpu-render-to-canvas (recorded browser) drawn)
      (multiple-value-bind (small big) (pixel-difference direct drawn)
        (is (< small (* 0.001 400 300)))
        (is-equal 0 big))
      (is-equal 0 (hash-table-count clairn.platform:*gpu-fallbacks*)))))
