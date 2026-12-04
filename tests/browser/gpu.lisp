;;;; Tests of drawing with the GPU (src/platform/gpu.lisp): what a canvas
;;;; records is what it would have rasterized, and the GPU draws it as the
;;;; software rasterizer does (when a GPU device can be made: a window
;;;; system and SDL3's GPU API).

(defpackage :clairn-tests/browser/gpu
  (:use :cl :clairn.test)
  (:import-from :clairn/browser #:browser-draw #:browser-settle #:browser-show-document
                               #:make-blank-document #:make-browser)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/paint/paint)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/script/element))

(in-package :clairn-tests/browser/gpu)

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
      (clairn/script/element::set-inner-html (clairn.dom:document-body document) html))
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

;;; What the frames keep for the next (the array of the quads, the textures
;;; of the groups, the transfer buffers)

(defun gpu-frame-of (draw &key (width 240) (height 160))
  "The FRAME-BUILD of what DRAW draws on a recording canvas."
  (let ((recording (clairn.platform:make-canvas width height)))
    (clairn.platform:canvas-start-recording recording)
    (funcall draw recording)
    (clairn/platform/gpu::build-recording clairn/platform/gpu::*gpu*
                                      (clairn.platform:canvas-stop-recording recording)
                                      width height)))

(deftest gpu-quads-do-not-keep-the-last-frames-fields
  (when (clairn.platform:gpu-available-p)
    ;; a frame whose first quads have radii and the fields of a gradient
    (gpu-frame-of (lambda (c)
                    (clairn.platform:canvas-fill-gradient
                     c 10 10 100 40 135 '((0 255 0 0 1) (1 0 0 255 1)))
                    (clairn.platform:canvas-fill-rounded-rect c 10 10 100 40 '(9 9 9 9) 0 0 0)))
    ;; then one of a plain rectangle where they were: its fields are its own
    (let* ((fb (gpu-frame-of (lambda (c) (clairn.platform:canvas-fill-rect c 10 10 100 40 0 0 0))))
           (floats (clairn/platform/gpu::fb-floats fb)))
      (is-equal 1 (clairn/platform/gpu::fb-quad-count fb))
      (is-equal '(10.0 10.0 110.0 50.0) (loop for i below 4 collect (aref floats i)))
      (is-equal '(60.0 30.0 50.0 20.0) (loop for i from 12 below 16 collect (aref floats i)))
      (is (every #'zerop (subseq floats 16 33))))))

(defun gpu-group-drawing (r g b)
  (lambda (c)
    (clairn.platform:canvas-fill-rect c 0 0 240 160 250 250 250)
    (clairn.platform:canvas-push-layer c 30 20 77 55 nil 0.5)
    (clairn.platform:canvas-fill-rect c 30 20 77 55 r g b)
    (clairn.platform:canvas-fill-rect c 50 30 20 20 b g r)
    (clairn.platform:canvas-pop-layer c)))

(defun gpu-plain-frames (n)
  (dotimes (i n)
    (clairn.platform:gpu-render-to-canvas
     (let ((c (clairn.platform:make-canvas 16 16)))
       (clairn.platform:canvas-start-recording c)
       (clairn.platform:canvas-fill-rect c 0 0 16 16 1 2 3)
       (clairn.platform:canvas-stop-recording c))
     (clairn.platform:make-canvas 16 16))))

(deftest gpu-keeps-the-textures-of-groups
  (when (clairn.platform:gpu-available-p)
    (gpu-plain-frames 12)
    (let ((count (clairn/platform/gpu::gpu-group-texture-count)))
      (is-equal 0 count)
      ;; frames of a group of the same size, drawn on the same texture
      ;; (cleared each time: what it drew last is not seen)
      (dolist (color '((0 100 200) (200 30 30) (0 0 0) (255 255 255)))
        (multiple-value-bind (small big fallbacks)
            (gpu-compare (apply #'gpu-group-drawing color))
          (is (< small (* 0.001 240 160)))
          (is-equal 0 big)
          (is-equal 0 fallbacks))
        (is-equal 1 (clairn/platform/gpu::gpu-group-texture-count)))
      ;; released when no group of the size was drawn for a while
      (gpu-plain-frames 12)
      (is-equal 0 (clairn/platform/gpu::gpu-group-texture-count)))))

(deftest gpu-uploads-several-textures-in-a-frame
  ;; glyphs new to the atlas, an image and the stops of gradients: put in
  ;; one transfer buffer, each at its place
  (gpu-check (c)
    (let ((font (clairn.platform:open-font '("sans-serif") 23.5d0 700 nil))
          (octets (make-array (* 4 7 5) :element-type '(unsigned-byte 8))))
      (dotimes (i (* 7 5))
        (setf (aref octets (* 4 i)) (mod (* i 37) 256)
              (aref octets (+ (* 4 i) 1)) (mod (* i 11) 256)
              (aref octets (+ (* 4 i) 2)) 90
              (aref octets (+ (* 4 i) 3)) 255))
      (clairn.platform:canvas-fill-rect c 0 0 240 160 255 255 255)
      (clairn.platform:canvas-draw-text c font "Qzjx#&%" 0 7 8 30 20 20 20)
      (clairn.platform:canvas-fill-gradient c 10 50 100 30 90
                                            '((0 255 0 0 1) (0.3 0 255 0 1) (1 0 0 255 1)))
      (clairn.platform:canvas-draw-image c (clairn.platform:make-image-from-rgba 7 5 octets)
                                         130 50 7 5)
      (clairn.platform:canvas-draw-text c font "Wvkq" 0 4 8 120 120 0 60)
      (clairn.platform:canvas-fill-gradient c 120 90 100 30 0
                                            '((0 0 0 0 1) (1 250 200 0 1))))))

(deftest rounded-dashed-border-polygons
  ;; the dashes on the curves are polygons, the others rectangles; the
  ;; GPU draws them as the rasterizer (when a device can be made)
  (flet ((draw (canvas)
           (clairn/paint/paint::render-rounded-dashed-border
            canvas 10d0 10d0 200d0 70d0 '(6d0 6d0 6d0 6d0) (clairn.css:make-color 200 0 0)
            :dashed '(24d0 24d0 24d0 24d0))))
    (let ((recording (clairn.platform:make-canvas 240 100)))
      (clairn.platform:canvas-start-recording recording)
      (draw recording)
      (let ((ops (map 'list #'cdr (clairn/platform/gpu::recording-ops
                                   (clairn.platform:canvas-stop-recording recording)))))
        (is (find 'clairn.platform:canvas-fill-polygon ops :key #'first))
        (is (find 'clairn.platform:canvas-fill-rect ops :key #'first))))
    (when (clairn.platform:gpu-available-p)
      (multiple-value-bind (small big)
          (gpu-compare #'draw)
        (is (< small (* 0.001 240 160)))
        (is-equal 0 big)))))
