;;;; Tests of the software canvas of SBCL (src/platform/sbcl-canvas.lisp):
;;;; clips and layers that lie partly or wholly outside the canvas.  On
;;;; clysm the canvas is the Electron shell's, which the tests do not have.

(defpackage :clairn-tests/browser/canvas
  (:use :cl :clairn/test)
  (:import-from :clairn/platform #:canvas-draw-image #:canvas-draw-transformed
                                #:canvas-fill-gradient #:canvas-fill-mask #:canvas-fill-rect
                                #:canvas-fill-rounded-rect #:canvas-height #:canvas-pixels
                                #:canvas-pop-clip #:canvas-pop-layer #:canvas-push-clip
                                #:canvas-push-layer #:canvas-width #:make-canvas #:make-image))

(in-package :clairn-tests/browser/canvas)

(defparameter +canvas-width+ 40)
(defparameter +canvas-height+ 30)

;;; Rectangles (x y w h) around a 40x30 canvas: wholly outside on each
;;; side and at the corners, partly outside on each side, and covering it.
(defparameter +offside-rects+
  '((100 5 20 10) (-60 5 20 10) (5 100 20 10) (5 -60 20 10)
    (100 100 20 20) (-60 -60 20 20) (100 -60 20 20) (-60 100 20 20)
    (100 -60 20 500) (-60 -60 20 500) (-60 100 500 20) (-60 -60 500 20)
    (30 5 20 10) (-10 5 20 10) (5 25 20 10) (5 -5 20 10)
    (-10 -10 20 20) (30 20 20 20) (-10 -10 100 100) (40 0 0 30) (0 30 40 0)))

(defun pixel (canvas x y)
  (aref (canvas-pixels canvas) (+ (* y (canvas-width canvas)) x)))

(defun visible-pixels (canvas x y w h)
  "The pixels (x . y) of the canvas inside the rectangle."
  (let ((out '()))
    (dotimes (py (canvas-height canvas))
      (dotimes (px (canvas-width canvas))
        (when (and (<= x px) (< px (+ x w)) (<= y py) (< py (+ y h)))
          (push (cons px py) out))))
    out))

(defun check-painted (canvas rect color)
  "Inside RECT the canvas has COLOR, elsewhere it is still white."
  (destructuring-bind (x y w h) rect
    (let ((inside (visible-pixels canvas x y w h)))
      (dotimes (py (canvas-height canvas))
        (dotimes (px (canvas-width canvas))
          (let ((expected (if (member (cons px py) inside :test #'equal) color #xFFFFFF)))
            (unless (= expected (pixel canvas px py))
              (is-equal (list rect px py expected) (list rect px py (pixel canvas px py)))
              (return-from check-painted))))))
    (is t)))

(defun paint-everything (canvas)
  "Draw with every primitive over the whole canvas and beyond it."
  (canvas-fill-rect canvas -100 -100 300 300 255 0 0)
  (canvas-fill-rect canvas -100 -100 300 300 255 0 0 0.5)
  (canvas-fill-rounded-rect canvas -100 -100 300 300 '(5 5 5 5) 255 0 0)
  (canvas-fill-rounded-rect canvas -100 -100 300 300 '(5 5 5 5) 255 0 0 1 3d0)
  (canvas-fill-gradient canvas -100 -100 300 300 90 '((0 255 0 0 1) (1 255 0 0 1)))
  (let ((image (make-image :width 2 :height 2
                           :data (make-array 4 :element-type '(unsigned-byte 32)
                                               :initial-element #xFFFF0000))))
    (canvas-draw-image canvas image -100 -100 300 300)
    (canvas-draw-image canvas image -1 -1 2 2)
    (canvas-fill-mask canvas image -100 -100 300 300 255 0 0)))

#-(and clysm (not clysm-native))
(deftest canvas-clip-outside-the-canvas
  ;; a clip that lies outside the canvas draws nothing; one that lies
  ;; partly outside draws the part inside
  (dolist (rect +offside-rects+)
    (let ((canvas (make-canvas +canvas-width+ +canvas-height+)))
      (apply #'canvas-push-clip canvas rect)
      (paint-everything canvas)
      ;; nested: a clip inside an empty one stays empty
      (canvas-push-clip canvas 0 0 +canvas-width+ +canvas-height+)
      (paint-everything canvas)
      (canvas-pop-clip canvas)
      (canvas-pop-clip canvas)
      (check-painted canvas rect #xFF0000))))

#-(and clysm (not clysm-native))
(deftest canvas-layer-outside-the-canvas
  ;; a semi-transparent layer outside the canvas (it did run past the end
  ;; of the pixels when it lay to the right of the canvas)
  (dolist (rect +offside-rects+)
    (dolist (radii '(nil (4 4 4 4)))
      (let ((canvas (make-canvas +canvas-width+ +canvas-height+)))
        (apply #'canvas-push-layer canvas (append rect (list radii 1)))
        (paint-everything canvas)
        (canvas-push-layer canvas -100 -100 300 300 nil 0.5)
        (canvas-fill-rect canvas -100 -100 300 300 255 0 0)
        (canvas-pop-layer canvas)
        (canvas-pop-layer canvas)
        (unless radii
          (check-painted canvas rect #xFF0000))))))

#-(and clysm (not clysm-native))
(deftest canvas-layer-in-a-clip-outside-the-canvas
  ;; a layer inside a clip that lies past an edge
  (dolist (rect +offside-rects+)
    (let ((canvas (make-canvas +canvas-width+ +canvas-height+)))
      (apply #'canvas-push-clip canvas rect)
      (canvas-push-layer canvas 0 0 +canvas-width+ +canvas-height+ nil 0.5)
      (canvas-fill-rect canvas 0 0 +canvas-width+ +canvas-height+ 255 0 0)
      (canvas-pop-layer canvas)
      (canvas-pop-clip canvas)
      (check-painted canvas rect (pixel (let ((c (make-canvas 1 1)))
                                          (canvas-push-layer c 0 0 1 1 nil 0.5)
                                          (canvas-fill-rect c 0 0 1 1 255 0 0)
                                          (canvas-pop-layer c)
                                          c)
                                        0 0)))))

#-(and clysm (not clysm-native))
(deftest canvas-draw-transformed-rotates
  ;; a group turned by 90 degrees about the point 20, 15: the rectangle
  ;; 20..30 x 13..17 lands on 18..22 x 15..25, pixel for pixel; outside it
  ;; the canvas is as it was
  (let ((canvas (make-canvas +canvas-width+ +canvas-height+))
        (calls 0))
    (canvas-fill-rect canvas 0 0 +canvas-width+ +canvas-height+ 0 255 0)
    ;; x' = -(y - 15) + 20, y' = (x - 20) + 15
    (canvas-draw-transformed canvas 0 1 -1 0 35 -5 20 13 10 4
                             (lambda (target dx dy &optional (zoom 1))
                               ;; (drawn ZOOM times as large)
                               (incf calls)
                               (canvas-fill-rect target (* zoom (+ 20 dx)) (* zoom (+ 13 dy))
                                                 (* zoom 10) (* zoom 4) 255 0 0)))
    (is (plusp calls))
    (dotimes (py +canvas-height+)
      (dotimes (px +canvas-width+)
        (let ((expected (if (and (<= 18 px 21) (<= 15 py 24)) #xFF0000 #x00FF00)))
          (unless (= expected (pixel canvas px py))
            (is-equal (list px py expected) (list px py (pixel canvas px py)))
            (return-from canvas-draw-transformed-rotates)))))
    (is t)))

#-(and clysm (not clysm-native))
(deftest canvas-draw-transformed-keeps-transparency
  ;; what the group draws with alpha is blended over the canvas, as when
  ;; drawn without the transform (a mirror here)
  (let ((plain (make-canvas 10 10)) (mirrored (make-canvas 10 10)))
    (dolist (c (list plain mirrored))
      (canvas-fill-rect c 0 0 10 10 0 0 255))
    (canvas-fill-rect plain 0 0 10 10 255 0 0 0.5)
    (canvas-draw-transformed mirrored -1 0 0 1 10 0 0 0 10 10
                             (lambda (target dx dy &optional (zoom 1))
                               (canvas-fill-rect target (* zoom dx) (* zoom dy)
                                                 (* zoom 10) (* zoom 10) 255 0 0 0.5)))
    (is-equal (pixel plain 5 5) (pixel mirrored 5 5))
    (is-equal (pixel plain 0 0) (pixel mirrored 0 0))))

#-(and clysm (not clysm-native))
(deftest canvas-layer-with-a-gradient-mask
  ;; what is drawn in a masked layer is kept by the gradient's alpha: all
  ;; of it on the left, none of it on the right
  (let ((canvas (make-canvas +canvas-width+ +canvas-height+)))
    (canvas-push-layer canvas 0 0 +canvas-width+ +canvas-height+ nil 1
                       (list (list (list :add :alpha nil
                                         (list :linear 0 0 +canvas-width+ +canvas-height+
                                               nil nil 90d0
                                               '((0d0 0 0 0 1d0) (1d0 0 0 0 0d0)) nil)))))
    (canvas-fill-rect canvas -10 -10 100 100 255 0 0)
    (canvas-pop-layer canvas)
    (is (< (ldb (byte 8 8) (pixel canvas 0 10)) 10))
    (let ((g (ldb (byte 8 8) (pixel canvas 20 10))))
      (is (< 110 g 145)))
    (is (> (ldb (byte 8 8) (pixel canvas 39 10)) 245))
    (is (= (ldb (byte 8 16) (pixel canvas 39 10)) 255))))

#-(and clysm (not clysm-native))
(deftest canvas-layer-with-mask-layers
  ;; two layers: an opaque white one clipped to the left half, under one
  ;; that is opaque everywhere, put on it with subtract (luminance of
  ;; white: 1): only the right half is drawn
  (flet ((solid (r g b)
           (list :linear 0 0 +canvas-width+ +canvas-height+ nil nil 90d0
                 (list (list 0d0 r g b 1d0) (list 1d0 r g b 1d0)) nil)))
    (let ((canvas (make-canvas +canvas-width+ +canvas-height+)))
      (canvas-push-layer canvas 0 0 +canvas-width+ +canvas-height+ nil 1
                         (list (list (list :subtract :alpha nil (solid 0 0 0))
                                     (list :add :luminance (list 0 0 20 +canvas-height+)
                                           (solid 255 255 255)))))
      (canvas-fill-rect canvas -10 -10 100 100 255 0 0)
      (canvas-pop-layer canvas)
      (is (= (ldb (byte 8 8) (pixel canvas 5 10)) 255))
      (is (= (ldb (byte 8 8) (pixel canvas 30 10)) 0)))
    ;; the luminance of black is 0: nothing is drawn
    (let ((canvas (make-canvas +canvas-width+ +canvas-height+)))
      (canvas-push-layer canvas 0 0 +canvas-width+ +canvas-height+ nil 1
                         (list (list (list :add :luminance nil (solid 0 0 0)))))
      (canvas-fill-rect canvas -10 -10 100 100 255 0 0)
      (canvas-pop-layer canvas)
      (is (= (ldb (byte 8 8) (pixel canvas 5 10)) 255)))))
