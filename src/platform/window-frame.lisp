;;;; The frame that Clairn draws on its windows where the system draws none:
;;;; on GNOME's Wayland, whose compositor (mutter) leaves the frames to the
;;;; programs.  SDL would draw them with libdecor, whose plugin draws the
;;;; frame and its shadow again for each size the compositor proposes while
;;;; the user drags an edge (about 10 ms for a window of 1000 x 700 at a
;;;; scale of 1.25); SDL handles each such proposal before it returns, so
;;;; while they come faster than that the window gets no event until the
;;;; drag ends (issue #310).  The window is borderless instead, and this
;;;; frame is its title bar: the title, and the buttons to minimize,
;;;; maximize and close.  The rest (moving it by the title bar, resizing
;;;; it by its edges) the compositor does, as SDL's hit test asks
;;;; (FRAME-HIT; sbcl-window.lisp).
;;;;
;;;; Here only what is drawn and where things are, in px of the window;
;;;; sbcl-window.lisp gives the frame its events.

(defpackage :clairn/platform/window-frame
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:canvas-draw-text #:canvas-fill-polygon
                                        #:canvas-fill-rect #:canvas-fill-rounded-rect
                                        #:font-ascent #:font-descent #:open-font #:text-width)
  (:export #:+title-bar-height+ #:frame #:make-frame #:frame-title #:frame-active
           #:frame-maximized #:frame-hover #:frame-pressed #:frame-hit #:frame-button-at
           #:frame-title-x #:draw-frame))

(in-package :clairn/platform/window-frame)

(defconstant +title-bar-height+ 37 "The height of the title bar, px.")

(defconstant +edge+ 5
  "How far from an edge of the window the pointer resizes it (inside it:
the window has no border nor shadow outside).")

(defconstant +corner+ 16 "How far along an edge from a corner the pointer resizes from the corner.")

(defconstant +button-size+ 24)
(defconstant +button-gap+ 10)
(defconstant +button-margin+ 8 "From the right edge to the last button.")

(defstruct frame
  (title "")
  (active t)        ; the window has the keyboard (else the bar is paler)
  (maximized nil)   ; (the middle button restores; no edges to resize)
  (hover nil)       ; the button under the pointer: :minimize, :maximize, :close or NIL
  (pressed nil))    ; the button pressed (until the release)

(defparameter *buttons* '(:close :maximize :minimize) "The buttons, from the right.")

(defun button-x (width button)
  "The left of BUTTON in a window WIDTH px wide."
  (- width +button-margin+ +button-size+
     (* (position button *buttons*) (+ +button-size+ +button-gap+))))

(defun button-y ()
  (floor (- +title-bar-height+ +button-size+) 2))

(defun frame-button-at (width x y)
  "The button at X, Y of a window WIDTH px wide, or NIL."
  (let ((top (button-y)))
    (and (<= top y (+ top +button-size+ -1))
         (find-if (lambda (button)
                    (let ((left (button-x width button)))
                      (<= left x (+ left +button-size+ -1))))
                  *buttons*))))

(defun frame-hit (frame width height x y &key fullscreen)
  "What the pointer at X, Y does in a window WIDTH x HEIGHT with FRAME: one
of :NORMAL (the window, or a button of the frame, gets the click),
:DRAGGABLE (it moves the window), :RESIZE-TOP-LEFT, :RESIZE-TOP,
:RESIZE-TOP-RIGHT, :RESIZE-RIGHT, :RESIZE-BOTTOM-RIGHT, :RESIZE-BOTTOM,
:RESIZE-BOTTOM-LEFT, :RESIZE-LEFT.  A window that fills the screen has no
frame; a maximized one has no edges."
  (when fullscreen
    (return-from frame-hit :normal))
  (unless (frame-maximized frame)
    (let ((left (< x +edge+)) (right (>= x (- width +edge+)))
          (top (< y +edge+)) (bottom (>= y (- height +edge+)))
          (near-left (< x +corner+)) (near-right (>= x (- width +corner+)))
          (near-top (< y +corner+)) (near-bottom (>= y (- height +corner+))))
      (cond ((or (and top near-left) (and left near-top)) (return-from frame-hit :resize-top-left))
            ((or (and top near-right) (and right near-top)) (return-from frame-hit :resize-top-right))
            ((or (and bottom near-left) (and left near-bottom))
             (return-from frame-hit :resize-bottom-left))
            ((or (and bottom near-right) (and right near-bottom))
             (return-from frame-hit :resize-bottom-right))
            (top (return-from frame-hit :resize-top))
            (bottom (return-from frame-hit :resize-bottom))
            (left (return-from frame-hit :resize-left))
            (right (return-from frame-hit :resize-right)))))
  (if (and (< y +title-bar-height+) (not (frame-button-at width x y)))
      :draggable
      :normal))

;;; ---- drawing

(defun title-font ()
  (open-font '(:system-ui :sans-serif) 14 700 nil))

(defun fitting-title (font title room)
  "TITLE, or its beginning followed by an ellipsis, in ROOM px of FONT."
  (if (<= (text-width font title) room)
      title
      (let ((end (length title)))
        (loop while (and (plusp end)
                         (> (text-width font (concatenate 'string (subseq title 0 end) "…")) room))
              do (decf end))
        (if (plusp end) (concatenate 'string (subseq title 0 end) "…") ""))))

(defun frame-title-x (font title width)
  "Two values: the title as it is shown (perhaps cut) and its left, in a
window WIDTH px wide: centred on the window, else as near the centre as
the buttons let it."
  (let* ((left +button-margin+)
         (right (- (button-x width (car (last *buttons*))) +button-gap+))
         (shown (fitting-title font title (max 0 (- right left))))
         (w (text-width font shown))
         (x (/ (- width w) 2)))
    (values shown (max left (min x (- right w))))))

(defun line (canvas x0 y0 x1 y1 r g b)
  "A stroke 1.5 px wide from X0,Y0 to X1,Y1."
  (let* ((dx (- x1 x0)) (dy (- y1 y0))
         (length (sqrt (+ (* dx dx) (* dy dy))))
         (nx (* 0.75 (/ (- dy) length))) (ny (* 0.75 (/ dx length))))
    (canvas-fill-polygon canvas (list (+ x0 nx) (+ y0 ny) (+ x1 nx) (+ y1 ny)
                                      (- x1 nx) (- y1 ny) (- x0 nx) (- y0 ny))
                         r g b)))

(defun square (canvas x y size r g b)
  "The outline of a square SIZE px wide whose top left is X, Y."
  (let ((x1 (+ x size)) (y1 (+ y size)))
    (line canvas (- x 0.75) y (+ x1 0.75) y r g b)
    (line canvas (- x 0.75) y1 (+ x1 0.75) y1 r g b)
    (line canvas x y x y1 r g b)
    (line canvas x1 y x1 y1 r g b)))

(defun draw-button (canvas frame button x y)
  "BUTTON with its top left at X, Y: a disc, darker under the pointer and
while it is pressed, and its sign."
  (let ((alpha (cond ((eq (frame-pressed frame) button) 0.25)
                     ((eq (frame-hover frame) button) 0.15)
                     (t 0.08)))
        (cx (+ x (/ +button-size+ 2))) (cy (+ y (/ +button-size+ 2)))
        (ink (if (frame-active frame) 46 120)))
    (canvas-fill-rounded-rect canvas x y +button-size+ +button-size+
                              (make-list 4 :initial-element (/ +button-size+ 2)) 0 0 0 alpha)
    (ecase button
      (:close
       (line canvas (- cx 4) (- cy 4) (+ cx 4) (+ cy 4) ink ink ink)
       (line canvas (+ cx 4) (- cy 4) (- cx 4) (+ cy 4) ink ink ink))
      (:minimize
       (line canvas (- cx 4.5) (+ cy 3.5) (+ cx 4.5) (+ cy 3.5) ink ink ink))
      (:maximize
       (if (frame-maximized frame)
           ;; (restore: two squares, one behind the other)
           (progn (square canvas (- cx 4.5) (- cy 2.5) 7 ink ink ink)
                  (line canvas (- cx 2.5) (- cy 4.5) (+ cx 4.5) (- cy 4.5) ink ink ink)
                  (line canvas (+ cx 4.5) (- cy 5.25) (+ cx 4.5) (+ cy 2.5) ink ink ink))
           (square canvas (- cx 4.5) (- cy 4.5) 9 ink ink ink))))))

(defun draw-frame (canvas frame width &key (top 0))
  "Draw the title bar of FRAME for a window WIDTH px wide on CANVAS, its
top at TOP."
  (let ((background (if (frame-active frame) 235 246))
        (ink (if (frame-active frame) 46 140))
        (font (title-font)))
    (canvas-fill-rect canvas 0 top width +title-bar-height+ background background background)
    (canvas-fill-rect canvas 0 (+ top +title-bar-height+ -1) width 1 214 214 214)
    (multiple-value-bind (shown x) (frame-title-x font (frame-title frame) width)
      (let ((baseline (+ top (round (+ +title-bar-height+ (font-ascent font) (- (font-descent font)))
                                    2))))
        (canvas-draw-text canvas font shown 0 (length shown) x baseline ink ink ink)))
    (dolist (button *buttons*)
      (draw-button canvas frame button (button-x width button) (+ top (button-y))))))
