;;;; Reading the result of layout: rectangles of elements, hit testing.

(defpackage :clairn/layout/dump
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:*box-styles-generation* #:*layer-piece* #:box
                #:box-absolute-position #:box-absolute-rect #:box-border-bottom #:box-border-left
                #:box-border-right #:box-border-top #:box-children #:box-container
                #:box-content-height #:box-content-width #:box-content-x #:box-content-y
                #:box-fragments #:box-height #:box-kind #:box-lines #:box-margin-left
                #:box-margin-right #:box-node #:box-padding-bottom #:box-padding-left
                #:box-padding-right #:box-padding-top #:box-parent #:box-plist #:box-pseudo
                #:box-scroll-offset #:box-style #:box-text #:box-width #:box-x #:box-y #:do-boxes
                #:fixed-containing-block #:font-line-height #:frag #:frag-baseline #:frag-box
                #:frag-end #:frag-font #:frag-height #:frag-kind #:frag-start #:frag-text
                #:frag-width #:frag-x #:frag-y #:inline-level-p #:line #:line-fragments
                #:line-height #:line-width #:line-x #:line-y #:sref #:style-font)
  (:import-from :clairn/layout/sizing #:absolutely-positioned-p #:box-gutter #:pair-kerning #:px
                #:scrolls-from-the-right-style-p #:vertical-rl-style-p #:vertical-style-p
                #:vertical-text-width)
  (:import-from :clairn/layout/transform #:box-backface-hidden-p #:box-page-homography
                #:box-paint-transform #:box-transformed-point #:h3-apply #:h3-inverse)
  (:import-from :clairn/layout/stacking #:box-clips-p #:box-hit-extent #:box-paint-children
                #:fragment-layer #:layer-3d-chain #:layer-box #:layer-placement #:layered-box-p
                #:piece-of-box-p #:point-in-polygon-p #:stacking-context-p #:stacking-layers)
  (:import-from :clairn/css #:+clip+ #:+direction+ #:+float+ #:+letter-spacing+ #:+overflow-x+ #:+overflow-y+ #:+pointer-events+
                #:+position+ #:+scroll-margin-bottom+ #:+scroll-margin-left+
                #:+scroll-margin-right+ #:+scroll-margin-top+ #:+scroll-padding-bottom+
                #:+scroll-padding-left+ #:+scroll-padding-right+ #:+scroll-padding-top+
                #:+text-combine-upright+ #:+text-orientation+ #:+visibility+ #:origin-x
                #:+writing-mode+ #:origin-y #:pending #:resolve-lp-or-zero
                #:transformed-style-p)
  (:import-from :clairn/dom #:element-box #:element-local-name #:element-namespace #:element-p
                #:element-style #:node-parent #:node-plist #:text-data #:text-p)
  (:import-from :clairn/platform)
  (:export #:*char-under-point* #:*frame-hit-test* #:*svg-element-rect* #:box-clip-rect
           #:box-min-scroll-x #:box-min-scroll-y #:box-positioned-p #:box-scroll-extent #:box-scroll-limits
           #:box-scrollable-p #:content-extent #:control-caret-rect #:control-row-edge-index
           #:control-selection-rects #:control-text-index #:control-vertical-index #:dump-boxes
           #:editable-caret-rect #:editable-row-edge-place #:editable-vertical-place
           #:element-layout-rect #:element-rect #:element-rects #:element-scroll-margins
           #:element-scroll-paddings #:forget-scroll-reach #:hit-test #:inside-fixed-p
           #:mark-viewport-overflow #:scroll-box-by #:scroll-container-at #:scroll-text-area
           #:scroll-text-field #:text-node-rects #:text-position-at #:text-selection-rects
           #:viewport-fixed-p #:viewport-overflow-x))
(in-package :clairn/layout/dump)

(defun fixed-box-p (box)
  "True when BOX is position: fixed."
  (and (box-style box) (eq (sref (box-style box) +position+) :fixed)))

(defun viewport-fixed-p (box)
  "True when BOX is position: fixed and its containing block is the
viewport (no ancestor with a transform, a filter ... is)."
  (and (fixed-box-p box) (box-parent box) (null (fixed-containing-block box))))

(defun inside-fixed-p (box)
  "True when BOX or one of its ancestors is position: fixed relative to
the viewport: BOX is drawn relative to the viewport, and does not move
when the page scrolls."
  (do ((b box (box-parent b)))
      ((null b) nil)
    (when (viewport-fixed-p b) (return t))))

(defun untransformed-point (box bx by x y)
  "The point X, Y in the coordinates of BOX (border box at BX, BY) before
its transform, or NIL when its transform does not change it."
  (let ((h (box-page-homography box bx by)))
    (when h
      (let ((inverse (h3-inverse h)))
        (return-from untransformed-point
          (if inverse
              (multiple-value-bind (ux uy q) (h3-apply inverse x y)
                ;; (a point the plane of BOX does not reach)
                (if (<= q 1d-6)
                    (values most-negative-double-float most-negative-double-float)
                    (values ux uy)))
              (values most-negative-double-float most-negative-double-float))))))
  (multiple-value-bind (a b c d ox oy) (box-paint-transform box)
    (when a
      (let ((det (- (* a d) (* b c))))
        (if (< (abs det) 1d-12)
            (values most-negative-double-float most-negative-double-float)
            (let ((px (- x bx ox)) (py (- y by oy)))
              (values (+ bx ox (/ (- (* d px) (* c py)) det))
                      (+ by oy (/ (- (* a py) (* b px)) det)))))))))

(defvar *svg-element-rect* nil
  "A function of an element drawn in an inline <svg> (with no box of its
own), the <svg> element and the size of its content box: the rectangle
(x0 y0 x1 y1) that the element covers, in px of that content box, or NIL.
(Set by the browser, which knows SVG geometry.)")

(defun transformed-box-rect (box x y w h)
  "The rectangle X, Y, W, H in page coordinates (inside BOX), as the
transforms of BOX and its ancestors show it: the bounding box of its
corners transformed, from the inside out."
  (let ((corners (list (cons x y) (cons (+ x w) y)
                       (cons x (+ y h)) (cons (+ x w) (+ y h))))
        (transformed nil))
    (do ((b box (box-parent b)))
        ((null b))
      (when (box-paint-transform b)
        (setf transformed t)
        (multiple-value-bind (bx by) (box-absolute-position b)
          (dolist (corner corners)
            (multiple-value-bind (cx cy)
                (box-transformed-point b bx by (car corner) (cdr corner))
              (setf (car corner) cx (cdr corner) cy))))))
    (if transformed
        (let ((xs (mapcar #'car corners)) (ys (mapcar #'cdr corners)))
          (values (reduce #'min xs) (reduce #'min ys)
                  (- (reduce #'max xs) (reduce #'min xs))
                  (- (reduce #'max ys) (reduce #'min ys))))
        (values x y w h))))

(defun svg-element-rect (element scroll-x scroll-y)
  "As ELEMENT-RECT, for an element in an inline <svg> that has no box of
its own: what it draws (*SVG-ELEMENT-RECT*), placed in the box of the
<svg>; NIL when it is not in one or draws nothing."
  (when *svg-element-rect*
    (let ((svg (do ((p (node-parent element) (node-parent p)))
                   ((not (and (element-p p) (eq (clairn/dom:element-namespace p) :svg))) nil)
                 (when (element-box p) (return p)))))
      (when (and svg (string= (element-local-name svg) "svg"))
        (let* ((box (element-box svg))
               (rect (funcall *svg-element-rect* element svg
                              (box-content-width box) (box-content-height box))))
          (when rect
            (multiple-value-bind (bx by) (box-absolute-position box)
              (destructuring-bind (x0 y0 x1 y1) rect
                (multiple-value-bind (x y w h)
                    (transformed-box-rect box (+ bx (box-content-x box) x0)
                                          (+ by (box-content-y box) y0)
                                          (- x1 x0) (- y1 y0))
                  (if (inside-fixed-p box)
                      (list (+ x scroll-x) (+ y scroll-y) w h)
                      (list x y w h)))))))))))

(defun element-rect (element &key (scroll-x 0d0) (scroll-y 0d0) (transforms t))
  "x, y, width, height of ELEMENT's border box in page coordinates with
the page scrolled by SCROLL-X, SCROLL-Y (getBoundingClientRect plus the
scroll): a box inside a fixed box moves with the scroll.  For an element
drawn in an inline <svg>, the box of what it draws.  Zeros when it has no
box.  TRANSFORMS NIL: without the transforms of ELEMENT and its ancestors."
  (let ((box (element-box element)))
    (if box
        (multiple-value-bind (x y w h) (box-absolute-rect box)
          ;; a ruby whose annotation hangs over its neighbours: without
          ;; the parts that hang over
          (when (eq (box-kind box) :ruby)
            (let ((left (max 0d0 (- (box-margin-left box))))
                  (right (max 0d0 (- (box-margin-right box)))))
              (incf x left)
              (decf w (+ left right))))
          ;; the base of a ruby (<rb>) is as wide as the ruby with its
          ;; annotation: the base is set with space around its characters
          (let* ((base (box-parent box))
                 (ruby (and base (null (box-node base)) (box-parent base))))
            (when (and ruby (eq (box-kind ruby) :ruby) (eq (box-kind box) :inline)
                       (eq (getf (box-plist ruby) :base) base)
                       (string= (element-local-name element) "rb"))
              (multiple-value-bind (rx ry) (box-absolute-position ruby)
                (declare (ignore ry))
                (setf x rx w (box-width ruby)))))
          ;; the boxes that a transform scales, rotates or skews
          (if transforms
              (multiple-value-setq (x y w h) (transformed-box-rect box x y w h))
              (multiple-value-bind (dx dy) (box-transform-shift-total box)
                (decf x dx)
                (decf y dy)))
          (if (inside-fixed-p box)
              (values (+ x scroll-x) (+ y scroll-y) w h)
              (values x y w h)))
        (let ((rect (and (element-p element) (eq (clairn/dom:element-namespace element) :svg)
                         (svg-element-rect element scroll-x scroll-y))))
          (if rect
              (values-list rect)
              (values 0d0 0d0 0d0 0d0))))))

(defun box-transform-shift-total (box)
  "How far the transforms of BOX and of its containers move it, as the
layout adds them to the positions of the boxes (SHIFT-BY-TRANSFORM): dx dy."
  (let ((dx 0d0) (dy 0d0))
    (do ((b box (box-container b)))
        ((null b) (values dx dy))
      (let ((shift (getf (box-plist b) :transform-shift)))
        (when shift
          (incf dx (car shift))
          (incf dy (cdr shift)))))))

(defun element-layout-rect (element &key (scroll-x 0d0) (scroll-y 0d0))
  "As ELEMENT-RECT, without the transforms of ELEMENT and its ancestors:
where the layout puts its border box (offsetLeft, offsetWidth ...)."
  (element-rect element :scroll-x scroll-x :scroll-y scroll-y :transforms nil))

(defun dump-boxes (root &optional (out *standard-output*) (depth 0))
  "Print the box tree under ROOT with the page coordinates of each box."
  (multiple-value-bind (x y w h) (box-absolute-rect root)
    (format out "~&~V@T~(~A~)~@[ <~A>~]~@[ ~S~] ~,2F,~,2F ~,2Fx~,2F~%"
            (* 2 depth) (box-kind root)
            (let ((node (box-node root)))
              (and (element-p node) (element-local-name node)))
            (and (eq (box-kind root) :text)
                 (let ((text (box-text root)))
                   (if (> (length text) 30) (subseq text 0 30) text)))
            x y w h))
  (dolist (child (box-children root))
    (dump-boxes child out (1+ depth))))

;;; ---- hit testing

(defun mark-viewport-overflow (root)
  "The overflow of the root element's box ROOT, or of body when the
root's is visible, applies to the viewport: mark those boxes as not
clipping."
  (flet ((visible (box)
           (and (eq (sref (box-style box) +overflow-x+) :visible)
                (eq (sref (box-style box) +overflow-y+) :visible))))
    (setf (getf (box-plist root) :no-clip) t)
    (when (visible root)
      (let ((body (find-if (lambda (b)
                             (let ((node (box-node b)))
                               (and (element-p node) (null (box-pseudo b))
                                    (string= (element-local-name node) "body"))))
                           (box-children root))))
        (when body (setf (getf (box-plist body) :no-clip) t))))))

(defun viewport-overflow-x (viewport)
  "The overflow-x that applies to the viewport: that of the root element,
or of body when the root's overflow is visible.  (Hidden or clip: the
user does not scroll the page across.)"
  (let ((root (first (box-children viewport))))
    (if (and root (box-style root))
        (flet ((visible (box)
                 (and (eq (sref (box-style box) +overflow-x+) :visible)
                      (eq (sref (box-style box) +overflow-y+) :visible))))
          (let ((box (if (visible root)
                         (or (find-if (lambda (b)
                                        (let ((node (box-node b)))
                                          (and (element-p node) (null (box-pseudo b))
                                               (box-style b)
                                               (string= (element-local-name node) "body"))))
                                      (box-children root))
                             root)
                         root)))
            (sref (box-style box) +overflow-x+)))
        :visible)))

(defun content-extent (viewport)
  "The right and bottom edges of everything that can be scrolled to: the
boxes and lines that are not inside a clipping box.  Fixed boxes do not
count.  The third value is the left edge (0 or less)."
  (let ((right 0d0) (bottom 0d0) (left 0d0))
    (labels ((note (x y w h)
               (when (and (plusp w) (plusp h))
                 (setf right (max right (+ x w)) bottom (max bottom (+ y h))
                       left (min left x))))
             (walk (box ox oy)
               ;; OX, OY: the origin of BOX's coordinates
               (let* ((inline (eq (box-kind box) :inline))
                      (bx (if inline ox (+ ox (box-x box))))
                      (by (if inline oy (+ oy (box-y box))))
                      (style (box-style box)))
                 (unless (or (member (box-kind box) '(:text :br))
                             (and style (box-node box) (viewport-fixed-p box)))
                   (unless inline
                     (note bx by (box-width box) (box-height box)))
                   (unless (box-clips-p box)
                     (dolist (line (box-lines box))
                       (note (+ bx (line-x line)) (+ by (line-y line))
                             (line-width line) (line-height line)))
                     (dolist (child (box-children box))
                       (walk child bx by)))))))
      (dolist (child (box-children viewport))
        (walk child 0d0 0d0)))
    (values right bottom left)))

(defun box-clip-rect (box)
  "The rectangle that the clip property of BOX (absolutely positioned)
clips it and its contents to, relative to its border box: x, y, width,
height; or NIL.  An auto edge is the edge of the border box."
  (let* ((style (box-style box))
         (clip (and style (sref style +clip+))))
    (when (and (consp clip) (eq (car clip) :rect)
               (member (sref style +position+) '(:absolute :fixed))
               (not (member (box-kind box) '(:text :inline))))
      (destructuring-bind (top right bottom left) (rest clip)
        (flet ((edge (value auto)
                 (if (realp value) (coerce value 'double-float) auto)))
          (let ((x0 (edge left 0d0)) (y0 (edge top 0d0))
                (x1 (edge right (box-width box))) (y1 (edge bottom (box-height box))))
            (values x0 y0 (max 0d0 (- x1 x0)) (max 0d0 (- y1 y0)))))))))

(defun box-positioned-p (box)
  (let ((style (box-style box)))
    (and style (box-node box)
         (not (member (box-kind box) '(:text :marker :br :viewport)))
         (or (not (eq (sref style +position+) :static))
             ;; a transformed box is painted like a positioned one (it
             ;; makes a stacking context)
             (and (transformed-style-p style)
                  (not (eq (box-kind box) :inline)))))))

;;; ---- scroll containers

(defun element-scroll-margins (element)
  "The scroll-margin of ELEMENT (top right bottom left, px) that
scrollIntoView() and fragments add around its border box."
  (let ((style (element-style element)))
    (if style
        (values (resolve-lp-or-zero (sref style +scroll-margin-top+) 0d0)
                (resolve-lp-or-zero (sref style +scroll-margin-right+) 0d0)
                (resolve-lp-or-zero (sref style +scroll-margin-bottom+) 0d0)
                (resolve-lp-or-zero (sref style +scroll-margin-left+) 0d0))
        (values 0d0 0d0 0d0 0d0))))

(defun element-scroll-paddings (element width height)
  "The scroll-padding of the scroll container ELEMENT (top right bottom
left, px; auto is 0) whose scrollport is WIDTH x HEIGHT: what
scrollIntoView() and fragments keep out of its view.  (For the page, the
root element's.)"
  (let ((style (and element (element-style element))))
    (flet ((side (index basis)
             (max 0d0 (resolve-lp-or-zero (sref style index) basis))))
      (if style
          (values (side +scroll-padding-top+ height) (side +scroll-padding-right+ width)
                  (side +scroll-padding-bottom+ height) (side +scroll-padding-left+ width))
          (values 0d0 0d0 0d0 0d0)))))

(defun box-scrollable-p (box)
  "True when BOX is a scroll container the user can scroll (overflow auto
or scroll on an element)."
  (let ((style (box-style box)) (node (box-node box)))
    (and style node (null (box-pseudo box)) (element-p node)
         (not (member (box-kind box) '(:viewport :text :inline)))
         (or (member (sref style +overflow-y+) '(:auto :scroll))
             (member (sref style +overflow-x+) '(:auto :scroll)))
         (not (getf (box-plist box) :no-clip)))))

(defun fixed-outside-p (fixed box)
  "True when FIXED is position: fixed and its containing block is outside
BOX (BOX does not clip nor scroll it)."
  (and (fixed-box-p fixed) (box-node fixed)
       (do ((b (fixed-containing-block fixed) (box-parent b)))
           ((null b) t)
         (when (eq b box) (return nil)))))

(defun box-scroll-extent (box)
  "The width and height of the content of the scroll container BOX,
measured from the top left of its padding box without the gutters of
scrollbar-gutter (the client area).  The end padding is added to the
in-flow content only, not to absolutely positioned boxes (as Chrome).
Computed once for a laid out box (a layout makes new boxes): scrolling asks
for it at each step."
  (let ((cached (getf (box-plist box) :scroll-extent)))
    (if cached
        (values (car cached) (cdr cached))
        (multiple-value-bind (width height) (compute-scroll-extent box)
          (setf (getf (box-plist box) :scroll-extent) (cons width height))
          (values width height)))))

(defun compute-scroll-extent (box)
  (multiple-value-bind (gutter-left gutter-right) (box-gutter box)
  (let* ((right 0d0) (bottom 0d0) (abs-right 0d0) (abs-bottom 0d0)
         (left-edge (+ (box-border-left box) gutter-left)) (top-edge (box-border-top box))
         (right-edge (- (box-width box) (box-border-right box) gutter-right))
         (bottom-edge (- (box-height box) (box-border-bottom box)))
         (left right-edge) (abs-left right-edge) (top bottom-edge) (abs-top bottom-edge))
    (labels ((note (x y w h abs)
               (if abs
                   (setf abs-right (max abs-right (+ x w)) abs-bottom (max abs-bottom (+ y h))
                         abs-left (min abs-left x) abs-top (min abs-top y))
                   (setf right (max right (+ x w)) bottom (max bottom (+ y h))
                         left (min left x) top (min top y))))
             (walk (b ox oy abs)
               (let* ((inline (eq (box-kind b) :inline))
                      (bx (if inline ox (+ ox (box-x b))))
                      (by (if inline oy (+ oy (box-y b))))
                      (abs (or abs (absolutely-positioned-p b))))
                 (unless (or (member (box-kind b) '(:text :br))
                             ;; (a fixed box that BOX does not scroll)
                             (fixed-outside-p b box))
                   (unless inline (note bx by (box-width b) (box-height b) abs))
                   (unless (box-clips-p b)
                     (dolist (line (box-lines b))
                       (note (+ bx (line-x line)) (+ by (line-y line))
                             (line-width line) (line-height line) abs))
                     (dolist (child (box-children b)) (walk child bx by abs)))))))
      (dolist (line (box-lines box))
        (note (line-x line) (line-y line) (line-width line) (line-height line) nil))
      (dolist (child (box-children box)) (walk child 0d0 0d0 nil)))
    (values (if (scrolls-from-the-right-p box)
                ;; (measured from the right: the content overflows to the
                ;; left, past the padding on the left, its block or inline
                ;; end)
                (max 0d0 (- right-edge (- left (box-padding-left box)))
                     (- right-edge abs-left))
                (max 0d0 (+ (- right left-edge) (- (box-padding-right box) gutter-right))
                     (- abs-right left-edge)))
            (if (scrolls-from-the-bottom-p box)
                ;; (measured from the bottom: the content overflows up,
                ;; past the padding on the top, its inline end)
                (max 0d0 (- bottom-edge (- top (box-padding-top box)))
                     (- bottom-edge abs-top))
                (max 0d0 (+ (- bottom top-edge) (box-padding-bottom box))
                     (- abs-bottom top-edge)))))))

(defun scrolls-from-the-right-p (box)
  "True when the scroll container BOX is scrolled from its right edge
(scrollLeft 0) to the left (negative), as a vertical-rl one (its block
axis goes from right to left) or a horizontal rtl one (its inline axis)."
  (let ((style (box-style box)))
    (and style (scrolls-from-the-right-style-p style))))

(defun scrolls-from-the-bottom-p (box)
  "True when the scroll container BOX is scrolled from its bottom edge
(scrollTop 0) up (negative): vertical, its inline axis going up."
  (let ((style (box-style box)))
    (and style (clairn/css:scrolls-from-the-bottom-p (sref style +writing-mode+)
                                                     (sref style +direction+)))))

(defun box-min-scroll-y (box)
  "The smallest y the scroll container BOX can be scrolled to: 0, or
negative when it scrolls from the bottom (SCROLLS-FROM-THE-BOTTOM-P)."
  (nth-value 3 (box-scroll-limits box)))

(defun box-min-scroll-x (box)
  "The smallest x the scroll container BOX can be scrolled to: 0, or
negative when it scrolls from the right (SCROLLS-FROM-THE-RIGHT-P)."
  (nth-value 2 (box-scroll-limits box)))

(defun box-client-width (box)
  "The width of the padding box of BOX without its scrollbar gutters."
  (multiple-value-bind (gutter-left gutter-right) (box-gutter box)
    (- (box-width box) (box-border-left box) (box-border-right box) gutter-left gutter-right)))

(defun box-scroll-limits (box)
  "How far the content of the scroll container BOX can be scrolled: the
largest x and y (0 across or down when its overflow there does not
scroll), and the smallest x and y (negative when it scrolls from the right
or from the bottom: then the largest is 0)."
  (multiple-value-bind (content-width content-height) (box-scroll-extent box)
    (let* ((style (box-style box))
           (view-width (box-client-width box))
           (view-height (- (box-height box) (box-border-top box) (box-border-bottom box)))
           (across (if (member (sref style +overflow-x+) '(:auto :scroll))
                       (max 0d0 (- content-width view-width))
                       0d0))
           (down (if (member (sref style +overflow-y+) '(:auto :scroll))
                     (max 0d0 (- content-height view-height))
                     0d0)))
      (values (if (scrolls-from-the-right-p box) 0d0 across)
              (if (scrolls-from-the-bottom-p box) 0d0 down)
              (if (scrolls-from-the-right-p box) (- across) 0d0)
              (if (scrolls-from-the-bottom-p box) (- down) 0d0)))))

(defun scroll-box-by (box dx dy)
  "Scroll the content of the scroll container BOX by DX, DY px, as far as
it goes.  True when the scroll position changed."
  (multiple-value-bind (max-x max-y min-x min-y) (box-scroll-limits box)
    (multiple-value-bind (sx sy) (box-scroll-offset box)
      (let ((nx (max min-x (min max-x (+ sx dx))))
            (ny (max min-y (min max-y (+ sy dy)))))
        (unless (and (= nx sx) (= ny sy))
          (setf (getf (clairn/dom:node-plist (box-node box)) :scroll) (cons nx ny))
          t)))))

;;; ---- where SCROLL-CONTAINER-AT can find something in a subtree
;;;
;;; The scroll reach of a box: a rectangle (relative to the origin it is
;;; placed at: its border box, or for an inline box the origin of its
;;; container's children) outside of which no scroll container of its
;;; subtree is found, or NIL when none can be.  A box that clips reaches
;;; its border box (when there is a scroll container in it or it is one);
;;; one that does not, as far as its children do.  Kept on the box
;;; (:scroll-reach) with the children that reach somewhere and their
;;; rectangles, indexed by their tops when they go down as the lines of an
;;; editor: what is at a point is then found without going over the page.
;;;
;;; Its position is in its parent's: a box that moves without a new layout
;;; reaches everywhere in its parent's (position: sticky, moved when
;;; scrolling), or its parents' are forgotten (FORGET-SCROLL-REACH: a
;;; transform moved by RESTYLE-BOXES, a part laid out again).  A box that
;;; does not clip but is scrolled (its scroll offset is kept on its element)
;;; reaches everywhere when there is a scroll container in it.

(defconstant +reach-far+ 1d300)

(defun scroll-reach-leaf-p (box)
  (member (box-kind box) '(:text :br)))

(defun scroll-reach-moves-p (box)
  "True when BOX can move in its parent without a new layout (sticky)."
  (let ((style (box-style box)))
    (and style (eq (sref style +position+) :sticky)
         (not (member (box-kind box) '(:text :marker :inline :viewport))))))

(defun scroll-reach-scrolled-p (box)
  "True when the content of BOX, which does not clip, can be scrolled."
  (or (getf (box-plist box) :no-clip)
      (let ((node (box-node box)))
        (and node (null (box-pseudo box)) (element-p node)
             (getf (clairn/dom:node-plist node) :scroll)))))

(defun ensure-scroll-reach (root)
  "Compute the scroll reaches of ROOT and of the boxes under it that have
none (those of the children first, with a stack)."
  (let ((stack (list root)))
    (loop while stack
          do (let ((box (first stack)) (pending nil))
               (if (getf (box-plist box) :scroll-reach)
                   (pop stack)
                   (progn
                     (dolist (child (box-children box))
                       (unless (or (scroll-reach-leaf-p child)
                                   (getf (box-plist child) :scroll-reach))
                         (push child stack)
                         (setf pending t)))
                     (unless pending
                       (pop stack)
                       (setf (getf (box-plist box) :scroll-reach)
                             (make-scroll-reach box)))))))))

(defun scroll-reach-entry (box)
  "The cached scroll reach of BOX: #(reach kids rects tops bottoms)."
  (or (getf (box-plist box) :scroll-reach)
      (progn (ensure-scroll-reach box)
             (getf (box-plist box) :scroll-reach))))

(defun scroll-reach (box)
  "NIL, or the scroll reach of BOX: #(x0 y0 x1 y1)."
  (unless (scroll-reach-leaf-p box)
    (svref (scroll-reach-entry box) 0)))

(defun scroll-reach-in-parent (child)
  "NIL, or the rectangle x0 y0 x1 y1 (a list) that CHILD reaches in the
coordinates of its parent's children (not scrolled)."
  (let ((reach (and (not (scroll-reach-leaf-p child)) (scroll-reach child))))
    (when reach
      (if (scroll-reach-moves-p child)
          (list (- +reach-far+) (- +reach-far+) +reach-far+ +reach-far+)
          (let ((dx (if (eq (box-kind child) :inline) 0d0 (box-x child)))
                (dy (if (eq (box-kind child) :inline) 0d0 (box-y child))))
            (list (+ dx (svref reach 0)) (+ dy (svref reach 1))
                  (+ dx (svref reach 2)) (+ dy (svref reach 3))))))))

(defun make-scroll-reach (box)
  (let ((kids '()) (rects '()) (n 0)
        (x0 +reach-far+) (y0 +reach-far+) (x1 (- +reach-far+)) (y1 (- +reach-far+)))
    (dolist (child (box-children box))
      (let ((rect (scroll-reach-in-parent child)))
        (when rect
          (push child kids)
          (push rect rects)
          (incf n)
          (destructuring-bind (a b c d) rect
            (setf x0 (min x0 a) y0 (min y0 b) x1 (max x1 c) y1 (max y1 d))))))
    (let* ((inline (eq (box-kind box) :inline))
           (border (vector 0d0 0d0 (coerce (box-width box) 'double-float)
                           (coerce (box-height box) 'double-float)))
           (reach
             (cond ((and (not inline) (box-clips-p box))
                    (and (or kids (box-scrollable-p box)) border))
                   ((null kids) (and (not inline) (box-scrollable-p box) border))
                   ((scroll-reach-scrolled-p box)
                    (vector (- +reach-far+) (- +reach-far+) +reach-far+ +reach-far+))
                   (t
                    (if (and (not inline) (box-scrollable-p box))
                        (vector (min x0 0d0) (min y0 0d0)
                                (max x1 (svref border 2)) (max y1 (svref border 3)))
                        (vector x0 y0 x1 y1)))))
           (kid-vector (make-array n))
           (rect-vector (make-array (* 4 n) :element-type 'double-float :initial-element 0d0))
           (tops nil) (bottoms nil))
      (loop for kid in (nreverse kids)
            for rect in (nreverse rects)
            for i from 0
            do (setf (svref kid-vector i) kid)
               (loop for v in rect
                     for j from 0
                     do (setf (aref rect-vector (+ (* 4 i) j)) (coerce v 'double-float))))
      ;; (many children whose tops go down: indexed)
      (when (and (> n 32)
                 (loop for i from 1 below n
                       always (<= (aref rect-vector (+ (* 4 (1- i)) 1))
                                  (aref rect-vector (+ (* 4 i) 1)))))
        (setf tops (make-array n :element-type 'double-float :initial-element 0d0)
              bottoms (make-array n :element-type 'double-float :initial-element 0d0))
        (let ((bottom (- +reach-far+)))
          (dotimes (i n)
            (setf bottom (max bottom (aref rect-vector (+ (* 4 i) 3)))
                  (aref tops i) (aref rect-vector (+ (* 4 i) 1))
                  (aref bottoms i) bottom))))
      (vector reach kid-vector rect-vector tops bottoms))))

(defmacro do-scroll-reach-children ((child box x y) &body body)
  "Run BODY with CHILD each child of BOX whose scroll reach has the point
X, Y (relative to the origin of BOX's children, not scrolled), the last
in tree order first."
  (let ((entry (gensym)) (kids (gensym)) (rects (gensym)) (tops (gensym))
        (bottoms (gensym)) (px (gensym)) (py (gensym)) (i (gensym)) (hi (gensym))
        (lo (gensym)) (mid (gensym)) (k (gensym)))
    `(let* ((,entry (scroll-reach-entry ,box))
            (,kids (svref ,entry 1)) (,rects (svref ,entry 2))
            (,tops (svref ,entry 3)) (,bottoms (svref ,entry 4))
            (,px ,x) (,py ,y)
            (,hi (length ,kids)))
       (when ,tops
         ;; (after the last child whose top is at or above PY: none)
         (let ((,lo 0) (,k ,hi))
           (loop while (< ,lo ,k)
                 do (let ((,mid (floor (+ ,lo ,k) 2)))
                      (if (<= (aref ,tops ,mid) (+ ,py 1d-3))
                          (setf ,lo (1+ ,mid))
                          (setf ,k ,mid))))
           (setf ,hi ,lo)))
       (loop for ,i from (1- ,hi) downto 0
             while (or (null ,tops) (> (+ (aref ,bottoms ,i) 1d-3) ,py))
             do (when (and (<= (- (aref ,rects (* 4 ,i)) 1d-3) ,px)
                           (<= (- (aref ,rects (+ (* 4 ,i) 1)) 1d-3) ,py)
                           (< ,px (+ (aref ,rects (+ (* 4 ,i) 2)) 1d-3))
                           (< ,py (+ (aref ,rects (+ (* 4 ,i) 3)) 1d-3)))
                  (let ((,child (svref ,kids ,i))) ,@body))))))

(defun forget-scroll-reach (box &optional replaced)
  "BOX's subtree changed: the scroll reaches of BOX and of the boxes around
it are forgotten.  REPLACED: (old . new), the child of BOX that NEW
replaced; when it reaches as far as OLD did, only BOX's index has NEW in
place of OLD."
  (let ((entry (getf (box-plist box) :scroll-reach)))
    (unless (and replaced entry
                 (equal (scroll-reach-in-parent (car replaced))
                        (scroll-reach-in-parent (cdr replaced)))
                 (progn (nsubstitute (cdr replaced) (car replaced) (svref entry 1))
                        t))
      (do ((b box (box-parent b)))
          ((null b))
        (remf (box-plist b) :scroll-reach)))))

(defun scroll-container-at (viewport x y)
  "The scroll containers at the page coordinates X, Y, innermost first:
those whose border box is there among the boxes reached from VIEWPORT (the
children of a box that clips only when it is there; an inline box's always),
each child where the layout put it, moved by the scroll offset of its parent
(not by transforms nor by the page's scroll for a fixed box), the later in
tree order first.  Only the children whose SCROLL-REACH is there are
looked at."
  (let ((found '())
        (x (coerce x 'double-float)) (y (coerce y 'double-float))
        ;; (box origin-x origin-y): the boxes to look at, the next on top
        (stack (list (list viewport 0d0 0d0))))
    (ensure-scroll-reach viewport)
    (loop while stack
          do (destructuring-bind (box ox oy) (pop stack)
               (let* ((inline (eq (box-kind box) :inline))
                      (bx (if inline ox (+ ox (box-x box))))
                      (by (if inline oy (+ oy (box-y box))))
                      (inside (or inline
                                  (and (>= x bx) (< x (+ bx (box-width box)))
                                       (>= y by) (< y (+ by (box-height box)))))))
                 (when (and inside (box-scrollable-p box)) (push box found))
                 (when (or inside (not (box-clips-p box)))
                   (multiple-value-bind (sx sy) (box-scroll-offset box)
                     (let ((cx (- bx sx)) (cy (- by sy)))
                       ;; (the last first: the first child is on top)
                       (do-scroll-reach-children (child box (- x cx) (- y cy))
                         (push (list child cx cy) stack))))))))
    found))

(defvar *frame-hit-test* nil
  "A function of an iframe element and a point x, y in its content box:
the node of the frame's document that is there, or NIL.  (Set by the
browser, which knows the documents of the frames.)")

;;; ---- which children of a box can be at a point
;;;
;;; A box with many children one below the other (the lines of an editor)
;;; has them indexed by their extents (BOX-HIT-EXTENT): the tops, which go
;;; down, and the lowest bottom so far.  The children that can be at a
;;; height are then those before the last one whose top is above it, back
;;; to where no bottom reaches it.

(defun hit-index (box)
  "NIL, or the index of the paint children of BOX: a vector of the
children, of their tops and of the lowest bottom up to each (relative to
BOX's children's origin)."
  (let ((cached (getf (box-plist box) :hit-index)))
    (if (and cached (eql (car cached) *box-styles-generation*))
        (cdr cached)
        (let ((index (make-hit-index box)))
          (setf (getf (box-plist box) :hit-index) (cons *box-styles-generation* index))
          index))))

(defun make-hit-index (box)
  (let ((children (box-paint-children box)))
    (when (nthcdr 64 children)
      (let* ((n (length children))
             (kids (make-array n))
             (tops (make-array n :element-type 'double-float :initial-element 0d0))
             (bottoms (make-array n :element-type 'double-float :initial-element 0d0))
             (top most-negative-double-float)
             (bottom most-negative-double-float))
        (loop for child in children
              for i from 0
              do (setf (svref kids i) child)
                 (cond ((or (member (box-kind child) '(:text :br :marker))
                            (layered-box-p child)
                            (and (inline-level-p child) (not (eq (box-kind child) :ruby-text))
                                 (not (eq (box-kind child) :inline))))
                        ;; (never found through the children)
                        )
                       ((or (eq (box-kind child) :inline) (eq (box-kind child) :ruby-text)
                            (null (box-style child))
                            (not (eq (sref (box-style child) +float+) :none)))
                        (return-from make-hit-index nil))
                       (t
                        (multiple-value-bind (x0 y0 x1 y1) (box-hit-extent child)
                          (declare (ignore x0 x1))
                          (let ((ctop (+ (box-y child) y0)))
                            (when (< ctop top) (return-from make-hit-index nil))
                            (setf top ctop
                                  bottom (max bottom (coerce (+ (box-y child) y1) 'double-float)))))))
                 (setf (aref tops i) (coerce (max top -1d300) 'double-float)
                       (aref bottoms i) bottom))
        (vector kids tops bottoms)))))

(defmacro do-hit-children ((child box y) &body body)
  "Run BODY with CHILD each child of BOX that can be at the height Y
(relative to the origin of its children), last painted first."
  (let ((index (gensym)) (i (gensym)) (py (gensym)) (b (gensym)))
    `(let* ((,b ,box) (,index (hit-index ,b)) (,py ,y))
       (if ,index
           (let ((kids (svref ,index 0)) (tops (svref ,index 1)) (bottoms (svref ,index 2)))
             ;; (the last child whose top is at or above Y)
             (let ((lo 0) (hi (length kids)))
               (loop while (< lo hi)
                     do (let ((mid (floor (+ lo hi) 2)))
                          (if (<= (aref tops mid) ,py) (setf lo (1+ mid)) (setf hi mid))))
               (loop for ,i from (1- lo) downto 0
                     while (> (aref bottoms ,i) ,py)
                     do (let ((,child (svref kids ,i))) ,@body))))
           (dolist (,child (reverse (box-paint-children ,b)))
             ,@body)))))

(defun hit-test (viewport x y &key (scroll-x 0d0) (scroll-y 0d0))
  "The DOM node drawn topmost at the page coordinates X, Y, or NIL, with
the page scrolled by SCROLL-X, SCROLL-Y (the fixed boxes are drawn that
much further).  The top layer first (modal dialogs), then in the order of painting, last painted first: in a stacking context, the
layers with z-index 0 or more, the inline content, the floats, the blocks
(the later ones over the earlier ones), the layers with negative z-index
and the box itself (see STACKING-LAYERS)."
  (let ((x (coerce x 'double-float)) (y (coerce y 'double-float))
        (scroll-x (coerce scroll-x 'double-float))
        (scroll-y (coerce scroll-y 'double-float)))
    (labels ((inside (bx by w h)
               (and (>= x bx) (< x (+ bx w)) (>= y by) (< y (+ by h))))
             (hittable (box)
               (let ((style (box-style box)))
                 (and style
                      (eq (sref style +visibility+) :visible)
                      (not (eq (sref style +pointer-events+) :none)))))
             (frame-hit (box bx by)
               ;; inside an iframe (border box at BX, BY): what its document
               ;; has there
               (and *frame-hit-test*
                    (member (box-kind box) '(:replaced :inline-replaced))
                    (element-p (box-node box))
                    (string= (element-local-name (box-node box)) "iframe")
                    (inside bx by (box-width box) (box-height box))
                    (funcall *frame-hit-test* (box-node box)
                             (- x bx (box-border-left box) (box-padding-left box))
                             (- y by (box-border-top box) (box-padding-top box)))))
             (floating (box)
               (and (box-style box)
                    (not (member (box-kind box) '(:text :br :marker :inline)))
                    (not (eq (sref (box-style box) +float+) :none))))
             (hit-lines (box cx cy &optional layer)
               ;; the text and the inline boxes of BOX's own lines (those
               ;; that the inline box LAYER paints, when it is given)
               (dolist (line (reverse (box-lines box)) nil)
                 (let ((found
                         (or (dolist (frag (reverse (line-fragments line)) nil)
                               (let ((fbox (frag-box frag)))
                                 (case (and (eq (fragment-layer frag) layer)
                                            (frag-kind frag))
                                   (:atomic
                                    (unless (layered-box-p fbox)
                                      (let ((found (hit-box fbox (+ cx (box-x fbox))
                                                            (+ cy (box-y fbox)))))
                                        (when found (return found)))))
                                   (:text
                                    (when (and (inside (+ cx (frag-x frag)) (+ cy (frag-y frag))
                                                       (frag-width frag) (frag-height frag))
                                               (hittable fbox))
                                      (return (or (box-node fbox)
                                                  (let ((p (box-parent fbox)))
                                                    (and p (box-node p))))))))))
                             ;; an inline box there (its text may not take
                             ;; the pointer): the innermost one.  A line
                             ;; lists an inline box after those inside it,
                             ;; so from the end, a box inside the one found
                             ;; replaces it; other boxes are drawn below it.
                             (let ((best nil))
                               (dolist (frag (reverse (line-fragments line)))
                                 (let ((fbox (frag-box frag)))
                                   (when (and (eq (frag-kind frag) :inline)
                                              (eq (fragment-layer frag) layer)
                                              (inside (+ cx (frag-x frag)) (+ cy (frag-y frag))
                                                      (frag-width frag) (frag-height frag))
                                              (hittable fbox)
                                              (box-node fbox)
                                              (or (null best)
                                                  (do ((b (box-parent fbox) (box-parent b)))
                                                      ((null b) nil)
                                                    (when (eq b best) (return t)))))
                                     (setf best fbox))))
                               (and best (box-node best))))))
                   (when found (return found)))))
             (hit-phase (box cx cy which)
               ;; One paint phase over the subtree of BOX, last drawn first.
               ;; CX, CY: the origin of the coordinates of BOX's children.
               (or
                (and (eq which :inline) (hit-lines box cx cy))
                (do-hit-children (child box (- y cy))
                  (let ((found
                          (cond
                            ((member (box-kind child) '(:text :br :marker)) nil)
                            ((layered-box-p child) nil) ; a layer of the stacking context
                            ((eq (box-kind child) :inline)
                             ;; (the boxes inside an inline box are placed
                             ;; relative to the same container)
                             (hit-phase child cx cy which))
                            ((floating child)
                             (and (eq which :float)
                                  (hit-box child (+ cx (box-x child)) (+ cy (box-y child)))))
                            ((and (inline-level-p child)
                                  (not (eq (box-kind child) :ruby-text)))
                             ;; an atomic inline: reached through its line
                             nil)
                            ((not (in-hit-extent child (+ cx (box-x child)) (+ cy (box-y child))))
                             ;; (nothing of its subtree but its layers is there)
                             nil)
                            (t
                             (let* ((bx (+ cx (box-x child))) (by (+ cy (box-y child)))
                                    (in (inside bx by (box-width child) (box-height child))))
                               (unless (and (box-clips-p child) (not in))
                                 (or (and (eq which :block) (frame-hit child bx by))
                                     (multiple-value-bind (sx sy) (box-scroll-offset child)
                                       (hit-phase child (- bx sx) (- by sy) which))
                                     (and (eq which :block) in (hittable child)
                                          (box-node child)))))))))
                    (when found (return-from hit-phase found))))))
             (in-hit-extent (box bx by)
               (multiple-value-bind (x0 y0 x1 y1) (box-hit-extent box)
                 (and (>= x (+ bx x0)) (< x (+ bx x1)) (>= y (+ by y0)) (< y (+ by y1)))))
             (hit-layers (layers context bx by)
               ;; the LAYERS of CONTEXT (border box at BX, BY), last painted first
               (dolist (piece (reverse layers) nil)
                 (multiple-value-bind (dx dy clips)
                     (layer-placement (or (first (layer-3d-chain (layer-box piece) context))
                                          (layer-box piece))
                                      context)
                   (when (every (lambda (clip)
                                  (destructuring-bind (clipper cx cy) clip
                                    (inside (+ bx cx (box-border-left clipper))
                                            (+ by cy (box-border-top clipper))
                                            (- (box-width clipper) (box-border-left clipper)
                                               (box-border-right clipper))
                                            (- (box-height clipper) (box-border-top clipper)
                                               (box-border-bottom clipper)))))
                                clips)
                     (let* ((layer (layer-box piece))
                            (found
                              (let ((*layer-piece* (and (consp piece) piece))
                                    (px (+ bx dx)) (py (+ by dy))
                                    (saved-x x) (saved-y y))
                                ;; (a layer of the 3D space of a box in
                                ;; CONTEXT's: through the boxes between)
                                (unwind-protect
                                     (progn
                                       (do ((chain (layer-3d-chain layer context) (rest chain)))
                                           ((null chain))
                                         (multiple-value-bind (ux uy)
                                             (untransformed-point (first chain) px py x y)
                                           (when ux (setf x ux y uy)))
                                         (multiple-value-bind (ex ey)
                                             (layer-placement (or (second chain) layer)
                                                              (first chain))
                                           (incf px ex) (incf py ey)))
                                       (hit-box layer px py
                                                (and (viewport-fixed-p layer)
                                                     (not (inside-fixed-p context)))))
                                  (setf x saved-x y saved-y)))))
                       (when found (return found)))))))
             (hit-box (box bx by &optional fixed)
               ;; everything of BOX (border box at BX, BY), in the order of
               ;; painting; FIXED: it stays in the viewport
               (when fixed (incf bx scroll-x) (incf by scroll-y))
               (when (box-backface-hidden-p box) (return-from hit-box nil))
               (multiple-value-bind (ux uy) (untransformed-point box bx by x y)
                 ;; (a piece of a layer in a 3D space: only that rectangle)
                 (multiple-value-bind (px0 py0 px1 py1 polygon) (piece-of-box-p box)
                   (when (and px0 (not (and (<= px0 (- (or ux x) bx) px1)
                                            (<= py0 (- (or uy y) by) py1)
                                            (or (null polygon)
                                                (point-in-polygon-p (- (or ux x) bx)
                                                                    (- (or uy y) by)
                                                                    polygon)))))
                     (return-from hit-box nil)))
                 (if ux
                     ;; a transformed box: the point in its coordinates
                     (let ((saved-x x) (saved-y y))
                       (setf x ux y uy)
                       (unwind-protect (hit-untransformed-box box bx by)
                         (setf x saved-x y saved-y)))
                     (hit-untransformed-box box bx by))))
             (hit-untransformed-box (box bx by)
               (multiple-value-bind (cx cy cw ch) (box-clip-rect box)
                 ;; (nothing outside the clip property's rectangle is hit)
                 (when (and cx (not (inside (+ bx cx) (+ by cy) cw ch)))
                   (return-from hit-untransformed-box nil)))
               (let* ((inline (eq (box-kind box) :inline))
                      ;; (an inline box layer: BX, BY is its container's
                      ;; border box; its fragments are hit with its lines)
                      (in (and (not inline)
                               (inside bx by (box-width box) (box-height box))))
                      (context (stacking-context-p box)))
                 (multiple-value-bind (negative others behind)
                     (if context (stacking-layers box) (values '() '() '()))
                   (or (hit-layers others box bx by)
                       (and inline (box-container box)
                            (or (hit-lines (box-container box) bx by box)
                                (hit-phase box bx by :inline)
                                (hit-phase box bx by :float)
                                (hit-phase box bx by :block)))
                       (unless (or inline (and (box-clips-p box) (not in)))
                         (or (and in (frame-hit box bx by))
                             (multiple-value-bind (sx sy) (box-scroll-offset box)
                               (let ((cx (- bx sx)) (cy (- by sy)))
                                 (or (hit-phase box cx cy :inline)
                                     (hit-phase box cx cy :float)
                                     (hit-phase box cx cy :block))))))
                       (hit-layers negative box bx by)
                       (and in (hittable box) (box-node box))
                       (hit-layers behind box bx by))))))
      (or (dolist (box (reverse (rest (box-children viewport))) nil)
            (when (getf (box-plist box) :top-layer)
              (let ((found (hit-box box (box-x box) (box-y box) (viewport-fixed-p box))))
                (when found (return found)))))
          (hit-box viewport 0d0 0d0)))))

;;; ---- positions in the text (selections made with the mouse)

(defun text-offset-map (box &optional (raw (clairn/dom:text-data (box-node box))))
  "For the text box BOX of a text node: a vector that gives, for each
index of the text that layout kept (BOX-TEXT, white space collapsed), the
index in the text of the node (or in RAW); one more entry for the end."
  (let* (
         (text (or (box-text box) ""))
         (map (make-array (1+ (length text)) :initial-element (length raw)))
         (i 0) (j 0))
    (flet ((space-p (c) (member (char-code c) '(9 10 12 13 32))))
      (loop while (and (< i (length raw)) (< j (length text)))
            do (let ((c (char raw i)))
                 (cond ((and (space-p c) (not (char= (char text j) #\Space)))
                        ;; collapsed
                        (incf i))
                       (t (setf (aref map j) i) (incf i) (incf j))))))
    (when (< j (length text))
      (loop for k from j below (length text) do (setf (aref map k) (length raw))))
    (setf (aref map (length text)) (if (< j (length text)) (length raw) i))
    map))

(defun selectable-text-box-p (box)
  (and (eq (box-kind box) :text) (null (box-pseudo box))
       (clairn/dom:text-p (box-node box)) (box-fragments box)
       (box-style box) (eq (sref (box-style box) +visibility+) :visible)))

(defun frag-page-rect (frag origin-x origin-y)
  (values (+ origin-x (frag-x frag)) (+ origin-y (frag-y frag))
          (frag-width frag) (frag-height frag)))

(defun text-box-origin (box scroll-x scroll-y)
  "The page coordinates that the fragments of the text BOX are relative to."
  (let ((container (box-container box)))
    (multiple-value-bind (cx cy) (box-absolute-position container)
      ;; the text of a scroll container (a text field too) moves with its
      ;; scroll position
      (multiple-value-bind (sx sy) (if (box-clips-p container)
                                       (box-scroll-offset container)
                                       (values 0d0 0d0))
        (decf cx sx)
        (decf cy sy))
      (if (inside-fixed-p container)
          (values (+ cx scroll-x) (+ cy scroll-y))
          (values cx cy)))))

(defvar *char-under-point* nil
  "True: TEXT-POSITION-AT and CONTROL-TEXT-INDEX give the character drawn
under the point (whether a press is on the selected text), not the place
between two characters nearest to it.")

(defun vertical-text-p (box)
  "True when the text box BOX is in a vertical line (VERTICAL.LISP): its
fragments run down, the first character at the top."
  (let ((container (box-container box)))
    (and container (vertical-style-p (box-style container)))))

(defun up-text-p (box)
  "True when the text box BOX is in a vertical line that goes up
(sideways-lr): its fragments run up, the first character at the bottom."
  (and (vertical-text-p box)
       (eq (sref (box-style (box-container box)) +writing-mode+) :sideways-lr)))

(defun sideways-text-p (box)
  "True when every character of the text box BOX in a vertical line is
turned, as on a horizontal line (sideways-rl, sideways-lr)."
  (and (vertical-text-p box)
       (member (sref (box-style (box-container box)) +writing-mode+)
               '(:sideways-rl :sideways-lr))
       t))

(defun frag-inline-size (box frag)
  "The length of the text fragment FRAG of BOX along its line."
  (if (vertical-text-p box) (frag-height frag) (frag-width frag)))

(defun frag-letter-spacing (box frag i)
  "The letter-spacing of the box BOX after the characters of its text
fragment FRAG before the character I."
  (let ((spacing (px (sref (box-style box) +letter-spacing+) 0d0)))
    (if (zerop spacing)
        0d0
        (* spacing (- (min i (frag-end frag)) (frag-start frag))))))

(defun frag-char-offset (box frag i)
  "Where the character I of the text fragment FRAG of BOX starts, from the
start of FRAG along its line (down in a vertical line)."
  (let ((style (box-style box)) (start (frag-start frag)) (end (frag-end frag)))
    (cond ((not (vertical-text-p box))
           (if (< i end)
               (+ (frag-char-x frag (box-text box) i) (frag-letter-spacing box frag i))
               (frag-char-x frag (box-text box) i)))
          ((<= i start) 0d0)
          ((>= i end) (frag-height frag))
          ((sideways-text-p box)
           (+ (frag-char-x frag (box-text box) i) (frag-letter-spacing box frag i)))
          ((or (eq (sref style +text-orientation+) :upright)
               (eq (sref style +text-combine-upright+) :all))
           ;; (each character 1em, as the layout: the fragment shared evenly)
           (/ (* (frag-height frag) (- i start)) (- end start)))
          ((frag-font frag)
           ;; (the wide characters stand upright, not kerned; the others
           ;; are turned, as on a horizontal line: see FRAG-CHAR-X)
           (let* ((font (frag-font frag)) (text (box-text box))
                  (a (char-code (char text (1- i)))) (b (char-code (char text i))))
             (+ (vertical-text-width font text start i)
                (frag-letter-spacing box frag i)
                (if (and (< a #x590) (< b #x590))
                    (pair-kerning font (char text (1- i)) (char text i))
                    0d0))))
          (t 0d0))))

(defun frag-char-down (box frag i)
  "Where the caret before the character I of the text fragment FRAG of BOX,
in a vertical line, is from the top of FRAG (from its bottom up in
sideways-lr)."
  (if (up-text-p box)
      (- (frag-height frag) (frag-char-offset box frag i))
      (frag-char-offset box frag i)))

(defun frag-offset-at (box frag x fx)
  "The index in BOX-TEXT nearest to X in the text fragment FRAG that starts
at FX, both along its line (the x in a horizontal line, the y in a vertical
one); with *CHAR-UNDER-POINT*, that of the character drawn there."
  (let ((text (box-text box)) (font (frag-font frag))
        (start (frag-start frag)) (end (frag-end frag)))
    (cond ((or (null font) (null text) (<= x fx)) start)
          ((>= x (+ fx (frag-inline-size box frag))) end)
          (t
           (let ((left fx) (vertical (vertical-text-p box)))
             (loop for i from start below end
                   do (let ((right (+ fx (if vertical
                                             (frag-char-offset box frag (1+ i))
                                             (+ (clairn/platform:text-width font text start (1+ i))
                                                (frag-letter-spacing box frag (1+ i)))))))
                        ;; (as Chrome, a point just on the middle of a
                        ;; character is before it)
                        (when (if *char-under-point*
                                  (< x right)
                                  (<= x (/ (+ left right) 2)))
                          (return i))
                        (setf left right))
                   finally (return end)))))))

(defun frag-line-extent (box fx fy fw fh)
  "The place of the text fragment of BOX drawn at FX, FY (FW wide, FH
high) on the axes of its line: the start and the end across the lines
(their order: in vertical-rl the coordinate is negated so that it grows
from line to line, as the y of horizontal lines) and along the line (in
sideways-lr negated: it goes up)."
  (cond ((not (vertical-text-p box)) (values fy (+ fy fh) fx (+ fx fw)))
        ((vertical-rl-style-p (box-style (box-container box)))
         (values (- (+ fx fw)) (- fx) fy (+ fy fh)))
        ((up-text-p box) (values fx (+ fx fw) (- (+ fy fh)) (- fy)))
        (t (values fx (+ fx fw) fy (+ fy fh)))))

(defun other-line-p (b0 b1 other-b0 other-b1)
  "True when the extents B0, B1 and OTHER-B0, OTHER-B1 across the lines
are of two lines: their middles are apart by more than half of the
thinner."
  (> (abs (- (+ b0 b1) (+ other-b0 other-b1)))
     (min (- b1 b0) (- other-b1 other-b0))))

(defun frag-half-leading (box frag b0 b1)
  "Half the leading of the text fragment FRAG of BOX, whose extent across
the line is B0, B1: how far its line box reaches out of it on either side
(less than 0 when the text is wider than the line)."
  (let ((font (frag-font frag)))
    (if font
        (/ (- (font-line-height (box-style box) font) (- b1 b0)) 2)
        0d0)))

(defun point-line-axes (box x y)
  "The point X, Y on the axes of the lines of BOX (see FRAG-LINE-EXTENT):
across the lines and along them."
  (cond ((not (vertical-text-p box)) (values y x))
        ((vertical-rl-style-p (box-style (box-container box))) (values (- x) y))
        ((up-text-p box) (values x (- y)))
        (t (values x y))))

(defun mixed-writing-modes-p (root)
  "True when the text under the box ROOT is not all in one writing mode."
  (let ((mode nil))
    (do-boxes (box root nil)
      (when (and (selectable-text-box-p box) (box-container box))
        (let ((this (sref (box-style (box-container box)) +writing-mode+)))
          (cond ((null mode) (setf mode this))
                ((not (eq mode this)) (return-from mixed-writing-modes-p t))))))))

;; (as Chrome's PhysicalBoxFragment::PositionForPointInBlockFlowDirection)
(defun orthogonal-child-at (element x y scroll-x scroll-y)
  "The element whose text a point X, Y in ELEMENT (or out of its children)
is looked for in: as Chrome, the block child of ELEMENT that the point is
before the block end of (in the block direction of ELEMENT), else the last
one, and so on down.  When the text of ELEMENT is in more than one
writing mode, the element it ends at (lines across one another are not on
one axis, so that the nearest of all the text is not found); else ELEMENT
(whose text nearest to the point is looked for)."
  ;; (from box to box, not by their elements: the content of an open details
  ;; is a box of the same element inside its box)
  (let ((start element) (box (element-box element))
        (crossed (mixed-writing-modes-p (element-box element))))
    (loop
      (let ((style (and box (box-style box)))
            (chosen nil))
        (unless style (return))
        (dolist (child (box-children box))
          (let ((child-style (box-style child)))
            (when (and child-style (element-p (box-node child))
                       (not (inline-level-p child))
                       (plusp (box-width child)) (plusp (box-height child))
                       (eq (sref child-style +float+) :none)
                       (not (member (sref child-style +position+) '(:absolute :fixed))))
              (multiple-value-bind (cx cy) (box-absolute-position child)
                (when (inside-fixed-p child)
                  (incf cx scroll-x)
                  (incf cy scroll-y))
                (setf chosen child)
                (when (cond ((not (vertical-style-p style)) (< y (+ cy (box-height child))))
                            ((vertical-rl-style-p style) (> x cx))
                            (t (< x (+ cx (box-width child)))))
                  (return))))))
        (unless chosen (return))
        (unless (eq (sref (box-style chosen) +writing-mode+) (sref style +writing-mode+))
          (setf crossed t))
        (setf box chosen element (box-node chosen))))
    (if crossed element start)))

(defun text-position-at (viewport x y &key (scroll-x 0d0) (scroll-y 0d0))
  "The place in the text nearest to the page coordinates X, Y, where a
selection made with the mouse starts or ends: a text node and an index in
its data (in characters), or NIL.  The text is looked for in the element
under the point, else in its ancestors.  A third value is true when the
point is in the line of that text but to the right of its end (where a
double click selects the line break in Chrome)."
  (let* ((x (coerce x 'double-float)) (y (coerce y 'double-float))
         (hit (or (hit-test viewport x y :scroll-x scroll-x :scroll-y scroll-y)
                  ;; below the content: the root element
                  (let ((root (find-if (lambda (b) (element-p (box-node b)))
                                       (box-children viewport))))
                    (and root (box-node root)))))
         (element (do ((n hit (node-parent n)))
                      ((or (null n) (and (element-p n) (element-box n))) n))))
    (when element
      (setf element (orthogonal-child-at element x y scroll-x scroll-y)))
    (loop repeat 6
          while element
          do (let ((best nil) (best-box nil) (best-i0 0d0) (best-i1 0d0) (best-b0 0d0)
                   (best-b1 0d0) (best-dy 0d0) (best-dx 0d0) (best-along 0d0) (above nil)
                   (below nil))
               ;; (on the axes of the lines, FRAG-LINE-EXTENT: DY across
               ;; them, DX along them; for horizontal lines, the y and the x)
               (do-boxes (box (element-box element))
                 (when (selectable-text-box-p box)
                   (multiple-value-bind (ox oy) (text-box-origin box scroll-x scroll-y)
                     (multiple-value-bind (across along) (point-line-axes box x y)
                       (dolist (frag (box-fragments box))
                         (when (eq (frag-kind frag) :text)
                           (multiple-value-bind (fx fy fw fh) (frag-page-rect frag ox oy)
                             (multiple-value-bind (b0 b1 i0 i1) (frag-line-extent box fx fy fw fh)
                               (when (< across b1) (setf above t))
                               (when (>= across (- b0 (frag-half-leading box frag b0 b1)))
                                 (setf below t))
                               ;; (on the bottom edge of a line: below it, in the next)
                               (let ((dy (cond ((< across b0) (- b0 across))
                                               ((>= across b1) (+ (- across b1) 1d-3))
                                               (t 0d0)))
                                     (dx (cond ((< along i0) (- i0 along)) ((> along i1) (- along i1))
                                               (t 0d0))))
                                 (when (or (null best) (< dy best-dy)
                                           (and (= dy best-dy)
                                                (if (and (zerop dy) (plusp dx) (plusp best-dx)
                                                         (other-line-p b0 b1 best-b0 best-b1))
                                                    ;; (in two lines whose text
                                                    ;; reaches into the other:
                                                    ;; the one whose middle is
                                                    ;; nearer, the later at the
                                                    ;; same distance, as line
                                                    ;; boxes end to end)
                                                    (let ((d (abs (- across (/ (+ b0 b1) 2))))
                                                          (best-d (abs (- across (/ (+ best-b0 best-b1) 2)))))
                                                      (or (< d best-d) (and (= d best-d) (> b0 best-b0))))
                                                    (< dx best-dx))))
                                   (setf best frag best-box box best-i0 i0 best-i1 i1
                                         best-b0 b0 best-b1 b1 best-dy dy best-dx dx
                                         best-along along)))))))))))
               (when (and best (not above))
                 ;; below all the text there (after its last line): as Chrome,
                 ;; the end of the last line (the fragment of it that ends furthest right)
                 (let ((top best-b0) (bottom best-b1) (right best-i1))
                   (do-boxes (box (element-box element))
                     (when (selectable-text-box-p box)
                       (multiple-value-bind (ox oy) (text-box-origin box scroll-x scroll-y)
                         (dolist (frag (box-fragments box))
                           (when (eq (frag-kind frag) :text)
                             (multiple-value-bind (fx fy fw fh) (frag-page-rect frag ox oy)
                               (multiple-value-bind (b0 b1 i0 i1)
                                   (frag-line-extent box fx fy fw fh)
                                 (declare (ignore i0))
                                 ;; (in that line: its middle is; the
                                 ;; fragments of the lines next to it
                                 ;; can reach into it, wider than the
                                 ;; line, as text 24px in lines 20px)
                                 (when (and (< top (/ (+ b0 b1) 2) bottom) (> i1 right))
                                   (setf best frag best-box box right i1)))))))))
                   (return (values (box-node best-box)
                                   (aref (text-offset-map best-box) (frag-end best))
                                   nil))))
               (when (and best (not below))
                 ;; before the line box of the first line: as Chrome on
                 ;; Linux, the start of that line (the fragment of it that
                 ;; starts furthest left)
                 (let ((top best-b0) (bottom best-b1) (left best-i0))
                   (do-boxes (box (element-box element))
                     (when (selectable-text-box-p box)
                       (multiple-value-bind (ox oy) (text-box-origin box scroll-x scroll-y)
                         (dolist (frag (box-fragments box))
                           (when (eq (frag-kind frag) :text)
                             (multiple-value-bind (fx fy fw fh) (frag-page-rect frag ox oy)
                               (multiple-value-bind (b0 b1 i0)
                                   (frag-line-extent box fx fy fw fh)
                                 (when (and (< top (/ (+ b0 b1) 2) bottom) (< i0 left))
                                   (setf best frag best-box box left i0)))))))))
                   (return (values (box-node best-box)
                                   (aref (text-offset-map best-box) (frag-start best))
                                   nil))))
               (when best
                 (let ((index (frag-offset-at best-box best best-along best-i0)))
                   (return (values (box-node best-box)
                                   (aref (text-offset-map best-box) index)
                                   (and (zerop best-dy) (> best-along best-i1))))))
               (setf element (do ((n (node-parent element) (node-parent n)))
                                 ((or (null n) (and (element-p n) (element-box n))) n)))))))

(defun frag-char-x (frag text i)
  "Where the character I of the text fragment FRAG starts, from the start
of FRAG.  As Chrome (HarfBuzz), the font's kerning of a pair of characters
is in the advance of the first: the place is moved by the kerning of the
character before I with it (not for the scripts whose characters join)."
  (let ((font (frag-font frag)) (start (frag-start frag)))
    (cond ((or (null font) (<= i start)) 0d0)
          ((>= i (frag-end frag)) (frag-width frag))
          (t
           (let ((x (clairn/platform:text-width font text start i))
                 (a (char-code (char text (1- i)))) (b (char-code (char text i))))
             (flet ((simple (code) (or (< code #x590) (<= #x2E80 code #xFFEF))))
               (if (and (simple a) (simple b))
                   (+ x (pair-kerning font (char text (1- i)) (char text i)))
                   x)))))))

(defun box-span-rects (box map from to scroll-x scroll-y &optional baselines)
  "The rectangles (x y w h, page coordinates) of the part FROM to TO of
the text that the text BOX shows; MAP is its TEXT-OFFSET-MAP.  BASELINES:
\(x y w h baseline), the y of the baseline of the text too."
  (flet ((processed (raw)
           (or (position-if (lambda (r) (>= r raw)) map) (1- (length map)))))
    (let ((start (processed from)) (end (processed to)) (rects '()))
      (multiple-value-bind (ox oy) (text-box-origin box scroll-x scroll-y)
        (dolist (frag (box-fragments box))
          (when (and (eq (frag-kind frag) :text)
                     (< (max start (frag-start frag)) (min end (frag-end frag))))
            (let* ((vertical (vertical-text-p box))
                   (s (max start (frag-start frag)))
                   (e (min end (frag-end frag)))
                   (left (frag-char-offset box frag s))
                   (right (if (< e (frag-end frag))
                              (frag-char-offset box frag e)
                              (frag-inline-size box frag))))
              ;; the space of text-autospace at the start of the box (a
              ;; fragment of no characters) belongs to the character after it
              (when (= s (frag-start frag))
                (let ((lead (find-if (lambda (f)
                                       (and (eq (frag-kind f) :text)
                                            (= (frag-start f) (frag-end f) s)
                                            (null (frag-text f))
                                            (if vertical
                                                (and (= (frag-x f) (frag-x frag))
                                                     (< (abs (- (+ (frag-y f) (frag-height f))
                                                                (frag-y frag)))
                                                        0.01d0))
                                                (and (= (frag-y f) (frag-y frag))
                                                     (< (abs (- (+ (frag-x f) (frag-width f))
                                                                (frag-x frag)))
                                                        0.01d0)))))
                                     (box-fragments box))))
                  (when lead (decf left (frag-inline-size box lead)))))
              ;; (in a vertical line: the part from LEFT to RIGHT down the column)
              (push (if vertical
                        (list* (+ ox (frag-x frag))
                               (+ oy (frag-y frag)
                                  (if (up-text-p box) (- (frag-height frag) right) left))
                               (frag-width frag) (- right left)
                               ;; (no baseline across a column: the line
                               ;; under a composition is not turned yet)
                               (and baselines (list (+ oy (frag-y frag) right))))
                        (list* (+ ox (frag-x frag) left) (+ oy (frag-y frag))
                               (- right left) (frag-height frag)
                               (and baselines (list (+ oy (frag-baseline frag))))))
                    rects)))))
      (nreverse rects))))

(defun text-selection-rects (viewport span &key (scroll-x 0d0) (scroll-y 0d0) within baselines)
  "The rectangles (x y w h, page coordinates) of the selected text.  SPAN
is called with each text node that is drawn: it gives the selected part
of its data (start and end, in characters) or NIL.  WITHIN, when given, is
a function of an element: false when no selected text is inside it (the
boxes below its box are not looked at then).  BASELINES: (x y w h
baseline), see BOX-SPAN-RECTS."
  (let ((rects '())
        (stack (list viewport)))
    (loop while stack
          do (let* ((box (pop stack))
                    (node (box-node box)))
               (when (or (null within) (not (element-p node)) (funcall within node))
                 (dolist (child (reverse (box-children box)))
                   (push child stack)))
               (when (selectable-text-box-p box)
                 (multiple-value-bind (from to) (funcall span node)
                   (when (and from (< from to))
                     (setf rects (revappend (box-span-rects box (text-offset-map box) from to
                                                            scroll-x scroll-y baselines)
                                            rects)))))))
    (nreverse rects)))

(defun control-selection-rects (element raw from to &key (scroll-x 0d0) (scroll-y 0d0) baselines)
  "The rectangles of the part FROM to TO of RAW, the text that the form
control ELEMENT shows.  BASELINES: (x y w h baseline), see BOX-SPAN-RECTS."
  (let ((rects '()))
    (when (and (element-box element) (< from to))
      (do-boxes (box (element-box element))
        (when (and (eq (box-kind box) :text) (box-fragments box))
          (setf rects (append rects (box-span-rects box (text-offset-map box raw) from to
                                                    scroll-x scroll-y baselines))))))
    rects))

(defun control-text-index (element raw x y &key (scroll-x 0d0) (scroll-y 0d0))
  "The index in RAW, the text that the form control ELEMENT shows (its
value), nearest to the page coordinates X, Y: where the caret goes when
the user presses there.  NIL when the control shows no text."
  (let ((x (coerce x 'double-float)) (y (coerce y 'double-float))
        (best nil) (best-box nil) (best-fx 0d0) (best-dy 0d0) (best-dx 0d0))
    (when (element-box element)
      (do-boxes (box (element-box element))
        (when (and (eq (box-kind box) :text) (box-fragments box))
          (multiple-value-bind (ox oy) (text-box-origin box scroll-x scroll-y)
            (dolist (frag (box-fragments box))
              (when (eq (frag-kind frag) :text)
                (multiple-value-bind (cross-start cross-end along-start along-end)
                    (multiple-value-call #'frag-line-extent box (frag-page-rect frag ox oy))
                  ;; (on the axes of the lines: across them and along them)
                  (multiple-value-bind (cross along) (point-line-axes box x y)
                    (let ((dy (cond ((< cross cross-start) (- cross-start cross))
                                    ((>= cross cross-end) (- cross cross-end))
                                    (t 0d0)))
                          (dx (cond ((< along along-start) (- along-start along))
                                    ((> along along-end) (- along along-end))
                                    (t 0d0))))
                      (when (or (null best) (< dy best-dy) (and (= dy best-dy) (< dx best-dx)))
                        (setf best frag best-box box best-fx along-start
                              best-dy dy best-dx dx))))))))))
      (when best
        (let ((map (text-offset-map best-box raw))
              (at (frag-offset-at best-box best (nth-value 1 (point-line-axes best-box x y))
                                  best-fx)))
          (min (length raw)
               ;; (at the end of the fragment: just after its last
               ;; character, not after the line break that follows it)
               (if (and (= at (frag-end best)) (> at (frag-start best)))
                   (1+ (aref map (1- at)))
                   (aref map at))))))))

;;; ---- the caret of a text control

(defun caret-upstream-p (element index)
  "True when the caret of the text control ELEMENT is at INDEX and belongs
to the end of the row before it (where Up or Down put it at the end of a
row that wraps): it is drawn there, not at the start of the next row."
  (let ((plist (clairn/dom:node-plist element)))
    (eql index (getf plist :caret-upstream))))

(defun control-caret-place (element raw index)
  "Where the caret is drawn before the character INDEX of RAW, the text
that the form control ELEMENT shows: its text box, the x of the caret (the
y in a vertical line) and the fragment, relative to the box's container
(NIL when it shows no text)."
  (when (element-box element)
    (do-boxes (box (element-box element))
      (when (and (eq (box-kind box) :text) (box-fragments box))
        (let* ((map (text-offset-map box raw))
               (at (or (position-if (lambda (r) (>= r index)) map) (1- (length map))))
               ;; (before a line break, or at the end of a wrapped row
               ;; that the caret belongs to: at the end of the line)
               (frag (or (and (or (and (< index (length raw)) (char= (char raw index) #\Newline))
                                  (caret-upstream-p element index))
                              (find-if (lambda (f) (and (eq (frag-kind f) :text)
                                                        (< (frag-start f) at)
                                                        (= at (frag-end f))))
                                       (box-fragments box)))
                         (find-if (lambda (f) (and (eq (frag-kind f) :text)
                                                   (<= (frag-start f) at)
                                                   (< at (frag-end f))))
                                  (box-fragments box))
                         (find-if (lambda (f) (and (eq (frag-kind f) :text)
                                                   (<= (frag-start f) at (frag-end f))))
                                  (box-fragments box)))))
          (when frag
            (let ((font (frag-font frag)))
              (return-from control-caret-place
                (values box
                        (if (vertical-text-p box)
                            (+ (frag-y frag) (frag-char-down box frag at))
                            (+ (frag-x frag)
                               (if (and font (> at (frag-start frag)))
                                   (clairn/platform:text-width font (box-text box)
                                                               (frag-start frag) at)
                                   0d0)))
                        frag)))))))))

(defun control-caret-rect (element raw index &key (scroll-x 0d0) (scroll-y 0d0))
  "The rectangle (x y w h, page coordinates) of the caret before the
character INDEX of RAW, the text that the form control ELEMENT shows: a
line 1px wide, as high as the text (in a vertical line: 1px high, as wide
as the text).  On an empty line (of a textarea): at the start of the
line, after the line of the text before it (or before that of the text
after it).  NIL when the control shows no text."
  (flet ((newline-p (c) (char= c #\Newline)))
    (let ((place index) (lines 0))
      (when (and (plusp (length raw))
                 (or (zerop index) (newline-p (char raw (1- index))))
                 (or (= index (length raw)) (newline-p (char raw index))))
        ;; an empty line: it has no text to put the caret in
        (let ((before (position-if-not #'newline-p raw :end index :from-end t))
              (after (position-if-not #'newline-p raw :start index)))
          (cond (before
                 (setf place (1+ before)
                       lines (count #\Newline raw :start (1+ before) :end index)))
                (after
                 (setf place after
                       lines (- (count #\Newline raw :start index :end after)))))))
      (multiple-value-bind (box x frag) (control-caret-place element raw place)
        (when box
          (multiple-value-bind (ox oy) (text-box-origin box scroll-x scroll-y)
            (let ((container (box-container box)))
              (if (vertical-text-p box)
                  ;; the lines are columns: from right to left in
                  ;; vertical-rl, from left to right in vertical-lr
                  (let ((pitch (let ((line (find-if (lambda (l)
                                                      (<= (line-x l) (frag-x frag)
                                                          (+ (line-x l) (line-width l) -1d0)))
                                                    (box-lines container))))
                                 (if line (line-width line) (frag-width frag)))))
                    (list (+ ox (frag-x frag)
                             (* lines pitch
                                (if (vertical-rl-style-p (box-style container)) -1 1)))
                          (+ oy (cond ((zerop lines) x)
                                      ;; (an empty line: at its start)
                                      ((up-text-p box)
                                       (+ (box-content-y container)
                                          (box-content-height container)))
                                      (t (box-content-y container))))
                          (frag-width frag) 1d0))
                  (let ((pitch (let ((line (find-if (lambda (l)
                                                      (<= (line-y l) (frag-y frag)
                                                          (+ (line-y l) (line-height l) -1d0)))
                                                    (box-lines container))))
                                 (if line (line-height line) (frag-height frag)))))
                    (list (+ ox (if (zerop lines) x (box-content-x container)))
                          (+ oy (frag-y frag) (* lines pitch))
                          1d0 (frag-height frag)))))))))))

(defun scroll-text-field (box raw index)
  "The one-line text field BOX has the focus, the caret before the
character INDEX of RAW (its value): as Chrome, its text scrolls as little
as shows the caret, and no further than the end of the text.  Its scroll position is kept on its element (:scroll)."
  (multiple-value-bind (text-box x) (control-caret-place (box-node box) raw index)
    (when text-box
      (let* ((vertical (vertical-text-p text-box))
             ;; (along the line: down in a vertical field)
             (left (if vertical (box-content-y box) (box-content-x box)))
             (view (if vertical (box-content-height box) (box-content-width box)))
             (caret (- x left))
             (end (- (loop for f in (box-fragments text-box)
                           when (eq (frag-kind f) :text)
                             maximize (if vertical
                                          (+ (frag-y f) (frag-height f))
                                          (+ (frag-x f) (frag-width f))))
                     left))
             ;; (as far as the end of the text: the caret after it is
             ;; drawn in the padding)
             (most (max 0d0 (- end view)))
             (scroll (box-scroll-offset box)))
        (cond ((< caret scroll) (setf scroll caret))
              ((> (+ caret 1d0) (+ scroll view)) (setf scroll (- (+ caret 1d0) view))))
        (setf scroll (max 0d0 (min most scroll)))
        (let ((element (box-node box)))
          (if (zerop scroll)
              (remf (clairn/dom:node-plist element) :scroll)
              (setf (getf (clairn/dom:node-plist element) :scroll)
                    (if vertical (cons 0d0 scroll) (cons scroll 0d0)))))))))

;;; ---- the rows of a textarea: Up and Down, and the caret in view

(defun control-line-rows (element raw from to)
  "The rows (the lines as drawn) that show the characters FROM to TO of
RAW, one line of the text that the form control ELEMENT shows (without its
line break), the first first.  Each is a list (Y START END . PIECES): its
start across the lines (the top of a horizontal row; see
FRAG-LINE-EXTENT), the first and the last index of RAW on it, and its
fragments, each a list (BOX FRAG FX MAP), FX where it is drawn from along
the line (unscrolled page coordinates)."
  (let ((rows '()))
    (when (and (element-box element) (< from to))
      (do-boxes (box (element-box element))
        (when (and (eq (box-kind box) :text) (box-fragments box))
          (let ((map (text-offset-map box raw)))
            (multiple-value-bind (ox oy) (text-box-origin box 0d0 0d0)
              (dolist (frag (box-fragments box))
                (when (eq (frag-kind frag) :text)
                  (multiple-value-bind (y cross-end fx)
                      (multiple-value-call #'frag-line-extent box (frag-page-rect frag ox oy))
                    (declare (ignore cross-end))
                    (let ((start (aref map (frag-start frag)))
                          (end (aref map (frag-end frag)))
                          (piece (list box frag fx map)))
                      (when (and (< start to) (> end from))
                        (let ((row (find-if (lambda (r) (< (abs (- (first r) y)) 0.5d0)) rows))
                              (start (max start from))
                              (end (min end to)))
                          (if row
                              (setf (second row) (min (second row) start)
                                    (third row) (max (third row) end)
                                    (cdddr row) (append (cdddr row) (list piece)))
                              (push (list y start end piece) rows)))))))))))))
    (sort rows #'< :key #'first)))

(defun row-index-at (row x)
  "The index on ROW (one of CONTROL-LINE-ROWS) nearest to X along it."
  (destructuring-bind (y start end . pieces) row
    (declare (ignore y))
    (let ((best nil) (best-dx 0d0))
      (dolist (piece pieces)
        (destructuring-bind (box frag fx map) piece
          (declare (ignore map))
          (let* ((size (frag-inline-size box frag))
                 (dx (cond ((< x fx) (- fx x))
                           ((> x (+ fx size)) (- x (+ fx size)))
                           (t 0d0))))
            (when (or (null best) (< dx best-dx))
              (setf best piece best-dx dx)))))
      (destructuring-bind (box frag fx map) best
        (max start (min end (aref map (frag-offset-at box frag x fx))))))))

(defun control-vertical-index (element raw index direction &optional goal-x)
  "Up or Down (DIRECTION :up, :down) from the caret before the character
INDEX of RAW, the text that the form control ELEMENT shows: as Chrome, to
the row (the line as drawn; a line that wraps has several) above or
below, nearest to the x GOAL-X (else the caret's); from the first row to
the start, from the last to the end.  Values: the index, the x it went
by, and true when the caret belongs to the end of that row (the line
wraps there).  NIL when the control shows no text."
  (let* ((n (length raw))
         (index (max 0 (min index n)))
         (caret (control-caret-rect element raw index)))
    (when caret
      (labels ((line-start (i)
                 (let ((newline (position #\Newline raw :end i :from-end t)))
                   (if newline (1+ newline) 0)))
               (line-end (i) (or (position #\Newline raw :start i) n))
               (at-row (rows k x)
                 (let* ((row (nth k rows))
                        (to (row-index-at row x)))
                   (values to x (and (< k (1- (length rows))) (= to (third row)))))))
        (let* ((x (or goal-x (nth-value 1 (control-caret-axes element caret))))
               (start (line-start index))
               (end (line-end index))
               (rows (control-line-rows element raw start end))
               ;; the row of the caret
               (k (nearest-row rows (control-caret-axes element caret))))
          (ecase direction
            (:up
             (cond ((and k (plusp k)) (at-row rows (1- k) x))
                   ((zerop start) (values 0 x nil))
                   (t (let* ((before (line-start (1- start)))
                             (above (control-line-rows element raw before (1- start))))
                        (if above
                            (at-row above (1- (length above)) x)
                            (values before x nil))))))
            (:down
             (cond ((and k (< k (1- (length rows)))) (at-row rows (1+ k) x))
                   ((= end n) (values n x nil))
                   (t (let* ((after (1+ end))
                             (below (control-line-rows element raw after (line-end after))))
                        (if below
                            (at-row below 0 x)
                            (values after x nil))))))))))))

(defun control-row-edge-index (element raw index direction)
  "Home or End (DIRECTION :home, :end) from the caret before the character
INDEX of RAW, the text that the form control ELEMENT shows: as Chrome, to
the start or the end of the row (the line as drawn) of the caret.  Second
value: true when the caret belongs to the end of that row (the line wraps
there).  NIL when the control shows no text."
  (let* ((n (length raw))
         (index (max 0 (min index n)))
         (caret (control-caret-rect element raw index)))
    (when caret
      (let* ((newline (position #\Newline raw :end index :from-end t))
             (start (if newline (1+ newline) 0))
             (end (or (position #\Newline raw :start index) n))
             (rows (control-line-rows element raw start end))
             (k (nearest-row rows (control-caret-axes element caret))))
        (cond ((null k) (values (if (eq direction :home) start end) nil))
              ((eq direction :home) (values (second (nth k rows)) nil))
              (t (values (third (nth k rows)) (< k (1- (length rows))))))))))

(defun control-caret-axes (element caret)
  "The caret CARET (x y w h, see CONTROL-CARET-RECT) of the form control
ELEMENT on the axes of its lines (see FRAG-LINE-EXTENT): its start across
the lines and its place along them."
  (destructuring-bind (x y w h) caret
    (declare (ignore h))
    (let ((style (box-style (element-box element))))
      (cond ((not (vertical-style-p style)) (values y x))
            ((vertical-rl-style-p style) (values (- (+ x w)) y))
            ((eq (sref style +writing-mode+) :sideways-lr) (values x (- y)))
            (t (values x y))))))

(defun nearest-row (rows y)
  "The position in ROWS (lists whose first is their top) of the one whose
top is nearest to Y, or NIL."
  (let ((best nil) (best-dy 0d0))
    (loop for row in rows
          for i from 0
          do (let ((dy (abs (- (first row) y))))
               (when (or (null best) (< dy best-dy))
                 (setf best i best-dy dy))))
    best))

(defun scroll-text-area (box raw index)
  "The textarea BOX has the focus and its caret moved to before the
character INDEX of RAW (its value): as Chrome, its content scrolls as
little as shows the caret in its padding box.  Its scroll position is
kept on its element (:scroll)."
  (let* ((element (box-node box))
         (caret (control-caret-rect element raw index)))
    (when caret
      (destructuring-bind (x y w h) caret
        (multiple-value-bind (bx by) (box-absolute-position box)
          (multiple-value-bind (sx sy) (box-scroll-offset box)
            (multiple-value-bind (content-width content-height) (box-scroll-extent box)
              (let* ((style (box-style box))
                     ;; the caret in the content, from the padding box's top left
                     (cx (+ (- x bx (box-border-left box) (box-gutter box)) sx))
                     (cy (+ (- y by (box-border-top box)) sy))
                     (view-width (box-client-width box))
                     (view-height (- (box-height box) (box-border-top box)
                                     (box-border-bottom box)))
                     (max-x (if (member (sref style +overflow-x+) '(:auto :scroll))
                                (max 0d0 (- content-width view-width))
                                0d0))
                     (max-y (if (member (sref style +overflow-y+) '(:auto :scroll))
                                (max 0d0 (- content-height view-height))
                                0d0)))
                (flet ((reveal (scroll at size view most)
                         (max 0d0 (min most (cond ((< at scroll) at)
                                                  ((> (+ at size) (+ scroll view))
                                                   (- (+ at size) view))
                                                  (t scroll))))))
                  (let ((nx (reveal sx cx w view-width max-x))
                        (ny (reveal sy cy h view-height max-y)))
                    (if (and (zerop nx) (zerop ny))
                        (remf (clairn/dom:node-plist element) :scroll)
                        (setf (getf (clairn/dom:node-plist element) :scroll)
                              (cons nx ny)))))))))))))

;;; ---- the caret in an editing host (contenteditable)
;;;
;;; A place of the caret is a text node and an index in its data, or an
;;; element without content (a <br>, an image) and 0 (before it) or 1
;;; (after it).

(defun caret-pieces (node scroll-x scroll-y)
  "The fragments that show NODE (a text node, or an element without
content), top first: lists (BOX FRAG MAP X Y), MAP the TEXT-OFFSET-MAP of
a text box (NIL for an element), X Y where the fragment is (page
coordinates)."
  (let ((pieces '()))
    (flet ((add (box map)
             (multiple-value-bind (ox oy) (text-box-origin box scroll-x scroll-y)
               (dolist (frag (box-fragments box))
                 (when (eq (frag-kind frag) :text)
                   (push (list box frag map (+ ox (frag-x frag)) (+ oy (frag-y frag)))
                         pieces))))))
      (if (text-p node)
          (dolist (box (text-node-boxes node))
            (add box (text-offset-map box)))
          (let ((box (element-box node)))
            (when (and box (eq (box-kind box) :br) (box-container box))
              (add box nil)))))
    (stable-sort (nreverse pieces)
                 (lambda (a b) (or (< (fifth a) (fifth b))
                                   (and (= (fifth a) (fifth b)) (< (fourth a) (fourth b))))))))

(defun piece-processed-index (piece offset)
  "The index in the text of the box of PIECE (one of CARET-PIECES) of the
character OFFSET of its text node."
  (let ((map (third piece)))
    (or (position-if (lambda (r) (>= r offset)) map) (1- (length map)))))

(defun piece-x-at (piece at)
  "The x of the caret before the character AT of the text of the box of
PIECE (as far as the fragment goes)."
  (destructuring-bind (box frag map x y) piece
    (declare (ignore map y))
    (let ((font (frag-font frag)))
      (cond ((>= at (frag-end frag)) (+ x (frag-width frag)))
            ((and font (box-text box) (> at (frag-start frag)))
             (+ x (clairn/platform:text-width font (box-text box) (frag-start frag) at)))
            (t x)))))

(defun editable-caret-rect (node offset &key upstream (scroll-x 0d0) (scroll-y 0d0))
  "The rectangle (x y w h, page coordinates) of the caret at OFFSET in
NODE (a text node, or an element without content), a line 1px wide as
high as the text.  UPSTREAM: where a row wraps, the caret is drawn at the
end of the row, else at the start of the next.  NIL when NODE is not
drawn."
  (let ((pieces (caret-pieces node scroll-x scroll-y)))
    (cond
      ((and (text-p node) pieces)
       (let* ((ats (mapcar (lambda (p) (piece-processed-index p offset)) pieces))
              (chosen
                (if upstream
                    ;; the last fragment that starts before it
                    (let ((last nil))
                      (loop for p in pieces for at in ats
                            do (when (< (frag-start (second p)) at) (setf last p)))
                      last)
                    ;; the fragment that has it, else the last before it
                    (or (loop for p in pieces for at in ats
                              do (when (<= (frag-start (second p)) at (1- (frag-end (second p))))
                                   (return p)))
                        (let ((last nil))
                          (loop for p in pieces for at in ats
                                do (when (<= (frag-start (second p)) at) (setf last p)))
                          last))))
              (chosen (or chosen (first pieces))))
         (if (vertical-text-p (first chosen))
             ;; (in a vertical line: a line 1px high across the column)
             (destructuring-bind (box frag map x y) chosen
               (declare (ignore map))
               (list x (+ y (frag-char-down box frag (nth (position chosen pieces) ats)))
                     (frag-width frag) 1d0))
             (list (piece-x-at chosen (nth (position chosen pieces) ats)) (fifth chosen)
                   1d0 (frag-height (second chosen))))))
      (pieces
       (let* ((piece (if (eql offset 0) (first pieces) (car (last pieces))))
              (frag (second piece)))
         (if (vertical-text-p (first piece))
             (list (fourth piece)
                   (if (eq (eql offset 0) (not (up-text-p (first piece))))
                       (fifth piece)
                       (+ (fifth piece) (frag-height frag)))
                   (frag-width frag) 1d0)
             (list (if (eql offset 0) (fourth piece) (+ (fourth piece) (frag-width frag)))
                   (fifth piece) 1d0 (frag-height frag)))))
      ((and (element-p node) (element-box node)
            (member (box-kind (element-box node)) '(:replaced :inline-replaced)))
       ;; an image or a control: at its left or right edge
       (multiple-value-bind (x y w h) (element-rect node :scroll-x scroll-x :scroll-y scroll-y)
         (list (if (eql offset 0) x (+ x w)) y 1d0 h)))
      ((and (element-p node) (element-box node))
       ;; an element without text (an empty editing host): at the start of
       ;; its content, as high as its font
       (let* ((box (element-box node))
              (style (box-style box))
              (font (style-font style))
              (size (+ (clairn/platform:font-ascent font) (clairn/platform:font-descent font))))
         (multiple-value-bind (x y) (element-rect node :scroll-x scroll-x :scroll-y scroll-y)
           (if (vertical-style-p style)
               ;; (in a vertical writing mode: across the middle of the
               ;; first line, at the right in vertical-rl, as Chrome)
               (let ((middle (if (vertical-rl-style-p style)
                                 (- (+ (box-content-x box) (box-content-width box))
                                    (/ (font-line-height style font) 2))
                                 (+ (box-content-x box) (/ (font-line-height style font) 2)))))
                 (list (+ x (- middle (/ size 2)))
                       ;; (at the bottom in sideways-lr, where the line goes up)
                       (+ y (if (eq (sref style +writing-mode+) :sideways-lr)
                                (+ (box-content-y box) (box-content-height box) -1d0)
                                (box-content-y box)))
                       size 1d0))
               ;; (in the middle of its line, as Chrome)
               (list (+ x (box-content-x box))
                     (+ y (box-content-y box) (/ (- (font-line-height style font) size) 2))
                     1d0 size))))))))

(defun piece-extent (piece)
  "The place of PIECE (as CARET-PIECES gives them) on the axes of its
line (see FRAG-LINE-EXTENT): the start and the end across the lines and
along the line."
  (destructuring-bind (box frag map x y) piece
    (declare (ignore map))
    (frag-line-extent box x y (frag-width frag) (frag-height frag))))

(defun editable-rows (element)
  "The rows (the lines as drawn) of the text in the editing host ELEMENT,
the first first (top in a horizontal line, right in vertical-rl): lists
\(START END PIECES), START and END across the lines (see FRAG-LINE-EXTENT),
PIECES (as CARET-PIECES gives them) in order along the line, of its text
and its <br> elements."
  (let ((pieces '()) (rows '()))
    (when (element-box element)
      (do-boxes (box (element-box element))
        (when (or (selectable-text-box-p box)
                  (and (eq (box-kind box) :br) (box-fragments box) (box-container box)))
          (let ((map (and (eq (box-kind box) :text) (text-offset-map box))))
            (multiple-value-bind (ox oy) (text-box-origin box 0d0 0d0)
              (dolist (frag (box-fragments box))
                (when (eq (frag-kind frag) :text)
                  (push (list box frag map (+ ox (frag-x frag)) (+ oy (frag-y frag)))
                        pieces)))))))
      (dolist (piece (sort pieces #'< :key (lambda (p) (values (piece-extent p)))))
        (multiple-value-bind (top bottom) (piece-extent piece)
         (let* ((middle (/ (+ top bottom) 2))
               ;; (a piece is on a row when their middles are in each other)
               (row (find-if (lambda (r)
                               (or (<= (first r) middle (second r))
                                   (<= top (/ (+ (first r) (second r)) 2) bottom)))
                             rows)))
          (if row
              (setf (first row) (min (first row) top)
                    (second row) (max (second row) bottom)
                    (third row) (cons piece (third row)))
              (push (list top bottom (list piece)) rows)))))
      (dolist (row rows)
        (setf (third row) (sort (third row) #'<
                                :key (lambda (p) (nth-value 2 (piece-extent p)))))))
    (sort rows #'< :key #'first)))

(defun caret-line-axes (rows caret)
  "The middle of the caret rectangle CARET on the axes of the lines of
ROWS (see POINT-LINE-AXES): across the lines and along them."
  (point-line-axes (first (first (third (first rows))))
                   (+ (first caret) (/ (third caret) 2))
                   (+ (second caret) (/ (fourth caret) 2))))

(defun editable-caret-row (rows caret)
  "The position in ROWS of the row of the caret rectangle CARET."
  (let ((middle (caret-line-axes rows caret))
        (best nil) (best-d 0d0))
    (loop for row in rows
          for i from 0
          do (let ((d (cond ((< middle (first row)) (- (first row) middle))
                            ((> middle (second row)) (- middle (second row)))
                            (t 0d0))))
               (when (or (null best) (< d best-d))
                 (setf best i best-d d))))
    best))

(defun piece-place (piece edge)
  "The place of the caret at the start or the end (EDGE :start, :end) of
PIECE: its node, the offset there and the index in its box's text."
  (destructuring-bind (box frag map x y) piece
    (declare (ignore x y))
    (if map
        (let ((at (if (eq edge :start) (frag-start frag) (frag-end frag))))
          (values (box-node box) (aref map at)))
        (values (box-node box) 0))))

(defun row-end-place (rows k node offset)
  "NODE, OFFSET at the end of the last piece of the row K of ROWS:
where the next row goes on with the same text (the line wraps there), the
place at its start (after the white space where the line breaks).  Third
value: true when the caret belongs to the end of the row."
  (if (< k (1- (length rows)))
      (let ((next (first (third (nth (1+ k) rows)))))
        (if (and (third next) (eq (box-node (first next)) node))
            (multiple-value-bind (n o) (piece-place next :start)
              (values n (max o offset) t))
            (values node offset t)))
      (values node offset nil)))

(defun row-place-at (rows k x)
  "The place of the caret on the row K of ROWS nearest to X, along the
line (the y in a vertical line): its node, the offset and true when it
belongs to the end of the row."
  (let ((pieces (third (nth k rows)))
         (best nil) (best-dx 0d0))
    (dolist (piece pieces)
      (multiple-value-bind (top bottom fx fend) (piece-extent piece)
        (declare (ignore top bottom))
        (let ((dx (cond ((< x fx) (- fx x)) ((> x fend) (- x fend)) (t 0d0))))
          (when (or (null best) (< dx best-dx))
            (setf best piece best-dx dx)))))
    (destructuring-bind (box frag map &rest place) best
      (declare (ignore place))
      (if map
          (let ((at (frag-offset-at box frag x (nth-value 2 (piece-extent best)))))
            (if (and (= at (frag-end frag)) (eq best (car (last pieces))))
                (row-end-place rows k (box-node box) (aref map at))
                (values (box-node box) (aref map at) nil)))
          (values (box-node box) 0 nil)))))

(defun editable-vertical-place (element node offset upstream direction &optional goal-x)
  "Up or Down (DIRECTION :up, :down) in the editing host ELEMENT from the
caret at OFFSET in NODE (UPSTREAM: drawn at the end of its row): as
Chrome, to the row above or below nearest to the x GOAL-X (else the
caret's).  Values: the node, the offset, the x it went by and true when
the caret belongs to the end of the row; from the first row (the last)
the node is :start (:end).  NIL when the host shows no text."
  (let ((caret (editable-caret-rect node offset :upstream upstream))
        (rows (editable-rows element)))
    (when (and caret rows)
      (let ((x (or goal-x (nth-value 1 (caret-line-axes rows caret))))
            (k (editable-caret-row rows caret)))
        (if (eq direction :up)
            (if (plusp k)
                (multiple-value-bind (n o u) (row-place-at rows (1- k) x)
                  (values n o x u))
                (values :start 0 x nil))
            (if (< k (1- (length rows)))
                (multiple-value-bind (n o u) (row-place-at rows (1+ k) x)
                  (values n o x u))
                (values :end 0 x nil)))))))

(defun editable-row-edge-place (element node offset upstream direction)
  "Home or End (DIRECTION :home, :end) in the editing host ELEMENT from
the caret at OFFSET in NODE: as Chrome, to the start or the end of its row
(the line as drawn).  Values: the node, the offset and true when the
caret belongs to the end of the row (the line wraps there).  NIL when the
host shows no text."
  (let ((caret (editable-caret-rect node offset :upstream upstream))
        (rows (editable-rows element)))
    (when (and caret rows)
      (let* ((k (editable-caret-row rows caret))
             (pieces (third (nth k rows))))
        (if (eq direction :home)
            (piece-place (first pieces) :start)
            ;; (a <br> at the end of the row: the end of the text before it)
            (let ((piece (car (last pieces))))
              (when (and (null (third piece)) (rest pieces))
                (setf piece (car (last pieces 2))))
              (if (third piece)
                  (multiple-value-bind (n o) (piece-place piece :end)
                    (row-end-place rows k n o))
                  (piece-place piece :start))))))))

;;; ---- rectangles of text and of inline boxes (Range and Element.getClientRects)

(defun text-node-boxes (node)
  "The text boxes that show the text NODE: in the box of the nearest
ancestor element that has one."
  (let ((element (do ((n (node-parent node) (node-parent n)))
                     ((or (null n) (and (element-p n) (element-box n))) n)))
        (boxes '()))
    (when element
      (do-boxes (box (element-box element))
        (when (and (eq (box-kind box) :text) (eq (box-node box) node) (box-fragments box))
          (push box boxes))))
    (nreverse boxes)))

(defun text-node-rects (node from to &key (scroll-x 0d0) (scroll-y 0d0))
  "The rectangles (x y w h, page coordinates) of the characters FROM to TO
of the text NODE, one for each fragment (line) of its text that they
are in.  FROM = TO: the place of the caret there, a rectangle of no width.
Characters that are not drawn (collapsed white space, the space where a
line wraps): the places of the caret at FROM and at TO, as Chrome gives."
  (if (< from to)
      (let ((rects '()))
        (dolist (box (text-node-boxes node))
          (setf rects (revappend (box-span-rects box (text-offset-map box) from to
                                                 scroll-x scroll-y)
                                 rects)))
        (or (nreverse rects)
            (let ((a (text-node-rects node from from :scroll-x scroll-x :scroll-y scroll-y))
                  (b (text-node-rects node to to :scroll-x scroll-x :scroll-y scroll-y)))
              (append a (remove-if (lambda (r) (member r a :test #'equal)) b)))))
      (text-node-caret-rects node from scroll-x scroll-y)))

(defun text-node-caret-rects (node from scroll-x scroll-y)
  "The rectangles of no width (x y w h, page coordinates) where the caret
is at the character FROM of the text NODE.  Where a line wraps between two
characters (no white space or line break taken there), both places: the
end of the line and the start of the next one, as Chrome gives."
  (let ((rects '()))
    (dolist (box (text-node-boxes node))
      (let* ((map (text-offset-map box))
             (text (box-text box))
             (at (or (position-if (lambda (r) (>= r from)) map) (1- (length map))))
             (frags (remove-if-not (lambda (f) (and (eq (frag-kind f) :text)
                                                    (<= (frag-start f) at (frag-end f))))
                                   (box-fragments box)))
             ;; the fragment that has the character AT (unless characters
             ;; not kept, as a line break, come after FROM: the caret is
             ;; before them), and the one that ends just before it (unless
             ;; they come before FROM)
             (inside (and (= (aref map at) from)
                          (find-if (lambda (f) (< at (frag-end f))) frags)))
             (before (and (plusp at) (= (aref map (1- at)) (1- from))
                          (find-if (lambda (f) (and (< (frag-start f) at) (= at (frag-end f))))
                                   frags)))
             (places (cond ((and inside before) (list before inside))
                           ((or inside before) (list (or inside before)))
                           (frags (list (first frags)))
                           ;; (in the white space not drawn at the end of
                           ;; the text: at the end of its last fragment)
                           (t (let ((last nil))
                                (dolist (f (box-fragments box))
                                  (when (and (eq (frag-kind f) :text) (<= (frag-end f) at)
                                             (or (null last) (>= (frag-end f) (frag-end last))))
                                    (setf last f)))
                                (when last
                                  (setf at (frag-end last))
                                  (list last)))))))
        (multiple-value-bind (ox oy) (text-box-origin box scroll-x scroll-y)
          (dolist (frag places)
            (if (vertical-text-p box)
                ;; (in a vertical line: across the column, of no height)
                (push (list (+ ox (frag-x frag))
                            (+ oy (frag-y frag) (frag-char-down box frag at))
                            (frag-width frag) 0d0)
                      rects)
                (push (list (+ ox (frag-x frag)
                               (if (< at (frag-end frag))
                                   (frag-char-offset box frag at)
                                   (if (frag-font frag)
                                       (+ (clairn/platform:text-width
                                           (frag-font frag) text (frag-start frag) at)
                                          (frag-letter-spacing box frag at))
                                       0d0)))
                            (+ oy (frag-y frag)) 0d0 (frag-height frag))
                      rects))))))
    (nreverse rects)))

(defun element-rects (element &key (scroll-x 0d0) (scroll-y 0d0))
  "The rectangles (x y w h, page coordinates) of the border boxes of
ELEMENT, as getClientRects() gives them: for an inline box, one for each
of its fragments (lines); NIL when it has no box."
  (let ((box (element-box element)))
    (cond
      ((null box) nil)
      ((and (eq (box-kind box) :inline) (box-fragments box) (box-container box))
       (let ((rects '()))
         (dolist (b (cons box (remove-if-not (lambda (c) (eq (box-kind c) :inline))
                                             (getf (box-plist box) :continuations))))
           (let ((container (box-container b)))
             (when container
               (multiple-value-bind (cx cy) (box-absolute-position container)
                 (when (inside-fixed-p container) (incf cx scroll-x) (incf cy scroll-y))
                 (dolist (f (box-fragments b))
                   (when (eq (frag-kind f) :inline)
                     (push (list (+ cx (frag-x f)) (+ cy (frag-y f))
                                 (frag-width f) (frag-height f))
                           rects)))))))
         (nreverse rects)))
      (t (list (multiple-value-list (element-rect element :scroll-x scroll-x :scroll-y scroll-y)))))))
