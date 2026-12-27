;;;; Paint: from the laid-out box tree to a display list.
;;;;
;;;; The display list is a vector of items in painting order; an item is a
;;;; simple-vector whose first element names it (coordinates are page
;;;; coordinates in px):
;;;;
;;;;   #(:rect x y w h color)
;;;;   #(:border x y w h widths colors styles [radii])
;;;;                                               each a list: top right bottom left
;;;;                                               (RADII: the corners of a rounded
;;;;                                               dotted or dashed border)
;;;;   #(:text x y w h string start end font color baseline-y [letter-spacing])
;;;;   #(:image x y w h image)
;;;;   #(:gradient x y w h tiles)                  TILES: GRADIENT-TILE-SPEC
;;;;   #(:rrect x y w h color radii)               radii: top-left, top-right,
;;;;                                               bottom-right, bottom-left
;;;;   #(:ring x y w h color radii inner)          a border: INNER is (x y w h radii)
;;;;   #(:shadow x y w h color radii blur inner)   x y w h: the shadow's shape
;;;;   #(:mask x y w h image color)                the color where the image is opaque
;;;;   #(:layer x y w h radii opacity [mask]) ... #(:unlayer)
;;;;                                               a rounded clip and/or opacity; MASK
;;;;                                               (LAYER-MASK): an image whose alpha
;;;;                                               masks what is between
;;;;   #(:clip x y w h)  ...  #(:unclip)           what is between is clipped
;;;;   #(:fixed)  ...  #(:unfixed)                 does not move when the page scrolls
;;;;   #(:scale ox oy sx sy) ... #(:unscale)       scaled about the point ox, oy
;;;;   #(:transform x y w h a b c d ox oy [h]) ... #(:untransform)
;;;;     (H: when the transform is seen through a perspective, the 3x3
;;;;     matrix, a row-major vector of 9, that takes the points of the page
;;;;     to where they are drawn; it is drawn through H instead)
;;;;                                               transformed by the matrix a b c d
;;;;                                               about ox, oy; x y w h: what is
;;;;                                               drawn lies there before it
;;;;   #(:origin x y sx sy) ... #(:unorigin)       the display list of a frame: its
;;;;                                               viewport is at x, y and it is
;;;;                                               scrolled by sx, sy (not its
;;;;                                               fixed boxes)
;;;;
;;;; RENDER draws a display list on a canvas of the platform.

(defpackage :clairn/paint/paint
  (:use :cl :clairn/util)
  (:import-from :clairn/paint/gradient-color #:expand-gradient-stops)
  (:import-from :clairn/layout #:*box-styles-generation* #:*layer-piece* #:box
                #:box-absolute-position #:box-backface-hidden-p #:box-baseline #:box-border-bottom
                #:box-border-left #:box-border-right #:box-border-top #:box-children
                #:box-clip-rect #:box-clips-p #:box-container #:box-content-height
                #:box-content-width #:box-font #:box-fragments #:box-height #:box-hit-extent
                #:box-image #:box-kind #:box-lines #:box-node #:box-padding-bottom
                #:box-padding-left #:box-padding-right #:box-padding-top #:box-page-homography
                #:box-paint-children #:box-paint-homography #:box-paint-transform #:box-parent
                #:box-min-scroll-y #:box-plist #:box-pseudo #:box-scroll-extent #:box-scroll-height
                #:box-scroll-offset #:box-scroll-width #:box-scrollable-p #:box-style #:box-text
                #:box-width #:box-x #:box-y #:control-checked-p #:control-input-type
                #:control-value-string #:flex-or-grid-item-p #:frag #:frag-baseline #:frag-box
                #:frag-end #:frag-first-p #:frag-font #:frag-height #:frag-kind #:frag-last-p
                #:frag-level #:frag-start #:frag-text #:frag-trim #:frag-width #:frag-x #:frag-y
                #:fragment-layer #:h3-apply #:h3-mul #:inline-level-p #:layer-3d-chain #:layer-box
                #:layer-placement #:layered-box-p #:line #:line-fragments #:line-height
                #:line-width #:line-x #:line-y #:listbox-rows #:option-chosen-p #:piece-of-box-p
                #:point-in-polygon-p #:stacking-context-p #:stacking-layers #:style-font
                #:viewport-fixed-p)
  (:import-from :clairn/css #:*device-pixel-ratio* #:+-clairn-author-decorated+ #:+accent-color+
                #:+appearance+ #:+background-color+ #:+background-image+ #:+background-position+
                #:+background-repeat+ #:+background-size+ #:+black+ #:+border-bottom-color+
                #:+border-bottom-left-radius+ #:+border-bottom-right-radius+
                #:+border-bottom-style+ #:+border-collapse+ #:+border-left-color+
                #:+border-left-style+ #:+border-right-color+ #:+border-right-style+
                #:+border-top-color+ #:+border-top-left-radius+ #:+border-top-right-radius+
                #:+border-top-style+ #:+box-shadow+ #:+color+ #:+color-scheme+ #:+direction+
                #:+empty-cells+ #:+float+ #:+font-size+ #:+letter-spacing+ #:+list-style-type+
                #:+mask-clip+ #:+mask-composite+ #:+mask-image+ #:+mask-mode+ #:+mask-origin+
                #:+mask-position+ #:+mask-repeat+ #:+mask-size+ #:+object-fit+ #:+object-position+
                #:+opacity+ #:+outline-color+ #:+outline-offset+ #:+outline-style+
                #:+outline-width+ #:+overflow-x+ #:+overflow-y+ #:+position+ #:+resize+
                #:+text-combine-upright+ #:+text-decoration-color+ #:+text-decoration-line+
                #:+text-decoration-style+ #:+text-orientation+ #:+visibility+ #:+white+
                #:+writing-mode+ #:calc-p #:color #:color-a #:color-b #:color-equal #:color-g
                #:color-p #:color-r #:color-scheme-dark-p #:css-url-p #:css-url-resolution
                #:css-url-string #:dim #:gradient #:gradient-args #:gradient-interpolation
                #:gradient-kind #:gradient-p #:gradient-repeating #:gradient-stops #:make-color
                #:make-gradient #:make-pct #:origin-x #:origin-y #:pct-p #:pct-value #:resolve-lp
                #:used-color #:vertical-writing-mode-p)
  (:import-from :clairn/bidi #:reversed-run #:rtl-runs #:visual-string)
  (:import-from :clairn/dom #:do-children #:element-local-name #:element-namespace #:element-p
                #:get-attribute #:has-attribute #:name-member #:node-parent #:node-plist)
  (:import-from :clairn/platform)
  (:import-from :clairn/stages)
  (:import-from :clairn/native-element)
  (:import-from :clairn/layout/dump)
  (:import-from :clairn/layout/inline)
  (:export #:*canvas-image* #:*frame-items* #:*image-at-scale* #:*image-for-url*
           #:*painted-indeterminate-progress* #:*progress-phase* #:*reuse-paint* #:*svg-image*
           #:*svg-mask* #:*svg-proportions* #:*video-image* #:canvas-background #:display-list-extents #:extents-damage
           #:paint-box-image #:paint-document #:render-display-list #:resizer-corner
           #:resizer-left-p #:resizer-p #:scroll-layer-box-p #:scrollbar-track))
(in-package :clairn/paint/paint)

(defvar *items* nil "The display list being made (an adjustable vector).")

(defvar *paint-cull* nil
  "NIL, or the rectangle x0 y0 x1 y1 (a vector, in the coordinates of the
items) outside of which what is inside a clipping box is not painted: what
it shows, and some room around (PAINT-ATOMIC).")

(defvar *reuse-paint* nil
  "True when the items that boxes painted last time may be used again
(the boxes that changed are new; see PAINT-CHILD-KEPT).  The page says.")

(defvar *uncacheable* nil
  "Set while painting when what is painted changes by itself (a canvas, a
video, a frame): those items are not kept.")

(defparameter *ink-room* 300d0
  "How far what a box paints may go outside its extent (BOX-HIT-EXTENT):
shadows, outlines, glyphs.")


(defvar *image-for-url* nil
  "A function of a URL string that returns the decoded image, or NIL.")

(defvar *canvas-image* nil
  "A function of a <canvas> element that returns the image of its bitmap, or NIL.")

(defvar *video-image* nil
  "A function of a <video> element that returns the image of the frame it
shows, or NIL (its poster, or nothing, shows).")

(defvar *frame-items* nil
  "A function of an iframe element: the display list of the document it
shows, laid out for the content box of the iframe, or NIL.")

(defvar *progress-phase* nil
  "Where the moving piece of an indeterminate progress bar is: a number
from 0 to 1 that goes up and down with the time, or NIL (a still picture).")

(defvar *painted-indeterminate-progress* nil
  "Set to true when an indeterminate progress bar was painted (its piece
moves: the page is to be painted again soon).")

(defvar *svg-image* nil
  "A function of an <svg> element, its style and the size in px that
returns the element rasterized to an image, or NIL.")

(defvar *svg-mask* nil
  "A function of an element, the id of an SVG <mask> (mask-image:
url(#id)), the size of the element's border box in px and its style that
returns the mask rasterized: (values image type x y w h), TYPE :luminance
or :alpha (its mask-type), X Y W H its region in px from the corner of
the border box; IMAGE :transparent when nothing of it is opaque.  NIL
when there is no such <mask>.")

(defvar *image-at-scale* nil
  "NIL, or a function of a decoded image and a width and a height in device
px: the picture rasterized again at that size when it is made of vectors
(an SVG file), else NIL.")

(defvar *svg-proportions* nil
  "NIL, or a function of a decoded image: when it is of an SVG file with a
viewBox that lacks a width or a height, (values ratio width height), the
one it lacks NIL; else NIL.")

(defun sharp-image (image w h)
  "IMAGE, to be drawn at W x H px: the picture of an SVG file rasterized
again at that size in device px, as Chrome (scaled, it would be blurred)."
  (let ((ratio *device-pixel-ratio*))
    (or (and image *image-at-scale* (plusp w) (plusp h)
             (funcall *image-at-scale* image (* w ratio) (* h ratio)))
        image)))

(defmacro sref (style index) `(svref ,style ,index))

(declaim (inline emit))
(defun emit (&rest values)
  (vector-push-extend (coerce values 'simple-vector) *items*))

(defun visible-p (style)
  (eq (sref style +visibility+) :visible))

(defun transparent-p (color)
  (and (color-p color) (zerop (color-a color))))

;;; ---- backgrounds and borders

(defun background-natural-size (image resolution area-w area-h)
  "The natural size in CSS px of the background or mask IMAGE (RESOLUTION:
image px per CSS px) in a positioning area of AREA-W x AREA-H.  An SVG file
that has only the proportions of its viewBox is as large as fits in the area
(CSS Images: the default sizing algorithm)."
  (multiple-value-bind (ratio w h) (and *svg-proportions* (funcall *svg-proportions* image))
    (cond ((null ratio)
           (values (/ (coerce (clairn/platform:image-width image) 'double-float) resolution)
                   (/ (coerce (clairn/platform:image-height image) 'double-float) resolution)))
          (w (values w (/ w ratio)))
          (h (values (* h ratio) h))
          (t (let ((fitted (min area-w (* area-h ratio))))
               (values fitted (/ fitted ratio)))))))

(defun background-image-size (image-w image-h size area-w area-h)
  "The drawn size of a background image of natural size IMAGE-W x IMAGE-H."
  (cond ((eq size :cover)
         (let ((scale (max (/ area-w (max image-w 1d0)) (/ area-h (max image-h 1d0)))))
           (values (* image-w scale) (* image-h scale))))
        ((eq size :contain)
         (let ((scale (min (/ area-w (max image-w 1d0)) (/ area-h (max image-h 1d0)))))
           (values (* image-w scale) (* image-h scale))))
        (t
         (let ((w (resolve-lp (car size) area-w nil))
               (h (resolve-lp (cdr size) area-h nil)))
           (cond ((and w h) (values w h))
                 (w (values w (if (plusp image-w) (* image-h (/ w image-w)) image-h)))
                 (h (values (if (plusp image-h) (* image-w (/ h image-h)) image-w) h))
                 (t (values image-w image-h)))))))

(defun nth-or-last (n list)
  (or (nth n list) (lastcar list)))

(defun style-radii (style w h)
  "The corner radii of a W x H box with STYLE (top-left, top-right,
bottom-right, bottom-left), or NIL when all are 0."
  (flet ((radius (index)
           (let ((value (sref style index)))
             (if (consp value)
                 (max 0d0 (resolve-lp (car value) w 0d0))
                 0d0))))
    (let ((tl (radius +border-top-left-radius+)) (tr (radius +border-top-right-radius+))
          (br (radius +border-bottom-right-radius+)) (bl (radius +border-bottom-left-radius+)))
      (and (or (plusp tl) (plusp tr) (plusp br) (plusp bl))
           ;; radii that overlap are scaled down together
           (let ((f (min 1d0
                         (if (plusp (+ tl tr)) (/ w (+ tl tr)) 1d0)
                         (if (plusp (+ bl br)) (/ w (+ bl br)) 1d0)
                         (if (plusp (+ tl bl)) (/ h (+ tl bl)) 1d0)
                         (if (plusp (+ tr br)) (/ h (+ tr br)) 1d0))))
             (list (* f tl) (* f tr) (* f br) (* f bl)))))))

(defun svg-mask-url-p (image)
  "True when the mask layer IMAGE is url(#id): an SVG <mask> element."
  (and (css-url-p image) (string-prefix-p "#" (css-url-string image))))

(defun mask-image-of (style)
  "The decoded image of STYLE's mask, when it has one."
  (let ((mask (first (sref style +mask-image+))))
    (and (css-url-p mask) (not (svg-mask-url-p mask)) *image-for-url*
         (funcall *image-for-url* (css-url-string mask)))))

(defun radial-gradient-geometry (args w h)
  "The center and the radii (cx cy rx ry) of a radial gradient with ARGS
\(shape size position) in a W x H box."
  (destructuring-bind (shape size position) args
    (let* ((cx (resolve-lp (car position) w 0d0))
           (cy (resolve-lp (cdr position) h 0d0))
           (near-x (min (abs cx) (abs (- w cx)))) (far-x (max (abs cx) (abs (- w cx))))
           (near-y (min (abs cy) (abs (- h cy)))) (far-y (max (abs cy) (abs (- h cy)))))
      (multiple-value-bind (rx ry)
          (cond
            ((consp size)
             (let ((rx (max 0d0 (resolve-lp (first size) w 0d0))))
               (values rx (if (cdr size) (max 0d0 (resolve-lp (second size) h 0d0)) rx))))
            ((eq shape :circle)
             (let ((r (ecase size
                        (:closest-side (min near-x near-y))
                        (:farthest-side (max far-x far-y))
                        (:closest-corner
                         (min (sqrt (+ (* cx cx) (* cy cy)))
                              (sqrt (+ (expt (- w cx) 2) (* cy cy)))
                              (sqrt (+ (* cx cx) (expt (- h cy) 2)))
                              (sqrt (+ (expt (- w cx) 2) (expt (- h cy) 2)))))
                        (:farthest-corner
                         (sqrt (+ (* far-x far-x) (* far-y far-y)))))))
               (values r r)))
            (t
             ;; an ellipse through the corner keeps the ratio of the sides
             (ecase size
               (:closest-side (values near-x near-y))
               (:farthest-side (values far-x far-y))
               (:closest-corner (values (* near-x (sqrt 2d0)) (* near-y (sqrt 2d0))))
               (:farthest-corner (values (* far-x (sqrt 2d0)) (* far-y (sqrt 2d0)))))))
        (list cx cy rx ry)))))

(defun gradient-tile-size (size w h)
  "The size of a gradient (no size of its own) in mask-size or
background-size SIZE, in a W x H area."
  (if (member size '(:cover :contain))
      (values w h)
      (values (max 0d0 (resolve-lp (car size) w w))
              (max 0d0 (resolve-lp (cdr size) h h)))))

(defun tile-placement (repeat size tw th ax ay aw ah position)
  "Where the tiles of a background or mask layer go, a TW x TH image (its
size after background-size or mask-size SIZE) in the positioning area AX
AY AW AH with REPEAT (x . y) and POSITION (x . y): (values tw th x y
period-x period-y), the size of a tile (round changes it), the corner of
a tile and the distance from one tile to the next along each axis (NIL:
the tile is not repeated along it)."
  (let ((round-x (eq (car repeat) :round)) (round-y (eq (cdr repeat) :round))
        (ow tw) (oh th))
    (flet ((rounded (length area)
             ;; as many whole tiles as come nearest
             (if (and (> length 1d-9) (plusp area))
                 (/ area (max 1 (floor (+ (/ area length) 0.5d0))))
                 length)))
      (when round-x (setf tw (rounded tw aw)))
      (when round-y (setf th (rounded th ah)))
      ;; round along one axis keeps the ratio when the other size is auto
      (when (and round-x (not round-y) (consp size) (eq (cdr size) :auto) (> ow 1d-9))
        (setf th (* th (/ tw ow))))
      (when (and round-y (not round-x) (consp size) (eq (car size) :auto) (> oh 1d-9))
        (setf tw (* tw (/ th oh)))))
    (flet ((axis (mode tile start area lp)
             (let ((placed (+ start (resolve-lp lp (- area tile) 0d0)))
                   (count (if (> tile 1d-9) (floor (+ (/ area tile) 1d-6)) 0)))
               (case mode
                 (:no-repeat (values placed nil))
                 ;; as many as fit, the first and the last at the edges
                 (:space (if (>= count 2)
                             (values start (+ tile (/ (max 0d0 (- area (* count tile)))
                                                      (1- count))))
                             (values placed nil)))
                 (t (values placed (and (> tile 1d-9) tile)))))))
      (multiple-value-bind (x period-x) (axis (car repeat) tw ax aw (car position))
        (multiple-value-bind (y period-y) (axis (cdr repeat) th ay ah (cdr position))
          (values tw th x y period-x period-y))))))

(defun gradient-tile-spec (gradient color size position repeat w h
                           &optional (ax 0d0) (ay 0d0) (aw w) (ah h))
  "How GRADIENT (COLOR: currentColor) is painted in a W x H area, or NIL:
\(kind period-x period-y x y w h . data), x y w h the first tile as
fractions of W and H and PERIOD-X, PERIOD-Y the distances from a tile to
the next (fractions of W and H; NIL: not repeated).  SIZE, POSITION,
REPEAT: the layer's background-size (or mask-size) and so on; AX AY AW
AH: the positioning area in the area.  DATA is (angle stops repeating)
for KIND :linear, (cx cy rx ry stops repeating) for :radial and (cx cy
angle stops repeating) for :conic, the geometry in fractions of the
tile; STOPS (position r g b a)."
  (when (or (<= w 0) (<= h 0)) (return-from gradient-tile-spec nil))
  (multiple-value-bind (tw th tx ty period-x period-y)
      (multiple-value-bind (tw th) (gradient-tile-size size aw ah)
        (tile-placement repeat size tw th ax ay aw ah position))
    (let* ((args (gradient-args gradient))
           (repeating (gradient-repeating gradient))
           (data
             (ecase (gradient-kind gradient)
               (:linear
                (let* ((angle (or args 180d0))
                       (radians (* angle (/ pi 180d0)))
                       (length (+ (abs (* tw (sin radians))) (abs (* th (cos radians))))))
                  (list angle (resolved-gradient-stops gradient color length))))
               (:radial
                (unless args (return-from gradient-tile-spec nil))
                (destructuring-bind (cx cy rx ry) (radial-gradient-geometry args tw th)
                  (list (if (plusp tw) (/ cx tw) 0d0) (if (plusp th) (/ cy th) 0d0)
                        (if (plusp tw) (/ rx tw) 0d0) (if (plusp th) (/ ry th) 0d0)
                        (resolved-gradient-stops gradient color rx))))
               (:conic
                (destructuring-bind (angle center) (or args (list 0d0 (cons (make-pct 50)
                                                                            (make-pct 50))))
                  (list (if (plusp tw) (/ (resolve-lp (car center) tw 0d0) tw) 0d0)
                        (if (plusp th) (/ (resolve-lp (cdr center) th 0d0) th) 0d0)
                        angle
                        (resolved-gradient-stops gradient color 360d0)))))))
      (list* (gradient-kind gradient)
             (and period-x (/ period-x w)) (and period-y (/ period-y h))
             (/ tx w) (/ ty h) (/ tw w) (/ th h)
             (append data (list (and repeating t)))))))

(defun layer-value (i list)
  "The value of a list-valued property (mask-size and so on) for layer I:
the list is repeated as many times as needed."
  (and list (nth (mod i (length list)) list)))

(defun box-area-rect (box area w h)
  "The border box, padding box or content box (AREA) of BOX in its W x H
border box: (x y w h).  Any other AREA (fill-box ...) is the border box."
  (let ((left 0d0) (top 0d0) (right 0d0) (bottom 0d0))
    (when (and box (member area '(:padding-box :content-box)))
      (incf left (box-border-left box)) (incf top (box-border-top box))
      (incf right (box-border-right box)) (incf bottom (box-border-bottom box)))
    (when (and box (eq area :content-box))
      (incf left (box-padding-left box)) (incf top (box-padding-top box))
      (incf right (box-padding-right box)) (incf bottom (box-padding-bottom box)))
    (list left top (max 0d0 (- w left right)) (max 0d0 (- h top bottom)))))

(defun mask-image-tiles (image style i area)
  "The tiles of the mask layer I of STYLE, whose image is IMAGE, in px
from the corner of the border box: (kind period-x period-y x y w h .
data) as GRADIENT-TILE-SPEC makes them; KIND :image has DATA (image).
AREA: the positioning area (x y w h).  NIL: the layer is transparent (an
image that is not decoded)."
  (destructuring-bind (ax ay aw ah) area
    (let ((size (layer-value i (sref style +mask-size+)))
          (position (layer-value i (sref style +mask-position+)))
          (repeat (or (layer-value i (sref style +mask-repeat+)) '(:repeat . :repeat))))
      (cond
        ((gradient-p image)
         ;; (in px: an area of 1 x 1)
         (gradient-tile-spec image +black+ size position repeat 1d0 1d0 ax ay aw ah))
        ((css-url-p image)
         (let ((decoded (and *image-for-url* (funcall *image-for-url* (css-url-string image)))))
           (when (and decoded (plusp (clairn/platform:image-width decoded))
                      (plusp (clairn/platform:image-height decoded)))
             (multiple-value-bind (tw th)
                 (multiple-value-bind (iw ih)
                     (background-natural-size decoded (css-url-resolution image) aw ah)
                   (background-image-size iw ih size aw ah))
               (multiple-value-bind (tw th tx ty period-x period-y)
                   (tile-placement repeat size tw th ax ay aw ah position)
                 (list :image period-x period-y tx ty tw th
                       (sharp-image decoded tw th)))))))
        (t nil)))))

(defun mask-layers (style box w h)
  "The mask layers of STYLE over the W x H border box of BOX, top first,
or NIL when it has no mask: a list of (composite mode clip tiles) in px
from the corner of the border box.  COMPOSITE: how the layer is put
on the layers under it (:add :subtract :intersect :exclude); MODE
:alpha or :luminance; CLIP: the rectangle (x y w h) out of which the
layer is transparent, NIL for no-clip; TILES: MASK-IMAGE-TILES.  A
url(#id) of an SVG <mask> element (*SVG-MASK*) is drawn over its region,
neither tiled nor clipped by mask-clip, with its mask-type when mask-mode
is match-source.  (When there is no such <mask>: no mask.)"
  (let ((images (sref style +mask-image+))
        (element (and box (box-node box))))
    (unless (or (<= w 0) (<= h 0) (every (lambda (image) (eq image :none)) images))
      (let ((svg-masks
              (loop for image in images
                    collect (and (svg-mask-url-p image)
                                 (let ((found (and *svg-mask* (clairn/dom:element-p element)
                                                   (multiple-value-list
                                                    (funcall *svg-mask* element
                                                             (subseq (css-url-string image) 1)
                                                             w h style)))))
                                   (if (first found)
                                       found
                                       (return-from mask-layers nil)))))))
        (loop for image in images
              for svg-mask in svg-masks
              for i from 0
              collect (let ((clip (layer-value i (sref style +mask-clip+)))
                            (mode (layer-value i (sref style +mask-mode+)))
                            (composite (or (layer-value i (sref style +mask-composite+)) :add)))
                        (if svg-mask
                            (destructuring-bind (picture type mx my mw mh) svg-mask
                              (list composite
                                    (if (member mode '(:luminance :alpha)) mode type)
                                    nil
                                    (and (not (eq picture :transparent))
                                         (list :image nil nil mx my mw mh picture))))
                            (list composite
                                  (if (eq mode :luminance) :luminance :alpha)
                                  (and (not (eq clip :no-clip)) (box-area-rect box clip w h))
                                  (and (not (eq image :none))
                                       (mask-image-tiles
                                        image style i
                                        (box-area-rect
                                         box (layer-value i (sref style +mask-origin+))
                                         w h)))))))))))

(defun mask-layers-in-frame (layers dx dy fx fy fw fh &optional piece)
  "LAYERS (MASK-LAYERS) moved by DX, DY, with their rectangles as fractions
of the frame FX FY FW FH, as a :layer item over the frame has them.
PIECE (x y w h, after the move): the layers are transparent out of it."
  (flet ((x (v) (/ (- (+ v dx) fx) fw))
         (y (v) (/ (- (+ v dy) fy) fh)))
    (mapcar (lambda (layer)
              (destructuring-bind (composite mode clip tiles) layer
                (let ((clip (cond ((and clip piece)
                                   (destructuring-bind (cx cy cw ch) clip
                                     (destructuring-bind (px py pw ph) piece
                                       (let ((x0 (max (+ cx dx) px)) (y0 (max (+ cy dy) py))
                                             (x1 (min (+ cx dx cw) (+ px pw)))
                                             (y1 (min (+ cy dy ch) (+ py ph))))
                                         (list (- x0 dx) (- y0 dy)
                                               (max 0d0 (- x1 x0)) (max 0d0 (- y1 y0)))))))
                                  (piece (destructuring-bind (px py pw ph) piece
                                           (list (- px dx) (- py dy) pw ph)))
                                  (t clip))))
                  (list composite mode
                        (and clip (destructuring-bind (cx cy cw ch) clip
                                    (list (x cx) (y cy) (/ cw fw) (/ ch fh))))
                        (and tiles
                             (destructuring-bind (kind period-x period-y tx ty tw th &rest data)
                                 tiles
                               (list* kind (and period-x (/ period-x fw))
                                      (and period-y (/ period-y fh))
                                      (x tx) (y ty) (/ tw fw) (/ th fh) data)))))))
            layers)))

(defun box-mask (box style w h)
  "The mask of the block BOX (STYLE) whose border box is W x H, for a
:layer item: (values mask x y w h), the rectangle of the item from the
corner of the border box (the border box, or with mask-clip no-clip what
the box paints), MASK (CANVAS-MASK) a list of one group of layers.  NIL
when it has no mask."
  (let ((layers (mask-layers style box w h)))
    (when layers
      (multiple-value-bind (x0 y0 x1 y1)
          (if (some (lambda (layer) (null (third layer))) layers)
              (ink-extent box)
              (values 0d0 0d0 w h))
        (let ((fw (max 1d0 (- x1 x0))) (fh (max 1d0 (- y1 y0))))
          (values (list (mask-layers-in-frame layers 0d0 0d0 x0 y0 fw fh))
                  x0 y0 fw fh))))))

(defun inline-box-mask (box style)
  "The mask of the inline BOX (STYLE) for a :layer item over its
fragments: (values mask x y w h) in the coordinates of its container, or
NIL.  The fragments are painted as if they were one box, side by side
\(box-decoration-break: slice): one group of layers for each fragment."
  (let ((fragments (box-fragments box)))
    (when fragments
      (let* ((sw (reduce #'+ fragments :key #'frag-width))
             (sh (reduce #'max fragments :key #'frag-height))
             (layers (mask-layers style box sw sh)))
        (when layers
          (let ((x0 (reduce #'min fragments :key #'frag-x))
                (y0 (reduce #'min fragments :key #'frag-y))
                (x1 (reduce #'max fragments :key (lambda (f) (+ (frag-x f) (frag-width f)))))
                (y1 (reduce #'max fragments :key (lambda (f) (+ (frag-y f) (frag-height f)))))
                (offset 0d0) (groups '()))
            (let ((fw (max 1d0 (- x1 x0))) (fh (max 1d0 (- y1 y0))))
              (dolist (f fragments)
                (let ((dx (- (frag-x f) offset)) (dy (frag-y f)))
                  (push (mask-layers-in-frame layers dx dy x0 y0 fw fh
                                              (list (frag-x f) (frag-y f)
                                                    (frag-width f) (frag-height f)))
                        groups)
                  (incf offset (frag-width f))))
              (values (nreverse groups) x0 y0 fw fh))))))))

(defun canvas-tiles (tiles x y w h)
  "The tiles of a :gradient item or a mask layer (GRADIENT-TILE-SPEC) over
the rectangle X Y W H, as CANVAS-FILL-GRADIENT-TILES and CANVAS-PUSH-LAYER
take them: (kind tx ty tw th period-x period-y . data) with the tile, the
periods (NIL: not repeated) and the geometry in canvas coordinates."
  (destructuring-bind (kind period-x period-y fx fy fw fh &rest data) tiles
    (let ((tw (* fw w)) (th (* fh h)))
      (list* kind (+ x (* fx w)) (+ y (* fy h)) tw th
             (and period-x (* period-x w)) (and period-y (* period-y h))
             (case kind
               (:radial
                (destructuring-bind (cx cy rx ry &rest more) data
                  (list* (* cx tw) (* cy th) (* rx tw) (* ry th) more)))
               (:conic
                (destructuring-bind (cx cy &rest more) data
                  (list* (* cx tw) (* cy th) more)))
               (t data))))))

(defun canvas-mask (mask x y w h)
  "The MASK of a :layer item (BOX-MASK) over the rectangle X Y W H, as
CANVAS-PUSH-LAYER takes it: a list of groups (what each masks is added),
a group a list of layers (composite mode clip tiles), top first, CLIP
\(x y w h) or NIL and TILES (CANVAS-TILES) in canvas coordinates (NIL:
transparent)."
  (mapcar (lambda (group)
            (mapcar (lambda (layer)
                      (destructuring-bind (composite mode clip tiles) layer
                        (list composite mode
                              (and clip (destructuring-bind (cx cy cw ch) clip
                                          (list (+ x (* cx w)) (+ y (* cy h))
                                                (* cw w) (* ch h))))
                              (and tiles (canvas-tiles tiles x y w h)))))
                    group))
          mask))

(defun paint-background (style x y w h &optional (bx x) (by y) (bw w) (bh h) radii
                                                  (icon t))
  "Paint the background of STYLE in the border box X,Y,W,H.  BX..BH is the
positioning area (the padding box), when it differs.  ICON false: a
url() mask that is loaded is not painted here (a :layer masks the box)."
  (let ((color (used-color style +background-color+))
        (mask (and (css-url-p (first (sref style +mask-image+))) (mask-image-of style))))
    (cond
      ((and (css-url-p (first (sref style +mask-image+)))
            (not (svg-mask-url-p (first (sref style +mask-image+))))
            (or icon (null mask)))
       ;; an icon: the background shows through the mask image
       (when (and mask (not (transparent-p color)))
         (multiple-value-bind (iw ih)
             (background-natural-size mask (css-url-resolution (first (sref style +mask-image+)))
                                      w h)
           (multiple-value-bind (dw dh)
               (background-image-size iw ih (first (sref style +mask-size+)) w h)
             (let ((position (first (sref style +mask-position+))))
               (emit :mask
                     (+ x (resolve-lp (car position) (- w dw) 0d0))
                     (+ y (resolve-lp (cdr position) (- h dh) 0d0))
                     dw dh (sharp-image mask dw dh) color)))))
       (return-from paint-background nil))
      ((transparent-p color))
      (radii (emit :rrect x y w h color radii))
      (t (emit :rect x y w h color))))
  (let ((images (sref style +background-image+)))
    (unless (and (null (cdr images)) (eq (car images) :none))
      (when radii (emit :layer x y w h radii 1))
      ;; layers are painted last to first
      (loop for i from (1- (length images)) downto 0
            do (let ((image (nth i images)))
                 (cond
                   ((gradient-p image)
                    (let ((spec (gradient-tile-spec
                                 image (used-color style +color+)
                                 (nth-or-last i (sref style +background-size+))
                                 (nth-or-last i (sref style +background-position+))
                                 (nth-or-last i (sref style +background-repeat+))
                                 w h (- bx x) (- by y) bw bh)))
                      (when spec (emit :gradient x y w h spec))))
                   ((css-url-p image)
                    (let ((decoded (and *image-for-url*
                                        (funcall *image-for-url* (css-url-string image)))))
                      (when decoded
                        (paint-background-image
                         decoded x y w h bx by bw bh
                         (nth-or-last i (sref style +background-position+))
                         (nth-or-last i (sref style +background-size+))
                         (nth-or-last i (sref style +background-repeat+))
                         (css-url-resolution image))))))))
      (when radii (emit :unlayer)))))

(defun paint-background-image (image x y w h bx by bw bh position size repeat
                               &optional (resolution 1d0))
  "RESOLUTION: image px per CSS px (of an image-set() candidate)."
  (multiple-value-bind (iw ih) (background-natural-size image resolution bw bh)
    (when (and (plusp iw) (plusp ih))
      (multiple-value-bind (dw dh) (background-image-size iw ih size bw bh)
        (when (and (>= dw 0.5d0) (>= dh 0.5d0))
          (multiple-value-bind (dw dh px py period-x period-y)
              (tile-placement repeat size dw dh bx by bw bh position)
          (let ((x0 (if period-x (- px (* period-x (fceiling (/ (- px x) period-x)))) px))
                (y0 (if period-y (- py (* period-y (fceiling (/ (- py y) period-y)))) py))
                (x1 (if period-x (+ x w) (+ px dw)))
                (y1 (if period-y (+ y h) (+ py dh)))
                (sharp (sharp-image image dw dh))
                (count 0))
            (emit :clip x y w h)
            (loop for ty = y0 then (+ ty (or period-y dh))
                  while (< ty y1)
                  do (loop for tx = x0 then (+ tx (or period-x dw))
                           while (< tx x1)
                           do (emit :image tx ty dw dh sharp)
                              (incf count)
                              (when (> count 4000) (return)))
                     (when (> count 4000) (return)))
            (emit :unclip))))))))

;;; Chrome draws an inset, outset, groove or ridge border whose color is
;;; currentcolor (iframe { border: 2px inset }, hr) from #EEEEEE, whatever
;;; the color of the text.
(defparameter +three-d-current-color+ (make-color 238 238 238))

(defun border-colors (style)
  "The colors of the borders of STYLE (top right bottom left)."
  (loop for color in (list +border-top-color+ +border-right-color+
                           +border-bottom-color+ +border-left-color+)
        for side-style in (list +border-top-style+ +border-right-style+
                                +border-bottom-style+ +border-left-style+)
        collect (if (and (eq (sref style color) :currentcolor)
                         (member (sref style side-style) '(:inset :outset :groove :ridge)))
                    +three-d-current-color+
                    (used-color style color))))

(defun paint-border (box style x y w h &optional radii)
  (let ((top (box-border-top box)) (right (box-border-right box))
        (bottom (box-border-bottom box)) (left (box-border-left box)))
    (when (or (plusp top) (plusp right) (plusp bottom) (plusp left))
      (let ((colors (border-colors style))
            (styles (list (sref style +border-top-style+) (sref style +border-right-style+)
                          (sref style +border-bottom-style+) (sref style +border-left-style+))))
        (if (and radii
                 (every (lambda (c) (color-equal c (first colors))) colors)
                 (every (lambda (s) (member s '(:solid :none :hidden))) styles))
            ;; a rounded border of one color: the ring between two rounded rectangles
            (emit :ring x y w h (first colors) radii
                  (list (+ x left) (+ y top) (- w left right) (- h top bottom)
                        (destructuring-bind (tl tr br bl) radii
                          (list (max 0d0 (- tl (max left top))) (max 0d0 (- tr (max right top)))
                                (max 0d0 (- br (max right bottom)))
                                (max 0d0 (- bl (max left bottom)))))))
            (if (and radii
                     (every (lambda (c) (color-equal c (first colors))) colors)
                     (member (first styles) '(:dotted :dashed))
                     (every (lambda (s) (eq s (first styles))) styles))
                ;; dots or dashes of one color all around a rounded box:
                ;; along the curves of the corners (RENDER-ROUNDED-DASHED-BORDER)
                (emit :border x y w h (list top right bottom left) colors styles radii)
                (emit :border x y w h (list top right bottom left) colors styles)))))))

(defun paint-shadows (style x y w h radii inset-phase)
  "The box shadows of STYLE: the outer ones, or the inset ones."
  (let ((shadows (sref style +box-shadow+)))
    (when (consp shadows)
      (dolist (shadow (reverse shadows))
        (destructuring-bind (inset dx dy blur spread color) shadow
          (let ((color (if (color-p color) color (sref style +color+)))
                (dx (resolve-lp dx 0d0 0d0)) (dy (resolve-lp dy 0d0 0d0))
                (blur (max 0d0 (resolve-lp blur 0d0 0d0)))
                (spread (resolve-lp spread 0d0 0d0))
                (radii (or radii (list 0d0 0d0 0d0 0d0))))
            (when (and (eq (and inset t) inset-phase) (not inset)
                       (plusp (color-a color)))
              (emit :shadow (- (+ x dx) spread) (- (+ y dy) spread)
                    (+ w (* 2 spread)) (+ h (* 2 spread))
                    color
                    (mapcar (lambda (r) (if (plusp r) (max 0d0 (+ r spread)) 0d0)) radii)
                    blur (list x y w h radii)))))))))

(defvar *later-scrollbars* '()
  "The scroll containers of the current stacking context that are not
stacking contexts themselves and clip some of its layers (with z-index 0
or more): their thumbs are painted over those layers, after the last of
them (PAINT-LAYERS), not with the box.")

(defvar *outlines* nil
  "The outlines of the boxes painted in the current PAINT-ATOMIC, waiting
to be painted over its content: a list of (x y w h style), newest first.")

(defun note-outline (style x y w h)
  "Paint the outline of the border box X, Y, W, H (STYLE) later, over the
content (CSS: outlines are drawn last)."
  (let ((outline (sref style +outline-style+)))
    (unless (member outline '(:none :hidden))
      (push (list x y w h style) *outlines*))))

(defun paint-outlines (outlines)
  "outline-style auto (the focus ring) is a 2 px ring in the focus ring color."
  (dolist (o (reverse outlines))
    (destructuring-bind (x y w h style) o
      (let* ((auto (eq (sref style +outline-style+) :auto))
             (width (if auto 2d0 (sref style +outline-width+)))
             (offset (sref style +outline-offset+))
             (offset (if (realp offset) offset 0d0))
             (color (used-color style +outline-color+))
             (d (+ width offset)))
        (when (plusp width)
          (emit :border (- x d) (- y d) (+ w d d) (+ h d d)
                (list width width width width)
                (list color color color color)
                (let ((s (if auto :solid (sref style +outline-style+))))
                  (list s s s s))))))))

(defun paint-box-decorations (box x y)
  "Background and border of BOX, whose border box is at X, Y."
  (let ((style (box-style box)))
    (when (eq (box-kind box) :table-cell)
      (paint-row-backgrounds box x y))
    (when (and style (visible-p style) (box-node box)
               (not (member (box-kind box) '(:text :marker :br :viewport
                                             ;; painted behind each of their cells
                                             :table-row-group :table-row
                                             :table-column :table-column-group)))
               (not (hidden-empty-cell-p box))
               ;; (the browser draws checkboxes and radio buttons)
               (not (natively-drawn-input-p box)))
      (let ((w (box-width box)) (h (box-height box))
             (grid-top (getf (box-plist box) :grid-top))
             (legend (getf (box-plist box) :legend)))
        ;; a fieldset: its legend is on the top border
        (when legend
          (let ((offset (max 0d0 (/ (- (second legend) (first legend)) 2))))
            (setf y (+ y offset) h (- h offset))))
        ;; a table with captions: the box of the table is around the grid
        (when grid-top
          (setf y (+ y grid-top)
                h (getf (box-plist box) :grid-height)))
        (let ((radii (style-radii style w h)))
          (unless (eq (sref style +box-shadow+) :none)
            (paint-shadows style x y w h radii nil))
          (cond
            ((natively-drawn-text-field-p box)
             (paint-native-text-field box style x y w h))
            ((natively-drawn-button-p box)
             (paint-native-button box style x y w h))
            ((natively-drawn-select-p box)
             (paint-native-select box style x y w h))
            ((not (root-or-body-background-propagated-p box))
             (paint-background style x y w h
                              (+ x (box-border-left box)) (+ y (box-border-top box))
                              (- w (box-border-left box) (box-border-right box))
                              (- h (box-border-top box) (box-border-bottom box))
                              radii nil)))
          ;; collapsed borders are painted after the cells
          (paint-listbox-option box x y)
          (cond ((natively-drawn-text-field-p box))
                ((natively-drawn-button-p box))
                ((natively-drawn-select-p box))
                ((or (getf (box-plist box) :collapsed-border)
                     (and (member (box-kind box) '(:table :inline-table))
                          (eq (sref style +border-collapse+) :collapse))))
                (legend (paint-fieldset-border box style x y w h))
                (t (paint-border box style x y w h radii)))
          (note-outline style x y w h))))))

;;; ---- form controls drawn by the browser (as Chrome draws them)

(defun control-element (box)
  "The element of BOX when BOX is its own box (not a pseudo-element)."
  (let ((node (box-node box)))
    (and node (null (box-pseudo box)) (clairn/dom:element-p node)
         (eq (clairn/dom:element-namespace node) :html)
         node)))

(defun html-named (node &rest names)
  (and node (clairn/dom:element-p node)
       (eq (clairn/dom:element-namespace node) :html)
       (clairn/dom:name-member (clairn/dom:element-local-name node) names)))

(defun native-appearance-p (style)
  (not (eq (sref style +appearance+) :none)))

(defun natively-drawn-input-p (box)
  "True for a checkbox or a radio button that the browser draws: its CSS
background and border are not painted."
  (let ((element (control-element box)))
    (and element (html-named element "input")
         (native-appearance-p (box-style box))
         (member (control-input-type element) '("checkbox" "radio") :test #'string=))))

(defun natively-drawn-text-field-p (box)
  "True for a one-line text field that the browser draws (its border and
background are the user agent's): Chrome draws a thin rounded gray line
instead of the 2px inset border."
  (let ((element (control-element box)))
    (and element (html-named element "input")
         (native-appearance-p (box-style box))
         (eql (sref (box-style box) +-clairn-author-decorated+) 0)
         (member (control-input-type element)
                 '("text" "search" "email" "url" "tel" "password" "number" ""
                   "date" "time" "datetime-local" "month" "week")
                 :test #'string=))))

(defun paint-native-text-field (box style x y w h)
  "The look of NativeThemeBase::PaintTextField: the background in a
rounded rectangle and a 1px line around it (fainter when disabled)."
  (when (and (> w 2) (> h 2))
    (let ((disabled (clairn/dom:has-attribute (control-element box) "disabled"))
          (background (used-color style +background-color+)))
      (emit :rrect x y w h background (list 2d0 2d0 2d0 2d0))
      (emit :ring x y w h (if disabled (make-color 118 118 118 0.3d0) (gray 118))
            (list 2d0 2d0 2d0 2d0)
            (list (+ x 1) (+ y 1) (- w 2) (- h 2) (list 1d0 1d0 1d0 1d0))))))

(defun natively-drawn-button-p (box)
  "True for a push button that the browser draws (the page does not set
its border or background): Chrome draws a rounded rectangle with a 1px
line instead of the 2px outset border."
  (let ((element (control-element box)))
    (and element
         (native-appearance-p (box-style box))
         (eql (sref (box-style box) +-clairn-author-decorated+) 0)
         (or (html-named element "button")
             (and (html-named element "input")
                  (member (control-input-type element) '("submit" "reset" "button")
                          :test #'string=))))))

(defun paint-native-button (box style x y w h)
  "The look of NativeThemeBase::PaintButton: the fill in a rounded
rectangle inside a 1px rounded line.  A disabled button is fainter (the
colors are those that Chrome's pixels show over black and over white)."
  (when (and (> w 2) (> h 2))
    (let ((disabled (clairn/dom:has-attribute (control-element box) "disabled")))
      (emit :rrect (+ x 1) (+ y 1) (- w 2) (- h 2)
            (if disabled (make-color 216 216 216 0.44d0) (used-color style +background-color+))
            (list 1d0 1d0 1d0 1d0))
      (emit :ring x y w h (if disabled (make-color 152 152 152 0.46d0) (gray 118))
            (list 2d0 2d0 2d0 2d0)
            (list (+ x 1) (+ y 1) (- w 2) (- h 2) (list 1d0 1d0 1d0 1d0))))))

(defun natively-drawn-select-p (box)
  "True for a drop-down list that the browser draws (the page does not
set its border or background): Chrome paints the field's background, not
the buttonface of its style, in a rectangle with rounded corners."
  (let ((element (control-element box)))
    (and element (html-named element "select")
         (not (listbox-rows element))
         (native-appearance-p (box-style box))
         (eql (sref (box-style box) +-clairn-author-decorated+) 0))))

(defun paint-native-select (box style x y w h)
  "The look of NativeThemeBase::PaintMenuList: white (#3b3b3b in the dark
scheme; a faint gray when disabled) in a rectangle with corners rounded
2px, inside a 1px line of the border color.  Chrome draws them without
anti-aliasing: whole device pixels, those whose middle is in the shape."
  (when (and (> w 2) (> h 2))
    (let ((disabled (clairn/dom:has-attribute (control-element box) "disabled"))
          (ratio *device-pixel-ratio*))
      (multiple-value-bind (outer inner) (aliased-ring-rows x y w h 2 1 ratio)
        (emit-pixel-rows outer ratio
                         (cond ((dark-controls-p style) (gray 59))
                               (disabled (make-color 239 239 239 0.3d0))
                               (t (gray 255))))
        (emit-pixel-rows inner ratio (used-color style +border-top-color+))))))

(defun aliased-rrect-span (row left top right bottom radius)
  "The device pixels of ROW (a device row) in the rectangle LEFT, TOP,
RIGHT, BOTTOM (device px) with corners rounded by RADIUS, drawn without
anti-aliasing (as Skia does them: a pixel is in when its middle is a
quarter pixel inside the arc), as the first and the end column; NIL when
none."
  (let* ((middle (+ row 0.5d0))
         (dy (cond ((< middle (+ top radius)) (- (+ top radius) middle))
                   ((> middle (- bottom radius)) (- middle (- bottom radius)))
                   (t 0d0)))
         (reach (- radius 0.25d0)))
    (cond ((or (< middle top) (> middle bottom)) nil)
          ((zerop dy) (cons left right))
          ((>= dy reach) nil)
          (t (let* ((s (sqrt (- (* reach reach) (* dy dy))))
                    (from (1+ (floor (- (+ left radius) s 0.5d0))))
                    (to (ceiling (- (+ (- right radius) s) 0.5d0))))
               (and (< from to) (cons (max from left) (min to right))))))))

(defun aliased-ring-rows (x y w h radius width ratio)
  "The pixel rows of a rectangle X, Y, W, H (CSS px) with corners rounded
by RADIUS and of the line WIDTH px wide inside its edge, drawn without
anti-aliasing at RATIO device px a CSS px.  Two values: the rows of the
whole shape and those of the line, each a list of (top count spans) in
device px, a span being (from . to)."
  (let ((left (round (* x ratio))) (top (round (* y ratio)))
        (right (round (* (+ x w) ratio))) (bottom (round (* (+ y h) ratio)))
        (r (* radius ratio)) (inset (max 1 (round (* width ratio))))
        (outer '()) (line '()))
    (flet ((add (rows row spans)
             ;; (a row like the one above lengthens it)
             (if (and rows (equal (third (first rows)) spans)
                      (= (+ (first (first rows)) (second (first rows))) row))
                 (progn (incf (second (first rows))) rows)
                 (cons (list row 1 spans) rows))))
      (loop for row from top below bottom
            for span = (aliased-rrect-span row left top right bottom r)
            for hole = (aliased-rrect-span row (+ left inset) (+ top inset)
                                           (- right inset) (- bottom inset)
                                           (max 0d0 (- r inset)))
            when span
              do (setf outer (add outer row (list span)))
                 (setf line (add line row
                                 (if hole
                                     (remove-if (lambda (s) (>= (car s) (cdr s)))
                                                (list (cons (car span) (car hole))
                                                      (cons (cdr hole) (cdr span))))
                                     (list span))))))
    (values (nreverse outer) (nreverse line))))

(defun emit-pixel-rows (rows ratio color)
  "Fill the device pixels of ROWS (as ALIASED-RING-ROWS gives them) with
COLOR."
  (dolist (row rows)
    (destructuring-bind (top count spans) row
      (dolist (span spans)
        (emit :rect (/ (car span) ratio) (/ top ratio) (/ (- (cdr span) (car span)) ratio)
              (/ count ratio) color)))))

(defun gray (level) (make-color level level level 1d0))

(defun dark-controls-p (style)
  "True when the form controls of STYLE are drawn in the dark scheme."
  (color-scheme-dark-p (sref style +color-scheme+)))

(defun accent-color (style)
  "The accent-color of STYLE, or Chrome's blue for auto (light blue in the
dark scheme)."
  (let ((accent (sref style +accent-color+)))
    (cond ((color-p accent) accent)
          ((eq accent :currentcolor) (sref style +color+))
          ((dark-controls-p style) (make-color 153 200 255 1d0))
          (t (make-color 0 117 255 1d0)))))

(defun circle (x y d color)
  (when (plusp d)
    (let ((r (/ d 2)))
      (emit :rrect x y d d color (list r r r r)))))

(defun pill (x y w h color)
  "A bar with round ends."
  (when (and (plusp w) (plusp h))
    (let ((r (min (/ h 2) (/ w 2))))
      (emit :rrect x y w h color (list r r r r)))))

(defun stroke-line (x0 y0 x1 y1 pen color)
  "A line from X0, Y0 to X1, Y1, PEN px wide (drawn as small squares along it)."
  (let ((steps (max 1 (ceiling (* 3 (max (abs (- x1 x0)) (abs (- y1 y0))))))))
    (loop for i from 0 to steps
          do (emit :rect (- (+ x0 (* (- x1 x0) (/ i steps))) (/ pen 2))
                   (- (+ y0 (* (- y1 y0) (/ i steps))) (/ pen 2))
                   pen pen color))))

(defun paint-select-arrow (x y w h color &optional (writing-mode :horizontal-tb) rtl)
  "The arrow of a drop-down select whose border box is X, Y, W, H: as
Chrome draws it, a chevron 9.5px from the end of its line (its right edge,
the left one when RTL;
in a vertical WRITING-MODE its bottom edge, in sideways-lr its top edge)
that points to where the lines go (down; left in vertical-rl and
sideways-rl, right in vertical-lr and sideways-lr)."
  (if (eq writing-mode :horizontal-tb)
      ;; (Chrome's is 9px from the right edge, 8px from the left one)
      (let ((cx (if rtl (+ x 8d0) (+ x w -9d0))) (cy (+ y (/ h 2))))
        (when (> w 12)
          (stroke-line (- cx 3.5d0) (- cy 2d0) cx (+ cy 1.5d0) 1.8d0 color)
          (stroke-line cx (+ cy 1.5d0) (+ cx 3.5d0) (- cy 2d0) 1.8d0 color)))
      (let ((cx (+ x (/ w 2)))
            (cy (if (eq writing-mode :sideways-lr) (+ y 9.5d0) (+ y h -9.5d0)))
            ;; (1 when it points right)
            (k (if (member writing-mode '(:vertical-rl :sideways-rl)) -1 1)))
        (when (> h 12)
          (stroke-line (- cx (* k 2d0)) (- cy 3.5d0) (+ cx (* k 1.5d0)) cy 1.8d0 color)
          (stroke-line (+ cx (* k 1.5d0)) cy (- cx (* k 2d0)) (+ cy 3.5d0) 1.8d0 color)))))

(defun paint-date-icon (box type x y color)
  "The calendar (or for a time, the clock) at the end of the content box
of the date or time input BOX (border box at X, Y), as Chrome's
::-webkit-calendar-picker-indicator draws it."
  (let* ((cx (+ x (box-border-left box) (box-padding-left box)))
         (cy (+ y (box-border-top box) (box-padding-top box)))
         (right (+ cx (box-content-width box)))
         (middle (+ cy (/ (box-content-height box) 2)))
         (time (string= type "time"))
         (size (if time 14d0 (sref (box-style box) +font-size+)))
         (ix (- right (if time 3 2) size))
         (iy (- middle (/ size 2)))
         (k (/ size 24)))
    (when (> (box-content-width box) size)
      (flet ((rect (x0 y0 x1 y1)
               (emit :rect (+ ix (* k x0)) (+ iy (* k y0)) (* k (- x1 x0)) (* k (- y1 y0))
                     color)))
        (if time
            (let ((r (* k 10)) (inner (* k 8)))
              (emit :ring (+ ix (* k 2)) (+ iy (* k 2)) (* 2 r) (* 2 r) color
                    (list r r r r)
                    (list (+ ix (* k 4)) (+ iy (* k 4)) (* 2 inner) (* 2 inner)
                          (list inner inner inner inner)))
              (rect 11 7 12.5d0 13)
              (stroke-line (+ ix (* k 11.9d0)) (+ iy (* k 12.6d0))
                           (+ ix (* k 16.5d0)) (+ iy (* k 15.4d0)) (* k 1.45d0) color))
            (progn
              (rect 2 3 22 8)            ; the top, thick
              (rect 2 8 4 23) (rect 20 8 22 23) (rect 4 21 20 23)
              (rect 5 1 7 3) (rect 17 1 19 3)))))))

(defun paint-check-mark (x y w h color)
  "The tick of a checked checkbox in the box X, Y, W, H (drawn as small
squares along its two strokes)."
  (let* ((sx (/ w 13d0)) (sy (/ h 13d0))
         (pen (* 1.7d0 (min sx sy)))
         (points '((3.3d0 6.7d0) (5.6d0 9.0d0) (10.0d0 3.9d0))))
    (loop for (from to) on points
          while to
          do (let* ((x0 (first from)) (y0 (second from))
                    (x1 (first to)) (y1 (second to))
                    (steps (ceiling (* 3 (max (abs (- x1 x0)) (abs (- y1 y0)))))))
               (loop for i from 0 to steps
                     do (let ((px (+ x0 (* (- x1 x0) (/ i steps))))
                              (py (+ y0 (* (- y1 y0) (/ i steps)))))
                          (emit :rect (- (+ x (* px sx)) (/ pen 2))
                                (- (+ y (* py sy)) (/ pen 2))
                                pen pen color)))))))

(defun control-number-text (text)
  "The number written in TEXT (digits, a point, a sign and an exponent),
as a double-float, or NIL."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) text))
         (n (length s)) (i 0) (sign 1d0) (int 0) (frac 0) (scale 1) (digits 0) (exp 0))
    (when (and (< i n) (member (char s i) '(#\- #\+)))
      (when (char= (char s i) #\-) (setf sign -1d0))
      (incf i))
    (loop while (and (< i n) (digit-char-p (char s i)))
          do (setf int (+ (* int 10) (digit-char-p (char s i))))
             (incf i) (incf digits))
    (when (and (< i n) (char= (char s i) #\.))
      (incf i)
      (loop while (and (< i n) (digit-char-p (char s i)) (< scale 1000000000))
            do (setf frac (+ (* frac 10) (digit-char-p (char s i))) scale (* scale 10))
               (incf i) (incf digits))
      (loop while (and (< i n) (digit-char-p (char s i))) do (incf i)))
    (when (and (< i n) (member (char s i) '(#\e #\E)))
      (incf i)
      (let ((esign 1) (e 0) (start i))
        (when (and (< i n) (member (char s i) '(#\- #\+)))
          (when (char= (char s i) #\-) (setf esign -1))
          (incf i)
          (setf start i))
        (loop while (and (< i n) (digit-char-p (char s i)))
              do (setf e (min 300 (+ (* e 10) (digit-char-p (char s i))))) (incf i))
        (if (> i start) (setf exp (* esign e)) (setf digits 0))))
    (when (and (plusp digits) (= i n))
      (* sign (+ (coerce int 'double-float) (/ (coerce frac 'double-float) scale))
         (expt 10d0 exp)))))

(defun attribute-number (element name default)
  "The attribute NAME of ELEMENT as a number, else DEFAULT."
  (let ((text (clairn/dom:get-attribute element name)))
    (or (and text (control-number-text text)) default)))

(defun hex-color (text)
  "The color of TEXT written #rrggbb, or NIL."
  (when (and text (= (length text) 7) (char= (char text 0) #\#)
             (every (lambda (c) (digit-char-p c 16)) (subseq text 1)))
    (make-color (parse-integer text :start 1 :end 3 :radix 16)
                (parse-integer text :start 3 :end 5 :radix 16)
                (parse-integer text :start 5 :end 7 :radix 16)
                1d0)))

(defun meter-color (element)
  "The color of the value of the meter ELEMENT: green in the optimum
region, yellow in the suboptimal one, red beyond (HTML, 4.10.14)."
  (let* ((min (attribute-number element "min" 0d0))
         (max (max min (attribute-number element "max" 1d0)))
         (value (min max (max min (attribute-number element "value" 0d0))))
         (low (min max (max min (attribute-number element "low" min))))
         (high (min max (max low (attribute-number element "high" max))))
         (optimum (min max (max min (attribute-number element "optimum" (/ (+ min max) 2))))))
    (flet ((region (v) (cond ((< v low) 0) ((> v high) 2) (t 1))))
      (case (abs (- (region value) (region optimum)))
        (0 (make-color 16 124 16 1d0))         ; #107c10
        (1 (make-color 255 185 0 1d0))         ; #ffb900
        (t (make-color 216 59 1 1d0))))))      ; #d83b01

(defun paint-range (element style x y w h disabled)
  (let* ((min (attribute-number element "min" 0d0))
         (max (max min (attribute-number element "max" 100d0)))
         (value (let ((v (control-value-string element)))
                  (or (and v (control-number-text v)) (+ min (/ (- max min) 2)))))
         (fraction (if (> max min) (/ (- (min max (max min value)) min) (- max min)) 0d0))
         (accent (if disabled (gray 203) (accent-color style))))
    (if (clairn/css/container::vertical-writing-mode-p (sref style +writing-mode+))
        ;; (as Chrome: vertical, the minimum at the top)
        (let* ((thumb (min 16d0 w))
               (track (min 8d0 w))
               (tx (+ x (/ (- w track) 2)))
               (cy (+ y (/ thumb 2) (* (- h thumb) fraction))))
          (pill tx y track h (gray 178))
          (pill (+ tx 1) (+ y 1) (- track 2) (- h 2) (gray 239))
          (pill tx y track (- cy y) accent)
          (circle (+ x (/ (- w thumb) 2)) (- cy (/ thumb 2)) thumb accent))
        (let* ((thumb (min 16d0 h))
               (track (min 8d0 h))
               (ty (+ y (/ (- h track) 2)))
               (cx (+ x (/ thumb 2) (* (- w thumb) fraction))))
          (pill x ty w track (gray 178))
          (pill (+ x 1) (+ ty 1) (- w 2) (- track 2) (gray 239))
          (pill x ty (- cx x) track accent)
          (circle (- cx (/ thumb 2)) (+ y (/ (- h thumb) 2)) thumb accent)))))

(defun paint-bar (element style x y w h)
  "The bar of a progress or meter ELEMENT."
  (let* ((bar (/ h 2))
         (by (+ y (/ (- h bar) 2)))
         (meter (html-named element "meter")))
    (pill x by w bar (gray (if meter 203 178)))
    (pill (+ x 1) (+ by 1) (- w 2) (- bar 2) (gray 239))
    (cond
      (meter
       (let* ((min (attribute-number element "min" 0d0))
              (max (max min (attribute-number element "max" 1d0)))
              (value (min max (max min (attribute-number element "value" 0d0))))
              (fraction (if (> max min) (/ (- value min) (- max min)) 0d0)))
         (pill (+ x 1) (+ by 1) (* (- w 2) fraction) (- bar 2) (meter-color element))))
      ((clairn/dom:has-attribute element "value")
       (let* ((max (attribute-number element "max" 1d0))
              (max (if (plusp max) max 1d0))
              (value (min max (max 0d0 (attribute-number element "value" 0d0)))))
         (pill x by (* w (/ value max)) bar (accent-color style))))
      (t
       ;; indeterminate: a fifth of the bar that goes to and fro (Chrome's
       ;; LayoutThemeDefault::IndeterminateProgressValueRectFor)
       (setf *painted-indeterminate-progress* t)
       (let ((at (if *progress-phase* (* 0.8d0 w *progress-phase*) (* w 0.3d0))))
         (pill (+ x at) by (* w 0.2d0) bar (accent-color style)))))))

(defun paint-control (box x y)
  "What the browser draws for the form control BOX (border box at X, Y):
checkboxes and radio buttons, the track and thumb of a range, the swatch
of a color input, the bars of progress and meter."
  (let ((element (control-element box))
         (style (box-style box))
         (w (box-width box)) (h (box-height box)))
    (when (and element style (visible-p style) (native-appearance-p style))
      (cond
        ((html-named element "input")
         (let* ((type (control-input-type element))
                (disabled (clairn/dom:has-attribute element "disabled"))
                (dark (dark-controls-p style))
                ;; the colors of Chrome's light and dark controls
                (face (if dark (gray 59) (if disabled (gray 248) (gray 255))))
                (edge (cond ((and dark disabled) (gray 98)) (dark (gray 133))
                            (disabled (gray 209)) (t (gray 118))))
                (checked-face (if disabled
                                  (if dark (gray 117) (gray 209))
                                  (accent-color style))))
           (cond
             ((string= type "checkbox")
              (cond ((control-checked-p element)
                     (emit :rrect x y w h checked-face (list 2d0 2d0 2d0 2d0))
                     (paint-check-mark x y w h face))
                    (t
                     (emit :rrect x y w h edge (list 2d0 2d0 2d0 2d0))
                     (emit :rrect (+ x 1) (+ y 1) (- w 2) (- h 2) face
                           (list 1d0 1d0 1d0 1d0)))))
             ((string= type "radio")
              (let ((d (min w h)))
                (if (control-checked-p element)
                    (progn
                      (circle x y d checked-face)
                      (circle (+ x 1.3d0) (+ y 1.3d0) (- d 2.6d0) (if dark face (gray 255)))
                      (circle (+ x 2.8d0) (+ y 2.8d0) (- d 5.6d0) checked-face))
                    (progn
                      (circle x y d edge)
                      (circle (+ x 1) (+ y 1) (- d 2) face)))))
             ((string= type "range")
              (paint-range element style x y w h disabled))
             ((member type '("date" "time" "datetime-local" "month" "week") :test #'string=)
              ;; (Chrome hides the picker icon of a disabled input)
              (unless disabled
                (paint-date-icon box type x y (sref style +color+))))
             ((string= type "color")
              ;; a swatch in the button, 4px and 2px inside its padding
              (let ((sx (+ x (box-border-left box) (box-padding-left box) 2))
                    (sy (+ y (box-border-top box) (box-padding-top box) 4))
                    (sw (- (box-content-width box) 4))
                    (sh (- (box-content-height box) 8))
                    (color (or (hex-color (ascii-downcase
                                           (or (control-value-string element) "")))
                               (make-color 0 0 0 1d0))))
                (when (and (> sw 2) (> sh 2))
                  (emit :rect sx sy sw sh (gray 119))
                  (emit :rect (+ sx 1) (+ sy 1) (- sw 2) (- sh 2) color)))))))
        ((html-named element "progress" "meter")
         (paint-bar element style x y w h))
        ((and (html-named element "select") (not (listbox-rows element)))
         (paint-select-arrow x y w h (sref style +color+) (sref style +writing-mode+)
                             (eq (sref style +direction+) :rtl)))))))

(defun paint-listbox-option (box x y)
  "A selected option of a list box is drawn on gray (Chrome's selection
when the list box does not have the focus)."
  (let ((option (control-element box)))
    (when (and option (html-named option "option") (option-chosen-p option)
               (visible-p (box-style box))
               (let ((select (do ((p (clairn/dom:node-parent option) (clairn/dom:node-parent p)))
                                 ((not (clairn/dom:element-p p)) nil)
                               (when (html-named p "select") (return p)))))
                 (and select (listbox-rows select))))
      (emit :rect x y (box-width box) (box-height box) (gray 206)))))

(defun paint-fieldset-border (box style x top w h)
  "The border of a fieldset with a rendered legend, from TOP (the middle
of the legend) down H px: the top border stops around the legend."
  (let ((border (first (getf (box-plist box) :legend))))
    (let ((legend (find-if (lambda (c) (getf (box-plist c) :rendered-legend))
                            (box-children box)))
           (colors (border-colors style))
           (styles (list (sref style +border-top-style+) (sref style +border-right-style+)
                         (sref style +border-bottom-style+) (sref style +border-left-style+))))
      (emit :border x top w h
            (list 0d0 (box-border-right box) (box-border-bottom box) (box-border-left box))
            colors styles)
      (when (plusp border)
        (let ((gap-start (if legend (+ x (box-x legend)) x))
              (gap-end (if legend (+ x (box-x legend) (box-width legend)) x)))
          (when (> gap-start x)
            (emit :border x top (- gap-start x) border (list border 0d0 0d0 0d0)
                  colors styles))
          (when (< gap-end (+ x w))
            (emit :border gap-end top (- (+ x w) gap-end) border (list border 0d0 0d0 0d0)
                  colors styles)))))))

(defun hidden-empty-cell-p (box)
  "True for a table cell without content whose empty-cells is hide."
  (and (eq (box-kind box) :table-cell)
       (null (box-children box))
       (eq (sref (box-style box) +empty-cells+) :hide)
       (not (getf (box-plist box) :collapsed-border))))

(defun paint-row-backgrounds (cell x y)
  "The backgrounds of the row group and the row of CELL (border box at
X, Y) are painted behind each cell."
  (let* ((row (box-parent cell))
         (group (and row (box-parent row))))
    (dolist (box (list group row))
      (when (and box (box-node box)
                 (member (box-kind box) '(:table-row-group :table-row)))
        (let ((style (box-style box)))
          (when (and style (visible-p style))
            (paint-background style x y (box-width cell) (box-height cell))))))))

(defun paint-collapsed-borders (box x y)
  "The borders of a table in the collapsing border model (the border box
of the table BOX is at X, Y)."
  (dolist (segment (getf (box-plist box) :collapsed-borders))
    (destructuring-bind (sx sy w h color style side) segment
      (emit :border (+ x sx) (+ y sy) w h
            (if (eq side :top) (list h 0d0 0d0 0d0) (list 0d0 0d0 0d0 w))
            (list color color color color)
            (list style style style style)))))

(defvar *propagated* nil "The box whose background was painted on the canvas.")

(defun root-or-body-background-propagated-p (box)
  (eq box *propagated*))

;;; ---- text

(defun decoration-lines (box)
  "The text decorations that apply to the text BOX: a list of
(line color style), from the box's inline ancestors and block containers."
  (let ((result '()))
    (do ((b (box-parent box) (box-parent b)))
        ((null b))
      (let ((style (box-style b)))
        (when (and style (box-node b) (not (eq (box-kind b) :viewport)))
          (let ((lines (sref style +text-decoration-line+)))
            (when (consp lines)
              (dolist (line lines)
                (push (list line (used-color style +text-decoration-color+)
                            (sref style +text-decoration-style+))
                      result)))))
        ;; decorations do not cross out-of-flow or atomic inline boundaries
        (when (or (member (box-kind b) '(:inline-block :inline-table :inline-flex :inline-grid))
                  (and style (or (not (eq (sref style +float+) :none))
                                 (member (sref style +position+) '(:absolute :fixed)))))
          (return))))
    result))

(defun paint-rtl-text (box frag x y font color baseline)
  "Draw the right-to-left text of FRAG from its right edge: its letters are
shaped right to left by the font; the spaces and punctuation between them
are reversed and mirrored here."
  (let ((text (box-text box))
        (right (+ x (frag-width frag)))
        (letter-spacing (let ((v (sref (box-style box) +letter-spacing+))) (if (realp v) (float v 0d0) 0d0))))
    (dolist (run (clairn/bidi:rtl-runs text (frag-start frag) (frag-end frag)))
      (destructuring-bind (start end strong) run
        (let ((w (+ (clairn/platform:text-width font text start end)
                    (* letter-spacing (- end start)))))
          (decf right w)
          (if strong
              (emit :text right y w (frag-height frag) text start end font color baseline)
              (let ((reversed (clairn/bidi:reversed-run text start end)))
                (emit :text right y w (frag-height frag)
                      reversed 0 (length reversed) font color baseline))))))))

;;; ---- vertical text

(defparameter *sideways-chars* "「」『』（）〈〉《》【】〔〕［］｛｝〖〗〘〙ー～〜…‥－―＿｜"
  "The characters drawn sideways in a vertical line though they are wide
(Vertical_Orientation Tr), unless the font has vertical forms of them.")

(defparameter *raised-chars* "、。，．"
  "The characters whose vertical forms are in the upper right of their em
(moved there when the font has no vertical forms of them).")

(defparameter *vertical-features* '(("vert" . 1) ("vrt2" . 1))
  "The OpenType features of the glyphs of a vertical line.")

(defparameter *width-variants* '("hwid" "twid" "qwid")
  "The OpenType features of narrower glyphs (half, third and quarter
width) that text-combine-upright tries, in this order.")

(defvar *vertical-forms* (make-hash-table :test 'equal)
  "(font . char) -> whether the font has a vertical form of the char.")

(defun vertical-font (font)
  "FONT with the vertical forms of its glyphs (as a vertical line is shaped)."
  (clairn/platform:font-with-features font *vertical-features*))

(defun vertical-form-p (font char)
  "True when FONT has a vertical form of CHAR (by vert or vrt2)."
  (let ((key (cons font char)))
    (multiple-value-bind (value found) (gethash key *vertical-forms*)
      (if found
          value
          (progn
            (when (> (hash-table-count *vertical-forms*) 4000) (clrhash *vertical-forms*))
            (setf (gethash key *vertical-forms*)
                  (clairn/platform:glyphs-differ-p font (vertical-font font) (string char))))))))

(defun upright-char-p (char orientation &optional font)
  "True when CHAR is drawn upright in a vertical line of text-orientation
ORIENTATION.  With FONT, the characters that are otherwise turned are
upright when FONT has vertical forms of them."
  (case orientation
    (:upright t)
    (:sideways nil)
    (t (let ((code (char-code char)))
         (if (find char *sideways-chars*)
             (and font (vertical-form-p font char))
             (or (clairn/layout/inline::cjk-char-p code)
                 (<= #x1100 code #x11FF)       ; hangul jamo
                 (<= #x2460 code #x24FF)       ; enclosed alphanumerics
                 (<= #x2600 code #x27BF)       ; symbols, dingbats
                 (<= #x2E80 code #x2EFF)))))))

(defun paint-combined-text (text start end x top w h font color)
  "Draw TEXT[START,END) set across the column X, TOP (W wide, H long) in
1em (text-combine-upright): as Chrome, when it is wider, with the first
narrower forms of the font that fit, else narrowed."
  (let* ((s (string-trim " " (subseq text start end)))
         (size (clairn/platform:font-size font))
         (gw (clairn/platform:text-width font s)))
    (when (> gw size)
      (dolist (feature *width-variants*)
        (let* ((narrow (clairn/platform:font-with-features font (list (cons feature 1))))
               (nw (clairn/platform:text-width narrow s)))
          (when (<= nw size)
            (setf font narrow gw nw)
            (return)))))
    (let* ((scale (if (> gw size) (/ size gw) 1d0))
           (left (+ x (/ (- w (* gw scale)) 2)))
           (base (+ top (/ h 2) (* 0.38d0 size))))
      (if (< scale 1d0)
          (progn
            (emit :transform left (- base size) gw (* 2 size) scale 0d0 0d0 1d0 left base)
            (emit :text left (- base (* 0.88d0 size)) gw size s 0 (length s) font color base)
            (emit :untransform))
          (emit :text left (- base (* 0.88d0 size)) gw size s 0 (length s) font color base)))))

(defun paint-vertical-text (box frag x y font color baseline-x)
  "Draw the text of FRAG in a vertical line: the column X, Y, its width
and height those of FRAG, with the baseline at BASELINE-X (the ascent to
its right).  Wide characters stand upright, centered in the column, in
their vertical forms (vert); the others are turned clockwise.  In
sideways-rl every character is turned clockwise; in sideways-lr every
character is turned counterclockwise, the line going up from the bottom of
the column, the ascent to the left of the baseline."
  (let* ((text (or (frag-text frag) (box-text box)))
         (start (if (frag-text frag) 0 (frag-start frag)))
         (end (if (frag-text frag) (length text) (frag-end frag)))
         (style (box-style box))
         (mode (sref style +writing-mode+))
         (up (eq mode :sideways-lr))
         (orientation (if (member mode '(:sideways-rl :sideways-lr))
                          :sideways
                          (sref style +text-orientation+)))
         (letter-spacing (let ((v (sref style +letter-spacing+)))
                           (if (realp v) (float v 0d0) 0d0)))
         (w (frag-width frag))
         (size (clairn/platform:font-size font))
         (vertical-font nil)
         (top y)
         (i start))
    (when (and (or (eq (sref style +text-combine-upright+) :all)
                   (eq (frag-trim frag) :combine))
               (< start end))
      (paint-combined-text text start end x top w (frag-height frag) font color)
      (return-from paint-vertical-text))
    (loop while (< i end)
          do (let* ((upright (upright-char-p (char text i) orientation font))
                    (j (if upright
                           (1+ i)
                           (or (position-if (lambda (c) (upright-char-p c orientation font))
                                            text :start i :end end)
                               end)))
                    (glyph (clairn/platform:text-width font text i j))
                    ;; text-orientation: upright advances each character
                    ;; 1em (as the layout)
                    (length (+ (if (eq orientation :upright) (* size (- j i)) glyph)
                               (* letter-spacing (- j i))))
                    ;; an opening bracket set half-width (text-spacing-trim):
                    ;; its glyph in the second half of its em
                    (shift (if (eq (frag-trim frag) :open) (- (frag-height frag) length) 0d0)))
               (if upright
                   (let ((c (char text i))
                         (left (+ x (/ (- w glyph) 2)))
                         ;; the em box centered in the advance
                         (base (+ top shift (/ length 2) (* 0.38d0 size))))
                     (when (and (find c *raised-chars*) (not (vertical-form-p font c)))
                       (setf left (+ left (* 0.6d0 size)) base (- base (* 0.6d0 size))))
                     (emit :text left (- base (* 0.88d0 size)) glyph size
                           text i j (or vertical-font (setf vertical-font (vertical-font font)))
                           color base))
                   (let ((top (+ top shift)))
                     (if up
                         ;; drawn on a line from the right edge at the
                         ;; bottom of the part (its length up from the
                         ;; bottom of the column) to the right, turned
                         ;; counterclockwise around that point: what is
                         ;; above it goes to the left
                         (let ((right (+ x w))
                               (bottom (- (+ y (frag-height frag)) (- top y))))
                           (emit :transform right (- bottom w) length w 0d0 -1d0 1d0 0d0
                                 right bottom)
                           (emit :text right (- bottom w) length w text i j font color
                                 (- bottom (- right baseline-x)))
                           (emit :untransform))
                         (progn
                           ;; drawn on a line from (X, TOP) to the right,
                           ;; turned around that point: what is above it
                           ;; goes to the right
                           (emit :transform x (- top w) length w 0d0 1d0 -1d0 0d0 x top)
                           (emit :text x (- top w) length w text i j font color
                                 (- top (- baseline-x x)))
                           (emit :untransform)))))
               (incf top length)
               (setf i j)))))

(defun cjk-language-p (box)
  "True when the language of the element of BOX (or of its nearest
ancestor that has one) is Japanese, Korean or Chinese."
  (let ((node (do ((b box (box-parent b)))
                  ((null b) nil)
                (when (and (box-node b) (clairn/dom:element-p (box-node b)))
                  (return (box-node b))))))
    (do ((e node (clairn/dom:node-parent e)))
        ((not (clairn/dom:element-p e)) nil)
      (let ((lang (or (clairn/dom:get-attribute e "lang")
                      (clairn/dom:get-attribute e "xml:lang"))))
        (when lang
          (let ((l (ascii-downcase lang)))
            (return (and (>= (length l) 2)
                         (member (subseq l 0 2) '("ja" "ko" "zh") :test #'string=)
                         (or (= (length l) 2) (char= (char l 2) #\-))
                         t))))))))

(defun paint-vertical-decorations (box frag x y font color)
  "The text decorations of FRAG in a vertical line (the column at X, Y):
as Chrome, the underline is on the right of the text in Japanese, Korean
and Chinese and on its left otherwise (on the line-under side in
sideways-rl and sideways-lr: the left, the right), the overline on the
other side, and the line-through in the middle."
  (let ((decorations (decoration-lines box))
        (mode (sref (box-style box) +writing-mode+)))
    (when decorations
      (let* ((size (clairn/platform:font-size font))
             (thickness (max 1d0 (fround (/ size 16d0))))
             (center (+ x (/ (frag-width frag) 2)))
             (right (+ center (* 0.55d0 size)))
             (left (- center (* 0.55d0 size) thickness))
             (cjk (case mode
                    (:sideways-rl nil)
                    (:sideways-lr t)
                    (t (cjk-language-p box)))))
        (dolist (decoration decorations)
          (destructuring-bind (line decoration-color line-style) decoration
            (declare (ignore line-style))
            (let ((lx (ecase line
                        (:underline (if cjk right left))
                        (:overline (if cjk left right))
                        (:line-through (- center (/ thickness 2))))))
              (emit :rect (ffloor lx) y thickness (frag-height frag)
                    (if (color-p decoration-color) decoration-color color)))))))))

(defun paint-text-fragment (frag ox oy)
  (let* ((box (frag-box frag))
         (style (box-style box)))
    (when (and (visible-p style)
               (or (frag-text frag) (> (frag-end frag) (frag-start frag)))
               (clairn/css/container::vertical-writing-mode-p (sref style +writing-mode+)))
      (paint-vertical-text box frag (+ ox (frag-x frag)) (+ oy (frag-y frag)) (frag-font frag)
                           (sref style +color+) (+ ox (frag-baseline frag)))
      (paint-vertical-decorations box frag (+ ox (frag-x frag)) (+ oy (frag-y frag))
                                  (frag-font frag) (sref style +color+))
      (return-from paint-text-fragment))
    (when (and (visible-p style)
               (or (frag-text frag) (> (frag-end frag) (frag-start frag))))
      (let ((font (frag-font frag))
             (x (+ ox (frag-x frag)))
             (y (+ oy (frag-y frag)))
             (baseline (+ oy (frag-baseline frag)))
             (color (sref style +color+)))
        (if (frag-text frag)
            ;; (an ellipsis: its own string)
            (emit :text x y (frag-width frag) (frag-height frag)
                  (frag-text frag) 0 (length (frag-text frag)) font color baseline)
            (if (eq (frag-trim frag) :open)
                ;; an opening bracket set half-width: the glyph (in the
                ;; right half of its em) is drawn half its width to the left
                (let ((w (clairn/platform:char-width font (char (box-text box)
                                                                (frag-start frag)))))
                  (emit :text (- x (- w (frag-width frag))) y w (frag-height frag)
                        (box-text box) (frag-start frag) (frag-end frag) font color baseline))
                (if (oddp (frag-level frag))
                    (paint-rtl-text box frag x y font color baseline)
                    (let ((spacing (sref style +letter-spacing+)))
                      (if (and (realp spacing) (/= spacing 0))
                          (emit :text x y (frag-width frag) (frag-height frag)
                                (box-text box) (frag-start frag) (frag-end frag) font color
                                baseline (float spacing 0d0))
                          (emit :text x y (frag-width frag) (frag-height frag)
                                (box-text box) (frag-start frag) (frag-end frag) font color
                                baseline))))))
        (dolist (decoration (decoration-lines box))
          (destructuring-bind (line decoration-color line-style) decoration
            (declare (ignorable line-style))
            (let ((thickness (max 1d0 (fround (/ (clairn/platform:font-size font) 16d0))))
                   (ly (ecase line
                         (:underline (+ baseline (max 1d0 (clairn/platform:font-underline-offset
                                                           font))))
                         (:overline (- baseline (clairn/platform:font-ascent font)))
                         (:line-through (- baseline
                                           (* 0.55d0 (clairn/platform:font-x-height font)))))))
              (emit :rect x (ffloor ly) (frag-width frag) thickness
                    (if (color-p decoration-color) decoration-color color)))))))))

(defun symbol-marker-metrics (font)
  "The bullet of a disc, circle or square marker in FONT, as Chrome:
(values SIZE TOP OFFSET), where SIZE is its width and height, TOP its top
below the top of the ascent and OFFSET the room of an outside marker
(all whole pixels)."
  (let* ((ascent (round (clairn/platform:font-ascent font)))
         (offset (floor (* ascent 2) 3)))
    (values (floor (+ offset 1) 2) (floor (* 3 (- ascent offset)) 2) offset)))

(defun paint-symbol (box x baseline)
  "Draw the disc, circle or square of the marker BOX with its left at X."
  (let ((font (box-font box)))
    (multiple-value-bind (size top) (symbol-marker-metrics font)
      (paint-symbol-at box (fround x)
                       (+ (- (fround baseline) (round (clairn/platform:font-ascent font))) top)
                       (coerce size 'double-float)))))

(defun paint-symbol-at (box x y d)
  "Draw the disc, circle or square of the marker BOX, D px wide, at X, Y."
  (let ((color (sref (box-style box) +color+))
        (type (sref (box-style (box-parent box)) +list-style-type+)))
    (when (plusp d)
      (case type
        (:square (emit :rect x y d d color))
        (:circle
         ;; a stroke 1px wide on the edge of the square
         (let ((r (+ (/ d 2) 0.5d0)) (inner (max 0d0 (- (/ d 2) 0.5d0))))
           (emit :ring (- x 0.5d0) (- y 0.5d0) (+ d 1) (+ d 1) color (list r r r r)
                 (list (+ x 0.5d0) (+ y 0.5d0) (* 2 inner) (* 2 inner)
                       (list inner inner inner inner)))))
        (t (let ((r (/ d 2))) (emit :rrect x y d d color (list r r r r))))))))

(defun paint-inside-symbol-marker (frag ox oy)
  "An inside disc, circle or square marker: its bullet is at the start of
its fragment (the margin of -1px before the box of the bullet, whose
bullet is 1px in it)."
  (let ((box (frag-box frag)))
    (when (visible-p (box-style box))
      (let ((x (+ ox (frag-x frag))))
        (when (eq (sref (box-style box) +direction+) :rtl)
          (setf x (- (+ x (frag-width frag)) (symbol-marker-metrics (frag-font frag)))))
        (paint-symbol box x (+ oy (frag-baseline frag)))))))

(defun paint-marker (box x y)
  (let ((style (box-style box)))
    (when (and (box-font box) (getf (box-plist box) :symbol) (visible-p style))
      ;; Chrome: the box of the bullet (2px wider than it, the bullet 1px
      ;; in it) begins OFFSET + 8px before the content box
      (multiple-value-bind (size top offset) (symbol-marker-metrics (box-font box))
        (declare (ignore top))
        (when (clairn/css/container::vertical-writing-mode-p (sref style +writing-mode+))
          ;; in a vertical line (turned, VERTICAL.LISP): across the middle
          ;; of the column, as far before the content box along the line
          ;; as on a horizontal line (below it in sideways-lr, where the
          ;; line goes up)
          (let ((d (coerce size 'double-float)))
            (paint-symbol-at box (fround (+ x (/ (- (box-width box) d) 2)))
                             (fround (if (eq (sref style +writing-mode+) :sideways-lr)
                                         (- (+ y offset 5) d)
                                         (- (+ y (box-height box)) offset 7)))
                             d))
          (return-from paint-marker))
        (paint-symbol box
                      (if (eq (sref style +direction+) :rtl)
                          (- (+ x offset 7) size)
                          (- (+ x (box-width box)) offset 7))
                      (+ y (or (box-baseline box) 0d0))))
      (return-from paint-marker))
    (when (and (box-font box) (box-text box) (visible-p style))
      (let ((text (if (eq (sref style +direction+) :rtl)
                      ;; ("1. " is drawn " .1")
                      (clairn/bidi:visual-string (box-text box) 1)
                      (box-text box))))
        (if (clairn/css/container::vertical-writing-mode-p (sref style +writing-mode+))
            ;; in a vertical line (turned, VERTICAL.LISP): drawn on a
            ;; horizontal line turned clockwise around its left end at the
            ;; top of the box (counterclockwise around the bottom right in
            ;; sideways-lr), its ascent on the line-over side
            (let* ((w (box-width box)) (h (box-height box))
                   (ascent (clairn/platform:font-ascent (box-font box)))
                   (up (eq (sref style +writing-mode+) :sideways-lr))
                   (px (if up (+ x w) x))
                   (py (if up (+ y h) y)))
              (if up
                  (emit :transform px (- py w) h w 0d0 -1d0 1d0 0d0 px py)
                  (emit :transform px (- py w) h w 0d0 1d0 -1d0 0d0 px py))
              (emit :text px (- py w) h w text 0 (length text) (box-font box)
                    (sref style +color+) (+ (- py w) ascent))
              (emit :untransform))
            (emit :text x y (box-width box) (box-height box)
                  text 0 (length text) (box-font box) (sref style +color+)
                  (+ y (or (box-baseline box) 0d0))))))))

;;; ---- replaced content

(defun paint-replaced (box x y)
  (let ((style (box-style box))
         (cx (+ x (box-border-left box) (box-padding-left box)))
         (cy (+ y (box-border-top box) (box-padding-top box)))
         (cw (box-content-width box))
         (ch (box-content-height box))
         (image (box-image box)))
    (when (and (null (box-pseudo box)) (clairn/native-element:native-element-p (box-node box)))
      ;; a native element: the items of its object, in its content box
      (when (visible-p style)
        (clairn/native-element:paint-native-element
         (box-node box) cx cy cw ch (lambda (item) (vector-push-extend item *items*))))
      (return-from paint-replaced nil))
    ;; (what a canvas, a video or a frame shows changes by itself: not kept)
    (when (and (clairn/dom:element-p (box-node box))
               (member (clairn/dom:element-local-name (box-node box))
                       '("canvas" "video" "iframe" "object" "embed") :test #'string=))
      (setf *uncacheable* t))
    (when (and (null image) *svg-image* (> cw 0) (> ch 0)
               (clairn/dom:element-p (box-node box)) (null (box-pseudo box))
               (eq (clairn/dom:element-namespace (box-node box)) :svg))
      ;; inline SVG is rasterized at the size of the box
      (setf image (funcall *svg-image* (box-node box) style cw ch)))
    (when (and (null image) *canvas-image*
               (clairn/dom:element-p (box-node box)) (null (box-pseudo box))
               (eq (clairn/dom:element-namespace (box-node box)) :html)
               (string= (clairn/dom:element-local-name (box-node box)) "canvas"))
      (setf image (funcall *canvas-image* (box-node box))))
    (when (and *video-image* (clairn/dom:element-p (box-node box)) (null (box-pseudo box))
               (html-named (box-node box) "video"))
      ;; the frame at the current position, in place of the poster
      (let ((frame (funcall *video-image* (box-node box))))
        (when frame (setf image frame))))
    (when (and (visible-p style) (null image) (> cw 0) (> ch 0)
               (html-named (control-element box) "video"))
      (cond ((media-loaded-p (box-node box))
             ;; a video whose frames are not decoded (and that has no
             ;; poster): black, where the frames would be
             (emit :rect cx cy cw ch +black+))
            ;; (as Chrome: no media, its controls show on dark gray; without
            ;; them, nothing shows)
            ((clairn/dom:get-attribute (box-node box) "controls")
             (emit :rect cx cy cw ch (gray 48)))))
    (when (visible-p style)
      (cond
        ((and (null image) *frame-items* (> cw 0) (> ch 0)
              (clairn/dom:element-p (box-node box)) (null (box-pseudo box))
              (string= (clairn/dom:element-local-name (box-node box)) "iframe")
              (multiple-value-bind (items sx sy) (funcall *frame-items* (box-node box))
                (when items
                  ;; the document of the frame, in the content box, scrolled
                  ;; as far as it is
                  (emit :clip cx cy cw ch)
                  (emit :origin cx cy (or sx 0d0) (or sy 0d0))
                  (loop for item across items do (vector-push-extend item *items*))
                  (emit :unorigin)
                  (emit :unclip)
                  t))))
        (image
         (let* ((density (getf (box-plist box) :image-density 1d0))
                (iw (/ (coerce (clairn/platform:image-width image) 'double-float) density))
                (ih (/ (coerce (clairn/platform:image-height image) 'double-float) density))
                (fit (sref style +object-fit+)))
           (if (or (eq fit :fill) (zerop iw) (zerop ih))
               (emit :image cx cy cw ch (sharp-image image cw ch))
               (let* ((scale (ecase fit
                               (:contain (min (/ cw iw) (/ ch ih)))
                               (:cover (max (/ cw iw) (/ ch ih)))
                               (:none 1d0)
                               (:scale-down (min 1d0 (/ cw iw) (/ ch ih)))))
                      (dw (* iw scale)) (dh (* ih scale))
                      (position (sref style +object-position+))
                      (dx (+ cx (resolve-lp (car position) (- cw dw) 0d0)))
                      (dy (+ cy (resolve-lp (cdr position) (- ch dh) 0d0))))
                 (emit :clip cx cy cw ch)
                 (emit :image dx dy dw dh (sharp-image image dw dh))
                 (emit :unclip)))))
        (t
         ;; no image: the alt text
         (let* ((node (box-node box))
                (alt (and (clairn/dom:element-p node) (null (box-pseudo box))
                          ;; (a lazy image that is not fetched yet: nothing)
                          (not (getf (clairn/dom:node-plist node) :lazy-deferred))
                          (clairn/dom:get-attribute node "alt"))))
           (when (and alt (plusp (length alt)) (> cw 4) (> ch 4))
             (let ((font (style-font style)))
               (emit :clip cx cy cw ch)
               (emit :text cx cy cw ch alt 0 (length alt) font (sref style +color+)
                     (+ cy (clairn/platform:font-ascent font)))
               (emit :unclip))))))
      (let ((cues (and (> cw 0) (> ch 0) (clairn/dom:element-p (box-node box))
                       (null (box-pseudo box)) (html-named (box-node box) "video")
                       (getf (clairn/dom:node-plist (box-node box)) :cues))))
        (when cues
          (emit :clip cx cy cw ch)
          (paint-video-cues cues cx cy cw ch)
          (emit :unclip)))
      (let ((element (control-element box)))
        (when (and (html-named element "video" "audio")
                   (clairn/dom:get-attribute element "controls")
                   (> cw 0) (> ch 0))
          (emit :clip cx cy cw ch)
          (paint-media-controls element (html-named element "audio") cx cy cw ch)
          (emit :unclip))))))

;;; ---- the cues of the text tracks over a video
;;;
;;; As WebVTT's rendering rules with Chrome's defaults: the text in a
;;; sans-serif of 5% of the video's smaller side, white on black at 80%
;;; under each line (b bold, i italic, u underlined, a ruby's annotation
;;; above its base at half the size, and the colors and fonts of the ::cue
;;; rules, as the prelude's cueRuns gives them); a cue with line auto above
;;; the bottom (the later ones above the earlier), with a line number that
;;; many lines from the top (from the bottom when negative), with a
;;; percentage there as its line alignment says; and moved back inside the
;;; video when it would leave it.  The cues of a region are in its box (its
;;; width, its lines high, its anchor at the viewport anchor), at its
;;; bottom, the earlier ones above.  A vertical cue is in columns, from the
;;; right growing left or from the left growing right, its wide characters
;;; upright and the others turned clockwise; with line auto at the end of
;;; its lines (the left side growing left: as Chrome).

(defun cue-font (size bold italic)
  (clairn/platform:open-font '(:sans-serif) size (if bold 700 400) italic))

(defun cue-color (rgba default)
  (if rgba
      (destructuring-bind (r g b a) rgba (make-color r g b a))
      default))

(defun cue-items (runs size)
  "The words of RUNS at SIZE px, between them :space and a piece for its
style, and :newline at the line breaks.  A word is a list of pieces, each
(TEXT FONT COLOR BACKGROUND UNDERLINE RUBY-TEXT)."
  (let ((items '()) (word '()))
    (flet ((end-word ()
             (when word (push (reverse word) items) (setf word '()))))
      (dolist (run runs)
        (destructuring-bind (text color back bold italic underline ruby) run
          (let ((font (cue-font size bold italic))
                (color (cue-color color (make-color 255 255 255 1d0)))
                (back (cue-color back nil)))
            (if (plusp (length ruby))
                (push (list text font color back underline ruby) word)
                (let ((start 0) (n (length text)))
                  (loop for i from 0 to n
                        for c = (and (< i n) (char text i))
                        when (or (null c) (member c '(#\Space #\Tab #\Newline)))
                          do (when (> i start)
                               (push (list (subseq text start i) font color back underline "") word))
                             (when c
                               (end-word)
                               (push (if (char= c #\Newline)
                                         :newline
                                         (list :space " " font color back underline ""))
                                     items))
                             (setf start (1+ i))))))))
      (end-word))
    (nreverse items)))

(defun ruby-font (font)
  (cue-font (/ (clairn/platform:font-size font) 2) nil nil))

(defun piece-width (piece)
  (destructuring-bind (text font color back underline ruby) piece
    (declare (ignore color back underline))
    (let ((width (clairn/platform:text-width font text)))
      (if (plusp (length ruby))
          (max width (clairn/platform:text-width (ruby-font font) ruby))
          width))))

(defun vertical-parts (font text)
  "TEXT in a vertical line in FONT: its parts (START END UPRIGHT LENGTH), a
wide character upright alone (1em), the others turned clockwise together."
  (let ((parts '()) (i 0) (n (length text)) (size (clairn/platform:font-size font)))
    (loop while (< i n)
          do (let* ((upright (upright-char-p (char text i) :mixed font))
                    (j (if upright
                           (1+ i)
                           (or (position-if (lambda (c) (upright-char-p c :mixed font))
                                            text :start i)
                               n))))
               (push (list i j upright
                           (if upright size (clairn/platform:text-width font text i j)))
                     parts)
               (setf i j)))
    (nreverse parts)))

(defun piece-length (piece)
  "The length of PIECE in a vertical line."
  (reduce #'+ (vertical-parts (second piece) (first piece)) :key #'fourth))

(defun cue-rows (items width &optional (measure #'piece-width))
  "The ITEMS (as CUE-ITEMS makes them) in rows of pieces: the line breaks
kept, the words wrapped at WIDTH (as MEASURE gives the pieces) and the
spaces collapsed."
  (let ((rows '()) (row '()) (row-width 0) (space nil))
    (dolist (item items)
      (cond ((eq item :newline)
             (push (nreverse row) rows)
             (setf row '() row-width 0 space nil))
            ((eq (car item) :space)
             (when row (setf space (cdr item))))
            (t
             (let ((w (reduce #'+ item :key measure))
                   (sw (if space (funcall measure space) 0)))
               (cond ((and row (> (+ row-width sw w) width))
                      (push (nreverse row) rows)
                      (setf row (reverse item) row-width w))
                     (t
                      (when space (push space row))
                      (dolist (piece item) (push piece row))
                      (incf row-width (+ sw w))))
               (setf space nil)))))
    (push (nreverse row) rows)
    (nreverse rows)))

(defun cue-row-height (row step ruby-step)
  (if (find-if (lambda (piece) (plusp (length (sixth piece)))) row)
      (+ step ruby-step)
      step))

(defun paint-cue-rows (rows x width align top step ruby-step)
  "The ROWS of a cue in its box from X, WIDTH wide (ALIGN 0 left, 1 center,
2 right), the first at TOP."
  (let ((ry top))
    (dolist (row rows)
      (let* ((rh (cue-row-height row step ruby-step))
             (extra (- rh step))
             (tw (reduce #'+ row :key #'piece-width))
             (px (case (round align)
                   (0 x)
                   (1 (+ x (/ (- width tw) 2)))
                   (t (- (+ x width) tw)))))
        (dolist (piece row)
          (destructuring-bind (text font color back underline ruby) piece
            (let* ((pw (piece-width piece))
                   (base-width (clairn/platform:text-width font text))
                   (bx (+ px (/ (- pw base-width) 2)))
                   (baseline (+ ry extra (clairn/platform:font-ascent font))))
              (when (and back (plusp (color-a back)))
                (emit :rect px ry pw rh back))
              (when (plusp (length text))
                (emit :text bx (+ ry extra) base-width step text 0 (length text) font color
                      baseline))
              (when underline
                (emit :rect bx (ffloor (+ baseline (max 1d0 (clairn/platform:font-underline-offset
                                                            font))))
                      base-width (max 1d0 (fround (/ (clairn/platform:font-size font) 16d0)))
                      color))
              (when (plusp (length ruby))
                (let* ((rfont (ruby-font font))
                       (rw (clairn/platform:text-width rfont ruby))
                       (rx (+ px (/ (- pw rw) 2))))
                  (emit :text rx ry rw ruby-step ruby 0 (length ruby) rfont color
                        (+ ry (clairn/platform:font-ascent rfont)))))
              (incf px pw))))
        (incf ry rh)))))

(defun paint-cue-columns (columns x width top height align step growing-left)
  "The COLUMNS (rows of CUE-ROWS) of a vertical cue in its box X, TOP,
WIDTH, HEIGHT (ALIGN 0 top, 1 center, 2 bottom), the first on the right
when GROWING-LEFT."
  (loop for column in columns
        for k from 0
        for cx = (if growing-left (- (+ x width) (* (1+ k) step)) (+ x (* k step)))
        do (let* ((length (reduce #'+ column :key #'piece-length))
                  (cy (case (round align)
                        (0 top)
                        (1 (+ top (/ (- height length) 2)))
                        (t (- (+ top height) length)))))
             (dolist (piece column)
               (destructuring-bind (text font color back underline ruby) piece
                 (declare (ignore ruby))
                 (let ((pl (piece-length piece))
                       (y cy)
                       (baseline-x (+ cx (/ (- step (+ (clairn/platform:font-ascent font)
                                                       (clairn/platform:font-descent font)))
                                            2)
                                      (clairn/platform:font-descent font)))
                       (size (clairn/platform:font-size font)))
                   (when (and back (plusp (color-a back)))
                     (emit :rect cx cy step pl back))
                   (dolist (part (vertical-parts font text))
                     (destructuring-bind (i j upright length) part
                       (if upright
                           (let ((glyph (clairn/platform:text-width font text i j))
                                 (base (+ y (/ length 2) (* 0.38d0 size))))
                             (emit :text (+ cx (/ (- step glyph) 2)) (- base (* 0.88d0 size))
                                   glyph size text i j (vertical-font font) color base))
                           (progn
                             ;; (as paint-vertical-text: on a line from
                             ;; (CX, Y) to the right, turned around that point)
                             (emit :transform cx (- y step) length step 0d0 1d0 -1d0 0d0 cx y)
                             (emit :text cx (- y step) length step text i j font color
                                   (- y (- baseline-x cx)))
                             (emit :untransform)))
                       (incf y length)))
                   (when underline
                     (emit :rect cx cy (max 1d0 (fround (/ size 16d0))) pl color))
                   (incf cy pl)))))))

(defun paint-video-cues (cues x y w h)
  "The CUES (as clairn/script/media keeps them) over the video's content
box X, Y, W, H."
  (let* ((size (max 1d0 (* 0.05d0 (min w h))))
         (font (cue-font size nil nil))
         (step (+ (clairn/platform:font-ascent font) (clairn/platform:font-descent font)))
         (rfont (ruby-font font))
         (ruby-step (+ (clairn/platform:font-ascent rfont) (clairn/platform:font-descent rfont)))
         (bottom h)
         ;; (where the next vertical cue with line auto goes: growing left
         ;; from the left edge, growing right from the right edge)
         (left-edge 0d0)
         (right-edge w)
         ;; (the boxes of the vertical cues so far: X Y W H)
         (columns-boxes '())
         (regions '()))
    (dolist (cue cues)
      (destructuring-bind (runs left width align placement line line-align vertical
                           &optional (region 0d0) &rest region-box)
          cue
        (cond
          ((plusp vertical)
           (let* ((growing-left (< vertical 1.5d0))
                  (by (+ y (/ (* h left) 100)))
                  (bh (/ (* h width) 100))
                  (columns (cue-rows (cue-items runs size) bh #'piece-length))
                  (bw (* step (length columns)))
                  (from (+ (if (minusp line) w 0) (* line step)))
                  (bx (case (round placement)
                        (0 (if growing-left
                               (prog1 left-edge (incf left-edge bw))
                               (decf right-edge bw)))
                        (1 (if growing-left (- w from bw) from))
                        (t (- (/ (* w line) 100)
                              (case (round line-align)
                                (0 (if growing-left bw 0))
                                (1 (/ bw 2))
                                (t (if growing-left 0 bw))))))))
             (setf bx (max 0d0 (min bx (- w bw))))
             ;; (a cue at a line number that would cover another moves a
             ;; line on, away from where its lines start, while it can)
             (when (= (round placement) 1)
               (let ((dx (if (eq growing-left (minusp line)) step (- step))))
                 (loop while (and (find-if (lambda (o)
                                             (destructuring-bind (ox oy ow oh) o
                                               (and (< bx (+ ox ow)) (< ox (+ bx bw))
                                                    (< by (+ oy oh)) (< oy (+ by bh)))))
                                           columns-boxes)
                                  (<= 0 (+ bx dx) (- w bw)))
                       do (incf bx dx))))
             (push (list bx by bw bh) columns-boxes)
             (paint-cue-columns columns (+ x bx) bw by bh align step growing-left)))
          ((plusp region)
           ;; (the cues of a region: painted with the region's last)
           (let ((entry (assoc region regions)))
             (if entry
                 (push cue (cddr entry))
                 (push (list* region region-box (list cue)) regions))))
          (t
           (let* ((bx (+ x (/ (* w left) 100)))
                  (bw (/ (* w width) 100))
                  (rows (cue-rows (cue-items runs size) bw))
                  (bh (reduce #'+ rows :key (lambda (row) (cue-row-height row step ruby-step))))
                  (top (case (round placement)
                         (0 (setf bottom (- bottom bh)))
                         (1 (if (minusp line) (+ h (* line step)) (* line step)))
                         (t (- (/ (* h line) 100)
                               (case (round line-align) (0 0) (1 (/ bh 2)) (t bh)))))))
             (setf top (max 0d0 (min top (- h bh))))
             (paint-cue-rows rows bx bw align (+ y top) step ruby-step))))))
    (dolist (entry (reverse regions))
      (destructuring-bind (region-width lines anchor-x anchor-y viewport-x viewport-y
                           &optional scroll)
          (second entry)
        (declare (ignore scroll))
        (let* ((rw (/ (* w region-width) 100))
               (rh (* lines step))
               (rx (- (+ x (/ (* w viewport-x) 100)) (/ (* rw anchor-x) 100)))
               (ry (- (+ y (/ (* h viewport-y) 100)) (/ (* rh anchor-y) 100)))
               (laid (mapcar (lambda (cue)
                               (destructuring-bind (runs left width align &rest more) cue
                                 (declare (ignore more))
                                 (let ((bw (/ (* rw width) 100)))
                                   (list (cue-rows (cue-items runs size) bw)
                                         (+ rx (/ (* rw left) 100)) bw align))))
                             (reverse (cddr entry))))
               (total (reduce #'+ laid
                              :key (lambda (cue)
                                     (reduce #'+ (first cue)
                                             :key (lambda (row)
                                                    (cue-row-height row step ruby-step))))))
               (top (+ ry (- rh total))))
          (emit :clip rx ry rw rh)
          (dolist (cue laid)
            (destructuring-bind (rows bx bw align) cue
              (paint-cue-rows rows bx bw align top step ruby-step)
              (incf top (reduce #'+ rows
                                :key (lambda (row) (cue-row-height row step ruby-step))))))
          (emit :unclip))))))

;;; ---- the controls of <video> and <audio>

(defun media-loaded-p (element)
  "True when the data of the media ELEMENT are read (clairn/script/media
keeps them in its plist)."
  (and (getf (clairn/dom:node-plist element) :media) t))

(defun media-time-string (seconds)
  "SECONDS as the controls show a time: m:ss, or h:mm:ss from an hour."
  (multiple-value-bind (minutes s) (floor (max 0 (floor seconds)) 60)
    (multiple-value-bind (h m) (floor minutes 60)
      (if (plusp h)
          (format nil "~D:~2,'0D:~2,'0D" h m s)
          (format nil "~D:~2,'0D" m s)))))

(defun media-source-p (element)
  "True when the media ELEMENT has a source (a src attribute or a <source> child)."
  (flet ((has-src (node)
           (let ((src (clairn/dom:get-attribute node "src")))
             (and src (plusp (length (strip-ascii-whitespace src)))))))
    (or (has-src element)
        (clairn/dom:do-children (child element nil)
          (when (and (html-named child "source") (has-src child))
            (return t))))))

(defun play-triangle (x center-y height color)
  "The play button: a triangle pointing right, HEIGHT px tall (drawn as
rows of 1 px), its left side at X."
  (let ((rows (max 1 (round height))))
    (dotimes (i rows)
      (let* ((half (/ rows 2d0))
             (w (* 0.8d0 height (- 1d0 (/ (abs (- (+ i 0.5d0) half)) half)))))
        (when (> w 0.2d0)
          (emit :rect x (+ (- center-y half) i) w 1d0 color))))))

;; The volume and fullscreen icons are Material's volume_up and
;; fullscreen (24 units square), drawn 20 px square as Chrome does.  Each
;; is given by its spans: for a height in the square, the parts of the
;; row that are inked (from x to x, in units).

(defun volume-icon-spans (u)
  (let ((dy (abs (- u 12d0)))
        (spans '()))
    ;; the speaker: a box and its cone
    (cond ((<= dy 3d0) (push (cons 3d0 12d0) spans))
          ((<= dy 8d0) (push (cons (+ 4d0 dy) 12d0) spans)))
    ;; the small wave: half an ellipse
    (when (< dy 4.03d0)
      (push (cons 14d0 (+ 14d0 (* 2.5d0 (sqrt (- 1d0 (expt (/ dy 4.03d0) 2)))))) spans))
    ;; the big wave: a ring about the center, radii 7 and 9, right of 14
    (when (< dy 9d0)
      (push (cons (if (< dy 7d0) (max 14d0 (+ 12d0 (sqrt (- 49d0 (* dy dy))))) 14d0)
                  (+ 12d0 (sqrt (- 81d0 (* dy dy)))))
            spans))
    spans))

(defun fullscreen-icon-spans (u)
  ;; four corners, 2 units thick and 5 long
  (cond ((or (<= 5d0 u 7d0) (<= 17d0 u 19d0))
         (list (cons 5d0 10d0) (cons 14d0 19d0)))
        ((or (<= 7d0 u 10d0) (<= 14d0 u 17d0))
         (list (cons 5d0 7d0) (cons 17d0 19d0)))))

(defun media-icon (spans center-x center-y color)
  "The icon given by the function SPANS (see VOLUME-ICON-SPANS), its
20 px square centered on CENTER-X, CENTER-Y: drawn as rows a device
pixel tall."
  (let ((scale (/ 20d0 24d0))
        (left (- center-x 10d0)) (top (- center-y 10d0))
        (step (/ 1d0 (max 1d0 *device-pixel-ratio*))))
    (loop for row-y from top below (+ top 20d0) by step
          do (dolist (span (funcall spans (/ (+ (- row-y top) (/ step 2)) scale)))
               (let ((x0 (+ left (* (car span) scale)))
                     (x1 (+ left (* (cdr span) scale))))
                 (when (> x1 x0)
                   (emit :rect x0 row-y (- x1 x0) step color)))))))

(defun menu-dots (x center-y color)
  "The three dots of the menu button, centered on X, CENTER-Y."
  (dolist (dy '(-6d0 0d0 6d0))
    (circle (- x 2d0) (+ center-y dy -2d0) 4d0 color)))

;; Which buttons Chrome shows depends on the width of the element (those
;; that do not fit go into the menu); the widths are Chrome's for its
;; 13 px font.

(defun paint-media-controls (element audio x y w h)
  "Chrome's controls of the media ELEMENT when it is not playing, in the
content box X, Y, W, H: for AUDIO a gray pill, for a video a bar over
the bottom of the frame (play, the time, volume, fullscreen, the menu,
and under them the timeline).  The icons of a video are white once its
data are read, else dim; its time is then the position and the duration."
  (let ((font (clairn/platform:open-font '(:sans-serif) 13d0 400 nil))
        (loaded (media-loaded-p element)))
    (flet ((time-text (string tx center-y color)
             (let ((ascent (clairn/platform:font-ascent font))
                   (descent (clairn/platform:font-descent font))
                   (tw (clairn/platform:text-width font string)))
               (emit :text tx (- center-y (/ (+ ascent descent) 2)) tw (+ ascent descent)
                     string 0 (length string) font color
                     (+ (- center-y (/ (+ ascent descent) 2)) ascent))
               (+ tx tw))))
      (if audio
          (let* ((center (+ y (/ h 2)))
                 (ink (make-color 32 33 36 1d0))
                 (dim (gray 150))
                 (volume (>= w 144))
                 (time (cond ((>= w 212) "0:00 / 0:00")
                             ((>= w 176) "0:00")))
                 (track-end (- (+ x w) (if volume 91 59))))
            (pill x y w h (make-color 241 243 244 1d0))
            (when (>= w 100)
              (play-triangle (+ x 22) center 12d0 dim))
            (let ((track-x (if time
                               (+ (time-text time (+ x 47) center ink) 17)
                               (+ x 59))))
              (when (> track-end track-x)
                (pill track-x (- center 2) (- track-end track-x) 4d0
                      (make-color 192 194 195 1d0))))
            (when volume
              (media-icon #'volume-icon-spans (+ x w -58) center dim))
            (menu-dots (+ x w -26) center ink))
          (let ((shade (min h 108d0))
                (center (- (+ y h) 49))
                (dim (if loaded +white+ (make-color 255 255 255 0.3d0)))
                (fullscreen (>= w 200))
                (volume (>= w 172)))
            ;; the frame darkens toward the bottom, under the controls
            (emit :gradient x (- (+ y h) shade) w shade
                  (gradient-tile-spec
                   (make-gradient :kind :linear :args 180d0
                                  :stops (mapcar (lambda (a) (cons (make-color 0 0 0 a) nil))
                                                 '(0d0 0.12d0 0.4d0 0.66d0 0.9d0 1d0)))
                   +black+ '(:auto . :auto) '(0d0 . 0d0) '(:no-repeat . :no-repeat) w shade))
            (when (>= w 124)
              (play-triangle (+ x 20) center 12d0 dim))
            ;; (the time needs 248 px with "0:00"; with the duration, as
            ;; much more as that is wider)
            (let* ((plist (clairn/dom:node-plist element))
                   (now (media-time-string (or (getf plist :media-time) 0)))
                   (duration (getf plist :media-duration))
                   (full (and loaded (realp duration) (>= duration 0)
                              (format nil "~A / ~A" now (media-time-string duration)))))
              (cond ((and full
                          (>= w (+ 248 (- (clairn/platform:text-width font full)
                                          (clairn/platform:text-width font "0:00")))))
                     (time-text full (+ x 48) center +white+))
                    ((>= w 248)
                     (time-text now (+ x 48) center +white+))))
            ;; the buttons from the right: menu, fullscreen, volume, 48 px each
            (when fullscreen
              (media-icon #'fullscreen-icon-spans (+ x w -72) (1+ center) dim))
            (when volume
              (media-icon #'volume-icon-spans (+ x w (if fullscreen -120 -72)) (1+ center) dim))
            (menu-dots (+ x w -24) center dim)
            (when (> w 32)
              (pill (+ x 16) (- (+ y h) 24) (- w 32) 4d0
                    (make-color 255 255 255 (if loaded 0.68d0 0.3d0)))))))))

;;; ---- the traversal

;;; The order is that of CSS 2.1 Appendix E: see clairn/layout's
;;; STACKING-LAYERS.  A box that makes a stacking context paints its
;;; layers; any other box painted as a whole (a float, an inline block, a
;;; positioned box with z-index auto) leaves them to its stacking context.

(defun atomic-paint-p (box)
  "True when BOX is painted as a whole in one phase."
  (let ((style (box-style box)))
    (or (member (box-kind box) '(:inline-block :inline-table :inline-flex :inline-grid
                                 :inline-replaced :replaced :ruby :flex :grid))
        ;; flex and grid items paint like inline blocks
        (flex-or-grid-item-p box)
        (and style
             (or (not (eq (sref style +overflow-x+) :visible))
                 (not (eq (sref style +overflow-y+) :visible))
                 (not (eq (sref style +float+) :none)))))))

(defun clips-p (style)
  (or (not (eq (sref style +overflow-x+) :visible))
      (not (eq (sref style +overflow-y+) :visible))))

(defun emit-clip (box x y)
  "Clip to the padding box of BOX (border box at X, Y), with its rounded
corners.  Returns the item that ends the clip."
  (let* ((style (box-style box))
         (radii (style-radii style (box-width box) (box-height box)))
         (cx (+ x (box-border-left box))) (cy (+ y (box-border-top box)))
         (cw (- (box-width box) (box-border-left box) (box-border-right box)))
         (ch (- (box-height box) (box-border-top box) (box-border-bottom box))))
    (cond (radii
           (emit :layer cx cy cw ch
                 (let ((inset (max (box-border-left box) (box-border-top box))))
                   (mapcar (lambda (r) (max 0d0 (- r inset))) radii))
                 1)
           :unlayer)
          (t (emit :clip cx cy cw ch) :unclip))))

(defun ink-extent (box)
  "The rectangle that what is painted of BOX and its descendants can
cover, relative to its border box: x0 y0 x1 y1.  (Shadows are given some
room; what a clipping box clips is left out.)"
  (let* ((margin (if (eq (sref (box-style box) +box-shadow+) :none) 0d0 32d0))
         (x0 (- margin)) (y0 (- margin))
         (x1 (+ (box-width box) margin)) (y1 (+ (box-height box) margin))
         (stack (if (box-clips-p box) '() (list (list box 0d0 0d0)))))
    (labels ((note-point (x y)
               (setf x0 (min x0 x) y0 (min y0 y) x1 (max x1 x) y1 (max y1 y)))
             (note (x y w h)
               (when (and (plusp w) (plusp h))
                 (note-point x y)
                 (note-point (+ x w) (+ y h)))))
      (loop while stack
            do (destructuring-bind (b ox oy) (pop stack)
                 ;; OX, OY: B's border box (of its container, for an inline box)
                 (dolist (line (box-lines b))
                   (note (+ ox (line-x line)) (+ oy (line-y line))
                         (line-width line) (line-height line)))
                 (dolist (child (box-children b))
                   (unless (member (box-kind child) '(:text :br))
                     (let* ((inline (eq (box-kind child) :inline))
                            (cx (if inline ox (+ ox (box-x child))))
                            (cy (if inline oy (+ oy (box-y child)))))
                       (multiple-value-bind (ma mb mc md tx ty)
                           (if inline nil (box-paint-transform child))
                         (cond
                           (ma
                            ;; a transformed box: around its extent transformed
                            (multiple-value-bind (cx0 cy0 cx1 cy1) (ink-extent child)
                              (let ((h (box-paint-homography child)))
                                (dolist (corner (list (cons cx0 cy0) (cons cx1 cy0)
                                                      (cons cx0 cy1) (cons cx1 cy1)))
                                  (if h
                                      (multiple-value-bind (hx hy)
                                          (h3-apply h (car corner) (cdr corner))
                                        (note-point (+ cx hx) (+ cy hy)))
                                      (let ((px (- (car corner) tx)) (py (- (cdr corner) ty)))
                                        (note-point (+ cx tx (* ma px) (* mc py))
                                                    (+ cy ty (* mb px) (* md py)))))))))
                           (t
                            (unless inline (note cx cy (box-width child) (box-height child)))
                            (unless (box-clips-p child)
                              (push (list child cx cy) stack)))))))))))
    (values x0 y0 x1 y1)))

(defun inline-ink-extent (box)
  "The rectangle that what is painted of the inline box BOX can cover,
relative to the border box of its container: x0 y0 x1 y1."
  (let ((x0 nil) (y0 0d0) (x1 0d0) (y1 0d0)
        (stack (list box))
        ;; (glyphs that reach out of their fragment)
        (margin 8d0))
    (flet ((note (x y w h)
             (if x0
                 (setf x0 (min x0 x) y0 (min y0 y) x1 (max x1 (+ x w)) y1 (max y1 (+ y h)))
                 (setf x0 x y0 y x1 (+ x w) y1 (+ y h)))))
      (loop while stack
            do (let ((b (pop stack)))
                 (case (box-kind b)
                   ((:inline :text)
                    (dolist (f (box-fragments b))
                      (note (frag-x f) (frag-y f) (frag-width f) (frag-height f)))
                    (when (eq (box-kind b) :inline)
                      (dolist (child (box-children b)) (push child stack))))
                   ((:br :marker))
                   (t
                    (if (box-paint-transform b)
                        (note (box-x b) (box-y b) (box-width b) (box-height b))
                        (multiple-value-bind (cx0 cy0 cx1 cy1) (ink-extent b)
                          (note (+ (box-x b) cx0) (+ (box-y b) cy0)
                                (- cx1 cx0) (- cy1 cy0))))))))
      (if x0
          (values (- x0 margin) (- y0 margin) (+ x1 margin) (+ y1 margin))
          (values 0d0 0d0 0d0 0d0)))))

(defun later-scrollbars (layers context)
  "The scroll containers that clip some of the LAYERS of the stacking
context CONTEXT and are not stacking contexts: *LATER-SCROLLBARS*."
  (let ((found '()))
    (dolist (layer layers found)
      (multiple-value-bind (dx dy clips) (layer-placement (layer-box layer) context)
        (declare (ignore dx dy))
        (dolist (clip clips)
          (let ((clipper (first clip)))
            (when (and (box-scrollable-p clipper) (not (stacking-context-p clipper)))
              (pushnew clipper found))))))))

(defun paint-layers (layers context x y)
  "Paint the LAYERS of the stacking context CONTEXT, whose border box is
at X, Y, each inside the boxes that clip it.  After the last layer that a
box of *LATER-SCROLLBARS* clips, that box's thumb, over them."
  (let ((placements (mapcar (lambda (layer)
                              (let ((box (layer-box layer)))
                                ;; (of the outermost box between, for a layer
                                ;; of a 3D space in CONTEXT's)
                                (multiple-value-list
                                 (layer-placement (or (first (layer-3d-chain box context)) box)
                                                  context))))
                            layers))
        ;; (scroll container . the placement of the last layer it clips)
        (last '()))
    (dolist (placement placements)
      (dolist (clip (third placement))
        (when (member (first clip) *later-scrollbars*)
          (let ((entry (assoc (first clip) last)))
            (if entry
                (setf (cdr entry) placement)
                (push (cons (first clip) placement) last))))))
    ;; (the clips of consecutive layers that the same boxes clip stay open
    ;; for all of them: OPEN, the clips (clipper cx cy) open, innermost first,
    ;; with the items that end them; a list of thousands of stacking contexts
    ;; in a box with rounded corners would push a layer for each otherwise)
    (let ((open '()) (previous nil))
      (flet ((close-to (depth)
               ;; end the open clips but the outermost DEPTH, after the
               ;; layer of PREVIOUS (the last one each clipped)
               (loop while (> (length open) depth)
                     do (destructuring-bind ((clipper cx cy) . end) (pop open)
                          (when (eq (cdr (assoc clipper last)) previous)
                            (paint-scrollbar clipper (+ x cx) (+ y cy)
                                             (nth-value 1 (box-scroll-offset clipper))))
                          (emit end)))))
        (loop for layer in layers
              for placement in placements
              do (destructuring-bind (dx dy clips) placement
                   (let ((depth (loop for clip in clips
                                      for (old) in (reverse open)
                                      while (equal clip old)
                                      count t)))
                     (close-to depth)
                     (dolist (clip (nthcdr depth clips))
                       (destructuring-bind (clipper cx cy) clip
                         (push (cons clip (emit-clip clipper (+ x cx) (+ y cy))) open))))
                   (let ((*layer-piece* (and (consp layer) layer))
                         (box (layer-box layer))
                         (px (+ x dx)) (py (+ y dy)) (untransforms '()))
                     ;; (a layer of the 3D space of a box in CONTEXT's: through
                     ;; the transforms of the boxes between)
                     (do ((chain (layer-3d-chain box context) (rest chain)))
                         ((null chain))
                       (push (emit-box-transform (first chain) px py) untransforms)
                       (multiple-value-bind (ex ey)
                           (layer-placement (or (second chain) box) (first chain))
                         (incf px ex) (incf py ey)))
                     (paint-atomic box px py)
                     (dolist (end untransforms)
                       (when end (emit end)))))
                 (setf previous placement))
        (close-to 0)))))

(defun emit-box-transform (box x y)
  "Emit the item that transforms what follows as the transform of BOX
\(border box at X, Y) does: the item that ends it (:untransform or
:unscale), or NIL when BOX has no transform."
  (multiple-value-bind (a b c d ox oy) (box-paint-transform box)
    (when a
      (cond ((box-paint-homography box)
             ;; seen through a perspective: drawn through its 3x3 matrix
             (multiple-value-bind (x0 y0 x1 y1) (ink-extent box)
               (emit :transform (+ x x0) (+ y y0) (- x1 x0) (- y1 y0) a b c d
                     (+ x ox) (+ y oy) (box-page-homography box x y)))
             :untransform)
            ((and (< (abs b) 1d-9) (< (abs c) 1d-9) (plusp a) (plusp d)
                  (< (abs (- a d)) 1d-9))
             ;; a scale: the items are drawn scaled (text at its size)
             (emit :scale (+ x ox) (+ y oy) a d)
             :unscale)
            (t
             (multiple-value-bind (x0 y0 x1 y1) (ink-extent box)
               (emit :transform (+ x x0) (+ y y0) (- x1 x0) (- y1 y0) a b c d
                     (+ x ox) (+ y oy)))
             :untransform)))))

(defvar *polygon-masks* (make-hash-table :test 'equal)
  "The images of POLYGON-MASK, by the polygon and the rectangle.")

(defun polygon-mask (polygon x0 y0 x1 y1)
  "The mask of a :layer item over the rectangle X0 Y0 X1 Y1 that keeps
only the convex POLYGON in it (a list of (x . y), in the same
coordinates): an image of its coverage, a pixel for each px (at most 512
of them along a side)."
  (let* ((w (- x1 x0)) (h (- y1 y0))
         (iw (max 1 (min 512 (ceiling w)))) (ih (max 1 (min 512 (ceiling h))))
         (key (list (mapcar (lambda (p) (cons (round (* 16 (- (car p) x0)))
                                              (round (* 16 (- (cdr p) y0)))))
                            polygon)
                    (round (* 16 w)) (round (* 16 h))))
         (image
           (or (gethash key *polygon-masks*)
               (let ((octets (make-array (* 4 iw ih) :element-type '(unsigned-byte 8)
                                                     :initial-element 255))
                     (sx (/ w iw)) (sy (/ h ih))
                     (points (mapcar (lambda (p) (cons (- (car p) x0) (- (cdr p) y0)))
                                     polygon)))
                 ;; (the coverage of each pixel: 4 x 4 samples)
                 (dotimes (row ih)
                   (dotimes (col iw)
                     (let ((count 0))
                       (dotimes (j 4)
                         (dotimes (i 4)
                           ;; (a little out of it too, so that the pieces
                           ;; on both sides of a cut leave no seam)
                           (when (point-in-polygon-p (* sx (+ col (/ (+ i 0.5d0) 4)))
                                                     (* sy (+ row (/ (+ j 0.5d0) 4)))
                                                     points 0.75d0)
                             (incf count))))
                       (setf (aref octets (+ 3 (* 4 (+ col (* row iw)))))
                             (min 255 (* count 16))))))
                 (when (> (hash-table-count *polygon-masks*) 64)
                   (clrhash *polygon-masks*))
                 (setf (gethash key *polygon-masks*)
                       (clairn/platform:make-image-from-rgba iw ih octets))))))
    (list (mask-layers-in-frame
           (list (list :add :alpha nil (list :image nil nil 0d0 0d0 w h image)))
           0d0 0d0 0d0 0d0 w h))))

(defun paint-atomic (box x y)
  "Paint BOX and everything in it; its border box is at X, Y.  When it
makes a stacking context, its layers too.  (For an inline box, X, Y is
the border box of its container.)"
  (let* ((style (box-style box))
         (inline (eq (box-kind box) :inline))
         (context (stacking-context-p box))
         (fixed (and style (viewport-fixed-p box)))
         (opacity (and style (sref style +opacity+)))
         (translucent nil) (masked nil) (scaled nil) (scrollbar nil) (clip-rect nil)
         (piece nil)
         (*outlines* '()) (own-outline '())
         (*later-scrollbars* *later-scrollbars*))
    (when (or (and (realp opacity) (<= opacity 0)) (box-backface-hidden-p box))
      (return-from paint-atomic nil))
    (when fixed (emit :fixed))
    (setf scaled (emit-box-transform box x y))
    ;; clip: rect() of an absolutely positioned box
    (multiple-value-bind (cx cy cw ch) (box-clip-rect box)
      (when cx
        (setf clip-rect t)
        (emit :clip (+ x cx) (+ y cy) cw ch)))
    ;; a piece of a layer in a 3D space (cut where another crosses it)
    (multiple-value-bind (px0 py0 px1 py1 polygon) (piece-of-box-p box)
      (when px0
        (setf piece (if polygon :polygon t))
        ;; (a little past a cut, so that the pieces on both sides of it
        ;; leave no seam; not past the box)
        (let ((x0 (if (> px0 0d0) (- px0 0.75d0) px0))
              (y0 (if (> py0 0d0) (- py0 0.75d0) py0))
              (x1 (if (< px1 (box-width box)) (+ px1 0.75d0) px1))
              (y1 (if (< py1 (box-height box)) (+ py1 0.75d0) py1)))
          (emit :clip (+ x x0) (+ y y0) (- x1 x0) (- y1 y0)))
        (when polygon
          ;; (cut along a slanting line: what is out of the polygon is masked)
          (emit :layer (+ x px0) (+ y py0) (- px1 px0) (- py1 py0) nil 1
                (polygon-mask polygon px0 py0 px1 py1)))))
    (multiple-value-bind (negative others behind)
        (if context (stacking-layers box) (values '() '() '()))
      (when context
        (setf *later-scrollbars* (later-scrollbars others box)))
      (when (and (realp opacity) (< opacity 1) (not (eq (box-kind box) :viewport)))
        ;; the box and everything in it are drawn with the opacity
        (setf translucent t)
        (multiple-value-bind (x0 y0 x1 y1)
            (if inline (inline-ink-extent box) (ink-extent box))
          (emit :layer (+ x x0) (+ y y0) (max (- x1 x0) 1d0) (max (- y1 y0) 1d0)
                nil opacity)))
      (multiple-value-bind (mask mx my mw mh)
          (and style
               (not (equal (sref style +mask-image+) '(:none)))
               (if inline
                   (inline-box-mask box style)
                   (box-mask box style (box-width box) (box-height box))))
        (when mask
          ;; the box and everything in it show through the mask
          (setf masked t)
          (emit :layer (+ x mx) (+ y my) mw mh nil 1 mask)))
      ;; (the layers of its 3D space behind its plane)
      (paint-layers behind box x y)
      (unless inline                    ; (its fragments have them)
        (paint-box-decorations box x y)
        (paint-control box x y))
      ;; the box's own outline is outside its clip: painted at the end
      (setf own-outline *outlines* *outlines* '())
      (paint-layers negative box x y)
      (let ((clip (and style (not inline) (clips-p style) (not (eq (box-kind box) :viewport))
                       (not (getf (box-plist box) :no-clip)))))
        (let ((end (and clip (emit-clip box x y)))
              (layer (and clip (box-scrollable-p box) (scroll-layer-p box))))
          (setf (getf (box-plist box) :scroll-layer) layer)
          (when layer (emit :scroll x y (box-width box) (box-height box) box))
          ;; the content of a scroll container is shifted by its scroll
          ;; position (a scroll layer's, when it is drawn)
          (multiple-value-bind (sx sy) (if (and clip (not layer))
                                           (box-scroll-offset box)
                                           (values 0d0 0d0))
            (let ((x (- x sx)) (y (- y sy))
                  (*paint-cull* (if clip (clip-cull box x y layer) *paint-cull*)))
              (cond ((member (box-kind box) '(:replaced :inline-replaced))
                     (paint-replaced box x y))
                    (inline
                     ;; what is inside it that is not inline: in its
                     ;; container's coordinates too; then its fragments
                     (paint-contents box x y :backgrounds)
                     (paint-contents box x y :floats)
                     (let ((container (box-container box)))
                       (when container (paint-lines container x y box)))
                     (paint-contents box x y :inline))
                    (t
                     (paint-contents box x y :backgrounds)
                     (when (getf (box-plist box) :collapsed-borders)
                       (paint-collapsed-borders box x y))
                     (paint-contents box x y :floats)
                     (paint-contents box x y :inline))))
            (when clip
              (paint-outlines (shiftf *outlines* '())))
            (when layer (emit :unscroll))
            (when (and clip (box-scrollable-p box)
                       ;; (or over the layers inside it: PAINT-LAYERS)
                       (not (member box *later-scrollbars*)))
              (setf scrollbar (if layer :layer sy))))
          (when end
            (if (and scrollbar others)
                ;; the layers inside go under the scroll bar
                (emit end)
                (progn (when scrollbar (paint-scrollbar box x y scrollbar) (setf scrollbar nil))
                       (emit end))))))
      (paint-layers others box x y)
      (when (and style (not inline) (resizer-p box))
        (paint-resizer box x y))
      (paint-outlines (append *outlines* own-outline))
      (when scrollbar
        (let ((end (emit-clip box x y)))
          (paint-scrollbar box x y scrollbar)
          (emit end)))
      (when masked (emit :unlayer))
      (when translucent (emit :unlayer)))
    (when (eq piece :polygon) (emit :unlayer))
    (when piece (emit :unclip))
    (when clip-rect (emit :unclip))
    (when scaled (emit scaled))
    (when fixed (emit :unfixed))))

(defun scrollbar-track (box view)
  "The length of the track of the thumb of the scroll container BOX whose
view is VIEW px tall: the view, without the corner of the resize handle
under it (as Chrome's scroll bar ends at the scroll corner)."
  (if (and (resizer-p box) (not (resizer-left-p box)))
      (max 0d0 (- view 15))
      view))

(defun scrollbar-thumb (box x y scroll-y)
  "The rectangle x, y, width, height of the thumb at the right edge of the
scroll container BOX (border box at X, Y) scrolled down by SCROLL-Y (from
its smallest, negative when it scrolls from the bottom), or NIL when its
content is not taller than it."
  (multiple-value-bind (content-width content-height) (box-scroll-extent box)
    (declare (ignore content-width))
    (let ((view (- (box-height box) (box-border-top box) (box-border-bottom box))))
      (when (and (> content-height (+ view 1)) (> view 20)
                 (member (sref (box-style box) +overflow-y+) '(:auto :scroll)))
        (let* ((track (scrollbar-track box view))
               (thumb (max 16d0 (* track (/ view content-height))))
               (top (+ y (box-border-top box)
                       (* (max 0d0 (- track thumb)) (/ (- scroll-y (box-min-scroll-y box))
                                                        (- content-height view))))))
          (values (- (+ x (box-width box)) (box-border-right box) 7) top 5d0 thumb))))))

(defun resizer-p (box)
  "True when the user can resize BOX (its resize property, with an
overflow that clips)."
  (let ((style (box-style box)))
    (and style
         (not (eq (sref style +resize+) :none))
         (not (eq (box-kind box) :viewport))
         (member (sref style +overflow-x+) '(:hidden :auto :scroll))
         (> (box-width box) 12) (> (box-height box) 12))))

(defun resizer-left-p (box)
  "True when the resize handle of BOX is in its bottom left corner (as
Chrome: where the scroll bar of a right-to-left box is)."
  (let ((style (box-style box)))
    (and (eq (sref style +direction+) :rtl)
         (eq (sref style +writing-mode+) :horizontal-tb))))

(defun resizer-corner (box)
  "The square in which the user grabs the resize handle of BOX (when
RESIZER-P): its left and top relative to the border box, and its size.  As
Chrome, 15 px in the bottom right corner of the padding box (bottom left
when RESIZER-LEFT-P)."
  (values (if (resizer-left-p box)
              (box-border-left box)
              (- (box-width box) (box-border-right box) 15))
          (- (box-height box) (box-border-bottom box) 15)
          15))

(defun paint-resizer (box x y)
  "The handle in the bottom right corner of the padding box of BOX (border
box at X, Y) with which the user resizes it: as Chrome draws it, two
diagonal lines of gray pixels, 7 and 3 px long (mirrored in the bottom
left corner when RESIZER-LEFT-P)."
  (let ((right (- (+ x (box-width box)) (box-border-right box)))
        (left (+ x (box-border-left box)))
        (bottom (- (+ y (box-height box)) (box-border-bottom box)))
        (mirror (resizer-left-p box))
        (color (gray 102)))
    (flet ((dot (dx dy)
             ;; (DX px left of the corner, or right of it when mirrored)
             (emit :rect (if mirror (+ left dx -1) (- right dx)) dy 1d0 1d0 color)))
      (dotimes (k 7)
        (dot (+ 3 k) (+ (- bottom 9) k)))
      (dotimes (k 3)
        (dot (+ 3 k) (+ (- bottom 5) k))))))

(defparameter *thumb-color* (make-color 120 120 120 0.5d0))
(defparameter *thumb-radii* (list 2.5d0 2.5d0 2.5d0 2.5d0))

(defun paint-scrollbar (box x y scroll-y)
  "A thumb at the right edge of the scroll container BOX when its content
is taller than it.  SCROLL-Y :LAYER: where it is scrolled when it is drawn."
  (if (eq scroll-y :layer)
      (emit :scrollbar x y (box-width box) (box-height box) box)
      (multiple-value-bind (tx ty tw th) (scrollbar-thumb box x y scroll-y)
        (when tx
          (emit :rrect tx ty tw th *thumb-color* *thumb-radii*)))))

(defun scrollbar-item (item)
  "The :rrect of the thumb that the :scrollbar ITEM draws now, or NIL."
  (let ((box (svref item 5)))
    (multiple-value-bind (tx ty tw th)
        (scrollbar-thumb box (svref item 1) (svref item 2) (nth-value 1 (box-scroll-offset box)))
      (and tx (vector :rrect tx ty tw th *thumb-color* *thumb-radii*)))))

;;; ---- scroll layers
;;;
;;; The content of a scroll container with no layer inside (no positioned
;;; box, no stacking context) is painted as if it were not scrolled,
;;; between a :scroll item and an :unscroll: RENDER-ITEMS moves it by the
;;; scroll position of the box when it draws it, and draws its thumb
;;; (:scrollbar) there.  Scrolling it then needs no painting
;;; (SCROLL-LAYER-BOX-P: the page asks whether a scroll was painted so).

(defun scroll-layer-p (box)
  "True when the content of the scroll container BOX is painted as a
scroll layer: nothing in it is a layer (painted outside it, where its
scroll position would be needed)."
  (let ((cached (getf (box-plist box) :scroll-layer-ok)))
    (if (and cached (eql (car cached) *box-styles-generation*))
        (cdr cached)
        (let ((ok (and (not (eq (box-kind box) :viewport))
                       (let ((stack (copy-list (box-children box))))
                         (loop while stack
                               do (let ((b (pop stack)))
                                    (when (and (box-node b) (box-style b)
                                               (not (member (box-kind b) '(:text :br :marker)))
                                               (layered-box-p b))
                                      (return nil))
                                    (dolist (child (box-children b)) (push child stack)))
                               finally (return t))))))
          (setf (getf (box-plist box) :scroll-layer-ok) (cons *box-styles-generation* ok))
          ok))))

(defun scroll-layer-room (length)
  "How far past what a scroll layer LENGTH long shows its content is
painted (it can scroll that far without being painted again)."
  (max (* 2 length) 1500d0))

(defun clip-cull (box x y layer)
  "The *PAINT-CULL* inside the clipping box BOX (border box at X, Y in the
coordinates of the items): what its padding box shows (where its content
is now when LAYER, a scroll layer, with the room that it may scroll
without painting, noted in its plist), within the one around."
  (let ((x0 x) (y0 y) (x1 (+ x (box-width box))) (y1 (+ y (box-height box))))
    (when layer
      (multiple-value-bind (sx sy) (box-scroll-offset box)
        (let ((rx (scroll-layer-room (box-width box))) (ry (scroll-layer-room (box-height box))))
          (setf (getf (box-plist box) :scroll-painted)
                (vector (- sx (- rx *ink-room*)) (- sy (- ry *ink-room*))
                        (+ sx (- rx *ink-room*)) (+ sy (- ry *ink-room*))))
          (setf x0 (- (+ x0 sx) rx) y0 (- (+ y0 sy) ry)
                x1 (+ x1 sx rx) y1 (+ y1 sy ry)))))
    (let ((outer *paint-cull*))
      (if (and outer (not layer))
          (vector (max x0 (svref outer 0)) (max y0 (svref outer 1))
                  (min x1 (svref outer 2)) (min y1 (svref outer 3)))
          ;; (a scroll layer is drawn moved: what is around does not cut it)
          (vector x0 y0 x1 y1)))))

(defun scroll-layer-box-p (box)
  "True when the last painting painted the content of BOX as a scroll layer
and it can be drawn where it is scrolled now (it was painted that far)."
  (and (getf (box-plist box) :scroll-layer)
       (let ((painted (getf (box-plist box) :scroll-painted)))
         (or (null painted)
             (multiple-value-bind (sx sy) (box-scroll-offset box)
               (and (<= (svref painted 0) sx (svref painted 2))
                    (<= (svref painted 1) sy (svref painted 3))))))))

(defun culled-p (x0 y0 x1 y1)
  "True when nothing painted in the rectangle X0 Y0 X1 Y1 (and the room of
ink around it) can be seen (*PAINT-CULL*)."
  (let ((cull *paint-cull*))
    (and cull
         (or (< (+ x1 *ink-room*) (svref cull 0)) (< (+ y1 *ink-room*) (svref cull 1))
             (> (- x0 *ink-room*) (svref cull 2)) (> (- y0 *ink-room*) (svref cull 3))))))

(defun box-culled-p (box x y)
  "True when nothing that BOX (border box at X, Y) paints, but for its
layers, can be seen."
  (and *paint-cull*
       (multiple-value-bind (x0 y0 x1 y1) (box-hit-extent box)
         (culled-p (+ x x0) (+ y y0) (+ x x1) (+ y y1)))))

(defun paint-contents (box x y phase)
  "Paint one PHASE of the contents of BOX (border box at X, Y)."
  (when (and (eq phase :inline) (box-lines box))
    (paint-lines box x y))
  (let ((children (box-paint-children box)))
    (if (nthcdr 32 children)
        ;; (many children, as the lines of an editor: those that did not
        ;; change paint what they painted; with an index of their heights,
        ;; only those near what is seen are looked at)
        (let ((index (and *paint-cull* (clairn/layout/dump::hit-index box))))
          (if index
              (let* ((kids (svref index 0)) (tops (svref index 1)) (bottoms (svref index 2))
                     (y0 (- (svref *paint-cull* 1) y *ink-room*))
                     (y1 (+ (- (svref *paint-cull* 3) y) *ink-room*))
                     (n (length kids))
                     (lo 0) (hi n))
                ;; (the first child whose bottom, or one before it, reaches Y0)
                (loop while (< lo hi)
                      do (let ((mid (floor (+ lo hi) 2)))
                           (if (< (aref bottoms mid) y0) (setf lo (1+ mid)) (setf hi mid))))
                (loop for i from lo below n
                      while (<= (aref tops i) y1)
                      do (paint-child-kept (svref kids i) x y phase)))
              (dolist (child children)
                (paint-child-kept child x y phase))))
        (dolist (child children)
          (paint-child child x y phase)))))

;;; ---- the items that a child painted, kept
;;;
;;; A child of a box with many children keeps the items it painted in each
;;; phase (and the outlines it left), with where it was and the generation
;;; of the styles.  When the page lays out only parts of itself, the boxes
;;; of the parts are new and their ancestors forget what they kept
;;; (CLAIRN/LAYOUT::FORGET-COMPUTED-AROUND): the others paint the same.

(defun inside-cull-p (box x y)
  "True when nothing of BOX (at X, Y) is left out by *PAINT-CULL*."
  (or (null *paint-cull*)
      (multiple-value-bind (x0 y0 x1 y1) (box-hit-extent box)
        (let ((cull *paint-cull*))
          (and (>= (- (+ x x0) *ink-room*) (svref cull 0))
               (>= (- (+ y y0) *ink-room*) (svref cull 1))
               (<= (+ x x1 *ink-room*) (svref cull 2))
               (<= (+ y y1 *ink-room*) (svref cull 3)))))))

(defun paint-child-kept (child x y phase)
  ;; (kept with where the child is: X, Y are those of its container)
  (let* ((cx (+ x (box-x child))) (cy (+ y (box-y child)))
         (kept (and *reuse-paint* (getf (box-plist child) :paint-kept)))
         (entry (and kept (eql (svref kept 0) *box-styles-generation*)
                     (= (svref kept 1) cx) (= (svref kept 2) cy)
                     (getf (svref kept 3) phase))))
    (progn
      (if entry
          (destructuring-bind (items . outlines) entry
            (loop for item across items do (vector-push-extend item *items*))
            (dolist (outline (reverse outlines)) (push outline *outlines*)))
          (let ((start (fill-pointer *items*))
                (outlines *outlines*)
                (uncacheable nil))
            ;; (an indeterminate progress bar moves: not kept either)
            (let ((progress nil))
              (let ((*uncacheable* nil) (*painted-indeterminate-progress* nil))
                (paint-child child x y phase)
                (setf uncacheable *uncacheable* progress *painted-indeterminate-progress*))
              (when progress
                (setf *painted-indeterminate-progress* t uncacheable t))
              (when uncacheable
                (setf *uncacheable* t)))
            (if (or uncacheable (not (inside-cull-p child cx cy)))
                (remf (box-plist child) :paint-kept)
                (let ((kept (getf (box-plist child) :paint-kept)))
                  (unless (and kept (eql (svref kept 0) *box-styles-generation*)
                               (= (svref kept 1) cx) (= (svref kept 2) cy))
                    (setf kept (vector *box-styles-generation* cx cy '())
                          (getf (box-plist child) :paint-kept) kept))
                  (setf (getf (svref kept 3) phase)
                        (cons (subseq *items* start) (ldiff *outlines* outlines))))))))))

(defun paint-child (child x y phase)
  "CHILD is a box in the coordinates whose origin is at X, Y."
  (cond
    ((layered-box-p child))            ; a layer of the stacking context
    ((and *paint-cull* (box-style child)
          (not (member (box-kind child) '(:text :br :marker :inline)))
          (not (inline-level-p child))
          (box-culled-p child (+ x (box-x child)) (+ y (box-y child)))))
    ((member (box-kind child) '(:text :br)))
    ((eq (box-kind child) :marker)
     (when (and (eq phase :inline) (not (getf (box-plist child) :inside)))
       (paint-marker child (+ x (box-x child)) (+ y (box-y child)))))
    ((eq (box-kind child) :inline)
     ;; boxes inside an inline box share its container's coordinates
     (dolist (grandchild (box-children child))
       (paint-child grandchild x y phase)))
    ((eq (box-kind child) :ruby-text)
     ;; the annotation of a ruby box
     (when (eq phase :inline)
       (paint-lines child (+ x (box-x child)) (+ y (box-y child)))))
    ((inline-level-p child))           ; atomic inlines are painted with their line
    ((not (eq (sref (box-style child) +float+) :none))
     (when (eq phase :floats)
       (paint-atomic child (+ x (box-x child)) (+ y (box-y child)))))
    ((atomic-paint-p child)
     (when (eq phase :backgrounds)
       (paint-atomic child (+ x (box-x child)) (+ y (box-y child)))))
    (t
     (let ((cx (+ x (box-x child))) (cy (+ y (box-y child))))
       (when (eq phase :backgrounds)
         (paint-box-decorations child cx cy))
       (paint-contents child cx cy phase)
       (when (and (eq phase :backgrounds) (getf (box-plist child) :collapsed-borders))
         (paint-collapsed-borders child cx cy))))))

(defun inline-depth (box)
  "The number of inline boxes around the inline box BOX."
  (let ((depth 0))
    (do ((b (box-parent box) (box-parent b)))
        ((or (null b) (not (eq (box-kind b) :inline))) depth)
      (incf depth))))

(defun paint-lines (box x y &optional layer)
  "Paint the lines of BOX (border box at X, Y): the fragments that the
inline box LAYER paints, or with LAYER NIL those that BOX paints."
  (dolist (line (box-lines box))
   (unless (culled-p (+ x (line-x line)) (+ y (line-y line))
                     (+ x (line-x line) (line-width line)) (+ y (line-y line) (line-height line)))
    ;; backgrounds and borders of inline boxes first, then text and atomics.
    ;; The line lists an inner box before the box around it: paint the
    ;; outer boxes first, so that an inner background shows over theirs.
    (let ((inlines '()))
      (dolist (frag (line-fragments line))
        (when (and (eq (frag-kind frag) :inline) (eq (fragment-layer frag) layer))
          (push (cons (inline-depth (frag-box frag)) frag) inlines)))
      (dolist (entry (stable-sort (nreverse inlines) #'< :key #'car))
        (paint-inline-fragment (cdr entry) x y)))
    (dolist (frag (line-fragments line))
      (case (and (eq (fragment-layer frag) layer) (frag-kind frag))
        (:text (if (and (eq (box-kind (frag-box frag)) :marker)
                        (getf (box-plist (frag-box frag)) :symbol))
                   (paint-inside-symbol-marker frag x y)
                   (paint-text-fragment frag x y)))
        (:atomic
         (let ((atomic (frag-box frag)))
           (unless (layered-box-p atomic)
             (paint-atomic atomic (+ x (box-x atomic)) (+ y (box-y atomic)))))))))))

(defun paint-inline-fragment (frag ox oy)
  (let* ((box (frag-box frag))
         (style (box-style box)))
    (when (and style (visible-p style) (box-node box))
      (let ((x (+ ox (frag-x frag))) (y (+ oy (frag-y frag)))
            (w (frag-width frag)) (h (frag-height frag)))
        (paint-background style x y w h)
        (note-outline style x y w h)
        (let ((top (box-border-top box)) (bottom (box-border-bottom box))
              (left (if (frag-first-p frag) (box-border-left box) 0d0))
              (right (if (frag-last-p frag) (box-border-right box) 0d0)))
          (when (or (plusp top) (plusp bottom) (plusp left) (plusp right))
            (emit :border x y w h (list top right bottom left)
                  (border-colors style)
                  (list (sref style +border-top-style+) (sref style +border-right-style+)
                        (sref style +border-bottom-style+) (sref style +border-left-style+)))))))))

;;; ---- the document

(defun canvas-background (viewport)
  "The background of the canvas: that of the root element, or of body
when the root has none.  Returns the color and the box it came from."
  (let ((root (first (box-children viewport))))
    (when root
      (flet ((has-background (box)
               (let ((style (box-style box)))
                 (or (not (transparent-p (used-color style +background-color+)))
                     (not (equal (sref style +background-image+) '(:none)))))))
        (cond ((has-background root) (values (box-style root) root))
              (t
               (let ((body (find-if (lambda (b)
                                      (let ((node (box-node b)))
                                        (and (clairn/dom:element-p node)
                                             (string= (clairn/dom:element-local-name node)
                                                      "body"))))
                                    (box-children root))))
                 (and body (has-background body) (values (box-style body) body)))))))))

(defun paint-document (viewport)
  "The display list of the page whose box tree is VIEWPORT."
  (let ((*items* (make-array 256 :adjustable t :fill-pointer 0))
        (*propagated* nil)
        (*paint-cull* nil)               ; (a frame's page within a page)
        (root (first (box-children viewport))))
    (when root
      (multiple-value-bind (style box) (canvas-background viewport)
        (when style
          (setf *propagated* box)
          (paint-background style 0d0 0d0
                            (max (box-width viewport) (box-scroll-width viewport))
                            (max (box-height viewport) (box-scroll-height viewport)))))
      (paint-atomic viewport 0d0 0d0)
      (paint-top-layer viewport))
    (coerce *items* 'simple-vector)))

(defun paint-box-image (box)
  "The display list of BOX and what is in it alone, where they are on the
page (the picture of a dragged element; not the positioned boxes in it
that are painted with a stacking context around it)."
  (let ((*items* (make-array 64 :adjustable t :fill-pointer 0))
        (*propagated* nil)
        (*paint-cull* nil)
        (*reuse-paint* nil))
    (multiple-value-bind (x y) (box-absolute-position box)
      (paint-atomic box x y))
    (coerce *items* 'simple-vector)))

(defun paint-top-layer (viewport)
  "Paint the boxes of the top layer (modal dialogs and their ::backdrop,
children of the viewport after the root) over everything else, in order,
whatever the stacking contexts around their elements."
  (dolist (box (rest (box-children viewport)))
    (when (getf (box-plist box) :top-layer)
      (paint-atomic box (box-x box) (box-y box)))))

;;; ---- drawing a display list on a canvas

(defun resolved-gradient-stops (gradient style-color &optional line-length)
  "The stops of GRADIENT as (position r g b a) with positions 0..1 of the
gradient line, mixed as the gradient says (EXPAND-GRADIENT-STOPS).
LINE-LENGTH: its length in px, for the stops at lengths."
  (let* ((stops (gradient-stops gradient))
         (n (length stops))
         (positions (make-array n :initial-element nil))
         (hint-p (map 'vector (lambda (stop) (eq (car stop) :hint)) stops)))
    (loop for stop in stops
          for i from 0
          do (let ((p (cdr stop)))
               (setf (aref positions i)
                     (cond ((pct-p p) (/ (pct-value p) 100d0))
                           ((not (and line-length (plusp line-length))) nil)
                           ((or (realp p) (calc-p p))
                            (let ((px (resolve-lp p line-length nil)))
                              (and px (/ px line-length))))
                           (t nil)))))
    (when (plusp n)
      (unless (aref positions 0) (setf (aref positions 0) 0d0))
      ;; a stop (or a hint) before the one before it is at that one's position
      (let ((before (aref positions 0)))
        (loop for i from 1 below n
              do (let ((p (aref positions i)))
                   (when p
                     (when (< p before) (setf (aref positions i) before))
                     (setf before (aref positions i))))))
      (unless (aref positions (1- n))
        (setf (aref positions (1- n)) (max 1d0 (or (find-if #'identity positions :from-end t)
                                                   1d0))))
      ;; fill the gaps evenly between the color stops (not the hints)
      (let ((i 0))
        (loop while (< i n)
              do (if (aref positions i)
                     (incf i)
                     (let ((j i))
                       (loop while (null (aref positions j)) do (incf j))
                       (let* ((from (aref positions (1- i))) (to (aref positions j))
                              (between (loop for k from i below j
                                             unless (aref hint-p k) collect k))
                              (count (1+ (length between))))
                         (loop for k in between
                               for m from 1
                               do (setf (aref positions k) (+ from (* (- to from) (/ m count)))))
                         (setf i j)))))))
    (expand-gradient-stops
     (loop for stop in stops
           for i from 0
           collect (if (aref hint-p i)
                       (list :hint (aref positions i))
                       (let ((c (if (color-p (car stop)) (car stop) style-color)))
                         (list (aref positions i) (color-r c) (color-g c) (color-b c)
                               (color-a c)))))
     (gradient-interpolation gradient))))

(defun scaled-point (scales x y)
  "The canvas point X, Y as the open :scale items SCALES place it."
  (dolist (scale scales (values x y))
    (destructuring-bind (ox oy sx sy) scale
      (setf x (+ ox (* sx (- x ox)))
            y (+ oy (* sy (- y oy)))))))

(defun scaled-item (item scales dx dy)
  "A copy of the display list ITEM as the open :scale items SCALES draw
it: its rectangle, and what else of it has a size (the font of text, radii,
border widths).  The coordinates of items are those of the page: DX, DY is
where the page is on the canvas."
  (let ((new (copy-seq item)) (sx 1d0) (sy 1d0))
    (dolist (scale scales)
      (setf sx (* sx (third scale)) sy (* sy (fourth scale))))
    (flet ((place (x y)                 ; page coordinates -> page coordinates
             (multiple-value-bind (cx cy) (scaled-point scales (+ dx x) (+ dy y))
               (values (- cx dx) (- cy dy))))
           (radii (list) (and list (mapcar (lambda (r) (* r sx)) list)))
           (inner (rect)                ; (x y w h radii)
             (and rect
                  (multiple-value-bind (x y)
                      (scaled-point scales (+ dx (first rect)) (+ dy (second rect)))
                    (list (- x dx) (- y dy) (* sx (third rect)) (* sy (fourth rect))
                          (and (fifth rect) (mapcar (lambda (r) (* r sx)) (fifth rect))))))))
      (multiple-value-bind (x y) (place (svref item 1) (svref item 2))
        (setf (svref new 1) x (svref new 2) y
              (svref new 3) (* sx (svref item 3))
              (svref new 4) (* sy (svref item 4))))
      (case (svref item 0)
        (:text
         (let ((font (svref item 8)))
           (setf (svref new 8)
                 (clairn/platform:open-font (clairn/platform:font-families font)
                                            (* sy (clairn/platform:font-size font))
                                            (clairn/platform:font-weight font)
                                            (clairn/platform:font-italic font)))
           (setf (svref new 10) (nth-value 1 (place (svref item 1) (svref item 10))))
           (when (> (length item) 11)
             (setf (svref new 11) (* sx (svref item 11))))))
        (:layer (setf (svref new 5) (radii (svref item 5))))
        (:rrect (setf (svref new 6) (radii (svref item 6))))
        (:ring (setf (svref new 6) (radii (svref item 6))
                     (svref new 7) (inner (svref item 7))))
        (:shadow (setf (svref new 6) (radii (svref item 6))
                       (svref new 7) (* sx (svref item 7))
                       (svref new 8) (inner (svref item 8))))
        (:border
         ;; (a border that is there stays visible: a hairline is one px)
         (setf (svref new 5)
               (mapcar (lambda (w) (if (plusp w) (max 1d0 (* sx w)) w)) (svref item 5)))
         (when (> (length item) 8)
           (setf (svref new 8) (radii (svref item 8)))))))
    new))

(defun draw-spaced-text (canvas font text start end x baseline color spacing)
  "Draw TEXT[START,END) a character at a time, SPACING px after each: where
the layout puts them (kerned as without the spacing; not in ligatures)."
  (loop for (from . to) in (text-clusters text start end)
        do (clairn/platform:canvas-draw-text
            canvas font text from to
            (+ x (if (= from start)
                     0d0
                     (+ (clairn/platform:text-width font text start from)
                        (* spacing (- from start)))))
            baseline (color-r color) (color-g color) (color-b color) (color-a color))))

(defun render-display-list (items canvas &rest args)
  "Draw the display list ITEMS on CANVAS, the page scrolled by SCROLL-X,
SCROLL-Y and its top left corner at ORIGIN-X, ORIGIN-Y of the canvas.
ZOOM: canvas px per px of the page (the zoom of the page)."
  (clairn/stages:with-stage (:render)
    (apply #'render-display-list-1 items canvas args)))

(defun render-display-list-1 (items canvas &key (scroll-x 0d0) (scroll-y 0d0)
                                             (origin-x 0d0) (origin-y 0d0) (zoom 1d0) bounds)
  ;; BOUNDS: NIL, or the rectangle (x0 y0 x1 y1, canvas px) that the canvas
  ;; is clipped to: the items outside it are skipped (as those outside a
  ;; :clip).  (At a zoom of 1 only.)
  (if (= zoom 1)
      (let ((dx (- origin-x scroll-x)) (dy (- origin-y scroll-y)))
        (render-items items 0 (length items) canvas dx dy dx dy origin-x origin-y 0 1d0 bounds))
      ;; (RENDER-ITEMS multiplies the canvas coordinates by ZOOM)
      (let* ((zoom (coerce zoom 'double-float))
             (ox (/ origin-x zoom)) (oy (/ origin-y zoom))
             (dx (- ox scroll-x)) (dy (- oy scroll-y)))
        (render-items items 0 (length items) canvas dx dy dx dy ox oy 0 zoom))))

(defun matching-end (items start)
  "The index of the :untransform that ends the :transform at START."
  (let ((depth 0))
    (loop for i from start below (length items)
          do (case (svref (svref items i) 0)
               (:transform (incf depth))
               (:untransform (decf depth) (when (zerop depth) (return i))))
          finally (return (length items)))))

(defun scales-matrix (scales)
  "The matrix a b c d e f of the open :scale items SCALES (innermost first)."
  (let ((a 1d0) (d 1d0) (e 0d0) (f 0d0))
    ;; each maps x to ox + sx (x - ox); the outer ones act after the inner
    (dolist (scale scales)
      (destructuring-bind (ox oy sx sy) scale
        (setf a (* sx a) e (+ (* sx e) (* ox (- 1 sx)))
              d (* sy d) f (+ (* sy f) (* oy (- 1 sy))))))
    (values a 0d0 0d0 d e f)))

(defvar *cull-clipped* t
  "Whether RENDER-ITEMS skips the items outside the :clip items open (NIL:
it draws them, and the canvas leaves them out).")

(defvar *culled-items* 0 "The number of items that RENDER-ITEMS skipped so.")

(defun render-items (items start end canvas dx dy scroll-dx scroll-dy fixed-dx fixed-dy
                     fixed-depth &optional (zoom 1d0) bounds)
  "Draw ITEMS from START below END on CANVAS: an item's page coordinates
plus DX, DY are canvas coordinates.  Those are SCROLL-DX, SCROLL-DY for
the items that scroll with the page and FIXED-DX, FIXED-DY for those of
fixed boxes (FIXED-DEPTH: how many :fixed are open at START).  ZOOM: the
canvas coordinates are then multiplied by it (a group drawn larger, to
be transformed).  BOUNDS: NIL, or x0 y0 x1 y1 (a list) that the canvas is
clipped to."
  (let ((width (clairn/platform:canvas-width canvas))
        (height (clairn/platform:canvas-height canvas))
        (origins '())            ; what was outside the :origin items open
        ;; (ox oy sx sy) of the :scale items open, innermost first
        (scales (if (= zoom 1) '() (list (list 0d0 0d0 zoom zoom))))
        (scrolls '())            ; what was outside the :scroll items open
        ;; the bounds of the :clip items open (and of the canvas): nothing
        ;; is drawn outside them
        (cx0 0d0) (cy0 0d0)
        (cx1 (coerce (clairn/platform:canvas-width canvas) 'double-float))
        (cy1 (coerce (clairn/platform:canvas-height canvas) 'double-float))
        (clips '())              ; the bounds outside the :clip items open
        (index start))
    (declare (double-float dx dy cx0 cy0 cx1 cy1))
    (when bounds
      (destructuring-bind (x0 y0 x1 y1) bounds
        (setf cx0 (max cx0 (coerce x0 'double-float)) cy0 (max cy0 (coerce y0 'double-float))
              cx1 (min cx1 (coerce x1 'double-float)) cy1 (min cy1 (coerce y1 'double-float)))))
    (loop while (< index end)
          do (let* ((item (svref items index))
                    (kind (svref item 0)))
               (incf index)
               (when (eq kind :scrollbar)
                 (setf item (scrollbar-item item)
                       kind (if item :rrect :none)))
               (case kind
                 (:none)
                 ;; the content of a scroll layer: moved by where its box is
                 ;; scrolled now
                 (:scroll
                  (push (list dx dy scroll-dx scroll-dy) scrolls)
                  (multiple-value-bind (sx sy) (box-scroll-offset (svref item 5))
                    (decf dx sx) (decf dy sy) (decf scroll-dx sx) (decf scroll-dy sy)))
                 (:unscroll
                  (let ((saved (pop scrolls)))
                    (when saved
                      (destructuring-bind (x y sx sy) saved
                        (setf dx x dy y scroll-dx sx scroll-dy sy)))))
                 (:fixed (when (zerop fixed-depth) (setf dx fixed-dx dy fixed-dy))
                  (incf fixed-depth))
                 (:unfixed (decf fixed-depth)
                  (when (zerop fixed-depth)
                    (setf dx scroll-dx dy scroll-dy)))
                 (:unclip (clairn/platform:canvas-pop-clip canvas)
                  (let ((saved (pop clips)))
                    (when saved
                      (setf cx0 (svref saved 0) cy0 (svref saved 1)
                            cx1 (svref saved 2) cy1 (svref saved 3)))))
                 (:unlayer (clairn/platform:canvas-pop-layer canvas))
                 (:unscale (pop scales))
                 (:untransform)
                 ;; the display list of a frame: its coordinates start at
                 ;; the content box of the iframe
                 (:origin
                  (push (list dx dy scroll-dx scroll-dy fixed-dx fixed-dy fixed-depth) origins)
                  ;; (its fixed boxes stay in its viewport, the rest scrolls)
                  (setf fixed-dx (+ dx (svref item 1)) fixed-dy (+ dy (svref item 2))
                        scroll-dx (- fixed-dx (svref item 3)) scroll-dy (- fixed-dy (svref item 4))
                        dx scroll-dx dy scroll-dy fixed-depth 0))
                 (:unorigin (let ((saved (pop origins)))
                              (when saved
                                (destructuring-bind (x y sx sy fx fy depth) saved
                                  (setf dx x dy y scroll-dx sx scroll-dy sy
                                        fixed-dx fx fixed-dy fy fixed-depth depth)))))
                 (:scale
                  ;; (the point that stays in place is itself inside the
                  ;; scales around it)
                  (multiple-value-bind (ox oy)
                      (scaled-point scales (+ dx (svref item 1)) (+ dy (svref item 2)))
                    (push (list ox oy (svref item 3) (svref item 4)) scales)))
                 (:transform
                  ;; the items up to the matching :untransform, drawn
                  ;; through the matrix (and the scales around it)
                  (let ((last (min end (matching-end items (1- index)))))
                    (destructuring-bind (a b c d ox oy) (coerce (subseq item 5 11) 'list)
                      (let* ((ox (+ dx ox)) (oy (+ dy oy))
                             (e (- ox (* a ox) (* c oy))) (f (- oy (* b ox) (* d oy)))
                             (dx dx) (dy dy) (scroll-dx scroll-dx) (scroll-dy scroll-dy)
                             (fixed-dx fixed-dx) (fixed-dy fixed-dy)
                             (depth fixed-depth) (first index))
                        (multiple-value-bind (sa sb sc sd se sf) (scales-matrix scales)
                          (declare (ignore sb sc))
                          (clairn/platform:canvas-draw-transformed
                           canvas
                           (* sa a) (* sd b) (* sa c) (* sd d)
                           (+ (* sa e) se) (+ (* sd f) sf)
                           (+ dx (svref item 1)) (+ dy (svref item 2))
                           (svref item 3) (svref item 4)
                           (lambda (target tx ty &optional (zoom 1d0))
                             (render-items items first last target
                                           (+ dx tx) (+ dy ty) (+ scroll-dx tx) (+ scroll-dy ty)
                                           (+ fixed-dx tx) (+ fixed-dy ty) depth zoom))
                           (let ((h (and (> (length item) 11) (svref item 11))))
                             ;; (the page's matrix, moved by dx dy and scaled)
                             (when h
                               (h3-mul (vector sa 0d0 se 0d0 sd sf 0d0 0d0 1d0)
                                       (h3-mul (vector 1d0 0d0 dx 0d0 1d0 dy 0d0 0d0 1d0)
                                               (h3-mul h (vector 1d0 0d0 (- dx) 0d0 1d0 (- dy)
                                                                 0d0 0d0 1d0))))))))))
                    (setf index (1+ last))))
                 (t
                  (when scales (setf item (scaled-item item scales dx dy)))
                  (let ((x (+ dx (svref item 1))) (y (+ dy (svref item 2)))
                        (w (svref item 3)) (h (svref item 4)))
                    (cond
                      ((eq kind :clip)
                       (clairn/platform:canvas-push-clip canvas x y w h)
                       (push (vector cx0 cy0 cx1 cy1) clips)
                       (setf cx0 (max cx0 (coerce x 'double-float))
                             cy0 (max cy0 (coerce y 'double-float))
                             cx1 (min cx1 (coerce (+ x w) 'double-float))
                             cy1 (min cy1 (coerce (+ y h) 'double-float))))
                      ((eq kind :layer)
                       (let ((mask (and (> (length item) 7) (svref item 7))))
                         (clairn/platform:canvas-push-layer
                          canvas x y w h (svref item 5) (svref item 6)
                          (and mask (canvas-mask mask x y w h)))))
                      ;; nothing to draw outside the canvas
                      ((let ((margin (if (eq kind :shadow) (* 2 (svref item 7)) 0d0)))
                         (or (> (- y margin) height) (< (+ y h margin) 0)
                             (> (- x margin) width) (< (+ x w margin) 0))))
                      ;; nor outside the clips (with a margin: what is drawn
                      ;; may go past the rectangle of the item, the glyphs
                      ;; of a text past its line)
                      ((and *cull-clipped*
                            (let ((margin (+ 1d0 (case kind
                                              (:shadow (* 2 (svref item 7)))
                                              ((:rect :rrect :image :ring :border) 0d0)
                                              (t (max 0d0 h))))))
                              (when (or (> (- y margin) cy1) (< (+ y h margin) cy0)
                                        (> (- x margin) cx1) (< (+ x w margin) cx0))
                                (incf *culled-items*)
                                t))))
                      (t
                       (ecase kind
                         (:rect
                          (let ((c (svref item 5)))
                            (clairn/platform:canvas-fill-rect
                             canvas x y w h (color-r c) (color-g c) (color-b c) (color-a c))))
                         (:text
                          (let ((c (svref item 9)))
                            (when (color-p c)
                              (if (> (length item) 11)
                                  (draw-spaced-text
                                   canvas (svref item 8) (svref item 5) (svref item 6)
                                   (svref item 7) x (+ dy (svref item 10)) c (svref item 11))
                                  (clairn/platform:canvas-draw-text
                                   canvas (svref item 8) (svref item 5) (svref item 6)
                                   (svref item 7) x (+ dy (svref item 10))
                                   (color-r c) (color-g c) (color-b c) (color-a c))))))
                         (:image
                          (clairn/platform:canvas-draw-image canvas (svref item 5) x y w h))
                         (:rrect
                          (let ((c (svref item 5)))
                            (clairn/platform:canvas-fill-rounded-rect
                             canvas x y w h (svref item 6)
                             (color-r c) (color-g c) (color-b c) (color-a c))))
                         (:ring
                          (let ((c (svref item 5)) (inner (svref item 7)))
                            (when (plusp (color-a c))
                              (clairn/platform:canvas-fill-rounded-rect
                               canvas x y w h (svref item 6)
                               (color-r c) (color-g c) (color-b c) (color-a c) 0d0
                               (list (+ dx (first inner)) (+ dy (second inner))
                                     (third inner) (fourth inner) (fifth inner))))))
                         (:shadow
                          (let ((c (svref item 5)) (inner (svref item 8))
                                (blur (svref item 7)))
                            (clairn/platform:canvas-fill-rounded-rect
                             canvas x y w h (svref item 6)
                             (color-r c) (color-g c) (color-b c) (color-a c)
                             (max blur 0.01d0)
                             (list (+ dx (first inner)) (+ dy (second inner))
                                   (third inner) (fourth inner) (fifth inner)))))
                         (:mask
                          (let ((c (svref item 6)))
                            (clairn/platform:canvas-fill-mask
                             canvas (svref item 5) x y w h
                             (color-r c) (color-g c) (color-b c) (color-a c))))
                         (:gradient
                          (clairn/platform:canvas-fill-gradient-tiles
                           canvas x y w h (canvas-tiles (svref item 5) x y w h)))
                         (:border
                          (render-border canvas x y w h (svref item 5) (svref item 6)
                                         (svref item 7)
                                         (and (> (length item) 8) (svref item 8))))))))))))
    canvas))

;;; ---- what the items of a display list cover
;;;
;;; A window that keeps the pixels of the last frame draws again only the
;;; parts that changed (CLAIRN/BROWSER::BROWSER-DRAW): the items that draw
;;; something are listed, each with where it is drawn and what it covers;
;;; the items of the frame before and after that differ give the damage.

(defun item-value-equal (a b)
  "True when the values A and B of display items draw the same."
  (or (eq a b)
      (typecase a
        (number (and (numberp b) (= a b)))
        (string (and (stringp b) (string= a b)))
        (cons (and (consp b)
                   (loop (cond ((and (null a) (null b)) (return t))
                               ((or (atom a) (atom b)) (return (item-value-equal a b)))
                               ((not (item-value-equal (car a) (car b))) (return nil)))
                         (setf a (cdr a) b (cdr b)))))
        (simple-vector (and (simple-vector-p b) (= (length a) (length b))
                            (every #'item-value-equal a b)))
        (t (and (color-p a) (color-p b) (equalp a b))))))

(defun extent-equal (a b)
  "True when the extents A and B (see DISPLAY-LIST-EXTENTS) draw the same."
  (and (not (svref a 0)) (not (svref b 0))
       (loop for i from 2 below 12 always (= (svref a i) (svref b i)))
       (item-value-equal (svref a 1) (svref b 1))))

(defun display-list-extents (items &key (scroll-x 0d0) (scroll-y 0d0)
                                        (origin-x 0d0) (origin-y 0d0) (zoom 1d0)
                                        (width 0) (height 0))
  "The items of ITEMS that draw something, as RENDER-DISPLAY-LIST draws them
\(the same keys) on a canvas of WIDTH x HEIGHT: a vector of extents, each a
vector (always-new item dx dy clip-x0 clip-y0 clip-x1 clip-y1 x0 y0 x1 y1):
the item (a :scrollbar: the thumb it draws now), the offset and the clip
it is drawn with, and the rectangle (canvas px) outside which it draws
nothing.  ALWAYS-NEW: what it draws may change by itself (an image).
NIL when that cannot be told: a zoom, a transform or a scale."
  (unless (= zoom 1) (return-from display-list-extents nil))
  (let* ((dx (coerce (- origin-x scroll-x) 'double-float))
         (dy (coerce (- origin-y scroll-y) 'double-float))
         (scroll-dx dx) (scroll-dy dy) (fixed-dx dx) (fixed-dy dy) (fixed-depth 0)
         (scrolls '()) (clips '())
         (origins '())                  ; what was outside the :origin items open
         (cx0 0d0) (cy0 0d0)
         (cx1 (coerce width 'double-float)) (cy1 (coerce height 'double-float))
         (out (make-array 64 :adjustable t :fill-pointer 0)))
    (declare (double-float dx dy scroll-dx scroll-dy fixed-dx fixed-dy cx0 cy0 cx1 cy1)
             (fixnum fixed-depth))
    (flet ((note (item new x y w h margin)
             (let ((x0 (max cx0 (- x margin))) (y0 (max cy0 (- y margin)))
                   (x1 (min cx1 (+ x w margin))) (y1 (min cy1 (+ y h margin))))
               (when (and (< x0 x1) (< y0 y1))
                 (vector-push-extend (vector new item dx dy cx0 cy0 cx1 cy1 x0 y0 x1 y1) out))))
           (clip (x y w h)
             (push (vector cx0 cy0 cx1 cy1) clips)
             (setf cx0 (max cx0 (coerce x 'double-float)) cy0 (max cy0 (coerce y 'double-float))
                   cx1 (min cx1 (coerce (+ x w) 'double-float))
                   cy1 (min cy1 (coerce (+ y h) 'double-float))))
           (unclip ()
             (let ((saved (pop clips)))
               (when saved
                 (setf cx0 (svref saved 0) cy0 (svref saved 1)
                       cx1 (svref saved 2) cy1 (svref saved 3))))))
      (loop for item across items
            do (let ((kind (svref item 0)))
                 (when (eq kind :scrollbar)
                   (setf item (scrollbar-item item)
                         kind (if item :rrect :none)))
                 (case kind
                   ((:none :untransform))
                   ((:transform :scale :unscale)
                    (return-from display-list-extents nil))
                   ;; the display list of a frame or a native element: moved
                   ;; as RENDER-DISPLAY-LIST moves it
                   (:origin
                    (push (list dx dy scroll-dx scroll-dy fixed-dx fixed-dy fixed-depth) origins)
                    (setf fixed-dx (+ dx (svref item 1)) fixed-dy (+ dy (svref item 2))
                          scroll-dx (- fixed-dx (svref item 3)) scroll-dy (- fixed-dy (svref item 4))
                          dx scroll-dx dy scroll-dy fixed-depth 0))
                   (:unorigin
                    (let ((saved (pop origins)))
                      (when saved
                        (destructuring-bind (x y sx sy fx fy depth) saved
                          (setf dx x dy y scroll-dx sx scroll-dy sy
                                fixed-dx fx fixed-dy fy fixed-depth depth)))))
                   (:scroll
                    (push (list dx dy scroll-dx scroll-dy) scrolls)
                    (multiple-value-bind (sx sy) (box-scroll-offset (svref item 5))
                      (decf dx sx) (decf dy sy) (decf scroll-dx sx) (decf scroll-dy sy)))
                   (:unscroll
                    (let ((saved (pop scrolls)))
                      (when saved
                        (destructuring-bind (x y sx sy) saved
                          (setf dx x dy y scroll-dx sx scroll-dy sy)))))
                   (:fixed (when (zerop fixed-depth) (setf dx fixed-dx dy fixed-dy))
                    (incf fixed-depth))
                   (:unfixed (decf fixed-depth)
                    (when (zerop fixed-depth) (setf dx scroll-dx dy scroll-dy)))
                   ((:unclip :unlayer) (unclip))
                   (t
                    (let ((x (+ dx (svref item 1))) (y (+ dy (svref item 2)))
                          (w (svref item 3)) (h (svref item 4)))
                      (case kind
                        (:clip (clip x y w h))
                        ;; (what is in a layer is drawn through it: the layer
                        ;; is an extent too, and it clips; a mask may change)
                        (:layer (note item (and (> (length item) 7) (svref item 7) t)
                                      x y w h 1d0)
                                (clip x y w h))
                        (t
                         (note item (and (member kind '(:image :mask)) t) x y w h
                               (+ 1d0 (case kind
                                        (:shadow (* 2 (svref item 7)))
                                        ((:rect :rrect :image :ring :border) 0d0)
                                        (t (max 0d0 h))))))))))))
      (coerce out 'simple-vector))))

(defun extents-damage (old new)
  "The rectangles (x0 y0 x1 y1, canvas px) where the extents NEW (see
DISPLAY-LIST-EXTENTS) draw otherwise than OLD: those of the extents that
are not in both, after the first ones and before the last ones that are."
  (let* ((n (length old)) (m (length new))
         (prefix (or (loop for i from 0 below (min n m)
                           unless (extent-equal (svref old i) (svref new i)) return i)
                     (min n m)))
         (suffix (or (loop for k from 0 below (- (min n m) prefix)
                           unless (extent-equal (svref old (- n 1 k)) (svref new (- m 1 k)))
                             return k)
                     (- (min n m) prefix)))
         (rects '()))
    (flet ((add (extents start end)
             (loop for i from start below end
                   do (let ((e (svref extents i)))
                        (push (list (floor (svref e 8)) (floor (svref e 9))
                                    (ceiling (svref e 10)) (ceiling (svref e 11)))
                              rects)))))
      (add old prefix (- n suffix))
      (add new prefix (- m suffix)))
    rects))

(defun three-d-shade (color lighter)
  "COLOR a third of the full brightness lighter (LIGHTER) or darker, as
Chrome's Color::Light and Color::Dark: black becomes #545454 either way."
  (let* ((r (color-r color)) (g (color-g color)) (b (color-b color))
         (v (/ (max r g b) 255d0)))
    (if (zerop v)
        (make-color 84 84 84 (color-a color))
        (let ((m (if lighter
                     (/ (min 1d0 (+ v 0.33d0)) v)
                     (max 0d0 (/ (- v 0.33d0) v)))))
          (flet ((f (c) (min 255 (floor (* (/ c 255d0) m 255.99998d0)))))
            (make-color (f r) (f g) (f b) (color-a color)))))))

(defun three-d-colors (color)
  "The dark and the light color (two values) of an inset, outset, groove
or ridge border of COLOR, as Chrome draws them: a color near black is
first made lighter (the dark side) and a color near white is the light
side itself."
  (let ((r (color-r color)) (g (color-g color)) (b (color-b color)))
    (cond ((<= (+ (* r r) (* g g) (* b b)) (* 3 32 32))
           (let ((base (three-d-shade color t)))
             (values base (three-d-shade base t))))
          ((< (+ (* (- 255 r) (- 255 r)) (* (- 255 g) (- 255 g)) (* (- 255 b) (- 255 b)))
              (* 3 20 20))
           (values (three-d-shade color nil) color))
          (t (values (three-d-shade color nil) (three-d-shade color t))))))

(defun dash-intervals (length dash gap)
  "Where the dashes (or dots) of DASH px with gaps of about GAP px go along
a side LENGTH px long, as Chrome: a dash at each end and the gaps
stretched or shrunk to fit a whole number of dashes.  A list of (from
. to), or NIL when the side is too short for dashes (it is solid)."
  (when (and (plusp dash) (> length (* 2 dash)))
    (let* ((fewer (max 2 (floor (+ length gap) (+ dash gap))))
           (more (1+ fewer))
           (fewer-gap (/ (- length (* fewer dash)) (1- fewer)))
           (more-gap (/ (- length (* more dash)) (1- more)))
           (count (if (or (<= more-gap 0) (< (abs (- fewer-gap gap)) (abs (- more-gap gap))))
                      fewer
                      more))
           (gap (/ (- length (* count dash)) (1- count))))
      (loop for i below count
            for from = (* i (+ dash gap))
            collect (cons from (+ from dash))))))

(defun border-bands (style color width top-or-left &optional (length 0d0))
  "The bands of a border side of STYLE, COLOR and WIDTH, from the outer
edge in: a list of (from to color [dashes [round]]), depths in px, where
DASHES (from dash-intervals along the side, LENGTH px long) are the parts
drawn and ROUND makes them dots; NIL for a side not drawn."
  (cond ((or (not (plusp width)) (member style '(:none :hidden))
             (not (color-p color)) (not (plusp (color-a color))))
         nil)
        ((member style '(:dotted :dashed))
         ;; (as Chrome: a dash is twice as long as the side is wide, with
         ;; gaps as wide; below 3px three times, with gaps twice as wide;
         ;; a dot is round from 3px on)
         (let* ((dotted (eq style :dotted))
                (thin (< width 3))
                (dashes (dash-intervals length
                                        (cond (dotted width) (thin (* 3 width)) (t (* 2 width)))
                                        (cond (dotted width) (thin (* 2 width)) (t width)))))
           (if dashes
               (list (list 0d0 width color dashes (and dotted (not thin))))
               (list (list 0d0 width color)))))
        ((eq style :double)
         ;; two lines of (width + 1) / 3 px, rounded down; solid below 3px
         (let ((line (float (floor (+ width 1) 3) 1d0)))
           (if (< width 3)
               (list (list 0d0 width color))
               (list (list 0d0 line color) (list (- width line) width color)))))
        ((eq style :solid) (list (list 0d0 width color)))
        (t
         (multiple-value-bind (dark light) (three-d-colors color)
           (let ((outer-dark (if (member style '(:inset :groove)) top-or-left (not top-or-left))))
             (if (member style '(:inset :outset))
                 (list (list 0d0 width (if outer-dark dark light)))
                 (if (< width 2)
                     ;; a groove or a ridge too thin for two halves is solid
                     (list (list 0d0 width color))
                     ;; the half at the top and the left is the larger one
                     (let ((half (if top-or-left
                                     (fceiling (/ width 2))
                                     (ffloor (/ width 2)))))
                       (list (list 0d0 half (if outer-dark dark light))
                             (list half width (if outer-dark light dark)))))))))))

(defun half-color (color)
  (make-color (color-r color) (color-g color) (color-b color) (/ (color-a color) 2)))

(defun render-mitered-border (canvas x y w h widths bands)
  "The border sides of BANDS (top right bottom left, each from
border-bands) meeting at the corners on the diagonals, a px row or
column at a time: a pixel whose center is on a diagonal goes to the top
or the bottom, half and half with the side when the two are as wide.
The dashes of a dashed side are the parts of its rows along the side
that they cover; the dots of a dotted one are drawn round, whole."
  (destructuring-bind (top right bottom left) widths
    (labels ((fill-rect (c rx ry rw rh)
               (when (and (plusp rw) (plusp rh))
                 (clairn/platform:canvas-fill-rect canvas rx ry rw rh (color-r c) (color-g c)
                                                   (color-b c) (color-a c))))
             (fill-band (c dashes horizontal rx ry rw rh)
               ;; (the dashes are along the side from X or Y)
               (if (null dashes)
                   (fill-rect c rx ry rw rh)
                   (dolist (dash dashes)
                     (if horizontal
                         (let ((from (max rx (+ x (car dash)))) (to (min (+ rx rw) (+ x (cdr dash)))))
                           (fill-rect c from ry (- to from) rh))
                         (let ((from (max ry (+ y (car dash)))) (to (min (+ ry rh) (+ y (cdr dash)))))
                           (fill-rect c rx from rw (- to from)))))))
             (share (other own mid)
               ;; how far the top or the bottom (width OWN) stops short of
               ;; the corner with a side of width OTHER, MID px in
               (if (plusp own) (max 0d0 (fceiling (- (/ (* other mid) own) 0.5d0))) 0d0))
             (side-share (other own mid)
               ;; how far the left or the right side (width OWN) stops short
               ;; of the corner with the top or the bottom (width OTHER)
               (if (plusp own)
                   (min other (max 0d0 (+ (ffloor (- (/ (* other mid) own) 0.5d0)) 1d0)))
                   other)))
      (loop for side in '(:top :right :bottom :left)
            for side-bands in bands
            for width in widths
            do (dolist (band side-bands)
                 (destructuring-bind (from to color &optional dashes round) band
                   (if round
                       (dolist (dash dashes)
                         (let ((size (- (cdr dash) (car dash))))
                           (multiple-value-bind (dx dy)
                               (ecase side
                                 (:top (values (+ x (car dash)) y))
                                 (:bottom (values (+ x (car dash)) (- (+ y h) width)))
                                 (:left (values x (+ y (car dash))))
                                 (:right (values (- (+ x w) width) (+ y (car dash)))))
                             (let ((radius (/ size 2)))
                               (clairn/platform:canvas-fill-rounded-rect
                                canvas dx dy size size (list radius radius radius radius)
                                (color-r color) (color-g color) (color-b color) (color-a color))))))
                       (loop for d = from then (+ d 1d0)
                             while (< d to)
                             do (let* ((e (min to (+ d 1d0)))
                                       (mid (/ (+ d e) 2)))
                                  (ecase side
                                    (:top
                                     (let ((xs (+ x (share left width mid)))
                                           (xe (- (+ x w) (share right width mid))))
                                       (fill-band color dashes t xs (+ y d) (- xe xs) (- e d))))
                                    (:bottom
                                     (let ((xs (+ x (share left width mid)))
                                           (xe (- (+ x w) (share right width mid))))
                                       (fill-band color dashes t xs (- (+ y h) e) (- xe xs) (- e d))))
                                    ((:left :right)
                                     (let* ((cx (if (eq side :left) (+ x d) (- (+ x w) e)))
                                            (top-share (side-share top width mid))
                                            (bottom-share (side-share bottom width mid))
                                            (ys (+ y top-share))
                                            (ye (- (+ y h) bottom-share)))
                                       (fill-band color dashes nil cx ys (- e d) (- ye ys))
                                       ;; the pixels on the diagonals, half and half with
                                       ;; the top and the bottom
                                       (when (and (= top width) (plusp top-share))
                                         (fill-band (half-color color) dashes nil
                                                    cx (- ys 1d0) (- e d) 1d0))
                                       (when (and (= bottom width) (plusp bottom-share))
                                         (fill-band (half-color color) dashes nil
                                                    cx ye (- e d) 1d0))))))))))))))

(defun render-border (canvas x y w h widths colors styles &optional radii)
  (when radii
    (return-from render-border
      (render-rounded-dashed-border canvas x y w h widths (first colors) (first styles) radii)))
  (let ((bands (loop for style in styles for color in colors for width in widths
                     for top-or-left in '(t nil nil t)
                     for length in (list w h w h)
                     collect (border-bands style color width top-or-left length))))
    (if (let ((one (find-if #'identity bands)))
          ;; one solid color all around: the plain rectangles do.  (A side
          ;; that is not drawn but has a width, a transparent one, still
          ;; meets the others on the diagonals: a triangle made of borders)
          (every (lambda (b width)
                   (if (null b)
                       (not (plusp width))
                       (and (null (rest b))
                            (null (fourth (first b)))
                            (color-equal (third (first b)) (third (first one))))))
                 bands widths))
        (render-plain-border canvas x y w h widths bands)
        (render-mitered-border canvas x y w h widths bands))))

(defun render-plain-border (canvas x y w h widths bands)
  "The border sides, each of one solid band (BANDS from border-bands), as
rectangles: the top and the bottom take the corners."
  (destructuring-bind (top right bottom left) widths
    (destructuring-bind (bt br bb bl) bands
      (flet ((side (rx ry rw rh side-bands)
               (when (and (plusp rw) (plusp rh) side-bands)
                 (let ((c (third (first side-bands))))
                   (clairn/platform:canvas-fill-rect
                    canvas rx ry rw rh (color-r c) (color-g c) (color-b c) (color-a c))))))
        (side x y w top bt)
        (side x (- (+ y h) bottom) w bottom bb)
        (side x (+ y top) left (max 0d0 (- h top bottom)) bl)
        (side (- (+ x w) right) (+ y top) right (max 0d0 (- h top bottom)) br)))))

;;; ---- rounded dotted and dashed borders
;;;
;;; As Chrome: the dots or the dashes go along the line down the middle of
;;; the border, round the corners, as along one closed path that starts
;;; where the top side leaves the top-left corner and goes clockwise: a
;;; whole number of dashes and gaps, the gaps stretched or shrunk to fit.

(defun border-path-pieces (x y w h widths radii)
  "The border of the box X Y W H (WIDTHS and RADII: top right bottom left,
top-left top-right bottom-right bottom-left) as 8 pieces, clockwise from
where the top side leaves the top-left corner: the top, the top-right
corner, the right side, and so on.  A vector of (length corner . point):
LENGTH along the line down the middle, CORNER true for a curve, and POINT
a function of 0..1 that returns the point on the outer edge and the one
on the inner edge (4 values)."
  (destructuring-bind (top right bottom left) widths
    (let* ((limit (/ (min w h) 2d0))
           (corners
             (loop for k from 0 below 4
                   for radius in radii
                   for wh in (list top top bottom bottom)    ; the side across
                   for wv in (list left right right left)    ; the side up and down
                   for sx in '(1 -1 -1 1)                    ; inwards
                   for sy in '(1 1 -1 -1)
                   for ox in (list x (+ x w) (+ x w) x)      ; the corner of the box
                   for oy in (list y y (+ y h) (+ y h))
                   collect (let* ((r (max 0d0 (min (coerce radius 'double-float) limit)))
                                  (rix (max 0d0 (- r wv))) (riy (max 0d0 (- r wh))))
                             ;; the outer center and radius, the inner center
                             ;; and radii, the angle where the curve starts
                             (vector (+ ox (* sx r)) (+ oy (* sy r)) r
                                     (+ ox (* sx (+ wv rix))) (+ oy (* sy (+ wh riy)))
                                     rix riy (* (+ 2 k) (/ pi 2))))))
           (pieces '()))
      (labels ((corner-point (c u)
                 (let* ((angle (+ (svref c 7) (* u (/ pi 2))))
                        (cos (cos angle)) (sin (sin angle)))
                   (values (+ (svref c 0) (* (svref c 2) cos)) (+ (svref c 1) (* (svref c 2) sin))
                           (+ (svref c 3) (* (svref c 5) cos)) (+ (svref c 4) (* (svref c 6) sin)))))
               (corner-piece (c)
                 ;; (the middle line is about a quarter of a circle)
                 (push (list* (* (/ pi 2) (/ (+ (* 2 (svref c 2)) (svref c 5) (svref c 6)) 4))
                              t
                              (lambda (u) (corner-point c u)))
                       pieces))
               (straight-piece (a b)
                 (multiple-value-bind (ax ay aix aiy) (corner-point a 1d0)
                   (multiple-value-bind (bx by bix biy) (corner-point b 0d0)
                     (push (list* (sqrt (+ (expt (/ (- (+ bx bix) (+ ax aix)) 2) 2)
                                           (expt (/ (- (+ by biy) (+ ay aiy)) 2) 2)))
                                  nil
                                  (lambda (u)
                                    (values (+ ax (* u (- bx ax))) (+ ay (* u (- by ay)))
                                            (+ aix (* u (- bix aix))) (+ aiy (* u (- biy aiy))))))
                           pieces)))))
        (loop for k from 0 below 4
              for c = (nth k corners)
              for next = (nth (mod (1+ k) 4) corners)
              do (straight-piece c next)
                 (corner-piece next))
        (coerce (nreverse pieces) 'simple-vector)))))

(defun closed-dash-gap (length dash gap)
  "How many dashes of DASH px go round a closed path LENGTH px long, and
the gap between them (two values), as Chrome: the count that makes the
gaps nearest GAP.  0 when not one fits."
  (let* ((fewer (floor length (+ dash gap)))
         (more (1+ fewer))
         (more-gap (/ (- length (* more dash)) more)))
    (if (and (plusp fewer)
             (or (<= more-gap 0)
                 (< (abs (- (/ (- length (* fewer dash)) fewer) gap)) (abs (- more-gap gap)))))
        (values fewer (/ (- length (* fewer dash)) fewer))
        (if (plusp more-gap) (values more more-gap) (values 0 0d0)))))

(defun rounded-border-dashes (pieces widths style)
  "Where the dots or the dashes of the border of STYLE go along PIECES
\(from BORDER-PATH-PIECES): a list of (from to), distances along the line
down the middle, or of dot centers (round dots); and true when the dots
are round."
  (let* ((total (loop for p across pieces sum (first p)))
         (width (reduce #'max widths))
         (dotted (eq style :dotted))
         (thin (< width 3))
         (dash (cond (dotted width) (thin (* 3 width)) (t (* 2 width))))
         (gap (cond (dotted width) (thin (* 2 width)) (t width))))
    (multiple-value-bind (count gap) (closed-dash-gap total dash gap)
      (cond ((zerop count) (values (list (list 0d0 total)) nil))
            ((and dotted (not thin))
             ;; (a dot is centered where a dash would start)
             (values (loop for i below count collect (* i (+ dash gap))) t))
            (t
             (values (loop for i below count
                           for from = (* i (+ dash gap))
                           collect (list from (+ from dash)))
                     nil))))))

(defun border-path-samples (pieces from to)
  "The points (ox oy ix iy) of PIECES from FROM to TO along them: the ends
of the pieces between and enough points on the curves."
  (let ((samples '()) (start 0d0))
    (loop for p across pieces
          for length = (first p)
          for corner = (second p)
          for point = (cddr p)
          for end = (+ start length)
          do (when (and (<= start to) (<= from end))
               (let ((ta (if (plusp length) (max 0d0 (/ (- from start) length)) 0d0))
                     (tb (if (plusp length) (min 1d0 (/ (- to start) length)) 1d0))
                     (steps (if corner 16 1)))
                 (flet ((add (u)
                          (push (multiple-value-list (funcall point u)) samples)))
                   (add ta)
                   (loop for i from 1 below steps
                         for u = (/ i (float steps 1d0))
                         when (< ta u tb) do (add u))
                   (add tb))))
             (setf start end))
    (nreverse samples)))

(defun render-rounded-dashed-border (canvas x y w h widths color style radii)
  "The border of the box X Y W H with RADII, dotted or dashed (STYLE) in
COLOR all around: the dots and the dashes along the curves of the corners."
  (when (and (color-p color) (plusp (color-a color)))
    (let ((pieces (border-path-pieces x y w h widths radii))
          (r (color-r color)) (g (color-g color)) (b (color-b color)) (a (color-a color)))
      (flet ((near (p q) (< (abs (- p q)) 1d-6)))
        (multiple-value-bind (dashes round) (rounded-border-dashes pieces widths style)
          (if round
              ;; round dots as wide as the border, on the middle line
              (let* ((d (reduce #'max widths)) (radius (/ d 2)))
                (dolist (at dashes)
                  (destructuring-bind (ox oy ix iy) (first (border-path-samples pieces at at))
                    (clairn/platform:canvas-fill-rounded-rect
                     canvas (- (/ (+ ox ix) 2) radius) (- (/ (+ oy iy) 2) radius) d d
                     (list radius radius radius radius) r g b a))))
              (dolist (dash dashes)
                (let* ((samples (border-path-samples pieces (first dash) (second dash)))
                       (xs (loop for (ox nil ix) in samples nconc (list ox ix)))
                       (ys (loop for (nil oy nil iy) in samples nconc (list oy iy))))
                  (if (and (= (length (remove-duplicates xs :test #'near)) 2)
                           (= (length (remove-duplicates ys :test #'near)) 2))
                      ;; a dash on a straight part: a rectangle
                      (let ((x0 (reduce #'min xs)) (y0 (reduce #'min ys)))
                        (clairn/platform:canvas-fill-rect
                         canvas x0 y0 (- (reduce #'max xs) x0) (- (reduce #'max ys) y0)
                         r g b a))
                      (clairn/platform:canvas-fill-polygon
                       canvas
                       (nconc (loop for (ox oy) in samples nconc (list ox oy))
                              (loop for (nil nil ix iy) in (reverse samples)
                                    nconc (list ix iy)))
                       r g b a))))))))))
