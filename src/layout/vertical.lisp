;;;; Vertical writing modes (writing-mode: vertical-rl and vertical-lr).
;;;;
;;;; A box whose writing mode is vertical in a horizontal container (an
;;;; orthogonal flow root, or the root element) is laid out by the
;;;; horizontal layout on its logical coordinates: the styles of its
;;;; subtree are put on their logical sides (the block-start side on the
;;;; top, the inline-start side on the left, the width and the height
;;;; swapped) while it is laid out, and the geometry is then turned to the
;;;; physical sides.  In vertical-rl (and sideways-rl) the block axis runs
;;;; from right to left; in vertical-lr and sideways-lr from left to right.
;;;; The inline axis runs down, but up in sideways-lr.
;;;;
;;;; (A box of another writing mode inside such a subtree is laid out in the
;;;; mode of the subtree.)

(defpackage :clairn/layout/vertical
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:*viewport-height* #:*viewport-width* #:box #:box-baseline
                #:box-border-bottom #:box-border-left #:box-border-right #:box-border-top
                #:box-children #:box-container #:box-fragments #:box-height #:box-kind #:box-lines
                #:box-margin-bottom #:box-margin-left #:box-margin-right #:box-margin-top
                #:box-max-content #:box-min-content #:box-node #:box-padding-bottom
                #:box-padding-left #:box-padding-right #:box-padding-top #:box-parent #:box-plist
                #:box-pseudo #:box-scroll-height #:box-scroll-width #:box-style #:box-width #:box-x
                #:box-y #:frag #:frag-baseline #:frag-height #:frag-width #:frag-x #:frag-y #:line
                #:line-baseline #:line-fragments #:line-height #:line-width #:line-x #:line-y
                #:sref)
  (:import-from :clairn/layout/tree #:html-element-named)
  (:import-from :clairn/layout/sizing #:*edge-basis* #:*in-vertical-layout* #:*nested-roots*
                #:*orthogonal-inline-size* #:distribute-auto-margins #:horizontal-edges #:resolve-edges #:specified-height
                #:vertical-rl-style-p #:vertical-style-p)
  (:import-from :clairn/layout/intrinsic #:*nested-horizontal-intrinsic-widths*
                #:*orthogonal-intrinsic-widths* #:clamp-width #:width-content-size)
  (:import-from :clairn/layout/block #:*layout-nested-horizontal* #:*layout-vertical-block*
                #:*layout-vertical-independent* #:*positioned* #:*vertical-root*
                #:containing-block-of-positioned #:fc-left #:fc-right #:fit-beside-floats
                #:ic-valid #:layout-block #:layout-independent #:layout-positioned
                #:shrink-to-fit-width)
  (:import-from :clairn/layout/flex #:*layout-orthogonal-item* #:do-layout-item)
  (:import-from :clairn/css #:+border-bottom-color+ #:+border-bottom-style+ #:+border-bottom-width+
                #:+border-left-color+ #:+border-left-style+ #:+border-left-width+
                #:+border-right-color+ #:+border-right-style+ #:+border-right-width+
                #:+border-top-color+ #:+border-top-style+ #:+border-top-width+ #:+bottom+
                #:+height+ #:+left+ #:+margin-bottom+ #:+margin-left+ #:+margin-right+
                #:+margin-top+ #:+max-height+ #:+max-width+ #:+min-height+ #:+min-width+
                #:+overflow-x+ #:+overflow-y+ #:+padding-bottom+ #:+padding-left+ #:+padding-right+
                #:+padding-top+ #:+right+ #:+scroll-margin-bottom+ #:+scroll-margin-left+
                #:+scroll-margin-right+ #:+scroll-margin-top+ #:+scroll-padding-bottom+
                #:+scroll-padding-left+ #:+scroll-padding-right+ #:+scroll-padding-top+
                #:+text-combine-upright+ #:+text-orientation+ #:+top+ #:+width+ #:+writing-mode+))
(in-package :clairn/layout/vertical)

(defparameter *physical-quads*
  (list (list +margin-top+ +margin-right+ +margin-bottom+ +margin-left+)
        (list +padding-top+ +padding-right+ +padding-bottom+ +padding-left+)
        (list +border-top-width+ +border-right-width+ +border-bottom-width+
              +border-left-width+)
        (list +border-top-style+ +border-right-style+ +border-bottom-style+
              +border-left-style+)
        (list +border-top-color+ +border-right-color+ +border-bottom-color+
              +border-left-color+)
        (list +top+ +right+ +bottom+ +left+)
        (list +scroll-margin-top+ +scroll-margin-right+ +scroll-margin-bottom+
              +scroll-margin-left+)
        (list +scroll-padding-top+ +scroll-padding-right+ +scroll-padding-bottom+
              +scroll-padding-left+))
  "The properties of the four sides: top, right, bottom, left.")

(defparameter *physical-pairs*
  (list (cons +width+ +height+) (cons +min-width+ +min-height+)
        (cons +max-width+ +max-height+) (cons +overflow-x+ +overflow-y+))
  "The properties of the two axes: horizontal, vertical.")

(defun subtree-mode (style)
  "How the vertical subtree of a box of STYLE is turned to physical
coordinates: :RL when its block axis goes from right to left (vertical-rl,
sideways-rl), :UP when its inline axis goes up (sideways-lr), else :LR."
  (cond ((vertical-rl-style-p style) :rl)
        ((eq (sref style +writing-mode+) :sideways-lr) :up)
        (t :lr)))

(defun logical-style (style mode)
  "STYLE with the values of its physical sides on their logical ones (MODE:
SUBTREE-MODE)."
  (let ((s (copy-seq style)))
    (dolist (quad *physical-quads*)
      (destructuring-bind (top right bottom left) quad
        (ecase mode
          (:rl (setf (svref s top) (svref style right)
                     (svref s right) (svref style bottom)
                     (svref s bottom) (svref style left)
                     (svref s left) (svref style top)))
          (:lr (setf (svref s top) (svref style left)
                     (svref s right) (svref style bottom)
                     (svref s bottom) (svref style right)
                     (svref s left) (svref style top)))
          (:up (setf (svref s top) (svref style left)
                     (svref s right) (svref style top)
                     (svref s bottom) (svref style right)
                     (svref s left) (svref style bottom))))))
    (loop for (h . v) in *physical-pairs*
          do (setf (svref s h) (svref style v)
                   (svref s v) (svref style h)))
    ;; (what the text of a vertical line is measured by: INLINE.LISP; in
    ;; sideways-rl and sideways-lr every character is turned)
    (if (member (svref s +writing-mode+) '(:sideways-rl :sideways-lr))
        (setf (svref s +text-orientation+) :sideways)
        (when (eq (svref s +text-orientation+) :upright)
          (setf (svref s +text-orientation+) :vertical-upright)))
    (setf (svref s +writing-mode+) :horizontal-tb)
    (let ((combine (svref s +text-combine-upright+)))
      (cond ((eq combine :all)
             (setf (svref s +text-combine-upright+) :vertical-all))
            ((consp combine)
             (setf (svref s +text-combine-upright+) (cons :vertical-digits (cdr combine))))))
    s))

(defvar *subtree-mode* nil
  "While a vertical subtree is laid out on logical coordinates: its
SUBTREE-MODE.")

(defun horizontal-in-vertical-p (box)
  (and (member (box-kind box) '(:block :inline-block :list-item :flex :inline-flex
                                :grid :inline-grid :table :inline-table))
       (box-style box)
       (not (vertical-style-p (box-style box)))
       (let ((node (box-node box)))
         (not (and node (null (box-pseudo box))
                   (html-element-named node "input" "select" "textarea" "button"))))))

(defun subtree-boxes (root &optional nested)
  "ROOT and the boxes in it, parents before children (no recursion), but
not the boxes inside the boxes in a horizontal writing mode (put in the
hash table NESTED when given)."
  (let ((result '()) (stack (list root)))
    (loop while stack
          do (let ((box (pop stack)))
               (push box result)
               (if (and (not (eq box root)) (horizontal-in-vertical-p box))
                   (when nested (setf (gethash box nested) t))
                   (dolist (child (box-children box))
                     (push child stack)))))
    (nreverse result)))

(defun inside-box-p (box root)
  (do ((b box (box-parent b)))
      ((null b) nil)
    (when (eq b root) (return t))))

(defun call-on-logical-styles (root mode fn)
  "Call FN while the boxes of ROOT's subtree have their logical styles."
  (let* ((nested (make-hash-table :test 'eq))
         (boxes (subtree-boxes root nested))
         (copies (make-hash-table :test 'eq))
         (saved '()))
    (dolist (box boxes)
      (let ((style (box-style box)))
        (push (cons box style) saved)
        (when (gethash box nested)
          ;; its physical style, for its own layout; the parent sees its
          ;; logical one
          (setf (gethash box nested) style
                (box-style box) (nested-logical-style style mode)
                style nil))
        (when style
          (setf (box-style box)
                (or (gethash style copies)
                    (setf (gethash style copies) (logical-style style mode)))))
        (setf (box-min-content box) nil (box-max-content box) nil)))
    (unwind-protect (let ((*in-vertical-layout* t) (*vertical-root* root)
                          (*nested-roots* nested) (*subtree-mode* mode))
                      (funcall fn))
      (dolist (pair saved)
        (setf (box-style (car pair)) (cdr pair)
              (box-min-content (car pair)) nil
              (box-max-content (car pair)) nil)))))

;;; ---- from logical to physical coordinates

(defun physical-edges (box mode)
  "Put the margins, borders and paddings of BOX on their physical sides."
  (macrolet ((turn (top right bottom left)
               `(let ((lt (,top box)) (lr (,right box)) (lb (,bottom box)) (ll (,left box)))
                  ;; logical top: block-start; left: inline-start (the top,
                  ;; the bottom in sideways-lr)
                  (if (eq mode :up)
                      (setf (,bottom box) ll (,top box) lr)
                      (setf (,top box) ll (,bottom box) lr))
                  (if (eq mode :rl)
                      (setf (,right box) lt (,left box) lb)
                      (setf (,left box) lt (,right box) lb)))))
    (turn box-margin-top box-margin-right box-margin-bottom box-margin-left)
    (turn box-border-top box-border-right box-border-bottom box-border-left)
    (turn box-padding-top box-padding-right box-padding-bottom box-padding-left)))

(defun to-physical (root mode)
  "Turn the geometry of ROOT's subtree, laid out on logical coordinates,
to physical ones (MODE: SUBTREE-MODE).  ROOT's own position is left to its
container.  The line-over side is on the right in vertical-rl and
vertical-lr: in vertical-lr the contents of a line are mirrored in it.  In
sideways-lr it is on the left, and the inline axis goes up: a logical span
from x, w long is at the width of its container - x - w."
  (let* ((nested (make-hash-table :test 'eq))
         (boxes (subtree-boxes root nested))
         (heights (make-hash-table :test 'eq))
         (widths (make-hash-table :test 'eq))
         (done (make-hash-table :test 'eq)))
    ;; the logical sizes of the containers, before anything is turned
    (dolist (box boxes)
      (setf (gethash box heights) (box-height box)
            (gethash box widths) (box-width box)))
    (flet ((container-size (box table)
             (let ((c (box-container box)))
               (if c (gethash c table 0d0) 0d0))))
      (dolist (box boxes)
        (let ((ch (container-size box heights))
              (cw (container-size box widths))
              (bh (gethash box heights))
              (bw (gethash box widths)))
          (if (gethash box nested)
              ;; laid out on its physical coordinates: only placed
              (progn
                (psetf (box-x box) (if (eq mode :rl) (- ch (box-y box) (box-height box)) (box-y box))
                       (box-y box) (if (eq mode :up) (- cw (box-x box) (box-width box)) (box-x box)))
                (restore-nested-physical box))
              (turn-box box root ch cw bh bw mode done)))))))

(defun turn-box (box root ch cw bh bw mode done)
  "Turn BOX, whose container is CH high and CW wide and itself BH high and
BW wide on logical coordinates, to physical ones (TO-PHYSICAL)."
          ;; the lines and fragments of a block container: a logical span
          ;; from Y, H long is at M - Y - H
          (dolist (line (box-lines box))
            (let ((m (if (eq mode :rl) bh (+ (* 2 (line-y line)) (line-height line)))))
              (if (eq mode :up)
                  (psetf (line-x line) (line-y line)
                         (line-y line) (- bw (line-x line) (line-width line))
                         (line-width line) (line-height line)
                         (line-height line) (line-width line))
                  (psetf (line-x line) (- m (line-y line) (line-height line))
                         (line-y line) (line-x line)
                         (line-width line) (line-height line)
                         (line-height line) (line-width line)
                         (line-baseline line) (- m (line-baseline line))))
              (dolist (frag (line-fragments line))
                (unless (gethash frag done)
                  (setf (gethash frag done) t)
                  (if (eq mode :up)
                      (turn-frag-up frag bw)
                      (turn-frag frag m))))))
          (dolist (frag (box-fragments box))
            (unless (gethash frag done)
              (setf (gethash frag done) t)
              (case mode
                (:rl (turn-frag frag ch))
                (:up (turn-frag-up frag cw))
                (t (turn-frag frag (+ (* 2 (frag-y frag)) (frag-height frag)))))))
          (unless (eq box root)
            (let ((x (if (eq mode :rl) (- ch (box-y box) (box-height box)) (box-y box)))
                  (y (if (eq mode :up) (- cw (box-x box) (box-width box)) (box-x box))))
              (setf (box-x box) x
                    (box-y box) y))
            ;; a static position kept for later
            (let ((sx (getf (box-plist box) :static-x))
                  (sy (getf (box-plist box) :static-y)))
              (when (and (realp sx) (realp sy))
                (setf (getf (box-plist box) :static-x) (if (eq mode :rl) (- ch sy) sy)
                      (getf (box-plist box) :static-y) (if (eq mode :up) (- cw sx) sx)))))
          (psetf (box-width box) (box-height box)
                 (box-height box) (box-width box)
                 (box-scroll-width box) (box-scroll-height box)
                 (box-scroll-height box) (box-scroll-width box))
          (setf (box-baseline box) nil)
          (physical-edges box mode))

(defun turn-frag (frag m)
  "Turn FRAG to physical coordinates: its logical span from y is at M - y
- height; its baseline is the x of the baseline (the ascent is to its
right)."
  (psetf (frag-x frag) (- m (frag-y frag) (frag-height frag))
         (frag-y frag) (frag-x frag)
         (frag-width frag) (frag-height frag)
         (frag-height frag) (frag-width frag)
         (frag-baseline frag) (- m (frag-baseline frag))))

(defun turn-frag-up (frag width)
  "Turn FRAG to physical coordinates in sideways-lr: its logical span from
x is at WIDTH - x - width, going up; its baseline is the x of the baseline
(the ascent is to its left)."
  (psetf (frag-x frag) (frag-y frag)
         (frag-y frag) (- width (frag-x frag) (frag-width frag))
         (frag-width frag) (frag-height frag)
         (frag-height frag) (frag-width frag)))

;;; ---- laying out

(defun layout-vertical-subtree (box cb-width cb-height fn)
  "Lay out BOX, in a vertical writing mode, by FN on its logical
coordinates: FN is called with the logical width and height of the
containing block (the height NIL when it is not known)."
  (let ((mode (subtree-mode (box-style box)))
        (outer *positioned*)
        (*positioned* '())
        ;; (the percentages of its margins and paddings refer to the
        ;; inline size of its horizontal container, its width; the root
        ;; element's container, the initial containing block, has the
        ;; root's writing mode)
        (*edge-basis* (if (and cb-width (box-container box) (box-container (box-container box)))
                          (cons box cb-width)
                          *edge-basis*)))
    (call-on-logical-styles
     box mode
     (lambda ()
       (funcall fn (or cb-height *viewport-height*) cb-width)
       ;; the absolutely positioned boxes whose containing block is in the
       ;; subtree are laid out with it; the others after it
       (loop while *positioned*
             do (let ((batch (reverse *positioned*)))
                  (setf *positioned* '())
                  (dolist (p batch)
                    (if (inside-box-p (containing-block-of-positioned p) box)
                        (layout-positioned p)
                        (push p outer)))))))
    (to-physical box mode)
    (setf *positioned* outer)
    box))

(defun layout-vertical-block (box cb-width cb-height fctx bfc-x bfc-y)
  "LAYOUT-BLOCK for a block-level box in a vertical writing mode in a
horizontal container: its height is its inline size; its width (the block
size) is that of its content when auto.  Returns the shift beside floats."
  (let ((root (null (box-container (box-container box)))))
    (layout-vertical-subtree
     box cb-width cb-height
     (lambda (logical-width logical-height)
       (if root
           ;; the root element fills the initial containing block
           (layout-block box logical-width logical-height nil 0d0 0d0)
           (layout-independent box logical-width logical-height))))
    (let ((shift 0d0) (available cb-width))
      (setf (getf (box-plist box) :float-shift) nil)
      (when (and fctx (or (fc-left fctx) (fc-right fctx)))
        (multiple-value-bind (y l r)
            (fit-beside-floats fctx bfc-y
                               (+ (box-width box) (box-margin-left box) (box-margin-right box))
                               1d0 bfc-x (+ bfc-x cb-width))
          (setf (getf (box-plist box) :float-shift) (- l bfc-x)
                shift (- y bfc-y)
                available (- r l))))
      (unless root
        ;; its width is fixed by its content: its margins take the rest as
        ;; in the horizontal container (auto ones; or the left one in an
        ;; rtl container, where the box is against the right edge)
        (let ((style (box-style box)))
          (distribute-auto-margins box (- (box-width box) (horizontal-edges box)) available
                                   (eq (sref style +margin-left+) :auto)
                                   (eq (sref style +margin-right+) :auto))))
      (setf (box-x box)
            (if (and root (vertical-rl-style-p (box-style box)))
                ;; the root of vertical-rl starts at the right of the
                ;; initial containing block
                (- cb-width (box-width box) (box-margin-right box))
                (+ (box-margin-left box)
                   (or (getf (box-plist box) :float-shift) 0d0))))
      shift)))
(setf *layout-vertical-block* #'layout-vertical-block)

(defun layout-vertical-independent (box cb-width cb-height available-width)
  "LAYOUT-INDEPENDENT for a box in a vertical writing mode in a horizontal
container."
  (declare (ignore available-width))
  (layout-vertical-subtree
   box cb-width cb-height
   (lambda (logical-width logical-height)
     (layout-independent box logical-width logical-height))))
(setf *layout-vertical-independent* #'layout-vertical-independent)

;;; ---- in the sizing of a horizontal container

(defun orthogonal-intrinsic-widths (box)
  "The min-content and max-content widths of the content box of BOX, a box
in a vertical writing mode in a horizontal container: both are the block
size that it has when laid out in the space for its inline size (CSS
Writing Modes 3, 7.3).  The layout that it holds afterwards is not one
to keep."
  (let ((x (box-x box)) (y (box-y box)))
    (layout-vertical-subtree
     box nil *orthogonal-inline-size*
     (lambda (logical-width logical-height)
       (layout-independent box logical-width logical-height)))
    (let ((ic (getf (box-plist box) :item-cache)))
      (when ic (setf (ic-valid ic) nil)))
    (setf (box-x box) x (box-y box) y)
    (let ((w (max 0d0 (- (box-width box) (horizontal-edges box)))))
      (values w w))))
(setf *orthogonal-intrinsic-widths* #'orthogonal-intrinsic-widths)

(defun layout-orthogonal-item (box width height cb-width cb-height)
  "DO-LAYOUT-ITEM for a flex or grid item BOX in a vertical writing mode:
WIDTH, of its border box, is its block size; HEIGHT (NIL, :AUTO or the
height of its border box) its inline size.  When the height is
automatic, the inline size shrinks to fit the height of CB-HEIGHT (or of
the viewport)."
  (layout-vertical-subtree
   box cb-width cb-height
   (lambda (logical-width logical-height)
     (resolve-edges box logical-width)
     (let* ((style (box-style box))
            (edges (horizontal-edges box))
            (inline
              (if (realp height)
                  height
                  (let* ((v (sref style +width+))
                         (w (or (and (null height) (not (keywordp v))
                                     (width-content-size v logical-width edges style))
                                (shrink-to-fit-width
                                 box (max 0d0 (- logical-width edges (box-margin-left box)
                                                 (box-margin-right box)))))))
                    (+ (clamp-width box w logical-width) edges)))))
       (do-layout-item box inline width logical-width logical-height nil))))
  box)
(setf *layout-orthogonal-item* #'layout-orthogonal-item)

;;; ---- a horizontal writing mode in a vertical subtree

(defun nested-logical-style (style mode)
  "STYLE, of a box in a horizontal writing mode in a vertical subtree, with
the values of its physical sides on the sides that they are on in the
logical coordinates of the subtree (the inverse of LOGICAL-STYLE)."
  (let ((s (copy-seq style)))
    (dolist (quad *physical-quads*)
      (destructuring-bind (top right bottom left) quad
        (setf (svref s left) (svref style (if (eq mode :up) bottom top))
              (svref s right) (svref style (if (eq mode :up) top bottom))
              (svref s top) (svref style (if (eq mode :rl) right left))
              (svref s bottom) (svref style (if (eq mode :rl) left right)))))
    (loop for (h . v) in *physical-pairs*
          do (setf (svref s h) (svref style v)
                   (svref s v) (svref style h)))
    s))

(defun logical-edges (box mode)
  "Put the margins, borders and paddings of BOX, on their physical sides,
on their logical ones (the inverse of PHYSICAL-EDGES)."
  (macrolet ((turn (top right bottom left)
               `(let ((pt (,top box)) (pr (,right box)) (pb (,bottom box)) (pl (,left box)))
                  (if (eq mode :up)
                      (setf (,left box) pb (,right box) pt)
                      (setf (,left box) pt (,right box) pb))
                  (if (eq mode :rl)
                      (setf (,top box) pr (,bottom box) pl)
                      (setf (,top box) pl (,bottom box) pr)))))
    (turn box-margin-top box-margin-right box-margin-bottom box-margin-left)
    (turn box-border-top box-border-right box-border-bottom box-border-left)
    (turn box-padding-top box-padding-right box-padding-bottom box-padding-left)))

(defun layout-nested-horizontal (box logical-cb-width logical-cb-height)
  "Lay out BOX, a box in a horizontal writing mode in the vertical subtree
laid out on logical coordinates, on its physical coordinates (it shrinks
to fit the block size of its container, or the width of the viewport),
and give it its logical size and edges (TO-PHYSICAL gives it back its
physical ones)."
  (let ((mode *subtree-mode*)
        (logical (box-style box))
        ;; (its intrinsic widths here are on logical coordinates)
        (min (box-min-content box))
        (max (box-max-content box)))
    (setf (box-min-content box) nil (box-max-content box) nil
          (box-style box) (gethash box *nested-roots*))
    (unwind-protect
         (let ((*in-vertical-layout* nil) (*vertical-root* nil) (*nested-roots* nil)
               ;; (its percentages of margins and paddings refer to the
               ;; inline size of the vertical container: its height)
               (*edge-basis* (and logical-cb-width (cons box logical-cb-width))))
           (layout-independent box (or logical-cb-height *viewport-width*) logical-cb-width))
      (setf (box-min-content box) min (box-max-content box) max
            (box-style box) logical))
    (setf (getf (box-plist box) :nested-physical)
          (list (box-width box) (box-height box) (box-scroll-width box) (box-scroll-height box)
                (box-margin-top box) (box-margin-right box) (box-margin-bottom box)
                (box-margin-left box)
                (box-border-top box) (box-border-right box) (box-border-bottom box)
                (box-border-left box)
                (box-padding-top box) (box-padding-right box) (box-padding-bottom box)
                (box-padding-left box)))
    (psetf (box-width box) (box-height box)
           (box-height box) (box-width box)
           (box-scroll-width box) (box-scroll-height box)
           (box-scroll-height box) (box-scroll-width box))
    (logical-edges box mode)
    box))
(setf *layout-nested-horizontal* #'layout-nested-horizontal)

(defun restore-nested-physical (box)
  "Give BOX (LAYOUT-NESTED-HORIZONTAL) back its physical size and edges."
  (destructuring-bind (w h sw sh mt mr mb ml bt br bb bl pt pr pb pl)
      (getf (box-plist box) :nested-physical)
    (setf (box-width box) w (box-height box) h
          (box-scroll-width box) sw (box-scroll-height box) sh
          (box-margin-top box) mt (box-margin-right box) mr
          (box-margin-bottom box) mb (box-margin-left box) ml
          (box-border-top box) bt (box-border-right box) br
          (box-border-bottom box) bb (box-border-left box) bl
          (box-padding-top box) pt (box-padding-right box) pr
          (box-padding-bottom box) pb (box-padding-left box) pl
          (getf (box-plist box) :nested-physical) nil)))

(defun nested-horizontal-intrinsic-widths (box)
  "The intrinsic widths, on logical coordinates, of BOX (NESTED-ROOT-P):
its physical height."
  (layout-nested-horizontal
   box nil
   ;; (the space for it: the block size of its container when definite)
   (let ((c (box-container box)))
     (and c (box-style c) (specified-height c nil))))
  (let ((w (max 0d0 (- (box-width box) (horizontal-edges box)))))
    (values w w)))
(setf *nested-horizontal-intrinsic-widths* #'nested-horizontal-intrinsic-widths)
