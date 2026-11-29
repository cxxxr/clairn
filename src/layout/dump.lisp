;;;; Reading the result of layout: rectangles of elements, hit testing.

(in-package :clairn.layout)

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

(defun element-rect (element &key (scroll-x 0d0) (scroll-y 0d0))
  "x, y, width, height of ELEMENT's border box in page coordinates with
the page scrolled by SCROLL-X, SCROLL-Y (getBoundingClientRect plus the
scroll): a box inside a fixed box moves with the scroll.  Zeros when it
has no box."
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
          ;; the boxes that a transform scales, from the inside out
          (do ((b box (box-parent b)))
              ((null b))
            (when (and (box-style b) (consp (sref (box-style b) +transform+)))
              (multiple-value-bind (sx sy ox oy) (box-paint-scale b)
                (when sx
                  (multiple-value-bind (bx by) (box-absolute-position b)
                    (let ((cx (+ bx ox)) (cy (+ by oy)))
                      (setf x (+ cx (* sx (- x cx)))
                            y (+ cy (* sy (- y cy)))
                            w (* w sx)
                            h (* h sy))))))))
          (if (inside-fixed-p box)
              (values (+ x scroll-x) (+ y scroll-y) w h)
              (values x y w h)))
        (values 0d0 0d0 0d0 0d0))))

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
boxes and lines that are not inside a clipping box.  Fixed boxes do not count."
  (let ((right 0d0) (bottom 0d0))
    (labels ((note (x y w h)
               (when (and (plusp w) (plusp h))
                 (setf right (max right (+ x w)) bottom (max bottom (+ y h)))))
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
    (values right bottom)))

(defun box-clips-p (box)
  (let ((style (box-style box)))
    (and style (not (eq (box-kind box) :viewport))
         (not (getf (box-plist box) :no-clip))
         (or (not (eq (sref style +overflow-x+) :visible))
             (not (eq (sref style +overflow-y+) :visible))))))

(defun fixed-escapes (root)
  "The fixed boxes under ROOT that a clipping box around them (overflow
other than visible) does not clip nor scroll, being between the fixed box
and its containing block.  Two hash tables, or NIL when there are none:
for each such fixed box, the outermost of those clipping boxes, which
paints it after its content; for each of those clipping boxes, the list
of the fixed boxes it paints so, the last in tree order first."
  (let ((outer nil) (inner nil))
    (do-boxes (box root)
      (when (and (box-style box) (box-parent box) (box-node box)
                 (eq (sref (box-style box) +position+) :fixed))
        (let ((cb (fixed-containing-block box)) (clip nil))
          ;; up to the containing block, or to a fixed box (which BOX moves with)
          (do ((b (box-parent box) (box-parent b)))
              ((or (null b) (eq b cb)
                   (and (box-style b) (eq (sref (box-style b) +position+) :fixed))))
            (when (box-clips-p b) (setf clip b)))
          (when clip
            (unless outer
              (setf outer (make-hash-table :test #'eq) inner (make-hash-table :test #'eq)))
            (setf (gethash box outer) clip)
            (push box (gethash clip inner))))))
    (values outer inner)))

(defun viewport-fixed-escapes (viewport)
  "FIXED-ESCAPES of the box tree VIEWPORT, as a cons, kept on it (a new
layout makes a new tree)."
  (let ((cached (getf (box-plist viewport) :fixed-escapes)))
    (or cached
        (setf (getf (box-plist viewport) :fixed-escapes)
              (multiple-value-call #'cons (fixed-escapes viewport))))))

(defun box-positioned-p (box)
  (let ((style (box-style box)))
    (and style (box-node box)
         (not (member (box-kind box) '(:text :marker :br :viewport)))
         (or (not (eq (sref style +position+) :static))
             ;; a transformed box is painted like a positioned one (it
             ;; makes a stacking context)
             (and (consp (sref style +transform+))
                  (not (eq (box-kind box) :inline)))))))

;;; ---- scroll containers

(defun box-scrollable-p (box)
  "True when BOX is a scroll container the user can scroll (overflow auto
or scroll on an element)."
  (let ((style (box-style box)) (node (box-node box)))
    (and style node (null (box-pseudo box)) (element-p node)
         (not (getf (box-plist box) :no-clip))
         (not (member (box-kind box) '(:viewport :text :inline)))
         (or (member (sref style +overflow-y+) '(:auto :scroll))
             (member (sref style +overflow-x+) '(:auto :scroll))))))

(defun fixed-outside-p (fixed box)
  "True when FIXED is position: fixed and its containing block is outside
BOX (BOX does not clip nor scroll it)."
  (and (fixed-box-p fixed) (box-node fixed)
       (do ((b (fixed-containing-block fixed) (box-parent b)))
           ((null b) t)
         (when (eq b box) (return nil)))))

(defun box-scroll-extent (box)
  "The width and height of the content of the scroll container BOX,
measured from the top left of its padding box."
  (let ((right 0d0) (bottom 0d0)
        (left-edge (box-border-left box)) (top-edge (box-border-top box)))
    (labels ((note (x y w h)
               (setf right (max right (+ x w)) bottom (max bottom (+ y h))))
             (walk (b ox oy)
               (let* ((inline (eq (box-kind b) :inline))
                      (bx (if inline ox (+ ox (box-x b))))
                      (by (if inline oy (+ oy (box-y b)))))
                 (unless (or (member (box-kind b) '(:text :br))
                             ;; (a fixed box that BOX does not scroll)
                             (fixed-outside-p b box))
                   (unless inline (note bx by (box-width b) (box-height b)))
                   (unless (box-clips-p b)
                     (dolist (line (box-lines b))
                       (note (+ bx (line-x line)) (+ by (line-y line))
                             (line-width line) (line-height line)))
                     (dolist (child (box-children b)) (walk child bx by)))))))
      (dolist (line (box-lines box))
        (note (line-x line) (line-y line) (line-width line) (line-height line)))
      (dolist (child (box-children box)) (walk child 0d0 0d0)))
    (values (max 0d0 (+ (- right left-edge) (box-padding-right box)))
            (max 0d0 (+ (- bottom top-edge) (box-padding-bottom box))))))

(defun scroll-box-by (box dx dy)
  "Scroll the content of the scroll container BOX by DX, DY px, as far as
it goes.  True when the scroll position changed."
  (multiple-value-bind (content-width content-height) (box-scroll-extent box)
    (multiple-value-bind (sx sy) (box-scroll-offset box)
      (let* ((style (box-style box))
             (view-width (- (box-width box) (box-border-left box) (box-border-right box)))
             (view-height (- (box-height box) (box-border-top box) (box-border-bottom box)))
             (max-x (if (member (sref style +overflow-x+) '(:auto :scroll))
                        (max 0d0 (- content-width view-width))
                        0d0))
             (max-y (if (member (sref style +overflow-y+) '(:auto :scroll))
                        (max 0d0 (- content-height view-height))
                        0d0))
             (nx (max 0d0 (min max-x (+ sx dx))))
             (ny (max 0d0 (min max-y (+ sy dy)))))
        (unless (and (= nx sx) (= ny sy))
          (setf (getf (clairn.dom:node-plist (box-node box)) :scroll) (cons nx ny))
          t)))))

(defun scroll-container-at (viewport x y)
  "The scroll containers at the page coordinates X, Y, innermost first."
  (let ((found '())
        (x (coerce x 'double-float)) (y (coerce y 'double-float)))
    (labels ((walk (box ox oy)
               (let* ((inline (eq (box-kind box) :inline))
                      (bx (if inline ox (+ ox (box-x box))))
                      (by (if inline oy (+ oy (box-y box)))))
                 (unless (member (box-kind box) '(:text :br))
                   (let ((inside (or inline
                                     (and (>= x bx) (< x (+ bx (box-width box)))
                                          (>= y by) (< y (+ by (box-height box)))))))
                     (when (and inside (box-scrollable-p box)) (push box found))
                     (when (or inside (not (box-clips-p box)))
                       (multiple-value-bind (sx sy) (box-scroll-offset box)
                         (dolist (child (box-children box))
                           (walk child (- bx sx) (- by sy))))))))))
      (walk viewport 0d0 0d0))
    found))

(defvar *frame-hit-test* nil
  "A function of an iframe element and a point x, y in its content box:
the node of the frame's document that is there, or NIL.  (Set by the
browser, which knows the documents of the frames.)")

(defun hit-test (viewport x y &key (scroll-x 0d0) (scroll-y 0d0))
  "The DOM node drawn topmost at the page coordinates X, Y, or NIL, with
the page scrolled by SCROLL-X, SCROLL-Y (the fixed boxes are drawn that
much further).
As when painting, inside a box: positioned boxes are on top, then floats,
then the inline content, then the blocks (the later ones over the earlier
ones), wherever they are in the box's subtree."
  (let ((x (coerce x 'double-float)) (y (coerce y 'double-float))
        (scroll-x (coerce scroll-x 'double-float))
        (scroll-y (coerce scroll-y 'double-float)))
    (destructuring-bind (escaped . escapees) (viewport-fixed-escapes viewport)
    (labels ((hit-escaped (box)
               ;; the fixed boxes inside the clipping BOX that it does not
               ;; clip nor scroll: drawn over its content
               (and escapees
                    (dolist (fixed (gethash box escapees) nil)
                      (multiple-value-bind (fx fy) (box-absolute-position fixed)
                        (let ((found (hit-box fixed (- fx (box-x fixed)) (- fy (box-y fixed)))))
                          (when found (return found)))))))
             (inside (bx by w h)
               (and (>= x bx) (< x (+ bx w)) (>= y by) (< y (+ by h))))
             (hittable (box)
               (let ((style (box-style box)))
                 (and style
                      (eq (sref style +visibility+) :visible)
                      (not (eq (sref style +pointer-events+) :none)))))
             (floating (box)
               (and (box-style box)
                    (not (member (box-kind box) '(:text :br :marker :inline)))
                    (not (eq (sref (box-style box) +float+) :none))))
             (hit-lines (box cx cy)
               ;; the text and the inline boxes of BOX's own lines
               (dolist (line (reverse (box-lines box)) nil)
                 (let ((found
                         (or (dolist (frag (reverse (line-fragments line)) nil)
                               (let ((fbox (frag-box frag)))
                                 (case (frag-kind frag)
                                   (:atomic
                                    (unless (box-positioned-p fbox)
                                      (let ((found (hit-box fbox cx cy)))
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
                (dolist (child (reverse (box-children box)) nil)
                  (let ((found
                          (cond
                            ((member (box-kind child) '(:text :br :marker)) nil)
                            ((eq (box-kind child) :inline)
                             ;; (the boxes inside an inline box are placed
                             ;; relative to the same container)
                             (hit-phase child cx cy which))
                            ((box-positioned-p child)
                             (and (eq which :positioned)
                                  (not (and escaped (gethash child escaped)))
                                  (hit-box child cx cy)))
                            ((floating child)
                             (and (eq which :float) (hit-box child cx cy)))
                            ((and (inline-level-p child)
                                  (not (eq (box-kind child) :ruby-text)))
                             ;; an atomic inline: reached through its line
                             nil)
                            (t
                             (let ((bx (+ cx (box-x child))) (by (+ cy (box-y child))))
                               (unscaled child bx by
                                 (lambda ()
                                   (let ((in (inside bx by (box-width child) (box-height child))))
                                     (or
                                      (and (eq which :positioned) (hit-escaped child))
                                      (unless (and (box-clips-p child) (not in))
                                       (or (multiple-value-bind (sx sy) (box-scroll-offset child)
                                             (hit-phase child (- bx sx) (- by sy) which))
                                           (and (eq which :block) in (hittable child)
                                                (box-node child)))))))))))))
                    (when found (return found))))))
             (unscaled (box bx by fn)
               ;; FN with the point X, Y where it is before the transform
               ;; of BOX (its border box at BX, BY) scales it
               (multiple-value-bind (sx sy ox oy) (box-paint-scale box)
                 (if (and sx (plusp sx) (plusp sy))
                     (let ((x0 x) (y0 y) (cx (+ bx ox)) (cy (+ by oy)))
                       (setf x (+ cx (/ (- x cx) sx)) y (+ cy (/ (- y cy) sy)))
                       (unwind-protect (funcall fn)
                         (setf x x0 y y0)))
                     (funcall fn))))
             (hit-box (box ox oy)
               ;; (a fixed box, not inside another: it stays in the viewport)
               (let* ((fixed (and (viewport-fixed-p box)
                                  (not (inside-fixed-p (box-parent box)))))
                      (bx (+ ox (box-x box) (if fixed scroll-x 0d0)))
                      (by (+ oy (box-y box) (if fixed scroll-y 0d0))))
                 (unscaled box bx by (lambda () (hit-box-1 box bx by)))))
             (hit-box-1 (box bx by)
               ;; everything of BOX, in the order of the phases
               (let* ((in (inside bx by (box-width box) (box-height box))))
                 (or
                  (hit-escaped box)
                  (unless (and (box-clips-p box) (not in))
                   (or (and in *frame-hit-test*
                            (member (box-kind box) '(:replaced :inline-replaced))
                            (element-p (box-node box))
                            (string= (element-local-name (box-node box)) "iframe")
                            ;; inside a frame: what its document has there
                            (funcall *frame-hit-test* (box-node box)
                                     (- x bx (box-border-left box) (box-padding-left box))
                                     (- y by (box-border-top box) (box-padding-top box))))
                       (multiple-value-bind (sx sy) (box-scroll-offset box)
                         (let ((cx (- bx sx)) (cy (- by sy)))
                           (or (hit-phase box cx cy :positioned)
                               (hit-phase box cx cy :float)
                               (hit-phase box cx cy :inline)
                               (hit-phase box cx cy :block))))
                       (and in (hittable box) (box-node box))))))))
      (hit-box viewport 0d0 0d0)))))
