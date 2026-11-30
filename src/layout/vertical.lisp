;;;; Vertical writing modes (writing-mode: vertical-rl and vertical-lr).
;;;;
;;;; A box whose writing mode is vertical in a horizontal container (an
;;;; orthogonal flow root, or the root element) is laid out by the
;;;; horizontal layout on its logical coordinates: the styles of its
;;;; subtree are put on their logical sides (the block-start side on the
;;;; top, the inline-start side on the left, the width and the height
;;;; swapped) while it is laid out, and the geometry is then turned to the
;;;; physical sides.  In vertical-rl the block axis runs from right to
;;;; left; in vertical-lr from left to right.  The inline axis runs down.
;;;;
;;;; (A box of another writing mode inside such a subtree is laid out in the
;;;; mode of the subtree.)

(in-package :clairn.layout)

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

(defun vertical-style-p (style)
  (and style (vertical-writing-mode-p (sref style +writing-mode+))))

(defun vertical-rl-style-p (style)
  (member (sref style +writing-mode+) '(:vertical-rl :sideways-rl)))

(defun orthogonal-root-p (box)
  "True when BOX is laid out as a vertical subtree (VERTICAL.LISP): a block
container in a vertical writing mode whose container is horizontal."
  (and (not *in-vertical-layout*)
       (member (box-kind box) '(:block :inline-block :list-item))
       (vertical-style-p (box-style box))
       (let ((node (box-node box)))
         (not (and node (null (box-pseudo box))
                   (html-element-named node "input" "select" "textarea" "button"))))))

(defun logical-style (style rl)
  "STYLE with the values of its physical sides on their logical ones."
  (let ((s (copy-seq style)))
    (dolist (quad *physical-quads*)
      (destructuring-bind (top right bottom left) quad
        (if rl
            (setf (svref s top) (svref style right)
                  (svref s right) (svref style bottom)
                  (svref s bottom) (svref style left)
                  (svref s left) (svref style top))
            (setf (svref s top) (svref style left)
                  (svref s right) (svref style bottom)
                  (svref s bottom) (svref style right)
                  (svref s left) (svref style top)))))
    (loop for (h . v) in *physical-pairs*
          do (setf (svref s h) (svref style v)
                   (svref s v) (svref style h)))
    (setf (svref s +writing-mode+) :horizontal-tb)
    s))

(defun subtree-boxes (root)
  "ROOT and the boxes in it, parents before children (no recursion)."
  (let ((result '()) (stack (list root)))
    (loop while stack
          do (let ((box (pop stack)))
               (push box result)
               (dolist (child (box-children box))
                 (push child stack))))
    (nreverse result)))

(defun inside-box-p (box root)
  (do ((b box (box-parent b)))
      ((null b) nil)
    (when (eq b root) (return t))))

(defun call-on-logical-styles (root rl fn)
  "Call FN while the boxes of ROOT's subtree have their logical styles."
  (let ((boxes (subtree-boxes root))
        (copies (make-hash-table :test 'eq))
        (saved '()))
    (dolist (box boxes)
      (let ((style (box-style box)))
        (push (cons box style) saved)
        (when style
          (setf (box-style box)
                (or (gethash style copies)
                    (setf (gethash style copies) (logical-style style rl)))))
        (setf (box-min-content box) nil (box-max-content box) nil)))
    (unwind-protect (let ((*in-vertical-layout* t) (*vertical-root* root)) (funcall fn))
      (dolist (pair saved)
        (setf (box-style (car pair)) (cdr pair)
              (box-min-content (car pair)) nil
              (box-max-content (car pair)) nil)))))

;;; ---- from logical to physical coordinates

(defun physical-edges (box rl)
  "Put the margins, borders and paddings of BOX on their physical sides."
  (macrolet ((turn (top right bottom left)
               `(let ((lt (,top box)) (lr (,right box)) (lb (,bottom box)) (ll (,left box)))
                  ;; logical top: block-start; left: inline-start (the top)
                  (setf (,top box) ll (,bottom box) lr)
                  (if rl
                      (setf (,right box) lt (,left box) lb)
                      (setf (,left box) lt (,right box) lb)))))
    (turn box-margin-top box-margin-right box-margin-bottom box-margin-left)
    (turn box-border-top box-border-right box-border-bottom box-border-left)
    (turn box-padding-top box-padding-right box-padding-bottom box-padding-left)))

(defun to-physical (root rl)
  "Turn the geometry of ROOT's subtree, laid out on logical coordinates,
to physical ones.  ROOT's own position is left to its container.  The
line-over side is on the right in both modes: in vertical-lr the contents
of a line are mirrored in it."
  (let ((boxes (subtree-boxes root))
        (heights (make-hash-table :test 'eq))
        (done (make-hash-table :test 'eq)))
    ;; the logical heights of the containers, before anything is turned
    (dolist (box boxes)
      (setf (gethash box heights) (box-height box)))
    (flet ((container-height (box)
             (let ((c (box-container box)))
               (if c (gethash c heights 0d0) 0d0))))
      (dolist (box boxes)
        (let ((ch (container-height box))
              (bh (gethash box heights)))
          ;; the lines and fragments of a block container: a logical span
          ;; from Y, H long is at M - Y - H
          (dolist (line (box-lines box))
            (let ((m (if rl bh (+ (* 2 (line-y line)) (line-height line)))))
              (psetf (line-x line) (- m (line-y line) (line-height line))
                     (line-y line) (line-x line)
                     (line-width line) (line-height line)
                     (line-height line) (line-width line)
                     (line-baseline line) (- m (line-baseline line)))
              (dolist (frag (line-fragments line))
                (unless (gethash frag done)
                  (setf (gethash frag done) t)
                  (turn-frag frag m)))))
          (dolist (frag (box-fragments box))
            (unless (gethash frag done)
              (setf (gethash frag done) t)
              (turn-frag frag (if rl ch (+ (* 2 (frag-y frag)) (frag-height frag))))))
          (unless (eq box root)
            (let ((x (if rl (- ch (box-y box) (box-height box)) (box-y box))))
              (psetf (box-x box) x
                     (box-y box) (box-x box)))
            ;; a static position kept for later
            (let ((sx (getf (box-plist box) :static-x))
                  (sy (getf (box-plist box) :static-y)))
              (when (and (realp sx) (realp sy))
                (setf (getf (box-plist box) :static-x) (if rl (- ch sy) sy)
                      (getf (box-plist box) :static-y) sx))))
          (psetf (box-width box) (box-height box)
                 (box-height box) (box-width box)
                 (box-scroll-width box) (box-scroll-height box)
                 (box-scroll-height box) (box-scroll-width box))
          (setf (box-baseline box) nil)
          (physical-edges box rl))))))

(defun turn-frag (frag m)
  "Turn FRAG to physical coordinates: its logical span from y is at M - y
- height; its baseline is the x of the baseline (the ascent is to its
right)."
  (psetf (frag-x frag) (- m (frag-y frag) (frag-height frag))
         (frag-y frag) (frag-x frag)
         (frag-width frag) (frag-height frag)
         (frag-height frag) (frag-width frag)
         (frag-baseline frag) (- m (frag-baseline frag))))

;;; ---- laying out

(defun layout-vertical-subtree (box cb-width cb-height fn)
  "Lay out BOX, in a vertical writing mode, by FN on its logical
coordinates: FN is called with the logical width and height of the
containing block (the height NIL when it is not known)."
  (let ((rl (vertical-rl-style-p (box-style box)))
        (outer *positioned*)
        (*positioned* '()))
    (call-on-logical-styles
     box rl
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
    (to-physical box rl)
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
    (let ((shift 0d0))
      (setf (getf (box-plist box) :float-shift) nil)
      (when (and fctx (or (fc-left fctx) (fc-right fctx)))
        (multiple-value-bind (y l r)
            (fit-beside-floats fctx bfc-y
                               (+ (box-width box) (box-margin-left box) (box-margin-right box))
                               1d0 bfc-x (+ bfc-x cb-width))
          (declare (ignore r))
          (setf (getf (box-plist box) :float-shift) (- l bfc-x)
                shift (- y bfc-y))))
      (setf (box-x box)
            (if (and root (vertical-rl-style-p (box-style box)))
                ;; the root of vertical-rl starts at the right of the
                ;; initial containing block
                (- cb-width (box-width box) (box-margin-right box))
                (+ (box-margin-left box)
                   (or (getf (box-plist box) :float-shift) 0d0))))
      shift)))

(defun layout-vertical-independent (box cb-width cb-height available-width)
  "LAYOUT-INDEPENDENT for a box in a vertical writing mode in a horizontal
container."
  (declare (ignore available-width))
  (layout-vertical-subtree
   box cb-width cb-height
   (lambda (logical-width logical-height)
     (layout-independent box logical-width logical-height))))
