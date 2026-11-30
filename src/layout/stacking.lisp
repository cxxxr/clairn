;;;; Stacking contexts (CSS 2.1 Appendix E, and the properties of later
;;;; specifications that make one).  Painting and hit testing both use them.
;;;;
;;;; A stacking context paints, in order: its background and border, the
;;;; layers with negative z-index, its in-flow content (blocks, floats,
;;;; inline content), then the layers with z-index 0 or auto and the
;;;; positive ones.  Its LAYERS are the positioned boxes and the stacking
;;;; contexts inside it that are not inside a nested stacking context.  A
;;;; positioned box with z-index auto, a float, an inline block or a flex
;;;; item is painted as a whole, as if it made a stacking context, but the
;;;; layers inside it belong to the enclosing stacking context.

(in-package :clairn.layout)

(defun flex-or-grid-item-p (box)
  (let ((parent (box-parent box)))
    (and parent
         (member (box-kind parent) '(:flex :inline-flex :grid :inline-grid))
         (not (member (sref (box-style box) +position+) '(:absolute :fixed))))))

(defun paint-order-key (box)
  "The order property of the child BOX of a flex or grid container, for
painting: 0 for an absolutely positioned box or one without a style."
  (let ((style (box-style box)))
    (if (and style (box-node box)
             (not (member (box-kind box) '(:text :br :marker)))
             (not (member (sref style +position+) '(:absolute :fixed))))
        (let ((order (sref style +order+)))
          (if (integerp order) order 0))
        0)))

(defun box-paint-children (box)
  "The children of BOX in the order they are painted and hit tested: tree
order, but for a flex or grid container order-modified document order
(css-flexbox 5.4, css-grid 4.2)."
  (let ((children (box-children box)))
    (if (and (member (box-kind box) '(:flex :inline-flex :grid :inline-grid))
             (some (lambda (child) (/= 0 (paint-order-key child))) children))
        (stable-sort (copy-list children) #'< :key #'paint-order-key)
        children)))

(defun raw-mentions-p (value names)
  "True when the :raw property VALUE has an identifier among NAMES."
  (and (consp value) (eq (car value) :raw)
       (some (lambda (v)
               (let ((k (handler-case (value-keyword v) (error () nil))))
                 (and k (member k names))))
             (cdr value))))

(defun raw-none-p (value)
  "True when VALUE (a :raw property) is none."
  (or (member value '(:none nil))
      (and (consp value) (eq (car value) :raw) (= (length value) 2)
           (eq (handler-case (value-keyword (second value)) (error () nil)) :none))))

(defun stacking-context-p (box)
  "True when BOX makes a stacking context (the viewport is the root one)."
  (let ((style (box-style box)))
    (cond
      ((eq (box-kind box) :viewport) t)
      ;; (the boxes of the top layer: modal dialogs and their ::backdrop)
      ((getf (box-plist box) :top-layer) t)
      ((or (null style) (null (box-node box))
           (member (box-kind box) '(:text :marker :br)))
       nil)
      ((eq (box-kind box) :inline)
       ;; (transform, contain, clip-path and mask do not apply to an
       ;; inline box, or are not painted on one)
       (let ((z (sref style +z-index+)))
         (or (and (integerp z) (not (eq (sref style +position+) :static)))
             (member (sref style +position+) '(:fixed :sticky))
             (let ((opacity (sref style +opacity+)))
               (and (realp opacity) (< opacity 1)))
             (eq (sref style +isolation+) :isolate)
             (not (member (sref style +mix-blend-mode+) '(:normal nil)))
             (raw-mentions-p (sref style +will-change+) '(:opacity :z-index :isolation)))))
      (t
       (let ((position (sref style +position+))
             (z (sref style +z-index+))
             (opacity (sref style +opacity+)))
         (or (member position '(:fixed :sticky))
             (and (integerp z)
                  (or (not (eq position :static)) (flex-or-grid-item-p box)))
             (and (realp opacity) (< opacity 1))
             (consp (sref style +transform+))
             (consp (sref style +translate+))
             (not (raw-none-p (sref style +filter+)))
             (not (raw-none-p (sref style +clip-path+)))
             (eq (sref style +isolation+) :isolate)
             (not (member (sref style +mix-blend-mode+) '(:normal nil)))
             (not (equal (sref style +mask-image+) '(:none)))
             (raw-mentions-p (sref style +will-change+)
                             '(:transform :opacity :filter :translate :z-index :isolation))
             (raw-mentions-p (sref style +contain+) '(:paint :layout :strict :content))))))))

(defun layered-box-p (box)
  "True when BOX is painted with the layers of a stacking context: it is
positioned or makes a stacking context itself.  (A layer that is an
inline box is painted from the fragments of its container's lines that
are its own: FRAGMENT-LAYER.)"
  (let ((style (box-style box)))
    (and style (box-node box)
         (not (member (box-kind box) '(:text :marker :br :viewport)))
         (or (not (eq (sref style +position+) :static))
             (stacking-context-p box)))))

(defun fragment-layer (frag)
  "The inline box that is a layer (LAYERED-BOX-P) and paints the fragment
FRAG of a line: the innermost such box around it, up to the container of
the line; NIL when the container paints it with its lines.  (An atomic
inline that is a layer itself is painted by its own.)"
  (let ((box (frag-box frag)))
    (do ((b (if (eq (frag-kind frag) :inline) box (box-parent box)) (box-parent b)))
        ((or (null b) (not (eq (box-kind b) :inline))) nil)
      (when (layered-box-p b) (return b)))))

(defun box-layer-z (box)
  "The z-index that orders the layer BOX in its stacking context."
  (let ((z (sref (box-style box) +z-index+)))
    (if (and (integerp z) (stacking-context-p box)) z 0)))

(defun stacking-layers (context)
  "The layers of the stacking context CONTEXT in painting order: those
with negative z-index, and the others (each list ordered by z-index, then
tree order)."
  (let ((found '())
        (stack (list (box-paint-children context))))
    ;; tree order without recursion: a stack of the lists of siblings to do
    (loop while stack
          do (let ((siblings (pop stack)))
               (when siblings
                 (push (rest siblings) stack)
                 (let ((box (first siblings)))
                   (unless (or (member (box-kind box) '(:text :br :marker))
                               ;; painted over everything (PAINT-TOP-LAYER)
                               (getf (box-plist box) :top-layer))
                     (when (layered-box-p box) (push box found))
                     (unless (stacking-context-p box)
                       (push (box-paint-children box) stack)))))))
    (setf found (nreverse found))
    (values (stable-sort (remove-if-not (lambda (b) (minusp (box-layer-z b))) found)
                         #'< :key #'box-layer-z)
            (stable-sort (remove-if (lambda (b) (minusp (box-layer-z b))) found)
                         #'< :key #'box-layer-z))))

(defun position-mode (box)
  (case (and (box-style box) (sref (box-style box) +position+))
    (:absolute :absolute)
    (:fixed :fixed)
    (t :normal)))

(defun layer-placement (box context)
  "Where the layer BOX is painted in its stacking context CONTEXT: the
offset of its border box from CONTEXT's, and the boxes that clip it,
outermost first, as (clipper dx dy) with the offset of each clipper's
border box.  A box clips (and scrolls) the boxes whose chain of containing
blocks passes through it: an absolutely positioned box escapes the boxes
inside its containing block, and a fixed one those inside its own (the
viewport, or a transformed box ...: FIXED-CONTAINING-BLOCK-P)."
  (let ((chain '())                     ; (box . clips-p), innermost last
        (mode (position-mode box)))
    (do ((c (box-container box) (box-container c)))
        ((null c))
      (let ((style (box-style c)))
        (case mode
          (:absolute
           (when (or (null (box-parent c))
                     (and style (not (eq (sref style +position+) :static)))
                     (fixed-containing-block-p c))
             (setf mode :normal)))
          (:fixed
           (when (fixed-containing-block-p c)
             (setf mode :normal))))
        (push (cons c (and (eq mode :normal) (box-clips-p c))) chain)
        (when (eq c context) (return))
        (when (eq mode :normal) (setf mode (position-mode c)))))
    ;; from CONTEXT down
    (let ((x 0d0) (y 0d0) (clips '()))
      (dolist (entry chain)
        (destructuring-bind (c . clips-p) entry
          (unless (eq c context)
            (incf x (box-x c)) (incf y (box-y c)))
          (when clips-p
            (push (list c x y) clips)
            (multiple-value-bind (sx sy) (box-scroll-offset c)
              (decf x sx) (decf y sy)))))
      ;; (an inline box: the origin of its container, which its fragments
      ;; are placed in)
      (if (eq (box-kind box) :inline)
          (values x y (nreverse clips))
          (values (+ x (box-x box)) (+ y (box-y box)) (nreverse clips))))))
