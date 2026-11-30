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
       ;; (transform, contain and clip-path do not apply to an inline
       ;; box, or are not painted on one)
       (let ((z (sref style +z-index+)))
         (or (and (integerp z) (not (eq (sref style +position+) :static)))
             (member (sref style +position+) '(:fixed :sticky))
             (let ((opacity (sref style +opacity+)))
               (and (realp opacity) (< opacity 1)))
             (eq (sref style +isolation+) :isolate)
             (not (member (sref style +mix-blend-mode+) '(:normal nil)))
             (not (equal (sref style +mask-image+) '(:none)))
             (raw-mentions-p (sref style +will-change+) '(:opacity :z-index :isolation)))))
      (t
       (let ((position (sref style +position+))
             (z (sref style +z-index+))
             (opacity (sref style +opacity+)))
         (or (member position '(:fixed :sticky))
             (and (integerp z)
                  (or (not (eq position :static)) (flex-or-grid-item-p box)))
             (and (realp opacity) (< opacity 1))
             (transformed-style-p style)
             (eq (sref style +transform-style+) :preserve-3d)
             (not (raw-none-p (sref style +filter+)))
             (not (raw-none-p (sref style +clip-path+)))
             (eq (sref style +isolation+) :isolate)
             (not (member (sref style +mix-blend-mode+) '(:normal nil)))
             (not (equal (sref style +mask-image+) '(:none)))
             (raw-mentions-p (sref style +will-change+)
                             '(:transform :opacity :filter :translate :rotate :scale :z-index
                               :isolation))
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
    (let ((negative (stable-sort (remove-if-not (lambda (b) (minusp (box-layer-z b))) found)
                                 #'< :key #'box-layer-z))
          (others (stable-sort (remove-if (lambda (b) (minusp (box-layer-z b))) found)
                               #'< :key #'box-layer-z)))
      (if (box-preserves-3d-p context)
          (order-3d-layers context negative others)
          (values negative others '())))))

;;; ---- the 3D space of transform-style: preserve-3d
;;;
;;; The layers of a box that preserves 3D, in its space, are painted (and
;;; hit) in the order of their depth, as in Chrome: one behind the plane of
;;; another first, and those behind the box's own plane before the box.
;;; Two that cross are cut where they meet (when that is a line across or
;;; down the box) and the pieces ordered.  A piece of a layer is a list
;;; (box x0 y0 x1 y1): only that rectangle of the box (in its coordinates,
;;; before its transform) is painted or hit (LAYER-BOX, *LAYER-PIECE* in
;;; box.lisp).

(defun layer-box (layer)
  "The box of the LAYER of STACKING-LAYERS (a box or a piece of one)."
  (if (consp layer) (car layer) layer))

(defun piece-of-box-p (box)
  "The rectangle x0 y0 x1 y1 of BOX that *LAYER-PIECE* keeps, or NIL."
  (let ((piece *layer-piece*))
    (when (and piece (eq (car piece) box))
      (values-list (cdr piece)))))

(defstruct (plane-3d (:constructor make-plane-3d (box index x0 y0 x1 y1 matrix)))
  box index x0 y0 x1 y1 matrix
  ;; the corners (x y z, divided by w) and the normal toward the viewer
  ;; with a point of the plane (nx ny nz ox oy oz)
  (corners nil) (normal nil))

(defun plane-3d-point (plane u v)
  "The point U, V of PLANE's box in the space: x y z (seen along -z)."
  (multiple-value-bind (x y z w) (m4-apply (plane-3d-matrix plane) u v 0d0)
    (when (< w 1d-6) (setf w 1d-6))
    (values (/ x w) (/ y w) (/ z w))))

(defun plane-3d-setup (plane)
  (let ((x0 (plane-3d-x0 plane)) (y0 (plane-3d-y0 plane))
        (x1 (plane-3d-x1 plane)) (y1 (plane-3d-y1 plane)))
    (setf (plane-3d-corners plane)
          (mapcar (lambda (uv)
                    (multiple-value-list (plane-3d-point plane (car uv) (cdr uv))))
                  (list (cons x0 y0) (cons x1 y0) (cons x1 y1) (cons x0 y1)))))
  ;; (the normal from the box's own axes, so that a thin piece has one)
  (multiple-value-bind (ox oy oz) (plane-3d-point plane 0d0 0d0)
    (multiple-value-bind (ax ay az) (plane-3d-point plane 1d0 0d0)
      (multiple-value-bind (bx by bz) (plane-3d-point plane 0d0 1d0)
        (let* ((ux (- ax ox)) (uy (- ay oy)) (uz (- az oz))
               (vx (- bx ox)) (vy (- by oy)) (vz (- bz oz))
               (nx (- (* uy vz) (* uz vy)))
               (ny (- (* uz vx) (* ux vz)))
               (nz (- (* ux vy) (* uy vx)))
               (len (sqrt (+ (* nx nx) (* ny ny) (* nz nz)))))
          (setf (plane-3d-normal plane)
                (unless (< len 1d-12)
                  (let ((k (/ (if (minusp nz) -1d0 1d0) len)))
                    (list (* k nx) (* k ny) (* k nz) ox oy oz))))))))
  plane)

(defun plane-3d-where (plane other)
  "Where OTHER is from the plane of PLANE: :front (toward the viewer),
:behind, :on (in it), :across, or NIL (PLANE has no plane)."
  (when (plane-3d-normal plane)
    (destructuring-bind (nx ny nz ox oy oz) (plane-3d-normal plane)
      (let ((front nil) (behind nil) (eps 0.05d0))
        (dolist (c (plane-3d-corners other))
          (let ((s (+ (* nx (- (first c) ox)) (* ny (- (second c) oy)) (* nz (- (third c) oz)))))
            (cond ((> s eps) (setf front t))
                  ((< s (- eps)) (setf behind t)))))
        (cond ((and front behind) :across)
              (front :front)
              (behind :behind)
              (t :on))))))

(defun plane-3d-overlap-p (p q)
  "True when P and Q, as they are seen, may cover each other."
  (flet ((extent (plane)
           (let ((corners (plane-3d-corners plane)))
             (values (reduce #'min corners :key #'first) (reduce #'min corners :key #'second)
                     (reduce #'max corners :key #'first) (reduce #'max corners :key #'second)))))
    (multiple-value-bind (px0 py0 px1 py1) (extent p)
      (multiple-value-bind (qx0 qy0 qx1 qy1) (extent q)
        (and (> (- (min px1 qx1) (max px0 qx0)) 0.5d0)
             (> (- (min py1 qy1) (max py0 qy0)) 0.5d0))))))

(defun plane-3d-split (plane by)
  "PLANE cut in two by the plane of BY, when it crosses it along a line
across or down PLANE's box: the two pieces, else NIL."
  (destructuring-bind (nx ny nz ox oy oz) (plane-3d-normal by)
    (flet ((side (u v)
             ;; (the side of the point U, V times its w: linear in U, V)
             (multiple-value-bind (x y z w) (m4-apply (plane-3d-matrix plane) u v 0d0)
               (+ (* nx (- x (* w ox))) (* ny (- y (* w oy))) (* nz (- z (* w oz))))))
           (piece (x0 y0 x1 y1)
             (plane-3d-setup (make-plane-3d (plane-3d-box plane) (plane-3d-index plane)
                                            x0 y0 x1 y1 (plane-3d-matrix plane)))))
      (let* ((c (side 0d0 0d0)) (a (- (side 1d0 0d0) c)) (b (- (side 0d0 1d0) c))
             (x0 (plane-3d-x0 plane)) (y0 (plane-3d-y0 plane))
             (x1 (plane-3d-x1 plane)) (y1 (plane-3d-y1 plane))
             (da (abs (* a (- x1 x0)))) (db (abs (* b (- y1 y0)))))
        (cond ((and (> da 1d-9) (<= db (* 1d-3 da)))
               ;; a line down the box
               (let ((u (/ (- c) a)))
                 (when (< (+ x0 0.5d0) u (- x1 0.5d0))
                   (list (piece x0 y0 u y1) (piece u y0 x1 y1)))))
              ((and (> db 1d-9) (<= da (* 1d-3 db)))
               ;; a line across it
               (let ((v (/ (- c) b)))
                 (when (< (+ y0 0.5d0) v (- y1 0.5d0))
                   (list (piece x0 y0 x1 v) (piece x0 v x1 y1))))))))))

(defun plane-3d-before-p (p q)
  "True when P is painted before Q (Q is in front of it); the second value
is true when that is known."
  (let ((where (plane-3d-where p q)))
    (case where
      (:front (values t t))
      (:behind (values nil t))
      (t (case (and (not (eq where :on)) (plane-3d-where q p))
           (:front (values nil t))
           (:behind (values t t))
           (t (values nil nil)))))))

(defun plane-3d-depth (plane)
  (/ (reduce #'+ (plane-3d-corners plane) :key #'third) 4))

(defun box-paints-plane-p (box)
  "True when BOX paints something of its own (not its layers): a
background, a border or content."
  (let ((style (box-style box)))
    (or (let ((color (used-color style +background-color+)))
          (and (color-p color) (plusp (color-a color))))
        (not (equal (sref style +background-image+) '(:none)))
        (plusp (+ (box-border-top box) (box-border-right box)
                  (box-border-bottom box) (box-border-left box)))
        (box-lines box)
        (some (lambda (child) (not (layered-box-p child))) (box-children box)))))

(defun cut-crossing-planes (planes own)
  "PLANES with those that cross each other cut where they meet (but OWN,
which cuts them only when it paints something)."
  (loop with changed = t
        while (and changed (< (length planes) 64))
        do (setf changed nil)
           (block cut
             (dolist (p planes)
               (unless (eq p own)
                 (dolist (q planes)
                   (when (and (not (eq p q)) (plane-3d-normal q)
                              (eq (plane-3d-where q p) :across)
                              (if (eq q own)
                                  (box-paints-plane-p (plane-3d-box own))
                                  (eq (plane-3d-where p q) :across))
                              (plane-3d-overlap-p p q))
                     (let ((pieces (plane-3d-split p q)))
                       (when pieces
                         (setf planes (append (remove p planes) pieces)
                               changed t)
                         (return-from cut)))))))))
  planes)

(defun planes-back-to-front (planes)
  "PLANES (in tree order) in the order they are painted: each after those
behind it that it covers, else in tree order; in a cycle, the farthest
first."
  (let* ((vec (coerce planes 'vector))
         (n (length vec))
         (before (make-array n :initial-element '()))
         (done (make-array n :initial-element nil))
         (order '()))
    (dotimes (i n)
      (loop for j from (1+ i) below n
            do (when (plane-3d-overlap-p (svref vec i) (svref vec j))
                 (multiple-value-bind (first known) (plane-3d-before-p (svref vec i) (svref vec j))
                   (when known
                     (if first
                         (push i (svref before j))
                         (push j (svref before i))))))))
    (dotimes (k n (nreverse order))
      (let ((next (or (loop for i below n
                            when (and (not (svref done i))
                                      (every (lambda (b) (svref done b)) (svref before i)))
                              return i)
                      (let ((best nil))
                        (dotimes (i n best)
                          (unless (or (svref done i)
                                      (and best (>= (plane-3d-depth (svref vec i))
                                                    (plane-3d-depth (svref vec best)))))
                            (setf best i)))))))
        (setf (svref done next) t)
        (push (svref vec next) order)))))

(defun order-3d-layers (context negative others)
  "STACKING-LAYERS of CONTEXT, which preserves 3D, from NEGATIVE and
OTHERS of it in tree and z-index order: the layers in its space ordered by
their depth (or pieces of them), and those behind CONTEXT's own plane
apart: (values negative others behind)."
  (let ((members (remove-if-not (lambda (b)
                                  (and (eq (box-container b) context)
                                       (box-in-3d-context-p b)
                                       (not (box-backface-hidden-p b))))
                                (append negative others))))
    (if (null members)
        (values negative others '())
        (let* ((index -1)
               (own (plane-3d-setup
                     (make-plane-3d context -1 0d0 0d0 (box-width context)
                                    (box-height context) (box-accumulated-3d context))))
               (planes (cons own
                             (mapcar (lambda (b)
                                       (plane-3d-setup
                                        (make-plane-3d b (incf index) 0d0 0d0 (box-width b)
                                                       (box-height b) (box-accumulated-3d b))))
                                     members)))
               (order (planes-back-to-front
                       (stable-sort (cut-crossing-planes planes own) #'< :key #'plane-3d-index)))
               (at (position own order)))
          (flet ((layer (plane)
                   (let ((box (plane-3d-box plane)))
                     (if (and (= (plane-3d-x0 plane) 0d0) (= (plane-3d-y0 plane) 0d0)
                              (= (plane-3d-x1 plane) (box-width box))
                              (= (plane-3d-y1 plane) (box-height box)))
                         box
                         (list box (plane-3d-x0 plane) (plane-3d-y0 plane)
                               (plane-3d-x1 plane) (plane-3d-y1 plane))))))
            (let ((front (mapcar #'layer (subseq order (1+ at))))
                  (out '()) (placed nil))
              ;; (the other layers stay; those of the space where the first was)
              (dolist (layer others)
                (cond ((not (member layer members)) (push layer out))
                      ((not placed) (setf placed t) (dolist (f front) (push f out)))))
              (unless placed (dolist (f front) (push f out)))
              (values (remove-if (lambda (b) (member b members)) negative)
                      (nreverse out)
                      (mapcar #'layer (subseq order 0 at)))))))))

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
      (setf mode (containing-block-mode mode c))
      (push (cons c (and (eq mode :normal) (box-clips-p c))) chain)
      (when (eq c context) (return))
      (when (eq mode :normal) (setf mode (position-mode c))))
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
