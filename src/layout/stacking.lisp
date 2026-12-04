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

(defpackage :clairn/layout/stacking
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:*box-styles-generation* #:*layer-piece* #:box
                #:box-border-bottom #:box-border-left #:box-border-right #:box-border-top
                #:box-children #:box-container #:box-height #:box-kind #:box-lines #:box-node
                #:box-parent #:box-plist #:box-scroll-offset #:box-style #:box-width #:box-x
                #:box-y #:containing-block-mode #:cv-contained-p #:frag #:frag-box #:frag-height
                #:frag-kind #:frag-width #:frag-x #:frag-y #:inline-level-p #:line #:line-fragments
                #:line-height #:line-width #:line-x #:line-y #:position-mode #:sref)
  (:import-from :clairn/layout/tree #:*cv-stacking*)
  (:import-from :clairn/layout/transform #:box-accumulated-3d #:box-backface-hidden-p
                #:box-in-3d-context-p #:box-preserves-3d-p #:m4-apply #:raw-none-p)
  (:import-from :clairn/css #:+background-color+ #:+background-image+ #:+clip-path+ #:+contain+
                #:+filter+ #:+float+ #:+isolation+ #:+mask-image+ #:+mix-blend-mode+ #:+opacity+
                #:+order+ #:+overflow-x+ #:+overflow-y+ #:+position+ #:+transform-style+
                #:+will-change+ #:+z-index+ #:color #:color-a #:color-p #:transformed-style-p
                #:used-color #:value-keyword)
  (:export #:box-clips-p #:box-hit-extent #:box-paint-children #:flex-or-grid-item-p #:fragment-layer
           #:layer-3d-chain #:layer-box #:layer-placement #:layered-box-p #:piece-of-box-p
           #:point-in-polygon-p #:stacking-context-p #:stacking-layers))
(in-package :clairn/layout/stacking)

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

(defun stacking-context-p (box)
  "True when BOX makes a stacking context (the viewport is the root one)."
  (let ((kind (box-kind box)))
    (cond ((eq kind :viewport) t)
          ((member kind '(:text :marker :br)) nil)
          ((style-stacking-context-p box) t)
          ;; (the boxes of the top layer: modal dialogs and their ::backdrop,
          ;; children of the viewport.  Its plist, long, is not looked at
          ;; for the others)
          ((let ((parent (box-parent box)))
             (and parent (or (eq (box-kind parent) :viewport) (null (box-node parent)))
                  (getf (box-plist box) :top-layer)))
           t)
          (t nil))))

(defun style-stacking-context-p (box)
  "True when the style of BOX (not a text box) makes it a stacking context."
  (let ((style (box-style box)))
    (cond
      ((or (null style) (null (box-node box))) nil)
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
             (raw-mentions-p (sref style +contain+) '(:paint :layout :strict :content))
             ;; (content-visibility: hidden and auto contain paint)
             (and *cv-stacking* (cv-contained-p style))))))))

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

(defun stacking-layer-lists (context)
  "The layers of the stacking context CONTEXT: those with negative
z-index, and the others (two values, each list ordered by z-index, then
tree order).  Computed once for a laid out box (until the styles of the
boxes change in place: *BOX-STYLES-GENERATION*); painting and each hit test
ask for them."
  (let ((cached (getf (box-plist context) :layer-lists)))
    (if (and cached (eql (first cached) *box-styles-generation*))
        (values (second cached) (third cached))
        (multiple-value-bind (negative others) (compute-stacking-layer-lists context)
          (setf (getf (box-plist context) :layer-lists)
                (list *box-styles-generation* negative others))
          (values negative others)))))

(defun compute-stacking-layer-lists (context)
  (let ((found '())
        ;; (counts the layers found, and the boxes of the top layer passed:
        ;; a box under which it stays the same has no layer under it, which
        ;; is kept in its plist, :no-stacking-layers, for the next time)
        (events 0)
        (stack (list (box-paint-children context))))
    ;; tree order without recursion: a stack of the lists of siblings to do
    ;; (and of (:done box . events) after the children of a box)
    (loop while stack
          do (let ((siblings (pop stack)))
               (cond ((null siblings))
                     ((eq (car siblings) :done)
                      (when (= (cddr siblings) events)
                        (setf (getf (box-plist (cadr siblings)) :no-stacking-layers)
                              *box-styles-generation*)))
                     (t
                      (push (rest siblings) stack)
                      (let ((box (first siblings)))
                        (cond ((member (box-kind box) '(:text :br :marker)))
                              ;; painted over everything (PAINT-TOP-LAYER)
                              ((getf (box-plist box) :top-layer) (incf events))
                              (t
                               (when (layered-box-p box) (push box found) (incf events))
                               (unless (or (stacking-context-p box)
                                           (eql (getf (box-plist box) :no-stacking-layers)
                                                *box-styles-generation*))
                                 (push (list* :done box events) stack)
                                 (push (box-paint-children box) stack)))))))))
    (setf found (nreverse found))
    (values (stable-sort (remove-if-not (lambda (b) (minusp (box-layer-z b))) found)
                         #'< :key #'box-layer-z)
            (stable-sort (remove-if (lambda (b) (minusp (box-layer-z b))) found)
                         #'< :key #'box-layer-z))))

(defun stacking-layers (context)
  "The layers of the stacking context CONTEXT in painting order: those
with negative z-index, and the others (each list ordered by z-index, then
tree order); and when CONTEXT preserves 3D, those behind its plane
\(ORDER-3D-LAYERS)."
  (multiple-value-bind (negative others) (stacking-layer-lists context)
    (if (box-preserves-3d-p context)
        (order-3d-layers context negative others)
        (values negative others '()))))

;;; ---- the 3D space of transform-style: preserve-3d
;;;
;;; The layers in the 3D space of a box that preserves 3D are painted (and
;;; hit) in the order of their depth, as in Chrome: one behind the plane of
;;; another first, and those behind the box's own plane before the box.
;;; The space takes in the layers of the boxes in it that preserve 3D too
;;; (at any depth): the root of the space orders them with the others, and
;;; they are painted through the transforms of the boxes between
;;; (LAYER-3D-CHAIN).  Two that cross are cut where they meet and the
;;; pieces ordered.  A piece of a layer is a list (box x0 y0 x1 y1
;;; [polygon]): only that rectangle of the box (in its coordinates, before
;;; its transform) is painted or hit, and of it only the convex POLYGON (a
;;; list of (u . v)) when the cut is not along the box's axes (LAYER-BOX,
;;; *LAYER-PIECE* in box.lisp).

(defun layer-box (layer)
  "The box of the LAYER of STACKING-LAYERS (a box or a piece of one)."
  (if (consp layer) (car layer) layer))

(defun piece-of-box-p (box)
  "The rectangle x0 y0 x1 y1 of BOX that *LAYER-PIECE* keeps, and the
polygon in it (or NIL); NIL when it keeps all of BOX."
  (let ((piece *layer-piece*))
    (when (and piece (eq (car piece) box))
      (values-list (cdr piece)))))

(defun point-in-polygon-p (u v polygon &optional (margin 0d0))
  "True when U, V is in the convex POLYGON (a list of (u . v)) or on it,
or no farther from it than MARGIN."
  (let ((area 0d0))
    (do ((rest polygon (cdr rest)))
        ((null rest))
      (let ((p (car rest)) (q (if (cdr rest) (cadr rest) (first polygon))))
        (incf area (- (* (car p) (cdr q)) (* (car q) (cdr p))))))
    (let ((orientation (if (minusp area) -1d0 1d0)))
      (do ((rest polygon (cdr rest)))
          ((null rest) t)
        (let* ((p (car rest))
               (q (if (cdr rest) (cadr rest) (first polygon)))
               (ex (- (car q) (car p))) (ey (- (cdr q) (cdr p)))
               (length (sqrt (+ (* ex ex) (* ey ey)))))
          (when (and (> length 1d-12)
                     (< (/ (* orientation (- (* ex (- v (cdr p))) (* ey (- u (car p))))) length)
                        (- (+ margin 1d-9))))
            (return nil)))))))

(defun layer-3d-chain (box context)
  "The boxes between the layer BOX in the 3D space of the stacking context
CONTEXT and CONTEXT (boxes that preserve 3D, which BOX is painted
through), outermost first: NIL when BOX's containing block is CONTEXT."
  (when (and (box-in-3d-context-p box) (box-preserves-3d-p context))
    (let ((chain '()))
      (do ((c (box-container box) (box-container c)))
          ((or (null c) (eq c context)) (and c chain))
        (push c chain)))))

(defun stacking-parent (box)
  "The stacking context of which BOX is a layer."
  (do ((b (box-parent box) (box-parent b)))
      ((or (null b) (stacking-context-p b)) b)))

(defun nested-3d-space-p (box)
  "True when BOX, which preserves 3D, is a layer in the 3D space of its
containing block, and so on up to the root of the space: the root orders
and paints the layers of BOX's space."
  (let ((b box))
    (loop
      (let ((k (box-container b)))
        (unless (and k (box-in-3d-context-p b) (eq (stacking-parent b) k))
          (return nil))
        (if (box-in-3d-context-p k)
            (setf b k)
            (return t))))))

(defun space-3d-members (context layers)
  "The LAYERS of CONTEXT in its 3D space."
  (remove-if-not (lambda (b) (and (eq (box-container b) context) (box-in-3d-context-p b)))
                 layers))

(defstruct (plane-3d (:constructor make-plane-3d (box index x0 y0 x1 y1 matrix)))
  box index x0 y0 x1 y1 matrix
  ;; the convex polygon of a piece cut along a slanting line (NIL: the
  ;; rectangle); EMPTY: a box that paints nothing of its own (only its
  ;; layers in the space): it is not cut and does not cut or cover others
  (polygon nil) (empty nil)
  ;; the corners (x y z, divided by w) and the normal toward the viewer
  ;; with a point of the plane (nx ny nz ox oy oz)
  (corners nil) (normal nil))

(defun plane-3d-point (plane u v)
  "The point U, V of PLANE's box in the space: x y z (seen along -z)."
  (multiple-value-bind (x y z w) (m4-apply (plane-3d-matrix plane) u v 0d0)
    (when (< w 1d-6) (setf w 1d-6))
    (values (/ x w) (/ y w) (/ z w))))

(defun plane-3d-outline (plane)
  "The corners of PLANE in its box's coordinates: a list of (u . v)."
  (or (plane-3d-polygon plane)
      (let ((x0 (plane-3d-x0 plane)) (y0 (plane-3d-y0 plane))
            (x1 (plane-3d-x1 plane)) (y1 (plane-3d-y1 plane)))
        (list (cons x0 y0) (cons x1 y0) (cons x1 y1) (cons x0 y1)))))

(defun plane-3d-setup (plane)
  (setf (plane-3d-corners plane)
        (mapcar (lambda (uv)
                  (multiple-value-list (plane-3d-point plane (car uv) (cdr uv))))
                (plane-3d-outline plane)))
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

(defun half-polygon (points a b c sign)
  "The part of the convex polygon POINTS (a list of (u . v)) where SIGN
times a u + b v + c is not negative (Sutherland-Hodgman)."
  (let ((out '()))
    (do ((rest points (cdr rest)))
        ((null rest))
      (let* ((p (car rest))
             (q (if (cdr rest) (cadr rest) (first points)))
             (sp (* sign (+ (* a (car p)) (* b (cdr p)) c)))
             (sq (* sign (+ (* a (car q)) (* b (cdr q)) c))))
        (when (>= sp 0) (push p out))
        (when (or (and (> sp 0) (< sq 0)) (and (< sp 0) (> sq 0)))
          (let ((k (/ sp (- sp sq))))
            (push (cons (+ (car p) (* k (- (car q) (car p))))
                        (+ (cdr p) (* k (- (cdr q) (cdr p)))))
                  out)))))
    (nreverse out)))

(defun polygon-plane-piece (plane points)
  "The piece of PLANE that is the convex polygon POINTS of its box: its
rectangle, and the polygon unless it is that rectangle."
  (let* ((x0 (reduce #'min points :key #'car)) (y0 (reduce #'min points :key #'cdr))
         (x1 (reduce #'max points :key #'car)) (y1 (reduce #'max points :key #'cdr))
         (piece (make-plane-3d (plane-3d-box plane) (plane-3d-index plane)
                               x0 y0 x1 y1 (plane-3d-matrix plane))))
    (flet ((near (a b) (< (abs (- a b)) 1d-6)))
      (unless (and (= (length points) 4)
                   (every (lambda (p)
                            (and (or (near (car p) x0) (near (car p) x1))
                                 (or (near (cdr p) y0) (near (cdr p) y1))))
                          points))
        (setf (plane-3d-polygon piece) points)))
    (plane-3d-setup piece)))

(defun plane-3d-split (plane by)
  "PLANE cut in two by the plane of BY, when it crosses it by more than
half a pixel on both sides: the two pieces (the one with the first
corner first), else NIL."
  (destructuring-bind (nx ny nz ox oy oz) (plane-3d-normal by)
    (flet ((side (u v)
             ;; (the side of the point U, V times its w: linear in U, V)
             (multiple-value-bind (x y z w) (m4-apply (plane-3d-matrix plane) u v 0d0)
               (+ (* nx (- x (* w ox))) (* ny (- y (* w oy))) (* nz (- z (* w oz)))))))
      (let* ((c (side 0d0 0d0)) (a (- (side 1d0 0d0) c)) (b (- (side 0d0 1d0) c))
             (w (- (plane-3d-x1 plane) (plane-3d-x0 plane)))
             (h (- (plane-3d-y1 plane) (plane-3d-y0 plane))))
        ;; (a line all but along an axis of the box: along it)
        (cond ((<= (abs (* b h)) (* 1d-3 (abs (* a w)))) (setf b 0d0))
              ((<= (abs (* a w)) (* 1d-3 (abs (* b h)))) (setf a 0d0)))
        (let ((scale (sqrt (+ (* a a) (* b b)))))
          (when (> scale 1d-12)
            (let* ((outline (plane-3d-outline plane))
                   ;; (how far each corner is from the line, in px of the box)
                   (distances (mapcar (lambda (p) (/ (+ (* a (car p)) (* b (cdr p)) c) scale))
                                      outline))
                   (sign (if (plusp (first distances)) 1 -1)))
              (when (and (> (reduce #'max distances) 0.5d0)
                         (< (reduce #'min distances) -0.5d0))
                (let ((one (half-polygon outline a b c sign))
                      (other (half-polygon outline a b c (- sign))))
                  (when (and (cddr one) (cddr other))
                    (list (polygon-plane-piece plane one)
                          (polygon-plane-piece plane other))))))))))))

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
  (let ((corners (plane-3d-corners plane)))
    (/ (reduce #'+ corners :key #'third) (max 1 (length corners)))))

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
               (unless (or (eq p own) (plane-3d-empty p))
                 (dolist (q planes)
                   (when (and (not (eq p q)) (not (plane-3d-empty q)) (plane-3d-normal q)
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
            do (when (and (not (plane-3d-empty (svref vec i)))
                          (not (plane-3d-empty (svref vec j)))
                          (plane-3d-overlap-p (svref vec i) (svref vec j)))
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
OTHERS of it in tree and z-index order: the layers in its space (with
those of the boxes in it that preserve 3D) ordered by their depth (or
pieces of them), and those behind CONTEXT's own plane apart: (values
negative others behind).  When CONTEXT is in the space of its containing
block, the root of the space paints its layers in it."
  (when (nested-3d-space-p context)
    (let ((in (space-3d-members context (append negative others))))
      (return-from order-3d-layers
        (values (remove-if (lambda (b) (member b in)) negative)
                (remove-if (lambda (b) (member b in)) others)
                '()))))
  (let ((members '())
        (stack (space-3d-members context (append negative others))))
    ;; in tree order, each followed by the layers in the space of those
    ;; that preserve 3D (not those whose back is turned)
    (loop while stack
          do (let ((b (pop stack)))
               (unless (box-backface-hidden-p b) (push b members))
               (when (box-preserves-3d-p b)
                 (multiple-value-bind (n o) (stacking-layer-lists b)
                   (setf stack (append (space-3d-members b (append n o)) stack))))))
    (setf members (nreverse members))
    (if (null members)
        (values negative others '())
        (let* ((index -1)
               (own (plane-3d-setup
                     (make-plane-3d context -1 0d0 0d0 (box-width context)
                                    (box-height context) (box-accumulated-3d context))))
               (planes (cons own
                             (mapcar (lambda (b)
                                       (let ((plane (make-plane-3d
                                                     b (incf index) 0d0 0d0 (box-width b)
                                                     (box-height b) (box-accumulated-3d b))))
                                         (when (and (box-preserves-3d-p b)
                                                    (not (box-paints-plane-p b)))
                                           (setf (plane-3d-empty plane) t))
                                         (plane-3d-setup plane)))
                                     members)))
               (order (planes-back-to-front
                       (stable-sort (cut-crossing-planes planes own) #'< :key #'plane-3d-index)))
               (at (position own order)))
          (flet ((layer (plane)
                   (let ((box (plane-3d-box plane))
                         (x0 (plane-3d-x0 plane)) (y0 (plane-3d-y0 plane))
                         (x1 (plane-3d-x1 plane)) (y1 (plane-3d-y1 plane)))
                     (cond ((plane-3d-polygon plane)
                            (list box x0 y0 x1 y1 (plane-3d-polygon plane)))
                           ((and (= x0 0d0) (= y0 0d0)
                                 (= x1 (box-width box)) (= y1 (box-height box)))
                            box)
                           (t (list box x0 y0 x1 y1))))))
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

;;; ---- where the hit test can find something in a subtree

(defun box-hit-extent (box)
  "The rectangle x0, y0, x1, y1 (relative to the border box of BOX, which
it contains) outside of which HIT-TEST finds nothing in BOX's subtree but
for its layers (LAYERED-BOX-P, hit through their stacking contexts): its
border box when it clips, else that and its lines and the extents of its
children that are not layers.  Computed once for a laid out box."
  (let ((cached (getf (box-plist box) :hit-extent)))
    (if cached
        (values (svref cached 0) (svref cached 1) (svref cached 2) (svref cached 3))
        (let ((x0 0d0) (y0 0d0) (x1 (box-width box)) (y1 (box-height box)))
          (labels ((note (ax ay bx by)
                     (setf x0 (min x0 ax) y0 (min y0 ay) x1 (max x1 bx) y1 (max y1 by)))
                   (note-box (child dx dy)
                     (multiple-value-bind (a b c d) (box-hit-extent child)
                       (note (+ dx a) (+ dy b) (+ dx c) (+ dy d))))
                   (note-children (parent)
                     ;; (the children of an inline box are placed relative
                     ;; to the same container, as HIT-TEST's HIT-PHASE)
                     (dolist (child (box-children parent))
                       (cond ((member (box-kind child) '(:text :br :marker)))
                             ((layered-box-p child))
                             ((eq (box-kind child) :inline) (note-children child))
                             ((and (inline-level-p child)
                                   (not (eq (box-kind child) :ruby-text))
                                   (or (null (box-style child))
                                       (eq (sref (box-style child) +float+) :none))))
                             (t (note-box child (box-x child) (box-y child)))))))
            (unless (box-clips-p box)
              (dolist (line (box-lines box))
                (note (line-x line) (line-y line)
                      (+ (line-x line) (line-width line)) (+ (line-y line) (line-height line)))
                (dolist (frag (line-fragments line))
                  (let ((fbox (frag-box frag)))
                    (if (eq (frag-kind frag) :atomic)
                        (note-box fbox (box-x fbox) (box-y fbox))
                        (note (frag-x frag) (frag-y frag)
                              (+ (frag-x frag) (frag-width frag))
                              (+ (frag-y frag) (frag-height frag)))))))
              (note-children box)))
          (setf (getf (box-plist box) :hit-extent) (vector x0 y0 x1 y1))
          (values x0 y0 x1 y1)))))

(defun box-clips-p (box)
  (let ((style (box-style box)))
    (and style (not (eq (box-kind box) :viewport))
         (or (not (eq (sref style +overflow-x+) :visible))
             (not (eq (sref style +overflow-y+) :visible)))
         (not (getf (box-plist box) :no-clip)))))
