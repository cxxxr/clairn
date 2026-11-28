;;;; Paint: from the laid-out box tree to a display list.
;;;;
;;;; The display list is a vector of items in painting order; an item is a
;;;; simple-vector whose first element names it (coordinates are page
;;;; coordinates in px):
;;;;
;;;;   #(:rect x y w h color)
;;;;   #(:border x y w h widths colors styles)     each a list: top right bottom left
;;;;   #(:text x y w h string start end font color baseline-y)
;;;;   #(:image x y w h image)
;;;;   #(:gradient x y w h gradient)
;;;;   #(:clip x y w h)  ...  #(:unclip)           what is between is clipped
;;;;   #(:fixed)  ...  #(:unfixed)                 does not move when the page scrolls
;;;;
;;;; RENDER draws a display list on a canvas of the platform.

(defpackage :clairn.paint
  (:use :cl :clairn.util :clairn.css :clairn.layout)
  (:export #:paint-document #:render-display-list #:canvas-background
           #:*image-for-url*))

(in-package :clairn.paint)

(defvar *items* nil "The display list being made (an adjustable vector).")

(defvar *image-for-url* nil
  "A function of a URL string that returns the decoded image, or NIL.")

(defmacro sref (style index) `(svref ,style ,index))

(declaim (inline emit))
(defun emit (&rest values)
  (vector-push-extend (coerce values 'simple-vector) *items*))

(defun visible-p (style)
  (eq (sref style +visibility+) :visible))

(defun transparent-p (color)
  (and (color-p color) (zerop (color-a color))))

;;; ---- backgrounds and borders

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

(defun paint-background (style x y w h &optional (bx x) (by y) (bw w) (bh h))
  "Paint the background of STYLE in the border box X,Y,W,H.  BX..BH is the
positioning area (the padding box), when it differs."
  (let ((color (used-color style +background-color+)))
    (unless (transparent-p color)
      (emit :rect x y w h color)))
  (let ((images (sref style +background-image+)))
    (unless (and (null (cdr images)) (eq (car images) :none))
      ;; layers are painted last to first
      (loop for i from (1- (length images)) downto 0
            do (let ((image (nth i images)))
                 (cond
                   ((gradient-p image)
                    (emit :gradient x y w h image))
                   ((css-url-p image)
                    (let ((decoded (and *image-for-url*
                                        (funcall *image-for-url* (css-url-string image)))))
                      (when decoded
                        (paint-background-image
                         decoded x y w h bx by bw bh
                         (nth-or-last i (sref style +background-position+))
                         (nth-or-last i (sref style +background-size+))
                         (nth-or-last i (sref style +background-repeat+))))))))))))

(defun paint-background-image (image x y w h bx by bw bh position size repeat)
  (let ((iw (coerce (clairn.platform:image-width image) 'double-float))
        (ih (coerce (clairn.platform:image-height image) 'double-float)))
    (when (and (plusp iw) (plusp ih))
      (multiple-value-bind (dw dh) (background-image-size iw ih size bw bh)
        (when (and (>= dw 0.5d0) (>= dh 0.5d0))
          (let* ((px (+ bx (resolve-lp (car position) (- bw dw) 0d0)))
                 (py (+ by (resolve-lp (cdr position) (- bh dh) 0d0)))
                 (repeat-x (not (eq (car repeat) :no-repeat)))
                 (repeat-y (not (eq (cdr repeat) :no-repeat)))
                 (x0 (if repeat-x (- px (* dw (fceiling (/ (- px x) dw)))) px))
                 (y0 (if repeat-y (- py (* dh (fceiling (/ (- py y) dh)))) py))
                 (x1 (if repeat-x (+ x w) (+ px dw)))
                 (y1 (if repeat-y (+ y h) (+ py dh)))
                 (count 0))
            (emit :clip x y w h)
            (loop for ty = y0 then (+ ty dh)
                  while (< ty y1)
                  do (loop for tx = x0 then (+ tx dw)
                           while (< tx x1)
                           do (emit :image tx ty dw dh image)
                              (incf count)
                              (when (> count 4000) (return)))
                     (when (> count 4000) (return)))
            (emit :unclip)))))))

(defun paint-border (box style x y w h)
  (let ((top (box-border-top box)) (right (box-border-right box))
        (bottom (box-border-bottom box)) (left (box-border-left box)))
    (when (or (plusp top) (plusp right) (plusp bottom) (plusp left))
      (emit :border x y w h
            (list top right bottom left)
            (list (used-color style +border-top-color+) (used-color style +border-right-color+)
                  (used-color style +border-bottom-color+) (used-color style +border-left-color+))
            (list (sref style +border-top-style+) (sref style +border-right-style+)
                  (sref style +border-bottom-style+) (sref style +border-left-style+))))))

(defun paint-box-decorations (box x y)
  "Background and border of BOX, whose border box is at X, Y."
  (let ((style (box-style box)))
    (when (and style (visible-p style) (box-node box)
               (not (member (box-kind box) '(:text :marker :br :viewport))))
      (let ((w (box-width box)) (h (box-height box)))
        (unless (root-or-body-background-propagated-p box)
          (paint-background style x y w h
                            (+ x (box-border-left box)) (+ y (box-border-top box))
                            (- w (box-border-left box) (box-border-right box))
                            (- h (box-border-top box) (box-border-bottom box))))
        (paint-border box style x y w h)))))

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

(defun paint-text-fragment (frag ox oy)
  (let* ((box (frag-box frag))
         (style (box-style box)))
    (when (and (visible-p style) (> (frag-end frag) (frag-start frag)))
      (let* ((font (frag-font frag))
             (x (+ ox (frag-x frag)))
             (y (+ oy (frag-y frag)))
             (baseline (+ oy (frag-baseline frag)))
             (color (sref style +color+)))
        (emit :text x y (frag-width frag) (frag-height frag)
              (box-text box) (frag-start frag) (frag-end frag) font color baseline)
        (dolist (decoration (decoration-lines box))
          (destructuring-bind (line decoration-color line-style) decoration
            (declare (ignorable line-style))
            (let* ((thickness (max 1d0 (fround (/ (clairn.platform:font-size font) 16d0))))
                   (ly (ecase line
                         (:underline (+ baseline (max 1d0 (clairn.platform:font-underline-offset
                                                           font))))
                         (:overline (- baseline (clairn.platform:font-ascent font)))
                         (:line-through (- baseline
                                           (* 0.55d0 (clairn.platform:font-x-height font)))))))
              (emit :rect x (ffloor ly) (frag-width frag) thickness
                    (if (color-p decoration-color) decoration-color color)))))))))

(defun paint-marker (box x y)
  (let ((style (box-style box)))
    (when (and (box-font box) (box-text box) (visible-p style))
      (emit :text x y (box-width box) (box-height box)
            (box-text box) 0 (length (box-text box)) (box-font box) (sref style +color+)
            (+ y (or (box-baseline box) 0d0))))))

;;; ---- replaced content

(defun paint-replaced (box x y)
  (let* ((style (box-style box))
         (cx (+ x (box-border-left box) (box-padding-left box)))
         (cy (+ y (box-border-top box) (box-padding-top box)))
         (cw (box-content-width box))
         (ch (box-content-height box))
         (image (box-image box)))
    (when (visible-p style)
      (cond
        (image
         (let* ((iw (coerce (clairn.platform:image-width image) 'double-float))
                (ih (coerce (clairn.platform:image-height image) 'double-float))
                (fit (sref style +object-fit+)))
           (if (or (eq fit :fill) (zerop iw) (zerop ih))
               (emit :image cx cy cw ch image)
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
                 (emit :image dx dy dw dh image)
                 (emit :unclip)))))
        (t
         ;; no image: the alt text
         (let* ((node (box-node box))
                (alt (and (clairn.dom:element-p node) (null (box-pseudo box))
                          (clairn.dom:get-attribute node "alt"))))
           (when (and alt (plusp (length alt)) (> cw 4) (> ch 4))
             (let ((font (style-font style)))
               (emit :clip cx cy cw ch)
               (emit :text cx cy cw ch alt 0 (length alt) font (sref style +color+)
                     (+ cy (clairn.platform:font-ascent font)))
               (emit :unclip)))))))))

;;; ---- the traversal

(defun positioned-p (box)
  (let ((style (box-style box)))
    (and style (box-node box)
         (not (member (box-kind box) '(:text :marker :br :viewport)))
         (not (eq (sref style +position+) :static)))))

(defun atomic-paint-p (box)
  "True when BOX is painted as a whole in one phase."
  (let ((style (box-style box)))
    (or (member (box-kind box) '(:inline-block :inline-table :inline-flex :inline-grid
                                 :inline-replaced :replaced :ruby :flex :grid))
        (and style
             (or (not (eq (sref style +overflow-x+) :visible))
                 (not (eq (sref style +overflow-y+) :visible))
                 (not (eq (sref style +float+) :none)))))))

(defun z-index-of (box)
  (let ((z (sref (box-style box) +z-index+)))
    (if (integerp z) z 0)))

(defun clips-p (style)
  (or (not (eq (sref style +overflow-x+) :visible))
      (not (eq (sref style +overflow-y+) :visible))))

(defun collect-positioned (box)
  "The positioned descendants of BOX that it paints: not those inside
another positioned box."
  (let ((result '()))
    (labels ((walk (b)
               (dolist (child (box-children b))
                 (if (positioned-p child)
                     (push child result)
                     (walk child)))))
      (walk box))
    (nreverse result)))

(defun container-origin (box root root-x root-y)
  "The page position of the origin of BOX's coordinates (its container's
border box), given that ROOT's border box is at ROOT-X, ROOT-Y."
  (let ((x 0d0) (y 0d0))
    (do ((c (box-container box) (box-container c)))
        ((or (null c) (eq c root)) (if c (values (+ root-x x) (+ root-y y)) (values x y)))
      (incf x (box-x c))
      (incf y (box-y c)))))

(defun paint-atomic (box x y)
  "Paint BOX and everything in it; its border box is at X, Y."
  (let* ((style (box-style box))
         (positioned (collect-positioned box))
         (negative (remove-if-not (lambda (b) (minusp (z-index-of b))) positioned))
         (others (stable-sort (remove-if (lambda (b) (minusp (z-index-of b))) positioned)
                              #'< :key #'z-index-of))
         (fixed (and style (eq (sref style +position+) :fixed)))
         (opacity (and style (sref style +opacity+))))
    (when (and (realp opacity) (<= opacity 0)) (return-from paint-atomic nil))
    (when fixed (emit :fixed))
    (flet ((paint-positioned (list)
             (dolist (child list)
               (multiple-value-bind (cx cy) (container-origin child box x y)
                 (paint-atomic child (+ cx (box-x child)) (+ cy (box-y child)))))))
      (paint-positioned (stable-sort negative #'< :key #'z-index-of))
      (paint-box-decorations box x y)
      (let ((clip (and style (clips-p style) (not (eq (box-kind box) :viewport)))))
        (when clip
          (emit :clip (+ x (box-border-left box)) (+ y (box-border-top box))
                (- (box-width box) (box-border-left box) (box-border-right box))
                (- (box-height box) (box-border-top box) (box-border-bottom box))))
        (cond ((member (box-kind box) '(:replaced :inline-replaced))
               (paint-replaced box x y))
              (t
               (paint-contents box x y :backgrounds)
               (paint-contents box x y :floats)
               (paint-contents box x y :inline)))
        (when clip (emit :unclip)))
      (paint-positioned others))
    (when fixed (emit :unfixed))))

(defun paint-contents (box x y phase)
  "Paint one PHASE of the contents of BOX (border box at X, Y)."
  (when (and (eq phase :inline) (box-lines box))
    (paint-lines box x y))
  (dolist (child (box-children box))
    (paint-child child x y phase)))

(defun paint-child (child x y phase)
  "CHILD is a box in the coordinates whose origin is at X, Y."
  (cond
    ((positioned-p child))             ; painted by PAINT-ATOMIC of an ancestor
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
       (paint-contents child cx cy phase)))))

(defun paint-lines (box x y)
  (dolist (line (box-lines box))
    ;; backgrounds and borders of inline boxes first, then text and atomics
    (dolist (frag (line-fragments line))
      (when (eq (frag-kind frag) :inline)
        (paint-inline-fragment frag x y)))
    (dolist (frag (line-fragments line))
      (case (frag-kind frag)
        (:text (if (eq (box-kind (frag-box frag)) :marker)
                   (paint-text-fragment frag x y)
                   (paint-text-fragment frag x y)))
        (:atomic
         (let ((atomic (frag-box frag)))
           (unless (positioned-p atomic)
             (paint-atomic atomic (+ x (box-x atomic)) (+ y (box-y atomic))))))))))

(defun paint-inline-fragment (frag ox oy)
  (let* ((box (frag-box frag))
         (style (box-style box)))
    (when (and style (visible-p style) (box-node box))
      (let ((x (+ ox (frag-x frag))) (y (+ oy (frag-y frag)))
            (w (frag-width frag)) (h (frag-height frag)))
        (paint-background style x y w h)
        (let ((top (box-border-top box)) (bottom (box-border-bottom box))
              (left (if (frag-first-p frag) (box-border-left box) 0d0))
              (right (if (frag-last-p frag) (box-border-right box) 0d0)))
          (when (or (plusp top) (plusp bottom) (plusp left) (plusp right))
            (emit :border x y w h (list top right bottom left)
                  (list (used-color style +border-top-color+)
                        (used-color style +border-right-color+)
                        (used-color style +border-bottom-color+)
                        (used-color style +border-left-color+))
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
                                        (and (clairn.dom:element-p node)
                                             (string= (clairn.dom:element-local-name node)
                                                      "body"))))
                                    (box-children root))))
                 (and body (has-background body) (values (box-style body) body)))))))))

(defun paint-document (viewport)
  "The display list of the page whose box tree is VIEWPORT."
  (let ((*items* (make-array 256 :adjustable t :fill-pointer 0))
        (*propagated* nil)
        (root (first (box-children viewport))))
    (when root
      (multiple-value-bind (style box) (canvas-background viewport)
        (when style
          (setf *propagated* box)
          (paint-background style 0d0 0d0
                            (max (box-width viewport) (box-scroll-width viewport))
                            (max (box-height viewport) (box-scroll-height viewport)))))
      (paint-atomic viewport 0d0 0d0))
    (coerce *items* 'simple-vector)))

;;; ---- drawing a display list on a canvas

(defun resolved-gradient-stops (gradient style-color)
  "The stops of GRADIENT as (position r g b a) with positions 0..1."
  (let* ((stops (gradient-stops gradient))
         (n (length stops))
         (positions (make-array n :initial-element nil)))
    (loop for stop in stops
          for i from 0
          do (let ((p (cdr stop)))
               (setf (aref positions i)
                     (cond ((pct-p p) (/ (pct-value p) 100d0))
                           ((realp p) nil)       ; a length: not resolved here
                           (t nil)))))
    (when (plusp n)
      (unless (aref positions 0) (setf (aref positions 0) 0d0))
      (unless (aref positions (1- n)) (setf (aref positions (1- n)) 1d0))
      ;; fill the gaps evenly
      (let ((i 0))
        (loop while (< i n)
              do (if (aref positions i)
                     (incf i)
                     (let ((j i))
                       (loop while (null (aref positions j)) do (incf j))
                       (let ((from (aref positions (1- i))) (to (aref positions j)))
                         (loop for k from i below j
                               do (setf (aref positions k)
                                        (+ from (* (- to from) (/ (- k (1- i)) (- j (1- i)))))))
                         (setf i j)))))))
    (loop for stop in stops
          for i from 0
          collect (let ((c (if (color-p (car stop)) (car stop) style-color)))
                    (list (aref positions i) (color-r c) (color-g c) (color-b c) (color-a c))))))

(defun render-display-list (items canvas &key (scroll-x 0d0) (scroll-y 0d0)
                                           (origin-x 0d0) (origin-y 0d0))
  "Draw the display list ITEMS on CANVAS, the page scrolled by SCROLL-X,
SCROLL-Y and its top left corner at ORIGIN-X, ORIGIN-Y of the canvas."
  (let ((width (clairn.platform:canvas-width canvas))
        (height (clairn.platform:canvas-height canvas))
        (dx (- origin-x scroll-x)) (dy (- origin-y scroll-y))
        (fixed-depth 0))
    (declare (double-float dx dy))
    (loop for item across items
          do (let ((kind (svref item 0)))
               (case kind
                 (:fixed (when (zerop fixed-depth) (setf dx origin-x dy origin-y))
                  (incf fixed-depth))
                 (:unfixed (decf fixed-depth)
                  (when (zerop fixed-depth)
                    (setf dx (- origin-x scroll-x) dy (- origin-y scroll-y))))
                 (:unclip (clairn.platform:canvas-pop-clip canvas))
                 (t
                  (let ((x (+ dx (svref item 1))) (y (+ dy (svref item 2)))
                        (w (svref item 3)) (h (svref item 4)))
                    (cond
                      ((eq kind :clip) (clairn.platform:canvas-push-clip canvas x y w h))
                      ;; nothing to draw outside the canvas
                      ((or (> y height) (< (+ y h) 0) (> x width) (< (+ x w) 0)))
                      (t
                       (ecase kind
                         (:rect
                          (let ((c (svref item 5)))
                            (clairn.platform:canvas-fill-rect
                             canvas x y w h (color-r c) (color-g c) (color-b c) (color-a c))))
                         (:text
                          (let ((c (svref item 9)))
                            (when (color-p c)
                              (clairn.platform:canvas-draw-text
                               canvas (svref item 8) (svref item 5) (svref item 6) (svref item 7)
                               x (+ dy (svref item 10))
                               (color-r c) (color-g c) (color-b c) (color-a c)))))
                         (:image
                          (clairn.platform:canvas-draw-image canvas (svref item 5) x y w h))
                         (:gradient
                          (let ((gradient (svref item 5)))
                            (when (eq (gradient-kind gradient) :linear)
                              (clairn.platform:canvas-fill-gradient
                               canvas x y w h (or (gradient-args gradient) 180d0)
                               (resolved-gradient-stops gradient +black+)))))
                         (:border
                          (render-border canvas x y w h (svref item 5) (svref item 6)
                                         (svref item 7)))))))))))
    canvas))

(defun shade (color factor)
  "COLOR made darker (FACTOR < 1) or lighter."
  (flet ((f (v) (max 0 (min 255 (round (* v factor))))))
    (make-color (f (color-r color)) (f (color-g color)) (f (color-b color)) (color-a color))))

(defun render-border (canvas x y w h widths colors styles)
  (destructuring-bind (top right bottom left) widths
    (destructuring-bind (ct cr cb cl) colors
      (destructuring-bind (st sr sb sl) styles
        (flet ((side (style color rx ry rw rh dark)
                 (when (and (plusp rw) (plusp rh) (not (member style '(:none :hidden)))
                            (color-p color) (plusp (color-a color)))
                   (let ((c (case style
                              ((:inset :groove) (if dark (shade color 0.6) color))
                              ((:outset :ridge) (if dark color (shade color 0.6)))
                              (t color))))
                     (case style
                       ((:dotted :dashed)
                        ;; dashes along the longer direction
                        (let* ((horizontal (>= rw rh))
                               (thickness (if horizontal rh rw))
                               (dash (if (eq style :dotted) thickness (* 3 thickness)))
                               (period (* 2 dash)))
                          (when (plusp period)
                            (loop for offset = 0d0 then (+ offset period)
                                  while (< offset (if horizontal rw rh))
                                  do (if horizontal
                                         (clairn.platform:canvas-fill-rect
                                          canvas (+ rx offset) ry (min dash (- rw offset)) rh
                                          (color-r c) (color-g c) (color-b c) (color-a c))
                                         (clairn.platform:canvas-fill-rect
                                          canvas rx (+ ry offset) rw (min dash (- rh offset))
                                          (color-r c) (color-g c) (color-b c) (color-a c)))))))
                       (:double
                        (let ((horizontal (>= rw rh)))
                          (if horizontal
                              (let ((third (max 1d0 (/ rh 3))))
                                (clairn.platform:canvas-fill-rect
                                 canvas rx ry rw third (color-r c) (color-g c) (color-b c)
                                 (color-a c))
                                (clairn.platform:canvas-fill-rect
                                 canvas rx (- (+ ry rh) third) rw third
                                 (color-r c) (color-g c) (color-b c) (color-a c)))
                              (let ((third (max 1d0 (/ rw 3))))
                                (clairn.platform:canvas-fill-rect
                                 canvas rx ry third rh (color-r c) (color-g c) (color-b c)
                                 (color-a c))
                                (clairn.platform:canvas-fill-rect
                                 canvas (- (+ rx rw) third) ry third rh
                                 (color-r c) (color-g c) (color-b c) (color-a c))))))
                       (t
                        (clairn.platform:canvas-fill-rect
                         canvas rx ry rw rh (color-r c) (color-g c) (color-b c)
                         (color-a c))))))))
          (side st ct x y w top t)
          (side sb cb x (- (+ y h) bottom) w bottom nil)
          (side sl cl x (+ y top) left (max 0d0 (- h top bottom)) t)
          (side sr cr (- (+ x w) right) (+ y top) right (max 0d0 (- h top bottom)) nil))))))
