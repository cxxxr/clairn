;;;; Layout: the box tree.
;;;;
;;;; A BOX is made for each element that is displayed, for each text node,
;;;; and for the anonymous boxes that CSS asks for.  After layout a box has
;;;; its border box (X, Y, WIDTH, HEIGHT) relative to the border box of its
;;;; CONTAINER: the nearest ancestor box that is not an inline box.  The
;;;; inline content of a block container is in LINES, whose fragments are
;;;; positioned relative to that block container.
;;;;
;;;; Lengths are double-floats in CSS px.

(defpackage :clairn.layout
  (:use :cl :clairn.util :clairn.css :clairn.bidi)
  (:import-from :clairn.dom #:element-p #:text-p #:node-parent #:element-style
                #:element-local-name #:get-attribute #:element-box)
  (:export
   #:box #:box-p #:box-kind #:box-node #:box-style #:box-parent #:box-children
   #:box-x #:box-y #:box-width #:box-height
   #:box-margin-top #:box-margin-right #:box-margin-bottom #:box-margin-left
   #:box-border-top #:box-border-right #:box-border-bottom #:box-border-left
   #:box-padding-top #:box-padding-right #:box-padding-bottom #:box-padding-left #:box-gutter
   #:box-lines #:box-text #:box-fragments #:box-baseline #:box-plist #:box-font
   #:box-content-width #:box-content-height #:box-container #:box-pseudo
   #:box-scroll-width #:box-scroll-height #:box-image #:box-floats #:box-positioned
   #:line #:line-y #:line-height #:line-baseline #:line-fragments #:line-x #:line-width
   #:frag #:frag-kind #:frag-box #:frag-x #:frag-y #:frag-width #:frag-height
   #:frag-baseline #:frag-start #:frag-end #:frag-first-p #:frag-last-p #:frag-text #:frag-trim
   #:frag-font #:frag-level
   #:layout-document #:relayout-parts #:*box-styles-generation* #:box-hit-extent #:*frame-hit-test* #:*svg-element-rect* #:apply-sticky-positions #:restyle-boxes #:box-paint-transform #:box-paint-homography #:box-page-homography #:h3-apply #:h3-inverse #:h3-mul #:box-backface-hidden-p #:box-transform-matrix #:box-transform-property-values #:build-box-tree #:box-absolute-position #:box-absolute-rect #:containing-block-chain
   #:element-rect #:element-layout-rect #:inside-fixed-p #:viewport-fixed-p #:viewport-overflow-x #:viewport-min-scroll-x #:fixed-containing-block-p #:containing-block-of-positioned #:hit-test #:dump-boxes #:box-clips-p #:box-clip-rect #:box-positioned-p #:do-boxes #:style-font
   #:*viewport-width* #:*viewport-height* #:*image-source* #:inline-level-p
   #:*minimum-font-size*
   #:box-content-x #:box-content-y #:text-box-string
   #:box-scroll-offset #:box-scroll-extent #:scroll-box-by #:box-scroll-limits #:box-min-scroll-x #:scroll-container-at
   #:box-scrollable-p #:element-scroll-margins #:element-scroll-paddings #:stacking-context-p #:layered-box-p #:flex-or-grid-item-p #:fragment-layer #:box-paint-children #:stacking-layers #:layer-placement #:layer-box #:*layer-piece* #:piece-of-box-p
   #:layer-3d-chain #:point-in-polygon-p
   #:text-position-at #:text-selection-rects #:control-text-index #:*char-under-point*
   #:control-selection-rects #:control-caret-rect #:control-vertical-index #:text-node-rects #:element-rects
   #:control-row-edge-index #:editable-caret-rect #:editable-vertical-place #:editable-row-edge-place
   #:control-input-type #:control-checked-p #:control-value-string #:listbox-rows
   #:option-chosen-p
   #:settle-content-visibility #:judge-content-visibility #:call-with-cv-forced-layout
   #:skipped-cv-ancestors #:*cv-selection-test* #:cv-auto-elements #:take-cv-events))

(in-package :clairn.layout)

(defvar *intrinsic-depth* 0
  "How many intrinsic widths are being computed (those of their children
are asked for as parts of them: src/layout/intrinsic.lisp).  Defined here,
before block.lisp binds it.")

(defvar *box-styles-generation* 0
  "Counts the times the styles of laid out boxes were changed in place
(RESTYLE-BOXES): what is computed from them once for a layout (the layers
of a stacking context) is computed again.")

(defstruct (box (:constructor %make-box))
  (kind :block :type keyword)
  (node nil)                 ; the element or text node, NIL for anonymous boxes
  (pseudo nil)               ; :before, :after or :marker for generated boxes
  (style nil)
  (parent nil)
  (children '())
  ;; the border box, relative to the container's border box
  (x 0d0 :type double-float)
  (y 0d0 :type double-float)
  (width 0d0 :type double-float)
  (height 0d0 :type double-float)
  (margin-top 0d0 :type double-float)
  (margin-right 0d0 :type double-float)
  (margin-bottom 0d0 :type double-float)
  (margin-left 0d0 :type double-float)
  (border-top 0d0 :type double-float)
  (border-right 0d0 :type double-float)
  (border-bottom 0d0 :type double-float)
  (border-left 0d0 :type double-float)
  (padding-top 0d0 :type double-float)
  (padding-right 0d0 :type double-float)
  (padding-bottom 0d0 :type double-float)
  (padding-left 0d0 :type double-float)
  (lines '())                ; of a block container with inline content
  (text nil)                 ; of a text box: the string after white-space processing
  (fragments '())            ; of a text or inline box: its FRAGs, in order
  (baseline nil)             ; offset of the first baseline from the border box's top
  (font nil)
  (image nil)                ; of a replaced box: the decoded image, when loaded
  (floats '())               ; float boxes whose container this is
  (positioned '())           ; absolutely positioned boxes whose containing block this is
  (scroll-width 0d0 :type double-float)   ; extent of the content, for scrolling
  (scroll-height 0d0 :type double-float)
  (min-content nil)          ; cached intrinsic widths (content box)
  (max-content nil)
  (plist nil))

(defmethod print-object ((box box) stream)
  (print-unreadable-object (box stream :type t)
    (format stream "~(~A~)~@[ ~A~] ~,1F,~,1F ~,1Fx~,1F"
            (box-kind box)
            (let ((node (box-node box)))
              (cond ((element-p node) (element-local-name node))
                    ((text-p node) "#text")
                    (t nil)))
            (box-x box) (box-y box) (box-width box) (box-height box))))

(defstruct line
  (x 0d0 :type double-float)         ; left edge of the line box
  (y 0d0 :type double-float)         ; top of the line box
  (width 0d0 :type double-float)     ; width used by the content
  (height 0d0 :type double-float)
  (baseline 0d0 :type double-float)  ; y of the baseline
  (fragments '()))

(defstruct frag
  (kind :text :type keyword) ; :text, :inline (part of an inline box), :atomic
  (box nil)
  (x 0d0 :type double-float)
  (y 0d0 :type double-float)         ; top (for text: baseline - ascent)
  (width 0d0 :type double-float)
  (height 0d0 :type double-float)
  (baseline 0d0 :type double-float)
  (start 0 :type fixnum)             ; of a text fragment: the range in the box's text
  (end 0 :type fixnum)
  (text nil)                         ; when the drawn string differs from the range
  (font nil)
  (first-p t)                        ; of an inline fragment: has the box's left edge
  (last-p t)
  (trim nil)                         ; :open or :close: a punctuation set half-width
  ;; of a text or atomic fragment: its bidi embedding level (odd: right to
  ;; left)
  (level 0 :type fixnum))

;; (here: dump.lisp binds it before stacking.lisp, where it is used)
(defvar *layer-piece* nil
  "While a piece of a layer in a 3D space (box x0 y0 x1 y1) is painted or
hit: it (ORDER-3D-LAYERS).")

(defvar *viewport-width* 1280d0)
(defvar *viewport-left* 0d0
  "Where the initial containing block starts in the viewport: the
gutter that scrollbar-gutter: stable both-edges keeps on the left.")
(defvar *viewport-height* 720d0)

(defmacro sref (style index) `(svref ,style ,index))

(declaim (inline inline-level-p block-container-p))

(defun inline-level-p (box)
  "True when BOX takes part in an inline formatting context."
  (member (box-kind box) '(:inline :text :inline-block :inline-table :inline-flex
                           :inline-grid :br :ruby :ruby-text :inline-replaced)))

(defun block-container-p (box)
  (member (box-kind box) '(:block :inline-block :table-cell :table-caption :flex-item
                           :list-item)))

(defun box-container (box)
  "The nearest ancestor of BOX that is not an inline box."
  (do ((p (box-parent box) (box-parent p)))
      ((or (null p) (not (eq (box-kind p) :inline))) p)))

(declaim (inline box-content-width box-content-height box-content-x box-content-y))

(defun box-content-width (box)
  (- (box-width box) (box-border-left box) (box-border-right box)
     (box-padding-left box) (box-padding-right box)))

(defun box-content-height (box)
  (- (box-height box) (box-border-top box) (box-border-bottom box)
     (box-padding-top box) (box-padding-bottom box)))

(defun box-content-x (box) (+ (box-border-left box) (box-padding-left box)))
(defun box-content-y (box) (+ (box-border-top box) (box-padding-top box)))

(defun box-scroll-offset (box)
  "How far the content of the scroll container BOX is scrolled: x and y
in px (kept on its element, so that it survives a new layout)."
  (let* ((node (box-node box))
         (scroll (and node (null (box-pseudo box)) (clairn.dom:element-p node)
                      (getf (clairn.dom:node-plist node) :scroll))))
    (if scroll
        (values (car scroll) (cdr scroll))
        (values 0d0 0d0))))

(defun position-mode (box)
  "How BOX escapes the boxes around it: :absolute or :fixed (until its
containing block), else :normal."
  (case (and (box-style box) (sref (box-style box) +position+))
    (:absolute :absolute)
    (:fixed :fixed)
    (t :normal)))

(defun containing-block-mode (mode ancestor)
  "MODE (of POSITION-MODE) once the walk up from a box reaches ANCESTOR:
:normal when ANCESTOR is the containing block of the absolute or fixed
box; its scroll position and clip apply from there up."
  (case mode
    (:absolute
     (let ((style (box-style ancestor)))
       (if (or (null (box-parent ancestor))
               (and style (not (eq (sref style +position+) :static)))
               (fixed-containing-block-p ancestor))
           :normal
           :absolute)))
    (:fixed (if (fixed-containing-block-p ancestor) :normal :fixed))
    (t mode)))

(defun box-absolute-position (box)
  "The page coordinates of the top left corner of BOX's border box.  The
scroll containers between an absolute or fixed box and its containing
block do not move it (as LAYER-PLACEMENT paints it)."
  (let ((x (box-x box)) (y (box-y box))
        (mode (position-mode box)))
    (do ((c (box-container box) (box-container c)))
        ((null c) (values x y))
      (setf mode (containing-block-mode mode c))
      (multiple-value-bind (sx sy) (if (eq mode :normal) (box-scroll-offset c) (values 0d0 0d0))
        (incf x (- (box-x c) sx))
        (incf y (- (box-y c) sy)))
      (when (eq mode :normal) (setf mode (position-mode c))))))

(defun containing-block-chain (box)
  "BOX and the boxes around it whose scrolling moves it, innermost first:
its containers along the chain of its containing blocks.  An absolute box
escapes the boxes inside its containing block, a fixed one those inside
its own (as BOX-ABSOLUTE-POSITION): as Chrome, the wheel and
scrollIntoView do not scroll them."
  (let ((chain (list box))
        (mode (position-mode box)))
    (do ((c (box-container box) (box-container c)))
        ((null c) (nreverse chain))
      (setf mode (containing-block-mode mode c))
      (when (eq mode :normal)
        (push c chain)
        (setf mode (position-mode c))))))

(defun box-absolute-rect (box)
  "x, y, width and height of BOX's border box in page coordinates.  For an
inline box: the bounding box of its fragments."
  (cond
    ((member (box-kind box) '(:inline :text :br))
     (let ((continuations (getf (box-plist box) :continuations))
           (x0 nil) (y0 nil) (x1 nil) (y1 nil))
       (labels ((add (x y w h)
                  (setf x0 (if x0 (min x0 x) x) y0 (if y0 (min y0 y) y)
                        x1 (if x1 (max x1 (+ x w)) (+ x w))
                        y1 (if y1 (max y1 (+ y h)) (+ y h))))
                (add-fragments (b skip-empty)
                  (let ((container (box-container b)))
                    (when (and container (box-fragments b))
                      (multiple-value-bind (cx cy) (box-absolute-position container)
                        (dolist (f (box-fragments b))
                          (unless (and skip-empty (not (plusp (frag-width f))))
                            (add (+ cx (frag-x f)) (+ cy (frag-y f))
                                 (frag-width f) (frag-height f)))))))))
         (add-fragments box (and continuations t))
         ;; an inline box broken around block-level boxes: its other pieces,
         ;; and for each block the anonymous block around it (as wide as
         ;; the container)
         (dolist (c continuations)
           (if (eq (box-kind c) :inline)
               (add-fragments c t)
               (let ((container (box-container c)))
                 (if container
                     (multiple-value-bind (cx cy) (box-absolute-position container)
                       (add (+ cx (box-content-x container)) (+ cy (box-y c))
                            (box-content-width container) (box-height c)))
                     (add (box-x c) (box-y c) (box-width c) (box-height c))))))
         (if x0
             (values x0 y0 (- x1 x0) (- y1 y0))
             (values 0d0 0d0 0d0 0d0)))))
    (t
     (multiple-value-bind (x y) (box-absolute-position box)
       (values x y (box-width box) (box-height box))))))

(defmacro do-boxes ((var root &optional result) &body body)
  "Run BODY for ROOT and each of its descendant boxes, in tree order."
  (let ((stack (gensym "STACK")))
    `(let ((,stack (list ,root)))
       (loop while ,stack
             do (let ((,var (pop ,stack)))
                  (dolist (child (reverse (box-children ,var)))
                    (push child ,stack))
                  ,@body))
       ,result)))

;;; ---- fonts of styles

(defvar *minimum-font-size* 0d0
  "Text is not drawn smaller than this many px (Chrome's minimum font size
setting, 0 by default).  The minimum for sizes that are not absolute is
applied by the style system: clairn.css:*minimum-logical-font-size*.")

(defun font-feature-list (value)
  "The OpenType features of the computed font-feature-settings VALUE: a
list of (tag . value), as the platform takes them; NIL for normal."
  (when (and (consp value) (eq (car value) :raw))
    (let ((features '()))
      (dolist (part (split-on-comma (cdr value)) (nreverse features))
        (let ((tokens (remove-if-not #'consp (strip-ws part))))
          (let ((tag (first tokens)) (setting (second tokens)))
            ;; "tag" [<integer> | on | off]
            (unless (and (consp tag) (eq (car tag) :string) (= (length (cdr tag)) 4)
                         (every (lambda (c) (<= 32 (char-code c) 126)) (cdr tag))
                         (null (cddr tokens)))
              (return nil))
            (let ((n (cond ((null setting) 1)
                           ((ident-is setting "on") 1)
                           ((ident-is setting "off") 0)
                           ((and (token-number-p setting) (integerp (cdr setting))
                                 (>= (cdr setting) 0))
                            (cdr setting))
                           (t (return nil)))))
              ;; (the last of a tag wins)
              (setf features (remove (cdr tag) features :key #'car :test #'string=))
              (push (cons (cdr tag) n) features))))))))

(defun font-variation-list (style)
  "The variation axes to set for STYLE, as the platform takes them: a list
of (tag . value), the last of a tag winning; a value of NIL is the default
of the axis.  opsz left at its default for font-optical-sizing: none, then
font-variation-settings.  NIL when none of these is given.  (wdth from
font-stretch is set by the platform, within the font-stretch of the
@font-face: see STYLE-FONT.)"
  (let ((variations '()))
    (when (eq (sref style +font-optical-sizing+) :none)
      (push (cons "opsz" nil) variations))
    (let ((value (sref style +font-variation-settings+)))
      (when (and (consp value) (eq (car value) :raw))
        (dolist (part (split-on-comma (cdr value)))
          (let* ((tokens (remove-if-not #'consp (strip-ws part)))
                 (tag (first tokens)) (setting (second tokens)))
            ;; "tag" <number>
            (when (and (consp tag) (eq (car tag) :string) (= (length (cdr tag)) 4)
                       (every (lambda (c) (<= 32 (char-code c) 126)) (cdr tag))
                       (token-number-p setting)
                       (null (cddr tokens)))
              (push (cons (cdr tag) (cdr setting)) variations))))))
    (nreverse variations)))

(defun style-font (style &optional (scale 1))
  "The platform font for the computed STYLE, its size times SCALE (the
lowercase letters of synthesized small capitals)."
  (let ((families (sref style +font-family+))
         (weight (let ((w (sref style +font-weight+))) (if (realp w) w 400)))
         (italic (not (eq (sref style +font-style+) :normal)))
         (size (let ((size (sref style +font-size+)))
                 (* scale
                    (if (and (plusp size) (< size *minimum-font-size*))
                        *minimum-font-size*
                        size))))
         (adjust (sref style +font-size-adjust+)))
    (when (and (realp adjust) (plusp adjust) (plusp size))
      ;; font-size-adjust: scale so that the x-height is ADJUST times the size
      (let* ((font (clairn.platform:open-font families size weight italic))
             (aspect (/ (clairn.platform:font-x-height font) size)))
        (when (plusp aspect)
          (setf size (* size (/ adjust aspect))))))
    (clairn.platform:open-font families size weight italic
                               (font-feature-list (sref style +font-feature-settings+))
                               (font-variation-list style)
                               (clairn.css:font-stretch-percent (sref style +font-stretch+)))))

(defun font-line-height (style font)
  "The used line-height in px for STYLE with FONT."
  (let ((lh (sref style +line-height+)))
    (cond ((eq lh :normal)
           (+ (clairn.platform:font-ascent font) (clairn.platform:font-descent font)
              (clairn.platform:font-line-gap font)))
          ((consp lh) (* (cdr lh) (sref style +font-size+)))
          ((realp lh) (coerce lh 'double-float))
          (t (* 1.2d0 (sref style +font-size+))))))

(defun raw-keywords (value)
  "The identifiers of a property kept as it is (p-raw), as lowercase strings."
  (and (consp value) (eq (car value) :raw)
       (loop for v in (cdr value)
             when (ident-p v) collect (ascii-downcase (ident-name v)))))

(defun fixed-containing-block-p (box)
  "True when BOX is the containing block of the boxes inside it with
position: fixed (and absolute): it has a transform, a filter (but not
the root element), a perspective, contain: paint (layout, strict,
content), or will-change for one of them."
  (let ((style (box-style box)))
    (and style (box-node box) (box-parent box)
         (not (member (box-kind box) '(:inline :text :br :marker :viewport)))
         (or (transformed-style-p style)
             (realp (sref style +perspective+))
             (eq (sref style +transform-style+) :preserve-3d)
             (let ((filter (sref style +filter+)))
               (and (consp filter) (box-parent (box-parent box))
                    (not (equal (raw-keywords filter) '("none")))))
             (intersection (raw-keywords (sref style +contain+))
                           '("paint" "layout" "strict" "content") :test #'string=)
             (cv-contained-p style)
             (intersection (raw-keywords (sref style +will-change+))
                           '("transform" "translate" "filter" "perspective")
                           :test #'string=)))))

(defun fixed-containing-block (box)
  "The nearest ancestor of the fixed BOX that is its containing block, or
NIL when that is the viewport."
  (do ((b (box-parent box) (box-parent b)))
      ((null b) nil)
    (when (fixed-containing-block-p b) (return b))))

(defun cv-contained-p (style)
  "True when the content-visibility of STYLE gives layout and paint
containment."
  (not (eq (sref style +content-visibility+) :visible)))
