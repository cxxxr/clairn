;;;; Layout: the box model helpers that every formatting context uses (the
;;;; edges of a box, the clamps of its sizes, aspect ratios, scrollbar gutters)
;;;; and the predicates of the writing modes.

(defpackage :clairn/layout/sizing
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:box #:box-border-bottom #:box-border-left #:box-border-right
                #:box-border-top #:box-children #:box-kind #:box-margin-bottom #:box-margin-left
                #:box-margin-right #:box-margin-top #:box-node #:box-padding-bottom
                #:box-padding-left #:box-padding-right #:box-padding-top #:box-parent #:box-plist
                #:box-pseudo #:box-style #:font-line-height #:inline-level-p #:sref #:style-font)
  (:import-from :clairn/layout/tree #:html-element-named #:out-of-flow-p)
  (:import-from :clairn/css #:+aspect-ratio+ #:+border-bottom-width+ #:+border-left-width+
                #:+border-right-width+ #:+border-top-width+ #:+box-sizing+ #:+direction+
                #:+font-size+ #:+height+ #:+justify-items+ #:+justify-self+ #:+margin-bottom+
                #:+margin-left+ #:+margin-right+ #:+margin-top+ #:+max-height+ #:+min-height+
                #:+overflow-x+ #:+overflow-y+ #:+padding-bottom+ #:+padding-left+ #:+padding-right+
                #:+padding-top+ #:+position+ #:+scrollbar-gutter+ #:+scrollbar-width+
                #:+text-align+ #:+writing-mode+ #:aspect-ratio-number #:resolve-lp
                #:scrolls-from-the-right-p #:vertical-writing-mode-p)
  (:import-from :clairn/dom #:document-p #:element-local-name #:element-namespace #:element-p
                #:element-style #:node-parent)
  (:import-from :clairn/platform)
  (:export #:*edge-basis* #:*imposed-height* #:*in-vertical-layout* #:*nested-roots*
           #:*orthogonal-inline-size*
           #:absolutely-positioned-p #:block-justification #:border-box-p #:box-aspect-ratio
           #:cjk-char-p
           #:box-gutter #:clamp-height #:content-box-width #:content-size #:distribute-auto-margins
           #:element-scrollbar-gutter #:gutter-width #:has-inline-content-p #:height-limits
           #:horizontal-edges #:layout-unit #:nested-root-p #:orthogonal-root-p #:pair-kerning #:px
           #:ratio-content-width #:ratio-width #:resolve-edges #:scrollbar-gutter
           #:scrolls-from-the-right-style-p #:specified-height #:vertical-edges
           #:vertical-rl-style-p #:vertical-style-p #:vertical-text-width))
(in-package :clairn/layout/sizing)

(declaim (inline layout-unit))

(declaim (inline px))

(declaim (inline horizontal-edges vertical-edges))

(defvar *imposed-height* nil
  "(box . height): the content height of that box is set by its flex or
grid container instead of its height property; :AUTO for an automatic height.")

(defvar *in-vertical-layout* nil
  "True while a subtree in a vertical writing mode is laid out on its
logical coordinates (vertical.lisp).")

(defvar *nested-roots* nil
  "While a vertical subtree is laid out on logical coordinates: a hash
table of the boxes in it whose writing mode is horizontal (nested
orthogonal flows), laid out on their physical coordinates.")

(defvar *orthogonal-inline-size* nil
  "The space for the inline size (the height) of a box in a vertical
writing mode whose intrinsic widths are asked: the definite height of its
container, or NIL for the height of the viewport.")

(defun layout-unit (x)
  "X px cut to a multiple of 1/64px toward zero, as Chrome keeps the sizes
of boxes (LayoutUnit)."
  (/ (ftruncate (* x 64d0)) 64d0))

(defun px (value basis)
  "Used px of a computed length-percentage, in 1/64px; 0 for auto and the
like."
  (layout-unit (if (floatp value)
                   value
                   (resolve-lp value basis 0d0))))

(defvar *edge-basis* nil
  "NIL, or (BOX . PX): the percentages of the margins and paddings of BOX
refer to PX, not to the width of its containing block.  The box of a
writing mode orthogonal to its container's resolves them against the
inline size of the container, in the container's writing mode.")

(defun resolve-edges (box cb-width)
  "Set the padding, border and margins of BOX from its style (auto
margins are 0 for now).  Percentages refer to CB-WIDTH (see *EDGE-BASIS*)."
  (let ((style (box-style box))
        (cb-width (if (and *edge-basis* (eq (car *edge-basis*) box))
                      (cdr *edge-basis*)
                      cb-width)))
    (declare (simple-vector style))
    (setf (box-padding-top box) (max 0d0 (px (sref style +padding-top+) cb-width))
          (box-padding-right box) (max 0d0 (px (sref style +padding-right+) cb-width))
          (box-padding-bottom box) (max 0d0 (px (sref style +padding-bottom+) cb-width))
          (box-padding-left box) (max 0d0 (px (sref style +padding-left+) cb-width))
          (box-border-top box) (px (sref style +border-top-width+) 0d0)
          (box-border-right box) (px (sref style +border-right-width+) 0d0)
          (box-border-bottom box) (px (sref style +border-bottom-width+) 0d0)
          (box-border-left box) (px (sref style +border-left-width+) 0d0)
          (box-margin-top box) (px (sref style +margin-top+) cb-width)
          (box-margin-right box) (px (sref style +margin-right+) cb-width)
          (box-margin-bottom box) (px (sref style +margin-bottom+) cb-width)
          (box-margin-left box) (px (sref style +margin-left+) cb-width))
    (unless (and (null (box-pseudo box))
                 (let ((node (box-node box)))
                   (and (element-p node) (viewport-overflow-element-p node))))
      ;; the gutter of scrollbar-gutter is between the border and the padding
      (multiple-value-bind (left right) (element-scrollbar-gutter style)
        (cond ((or (plusp left) (plusp right))
               (incf (box-padding-left box) left)
               (incf (box-padding-right box) right)
               (setf (getf (box-plist box) :gutter) (cons left right)))
              ((getf (box-plist box) :gutter)
               (remf (box-plist box) :gutter)))))
    box))

(defun box-gutter (box)
  "The scrollbar gutters of BOX on the left and right (values LEFT RIGHT):
the part of its padding that scrollbar-gutter keeps."
  (let ((gutter (getf (box-plist box) :gutter)))
    (if gutter (values (car gutter) (cdr gutter)) (values 0d0 0d0))))

(defun horizontal-edges (box)
  "Padding and border of BOX on the left and right."
  (+ (box-padding-left box) (box-padding-right box)
     (box-border-left box) (box-border-right box)))

(defun vertical-edges (box)
  (+ (box-padding-top box) (box-padding-bottom box)
     (box-border-top box) (box-border-bottom box)))

(defun border-box-p (style) (eq (sref style +box-sizing+) :border-box))

(defun content-size (value basis extra style &optional (gutter 0d0))
  "The content-box size for the computed size VALUE (a length-percentage)
of STYLE; EXTRA is the padding and border in that axis.  NIL when VALUE
is not a definite length.  GUTTER: the scrollbar gutters in that axis,
which a content-box size includes (they are in EXTRA)."
  (let ((v (if (floatp value) value (resolve-lp value basis nil))))
    (and v
         (max 0d0 (if (border-box-p style)
                      (- (layout-unit v) extra)
                      (- (layout-unit v) gutter))))))

(defun gutter-width (style)
  "The scrollbar gutters that scrollbar-gutter keeps on the left and right
of a box with STYLE, together."
  (multiple-value-bind (left right) (element-scrollbar-gutter style)
    (+ left right)))

(defun content-box-width (value style padding-border)
  "The content width for the width VALUE (px) of STYLE, PADDING-BORDER
being its horizontal padding and border with the scrollbar gutters."
  (max 0d0 (- value (if (border-box-p style) padding-border (gutter-width style)))))

(defun height-limits (box cb-height)
  "The content heights that min-height and max-height of BOX give (NIL
when not definite)."
  (let ((style (box-style box))
        (extra (vertical-edges box)))
    (values (let ((v (sref style +min-height+)))
              (and (not (keywordp v)) (content-size v cb-height extra style)))
            (let ((v (sref style +max-height+)))
              (and (not (keywordp v)) (content-size v cb-height extra style))))))

(defun clamp-height (box height cb-height)
  (multiple-value-bind (min max) (height-limits box cb-height)
    (when (and max (> height max)) (setf height max))
    (let ((min (or min 0d0)))
      (when (< height min) (setf height min)))
    height))

(defun box-aspect-ratio (box)
  "The ratio (width / height) that the aspect-ratio property gives the
non-replaced BOX, or NIL."
  (let ((style (box-style box)))
    (and style
         (not (member (box-kind box) '(:replaced :inline-replaced)))
         (let ((ratio (aspect-ratio-number (sref style +aspect-ratio+))))
           (and (realp ratio) (plusp ratio) ratio)))))

(defun ratio-content-width (box content-height ratio)
  "The content width that RATIO gives BOX for CONTENT-HEIGHT."
  (if (border-box-p (box-style box))
      (max 0d0 (- (* (+ content-height (vertical-edges box)) ratio) (horizontal-edges box)))
      (* content-height ratio)))

(defun ratio-width (box cb-height)
  "For BOX with aspect-ratio and an automatic width: the content width
that its definite height gives, or NIL."
  (let ((ratio (box-aspect-ratio box)))
    (when ratio
      (let ((height (specified-height box cb-height)))
        (and height (ratio-content-width box (clamp-height box height cb-height) ratio))))))

(defun specified-height (box cb-height)
  "The content height that BOX's height property gives, or NIL for auto
(and for percentages of an indefinite height)."
  (if (and *imposed-height* (eq (car *imposed-height*) box))
      (let ((h (cdr *imposed-height*)))
        (if (eq h :auto) nil h))
      (let* ((style (box-style box))
             (v (sref style +height+))
             (rows (getf (box-plist box) :listbox-rows)))
        (cond ((not (keywordp v))
               (content-size v cb-height (vertical-edges box) style))
              ((and rows (eq v :auto))
               ;; a list box: ROWS options high (each one line, at least
               ;; 1.2em, and the bottom padding of an option)
               (* rows (listbox-row-height style)))
              (t nil)))))

(defun listbox-row-height (style)
  "The height of an option in a list box whose style is STYLE."
  (let ((size (sref style +font-size+)))
    (+ (max (* 1.2d0 size) (font-line-height style (style-font style))) 1d0)))

(defun has-inline-content-p (box)
  (let ((first (find-if-not (lambda (c) (or (out-of-flow-p c) (eq (box-kind c) :marker)))
                            (box-children box))))
    (and first (inline-level-p first))))

(defun block-justification (box)
  "Where justify-self (or the parent's justify-items) puts the block-level
BOX in its containing block: the part of the free space left of it (0 at
the left, 1/2 centered, 1 at the right), or NIL when it does not align it."
  (let* ((parent (box-parent box))
         (parent-style (and parent (box-style parent)))
         (v (sref (box-style box) +justify-self+)))
    (when (and (eq v :auto) parent-style)
      (setf v (sref parent-style +justify-items+)))
    (let ((rtl (and parent-style (eq (sref parent-style +direction+) :rtl))))
      (case v
        (:left 0d0)
        (:right 1d0)
        (:center 0.5d0)
        ((:start :flex-start) (if rtl 1d0 0d0))
        ((:end :flex-end) (if rtl 0d0 1d0))
        (t nil)))))

(defun distribute-auto-margins (box width cb-width left-auto right-auto)
  (let ((free (- cb-width width (horizontal-edges box)
                 (box-margin-left box) (box-margin-right box))))
    (cond ((and left-auto right-auto)
           (let ((half (max 0d0 (/ free 2))))
             (setf (box-margin-left box) half (box-margin-right box) half)))
          (left-auto (setf (box-margin-left box) (max 0d0 free)))
          (right-auto (setf (box-margin-right box) (max 0d0 free)))
          ((block-justification box)
           ;; over-constrained with justify-self: the box moves within the
           ;; containing block (also when it overflows it)
           (incf (box-margin-left box) (* free (block-justification box))))
          (t
           ;; over-constrained: text-align of the parent may move the box
           ;; (-webkit-center and <center>)
           (let* ((parent (box-parent box))
                  (align (and parent (box-style parent)
                              (sref (box-style parent) +text-align+)))
                  (rtl (and parent (box-style parent)
                            (eq (sref (box-style parent) +direction+) :rtl))))
             (cond ((and (> free 0) (eq align :-webkit-center))
                    (setf (box-margin-left box) (+ (box-margin-left box) (/ free 2))))
                   ((and (> free 0) (eq align :-webkit-right))
                    (setf (box-margin-left box) (+ (box-margin-left box) free)))
                   ((and (> free 0) (eq align :-webkit-left)))
                   ;; in a right-to-left container the left margin gives
                   ;; way: the box is against the right edge
                   (rtl
                    (setf (box-margin-left box) (+ (box-margin-left box) free)))))))))

(defun scrollbar-gutter (style)
  "The width of the gutter that scrollbar-gutter: stable in STYLE keeps
for a vertical scrollbar on each side it is kept: (values LEFT RIGHT).
Chrome keeps it even when it hides its scrollbars (they are drawn over
the page), as the reference does: 15px, or 10px for scrollbar-width:
thin."
  (let ((gutter (sref style +scrollbar-gutter+))
        (size (case (sref style +scrollbar-width+) (:none 0d0) (:thin 10d0) (t 15d0))))
    (case gutter
      (:stable (values 0d0 size))
      (:both-edges (values size size))
      (t (values 0d0 0d0)))))

(defun element-scrollbar-gutter (style)
  "The gutters that scrollbar-gutter in STYLE keeps on the left and right
of a box (values LEFT RIGHT): only for a scroll container in a horizontal
writing mode, on the side of its vertical scrollbar (the left in rtl)."
  (if (and (not (eq (sref style +scrollbar-gutter+) :auto))
           (eq (sref style +writing-mode+) :horizontal-tb)
           (or (member (sref style +overflow-x+) '(:hidden :scroll :auto :overlay))
               (member (sref style +overflow-y+) '(:hidden :scroll :auto :overlay))))
      (multiple-value-bind (start end) (scrollbar-gutter style)
        (if (eq (sref style +direction+) :rtl)
            (values end start)
            (values start end)))
      (values 0d0 0d0)))

(defun viewport-overflow-element-p (element)
  "True for the element whose overflow applies to the viewport: the root,
or body when the root's overflow is visible (its scrollbar-gutter keeps
nothing on its own box)."
  (let ((parent (clairn/dom:node-parent element)))
    (or (clairn/dom:document-p parent)
        (and (eq (clairn/dom:element-namespace element) :html)
             (string= (clairn/dom:element-local-name element) "body")
             (element-p parent)
             (clairn/dom:document-p (clairn/dom:node-parent parent))
             (let ((style (clairn/dom:element-style parent)))
               (and style
                    (eq (sref style +overflow-x+) :visible)
                    (eq (sref style +overflow-y+) :visible)))))))

(defun absolutely-positioned-p (box)
  (and (box-style box)
       (member (sref (box-style box) +position+) '(:absolute :fixed))))

(declaim (inline cjk-char-p))
(defun cjk-char-p (code)
  "Characters between which lines may break (ideographs, kana, fullwidth forms)."
  (declare (fixnum code))
  (and (>= code #x2E80)
       (or (<= #x2E80 code #x9FFF)       ; radicals, kana, CJK symbols, ideographs
           (<= #xA960 code #xA97F)
           (<= #xAC00 code #xD7FF)       ; hangul
           (<= #xF900 code #xFAFF)
           (<= #xFE30 code #xFE4F)
           (<= #xFF00 code #xFFEF)
           (<= #x1F000 code #x1FAFF)     ; emoji
           (<= #x20000 code #x3FFFF))))

(defun vertical-text-width (font text start end)
  "The length down a vertical line of the characters START to END of
TEXT in FONT: as Chrome, the wide characters (which stand upright) are not
kerned with their neighbours, the font's kerning being horizontal."
  (let ((width 0d0) (i start))
    (loop while (< i end)
          do (let ((j (if (cjk-char-p (char-code (char text i)))
                          (1+ i)
                          (or (position-if (lambda (c) (cjk-char-p (char-code c))) text
                                           :start i :end end)
                              end))))
               (incf width (clairn/platform:text-width font text i j))
               (setf i j)))
    width))

(defun pair-kerning (font previous next)
  "How much FONT moves the character NEXT towards PREVIOUS when they are
set together (negative: closer).  Only asked for characters between which
a line may break, which are measured apart otherwise: kana, and Latin
letters split by word-break: break-all (\"AV\", \"To\").  Not emoji:
the color font would join two regional indicators of different flags
into one glyph."
  (if (or (>= (char-code previous) #x1F000) (>= (char-code next) #x1F000))
      0d0
      (let ((pair (make-string 2)))
        (setf (char pair 0) previous (char pair 1) next)
        (let ((kern (- (clairn/platform:text-width font pair)
                       (clairn/platform:char-width font previous)
                       (clairn/platform:char-width font next))))
          (if (< (abs kern) 0.01d0) 0d0 kern)))))

(defun vertical-style-p (style)
  (and style (vertical-writing-mode-p (sref style +writing-mode+))))

(defun vertical-rl-style-p (style)
  (member (sref style +writing-mode+) '(:vertical-rl :sideways-rl)))

(defun scrolls-from-the-right-style-p (style)
  "True when a scroll container (or the page of a root element) of STYLE
is scrolled from its right edge (0) to the left (negative): vertical-rl,
or horizontal and rtl."
  (scrolls-from-the-right-p (sref style +writing-mode+) (sref style +direction+)))

(defun orthogonal-root-p (box)
  "True when BOX is laid out as a vertical subtree (VERTICAL.LISP): a block
container in a vertical writing mode whose container is horizontal."
  (and (not *in-vertical-layout*)
       (member (box-kind box) '(:block :inline-block :list-item :flex :inline-flex
                                 :grid :inline-grid :table :inline-table))
       (vertical-style-p (box-style box))
       (let ((node (box-node box)))
         (not (and node (null (box-pseudo box))
                   (html-element-named node "input" "select" "textarea" "button"))))))

(defun nested-root-p (box)
  "True when BOX is a box in a horizontal writing mode in the vertical
subtree laid out on logical coordinates."
  (and *nested-roots* (gethash box *nested-roots*) t))
