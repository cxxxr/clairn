;;;; Block layout: widths, heights, margins, floats, block formatting.

(defpackage :clairn/layout/block
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:*box-styles-generation* #:*intrinsic-depth* #:*viewport-height*
                #:*viewport-left* #:*viewport-width* #:box #:box-absolute-position #:box-baseline
                #:box-border-bottom #:box-border-left #:box-border-right #:box-border-top
                #:box-children #:box-container #:box-content-height #:box-content-width
                #:box-content-x #:box-content-y #:box-font #:box-fragments #:box-height #:box-kind
                #:box-lines #:box-margin-bottom #:box-margin-left #:box-margin-right
                #:box-margin-top #:box-max-content #:box-min-content #:box-node #:box-p
                #:box-padding-bottom #:box-padding-left #:box-padding-right #:box-padding-top
                #:box-parent #:box-plist #:box-pseudo #:box-scroll-height #:box-scroll-width
                #:box-style #:box-text #:box-width #:box-x #:box-y #:cv-contained-p #:do-boxes
                #:fixed-containing-block #:fixed-containing-block-p #:font-line-height #:frag
                #:frag-baseline #:frag-box #:frag-end #:frag-first-p #:frag-font #:frag-height
                #:frag-kind #:frag-last-p #:frag-level #:frag-start #:frag-text #:frag-trim
                #:frag-width #:frag-x #:frag-y #:inline-level-p #:line #:line-baseline
                #:line-fragments #:line-height #:line-width #:line-x #:line-y #:make-frag
                #:make-line #:sref #:style-font)
  (:import-from :clairn/layout/tree #:*anonymous-styles* #:*counters-used* #:*cv-stacking* #:*engine*
                #:*focused-field* #:*list-ordinals* #:*quirks* #:*quote-depth* #:*quotes-used*
                #:*top-layer* #:anonymous-style-cache #:build-box-tree #:build-element
                #:collapsible-white-space-p #:control-natural-size #:control-value-string
                #:date-input-type #:html-element-named #:listbox-rows #:make-box #:out-of-flow-p
                #:script-control-value #:size-contained-p #:whitespace-only-p)
  (:import-from :clairn/layout/sizing #:*imposed-height* #:*in-vertical-layout* #:block-justification
                #:border-box-p #:box-aspect-ratio #:box-gutter #:clamp-height
                #:distribute-auto-margins #:has-inline-content-p #:height-limits #:horizontal-edges
                #:nested-root-p #:orthogonal-root-p #:px #:ratio-content-width #:ratio-width
                #:resolve-edges #:scrollbar-gutter #:scrolls-from-the-right-style-p
                #:specified-height #:vertical-edges #:vertical-style-p)
  (:import-from :clairn/layout/transform #:box-transform-matrix #:transform-functions-matrix)
  (:import-from :clairn/layout/stacking #:box-hit-extent #:layered-box-p #:stacking-context-p)
  (:import-from :clairn/layout/dump #:box-scrollable-p #:content-extent #:forget-scroll-reach
                #:mark-viewport-overflow #:scroll-text-area #:scroll-text-field)
  (:import-from :clairn/layout/intrinsic #:block-intrinsic-after-child-change #:clamp-width
                #:contained-content-size #:ensure-intrinsic #:intrinsic-keyword-width
                #:layout-replaced-block #:max-content-width #:min-content-width #:text-field-width
                #:width-content-size)
  (:import-from :clairn/css #:+-clairn-inline-positioned+ #:+-clairn-quirky-margins+
                #:+-webkit-line-clamp+ #:+border-bottom-width+ #:+border-left-width+
                #:+border-right-width+ #:+border-top-width+ #:+bottom+ #:+clear+ #:+column-count+
                #:+content+ #:+direction+ #:+display+ #:+float+ #:+height+ #:+left+
                #:+margin-bottom+ #:+margin-left+ #:+margin-right+ #:+margin-top+ #:+max-height+
                #:+min-height+ #:+overflow-x+ #:+overflow-y+ #:+padding-bottom+ #:+padding-left+
                #:+padding-right+ #:+padding-top+ #:+position+ #:+right+ #:+rotate+ #:+scale+
                #:+text-indent+ #:+top+ #:+transform+ #:+transform-origin+ #:+translate+ #:+width+
                #:+writing-mode+ #:animated-pseudo-elements #:paint-only-change-p #:pending
                #:pseudo-style #:resolve-lp #:same-style-p #:transformed-style-p)
  (:import-from :clairn/dom #:connected-p #:document-mode #:document-p #:element-box
                #:element-local-name #:element-namespace #:element-p #:element-style
                #:get-attribute #:name-member #:node-document #:node-first-child
                #:node-next-sibling #:node-parent #:node-plist #:text-content #:text-data #:text-p
                #:top-layer)
  (:import-from :clairn/platform)
  (:import-from :clairn/stages)
  (:export #:*inline-templates* #:*last-template* #:*layout-flex-box* #:*layout-grid-box*
           #:*layout-inline-content* #:*layout-item* #:*layout-nested-horizontal*
           #:*layout-table-box* #:*layout-vertical-block* #:*layout-vertical-independent*
           #:*line-clamp* #:*measure-item* #:*positioned* #:*settle-content-visibility*
           #:*verify-inline-templates* #:*vertical-root* #:apply-relative-positions
           #:apply-sticky-positions #:avoid-floats #:box-first-baseline
           #:box-transform-property-values #:clear-edges #:containing-block-of-positioned
           #:copy-text-template #:fc-left #:fc-right #:finish-independent-block #:first-line-of
           #:fit-beside-floats #:float-edges #:floats-bottom #:forget-box-elements #:ic-auto-height
           #:ic-cbh #:ic-cbw #:ic-dependent #:ic-height #:ic-measures #:ic-pct-height
           #:ic-pct-padding #:ic-valid #:ic-width #:in-flow-block-p #:inline-content-state
           #:item-cache #:layout-block #:layout-block-contents #:layout-block-level
           #:layout-block-width #:layout-document #:layout-document-whole #:layout-float
           #:layout-independent #:layout-positioned #:make-float-context #:make-item-cache
           #:copy-float-context
           #:make-text-template #:next-float-bottom #:note-positioned #:place-float
           #:place-outside-marker #:plain-text-box #:ratio-final-height #:ratio-height
           #:relayout-parts #:repeat #:restore-box-elements #:restyle-boxes #:scroll-container-p
           #:shift-cell-contents #:shrink-to-fit-width #:tt-available #:tt-container-style
           #:tt-content-width #:tt-content-x #:tt-content-y #:tt-cx #:tt-font #:tt-height #:tt-line
           #:tt-quirks #:tt-usable #:viewport-min-scroll-x #:with-part-layout-context))
(in-package :clairn/layout/block)

;;; ---- the functions of files loaded later that this file calls: those
;;; files call the functions here, so they set these variables when loaded
;;; (docs/packages.md)

(defvar *layout-flex-box* nil "LAYOUT-FLEX-BOX of flex.lisp.")
(defvar *layout-item* nil "LAYOUT-ITEM of flex.lisp.")
(defvar *measure-item* nil "MEASURE-ITEM of flex.lisp.")
(defvar *layout-grid-box* nil "LAYOUT-GRID-BOX of grid.lisp.")
(defvar *layout-inline-content* nil "LAYOUT-INLINE-CONTENT of inline.lisp.")
(defvar *layout-table-box* nil "LAYOUT-TABLE-BOX of table.lisp.")
(defvar *layout-nested-horizontal* nil "LAYOUT-NESTED-HORIZONTAL of vertical.lisp.")
(defvar *layout-vertical-block* nil "LAYOUT-VERTICAL-BLOCK of vertical.lisp.")
(defvar *layout-vertical-independent* nil "LAYOUT-VERTICAL-INDEPENDENT of vertical.lisp.")
(defvar *settle-content-visibility* nil
  "SETTLE-CONTENT-VISIBILITY of content-visibility.lisp.")

(defstruct (item-cache (:conc-name ic-))
  ;; the layout that the box holds now
  (valid nil)
  (width 0d0) (height nil) (cbw nil) (cbh nil)
  (auto-height 0d0)          ; the height of the border box that layout gave
  (measures '())             ; ((width height cbw cbh) . border-box height)
  ;; what the layout of the box depends on
  (dependent nil)            ; its contents use its definite height
  (pct-padding nil)          ; percentages of the containing block's width
  (pct-height nil))          ; percentages of the containing block's height

(defvar *verify-inline-templates* (and (clairn/platform:getenv "CLAIRN_VERIFY_INLINE") t)
  "When true, each line made from a template is checked against the full
layout of the inline content (which is then kept): a difference signals
an error.  (CLAIRN_VERIFY_INLINE in the environment.)")

(defstruct (text-template (:conc-name tt-) (:copier nil)) ; (COPY-TEXT-TEMPLATE is below)
  container-style content-width content-x content-y cx quirks
  (usable t)                 ; NIL: the styles do not allow a copy
  (line nil)                 ; the line of the first container, or NIL
  (font nil)
  (available 0d0 :type double-float)
  (height 0d0 :type double-float))

(defvar *plain-text-widths* nil
  "The widths PLAIN-TEXT-WIDTH found: (font . hash table of strings to
widths), for one font (EQ: a font that changes is a new font object).
The repeated items of a list, laid out again each time it is shown, have
the same texts.  Emptied when it holds +PLAIN-TEXT-WIDTHS-LIMIT+.")

(defconstant +plain-text-widths-limit+ 8192)

;;; ---- edges

(defun clear-edges (box)
  (setf (box-padding-top box) 0d0 (box-padding-right box) 0d0
        (box-padding-bottom box) 0d0 (box-padding-left box) 0d0
        (box-border-top box) 0d0 (box-border-right box) 0d0
        (box-border-bottom box) 0d0 (box-border-left box) 0d0
        (box-margin-top box) 0d0 (box-margin-right box) 0d0
        (box-margin-bottom box) 0d0 (box-margin-left box) 0d0))

;;; ---- aspect-ratio of boxes that are not replaced

(defun ratio-content-height (box content-width ratio)
  "The content height that RATIO gives BOX for CONTENT-WIDTH (the ratio
is of the border box with box-sizing: border-box)."
  (if (border-box-p (box-style box))
      (max 0d0 (- (/ (+ content-width (horizontal-edges box)) ratio) (vertical-edges box)))
      (/ content-width ratio)))

(defun ratio-height (box)
  "For BOX with aspect-ratio and an automatic height (its width is set):
the content height that the ratio gives, or NIL.  (Not when a flex or
grid container sets the height.)"
  (let ((ratio (box-aspect-ratio box)))
    (and ratio
         (not (and *imposed-height* (eq (car *imposed-height*) box)))
         (ratio-content-height box (max 0d0 (box-content-width box)) ratio))))

(defun ratio-final-height (box ratio-height content-height)
  "The height of a box whose height comes from its aspect-ratio: it grows
to its content unless it is a scroll container or has a min-height."
  (let ((style (box-style box)))
    (if (and (> content-height ratio-height)
             (member (sref style +overflow-y+) '(:visible :clip))
             (eq (sref style +min-height+) :auto))
        content-height
        ratio-height)))

;;; ---- floats

(defstruct (float-context (:conc-name fc-))
  (left '())                 ; lists of (x0 y0 x1 y1) margin boxes, in BFC coordinates
  (right '())
  (last-y 0d0 :type double-float))   ; floats are never placed above an earlier one

(defun float-edges (fctx y height left right)
  "The left and right edges free of floats in the band [Y, Y+HEIGHT) of a
block whose content box spans LEFT..RIGHT (BFC coordinates)."
  (declare (double-float y height left right))
  (when fctx
    (let ((y1 (+ y (max height 0.01d0))))
      (dolist (f (fc-left fctx))
        (when (and (< (second f) y1) (> (fourth f) y) (> (third f) left))
          (setf left (third f))))
      (dolist (f (fc-right fctx))
        (when (and (< (second f) y1) (> (fourth f) y) (< (first f) right))
          (setf right (first f))))))
  (values left right))

(defun next-float-bottom (fctx y)
  "The smallest bottom edge below Y among the floats, or NIL."
  (let ((best nil))
    (when fctx
      (flet ((scan (list)
               (dolist (f list)
                 (when (and (> (fourth f) y) (or (null best) (< (fourth f) best)))
                   (setf best (fourth f))))))
        (scan (fc-left fctx))
        (scan (fc-right fctx))))
    best))

(defun physical-side (value box)
  "VALUE of float or clear on BOX with inline-start and inline-end made
:LEFT or :RIGHT by the direction of BOX's containing block."
  (if (member value '(:inline-start :inline-end))
      (let* ((parent (box-parent box))
             (rtl (eq (sref (if (and parent (box-style parent))
                                (box-style parent)
                                (box-style box))
                            +direction+)
                      :rtl)))
        (if (eq (eq value :inline-start) (not rtl)) :left :right))
      value))

(defun clear-y (fctx clear y)
  "Y moved below the floats that CLEAR names."
  (when (and fctx (not (eq clear :none)))
    (flet ((below (list)
             (dolist (f list)
               (when (> (fourth f) y) (setf y (fourth f))))))
      (when (member clear '(:left :both)) (below (fc-left fctx)))
      (when (member clear '(:right :both)) (below (fc-right fctx)))))
  y)

(defun floats-bottom (fctx)
  (let ((bottom 0d0))
    (when fctx
      (dolist (f (fc-left fctx)) (setf bottom (max bottom (fourth f))))
      (dolist (f (fc-right fctx)) (setf bottom (max bottom (fourth f)))))
    bottom))

(defun fit-beside-floats (fctx y width height left right)
  "The first y >= Y where a box WIDTH wide and HEIGHT tall fits between
the floats; returns that y and the free left and right edges there."
  (loop
    (multiple-value-bind (l r) (float-edges fctx y height left right)
      (when (or (<= width (+ (- r l) 0.01d0))
                (and (= l left) (= r right)))
        (return (values y l r)))
      (let ((next (next-float-bottom fctx y)))
        (if (and next (> next y))
            (setf y next)
            (return (values y l r)))))))

(defvar *inline-templates* nil
  "During a layout: a table from the style of a text box to the
TEXT-TEMPLATEs of the lines its containers got (see inline.lisp), or NIL
when layouts do not keep them.")

(defvar *last-template* nil
  "The block container and the TEXT-TEMPLATE whose line it got (a copy, or
the line the template was made from) in the last layout of inline content
that used one: (box . template), else NIL.  (LAYOUT-BLOCK-CHILDREN sets
it to NIL before it lays out a child.)")

(defvar *floats-placed* nil
  "True once a float was placed in the layout (RELAYOUT-PARTS lays out a
part without the floats around it).")

(defun place-float (box fctx y bfc-left bfc-right container-bfc-x container-bfc-y)
  "Position the laid-out float BOX at or below Y (BFC coordinates) in the
band BFC-LEFT..BFC-RIGHT and record it in FCTX.  The box's position is set
relative to its container, whose content box origin is at
CONTAINER-BFC-X, CONTAINER-BFC-Y."
  (let* ((style (box-style box))
         (side (if (eq (physical-side (sref style +float+) box) :right) :right :left))
         (width (+ (box-width box) (box-margin-left box) (box-margin-right box)))
         (height (+ (box-height box) (box-margin-top box) (box-margin-bottom box)))
         (y (max y (fc-last-y fctx)))
         (y (clear-y fctx (physical-side (sref style +clear+) box) y)))
    (multiple-value-bind (fy left right)
        (fit-beside-floats fctx y width (max height 0.01d0) bfc-left bfc-right)
      (let ((x (if (eq side :left) left (- right width))))
        (setf (fc-last-y fctx) fy)
        (when (and (plusp width) (plusp height))
          (if (eq side :left)
              (push (list x fy (+ x width) (+ fy height)) (fc-left fctx))
              (push (list x fy (+ x width) (+ fy height)) (fc-right fctx))))
        (setf (box-x box) (+ (- x container-bfc-x) (box-margin-left box))
              (box-y box) (+ (- fy container-bfc-y) (box-margin-top box)))))
    box))

;;; ---- margins

(defstruct (margin (:constructor make-margin (&optional (positive 0d0) (negative 0d0))))
  (positive 0d0 :type double-float)
  (negative 0d0 :type double-float))

(defun margin-add (margin value)
  "A new MARGIN: MARGIN collapsed with the length VALUE."
  (if (>= value 0)
      (make-margin (max (margin-positive margin) value) (margin-negative margin))
      (make-margin (margin-positive margin) (min (margin-negative margin) value))))

(defun margin-merge (a b)
  (make-margin (max (margin-positive a) (margin-positive b))
               (min (margin-negative a) (margin-negative b))))

(declaim (inline margin-value))
(defun margin-value (margin)
  (+ (margin-positive margin) (margin-negative margin)))

(defvar *vertical-root* nil
  "The root of the subtree laid out on logical coordinates (vertical.lisp).")

(defun establishes-bfc-p (box)
  "True when BOX starts a new block formatting context."
  (let ((style (box-style box)))
    (or (not (eq (box-kind box) :block))
        ;; (an orthogonal flow)
        (eq box *vertical-root*)
        (and (not *in-vertical-layout*) (vertical-style-p style))
        (nested-root-p box)
        (null (box-parent box))
        (eq (box-kind (box-parent box)) :viewport)
        (not (eq (sref style +float+) :none))
        (member (sref style +position+) '(:absolute :fixed))
        (not (member (sref style +overflow-x+) '(:visible :clip)))
        (not (member (sref style +overflow-y+) '(:visible :clip)))
        (eq (sref style +display+) :flow-root)
        ;; (layout containment: content-visibility)
        (and (box-node box) (cv-contained-p style))
        (member (box-kind (box-parent box)) '(:flex :inline-flex :grid :inline-grid))
        (not (eq (sref style +column-count+) :auto)))))

(defun in-flow-block-p (box)
  (and (not (inline-level-p box)) (not (out-of-flow-p box))
       (not (eq (box-kind box) :marker))))

(defun top-margin-collapses-with-child-p (box)
  "True when the top margin of BOX collapses with its first in-flow child's."
  (and (eq (box-kind box) :block)
       (not (establishes-bfc-p box))
       (zerop (px (sref (box-style box) +border-top-width+) 0d0))
       (let ((padding (sref (box-style box) +padding-top+)))
         (and (realp padding) (zerop padding)))))

(defun statically-empty-p (box)
  "True when it is known before layout that the margins of BOX collapse
through it: no content, no height, no border or padding."
  (let ((style (box-style box)))
    (and (eq (box-kind box) :block)
         (not (out-of-flow-p box))
         (not (establishes-bfc-p box))
         (let ((h (sref style +height+)))
           (or (eq h :auto) (and (realp h) (zerop h))))
         (let ((min (sref style +min-height+)))
           (or (keywordp min) (and (realp min) (zerop min))))
         (zerop (px (sref style +border-top-width+) 0d0))
         (zerop (px (sref style +border-bottom-width+) 0d0))
         (let ((p (sref style +padding-top+))) (and (realp p) (zerop p)))
         (let ((p (sref style +padding-bottom+))) (and (realp p) (zerop p)))
         (every (lambda (c)
                  (or (out-of-flow-p c)
                      (and (eq (box-kind c) :text)
                           (whitespace-only-p (or (box-text c) ""))
                           (collapsible-white-space-p (box-style c)))
                      (empty-inline-p c)
                      (and (eq (box-kind c) :block) (statically-empty-p c))))
                (box-children box)))))

(defun empty-inline-p (box)
  "True for an inline box with nothing in it and no edges: the line that
it is alone on has no height, and margins collapse through it."
  (and (eq (box-kind box) :inline)
       (let ((style (box-style box)))
         (flet ((zero (index)
                  (let ((v (sref style index)))
                    (and (realp v) (zerop v)))))
           (and (zero +margin-left+) (zero +margin-right+)
                (zero +padding-left+) (zero +padding-right+)
                (zerop (px (sref style +border-left-width+) 0d0))
                (zerop (px (sref style +border-right-width+) 0d0)))))
       (every (lambda (c)
                (or (out-of-flow-p c)
                    (and (eq (box-kind c) :text)
                         (whitespace-only-p (or (box-text c) ""))
                         (collapsible-white-space-p (box-style c)))
                    (empty-inline-p c)))
              (box-children box))))

(defvar *quirky-html-content-height* nil
  "While the children of the root are laid out in quirks mode: the height
of its content box when it fills the viewport (or its specified height).")

(defun quirky-container-p (box)
  "In quirks mode the default margins of the first and last child of
body and of table cells are ignored."
  (and *quirks*
       (let ((node (box-node box)))
         (and (element-p node) (null (box-pseudo box))
              (html-element-named node "body" "td" "th")))))

(defun quirky-margin-p (box bit)
  "True when the margin of BOX (BIT 1: top, 2: bottom) is a default of the
user-agent style sheet."
  (and (logtest bit (sref (box-style box) +-clairn-quirky-margins+))
       ;; (the margins of hr are not in the quirky unit)
       (not (html-element-named (box-node box) "hr"))))

(defun collapsed-top-margin (box cb-width &optional ignore-quirky)
  "The top margin of BOX collapsed with those of the in-flow descendants
that adjoin it: a MARGIN.  IGNORE-QUIRKY: BOX is at the top of a quirky
container, where a default margin counts as 0."
  (let ((margin (if (and ignore-quirky (quirky-margin-p box 1))
                    (make-margin)
                    (margin-add (make-margin)
                                (px (sref (box-style box) +margin-top+) cb-width))))
        (quirky (quirky-container-p box)))
    (when (top-margin-collapses-with-child-p box)
      (dolist (child (box-children box))
        (cond ((or (out-of-flow-p child) (eq (box-kind child) :marker)))
              ((not (and (in-flow-block-p child)
                         (eq (sref (box-style child) +clear+) :none)))
               (return))
              (t
               (setf margin (margin-merge margin
                                          (collapsed-top-margin child cb-width quirky)))
               (if (statically-empty-p child)
                   ;; its margins collapse through: go on with the next sibling
                   (setf margin (margin-add margin
                                            (px (sref (box-style child) +margin-bottom+)
                                                cb-width)))
                   (return))))))
    margin))

;;; ---- block-level boxes

(defun block-auto-width-p (box)
  (eq (sref (box-style box) +width+) :auto))

(defun layout-block-width (box cb-width &optional cb-height)
  "Set the width and horizontal margins of the block-level BOX in normal
flow (CSS 2.1, 10.3.3).  The edges must have been resolved."
  (let* ((style (box-style box))
         (width-value (sref style +width+))
         (edges (horizontal-edges box))
         (margin-left-auto (eq (sref style +margin-left+) :auto))
         (margin-right-auto (eq (sref style +margin-right+) :auto))
         (width (cond ((eq width-value :auto)
                       ;; (a text field does not fill its container; aspect-ratio
                       ;; with a definite height gives the width)
                       (cond ((getf (box-plist box) :field-size)
                              (text-field-width box))
                             ((ratio-width box cb-height))
                             ;; as Chrome, a form control (a button, a
                             ;; drop-down list) shrinks to fit also as a
                             ;; block; so does a box that justify-self aligns
                             ((or (and (null (box-pseudo box))
                                       (html-element-named (box-node box)
                                                           "button" "select" "input" "textarea"))
                                  (block-justification box))
                              (shrink-to-fit-width
                               box (max 0d0 (- cb-width edges (box-margin-left box)
                                               (box-margin-right box)))))))
                      ((keywordp width-value)
                       (intrinsic-keyword-width box width-value cb-width))
                      (t (width-content-size width-value cb-width edges style)))))
    (cond
      ((null width)
       (setf width (max 0d0 (- cb-width edges (box-margin-left box) (box-margin-right box))))
       (let ((clamped (clamp-width box (ratio-limited-width box width cb-height) cb-width)))
         (unless (= clamped width)
           (setf width clamped)
           (distribute-auto-margins box width cb-width margin-left-auto margin-right-auto))))
      (t
       (setf width (clamp-width box width cb-width))
       (distribute-auto-margins box width cb-width margin-left-auto margin-right-auto)))
    (setf (box-width box) (+ width edges))
    box))

(defun ratio-limited-width (box width cb-height)
  "WIDTH (content box) of BOX with aspect-ratio and an automatic height,
limited by what its min-height and max-height give through the ratio."
  (let ((ratio (box-aspect-ratio box)))
    (if (and ratio (null (specified-height box cb-height)))
        (multiple-value-bind (min max) (height-limits box cb-height)
          (when max (setf width (min width (ratio-content-width box max ratio))))
          (when min (setf width (max width (ratio-content-width box min ratio))))
          width)
        width)))

(defun layout-block-level (box cb-width cb-height fctx bfc-x bfc-y)
  "Lay out the block-level BOX, whose border box's top is at BFC-Y and
whose containing block's content box starts at BFC-X (BFC coordinates of
FCTX).  Sets the box's size, margins and x (relative to the containing
block's content box); the caller sets y.  Returns how far the box has to
move down (clearance beside floats)."
  (when (and (member (box-kind box) '(:flex :grid :table))
             (or (orthogonal-root-p box) (nested-root-p box)))
    ;; a vertical writing mode in a horizontal container (vertical.lisp)
    (return-from layout-block-level
      (layout-block box cb-width cb-height fctx bfc-x bfc-y)))
  (ecase (box-kind box)
    (:block (layout-block box cb-width cb-height fctx bfc-x bfc-y))
    (:replaced (layout-replaced-block box cb-width cb-height) 0d0)
    ((:table) (funcall *layout-table-box* box cb-width cb-height fctx bfc-x bfc-y))
    ((:flex) (funcall *layout-flex-box* box cb-width cb-height fctx bfc-x bfc-y))
    ((:grid) (funcall *layout-grid-box* box cb-width cb-height fctx bfc-x bfc-y))
    ((:table-row-group :table-row :table-cell :table-caption :table-column
      :table-column-group)
     ;; a table part outside a table: lay it out as a block
     (layout-block box cb-width cb-height fctx bfc-x bfc-y))))

(defun avoid-floats (box cb-width fctx bfc-x bfc-y)
  "For a box that may not overlap floats (a BFC root, a table): find where
it fits.  Returns the y shift; narrows an auto-width block and moves it
right of left floats by setting its x."
  (if (or (null fctx) (and (null (fc-left fctx)) (null (fc-right fctx))))
      0d0
      (let ((left bfc-x) (right (+ bfc-x cb-width))
             (outer (+ (box-width box) (box-margin-left box) (box-margin-right box))))
        (cond
          ((and (member (box-kind box) '(:block :flex :grid)) (block-auto-width-p box))
           ;; shrink to the space beside the floats, if it is not too narrow
           (let ((y bfc-y))
             (loop
               (multiple-value-bind (l r) (float-edges fctx y 1d0 left right)
                 (let ((available (- r l)))
                   (when (or (and (= l left) (= r right))
                             (>= available (+ (min-content-width box) (horizontal-edges box)
                                              (box-margin-left box) (box-margin-right box))))
                     (unless (and (= l left) (= r right))
                       (setf (box-width box)
                             (max 0d0 (- available (box-margin-left box) (box-margin-right box))))
                       (setf (getf (box-plist box) :float-shift) (- l left)))
                     (return (- y bfc-y)))
                   (let ((next (next-float-bottom fctx y)))
                     (if (and next (> next y)) (setf y next) (return (- y bfc-y)))))))))
          (t
           (multiple-value-bind (y l r)
               (fit-beside-floats fctx bfc-y outer 1d0 left right)
             (declare (ignore r))
             (setf (getf (box-plist box) :float-shift) (- l left))
             (- y bfc-y)))))))

(defun vertically-centered-control-p (box)
  "True for the box of a form control whose contents are centered
vertically: a one-line text field, a button, a drop-down list."
  (let ((node (box-node box)))
    (and (or (null (box-pseudo box)) (eq (box-pseudo box) :file-selector-button))
         (or (box-pseudo box)
             (html-element-named node "button")
             (and (html-element-named node "select")
                  (not (listbox-rows node)))
             (and (html-element-named node "input")
                  (not (member (ascii-downcase (or (get-attribute node "type") "text"))
                               '("checkbox" "radio" "range" "color" "file" "hidden" "image")
                               :test #'string=)))))))

(defun text-field-box-p (box)
  "True for the box of an input element that is a text field (not a button)."
  (let ((node (box-node box)))
    (and (null (box-pseudo box))
         (html-element-named node "input")
         (not (member (ascii-downcase (or (get-attribute node "type") "text"))
                      '("button" "submit" "reset")
                      :test #'string=)))))

(defun editable-value-p (value)
  "True when the contenteditable attribute VALUE makes an element editable."
  (and value (member (ascii-downcase value) '("" "true" "plaintext-only") :test #'string=) t))

(defun empty-editing-host-p (box content-height)
  "True when BOX, CONTENT-HEIGHT high, is an editing host (its
contenteditable makes it editable and its parent is not editable) with
no content (no child box): as Chrome, it has the height of a line, for its caret."
  (let ((node (box-node box)))
    (and (null (box-pseudo box))
         (zerop content-height)
         ;; (nothing in it: a child box, even empty, has the line)
         (every (lambda (c)
                  (or (out-of-flow-p c)
                      (and (eq (box-kind c) :text) (whitespace-only-p (or (box-text c) "")))))
                (box-children box))
         (element-p node)
         (editable-value-p (get-attribute node "contenteditable"))
         (not (loop for n = (clairn/dom:node-parent node) then (clairn/dom:node-parent n)
                    while (element-p n)
                    do (let ((value (get-attribute n "contenteditable")))
                         (when value (return (editable-value-p value)))))))))

(defun one-line-control-height (box content-height)
  "The automatic content height of BOX: for a one-line text field or a
drop-down list, the line height of its first available font (as Chrome:
glyphs of fallback fonts do not make the field taller), for an empty
editing host, a line height, else CONTENT-HEIGHT."
  (let ((node (box-node box)))
    (remf (box-plist box) :empty-editing-host)
    (when (empty-editing-host-p box content-height)
      (let ((style (box-style box)))
        (setf (getf (box-plist box) :empty-editing-host) t)
        (return-from one-line-control-height (font-line-height style (style-font style)))))
    (when (control-natural-size box)
      (return-from one-line-control-height (nth-value 1 (control-natural-size box))))
    (when (and (null (box-pseudo box)) (getf (box-plist box) :field-area))
      ;; a textarea: ROWS lines, and the room of a scroll bar when the
      ;; overflow in the inline direction is scroll (as Chrome)
      (let ((style (box-style box)))
        (return-from one-line-control-height
          (+ (* (getf (box-plist box) :field-area) (font-line-height style (style-font style)))
             (if (eq (sref style +overflow-x+) :scroll) 15d0 0d0)))))
    (when (and (null (box-pseudo box)) (date-input-type node))
      ;; (as Chrome's ::-webkit-datetime-edit-fields-wrapper: 1px of padding
      ;; above and below the fields)
      (return-from one-line-control-height (+ content-height 2d0)))
    (if (and (null (box-pseudo box))
             (or (and (html-element-named node "select") (not (listbox-rows node)))
                 (and (html-element-named node "input")
                      (member (ascii-downcase (or (get-attribute node "type") "text"))
                              '("text" "search" "email" "url" "tel" "password" "number" "")
                              :test #'string=))))
        (let ((style (box-style box)))
          (font-line-height style (style-font style)))
        content-height)))

(defun center-control-contents (box height content-height)
  "The contents of a one-line form control are in the middle of its
content box of HEIGHT (as Chrome's inner editor and button contents).
As Chrome, the contents of a button or a drop-down list that overflow
its content box start at its top (safe centering); a text field's inner
editor stays in the middle."
  (when (and (/= height content-height) (vertically-centered-control-p box))
    (let ((dy (/ (- height content-height) 2)))
      (shift-cell-contents box (if (text-field-box-p box) dy (max 0d0 dy))))))

(defun rendered-legend (box)
  "The rendered legend of the fieldset BOX: the first child that is a
legend element, neither floating nor out of flow.  Else NIL."
  (when (and (null (box-pseudo box)) (html-element-named (box-node box) "fieldset"))
    (dolist (child (box-children box))
      (when (and (null (box-pseudo child)) (html-element-named (box-node child) "legend"))
        (let ((style (box-style child)))
          (return (and (eq (sref style +float+) :none)
                       (not (member (sref style +position+) '(:absolute :fixed)))
                       child)))))))

(defun place-rendered-legend (box)
  "When BOX is a fieldset with a rendered legend: lay the legend out (it
shrinks to fit) on the top border, which it replaces (the contents start
below the legend; the border is drawn through its middle, around it)."
  (let ((legend (rendered-legend box)))
    (when legend
      (let ((border (box-border-top box)))
        (layout-independent legend (box-content-width box) nil)
        (let ((height (+ (box-height legend) (box-margin-top legend)
                         (box-margin-bottom legend))))
          (setf (getf (box-plist legend) :rendered-legend) t
                (getf (box-plist box) :legend) (list border height)
                ;; (align, through justify-self, moves it along the border)
                (box-x legend) (+ (box-content-x box) (box-margin-left legend)
                                  (* (or (block-justification legend) 0d0)
                                     (- (box-content-width box) (box-width legend)
                                        (box-margin-left legend)
                                        (box-margin-right legend))))
                (box-y legend) (+ (box-margin-top legend) (max 0d0 (/ (- border height) 2)))
                (box-border-top box) (max border height)))))))

(defun layout-block (box cb-width cb-height fctx bfc-x bfc-y)
  (when (nested-root-p box)
    ;; a horizontal writing mode in a vertical subtree (vertical.lisp)
    (funcall *layout-nested-horizontal* box cb-width cb-height)
    (setf (box-x box) (box-margin-left box))
    (return-from layout-block 0d0))
  (when (orthogonal-root-p box)
    ;; a vertical writing mode in a horizontal container (vertical.lisp)
    (return-from layout-block
      (funcall *layout-vertical-block* box cb-width cb-height fctx bfc-x bfc-y)))
  (let ((style (box-style box))
         (new-bfc (establishes-bfc-p box))
         (shift 0d0))
    (resolve-edges box cb-width)
    (layout-block-width box cb-width cb-height)
    (place-rendered-legend box)
    (setf (getf (box-plist box) :float-shift) nil)
    (when (and new-bfc fctx)
      (setf shift (avoid-floats box cb-width fctx bfc-x bfc-y)))
    (setf (box-x box) (+ (box-margin-left box)
                         (or (getf (box-plist box) :float-shift) 0d0)))
    (let* ((own-fctx (if (or new-bfc (null fctx)) (make-float-context) fctx))
           (content-width (box-content-width box))
           (height (specified-height box cb-height))
           (ratio-height (and (null height) (ratio-height box)))
           ;; BFC coordinates of this box's content box
           (cx (if new-bfc
                   (box-content-x box)
                   (+ bfc-x (box-x box) (box-content-x box))))
           (cy (if new-bfc
                   (box-content-y box)
                   (+ bfc-y shift (box-content-y box))))
           (content-height
             (let ((*quirky-html-content-height*
                     (and *quirks* (element-p (box-node box))
                          (clairn/dom:document-p (clairn/dom:node-parent (box-node box)))
                          (or height (and (null ratio-height) (quirky-fill-height box))))))
               (layout-block-contents box content-width
                                      (let ((h (or height ratio-height)))
                                        (and h (clamp-height box h cb-height)))
                                      own-fctx cx cy))))
      (when new-bfc
        ;; a BFC root grows to contain its floats
        (setf content-height (max content-height (- (floats-bottom own-fctx)
                                                    (box-content-y box)))))
      (let ((final (clamp-height box (cond (height)
                                           (ratio-height
                                            (ratio-final-height box ratio-height content-height))
                                           ((size-contained-p box t) (contained-content-size box t))
                                           (t (max (one-line-control-height box content-height)
                                                   (quirky-fill-height box))))
                                 cb-height)))
        (setf (box-height box) (+ final (vertical-edges box))
              (box-scroll-height box) (max content-height final))
        (center-control-contents box final content-height))
      (when (eq (sref style +display+) :list-item)
        (place-outside-marker box)))
    shift))

;;; The html element fills the viewport and the body element fills the html
;;; element (Quirks Mode Standard 3.6, 3.7): in quirks mode, an in-flow
;;; root (and its body child) with an auto height is at least as tall as
;;; the viewport (the html element's content box) less its own margins.

(defun quirky-fill-height (box)
  "The least content height of the block BOX (laid out in flow, its height
auto) that the fills-the-viewport quirks give; 0 when they do not apply."
  (let ((element (box-node box)))
    (if (and *quirks* (element-p element) (eq (box-kind box) :block)
             (eq (sref (box-style box) +float+) :none))
        (let ((parent (clairn/dom:node-parent element))
              (margins (+ (box-margin-top box) (box-margin-bottom box))))
          (cond ((clairn/dom:document-p parent)
                 (max 0d0 (- *viewport-height* margins (vertical-edges box))))
                ((and *quirky-html-content-height*
                      (html-element-named element "body")
                      (element-p parent)
                      (clairn/dom:document-p (clairn/dom:node-parent parent)))
                 (max 0d0 (- *quirky-html-content-height* margins (vertical-edges box))))
                (t 0d0)))
        0d0)))

(defvar *line-clamp* nil
  "While the lines of a box with -webkit-line-clamp are laid out (also in
its descendant blocks in the same block formatting context): a list of the
number of lines left to show and, once they are all placed, the bottom of
the last one in the coordinates of the floats.")

(defun layout-block-contents (box content-width definite-height fctx cx cy)
  "Lay out the children of the block container BOX, whose content box is
CONTENT-WIDTH wide and starts at CX, CY in the coordinates of FCTX.
Returns the height of the content."
  (setf (box-lines box) '())
  (let* ((clamp (sref (box-style box) +-webkit-line-clamp+))
         (state (and (integerp clamp) (plusp clamp) (list clamp nil)))
         (*line-clamp* (cond (state)
                             ((establishes-bfc-p box) nil)
                             (t *line-clamp*)))
         (height (cond
                   ((null (box-children box)) 0d0)
                   ((has-inline-content-p box)
                    (funcall *layout-inline-content* box content-width definite-height fctx cx cy))
                   (t
                    (layout-block-children box content-width definite-height fctx cx cy)))))
    ;; -webkit-line-clamp: the box ends after the last line shown, also when
    ;; that line is in a descendant block (what follows is cut off)
    (if (and state (second state))
        (max 0d0 (- (second state) cy))
        height)))

(defun layout-block-children (box content-width definite-height fctx cx cy)
  (let* ((y 0d0)
         ;; the last child that the next one can copy (REPEAT-MODEL)
         (model nil)
         (pending (make-margin))
         (collapse-top (top-margin-collapses-with-child-p box))
         (quirky (quirky-container-p box))
         (last-in-flow (and quirky
                            (find-if #'in-flow-block-p (box-children box) :from-end t)))
         (at-top t)
         (content-x (box-content-x box))
         (content-y (box-content-y box)))
    (dolist (child (box-children box))
      (cond
        ((eq (box-kind child) :marker))
        ((getf (box-plist child) :rendered-legend))   ; on the border of a fieldset
        ((member (sref (box-style child) +position+) '(:absolute :fixed))
         ;; a box that was inline-level is on the first line of an
         ;; anonymous block, after the text-indent
         (let ((indent (if (eql (sref (box-style child) +-clairn-inline-positioned+) 1)
                           (px (sref (box-style box) +text-indent+) content-width)
                           0d0))
               (rtl (eq (sref (box-style box) +direction+) :rtl)))
           (note-positioned child (+ content-x (if rtl 0d0 indent))
                            (+ content-y y (margin-value pending)))
           ;; right to left: the box would be against the right edge
           (when rtl
             (setf (getf (box-plist child) :static-alignment)
                   (list :end :start (- content-width indent) nil)))))
        ((not (eq (sref (box-style child) +float+) :none))
         (layout-float child content-width definite-height)
         (place-float child fctx (+ cy y (if at-top 0d0 (margin-value pending)))
                      cx (+ cx content-width)
                      (- cx content-x) (- cy content-y)))
        ((and model *repeat-blocks* (not (eq child last-in-flow))
              (copy-repeated-block model child fctx content-width definite-height))
         ;; laid out as the previous child, but its text (REPEAT-MODEL)
         (let ((child-y (+ y (margin-value (margin-merge pending (repeat-top model))))))
           (setf (getf (box-plist child) :flow-args)
                 (and (not *in-vertical-layout*)
                      (list content-width definite-height (box-x child))))
           (setf (box-x child) (+ content-x (box-x child))
                 (box-y child) (+ content-y child-y)
                 y (+ child-y (box-height child))
                 pending (repeat-bottom model))))
        (t
         (setf model nil)
         (let* ((style (box-style child))
                (clear (physical-side (sref style +clear+) child))
                (top (collapsed-top-margin child content-width (and at-top quirky)))
                (offset (if (and at-top collapse-top)
                            0d0
                            (margin-value (margin-merge pending top))))
                (child-y (+ y offset))
                (has-clearance nil))
           ;; clearance
           (unless (eq clear :none)
             (let ((cleared (- (clear-y fctx clear (+ cy child-y)) cy)))
               (when (> cleared child-y)
                 (setf child-y cleared
                       has-clearance t))))
           (let ((shift (let ((*last-template* nil))
                          (prog1 (layout-block-level child content-width definite-height fctx
                                                     cx (+ cy child-y))
                            (setf model (and (not at-top) (not has-clearance)
                                             (repeat-model child top *last-template*)))))))
             ;; (what RELAYOUT-PARTS needs to lay it out again alone)
             (setf (getf (box-plist child) :flow-args)
                   (and (not *in-vertical-layout*) (zerop shift)
                        (list content-width definite-height (box-x child))))
             (incf child-y shift)
             (setf (box-x child) (+ content-x (box-x child))
                   (box-y child) (+ content-y child-y))
             (cond
               ((and (empty-block-p child) (not has-clearance))
                ;; its margins collapse through it
                (setf model nil)
                (setf pending (margin-merge (margin-merge pending top)
                                            (margin-add (make-margin)
                                                        (box-margin-bottom child)))))
               ((and (getf (box-plist child) :empty-editing-host) (not has-clearance))
                ;; an empty editing host (a line high): as Chrome, the
                ;; margins still collapse through it, as if it had no height
                (setf model nil
                      y (+ child-y (box-height child))
                      pending (margin-merge (margin-merge pending top)
                                            (margin-add (make-margin)
                                                        (box-margin-bottom child)))
                      at-top nil))
               (t
                (setf y (+ child-y (box-height child))
                      pending (if (and (eq child last-in-flow) (quirky-margin-p child 2))
                                  (make-margin)
                                  (collapsed-bottom-margin child))
                      at-top nil)
                (when model (setf (repeat-bottom model) pending)))))))))
    ;; the bottom margin of the last child
    (setf (getf (box-plist box) :bottom-margin) nil)
    (cond ((bottom-margin-collapses-with-child-p box)
           (setf (getf (box-plist box) :bottom-margin) pending)
           y)
          ((and at-top collapse-top)
           ;; only empty children: their margins collapse through the box
           (setf (getf (box-plist box) :bottom-margin) pending)
           y)
          (t (+ y (margin-value pending))))))

;;; ---- the next block like the last one
;;;
;;; The items of a list are often alike: blocks with the same style, each
;;; holding a plain text on one line (inline.lisp, "one line of plain
;;; text").  Once one of them was laid out with a text template, the next
;;; one with the same name and style beside it gets its edges, width and
;;; height, and only its line is made (COPY-TEXT-TEMPLATE): the rest of
;;; LAYOUT-BLOCK would give the same.

(defvar *repeat-blocks* t
  "Whether a block may copy the layout of the block before it (NIL: every
block is laid out in full, to compare).")

(defvar *repeated-blocks* 0
  "The number of blocks that copied the layout of the block before them.")

(defstruct (repeat (:constructor make-repeat (box template top)))
  box                        ; the block that was laid out in full
  template                   ; the TEXT-TEMPLATE of its line
  top                        ; its collapsed top margin (not at the top)
  (bottom nil))              ; its collapsed bottom margin

(defparameter *unrepeated-names*
  '("html" "body" "input" "select" "textarea" "button" "fieldset" "legend" "option"
    "optgroup" "details" "summary" "meter" "progress" "img" "video" "iframe" "canvas")
  "Elements whose layout depends on more than their style and text.")

(defun repeat-model (box top last-template)
  "A REPEAT for the block BOX that was just laid out in flow with the top
margin TOP when the next block can copy its layout, else NIL.
LAST-TEMPLATE: *LAST-TEMPLATE* after its layout."
  (let ((node (box-node box)))
    (and last-template (eq (car last-template) box)
         (eq (box-kind box) :block) (null (box-pseudo box))
         (element-p node) (eq (clairn/dom:element-namespace node) :html)
         (not (clairn/dom:name-member (element-local-name node) *unrepeated-names*))
         (null (getf (box-plist box) :float-shift))
         (null (getf (box-plist box) :top-layer))
         (not (establishes-bfc-p box))
         (not (orthogonal-root-p box))
         (eq (sref (box-style box) +clear+) :none)
         (make-repeat box (cdr last-template) top))))

(defun copy-repeated-block (model box fctx cb-width cb-height)
  "Lay out the block BOX as the block of MODEL (a REPEAT) before it, whose
text template it uses: true when it could (BOX is like that block and its
text fits on the line), else NIL and BOX is left as it was.  CB-WIDTH,
CB-HEIGHT: as for LAYOUT-BLOCK (to verify the copy)."
  (let* ((prev (repeat-box model))
         (node (box-node box))
         (tt (repeat-template model))
         (text (and (repeat-bottom model)
                    (eq (box-style box) (box-style prev))
                    (eq (box-kind box) :block) (null (box-pseudo box))
                    (element-p node)
                    (eq (element-local-name node) (element-local-name (box-node prev)))
                    (eq (clairn/dom:element-namespace node) :html)
                    (null (getf (box-plist box) :top-layer))
                    (plain-text-box box fctx)))
         (prev-text (and text (first (box-children prev)))))
    (when (and text (eq (box-style text) (box-style prev-text))
               (tt-line tt) (eq (tt-container-style tt) (box-style box)))
      (progn
        (setf (box-margin-top box) (box-margin-top prev)
              (box-margin-right box) (box-margin-right prev)
              (box-margin-bottom box) (box-margin-bottom prev)
              (box-margin-left box) (box-margin-left prev)
              (box-border-top box) (box-border-top prev)
              (box-border-right box) (box-border-right prev)
              (box-border-bottom box) (box-border-bottom prev)
              (box-border-left box) (box-border-left prev)
              (box-padding-top box) (box-padding-top prev)
              (box-padding-right box) (box-padding-right prev)
              (box-padding-bottom box) (box-padding-bottom prev)
              (box-padding-left box) (box-padding-left prev)
              (box-width box) (box-width prev))
        (cond ((copy-text-template tt box text)
               (let ((gutter (getf (box-plist prev) :gutter)))
                 (if gutter
                     (setf (getf (box-plist box) :gutter) gutter)
                     (remf (box-plist box) :gutter)))
               (setf (getf (box-plist box) :float-shift) nil)
               (setf (box-x box) (box-margin-left prev)
                     (box-height box) (box-height prev)
                     (box-scroll-height box) (box-scroll-height prev))
               (incf *repeated-blocks*)
               (when *verify-inline-templates*
                 (verify-repeated-block box prev cb-width cb-height fctx))
               t)
              (t nil))))))

(defun repeated-block-state (box)
  "What the layout of the block BOX gave it, to compare (*VERIFY-INLINE-TEMPLATES*)."
  (list (box-x box) (box-width box) (box-height box) (box-scroll-height box)
        (box-scroll-width box) (box-baseline box)
        (box-margin-top box) (box-margin-right box) (box-margin-bottom box) (box-margin-left box)
        (box-border-top box) (box-border-right box) (box-border-bottom box) (box-border-left box)
        (box-padding-top box) (box-padding-right box) (box-padding-bottom box)
        (box-padding-left box)
        (let ((plist (box-plist box)) (keys '()))
          (loop for (k v) on plist by #'cddr
                unless (eq k :flow-args)
                  do (push (list k (if (box-p v) (box-node v) v)) keys))
          (sort keys #'string< :key (lambda (e) (symbol-name (first e)))))
        (inline-content-state box)))

(defun verify-repeated-block (box prev cb-width cb-height fctx)
  "Signal an error when the full layout of BOX differs from its copy of the
layout of PREV (BOX keeps the full layout)."
  (let ((copied (repeated-block-state box)))
    (layout-block box cb-width cb-height fctx 0d0 0d0)
    (let ((full (repeated-block-state box)))
      (unless (equalp copied full)
        (error "The layout of ~S copied from ~S differs: ~S instead of ~S"
               box prev copied full)))))

(defun empty-block-p (box)
  "True when the margins of the laid-out BOX collapse through it."
  (and (eq (box-kind box) :block)
       (zerop (box-height box))
       ;; (lines of empty inline boxes only have no height)
       (every (lambda (line) (zerop (line-height line))) (box-lines box))
       (not (establishes-bfc-p box))
       (let ((min (sref (box-style box) +min-height+)))
         (or (keywordp min) (and (realp min) (zerop min))))
       (every (lambda (c) (or (inline-level-p c) (out-of-flow-p c) (empty-block-p c)
                              (eq (box-kind c) :marker)))
              (box-children box))))

(defun bottom-margin-collapses-with-child-p (box)
  (and (eq (box-kind box) :block)
       (not (establishes-bfc-p box))
       (zerop (box-border-bottom box))
       (zerop (box-padding-bottom box))
       (eq (sref (box-style box) +height+) :auto)
       (let ((min (sref (box-style box) +min-height+)))
         (or (keywordp min) (and (realp min) (zerop min))))))

(defun collapsed-bottom-margin (box)
  "The bottom margin of the laid-out BOX collapsed with its last child's."
  (let ((own (margin-add (make-margin) (box-margin-bottom box)))
        (inner (getf (box-plist box) :bottom-margin)))
    (if inner (margin-merge own inner) own)))

;;; ---- floats, inline-blocks and other shrink-to-fit boxes

(defun shrink-to-fit-width (box available)
  "The content width of BOX when its width is auto and it shrinks to fit
AVAILABLE (the space for its content box)."
  (let ((min (min-content-width box))
        (max (max-content-width box)))
    (max min (min available max))))

(defun layout-independent (box cb-width cb-height &optional available-width)
  "Lay out BOX as an independent formatting context (a float, an
inline-block, an absolutely positioned box, a table cell): its width
shrinks to fit when auto.  Sets its size and margins; not its position."
  (when (nested-root-p box)
    (return-from layout-independent
      (funcall *layout-nested-horizontal* box cb-width cb-height)))
  (when (orthogonal-root-p box)
    (return-from layout-independent
      (funcall *layout-vertical-independent* box cb-width cb-height available-width)))
  (let ((available (or available-width cb-width)))
    (ecase (box-kind box)
      ((:block :inline-block :table-cell :table-caption :table-row-group :table-row
        :list-item)
       (let ((style (box-style box)))
         (resolve-edges box cb-width)
         (let* ((edges (horizontal-edges box))
                (width-value (sref style +width+))
                (width (cond ((eq width-value :auto)
                              (or (ratio-width box cb-height)
                                  (shrink-to-fit-width
                                   box (max 0d0 (- available edges (box-margin-left box)
                                                   (box-margin-right box))))))
                             ((keywordp width-value)
                              (intrinsic-keyword-width box width-value available))
                             (t (or (width-content-size width-value cb-width edges style)
                                    (shrink-to-fit-width
                                     box (max 0d0 (- available edges (box-margin-left box)
                                                     (box-margin-right box)))))))))
           (setf width (clamp-width box width cb-width))
           (setf (box-width box) (+ width edges))
           (finish-independent-block box width cb-height))))
      ((:replaced :inline-replaced)
       (layout-replaced-block box cb-width cb-height))
      ((:table :inline-table)
       (funcall *layout-table-box* box available cb-height nil 0d0 0d0))
      ((:flex :inline-flex)
       (funcall *layout-flex-box* box available cb-height nil 0d0 0d0 t))
      ((:grid :inline-grid)
       (funcall *layout-grid-box* box available cb-height nil 0d0 0d0 t)))
    box))

(defun finish-independent-block (box content-width cb-height)
  "Lay out the contents of BOX (a BFC root whose width is set) and set
its height."
  (place-rendered-legend box)
  (let* ((fctx (make-float-context))
         (height (specified-height box cb-height))
         (ratio-height (and (null height) (ratio-height box)))
         (content-height
           (layout-block-contents box content-width
                                  (let ((h (or height ratio-height)))
                                    (and h (clamp-height box h cb-height)))
                                  fctx (box-content-x box) (box-content-y box))))
    (setf content-height (max content-height (- (floats-bottom fctx) (box-content-y box))))
    (let ((final (clamp-height box (cond (height)
                                         (ratio-height
                                          (ratio-final-height box ratio-height content-height))
                                         ((size-contained-p box t) (contained-content-size box t))
                                         (t (one-line-control-height box content-height)))
                               cb-height)))
      (setf (box-height box) (+ final (vertical-edges box))
            (box-scroll-height box) (max content-height final))
      (center-control-contents box final content-height))
    (when (and (box-style box) (eq (sref (box-style box) +display+) :list-item))
      (place-outside-marker box))
    box))

(defun layout-float (box cb-width cb-height)
  (layout-independent box cb-width cb-height))

;;; ---- list markers

(defun place-outside-marker (box)
  "Position the outside marker of the list item BOX left of its first line
(right of it when the item is right to left)."
  (let ((marker (find :marker (box-children box) :key #'box-kind)))
    (when (and marker (not (getf (box-plist marker) :inside)))
      (let* ((style (box-style marker))
             (font (style-font style))
             (text (box-text marker))
             (width (clairn/platform:text-width font text))
             (first-line (first-line-of box))
             (baseline (if first-line
                           (car first-line)
                           (+ (box-content-y box) (clairn/platform:font-ascent font)))))
        (setf (box-font marker) font
              (box-width marker) width
              (box-height marker) (+ (clairn/platform:font-ascent font)
                                     (clairn/platform:font-descent font))
              (box-x marker) (if (eq (sref (box-style box) +direction+) :rtl)
                                 (+ (box-content-x box) (box-content-width box))
                                 (- (box-content-x box) width))
              (box-y marker) (- baseline (clairn/platform:font-ascent font))
              (box-baseline marker) (clairn/platform:font-ascent font))))))

(defun first-line-of (box)
  "The first line box inside BOX: (baseline-y . line) in BOX's
coordinates, or NIL."
  (cond ((box-lines box)
         (let ((line (first (box-lines box))))
           (cons (line-baseline line) line)))
        (t
         (dolist (child (box-children box) nil)
           (when (and (in-flow-block-p child) (member (box-kind child) '(:block)))
             (let ((inner (first-line-of child)))
               (when inner
                 (return (cons (+ (box-y child) (car inner)) (cdr inner))))))))))

;;; ---- absolutely positioned boxes

(defvar *positioned* nil
  "The absolutely positioned boxes met during layout, with their static
positions: a list of (box static-x static-y), newest first.")

(defun note-positioned (box static-x static-y)
  "Remember the out-of-flow BOX; STATIC-X, STATIC-Y is where it would be
in its container's coordinates."
  (setf (getf (box-plist box) :static-x) static-x
        (getf (box-plist box) :static-y) static-y
        (getf (box-plist box) :static-right) nil)
  (push box *positioned*))

(defun containing-block-of-positioned (box)
  "The box whose padding box is the containing block of the absolutely
positioned BOX."
  (if (eq (sref (box-style box) +position+) :fixed)
      (or (fixed-containing-block box)
          (do ((b box (box-parent b)))
              ((null (box-parent b)) b)))
      (do ((b (box-parent box) (box-parent b)))
          ((null b) nil)
        (when (or (null (box-parent b))
                  (and (box-style b)
                       (or (not (eq (sref (box-style b) +position+) :static))
                           (not (eq (sref (box-style b) +transform+) :none))
                           (fixed-containing-block-p b))
                       (not (member (box-kind b) '(:inline :text)))))
          (return b)))))

(defun offset-between (inner outer)
  "The position of the origin of INNER's border box in OUTER's coordinates
(OUTER is INNER or one of its containers)."
  (let ((x 0d0) (y 0d0))
    (do ((b inner (box-container b)))
        ((or (null b) (eq b outer)) (values x y))
      (incf x (box-x b))
      (incf y (box-y b)))))

(defun inset-imposed-height (box top bottom cb-height)
  "*IMPOSED-HEIGHT* for laying out the absolutely positioned BOX: when its
top and bottom insets are given and its height is auto, its content height
is the space between them (CSS 2 10.6.4), definite for the percentages of
its contents, whatever the height of the contents.  Otherwise the value it
has.  (Not for replaced elements, tables, a box with aspect-ratio, or one
in another writing mode, whose heights are found otherwise.)"
  (if (and top bottom (eq (sref (box-style box) +height+) :auto)
           (not (member (box-kind box) '(:replaced :inline-replaced :table :inline-table)))
           (null (box-aspect-ratio box))
           (not (nested-root-p box))
           (not (orthogonal-root-p box)))
      (cons box (max 0d0 (- cb-height top bottom (box-margin-top box) (box-margin-bottom box)
                            (vertical-edges box))))
      *imposed-height*))

(defun layout-positioned (box)
  "Lay out the absolutely positioned BOX and set its position."
  (let* ((style (box-style box))
         (cb (containing-block-of-positioned box))
         (viewport (null (box-parent cb)))
         ;; the scrollbar gutters of CB are not in its padding box
         (cb-left (if viewport
                      *viewport-left*
                      (+ (box-border-left cb) (box-gutter cb))))
         (cb-width (if viewport
                       *viewport-width*
                       (multiple-value-bind (gl gr) (box-gutter cb)
                         (- (box-width cb) (box-border-left cb) (box-border-right cb) gl gr))))
         (cb-height (if viewport
                        (if (eq (sref style +position+) :fixed)
                            *viewport-height*
                            (max *viewport-height* 0d0))
                        (- (box-height cb) (box-border-top cb) (box-border-bottom cb))))
         (left (resolve-lp (sref style +left+) cb-width nil))
         (right (resolve-lp (sref style +right+) cb-width nil))
         (top (resolve-lp (sref style +top+) cb-height nil))
         (bottom (resolve-lp (sref style +bottom+) cb-height nil))
         (container (box-container box)))
    (resolve-edges box cb-width)
    (let* ((*imposed-height* (inset-imposed-height box top bottom cb-height))
           (edges (horizontal-edges box))
           (margins (+ (box-margin-left box) (box-margin-right box)))
           (width-value (sref style +width+))
           (stretch (and left right (eq width-value :auto)
                         (not (member (box-kind box) '(:replaced :inline-replaced :table
                                                       :inline-table)))))
           (available (max 0d0 (- cb-width (or left 0d0) (or right 0d0)))))
      (cond
        (stretch
         ;; left and right given: the width fills the space between them
         (let ((width (clamp-width box (max 0d0 (- available edges margins)) cb-width)))
           (setf (box-width box) (+ width edges))
           (case (box-kind box)
             ((:flex :inline-flex)
              (funcall *layout-flex-box* box (+ (box-width box) margins) cb-height nil 0d0 0d0 nil
                               (box-width box)))
             ((:grid :inline-grid)
              (funcall *layout-grid-box* box (+ (box-width box) margins) cb-height nil 0d0 0d0 nil
                               (box-width box)))
             (t (finish-independent-block box width cb-height)))))
        (t (layout-independent box cb-width cb-height available)))
      ;; top and bottom given with auto height: stretch vertically
      (when (and top bottom (eq (sref style +height+) :auto)
                 (not (member (box-kind box) '(:replaced :inline-replaced))))
        (let ((height (- cb-height top bottom (box-margin-top box) (box-margin-bottom box))))
          (when (> height (box-height box))
            (setf (box-height box)
                  (+ (clamp-height box (max 0d0 (- height (vertical-edges box))) cb-height)
                     (vertical-edges box))))))
      ;; auto margins center the box
      ;; (a replaced element with an auto size has its intrinsic size)
      (when (and left right (or (not (eq width-value :auto))
                                (member (box-kind box) '(:replaced :inline-replaced))))
        (let ((free (- cb-width left right (box-width box)))
              (ml-auto (eq (sref style +margin-left+) :auto))
              (mr-auto (eq (sref style +margin-right+) :auto)))
          (cond ((and ml-auto mr-auto)
                 (setf (box-margin-left box) (max 0d0 (/ free 2))))
                (ml-auto (setf (box-margin-left box) (- free (box-margin-right box)))))))
      (when (and top bottom (or (not (eq (sref style +height+) :auto))
                                (member (box-kind box) '(:replaced :inline-replaced))))
        (let ((free (- cb-height top bottom (box-height box)))
              (mt-auto (eq (sref style +margin-top+) :auto))
              (mb-auto (eq (sref style +margin-bottom+) :auto)))
          (cond ((and mt-auto mb-auto) (setf (box-margin-top box) (max 0d0 (/ free 2))))
                (mt-auto (setf (box-margin-top box) (- free (box-margin-bottom box)))))))
      ;; the position, first in the coordinates of CB's border box
      (multiple-value-bind (ox oy)
          (if (or (null container) (eq container cb))
              (values 0d0 0d0)
              (offset-between container cb))
        (let ((x (cond (left (+ cb-left left (box-margin-left box)))
                       (right (- (+ cb-left cb-width)
                                 right (box-margin-right box) (box-width box)))
                       ((getf (box-plist box) :static-right)
                        ;; (the static position of the right edge, in a
                        ;; right-to-left line)
                        (- (+ ox (getf (box-plist box) :static-x 0d0))
                           (box-margin-right box) (box-width box)))
                       (t (+ ox (getf (box-plist box) :static-x 0d0)
                             (static-alignment-offset box t)
                             (box-margin-left box)))))
              (y (cond (top (+ (if viewport 0d0 (box-border-top cb)) top
                               (box-margin-top box)))
                       (bottom (- (+ (if viewport 0d0 (box-border-top cb)) cb-height)
                                  bottom (box-margin-bottom box) (box-height box)))
                       (t (+ oy (getf (box-plist box) :static-y 0d0)
                             (static-alignment-offset box nil)
                             (box-margin-top box))))))
          (setf (box-x box) (- x ox)
                (box-y box) (- y oy)))))
    box))

(defun apply-relative-positions (root)
  "Shift the relatively positioned boxes under ROOT by their offsets."
  (do-boxes (box root)
    (let ((style (box-style box)))
      (when (and style (box-node box) (not (box-pseudo box))
                 (eq (sref style +position+) :relative)
                 (not (member (box-kind box) '(:text :marker))))
        (let* ((container (box-container box))
               (cb-width (if container (box-content-width container) *viewport-width*))
               (cb-height (if container (box-content-height container) *viewport-height*))
               (left (resolve-lp (sref style +left+) cb-width nil))
               (right (resolve-lp (sref style +right+) cb-width nil))
               (top (resolve-lp (sref style +top+) cb-height nil))
               (bottom (resolve-lp (sref style +bottom+) cb-height nil))
               (dx (cond (left left) (right (- right)) (t 0d0)))
               (dy (cond (top top) (bottom (- bottom)) (t 0d0))))
          (unless (and (zerop dx) (zerop dy))
            (if (eq (box-kind box) :inline)
                (shift-inline-box box dx dy)
                (progn (incf (box-x box) dx) (incf (box-y box) dy)))))))))

(defun box-transform-property-values (box)
  "The computed value of the transform property of BOX as getComputedStyle
gives it: the 6 numbers of matrix() when the transform stays in the
plane, else the 16 of matrix3d() (column by column); NIL for none."
  (let* ((style (box-style box))
         (transform (and style (sref style +transform+))))
    (when (consp transform)
      (let ((m (transform-functions-matrix box transform nil)))
        (flet ((e (i) (svref m i)))
          (if (and (every (lambda (i) (< (abs (e i)) 1d-9)) '(2 6 8 9 11 12 13 14))
                   (< (abs (- (e 10) 1)) 1d-9) (< (abs (- (e 15) 1)) 1d-9))
              (list (e 0) (e 4) (e 1) (e 5) (e 3) (e 7))
              (loop for c below 4
                    nconc (loop for r below 4 collect (e (+ (* r 4) c))))))))))

(defun transform-translation (box)
  "How far the transform and translate properties move BOX: dx and dy.
The boxes are moved by this when they are laid out; the rest of the
transform is applied when they are painted (BOX-PAINT-TRANSFORM)."
  (multiple-value-bind (a b c d e f) (box-transform-matrix box)
    (declare (ignore b c d))
    (if a (values e f) (values 0d0 0d0))))

(defun apply-transform-translations (root)
  "Shift the boxes under ROOT that a transform translates."
  (do-boxes (box root)
    (when (transform-shifted-p box)
      (shift-by-transform box))))

(defun transform-shifted-p (box)
  "True when the layout moves BOX by the translation of its transform."
  (let ((style (box-style box)))
    (and style (box-node box)
         (not (member (box-kind box) '(:text :marker :inline :viewport)))
         (transformed-style-p style))))

(defun shift-by-transform (box)
  "Move BOX by the translation of its transform (as APPLY-TRANSFORM-TRANSLATIONS)."
  (multiple-value-bind (dx dy) (transform-translation box)
    (unless (and (zerop dx) (zerop dy))
      (setf (getf (box-plist box) :transform-shift) (cons dx dy))
      (incf (box-x box) dx)
      (incf (box-y box) dy))))

(defun unshift-by-transform (box)
  "Put BOX back where it was before its transform moved it."
  (let ((shift (getf (box-plist box) :transform-shift)))
    (when shift
      (decf (box-x box) (car shift))
      (decf (box-y box) (cdr shift))
      (remf (box-plist box) :transform-shift))))

(defun restyle-boxes (viewport engine styles pseudo-elements)
  "Give the boxes of VIEWPORT (laid out) the new styles of their elements
without laying them out again, when only what painting does changed (see
clairn/css:paint-only-change-p): the opacity, the transform.  STYLES: an
EQ hash table element -> (old . new); PSEUDO-ELEMENTS: one element -> T of
the elements whose pseudo-elements (::before, ::after, ::marker) are
animated, whose styles are computed again.  The boxes that share the old
style of an element (its text) take the new one; those that a transform
moves are moved again.  NIL when that is not enough: the boxes must be laid
out again (some may have been changed meanwhile)."
  (incf *box-styles-generation*)
  (let ((map (make-hash-table :test 'eq))
        (found '())
        (moved nil))
    ;; the old styles of the boxes, and their new ones
    (do-boxes (box viewport)
      (let ((node (box-node box))
            (style (box-style box))
            (pseudo (box-pseudo box)))
        (when (and node style (element-p node))
          (cond
            ((null pseudo)
             (let ((cell (gethash node styles)))
               (when (and cell (or (eq style (car cell)) (equalp style (car cell))))
                 (setf (gethash style map) (cdr cell)))))
            ((and (gethash node pseudo-elements) (member pseudo '(:before :after :marker)))
             (push (cons node pseudo) found)
             (unless (gethash style map)
               (let ((new (pseudo-style engine node pseudo)))
                 (cond ((null new)
                        (unless (eq pseudo :marker) (return-from restyle-boxes nil)))
                       ((equalp new style))
                       ((paint-only-change-p style new) (setf (gethash style map) new))
                       (t (return-from restyle-boxes nil))))))))))
    ;; an animated pseudo-element without a box must still have none
    (maphash (lambda (element value)
               (declare (ignore value))
               (dolist (pseudo (animated-pseudo-elements element))
                 (unless (member (cons element pseudo) found :test #'equal)
                   (let ((style (element-style element)))
                     (when (or (null style)
                               (case pseudo
                                 ((:before :after)
                                  (let ((s (pseudo-style engine element pseudo)))
                                    (and s (consp (sref s +content+))
                                         (not (eq (sref s +display+) :none)))))
                                 (:marker (eq (sref style +display+) :list-item))
                                 (t t)))
                       (return-from restyle-boxes nil))))))
             pseudo-elements)
    (when (plusp (hash-table-count map))
      (do-boxes (box viewport)
        (let ((new (gethash (box-style box) map)))
          (when new
            (let ((old (box-style box))
                  (was (transform-shifted-p box)))
              (setf (box-style box) new)
              (when (and (or was (transform-shifted-p box))
                         (not (and (equalp (sref old +transform+) (sref new +transform+))
                                   (equalp (sref old +translate+) (sref new +translate+))
                                   (equalp (sref old +rotate+) (sref new +rotate+))
                                   (equalp (sref old +scale+) (sref new +scale+))
                                   (equalp (sref old +transform-origin+)
                                           (sref new +transform-origin+)))))
                (unshift-by-transform box)
                (when (transform-shifted-p box) (shift-by-transform box))
                (forget-scroll-reach box)
                (setf moved t))))))
      (when (and moved (eq (box-kind viewport) :viewport))
        (note-viewport-extent viewport)))
    t))

(defun sticky-boxes (root)
  "The boxes under ROOT with position: sticky, in tree order (outermost
first).  Kept on ROOT: the box tree does not change until the next layout."
  (let ((cached (getf (box-plist root) :sticky-boxes :unset)))
    (if (listp cached)
        cached
        (let ((found '()))
          (do-boxes (box root)
            (let ((style (box-style box)))
              (when (and style (eq (sref style +position+) :sticky)
                         (not (member (box-kind box) '(:text :marker :inline :viewport))))
                (push box found))))
          (setf (getf (box-plist root) :sticky-boxes) (nreverse found))))))

(defun sticky-scroll-container (box)
  "The nearest scroll container around BOX (whose scrollport BOX sticks
to), or NIL for the viewport."
  (do ((c (box-container box) (box-container c)))
      ((or (null c) (eq (box-kind c) :viewport)) nil)
    (when (and (box-style c) (scroll-container-p (box-style c))
               (not (getf (box-plist c) :no-clip)))
      (return c))))

(defun sticky-constraint-box (box)
  "The box that BOX with position: sticky does not leave: its containing
block, or for a part of a table (cell, row, row group) the table, as Chrome."
  (if (member (box-kind box) '(:table-cell :table-row :table-row-group))
      (do ((c (box-container box) (box-container c)))
          ((or (null c) (member (box-kind c) '(:table :inline-table)))
           (or c (box-container box))))
      (box-container box)))

(defun apply-sticky-positions (root scroll-y &optional (scroll-x 0d0))
  "Move the boxes under ROOT with position: sticky to where they stick
when the page is scrolled to SCROLL-X, SCROLL-Y (and the scroll containers
to the offsets kept on their elements): no further than top (or bottom,
left, right) from the edge of the scrollport of the nearest scroll
container (the viewport, or a box with overflow other than visible; inside
its padding), and
never out of their containing block (for parts of a table: the table).
True when a box moved."
  (let ((moved nil)
        (view-width (box-width root))
        (view-height (box-height root)))
    (dolist (box (sticky-boxes root))
      (let ((style (box-style box))
            (container (box-container box))
            (limit-box (sticky-constraint-box box))
            (old (getf (box-plist box) :sticky-dy 0d0))
            (old-x (getf (box-plist box) :sticky-dx 0d0)))
        (when (and container limit-box)
          (decf (box-y box) old)
          (decf (box-x box) old-x)
          (multiple-value-bind (port-x port-y port-width port-height)
              (let ((scroller (sticky-scroll-container box)))
                (if scroller
                    ;; (as Chrome: inside the padding of the scroll container)
                    (multiple-value-bind (sx sy) (box-absolute-position scroller)
                      (values (+ sx (box-content-x scroller))
                              (+ sy (box-content-y scroller))
                              (box-content-width scroller)
                              (box-content-height scroller)))
                    (values scroll-x scroll-y view-width view-height)))
            (multiple-value-bind (cx cy) (box-absolute-position container)
              (multiple-value-bind (lx ly) (box-absolute-position limit-box)
                (let ((x (+ cx (box-x box)))
                       (width (box-width box))
                       (cb-left (+ lx (box-border-left limit-box) (box-padding-left limit-box)))
                       (cb-right (- (+ lx (box-width limit-box))
                                    (box-border-right limit-box)
                                    (box-padding-right limit-box)))
                       (left (resolve-lp (sref style +left+) port-width nil))
                       (right (resolve-lp (sref style +right+) port-width nil))
                       (dx 0d0))
                  ;; the same across: left and right
                  (when right
                    (let ((limit (- (+ port-x port-width) right)))
                      (when (> (+ x width) limit)
                        (setf dx (max (- limit (+ x width))
                                      (min 0d0 (- (+ cb-left (box-margin-left box)) x)))))))
                  (when left
                    (let ((limit (+ port-x left)))
                      (when (< (+ x dx) limit)
                        (setf dx (min (- limit x)
                                      (max 0d0 (- cb-right (box-margin-right box)
                                                  (+ x width))))))))
                  (incf (box-x box) dx)
                  (setf (getf (box-plist box) :sticky-dx) dx)
                  (unless (= dx old-x) (setf moved t)))
                (let ((y (+ cy (box-y box))) ; where it is without sticking
                       (height (box-height box))
                       (cb-top (+ ly (box-border-top limit-box) (box-padding-top limit-box)))
                       (cb-bottom (- (+ ly (box-height limit-box))
                                     (box-border-bottom limit-box)
                                     (box-padding-bottom limit-box)))
                       (top (resolve-lp (sref style +top+) port-height nil))
                       (bottom (resolve-lp (sref style +bottom+) port-height nil))
                       (dy 0d0))
                  (when bottom
                    ;; its bottom edge stays above the bottom of the scrollport ...
                    (let ((limit (- (+ port-y port-height) bottom)))
                      (when (> (+ y height) limit)
                        ;; ... but it does not leave its containing block
                        (setf dy (max (- limit (+ y height))
                                      (min 0d0 (- (+ cb-top (box-margin-top box)) y)))))))
                  (when top
                    (let ((limit (+ port-y top)))
                      (when (< (+ y dy) limit)
                        (setf dy (min (- limit y)
                                      (max 0d0 (- cb-bottom (box-margin-bottom box)
                                                  (+ y height))))))))
                  (incf (box-y box) dy)
                  (setf (getf (box-plist box) :sticky-dy) dy)
                  (unless (= dy old) (setf moved t)))))))))
    moved))

(defun shift-inline-box (box dx dy)
  "Move the fragments of the inline BOX and of the boxes inside it."
  (labels ((walk (b)
             (dolist (f (box-fragments b))
               (incf (frag-x f) dx) (incf (frag-y f) dy) (incf (frag-baseline f) dy))
             (dolist (c (box-children b))
               (if (member (box-kind c) '(:inline :text))
                   (walk c)
                   (progn (incf (box-x c) dx) (incf (box-y c) dy))))))
    (walk box)))

;;; ---- the document

(defun layout-document (document engine &key (width 1280) (height 720)
                                             (scroll-x 0d0) (scroll-y 0d0))
  "Build the box tree of the styled DOCUMENT and lay it out for a viewport
WIDTH x HEIGHT px.  Returns the :viewport box; its height is the height of
the page.  The elements with content-visibility: auto are judged with the
page scrolled to SCROLL-X, SCROLL-Y (SETTLE-CONTENT-VISIBILITY); the second
value is the changes of their states."
  (funcall *settle-content-visibility*
           (layout-document-whole document engine :width width :height height)
           engine :scroll-x scroll-x :scroll-y scroll-y))

(defun layout-document-whole (document engine &key (width 1280) (height 720))
  "LAYOUT-DOCUMENT without judging content-visibility: auto."
  (let* ((*viewport-width* (coerce width 'double-float))
         (*viewport-height* (coerce height 'double-float))
         (*viewport-left* 0d0)
         (*positioned* '())
         (*engine* engine)
         (*anonymous-styles* (anonymous-style-cache))
         (*quote-depth* 0)
         (*quotes-used* nil)
         (*counters-used* nil)
         (*list-ordinals* (make-hash-table :test 'eq))
         (*floats-placed* nil)
         (*inline-templates* (make-hash-table :test 'eq))
         (*last-template* nil)
         (*quirks* (eq (clairn/dom:document-mode document) :quirks))
         (*focused-field* nil)
         (viewport (build-box-tree document))
         (root (first (box-children viewport))))
    (setf (box-width viewport) *viewport-width*
          (box-height viewport) *viewport-height*)
    ;; the gutter that the root's scrollbar-gutter keeps narrows the
    ;; initial containing block (not the viewport units)
    (when (and root (box-style root))
      (multiple-value-bind (left right) (scrollbar-gutter (box-style root))
        (setf *viewport-left* left
              *viewport-width* (max 0d0 (- *viewport-width* left right)))))
    (when root
      (let ((fctx (make-float-context)))
        (layout-block-level root *viewport-width* *viewport-height* fctx 0d0
                            (margin-value (collapsed-top-margin root *viewport-width*)))
        (setf (box-y root) (margin-value (collapsed-top-margin root *viewport-width*)))
        (incf (box-x root) *viewport-left*))
      ;; the boxes of the top layer (children of the viewport after the root)
      ;; are positioned in the viewport
      (dolist (child (rest (box-children viewport)))
        (when (getf (box-plist child) :top-layer)
          (note-positioned child 0d0 0d0)))
      ;; out-of-flow boxes, outermost first; laying one out may find more
      (loop while *positioned*
            do (let ((batch (reverse *positioned*)))
                 (setf *positioned* '())
                 (dolist (box batch)
                   (layout-positioned box))))
      (when *focused-field*
        (reveal-focused-field *focused-field*))
      (apply-relative-positions viewport)
      (apply-transform-translations viewport)
      (apply-sticky-positions viewport 0d0)
      (setf (box-scroll-width viewport) (box-width viewport)
            (box-scroll-height viewport) *viewport-height*)
      ;; overflow of the root element (or else of body) is the viewport's:
      ;; those boxes do not clip, and what overflows them scrolls with the page
      (mark-viewport-overflow root)
      (note-viewport-extent viewport)
      (setf (getf (box-plist viewport) :whole-layout-only)
            (cond (*quotes-used* :quotes) (*counters-used* :counters)
                  (*floats-placed* :floats) (*quirks* :quirks))
            (getf (box-plist viewport) :geometry)
            (list *viewport-width* *viewport-height* *viewport-left*)))
    (setf (getf (box-plist viewport) :layout-size)
          (cons (coerce width 'double-float) (coerce height 'double-float)))
    viewport))

(defun reveal-focused-field (field)
  "The text field FIELD (a box, laid out) has the focus: scroll its text to its caret."
  (let* ((element (box-node field))
         (value (or (if (html-element-named element "textarea")
                        (script-control-value element (clairn/dom:text-content element))
                        (control-value-string element))
                    ""))
         (plist (clairn/dom:node-plist element))
         (end (getf plist :selection-end))
         (index (if (and (integerp end) (<= 0 end (length value))) end (length value))))
    (cond ((not (html-element-named element "textarea"))
           (scroll-text-field field value index))
          ;; a textarea scrolls when its caret moved (the user may
          ;; scroll it away from the caret)
          ((getf plist :reveal-caret)
           (remf (clairn/dom:node-plist element) :reveal-caret)
           (scroll-text-area field value index)))))

;;; ---- laying out only the parts that changed
;;;
;;; When what changed in the document since its layout is in a few blocks
;;; (the text of a line, the children of an element), the boxes of the
;;; smallest block around each change are built and laid out again alone,
;;; with what their container gave them the last time (:FLOW-ARGS).  When
;;; the new box takes the same place as the old one (its size, its margins
;;; and what collapses through them, its baseline, its intrinsic widths),
;;; nothing around it changes: it replaces the old box.  Else the whole
;;; document is laid out again.  Floats, positioned boxes, layers and
;;; quotes in a part (or around: floats and quotes anywhere) make a whole
;;; layout.

(defun relayout-candidate-p (box)
  "True when BOX can be laid out again alone: an in-flow block (or flex or
grid container) of a block container, or an item of a flex or grid
container (not of a subgrid), with the arguments of its last layout."
  (when (positioned-part-p box)
    (return-from relayout-candidate-p t))
  (let ((parent (box-parent box))
        (element (box-node box))
        (style (box-style box)))
    (and (member (box-kind box) '(:block :flex :grid))
         (element-p element)
         (null (box-pseudo box))
         (not (html-element-named element "html" "body"))
         (not (getf (box-plist box) :top-layer))
         style
         (eq (sref style +position+) :static)
         (eq (sref style +float+) :none)
         parent
         (element-p (box-node parent))
         (eq (sref (box-style parent) +writing-mode+) :horizontal-tb)
         (eq (sref style +writing-mode+) :horizontal-tb)
         (case (box-kind parent)
           (:block (and (getf (box-plist box) :flow-args)
                        (not (has-inline-content-p parent))))
           ((:flex :grid)
            (and (getf (box-plist box) :item-args)
                 (not (getf (box-plist box) :subgrid-cols))
                 (not (getf (box-plist box) :subgrid-rows))
                 (not (getf (box-plist parent) :subgrid-cols))
                 (not (getf (box-plist parent) :subgrid-rows))))))))

(defun item-place-p (old new)
  "True when the flex or grid item NEW, laid out as OLD was, answers what
its container asked OLD as OLD did (the heights it measured, its size,
margins and baseline)."
  (let ((ic (getf (box-plist old) :item-cache)))
    (and ic
         (every (lambda (entry)
                  ;; ((width height-key cbw cbh) . height): see LAYOUT-ITEM
                  (destructuring-bind ((width height cbw cbh) . answer) entry
                    (and (realp width)
                         (let ((args (getf (box-plist old) :item-args)))
                           (= answer (funcall *measure-item* new width height
                                                   (or cbw (third args)) (or cbh (fourth args))))))))
                (ic-measures ic))
         (destructuring-bind (width height cb-width cb-height) (getf (box-plist old) :item-args)
           (funcall *layout-item* new width height cb-width cb-height)
           t)
         (= (box-width old) (box-width new))
         (= (box-height old) (box-height new))
         (= (box-margin-top old) (box-margin-top new))
         (= (box-margin-right old) (box-margin-right new))
         (= (box-margin-bottom old) (box-margin-bottom new))
         (= (box-margin-left old) (box-margin-left new))
         (equal (box-baseline old) (box-baseline new))
         (equal (box-first-baseline old) (box-first-baseline new)))))

(defun relayout-part-of (node)
  "The box of the smallest block around NODE that can be laid out again
alone, or NIL."
  (do ((n (if (element-p node) node (clairn/dom:node-parent node)) (clairn/dom:node-parent n)))
      ((not (element-p n)) nil)
    (let ((box (element-box n)))
      (when (and box (relayout-candidate-p box))
        (return box)))))

(defun simple-subtree-p (box)
  "True when the subtree of BOX has no float, positioned box or layer (it
is laid out within BOX alone and painted with it)."
  (let ((stack (list box)))
    (loop while stack
          do (let ((b (pop stack)))
               (let ((style (box-style b)))
                 (when (and style (not (member (box-kind b) '(:text :br :marker))))
                   (when (or (not (eq (sref style +float+) :none))
                             (and (not (eq b box)) (box-node b) (layered-box-p b))
                             (and (eq b box) (stacking-context-p b)
                                  ;; (one that content-visibility alone makes
                                  ;; is laid out again alone: the layers around
                                  ;; are found again, FORGET-COMPUTED-AROUND)
                                  (not (and (cv-contained-p style)
                                            (eq (sref style +position+) :static)
                                            (let ((*cv-stacking* nil))
                                              (not (stacking-context-p b)))))))
                     (return-from simple-subtree-p nil))))
               (dolist (child (box-children b)) (push child stack))))
    t))

(defun same-margin-p (a b)
  (or (and (null a) (null b))
      (and a b (= (margin-positive a) (margin-positive b))
           (= (margin-negative a) (margin-negative b)))))

(defun same-place-p (old new cb-width)
  "True when the laid out box NEW takes the place of OLD for its container."
  (and (= (box-x old) (box-x new))
       (= (box-width old) (box-width new))
       (= (box-height old) (box-height new))
       (= (box-margin-top old) (box-margin-top new))
       (= (box-margin-right old) (box-margin-right new))
       (= (box-margin-bottom old) (box-margin-bottom new))
       (= (box-margin-left old) (box-margin-left new))
       (equal (box-baseline old) (box-baseline new))
       (same-margin-p (getf (box-plist old) :bottom-margin) (getf (box-plist new) :bottom-margin))
       (same-margin-p (collapsed-top-margin old cb-width) (collapsed-top-margin new cb-width))
       (eq (empty-block-p old) (empty-block-p new))))

(defun intrinsic-change-harmless-p (old new &key container-done)
  "NEW has replaced OLD in the box tree: true when the layout around it
used no intrinsic width that this changes.  The intrinsic widths of the
ancestors that had them are computed again, up to one that does not
change.  CONTAINER-DONE: the container of NEW (a flex or grid item) was
laid out again with them."
  (when (null (box-min-content old))
    (return-from intrinsic-change-harmless-p t))
  (setf (getf (box-plist new) :intrinsic-used) (getf (box-plist old) :intrinsic-used))
  (let ((*intrinsic-depth* 1)
        ;; (the child of BOX that changed: the box it was, its widths then)
        (child-was nil) (child-min nil) (child-max nil) (child nil))
    (do ((was old (box-parent was))
         (box new (box-parent box)))
        ((or (null box) (eq (box-kind box) :viewport)) t)
      (let ((min (box-min-content was)) (max (box-max-content was)))
        (unless (eq box new)
          (unless min (return t))       ; (no one asked for them)
          (setf (box-min-content box) nil (box-max-content box) nil))
        (unless (and child
                     (block-intrinsic-after-child-change box child-was child-min child-max
                                                         child min max))
          (ensure-intrinsic box))
        (setf child-was was child-min min child-max max child box)
        (cond ((and (= min (box-min-content box)) (= max (box-max-content box)))
               (return t))
              ((and container-done (eq box new)))
              ((getf (box-plist box) :intrinsic-used)
               (return nil)))))))

(defun forget-box-elements (box)
  "The elements of the subtree of BOX lose their boxes (it is replaced).
Returns the elements and their boxes, for RESTORE-BOX-ELEMENTS."
  (let ((stack (list box)) (forgotten '()))
    (loop while stack
          do (let ((b (pop stack)))
               (when (and (element-p (box-node b)) (eq (element-box (box-node b)) b))
                 (push (cons (box-node b) b) forgotten)
                 (setf (element-box (box-node b)) nil))
               (dolist (child (box-children b)) (push child stack))))
    forgotten))

(defun restore-box-elements (forgotten)
  "The elements FORGOTTEN (see FORGET-BOX-ELEMENTS) get their boxes again."
  (loop for (element . box) in forgotten
        do (setf (element-box element) box)))

;;; A part that is only taller or shorter (a folder of a tree opened): the
;;; blocks after it move, and the blocks around it grow, up to one whose
;;; height does not depend on its content (a scroll container).

(defun taller-only-p (old new cb-width)
  "True when the laid out block NEW differs from OLD in its height alone."
  (and (= (box-x old) (box-x new))
       (= (box-width old) (box-width new))
       (= (box-margin-top old) (box-margin-top new))
       (= (box-margin-bottom old) (box-margin-bottom new))
       (= (box-margin-left old) (box-margin-left new))
       (= (box-margin-right old) (box-margin-right new))
       (not (empty-block-p old)) (not (empty-block-p new))
       (same-margin-p (getf (box-plist old) :bottom-margin) (getf (box-plist new) :bottom-margin))
       (same-margin-p (collapsed-top-margin old cb-width) (collapsed-top-margin new cb-width))))

(defun subtree-without-layers-p (box)
  "True when nothing in the subtree of BOX (BOX too) is a layer or a float."
  (let ((cached (getf (box-plist box) :no-layers)))
    (if (and cached (eql (car cached) *box-styles-generation*))
        (cdr cached)
        (let ((ok (let ((stack (list box)))
                    (loop while stack
                          do (let ((b (pop stack)))
                               (when (and (box-node b) (box-style b)
                                          (not (member (box-kind b) '(:text :br :marker)))
                                          (or (layered-box-p b)
                                              (not (eq (sref (box-style b) +float+) :none))))
                                 (return nil))
                               (dolist (child (box-children b)) (push child stack)))
                          finally (return t)))))
          (setf (getf (box-plist box) :no-layers) (cons *box-styles-generation* ok))
          ok))))

(defun height-sizing (box)
  "How the height of the block BOX follows its content: :CONTENT (it is
that of its content), :FIXED (a length of its style), else NIL."
  (let* ((style (box-style box))
         (height (and style (sref style +height+))))
    (cond ((null style) nil)
          ((not (eq (sref style +column-count+) :auto)) nil)
          ((member (and (box-parent box) (box-kind (box-parent box))) '(:flex :grid))
           ;; a flex or grid item: fixed when its container gave it a height
           ;; without asking what its content needs
           (let ((args (getf (box-plist box) :item-args))
                 (ic (getf (box-plist box) :item-cache)))
             (and args (realp (second args)) ic (null (ic-measures ic))
                  :fixed)))
          ((and (realp height)
                (let ((min (sref style +min-height+)) (max (sref style +max-height+)))
                  (and (or (keywordp min) (realp min)) (or (eq max :none) (realp max)))))
           :fixed)
          ((and (eq height :auto)
                (let ((min (sref style +min-height+)))
                  (or (keywordp min) (and (realp min) (zerop min))))
                (eq (sref style +max-height+) :none))
           :content))))

(defun height-change-chain (box delta)
  "When BOX becomes DELTA taller (or shorter) and the boxes after it can
just move: the list of (box . delta) of the boxes that grow, from BOX up
to the one that does not (or to the viewport), else NIL.  Second value: a
flex or grid item whose height its container chose after asking what its
content needs, where the chain stops (its container is to be laid out
again: RELAYOUT-CONTAINER)."
  (let ((chain (list (cons box delta))))
    (loop
      (let ((parent (box-parent box)))
        (cond
          ((null parent) (return nil))
          ((eq (box-kind parent) :viewport) (return (nreverse chain)))
          ((not (and (eq (box-kind parent) :block)
                     (not (has-inline-content-p parent))
                     (null (box-lines parent))
                     (box-style parent)
                     (eq (sref (box-style parent) +writing-mode+) :horizontal-tb)
                     (not (eq (sref (box-style parent) +display+) :table-cell))
                     (every (lambda (child)
                              (or (member (box-kind child) '(:text :br :marker))
                                  (and (in-flow-block-p child)
                                       (or (eq child box) (subtree-without-layers-p child)))))
                            (box-children parent))))
           (return nil))
          (t
           (case (height-sizing parent)
             ;; (its height stays: what is in it overflows otherwise)
             (:fixed (return (nreverse chain)))
             (:content (push (cons parent delta) chain)
              (setf box parent))
             (t (if (and (member (and (box-parent parent) (box-kind (box-parent parent)))
                                 '(:flex :grid))
                         (getf (box-plist parent) :item-args))
                    (return (values (nreverse chain) parent))
                    (return nil))))))))))

(defun relayout-container (item &key keep-cache)
  "The content of the flex or grid item ITEM changed: lay out its container
again, in place (the other items keep their layouts: LAYOUT-ITEM).  True
when the container keeps its size and place.  KEEP-CACHE: ITEM's item
cache (layouts and measures) was made for its new content and is kept."
  (let ((container (box-parent item)))
    (when (relayout-candidate-p container)
      (let ((width (box-width container)) (height (box-height container))
            (x (box-x container)) (y (box-y container))
            (margins (list (box-margin-top container) (box-margin-right container)
                           (box-margin-bottom container) (box-margin-left container)))
            (baseline (box-first-baseline container)))
        (unless keep-cache
          (remf (box-plist item) :item-cache))
        (if (eq (box-kind (box-parent container)) :block)
            (destructuring-bind (cb-width cb-height fx) (getf (box-plist container) :flow-args)
              (declare (ignore fx))
              (unless (zerop (layout-block-level container cb-width cb-height
                                                 (make-float-context) 0d0 0d0))
                (return-from relayout-container nil)))
            (destructuring-bind (w h cb-width cb-height) (getf (box-plist container) :item-args)
              (remf (box-plist container) :item-cache)
              (funcall *layout-item* container w h cb-width cb-height)))
        (setf (box-x container) x (box-y container) y)
        (and (null *positioned*)
             (= width (box-width container)) (= height (box-height container))
             (equal margins (list (box-margin-top container) (box-margin-right container)
                                  (box-margin-bottom container) (box-margin-left container)))
             (equal baseline (box-first-baseline container)))))))

(defun apply-height-change (box chain)
  "BOX (which replaced the first box of CHAIN) has its new height: move the
boxes after each box of CHAIN (of HEIGHT-CHANGE-CHAIN), and make the
others of CHAIN taller."
  (let ((delta (cdr (first chain))))
    (loop for (b) in (rest chain)
          do (incf (box-height b) delta))
    (loop for (b) in chain
          for child = box then b
          do (let ((after nil))
               (dolist (sibling (box-children (box-parent child)))
                 (if after
                     (incf (box-y sibling) delta)
                     (when (eq sibling child) (setf after t))))))
    ;; (the page may be scrolled that much farther)
    (let ((top (car (first (last chain)))))
      (when (and (box-parent top) (eq (box-kind (box-parent top)) :viewport))
        (note-viewport-extent (box-parent top))))))

;;; Absolutely positioned boxes (dialogs, menus, popups): one is laid out
;;; alone in its containing block, from the static position it had (the
;;; flow around it did not change); one that came or went, whose insets
;;; place it (no static position), is added or removed alone.

(defun positioned-part-p (box)
  "True when BOX is an absolutely positioned box that can be laid out again
alone (its static position known)."
  (let ((style (box-style box)) (element (box-node box)))
    (and style (element-p element) (null (box-pseudo box))
         (member (sref style +position+) '(:absolute :fixed))
         (member (box-kind box) '(:block :flex :grid))
         (box-parent box)
         (not (getf (box-plist box) :top-layer))
         (getf (box-plist box) :static-x)
         (eq (sref style +writing-mode+) :horizontal-tb))))

(defun lay-out-positioned (box)
  "Lay out the absolutely positioned BOX (in the tree) and the ones inside
it; true when all have their containing blocks inside BOX (or are BOX), and
nothing sticks (position: sticky) in it."
  (let ((*positioned* (list box)) (ok t))
    (loop while *positioned*
          do (let ((batch (reverse *positioned*)))
               (setf *positioned* '())
               (dolist (b batch)
                 (unless (or (eq b box)
                             (do ((c (containing-block-of-positioned b) (box-parent c)))
                                 ((null c) nil)
                               (when (eq c box) (return t))))
                   (setf ok nil))
                 (layout-positioned b))))
    (apply-relative-positions box)
    (apply-transform-translations box)
    (do-boxes (b box)
      (when (and (box-style b) (box-node b)
                 (not (member (box-kind b) '(:text :br :marker)))
                 (eq (sref (box-style b) +position+) :sticky))
        (setf ok nil)))
    ok))

(defun relayout-positioned (old)
  "Build and lay out again the absolutely positioned box OLD.  True when
done; else NIL."
  (let* ((parent (box-parent old))
         (element (box-node old))
         (temporary (make-box :block nil (box-style parent))))
    (forget-box-elements old)
    (build-element temporary element)
    (let ((new (first (box-children temporary))))
      (unless (and new (null (rest (box-children temporary)))
                   (eq (box-kind new) (box-kind old))
                   (eq (element-box element) new))
        (return-from relayout-positioned nil))
      (setf (box-parent new) parent
            (box-children parent) (substitute new old (box-children parent)))
      (dolist (key '(:static-x :static-y :static-right :static-alignment))
        (setf (getf (box-plist new) key) (getf (box-plist old) key)))
      (unless (and (lay-out-positioned new)
                   (not *floats-placed*) (not *quotes-used*) (not *counters-used*))
        (return-from relayout-positioned nil))
      (replace-scrollers parent old new)
      (forget-computed-around parent :scrollers nil)
      t)))

(defun placed-by-insets-p (style)
  "True when the insets of the absolutely positioned STYLE place it on both
axes (its static position does not count)."
  (and (not (and (eq (sref style +top+) :auto) (eq (sref style +bottom+) :auto)))
       (not (and (eq (sref style +left+) :auto) (eq (sref style +right+) :auto)))))

(defun positioned-children-change (element)
  "When the children of ELEMENT changed in absolutely positioned elements
placed by their insets alone, which came or went: add their boxes to its
box (laid out), remove those of the others, and return true.  Else NIL
(nothing done)."
  (let ((box (element-box element)))
    (unless (and box (box-style box)
                 (not (member (box-kind box) '(:inline :text :br :marker)))
                 (eq (sref (box-style box) +writing-mode+) :horizontal-tb))
      (return-from positioned-children-change nil))
    (let ((gone '()) (came '()) (kids '()))
      ;; (its text children may have changed too: not told here)
      (do ((child (clairn/dom:node-first-child element) (clairn/dom:node-next-sibling child)))
          ((null child))
        (cond ((element-p child)
               (let ((style (element-style child)))
                 (cond ((or (null style) (eq (sref style +display+) :none)))
                       ((eq (sref style +display+) :contents)
                        (return-from positioned-children-change nil))
                       ((and (member (sref style +position+) '(:absolute :fixed))
                             (null (element-box child)))
                        (unless (placed-by-insets-p style)
                          (return-from positioned-children-change nil))
                        (push child came))
                       (t (push child kids)))))
              ((and (clairn/dom:text-p child)
                    (find-if-not #'ascii-whitespace-p (clairn/dom:text-data child)))
               (return-from positioned-children-change nil))))
      (setf kids (nreverse kids))
      ;; the boxes of the elements that went are positioned ones; the others
      ;; are those of the element children that stay, in order
      (let ((staying '()))
        (dolist (b (box-children box))
          (let ((node (box-node b)))
            (cond ((or (null node) (box-pseudo b) (eq node element)
                       (member (box-kind b) '(:text :br :marker))))
                  ((not (eq (clairn/dom:node-parent node) element))
                   (unless (and (box-style b)
                                (member (sref (box-style b) +position+) '(:absolute :fixed)))
                     (return-from positioned-children-change nil))
                   (push b gone))
                  (t (push node staying)))))
        (unless (equal (remove-duplicates (nreverse staying)) kids)
          (return-from positioned-children-change nil)))
      (when (and (null gone) (null came))
        (return-from positioned-children-change nil))
      (dolist (b gone)
        (forget-box-elements b)
        (setf (box-children box) (remove b (box-children box)))
        (replace-scrollers box b nil))
      (dolist (child (reverse came))
        (let ((temporary (make-box :block nil (box-style box))))
          (build-element temporary child)
          (let ((new (first (box-children temporary))))
            (unless (and new (null (rest (box-children temporary)))
                         (eq (element-box child) new))
              (return-from positioned-children-change nil))
            (setf (box-parent new) box)
            ;; (in the order of the document, before what comes after it)
            (let ((next (do ((n (clairn/dom:node-next-sibling child) (clairn/dom:node-next-sibling n)))
                            ((null n) nil)
                          (when (and (element-p n) (element-box n)
                                     (eq (box-parent (element-box n)) box))
                            (return (element-box n))))))
              (setf (box-children box)
                    (if next
                        (loop for b in (box-children box)
                              when (eq b next) collect new
                              collect b)
                        ;; (before the ::after box)
                        (let ((after (find-if (lambda (b) (eq (box-pseudo b) :after))
                                              (box-children box))))
                          (if after
                              (loop for b in (box-children box)
                                    when (eq b after) collect new
                                    collect b)
                              (append (box-children box) (list new)))))))
            (setf (getf (box-plist new) :static-x) 0d0
                  (getf (box-plist new) :static-y) 0d0
                  (getf (box-plist new) :static-right) nil)
            (unless (lay-out-positioned new)
              (return-from positioned-children-change nil))
            (replace-scrollers box nil new))))
      (forget-computed-around box :scrollers nil)
      t)))

(defun positioned-children-change-possible-p (element)
  "True when absolutely positioned children of ELEMENT may have come (they
have no box) or gone (boxes of ELEMENT's are of elements that are no
longer its children), and no other child did nor changed its style.
\(ELEMENT is noted for the styles of its children too, see RELAYOUT-PARTS:
a child that stays, its style changed, is laid out with the part around.)"
  (let ((some nil))
    (do ((child (clairn/dom:node-first-child element) (clairn/dom:node-next-sibling child)))
        ((null child))
      (when (element-p child)
        (let ((style (element-style child))
              (box (element-box child)))
          (cond ((null box)
                 (when (and style (not (eq (sref style +display+) :none)))
                   (unless (member (sref style +position+) '(:absolute :fixed))
                     (return-from positioned-children-change-possible-p nil))
                   (setf some t)))
                ((not (same-style-p (box-style box) style))
                 (return-from positioned-children-change-possible-p nil))))))
    (dolist (b (box-children (element-box element)) some)
      (let ((node (box-node b)))
        (when (and (element-p node) (null (box-pseudo b)) (not (eq node element))
                   (not (eq (clairn/dom:node-parent node) element)))
          (unless (and (box-style b)
                       (member (sref (box-style b) +position+) '(:absolute :fixed)))
            (return nil))
          (setf some t))))))

(defun inside-new-positioned-p (node elements)
  "True when NODE is in an absolutely positioned child of one of ELEMENTS
that has no box yet (it is laid out when it is added)."
  (do ((n node (clairn/dom:node-parent n)))
      ((not (element-p n)) nil)
    (let ((parent (clairn/dom:node-parent n)))
      (when (and (member parent elements) (null (element-box n)))
        (return t)))))

(defun relayout-part (old)
  "Build and lay out again the block OLD alone; replace it when its new box
takes its place.  True when done; :OUTER when it does not take its place
(nothing changed: the part around it may be laid out instead); else NIL."
  (when (positioned-part-p old)
    (return-from relayout-part (relayout-positioned old)))
  (unless (simple-subtree-p old)
    ;; (floats or layers inside: the part around it, maybe a positioned one)
    (return-from relayout-part :outer))
  (let* ((parent (box-parent old))
         (element (box-node old))
         (temporary (make-box :block nil (box-style parent)))
         (forgotten '())
         (moved nil)
         (container-item nil)
         (keep-item-cache nil)
         (container-done nil))
    (setf forgotten (forget-box-elements old))
    (build-element temporary element)
    (let ((new (first (box-children temporary))))
      (unless (and new (null (rest (box-children temporary)))
                   (eq (box-kind new) (box-kind old))
                   (eq (element-box element) new)
                   (simple-subtree-p new))
        (return-from relayout-part nil))
      (setf (box-parent new) parent)
      (if (eq (box-kind parent) :block)
          (destructuring-bind (cb-width cb-height x) (getf (box-plist old) :flow-args)
            (let ((shift (layout-block-level new cb-width cb-height (make-float-context) 0d0 0d0)))
              (unless (and (zerop shift) (null *positioned*) (not *floats-placed*)
                         (not *quotes-used*) (not *counters-used*)
                           (= x (box-x new)))
                (return-from relayout-part nil)))
            (setf (box-x new) (box-x old))
            (unless (same-place-p old new cb-width)
              (multiple-value-bind (chain item)
                  (and (taller-only-p old new cb-width)
                       (height-change-chain old (- (box-height new) (box-height old))))
                (unless chain
                  (restore-box-elements forgotten)
                  (return-from relayout-part :outer))
                (setf moved chain container-item item)))
            (setf (getf (box-plist new) :flow-args) (getf (box-plist old) :flow-args)))
          ;; (a flex or grid item)
          (progn
            (unless (and (null *positioned*) (not *floats-placed*)
                         (not *quotes-used*) (not *counters-used*))
              (return-from relayout-part nil))
            (unless (item-place-p old new)
              (unless (and (relayout-candidate-p parent) (not (positioned-part-p parent)))
                (restore-box-elements forgotten)
                (return-from relayout-part :outer))
              ;; (its container is laid out again in place, with NEW's
              ;; layouts and measures kept: what NEW answers is new)
              (setf container-item new
                    keep-item-cache t
                    container-done (multiple-value-list (box-hit-extent parent))))
            (setf (box-x new) (box-x old))))
      ;; (its own intrinsic widths, used around it, changed: the part
      ;; around it)
      (when (and (box-min-content old) (getf (box-plist old) :intrinsic-used)
                 (let ((*intrinsic-depth* 1))
                   (ensure-intrinsic new)
                   (not (and (= (box-min-content old) (box-min-content new))
                             (= (box-max-content old) (box-max-content new))))))
        (if (and (not (eq (box-kind parent) :block)) (null moved)
                 (relayout-candidate-p parent) (not (positioned-part-p parent)))
            ;; (a flex or grid item: its container is laid out again in
            ;; place, the other items keep their layouts)
            (setf container-item new
                  container-done (multiple-value-list (box-hit-extent parent)))
            (progn (restore-box-elements forgotten)
                   (return-from relayout-part :outer))))
      (setf (box-y new) (box-y old)
            (box-children parent) (substitute new old (box-children parent)))
      (when moved
        (apply-height-change new moved))
      (when (and container-item
                 ;; (the positioned boxes laid out with the container: it
                 ;; does not keep its place)
                 (not (let ((*positioned* '()))
                        (relayout-container container-item :keep-cache keep-item-cache))))
        (unless keep-item-cache
          (return-from relayout-part nil))
        ;; (the container does not keep its size: OLD back in it, laid out
        ;; as before with the layouts kept, and the part around instead;
        ;; with positioned boxes inside, that part is built anew)
        (setf (box-children parent) (substitute old new (box-children parent)))
        (let* ((positioned '())
               (same (let ((*positioned* '()))
                       (prog1 (relayout-container old :keep-cache t)
                         (setf positioned *positioned*)))))
          (unless (or same positioned)
            (return-from relayout-part nil)))
        (restore-box-elements forgotten)
        (return-from relayout-part :outer))
      (unless (intrinsic-change-harmless-p old new :container-done container-done)
        (return-from relayout-part nil))
      (when *focused-field*
        (reveal-focused-field *focused-field*))
      (replace-scrollers parent old new)
      ;; (no layer in OLD or NEW: the layers around stay; the extents of
      ;; the boxes around stay when NEW reaches as far as OLD did)
      (let ((layers (not (and (subtree-without-layers-p old)
                              (subtree-without-layers-p new)))))
        (cond ((and container-done
                    (progn
                      ;; (the container, laid out again, reaches as far as
                      ;; before: what is around it stays)
                      (dolist (key '(:hit-extent :hit-index :scroll-extent))
                        (remf (box-plist parent) key))
                      (equal container-done (multiple-value-list (box-hit-extent parent)))))
               (forget-computed-around parent :layers layers :extents nil :scrollers nil))
              ((or moved container-item (not (same-extent-p old new)))
               (forget-computed-around parent :layers layers :scrollers nil))
              (t
               (forget-computed-around parent :layers layers :extents nil
                                              :replaced (cons old new) :scrollers nil))))
      t)))

(defun same-extent-p (old new)
  (multiple-value-bind (a0 b0 c0 d0) (box-hit-extent old)
    (multiple-value-bind (a1 b1 c1 d1) (box-hit-extent new)
      (and (= a0 a1) (= b0 b1) (= c0 c1) (= d0 d1)))))

(defun subtree-scrollers (box)
  "The scroll containers in the subtree of BOX (NIL: none), in tree order."
  (let ((list '()))
    (when box
      (do-boxes (b box)
        (when (box-scrollable-p b) (push b list))))
    (nreverse list)))

(defun replace-scrollers (parent old new)
  "NEW took the place of OLD, a child of PARENT (either may be NIL: one
went or came): the scroll containers of the page that were found (in
the plist of the viewport, :scrollers) are those of OLD's subtree
replaced with those of NEW's."
  (let ((old-list (subtree-scrollers old))
        (new-list (subtree-scrollers new)))
    (when (or old-list new-list)
      (do ((b parent (box-parent b)))
          ((null b))
        (when (eq (box-kind b) :viewport)
          (let ((cached (getf (box-plist b) :scrollers)))
            (when cached
              (let ((gone (make-hash-table :test 'eq)))
                (dolist (s old-list) (setf (gethash s gone) t))
                (setf (getf (box-plist b) :scrollers)
                      (cons (car cached)
                            (append (remove-if (lambda (s) (gethash s gone)) (cdr cached))
                                    new-list)))))))))))

(defun forget-scrollers (box)
  "The scroll containers of the page of BOX may be others."
  (do ((b box (box-parent b)))
      ((null b))
    (when (eq (box-kind b) :viewport)
      (remf (box-plist b) :scrollers))))

(defun forget-computed-around (box &key (layers t) (extents t) replaced (scrollers layers))
  "What was computed once from the boxes around BOX and BOX's (its subtree
changed): the items they painted, their extents (unless EXTENTS is NIL),
the layers of their stacking contexts (unless LAYERS is NIL), the scroll
containers of the page (unless SCROLLERS is NIL: the caller keeps them
right).  REPLACED: (old . new), the child of BOX that NEW replaced (where
it is indexed)."
  (when scrollers (forget-scrollers box))
  (do ((b box (box-parent b)))
      ((null b))
    (remf (box-plist b) :paint-kept)
    (when extents
      (remf (box-plist b) :scroll-extent)
      (remf (box-plist b) :hit-extent)
      (remf (box-plist b) :hit-index))
    (when layers
      (remf (box-plist b) :layer-lists)
      (remf (box-plist b) :no-stacking-layers)
      (remf (box-plist b) :scroll-layer-ok)
      (remf (box-plist b) :no-layers)))
  (forget-scroll-reach box (and (not extents) replaced))
  (when (and replaced (not extents))
    ;; (the index of BOX's children has NEW in place of OLD)
    (let ((index (getf (box-plist box) :hit-index)))
      (when (and index (cdr index))
        (nsubstitute (cdr replaced) (car replaced) (svref (cdr index) 0))))))

(defvar *trace-partial-layout* nil
  "When true, why a partial layout was given up is printed.")

(defun give-up-parts (reason &optional node)
  "NIL (the page is laid out whole), after printing REASON when
*TRACE-PARTIAL-LAYOUT*."
  (when *trace-partial-layout*
    (format *error-output* "~&; partial layout given up: ~(~A~)~@[ at ~A~]~%" reason node))
  nil)

(defmacro with-part-layout-context ((viewport engine) &body body)
  "Run BODY with what laying out a part of the document laid out in
VIEWPORT (with ENGINE) needs."
  (let ((v (gensym "VIEWPORT")))
    `(let ((,v ,viewport))
       (destructuring-bind (width height left) (getf (box-plist ,v) :geometry)
         (let ((*viewport-width* width)
               (*viewport-height* height)
               (*viewport-left* left)
               (*positioned* '())
               (*engine* ,engine)
               (*anonymous-styles* (anonymous-style-cache))
               (*quote-depth* 0)
               (*quotes-used* nil)
               (*counters-used* nil)
               (*list-ordinals* (make-hash-table :test 'eq))
               (*floats-placed* nil)
               (*inline-templates* (make-hash-table :test 'eq))
               (*last-template* nil)
               (*quirks* nil)
               (*in-vertical-layout* nil)
               (*focused-field* nil)
               (*top-layer* (getf (box-plist ,v) :top-layer-elements)))
           ,@body)))))

(defun relayout-parts (viewport engine nodes)
  "The nodes NODES of the document laid out in VIEWPORT changed: lay out
again the blocks around them alone (see above).  True when that was
enough; else VIEWPORT may be partly changed, and the document is to be
laid out again (LAYOUT-DOCUMENT)."
  (let ((geometry (getf (box-plist viewport) :geometry)))
    (when (or (null nodes) (null geometry) (getf (box-plist viewport) :whole-layout-only))
      (return-from relayout-parts
        (give-up-parts (or (getf (box-plist viewport) :whole-layout-only)
                           (if nodes :no-geometry :no-nodes)))))
    (let ((root (first (box-children viewport))))
      (unless (and root (element-p (box-node root))
                   (equal (getf (box-plist viewport) :top-layer-elements)
                          (clairn/dom:top-layer (clairn/dom:node-document (box-node root)))))
        (return-from relayout-parts (give-up-parts :top-layer))))
    (let ((parts '()) (changed-children '())
          ;; (tables of the parts and of CHANGED-CHILDREN: many nodes may
          ;; have changed)
          (part-table (make-hash-table :test 'eq))
          (changed-table (make-hash-table :test 'eq))
          ;; (the nodes of the parts laid out: a part that had to be laid
          ;; out with the one around it may hold other parts)
          (done-nodes (make-hash-table :test 'eq)))
      ;; (the elements whose positioned children came or went first: the
      ;; nodes in those are then laid out with them)
      (dolist (node nodes)
        (when (and (element-p node) (element-box node)
                   (positioned-children-change-possible-p node))
          (push node changed-children)
          (setf (gethash node changed-table) t)))
      (dolist (node nodes)
        (unless (or (gethash node changed-table)
                    (not (clairn/dom:connected-p node))
                    (and changed-children (inside-new-positioned-p node changed-children)))
          (let ((part (relayout-part-of node)))
            (unless part (return-from relayout-parts (give-up-parts :no-part node)))
            (unless (gethash part part-table)
              (setf (gethash part part-table) t)
              (push part parts)))))
      ;; (a part inside another is done with it)
      (setf parts (remove-if (lambda (part)
                               (do ((b (box-parent part) (box-parent b)))
                                   ((null b) nil)
                                 (when (gethash b part-table) (return t))))
                             parts))
      (progn
        (with-part-layout-context (viewport engine)
          (dolist (element changed-children)
            (unless (positioned-children-change element)
              (return-from relayout-parts (give-up-parts :positioned-children element))))
          (dolist (part parts t)
            (loop (when (laid-out-with-part-p part done-nodes)
                    ;; (a part around it was laid out, for another part)
                    (return))
                  (let ((start (and *trace-partial-layout* (clairn/stages:now-ms)))
                        (done (relayout-part part)))
                    (when *trace-partial-layout*
                      (format *error-output* "~&; partial layout of ~A~@[ class=~A~]: ~(~A~) in ~D ms~%"
                              (box-node part)
                              (and (element-p (box-node part))
                                   (clairn/dom:get-attribute (box-node part) "class"))
                              (if (eq done :outer) :outer (and done t))
                              (round (- (clairn/stages:now-ms) start))))
                    (cond ((eq done :outer)
                           ;; (the part around it, if any)
                           (setf part (and (box-parent part)
                                           (relayout-part-of (box-node (box-parent part)))))
                           (unless part (return-from relayout-parts (give-up-parts :outer))))
                          (done (setf (gethash (box-node part) done-nodes) t)
                                (return))
                          (t (return-from relayout-parts
                               (give-up-parts :part (box-node part)))))))))))))

(defun laid-out-with-part-p (part done-nodes)
  "True when a box around PART is of a node in the table DONE-NODES: one of
the parts laid out (see RELAYOUT-PARTS)."
  (do ((b (box-parent part) (box-parent b)))
      ((null b) nil)
    (when (gethash (box-node b) done-nodes) (return t))))

(defun note-viewport-extent (viewport)
  "Set how far the page of VIEWPORT (laid out) can be scrolled."
  (let ((root (first (box-children viewport))))
    (when root
      (let ((bottom (+ (box-y root) (box-height root)
                       (margin-value (collapsed-bottom-margin root))))
            (right (+ (box-x root) (box-width root))))
        (multiple-value-bind (extent-right extent-bottom extent-left) (content-extent viewport)
          (setf bottom (max bottom extent-bottom)
                right (max right extent-right))
          (setf (box-scroll-height viewport) (max (box-height viewport) bottom))
          (if (and (box-style root) (scrolls-from-the-right-style-p (box-style root)))
              ;; the page of a vertical-rl root (or a horizontal rtl one)
              ;; grows to the left of the initial containing block: it is
              ;; scrolled from its right
              ;; edge (scrollX 0) to the left (negative), and what
              ;; overflows to the right cannot be scrolled to
              (let ((left (min 0d0 extent-left (box-x root))))
                (setf (getf (box-plist viewport) :scroll-left) left
                      (box-scroll-width viewport) (- (box-width viewport) left)))
              (progn
                (remf (box-plist viewport) :scroll-left)
                (setf (box-scroll-width viewport) (max (box-width viewport) right)))))))))

(defun viewport-min-scroll-x (viewport)
  "The scroll position across of the left edge of the page of VIEWPORT
(laid out): 0, or less when the page grows to the left (a vertical-rl
or rtl root).  The page scrolls across from it to it plus the scroll width less
the width of the view."
  (getf (box-plist viewport) :scroll-left 0d0))

(defun scroll-container-p (style)
  (not (member (sref style +overflow-x+) '(:visible :clip))))

(defun box-first-baseline (box)
  "The offset of the first baseline of BOX from the top of its border box,
or NIL when it has none."
  (case (box-kind box)
    ((:flex :inline-flex :grid :inline-grid :table :inline-table) (box-baseline box))
    ((:replaced :inline-replaced) nil)
    (t (cond ((box-lines box) (line-baseline (first (box-lines box))))
             (t (dolist (child (box-children box) nil)
                  (when (in-flow-block-p child)
                    (let ((inner (box-first-baseline child)))
                      (when inner (return (+ (box-y child) inner)))))))))))

(defun static-alignment-offset (box horizontal)
  "How far the static position of the absolutely positioned BOX, now laid
out, moves for the alignment of its flex or grid container."
  (let ((alignment (getf (box-plist box) :static-alignment)))
    (if (null alignment)
        0d0
        (destructuring-bind (h v width height) alignment
          (let ((mode (if horizontal h v))
                (space (if horizontal width height))
                (outer (if horizontal
                           (+ (box-width box) (box-margin-left box) (box-margin-right box))
                           (+ (box-height box) (box-margin-top box) (box-margin-bottom box)))))
            (if (null space)
                0d0
                (case mode
                  (:center (/ (- space outer) 2))
                  (:end (- space outer))
                  (t 0d0))))))))

(defun plain-text-p (string)
  "Whether STRING is words of ASCII letters and digits, a single space
between two of them: no break, no bidi, no fallback font, no autospace in
it, and its words are measured whole."
  (let ((n (length string)) (space t))
    (and (plusp n)
         (dotimes (i n (not space))
           (let ((code (char-code (char string i))))
             (cond ((= code 32) (when space (return nil)) (setf space t))
                   ((or (<= 48 code 57) (<= 65 code 90) (<= 97 code 122))
                    (setf space nil))
                   (t (return nil))))))))

(defun plain-text-box (box fctx)
  "The text box that is the only child of the block container BOX when
its text is plain (PLAIN-TEXT-P), no float is beside it and no line clamp
counts its lines; else NIL."
  (let ((children (box-children box))
        (state *line-clamp*))
    (when (and children (null (rest children))
               (or (null fctx) (and (null (fc-left fctx)) (null (fc-right fctx))))
               (or (null state) (not (and (realp (first state)) (plusp (first state))))))
      (let* ((text (first children))
             (node (box-node text)))
        (and (eq (box-kind text) :text) (null (box-pseudo text))
             node (text-p node)
             (plain-text-p (clairn/dom:text-data node))
             text)))))

(defun plain-text-width (font string)
  "The width of the plain STRING in FONT, summed as its line sums it.
(Remembered in *PLAIN-TEXT-WIDTHS*: STRING is not changed after.)"
  (let ((cache *plain-text-widths*))
    (unless (and cache (eq (car cache) font))
      (setf cache (cons font (make-hash-table :test 'equal))
            *plain-text-widths* cache))
    (let ((table (cdr cache)))
      (or (gethash string table)
          (progn
            (when (>= (hash-table-count table) +plain-text-widths-limit+)
              (clrhash table))
            (setf (gethash string table) (compute-plain-text-width font string)))))))

(defun compute-plain-text-width (font string)
  (let ((n (length string))
        (space (+ (clairn/platform:font-space-width font) 0d0 0d0))
        (width nil)
        (start 0))
    (declare (fixnum n start))
    (flet ((add (w) (setf width (if width (+ width w) w))))
      (loop for i fixnum from 0 to n
            do (when (or (= i n) (char= (char string i) #\Space))
                 (add (+ (clairn/platform:text-width font string start i) 0d0 0d0 0d0))
                 (when (< i n) (add space))
                 (setf start (1+ i)))))
    width))

(defun copy-text-template (tt box text)
  "Lay out the plain text of TEXT, the only child of BOX, as the line of
the template TT: the height of the content, or NIL when it does not fit."
  (let* ((font (tt-font tt))
         (data (clairn/dom:text-data (box-node text)))
         (string (if (typep data '(simple-array character (*)))
                     (copy-seq data)
                     (let ((s (make-string (length data)))) (replace s data))))
         (width (plain-text-width font string)))
    (when (<= width (tt-available tt))
      (let* ((model (tt-line tt))
             (mfrag (first (line-fragments model)))
             (frag (make-frag :kind :text :box text :x (frag-x mfrag) :y (frag-y mfrag)
                              :width width :height (frag-height mfrag)
                              :baseline (frag-baseline mfrag)
                              :start 0 :end (length string) :font (frag-font mfrag)))
             (line (make-line :x (line-x model) :y (line-y model) :width width
                              :height (line-height model) :baseline (line-baseline model)
                              :fragments (list frag))))
        (setf (getf (box-plist box) :open-inlines) nil)
        (setf (box-font text) font
              (box-fragments text) (list frag)
              (box-text text) string)
        (setf (getf (box-plist box) :bidi-level) nil)
        (setf (box-lines box) (list line)
              (box-baseline box) (line-baseline line))
        (setf (getf (box-plist box) :bottom-margin) nil)
        (tt-height tt)))))

(defun inline-content-state (box)
  "What the layout of the inline content of BOX gave it, to compare."
  (let ((text (first (box-children box))))
    (list (mapcar (lambda (line)
                    (list (line-x line) (line-y line) (line-width line) (line-height line)
                          (line-baseline line)
                          (mapcar (lambda (f)
                                    (list (frag-kind f) (frag-box f) (frag-x f) (frag-y f)
                                          (frag-width f) (frag-height f) (frag-baseline f)
                                          (frag-start f) (frag-end f) (frag-text f)
                                          (frag-font f) (frag-first-p f) (frag-last-p f)
                                          (frag-trim f) (frag-level f)))
                                  (line-fragments line))))
                  (box-lines box))
          (box-baseline box)
          (getf (box-plist box) :open-inlines) (getf (box-plist box) :bidi-level)
          (box-font text) (box-text text) (length (box-fragments text))
          (eq (first (box-fragments text)) (first (line-fragments (first (box-lines box)))))
          (box-plist text))))

(defun shift-cell-contents (box dy)
  "Move everything inside the cell BOX down by DY."
  (unless (zerop dy)
    (dolist (line (box-lines box))
      (incf (line-y line) dy)
      (incf (line-baseline line) dy)
      (dolist (f (line-fragments line))
        (incf (frag-y f) dy)
        (incf (frag-baseline f) dy)))
    (labels ((walk (b)
               (dolist (c (box-children b))
                 (case (box-kind c)
                   ((:text :br))
                   (:inline (walk c))
                   (t
                    (incf (box-y c) dy)
                    (when (getf (box-plist c) :static-y)
                      (incf (getf (box-plist c) :static-y) dy)))))))
      (walk box))
    (when (box-baseline box)
      (incf (box-baseline box) dy))))
