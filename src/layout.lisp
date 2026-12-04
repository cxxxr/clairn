;;;; Layout: the box tree built from the DOM and the computed styles, and
;;;; the formatting contexts (block, inline, flex, grid, table, the vertical
;;;; writing modes) that place the boxes; the stacking of the boxes and the
;;;; queries on the laid out tree (hit testing, the rectangles of elements).
;;;;
;;;; The entry of src/layout/, which re-exports the names the other parts
;;;; use.  The nickname clairn.layout is the name the callers have used.

(defpackage :clairn/layout
  (:nicknames :clairn.layout)
  (:use)
  (:import-from :clairn/layout/box #:*box-styles-generation* #:*layer-piece* #:*minimum-font-size*
                #:*viewport-height* #:*viewport-width* #:box #:box-absolute-position
                #:box-absolute-rect #:box-baseline #:box-border-bottom #:box-border-left
                #:box-border-right #:box-border-top #:box-children #:box-container
                #:box-content-height #:box-content-width #:box-content-x #:box-content-y
                #:box-floats #:box-font #:box-fragments #:box-height #:box-image #:box-kind
                #:box-lines #:box-margin-bottom #:box-margin-left #:box-margin-right
                #:box-margin-top #:box-node #:box-p #:box-padding-bottom #:box-padding-left
                #:box-padding-right #:box-padding-top #:box-parent #:box-plist #:box-positioned
                #:box-pseudo #:box-scroll-height #:box-scroll-offset #:box-scroll-width #:box-style
                #:box-text #:box-width #:box-x #:box-y #:containing-block-chain #:do-boxes
                #:fixed-containing-block-p #:frag #:frag-baseline #:frag-box #:frag-end
                #:frag-first-p #:frag-font #:frag-height #:frag-kind #:frag-last-p #:frag-level
                #:frag-start #:frag-text #:frag-trim #:frag-width #:frag-x #:frag-y
                #:inline-level-p #:line #:line-baseline #:line-fragments #:line-height #:line-width
                #:line-x #:line-y #:style-font)
  (:import-from :clairn/layout/transform #:box-backface-hidden-p #:box-page-homography
                #:box-paint-homography #:box-paint-transform #:box-transform-matrix #:h3-apply
                #:h3-inverse #:h3-mul)
  (:import-from :clairn/layout/content-visibility #:*cv-selection-test* #:call-with-cv-forced-layout
                #:judge-content-visibility #:settle-content-visibility #:skipped-cv-ancestors
                #:take-cv-events)
  (:import-from :clairn/layout/dump #:*char-under-point* #:*frame-hit-test* #:*svg-element-rect*
                #:box-clip-rect #:box-min-scroll-x #:box-positioned-p #:box-scroll-extent
                #:box-scroll-limits #:box-scrollable-p #:control-caret-rect
                #:control-row-edge-index #:control-selection-rects #:control-text-index
                #:control-vertical-index #:dump-boxes #:editable-caret-rect
                #:editable-row-edge-place #:editable-vertical-place #:element-layout-rect
                #:element-rect #:element-rects #:element-scroll-margins #:element-scroll-paddings
                #:hit-test #:inside-fixed-p #:scroll-box-by #:scroll-container-at #:text-node-rects
                #:text-position-at #:text-selection-rects #:viewport-fixed-p #:viewport-overflow-x)
  (:import-from :clairn/layout/tree #:*image-source* #:build-box-tree #:control-checked-p
                #:control-input-type #:control-value-string #:cv-auto-elements #:listbox-rows
                #:option-chosen-p)
  (:import-from :clairn/layout/block #:apply-sticky-positions #:box-transform-property-values
                #:containing-block-of-positioned #:layout-document #:relayout-parts #:restyle-boxes
                #:viewport-min-scroll-x)
  (:import-from :clairn/layout/stacking #:box-clips-p #:box-hit-extent #:box-paint-children
                #:flex-or-grid-item-p #:fragment-layer #:layer-3d-chain #:layer-box
                #:layer-placement #:layered-box-p #:piece-of-box-p #:point-in-polygon-p
                #:stacking-context-p #:stacking-layers)
  (:import-from :clairn/layout/sizing #:box-gutter)
  ;; the formatting contexts that no file above imports from: each sets the
  ;; variables through which block.lisp and intrinsic.lisp call it
  ;; (docs/packages.md), so they are loaded with the entry
  (:import-from :clairn/layout/flex)
  (:import-from :clairn/layout/grid)
  (:import-from :clairn/layout/inline)
  (:import-from :clairn/layout/table)
  (:import-from :clairn/layout/vertical)
  (:export #:*box-styles-generation* #:*char-under-point* #:*cv-selection-test* #:*frame-hit-test*
           #:*image-source* #:*layer-piece* #:*minimum-font-size* #:*svg-element-rect*
           #:*viewport-height* #:*viewport-width* #:apply-sticky-positions #:box
           #:box-absolute-position #:box-absolute-rect #:box-backface-hidden-p #:box-baseline
           #:box-border-bottom #:box-border-left #:box-border-right #:box-border-top #:box-children
           #:box-clip-rect #:box-clips-p #:box-container #:box-content-height #:box-content-width
           #:box-content-x #:box-content-y #:box-floats #:box-font #:box-fragments #:box-gutter
           #:box-height #:box-hit-extent #:box-image #:box-kind #:box-lines #:box-margin-bottom
           #:box-margin-left #:box-margin-right #:box-margin-top #:box-min-scroll-x #:box-node
           #:box-p #:box-padding-bottom #:box-padding-left #:box-padding-right #:box-padding-top
           #:box-page-homography #:box-paint-children #:box-paint-homography #:box-paint-transform
           #:box-parent #:box-plist #:box-positioned #:box-positioned-p #:box-pseudo
           #:box-scroll-extent #:box-scroll-height #:box-scroll-limits #:box-scroll-offset
           #:box-scroll-width #:box-scrollable-p #:box-style #:box-text #:box-transform-matrix
           #:box-transform-property-values #:box-width #:box-x #:box-y #:build-box-tree
           #:call-with-cv-forced-layout #:containing-block-chain #:containing-block-of-positioned
           #:control-caret-rect #:control-checked-p #:control-input-type #:control-row-edge-index
           #:control-selection-rects #:control-text-index #:control-value-string
           #:control-vertical-index #:cv-auto-elements #:do-boxes #:dump-boxes
           #:editable-caret-rect #:editable-row-edge-place #:editable-vertical-place
           #:element-layout-rect #:element-rect #:element-rects #:element-scroll-margins
           #:element-scroll-paddings #:fixed-containing-block-p #:flex-or-grid-item-p #:frag
           #:frag-baseline #:frag-box #:frag-end #:frag-first-p #:frag-font #:frag-height
           #:frag-kind #:frag-last-p #:frag-level #:frag-start #:frag-text #:frag-trim #:frag-width
           #:frag-x #:frag-y #:fragment-layer #:h3-apply #:h3-inverse #:h3-mul #:hit-test
           #:inline-level-p #:inside-fixed-p #:judge-content-visibility #:layer-3d-chain
           #:layer-box #:layer-placement #:layered-box-p #:layout-document #:line #:line-baseline
           #:line-fragments #:line-height #:line-width #:line-x #:line-y #:listbox-rows
           #:option-chosen-p #:piece-of-box-p #:point-in-polygon-p #:relayout-parts #:restyle-boxes
           #:scroll-box-by #:scroll-container-at #:settle-content-visibility #:skipped-cv-ancestors
           #:stacking-context-p #:stacking-layers #:style-font #:take-cv-events #:text-node-rects
           #:text-position-at #:text-selection-rects #:viewport-fixed-p #:viewport-min-scroll-x
           #:viewport-overflow-x))
