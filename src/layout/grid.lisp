;;;; Grid layout.  Not written yet: a grid container is laid out as a block.

(in-package :clairn.layout)

(defun layout-grid-box (box cb-width cb-height fctx bfc-x bfc-y &optional shrink border-width)
  "Lay out the grid container BOX (kind :grid or :inline-grid); the
arguments are those of LAYOUT-FLEX-BOX."
  (layout-as-block box cb-width cb-height fctx bfc-x bfc-y shrink border-width))

(defun grid-intrinsic-widths (box)
  "Min-content and max-content widths of the content box of the grid container BOX."
  (values (block-children-intrinsic box :min) (block-children-intrinsic box :max)))
