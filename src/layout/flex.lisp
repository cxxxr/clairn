;;;; Flexbox layout.  Not written yet: a flex container is laid out as a block.

(in-package :clairn.layout)

(defun layout-flex-box (box cb-width cb-height fctx bfc-x bfc-y &optional shrink border-width)
  "Lay out the flex container BOX (kind :flex or :inline-flex).  Like
LAYOUT-BLOCK it sets the size, margins and x of BOX and returns the
clearance.  SHRINK: the width is shrink-to-fit when auto (a float, an
inline-flex, an absolutely positioned box).  BORDER-WIDTH: the width of
the border box is given (the box is stretched by its container)."
  (layout-as-block box cb-width cb-height fctx bfc-x bfc-y shrink border-width))

(defun flex-intrinsic-widths (box)
  "Min-content and max-content widths of the content box of the flex container BOX."
  (values (block-children-intrinsic box :min) (block-children-intrinsic box :max)))
