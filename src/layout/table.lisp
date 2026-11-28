;;;; Table layout.  Not written yet: a table is laid out as a block.

(in-package :clairn.layout)

(defun layout-as-block (box cb-width cb-height fctx bfc-x bfc-y shrink &optional border-width)
  (declare (ignorable fctx bfc-x bfc-y))
  (cond (border-width
         (resolve-edges box cb-width)
         (setf (box-width box) border-width)
         (finish-independent-block box (box-content-width box) cb-height))
        (shrink
         (let ((kind (box-kind box)))
           (setf (box-kind box) :block)
           (unwind-protect (layout-independent box cb-width cb-height)
             (setf (box-kind box) kind))))
        (t
         (let ((kind (box-kind box)))
           (setf (box-kind box) :block)
           (unwind-protect (layout-block box cb-width cb-height nil 0d0 0d0)
             (setf (box-kind box) kind)))))
  0d0)

(defun layout-table-box (box cb-width cb-height fctx bfc-x bfc-y)
  "Lay out the table BOX (kind :table or :inline-table).  Same contract as
LAYOUT-BLOCK: sets the size, margins and x of BOX (x relative to the
containing block's content box); returns the clearance."
  (layout-as-block box cb-width cb-height fctx bfc-x bfc-y nil))

(defun table-intrinsic-widths (box)
  "Min-content and max-content widths of the content box of the table BOX."
  (values (block-children-intrinsic box :min) (block-children-intrinsic box :max)))
