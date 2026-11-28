;;;; Placeholders for the layout modes that are not written yet: tables,
;;;; flex and grid containers are laid out as blocks.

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
  (layout-as-block box cb-width cb-height fctx bfc-x bfc-y nil))

(defun layout-flex-box (box cb-width cb-height fctx bfc-x bfc-y &optional shrink border-width)
  (layout-as-block box cb-width cb-height fctx bfc-x bfc-y shrink border-width))

(defun layout-grid-box (box cb-width cb-height fctx bfc-x bfc-y &optional shrink border-width)
  (layout-as-block box cb-width cb-height fctx bfc-x bfc-y shrink border-width))

(defun table-intrinsic-widths (box)
  (values (block-children-intrinsic box :min) (block-children-intrinsic box :max)))

(defun flex-intrinsic-widths (box)
  (values (block-children-intrinsic box :min) (block-children-intrinsic box :max)))

(defun grid-intrinsic-widths (box)
  (values (block-children-intrinsic box :min) (block-children-intrinsic box :max)))
