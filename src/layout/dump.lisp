;;;; Reading the result of layout: rectangles of elements, hit testing.

(in-package :clairn.layout)

(defun element-rect (element)
  "x, y, width, height of ELEMENT's border box in page coordinates (as
getBoundingClientRect at scroll position 0); zeros when it has no box."
  (let ((box (element-box element)))
    (if box
        (box-absolute-rect box)
        (values 0d0 0d0 0d0 0d0))))

(defun dump-boxes (root &optional (out *standard-output*) (depth 0))
  "Print the box tree under ROOT with the page coordinates of each box."
  (multiple-value-bind (x y w h) (box-absolute-rect root)
    (format out "~&~V@T~(~A~)~@[ <~A>~]~@[ ~S~] ~,2F,~,2F ~,2Fx~,2F~%"
            (* 2 depth) (box-kind root)
            (let ((node (box-node root)))
              (and (element-p node) (element-local-name node)))
            (and (eq (box-kind root) :text)
                 (let ((text (box-text root)))
                   (if (> (length text) 30) (subseq text 0 30) text)))
            x y w h))
  (dolist (child (box-children root))
    (dump-boxes child out (1+ depth))))
