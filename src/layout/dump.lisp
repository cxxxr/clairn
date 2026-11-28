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

;;; ---- hit testing

(defun box-clips-p (box)
  (let ((style (box-style box)))
    (and style (not (eq (box-kind box) :viewport))
         (or (not (eq (sref style +overflow-x+) :visible))
             (not (eq (sref style +overflow-y+) :visible))))))

(defun box-positioned-p (box)
  (let ((style (box-style box)))
    (and style (box-node box)
         (not (member (box-kind box) '(:text :marker :br :viewport)))
         (not (eq (sref style +position+) :static)))))

(defun hit-test (viewport x y)
  "The DOM node drawn topmost at the page coordinates X, Y, or NIL."
  (let ((x (coerce x 'double-float)) (y (coerce y 'double-float)))
    (labels ((inside (bx by w h)
               (and (>= x bx) (< x (+ bx w)) (>= y by) (< y (+ by h))))
             (hittable (box)
               (let ((style (box-style box)))
                 (and style
                      (eq (sref style +visibility+) :visible)
                      (not (eq (sref style +pointer-events+) :none)))))
             (hit-children (box cx cy)
               ;; CX, CY: the origin of the coordinates of BOX's children
               (or
                ;; positioned boxes are painted on top
                (dolist (child (reverse (box-children box)) nil)
                  (when (box-positioned-p child)
                    (let ((found (hit-box child cx cy)))
                      (when found (return found)))))
                ;; then the inline content
                (dolist (line (reverse (box-lines box)) nil)
                  (let ((found
                          (or (dolist (frag (reverse (line-fragments line)) nil)
                                (let ((fbox (frag-box frag)))
                                  (case (frag-kind frag)
                                    (:atomic
                                     (unless (box-positioned-p fbox)
                                       (let ((found (hit-box fbox cx cy)))
                                         (when found (return found)))))
                                    (:text
                                     (when (and (inside (+ cx (frag-x frag)) (+ cy (frag-y frag))
                                                        (frag-width frag) (frag-height frag))
                                                (hittable fbox))
                                       (return (or (box-node fbox)
                                                   (let ((p (box-parent fbox)))
                                                     (and p (box-node p))))))))))
                              (dolist (frag (reverse (line-fragments line)) nil)
                                (when (and (eq (frag-kind frag) :inline)
                                           (inside (+ cx (frag-x frag)) (+ cy (frag-y frag))
                                                   (frag-width frag) (frag-height frag))
                                           (hittable (frag-box frag))
                                           (box-node (frag-box frag)))
                                  (return (box-node (frag-box frag))))))))
                    (when found (return found))))
                ;; then the other boxes, last first
                (dolist (child (reverse (box-children box)) nil)
                  (cond ((box-positioned-p child))
                        ((member (box-kind child) '(:text :br :marker)))
                        ((eq (box-kind child) :inline)
                         (let ((found (hit-children child cx cy)))
                           (when found (return found))))
                        ((and (inline-level-p child) (not (eq (box-kind child) :ruby-text))))
                        (t (let ((found (hit-box child cx cy)))
                             (when found (return found))))))))
             (hit-box (box ox oy)
               (let* ((bx (+ ox (box-x box))) (by (+ oy (box-y box)))
                      (in (inside bx by (box-width box) (box-height box))))
                 (unless (and (box-clips-p box) (not in))
                   (or (hit-children box bx by)
                       (and in (hittable box) (box-node box)))))))
      (hit-box viewport 0d0 0d0))))
