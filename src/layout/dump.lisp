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

(defun mark-viewport-overflow (root)
  "The overflow of the root element's box ROOT, or of body when the
root's is visible, applies to the viewport: mark those boxes as not
clipping."
  (flet ((visible (box)
           (and (eq (sref (box-style box) +overflow-x+) :visible)
                (eq (sref (box-style box) +overflow-y+) :visible))))
    (setf (getf (box-plist root) :no-clip) t)
    (when (visible root)
      (let ((body (find-if (lambda (b)
                             (let ((node (box-node b)))
                               (and (element-p node) (null (box-pseudo b))
                                    (string= (element-local-name node) "body"))))
                           (box-children root))))
        (when body (setf (getf (box-plist body) :no-clip) t))))))

(defun content-extent (viewport)
  "The right and bottom edges of everything that can be scrolled to: the
boxes and lines that are not inside a clipping box.  Fixed boxes do not count."
  (let ((right 0d0) (bottom 0d0))
    (labels ((note (x y w h)
               (when (and (plusp w) (plusp h))
                 (setf right (max right (+ x w)) bottom (max bottom (+ y h)))))
             (walk (box ox oy)
               ;; OX, OY: the origin of BOX's coordinates
               (let* ((inline (eq (box-kind box) :inline))
                      (bx (if inline ox (+ ox (box-x box))))
                      (by (if inline oy (+ oy (box-y box))))
                      (style (box-style box)))
                 (unless (or (member (box-kind box) '(:text :br))
                             (and style (box-node box)
                                  (eq (sref style +position+) :fixed)))
                   (unless inline
                     (note bx by (box-width box) (box-height box)))
                   (unless (box-clips-p box)
                     (dolist (line (box-lines box))
                       (note (+ bx (line-x line)) (+ by (line-y line))
                             (line-width line) (line-height line)))
                     (dolist (child (box-children box))
                       (walk child bx by)))))))
      (dolist (child (box-children viewport))
        (walk child 0d0 0d0)))
    (values right bottom)))

(defun box-clips-p (box)
  (let ((style (box-style box)))
    (and style (not (eq (box-kind box) :viewport))
         (not (getf (box-plist box) :no-clip))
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
