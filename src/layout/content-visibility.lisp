;;;; content-visibility: auto (CSS Containment 2): which elements are
;;;; relevant to the user, and their layout when a script asks for it.
;;;;
;;;; An element with content-visibility: auto is laid out with its contents
;;;; only while it is relevant to the user: near the viewport (and near the
;;;; scrollport of each scroll container around it), focused or around the
;;;; focus, around the selection, or in the top layer.  Otherwise its
;;;; contents are skipped (CV-SKIP-CONTENTS-P): not laid out, painted or
;;;; hit, and its size is that of contain-intrinsic-size (with auto, the
;;;; size it had when it was last laid out with them).
;;;;
;;;; As Chrome, "near" is within 150% of the size of the viewport around
;;;; it, an element not judged yet is skipped, and after each layout (and
;;;; each scroll) the elements are judged against it; those that became
;;;; relevant are laid out again (only their parts: RELAYOUT-PARTS), and so
;;;; on until nothing changes.  One that is no longer relevant after it was
;;;; laid out with its contents is still laid out with them (:cv-kept):
;;;; Chrome keeps its layout.

(defpackage :clairn/layout/content-visibility
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:box #:box-border-bottom #:box-border-left #:box-border-right
                #:box-border-top #:box-children #:box-container #:box-content-height
                #:box-content-width #:box-height #:box-node #:box-parent #:box-plist
                #:box-scroll-offset #:box-style #:box-width #:box-x #:box-y #:containing-block-mode
                #:position-mode #:sref)
  (:import-from :clairn/layout/tree #:*cv-forced* #:build-element #:cv-auto-elements #:make-box)
  (:import-from :clairn/layout/stacking #:box-clips-p)
  (:import-from :clairn/layout/dump #:inside-fixed-p)
  (:import-from :clairn/layout/block #:*positioned* #:*settle-content-visibility*
                #:apply-relative-positions #:forget-box-elements #:layout-block-level
                #:layout-document-whole #:layout-positioned #:make-float-context #:relayout-parts
                #:repeat #:restore-box-elements #:with-part-layout-context)
  (:import-from :clairn/layout/flex #:layout-item)
  (:import-from :clairn/css #:+contain-intrinsic-height+ #:+contain-intrinsic-width+
                #:+content-visibility+ #:+state-focus+ #:+state-focus-within+)
  (:import-from :clairn/dom #:connected-p #:element-box #:element-p #:element-state #:element-style
                #:node-document #:node-parent #:node-plist #:shadow-root-host #:top-layer)
  (:export #:*cv-selection-test* #:call-with-cv-forced-layout #:judge-content-visibility
           #:settle-content-visibility #:skipped-cv-ancestors #:take-cv-events))
(in-package :clairn/layout/content-visibility)

(defvar *cv-selection-test* nil
  "A function of a document: NIL, or a function of an element that is true
when the selection of the document is in it (the browser knows it).")

(defparameter *cv-margin* 1.5d0
  "How far around the viewport (and a scrollport) an element is relevant,
in sizes of the viewport (Chrome: 150%).")

(defun cv-auto-style-p (style)
  (and style (eq (sref style +content-visibility+) :auto)))

(defun box-near-view-p (box viewport-width viewport-height scroll-x scroll-y)
  "True when the border box of BOX, laid out, is within the margin around
the scrollports of the scroll containers around it and around the
viewport scrolled by SCROLL-X, SCROLL-Y (overlapping, not touching)."
  (let* ((mx (* *cv-margin* viewport-width))
         (my (* *cv-margin* viewport-height))
         (x0 (box-x box)) (y0 (box-y box))
         (x1 (+ x0 (box-width box))) (y1 (+ y0 (box-height box)))
         (mode (position-mode box))
         (fixed (inside-fixed-p box)))
    (do ((c (box-container box) (box-container c)))
        ((null c))
      (setf mode (containing-block-mode mode c))
      (when (eq mode :normal)
        (multiple-value-bind (sx sy) (box-scroll-offset c)
          (decf x0 sx) (decf x1 sx) (decf y0 sy) (decf y1 sy))
        (when (and (box-parent c) (box-clips-p c))
          ;; (its padding box, with the margin around)
          (let ((cx0 (- (box-border-left c) mx))
                (cy0 (- (box-border-top c) my))
                (cx1 (+ (- (box-width c) (box-border-right c)) mx))
                (cy1 (+ (- (box-height c) (box-border-bottom c)) my)))
            (unless (and (< x0 cx1) (> x1 cx0) (< y0 cy1) (> y1 cy0))
              (return-from box-near-view-p nil))
            (setf x0 (max x0 cx0) y0 (max y0 cy0) x1 (min x1 cx1) y1 (min y1 cy1)))))
      (incf x0 (box-x c)) (incf x1 (box-x c))
      (incf y0 (box-y c)) (incf y1 (box-y c))
      (when (eq mode :normal) (setf mode (position-mode c))))
    (let ((vx (if fixed 0d0 scroll-x)) (vy (if fixed 0d0 scroll-y)))
      (and (< x0 (+ vx viewport-width mx)) (> x1 (- vx mx))
           (< y0 (+ vy viewport-height my)) (> y1 (- vy my))))))

(defun cv-relevant-p (element box top-layer selected view)
  "True when ELEMENT (with content-visibility: auto, its box BOX) is
relevant to the user.  VIEW: (width height scroll-x scroll-y)."
  (or (logtest (clairn/dom:element-state element) +state-focus-within+)
      (logtest (clairn/dom:element-state element) +state-focus+)
      (some (lambda (e) (cv-inclusive-ancestor-p element e)) top-layer)
      (and selected (funcall selected element))
      (destructuring-bind (width height sx sy) view
        (box-near-view-p box width height sx sy))))

(defun cv-inclusive-ancestor-p (ancestor node)
  "True when ANCESTOR is NODE or one of its ancestors in the flat tree."
  (do ((n node (or (clairn/dom:shadow-root-host n) (node-parent n))))
      ((null n) nil)
    (when (eq n ancestor) (return t))))

(defun remember-cv-size (element box)
  "ELEMENT is laid out in BOX: unless its contents are skipped, its size is
remembered for contain-intrinsic-size: auto.  True when that is auto."
  (let ((style (box-style box)))
    (when (or (consp (sref style +contain-intrinsic-width+))
              (consp (sref style +contain-intrinsic-height+)))
      (unless (getf (box-plist box) :cv-skipped)
        (let ((size (cons (max 0d0 (box-content-width box))
                          (max 0d0 (box-content-height box))))
              (plist (clairn/dom:node-plist element)))
          (unless (equal size (getf plist :cv-remembered))
            (setf (getf (clairn/dom:node-plist element) :cv-remembered) size))))
      t)))

(defun judge-content-visibility (viewport scroll-x scroll-y)
  "Judge which elements with content-visibility: auto in the document laid
out in VIEWPORT are relevant (the page scrolled to SCROLL-X, SCROLL-Y).
Two values: the elements whose boxes are to be built again (their
contents now shown or skipped), and the changes of state, each (element
. skipped), for contentvisibilityautostatechange (also kept on the
document: TAKE-CV-EVENTS)."
  (let* ((root (first (box-children viewport)))
         (document (and root (box-node root) (clairn/dom:node-document (box-node root))))
         (table (and document (cv-auto-elements document))))
    (when (or (null table) (zerop (hash-table-count table)))
      (return-from judge-content-visibility (values '() '())))
    (let* ((size (or (getf (box-plist viewport) :layout-size)
                     (cons (box-width viewport) (box-height viewport))))
           (view (list (car size) (cdr size) scroll-x scroll-y))
           (top-layer (clairn/dom:top-layer document))
           (selected (and *cv-selection-test* (funcall *cv-selection-test* document)))
           (rebuild '()) (events '()) (shown '()) (gone '()))
      (maphash
       (lambda (element v)
         (declare (ignore v))
         (let ((box (element-box element)))
           (cond
             ((not (clairn/dom:connected-p element))
              (push element gone)
              (remf (clairn/dom:node-plist element) :cv-state)
              (remf (clairn/dom:node-plist element) :cv-kept))
             ;; (inside an element whose contents are skipped, or not
             ;; rendered: judged when it is laid out)
             ((null box))
             ((not (cv-auto-style-p (box-style box)))
              (if (remember-cv-size element box)
                  ;; (contain-intrinsic-size: auto without
                  ;; content-visibility: auto: only its size remembered)
                  (remf (clairn/dom:node-plist element) :cv-state)
                  (push element gone))
              (remf (clairn/dom:node-plist element) :cv-state)
              (remf (clairn/dom:node-plist element) :cv-kept))
             (t
              (let* ((skipped (getf (box-plist box) :cv-skipped))
                     (relevant (cv-relevant-p element box top-layer selected view))
                     (old (getf (clairn/dom:node-plist element) :cv-state))
                     (new (if relevant :relevant :skipped)))
                (unless skipped (remember-cv-size element box))
                (unless (eq old new)
                  (setf (getf (clairn/dom:node-plist element) :cv-state) new)
                  ;; (as Chrome: skipped first, when it is seen; all those
                  ;; that became skipped before those that became relevant)
                  (when (or (null old) (eq new :skipped))
                    (push (cons element t) events))
                  (when relevant
                    (push (cons element nil) shown)))
                ;; (as Chrome, an element laid out with its contents that
                ;; is no longer relevant keeps its size: Chrome keeps its
                ;; layout, even when its contents change, until it is
                ;; relevant again.  Here it is laid out with its contents)
                (if relevant
                    (remf (clairn/dom:node-plist element) :cv-kept)
                    (unless skipped
                      (setf (getf (clairn/dom:node-plist element) :cv-kept) t)))
                (when (and relevant skipped)
                  (push element rebuild)))))))
       table)
      (dolist (element gone) (remhash element table))
      (setf events (nconc (nreverse events) (nreverse shown)))
      ;; (kept on the document until the browser fires them: TAKE-CV-EVENTS)
      (when events
        (setf (getf (clairn/dom:node-plist document) :cv-events)
              (append (getf (clairn/dom:node-plist document) :cv-events) events)))
      (values rebuild events))))

(defun settle-content-visibility (viewport engine &key (scroll-x 0d0) (scroll-y 0d0)
                                                       (passes 10))
  "Judge the elements with content-visibility: auto of the document laid
out in VIEWPORT and lay out again those whose contents are now shown or
skipped, until nothing changes (PASSES at most).  Two values: the viewport
(another one when the document was laid out whole) and the changes of
state (JUDGE-CONTENT-VISIBILITY)."
  (let ((events '()))
    (loop repeat passes
          do (multiple-value-bind (rebuild changes)
                 (judge-content-visibility viewport scroll-x scroll-y)
               (setf events (append events changes))
               (when (null rebuild) (return))
               (unless (relayout-parts viewport engine rebuild)
                 (let ((root (first (box-children viewport)))
                       (size (getf (box-plist viewport) :layout-size)))
                   (setf viewport
                         (layout-document-whole (clairn/dom:node-document (box-node root))
                                                engine :width (car size)
                                                       :height (cdr size)))))))
    (values viewport events)))
(setf *settle-content-visibility* #'settle-content-visibility)

(defun take-cv-events (document)
  "The changes of state of the elements with content-visibility: auto of
DOCUMENT since the last call, each (element . skipped), in order."
  (let ((events (getf (clairn/dom:node-plist document) :cv-events)))
    (when events (remf (clairn/dom:node-plist document) :cv-events))
    events))

;;; ---- the layout of skipped contents, for a script that asks for it

(defun skipped-cv-ancestors (element)
  "The ancestors of ELEMENT (ELEMENT too) with content-visibility: auto
whose contents are skipped, outermost first, when ELEMENT has no box for
that; else NIL.  The first one has a box."
  (unless (element-box element)
    (let ((chain '()))
      (do ((n element (node-parent n)))
          ((not (element-p n)) nil)
        (let ((box (element-box n)))
          (cond ((null box)
                 (when (cv-auto-style-p (element-style n)) (push n chain)))
                ((and (getf (box-plist box) :cv-skipped) (cv-auto-style-p (box-style box)))
                 (push n chain)
                 (return chain))
                (t (return nil))))))))

(defun call-with-cv-forced-layout (element viewport engine function)
  "Call FUNCTION (of no arguments) with ELEMENT laid out even when it is
inside an element with content-visibility: auto whose contents are
skipped (as Chrome, for getBoundingClientRect and the like): the boxes of
that element are built and laid out with its contents in its place (it
stays size-contained, so nothing around it moves), and forgotten after."
  (let* ((chain (and viewport engine (skipped-cv-ancestors element)))
         (outer (first chain))
         (old (and outer (element-box outer)))
         (parent (and old (box-parent old)))
         (args (and old (or (getf (box-plist old) :flow-args) (getf (box-plist old) :item-args)))))
    (unless (and outer (getf (box-plist viewport) :geometry))
      (return-from call-with-cv-forced-layout (funcall function)))
    (unless (and args parent)
      ;; (an inline-level box, a float: the whole document laid out again)
      (return-from call-with-cv-forced-layout
        (call-with-cv-forced-whole-layout chain viewport engine function)))
    (let ((forgotten (forget-box-elements old))
          (new nil))
      (unwind-protect
           (progn
             (with-part-layout-context (viewport engine)
               (let ((temporary (make-box :block nil (box-style parent)))
                     (*cv-forced* chain))
                 (build-element temporary outer)
                 (setf new (first (box-children temporary)))
                 (when new
                   (setf (box-parent new) parent)
                   (if (getf (box-plist old) :flow-args)
                       (destructuring-bind (cb-width cb-height x) args
                         (declare (ignore x))
                         (layout-block-level new cb-width cb-height (make-float-context) 0d0 0d0))
                       (destructuring-bind (width height cb-width cb-height) args
                         (layout-item new width height cb-width cb-height)))
                   (loop while *positioned*
                         do (let ((batch (reverse *positioned*)))
                              (setf *positioned* '())
                              (dolist (box batch) (layout-positioned box))))
                   (apply-relative-positions new)
                   (setf (box-x new) (box-x old) (box-y new) (box-y old)))))
             (funcall function))
        (when new (forget-box-elements new))
        (restore-box-elements forgotten)))))

(defun call-with-cv-forced-whole-layout (chain viewport engine function)
  "CALL-WITH-CV-FORCED-LAYOUT by laying out the whole document again, with
the contents of the elements of CHAIN."
  (let ((root (first (box-children viewport)))
        (size (getf (box-plist viewport) :layout-size))
        (forgotten (forget-box-elements viewport))
        (new nil))
    (unwind-protect
         (progn
           (let ((*cv-forced* chain))
             (setf new (layout-document-whole (clairn/dom:node-document (box-node root)) engine
                                              :width (car size) :height (cdr size))))
           (funcall function))
      (when new (forget-box-elements new))
      (restore-box-elements forgotten))))
