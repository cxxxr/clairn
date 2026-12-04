;;;; Ranges (AbstractRange, StaticRange, Range) and the Selection, after the
;;;; DOM Standard.  A boundary point is a node and an offset: for character
;;;; data in UTF-16 code units, else an index among the children.  Live
;;;; ranges follow the mutations of the tree (RANGES-NODE-INSERTED and the
;;;; like, called from the mutation hook in node.lisp).

(defpackage :clairn/script/range
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host #:host-caret-position #:host-element-rect
                #:host-element-rects #:host-flush-layout #:host-text-rects #:live-ranges #:wdata
                #:window #:window-data #:window-document #:window-focus)
  (:import-from :clairn/script/binding #:arg #:attr-ref #:definterface #:dom-throw #:instance-for
                #:js-list #:js-type-error #:node-window #:unwrap #:unwrap-node #:wclass
                #:with-window)
  (:import-from :clairn/script/events #:fire-event #:node-host)
  (:import-from :clairn/script/node #:*data-replacement* #:cd-replace #:cd-units #:check-insertion
                #:compare-position #:document-window #:dom-clone #:dom-insert #:hierarchy-error
                #:in-main-document-p #:invalidate #:node-owner #:ranges-data-replaced
                #:ranges-node-inserted #:ranges-node-removed #:ranges-text-merged #:split-text
                #:u32)
  (:import-from :clairn/script/collections #:attr-ref-p)
  (:import-from :clairn/script/element #:flush-layout #:fragment-from-markup #:make-dom-rect
                #:queue-task #:viewport-rects)
  (:import-from :clairn/script/html #:*replaced-elements* #:control-selection-changed
                #:dom-range-js #:rendered-text #:selection-range)
  (:import-from :clairn/script/style #:computed-style-vector)
  (:import-from :clairn/dom #:append-child #:character-data-p #:child-count #:children #:comment-p
                #:connected-p #:contains-p #:do-descendants #:doctype-p #:document #:document-body
                #:document-element #:document-fragment-host #:document-fragment-p #:document-p
                #:element #:element-box #:element-local-name #:element-namespace #:element-p
                #:element-style #:insert-before #:make-document-fragment #:make-element #:make-text
                #:next-in-tree #:next-skipping-children #:node #:node-document #:node-first-child
                #:node-index #:node-js #:node-last-child #:node-next-sibling #:node-p #:node-parent
                #:node-plist #:node-previous-sibling #:node-root #:parent-element
                #:processing-instruction-p #:remove-all-children #:remove-node #:text #:text-data
                #:text-p)
  (:import-from :clairn/js #:host-object-data #:host-object-p #:js-object-p #:js-string
                #:lisp-string #:make-host-object #:property)
  (:import-from :clairn/css)
  (:export #:char-offset-units #:contained-p #:dom-range #:dom-range-end-node
           #:dom-range-end-offset #:dom-range-p #:dom-range-start-node #:dom-range-start-offset
           #:has-selection-p #:make-live-range #:partially-contained-p #:point-compare
           #:range-client-rects #:range-collapsed-p #:range-common-ancestor #:range-contents
           #:range-delete-contents #:range-extract-contents #:selection-enter-control
           #:selection-intersection-test #:selection-intersects-p #:selection-node-span
           #:selection-object #:selection-set #:selection-state-direction #:selection-state-range
           #:selection-string #:selection-text-spans #:take-selection-dirty #:units-offset-chars
           #:user-select-all #:user-select-at #:user-select-none #:user-select-to #:word-bounds)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; interaction.lisp (which import them from here).
  (:export #:control-selected-text))
(in-package :clairn/script/range)

(defstruct dom-range
  start-node (start-offset 0) end-node (end-offset 0)
  (js nil)
  (static nil))

(defun point-length (node)
  "The length of NODE as the DOM Standard defines it."
  (cond ((character-data-p node) (length (cd-units node)))
        ((doctype-p node) 0)
        (t (child-count node))))

(defun point-compare (an ao bn bo)
  "-1, 0 or 1: the boundary point (AN, AO) is before, equal to or after (BN, BO)."
  (if (eq an bn)
      (cond ((= ao bo) 0) ((< ao bo) -1) (t 1))
      (let ((pos (compare-position an bn)))
        (cond ((logtest pos 16)         ; BN is inside AN
               (let ((c bn))
                 (loop until (eq (node-parent c) an) do (setf c (node-parent c)))
                 (if (< (node-index c) ao) 1 -1)))
              ((logtest pos 8)          ; AN is inside BN
               (let ((c an))
                 (loop until (eq (node-parent c) bn) do (setf c (node-parent c)))
                 (if (< (node-index c) bo) -1 1)))
              ((logtest pos 4) -1)
              (t 1)))))

(defun range-collapsed-p (r)
  (and (eq (dom-range-start-node r) (dom-range-end-node r))
       (= (dom-range-start-offset r) (dom-range-end-offset r))))

(defun range-common-ancestor (sn en)
  (let ((n sn))
    (loop while (and n (not (contains-p n en))) do (setf n (node-parent n)))
    n))

(defun range-object (r)
  (or (dom-range-js r)
      (setf (dom-range-js r)
            (make-host-object (wclass (if (dom-range-static r) "StaticRange" "Range")
                                      (node-window (dom-range-start-node r)))
                              r))))

(defun make-live-range (node offset &optional (end-node node) (end-offset offset))
  (let ((r (make-dom-range :start-node node :start-offset offset
                           :end-node end-node :end-offset end-offset))
        (window *window*))
    (push r (live-ranges window))
    ;; the oldest ranges stop following the tree
    (when (> (length (live-ranges window)) 4000)
      (setf (live-ranges window) (subseq (live-ranges window) 0 2000)))
    r))

(defun check-boundary (node offset)
  (when (doctype-p node)
    (dom-throw "InvalidNodeTypeError" "A doctype cannot be a boundary point"))
  (when (> offset (point-length node))
    (dom-throw "IndexSizeError" "The offset ~D is out of range" offset)))

(defun range-set-start (r node offset)
  (check-boundary node offset)
  (when (or (not (eq (node-root node) (node-root (dom-range-start-node r))))
            (> (point-compare node offset (dom-range-end-node r) (dom-range-end-offset r)) 0))
    (setf (dom-range-end-node r) node (dom-range-end-offset r) offset))
  (setf (dom-range-start-node r) node (dom-range-start-offset r) offset))

(defun range-set-end (r node offset)
  (check-boundary node offset)
  (when (or (not (eq (node-root node) (node-root (dom-range-start-node r))))
            (< (point-compare node offset (dom-range-start-node r) (dom-range-start-offset r)) 0))
    (setf (dom-range-start-node r) node (dom-range-start-offset r) offset))
  (setf (dom-range-end-node r) node (dom-range-end-offset r) offset))

(defun parent-or-throw (node)
  (or (node-parent node)
      (dom-throw "InvalidNodeTypeError" "The node has no parent")))

(defun range-select-node (r node)
  (let ((parent (parent-or-throw node))
        (index (node-index node)))
    (setf (dom-range-start-node r) parent (dom-range-start-offset r) index
          (dom-range-end-node r) parent (dom-range-end-offset r) (1+ index))))

(defun range-select-contents (r node)
  (when (doctype-p node)
    (dom-throw "InvalidNodeTypeError" "A doctype cannot be selected"))
  (setf (dom-range-start-node r) node (dom-range-start-offset r) 0
        (dom-range-end-node r) node (dom-range-end-offset r) (point-length node)))

;;; ---- the contents of a range

(defun cd-substring (node offset count)
  (let ((data (cd-units node)))
    (lisp-string (subseq data offset (min (length data) (+ offset count))))))

(defun clone-with-data (node data)
  (let ((clone (dom-clone node nil)))
    (setf (clairn/dom::character-data-data clone) data)
    clone))

(defun contained-p (node sn so en eo)
  (and (> (point-compare node 0 sn so) 0)
       (< (point-compare node (point-length node) en eo) 0)))

(defun partially-contained-p (node sn en)
  (let ((a (contains-p node sn)) (b (contains-p node en)))
    (if a (not b) b)))

(defun point-after-removal (sn so en)
  "The boundary point at which a range collapses when its contents are taken out."
  (if (contains-p sn en)
      (values sn so)
      (let ((reference sn))
        (loop while (and (node-parent reference)
                         (not (contains-p (node-parent reference) en)))
              do (setf reference (node-parent reference)))
        (values (node-parent reference) (1+ (node-index reference))))))

(defun range-contents (sn so en eo mode)
  "The contents between the boundary points as a document fragment.  MODE:
:CLONE leaves the tree alone, :EXTRACT moves the nodes out.  Second and
third value: the boundary point where the range collapses (:EXTRACT)."
  (let ((extract (eq mode :extract))
         (fragment (make-document-fragment (node-owner sn))))
    (cond
      ((and (eq sn en) (= so eo)) (values fragment sn so))
      ((and (eq sn en) (character-data-p sn))
       (append-child fragment (clone-with-data sn (cd-substring sn so (- eo so))))
       (when extract (cd-replace sn so (- eo so) ""))
       (values fragment sn so))
      (t
       (let* ((common (range-common-ancestor sn en))
              (first-partial (and (not (contains-p sn en))
                                  (find-if (lambda (c) (partially-contained-p c sn en))
                                           (children common))))
              (last-partial (and (not (contains-p en sn))
                                 (find-if (lambda (c) (partially-contained-p c sn en))
                                          (children common) :from-end t)))
              (contained (remove-if-not (lambda (c) (contained-p c sn so en eo))
                                        (children common))))
         (when (some #'doctype-p contained)
           (hierarchy-error "The range contains a doctype"))
         (multiple-value-bind (new-node new-offset) (point-after-removal sn so en)
           (cond
             ((and first-partial (character-data-p first-partial))
              (let ((length (point-length sn)))
                (append-child fragment (clone-with-data sn (cd-substring sn so (- length so))))
                (when extract (cd-replace sn so (- length so) ""))))
             (first-partial
              (let ((clone (dom-clone first-partial nil)))
                (append-child fragment clone)
                (append-child clone
                              (range-contents sn so first-partial (point-length first-partial)
                                              mode)))))
           (dolist (child contained)
             (append-child fragment (if extract child (dom-clone child t))))
           (cond
             ((and last-partial (character-data-p last-partial))
              (append-child fragment (clone-with-data en (cd-substring en 0 eo)))
              (when extract (cd-replace en 0 eo "")))
             (last-partial
              (let ((clone (dom-clone last-partial nil)))
                (append-child fragment clone)
                (append-child clone (range-contents last-partial 0 en eo mode)))))
           (values fragment new-node new-offset)))))))

(defun range-delete-contents (r)
  (let ((sn (dom-range-start-node r)) (so (dom-range-start-offset r))
        (en (dom-range-end-node r)) (eo (dom-range-end-offset r)))
    (cond
      ((range-collapsed-p r))
      ((and (eq sn en) (character-data-p sn))
       (cd-replace sn so (- eo so) ""))
      (t
       (let ((remove '())
             (common (range-common-ancestor sn en)))
         ;; the contained nodes whose parent is not contained
         (let ((node (node-first-child common)))
           (loop while node
                 do (cond ((contained-p node sn so en eo)
                           (push node remove)
                           (setf node (next-skipping-children node common)))
                          (t (setf node (next-in-tree node common))))))
         (multiple-value-bind (new-node new-offset) (point-after-removal sn so en)
           (when (character-data-p sn)
             (cd-replace sn so (- (point-length sn) so) ""))
           (dolist (node (nreverse remove)) (remove-node node))
           (when (character-data-p en)
             (cd-replace en 0 eo ""))
           (setf (dom-range-start-node r) new-node (dom-range-start-offset r) new-offset
                 (dom-range-end-node r) new-node (dom-range-end-offset r) new-offset)))))))

(defun range-extract-contents (r)
  (multiple-value-bind (fragment node offset)
      (range-contents (dom-range-start-node r) (dom-range-start-offset r)
                      (dom-range-end-node r) (dom-range-end-offset r) :extract)
    (setf (dom-range-start-node r) node (dom-range-start-offset r) offset
          (dom-range-end-node r) node (dom-range-end-offset r) offset)
    fragment))

(defun split-text (node offset)
  "Text.splitText: the new text node that holds the data after OFFSET."
  (let* ((data (cd-units node))
         (length (length data)))
    (when (> offset length)
      (dom-throw "IndexSizeError" "The offset ~D is larger than the length ~D" offset length))
    (let ((new (make-text (node-document node) (lisp-string (subseq data offset))))
          (parent (node-parent node)))
      (when parent
        (insert-before parent new (node-next-sibling node))
        (let ((index (node-index node)))
          (dolist (r (live-ranges))
            (when (and (eq (dom-range-start-node r) node) (> (dom-range-start-offset r) offset))
              (setf (dom-range-start-node r) new)
              (decf (dom-range-start-offset r) offset))
            (when (and (eq (dom-range-end-node r) node) (> (dom-range-end-offset r) offset))
              (setf (dom-range-end-node r) new)
              (decf (dom-range-end-offset r) offset))
            (when (and (eq (dom-range-start-node r) parent)
                       (= (dom-range-start-offset r) (1+ index)))
              (incf (dom-range-start-offset r)))
            (when (and (eq (dom-range-end-node r) parent)
                       (= (dom-range-end-offset r) (1+ index)))
              (incf (dom-range-end-offset r))))))
      (cd-replace node offset (- length offset) "")
      new)))

(defun attr-boundary-p (node)
  "True if NODE stands for an Attr as a boundary point (see range-boundary-node)."
  (and (document-fragment-p node) (null (node-parent node))
       (let ((js (node-js node)))
         (and (host-object-p js) (typep (host-object-data js) 'attr-ref)))))

(defun unwrap-insertable-node (value)
  "The node of an argument of insertNode or surroundContents.  An Attr is not
a node that can go in a tree: HierarchyRequestError, as the DOM Standard says."
  (or (unwrap-node value)
      (if (and (host-object-p value) (typep (host-object-data value) 'attr-ref))
          (hierarchy-error "An attribute cannot be inserted")
          (js-type-error "The argument is not a Node"))))

(defun range-insert-node (r node)
  (let ((sn (dom-range-start-node r)) (so (dom-range-start-offset r)))
    (when (or (processing-instruction-p sn) (comment-p sn) (attr-boundary-p sn)
              (and (text-p sn) (null (node-parent sn)))
              (eq sn node))
      (hierarchy-error "The node cannot be inserted at the start of the range"))
    (let* ((reference (if (text-p sn) sn (nth so (children sn))))
           (parent (if reference (node-parent reference) sn)))
      (check-insertion parent node reference)
      (when (text-p sn)
        (setf reference (split-text sn so)))
      (when (eq node reference)
        (setf reference (node-next-sibling reference)))
      (when (node-parent node) (remove-node node))
      (let ((new-offset (+ (if reference (node-index reference) (point-length parent))
                           (if (document-fragment-p node) (point-length node) 1))))
        (dom-insert parent node reference)
        (when (range-collapsed-p r)
          (setf (dom-range-end-node r) parent (dom-range-end-offset r) new-offset))))))

(defun range-text (r)
  (let ((sn (dom-range-start-node r)) (so (dom-range-start-offset r))
        (en (dom-range-end-node r)) (eo (dom-range-end-offset r)))
    (if (and (eq sn en) (text-p sn))
        (cd-substring sn so (- eo so))
        (with-output-to-string (out)
          (when (text-p sn)
            (write-string (cd-substring sn so (- (point-length sn) so)) out))
          (let* ((common (range-common-ancestor sn en))
                 (node (and common (node-first-child common))))
            (loop while node
                  do (when (and (text-p node) (contained-p node sn so en eo))
                       (write-string (text-data node) out))
                     (setf node (next-in-tree node common))))
          (when (text-p en)
            (write-string (cd-substring en 0 eo) out))))))

;;; ---- live ranges follow the tree

(defun ranges-node-inserted (parent child)
  ;; (the index is counted only when a range is in PARENT: appending many
  ;; children would count the siblings of each)
  (let ((index (and (some (lambda (r) (or (eq (dom-range-start-node r) parent)
                                          (eq (dom-range-end-node r) parent)))
                          (live-ranges))
                    (node-index child))))
    (dolist (r (if index (live-ranges) '()))
      (when (and (eq (dom-range-start-node r) parent) (> (dom-range-start-offset r) index))
        (incf (dom-range-start-offset r)))
      (when (and (eq (dom-range-end-node r) parent) (> (dom-range-end-offset r) index))
        (incf (dom-range-end-offset r))))))

(defun ranges-node-removed (parent child previous)
  ;; (the index is counted only when a range is in PARENT or in CHILD)
  (let ((index (and (some (lambda (r)
                            (flet ((near (node) (or (eq node parent) (contains-p child node))))
                              (or (near (dom-range-start-node r)) (near (dom-range-end-node r)))))
                          (live-ranges))
                    (if previous (1+ (node-index previous)) 0))))
    (dolist (r (if index (live-ranges) '()))
      (cond ((contains-p child (dom-range-start-node r))
             (setf (dom-range-start-node r) parent (dom-range-start-offset r) index))
            ((and (eq (dom-range-start-node r) parent) (> (dom-range-start-offset r) index))
             (decf (dom-range-start-offset r))))
      (cond ((contains-p child (dom-range-end-node r))
             (setf (dom-range-end-node r) parent (dom-range-end-offset r) index))
            ((and (eq (dom-range-end-node r) parent) (> (dom-range-end-offset r) index))
             (decf (dom-range-end-offset r)))))))

(defun ranges-text-merged (node current length)
  "normalize() appended the data of the text node CURRENT to NODE at LENGTH."
  (let ((parent (node-parent current))
        (index (node-index current)))
    (dolist (r (live-ranges))
      (cond ((eq (dom-range-start-node r) current)
             (setf (dom-range-start-node r) node)
             (incf (dom-range-start-offset r) length))
            ((and (eq (dom-range-start-node r) parent) (= (dom-range-start-offset r) index))
             (setf (dom-range-start-node r) node (dom-range-start-offset r) length)))
      (cond ((eq (dom-range-end-node r) current)
             (setf (dom-range-end-node r) node)
             (incf (dom-range-end-offset r) length))
            ((and (eq (dom-range-end-node r) parent) (= (dom-range-end-offset r) index))
             (setf (dom-range-end-node r) node (dom-range-end-offset r) length))))))

(defun ranges-data-replaced (node old)
  "The data of NODE was replaced (*DATA-REPLACEMENT*: offset, count and the
length of the new part; else all of OLD)."
  (destructuring-bind (offset count added)
      (or *data-replacement*
          (list 0 (length (js-string old)) (length (cd-units node))))
    (flet ((adjust (o)
             (cond ((<= o offset) o)
                   ((<= o (+ offset count)) offset)
                   (t (+ o (- added count))))))
      (dolist (r (live-ranges))
        (when (eq (dom-range-start-node r) node)
          (setf (dom-range-start-offset r) (adjust (dom-range-start-offset r))))
        (when (eq (dom-range-end-node r) node)
          (setf (dom-range-end-offset r) (adjust (dom-range-end-offset r))))))))

;;; ---- the interfaces

(definterface "AbstractRange" (:type dom-range)
  (:get "startContainer" :node (r) (dom-range-start-node r))
  (:get "startOffset" :num (r) (dom-range-start-offset r))
  (:get "endContainer" :node (r) (dom-range-end-node r))
  (:get "endOffset" :num (r) (dom-range-end-offset r))
  (:get "collapsed" :bool (r) (range-collapsed-p r)))

(definterface "StaticRange"
    (:parent "AbstractRange" :type dom-range
     :constructor
     (lambda (new-target args)
       (let ((init (arg args 0)))
         (unless (js-object-p init)
           (js-type-error "StaticRange: the argument is not an object"))
         (flet ((member-of (name)
                  (let ((v (property init name)))
                    (when (eq v :undefined)
                      (js-type-error "StaticRange: ~A is required" name))
                    v)))
           (let ((sn (unwrap (member-of "startContainer")))
                 (so (u32 (member-of "startOffset")))
                 (en (unwrap (member-of "endContainer")))
                 (eo (u32 (member-of "endOffset"))))
             (unless (and (node-p sn) (node-p en))
               (if (or (attr-ref-p sn) (attr-ref-p en))
                   (dom-throw "InvalidNodeTypeError" "An attribute cannot be a boundary point")
                   (js-type-error "StaticRange: the containers are not nodes")))
             (when (or (doctype-p sn) (doctype-p en))
               (dom-throw "InvalidNodeTypeError" "A doctype cannot be a boundary point"))
             (let ((r (make-dom-range :start-node sn :start-offset so
                                      :end-node en :end-offset eo :static t)))
               (setf (dom-range-js r) (instance-for new-target "StaticRange" r)))))))))

(defun range-client-rects (r)
  "The rectangles (x y w h, relative to the viewport) of the range R, as
getClientRects() gives them (CSSOM View): the border boxes of the
elements it contains whose parents it does not contain, and the parts of
the text nodes it has, in tree order."
  (flush-layout (dom-range-start-node r))
  (let* ((host (node-host (dom-range-start-node r)))
         (sn (dom-range-start-node r)) (so (dom-range-start-offset r))
         (en (dom-range-end-node r)) (eo (dom-range-end-offset r))
         (common (range-common-ancestor sn en))
         (rects '()))
    (flet ((text (node from to)
             (setf rects (revappend (funcall (host-text-rects host) node
                                             (units-offset-chars node from)
                                             (units-offset-chars node to))
                                    rects))))
      (cond
        ((null common))
        ((and (eq sn en) (character-data-p sn))
         (when (text-p sn) (text sn so eo)))
        (t
         (when (text-p sn) (text sn so (point-length sn)))
         (let ((node (node-first-child common)))
           (loop while node
                 do (when (contained-p node sn so en eo)
                      (cond ((text-p node) (text node 0 (point-length node)))
                            ((and (element-p node)
                                  (not (let ((parent (node-parent node)))
                                         (and (not (eq parent common))
                                              (contained-p parent sn so en eo)))))
                             (setf rects (revappend
                                          (or (funcall (host-element-rects host) node)
                                              (multiple-value-bind (x y w h)
                                                  (funcall (host-element-rect host) node)
                                                (and (element-box node) (list (list x y w h)))))
                                          rects)))))
                    (setf node (next-in-tree node common))))
         (when (text-p en) (text en 0 eo)))))
    (viewport-rects (nreverse rects) host)))

(defun range-bounding-rect (r)
  "x y w h of the union of the rectangles of the range R that have a width
and a height (none has: the first one; no rectangles: zeros)."
  (let ((rects (range-client-rects r)) (x0 nil) (y0 nil) (x1 nil) (y1 nil))
    (dolist (q rects)
      (destructuring-bind (x y w h) q
        (unless (or (zerop w) (zerop h))
          (setf x0 (if x0 (min x0 x) x) y0 (if y0 (min y0 y) y)
                x1 (if x1 (max x1 (+ x w)) (+ x w)) y1 (if y1 (max y1 (+ y h)) (+ y h))))))
    (cond (x0 (values x0 y0 (- x1 x0) (- y1 y0)))
          (rects (values-list (first rects)))
          (t (values 0 0 0 0)))))

(definterface "Range"
    (:parent "AbstractRange" :type dom-range
     :constructor (lambda (new-target args)
                    (declare (ignore args))
                    (let ((r (make-live-range (window-document *window*) 0)))
                      (setf (dom-range-js r) (instance-for new-target "Range" r)))))
  (:const "START_TO_START" 0) (:const "START_TO_END" 1) (:const "END_TO_END" 2)
  (:const "END_TO_START" 3)
  (:get "commonAncestorContainer" :node (r)
    (range-common-ancestor (dom-range-start-node r) (dom-range-end-node r)))
  (:method "setStart" :void (r (node :range-node) offset) (range-set-start r node (u32 offset)))
  (:method "setEnd" :void (r (node :range-node) offset) (range-set-end r node (u32 offset)))
  (:method "setStartBefore" :void (r (node :range-node))
    (range-set-start r (parent-or-throw node) (node-index node)))
  (:method "setStartAfter" :void (r (node :range-node))
    (range-set-start r (parent-or-throw node) (1+ (node-index node))))
  (:method "setEndBefore" :void (r (node :range-node))
    (range-set-end r (parent-or-throw node) (node-index node)))
  (:method "setEndAfter" :void (r (node :range-node))
    (range-set-end r (parent-or-throw node) (1+ (node-index node))))
  (:method "collapse" :void (r &optional (to-start :bool))
    (if to-start
        (setf (dom-range-end-node r) (dom-range-start-node r)
              (dom-range-end-offset r) (dom-range-start-offset r))
        (setf (dom-range-start-node r) (dom-range-end-node r)
              (dom-range-start-offset r) (dom-range-end-offset r))))
  (:method "selectNode" :void (r (node :range-node)) (range-select-node r node))
  (:method "selectNodeContents" :void (r (node :range-node)) (range-select-contents r node))
  (:method "compareBoundaryPoints" :num (r how source)
    (let ((how (ldb (byte 16 0) (u32 how)))
          (other (unwrap source)))
      (unless (dom-range-p other)
        (js-type-error "compareBoundaryPoints: the argument is not a Range"))
      (when (> how 3)
        (dom-throw "NotSupportedError" "The comparison ~D is not supported" how))
      (unless (eq (node-root (dom-range-start-node r)) (node-root (dom-range-start-node other)))
        (dom-throw "WrongDocumentError" "The ranges are in different trees"))
      (multiple-value-bind (an ao)
          (if (or (= how 0) (= how 3))
              (values (dom-range-start-node r) (dom-range-start-offset r))
              (values (dom-range-end-node r) (dom-range-end-offset r)))
        (multiple-value-bind (bn bo)
            (if (or (= how 0) (= how 1))
                (values (dom-range-start-node other) (dom-range-start-offset other))
                (values (dom-range-end-node other) (dom-range-end-offset other)))
          (point-compare an ao bn bo)))))
  (:method "comparePoint" :num (r (node :range-node) offset)
    (let ((offset (u32 offset)))
      (unless (eq (node-root node) (node-root (dom-range-start-node r)))
        (dom-throw "WrongDocumentError" "The node is in another tree"))
      (check-boundary node offset)
      (cond ((< (point-compare node offset (dom-range-start-node r) (dom-range-start-offset r)) 0)
             -1)
            ((> (point-compare node offset (dom-range-end-node r) (dom-range-end-offset r)) 0)
             1)
            (t 0))))
  (:method "isPointInRange" :bool (r (node :range-node) offset)
    (let ((offset (u32 offset)))
      (and (eq (node-root node) (node-root (dom-range-start-node r)))
           (progn
             (check-boundary node offset)
             (and (>= (point-compare node offset (dom-range-start-node r)
                                     (dom-range-start-offset r))
                      0)
                  (<= (point-compare node offset (dom-range-end-node r)
                                     (dom-range-end-offset r))
                      0))))))
  (:method "intersectsNode" :bool (r (node :range-node))
    (and (eq (node-root node) (node-root (dom-range-start-node r)))
         (let ((parent (node-parent node)))
           (or (null parent)
               (let ((index (node-index node)))
                 (and (< (point-compare parent index (dom-range-end-node r)
                                        (dom-range-end-offset r))
                         0)
                      (> (point-compare parent (1+ index) (dom-range-start-node r)
                                        (dom-range-start-offset r))
                         0)))))))
  (:method "cloneRange" :any (r)
    (range-object (make-live-range (dom-range-start-node r) (dom-range-start-offset r)
                                   (dom-range-end-node r) (dom-range-end-offset r))))
  (:method "detach" :void (r) nil)
  (:method "cloneContents" :node (r)
    (values (range-contents (dom-range-start-node r) (dom-range-start-offset r)
                            (dom-range-end-node r) (dom-range-end-offset r) :clone)))
  (:method "extractContents" :node (r) (range-extract-contents r))
  (:method "deleteContents" :void (r) (range-delete-contents r))
  (:method "expand" :void (r &optional (unit :str?)) (when unit (range-expand r unit)))
  (:method "insertNode" :void (r node) (range-insert-node r (unwrap-insertable-node node)))
  (:method "surroundContents" :void (r new-parent)
    (setf new-parent (unwrap-insertable-node new-parent))
    (when (attr-boundary-p (dom-range-start-node r))
      (hierarchy-error "The node cannot be inserted at the start of the range"))
    (flet ((holder (n) (if (text-p n) (node-parent n) n)))
      (unless (eq (holder (dom-range-start-node r)) (holder (dom-range-end-node r)))
        (dom-throw "InvalidStateError" "The range partially contains a node that is not text")))
    (when (or (document-p new-parent) (doctype-p new-parent) (document-fragment-p new-parent))
      (dom-throw "InvalidNodeTypeError" "The node cannot surround the contents"))
    (let ((fragment (range-extract-contents r)))
      (remove-all-children new-parent)
      (range-insert-node r new-parent)
      (dom-insert new-parent fragment nil)
      (range-select-node r new-parent)))
  (:method "createContextualFragment" :node (r (markup :str))
    (let* ((start (dom-range-start-node r))
           (context (if (element-p start) start (parent-element start))))
      (when (or (null context)
                (and (eq (element-namespace context) :html)
                     (string= (element-local-name context) "html")))
        (setf context (make-element (node-owner start) "body")))
      (let ((fragment (fragment-from-markup context markup)))
        ;; the scripts of a contextual fragment run when they are inserted
        (do-descendants (d fragment)
          (when (and (element-p d) (string= (element-local-name d) "script"))
            (setf (getf (node-plist d) :script-created) t)
            (remf (node-plist d) :script-started)))
        fragment)))
  (:method "getBoundingClientRect" :any (r)
    (multiple-value-call #'make-dom-rect (range-bounding-rect r)))
  (:method "getClientRects" :any (r)
    (js-list (mapcar (lambda (q) (apply #'make-dom-rect q)) (range-client-rects r))))
  (:method "toString" :str (r) (range-text r)))

(defstruct caret-position node (offset 0))

(defun caret-from-point (document x y)
  "The text node of DOCUMENT and the offset (UTF-16 units) in it nearest to
the point X, Y of its viewport, or NIL."
  (let ((host (node-host document)))
    (funcall (host-flush-layout host))
    (when (and (realp x) (realp y))
      (multiple-value-bind (node offset) (funcall (host-caret-position host) x y)
        (when (and node (eq (node-document node) document))
          (values node (char-offset-units node offset)))))))

(definterface "CaretPosition" (:type caret-position)
  (:get "offsetNode" :node (c) (caret-position-node c))
  (:get "offset" :num (c) (caret-position-offset c))
  (:method "getClientRect" :any (c)
    (let ((r (make-dom-range :start-node (caret-position-node c)
                             :start-offset (caret-position-offset c)
                             :end-node (caret-position-node c)
                             :end-offset (caret-position-offset c))))
      (multiple-value-call #'make-dom-rect (range-bounding-rect r)))))

(definterface "Document" ()
  (:method "createRange" :any (d) (range-object (make-live-range d 0)))
  (:method "caretPositionFromPoint" :any (d (x :num) (y :num) &optional options)
    (multiple-value-bind (node offset) (caret-from-point d x y)
      (if node
          (make-host-object (wclass "CaretPosition")
                            (make-caret-position :node node :offset offset))
          :null)))
  ;; (as Chrome: its arguments are WebIDL longs, the point is truncated)
  (:method "caretRangeFromPoint" :any (d (x :int) (y :int))
    (multiple-value-bind (node offset) (caret-from-point d x y)
      (if node (range-object (make-live-range node offset)) :null)))
  (:method "getSelection" :any (d)
    ;; (the selection of the window of D: also of a frame's document)
    (let ((w (document-window d)))
      (if (and w (not (eq w *window*)))
          (with-window (w) (selection-object))
          (selection-object)))))

;;; ---- Selection

(defstruct selection-state
  (range nil)
  (direction "none")
  ;; the text control the selection is in (as Chrome: the range is where
  ;; the control is, and the text is what is selected in the control)
  (control nil)
  ;; the window whose selection it is
  (window nil))

(defun selection-object ()
  (or (wdata :selection)
      (setf (wdata :selection)
            (make-host-object (wclass "Selection")
                              (make-selection-state :window *window*)))))

(defun queue-selectionchange ()
  "The selection changed: selectionchange fires at the document (a task;
changes before it runs give one event)."
  (unless (wdata :selectionchange-queued)
    (setf (wdata :selectionchange-queued) t)
    (let ((window *window*))
      (queue-task (lambda ()
                    (setf (wdata :selectionchange-queued window) nil)
                    (fire-event (window-document window) "selectionchange"))
                  window))))

(defun selection-changed (s)
  (let ((window (or (selection-state-window s) *window*)))
    (setf (wdata :selection-dirty window) t)
    (when (eq s (unwrap (wdata :selection window)))
      (with-window (window)
        (queue-selectionchange)
        ;; (the elements with content-visibility: auto around it are
        ;; relevant to the user)
        (invalidate :selection (window-document window))))))

(defun drop-selection-range (s)
  "The range of the selection S is about to be replaced: when no script
has its object, nothing can see it any more, and it stops following the
tree (else every focus and key would add a live range that each change of
the tree looks at)."
  (let ((r (selection-state-range s)))
    (when (and r (null (dom-range-js r)))
      (let ((window (or (selection-state-window s) *window*)))
        (when window
          (setf (live-ranges window) (delete r (live-ranges window) :test #'eq)))))))

(defun selection-set (s node offset end-node end-offset &optional (direction "none"))
  (let ((r (make-live-range node offset)))
    (range-set-end r end-node end-offset)
    (drop-selection-range s)
    (setf (selection-state-range s) r
          (selection-state-direction s) direction
          (selection-state-control s) nil)
    (selection-changed s)))

(defun selection-enter-control (element)
  "The selection of the text control ELEMENT changed while it has the
focus (or it got the focus): as Chrome, the selection of the document
goes to the place of ELEMENT, and its text is what ELEMENT has selected."
  (let ((parent (node-parent element)))
    (when (and parent (in-main-document-p element))
      (let ((s (unwrap (selection-object))))
        (drop-selection-range s)
        (setf (selection-state-range s) (make-live-range parent (node-index element))
              (selection-state-direction s) "none"
              (selection-state-control s) element)
        (selection-changed s)))))

(defun control-selection-changed (element)
  "The selection (or the value) of the text control ELEMENT changed."
  (when (and *window* (eq element (window-focus *window*)))
    (selection-enter-control element)))

(defun selection-control (s)
  "The text control that the selection S is in, or NIL."
  (let ((control (selection-state-control s)))
    (and control (connected-p control) (selection-state-range s) control)))

(defun selection-set-base-and-extent (s anchor ao focus fo)
  "Select from the anchor (ANCHOR, AO) to the focus (FOCUS, FO): backward
when the focus is before the anchor."
  (if (and (eq (node-root anchor) (node-root focus))
           (> (point-compare anchor ao focus fo) 0))
      (selection-set s focus fo anchor ao "backward")
      (selection-set s anchor ao focus fo "forward")))

(defun selection-anchor (s)
  "The anchor of the selection S: node and offset (NIL when it is empty)."
  (let ((r (selection-state-range s)))
    (cond ((null r) nil)
          ((selection-backward-p s) (values (dom-range-end-node r) (dom-range-end-offset r)))
          (t (values (dom-range-start-node r) (dom-range-start-offset r))))))

(defun selection-clear (s)
  (when (selection-state-range s)
    (drop-selection-range s)
    (setf (selection-state-range s) nil
          (selection-state-control s) nil)
    (selection-changed s)))

(defun selection-backward-p (s)
  (equal (selection-state-direction s) "backward"))

(definterface "Selection" (:type selection-state)
  (:get "rangeCount" :num (s) (if (selection-state-range s) 1 0))
  ;; (a backward selection has its focus at the start)
  (:get "anchorNode" :node (s)
    (let ((r (selection-state-range s)))
      (and r (if (selection-backward-p s) (dom-range-end-node r) (dom-range-start-node r)))))
  (:get "anchorOffset" :num (s)
    (let ((r (selection-state-range s)))
      (cond ((null r) 0)
            ((selection-backward-p s) (dom-range-end-offset r))
            (t (dom-range-start-offset r)))))
  (:get "focusNode" :node (s)
    (let ((r (selection-state-range s)))
      (and r (if (selection-backward-p s) (dom-range-start-node r) (dom-range-end-node r)))))
  (:get "focusOffset" :num (s)
    (let ((r (selection-state-range s)))
      (cond ((null r) 0)
            ((selection-backward-p s) (dom-range-start-offset r))
            (t (dom-range-end-offset r)))))
  (:get "isCollapsed" :bool (s)
    (let ((r (selection-state-range s))) (or (null r) (range-collapsed-p r))))
  (:get "type" :str (s)
    (let ((r (selection-state-range s)) (control (selection-control s)))
      (cond ((null r) "None")
            (control
             (multiple-value-bind (start end) (selection-range control)
               (if (= start end) "Caret" "Range")))
            ((range-collapsed-p r) "Caret")
            (t "Range"))))
  (:get "direction" :str (s) (selection-state-direction s))
  (:method "getRangeAt" :any (s index)
    (let ((r (selection-state-range s)))
      (unless (and r (zerop (u32 index)))
        (dom-throw "IndexSizeError" "The index is out of range"))
      (range-object r)))
  (:method "addRange" :void (s range)
    (let ((r (unwrap range)))
      (unless (dom-range-p r) (js-type-error "addRange: the argument is not a Range"))
      (unless (selection-state-range s)
        (setf (selection-state-range s) r
              (selection-state-direction s) "forward"
              (selection-state-control s) nil)
        (selection-changed s))))
  (:method "removeRange" :void (s range)
    (let ((r (unwrap range)))
      (unless (and (dom-range-p r) (eq r (selection-state-range s)))
        (dom-throw "NotFoundError" "The range is not in the selection"))
      (selection-clear s)))
  (:method "removeAllRanges" :void (s) (selection-clear s))
  (:method "empty" :void (s) (selection-clear s))
  (:method "collapse" :void (s (node :node) &optional offset)
    (if (null node)
        (selection-clear s)
        (let ((offset (if (eq offset :undefined) 0 (u32 offset))))
          (check-boundary node offset)
          (selection-set s node offset node offset))))
  (:method "setPosition" :void (s (node :node) &optional offset)
    (if (null node)
        (selection-clear s)
        (let ((offset (if (eq offset :undefined) 0 (u32 offset))))
          (check-boundary node offset)
          (selection-set s node offset node offset))))
  (:method "collapseToStart" :void (s)
    (let ((r (selection-state-range s)))
      (unless r (dom-throw "InvalidStateError" "The selection is empty"))
      (selection-set s (dom-range-start-node r) (dom-range-start-offset r)
                     (dom-range-start-node r) (dom-range-start-offset r))))
  (:method "collapseToEnd" :void (s)
    (let ((r (selection-state-range s)))
      (unless r (dom-throw "InvalidStateError" "The selection is empty"))
      (selection-set s (dom-range-end-node r) (dom-range-end-offset r)
                     (dom-range-end-node r) (dom-range-end-offset r))))
  (:method "selectAllChildren" :void (s (node :node!))
    (when (doctype-p node)
      (dom-throw "InvalidNodeTypeError" "A doctype cannot be selected"))
    (selection-set s node 0 node (point-length node) "forward"))
  (:method "setBaseAndExtent" :void (s (anchor :node!) anchor-offset (focus :node!) focus-offset)
    (let ((ao (u32 anchor-offset)) (fo (u32 focus-offset)))
      (check-boundary anchor ao)
      (check-boundary focus fo)
      (selection-set-base-and-extent s anchor ao focus fo)))
  (:method "extend" :void (s (node :node!) &optional offset)
    (let ((r (selection-state-range s))
          (offset (if (eq offset :undefined) 0 (u32 offset))))
      (unless r (dom-throw "InvalidStateError" "The selection is empty"))
      (check-boundary node offset)
      (multiple-value-bind (anchor ao) (selection-anchor s)
        (selection-set-base-and-extent s anchor ao node offset))))
  (:method "containsNode" :bool (s (node :node!) &optional (partial :bool))
    (let ((r (selection-state-range s)))
      (and r (eq (node-root node) (node-root (dom-range-start-node r)))
           (if partial
               (let ((parent (node-parent node)))
                 (or (null parent)
                     (and (< (point-compare parent (node-index node) (dom-range-end-node r)
                                            (dom-range-end-offset r))
                             0)
                          (> (point-compare parent (1+ (node-index node))
                                            (dom-range-start-node r) (dom-range-start-offset r))
                             0))))
               (contained-p node (dom-range-start-node r) (dom-range-start-offset r)
                            (dom-range-end-node r) (dom-range-end-offset r))))))
  (:method "deleteFromDocument" :void (s)
    (let ((r (selection-state-range s))) (when r (range-delete-contents r))))
  (:method "modify" :void (s) nil)
  (:method "toString" :str (s) (selection-text s)))

(definterface "Window" ()
  (:method "getSelection" :any (w) (selection-object)))

;;; ---- the selection the user makes with the mouse

(defun char-offset-units (node offset)
  "The offset in UTF-16 units of the character OFFSET of the text NODE."
  (length (js-string (subseq (text-data node) 0 (min offset (length (text-data node)))))))

(defun units-offset-chars (node units)
  "The character offset of the offset UNITS (UTF-16) of the text NODE."
  (let ((data (text-data node)) (n 0))
    (loop for i from 0 below (length data)
          do (when (>= n units) (return i))
             (incf n (if (> (char-code (char data i)) #xFFFF) 2 1))
          finally (return (length data)))))

(defun word-char-p (c)
  (let ((code (char-code c)))
    (not (or (member code '(9 10 12 13 32 160))
             (and (< code 128) (not (alphanumericp c)) (not (char= c #\_)))))))

(defun word-bounds (data offset)
  "The word of the string DATA at OFFSET: start and end (what a double
click selects).  Not a word: the one character there."
  (let ((n (length data)))
    (if (zerop n)
        (values 0 0)
        (let* ((at (min offset (1- n)))
               (at (if (and (> at 0) (not (word-char-p (char data at)))
                            (word-char-p (char data (1- at))))
                       (1- at)
                       at)))
          (if (word-char-p (char data at))
              (values (loop for i downfrom at to 0
                            while (word-char-p (char data i))
                            finally (return (1+ i)))
                      (loop for i from at below n
                            while (word-char-p (char data i))
                            finally (return i)))
              (values at (1+ at)))))))

;;; The paragraphs, as Chrome finds them for a triple click: the content
;;; between two block boundaries (the start or end of a block, a <br>).

(defparameter *inline-displays*
  '(:inline :inline-block :inline-flex :inline-grid :contents :ruby :ruby-text :inline-table))

(defun shown-element-p (element)
  (let ((style (element-style element)))
    (and style (not (eq (svref style clairn/css:+display+) :none))
         (not (member (element-local-name element)
                      '("script" "style" "noscript" "template" "head")
                      :test #'string=)))))

(defun caret-block-p (element)
  (not (member (svref (element-style element) clairn/css:+display+) *inline-displays*)))

(defun text-visible-span (text)
  "The part of the data of TEXT that is shown (white space at its ends
collapses away): start and end in characters, or NIL when nothing is."
  (let* ((parent (node-parent text))
         (style (and (element-p parent) (element-style parent)))
         (data (text-data text)))
    (when (and style (eq (svref style clairn/css:+visibility+) :visible))
      (if (member (svref style clairn/css:+white-space+) '(:pre :pre-wrap :pre-line :break-spaces))
          (and (plusp (length data)) (values 0 (length data)))
          (let ((start (position-if-not #'ascii-whitespace-p data)))
            (and start
                 (values start (1+ (position-if-not #'ascii-whitespace-p data :from-end t)))))))))

(defun caret-items (root)
  "What is rendered in ROOT, in tree order: a vector of (KIND . NODE), KIND
:text (a text that shows something), :atom (a replaced element), :br,
:enter and :exit (a block starts and ends)."
  (flush-layout root)
  (let ((items (make-array 32 :adjustable t :fill-pointer 0))
        (n (node-first-child root)))
    (flet ((add (kind node) (vector-push-extend (cons kind node) items)))
      (loop while n
            do (let ((descend nil))
                 (cond ((text-p n) (when (text-visible-span n) (add :text n)))
                       ((and (element-p n) (shown-element-p n))
                        (cond ((string= (element-local-name n) "br") (add :br n))
                              ((member (element-local-name n) *replaced-elements*
                                       :test #'string=)
                               (add :atom n))
                              ((caret-block-p n) (add :enter n) (setf descend t))
                              (t (setf descend t)))))
                 (if (and descend (node-first-child n))
                     (setf n (node-first-child n))
                     (progn
                       (when (and descend (caret-block-p n)) (add :exit n))
                       (loop
                         (let ((next (node-next-sibling n)))
                           (when next (setf n next) (return)))
                         (setf n (node-parent n))
                         (when (or (null n) (eq n root)) (setf n nil) (return))
                         (when (caret-block-p n) (add :exit n))))))))
    items))

;;; ---- Range.expand (not in the DOM Standard; Chrome and WebKit have it)
;;; It stays in the tree of the range's start: it never goes into a shadow
;;; tree nor out of one.

(defun expand-rendered-p (node)
  "True if NODE is rendered: no element above it (across shadow roots) has
display: none."
  (loop for n = node then (or (node-parent n)
                              (and (document-fragment-p n) (document-fragment-host n)))
        while n
        do (when (element-p n)
             (let ((style (computed-style-vector n)))
               (when (or (null style) (eq (svref style clairn/css:+display+) :none))
                 (return nil))))
        finally (return t)))

(defun expand-text-point (node offset)
  "The text node and character offset where expand looks for a word or a
sentence, from the boundary point NODE OFFSET; NIL when there is no text there."
  (if (text-p node)
      (values node (units-offset-chars node offset))
      (let* ((kids (children node))
             (after (nth offset kids))
             (before (and (plusp offset) (nth (1- offset) kids))))
        (cond ((and after (text-p after)) (values after 0))
              ((and before (text-p before)) (values before (length (text-data before))))
              (t nil)))))

(defun sentence-bounds (data offset)
  "The sentence of the string DATA at OFFSET: start and end (after its
terminating punctuation, or at its last character that is not white space)."
  (flet ((end-p (c) (member c '(#\. #\! #\?))))
    (let* ((n (length data))
           (start (or (loop for i downfrom (1- (min offset n)) to 0
                            when (end-p (char data i)) return (1+ i))
                      0))
           (start (or (position-if-not #'ascii-whitespace-p data :start start) n))
           (stop (position-if #'end-p data :start (min offset n)))
           (end (if stop
                    (1+ stop)
                    (let ((last (position-if-not #'ascii-whitespace-p data :from-end t)))
                      (if last (1+ last) n)))))
      (values (min start end) end))))

(defun range-expand (r unit)
  (let ((sn (dom-range-start-node r)) (so (dom-range-start-offset r))
         (unit (ascii-downcase unit)))
    (unless (expand-rendered-p sn) (return-from range-expand))
    (cond ((member unit '("word" "sentence") :test #'string=)
           (multiple-value-bind (text at) (expand-text-point sn so)
             (when text
               (multiple-value-bind (start end)
                   (if (string= unit "word")
                       (word-bounds (text-data text) at)
                       (sentence-bounds (text-data text) at))
                 (let ((new-end (char-offset-units text end)))
                   (setf (dom-range-start-node r) text
                         (dom-range-start-offset r) (char-offset-units text start))
                   ;; the end moves only forward
                   (when (> (point-compare text new-end (dom-range-end-node r)
                                          (dom-range-end-offset r))
                            0)
                     (setf (dom-range-end-node r) text (dom-range-end-offset r) new-end)))))))
          ((string= unit "block")
           (let ((block (loop for e = (if (element-p sn) sn (node-parent sn)) then (node-parent e)
                              while (element-p e)
                              do (let ((style (computed-style-vector e)))
                                   (when (and style (not (member (svref style clairn/css:+display+)
                                                                 *inline-displays*)))
                                     (return e))))))
             (range-select-contents r (or block (node-root sn)))))
          ((string= unit "document")
           (range-select-contents r (node-root sn))))))

(defun item-start (item)
  "The first place the caret can be at ITEM (:text or :atom): node, offset."
  (if (eq (car item) :text)
      (values (cdr item) (char-offset-units (cdr item) (text-visible-span (cdr item))))
      (values (node-parent (cdr item)) (node-index (cdr item)))))

(defun item-end (item)
  "The last place the caret can be at ITEM (:text or :atom): node, offset."
  (if (eq (car item) :text)
      (multiple-value-bind (start end) (text-visible-span (cdr item))
        (declare (ignore start))
        (values (cdr item) (char-offset-units (cdr item) end)))
      (values (node-parent (cdr item)) (1+ (node-index (cdr item))))))

(defun content-item-p (item) (member (car item) '(:text :atom)))

(defun caret-item-after (node root &optional skip-br)
  "The first item of CARET-ITEMS of ROOT after NODE and its descendants
that is not :exit (nor :br when SKIP-BR), or NIL."
  (let ((n (next-skipping-children node root)))
    (loop while n
          do (let ((descend nil))
               (cond ((text-p n) (when (text-visible-span n) (return (cons :text n))))
                     ((and (element-p n) (shown-element-p n))
                      (cond ((string= (element-local-name n) "br")
                             (unless skip-br (return (cons :br n))))
                            ((member (element-local-name n) *replaced-elements*
                                     :test #'string=)
                             (return (cons :atom n)))
                            ((caret-block-p n) (return (cons :enter n)))
                            (t (setf descend t)))))
               (setf n (if (and descend (node-first-child n))
                           (node-first-child n)
                           (next-skipping-children n root)))))))

(defun local-caret-items (node)
  "The CARET-ITEMS of the block around the text NODE (the closest
ancestor that is a block, below the body), not of the whole body: the
items, the position of NODE in them, the block and the body (or the
document element).  NIL when NODE is not among them."
  (let* ((root (or (document-body (node-document node)) (document-element (node-document node))))
         (block (and root
                     (loop for e = (node-parent node) then (node-parent e)
                           while (and (element-p e) (not (eq e root)))
                           ;; (one not shown is not a block: its text is not among
                           ;; the items of the block around it)
                           when (and (shown-element-p e) (caret-block-p e)) return e
                           finally (return root))))
         (items (and block (contains-p root node) (caret-items block)))
         (i (and items (position node items :key #'cdr))))
    (when i
      (values items i block root))))

(defun paragraph-bounds (node)
  "The paragraph that the text NODE is in, as a triple click selects it in
Chrome: from its first character to the start of the next paragraph (its
line break is selected too), or to its last character at the end of the
document.  Start node and offset, end node and offset; NIL when NODE
shows nothing."
  ;; (the paragraph ends at the start and the end of the block around
  ;; NODE at most: its items are enough, with the one after the block)
  (multiple-value-bind (items i block root) (local-caret-items node)
    (when i
      (let* ((first (loop for j downfrom i to 0
                          while (content-item-p (aref items j))
                          finally (return (1+ j))))
             (boundary (loop for j from i below (length items)
                             while (content-item-p (aref items j))
                             finally (return j)))
             (last (1- boundary)))
        (multiple-value-bind (sn so) (item-start (aref items first))
          (let ((next (or (loop for j from (1+ boundary) below (length items)
                                unless (eq (car (aref items j)) :exit)
                                  return (aref items j))
                          ;; (after the block: its :exit, and those after it)
                          (and (not (eq block root)) (caret-item-after block root)))))
            (multiple-value-bind (en eo)
                (cond ((null next) (item-end (aref items last)))
                      ((eq (car next) :enter) (values (cdr next) 0))
                      (t (values (node-parent (cdr next)) (node-index (cdr next)))))
              (values sn so en eo))))))))

(defun select-all-bounds (root)
  "Where Ctrl+A puts the selection in ROOT, as Chrome (the places the
caret can be): the start of the first thing shown and the end of the
last.  NIL when nothing is shown."
  (let* ((items (caret-items root))
         (first (find-if #'content-item-p items))
         (last (find-if #'content-item-p items :from-end t)))
    (when first
      (multiple-value-bind (sn so) (item-start first)
        (multiple-value-bind (en eo) (item-end last)
          (values sn so en eo))))))

(defun line-break-bounds (node offset)
  "When the character OFFSET of the text NODE is where its line ends with
a line break (a <br>, or the end of a block that something follows): the
line break, as a double click to the right of the line selects it in
Chrome.  Start node and offset, end node and offset; else NIL."
  (multiple-value-bind (items i block root) (local-caret-items node)
    (multiple-value-bind (start end) (text-visible-span node)
      (declare (ignore start))
      ;; (after the items of the block comes its :exit)
      (when (and i end (>= offset end)
                 (or (< (1+ i) (length items)) (not (eq block root)))
                 (not (and (< (1+ i) (length items))
                           (content-item-p (aref items (1+ i))))))
        (let ((after (and (< (1+ i) (length items)) (aref items (1+ i)))))
          (if (and after (eq (car after) :br))
              (let ((br (cdr after)))
                (values (node-parent br) (node-index br) (node-parent br) (1+ (node-index br))))
              (let ((next (or (loop for j from (1+ i) below (length items)
                                    unless (member (car (aref items j)) '(:exit :br))
                                      return (aref items j))
                              (and (not (eq block root)) (caret-item-after block root t)))))
                (when next
                  (multiple-value-bind (en eo)
                      (if (eq (car next) :enter)
                          (values (cdr next) 0)
                          (values (node-parent (cdr next)) (node-index (cdr next))))
                    (values node (char-offset-units node (length (text-data node)))
                            en eo))))))))))

(defun user-select-at (window node offset &key extend word paragraph past-end)
  "The user pressed the main button at the character OFFSET of the text
NODE: the selection collapses there (WORD: a double click, the word
there is selected, or the line break when PAST-END, to the right of the
end of the line; PARAGRAPH: a triple click, the paragraph; EXTEND:
Shift, the selection goes from its anchor to there)."
  (with-window (window)
    (let* ((s (unwrap (selection-object)))
           (units (char-offset-units node offset))
           (extending (and extend (selection-state-range s)))
           (bounds (cond (extending nil)
                         (paragraph (multiple-value-list (paragraph-bounds node)))))
           (break-bounds (and (not extending) (not (first bounds)) word past-end
                              (multiple-value-list (line-break-bounds node offset)))))
      (cond
        (extending
         (multiple-value-bind (anchor ao) (selection-anchor s)
           (selection-set-base-and-extent s anchor ao node units)))
        ((first bounds)
         (destructuring-bind (sn so en eo) bounds
           (selection-set s sn so en eo "forward")
           ;; dragging on goes by paragraphs, from this one
           (setf (wdata :select-word window) (list :paragraph sn so en eo))))
        ((first break-bounds)
         (destructuring-bind (sn so en eo) break-bounds
           (selection-set s sn so en eo "forward")
           (setf (wdata :select-word window) nil)))
        (word
         (multiple-value-bind (start end) (word-bounds (text-data node) offset)
           (let ((start (char-offset-units node start)) (end (char-offset-units node end)))
             (selection-set s node start node end "forward")
             ;; dragging on goes by words, from this one
             (setf (wdata :select-word window) (list node start end)))))
        (t
         (setf (wdata :select-word window) nil)
         (selection-set s node units node units))))))

(defun user-select-to (window node offset)
  "The user moved the pointer with the button held (a selection is made)
to the character OFFSET of the text NODE: the focus of the selection goes
there.  (After a double click, by whole words.)"
  (with-window (window)
    (let ((s (unwrap (selection-object)))
          (units (char-offset-units node offset))
          (word (wdata :select-word window)))
      (cond
        ((eq (first word) :paragraph)
         (destructuring-bind (sn so en eo) (rest word)
           (multiple-value-bind (tsn tso ten teo) (paragraph-bounds node)
             (cond ((not (and (connected-p sn) (connected-p en))))
                   ((null tsn))
                   ((>= (point-compare node units sn so) 0)
                    (if (> (point-compare ten teo en eo) 0)
                        (selection-set-base-and-extent s sn so ten teo)
                        (selection-set-base-and-extent s sn so en eo)))
                   (t (selection-set-base-and-extent s en eo tsn tso))))))
        ((and word (connected-p (first word)))
         (destructuring-bind (wnode wstart wend) word
           (multiple-value-bind (ws we) (word-bounds (text-data node) offset)
             (if (>= (point-compare node units wnode wstart) 0)
                 (selection-set-base-and-extent
                  s wnode wstart node (max (char-offset-units node we)
                                           (if (eq node wnode) wend 0)))
                 (selection-set-base-and-extent s wnode wend node (char-offset-units node ws))))))
        (t
         (multiple-value-bind (anchor ao) (selection-anchor s)
           (when anchor
             (selection-set-base-and-extent s anchor ao node units))))))))

(defun user-select-none (window)
  "The user pressed where there is no text: the selection goes."
  (with-window (window)
    (setf (wdata :select-word window) nil)
    (selection-clear (unwrap (selection-object)))))

(defun user-select-all (window)
  "Ctrl+A outside a text control: all the content of the body."
  (with-window (window)
    (let ((root (or (document-body (window-document window))
                    (document-element (window-document window)))))
      (when root
        ;; (as Chrome: from the first place the caret can be to the last)
        (multiple-value-bind (sn so en eo) (select-all-bounds root)
          (if sn
              (selection-set (unwrap (selection-object)) sn so en eo "forward")
              (selection-set (unwrap (selection-object)) root 0 root (point-length root)
                             "forward")))))))

(defun selection-node-span (window node)
  "The part of the data of the text NODE that the selection of WINDOW
covers: start and end in characters, or NIL."
  (let ((object (gethash :selection (window-data window))))
    (and object (range-node-span (selection-state-range (unwrap object)) node))))

(defun selection-intersects-p (window node)
  "True when the selection of WINDOW (collapsed too) intersects NODE: it
starts before the end of NODE and ends after its start."
  (let* ((object (gethash :selection (window-data window)))
         (r (and object (selection-state-range (unwrap object))))
         (parent (node-parent node)))
    (and r parent
         (eq (node-root node) (node-root (dom-range-start-node r)))
         (let ((index (node-index node)))
           (and (< (point-compare parent index (dom-range-end-node r) (dom-range-end-offset r)) 0)
                (> (point-compare parent (1+ index) (dom-range-start-node r)
                                  (dom-range-start-offset r))
                   0))))))

(defun selection-intersection-test (window)
  "NIL when WINDOW has no selection, else a function of a node that is true
when the selection intersects it (SELECTION-INTERSECTS-P, without going
over the siblings of the node when the selection is collapsed)."
  (let* ((object (gethash :selection (window-data window)))
         (r (and object (selection-state-range (unwrap object)))))
    (when r
      (if (range-collapsed-p r)
          ;; (a point inside the node: an inclusive ancestor of its node)
          (let ((ancestors (make-hash-table :test 'eq)))
            (do ((n (dom-range-start-node r) (node-parent n)))
                ((null n))
              (setf (gethash n ancestors) t))
            (lambda (node) (values (gethash node ancestors))))
          (lambda (node) (selection-intersects-p window node))))))

(defun selection-text-spans (window)
  "The text nodes that the selection of WINDOW covers a part of: a hash
table of them to (start . end) as SELECTION-NODE-SPAN gives (only the
nodes of the range are looked at)."
  (let* ((object (gethash :selection (window-data window)))
         (r (and object (selection-state-range (unwrap object))))
         (table (make-hash-table :test 'eq)))
    (when (and r (not (range-collapsed-p r)))
      (let* ((sn (dom-range-start-node r)) (so (dom-range-start-offset r))
             (en (dom-range-end-node r)) (eo (dom-range-end-offset r))
             (root (node-root sn))
             (n (cond ((character-data-p sn) sn)
                      ((node-child-at sn so))
                      (t (next-skipping-children sn root)))))
        (loop while (and n (< (point-compare n 0 en eo) 0))
              do (when (text-p n)
                   (multiple-value-bind (from to) (range-node-span r n)
                     (when from (setf (gethash n table) (cons from to)))))
                 (setf n (next-in-tree n root)))))
    table))

(defun node-child-at (node offset)
  "The child of NODE at OFFSET, or NIL."
  (let ((child (node-first-child node)))
    (loop repeat offset while child do (setf child (node-next-sibling child)))
    child))

(defun range-node-span (r node)
  "The part of the data of the text NODE that the range R covers: start
and end in characters, or NIL.  For an element: true when R has all of
it, then whether its start is before the end of R and whether its end
is in R, and whether the start of R is in it."
  (if (not (character-data-p node))
      (if (and r (node-parent node)
               (eq (node-root node) (node-root (dom-range-start-node r))))
          (let ((parent (node-parent node)) (i (node-index node))
                 (sn (dom-range-start-node r)) (so (dom-range-start-offset r))
                 (en (dom-range-end-node r)) (eo (dom-range-end-offset r))
                 (length (point-length node)))
            (values (and (<= (point-compare sn so parent i) 0)
                         (>= (point-compare en eo parent (1+ i)) 0))
                    (< (point-compare node 0 en eo) 0)
                    (and (< (point-compare sn so node length) 0)
                         (<= (point-compare node length en eo) 0))
                    (and (< (point-compare node 0 sn so) 0)
                         (< (point-compare sn so node length) 0))))
          nil)
    (when (and r (not (range-collapsed-p r))
               (eq (node-root node) (node-root (dom-range-start-node r))))
      (let* ((length (point-length node))
             (start (if (eq node (dom-range-start-node r))
                        (dom-range-start-offset r)
                        (and (<= (point-compare (dom-range-start-node r) (dom-range-start-offset r)
                                                node 0)
                                 0)
                             0)))
             (end (if (eq node (dom-range-end-node r))
                      (dom-range-end-offset r)
                      (and (>= (point-compare (dom-range-end-node r) (dom-range-end-offset r)
                                              node length)
                               0)
                           length))))
        (when (and start end (< start end))
          (values (units-offset-chars node start) (units-offset-chars node end)))))))

(defun selection-string (window)
  "What the selection of WINDOW has (getSelection().toString())."
  (with-window (window)
    (selection-text (unwrap (selection-object)))))

(defun selection-text (s)
  "The text of the selection S as Chrome gives it: the text as it is
rendered (white space collapsed, line breaks between blocks), as innerText."
  (let ((r (selection-state-range s)) (control (selection-control s)))
    (if (or (null r) (range-collapsed-p r))
        (if control (control-selected-text control) "")
        (let ((common (range-common-ancestor (dom-range-start-node r) (dom-range-end-node r))))
          (loop while (and common (not (element-p common)))
                do (setf common (node-parent common)))
          (if (and common (element-p common) (connected-p common) (element-style common))
              (rendered-text common (lambda (node) (range-node-span r node))
                             (not (content-after-p (dom-range-end-node r)
                                                   (dom-range-end-offset r)))
                             ;; a space at the end is rendered when content
                             ;; follows it in its block (one where the line
                             ;; wraps too)
                             (content-after-p (dom-range-end-node r)
                                              (dom-range-end-offset r) t)
                             ;; a space at the start is rendered when
                             ;; content comes before it in its line
                             (content-before-p (dom-range-start-node r)
                                               (dom-range-start-offset r)))
              (range-text r))))))

(defun content-before-p (node offset)
  "True when the first character before the boundary point (NODE, OFFSET)
in its block and line is rendered content (not a collapsible space, which
would take the place of a space after the point): text, or a replaced
element."
  (labels ((stop-p (element)
             ;; the start of the line: a block, a line break or the root
             (let ((style (element-style element)))
               (or (null style)
                   (string= (element-local-name element) "br")
                   (not (member (svref style clairn/css:+display+)
                                '(:inline :contents :ruby :ruby-text))))))
           (hidden-p (element)
             (let ((style (element-style element)))
               (or (null style) (eq (svref style clairn/css:+display+) :none)
                   (member (element-local-name element)
                           '("script" "style" "noscript" "template" "head")
                           :test #'string=))))
           (text-before (text end)
             ;; :content, :space or NIL (nothing there)
             (let ((data (text-data text)))
               (when (plusp end)
                 (if (ascii-whitespace-p (char data (1- end))) :space :content))))
           (previous (n)
             ;; the node before N in reverse tree order, its descendants
             ;; after it; NIL at the start of the line
             (let ((p (node-previous-sibling n)))
               (if p
                   (loop (if (and (element-p p) (not (hidden-p p))
                                  (not (stop-p p))
                                  (not (member (element-local-name p) *replaced-elements*
                                               :test #'string=))
                                  (node-last-child p))
                             (setf p (node-last-child p))
                             (return p)))
                   (let ((parent (node-parent n)))
                     (and (element-p parent) (not (stop-p parent))
                          (previous parent)))))))
    (let ((n (cond ((text-p node)
                    (let ((r (text-before node (min (units-offset-chars node offset)
                                                    (length (text-data node))))))
                      (when r (return-from content-before-p (eq r :content))))
                    (previous node))
                   ((plusp offset)
                    (let ((c (node-first-child node)))
                      (dotimes (i (1- offset)) (setf c (node-next-sibling c)))
                      c))
                   ((element-p node)
                    (and (not (stop-p node)) (previous node))))))
      (loop while n
            do (cond ((text-p n)
                      (let ((parent (node-parent n)))
                        (when (and (element-p parent) (element-style parent))
                          (let ((r (text-before n (length (text-data n)))))
                            (when r (return (eq r :content)))))))
                     ((not (element-p n)))
                     ((hidden-p n))
                     ((member (element-local-name n) *replaced-elements* :test #'string=)
                      (return t))
                     ((stop-p n) (return nil)))
               (setf n (previous n))))))

(defun inline-display-p (element)
  (let ((style (element-style element)))
    (and style (member (svref style clairn/css:+display+)
                       '(:inline :contents :ruby :ruby-text)))))

(defun content-after-p (node offset &optional in-block)
  "True when something is rendered after the boundary point (NODE, OFFSET):
text that is not only white space, a line break or a replaced element.
IN-BLOCK: only what comes before the end of the block that has the point
or a line break (a collapsible space there is rendered: it is not at the
end of its block)."
  (let ((root (if in-block
                  (let ((b (if (element-p node) node (node-parent node))))
                    (loop while (and b (element-p b) (inline-display-p b))
                          do (setf b (node-parent b)))
                    (or b (node-root node)))
                  (node-root node))))
    (labels ((shown-p (element)
               (let ((style (element-style element)))
                 (and style (not (eq (svref style clairn/css:+display+) :none))
                      (not (member (element-local-name element)
                                   '("script" "style" "noscript" "template" "head")
                                   :test #'string=)))))
             (text-from-p (text start)
               (let ((parent (node-parent text)))
                 (and (element-p parent) (shown-p parent)
                      (eq (svref (element-style parent) clairn/css:+visibility+) :visible)
                      (find-if-not #'ascii-whitespace-p (text-data text) :start start)))))
      (let ((n (cond ((text-p node)
                      (when (text-from-p node (min (units-offset-chars node offset)
                                                   (length (text-data node))))
                        (return-from content-after-p t))
                      (next-skipping-children node root))
                     ((< offset (child-count node))
                      (let ((c (node-first-child node)))
                        (dotimes (i offset) (setf c (node-next-sibling c)))
                        c))
                     (t (next-skipping-children node root)))))
        (loop while n
              do (cond ((text-p n)
                        (when (text-from-p n 0) (return t))
                        (setf n (next-in-tree n root)))
                       ((and (element-p n) (not (shown-p n)))
                        (setf n (next-skipping-children n root)))
                       ((and in-block (element-p n)
                             (or (string= (element-local-name n) "br")
                                 (not (member (svref (element-style n) clairn/css:+display+)
                                              '(:inline :inline-block :inline-flex :inline-grid
                                                :inline-table :contents :ruby :ruby-text)))))
                        (return nil))
                       ((and (element-p n)
                             (or (string= (element-local-name n) "br")
                                 (member (element-local-name n) *replaced-elements*
                                         :test #'string=)))
                        (return t))
                       (t (setf n (next-in-tree n root)))))))))

(defun take-selection-dirty (window)
  "True once after the selection of WINDOW changed (it is to be drawn again)."
  (prog1 (gethash :selection-dirty (window-data window))
    (setf (gethash :selection-dirty (window-data window)) nil)))

(defun has-selection-p (window)
  "True when the selection of WINDOW is not empty (there is something to highlight)."
  (let* ((object (gethash :selection (window-data window)))
         (r (and object (selection-state-range (unwrap object)))))
    (and r (not (range-collapsed-p r)))))
