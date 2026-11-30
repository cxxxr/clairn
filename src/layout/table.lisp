;;;; Table layout (CSS 2.1 chapter 17, CSS Tables 3, and what Chrome does).
;;;;
;;;; The box of a table is the table wrapper box: it holds the captions and
;;;; the grid.  Its children are captions, column (group) boxes and row
;;;; groups; a row group holds rows, a row holds cells (FIX-TABLE-CHILDREN
;;;; adds the anonymous boxes that are missing when the tree is built).
;;;; Positions follow the convention of the box tree: a row group is
;;;; relative to the table's border box, a row to its row group, a cell to
;;;; its row.

(in-package :clairn.layout)

;;; ---- laying a box out as a block (used by layout modes not written yet)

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

;;; ---- anonymous table objects (CSS 2.1, 17.2.1)

(declaim (inline table-part-p))
(defun table-part-p (box)
  (member (box-kind box) '(:table-row-group :table-row :table-cell :table-caption
                           :table-column :table-column-group)))

(defun collapsible-space-box-p (box)
  (and (eq (box-kind box) :text)
       (whitespace-only-p (or (box-text box) ""))))

(defun make-anonymous-table-part (kind parent)
  (let ((box (make-box kind nil (anonymous-style (box-style parent)))))
    (setf (box-parent box) parent)
    box))

(defun adopt-children (box children)
  (dolist (c children) (setf (box-parent c) box))
  (setf (box-children box) children)
  box)

(defun wrap-table-runs (children proper-p wrap)
  "CHILDREN with each run of boxes that are not PROPER-P replaced by the
box that WRAP makes of the run."
  (if (every proper-p children)
      children
      (let ((result '()) (run '()))
        (flet ((flush ()
                 (when run
                   (push (funcall wrap (nreverse run)) result)
                   (setf run '()))))
          (dolist (child children)
            (if (funcall proper-p child)
                (progn (flush) (push child result))
                (push child run)))
          (flush))
        (nreverse result))))

(defun fix-table-children (box children)
  "CHILDREN (in order) of BOX with the anonymous table boxes added that
CSS asks for: rows around cells, cells around other content, a table
around table parts that are not in a table.  Called when the box tree is
built, before the inline runs of BOX are wrapped."
  (case (box-kind box)
    ((:table :inline-table)
     (wrap-table-runs
      (remove-if #'collapsible-space-box-p children)
      (lambda (c) (member (box-kind c) '(:table-row-group :table-caption :table-column
                                         :table-column-group)))
      (lambda (run)
        (let ((group (make-anonymous-table-part :table-row-group box)))
          (adopt-children group (fix-table-children group run))))))
    (:table-row-group
     (wrap-table-runs
      (remove-if #'collapsible-space-box-p children)
      (lambda (c) (eq (box-kind c) :table-row))
      (lambda (run)
        (let ((row (make-anonymous-table-part :table-row box)))
          (adopt-children row (fix-table-children row run))))))
    (:table-row
     (wrap-table-runs
      (remove-if #'collapsible-space-box-p children)
      (lambda (c) (eq (box-kind c) :table-cell))
      (lambda (run)
        (let ((cell (make-anonymous-table-part :table-cell box)))
          (dolist (c run) (setf (box-parent c) cell))
          (adopt-children cell (wrap-inline-runs cell (fix-table-children cell run)))))))
    ((:table-column-group :table-column) children)
    (t
     (let ((children (wrap-stray-table-parts box children)))
       (if (member (box-kind box) '(:block :inline-block :table-cell :table-caption))
           (split-inlines-around-blocks box children)
           children)))))

(defun wrap-stray-table-parts (box children)
     (if (notany #'table-part-p children)
         children
         ;; runs of table parts (and the white space between them) go into
         ;; an anonymous table
         (let ((result '()) (run '()) (spaces '())
               (kind (if (eq (box-kind box) :inline) :inline-table :table)))
           (flet ((flush ()
                    (when run
                      (let ((table (make-anonymous-table-part kind box)))
                        (adopt-children table (fix-table-children table (nreverse run)))
                        (push table result))
                      (setf run '()))
                    (dolist (s (nreverse spaces)) (push s result))
                    (setf spaces '())))
             (dolist (child children)
               (cond ((table-part-p child)
                      (if run
                          (setf spaces '())
                          (flush))
                      (push child run))
                     ((and run (collapsible-space-box-p child))
                      (push child spaces))
                     (t (flush) (push child result))))
             (flush))
           (nreverse result))))

;;; ---- block-level boxes inside inline boxes
;;;
;;; An inline box that contains a block-level box is broken around it (CSS
;;; 2.1, 9.2.1.1): the block becomes a child of the block container, between
;;; the pieces of the inline box.  The box of the element is the first
;;; piece; its plist has the other pieces and the blocks as :CONTINUATIONS
;;; (BOX-ABSOLUTE-RECT uses them).

(defun in-flow-block-level-p (box)
  (and (not (inline-level-p box)) (not (out-of-flow-p box))
       (not (eq (box-kind box) :marker))))

(defun inline-contains-block-p (box)
  (dolist (c (box-children box) nil)
    (when (if (eq (box-kind c) :inline)
              (inline-contains-block-p c)
              (in-flow-block-level-p c))
      (return t))))

(defun inline-piece-empty-p (box children)
  "True when a piece of the inline BOX with CHILDREN makes no line: only
collapsible white space and no margin, border or padding."
  (and (every (lambda (c) (and (collapsible-space-box-p c)
                               (collapsible-white-space-p (box-style c))))
              children)
       (let ((style (box-style box)))
         (flet ((zero (index)
                  (let ((v (sref style index))) (and (realp v) (zerop v)))))
           (and (zero +margin-left+) (zero +margin-right+)
                (zero +padding-left+) (zero +padding-right+)
                (zero +border-left-width+) (zero +border-right-width+))))))

(defun split-inline-around-blocks (box)
  "The pieces of the inline BOX, which contains block-level boxes, in
order: inline boxes (the first is BOX itself) and the blocks."
  (let ((result '()) (run '()) (first t) (pieces '()) (blocks '()))
    (flet ((flush ()
             (let ((children (nreverse run)))
               (setf run '())
               (unless (inline-piece-empty-p box children)
                 (let ((piece (if first
                                  box
                                  (let ((copy (copy-box box)))
                                    (setf (box-fragments copy) '()
                                          (box-plist copy) nil)
                                    copy))))
                   (setf first nil)
                   (adopt-children piece children)
                   (push piece pieces)
                   (push piece result))))))
      (dolist (c (box-children box))
        (cond ((and (eq (box-kind c) :inline) (inline-contains-block-p c))
               (dolist (item (split-inline-around-blocks c))
                 (cond ((eq (box-kind item) :inline) (push item run))
                       (t (flush) (push item blocks) (push item result)))))
              ((in-flow-block-level-p c)
               (flush) (push c blocks) (push c result))
              (t (push c run))))
      (flush))
    (when first
      ;; no piece is left of it: the box is not in the tree
      (setf (box-children box) '()))
    (setf (getf (box-plist box) :continuations)
          (append (remove box (nreverse pieces)) (nreverse blocks)))
    (nreverse result)))

(defun split-inlines-around-blocks (box children)
  "CHILDREN of the block container BOX with the inline boxes that contain
block-level boxes broken around them."
  (flet ((split-p (c) (and (eq (box-kind c) :inline) (inline-contains-block-p c))))
    (if (notany #'split-p children)
        children
        (let ((result '()))
          (dolist (c children)
            (if (split-p c)
                (dolist (item (split-inline-around-blocks c))
                  (setf (box-parent item) box)
                  (push item result))
                (push c result)))
          (nreverse result)))))

;;; ---- the grid

(defstruct (tcell (:conc-name tc-))
  box
  (row 0 :type fixnum)
  (col 0 :type fixnum)
  (rowspan 1 :type fixnum)
  (colspan 1 :type fixnum)
  ;; used border widths in the collapsing border model
  (bl 0d0 :type double-float) (br 0d0 :type double-float)
  (bt 0d0 :type double-float) (bb 0d0 :type double-float)
  (height 0d0 :type double-float)       ; the height the cell asks for
  (baseline nil))                       ; of its first line, from its top

(defstruct (tgrid (:conc-name tg-))
  box
  (top-captions '())
  (bottom-captions '())
  (sections '())                        ; row groups in visual order
  (rows #())                            ; row boxes in visual order
  (row-section #())                     ; the row group of each row
  (cells '())                           ; TCELLs in row-major order
  (ncols 0 :type fixnum)
  (nrows 0 :type fixnum)
  (columns '())                         ; (box start span) of column and column group boxes
  (col-box #())                         ; per column: its column box, column group box
  (colgroup-box #())
  (collapsed nil)
  (spacing-h 0d0 :type double-float)
  (spacing-v 0d0 :type double-float)
  ;; borders of the table in the collapsing border model
  (bl 0d0 :type double-float) (br 0d0 :type double-float)
  (bt 0d0 :type double-float) (bb 0d0 :type double-float)
  (slots nil)                           ; nrows * ncols: the TCELL of each slot
  (hedges nil)                          ; collapsed borders: (nrows+1) * ncols
  (vedges nil)                          ; nrows * (ncols+1)
  ;; column constraints of automatic layout
  (col-min nil) (col-max nil) (col-pct nil) (col-fixed nil)
  ;; of fixed layout: a width, a PCT or NIL per column
  (fixed-widths nil))

(defun span-attribute (box name default limit)
  "The value of the span attribute NAME of BOX's element; 0 is returned
as 0 (the caller decides)."
  (let* ((node (box-node box))
         (text (and (element-p node) (null (box-pseudo box)) (get-attribute node name)))
         (n (and text (parse-integer text :junk-allowed t))))
    (if (and n (>= n 0)) (min n limit) default)))

(defun build-table-grid (box)
  (let ((style (box-style box))
        (g (make-tgrid :box box))
        (head nil) (foot nil) (bodies '()) (column-boxes '()))
    (dolist (child (box-children box))
      (case (box-kind child)
        (:table-caption
         (if (eq (sref (box-style child) +caption-side+) :bottom)
             (push child (tg-bottom-captions g))
             (push child (tg-top-captions g))))
        (:table-row-group
         (case (sref (box-style child) +display+)
           (:table-header-group (if head (push child bodies) (setf head child)))
           (:table-footer-group (if foot (push child bodies) (setf foot child)))
           (t (push child bodies))))
        ((:table-column :table-column-group) (push child column-boxes))))
    (setf (tg-top-captions g) (nreverse (tg-top-captions g))
          (tg-bottom-captions g) (nreverse (tg-bottom-captions g))
          (tg-sections g) (append (and head (list head)) (nreverse bodies)
                                  (and foot (list foot)))
          (tg-collapsed g) (eq (sref style +border-collapse+) :collapse))
    (unless (tg-collapsed g)
      (let ((spacing (sref style +border-spacing+)))
        (when (consp spacing)
          (setf (tg-spacing-h g) (max 0d0 (px (car spacing) 0d0))
                (tg-spacing-v g) (max 0d0 (px (cdr spacing) 0d0))))))
    ;; the rows
    (let ((rows '()) (row-sections '()) (section-ends '()))
      (dolist (section (tg-sections g))
        (let ((n 0))
          (dolist (row (box-children section))
            (when (eq (box-kind row) :table-row)
              (push row rows) (push section row-sections) (incf n)))
          (let ((end (length rows)))
            (dotimes (i n) (push end section-ends)))))
      (let* ((rows (coerce (nreverse rows) 'simple-vector))
             (nrows (length rows))
             (section-ends (coerce (nreverse section-ends) 'simple-vector))
             (slots (make-array nrows))
             (ncols 0)
             (cells '()))
        (setf (tg-rows g) rows
              (tg-nrows g) nrows
              (tg-row-section g) (coerce (nreverse row-sections) 'simple-vector))
        (dotimes (r nrows)
          (setf (aref slots r) (make-array 8 :adjustable t :fill-pointer 0)))
        (flet ((slot (r c)
                 (let ((v (aref slots r)))
                   (and (< c (fill-pointer v)) (aref v c))))
               (set-slot (r c cell)
                 (let ((v (aref slots r)))
                   (loop while (<= (fill-pointer v) c) do (vector-push-extend nil v))
                   (setf (aref v c) cell))))
          (dotimes (r nrows)
            (let ((c 0))
              (dolist (cell-box (box-children (aref rows r)))
                (when (eq (box-kind cell-box) :table-cell)
                  (loop while (slot r c) do (incf c))
                  (let* ((colspan (max 1 (span-attribute cell-box "colspan" 1 1000)))
                         (rowspan (let ((n (span-attribute cell-box "rowspan" 1 65534)))
                                    (if (zerop n) 65534 n)))
                         (rowspan (max 1 (min rowspan (- (aref section-ends r) r))))
                         (cell (make-tcell :box cell-box :row r :col c
                                           :rowspan rowspan :colspan colspan)))
                    (push cell cells)
                    (loop for rr from r below (+ r rowspan)
                          do (loop for cc from c below (+ c colspan)
                                   do (unless (slot rr cc) (set-slot rr cc cell))))
                    (incf c colspan)
                    (setf ncols (max ncols c))))))))
        (setf (tg-cells g) (nreverse cells))
        ;; the columns of column boxes
        (let ((index 0) (columns '()) (per-column '()))
          (dolist (c (nreverse column-boxes))
            (if (eq (box-kind c) :table-column)
                (let ((span (max 1 (span-attribute c "span" 1 1000))))
                  (push (list c index span) columns)
                  (dotimes (i span) (push (cons c nil) per-column))
                  (incf index span))
                (let ((start index)
                      (cols (remove :table-column (box-children c) :key #'box-kind
                                                                   :test-not #'eq)))
                  (if cols
                      (dolist (cc cols)
                        (let ((span (max 1 (span-attribute cc "span" 1 1000))))
                          (push (list cc index span) columns)
                          (dotimes (i span) (push (cons cc c) per-column))
                          (incf index span)))
                      (let ((span (max 1 (span-attribute c "span" 1 1000))))
                        (dotimes (i span) (push (cons nil c) per-column))
                        (incf index span)))
                  (push (list c start (- index start)) columns))))
          ;; columns without cells do not count
          (loop while (< (length per-column) ncols) do (push (cons nil nil) per-column))
          (let ((col-box (make-array ncols :initial-element nil))
                (colgroup-box (make-array ncols :initial-element nil)))
            (loop for pair in (nreverse per-column)
                  for i from 0 below ncols
                  do (setf (aref col-box i) (car pair)
                           (aref colgroup-box i) (cdr pair)))
            (setf (tg-columns g) (nreverse columns)
                  (tg-col-box g) col-box
                  (tg-colgroup-box g) colgroup-box)))
        ;; a column in which no cell starts (cells only span it) and that
        ;; has no column box is merged away: it has no width and no spacing
        (let ((keep (make-array ncols :initial-element nil))
              (index (make-array (1+ ncols) :initial-element 0))
              (kept 0))
          (dolist (cell (tg-cells g))
            (setf (aref keep (tc-col cell)) t))
          (dotimes (i ncols)
            (when (or (aref (tg-col-box g) i) (aref (tg-colgroup-box g) i))
              (setf (aref keep i) t))
            (setf (aref index i) kept)
            (when (aref keep i) (incf kept)))
          (setf (aref index ncols) kept)
          (when (< kept ncols)
            (flet ((remap (start span)
                     ;; the new start and span of the columns START..START+SPAN
                     (let ((s (aref index (min start ncols)))
                           (e (aref index (min (+ start span) ncols))))
                       (values s (- e s)))))
              (dolist (cell (tg-cells g))
                (multiple-value-bind (start span) (remap (tc-col cell) (tc-colspan cell))
                  (setf (tc-col cell) start
                        (tc-colspan cell) (max 1 span))))
              (dolist (entry (tg-columns g))
                (multiple-value-bind (start span) (remap (second entry) (third entry))
                  (setf (second entry) start
                        (third entry) span)))
              (let ((col-box (make-array kept :initial-element nil))
                    (colgroup-box (make-array kept :initial-element nil)))
                (dotimes (i ncols)
                  (when (aref keep i)
                    (setf (aref col-box (aref index i)) (aref (tg-col-box g) i)
                          (aref colgroup-box (aref index i)) (aref (tg-colgroup-box g) i))))
                (setf (tg-col-box g) col-box
                      (tg-colgroup-box g) colgroup-box))))
          ;; the slots as one vector
          (let ((flat (make-array (* nrows kept) :initial-element nil)))
            (dotimes (r nrows)
              (let ((v (aref slots r)))
                (dotimes (c (fill-pointer v))
                  (when (aref keep c)
                    (setf (aref flat (+ (* r kept) (aref index c))) (aref v c))))))
            (setf (tg-slots g) flat))
          (setf (tg-ncols g) kept))))
    (when (tg-collapsed g)
      (resolve-collapsed-borders g))
    g))

(defun ensure-table-grid (box)
  (or (getf (box-plist box) :table-grid)
      (setf (getf (box-plist box) :table-grid) (build-table-grid box))))

;;; ---- the collapsing border model

(defun border-style-rank (style)
  (or (position style '(:inset :groove :outset :ridge :dotted :dashed :solid :double)) -1))

(defun consider-border (edge box side)
  "EDGE is #(width style color): replace it by the border of BOX on SIDE
when that one wins (CSS 2.1, 17.6.2.1)."
  (when (and box (box-style box))
    (let ((style (box-style box)))
      (multiple-value-bind (wi si ci)
          (ecase side
            (:top (values +border-top-width+ +border-top-style+ +border-top-color+))
            (:right (values +border-right-width+ +border-right-style+ +border-right-color+))
            (:bottom (values +border-bottom-width+ +border-bottom-style+
                             +border-bottom-color+))
            (:left (values +border-left-width+ +border-left-style+ +border-left-color+)))
        (let ((w (px (sref style wi) 0d0)) (s (sref style si))
              (bw (svref edge 0)) (bs (svref edge 1)))
          (when (cond ((eq bs :hidden) nil)
                      ((eq s :hidden) t)
                      ((eq s :none) nil)
                      ((eq bs :none) t)
                      ((> w bw) t)
                      ((< w bw) nil)
                      (t (> (border-style-rank s) (border-style-rank bs))))
            (setf (svref edge 0) (if (eq s :hidden) 0d0 w)
                  (svref edge 1) s
                  (svref edge 2) (used-color style ci))))))))

(defun resolve-collapsed-borders (g)
  "Find the winning border of each edge of the grid; set the border
widths of the cells and of the table."
  (let* ((nrows (tg-nrows g)) (ncols (tg-ncols g))
         (table (tg-box g))
         (slots (tg-slots g))
         (rows (tg-rows g)) (sections (tg-row-section g))
         (col-box (tg-col-box g)) (colgroup-box (tg-colgroup-box g))
         (hedges (make-array (* (1+ nrows) ncols) :initial-element nil))
         (vedges (make-array (* nrows (1+ ncols)) :initial-element nil)))
    (flet ((slot (r c)
             (and (< -1 r nrows) (< -1 c ncols) (aref slots (+ (* r ncols) c))))
           (finish (edge)
             (and (plusp (svref edge 0)) (not (member (svref edge 1) '(:none :hidden)))
                  edge)))
      ;; horizontal edges: above row R
      (dotimes (r (1+ nrows))
        (dotimes (c ncols)
          (let ((above (slot (1- r) c)) (below (slot r c)))
            (unless (and above (eq above below))
              (let ((edge (vector 0d0 :none nil)))
                (when above (consider-border edge (tc-box above) :bottom))
                (when below (consider-border edge (tc-box below) :top))
                (when (> r 0) (consider-border edge (aref rows (1- r)) :bottom))
                (when (< r nrows) (consider-border edge (aref rows r) :top))
                (when (and (> r 0) (or (= r nrows)
                                       (not (eq (aref sections r) (aref sections (1- r))))))
                  (consider-border edge (aref sections (1- r)) :bottom))
                (when (and (< r nrows) (or (= r 0)
                                           (not (eq (aref sections r) (aref sections (1- r))))))
                  (consider-border edge (aref sections r) :top))
                (when (= r 0)
                  (consider-border edge (aref col-box c) :top)
                  (consider-border edge (aref colgroup-box c) :top)
                  (consider-border edge table :top))
                (when (= r nrows)
                  (consider-border edge (aref col-box c) :bottom)
                  (consider-border edge (aref colgroup-box c) :bottom)
                  (consider-border edge table :bottom))
                (setf (aref hedges (+ (* r ncols) c)) (finish edge)))))))
      ;; vertical edges: left of column C
      (dotimes (r nrows)
        (dotimes (c (1+ ncols))
          (let ((left (slot r (1- c))) (right (slot r c)))
            (unless (and left (eq left right))
              (let ((edge (vector 0d0 :none nil)))
                (when left (consider-border edge (tc-box left) :right))
                (when right (consider-border edge (tc-box right) :left))
                (when (= c 0)
                  (consider-border edge (aref rows r) :left)
                  (consider-border edge (aref sections r) :left))
                (when (= c ncols)
                  (consider-border edge (aref rows r) :right)
                  (consider-border edge (aref sections r) :right))
                (when (> c 0)
                  (consider-border edge (aref col-box (1- c)) :right)
                  (when (or (= c ncols)
                            (not (eq (aref colgroup-box c) (aref colgroup-box (1- c)))))
                    (consider-border edge (aref colgroup-box (1- c)) :right)))
                (when (< c ncols)
                  (consider-border edge (aref col-box c) :left)
                  (when (or (= c 0)
                            (not (eq (aref colgroup-box c) (aref colgroup-box (1- c)))))
                    (consider-border edge (aref colgroup-box c) :left)))
                (when (= c 0) (consider-border edge table :left))
                (when (= c ncols) (consider-border edge table :right))
                (setf (aref vedges (+ (* r (1+ ncols)) c)) (finish edge))))))))
    (setf (tg-hedges g) hedges (tg-vedges g) vedges)
    (flet ((hwidth (r c) (let ((e (aref hedges (+ (* r ncols) c)))) (if e (svref e 0) 0d0)))
           (vwidth (r c) (let ((e (aref vedges (+ (* r (1+ ncols)) c)))) (if e (svref e 0) 0d0))))
      ;; a cell has half of the borders around it
      (dolist (cell (tg-cells g))
        (let ((r0 (tc-row cell)) (c0 (tc-col cell))
              (r1 (+ (tc-row cell) (tc-rowspan cell)))
              (c1 (min ncols (+ (tc-col cell) (tc-colspan cell))))
              (top 0d0) (bottom 0d0) (left 0d0) (right 0d0))
          (loop for c from c0 below c1
                do (setf top (max top (hwidth r0 c))
                         bottom (max bottom (hwidth r1 c))))
          (loop for r from r0 below r1
                do (setf left (max left (vwidth r c0))
                         right (max right (vwidth r c1))))
          (setf (tc-bt cell) (* 0.5d0 top) (tc-bb cell) (* 0.5d0 bottom)
                (tc-bl cell) (* 0.5d0 left) (tc-br cell) (* 0.5d0 right))))
      ;; and so has the table
      (cond
        ((or (zerop nrows) (zerop ncols))
         (let ((style (box-style table)))
           (setf (tg-bt g) (px (sref style +border-top-width+) 0d0)
                 (tg-bb g) (px (sref style +border-bottom-width+) 0d0)
                 (tg-bl g) (px (sref style +border-left-width+) 0d0)
                 (tg-br g) (px (sref style +border-right-width+) 0d0))))
        (t
         (let ((top 0d0) (bottom 0d0) (left 0d0) (right 0d0))
           (dotimes (c ncols)
             (setf top (max top (hwidth 0 c))
                   bottom (max bottom (hwidth nrows c))))
           (dotimes (r nrows)
             (setf left (max left (vwidth r 0))
                   right (max right (vwidth r ncols))))
           (setf (tg-bt g) (* 0.5d0 top) (tg-bb g) (* 0.5d0 bottom)
                 (tg-bl g) (* 0.5d0 left) (tg-br g) (* 0.5d0 right))))))
    g))

(defun collapsed-border-segments (g col-x col-w row-y row-h)
  "The collapsed borders to paint: a list of (x y w h color style side)
in the coordinates of the table's border box."
  (let ((nrows (tg-nrows g)) (ncols (tg-ncols g))
        (hedges (tg-hedges g)) (vedges (tg-vedges g))
        (segments '()))
    (when (and (plusp nrows) (plusp ncols))
      (labels ((line-x (c)
                 (if (< c ncols)
                     (aref col-x c)
                     (+ (aref col-x (1- ncols)) (aref col-w (1- ncols)))))
               (line-y (r)
                 (if (< r nrows)
                     (aref row-y r)
                     (+ (aref row-y (1- nrows)) (aref row-h (1- nrows)))))
               (hedge (r c) (and (<= 0 r nrows) (< -1 c ncols)
                                 (aref hedges (+ (* r ncols) c))))
               (vedge (r c) (and (< -1 r nrows) (<= 0 c ncols)
                                 (aref vedges (+ (* r (1+ ncols)) c))))
               (width (edge) (if edge (svref edge 0) 0d0))
               (same (a b)
                 (and a b (= (svref a 0) (svref b 0)) (eq (svref a 1) (svref b 1))
                      (equalp (svref a 2) (svref b 2))))
               (paint-style (edge)
                 (case (svref edge 1)
                   ((:inset :outset :groove :ridge) :solid)
                   (t (svref edge 1))))
               (joint (r c)
                 ;; half of the widest vertical border that meets the
                 ;; horizontal ones at the grid point R, C
                 (* 0.5d0 (max (width (vedge (1- r) c)) (width (vedge r c))))))
        ;; horizontal borders
        (dotimes (r (1+ nrows))
          (let ((c 0))
            (loop while (< c ncols)
                  do (let ((edge (hedge r c)))
                       (if (null edge)
                           (incf c)
                           (let ((end (1+ c)))
                             (loop while (and (< end ncols) (same edge (hedge r end)))
                                   do (incf end))
                             (let ((x0 (- (line-x c) (joint r c)))
                                   (x1 (+ (line-x end) (joint r end)))
                                   (w (svref edge 0)))
                               (push (list x0 (- (line-y r) (* 0.5d0 w)) (- x1 x0) w
                                           (svref edge 2) (paint-style edge) :top)
                                     segments))
                             (setf c end)))))))
        ;; vertical borders
        (dotimes (c (1+ ncols))
          (let ((r 0))
            (loop while (< r nrows)
                  do (let ((edge (vedge r c)))
                       (if (null edge)
                           (incf r)
                           (let ((end (1+ r)))
                             (loop while (and (< end nrows) (same edge (vedge end c)))
                                   do (incf end))
                             (let ((y0 (line-y r)) (y1 (line-y end))
                                   (w (svref edge 0)))
                               (push (list (- (line-x c) (* 0.5d0 w)) y0 w (- y1 y0)
                                           (svref edge 2) (paint-style edge) :left)
                                     segments))
                             (setf r end)))))))))
    ;; where borders meet the wider one is on top
    (stable-sort (nreverse segments) #'<
                 :key (lambda (s) (if (eq (seventh s) :top) (fourth s) (third s))))))

;;; ---- column widths

(defun cell-horizontal-edges (g cell)
  "Padding and border of the cell on the left and right (percentages
count as 0)."
  (let ((style (box-style (tc-box cell))))
    (if (tg-collapsed g)
        (+ (edge-sum style +padding-left+ +padding-right+) (tc-bl cell) (tc-br cell)
           (multiple-value-bind (left right) (element-scrollbar-gutter style) (+ left right)))
        (horizontal-padding-border style))))

(defun cell-width-constraint (g cell)
  "Minimum and maximum width of the border box of CELL, its percentage
width (or NIL), and whether its width is fixed."
  (let* ((box (tc-box cell))
         (style (box-style box))
         (edges (cell-horizontal-edges g cell))
         (border-box (border-box-p style))
         (min (+ (min-content-width box) edges))
         (max (+ (max-content-width box) edges))
         (width (sref style +width+))
         (min-width (sref style +min-width+))
         (max-width (sref style +max-width+))
         (pct nil) (fixed nil))
    (flet ((outer (v) (if border-box (max v edges) (+ v edges))))
      (when (floatp min-width)
        (setf min (max min (outer min-width))
              max (max max min)))
      (cond ((floatp width)
             (setf max (max min (outer width))
                   fixed t))
            ((pct-p width)
             (let ((p (coerce (pct-value width) 'double-float)))
               (when (plusp p) (setf pct p)))))
      (when (floatp max-width)
        (setf min (min min (outer max-width))
              max (max min (min max (outer max-width))))))
    (values min max pct fixed)))

(defun distribute-columns (target mins maxs pcts fixed start end)
  "Widths of the columns START..END (a vector) that add up to TARGET (or
to the sum of their minimum widths when that is more): the width
distribution algorithm of CSS Tables 3 as Chrome implements it."
  (let* ((n (- end start))
         (result (make-array n :initial-element 0d0))
         (min-guess 0d0) (pct-guess 0d0) (specified-guess 0d0) (max-guess 0d0)
         (auto-count 0) (fixed-count 0) (pct-count 0))
    (when (zerop n) (return-from distribute-columns result))
    (loop for i from start below end do (incf min-guess (aref mins i)))
    (setf target (max target min-guess))
    (flet ((pct-size (i) (max (aref mins i) (* target (aref pcts i) 0.01d0))))
      (loop for i from start below end
            do (cond ((aref pcts i)
                      (incf pct-count)
                      (let ((size (pct-size i)))
                        (incf pct-guess size) (incf specified-guess size) (incf max-guess size)))
                     ((aref fixed i)
                      (incf fixed-count)
                      (incf pct-guess (aref mins i))
                      (incf specified-guess (aref maxs i))
                      (incf max-guess (aref maxs i)))
                     (t
                      (incf auto-count)
                      (incf pct-guess (aref mins i))
                      (incf specified-guess (aref mins i))
                      (incf max-guess (aref maxs i)))))
      (cond
        ((>= target max-guess)
         (let ((extra (- target max-guess)))
           (cond
             ((plusp auto-count)
              (let ((total 0d0))
                (loop for i from start below end
                      do (unless (or (aref pcts i) (aref fixed i)) (incf total (aref maxs i))))
                (loop for i from start below end
                      do (setf (aref result (- i start))
                               (cond ((aref pcts i) (pct-size i))
                                     ((aref fixed i) (aref maxs i))
                                     ((plusp total)
                                      (+ (aref maxs i) (* extra (/ (aref maxs i) total))))
                                     (t (+ (aref maxs i) (/ extra auto-count))))))))
             ((plusp fixed-count)
              (let ((total 0d0))
                (loop for i from start below end
                      do (when (and (aref fixed i) (not (aref pcts i)))
                           (incf total (aref maxs i))))
                (loop for i from start below end
                      do (setf (aref result (- i start))
                               (cond ((aref pcts i) (pct-size i))
                                     ((plusp total)
                                      (+ (aref maxs i) (* extra (/ (aref maxs i) total))))
                                     (t (+ (aref maxs i) (/ extra fixed-count))))))))
             (t
              (let ((total 0d0))
                (loop for i from start below end do (incf total (aref pcts i)))
                (loop for i from start below end
                      do (setf (aref result (- i start))
                               (+ (pct-size i)
                                  (if (plusp total)
                                      (* extra (/ (aref pcts i) total))
                                      (/ extra pct-count))))))))))
        ((>= target specified-guess)
         ;; auto columns between their minimum and maximum
         (let ((share (/ (- target specified-guess) (- max-guess specified-guess))))
           (loop for i from start below end
                 do (setf (aref result (- i start))
                          (cond ((aref pcts i) (pct-size i))
                                ((aref fixed i) (aref maxs i))
                                (t (+ (aref mins i)
                                      (* share (- (aref maxs i) (aref mins i))))))))))
        ((>= target pct-guess)
         ;; fixed columns between their minimum and their width
         (let ((share (/ (- target pct-guess) (- specified-guess pct-guess))))
           (loop for i from start below end
                 do (setf (aref result (- i start))
                          (cond ((aref pcts i) (pct-size i))
                                ((aref fixed i)
                                 (+ (aref mins i) (* share (- (aref maxs i) (aref mins i)))))
                                (t (aref mins i)))))))
        (t
         ;; percentage columns between their minimum and their percentage
         (let ((share (/ (- target min-guess) (- pct-guess min-guess))))
           (loop for i from start below end
                 do (setf (aref result (- i start))
                          (if (aref pcts i)
                              (+ (aref mins i) (* share (- (pct-size i) (aref mins i))))
                              (aref mins i))))))))
    result))

(defun column-specified-width (g i)
  "The width that the column box (or column group box) of column I gives."
  (flet ((width-of (box)
           (and box
                (let ((w (sref (box-style box) +width+)))
                  (and (or (floatp w) (pct-p w)) w)))))
    (or (width-of (aref (tg-col-box g) i))
        (width-of (aref (tg-colgroup-box g) i)))))

(defun ensure-column-constraints (g)
  "Compute the minimum, maximum and percentage widths of the columns
for automatic table layout."
  (unless (tg-col-min g)
    (let* ((ncols (tg-ncols g))
           (mins (make-array ncols :initial-element 0d0))
           (maxs (make-array ncols :initial-element nil))
           (pcts (make-array ncols :initial-element nil))
           (fixed (make-array ncols :initial-element nil))
           (spacing (tg-spacing-h g))
           (spanning '()))
      ;; column boxes
      (dotimes (i ncols)
        (let ((w (column-specified-width g i)))
          (cond ((floatp w) (setf (aref maxs i) (max 0d0 w) (aref fixed i) t))
                ((pct-p w)
                 (let ((p (coerce (pct-value w) 'double-float)))
                   (when (plusp p) (setf (aref pcts i) p)))))))
      ;; cells in one column
      (dolist (cell (tg-cells g))
        (if (> (tc-colspan cell) 1)
            (push cell spanning)
            (multiple-value-bind (min max pct cell-fixed) (cell-width-constraint g cell)
              (let ((i (tc-col cell)))
                (setf (aref mins i) (max (aref mins i) min))
                (cond ((null (aref maxs i)) (setf (aref maxs i) max))
                      ((eq (and (aref fixed i) t) (and cell-fixed t))
                       (setf (aref maxs i) (max (aref maxs i) max)))
                      ((aref fixed i))
                      (t (setf (aref maxs i) max)))
                (when cell-fixed (setf (aref fixed i) t))
                (when (and pct (or (null (aref pcts i)) (> pct (aref pcts i))))
                  (setf (aref pcts i) pct))))))
      (dotimes (i ncols)
        (setf (aref maxs i) (max (aref mins i) (or (aref maxs i) 0d0))))
      ;; cells that span columns, the narrowest spans first
      (dolist (cell (stable-sort (nreverse spanning) #'< :key #'tc-colspan))
        (multiple-value-bind (min max pct) (cell-width-constraint g cell)
          (let* ((start (tc-col cell))
                 (end (min ncols (+ start (tc-colspan cell))))
                 (gaps (* spacing (- end start 1)))
                 (min (max 0d0 (- min gaps)))
                 (max (max 0d0 (- max gaps))))
            (when pct
              ;; the percentage that the columns do not have yet goes to
              ;; those without one
              (let ((have 0d0) (total-max 0d0) (count 0))
                (loop for i from start below end
                      do (if (aref pcts i)
                             (incf have (aref pcts i))
                             (progn (incf total-max (aref maxs i)) (incf count))))
                (let ((surplus (- pct have)))
                  (when (and (plusp surplus) (plusp count))
                    (loop for i from start below end
                          do (unless (aref pcts i)
                               (let ((share (if (plusp total-max)
                                                (* surplus (/ (aref maxs i) total-max))
                                                (/ surplus count))))
                                 (when (plusp share) (setf (aref pcts i) share)))))))))
            (let ((sizes (distribute-columns min mins maxs pcts fixed start end)))
              (loop for i from start below end
                    do (setf (aref mins i) (max (aref mins i) (aref sizes (- i start)))
                             (aref maxs i) (max (aref maxs i) (aref mins i)))))
            (let ((sizes (distribute-columns max mins maxs pcts fixed start end)))
              (loop for i from start below end
                    do (setf (aref maxs i) (max (aref maxs i) (aref sizes (- i start)))))))))
      ;; percentages add up to 100 at most
      (let ((total 0d0))
        (dotimes (i ncols)
          (when (aref pcts i)
            (setf (aref pcts i) (min (aref pcts i) (max 0d0 (- 100d0 total))))
            (incf total (aref pcts i)))))
      (setf (tg-col-min g) mins (tg-col-max g) maxs (tg-col-pct g) pcts
            (tg-col-fixed g) fixed)))
  g)

(defun fixed-layout-p (box)
  (and (eq (sref (box-style box) +table-layout+) :fixed)
       (not (keywordp (sref (box-style box) +width+)))))

(defun ensure-fixed-widths (g)
  "For fixed table layout: the width of each column from the column boxes
and the cells of the first row: a number of px, a percentage (a PCT, or
(percentage . px to add)) or NIL."
  (or (tg-fixed-widths g)
      (let* ((ncols (tg-ncols g))
             (widths (make-array ncols :initial-element nil))
             (spacing (tg-spacing-h g)))
        (dotimes (i ncols)
          (setf (aref widths i) (column-specified-width g i)))
        (dolist (cell (tg-cells g))
          (when (zerop (tc-row cell))
            (let* ((style (box-style (tc-box cell)))
                   (w (sref style +width+))
                   (start (tc-col cell))
                   (end (min ncols (+ start (tc-colspan cell))))
                   (span (- end start)))
              (when (and (plusp span)
                         (loop for i from start below end always (null (aref widths i))))
                (cond ((floatp w)
                       (let* ((edges (cell-horizontal-edges g cell))
                              (outer (if (border-box-p style) (max w edges) (+ w edges)))
                              (each (max 0d0 (/ (- outer (* spacing (1- span))) span))))
                         (loop for i from start below end do (setf (aref widths i) each))))
                      ((and (pct-p w) (plusp (pct-value w)))
                       ;; a percentage is of the content box of the cell
                       (let ((each (cons (/ (pct-value w) span)
                                         (if (border-box-p style)
                                             0d0
                                             (/ (cell-horizontal-edges g cell) span)))))
                         (loop for i from start below end
                               do (setf (aref widths i) each)))))))))
        (setf (tg-fixed-widths g) widths))))

(defun fixed-column-widths (g assignable)
  (let* ((ncols (tg-ncols g))
         (specified (ensure-fixed-widths g))
         (widths (make-array ncols :initial-element 0d0))
         (used 0d0) (auto 0) (fixed-total 0d0) (pct-total 0d0))
    (dotimes (i ncols)
      (let ((w (aref specified i)))
        (cond ((floatp w) (setf (aref widths i) w) (incf used w) (incf fixed-total w))
              ((or (pct-p w) (consp w))
               (let ((size (if (consp w)
                               (+ (* assignable 0.01d0 (car w)) (cdr w))
                               (* assignable 0.01d0 (pct-value w)))))
                 (setf (aref widths i) size)
                 (incf used size) (incf pct-total size)))
              (t (incf auto)))))
    (let ((free (- assignable used)))
      (cond ((plusp auto)
             (let ((each (max 0d0 (/ free auto))))
               (dotimes (i ncols)
                 (unless (aref specified i) (setf (aref widths i) each)))))
            ((<= free 0))
            ((plusp fixed-total)
             (dotimes (i ncols)
               (when (floatp (aref specified i))
                 (incf (aref widths i) (* free (/ (aref widths i) fixed-total))))))
            ((plusp pct-total)
             (dotimes (i ncols)
               (incf (aref widths i) (* free (/ (aref widths i) pct-total)))))))
    widths))

(defun table-spacing-total (g)
  (if (plusp (tg-ncols g))
      (* (tg-spacing-h g) (1+ (tg-ncols g)))
      0d0))

(defun table-grid-min-max (g &optional for-layout)
  "Minimum and maximum width of the grid: the columns and the spacing
between and around them.  FOR-LAYOUT: the table itself is being sized;
then percentage widths of the columns make the maximum larger."
  (let ((ncols (tg-ncols g))
        (spacing (table-spacing-total g)))
    (ensure-column-constraints g)
    (let ((mins (tg-col-min g)) (maxs (tg-col-max g)) (pcts (tg-col-pct g))
          (min 0d0) (max 0d0))
      (dotimes (i ncols)
        (incf min (aref mins i))
        (incf max (aref maxs i)))
      (when for-layout
        (let ((pct-max 0d0) (total-pct 0d0) (other 0d0))
          (dotimes (i ncols)
            (let ((p (aref pcts i)))
              (cond ((and p (plusp p))
                     (incf total-pct p)
                     (setf pct-max (max pct-max (/ (* 100d0 (aref maxs i)) p))))
                    (t (incf other (aref maxs i))))))
          (when (plusp other)
            (setf pct-max (if (< total-pct 99.99d0)
                              (max pct-max (/ (* 100d0 other) (- 100d0 total-pct)))
                              1d7)))
          (setf max (max max pct-max))))
      (when (fixed-layout-p (tg-box g))
        (let ((fixed-min 0d0))
          (loop for w across (ensure-fixed-widths g)
                do (when (floatp w) (incf fixed-min w)))
          (setf min fixed-min
                max (max max min))))
      (values (+ min spacing) (+ max spacing)))))

(defun table-caption-min-width (g)
  (let ((width 0d0))
    (dolist (caption (tg-top-captions g))
      (setf width (max width (outer-intrinsic-width caption :min))))
    (dolist (caption (tg-bottom-captions g))
      (setf width (max width (outer-intrinsic-width caption :min))))
    width))

(defun table-intrinsic-widths (box)
  "Min-content and max-content widths of the content box of the table BOX."
  (let* ((g (ensure-table-grid box))
         (style-edges (horizontal-padding-border (box-style box)))
         (edges (if (tg-collapsed g) (+ (tg-bl g) (tg-br g)) style-edges))
         (captions (table-caption-min-width g)))
    ;; percentages of the columns make the table wider, except inside a
    ;; table cell
    (multiple-value-bind (min max)
        (table-grid-min-max g (do ((b (box-parent box) (box-parent b)))
                                  ((null b) t)
                                (when (eq (box-kind b) :table-cell) (return nil))))
      ;; the callers add the padding and border of the style
      (values (max 0d0 (- (max (+ min edges) captions) style-edges))
              (max 0d0 (- (max (+ max edges) captions) style-edges))))))

(defun table-used-width (g box available cb-width)
  "The width of the border box of the table BOX, whose edges are set,
when AVAILABLE px are free for it in a containing block CB-WIDTH wide."
  (let* ((style (box-style box))
         (edges (horizontal-edges box))
         (width-value (sref style +width+))
         (specified (and (not (keywordp width-value))
                         (content-size width-value cb-width edges style)))
         (captions (table-caption-min-width g)))
    (multiple-value-bind (min max) (table-grid-min-max g (null specified))
      (let* ((min (max (+ min edges) captions))
             (max (max (+ max edges) captions))
             (width (if specified
                        (+ specified edges)
                        (min max (max 0d0 available)))))
        ;; min-width and max-width; never narrower than the content
        (setf width (+ (clamp-width box (max 0d0 (- width edges)) cb-width) edges))
        (max min width)))))

;;; ---- layout

(defun table-set-edges (g box cb-width)
  (resolve-edges box cb-width)
  (when (tg-collapsed g)
    (setf (box-padding-top box) 0d0 (box-padding-right box) 0d0
          (box-padding-bottom box) 0d0 (box-padding-left box) 0d0
          (box-border-top box) (tg-bt g) (box-border-right box) (tg-br g)
          (box-border-bottom box) (tg-bb g) (box-border-left box) (tg-bl g))))

(defun layout-table-box (box cb-width cb-height fctx bfc-x bfc-y)
  "Lay out the table BOX (kind :table or :inline-table).  Same contract as
LAYOUT-BLOCK: sets the size, margins and x of BOX (x relative to the
containing block's content box); returns the clearance.  With FCTX NIL
(a float, an inline-table, an absolutely positioned table) CB-WIDTH is
the available width."
  (let ((g (ensure-table-grid box))
        (style (box-style box))
        (in-flow (and (eq (box-kind box) :table) (not (out-of-flow-p box))))
        (shift 0d0)
        (float-shift 0d0)
        (margin-basis cb-width))
    (table-set-edges g box cb-width)
    (let* ((margins (+ (box-margin-left box) (box-margin-right box)))
           (width (table-used-width g box (- cb-width margins) cb-width)))
      ;; beside floats: where the table fits
      (when (and fctx (or (fc-left fctx) (fc-right fctx)))
        (let ((y bfc-y) (left bfc-x) (right (+ bfc-x cb-width)))
          (loop
            (multiple-value-bind (l r) (float-edges fctx y 1d0 left right)
              (let* ((free (and (= l left) (= r right)))
                     (space (- r l))
                     (w (if free width (table-used-width g box (- space margins) cb-width)))
                     (next (and (not free) (next-float-bottom fctx y))))
                (when (or free (<= (+ w margins) (+ space 0.01d0))
                          (null next) (<= next y))
                  (setf width w
                        shift (- y bfc-y))
                  (unless free
                    (setf float-shift (- l left)
                          margin-basis space))
                  (return))
                (setf y next))))))
      (setf (box-width box) width)
      (when in-flow
        (distribute-auto-margins box (- width (horizontal-edges box)) margin-basis
                                 (eq (sref style +margin-left+) :auto)
                                 (eq (sref style +margin-right+) :auto)))
      (setf (getf (box-plist box) :float-shift) (if (zerop float-shift) nil float-shift))
      (setf (box-x box) (+ (box-margin-left box) float-shift))
      (layout-table-grid g box cb-height))
    shift))

(defun cell-vertical-align (box)
  (let ((v (sref (box-style box) +vertical-align+)))
    (case v
      ((:top :middle :bottom) v)
      (t :baseline))))

(defun layout-table-cell (g cell width basis)
  "Lay out the contents of CELL in a border box WIDTH wide.  BASIS: what
percentages of its padding refer to."
  (let ((box (tc-box cell)))
    (resolve-edges box basis)
    (setf (box-margin-top box) 0d0 (box-margin-right box) 0d0
          (box-margin-bottom box) 0d0 (box-margin-left box) 0d0)
    (when (tg-collapsed g)
      (setf (box-border-top box) (tc-bt cell) (box-border-right box) (tc-br cell)
            (box-border-bottom box) (tc-bb cell) (box-border-left box) (tc-bl cell)))
    (setf (box-width box) width)
    (let* ((fctx (make-float-context))
           (content-width (max 0d0 (box-content-width box)))
           (content-height (layout-block-contents box content-width nil fctx
                                                  (box-content-x box) (box-content-y box)))
           (content-height (max content-height
                                (- (floats-bottom fctx) (box-content-y box)))))
      (setf (box-height box) (+ content-height (vertical-edges box))
            (box-scroll-height box) content-height)
      (let ((first-line (first-line-of box)))
        (setf (tc-baseline cell)
              (if first-line
                  (car first-line)
                  (+ (box-content-y box) content-height)))))
    cell))

(defun shift-cell-contents (box dy)
  "Move everything inside the cell BOX down by DY."
  (unless (zerop dy)
    (dolist (line (box-lines box))
      (incf (line-y line) dy)
      (incf (line-baseline line) dy)
      (dolist (f (line-fragments line))
        (incf (frag-y f) dy)
        (incf (frag-baseline f) dy)))
    (labels ((walk (b)
               (dolist (c (box-children b))
                 (case (box-kind c)
                   ((:text :br))
                   (:inline (walk c))
                   (t
                    (incf (box-y c) dy)
                    (when (getf (box-plist c) :static-y)
                      (incf (getf (box-plist c) :static-y) dy)))))))
      (walk box))
    (when (box-baseline box)
      (incf (box-baseline box) dy))))

(defun grow-rows (heights start end extra weights-p &optional last-when-empty)
  "Add EXTRA px to the rows START..END of HEIGHTS, to those for which
WEIGHTS-P is true (all when there is none), in proportion to their heights.
When they all have no height they get equal shares, or with
LAST-WHEN-EMPTY the last one gets it all."
  (when (and (plusp extra) (< start end))
    (let ((total 0d0) (count 0))
      (loop for r from start below end
            do (when (funcall weights-p r)
                 (incf total (aref heights r))
                 (incf count)))
      (when (zerop count)
        (setf weights-p (constantly t))
        (loop for r from start below end
              do (incf total (aref heights r))
                 (incf count)))
      (if (and last-when-empty (not (plusp total)))
          (incf (aref heights (1- end)) extra)
          (loop for r from start below end
                do (when (funcall weights-p r)
                     (incf (aref heights r)
                           (if (plusp total)
                               (* extra (/ (aref heights r) total))
                               (/ extra count)))))))))

(defun layout-table-caption (caption table-width)
  (resolve-edges caption table-width)
  (let* ((style (box-style caption))
         (edges (horizontal-edges caption))
         (width-value (sref style +width+))
         (width (or (and (not (keywordp width-value))
                         (content-size width-value table-width edges style))
                    (max 0d0 (- table-width edges (box-margin-left caption)
                                (box-margin-right caption))))))
    (setf width (max (clamp-width caption width table-width) (min-content-width caption)))
    (setf (box-width caption) (+ width edges))
    (finish-independent-block caption width nil)
    caption))

(defun layout-table-grid (g box cb-height)
  "Lay out the rows, cells and captions of the table BOX, whose width and
edges are set; set its height."
  (let* ((style (box-style box))
         (ncols (tg-ncols g)) (nrows (tg-nrows g))
         (sh (tg-spacing-h g))
         ;; a table without columns has no spacing
         (sv (if (plusp ncols) (tg-spacing-v g) 0d0))
         (width (box-width box))
         (content-width (max 0d0 (- width (horizontal-edges box))))
         (assignable (max 0d0 (- content-width (table-spacing-total g))))
         (col-w (cond ((fixed-layout-p box) (fixed-column-widths g assignable))
                      (t (ensure-column-constraints g)
                         (distribute-columns assignable (tg-col-min g) (tg-col-max g)
                                             (tg-col-pct g) (tg-col-fixed g) 0 ncols))))
         (col-x (make-array ncols :initial-element 0d0))
         (row-h (make-array nrows :initial-element 0d0))
         (row-y (make-array nrows :initial-element 0d0))
         (row-ascent (make-array nrows :initial-element nil))
         (row-auto (make-array nrows :initial-element t))
         (rows (tg-rows g))
         (table-height (let ((h (specified-height box cb-height)))
                         (and h (clamp-height box h cb-height))))
         (first-row-bottom nil)
         (row-pct (make-array nrows :initial-element nil))
         (spanning '()))
    ;; columns
    (let ((x (+ (box-content-x box) sh)))
      (dotimes (i ncols)
        (setf (aref col-x i) x)
        (incf x (+ (aref col-w i) sh))))
    (flet ((span-width (start span)
             (let ((last (min (1- ncols) (+ start span -1))))
               (- (+ (aref col-x last) (aref col-w last)) (aref col-x start)))))
      ;; cells and the heights that the rows need
      (let ((descents (make-array nrows :initial-element 0d0)))
        (dolist (cell (tg-cells g))
          (let ((cbox (tc-box cell))
                (r (tc-row cell)))
            (layout-table-cell g cell (span-width (tc-col cell) (tc-colspan cell))
                               content-width)
            (let* ((height-value (sref (box-style cbox) +height+))
                   (specified (and (floatp height-value)
                                   (specified-height cbox table-height)))
                   (height (max (box-height cbox)
                                (cond ((null specified) 0d0)
                                      ;; quirk: the height of a cell is that
                                      ;; of its border box
                                      ((and *quirks* (not (border-box-p (box-style cbox))))
                                       specified)
                                      (t (+ specified (vertical-edges cbox))))))
                   (baseline-p (eq (cell-vertical-align cbox) :baseline)))
              (setf (tc-height cell) height)
              (when (and specified (= (tc-rowspan cell) 1))
                (setf (aref row-auto r) nil))
              (when (and (pct-p height-value) (= (tc-rowspan cell) 1))
                (setf (aref row-pct r) (max (or (aref row-pct r) 0d0)
                                            (coerce (pct-value height-value) 'double-float))))
              (when (zerop r)
                (setf first-row-bottom
                      (min (or first-row-bottom 1d9)
                           (+ (box-padding-bottom cbox) (box-border-bottom cbox)))))
              (when baseline-p
                (setf (aref row-ascent r)
                      (max (or (aref row-ascent r) 0d0) (tc-baseline cell))))
              (cond ((> (tc-rowspan cell) 1) (push cell spanning))
                    (baseline-p
                     (setf (aref descents r)
                           (max (aref descents r) (- height (tc-baseline cell)))))
                    (t (setf (aref row-h r) (max (aref row-h r) height)))))))
        (dotimes (r nrows)
          (when (aref row-ascent r)
            (setf (aref row-h r)
                  (max (aref row-h r) (+ (aref row-ascent r) (aref descents r)))))
          ;; the height of the row itself
          (let* ((row (aref rows r))
                 (value (and (box-style row) (sref (box-style row) +height+))))
            (cond ((floatp value)
                   (setf (aref row-auto r) nil
                         (aref row-h r) (max (aref row-h r) value)))
                  ((pct-p value)
                   (setf (aref row-pct r) (coerce (pct-value value) 'double-float)))))
          ;; a percentage is of the height of the table without the
          ;; spacing around the rows
          (when (and table-height (aref row-pct r))
            (setf (aref row-auto r) nil
                  (aref row-h r) (max (aref row-h r)
                                      (* 0.01d0 (min 100d0 (aref row-pct r))
                                         (max 0d0 (- table-height (* 2 sv)))))))))
      ;; cells that span rows
      (dolist (cell (stable-sort (nreverse spanning) #'< :key #'tc-rowspan))
        (let* ((start (tc-row cell))
               (end (+ start (tc-rowspan cell)))
               (have (* sv (- end start 1))))
          (loop for r from start below end do (incf have (aref row-h r)))
          (when (> (tc-height cell) have)
            (grow-rows row-h start end (- (tc-height cell) have)
                       (lambda (r) (aref row-auto r)) t))))
      ;; the height of the table
      (when (and table-height (plusp nrows))
        (let ((have (* sv (1+ nrows))))
          (dotimes (r nrows) (incf have (aref row-h r)))
          (when (> table-height have)
            ;; the rows of the bodies grow, those without a height first
            (let* ((sections (tg-row-section g))
                   (body-p (lambda (r)
                             (not (member (sref (box-style (aref sections r)) +display+)
                                          '(:table-header-group :table-footer-group)))))
                   (bodies (loop for r from 0 below nrows thereis (funcall body-p r)))
                   (auto (loop for r from 0 below nrows
                               thereis (and (or (not bodies) (funcall body-p r))
                                            (aref row-auto r)))))
              (grow-rows row-h 0 nrows (- table-height have)
                         (lambda (r)
                           (and (or (not bodies) (funcall body-p r))
                                (or (not auto) (aref row-auto r)))))))))
      ;; captions above
      (let ((y 0d0) (grid-top 0d0) (grid-height 0d0))
        (flet ((place-captions (captions)
                 (dolist (caption captions)
                   (layout-table-caption caption width)
                   (setf (box-x caption) (box-margin-left caption)
                         (box-y caption) (+ y (box-margin-top caption)))
                   (incf y (+ (box-margin-top caption) (box-height caption)
                              (box-margin-bottom caption))))))
          (place-captions (tg-top-captions g))
          (setf grid-top y)
          ;; rows
          (incf y (box-content-y box))
          (when (plusp nrows) (incf y sv))
          (dotimes (r nrows)
            (setf (aref row-y r) y)
            (incf y (+ (aref row-h r) sv)))
          (incf y (+ (box-padding-bottom box) (box-border-bottom box)))
          (setf grid-height (- y grid-top))
          (when table-height
            (let ((wanted (+ table-height (vertical-edges box))))
              (when (> wanted grid-height)
                (incf y (- wanted grid-height))
                (setf grid-height wanted))))
          (place-captions (tg-bottom-captions g)))
        (setf (box-height box) y
              (box-scroll-height box) y)
        (if (or (tg-top-captions g) (tg-bottom-captions g))
            (setf (getf (box-plist box) :grid-top) grid-top
                  (getf (box-plist box) :grid-height) grid-height)
            (setf (getf (box-plist box) :grid-top) nil
                  (getf (box-plist box) :grid-height) nil))
        ;; cells: their final height and the alignment of their contents
        (dolist (cell (tg-cells g))
          (let* ((cbox (tc-box cell))
                 (r (tc-row cell))
                 (last (+ r (tc-rowspan cell) -1))
                 (height (- (+ (aref row-y last) (aref row-h last)) (aref row-y r)))
                 (extra (- height (box-height cbox)))
                 (offset (ecase (cell-vertical-align cbox)
                           (:top 0d0)
                           (:middle (* 0.5d0 extra))
                           (:bottom extra)
                           (:baseline (- (or (aref row-ascent r) 0d0) (tc-baseline cell))))))
            (setf offset (max 0d0 (min offset extra)))
            (when (plusp extra)
              (incf (box-padding-top cbox) offset)
              (incf (box-padding-bottom cbox) (- extra offset))
              (shift-cell-contents cbox offset))
            (setf (box-height cbox) (max height (box-height cbox)))
            (incf (tc-baseline cell) offset)
            (setf (box-x cbox) (- (aref col-x (tc-col cell))
                                  (if (plusp ncols) (aref col-x 0) 0d0))
                  (box-y cbox) 0d0)))
        ;; row groups and rows
        (let* ((left (if (plusp ncols) (aref col-x 0) (box-content-x box)))
               (row-width (if (plusp ncols)
                              (- (+ (aref col-x (1- ncols)) (aref col-w (1- ncols))) left)
                              0d0))
               (r 0)
               (cursor (+ grid-top (box-content-y box) sv)))
          (dolist (section (tg-sections g))
            (clear-edges section)
            (let ((first r) (count 0))
              (dolist (row (box-children section))
                (when (eq (box-kind row) :table-row) (incf count)))
              (let* ((top (if (plusp count) (aref row-y first) (- cursor sv)))
                     (bottom (if (plusp count)
                                 (+ (aref row-y (+ first count -1))
                                    (aref row-h (+ first count -1)))
                                 top)))
                (setf (box-x section) left
                      (box-y section) top
                      (box-width section) row-width
                      (box-height section) (- bottom top))
                (dolist (row (box-children section))
                  (when (eq (box-kind row) :table-row)
                    (clear-edges row)
                    (setf (box-x row) 0d0
                          (box-y row) (- (aref row-y r) top)
                          (box-width row) row-width
                          (box-height row) (aref row-h r))
                    (incf r)))
                (when (plusp count)
                  (setf cursor (+ bottom sv))))))
          ;; column boxes
          (let ((top (if (plusp nrows) (aref row-y 0) cursor))
                (bottom (if (plusp nrows)
                            (+ (aref row-y (1- nrows)) (aref row-h (1- nrows)))
                            cursor)))
            (dolist (entry (tg-columns g))
              (destructuring-bind (cbox start span) entry
                (clear-edges cbox)
                (let ((parent (box-parent cbox)))
                  (if (and (plusp span) (< start ncols))
                      (setf (box-x cbox) (aref col-x start)
                            (box-y cbox) top
                            (box-width cbox) (span-width start span)
                            (box-height cbox) (- bottom top))
                      (setf (box-x cbox) left (box-y cbox) top
                            (box-width cbox) 0d0 (box-height cbox) (- bottom top)))
                  ;; a column in a column group is relative to the group
                  ;; (the group is positioned after its columns)
                  (when (and parent (eq (box-kind parent) :table-column-group))
                    (setf (getf (box-plist cbox) :in-group) parent)))))
            ;; right to left: the first column is on the right
            (when (eq (sref style +direction+) :rtl)
              (dolist (cell (tg-cells g))
                (let ((cbox (tc-box cell)))
                  (setf (box-x cbox) (- row-width (box-x cbox) (box-width cbox)))))
              (dolist (entry (tg-columns g))
                (let ((cbox (first entry)))
                  (setf (box-x cbox) (- (+ left left row-width) (box-x cbox)
                                        (box-width cbox))))))
            (dolist (entry (tg-columns g))
              (let* ((cbox (first entry))
                     (group (getf (box-plist cbox) :in-group)))
                (when group
                  (decf (box-x cbox) (box-x group))
                  (decf (box-y cbox) (box-y group)))))))
        ;; the baseline of the table: that of its first row
        (setf (box-baseline box)
              (and (plusp nrows)
                   (+ (aref row-y 0)
                      ;; without cells aligned at their baseline: the
                      ;; lowest bottom content edge
                      (or (aref row-ascent 0)
                          (- (aref row-h 0) (or first-row-bottom 0d0))))))
        ;; collapsed borders, for painting
        (setf (getf (box-plist box) :collapsed-borders)
              (and (tg-collapsed g)
                   (let ((segments (collapsed-border-segments g col-x col-w row-y row-h)))
                     (when (and (eq (sref style +direction+) :rtl) (plusp ncols))
                       ;; (mirrored, as the columns are)
                       (let ((sum (+ (aref col-x 0) (aref col-x (1- ncols))
                                     (aref col-w (1- ncols)))))
                         (dolist (segment segments)
                           (setf (first segment) (- sum (first segment) (third segment))))))
                     segments)))
        (when (tg-collapsed g)
          (dolist (cell (tg-cells g))
            (setf (getf (box-plist (tc-box cell)) :collapsed-border) t)))))
    (when (eq (sref style +display+) :list-item)
      (place-outside-marker box))
    box))
