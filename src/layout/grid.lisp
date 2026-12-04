;;;; Grid layout (CSS Grid Layout Module Level 1): the explicit and
;;;; implicit grid, placement, the track sizing algorithm, alignment.

(defpackage :clairn/layout/grid
  (:use :cl :clairn.util)
  (:import-from :clairn/layout/box #:box #:box-baseline #:box-border-bottom #:box-border-left
                #:box-border-right #:box-border-top #:box-children #:box-content-x #:box-content-y
                #:box-height #:box-kind #:box-lines #:box-margin-bottom #:box-margin-left
                #:box-margin-right #:box-margin-top #:box-padding-bottom #:box-padding-left
                #:box-padding-right #:box-padding-top #:box-plist #:box-style #:box-width #:box-x
                #:box-y #:line #:sref)
  (:import-from :clairn/layout/sizing #:absolutely-positioned-p #:border-box-p #:clamp-height
                #:content-box-width #:horizontal-edges #:layout-unit #:resolve-edges
                #:vertical-edges)
  (:import-from :clairn/layout/intrinsic #:*grid-intrinsic-widths* #:clamp-width #:edge-sum
                #:horizontal-margins #:horizontal-padding-border #:intrinsic-keyword-width
                #:layout-replaced-block #:outer-intrinsic-width #:width-content-size)
  (:import-from :clairn/layout/block #:*layout-grid-box* #:box-first-baseline #:ic-measures
                #:ic-valid #:note-positioned #:repeat #:scroll-container-p #:shrink-to-fit-width)
  (:import-from :clairn/layout/flex #:auto-margin-p #:clamp-range #:distribute-space #:gap-px
                #:layout-container-box #:layout-item #:measure-item #:percentish-p #:replaced-box-p
                #:same-size-p)
  (:import-from :clairn/css #:+align-content+ #:+align-items+ #:+align-self+ #:+aspect-ratio+
                #:+border-left-width+ #:+border-right-width+ #:+column-gap+ #:+direction+
                #:+grid-auto-columns+ #:+grid-auto-flow+ #:+grid-auto-rows+ #:+grid-column-end+
                #:+grid-column-start+ #:+grid-row-end+ #:+grid-row-start+ #:+grid-template-areas+
                #:+grid-template-columns+ #:+grid-template-rows+ #:+height+ #:+justify-content+
                #:+justify-items+ #:+justify-self+ #:+margin-bottom+ #:+margin-left+
                #:+margin-right+ #:+margin-top+ #:+min-height+ #:+min-width+ #:+order+
                #:+overflow-y+ #:+padding-left+ #:+padding-right+ #:+row-gap+ #:+width+
                #:aspect-ratio-number #:resolve-lp))
(in-package :clairn/layout/grid)

(defstruct (grid-track (:conc-name gt-))
  (min :auto)                ; min track sizing function: px, :auto, :min-content, :max-content
  (max :auto)                ; max: px, :auto, :min-content, :max-content, :fr
  (factor 0d0)               ; of a flexible track
  (fit nil)                  ; the limit of fit-content()
  (base 0d0)
  (limit nil)                ; growth limit; NIL: infinite
  (growable nil)             ; infinitely growable
  (collapsed nil)            ; an empty auto-fit track
  (pos 0d0))

(defstruct (grid-item (:conc-name gi-))
  box style
  (col nil) (col-span 1)     ; first track and number of tracks; COL NIL: auto
  (row nil) (row-span 1)
  (ml 0d0) (mr 0d0) (mt 0d0) (mb 0d0)
  (width 0d0)                ; of the border box, once the columns are sized
  (area-width 0d0)
  ;; added to its contributions at the start and the end: the edges of
  ;; the subgrids it is in, or the differences of their gaps
  (extra-start 0d0) (extra-end 0d0))

(defstruct grid
  (items '())
  (cols #()) (rows #())
  (col-gap 0d0) (row-gap 0d0))

;;; ---- the explicit grid

(defun track-names-p (entry) (and (consp entry) (eq (car entry) :names)))
(defun track-repeat-p (entry) (and (consp entry) (eq (car entry) :repeat)))

(defun track-length (value available)
  "The px of a track size that is a length or a percentage of AVAILABLE; else NIL."
  (cond ((keywordp value) nil)
        ((consp value) nil)
        (t (resolve-lp value available nil))))

(defun track-fixed-size (spec available)
  "The definite size of the track SPEC for counting repetitions, or NIL."
  (cond ((and (consp spec) (eq (car spec) :minmax))
         (let ((a (track-length (second spec) available))
               (b (track-length (third spec) available)))
           (cond ((and a b) (max a b)) (b b) (a a) (t nil))))
        (t (track-length spec available))))

(defun grid-expand-template (template available gap)
  "The tracks of a grid-template-columns/rows value with repeat(auto-fill)
expanded for AVAILABLE space.  Returns the list of track sizes, an alist
of line names to line indices (0 is the first line), and the range of
auto-fit tracks (start and end index, or NIL)."
  (if (not (consp template))
      (values '() '() nil nil)
      (let ((fixed-sum 0d0) (fixed-count 0) (repeat nil) (reps 1))
        (dolist (entry template)
          (cond ((track-names-p entry))
                ((track-repeat-p entry) (setf repeat entry))
                (t (incf fixed-count)
                   (incf fixed-sum (or (track-fixed-size entry available) 0d0)))))
        (when (and repeat available)
          (let* ((tracks (remove-if #'track-names-p (cddr repeat)))
                 (k (length tracks))
                 (size (let ((s 0d0))
                         (dolist (tr tracks s)
                           (incf s (or (track-fixed-size tr available) 0d0)))))
                 (per (+ size (* k gap)))
                 (space (- (+ available gap) fixed-sum (* fixed-count gap))))
            (when (and (plusp k) (plusp per))
              (setf reps (max 1 (min 500 (floor (+ space 0.01d0) per)))))))
        (let ((specs '()) (names '()) (n 0) (fit-start nil) (fit-end nil))
          (dolist (entry template)
            (cond ((track-names-p entry)
                   (dolist (name (cdr entry)) (push (cons name n) names)))
                  ((track-repeat-p entry)
                   (when (eq (second entry) :auto-fit) (setf fit-start n))
                   (dotimes (i reps)
                     (dolist (sub (cddr entry))
                       (cond ((track-names-p sub)
                              (dolist (name (cdr sub)) (push (cons name n) names)))
                             (t (push sub specs) (incf n)))))
                   (when (eq (second entry) :auto-fit) (setf fit-end n)))
                  (t (push entry specs) (incf n))))
          (values (nreverse specs) (nreverse names) fit-start fit-end)))))

(defun grid-areas (style)
  "The named areas of STYLE: a list of (name row col row-end col-end), and
the numbers of rows and columns of the template."
  (let ((rows (sref style +grid-template-areas+))
        (areas '()) (ncols 0) (r 0))
    (when (consp rows)
      (dolist (row rows)
        (let ((c 0))
          (dolist (name row)
            (unless (char= (char name 0) #\.)
              (let ((area (assoc name areas :test #'string=)))
                (cond (area
                       (let ((rect (cdr area)))
                         (setf (first rect) (min (first rect) r)
                               (second rect) (min (second rect) c)
                               (third rect) (max (third rect) (1+ r))
                               (fourth rect) (max (fourth rect) (1+ c)))))
                      (t (push (list name r c (1+ r) (1+ c)) areas)))))
            (incf c))
          (setf ncols (max ncols c)))
        (incf r)))
    (values areas r ncols)))

(defun grid-named-line (name side names areas column)
  "The index of the line called NAME (SIDE: :start or :end) among the
line NAMES and the edges of AREAS; COLUMN: of the column axis.  Or NIL."
  (flet ((area-edge (area-name which)
           (let ((area (assoc area-name areas :test #'string=)))
             (and area
                  (if (eq which :start)
                      (if column (third area) (second area))
                      (if column (fifth area) (fourth area)))))))
    (or (area-edge name side)
        (cdr (assoc (concat name (if (eq side :start) "-start" "-end")) names
                    :test #'string=))
        (cdr (assoc name names :test #'string=))
        (and (string-suffix-p "-start" name)
             (area-edge (subseq name 0 (- (length name) 6)) :start))
        (and (string-suffix-p "-end" name)
             (area-edge (subseq name 0 (- (length name) 4)) :end)))))

(defun grid-resolve-line (start end explicit-count names areas column)
  "The placement that the grid-*-start and grid-*-end values START and END
give in one axis: the index of the first track (NIL: automatic) and the
span.  Indices are relative to the explicit grid and may be negative."
  (flet ((line (v side)
           (cond ((integerp v)
                  (max -1000 (min 1000 (if (plusp v) (1- v) (+ explicit-count 1 v)))))
                 ((and (consp v) (eq (car v) :name))
                  (grid-named-line (second v) side names areas column))
                 (t nil)))
         (span (v)
           (and (consp v) (eq (car v) :span) (realp (second v))
                (max 1 (min 1000 (round (second v)))))))
    (let ((s (line start :start)) (e (line end :end))
          (ss (span start)) (es (span end)))
      (cond ((and s e)
             (cond ((< s e) (values s (- e s)))
                   ((> s e) (values e (- s e)))
                   (t (values s 1))))
            (s (values s (or es 1)))
            (e (let ((n (or ss 1))) (values (- e n) n)))
            (t (values nil (or ss es 1)))))))

;;; ---- placement

(defun grid-auto-place (items min-columns dense)
  "Section 8.5 for grid-auto-flow: row.  The items of ITEMS that have no
row or column get one; returns the number of columns."
  (let ((occupied (make-hash-table))
        (ncols min-columns))
    (labels ((key (r c) (+ (* r 1024) (min c 1023)))
             (free-p (r c row-span col-span)
               (loop for i from r below (+ r row-span)
                     always (loop for j from c below (+ c col-span)
                                  never (gethash (key i j) occupied))))
             (mark (gi)
               (loop for i from (gi-row gi) below (+ (gi-row gi) (gi-row-span gi))
                     do (loop for j from (gi-col gi) below (+ (gi-col gi) (gi-col-span gi))
                              do (setf (gethash (key i j) occupied) t)))))
      (dolist (gi items)
        (when (and (gi-row gi) (gi-col gi)) (mark gi)))
      ;; items locked to a row
      (let ((cursors (make-hash-table)))
        (dolist (gi items)
          (when (and (gi-row gi) (null (gi-col gi)))
            (let ((c (if dense 0 (gethash (gi-row gi) cursors 0))))
              (loop until (or (free-p (gi-row gi) c (gi-row-span gi) (gi-col-span gi))
                              (> c 1000))
                    do (incf c))
              (setf (gi-col gi) c)
              (mark gi)
              (setf (gethash (gi-row gi) cursors) (+ c (gi-col-span gi)))))))
      (dolist (gi items)
        (setf ncols (max ncols (gi-col-span gi)
                         (if (gi-col gi) (+ (gi-col gi) (gi-col-span gi)) 0))))
      ;; the others, with a cursor
      (let ((r 0) (c 0))
        (dolist (gi items)
          (unless (gi-row gi)
            (when dense (setf r 0 c 0))
            (cond ((gi-col gi)
                   (when (and (not dense) (< (gi-col gi) c)) (incf r))
                   (setf c (gi-col gi))
                   (loop until (free-p r c (gi-row-span gi) (gi-col-span gi))
                         do (incf r))
                   (setf (gi-row gi) r))
                  (t
                   (loop
                     (cond ((> (+ c (gi-col-span gi)) ncols) (incf r) (setf c 0))
                           ((free-p r c (gi-row-span gi) (gi-col-span gi)) (return))
                           (t (incf c))))
                   (setf (gi-row gi) r (gi-col gi) c)))
            (mark gi))))
      ncols)))

(defun grid-make-track (spec available)
  (flet ((size (v min-p)
           (cond ((member v '(:auto :min-content :max-content)) v)
                 ((and (consp v) (eq (car v) :fr)) (if min-p :auto :fr))
                 (t (or (track-length v available) :auto)))))
    (cond ((and (consp spec) (eq (car spec) :fr))
           (make-grid-track :min :auto :max :fr
                            :factor (coerce (max 0 (second spec)) 'double-float)))
          ((and (consp spec) (eq (car spec) :minmax))
           (let ((max (size (third spec) nil)))
             (make-grid-track :min (size (second spec) t) :max max
                              :factor (if (eq max :fr)
                                          (coerce (max 0 (second (third spec))) 'double-float)
                                          0d0))))
          ((and (consp spec) (eq (car spec) :fit-content))
           (make-grid-track :min :auto :max :max-content
                            :fit (or (track-length (second spec) available) 1d12)))
          (t (let ((s (size spec nil)))
               (make-grid-track :min s :max s))))))

(defun grid-make-tracks (count explicit offset auto-specs available)
  "A vector of COUNT tracks: those of the list EXPLICIT start at index
OFFSET; the others are implicit and take their sizes from AUTO-SPECS."
  (let* ((tracks (make-array count))
         (auto (if (consp auto-specs) (remove-if #'track-names-p auto-specs) '(:auto)))
         (auto (or auto '(:auto)))
         (n-auto (length auto))
         (n-explicit (length explicit)))
    (dotimes (i count tracks)
      (setf (svref tracks i)
            (grid-make-track
             (cond ((< i offset)
                    (nth (- n-auto 1 (mod (- offset 1 i) n-auto)) auto))
                   ((< i (+ offset n-explicit)) (nth (- i offset) explicit))
                   (t (nth (mod (- i offset n-explicit) n-auto) auto)))
             available)))))

(defun build-grid (box content-width definite-height &optional (note t))
  "The grid of the grid container BOX with its items placed; the tracks
are not sized yet.  CONTENT-WIDTH and DEFINITE-HEIGHT may be NIL.  NOTE:
the absolutely positioned children are noted for layout."
  (let* ((style (box-style box))
         (sub-cols (subgrid-info box t))
         (sub-rows (subgrid-info box nil))
         ;; a subgrid takes the gaps of its parent unless it has its own
         (col-gap (if (and sub-cols (keywordp (sref style +column-gap+)))
                      (third sub-cols)
                      (gap-px (sref style +column-gap+) content-width)))
         (row-gap (if (and sub-rows (keywordp (sref style +row-gap+)))
                      (third sub-rows)
                      (gap-px (sref style +row-gap+) definite-height)))
         (flow (sref style +grid-auto-flow+))
         (column-flow (member flow '(:column :column-dense)))
         (dense (member flow '(:row-dense :column-dense)))
         (items '()))
    (multiple-value-bind (areas area-rows area-cols) (grid-areas style)
      (multiple-value-bind (col-specs col-names col-fit-start col-fit-end)
          (grid-template-tracks (sref style +grid-template-columns+) sub-cols
                                content-width col-gap)
        (multiple-value-bind (row-specs row-names row-fit-start row-fit-end)
            (grid-template-tracks (sref style +grid-template-rows+) sub-rows
                                  definite-height row-gap)
          (let ((explicit-cols (if sub-cols (length col-specs) (max (length col-specs) area-cols)))
                (explicit-rows (if sub-rows (length row-specs) (max (length row-specs) area-rows)))
                (col-offset 0) (row-offset 0))
            ;; the items and what their styles say about their places
            (dolist (child (box-children box))
              (cond
                ((eq (box-kind child) :marker))
                ((absolutely-positioned-p child)
                 ;; the static position: the padding edge of the container
                 (when note
                   (note-positioned child (box-border-left box) (box-border-top box))))
                (t
                 (let* ((s (box-style child))
                        (gi (make-grid-item :box child :style s)))
                   (multiple-value-bind (col span)
                       (grid-resolve-line (sref s +grid-column-start+) (sref s +grid-column-end+)
                                          explicit-cols col-names areas t)
                     (setf (gi-col gi) col (gi-col-span gi) span))
                   (multiple-value-bind (row span)
                       (grid-resolve-line (sref s +grid-row-start+) (sref s +grid-row-end+)
                                          explicit-rows row-names areas nil)
                     (setf (gi-row gi) row (gi-row-span gi) span))
                   (when (gi-col gi) (setf col-offset (max col-offset (- (gi-col gi)))))
                   (when (gi-row gi) (setf row-offset (max row-offset (- (gi-row gi)))))
                   (push gi items)))))
            (setf items (nreverse items))
            (unless (every (lambda (gi) (eql 0 (sref (gi-style gi) +order+))) items)
              (setf items (stable-sort items #'<
                                       :key (lambda (gi) (sref (gi-style gi) +order+)))))
            ;; A subgrid has no implicit tracks in the axes it adopts: the
            ;; places there are kept in its tracks before the automatic
            ;; placement, which (as in Chrome) still counts the lines before
            ;; the explicit grid in the number of columns it fills
            (let ((col-count (+ explicit-cols col-offset))
                  (row-count (+ explicit-rows row-offset)))
              (when sub-cols
                (clamp-subgrid-items items explicit-cols t)
                (setf col-offset 0))
              (when sub-rows
                (clamp-subgrid-items items explicit-rows nil)
                (setf row-offset 0))
              ;; lines before the explicit grid make implicit tracks there
              (dolist (gi items)
                (when (gi-col gi) (incf (gi-col gi) col-offset))
                (when (gi-row gi) (incf (gi-row gi) row-offset)))
              (flet ((swap ()
                       (dolist (gi items)
                         (rotatef (gi-col gi) (gi-row gi))
                         (rotatef (gi-col-span gi) (gi-row-span gi)))))
                (cond (column-flow
                       (swap)
                       (grid-auto-place items row-count dense)
                       (swap))
                      (t (grid-auto-place items col-count dense)))))
            (when sub-cols (clamp-subgrid-items items explicit-cols t))
            (when sub-rows (clamp-subgrid-items items explicit-rows nil))
            (note-subgrid-items items col-gap row-gap)
            (let ((ncols (+ explicit-cols col-offset))
                  (nrows (+ explicit-rows row-offset)))
              (dolist (gi items)
                (setf ncols (max ncols (+ (gi-col gi) (gi-col-span gi)))
                      nrows (max nrows (+ (gi-row gi) (gi-row-span gi)))))
              (let ((cols (grid-make-tracks ncols col-specs col-offset
                                            (sref style +grid-auto-columns+) content-width))
                    (rows (grid-make-tracks nrows row-specs row-offset
                                            (sref style +grid-auto-rows+) definite-height)))
                ;; empty auto-fit tracks collapse
                (flet ((collapse (tracks start end offset column)
                         (when start
                           (loop for i from (+ start offset) below (min (+ end offset)
                                                                        (length tracks))
                                 do (unless (some (lambda (gi)
                                                    (if column
                                                        (< (1- (gi-col gi)) i
                                                           (+ (gi-col gi) (gi-col-span gi)))
                                                        (< (1- (gi-row gi)) i
                                                           (+ (gi-row gi) (gi-row-span gi)))))
                                                  items)
                                      (let ((tr (svref tracks i)))
                                        (setf (gt-min tr) 0d0 (gt-max tr) 0d0
                                              (gt-collapsed tr) t)))))))
                  (collapse cols col-fit-start col-fit-end col-offset t)
                  (collapse rows row-fit-start row-fit-end row-offset nil))
                (make-grid :items items :cols cols :rows rows
                           :col-gap col-gap :row-gap row-gap)))))))))

;;; ---- subgrids

(defun subgrid-template-p (template)
  (and (consp template) (eq (car template) :subgrid)))

(defun subgrid-info (box column)
  "What the parent grid gave the subgrid BOX in one axis (COLUMN true: the
columns): (span sizes gap), SIZES being NIL until the parent has sized
its tracks; NIL when BOX does not adopt the parent's tracks there."
  (getf (box-plist box) (if column :subgrid-cols :subgrid-rows)))

(defun grid-template-tracks (template info available gap)
  "GRID-EXPAND-TEMPLATE, or for a subgrid (INFO from SUBGRID-INFO) the
tracks of the parent with the line names of TEMPLATE."
  (cond (info
         (let ((names '()) (n 0))
           (when (subgrid-template-p template)
             (dolist (entry (cdr template))
               (when (track-names-p entry)
                 (dolist (name (cdr entry)) (push (cons name n) names))
                 (incf n))))
           (values (or (copy-list (second info))
                       (make-list (first info) :initial-element :auto))
                   (nreverse names) nil nil)))
        ;; subgrid outside a grid: none
        ((subgrid-template-p template) (values '() '() nil nil))
        (t (grid-expand-template template available gap))))

(defun clamp-subgrid-items (items count column)
  "Keep the items of a subgrid in its COUNT tracks of one axis (the spans
of the items not placed there yet too)."
  (dolist (gi items)
    (let* ((start (if column (gi-col gi) (gi-row gi)))
           (span (if column (gi-col-span gi) (gi-row-span gi)))
           (s (and start (max 0 (min start (1- count)))))
           (n (max 1 (min span (- count (or s 0))))))
      (if column
          (setf (gi-col gi) s (gi-col-span gi) n)
          (setf (gi-row gi) s (gi-row-span gi) n)))))

(defun note-subgrid-items (items col-gap row-gap)
  "Tell the items that are subgrids how many tracks they span."
  (dolist (gi items)
    (let* ((box (gi-box gi)) (style (gi-style gi))
           (grid-p (member (box-kind box) '(:grid :inline-grid))))
      (flet ((note (key template span gap)
               (let ((old (getf (box-plist box) key)))
                 (cond ((and grid-p (subgrid-template-p template))
                        (setf (getf (box-plist box) key)
                              (list span (and old (eql (first old) span) (second old)) gap)))
                       (old (remf (box-plist box) key))))))
        (note :subgrid-cols (sref style +grid-template-columns+) (gi-col-span gi) col-gap)
        (note :subgrid-rows (sref style +grid-template-rows+) (gi-row-span gi) row-gap)))))

(defun subgrid-edges (gi column)
  "The margin, border and padding of the item GI (its edges resolved) at
the start and at the end of one axis."
  (let ((box (gi-box gi)))
    (if column
        (values (+ (gi-ml gi) (box-border-left box) (box-padding-left box))
                (+ (gi-mr gi) (box-border-right box) (box-padding-right box)))
        (values (+ (gi-mt gi) (box-border-top box) (box-padding-top box))
                (+ (gi-mb gi) (box-border-bottom box) (box-padding-bottom box))))))

;; A subgrid with gaps of its own keeps its gutters in the middle of those
;; of its parent: its tracks are smaller (or larger) by half the
;; difference at each gutter, and its items count that difference as
;; margins.

(defun subgrid-gap (box column parent-gap basis)
  "The gap of the subgrid BOX in one axis: its own, or PARENT-GAP."
  (let ((v (sref (box-style box) (if column +column-gap+ +row-gap+))))
    (if (keywordp v) parent-gap (gap-px v basis))))

(defun give-subgrid-tracks (items tracks gap column)
  "Give the items of ITEMS that are subgrids the sizes of the TRACKS of
the parent that they span in one axis, less their own edges and half the
difference of their gaps from GAP at each gutter."
  (dolist (gi items)
    (let* ((box (gi-box gi))
           (info (subgrid-info box column)))
      (when info
        (let* ((first (if column (gi-col gi) (gi-row gi)))
               (span (if column (gi-col-span gi) (gi-row-span gi)))
               (sizes (loop for i from first below (+ first span)
                            collect (gt-base (svref tracks i))))
               (old (second info)))
          (multiple-value-bind (start end) (subgrid-edges gi column)
            (let* ((basis (and column
                               (- (tracks-span-size tracks first span gap) start end)))
                   (half (/ (- (subgrid-gap box column gap basis) gap) 2)))
              (loop for cell on sizes for k from 0
                    do (setf (car cell)
                             (max 0d0 (- (car cell)
                                         (if (= k 0) start half)
                                         (if (= k (1- span)) end half)))))))
          (unless (and (= (length old) (length sizes))
                       (every #'same-size-p old sizes)
                       (same-size-p (third info) gap))
            (setf (getf (box-plist box) (if column :subgrid-cols :subgrid-rows))
                  (list span sizes gap))
            ;; the layout that the box holds was for other tracks
            (let ((ic (getf (box-plist box) :item-cache)))
              (when ic
                (setf (ic-valid ic) nil (ic-measures ic) '())))))))))

(defun grid-subgridded-items (grid column)
  "The items that size the tracks of GRID in one axis (COLUMN true: the
columns; else the rows, its columns sized): its items, but for the
subgrids that adopt those tracks, their items placed in them, and so on
for the subgrids in those.  The items of a subgrid count its edges where
they touch them, and elsewhere the difference of its gaps from GRID's."
  (let ((root-gap (if column (grid-col-gap grid) (grid-row-gap grid)))
        (queue (copy-list (grid-items grid)))
        (result '()))
    (loop while queue
          do (let* ((gi (pop queue)) (box (gi-box gi)))
               (if (not (subgrid-info box column))
                   (push gi result)
                   (let* ((sub (if column
                                   (build-grid box nil nil nil)
                                   (let* ((width (max 0d0 (- (gi-width gi)
                                                             (horizontal-edges box))))
                                          (sub (build-grid box width nil nil)))
                                     (size-grid-columns sub (box-style box) width)
                                     sub)))
                          (first (if column (gi-col gi) (gi-row gi)))
                          (last (+ first (if column (gi-col-span gi) (gi-row-span gi))))
                          (half (/ (- (if column (grid-col-gap sub) (grid-row-gap sub))
                                      root-gap)
                                   2))
                          (children '()))
                     (multiple-value-bind (start end)
                         (if column
                             (let ((style (gi-style gi)))
                               (values (edge-sum style +margin-left+ +border-left-width+
                                                 +padding-left+)
                                       (edge-sum style +margin-right+ +border-right-width+
                                                 +padding-right+)))
                             (subgrid-edges gi nil))
                       (dolist (item (grid-items sub))
                         (let ((pos (+ first (if column (gi-col item) (gi-row item)))))
                           (if column (setf (gi-col item) pos) (setf (gi-row item) pos))
                           (incf (gi-extra-start item)
                                 (if (= pos first) (+ (gi-extra-start gi) start) half))
                           (incf (gi-extra-end item)
                                 (if (= (+ pos (if column (gi-col-span item) (gi-row-span item)))
                                        last)
                                     (+ (gi-extra-end gi) end)
                                     half))
                           (push item children))))
                     (setf queue (nconc (nreverse children) queue))))))
    (nreverse result)))

(defun grid-column-items (grid)
  "The items that size the columns of GRID."
  (grid-subgridded-items grid t))

(defun size-grid-columns (grid style content-width)
  "Size the columns of GRID, the grid of a container of STYLE whose
content box is CONTENT-WIDTH wide, and the widths of its items."
  (let ((cols (grid-cols grid)) (gap (grid-col-gap grid)))
    (size-grid-tracks cols (grid-column-items grid) #'gi-col #'gi-col-span
                      #'grid-column-contribution content-width gap :definite
                      (member (sref style +justify-content+) '(:normal :stretch)))
    (dolist (gi (grid-items grid))
      (grid-item-width gi (tracks-span-size cols (gi-col gi) (gi-col-span gi) gap) style))
    (give-subgrid-tracks (grid-items grid) cols gap t)))

(defun grid-row-items (grid)
  "The items that size the rows of GRID (its columns sized)."
  (grid-subgridded-items grid nil))

;;; ---- track sizing (section 11)

(declaim (inline gt-flexible-p gt-intrinsic-max-p))
(defun gt-flexible-p (track) (eq (gt-max track) :fr))
(defun gt-intrinsic-max-p (track)
  (member (gt-max track) '(:auto :min-content :max-content)))

(defun tracks-gaps (tracks first span gap)
  "The gaps between the tracks FIRST .. FIRST+SPAN-1 (collapsed tracks have none)."
  (let ((n 0))
    (loop for i from first below (+ first span)
          do (unless (gt-collapsed (svref tracks i)) (incf n)))
    (* gap (max 0 (1- n)))))

(defun tracks-total (tracks gap)
  (let ((sum (tracks-gaps tracks 0 (length tracks) gap)))
    (loop for tr across tracks do (incf sum (gt-base tr)))
    sum))

(defun grid-distribute (tracks first span space affected target beyond planned weighted)
  "Distribute SPACE to the tracks among FIRST .. FIRST+SPAN-1 that satisfy
AFFECTED: equally up to their limits, the rest to those that satisfy
BEYOND.  TARGET: :base or :limit.  The increases are maximized into the
vector PLANNED."
  (let ((indices (loop for i from first below (+ first span)
                       when (funcall affected (svref tracks i)) collect i)))
    (when (and indices (> space 1d-9))
      (let ((inc (make-array span :initial-element 0d0))
            (active indices))
        (flet ((weight (tr) (if weighted (gt-factor tr) 1d0)))
          (loop while (and active (> space 1d-9))
                do (let ((weights 0d0) (remaining space) (next '()))
                     (dolist (i active) (incf weights (weight (svref tracks i))))
                     (when (<= weights 0d0) (return))
                     (dolist (i active)
                       (let* ((tr (svref tracks i))
                              (share (* remaining (/ (weight tr) weights)))
                              (current (+ (if (eq target :base)
                                              (gt-base tr)
                                              (or (gt-limit tr) (gt-base tr)))
                                          (aref inc (- i first))))
                              (limit (if (eq target :base)
                                         (gt-limit tr)
                                         (cond ((and (gt-limit tr) (not (gt-growable tr)))
                                                (gt-limit tr))
                                               ((gt-fit tr) (gt-fit tr))
                                               (t nil))))
                              (room (and limit (max 0d0 (- limit current)))))
                         (cond ((and room (< room share))
                                (incf (aref inc (- i first)) room)
                                (decf space room))
                               (t
                                (incf (aref inc (- i first)) share)
                                (decf space share)
                                (push i next)))))
                     (when (= (length next) (length active)) (return))
                     (setf active (nreverse next)))))
        (when (> space 1d-9)
          (let* ((targets (or (remove-if-not (lambda (i) (funcall beyond (svref tracks i)))
                                             indices)
                              indices))
                 (share (/ space (length targets))))
            (dolist (i targets)
              (let ((tr (svref tracks i)))
                (if (and (eq target :limit) (gt-fit tr))
                    (let ((current (+ (or (gt-limit tr) (gt-base tr)) (aref inc (- i first)))))
                      (incf (aref inc (- i first))
                            (max 0d0 (min share (- (max (gt-fit tr) (gt-base tr)) current)))))
                    (incf (aref inc (- i first)) share))))))
        (dolist (i indices)
          (setf (aref planned i) (max (aref planned i) (aref inc (- i first)))))))))

(defun find-fr-size (tracks first span space gap)
  "Section 11.7.1: the size of 1fr for the tracks FIRST .. FIRST+SPAN-1
filling SPACE."
  (let ((inflexible '())
        (space (- space (tracks-gaps tracks first span gap))))
    (loop
      (let ((leftover space) (flex 0d0))
        (loop for i from first below (+ first span)
              do (let ((tr (svref tracks i)))
                   (if (and (gt-flexible-p tr) (not (member i inflexible)))
                       (incf flex (gt-factor tr))
                       (decf leftover (gt-base tr)))))
        (let ((size (/ (max 0d0 leftover) (max flex 1d0)))
              (again nil))
          (loop for i from first below (+ first span)
                do (let ((tr (svref tracks i)))
                     (when (and (gt-flexible-p tr) (not (member i inflexible))
                                (< (* size (gt-factor tr)) (- (gt-base tr) 1d-9)))
                       (push i inflexible)
                       (setf again t))))
          (unless again (return size)))))))

(defun size-grid-tracks (tracks items start-of span-of contribution available gap constraint
                         stretch)
  "The track sizing algorithm for one axis.  START-OF and SPAN-OF give the
tracks of an item in this axis; CONTRIBUTION is a function of an item and
:min-content, :max-content, :minimum or :minimum-zero that returns the
size of the item's margin box.  AVAILABLE is the space when CONSTRAINT is
:definite; else CONSTRAINT is :min-content or :max-content.  STRETCH: auto
tracks take the free space."
  (let* ((n (length tracks))
         (planned (make-array n :initial-element 0d0))
         (touched (make-array n :initial-element nil)))
    ;; initialize
    (loop for tr across tracks
          do (setf (gt-base tr) (if (realp (gt-min tr)) (gt-min tr) 0d0)
                   (gt-limit tr) (cond ((realp (gt-max tr)) (gt-max tr))
                                       ((gt-flexible-p tr) (gt-base tr))
                                       (t nil))
                   (gt-growable tr) nil)
             (when (and (gt-limit tr) (< (gt-limit tr) (gt-base tr)))
               (setf (gt-limit tr) (gt-base tr))))
    ;; intrinsic sizes
    (labels ((spans-flexible-p (gi)
               (loop for i from (funcall start-of gi)
                       below (+ (funcall start-of gi) (funcall span-of gi))
                     thereis (gt-flexible-p (svref tracks i))))
             (spans-intrinsic-p (gi)
               (loop for i from (funcall start-of gi)
                       below (+ (funcall start-of gi) (funcall span-of gi))
                     thereis (let ((tr (svref tracks i)))
                               (or (keywordp (gt-min tr)) (keywordp (gt-max tr))))))
             (minimum-kind (gi)
               ;; the automatic minimum size is content-based when the item
               ;; spans an auto track and, with a span of more than one
               ;; track, no flexible track.  (Under a min-content or
               ;; max-content constraint too, as in Chrome: the base size is
               ;; the minimum contribution, not the min-content contribution,
               ;; so a scroll container or an item with min-width: 0 gives 0.)
               (let ((first (funcall start-of gi)) (span (funcall span-of gi)))
                 (cond ((and (loop for i from first below (+ first span)
                                   thereis (eq (gt-min (svref tracks i)) :auto))
                             (or (= span 1) (not (spans-flexible-p gi))))
                        :minimum)
                       (t :minimum-zero))))
             (run-phase (group target affected kind beyond flexible-only)
               (fill planned 0d0)
               (fill touched nil)
               (dolist (gi (remove-if-not
                            ;; (no track of the item that this phase changes:
                            ;; its contribution, which may lay it out, is not
                            ;; asked for)
                            (lambda (gi)
                              (loop for i from (funcall start-of gi)
                                      below (+ (funcall start-of gi) (funcall span-of gi))
                                    thereis (funcall affected (svref tracks i))))
                            group))
                 (let* ((first (funcall start-of gi)) (span (funcall span-of gi))
                        (used (tracks-gaps tracks first span gap))
                        (weights 0d0))
                   (loop for i from first below (+ first span)
                         do (let ((tr (svref tracks i)))
                              (when (funcall affected tr) (setf (aref touched i) t))
                              (incf used (if (eq target :base)
                                             (gt-base tr)
                                             (or (gt-limit tr) (gt-base tr))))
                              (when (gt-flexible-p tr) (incf weights (gt-factor tr)))))
                   (grid-distribute tracks first span
                                    (- (funcall contribution gi
                                                (if (functionp kind) (funcall kind gi) kind))
                                       used)
                                    (if flexible-only
                                        (lambda (tr) (and (gt-flexible-p tr)
                                                          (funcall affected tr)))
                                        affected)
                                    target beyond planned
                                    (and flexible-only (>= weights 1d0)))))
               (dotimes (i n)
                 (let ((tr (svref tracks i)) (p (aref planned i)))
                   (when (or (plusp p) (and (aref touched i) (eq target :limit)))
                     (cond ((eq target :base) (incf (gt-base tr) p))
                           ((gt-limit tr) (incf (gt-limit tr) p))
                           (t (setf (gt-limit tr) (+ (gt-base tr) p)
                                    (gt-growable tr) :new)))))))
             (fix-limits ()
               (loop for tr across tracks
                     do (when (and (gt-limit tr) (< (gt-limit tr) (gt-base tr)))
                          (setf (gt-limit tr) (gt-base tr)))))
             (base-phases (group flexible-only)
               (run-phase group :base (lambda (tr) (keywordp (gt-min tr)))
                      #'minimum-kind #'gt-intrinsic-max-p flexible-only)
               (run-phase group :base (lambda (tr) (member (gt-min tr) '(:min-content :max-content)))
                      :min-content #'gt-intrinsic-max-p flexible-only)
               (run-phase group :base
                      (lambda (tr) (or (eq (gt-min tr) :max-content)
                                       (and (eq constraint :max-content)
                                            (eq (gt-min tr) :auto))))
                      :max-content
                      (lambda (tr) (member (gt-max tr) '(:max-content :auto))) flexible-only)
               (fix-limits)))
      (let ((plain '()) (flexible '()))
        (dolist (gi items)
          (cond ((not (spans-intrinsic-p gi)))
                ((spans-flexible-p gi) (push gi flexible))
                (t (push gi plain))))
        (setf plain (stable-sort (nreverse plain) #'< :key span-of)
              flexible (nreverse flexible))
        ;; items that span no flexible track, by increasing span
        (loop while plain
              do (let* ((span (funcall span-of (first plain)))
                        (group (loop while (and plain (= (funcall span-of (first plain)) span))
                                     collect (pop plain))))
                   (base-phases group nil)
                   (run-phase group :limit #'gt-intrinsic-max-p :min-content
                          (constantly t) nil)
                   (loop for tr across tracks
                         do (when (gt-growable tr)
                              (setf (gt-growable tr) (eq (gt-growable tr) :new))))
                   (run-phase group :limit
                          (lambda (tr) (member (gt-max tr) '(:max-content :auto)))
                          :max-content (constantly t) nil)
                   (loop for tr across tracks do (setf (gt-growable tr) nil))))
        ;; items that span a flexible track
        (when flexible
          (base-phases flexible t))
        ;; fit-content() limits and tracks without items
        (loop for tr across tracks
              do (when (and (gt-fit tr) (gt-limit tr))
                   (setf (gt-limit tr) (max (gt-base tr) (min (gt-limit tr) (gt-fit tr)))))
                 ;; a growth limit that is still infinite is the base size
                 (when (or (gt-flexible-p tr) (null (gt-limit tr)))
                   (setf (gt-limit tr) (gt-base tr))))
        (fix-limits)
        ;; maximize the tracks
        (case constraint
          (:definite
           (let ((free (- available (tracks-total tracks gap))))
             (loop while (> free 1d-9)
                   do (let ((open (loop for tr across tracks
                                        when (and (not (gt-flexible-p tr))
                                                  (not (gt-collapsed tr))
                                                  (or (null (gt-limit tr))
                                                      (< (gt-base tr) (- (gt-limit tr) 1d-9))))
                                          collect tr))
                            (done t))
                        (when (null open) (return))
                        (let ((share (/ free (length open))))
                          (dolist (tr open)
                            (let ((room (and (gt-limit tr) (- (gt-limit tr) (gt-base tr)))))
                              (cond ((and room (< room share))
                                     (incf (gt-base tr) room)
                                     (decf free room)
                                     (setf done nil))
                                    (t (incf (gt-base tr) share)
                                       (decf free share))))))
                        (when done (return))))))
          (:max-content
           (loop for tr across tracks
                 do (when (and (gt-limit tr) (not (gt-flexible-p tr)))
                      (setf (gt-base tr) (max (gt-base tr) (gt-limit tr)))))))
        ;; expand the flexible tracks
        (when (some #'gt-flexible-p tracks)
          (let ((fr (case constraint
                      (:min-content 0d0)
                      (:definite (find-fr-size tracks 0 n available gap))
                      (t
                       (let ((fr 0d0))
                         (loop for tr across tracks
                               do (when (gt-flexible-p tr)
                                    (setf fr (max fr (/ (gt-base tr) (max 1d0 (gt-factor tr)))))))
                         (dolist (gi flexible)
                           (setf fr (max fr (find-fr-size tracks (funcall start-of gi)
                                                          (funcall span-of gi)
                                                          (funcall contribution gi :max-content)
                                                          gap))))
                         (dolist (gi items)
                           (when (and (not (member gi flexible)) (spans-flexible-p gi))
                             (setf fr (max fr (find-fr-size tracks (funcall start-of gi)
                                                            (funcall span-of gi)
                                                            (funcall contribution gi
                                                                     :max-content)
                                                            gap)))))
                         fr)))))
            ;; in 1/64px: each track takes what rounding the running total
            ;; of the flexible tracks adds, so they fill the space
            (let ((ideal 0d0) (done 0d0))
              (loop for tr across tracks
                    do (when (and (gt-flexible-p tr) (> (* fr (gt-factor tr)) (gt-base tr)))
                         (incf ideal (* fr (gt-factor tr)))
                         (let ((total (layout-unit ideal)))
                           (setf (gt-base tr) (- total done)
                                 done total)))))))
        ;; stretch the auto tracks
        (when (and stretch (eq constraint :definite))
          (let ((free (- available (tracks-total tracks gap)))
                (autos (loop for tr across tracks
                             when (and (eq (gt-max tr) :auto) (not (gt-collapsed tr)))
                               collect tr)))
            (when (and autos (> free 1d-9))
              (dolist (tr autos) (incf (gt-base tr) (/ free (length autos)))))))))
    tracks))

(defun position-grid-tracks (tracks gap free mode)
  "Set the positions of TRACKS for the content distribution MODE."
  (let ((count (count-if-not #'gt-collapsed tracks)))
    (multiple-value-bind (start between) (distribute-space mode free count)
      (let ((pos start))
        (loop for tr across tracks
              do (setf (gt-pos tr) pos)
                 (unless (gt-collapsed tr)
                   (incf pos (+ (gt-base tr) gap between))))))))

(defun tracks-extent (tracks first span)
  "The position and size of the area of the tracks FIRST .. FIRST+SPAN-1
(after POSITION-GRID-TRACKS)."
  (let* ((start (gt-pos (svref tracks first)))
         (last (svref tracks (+ first span -1)))
         (end (+ (gt-pos last) (gt-base last))))
    ;; a collapsed track at the end has the position after the last gap
    (loop for i from (+ first span -1) downto first
          do (let ((tr (svref tracks i)))
               (unless (gt-collapsed tr)
                 (setf end (+ (gt-pos tr) (gt-base tr)))
                 (return))))
    (values start (max 0d0 (- end start)))))

(defun tracks-span-size (tracks first span gap)
  "The size of the area of the tracks FIRST .. FIRST+SPAN-1 before the
tracks are positioned."
  (let ((sum (tracks-gaps tracks first span gap)))
    (loop for i from first below (+ first span)
          do (incf sum (gt-base (svref tracks i))))
    sum))

;;; ---- items

(defun grid-item-alignment (gi container-style justify)
  "The used justify-self (JUSTIFY true) or align-self of the item GI:
:stretch, :start, :center or :end."
  (let* ((style (gi-style gi))
         (v (sref style (if justify +justify-self+ +align-self+))))
    (when (eq v :auto)
      (setf v (sref container-style (if justify +justify-items+ +align-items+))))
    (case v
      ((:normal :legacy)
       (if (replaced-box-p (gi-box gi)) :start :stretch))
      (:stretch :stretch)
      (:center :center)
      ((:end :flex-end) :end)
      (t :start))))

(defun grid-column-contribution (gi kind)
  "The contribution of the item GI to the size of its columns."
  (+ (gi-extra-start gi) (gi-extra-end gi) (grid-column-contribution-1 gi kind)))

(defun grid-column-contribution-1 (gi kind)
  (let* ((box (gi-box gi)) (style (gi-style gi))
         (extra (+ (horizontal-padding-border style) (horizontal-margins style)))
         (width (sref style +width+))
         (min-width (sref style +min-width+)))
    (flet ((content-box (v)
             (content-box-width v style (horizontal-padding-border style))))
      (ecase kind
        (:min-content (outer-intrinsic-width box :min))
        (:max-content (outer-intrinsic-width box :max))
        (:minimum
         (cond ((floatp width) (outer-intrinsic-width box :min))
               ((floatp min-width) (+ extra (content-box min-width)))
               ((scroll-container-p style) extra)
               (t (outer-intrinsic-width box :min))))
        (:minimum-zero
         (if (floatp min-width) (+ extra (content-box min-width)) extra))))))

(defun grid-item-width (gi area-width container-style)
  "Resolve the edges of the item GI in an area AREA-WIDTH wide and set the
width of its border box."
  (let ((box (gi-box gi)) (style (gi-style gi)))
    (resolve-edges box area-width)
    (setf (gi-ml gi) (box-margin-left box) (gi-mr gi) (box-margin-right box)
          (gi-mt gi) (box-margin-top box) (gi-mb gi) (box-margin-bottom box)
          (gi-area-width gi) area-width)
    (let* ((edges (horizontal-edges box))
           (available (max 0d0 (- area-width edges (gi-ml gi) (gi-mr gi))))
           (width-value (sref style +width+))
           (stretch (and (eq (grid-item-alignment gi container-style t) :stretch)
                         (not (auto-margin-p style +margin-left+))
                         (not (auto-margin-p style +margin-right+))))
           (width (cond ((eq width-value :auto)
                         (cond ((replaced-box-p box)
                                (layout-replaced-block box area-width nil)
                                (if (and stretch
                                         (eq (sref style +justify-self+) :stretch))
                                    available
                                    (- (box-width box) edges)))
                               (stretch available)
                               (t (shrink-to-fit-width box available))))
                        ((keywordp width-value)
                         (or (intrinsic-keyword-width box width-value area-width)
                             (shrink-to-fit-width box available)))
                        (t (or (width-content-size width-value area-width edges style)
                               (shrink-to-fit-width box available))))))
      (setf (gi-width gi) (+ (clamp-width box width area-width) edges)))))

(defun grid-row-contribution (gi kind cb-height)
  "The contribution of the item GI to the size of its rows; its width is set."
  (+ (gi-extra-start gi) (gi-extra-end gi) (grid-row-contribution-1 gi kind cb-height)))

(defun grid-row-contribution-1 (gi kind cb-height)
  (let ((box (gi-box gi)) (style (gi-style gi))
        (margins (+ (gi-mt gi) (gi-mb gi))))
    ;; the minimum contribution of an item of an automatic height is its
    ;; min-height when given (as for the columns), 0 for a scroll container
    (if (and (member kind '(:minimum :minimum-zero))
             (keywordp (sref style +height+))
             (or (eq kind :minimum-zero)
                 (floatp (sref style +min-height+))
                 (not (member (sref style +overflow-y+) '(:visible :clip)))))
        (+ margins (vertical-edges box)
           (let ((min (sref style +min-height+)))
             (if (floatp min)
                 (if (border-box-p style) (max 0d0 (- min (vertical-edges box))) min)
                 0d0)))
        (+ margins (measure-item box (gi-width gi) nil (gi-area-width gi) cb-height)))))

(defun rows-fixed-height (rows first span gap)
  "The height of the area of the rows FIRST .. FIRST+SPAN-1 when all of
them have a fixed size; else NIL."
  (let ((sum (* gap (1- span))))
    (loop for i from first below (+ first span)
          do (let ((tr (svref rows i)))
               (if (and (realp (gt-min tr)) (realp (gt-max tr)))
                   (incf sum (max (gt-min tr) (gt-max tr)))
                   (return-from rows-fixed-height nil))))
    sum))

(defun content-distribution (value)
  (if (member value '(:normal :stretch)) :start value))

(defun layout-grid-contents (box content-width definite-height min-height max-height)
  "Lay out the items of the grid container BOX; the arguments and the
result are those of LAYOUT-FLEX-CONTENTS."
  (let* ((style (box-style box))
         (grid (build-grid box content-width definite-height))
         (items (grid-items grid))
         (cols (grid-cols grid)) (rows (grid-rows grid))
         (col-gap (grid-col-gap grid)) (row-gap (grid-row-gap grid))
         (justify-content (sref style +justify-content+))
         (align-content (sref style +align-content+))
         (rtl (eq (sref style +direction+) :rtl)))
    (setf (box-lines box) '()
          (box-baseline box) nil)
    ;; columns
    (size-grid-columns grid style content-width)
    ;; rows
    (let ((row-items (grid-row-items grid))
          (contribution
            (lambda (gi kind)
              (grid-row-contribution gi kind
                                     (rows-fixed-height rows (gi-row gi) (gi-row-span gi)
                                                        row-gap))))
          (stretch (member align-content '(:normal :stretch))))
      (cond (definite-height
             (size-grid-tracks rows row-items #'gi-row #'gi-row-span contribution
                               definite-height row-gap :definite stretch))
            (t
             (size-grid-tracks rows row-items #'gi-row #'gi-row-span contribution
                               nil row-gap :max-content nil)
             (let* ((total (tracks-total rows row-gap))
                    (clamped (clamp-range total min-height max-height)))
               (when (and (> (abs (- clamped total)) 0.005d0)
                          (or (> clamped total) (some #'gt-flexible-p rows)))
                 (size-grid-tracks rows row-items #'gi-row #'gi-row-span contribution
                                   clamped row-gap :definite stretch))))))
    (let* ((total-height (tracks-total rows row-gap))
           (container-height (or definite-height
                                 (clamp-range total-height min-height max-height))))
      (position-grid-tracks cols col-gap (- content-width (tracks-total cols col-gap))
                            (content-distribution justify-content))
      ;; a percentage row gap of an automatic height refers to the height
      ;; found without the gap
      (when (and (null definite-height) (percentish-p (sref style +row-gap+)))
        (setf row-gap (gap-px (sref style +row-gap+) container-height)))
      (position-grid-tracks rows row-gap (- container-height
                                            (tracks-total rows row-gap))
                            (content-distribution align-content))
      (give-subgrid-tracks items rows row-gap nil)
      ;; the sizes of the tracks (for getComputedStyle); of an axis that a
      ;; subgrid adopts, (:subgrid names...) with the names of each line
      (flet ((used (tracks column)
               (let ((info (subgrid-info box column)))
                 (if info
                     (let ((names (remove-if-not
                                   #'track-names-p
                                   (cdr (sref style (if column
                                                        +grid-template-columns+
                                                        +grid-template-rows+))))))
                       (cons :subgrid (loop for i from 0 to (first info)
                                            collect (cdr (nth i names)))))
                     (map 'list #'gt-base tracks)))))
        (setf (getf (box-plist box) :grid-tracks)
              (cons (used cols t) (used rows nil))))
      ;; the items
      (dolist (gi items)
        (let ((child (gi-box gi)) (child-style (gi-style gi)))
          (multiple-value-bind (area-x area-width)
              (tracks-extent cols (gi-col gi) (gi-col-span gi))
            (multiple-value-bind (area-y area-height)
                (tracks-extent rows (gi-row gi) (gi-row-span gi))
              ;; content distribution may have widened the area
              (unless (same-size-p area-width (gi-area-width gi))
                (grid-item-width gi area-width style))
              (let* ((justify (grid-item-alignment gi style t))
                     (align (grid-item-alignment gi style nil))
                     (ml-auto (auto-margin-p child-style +margin-left+))
                     (mr-auto (auto-margin-p child-style +margin-right+))
                     (mt-auto (auto-margin-p child-style +margin-top+))
                     (mb-auto (auto-margin-p child-style +margin-bottom+))
                     (edges (vertical-edges child))
                     (ratio (aspect-ratio-number (sref child-style +aspect-ratio+)))
                     (stretch (and (eq align :stretch) (not mt-auto) (not mb-auto)
                                   (not (replaced-box-p child))
                                   (not (realp ratio))
                                   (let ((v (sref child-style +height+)))
                                     (eq v :auto))))
                     (height (and stretch
                                  (+ (clamp-height child
                                                   (max 0d0 (- area-height (gi-mt gi) (gi-mb gi)
                                                               edges))
                                                   area-height)
                                     edges))))
                (layout-item child (gi-width gi) height area-width area-height)
                ;; alignment in the area
                (let ((free-x (- area-width (box-width child) (gi-ml gi) (gi-mr gi)))
                      (free-y (- area-height (box-height child) (gi-mt gi) (gi-mb gi)))
                      (dx 0d0) (dy 0d0))
                  (cond ((or ml-auto mr-auto)
                         (when (> free-x 0)
                           (cond ((and ml-auto mr-auto)
                                  (setf (gi-ml gi) (/ free-x 2) (gi-mr gi) (/ free-x 2)))
                                 (ml-auto (setf (gi-ml gi) free-x))
                                 (t (setf (gi-mr gi) free-x)))))
                        (t (setf dx (case justify
                                      (:center (/ free-x 2))
                                      (:end free-x)
                                      (t 0d0)))
                           ;; right to left: start is on the right
                           (when rtl (setf dx (- free-x dx)))))
                  (cond ((or mt-auto mb-auto)
                         (when (> free-y 0)
                           (cond ((and mt-auto mb-auto)
                                  (setf (gi-mt gi) (/ free-y 2) (gi-mb gi) (/ free-y 2)))
                                 (mt-auto (setf (gi-mt gi) free-y))
                                 (t (setf (gi-mb gi) free-y)))))
                        (t (setf dy (case align
                                      (:center (/ free-y 2))
                                      (:end free-y)
                                      (t 0d0)))))
                  (setf (box-margin-left child) (gi-ml gi) (box-margin-right child) (gi-mr gi)
                        (box-margin-top child) (gi-mt gi) (box-margin-bottom child) (gi-mb gi)
                        (box-x child) (+ (box-content-x box)
                                         ;; right to left: the first column is on the right
                                         (if rtl (- content-width area-x area-width) area-x)
                                         dx (gi-ml gi))
                        (box-y child) (+ (box-content-y box) area-y dy (gi-mt gi)))))))))
      ;; absolutely positioned children: the static position is that of
      ;; an item whose area is the padding box
      (dolist (child (box-children box))
        (when (and (absolutely-positioned-p child)
                   (getf (box-plist child) :static-x))
          (flet ((mode (self items)
                   (let ((v (sref (box-style child) self)))
                     (when (eq v :auto) (setf v (sref style items)))
                     (case v
                       (:center :center)
                       ((:end :flex-end) :end)
                       (t :start)))))
            (setf (getf (box-plist child) :static-alignment)
                  (list (let ((h (mode +justify-self+ +justify-items+)))
                          ;; right to left: start is on the right
                          (if rtl (case h (:start :end) (:end :start) (t h)) h))
                        (mode +align-self+ +align-items+)
                        (+ content-width (box-padding-left box) (box-padding-right box))
                        (+ container-height (box-padding-top box)
                           (box-padding-bottom box)))))))
      ;; the baseline: that of the first item of the first row
      (let ((first nil))
        (dolist (gi items)
          (when (or (null first)
                    (< (gi-row gi) (gi-row first))
                    (and (= (gi-row gi) (gi-row first)) (< (gi-col gi) (gi-col first))))
            (setf first gi)))
        (when first
          (let ((child (gi-box first)))
            (setf (box-baseline box)
                  (+ (box-y child) (or (box-first-baseline child) (box-height child)))))))
      total-height)))

(defun layout-grid-box (box cb-width cb-height fctx bfc-x bfc-y &optional shrink border-width)
  "Lay out the grid container BOX (kind :grid or :inline-grid); the
arguments are those of LAYOUT-FLEX-BOX."
  (layout-container-box box cb-width cb-height fctx bfc-x bfc-y shrink border-width
                        #'layout-grid-contents))
(setf *layout-grid-box* #'layout-grid-box)

(defun grid-intrinsic-widths (box)
  "Min-content and max-content widths of the content box of the grid container BOX."
  (let* ((grid (build-grid box nil nil nil))
         (cols (grid-cols grid))
         (gap (grid-col-gap grid)))
    (flet ((size (constraint)
             (size-grid-tracks cols (grid-column-items grid) #'gi-col #'gi-col-span
                               #'grid-column-contribution nil gap constraint nil)
             (tracks-total cols gap)))
      (let ((min (size :min-content))
            (max (size :max-content)))
        (values min max)))))
(setf *grid-intrinsic-widths* #'grid-intrinsic-widths)
