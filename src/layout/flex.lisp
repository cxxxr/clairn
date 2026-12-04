;;;; Flexbox layout (CSS Flexible Box Layout Module Level 1, section 9),
;;;; and what flex and grid containers share: laying out an item at a
;;;; given size, with a cache so that nested containers stay cheap.

(defpackage :clairn/layout/flex
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:box #:box-baseline #:box-children #:box-content-width
                #:box-content-x #:box-content-y #:box-height #:box-kind #:box-lines
                #:box-margin-bottom #:box-margin-left #:box-margin-right #:box-margin-top
                #:box-node #:box-plist #:box-pseudo #:box-scroll-height #:box-style #:box-width
                #:box-x #:box-y #:line #:sref)
  (:import-from :clairn/layout/tree #:html-element-named #:size-contained-p)
  (:import-from :clairn/layout/sizing #:*imposed-height* #:*orthogonal-inline-size*
                #:absolutely-positioned-p #:border-box-p #:clamp-height #:content-box-width
                #:content-size #:horizontal-edges #:layout-unit #:orthogonal-root-p #:ratio-width
                #:resolve-edges #:specified-height #:vertical-edges)
  (:import-from :clairn/layout/intrinsic #:*flex-intrinsic-widths* #:*orthogonal-intrinsic-widths*
                #:clamp-width #:contained-content-size #:horizontal-margins
                #:horizontal-padding-border #:intrinsic-keyword-width #:layout-replaced-block
                #:max-content-width #:min-content-width #:outer-intrinsic-width #:replaced-ratio
                #:width-content-size)
  (:import-from :clairn/layout/block #:*layout-flex-box* #:*layout-grid-box* #:*layout-item*
                #:*layout-table-box* #:*measure-item* #:avoid-floats #:box-first-baseline
                #:finish-independent-block #:ic-auto-height #:ic-cbh #:ic-cbw #:ic-dependent
                #:ic-height #:ic-measures #:ic-pct-height #:ic-pct-padding #:ic-valid #:ic-width
                #:item-cache #:layout-block-width #:make-item-cache #:note-positioned
                #:ratio-final-height #:ratio-height #:scroll-container-p #:shrink-to-fit-width)
  (:import-from :clairn/css #:+align-content+ #:+align-items+ #:+align-self+ #:+aspect-ratio+
                #:+column-gap+ #:+direction+ #:+flex-basis+ #:+flex-direction+ #:+flex-grow+
                #:+flex-shrink+ #:+flex-wrap+ #:+height+ #:+justify-content+ #:+margin-bottom+
                #:+margin-left+ #:+margin-right+ #:+margin-top+ #:+max-height+ #:+max-width+
                #:+min-height+ #:+min-width+ #:+order+ #:+overflow-y+ #:+padding-bottom+
                #:+padding-left+ #:+padding-right+ #:+padding-top+ #:+row-gap+ #:+width+
                #:aspect-ratio-number #:resolve-lp)
  (:export #:*layout-orthogonal-item* #:auto-margin-p #:clamp-range #:distribute-space
           #:do-layout-item #:gap-px #:layout-container-box #:layout-item #:measure-item
           #:percentish-p #:replaced-box-p #:same-size-p))
(in-package :clairn/layout/flex)

;;; ---- the functions of files loaded later that this file calls: those
;;; files call the functions here, so they set these variables when loaded
;;; (docs/packages.md)

(defvar *layout-orthogonal-item* nil "LAYOUT-ORTHOGONAL-ITEM of vertical.lisp.")

;;; ---- items of flex and grid containers

(declaim (inline percentish-p))
(defun percentish-p (value)
  "True for a computed size that is a percentage or a calc() with one."
  (not (or (keywordp value) (realp value))))

(defun style-percent-height-p (style)
  (or (percentish-p (sref style +height+))
      (percentish-p (sref style +min-height+))
      (percentish-p (sref style +max-height+))
      (eq (sref style +height+) :stretch)))

(defun height-dependent-p (box &optional (depth 0))
  "True when the layout of the contents of BOX may change when BOX gets a
definite height: it is a flex or grid container, or a child has a
percentage height."
  (case (box-kind box)
    ((:flex :inline-flex :grid :inline-grid) t)
    ((:replaced :inline-replaced :table :inline-table :text :br :marker) nil)
    (t (and (< depth 6)
            (some (lambda (child)
                    (cond ((member (box-kind child) '(:text :br :marker)) nil)
                          ((or (eq (box-kind child) :inline)
                               (and (null (box-node child)) (eq (box-kind child) :block)))
                           (height-dependent-p child (1+ depth)))
                          (t (and (box-style child)
                                  (style-percent-height-p (box-style child))))))
                  (box-children box))))))

(defun item-cache (box)
  (or (getf (box-plist box) :item-cache)
      (let* ((style (box-style box))
             (ic (make-item-cache
                  ;; (the inline size of a box in a vertical writing
                  ;; mode is its height)
                  :dependent (or (height-dependent-p box) (orthogonal-root-p box))
                  :pct-padding (or (percentish-p (sref style +padding-left+))
                                   (percentish-p (sref style +padding-right+))
                                   (percentish-p (sref style +padding-top+))
                                   (percentish-p (sref style +padding-bottom+)))
                  :pct-height (style-percent-height-p style))))
        (setf (getf (box-plist box) :item-cache) ic)
        ic)))

(declaim (inline same-size-p))
(defun same-size-p (a b)
  (or (eql a b)
      (and (realp a) (realp b) (< (abs (- a b)) 0.005d0))))

(defun replaced-box-p (box)
  (member (box-kind box) '(:replaced :inline-replaced)))

(defun do-layout-item (box width height cb-width cb-height auto-height)
  "Lay out BOX with a border box WIDTH wide.  HEIGHT: NIL (the box's own
height), :AUTO (as if its height were auto) or the height of the border
box.  AUTO-HEIGHT: the height of the box is automatic."
  (when (orthogonal-root-p box)
    (return-from do-layout-item
      (funcall *layout-orthogonal-item* box width height cb-width cb-height)))
  (let ((style (box-style box)))
    (flet ((imposed (h)
             (cond ((null h) nil)
                   ((eq h :auto) (cons box :auto))
                   (t (cons box (max 0d0 (- h (vertical-edges box))))))))
      (case (box-kind box)
        ((:replaced :inline-replaced)
         (layout-replaced-block box cb-width cb-height)
         (let* ((he (horizontal-edges box)) (ve (vertical-edges box))
                (w0 (- (box-width box) he)) (h0 (- (box-height box) ve))
                (w (max 0d0 (- width he)))
                (ratio (replaced-ratio box)))
           (cond ((realp height) (setf h0 (max 0d0 (- height ve))))
                 ((and ratio (or auto-height (eq height :auto))
                       (or (eq height :auto) (> (abs (- w w0)) 0.005d0)))
                  (setf h0 (clamp-height box (/ w ratio) cb-height))))
           (setf (box-width box) width
                 (box-height box) (+ h0 ve))))
        ((:table :inline-table)
         (resolve-edges box cb-width)
         (let ((*imposed-height* (imposed height)))
           (funcall *layout-table-box* box (+ width (box-margin-left box) (box-margin-right box))
                             cb-height nil 0d0 0d0)))
        (t
         (resolve-edges box cb-width)
         (let ((ratio (aspect-ratio-number (sref style +aspect-ratio+))))
           (flet ((run (h)
                    (let ((*imposed-height* (imposed h)))
                      (case (box-kind box)
                        ((:flex :inline-flex)
                         (layout-flex-box box cb-width cb-height nil 0d0 0d0 nil width))
                        ((:grid :inline-grid)
                         (funcall *layout-grid-box* box cb-width cb-height nil 0d0 0d0 nil width))
                        (t
                         (setf (box-width box) width)
                         (finish-independent-block box (box-content-width box) cb-height))))))
             (cond
               ((and (realp ratio) (plusp ratio) (not (realp height))
                     (or auto-height (eq height :auto)))
                ;; aspect-ratio gives the height, unless the content is taller
                (let* ((ve (vertical-edges box))
                       (h (max 0d0 (if (border-box-p style)
                                       (- (/ width ratio) ve)
                                       (/ (- width (horizontal-edges box)) ratio))))
                       (h (clamp-height box h cb-height)))
                  (run (+ h ve))
                  (when (and (> (box-scroll-height box) (+ h 0.01d0))
                             (not (scroll-container-p style))
                             (eq (sref style +min-height+) :auto))
                    (run (or height :auto)))))
               (t (run height))))))))
    box))

(defun item-keys (box ic height cb-width cb-height)
  "The cache key parts for laying out BOX: the height key, whether its
height is automatic, and the containing block sizes that matter."
  (let* ((style (box-style box))
         (cbw (and (ic-pct-padding ic) cb-width))
         (cbh (and (ic-pct-height ic) cb-height))
         (auto-height (let ((v (sref style +height+)))
                        (or (keywordp v) (and (percentish-p v) (null cb-height)))))
         (hkey (cond ((null height) nil)
                     ((and (realp height) (ic-dependent ic)) height)
                     (auto-height nil)
                     (t :auto))))
    (values hkey auto-height cbw cbh)))

(defun layout-item (box width height cb-width cb-height)
  "Lay out the flex or grid item BOX with a border box WIDTH wide.
HEIGHT: NIL (the height that the box's style gives), :AUTO (as if its
height were auto) or the definite height of the border box.  CB-WIDTH and
CB-HEIGHT are what percentages refer to.  Nothing is done when BOX already
holds this layout.  Returns the height of the border box."
  ;; (what RELAYOUT-PART lays it out with again: the last call is the
  ;; layout that it holds)
  (setf (getf (box-plist box) :item-args) (list width height cb-width cb-height))
  (let ((ic (item-cache box)))
    (multiple-value-bind (hkey auto-height cbw cbh) (item-keys box ic height cb-width cb-height)
      (unless (and (ic-valid ic)
                   (same-size-p (ic-width ic) width) (same-size-p (ic-height ic) hkey)
                   (same-size-p (ic-cbw ic) cbw) (same-size-p (ic-cbh ic) cbh))
        (do-layout-item box width hkey cb-width cb-height auto-height)
        (setf (ic-valid ic) t (ic-width ic) width (ic-height ic) hkey
              (ic-cbw ic) cbw (ic-cbh ic) cbh
              (ic-auto-height ic) (box-height box))
        ;; (a measure: what the content needs, asked by the container.  A
        ;; layout at a height given, laid out at the height of its content
        ;; as nothing inside depends on it, is not one: HEIGHT-SIZING)
        (unless (or (realp hkey) (realp height))
          (push (cons (list width hkey cbw cbh) (box-height box)) (ic-measures ic))
          (when (nthcdr 6 (ic-measures ic))
            (setf (ic-measures ic) (subseq (ic-measures ic) 0 6)))))
      (setf (box-width box) width
            (box-height box) (if (and (realp height) (not (realp hkey)))
                                 height   ; nothing inside depends on the height
                                 (ic-auto-height ic)))
      (box-height box))))
(setf *layout-item* #'layout-item)

(defun measure-item (box width height cb-width cb-height)
  "The height of the border box of BOX when it is WIDTH wide; HEIGHT is NIL
or :AUTO as for LAYOUT-ITEM.  Does not lay the box out when the answer is
known, so the box may hold another layout afterwards."
  (let ((ic (item-cache box)))
    (multiple-value-bind (hkey auto-height cbw cbh) (item-keys box ic height cb-width cb-height)
      (declare (ignore auto-height))
      (cond ((and (ic-valid ic)
                  (same-size-p (ic-width ic) width) (same-size-p (ic-height ic) hkey)
                  (same-size-p (ic-cbw ic) cbw) (same-size-p (ic-cbh ic) cbh))
             (ic-auto-height ic))
            ((dolist (entry (ic-measures ic) nil)
               (let ((key (car entry)))
                 (when (and (same-size-p (first key) width) (eq (second key) hkey)
                            (same-size-p (third key) cbw) (same-size-p (fourth key) cbh))
                   (return (cdr entry))))))
            (t (layout-item box width height cb-width cb-height))))))
(setf *measure-item* #'measure-item)

(defun note-positioned-child (box child horizontal vertical x y width height)
  "Note the absolutely positioned CHILD of the flex or grid container BOX.
Its static position is that of a sole item aligned HORIZONTAL and VERTICAL
(:start, :center or :end) in the rectangle X, Y, WIDTH, HEIGHT of BOX's
coordinates; HEIGHT may be NIL."
  (declare (ignore box))
  (note-positioned child x y)
  (setf (getf (box-plist child) :static-alignment)
        (list horizontal vertical width height)))

(defun flex-static-alignment (box child)
  "The horizontal and vertical alignment of the static position of the
absolutely positioned CHILD of the flex container BOX."
  (let* ((style (box-style box))
         (direction (sref style +flex-direction+))
         (row (member direction '(:row :row-reverse)))
         (reverse (member direction '(:row-reverse :column-reverse)))
         (main (let ((j (sref style +justify-content+)))
                 (case j
                   ((:center :space-around :space-evenly) :center)
                   (:flex-end (if reverse :start :end))
                   (:end :end)
                   (:start :start)
                   (t (if reverse :end :start)))))
         (cross (let ((a (sref (box-style child) +align-self+))
                      (wrap-reverse (eq (sref style +flex-wrap+) :wrap-reverse)))
                  (when (eq a :auto) (setf a (sref style +align-items+)))
                  (case a
                    (:center :center)
                    (:flex-end (if wrap-reverse :start :end))
                    (:end :end)
                    (:start :start)
                    (t (if wrap-reverse :end :start))))))
    ;; right to left: the horizontal start is on the right
    (when (eq (sref style +direction+) :rtl)
      (flet ((flip (mode) (case mode (:start :end) (:end :start) (t mode))))
        (if row (setf main (flip main)) (setf cross (flip cross)))))
    (if row (values main cross) (values cross main))))

(defun gap-px (value basis)
  (if (keywordp value)
      0d0
      (max 0d0 (resolve-lp value basis 0d0))))

(declaim (inline clamp-range))
(defun clamp-range (value min max)
  (max min (if max (min value max) value)))

(defun distribute-space (mode free n)
  "For content distribution MODE of N things with FREE space: the offset
of the first and the extra space between two."
  (case mode
    ((:flex-end :end) (values free 0d0))
    (:center (values (/ free 2) 0d0))
    (:space-between (if (and (> free 0) (> n 1))
                        (values 0d0 (/ free (1- n)))
                        (values 0d0 0d0)))
    (:space-around (if (and (> free 0) (> n 0))
                       (values (/ free (* 2 n)) (/ free n))
                       (values 0d0 0d0)))
    (:space-evenly (if (and (> free 0) (> n 0))
                       (values (/ free (1+ n)) (/ free (1+ n)))
                       (values 0d0 0d0)))
    (t (values 0d0 0d0))))

(defun layout-container-box (box cb-width cb-height fctx bfc-x bfc-y shrink border-width
                             contents)
  "The part of flex and grid layout that sizes the container itself.
CONTENTS lays out the items: a function of the box, the width of its
content box, its definite content height or NIL, and its min and max
content heights; it returns the height of the content."
  (let ((style (box-style box))
        (shift 0d0))
    (resolve-edges box cb-width)
    (setf (getf (box-plist box) :float-shift) nil)
    (cond
      (border-width (setf (box-width box) border-width))
      ((or shrink
           ;; a button is as wide as its content
           (and (eq (sref style +width+) :auto) (null (box-pseudo box))
                (html-element-named (box-node box) "button")))
       (let* ((edges (horizontal-edges box))
              (width-value (sref style +width+))
              (available (max 0d0 (- cb-width edges (box-margin-left box)
                                     (box-margin-right box))))
              (width (cond ((eq width-value :auto)
                            (or (ratio-width box cb-height)
                                (shrink-to-fit-width box available)))
                           ((keywordp width-value)
                            (intrinsic-keyword-width box width-value cb-width))
                           (t (or (width-content-size width-value cb-width edges style)
                                  (shrink-to-fit-width box available))))))
         (setf (box-width box) (+ (clamp-width box width cb-width) edges))))
      (t
       (layout-block-width box cb-width cb-height)
       (when fctx
         (setf shift (avoid-floats box cb-width fctx bfc-x bfc-y)))))
    (setf (box-x box) (+ (box-margin-left box)
                         (or (getf (box-plist box) :float-shift) 0d0)))
    (let* ((content-width (max 0d0 (box-content-width box)))
           (height (specified-height box cb-height))
           ;; (aspect-ratio with an automatic height)
           (ratio-height (and (null height) (ratio-height box)))
           (definite (let ((h (or height ratio-height)))
                       (and h (clamp-height box h cb-height))))
           (min-height (clamp-height box 0d0 cb-height))
           (max-height (let ((m (clamp-height box 1d12 cb-height)))
                         (and (< m 1d11) m)))
           (content-height (funcall contents box content-width definite min-height
                                    max-height))
           (final (clamp-height box (cond (height)
                                          (ratio-height
                                           (ratio-final-height box ratio-height content-height))
                                          ;; (size containment: as if empty)
                                          ((size-contained-p box t) (contained-content-size box t))
                                          (t content-height))
                                cb-height)))
      (setf (box-height box) (+ final (vertical-edges box))
            (box-scroll-height box) (max content-height final)))
    shift))

;;; ---- flex items

(defstruct (flex-item (:conc-name fi-))
  box style
  (ml 0d0) (mr 0d0) (mt 0d0) (mb 0d0)   ; margins; auto margins are 0 until aligned
  (pb-main 0d0)              ; padding and border in the main axis
  (base 0d0)                 ; flex base size (content box)
  (hypo 0d0)                 ; hypothetical main size
  (min 0d0) (max nil)        ; min and max main sizes
  (target 0d0)               ; the main size being resolved
  (frozen nil)
  (grow 0d0) (shrink 1d0)
  (cross 0d0)                ; cross size of the border box
  (align :stretch)
  (ascent 0d0)               ; baseline alignment: margin edge to baseline
  (main-pos 0d0)             ; of the margin box, from the main start of the line
  (cross-pos 0d0))           ; of the margin box, from the cross start of the line

(defstruct (flex-line (:conc-name fl-))
  (items '())
  (cross 0d0)
  (pos 0d0)
  (ascent 0d0))

(declaim (inline fi-main-margins fi-cross-margins fi-outer-hypo fi-outer-target))
(defun fi-main-margins (fi row)
  (if row (+ (fi-ml fi) (fi-mr fi)) (+ (fi-mt fi) (fi-mb fi))))
(defun fi-cross-margins (fi row)
  (if row (+ (fi-mt fi) (fi-mb fi)) (+ (fi-ml fi) (fi-mr fi))))
(defun fi-outer-hypo (fi row)
  (+ (fi-hypo fi) (fi-pb-main fi) (fi-main-margins fi row)))
(defun fi-outer-target (fi row)
  (+ (fi-target fi) (fi-pb-main fi) (fi-main-margins fi row)))

(defun auto-margin-p (style index) (eq (sref style index) :auto))

(defun flex-item-alignment (style container-style)
  (let ((align (sref style +align-self+)))
    (when (eq align :auto) (setf align (sref container-style +align-items+)))
    (when (eq (sref container-style +flex-wrap+) :wrap-reverse)
      (case align (:start (setf align :flex-end)) (:end (setf align :flex-start))))
    (case align
      ((:normal :stretch) :stretch)
      ((:flex-start :start) :flex-start)
      ((:flex-end :end) :flex-end)
      (:center :center)
      ((:baseline :last-baseline) :baseline)
      (t :flex-start))))

(defun definite-size (style index basis extra)
  "The content-box size of the size property INDEX of STYLE, or NIL when
it is not definite."
  (let ((v (sref style index)))
    (and (not (keywordp v))
         (if (or (= index +width+) (= index +min-width+) (= index +max-width+))
             (width-content-size v basis extra style)
             (content-size v basis extra style)))))

(defun flex-row-item-sizes (fi content-width definite-height)
  "Set the flex base size and the min and max main sizes of FI in a row
container."
  (let* ((box (fi-box fi)) (style (fi-style fi)) (pb (fi-pb-main fi))
         (width-value (sref style +width+))
         (specified (definite-size style +width+ content-width pb))
         (max (let ((v (sref style +max-width+)))
                ;; (max-width: max-content ... limits the item too)
                (if (and (keywordp v) (not (eq v :none)))
                    (intrinsic-keyword-width box v content-width)
                    (definite-size style +max-width+ content-width pb))))
         (basis (sref style +flex-basis+))
         (v (if (eq basis :auto) width-value basis))
         ;; a box in a vertical writing mode: its content size is its block
         ;; size in the height of the container
         (orthogonal (and (orthogonal-root-p box)
                          (let ((*orthogonal-inline-size* definite-height))
                            (funcall *orthogonal-intrinsic-widths* box))))
         (base (or (and (not (keywordp v)) (width-content-size v content-width pb style))
                   (and (member v '(:min-content :max-content :fit-content :stretch))
                        (intrinsic-keyword-width box v content-width))
                   ;; content
                   (let ((ratio (aspect-ratio-number (sref style +aspect-ratio+))))
                     (and (realp ratio) (not (replaced-box-p box))
                          (let ((h (specified-height box definite-height)))
                            (and h (* h ratio)))))
                   orthogonal
                   (max-content-width box)))
         (min-value (sref style +min-width+))
         (min (cond ((eq min-value :auto)
                     ;; the automatic minimum size
                     (if (scroll-container-p style)
                         0d0
                         (let ((content (or orthogonal (min-content-width box))))
                           (when specified (setf content (min content specified)))
                           (when max (setf content (min content max)))
                           content)))
                    ((keywordp min-value)
                     (or (intrinsic-keyword-width box min-value content-width) 0d0))
                    (t (or (width-content-size min-value content-width pb style) 0d0)))))
    (setf (fi-base fi) (max 0d0 base) (fi-min fi) min (fi-max fi) max)))

(defun flex-column-item-width (fi content-width definite-height stretch)
  "The width of the content box of FI in a column container."
  (let* ((box (fi-box fi)) (style (fi-style fi))
         (edges (horizontal-edges box))
         (width-value (sref style +width+))
         (available (max 0d0 (- content-width edges (fi-ml fi) (fi-mr fi))))
         (ratio (aspect-ratio-number (sref style +aspect-ratio+)))
         (width
           (cond ((eq width-value :auto)
                  (cond (stretch available)
                        ((replaced-box-p box)
                         (layout-replaced-block box content-width definite-height)
                         (- (box-width box) edges))
                        ((and (realp ratio) (specified-height box definite-height))
                         (* ratio (specified-height box definite-height)))
                        (t (shrink-to-fit-width box available))))
                 ((keywordp width-value)
                  (or (intrinsic-keyword-width box width-value content-width)
                      (shrink-to-fit-width box available)))
                 (t (or (width-content-size width-value content-width edges style)
                        (shrink-to-fit-width box available))))))
    (clamp-width box width content-width)))

(defun flex-column-item-sizes (fi content-width definite-height)
  "Set the flex base size and the min and max main sizes of FI in a
column container; FI-CROSS is the width of its border box."
  (let* ((box (fi-box fi)) (style (fi-style fi)) (pb (fi-pb-main fi))
         (width (fi-cross fi))
         (height-value (sref style +height+))
         (specified (definite-size style +height+ definite-height pb))
         (max (definite-size style +max-height+ definite-height pb))
         (basis (sref style +flex-basis+))
         (v (if (eq basis :auto) height-value basis))
         (content nil))
    (flet ((content-height ()
             (or content
                 (setf content
                       (max 0d0 (- (measure-item box width :auto content-width definite-height)
                                   pb))))))
      (let* ((base (or (and (not (keywordp v)) (content-size v definite-height pb style))
                       (content-height)))
             (min-value (sref style +min-height+))
             (min (cond ((eq min-value :auto)
                         (cond ((not (member (sref style +overflow-y+) '(:visible :clip))) 0d0)
                               ((and specified (zerop specified)) 0d0)
                               (t (let ((c (content-height)))
                                    (when specified (setf c (min c specified)))
                                    (when max (setf c (min c max)))
                                    c))))
                        ((keywordp min-value) 0d0)
                        (t (or (content-size min-value definite-height pb style) 0d0)))))
        (setf (fi-base fi) (max 0d0 base) (fi-min fi) min (fi-max fi) max)))))

(defun make-flex-items (box content-width definite-height row multi)
  "The flex items of BOX in order, with their base sizes."
  (let ((items '())
        (container-style (box-style box)))
    (dolist (child (box-children box))
      (cond
        ((eq (box-kind child) :marker))
        ((absolutely-positioned-p child)
         (multiple-value-bind (horizontal vertical) (flex-static-alignment box child)
           (note-positioned-child box child horizontal vertical
                                  (box-content-x box) (box-content-y box)
                                  content-width definite-height)))
        (t
         (resolve-edges child content-width)
         (let* ((style (box-style child))
                (fi (make-flex-item
                     :box child :style style
                     :ml (box-margin-left child) :mr (box-margin-right child)
                     :mt (box-margin-top child) :mb (box-margin-bottom child)
                     :pb-main (if row (horizontal-edges child) (vertical-edges child))
                     :grow (coerce (sref style +flex-grow+) 'double-float)
                     :shrink (coerce (sref style +flex-shrink+) 'double-float)
                     :align (flex-item-alignment style container-style))))
           (cond (row (flex-row-item-sizes fi content-width definite-height))
                 (t
                  (let ((stretch (and (not multi)
                                      (eq (fi-align fi) :stretch)
                                      (not (auto-margin-p style +margin-left+))
                                      (not (auto-margin-p style +margin-right+)))))
                    (setf (fi-cross fi)
                          (+ (flex-column-item-width fi content-width definite-height stretch)
                             (horizontal-edges child))))
                  (flex-column-item-sizes fi content-width definite-height)))
           (setf (fi-hypo fi) (clamp-range (fi-base fi) (fi-min fi) (fi-max fi)))
           (push fi items)))))
    (setf items (nreverse items))
    (if (every (lambda (fi) (eql 0 (sref (fi-style fi) +order+))) items)
        items
        (stable-sort items #'< :key (lambda (fi) (sref (fi-style fi) +order+))))))

(defun flex-break-lines (items limit gap row)
  "Collect ITEMS into flex lines no longer than LIMIT (NIL: one line)."
  (cond
    ((null items) '())
    ((null limit) (list (make-flex-line :items items)))
    (t
     (let ((lines '()) (current '()) (sum 0d0))
       (dolist (fi items)
         (let ((outer (fi-outer-hypo fi row)))
           (when (and current (> (+ sum gap outer) (+ limit 0.01d0)))
             (push (make-flex-line :items (nreverse current)) lines)
             (setf current '() sum 0d0))
           (setf sum (+ sum outer (if current gap 0d0)))
           (push fi current)))
       (when current (push (make-flex-line :items (nreverse current)) lines))
       (nreverse lines)))))

(defun resolve-flexible-lengths (items inner-main gap row)
  "Section 9.7: set FI-TARGET of each of ITEMS (one line)."
  (let* ((gaps (* gap (max 0 (1- (length items)))))
         (sum-hypo (let ((s gaps)) (dolist (fi items s) (incf s (fi-outer-hypo fi row)))))
         (growing (< sum-hypo inner-main))
         (unfrozen 0)
         (flexed '()))
    (dolist (fi items)
      (let ((factor (if growing (fi-grow fi) (fi-shrink fi))))
        (cond ((or (zerop factor)
                   (if growing
                       (> (fi-base fi) (fi-hypo fi))
                       (< (fi-base fi) (fi-hypo fi))))
               (setf (fi-target fi) (fi-hypo fi) (fi-frozen fi) t))
              (t (setf (fi-target fi) (fi-base fi) (fi-frozen fi) nil)
                 (incf unfrozen)))))
    (flet ((free-space ()
             (let ((used gaps))
               (dolist (fi items)
                 (incf used (+ (if (fi-frozen fi) (fi-target fi) (fi-base fi))
                               (fi-pb-main fi) (fi-main-margins fi row))))
               (- inner-main used))))
      (let ((initial-free (free-space)))
        (loop while (plusp unfrozen)
              do (let ((free (free-space))
                       (factor-sum 0d0) (scaled-sum 0d0))
                   (dolist (fi items)
                     (unless (fi-frozen fi)
                       (incf factor-sum (if growing (fi-grow fi) (fi-shrink fi)))
                       (incf scaled-sum (* (fi-shrink fi) (fi-base fi)))))
                   (when (< factor-sum 1d0)
                     (let ((scaled (* initial-free factor-sum)))
                       (when (< (abs scaled) (abs free)) (setf free scaled))))
                   ;; distribute the free space
                   (dolist (fi items)
                     (unless (fi-frozen fi)
                       (setf (fi-target fi)
                             (cond ((and growing (> free 0) (> factor-sum 0))
                                    (+ (fi-base fi) (* free (/ (fi-grow fi) factor-sum))))
                                   ((and (not growing) (< free 0) (> scaled-sum 0))
                                    (+ (fi-base fi)
                                       (* free (/ (* (fi-shrink fi) (fi-base fi))
                                                  scaled-sum))))
                                   (t (fi-base fi))))))
                   ;; fix min and max violations
                   (let ((total 0d0))
                     (dolist (fi items)
                       (unless (fi-frozen fi)
                         (let ((clamped (max 0d0 (clamp-range (fi-target fi) (fi-min fi)
                                                              (fi-max fi)))))
                           (incf total (- clamped (fi-target fi))))))
                     (dolist (fi items)
                       (unless (fi-frozen fi)
                         (let* ((clamped (max 0d0 (clamp-range (fi-target fi) (fi-min fi)
                                                               (fi-max fi))))
                                (violation (- clamped (fi-target fi))))
                           (when (or (< (abs total) 1d-7)
                                     (and (plusp total) (> violation 1d-9))
                                     (and (minusp total) (< violation -1d-9)))
                             (when (and (zerop violation)
                                        (> (abs (- clamped (fi-base fi))) (/ 1d0 64)))
                               (push fi flexed))
                             (setf (fi-target fi) clamped (fi-frozen fi) t)
                             (decf unfrozen))))))))))
    ;; the sizes that flexing gave are in 1/64px (not those of the
    ;; content, or of a min or max, or ones that a rounding error of the
    ;; content shrank, which would then wrap)
    (dolist (fi flexed)
      (setf (fi-target fi) (layout-unit (fi-target fi))))
    items))

(defun flex-cross-size-auto-p (fi row definite-height)
  "True when the cross size property of FI is auto, so that it stretches.
(A percentage of an indefinite height is laid out as auto but does not
stretch.)"
  (declare (ignore definite-height))
  (eq (sref (fi-style fi) (if row +height+ +width+)) :auto))

(defun layout-flex-contents (box content-width definite-height min-height max-height)
  "Lay out the items of the flex container BOX, whose content box is
CONTENT-WIDTH wide and DEFINITE-HEIGHT (or NIL) high.  Returns the height
of the content."
  (let* ((style (box-style box))
         (direction (sref style +flex-direction+))
         (row (and (member direction '(:row :row-reverse)) t))
         (main-reverse (member direction '(:row-reverse :column-reverse)))
         (wrap (sref style +flex-wrap+))
         (multi (not (eq wrap :nowrap)))
         (wrap-reverse (eq wrap :wrap-reverse))
         ;; right to left: a row starts on the right, and the columns
         ;; are put from the right
         (rtl (eq (sref style +direction+) :rtl))
         (flip-main (if (and row rtl) (not main-reverse) main-reverse))
         (flip-cross (if (and (not row) rtl) (not wrap-reverse) wrap-reverse))
         (main-gap (gap-px (sref style (if row +column-gap+ +row-gap+))
                           (if row content-width definite-height)))
         (cross-gap (gap-px (sref style (if row +row-gap+ +column-gap+))
                            (if row definite-height content-width)))
         (items (make-flex-items box content-width definite-height row multi))
         (inner-main (if row content-width definite-height))
         (inner-cross (if row definite-height content-width))
         (lines (flex-break-lines items
                                  (cond ((not multi) nil)
                                        (row content-width)
                                        (t (or definite-height max-height)))
                                  main-gap row))
         (content-main 0d0))
    (setf (box-lines box) '()
          (box-baseline box) nil)
    ;; the main size of a column container with an automatic height
    (dolist (line lines)
      (let ((sum (* main-gap (max 0 (1- (length (fl-items line)))))))
        (dolist (fi (fl-items line)) (incf sum (fi-outer-hypo fi row)))
        (setf content-main (max content-main sum))))
    (unless inner-main
      (setf inner-main (clamp-range content-main min-height max-height)))
    ;; main sizes
    (dolist (line lines)
      (resolve-flexible-lengths (fl-items line) inner-main main-gap row))
    ;; hypothetical cross sizes
    (when row
      (dolist (fi items)
        (let ((width (+ (fi-target fi) (fi-pb-main fi))))
          (cond ((and (eq (fi-align fi) :baseline)
                      (not (auto-margin-p (fi-style fi) +margin-top+))
                      (not (auto-margin-p (fi-style fi) +margin-bottom+)))
                 (layout-item (fi-box fi) width nil content-width definite-height)
                 (setf (fi-cross fi) (box-height (fi-box fi))
                       (fi-ascent fi) (+ (fi-mt fi)
                                         (or (box-first-baseline (fi-box fi))
                                             (box-height (fi-box fi))))))
                (t
                 (when (eq (fi-align fi) :baseline) (setf (fi-align fi) :flex-start))
                 (setf (fi-cross fi)
                       (measure-item (fi-box fi) width nil content-width definite-height)))))))
    (unless row
      (dolist (fi items)
        (when (eq (fi-align fi) :baseline) (setf (fi-align fi) :flex-start))))
    ;; cross sizes of the lines
    (dolist (line lines)
      (let ((largest 0d0) (ascent 0d0) (descent 0d0))
        (dolist (fi (fl-items line))
          (let ((outer (+ (fi-cross fi) (fi-cross-margins fi row))))
            (cond ((eq (fi-align fi) :baseline)
                   (setf ascent (max ascent (fi-ascent fi))
                         descent (max descent (- outer (fi-ascent fi)))))
                  (t (setf largest (max largest outer))))))
        (setf (fl-ascent line) ascent
              (fl-cross line) (max 0d0 largest (+ ascent descent)))))
    (when (and (not multi) lines)
      (let ((line (first lines)))
        (setf (fl-cross line)
              (or inner-cross (clamp-range (fl-cross line) min-height max-height)))))
    (let* ((count (length lines))
           (total (let ((s (* cross-gap (max 0 (1- count)))))
                    (dolist (line lines s) (incf s (fl-cross line)))))
           (container-cross (or inner-cross (clamp-range total min-height max-height)))
           (free (- container-cross total))
           (align-content (let ((v (sref style +align-content+)))
                            (when wrap-reverse
                              (case v (:start (setf v :flex-end)) (:end (setf v :flex-start))))
                            v)))
      ;; align-content
      (when (and multi lines)
        (when (and (member align-content '(:normal :stretch)) (> free 0))
          (dolist (line lines) (incf (fl-cross line) (/ free count)))
          (setf free 0d0))
        (multiple-value-bind (start between) (distribute-space align-content free count)
          (let ((pos start))
            (dolist (line lines)
              (setf (fl-pos line) pos)
              (incf pos (+ (fl-cross line) between cross-gap))))))
      (dolist (line lines)
        ;; the main axis: auto margins and justify-content
        (let* ((line-items (fl-items line))
               (n (length line-items))
               (used (let ((s (* main-gap (max 0 (1- n)))))
                       (dolist (fi line-items s) (incf s (fi-outer-target fi row)))))
               (free (- inner-main used))
               (autos 0)
               (start-index (if row +margin-left+ +margin-top+))
               (end-index (if row +margin-right+ +margin-bottom+)))
          (dolist (fi line-items)
            (when (auto-margin-p (fi-style fi) start-index) (incf autos))
            (when (auto-margin-p (fi-style fi) end-index) (incf autos)))
          (multiple-value-bind (start between)
              (cond ((and (plusp autos) (> free 0))
                     (let ((share (/ free autos)))
                       (dolist (fi line-items)
                         (when (auto-margin-p (fi-style fi) start-index)
                           (if row (setf (fi-ml fi) share) (setf (fi-mt fi) share)))
                         (when (auto-margin-p (fi-style fi) end-index)
                           (if row (setf (fi-mr fi) share) (setf (fi-mb fi) share)))))
                     (values 0d0 0d0))
                    (t
                     (let ((justify (sref style +justify-content+)))
                       (when main-reverse
                         (case justify
                           (:start (setf justify :flex-end))
                           (:end (setf justify :flex-start))))
                       (distribute-space justify free n))))
            (let ((pos start))
              (dolist (fi line-items)
                (setf (fi-main-pos fi) pos)
                (incf pos (+ (fi-outer-target fi row) between main-gap))))))
        ;; the cross axis
        (dolist (fi (fl-items line))
          (let* ((child (fi-box fi))
                 (child-style (fi-style fi))
                 (line-cross (fl-cross line))
                 (start-index (if row +margin-top+ +margin-left+))
                 (end-index (if row +margin-bottom+ +margin-right+))
                 (start-auto (auto-margin-p child-style start-index))
                 (end-auto (auto-margin-p child-style end-index))
                 (stretch (and (eq (fi-align fi) :stretch)
                               (not start-auto) (not end-auto)
                               (flex-cross-size-auto-p fi row definite-height))))
            (cond
              (row
               (let ((width (+ (fi-target fi) (fi-pb-main fi)))
                     (edges (vertical-edges child)))
                 (layout-item child width
                              (and stretch
                                   (+ (clamp-height child
                                                    (max 0d0 (- line-cross (fi-cross-margins fi t)
                                                                edges))
                                                    definite-height)
                                      edges))
                              content-width definite-height)
                 (setf (fi-cross fi) (box-height child))))
              (t
               (let ((edges (horizontal-edges child)))
                 (when stretch
                   (setf (fi-cross fi)
                         (+ (clamp-width child
                                         (max 0d0 (- line-cross (fi-cross-margins fi nil) edges))
                                         content-width)
                            edges)))
                 (layout-item child (fi-cross fi) (+ (fi-target fi) (fi-pb-main fi))
                              content-width definite-height))))
            (let ((free (- line-cross (fi-cross fi) (fi-cross-margins fi row))))
              (setf (fi-cross-pos fi)
                    (cond
                      ((or start-auto end-auto)
                       (when (> free 0)
                         (let ((start (cond ((and start-auto end-auto) (/ free 2))
                                            (start-auto free)
                                            (t 0d0)))
                               (end (cond ((and start-auto end-auto) (/ free 2))
                                          (end-auto free)
                                          (t 0d0))))
                           (cond (row (when start-auto (setf (fi-mt fi) start))
                                      (when end-auto (setf (fi-mb fi) end)))
                                 (t (when start-auto (setf (fi-ml fi) start))
                                    (when end-auto (setf (fi-mr fi) end))))))
                       0d0)
                      (t (ecase (fi-align fi)
                           ((:flex-start :stretch) 0d0)
                           (:flex-end free)
                           (:center (/ free 2))
                           (:baseline (- (fl-ascent line) (fi-ascent fi))))))))))
        ;; positions
        (dolist (fi (fl-items line))
          (let* ((child (fi-box fi))
                 (outer-main (fi-outer-target fi row))
                 (outer-cross (+ (fi-cross fi) (fi-cross-margins fi row)))
                 (main (if flip-main
                           (- inner-main (fi-main-pos fi) outer-main)
                           (fi-main-pos fi)))
                 (cross (let ((c (+ (fl-pos line) (fi-cross-pos fi))))
                          (if flip-cross
                              (- container-cross c outer-cross)
                              c))))
            (setf (box-margin-left child) (fi-ml fi) (box-margin-right child) (fi-mr fi)
                  (box-margin-top child) (fi-mt fi) (box-margin-bottom child) (fi-mb fi))
            (cond (row
                   (setf (box-x child) (+ (box-content-x box) main (fi-ml fi))
                         (box-y child) (+ (box-content-y box) cross (fi-mt fi))))
                  (t
                   (setf (box-x child) (+ (box-content-x box) cross (fi-ml fi))
                         (box-y child) (+ (box-content-y box) main (fi-mt fi))))))))
      ;; the baseline of the container: that of the first item
      (when lines
        (let* ((line-items (fl-items (first lines)))
               (fi (or (find :baseline line-items :key #'fi-align) (first line-items)))
               (child (fi-box fi)))
          (setf (box-baseline box)
                (+ (box-y child) (or (box-first-baseline child) (box-height child))))))
      ;; the static positions of absolutely positioned children refer to
      ;; the final height
      (dolist (child (box-children box))
        (let ((alignment (getf (box-plist child) :static-alignment)))
          (when alignment
            (setf (fourth alignment) (if row container-cross inner-main)))))
      (if row total content-main))))

(defun layout-flex-box (box cb-width cb-height fctx bfc-x bfc-y &optional shrink border-width)
  "Lay out the flex container BOX (kind :flex or :inline-flex).  Like
LAYOUT-BLOCK it sets the size, margins and x of BOX and returns the
clearance.  SHRINK: the width is shrink-to-fit when auto (a float, an
inline-flex, an absolutely positioned box).  BORDER-WIDTH: the width of
the border box is given (the box is stretched by its container)."
  (layout-container-box box cb-width cb-height fctx bfc-x bfc-y shrink border-width
                        #'layout-flex-contents))
(setf *layout-flex-box* #'layout-flex-box)

(defun flex-item-contribution (child which row)
  "The min-content or max-content contribution (WHICH: :min or :max) of
the flex item CHILD to the width of its container.  In a row container an
item that cannot grow is no wider than its flex base size, and one that
cannot shrink is no narrower."
  (let* ((style (box-style child))
         (outer (outer-intrinsic-width child which))
         (basis (sref style +flex-basis+)))
    (if (not (and row (floatp basis)))
        outer
        (let* ((pb (horizontal-padding-border style))
               (extra (+ pb (horizontal-margins style)))
               (content (- outer extra))
               (base (content-box-width basis style pb))
               (min-value (sref style +min-width+))
               (max-value (sref style +max-width+))
               (width-value (sref style +width+)))
          (flet ((content-box (v) (content-box-width v style pb)))
            (when (zerop (sref style +flex-grow+)) (setf content (min content base)))
            (when (zerop (sref style +flex-shrink+)) (setf content (max content base)))
            (when (floatp max-value) (setf content (min content (content-box max-value))))
            (setf content
                  (max content
                       (cond ((floatp min-value) (content-box min-value))
                             ((and (eq min-value :auto) (not (scroll-container-p style)))
                              (let ((m (min-content-width child)))
                                (when (floatp width-value)
                                  (setf m (min m (content-box width-value))))
                                (when (floatp max-value)
                                  (setf m (min m (content-box max-value))))
                                m))
                             (t 0d0)))))
          (+ content extra)))))

(defun flex-intrinsic-widths (box)
  "Min-content and max-content widths of the content box of the flex container BOX."
  (let* ((style (box-style box))
         (row (member (sref style +flex-direction+) '(:row :row-reverse)))
         (multi (not (eq (sref style +flex-wrap+) :nowrap)))
         (gap (let ((g (sref style +column-gap+))) (if (floatp g) g 0d0)))
         (min 0d0) (max 0d0) (n 0))
    (dolist (child (box-children box))
      (unless (or (eq (box-kind child) :marker) (absolutely-positioned-p child))
        (let ((child-min (flex-item-contribution child :min row))
              (child-max (flex-item-contribution child :max row)))
          (incf n)
          (cond (row
                 (incf max child-max)
                 (if multi
                     (setf min (max min child-min))
                     (incf min child-min)))
                (t (setf min (max min child-min)
                         max (max max child-max)))))))
    (when (and row (> n 1))
      (incf max (* gap (1- n)))
      (unless multi (incf min (* gap (1- n)))))
    (values min max)))
(setf *flex-intrinsic-widths* #'flex-intrinsic-widths)
