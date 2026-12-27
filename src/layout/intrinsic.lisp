;;;; Intrinsic sizes (min-content and max-content widths) and replaced
;;;; elements.

(defpackage :clairn/layout/intrinsic
  (:use :cl :clairn/util)
  (:import-from :clairn/layout/box #:*intrinsic-depth* #:box #:box-children #:box-height #:box-image
                #:box-kind #:box-margin-left #:box-margin-right #:box-max-content #:box-min-content
                #:box-node #:box-plist #:box-pseudo #:box-style #:box-width #:box-x
                #:font-line-height #:sref #:style-font)
  (:import-from :clairn/layout/tree #:contained-axes #:control-natural-size #:html-element-named
                #:out-of-flow-p #:size-contained-p)
  (:import-from :clairn/layout/sizing #:border-box-p #:box-aspect-ratio #:clamp-height
                #:content-box-width #:content-size #:distribute-auto-margins
                #:element-scrollbar-gutter #:gutter-width #:has-inline-content-p #:horizontal-edges
                #:nested-root-p #:orthogonal-root-p #:ratio-width #:resolve-edges #:vertical-edges)
  (:import-from :clairn/css #:+aspect-ratio+ #:+overflow-y+ #:+border-bottom-width+
                #:+border-left-width+ #:+border-right-width+ #:+border-top-width+
                #:+contain-intrinsic-height+ #:+contain-intrinsic-width+ #:+container-type+
                #:+float+ #:+height+ #:+margin-left+ #:+margin-right+ #:+max-height+
                #:+max-width+ #:+min-height+ #:+min-width+ #:+padding-bottom+ #:+padding-left+
                #:+padding-right+ #:+padding-top+ #:+position+ #:+width+ #:aspect-ratio-number
                #:pct-p #:token-number-p #:tokenize)
  (:import-from :clairn/dom #:element-namespace #:element-p #:get-attribute #:node-plist)
  (:import-from :clairn/platform)
  (:import-from :clairn/native-element)
  (:export #:*flex-intrinsic-widths* #:*grid-intrinsic-widths* #:*inline-intrinsic-widths*
           #:*layout-ruby* #:*nested-horizontal-intrinsic-widths* #:*orthogonal-intrinsic-widths*
           #:*table-intrinsic-widths* #:block-intrinsic-after-child-change #:clamp-width
           #:contained-content-size #:edge-sum #:ensure-intrinsic #:horizontal-margins
           #:horizontal-padding-border #:intrinsic-keyword-width #:layout-replaced-block
           #:max-content-width #:min-content-width #:outer-intrinsic-width #:replaced-ratio
           #:text-field-width #:width-content-size))
(in-package :clairn/layout/intrinsic)

;;; ---- the functions of files loaded later that this file calls: those
;;; files call the functions here, so they set these variables when loaded
;;; (docs/packages.md)

(defvar *flex-intrinsic-widths* nil "FLEX-INTRINSIC-WIDTHS of flex.lisp.")
(defvar *grid-intrinsic-widths* nil "GRID-INTRINSIC-WIDTHS of grid.lisp.")
(defvar *inline-intrinsic-widths* nil "INLINE-INTRINSIC-WIDTHS of inline.lisp.")
(defvar *layout-ruby* nil "LAYOUT-RUBY of inline.lisp.")
(defvar *table-intrinsic-widths* nil "TABLE-INTRINSIC-WIDTHS of table.lisp.")
(defvar *nested-horizontal-intrinsic-widths* nil
  "NESTED-HORIZONTAL-INTRINSIC-WIDTHS of vertical.lisp.")
(defvar *orthogonal-intrinsic-widths* nil "ORTHOGONAL-INTRINSIC-WIDTHS of vertical.lisp.")

(defun fixed-length (value)
  "The px of a computed length that is not a percentage; else NIL."
  (and (floatp value) value))

(defun edge-sum (style &rest indices)
  "Sum of the non-percentage lengths of the properties INDICES in STYLE."
  (let ((sum 0d0))
    (dolist (i indices sum)
      (let ((v (sref style i)))
        (when (floatp v) (incf sum v))))))

(defun horizontal-padding-border (style)
  "The padding and border of STYLE on the left and right, with the
gutters that scrollbar-gutter keeps."
  (multiple-value-bind (left right) (element-scrollbar-gutter style)
    (+ (edge-sum style +padding-left+ +padding-right+ +border-left-width+ +border-right-width+)
       left right)))

(defun vertical-padding-border (style)
  "The padding and border of STYLE at the top and the bottom."
  (edge-sum style +padding-top+ +padding-bottom+ +border-top-width+ +border-bottom-width+))

(defun horizontal-margins (style)
  (edge-sum style +margin-left+ +margin-right+))

(defun outer-intrinsic-width (box which &optional intrinsic)
  "The WHICH (:min or :max) content contribution of BOX: its intrinsic
width with padding, border and margins, or its fixed width.  INTRINSIC:
the WHICH intrinsic width of BOX to use in place of its own (that it had)."
  (let* ((style (box-style box))
         (padding-border (horizontal-padding-border style))
         (width-value (sref style +width+))
         (specified (and (floatp width-value)
                         (content-box-width width-value style padding-border)))
         (content (or specified
                      intrinsic
                      (if (eq which :min) (min-content-width box) (max-content-width box))))
         (min-value (sref style +min-width+))
         (max-value (sref style +max-width+)))
    ;; a replaced box with a percentage width or max-width can shrink to
    ;; nothing (the percentage is resolved against zero for its min-content
    ;; contribution: CSS Sizing 3, 5.2.2)
    (when (and (eq which :min)
               (member (box-kind box) '(:replaced :inline-replaced))
               (or (pct-p width-value) (pct-p max-value)))
      (setf content 0d0))
    (when (floatp max-value)
      (setf content (min content (content-box-width max-value style padding-border))))
    (when (floatp min-value)
      (setf content (max content (content-box-width min-value style padding-border))))
    ;; min-width: max-content (Primer's buttons) or min-content
    (case min-value
      (:max-content (setf content (max content (max-content-width box))))
      (:min-content (setf content (max content (min-content-width box)))))
    ;; a table is never narrower than its content
    (when (and specified (member (box-kind box) '(:table :inline-table)))
      (setf content (max content (min-content-width box))))
    (+ content padding-border (horizontal-margins style))))

(defun block-children-intrinsic (box which)
  (let ((widest 0d0) (float-run 0d0))
    (dolist (child (box-children box))
      (cond ((eq (box-kind child) :marker))
            ((member (sref (box-style child) +position+) '(:absolute :fixed)))
            ((not (eq (sref (box-style child) +float+) :none))
             ;; floats sit side by side when there is room
             (let ((w (outer-intrinsic-width child which)))
               (if (eq which :max)
                   (progn (incf float-run w) (setf widest (max widest float-run)))
                   (setf widest (max widest w)))))
            (t
             (setf float-run 0d0)
             (setf widest (max widest (outer-intrinsic-width child which))))))
    widest))

;;; When one child of a block changes its intrinsic widths, those of the
;;; block follow from its old ones without going over the other children
;;; (a body of 10,000 lines: RELAYOUT-PARTS after a character is typed).

(defun plain-child-contribution-p (box)
  "True when BOX counts in BLOCK-CHILDREN-INTRINSIC as one in-flow box,
by its intrinsic widths alone."
  (let ((style (box-style box)))
    (and style
         (not (member (box-kind box) '(:marker :table :inline-table)))
         (not (out-of-flow-p box))
         (not (member (sref style +min-width+) '(:max-content :min-content))))))

(defun block-intrinsic-after-child-change (box old-child old-min old-max child old-box-min old-box-max)
  "CHILD of the block BOX had the intrinsic widths OLD-MIN and OLD-MAX as
OLD-CHILD (the box it replaced, or CHILD itself) and BOX had OLD-BOX-MIN
and OLD-BOX-MAX: sets the intrinsic widths of BOX from them and returns
true when that is the same as going over its children (CHILD did not
shrink from being the widest), else NIL."
  (when (and (eq (box-kind box) :block)
             (box-style box)
             (null (getf (box-plist box) :field-size))
             (null (box-aspect-ratio box))
             (not (control-natural-size box))
             (not (size-contained-p box))
             (box-children box)
             (not (has-inline-content-p box))
             (plain-child-contribution-p old-child)
             (plain-child-contribution-p child))
    (flet ((after (which old-intrinsic old-value)
             (let ((was (outer-intrinsic-width old-child which old-intrinsic))
                   (now (outer-intrinsic-width child which)))
               (cond ((>= now was) (max old-value now))
                     ((< was old-value) old-value)
                     (t nil)))))
      (let* ((min (after :min old-min old-box-min))
             (max (and min (after :max old-max old-box-max))))
        (when max
          (setf (box-min-content box) min
                (box-max-content box) (max min max))
          t)))))

(defun contained-content-size (box block)
  "The width (the height with BLOCK) of the content box of the
size-contained BOX: that of its contain-intrinsic-width (height); for auto,
the size it had when it was last laid out with its contents (:CV-REMEMBERED
of its element), else the length."
  (let ((value (sref (box-style box)
                     (if block +contain-intrinsic-height+ +contain-intrinsic-width+))))
    (cond ((realp value) (coerce value 'double-float))
          ((consp value)
           (let* ((node (box-node box))
                  (remembered (and (null (box-pseudo box)) (element-p node)
                                   (getf (clairn/dom:node-plist node) :cv-remembered))))
             (cond (remembered (if block (cdr remembered) (car remembered)))
                   ((realp (cdr value)) (coerce (cdr value) 'double-float))
                   (t 0d0))))
          (t 0d0))))

(defun compute-intrinsic-widths (box)
  "Min-content and max-content widths of the content box of BOX."
  ;; (a drop-down list or a date input: the width its contents gave it,
  ;; along its inline axis)
  (let ((width (getf (box-plist box) :control-width)))
    (when width
      (return-from compute-intrinsic-widths (values width width))))
  (let ((natural (control-natural-size box)))
    (when natural
      (return-from compute-intrinsic-widths (values natural natural))))
  (when (size-contained-p box)
    ;; inline-size containment: sized as if it were empty (but for
    ;; contain-intrinsic-width)
    (let ((w (contained-content-size box nil)))
      (return-from compute-intrinsic-widths (values w w))))
  ;; aspect-ratio with a definite height: both are the width that the ratio
  ;; gives (as Chrome; the content does not widen it)
  (let ((w (and (box-aspect-ratio box) (ratio-width box nil))))
    (when w
      (return-from compute-intrinsic-widths (values w w))))
  (when (orthogonal-root-p box)
    (return-from compute-intrinsic-widths (funcall *orthogonal-intrinsic-widths* box)))
  (when (nested-root-p box)
    (return-from compute-intrinsic-widths (funcall *nested-horizontal-intrinsic-widths* box)))
  (case (box-kind box)
    ((:replaced :inline-replaced)
     (let ((w (replaced-intrinsic-width box)))
       (values (if (pct-p (sref (box-style box) +max-width+)) 0d0 w) w)))
    ((:table :inline-table) (funcall *table-intrinsic-widths* box))
    ((:flex :inline-flex) (funcall *flex-intrinsic-widths* box))
    ((:grid :inline-grid) (funcall *grid-intrinsic-widths* box))
    (:ruby (funcall *layout-ruby* box 0d0) (values (box-width box) (box-width box)))
    (t
     (cond ((getf (box-plist box) :field-size)
            ;; a text field: its intrinsic width (it can shrink when its
            ;; width is a percentage, like an image)
            (let ((w (text-field-width box)))
              (values (if (or (pct-p (sref (box-style box) +width+))
                              (pct-p (sref (box-style box) +max-width+)))
                          0d0
                          w)
                      w)))
           ((null (box-children box)) (values 0d0 0d0))
           ((has-inline-content-p box) (funcall *inline-intrinsic-widths* box))
           (t (values (block-children-intrinsic box :min)
                      (block-children-intrinsic box :max)))))))

(defun text-field-width (box)
  "The intrinsic content width of the text field or the textarea BOX."
  (if (getf (box-plist box) :field-area)
      ;; (as Chrome: with the room of a scroll bar unless the overflow in
      ;; the block direction is hidden)
      (- (clairn/platform:text-area-width (style-font (box-style box))
                                          (getf (box-plist box) :field-size))
         (if (member (sref (box-style box) +overflow-y+) '(:hidden :clip)) 15d0 0d0))
      (clairn/platform:text-control-width (style-font (box-style box))
                                          (getf (box-plist box) :field-size))))

(defun ensure-intrinsic (box)
  (unless (box-min-content box)
    (multiple-value-bind (min max) (let ((*intrinsic-depth* (1+ *intrinsic-depth*)))
                                     (compute-intrinsic-widths box))
      (setf (box-min-content box) min
            (box-max-content box) (max min max)))))

(defun note-intrinsic-use (box)
  ;; the layout itself (not the intrinsic widths of a container) uses the
  ;; intrinsic widths of BOX: when they change, the layout does
  ;; (RELAYOUT-PARTS)
  (when (zerop *intrinsic-depth*)
    (setf (getf (box-plist box) :intrinsic-used) t)))

(defun min-content-width (box)
  (note-intrinsic-use box)
  (ensure-intrinsic box)
  (box-min-content box))

(defun max-content-width (box)
  (note-intrinsic-use box)
  (ensure-intrinsic box)
  (box-max-content box))

;;; ---- replaced elements

(defun attribute-pixels (element name)
  (let ((v (and (element-p element) (get-attribute element name))))
    (and v
         (let ((n (parse-integer v :junk-allowed t)))
           (and n (>= n 0) (not (find #\% v)) (coerce n 'double-float))))))

(defun replaced-natural-size (box)
  "The natural width, height and aspect ratio of the replaced BOX; each
may be NIL.  Under size containment (container-type) it has no aspect
ratio, and a natural size of 0 in the contained axes."
  (multiple-value-bind (w h ratio) (uncontained-replaced-natural-size box)
    (let ((style (box-style box)))
      (if (or (null style) (eq (sref style +container-type+) :normal))
          (values w h ratio)
          (let ((axes (contained-axes style)))
            (if axes
                (values (if (member :width axes) 0d0 w) (if (member :height axes) 0d0 h) nil)
                (values w h ratio)))))))

(defun uncontained-replaced-natural-size (box)
  (let ((node (box-node box))
        (image (box-image box)))
    (cond
      ((clairn/native-element:native-element-p node)
       ;; (the size that its object says it has, if any)
       (multiple-value-bind (w h)
           (clairn/native-element:native-intrinsic-size (clairn/native-element:native-object node))
         (let ((w (and (realp w) (coerce w 'double-float)))
               (h (and (realp h) (coerce h 'double-float))))
           (values w h (and w h (plusp h) (/ w h))))))
      (image
       (let* ((density (getf (box-plist box) :image-density 1d0))
              (w (/ (coerce (clairn/platform:image-width image) 'double-float) density))
              (h (/ (coerce (clairn/platform:image-height image) 'double-float) density)))
         (values w h (if (plusp h) (/ w h) nil))))
      ((and (element-p node) (eq (clairn/dom:element-namespace node) :svg))
       (let ((w (attribute-pixels node "width")) (h (attribute-pixels node "height"))
             (view-box (get-attribute node "viewBox")))
         (let ((ratio (cond ((and w h (plusp w) (plusp h)) (/ w h))
                            (view-box
                             (let ((numbers (mapcar (lambda (s) (handler-case (parse-css-number s) (error () nil)))
                                                    (split-ascii-whitespace
                                                     (substitute #\Space #\, view-box)))))
                               (and (= (length numbers) 4) (every #'realp numbers)
                                    (plusp (third numbers)) (plusp (fourth numbers))
                                    (/ (third numbers) (fourth numbers)))))
                            (t nil))))
           (values (or w (and (null ratio) 300d0)) (or h (and (null ratio) 150d0)) ratio))))
      ((html-element-named node "iframe" "embed" "object")
       ;; no natural size or ratio: the default object size (its width and
       ;; height attributes are presentational hints for the properties)
       (values 300d0 150d0 nil))
      ((html-element-named node "video")
       ;; the size of the video once its metadata are loaded (a poster frame
       ;; that shows is the box's image, above); before, 300x150 without a
       ;; ratio (as Chrome)
       (let ((size (getf (clairn/dom:node-plist node) :video-size)))
         (if (and size (plusp (car size)) (plusp (cdr size)))
             (let ((w (coerce (car size) 'double-float)) (h (coerce (cdr size) 'double-float)))
               (values w h (/ w h)))
             (values (or (attribute-pixels node "width") 300d0)
                     (or (attribute-pixels node "height") 150d0)
                     nil))))
      ((html-element-named node "canvas")
       (let ((w (or (attribute-pixels node "width") 300d0))
             (h (or (attribute-pixels node "height") 150d0)))
         (values w h (if (and (plusp w) (plusp h)) (/ w h) nil))))
      ((html-element-named node "audio") (values 300d0 54d0 nil))
      ((html-element-named node "img" "input")
       ;; an image that is not loaded: the size of its alt text, or nothing
       (let ((alt (get-attribute node "alt")))
         (if (and alt (plusp (length alt)) (not (getf (box-plist box) :loading))
                  ;; (a lazy image that is not fetched yet: nothing, as Chrome)
                  (not (getf (clairn/dom:node-plist node) :lazy-deferred)))
             (let ((font (style-font (box-style box))))
               (values (min 400d0 (clairn/platform:text-width font alt))
                       (font-line-height (box-style box) font)
                       nil))
             (values 0d0 0d0 nil))))
      (t (values 0d0 0d0 nil)))))

(defun parse-css-number (string)
  (let ((tokens (tokenize string)))
    (and (= (length tokens) 1) (token-number-p (svref tokens 0))
         (coerce (cdr (svref tokens 0)) 'double-float))))

(defun specified-ratio-p (style)
  "True when the aspect-ratio of STYLE is a ratio without auto: it is the
ratio of a replaced box, in place of its natural one (CSS Sizing 4, 7.1)."
  (let ((value (sref style +aspect-ratio+)))
    (and (consp value) (not (eq (first value) :auto)))))

(defun replaced-ratio (box)
  "The aspect ratio (width / height) of the replaced BOX, or NIL: that of
aspect-ratio when it has no auto, else its natural one, else that of
aspect-ratio (auto <ratio>)."
  (let* ((style (box-style box))
         (value (aspect-ratio-number (sref style +aspect-ratio+)))
         (given (and (realp value) (plusp value) value)))
    (if (and given (specified-ratio-p style))
        given
        (or (nth-value 2 (replaced-natural-size box)) given))))

(defun replaced-intrinsic-width (box)
  (let* ((style (box-style box))
         (width (sref style +width+))
         (height (sref style +height+)))
    (multiple-value-bind (nw nh) (replaced-natural-size box)
      (let ((ratio (replaced-ratio box)))
        (cond ((floatp width)
               (if (border-box-p style)
                   (max 0d0 (- width (horizontal-padding-border style)))
                   width))
              (t
               ;; an automatic width follows the height through the ratio
               ;; when min-height or max-height changes it (as
               ;; LAYOUT-REPLACED-BLOCK)
               (let ((w (if (and (floatp height) ratio)
                            (* height ratio)
                            (or nw (and nh ratio (* nh ratio)) 300d0)))
                     (min-height (sref style +min-height+))
                     (max-height (sref style +max-height+)))
                 (flet ((limit (h)
                          (* ratio (if (border-box-p style)
                                       (max 0d0 (- h (vertical-padding-border style)))
                                       h))))
                   (when (and ratio (floatp max-height)) (setf w (min w (limit max-height))))
                   (when (and ratio (floatp min-height)) (setf w (max w (limit min-height))))
                   w))))))))

(defun layout-replaced-block (box cb-width cb-height)
  "Size the replaced BOX (CSS 2.1, 10.3.2 and 10.6.2)."
  (resolve-edges box cb-width)
  (let* ((style (box-style box))
         (h-edges (horizontal-edges box))
         (v-edges (vertical-edges box))
         (width-value (sref style +width+))
         (height-value (sref style +height+)))
    (multiple-value-bind (nw nh) (replaced-natural-size box)
      (let ((ratio (replaced-ratio box))
            (width (and (not (keywordp width-value))
                        (content-size width-value cb-width h-edges style)))
            (height (and (not (keywordp height-value))
                         (content-size height-value cb-height v-edges style))))
        (when (and (eq width-value :stretch) (null width))
          (setf width (max 0d0 (- cb-width h-edges (box-margin-left box)
                                  (box-margin-right box)))))
        (cond ((and width height))
              (width (setf height (cond (ratio (/ width ratio))
                                        (nh nh)
                                        (t 150d0))))
              (height (setf width (cond (ratio (* height ratio))
                                        (nw nw)
                                        (t 300d0))))
              (t
               (setf width (or nw (and nh ratio (* nh ratio))
                               (and ratio (min 300d0 cb-width)) 300d0)
                     ;; (a ratio given without auto: the height is the width's)
                     height (or (and ratio (specified-ratio-p style) (/ width ratio))
                                nh (and ratio (/ width ratio)) 150d0))
               ;; a natural size with only a ratio fills the available width
               (when (and (null nw) (null nh) ratio)
                 (setf width (max 0d0 (- cb-width h-edges (box-margin-left box)
                                         (box-margin-right box)))
                       height (/ width ratio)))))
        ;; min and max sizes, keeping the ratio when the size was automatic
        (let ((clamped-width (clamp-width box width cb-width)))
          (when (and (/= clamped-width width) ratio (keywordp height-value))
            (setf height (/ clamped-width ratio)))
          (setf width clamped-width))
        (let ((clamped-height (clamp-height box height cb-height)))
          (when (and (/= clamped-height height) ratio (keywordp width-value))
            (setf width (clamp-width box (* clamped-height ratio) cb-width)))
          (setf height clamped-height))
        (setf (box-width box) (+ width h-edges)
              (box-height box) (+ height v-edges))
        ;; a block-level replaced box is centered by auto margins (not a
        ;; float: its auto margins are 0, and it is not over-constrained)
        (when (and (eq (box-kind box) :replaced) (eq (sref style +float+) :none))
          (distribute-auto-margins box width cb-width
                                   (eq (sref style +margin-left+) :auto)
                                   (eq (sref style +margin-right+) :auto))
          (setf (box-x box) (box-margin-left box))))))
  box)

(defun width-content-size (value basis extra style)
  "CONTENT-SIZE for a width: a content-box width includes the gutters of
scrollbar-gutter."
  (content-size value basis extra style (gutter-width style)))

(defun clamp-width (box width cb-width)
  "WIDTH (content box) clamped by min-width and max-width of BOX."
  (let* ((style (box-style box))
         (extra (horizontal-edges box))
         (max (let ((v (sref style +max-width+)))
                (cond ((eq v :none) nil)
                      ((keywordp v) (intrinsic-keyword-width box v cb-width))
                      (t (width-content-size v cb-width extra style)))))
         (min (let ((v (sref style +min-width+)))
                (cond ((eq v :auto) 0d0)
                      ((keywordp v) (or (intrinsic-keyword-width box v cb-width) 0d0))
                      (t (or (width-content-size v cb-width extra style) 0d0))))))
    (when (and max (> width max)) (setf width max))
    (when (< width min) (setf width min))
    width))

(defun intrinsic-keyword-width (box keyword cb-width)
  "Content width for min-content, max-content, fit-content and stretch."
  (case keyword
    (:min-content (min-content-width box))
    (:max-content (max-content-width box))
    (:fit-content
     (let ((available (- cb-width (horizontal-edges box) (box-margin-left box)
                         (box-margin-right box))))
       (max (min-content-width box) (min available (max-content-width box)))))
    (:stretch (max 0d0 (- cb-width (horizontal-edges box) (box-margin-left box)
                          (box-margin-right box))))
    (t nil)))
