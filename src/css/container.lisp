;;;; Container queries (css-contain-3, css-conditional-5): the preludes of
;;;; @container rules, and how they are evaluated against a query container.
;;;;
;;;; The size of a container is known only after layout.  The cascade
;;;; (cascade.lisp) reads it from the sizes that the last layout recorded
;;;; (UPDATE-CONTAINER-SIZES); the browser lays out again when they change.
;;;; So for the scroll state (scroll-state()), which the browser records
;;;; after the layout and after scrolling (UPDATE-CONTAINER-SCROLL-STATES).
;;;;
;;;; A query asks one container: the nearest ancestor that has its name and
;;;; can answer its features.  Size features (width, inline-size, ...) need
;;;; a size container that knows the size on their axis, scroll-state()
;;;; a scroll-state container, style() any element.

(defpackage :clairn/css/container
  (:use :cl :clairn/util)
  (:import-from :clairn/css/syntax #:css-whitespace-p #:ident-p #:ident-name #:ident-is #:fn-p
                #:fn-name #:fn-args #:strip-ws #:split-on-ws)
  (:import-from :clairn/css/values #:value-keyword)
  (:import-from :clairn/css/properties #:+custom-properties+ #:style-ref #:+direction+
                #:+writing-mode+ #:contains-var-p)
  (:import-from :clairn/css/media #:*query-feature* #:*query-function* #:*query-in-parens*
                #:*query-em* #:eval-media-condition)
  (:import-from :clairn/css/vars #:substitute-vars #:style-custom-property #:substitute-var-text
                #:style-custom-property-source-text)
  (:export #:container-query #:container-query-p #:container-query-name
           #:container-query-condition #:container-query-axes #:container-query-scroll-state-p
           #:container-size-type #:container-scroll-state-type-p #:vertical-writing-mode-p
           #:scrolls-from-the-right-p #:scrolls-from-the-bottom-p
           #:physical-axis #:container-known-axes #:container-supports-query-p
           #:parse-container-prelude #:container-condition-matches-p))
(in-package :clairn/css/container)

(defstruct (container-query (:constructor make-container-query
                                (name condition axes scroll-state-p &optional texts)))
  (name nil)          ; the container name it asks for (a string), or NIL
  (condition '())     ; the component values of the <container-condition>
  (axes '())          ; what the size features need: :width, :height, :inline, :block
  (scroll-state-p nil)  ; true when it has scroll-state()
  (texts nil))          ; the contents of its blocks and functions as written
                        ; (see PRELUDE-TEXTS), or NIL

(defparameter *container-width-features* '("width"))
(defparameter *container-height-features* '("height"))
(defparameter *container-inline-features* '("inline-size"))
(defparameter *container-block-features* '("block-size"))
(defparameter *container-both-features* '("aspect-ratio" "orientation"))

;;; ---- container-type
;;;
;;; Its computed value is :normal, :size, :inline-size, :scroll-state, or a
;;; list (:size :scroll-state) or (:inline-size :scroll-state).

(defun container-size-type (type)
  "The size containment of the container-type TYPE: :size, :inline-size or NIL."
  (cond ((member type '(:size :inline-size)) type)
        ((consp type) (find-if (lambda (k) (member k '(:size :inline-size))) type))
        (t nil)))

(defun container-scroll-state-type-p (type)
  (or (eq type :scroll-state) (and (consp type) (member :scroll-state type) t)))

(defun vertical-writing-mode-p (writing-mode)
  (and (member writing-mode '(:vertical-rl :vertical-lr :sideways-rl :sideways-lr :tb :tb-rl))
       t))

(defun scrolls-from-the-right-p (writing-mode direction)
  "True when a scroll container (or the page) of WRITING-MODE and DIRECTION
is scrolled from its right edge (scrollLeft 0) to the left (negative), as
Chrome does: its block axis goes from right to left (vertical-rl) or it is
horizontal and its inline axis does (rtl)."
  (if (vertical-writing-mode-p writing-mode)
      (and (member writing-mode '(:vertical-rl :sideways-rl :tb-rl)) t)
      (eq direction :rtl)))

(defun scrolls-from-the-bottom-p (writing-mode direction)
  "True when a scroll container of WRITING-MODE and DIRECTION is scrolled
from its bottom edge (scrollTop 0) up (negative), as Chrome does: it is
vertical and its inline axis goes up (rtl).  (In Chrome also sideways-lr
when ltr, but the layout sets sideways-lr down as vertical-lr.)"
  (and (vertical-writing-mode-p writing-mode) (eq direction :rtl)))

(defun physical-axis (axis writing-mode)
  "AXIS (:width, :height, :inline or :block) as a physical axis."
  (let ((vertical (vertical-writing-mode-p writing-mode)))
    (case axis
      (:inline (if vertical :height :width))
      (:block (if vertical :width :height))
      (t axis))))

(defun container-known-axes (type writing-mode)
  "The physical axes (:width, :height) whose size a container of the
container-type TYPE knows: both for size, the inline axis for inline-size
(the height in a vertical WRITING-MODE)."
  (case (container-size-type type)
    (:size '(:width :height))
    (:inline-size (list (physical-axis :inline writing-mode)))
    (t '())))

(defun container-supports-query-p (query type writing-mode)
  "True when an element of container-type TYPE and WRITING-MODE can answer
the features of QUERY (its name is checked apart)."
  (let ((axes (container-query-axes query)))
    (and (or (null axes)
             (let ((known (container-known-axes type writing-mode)))
               (every (lambda (axis) (member (physical-axis axis writing-mode) known)) axes)))
         (or (not (container-query-scroll-state-p query))
             (container-scroll-state-type-p type)))))

;;; ---- parsing

(defun container-feature-base (name)
  (let ((name (ascii-downcase name)))
    (if (or (string-prefix-p "min-" name) (string-prefix-p "max-" name))
        (subseq name 4)
        name)))

(defun container-condition-features (values)
  "The axes (:width, :height, :inline, :block) that the size features in
VALUES need, and as a second value, true when VALUES has scroll-state()."
  (let ((axes '()) (scroll-state nil) (stack (list values)))
    (flet ((note (base)
             (cond ((member base *container-width-features* :test #'string=)
                    (pushnew :width axes))
                   ((member base *container-height-features* :test #'string=)
                    (pushnew :height axes))
                   ((member base *container-inline-features* :test #'string=)
                    (pushnew :inline axes))
                   ((member base *container-block-features* :test #'string=)
                    (pushnew :block axes))
                   ((member base *container-both-features* :test #'string=)
                    (pushnew :width axes)
                    (pushnew :height axes)))))
      (loop while stack
            do (dolist (v (pop stack))
                 (cond ((ident-p v) (note (container-feature-base (ident-name v))))
                       ((and (consp v) (eq (car v) :block))
                        (push (cddr v) stack))
                       ;; (the names in style() and scroll-state() are not size features)
                       ((fn-p v)
                        (when (string= (fn-name v) "scroll-state")
                          (setf scroll-state t)))))))
    (values axes scroll-state)))

(defun parse-container-prelude (prelude &optional texts)
  "The CONTAINER-QUERY of the prelude of an @container rule, or NIL when
it is not valid.  TEXTS: the contents of its blocks and functions as
written (PRELUDE-TEXTS)."
  (let* ((values (strip-ws prelude))
         (first (first values))
         (name nil))
    (when (and (ident-p first)
               (not (member (value-keyword first) '(:not :and :or))))
      (when (member (value-keyword first) '(:none :initial :inherit :unset :default))
        (return-from parse-container-prelude nil))
      (setf name (ident-name first)
            values (strip-ws (rest values))))
    (when (and (null name) (null values))
      (return-from parse-container-prelude nil))
    ;; the condition: ( ... ), not ( ... ), functions, joined by and / or
    (unless (every (lambda (v)
                     (or (eq v :ws)
                         (ident-is v "not") (ident-is v "and") (ident-is v "or")
                         (and (consp v) (eq (car v) :block) (eql (cadr v) #\())
                         (fn-p v)))
                   values)
      (return-from parse-container-prelude nil))
    (multiple-value-bind (axes scroll-state) (container-condition-features values)
      (make-container-query name values axes scroll-state texts))))

;;; ---- the conditions inside style() and scroll-state()

(defun eval-feature-query (values feature)
  "Evaluate VALUES, the contents of style() or scroll-state(): one feature,
which FEATURE (a function of its component values) evaluates, or ( ... )
joined by and / or, with not.  T, NIL or :UNKNOWN."
  (let ((stripped (split-on-ws values)))
    (if (or (ident-is (first stripped) "not")
            (and (consp (first stripped)) (eq (car (first stripped)) :block)))
        (let ((*query-in-parens* (lambda (inner) (eval-feature-query inner feature)))
              (*query-function* (lambda (v) (declare (ignore v)) :unknown)))
          (eval-media-condition values))
        (funcall feature values))))

;;; style()

(defun custom-property-name-p (token)
  (and (ident-p token)
       (let ((name (ident-name token)))
         (and (> (length name) 2) (char= (char name 0) #\-) (char= (char name 1) #\-)))))

(defun style-feature-value (style name)
  "The value of the custom property NAME of STYLE, stripped, or NIL when
it has none (the guaranteed-invalid value)."
  (and style (strip-ws (style-custom-property style name))))

(defun style-feature-text (text bang)
  "The value of the style feature whose text is TEXT (--name: value) as
written, trimmed, without !important when BANG (it has it), or NIL when it
is not clear where the value starts."
  (let ((colon (position #\: text))
        (end (if bang (position #\! text :from-end t) (length text))))
    (when (and colon end (< colon end)
               ;; the name and the colon: no comment or escape
               (not (find #\/ text :end colon)) (not (find #\\ text :end colon)))
      (let ((start (or (position-if-not #'css-whitespace-p text :start (1+ colon) :end end)
                       end)))
        (loop while (and (> end start) (css-whitespace-p (char text (1- end))))
              do (decf end))
        (subseq text start end)))))

(defun eval-style-feature (values style parent-style &optional text)
  "Evaluate a style feature, --name or --name: value, against the computed
STYLE of the container (PARENT-STYLE is its parent's, for inherit): T, NIL
or :UNKNOWN.  As Chrome, only custom properties can be queried.  TEXT is
the feature as written, or NIL: as Chrome, the values are compared as text
(after var(), taken from the container, is replaced), or as component values
when the text of either is not known."
  (let* ((values (strip-ws values))
         (name-token (first values)))
    (cond ((not (custom-property-name-p name-token)) :unknown)
          ((null (rest values))
           ;; style(--x): it has a value
           (and (style-feature-value style (ident-name name-token)) t))
          ((not (eql (second (split-on-ws values)) #\:)) :unknown)
          (t
           (let* ((name (ident-name name-token))
                  (wanted (strip-ws (rest (member #\: values))))
                  (actual (style-feature-value style name))
                  (bang (position #\! wanted)))
             ;; a trailing !important is left out, as in a declaration
             (when (and bang (ident-is (nth (1+ bang) wanted) "important")
                        (null (strip-ws (nthcdr (+ bang 2) wanted))))
               (setf wanted (strip-ws (subseq wanted 0 bang))))
             (flet ((keyword-p (name)
                      (and wanted (null (rest wanted)) (ident-is (first wanted) name))))
               (cond ((find #\; wanted) :unknown)
                     ((keyword-p "initial") (null actual))
                     ((or (keyword-p "inherit") (keyword-p "unset"))
                      (equal actual (style-feature-value parent-style name)))
                     ((let ((wanted-text (and text style (style-feature-text text bang)))
                            (actual-text (and style (style-custom-property-source-text
                                                     style name))))
                        (when (and wanted-text actual-text)
                          (when (search "var(" (ascii-downcase wanted-text))
                            (setf wanted-text (substitute-var-text
                                               wanted-text
                                               (style-ref style +custom-properties+))))
                          (cond ((eq wanted-text :invalid)
                                 (return-from eval-style-feature nil))
                                (wanted-text
                                 (return-from eval-style-feature
                                   (string= wanted-text actual-text)))))))
                     (t
                      (let ((wanted (if (contains-var-p wanted)
                                        (substitute-vars wanted
                                                         (style-ref style +custom-properties+))
                                        wanted)))
                        (and (not (eq wanted :invalid))
                             (equal (strip-ws wanted) actual)))))))))))

;;; scroll-state()
;;;
;;; The scroll state of a container is a plist: :scrollable, the edges
;;; (:top, :right, :bottom, :left) toward which it can be scrolled (it is a
;;; scroll container), and :stuck, those it sticks to (position: sticky).
;;; No box is snapped (Clairn does not snap scrolling).

(defun logical-edge (name writing-mode direction)
  "The physical edge of the logical edge NAME (block-start, ...), or NIL."
  (let* ((vertical (vertical-writing-mode-p writing-mode))
         (block-start (case writing-mode
                        ((:vertical-rl :sideways-rl :tb-rl) :right)
                        ((:vertical-lr :sideways-lr :tb) :left)
                        (t :top)))
         (inline-start (if vertical
                           (if (eq (eq writing-mode :sideways-lr) (eq direction :rtl)) :top :bottom)
                           (if (eq direction :rtl) :right :left))))
    (flet ((opposite (edge)
             (ecase edge (:top :bottom) (:bottom :top) (:left :right) (:right :left))))
      (cond ((string= name "block-start") block-start)
            ((string= name "block-end") (opposite block-start))
            ((string= name "inline-start") inline-start)
            ((string= name "inline-end") (opposite inline-start))
            (t nil)))))

(defun scroll-state-edges (name writing-mode direction)
  "The physical edges that the value NAME of a scroll-state feature means:
one edge, or both of an axis (x, y, block, inline)."
  (let ((vertical (vertical-writing-mode-p writing-mode)))
    (cond ((string= name "top") '(:top))
          ((string= name "right") '(:right))
          ((string= name "bottom") '(:bottom))
          ((string= name "left") '(:left))
          ((string= name "x") '(:left :right))
          ((string= name "y") '(:top :bottom))
          ((string= name "block") (if vertical '(:left :right) '(:top :bottom)))
          ((string= name "inline") (if vertical '(:top :bottom) '(:left :right)))
          (t (let ((edge (logical-edge name writing-mode direction)))
               (and edge (list edge)))))))

(defun eval-scroll-state-feature (values state writing-mode direction)
  "Evaluate a scroll-state feature (scrollable, stuck, snapped) for the
scroll STATE of the container: T, NIL or :UNKNOWN."
  (let* ((values (split-on-ws values))
         (name (and (ident-p (first values)) (ascii-downcase (ident-name (first values)))))
         (feature (cond ((null name) nil)
                        ((string= name "scrollable") :scrollable)
                        ((string= name "stuck") :stuck)
                        ((string= name "snapped") :snapped)
                        (t nil)))
         (actual (and feature (getf state feature))))
    (cond ((null feature) :unknown)
          ((null (rest values))
           ;; boolean context: not none
           (and actual t))
          ((not (and (eql (second values) #\:) (ident-p (third values)) (null (cdddr values))))
           :unknown)
          (t
           (let ((value (ascii-downcase (ident-name (third values)))))
             (cond ((string= value "none") (null actual))
                   ((eq feature :snapped)
                    (if (member value '("x" "y" "block" "inline" "both") :test #'string=)
                        nil
                        :unknown))
                   (t
                    (let ((edges (scroll-state-edges value writing-mode direction)))
                      (cond ((null edges) :unknown)
                            ;; stuck takes edges only
                            ((and (eq feature :stuck) (rest edges)) :unknown)
                            (t (and (intersection edges actual) t)))))))))))

;;; ---- evaluation

(defun container-condition-matches-p (query size type font-size
                                      &key style parent-style scroll-state)
  "True when the condition of QUERY holds for a container whose content box
is SIZE ((width . height) in px, or NIL when it has no box) and whose
container-type is TYPE.  Lengths in em are relative to FONT-SIZE.  STYLE is
the computed style of the container (for style(); its writing-mode tells
the inline axis), PARENT-STYLE its parent's, and SCROLL-STATE its scroll
state (see above)."
  (let* ((writing-mode (if style (style-ref style +writing-mode+) :horizontal-tb))
         (direction (if style (style-ref style +direction+) :ltr))
         (known (container-known-axes type writing-mode))
         (width (and size (member :width known) (car size)))
         (height (and size (member :height known) (cdr size)))
         (vertical (vertical-writing-mode-p writing-mode))
         (*query-em* font-size)
         (*query-feature*
           (lambda (name)
             (let ((name (ascii-downcase name)))
               (cond ((string= name "width") width)
                     ((string= name "height") height)
                     ((string= name "inline-size") (if vertical height width))
                     ((string= name "block-size") (if vertical width height))
                     ((string= name "aspect-ratio")
                      (and width height (plusp height) (/ width height)))
                     ((string= name "orientation")
                      (and width height (if (>= height width) :portrait :landscape)))
                     (t nil)))))
         (*query-function*
           (lambda (v)
             (cond ((string= (fn-name v) "style")
                    (eval-feature-query (fn-args v)
                                        (lambda (values)
                                          (eval-style-feature
                                           values style parent-style
                                           (let ((texts (container-query-texts query)))
                                             (and texts (gethash values texts)))))))
                   ((string= (fn-name v) "scroll-state")
                    (eval-feature-query (fn-args v)
                                        (lambda (values)
                                          (eval-scroll-state-feature values scroll-state
                                                                     writing-mode direction))))
                   (t :unknown)))))
    (eq (eval-media-condition (container-query-condition query)) t)))
