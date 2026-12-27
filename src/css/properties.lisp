;;;; CSS properties: the table of longhands (name, inheritance, initial
;;;; value, grammar) and the shorthands that expand to them.
;;;;
;;;; A computed style is a simple-vector indexed by property: (svref style
;;;; +display+).  Slot 0 holds the custom properties, slot 1 is for the
;;;; cascade's own use.

(defpackage :clairn/css/properties
  (:use :cl :clairn/util)
  (:import-from :clairn/css/syntax #:ident-p #:ident-name #:ident-is #:fn-p #:fn-name #:fn-args
                #:token-number-p #:token-percentage-p #:token-dimension-p #:split-on-comma
                #:split-on-ws #:decl #:decl-name #:decl-value #:decl-parsed)
  (:import-from :clairn/css/values #:make-dim #:dim-unit #:make-pct #:pct-p #:pct-value #:calc-p
                #:calc-tree #:color #:*url-referrer* #:+transparent+ #:+black+ #:*base-url*
                #:keyword-of #:value-keyword #:*angle-units* #:*time-units* #:dimension-value
                #:parse-length #:parse-length-percentage #:parse-number-value
                #:parse-integer-value #:dim-px #:eval-calc-tree #:parse-color #:p-position
                #:parse-image #:format-px #:serialize-value)
  (:export #:prop #:prop-p #:prop-name #:prop-index #:prop-inherited #:prop-initial #:prop-parser
           #:prop-compute #:*aliases* #:find-prop #:property-known-p #:+custom-properties+
           #:+style-flags+ #:style-ref #:pending #:pending-p #:pending-values #:pending-shorthand
           #:pending-longhand #:pending-base-url #:pending-referrer #:pending-memo
           #:single #:p-font-family
           #:origin-x #:origin-y #:origin-z #:aspect-ratio-number #:p-transform
           #:transform-list-string #:individual-transform-functions #:transformed-style-p
           #:parse-easing #:easing-string #:+display+ #:+position+ #:+top+ #:+right+ #:+bottom+
           #:+left+ #:+float+ #:+clear+ #:+z-index+ #:+box-sizing+ #:+width+ #:+height+
           #:+min-width+ #:+min-height+ #:+max-width+ #:+max-height+ #:+margin-top+
           #:+margin-right+ #:+margin-bottom+ #:+margin-left+ #:+padding-top+ #:+padding-right+
           #:+padding-bottom+ #:+padding-left+ #:+border-top-width+ #:+border-right-width+
           #:+border-bottom-width+ #:+border-left-width+ #:+border-top-style+
           #:+border-right-style+ #:+border-bottom-style+ #:+border-left-style+
           #:+border-top-color+ #:+border-right-color+ #:+border-bottom-color+
           #:+border-left-color+ #:+border-top-left-radius+ #:+border-top-right-radius+
           #:+border-bottom-right-radius+ #:+border-bottom-left-radius+ #:+overflow-x+
           #:+overflow-y+ #:+overflow-anchor+ #:+scrollbar-gutter+ #:+scrollbar-width+
           #:+visibility+ #:+opacity+ #:+aspect-ratio+ #:+color+ #:+font-family+ #:+font-size+
           #:+font-weight+ #:+font-style+ #:+font-variant-caps+ #:+font-stretch+
           #:+font-size-adjust+ #:+line-height+ #:+text-align+ #:+text-align-last+ #:+text-indent+
           #:+text-transform+ #:+text-decoration-line+ #:+text-decoration-color+
           #:+text-decoration-style+ #:+text-decoration-thickness+ #:+text-underline-offset+
           #:+letter-spacing+ #:+word-spacing+ #:+white-space+ #:+word-break+ #:+overflow-wrap+
           #:+line-break+ #:+text-spacing-trim+ #:+text-autospace+ #:+text-overflow+
           #:+text-box-trim+ #:+text-box-edge+ #:+vertical-align+ #:+direction+ #:+unicode-bidi+
           #:+writing-mode+ #:+text-orientation+ #:+text-combine-upright+ #:+tab-size+ #:+hyphens+
           #:+font-feature-settings+ #:+font-variation-settings+ #:+text-shadow+ #:+ruby-position+
           #:+ruby-align+ #:+background-color+ #:+background-image+ #:+background-position+
           #:+background-size+ #:+background-repeat+ #:+background-attachment+
           #:+background-origin+ #:+background-clip+ #:+list-style-type+ #:+list-style-position+
           #:+list-style-image+ #:+border-collapse+ #:+border-spacing+ #:+caption-side+
           #:+table-layout+ #:+empty-cells+ #:+flex-direction+ #:+flex-wrap+ #:+flex-grow+
           #:+flex-shrink+ #:+flex-basis+ #:+justify-content+ #:+align-items+ #:+align-self+
           #:+align-content+ #:+justify-items+ #:+justify-self+ #:+order+ #:+row-gap+
           #:+column-gap+ #:+grid-template-columns+ #:+grid-template-rows+ #:+grid-template-areas+
           #:+grid-auto-flow+ #:+grid-auto-columns+ #:+grid-auto-rows+ #:+grid-row-start+
           #:+grid-row-end+ #:+grid-column-start+ #:+grid-column-end+ #:+cursor+ #:+outline-width+
           #:+outline-style+ #:+outline-color+ #:+outline-offset+ #:+box-shadow+ #:+transform+
           #:+translate+ #:+transform-origin+ #:+transform-style+ #:+content+ #:+counter-reset+
           #:+counter-increment+ #:+counter-set+ #:+quotes+ #:+object-fit+ #:+object-position+
           #:+pointer-events+ #:+user-select+ #:+appearance+ #:+resize+ #:+filter+ #:+clip-path+
           #:+clip+ #:+mask-image+ #:+mask-position+ #:+mask-size+ #:+mask-repeat+ #:+mask-origin+
           #:+mask-clip+ #:+mask-mode+ #:+mask-composite+ #:+will-change+ #:+contain+
           #:+perspective+ #:+perspective-origin+ #:+backface-visibility+ #:+container-type+
           #:+container-name+ #:+isolation+ #:+mix-blend-mode+ #:+column-count+ #:+column-width+
           #:+transition-property+ #:+transition-duration+ #:+transition-delay+
           #:+transition-timing-function+ #:+transition-behavior+ #:+animation-name+
           #:+animation-duration+ #:+animation-delay+ #:+animation-iteration-count+
           #:+animation-direction+ #:+animation-fill-mode+ #:+animation-play-state+
           #:+animation-timing-function+ #:+animation-composition+ #:+animation-timeline+
           #:+animation-range-start+ #:+animation-range-end+ #:+scroll-timeline-name+
           #:+scroll-timeline-axis+ #:+view-timeline-name+ #:+view-timeline-axis+
           #:+view-timeline-inset+ #:+timeline-scope+ #:+scroll-behavior+ #:+scroll-margin-top+
           #:+scroll-margin-right+ #:+scroll-margin-bottom+ #:+scroll-margin-left+
           #:+scroll-padding-top+ #:+scroll-padding-right+ #:+scroll-padding-bottom+
           #:+scroll-padding-left+ #:+caret-color+ #:+accent-color+ #:+color-scheme+
           #:+content-visibility+ #:+contain-intrinsic-width+ #:+contain-intrinsic-height+ #:+-webkit-line-clamp+ #:+-webkit-box-orient+ #:+text-wrap-mode+
           #:+text-wrap-style+
           #:+fill+ #:+stroke+ #:+stroke-width+ #:+fill-opacity+ #:+stroke-opacity+ #:+fill-rule+
           #:+stroke-linecap+ #:+stroke-linejoin+ #:+backdrop-filter+ #:+scrollbar-color+
           #:+touch-action+ #:+rotate+ #:+scale+ #:+offset-path+ #:+paint-order+
           #:+overscroll-behavior-x+ #:+overscroll-behavior-y+ #:+scroll-snap-type+
           #:+scroll-snap-align+ #:+shape-outside+ #:+background-blend-mode+
           #:+text-emphasis-style+ #:+text-emphasis-color+ #:+text-emphasis-position+
           #:+font-kerning+ #:+font-variant-ligatures+ #:+font-variant-numeric+
           #:+font-optical-sizing+ #:+text-rendering+ #:+hyphenate-character+ #:+font-palette+
           #:+forced-color-adjust+ #:+print-color-adjust+ #:+image-rendering+ #:+zoom+
           #:+-clairn-quirky-margins+ #:+-clairn-author-decorated+ #:+-clairn-generation+
           #:+-clairn-inline-positioned+ #:+prop-count+ #:*props* #:shorthand-longhands
           #:parse-longhand #:css-wide-keyword-p #:contains-var-p #:parse-property-value
           #:expand-declaration #:logical-property-name-p #:logical-longhand-name #:logical-target
           #:logical-physical-prop))
(in-package :clairn/css/properties)

(defstruct prop
  (name "" :type simple-string)
  (index 0 :type fixnum)
  (inherited nil)
  (initial nil)              ; the computed initial value
  (parser nil)               ; function: component values -> specified value or NIL
  (compute nil))             ; NIL (generic) or a keyword naming a special rule

(defvar *prop-table* (make-hash-table :test 'equal) "Name -> PROP.")
(defvar *shorthands* (make-hash-table :test 'equal)
  "Name -> (function . longhand names).")
(defvar *aliases* (make-hash-table :test 'equal) "Name -> name it stands for.")

(defun find-prop (name) (gethash name *prop-table*))

(defun property-known-p (name)
  (or (gethash name *prop-table*) (gethash name *shorthands*) (gethash name *aliases*)
      (string-prefix-p "--" name)))

(defconstant +custom-properties+ 0)
(defconstant +style-flags+ 1)

(defmacro style-ref (style index) `(svref ,style ,index))

;;; A value with var() that is parsed once the variables are known.  The
;;; url()s it gets from the variables are of the declaration's style sheet
;;; (as Chrome: its URL resolves them and is their Referer), wherever the
;;; variables were set.
(defstruct (pending (:constructor make-pending
                        (values &optional shorthand longhand
                         &aux (base-url *base-url*) (referrer *url-referrer*))))
  values                     ; component values with var()
  shorthand                  ; name of the shorthand the declaration was for, or NIL
  longhand                   ; name of the longhand this entry stands for
  base-url                   ; *BASE-URL* of the declaration
  referrer                   ; *URL-REFERRER* of the declaration
  ;; (custom-properties document . expansion): the last expansion, for
  ;; the elements that have the same custom properties (a table is shared
  ;; by the elements that inherit it)
  (memo nil))

;;; ---- parser helpers
;;;
;;; A parser takes the component values of a declaration (whitespace
;;; removed) and returns the specified value, or NIL when they don't fit.

(defun single (values) (and values (null (cdr values)) (car values)))

(defun p-kw (&rest keywords)
  (lambda (values)
    (let ((k (value-keyword (single values))))
      (and k (member k keywords) k))))

(defun p-any (&rest parsers)
  (lambda (values)
    (dolist (p parsers nil)
      (let ((v (funcall p values)))
        (when v (return v))))))

(defvar *quirky-lengths* nil
  "True while parsing a property where quirks mode allows unitless lengths.")

(defun p-length (values) (let ((v (single values))) (and v (parse-length v t))))
(defun p-length-nn (values) (let ((v (single values))) (and v (parse-length v nil))))
(defun p-lp (values)
  (let ((v (single values))) (and v (parse-length-percentage v t *quirky-lengths*))))
(defun p-lp-nn (values)
  (let ((v (single values))) (and v (parse-length-percentage v nil *quirky-lengths*))))
(defun p-number (values) (let ((v (single values))) (and v (parse-number-value v))))
(defun p-number-nn (values) (let ((v (single values))) (and v (parse-number-value v nil))))
(defun p-integer (values) (let ((v (single values))) (and v (parse-integer-value v))))
(defun p-color (values) (let ((v (single values))) (and v (parse-color v *quirky-lengths*))))
(defun p-image (values) (let ((v (single values))) (and v (parse-image v))))
(defun p-string (values)
  (let ((v (single values)))
    (and (consp v) (eq (car v) :string) (cdr v))))

(defun p-size (values)
  "width / height: auto | <length-percentage> | min-content | max-content | fit-content"
  (let ((v (single values)))
    (and v
         (or (let ((k (value-keyword v)))
               (case k
                 ((:auto :min-content :max-content :fit-content) k)
                 ((:-webkit-fill-available :-moz-available :stretch) :stretch)
                 ((:-webkit-min-content :-moz-min-content) :min-content)
                 ((:-webkit-max-content :-moz-max-content) :max-content)
                 ((:-webkit-fit-content :-moz-fit-content) :fit-content)
                 (t nil)))
             (and (fn-p v) (string= (fn-name v) "fit-content") :fit-content)
             (parse-length-percentage v nil *quirky-lengths*)))))

(defun p-max-size (values)
  (let ((v (single values)))
    (and v
         (if (eq (value-keyword v) :none)
             :none
             (let ((size (p-size values)))
               (and (not (eq size :auto)) size))))))

(defun p-min-size (values) (p-size values))

(defun p-lp-auto (values)
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :auto)
               :auto
               (parse-length-percentage v t *quirky-lengths*)))))

(defun p-line-width (values)
  (let ((v (single values)))
    (and v (or (case (value-keyword v) (:thin 1d0) (:medium 3d0) (:thick 5d0) (t nil))
               (parse-length v nil *quirky-lengths*)))))

(defparameter *line-styles*
  '(:none :hidden :dotted :dashed :solid :double :groove :ridge :inset :outset))

(defun p-line-style (values)
  (let ((k (value-keyword (single values))))
    (and (member k *line-styles*) k)))

(defun p-comma-list (item-parser)
  "A comma-separated list, each item parsed by ITEM-PARSER (given values
without whitespace)."
  (lambda (values)
    (let ((result '()))
      (dolist (part (split-on-comma values) (nreverse result))
        (let ((v (funcall item-parser part)))
          (unless v (return nil))
          (push v result))))))

;;; ---- definitions

(defvar *prop-definitions* '() "Property definitions, in index order (reversed).")

(defmacro defprops (&body clauses)
  "Each clause: (name inherited initial parser &optional compute)."
  (let ((index 1))
    `(progn
       ,@(loop for (name) in clauses
               collect `(defconstant ,(intern (format nil "+~A+" (string-upcase name)))
                          ,(incf index)))
       (defconstant +prop-count+ ,(1+ index))
       (export ',(cons '+prop-count+
                       (loop for (name) in clauses
                             collect (intern (format nil "+~A+" (string-upcase name))))))
       (defvar *props* (make-array ,(1+ index) :initial-element nil))
       ,@(let ((i 1))
           (loop for (name inherited initial parser compute) in clauses
                 collect `(let ((p (make-prop :name ,name :index ,(incf i)
                                              :inherited ,inherited :initial ,initial
                                              :parser ,parser :compute ,compute)))
                            (setf (svref *props* ,i) p
                                  (gethash ,name *prop-table*) p)))))))

(defun p-display (values)
  (let ((keys (mapcar #'value-keyword values)))
    (cond ((member nil keys) nil)
          ((null (cdr keys))
           (case (car keys)
             ((:block :inline :inline-block :list-item :none :flex :inline-flex :grid
               :inline-grid :table :inline-table :table-row-group :table-header-group
               :table-footer-group :table-row :table-cell :table-column-group
               :table-column :table-caption :contents :flow-root :ruby :ruby-text
               :ruby-base :ruby-text-container :ruby-base-container)
              (car keys))
             ((:-webkit-box :-webkit-flex :-ms-flexbox :-moz-box) :flex)
             ((:-webkit-inline-box :-webkit-inline-flex :-ms-inline-flexbox) :inline-flex)
             (:run-in :block)
             (:flow :block)
             (t nil)))
          ((null (cddr keys))
           (let ((outer (find-if (lambda (k) (member k '(:block :inline))) keys))
                 (inner (find-if (lambda (k) (member k '(:flow :flow-root :flex :grid :table
                                                         :ruby)))
                                 keys))
                 (list-item (member :list-item keys)))
             (cond (list-item :list-item)
                   ((and outer inner)
                    (ecase inner
                      (:flow outer)
                      (:flow-root (if (eq outer :inline) :inline-block :flow-root))
                      (:flex (if (eq outer :inline) :inline-flex :flex))
                      (:grid (if (eq outer :inline) :inline-grid :grid))
                      (:table (if (eq outer :inline) :inline-table :table))
                      (:ruby :ruby)))
                   (t nil))))
          ((member :list-item keys) :list-item)
          (t nil))))

(defun p-font-family (values)
  "A list of family names (strings) and generic families (keywords)."
  (let ((result '()))
    (dolist (part (split-on-comma values) (nreverse result))
      (cond ((null part) (return nil))
            ((and (null (cdr part)) (consp (car part)) (eq (car (car part)) :string))
             (push (cdr (car part)) result))
            ((every #'ident-p part)
             (let ((name (join-strings (mapcar #'ident-name part) " ")))
               (push (let ((k (and (null (cdr part)) (keyword-of name))))
                       (if (member k '(:serif :sans-serif :monospace :cursive :fantasy
                                       :system-ui :ui-serif :ui-sans-serif :ui-monospace
                                       :ui-rounded :math :emoji :fangsong))
                           k
                           name))
                     result)))
            (t (return nil))))))

(defun p-font-size (values)
  (let ((v (single values)))
    (and v
         (or (let ((k (value-keyword v)))
               (and (member k '(:xx-small :x-small :small :medium :large :x-large :xx-large
                                :xxx-large :larger :smaller :-webkit-xxx-large))
                    k))
             (parse-length-percentage v nil *quirky-lengths*)))))

(defun p-font-weight (values)
  (let ((v (single values)))
    (and v
         (or (case (value-keyword v)
               (:normal 400) (:bold 700) (:bolder :bolder) (:lighter :lighter) (t nil))
             (let ((n (parse-number-value v nil)))
               (and (realp n) (<= 1 n 1000) n))))))

(defun p-line-height (values)
  (let ((v (single values)))
    (and v
         (cond ((eq (value-keyword v) :normal) :normal)
               ((token-number-p v) (and (>= (cdr v) 0) (cons :multiplier (cdr v))))
               ;; calc() of numbers: a multiplier, not a length
               ((and (fn-p v) (calc-p (parse-number-value v)))
                (let ((n (eval-calc-tree (calc-tree (parse-number-value v)) nil)))
                  (and n (>= n 0) (cons :multiplier n))))
               (t (parse-length-percentage v nil))))))

(defun p-vertical-align (values)
  (let ((v (single values)))
    (and v
         (or (let ((k (value-keyword v)))
               (and (member k '(:baseline :sub :super :text-top :text-bottom :middle :top
                                :bottom :-webkit-baseline-middle))
                    k))
             (parse-length-percentage v t)))))

(defun p-z-index (values)
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :auto) :auto (parse-integer-value v)))))

(defun p-opacity (values)
  (let ((v (single values)))
    (and v (cond ((token-number-p v) (max 0 (min 1 (cdr v))))
                 ((token-percentage-p v) (max 0 (min 1 (/ (cdr v) 100d0))))
                 (t (parse-number-value v))))))

(defun p-spacing (values)
  "letter-spacing / word-spacing: normal | <length>"
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :normal) 0d0 (parse-length-percentage v t)))))

(defun p-text-decoration-line (values)
  (let ((keys (mapcar #'value-keyword values)))
    (cond ((equal keys '(:none)) :none)
          ((and keys (every (lambda (k) (member k '(:underline :overline :line-through
                                                    :blink)))
                            keys))
           (remove :blink keys))
          (t nil))))

(defun p-scrollbar-gutter (values)
  "auto | stable && both-edges?: :auto, :stable or :both-edges (stable on
both sides)."
  (let ((keys (mapcar #'value-keyword values)))
    (cond ((equal keys '(:auto)) :auto)
          ((equal keys '(:stable)) :stable)
          ((or (equal keys '(:stable :both-edges)) (equal keys '(:both-edges :stable)))
           :both-edges)
          (t nil))))

(defun p-transform-origin (values)
  "transform-origin: <position> (one or two values) and a length z: (x . y),
or (:xyz x y z) when z is not 0."
  (when values
    (let ((z (and (= (length values) 3) (parse-length (third values) t)))
           (position (p-position (subseq values 0 (min 2 (length values))))))
      (cond ((and (= (length values) 3) (null z)) nil)
            ((null position) nil)
            ((and z (not (and (realp z) (zerop z)))) (list :xyz (car position) (cdr position) z))
            (t position)))))

(defun origin-x (origin)
  "The x of a value of transform-origin (or perspective-origin), or NIL."
  (cond ((and (consp origin) (eq (car origin) :xyz)) (second origin))
        ((consp origin) (car origin))))

(defun origin-y (origin)
  (cond ((and (consp origin) (eq (car origin) :xyz)) (third origin))
        ((consp origin) (cdr origin))))

(defun origin-z (origin)
  "The z (px) of a value of transform-origin: 0 when it has none."
  (if (and (consp origin) (eq (car origin) :xyz)) (fourth origin) 0d0))

(defun p-bg-size (values)
  (let ((keys (mapcar #'value-keyword values)))
    (cond ((equal keys '(:cover)) :cover)
          ((equal keys '(:contain)) :contain)
          ((<= 1 (length values) 2)
           (flet ((one (v) (if (eq (value-keyword v) :auto)
                               :auto
                               (parse-length-percentage v nil))))
             (let ((w (one (first values)))
                   (h (if (second values) (one (second values)) :auto)))
               (and w h (cons w h)))))
          (t nil))))

(defparameter *mask-boxes*
  '(:border-box :padding-box :content-box :fill-box :stroke-box :view-box)
  "The <geometry-box> values of mask-origin and mask-clip.")

(defun p-mask-box (values)
  "A <geometry-box> (mask-origin, mask-clip); the legacy -webkit- keywords
border, padding and content are the boxes."
  (let ((k (value-keyword (single values))))
    (case k
      (:border :border-box) (:padding :padding-box) (:content :content-box)
      (t (and (member k *mask-boxes*) k)))))

(defun p-bg-repeat (values)
  (let ((keys (mapcar #'value-keyword values)))
    (cond ((equal keys '(:repeat-x)) '(:repeat . :no-repeat))
          ((equal keys '(:repeat-y)) '(:no-repeat . :repeat))
          ((and (<= 1 (length keys) 2)
                (every (lambda (k) (member k '(:repeat :no-repeat :space :round))) keys))
           (cons (first keys) (or (second keys) (first keys))))
          (t nil))))

(defun p-shadow-list (allow-inset)
  (lambda (values)
   (block fail
    (if (eq (value-keyword (single values)) :none)
        :none
        (let ((result '()))
          (dolist (part (split-on-comma values) (nreverse result))
            (let ((inset nil) (color nil) (lengths '()))
              (dolist (v part)
                (cond ((and allow-inset (eq (value-keyword v) :inset)) (setf inset t))
                      ((parse-length v)
                       (push (parse-length v) lengths))
                      ((parse-color v) (setf color (parse-color v)))
                      (t (return-from fail nil))))
              (setf lengths (nreverse lengths))
              (unless (<= 2 (length lengths) 4) (return nil))
              ;; (inset x y blur spread color)
              (push (list inset (first lengths) (second lengths)
                          (or (third lengths) 0d0) (or (fourth lengths) 0d0)
                          (or color :currentcolor))
                    result))))))))

(defun p-content (values)
  (let ((k (value-keyword (single values))))
    (cond ((member k '(:normal :none)) k)
          (t
           (let ((items '()))
             (dolist (v values (nreverse items))
               (cond ((eql v #\/) (return (nreverse items)))   ; alt text follows
                     ((and (consp v) (eq (car v) :string)) (push (cdr v) items))
                     ((member (value-keyword v) '(:open-quote :close-quote :no-open-quote
                                                  :no-close-quote))
                      (push (value-keyword v) items))
                     ((and (fn-p v) (string= (fn-name v) "attr"))
                      (let ((arg (first (split-on-ws (fn-args v)))))
                        (if (ident-p arg)
                            (push (list :attr (ascii-downcase (ident-name arg))) items)
                            (return nil))))
                     ((and (fn-p v) (member (fn-name v) '("counter" "counters")
                                            :test #'string=))
                      (let* ((parts (split-on-comma (fn-args v)))
                             (name (first (first parts))))
                        (unless (ident-p name) (return nil))
                        (if (string= (fn-name v) "counter")
                            (push (list :counter (ident-name name)
                                        (or (value-keyword (first (second parts))) :decimal))
                                  items)
                            (push (list :counters (ident-name name)
                                        (let ((s (first (second parts))))
                                          (if (and (consp s) (eq (car s) :string)) (cdr s) ""))
                                        (or (value-keyword (first (third parts))) :decimal))
                                  items))))
                     ((parse-image v) (push (parse-image v) items))
                     (t (return nil)))))))))

(defun p-counter-list (default)
  (lambda (values)
   (block fail
    (if (eq (value-keyword (single values)) :none)
        :none
        (let ((result '()) (rest values))
          (loop while rest
                do (let ((name (pop rest)))
                     (unless (ident-p name) (return-from fail nil))
                     (let ((n (and rest (token-number-p (first rest)) (integerp (cdr (first rest)))
                                   (cdr (pop rest)))))
                       (push (cons (ident-name name) (or n default)) result))))
          (nreverse result))))))

(defun p-quotes (values)
  (let ((k (value-keyword (single values))))
    (cond ((member k '(:auto :none)) k)
          ((and values (evenp (length values))
                (every (lambda (v) (and (consp v) (eq (car v) :string))) values))
           (mapcar #'cdr values))
          (t nil))))

(defun p-border-spacing (values)
  (and (<= 1 (length values) 2)
       (let ((h (parse-length (first values) nil))
             (v (if (second values) (parse-length (second values) nil) nil)))
         (and h (or (null (second values)) v)
              (cons h (or v h))))))

(defun p-radius (values)
  "One corner: (horizontal . vertical) radii."
  (and (<= 1 (length values) 2)
       (let ((h (parse-length-percentage (first values) nil))
             (v (and (second values) (parse-length-percentage (second values) nil))))
         (and h (or (null (second values)) v)
              (cons h (or v h))))))

(defun p-flex-basis (values)
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :content) :content (p-size values)))))

(defun p-gap (values)
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :normal) :normal (parse-length-percentage v nil)))))

(defun p-aspect-ratio (values)
  "auto, or the ratio as a list (W H), or (:auto W H) for auto && ratio
\(W and H double floats).  ASPECT-RATIO-NUMBER gives the number."
  (let ((values (remove #\/ values)) (auto nil))
    (when (eq (value-keyword (first values)) :auto) (setf auto t) (pop values))
    (when (eq (value-keyword (lastcar values)) :auto)
      (setf auto t values (butlast values)))
    (cond ((null values) (and auto :auto))
          ((and (<= 1 (length values) 2) (every #'token-number-p values))
           (let ((w (cdr (first values)))
                 (h (if (second values) (cdr (second values)) 1)))
             (cond ((or (<= w 0) (<= h 0)) :auto)
                   (auto (list :auto (coerce w 'double-float) (coerce h 'double-float)))
                   (t (list (coerce w 'double-float) (coerce h 'double-float))))))
          (t nil))))

(defun aspect-ratio-number (value)
  "The width / height of the computed aspect-ratio VALUE, or :AUTO."
  (if (consp value)
      (let ((ratio (if (eq (first value) :auto) (rest value) value)))
        (/ (first ratio) (second ratio)))
      :auto))

(defun p-alignment (&rest allowed)
  "justify-content, align-items ...: one keyword, with optional safe/unsafe
or first/last baseline."
  (lambda (values)
    (let ((keys (remove-if (lambda (k) (member k '(:safe :unsafe)))
                           (mapcar #'value-keyword values))))
      (cond ((equal keys '(:first :baseline)) :baseline)
            ((equal keys '(:last :baseline)) :last-baseline)
            ((and keys (null (cdr keys)))
             (let ((k (case (car keys)
                        ;; (justify-self keeps the physical sides)
                        ((:left :right) (if (member (car keys) allowed)
                                            (car keys)
                                            (if (eq (car keys) :left) :start :end)))
                        (:self-start :start) (:self-end :end)
                        (t (car keys)))))
               (and (member k allowed) k)))
            (t nil)))))

(defun p-transform (values)
  (if (eq (value-keyword (single values)) :none)
      :none
      (let ((result '()))
        (dolist (v values (nreverse result))
          (unless (fn-p v) (return nil))
          (let ((args (mapcar (lambda (part)
                                (let ((a (first part)))
                                  (cond ((null a) (return-from p-transform nil))
                                        ((token-number-p a) (cdr a))
                                        ((token-dimension-p a)
                                         (let ((unit (keyword-of (cddr a))))
                                           (if (member unit *angle-units*)
                                               (cons :deg (dim-px (make-dim (cadr a) unit)))
                                               (parse-length a))))
                                        (t (or (parse-length-percentage a)
                                               (return-from p-transform nil))))))
                              (let ((args (fn-args v)))
                                (if (find #\, args)
                                    (split-on-comma args)
                                    (mapcar #'list (split-on-ws args)))))))
            (push (cons (keyword-of (fn-name v)) args) result))))))

;; the names of the transform functions as Chrome prints them
(defparameter *transform-function-names*
  '((:translatex . "translateX") (:translatey . "translateY") (:translatez . "translateZ")
    (:scalex . "scaleX") (:scaley . "scaleY") (:scalez . "scaleZ")
    (:rotatex . "rotateX") (:rotatey . "rotateY") (:rotatez . "rotateZ")
    (:skewx . "skewX") (:skewy . "skewY")))

(defun transform-list-string (value)
  "The computed transform VALUE (a list of (function arg ...)) as text:
translateX(10px) rotate(10deg), as Chrome prints the computed value."
  (join-strings
   (mapcar (lambda (f)
             (let* ((kind (car f))
                    (name (or (cdr (assoc kind *transform-function-names*))
                              (string-downcase (symbol-name kind))))
                    ;; (a bare number is a length, but in the functions that
                    ;; take numbers)
                    (numbers (member kind '(:scale :scalex :scaley :scalez :scale3d
                                            :matrix :matrix3d :rotate3d))))
               (format nil "~A(~{~A~^, ~})" name
                       (mapcar (lambda (arg)
                                 (cond ((and (consp arg) (eq (car arg) :deg))
                                        (concat (format-px (cdr arg)) "deg"))
                                       ((realp arg)
                                        (if numbers (format-px arg) (concat (format-px arg) "px")))
                                       (t (serialize-value arg))))
                               (if (and (eq kind :skew) (null (cddr f)))
                                   ;; (skew(x) as skew(x, 0deg))
                                   (list (second f) (cons :deg 0))
                                   (cdr f))))))
           value)
   " "))

(defun p-translate (values)
  "none, or one to three lengths (the first two may be percentages): a
list (x y)."
  (if (eq (value-keyword (single values)) :none)
      :none
      (and (<= 1 (length values) 3)
           (let ((x (parse-length-percentage (first values)))
                 (y (if (second values) (parse-length-percentage (second values)) 0d0))
                 (z (and (third values) (parse-length (third values)))))
             (and x y (or z (null (third values)))
                  (if z (list x y z) (list x y)))))))

(defun individual-transform-functions (rotate scale)
  "The transform functions (as P-TRANSFORM gives them) of the rotate and
scale properties ROTATE and SCALE (kept as they were written, :raw): the
rotation first.  NIL for none or what cannot be read."
  (flet ((values-of (v) (and (consp v) (eq (car v) :raw) (cdr v)))
         (angle (v)
           (and (token-dimension-p v) (member (keyword-of (cddr v)) *angle-units*)
                (cons :deg (dim-px (make-dim (cadr v) (keyword-of (cddr v)))))))
         (num (v)
           (cond ((token-number-p v) (coerce (cdr v) 'double-float))
                 ((token-percentage-p v) (* 0.01d0 (cdr v))))))
    (append
     ;; rotate: <angle> | [x | y | z | <number>{3}] && <angle>
     (let* ((values (values-of rotate))
            (angle (find-if #'angle values))
            (rest (remove angle values :count 1)))
       (when angle
         (let ((axis (cond ((null rest) '(0 0 1))
                           ((and (null (cdr rest)) (value-keyword (first rest)))
                            (case (value-keyword (first rest))
                              (:x '(1 0 0)) (:y '(0 1 0)) (:z '(0 0 1))))
                           ((and (= (length rest) 3) (every #'token-number-p rest))
                            (mapcar #'num rest)))))
           (when axis
             (list (list* :rotate3d (append axis (list (angle angle)))))))))
     ;; scale: [<number> | <percentage>]{1,3}
     (let ((values (values-of scale)))
       (when (and values (<= (length values) 3) (every #'num values))
         (let* ((sx (num (first values)))
                (sy (if (second values) (num (second values)) sx))
                (sz (if (third values) (num (third values)) 1d0)))
           (list (list :scale3d sx sy sz))))))))

(defun transformed-style-p (style)
  "True when STYLE has a transform: the transform, translate, rotate or
scale property is not none."
  (or (consp (style-ref style +transform+)) (consp (style-ref style +translate+))
      (consp (style-ref style +rotate+)) (consp (style-ref style +scale+))))

(defun p-track-size (v)
  (cond ((eq (value-keyword v) :auto) :auto)
        ((member (value-keyword v) '(:min-content :max-content)) (value-keyword v))
        ((and (token-dimension-p v) (ascii-equal (cddr v) "fr")) (list :fr (cadr v)))
        ((and (fn-p v) (string= (fn-name v) "minmax"))
         (let ((parts (split-on-comma (fn-args v))))
           (and (= (length parts) 2)
                (let ((a (p-track-size (first (first parts))))
                      (b (p-track-size (first (second parts)))))
                  (and a b (list :minmax a b))))))
        ((and (fn-p v) (string= (fn-name v) "fit-content"))
         (let ((lp (parse-length-percentage (first (split-on-ws (fn-args v))) nil)))
           (and lp (list :fit-content lp))))
        (t (parse-length-percentage v nil))))

(defun p-subgrid-names (values)
  "The line names after subgrid: a list of (:names \"a\" ...), one for
each line (repeat(n, [a] ...) repeats them); NIL when VALUES are invalid."
  (let ((result '()))
    (dolist (v values (cons :subgrid (nreverse result)))
      (cond ((and (consp v) (eq (car v) :block) (eql (cadr v) #\[))
             (push (cons :names (mapcar #'ident-name (remove-if-not #'ident-p (cddr v))))
                   result))
            ((and (fn-p v) (string= (fn-name v) "repeat"))
             (let* ((parts (split-on-comma (fn-args v)))
                    (count (first (first parts)))
                    (names (and (second parts) (p-subgrid-names (split-on-ws (second parts))))))
               (unless (and names (token-number-p count) (integerp (cdr count))
                            (plusp (cdr count)))
                 (return nil))
               (dotimes (i (min (cdr count) 1000))
                 (dolist (n (cdr names)) (push n result)))))
            (t (return nil))))))

(defun p-auto-track-list (values)
  "grid-auto-columns/rows: a list of track sizes."
  (let ((v (p-track-list values)))
    (and (consp v) (not (eq (car v) :subgrid)) v)))

(defun p-track-list (values)
  "grid-template-columns/rows: a list of track sizes; line names are
(:names \"a\" ...); repeat(auto-fill, ...) is (:repeat :auto-fill . tracks).
subgrid is (:subgrid (:names ...) ...)."
  (cond
    ((eq (value-keyword (single values)) :none) :none)
    ((eq (value-keyword (first values)) :subgrid) (p-subgrid-names (rest values)))
    (t
      (let ((result '()))
        (dolist (v values (nreverse result))
          (cond ((and (consp v) (eq (car v) :block) (eql (cadr v) #\[))
                 (push (cons :names (mapcar #'ident-name
                                            (remove-if-not #'ident-p (cddr v))))
                       result))
                ((and (fn-p v) (string= (fn-name v) "repeat"))
                 (let* ((parts (split-on-comma (fn-args v)))
                        (count (first (first parts)))
                        (tracks (and (second parts)
                                     (p-track-list (split-on-ws (second parts))))))
                   (unless (and tracks (listp tracks) (not (eq (car tracks) :subgrid)))
                     (return nil))
                   (cond ((and (token-number-p count) (integerp (cdr count)) (plusp (cdr count)))
                          (dotimes (i (min (cdr count) 1000))
                            (dolist (tr tracks) (push tr result))))
                         ((member (value-keyword count) '(:auto-fill :auto-fit))
                          (push (list* :repeat (value-keyword count) tracks) result))
                         (t (return nil)))))
                ((member (value-keyword v) '(:subgrid :masonry)) (return nil))
                (t (let ((size (p-track-size v)))
                     (unless size (return nil))
                     (push size result)))))))))

(defun p-grid-line (values)
  "grid-row-start ...: :auto, an integer, (:span n), (:name \"x\") or (:span-name \"x\")."
  (let ((keys (mapcar #'value-keyword values)))
    (cond ((equal keys '(:auto)) :auto)
          ((and (member :span keys) (find-if #'token-number-p values))
           (list :span (cdr (find-if #'token-number-p values))))
          ((member :span keys)
           (let ((name (find-if (lambda (v) (and (ident-p v) (not (ident-is v "span")))) values)))
             (if name (list :span-name (ident-name name)) (list :span 1))))
          ((find-if #'token-number-p values)
           (let ((n (cdr (find-if #'token-number-p values))))
             (and (integerp n) (/= n 0) n)))
          ((ident-p (single values)) (list :name (ident-name (single values))))
          (t nil))))

(defun p-grid-areas (values)
  (cond ((eq (value-keyword (single values)) :none) :none)
        ((and values (every (lambda (v) (and (consp v) (eq (car v) :string))) values))
         (mapcar (lambda (v) (split-ascii-whitespace (cdr v))) values))
        (t nil)))

(defun p-auto-flow (values)
  (let ((keys (mapcar #'value-keyword values)))
    (and keys (every (lambda (k) (member k '(:row :column :dense))) keys)
         (if (member :column keys)
             (if (member :dense keys) :column-dense :column)
             (if (member :dense keys) :row-dense :row)))))

(defun p-cursor (values)
  (let ((last (lastcar (split-on-comma values))))
    (and last (value-keyword (lastcar last)))))

(defun p-time-list (values)
  (funcall (p-comma-list (lambda (part)
                           (let ((v (single part)))
                             (and (token-dimension-p v)
                                  (let ((d (dimension-value v)))
                                    (and (member (dim-unit d) *time-units*) (dim-px d)))))))
           values))

(defun p-ident-list (values)
  (funcall (p-comma-list (lambda (part)
                           (let ((v (single part)))
                             (cond ((ident-p v) (ident-name v))
                                   ((and (consp v) (eq (car v) :string)) (cdr v))
                                   (t nil)))))
           values))

;;; easing functions: a keyword (:linear :ease :ease-in :ease-out
;;; :ease-in-out :step-start :step-end), (:cubic-bezier x1 y1 x2 y2),
;;; (:steps n position) or (:linear-points (output . input-or-nil) ...)

(defun easing-number (part)
  (let ((v (single part)))
    (and (token-number-p v) (coerce (cdr v) 'double-float))))

(defun parse-easing (v)
  "The easing function of the component value V, or NIL."
  (cond
    ((ident-p v)
     (let ((k (value-keyword v)))
       (and (member k '(:linear :ease :ease-in :ease-out :ease-in-out :step-start :step-end))
            k)))
    ((fn-p v)
     (let ((args (mapcar #'split-on-ws (split-on-comma (fn-args v)))))
       (cond
         ((string= (fn-name v) "cubic-bezier")
          (let ((numbers (mapcar #'easing-number args)))
            (and (= (length numbers) 4) (every #'identity numbers)
                 (<= 0 (first numbers) 1) (<= 0 (third numbers) 1)
                 (cons :cubic-bezier numbers))))
         ((string= (fn-name v) "steps")
          (let* ((count (single (first args)))
                 (n (and (token-number-p count) (integerp (cdr count)) (cdr count)))
                 (position (if (second args) (value-keyword (single (second args))) :end)))
            (and n (plusp n) (null (cddr args))
                 (member position '(:start :end :jump-start :jump-end :jump-none :jump-both))
                 (or (not (eq position :jump-none)) (> n 1))
                 (list :steps n (case position (:start :jump-start) (:end :jump-end)
                                  (t position))))))
         ((string= (fn-name v) "linear")
          (let ((points '()))
            (dolist (part args)
              (let ((out (and (token-number-p (first part)) (coerce (cdr (first part)) 'double-float)))
                    (ins (remove-if-not #'token-percentage-p (rest part))))
                (unless (and out (= (length ins) (length (rest part))) (<= (length ins) 2))
                  (return-from parse-easing nil))
                (if ins
                    (dolist (p ins) (push (cons out (/ (cdr p) 100d0)) points))
                    (push (cons out nil) points))))
            (and (>= (length points) 2) (cons :linear-points (nreverse points)))))
         (t nil))))
    (t nil)))

(defun easing-string (easing)
  "The CSS text of the easing function EASING."
  (cond ((keywordp easing) (string-downcase (symbol-name easing)))
        ((eq (first easing) :cubic-bezier)
         (format nil "cubic-bezier(~{~A~^, ~})" (mapcar #'format-px (rest easing))))
        ((eq (first easing) :steps)
         (if (eq (third easing) :jump-end)
             (format nil "steps(~D)" (second easing))
             (format nil "steps(~D, ~(~A~))" (second easing)
                     (if (eq (third easing) :jump-start) "start" (third easing)))))
        ((eq (first easing) :linear-points)
         (format nil "linear(~{~A~^, ~})"
                 (mapcar (lambda (p)
                           (if (cdr p)
                               (format nil "~A ~A%" (format-px (car p)) (format-px (* 100 (cdr p))))
                               (format-px (car p))))
                         (rest easing))))
        (t "ease")))

(defun p-easing-list (values)
  (funcall (p-comma-list (lambda (part) (parse-easing (single part)))) values))

(defun p-iteration-count-list (values)
  (funcall (p-comma-list (lambda (part)
                           (let ((v (single part)))
                             (cond ((eq (value-keyword v) :infinite) :infinite)
                                   ((and (token-number-p v) (>= (cdr v) 0)) (cdr v))
                                   (t nil)))))
           values))

(defun p-keyword-list (&rest keywords)
  (lambda (values)
    (funcall (p-comma-list (lambda (part)
                             (let ((k (value-keyword (single part))))
                               (and (member k keywords) k))))
             values)))

(defun p-animation-timeline (part)
  "auto | none | scroll( [ <scroller> || <axis> ]? ) as (:scroll SCROLLER
AXIS) | view( [ <axis> || <inset> ]? ) as (:view AXIS INSET) | a named
timeline as its name (a string).  INSET as VIEW-TIMELINE-INSET's items."
  (let ((v (single part)))
    (cond ((null v) nil)
          ((member (value-keyword v) '(:auto :none)) (value-keyword v))
          ((ident-p v) (and (string-prefix-p "--" (ident-name v)) (ident-name v)))
          ((and (fn-p v) (string= (ascii-downcase (fn-name v)) "scroll"))
           (let ((scroller nil) (axis nil))
             (dolist (a (split-on-ws (fn-args v)) (list :scroll (or scroller :nearest)
                                                        (or axis :block)))
               (let ((k (value-keyword a)))
                 (cond ((and (null scroller) (member k '(:nearest :root :self)))
                        (setf scroller k))
                       ((and (null axis) (member k '(:block :inline :x :y)))
                        (setf axis k))
                       (t (return nil)))))))
          ((and (fn-p v) (string= (ascii-downcase (fn-name v)) "view"))
           (let* ((args (split-on-ws (fn-args v)))
                  (axis (find-if (lambda (a) (member (value-keyword a) '(:block :inline :x :y)))
                                 args))
                  (rest (remove axis args :count 1))
                  (inset (if rest (p-view-timeline-inset-item rest) (list :auto :auto))))
             (and inset (not (find-if (lambda (a) (member (value-keyword a)
                                                          '(:block :inline :x :y)))
                                      rest))
                  (list :view (if axis (value-keyword axis) :block) inset))))
          (t nil))))

;;; ---- scroll and view timelines (scroll-timeline, view-timeline,
;;; timeline-scope, animation-range)

(defun p-timeline-name (part)
  "none, or a <dashed-ident> as its name (a string)."
  (let ((v (single part)))
    (cond ((null v) nil)
          ((eq (value-keyword v) :none) :none)
          ((and (ident-p v) (string-prefix-p "--" (ident-name v))) (ident-name v))
          (t nil))))

(defun p-timeline-scope (values)
  "none | <dashed-ident># : :NONE or the names."
  (if (and (single values) (eq (value-keyword (single values)) :none))
      :none
      (funcall (p-comma-list (lambda (part)
                               (let ((name (p-timeline-name part)))
                                 (and (stringp name) name))))
               values)))

(defun timeline-offset (v)
  "A <length-percentage> of a timeline range or inset: (:pct N), (:px
LENGTH) or (:calc CALC)."
  (let ((l (and (not (token-number-p v)) (parse-length-percentage v))))
    (cond ((and (token-number-p v) (zerop (cdr v))) (list :px 0))
          ((null l) nil)
          ((pct-p l) (list :pct (pct-value l)))
          ((calc-p l) (list :calc l))
          (t (list :px l)))))

(defun p-view-timeline-inset-item (part)
  "[ auto | <length-percentage> ]{1,2} as (START END), each :AUTO or an offset."
  (let ((items (mapcar (lambda (v)
                         (if (eq (value-keyword v) :auto) :auto (timeline-offset v)))
                       part)))
    (and (<= 1 (length items) 2) (every #'identity items)
         (list (first items) (or (second items) (first items))))))

(defparameter *timeline-range-names*
  '(:cover :contain :entry :exit :entry-crossing :exit-crossing))

(defun parse-range-boundary (words)
  "normal | <length-percentage> | <timeline-range-name> <length-percentage>?
at the start of WORDS: :NORMAL, or (NAME OFFSET) where NAME is NIL or a
range name and OFFSET NIL (0% for a start, 100% for an end) or an offset;
and the words left."
  (let ((k (and words (value-keyword (first words)))))
    (cond ((null words) (values nil words))
          ((eq k :normal) (values :normal (rest words)))
          ((member k *timeline-range-names*)
           (let ((offset (and (rest words) (timeline-offset (second words)))))
             (values (list k offset) (if offset (cddr words) (rest words)))))
          (t (let ((offset (timeline-offset (first words))))
               (if offset
                   (values (list nil offset) (rest words))
                   (values nil words)))))))

(defun p-range-boundary (part)
  (multiple-value-bind (boundary rest) (parse-range-boundary part)
    (and boundary (null rest) boundary)))

(defun p-animation-range-item (part)
  "<'animation-range-start'> <'animation-range-end'>? as (START . END): an
end not given is the range of a start with a name, else normal."
  (multiple-value-bind (start rest) (parse-range-boundary part)
    (and start
         (if rest
             (multiple-value-bind (end more) (parse-range-boundary rest)
               (and end (null more) (cons start end)))
             (cons start (if (and (consp start) (first start))
                             (list (first start) nil)
                             :normal))))))

(defun p-color-scheme (values)
  "normal, or the names of the schemes (lowercase strings, with \"only\")."
  (let ((words (split-on-ws values)))
    (cond ((and (single words) (eq (value-keyword (single words)) :normal)) :normal)
          ((and words (every #'ident-p words)
                (notany (lambda (w) (member (value-keyword w) '(:normal :none))) words))
           (mapcar (lambda (w) (ascii-downcase (ident-name w))) words))
          (t nil))))

(defun p-raw (values)
  "Keep the component values as they are (for properties not interpreted yet)."
  (and values (cons :raw values)))

(defun p-contain-intrinsic (values)
  "none | <length> | auto && [<length> | none]: :none, a length, or
(:auto . length-or-:none)."
  (flet ((one (v) (if (eq (value-keyword v) :none) :none (parse-length v nil))))
    (case (length values)
      (1 (one (first values)))
      (2 (let* ((auto (position :auto values :key #'value-keyword))
                (other (and auto (one (nth (- 1 auto) values)))))
           (and other (cons :auto other)))))))

(defun p-none-or-raw (values)
  "none, or the component values as they are."
  (if (eq (value-keyword (single values)) :none) :none (p-raw values)))

(defun p-text-combine-upright (values)
  "none | all | digits <integer [2,4]>?: the digits as (:digits . N)."
  (let ((k (value-keyword (first values))))
    (case k
      ((:none :all) (and (null (rest values)) k))
      (:digits (cond ((null (rest values)) (cons :digits 2))
                     ((null (cddr values))
                      (let ((n (parse-integer-value (second values))))
                        (and (integerp n) (<= 2 n 4) (cons :digits n))))))
      (t nil))))

(defun p-kw-words (&rest keywords)
  "One or more different keywords of KEYWORDS: the keyword, or a list of them."
  (lambda (values)
    (let ((keys (mapcar #'value-keyword values)))
      (and keys
           (every (lambda (k) (and k (member k keywords))) keys)
           (= (length keys) (length (remove-duplicates keys)))
           (if (cdr keys) keys (car keys))))))

(defun p-scrollbar-color (values)
  "auto, or the colors of the thumb and the track: a list of two colors."
  (cond ((eq (value-keyword (single values)) :auto) :auto)
        ((= (length values) 2)
         (let ((thumb (parse-color (first values))) (track (parse-color (second values))))
           (and thumb track (list thumb track))))
        (t nil)))

(defun p-zoom (values)
  "normal, a number or a percentage: the factor (a number)."
  (let ((v (single values)))
    (cond ((null v) nil)
          ((eq (value-keyword v) :normal) 1)
          ((and (token-number-p v) (>= (cdr v) 0)) (cdr v))
          ((and (consp v) (eq (car v) :percentage) (>= (cdr v) 0)) (/ (cdr v) 100d0))
          (t nil))))

(defun p-font-palette (values)
  (let ((v (single values)))
    (cond ((member (value-keyword v) '(:normal :light :dark)) (value-keyword v))
          ((and (ident-p v) (string-prefix-p "--" (ident-name v))) (cons :raw values))
          (t nil))))

(defparameter *ligature-keywords*
  '(:common-ligatures :no-common-ligatures :discretionary-ligatures
    :no-discretionary-ligatures :historical-ligatures :no-historical-ligatures
    :contextual :no-contextual))

(defparameter *numeric-keywords*
  '(:lining-nums :oldstyle-nums :proportional-nums :tabular-nums :diagonal-fractions
    :stacked-fractions :ordinal :slashed-zero))

(defparameter *caps-keywords*
  '(:small-caps :all-small-caps :petite-caps :all-petite-caps :unicase :titling-caps))

(defparameter *other-variant-keywords*
  '(:jis78 :jis83 :jis90 :jis04 :simplified :traditional :full-width :proportional-width
    :ruby :sub :super :historical-forms)
  "The values of font-variant for longhands that are not kept (east-asian,
position, alternates).")

(defparameter *blend-modes*
  '(:normal :multiply :screen :overlay :darken :lighten :color-dodge :color-burn
    :hard-light :soft-light :difference :exclusion :hue :saturation :color :luminosity))

;;; clip: rect(top, right, bottom, left) (commas or spaces), each a
;;; length or auto: (:rect top right bottom left)
(defun p-clip (values)
  (let ((v (single values)))
    (cond ((eq (value-keyword v) :auto) :auto)
          ((and (fn-p v) (string= (fn-name v) "rect"))
           (let* ((args (fn-args v))
                  (parts (if (find #\, args)
                             (mapcar (lambda (part) (and part (null (cdr part)) (first part)))
                                     (split-on-comma args))
                             (split-on-ws args))))
             (and (= (length parts) 4)
                  (let ((edges (mapcar (lambda (e)
                                         (cond ((null e) nil)
                                               ((eq (value-keyword e) :auto) :auto)
                                               (t (parse-length e t))))
                                       parts)))
                    (and (every #'identity edges) (cons :rect edges))))))
          (t nil))))

(defun p-line-clamp (values)
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :none) :none (parse-integer-value v)))))

(defun p-text-box-edge (values)
  "auto, or an over edge and an optional under edge: a list of keywords."
  (let ((keywords (mapcar #'value-keyword values)))
    (cond ((equal keywords '(:auto)) :auto)
          ;; (one keyword names both edges, so it cannot be cap or ex)
          ((and (null (cdr keywords))
                (member (first keywords) '(:text :ideographic :ideographic-ink)))
           (list (first keywords) (first keywords)))
          ((and (= (length keywords) 2)
                (member (first keywords) '(:text :cap :ex :ideographic :ideographic-ink))
                (member (second keywords) '(:text :alphabetic :ideographic :ideographic-ink)))
           keywords)
          (t nil))))

(defun p-tab-size (values)
  (let ((v (single values)))
    (and v (or (and (token-number-p v) (cons :multiplier (cdr v))) (parse-length v nil)))))

(defun p-text-indent (values)
  (let ((v (find-if-not #'value-keyword values)))
    (and v (parse-length-percentage v))))

(defun p-object-position (values) (p-position values))

(defun p-columns-count (values)
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :auto) :auto (parse-integer-value v)))))

(defun p-length-auto (values)
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :auto) :auto (parse-length v nil)))))

(defun p-color-auto (values)
  (let ((v (single values)))
    (and v (if (eq (value-keyword v) :auto) :auto (parse-color v)))))

(defun p-container-type (values)
  "normal | [ size | inline-size ] || scroll-state : :normal, :size,
:inline-size, :scroll-state, or (:size :scroll-state), (:inline-size
:scroll-state)."
  (let ((keys (mapcar #'value-keyword values)))
    (cond ((member nil keys) nil)
          ((equal keys '(:normal)) :normal)
          ((equal keys '(:scroll-state)) :scroll-state)
          (t (let ((size (remove :scroll-state keys)))
               (and (= (length size) 1)
                    (<= (count :scroll-state keys) 1)
                    (member (first size) '(:size :inline-size))
                    (if (member :scroll-state keys)
                        (list (first size) :scroll-state)
                        (first size))))))))

(defun p-container-name (values)
  "none | <custom-ident>+ : :NONE or a list of the names (strings)."
  (cond ((null values) nil)
        ((and (null (cdr values)) (eq (value-keyword (first values)) :none)) :none)
        ((every (lambda (v)
                  (and (ident-p v)
                       (not (member (value-keyword v)
                                    '(:none :and :or :not :initial :inherit :unset
                                      :revert :revert-layer :default)))))
                values)
         (mapcar #'ident-name values))
        (t nil)))

(defprops
  ;; name inherited initial parser compute
  ("display" nil :inline #'p-display)
  ("position" nil :static (p-kw :static :relative :absolute :fixed :sticky :-webkit-sticky))
  ("top" nil :auto #'p-lp-auto)
  ("right" nil :auto #'p-lp-auto)
  ("bottom" nil :auto #'p-lp-auto)
  ("left" nil :auto #'p-lp-auto)
  ("float" nil :none (p-kw :none :left :right :inline-start :inline-end))
  ("clear" nil :none (p-kw :none :left :right :both :inline-start :inline-end))
  ("z-index" nil :auto #'p-z-index)
  ("box-sizing" nil :content-box (p-kw :content-box :border-box))
  ("width" nil :auto #'p-size)
  ("height" nil :auto #'p-size)
  ("min-width" nil :auto #'p-min-size)
  ("min-height" nil :auto #'p-min-size)
  ("max-width" nil :none #'p-max-size)
  ("max-height" nil :none #'p-max-size)
  ("margin-top" nil 0d0 #'p-lp-auto)
  ("margin-right" nil 0d0 #'p-lp-auto)
  ("margin-bottom" nil 0d0 #'p-lp-auto)
  ("margin-left" nil 0d0 #'p-lp-auto)
  ("padding-top" nil 0d0 #'p-lp-nn)
  ("padding-right" nil 0d0 #'p-lp-nn)
  ("padding-bottom" nil 0d0 #'p-lp-nn)
  ("padding-left" nil 0d0 #'p-lp-nn)
  ("border-top-width" nil 3d0 #'p-line-width :line-width)
  ("border-right-width" nil 3d0 #'p-line-width :line-width)
  ("border-bottom-width" nil 3d0 #'p-line-width :line-width)
  ("border-left-width" nil 3d0 #'p-line-width :line-width)
  ("border-top-style" nil :none #'p-line-style)
  ("border-right-style" nil :none #'p-line-style)
  ("border-bottom-style" nil :none #'p-line-style)
  ("border-left-style" nil :none #'p-line-style)
  ("border-top-color" nil :currentcolor #'p-color)
  ("border-right-color" nil :currentcolor #'p-color)
  ("border-bottom-color" nil :currentcolor #'p-color)
  ("border-left-color" nil :currentcolor #'p-color)
  ("border-top-left-radius" nil '(0d0 . 0d0) #'p-radius)
  ("border-top-right-radius" nil '(0d0 . 0d0) #'p-radius)
  ("border-bottom-right-radius" nil '(0d0 . 0d0) #'p-radius)
  ("border-bottom-left-radius" nil '(0d0 . 0d0) #'p-radius)
  ("overflow-x" nil :visible (p-kw :visible :hidden :clip :scroll :auto :overlay))
  ("overflow-y" nil :visible (p-kw :visible :hidden :clip :scroll :auto :overlay))
  ("overflow-anchor" nil :auto (p-kw :auto :none))
  ("scrollbar-gutter" nil :auto #'p-scrollbar-gutter)
  ("scrollbar-width" nil :auto (p-kw :auto :thin :none))
  ("visibility" t :visible (p-kw :visible :hidden :collapse))
  ("opacity" nil 1 #'p-opacity)
  ("aspect-ratio" nil :auto #'p-aspect-ratio)
  ;; text and fonts
  ("color" t +black+ #'p-color :color)
  ("font-family" t '(:standard) #'p-font-family)
  ("font-size" t 16d0 #'p-font-size :font-size)
  ("font-weight" t 400 #'p-font-weight :font-weight)
  ("font-style" t :normal (p-kw :normal :italic :oblique))
  ("font-variant-caps" t :normal (p-kw :normal :small-caps :all-small-caps :petite-caps
                                   :all-petite-caps :unicase :titling-caps))
  ("font-stretch" t :normal (p-any (p-kw :normal :ultra-condensed :extra-condensed :condensed
                                         :semi-condensed :semi-expanded :expanded
                                         :extra-expanded :ultra-expanded)
                                   #'p-lp-nn))
  ("font-size-adjust" t :none (lambda (values)
                                (let ((v (lastcar values)))
                                  (cond ((eq (value-keyword v) :none) :none)
                                        ((token-number-p v) (cdr v))
                                        (t nil)))))
  ("line-height" t :normal #'p-line-height :line-height)
  ("text-align" t :start (p-kw :start :end :left :right :center :justify :match-parent
                               :-webkit-center :-webkit-left :-webkit-right :-moz-center
                               :-webkit-match-parent :justify-all)
                :text-align)
  ("text-align-last" t :auto (p-kw :auto :start :end :left :right :center :justify))
  ("text-indent" t 0d0 #'p-text-indent)
  ("text-transform" t :none (p-kw :none :capitalize :uppercase :lowercase :full-width
                                  :full-size-kana))
  ("text-decoration-line" nil :none #'p-text-decoration-line)
  ("text-decoration-color" nil :currentcolor #'p-color)
  ("text-decoration-style" nil :solid (p-kw :solid :double :dotted :dashed :wavy))
  ("text-decoration-thickness" nil :auto (p-any (p-kw :auto :from-font) #'p-lp))
  ("text-underline-offset" t :auto (p-any (p-kw :auto) #'p-lp))
  ("letter-spacing" t 0d0 #'p-spacing)
  ("word-spacing" t 0d0 #'p-spacing)
  ("white-space" t :normal (p-kw :normal :nowrap :pre :pre-wrap :pre-line :break-spaces
                                 :-webkit-nowrap :-moz-pre-wrap))
  ("word-break" t :normal (p-kw :normal :break-all :keep-all :break-word :auto-phrase))
  ("overflow-wrap" t :normal (p-kw :normal :break-word :anywhere))
  ("line-break" t :auto (p-kw :auto :loose :normal :strict :anywhere))
  ;; (the values Chrome knows)
  ("text-spacing-trim" t :normal (p-kw :normal :space-all :space-first :trim-start))
  ("text-autospace" t :no-autospace (p-kw :normal :no-autospace))
  ("text-overflow" nil :clip (p-any (p-kw :clip :ellipsis) #'p-string))
  ("text-box-trim" nil :none (p-kw :none :trim-start :trim-end :trim-both))
  ("text-box-edge" t :auto #'p-text-box-edge)
  ("vertical-align" nil :baseline #'p-vertical-align)
  ("direction" t :ltr (p-kw :ltr :rtl))
  ("unicode-bidi" nil :normal (p-kw :normal :embed :isolate :bidi-override :isolate-override
                                    :plaintext :-webkit-isolate :-webkit-plaintext
                                    :-moz-isolate :-webkit-isolate-override))
  ("writing-mode" t :horizontal-tb
   (let ((kw (p-kw :horizontal-tb :vertical-rl :vertical-lr :sideways-rl :sideways-lr
                   :lr :lr-tb :rl :tb :tb-rl)))
     ;; (the SVG 1.1 values stand for the CSS ones)
     (lambda (values)
       (let ((k (funcall kw values)))
         (case k
           ((:lr :lr-tb :rl) :horizontal-tb)
           ((:tb :tb-rl) :vertical-rl)
           (t k))))))
  ("text-orientation" t :mixed
   (let ((kw (p-kw :mixed :upright :sideways :sideways-right)))
     (lambda (values)
       (let ((k (funcall kw values)))
         (if (eq k :sideways-right) :sideways k)))))
  ("text-combine-upright" t :none #'p-text-combine-upright)
  ("tab-size" t '(:multiplier . 8) #'p-tab-size)
  ("hyphens" t :manual (p-kw :none :manual :auto))
  ("font-feature-settings" t :normal #'p-raw)
  ("font-variation-settings" t :normal #'p-raw)
  ("text-shadow" t :none (p-shadow-list nil))
  ("ruby-position" t :over (p-kw :over :under :alternate :inter-character))
  ("ruby-align" t :space-around (p-kw :start :center :space-between :space-around))
  ;; backgrounds
  ("background-color" nil +transparent+ #'p-color)
  ("background-image" nil '(:none) (p-comma-list #'p-image))
  ("background-position" nil (list (cons (make-pct 0) (make-pct 0)))
                         (p-comma-list #'p-position))
  ("background-size" nil '((:auto . :auto)) (p-comma-list #'p-bg-size))
  ("background-repeat" nil '((:repeat . :repeat)) (p-comma-list #'p-bg-repeat))
  ("background-attachment" nil '(:scroll) (p-comma-list (p-kw :scroll :fixed :local)))
  ("background-origin" nil '(:padding-box)
                       (p-comma-list (p-kw :border-box :padding-box :content-box)))
  ("background-clip" nil '(:border-box)
                     (p-comma-list (p-kw :border-box :padding-box :content-box :text
                                         :border-area)))
  ;; lists
  ("list-style-type" t :disc (p-any (lambda (values) (value-keyword (single values)))
                                    #'p-string))
  ("list-style-position" t :outside (p-kw :inside :outside))
  ("list-style-image" t :none #'p-image)
  ;; tables
  ("border-collapse" t :separate (p-kw :separate :collapse))
  ("border-spacing" t '(0d0 . 0d0) #'p-border-spacing)
  ("caption-side" t :top (p-kw :top :bottom))
  ("table-layout" nil :auto (p-kw :auto :fixed))
  ("empty-cells" t :show (p-kw :show :hide))
  ;; flexbox and alignment
  ("flex-direction" nil :row (p-kw :row :row-reverse :column :column-reverse))
  ("flex-wrap" nil :nowrap (p-kw :nowrap :wrap :wrap-reverse))
  ("flex-grow" nil 0 #'p-number-nn)
  ("flex-shrink" nil 1 #'p-number-nn)
  ("flex-basis" nil :auto #'p-flex-basis)
  ("justify-content" nil :normal (p-alignment :normal :start :end :flex-start :flex-end
                                              :center :space-between :space-around
                                              :space-evenly :stretch))
  ("align-items" nil :normal (p-alignment :normal :start :end :flex-start :flex-end :center
                                          :baseline :last-baseline :stretch))
  ("align-self" nil :auto (p-alignment :auto :normal :start :end :flex-start :flex-end
                                       :center :baseline :last-baseline :stretch))
  ("align-content" nil :normal (p-alignment :normal :start :end :flex-start :flex-end
                                            :center :space-between :space-around
                                            :space-evenly :stretch :baseline))
  ("justify-items" nil :normal (p-alignment :normal :start :end :flex-start :flex-end
                                            :center :baseline :stretch :legacy))
  ("justify-self" nil :auto (p-alignment :auto :normal :start :end :flex-start :flex-end
                                         :center :baseline :stretch :left :right))
  ("order" nil 0 #'p-integer)
  ("row-gap" nil :normal #'p-gap)
  ("column-gap" nil :normal #'p-gap)
  ;; grid
  ("grid-template-columns" nil :none #'p-track-list)
  ("grid-template-rows" nil :none #'p-track-list)
  ("grid-template-areas" nil :none #'p-grid-areas)
  ("grid-auto-flow" nil :row #'p-auto-flow)
  ("grid-auto-columns" nil '(:auto) #'p-auto-track-list)
  ("grid-auto-rows" nil '(:auto) #'p-auto-track-list)
  ("grid-row-start" nil :auto #'p-grid-line)
  ("grid-row-end" nil :auto #'p-grid-line)
  ("grid-column-start" nil :auto #'p-grid-line)
  ("grid-column-end" nil :auto #'p-grid-line)
  ;; others
  ("cursor" t :auto #'p-cursor)
  ("outline-width" nil 3d0 #'p-line-width :line-width)
  ("outline-style" nil :none (p-any (p-kw :auto) #'p-line-style))
  ("outline-color" nil :currentcolor (p-any (p-kw :invert) #'p-color))
  ("outline-offset" nil 0d0 #'p-length)
  ("box-shadow" nil :none (p-shadow-list t))
  ("transform" nil :none #'p-transform)
  ("translate" nil :none #'p-translate)
  ("transform-origin" nil nil #'p-transform-origin)
  ("transform-style" nil :flat (p-kw :flat :preserve-3d))
  ("content" nil :normal #'p-content)
  ("counter-reset" nil :none (p-counter-list 0))
  ("counter-increment" nil :none (p-counter-list 1))
  ("counter-set" nil :none (p-counter-list 0))
  ("quotes" t :auto #'p-quotes)
  ("object-fit" nil :fill (p-kw :fill :contain :cover :none :scale-down))
  ("object-position" nil (cons (make-pct 50) (make-pct 50)) #'p-object-position)
  ("pointer-events" t :auto (p-kw :auto :none :all :visible :painted :fill :stroke
                                  :visiblepainted :visiblefill :visiblestroke
                                  :bounding-box))
  ("user-select" nil :auto (p-kw :auto :none :text :all :contain))
  ("appearance" nil :none (lambda (values) (value-keyword (single values))))
  ("resize" nil :none (p-kw :none :both :horizontal :vertical :block :inline))
  ("filter" nil :none #'p-raw)
  ("clip-path" nil :none #'p-raw)
  ("clip" nil :auto #'p-clip)
  ("mask-image" nil '(:none) (p-comma-list #'p-image))
  ("mask-position" nil (list (cons (make-pct 0) (make-pct 0))) (p-comma-list #'p-position))
  ("mask-size" nil '((:auto . :auto)) (p-comma-list #'p-bg-size))
  ("mask-repeat" nil '((:repeat . :repeat)) (p-comma-list #'p-bg-repeat))
  ("mask-origin" nil '(:border-box) (p-comma-list #'p-mask-box))
  ("mask-clip" nil '(:border-box) (p-comma-list (p-any #'p-mask-box (p-kw :no-clip))))
  ("mask-mode" nil '(:match-source) (p-comma-list (p-kw :alpha :luminance :match-source)))
  ("mask-composite" nil '(:add) (p-comma-list (p-kw :add :subtract :intersect :exclude)))
  ("will-change" nil :auto #'p-raw)
  ("contain" nil :none #'p-raw)
  ("perspective" nil :none (p-any (p-kw :none) #'p-length-nn))
  ("perspective-origin" nil nil (lambda (values)
                                  (and values (p-position (subseq values 0 (min 2 (length values)))))))
  ("backface-visibility" nil :visible (p-kw :visible :hidden))
  ("container-type" nil :normal #'p-container-type)
  ("container-name" nil :none #'p-container-name)
  ("isolation" nil :auto (p-kw :auto :isolate))
  ("mix-blend-mode" nil :normal (lambda (values) (value-keyword (single values))))
  ("column-count" nil :auto #'p-columns-count)
  ("column-width" nil :auto #'p-length-auto)
  ("transition-property" nil '("all") #'p-ident-list)
  ("transition-duration" nil '(0d0) #'p-time-list)
  ("transition-delay" nil '(0d0) #'p-time-list)
  ("transition-timing-function" nil '(:ease) #'p-easing-list)
  ("transition-behavior" nil '(:normal) (p-keyword-list :normal :allow-discrete))
  ("animation-name" nil '("none") #'p-ident-list)
  ("animation-duration" nil '(0d0) #'p-time-list)
  ("animation-delay" nil '(0d0) #'p-time-list)
  ("animation-iteration-count" nil '(1) #'p-iteration-count-list)
  ("animation-direction" nil '(:normal)
                         (p-keyword-list :normal :reverse :alternate :alternate-reverse))
  ("animation-fill-mode" nil '(:none) (p-keyword-list :none :forwards :backwards :both))
  ("animation-play-state" nil '(:running) (p-keyword-list :running :paused))
  ("animation-timing-function" nil '(:ease) #'p-easing-list)
  ("animation-composition" nil '(:replace) (p-keyword-list :replace :add :accumulate))
  ("animation-timeline" nil '(:auto) (p-comma-list #'p-animation-timeline))
  ("animation-range-start" nil '(:normal) (p-comma-list #'p-range-boundary))
  ("animation-range-end" nil '(:normal) (p-comma-list #'p-range-boundary))
  ("scroll-timeline-name" nil '(:none) (p-comma-list #'p-timeline-name))
  ("scroll-timeline-axis" nil '(:block) (p-keyword-list :block :inline :x :y))
  ("view-timeline-name" nil '(:none) (p-comma-list #'p-timeline-name))
  ("view-timeline-axis" nil '(:block) (p-keyword-list :block :inline :x :y))
  ("view-timeline-inset" nil '((:auto :auto)) (p-comma-list #'p-view-timeline-inset-item))
  ("timeline-scope" nil :none #'p-timeline-scope)
  ("scroll-behavior" nil :auto (p-kw :auto :smooth))
  ;; (scrollIntoView() and fragments: the target's scroll-margin, the
  ;; scroll container's scroll-padding)
  ("scroll-margin-top" nil 0d0 #'p-length)
  ("scroll-margin-right" nil 0d0 #'p-length)
  ("scroll-margin-bottom" nil 0d0 #'p-length)
  ("scroll-margin-left" nil 0d0 #'p-length)
  ("scroll-padding-top" nil :auto (p-any (p-kw :auto) #'p-lp-nn))
  ("scroll-padding-right" nil :auto (p-any (p-kw :auto) #'p-lp-nn))
  ("scroll-padding-bottom" nil :auto (p-any (p-kw :auto) #'p-lp-nn))
  ("scroll-padding-left" nil :auto (p-any (p-kw :auto) #'p-lp-nn))
  ("caret-color" t :auto #'p-color-auto)
  ("accent-color" t :auto #'p-color-auto)
  ("color-scheme" t :normal #'p-color-scheme)
  ("content-visibility" nil :visible (p-kw :visible :hidden :auto))
  ("contain-intrinsic-width" nil :none #'p-contain-intrinsic)
  ("contain-intrinsic-height" nil :none #'p-contain-intrinsic)
  ("-webkit-line-clamp" nil :none #'p-line-clamp)
  ("-webkit-box-orient" nil :horizontal (p-kw :horizontal :vertical :inline-axis :block-axis))
  ("text-wrap-mode" t :wrap (p-kw :wrap :nowrap))
  ("text-wrap-style" t :auto (p-kw :auto :balance :stable :pretty))
  ("fill" t +black+ (p-any (p-kw :none :context-fill :context-stroke) #'p-color))
  ("stroke" t :none (p-any (p-kw :none :context-fill :context-stroke) #'p-color))
  ("stroke-width" t 1d0 (p-any #'p-lp #'p-number))
  ("fill-opacity" t 1 #'p-opacity)
  ("stroke-opacity" t 1 #'p-opacity)
  ("fill-rule" t :nonzero (p-kw :nonzero :evenodd))
  ("stroke-linecap" t :butt (p-kw :butt :round :square))
  ("stroke-linejoin" t :miter (p-kw :miter :round :bevel :arcs :miter-clip))
  ;; internal: bit 1 / 2 set when margin-top / margin-bottom is a default of
  ;; the user-agent style sheet (for the margin quirks of quirks mode)
  ;; kept for getComputedStyle (not used by the layout or the painting)
  ("backdrop-filter" nil :none #'p-none-or-raw)
  ("scrollbar-color" t :auto #'p-scrollbar-color)
  ("touch-action" nil :auto (p-any (p-kw :auto :none :manipulation)
                                   (p-kw-words :pan-x :pan-left :pan-right :pan-y :pan-up
                                               :pan-down :pinch-zoom)))
  ("rotate" nil :none #'p-none-or-raw)
  ("scale" nil :none #'p-none-or-raw)
  ("offset-path" nil :none #'p-none-or-raw)
  ("paint-order" t :normal (p-any (p-kw :normal) (p-kw-words :fill :stroke :markers)))
  ("overscroll-behavior-x" nil :auto (p-kw :auto :contain :none))
  ("overscroll-behavior-y" nil :auto (p-kw :auto :contain :none))
  ("scroll-snap-type" nil :none (p-any (p-kw :none)
                                       (p-kw-words :x :y :block :inline :both :mandatory
                                                   :proximity)))
  ("scroll-snap-align" nil :none (p-kw-words :none :start :end :center))
  ("shape-outside" nil :none #'p-none-or-raw)
  ("background-blend-mode" nil '(:normal) (p-comma-list (apply #'p-kw *blend-modes*)))
  ("text-emphasis-style" t :none (p-any (p-kw :none)
                                        (p-kw-words :filled :open :dot :circle :double-circle
                                                    :triangle :sesame)
                                        #'p-string))
  ("text-emphasis-color" t :currentcolor #'p-color)
  ("text-emphasis-position" t :over (p-kw-words :over :under :left :right))
  ("font-kerning" t :auto (p-kw :auto :normal :none))
  ("font-variant-ligatures" t :normal (p-any (p-kw :normal :none)
                                             (apply #'p-kw-words *ligature-keywords*)))
  ("font-variant-numeric" t :normal (p-any (p-kw :normal) (apply #'p-kw-words *numeric-keywords*)))
  ("font-optical-sizing" t :auto (p-kw :auto :none))
  ("text-rendering" t :auto (p-kw :auto :optimizespeed :optimizelegibility :geometricprecision))
  ("hyphenate-character" t :auto (p-any (p-kw :auto) #'p-string))
  ("font-palette" t :normal #'p-font-palette)
  ("forced-color-adjust" t :auto (p-kw :auto :none :preserve-parent-color))
  ("print-color-adjust" t :economy (p-kw :economy :exact))
  ("image-rendering" t :auto (p-kw :auto :smooth :high-quality :pixelated :crisp-edges
                                   :-webkit-optimize-contrast))
  ("zoom" nil 1 #'p-zoom)
  ("-clairn-quirky-margins" nil 0 (constantly nil))
  ;; internal: 1 when a style sheet other than the user agent's (or the
  ;; style attribute) sets a border or a background of an element with an
  ;; appearance (Chrome then paints the control's CSS border and background
  ;; instead of its native look)
  ("-clairn-author-decorated" nil 0 (constantly nil))
  ;; internal: the generation of the style engine (its sheets and viewport)
  ;; that the style was computed with (transitions do not start when it changed)
  ("-clairn-generation" nil 0 (constantly nil))
  ;; internal: 1 when the box was inline-level before position: absolute or
  ;; fixed made it a block (its static position is on a line: after the
  ;; text-indent)
  ("-clairn-inline-positioned" nil 0 (constantly nil)))

;;; ---- aliases: logical properties (horizontal-tb, ltr) and prefixes

(loop for (alias target) on
      '("margin-inline-start" "margin-left" "margin-inline-end" "margin-right"
        "margin-block-start" "margin-top" "margin-block-end" "margin-bottom"
        "padding-inline-start" "padding-left" "padding-inline-end" "padding-right"
        "padding-block-start" "padding-top" "padding-block-end" "padding-bottom"
        "inset-inline-start" "left" "inset-inline-end" "right"
        "inset-block-start" "top" "inset-block-end" "bottom"
        "scroll-margin-inline-start" "scroll-margin-left"
        "scroll-margin-inline-end" "scroll-margin-right"
        "scroll-margin-block-start" "scroll-margin-top"
        "scroll-margin-block-end" "scroll-margin-bottom"
        "scroll-padding-inline-start" "scroll-padding-left"
        "scroll-padding-inline-end" "scroll-padding-right"
        "scroll-padding-block-start" "scroll-padding-top"
        "scroll-padding-block-end" "scroll-padding-bottom"
        "inline-size" "width" "block-size" "height"
        "min-inline-size" "min-width" "min-block-size" "min-height"
        "max-inline-size" "max-width" "max-block-size" "max-height"
        "border-inline-start-width" "border-left-width"
        "border-inline-end-width" "border-right-width"
        "border-block-start-width" "border-top-width"
        "border-block-end-width" "border-bottom-width"
        "border-inline-start-style" "border-left-style"
        "border-inline-end-style" "border-right-style"
        "border-block-start-style" "border-top-style"
        "border-block-end-style" "border-bottom-style"
        "border-inline-start-color" "border-left-color"
        "border-inline-end-color" "border-right-color"
        "border-block-start-color" "border-top-color"
        "border-block-end-color" "border-bottom-color"
        "border-start-start-radius" "border-top-left-radius"
        "border-start-end-radius" "border-top-right-radius"
        "border-end-start-radius" "border-bottom-left-radius"
        "border-end-end-radius" "border-bottom-right-radius"
        "border-inline-start" "border-left" "border-inline-end" "border-right"
        "border-block-start" "border-top" "border-block-end" "border-bottom"
        "overflow-inline" "overflow-x" "overflow-block" "overflow-y"
        "word-wrap" "overflow-wrap" "grid-row-gap" "row-gap" "grid-column-gap" "column-gap"
        "grid-gap" "gap"
        "-webkit-box-sizing" "box-sizing" "-moz-box-sizing" "box-sizing"
        "-webkit-border-radius" "border-radius" "-moz-border-radius" "border-radius"
        "-webkit-box-shadow" "box-shadow" "-moz-box-shadow" "box-shadow"
        "-webkit-transform" "transform" "-ms-transform" "transform" "-moz-transform" "transform"
        "-webkit-transition" "transition" "-webkit-animation" "animation"
        "-webkit-appearance" "appearance" "-moz-appearance" "appearance"
        "-webkit-user-select" "user-select" "-moz-user-select" "user-select"
        "-ms-user-select" "user-select"
        "-webkit-flex" "flex" "-ms-flex" "flex" "-webkit-box-flex" "flex-grow"
        "-webkit-flex-direction" "flex-direction" "-ms-flex-direction" "flex-direction"
        "-webkit-flex-wrap" "flex-wrap" "-ms-flex-wrap" "flex-wrap"
        "-webkit-flex-flow" "flex-flow" "-webkit-flex-grow" "flex-grow"
        "-webkit-flex-shrink" "flex-shrink" "-webkit-flex-basis" "flex-basis"
        "-webkit-justify-content" "justify-content" "-webkit-align-items" "align-items"
        "-webkit-align-self" "align-self" "-webkit-align-content" "align-content"
        "-webkit-order" "order" "-ms-flex-order" "order"
        "-webkit-box-align" "align-items" "-webkit-box-pack" "justify-content"
        "-ms-flex-align" "align-items" "-ms-flex-pack" "justify-content"
        "-webkit-background-size" "background-size" "-webkit-background-clip" "background-clip"
        "-webkit-opacity" "opacity" "-moz-opacity" "opacity"
        "-webkit-filter" "filter" "-webkit-clip-path" "clip-path"
        "-webkit-mask-image" "mask-image" "-webkit-mask" "mask"
        "-webkit-mask-size" "mask-size" "-webkit-mask-position" "mask-position"
        "-webkit-mask-repeat" "mask-repeat" "-webkit-mask-origin" "mask-origin"
        "-webkit-mask-clip" "mask-clip" "-webkit-columns" "columns"
        "-webkit-column-count" "column-count" "-moz-column-count" "column-count"
        "-webkit-text-decoration" "text-decoration"
        "-webkit-hyphens" "hyphens" "-ms-hyphens" "hyphens" "-moz-hyphens" "hyphens"
        "-moz-tab-size" "tab-size" "-webkit-text-size-adjust" "text-size-adjust"
        "-webkit-print-color-adjust" "print-color-adjust"
        "page-break-inside" "break-inside")
      by #'cddr
      do (setf (gethash alias *aliases*) target))

;;; The old names of the logical properties (-webkit-padding-start).
(flet ((old-name (old name)
         (setf (gethash old *aliases*) (or (gethash name *aliases*) name))))
  (loop for (old side) on '("start" "inline-start" "end" "inline-end"
                            "before" "block-start" "after" "block-end")
        by #'cddr
        do (dolist (box '("margin" "padding"))
             (old-name (concat "-webkit-" box "-" old) (concat box "-" side)))
           (dolist (part '("" "-width" "-style" "-color"))
             (old-name (concat "-webkit-border-" old part) (concat "border-" side part))))
  (dolist (limit '("" "min-" "max-"))
    (old-name (concat "-webkit-" limit "logical-width") (concat limit "inline-size"))
    (old-name (concat "-webkit-" limit "logical-height") (concat limit "block-size"))))

;;; The logical properties of the inline direction stand for the left or
;;; the right ones by the direction of the element: the cascade puts their
;;; values on the mirror property in rtl (CASCADE-AND-COMPUTE).

(defvar *inline-logical-names* (make-hash-table :test 'equal)
  "Names of the properties whose sides follow the inline direction.")
(defvar *physical-mirror* (make-hash-table :test 'eq)
  "PROP -> the PROP of the other side (margin-left -> margin-right).")

(dolist (name '("margin-inline-start" "margin-inline-end" "margin-inline"
                "padding-inline-start" "padding-inline-end" "padding-inline"
                "inset-inline-start" "inset-inline-end" "inset-inline"
                "scroll-margin-inline-start" "scroll-margin-inline-end" "scroll-margin-inline"
                "scroll-padding-inline-start" "scroll-padding-inline-end" "scroll-padding-inline"
                "border-inline-start-width" "border-inline-end-width" "border-inline-width"
                "border-inline-start-style" "border-inline-end-style" "border-inline-style"
                "border-inline-start-color" "border-inline-end-color" "border-inline-color"
                "border-inline-start" "border-inline-end"
                "border-start-start-radius" "border-start-end-radius"
                "border-end-start-radius" "border-end-end-radius"))
  (setf (gethash name *inline-logical-names*) t))

(loop for (a b) on '("margin-left" "margin-right" "padding-left" "padding-right"
                     "left" "right" "border-left-width" "border-right-width"
                     "scroll-margin-left" "scroll-margin-right"
                     "scroll-padding-left" "scroll-padding-right"
                     "border-left-style" "border-right-style"
                     "border-left-color" "border-right-color"
                     "border-top-left-radius" "border-top-right-radius"
                     "border-bottom-left-radius" "border-bottom-right-radius")
      by #'cddr
      do (setf (gethash (find-prop a) *physical-mirror*) (find-prop b)
               (gethash (find-prop b) *physical-mirror*) (find-prop a)))

(defun inline-logical-name-p (name) (gethash name *inline-logical-names*))

(defun physical-mirror (prop)
  "The property of the other side of PROP (left and right), or PROP."
  (or (gethash prop *physical-mirror*) prop))

;;; ---- shorthands

(defmacro defshorthand (name longhands (values) &body body)
  "BODY returns a list of (longhand-name . specified-value), or NIL."
  `(setf (gethash ,name *shorthands*)
         (cons (lambda (,values) (block fail ,@body)) ',longhands)))

(defun shorthand-longhands (name)
  (cdr (gethash name *shorthands*)))

(defun parse-longhand (name values)
  (let ((prop (find-prop name)))
    (and prop (funcall (prop-parser prop) values))))

(defun expand-sides (names values)
  "1 to 4 values for top, right, bottom, left."
  (let ((n (length values)))
    (and (<= 1 n 4)
         (let* ((top (list (first values)))
                (right (if (>= n 2) (list (second values)) top))
                (bottom (if (>= n 3) (list (third values)) top))
                (left (if (>= n 4) (list (fourth values)) right))
                (result (loop for name in names
                              for v in (list top right bottom left)
                              collect (cons name (parse-longhand name v)))))
           (and (every #'cdr result) result)))))

(defmacro def-sides-shorthand (name &rest longhands)
  `(defshorthand ,name ,longhands (values) (expand-sides ',longhands values)))

(defshorthand "text-box" ("text-box-trim" "text-box-edge") (values)
  ;; normal | <text-box-trim> || <text-box-edge>
  (if (equal (mapcar #'value-keyword values) '(:normal))
      (list (cons "text-box-trim" :none) (cons "text-box-edge" :auto))
      (let* ((trim-value (find-if (lambda (v)
                                    (member (value-keyword v)
                                            '(:none :trim-start :trim-end :trim-both)))
                                  values))
             (rest (remove trim-value values))
             (edge (if rest (p-text-box-edge rest) :auto)))
        (and edge
             (list (cons "text-box-trim" (if trim-value (value-keyword trim-value) :trim-both))
                   (cons "text-box-edge" edge))))))

(def-sides-shorthand "margin" "margin-top" "margin-right" "margin-bottom" "margin-left")
(def-sides-shorthand "padding" "padding-top" "padding-right" "padding-bottom" "padding-left")
(def-sides-shorthand "inset" "top" "right" "bottom" "left")
(def-sides-shorthand "scroll-margin" "scroll-margin-top" "scroll-margin-right"
  "scroll-margin-bottom" "scroll-margin-left")
(def-sides-shorthand "scroll-padding" "scroll-padding-top" "scroll-padding-right"
  "scroll-padding-bottom" "scroll-padding-left")
(def-sides-shorthand "border-width" "border-top-width" "border-right-width"
  "border-bottom-width" "border-left-width")
(def-sides-shorthand "border-style" "border-top-style" "border-right-style"
  "border-bottom-style" "border-left-style")
(def-sides-shorthand "border-color" "border-top-color" "border-right-color"
  "border-bottom-color" "border-left-color")

(defun expand-pair (first second values)
  (and (<= 1 (length values) 2)
       (let ((a (parse-longhand first (list (first values))))
             (b (parse-longhand second (list (or (second values) (first values))))))
         (and a b (list (cons first a) (cons second b))))))

(defmacro def-pair-shorthand (name first second)
  `(defshorthand ,name (,first ,second) (values) (expand-pair ,first ,second values)))

(def-pair-shorthand "margin-inline" "margin-left" "margin-right")
(def-pair-shorthand "margin-block" "margin-top" "margin-bottom")
(def-pair-shorthand "padding-inline" "padding-left" "padding-right")
(def-pair-shorthand "padding-block" "padding-top" "padding-bottom")
(def-pair-shorthand "inset-inline" "left" "right")
(def-pair-shorthand "inset-block" "top" "bottom")
(def-pair-shorthand "scroll-margin-inline" "scroll-margin-left" "scroll-margin-right")
(def-pair-shorthand "scroll-margin-block" "scroll-margin-top" "scroll-margin-bottom")
(def-pair-shorthand "scroll-padding-inline" "scroll-padding-left" "scroll-padding-right")
(def-pair-shorthand "scroll-padding-block" "scroll-padding-top" "scroll-padding-bottom")
(def-pair-shorthand "overflow" "overflow-x" "overflow-y")
(def-pair-shorthand "gap" "row-gap" "column-gap")

(defshorthand "contain-intrinsic-size" ("contain-intrinsic-width" "contain-intrinsic-height")
    (values)
  ;; one or two values, each of which may be "auto <length>"
  (let ((groups '()) (rest values))
    (loop while rest
          do (if (and (eq (value-keyword (first rest)) :auto) (rest rest))
                 (progn (push (list (first rest) (second rest)) groups)
                        (setf rest (cddr rest)))
                 (progn (push (list (first rest)) groups)
                        (setf rest (cdr rest)))))
    (setf groups (nreverse groups))
    (and (<= 1 (length groups) 2)
         (let ((w (p-contain-intrinsic (first groups)))
               (h (p-contain-intrinsic (or (second groups) (first groups)))))
           (and w h (list (cons "contain-intrinsic-width" w)
                          (cons "contain-intrinsic-height" h)))))))
(def-pair-shorthand "border-inline-width" "border-left-width" "border-right-width")
(def-pair-shorthand "border-block-width" "border-top-width" "border-bottom-width")
(def-pair-shorthand "border-inline-style" "border-left-style" "border-right-style")
(def-pair-shorthand "border-block-style" "border-top-style" "border-bottom-style")
(def-pair-shorthand "border-inline-color" "border-left-color" "border-right-color")
(def-pair-shorthand "border-block-color" "border-top-color" "border-bottom-color")
(def-pair-shorthand "place-content" "align-content" "justify-content")
(def-pair-shorthand "place-items" "align-items" "justify-items")
(def-pair-shorthand "place-self" "align-self" "justify-self")

(defun parse-border-triple (values)
  "width || style || color: three values (NIL where absent), or :INVALID."
  (let ((width nil) (style nil) (color nil))
    (dolist (v values (values width style color))
      (let ((one (list v)))
        (cond ((and (null style) (p-line-style one)) (setf style (p-line-style one)))
              ((and (null width) (p-line-width one)) (setf width (p-line-width one)))
              ((and (null color) (p-color one)) (setf color (p-color one)))
              (t (return :invalid)))))))

(defun expand-border (sides values)
  (multiple-value-bind (width style color) (parse-border-triple values)
    (and (not (eq width :invalid))
         (loop for side in sides
               append (list (cons (concat "border-" side "-width") (or width 3d0))
                            (cons (concat "border-" side "-style") (or style :none))
                            (cons (concat "border-" side "-color") (or color :currentcolor)))))))

(defshorthand "border" ("border-top-width" "border-top-style" "border-top-color"
                        "border-right-width" "border-right-style" "border-right-color"
                        "border-bottom-width" "border-bottom-style" "border-bottom-color"
                        "border-left-width" "border-left-style" "border-left-color")
    (values)
  (expand-border '("top" "right" "bottom" "left") values))

(defshorthand "border-top" ("border-top-width" "border-top-style" "border-top-color") (values)
  (expand-border '("top") values))
(defshorthand "border-right" ("border-right-width" "border-right-style" "border-right-color")
    (values)
  (expand-border '("right") values))
(defshorthand "border-bottom" ("border-bottom-width" "border-bottom-style"
                               "border-bottom-color")
    (values)
  (expand-border '("bottom") values))
(defshorthand "border-left" ("border-left-width" "border-left-style" "border-left-color")
    (values)
  (expand-border '("left") values))
(defshorthand "border-inline" ("border-left-width" "border-left-style" "border-left-color"
                               "border-right-width" "border-right-style" "border-right-color")
    (values)
  (expand-border '("left" "right") values))
(defshorthand "border-block" ("border-top-width" "border-top-style" "border-top-color"
                              "border-bottom-width" "border-bottom-style"
                              "border-bottom-color")
    (values)
  (expand-border '("top" "bottom") values))

(defshorthand "outline" ("outline-width" "outline-style" "outline-color") (values)
  (let ((width nil) (style nil) (color nil))
    (dolist (v values)
      (let ((one (list v)))
        (cond ((and (null style) (parse-longhand "outline-style" one))
               (setf style (parse-longhand "outline-style" one)))
              ((and (null width) (p-line-width one)) (setf width (p-line-width one)))
              ((and (null color) (parse-longhand "outline-color" one))
               (setf color (parse-longhand "outline-color" one)))
              (t (return-from fail nil)))))
    (list (cons "outline-width" (or width 3d0))
          (cons "outline-style" (or style :none))
          (cons "outline-color" (or color :currentcolor)))))

(defshorthand "border-radius" ("border-top-left-radius" "border-top-right-radius"
                               "border-bottom-right-radius" "border-bottom-left-radius")
    (values)
  (let* ((slash (position #\/ values))
         (horizontal (if slash (subseq values 0 slash) values))
         (vertical (if slash (nthcdr (1+ slash) values) horizontal)))
    (flet ((four (list)
             (let ((n (length list))
                   (parsed (mapcar (lambda (v) (parse-length-percentage v nil)) list)))
               (and (<= 1 n 4) (notany #'null parsed)
                    (let* ((a (first parsed))
                           (b (if (>= n 2) (second parsed) a))
                           (c (if (>= n 3) (third parsed) a))
                           (d (if (>= n 4) (fourth parsed) b)))
                      (list a b c d))))))
      (let ((h (four horizontal)) (v (four vertical)))
        (and h v
             (loop for name in '("border-top-left-radius" "border-top-right-radius"
                                 "border-bottom-right-radius" "border-bottom-left-radius")
                   for x in h
                   for y in v
                   collect (cons name (cons x y))))))))

(defshorthand "background" ("background-color" "background-image" "background-position"
                            "background-size" "background-repeat" "background-attachment"
                            "background-origin" "background-clip")
    (values)
  (let ((layers (split-on-comma values))
        (color nil)
        (images '()) (positions '()) (sizes '()) (repeats '()) (attachments '())
        (origins '()) (clips '()))
    (loop for (layer . more) on layers
          do (let ((image nil) (position nil) (size nil) (repeat nil) (attachment nil)
                   (origin nil) (clip nil)
                   (rest layer))
               (when (null layer) (return-from fail nil))
               (loop while rest
                     do (let* ((v (first rest)) (one (list v)))
                          (cond
                            ((and (null image) (parse-image v))
                             (setf image (parse-image v)) (pop rest))
                            ((and (null repeat) (p-bg-repeat one))
                             ;; up to two repeat keywords
                             (if (and (cdr rest) (p-bg-repeat (list v (second rest))))
                                 (progn (setf repeat (p-bg-repeat (list v (second rest))))
                                        (setf rest (cddr rest)))
                                 (progn (setf repeat (p-bg-repeat one)) (pop rest))))
                            ((and (null attachment)
                                  (member (value-keyword v) '(:scroll :fixed :local)))
                             (setf attachment (value-keyword v)) (pop rest))
                            ((member (value-keyword v) '(:border-box :padding-box :content-box
                                                         :text))
                             (cond ((null origin)
                                    (setf origin (value-keyword v) clip (value-keyword v)))
                                   (t (setf clip (value-keyword v))))
                             (pop rest))
                            ((and (null position)
                                  (or (parse-length-percentage v)
                                      (member (value-keyword v) '(:left :right :top :bottom
                                                                  :center))))
                             ;; the longest run of position values
                             (let ((run '()))
                               (loop while (and rest
                                                (< (length run) 4)
                                                (or (parse-length-percentage (first rest))
                                                    (member (value-keyword (first rest))
                                                            '(:left :right :top :bottom
                                                              :center))))
                                     do (push (pop rest) run))
                               (setf run (nreverse run))
                               (loop
                                 (setf position (p-position run))
                                 (when (or position (null run)) (return))
                                 (push (lastcar run) rest)
                                 (setf run (butlast run)))
                               (unless position (return-from fail nil)))
                             (when (eql (first rest) #\/)
                               (pop rest)
                               (let ((two (and (cdr rest) (p-bg-size (list (first rest)
                                                                           (second rest))))))
                                 (cond (two (setf size two rest (cddr rest)))
                                       ((and rest (p-bg-size (list (first rest))))
                                        (setf size (p-bg-size (list (pop rest)))))
                                       (t (return-from fail nil))))))
                            ((and (null more) (null color) (parse-color v))
                             (setf color (parse-color v)) (pop rest))
                            (t (return-from fail nil)))))
               (push (or image :none) images)
               (push (or position (cons (make-pct 0) (make-pct 0))) positions)
               (push (or size '(:auto . :auto)) sizes)
               (push (or repeat '(:repeat . :repeat)) repeats)
               (push (or attachment :scroll) attachments)
               (push (or origin :padding-box) origins)
               (push (or clip :border-box) clips)))
    (list (cons "background-color" (or color +transparent+))
          (cons "background-image" (nreverse images))
          (cons "background-position" (nreverse positions))
          (cons "background-size" (nreverse sizes))
          (cons "background-repeat" (nreverse repeats))
          (cons "background-attachment" (nreverse attachments))
          (cons "background-origin" (nreverse origins))
          (cons "background-clip" (nreverse clips)))))

(defparameter *webkit-mask-composites*
  '((:source-over . :add) (:source-out . :subtract) (:source-in . :intersect)
    (:xor . :exclude) (:copy . :copy) (:clear . :clear) (:source-atop . :source-atop)
    (:destination-over . :destination-over) (:destination-in . :destination-in)
    (:destination-out . :destination-out) (:destination-atop . :destination-atop)
    (:plus-lighter . :plus-lighter))
  "The operators of -webkit-mask-composite and the mask-composite values
they are (the ones mask-composite has no name for are kept).")

(defshorthand "-webkit-mask-composite" ("mask-composite") (values)
  (let ((list (loop for layer in (split-on-comma values)
                    collect (let ((op (and (null (cdr layer))
                                           (assoc (value-keyword (first layer))
                                                  *webkit-mask-composites*))))
                              (if op (cdr op) (return-from fail nil))))))
    (and list (list (cons "mask-composite" list)))))

(defshorthand "mask" ("mask-image" "mask-position" "mask-size" "mask-repeat"
                      "mask-origin" "mask-clip" "mask-composite" "mask-mode")
    (values)
  ;; each layer: the grammar of a background layer without a color, and
  ;; the boxes (origin, then clip), no-clip, the operator and the mode
  (let ((images '()) (positions '()) (sizes '()) (repeats '())
        (origins '()) (clips '()) (composites '()) (modes '()))
    (dolist (layer (split-on-comma values))
      (let ((boxes '()) (no-clip nil) (composite nil) (mode nil) (rest '()))
        (dolist (v layer)
          (let ((k (value-keyword v)))
            (cond ((member k *mask-boxes*) (push k boxes))
                  ((eq k :no-clip)
                   (when no-clip (return-from fail nil))
                   (setf no-clip t))
                  ((member k '(:add :subtract :intersect :exclude))
                   (when composite (return-from fail nil))
                   (setf composite k))
                  ((member k '(:alpha :luminance :match-source))
                   (when mode (return-from fail nil))
                   (setf mode k))
                  (t (push v rest)))))
        (setf boxes (nreverse boxes) rest (nreverse rest))
        (when (or (cddr boxes) (and no-clip (cdr boxes)))
          (return-from fail nil))
        (let ((parsed (and rest (funcall (car (gethash "background" *shorthands*)) rest))))
          (when (and rest
                     (or (null parsed)
                         (not (eq (cdr (assoc "background-color" parsed :test #'string=))
                                  +transparent+))
                         (not (equal (cdr (assoc "background-attachment" parsed
                                                 :test #'string=))
                                     '(:scroll)))))
            (return-from fail nil))
          (flet ((value (name default)
                   (if parsed
                       (first (cdr (assoc name parsed :test #'string=)))
                       default)))
            (push (value "background-image" :none) images)
            (push (value "background-position" (cons (make-pct 0) (make-pct 0))) positions)
            (push (value "background-size" '(:auto . :auto)) sizes)
            (push (value "background-repeat" '(:repeat . :repeat)) repeats)))
        (push (or (first boxes) :border-box) origins)
        (push (cond (no-clip :no-clip) ((second boxes)) ((first boxes)) (t :border-box)) clips)
        (push (or composite :add) composites)
        (push (or mode :match-source) modes)))
    (and images
         (list (cons "mask-image" (nreverse images))
               (cons "mask-position" (nreverse positions))
               (cons "mask-size" (nreverse sizes))
               (cons "mask-repeat" (nreverse repeats))
               (cons "mask-origin" (nreverse origins))
               (cons "mask-clip" (nreverse clips))
               (cons "mask-composite" (nreverse composites))
               (cons "mask-mode" (nreverse modes))))))

(defshorthand "font" ("font-style" "font-variant-caps" "font-weight" "font-stretch"
                      "font-size" "line-height" "font-family")
    (values)
  (let ((style nil) (variant nil) (weight nil) (stretch nil) (size nil) (line-height nil)
        (rest values))
    (cond
      ((and (null (cdr values))
            (member (value-keyword (first values))
                    '(:caption :icon :menu :message-box :small-caption :status-bar)))
       (list (cons "font-style" :normal) (cons "font-variant-caps" :normal)
             (cons "font-weight" 400) (cons "font-stretch" :normal)
             (cons "font-size" 13.333333d0) (cons "line-height" :normal)
             (cons "font-family" '(:system-ui))))
      (t
       (loop while rest
             do (let* ((v (first rest)) (one (list v)) (k (value-keyword v)))
                  (cond ((eq k :normal) (pop rest))
                        ((and (null style) (member k '(:italic :oblique)))
                         (setf style k) (pop rest))
                        ((and (null variant) (eq k :small-caps)) (setf variant k) (pop rest))
                        ((and (null weight) (p-font-weight one))
                         (setf weight (p-font-weight one)) (pop rest))
                        ((and (null stretch) k (parse-longhand "font-stretch" one))
                         (setf stretch k) (pop rest))
                        (t (return)))))
       (setf size (and rest (p-font-size (list (pop rest)))))
       (unless size (return-from fail nil))
       (when (eql (first rest) #\/)
         (pop rest)
         (setf line-height (and rest (p-line-height (list (pop rest)))))
         (unless line-height (return-from fail nil)))
       (let ((family (p-font-family rest)))
         (and family
              (list (cons "font-style" (or style :normal))
                    (cons "font-variant-caps" (or variant :normal))
                    (cons "font-weight" (or weight 400))
                    (cons "font-stretch" (or stretch :normal))
                    (cons "font-size" size)
                    (cons "line-height" (or line-height :normal))
                    (cons "font-family" family))))))))

(defshorthand "list-style" ("list-style-type" "list-style-position" "list-style-image")
    (values)
  (let ((type nil) (position nil) (image nil) (none 0))
    (dolist (v values)
      (let ((k (value-keyword v)))
        (cond ((eq k :none) (incf none))
              ((and (null position) (member k '(:inside :outside))) (setf position k))
              ((and (null image) (not k) (parse-image v)) (setf image (parse-image v)))
              ((and (null type) k) (setf type k))
              ((and (null type) (consp v) (eq (car v) :string)) (setf type (cdr v)))
              (t (return-from fail nil)))))
    (when (> none 2) (return-from fail nil))
    (list (cons "list-style-type" (or type (if (plusp none) :none :disc)))
          (cons "list-style-position" (or position :outside))
          (cons "list-style-image" (or image :none)))))

(defshorthand "flex" ("flex-grow" "flex-shrink" "flex-basis") (values)
  (let ((k (value-keyword (single values))))
    (cond ((eq k :none) (list (cons "flex-grow" 0) (cons "flex-shrink" 0)
                              (cons "flex-basis" :auto)))
          ((eq k :auto) (list (cons "flex-grow" 1) (cons "flex-shrink" 1)
                              (cons "flex-basis" :auto)))
          (t
           (let ((grow nil) (shrink nil) (basis nil))
             (dolist (v values)
               (cond ((and (token-number-p v) (null grow)) (setf grow (cdr v)))
                     ((and (token-number-p v) (null shrink) (null basis)) (setf shrink (cdr v)))
                     ((and (token-number-p v) (zerop (cdr v)) (null basis)) (setf basis 0d0))
                     ((and (null basis) (p-flex-basis (list v)))
                      (setf basis (p-flex-basis (list v))))
                     ((and (null grow) (parse-number-value v nil))
                      (setf grow (parse-number-value v nil)))
                     (t (return-from fail nil))))
             (and (or grow basis)
                  (list (cons "flex-grow" (or grow 1))
                        (cons "flex-shrink" (or shrink 1))
                        (cons "flex-basis" (or basis (make-pct 0))))))))))

(defshorthand "container" ("container-name" "container-type") (values)
  ;; <'container-name'> [ / <'container-type'> ]?
  (let* ((slash (position #\/ values))
         (name (p-container-name (if slash (subseq values 0 slash) values)))
         (type (if slash (p-container-type (nthcdr (1+ slash) values)) :normal)))
    (and name type
         (list (cons "container-name" name) (cons "container-type" type)))))

(defshorthand "flex-flow" ("flex-direction" "flex-wrap") (values)
  (let ((direction nil) (wrap nil))
    (dolist (v values)
      (let ((k (value-keyword v)))
        (cond ((member k '(:row :row-reverse :column :column-reverse)) (setf direction k))
              ((member k '(:nowrap :wrap :wrap-reverse)) (setf wrap k))
              (t (return-from fail nil)))))
    (list (cons "flex-direction" (or direction :row))
          (cons "flex-wrap" (or wrap :nowrap)))))

(defshorthand "text-decoration" ("text-decoration-line" "text-decoration-color"
                                 "text-decoration-style" "text-decoration-thickness")
    (values)
  (let ((lines '()) (color nil) (style nil) (thickness nil) (none nil))
    (dolist (v values)
      (let ((k (value-keyword v)))
        (cond ((eq k :none) (setf none t))
              ((member k '(:underline :overline :line-through :blink)) (push k lines))
              ((member k '(:solid :double :dotted :dashed :wavy)) (setf style k))
              ((member k '(:auto :from-font)) (setf thickness k))
              ((parse-color v) (setf color (parse-color v)))
              ((parse-length-percentage v) (setf thickness (parse-length-percentage v)))
              (t (return-from fail nil)))))
    (list (cons "text-decoration-line" (if (or none (null lines))
                                           :none
                                           (remove :blink (nreverse lines))))
          (cons "text-decoration-color" (or color :currentcolor))
          (cons "text-decoration-style" (or style :solid))
          (cons "text-decoration-thickness" (or thickness :auto)))))

(defshorthand "white-space" ("white-space" "text-wrap-mode") (values)
  (let ((v (parse-longhand "white-space" values)))
    (and v (list (cons "white-space" (case v
                                       ((:-webkit-nowrap) :nowrap)
                                       ((:-moz-pre-wrap) :pre-wrap)
                                       (t v)))
                 (cons "text-wrap-mode" (if (member v '(:nowrap :pre :-webkit-nowrap))
                                            :nowrap
                                            :wrap))))))

(defshorthand "white-space-collapse" ("white-space") (values)
  ;; white-space keeps how the spaces collapse and text-wrap-mode whether
  ;; the lines wrap (white-space: pre-wrap wraps only when text-wrap-mode
  ;; does)
  (let ((v (case (value-keyword (single values))
             (:collapse :normal)
             (:preserve :pre-wrap)
             (:preserve-breaks :pre-line)
             (:break-spaces :break-spaces)
             (t nil))))
    (and v (list (cons "white-space" v)))))

(defshorthand "font-variant" ("font-variant-ligatures" "font-variant-caps"
                              "font-variant-numeric")
    (values)
  (let ((keys (mapcar #'value-keyword values)))
    (cond
      ((member nil keys) nil)
      ((equal keys '(:normal))
       (list (cons "font-variant-ligatures" :normal) (cons "font-variant-caps" :normal)
             (cons "font-variant-numeric" :normal)))
      ((equal keys '(:none))
       (list (cons "font-variant-ligatures" :none) (cons "font-variant-caps" :normal)
             (cons "font-variant-numeric" :normal)))
      (t
       (let ((ligatures '()) (caps nil) (numeric '()))
         (dolist (k keys)
           (cond ((member k *ligature-keywords*) (push k ligatures))
                 ((member k *numeric-keywords*) (push k numeric))
                 ((and (null caps) (member k *caps-keywords*)) (setf caps k))
                 ((member k *other-variant-keywords*))
                 (t (return-from fail nil))))
         (flet ((words (list longhand)
                  (if list
                      (funcall (prop-parser (find-prop longhand)) (mapcar (lambda (k)
                                                                            (cons :ident (string-downcase (symbol-name k))))
                                                                          (reverse list)))
                      :normal)))
           (let ((l (words ligatures "font-variant-ligatures"))
                 (n (words numeric "font-variant-numeric")))
             (and l n
                  (list (cons "font-variant-ligatures" l)
                        (cons "font-variant-caps" (or caps :normal))
                        (cons "font-variant-numeric" n))))))))))

(defshorthand "overscroll-behavior" ("overscroll-behavior-x" "overscroll-behavior-y") (values)
  (let ((x (parse-longhand "overscroll-behavior-x" (list (first values))))
        (y (parse-longhand "overscroll-behavior-y" (list (or (second values) (first values))))))
    (and x y (<= (length values) 2)
         (list (cons "overscroll-behavior-x" x) (cons "overscroll-behavior-y" y)))))

(defshorthand "text-emphasis" ("text-emphasis-style" "text-emphasis-color") (values)
  (let ((color nil) (style '()))
    (dolist (v values)
      (let ((c (and (null color) (parse-color v))))
        (if c (setf color c) (push v style))))
    (let ((s (if style (parse-longhand "text-emphasis-style" (nreverse style)) :none)))
      (and s (list (cons "text-emphasis-style" s)
                   (cons "text-emphasis-color" (or color :currentcolor)))))))

(defshorthand "text-wrap" ("text-wrap-mode" "text-wrap-style") (values)
  ;; at most one of the mode (wrap, nowrap) and one of the style (auto,
  ;; balance, stable, pretty), in any order
  (let* ((keys (mapcar #'value-keyword values))
         (modes (remove-if-not (lambda (k) (member k '(:wrap :nowrap))) keys))
         (styles (remove-if-not (lambda (k) (member k '(:auto :balance :stable :pretty))) keys)))
    (and keys
         (= (length keys) (+ (length modes) (length styles)))
         (<= (length modes) 1) (<= (length styles) 1)
         (list (cons "text-wrap-mode" (or (first modes) :wrap))
               (cons "text-wrap-style" (or (first styles) :auto))))))

(defun expand-grid-placement (start end values)
  (let* ((slash (position #\/ values))
         (first (if slash (subseq values 0 slash) values))
         (second (and slash (nthcdr (1+ slash) values)))
         (a (p-grid-line first))
         (b (if second
                (p-grid-line second)
                (if (and (consp a) (eq (car a) :name)) a :auto))))
    (and a b (list (cons start a) (cons end b)))))

(defshorthand "grid-row" ("grid-row-start" "grid-row-end") (values)
  (expand-grid-placement "grid-row-start" "grid-row-end" values))
(defshorthand "grid-column" ("grid-column-start" "grid-column-end") (values)
  (expand-grid-placement "grid-column-start" "grid-column-end" values))

(defshorthand "grid-area" ("grid-row-start" "grid-column-start" "grid-row-end"
                           "grid-column-end")
    (values)
  (let ((parts '()) (current '()))
    (dolist (v values)
      (if (eql v #\/)
          (progn (push (nreverse current) parts) (setf current '()))
          (push v current)))
    (push (nreverse current) parts)
    (setf parts (nreverse parts))
    (let* ((lines (mapcar #'p-grid-line parts))
           (row-start (first lines))
           (named (and (consp row-start) (eq (car row-start) :name))))
      (and (<= 1 (length lines) 4) (notany #'null lines)
           (let* ((column-start (or (second lines) (if named row-start :auto)))
                  (row-end (or (third lines) (if named row-start :auto)))
                  (column-end (or (fourth lines)
                                  (if (and (consp column-start) (eq (car column-start) :name))
                                      column-start
                                      :auto))))
             (list (cons "grid-row-start" row-start)
                   (cons "grid-column-start" column-start)
                   (cons "grid-row-end" row-end)
                   (cons "grid-column-end" column-end)))))))

(defshorthand "grid-template" ("grid-template-rows" "grid-template-columns"
                               "grid-template-areas")
    (values)
  (cond ((eq (value-keyword (single values)) :none)
         (list (cons "grid-template-rows" :none) (cons "grid-template-columns" :none)
               (cons "grid-template-areas" :none)))
        ((find-if (lambda (v) (and (consp v) (eq (car v) :string))) values)
         ;; [ <string> <track-size>? ]+ [ / <column-list> ]?
         (let* ((slash (position #\/ values))
                (row-part (if slash (subseq values 0 slash) values))
                (columns (if slash (p-track-list (nthcdr (1+ slash) values)) :none))
                (areas '()) (rows '()))
           (loop while row-part
                 do (let ((v (pop row-part)))
                      (cond ((and (consp v) (eq (car v) :string))
                             (push (split-ascii-whitespace (cdr v)) areas)
                             (if (and row-part (p-track-size (first row-part)))
                                 (push (p-track-size (pop row-part)) rows)
                                 (push :auto rows)))
                            ((and (consp v) (eq (car v) :block)))
                            (t (return-from fail nil)))))
           (and columns
                (list (cons "grid-template-rows" (nreverse rows))
                      (cons "grid-template-columns" columns)
                      (cons "grid-template-areas" (nreverse areas))))))
        (t
         (let ((slash (position #\/ values)))
           (and slash
                (let ((rows (p-track-list (subseq values 0 slash)))
                      (columns (p-track-list (nthcdr (1+ slash) values))))
                  (and rows columns
                       (list (cons "grid-template-rows" rows)
                             (cons "grid-template-columns" columns)
                             (cons "grid-template-areas" :none)))))))))

(defshorthand "grid" ("grid-template-rows" "grid-template-columns" "grid-template-areas")
    (values)
  (funcall (car (gethash "grid-template" *shorthands*)) values))

(defshorthand "columns" ("column-count" "column-width") (values)
  (let ((count :auto) (width :auto))
    (dolist (v values)
      (cond ((eq (value-keyword v) :auto))
            ((and (token-number-p v) (integerp (cdr v))) (setf count (cdr v)))
            ((parse-length v nil) (setf width (parse-length v nil)))
            (t (return-from fail nil))))
    (list (cons "column-count" count) (cons "column-width" width))))

(defun expand-time-shorthand (prefix values name-property)
  "transition / animation: the comma-separated items, each giving its
longhands (those an item leaves out take their initial value)."
  (let ((transition (string= prefix "transition"))
        (items '()))
    (dolist (part (split-on-comma values))
      (let ((name nil) (times '()) (easing nil) (count nil) (direction nil) (fill nil)
            (state nil) (behavior nil))
        (dolist (v (split-on-ws part))
          (let ((k (value-keyword v)))
            (cond ((token-dimension-p v)
                   (let ((d (dimension-value v)))
                     (unless (member (dim-unit d) *time-units*) (return-from expand-time-shorthand nil))
                     (push (dim-px d) times)))
                  ;; (the duration auto, as cssText writes the shorthand: 0s)
                  ((and (not transition) (eq k :auto) (null times)) (push 0d0 times))
                  ((and (null easing) (parse-easing v)) (setf easing (parse-easing v)))
                  ((and (not transition) (null count)
                        (or (eq k :infinite) (and (token-number-p v) (>= (cdr v) 0))))
                   (setf count (if (eq k :infinite) :infinite (cdr v))))
                  ((and (not transition) (null direction)
                        (member k '(:normal :reverse :alternate :alternate-reverse)))
                   (setf direction k))
                  ((and (not transition) (null fill)
                        (member k '(:none :forwards :backwards :both)))
                   (setf fill k))
                  ((and (not transition) (null state) (member k '(:running :paused)))
                   (setf state k))
                  ((and transition (null behavior) (member k '(:normal :allow-discrete)))
                   (setf behavior k))
                  ((and (null name) (ident-p v)) (setf name (ident-name v)))
                  ((and (null name) (not transition) (consp v) (eq (car v) :string))
                   (setf name (cdr v)))
                  (t (return-from expand-time-shorthand nil)))))
        (setf times (nreverse times))
        (push (list (or name (if transition "all" "none"))
                    (or (first times) 0d0) (or (second times) 0d0)
                    (or easing :ease) (or count 1) (or direction :normal)
                    (or fill :none) (or state :running) (or behavior :normal))
              items)))
    (setf items (nreverse items))
    (flet ((column (n) (mapcar (lambda (item) (nth n item)) items)))
      (append (list (cons name-property (column 0))
                    (cons (concat prefix "-duration") (column 1))
                    (cons (concat prefix "-delay") (column 2))
                    (cons (concat prefix "-timing-function") (column 3)))
              (and transition (list (cons "transition-behavior" (column 8))))
              (and (not transition)
                   (list (cons "animation-iteration-count" (column 4))
                         (cons "animation-direction" (column 5))
                         (cons "animation-fill-mode" (column 6))
                         (cons "animation-play-state" (column 7))
                         ;; (reset by the shorthand, which cannot set them)
                         (cons "animation-timeline" (list :auto))
                         (cons "animation-range-start" (list :normal))
                         (cons "animation-range-end" (list :normal))))))))

(defshorthand "transition" ("transition-property" "transition-duration" "transition-delay"
                            "transition-timing-function" "transition-behavior")
    (values)
  (expand-time-shorthand "transition" values "transition-property"))

(defshorthand "animation" ("animation-name" "animation-duration" "animation-delay"
                           "animation-timing-function" "animation-iteration-count"
                           "animation-direction" "animation-fill-mode" "animation-play-state"
                           "animation-timeline" "animation-range-start" "animation-range-end")
    (values)
  (expand-time-shorthand "animation" values "animation-name"))

(defshorthand "animation-range" ("animation-range-start" "animation-range-end") (values)
  (let ((items (funcall (p-comma-list #'p-animation-range-item) values)))
    (and items
         (list (cons "animation-range-start" (mapcar #'car items))
               (cons "animation-range-end" (mapcar #'cdr items))))))

(defun timeline-shorthand (prefix values view)
  "scroll-timeline: [ <name> <axis>? ]#, view-timeline (VIEW): [ <name>
[ <axis> || <inset> ]? ]#."
  (let ((names '()) (axes '()) (insets '()))
    (dolist (part (split-on-comma values)
                  (append (list (cons (concat prefix "-name") (nreverse names))
                                (cons (concat prefix "-axis") (nreverse axes)))
                          (and view (list (cons "view-timeline-inset" (nreverse insets))))))
      (let ((name (and part (p-timeline-name (list (first part)))))
            (axis (find-if (lambda (v) (member (value-keyword v) '(:block :inline :x :y)))
                           (rest part))))
        (unless name (return nil))
        (let ((rest (remove axis (rest part) :count 1)))
          (when (and rest (not view)) (return nil))
          (let ((inset (if rest (p-view-timeline-inset-item rest) (list :auto :auto))))
            (unless inset (return nil))
            (push name names)
            (push (if axis (value-keyword axis) :block) axes)
            (push inset insets)))))))

(defshorthand "scroll-timeline" ("scroll-timeline-name" "scroll-timeline-axis") (values)
  (timeline-shorthand "scroll-timeline" values nil))

(defshorthand "view-timeline" ("view-timeline-name" "view-timeline-axis" "view-timeline-inset")
    (values)
  (timeline-shorthand "view-timeline" values t))

;;; "all" resets every property except direction and unicode-bidi.
(defun all-longhand-names ()
  (loop for i from 2 below +prop-count+
        for name = (prop-name (svref *props* i))
        unless (member name '("direction" "unicode-bidi") :test #'string=)
          collect name))

;;; ---- declarations to (property . value) entries

(defun css-wide-keyword-p (values)
  (let ((k (value-keyword (single values))))
    (and (member k '(:inherit :initial :unset :revert :revert-layer)) k)))

(defun contains-var-p (values)
  (dolist (v values nil)
    (when (and (consp v)
               (or (and (eq (car v) :fn)
                        (or (member (cadr v) '("var" "env") :test #'string=)
                            (contains-var-p (cddr v))))
                   (and (eq (car v) :block) (contains-var-p (cddr v)))))
      (return t))))

(defun parse-property-value (name values)
  "Expand the declaration NAME: VALUES (component values, whitespace kept)
into a list of (PROP . specified-value).  NIL when it is invalid or the
property is not known.  A value is a keyword, a parsed value or a PENDING."
  (let* ((name (or (gethash name *aliases*) name))
         (shorthand (gethash name *shorthands*))
         (prop (and (not shorthand) (find-prop name))))
    (cond
      ((string= name "all")
       (let ((k (css-wide-keyword-p (split-on-ws values))))
         (and k (mapcar (lambda (n) (cons (find-prop n) k)) (all-longhand-names)))))
      ((and (null shorthand) (null prop)) nil)
      (t
       (let* ((stripped (split-on-ws values))
              (wide (css-wide-keyword-p stripped)))
         (cond
           (wide
            (if shorthand
                (mapcar (lambda (n) (cons (find-prop n) wide)) (cdr shorthand))
                (list (cons prop wide))))
           ((contains-var-p values)
            (if shorthand
                (mapcar (lambda (n) (cons (find-prop n) (make-pending values name n)))
                        (cdr shorthand))
                (list (cons prop (make-pending values nil name)))))
           (shorthand
            (let ((expansion (funcall (car shorthand) stripped)))
              (and expansion
                   (let ((given (mapcar (lambda (pair) (cons (find-prop (car pair)) (cdr pair)))
                                        expansion)))
                     ;; longhands the expansion did not mention are reset
                     (dolist (n (cdr shorthand))
                       (unless (assoc (find-prop n) given)
                         (push (cons (find-prop n) :initial) given)))
                     given))))
           (t
            (let ((value (funcall (prop-parser prop) stripped)))
              (and value (list (cons prop value)))))))))))

(defun expand-declaration (decl)
  "The (PROP . value) entries of DECL (cached); NIL for custom properties
and invalid declarations."
  (let ((parsed (decl-parsed decl)))
    (if (eq parsed :unparsed)
        (setf (decl-parsed decl)
              (if (string-prefix-p "--" (decl-name decl))
                  nil
                  (parse-property-value (decl-name decl) (decl-value decl))))
        parsed)))

;;; Keyframes of animations keep the properties given by logical names
;;; (margin-inline-start): they go to a side by the writing-mode and the
;;; direction of the target when the animation applies (and when it is
;;; decided which animations replace others), not when they are parsed.

(defun old-logical-property-name-p (name)
  "True when NAME is an old name of a logical property: -webkit-margin-start,
-webkit-border-before-width, -webkit-min-logical-width ..."
  (and (string-prefix-p "-webkit-" name)
       (gethash name *aliases*)
       (or (search "-start" name) (search "-end" name) (search "-before" name)
           (search "-after" name) (search "logical-" name))
       t))

(defun logical-property-name-p (name)
  "True when the property NAME (a longhand or a shorthand) has logical sides
or axes."
  (declare (string name))
  (flet ((contains-p (word)
           (declare (simple-string word))
           ;; (SEARCH on strings is generic: this is asked for every
           ;; declaration that is applied)
           (let ((n (length name)) (m (length word)) (c (schar word 0)))
             (loop for i from 0 to (- n m)
                     thereis (and (char= (char name i) c)
                                  (string= name word :start1 i :end1 (+ i m)))))))
    (or (contains-p "inline") (contains-p "block")
        (string-prefix-p "border-start-" name) (string-prefix-p "border-end-" name)
        (old-logical-property-name-p name))))

(defvar *logical-longhands* (make-hash-table :test 'eq)
  "PROP (the side or axis in horizontal-tb and ltr) -> the logical longhand
that stands for it there (margin-left -> \"margin-inline-start\").")

(maphash (lambda (alias target)
           (when (and (logical-property-name-p alias) (not (old-logical-property-name-p alias))
                      (find-prop target))
             (setf (gethash (find-prop target) *logical-longhands*) alias)))
         *aliases*)

(defun logical-longhand-name (prop)
  "The logical longhand that PROP (as a logical name was expanded to it in
horizontal-tb and ltr) stands for, or NIL."
  (gethash prop *logical-longhands*))

(defun logical-sides (writing-mode direction)
  "The physical sides (\"top\" ...) of block-start, block-end, inline-start
and inline-end, as four values."
  (let ((rtl (eq direction :rtl)))
    (multiple-value-bind (bs be is ie)
        (case writing-mode
          ((:vertical-rl :sideways-rl :tb :tb-rl) (values "right" "left" "top" "bottom"))
          (:vertical-lr (values "left" "right" "top" "bottom"))
          (:sideways-lr (values "left" "right" "bottom" "top"))
          (t (values "top" "bottom" "left" "right")))
      (if rtl (values bs be ie is) (values bs be is ie)))))

(defvar *logical-targets* (make-hash-table :test 'eq)
  "PROP -> a vector of the props it stands for, by LOGICAL-TARGET-INDEX.")

(defun logical-target-index (writing-mode rtl)
  (+ (if rtl 1 0)
     (* 2 (case writing-mode
            ((:vertical-rl :tb :tb-rl) 1)
            (:vertical-lr 2)
            (:sideways-rl 3)
            (:sideways-lr 4)
            (t 0)))))

(defun logical-target (prop writing-mode rtl)
  "The property that a logical property, which was expanded to PROP (its
side or axis in horizontal-tb and ltr), stands for in an element of
WRITING-MODE and direction (RTL: rtl)."
  (let ((i (logical-target-index writing-mode rtl)))
    (if (zerop i)
        prop
        (let ((targets (or (gethash prop *logical-targets*)
                           (setf (gethash prop *logical-targets*)
                                 (let ((v (make-array 10 :initial-element nil))
                                       (name (logical-longhand-name prop)))
                                   (loop for (wm r) in '((:horizontal-tb nil) (:horizontal-tb t)
                                                         (:vertical-rl nil) (:vertical-rl t)
                                                         (:vertical-lr nil) (:vertical-lr t)
                                                         (:sideways-rl nil) (:sideways-rl t)
                                                         (:sideways-lr nil) (:sideways-lr t))
                                         for k from 0
                                         do (setf (svref v k)
                                                  (or (and name
                                                           (logical-physical-prop
                                                            name wm (if r :rtl :ltr)))
                                                      (if r (physical-mirror prop) prop))))
                                   v)))))
          (svref targets i)))))

(defun replace-first (string part new)
  (let ((at (search part string)))
    (if at
        (concatenate 'string (subseq string 0 at) new (subseq string (+ at (length part))))
        string)))

(defun logical-physical-prop (name writing-mode direction)
  "The physical property that the logical longhand NAME stands for in an
element of WRITING-MODE and DIRECTION, or NIL."
  (multiple-value-bind (bs be is ie) (logical-sides writing-mode direction)
    (let* ((vertical (or (string= bs "left") (string= bs "right")))
           (physical
             (flet ((corner (block inline)
                      ;; border-start-end-radius: the top or bottom side, then left or right
                      (let ((b (if (string= block "start") bs be))
                            (i (if (string= inline "start") is ie)))
                        (if vertical
                            (format nil "border-~A-~A-radius" i b)
                            (format nil "border-~A-~A-radius" b i)))))
               (cond ((string= name "border-start-start-radius") (corner "start" "start"))
                     ((string= name "border-start-end-radius") (corner "start" "end"))
                     ((string= name "border-end-start-radius") (corner "end" "start"))
                     ((string= name "border-end-end-radius") (corner "end" "end"))
                     ((string= name "overflow-inline") (if vertical "overflow-y" "overflow-x"))
                     ((string= name "overflow-block") (if vertical "overflow-x" "overflow-y"))
                     ((search "inline-size" name)
                      (replace-first name "inline-size" (if vertical "height" "width")))
                     ((search "block-size" name)
                      (replace-first name "block-size" (if vertical "width" "height")))
                     ((string-prefix-p "inset-" name)
                      (cond ((string= name "inset-inline-start") is)
                            ((string= name "inset-inline-end") ie)
                            ((string= name "inset-block-start") bs)
                            ((string= name "inset-block-end") be)))
                     (t (replace-first
                         (replace-first
                          (replace-first (replace-first name "inline-start" is) "inline-end" ie)
                          "block-start" bs)
                         "block-end" be))))))
      (and physical (find-prop physical)))))
