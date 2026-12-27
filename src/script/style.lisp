;;;; CSSStyleDeclaration (element.style, getComputedStyle, the style of a
;;;; rule) and the CSSOM: style sheets and their rules.

(defpackage :clairn/script/style
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*dom-version* #:*window* #:host #:host-element-metric
                #:host-element-rect #:host-flush-layout #:host-image-for-url #:host-image-url
                #:host-load-image #:host-scroll-position #:host-style-engine #:host-viewport-size
                #:wdata #:window #:window-closed #:window-document #:window-host #:window-js
                #:window-parser #:window-ready-state #:window-version)
  (:import-from :clairn/script/binding #:%this #:arg #:call-helper #:call-reporting #:definterface
                #:dict-bool #:dom-throw #:iface #:instance-for #:int #:js-list #:js-object #:lstr
                #:new-promise #:resolved-promise #:unwrap #:wclass #:wrap)
  (:import-from :clairn/script/events #:fire-event #:has-listener-p)
  (:import-from :clairn/script/node #:adopted-sheets-changed #:document-base
                #:document-style-sheets #:iframe-connected #:image-connected #:in-main-document-p
                #:invalidate #:lazy-loading-p #:main-document-p #:node-owner #:release-lazy-frame
                #:sheet-owner-connected #:sheet-owner-disconnected #:style-element-changed
                #:update-image-data)
  (:import-from :clairn/script/element #:flush-layout #:queue-task #:schedule-lazy-image-check
                #:viewport-size)
  (:import-from :clairn/script/html #:element-style-declaration #:image-complete-p #:image-decode
                #:owner-sheet-object)
  (:import-from :clairn/dom #:children #:connected-p #:do-descendants #:document
                #:document-fragment-host #:document-fragment-p #:document-p #:element #:element-box
                #:element-local-name #:element-namespace #:element-p #:element-style
                #:find-elements #:get-attribute #:has-attribute #:node #:node-parent #:node-plist
                #:set-attribute #:text #:text-content)
  (:import-from :clairn/js #:construct #:host-object-data #:js-array-to-list #:js-object-p
                #:js-string #:lisp-string #:make-host-object #:property)
  (:import-from :clairn/css)
  (:import-from :clairn/css/cascade)
  (:import-from :clairn/css/properties)
  (:import-from :clairn/css/syntax)
  (:import-from :clairn/css/values)
  (:import-from :clairn/platform)
  (:import-from :clairn/url)
  (:export #:computed-longhand #:computed-style-object #:computed-style-vector
           #:current-style-engine #:defer-lazy-image #:document-adopted-stylesheets
           #:element-stylesheet #:entries-to-text #:image-state #:make-style-decl
           #:own-style-engine #:parse-entries #:reselect-images #:sheet-owner-p
           #:style-set-property)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; window.lisp, loader.lisp (which import them from here).
  (:export #:finish-document-load #:frame-connected #:preload-module))
(in-package :clairn/script/style)

;;; ---- property names

(defvar *css-names* (make-hash-table :test 'equal))

(defun css-property-name (key)
  "The CSS property that the JavaScript property KEY names: marginTop ->
margin-top, cssFloat -> float, webkitTransform -> -webkit-transform."
  (or (gethash key *css-names*)
      (setf (gethash (copy-seq key) *css-names*)
            (cond ((string= key "cssFloat") "float")
                  ((string-prefix-p "--" key) key)
                  ((notany #'ascii-upper-p key) key)
                  (t
                   (with-output-to-string (out)
                     (when (or (string-prefix-p "webkit" key) (string-prefix-p "moz" key)
                               (string-prefix-p "ms" key))
                       (write-char #\- out))
                     (loop for c across key
                           do (cond ((ascii-upper-p c)
                                     (write-char #\- out)
                                     (write-char (ascii-downcase-char c) out))
                                    (t (write-char c out))))))))))

(defparameter *extra-css-properties*
  '("transition" "animation" "transform" "will-change" "user-select" "appearance"
    "backdrop-filter" "filter" "clip-path" "scroll-behavior" "touch-action" "contain"
    "content-visibility" "contain-intrinsic-size" "contain-intrinsic-width"
    "contain-intrinsic-height" "aspect-ratio" "inset" "gap" "pointer-events" "resize"
    "-webkit-transform" "-webkit-transition" "-webkit-animation" "-webkit-appearance"
    "-webkit-user-select" "-webkit-line-clamp" "-webkit-box-orient"
    "-webkit-overflow-scrolling" "-webkit-tap-highlight-color" "-webkit-font-smoothing"
    "transition-property" "transition-duration" "transition-timing-function"
    "transition-delay" "animation-name" "animation-duration" "animation-timing-function"
    "animation-delay" "animation-iteration-count" "animation-direction"
    "animation-fill-mode" "animation-play-state" "transition-behavior" "animation-composition"
    "transform-origin" "perspective"
    "backface-visibility" "object-fit" "object-position" "zoom"
    "overscroll-behavior" "caret-color" "accent-color" "color-scheme"
    "border-image" "border-image-source" "border-image-slice" "border-image-width"
    "border-image-outset" "border-image-repeat" "background-position-x" "background-position-y"))

(defparameter *unsupported-computed-values*
  '(("border-image" . "none") ("border-image-source" . "none") ("border-image-slice" . "100%")
    ("border-image-width" . "1") ("border-image-outset" . "0") ("border-image-repeat" . "stretch"))
  "The computed values of properties that Clairn does not draw (their initial values).")

(defun css-property-known-p (name)
  (or (clairn/css:property-known-p name)
      (member name *extra-css-properties* :test #'string=)))

;;; ---- declarations as text

(defstruct style-decl
  kind                       ; :inline (owner: element), :rule (owner: style rule), :computed
  owner
  pseudo)

(defparameter *zero-length-properties*
  '("top" "right" "bottom" "left" "inset" "inset-block" "inset-inline"
    "inset-block-start" "inset-block-end" "inset-inline-start" "inset-inline-end"
    "margin" "margin-top" "margin-right" "margin-bottom" "margin-left"
    "margin-block" "margin-inline" "margin-block-start" "margin-block-end"
    "margin-inline-start" "margin-inline-end"
    "padding" "padding-top" "padding-right" "padding-bottom" "padding-left"
    "padding-block" "padding-inline" "padding-block-start" "padding-block-end"
    "padding-inline-start" "padding-inline-end"
    "width" "height" "min-width" "min-height" "max-width" "max-height"
    "inline-size" "block-size" "min-inline-size" "min-block-size"
    "max-inline-size" "max-block-size" "flex" "flex-basis"
    "gap" "row-gap" "column-gap" "grid-gap" "grid-row-gap" "grid-column-gap"
    "border-width" "border-top-width" "border-right-width" "border-bottom-width"
    "border-left-width" "border-radius" "border-top-left-radius"
    "border-top-right-radius" "border-bottom-right-radius" "border-bottom-left-radius"
    "border-spacing" "outline-width" "outline-offset" "text-indent" "letter-spacing"
    "word-spacing" "column-width" "column-rule-width" "text-underline-offset"
    "text-decoration-thickness" "scroll-margin" "scroll-padding" "translate"
    "perspective" "box-shadow" "text-shadow")
  "Properties where a 0 is a length, which a declaration then writes as 0px.")

(defparameter *custom-ident-properties*
  '("font-family" "font" "animation" "animation-name" "grid-area" "grid-row"
    "grid-column" "grid-row-start" "grid-row-end" "grid-column-start"
    "grid-column-end" "grid-template" "grid-template-areas" "grid-template-rows"
    "grid-template-columns" "grid" "counter-reset" "counter-increment" "counter-set"
    "list-style" "list-style-type" "container" "container-name" "view-transition-name"
    "view-transition-class" "anchor-name" "position-anchor" "anchor-scope"
    "scroll-timeline" "scroll-timeline-name" "view-timeline" "view-timeline-name"
    "animation-timeline" "timeline-scope" "page" "font-palette" "content" "position-try"
    "position-try-fallbacks")
  "Properties whose identifiers may be names that keep their case.")

(defparameter *names-keeping-functions*
  '("counter" "counters" "attr" "local" "format" "env" "var" "url" "symbols")
  "Functions whose identifiers keep their case.")

(defun six-digit-number (n)
  "N rounded to 6 significant digits, as Chrome keeps the numbers of a
declaration (1234.5678 -> 1234.57)."
  (if (or (integerp n) (= n (ffloor n)) (< (abs n) 1d-6) (> (abs n) 1d15))
      n
      (let* ((e (floor (log (abs n) 10d0)))
             (scale (expt 10d0 (- 5 e))))
        (/ (fround (* n scale)) scale))))

(defun specified-calc (fn)
  "calc() of absolute lengths and numbers as one length in px (calc(1px +
2px) -> calc(3px)), as Chrome simplifies it; else NIL."
  (let ((tree (clairn/css/values::parse-calc-function fn)))
    (and tree
         (clairn/css/values::calc-tree-has tree #'clairn/css/values::dim-p)
         (not (clairn/css/values::calc-tree-has
               tree (lambda (x)
                      (not (or (realp x)
                               (and (clairn/css/values::dim-p x)
                                    (member (clairn/css/values::dim-unit x)
                                            '(:px :cm :mm :q :in :pt :pc))))))))
         (labels ((simple (x)
                    (or (atom x)
                        (and (member (car x) '(:+ :- :* :/))
                             (every #'simple (rest x))))))
           (simple tree))
         (let ((v (clairn/css/values::eval-calc-tree tree nil)))
           (and v
                (list :fn "calc" (list* :dimension (six-digit-number v) "px")))))))

(defun hash-color-values (hash)
  "The component values of rgb() for the hex color HASH (a :hash token),
or NIL."
  (let ((color (handler-case (clairn/css/values::parse-color hash) (error () nil))))
    (and (clairn/css/values::color-p color)
         (clairn/css/syntax::component-values-from-string
          (clairn/css/values::color-string color)))))

(defun normalize-specified-values (name values)
  "The component VALUES of the declaration NAME as Chrome writes them in
cssText: function and unit names in lowercase (the transform functions
as translateY), keywords in lowercase, 0 as 0px where it is a length,
calc() of absolute lengths summed, hex colors as rgb(), numbers with 6
significant digits and a space after commas.  A value with var() is kept."
  (if (labels ((has-var (vs)
                 (some (lambda (v)
                         (and (consp v) (member (car v) '(:fn :block))
                              (or (and (eq (car v) :fn)
                                       (member (ascii-downcase (cadr v)) '("var" "env" "attr")
                                               :test #'string=))
                                  (has-var (cddr v)))))
                       vs)))
        (has-var values))
      values
      (let ((zero-px (member name *zero-length-properties* :test #'string=))
            (keep-idents (member name *custom-ident-properties* :test #'string=))
            (transform (member name '("transform" "-webkit-transform") :test #'string=)))
        (labels ((comma-spaced (vs)
                   ;; no space before a comma and one after it
                   (let ((out '()))
                     (loop for (v . rest) on vs
                           do (cond ((and (eq v :ws) (eql (first rest) #\,)))
                                    ((and (eq v :ws) (eq (first out) :ws)))
                                    (t (push v out)
                                       (when (and (eql v #\,) rest)
                                         (push :ws out)))))
                     (nreverse out)))
                 (one (v top keep)
                   (cond
                     ((atom v) v)
                     ((eq (car v) :ident)
                      (if keep v (cons :ident (ascii-downcase (cdr v)))))
                     ((eq (car v) :number)
                      (if (and top zero-px (zerop (cdr v)))
                          (list* :dimension 0 "px")
                          (cons :number (six-digit-number (cdr v)))))
                     ((eq (car v) :percentage) (cons :percentage (six-digit-number (cdr v))))
                     ((eq (car v) :dimension)
                      (list* :dimension (six-digit-number (cadr v)) (ascii-downcase (cddr v))))
                     ((member (car v) '(:hash :id))
                      (or (and (not keep) (first (hash-color-values v))) v))
                     ((eq (car v) :fn)
                      (let ((low (ascii-downcase (cadr v))))
                        (or (and (string= low "calc") (specified-calc v))
                            (let ((name (or (and transform
                                                 (find low (mapcar #'cdr clairn/css/properties::*transform-function-names*)
                                                       :key #'ascii-downcase :test #'string=))
                                            low))
                                  (keep (or keep (member low *names-keeping-functions*
                                                         :test #'string=)))
                                  ;; (a 0 in the length functions of transform)
                                  (zero (and transform
                                             (member low '("translate" "translatex" "translatey"
                                                           "translatez" "translate3d" "perspective")
                                                     :test #'string=))))
                              (list* :fn name
                                     (comma-spaced
                                      (mapcar (lambda (x)
                                                (if (and zero (consp x) (eq (car x) :number)
                                                         (zerop (cdr x)))
                                                    (list* :dimension 0 "px")
                                                    (one x nil keep)))
                                              (cddr v))))))))
                     ((eq (car v) :block)
                      (list* :block (cadr v)
                             (comma-spaced (mapcar (lambda (x) (one x nil keep)) (cddr v)))))
                     (t v))))
          (comma-spaced (mapcar (lambda (v) (one v t keep-idents)) values))))))

;;; ---- the declarations as Chrome keeps them (cssText)
;;;
;;; Chrome keeps one declaration of each longhand (the last; an earlier
;;; !important one wins over a later normal one).  A shorthand is split into
;;; its longhands (the parts it does not give are implicit initial values),
;;; and cssText writes a shorthand again where the first of its longhands
;;; is when they are all there and it can write them (*SHORTHAND-MODELS*),
;;; in its own order, without the implicit parts.  A shorthand with var()
;;; gives its longhands a pending value: it is written again when they all
;;; still have it, and each of them is empty otherwise.  The values of the
;;; other shorthands are written in the shortest form (box-shadow with the
;;; color first).
;;;
;;; An entry is (name value important), or (name value important implicit
;;; pending) for a longhand that came from a shorthand: IMPLICIT is true
;;; when the shorthand did not give it (VALUE is its initial value, and it
;;; is written as initial by itself), PENDING is the text of the shorthand
;;; when it has var() (VALUE is then "").

(defparameter *pair-shorthands*
  '("margin-inline" "margin-block" "padding-inline" "padding-block" "inset-inline"
    "inset-block" "scroll-margin-inline" "scroll-margin-block" "scroll-padding-inline"
    "scroll-padding-block" "border-inline-width" "border-block-width"
    "border-inline-style" "border-block-style" "border-inline-color" "border-block-color")
  "Shorthands of two values that are written as one when both are the same.")

(defparameter *css-wide-keywords* '("inherit" "initial" "unset" "revert" "revert-layer"))

(defun split-words (string)
  "The space-separated parts of STRING (spaces inside parentheses do not separate)."
  (let ((words '()) (depth 0) (start nil))
    (loop for i from 0 below (length string)
          for c = (char string i)
          do (cond ((and (zerop depth) (member c '(#\Space #\Tab #\Newline)))
                    (when start
                      (push (subseq string start i) words)
                      (setf start nil)))
                   (t
                    (unless start (setf start i))
                    (case c
                      (#\( (incf depth))
                      (#\) (when (plusp depth) (decf depth)))))))
    (when start (push (subseq string start) words))
    (nreverse words)))

(defun join-words (words)
  (join-strings (remove nil words) " "))

(defun word-member (word list)
  (member word list :test #'string=))

(defun time-word-p (word)
  (let ((token (single-token word)))
    (and (clairn/css/syntax::token-dimension-p token)
         (word-member (ascii-downcase (cddr token)) '("s" "ms")))))

(defun zero-time-p (word)
  (and (time-word-p word) (zerop (cadr (single-token word)))))

(defun timing-word-p (word)
  (or (word-member word '("ease" "linear" "ease-in" "ease-out" "ease-in-out" "step-start"
                          "step-end"))
      (some (lambda (f) (string-prefix-p f word)) '("cubic-bezier(" "steps(" "linear("))))

(defun number-word-p (word)
  (clairn/css/syntax::token-number-p (single-token word)))

(defun length-word-p (word)
  (let ((token (single-token word)))
    (or (clairn/css/syntax::token-number-p token)
        (clairn/css/syntax::token-dimension-p token)
        (string-prefix-p "calc(" word))))

(defun length-or-percentage-word-p (word)
  (or (length-word-p word)
      (let ((token (single-token word)))
        (and (consp token) (eq (car token) :percentage)))
      (some (lambda (f) (string-prefix-p f word)) '("min(" "max(" "clamp("))))

(defun ident-word-p (word)
  (let ((token (single-token word)))
    (and (consp token) (eq (car token) :ident))))

(defun color-word-p (word)
  (or (some (lambda (f) (string-prefix-p f word))
            '("rgb(" "rgba(" "hsl(" "hsla(" "hwb(" "lab(" "lch(" "oklab(" "oklch(" "color("
              "color-mix(" "light-dark(" "#"))
      (let ((token (single-token word)))
        (and (consp token) (eq (car token) :ident)
             (handler-case (clairn/css/values::parse-color token) (error () nil))
             t))))

(defun image-word-p (word)
  (some (lambda (f) (string-prefix-p f word))
        '("url(" "linear-gradient(" "radial-gradient(" "conic-gradient("
          "repeating-linear-gradient(" "repeating-radial-gradient("
          "repeating-conic-gradient(" "image-set(" "-webkit-image-set(" "image(" "cross-fade("
          "-webkit-linear-gradient(" "-webkit-radial-gradient(" "-webkit-gradient(")))

(defun zero-px (word)
  "WORD, with a 0 written as 0px."
  (if (equal (single-token word) '(:number . 0)) "0px" word))

(defun map-list-items (fn value)
  "VALUE with FN applied to the words of each of its comma-separated items."
  (join-strings (mapcar (lambda (item) (funcall fn (split-words item)))
                        (split-list-value value))
                ", "))

(defparameter *transition-parts*
  '(("transition-property" "all") ("transition-duration" "0s") ("transition-delay" "0s")
    ("transition-timing-function" "ease") ("transition-behavior" "normal"))
  "The longhands of transition and their initial values.")

(defun classify-transition (words)
  "The values of an item of transition, in the order of *TRANSITION-PARTS*
(NIL for those it does not give)."
  (let (property duration timing delay behavior)
    (dolist (w words)
      (cond ((time-word-p w) (if duration (setf delay w) (setf duration w)))
            ((and (not timing) (timing-word-p w)) (setf timing w))
            ((word-member w '("normal" "allow-discrete")) (setf behavior w))
            (t (setf property w))))
    (list property duration delay timing behavior)))

(defun transition-item-text (property duration delay timing behavior)
  ;; (as Chrome: without the parts that have their initial values)
  (let* ((delay (and delay (not (zero-time-p delay)) delay))
         (text (join-words (list (and property (string/= property "all") property)
                                 (and duration (or delay (not (zero-time-p duration)))
                                      duration)
                                 (and timing (string/= timing "ease") timing)
                                 delay
                                 (and behavior (string/= behavior "normal") behavior)))))
    ;; (an item with only initial values is `all')
    (if (and (string= text "") property) "all" text)))

(defparameter *animation-parts*
  '(("animation-name" "none") ("animation-duration" "auto") ("animation-delay" "0s")
    ("animation-timing-function" "ease") ("animation-iteration-count" "1")
    ("animation-direction" "normal") ("animation-fill-mode" "none")
    ("animation-play-state" "running") ("animation-timeline" "auto"))
  "The longhands of animation and their initial values.")

(defun classify-animation (words)
  "The values of an item of animation, in the order of *ANIMATION-PARTS*
(NIL for those it does not give)."
  (let (duration timing delay count direction fill play name)
    (dolist (w words)
      (cond ((time-word-p w) (if duration (setf delay w) (setf duration w)))
            ((and (not timing) (timing-word-p w)) (setf timing w))
            ((and (not count) (or (number-word-p w) (string= w "infinite"))) (setf count w))
            ((and (not direction)
                  (word-member w '("normal" "reverse" "alternate" "alternate-reverse")))
             (setf direction w))
            ((and (not fill) (word-member w '("none" "forwards" "backwards" "both")))
             (setf fill w))
            ((and (not play) (word-member w '("running" "paused"))) (setf play w))
            (t (setf name w))))
    (list name duration delay timing count direction fill play nil)))

(defun animation-item-text (name duration delay timing count direction fill play)
  ;; (as Chrome: every part, the name last)
  (join-words (list duration timing delay count direction fill play name)))

(defun canonical-box-shadow (words)
  (let ((color (find-if #'color-word-p words))
        (inset (find "inset" words :test #'string=)))
    (join-words (append (list color)
                        (remove-if (lambda (w) (or (eq w color) (eq w inset))) words)
                        (list inset)))))

(defun background-position-text (words)
  "The position WORDS of a background layer as Chrome writes them: two
values at least (center for the one not given), 0 as 0px."
  (let ((words (mapcar #'zero-px words)))
    (if (= (length words) 1)
        (let ((w (first words)))
          (if (word-member w '("top" "bottom"))
              (concat "center " w)
              (concat w " center")))
        (join-words words))))

(defun background-size-text (words)
  (let ((words (mapcar #'zero-px words)))
    (if (and (= (length words) 1) (not (word-member (first words) '("auto" "cover" "contain"))))
        (concat (first words) " auto")
        (join-words words))))

(defun canonical-value (name value)
  "VALUE of the declaration NAME (not one of *SHORTHAND-MODELS*) as Chrome
writes it in cssText."
  (if (or (var-value-p value) (word-member value *css-wide-keywords*))
      value
      (let ((words (split-words value)))
        (cond
          ((null words) value)
          ((string= name "box-shadow")
           (if (string= value "none") value (map-list-items #'canonical-box-shadow value)))
          ((string= name "background-position")
           (map-list-items #'background-position-text value))
          ((string= name "flex-flow")
           (let ((rest (remove-if (lambda (w) (word-member w '("row" "nowrap"))) words)))
             (if rest (join-words rest) "row")))
          ((word-member name *pair-shorthands*)
           (if (and (= (length words) 2) (string= (first words) (second words)))
               (first words)
               value))
          (t value)))))

;;; The shorthands that cssText splits and writes again.  SPLIT gives the
;;; parts of a value, a (text . implicit) for each longhand, or NIL when it
;;; cannot; JOIN gives the value of the parts, or NIL when the shorthand
;;; cannot be written.

;;; VAR-LONGHANDS are the longhands Chrome gives a value with var() (when
;;; they are not LONGHANDS); VALUE-ORDER is the order of the longhands of a
;;; value that is split (when it is not that of LONGHANDS).

(defstruct (shorthand-model (:constructor make-shorthand-model
                                (name longhands split join &optional var-longhands value-order)))
  name longhands split join var-longhands value-order)

(defun model-var-longhands (model)
  (or (shorthand-model-var-longhands model) (shorthand-model-longhands model)))

(defun explicit-parts (texts)
  (mapcar (lambda (text) (cons text nil)) texts))

(defun given (part)
  "The text of PART, or NIL when it is implicit."
  (and (not (cdr part)) (car part)))

(defun join-given (parts)
  (join-words (mapcar #'given parts)))

(defun sides-split (count)
  (lambda (value)
    (let ((parts (split-words value)))
      (and (notany (lambda (c) (find c value)) "/!,")
           (explicit-parts
            (if (= count 4)
                (and (<= 1 (length parts) 4)
                     (list (first parts)
                           (or (second parts) (first parts))
                           (or (third parts) (first parts))
                           (or (fourth parts) (second parts) (first parts))))
                (and (<= 1 (length parts) 2)
                     (list (first parts) (or (second parts) (first parts))))))))))

(defun sides-join (parts)
  (let ((values (mapcar #'car parts)))
    (and (notany (lambda (v) (find-if (lambda (c) (member c '(#\Space #\/))) v)) values)
         (cond ((= (length values) 4) (compress-sides values))
               ((string= (first values) (second values)) (first values))
               (t (join-words values))))))

(defun sides-model (name &rest longhands)
  (make-shorthand-model name longhands (sides-split (length longhands)) #'sides-join))

(defparameter *line-styles*
  '("none" "hidden" "dotted" "dashed" "solid" "double" "groove" "ridge" "inset" "outset"))

(defun line-parts (value styles)
  "The (width style color) parts of VALUE of border-top or outline, or NIL."
  (let (width style color)
    (dolist (w (split-words value))
      (cond ((and (not style) (word-member w styles)) (setf style w))
            ((and (not width) (or (word-member w '("thin" "medium" "thick")) (length-word-p w)))
             (setf width (zero-px w)))
            ((and (not color) (color-word-p w)) (setf color w))
            (t (return-from line-parts nil))))
    (list (if width (cons width nil) (cons "medium" t))
          (if style (cons style nil) (cons "none" t))
          (if color (cons color nil) (cons "currentcolor" t)))))

(defparameter *border-initials* '("medium" "none" "currentcolor"))

(defun border-line-text (values)
  "The value of border-top or border with the (width style color) VALUES:
as Chrome, without the initial values, and NIL when all are initial."
  (let ((words (mapcar (lambda (v initial) (and (string/= v initial) v))
                       values *border-initials*)))
    (and (some #'identity words) (join-words words))))

(defun border-side-model (side)
  (make-shorthand-model
   (concat "border-" side)
   (mapcar (lambda (p) (concat "border-" side "-" p)) '("width" "style" "color"))
   (lambda (value) (explicit-parts (mapcar #'car (line-parts value *line-styles*))))
   (lambda (parts) (border-line-text (mapcar #'car parts)))))

(defparameter *border-image-longhands*
  '("border-image-source" "border-image-slice" "border-image-width" "border-image-outset"
    "border-image-repeat"))

(defparameter *border-image-initials* '("none" "100%" "1" "0" "stretch"))

(defun slash-words (value)
  "The words of VALUE with each / (not inside parentheses) a word by itself."
  (mapcan (lambda (w)
            (if (or (not (find #\/ w)) (find #\( w))
                (list w)
                (let ((parts '()) (start 0))
                  (loop for i = (position #\/ w :start start)
                        do (when (< start (or i (length w)))
                             (push (subseq w start (or i (length w))) parts))
                           (unless i (return))
                           (push "/" parts)
                           (setf start (1+ i)))
                  (nreverse parts))))
          (split-words value)))

(defun four-sides-text (text)
  "TEXT of one to four values of the sides written as short as it can be."
  (let ((words (split-words text)))
    (if (<= 1 (length words) 4)
        (compress-sides (list (first words)
                              (or (second words) (first words))
                              (or (third words) (first words))
                              (or (fourth words) (second words) (first words))))
        text)))

(defun border-image-texts (values)
  "The (source slice width outset repeat) VALUES as Chrome writes them."
  (destructuring-bind (source slice width outset repeat) values
    (if (some (lambda (v) (or (var-value-p v) (word-member v *css-wide-keywords*))) values)
        values
        (let* ((slice-words (split-words slice))
               (fill (word-member "fill" slice-words))
               (numbers (remove "fill" slice-words :test #'string=))
               (repeats (split-words repeat)))
          (list source
                (concat (four-sides-text (join-words numbers)) (if fill " fill" ""))
                (four-sides-text width)
                (four-sides-text outset)
                (if (and (= (length repeats) 2) (string= (first repeats) (second repeats)))
                    (first repeats)
                    repeat))))))

(defun split-border-image (value)
  "The parts of VALUE of border-image, or NIL."
  (let ((words (slash-words value)) source slice fill width outset repeat)
    (labels ((percentage-word-p (w)
               (let ((token (single-token w))) (and (consp token) (eq (car token) :percentage))))
             (slice-word-p (w) (or (number-word-p w) (percentage-word-p w)))
             (repeat-word-p (w) (word-member w '("stretch" "repeat" "round" "space")))
             (width-word-p (w) (or (string= w "auto") (length-or-percentage-word-p w)))
             (take (test max)
               (loop for n from 0 below max
                     while (and words (funcall test (first words)))
                     collect (pop words)))
             (fail () (return-from split-border-image nil)))
      (loop while words
            do (let ((w (first words)))
                 (cond ((and (not source) (or (string= w "none") (image-word-p w)))
                        (setf source (pop words)))
                       ((and (not repeat) (repeat-word-p w))
                        (setf repeat (join-words (take #'repeat-word-p 2))))
                       ((and (not slice) (or (string= w "fill") (slice-word-p w)))
                        (when (string= w "fill") (setf fill (pop words)))
                        (setf slice (take #'slice-word-p 4))
                        (when (and (not fill) words (string= (first words) "fill"))
                          (setf fill (pop words)))
                        (unless slice (fail))
                        (when (equal (first words) "/")
                          (pop words)
                          (setf width (take #'width-word-p 4))
                          (when (equal (first words) "/")
                            (pop words)
                            (setf outset (take #'length-word-p 4))
                            (unless outset (fail)))
                          (unless (or width outset) (fail))))
                       (t (fail))))))
    (flet ((part (words initial)
             (if words (cons (join-words words) nil) (cons initial t))))
      (list (if source (cons source nil) (cons "none" t))
            (if slice
                (cons (join-words (append slice (and fill (list "fill")))) nil)
                (cons "100%" t))
            (part width "1")
            (part outset "0")
            (if repeat (cons repeat nil) (cons "stretch" t))))))

(defun initial-texts-p (texts initials)
  "True when each of TEXTS is its initial value in INITIALS (or initial)."
  (every (lambda (text initial) (or (string= text initial) (string= text "initial")))
         texts initials))

(defun border-image-model ()
  (make-shorthand-model
   "border-image" *border-image-longhands*
   #'split-border-image
   (lambda (parts)
     (let ((texts (border-image-texts (mapcar #'car parts))))
       ;; (as Chrome: the source alone when the rest are initial, else all of them)
       (if (equal (rest texts) (rest *border-image-initials*))
           (first texts)
           (destructuring-bind (source slice width outset repeat) texts
             (concat source " " slice " / " width " / " outset " " repeat)))))))

(defun border-model ()
  (make-shorthand-model
   "border"
   ;; (Chrome's order)
   (append (loop for side in '("top" "right" "bottom" "left")
                 append (mapcar (lambda (p) (concat "border-" side "-" p))
                                '("color" "style" "width")))
           *border-image-longhands*)
   (lambda (value)
     (let ((side (line-parts value *line-styles*)))
       ;; (as Chrome, border-image is not implicit)
       (and side (append (loop repeat 4 append (explicit-parts (reverse (mapcar #'car side))))
                         (explicit-parts *border-image-initials*)))))
   (lambda (parts)
     (let ((sides (loop for i from 0 below 12 by 3
                        collect (reverse (mapcar #'car (subseq parts i (+ i 3)))))))
       ;; (the four sides the same, and border-image initial)
       (and (every (lambda (s) (equal s (first sides))) (rest sides))
            (initial-texts-p (border-image-texts (mapcar #'car (nthcdr 12 parts)))
                             *border-image-initials*)
            (border-line-text (first sides)))))
   nil
   ;; (a value is split as border-width, border-style, border-color, border-image)
   (append (loop for p in '("width" "style" "color")
                 append (mapcar (lambda (side) (concat "border-" side "-" p))
                                '("top" "right" "bottom" "left")))
           *border-image-longhands*)))

(defun outline-model ()
  (make-shorthand-model
   "outline" '("outline-width" "outline-style" "outline-color")
   (lambda (value) (line-parts value (cons "auto" *line-styles*)))
   (lambda (parts) (join-given (reverse parts)))))

(defun column-rule-model ()
  (make-shorthand-model
   "column-rule" '("column-rule-width" "column-rule-style" "column-rule-color")
   (lambda (value) (explicit-parts (mapcar #'car (line-parts value *line-styles*))))
   ;; (as Chrome: medium when all are initial)
   (lambda (parts) (or (border-line-text (mapcar #'car parts)) "medium"))))

(defun list-style-model ()
  (make-shorthand-model
   "list-style" '("list-style-position" "list-style-image" "list-style-type")
   (lambda (value)
     (let (position image type (nones 0))
       (dolist (w (split-words value))
         (cond ((string= w "none") (incf nones))
               ((and (not position) (word-member w '("inside" "outside"))) (setf position w))
               ((and (not image) (image-word-p w)) (setf image w))
               ((and (not type) (or (ident-word-p w) (string-prefix-p "symbols(" w)
                                    (string-prefix-p "\"" w) (string-prefix-p "'" w)))
                (setf type w))
               (t (return-from nil nil))))
       ;; a none is the image or the type that is not given (the type first)
       (when (and (plusp nones) (not type) (or image (= nones 1)))
         (setf type "none")
         (decf nones))
       (when (and (plusp nones) (not image))
         (setf image "none")
         (decf nones))
       (when (and (plusp nones) (not type))
         (setf type "none")
         (decf nones))
       (and (zerop nones)
            (list (if position (cons position nil) (cons "outside" t))
                  (if image (cons image nil) (cons "none" t))
                  (if type (cons type nil) (cons "disc" t))))))
   #'join-given))

(defun text-decoration-model ()
  (make-shorthand-model
   "text-decoration"
   '("text-decoration-line" "text-decoration-thickness" "text-decoration-style"
     "text-decoration-color")
   (lambda (value)
     (let (line thickness style color)
       (dolist (w (split-words value))
         (cond ((word-member w '("none" "underline" "overline" "line-through" "blink"
                                 "spelling-error" "grammar-error"))
                (setf line (if line (concat line " " w) w)))
               ((and (not style) (word-member w '("solid" "double" "dotted" "dashed" "wavy")))
                (setf style w))
               ((and (not thickness) (or (word-member w '("auto" "from-font"))
                                         (length-or-percentage-word-p w)))
                (setf thickness (zero-px w)))
               ((and (not color) (color-word-p w)) (setf color w))
               (t (return-from nil nil))))
       (list (if line (cons line nil) (cons "none" t))
             (if thickness (cons thickness nil) (cons "auto" t))
             (if style (cons style nil) (cons "solid" t))
             (if color (cons color nil) (cons "currentcolor" t)))))
   #'join-given))

(defun flex-model ()
  (make-shorthand-model
   "flex" '("flex-grow" "flex-shrink" "flex-basis")
   (lambda (value)
     (let ((words (split-words value)))
       (cond ((equal words '("none")) (explicit-parts '("0" "0" "auto")))
             ((equal words '("auto")) (explicit-parts '("1" "1" "auto")))
             ((<= 1 (length words) 3)
              (let ((numbers (remove-if-not #'number-word-p words))
                    (basis (remove-if #'number-word-p words)))
                (and (<= (length numbers) 2) (<= (length basis) 1)
                     (explicit-parts (list (or (first numbers) "1") (or (second numbers) "1")
                                           (if basis (zero-px (first basis)) "0%")))))))))
   (lambda (parts) (join-words (mapcar #'car parts)))))

(defun columns-model ()
  (make-shorthand-model
   "columns" '("column-width" "column-count")
   (lambda (value)
     (let (width count)
       (dolist (w (split-words value))
         (cond ((and (not count) (number-word-p w)) (setf count w))
               ((and (not width) (or (string= w "auto") (length-word-p w)))
                (setf width (zero-px w)))
               ((and (not count) (string= w "auto")) (setf count w))
               (t (return-from nil nil))))
       (list (if width (cons width nil) (cons "auto" t))
             (if count (cons count nil) (cons "auto" t)))))
   #'join-given))

(defun place-model (name align justify)
  (make-shorthand-model
   name (list align justify)
   (lambda (value)
     (let ((words (split-words value)))
       (and (<= 1 (length words) 2)
            (notany (lambda (w)
                      (word-member w '("baseline" "first" "last" "safe" "unsafe" "legacy")))
                    words)
            (explicit-parts (list (first words) (or (second words) (first words)))))))
   (lambda (parts)
     (if (string= (car (first parts)) (car (second parts)))
         (car (first parts))
         (join-words (mapcar #'car parts))))))

(defun grid-line-ident-p (text)
  (and (ident-word-p text) (not (word-member text '("auto" "span")))))

(defun grid-omittable-p (start end)
  "True when the grid line END can be left out after START."
  (if (grid-line-ident-p start) (string= end start) (string= end "auto")))

(defun grid-slash-parts (value count)
  (let ((parts (mapcar #'strip-ascii-whitespace (split-string value #\/))))
    (and (<= 1 (length parts) count)
         (every (lambda (p) (plusp (length p))) parts)
         parts)))

(defun grid-default-line (start)
  "The grid line that is not given after START."
  (if (grid-line-ident-p start) start "auto"))

(defun grid-line-model (name start end)
  (make-shorthand-model
   name (list start end)
   (lambda (value)
     (let ((parts (grid-slash-parts value 2)))
       (and parts
            (list (cons (first parts) nil)
                  (if (second parts)
                      (cons (second parts) nil)
                      (cons (grid-default-line (first parts)) nil))))))
   (lambda (parts)
     (destructuring-bind (s e) (mapcar #'car parts)
       (if (grid-omittable-p s e) s (concat s " / " e))))))

(defun grid-area-model ()
  (make-shorthand-model
   "grid-area" '("grid-row-start" "grid-column-start" "grid-row-end" "grid-column-end")
   (lambda (value)
     (let ((parts (grid-slash-parts value 4)))
       (and parts
            (let* ((row-start (first parts))
                   (column-start (or (second parts) (grid-default-line row-start)))
                   (row-end (or (third parts) (grid-default-line row-start)))
                   (column-end (or (fourth parts) (grid-default-line column-start))))
              ;; (as Chrome, the lines not given are not implicit)
              (explicit-parts (list row-start column-start row-end column-end))))))
   (lambda (parts)
     (destructuring-bind (rs cs re ce) (mapcar #'car parts)
       (let* ((omit-ce (grid-omittable-p cs ce))
              (omit-re (and omit-ce (grid-omittable-p rs re)))
              (omit-cs (and omit-re (grid-omittable-p rs cs))))
         (join-strings (append (list rs)
                               (unless omit-cs (list cs))
                               (unless omit-re (list re))
                               (unless omit-ce (list ce)))
                       " / "))))))

(defparameter *font-longhands*
  '("font-style" "font-variant-ligatures" "font-variant-caps" "font-variant-numeric"
    "font-variant-east-asian" "font-variant-alternates" "font-variant-position"
    "font-variant-emoji" "font-weight" "font-stretch" "font-size" "line-height" "font-family"
    "font-optical-sizing" "font-size-adjust" "font-kerning" "font-feature-settings"
    "font-variation-settings" "font-language-override")
  "The longhands of font in Chrome's order.")

(defparameter *font-other-initials*
  '("auto" "none" "auto" "normal" "normal" "normal")
  "The initial values of the longhands of font after font-family (that the
value of font cannot give).")

(defparameter *font-stretches*
  '("ultra-condensed" "extra-condensed" "condensed" "semi-condensed" "semi-expanded"
    "expanded" "extra-expanded" "ultra-expanded"))

(defun font-size-word-p (word)
  (or (word-member word '("xx-small" "x-small" "small" "medium" "large" "x-large" "xx-large"
                          "xxx-large" "larger" "smaller"))
      (length-or-percentage-word-p word)))

(defun split-font (value)
  "The parts of VALUE of font, or NIL (a system font)."
  (let ((words (split-words value)) style variant weight stretch size line-height)
    ;; the keywords before the size, the size and the line height
    (loop
      (let* ((w (pop words))
             (slash (and w (position #\/ w)))
             (head (if slash (subseq w 0 slash) w)))
        (cond ((null w) (return-from split-font nil))
              ((font-size-word-p head)
               (setf size (zero-px head))
               (cond ((and slash (< (1+ slash) (length w)))
                      (setf line-height (subseq w (1+ slash))))
                     ((or slash (equal (first words) "/"))
                      (unless slash (pop words))
                      (setf line-height (pop words)))
                     ((and (first words) (string-prefix-p "/" (first words)))
                      (setf line-height (subseq (pop words) 1))))
               (return))
              ((string= w "normal"))
              ((and (not style) (word-member w '("italic" "oblique"))) (setf style w))
              ((and (not variant) (string= w "small-caps")) (setf variant w))
              ((and (not weight) (or (word-member w '("bold" "bolder" "lighter"))
                                     (number-word-p w)))
               (setf weight w))
              ((and (not stretch) (word-member w *font-stretches*)) (setf stretch w))
              (t (return-from split-font nil)))))
    ;; (as Chrome, all the longhands of font, with their initial values
    ;; when they are not given: not implicit)
    (and words (or (null line-height) (plusp (length line-height)))
         (explicit-parts
          (append (list (or style "normal"))
                  (list "normal" (or variant "normal") "normal" "normal" "normal" "normal" "normal")
                  (list (or weight "normal") (or stretch "normal") size
                        (if line-height (zero-px line-height) "normal")
                        (join-words words))
                  *font-other-initials*)))))

(defun font-model ()
  (make-shorthand-model
   "font" *font-longhands*
   #'split-font
   (lambda (parts)
     (destructuring-bind (style ligatures variant numeric east-asian alternates position emoji
                          weight stretch size line-height family &rest others)
         (mapcar #'car parts)
       ;; (as Chrome: only when the longhands that it cannot give are
       ;; initial, and without the normal values)
       (and (every (lambda (v) (string= v "normal"))
                   (list ligatures numeric east-asian alternates position emoji))
            (equal others *font-other-initials*)
            (word-member variant '("normal" "small-caps"))
            (or (string= stretch "normal") (word-member stretch *font-stretches*))
            (join-words (append (mapcar (lambda (v) (and (string/= v "normal") v))
                                        (list style variant weight stretch))
                                (list size)
                                (and (string/= line-height "normal") (list "/" line-height))
                                (list family))))))))

(defparameter *background-position-words* '("left" "right" "top" "bottom" "center"))

(defun split-background (value)
  "The parts of VALUE of background (one layer), or NIL."
  (let ((words (split-words value)) image position size repeat attachment boxes color)
    (flet ((position-word-p (w)
             (or (word-member w *background-position-words*) (length-or-percentage-word-p w)))
           (size-word-p (w)
             (or (word-member w '("auto" "cover" "contain")) (length-or-percentage-word-p w))))
      (loop while words
            do (let ((w (pop words)))
                 (cond ((and (not image) (or (string= w "none") (image-word-p w)))
                        (setf image w))
                       ((and (not repeat) (word-member w '("repeat-x" "repeat-y")))
                        (setf repeat (list w)))
                       ((and (word-member w '("repeat" "no-repeat" "space" "round"))
                             (< (length repeat) 2)
                             (not (word-member (first repeat) '("repeat-x" "repeat-y"))))
                        (setf repeat (append repeat (list w))))
                       ((and (not attachment) (word-member w '("scroll" "fixed" "local")))
                        (setf attachment w))
                       ((and (< (length boxes) 2)
                             (word-member w '("border-box" "padding-box" "content-box" "text")))
                        (setf boxes (append boxes (list w))))
                       ((and (not color) (color-word-p w)) (setf color w))
                       ((and (not position) (position-word-p w))
                        ;; the position, and the size after a /
                        (setf position (list w))
                        (loop while (and words (position-word-p (first words)))
                              do (push (pop words) position))
                        (setf position (nreverse position))
                        (when (equal (first words) "/")
                          (pop words)
                          (loop while (and words (size-word-p (first words)))
                                do (push (pop words) size))
                          (unless size (return-from split-background nil))
                          (setf size (nreverse size))))
                       (t (return-from split-background nil))))))
    (flet ((part (text initial) (if text (cons text nil) (cons initial t))))
      (list (part image "none")
            (part (and position (background-position-text position)) "0% 0%")
            (part (and size (background-size-text size)) "auto")
            (part (and repeat (join-words repeat)) "repeat")
            (part attachment "scroll")
            (part (first boxes) "padding-box")
            (part (or (second boxes) (first boxes)) "border-box")
            (part color "transparent")))))

(defun position-x-y (text)
  "The (x y) of the position TEXT of a background layer, or NIL."
  (let ((words (split-words (background-position-text (split-words text)))))
    (flet ((y-first-p (a b)
             (or (word-member a '("top" "bottom")) (word-member b '("left" "right")))))
      (case (length words)
        (2 (destructuring-bind (a b) words
             (if (y-first-p a b) (list b a) (list a b))))
        (4 (destructuring-bind (a b c d) words
             (if (y-first-p a c)
                 (list (concat c " " d) (concat a " " b))
                 (list (concat a " " b) (concat c " " d)))))))))

(defun background-position-model ()
  (make-shorthand-model
   "background-position" '("background-position-x" "background-position-y")
   (lambda (value)
     (let ((layers (mapcar #'position-x-y (split-list-value value))))
       (and layers (every #'identity layers)
            (explicit-parts (list (join-strings (mapcar #'first layers) ", ")
                                  (join-strings (mapcar #'second layers) ", "))))))
   (lambda (parts)
     (let ((xs (split-list-value (car (first parts))))
           (ys (split-list-value (car (second parts)))))
       (cond ((every #'cdr parts) "initial")  ; (as Chrome, when both are implicit)
             ((= (length xs) (length ys))
              (join-strings (mapcar (lambda (x y) (concat x " " y)) xs ys) ", ")))))))

(defun background-model ()
  (make-shorthand-model
   "background"
   '("background-image" "background-position-x" "background-position-y" "background-size"
     "background-repeat" "background-attachment" "background-origin" "background-clip"
     "background-color")
   (lambda (value)
     (let ((parts (and (not (rest (split-list-value value))) (split-background value))))
       (and parts
            (destructuring-bind (image position &rest more) parts
              (let ((x-y (if (cdr position) '("0%" "0%") (position-x-y (car position)))))
                (and x-y
                     (list* image
                            (cons (first x-y) (cdr position))
                            (cons (second x-y) (cdr position))
                            more)))))))
   (lambda (parts)
     (destructuring-bind (image x y size repeat attachment origin clip color) parts
       (and (notany (lambda (p) (rest (split-list-value (car p)))) parts)
            (let ((words (list (if (and (cdr image) (cdr x) (cdr y) (given size))
                                   ""   ; (as Chrome: an empty image before the size)
                                   (given image))
                               ;; (as Chrome: both with the size, else those given)
                               (if (given size) (car x) (given x))
                               (if (given size) (car y) (given y))
                               (and (given size) (concat "/ " (car size)))
                               (given repeat) (given attachment) (given origin) (given clip)
                               (given color))))
              (if (every #'null words) "none" (join-words words))))))))

(defun list-model (name parts classify item-text)
  "The model of a shorthand of comma-separated items (transition, animation):
the longhands are lists, and an item is written with the values that are
there (ITEM-TEXT)."
  (make-shorthand-model
   name (mapcar #'first parts)
   (lambda (value)
     (let ((items (mapcar (lambda (item) (funcall classify (split-words item)))
                          (split-list-value value))))
       (and items
            (loop for (nil initial) in parts
                  for i from 0
                  collect (cons (join-strings (mapcar (lambda (item) (or (nth i item) initial))
                                                      items)
                                              ", ")
                                nil)))))
   (lambda (parts)
     (let* ((lists (mapcar (lambda (p) (split-list-value (car p))) parts))
            (count (reduce #'max lists :key #'length))
            (items (loop for i below count
                         collect (apply item-text (mapcar (lambda (l) (nth i l)) lists)))))
       (and (every #'identity items) (join-strings items ", "))))))

(defun transition-model ()
  (list-model "transition" *transition-parts* #'classify-transition #'transition-item-text))

(defun animation-model ()
  (list-model "animation" *animation-parts* #'classify-animation
              (lambda (name duration delay timing count direction fill play timeline)
                (and (or (null timeline) (string= timeline "auto"))
                     (animation-item-text name duration delay timing count direction fill
                                          play)))))

(defparameter *shorthand-models*
  (list (border-model)
        (sides-model "border-width" "border-top-width" "border-right-width" "border-bottom-width"
                     "border-left-width")
        (sides-model "border-style" "border-top-style" "border-right-style" "border-bottom-style"
                     "border-left-style")
        (sides-model "border-color" "border-top-color" "border-right-color" "border-bottom-color"
                     "border-left-color")
        (border-side-model "top") (border-side-model "right") (border-side-model "bottom")
        (border-side-model "left") (border-image-model)
        (sides-model "margin" "margin-top" "margin-right" "margin-bottom" "margin-left")
        (sides-model "padding" "padding-top" "padding-right" "padding-bottom" "padding-left")
        (sides-model "inset" "top" "right" "bottom" "left")
        (sides-model "scroll-margin" "scroll-margin-top" "scroll-margin-right"
                     "scroll-margin-bottom" "scroll-margin-left")
        (sides-model "scroll-padding" "scroll-padding-top" "scroll-padding-right"
                     "scroll-padding-bottom" "scroll-padding-left")
        (sides-model "border-radius" "border-top-left-radius" "border-top-right-radius"
                     "border-bottom-right-radius" "border-bottom-left-radius")
        (sides-model "gap" "row-gap" "column-gap")
        (sides-model "overflow" "overflow-x" "overflow-y")
        (background-model) (background-position-model) (outline-model) (list-style-model)
        (text-decoration-model) (flex-model) (columns-model) (column-rule-model)
        (place-model "place-items" "align-items" "justify-items")
        (place-model "place-content" "align-content" "justify-content")
        (place-model "place-self" "align-self" "justify-self")
        (grid-area-model)
        (grid-line-model "grid-row" "grid-row-start" "grid-row-end")
        (grid-line-model "grid-column" "grid-column-start" "grid-column-end")
        (font-model) (transition-model) (animation-model))
  "The shorthands that cssText splits into their longhands and writes again,
in the order Chrome tries them for a longhand.")

(defun shorthand-model (name)
  (find name *shorthand-models* :key #'shorthand-model-name :test #'string=))

(defun model-size (model)
  (max (length (shorthand-model-longhands model))
       (length (model-var-longhands model))))

(defparameter *shorthand-models-by-size*
  (stable-sort (copy-list *shorthand-models*) #'> :key #'model-size)
  "*SHORTHAND-MODELS* in the order Chrome tries them for a longhand: those
of more longhands first.")

(defun longhand-models (name)
  "The models of the shorthands that have the longhand NAME."
  (remove-if-not (lambda (m) (or (word-member name (shorthand-model-longhands m))
                                 (word-member name (shorthand-model-var-longhands m))))
                 *shorthand-models-by-size*))

(defparameter *more-longhands*
  '()
  "Longhands that a declaration sets besides those of CLAIRN/CSS and of
*SHORTHAND-MODELS* (those Chrome gives a value with var()).")

(defun covered-longhands (name)
  "The longhands the declaration NAME sets."
  (let ((model (shorthand-model name)))
    (union (union (clairn/css:shorthand-longhands name)
                  (and model (append (shorthand-model-longhands model)
                                     (shorthand-model-var-longhands model)))
                  :test #'string=)
           (rest (assoc name *more-longhands* :test #'string=))
           :test #'string=)))

(defun model-parts (model value)
  "The parts of VALUE of the shorthand MODEL (a CSS-wide keyword sets all of them)."
  (if (word-member value *css-wide-keywords*)
      (mapcar (lambda (l) (declare (ignore l)) (cons value nil)) (shorthand-model-longhands model))
      (funcall (shorthand-model-split model) value)))

(defparameter *initial-mixing-shorthands*
  '(("outline" . t) ("background" . t) ("border" . nil) ("border-top" . nil)
    ("border-right" . nil) ("border-bottom" . nil) ("border-left" . nil))
  "The shorthands that Chrome writes when some of their longhands are
initial and others have values: as if those were not given (T), or with
initial in the value (NIL).")

(defun model-text (model parts)
  "The value of the shorthand MODEL with PARTS, or NIL when it cannot be written."
  (let ((wide (find-if (lambda (p) (word-member (car p) *css-wide-keywords*)) parts))
        (mixing (assoc (shorthand-model-name model) *initial-mixing-shorthands*
                       :test #'string=)))
    (flet ((initial-p (p) (string= (car p) "initial")))
      (cond ((null wide) (funcall (shorthand-model-join model) parts))
            ((every (lambda (p) (string= (car p) (car wide))) parts) (car wide))
            ((and mixing
                  (every (lambda (p)
                           (or (initial-p p) (not (word-member (car p) *css-wide-keywords*))))
                         parts))
             (funcall (shorthand-model-join model)
                      (if (cdr mixing)
                          (mapcar (lambda (p) (if (initial-p p) (cons "initial" t) p)) parts)
                          parts)))))))

(defun var-value-p (value)
  (or (search "var(" value) (search "env(" value) (search "attr(" value)))

(defun split-entry (e)
  "The entries of the longhands of the entry E of a shorthand, or (E)."
  (destructuring-bind (name value important &rest more) e
    (let ((model (and (null more) (shorthand-model name))))
      (cond ((null model) (list e))
            ((var-value-p value)
             (let ((pending (cons name value)))
               (mapcar (lambda (l) (list l "" important nil pending))
                       (model-var-longhands model))))
            (t
             (let ((parts (model-parts model value))
                   (order (and (not (word-member value *css-wide-keywords*))
                               (shorthand-model-value-order model))))
               (if parts
                   (let ((entries (mapcar (lambda (l p) (list l (car p) important (cdr p) nil))
                                          (shorthand-model-longhands model) parts)))
                     (if order
                         (mapcar (lambda (l) (find l entries :key #'first :test #'string=))
                                 order)
                         entries))
                   (list e))))))))

(defun canonical-entries (entries)
  "ENTRIES (name value important) as Chrome keeps the declarations (see above)."
  (let ((items '()))                    ; (the newest first)
    (flet ((add (e)
             (let* ((name (first e))
                    (important (third e))
                    (covers (cons name (covered-longhands name))))
               ;; (an earlier !important declaration wins over a later normal one)
               (unless (and (not important)
                            (some (lambda (old)
                                    (and (third old)
                                         (or (string= (first old) name)
                                             (word-member name (covered-longhands (first old))))))
                                  items))
                 (setf items (remove-if (lambda (old)
                                          (and (word-member (first old) covers)
                                               (or important (not (third old)))))
                                        items))
                 (push e items)))))
      (dolist (e entries)
        (let ((name (first e)))
          (if (or (cdddr e) (string-prefix-p "--" name))
              (add e)
              (dolist (part (split-entry e))
                (add (if (eq part e)
                         (list name (canonical-value name (second e)) (third e))
                         part))))))
      (join-entries (reverse items)))))

(defun entry-text (e)
  "The value of the entry E written by itself: initial when it is implicit."
  (if (fourth e) "initial" (second e)))

(defun joinable-entry-p (e)
  (let ((value (second e)))
    (and (plusp (length value)) (not (var-value-p value)))))

(defun model-found (model items pending)
  "The entries in ITEMS of the longhands of MODEL (those of a value with
var() when PENDING), or NIL when one is not there."
  (let ((found (mapcar (lambda (l) (find l items :key #'first :test #'string= :from-end t))
                       (if pending (model-var-longhands model) (shorthand-model-longhands model)))))
    (and (every #'identity found) found)))

(defun found-text (model found)
  "The value of the shorthand MODEL from the entries FOUND of its
longhands, or NIL when it cannot be written."
  (let ((pending (fifth (first found))))
    ;; (a value with var() is written only as the shorthand it was given to)
    (cond ((and pending (string= (car pending) (shorthand-model-name model))
                (every (lambda (f) (eq (fifth f) pending)) found))
           (cdr pending))
          ((or (some #'fifth found) (notevery #'joinable-entry-p found)) nil)
          (t (model-text model (mapcar (lambda (f) (cons (second f) (fourth f))) found))))))

(defun join-entries (items)
  "ITEMS with the longhands of a shorthand of *SHORTHAND-MODELS* written as
the shorthand, as Chrome: for each longhand in order (not yet written),
the shorthands that have it are tried, those of more longhands first, each
only once; one is written where the longhand is when its longhands are all
there with the same priority, none of them is written yet and its value
can be written."
  (let ((done '()) (tried '()) (out '()))
    (dolist (e items)
      (unless (member e done :test #'eq)
        (let ((joined
                (dolist (model (longhand-models (first e)))
                  (let ((name (shorthand-model-name model)))
                    (unless (word-member name tried)
                      (push name tried)
                      (let* ((found (model-found model items (fifth e)))
                             (text (and found
                                        (notany (lambda (f) (member f done :test #'eq)) found)
                                        (every (lambda (f) (eq (third f) (third e))) found)
                                        (found-text model found))))
                        (when text
                          (setf done (append found done))
                          (return (list name text (third e))))))))))
          (cond (joined (push joined out))
                (t (push (list (first e) (entry-text e) (third e)) out)
                   (push e done))))))
    (nreverse out)))

(defun split-folded-entry (entries name)
  "ENTRIES with the shorthands of *SHORTHAND-MODELS* that set a longhand
of NAME written as their longhands (to change or remove one of them)."
  (let ((covers (cons name (covered-longhands name))))
    (mapcan (lambda (e)
              (if (and (shorthand-model (first e))
                       (intersection covers (covered-longhands (first e)) :test #'string=))
                  (copy-list (split-entry e))
                  (list e)))
            entries)))

(defun declarations-to-entries (declarations)
  "A list of (name value important) from CSS declarations, as Chrome keeps them."
  (canonical-entries
   (mapcar (lambda (d)
             (let ((name (clairn/css:decl-name d)))
               (list name
                     (strip-ascii-whitespace
                      (or (clairn/css:decl-text d)
                          (clairn/css:serialize-component-values
                           (normalize-specified-values name (clairn/css:decl-value d)))))
                     (clairn/css:decl-important d))))
           declarations)))

(defun entries-to-text (entries)
  (with-output-to-string (out)
    (let ((first t))
      (dolist (e entries)
        (if first (setf first nil) (write-char #\Space out))
        (format out "~A: ~A~:[~; !important~];" (first e) (second e) (third e))))))

(defun parse-entries (text)
  (declarations-to-entries (clairn/css:parse-declaration-list text)))
(defun style-entries (sd)
  (ecase (style-decl-kind sd)
    (:inline
     (let* ((element (style-decl-owner sd))
            (text (get-attribute element "style")))
       (and text
            (let ((cache (getf (node-plist element) :style-entries)))
              (if (and cache (eq (car cache) text))
                  (cdr cache)
                  (let ((entries (parse-entries text)))
                    (setf (getf (node-plist element) :style-entries) (cons text entries))
                    entries))))))
    (:rule
     (declarations-to-entries (clairn/css:style-rule-declarations (style-decl-owner sd))))
    (:computed '())))

(defvar *entries-canonical* nil
  "True when the entries given to (SETF STYLE-ENTRIES) are already as
Chrome keeps them (CANONICAL-ENTRIES).")

(defun (setf style-entries) (entries sd)
  (unless (or (eq (style-decl-kind sd) :computed) *entries-canonical*)
    (setf entries (canonical-entries entries)))
  (ecase (style-decl-kind sd)
    (:inline
     (let ((element (style-decl-owner sd))
           (text (entries-to-text entries)))
       (cond ((and (null entries) (not (has-attribute element "style"))))
             (t
              (set-attribute element "style" text)
              (setf (getf (node-plist element) :style-entries)
                    (cons (get-attribute element "style") entries))))))
    (:rule
     (let ((rule (style-decl-owner sd)))
       (clairn/css:style-rule-declarations rule)        ; parse it first
       (setf (clairn/css/syntax::style-rule-%declarations rule)
             (clairn/css:parse-declaration-list (entries-to-text entries)))
       (rule-changed rule)))
    (:computed
     (dom-throw "NoModificationAllowedError" "A computed style cannot be changed")))
  entries)

(defun entry-value (entries name)
  "The value of NAME in ENTRIES (as Chrome keeps them): of its declaration,
of a longhand of a shorthand that is there, or of a shorthand whose
longhands are there (NIL when it cannot be written)."
  (let ((e (find name entries :key #'first :test #'string= :from-end t)))
    (if e
        (second e)
        (let* ((items (mapcan (lambda (e) (copy-list (split-entry e))) entries))
               (item (find name items :key #'first :test #'string= :from-end t))
               (model (shorthand-model name)))
          (cond (item (entry-text item))
                (model
                 (let ((found (or (model-found model items nil) (model-found model items t))))
                   (when (and found
                              (every (lambda (f) (eq (third f) (third (first found)))) found))
                     (found-text model found)))))))))

(defun valid-declaration-p (name value)
  (or (string-prefix-p "--" name)
      (not (clairn/css:property-known-p name))
      (let ((d (first (clairn/css:parse-declaration-list (concat name ": " value)))))
        (and d
             (or (clairn/css:css-wide-keyword-p
                  (first (clairn/css:strip-ws (clairn/css:decl-value d))))
                 (search "var(" value)
                 (clairn/css:parse-property-value name (clairn/css:decl-value d)))))))

(defun style-set-property (sd name value &optional important)
  (let* ((entries (split-folded-entry (style-entries sd) name))
         (value (strip-ascii-whitespace value))
         (bang (search "!important" value)))
    (cond ((zerop (length value))
           (style-remove-property sd name))
          (bang nil)
          ((valid-declaration-p name value)
           (let ((e (find name entries :key #'first :test #'string=)))
             (cond ((and e (string= (second e) value) (eq (third e) important)))
                   (e
                    (setf (style-entries sd)
                          (substitute (list name value important) e entries)))
                   (t
                    (setf (style-entries sd)
                          (append (remove-covered-longhands entries name)
                                  (list (list name value important)))))))))))

(defun remove-covered-longhands (entries shorthand)
  (let ((longhands (covered-longhands shorthand)))
    (if longhands
        (remove-if (lambda (e) (member (first e) longhands :test #'string=)) entries)
        entries)))

(defun style-remove-property (sd name)
  (let* ((old (entry-value (style-entries sd) name))
         (entries (split-folded-entry (style-entries sd) name))
         (longhands (covered-longhands name))
         (new (remove-if (lambda (e)
                           (or (string= (first e) name)
                               (member (first e) longhands :test #'string=)))
                         entries)))
    (unless (= (length new) (length entries))
      (setf (style-entries sd) new))
    old))

;;; ---- computed styles

(defun own-style-engine ()
  "The style engine of a window without a host: only <style> elements count."
  (let* ((window *window*)
         (document (window-document window))
         (engine (or (wdata :own-engine window)
                     (setf (wdata :own-engine window)
                           (clairn/css:make-style-engine document :scripting t)))))
    (unless (eql (wdata :own-engine-version window) (window-version window))
      (clairn/css:engine-set-author-sheets
       engine
       (append (remove nil (mapcar #'element-stylesheet
                                   (find-elements document #'style-element-p)))
               (document-adopted-stylesheets document)))
      (clairn/css:style-document engine)
      (setf (wdata :own-engine-version window) (window-version window)))
    engine))

(defun current-style-engine ()
  (let ((host (window-host *window*)))
    (funcall (host-flush-layout host))
    (or (funcall (host-style-engine host)) (own-style-engine))))

(defun pseudo-keyword (pseudo)
  "The keyword of the pseudo-element argument of getComputedStyle (\"::before\"), or NIL."
  (and pseudo (plusp (length pseudo))
       (intern (string-upcase (string-left-trim ":" pseudo)) :keyword)))

(defun computed-style-vector (element &optional pseudo)
  (let ((engine (current-style-engine))
        (pseudo (pseudo-keyword pseudo)))
    (if pseudo
        (let* ((own (clairn/css:element-computed-style engine element))
               (style
                 (or (handler-case (clairn/css:pseudo-style engine element pseudo)
                       (error () nil))
                     ;; no rule mentions it: the style it would have (the inherited
                     ;; properties of the element, the initial values of the others)
                     (and own
                          (handler-case
                              (clairn/css/cascade::cascade-and-compute engine element own '() t)
                            (error () nil))))))
          (if (and style (eq pseudo :backdrop))
              (backdrop-style style)
              style))
        (clairn/css:element-computed-style engine element))))

(defun backdrop-style (style)
  "STYLE of a ::backdrop as Chrome computes it, in the top layer or not:
a position other than absolute and fixed is absolute, and the display is
blockified."
  (let ((position (svref style clairn/css:+position+))
        (display (svref style clairn/css:+display+)))
    (if (and (member position '(:absolute :fixed))
             (eq display (clairn/css/cascade::blockify display)))
        style
        (let ((s (copy-seq style)))
          (unless (member position '(:absolute :fixed))
            (setf (svref s clairn/css:+position+) :absolute))
          (setf (svref s clairn/css:+display+) (clairn/css/cascade::blockify display))
          s))))

(defun px-string (x)
  "The used length X px as getComputedStyle writes it: 6 significant digits,
as Chrome does (1234.56px, 26.6641px)."
  (concat (matrix-number-string x) "px"))

(defun number-string (x)
  (clairn/css:format-px (coerce x 'double-float)))

(defun matrix-number-string (x)
  "X with 6 significant digits, as Chrome writes the numbers of matrix()
(as printf's %g does: 0.866025, 6.12323e-17, 1e+06)."
  (let ((a (abs (coerce x 'double-float))))
    (if (< a 1d-300)
        "0"
        (let* ((e (floor (log a 10d0)))
               ;; (multiplied by an exact power of ten, so that 5.046875
               ;; is a tie that rounds to even as in printf)
               (m (round (if (<= e 5)
                             (* a (expt 10d0 (- 5 e)))
                             (/ a (expt 10d0 (- e 5)))))))
          (when (>= m 1000000) (setf m (round m 10)) (incf e))
          (when (< m 100000) (setf m (* m 10)) (decf e))
          (let* ((ds (string-right-trim "0" (princ-to-string m)))
                 (sign (if (minusp x) "-" ""))
                 (body
                   (cond
                     ((or (< e -4) (>= e 6))
                      (format nil "~A~@[.~A~]e~A~2,'0D" (subseq ds 0 1)
                              (and (> (length ds) 1) (subseq ds 1))
                              (if (minusp e) "-" "+") (abs e)))
                     ((minusp e)
                      (concat "0." (make-string (- -1 e) :initial-element #\0) ds))
                     ((< (1+ e) (length ds))
                      (concat (subseq ds 0 (1+ e)) "." (subseq ds (1+ e))))
                     (t (concat ds (make-string (- (1+ e) (length ds))
                                                :initial-element #\0))))))
            (concat sign body))))))

(defun single-token (string)
  "The one token of STRING, or NIL."
  (let ((tokens (handler-case (clairn/css/syntax::tokenize string) (error () nil))))
    (and tokens (= (length tokens) 1) (svref tokens 0))))

(defun px-value (string)
  "The number of the length STRING in px (\"-1.5px\", \"0\"), or NIL."
  (let ((token (single-token string)))
    (cond ((clairn/css/syntax::token-dimension-p token)
           (and (string= (ascii-downcase (cddr token)) "px") (cadr token)))
          ((clairn/css/syntax::token-number-p token)
           (and (zerop (cdr token)) 0))
          (t nil))))

(defparameter *used-size-properties*
  '(("width" . :width) ("height" . :height)
    ("margin-top" . :margin-top) ("margin-right" . :margin-right)
    ("margin-bottom" . :margin-bottom) ("margin-left" . :margin-left)
    ("padding-top" . :padding-top) ("padding-right" . :padding-right)
    ("padding-bottom" . :padding-bottom) ("padding-left" . :padding-left))
  "The properties whose resolved value is the used value in px when the element has a box.")

(defun percentage-value (string)
  "The number of the percentage STRING (\"50%\", \"10.5%\"), or NIL."
  (let ((token (single-token string)))
    (and (clairn/css/syntax::token-percentage-p token) (cdr token))))

(defun computed-longhand (sd style name)
  "The resolved value of the longhand NAME, as getComputedStyle gives it."
  (let* ((element (style-decl-owner sd))
         (pseudo (pseudo-keyword (style-decl-pseudo sd)))
         (parent (if pseudo element (node-parent element)))
         (value (or (handler-case
                        (clairn/css:property-value-string
                         style name (and (element-p parent) (element-style parent)))
                      (error () nil))
                    ""))
         (host (window-host *window*)))
    (flet ((used-box ()
             (and (element-box element)
                  (not (eq (svref style clairn/css:+display+) :none))
                  (funcall (host-element-metric host) element (list :used-box pseudo)))))
      (cond
        ((assoc name *used-size-properties* :test #'string=)
         (let ((box (and (not (and (string-suffix-p "px" value)
                                   (not (member name '("width" "height") :test #'string=))))
                         (used-box))))
           ;; (a margin or padding that is a length is its computed value,
           ;; not the used one in 1/64px)
           (if (consp box)
               (px-string (max (if (string-prefix-p "margin" name) -1d9 0)
                               (getf box (cdr (assoc name *used-size-properties*
                                                     :test #'string=)))))
               value)))
        ((member name '("top" "bottom" "left" "right") :test #'string=)
         (let ((position (svref style clairn/css:+position+)))
           (labels ((base (side)
                      ;; what a percentage of SIDE is of: the containing
                      ;; block, or for sticky the viewport (its scrollport)
                      (let ((vertical (member side '("top" "bottom") :test #'string=)))
                        (if (eq position :sticky)
                            (multiple-value-bind (w h) (viewport-size)
                              (and (realp w) (if vertical h w)))
                            (let ((box (used-box)))
                              (and (consp box)
                                   (getf box (if vertical :cb-height :cb-width)))))))
                    (side-px (side text)
                      ;; the length TEXT of SIDE in px (unrounded), or NIL
                      (let ((percent (percentage-value text)))
                        (if percent
                            (let ((base (base side)))
                              (and (realp base) (* (/ percent 100) base)))
                            (px-value text)))))
             (let ((percent (percentage-value value)))
               (cond
                 ((and percent (side-px name value))
                  ;; (as Chrome: the used value in LayoutUnit, 1/64px down)
                  (px-string (/ (floor (* (side-px name value) 64)) 64)))
                 ((and (string= value "auto")
                       (member position '(:absolute :fixed))
                       (consp (used-box))
                       (getf (used-box) :offset-top))
                  ;; out of flow: where the box is in its containing block
                  (px-string (getf (used-box)
                                   (cdr (assoc name '(("top" . :offset-top)
                                                      ("left" . :offset-left)
                                                      ("right" . :offset-right)
                                                      ("bottom" . :offset-bottom))
                                               :test #'string=)))))
                 ((and (string= value "auto")
                       (eq position :relative)
                       (element-box element))
                  ;; relative positioning: auto is the opposite side negated
                  ;; (not rounded to 1/64px, as Chrome), or 0
                  (let* ((other (cdr (assoc name '(("top" . "bottom") ("bottom" . "top")
                                                   ("left" . "right") ("right" . "left"))
                                            :test #'string=)))
                         (raw (or (handler-case
                                      (clairn/css:property-value-string style other nil)
                                    (error () nil))
                                  "auto"))
                         (opposite (and (string/= raw "auto") (side-px other raw))))
                    (if (and opposite (not (zerop opposite)))
                        (px-string (- opposite))
                        "0px")))
                 (t value))))))
        ((and (member name '("transform-origin" "perspective-origin") :test #'string=)
              (consp (used-box)))
         ;; the used value: the percentages of the border box in px
         (let* ((box (used-box))
                (origin (svref style (if (string= name "transform-origin")
                                         clairn/css:+transform-origin+
                                         clairn/css:+perspective-origin+)))
                (x (or (clairn/css:origin-x origin) (clairn/css:make-pct 50)))
                (y (or (clairn/css:origin-y origin) (clairn/css:make-pct 50)))
                (z (clairn/css:origin-z origin)))
           (flet ((resolve (v size)
                    (cond ((clairn/css:pct-p v)
                           (px-string (* (/ (clairn/css:pct-value v) 100) size)))
                          ((realp v) (px-string v))
                          (t (clairn/css:serialize-value v)))))
             (concat (resolve x (getf box :border-width)) " "
                     (resolve y (getf box :border-height))
                     (cond ((not (realp z)) (concat " " (clairn/css:serialize-value z)))
                           ((zerop z) "")
                           (t (concat " " (px-string z))))))))
        ((and (member name '("grid-template-columns" "grid-template-rows") :test #'string=)
              (member (svref style clairn/css:+display+) '(:grid :inline-grid))
              (consp (used-box))
              (getf (used-box) :grid-tracks))
         ;; the used sizes of the tracks
         (let* ((tracks (getf (used-box) :grid-tracks))
                (sizes (if (string= name "grid-template-columns") (car tracks) (cdr tracks))))
           (cond ((and (consp sizes) (eq (car sizes) :subgrid))
                  (format nil "subgrid~{ [~{~A~^ ~}]~}" (cdr sizes)))
                 (sizes (join-strings (mapcar #'px-string sizes) " "))
                 (t "none"))))
        ((string= name "transform")
         (let ((matrix (and (element-box element)
                            (funcall (host-element-metric host) element
                                     (list :transform-matrix pseudo)))))
           (cond ((and (consp matrix) (= (length matrix) 6))
                  (format nil "matrix(~{~A~^, ~})" (mapcar #'matrix-number-string matrix)))
                 ((and (consp matrix) (= (length matrix) 16))
                  (format nil "matrix3d(~{~A~^, ~})" (mapcar #'matrix-number-string matrix)))
                 ;; (Chrome: none also without a box, as display: none)
                 ((or (element-box element) (plusp (length value))) "none")
                 (t value))))
        ((and pseudo (string= name "content") (string= value "normal")) "none")
        ((and (string= name "scale") (find #\% value))
         ;; (the percentages as numbers)
         (join-strings (mapcar (lambda (part)
                                 (if (string-suffix-p "%" part)
                                     (number-string
                                      (/ (handler-case (clairn/util:parse-decimal
                                                        part :end (1- (length part)))
                                           (error () 100))
                                         100))
                                     part))
                               (split-string value #\Space))
                       " "))
        (t value)))))

(defun compress-sides (values)
  "top right bottom left -> the shortest form of a four-sided shorthand."
  (destructuring-bind (top right bottom left) values
    (cond ((and (string= top right) (string= top bottom) (string= top left)) top)
          ((and (string= top bottom) (string= right left)) (concat top " " right))
          ((string= right left) (concat top " " right " " bottom))
          (t (join-strings values " ")))))

(defun order-sides (longhands)
  "LONGHANDS in the order top, right, bottom, left (corners: top-left ...), or NIL."
  (flet ((pick (key) (find-if (lambda (n) (search key n)) longhands)))
    (let ((ordered (if (some (lambda (n) (search "radius" n)) longhands)
                       (mapcar #'pick '("top-left" "top-right" "bottom-right" "bottom-left"))
                       (mapcar #'pick '("top" "right" "bottom" "left")))))
      (and (every #'identity ordered)
           (= (length (remove-duplicates ordered :test #'string=)) 4)
           ordered))))

(defun split-list-value (string)
  "The items of the comma-separated computed value STRING (commas inside
parentheses do not separate)."
  (let ((items '()) (depth 0) (start 0))
    (loop for i from 0 below (length string)
          for c = (char string i)
          do (case c
               (#\( (incf depth))
               (#\) (decf depth))
               (#\, (when (zerop depth)
                      (push (strip-ascii-whitespace (subseq string start i)) items)
                      (setf start (1+ i))))))
    (push (strip-ascii-whitespace (subseq string start)) items)
    (remove "" (nreverse items) :test #'string=)))

(defun computed-time-shorthand (prefix value)
  "transition / animation from their longhands, leaving out the parts
that have their initial values, as Chrome does."
  (let* ((transition (string= prefix "transition"))
         (longhands (if transition
                        '("transition-property" "transition-duration"
                          "transition-timing-function" "transition-delay"
                          "transition-behavior")
                        '("animation-name" "animation-duration" "animation-timing-function"
                          "animation-delay" "animation-iteration-count" "animation-direction"
                          "animation-fill-mode" "animation-play-state")))
         (defaults (if transition
                       '("all" "0s" "ease" "0s" "normal")
                       '("none" "0s" "ease" "0s" "1" "normal" "none" "running")))
         (lists (mapcar (lambda (l) (split-list-value (funcall value l))) longhands))
         (names (first lists)))
    (flet ((nth-cyclic (list i default) (if list (nth (mod i (length list)) list) default)))
      (if (null names)
          (if transition "all" "none")
          (join-strings
           (loop for i from 0 below (length names)
                 collect
                 (let* ((parts (loop for list in lists
                                     for default in defaults
                                     collect (nth-cyclic list i default)))
                        (name (first parts))
                        (duration (second parts))
                        (delay (fourth parts))
                        (out '()))
                   (when (or (string/= duration "0s") (string/= delay "0s"))
                     (push duration out))
                   (loop for part in (cddr parts)
                         for default in (cddr defaults)
                         do (unless (string= part default) (push part out)))
                   (setf out (nreverse out))
                   (cond (transition
                          (when (or (string/= name "all") (null out)) (push name out)))
                         ((or (string/= name "none") (null out))
                          (setf out (append out (list name)))))
                   (join-strings out " ")))
           ", ")))))

(defun computed-special-shorthand (name value)
  "The shorthands that are not simply their longhands in order; NIL for the others.
VALUE: a function from a property name to its resolved value (of the
longhand, for the longhands of NAME)."
  (flet ((v (property) (funcall value property))
         (plain-p (string &rest defaults) (member string defaults :test #'string=)))
    (cond
      ((string= name "animation-range")
       ;; (the end left out when it is what the start says alone)
       (let ((starts (split-list-value (v "animation-range-start")))
             (ends (split-list-value (v "animation-range-end"))))
         (and (= (length starts) (length ends))
              (join-strings
               (mapcar (lambda (start end)
                         (let ((named (and (find (first (split-words start))
                                                 '("cover" "contain" "entry" "exit"
                                                   "entry-crossing" "exit-crossing")
                                                 :test #'string=)
                                           (first (split-words start)))))
                           (if (or (and (null named) (string= end "normal"))
                                   (and named (string= end named)))
                               start
                               (concat start " " end))))
                       starts ends)
               ", "))))
      ((member name '("scroll-timeline" "view-timeline") :test #'string=)
       ;; name [axis] [inset], without the initial ones; nothing when a list
       ;; is longer than the names
       (let* ((view (string= name "view-timeline"))
              (names (split-list-value (v (concat name "-name"))))
              (axes (split-list-value (v (concat name "-axis"))))
              (insets (and view (split-list-value (v "view-timeline-inset")))))
         (if (or (> (length axes) (length names)) (> (length insets) (length names)))
             ""
             (join-strings
              (loop for n in names
                    for i from 0
                    collect (let ((axis (nth (mod i (length axes)) axes))
                                  (inset (and insets (nth (mod i (length insets)) insets))))
                              (join-words (remove nil (list n
                                                            (and (string/= axis "block") axis)
                                                            (and inset (string/= inset "auto")
                                                                 inset))))))
              ", "))))
      ((string= name "font")
       (let ((font-style (v "font-style")) (weight (v "font-weight"))
             (size (v "font-size")) (line (v "line-height")) (family (v "font-family")))
         (format nil "~@[~A ~]~@[~A ~]~A~@[ / ~A~] ~A"
                 (and (not (plain-p font-style "normal" "")) font-style)
                 (and (not (plain-p weight "400" "normal" "")) weight)
                 size
                 (and (not (plain-p line "normal" "")) line)
                 family)))
      ((string= name "background")
       (let ((parts (mapcar #'v '("background-color" "background-image" "background-repeat"
                                  "background-attachment" "background-position"
                                  "background-size" "background-origin" "background-clip"))))
         (if (some (lambda (p) (zerop (length p))) parts)
             ""
             (destructuring-bind (color image repeat attachment position size origin clip) parts
               (format nil "~A ~A ~A ~A ~A / ~A ~A ~A"
                       color image repeat attachment position
                       (if (string= size "auto auto") "auto" size) origin clip)))))
      ((string= name "mask")
       ;; each layer: image [position [/ size]] [repeat] [origin [clip]]
       ;; [composite] [mode], leaving out initial values
       (let ((lists (mapcar (lambda (p) (split-list-value (v p)))
                            '("mask-image" "mask-position" "mask-size" "mask-repeat"
                              "mask-origin" "mask-clip" "mask-composite" "mask-mode"))))
         (join-strings
          (loop for i from 0 below (length (first lists))
                collect (destructuring-bind (image position size repeat origin clip
                                             composite mode)
                            (mapcar (lambda (list)
                                      (or (nth i list) (and list (lastcar list)) ""))
                                    lists)
                          (let ((out '())
                                (sized (not (plain-p size "auto" ""))))
                            (unless (and (string= image "none")
                                         (or sized (not (plain-p position "0% 0%" ""))
                                             (not (plain-p repeat "repeat" ""))))
                              (push image out))
                            (when (or sized (not (plain-p position "0% 0%" "")))
                              (push position out))
                            (when sized (push (concat "/ " size) out))
                            (unless (plain-p repeat "repeat" "") (push repeat out))
                            (cond ((and (plain-p origin "border-box" "")
                                        (plain-p clip "border-box" "")))
                                  ((string= origin clip) (push origin out))
                                  (t (push origin out) (push clip out)))
                            (unless (plain-p composite "add" "") (push composite out))
                            (unless (plain-p mode "match-source" "") (push mode out))
                            (join-strings (nreverse out) " "))))
          ", ")))
      ((string= name "font-variant")
       ;; the values that are not normal, or none
       (let ((ligatures (v "font-variant-ligatures"))
             (others (remove-if (lambda (p) (plain-p p "normal" ""))
                                (list (v "font-variant-caps") (v "font-variant-numeric")))))
         (cond ((and (plain-p ligatures "none") (null others)) "none")
               ((plain-p ligatures "none") "")
               (t (let ((parts (if (plain-p ligatures "normal" "")
                                   others
                                   (cons ligatures others))))
                    (if parts (join-strings parts " ") "normal"))))))
      ((string= name "columns")
       (let ((width (v "column-width")) (count (v "column-count")))
         (cond ((and (plain-p width "auto") (plain-p count "auto")) "auto")
               ((plain-p width "auto") count)
               ((plain-p count "auto") width)
               (t (concat width " " count)))))
      ((string= name "white-space")
       ;; from white-space (the collapsing of spaces) and text-wrap-mode, as
       ;; Chrome names the pairs
       (let ((collapse (v "white-space")) (wrap (v "text-wrap-mode")))
         (cond ((plain-p collapse "nowrap" "pre") collapse)
               ((plain-p wrap "wrap") collapse)
               ((plain-p collapse "normal") "nowrap")
               ((plain-p collapse "pre-wrap") "pre")
               ((plain-p collapse "pre-line") "preserve-breaks nowrap")
               (t (concat collapse " " wrap)))))
      ((string= name "white-space-collapse")
       (let ((white-space (v "white-space")))
         (cond ((plain-p white-space "normal" "nowrap") "collapse")
               ((plain-p white-space "pre" "pre-wrap") "preserve")
               ((plain-p white-space "pre-line") "preserve-breaks")
               (t white-space))))
      ((string= name "list-style")
       (format nil "~A ~A ~A" (v "list-style-position") (v "list-style-image")
               (v "list-style-type")))
      ((string= name "text-decoration")
       (let ((line (v "text-decoration-line")) (line-style (v "text-decoration-style"))
             (color (v "text-decoration-color")))
         ;; the parts that have their initial values are left out
         (format nil "~A~@[ ~A~]~@[ ~A~]" line
                 (and (not (plain-p line-style "solid" "")) line-style)
                 (and (not (plain-p line "none")) (string/= color (v "color")) color))))
      ((string= name "outline")
       (let ((line-style (v "outline-style")) (width (v "outline-width")))
         ;; (the width of an outline without a style is still its computed width: medium)
         (format nil "~A ~A ~A" (v "outline-color") line-style
                 (if (and (plain-p line-style "none") (plain-p width "0px")) "3px" width))))
      ((string= name "border-radius")
       (let* ((corners (mapcar (lambda (c) (split-ascii-whitespace (v c)))
                               '("border-top-left-radius" "border-top-right-radius"
                                 "border-bottom-right-radius" "border-bottom-left-radius")))
              (horizontal (mapcar #'first corners))
              (vertical (mapcar (lambda (c) (or (second c) (first c))) corners)))
         (cond ((some #'null horizontal) "")
               ((equal horizontal vertical) (compress-sides horizontal))
               (t (concat (compress-sides horizontal) " / " (compress-sides vertical))))))
      ((member name '("grid-row" "grid-column") :test #'string=)
       (let ((start (v (concat name "-start"))) (end (v (concat name "-end"))))
         (if (plain-p end "auto" "") start (concat start " / " end))))
      ((string= name "grid-area")
       (let ((parts (mapcar #'v '("grid-row-start" "grid-column-start" "grid-row-end"
                                  "grid-column-end"))))
         (loop while (and (rest parts) (plain-p (lastcar parts) "auto" ""))
               do (setf parts (butlast parts)))
         (join-strings parts " / ")))
      ((member name '("transition" "animation") :test #'string=)
       (computed-time-shorthand name value))
      (t nil))))

(defun computed-shorthand (sd style name longhands)
  "The resolved value of the shorthand NAME, serialized from its LONGHANDS."
  (flet ((value (longhand) (computed-longhand sd style longhand)))
    (let ((n (length longhands))
          (special (handler-case
                       (computed-special-shorthand
                        name (lambda (property)
                               (if (member property longhands :test #'string=)
                                   (computed-longhand sd style property)
                                   (computed-value sd property))))
                     (error () nil))))
      (cond
        (special special)
        ((and (= n 4) (order-sides longhands))
         (compress-sides (mapcar #'value (order-sides longhands))))
        ((and (member name '("border" "border-top" "border-right" "border-bottom" "border-left"
                             "outline" "column-rule")
                      :test #'string=))
         ;; width style color, when the sides agree
         (flet ((part (suffix)
                  (let ((values (remove-duplicates
                                 (mapcar #'value
                                         (remove-if-not (lambda (l) (string-suffix-p suffix l))
                                                        longhands))
                                 :test #'string=)))
                    (and values (null (rest values)) (first values)))))
           (let ((width (part "-width")) (line (part "-style")) (color (part "-color")))
             (if (and width line color)
                 (concat width " " line " " color)
                 ""))))
        ((= n 2)
         (let ((a (value (first longhands))) (b (value (second longhands))))
           (if (and (string= a b)
                    (not (member name '("background-position" "flex-flow") :test #'string=)))
               a
               (concat a " " b))))
        ((<= n 4)
         (let ((values (mapcar #'value longhands)))
           (if (some (lambda (v) (zerop (length v))) values)
               ""
               (join-strings values " "))))
        (t
         (let ((values (remove-duplicates (mapcar #'value longhands) :test #'string=)))
           (if (and values (null (rest values))) (first values) "")))))))

(defun computed-value (sd name)
  (let* ((element (style-decl-owner sd))
         (style (computed-style-vector element (style-decl-pseudo sd))))
    (cond
      ((null style) "")
      ((string-prefix-p "--" name)
       (let ((v (clairn/css:style-custom-property style name)))
         (cond ((null v) "")
               ((stringp v) v)
               (t (strip-ascii-whitespace
                   (or (clairn/css:style-custom-property-source-text style name)
                       (clairn/css:serialize-component-values v)))))))
      ((assoc name *unsupported-computed-values* :test #'string=)
       (cdr (assoc name *unsupported-computed-values* :test #'string=)))
      ((word-member name '("background-position-x" "background-position-y"))
       ;; (the halves of background-position)
       (join-strings (mapcar (lambda (layer)
                               (let ((x-y (position-x-y layer)))
                                 (cond ((null x-y) "")
                                       ((string= name "background-position-x") (first x-y))
                                       (t (second x-y)))))
                             (split-list-value (computed-value sd "background-position")))
                     ", "))
      ((not (clairn/css:property-known-p name)) "")
      ((clairn/css:shorthand-longhands name)
       (computed-shorthand sd style name (clairn/css:shorthand-longhands name)))
      (t (computed-longhand sd style name)))))

(defun style-get-property (sd name)
  (if (eq (style-decl-kind sd) :computed)
      (computed-value sd name)
      (or (entry-value (style-entries sd) name) "")))

(defun computed-property-names ()
  (or (wdata :computed-names)
      (setf (wdata :computed-names)
            (loop for p across clairn/css:*props*
                  when (and p (not (string-prefix-p "-clairn-" (clairn/css:prop-name p))))
                    collect (clairn/css:prop-name p)))))

(defun style-names (sd)
  (if (eq (style-decl-kind sd) :computed)
      (computed-property-names)
      (mapcar #'first (style-entries sd))))

(defun element-style-declaration (element)
  (or (getf (node-plist element) :style-object)
      (setf (getf (node-plist element) :style-object)
            (make-host-object (wclass "CSSStyleDeclaration")
                              (make-style-decl :kind :inline :owner element)))))

(defun computed-style-object (element pseudo)
  (make-host-object (wclass "CSSStyleDeclaration")
                    (make-style-decl :kind :computed :owner element :pseudo pseudo)))

(definterface "CSSStyleDeclaration"
    (:type style-decl
     :get (lambda (object key)
            (let ((sd (host-object-data object)))
              (if (integerp key)
                  (let ((name (nth key (style-names sd))))
                    (if name (js-string name) :absent))
                  (let ((name (css-property-name (lisp-string key))))
                    (if (css-property-known-p name)
                        (js-string (style-get-property sd name))
                        :absent)))))
     :set (lambda (object key value)
            (let ((sd (host-object-data object)))
              (and (stringp key)
                   (let ((name (css-property-name (lisp-string key))))
                     (and (css-property-known-p name)
                          (progn (style-set-property sd name (lstr value)) t))))))
     :has (lambda (object key)
            (let ((sd (host-object-data object)))
              (if (integerp key)
                  (< -1 key (length (style-names sd)))
                  (css-property-known-p (css-property-name (lisp-string key)))))))
  (:get "cssText" :str (sd)
    (if (eq (style-decl-kind sd) :computed) "" (entries-to-text (style-entries sd))))
  (:set "cssText" (sd (v :str))
   (let ((*entries-canonical* t))
     (setf (style-entries sd) (parse-entries v))))
  (:get "length" :num (sd) (length (style-names sd)))
  (:get "parentRule" :any (sd)
    (if (eq (style-decl-kind sd) :rule) (rule-wrapper (style-decl-owner sd)) :null))
  (:method "item" :str (sd (index :int)) (or (and (>= index 0) (nth index (style-names sd))) ""))
  (:method "getPropertyValue" :str (sd (name :str))
    (style-get-property sd (if (string-prefix-p "--" name) name (ascii-downcase name))))
  (:method "getPropertyPriority" :str (sd (name :str))
    (let ((e (and (not (eq (style-decl-kind sd) :computed))
                  (find name (style-entries sd) :key #'first :test #'string=))))
      (if (and e (third e)) "important" "")))
  (:method "setProperty" :void (sd (name :str) (value :lstr) &optional (priority :str?))
    (let ((name (if (string-prefix-p "--" name) name (ascii-downcase name)))
          (priority (or priority "")))
      (when (or (zerop (length priority)) (ascii-equal priority "important"))
        (style-set-property sd name value (ascii-equal priority "important")))))
  (:method "removeProperty" :str (sd (name :str))
    (style-remove-property sd (if (string-prefix-p "--" name) name (ascii-downcase name)))))

;;; ---- style sheets

(defun style-element-p (element)
  (and (string= (element-local-name element) "style")
       (member (element-namespace element) '(:html :svg))
       (let ((type (get-attribute element "type")))
         (or (null type) (string= type "")
             (ascii-equal (strip-ascii-whitespace type) "text/css")))))

(defun element-stylesheet (element)
  "The style sheet of the <style> ELEMENT (parsed when its text changed),
or the sheet that the browser loaded for a <link>.  Kept in the plist of
the element under :SHEET-CACHE as (key . sheet)."
  (let ((cache (getf (node-plist element) :sheet-cache)))
    (cond
      ((style-element-p element)
       (let ((text (text-content element)))
         (if (and cache (string= (car cache) text))
             (cdr cache)
             (let* ((base (document-base (node-owner element)))
                    (media (get-attribute element "media"))
                    (sheet (let ((clairn/css:*base-url* base))
                             (clairn/css:parse-stylesheet
                              text :url base :owner element
                              :media (and media (clairn/css:component-values-from-string media))))))
               (setf (clairn/css:stylesheet-disabled sheet)
                     (getf (node-plist element) :sheet-disabled))
               (setf (getf (node-plist element) :sheet-cache) (cons text sheet))
               sheet))))
      (t (cdr cache)))))

(defun sheet-table ()
  (or (wdata :sheet-wrappers)
      (setf (wdata :sheet-wrappers) (make-hash-table :test 'eq))))

(defun sheet-wrapper (sheet)
  (or (gethash sheet (sheet-table))
      (setf (gethash sheet (sheet-table)) (make-host-object (wclass "CSSStyleSheet") sheet))))

(defun owner-sheet-object (element)
  (let ((sheet (and (connected-p element) (element-stylesheet element))))
    (if sheet (sheet-wrapper sheet) :null)))

(defun sheet-owner-p (element)
  (or (style-element-p element)
      (and (string= (element-local-name element) "link")
           (let ((rel (get-attribute element "rel")))
             (and rel (member "stylesheet" (split-ascii-whitespace (ascii-downcase rel))
                              :test #'string=))))))

(defun document-style-sheets (document)
  (let ((sheets (remove nil (mapcar #'element-stylesheet
                                    (find-elements document #'sheet-owner-p)))))
    (call-helper "styleSheetList" (js-list (mapcar #'sheet-wrapper sheets)))))

(defun document-adopted-stylesheets (document)
  "The style sheets (clairn/css) of document.adoptedStyleSheets."
  (let ((array (getf (node-plist document) :adopted-sheets)))
    (and array (js-object-p array)
         (loop for o in (handler-case (js-array-to-list array) (error () nil))
               for sheet = (unwrap o)
               when (clairn/css/syntax::stylesheet-p sheet) collect sheet))))

(defun adopted-sheets-changed (document)
  (when (main-document-p document) (invalidate :sheets nil)))

(defun sheet-changed (sheet)
  (declare (ignorable sheet))
  (incf (window-version *window*))
  (incf *dom-version*)
  (invalidate :sheets (clairn/css:stylesheet-owner sheet) :rules))

(defun rule-changed (rule)
  (let ((sheet (rule-top-sheet rule)))
    (when sheet (sheet-changed sheet))))

(defun style-element-changed (element)
  (when (in-main-document-p element) (invalidate :sheets element)))

(defun link-loads-p (element)
  (let ((rel (get-attribute element "rel")))
    (and rel (get-attribute element "href")
         (intersection (split-ascii-whitespace (ascii-downcase rel))
                       '("stylesheet" "preload" "modulepreload" "prefetch")
                       :test #'string=))))

(defun sheet-owner-connected (element)
  (invalidate :sheets element)
  ;; (a link whose sheet a parser-inserted script waits for)
  (when (and (string= (element-local-name element) "link") (window-parser *window*)
             (eq (node-owner element) (window-document *window*)))
    (push element (wdata :sheet-links)))
  (when (and (string= (element-local-name element) "link") (link-loads-p element))
    (let ((href (get-attribute element "href"))
          (parsing (window-parser *window*)))
      (unless (equal href (getf (node-plist element) :load-fired))
        (setf (getf (node-plist element) :load-fired) href)
        (queue-task (lambda ()
                      ;; (while the document is parsed, only for a link that
                      ;; a script waits for: it inserted the link, as Vite's
                      ;; preloading does, or the link has an onload)
                      (when (or (not parsing) (has-attribute element "onload")
                                (has-listener-p element "load")
                                (has-listener-p element "error"))
                        (if (member "modulepreload"
                                    (split-ascii-whitespace
                                     (ascii-downcase (or (get-attribute element "rel") "")))
                                    :test #'string=)
                            (fire-event element (if (preload-module element) "load" "error"))
                            (progn
                              (flush-layout) ; the browser fetches the sheet
                              ;; (as Chrome: error too when a sheet that it
                              ;; imports could not be loaded)
                              (fire-event element
                                          (if (getf (node-plist element) :sheet-failed)
                                              "error"
                                              "load")))))))))))

(defun sheet-owner-disconnected (element)
  (invalidate :sheets element))

;;; ---- images
;;;
;;; The plist of an img keeps what its image is: :IMAGE-STATE (:loading,
;;; :loaded, :broken, or NIL when it has no source), :NATURAL-WIDTH,
;;; :NATURAL-HEIGHT, :CURRENT-SRC, and the promises of decode() that wait.
;;; The host fetches and decodes (HOST-LOAD-IMAGE); the load or error event
;;; follows in a task.  An image of the document that starts loading before
;;; the window's load event delays it (unless loading=lazy).
;;;
;;; As Chrome, an image with loading=lazy is not fetched until it comes near
;;; the viewport (LAZY-IMAGE-NEAR-VIEWPORT-P): until then its plist has
;;; :LAZY-DEFERRED (the loader neither fetches nor shows it), it is in the
;;; list (WDATA :LAZY-IMAGES), and it is loading (complete is false, no
;;; event).  Once released (:LAZY-RELEASED), it loads as any other image.

(defun natural-px (size)
  "naturalWidth for an image SIZE px over its density: as Chrome, rounded down."
  (values (floor (+ size 1/1000000))))

(defun reselect-images (window)
  "The viewport or the devicePixelRatio of WINDOW changed: as Chrome, an img
with a srcset (or in a <picture>) whose candidate changed loads it (and
fires load again)."
  (let ((image-url (host-image-url (window-host window))))
    (do-descendants (node (window-document window))
      (when (and (element-p node) (eq (element-namespace node) :html)
                 (string= (element-local-name node) "img")
                 (getf (node-plist node) :image-generation)
                 (not (eq (image-state node) :loading))
                 (or (get-attribute node "srcset")
                     (let ((parent (node-parent node)))
                       (and (element-p parent) (string= (element-local-name parent) "picture")))))
        (multiple-value-bind (url density) (funcall image-url node)
          (when (and url
                     (or (not (equal url (getf (node-plist node) :current-src)))
                         ;; the same image at another density (sizes changed)
                         (let ((image (funcall (host-image-for-url (window-host window)) url)))
                           (and image density
                                (not (eql (getf (node-plist node) :natural-width)
                                          (natural-px (/ (clairn/platform:image-width image)
                                                         density))))))))
            (update-image-data node)))))))

(defun image-connected (element)
  "The img ELEMENT was inserted: its image is loaded, once (moving it does not
load it again; the parser and innerHTML make elements with their attributes)."
  (cond ((not (getf (node-plist element) :image-generation))
         (update-image-data element))
        ((getf (node-plist element) :lazy-deferred)
         ;; (inserted again: it waits to come near the viewport again)
         (defer-lazy-image element *window*))))

(defun image-state (element) (getf (node-plist element) :image-state))

(defun image-complete-p (element)
  (not (eq (image-state element) :loading)))

(defun update-image-data (element &key keep-decodes)
  "The src or srcset of the img ELEMENT changed (or it was made with them):
load its image, then fire load or error.  KEEP-DECODES: the same image (a lazy
one that waited), whose promises of decode() still wait."
  (let ((window *window*)
        (src (get-attribute element "src"))
        (srcset (get-attribute element "srcset"))
        (generation (incf (getf (node-plist element) :image-generation 0))))
    (when (remf (node-plist element) :lazy-deferred) ; (DEFER-LAZY-IMAGE sets it again)
      ;; a lazy image that waited: the layout fetches it and shows it
      (setf (wdata :lazy-images window) (remove element (wdata :lazy-images window)))
      (invalidate :image element))
    (flet ((finish (url width height &optional after)
             ;; As Chrome: a broken image rejects the promises of decode() at
             ;; once, and its error event follows in a task of its own.
             (setf (getf (node-plist element) :image-state) (if width :loaded :broken)
                   (getf (node-plist element) :natural-width) (and width (natural-px width))
                   (getf (node-plist element) :natural-height) (and height (natural-px height))
                   (getf (node-plist element) :current-src) url)
             (let ((waiters (reverse (getf (node-plist element) :decode-waiters))))
               (remf (node-plist element) :decode-waiters)
               (cond (width
                      (fire-event element "load")
                      (dolist (waiter waiters)
                        (call-reporting (car waiter) :undefined :undefined))
                      (when after (funcall after)))
                     (t
                      (dolist (waiter waiters)
                        (call-reporting (cdr waiter) :undefined (image-decode-error)))
                      (queue-task (lambda ()
                                    (when (eql generation (getf (node-plist element) :image-generation))
                                      (fire-event element "error"))
                                    (when after (funcall after)))
                                  window))))))
      ;; the promises of decode() of the image that was loading are rejected
      (unless keep-decodes
        (let ((waiters (reverse (getf (node-plist element) :decode-waiters))))
          (remf (node-plist element) :decode-waiters)
          (dolist (waiter waiters)
            (call-reporting (cdr waiter) :undefined (image-decode-error)))))
      (cond
        ((and (null src) (null srcset))
         ;; no image: complete, without an event
         (setf (getf (node-plist element) :image-state) nil
               (getf (node-plist element) :natural-width) nil
               (getf (node-plist element) :natural-height) nil
               (getf (node-plist element) :current-src) nil))
        ((and (null srcset) (zerop (length (strip-ascii-whitespace src))))
         ;; broken at once (decode() is rejected at once): only the error
         ;; event waits for a task
         (setf (getf (node-plist element) :image-state) :broken
               (getf (node-plist element) :natural-width) nil
               (getf (node-plist element) :natural-height) nil
               (getf (node-plist element) :current-src) "")
         (queue-task (lambda ()
                       (when (eql generation (getf (node-plist element) :image-generation))
                         (fire-event element "error")))))
        ((and (lazy-loading-p element)
              (not (getf (node-plist element) :lazy-released)))
         (setf (getf (node-plist element) :image-state) :loading)
         (defer-lazy-image element window))
        (t
         (setf (getf (node-plist element) :image-state) :loading)
         (let ((delays (and (in-main-document-p element)
                            (string/= (window-ready-state window) "complete")
                            (not (lazy-loading-p element)))))
           (when delays
             (setf (wdata :images-delaying-load window)
                   (1+ (or (wdata :images-delaying-load window) 0))))
           (funcall (host-load-image (window-host window)) element
                    (lambda (url width height)
                      (unless (window-closed window)
                        (queue-task
                         (lambda ()
                           (let ((after (and delays
                                             (lambda () (image-stopped-delaying-load window)))))
                             (if (eql generation (getf (node-plist element) :image-generation))
                                 (finish (or url "") width height after)
                                 (when after (funcall after)))))
                         window))))))))))

;;; As Chrome: the margins around the viewport (and around each scroll
;;; container the image is in) within which a lazy image is fetched.
(defparameter *lazy-image-margin-y* 1250)
(defparameter *lazy-image-margin-x* 625)

;;; As Chrome: those of a lazy iframe (measured, both ways).
(defparameter *lazy-frame-margin* 2500)

(defun lazy-loading-p (element)
  (ascii-equal (or (get-attribute element "loading") "") "lazy"))

(defun defer-lazy-image (element window)
  "The lazy img ELEMENT waits to come near the viewport.  (An image that is
not in the document never does, as in Chrome.)"
  (setf (getf (node-plist element) :lazy-deferred) t)
  (when (and window (in-main-document-p element))
    (unless (member element (wdata :lazy-images window))
      (push element (wdata :lazy-images window)))
    (schedule-lazy-image-check window)))

(defun release-lazy-image (element)
  "The lazy img ELEMENT came near the viewport (or is no longer lazy): it
loads.  (A lazy iframe waits in the same list: RELEASE-LAZY-FRAME.)"
  (if (string= (element-local-name element) "iframe")
      (release-lazy-frame element)
      (progn
        (setf (getf (node-plist element) :lazy-released) t)
        (update-image-data element :keep-decodes t))))

(defun schedule-lazy-image-check (window)
  "After layout or scrolling: the lazy images that wait are looked at in a task."
  (when (and window (wdata :lazy-images window) (not (wdata :lazy-check-queued window)))
    (setf (wdata :lazy-check-queued window) t)
    (queue-task #'check-lazy-images window)))

(defun check-lazy-images ()
  (setf (wdata :lazy-check-queued) nil)
  (let ((waiting (wdata :lazy-images)))
    (when waiting
      (flush-layout)
      (dolist (element waiting)
        (cond ((not (getf (node-plist element) :lazy-deferred))
               (setf (wdata :lazy-images) (remove element (wdata :lazy-images))))
              ((not (in-main-document-p element))
               ;; (connecting it again puts it back: IMAGE-CONNECTED)
               (setf (wdata :lazy-images) (remove element (wdata :lazy-images))))
              ((not (lazy-loading-p element))
               (release-lazy-image element))
              ((if (string= (element-local-name element) "iframe")
                   (lazy-image-near-viewport-p element *lazy-frame-margin* *lazy-frame-margin*)
                   (lazy-image-near-viewport-p element))
               (release-lazy-image element)))))))

(defun lazy-image-near-viewport-p (element &optional (mx *lazy-image-margin-x*)
                                                     (my *lazy-image-margin-y*))
  "True when ELEMENT has a box within the margins MX, MY of the viewport and
of the scroll containers it is in (as an intersection observer, edges included)."
  (when (element-box element)
    (let ((host (window-host *window*)))
      (multiple-value-bind (x y w h) (funcall (host-element-rect host) element)
        (let ((x0 x) (y0 y) (x1 (+ x w)) (y1 (+ y h)))
          (flet ((clip (cx cy cw ch)
                   (setf x0 (max x0 (- cx mx)) y0 (max y0 (- cy my))
                         x1 (min x1 (+ cx cw mx)) y1 (min y1 (+ cy ch my)))
                   (and (<= x0 x1) (<= y0 y1))))
            (and
             ;; the scroll containers it is in
             (do ((node (node-parent element)))
                 ((or (null node) (document-p node)) t)
               (cond ((document-fragment-p node)
                      (setf node (document-fragment-host node)))
                     (t
                      (let ((style (and (element-p node) (element-style node))))
                        (when (and style (element-box node)
                                   (not (and (eq (svref style clairn/css:+overflow-x+) :visible)
                                             (eq (svref style clairn/css:+overflow-y+) :visible))))
                          (multiple-value-bind (cx cy cw ch) (funcall (host-element-rect host) node)
                            (unless (clip cx cy cw ch) (return nil)))))
                      (setf node (node-parent node)))))
             ;; the viewport
             (multiple-value-bind (sx sy) (funcall (host-scroll-position host))
               (multiple-value-bind (vw vh) (funcall (host-viewport-size host))
                 (clip sx sy vw vh))))))))))

(defun image-stopped-delaying-load (window)
  (when (and (zerop (decf (wdata :images-delaying-load window)))
             (wdata :load-waiting window))
    (setf (wdata :load-waiting window) nil)
    (finish-document-load window)))

(defun image-decode-error ()
  (construct (property (window-js *window*) "DOMException")
          (js-string "The source image cannot be decoded.")
          (js-string "EncodingError")))

(defun image-decode (element)
  "The promise of decode(): it is fulfilled when the image is available, and
rejected (EncodingError) when it is broken or has no source."
  (case (image-state element)
    (:loaded (resolved-promise))
    (:loading
     (multiple-value-bind (promise resolve reject) (new-promise)
       (push (cons resolve reject) (getf (node-plist element) :decode-waiters))
       promise))
    (t (multiple-value-bind (promise resolve reject) (new-promise)
         (declare (ignore resolve))
         (call-reporting reject :undefined (image-decode-error))
         promise))))

(defun iframe-connected (element)
  (frame-connected element))

;;; ---- rules

(defun rule-top-sheet (rule)
  "The style sheet that RULE was put into (not the one it was parsed in)."
  (or (gethash rule (rule-owner-table))
      (clairn/css:rule-sheet rule)))

(defun rule-owner-table ()
  (or (wdata :rule-owners)
      (setf (wdata :rule-owners) (make-hash-table :test 'eq))))

(defun rule-table ()
  (or (wdata :rule-wrappers)
      (setf (wdata :rule-wrappers) (make-hash-table :test 'eq))))

(defun rule-interface (rule)
  (if (clairn/css:style-rule-p rule)
      (if (clairn/css:keyframe-rule-p rule) "CSSKeyframeRule" "CSSStyleRule")
      (let ((name (clairn/css:at-rule-name rule)))
        (cond ((string= name "media") "CSSMediaRule")
              ((string= name "supports") "CSSSupportsRule")
              ((string= name "import") "CSSImportRule")
              ((string= name "font-face") "CSSFontFaceRule")
              ((or (string= name "keyframes") (string= name "-webkit-keyframes"))
               "CSSKeyframesRule")
              ((string= name "layer") "CSSLayerBlockRule")
              ((string= name "container") "CSSContainerRule")
              (t "CSSRule")))))

(defun rule-wrapper (rule)
  (or (gethash rule (rule-table))
      (setf (gethash rule (rule-table))
            (make-host-object (wclass (rule-interface rule)) rule))))

(defun rule-selector-text (rule)
  (let ((range (clairn/css:style-rule-selector-tokens rule))
        (sheet (clairn/css:rule-sheet rule)))
    (or (getf (wdata :selector-texts) rule)
        (strip-ascii-whitespace
         (clairn/css:serialize-tokens (clairn/css:stylesheet-tokens sheet)
                                      (car range) (cdr range))))))

(defun invalid-selector-rule-p (rule)
  "True when RULE is a style rule whose selector is invalid (the parser of
Chrome drops it: it is not in cssRules)."
  (and (clairn/css:style-rule-p rule)
       (not (eq (clairn/css:style-rule-selector-tokens rule) :nest))
       (null (clairn/css:rule-selectors rule))))

(defun without-invalid-rules (rules)
  (if (some #'invalid-selector-rule-p rules)
      (remove-if #'invalid-selector-rule-p rules)
      rules))

(defun sheet-rules (sheet)
  "The rules of SHEET as cssRules has them (those with an invalid selector
are dropped from the sheet)."
  (let ((rules (clairn/css:stylesheet-rules sheet)))
    (let ((kept (without-invalid-rules rules)))
      (unless (eq kept rules) (setf (clairn/css:stylesheet-rules sheet) kept))
      kept)))

(defun rule-child-rules (rule)
  "The child rules of RULE as cssRules has them (see SHEET-RULES)."
  (cond ((clairn/css:keyframes-rule-p rule) (clairn/css:keyframe-rules rule))
        ((clairn/css:style-rule-p rule)
         (let* ((rules (clairn/css:style-rule-children rule))
                (kept (without-invalid-rules rules)))
           (unless (eq kept rules) (setf (clairn/css/syntax::style-rule-%children rule) kept))
           kept))
        (t
         (let* ((rules (clairn/css:at-rule-rules rule))
                (kept (without-invalid-rules rules)))
           (unless (eq kept rules) (setf (clairn/css:at-rule-rules rule) kept))
           kept))))

(defun keyframes-name-text (rule)
  "The name of the @keyframes RULE as cssText has it (an identifier)."
  (let ((name (or (clairn/css:keyframes-rule-name rule) "")))
    (with-output-to-string (out) (clairn/css/syntax::css-escape-ident name out))))

(defun rule-css-text (rule)
  (cond
    ((clairn/css:keyframe-rule-p rule)
     (let ((declarations (entries-to-text (declarations-to-entries
                                           (clairn/css:style-rule-declarations rule)))))
       (format nil "~A { ~@[~A ~]}" (clairn/css:keyframe-rule-key-text rule)
               (and (plusp (length declarations)) declarations))))
    ((clairn/css:keyframes-rule-p rule)
     ;; (as Chrome: a space after the {, and each keyframe on a line)
     (format nil "@~A ~A { ~%~{  ~A~%~}}" (clairn/css:at-rule-name rule)
             (keyframes-name-text rule)
             (mapcar #'rule-css-text (clairn/css:keyframe-rules rule))))
    ((clairn/css:style-rule-p rule)
     (let ((declarations (entries-to-text (declarations-to-entries
                                           (clairn/css:style-rule-declarations rule))))
           (children (rule-child-rules rule)))
       (cond (children
              ;; (as Chrome: the declarations and the nested rules on lines of their own)
              ;; (the lines of a nested rule are not indented further)
              (format nil "~A {~%~:[~;  ~:*~A~%~]~{  ~A~%~}}" (rule-selector-text rule)
                      (and (plusp (length declarations)) declarations)
                      (mapcar #'rule-css-text children)))
             ((zerop (length declarations)) (format nil "~A { }" (rule-selector-text rule)))
             (t (format nil "~A { ~A }" (rule-selector-text rule) declarations)))))
    (t
     (let ((prelude (strip-ascii-whitespace
                     (clairn/css:serialize-component-values (clairn/css:at-rule-prelude rule))))
           (name (clairn/css:at-rule-name rule)))
       ;; (no space for an empty prelude: `@font-face {')
       (when (plusp (length prelude)) (setf prelude (concatenate 'string " " prelude)))
       (cond ((not (clairn/css:at-rule-has-block rule))
              (format nil "@~A~A;" name prelude))
             ((rule-child-rules rule)
              (format nil "@~A~A {~%~{  ~A~%~}}" name prelude
                      (mapcar #'rule-css-text (rule-child-rules rule))))
             (t
              (let ((declarations (handler-case (clairn/css:at-rule-declarations rule)
                                    (error () nil))))
                (format nil "@~A~A { ~A }" name prelude
                        (entries-to-text
                         (if (string= name "font-face")
                             ;; (as Chrome: only the valid descriptors, in its form)
                             (mapcar (lambda (e) (list (first e) (second e) nil))
                                     (clairn/css:font-face-descriptor-entries declarations))
                             (declarations-to-entries declarations)))))))))))

(defun parse-one-rule (text sheet)
  "The rule of the CSS TEXT, to be put into SHEET."
  (let* ((url (clairn/css:stylesheet-url sheet))
         (parsed (let ((clairn/css:*base-url* url))
                   ;; (the url()s of the rule have the Referer of the sheet)
                   (clairn/css:parse-stylesheet
                    text :url url :referrer (clairn/css:stylesheet-referrer sheet))))
         (rules (clairn/css:stylesheet-rules parsed)))
    (unless (and rules (null (rest rules)))
      (dom-throw "SyntaxError" "Failed to parse the rule '~A'" text))
    (when (invalid-selector-rule-p (first rules))
      (dom-throw "SyntaxError" "Failed to parse the rule '~A'" text))
    (setf (gethash (first rules) (rule-owner-table)) sheet)
    (first rules)))

(defun insert-at (list item index)
  (when (or (< index 0) (> index (length list)))
    (dom-throw "IndexSizeError" "The index ~D is out of range" index))
  (append (subseq list 0 index) (list item) (nthcdr index list)))

(defun delete-at (list index)
  (when (or (< index 0) (>= index (length list)))
    (dom-throw "IndexSizeError" "The index ~D is out of range" index))
  (append (subseq list 0 index) (nthcdr (1+ index) list)))

(definterface "CSSRuleList"
    (:type function
     :get (lambda (object key)
            (if (integerp key)
                (let ((rule (nth key (funcall (host-object-data object)))))
                  (if rule (rule-wrapper rule) :absent))
                :absent))
     :own-keys (lambda (object)
                 (loop for i from 0 below (length (funcall (host-object-data object)))
                       collect i)))
  (:get "length" :num (f) (length (funcall f)))
  (:method "item" :any (f (index :int))
    (let ((rule (and (>= index 0) (nth index (funcall f)))))
      (if rule (rule-wrapper rule) :null))))

(defun rule-list-object (function)
  (make-host-object (wclass "CSSRuleList") function))

(definterface "StyleSheet" (:type clairn/css:stylesheet)
  (:get "type" :str (s) "text/css")
  (:get "href" :str (s)
    (let ((owner (clairn/css:stylesheet-owner s)))
      (and owner (string= (element-local-name owner) "link")
           (let ((url (clairn/css:stylesheet-url s)))
             (and url (if (stringp url) url (clairn/url:url-string url)))))))
  (:get "ownerNode" :node (s) (clairn/css:stylesheet-owner s))
  (:get "parentStyleSheet" :any (s) :null)
  (:get "title" :str (s)
    (let ((owner (clairn/css:stylesheet-owner s)))
      (and owner (get-attribute owner "title"))))
  (:get "media" :any (s)
    (call-helper "mediaList"
                 (js-string (strip-ascii-whitespace
                             (clairn/css:serialize-component-values
                              (clairn/css:stylesheet-media s))))))
  (:get "disabled" :bool (s) (clairn/css:stylesheet-disabled s))
  (:set "disabled" (s (v :bool))
    (setf (clairn/css:stylesheet-disabled s) v)
    (sheet-changed s)))

(defun sheet-insert-rule (sheet text index)
  (let ((rule (parse-one-rule text sheet)))
    (setf (clairn/css:stylesheet-rules sheet)
          (insert-at (sheet-rules sheet) rule index))
    (sheet-changed sheet)
    index))

(definterface "CSSStyleSheet"
    (:parent "StyleSheet" :type clairn/css:stylesheet
     :constructor (lambda (new-target args)
                    (let* ((options (arg args 0))
                           (sheet (clairn/css:make-stylesheet
                                   :url (document-base (window-document *window*))))
                           (o (instance-for new-target "CSSStyleSheet" sheet)))
                      (when (dict-bool options "disabled")
                        (setf (clairn/css:stylesheet-disabled sheet) t))
                      (setf (gethash sheet (sheet-table)) o))))
  (:get "cssRules" :any (s)
    (rule-list-object (lambda () (sheet-rules s))))
  (:get "rules" :any (s)
    (rule-list-object (lambda () (sheet-rules s))))
  (:get "ownerRule" :any (s) :null)
  (:method "insertRule" :num (s (text :str) &optional (index :int))
    (sheet-insert-rule s text index))
  (:method "deleteRule" :void (s (index :int))
    (setf (clairn/css:stylesheet-rules s) (delete-at (sheet-rules s) index))
    (sheet-changed s))
  (:method "addRule" :num (s (selector :str) (style :str) &optional index)
    (sheet-insert-rule s (format nil "~A { ~A }" selector style)
                       (if (eq index :undefined)
                           (length (sheet-rules s))
                           (int index)))
    -1)
  (:method "removeRule" :void (s &optional (index :int))
    (setf (clairn/css:stylesheet-rules s) (delete-at (sheet-rules s) index))
    (sheet-changed s))
  (:method "replaceSync" :void (s (text :str))
    (let ((parsed (let ((clairn/css:*base-url* (clairn/css:stylesheet-url s)))
                    (clairn/css:parse-stylesheet text :url (clairn/css:stylesheet-url s)))))
      (dolist (rule (clairn/css:stylesheet-rules parsed))
        (setf (gethash rule (rule-owner-table)) s))
      (setf (clairn/css:stylesheet-rules s) (clairn/css:stylesheet-rules parsed))
      (sheet-changed s)))
  (:method "replace" :any (s (text :str))
    (let ((parsed (let ((clairn/css:*base-url* (clairn/css:stylesheet-url s)))
                    (clairn/css:parse-stylesheet text :url (clairn/css:stylesheet-url s)))))
      (dolist (rule (clairn/css:stylesheet-rules parsed))
        (setf (gethash rule (rule-owner-table)) s))
      (setf (clairn/css:stylesheet-rules s) (clairn/css:stylesheet-rules parsed))
      (sheet-changed s)
      (resolved-promise %this))))

(definterface "CSSRule" (:type clairn/css:rule)
  (:const "STYLE_RULE" 1) (:const "CHARSET_RULE" 2) (:const "IMPORT_RULE" 3)
  (:const "MEDIA_RULE" 4) (:const "FONT_FACE_RULE" 5) (:const "PAGE_RULE" 6)
  (:const "KEYFRAMES_RULE" 7) (:const "KEYFRAME_RULE" 8) (:const "NAMESPACE_RULE" 10)
  (:const "SUPPORTS_RULE" 12)
  (:get "type" :num (r)
    (let ((iface (rule-interface r)))
      (cond ((string= iface "CSSStyleRule") 1)
            ((string= iface "CSSImportRule") 3)
            ((string= iface "CSSMediaRule") 4)
            ((string= iface "CSSFontFaceRule") 5)
            ((string= iface "CSSKeyframesRule") 7)
            ((string= iface "CSSKeyframeRule") 8)
            ((string= iface "CSSSupportsRule") 12)
            (t 0))))
  (:get "cssText" :str (r) (rule-css-text r))
  (:set "cssText" (r v) nil)
  (:get "parentStyleSheet" :any (r)
    (let ((sheet (rule-top-sheet r))) (if sheet (sheet-wrapper sheet) :null)))
  (:get "parentRule" :any (r)
    (let ((parent (clairn/css/syntax::rule-parent r))) (if parent (rule-wrapper parent) :null))))

(defmacro define-grouping-rule (name)
  `(definterface ,name (:parent "CSSRule" :type clairn/css:rule)
     (:get "cssRules" :any (r) (rule-list-object (lambda () (rule-child-rules r))))
     (:get "conditionText" :str (r)
       (if (clairn/css:at-rule-p r)
           (strip-ascii-whitespace
            (clairn/css:serialize-component-values (clairn/css:at-rule-prelude r)))
           ""))
     (:get "name" :str (r)
       (if (clairn/css:at-rule-p r)
           (strip-ascii-whitespace
            (clairn/css:serialize-component-values (clairn/css:at-rule-prelude r)))
           ""))
     (:get "media" :any (r)
       (call-helper "mediaList"
                    (js-string (if (clairn/css:at-rule-p r)
                                   (strip-ascii-whitespace
                                    (clairn/css:serialize-component-values
                                     (clairn/css:at-rule-prelude r)))
                                   ""))))
     (:method "insertRule" :num (r (text :str) &optional (index :int))
       (when (clairn/css:at-rule-p r)
         (let ((rule (parse-one-rule text (rule-top-sheet r))))
           (setf (clairn/css:at-rule-rules r) (insert-at (rule-child-rules r) rule index))
           (rule-changed r)))
       index)
     (:method "deleteRule" :void (r (index :int))
       (when (clairn/css:at-rule-p r)
         (setf (clairn/css:at-rule-rules r) (delete-at (rule-child-rules r) index))
         (rule-changed r)))))

(define-grouping-rule "CSSGroupingRule")
(define-grouping-rule "CSSMediaRule")
(define-grouping-rule "CSSSupportsRule")
(define-grouping-rule "CSSLayerBlockRule")
(define-grouping-rule "CSSContainerRule")

(defun keyframe-rule-matching (rule key)
  "The last keyframe of the @keyframes RULE whose selector is KEY, or NIL."
  (let ((percentages (clairn/css:keyframe-key-percentages
                      (clairn/css:component-values-from-string key))))
    (and percentages
         (find-if (lambda (r) (equal (mapcar #'float (clairn/css:keyframe-rule-percentages r))
                                     (mapcar #'float percentages)))
                  (clairn/css:keyframe-rules rule) :from-end t))))

(definterface "CSSKeyframesRule"
    (:parent "CSSRule" :type clairn/css:rule
     :get (lambda (object key)
            (if (integerp key)
                (let ((rule (and (>= key 0)
                                 (nth key (clairn/css:keyframe-rules (host-object-data object))))))
                  (if rule (rule-wrapper rule) :absent))
                :absent)))
  (:get "cssRules" :any (r) (rule-list-object (lambda () (clairn/css:keyframe-rules r))))
  (:get "length" :num (r) (length (clairn/css:keyframe-rules r)))
  (:get "name" :str (r) (or (clairn/css:keyframes-rule-name r) ""))
  (:set "name" (r (v :str))
    (let ((value (clairn/css/properties::single (clairn/css:component-values-from-string v))))
      ;; an identifier when the name is one, else a string
      (setf (clairn/css:at-rule-prelude r)
            (list (if (and (clairn/css:ident-p value) (string= (clairn/css:ident-name value) v))
                      value
                      (cons :string v)))))
    (rule-changed r))
  (:method "appendRule" :void (r (text :str))
    (let ((rule (clairn/css:parse-keyframe-rule text r)))
      (when rule
        (setf (gethash rule (rule-owner-table)) (rule-top-sheet r))
        (setf (clairn/css:at-rule-rules r) (append (clairn/css:keyframe-rules r) (list rule)))
        (rule-changed r))))
  (:method "deleteRule" :void (r (key :str))
    (let ((rule (keyframe-rule-matching r key)))
      (when rule
        (setf (clairn/css:at-rule-rules r) (remove rule (clairn/css:keyframe-rules r)))
        (rule-changed r))))
  (:method "findRule" :any (r (key :str))
    (let ((rule (keyframe-rule-matching r key)))
      (if rule (rule-wrapper rule) :null))))

(definterface "CSSKeyframeRule" (:parent "CSSRule" :type clairn/css:rule)
  (:get "keyText" :str (r) (clairn/css:keyframe-rule-key-text r))
  (:set "keyText" (r (v :str))
    (unless (clairn/css:set-keyframe-rule-key r v)
      (dom-throw "SyntaxError" "The key '~A' is invalid" v))
    (rule-changed r))
  (:get "style" :any (r)
    (or (getf (wdata :rule-styles) r)
        (setf (getf (wdata :rule-styles) r)
              (make-host-object (wclass "CSSStyleDeclaration")
                                (make-style-decl :kind :rule :owner r))))))

(definterface "CSSStyleRule" (:parent "CSSRule" :type clairn/css:rule)
  (:get "selectorText" :str (r) (rule-selector-text r))
  (:set "selectorText" (r (v :str)) nil)
  (:get "style" :any (r)
    (or (getf (wdata :rule-styles) r)
        (setf (getf (wdata :rule-styles) r)
              (make-host-object (wclass "CSSStyleDeclaration")
                                (make-style-decl :kind :rule :owner r)))))
  (:get "cssRules" :any (r) (rule-list-object (lambda () (rule-child-rules r))))
  (:get "styleMap" :any (r) (js-object)))

(definterface "CSSImportRule" (:parent "CSSRule" :type clairn/css:rule)
  (:get "href" :str (r) "")
  (:get "styleSheet" :any (r) :null))

(definterface "CSSFontFaceRule" (:parent "CSSRule" :type clairn/css:rule)
  (:get "style" :any (r) (js-object)))
