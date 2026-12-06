;;;; CSS values: lengths, percentages, calc(), colors, urls and images.
;;;;
;;;; Specified values are made by the parsers here from component values;
;;;; COMPUTE-VALUE turns them into computed values:
;;;;
;;;;   keyword            a Lisp keyword (:auto, :block ...)
;;;;   number             a real
;;;;   length             DIM (value, unit)        computed: a double-float, in px
;;;;   percentage         PCT
;;;;   calc()             CALC (an expression)     computed: a number, or a CALC
;;;;                                               whose lengths are px
;;;;   color              COLOR, or :currentcolor; LIGHT-DARK when it depends on
;;;;                      the color scheme (light-dark(), system colors), which
;;;;                      the cascade resolves with RESOLVE-SCHEME
;;;;   url                CSS-URL
;;;;   gradient           GRADIENT

(defpackage :clairn/css/values
  (:use :cl :clairn/util)
  (:import-from :clairn/url)
  (:import-from :clairn/css/syntax #:ident-p #:ident-name #:ident-is #:fn-p #:fn-name #:fn-args
                #:token-number-p #:token-percentage-p #:token-dimension-p #:strip-ws
                #:split-on-comma #:split-on-ws #:serialize-number #:serialize-component-values)
  (:export #:dim #:make-dim #:dim-p #:dim-value #:dim-unit #:pct #:make-pct #:pct-p #:pct-value
           #:calc #:make-calc #:calc-p #:calc-tree #:color #:make-color #:color-p #:color-r
           #:color-g #:color-b #:color-a #:*url-referrer* #:*device-pixel-ratio* #:css-url
           #:make-css-url #:css-url-p #:css-url-referrer #:css-url-string #:css-url-resolution
           #:gradient #:make-gradient #:gradient-p #:gradient-kind #:gradient-repeating
           #:gradient-args #:gradient-stops #:gradient-interpolation #:light-dark
           #:make-light-dark #:light-dark-p #:light-dark-light #:light-dark-dark #:resolve-scheme
           #:light-color #:+transparent+ #:+black+ #:+white+ #:color-equal #:*base-url*
           #:keyword-of #:value-keyword #:*angle-units* #:*time-units* #:dimension-value
           #:parse-length #:parse-length-percentage #:parse-number-value #:parse-integer-value
           #:math-function-p #:parse-calc #:*em* #:*rem* #:*vw* #:*vh* #:*container-size*
           #:*line-height-px* #:*font-metrics* #:*root-font-metrics* #:dim-px #:eval-calc-tree #:compute-length #:compute-value
           #:lp-auto-p #:resolve-lp #:resolve-lp-or-zero #:lp-definite-p #:*named-colors*
           #:clamp-byte #:parse-hex-color #:parse-color #:color-string #:resolve-css-url
           #:parse-url-value #:p-position #:parse-image #:format-px #:raw-string #:serialize-value))
(in-package :clairn/css/values)

(defstruct (dim (:constructor make-dim (value unit)))
  (value 0 :type real)
  (unit :px :type keyword))

(defstruct (pct (:constructor make-pct (value)))
  (value 0 :type real))

(defstruct (calc (:constructor make-calc (tree)))
  tree)

(defstruct (color (:constructor make-color (r g b &optional (a 1))))
  (r 0 :type (integer 0 255))
  (g 0 :type (integer 0 255))
  (b 0 :type (integer 0 255))
  (a 1 :type real))

(defvar *url-referrer* nil
  "The URL string of the style sheet whose url()s are being read, when it
was fetched (the Referer of their requests), or NIL (the document's).")

(defvar *device-pixel-ratio* 1d0
  "Device pixels per CSS px: the zoom of the page (Ctrl+plus), for the
resolution media features, devicePixelRatio and image-set().")

(defstruct (css-url (:constructor make-css-url (url &optional (referrer *url-referrer*))))
  (url "" :type string)
  (referrer nil)             ; the URL string of the style sheet it is from, or NIL
  ;; of an image-set(): its candidates, (URL-string . resolution in dppx)
  ;; sorted by resolution
  (set nil))

(defun css-url-candidate (url)
  "The candidate of an image-set() URL for *DEVICE-PIXEL-RATIO*, as Chrome
chooses: the lowest resolution that is enough, else the highest."
  (let ((set (css-url-set url)))
    (or (find-if (lambda (c) (>= (cdr c) *device-pixel-ratio*)) set)
        (lastcar set))))

(defun css-url-string (url)
  "The URL string of URL (of an image-set(): of its candidate for the
devicePixelRatio)."
  (let ((candidate (css-url-candidate url)))
    (if candidate (car candidate) (css-url-url url))))

(defun css-url-resolution (url)
  "Image px per CSS px of the image of URL (an image-set()'s x)."
  (let ((candidate (css-url-candidate url)))
    (if candidate (cdr candidate) 1d0)))

(defstruct gradient
  (kind :linear)             ; :linear :radial :conic
  (repeating nil)
  (prefixed nil)             ; true for -webkit-linear-gradient() and the like
  (args nil)                 ; direction / shape arguments (component values, parsed)
  (stops '())                ; list of (color . position or NIL); (:hint . position)
  (prelude nil)              ; the direction / shape as written (a string), or NIL
  ;; the color space the colors are mixed in and how hues go (space . hue
  ;; method): (:oklch . :shorter) ...; NIL: sRGB (all colors are legacy ones)
  (interpolation nil))

(defstruct (light-dark (:constructor make-light-dark (light dark)))
  light                      ; the value for a light color scheme
  dark)                      ; ... and for a dark one

(defun resolve-scheme (value dark)
  "VALUE with the LIGHT-DARK values in it replaced by their light or (DARK
true) dark side.  Shares the structure of VALUE when nothing is replaced."
  (cond ((light-dark-p value)
         (resolve-scheme (if dark (light-dark-dark value) (light-dark-light value)) dark))
        ((consp value)
         (let ((a (resolve-scheme (car value) dark))
               (d (resolve-scheme (cdr value) dark)))
           (if (and (eq a (car value)) (eq d (cdr value)))
               value
               (cons a d))))
        ((gradient-p value)
         (let ((stops (resolve-scheme (gradient-stops value) dark)))
           (if (eq stops (gradient-stops value))
               value
               (let ((copy (copy-gradient value)))
                 (setf (gradient-stops copy) stops)
                 copy))))
        (t value)))

(defun light-color (value)
  "The color VALUE for a light color scheme (outside the cascade)."
  (resolve-scheme value nil))

(defvar +transparent+ (make-color 0 0 0 0))
(defvar +black+ (make-color 0 0 0 1))
(defvar +white+ (make-color 255 255 255 1))

(defun color-equal (a b)
  (and (color-p a) (color-p b)
       (= (color-r a) (color-r b)) (= (color-g a) (color-g b))
       (= (color-b a) (color-b b)) (= (color-a a) (color-a b))))

(defvar *base-url* nil "The URL that relative url()s are resolved against.")

;;; ---- keywords

(defvar *keyword-cache* (make-hash-table :test 'equal))

(defun keyword-of (name)
  "The Lisp keyword for the CSS identifier NAME (ASCII case is ignored)."
  (or (gethash name *keyword-cache*)
      (setf (gethash name *keyword-cache*)
            (intern (string-upcase (ascii-downcase name)) :keyword))))

(defun value-keyword (value)
  "The keyword of the identifier token VALUE, or NIL."
  (and (ident-p value) (keyword-of (ident-name value))))

;;; ---- lengths

(defparameter *length-units*
  '(:px :em :rem :ex :ch :vw :vh :vmin :vmax :svw :svh :lvw :lvh :dvw :dvh
    :vi :vb :svi :svb :lvi :lvb :dvi :dvb :svmin :svmax :lvmin :lvmax :dvmin :dvmax
    :cm :mm :q :in :pt :pc :lh :rlh :cap :ic :rex :rch :rcap :ric
    :cqw :cqh :cqi :cqb :cqmin :cqmax))

(defparameter *angle-units* '(:deg :rad :grad :turn))
(defparameter *time-units* '(:s :ms))

(defun dimension-value (token)
  "A DIM for the dimension TOKEN (any unit), or NIL."
  (and (token-dimension-p token)
       (make-dim (cadr token) (keyword-of (cddr token)))))

(defun parse-length (value &optional (allow-negative t) quirk)
  "The specified length for the component VALUE: a DIM, 0, a CALC; or NIL.
QUIRK: a unitless number is px (presentational attributes, quirks mode)."
  (cond ((token-dimension-p value)
         (let ((unit (keyword-of (cddr value))))
           (and (member unit *length-units*)
                (or allow-negative (>= (cadr value) 0))
                (if (eq unit :px)
                    (coerce (cadr value) 'double-float)
                    (make-dim (cadr value) unit)))))
        ((token-number-p value)
         (cond ((zerop (cdr value)) 0d0)
               ((and quirk (or allow-negative (>= (cdr value) 0)))
                (coerce (cdr value) 'double-float))
               (t nil)))
        ((and (fn-p value) (math-function-p (fn-name value)))
         (let ((calc (parse-calc value)))
           (and calc (calc-type-ok-p calc :length) calc)))
        (t nil)))

(defun parse-length-percentage (value &optional (allow-negative t) quirk)
  (cond ((token-percentage-p value)
         (and (or allow-negative (>= (cdr value) 0))
              (make-pct (cdr value))))
        ((and (fn-p value) (math-function-p (fn-name value)))
         (parse-calc value))
        (t (parse-length value allow-negative quirk))))

(defun parse-number-value (value &optional (allow-negative t))
  (cond ((token-number-p value)
         (and (or allow-negative (>= (cdr value) 0)) (cdr value)))
        ((and (fn-p value) (math-function-p (fn-name value)))
         (let ((calc (parse-calc value)))
           (and calc (calc-type-ok-p calc :number) calc)))
        (t nil)))

(defun parse-integer-value (value)
  (cond ((and (token-number-p value) (integerp (cdr value))) (cdr value))
        ((and (fn-p value) (math-function-p (fn-name value)))
         (let ((calc (parse-calc value)))
           (and calc (calc-type-ok-p calc :number) calc)))
        (t nil)))

;;; ---- calc()

(defun math-function-p (name)
  (member name '("calc" "min" "max" "clamp" "-webkit-calc" "round" "mod" "rem" "abs"
                 "sign" "sqrt" "pow" "hypot" "sin" "cos" "tan" "exp" "log")
          :test #'string=))

(defun parse-calc (value)
  "A CALC for the math function VALUE, or NIL when malformed."
  (let ((tree (parse-calc-function value)))
    (and tree (make-calc tree))))

(defun parse-calc-function (value)
  (let ((name (fn-name value)))
    (cond ((or (string= name "calc") (string= name "-webkit-calc"))
           (parse-calc-sum (split-calc-tokens (fn-args value))))
          (t
           (let ((args (mapcar (lambda (part) (parse-calc-sum (split-calc-tokens part)))
                               (split-on-comma (fn-args value)))))
             (and (notany #'null args)
                  (cond ((string= name "min") (cons :min args))
                        ((string= name "max") (cons :max args))
                        ((and (string= name "clamp") (= (length args) 3))
                         (list :max (first args) (list :min (second args) (third args))))
                        ((and (string= name "abs") (= (length args) 1)) (cons :abs args))
                        ((and (string= name "sign") (= (length args) 1)) (cons :sign args))
                        ((and (string= name "round") (<= 1 (length args) 2))
                         (cons :round args))
                        ((and (string= name "sqrt") (= (length args) 1)) (cons :sqrt args))
                        ((and (string= name "pow") (= (length args) 2)) (cons :pow args))
                        ((and (member name '("mod" "rem") :test #'string=)
                              (= (length args) 2))
                         (cons :mod args))
                        (t nil))))))))

(defun split-calc-tokens (values)
  "The component values of a calc() sum, with whitespace kept only as the
:ws that must surround + and -."
  (strip-ws values))

(defun parse-calc-sum (values)
  "Parse  product [ws (+|-) ws product]*  ; a tree or NIL."
  (let ((terms '()) (current '()) (ops '()))
    ;; split at  ws (+|-) ws
    (loop while values
          do (let ((v (pop values)))
               (cond ((and (eq v :ws) (member (first values) '(#\+ #\-))
                           (eq (second values) :ws))
                      (push (nreverse current) terms)
                      (setf current '())
                      (push (pop values) ops)
                      (pop values))
                     (t (push v current)))))
    (push (nreverse current) terms)
    (setf terms (nreverse terms) ops (nreverse ops))
    (let ((tree (parse-calc-product (first terms))))
      (unless tree (return-from parse-calc-sum nil))
      (loop for term in (rest terms)
            for op in ops
            do (let ((rhs (parse-calc-product term)))
                 (unless rhs (return-from parse-calc-sum nil))
                 (setf tree (list (if (eql op #\+) :+ :-) tree rhs))))
      tree)))

(defun parse-calc-product (values)
  (let ((values (split-on-ws values)) (tree nil) (op nil))
    (when (null values) (return-from parse-calc-product nil))
    (loop
      (let* ((v (pop values))
             (leaf (parse-calc-leaf v)))
        (unless leaf (return-from parse-calc-product nil))
        (setf tree (cond ((null tree) leaf)
                         ((eql op #\*) (list :* tree leaf))
                         (t (list :/ tree leaf)))))
      (when (null values) (return tree))
      (setf op (pop values))
      (unless (and (member op '(#\* #\/)) values)
        (return-from parse-calc-product nil)))))

(defun parse-calc-leaf (value)
  (cond ((token-number-p value) (cdr value))
        ((token-percentage-p value) (make-pct (cdr value)))
        ((token-dimension-p value)
         (let ((unit (keyword-of (cddr value))))
           (cond ((member unit *length-units*) (make-dim (cadr value) unit))
                 ((member unit *angle-units*) (make-dim (cadr value) unit))
                 ((member unit *time-units*) (make-dim (cadr value) unit))
                 (t nil))))
        ((and (consp value) (eq (car value) :block) (eql (cadr value) #\())
         (parse-calc-sum (strip-ws (cddr value))))
        ((and (fn-p value) (math-function-p (fn-name value)))
         (parse-calc-function value))
        ((ident-is value "pi") pi)
        ((ident-is value "e") (exp 1d0))
        ((ident-is value "infinity") 1d300)
        (t nil)))

(defun calc-tree-has (tree predicate)
  (cond ((consp tree) (some (lambda (x) (calc-tree-has x predicate)) (rest tree)))
        (t (funcall predicate tree))))

(defun calc-type-ok-p (calc type)
  "A loose check that the CALC can produce TYPE (:length or :number)."
  (let ((tree (calc-tree calc)))
    (ecase type
      (:length (not (calc-tree-has tree (lambda (x)
                                         (and (dim-p x)
                                              (not (member (dim-unit x) *length-units*)))))))
      (:number (not (calc-tree-has tree (lambda (x) (or (dim-p x) (pct-p x)))))))))

;;; Context of the element whose values are computed.

(defvar *em* 16d0 "The font size that em refers to, in px.")
(defvar *rem* 16d0 "The root element's font size, in px.")
(defvar *vw* 1280d0 "The viewport's width, in px.")
(defvar *vh* 720d0 "The viewport's height, in px.")
(defvar *container-size* nil
  "NIL, or a function of :width, :height, :inline or :block (the axes of
the container's writing mode) that returns the size in px of
the query container that the cq units of the element being computed refer
to (NIL when there is none: they then refer to the viewport).")

(defun cq-size (axis)
  (or (and *container-size* (funcall *container-size* axis))
      (if (member axis '(:width :inline)) *vw* *vh*)))

(defvar *line-height-px* 19.2d0
  "What the lh unit refers to: px, or a function that returns them (called
only when the unit is used).")

(defvar *font-metrics* nil
  "NIL, or a function of :ch or :ex that returns, in px, the advance of
\"0\" or the x-height of the element's first available font (NIL when the
platform cannot tell): what the ch and ex units refer to (0.5em without
it).  Called only when the units are used.")

(defvar *root-font-metrics* nil
  "As *FONT-METRICS*, of the root element (the rch and rex units).")

(defun font-metric (metrics which em)
  "The px of WHICH (:ch or :ex) by the function METRICS, or half of EM."
  (let ((px (and metrics (funcall metrics which))))
    (if (and (realp px) (plusp px))
        (coerce px 'double-float)
        (* 0.5d0 em))))

(defun dim-to-px (value unit)
  "VALUE in the length UNIT as px (a double-float)."
  (let ((v (coerce value 'double-float)))
    (ecase unit
      (:px v)
      (:em (* v *em*))
      (:rem (* v *rem*))
      (:ex (* v (font-metric *font-metrics* :ex *em*)))
      (:rex (* v (font-metric *root-font-metrics* :ex *rem*)))
      (:ch (* v (font-metric *font-metrics* :ch *em*)))
      (:rch (* v (font-metric *root-font-metrics* :ch *rem*)))
      ((:cap :rcap) (* v 0.7d0 (if (eq unit :cap) *em* *rem*)))
      ((:ic :ric) (* v (if (eq unit :ic) *em* *rem*)))
      ((:lh) (* v (if (functionp *line-height-px*)
                      (funcall *line-height-px*)
                      *line-height-px*)))
      ((:rlh) (* v 1.2d0 *rem*))
      ((:vw :svw :lvw :dvw :vi :svi :lvi :dvi) (* v *vw* 0.01d0))
      ((:vh :svh :lvh :dvh :vb :svb :lvb :dvb) (* v *vh* 0.01d0))
      ((:vmin :svmin :lvmin :dvmin) (* v (min *vw* *vh*) 0.01d0))
      ((:vmax :svmax :lvmax :dvmax) (* v (max *vw* *vh*) 0.01d0))
      (:cqw (* v (cq-size :width) 0.01d0))
      (:cqh (* v (cq-size :height) 0.01d0))
      (:cqi (* v (cq-size :inline) 0.01d0))
      (:cqb (* v (cq-size :block) 0.01d0))
      (:cqmin (* v (min (cq-size :width) (cq-size :height)) 0.01d0))
      (:cqmax (* v (max (cq-size :width) (cq-size :height)) 0.01d0))
      (:cm (* v (/ 96d0 2.54d0)))
      (:mm (* v (/ 96d0 25.4d0)))
      (:q (* v (/ 96d0 101.6d0)))
      (:in (* v 96d0))
      (:pt (* v (/ 96d0 72d0)))
      (:pc (* v 16d0)))))

(defun dim-px (dim)
  "The DIM as px, or its plain number for angle and time units (deg, s)."
  (let ((unit (dim-unit dim)) (v (coerce (dim-value dim) 'double-float)))
    (case unit
      (:deg v)
      (:rad (* v (/ 180d0 pi)))
      (:grad (* v 0.9d0))
      (:turn (* v 360d0))
      (:s v)
      (:ms (/ v 1000d0))
      (t (dim-to-px v unit)))))

(defun eval-calc-tree (tree basis)
  "The value of TREE with percentages resolved against BASIS (px); when
BASIS is NIL and a percentage is met, returns NIL."
  (labels ((ev (x)
             (cond ((realp x) (coerce x 'double-float))
                   ((dim-p x) (dim-px x))
                   ((pct-p x)
                    (if basis
                        (* (pct-value x) 0.01d0 basis)
                        (return-from eval-calc-tree nil)))
                   ((consp x)
                    (ecase (car x)
                      (:+ (+ (ev (second x)) (ev (third x))))
                      (:- (- (ev (second x)) (ev (third x))))
                      (:* (* (ev (second x)) (ev (third x))))
                      (:/ (let ((d (ev (third x))))
                            (if (zerop d) 0d0 (/ (ev (second x)) d))))
                      (:min (reduce #'min (mapcar #'ev (rest x))))
                      (:max (reduce #'max (mapcar #'ev (rest x))))
                      (:abs (abs (ev (second x))))
                      (:sign (let ((v (ev (second x))))
                               (cond ((plusp v) 1d0) ((minusp v) -1d0) (t 0d0))))
                      (:round (let ((v (ev (second x)))
                                    (step (if (third x) (ev (third x)) 1d0)))
                                (if (zerop step) v (* step (fround (/ v step))))))
                      (:sqrt (let ((v (ev (second x)))) (if (minusp v) 0d0 (sqrt v))))
                      (:pow (let ((a (ev (second x))) (b (ev (third x))))
                              (if (and (minusp a) (/= b (ffloor b))) 0d0 (expt a b))))
                      (:mod (let ((d (ev (third x))))
                              (if (zerop d) 0d0 (mod (ev (second x)) d))))))
                   (t 0d0))))
    (ev tree)))

(defun compute-calc (calc)
  "The computed value of CALC: a number when it has no percentage,
otherwise a CALC whose lengths are in px."
  (let ((tree (calc-tree calc)))
    (or (eval-calc-tree tree nil)
        (labels ((walk (x)
                   (cond ((dim-p x) (dim-px x))
                         ((consp x) (cons (car x) (mapcar #'walk (rest x))))
                         (t x))))
          (make-calc (walk tree))))))

(defun compute-length (value)
  "The computed value of a specified length or percentage."
  (cond ((dim-p value) (dim-px value))
        ((calc-p value) (compute-calc value))
        (t value)))

(defun compute-value (value)
  "The computed value of the specified VALUE: lengths become px, calc()
is reduced; lists are computed element by element."
  (cond ((dim-p value) (dim-px value))
        ((calc-p value) (compute-calc value))
        ((consp value)
         (if (or (dim-p (car value)) (calc-p (car value)) (consp (car value))
                 (dim-p (cdr value)) (calc-p (cdr value)) (consp (cdr value)))
             (cons (compute-value (car value)) (compute-value (cdr value)))
             value))
        (t value)))

;;; ---- used values

(declaim (inline lp-auto-p))
(defun lp-auto-p (value) (eq value :auto))

(defun resolve-lp (value basis &optional default)
  "The used px of the computed length-percentage VALUE against BASIS (px,
or NIL when the basis is indefinite).  DEFAULT for keywords (auto, none)
and for percentages of an indefinite basis."
  (cond ((floatp value) value)
        ((realp value) (coerce value 'double-float))
        ((pct-p value)
         (if basis (* (pct-value value) 0.01d0 basis) default))
        ((calc-p value)
         (or (eval-calc-tree (calc-tree value) basis) default))
        (t default)))

(defun resolve-lp-or-zero (value basis)
  (resolve-lp value (or basis 0d0) 0d0))

(defun lp-definite-p (value basis)
  "True when VALUE is a length, or a percentage of a definite BASIS."
  (or (realp value)
      (and basis (or (pct-p value) (calc-p value)))))

;;; ---- colors

(defparameter *named-colors*
  (let ((table (make-hash-table :test 'equal))
        (data *css-color-keyword-data*))
    (let ((words (split-ascii-whitespace data)))
      (loop for (name hex) on words by #'cddr
            do (let ((n (parse-integer hex :radix 16)))
                 (setf (gethash name table)
                       (make-color (ldb (byte 8 16) n) (ldb (byte 8 8) n) (ldb (byte 8 0) n))))))
    ;; system colors: (name light dark) as Chrome has them; a pair is a
    ;; LIGHT-DARK, resolved with the color scheme of the element
    (flet ((c (spec) (if (fourth spec)
                         (make-color (first spec) (second spec) (third spec) (fourth spec))
                         (make-color (first spec) (second spec) (third spec)))))
      (loop for (name light dark)
              in '(("canvas" (255 255 255) (18 18 18)) ("canvastext" (0 0 0) (255 255 255))
                   ("linktext" (0 0 238) (158 158 255)) ("visitedtext" (85 26 139) (208 173 240))
                   ("activetext" (255 0 0)) ("buttonface" (239 239 239) (107 107 107))
                   ("buttontext" (0 0 0) (255 255 255)) ("buttonborder" (0 0 0) (255 255 255))
                   ("field" (255 255 255) (59 59 59)) ("fieldtext" (0 0 0) (255 255 255))
                   ("highlight" (0 65 198 0.8)) ("highlighttext" (255 255 255))
                   ("selecteditem" (25 103 210) (153 200 255))
                   ("selecteditemtext" (255 255 255) (59 59 59))
                   ("mark" (255 255 0)) ("marktext" (0 0 0))
                   ("graytext" (128 128 128)) ("accentcolor" (0 117 255))
                   ("accentcolortext" (255 255 255))
                   ("window" (255 255 255) (18 18 18)) ("windowtext" (0 0 0) (255 255 255))
                   ("menu" (255 255 255) (18 18 18)) ("menutext" (0 0 0) (255 255 255))
                   ("threedface" (239 239 239) (107 107 107))
                   ("buttonhighlight" (239 239 239) (107 107 107))
                   ("buttonshadow" (239 239 239) (107 107 107))
                   ("infobackground" (255 255 255) (18 18 18))
                   ("infotext" (0 0 0) (255 255 255)) ("activeborder" (0 0 0) (255 255 255))
                   ("inactiveborder" (0 0 0) (255 255 255))
                   ("windowframe" (0 0 0) (255 255 255))
                   ("scrollbar" (255 255 255) (18 18 18)) ("background" (255 255 255) (18 18 18))
                   ("activecaption" (255 255 255) (18 18 18))
                   ("captiontext" (0 0 0) (255 255 255))
                   ("-webkit-link" (0 0 238) (158 158 255))
                   ("-webkit-activelink" (255 0 0) (255 158 158))
                   ("-webkit-focus-ring-color" (16 16 16)))
            do (setf (gethash name table)
                     (if dark (make-light-dark (c light) (c dark)) (c light)))))
    table))

(defun clamp-byte (x)
  (let ((v (round x)))
    (max 0 (min 255 v))))

(defun parse-hex-color (hex)
  (let ((n (length hex)))
    (and (every #'ascii-hex-digit-p hex)
         (flet ((h (i) (hex-digit-value (char hex i))))
           (case n
             (3 (make-color (* 17 (h 0)) (* 17 (h 1)) (* 17 (h 2))))
             (4 (make-color (* 17 (h 0)) (* 17 (h 1)) (* 17 (h 2)) (/ (* 17 (h 3)) 255d0)))
             (6 (make-color (+ (* 16 (h 0)) (h 1)) (+ (* 16 (h 2)) (h 3))
                            (+ (* 16 (h 4)) (h 5))))
             (8 (make-color (+ (* 16 (h 0)) (h 1)) (+ (* 16 (h 2)) (h 3))
                            (+ (* 16 (h 4)) (h 5))
                            (/ (+ (* 16 (h 6)) (h 7)) 255d0)))
             (t nil))))))

(defun hsl-to-rgb (h s l)
  "H in degrees, S and L in 0..1; three values in 0..1."
  (let ((h (mod h 360d0))
        (a (* s (min l (- 1 l)))))
    (flet ((f (n)
             (let ((k (mod (+ n (/ h 30d0)) 12d0)))
               (- l (* a (max -1d0 (min (- k 3) (- 9 k) 1d0)))))))
      (values (f 0) (f 8) (f 4)))))

(defun linear-to-srgb (x)
  (if (<= x 0.0031308d0)
      (* 12.92d0 x)
      (- (* 1.055d0 (expt x (/ 1 2.4d0))) 0.055d0)))

(defun srgb-to-linear (x)
  (if (<= x 0.04045d0)
      (/ x 12.92d0)
      (expt (/ (+ x 0.055d0) 1.055d0) 2.4d0)))

(defun oklab-to-rgb (l a b)
  (let* ((l_ (+ l (* 0.3963377774d0 a) (* 0.2158037573d0 b)))
         (m_ (+ l (* -0.1055613458d0 a) (* -0.0638541728d0 b)))
         (s_ (+ l (* -0.0894841775d0 a) (* -1.2914855480d0 b)))
         (l3 (* l_ l_ l_)) (m3 (* m_ m_ m_)) (s3 (* s_ s_ s_)))
    (values (linear-to-srgb (max 0d0 (+ (* 4.0767416621d0 l3) (* -3.3077115913d0 m3)
                                        (* 0.2309699292d0 s3))))
            (linear-to-srgb (max 0d0 (+ (* -1.2684380046d0 l3) (* 2.6097574011d0 m3)
                                        (* -0.3413193965d0 s3))))
            (linear-to-srgb (max 0d0 (+ (* -0.0041960863d0 l3) (* -0.7034186147d0 m3)
                                        (* 1.7076147010d0 s3)))))))

(defun lab-to-rgb (l a b)
  ;; CIE Lab (D50) -> XYZ D50 -> XYZ D65 -> linear sRGB
  (let* ((fy (/ (+ l 16d0) 116d0))
         (fx (+ fy (/ a 500d0)))
         (fz (- fy (/ b 200d0)))
         (e (/ 216d0 24389d0)) (k (/ 24389d0 27d0)))
    (flet ((finv (f) (let ((f3 (* f f f))) (if (> f3 e) f3 (/ (- (* 116 f) 16) k)))))
      (let* ((x (* 0.96422d0 (finv fx)))
             (y (if (> l (* k e)) (expt fy 3) (/ l k)))
             (z (* 0.82521d0 (finv fz)))
             ;; Bradford D50 -> D65
             (x65 (+ (* 0.9554734527042182d0 x) (* -0.023098536874261423d0 y)
                     (* 0.0632593086610217d0 z)))
             (y65 (+ (* -0.028369706963208136d0 x) (* 1.0099954580058226d0 y)
                     (* 0.021041398966943008d0 z)))
             (z65 (+ (* 0.012314001688319899d0 x) (* -0.020507696433477912d0 y)
                     (* 1.3303659366080753d0 z))))
        (values (linear-to-srgb (max 0d0 (+ (* 3.2409699419045226d0 x65)
                                            (* -1.537383177570094d0 y65)
                                            (* -0.4986107602930034d0 z65))))
                (linear-to-srgb (max 0d0 (+ (* -0.9692436362808796d0 x65)
                                            (* 1.8759675015077202d0 y65)
                                            (* 0.04155505740717559d0 z65))))
                (linear-to-srgb (max 0d0 (+ (* 0.05563007969699366d0 x65)
                                            (* -0.20397695888897652d0 y65)
                                            (* 1.0569715142428786d0 z65)))))))))

(defun color-from-unit-rgb (r g b a)
  (make-color (clamp-byte (* 255 r)) (clamp-byte (* 255 g)) (clamp-byte (* 255 b))
              (max 0 (min 1 a))))

(defun color-function-args (args)
  "Split the arguments of a color function into components and alpha.
Handles both  a, b, c[, alpha]  and  a b c [/ alpha]."
  (let ((args (strip-ws args)))
    (if (find #\, args)
        (let ((parts (mapcar #'first (split-on-comma args))))
          (values (subseq parts 0 (min 3 (length parts))) (fourth parts)))
        (let* ((slash (position #\/ args))
               (main (split-on-ws (if slash (subseq args 0 slash) args)))
               (alpha (and slash (first (split-on-ws (nthcdr (1+ slash) args))))))
          (values main alpha)))))

(defun numeric-arg (value)
  "Number, percentage or angle of a color component: (values kind number)."
  (cond ((token-number-p value) (values :number (cdr value)))
        ((token-percentage-p value) (values :percent (cdr value)))
        ((token-dimension-p value)
         (let ((unit (keyword-of (cddr value))))
           (and (member unit *angle-units*)
                (values :angle (dim-px (make-dim (cadr value) unit))))))
        ((ident-is value "none") (values :number 0))
        ((and (fn-p value) (math-function-p (fn-name value)))
         (let ((calc (parse-calc value)))
           (and calc
                (let ((v (eval-calc-tree (calc-tree calc) 100d0)))
                  (and v (values (if (calc-tree-has (calc-tree calc) #'pct-p) :percent :number)
                                 v))))))
        (t nil)))

(defun alpha-arg (value)
  (if (null value)
      1
      (multiple-value-bind (kind n) (numeric-arg value)
        (case kind
          (:number (max 0 (min 1 n)))
          (:percent (max 0 (min 1 (/ n 100d0))))
          (t nil)))))

(defun parse-color-function (name args)
  (multiple-value-bind (parts alpha-value) (color-function-args args)
    (let ((alpha (alpha-arg alpha-value)))
      (unless alpha (return-from parse-color-function nil))
      (flet ((component (value number-scale percent-scale)
               (multiple-value-bind (kind n) (numeric-arg value)
                 (case kind
                   (:number (* n number-scale))
                   (:percent (* n percent-scale))
                   (:angle n)
                   (t (return-from parse-color-function nil))))))
        (cond
          ((member name '("rgb" "rgba") :test #'string=)
           (unless (= (length parts) 3) (return-from parse-color-function nil))
           (make-color (clamp-byte (component (first parts) 1 2.55d0))
                       (clamp-byte (component (second parts) 1 2.55d0))
                       (clamp-byte (component (third parts) 1 2.55d0))
                       alpha))
          ((member name '("hsl" "hsla") :test #'string=)
           (unless (= (length parts) 3) (return-from parse-color-function nil))
           (multiple-value-bind (r g b)
               (hsl-to-rgb (coerce (component (first parts) 1 1) 'double-float)
                           (max 0d0 (min 1d0 (component (second parts) 0.01d0 0.01d0)))
                           (max 0d0 (min 1d0 (component (third parts) 0.01d0 0.01d0))))
             (color-from-unit-rgb r g b alpha)))
          ((string= name "hwb")
           (unless (= (length parts) 3) (return-from parse-color-function nil))
           (let ((w (component (second parts) 0.01d0 0.01d0))
                 (bl (component (third parts) 0.01d0 0.01d0)))
             (when (> (+ w bl) 1) (let ((sum (+ w bl))) (setf w (/ w sum) bl (/ bl sum))))
             (multiple-value-bind (r g b)
                 (hsl-to-rgb (coerce (component (first parts) 1 1) 'double-float) 1d0 0.5d0)
               (flet ((f (x) (+ (* x (- 1 w bl)) w)))
                 (color-from-unit-rgb (f r) (f g) (f b) alpha)))))
          ((string= name "oklab")
           (unless (= (length parts) 3) (return-from parse-color-function nil))
           (multiple-value-bind (r g b)
               (oklab-to-rgb (component (first parts) 1d0 0.01d0)
                             (component (second parts) 1d0 0.004d0)
                             (component (third parts) 1d0 0.004d0))
             (color-from-unit-rgb r g b alpha)))
          ((string= name "oklch")
           (unless (= (length parts) 3) (return-from parse-color-function nil))
           (let ((c (component (second parts) 1d0 0.004d0))
                 (h (* (component (third parts) 1d0 1d0) (/ pi 180d0))))
             (multiple-value-bind (r g b)
                 (oklab-to-rgb (component (first parts) 1d0 0.01d0) (* c (cos h)) (* c (sin h)))
               (color-from-unit-rgb r g b alpha))))
          ((string= name "lab")
           (unless (= (length parts) 3) (return-from parse-color-function nil))
           (multiple-value-bind (r g b)
               (lab-to-rgb (component (first parts) 1d0 1d0)
                           (component (second parts) 1d0 1.25d0)
                           (component (third parts) 1d0 1.25d0))
             (color-from-unit-rgb r g b alpha)))
          ((string= name "lch")
           (unless (= (length parts) 3) (return-from parse-color-function nil))
           (let ((c (component (second parts) 1d0 1.5d0))
                 (h (* (component (third parts) 1d0 1d0) (/ pi 180d0))))
             (multiple-value-bind (r g b)
                 (lab-to-rgb (component (first parts) 1d0 1d0) (* c (cos h)) (* c (sin h)))
               (color-from-unit-rgb r g b alpha))))
          ((string= name "color")
           ;; color(srgb r g b / a) and friends: treat every space as sRGB
           (let ((space (first parts)) (rest (rest parts)))
             (unless (and (ident-p space) (= (length rest) 3))
               (return-from parse-color-function nil))
             (let ((r (component (first rest) 1d0 0.01d0))
                   (g (component (second rest) 1d0 0.01d0))
                   (b (component (third rest) 1d0 0.01d0)))
               (if (ident-is space "srgb-linear")
                   (color-from-unit-rgb (linear-to-srgb (max 0d0 r)) (linear-to-srgb (max 0d0 g))
                                        (linear-to-srgb (max 0d0 b)) alpha)
                   (color-from-unit-rgb r g b alpha)))))
          (t nil))))))

(defun mix-colors (c1 p1 c2 p2)
  "The colors C1 and C2 mixed in sRGB with the proportions P1 and P2 (0..1, or NIL)."
  (cond ((and p1 p2))
        (p1 (setf p2 (- 1 p1)))
        (p2 (setf p1 (- 1 p2)))
        (t (setf p1 0.5d0 p2 0.5d0)))
  (let ((sum (+ p1 p2)))
    (when (<= sum 0) (return-from mix-colors nil))
    (let* ((w1 (/ p1 sum)) (w2 (/ p2 sum))
           (a1 (* (color-a c1) w1)) (a2 (* (color-a c2) w2))
           (a (+ a1 a2)))
      (if (<= a 0)
          +transparent+
          (flet ((mix (x y) (clamp-byte (/ (+ (* x a1) (* y a2)) a))))
            (make-color (mix (color-r c1) (color-r c2))
                        (mix (color-g c1) (color-g c2))
                        (mix (color-b c1) (color-b c2))
                        (* a (min 1 sum))))))))

(defun parse-color-mix (args)
  "color-mix(in space, color [p%], color [p%]), mixed in sRGB."
  (let ((parts (split-on-comma args)))
    (when (= (length parts) 3)
      (flet ((item (part)
               (let* ((values (split-on-ws part))
                      (p (find-if #'token-percentage-p values))
                      (c (find-if-not #'token-percentage-p values)))
                 (values (and c (parse-color c)) (and p (/ (cdr p) 100d0))))))
        (multiple-value-bind (c1 p1) (item (second parts))
          (multiple-value-bind (c2 p2) (item (third parts))
            (flet ((mix (a b)
                     (and (color-p a) (color-p b) (mix-colors a p1 b p2))))
              (if (or (light-dark-p c1) (light-dark-p c2))
                  ;; a mix for each scheme
                  (let ((light (mix (resolve-scheme c1 nil) (resolve-scheme c2 nil)))
                        (dark (mix (resolve-scheme c1 t) (resolve-scheme c2 t))))
                    (and light dark (make-light-dark light dark)))
                  (mix c1 c2)))))))))

(defun parse-color (value &optional quirk)
  "The color of the component VALUE: a COLOR, :currentcolor, or NIL.
QUIRK: accept hex colors without # (quirks mode)."
  (cond ((ident-p value)
         (let ((name (ascii-downcase (ident-name value))))
           (cond ((string= name "transparent") +transparent+)
                 ((string= name "currentcolor") :currentcolor)
                 ((gethash name *named-colors*))
                 ((and quirk (member (length name) '(3 6))) (parse-hex-color name))
                 (t nil))))
        ((and (consp value) (member (car value) '(:hash :id)))
         (parse-hex-color (cdr value)))
        ((fn-p value)
         (let ((name (fn-name value)))
           (cond ((string= name "color-mix") (parse-color-mix (fn-args value)))
                 ((string= name "light-dark")
                  (let ((parts (split-on-comma (fn-args value))))
                    (and (= (length parts) 2) (= (length (first parts)) 1)
                         (= (length (second parts)) 1)
                         (let ((light (parse-color (first (first parts))))
                               (dark (parse-color (first (second parts)))))
                           (and light dark
                                (if (equalp light dark)
                                    light
                                    (make-light-dark light dark)))))))
                 (t (parse-color-function name (fn-args value))))))
        ((and quirk (or (token-number-p value) (token-dimension-p value)))
         (let ((text (serialize-component-values (list value))))
           (and (member (length text) '(3 6)) (parse-hex-color text))))
        (t nil)))

(defun format-alpha (a)
  (let* ((rounded (/ (round (* a 100)) 100))
         (text (format nil "~,2F" rounded)))
    (setf text (string-right-trim "0" text))
    (when (char= (char text (1- (length text))) #\.) (setf text (subseq text 0 (1- (length text)))))
    (when (char= (char text 0) #\.) (setf text (concat "0" text)))
    (if (string= text "") "0" text)))

(defun color-string (color)
  "The serialization that getComputedStyle gives: rgb(r, g, b) or rgba()."
  (cond ((eq color :currentcolor) "currentcolor")
        ((>= (color-a color) 1)
         (format nil "rgb(~D, ~D, ~D)" (color-r color) (color-g color) (color-b color)))
        (t (format nil "rgba(~D, ~D, ~D, ~A)" (color-r color) (color-g color) (color-b color)
                   (format-alpha (color-a color))))))

;;; ---- urls and images

(defun resolve-css-url (string)
  "STRING as a CSS-URL, resolved against *BASE-URL*; a fragment alone
\(url(#id): an element of the document) is kept as it is."
  (let ((url (and *base-url* (not (string-prefix-p "#" string))
                  (clairn/url:parse-url string *base-url*))))
    (make-css-url (if url (clairn/url:url-string url) string))))

(defun parse-url-value (value)
  (cond ((and (consp value) (eq (car value) :url)) (resolve-css-url (cdr value)))
        ((and (fn-p value) (string= (fn-name value) "url"))
         (let ((arg (first (strip-ws (fn-args value)))))
           (and (consp arg) (eq (car arg) :string) (resolve-css-url (cdr arg)))))
        (t nil)))

(defparameter *gradient-color-spaces*
  '(:srgb :srgb-linear :display-p3 :a98-rgb :prophoto-rgb :rec2020 :lab :oklab
    :xyz :xyz-d50 :xyz-d65 :hsl :hwb :lch :oklch)
  "The color spaces a gradient's colors can be mixed in (`in oklch').")

(defun parse-color-interpolation (values)
  "The <color-interpolation-method> in VALUES (the first part of a
gradient): (values interpolation rest), INTERPOLATION (space . hue method)
or NIL when there is none, REST the VALUES without it.  :invalid when it
is not one."
  (let ((at (position-if (lambda (v) (ident-is v "in")) values)))
    (if (null at)
        (values nil values)
        (let* ((space (let ((k (value-keyword (nth (1+ at) values))))
                        (and (member k *gradient-color-spaces*) k)))
               (polar (member space '(:hsl :hwb :lch :oklch)))
               (hue (and polar (ident-is (nth (+ at 3) values) "hue")
                         (let ((k (value-keyword (nth (+ at 2) values))))
                           (and (member k '(:shorter :longer :increasing :decreasing)) k))))
               (end (+ at (if hue 4 2))))
          (if (or (null space)
                  ;; (one method, before or after the direction)
                  (find-if (lambda (v) (ident-is v "in")) values :start end))
              (values :invalid nil)
              (values (cons (if (eq space :xyz-d65) :xyz space) (or hue :shorter))
                      (append (subseq values 0 at) (nthcdr end values))))))))

(defun legacy-color-value-p (value)
  "True when the color VALUE (a component value) is written in a legacy
syntax (a name, a hex color, rgb(), hsl(), hwb()): gradients of those
colors mix them in sRGB."
  (or (not (fn-p value))
      (member (ascii-downcase (fn-name value))
              '("rgb" "rgba" "hsl" "hsla" "hwb" "light-dark") :test #'string=)))

(defun parse-gradient-stop-position (kind value)
  "The position of a color stop or a hint: a length-percentage for a
linear or radial gradient, an angle (in degrees) or a percentage for a
conic one; NIL when VALUE is not one."
  (if (eq kind :conic)
      (let ((d (and (token-dimension-p value) (dimension-value value))))
        (cond ((token-percentage-p value) (make-pct (cdr value)))
              ((and (token-number-p value) (zerop (cdr value))) 0d0)
              ((and d (member (dim-unit d) *angle-units*)) (dim-px d))
              (t nil)))
      (parse-length-percentage value)))

(defun linear-direction-p (values &optional legacy)
  "Are VALUES the direction of a linear-gradient: an angle or to and one
or two sides?  When LEGACY (-webkit-linear-gradient), an angle or one or
two sides without to."
  (if (or (ident-is (first values) "to") (and legacy (ident-p (first values))))
      (let ((sides (mapcar (lambda (v) (and (ident-p v) (ascii-downcase (ident-name v))))
                           (if legacy values (rest values)))))
        (and sides (null (cddr sides))
             (every (lambda (side) (member side '("left" "right" "top" "bottom")
                                           :test #'equal))
                    sides)
             (or (null (cdr sides))
                 (not (eq (null (member (first sides) '("left" "right") :test #'equal))
                          (null (member (second sides) '("left" "right") :test #'equal)))))))
      (and (null (rest values))
           (let ((v (first values)))
             (or (and (token-number-p v) (zerop (cdr v)))
                 (let ((d (and (token-dimension-p v) (dimension-value v))))
                   (and d (member (dim-unit d) *angle-units*))))))))

(defun gradient-prelude-string (kind values)
  "The CSS text of VALUES, the direction or the shape of a gradient of
KIND, as getComputedStyle gives it: an angle in degrees (a 0 that is an
angle too)."
  (let ((previous nil))
    (format nil "~{~A~^ ~}"
            (mapcar (lambda (value)
                      (let ((d (and (token-dimension-p value) (dimension-value value))))
                        (prog1
                            (cond ((and d (member (dim-unit d) *angle-units*))
                                   (concat (format-px (dim-px d)) "deg"))
                                  ((and (token-number-p value) (zerop (cdr value))
                                        (or (and (eq kind :linear) (null (rest values)))
                                            (and previous (ident-is previous "from"))))
                                   "0deg")
                                  (t (serialize-component-values (list value))))
                          (setf previous value))))
                    values))))

(defun parse-gradient (name args)
  (let* ((prefixed (string-prefix-p "-webkit-" name))
         (base (if prefixed (subseq name 8) name))
         (repeating (string-prefix-p "repeating-" base))
         (base (if repeating (subseq base 10) base))
         (kind (cond ((string= base "linear-gradient") :linear)
                     ((string= base "radial-gradient") :radial)
                     ((and (string= base "conic-gradient") (not prefixed)) :conic)
                     (t (return-from parse-gradient nil))))
         (parts (split-on-comma args))
         (first-args nil)
         (interpolation nil)
         (legacy t)
         (legacy-radial nil)          ; (args . prelude) of -webkit-radial-gradient()
         (stops '()))
    ;; the first part is a direction/shape unless it starts with a color
    (let ((first (first parts)))
      (unless (and first (parse-color (first first)))
        (setf first-args (split-on-ws first))
        (pop parts)))
    ;; -webkit-radial-gradient(): [<position>,] [<shape> || <size>, | <h> <v>,]
    (when (and prefixed (eq kind :radial))
      (let ((second (and first-args (first parts) (not (parse-color (first (first parts))))
                         (split-on-ws (first parts)))))
        (when second (pop parts))
        (multiple-value-bind (args text) (parse-legacy-radial-args first-args second)
          (unless args (return-from parse-gradient nil))
          (setf legacy-radial (cons args text)
                first-args nil))))
    (multiple-value-bind (method rest) (parse-color-interpolation first-args)
      ;; (as Chrome, -webkit-linear-gradient() takes a color space, which
      ;; getComputedStyle leaves out; -webkit-radial-gradient() does not)
      (when (or (eq method :invalid) (and method prefixed (not (eq kind :linear))))
        (return-from parse-gradient nil))
      (setf interpolation method)
      (when method
        (setf first-args rest)))
    (when (and (eq kind :linear) first-args (not (linear-direction-p first-args prefixed)))
      (return-from parse-gradient nil))
    (dolist (part parts)
      (let* ((values (split-on-ws part))
             (color (and values (parse-color (first values)))))
        (cond (color
               (let ((positions (mapcar (lambda (v) (parse-gradient-stop-position kind v))
                                        (rest values))))
                 (when (or (cddr positions) (member nil positions))
                   (return-from parse-gradient nil))
                 (unless (legacy-color-value-p (first values)) (setf legacy nil))
                 (push (cons color (first positions)) stops)
                 (when (second positions)
                   (push (cons color (second positions)) stops))))
              ((and values (null (rest values))
                    (parse-gradient-stop-position kind (first values)))
               ;; a color hint: between two color stops
               (when (or (null stops) (eq (car (first stops)) :hint))
                 (return-from parse-gradient nil))
               (push (cons :hint (parse-gradient-stop-position kind (first values))) stops))
              (t (return-from parse-gradient nil)))))
    (and stops
         (not (eq (car (first stops)) :hint))
         (make-gradient :kind kind :repeating repeating :prefixed prefixed
                        :prelude (let ((direction
                                         (and first-args
                                              (gradient-prelude-string kind first-args))))
                                   (cond
                                     (legacy-radial (cdr legacy-radial))
                                     (prefixed
                                      (or direction (if (eq kind :linear) "top" "center")))
                                     (interpolation
                                      (format nil "~@[~A ~]in ~(~A~)~:[ ~(~A~) hue~;~*~]"
                                              direction (car interpolation)
                                              (eq (cdr interpolation) :shorter)
                                              (cdr interpolation)))
                                     (t direction)))
                        :args (if legacy-radial
                                  (car legacy-radial)
                                  (parse-gradient-args kind first-args prefixed))
                        :interpolation (or interpolation (and (not legacy) '(:oklab . :shorter)))
                        :stops (nreverse stops)))))

(defun p-position-component (values horizontal)
  "One axis of a position: a length-percentage, or a keyword with an
optional offset.  Returns a specified length-percentage."
  (let ((first (first values)) (second (second values)))
    (let ((k (value-keyword first)))
      (cond ((null first) nil)
            ((and k (null second))
             (case k
               (:center (make-pct 50))
               ((:left :top) (and (eq (eq k :left) horizontal) (make-pct 0)))
               ((:right :bottom) (and (eq (eq k :right) horizontal) (make-pct 100)))
               (t nil)))
            (k
             (let ((offset (parse-length-percentage second)))
               (and offset
                    (case k
                      ((:left :top) offset)
                      ((:right :bottom)
                       (make-calc (list :- (make-pct 100)
                                        (if (calc-p offset) (calc-tree offset) offset))))
                      (t nil)))))
            ((null second) (parse-length-percentage first))
            (t nil)))))

(defun p-position (values)
  "<position>: a cons (x . y) of specified length-percentages."
  (let ((n (length values))
         (keys (mapcar #'value-keyword values)))
    (flet ((horizontal-p (k) (member k '(:left :right)))
           (vertical-p (k) (member k '(:top :bottom))))
      (case n
        (1 (let ((k (first keys)))
             (cond ((vertical-p k)
                    (cons (make-pct 50) (p-position-component values nil)))
                   (t (let ((x (p-position-component values t)))
                        (and x (cons x (make-pct 50))))))))
        (2 (cond ((or (vertical-p (first keys)) (horizontal-p (second keys)))
                  ;; "top left" order
                  (let ((y (p-position-component (list (first values)) nil))
                        (x (p-position-component (list (second values)) t)))
                    (and x y (cons x y))))
                 (t
                  (let ((x (p-position-component (list (first values)) t))
                        (y (p-position-component (list (second values)) nil)))
                    (and x y (cons x y))))))
        ((3 4)
         ;; keyword [offset] keyword [offset]
         (let ((groups '()) (rest values))
           (loop while rest
                 do (let ((k (value-keyword (first rest))))
                      (unless k (return-from p-position nil))
                      (if (and (cdr rest) (not (value-keyword (second rest))))
                          (progn (push (list (first rest) (second rest)) groups)
                                 (setf rest (cddr rest)))
                          (progn (push (list (first rest)) groups)
                                 (setf rest (cdr rest))))))
           (setf groups (nreverse groups))
           (and (= (length groups) 2)
                (let* ((g1 (first groups)) (g2 (second groups))
                       (k1 (value-keyword (first g1))))
                  (when (or (vertical-p k1)
                            (horizontal-p (value-keyword (first g2))))
                    (rotatef g1 g2))
                  (let ((x (p-position-component g1 t))
                        (y (p-position-component g2 nil)))
                    (and x y (cons x y)))))))
        (t nil)))))

(defun parse-radial-gradient-args (values)
  "The shape of a radial gradient: (shape size position).  SHAPE is
:circle or :ellipse, SIZE an extent keyword (:closest-side, :closest-corner,
:farthest-side, :farthest-corner) or a list of one or two
length-percentages, POSITION a cons (x . y) of length-percentages.  NIL
when VALUES are not a shape (the legacy -webkit- syntax)."
  (let* ((at (position-if (lambda (v) (ident-is v "at")) values))
         (before (if at (subseq values 0 at) values))
         (position (if at
                       (p-position (nthcdr (1+ at) values))
                       (cons (make-pct 50) (make-pct 50))))
         (shape nil) (size nil) (lengths '()))
    (dolist (v before)
      (let ((k (value-keyword v)))
        (cond ((member k '(:circle :ellipse))
               (when shape (return-from parse-radial-gradient-args nil))
               (setf shape k))
              ((member k '(:closest-side :closest-corner :farthest-side :farthest-corner))
               (when size (return-from parse-radial-gradient-args nil))
               (setf size k))
              ((and (null k) (parse-length-percentage v nil))
               (push (parse-length-percentage v nil) lengths))
              (t (return-from parse-radial-gradient-args nil)))))
    (setf lengths (nreverse lengths))
    (cond ((null position) nil)
          ((and lengths size) nil)
          ((> (length lengths) 2) nil)
          ;; a circle has one length (not a percentage), an ellipse two
          ((and (eq shape :circle) (or (cdr lengths) (and lengths (pct-p (first lengths))))) nil)
          ((and (eq shape :ellipse) lengths (null (cdr lengths))) nil)
          ((and (null shape) lengths (null (cdr lengths)) (pct-p (first lengths))) nil)
          (t (list (or shape (if (and lengths (null (cdr lengths))) :circle :ellipse))
                   (or size lengths :farthest-corner)
                   position)))))

(defun parse-legacy-position (values)
  "The one- or two-valued <position> VALUES of -webkit-radial-gradient():
\(values (x . y) text), TEXT as getComputedStyle gives it (keywords as
percentages), or NIL."
  (flet ((classify (v)
           (case (value-keyword v)
             ((:left :right) :x) ((:top :bottom) :y) (:center :center)
             ((nil) (and (parse-length-percentage v) :length))
             (t nil)))
         (component (v)
           (case (value-keyword v)
             ((:left :top) (make-pct 0)) ((:right :bottom) (make-pct 100))
             (:center (make-pct 50))
             (t (parse-length-percentage v)))))
    (let ((a (and values (classify (first values))))
          (b (and (second values) (classify (second values)))))
      (multiple-value-bind (x y)
          (cond ((or (null a) (cddr values) (and (rest values) (null b))) nil)
                ((null (rest values))
                 (if (eq a :y)
                     (values (make-pct 50) (component (first values)))
                     (values (component (first values)) (make-pct 50))))
                ((and (member a '(:x :center :length)) (member b '(:y :center :length)))
                 (values (component (first values)) (component (second values))))
                ((and (member a '(:y :center)) (member b '(:x :center)))
                 (values (component (second values)) (component (first values))))
                (t nil))
        (and x y
             (values (cons x y) (format nil "~A ~A" (serialize-value x) (serialize-value y))))))))

(defun parse-legacy-radial-args (first second)
  "The (shape size position) of -webkit-radial-gradient() whose first parts
are FIRST and SECOND (component values without whitespace, or NIL), and
its prelude as getComputedStyle gives it: (values args text), or NIL."
  (let ((position nil) (position-text nil) (shape-values first))
    (when first
      (multiple-value-bind (p text) (parse-legacy-position first)
        (cond (p (setf position p position-text text shape-values second))
              (second (return-from parse-legacy-radial-args nil)))))
    (let ((shape nil) (size nil) (lengths '()) (items shape-values))
      (flet ((take (keywords)
               (let ((k (value-keyword (first items))))
                 (when (member k keywords) (pop items) k))))
        (setf shape (take '(:circle :ellipse))
              size (take '(:closest-side :closest-corner :farthest-side :farthest-corner
                           :contain :cover)))
        (unless shape (setf shape (take '(:circle :ellipse))))
        (when (and (null shape) (null size) items)
          (let ((h (parse-length-percentage (first items) nil))
                (v (and (second items) (parse-length-percentage (second items) nil))))
            (unless (and h v) (return-from parse-legacy-radial-args nil))
            (setf lengths (list h v) items (cddr items))))
        (when items (return-from parse-legacy-radial-args nil)))
      (values (list (or shape :ellipse)
                    (or lengths
                        (case size
                          (:contain :closest-side) (:cover :farthest-corner) ((nil) :farthest-corner)
                          (t size)))
                    (or position (cons (make-pct 50) (make-pct 50))))
              (format nil "~A~:[~;, ~:*~A~]" (or position-text "center")
                      (cond (lengths (format nil "~A ~A" (serialize-value (first lengths))
                                             (serialize-value (second lengths))))
                            ((or shape size)
                             (format nil "~(~A ~A~)" (or shape :ellipse) (or size :cover)))))))))

(defun parse-conic-gradient-args (values)
  "The start and the center of a conic gradient: (angle position), ANGLE
in degrees clockwise from the top, POSITION a cons (x . y) of
length-percentages.  `from <angle>' and `at <position>', both optional."
  (let ((angle 0d0) (position (cons (make-pct 50) (make-pct 50))))
    (when (and values (ident-is (first values) "from"))
      (let* ((v (second values))
             (d (and v (token-dimension-p v) (dimension-value v))))
        (when (and d (member (dim-unit d) *angle-units*))
          (setf angle (dim-px d))))
      (setf values (cddr values)))
    (when (and values (ident-is (first values) "at"))
      (setf position (or (p-position (rest values)) position)))
    (list angle position)))

(defun parse-gradient-args (kind values &optional prefixed)
  "For a linear gradient: the angle in degrees (0 = to top; the angle of
-webkit-linear-gradient() (PREFIXED) goes counterclockwise from the
right).  For a radial
one: (shape size position) (PARSE-RADIAL-GRADIENT-ARGS); a conic one:
\(angle position) (PARSE-CONIC-GRADIENT-ARGS).  Else NIL."
  (case kind
    (:radial
     (or (and values (parse-radial-gradient-args values))
         (list :ellipse :farthest-corner (cons (make-pct 50) (make-pct 50)))))
    (:conic (parse-conic-gradient-args values))
    (:linear
     (cond ((null values) 180d0)
           ((token-dimension-p (first values))
            (let ((d (dimension-value (first values))))
              (cond ((not (member (dim-unit d) *angle-units*)) 180d0)
                    (prefixed (mod (- 90d0 (dim-px d)) 360d0))
                    (t (dim-px d)))))
           ((and prefixed (token-number-p (first values))) 90d0)
           ((ident-is (first values) "to")
            (let ((sides (mapcar #'value-keyword (rest values))))
              (cond ((equal sides '(:top)) 0d0)
                    ((equal sides '(:right)) 90d0)
                    ((equal sides '(:bottom)) 180d0)
                    ((equal sides '(:left)) 270d0)
                    ((and (member :top sides) (member :right sides)) 45d0)
                    ((and (member :bottom sides) (member :right sides)) 135d0)
                    ((and (member :bottom sides) (member :left sides)) 225d0)
                    ((and (member :top sides) (member :left sides)) 315d0)
                    (t 180d0))))
           ;; legacy -webkit- syntax: the side it starts from
           ((value-keyword (first values))
            (case (value-keyword (first values))
              (:top 180d0) (:bottom 0d0) (:left 90d0) (:right 270d0) (t 180d0)))
           (t 180d0)))
    (t nil)))

(defun image-set-resolution (values)
  "The resolution (dppx) that VALUES (what follows an image-set() candidate's
image) give: 1 when they give none; NIL for a type() that is not supported
or a value that is not a resolution."
  (let ((resolution 1d0))
    (dolist (v values resolution)
      (cond ((eq v :ws))
            ((token-dimension-p v)
             (let ((unit (ascii-downcase (cddr v))) (n (coerce (cadr v) 'double-float)))
               (setf resolution
                     (cond ((or (string= unit "x") (string= unit "dppx")) n)
                           ((string= unit "dpi") (/ n 96d0))
                           ((string= unit "dpcm") (/ n (/ 96d0 2.54d0)))
                           (t (return nil))))))
            ((and (fn-p v) (string= (fn-name v) "type"))
             (let ((arg (first (strip-ws (fn-args v)))))
               (unless (and (consp arg) (eq (car arg) :string)
                            (member (ascii-downcase (cdr arg))
                                    '("image/png" "image/jpeg" "image/gif" "image/webp"
                                      "image/svg+xml" "image/avif")
                                    :test #'string=))
                 (return nil))))
            (t (return nil))))))

(defun parse-image-set (args)
  "An image-set() with ARGS: a CSS-URL with its candidates (CSS-URL-SET), a
gradient (its first candidate when that is one), or NIL."
  (let ((candidates '()))
    (dolist (entry (split-on-comma args))
      (let* ((entry (strip-ws entry))
             (head (first entry))
             (image (or (and head (parse-image head))
                        (and (consp head) (eq (car head) :string)
                             (resolve-css-url (cdr head)))))
             (resolution (and image (image-set-resolution (rest entry)))))
        (when (and resolution (plusp resolution))
          (cond ((css-url-p image)
                 (push (cons (css-url-string image) resolution) candidates))
                ((and image (null candidates))
                 ;; (a gradient: no resolution to choose by)
                 (return-from parse-image-set image))))))
    (when candidates
      (let ((url (make-css-url (car (first candidates)))))
        (setf (css-url-set url) (stable-sort (nreverse candidates) #'< :key #'cdr))
        url))))

(defun parse-image (value)
  "A CSS-URL or GRADIENT for the component VALUE, :none, or NIL."
  (cond ((ident-is value "none") :none)
        ((parse-url-value value))
        ((fn-p value)
         (let ((name (fn-name value)))
           (cond ((search "gradient" name) (parse-gradient name (fn-args value)))
                 ((member name '("image-set" "-webkit-image-set") :test #'string=)
                  (parse-image-set (fn-args value)))
                 (t nil))))
        (t nil)))

;;; ---- serialization of computed values (as getComputedStyle prints them)

(defun format-px (n)
  "N px as CSS text: 6 significant digits (as Chrome: 0.123457, 1234.57),
no trailing zeros."
  (with-output-to-string (out)
    (serialize-number (if (integerp n)
                          n
                          (let* ((x (coerce n 'double-float))
                                 (r (if (< (abs x) 1d-6)
                                        0d0
                                        (let ((scale (expt 10d0 (- 5 (floor (log (abs x) 10d0))))))
                                          (/ (fround (* x scale)) scale)))))
                            (if (= r (ffloor r)) (round r) r)))
                      out)))

(defun raw-string (values)
  "The component VALUES (without whitespace between them, as the parsers of
properties get them) separated by spaces, and commas followed by one."
  (with-output-to-string (out)
    (let ((first t))
      (dolist (v values)
        (cond ((eq v :ws))
              ((eql v #\,) (write-char #\, out))
              (t (unless first (write-char #\Space out))
                 (serialize-component-values (list v) out)))
        (setf first nil)))))

(defun gradient-string (gradient)
  "The CSS text of GRADIENT, as getComputedStyle gives it."
  (let ((prelude (gradient-prelude gradient)))
    (flet ((position-string (position)
             ;; the angle of a conic gradient's stop is in degrees
             (if (and (floatp position) (eq (gradient-kind gradient) :conic))
                 (concat (format-px position) "deg")
                 (serialize-value position))))
    (format nil "~:[~;-webkit-~]~:[~;repeating-~]~(~A~)-gradient(~@[~A, ~]~{~A~^, ~})"
            (gradient-prefixed gradient) (gradient-repeating gradient) (gradient-kind gradient)
            (and prelude
                 (not (and (eq (gradient-kind gradient) :linear)
                           (not (gradient-prefixed gradient))
                           (member prelude '("to bottom" "180deg") :test #'string=)))
                 prelude)
            (mapcar (lambda (stop)
                      (cond
                        ((eq (car stop) :hint) (position-string (cdr stop)))
                        ((cdr stop)
                         (concat (serialize-value (car stop)) " " (position-string (cdr stop))))
                        (t (serialize-value (car stop)))))
                    (gradient-stops gradient))))))

(defun serialize-value (value)
  "CSS text of a computed VALUE."
  (cond ((null value) "none")
        ((keywordp value) (string-downcase (symbol-name value)))
        ((floatp value) (concat (format-px value) "px"))
        ((integerp value) (format nil "~D" value))
        ((pct-p value) (concat (format-px (pct-value value)) "%"))
        ((dim-p value) (format nil "~A~(~A~)" (format-px (dim-value value)) (dim-unit value)))
        ((color-p value) (color-string value))
        ((css-url-p value) (format nil "url(\"~A\")" (css-url-string value)))
        ((stringp value) (format nil "\"~A\"" value))
        ((calc-p value) "calc()")
        ((gradient-p value) (gradient-string value))
        ((and (consp value) (eq (car value) :raw))
         ;; component values kept as written
         (raw-string (cdr value)))
        ((consp value)
         (format nil "~{~A~^ ~}"
                 (loop for tail = value then (cdr tail)
                       while tail
                       collect (if (consp tail)
                                   (serialize-value (car tail))
                                   (serialize-value tail))
                       while (consp tail))))
        (t (princ-to-string value))))
