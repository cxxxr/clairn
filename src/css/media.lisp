;;;; Media queries and @supports conditions.

(defpackage :clairn/css/media
  (:use :cl :clairn.util)
  (:import-from :clairn/css/syntax #:ident-p #:ident-name #:ident-is #:fn-p #:fn-name #:fn-args
                #:token-number-p #:token-dimension-p #:strip-ws #:split-on-comma #:split-on-ws)
  (:import-from :clairn/css/selector #:*supports-selector* #:parse-selector-list)
  (:import-from :clairn/css/values #:*device-pixel-ratio* #:value-keyword #:parse-length
                #:math-function-p #:*em* #:*rem* #:*vw* #:*vh* #:compute-length)
  (:import-from :clairn/css/properties #:parse-property-value)
  (:export #:*media-width* #:*media-height* #:*query-feature* #:*query-function*
           #:*query-in-parens* #:*query-em* #:eval-media-condition #:media-matches-p
           #:supports-condition-p))
(in-package :clairn/css/media)

(defvar *media-width* 1280d0 "The viewport's width in px, for media queries.")
(defvar *media-height* 720d0)

(defvar *query-feature* nil
  "When true, a function from a feature name to its value (as
MEDIA-FEATURE-VALUE returns it): container queries evaluate their size
features with it instead of the viewport's media features.")

(defvar *query-function* nil
  "When true, a function that evaluates a function in a condition (such as
style() of a container query): T, NIL or :UNKNOWN.  Otherwise a function is
general-enclosed, unknown.")

(defvar *query-in-parens* nil
  "When true, a function that evaluates the contents of ( ... ) in a
condition, instead of EVAL-MEDIA-FEATURE (the conditions in style()).")

(defvar *query-em* 16d0 "What em in a query's lengths is, in px.")

(defun media-length (value)
  "px of a media feature's length value (em is 16px), or NIL."
  (let ((*em* *query-em*) (*rem* 16d0) (*vw* *media-width*) (*vh* *media-height*))
    (let ((l (parse-length value t)))
      (cond ((null l) (and (token-number-p value) (coerce (cdr value) 'double-float)))
            (t (compute-length l))))))

(defun media-feature-value (name)
  "The value of the media feature NAME: a number (px for lengths), a
keyword, or NIL when the feature is not known."
  (cond (*query-feature* (funcall *query-feature* name))
        ((string= name "width") *media-width*)
        ((string= name "height") *media-height*)
        ((string= name "device-width") *media-width*)
        ((string= name "device-height") *media-height*)
        ((string= name "aspect-ratio") (/ *media-width* *media-height*))
        ((string= name "device-aspect-ratio") (/ *media-width* *media-height*))
        ((string= name "orientation")
         (if (>= *media-height* *media-width*) :portrait :landscape))
        ((string= name "resolution") *device-pixel-ratio*)
        ((or (string= name "-webkit-device-pixel-ratio") (string= name "device-pixel-ratio")
             (string= name "-moz-device-pixel-ratio"))
         *device-pixel-ratio*)
        ((string= name "color") 8)
        ((string= name "color-index") 0)
        ((string= name "monochrome") 0)
        ((string= name "grid") 0)
        ((string= name "hover") :hover)
        ((string= name "any-hover") :hover)
        ((string= name "pointer") :fine)
        ((string= name "any-pointer") :fine)
        ((string= name "prefers-color-scheme") :light)
        ((string= name "prefers-reduced-motion") :no-preference)
        ((string= name "prefers-contrast") :no-preference)
        ((string= name "prefers-reduced-transparency") :no-preference)
        ((string= name "prefers-reduced-data") :no-preference)
        ((string= name "forced-colors") :none)
        ;; inverted-colors: Chrome does not know it, so (inverted-colors: none) is false.
        ((string= name "display-mode") :browser)
        ((string= name "scripting") :enabled)
        ((string= name "update") :fast)
        ((string= name "overflow-block") :scroll)
        ((string= name "overflow-inline") :scroll)
        ((string= name "color-gamut") :srgb)
        ((string= name "dynamic-range") :standard)
        ((string= name "video-dynamic-range") :standard)
        ((string= name "-webkit-min-device-pixel-ratio") *device-pixel-ratio*)
        ((string= name "-webkit-transform-3d") 1)
        ((string= name "-webkit-transform-2d") 1)
        (t nil)))

(defparameter *media-feature-keywords*
  '(("orientation" "portrait" "landscape")
    ("hover" "none" "hover") ("any-hover" "none" "hover")
    ("pointer" "none" "coarse" "fine") ("any-pointer" "none" "coarse" "fine")
    ("prefers-color-scheme" "light" "dark")
    ("prefers-reduced-motion" "no-preference" "reduce")
    ("prefers-contrast" "no-preference" "more" "less" "custom")
    ("prefers-reduced-transparency" "no-preference" "reduce")
    ("prefers-reduced-data" "no-preference" "reduce")
    ("forced-colors" "none" "active")
    ("display-mode" "browser" "fullscreen" "standalone" "minimal-ui"
     "window-controls-overlay" "picture-in-picture" "tabbed")
    ("scripting" "none" "initial-only" "enabled")
    ("update" "none" "slow" "fast")
    ("overflow-block" "none" "scroll" "paged" "optional-paged")
    ("overflow-inline" "none" "scroll")
    ("color-gamut" "srgb" "p3" "rec2020")
    ("dynamic-range" "standard" "high") ("video-dynamic-range" "standard" "high"))
  "The values each keyword-valued media feature allows.  Any other value (or a
min-/max- prefix) makes the feature unknown, as in Chrome.")

(defun media-keyword-allowed-p (name rest)
  "True when REST (the tokens after the colon) is one value that the keyword
feature NAME allows.  Features not in the table accept any identifier."
  (let ((entry (assoc name *media-feature-keywords* :test #'string=)))
    (and (= (length rest) 1)
         (ident-p (first rest))
         (or (null entry)
             (member (ascii-downcase (ident-name (first rest))) (rest entry)
                     :test #'string=)))))

(defun media-value-number (value)
  "The number a feature's VALUE token stands for (lengths in px, ratios,
resolutions in dppx), or NIL."
  (cond ((token-number-p value) (coerce (cdr value) 'double-float))
        ((token-dimension-p value)
         (let ((unit (ascii-downcase (cddr value))) (n (coerce (cadr value) 'double-float)))
           (cond ((or (string= unit "dppx") (string= unit "x")) n)
                 ((string= unit "dpi") (/ n 96d0))
                 ((string= unit "dpcm") (/ n (/ 96d0 2.54d0)))
                 (t (media-length value)))))
        ((and (fn-p value) (math-function-p (fn-name value))) (media-length value))
        (t nil)))

(defun ratio-or-number (values)
  "VALUES as a number: handles  a / b  ratios."
  (let ((values (split-on-ws values)))
    (cond ((and (= (length values) 3) (eql (second values) #\/))
           (let ((a (media-value-number (first values)))
                 (b (media-value-number (third values))))
             (and a b (not (zerop b)) (/ a b))))
          ((= (length values) 1) (media-value-number (first values)))
          (t nil))))

(defun media-not (a)
  "Three-valued not: T, NIL or :UNKNOWN (an unknown feature or value)."
  (if (eq a :unknown) :unknown (not a)))

(defun media-and (a b)
  (cond ((or (null a) (null b)) nil)
        ((or (eq a :unknown) (eq b :unknown)) :unknown)
        (t t)))

(defun media-or (a b)
  (cond ((or (eq a t) (eq b t)) t)
        ((or (eq a :unknown) (eq b :unknown)) :unknown)
        (t nil)))

(defun eval-media-feature (values)
  "Evaluate the contents of ( ... ) in a media query: T, NIL, or :UNKNOWN
when the feature or its value is not known (Media Queries 4: unknown stays
unknown under not, and a query that is unknown does not match)."
  (let ((values (strip-ws values)))
    (cond
      ;; nested condition
      ((or (and (consp (first values)) (eq (car (first values)) :block))
           (ident-is (first values) "not"))
       (eval-media-condition values))
      (t
       (let ((colon (position #\: values))
             (comparison (position-if (lambda (v) (member v '(#\< #\> #\=))) values)))
         (cond
           (colon
            (let* ((name-token (first values))
                   (name (and (ident-p name-token) (ascii-downcase (ident-name name-token))))
                   (rest (strip-ws (nthcdr (1+ colon) values))))
              (if (null name)
                   :unknown
                   (let* ((min (string-prefix-p "min-" name))
                          (max (string-prefix-p "max-" name))
                          (base (if (or min max) (subseq name 4) name))
                          (actual (media-feature-value base)))
                     (cond ((null actual) :unknown)
                           ((keywordp actual)
                            (if (and (not min) (not max) (media-keyword-allowed-p base rest))
                                (eq actual (value-keyword (first rest)))
                                :unknown))
                           (t
                            (let ((wanted (ratio-or-number rest)))
                              (cond ((null wanted) :unknown)
                                    (min (>= actual wanted))
                                    (max (<= actual wanted))
                                    (t (= actual wanted))))))))))
           (comparison
            ;; range syntax:  width >= 600px   400px <= width <= 700px
            (let ((parts '()) (ops '()) (current '()) (rest (split-on-ws values)))
              (loop while rest
                    do (let ((v (pop rest)))
                         (cond ((member v '(#\< #\> #\=))
                                (when current (push (nreverse current) parts) (setf current '()))
                                (if (and (member v '(#\< #\>)) (eql (first rest) #\=))
                                    (progn (pop rest) (push (if (eql v #\<) :<= :>=) ops))
                                    (push (ecase v (#\< :<) (#\> :>) (#\= :=)) ops)))
                               (t (push v current)))))
              (when current (push (nreverse current) parts))
              (setf parts (nreverse parts) ops (nreverse ops))
              (flet ((operand (part)
                       (if (and (ident-p (first part)) (null (rest part)))
                           (let ((v (media-feature-value (ascii-downcase
                                                          (ident-name (first part))))))
                             (and (realp v) v))
                           (ratio-or-number part)))
                     (compare (op a b)
                       (ecase op (:< (< a b)) (:> (> a b)) (:<= (<= a b)) (:>= (>= a b))
                         (:= (= a b)))))
                (let ((numbers (mapcar #'operand parts)))
                  (if (and (notany #'null numbers)
                           (= (length numbers) (1+ (length ops))))
                      (loop for op in ops
                            for (a b) on numbers
                            always (compare op a b))
                      :unknown)))))
           (t
            ;; boolean context: (color), (hover)
            (let* ((name (and (ident-p (first values)) (ascii-downcase (ident-name (first values)))))
                   (actual (and name (media-feature-value name))))
              (cond ((null actual) :unknown)
                    ((keywordp actual) (not (member actual '(:none :no-preference))))
                    (t (not (zerop actual))))))))))))

(defun eval-media-condition (values)
  "A media condition: features joined by and / or, with not.  T, NIL or
:UNKNOWN (see EVAL-MEDIA-FEATURE)."
  (let ((values (split-on-ws values)))
    (cond ((null values) t)
          ((ident-is (first values) "not")
           (media-not (eval-media-condition (rest values))))
          (t
           (let ((result nil) (op nil) (first t))
             (dolist (v values result)
               (cond ((ident-is v "and") (setf op :and))
                     ((ident-is v "or") (setf op :or))
                     ((and (consp v) (eq (car v) :block) (eql (cadr v) #\())
                      (let ((value (if *query-in-parens*
                                       (funcall *query-in-parens* (cddr v))
                                       (eval-media-feature (cddr v)))))
                        (setf result (cond (first value)
                                           ((eq op :or) (media-or result value))
                                           (t (media-and result value)))
                              first nil)))
                     ((fn-p v)
                      ;; general-enclosed, e.g. selector(): unknown (container
                      ;; queries know style() and scroll-state())
                      (let ((value (if *query-function* (funcall *query-function* v) :unknown)))
                        (setf result (cond (first value)
                                           ((eq op :or) (media-or result value))
                                           (t (media-and result value)))
                              first nil)))
                     (t (return :unknown)))))))))

(defun eval-media-query (values)
  (let ((values (split-on-ws values)) (negate nil) (result t))
    (when (ident-is (first values) "not")
      (unless (and (consp (second values)) (eq (car (second values)) :block))
        (setf negate t)
        (pop values)))
    (when (ident-is (first values) "only") (pop values))
    (cond ((and (ident-p (first values)) (not (ident-is (first values) "not")))
           (let ((type (ascii-downcase (ident-name (pop values)))))
             (setf result (or (string= type "all") (string= type "screen")))
             (when values
               (if (ident-is (first values) "and")
                   (setf result (and result (eval-media-condition (rest values))))
                   (setf result nil)))))
          (t (setf result (eval-media-condition values))))
    ;; An unknown result does not match, with or without not.
    (eq (if negate (media-not result) result) t)))

(defun media-matches-p (values)
  "True when the media query list VALUES (component values) matches.  An
empty list matches."
  (let ((values (strip-ws values)))
    (or (null values)
        (some #'eval-media-query (split-on-comma values)))))

;;; ---- @supports

(defun supports-declaration-p (values)
  (let* ((values (strip-ws values))
         (colon (position #\: values)))
    (and colon (ident-p (first values))
         (let ((name (ident-name (first values)))
               (value (strip-ws (nthcdr (1+ colon) values))))
           (cond ((string-prefix-p "--" name) t)
                 (t (and (parse-property-value (ascii-downcase name) value) t)))))))

(defun supports-condition-p (values)
  "Evaluate the prelude VALUES of an @supports rule."
  (let ((values (split-on-ws values)))
    (cond ((null values) nil)
          ((ident-is (first values) "not")
           (not (supports-condition-p (rest values))))
          (t
           (let ((result nil) (op nil) (first t))
             (dolist (v values result)
               (cond ((ident-is v "and") (setf op :and))
                     ((ident-is v "or") (setf op :or))
                     (t
                      (let ((value
                              (cond ((and (consp v) (eq (car v) :block) (eql (cadr v) #\())
                                     (let ((inner (strip-ws (cddr v))))
                                       (if (or (ident-is (first inner) "not")
                                               (and (consp (first inner))
                                                    (member (car (first inner)) '(:block :fn))))
                                           (supports-condition-p inner)
                                           (supports-declaration-p inner))))
                                    ((and (fn-p v) (string= (fn-name v) "selector"))
                                     (let ((*supports-selector* t))
                                       (not (eq (parse-selector-list (fn-args v))
                                                :invalid))))
                                    (t nil))))
                        (setf result (cond (first value)
                                           ((eq op :or) (or result value))
                                           (t (and result value)))
                              first nil))))))))))
