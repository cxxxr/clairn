;;;; Selectors Level 4: parsing, specificity and matching.
;;;;
;;;; A complex selector is kept right to left: COMPLEX-COMPOUNDS is a list
;;;; of compounds, the subject first; each compound has the combinator that
;;;; relates it to the compound on its right (NIL for the subject).

(defpackage :clairn/css/selector
  (:use :cl :clairn/util)
  (:import-from :clairn/dom)
  (:import-from :clairn/bidi)
  (:import-from :clairn/css/syntax #:ident-p #:ident-name #:ident-is #:fn-p #:fn-name #:fn-args
                #:parse-component-values #:component-values-from-string #:strip-ws
                #:split-on-comma #:serialize-component-values #:stylesheet-rules
                #:stylesheet-tokens #:rule #:rule-sheet #:rule-parent #:style-rule-p
                #:style-rule-selector-tokens #:style-rule-selectors #:at-rule-p #:at-rule-name
                #:at-rule-prelude)
  (:export #:+state-hover+ #:+state-active+ #:+state-focus+ #:+state-target+
           #:children-structural-p #:*matching-subject*
           #:+state-focus-visible+ #:+state-checked+ #:+state-visited+ #:+state-focus-within+
           #:set-target-element #:*quirks-mode* #:*scope-element* #:*shadow-host* #:compound
           #:compound-tag #:compound-id #:compound-classes #:compound-tests #:compound-combinator
           #:csel #:csel-p #:copy-csel #:csel-compounds #:csel-specificity #:csel-pseudo-element
           #:csel-part-names #:csel-part-tests #:csel-part-pseudo-element #:csel-part-copies
           #:make-specificity #:*supports-selector* #:parse-selector-list
           #:selector-list-from-string #:rule-selectors #:matches-csel-p #:matches-selector-list-p
           #:*ancestor-filters* #:make-ancestor-filters #:ancestor-filter
           #:ancestor-filter-admits-p #:csel-key #:query-selector-all #:query-selector
           #:element-closest #:dir-attribute-state #:element-directionality
           #:csel-subject-pure-p))
(in-package :clairn/css/selector)

(defconstant +state-hover+ 1)
(defconstant +state-active+ 2)
(defconstant +state-focus+ 4)
(defconstant +state-target+ 8)
(defconstant +state-focus-visible+ 16)
(defconstant +state-checked+ 32)
(defconstant +state-visited+ 64)
(defconstant +state-focus-within+ 128)  ; the focused element and its flat-tree ancestors

(defun set-target-element (document element)
  "ELEMENT (NIL: none) is the target of DOCUMENT, which :target matches
(HTML: the indicated part of the document, set when the document scrolls
to a fragment).  The elements whose state changed, for the caller to
restyle."
  (let ((old (getf (clairn/dom:node-plist document) :target-element)))
    (unless (eq old element)
      (when old
        (setf (clairn/dom:element-state old)
              (logandc2 (clairn/dom:element-state old) +state-target+)))
      (when element
        (setf (clairn/dom:element-state element)
              (logior (clairn/dom:element-state element) +state-target+)))
      (setf (getf (clairn/dom:node-plist document) :target-element) element)
      (remove nil (list old element)))))

(defvar *quirks-mode* nil
  "True while matching in a quirks-mode document: ids and classes match
ignoring ASCII case.")

(defvar *scope-element* nil "What :scope matches (NIL: the root element).")

(defvar *shadow-host* nil
  "While the rules of a shadow tree are matched: its host, which :host
matches and whose children ::slotted() matches.")

(defun selector-parent (element)
  "The parent of ELEMENT for combinators: inside the shadow tree of
*SHADOW-HOST* the parent of a top-level element is the host, and the host
has none."
  (cond ((eq element *shadow-host*) nil)
        (t (let ((parent (clairn/dom:node-parent element)))
             (if (and *shadow-host* parent (clairn/dom:document-fragment-p parent)
                      (eq (clairn/dom:document-fragment-host parent) *shadow-host*))
                 *shadow-host*
                 parent)))))

(defstruct compound
  (tag nil)                  ; interned local name (lowercase), or NIL for any
  (raw-tag nil)              ; the same as written (XML documents keep the case)
  (namespace :any)           ; the namespace it matches: :ANY, NIL (none), a
                             ; keyword (:html ...) or a URI string
  (id nil)                   ; string or NIL
  (classes '())              ; interned strings
  (tests '())                ; functions of an element
  (attributes '())           ; the names (interned, lowercase) of the attributes
                             ; that its attribute selectors need
  (keys '())                 ; keys of CSEL-KEY, one of which an element must have
                             ; (from :root, :is() ...), or NIL
  (combinator nil)           ; relation to the compound on the right:
                             ; :descendant :child :next :subsequent, or NIL
  (pure nil))                ; true when it looks only at the element's name,
                             ; attributes and ancestors (CSEL-SUBJECT-PURE-P)

(defstruct csel
  (compounds '())            ; subject first
  (specificity 0 :type fixnum)
  (pseudo-element nil)       ; keyword such as :before, or NIL
  (part-names '())           ; ::part(): the part names (strings)
  (part-tests '())           ; ::part(): the tests of the pseudo-classes after it
  (part-pseudo-element nil)  ; ::part(): the pseudo-element after it (:before ...), or NIL
  (part-copies '())          ; ::part(): the entries made of it for the shadow tree (cascade)
  (ancestor-cache :unknown)) ; the bits an ancestor filter must have (CSEL-ANCESTOR-BITS)

(defun csel-subject-pure-p (csel)
  "True when whether an element is the subject of CSEL depends only on its
name, its attributes, its state bits (:hover ...) and its ancestors (and
what they depend on): not on its siblings, its children, other state or
which element it is.  Two siblings with the same name, attributes and
state bits then match it alike (the sharing of matched rules,
CLAIRN/CSS/CASCADE)."
  (let ((compounds (csel-compounds csel)))
    (and (compound-pure (first compounds))
         (or (null (rest compounds))
             (member (compound-combinator (second compounds)) '(:child :descendant))))))

(defvar *pseudo-class-pure* nil
  "Set to true by PARSE-PSEUDO-CLASS when the test it made is pure (see
CSEL-SUBJECT-PURE-P): :is(), :where(), :not() of pure selectors.")

(declaim (inline make-specificity))
(defun make-specificity (a b c)
  "Ids A, classes B and types C packed so that fixnum order is specificity order."
  (+ (* (min a 255) 1048576) (* (min b 1023) 1024) (min c 1023)))

;;; ---- namespaces

(defvar *namespace-prefixes* '()
  "The @namespace declarations in force while selectors are parsed: an alist
(prefix . namespace), with the prefix NIL for the default namespace.")

(defvar *selector-depth* 0
  "How many selector lists are being parsed, one inside another (the default
namespace is not put on compounds without a type in :is() and :not()).")

(defparameter *namespace-uris*
  '(("http://www.w3.org/1999/xhtml" . :html) ("http://www.w3.org/2000/svg" . :svg)
    ("http://www.w3.org/1998/Math/MathML" . :mathml))
  "The namespaces that CLAIRN/DOM names by a keyword.")

(defun namespace-from-uri (uri)
  (cond ((string= uri "") nil)
        ((cdr (assoc uri *namespace-uris* :test #'string=)))
        (t uri)))

(defun sheet-namespace-prefixes (sheet)
  "The @namespace declarations of SHEET (see *NAMESPACE-PREFIXES*)."
  (let ((result '()))
    ;; (they come before every rule but @charset, @import and @layer)
    (dolist (rule (and sheet (stylesheet-rules sheet)))
      (cond ((not (and (at-rule-p rule)
                       (member (at-rule-name rule) '("namespace" "import" "layer" "charset")
                               :test #'string=)))
             (return))
            ((string= (at-rule-name rule) "namespace")
             (let* ((values (strip-ws (at-rule-prelude rule)))
                    (prefix (and (ident-p (first values)) (ident-name (pop values))))
                    (v (first (strip-ws values)))
                    (uri (cond ((and (consp v) (member (car v) '(:string :url))) (cdr v))
                               ((and (fn-p v) (ascii-equal (fn-name v) "url"))
                                (let ((a (first (strip-ws (fn-args v)))))
                                  (and (consp a) (eq (car a) :string) (cdr a)))))))
               (when uri
                 (push (cons prefix (namespace-from-uri uri)) result))))))
    ;; (a later declaration of a prefix wins: it comes first)
    result))

;;; ---- an+b

(defun parse-an+b (values)
  "Parse the component values of :nth-child() up to an optional \"of\".
Returns A, B and the rest (the values after \"of\", or NIL); NIL if invalid."
  (let* ((values (strip-ws values))
         (of (position-if (lambda (v) (ident-is v "of")) values))
         (rest (and of (strip-ws (nthcdr (1+ of) values))))
         (head (if of (strip-ws (subseq values 0 of)) values))
         (text (ascii-downcase
                (remove #\Space (serialize-component-values head)))))
    (cond ((string= text "odd") (values 2 1 rest))
          ((string= text "even") (values 2 0 rest))
          (t
           (let ((n (position #\n text)))
             (flet ((int (s default)
                      (cond ((string= s "") default)
                            ((string= s "+") default)
                            ((string= s "-") (- default))
                            (t (handler-case (parse-integer s)
                                 (error () (return-from parse-an+b nil)))))))
               (if n
                   (values (int (subseq text 0 n) 1)
                           (let ((b (subseq text (1+ n))))
                             (if (string= b "") 0 (int b 0)))
                           rest)
                   (values 0 (int text 0) rest))))))))

(declaim (inline an+b-matches-p))
(defun an+b-matches-p (a b index)
  "True when INDEX (1-based) is A*n+B for some n >= 0."
  (declare (fixnum a b index))
  (if (zerop a)
      (= index b)
      (let ((diff (- index b)))
        (and (zerop (mod diff a)) (>= (floor diff a) 0)))))

;;; ---- element helpers

(defun element-index (element &key from-end of-type selector)
  "1-based index of ELEMENT among its element siblings."
  (let ((count 1) (name (clairn/dom:element-local-name element)))
    (do ((sibling (if from-end
                      (clairn/dom:node-next-sibling element)
                      (clairn/dom:node-previous-sibling element))
                  (if from-end
                      (clairn/dom:node-next-sibling sibling)
                      (clairn/dom:node-previous-sibling sibling))))
        ((null sibling) count)
      (when (and (clairn/dom:element-p sibling)
                 (or (not of-type) (eq (clairn/dom:element-local-name sibling) name))
                 (or (null selector) (matches-selector-list-p selector sibling)))
        (incf count)))))

(defun only-child-p (element of-type)
  (and (= 1 (element-index element :of-type of-type))
       (= 1 (element-index element :from-end t :of-type of-type))))

(defun empty-element-p (element)
  (clairn/dom:do-children (child element t)
    (when (or (clairn/dom:element-p child)
              (and (clairn/dom:text-p child) (plusp (length (clairn/dom:text-data child)))))
      (return nil))))

(defun element-name-in (element names)
  (and (eq (clairn/dom:element-namespace element) :html)
       (clairn/dom:name-member (clairn/dom:element-local-name element) names)))

(defun link-element-p (element)
  (and (element-name-in element '("a" "area"))
       (clairn/dom:get-attribute element "href")))

(defun defined-p (element)
  "False for a custom element (by its name or its is attribute) that no
script defined (clairn/script marks those that were upgraded)."
  (or (not (eq (clairn/dom:element-namespace element) :html))
      (and (getf (clairn/dom:node-plist element) :custom) t)
      (let ((name (clairn/dom:element-local-name element)))
        (if (find #\- name)
            ;; (names with a hyphen that are not those of custom elements)
            (and (member name '("annotation-xml" "color-profile" "font-face" "font-face-src"
                                "font-face-uri" "font-face-format" "font-face-name"
                                "missing-glyph")
                         :test #'string=)
                 t)
            (not (clairn/dom:has-attribute element "is"))))))

(defun form-control-p (element)
  (element-name-in element '("input" "button" "select" "textarea" "optgroup" "option"
                             "fieldset")))

(defun disabled-p (element)
  (and (form-control-p element)
       (or (clairn/dom:has-attribute element "disabled")
           ;; inside a disabled fieldset
           (clairn/dom:do-ancestors (a element nil)
             (when (and (clairn/dom:element-p a)
                        (element-name-in a '("fieldset"))
                        (clairn/dom:has-attribute a "disabled"))
               (return t))))))

(defun checked-p (element)
  (or (logtest (clairn/dom:element-state element) +state-checked+)
      (and (element-name-in element '("option"))
           (clairn/dom:has-attribute element "selected"))))

(defun element-language (element)
  (do ((e element (clairn/dom:node-parent e)))
      ((not (clairn/dom:element-p e)) "")
    (let ((lang (or (clairn/dom:get-attribute e "lang")
                    (clairn/dom:get-attribute e "xml:lang"))))
      (when lang (return lang)))))

;;; ---- parsing

(defparameter *case-insensitive-attribute-values*
  '("accept" "accept-charset" "align" "alink" "axis" "bgcolor" "charset" "checked"
    "clear" "codetype" "color" "compact" "declare" "defer" "dir" "direction" "disabled"
    "enctype" "face" "frame" "hreflang" "http-equiv" "lang" "language" "link" "media"
    "method" "multiple" "nohref" "noresize" "noshade" "nowrap" "readonly" "rel" "rev"
    "rules" "scope" "scrolling" "selected" "shape" "target" "text" "type" "valign"
    "valuetype" "vlink")
  "HTML attributes whose values match selectors case-insensitively.")

(defun make-attribute-test (name operator value case-flag)
  (let* ((name (clairn/dom:intern-name (ascii-downcase name)))
         (insensitive (or (eq case-flag :i)
                          (and (null case-flag)
                               (member name *case-insensitive-attribute-values*
                                       :test #'string=))))
         (value (if (and value insensitive) (ascii-downcase value) value)))
    (flet ((attr (element)
             (let ((v (dolist (a (clairn/dom:element-attributes element))
                        (when (eq (clairn/dom:attr-name a) name)
                          (return (clairn/dom:attr-value a))))))
               (if (and v insensitive) (ascii-downcase v) v))))
      (declare (inline attr))
      (ecase operator
        ((nil) (lambda (e) (and (attr e) t)))
        (:equal (lambda (e) (let ((v (attr e))) (and v (string= v value)))))
        (:includes
         (if (or (zerop (length value)) (find-if #'ascii-whitespace-p value))
             (constantly nil)
             (lambda (e)
               (let ((v (attr e)))
                 (and v
                      (let ((start 0) (n (length v)) (m (length value)))
                        (loop
                          (let ((pos (search value v :start2 start)))
                            (unless pos (return nil))
                            (when (and (or (= pos 0) (ascii-whitespace-p (char v (1- pos))))
                                       (or (= (+ pos m) n)
                                           (ascii-whitespace-p (char v (+ pos m)))))
                              (return t))
                            (setf start (1+ pos))))))))))
        (:dash (lambda (e)
                 (let ((v (attr e)))
                   (and v (or (string= v value)
                              (and (string-prefix-p value v)
                                   (> (length v) (length value))
                                   (char= (char v (length value)) #\-)))))))
        (:prefix (if (zerop (length value))
                     (constantly nil)
                     (lambda (e) (let ((v (attr e))) (and v (string-prefix-p value v))))))
        (:suffix (if (zerop (length value))
                     (constantly nil)
                     (lambda (e) (let ((v (attr e))) (and v (string-suffix-p value v))))))
        (:substring (if (zerop (length value))
                        (constantly nil)
                        (lambda (e) (let ((v (attr e))) (and v (search value v) t)))))))))

(defun parse-attribute-selector (values)
  "The test function for the contents of [ ... ], or NIL when invalid; and
the name of the attribute that an element must have to pass it (interned,
lowercase), or NIL."
  (let ((values (strip-ws values))
        (name nil) (operator nil) (value nil) (flag nil) (prefixed nil))
    ;; optional namespace prefix:  ns|name  *|name  |name
    (when (and (or (ident-p (first values)) (eql (first values) #\*))
               (eql (second values) #\|) (ident-p (third values)))
      (setf values (cddr values) prefixed t))
    (when (and (eql (first values) #\|) (ident-p (second values)))
      (setf prefixed t)
      (pop values))
    (unless (ident-p (first values)) (return-from parse-attribute-selector nil))
    (setf name (ident-name (pop values)))
    (setf values (strip-ws values))
    (when values
      (let ((c (pop values)))
        (cond ((eql c #\=) (setf operator :equal))
              ((and (member c '(#\~ #\| #\^ #\$ #\*)) (eql (first values) #\=))
               (pop values)
               (setf operator (ecase c (#\~ :includes) (#\| :dash) (#\^ :prefix)
                                (#\$ :suffix) (#\* :substring))))
              (t (return-from parse-attribute-selector nil))))
      (setf values (strip-ws values))
      (let ((v (pop values)))
        (cond ((ident-p v) (setf value (ident-name v)))
              ((and (consp v) (eq (car v) :string)) (setf value (cdr v)))
              (t (return-from parse-attribute-selector nil))))
      (setf values (strip-ws values))
      (when values
        (let ((f (pop values)))
          (cond ((ident-is f "i") (setf flag :i))
                ((ident-is f "s") (setf flag :s))
                (t (return-from parse-attribute-selector nil)))))
      (when (strip-ws values) (return-from parse-attribute-selector nil)))
    (values (make-attribute-test name operator value flag)
            (and (not prefixed) (clairn/dom:intern-name (ascii-downcase name))))))

(defparameter *structural-pseudo-classes*
  '("first-child" "last-child" "only-child" "nth-child" "nth-last-child"
    "first-of-type" "last-of-type" "only-of-type" "nth-of-type" "nth-last-of-type"
    "empty" "root" "has" "host" "host-context" "scope")
  "The pseudo-classes that may not follow ::part() (they depend on the tree).")

(defparameter *pseudo-elements*
  '("before" "after" "first-line" "first-letter" "marker" "placeholder" "selection"
    "backdrop" "file-selector-button" "cue" "target-text" "spelling-error"
    "grammar-error" "view-transition" "details-content" "search-text" "column"
    "scroll-marker" "scroll-marker-group" "checkmark" "picker-icon")
  "The pseudo-elements without arguments.")

(defparameter *functional-pseudo-elements*
  '("highlight" "part" "slotted" "cue" "picker" "scroll-button" "view-transition-group"
    "view-transition-image-pair" "view-transition-old" "view-transition-new"
    "view-transition-group-children")
  "The pseudo-elements that take arguments.")

(defun view-transition-name-arg-p (args)
  "True when ARGS is a <pt-name-selector> of ::view-transition-group() and
the like: * or a name, then .class ..., or only .class ...  (as Chrome)."
  (let ((values (strip-ws args)) (head nil))
    (flet ((name-p (v)
             (and (ident-p v)
                  (not (member (ascii-downcase (ident-name v))
                               '("initial" "inherit" "unset" "revert" "revert-layer"
                                 "default")
                               :test #'string=)))))
      (cond ((eql (first values) #\*) (pop values) (setf head t))
            ((name-p (first values))
             (pop values) (setf head t)
             (loop while (eq (first values) :ws) do (pop values))))
      (when (and (null values) head) (return-from view-transition-name-arg-p t))
      (unless values (return-from view-transition-name-arg-p nil))
      (loop while values
            do (unless (and (eql (first values) #\.) (ident-p (second values)))
                 (return-from view-transition-name-arg-p nil))
               (setf values (cddr values)))
      t)))

(defun pseudo-element-args-valid-p (name args)
  "True when ARGS are valid for the functional pseudo-element NAME (other
than ::part() and ::slotted())."
  (let ((values (strip-ws args)))
    (cond ((string= name "highlight")
           (and (ident-p (first values)) (null (rest values))))
          ((string= name "picker")
           (and (ident-is (first values) "select") (null (rest values))))
          ((string= name "scroll-button")
           (and (null (rest values))
                (or (eql (first values) #\*)
                    (and (ident-p (first values))
                         (member (ascii-downcase (ident-name (first values)))
                                 '("up" "down" "left" "right" "block-start" "block-end"
                                   "inline-start" "inline-end")
                                 :test #'string=)))))
          ((string-prefix-p "view-transition-" name) (view-transition-name-arg-p values))
          (t t))))

(defparameter *element-backed-pseudo-elements* '("part" "details-content" "picker")
  "The pseudo-elements that are elements of their own (as Chrome: any
pseudo-element but ::part() may follow them, and the pseudo-classes that do
not depend on the tree).")

(defparameter *scrollbar-pseudo-elements*
  '("-webkit-scrollbar" "-webkit-scrollbar-button" "-webkit-scrollbar-thumb"
    "-webkit-scrollbar-track" "-webkit-scrollbar-track-piece" "-webkit-scrollbar-corner"
    "-webkit-resizer"))

(defparameter *webkit-pseudo-elements*
  (append
   *scrollbar-pseudo-elements*
   '("-webkit-calendar-picker-indicator" "-webkit-color-swatch"
     "-webkit-color-swatch-wrapper" "-webkit-date-and-time-value" "-webkit-datetime-edit"
     "-webkit-datetime-edit-ampm-field" "-webkit-datetime-edit-day-field"
     "-webkit-datetime-edit-fields-wrapper" "-webkit-datetime-edit-hour-field"
     "-webkit-datetime-edit-millisecond-field" "-webkit-datetime-edit-minute-field"
     "-webkit-datetime-edit-month-field" "-webkit-datetime-edit-second-field"
     "-webkit-datetime-edit-text" "-webkit-datetime-edit-week-field"
     "-webkit-datetime-edit-year-field" "-webkit-file-upload-button"
     "-webkit-inner-spin-button" "-webkit-input-placeholder" "-webkit-media-controls"
     "-webkit-media-controls-current-time-display" "-webkit-media-controls-enclosure"
     "-webkit-media-controls-fullscreen-button" "-webkit-media-controls-mute-button"
     "-webkit-media-controls-overlay-enclosure" "-webkit-media-controls-overlay-play-button"
     "-webkit-media-controls-panel" "-webkit-media-controls-play-button"
     "-webkit-media-controls-timeline" "-webkit-media-controls-time-remaining-display"
     "-webkit-media-controls-toggle-closed-captions-button"
     "-webkit-media-controls-volume-slider" "-webkit-media-controls-timeline-container"
     "-webkit-media-slider-container" "-webkit-media-slider-thumb"
     "-webkit-media-text-track-container" "-webkit-media-text-track-display"
     "-webkit-media-text-track-region" "-webkit-media-text-track-region-container"
     "-webkit-meter-bar" "-webkit-meter-even-less-good-value" "-webkit-meter-inner-element"
     "-webkit-meter-optimum-value" "-webkit-meter-suboptimum-value" "-webkit-progress-bar"
     "-webkit-progress-inner-element" "-webkit-progress-value"
     "-webkit-search-cancel-button" "-webkit-slider-container"
     "-webkit-slider-runnable-track" "-webkit-slider-thumb"
     "-webkit-textfield-decoration-container"))
  "The -webkit- pseudo-elements that Chrome knows (selector() of @supports is
true only for these; a style sheet takes any -webkit- one).")

(defun pseudo-element-key (name)
  "The keyword of the pseudo-element NAME; an old name (as Chrome) is that
of the one it is an alias of."
  (cond ((string= name "-webkit-input-placeholder") :placeholder)
        ((string= name "-webkit-file-upload-button") :file-selector-button)
        (t (intern (string-upcase name) :keyword))))

(defvar *supports-selector* nil
  "True while parsing the argument of selector() in @supports.")

(defparameter *scrollbar-pseudo-classes*
  '("horizontal" "vertical" "decrement" "increment" "start" "end" "double-button"
    "single-button" "no-button" "corner-present" "window-inactive")
  "The pseudo-classes of the parts of a scroll bar (they never match for us).")

(defun pseudo-element-may-follow-p (previous name)
  "True when the pseudo-element NAME may follow the pseudo-element PREVIOUS
(both names), as Chrome: ::before::marker, ::column::scroll-marker, and any
but ::part() and ::slotted() after an element-backed one."
  (cond ((member previous *element-backed-pseudo-elements* :test #'string=)
         (not (member name '("part" "slotted") :test #'string=)))
        ((member previous '("before" "after") :test #'string=)
         (string= name "marker"))
        ((string= previous "column") (string= name "scroll-marker"))
        (t nil)))

(defun pseudo-class-may-follow-p (previous name args argsp)
  "True when the pseudo-class NAME (with ARGS when ARGSP) may follow the
pseudo-element PREVIOUS, as Chrome."
  (flet ((in (&rest names) (member name names :test #'string=)))
    (cond
      ((and argsp (in "not" "is" "where"))
       ;; each argument a compound of pseudo-classes that may follow
       (every (lambda (part)
                (and part
                     (loop while part
                           always (and (eql (first part) #\:)
                                       (let ((v (second part)))
                                         (cond ((ident-p v)
                                                (pseudo-class-may-follow-p
                                                 previous (ascii-downcase (ident-name v))
                                                 nil nil))
                                               ((fn-p v)
                                                (pseudo-class-may-follow-p
                                                 previous (fn-name v) (fn-args v) t))
                                               (t nil))))
                           do (setf part (cddr part)))))
              (split-on-comma args)))
      (argsp (and (member previous *element-backed-pseudo-elements* :test #'string=)
                  (not (in "current" "past" "future"))
                  (not (member name *structural-pseudo-classes* :test #'string=))))
      ((member previous *element-backed-pseudo-elements* :test #'string=)
       (not (or (in "current" "past" "future")
                (member name *structural-pseudo-classes* :test #'string=)
                (and (not (in "window-inactive"))
                     (member name *scrollbar-pseudo-classes* :test #'string=)))))
      ((member previous *scrollbar-pseudo-elements* :test #'string=)
       (or (in "hover" "active" "enabled" "disabled")
           (member name *scrollbar-pseudo-classes* :test #'string=)))
      ((or (string= previous "file-selector-button")
           (and (string-prefix-p "-webkit-" previous)))
       (in "hover" "active" "focus" "focus-visible" "focus-within"))
      ((string= previous "scroll-marker")
       (in "hover" "active" "focus" "focus-visible" "focus-within" "target-current"))
      ((string= previous "scroll-button")
       (in "hover" "active" "focus" "focus-visible" "focus-within" "enabled" "disabled"))
      ((string= previous "scroll-marker-group") (in "hover" "focus-within"))
      ((string= previous "selection") (in "window-inactive"))
      ((string= previous "search-text") (in "current"))
      ((string-prefix-p "view-transition-" previous) (in "only-child"))
      (t nil))))

(defun max-specificity (selectors)
  (let ((best 0))
    (dolist (s selectors best)
      (setf best (max best (csel-specificity s))))))

(defstruct (selector-parse (:conc-name sp-))
  (a 0) (b 0) (c 0) (pseudo-element nil) (failed nil) (parent nil) (uses-nest nil)
  (part-names '()) (part-tests '())
  (slotted nil)              ; true after ::slotted(): only a pseudo-element may follow
  (after-part nil)           ; the pseudo-element after ::part() (:before ...), or NIL
  (last-pseudo nil)          ; the name of the last pseudo-element, or NIL
  (keys nil))                ; the keys of the last pseudo-class (see COMPOUND-KEYS)

(defun parse-pseudo-class (name args argsp state)
  "The test for the pseudo-class NAME; adds to the specificity in STATE.
NIL when it is not known or malformed."
  (flet ((simple (fn) (incf (sp-b state)) fn)
         (state-test (bit)
           (incf (sp-b state))
           ;; (pure: the sharing compares the states of the elements)
           (setf *pseudo-class-pure* t)
           (lambda (e) (logtest (clairn/dom:element-state e) bit)))
         (pure (fn) (setf *pseudo-class-pure* t) fn))
    (cond
      (argsp
       (cond
         ((or (string= name "is") (string= name "where") (string= name "matches")
              (string= name "-webkit-any") (string= name "-moz-any"))
          (let ((list (parse-selector-list args :forgiving t :parent (sp-parent state))))
            (setf (sp-keys state) (selector-list-keys list))
            (when (every #'csel-subject-pure-p list)
              (setf *pseudo-class-pure* t))
            (unless (string= name "where")
              (let ((s (max-specificity list)))
                (incf (sp-a state) (ldb (byte 8 20) s))
                (incf (sp-b state) (ldb (byte 10 10) s))
                (incf (sp-c state) (ldb (byte 10 0) s))))
            (lambda (e) (matches-selector-list-p list e))))
         ((string= name "host")
          ;; :host(selector): the host of the shadow tree, when it matches
          (let ((list (parse-selector-list args)))
            (when (eq list :invalid) (return-from parse-pseudo-class nil))
            (incf (sp-b state))
            (lambda (e)
              (and *shadow-host* (eq e *shadow-host*)
                   (let ((*shadow-host* nil)) (matches-selector-list-p list e))))))
         ((string= name "not")
          (let ((list (parse-selector-list args :parent (sp-parent state))))
            (when (eq list :invalid) (return-from parse-pseudo-class nil))
            (when (every #'csel-subject-pure-p list)
              (setf *pseudo-class-pure* t))
            (let ((s (max-specificity list)))
              (incf (sp-a state) (ldb (byte 8 20) s))
              (incf (sp-b state) (ldb (byte 10 10) s))
              (incf (sp-c state) (ldb (byte 10 0) s)))
            (lambda (e) (not (matches-selector-list-p list e)))))
         ((string= name "has")
          (let ((list (parse-relative-selector-list args)))
            (when (eq list :invalid) (return-from parse-pseudo-class nil))
            (let ((s (max-specificity (mapcar #'cdr list))))
              (incf (sp-a state) (ldb (byte 8 20) s))
              (incf (sp-b state) (ldb (byte 10 10) s))
              (incf (sp-c state) (ldb (byte 10 0) s)))
            (lambda (e) (matches-has-p list e))))
         ((member name '("nth-child" "nth-last-child" "nth-of-type" "nth-last-of-type")
                  :test #'string=)
          (multiple-value-bind (a b rest) (parse-an+b args)
            (unless a (return-from parse-pseudo-class nil))
            (let* ((from-end (search "last" name))
                   (of-type (search "of-type" name))
                   (selector (and rest (not of-type)
                                  (let ((l (parse-selector-list rest)))
                                    (when (eq l :invalid)
                                      (return-from parse-pseudo-class nil))
                                    l))))
              (incf (sp-b state))
              (when selector
                (let ((s (max-specificity selector)))
                  (incf (sp-a state) (ldb (byte 8 20) s))
                  (incf (sp-b state) (ldb (byte 10 10) s))
                  (incf (sp-c state) (ldb (byte 10 0) s))))
              (lambda (e)
                (note-sibling-dependence e)
                (and (or (null selector) (matches-selector-list-p selector e))
                     (an+b-matches-p a b (element-index e :from-end from-end
                                                          :of-type of-type
                                                          :selector selector)))))))
         ((string= name "lang")
          (let ((langs (mapcar (lambda (part)
                                 (let ((v (first part)))
                                   (cond ((ident-p v) (ascii-downcase (ident-name v)))
                                         ((and (consp v) (eq (car v) :string))
                                          (ascii-downcase (cdr v)))
                                         (t ""))))
                               (split-on-comma args))))
            (simple (lambda (e)
                      (let ((lang (ascii-downcase (element-language e))))
                        (some (lambda (l)
                                (or (string= l lang)
                                    (and (string-prefix-p l lang)
                                         (> (length lang) (length l))
                                         (char= (char lang (length l)) #\-))))
                              langs))))))
         ((string= name "dir")
          (let ((dir (let ((v (first (strip-ws args))))
                       (and (ident-p v)
                            (let ((n (ascii-downcase (ident-name v))))
                              (cond ((string= n "ltr") :ltr)
                                    ((string= n "rtl") :rtl)
                                    (t nil)))))))
            (simple (lambda (e) (eq (element-directionality e) dir)))))
         ((member name '("host-context" "state" "nth-col" "nth-last-col")
                  :test #'string=)
          (pure (simple (constantly nil))))
         (t nil)))
      ((string= name "host") (simple (lambda (e) (and *shadow-host* (eq e *shadow-host*)))))
      ((string= name "hover") (state-test +state-hover+))
      ((string= name "active") (state-test +state-active+))
      ((string= name "focus") (state-test +state-focus+))
      ((string= name "focus-visible") (state-test +state-focus-visible+))
      ((string= name "focus-within") (state-test +state-focus-within+))
      ((string= name "target") (state-test +state-target+))
      ((or (string= name "link") (string= name "any-link"))
       (pure (simple (lambda (e) (and (link-element-p e) t)))))
      ((string= name "visited") (pure (simple (constantly nil))))
      ((string= name "root")
       (setf (sp-keys state) (list :root))
       (pure (simple (lambda (e) (clairn/dom:document-p (clairn/dom:node-parent e))))))
      ((string= name "scope")
       (simple (lambda (e)
                 (if *scope-element*
                     (eq e *scope-element*)
                     (clairn/dom:document-p (clairn/dom:node-parent e))))))
      ((string= name "empty")
       (simple (lambda (e) (note-children-dependence e) (empty-element-p e))))
      ((string= name "first-child")
       (simple (lambda (e)
                 (note-sibling-dependence e)
                 (null (clairn/dom:previous-element-sibling e)))))
      ((string= name "last-child")
       (simple (lambda (e)
                 (note-sibling-dependence e)
                 (null (clairn/dom:next-element-sibling e)))))
      ((string= name "only-child")
       (simple (lambda (e)
                 (note-sibling-dependence e)
                 (and (null (clairn/dom:previous-element-sibling e))
                      (null (clairn/dom:next-element-sibling e))))))
      ((string= name "first-of-type")
       (simple (lambda (e) (note-sibling-dependence e) (= 1 (element-index e :of-type t)))))
      ((string= name "last-of-type")
       (simple (lambda (e)
                 (note-sibling-dependence e)
                 (= 1 (element-index e :from-end t :of-type t)))))
      ((string= name "only-of-type")
       (simple (lambda (e) (note-sibling-dependence e) (only-child-p e t))))
      ((string= name "checked") (simple #'checked-p))
      ((string= name "disabled") (simple #'disabled-p))
      ((string= name "enabled")
       (simple (lambda (e) (and (form-control-p e) (not (disabled-p e))))))
      ((string= name "required")
       (simple (lambda (e) (and (element-name-in e '("input" "select" "textarea"))
                                (clairn/dom:has-attribute e "required")))))
      ((string= name "optional")
       (simple (lambda (e) (and (element-name-in e '("input" "select" "textarea"))
                                (not (clairn/dom:has-attribute e "required"))))))
      ((string= name "read-only")
       (simple (lambda (e)
                 (not (and (element-name-in e '("input" "textarea"))
                           (not (clairn/dom:has-attribute e "readonly"))
                           (not (disabled-p e)))))))
      ((string= name "read-write")
       (simple (lambda (e)
                 (and (element-name-in e '("input" "textarea"))
                      (not (clairn/dom:has-attribute e "readonly"))
                      (not (disabled-p e))))))
      ((string= name "placeholder-shown")
       (simple (lambda (e)
                 (and (element-name-in e '("input" "textarea"))
                      (clairn/dom:has-attribute e "placeholder")
                      (zerop (length (or (clairn/dom:get-attribute e "value") "")))))))
      ((string= name "default")
       (pure (simple (lambda (e) (or (clairn/dom:has-attribute e "checked")
                                     (clairn/dom:has-attribute e "selected"))))))
      ;; (pure: the sharing compares the marks of the upgraded elements)
      ((string= name "defined") (pure (simple #'defined-p)))
      ((string= name "open")
       (pure (simple (lambda (e) (clairn/dom:has-attribute e "open")))))
      ((string= name "popover-open")
       ;; a popover that is showing (clairn/script marks it)
       ;; (pure: the sharing compares these marks)
       (pure (simple (lambda (e) (and (getf (clairn/dom:node-plist e) :popover-open) t)))))
      ((string= name "modal")
       ;; a dialog opened with showModal() (clairn/script marks it)
       (pure (simple (lambda (e) (and (getf (clairn/dom:node-plist e) :modal) t)))))
      ((member name '("indeterminate" "valid" "invalid" "in-range" "out-of-range"
                      "user-valid" "user-invalid" "autofill" "-webkit-autofill"
                      "fullscreen" "picture-in-picture"
                      "playing" "paused" "target-within" "host" "past" "future"
                      "current" "local-link" "blank" "closed" "muted" "seeking"
                      "buffering" "stalled" "volume-locked" "active-view-transition"
                      "has-slotted" "target-current")
               :test #'string=)
       (pure (simple (if (string= name "valid") (constantly t) (constantly nil)))))
      ((member name *scrollbar-pseudo-classes* :test #'string=)
       (pure (simple (constantly nil))))
      (t nil))))

(defun parse-compound (values state)
  "Parse one compound selector from the front of VALUES.
Returns the compound and the remaining values; NIL when malformed."
  (let ((compound (make-compound)) (seen nil)
        ;; (a test other than of the attributes was added: CSEL-SUBJECT-PURE-P)
        (impure nil))
    (flet ((fail () (return-from parse-compound nil))
           (add-test (fn &optional pure)
             (unless pure (setf impure t))
             (push fn (compound-tests compound))))
      ;; type selector, with an optional namespace prefix
      (let ((namespace :default))
        (cond ((and (or (ident-p (first values)) (eql (first values) #\*))
                    (eql (second values) #\|)
                    (or (ident-p (third values)) (eql (third values) #\*)))
               (setf namespace
                     (if (eql (first values) #\*)
                         :any
                         (let ((b (assoc (ident-name (first values)) *namespace-prefixes*
                                         :test #'equal)))
                           ;; an undeclared prefix makes the selector invalid
                           (if b (cdr b) (fail)))))
               (setf values (cddr values)))
              ((and (eql (first values) #\|)
                    (or (ident-p (second values)) (eql (second values) #\*)))
               (setf namespace nil)
               (pop values)))
        (cond ((ident-p (first values))
               (let ((name (ident-name (pop values))))
                 (setf (compound-tag compound)
                       (clairn/dom:intern-name (ascii-downcase name))
                       (compound-raw-tag compound) (clairn/dom:intern-name name)))
               (incf (sp-c state))
               (setf seen t))
              ((eql (first values) #\*)
               (pop values)
               (setf seen t)))
        (setf (compound-namespace compound)
              (cond ((not (eq namespace :default)) namespace)
                    ;; the default namespace: on every compound, except one
                    ;; without a type selector in :is() and :not()
                    ((and (or seen (<= *selector-depth* 1))
                          (assoc nil *namespace-prefixes*))
                     (cdr (assoc nil *namespace-prefixes*)))
                    (t :any))))
      (loop
        (let ((v (first values)))
          (cond
            ((and (consp v) (eq (car v) :id))
             (pop values)
             (when (or (sp-pseudo-element state) (sp-slotted state)) (fail))
             (if (compound-id compound)
                 (let ((id (cdr v)))
                   (add-test (lambda (e) (equal (clairn/dom:element-id e) id)) t))
                 (setf (compound-id compound) (cdr v)))
             (incf (sp-a state))
             (setf seen t))
            ((and (consp v) (eq (car v) :hash)) (fail))
            ((and (eql v #\.) (ident-p (second values)))
             (when (or (sp-pseudo-element state) (sp-slotted state)) (fail))
             (push (clairn/dom:intern-name (ident-name (second values)))
                   (compound-classes compound))
             (setf values (cddr values))
             (incf (sp-b state))
             (setf seen t))
            ((eql v #\.) (fail))
            ((and (consp v) (eq (car v) :block) (eql (cadr v) #\[))
             (pop values)
             (when (or (sp-pseudo-element state) (sp-slotted state)) (fail))
             (multiple-value-bind (test name) (parse-attribute-selector (cddr v))
               (unless test (fail))
               (when name (push name (compound-attributes compound)))
               (add-test test t))
             (incf (sp-b state))
             (setf seen t))
            ((eql v #\&)
             (pop values)
             (setf (sp-uses-nest state) t)
             (let ((parent (sp-parent state)))
               (cond (parent
                      (let ((s (max-specificity parent)))
                        (incf (sp-a state) (ldb (byte 8 20) s))
                        (incf (sp-b state) (ldb (byte 10 10) s))
                        (incf (sp-c state) (ldb (byte 10 0) s)))
                      (unless (compound-keys compound)
                        (setf (compound-keys compound) (selector-list-keys parent)))
                      (add-test (lambda (e) (matches-selector-list-p parent e))
                                (every #'csel-subject-pure-p parent)))
                     (t (add-test (lambda (e)
                                    (if *scope-element*
                                        (eq e *scope-element*)
                                        (clairn/dom:document-p (clairn/dom:node-parent e))))))))
             (setf seen t))
            ((eql v #\:)
             (pop values)
             (let ((double (eql (first values) #\:)))
               (when double (pop values))
               (let* ((item (pop values))
                      (fn (fn-p item))
                      (name (cond (fn (fn-name item))
                                  ((ident-p item) (ascii-downcase (ident-name item)))
                                  (t (fail)))))
                 (cond
                   ((and double fn (string= name "slotted"))
                    ;; ::slotted(compound): a child of the host that matches
                    (let ((list (parse-selector-list (fn-args item))))
                      (when (or (eq list :invalid) (sp-pseudo-element state)
                                (sp-slotted state))
                        (fail))
                      (setf (sp-slotted state) t)
                      (incf (sp-c state))
                      (add-test (lambda (e)
                                  (and *shadow-host*
                                       (eq (clairn/dom:node-parent e) *shadow-host*)
                                       (let ((*shadow-host* nil))
                                         (matches-selector-list-p list e)))))))
                   ((and double fn (string= name "part"))
                    ;; ::part(ident+): an element of the shadow tree of the
                    ;; host that the selector before it matches
                    (let ((names (strip-ws (fn-args item))) (parts '()))
                      (loop while names
                            do (unless (ident-p (first names)) (fail))
                               (push (ident-name (pop names)) parts)
                               (setf names (strip-ws names)))
                      (when (or (null parts) (sp-pseudo-element state) (sp-slotted state))
                        (fail))
                      (setf (sp-pseudo-element state) :part
                            (sp-last-pseudo state) "part"
                            (sp-part-names state) (nreverse parts))
                      (incf (sp-c state))))
                   ((or double
                        (and (not fn)
                             (member name '("before" "after" "first-line" "first-letter")
                                     :test #'string=)))
                    (unless (or (if fn
                                    (and (member name *functional-pseudo-elements*
                                                 :test #'string=)
                                         (pseudo-element-args-valid-p name (fn-args item)))
                                    (member name *pseudo-elements* :test #'string=))
                                ;; (as Chrome: any -webkit- one without
                                ;; arguments is valid in a style sheet, but
                                ;; selector() of @supports knows only its
                                ;; own; -moz- and -ms- ones are invalid)
                                (and (not fn) (string-prefix-p "-webkit-" name)
                                     (or (not *supports-selector*)
                                         (member name *webkit-pseudo-elements*
                                                 :test #'string=))))
                      (fail))
                    (cond ((and (eq (sp-pseudo-element state) :part)
                                (not (sp-after-part state)))
                           ;; ::part(...)::before: the pseudo-element of the
                           ;; element of the shadow tree
                           (when (member name '("part" "slotted") :test #'string=) (fail))
                           (setf (sp-after-part state) (pseudo-element-key name)))
                          ((or (sp-pseudo-element state)
                               (and (sp-slotted state) (sp-last-pseudo state)))
                           ;; ::before::marker and the like: valid, but they
                           ;; never match for us
                           (unless (pseudo-element-may-follow-p (sp-last-pseudo state) name)
                             (fail))
                           (add-test (constantly nil)))
                          ((and (sp-slotted state)
                                (member name '("part" "slotted") :test #'string=))
                           (fail))
                          (t (setf (sp-pseudo-element state) (pseudo-element-key name))))
                    (setf (sp-last-pseudo state) name)
                    (incf (sp-c state)))
                   ((and (eq (sp-pseudo-element state) :part) (not (sp-after-part state)))
                    ;; ::part(...):hover: the pseudo-class applies to the
                    ;; element of the shadow tree; the structural ones are
                    ;; invalid there
                    (unless (pseudo-class-may-follow-p "part" name (and fn (fn-args item)) fn)
                      (fail))
                    (let ((test (parse-pseudo-class name (and fn (fn-args item)) fn state)))
                      (unless test (fail))
                      (push test (sp-part-tests state))))
                   (t
                    ;; (as Chrome: after a pseudo-element only some
                    ;; pseudo-classes, and nothing but a pseudo-element
                    ;; after ::slotted())
                    (when (or (and (sp-slotted state) (not (sp-pseudo-element state)))
                              (and (sp-last-pseudo state)
                                   (not (pseudo-class-may-follow-p
                                         (sp-last-pseudo state) name
                                         (and fn (fn-args item)) fn))))
                      (fail))
                    (setf (sp-keys state) nil)
                    (let* ((*pseudo-class-pure* nil)
                           (test (parse-pseudo-class name (and fn (fn-args item)) fn state)))
                      (unless test (fail))
                      (if (sp-last-pseudo state)
                          ;; e.g. ::-webkit-scrollbar:hover : never matches for us
                          (add-test (constantly nil))
                          (add-test test *pseudo-class-pure*))
                      (when (and (sp-keys state) (null (compound-keys compound))
                                 (not (sp-last-pseudo state)))
                        (setf (compound-keys compound) (sp-keys state))))))))
             (setf seen t))
            (t (return)))))
      (unless seen (fail))
      (setf (compound-pure compound)
            (not (or impure (sp-slotted state) (eq (sp-pseudo-element state) :part))))
      (setf (compound-classes compound) (nreverse (compound-classes compound))
            (compound-tests compound) (nreverse (compound-tests compound)))
      (values compound values))))

(defun parse-complex (values parent &optional relative)
  "Parse the component VALUES as one complex selector; NIL when malformed.
RELATIVE: a leading combinator is allowed (the first compound's COMBINATOR
then tells how it relates to the anchor)."
  (let ((state (make-selector-parse :parent parent))
        (compounds '())            ; leftmost first, with the combinator to its LEFT
        (pending nil)
        (values (strip-ws values)))
    (when (null values) (return-from parse-complex nil))
    (flet ((combinator-char-p (v) (or (eql v #\>) (eql v #\+) (eql v #\~))))
      (when (combinator-char-p (first values))
        (unless relative (return-from parse-complex nil))
        (setf pending (ecase (pop values) (#\> :child) (#\+ :next) (#\~ :subsequent)))
        (setf values (strip-ws values)))
      (loop
        (when (or (sp-pseudo-element state) (sp-slotted state))
          ;; nothing may follow a pseudo-element
          (when values (return-from parse-complex nil)))
        (multiple-value-bind (compound rest) (parse-compound values state)
          (unless compound (return-from parse-complex nil))
          (push (cons compound pending) compounds)
          (setf values rest pending nil))
        (when (null values) (return))
        (let ((ws nil))
          (loop while (eq (first values) :ws) do (pop values) (setf ws t))
          (cond ((null values) (return))
                ((combinator-char-p (first values))
                 (setf pending (ecase (pop values)
                                 (#\> :child) (#\+ :next) (#\~ :subsequent)))
                 (setf values (strip-ws values))
                 (when (null values) (return-from parse-complex nil)))
                (ws (setf pending :descendant))
                (t (return-from parse-complex nil))))))
    ;; COMPOUNDS is now rightmost first; each entry's combinator relates it to
    ;; its left neighbour.  Store on each compound the combinator to its RIGHT.
    (let ((right-combinator nil) (result '()))
      (dolist (entry compounds)
        (setf (compound-combinator (car entry)) right-combinator)
        (setf right-combinator (cdr entry))
        (push (car entry) result))
      (let ((complex (make-csel :compounds (nreverse result)
                                   :specificity (make-specificity (sp-a state) (sp-b state)
                                                                  (sp-c state))
                                   :pseudo-element (sp-pseudo-element state)
                                   :part-names (sp-part-names state)
                                   :part-tests (reverse (sp-part-tests state))
                                   :part-pseudo-element (sp-after-part state))))
        (values complex right-combinator (sp-uses-nest state))))))

(defun parse-selector-list (values &key forgiving parent nested)
  "Parse the component VALUES as a selector list: a list of COMPLEX, or
:INVALID.  FORGIVING: drop malformed selectors instead.  PARENT: the
selector list that & stands for.  NESTED: selectors without & are relative
to PARENT (CSS Nesting)."
  (let ((result '()) (*selector-depth* (1+ *selector-depth*)))
    (dolist (part (split-on-comma values))
      (multiple-value-bind (complex leading uses-nest) (parse-complex part parent nested)
        (cond ((null complex)
               (unless forgiving (return-from parse-selector-list :invalid)))
              ((and nested parent (not uses-nest))
               ;; implicit "& " in front: add a compound that matches the parent
               (let ((anchor (make-compound
                              :tests (list (lambda (e) (matches-selector-list-p parent e)))
                              :combinator (or leading :descendant))))
                 (setf (csel-compounds complex)
                       (append (csel-compounds complex) (list anchor)))
                 (let ((s (max-specificity parent)) (own (csel-specificity complex)))
                   (setf (csel-specificity complex)
                         (make-specificity (+ (ldb (byte 8 20) s) (ldb (byte 8 20) own))
                                           (+ (ldb (byte 10 10) s) (ldb (byte 10 10) own))
                                           (+ (ldb (byte 10 0) s) (ldb (byte 10 0) own)))))
                 (push complex result)))
              (leading
               (unless forgiving (return-from parse-selector-list :invalid)))
              (t (push complex result)))))
    (nreverse result)))

(defun parse-relative-selector-list (values)
  "For :has(): a list of (combinator . complex), or :INVALID."
  (let ((result '()))
    (dolist (part (split-on-comma values))
      (multiple-value-bind (complex leading) (parse-complex part nil t)
        (unless complex (return-from parse-relative-selector-list :invalid))
        (push (cons (or leading :descendant) complex) result)))
    (nreverse result)))

(defvar *selector-cache* (make-hash-table :test 'equal))

(defun selector-list-from-string (string)
  "Parse STRING as a selector list (cached).  :INVALID when malformed."
  (or (gethash string *selector-cache*)
      (progn
        (when (> (hash-table-count *selector-cache*) 5000) (clrhash *selector-cache*))
        (setf (gethash string *selector-cache*)
              (parse-selector-list (component-values-from-string string))))))

(defun rule-selectors (rule)
  "The selector list of the style RULE (parsed on first use; () when invalid)."
  (let ((selectors (style-rule-selectors rule)))
    (if (eq selectors :unparsed)
        (setf (style-rule-selectors rule)
              (let* ((range (style-rule-selector-tokens rule))
                     (parent-rule (do ((p (rule-parent rule) (rule-parent p)))
                                      ((or (null p) (style-rule-p p)) p)))
                     (parent (and parent-rule (rule-selectors parent-rule))))
                (cond ((eq range :nest)
                       ;; declarations inside a nested grouping rule
                       (or parent '()))
                      (t
                       (let ((list (let ((*namespace-prefixes*
                                           (sheet-namespace-prefixes (rule-sheet rule)))
                                          (*selector-depth* 0))
                                      (parse-selector-list
                                       (parse-component-values
                                        (stylesheet-tokens (rule-sheet rule))
                                        (car range) (cdr range))
                                       :parent parent :nested (and parent-rule t)))))
                         (if (eq list :invalid) '() list))))))
        selectors)))

;;; ---- matching

(declaim (inline class-member-p))
(defun class-member-p (class classes)
  (if *quirks-mode*
      (member class classes :test #'ascii-equal)
      (member class classes :test #'eq)))

(defun xml-element-p (element)
  "True when ELEMENT is in an XML document (not an HTML document)."
  (let ((document (clairn/dom:node-document element)))
    (and document (getf (clairn/dom:node-plist document) :xml) t)))

(defun matches-compound-p (compound element)
  (declare (optimize (speed 2)))
  (and (let ((namespace (compound-namespace compound)))
         (or (eq namespace :any)
             (equal namespace (clairn/dom:element-namespace element))))
       (let ((tag (compound-tag compound)))
         (or (null tag)
             (let ((name (clairn/dom:element-local-name element))
                   (raw (compound-raw-tag compound)))
               (if (eq (clairn/dom:element-namespace element) :html)
                   ;; HTML documents: the selector is made lowercase; XML
                   ;; documents (XHTML) compare it as written
                   (and (eq tag name) (or (eq raw tag) (not (xml-element-p element))))
                   (or (eq raw name)
                       ;; names of foreign elements in HTML documents keep their
                       ;; case, and are compared ignoring it
                       (and (ascii-equal tag name) (not (xml-element-p element))))))))
       (let ((id (compound-id compound)))
         (or (null id)
             (let ((eid (clairn/dom:element-id element)))
               (and eid (if *quirks-mode* (ascii-equal id eid) (string= id eid))))))
       (let ((classes (compound-classes compound)))
         (or (null classes)
             (let ((element-classes (clairn/dom:element-class-list element)))
               (and element-classes
                    (dolist (c classes t)
                      (unless (class-member-p c element-classes) (return nil)))))))
       (dolist (test (compound-tests compound) t)
         (unless (funcall (the function test) element) (return nil)))))

;;; ---- what a style depends on besides the element (for the restyles)
;;;
;;; When a child comes into or goes from an element, only the new child's
;;; subtree needs a style, unless a selector looked at the siblings (the
;;; pseudo-classes :first-child ... :nth-of-type, the combinators + and ~)
;;; of a child of the element, or at whether the element is :empty.  The
;;; matching notes it on the parent (as Chrome's childrenAffectedBy... flags;
;;; whatever the answer, and never forgotten).

;;; It is :CONTEXT when the element looked at is not the one whose style is
;;; computed (*MATCHING-SUBJECT*: an ancestor or a sibling of an ancestor of
;;; it, .a:first-child .b): the place of a child of the parent then counts
;;; for other elements than the children.

(defvar *matching-subject* nil
  "The element whose style is being computed, or NIL (other matching: any
element looked at counts as :CONTEXT).")

(defun note-structure (node element)
  (let ((level (if (and *matching-subject* (eq element *matching-subject*)) t :context))
        (old (getf (clairn/dom:node-plist node) :children-structural)))
    (unless (or (eq old :context) (eq old level))
      (setf (getf (clairn/dom:node-plist node) :children-structural) level))))

(defun note-sibling-dependence (element)
  "A selector looked at the siblings of ELEMENT."
  (let ((parent (clairn/dom:node-parent element)))
    (when parent (note-structure parent element))))

(defun note-children-dependence (element)
  "A selector looked at the children of ELEMENT (:empty)."
  ;; (its siblings may depend on it: as an element looked at from elsewhere)
  (note-structure element nil))

(defun children-structural-p (element)
  "True when a selector looked at the children of ELEMENT, or at the
siblings of one of them (see above): :CONTEXT when that counted for an
element other than the children."
  (getf (clairn/dom:node-plist element) :children-structural))

(defun match-rest (compounds element)
  "ELEMENT matched the compound before COMPOUNDS (to the right); match
the remaining compounds leftwards from ELEMENT."
  (if (null compounds)
      t
      (let* ((compound (first compounds))
             (combinator (compound-combinator compound)))
        (ecase combinator
          (:child
           (let ((parent (selector-parent element)))
             (and (clairn/dom:element-p parent)
                  (matches-compound-p compound parent)
                  (match-rest (rest compounds) parent))))
          (:descendant
           (do ((ancestor (selector-parent element) (selector-parent ancestor)))
               ((not (clairn/dom:element-p ancestor)) nil)
             (when (and (matches-compound-p compound ancestor)
                        (match-rest (rest compounds) ancestor))
               (return t))))
          (:next
           (note-sibling-dependence element)
           (let ((previous (clairn/dom:previous-element-sibling element)))
             (and previous
                  (matches-compound-p compound previous)
                  (match-rest (rest compounds) previous))))
          (:subsequent
           (note-sibling-dependence element)
           (do ((sibling (clairn/dom:previous-element-sibling element)
                         (clairn/dom:previous-element-sibling sibling)))
               ((null sibling) nil)
             (when (and (matches-compound-p compound sibling)
                        (match-rest (rest compounds) sibling))
               (return t))))))))

(defun matches-csel-p (complex element)
  "True when ELEMENT is the subject of COMPLEX (its pseudo-element is not
looked at)."
  (let ((compounds (csel-compounds complex)))
    (and (matches-compound-p (first compounds) element)
         (match-rest (rest compounds) element))))

(defun matches-selector-list-p (selectors element)
  (dolist (complex selectors nil)
    (when (and (null (csel-pseudo-element complex))
               (matches-csel-p complex element))
      (return t))))

(defun matches-relative-p (combinator complex anchor candidate)
  "True when CANDIDATE matches COMPLEX with its leftmost compound related
to ANCHOR by COMBINATOR."
  ;; Match normally, then check that the element matched by the leftmost
  ;; compound stands in the right relation to ANCHOR.  To keep it simple the
  ;; relation is checked for the candidate's position; this is exact for
  ;; selectors of one compound and conservative otherwise.
  (and (matches-csel-p complex candidate)
       (let ((n (length (csel-compounds complex))))
         (or (> n 1)
             (ecase combinator
               (:descendant t)
               (:child (eq (clairn/dom:node-parent candidate) anchor))
               (:next (eq (clairn/dom:previous-element-sibling candidate) anchor))
               (:subsequent t))))))

(defun matches-has-p (relative-list anchor)
  (dolist (entry relative-list nil)
    (let ((combinator (car entry)) (complex (cdr entry)))
      (ecase combinator
        ((:descendant :child)
         (clairn/dom:do-descendants (d anchor)
           (when (and (clairn/dom:element-p d)
                      (matches-relative-p combinator complex anchor d))
             (return-from matches-has-p t))))
        ((:next :subsequent)
         (do ((sibling (clairn/dom:next-element-sibling anchor)
                       (clairn/dom:next-element-sibling sibling)))
             ((null sibling))
           (when (matches-relative-p combinator complex anchor sibling)
             (return-from matches-has-p t))
           ;; "+ a b": descendants of the sibling
           (when (> (length (csel-compounds complex)) 1)
             (clairn/dom:do-descendants (d sibling)
               (when (and (clairn/dom:element-p d) (matches-csel-p complex d))
                 (return-from matches-has-p t))))
           (when (eq combinator :next) (return))))))))

;;; ---- the ancestor filter
;;;
;;; While the styles of a tree are computed, each element gets a Bloom
;;; filter of the tag names, ids and classes of its ancestors (as
;;; SELECTOR-PARENT sees them).  A selector whose compounds on the left of a
;;; child or descendant combinator name one that no ancestor has cannot
;;; match, and is rejected without walking up the tree.  The filter of an
;;; element is made from that of its parent, so a tree costs a filter per
;;; element.

(defconstant +ancestor-filter-bits+ 1024)

(defvar *ancestor-filters* nil
  "While the styles of a tree are computed: (shadow-host . table), the
table mapping elements to their ancestor filters, valid while
*SHADOW-HOST* is that host and the tree does not change.")

(defun make-ancestor-filters ()
  (cons *shadow-host* (make-hash-table :test 'eq)))

(defun name-filter-bits (name)
  "The two bits of the ancestor filter that stand for the string NAME."
  (declare (string name))
  (let ((h 5381))
    (declare (type (integer 0 #xFFFFFF) h))
    (dotimes (i (length name))
      (setf h (logand (+ (* h 33) (char-code (char name i))) #xFFFFFF)))
    (values (logand h (1- +ancestor-filter-bits+))
            (logand (ash h -10) (1- +ancestor-filter-bits+)))))

(defun csel-ancestor-bits (csel)
  "The bits (a list of indices) that the ancestor filter of an element must
have for CSEL to match it: of the tags, ids and classes of the compounds
that are ancestors of the subject (left of a child or descendant
combinator; one left of a sibling combinator is a sibling of the subject
or of an ancestor, as the first one of .a ~ .b .c)."
  (let ((bits (csel-ancestor-cache csel)))
    (if (eq bits :unknown)
        (setf (csel-ancestor-cache csel)
              (let ((result '()))
                (flet ((add (name)
                         (multiple-value-bind (a b) (name-filter-bits name)
                           (pushnew a result)
                           (pushnew b result))))
                  (dolist (compound (rest (csel-compounds csel)))
                    (when (member (compound-combinator compound) '(:child :descendant))
                      (when (compound-tag compound) (add (compound-tag compound)))
                      (when (compound-id compound) (add (compound-id compound)))
                      (dolist (c (compound-classes compound)) (add c)))))
                result))
        bits)))

(defun add-element-filter-bits (filter element)
  (declare (type (simple-array (unsigned-byte 8) (*)) filter))
  (flet ((add (name)
           (multiple-value-bind (a b) (name-filter-bits name)
             (setf (aref filter (ash a -3)) (logior (aref filter (ash a -3)) (ash 1 (logand a 7)))
                   (aref filter (ash b -3)) (logior (aref filter (ash b -3)) (ash 1 (logand b 7)))))))
    (let ((name (clairn/dom:element-local-name element)))
      ;; (selectors match the names of foreign elements ignoring case)
      (add (if (eq (clairn/dom:element-namespace element) :html) name (ascii-downcase name))))
    (let ((id (clairn/dom:element-id element)))
      (when id (add id)))
    (dolist (c (clairn/dom:element-class-list element))
      (add c))))

(defun ancestor-filter (element)
  "The ancestor filter of ELEMENT, or NIL when there is none to use."
  (let ((filters *ancestor-filters*))
    (when (and filters (eq (car filters) *shadow-host*) (not *quirks-mode*))
      (let ((table (cdr filters)) (chain '()) (node element) (found nil))
        ;; up to an element whose filter is known, or to the top
        (loop
          (let ((known (gethash node table)))
            (when known (setf found known) (return)))
          (push node chain)
          (let ((parent (selector-parent node)))
            (unless (clairn/dom:element-p parent) (setf node nil) (return))
            (setf node parent)))
        ;; and down: the filter of a child is that of its parent and the parent
        (let ((parent node) (filter found))
          (dolist (child chain filter)
            (let ((f (if parent
                         (copy-seq filter)
                         (make-array (ash +ancestor-filter-bits+ -3)
                                     :element-type '(unsigned-byte 8) :initial-element 0))))
              (when parent (add-element-filter-bits f parent))
              (setf (gethash child table) f
                    parent child
                    filter f))))))))

(declaim (inline ancestor-filter-admits-p))
(defun ancestor-filter-admits-p (filter csel)
  "False when FILTER shows that CSEL cannot match (FILTER NIL: no filter)."
  (or (null filter)
      (let ((filter filter))
        (declare (type (simple-array (unsigned-byte 8) (*)) filter))
        (dolist (bit (csel-ancestor-bits csel) t)
          (unless (logbitp (logand bit 7) (aref filter (ash bit -3)))
            (return nil))))))

(defun csel-key (complex)
  "How to index COMPLEX by its subject compound: (:id . id), (:class . c),
(:tag . name), :root, (:any key ...) (the subject has one of the keys:
:is(.a, .b)), (:attribute . name) or :universal."
  (let ((subject (first (csel-compounds complex))))
    (cond ((compound-id subject) (cons :id (compound-id subject)))
          ((compound-classes subject) (cons :class (first (compound-classes subject))))
          ((compound-tag subject) (cons :tag (compound-tag subject)))
          ((compound-keys subject)
           (let ((keys (compound-keys subject)))
             (if (null (rest keys)) (first keys) (cons :any keys))))
          ((compound-attributes subject) (cons :attribute (first (compound-attributes subject))))
          (t :universal))))

(defun selector-list-keys (list)
  "The keys (of CSEL-KEY, but :ANY) one of which an element matching a
selector of LIST has; NIL when there are none (some selector has none)."
  (let ((keys '()))
    (dolist (complex list (nreverse keys))
      (let ((key (csel-key complex)))
        (cond ((eq key :universal) (return nil))
              ((and (consp key) (eq (car key) :any))
               (dolist (k (cdr key)) (pushnew k keys :test #'equal)))
              (t (pushnew key keys :test #'equal)))))))

;;; ---- querySelector

(defun query-selector-all (root selector)
  "The descendant elements of ROOT matching SELECTOR (a string or list)."
  (let ((list (if (stringp selector) (selector-list-from-string selector) selector))
        (*scope-element* (and (clairn/dom:element-p root) root))
        (result '()))
    (when (eq list :invalid) (error "invalid selector ~S" selector))
    (clairn/dom:do-descendants (d root)
      (when (and (clairn/dom:element-p d) (matches-selector-list-p list d))
        (push d result)))
    (nreverse result)))

(defun query-selector (root selector)
  (let ((list (if (stringp selector) (selector-list-from-string selector) selector))
        (*scope-element* (and (clairn/dom:element-p root) root)))
    (when (eq list :invalid) (error "invalid selector ~S" selector))
    (clairn/dom:do-descendants (d root nil)
      (when (and (clairn/dom:element-p d) (matches-selector-list-p list d))
        (return d)))))

(defun element-closest (element selector)
  (let ((list (if (stringp selector) (selector-list-from-string selector) selector)))
    (when (eq list :invalid) (error "invalid selector ~S" selector))
    (do ((e element (clairn/dom:node-parent e)))
        ((not (clairn/dom:element-p e)) nil)
      (when (matches-selector-list-p list e) (return e)))))

;;; ---- directionality (HTML: the dir attribute)

(defun dir-attribute-state (element)
  "The state of ELEMENT's dir attribute: :LTR, :RTL, :AUTO or NIL."
  (let ((v (clairn/dom:get-attribute element "dir")))
    (and v
         (let ((v (ascii-downcase v)))
           (cond ((string= v "ltr") :ltr)
                 ((string= v "rtl") :rtl)
                 ((string= v "auto") :auto)
                 (t nil))))))

(defun string-strong-direction (string)
  "The direction of the first strong character of STRING, or NIL."
  (dotimes (i (length string) nil)
    (let ((d (clairn/bidi:strong-direction (char-code (char string i)))))
      (when d (return d)))))

(defun html-named-p (element &rest names)
  (and (eq (clairn/dom:element-namespace element) :html)
       (clairn/dom:name-member (clairn/dom:element-local-name element) names)))

(defun auto-directionality (element)
  "The direction of the first strong character of ELEMENT's text (its
value for a text control), skipping the descendants whose direction is
their own, or NIL."
  (cond
    ((html-named-p element "input")
     (string-strong-direction (or (clairn/dom:get-attribute element "value") "")))
    ((html-named-p element "textarea")
     (string-strong-direction (clairn/dom:text-content element)))
    (t
     (let ((node (clairn/dom:node-first-child element)))
       (loop
         (when (null node) (return nil))
         (cond ((and (clairn/dom:element-p node)
                     (or (html-named-p node "bdi" "script" "style" "textarea")
                         (dir-attribute-state node)))
                (setf node (clairn/dom:next-skipping-children node element)))
               (t
                (when (clairn/dom:text-p node)
                  (let ((d (string-strong-direction (clairn/dom:text-data node))))
                    (when d (return d))))
                (setf node (clairn/dom:next-in-tree node element)))))))))

(defun element-directionality (element)
  "The directionality of ELEMENT: :LTR or :RTL."
  (do ((e element (clairn/dom:node-parent e)))
      ((not (clairn/dom:element-p e)) :ltr)
    (let ((state (dir-attribute-state e)))
      (cond ((member state '(:ltr :rtl)) (return state))
            ((or (eq state :auto) (html-named-p e "bdi"))
             (return (or (auto-directionality e) :ltr)))))))
