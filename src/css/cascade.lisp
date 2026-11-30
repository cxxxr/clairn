;;;; The cascade: which declarations apply to an element, and the computed
;;;; style that results.
;;;;
;;;; A STYLE-ENGINE holds the style sheets of a document and an index of
;;;; their rules.  STYLE-DOCUMENT computes the style of every element and
;;;; stores it in (clairn.dom:element-style element): a simple-vector
;;;; indexed by property, e.g. (style-ref style +display+).

(in-package :clairn.css)

(export '(*minimum-logical-font-size* timeline-offset-px style-engine make-style-engine style-engine-p engine-document engine-sheets
          engine-width engine-height engine-scripting engine-author-sheets
          engine-set-author-sheets engine-set-viewport engine-invalidate
          style-document compute-element-style element-computed-style
          pseudo-style style-custom-property initial-style
          computed-value-string property-value-string
          stylesheet-import-rules font-face-rules keyframes-rules
          style-display style-none-p used-color
          update-container-sizes update-container-scroll-states restyle-containers
          engine-containers engine-scroll-progress))

;;; ---- the index of rules

(defstruct (entry (:constructor make-entry (csel rule origin layer position
                                             &optional conditions)))
  csel
  rule
  (conditions '())           ; the CONTAINER-QUERYs of the @container rules around it
  (origin 0 :type fixnum)    ; 0 user agent, 1 user, 2 presentational hints, 3 author,
                             ; 4 author from outside the shadow tree (::part())
  (layer 0 :type fixnum)     ; rank of the cascade layer (unlayered: the highest)
  (position 0 :type fixnum)) ; order of appearance

(defconstant +unlayered+ 1000000)

(defstruct (rule-index (:conc-name index-))
  (ids (make-hash-table :test 'equal))
  (classes (make-hash-table :test 'eq))
  (tags (make-hash-table :test 'eq))
  (universal '())
  (count 0 :type fixnum)
  (layers (make-hash-table :test 'equal))   ; layer name -> rank
  (font-faces '())
  (keyframes '())
  (property-rules '())                      ; @property, the last first
  (registered nil))                         ; name -> REGISTERED-PROPERTY

(defstruct (style-engine (:conc-name engine-) (:constructor %make-style-engine))
  document
  (ua-sheets '())
  (author-sheets '())
  (index nil)
  ;; query containers: element -> the size of its content box, (width . height)
  ;; in px, at the last layout (NIL before it has been laid out)
  (containers (make-hash-table :test 'eq))
  ;; the containers that a container query or a cq unit has looked at
  (queried (make-hash-table :test 'eq))
  ;; scroll-state containers: element -> its scroll state (container.lisp)
  (scroll-states (make-hash-table :test 'eq))
  (width 1280d0)
  (height 720d0)
  (resolution 1d0)            ; the *device-pixel-ratio* the index was made for
  (scripting nil)
  (root-font-size 16d0)
  (generation 0 :type fixnum)
  ;; ---- animations (animation.lisp)
  (animations '())           ; the animations that are not idle, oldest first
  (animation-ids (make-hash-table))   ; id -> ANIM, for the scripts
  (animation-hook nil)       ; called when animations need the timeline to run
  (animations-live nil)      ; true: shown at the current time (a window); else settled
  (time-origin (clairn.platform:current-time-ms))   ; ms: the zero of the document timeline
  (clock nil)                ; NIL, or a function giving the timeline time (ms) instead
  ;; NIL, or a function of an element, its timeline (an item of
  ;; animation-timeline: (:scroll SCROLLER AXIS), (:view AXIS INSET) or a
  ;; name) and its range (START . END, items of animation-range-start and
  ;; -end): how far the timeline is in the range, 0 at its start and 1 at
  ;; its end (beyond them outside), or NIL when the timeline is inactive
  ;; (no scroll container, or one that does not overflow), or :UNRESOLVED
  ;; for a name that no timeline has
  (scroll-progress nil)
  (keyframes-cache (make-hash-table :test 'eq)))

(defvar *ua-sheet* nil)

(defvar *animated-custom-properties* nil
  "The custom properties (VARS) that CASCADE-AND-COMPUTE gives the element:
those with the values of its animations.")
(defvar *quirks-sheet* nil)
(defvar *noscript-sheet* nil)
(defvar *json-document-sheet* nil)

(defun ua-sheets (quirks scripting &optional json)
  "The user-agent sheets of a document.  JSON: it shows a JSON response."
  (unless *ua-sheet*
    (setf *ua-sheet* (parse-stylesheet *ua-stylesheet-source* :origin :user-agent)
          *quirks-sheet* (parse-stylesheet *quirks-stylesheet-source* :origin :user-agent)
          *noscript-sheet* (parse-stylesheet *noscript-source* :origin :user-agent)
          *json-document-sheet* (parse-stylesheet *json-document-source* :origin :user-agent)))
  (append (list *ua-sheet*)
          (and quirks (list *quirks-sheet*))
          (and (not scripting) (list *noscript-sheet*))
          (and json (list *json-document-sheet*))))

(defun make-style-engine (document &key (author-sheets '()) (width 1280d0) (height 720d0)
                                     scripting)
  (%make-style-engine
   :document document
   :ua-sheets (ua-sheets (eq (clairn.dom:document-mode document) :quirks) scripting
                         (json-mime-type-p (clairn.dom:document-content-type document)))
   :author-sheets author-sheets
   :width (coerce width 'double-float)
   :height (coerce height 'double-float)
   :scripting scripting))

(defun engine-sheets (engine)
  (append (engine-ua-sheets engine) (engine-author-sheets engine)))

(defun engine-invalidate (engine)
  "Forget the rule index (after sheets or the viewport changed)."
  (setf (engine-index engine) nil)
  ;; (the scripts may have changed the keyframes of a @keyframes rule)
  (clrhash (engine-keyframes-cache engine))
  (incf (engine-generation engine)))

(defun engine-set-author-sheets (engine sheets)
  (setf (engine-author-sheets engine) sheets)
  (engine-invalidate engine))

(defun engine-set-viewport (engine width height)
  (setf (engine-width engine) (coerce width 'double-float)
        (engine-height engine) (coerce height 'double-float))
  (engine-invalidate engine))

(defun layer-rank (index name)
  "The rank of the cascade layer NAME (declared now if it is new)."
  (let ((table (index-layers index)))
    (or (gethash name table)
        (setf (gethash name table) (hash-table-count table)))))

(defun layer-names-of (prelude)
  "The dotted layer names in an @layer prelude: a list of strings."
  (mapcar (lambda (part)
            (remove #\Space (serialize-component-values part)))
          (split-on-comma prelude)))

(defun add-entry (index entry)
  (let ((key (csel-key (entry-csel entry))))
    (cond ((eq key :universal) (push entry (index-universal index)))
          (t (ecase (car key)
               (:id (push entry (gethash (cdr key) (index-ids index))))
               (:class (push entry (gethash (cdr key) (index-classes index))))
               (:tag (push entry (gethash (cdr key) (index-tags index)))))))))

(defvar *rule-conditions* '()
  "The container queries of the @container rules around the rules being
indexed, and :STARTING-STYLE in @starting-style.")

(defvar *starting-style* nil
  "True while the rules in @starting-style apply (for the starting style of
an element that gets its first style, or is shown again).")

(defvar *before-change-style* nil
  "The starting style of the element whose style is being computed, when it
has one: its transitions start from it (ANIMATE-OWN-STYLE).")

(defun index-rules (index rules origin layer layer-name)
  (dolist (rule rules)
    (cond
      ((style-rule-p rule)
       (dolist (csel (rule-selectors rule))
         (add-entry index (make-entry csel rule origin layer (incf (index-count index))
                                      *rule-conditions*)))
       (when (style-rule-has-nested rule)
         (index-rules index (style-rule-children rule) origin layer layer-name)))
      ((at-rule-p rule)
       (let ((name (at-rule-name rule)))
         (cond
           ((string= name "media")
            (when (media-matches-p (at-rule-prelude rule))
              (index-rules index (at-rule-rules rule) origin layer layer-name)))
           ((string= name "supports")
            (when (supports-condition-p (at-rule-prelude rule))
              (index-rules index (at-rule-rules rule) origin layer layer-name)))
           ((string= name "layer")
            (let ((names (layer-names-of (at-rule-prelude rule))))
              (flet ((full (n) (if layer-name (concat layer-name "." n) n)))
                (cond ((at-rule-has-block rule)
                       (let* ((n (full (if (and names (plusp (length (first names))))
                                           (first names)
                                           (format nil "<anonymous ~D>"
                                                   (incf (index-count index))))))
                              (rank (layer-rank index n)))
                         (index-rules index (at-rule-rules rule) origin rank n)))
                      (t (dolist (n names) (layer-rank index (full n))))))))
           ((string= name "import")
            ;; the imported sheet's rules were put in AT-RULE-RULES by the loader
            (when (at-rule-rules rule)
              (multiple-value-bind (media import-layer) (import-conditions rule)
                (when (media-matches-p media)
                  (if import-layer
                      (let ((rank (layer-rank index import-layer)))
                        (index-rules index (at-rule-rules rule) origin rank import-layer))
                      (index-rules index (at-rule-rules rule) origin layer layer-name))))))
           ((string= name "container")
            (let ((query (parse-container-prelude (at-rule-prelude rule)
                                                 (at-rule-prelude-texts rule))))
              (when query
                (let ((*rule-conditions* (append *rule-conditions* (list query))))
                  (index-rules index (at-rule-rules rule) origin layer layer-name)))))
           ((string= name "starting-style")
            (let ((*rule-conditions* (append *rule-conditions* (list :starting-style))))
              (index-rules index (at-rule-rules rule) origin layer layer-name)))
           ((member name '("scope" "document") :test #'string=)
            (when (member name '("scope") :test #'string=)
              (index-rules index (at-rule-rules rule) origin layer layer-name)))
           ((string= name "font-face") (push rule (index-font-faces index)))
           ((string= name "property") (push rule (index-property-rules index)))
           ((or (string= name "keyframes") (string= name "-webkit-keyframes"))
            (push rule (index-keyframes index)))))))))

(defun import-conditions (rule)
  "For an @import rule: the media query list after the URL, and the layer
name if it has layer() (\"\" for an anonymous layer)."
  (let ((values (rest (strip-ws (at-rule-prelude rule)))) (layer nil))
    (setf values (strip-ws values))
    (cond ((ident-is (first values) "layer")
           (setf layer (format nil "<import ~D>" (rule-order rule)))
           (pop values))
          ((and (fn-p (first values)) (string= (fn-name (first values)) "layer"))
           (setf layer (remove #\Space (serialize-component-values (fn-args (first values)))))
           (pop values)))
    (setf values (strip-ws values))
    (when (and (fn-p (first values)) (string= (fn-name (first values)) "supports"))
      (pop values))
    (values (strip-ws values) layer)))

(defun stylesheet-import-rules (sheet)
  "The @import rules of SHEET with their URLs: a list of (rule . url-string)."
  (let ((result '()))
    (dolist (rule (stylesheet-rules sheet) (nreverse result))
      (cond ((and (at-rule-p rule) (string= (at-rule-name rule) "import"))
             (let* ((first (first (at-rule-prelude rule)))
                    (url (cond ((and (consp first) (member (car first) '(:string :url)))
                                (cdr first))
                               ((and (fn-p first) (string= (fn-name first) "url"))
                                (let ((arg (first (strip-ws (fn-args first)))))
                                  (and (consp arg) (eq (car arg) :string) (cdr arg))))
                               (t nil))))
               (when url (push (cons rule url) result))))
            ((and (at-rule-p rule)
                  (member (at-rule-name rule) '("charset" "layer") :test #'string=)))
            (t (return (nreverse result)))))))

(defun ensure-index (engine)
  ;; (the zoom of the page changes the resolution media features)
  (unless (= (engine-resolution engine) *device-pixel-ratio*)
    (setf (engine-resolution engine) *device-pixel-ratio*)
    (engine-invalidate engine))
  (or (engine-index engine)
      (let ((index (make-rule-index))
            (*media-width* (engine-width engine))
            (*media-height* (engine-height engine)))
        (dolist (sheet (engine-sheets engine))
          (unless (or (stylesheet-disabled sheet)
                      (not (media-matches-p (stylesheet-media sheet))))
            (index-rules index (stylesheet-rules sheet)
                         (ecase (stylesheet-origin sheet)
                           (:user-agent 0) (:user 1) (:author 3))
                         +unlayered+ nil)))
        (setf (index-font-faces index) (nreverse (index-font-faces index)))
        (setf (engine-index engine) index))))

;;; ---- the rules of shadow trees
;;;
;;; The elements of a shadow tree see the user agent sheet and the style
;;; sheets of their own tree (its <style> elements, and what clairn.script
;;; puts under :ADOPTED-CSS-SHEETS in the plist of the root), not those of
;;; the document.

(defvar *shadow-scope-index* nil
  "The rule index for the elements of the shadow tree being styled, or NIL.")

(defun shadow-root-sheets (root)
  "The style sheets of the shadow tree under ROOT (parsed once per text)."
  (let ((sheets '()))
    (clairn.dom:do-descendants (d root)
      (when (and (clairn.dom:element-p d)
                 (string= (clairn.dom:element-local-name d) "style"))
        (let ((text (clairn.dom:text-content d))
               (cache (getf (clairn.dom:node-plist d) :sheet-cache)))
          (unless (and cache (stringp (car cache)) (string= (car cache) text))
            ;; url()s resolve against the document's URL, as in its
            ;; own <style> elements
            (setf cache (cons text (let* ((doc (clairn.dom:node-document d))
                                          (*base-url* (and doc (clairn.dom:document-url doc))))
                                     (parse-stylesheet text :owner d :url *base-url*)))
                  (getf (clairn.dom:node-plist d) :sheet-cache) cache))
          (push (cdr cache) sheets))))
    (append (nreverse sheets)
            (copy-list (getf (clairn.dom:node-plist root) :adopted-css-sheets)))))

(defun build-rule-index (engine sheets)
  (let ((index (make-rule-index))
        (*media-width* (engine-width engine))
        (*media-height* (engine-height engine)))
    (dolist (sheet sheets)
      (unless (or (stylesheet-disabled sheet)
                  (not (media-matches-p (stylesheet-media sheet))))
        (index-rules index (stylesheet-rules sheet)
                     (ecase (stylesheet-origin sheet)
                       (:user-agent 0) (:user 1) (:author 3))
                     +unlayered+ nil)))
    index))

(defvar *ua-only-index* nil "(engine generation . index): the index of the user agent sheets alone.")

(defun shadow-root-index (engine root)
  "The rule index for the shadow tree under ROOT (cached until its sheets
or the engine change)."
  (let ((sheets (shadow-root-sheets root)))
    (if (null sheets)
        (if (and *ua-only-index* (eq (first *ua-only-index*) engine)
                 (eql (second *ua-only-index*) (engine-generation engine)))
            (third *ua-only-index*)
            (let ((index (build-rule-index engine (engine-ua-sheets engine))))
              (setf *ua-only-index* (list engine (engine-generation engine) index))
              index))
        (let ((cache (getf (clairn.dom:node-plist root) :shadow-index)))
          (if (and cache (eq (first cache) engine)
                   (eql (second cache) (engine-generation engine))
                   (equal (third cache) sheets))
              (fourth cache)
              (let ((index (build-rule-index engine (append (engine-ua-sheets engine) sheets))))
                (setf (getf (clairn.dom:node-plist root) :shadow-index)
                      (list engine (engine-generation engine) sheets index))
                index))))))

(defun element-shadow-root (element)
  (let ((plist (clairn.dom:node-plist element)))
    (and plist (getf plist :shadow-root))))

(defun host-scoped-entries (engine host element)
  "The entries of the shadow tree of HOST that match ELEMENT (the host
itself, or one of its children) only because of :host or ::slotted()."
  (let* ((root (element-shadow-root host))
         (sheets (and root (shadow-root-sheets root))))
    (and sheets
         (let ((index (shadow-root-index engine root)))
           (remove-if (lambda (entry)
                        (or (zerop (entry-origin entry))
                            (let ((*shadow-host* nil))
                              (matches-csel-p (entry-csel entry) element))))
                      (let ((*shadow-host* host))
                        (matching-entries index element)))))))

(defun assigned-slot-style (host child)
  "The style of the slot of HOST's shadow tree that the child CHILD of HOST
is assigned to, or NIL."
  (let ((root (element-shadow-root host))
        (name (or (and (clairn.dom:element-p child) (clairn.dom:get-attribute child "slot")) "")))
    (and root
         (clairn.dom:do-descendants (d root)
           (when (and (clairn.dom:element-p d)
                      (string= (clairn.dom:element-local-name d) "slot")
                      (string= (or (clairn.dom:get-attribute d "name") "") name))
             (return (clairn.dom:element-style d)))))))

(defun exported-part-names (host names)
  "The part names that the names NAMES of the shadow tree of HOST have in
the tree of HOST, by its exportparts attribute (\"inner: outer, name\")."
  (let ((attribute (clairn.dom:get-attribute host "exportparts")) (result '()))
    (when attribute
      (let ((start 0) (n (length attribute)))
        (loop
          (let* ((comma (or (position #\, attribute :start start) n))
                 (item (subseq attribute start comma))
                 (colon (position #\: item))
                 (inner (split-ascii-whitespace (if colon (subseq item 0 colon) item)))
                 (outer (if colon (split-ascii-whitespace (subseq item (1+ colon))) inner)))
            ;; an item is one name, or two separated by a colon
            (when (and (= (length inner) 1) (= (length outer) 1)
                       (member (first inner) names :test #'string=))
              (pushnew (first outer) result :test #'string=))
            (when (>= comma n) (return))
            (setf start (1+ comma))))))
    result))

(defun part-entry-copy (entry origin)
  "ENTRY, a ::part() rule that matches, as an entry of ORIGIN for the element
of the shadow tree, or for its pseudo-element when one follows ::part().
The copies are kept: the pseudo-element entries of an element are compared
\(by identity) to find what changed."
  (let* ((csel (entry-csel entry))
         (cell (find-if (lambda (c) (and (eq (first c) entry) (eql (second c) origin)))
                        (csel-part-copies csel))))
    (if cell
        (cddr cell)
        (let ((copy (copy-entry entry))
              (pseudo (csel-part-pseudo-element csel)))
          (setf (entry-origin copy) origin
                (entry-conditions copy) '())
          (when pseudo
            (let ((c (copy-csel csel)))
              (setf (csel-pseudo-element c) pseudo
                    (csel-part-copies c) '())
              (setf (entry-csel copy) c)))
          (push (list* entry origin copy) (csel-part-copies csel))
          copy))))

(defun part-entries (engine element)
  "The ::part() entries that match ELEMENT, an element of a shadow tree: of
the host of its tree, and of the hosts further out that its part names are
exported to (exportparts).  They are entries of origin 4 and more, more for
a host further out: the rules of an outer tree win over those of an inner
one (and lose to them when important)."
  (let ((host *shadow-host*)
        (attribute (clairn.dom:get-attribute element "part"))
        (result '()))
    (when attribute
      (let ((parts (split-ascii-whitespace attribute)) (origin 4))
        (loop while (and host parts)
              do (dolist (entry (getf (clairn.dom:node-plist host) :pseudo-entries))
                   (let ((csel (entry-csel entry)))
                     (when (and (eq (csel-pseudo-element csel) :part)
                                (every (lambda (name) (member name parts :test #'string=))
                                       (csel-part-names csel))
                                (every (lambda (test) (funcall test element))
                                       (csel-part-tests csel))
                                (or (null (entry-conditions entry))
                                    (container-conditions-hold-p
                                     engine (entry-conditions entry) host t)))
                       (push (part-entry-copy entry origin) result))))
                 (setf parts (exported-part-names host parts)
                       origin (1+ origin)
                       host (let ((root (clairn.dom:node-root host)))
                              (and (clairn.dom:document-fragment-p root)
                                   (clairn.dom:document-fragment-host root)))))))
    result))

(defun font-face-rules (engine) (index-font-faces (ensure-index engine)))
(defun keyframes-rules (engine) (index-keyframes (ensure-index engine)))

;;; ---- matching

(defun matching-entries (index element)
  "The entries whose selector matches ELEMENT (any pseudo-element), unsorted."
  (let ((result '()) (filter (ancestor-filter element)))
    (flet ((try (entries)
             (dolist (entry entries)
               (let ((csel (entry-csel entry)))
                 (when (and (ancestor-filter-admits-p filter csel)
                            (matches-csel-p csel element))
                   (push entry result))))))
      (declare (inline try))
      (let ((id (clairn.dom:element-id element)))
        (when id
          (if *quirks-mode*
              (maphash (lambda (k v) (when (ascii-equal k id) (try v))) (index-ids index))
              (try (gethash id (index-ids index))))))
      (dolist (class (clairn.dom:element-class-list element))
        (if *quirks-mode*
            (maphash (lambda (k v) (when (ascii-equal k class) (try v))) (index-classes index))
            (try (gethash class (index-classes index)))))
      (try (gethash (clairn.dom:element-local-name element) (index-tags index)))
      (unless (eq (clairn.dom:element-namespace element) :html)
        ;; foreign element names keep their case; tag keys are lowercase
        (let ((lower (ascii-downcase (clairn.dom:element-local-name element))))
          (unless (eq lower (clairn.dom:element-local-name element))
            (try (gethash (clairn.dom:intern-name lower) (index-tags index))))))
      (try (index-universal index)))
    result))

(defun entry< (a b)
  (let ((oa (entry-origin a)) (ob (entry-origin b)))
    (cond ((/= oa ob) (< oa ob))
          ((/= (entry-layer a) (entry-layer b)) (< (entry-layer a) (entry-layer b)))
          (t
           (let ((sa (csel-specificity (entry-csel a))) (sb (csel-specificity (entry-csel b))))
             (if (/= sa sb)
                 (< sa sb)
                 (< (entry-position a) (entry-position b))))))))

(defun entry-important< (a b)
  ;; for !important declarations origins and layers apply in reverse
  (let ((oa (entry-origin a)) (ob (entry-origin b)))
    (cond ((/= oa ob) (> oa ob))
          ((/= (entry-layer a) (entry-layer b)) (> (entry-layer a) (entry-layer b)))
          (t
           (let ((sa (csel-specificity (entry-csel a))) (sb (csel-specificity (entry-csel b))))
             (if (/= sa sb)
                 (< sa sb)
                 (< (entry-position a) (entry-position b))))))))

;;; ---- custom properties and var()

;;; ---- registered custom properties (@property)
;;;
;;; A custom property registered with @property has a type (its syntax), an
;;; initial value, and inherits or not.  As Chrome: the root element (and an
;;; element without a parent) has the initial values; an element whose
;;; parent has another value of a property that does not inherit gets its
;;; initial value (CASCADE-AND-COMPUTE); an animation interpolates a value
;;; of a type that has one (APPLY-KEYFRAME-VARS).

(defstruct (registered-property (:conc-name registered-))
  name
  syntax              ; :length :number :integer :percentage :length-percentage
                      ; :angle :color, :universal (*), or :other
  inherits
  initial             ; component values, or NIL
  initial-text)

(defparameter *registered-syntaxes*
  '(("<length>" . :length) ("<number>" . :number) ("<integer>" . :integer)
    ("<percentage>" . :percentage) ("<length-percentage>" . :length-percentage)
    ("<angle>" . :angle) ("<color>" . :color) ("*" . :universal)))

(defun parse-property-rule (rule)
  "The REGISTERED-PROPERTY of the @property RULE, or NIL when it is not valid."
  (let* ((prelude (strip-ws (at-rule-prelude rule)))
         (name (and (ident-p (first prelude)) (null (rest prelude))
                    (string-prefix-p "--" (ident-name (first prelude)))
                    (ident-name (first prelude))))
         syntax inherits (inherits-p nil) initial)
    (when name
      (dolist (decl (at-rule-declarations rule))
        (let ((values (strip-ws (decl-value decl))))
          (cond ((string= (decl-name decl) "syntax")
                 (let ((v (first values)))
                   (setf syntax
                         (and (consp v) (eq (car v) :string) (null (rest values))
                              (let ((text (string-trim " " (cdr v))))
                                (or (cdr (assoc text *registered-syntaxes* :test #'string=))
                                    (and (plusp (length text)) :other)))))))
                ((string= (decl-name decl) "inherits")
                 (cond ((and (ident-is (first values) "true") (null (rest values)))
                        (setf inherits t inherits-p t))
                       ((and (ident-is (first values) "false") (null (rest values)))
                        (setf inherits nil inherits-p t))))
                ((string= (decl-name decl) "initial-value")
                 (setf initial values)))))
      (when (and syntax inherits-p)
        (let ((value (and initial (not (member syntax '(:universal :other)))
                          (let ((*em* 16d0) (*rem* 16d0) (*vw* 0d0) (*vh* 0d0))
                            (registered-typed-value syntax initial)))))
          (cond ((member syntax '(:universal :other))
                 (make-registered-property :name name :syntax syntax :inherits inherits
                                           :initial initial
                                           :initial-text (and initial
                                                              (serialize-component-values
                                                               initial))))
                (value
                 (let ((text (registered-typed-text syntax value)))
                   (make-registered-property :name name :syntax syntax :inherits inherits
                                             :initial (registered-text-values text)
                                             :initial-text text)))
                (t nil)))))))

(defun registered-properties (engine)
  "The registered custom properties of ENGINE: a table of name ->
REGISTERED-PROPERTY (the last valid @property of a name)."
  (let ((index (ensure-index engine)))
    (or (index-registered index)
        (setf (index-registered index)
              (let ((table (make-hash-table :test 'equal)))
                (dolist (rule (reverse (index-property-rules index)) table)
                  (let ((registered (parse-property-rule rule)))
                    (when registered
                      (setf (gethash (registered-name registered) table) registered)))))))))

(defun registered-text-values (text)
  "The component values of TEXT."
  (let ((tokens (tokenize text)))
    (strip-ws (parse-component-values tokens 0 (length tokens)))))

(defun registered-typed-value (syntax values)
  "The computed value of the component VALUES for the type SYNTAX (lengths
in px, angles in deg; a length-percentage as (px . percent)), or NIL."
  (let ((v (and values (null (rest (strip-ws values))) (first (strip-ws values)))))
    (when v
      (case syntax
        (:length (let ((l (parse-length v)))
                   (and l (let ((c (compute-length l))) (and (realp c) (dfloat* c))))))
        ((:number :integer)
         (let ((n (parse-number-value v)))
           (cond ((realp n) (if (eq syntax :integer) (and (integerp n) n) (dfloat* n)))
                 ((calc-p n) (let ((x (eval-calc-tree (calc-tree n) nil)))
                               (and x (if (eq syntax :integer) (round x) x))))
                 (t nil))))
        (:percentage (and (token-percentage-p v) (dfloat* (cdr v))))
        (:length-percentage
         (let ((l (parse-length-percentage v)))
           (cond ((null l) nil)
                 ((pct-p l) (cons 0d0 (dfloat* (pct-value l))))
                 ((calc-p l)
                  (let ((px (eval-calc-tree (calc-tree l) 0d0))
                        (hundred (eval-calc-tree (calc-tree l) 100d0)))
                    (and px hundred (cons px (- hundred px)))))
                 (t (let ((c (compute-length l))) (and (realp c) (cons (dfloat* c) 0d0)))))))
        (:angle (and (token-dimension-p v) (member (keyword-of (cddr v)) *angle-units*)
                     (dim-px (make-dim (cadr v) (keyword-of (cddr v))))))
        (:color (let ((c (parse-color v))) (and (color-p c) c)))
        (t nil)))))

(defun dfloat* (x) (coerce x 'double-float))

(defun registered-typed-text (syntax value)
  "VALUE of the type SYNTAX as getComputedStyle gives it."
  (ecase syntax
    (:length (concat (format-px value) "px"))
    (:number (format-px value))
    (:integer (format nil "~D" value))
    (:percentage (concat (format-px value) "%"))
    (:length-percentage
     (destructuring-bind (px . pct) value
       (cond ((zerop pct) (concat (format-px px) "px"))
             ((zerop px) (concat (format-px pct) "%"))
             (t (format nil "calc(~A% ~A ~Apx)" (format-px pct) (if (minusp px) "-" "+")
                        (format-px (abs px)))))))
    (:angle (concat (format-px value) "deg"))
    (:color (color-string value))))

(defstruct (vars (:constructor make-vars (table parent &optional texts)))
  table                      ; name -> component values, or :invalid
  parent
  texts)                     ; name -> the value as written, or (:var . text)
                             ; when it has var(), or NIL

(defun lookup-var (vars name)
  (loop while vars
        do (multiple-value-bind (value found) (gethash name (vars-table vars))
             (when found (return (if (eq value :invalid) nil value))))
           (setf vars (vars-parent vars))))

;; The environment variables a desktop Chrome defines, all 0px: the safe
;; area of a screen without notches and the virtual keyboard, which is not
;; shown.  (env() of another name, such as titlebar-area-x outside an
;; installed app, takes its fallback.)
(defun zero-env-variable-p (name)
  (member name '("safe-area-inset-top" "safe-area-inset-right"
                 "safe-area-inset-bottom" "safe-area-inset-left"
                 "safe-area-max-inset-top" "safe-area-max-inset-right"
                 "safe-area-max-inset-bottom" "safe-area-max-inset-left"
                 "keyboard-inset-top" "keyboard-inset-right"
                 "keyboard-inset-bottom" "keyboard-inset-left"
                 "keyboard-inset-width" "keyboard-inset-height")
          :test #'string=))

(defun substitute-vars (values vars &optional (depth 0))
  "VALUES with var() replaced; :INVALID when a variable is missing and has
no fallback."
  (when (> depth 40) (return-from substitute-vars :invalid))
  (let ((result '()))
    (dolist (v values (nreverse result))
      (cond
        ((and (fn-p v) (string= (fn-name v) "var"))
         (let* ((args (strip-ws (fn-args v)))
                (name (first args))
                (comma (position #\, args))
                (value (and (ident-p name) (lookup-var vars (ident-name name)))))
           (cond (value
                  (dolist (x value) (push x result)))
                 (comma
                  (let ((fallback (substitute-vars (strip-ws (nthcdr (1+ comma) args))
                                                   vars (1+ depth))))
                    (when (eq fallback :invalid) (return :invalid))
                    (dolist (x fallback) (push x result))))
                 (t (return :invalid)))))
        ((and (fn-p v) (string= (fn-name v) "env"))
         (let* ((args (strip-ws (fn-args v)))
                (name (first args))
                (comma (position #\, args)))
           (cond ((and (ident-p name) (zero-env-variable-p (ident-name name)))
                  (push (cons :dimension (cons 0 "px")) result))
                 (comma
                  (let ((fallback (substitute-vars (strip-ws (nthcdr (1+ comma) args))
                                                   vars (1+ depth))))
                    (when (eq fallback :invalid) (return :invalid))
                    (dolist (x fallback) (push x result))))
                 (t (return :invalid)))))
        ((and (consp v) (member (car v) '(:fn :block))
              (contains-var-p (cddr v)))
         (let ((inner (substitute-vars (cddr v) vars (1+ depth))))
           (when (eq inner :invalid) (return :invalid))
           (push (list* (car v) (cadr v) inner) result)))
        (t (push v result))))))

(defun make-element-vars (declared parent-vars)
  "The custom properties of an element that declares DECLARED, a list of
(name component-values . text-or-nil) in cascade order (later wins)."
  (let ((table (make-hash-table :test 'equal))
        (texts nil)
        (vars nil)
        (resolving '()))
    (dolist (entry declared)
      (let* ((pair (cons (first entry) (second entry)))
             (text (cddr entry))
             (value (strip-ws (cdr pair)))
             (keyword (and value (null (cdr value)) (ident-p (first value))
                           (first value))))
        ;; the CSS-wide keywords: initial is the guaranteed-invalid value,
        ;; inherit and unset take the value of the parent
        (cond ((and keyword (ident-is keyword "initial"))
               (setf (gethash (car pair) table) :invalid))
              ((and keyword (or (ident-is keyword "inherit") (ident-is keyword "unset")))
               (remhash (car pair) table))
              (t (setf (gethash (car pair) table) (cons :raw (cdr pair)))))
        (cond ((and text (not (eq (gethash (car pair) table :none) :none)))
               (unless texts (setf texts (make-hash-table :test 'equal)))
               (setf (gethash (car pair) texts)
                     (if (contains-var-p (cdr pair)) (cons :var text) text)))
              (texts (remhash (car pair) texts)))))
    (setf vars (make-vars table parent-vars texts))
    (labels ((resolve (name)
               (multiple-value-bind (value found) (gethash name table)
                 (cond ((not found) (lookup-var parent-vars name))
                       ((eq value :invalid) nil)
                       ((and (consp value) (eq (car value) :raw))
                        (cond ((member name resolving :test #'string=)
                               (setf (gethash name table) :invalid)
                               nil)
                              ((not (contains-var-p (cdr value)))
                               (setf (gethash name table) (cdr value)))
                              (t
                               (push name resolving)
                               (let ((result (substitute-own (cdr value))))
                                 (pop resolving)
                                 (setf (gethash name table) result)
                                 (if (eq result :invalid) nil result)))))
                       (t value))))
             (substitute-own (values)
               ;; like SUBSTITUTE-VARS, resolving names of this element first
               (let ((result '()))
                 (dolist (v values (nreverse result))
                   (cond
                     ((and (fn-p v) (string= (fn-name v) "var"))
                      (let* ((args (strip-ws (fn-args v)))
                             (name (first args))
                             (comma (position #\, args))
                             (value (and (ident-p name) (resolve (ident-name name)))))
                        (cond (value (dolist (x value) (push x result)))
                              (comma
                               (let ((fallback (substitute-own
                                                (strip-ws (nthcdr (1+ comma) args)))))
                                 (when (eq fallback :invalid) (return :invalid))
                                 (dolist (x fallback) (push x result))))
                              (t (return :invalid)))))
                     ((and (consp v) (member (car v) '(:fn :block))
                           (contains-var-p (cddr v)))
                      (let ((inner (substitute-own (cddr v))))
                        (when (eq inner :invalid) (return :invalid))
                        (push (list* (car v) (cadr v) inner) result)))
                     (t (push v result)))))))
      (dolist (pair declared)
        (resolve (car pair))))
    vars))

;;; Two styles are compared (EQUALP) on each restyle of each element.  Their
;;; custom properties are VARS made again for each element that declares
;;; some, and the elements below share them: EQUALP compared the tables of
;;; all the ancestors again for each element (on a page with a thousand
;;; variables, most of the time of the restyle).  A VARS does not change
;;; once made (MAKE-ELEMENT-VARS), so the answer for a pair is kept.

(defvar *same-vars* '()
  "The pairs of VARS compared last: a list of (a b . same-p).")

(defun same-vars-p (a b)
  "(EQUALP A B) for two values of the custom properties (VARS or NIL)."
  (when (eq a b) (return-from same-vars-p t))
  (unless (and (vars-p a) (vars-p b)) (return-from same-vars-p (equalp a b)))
  (dolist (entry *same-vars*)
    (when (and (eq (car entry) a) (eq (cadr entry) b))
      (return-from same-vars-p (cddr entry))))
  (let ((same (loop for x = a then (vars-parent x)
                    for y = b then (vars-parent y)
                    do (cond ((eq x y) (return t))
                             ((not (and (vars-p x) (vars-p y))) (return (equalp x y)))
                             ((not (and (equalp (vars-table x) (vars-table y))
                                        (equalp (vars-texts x) (vars-texts y))))
                              (return nil))))))
    (push (list* a b same) *same-vars*)
    (when (> (length *same-vars*) 32)
      (setf *same-vars* (subseq *same-vars* 0 16)))
    same))

(defun same-style-p (old new)
  "(EQUALP OLD NEW) for two styles (or NIL)."
  (if (and (simple-vector-p old) (simple-vector-p new))
      (and (= (length old) (length new))
           (dotimes (i (length old) t)
             (let ((a (svref old i)) (b (svref new i)))
               (unless (or (eq a b)
                           (if (vars-p a) (same-vars-p a b) (equalp a b)))
                 (return nil)))))
      (equalp old new)))

(defun style-custom-property (style name)
  "The value (component values) of the custom property NAME, or NIL."
  (lookup-var (style-ref style +custom-properties+) name))

(defun style-custom-property-text (style name)
  "The value of the custom property NAME as written, or NIL when it is not
known (not set, or made with var())."
  (let ((vars (style-ref style +custom-properties+)))
    (loop while vars
          do (multiple-value-bind (value found) (gethash name (vars-table vars))
               (when found
                 (return (and (not (eq value :invalid)) (vars-texts vars)
                              (let ((text (gethash name (vars-texts vars))))
                                (and (stringp text) text))))))
             (setf vars (vars-parent vars)))))
(export '(style-custom-property-text style-custom-property-source-text))

;;; The text of a custom property with var() replaced, as Chrome keeps it
;;; (the container queries' style() compare it): the text as written, with
;;; each var() replaced by the text of the variable or of its fallback.

(defun var-text (vars name &optional (depth 0))
  "The text of the custom property NAME in VARS with var() replaced, NIL
when it is not known, or :INVALID when it has no value."
  (loop while vars
        do (multiple-value-bind (value found) (gethash name (vars-table vars))
             (when found
               (when (eq value :invalid) (return :invalid))
               (let ((text (and (vars-texts vars) (gethash name (vars-texts vars)))))
                 (return (cond ((stringp text) text)
                               ((consp text) (substitute-var-text (cdr text) vars (1+ depth)))
                               (t nil))))))
           (setf vars (vars-parent vars))
        finally (return :invalid)))

(defun substitute-var-text (text vars &optional (depth 0))
  "TEXT, the value of a custom property as written, with its var() replaced
by the text of the variables of VARS (VAR-TEXT), trimmed; NIL when the text
of one is not known (or TEXT has env()), :INVALID when one has no value and
no fallback."
  (when (> depth 40) (return-from substitute-var-text :invalid))
  (multiple-value-bind (tokens positions) (tokenize text :positions t)
    (let ((out (make-string-output-stream))
          (n (length tokens))
          (copied 0)
          (i 0))
      (flet ((closer (start)
               ;; the index of the ) that closes the function at START
               (let ((level 0))
                 (loop for j from start below n
                       for token = (svref tokens j)
                       do (cond ((or (eql token #\() (and (consp token) (eq (car token) :function)))
                                 (incf level))
                                ((eql token #\))
                                 (decf level)
                                 (when (zerop level) (return j))))
                       finally (return n)))))
        (loop while (< i n)
              do (let ((token (svref tokens i)))
                   (if (and (consp token) (eq (car token) :function)
                            (member (ascii-downcase (cdr token)) '("var" "env") :test #'string=))
                       (let* ((close (closer i))
                              (name-index (position :ws tokens :start (1+ i) :end close
                                                               :test-not #'eq))
                              (name (and name-index (svref tokens name-index)))
                              (comma (position #\, tokens :start (1+ i) :end close))
                              (value (and (string= (ascii-downcase (cdr token)) "var")
                                          (consp name) (eq (car name) :ident)
                                          (var-text vars (cdr name) depth))))
                         (when (or (null value) (and (eq value :invalid) (null comma)))
                           (return-from substitute-var-text (or value :invalid)))
                         (write-string text out :start copied :end (svref positions i))
                         (if (eq value :invalid)
                             (let ((fallback (substitute-var-text
                                              (subseq text (svref positions (1+ comma))
                                                      (svref positions close))
                                              vars (1+ depth))))
                               (unless (stringp fallback)
                                 (return-from substitute-var-text fallback))
                               (write-string fallback out))
                             (write-string value out))
                         (setf copied (svref positions (min n (1+ close)))
                               i (1+ close)))
                       (incf i)))))
      (write-string text out :start copied)
      (string-trim '(#\Space #\Tab #\Newline #\Return #\Page)
                   (get-output-stream-string out)))))

(defun style-custom-property-source-text (style name)
  "The text of the custom property NAME of STYLE with var() replaced, as
Chrome keeps it, or NIL when it is not known or it has no value."
  (let ((text (var-text (style-ref style +custom-properties+) name)))
    (and (stringp text) text)))

;;; ---- initial and inherited styles

(defvar *initial-style*
  (let ((style (make-array +prop-count+ :initial-element nil)))
    (loop for i from 2 below +prop-count+
          do (setf (svref style i) (prop-initial (svref *props* i))))
    ;; widths of borders whose style is none compute to 0
    (dolist (i (list +border-top-width+ +border-right-width+ +border-bottom-width+
                     +border-left-width+ +outline-width+))
      (setf (svref style i) 0d0))
    style))

(defun initial-style () (copy-seq *initial-style*))

(defparameter *medium-width-pairs*
  (list (cons +border-top-width+ +border-top-style+)
        (cons +border-right-width+ +border-right-style+)
        (cons +border-bottom-width+ +border-bottom-style+)
        (cons +border-left-width+ +border-left-style+)
        (cons +outline-width+ +outline-style+))
  "The widths of the borders and the outline, with their styles.")

(defvar *inherited-indices*
  (loop for i from 2 below +prop-count+
        when (prop-inherited (svref *props* i)) collect i))

(defun inherit-style (parent)
  (let ((style (copy-seq *initial-style*)))
    (declare (simple-vector style parent))
    (dolist (i *inherited-indices*)
      (setf (svref style i) (svref parent i)))
    (setf (svref style +custom-properties+) (svref parent +custom-properties+)
          (svref style +style-flags+) (svref parent +style-flags+))
    style))

;;; ---- computing one property

(defparameter *font-size-keywords*
  '((:xx-small . 0.5625d0) (:x-small . 0.625d0) (:small . 0.8125d0) (:medium . 1d0)
    (:large . 1.125d0) (:x-large . 1.5d0) (:xx-large . 2d0) (:xxx-large . 3d0)
    (:-webkit-xxx-large . 3d0)))

(defun monospace-only-p (family)
  (and family (null (cdr family)) (eq (car family) :monospace)))

(defun keyword-font-size (keyword family)
  (* (cdr (assoc keyword *font-size-keywords*))
     (if (monospace-only-p family) 13d0 16d0)))

(defvar *minimum-logical-font-size* 10d0
  "Font sizes that are not given as absolute lengths are not computed
smaller than this (Chrome's \"minimum logical font size\": 10 px in the
Japanese locale, 6 px in others).")

(declaim (inline font-flag font-specified-size))
(defun font-flag (style)
  "Where the font size of STYLE came from: a size keyword, :absolute or NIL."
  (car (svref style +style-flags+)))

(defun font-specified-size (style)
  "The font size of STYLE before the minimum was applied (what the font
sizes of its children are relative to)."
  (or (cdr (svref style +style-flags+)) (svref style +font-size+)))

(defun compute-font-size (specified style parent)
  "The computed font size.  Records in STYLE's flags slot where the size
came from (a size keyword, :absolute for an absolute length, or NIL) and
the size before the minimum was applied."
  (let* ((parent-size (if parent (font-specified-size parent) 16d0))
         (parent-flag (and parent (font-flag parent)))
         (flag (cond ((assoc specified *font-size-keywords*) specified)
                     ;; relative to the parent: as absolute as the parent's
                     ((or (member specified '(:larger :smaller))
                          (pct-p specified)
                          (and (dim-p specified)
                               (member (dim-unit specified)
                                       '(:em :ex :ch :cap :ic :lh :rem :rex :rch :rcap :ric
                                         :rlh))))
                      (if (eq parent-flag :absolute) :absolute nil))
                     ((calc-p specified)
                      (if (eq parent-flag :absolute) :absolute nil))
                     (t :absolute)))
         (size (cond ((assoc specified *font-size-keywords*)
                      (keyword-font-size specified (svref style +font-family+)))
                     ((eq specified :larger) (* parent-size 1.2d0))
                     ((eq specified :smaller) (/ parent-size 1.2d0))
                     ((pct-p specified) (* parent-size (pct-value specified) 0.01d0))
                     (t
                      (let ((*em* parent-size))
                        (let ((v (compute-length specified)))
                          (cond ((realp v) (max 0d0 (coerce v 'double-float)))
                                ((calc-p v) (or (resolve-lp v parent-size) parent-size))
                                (t parent-size))))))))
    (setf (svref style +style-flags+) (cons flag size))
    (if (and (plusp size) (< size *minimum-logical-font-size*) (not (eq flag :absolute)))
        *minimum-logical-font-size*
        size)))

(defun font-size-keyword (style)
  "The size keyword that the font size of STYLE came from, or NIL."
  (let ((flag (font-flag style)))
    (and (assoc flag *font-size-keywords*) flag)))

(defun compute-special (prop specified style parent)
  (ecase (prop-compute prop)
    (:color
     (if (eq specified :currentcolor)
         (if parent (svref parent +color+) +black+)
         specified))
    (:font-size (compute-font-size specified style parent))
    (:font-weight
     (let ((parent-weight (if parent (svref parent +font-weight+) 400)))
       (case specified
         (:bolder (cond ((< parent-weight 350) 400) ((< parent-weight 550) 700) (t 900)))
         (:lighter (cond ((< parent-weight 550) 100) ((< parent-weight 750) 400) (t 700)))
         (t (if (calc-p specified)
                (or (eval-calc-tree (calc-tree specified) nil) 400)
                specified)))))
    (:text-align
     (case specified
       ((:match-parent :-webkit-match-parent)
        (if parent (svref parent +text-align+) :start))
       (:-moz-center :-webkit-center)
       (t specified)))
    (:line-width
     ;; widths are snapped to whole device pixels (at least one)
     (let ((v (compute-length specified)))
       (cond ((not (realp v)) 0d0)
             ((<= v 0) 0d0)
             ((< v 1) 1d0)
             (t (ffloor (coerce v 'double-float))))))
    (:line-height
     (cond ((pct-p specified) (* (pct-value specified) 0.01d0 *em*))
           ((and (consp specified) (eq (car specified) :multiplier)) specified)
           (t (let ((v (compute-length specified)))
                (if (calc-p v) (or (resolve-lp v *em*) :normal) v)))))))

;;; ---- the cascade for one element

(defvar *cascaded* (make-array +prop-count+ :initial-element nil))
(defvar *cascaded-ua* (make-array +prop-count+ :initial-element nil))
;;; the order in which the values of *CASCADED* and *CASCADED-UA* were set
;;; (for the logical properties, which are put in place at the end)
(defvar *cascaded-order* (make-array +prop-count+ :initial-element 0))
(defvar *cascaded-ua-order* (make-array +prop-count+ :initial-element 0))

(defun cascaded-rtl-p (cascaded cascaded-ua parent)
  "Whether the element's direction is rtl, from its cascaded value."
  (let ((v (svref cascaded +direction+)))
    (when (member v '(:revert :revert-layer))
      (setf v (svref cascaded-ua +direction+)))
    (case v
      (:rtl t)
      ((:ltr :initial) nil)
      (t (and parent (eq (svref parent +direction+) :rtl))))))

(defun cascaded-writing-mode (cascaded cascaded-ua parent)
  "The element's writing-mode, from its cascaded value."
  (let ((v (svref cascaded +writing-mode+)))
    (when (member v '(:revert :revert-layer))
      (setf v (svref cascaded-ua +writing-mode+)))
    (cond ((member v '(:initial :unset :revert :revert-layer nil))
           (if (or (eq v :initial) (null parent)) :horizontal-tb (svref parent +writing-mode+)))
          ((keywordp v) v)
          (t (if parent (svref parent +writing-mode+) :horizontal-tb)))))

(defun style-attribute-declarations (element)
  "The declarations of ELEMENT's style attribute (cached on the element)."
  (let ((text (clairn.dom:get-attribute element "style")))
    (and text
         (let ((cache (getf (clairn.dom:node-plist element) :style-attribute)))
           (if (and cache (eq (car cache) text))
               (cdr cache)
               (let ((decls (let ((*base-url* (let ((doc (clairn.dom:node-document element)))
                                               (and doc (clairn.dom:document-url doc)))))
                              (parse-declaration-list text))))
                 (setf (getf (clairn.dom:node-plist element) :style-attribute)
                       (cons text decls))
                 decls))))))

(defun rule-base-url (rule)
  (let ((sheet (rule-sheet rule)))
    (and sheet (stylesheet-url sheet))))

(defun rule-url-referrer (rule)
  (let ((sheet (rule-sheet rule)))
    (and sheet (stylesheet-referrer sheet))))

(defun cascade-and-compute (engine element parent entries pseudo &optional extra)
  "Compute a style from the matched ENTRIES (sorted for normal
declarations).  PSEUDO: the style is for a pseudo-element (no style
attribute or hints).  PARENT is the parent's computed style, or NIL.
EXTRA: (PROP . specified value) entries above the normal declarations and
below the important ones (the values of a keyframe of an animation)."
  (declare (ignorable engine))
  (let ((cascaded *cascaded*) (cascaded-ua *cascaded-ua*)
        (order *cascaded-order*) (ua-order *cascaded-ua-order*) (counter 0)
        (touched '())
        (custom '())
        (logical '())               ; (prop value ua order), newest first
        (any-important nil)
        (document (clairn.dom:node-document element)))
    (declare (simple-vector cascaded cascaded-ua order ua-order) (fixnum counter))
    (labels ((set-value (prop value ua)
               (let ((i (prop-index prop)))
                 (unless (svref cascaded i) (push i touched))
                 (setf (svref cascaded i) value
                       (svref order i) (incf counter))
                 (when ua (setf (svref cascaded-ua i) value
                                (svref ua-order i) counter))))
             (apply-declarations (decls important ua base-url &optional referrer)
               (dolist (decl decls)
                 (when (decl-important decl)
                   (setf any-important t))
                 (when (eq (and (decl-important decl) t) important)
                   (if (and (> (length (decl-name decl)) 2)
                            (char= (char (decl-name decl) 0) #\-)
                            (char= (char (decl-name decl) 1) #\-))
                       (push (list* (decl-name decl) (decl-value decl) (decl-text decl))
                             custom)
                       (let ((expanded (if (eq (decl-parsed decl) :unparsed)
                                           (let ((*base-url* base-url)
                                                 (*url-referrer* referrer))
                                             (expand-declaration decl))
                                           (decl-parsed decl))))
                         (if (logical-property-name-p (decl-name decl))
                             (dolist (pair expanded)
                               (push (list (car pair) (cdr pair) ua (incf counter)) logical))
                             (dolist (pair expanded)
                               (set-value (car pair) (cdr pair) ua)))))))))
      ;; normal declarations: user agent, user, hints, author, style attribute
      (let ((hints-done pseudo))
        (flet ((do-hints ()
                 (unless hints-done
                   (setf hints-done t)
                   (dolist (pair (let ((*base-url* (and document
                                                        (clairn.dom:document-url document))))
                                   (presentational-hints element)))
                     (set-value (car pair) (cdr pair) nil)))))
          (dolist (entry entries)
            (when (>= (entry-origin entry) 3) (do-hints))
            (let ((rule (entry-rule entry)))
              (apply-declarations (style-rule-declarations rule) nil
                                  (< (entry-origin entry) 2)
                                  (rule-base-url rule) (rule-url-referrer rule))))
          (do-hints)))
      (let ((style-decls (and (not pseudo) (style-attribute-declarations element))))
        (when style-decls
          (apply-declarations style-decls nil nil
                              (and document (clairn.dom:document-url document))))
        (dolist (pair extra)
          (set-value (car pair) (cdr pair) nil))
        ;; important declarations
        (when any-important
          (dolist (entry (sort (copy-list entries) #'entry-important<))
            (when (>= (entry-origin entry) 3)
              (apply-declarations (style-rule-declarations (entry-rule entry)) t nil
                                  (rule-base-url (entry-rule entry))
                                  (rule-url-referrer (entry-rule entry)))))
          (when style-decls (apply-declarations style-decls t nil nil))
          (dolist (entry (sort (copy-list entries) #'entry-important<))
            (when (< (entry-origin entry) 3)
              (apply-declarations (style-rule-declarations (entry-rule entry)) t t
                                  (rule-base-url (entry-rule entry))
                                  (rule-url-referrer (entry-rule entry)))))))
      ;; the logical properties go to the side of the direction, unless a
      ;; later declaration set it
      (when logical
        (let ((rtl (cascaded-rtl-p cascaded cascaded-ua parent))
              (writing-mode (cascaded-writing-mode cascaded cascaded-ua parent)))
          (dolist (entry (reverse logical))
            (destructuring-bind (prop value ua n) entry
              (let* ((target (logical-target prop writing-mode rtl))
                     (i (prop-index target)))
                (when (or (null (svref cascaded i)) (> n (svref order i)))
                  (unless (svref cascaded i) (push i touched))
                  (setf (svref cascaded i) value (svref order i) n))
                (when (and ua (or (null (svref cascaded-ua i)) (> n (svref ua-order i))))
                  (setf (svref cascaded-ua i) value (svref ua-order i) n))))))))
    ;; ---- compute
    (let ((style (if parent (inherit-style parent) (copy-seq *initial-style*)))
          (root (and (not pseudo)
                     (clairn.dom:document-p (clairn.dom:node-parent element))))
          (pending-cache '())
          (dark nil))
      (declare (simple-vector style))
      ;; (the registered custom properties: the initial values at the root,
      ;; and of those that do not inherit, before the declarations)
      (let ((registered (and engine (registered-properties engine))))
        (when (and registered (plusp (hash-table-count registered)))
          (let ((parent-vars (and parent (svref parent +custom-properties+))))
            (maphash (lambda (name r)
                       (when (and (or (null parent) (not (registered-inherits r)))
                                  (not (equal (lookup-var parent-vars name) (registered-initial r))))
                         (setf custom (append custom (list (list* name (registered-initial r)
                                                                  (registered-initial-text r)))))))
                     registered))))
      (when custom
        (setf (svref style +custom-properties+)
              (make-element-vars (nreverse custom) (svref style +custom-properties+))))
      ;; (the custom properties with their animated values: var() of them
      ;; takes those, ANIMATE-WITH-VARS)
      (when *animated-custom-properties*
        (setf (svref style +custom-properties+) *animated-custom-properties*))
      (let ((*em* (if parent (svref parent +font-size+) 16d0))
            (*rem* (engine-root-font-size engine))
            (*vw* (engine-width engine))
            (*vh* (engine-height engine))
            (*container-size* (lambda (axis) (cq-container-size engine element axis pseudo)))
            (*line-height-px* 19.2d0))
        (labels ((resolve-pending (pending prop)
                   ;; substitute var() and parse; the value for PROP or :unset
                   (let* ((name (or (pending-shorthand pending) (pending-longhand pending)))
                          (cached (assoc pending pending-cache))
                          (expanded
                            (if cached
                                (cdr cached)
                                (let* ((values (substitute-vars (pending-values pending)
                                                                (svref style +custom-properties+)))
                                       (result (if (eq values :invalid)
                                                   nil
                                                   (let ((*base-url*
                                                           (or (pending-base-url pending)
                                                               (and document
                                                                    (clairn.dom:document-url
                                                                     document))))
                                                         (*url-referrer*
                                                           (pending-referrer pending)))
                                                     (parse-property-value name values)))))
                                  (push (cons pending result) pending-cache)
                                  result)))
                          ;; (the longhand the value was for: a logical
                          ;; property may have been put on the other side)
                          (pair (assoc (or (and (pending-longhand pending)
                                                (find-prop (pending-longhand pending)))
                                           prop)
                                       expanded)))
                     (if pair (cdr pair) :unset)))
                 (compute (i)
                   (let ((prop (svref *props* i))
                          (specified (svref cascaded i)))
                     (when (pending-p specified)
                       (setf specified (resolve-pending specified prop)))
                     (when (member specified '(:revert :revert-layer))
                       (setf specified (or (svref cascaded-ua i) :unset))
                       (when (pending-p specified)
                         (setf specified (resolve-pending specified prop))))
                     (setf (svref style i)
                           (case specified
                             (:inherit (if parent (svref parent i) (prop-initial prop)))
                             (:initial (prop-initial prop))
                             ((:unset :revert :revert-layer)
                              (if (and parent (prop-inherited prop))
                                  (svref parent i)
                                  (prop-initial prop)))
                             (t (resolve-scheme
                                 (if (prop-compute prop)
                                     (compute-special prop specified style parent)
                                     (compute-value specified))
                                 dark))))
                     (when (and (= i +font-size+)
                                (member specified '(:inherit :unset)))
                       (setf (svref style +style-flags+)
                             (and parent (svref parent +style-flags+)))))))
          ;; the color scheme first: light-dark() and system colors depend on it
          (when (svref cascaded +color-scheme+) (compute +color-scheme+))
          (setf dark (color-scheme-dark-p (svref style +color-scheme+)))
          (when (and dark root (null (svref cascaded +color+)))
            ;; the initial color is CanvasText
            (setf (svref style +color+) +white+))
          ;; fonts first: em and lh units depend on them
          (when (svref cascaded +font-family+) (compute +font-family+))
          (cond ((svref cascaded +font-size+) (compute +font-size+))
                ((and (font-size-keyword style)
                      (svref cascaded +font-family+))
                 ;; the size came from a keyword: the family decides its base
                 (let ((size (keyword-font-size (font-size-keyword style)
                                                (svref style +font-family+))))
                   (setf (svref style +style-flags+) (cons (font-size-keyword style) size)
                         (svref style +font-size+) size))))
          (when (and (null parent) (null (svref cascaded +font-size+)))
            (setf (svref style +style-flags+) (cons :medium (svref style +font-size+))))
          (setf *em* (svref style +font-size+))
          (when root
            (setf (engine-root-font-size engine) *em*
                  *rem* *em*))
          (when (svref cascaded +line-height+) (compute +line-height+))
          (let ((lh (svref style +line-height+)))
            (setf *line-height-px*
                  (cond ((realp lh) (coerce lh 'double-float))
                        ((consp lh) (* (cdr lh) *em*))
                        (t
                         ;; normal: what the font says (looked up only when
                         ;; a length in lh is computed)
                         (lambda ()
                           (let ((font (clairn.platform:open-font
                                        (svref style +font-family+) (svref style +font-size+)
                                        (let ((w (svref style +font-weight+)))
                                          (if (realp w) w 400))
                                        (not (eq (svref style +font-style+) :normal)))))
                             (+ (clairn.platform:font-ascent font)
                                (clairn.platform:font-descent font)
                                (clairn.platform:font-line-gap font))))))))
          (dolist (i touched)
            (unless (or (= i +font-family+) (= i +font-size+) (= i +line-height+))
              (compute i)))))
      (when *quirks-mode*
        (let ((bits 0))
          (when (and (svref cascaded +margin-top+)
                     (eq (svref cascaded +margin-top+) (svref cascaded-ua +margin-top+)))
            (setf bits 1))
          (when (and (svref cascaded +margin-bottom+)
                     (eq (svref cascaded +margin-bottom+) (svref cascaded-ua +margin-bottom+)))
            (setf bits (logior bits 2)))
          (setf (svref style +-clairn-quirky-margins+) bits)))
      (when (svref cascaded +appearance+)
        (setf (svref style +-clairn-author-decorated+)
              (if (author-decorated-p cascaded cascaded-ua) 1 0)))
      ;; a border or outline given a style but no width is medium (the
      ;; initial style keeps 0, the width of a style of none)
      (loop for (w . s) in *medium-width-pairs*
            when (and (svref cascaded s) (null (svref cascaded w)))
              do (setf (svref style w) 3d0))
      ;; reset the scratch vectors
      (dolist (i touched)
        (setf (svref cascaded i) nil (svref cascaded-ua i) nil))
      (fix-up-style style parent root pseudo element)
      ;; a legend is always a block-level box, as Chrome's StyleAdjuster does
      ;; (inline is block, inline-flex is flex ...)
      (when (and (not pseudo)
                 (clairn.dom:html-element-p element)
                 (string= (clairn.dom:element-local-name element) "legend"))
        (setf (svref style +display+) (blockify (svref style +display+))))
      ;; tables reset the -webkit- alignments (from <center> and align) to
      ;; start, as Chrome's StyleAdjuster does: they center the table, not its cells
      (when (and (not pseudo)
                 (member (svref style +text-align+)
                         '(:-webkit-center :-webkit-left :-webkit-right))
                 (clairn.dom:html-element-p element)
                 (string= (clairn.dom:element-local-name element) "table"))
        (setf (svref style +text-align+) :start))
      style)))

(defparameter *decoration-indices*
  (list +border-top-width+ +border-right-width+ +border-bottom-width+ +border-left-width+
        +border-top-style+ +border-right-style+ +border-bottom-style+ +border-left-style+
        +border-top-color+ +border-right-color+ +border-bottom-color+ +border-left-color+
        +background-color+ +background-image+)
  "The properties whose author values make Chrome paint a form control with
CSS (LayoutTheme::IsControlStyled: an author border or background).")

(defun author-decorated-p (cascaded cascaded-ua)
  "True when one of the border and background properties of CASCADED was
not set by the user agent's style sheet."
  (declare (simple-vector cascaded cascaded-ua))
  (dolist (i *decoration-indices* nil)
    (let ((value (svref cascaded i)))
      (when (and value (not (eq value (svref cascaded-ua i))))
        (return t)))))

(defun color-scheme-dark-p (scheme)
  "True when the computed color-scheme SCHEME makes an element use the dark
colors: it allows dark and not light (the preferred scheme is light)."
  (and (consp scheme)
       (member "dark" scheme :test #'string=)
       (not (member "light" scheme :test #'string=))))
(export 'color-scheme-dark-p)

(defun blockify (display)
  (case display
    ((:inline :inline-block :table-row-group :table-column :table-column-group
      :table-header-group :table-footer-group :table-row :table-cell :table-caption
      :ruby :ruby-text :ruby-base)
     :block)
    (:inline-table :table)
    (:inline-flex :flex)
    (:inline-grid :grid)
    (t display)))

(defun layout-parent-display (element parent pseudo)
  "The display of the box that contains the box of ELEMENT (of its
pseudo-element when PSEUDO), PARENT being the style it inherits from: that
of the nearest ancestor that is not display: contents."
  (let ((display (svref parent +display+)))
    (when (eq display :contents)
      (let ((node (if pseudo element (clairn.dom:node-parent element))))
        ;; (not for the child of a host, whose parent style is its slot's)
        (when (and (clairn.dom:element-p node) (eq (clairn.dom:element-style node) parent))
          (loop
            (setf node (flat-tree-parent node))
            (let ((style (and node (clairn.dom:element-style node))))
              (unless style (return))
              (setf display (svref style +display+))
              (unless (eq display :contents) (return)))))))
    display))

(defun fix-up-style (style parent root pseudo &optional element)
  "Adjustments that depend on several properties."
  (declare (simple-vector style) (ignorable pseudo))
  ;; border and outline widths are 0 when the style is none or hidden
  (macrolet ((zero-width (width-index style-index)
               `(when (member (svref style ,style-index) '(:none :hidden))
                  (setf (svref style ,width-index) 0d0))))
    (zero-width +border-top-width+ +border-top-style+)
    (zero-width +border-right-width+ +border-right-style+)
    (zero-width +border-bottom-width+ +border-bottom-style+)
    (zero-width +border-left-width+ +border-left-style+)
    (zero-width +outline-width+ +outline-style+))
  (let ((display (svref style +display+))
        (position (svref style +position+)))
    (unless (eq display :none)
      (when (member position '(:absolute :fixed))
        (setf (svref style +float+) :none)
        (when (member display '(:inline :inline-block :inline-table :inline-flex
                                :inline-grid :ruby))
          (setf (svref style +-clairn-inline-positioned+) 1)))
      (when (eq position :-webkit-sticky) (setf (svref style +position+) :sticky))
      (when (or root
                (member position '(:absolute :fixed))
                (not (eq (svref style +float+) :none))
                (and parent
                     ;; (the children of a display: contents child of a flex
                     ;; or grid container are its items)
                     (member (if element
                                 (layout-parent-display element parent pseudo)
                                 (svref parent +display+))
                             '(:flex :inline-flex :grid :inline-grid))))
        (setf (svref style +display+) (blockify display)))))
  ;; display: -webkit-box with -webkit-line-clamp is a block whose lines are clamped
  (when (and (integerp (svref style +-webkit-line-clamp+))
             (member (svref style +display+) '(:flex :inline-flex))
             (eq (svref style +-webkit-box-orient+) :vertical))
    (setf (svref style +display+)
          (if (eq (svref style +display+) :flex) :flow-root :inline-block)))
  ;; overflow: visible with a scrolling value on the other axis computes to auto
  (let ((x (svref style +overflow-x+)) (y (svref style +overflow-y+)))
    (when (eq x :overlay) (setf x :auto (svref style +overflow-x+) :auto))
    (when (eq y :overlay) (setf y :auto (svref style +overflow-y+) :auto))
    (cond ((and (member x '(:visible :clip)) (not (member y '(:visible :clip))))
           (setf (svref style +overflow-x+) (if (eq x :visible) :auto :hidden)))
          ((and (member y '(:visible :clip)) (not (member x '(:visible :clip))))
           (setf (svref style +overflow-y+) (if (eq y :visible) :auto :hidden)))))
  ;; white-space set through the legacy property implies the wrap mode
  style)

;;; ---- container queries

(defun flat-tree-parent (node)
  "The parent element of NODE, the host for the top of a shadow tree."
  (let ((p (clairn.dom:node-parent node)))
    (cond ((clairn.dom:element-p p) p)
          ((clairn.dom:document-fragment-p p) (clairn.dom:document-fragment-host p))
          (t nil))))

(defun find-container (element include-self test)
  "The nearest ancestor of ELEMENT (or ELEMENT itself with INCLUDE-SELF)
whose style satisfies TEST, a function of the style and the container
type (any element is a container for style())."
  (let ((node (if include-self element (flat-tree-parent element))))
    (loop while node
          do (let ((style (clairn.dom:element-style node)))
               (when (and style (funcall test style (svref style +container-type+)))
                 (return node)))
             (setf node (flat-tree-parent node)))))

(defun query-container (element query include-self)
  "The query container of ELEMENT for the container query QUERY, or NIL."
  (let ((name (container-query-name query)))
    (find-container element include-self
                    (lambda (style type)
                      (and (container-supports-query-p query type (svref style +writing-mode+))
                           (or (null name)
                               (let ((names (svref style +container-name+)))
                                 (and (consp names)
                                      (member name names :test #'string=)))))))))

(defun container-conditions-hold-p (engine conditions element include-self)
  "True when each container query of CONDITIONS holds for ELEMENT (and
:STARTING-STYLE, while *STARTING-STYLE*)."
  (every (lambda (query)
           (let ((container (and (not (eq query :starting-style))
                                 (query-container element query include-self))))
             (if (eq query :starting-style)
                 *starting-style*
                 (and container
                      (let ((style (clairn.dom:element-style container))
                            (parent (flat-tree-parent container)))
                        (when (or (container-query-axes query) (container-query-scroll-state-p query))
                          (setf (gethash container (engine-queried engine)) t))
                        (container-condition-matches-p
                         query (gethash container (engine-containers engine))
                         (svref style +container-type+) (svref style +font-size+)
                         :style style
                         :parent-style (and parent (clairn.dom:element-style parent))
                         :scroll-state (gethash container (engine-scroll-states engine))))))))
         conditions))

(defun cq-container-size (engine element axis include-self)
  "The size along AXIS (:width, :height, or :inline, :block in the
container's writing mode) of the container that the cq units of ELEMENT
refer to, or NIL (the viewport's is used)."
  (let* ((physical nil)
         (container (find-container element include-self
                                    (lambda (style type)
                                      (let ((axis (physical-axis axis
                                                                 (svref style +writing-mode+))))
                                        (when (member axis (container-known-axes
                                                            type (svref style +writing-mode+)))
                                          (setf physical axis)))))))
    (and container
         (progn
           (setf (gethash container (engine-queried engine)) t)
           (let ((size (gethash container (engine-containers engine))))
             (and size (if (eq physical :width) (car size) (cdr size))))))))

(defun note-container (engine element style)
  "Keep the query containers of the engine up to date with ELEMENT's STYLE."
  (let ((table (engine-containers engine)))
    (if (eq (svref style +container-type+) :normal)
        (when (plusp (hash-table-count table))
          (remhash element table))
        (unless (nth-value 1 (gethash element table))
          (setf (gethash element table) nil)))))

(defun update-container-sizes (engine size-of)
  "Record the sizes of the query containers after a layout.  SIZE-OF gives
the size of an element's content box, (width . height), or NIL when it has
no box.  Returns the containers whose size changed and that a container
query or a cq unit looked at: their descendants' styles must be computed
again."
  (let ((changed '())
        (table (engine-containers engine))
        (queried (engine-queried engine)))
    (maphash (lambda (element old)
               (let ((style (clairn.dom:element-style element)))
                 (if (or (null style) (eq (svref style +container-type+) :normal))
                     (progn (remhash element table) (remhash element queried)
                            (remhash element (engine-scroll-states engine)))
                     (when (container-size-type (svref style +container-type+))
                       (let ((new (funcall size-of element)))
                         (unless (equal old new)
                           (setf (gethash element table) new)
                           (when (gethash element queried)
                             (push element changed))))))))
             table)
    changed))

(defun update-container-scroll-states (engine state-of)
  "Record the scroll states of the scroll-state containers, after a layout
or a scroll.  STATE-OF gives the scroll state of an element (a plist, see
container.lisp).  Returns the containers whose state changed and that a
container query looked at, as UPDATE-CONTAINER-SIZES."
  (let ((changed '())
        (states (engine-scroll-states engine))
        (queried (engine-queried engine)))
    (maphash (lambda (element size)
               (declare (ignore size))
               (let ((style (clairn.dom:element-style element)))
                 (when (and style (container-scroll-state-type-p (svref style +container-type+)))
                   (let ((old (gethash element states))
                         (new (funcall state-of element)))
                     (unless (equal old new)
                       (if new
                           (setf (gethash element states) new)
                           (remhash element states))
                       (when (gethash element queried)
                         (push element changed)))))))
             (engine-containers engine))
    changed))

(defun restyle-containers (engine containers)
  "Compute again the styles under the CONTAINERS (whose sizes changed).
True when a style changed."
  (let ((changed nil))
    (dolist (container containers)
      (unless (some (lambda (other)
                      (and (not (eq other container))
                           (clairn.dom:contains-p other container)))
                    containers)
        (when (style-subtree engine container)
          (setf changed t))))
    changed))

;;; ---- elements

(defun compute-element-style (engine element parent-style)
  "Compute and store the style of ELEMENT.  Returns the style."
  (let* ((index (or *shadow-scope-index* (ensure-index engine)))
         (*quirks-mode* (eq (clairn.dom:document-mode (engine-document engine)) :quirks))
         (parent (clairn.dom:node-parent element))
         (slotted (and (clairn.dom:element-p parent) (element-shadow-root parent)))
         (parent-style (or (and slotted (assigned-slot-style parent element))
                           (details-content-style engine parent element)
                           parent-style))
         (entries (append (matching-entries index element)
                          ;; :host rules of its own shadow tree, ::slotted() rules
                          ;; of the shadow tree of its parent
                          (and (element-shadow-root element)
                               (host-scoped-entries engine element element))
                          (and slotted (host-scoped-entries engine parent element))))
         (own '()) (pseudo-entries '()) (starting '()))
    (dolist (entry entries)
      (let ((conditions (entry-conditions entry)))
        (cond ((csel-pseudo-element (entry-csel entry))
               (push entry pseudo-entries))
              ((null conditions) (push entry own))
              ;; (the rules in @starting-style: for the starting style)
              ((member :starting-style conditions)
               (when (let ((*starting-style* t))
                       (container-conditions-hold-p engine conditions element nil))
                 (push entry starting)))
              ((container-conditions-hold-p engine conditions element nil)
               (push entry own)))))
    (when (and *shadow-host* (not (eq element *shadow-host*)))
      (dolist (entry (part-entries engine element))
        ;; (the rule of the element itself keeps the pseudo-element :part)
        (if (eq (csel-pseudo-element (entry-csel entry)) :part)
            (push entry own)
            (push entry pseudo-entries))))
    (let* ((sorted (sort own #'entry<))
           (style (cascade-and-compute engine element parent-style sorted nil)))
      (setf (svref style +-clairn-generation+) (engine-generation engine))
      (when (animated-element-p element style)
        (let* ((previous (clairn.dom:element-style element))
               ;; the starting style: of an element that has had no style
               ;; (or display: none), with the rules in @starting-style
               (*before-change-style*
                 (and starting (or (null previous) (eq (svref previous +display+) :none))
                      (let ((s (cascade-and-compute engine element parent-style
                                                    (sort (append starting (copy-list sorted))
                                                          #'entry<)
                                                    nil)))
                        (setf (svref s +-clairn-generation+) (engine-generation engine))
                        s))))
          (setf style (animate-element-style engine element parent-style sorted style))))
      (setf (clairn.dom:element-style element) style)
      (note-container engine element style)
      ;; (a pseudo-element's query container may be the element itself)
      (let ((pseudo-starting '()))
        (when (some #'entry-conditions pseudo-entries)
          (setf pseudo-entries
                (remove-if-not (lambda (entry)
                                 (let ((conditions (entry-conditions entry)))
                                   (cond ((null conditions) t)
                                         ;; (the rules in @starting-style: for
                                         ;; the starting style of the pseudo-element)
                                         ((member :starting-style conditions)
                                          (when (let ((*starting-style* t))
                                                  (container-conditions-hold-p
                                                   engine conditions element t))
                                            (push entry pseudo-starting))
                                          nil)
                                         (t (container-conditions-hold-p
                                             engine conditions element t)))))
                               pseudo-entries)))
        (if pseudo-starting
            (setf (getf (clairn.dom:node-plist element) :pseudo-starting) pseudo-starting)
            (when (getf (clairn.dom:node-plist element) :pseudo-starting)
              (remf (clairn.dom:node-plist element) :pseudo-starting))))
      ;; the entries of pseudo-elements, kept for PSEUDO-STYLE
      (if pseudo-entries
          (setf (getf (clairn.dom:node-plist element) :pseudo-entries) pseudo-entries)
          (when (getf (clairn.dom:node-plist element) :pseudo-entries)
            (setf (getf (clairn.dom:node-plist element) :pseudo-entries) nil)))
      (when (getf (clairn.dom:node-plist element) :pseudo-styles)
        (setf (getf (clairn.dom:node-plist element) :pseudo-styles) nil))
      (when (getf (clairn.dom:node-plist element) :pseudo-animated)
        ;; (an element that is display: none has no pseudo-elements: they
        ;; start again when it is shown)
        (drop-unstyled-pseudo-animations element (if (eq (svref style +display+) :none)
                                                     '()
                                                     pseudo-entries)))
      style)))

;;; HTML: the children of a details element other than its first summary are
;;; in its ::details-content slot, and inherit from it.
(defun details-content-style (engine parent element)
  "The style of the ::details-content of PARENT when PARENT is a details
element and ELEMENT is in that slot, or NIL."
  (and (clairn.dom:element-p parent)
       (eq (clairn.dom:element-namespace parent) :html)
       (string= (clairn.dom:element-local-name parent) "details")
       (clairn.dom:element-style parent)
       (getf (clairn.dom:node-plist parent) :pseudo-entries)
       (not (eq element
                (loop for c = (clairn.dom:node-first-child parent)
                        then (clairn.dom:node-next-sibling c)
                      while c
                      when (and (clairn.dom:element-p c)
                                (eq (clairn.dom:element-namespace c) :html)
                                (string= (clairn.dom:element-local-name c) "summary"))
                        return c)))
       (pseudo-style engine parent :details-content)))

(defun drop-unstyled-pseudo-animations (element pseudo-entries)
  "Cancel the CSS animations and transitions of the pseudo-elements of
ELEMENT that no entry of PSEUDO-ENTRIES styles any more."
  (let ((plist (clairn.dom:node-plist element)))
    (dolist (cell (getf plist :pseudo-animated))
      (let ((pseudo (car cell)))
        (unless (find pseudo pseudo-entries :key (lambda (e) (csel-pseudo-element (entry-csel e))))
          (dolist (a (element-anims element pseudo))
            (unless (eq (anim-kind a) :script) (cancel-anim a)))
          (setf (getf (clairn.dom:node-plist element) :pseudo-animated)
                (remove cell (getf (clairn.dom:node-plist element) :pseudo-animated))))))))

(defun pseudo-style (engine element pseudo)
  "The computed style of the pseudo-element PSEUDO (:before, :after,
:marker ...) of ELEMENT, or NIL when no rule mentions it."
  (let ((cached (assoc pseudo (getf (clairn.dom:node-plist element) :pseudo-styles))))
    (if cached
        (cdr cached)
        (let* ((entries (remove-if-not
                         (lambda (entry) (eq (csel-pseudo-element (entry-csel entry)) pseudo))
                         (getf (clairn.dom:node-plist element) :pseudo-entries)))
               (sorted (sort (copy-list entries) #'entry<))
               (style (and entries
                           (clairn.dom:element-style element)
                           (cascade-and-compute engine element
                                                (clairn.dom:element-style element)
                                                sorted t))))
          ;; the animations and transitions of ::before, ::after and ::marker
          (when (and style (member pseudo '(:before :after :marker)))
            (setf (svref style +-clairn-generation+) (engine-generation engine))
            (when (animated-element-p element style)
              (let* ((cell (assoc pseudo (getf (clairn.dom:node-plist element) :pseudo-animated)))
                     (starting (remove-if-not
                                (lambda (entry) (eq (csel-pseudo-element (entry-csel entry)) pseudo))
                                (getf (clairn.dom:node-plist element) :pseudo-starting)))
                     ;; the starting style of a pseudo-element that has had no
                     ;; style (or display: none): with its rules in @starting-style
                     (*before-change-style*
                       (and starting (or (null cell) (eq (svref (cddr cell) +display+) :none))
                            (let ((s (cascade-and-compute engine element
                                                          (clairn.dom:element-style element)
                                                          (sort (append starting (copy-list sorted))
                                                                #'entry<)
                                                          t)))
                              (setf (svref s +-clairn-generation+) (engine-generation engine))
                              s))))
                (setf style (animate-element-style engine element (clairn.dom:element-style element)
                                                   sorted style pseudo)))))
          (push (cons pseudo style) (getf (clairn.dom:node-plist element) :pseudo-styles))
          style))))

;;; ---- what changed: painting again may be enough
;;;
;;; While *STYLE-CHANGES* is a list, STYLE-DOCUMENT and STYLE-SUBTREE push
;;; on it each element whose style (or what its pseudo-elements may be)
;;; changed: (element old new reason), REASON NIL for its own style,
;;; :PSEUDO-ENTRIES when the rules of its pseudo-elements changed,
;;; :PSEUDO-ANIMATED when it has animations of pseudo-elements (their styles
;;; may have moved), :SHADOW for a shadow host (its tree is not compared).
;;; The browser then decides whether the boxes need laying out again
;;; (PAINT-ONLY-CHANGE-P).

(defvar *style-changes* :none
  "A list to record the changes of styles on (see above), or :NONE.")
(export '*style-changes*)

(defun note-style-change (element old old-pseudo new)
  "Record on *STYLE-CHANGES* how the style of ELEMENT went from OLD to NEW."
  (let ((pseudo-anims (some #'anim-pseudo (getf (clairn.dom:node-plist element) :animations))))
    (unless (same-style-p old new)
      (push (list element old new nil) *style-changes*))
    (unless (equal old-pseudo (getf (clairn.dom:node-plist element) :pseudo-entries))
      (push (list element old new :pseudo-entries) *style-changes*))
    (when pseudo-anims
      (push (list element old new :pseudo-animated) *style-changes*))))

(defparameter *paint-only-indices*
  (list +opacity+ +transform+ +translate+ +rotate+ +scale+ +transform-origin+
        +-clairn-generation+)
  "The properties whose changes need only painting again (with the
condition of PAINT-ONLY-CHANGE-P).  None of them is inherited.")

(defun paint-only-change-p (old new)
  "True when the styles OLD and NEW differ only in opacity, transform,
translate and transform-origin, and transform and translate stay none or
stay something else: the boxes keep their sizes and places (a transform
moves a box by a translation that can be done again, and makes the
containing block of the fixed boxes inside it only when it is not none)."
  (and old new
       (= (length old) (length new))
       (eq (consp (svref old +transform+)) (consp (svref new +transform+)))
       (eq (consp (svref old +translate+)) (consp (svref new +translate+)))
       (eq (consp (svref old +rotate+)) (consp (svref new +rotate+)))
       (eq (consp (svref old +scale+)) (consp (svref new +scale+)))
       (dotimes (i (length old) t)
         (unless (or (member i *paint-only-indices*)
                     (equalp (svref old i) (svref new i)))
           (return nil)))))
(export 'paint-only-change-p)

(defun animated-pseudo-elements (element)
  "The pseudo-elements of ELEMENT that have animations."
  (let ((found '()))
    (dolist (a (getf (clairn.dom:node-plist element) :animations) found)
      (when (anim-pseudo a) (pushnew (anim-pseudo a) found)))))
(export 'animated-pseudo-elements)

(defun style-document (engine)
  "Compute the style of every element of the engine's document.  The
descendants of display:none elements get no style."
  (clairn.stages:with-stage (:style)
    (style-document-1 engine)))

(defun style-document-1 (engine)
  (let* ((document (engine-document engine))
         (root (clairn.dom:document-element document))
         (*ancestor-filters* (make-ancestor-filters)))
    (when root
      (let ((node root))
        (loop while node
              do (let ((skip nil))
                   (when (clairn.dom:element-p node)
                     (let* ((parent (clairn.dom:node-parent node))
                            (parent-style (and (clairn.dom:element-p parent)
                                               (clairn.dom:element-style parent)))
                            (old (clairn.dom:element-style node))
                            (old-pseudo (getf (clairn.dom:node-plist node) :pseudo-entries))
                            (style (compute-element-style engine node parent-style)))
                       (unless (eq *style-changes* :none)
                         (note-style-change node old old-pseudo style))
                       (cond ((eq (svref style +display+) :none)
                              (setf skip t)
                              (clear-descendant-styles node))
                             ((and (clairn.dom:node-plist node)
                                   (getf (clairn.dom:node-plist node) :shadow-root))
                              (unless (eq *style-changes* :none)
                                (push (list node old style :shadow) *style-changes*))
                              (style-shadow-tree engine
                                                 (getf (clairn.dom:node-plist node) :shadow-root)
                                                 style)))))
                   (setf node (if skip
                                  (clairn.dom:next-skipping-children node root)
                                  (clairn.dom:next-in-tree node root)))))))
    engine))

(defun style-shadow-tree (engine shadow-root host-style)
  "Compute the styles of the elements of the shadow tree under SHADOW-ROOT
(a document fragment that clairn.script attaches to its host).  They inherit
from the host and see only the rules of their own tree."
  (let ((node (clairn.dom:node-first-child shadow-root))
        (*shadow-scope-index* (shadow-root-index engine shadow-root))
        (*shadow-host* (clairn.dom:document-fragment-host shadow-root))
        (*ancestor-filters* nil))
    (setf *ancestor-filters* (make-ancestor-filters))
    (loop while node
          do (let ((skip nil))
               (when (clairn.dom:element-p node)
                 (let* ((parent (clairn.dom:node-parent node))
                        (style (compute-element-style
                                engine node
                                (if (clairn.dom:element-p parent)
                                    (clairn.dom:element-style parent)
                                    host-style))))
                   (cond ((eq (svref style +display+) :none)
                          (setf skip t)
                          (clear-descendant-styles node))
                         ((and (clairn.dom:node-plist node)
                               (getf (clairn.dom:node-plist node) :shadow-root))
                          (style-shadow-tree engine
                                             (getf (clairn.dom:node-plist node) :shadow-root)
                                             style)))))
               (setf node (if skip
                              (clairn.dom:next-skipping-children node shadow-root)
                              (clairn.dom:next-in-tree node shadow-root)))))))

(defun style-subtree (engine element)
  "Compute again the styles of ELEMENT and of its descendants (those of
shadow trees included), the styles of its ancestors being up to date.
True when a style (or the set of rules for a pseudo-element) changed."
  (let* ((changed nil)
         (parent (clairn.dom:node-parent element))
         (root (clairn.dom:node-root element))
         (host (and (clairn.dom:document-fragment-p root) (clairn.dom:document-fragment-host root)))
         (*shadow-scope-index* (and host (shadow-root-index engine root)))
         (*shadow-host* host)
         (*ancestor-filters* (make-ancestor-filters))
         (node element))
    (flet ((parent-style-of (node)
             (let ((p (clairn.dom:node-parent node)))
               (cond ((clairn.dom:element-p p) (clairn.dom:element-style p))
                     ((and host (eq p root)) (clairn.dom:element-style host))
                     (t nil)))))
      ;; an element whose parent has no style is not rendered (display: none above)
      (when (and (or (clairn.dom:element-p parent) host)
                 (null (parent-style-of element)))
        (return-from style-subtree nil))
      (loop while node
            do (let ((skip nil))
                 (when (clairn.dom:element-p node)
                   (let ((old (clairn.dom:element-style node))
                          (old-pseudo (getf (clairn.dom:node-plist node) :pseudo-entries))
                          (style (compute-element-style engine node (parent-style-of node))))
                     (unless (and (same-style-p old style)
                                  (equal old-pseudo
                                         (getf (clairn.dom:node-plist node) :pseudo-entries))
                                  ;; (an animation of a pseudo-element of it may move it)
                                  (notany #'anim-pseudo
                                          (getf (clairn.dom:node-plist node) :animations)))
                       (setf changed t)
                       (unless (eq *style-changes* :none)
                         (note-style-change node old old-pseudo style)))
                     (cond ((eq (svref style +display+) :none)
                            (setf skip t)
                            (clear-descendant-styles node))
                           ((and (clairn.dom:node-plist node)
                                 (getf (clairn.dom:node-plist node) :shadow-root))
                            (unless (eq *style-changes* :none)
                              (push (list node old style :shadow) *style-changes*))
                            (style-shadow-tree engine
                                               (getf (clairn.dom:node-plist node) :shadow-root)
                                               style)
                            ;; (changes inside the shadow tree are not compared)
                            (setf changed t)))))
                 (setf node (if skip
                                (clairn.dom:next-skipping-children node element)
                                (clairn.dom:next-in-tree node element))))))
    changed))
(export 'style-subtree)

(defun clear-descendant-styles (element)
  (clairn.dom:do-descendants (d element)
    (when (clairn.dom:element-p d)
      (setf (clairn.dom:element-style d) nil))))

(defun element-computed-style (engine element)
  "The computed style of ELEMENT, computing it (and its ancestors') when
the element has none, e.g. inside display:none."
  (or (clairn.dom:element-style element)
      (let* ((parent (clairn.dom:node-parent element))
             (parent-style (and (clairn.dom:element-p parent)
                                (element-computed-style engine parent))))
        (compute-element-style engine element parent-style))))

;;; ---- reading computed values

(declaim (inline style-display style-none-p))
(defun style-display (style) (svref style +display+))
(defun style-none-p (style) (eq (svref style +display+) :none))

(defun used-color (style index)
  "The color of property INDEX with currentcolor resolved."
  (let ((value (svref style index)))
    (if (color-p value) value (svref style +color+))))

(defun filter-string (values current-color)
  "The computed filter VALUES (component values) as Chrome prints them:
drop-shadow() as color x y blur; the other functions as written."
  (join-strings
   (mapcar (lambda (v)
             (if (and (fn-p v) (string= (ascii-downcase (fn-name v)) "drop-shadow"))
                 (let ((color nil) (lengths '()))
                   (dolist (a (split-on-ws (fn-args v)))
                     (let ((c (and (null color) (parse-color a))))
                       (if c
                           (setf color c)
                           (push (let ((l (parse-length a)))
                                   (if l (serialize-value l) (raw-string (list a))))
                                 lengths))))
                   (setf lengths (nreverse lengths))
                   (format nil "drop-shadow(~A ~{~A~^ ~})"
                           (color-string (if (color-p color) color current-color))
                           (append lengths (and (= (length lengths) 2) (list "0px")))))
                 (let ((args (split-on-ws (fn-args v))))
                   (if (and (fn-p v)
                            (member (ascii-downcase (fn-name v))
                                    '("brightness" "contrast" "grayscale" "invert" "opacity"
                                      "saturate" "sepia")
                                    :test #'string=)
                            (consp (first args)) (eq (car (first args)) :percentage)
                            (null (rest args)))
                       ;; a percentage is printed as a number
                       (format nil "~A(~A)" (ascii-downcase (fn-name v))
                               (format-px (/ (cdr (first args)) 100d0)))
                       (raw-string (list v))))))
           (split-on-ws values))
   " "))

(defun track-string (track)
  "The CSS text of a TRACK of a computed grid-template-columns ... value."
  (cond ((keywordp track) (string-downcase (symbol-name track)))
        ((and (consp track) (eq (car track) :fr)) (concat (format-px (second track)) "fr"))
        ((and (consp track) (eq (car track) :minmax))
         (format nil "minmax(~A, ~A)" (track-string (second track)) (track-string (third track))))
        ((and (consp track) (eq (car track) :fit-content))
         (format nil "fit-content(~A)" (serialize-value (second track))))
        ((and (consp track) (eq (car track) :names)) (format nil "[~{~A~^ ~}]" (rest track)))
        ((and (consp track) (eq (car track) :repeat))
         (format nil "repeat(~(~A~), ~{~A~^ ~})" (second track)
                 (mapcar #'track-string (cddr track))))
        (t (serialize-value track))))

(defun feature-settings-string (values)
  "The computed font-feature-settings VALUES (component values): the
features by tag, each with its value unless it is 1."
  (let ((features '()))
    (dolist (part (split-on-comma values))
      (let* ((tokens (split-on-ws part))
             (tag (first tokens)) (setting (second tokens)))
        (unless (and (consp tag) (eq (car tag) :string) (null (cddr tokens)))
          (return-from feature-settings-string (raw-string values)))
        (push (cons (cdr tag)
                    (cond ((null setting) 1)
                          ((ident-is setting "on") 1)
                          ((ident-is setting "off") 0)
                          ((token-number-p setting) (cdr setting))
                          (t (return-from feature-settings-string (raw-string values)))))
              features)))
    (join-strings (mapcar (lambda (f)
                            (if (eql (cdr f) 1)
                                (format nil "\"~A\"" (car f))
                                (format nil "\"~A\" ~A" (car f) (cdr f))))
                          (stable-sort (nreverse features) #'string< :key #'car))
                  ", ")))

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

;;; (the values of the scroll and view timelines and their ranges, as Chrome)

(defun timeline-offset-string (offset)
  (destructuring-bind (kind value) offset
    (cond ((eq kind :pct) (concat (format-px value) "%"))
          ((realp value) (concat (format-px value) "px"))
          ;; (a calc() with a percentage: calc(P% + Lpx), as Chrome)
          (t (let* ((tree (calc-tree value))
                    (px (or (eval-calc-tree tree 0d0) 0d0))
                    (pct (- (or (eval-calc-tree tree 100d0) 0d0) px)))
               (cond ((zerop pct) (concat (format-px px) "px"))
                     ((zerop px) (concat (format-px pct) "%"))
                     (t (format nil "calc(~A% ~A ~Apx)" (format-px pct)
                                (if (minusp px) "-" "+") (format-px (abs px))))))))))

(defun timeline-offset-px (offset size)
  "The px of a timeline range or inset OFFSET in SIZE."
  (destructuring-bind (kind value) offset
    (if (eq kind :pct)
        (* size (/ value 100d0))
        (resolve-lp value size 0d0))))

(defun inset-string (inset &optional omit-auto)
  "START END of a view timeline inset: one when they are the same; nothing
for auto auto with OMIT-AUTO (in view())."
  (let ((words (mapcar (lambda (o) (if (eq o :auto) "auto" (timeline-offset-string o))) inset)))
    (cond ((and omit-auto (every (lambda (o) (eq o :auto)) inset)) nil)
          ((string= (first words) (second words)) (first words))
          (t (format nil "~A ~A" (first words) (second words))))))

(defun range-boundary-string (boundary end)
  "normal, or the range name and the offset (without 0% for a start, 100%
for an END, after a name)."
  (if (eq boundary :normal)
      "normal"
      (destructuring-bind (name offset) boundary
        (let ((omitted (or (null offset)
                           (and name (eq (first offset) :pct)
                                (= (second offset) (if end 100 0))))))
          (cond ((and name omitted) (ascii-downcase (symbol-name name)))
                (name (format nil "~A ~A" (ascii-downcase (symbol-name name))
                              (timeline-offset-string offset)))
                (t (timeline-offset-string offset)))))))

(defun computed-value-string (style prop &optional parent-style)
  "The computed value of PROP (a PROP) in STYLE as getComputedStyle prints
it.  PARENT-STYLE decides what an automatic minimum size resolves to."
  (let ((value (svref style (prop-index prop)))
        (name (prop-name prop)))
    (cond
      ((and (string= name "transform") (consp value)) (transform-list-string value))
      ((and (string= name "transform-origin") (consp value) (eq (car value) :xyz))
       (concat (serialize-value (second value)) " " (serialize-value (third value)) " "
               (if (realp (fourth value))
                   (concat (format-px (fourth value)) "px")
                   (serialize-value (fourth value)))))
      ((string= name "font-family")
       (join-strings (mapcar (lambda (f)
                               (if (keywordp f)
                                   (if (eq f :standard)
                                       (format nil "\"~A\"" (clairn.platform:default-font-family))
                                       (string-downcase (symbol-name f)))
                                   (if (every (lambda (c) (or (ascii-alphanumeric-p c)
                                                              (char= c #\-)))
                                              f)
                                       f
                                       (format nil "\"~A\"" f))))
                             value)
                     ", "))
      ((and (string= name "letter-spacing") (realp value) (zerop value))
       ;; Chrome prints a zero letter-spacing (normal included) as normal
       "normal")
      ((string= name "line-height")
       (cond ((eq value :normal) "normal")
             ((consp value) (concat (format-px (* (cdr value) (svref style +font-size+))) "px"))
             (t (serialize-value value))))
      ((and (consp value)
            (member name '("transition-duration" "transition-delay" "animation-duration"
                           "animation-delay")
                    :test #'string=))
       (join-strings (mapcar (lambda (s) (concat (format-px s) "s")) value) ", "))
      ((and (consp value)
            (member name '("transition-timing-function" "animation-timing-function")
                    :test #'string=))
       (join-strings (mapcar #'easing-string value) ", "))
      ((and (consp value) (string= name "animation-timeline"))
       (join-strings (mapcar (lambda (v)
                               (cond ((stringp v) v)
                                     ((and (consp v) (eq (car v) :scroll))
                                      (let ((words (remove nil (list (and (not (eq (second v) :nearest))
                                                                          (second v))
                                                                     (and (not (eq (third v) :block))
                                                                          (third v))))))
                                        (format nil "scroll(~{~(~A~)~^ ~})" words)))
                                     ((consp v)
                                      (let ((words (remove nil (list (and (not (eq (second v) :block))
                                                                          (string-downcase (symbol-name (second v))))
                                                                     (inset-string (third v) t)))))
                                        (format nil "view(~{~A~^ ~})" words)))
                                     (t (string-downcase (symbol-name v)))))
                             value)
                     ", "))
      ((and (consp value)
            (member name '("animation-range-start" "animation-range-end") :test #'string=))
       (join-strings (mapcar (lambda (v) (range-boundary-string v (string= name "animation-range-end")))
                             value)
                     ", "))
      ((and (consp value) (string= name "view-timeline-inset"))
       (join-strings (mapcar #'inset-string value) ", "))
      ((and (consp value) (string= name "timeline-scope")) (join-strings value ", "))
      ((and (consp value)
            (member name '("scroll-timeline-name" "view-timeline-name" "scroll-timeline-axis"
                           "view-timeline-axis")
                    :test #'string=))
       (join-strings (mapcar (lambda (v) (if (stringp v) v (string-downcase (symbol-name v))))
                             value)
                     ", "))
      ((and (consp value)
            (member name '("transition-property" "animation-name" "animation-iteration-count"
                           "animation-direction" "animation-fill-mode" "animation-play-state"
                           "transition-behavior" "animation-composition")
                    :test #'string=))
       (join-strings (mapcar (lambda (v)
                               (cond ((stringp v) v)
                                     ((realp v) (format-px v))
                                     (t (string-downcase (symbol-name v)))))
                             value)
                     ", "))
      ((string= name "font-weight") (format nil "~D" (round value)))
      ((and (string= name "color-scheme") (consp value)) (join-strings value " "))
      ((and (member name '("box-shadow" "text-shadow") :test #'string=) (consp value))
       ;; color x y blur [spread] [inset]
       (join-strings
        (mapcar (lambda (shadow)
                  (destructuring-bind (inset x y blur spread color) shadow
                    (format nil "~A ~A ~A ~A~@[ ~A~]~:[~; inset~]"
                            (color-string (if (color-p color) color (svref style +color+)))
                            (serialize-value x) (serialize-value y) (serialize-value blur)
                            (and (string= name "box-shadow") (serialize-value spread))
                            inset)))
                value)
        ", "))
      ((and (string= name "grid-template-areas") (consp value))
       (format nil "~{\"~{~A~^ ~}\"~^ ~}" value))
      ((and (string= name "clip") (consp value))
       (format nil "rect(~{~A~^, ~})" (mapcar #'serialize-value (rest value))))
      ((and (string= name "container-name") (consp value)) (join-strings value " "))
      ((and (string= name "container-type") (consp value)) (format nil "~{~(~A~)~^ ~}" value))
      ((and (eq value :auto) (member name '("min-width" "min-height") :test #'string=)
            (not (and parent-style
                      (member (svref parent-style +display+)
                              '(:flex :inline-flex :grid :inline-grid)))))
       "0px")
      ((string= name "text-box-edge")
       (if (eq value :auto) "auto" (format nil "~{~(~A~)~^ ~}" value)))
      ((and (string= name "scrollbar-gutter") (eq value :both-edges)) "stable both-edges")
      ((string= name "text-decoration-line")
       (if (eq value :none) "none" (format nil "~{~(~A~)~^ ~}" value)))
      ((and (member name '("opacity" "zoom") :test #'string=) (realp value)) (format-px value))
      ((and (string= name "aspect-ratio") (consp value))
       (let ((auto (eq (first value) :auto)))
         (format nil "~:[~;auto ~]~A / ~A" auto
                 (format-px (if auto (second value) (first value)))
                 (format-px (if auto (third value) (second value))))))
      ((and (eq value :auto) (string= name "caret-color")) (color-string (svref style +color+)))
      ((and (consp value) (not (eq (car value) :raw))
            (member name '("grid-template-columns" "grid-template-rows" "grid-auto-columns"
                           "grid-auto-rows")
                    :test #'string=))
       (join-strings (mapcar #'track-string value) " "))
      ((and (null value) (member name '("transform-origin" "perspective-origin")
                                 :test #'string=))
       "50% 50%")
      ((and (consp value) (eq (car value) :raw)
            (member name '("filter" "backdrop-filter") :test #'string=))
       (filter-string (cdr value) (svref style +color+)))
      ((and (consp value) (eq (car value) :raw) (string= name "font-feature-settings"))
       (feature-settings-string (cdr value)))
      ((member name '("flex-grow" "flex-shrink" "order" "z-index") :test #'string=)
       (if (realp value) (format-px value) (serialize-value value)))
      ((and (color-p value)) (color-string value))
      ((eq value :currentcolor) (color-string (svref style +color+)))
      ((and (member name '("border-top-left-radius" "border-top-right-radius"
                           "border-bottom-right-radius" "border-bottom-left-radius"
                           "border-spacing")
                    :test #'string=)
            (consp value))
       (if (equalp (car value) (cdr value))
           (serialize-value (car value))
           (concat (serialize-value (car value)) " " (serialize-value (cdr value)))))
      ((and (consp value) (consp (car value))
            (member name '("background-position" "background-size" "background-repeat"
                           "mask-position" "mask-size" "mask-repeat")
                    :test #'string=))
       (join-strings (mapcar (lambda (pair)
                               (if (or (and (string-suffix-p "-repeat" name)
                                            (eq (car pair) (cdr pair)))
                                       (and (string-suffix-p "-size" name)
                                            (eq (cdr pair) :auto)))
                                   (serialize-value (car pair))
                                   (concat (serialize-value (car pair)) " "
                                           (serialize-value (cdr pair)))))
                             value)
                     ", "))
      ((and (string= name "tab-size") (consp value) (eq (car value) :multiplier))
       (format-px (cdr value)))
      ((string= name "font-stretch")
       (let ((percent (cdr (assoc value '((:ultra-condensed . "50%") (:extra-condensed . "62.5%")
                                          (:condensed . "75%") (:semi-condensed . "87.5%")
                                          (:normal . "100%") (:semi-expanded . "112.5%")
                                          (:expanded . "125%") (:extra-expanded . "150%")
                                          (:ultra-expanded . "200%"))))))
         (or percent (serialize-value value))))
      ((and (member name '("counter-reset" "counter-increment" "counter-set") :test #'string=)
            (consp value))
       (format nil "~{~A~^ ~}" (loop for (counter . n) in value
                                     collect (format nil "~A ~D" counter n))))
      ((and (consp value) (member name '("background-image" "background-attachment" "mask-image"
                                         "background-blend-mode"
                                         "background-origin" "background-clip" "mask-origin"
                                         "mask-clip" "mask-composite" "mask-mode")
                                  :test #'string=))
       (join-strings (mapcar #'serialize-value value) ", "))
      (t (serialize-value value)))))

(defun property-value-string (style name &optional parent-style)
  "The computed value of the property NAME (a string) in STYLE, or NIL
when the property is not known."
  (let ((prop (find-prop (or (gethash name *aliases*) name))))
    (when (and prop (logical-property-name-p name))
      (setf prop (logical-target prop (svref style +writing-mode+)
                                 (eq (svref style +direction+) :rtl))))
    (cond (prop (computed-value-string style prop parent-style))
          ((string-prefix-p "--" name)
           (let ((value (style-custom-property style name)))
             (and value
                  (or (style-custom-property-source-text style name)
                      (serialize-component-values value)))))
          (t nil))))

;;; ---- the declarations of the author's rules (for SVG rasterizers)

(defun author-declarations (engine element)
  "The declarations of the author's style rules that match ELEMENT (not
its pseudo-elements), as a list of (NAME . VALUE-TEXT) in increasing
precedence: the normal ones by origin, layer, specificity and order, then
the !important ones.  The style attribute is not included.  For a renderer
that knows presentation attributes and the style attribute only (an SVG
rasterizer)."
  (let ((entries (sort (remove-if-not (lambda (entry)
                                        (and (= (entry-origin entry) 3)
                                             (null (entry-conditions entry))
                                             (null (csel-pseudo-element (entry-csel entry)))))
                                      (matching-entries (ensure-index engine) element))
                       #'entry<))
        (normal '()) (important '()))
    (dolist (entry entries)
      (dolist (decl (style-rule-declarations (entry-rule entry)))
        (let ((pair (cons (decl-name decl)
                          (string-trim " " (serialize-component-values (decl-value decl))))))
          (if (decl-important decl) (push pair important) (push pair normal)))))
    (nconc (nreverse normal) (nreverse important))))

(export 'author-declarations)
