;;;; The cascade: which declarations apply to an element, and the computed
;;;; style that results.
;;;;
;;;; A STYLE-ENGINE holds the style sheets of a document and an index of
;;;; their rules.  STYLE-DOCUMENT computes the style of every element and
;;;; stores it in (clairn/dom:element-style element): a simple-vector
;;;; indexed by property, e.g. (style-ref style +display+).

(defpackage :clairn/css/cascade
  (:use :cl :clairn/util)
  (:import-from :clairn/dom)
  (:import-from :clairn/platform)
  (:import-from :clairn/css/syntax #:ident-is #:fn-p #:fn-name #:fn-args #:token-number-p
                #:strip-ws #:split-on-comma #:split-on-ws #:serialize-component-values
                #:stylesheet-rules #:stylesheet-url #:stylesheet-referrer #:stylesheet-origin
                #:stylesheet-disabled #:stylesheet-media #:rule #:rule-sheet #:rule-order #:decl
                #:decl-name #:decl-value #:decl-important #:decl-text #:decl-parsed #:style-rule-p
                #:style-rule-has-nested #:at-rule-p #:at-rule-name #:at-rule-prelude
                #:at-rule-prelude-texts #:at-rule-has-block #:at-rule-rules #:style-rule-children
                #:style-rule-declarations #:parse-stylesheet #:parse-declaration-list)
  (:import-from :clairn/css/selector #:*quirks-mode* #:*shadow-host* #:csel #:copy-csel
                #:csel-specificity #:csel-pseudo-element #:csel-part-names #:csel-part-tests
                #:csel-part-pseudo-element #:csel-part-copies #:rule-selectors #:matches-csel-p
                #:ancestor-filter #:ancestor-filter-admits-p #:csel-key #:csel-subject-pure-p
                #:*scope-element*)
  (:import-from :clairn/css/values #:dim-p #:dim-unit #:pct #:pct-p #:pct-value #:calc-p
                #:calc-tree #:color #:color-p #:*url-referrer* #:*device-pixel-ratio*
                #:resolve-scheme #:+black+ #:+white+ #:*base-url* #:parse-length #:*em* #:*rem*
                #:*vw* #:*vh* #:*container-size* #:*line-height-px* #:*font-metrics*
                #:*root-font-metrics* #:eval-calc-tree
                #:compute-length #:compute-value #:resolve-lp #:parse-color #:color-string
                #:format-px #:raw-string #:serialize-value)
  (:import-from :clairn/css/properties #:prop #:prop-name #:prop-index #:prop-inherited
                #:prop-initial #:prop-compute #:*aliases* #:find-prop #:+custom-properties+
                #:+style-flags+ #:pending #:pending-p #:pending-values #:pending-shorthand
                #:pending-longhand #:pending-base-url #:pending-referrer #:pending-memo
                #:transform-list-string
                #:easing-string #:+display+ #:+position+ #:+float+ #:+margin-top+
                #:+margin-bottom+ #:+border-top-width+ #:+border-right-width+
                #:+border-bottom-width+ #:+border-left-width+ #:+border-top-style+
                #:+border-right-style+ #:+border-bottom-style+ #:+border-left-style+
                #:+border-top-color+ #:+border-right-color+ #:+border-bottom-color+
                #:+border-left-color+ #:+overflow-x+ #:+overflow-y+ #:+color+ #:+font-family+
                #:+font-size+ #:+font-weight+ #:+font-style+ #:+line-height+ #:+text-align+
                #:+direction+ #:+writing-mode+ #:+background-color+ #:+background-image+
                #:+outline-width+ #:+outline-style+ #:+appearance+ #:+container-type+
                #:+container-name+ #:+color-scheme+ #:+-webkit-line-clamp+ #:+-webkit-box-orient+
                #:+-clairn-quirky-margins+ #:+-clairn-author-decorated+
                #:+-clairn-inline-positioned+ #:+prop-count+ #:*props* #:parse-property-value
                #:expand-declaration #:logical-property-name-p #:logical-target)
  (:import-from :clairn/css/media #:*media-width* #:*media-height* #:media-matches-p
                #:supports-condition-p)
  (:import-from :clairn/css/vars #:registered-name #:registered-inherits #:registered-initial
                #:registered-initial-text #:parse-property-rule #:lookup-var #:substitute-vars
                #:make-element-vars #:compute-registered-vars #:style-custom-property
                #:style-custom-property-source-text)
  (:import-from :clairn/css/container #:container-query-name #:container-query-axes
                #:container-query-scroll-state-p #:container-size-type
                #:container-scroll-state-type-p #:physical-axis #:container-known-axes
                #:container-supports-query-p #:parse-container-prelude
                #:container-condition-matches-p)
  (:import-from :clairn/css/ua #:*ua-stylesheet-source* #:*noscript-source*
                #:*json-document-source* #:json-mime-type-p #:*quirks-stylesheet-source*
                #:presentational-hints)
  (:export #:entry #:entry-csel #:entry-rule #:entry-conditions #:index-keyframes #:style-engine
           #:style-engine-p #:engine-document #:engine-author-sheets #:engine-containers
           #:engine-anonymous-styles
           #:engine-width #:engine-height #:engine-resolution #:engine-scripting
           #:engine-root-font-size #:engine-generation #:engine-animations #:engine-animation-ids
           #:engine-animation-hook #:engine-animations-live #:engine-time-origin #:engine-clock
           #:engine-scroll-progress #:engine-keyframes-cache #:*animated-custom-properties*
           #:*matched-cache* #:*sibling-matches* #:shared-matching-entries
           #:make-style-engine #:engine-sheets #:engine-all-sheets #:engine-invalidate #:engine-set-author-sheets
           #:engine-set-viewport #:*starting-style* #:*before-change-style*
           #:stylesheet-import-rules #:ensure-index #:*shadow-scope-index* #:shadow-root-index
           #:element-shadow-root #:host-scoped-entries #:assigned-slot-style #:part-entries
           #:font-face-rules #:keyframes-rules #:matching-entries #:entry< #:registered-properties
           #:initial-style #:*minimum-logical-font-size* #:cascade-and-compute
           #:color-scheme-dark-p #:flat-tree-parent #:container-conditions-hold-p #:note-container
           #:update-container-sizes #:update-container-scroll-states #:style-display
           #:style-none-p #:used-color #:timeline-offset-px #:computed-value-string
           #:principal-writing-mode
           #:property-value-string #:author-declarations))
(in-package :clairn/css/cascade)

;;; ---- the index of rules

(defstruct (entry (:constructor make-entry (csel rule origin layer position
                                             &optional conditions)))
  csel
  rule
  (conditions '())           ; the CONTAINER-QUERYs of the @container rules around it
  (origin 0 :type fixnum)    ; 0 user agent, 1 user, 2 presentational hints, 3 author,
                             ; 4 author from outside the shadow tree (::part())
  (layer 0 :type fixnum)     ; rank of the cascade layer (unlayered: the highest)
  (position 0 :type fixnum)  ; order of appearance
  (context 2 :type fixnum)   ; 0 :host and 1 ::slotted() rules, for an element
                             ; outside their tree; 2 the element's own tree
  (shared nil)               ; true when it is under several keys of the index
  (pure :unknown))           ; CSEL-SUBJECT-PURE-P of its selector, once known

(defconstant +unlayered+ 1000000)

(defstruct (rule-index (:conc-name index-))
  (ids (make-hash-table :test 'equal))
  (classes (make-hash-table :test 'eq))
  (tags (make-hash-table :test 'eq))
  (attributes (make-hash-table :test 'eq))  ; by an attribute the subject must have
  (root '())                                ; :root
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
  ;; (generation . index): the index of the user agent sheets alone (for
  ;; shadow trees without sheets)
  (ua-only-index nil)
  ;; the layout's cache: parent style -> style of its anonymous boxes
  (anonymous-styles nil)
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
  (root-font-metrics nil)     ; the *font-metrics* of the root element
  (generation 0 :type fixnum)
  ;; ---- animations (animation.lisp)
  (animations '())           ; the animations that are not idle, oldest first
  (animation-ids (make-hash-table))   ; id -> ANIM, for the scripts
  (animation-hook nil)       ; called when animations need the timeline to run
  (animations-live nil)      ; true: shown at the current time (a window); else settled
  (time-origin (clairn/platform:current-time-ms))   ; ms: the zero of the document timeline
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
   :ua-sheets (ua-sheets (eq (clairn/dom:document-mode document) :quirks) scripting
                         (json-mime-type-p (clairn/dom:document-content-type document)))
   :author-sheets author-sheets
   :width (coerce width 'double-float)
   :height (coerce height 'double-float)
   :scripting scripting))

(defun engine-sheets (engine)
  (append (engine-ua-sheets engine) (engine-author-sheets engine)))

(defun engine-all-sheets (engine)
  "The sheets of ENGINE and those that they import, whose rules the
@import rules of the others hold: every sheet with tokens of selectors."
  (let ((sheets '())
        (waiting (engine-sheets engine)))
    ;; (a loop, not a recursion: sheets may import one another in a long chain)
    (loop while waiting
          do (let ((sheet (pop waiting)))
               (unless (member sheet sheets :test #'eq)
                 (push sheet sheets)
                 (dolist (rule (stylesheet-rules sheet))
                   (when (and (at-rule-p rule) (string= (at-rule-name rule) "import")
                              (at-rule-rules rule))
                     (let ((imported (rule-sheet (first (at-rule-rules rule)))))
                       (when imported (push imported waiting))))))))
    (nreverse sheets)))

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
  (labels ((add (key)
             (cond ((eq key :universal) (push entry (index-universal index)))
                   ((eq key :root) (push entry (index-root index)))
                   (t (ecase (car key)
                        (:id (push entry (gethash (cdr key) (index-ids index))))
                        (:class (push entry (gethash (cdr key) (index-classes index))))
                        (:tag (push entry (gethash (cdr key) (index-tags index))))
                        (:attribute (push entry (gethash (cdr key) (index-attributes index))))
                        (:any
                         (setf (entry-shared entry) t)
                         (mapc #'add (cdr key))))))))
    (add (csel-key (entry-csel entry)))))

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
;;; sheets of their own tree (its <style> elements, and what clairn/script
;;; puts under :ADOPTED-CSS-SHEETS in the plist of the root), not those of
;;; the document.

(defvar *shadow-scope-index* nil
  "The rule index for the elements of the shadow tree being styled, or NIL.")

(defun shadow-root-sheets (root)
  "The style sheets of the shadow tree under ROOT (parsed once per text)."
  (let ((sheets '()))
    (clairn/dom:do-descendants (d root)
      (when (and (clairn/dom:element-p d)
                 (string= (clairn/dom:element-local-name d) "style"))
        (let ((text (clairn/dom:text-content d))
               (cache (getf (clairn/dom:node-plist d) :sheet-cache)))
          (unless (and cache (stringp (car cache)) (string= (car cache) text))
            ;; url()s resolve against the document's URL, as in its
            ;; own <style> elements
            (setf cache (cons text (let* ((doc (clairn/dom:node-document d))
                                          (*base-url* (and doc (clairn/dom:document-url doc))))
                                     (parse-stylesheet text :owner d :url *base-url*)))
                  (getf (clairn/dom:node-plist d) :sheet-cache) cache))
          (push (cdr cache) sheets))))
    (append (nreverse sheets)
            (copy-list (getf (clairn/dom:node-plist root) :adopted-css-sheets)))))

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

(defun shadow-root-index (engine root)
  "The rule index for the shadow tree under ROOT (cached until its sheets
or the engine change)."
  (let ((sheets (shadow-root-sheets root)))
    (if (null sheets)
        (let ((cache (engine-ua-only-index engine)))
          (if (and cache (eql (car cache) (engine-generation engine)))
              (cdr cache)
              (let ((index (build-rule-index engine (engine-ua-sheets engine))))
                (setf (engine-ua-only-index engine) (cons (engine-generation engine) index))
                index)))
        (let ((cache (getf (clairn/dom:node-plist root) :shadow-index)))
          (if (and cache (eq (first cache) engine)
                   (eql (second cache) (engine-generation engine))
                   (equal (third cache) sheets))
              (fourth cache)
              (let ((index (build-rule-index engine (append (engine-ua-sheets engine) sheets))))
                (setf (getf (clairn/dom:node-plist root) :shadow-index)
                      (list engine (engine-generation engine) sheets index))
                index))))))

(defun element-shadow-root (element)
  (let ((plist (clairn/dom:node-plist element)))
    (and plist (getf plist :shadow-root))))

(defun host-scoped-entries (engine host element)
  "The entries of the shadow tree of HOST that match ELEMENT (the host
itself, or one of its children) only because of :host or ::slotted().
They get the context of an inner tree: the rules of the tree that ELEMENT
is in win over them (ENTRY<)."
  (let* ((root (element-shadow-root host))
         (sheets (and root (shadow-root-sheets root)))
         (context (if (eq host element) 0 1)))
    (and sheets
         (let ((entries (remove-if (lambda (entry)
                                     (or (zerop (entry-origin entry))
                                         (let ((*shadow-host* nil))
                                           (matches-csel-p (entry-csel entry) element))))
                                   (let ((*shadow-host* host))
                                     (matching-entries (shadow-root-index engine root)
                                                       element)))))
           ;; (a selector is of :host or of ::slotted(), never of both)
           (dolist (entry entries entries)
             (setf (entry-context entry) context))))))

(defun assigned-slot-style (host child)
  "The style of the slot of HOST's shadow tree that the child CHILD of HOST
is assigned to, or NIL."
  (let ((root (element-shadow-root host))
        (name (or (and (clairn/dom:element-p child) (clairn/dom:get-attribute child "slot")) "")))
    (and root
         (clairn/dom:do-descendants (d root)
           (when (and (clairn/dom:element-p d)
                      (string= (clairn/dom:element-local-name d) "slot")
                      (string= (or (clairn/dom:get-attribute d "name") "") name))
             (return (clairn/dom:element-style d)))))))

(defun exported-part-names (host names)
  "The part names that the names NAMES of the shadow tree of HOST have in
the tree of HOST, by its exportparts attribute (\"inner: outer, name\")."
  (let ((attribute (clairn/dom:get-attribute host "exportparts")) (result '()))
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
        (attribute (clairn/dom:get-attribute element "part"))
        (result '()))
    (when attribute
      (let ((parts (split-ascii-whitespace attribute)) (origin 4))
        (loop while (and host parts)
              do (dolist (entry (getf (clairn/dom:node-plist host) :pseudo-entries))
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
                       host (let ((root (clairn/dom:node-root host)))
                              (and (clairn/dom:document-fragment-p root)
                                   (clairn/dom:document-fragment-host root)))))))
    result))

(defun font-face-rules (engine) (index-font-faces (ensure-index engine)))
(defun keyframes-rules (engine) (index-keyframes (ensure-index engine)))

;;; ---- matching

(defun entry-subject-pure-p (entry)
  (let ((pure (entry-pure entry)))
    (if (eq pure :unknown)
        (setf (entry-pure entry) (and (csel-subject-pure-p (entry-csel entry)) t))
        pure)))

(defun matching-entries (index element)
  "The entries whose selector matches ELEMENT (any pseudo-element), unsorted.
Second value: true when every entry that was tested is pure
(CSEL-SUBJECT-PURE-P): an element with the same parent, name and attributes
gets the same entries."
  (let ((result '()) (filter (ancestor-filter element)) (pure t))
    (flet ((try (entries)
             (dolist (entry entries)
               (let ((csel (entry-csel entry)))
                 (when (ancestor-filter-admits-p filter csel)
                   (when (and pure (not (entry-subject-pure-p entry)))
                     (setf pure nil))
                   (when (and (or (not (entry-shared entry))
                                  (not (member entry result :test #'eq)))
                              (matches-csel-p csel element))
                     (push entry result)))))))
      (declare (inline try))
      (let ((id (clairn/dom:element-id element)))
        (when id
          (if *quirks-mode*
              (maphash (lambda (k v) (when (ascii-equal k id) (try v))) (index-ids index))
              (try (gethash id (index-ids index))))))
      (dolist (class (clairn/dom:element-class-list element))
        (if *quirks-mode*
            (maphash (lambda (k v) (when (ascii-equal k class) (try v))) (index-classes index))
            (try (gethash class (index-classes index)))))
      (try (gethash (clairn/dom:element-local-name element) (index-tags index)))
      (unless (eq (clairn/dom:element-namespace element) :html)
        ;; foreign element names keep their case; tag keys are lowercase
        (let ((lower (ascii-downcase (clairn/dom:element-local-name element))))
          (unless (eq lower (clairn/dom:element-local-name element))
            (try (gethash (clairn/dom:intern-name lower) (index-tags index))))))
      (when (plusp (hash-table-count (index-attributes index)))
        (dolist (a (clairn/dom:element-attributes element))
          (try (gethash (clairn/dom:attr-name a) (index-attributes index)))))
      (when (and (index-root index) (clairn/dom:document-p (clairn/dom:node-parent element)))
        (try (index-root index)))
      (try (index-universal index)))
    (values result pure)))

;;; ---- sharing the matched entries between siblings
;;;
;;; The items of a list (2,000 <li class="command">) have the same parent,
;;; name and attributes.  When every rule that could match one of them is
;;; pure (it looks at the element's name and attributes and at its
;;; ancestors only, and the state bits: not at its siblings or children), the next one
;;; matches the same rules: they are not matched again.  The records live
;;; while a tree is styled (the tree does not change meanwhile).

(defvar *sibling-matches* nil
  "NIL, or a cons whose car is a list of the recent pure results, each a
vector #(index parent element entries quirks shadow-host), while the styles
of a tree are computed.")

(defconstant +sibling-matches-size+ 4)

(defun same-attributes-p (a b)
  "True when the elements A and B have the same name, attributes and state
(the bits of :hover ..., the marks of :popover-open, :modal and :defined)."
  (and (eq (clairn/dom:element-local-name a) (clairn/dom:element-local-name b))
       (= (clairn/dom:element-state a) (clairn/dom:element-state b))
       (let ((pa (clairn/dom:node-plist a)) (pb (clairn/dom:node-plist b)))
         (and (eq (and (getf pa :popover-open) t) (and (getf pb :popover-open) t))
              (eq (and (getf pa :modal) t) (and (getf pb :modal) t))
              (eq (and (getf pa :custom) t) (and (getf pb :custom) t))))
       (eq (clairn/dom:element-namespace a) (clairn/dom:element-namespace b))
       (equal (clairn/dom:element-prefix a) (clairn/dom:element-prefix b))
       (let ((as (clairn/dom:element-attributes a)) (bs (clairn/dom:element-attributes b)))
         (and (= (length as) (length bs))
              (dolist (attr as t)
                (let ((other (find (clairn/dom:attr-name attr) bs
                                   :key #'clairn/dom:attr-name :test #'eq)))
                  (unless (and other
                               (eq (clairn/dom:attr-namespace attr)
                                   (clairn/dom:attr-namespace other))
                               (string= (clairn/dom:attr-value attr)
                                        (clairn/dom:attr-value other)))
                    (return nil))))))))

(defun shared-matching-entries (index element)
  "MATCHING-ENTRIES, or the entries of a sibling of ELEMENT with the same
name and attributes when they were all pure (*SIBLING-MATCHES*)."
  (let ((parent (clairn/dom:node-parent element)))
    (if (or (null *sibling-matches*) (null parent) (eq element *shadow-host*)
            *scope-element*)
        (matching-entries index element)
        (let ((records (car *sibling-matches*)))
          (dolist (r records)
            (when (and (eq (svref r 1) parent) (eq (svref r 0) index)
                       (eq (svref r 4) *quirks-mode*) (eq (svref r 5) *shadow-host*)
                       (same-attributes-p (svref r 2) element))
              (return-from shared-matching-entries (svref r 3))))
          (multiple-value-bind (entries pure) (matching-entries index element)
            (when pure
              (push (vector index parent element entries *quirks-mode* *shadow-host*) records)
              (when (> (length records) +sibling-matches-size+)
                (setf (cdr (nthcdr (1- +sibling-matches-size+) records)) nil))
              (setf (car *sibling-matches*) records))
            entries)))))

(defun entry< (a b)
  (let ((oa (entry-origin a)) (ob (entry-origin b)))
    (cond ((/= oa ob) (< oa ob))
          ;; the rules of an outer tree win over those of an inner one
          ((/= (entry-context a) (entry-context b)) (< (entry-context a) (entry-context b)))
          ((/= (entry-layer a) (entry-layer b)) (< (entry-layer a) (entry-layer b)))
          (t
           (let ((sa (csel-specificity (entry-csel a))) (sb (csel-specificity (entry-csel b))))
             (if (/= sa sb)
                 (< sa sb)
                 (< (entry-position a) (entry-position b))))))))

(defun entry-important< (a b)
  ;; for !important declarations origins, trees and layers apply in reverse
  (let ((oa (entry-origin a)) (ob (entry-origin b)))
    (cond ((/= oa ob) (> oa ob))
          ((/= (entry-context a) (entry-context b)) (> (entry-context a) (entry-context b)))
          ((/= (entry-layer a) (entry-layer b)) (> (entry-layer a) (entry-layer b)))
          (t
           (let ((sa (csel-specificity (entry-csel a))) (sb (csel-specificity (entry-csel b))))
             (if (/= sa sb)
                 (< sa sb)
                 (< (entry-position a) (entry-position b))))))))

;;; ---- registered custom properties

(defun registered-properties (engine)
  "The registered custom properties of ENGINE: a table of name ->
REGISTERED-PROPERTY (the last valid @property of a name, or the one of
CSS.registerProperty(), in the plist of the document)."
  (let ((index (ensure-index engine)))
    (or (index-registered index)
        (setf (index-registered index)
              (let ((table (make-hash-table :test 'equal)))
                (dolist (rule (reverse (index-property-rules index)))
                  (let ((registered (parse-property-rule rule)))
                    (when registered
                      (setf (gethash (registered-name registered) table) registered))))
                ;; (CSS.registerProperty(), above @property)
                (let ((document (engine-document engine)))
                  (when document
                    (dolist (registered (getf (clairn/dom:node-plist document)
                                              :registered-properties))
                      (setf (gethash (registered-name registered) table) registered))))
                table)))))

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
  (let ((text (clairn/dom:get-attribute element "style")))
    (and text
         (let ((cache (getf (clairn/dom:node-plist element) :style-attribute)))
           (if (and cache (eq (car cache) text))
               (cdr cache)
               (let ((decls (let ((*base-url* (let ((doc (clairn/dom:node-document element)))
                                               (and doc (clairn/dom:document-url doc)))))
                              (parse-declaration-list text))))
                 (setf (getf (clairn/dom:node-plist element) :style-attribute)
                       (cons text decls))
                 decls))))))

(defun rule-base-url (rule)
  (let ((sheet (rule-sheet rule)))
    (and sheet (stylesheet-url sheet))))

(defun rule-url-referrer (rule)
  (let ((sheet (rule-sheet rule)))
    (and sheet (stylesheet-referrer sheet))))

;;; ---- styles computed from the same rules
;;;
;;; Elements with the same matched rules, the same tag and the same parent
;;; style (siblings in a list, the cells of a table ...) get the same style,
;;; unless something of the element itself counts: the style attribute,
;;; presentational hints, the root.  While a tree is styled, the last
;;; results are kept (as Chrome's MatchedPropertiesCache).  Elements whose
;;; parents differ but have equal styles share too, when there are no query
;;; containers (cq units look at the ancestors) and the parent is not
;;; display: contents (the layout parent is then further up).

(defvar *matched-cache* nil
  "NIL, or a cons whose car is a list of the recent results, each a vector
#(parent entries local-name namespace root-font-size style), while
STYLE-SUBTREE computes styles.")

(defconstant +matched-cache-size+ 8)

(defun same-entries-p (a b)
  (loop (cond ((null a) (return (null b)))
              ((or (null b) (not (eq (car a) (car b)))) (return nil)))
        (setf a (cdr a) b (cdr b))))

(defun eq-style-p (a b)
  (declare (simple-vector a b))
  (and (= (length a) (length b))
       (dotimes (i (length a) t)
         (unless (eq (svref a i) (svref b i)) (return nil)))))

(defun matched-cache-lookup (engine element parent entries)
  (let ((name (clairn/dom:element-local-name element))
        (namespace (clairn/dom:element-namespace element))
        (rfs (engine-root-font-size engine))
        (cousins :unknown))
    (dolist (r (car *matched-cache*) nil)
      (let ((cached-parent (svref r 0)))
        (when (and (eq (svref r 2) name) (eq (svref r 3) namespace)
                   (eql (svref r 4) rfs)
                   (same-entries-p (svref r 1) entries)
                   (or (eq cached-parent parent)
                       (and (if (eq cousins :unknown)
                                (setf cousins
                                      (and (zerop (hash-table-count (engine-containers engine)))
                                           (not (eq (svref parent +display+) :contents))))
                                cousins)
                            (not (eq (svref cached-parent +display+) :contents))
                            (eq-style-p parent cached-parent))))
          (return (svref r 5)))))))

(defun matched-cache-add (engine element parent entries style)
  (let ((records (car *matched-cache*)))
    (push (vector parent (copy-list entries) (clairn/dom:element-local-name element)
                  (clairn/dom:element-namespace element) (engine-root-font-size engine)
                  style)
          records)
    (when (> (length records) +matched-cache-size+)
      (setf (cdr (nthcdr (1- +matched-cache-size+) records)) nil))
    (setf (car *matched-cache*) records)))

;;; What the ch and ex units refer to.  The font is the one layout
;;; measures text with (the platform's, by family, size, weight and
;;; style), opened only when a unit needs it; the metrics are kept by font.

(defvar *font-metrics-cache* (make-hash-table :test 'eq)
  "Platform font -> (advance of \"0\" . x-height), in px.")

(defun font-metrics-of (families size weight italic)
  "(advance of \"0\" . x-height) in px of the first available font of
FAMILIES at SIZE px (\"0\" from the first face that has it), or NIL when
the platform has no fonts."
  ;; (a host without fonts signals an error: then NIL, and half an em)
  (handler-case
      (let ((font (clairn/platform:open-font families size weight italic)))
        (or (gethash font *font-metrics-cache*)
            (setf (gethash font *font-metrics-cache*)
                  (cons (clairn/platform:char-width font #\0)
                        (clairn/platform:font-x-height font)))))
    (error () nil)))

(defun font-metrics-function (style)
  "The *FONT-METRICS* of the computed font of STYLE."
  (let ((families (svref style +font-family+))
        (size (svref style +font-size+))
        (weight (let ((w (svref style +font-weight+))) (if (realp w) w 400)))
        (italic (not (eq (svref style +font-style+) :normal)))
        (metrics :unknown))
    (lambda (which)
      (when (eq metrics :unknown)
        (setf metrics (and (realp size) (plusp size)
                           (font-metrics-of families size weight italic))))
      (and metrics (if (eq which :ch) (car metrics) (cdr metrics))))))

(defun cascade-and-compute (engine element parent entries pseudo &optional extra)
  "Compute a style from the matched ENTRIES (sorted for normal
declarations).  PSEUDO: the style is for a pseudo-element (no style
attribute or hints).  PARENT is the parent's computed style, or NIL.
EXTRA: (PROP . specified value) entries above the normal declarations and
below the important ones (the values of a keyframe of an animation)."
  (if (and *matched-cache* engine parent (not pseudo) (null extra)
           (null *animated-custom-properties*)
           (not (clairn/dom:document-p (clairn/dom:node-parent element)))
           (null (style-attribute-declarations element)))
      (let ((hints (let ((document (clairn/dom:node-document element)))
                     (let ((*base-url* (and document (clairn/dom:document-url document))))
                       (presentational-hints element)))))
        (if hints
            (cascade-and-compute-1 engine element parent entries pseudo extra hints)
            ;; (the elements share the style: a computed style is not
            ;; changed after it is made, the animations change a copy)
            (let ((cached (matched-cache-lookup engine element parent entries)))
              (or cached
                  (let ((style (cascade-and-compute-1 engine element parent entries pseudo
                                                      extra nil)))
                    (matched-cache-add engine element parent entries style)
                    style)))))
      (cascade-and-compute-1 engine element parent entries pseudo extra :compute)))

(defun cascade-and-compute-1 (engine element parent entries pseudo extra hints)
  "CASCADE-AND-COMPUTE; HINTS: the presentational hints of ELEMENT, or
:COMPUTE."
  (declare (ignorable engine))
  (let ((cascaded *cascaded*) (cascaded-ua *cascaded-ua*)
        (order *cascaded-order*) (ua-order *cascaded-ua-order*) (counter 0)
        (touched '())
        (custom '())
        (logical '())               ; (prop value ua order), newest first
        (any-important nil)
        (document (clairn/dom:node-document element)))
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
                   (dolist (pair (if (eq hints :compute)
                                     (let ((*base-url* (and document
                                                            (clairn/dom:document-url document))))
                                       (presentational-hints element))
                                     hints))
                     ;; ((:logical PROP) . VALUE): PROP of horizontal-tb,
                     ;; put on the side of the writing mode like a
                     ;; logical property
                     (if (consp (car pair))
                         (push (list (second (car pair)) (cdr pair) nil (incf counter)) logical)
                         (set-value (car pair) (cdr pair) nil))))))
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
                              (and document (clairn/dom:document-url document))))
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
                     (clairn/dom:document-p (clairn/dom:node-parent element))))
          (pending-cache '())
          (dark nil)
          (registry nil)               ; the registered custom properties
          (own-vars nil))              ; the VARS made for this element
      (declare (simple-vector style))
      ;; (the registered custom properties: the initial values at the root,
      ;; and of those that do not inherit, before the declarations)
      (let ((registered (and engine (registered-properties engine))))
        (when (and registered (plusp (hash-table-count registered)))
          (setf registry registered)
          (let ((parent-vars (and parent (svref parent +custom-properties+))))
            (maphash (lambda (name r)
                       (when (and (or (null parent) (not (registered-inherits r)))
                                  (not (equal (lookup-var parent-vars name) (registered-initial r))))
                         (setf custom (append custom (list (list* name (registered-initial r)
                                                                  (registered-initial-text r)))))))
                     registered))))
      (when custom
        (setf own-vars (make-element-vars (nreverse custom) (svref style +custom-properties+)
                                          registry)
              (svref style +custom-properties+) own-vars))
      ;; (the custom properties with their animated values: var() of them
      ;; takes those, ANIMATE-WITH-VARS)
      (when *animated-custom-properties*
        (setf own-vars nil
              (svref style +custom-properties+) *animated-custom-properties*))
      (let ((*em* (if parent (svref parent +font-size+) 16d0))
            (*rem* (engine-root-font-size engine))
            (*vw* (engine-width engine))
            (*vh* (engine-height engine))
            (*container-size* (lambda (axis) (cq-container-size engine element axis pseudo)))
            (*line-height-px* 19.2d0)
            (*font-metrics* nil)
            (*root-font-metrics* (engine-root-font-metrics engine)))
        (labels ((resolve-pending (pending prop)
                   ;; substitute var() and parse; the value for PROP or :unset
                   (let* ((name (or (pending-shorthand pending) (pending-longhand pending)))
                          (cached (assoc pending pending-cache))
                          (vars (svref style +custom-properties+))
                          (memo (pending-memo pending))
                          (expanded
                            (cond
                              (cached (cdr cached))
                              ((and memo (eq (car memo) vars) (eq (cadr memo) document))
                               (cddr memo))
                              (t
                                (let* ((values (substitute-vars (pending-values pending) vars))
                                       (result (if (eq values :invalid)
                                                   nil
                                                   (let ((*base-url*
                                                           (or (pending-base-url pending)
                                                               (and document
                                                                    (clairn/dom:document-url
                                                                     document))))
                                                         (*url-referrer*
                                                           (pending-referrer pending)))
                                                     (parse-property-value name values)))))
                                  (push (cons pending result) pending-cache)
                                  (setf (pending-memo pending) (list* vars document result))
                                  result))))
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
          ;; (and what the ch and ex units refer to: with the weight and style)
          (when (svref cascaded +font-weight+) (compute +font-weight+))
          (when (svref cascaded +font-style+) (compute +font-style+))
          (setf *font-metrics* (font-metrics-function style))
          (when root
            (setf (engine-root-font-size engine) *em*
                  (engine-root-font-metrics engine) *font-metrics*
                  *rem* *em*
                  *root-font-metrics* *font-metrics*))
          ;; (the registered custom properties of the element, computed
          ;; with its font size)
          (when (and own-vars registry)
            (compute-registered-vars own-vars registry))
          (when (svref cascaded +line-height+) (compute +line-height+))
          (let ((lh (svref style +line-height+)))
            (setf *line-height-px*
                  (cond ((realp lh) (coerce lh 'double-float))
                        ((consp lh) (* (cdr lh) *em*))
                        (t
                         ;; normal: what the font says (looked up only when
                         ;; a length in lh is computed)
                         (lambda ()
                           (let ((font (clairn/platform:open-font
                                        (svref style +font-family+) (svref style +font-size+)
                                        (let ((w (svref style +font-weight+)))
                                          (if (realp w) w 400))
                                        (not (eq (svref style +font-style+) :normal)))))
                             (+ (clairn/platform:font-ascent font)
                                (clairn/platform:font-descent font)
                                (clairn/platform:font-line-gap font))))))))
          (dolist (i touched)
            (unless (or (= i +font-family+) (= i +font-size+) (= i +line-height+)
                        (= i +font-weight+) (= i +font-style+))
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
              (if (author-decorated-p cascaded cascaded-ua order ua-order) 1 0)))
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
                 (clairn/dom:html-element-p element)
                 (string= (clairn/dom:element-local-name element) "legend"))
        (setf (svref style +display+) (blockify (svref style +display+))))
      ;; tables reset the -webkit- alignments (from <center> and align) to
      ;; start, as Chrome's StyleAdjuster does: they center the table, not its cells
      (when (and (not pseudo)
                 (member (svref style +text-align+)
                         '(:-webkit-center :-webkit-left :-webkit-right))
                 (clairn/dom:html-element-p element)
                 (string= (clairn/dom:element-local-name element) "table"))
        (setf (svref style +text-align+) :start))
      style)))

(defparameter *decoration-indices*
  (list +border-top-width+ +border-right-width+ +border-bottom-width+ +border-left-width+
        +border-top-style+ +border-right-style+ +border-bottom-style+ +border-left-style+
        +border-top-color+ +border-right-color+ +border-bottom-color+ +border-left-color+
        +background-color+ +background-image+)
  "The properties whose author values make Chrome paint a form control with
CSS (LayoutTheme::IsControlStyled: an author border or background).")

(defun author-decorated-p (cascaded cascaded-ua order ua-order)
  "True when one of the border and background properties of CASCADED was
not set by the user agent's style sheet (by the declaration of its ORDER:
an author value equal to that of the user agent counts, as Chrome)."
  (declare (simple-vector cascaded cascaded-ua order ua-order))
  (dolist (i *decoration-indices* nil)
    (when (and (svref cascaded i)
               (or (null (svref cascaded-ua i))
                   (not (eql (svref order i) (svref ua-order i)))))
      (return t))))

(defun color-scheme-dark-p (scheme)
  "True when the computed color-scheme SCHEME makes an element use the dark
colors: it allows dark and not light (the preferred scheme is light)."
  (and (consp scheme)
       (member "dark" scheme :test #'string=)
       (not (member "light" scheme :test #'string=))))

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
      (let ((node (if pseudo element (clairn/dom:node-parent element))))
        ;; (not for the child of a host, whose parent style is its slot's)
        (when (and (clairn/dom:element-p node) (eq (clairn/dom:element-style node) parent))
          (loop
            (setf node (flat-tree-parent node))
            (let ((style (and node (clairn/dom:element-style node))))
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
  (let ((p (clairn/dom:node-parent node)))
    (cond ((clairn/dom:element-p p) p)
          ((clairn/dom:document-fragment-p p) (clairn/dom:document-fragment-host p))
          (t nil))))

(defun find-container (element include-self test)
  "The nearest ancestor of ELEMENT (or ELEMENT itself with INCLUDE-SELF)
whose style satisfies TEST, a function of the style and the container
type (any element is a container for style())."
  (let ((node (if include-self element (flat-tree-parent element))))
    (loop while node
          do (let ((style (clairn/dom:element-style node)))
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
                      (let ((style (clairn/dom:element-style container))
                            (parent (flat-tree-parent container)))
                        (when (or (container-query-axes query) (container-query-scroll-state-p query))
                          (setf (gethash container (engine-queried engine)) t))
                        (container-condition-matches-p
                         query (gethash container (engine-containers engine))
                         (svref style +container-type+) (svref style +font-size+)
                         :style style
                         :parent-style (and parent (clairn/dom:element-style parent))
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
               (let ((style (clairn/dom:element-style element)))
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
               (let ((style (clairn/dom:element-style element)))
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
                                       (format nil "\"~A\"" (clairn/platform:default-font-family))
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
      ((and (consp value) (eq (car value) :auto)
            (member name '("contain-intrinsic-width" "contain-intrinsic-height") :test #'string=))
       (format nil "auto ~A" (if (realp (cdr value)) (format nil "~Apx" (format-px (cdr value))) "none")))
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
      ((and (string= name "text-combine-upright") (consp value))
       (format nil "digits ~D" (cdr value)))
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

;;; ---- the principal writing mode

(defun html-named-p (node name)
  (and (clairn/dom:element-p node)
       (eq (clairn/dom:element-namespace node) :html)
       (string= (clairn/dom:element-local-name node) name)))

(defun principal-writing-mode (root)
  "The writing-mode and direction that the root element ROOT (styled) is
laid out in, and the page with it (CSS Writing Modes 3, the principal
writing mode): those of the first body child of an HTML html element, else
its own.  As Chrome, they are the used values of the root only: its
computed ones (and what inherits them) stay."
  (let* ((body (and (html-named-p root "html")
                    (find-if (lambda (c) (html-named-p c "body"))
                             (clairn/dom:child-elements root))))
         (style (or (and body (clairn/dom:element-style body))
                    (clairn/dom:element-style root))))
    (values (svref style +writing-mode+) (svref style +direction+))))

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

