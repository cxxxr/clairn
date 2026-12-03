;;;; Tree construction (HTML Standard, 13.2.6) and the entry points.
;;;;
;;;; The tokenizer calls TREE-CONSTRUCTION with each token.  Every insertion
;;;; mode is a function of the parser and the token that returns :REPROCESS
;;;; when the token is to be processed again (in the mode that is then
;;;; current), anything else when it is done.
;;;;
;;;; A :characters token is a run of characters; a mode may take a part of
;;;; the run (the leading whitespace, say), advance TOKEN-START and ask for
;;;; the rest to be reprocessed.

(defpackage :clairn/html/tree
  (:use :cl :clairn.util)
  (:import-from :clairn.dom #:node #:node-parent #:node-first-child #:node-last-child
                #:node-previous-sibling #:node-document #:node-plist #:document #:document-p
                #:make-document #:document-mode #:document-encoding #:make-doctype #:element
                #:element-p #:make-element #:element-local-name #:element-namespace
                #:element-attributes #:element-template-content #:element-flags #:text-p
                #:make-text #:text-data #:comment #:make-comment #:make-document-fragment
                #:document-fragment-host #:intern-name #:attr #:attr-name #:attr-value
                #:attr-namespace #:attr-prefix #:attr-local-name #:get-attribute #:set-attribute
                #:find-attr #:copy-attr #:append-child #:insert-before #:remove-node
                #:remove-all-children #:clone-node #:do-children #:do-descendants
                #:first-element-child)
  (:import-from :clairn/html/parser #:to-chars #:sbuf-str #:sbuf-len #:sbuf-clear #:sbuf-append
                #:sbuf-string #:token #:token-type #:token-name #:token-attributes
                #:token-self-closing #:token-data #:token-start #:token-end #:token-public-id
                #:token-system-id #:token-force-quirks #:parser #:%make-parser #:parser-state
                #:parser-stopped #:parser-document #:parser-scripting #:parser-shadow-roots
                #:parser-script-hook #:parser-mode #:parser-original-mode #:parser-template-modes
                #:parser-open #:parser-formatting #:parser-head #:parser-form #:parser-context
                #:parser-frameset-ok #:parser-foster-parenting #:parser-ignore-lf
                #:parser-table-text #:parser-text-node #:parser-text-buf #:parser-text-loaded
                #:preprocess-input #:parser-line-column #:parser-tail #:parser-input
                #:parser-pos #:parser-end #:parser-write-mark)
  (:import-from :clairn/html/tokenizer #:st #:*replacement-string* #:run-tokenizer)
  (:import-from :clairn.stages)
  (:export #:make-parser #:make-fragment-parser #:run-parser #:parse-html #:parse-html-fragment
           #:run-parser-partly #:parse-written-input))
(in-package :clairn/html/tree)

;;; ---- names

(defmacro nm (string)
  "The interned name STRING, as a constant."
  `(load-time-value (intern-name ,string)))

(defmacro name-in (name &rest strings)
  "True when NAME (interned) is one of STRINGS."
  (let ((n (gensym "NAME")))
    `(let ((,n ,name))
       (or ,@(mapcar (lambda (s) `(eq ,n (nm ,s))) strings)))))

(defmacro html-element-in (element &rest strings)
  "True when ELEMENT is an HTML element named one of STRINGS."
  (let ((e (gensym "ELEMENT")))
    `(let ((,e ,element))
       (and (eq (element-namespace ,e) :html)
            (name-in (element-local-name ,e) ,@strings)))))

;;; Bits of ELEMENT-FLAGS that the parser sets on the elements it creates.
(defconstant +special+ 1)               ; the "special" category
(defconstant +scope+ 2)                 ; ends "has an element in scope"
(defconstant +implied-end+ 4)           ; has an implied end tag
(defconstant +implied-end-thoroughly+ 8)

(defun category-flags (name namespace)
  (case namespace
    (:html
     (logior
      (if (name-in name "address" "applet" "area" "article" "aside" "base" "basefont"
                   "bgsound" "blockquote" "body" "br" "button" "caption" "center" "col"
                   "colgroup" "dd" "details" "dir" "div" "dl" "dt" "embed" "fieldset"
                   "figcaption" "figure" "footer" "form" "frame" "frameset" "h1" "h2"
                   "h3" "h4" "h5" "h6" "head" "header" "hgroup" "hr" "html" "iframe"
                   "img" "input" "keygen" "li" "link" "listing" "main" "marquee" "menu"
                   "meta" "nav" "noembed" "noframes" "noscript" "object" "ol" "p"
                   "param" "plaintext" "pre" "script" "search" "section" "select"
                   "source" "style" "summary" "table" "tbody" "td" "template"
                   "textarea" "tfoot" "th" "thead" "title" "tr" "track" "ul" "wbr" "xmp")
          +special+ 0)
      (if (name-in name "applet" "caption" "html" "table" "td" "th" "marquee" "object"
                   "select" "template")
          +scope+ 0)
      (cond ((name-in name "dd" "dt" "li" "optgroup" "option" "p" "rb" "rp" "rt" "rtc")
             (logior +implied-end+ +implied-end-thoroughly+))
            ((name-in name "caption" "colgroup" "tbody" "td" "tfoot" "th" "thead" "tr")
             +implied-end-thoroughly+)
            (t 0))))
    (:mathml
     (if (name-in name "mi" "mo" "mn" "ms" "mtext" "annotation-xml")
         (logior +special+ +scope+)
         0))
    (:svg
     (if (name-in name "foreignObject" "desc" "title")
         (logior +special+ +scope+)
         0))
    (t 0)))

(declaim (inline special-p))
(defun special-p (element)
  (logtest +special+ (element-flags element)))

(defun mathml-text-integration-point-p (element)
  (and (eq (element-namespace element) :mathml)
       (name-in (element-local-name element) "mi" "mo" "mn" "ms" "mtext")))

(defun html-integration-point-p (element)
  (case (element-namespace element)
    (:svg (name-in (element-local-name element) "foreignObject" "desc" "title"))
    (:mathml
     (and (eq (element-local-name element) (nm "annotation-xml"))
          (let ((encoding (get-attribute element "encoding")))
            (and encoding
                 (or (ascii-equal encoding "text/html")
                     (ascii-equal encoding "application/xhtml+xml"))))))
    (t nil)))

;;; ---- characters

(declaim (inline html-whitespace-p))
(defun html-whitespace-p (c)
  (or (char= c #\Space) (char= c #\Newline) (char= c #\Tab) (char= c #\Page)
      (char= c #\Return)))

(defun whitespace-end (string start end)
  "The position of the first character that is not whitespace."
  (declare (simple-string string) (fixnum start end))
  (loop while (and (< start end) (html-whitespace-p (schar string start)))
        do (incf start))
  start)

(defun all-whitespace-p (string start end)
  (= (whitespace-end string start end) end))

(defun flush-text (p)
  "Store the buffered characters in the text node being filled."
  (let ((node (parser-text-node p)))
    (when node
      (when (parser-text-loaded p)
        (setf (text-data node) (sbuf-string (parser-text-buf p))))
      (setf (parser-text-node p) nil
            (parser-text-loaded p) nil))))

;;; ---- the stack of open elements

(declaim (inline current-node))
(defun current-node (p)
  (car (parser-open p)))

(defun adjusted-current-node (p)
  (let ((open (parser-open p)))
    (if (and (parser-context p) open (null (cdr open)))
        (parser-context p)
        (car open))))

(defun option-popped (p option)
  "The children of an option element have been parsed: when it is the
selected option of a select with a selectedcontent element, that element
gets a copy of the children (the \"children parsed\" steps of option)."
  (let ((select (do ((node (node-parent option) (node-parent node)))
                    ((or (null node) (and (element-p node) (html-element-in node "select")))
                     node))))
    (when (and select (not (find-attr select "multiple")))
      (let ((target nil) (first-option nil))
        (do-descendants (d select)
          (when (element-p d)
            (cond ((and (null target) (html-element-in d "selectedcontent"))
                   (setf target d))
                  ((and (null first-option) (html-element-in d "option"))
                   (setf first-option d)))))
        (when (and target
                   (or (eq option first-option) (find-attr option "selected")))
          (flush-text p)
          (remove-all-children target)
          (do-children (child option)
            (append-child target (clone-node child t))))))))

(defun pop-node (p)
  "Pop the current node off the stack of open elements."
  (let ((node (pop (parser-open p))))
    (when (and node
               (eq (element-local-name node) (nm "option"))
               (eq (element-namespace node) :html))
      (option-popped p node))
    node))

(defun pop-until-name (p name)
  "Pop elements until an HTML element named NAME has been popped."
  (loop
    (let ((node (pop-node p)))
      (when (or (null node)
                (and (eq (element-local-name node) name)
                     (eq (element-namespace node) :html)))
        (return)))))

(defun pop-until-element (p element)
  (loop
    (let ((node (pop-node p)))
      (when (or (null node) (eq node element)) (return)))))

(defun remove-from-stack (p element)
  (if (eq element (current-node p))
      (pop-node p)
      (setf (parser-open p) (delete element (parser-open p) :test #'eq :count 1))))

(defun template-on-stack-p (p)
  (dolist (node (parser-open p) nil)
    (when (html-element-in node "template") (return t))))

(defun parsing-template-contents-p (p)
  (or (template-on-stack-p p)
      (let ((context (parser-context p)))
        (and context (html-element-in context "template")))))

(defun scope-boundary-p (element kind)
  (ecase kind
    (:default (logtest +scope+ (element-flags element)))
    (:list-item (or (logtest +scope+ (element-flags element))
                    (html-element-in element "ol" "ul")))
    (:button (or (logtest +scope+ (element-flags element))
                 (html-element-in element "button")))
    (:table (html-element-in element "html" "table" "template"))))

(defun in-scope-p (p name &optional (kind :default))
  "True when the stack has an HTML element named NAME in scope."
  (dolist (node (parser-open p) nil)
    (when (and (eq (element-local-name node) name)
               (eq (element-namespace node) :html))
      (return t))
    (when (scope-boundary-p node kind) (return nil))))

(defun element-in-scope-p (p element)
  (dolist (node (parser-open p) nil)
    (when (eq node element) (return t))
    (when (scope-boundary-p node :default) (return nil))))

(defun heading-in-scope-p (p)
  (dolist (node (parser-open p) nil)
    (when (html-element-in node "h1" "h2" "h3" "h4" "h5" "h6") (return t))
    (when (scope-boundary-p node :default) (return nil))))

(defun generate-implied-end-tags (p &optional except)
  (loop
    (let ((node (current-node p)))
      (if (and node
               (logtest +implied-end+ (element-flags node))
               (not (eq (element-local-name node) except)))
          (pop-node p)
          (return)))))

(defun generate-all-implied-end-tags-thoroughly (p)
  (loop
    (let ((node (current-node p)))
      (if (and node (logtest +implied-end-thoroughly+ (element-flags node)))
          (pop-node p)
          (return)))))

;;; ---- creating and inserting nodes

(defun create-element (p name namespace attributes)
  (let ((element (make-element (parser-document p) name
                               :namespace namespace :attributes attributes)))
    (setf (element-flags element)
          (category-flags (element-local-name element) namespace))
    element))

(defun appropriate-place (p &optional override)
  "The appropriate place for inserting a node: the parent and the child to
insert before (NIL: at the end)."
  (let ((target (or override (current-node p)))
        (before nil))
    (when (and (parser-foster-parenting p)
               (html-element-in target "table" "tbody" "tfoot" "thead" "tr"))
      ;; foster parenting: before the last table, or in the last template
      (let ((tail (parser-open p)))
        (loop
          (when (null tail)
            (setf target (lastcar (parser-open p)))
            (return))
          (let ((node (car tail)))
            (cond ((html-element-in node "template")
                   (setf target node)
                   (return))
                  ((html-element-in node "table")
                   (if (node-parent node)
                       (setf target (node-parent node) before node)
                       (setf target (cadr tail)))
                   (return))))
          (setf tail (cdr tail)))))
    (if (and (element-p target) (element-template-content target))
        (values (element-template-content target) nil)
        (values target before))))

(defun insert-characters (p string start end)
  "Insert the characters of STRING from START to END at the appropriate
place, joining them to the text node there."
  (declare (simple-string string) (fixnum start end))
  (when (< start end)
    (multiple-value-bind (parent before) (appropriate-place p)
      (unless (document-p parent)
        (let ((previous (if before (node-previous-sibling before) (node-last-child parent))))
          (cond
            ((and previous (text-p previous))
             (unless (eq previous (parser-text-node p))
               (flush-text p)
               (setf (parser-text-node p) previous))
             (let ((buf (parser-text-buf p)))
               (unless (parser-text-loaded p)
                 (let ((data (to-chars (text-data previous))))
                   (sbuf-clear buf)
                   (sbuf-append buf data 0 (length data))
                   (setf (parser-text-loaded p) t)))
               (sbuf-append buf string start end)))
            (t
             (flush-text p)
             (let ((node (make-text (parser-document p) (subseq string start end))))
               (insert-before parent node before)
               (setf (parser-text-node p) node)))))))))

(defun insert-comment (p tok &optional parent)
  (let ((comment (make-comment (parser-document p) (token-data tok))))
    (if parent
        (append-child parent comment)
        (multiple-value-bind (parent before) (appropriate-place p)
          (insert-before parent comment before)))
    nil))

(defun insert-element (p name attributes &optional (namespace :html))
  "Create an element, insert it at the appropriate place and push it."
  (multiple-value-bind (parent before) (appropriate-place p)
    (let ((element (create-element p name namespace attributes)))
      (unless (and (document-p parent) (first-element-child parent))
        (insert-before parent element before))
      (push element (parser-open p))
      element)))

(declaim (inline insert-html-element))
(defun insert-html-element (p tok)
  (insert-element p (token-name tok) (token-attributes tok)))

(defun valid-shadow-host-p (element)
  "ELEMENT may have a shadow root attached (the DOM Standard: attachShadow)."
  (and (eq (element-namespace element) :html)
       (let ((name (element-local-name element)))
         (or (and (find #\- name) (not (eq name (nm "annotation-xml")))
                  (not (some #'ascii-upper-p name)))
             (name-in name "article" "aside" "blockquote" "body" "div" "footer"
                      "h1" "h2" "h3" "h4" "h5" "h6" "header" "main" "nav" "p"
                      "section" "span")))))

(defun insert-template (p tok)
  "Insert the template element of the start tag TOK.  With a shadowrootmode
attribute it is a declarative shadow root: the adjusted current node gets a
shadow root, the template is not inserted, and its contents (where the
children go) are the shadow root."
  (let* ((attributes (token-attributes tok))
         (mode-attr (find (nm "shadowrootmode") attributes :key #'attr-name))
         (mode (and mode-attr (ascii-downcase (attr-value mode-attr))))
         (host (adjusted-current-node p)))
    (if (or (not (parser-shadow-roots p))
            (not (member mode '("open" "closed") :test #'string=))
            (eq host (lastcar (parser-open p)))
            (not (element-p host))
            (not (valid-shadow-host-p host))
            (getf (node-plist host) :shadow-root))
        (insert-html-element p tok)
        (let ((template (create-element p (token-name tok) :html attributes))
              (root (make-document-fragment (parser-document p))))
          (flet ((flag (name)
                   (and (find (intern-name name) attributes :key #'attr-name) t)))
            (setf (document-fragment-host root) host
                  (getf (node-plist root) :shadow-mode) mode
                  (getf (node-plist root) :declarative) t
                  (getf (node-plist root) :clonable) (flag "shadowrootclonable")
                  (getf (node-plist root) :serializable) (flag "shadowrootserializable")
                  (getf (node-plist root) :delegates-focus) (flag "shadowrootdelegatesfocus")
                  (getf (node-plist host) :shadow-root) root
                  (element-template-content template) root))
          (push template (parser-open p))
          template))))

;;; ---- attributes of foreign elements

(defun make-name-map (names)
  (mapcar (lambda (name) (cons (intern-name (ascii-downcase name)) (intern-name name)))
          names))

(defvar *svg-attribute-map*
  (make-name-map
   '("attributeName" "attributeType" "baseFrequency" "baseProfile" "calcMode"
     "clipPathUnits" "diffuseConstant" "edgeMode" "filterUnits" "glyphRef"
     "gradientTransform" "gradientUnits" "kernelMatrix" "kernelUnitLength" "keyPoints"
     "keySplines" "keyTimes" "lengthAdjust" "limitingConeAngle" "markerHeight"
     "markerUnits" "markerWidth" "maskContentUnits" "maskUnits" "numOctaves" "pathLength"
     "patternContentUnits" "patternTransform" "patternUnits" "pointsAtX" "pointsAtY"
     "pointsAtZ" "preserveAlpha" "preserveAspectRatio" "primitiveUnits" "refX" "refY"
     "repeatCount" "repeatDur" "requiredExtensions" "requiredFeatures" "specularConstant"
     "specularExponent" "spreadMethod" "startOffset" "stdDeviation" "stitchTiles"
     "surfaceScale" "systemLanguage" "tableValues" "targetX" "targetY" "textLength"
     "viewBox" "viewTarget" "xChannelSelector" "yChannelSelector" "zoomAndPan")))

(defvar *svg-element-map*
  (make-name-map
   '("altGlyph" "altGlyphDef" "altGlyphItem" "animateColor" "animateMotion"
     "animateTransform" "clipPath" "feBlend" "feColorMatrix" "feComponentTransfer"
     "feComposite" "feConvolveMatrix" "feDiffuseLighting" "feDisplacementMap"
     "feDistantLight" "feDropShadow" "feFlood" "feFuncA" "feFuncB" "feFuncG" "feFuncR"
     "feGaussianBlur" "feImage" "feMerge" "feMergeNode" "feMorphology" "feOffset"
     "fePointLight" "feSpecularLighting" "feSpotLight" "feTile" "feTurbulence"
     "foreignObject" "glyphRef" "linearGradient" "radialGradient" "textPath")))

;;; (name namespace prefix local-name)
(defvar *foreign-attributes*
  (mapcar (lambda (entry)
            (list (intern-name (first entry)) (second entry) (third entry)
                  (intern-name (fourth entry))))
          '(("xlink:actuate" :xlink "xlink" "actuate") ("xlink:arcrole" :xlink "xlink" "arcrole")
            ("xlink:href" :xlink "xlink" "href") ("xlink:role" :xlink "xlink" "role")
            ("xlink:show" :xlink "xlink" "show") ("xlink:title" :xlink "xlink" "title")
            ("xlink:type" :xlink "xlink" "type") ("xml:lang" :xml "xml" "lang")
            ("xml:space" :xml "xml" "space") ("xmlns" :xmlns nil "xmlns")
            ("xmlns:xlink" :xmlns "xmlns" "xlink"))))

(defun adjust-foreign-attributes (attributes namespace)
  "Fix the case of the names of MathML and SVG attributes, and give the
xlink:, xml: and xmlns attributes their namespace."
  (dolist (a attributes)
    (let ((name (attr-name a)))
      (case namespace
        (:mathml
         (when (eq name (nm "definitionurl"))
           (setf (attr-name a) (nm "definitionURL"))))
        (:svg
         (let ((entry (assoc name *svg-attribute-map* :test #'eq)))
           (when entry (setf (attr-name a) (cdr entry))))))
      (when (and (> (length name) 4) (char= (schar name 0) #\x))
        (let ((entry (assoc name *foreign-attributes* :test #'eq)))
          (when entry
            (setf (attr-namespace a) (second entry)
                  (attr-prefix a) (third entry)
                  (attr-local-name a) (fourth entry)))))))
  attributes)

;;; ---- the list of active formatting elements

(defun same-attributes-p (a b)
  (let ((x (element-attributes a)) (y (element-attributes b)))
    (and (= (length x) (length y))
         (dolist (attr x t)
           (unless (dolist (other y nil)
                     (when (and (eq (attr-name attr) (attr-name other))
                                (eq (attr-namespace attr) (attr-namespace other))
                                (string= (attr-value attr) (attr-value other)))
                       (return t)))
             (return nil))))))

(defun push-formatting (p element)
  ;; the Noah's Ark clause: at most three of a kind after the last marker
  (let ((count 0) (earliest nil))
    (dolist (entry (parser-formatting p))
      (when (eq entry :marker) (return))
      (when (and (eq (element-local-name entry) (element-local-name element))
                 (eq (element-namespace entry) (element-namespace element))
                 (same-attributes-p entry element))
        (incf count)
        (setf earliest entry)))
    (when (>= count 3)
      (setf (parser-formatting p)
            (delete earliest (parser-formatting p) :test #'eq :count 1))))
  (push element (parser-formatting p)))

(defun clone-formatting-element (p element)
  (create-element p (element-local-name element) (element-namespace element)
                  (mapcar #'copy-attr (element-attributes element))))

(defun reconstruct-formatting (p)
  (let ((list (parser-formatting p)))
    (when (and list
               (not (eq (car list) :marker))
               (not (member (car list) (parser-open p) :test #'eq)))
      ;; the entries to open again, oldest first
      (let ((cells '()))
        (do ((tail list (cdr tail)))
            ((or (null tail)
                 (eq (car tail) :marker)
                 (member (car tail) (parser-open p) :test #'eq)))
          (push tail cells))
        (dolist (cell cells)
          (let* ((old (car cell))
                 (new (insert-element p (element-local-name old)
                                      (mapcar #'copy-attr (element-attributes old)))))
            (setf (car cell) new)))))))

(defun clear-formatting-to-marker (p)
  (loop
    (when (null (parser-formatting p)) (return))
    (when (eq (pop (parser-formatting p)) :marker) (return))))

(defun remove-from-formatting (p element)
  (setf (parser-formatting p)
        (delete element (parser-formatting p) :test #'eq :count 1)))

(defun insert-into-list-before (list new existing)
  "Destructively put NEW just before EXISTING in LIST (nearer the head)."
  (let ((cell (member existing list :test #'eq)))
    (setf (cdr cell) (cons existing (cdr cell))
          (car cell) new)
    list))

(defun any-other-end-tag (p name)
  (dolist (node (parser-open p))
    (cond ((and (eq (element-local-name node) name)
                (eq (element-namespace node) :html))
           (generate-implied-end-tags p name)
           (pop-until-element p node)
           (return))
          ((special-p node) (return))))
  nil)

(defun adoption-agency (p name)
  "The adoption agency algorithm for an end tag named NAME."
  (let ((current (current-node p)))
    (when (and current
               (eq (element-local-name current) name)
               (eq (element-namespace current) :html)
               (not (member current (parser-formatting p) :test #'eq)))
      (pop-node p)
      (return-from adoption-agency nil)))
  (dotimes (outer 8)
    (let ((formatting-element
            (dolist (entry (parser-formatting p) nil)
              (when (eq entry :marker) (return nil))
              (when (eq (element-local-name entry) name) (return entry)))))
      (when (null formatting-element)
        (return-from adoption-agency (any-other-end-tag p name)))
      (unless (member formatting-element (parser-open p) :test #'eq)
        (remove-from-formatting p formatting-element)
        (return-from adoption-agency nil))
      (unless (element-in-scope-p p formatting-element)
        (return-from adoption-agency nil))
      ;; the furthest block: the special element nearest to the formatting
      ;; element among those below it in the stack
      (let ((furthest-block nil))
        (dolist (node (parser-open p))
          (when (eq node formatting-element) (return))
          (when (special-p node) (setf furthest-block node)))
        (when (null furthest-block)
          (pop-until-element p formatting-element)
          (remove-from-formatting p formatting-element)
          (return-from adoption-agency nil))
        (let ((common-ancestor (cadr (member formatting-element (parser-open p) :test #'eq)))
              (bookmark nil)           ; NIL: the place of the formatting element
              (node furthest-block)
              (last-node furthest-block)
              (above (cadr (member furthest-block (parser-open p) :test #'eq)))
              (inner 0))
          (loop
            (incf inner)
            (setf node above)
            (setf above (cadr (member node (parser-open p) :test #'eq)))
            (when (eq node formatting-element) (return))
            (when (and (> inner 3) (member node (parser-formatting p) :test #'eq))
              (remove-from-formatting p node))
            (cond
              ((not (member node (parser-formatting p) :test #'eq))
               (remove-from-stack p node))
              (t
               (let ((new (clone-formatting-element p node)))
                 (setf (car (member node (parser-formatting p) :test #'eq)) new
                       (car (member node (parser-open p) :test #'eq)) new
                       node new)
                 (when (eq last-node furthest-block)
                   (setf bookmark new))
                 (append-child node last-node)
                 (setf last-node node)))))
          ;; insert the last node at the appropriate place, with the common
          ;; ancestor as the target
          (multiple-value-bind (parent before) (appropriate-place p common-ancestor)
            (insert-before parent last-node before))
          (let ((new (clone-formatting-element p formatting-element)))
            (loop while (node-first-child furthest-block)
                  do (append-child new (node-first-child furthest-block)))
            (append-child furthest-block new)
            ;; in the list: at the bookmark
            (cond (bookmark
                   (remove-from-formatting p formatting-element)
                   (insert-into-list-before (parser-formatting p) new bookmark))
                  (t
                   (setf (car (member formatting-element (parser-formatting p) :test #'eq))
                         new)))
            ;; in the stack: just below the furthest block
            (remove-from-stack p formatting-element)
            (insert-into-list-before (parser-open p) new furthest-block))))))
  nil)

;;; ---- helpers of the insertion modes

(defun close-p-element (p)
  (generate-implied-end-tags p (nm "p"))
  (pop-until-name p (nm "p")))

(defun close-p-if-in-button-scope (p)
  (when (in-scope-p p (nm "p") :button)
    (close-p-element p)))

(defun reset-insertion-mode (p)
  (let ((tail (parser-open p)))
    (loop
      (let* ((last (null (cdr tail)))
             (node (if (and last (parser-context p)) (parser-context p) (car tail))))
        (when (eq (element-namespace node) :html)
          (let ((name (element-local-name node)))
            (cond ((and (name-in name "td" "th") (not last))
                   (return (setf (parser-mode p) :in-cell)))
                  ((eq name (nm "tr"))
                   (return (setf (parser-mode p) :in-row)))
                  ((name-in name "tbody" "thead" "tfoot")
                   (return (setf (parser-mode p) :in-table-body)))
                  ((eq name (nm "caption"))
                   (return (setf (parser-mode p) :in-caption)))
                  ((eq name (nm "colgroup"))
                   (return (setf (parser-mode p) :in-column-group)))
                  ((eq name (nm "table"))
                   (return (setf (parser-mode p) :in-table)))
                  ((eq name (nm "template"))
                   (return (setf (parser-mode p) (car (parser-template-modes p)))))
                  ((and (eq name (nm "head")) (not last))
                   (return (setf (parser-mode p) :in-head)))
                  ((eq name (nm "body"))
                   (return (setf (parser-mode p) :in-body)))
                  ((eq name (nm "frameset"))
                   (return (setf (parser-mode p) :in-frameset)))
                  ((eq name (nm "html"))
                   (return (setf (parser-mode p)
                                 (if (parser-head p) :after-head :before-head)))))))
        (when last
          (return (setf (parser-mode p) :in-body)))
        (setf tail (cdr tail))))))

(defun parse-text-element (p tok state)
  "The generic raw text and RCDATA element parsing algorithms.  For a script
that may run, its plist gets :SOURCE-POSITION (line . column), where its
text starts in the document."
  (insert-html-element p tok)
  (when (and (parser-script-hook p) (= state (st :script-data)))
    (let ((element (current-node p)))
      (when element
        (multiple-value-bind (line column) (parser-line-column p)
          (setf (getf (node-plist element) :source-position) (cons line column))))))
  (setf (parser-state p) state
        (parser-original-mode p) (parser-mode p)
        (parser-mode p) :text)
  nil)

(defun stop-parsing (p)
  ;; the elements still open are popped (the fragment parser keeps its root)
  (loop while (if (parser-context p) (cdr (parser-open p)) (parser-open p))
        do (pop-node p))
  (flush-text p)
  (setf (parser-stopped p) t)
  nil)

(defun add-missing-attributes (element tok)
  (dolist (a (token-attributes tok))
    (unless (get-attribute element (attr-name a))
      (set-attribute element (attr-name a) (attr-value a)))))

(defun token-attribute (tok name)
  (dolist (a (token-attributes tok) nil)
    (when (eq (attr-name a) name) (return (attr-value a)))))

(defmacro with-leading-whitespace ((p tok action) &body rest)
  "Handle the whitespace at the start of the characters of TOK (ACTION is
:INSERT or :IGNORE); when other characters follow, run REST for them."
  (let ((k (gensym "K")))
    `(let ((,k (whitespace-end (token-data ,tok) (token-start ,tok) (token-end ,tok))))
       ,@(when (eq action :insert)
           `((insert-characters ,p (token-data ,tok) (token-start ,tok) ,k)))
       (setf (token-start ,tok) ,k)
       (if (= ,k (token-end ,tok))
           nil
           (progn ,@rest)))))

;;; ---- the insertion modes

(defparameter *quirks-public-id-prefixes*
  '("+//silmaril//dtd html pro v0r11 19970101//"
    "-//as//dtd html 3.0 aswedit + extensions//"
    "-//advasoft ltd//dtd html 3.0 aswedit + extensions//"
    "-//ietf//dtd html 2.0 level 1//" "-//ietf//dtd html 2.0 level 2//"
    "-//ietf//dtd html 2.0 strict level 1//" "-//ietf//dtd html 2.0 strict level 2//"
    "-//ietf//dtd html 2.0 strict//" "-//ietf//dtd html 2.0//" "-//ietf//dtd html 2.1e//"
    "-//ietf//dtd html 3.0//" "-//ietf//dtd html 3.2 final//" "-//ietf//dtd html 3.2//"
    "-//ietf//dtd html 3//" "-//ietf//dtd html level 0//" "-//ietf//dtd html level 1//"
    "-//ietf//dtd html level 2//" "-//ietf//dtd html level 3//"
    "-//ietf//dtd html strict level 0//" "-//ietf//dtd html strict level 1//"
    "-//ietf//dtd html strict level 2//" "-//ietf//dtd html strict level 3//"
    "-//ietf//dtd html strict//" "-//ietf//dtd html//"
    "-//metrius//dtd metrius presentational//"
    "-//microsoft//dtd internet explorer 2.0 html strict//"
    "-//microsoft//dtd internet explorer 2.0 html//"
    "-//microsoft//dtd internet explorer 2.0 tables//"
    "-//microsoft//dtd internet explorer 3.0 html strict//"
    "-//microsoft//dtd internet explorer 3.0 html//"
    "-//microsoft//dtd internet explorer 3.0 tables//"
    "-//netscape comm. corp.//dtd html//" "-//netscape comm. corp.//dtd strict html//"
    "-//o'reilly and associates//dtd html 2.0//"
    "-//o'reilly and associates//dtd html extended 1.0//"
    "-//o'reilly and associates//dtd html extended relaxed 1.0//"
    "-//sq//dtd html 2.0 hotmetal + extensions//"
    "-//softquad software//dtd hotmetal pro 6.0::19990601::extensions to html 4.0//"
    "-//softquad//dtd hotmetal pro 4.0::19971010::extensions to html 4.0//"
    "-//spyglass//dtd html 2.0 extended//" "-//sun microsystems corp.//dtd hotjava html//"
    "-//sun microsystems corp.//dtd hotjava strict html//"
    "-//w3c//dtd html 3 1995-03-24//" "-//w3c//dtd html 3.2 draft//"
    "-//w3c//dtd html 3.2 final//" "-//w3c//dtd html 3.2//" "-//w3c//dtd html 3.2s draft//"
    "-//w3c//dtd html 4.0 frameset//" "-//w3c//dtd html 4.0 transitional//"
    "-//w3c//dtd html experimental 19960712//" "-//w3c//dtd html experimental 970421//"
    "-//w3c//dtd w3 html//" "-//w3o//dtd w3 html 3.0//"
    "-//webtechs//dtd mozilla html 2.0//" "-//webtechs//dtd mozilla html//"))

(defun doctype-document-mode (tok)
  (let* ((name (token-name tok))
         (public (and (token-public-id tok) (ascii-downcase (token-public-id tok))))
         (system (and (token-system-id tok) (ascii-downcase (token-system-id tok))))
         (html4 (and public
                     (or (string-prefix-p "-//w3c//dtd html 4.01 frameset//" public)
                         (string-prefix-p "-//w3c//dtd html 4.01 transitional//" public)))))
    (cond ((or (token-force-quirks tok)
               (not (equal name "html"))
               (and public
                    (or (member public '("-//w3o//dtd w3 html strict 3.0//en//"
                                         "-/w3c/dtd html 4.0 transitional/en" "html")
                                :test #'string=)
                        (dolist (prefix *quirks-public-id-prefixes* nil)
                          (when (string-prefix-p prefix public) (return t)))))
               (and system
                    (string= system "http://www.ibm.com/data/dtd/v11/ibmxhtml1-transitional.dtd"))
               (and html4 (null system)))
           :quirks)
          ((or (and public
                    (or (string-prefix-p "-//w3c//dtd xhtml 1.0 frameset//" public)
                        (string-prefix-p "-//w3c//dtd xhtml 1.0 transitional//" public)))
               (and html4 system))
           :limited-quirks)
          (t :no-quirks))))

(defun parser-cannot-change-mode-p (document)
  "The \"parser cannot change the mode\" flag of DOCUMENT (a document that the
browser makes in no-quirks mode, as Chrome's JSON viewer)."
  (getf (node-plist document) :parser-cannot-change-mode))

(defun mode-initial (p tok)
  (flet ((anything-else ()
           (unless (parser-cannot-change-mode-p (parser-document p))
             (setf (document-mode (parser-document p)) :quirks))
           (setf (parser-mode p) :before-html)
           :reprocess))
    (case (token-type tok)
      (:characters (with-leading-whitespace (p tok :ignore) (anything-else)))
      (:comment (insert-comment p tok (parser-document p)))
      (:doctype
       (let ((document (parser-document p)))
         (append-child document
                       (make-doctype document (or (token-name tok) "")
                                     (or (token-public-id tok) "")
                                     (or (token-system-id tok) "")))
         (unless (parser-cannot-change-mode-p document)
           (setf (document-mode document) (doctype-document-mode tok)))
         (setf (parser-mode p) :before-html)
         nil))
      (t (anything-else)))))

(defun mode-before-html (p tok)
  (flet ((anything-else ()
           (let ((element (create-element p (nm "html") :html '())))
             (append-child (parser-document p) element)
             (push element (parser-open p))
             (setf (parser-mode p) :before-head)
             :reprocess)))
    (case (token-type tok)
      (:doctype nil)
      (:comment (insert-comment p tok (parser-document p)))
      (:characters (with-leading-whitespace (p tok :ignore) (anything-else)))
      (:start-tag
       (cond ((eq (token-name tok) (nm "html"))
              (let ((element (create-element p (nm "html") :html (token-attributes tok))))
                (append-child (parser-document p) element)
                (push element (parser-open p))
                (setf (parser-mode p) :before-head)
                nil))
             (t (anything-else))))
      (:end-tag
       (if (name-in (token-name tok) "head" "body" "html" "br")
           (anything-else)
           nil))
      (t (anything-else)))))

(defun mode-before-head (p tok)
  (flet ((anything-else ()
           (setf (parser-head p) (insert-element p (nm "head") '())
                 (parser-mode p) :in-head)
           :reprocess))
    (case (token-type tok)
      (:characters (with-leading-whitespace (p tok :ignore) (anything-else)))
      (:comment (insert-comment p tok))
      (:doctype nil)
      (:start-tag
       (cond ((eq (token-name tok) (nm "html")) (mode-in-body p tok))
             ((eq (token-name tok) (nm "head"))
              (setf (parser-head p) (insert-html-element p tok)
                    (parser-mode p) :in-head)
              nil)
             (t (anything-else))))
      (:end-tag
       (if (name-in (token-name tok) "head" "body" "html" "br")
           (anything-else)
           nil))
      (t (anything-else)))))

(defun mode-in-head (p tok)
  (flet ((anything-else ()
           (pop-node p)
           (setf (parser-mode p) :after-head)
           :reprocess))
    (case (token-type tok)
      (:characters (with-leading-whitespace (p tok :insert) (anything-else)))
      (:comment (insert-comment p tok))
      (:doctype nil)
      (:start-tag
       (let ((name (token-name tok)))
         (cond
           ((eq name (nm "html")) (mode-in-body p tok))
           ((name-in name "base" "basefont" "bgsound" "link" "meta")
            (insert-html-element p tok)
            (pop-node p)
            nil)
           ((eq name (nm "title")) (parse-text-element p tok (st :rcdata)))
           ((or (name-in name "noframes" "style")
                (and (eq name (nm "noscript")) (parser-scripting p)))
            (parse-text-element p tok (st :rawtext)))
           ((eq name (nm "noscript"))
            (insert-html-element p tok)
            (setf (parser-mode p) :in-head-noscript)
            nil)
           ((eq name (nm "script")) (parse-text-element p tok (st :script-data)))
           ((eq name (nm "template"))
            (push :marker (parser-formatting p))
            (setf (parser-frameset-ok p) nil
                  (parser-mode p) :in-template)
            (push :in-template (parser-template-modes p))
            (insert-template p tok)
            nil)
           ((eq name (nm "head")) nil)
           (t (anything-else)))))
      (:end-tag
       (let ((name (token-name tok)))
         (cond
           ((eq name (nm "head"))
            (pop-node p)
            (setf (parser-mode p) :after-head)
            nil)
           ((name-in name "body" "html" "br") (anything-else))
           ((eq name (nm "template"))
            (when (template-on-stack-p p)
              (generate-all-implied-end-tags-thoroughly p)
              (pop-until-name p (nm "template"))
              (clear-formatting-to-marker p)
              (pop (parser-template-modes p))
              (reset-insertion-mode p))
            nil)
           (t nil))))
      (t (anything-else)))))

(defun mode-in-head-noscript (p tok)
  (flet ((anything-else ()
           (pop-node p)
           (setf (parser-mode p) :in-head)
           :reprocess))
    (case (token-type tok)
      (:doctype nil)
      (:characters (with-leading-whitespace (p tok :insert) (anything-else)))
      (:comment (mode-in-head p tok))
      (:start-tag
       (let ((name (token-name tok)))
         (cond ((eq name (nm "html")) (mode-in-body p tok))
               ((name-in name "basefont" "bgsound" "link" "meta" "noframes" "style")
                (mode-in-head p tok))
               ((name-in name "head" "noscript") nil)
               (t (anything-else)))))
      (:end-tag
       (let ((name (token-name tok)))
         (cond ((eq name (nm "noscript"))
                (pop-node p)
                (setf (parser-mode p) :in-head)
                nil)
               ((eq name (nm "br")) (anything-else))
               (t nil))))
      (t (anything-else)))))

(defun mode-after-head (p tok)
  (flet ((anything-else ()
           (insert-element p (nm "body") '())
           (setf (parser-mode p) :in-body)
           :reprocess))
    (case (token-type tok)
      (:characters (with-leading-whitespace (p tok :insert) (anything-else)))
      (:comment (insert-comment p tok))
      (:doctype nil)
      (:start-tag
       (let ((name (token-name tok)))
         (cond
           ((eq name (nm "html")) (mode-in-body p tok))
           ((eq name (nm "body"))
            (insert-html-element p tok)
            (setf (parser-frameset-ok p) nil
                  (parser-mode p) :in-body)
            nil)
           ((eq name (nm "frameset"))
            (insert-html-element p tok)
            (setf (parser-mode p) :in-frameset)
            nil)
           ((name-in name "base" "basefont" "bgsound" "link" "meta" "noframes" "script"
                     "style" "template" "title")
            (let ((head (parser-head p)))
              (push head (parser-open p))
              (prog1 (mode-in-head p tok)
                (remove-from-stack p head))))
           ((eq name (nm "head")) nil)
           (t (anything-else)))))
      (:end-tag
       (let ((name (token-name tok)))
         (cond ((eq name (nm "template")) (mode-in-head p tok))
               ((name-in name "body" "html" "br") (anything-else))
               (t nil))))
      (t (anything-else)))))

(defun in-body-start-tag (p tok)
  (let ((name (token-name tok)))
    (cond
      ((eq name (nm "html"))
       (unless (template-on-stack-p p)
         (add-missing-attributes (lastcar (parser-open p)) tok))
       nil)
      ((name-in name "base" "basefont" "bgsound" "link" "meta" "noframes" "script" "style"
                "template" "title")
       (mode-in-head p tok))
      ((eq name (nm "body"))
       (let* ((open (parser-open p))
              (second (and (cdr open) (car (last open 2)))))
         (when (and second
                    (html-element-in second "body")
                    (not (template-on-stack-p p)))
           (setf (parser-frameset-ok p) nil)
           (add-missing-attributes second tok)))
       nil)
      ((eq name (nm "frameset"))
       (let* ((open (parser-open p))
              (second (and (cdr open) (car (last open 2)))))
         (when (and second
                    (html-element-in second "body")
                    (parser-frameset-ok p))
           (remove-node second)
           (loop while (cdr (parser-open p)) do (pop-node p))
           (insert-html-element p tok)
           (setf (parser-mode p) :in-frameset)))
       nil)
      ((name-in name "address" "article" "aside" "blockquote" "center" "details" "dialog"
                "dir" "div" "dl" "fieldset" "figcaption" "figure" "footer" "header"
                "hgroup" "main" "menu" "nav" "ol" "p" "search" "section" "summary" "ul")
       (close-p-if-in-button-scope p)
       (insert-html-element p tok)
       nil)
      ((name-in name "h1" "h2" "h3" "h4" "h5" "h6")
       (close-p-if-in-button-scope p)
       (when (html-element-in (current-node p) "h1" "h2" "h3" "h4" "h5" "h6")
         (pop-node p))
       (insert-html-element p tok)
       nil)
      ((name-in name "pre" "listing")
       (close-p-if-in-button-scope p)
       (insert-html-element p tok)
       (setf (parser-ignore-lf p) t
             (parser-frameset-ok p) nil)
       nil)
      ((eq name (nm "form"))
       (let ((in-template (parsing-template-contents-p p)))
         (unless (and (parser-form p) (not in-template))
           (close-p-if-in-button-scope p)
           (let ((element (insert-html-element p tok)))
             (unless in-template
               (setf (parser-form p) element)))))
       nil)
      ((eq name (nm "li"))
       (setf (parser-frameset-ok p) nil)
       (dolist (node (parser-open p))
         (cond ((html-element-in node "li")
                (generate-implied-end-tags p (nm "li"))
                (pop-until-name p (nm "li"))
                (return))
               ((and (special-p node)
                     (not (html-element-in node "address" "div" "p")))
                (return))))
       (close-p-if-in-button-scope p)
       (insert-html-element p tok)
       nil)
      ((name-in name "dd" "dt")
       (setf (parser-frameset-ok p) nil)
       (dolist (node (parser-open p))
         (cond ((html-element-in node "dd")
                (generate-implied-end-tags p (nm "dd"))
                (pop-until-name p (nm "dd"))
                (return))
               ((html-element-in node "dt")
                (generate-implied-end-tags p (nm "dt"))
                (pop-until-name p (nm "dt"))
                (return))
               ((and (special-p node)
                     (not (html-element-in node "address" "div" "p")))
                (return))))
       (close-p-if-in-button-scope p)
       (insert-html-element p tok)
       nil)
      ((eq name (nm "plaintext"))
       (close-p-if-in-button-scope p)
       (insert-html-element p tok)
       (setf (parser-state p) (st :plaintext))
       nil)
      ((eq name (nm "button"))
       (when (in-scope-p p (nm "button"))
         (generate-implied-end-tags p)
         (pop-until-name p (nm "button")))
       (reconstruct-formatting p)
       (insert-html-element p tok)
       (setf (parser-frameset-ok p) nil)
       nil)
      ((eq name (nm "a"))
       (let ((existing (dolist (entry (parser-formatting p) nil)
                         (when (eq entry :marker) (return nil))
                         (when (html-element-in entry "a") (return entry)))))
         (when existing
           (adoption-agency p name)
           (remove-from-formatting p existing)
           (remove-from-stack p existing)))
       (reconstruct-formatting p)
       (push-formatting p (insert-html-element p tok))
       nil)
      ((name-in name "b" "big" "code" "em" "font" "i" "s" "small" "strike" "strong" "tt" "u")
       (reconstruct-formatting p)
       (push-formatting p (insert-html-element p tok))
       nil)
      ((eq name (nm "nobr"))
       (reconstruct-formatting p)
       (when (in-scope-p p (nm "nobr"))
         (adoption-agency p name)
         (reconstruct-formatting p))
       (push-formatting p (insert-html-element p tok))
       nil)
      ((name-in name "applet" "marquee" "object")
       (reconstruct-formatting p)
       (insert-html-element p tok)
       (push :marker (parser-formatting p))
       (setf (parser-frameset-ok p) nil)
       nil)
      ((eq name (nm "table"))
       (unless (eq (document-mode (parser-document p)) :quirks)
         (close-p-if-in-button-scope p))
       (insert-html-element p tok)
       (setf (parser-frameset-ok p) nil
             (parser-mode p) :in-table)
       nil)
      ((name-in name "area" "br" "embed" "img" "keygen" "wbr")
       (reconstruct-formatting p)
       (insert-html-element p tok)
       (pop-node p)
       (setf (parser-frameset-ok p) nil)
       nil)
      ((eq name (nm "input"))
       (unless (and (parser-context p) (html-element-in (parser-context p) "select"))
         (when (in-scope-p p (nm "select"))
           (pop-until-name p (nm "select")))
         (reconstruct-formatting p)
         (insert-html-element p tok)
         (pop-node p)
         (let ((type (token-attribute tok (nm "type"))))
           (unless (and type (ascii-equal type "hidden"))
             (setf (parser-frameset-ok p) nil))))
       nil)
      ((name-in name "param" "source" "track")
       (insert-html-element p tok)
       (pop-node p)
       nil)
      ((eq name (nm "hr"))
       (close-p-if-in-button-scope p)
       (when (in-scope-p p (nm "select"))
         (generate-implied-end-tags p))
       (insert-html-element p tok)
       (pop-node p)
       (setf (parser-frameset-ok p) nil)
       nil)
      ((eq name (nm "image"))
       (setf (token-name tok) (nm "img"))
       :reprocess)
      ((eq name (nm "textarea"))
       (insert-html-element p tok)
       (setf (parser-ignore-lf p) t
             (parser-state p) (st :rcdata)
             (parser-original-mode p) (parser-mode p)
             (parser-frameset-ok p) nil
             (parser-mode p) :text)
       nil)
      ((eq name (nm "xmp"))
       (close-p-if-in-button-scope p)
       (reconstruct-formatting p)
       (setf (parser-frameset-ok p) nil)
       (parse-text-element p tok (st :rawtext)))
      ((eq name (nm "iframe"))
       (setf (parser-frameset-ok p) nil)
       (parse-text-element p tok (st :rawtext)))
      ((or (eq name (nm "noembed"))
           (and (eq name (nm "noscript")) (parser-scripting p)))
       (parse-text-element p tok (st :rawtext)))
      ((eq name (nm "select"))
       (cond ((and (parser-context p) (html-element-in (parser-context p) "select")))
             ((in-scope-p p (nm "select"))
              (pop-until-name p (nm "select")))
             (t
              (reconstruct-formatting p)
              (insert-html-element p tok)
              (setf (parser-frameset-ok p) nil)))
       nil)
      ((eq name (nm "option"))
       (cond ((in-scope-p p (nm "select"))
              (generate-implied-end-tags p (nm "optgroup")))
             ((html-element-in (current-node p) "option")
              (pop-node p)))
       (reconstruct-formatting p)
       (insert-html-element p tok)
       nil)
      ((eq name (nm "optgroup"))
       (cond ((in-scope-p p (nm "select"))
              (generate-implied-end-tags p))
             ((html-element-in (current-node p) "option")
              (pop-node p)))
       (reconstruct-formatting p)
       (insert-html-element p tok)
       nil)
      ((name-in name "rb" "rtc")
       (when (in-scope-p p (nm "ruby"))
         (generate-implied-end-tags p))
       (insert-html-element p tok)
       nil)
      ((name-in name "rp" "rt")
       (when (in-scope-p p (nm "ruby"))
         (generate-implied-end-tags p (nm "rtc")))
       (insert-html-element p tok)
       nil)
      ((eq name (nm "math"))
       (reconstruct-formatting p)
       (insert-element p name (adjust-foreign-attributes (token-attributes tok) :mathml)
                       :mathml)
       (when (token-self-closing tok) (pop-node p))
       nil)
      ((eq name (nm "svg"))
       (reconstruct-formatting p)
       (insert-element p name (adjust-foreign-attributes (token-attributes tok) :svg) :svg)
       (when (token-self-closing tok) (pop-node p))
       nil)
      ((name-in name "caption" "col" "colgroup" "frame" "head" "tbody" "td" "tfoot" "th"
                "thead" "tr")
       nil)
      (t
       (reconstruct-formatting p)
       (insert-html-element p tok)
       nil))))

(defun in-body-end-tag (p tok)
  (let ((name (token-name tok)))
    (cond
      ((eq name (nm "template")) (mode-in-head p tok))
      ((eq name (nm "body"))
       (when (in-scope-p p (nm "body"))
         (setf (parser-mode p) :after-body))
       nil)
      ((eq name (nm "html"))
       (cond ((in-scope-p p (nm "body"))
              (setf (parser-mode p) :after-body)
              :reprocess)
             (t nil)))
      ((name-in name "address" "article" "aside" "blockquote" "button" "center" "details"
                "dialog" "dir" "div" "dl" "fieldset" "figcaption" "figure" "footer"
                "header" "hgroup" "listing" "main" "menu" "nav" "ol" "pre" "search"
                "section" "select" "summary" "ul")
       (when (in-scope-p p name)
         (generate-implied-end-tags p)
         (pop-until-name p name))
       nil)
      ((eq name (nm "form"))
       (cond ((not (parsing-template-contents-p p))
              (let ((node (parser-form p)))
                (setf (parser-form p) nil)
                (when (and node (element-in-scope-p p node))
                  (generate-implied-end-tags p)
                  (remove-from-stack p node))))
             ((in-scope-p p name)
              (generate-implied-end-tags p)
              (pop-until-name p name)))
       nil)
      ((eq name (nm "p"))
       (unless (in-scope-p p name :button)
         (insert-element p name '()))
       (close-p-element p)
       nil)
      ((eq name (nm "li"))
       (when (in-scope-p p name :list-item)
         (generate-implied-end-tags p name)
         (pop-until-name p name))
       nil)
      ((name-in name "dd" "dt")
       (when (in-scope-p p name)
         (generate-implied-end-tags p name)
         (pop-until-name p name))
       nil)
      ((name-in name "h1" "h2" "h3" "h4" "h5" "h6")
       (when (heading-in-scope-p p)
         (generate-implied-end-tags p)
         (loop
           (let ((node (pop-node p)))
             (when (or (null node)
                       (html-element-in node "h1" "h2" "h3" "h4" "h5" "h6"))
               (return)))))
       nil)
      ((name-in name "a" "b" "big" "code" "em" "font" "i" "nobr" "s" "small" "strike"
                "strong" "tt" "u")
       (adoption-agency p name))
      ((name-in name "applet" "marquee" "object")
       (when (in-scope-p p name)
         (generate-implied-end-tags p)
         (pop-until-name p name)
         (clear-formatting-to-marker p))
       nil)
      ((eq name (nm "br"))
       (reconstruct-formatting p)
       (insert-element p name '())
       (pop-node p)
       (setf (parser-frameset-ok p) nil)
       nil)
      (t (any-other-end-tag p name)))))

(defun mode-in-body (p tok)
  (case (token-type tok)
    (:characters
     (reconstruct-formatting p)
     (let ((data (token-data tok)) (start (token-start tok)) (end (token-end tok)))
       (insert-characters p data start end)
       (when (and (parser-frameset-ok p)
                  (not (all-whitespace-p data start end)))
         (setf (parser-frameset-ok p) nil)))
     nil)
    (:start-tag (in-body-start-tag p tok))
    (:end-tag (in-body-end-tag p tok))
    (:comment (insert-comment p tok))
    (:eof
     (if (parser-template-modes p)
         (mode-in-template p tok)
         (stop-parsing p)))
    (t nil)))                           ; :null and :doctype are ignored

(defun mode-text (p tok)
  (case (token-type tok)
    (:characters
     (insert-characters p (token-data tok) (token-start tok) (token-end tok))
     nil)
    (:eof
     (pop-node p)
     (setf (parser-mode p) (parser-original-mode p))
     :reprocess)
    (:end-tag
     (let ((element (pop-node p)))
       (setf (parser-mode p) (parser-original-mode p))
       (when (and (parser-script-hook p)
                  (eq (token-name tok) (nm "script"))
                  element
                  (html-element-in element "script"))
         (flush-text p)
         (funcall (parser-script-hook p) element p)))
     nil)
    (t nil)))

(defun clear-stack-to (p kind)
  "Clear the stack back to a table (body, row) context."
  (loop
    (let ((node (current-node p)))
      (when (or (null node)
                (ecase kind
                  (:table (html-element-in node "table" "template" "html"))
                  (:body (html-element-in node "tbody" "tfoot" "thead" "template" "html"))
                  (:row (html-element-in node "tr" "template" "html"))))
        (return))
      (pop-node p))))

(defun in-table-anything-else (p tok)
  (setf (parser-foster-parenting p) t)
  (prog1 (mode-in-body p tok)
    (setf (parser-foster-parenting p) nil)))

(defun mode-in-table (p tok)
  (case (token-type tok)
    ((:characters :null)
     (cond ((html-element-in (current-node p) "table" "tbody" "template" "tfoot" "thead" "tr")
            (sbuf-clear (parser-table-text p))
            (setf (parser-original-mode p) (parser-mode p)
                  (parser-mode p) :in-table-text)
            :reprocess)
           (t (in-table-anything-else p tok))))
    (:comment (insert-comment p tok))
    (:doctype nil)
    (:start-tag
     (let ((name (token-name tok)))
       (cond
         ((eq name (nm "caption"))
          (clear-stack-to p :table)
          (push :marker (parser-formatting p))
          (insert-html-element p tok)
          (setf (parser-mode p) :in-caption)
          nil)
         ((eq name (nm "colgroup"))
          (clear-stack-to p :table)
          (insert-html-element p tok)
          (setf (parser-mode p) :in-column-group)
          nil)
         ((eq name (nm "col"))
          (clear-stack-to p :table)
          (insert-element p (nm "colgroup") '())
          (setf (parser-mode p) :in-column-group)
          :reprocess)
         ((name-in name "tbody" "tfoot" "thead")
          (clear-stack-to p :table)
          (insert-html-element p tok)
          (setf (parser-mode p) :in-table-body)
          nil)
         ((name-in name "td" "th" "tr")
          (clear-stack-to p :table)
          (insert-element p (nm "tbody") '())
          (setf (parser-mode p) :in-table-body)
          :reprocess)
         ((eq name (nm "table"))
          (cond ((in-scope-p p name :table)
                 (pop-until-name p name)
                 (reset-insertion-mode p)
                 :reprocess)
                (t nil)))
         ((name-in name "style" "script" "template") (mode-in-head p tok))
         ((eq name (nm "input"))
          (let ((type (token-attribute tok (nm "type"))))
            (cond ((and type (ascii-equal type "hidden"))
                   (insert-html-element p tok)
                   (pop-node p)
                   nil)
                  (t (in-table-anything-else p tok)))))
         ((eq name (nm "form"))
          (let ((in-template (parsing-template-contents-p p)))
            (unless (and (parser-form p) (not in-template))
              (let ((element (insert-html-element p tok)))
                (unless in-template (setf (parser-form p) element))
                (pop-node p))))
          nil)
         (t (in-table-anything-else p tok)))))
    (:end-tag
     (let ((name (token-name tok)))
       (cond
         ((eq name (nm "table"))
          (when (in-scope-p p name :table)
            (pop-until-name p name)
            (reset-insertion-mode p))
          nil)
         ((name-in name "body" "caption" "col" "colgroup" "html" "tbody" "td" "tfoot" "th"
                   "thead" "tr")
          nil)
         ((eq name (nm "template")) (mode-in-head p tok))
         (t (in-table-anything-else p tok)))))
    (:eof (mode-in-body p tok))
    (t (in-table-anything-else p tok))))

(defun mode-in-table-text (p tok)
  (case (token-type tok)
    (:null nil)
    (:characters
     (sbuf-append (parser-table-text p) (token-data tok) (token-start tok) (token-end tok))
     nil)
    (t
     (let* ((buf (parser-table-text p))
            (string (sbuf-str buf))
            (length (sbuf-len buf)))
       (when (plusp length)
         (cond ((all-whitespace-p string 0 length)
                (insert-characters p string 0 length))
               (t
                (setf (parser-foster-parenting p) t)
                (reconstruct-formatting p)
                (insert-characters p string 0 length)
                (setf (parser-frameset-ok p) nil
                      (parser-foster-parenting p) nil))))
       (sbuf-clear buf))
     (setf (parser-mode p) (parser-original-mode p))
     :reprocess)))

(defun close-caption (p)
  "Close the caption element; false when there is none in table scope."
  (when (in-scope-p p (nm "caption") :table)
    (generate-implied-end-tags p)
    (pop-until-name p (nm "caption"))
    (clear-formatting-to-marker p)
    (setf (parser-mode p) :in-table)
    t))

(defun mode-in-caption (p tok)
  (case (token-type tok)
    (:start-tag
     (cond ((name-in (token-name tok) "caption" "col" "colgroup" "tbody" "td" "tfoot" "th"
                     "thead" "tr")
            (if (close-caption p) :reprocess nil))
           (t (mode-in-body p tok))))
    (:end-tag
     (let ((name (token-name tok)))
       (cond ((eq name (nm "caption")) (close-caption p) nil)
             ((eq name (nm "table")) (if (close-caption p) :reprocess nil))
             ((name-in name "body" "col" "colgroup" "html" "tbody" "td" "tfoot" "th"
                       "thead" "tr")
              nil)
             (t (mode-in-body p tok)))))
    (t (mode-in-body p tok))))

(defun mode-in-column-group (p tok)
  (flet ((anything-else ()
           (cond ((html-element-in (current-node p) "colgroup")
                  (pop-node p)
                  (setf (parser-mode p) :in-table)
                  :reprocess)
                 (t
                  ;; the token is ignored; drop the characters before the
                  ;; next whitespace
                  (when (eq (token-type tok) :characters)
                    (let ((data (token-data tok)) (i (token-start tok)))
                      (loop while (and (< i (token-end tok))
                                       (not (html-whitespace-p (schar data i))))
                            do (incf i))
                      (setf (token-start tok) i)
                      (when (< i (token-end tok))
                        (return-from mode-in-column-group :reprocess))))
                  nil))))
    (case (token-type tok)
      (:characters (with-leading-whitespace (p tok :insert) (anything-else)))
      (:comment (insert-comment p tok))
      (:doctype nil)
      (:start-tag
       (let ((name (token-name tok)))
         (cond ((eq name (nm "html")) (mode-in-body p tok))
               ((eq name (nm "col"))
                (insert-html-element p tok)
                (pop-node p)
                nil)
               ((eq name (nm "template")) (mode-in-head p tok))
               (t (anything-else)))))
      (:end-tag
       (let ((name (token-name tok)))
         (cond ((eq name (nm "colgroup"))
                (when (html-element-in (current-node p) "colgroup")
                  (pop-node p)
                  (setf (parser-mode p) :in-table))
                nil)
               ((eq name (nm "col")) nil)
               ((eq name (nm "template")) (mode-in-head p tok))
               (t (anything-else)))))
      (:eof (mode-in-body p tok))
      (t (anything-else)))))

(defun mode-in-table-body (p tok)
  (flet ((close-body ()
           ;; true when a table body was closed
           (when (or (in-scope-p p (nm "tbody") :table)
                     (in-scope-p p (nm "thead") :table)
                     (in-scope-p p (nm "tfoot") :table))
             (clear-stack-to p :body)
             (pop-node p)
             (setf (parser-mode p) :in-table)
             t)))
    (case (token-type tok)
      (:start-tag
       (let ((name (token-name tok)))
         (cond ((eq name (nm "tr"))
                (clear-stack-to p :body)
                (insert-html-element p tok)
                (setf (parser-mode p) :in-row)
                nil)
               ((name-in name "th" "td")
                (clear-stack-to p :body)
                (insert-element p (nm "tr") '())
                (setf (parser-mode p) :in-row)
                :reprocess)
               ((name-in name "caption" "col" "colgroup" "tbody" "tfoot" "thead")
                (if (close-body) :reprocess nil))
               (t (mode-in-table p tok)))))
      (:end-tag
       (let ((name (token-name tok)))
         (cond ((name-in name "tbody" "tfoot" "thead")
                (when (in-scope-p p name :table)
                  (clear-stack-to p :body)
                  (pop-node p)
                  (setf (parser-mode p) :in-table))
                nil)
               ((eq name (nm "table"))
                (if (close-body) :reprocess nil))
               ((name-in name "body" "caption" "col" "colgroup" "html" "td" "th" "tr")
                nil)
               (t (mode-in-table p tok)))))
      (t (mode-in-table p tok)))))

(defun mode-in-row (p tok)
  (flet ((close-row ()
           (when (in-scope-p p (nm "tr") :table)
             (clear-stack-to p :row)
             (pop-node p)
             (setf (parser-mode p) :in-table-body)
             t)))
    (case (token-type tok)
      (:start-tag
       (let ((name (token-name tok)))
         (cond ((name-in name "th" "td")
                (clear-stack-to p :row)
                (insert-html-element p tok)
                (setf (parser-mode p) :in-cell)
                (push :marker (parser-formatting p))
                nil)
               ((name-in name "caption" "col" "colgroup" "tbody" "tfoot" "thead" "tr")
                (if (close-row) :reprocess nil))
               (t (mode-in-table p tok)))))
      (:end-tag
       (let ((name (token-name tok)))
         (cond ((eq name (nm "tr")) (close-row) nil)
               ((eq name (nm "table")) (if (close-row) :reprocess nil))
               ((name-in name "tbody" "tfoot" "thead")
                (if (and (in-scope-p p name :table) (close-row)) :reprocess nil))
               ((name-in name "body" "caption" "col" "colgroup" "html" "td" "th")
                nil)
               (t (mode-in-table p tok)))))
      (t (mode-in-table p tok)))))

(defun close-cell (p)
  (generate-implied-end-tags p)
  (loop
    (let ((node (pop-node p)))
      (when (or (null node) (html-element-in node "td" "th")) (return))))
  (clear-formatting-to-marker p)
  (setf (parser-mode p) :in-row))

(defun mode-in-cell (p tok)
  (case (token-type tok)
    (:start-tag
     (cond ((name-in (token-name tok) "caption" "col" "colgroup" "tbody" "td" "tfoot" "th"
                     "thead" "tr")
            (cond ((or (in-scope-p p (nm "td") :table) (in-scope-p p (nm "th") :table))
                   (close-cell p)
                   :reprocess)
                  (t nil)))
           (t (mode-in-body p tok))))
    (:end-tag
     (let ((name (token-name tok)))
       (cond ((name-in name "td" "th")
              (when (in-scope-p p name :table)
                (generate-implied-end-tags p)
                (pop-until-name p name)
                (clear-formatting-to-marker p)
                (setf (parser-mode p) :in-row))
              nil)
             ((name-in name "body" "caption" "col" "colgroup" "html") nil)
             ((name-in name "table" "tbody" "tfoot" "thead" "tr")
              (cond ((in-scope-p p name :table)
                     (close-cell p)
                     :reprocess)
                    (t nil)))
             (t (mode-in-body p tok)))))
    (t (mode-in-body p tok))))

(defun mode-in-template (p tok)
  (flet ((switch-to (mode)
           (pop (parser-template-modes p))
           (push mode (parser-template-modes p))
           (setf (parser-mode p) mode)
           :reprocess))
    (case (token-type tok)
      (:start-tag
       (let ((name (token-name tok)))
         (cond ((name-in name "base" "basefont" "bgsound" "link" "meta" "noframes" "script"
                         "style" "template" "title")
                (mode-in-head p tok))
               ((name-in name "caption" "colgroup" "tbody" "tfoot" "thead")
                (switch-to :in-table))
               ((eq name (nm "col")) (switch-to :in-column-group))
               ((eq name (nm "tr")) (switch-to :in-table-body))
               ((name-in name "td" "th") (switch-to :in-row))
               (t (switch-to :in-body)))))
      (:end-tag
       (if (eq (token-name tok) (nm "template"))
           (mode-in-head p tok)
           nil))
      (:eof
       (cond ((not (template-on-stack-p p)) (stop-parsing p))
             (t
              (pop-until-name p (nm "template"))
              (clear-formatting-to-marker p)
              (pop (parser-template-modes p))
              (reset-insertion-mode p)
              :reprocess)))
      (t (mode-in-body p tok)))))

(defun mode-after-body (p tok)
  (flet ((anything-else ()
           (setf (parser-mode p) :in-body)
           :reprocess))
    (case (token-type tok)
      (:characters
       ;; whitespace is processed as in body
       (let* ((data (token-data tok))
              (start (token-start tok))
              (k (whitespace-end data start (token-end tok))))
         (when (> k start)
           (reconstruct-formatting p)
           (insert-characters p data start k)
           (setf (token-start tok) k))
         (if (= k (token-end tok)) nil (anything-else))))
      (:comment (insert-comment p tok (lastcar (parser-open p))))
      (:doctype nil)
      (:start-tag
       (if (eq (token-name tok) (nm "html"))
           (mode-in-body p tok)
           (anything-else)))
      (:end-tag
       (cond ((eq (token-name tok) (nm "html"))
              (unless (parser-context p)
                (setf (parser-mode p) :after-after-body))
              nil)
             (t (anything-else))))
      (:eof (stop-parsing p))
      (t (anything-else)))))

(defun insert-whitespace-only (p tok)
  "Insert the whitespace characters of TOK and drop the others."
  (let ((data (token-data tok)) (i (token-start tok)) (end (token-end tok)))
    (loop
      (when (>= i end) (return))
      (let ((k (whitespace-end data i end)))
        (insert-characters p data i k)
        (setf i k)
        (loop while (and (< i end) (not (html-whitespace-p (schar data i))))
              do (incf i)))))
  nil)

(defun mode-in-frameset (p tok)
  (case (token-type tok)
    (:characters (insert-whitespace-only p tok))
    (:comment (insert-comment p tok))
    (:start-tag
     (let ((name (token-name tok)))
       (cond ((eq name (nm "html")) (mode-in-body p tok))
             ((eq name (nm "frameset")) (insert-html-element p tok) nil)
             ((eq name (nm "frame"))
              (insert-html-element p tok)
              (pop-node p)
              nil)
             ((eq name (nm "noframes")) (mode-in-head p tok))
             (t nil))))
    (:end-tag
     (when (and (eq (token-name tok) (nm "frameset"))
                (cdr (parser-open p)))
       (pop-node p)
       (when (and (null (parser-context p))
                  (not (html-element-in (current-node p) "frameset")))
         (setf (parser-mode p) :after-frameset)))
     nil)
    (:eof (stop-parsing p))
    (t nil)))

(defun mode-after-frameset (p tok)
  (case (token-type tok)
    (:characters (insert-whitespace-only p tok))
    (:comment (insert-comment p tok))
    (:start-tag
     (let ((name (token-name tok)))
       (cond ((eq name (nm "html")) (mode-in-body p tok))
             ((eq name (nm "noframes")) (mode-in-head p tok))
             (t nil))))
    (:end-tag
     (when (eq (token-name tok) (nm "html"))
       (setf (parser-mode p) :after-after-frameset))
     nil)
    (:eof (stop-parsing p))
    (t nil)))

(defun mode-after-after-body (p tok)
  (flet ((anything-else ()
           (setf (parser-mode p) :in-body)
           :reprocess))
    (case (token-type tok)
      (:comment (insert-comment p tok (parser-document p)))
      (:doctype nil)
      (:characters
       (let* ((data (token-data tok))
              (start (token-start tok))
              (k (whitespace-end data start (token-end tok))))
         (when (> k start)
           (reconstruct-formatting p)
           (insert-characters p data start k)
           (setf (token-start tok) k))
         (if (= k (token-end tok)) nil (anything-else))))
      (:start-tag
       (if (eq (token-name tok) (nm "html"))
           (mode-in-body p tok)
           (anything-else)))
      (:eof (stop-parsing p))
      (t (anything-else)))))

(defun mode-after-after-frameset (p tok)
  (case (token-type tok)
    (:comment (insert-comment p tok (parser-document p)))
    (:characters
     ;; whitespace is processed as in body; the rest is ignored
     (let ((data (token-data tok)) (i (token-start tok)) (end (token-end tok)))
       (loop
         (when (>= i end) (return))
         (let ((k (whitespace-end data i end)))
           (when (> k i)
             (reconstruct-formatting p)
             (insert-characters p data i k))
           (setf i k)
           (loop while (and (< i end) (not (html-whitespace-p (schar data i))))
                 do (incf i)))))
     nil)
    (:start-tag
     (let ((name (token-name tok)))
       (cond ((eq name (nm "html")) (mode-in-body p tok))
             ((eq name (nm "noframes")) (mode-in-head p tok))
             (t nil))))
    (:eof (stop-parsing p))
    (t nil)))

(defun run-mode (p mode tok)
  (case mode
    (:in-body (mode-in-body p tok))
    (:text (mode-text p tok))
    (:in-cell (mode-in-cell p tok))
    (:in-row (mode-in-row p tok))
    (:in-table-body (mode-in-table-body p tok))
    (:in-table (mode-in-table p tok))
    (:in-table-text (mode-in-table-text p tok))
    (:in-head (mode-in-head p tok))
    (:after-head (mode-after-head p tok))
    (:before-head (mode-before-head p tok))
    (:before-html (mode-before-html p tok))
    (:initial (mode-initial p tok))
    (:in-head-noscript (mode-in-head-noscript p tok))
    (:in-caption (mode-in-caption p tok))
    (:in-column-group (mode-in-column-group p tok))
    (:in-template (mode-in-template p tok))
    (:after-body (mode-after-body p tok))
    (:in-frameset (mode-in-frameset p tok))
    (:after-frameset (mode-after-frameset p tok))
    (:after-after-body (mode-after-after-body p tok))
    (:after-after-frameset (mode-after-after-frameset p tok))
    (t (error "No insertion mode ~S" mode))))

;;; ---- foreign content

(defun foreign-breakout-p (tok)
  (let ((name (token-name tok)))
    (or (name-in name "b" "big" "blockquote" "body" "br" "center" "code" "dd" "div" "dl"
                 "dt" "em" "embed" "h1" "h2" "h3" "h4" "h5" "h6" "head" "hr" "i" "img"
                 "li" "listing" "menu" "meta" "nobr" "ol" "p" "pre" "ruby" "s" "small"
                 "span" "strong" "strike" "sub" "sup" "table" "tt" "u" "ul" "var")
        (and (eq name (nm "font"))
             (dolist (a (token-attributes tok) nil)
               (when (name-in (attr-name a) "color" "face" "size") (return t)))))))

(defun pop-foreign-elements (p)
  (loop
    (let ((node (current-node p)))
      (when (or (null node)
                (eq (element-namespace node) :html)
                (mathml-text-integration-point-p node)
                (html-integration-point-p node))
        (return))
      (pop-node p))))

(defun mode-foreign (p tok)
  (case (token-type tok)
    (:null
     (insert-characters p *replacement-string* 0 1)
     nil)
    (:characters
     (let ((data (token-data tok)) (start (token-start tok)) (end (token-end tok)))
       (insert-characters p data start end)
       (when (and (parser-frameset-ok p)
                  (not (all-whitespace-p data start end)))
         (setf (parser-frameset-ok p) nil)))
     nil)
    (:comment (insert-comment p tok))
    (:doctype nil)
    (:start-tag
     (cond
       ((foreign-breakout-p tok)
        (pop-foreign-elements p)
        (run-mode p (parser-mode p) tok))
       (t
        (let* ((node (adjusted-current-node p))
               (namespace (element-namespace node))
               (name (token-name tok)))
          (when (eq namespace :svg)
            (let ((entry (assoc name *svg-element-map* :test #'eq)))
              (when entry (setf name (cdr entry)))))
          (insert-element p name (adjust-foreign-attributes (token-attributes tok) namespace)
                          namespace)
          (when (token-self-closing tok)
            (pop-node p)))
        nil)))
    (:end-tag
     (let ((name (token-name tok)))
       (cond
         ((name-in name "br" "p")
          (pop-foreign-elements p)
          (run-mode p (parser-mode p) tok))
         (t
          (let ((tail (parser-open p)))
            (loop
              (let ((node (car tail)))
                (when (null (cdr tail)) (return nil))
                (when (string= (ascii-downcase (element-local-name node)) name)
                  (pop-until-element p node)
                  (return nil))
                (setf tail (cdr tail))
                (when (eq (element-namespace (car tail)) :html)
                  (return (run-mode p (parser-mode p) tok))))))))))
    (t nil)))

;;; ---- the dispatcher

(defun tree-construction (p tok)
  "Process the token TOK: the handler of the tokenizer."
  (declare (type parser p) (type token tok))
  (when (parser-ignore-lf p)
    (setf (parser-ignore-lf p) nil)
    (when (and (eq (token-type tok) :characters)
               (char= (schar (token-data tok) (token-start tok)) #\Newline))
      (incf (token-start tok))
      (when (= (token-start tok) (token-end tok))
        (return-from tree-construction nil))))
  (loop
    (let* ((node (adjusted-current-node p))
           (type (token-type tok))
           (result
             (if (or (null node)
                     (eq (element-namespace node) :html)
                     (eq type :eof)
                     (and (mathml-text-integration-point-p node)
                          (or (eq type :characters) (eq type :null)
                              (and (eq type :start-tag)
                                   (not (name-in (token-name tok) "mglyph" "malignmark")))))
                     (and (eq type :start-tag)
                          (eq (token-name tok) (nm "svg"))
                          (eq (element-namespace node) :mathml)
                          (eq (element-local-name node) (nm "annotation-xml")))
                     (and (or (eq type :start-tag) (eq type :characters) (eq type :null))
                          (html-integration-point-p node)))
                 (run-mode p (parser-mode p) tok)
                 (mode-foreign p tok))))
      (unless (eq result :reprocess) (return))))
  nil)

;;; ---- entry points

(defun make-parser (string &key url scripting encoding script-hook document
                            (shadow-roots t))
  "A parser for the HTML document in STRING.  RUN-PARSER parses it into
PARSER-DOCUMENT.  SCRIPT-HOOK, when given, is called with a script element
and the parser at the end tag of each script element; it may call
INSERT-INPUT (document.write).  SHADOW-ROOTS allows declarative shadow
roots (<template shadowrootmode>)."
  (let ((input (preprocess-input string))
        (document (or document (make-document :url url))))
    (when encoding (setf (document-encoding document) encoding))
    (%make-parser :input input :end (length input)
                  :handler #'tree-construction
                  :document document
                  :scripting scripting
                  :shadow-roots shadow-roots
                  :script-hook script-hook)))

(defun make-fragment-parser (string context &key scripting script-hook)
  "A parser for the HTML fragment in STRING, with the element CONTEXT as
its context (the HTML fragment parsing algorithm)."
  (let* ((input (preprocess-input string))
         (document (or (node-document context) (make-document)))
         (p (%make-parser :input input :end (length input)
                          :handler #'tree-construction
                          :document document
                          :scripting scripting
                          :script-hook script-hook
                          :context context)))
    (when (eq (element-namespace context) :html)
      (let ((name (element-local-name context)))
        (setf (parser-state p)
              (cond ((name-in name "title" "textarea") (st :rcdata))
                    ((name-in name "style" "xmp" "iframe" "noembed" "noframes") (st :rawtext))
                    ((eq name (nm "script")) (st :script-data))
                    ((eq name (nm "noscript")) (if scripting (st :rawtext) (st :data)))
                    ((eq name (nm "plaintext")) (st :plaintext))
                    (t (st :data))))))
    ;; the root is an html element that is in no document
    (push (create-element p (nm "html") :html '()) (parser-open p))
    (when (html-element-in context "template")
      (push :in-template (parser-template-modes p)))
    (reset-insertion-mode p)
    (do ((node context (node-parent node)))
        ((null node))
      (when (and (element-p node) (html-element-in node "form"))
        (setf (parser-form p) node)
        (return)))
    p))

(defun run-parser (parser)
  "Parse the input of PARSER to its end.  Returns PARSER."
  (clairn.stages:with-stage (:parse)
    (run-tokenizer parser)
    (flush-text parser)
    parser))

(defun run-parser-partly (parser tail)
  "Parse the input of PARSER up to TAIL characters before its end, without
the end of the file: the parser that document.open made, before
document.close (TAIL 0), or the text that document.write inserted.  The
tokenizer stops early when the script hook sets PARSER-PAUSE.  Returns PARSER."
  (let ((old (parser-tail parser)))
    (setf (parser-tail parser) tail)
    (unwind-protect (progn (run-tokenizer parser) (flush-text parser))
      (setf (parser-tail parser) old))
    parser))

(defun parse-written-input (parser)
  "document.write inserted text into the input of PARSER (INSERT-INPUT)
while its script hook runs: as HTML, the text is parsed up to the insertion
point (after it) now, before the script goes on; the writes after it go to
the insertion point."
  (let ((tail (- (parser-end parser) (third (parser-write-mark parser)))))
    (run-parser-partly parser tail)
    (setf (parser-write-mark parser)
          (list (parser-input parser) (parser-pos parser) (- (parser-end parser) tail)))
    parser))

(defun parse-html (string &key url scripting encoding script-hook (shadow-roots t))
  "Parse the HTML document in STRING and return the CLAIRN.DOM:DOCUMENT.
SCRIPTING is the scripting flag (it changes how noscript is parsed).
SHADOW-ROOTS allows declarative shadow roots (<template shadowrootmode>)."
  (parser-document
   (run-parser (make-parser string :url url :scripting scripting :encoding encoding
                                   :script-hook script-hook :shadow-roots shadow-roots))))

(defun parse-html-fragment (string context-element &key scripting script-hook)
  "Parse STRING as the children of CONTEXT-ELEMENT (as innerHTML does) and
return a document fragment that holds the new nodes."
  (let* ((p (run-parser (make-fragment-parser string context-element
                                              :scripting scripting :script-hook script-hook)))
         (root (lastcar (parser-open p)))
         (fragment (make-document-fragment (parser-document p))))
    (loop while (node-first-child root)
          do (append-child fragment (node-first-child root)))
    fragment))
