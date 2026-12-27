;;;; HTMLElement and the interfaces of the HTML elements: reflected
;;;; attributes, and the state of form controls that scripts see.

(defpackage :clairn/script/html
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host #:host-element-metric #:host-element-rect
                #:host-flush-layout #:host-scroll-position #:host-svg-bbox #:window #:window-closed
                #:window-document #:window-focus #:window-js)
  (:import-from :clairn/script/binding #:%args #:&args #:*element-interface-function* #:*ifaces*
                #:add-member #:arg #:call-helper #:definterface #:dict-bool #:dict-get #:dom-throw
                #:ensure-iface #:iface #:iface-get #:illegal-invocation #:int #:jbool #:js-list
                #:nullish #:str #:target #:this-data #:unwrap-node #:wclass #:with-window #:wrap)
  (:import-from :clairn/script/events #:*forwarding-element* #:define-event-handlers #:event-target
                #:fire-event #:node-host)
  (:import-from :clairn/script/node #:copy-clone-state #:details-attribute-changed
                #:details-connected #:document-base #:document-window #:dom-insert
                #:element-created #:focus-element-1 #:hide-popover #:in-main-document-p #:invalidate
                #:main-document-p #:node-owner #:popover-disconnected #:popover-state #:resolve-url
                #:shadow-including-root #:static-node-list #:style-element-changed
                #:sync-checked-state #:u32 #:window-js-for)
  (:import-from :clairn/script/collections #:cached-collection #:collection #:collection-get-hook
                #:collection-keys-hook #:collection-root #:collection-vector #:element-token-list)
  (:import-from :clairn/script/element #:element-client-rect #:element-scroll #:flush-layout
                #:make-dom-rect #:queue-task #:round-px)
  (:import-from :clairn/dom #:append-child #:child-elements #:connected-p #:contains-p
                #:do-children #:do-descendants #:document #:document-fragment-host
                #:document-fragment-p #:element #:element-id #:element-local-name
                #:element-namespace #:element-p #:element-state #:element-style
                #:element-template-content #:find-element #:find-elements #:get-attribute
                #:get-element-by-id #:has-attribute #:inert-p #:insert-before #:intern-name
                #:make-element #:make-text #:next-element-sibling #:next-in-tree
                #:next-skipping-children #:node #:node-document #:node-first-child
                #:node-next-sibling #:node-p #:node-parent #:node-plist #:node-root
                #:remove-all-children #:remove-attribute #:remove-node #:set-attribute
                #:set-text-content #:text #:text-content #:text-data #:text-p #:top-layer)
  (:import-from :clairn/js #:call-function #:host-object-data #:js-array-to-list #:js-object-p
                #:js-string #:lisp-string #:make-host-object #:property #:type-of-value
                #:value-to-boolean #:value-to-string)
  (:import-from :clairn/css)
  (:import-from :clairn/url)
  (:export #:*global-event-handlers* #:*replaced-elements* #:*url-parts* #:close-dialog
           #:control-checked-p #:control-disabled-p #:control-form #:control-value
           #:define-reflections #:dialog-cancel #:form-control-display-text #:form-controls
           #:input-type #:label-control #:light-dismiss-pending-p #:option-select
           #:option-selected-p #:option-text #:option-value #:popover-close-request
           #:popover-light-dismiss #:popover-pointer-target #:popover-target-activation
           #:protocol-setter-scheme #:queue-content-visibility-events #:radio-group #:rendered-text
           #:select-options #:select-selected-option #:selection-range #:set-control-checked
           #:set-control-value #:set-option-selected #:url-component #:url-with-component)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; style.lisp, origin.lisp, window.lisp, observers.lisp, range.lisp, opaque-range.lisp, interaction.lisp (which import them from here).
  (:export #:button-type #:construct-custom-element #:control-selection-changed
           #:create-value-range #:dom-range-js #:element-draggable-p #:element-style-declaration
           #:file-input-value #:focus-if-focusable #:focusable-p #:frame-window
           #:html-named-p #:image-complete-p #:image-decode #:input-file-list
           #:opaque-ranges-replaced #:opaque-ranges-value-set #:owner-sheet-object #:request-submit
           #:reset-form #:same-origin-windows-p #:sanitized-range-value #:set-input-files
           #:submit-form #:supported-sandbox-tokens #:synthetic-click))
(in-package :clairn/script/html)

;;; ---- URL components (hyperlinks, location, URL)

(defun url-component (url part)
  "The component PART of URL (a clairn/url:url or NIL) as the URL API gives it."
  (if (null url)
      ""
      (ecase part
        (:href (clairn/url:url-string url))
        (:protocol (concat (clairn/url:url-scheme url) ":"))
        (:username (clairn/url:url-username url))
        (:password (clairn/url:url-password url))
        (:hostname (or (clairn/url:url-host url) ""))
        (:port (if (clairn/url:url-port url) (format nil "~D" (clairn/url:url-port url)) ""))
        (:host (if (clairn/url:url-host url)
                   (format nil "~A~@[:~D~]" (clairn/url:url-host url) (clairn/url:url-port url))
                   ""))
        (:pathname (clairn/url:url-path-string url))
        (:search (let ((q (clairn/url:url-query url)))
                   (if (and q (plusp (length q))) (concat "?" q) "")))
        (:hash (let ((f (clairn/url:url-fragment url)))
                 (if (and f (plusp (length f))) (concat "#" f) "")))
        (:origin (clairn/url:url-origin url)))))

(defun protocol-setter-scheme (url value)
  "The scheme that the protocol setter makes of VALUE for URL (the URL
Standard: VALUE followed by \":\", parsed from the scheme start state with
URL as the state override): :FAILURE when VALUE does not begin with a scheme,
NIL when the scheme of URL does not change, else the new scheme (lower case)."
  (let* ((value (remove-if (lambda (c) (member c '(#\Tab #\Newline #\Return))) value))
         (end (or (position-if-not (lambda (c)
                                     (or (ascii-alphanumeric-p c) (find c "+-.")))
                                   value)
                  (length value))))
    (cond ((or (zerop end) (not (ascii-alpha-p (char value 0)))
               (and (< end (length value)) (char/= (char value end) #\:)))
           :failure)
          (t
           (let ((scheme (ascii-downcase (subseq value 0 end)))
                 (old (clairn/url:url-scheme url)))
             (cond ((not (eq (clairn/url::special-scheme-p scheme)
                             (clairn/url::special-scheme-p old)))
                    nil)
                   ((and (string= scheme "file")
                         (or (plusp (length (clairn/url:url-username url)))
                             (plusp (length (clairn/url:url-password url)))
                             (clairn/url:url-port url)))
                    nil)
                   ((and (string= old "file") (equal (clairn/url:url-host url) ""))
                    nil)
                   (t scheme)))))))

(defun url-with-component (url part value)
  "The URL string of URL with its component PART replaced by VALUE; NIL when invalid."
  (let ((copy (clairn/url:copy-url url)))
    (flet ((strip (prefix s)
             (if (and (plusp (length s)) (char= (char s 0) prefix)) (subseq s 1) s)))
      (ecase part
        (:hash (setf (clairn/url:url-fragment copy)
                     (let ((v (strip #\# value)))
                       ;; an empty fragment stays a fragment ("#"), as location.hash = "" wants
                       (clairn/url:percent-encode v :fragment))))
        (:search (setf (clairn/url:url-query copy)
                       (let ((v (strip #\? value)))
                         (if (zerop (length v)) nil (clairn/url:percent-encode v :query)))))
        (:pathname
         (let ((new (clairn/url:parse-url
                     (concat (clairn/url:url-scheme url) "://x"
                             (if (and (plusp (length value)) (char= (char value 0) #\/)) "" "/")
                             ;; (URL: with a state override, "?" and "#" are
                             ;; part of the path)
                             (with-output-to-string (out)
                               (loop for c across value
                                     do (case c
                                          (#\? (write-string "%3F" out))
                                          (#\# (write-string "%23" out))
                                          (t (write-char c out)))))))))
           (when new (setf (clairn/url:url-path copy) (clairn/url:url-path new)))))
        (:protocol
         (let ((scheme (protocol-setter-scheme url value)))
           (if (eq scheme :failure)
               (return-from url-with-component nil)
               (when scheme
                 (setf (clairn/url:url-scheme copy) scheme)
                 (when (eql (clairn/url:url-port copy) (clairn/url:default-port scheme))
                   (setf (clairn/url:url-port copy) nil))))))
        (:hostname
         (let ((new (clairn/url:parse-url (concat (clairn/url:url-scheme url) "://" value "/"))))
           (when new (setf (clairn/url:url-host copy) (clairn/url:url-host new)))))
        (:host
         (let ((new (clairn/url:parse-url (concat (clairn/url:url-scheme url) "://" value "/"))))
           (when new
             (setf (clairn/url:url-host copy) (clairn/url:url-host new))
             ;; (URL) without a port in VALUE ("a.test", "a.test:"), the
             ;; port stays as it was
             (let* ((end (or (position-if (lambda (c) (find c "/?#\\")) value)
                             (length value)))
                    (colon (position #\: value :start (or (position #\] value :end end) 0)
                                               :end end)))
               (when (and colon (< (1+ colon) end))
                 (setf (clairn/url:url-port copy) (clairn/url:url-port new)))))))
        (:port
         (let ((n (parse-integer value :junk-allowed t)))
           (setf (clairn/url:url-port copy)
                 (if (or (null n) (eql n (clairn/url:default-port (clairn/url:url-scheme url))))
                     nil
                     n))))
        (:username (setf (clairn/url:url-username copy) (clairn/url:percent-encode value :userinfo)))
        (:password (setf (clairn/url:url-password copy) (clairn/url:percent-encode value :userinfo)))))
    (clairn/url:url-string copy)))

(defparameter *url-parts*
  '(("protocol" . :protocol) ("username" . :username) ("password" . :password)
    ("host" . :host) ("hostname" . :hostname) ("port" . :port) ("pathname" . :pathname)
    ("search" . :search) ("hash" . :hash)))

;;; ---- reflected attributes

(defun reflect-attributes (iface specs)
  "SPECS: (property [attribute [type [default]]]).  TYPE: :string :bool :int
:uint :url :enum (DEFAULT: (keywords... ) with the first as the default)."
  (dolist (spec specs)
    (destructuring-bind (property &optional attribute (type :string) default)
        (ensure-list spec)
      (let ((attribute (intern-name (or attribute (ascii-downcase property))))
            (default default))
        (flet ((element (this)
                 (let ((d (this-data this)))
                   (if (element-p d) d (illegal-invocation)))))
          (multiple-value-bind (getter setter)
              (ecase type
                (:string
                 (values (lambda (this) (js-string (or (get-attribute (element this) attribute)
                                                       (or default ""))))
                         (lambda (this v) (set-attribute (element this) attribute (str v))
                           :undefined)))
                (:bool
                 (values (lambda (this) (jbool (get-attribute (element this) attribute)))
                         (lambda (this v)
                           (if (value-to-boolean v)
                               (set-attribute (element this) attribute "")
                               (remove-attribute (element this) attribute))
                           :undefined)))
                ((:int :uint)
                 (values (lambda (this)
                           (let* ((s (get-attribute (element this) attribute))
                                  (n (and s (parse-integer s :junk-allowed t))))
                             (if (and n (or (eq type :int) (>= n 0))) n (or default 0))))
                         (lambda (this v)
                           (set-attribute (element this) attribute (format nil "~D" (int v)))
                           :undefined)))
                (:url
                 (values (lambda (this)
                           (let* ((e (element this))
                                  (s (get-attribute e attribute)))
                             (js-string (if s
                                            (or (resolve-url s (node-owner e)) s)
                                            ""))))
                         (lambda (this v) (set-attribute (element this) attribute (str v))
                           :undefined)))
                (:enum
                 (values (lambda (this)
                           (let ((s (get-attribute (element this) attribute)))
                             (js-string (or (and s (find (ascii-downcase s) default
                                                         :test #'string=))
                                            (first default)))))
                         (lambda (this v) (set-attribute (element this) attribute (str v))
                           :undefined))))
            (add-member iface :getter property getter)
            (add-member iface :setter property setter)))))))

(defmacro define-reflections (iface &rest specs)
  `(reflect-attributes ,iface ',specs))

(defmacro define-element-interfaces (&rest names)
  `(progn ,@(loop for name in names
                  collect `(definterface ,name (:parent "HTMLElement" :type element)))))

;;; ---- which interface an element has

(defparameter *element-interfaces*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (iface . tags) in
          '(("HTMLAnchorElement" "a") ("HTMLAreaElement" "area") ("HTMLAudioElement" "audio")
            ("HTMLBaseElement" "base") ("HTMLBodyElement" "body") ("HTMLBRElement" "br")
            ("HTMLButtonElement" "button") ("HTMLCanvasElement" "canvas")
            ("HTMLDataElement" "data") ("HTMLDataListElement" "datalist")
            ("HTMLDetailsElement" "details") ("HTMLDialogElement" "dialog")
            ("HTMLDivElement" "div") ("HTMLDListElement" "dl") ("HTMLEmbedElement" "embed")
            ("HTMLFieldSetElement" "fieldset") ("HTMLFormElement" "form")
            ("HTMLHeadElement" "head") ("HTMLHeadingElement" "h1" "h2" "h3" "h4" "h5" "h6")
            ("HTMLHRElement" "hr") ("HTMLHtmlElement" "html") ("HTMLIFrameElement" "iframe")
            ("HTMLImageElement" "img") ("HTMLInputElement" "input") ("HTMLLabelElement" "label")
            ("HTMLLegendElement" "legend") ("HTMLLIElement" "li") ("HTMLLinkElement" "link")
            ("HTMLMapElement" "map") ("HTMLMetaElement" "meta") ("HTMLMeterElement" "meter")
            ("HTMLModElement" "ins" "del") ("HTMLObjectElement" "object")
            ("HTMLOListElement" "ol") ("HTMLOptGroupElement" "optgroup")
            ("HTMLOptionElement" "option") ("HTMLOutputElement" "output")
            ("HTMLParagraphElement" "p") ("HTMLPictureElement" "picture")
            ("HTMLPreElement" "pre" "listing" "xmp") ("HTMLProgressElement" "progress")
            ("HTMLQuoteElement" "blockquote" "q") ("HTMLScriptElement" "script")
            ("HTMLSelectElement" "select") ("HTMLSlotElement" "slot")
            ("HTMLSourceElement" "source") ("HTMLSpanElement" "span")
            ("HTMLStyleElement" "style") ("HTMLTableCaptionElement" "caption")
            ("HTMLTableCellElement" "td" "th") ("HTMLTableColElement" "col" "colgroup")
            ("HTMLTableElement" "table") ("HTMLTableRowElement" "tr")
            ("HTMLTableSectionElement" "tbody" "thead" "tfoot")
            ("HTMLTemplateElement" "template") ("HTMLTextAreaElement" "textarea")
            ("HTMLTimeElement" "time") ("HTMLTitleElement" "title")
            ("HTMLTrackElement" "track") ("HTMLUListElement" "ul")
            ("HTMLVideoElement" "video")
            ("HTMLElement" "abbr" "address" "article" "aside" "b" "bdi" "bdo" "cite" "code"
             "dd" "dfn" "dt" "em" "figcaption" "figure" "footer" "header" "hgroup" "i" "kbd"
             "main" "mark" "nav" "noscript" "rp" "rt" "ruby" "s" "samp" "section" "small"
             "strong" "sub" "summary" "sup" "u" "var" "wbr" "search" "center" "tt"
             "big" "strike" "nobr" "acronym" "noframes" "noembed" "plaintext")
            ("HTMLFontElement" "font") ("HTMLMenuElement" "menu")
            ("HTMLDirectoryElement" "dir") ("HTMLFrameSetElement" "frameset")
            ("HTMLFrameElement" "frame") ("HTMLMarqueeElement" "marquee")
            ("HTMLParamElement" "param"))
          do (dolist (tag tags) (setf (gethash tag table) iface)))
    table))

(defparameter *svg-interfaces*
  '(("SVGGeometryElement" "SVGGraphicsElement")
    ("SVGTextContentElement" "SVGGraphicsElement")
    ("SVGTextPositioningElement" "SVGTextContentElement")
    ("SVGGradientElement" "SVGElement")
    ("SVGAnimationElement" "SVGElement")
    ("SVGComponentTransferFunctionElement" "SVGElement")
    ("SVGAElement" "SVGGraphicsElement" "a")
    ("SVGDefsElement" "SVGGraphicsElement" "defs")
    ("SVGForeignObjectElement" "SVGGraphicsElement" "foreignObject")
    ("SVGGElement" "SVGGraphicsElement" "g")
    ("SVGImageElement" "SVGGraphicsElement" "image")
    ("SVGSwitchElement" "SVGGraphicsElement" "switch")
    ("SVGSymbolElement" "SVGGraphicsElement" "symbol")
    ("SVGUseElement" "SVGGraphicsElement" "use")
    ("SVGCircleElement" "SVGGeometryElement" "circle")
    ("SVGEllipseElement" "SVGGeometryElement" "ellipse")
    ("SVGLineElement" "SVGGeometryElement" "line")
    ("SVGPathElement" "SVGGeometryElement" "path")
    ("SVGPolygonElement" "SVGGeometryElement" "polygon")
    ("SVGPolylineElement" "SVGGeometryElement" "polyline")
    ("SVGRectElement" "SVGGeometryElement" "rect")
    ("SVGTextPathElement" "SVGTextContentElement" "textPath")
    ("SVGTextElement" "SVGTextPositioningElement" "text")
    ("SVGTSpanElement" "SVGTextPositioningElement" "tspan")
    ("SVGLinearGradientElement" "SVGGradientElement" "linearGradient")
    ("SVGRadialGradientElement" "SVGGradientElement" "radialGradient")
    ("SVGAnimateElement" "SVGAnimationElement" "animate")
    ("SVGAnimateMotionElement" "SVGAnimationElement" "animateMotion")
    ("SVGAnimateTransformElement" "SVGAnimationElement" "animateTransform")
    ("SVGSetElement" "SVGAnimationElement" "set")
    ("SVGFEFuncAElement" "SVGComponentTransferFunctionElement" "feFuncA")
    ("SVGFEFuncBElement" "SVGComponentTransferFunctionElement" "feFuncB")
    ("SVGFEFuncGElement" "SVGComponentTransferFunctionElement" "feFuncG")
    ("SVGFEFuncRElement" "SVGComponentTransferFunctionElement" "feFuncR")
    ("SVGClipPathElement" "SVGElement" "clipPath")
    ("SVGDescElement" "SVGElement" "desc")
    ("SVGFilterElement" "SVGElement" "filter")
    ("SVGMarkerElement" "SVGElement" "marker")
    ("SVGMaskElement" "SVGElement" "mask")
    ("SVGMetadataElement" "SVGElement" "metadata")
    ("SVGMPathElement" "SVGElement" "mpath")
    ("SVGPatternElement" "SVGElement" "pattern")
    ("SVGScriptElement" "SVGElement" "script")
    ("SVGStopElement" "SVGElement" "stop")
    ("SVGStyleElement" "SVGElement" "style")
    ("SVGTitleElement" "SVGElement" "title")
    ("SVGViewElement" "SVGElement" "view")
    ("SVGFEBlendElement" "SVGElement" "feBlend")
    ("SVGFEColorMatrixElement" "SVGElement" "feColorMatrix")
    ("SVGFEComponentTransferElement" "SVGElement" "feComponentTransfer")
    ("SVGFECompositeElement" "SVGElement" "feComposite")
    ("SVGFEConvolveMatrixElement" "SVGElement" "feConvolveMatrix")
    ("SVGFEDiffuseLightingElement" "SVGElement" "feDiffuseLighting")
    ("SVGFEDisplacementMapElement" "SVGElement" "feDisplacementMap")
    ("SVGFEDistantLightElement" "SVGElement" "feDistantLight")
    ("SVGFEDropShadowElement" "SVGElement" "feDropShadow")
    ("SVGFEFloodElement" "SVGElement" "feFlood")
    ("SVGFEGaussianBlurElement" "SVGElement" "feGaussianBlur")
    ("SVGFEImageElement" "SVGElement" "feImage")
    ("SVGFEMergeElement" "SVGElement" "feMerge")
    ("SVGFEMergeNodeElement" "SVGElement" "feMergeNode")
    ("SVGFEMorphologyElement" "SVGElement" "feMorphology")
    ("SVGFEOffsetElement" "SVGElement" "feOffset")
    ("SVGFEPointLightElement" "SVGElement" "fePointLight")
    ("SVGFESpecularLightingElement" "SVGElement" "feSpecularLighting")
    ("SVGFESpotLightElement" "SVGElement" "feSpotLight")
    ("SVGFETileElement" "SVGElement" "feTile")
    ("SVGFETurbulenceElement" "SVGElement" "feTurbulence"))
  "The interfaces of the SVG elements other than svg: (name parent [tag]),
a parent before its children.")

(defparameter *svg-element-interfaces*
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "svg" table) "SVGSVGElement")
    (loop for (name nil tag) in *svg-interfaces*
          do (when tag (setf (gethash tag table) name)))
    table)
  "The local name of an SVG element -> its interface.")

(defun element-interface-name (element)
  (case (element-namespace element)
    (:html (let ((name (element-local-name element)))
             (or (gethash name *element-interfaces*)
                 (if (find #\- name) "HTMLElement" "HTMLUnknownElement"))))
    (:svg (let ((name (element-local-name element)))
            (or (gethash name *svg-element-interfaces*) "SVGElement")))
    (:mathml "MathMLElement")
    (t "Element")))

(setf *element-interface-function* #'element-interface-name)

;;; ---- the state of form controls

(defun input-type (element)
  (let ((type (get-attribute element "type")))
    (if type
        (let ((type (ascii-downcase type)))
          (if (member type '("hidden" "text" "search" "tel" "url" "email" "password" "date"
                             "month" "week" "time" "datetime-local" "number" "range" "color"
                             "checkbox" "radio" "file" "submit" "image" "reset" "button")
                      :test #'string=)
              type
              "text"))
        "text")))

(defun control-kind (element)
  "input, textarea, select, button, option ...: the local name of an HTML form control."
  (and (element-p element) (eq (element-namespace element) :html)
       (element-local-name element)))

(defun newlines-to-lf (string)
  "STRING with each CR LF pair and each lone CR made an LF."
  (if (not (find #\Return string))
      string
      (with-output-to-string (out)
        (let ((n (length string)))
          (dotimes (i n)
            (let ((c (char string i)))
              (cond ((char/= c #\Return) (write-char c out))
                    ((and (< (1+ i) n) (char= (char string (1+ i)) #\Newline)))
                    (t (write-char #\Newline out)))))))))

(defun textarea-default-value (element)
  ;; the line breaks of a textarea's value are LF
  (newlines-to-lf (text-content element)))

(defun option-text (option)
  (collapse-ascii-whitespace (text-content option)))

(defun option-value (option)
  (or (get-attribute option "value") (option-text option)))

(defun select-options (select)
  (let ((list '()))
    (do-descendants (d select)
      (when (and (element-p d) (string= (element-local-name d) "option"))
        (push d list)))
    (nreverse list)))

(defun option-selected-p (option)
  (let ((state (getf (node-plist option) :selected :default)))
    (if (eq state :default)
        (has-attribute option "selected")
        (eq state :yes))))

(defun option-select (option)
  (do ((p (node-parent option) (node-parent p)))
      ((null p) nil)
    (when (and (element-p p) (string= (element-local-name p) "select")) (return p))))

(defun select-selected-option (select)
  "The option that SELECT shows: the first selected one; for a drop-down
without any, the first option."
  (let ((options (select-options select)))
    (or (find-if #'option-selected-p options)
        (and (not (has-attribute select "multiple"))
             (find-if-not (lambda (o) (has-attribute o "disabled")) options)))))

(defun set-option-selected (option selected)
  (let ((select (option-select option)))
    (when (and selected select (not (has-attribute select "multiple")))
      (dolist (o (select-options select))
        (unless (eq o option) (setf (getf (node-plist o) :selected) :no))))
    (setf (getf (node-plist option) :selected) (if selected :yes :no))
    (when (and select (in-main-document-p select))
      (invalidate :control select))))

(defun control-value (element)
  "The value of the form control ELEMENT, as scripts see it."
  (let ((kind (control-kind element)))
    (cond ((equal kind "input")
           (let ((dirty (getf (node-plist element) :value)))
             (cond ((and dirty (string= (input-type element) "range"))
                    (sanitized-range-value element dirty))
                   (dirty dirty)
                   ((member (input-type element) '("checkbox" "radio") :test #'string=)
                    (or (get-attribute element "value") "on"))
                   ((string= (input-type element) "range")
                    (sanitized-range-value element (get-attribute element "value")))
                   (t (or (get-attribute element "value") "")))))
          ((equal kind "textarea")
           (or (getf (node-plist element) :value) (textarea-default-value element)))
          ((equal kind "select")
           (let ((option (select-selected-option element)))
             (if option (option-value option) "")))
          ((equal kind "option") (option-value element))
          (t (or (get-attribute element "value") "")))))

(defun set-control-value (element value)
  (let ((kind (control-kind element)))
    (cond ((equal kind "select")
           (let ((found nil))
             (dolist (o (select-options element))
               (if (and (not found) (string= (option-value o) value))
                   (setf found t (getf (node-plist o) :selected) :yes)
                   (setf (getf (node-plist o) :selected) :no)))
             (when (in-main-document-p element) (invalidate :control element))))
          ((or (equal kind "input") (equal kind "textarea"))
           (let ((value (if (and (equal kind "input")
                                 (not (member (input-type element) '("hidden" "submit" "button"
                                                                     "reset" "checkbox" "radio"
                                                                     "image")
                                              :test #'string=)))
                            (remove #\Newline (remove #\Return value))
                            (if (equal kind "textarea") (newlines-to-lf value) value))))
             (cond ((and (equal kind "input")
                         (member (input-type element)
                                 '("hidden" "submit" "button" "reset" "checkbox" "radio" "image")
                                 :test #'string=))
                    (set-attribute element "value" value))
                   (t
                    (unless (equal value (getf (node-plist element) :value))
                      (unless (equal value (control-value element))
                        (opaque-ranges-value-set element))
                      ;; the caret goes to the end
                      (remf (node-plist element) :selection-start)
                      (remf (node-plist element) :selection-end)
                      (setf (getf (node-plist element) :value) value
                            (getf (node-plist element) :dirty-value) t)
                      (control-selection-changed element)
                      (when (in-main-document-p element) (invalidate :control element)))))))
          (t (set-attribute element "value" value)))))

(defun control-checked-p (element)
  (let ((state (getf (node-plist element) :checked :default)))
    (if (eq state :default)
        (has-attribute element "checked")
        (eq state :yes))))

(defun radio-group (element)
  "The other radio buttons of the group of ELEMENT."
  (let ((name (get-attribute element "name"))
        (form (control-form element)))
    (and name (plusp (length name))
         (remove-if-not
          (lambda (e)
            (and (not (eq e element))
                 (string= (element-local-name e) "input")
                 (string= (input-type e) "radio")
                 (equal (get-attribute e "name") name)
                 (eq (control-form e) form)))
          (find-elements (or form (node-root element)) (constantly t))))))

(defun set-control-checked (element checked)
  (unless (eq (and checked t) (and (control-checked-p element) t))
    (setf (getf (node-plist element) :checked) (if checked :yes :no))
    (setf (element-state element)
          (if checked
              (logior (element-state element) clairn/css:+state-checked+)
              (logandc2 (element-state element) clairn/css:+state-checked+)))
    (when (in-main-document-p element) (invalidate :state element)))
  (when (and checked (string= (input-type element) "radio"))
    (dolist (other (radio-group element))
      (when (control-checked-p other) (set-control-checked other nil)))))

(defun sync-checked-state (element)
  "Make the :checked state of the input ELEMENT (what selectors see) follow
its checkedness."
  (let ((checked (control-checked-p element))
        (bit (logtest (element-state element) clairn/css:+state-checked+)))
    (unless (eq (and checked t) bit)
      (setf (element-state element)
            (if checked
                (logior (element-state element) clairn/css:+state-checked+)
                (logandc2 (element-state element) clairn/css:+state-checked+))))))

(defun control-form (element)
  "The form owner of ELEMENT."
  (let ((id (get-attribute element "form")))
    (if id
        (let ((form (get-element-by-id (node-root element) id)))
          (and form (string= (element-local-name form) "form") form))
        (do ((p (node-parent element) (node-parent p)))
            ((null p) nil)
          (when (and (element-p p) (string= (element-local-name p) "form")) (return p))))))

(defparameter *listed-controls*
  '("button" "fieldset" "input" "object" "output" "select" "textarea"))

(defun form-controls (form)
  "The listed elements whose form owner is FORM, in tree order."
  (let ((id (element-id form)) (list '()))
    (flet ((listed-p (e)
             (and (member (element-local-name e) *listed-controls* :test #'string=)
                  (not (and (string= (element-local-name e) "input")
                            (string= (input-type e) "image"))))))
      (do-descendants (d (if (and id (plusp (length id))) (node-root form) form))
        (when (and (element-p d) (listed-p d) (eq (control-form d) form))
          (push d list))))
    (nreverse list)))

(defun control-disabled-p (element)
  (or (has-attribute element "disabled")
      (do ((p (node-parent element) (node-parent p)))
          ((null p) nil)
        (when (and (element-p p) (string= (element-local-name p) "fieldset")
                   (has-attribute p "disabled"))
          (return t)))))

(defun copy-clone-state (node copy deep)
  "cloneNode copies the value and checkedness of controls, and what makes a script run."
  (flet ((copy-one (from to)
           (when (element-p from)
             (let ((plist (node-plist from)))
               (when plist
                 (loop for key in '(:value :dirty-value :checked :selected :script-started
                                    :script-created :is)
                       do (let ((v (getf plist key :none)))
                            (unless (eq v :none) (setf (getf (node-plist to) key) v))))
                 (when (eq (getf plist :checked) :yes)
                   (setf (element-state to)
                         (logior (element-state to) clairn/css:+state-checked+)))))
             (element-created to))))
    (copy-one node copy)
    (when (and deep (node-first-child node))
      (let ((a (node-first-child node)) (b (node-first-child copy)))
        (loop while (and a b)
              do (copy-one a b)
                 (setf a (next-in-tree a node)
                       b (next-in-tree b copy)))))))

(defun form-control-display-text (element)
  "The text a text control shows when scripts or the user changed its
value; NIL when layout should use the attributes."
  (let ((kind (control-kind element)))
    (cond ((and (equal kind "input") (getf (node-plist element) :dirty-value))
           (getf (node-plist element) :value))
          ((and (equal kind "textarea") (getf (node-plist element) :dirty-value))
           (getf (node-plist element) :value))
          (t nil))))

;;; ---- innerText

(defparameter *replaced-elements*
  '("img" "input" "textarea" "select" "button" "video" "audio" "canvas" "iframe" "embed"
    "object" "svg" "meter" "progress")
  "Elements a selection takes as one thing (Chrome stops a selection after them).")

(defun rendered-text (element &optional span trim end-space start-space)
  "An approximation of innerText from the computed styles.  SPAN: a
function of a text node that gives the part of its data to take (start
and end in characters) or NIL, and of an element, whether it is taken
whole, whether its start is taken and whether its end is taken; then the line breaks are those of the
text of a selection in Chrome (its TextIterator): a block gives one line
break before and after it and a p two after it, and a line break is not
doubled after one that is there.  TRIM: the end of the selection is after
the last content of the page, which Chrome moves back to the last place
the caret can be (what comes after it is left out).  END-SPACE: a
collapsible space at the end is kept (content follows it in its line or
the line wraps there); a selection that starts after content keeps the
space at its start too.  START-SPACE: content comes before the start of
the selection in its line (a collapsible space at the start is kept)."
  (flush-layout)
  (if (null (element-style element))
      (text-content element)
      (let ((out (make-array 64 :element-type 'character :adjustable t :fill-pointer 0))
            (pending 0) (any nil) (last-space t) (mark 0) (after-atom nil)
            (selection (and span t)))
        (labels ((put (c) (setf after-atom nil) (vector-push-extend c out))
                 (last-newline-p ()
                   (and (not after-atom) (plusp (fill-pointer out))
                        (char= (char out (1- (fill-pointer out))) #\Newline)))
                 (flush ()
                   (when (plusp pending)
                     (dotimes (i pending) (put #\Newline))
                     (setf pending 0 last-space t)))
                 (newlines (n)
                   (when any (setf pending (max pending n))))
                 (block-start (p)
                   (setf start-space nil)
                   (when (eq last-space :pending) (setf last-space t))
                   (if selection
                       (when (and any (not (last-newline-p))) (put #\Newline))
                       (newlines (if p 2 1)))
                   (setf last-space t))
                 (block-end (p)
                   (setf start-space nil)
                   (when (eq last-space :pending) (setf last-space t))
                   (if selection
                       (when any
                         (unless (last-newline-p) (put #\Newline))
                         (when p (put #\Newline)))
                       (newlines (if p 2 1)))
                   (setf last-space t))
                 (emit (string collapse)
                   (loop for c across string
                         do (cond ((and collapse (ascii-whitespace-p c))
                                   (unless last-space
                                     (setf last-space :pending)))
                                  (t
                                   (flush)
                                   (when (eq last-space :pending) (put #\Space))
                                   (when (char= c #\Newline)
                                     ;; (a preserved line break: the caret
                                     ;; can be before it)
                                     (setf mark (fill-pointer out)))
                                   (put c)
                                   (unless (char= c #\Newline)
                                     (setf mark (fill-pointer out)))
                                   (setf any t last-space nil)))))
                 (walk (node)
                   (do-children (child node)
                     (cond
                       ((text-p child)
                        (let* ((style (and (element-p node) (element-style node)))
                               (ws (if style (svref style clairn/css:+white-space+) :normal)))
                          (unless (and style
                                       (not (eq (svref style clairn/css:+visibility+) :visible)))
                            (multiple-value-bind (start end)
                                (if span (funcall span child) (values 0 (length (text-data child))))
                              (when start
                                (let ((data (text-data child))
                                      (collapse (not (member ws '(:pre :pre-wrap :pre-line
                                                                  :break-spaces)))))
                                  ;; (a space after content before the
                                  ;; selection is rendered)
                                  (when (and selection collapse (not any) (eq last-space t)
                                             (or start-space
                                                 (and (< 0 start (1+ (length data)))
                                                      (not (ascii-whitespace-p
                                                            (char data (1- start)))))))
                                    (setf last-space nil))
                                  (setf start-space nil)
                                  (emit (subseq data start end) collapse)))))))
                       ((element-p child)
                        (let* ((style (element-style child))
                               (display (and style (svref style clairn/css:+display+)))
                               (name (element-local-name child)))
                          (cond
                            ((or (null style) (eq display :none)))
                            ((member name '("script" "style" "noscript" "template" "head")
                                     :test #'string=))
                            ((string= name "br")
                             (when (or (not span) (funcall span child))
                               (setf mark (fill-pointer out))
                               (flush)
                               (put #\Newline)
                               (setf last-space t any t)))
                            ((and selection
                                  (member name *replaced-elements* :test #'string=))
                             (when (funcall span child)
                               (flush)
                               (when (eq last-space :pending) (put #\Space))
                               (setf mark (fill-pointer out) any t last-space nil
                                     ;; (Chrome: a line break comes after it)
                                     after-atom t)))
                            ((member display '(:inline :inline-block :inline-flex :inline-grid
                                               :contents :ruby :ruby-text :inline-table))
                             (walk child))
                            ((and (not selection)
                                  (member display '(:table-row-group :table-header-group
                                                    :table-footer-group :table-column-group
                                                    :table-column)))
                             ;; (not block-level: no line breaks of their own)
                             (walk child))
                            ((and (not selection) (eq display :table-row))
                             (walk child)
                             (when (later-table-row-p child)
                               ;; (a line feed of its own after a row that
                               ;; is not the last: not merged with those
                               ;; of the blocks around it)
                               (flush)
                               (put #\Newline)
                               (setf any t last-space t)))
                            ((member display '(:table-cell))
                             (walk child)
                             (when (next-element-sibling child)
                               ;; (the line breaks of a block at the end of
                               ;; the cell come before the tab)
                               (flush)
                               (put #\Tab) (setf last-space t)))
                            (t
                             (multiple-value-bind (all start-in end-in has-start)
                                 (if span (funcall span child) (values t t t))
                               (declare (ignore all))
                               (when start-in (block-start (string= name "p")))
                               (walk child)
                               (when end-in
                                 (if (and selection has-start (not any))
                                     ;; (a selection that starts at the end
                                     ;; of the block: Chrome gives the one
                                     ;; line break of leaving it)
                                     (progn (put #\Newline) (setf any t last-space t))
                                     (block-end (string= name "p")))))))))))))
          (walk element)
          (when (and end-space (eq last-space :pending))
            (put #\Space)
            (setf mark (fill-pointer out))))
        (when trim (setf (fill-pointer out) (min mark (fill-pointer out))))
        (coerce out 'simple-string))))

(defun later-table-row-p (row)
  "True when a table row comes after ROW in its table."
  (let ((table (do ((p (node-parent row) (node-parent p)))
                   ((not (element-p p)) nil)
                 (let ((style (element-style p)))
                   (when (and style (member (svref style clairn/css:+display+)
                                            '(:table :inline-table)))
                     (return p))))))
    (when table
      (do ((n (next-skipping-children row table) (next-skipping-children n table)))
          ((null n) nil)
        (when (and (element-p n) (element-style n))
          (case (svref (element-style n) clairn/css:+display+)
            (:table-row (return t))
            ((:table-row-group :table-header-group :table-footer-group)
             (let ((c (node-first-child n)))
               (loop while c
                     do (when (and (element-p c) (element-style c)
                                   (eq (svref (element-style c) clairn/css:+display+)
                                       :table-row))
                          (return-from later-table-row-p t))
                        (setf c (node-next-sibling c)))))))))))

(defun set-inner-text (element text)
  (remove-all-children element)
  (let ((document (node-document element)) (start 0))
    (loop
      (let ((pos (position #\Newline text :start start)))
        (when (> (or pos (length text)) start)
          (append-child element (make-text document (subseq text start pos))))
        (unless pos (return))
        (append-child element (make-element document "br"))
        (setf start (1+ pos))))))

;;; ---- HTMLElement

(defparameter *global-event-handlers*
  '("abort" "auxclick" "beforeinput" "beforetoggle" "blur" "cancel" "canplay"
    "canplaythrough" "change" "click" "close" "contextmenu" "copy" "cuechange" "cut" "dblclick" "drag"
    "dragend" "dragenter" "dragleave" "dragover" "dragstart" "drop" "durationchange"
    "ended" "error" "focus" "focusin" "focusout" "formdata" "input" "invalid" "keydown"
    "keypress" "keyup" "load" "loadeddata" "loadedmetadata" "loadstart" "mousedown"
    "mouseenter" "mouseleave" "mousemove" "mouseout" "mouseover" "mouseup" "paste" "pause"
    "play" "playing" "pointercancel" "pointerdown" "pointerenter" "pointerleave"
    "pointermove" "pointerout" "pointerover" "pointerup" "progress" "ratechange" "reset"
    "resize" "scroll" "scrollend" "search" "securitypolicyviolation" "seeked" "seeking" "select"
    "selectionchange" "selectstart" "slotchange" "stalled" "submit" "suspend" "timeupdate"
    "toggle" "transitioncancel"
    "transitionend" "transitionrun" "transitionstart" "animationend" "animationiteration"
    "animationstart" "volumechange" "waiting" "wheel" "readystatechange"
    "fullscreenchange" "fullscreenerror" "gotpointercapture" "lostpointercapture"))

(defun layout-rect (host element)
  "x y w h of the border box of ELEMENT without the transforms (page coordinates)."
  (let ((rect (funcall (host-element-metric host) element :layout-rect)))
    (if (consp rect)
        (values-list rect)
        (funcall (host-element-rect host) element))))

(defun offset-values (element)
  "offsetLeft, offsetTop, offsetWidth, offsetHeight and the offsetParent."
  (let ((host (node-host element)))
    (funcall (host-flush-layout host))
    ;; (where the layout puts the boxes: without their transforms)
    (multiple-value-bind (x y w h) (layout-rect host element)
      (let ((parent (funcall (host-element-metric host) element :offset-parent)))
        (if (element-p parent)
            (multiple-value-bind (px py) (layout-rect host parent)
              ;; (as if the scroll containers up to the parent were not
              ;; scrolled; those inside the parent do not move an absolute
              ;; or fixed element, whose containing block the parent is)
              (let* ((style (element-style element))
                     (escapes (and style (member (svref style clairn/css:+position+)
                                                 '(:absolute :fixed)))))
                (do ((p (node-parent element) (node-parent p)))
                    ((not (element-p p)))
                  (when (or (eq p parent) (not escapes))
                    (incf x (car (element-scroll p)))
                    (incf y (cdr (element-scroll p))))
                  (when (eq p parent) (return))))
              (values (- x px (funcall (host-element-metric host) parent :client-left))
                      (- y py (funcall (host-element-metric host) parent :client-top))
                      w h parent))
            ;; (a fixed element: relative to the viewport)
            (if (funcall (host-element-metric host) element :fixed)
                (multiple-value-bind (sx sy) (funcall (host-scroll-position host))
                  (values (- x sx) (- y sy) w h nil))
                (values x y w h nil)))))))

(definterface "HTMLElement"
    (:parent "Element" :type element
     :constructor (lambda (new-target args)
                    (declare (ignore args))
                    (construct-custom-element new-target)))
  (:get "innerText" :str (e) (rendered-text e))
  (:set "innerText" (e (v :lstr)) (set-inner-text e v))
  (:get "outerText" :str (e) (rendered-text e))
  (:get "style" :any (e) (element-style-declaration e))
  (:set "style" (e (v :str)) (set-attribute e "style" v))
  (:get "dataset" :any (e)
    (or (getf (node-plist e) :dataset)
        (setf (getf (node-plist e) :dataset) (make-host-object (wclass "DOMStringMap") e))))
  (:get "offsetParent" :node (e) (nth-value 4 (offset-values e)))
  (:get "offsetLeft" :num (e) (round-px (nth-value 0 (offset-values e))))
  (:get "offsetTop" :num (e) (round-px (nth-value 1 (offset-values e))))
  (:get "offsetWidth" :num (e) (round-px (nth-value 2 (offset-values e))))
  (:get "offsetHeight" :num (e) (round-px (nth-value 3 (offset-values e))))
  (:get "isContentEditable" :bool (e)
    (let ((v (get-attribute e "contenteditable")))
      (and v (not (ascii-equal v "false")))))
  ;; (an enumerated attribute: "true", "false", else links and images are)
  (:get "draggable" :bool (e) (element-draggable-p e))
  (:set "draggable" (e (v :bool)) (set-attribute e "draggable" (if v "true" "false")))
  (:get "contentEditable" :str (e) (or (get-attribute e "contenteditable") "inherit"))
  (:set "contentEditable" (e (v :str)) (set-attribute e "contenteditable" v))
  (:get "tabIndex" :num (e)
    (let* ((s (get-attribute e "tabindex"))
           (n (and s (parse-integer s :junk-allowed t))))
      (or n (if (member (element-local-name e) '("a" "button" "input" "select" "textarea"
                                                 "summary" "iframe")
                        :test #'string=)
                0 -1))))
  (:set "tabIndex" (e (v :int)) (set-attribute e "tabindex" (format nil "~D" v)))
  (:get "nonce" :str (e) (or (get-attribute e "nonce") ""))
  (:set "nonce" (e (v :str)) (set-attribute e "nonce" v))
  ;; hidden: true, false or "until-found"
  (:get "hidden" :any (e)
    (let ((v (get-attribute e "hidden")))
      (cond ((null v) nil)
            ((ascii-equal v "until-found") (clairn/js:js-string "until-found"))
            (t t))))
  (:set "hidden" (e (v :any))
    (cond ((and (eq (clairn/js:type-of-value v) :string)
                (ascii-equal (clairn/js:lisp-string v) "until-found"))
           (set-attribute e "hidden" "until-found"))
          ((clairn/js:value-to-boolean v) (set-attribute e "hidden" ""))
          (t (remove-attribute e "hidden"))))
  (:method "click" :void (e) (unless (control-disabled-p e) (synthetic-click e)))
  (:method "focus" :void (e &optional options)
    (focus-if-focusable e (not (dict-bool options "preventScroll"))))
  (:method "blur" :void (e) (when (eq e (window-focus *window*)) (focus-element-1 nil)))
  (:method "attachInternals" :any (e) (call-helper "makeInternals" (wrap e)))
  (:get "popover" :any (e)
    (let ((state (popover-state e)))
      (if state (js-string (ascii-downcase (symbol-name state))) :null)))
  (:set "popover" (e v)
    (if (eq v :null) (remove-attribute e "popover") (set-attribute e "popover" (str v))))
  (:method "showPopover" :void (e &optional options)
    (let ((source (unwrap-node (dict-get options "source"))))
      (show-popover e (and (element-p source) source))))
  (:method "hidePopover" :void (e) (hide-popover e :focus-previous t :fire-events t :throw t))
  (:method "togglePopover" :bool (e &optional options)
    (let ((force (cond ((eq options :undefined) :undefined)
                       ((js-object-p options) (dict-get options "force"))
                       (t options))))
      (unless (popover-state e)
        (dom-throw "NotSupportedError" "The element is not a popover"))
      (cond ((and (popover-showing-p e)
                  (or (eq force :undefined) (not (value-to-boolean force))))
             (hide-popover e :focus-previous t :fire-events t :throw t))
            ((and (not (popover-showing-p e))
                  (or (eq force :undefined) (value-to-boolean force)))
             (show-popover e nil)))
      (popover-showing-p e))))

(define-reflections "HTMLElement"
  ("title") ("lang") ("dir") ("accessKey")
  ("translate" "translate" :bool) ("spellcheck" "spellcheck" :bool) ("inert" "inert" :bool)
  ("autofocus" "autofocus" :bool) ("enterKeyHint") ("inputMode")
  ("autocapitalize"))
(define-event-handlers "HTMLElement" *global-event-handlers*)
(define-event-handlers "Document" *global-event-handlers*)
(define-event-handlers "Document" '("DOMContentLoaded" "visibilitychange"))

(definterface "HTMLUnknownElement" (:parent "HTMLElement" :type element))

;; An attribute as SVG gives it: an object that reads and writes it (there
;; are no animations of attributes: animVal is baseVal).
(defstruct (animated-string (:constructor make-animated-string (element name)))
  element name)

(defun animated-string-attribute (string)
  "The name of the attribute that STRING stands for: as SVG 2, xlink:href
when the element has that one and no href."
  (let ((element (animated-string-element string)) (name (animated-string-name string)))
    (if (and (string= name "href") (not (has-attribute element "href"))
             (has-attribute element "xlink:href"))
        "xlink:href"
        name)))

(defun animated-string-value (string)
  (or (get-attribute (animated-string-element string) (animated-string-attribute string)) ""))

(definterface "SVGAnimatedString" (:type animated-string)
  (:get "baseVal" :str (s) (animated-string-value s))
  (:set "baseVal" (s (v :str))
    (set-attribute (animated-string-element s) (animated-string-attribute s) v))
  (:get "animVal" :str (s) (animated-string-value s)))

(defun element-animated-string (element name)
  "The SVGAnimatedString of the attribute NAME of ELEMENT, always the same."
  (or (cdr (assoc name (getf (node-plist element) :animated-strings) :test #'string=))
      (let ((object (make-host-object (wclass "SVGAnimatedString")
                                      (make-animated-string element name))))
        (push (cons name object) (getf (node-plist element) :animated-strings))
        object)))

(definterface "SVGElement" (:parent "Element" :type element)
  (:get "className" :any (e) (element-animated-string e "class"))
  (:get "style" :any (e) (element-style-declaration e))
  (:set "style" (e (v :str)) (set-attribute e "style" v))
  (:get "dataset" :any (e)
    (or (getf (node-plist e) :dataset)
        (setf (getf (node-plist e) :dataset) (make-host-object (wclass "DOMStringMap") e))))
  (:get "ownerSVGElement" :node (e)
    (do ((p (node-parent e) (node-parent p)))
        ((not (element-p p)) nil)
      (when (string= (element-local-name p) "svg") (return p))))
  (:get "viewportElement" :any (e) :null)
  (:get "tabIndex" :num (e) -1)
  (:get "nonce" :str (e) (or (get-attribute e "nonce") ""))
  (:method "focus" :void (e) (focus-element-1 e))
  (:method "blur" :void (e) nil))
(define-event-handlers "SVGElement" *global-event-handlers*)
(definterface "SVGGraphicsElement" (:parent "SVGElement" :type element)
  (:method "getBBox" :any (e)
    (let ((host (node-host e)))
      (funcall (host-flush-layout host))
      (destructuring-bind (x y w h) (or (funcall (host-svg-bbox host) e) '(0 0 0 0))
        (make-dom-rect x y w h))))
  (:method "getCTM" :any (e) :null)
  (:method "getScreenCTM" :any (e) :null))
(definterface "SVGSVGElement" (:parent "SVGGraphicsElement" :type element)
  (:method "createSVGRect" :any (e) (make-dom-rect 0 0 0 0))
  (:method "getElementById" :node (e (id :str)) (get-element-by-id e id)))
(loop for (name parent) in *svg-interfaces*
      do (ensure-iface name :parent parent :type 'element))
(macrolet ((define-hrefs (&rest names)
             `(progn ,@(loop for name in names
                             collect `(definterface ,name (:type element)
                                        (:get "href" :any (e)
                                          (element-animated-string e "href")))))))
  (define-hrefs "SVGAElement" "SVGImageElement" "SVGUseElement" "SVGTextPathElement"
    "SVGPatternElement" "SVGGradientElement" "SVGScriptElement" "SVGFilterElement"
    "SVGFEImageElement" "SVGMPathElement" "SVGAnimationElement"))
(definterface "SVGAElement" (:type element)
  (:get "target" :any (e) (element-animated-string e "target")))
(definterface "MathMLElement" (:parent "Element" :type element)
  (:get "style" :any (e) (element-style-declaration e)))

(define-element-interfaces
  "HTMLBodyElement" "HTMLBRElement" "HTMLDataListElement" "HTMLDivElement"
  "HTMLDListElement" "HTMLHeadElement" "HTMLHeadingElement" "HTMLHRElement" "HTMLHtmlElement"
  "HTMLLegendElement" "HTMLLIElement" "HTMLMapElement" "HTMLOListElement"
  "HTMLParagraphElement" "HTMLPictureElement" "HTMLPreElement" "HTMLSpanElement"
  "HTMLTableCaptionElement" "HTMLUListElement" "HTMLMeterElement" "HTMLProgressElement"
  "HTMLTableColElement" "HTMLEmbedElement" "HTMLObjectElement" "HTMLTrackElement"
  "HTMLFieldSetElement" "HTMLOptGroupElement" "HTMLFontElement" "HTMLMenuElement"
  "HTMLDirectoryElement" "HTMLFrameSetElement" "HTMLMarqueeElement"
  "HTMLParamElement")

;; the handlers of body (and frameset) that belong to the window
(dolist (iface '("HTMLBodyElement" "HTMLFrameSetElement"))
  (define-event-handlers
      iface
      '("afterprint" "beforeprint" "beforeunload" "hashchange" "languagechange" "message"
        "messageerror" "offline" "online" "pagehide" "pageshow" "popstate" "rejectionhandled"
        "storage" "unhandledrejection" "unload" "blur" "error" "focus" "load" "resize" "scroll")
    (lambda (this)
      (let ((d (this-data this)))
        (cond ((not (element-p d)) (illegal-invocation))
              ((main-document-p (node-document d))
               (setf *forwarding-element* d)
               *window*)
              (t d))))))
(define-reflections "HTMLBodyElement" ("bgColor") ("text") ("link") ("vLink") ("aLink") ("background"))
(define-reflections "HTMLDivElement" ("align"))
(define-reflections "HTMLParagraphElement" ("align"))
(define-reflections "HTMLHeadingElement" ("align"))
(define-reflections "HTMLLIElement" ("value" "value" :int) ("type"))
(define-reflections "HTMLOListElement" ("start" "start" :int 1) ("reversed" "reversed" :bool) ("type"))
(define-reflections "HTMLFieldSetElement" ("disabled" "disabled" :bool) ("name"))
(define-reflections "HTMLOptGroupElement" ("disabled" "disabled" :bool) ("label"))
(define-reflections "HTMLEmbedElement" ("src" "src" :url) ("type") ("width") ("height"))
(define-reflections "HTMLObjectElement" ("data" "data" :url) ("type") ("name") ("width") ("height"))
(define-reflections "HTMLMeterElement" ("value") ("min") ("max") ("low") ("high") ("optimum"))
(define-reflections "HTMLProgressElement" ("value") ("max"))

(definterface "HTMLQuoteElement" (:parent "HTMLElement" :type element))
(define-reflections "HTMLQuoteElement" ("cite" "cite" :url))
(definterface "HTMLModElement" (:parent "HTMLElement" :type element))
(define-reflections "HTMLModElement" ("cite" "cite" :url) ("dateTime"))
(definterface "HTMLTimeElement" (:parent "HTMLElement" :type element))
(define-reflections "HTMLTimeElement" ("dateTime"))
(definterface "HTMLDataElement" (:parent "HTMLElement" :type element))
(define-reflections "HTMLDataElement" ("value"))
(definterface "HTMLTitleElement" (:parent "HTMLElement" :type element)
  (:get "text" :str (e) (text-content e))
  (:set "text" (e (v :str)) (set-text-content e v)))
(definterface "HTMLMetaElement" (:parent "HTMLElement" :type element))
(define-reflections "HTMLMetaElement" ("name") ("content") ("httpEquiv" "http-equiv") ("scheme")
  ("media"))
(definterface "HTMLBaseElement" (:parent "HTMLElement" :type element))
(define-reflections "HTMLBaseElement" ("href" "href" :url) ("target"))
(definterface "HTMLSourceElement" (:parent "HTMLElement" :type element))
(define-reflections "HTMLSourceElement" ("src" "src" :url) ("type") ("srcset") ("sizes") ("media")
  ("width" "width" :uint) ("height" "height" :uint))

;;; ---- hyperlinks

(defun hyperlink-url (element)
  (let ((href (get-attribute element "href")))
    (and href
         (handler-case
          (clairn/url:parse-url (strip-ascii-whitespace href)
                                (document-base (node-owner element))) (error () nil)))))

(defun define-hyperlink-members (iface)
  (loop for (name . part) in *url-parts*
        do (let ((part part))
             (add-member iface :getter name
                         (lambda (this)
                           (let ((e (this-data this)))
                             (unless (element-p e) (illegal-invocation))
                             (js-string (url-component (hyperlink-url e) part)))))
             (add-member iface :setter name
                         (lambda (this v)
                           (let* ((e (this-data this))
                                  (url (and (element-p e) (hyperlink-url e))))
                             (when url
                               (let ((new (handler-case (url-with-component url part (str v)) (error () nil))))
                                 (when new (set-attribute e "href" new))))
                             :undefined)))))
  (add-member iface :getter "origin"
              (lambda (this)
                (let ((url (hyperlink-url (this-data this))))
                  (js-string (if url (url-component url :origin) "")))))
  (add-member iface :method "toString"
              (lambda (this args)
                (declare (ignore args))
                (let* ((e (this-data this))
                       (href (get-attribute e "href")))
                  (js-string (if href (or (resolve-url href (node-owner e)) href) ""))))
              0))

(definterface "HTMLAnchorElement" (:parent "HTMLElement" :type element)
  (:get "text" :str (e) (text-content e))
  (:set "text" (e (v :str)) (set-text-content e v))
  (:get "relList" :any (e) (element-token-list e "rel" '("noreferrer" "noopener" "opener")))
  (:set "relList" (e (v :str)) (set-attribute e "rel" v)))
(define-reflections "HTMLAnchorElement"
  ("href" "href" :url) ("target") ("download") ("ping") ("rel") ("hreflang") ("type")
  ("referrerPolicy") ("name") ("charset") ("coords") ("rev") ("shape"))
(define-hyperlink-members "HTMLAnchorElement")

(definterface "HTMLAreaElement" (:parent "HTMLElement" :type element)
  (:get "relList" :any (e) (element-token-list e "rel" '("noreferrer" "noopener" "opener")))
  (:set "relList" (e (v :str)) (set-attribute e "rel" v)))
(define-reflections "HTMLAreaElement"
  ("href" "href" :url) ("target") ("download") ("rel") ("alt") ("coords") ("shape")
  ("referrerPolicy"))
(define-hyperlink-members "HTMLAreaElement")

;;; ---- images, media, embedded content

(defun dimension-attribute (element name index)
  "The attribute NAME as a number, else the size from layout."
  (let* ((s (get-attribute element name))
         (n (and s (parse-integer s :junk-allowed t))))
    (or n
        (round-px (nth-value index (progn (flush-layout element)
                                          (funcall (host-element-rect (node-host element))
                                                   element)))))))

(definterface "HTMLImageElement" (:parent "HTMLElement" :type element)
  (:get "width" :num (e) (dimension-attribute e "width" 2))
  (:set "width" (e (v :int)) (set-attribute e "width" (format nil "~D" v)))
  (:get "height" :num (e) (dimension-attribute e "height" 3))
  (:set "height" (e (v :int)) (set-attribute e "height" (format nil "~D" v)))
  (:get "naturalWidth" :num (e) (or (getf (node-plist e) :natural-width) 0))
  (:get "naturalHeight" :num (e) (or (getf (node-plist e) :natural-height) 0))
  (:get "complete" :bool (e) (image-complete-p e))
  (:get "currentSrc" :str (e)
    (or (getf (node-plist e) :current-src)
        (let ((src (get-attribute e "src")))
          (if src (or (resolve-url src (node-owner e)) src) ""))))
  (:get "x" :num (e) (round-px (nth-value 0 (element-client-rect e))))
  (:get "y" :num (e) (round-px (nth-value 1 (element-client-rect e))))
  (:method "decode" :any (e) (image-decode e)))
(define-reflections "HTMLImageElement"
  ("src" "src" :url) ("alt") ("srcset") ("sizes") ("crossOrigin" "crossorigin") ("useMap" "usemap")
  ("isMap" "ismap" :bool) ("loading" "loading" :enum ("eager" "lazy"))
  ("decoding" "decoding" :enum ("auto" "sync" "async")) ("referrerPolicy") ("name") ("align")
  ("border") ("fetchPriority" "fetchpriority" :enum ("auto" "high" "low")) ("longDesc" "longdesc" :url))

(definterface "HTMLMediaElement" (:parent "HTMLElement" :type element)
  (:const "HAVE_NOTHING" 0) (:const "HAVE_METADATA" 1) (:const "HAVE_CURRENT_DATA" 2)
  (:const "HAVE_FUTURE_DATA" 3) (:const "HAVE_ENOUGH_DATA" 4)
  (:const "NETWORK_EMPTY" 0) (:const "NETWORK_IDLE" 1) (:const "NETWORK_LOADING" 2)
  (:const "NETWORK_NO_SOURCE" 3)
  ;; (the state, the playing and the events, and the text tracks: the
  ;; prelude, src/script/media.lisp)
  (:get "audioTracks" :any (e) (call-helper "emptyList"))
  (:get "videoTracks" :any (e) (call-helper "emptyList"))
  (:get "srcObject" :any (e) :null)
  (:set "srcObject" (e v) nil))
(define-reflections "HTMLMediaElement"
  ("src" "src" :url) ("crossOrigin" "crossorigin") ("autoplay" "autoplay" :bool)
  ("loop" "loop" :bool) ("controls" "controls" :bool)
  ("defaultMuted" "muted" :bool) ("playsInline" "playsinline" :bool))
(definterface "HTMLVideoElement" (:parent "HTMLMediaElement" :type element))
(define-reflections "HTMLVideoElement" ("poster" "poster" :url) ("width" "width" :uint)
  ("height" "height" :uint))
(definterface "HTMLAudioElement" (:parent "HTMLMediaElement" :type element))


(defun element-frame-window (element)
  "The window of the iframe ELEMENT when it is in the document of a window
of the frame tree (that of a frame, when the parent asks: the frame's
window makes it); else NIL."
  (cond ((getf (node-plist element) :frame-pending) nil)
        ((in-main-document-p element) (frame-window element))
        (t (let ((window (document-window (shadow-including-root element))))
             (and window (with-window (window) (frame-window element)))))))

(definterface "HTMLIFrameElement" (:parent "HTMLElement" :type element)
  ;; (shadow-including: an iframe in a shadow tree has its document too)
  (:get "contentWindow" :any (e)
    (let ((w (element-frame-window e)))
      (if w (window-js-for w *window*) :null)))
  (:get "contentDocument" :node (e)
    (let ((w (element-frame-window e)))
      (and w (same-origin-windows-p w *window*) (window-document w))))
  ;; ([PutForwards=value]: as classList, setting the list sets the attribute)
  (:get "sandbox" :any (e) (element-token-list e "sandbox" (supported-sandbox-tokens)))
  (:set "sandbox" (e (v :str)) (set-attribute e "sandbox" v)))
(definterface "HTMLFrameElement" (:parent "HTMLElement" :type element)
  (:get "contentWindow" :any (e)
    (let ((w (element-frame-window e)))
      (if w (window-js-for w *window*) :null)))
  (:get "contentDocument" :node (e)
    (let ((w (element-frame-window e)))
      (and w (same-origin-windows-p w *window*) (window-document w)))))
(definterface "HTMLObjectElement" (:parent "HTMLElement" :type element)
  ;; (only once it shows a document: OBJECT-DATA-CHANGED)
  (:get "contentWindow" :any (e)
    (let ((w (getf (node-plist e) :content-window)))
      (if (and w (not (window-closed w))) (window-js-for w *window*) :null)))
  (:get "contentDocument" :node (e)
    (let ((w (getf (node-plist e) :content-window)))
      (and w (not (window-closed w)) (same-origin-windows-p w *window*) (window-document w)))))
(define-reflections "HTMLFrameElement"
  ("src" "src" :url) ("name") ("scrolling") ("frameBorder" "frameborder")
  ("longDesc" "longdesc" :url) ("noResize" "noresize" :bool)
  ("marginHeight" "marginheight") ("marginWidth" "marginwidth"))
(define-reflections "HTMLIFrameElement"
  ("src" "src" :url) ("srcdoc") ("name") ("width") ("height") ("allow") ("loading")
  ("allowFullscreen" "allowfullscreen" :bool) ("referrerPolicy") ("frameBorder" "frameborder")
  ("scrolling") ("align") ("csp"))

;;; ---- scripts, links, styles, templates

(definterface "HTMLScriptElement" (:parent "HTMLElement" :type element)
  (:get "text" :str (e) (text-content e))
  (:set "text" (e (v :str)) (set-text-content e v))
  (:get "async" :bool (e)
    (or (has-attribute e "async")
        (and (getf (node-plist e) :script-created)
             (not (getf (node-plist e) :not-async)))))
  (:set "async" (e (v :bool))
    (if v
        (set-attribute e "async" "")
        (progn (remove-attribute e "async")
               (setf (getf (node-plist e) :not-async) t))))
  (:static "supports" :bool ((type :str))
    (member type '("classic" "module") :test #'string=)))
(define-reflections "HTMLScriptElement"
  ("src" "src" :url) ("type") ("defer" "defer" :bool) ("charset") ("crossOrigin" "crossorigin")
  ("noModule" "nomodule" :bool) ("integrity") ("referrerPolicy") ("event") ("htmlFor" "for")
  ("fetchPriority" "fetchpriority" :enum ("auto" "high" "low")))

(definterface "HTMLLinkElement" (:parent "HTMLElement" :type element)
  (:get "relList" :any (e)
    (element-token-list e "rel" '("stylesheet" "preload" "prefetch" "modulepreload" "icon"
                                  "alternate" "dns-prefetch" "preconnect" "manifest")))
  (:get "sheet" :any (e) (owner-sheet-object e))
  (:get "sizes" :any (e) (element-token-list e "sizes"))
  (:set "relList" (e (v :str)) (set-attribute e "rel" v))
  (:set "sizes" (e (v :str)) (set-attribute e "sizes" v)))
(define-reflections "HTMLLinkElement"
  ("href" "href" :url) ("rel") ("media") ("type") ("as") ("disabled" "disabled" :bool)
  ("crossOrigin" "crossorigin") ("integrity") ("hreflang") ("referrerPolicy") ("charset")
  ("rev") ("target") ("imageSrcset" "imagesrcset") ("imageSizes" "imagesizes")
  ("fetchPriority" "fetchpriority" :enum ("auto" "high" "low")))

(definterface "HTMLStyleElement" (:parent "HTMLElement" :type element)
  (:get "sheet" :any (e) (owner-sheet-object e))
  (:get "disabled" :bool (e) (getf (node-plist e) :sheet-disabled))
  (:set "disabled" (e (v :bool))
    (setf (getf (node-plist e) :sheet-disabled) v)
    (style-element-changed e)))
(define-reflections "HTMLStyleElement" ("media") ("type"))

(definterface "HTMLTemplateElement" (:parent "HTMLElement" :type element)
  (:get "content" :node (e) (element-template-content e)))
(define-reflections "HTMLTemplateElement" ("shadowRootMode" "shadowrootmode"))

(definterface "HTMLSlotElement" (:parent "HTMLElement" :type element)
  (:method "assignedNodes" :any (e) (js-list '()))
  (:method "assignedElements" :any (e) (js-list '()))
  (:method "assign" :void (e) nil))
(define-reflections "HTMLSlotElement" ("name"))

(definterface "HTMLDetailsElement" (:parent "HTMLElement" :type element))
(define-reflections "HTMLDetailsElement" ("open" "open" :bool) ("name"))

(defun dialog-focusing-steps (dialog)
  "Focus what DIALOG says (HTML Standard, \"dialog focusing steps\"): its
first focusable descendant with autofocus, else its first focusable
descendant, else the dialog itself."
  (unless (inert-p dialog)
    (flush-layout)
    (let* ((styled (element-style dialog))
           (control
             (if (has-attribute dialog "autofocus")
                 dialog
                 (flet ((candidate (autofocus)
                          (find-element dialog
                                        (lambda (e)
                                          (and (or (not autofocus) (has-attribute e "autofocus"))
                                               (focusable-p e)
                                               ;; rendered (when there are styles)
                                               (or (not styled) (element-style e))
                                               (not (inert-p e)))))))
                   (or (candidate t) (candidate nil) dialog)))))
      (focus-element-1 control))))

;;; ---- toggle events (dialog and popover)

(defun fire-beforetoggle (element old new &key cancelable)
  "Fire beforetoggle at ELEMENT; true unless canceled."
  (fire-event element "beforetoggle" :iface "ToggleEvent" :cancelable cancelable
              :fields (list "oldState" (js-string old) "newState" (js-string new))))

(defun toggle-event-pending-p (element)
  (getf (node-plist element) :toggle-task))

(defun queue-toggle-event (element old new)
  "Queue a task that fires toggle at ELEMENT (HTML: \"queue a ... toggle
event task\"): a task still pending is canceled and its old state kept,
so that one event reports the change."
  (let ((pending (getf (node-plist element) :toggle-task)))
    (when pending
      (setf old (car pending))
      (setf (cdr pending) :canceled)))
  (let ((tracker (cons old nil)))
    (setf (getf (node-plist element) :toggle-task) tracker)
    (queue-task (lambda ()
                  (unless (eq (cdr tracker) :canceled)
                    (setf (getf (node-plist element) :toggle-task) nil)
                    (fire-event element "toggle" :iface "ToggleEvent"
                                :fields (list "oldState" (js-string old)
                                              "newState" (js-string new))))))))

;;; ---- contentvisibilityautostatechange (CSS Containment 2)

(defun queue-content-visibility-events (window events)
  "Queue a task that fires contentvisibilityautostatechange at the
elements of EVENTS, each (element . skipped), in order."
  (queue-task (lambda ()
                (loop for (element . skipped) in events
                      do (fire-event element "contentvisibilityautostatechange"
                                     :iface "ContentVisibilityAutoStateChangeEvent"
                                     :fields (list "skipped" (jbool skipped)))))
              window))

;;; ---- details (HTML Standard, "the details element")

(defun details-element-p (node)
  (and (element-p node) (eq (element-namespace node) :html)
       (string= (element-local-name node) "details")))

(defun details-group-open (element)
  "The other details elements in the tree of ELEMENT with the same
(non-empty) name that are open: those of its exclusive accordion."
  (let ((name (get-attribute element "name")) (open '()))
    (when (and name (plusp (length name)))
      (do-descendants (d (node-root element))
        (when (and (details-element-p d) (not (eq d element))
                   (equal (get-attribute d "name") name)
                   (has-attribute d "open"))
          (push d open))))
    (nreverse open)))

(defun details-attribute-changed (element name old new)
  "The attribute NAME of the details ELEMENT changed from OLD to NEW
(strings, NIL when absent)."
  (cond
    ((string= name "name")
     ;; "ensure details exclusivity by closing the given element if needed"
     (when (and (has-attribute element "open") (details-group-open element))
       (remove-attribute element "open")))
    ((string= name "open")
     (setf (getf (node-plist element) :details-seen) t)
     (cond ((and new (not old))
            (queue-toggle-event element "closed" "open")
            ;; "ensure details exclusivity by closing other elements"
            (dolist (other (details-group-open element))
              (remove-attribute other "open")))
           ((and old (not new))
            (queue-toggle-event element "open" "closed"))))))

(defun details-connected (element)
  "The details ELEMENT was inserted into the document."
  (unless (getf (node-plist element) :details-seen)
    ;; made with the open attribute (by the parser): its toggle event
    (setf (getf (node-plist element) :details-seen) t)
    (when (has-attribute element "open")
      (queue-toggle-event element "closed" "open")))
  (when (and (has-attribute element "open") (details-group-open element))
    (remove-attribute element "open")))

(defun open-dialog (dialog modal)
  "show() and showModal()."
  (when (has-attribute dialog "open")
    (when (eq (and (getf (node-plist dialog) :modal) t) modal)
      (return-from open-dialog nil))
    (dom-throw "InvalidStateError" "The dialog is already open"))
  (when modal
    (unless (connected-p dialog)
      (dom-throw "InvalidStateError" "The dialog is not in a document"))
    (when (popover-showing-p dialog)
      (dom-throw "InvalidStateError" "The dialog is a showing popover")))
  (unless (fire-beforetoggle dialog "closed" "open" :cancelable t)
    (return-from open-dialog nil))
  (when (has-attribute dialog "open")
    (return-from open-dialog nil))
  (when modal
    (setf (getf (node-plist dialog) :modal) t)
    (let ((document (node-document dialog)))
      (setf (getf (node-plist document) :top-layer)
            (append (remove dialog (top-layer document)) (list dialog)))))
  (set-attribute dialog "open" "")
  (invalidate :state dialog)
  (queue-toggle-event dialog "closed" "open")
  (setf (getf (node-plist dialog) :previously-focused) (window-focus *window*))
  (dialog-hide-popovers dialog)
  (dialog-focusing-steps dialog))

(defun close-dialog (dialog result)
  "Close DIALOG with the return value RESULT (NIL: keep it), as
close(), a form with method=dialog and the Escape key."
  (when (has-attribute dialog "open")
    (fire-beforetoggle dialog "open" "closed")
    (unless (has-attribute dialog "open")
      (return-from close-dialog nil)))
  (when (has-attribute dialog "open")
    (let* ((plist (node-plist dialog))
           (was-modal (getf plist :modal))
           (previous (getf plist :previously-focused))
           (document (node-document dialog)))
      (remove-attribute dialog "open")
      (when was-modal
        (setf (getf (node-plist dialog) :modal) nil)
        (setf (getf (node-plist document) :top-layer)
              (remove dialog (getf (node-plist document) :top-layer)))
        (invalidate :state dialog))
      (when result (setf (getf (node-plist dialog) :return-value) result))
      (setf (getf (node-plist dialog) :previously-focused) nil)
      ;; the focus goes back to where it was (when it was in the dialog
      ;; or the dialog was modal)
      (when (and previous (connected-p previous)
                 (or was-modal
                     (let ((focus (window-focus *window*)))
                       (and focus (contains-p dialog focus)))))
        (focus-element-1 previous))
      ;; (as Chrome: a toggle event still pending comes after close)
      (cond ((toggle-event-pending-p dialog)
             (queue-task (lambda () (fire-event dialog "close")))
             (queue-toggle-event dialog "open" "closed"))
            (t
             (queue-toggle-event dialog "open" "closed")
             (queue-task (lambda () (fire-event dialog "close"))))))))

(defun dialog-cancel (dialog)
  "The user asked to close DIALOG (Escape): cancel, then close unless canceled."
  (when (fire-event dialog "cancel" :cancelable t)
    (close-dialog dialog nil)))

(definterface "HTMLDialogElement" (:parent "HTMLElement" :type element)
  (:get "returnValue" :str (e) (or (getf (node-plist e) :return-value) ""))
  (:set "returnValue" (e (v :str)) (setf (getf (node-plist e) :return-value) v))
  (:method "show" :void (e) (open-dialog e nil))
  (:method "showModal" :void (e) (open-dialog e t))
  (:method "close" :void (e &optional value)
    (close-dialog e (if (eq value :undefined) nil (str value))))
  (:method "requestClose" :void (e &optional value)
    (when (has-attribute e "open")
      (when (fire-event e "cancel" :cancelable t)
        (close-dialog e (if (eq value :undefined) nil (str value)))))))
(define-reflections "HTMLDialogElement" ("open" "open" :bool))

;;; ---- popovers (HTML Standard, "the popover attribute")

(defun popover-state (element)
  ":auto, :manual or :hint (the popover attribute of ELEMENT), or NIL."
  (let ((v (and (eq (element-namespace element) :html) (get-attribute element "popover"))))
    (cond ((null v) nil)
          ((or (string= v "") (ascii-equal v "auto")) :auto)
          ((ascii-equal v "hint") :hint)
          (t :manual))))

(defun popover-showing-p (element)
  (and (getf (node-plist element) :popover-open) t))

(defun popover-stack (document kind)
  "The showing popovers of DOCUMENT of KIND (:auto or :hint), lowest first."
  (getf (node-plist document) (if (eq kind :hint) :hint-popovers :auto-popovers)))

(defun (setf popover-stack) (list document kind)
  (setf (getf (node-plist document) (if (eq kind :hint) :hint-popovers :auto-popovers))
        list))

(defun popover-kind (element)
  "The state of the popover attribute when ELEMENT was shown."
  (getf (node-plist element) :popover-kind))

(defun popover-list (element)
  "The popover stack (:auto or :hint) that the showing ELEMENT is in, or NIL.
An auto popover nested in a hint popover is in the hint stack (as Chrome)."
  (getf (node-plist element) :popover-list))

(defun popover-light-dismissable-p (element)
  (and (popover-showing-p element)
       (member (popover-kind element) '(:auto :hint))
       t))

(defun popover-flat-parent (node)
  (if (and (document-fragment-p node) (document-fragment-host node))
      (document-fragment-host node)
      (node-parent node)))

(defun nearest-open-popover (node)
  "The nearest inclusive ancestor of NODE that is a showing auto or hint
popover, or NIL."
  (do ((n node (popover-flat-parent n)))
      ((null n) nil)
    (when (and (element-p n) (popover-light-dismissable-p n))
      (return n))))

(defun highest-in-stacks (document candidates)
  "Of CANDIDATES, the one highest in the popover stacks of DOCUMENT, or NIL."
  (let ((stack (append (popover-stack document :auto) (popover-stack document :hint)))
        (best nil) (best-index -1))
    (dolist (c candidates best)
      (let ((i (and c (position c stack))))
        (when (and i (> i best-index))
          (setf best c best-index i))))))

(defun topmost-popover-ancestor (document element invoker kind)
  "The highest popover of the stack KIND (:auto or :hint) of DOCUMENT that
ELEMENT (from its parent) or INVOKER is nested in, or NIL (HTML: \"topmost
popover ancestor\").  Open popovers of the other stack are passed through."
  (let ((stack (popover-stack document kind))
        (best nil) (best-index -1))
    (dolist (candidate (list (and element (popover-flat-parent element)) invoker) best)
      (let ((n (and candidate (nearest-open-popover candidate))))
        (loop while (and n (not (member n stack)))
              do (setf n (let ((parent (popover-flat-parent n)))
                           (and parent (nearest-open-popover parent)))))
        (let ((i (and n (position n stack))))
          (when (and i (> i best-index))
            (setf best n best-index i)))))))

(defun popover-invoker-of (node)
  "The nearest inclusive ancestor of NODE that is a button with a popovertarget."
  (do ((n node (node-parent n)))
      ((not (element-p n)) nil)
    (when (popover-target-element n) (return n))))

(defun hide-popover-stack-until (document kind endpoint focus-previous fire-events)
  "Hide the popovers of the stack KIND of DOCUMENT above ENDPOINT (all of
them when ENDPOINT is NIL), topmost first."
  (loop
    (let ((top (car (last (popover-stack document kind)))))
      (when (or (null top) (eq top endpoint))
        (return))
      (hide-popover top :focus-previous focus-previous :fire-events fire-events)
      (when (eq top (car (last (popover-stack document kind))))
        ;; (a listener showed it again)
        (return)))))

(defun hint-stack-nested-in-p (document element)
  "True when the hint stack of DOCUMENT was opened in the auto popover
ELEMENT or one above it (so it closes with ELEMENT)."
  (let ((root (getf (node-plist (or (first (popover-stack document :hint))
                                    (return-from hint-stack-nested-in-p nil)))
                    :popover-auto-ancestor)))
    (and root (member root (member element (popover-stack document :auto))) t)))

(defun hide-popovers-above (document endpoint &key (focus-previous t) (fire-events t))
  "Hide the popovers of DOCUMENT above ENDPOINT (all of them when ENDPOINT
is NIL), topmost first (HTML: \"hide all popovers until\").  Above a
popover of the hint stack are the ones after it; above one of the auto
stack are the hint popovers and the auto popovers after it."
  (cond ((and endpoint (eq (popover-list endpoint) :hint))
         (hide-popover-stack-until document :hint endpoint focus-previous fire-events))
        (t
         (hide-popover-stack-until document :hint nil focus-previous fire-events)
         (hide-popover-stack-until document :auto endpoint focus-previous fire-events))))

(defun check-popover-validity (element expect-showing throw)
  "True when ELEMENT can be shown (EXPECT-SHOWING false) or hidden."
  (flet ((fail (name message)
           (if throw
               (dom-throw name message)
               (return-from check-popover-validity nil))))
    (unless (or (popover-state element)
                ;; (a showing popover whose attribute was removed)
                (and expect-showing (popover-showing-p element)))
      (fail "NotSupportedError" "The element is not a popover"))
    (unless (eq (popover-showing-p element) expect-showing)
      (return-from check-popover-validity nil))
    (unless (or expect-showing (connected-p element))
      (fail "InvalidStateError" "The popover is not in a document"))
    (when (and (not expect-showing)
               (html-named-p element "dialog") (getf (node-plist element) :modal))
      (fail "InvalidStateError" "The dialog is modal"))
    t))

(defun show-popover (element invoker)
  "showPopover() and the buttons with popovertarget."
  (unless (check-popover-validity element nil t)
    (return-from show-popover nil))
  (let ((document (node-document element)))
    (unless (and (fire-beforetoggle element "closed" "open" :cancelable t)
                 (check-popover-validity element nil nil))
      (return-from show-popover nil))
    (let ((kind (popover-state element))
          (list nil)
          (auto-ancestor nil))
      (when (member kind '(:auto :hint))
        ;; (as Chrome: a popover nested in a hint popover goes in the hint
        ;; stack; a hint popover nested in an auto popover closes with it)
        (let ((hint-ancestor (topmost-popover-ancestor document element invoker :hint)))
          (cond (hint-ancestor
                 (hide-popover-stack-until document :hint hint-ancestor t t)
                 (setf list :hint))
                (t
                 (hide-popover-stack-until document :hint nil t t)
                 (setf auto-ancestor (topmost-popover-ancestor document element invoker :auto))
                 (when (or (eq kind :auto) auto-ancestor)
                   (hide-popover-stack-until document :auto auto-ancestor t t))
                 (setf list kind))))
        (unless (check-popover-validity element nil nil)
          (return-from show-popover nil))
        (setf (popover-stack document list)
              (append (popover-stack document list) (list element))))
      (setf (getf (node-plist element) :popover-open) t
            (getf (node-plist element) :popover-kind) kind
            (getf (node-plist element) :popover-list) list
            (getf (node-plist element) :popover-auto-ancestor) (and (eq list :hint) auto-ancestor)
            (getf (node-plist element) :popover-invoker) invoker
            (getf (node-plist element) :previously-focused) (window-focus *window*))
      (setf (getf (node-plist document) :top-layer)
            (append (remove element (top-layer document)) (list element)))
      (invalidate :state element)
      ;; the popover focusing steps: its control with autofocus
      (let ((control (if (has-attribute element "autofocus")
                         element
                         (find-element element (lambda (e)
                                                 (and (has-attribute e "autofocus")
                                                      (focusable-p e)))))))
        (when control (focus-element-1 control)))
      (queue-toggle-event element "closed" "open"))))

(defun remove-popover-from-top-layer (element)
  (let ((document (node-document element))
        (list (popover-list element)))
    (when list
      (setf (popover-stack document list) (remove element (popover-stack document list))))
    (setf (getf (node-plist document) :top-layer)
          (remove element (getf (node-plist document) :top-layer)))
    (setf (getf (node-plist element) :popover-open) nil
          (getf (node-plist element) :popover-list) nil
          (getf (node-plist element) :popover-auto-ancestor) nil
          (getf (node-plist element) :popover-invoker) nil)))

(defun hide-popover (element &key focus-previous fire-events throw)
  "hidePopover(), light dismiss and the buttons with popovertarget."
  (unless (check-popover-validity element t throw)
    (return-from hide-popover nil))
  (let ((document (node-document element))
        (list (popover-list element)))
    (when (and list (member element (popover-stack document list)))
      ;; the popovers above it first
      ;; (as Chrome: the hint popovers stay when an auto popover is hidden,
      ;; unless they were opened in it)
      (when (and (eq list :auto) (hint-stack-nested-in-p document element))
        (hide-popover-stack-until document :hint nil focus-previous fire-events))
      (hide-popover-stack-until document list element focus-previous fire-events))
    (when fire-events
      (fire-beforetoggle element "open" "closed")
      (unless (popover-showing-p element) (return-from hide-popover nil)))
    (let ((previous (getf (node-plist element) :previously-focused)))
      (remove-popover-from-top-layer element)
      (setf (getf (node-plist element) :previously-focused) nil)
      (invalidate :state element)
      (when fire-events (queue-toggle-event element "open" "closed"))
      (when (and focus-previous previous (connected-p previous)
                 (let ((focus (window-focus *window*)))
                   (and focus (contains-p element focus))))
        (focus-element-1 previous)))))

(defun popover-disconnected (element)
  "A showing popover left the document: it is hidden without events."
  (let* ((document (node-document element))
         (list (popover-list element))
         (above (and list (reverse (cdr (member element (popover-stack document list)))))))
    (when (and (eq list :auto) (hint-stack-nested-in-p document element))
      (setf above (append (reverse (popover-stack document :hint)) above)))
    (dolist (e above)
      (remove-popover-from-top-layer e)
      (invalidate :state e)))
  (remove-popover-from-top-layer element))

(defun dialog-hide-popovers (dialog)
  "A dialog that opens hides the popovers it is not nested in (HTML: show()
and showModal())."
  (let ((document (node-document dialog)))
    (hide-popovers-above document
                         (or (topmost-popover-ancestor document dialog nil :hint)
                             (topmost-popover-ancestor document dialog nil :auto))
                         :focus-previous nil)))

(defun popover-target-element (node)
  "The popover that the button NODE shows or hides (popovertarget), or NIL."
  (when (and (html-named-p node "button" "input")
             (has-attribute node "popovertarget")
             (or (html-named-p node "button")
                 (member (input-type node) '("button" "submit" "reset" "image") :test #'string=))
             (not (control-disabled-p node))
             (not (and (control-form node)
                       (member (button-type node) '("submit" "image") :test #'string=))))
    (let ((target (get-element-by-id (node-root node) (get-attribute node "popovertarget"))))
      (and target (popover-state target) target))))

(defun popover-target-activation (node event-target)
  "What a click on the button NODE does to its popovertarget."
  (let ((popover (popover-target-element node)))
    (when (and popover
               ;; (a click inside the open popover that does not come from
               ;; the button)
               (not (and (popover-showing-p popover) (node-p event-target)
                         (not (contains-p node event-target))
                         (contains-p popover event-target))))
      (let ((action (ascii-downcase (or (get-attribute node "popovertargetaction") ""))))
        (cond ((and (popover-showing-p popover) (not (string= action "show")))
               (hide-popover popover :focus-previous t :fire-events t))
              ((and (not (popover-showing-p popover)) (not (string= action "hide")))
               (show-popover popover node)))))))

(defun popover-close-request (document)
  "Escape: hide the topmost auto or hint popover when it is above the modal
dialogs.  True when it did."
  (let ((top (car (last (remove-if-not (lambda (e) (or (getf (node-plist e) :modal)
                                                        (popover-light-dismissable-p e)))
                                       (top-layer document))))))
    (when (and top (popover-light-dismissable-p top))
      (hide-popover top :focus-previous t :fire-events t)
      t)))

(defun popover-pointer-target (document node)
  "The popover that a press on NODE keeps open (light dismiss), or NIL."
  (let ((invoker (popover-invoker-of node)))
    (highest-in-stacks document
                       (list (nearest-open-popover node)
                             (and invoker (popover-target-element invoker))
                             (and invoker (nearest-open-popover invoker))))))

(defun light-dismiss-pending-p (document)
  (or (popover-stack document :auto) (popover-stack document :hint)))

(defun popover-light-dismiss (document down up)
  "The user pressed where the popover DOWN is kept open and released where
UP is (as POPOVER-POINTER-TARGET): hide the popovers above it."
  (when (and (light-dismiss-pending-p document) (eq down up))
    (hide-popovers-above document up)))

;;; ---- forms

(defun labels-of (element)
  (let ((id (element-id element)))
    (find-elements (node-root element)
                   (lambda (e)
                     (and (string= (element-local-name e) "label")
                          (or (and id (equal (get-attribute e "for") id))
                              (and (not (has-attribute e "for")) (contains-p e element))))))))

(defun label-control (label)
  (let ((for (get-attribute label "for")))
    (if for
        (get-element-by-id (node-root label) for)
        (find-element label (lambda (e)
                              (member (element-local-name e)
                                      '("input" "button" "select" "textarea" "meter" "output"
                                        "progress")
                                      :test #'string=))))))

(defmacro define-control-members (iface)
  `(definterface ,iface ()
     (:get "form" :node (e) (control-form e))
     (:get "labels" :any (e) (static-node-list (labels-of e)))
     (:get "willValidate" :bool (e) (not (control-disabled-p e)))
     (:get "validity" :any (e) (call-helper "validity" (wrap e)))
     (:get "validationMessage" :str (e) "")
     (:method "checkValidity" :bool (e) (control-valid-p e))
     (:method "reportValidity" :bool (e) (control-valid-p e))
     (:method "setCustomValidity" :void (e (message :str))
       (setf (getf (node-plist e) :custom-validity) message))))

(defun control-valid-p (element)
  (and (zerop (length (getf (node-plist element) :custom-validity "")))
       (not (and (has-attribute element "required")
                 (member (control-kind element) '("input" "textarea" "select") :test #'string=)
                 (if (and (string= (control-kind element) "input")
                          (member (input-type element) '("checkbox" "radio") :test #'string=))
                     (not (control-checked-p element))
                     (zerop (length (control-value element))))))))

(defun selection-range (element)
  (let ((n (length (js-string (control-value element)))))
    (values (min n (getf (node-plist element) :selection-start n))
            (min n (getf (node-plist element) :selection-end n)))))

(defmacro define-text-control-members (iface)
  `(definterface ,iface ()
     (:get "selectionStart" :num (e) (nth-value 0 (selection-range e)))
     (:set "selectionStart" (e (v :int))
       (multiple-value-bind (start end) (selection-range e)
         (declare (ignore start))
         (setf (getf (node-plist e) :selection-start) (max 0 v)
               (getf (node-plist e) :selection-end) (max end (max 0 v)))
         (control-selection-changed e)
         (when (in-main-document-p e) (invalidate :control e))))
     (:get "selectionEnd" :num (e) (nth-value 1 (selection-range e)))
     (:set "selectionEnd" (e (v :int))
       (multiple-value-bind (start end) (selection-range e)
         (declare (ignore end))
         (setf (getf (node-plist e) :selection-end) (max 0 v)
               (getf (node-plist e) :selection-start) (min start (max 0 v)))
         (control-selection-changed e)
         (when (in-main-document-p e) (invalidate :control e))))
     (:get "selectionDirection" :str (e)
       (if (eq (getf (node-plist e) :selection-direction) :backward) "backward" "forward"))
     (:set "selectionDirection" (e v) nil)
     (:method "select" :void (e)
       (setf (getf (node-plist e) :selection-start) 0)
       (remf (node-plist e) :selection-end)
       ;; (Chrome: it focuses the control)
       (focus-if-focusable e)
       (control-selection-changed e))
     (:method "setSelectionRange" :void (e (start :int) (end :int))
       (setf (getf (node-plist e) :selection-start) (max 0 start)
             (getf (node-plist e) :selection-end) (max 0 end))
       (control-selection-changed e))
     (:method "setRangeText" :void (e (text :str) &args args)
       (if (> (length args) 1)
           (set-range-text e text (u32 (arg args 1)) (u32 (arg args 2))
                           (if (eq (arg args 3) :undefined) "preserve" (str (value-to-string (arg args 3)))))
           (multiple-value-bind (start end) (selection-range e)
             (set-range-text e text start end "preserve"))))
     (:method "createValueRange" :any (e (start :int) (end :int))
       (dom-range-js (create-value-range e (max 0 start) (max 0 end))))))

(defun set-range-text (element text start end mode)
  "setRangeText (HTML): the units START to END of the value of ELEMENT are
replaced by TEXT; the selection moves as MODE says (select, start, end,
preserve)."
  (when (> start end)
    (dom-throw "IndexSizeError" "The start ~D is after the end ~D" start end))
  (let* ((value (js-string (control-value element)))
         (n (length value))
         (start (min start n))
         (end (min end n))
         (text (js-string (if (html-named-p element "input")
                              (remove #\Newline (remove #\Return (lisp-string text)))
                              (newlines-to-lf (lisp-string text)))))
         (new-end (+ start (length text))))
    (multiple-value-bind (sel-start sel-end) (selection-range element)
      (setf (getf (node-plist element) :value)
            (lisp-string (concat (subseq value 0 start) text (subseq value end)))
            (getf (node-plist element) :dirty-value) t)
      (opaque-ranges-replaced element start (- end start) (length text))
      (let ((delta (- (length text) (- end start))))
        (flet ((preserve (o new)
                 (cond ((> o end) (+ o delta))
                       ((> o start) new)
                       (t o))))
          (multiple-value-bind (s e)
              (cond ((string= mode "select") (values start new-end))
                    ((string= mode "start") (values start start))
                    ((string= mode "end") (values new-end new-end))
                    (t (values (preserve sel-start start) (preserve sel-end new-end))))
            (setf (getf (node-plist element) :selection-start) s
                  (getf (node-plist element) :selection-end) e))))
      (control-selection-changed element)
      (when (in-main-document-p element) (invalidate :control element)))))

(definterface "HTMLInputElement" (:parent "HTMLElement" :type element)
  (:get "value" :str (e) (if (string= (input-type e) "file") (file-input-value e) (control-value e)))
  (:set "value" (e (v :lstr))
    (if (string= (input-type e) "file")
        ;; (HTML: the filename mode) only "" may be set: it empties the list
        (if (zerop (length v))
            (set-input-files e '())
            (dom-throw "InvalidStateError" "A file input's value can only be set to the empty string"))
        (set-control-value e v)))
  (:get "defaultValue" :str (e) (or (get-attribute e "value") ""))
  (:set "defaultValue" (e (v :str)) (set-attribute e "value" v))
  (:get "checked" :bool (e) (control-checked-p e))
  (:set "checked" (e (v :bool)) (set-control-checked e v))
  (:get "defaultChecked" :bool (e) (has-attribute e "checked"))
  (:set "defaultChecked" (e (v :bool))
    (if v (set-attribute e "checked" "") (remove-attribute e "checked")))
  (:get "indeterminate" :bool (e) (getf (node-plist e) :indeterminate))
  (:set "indeterminate" (e (v :bool)) (setf (getf (node-plist e) :indeterminate) v))
  (:get "type" :str (e) (input-type e))
  (:set "type" (e (v :str)) (set-attribute e "type" v))
  (:get "valueAsNumber" :any (e)
    (call-function (property (window-js *window*) "parseFloat") :undefined
                   (js-string (control-value e))))
  (:set "valueAsNumber" (e v) (set-control-value e (str v)))
  (:get "valueAsDate" :any (e) :null)
  (:get "files" :any (e)
    (if (string= (input-type e) "file") (input-file-list e) :null))
  (:set "files" (e v)
    ;; (a FileList: that of a DataTransfer, of another input; else nothing)
    (let ((files (call-helper "fileListFiles" v)))
      (when (and (string= (input-type e) "file") (not (nullish files)))
        (set-input-files e (js-array-to-list files)))))
  (:get "list" :node (e)
    (let ((id (get-attribute e "list"))) (and id (get-element-by-id (node-root e) id))))
  (:method "stepUp" :void (e) nil)
  (:method "stepDown" :void (e) nil)
  (:method "showPicker" :void (e) nil))
(define-reflections "HTMLInputElement"
  ("name") ("disabled" "disabled" :bool) ("readOnly" "readonly" :bool)
  ("required" "required" :bool) ("multiple" "multiple" :bool) ("placeholder") ("accept") ("alt")
  ("autocomplete") ("dirName" "dirname") ("max") ("min") ("step") ("pattern")
  ("maxLength" "maxlength" :int -1) ("minLength" "minlength" :int -1) ("size" "size" :uint 20)
  ("src" "src" :url) ("formAction" "formaction" :url) ("formMethod" "formmethod")
  ("formEnctype" "formenctype") ("formTarget" "formtarget")
  ("formNoValidate" "formnovalidate" :bool) ("width" "width" :uint) ("height" "height" :uint)
  ("align") ("useMap" "usemap") ("webkitdirectory" "webkitdirectory" :bool))
(define-control-members "HTMLInputElement")
(define-text-control-members "HTMLInputElement")

(definterface "HTMLTextAreaElement" (:parent "HTMLElement" :type element)
  (:get "value" :str (e) (control-value e))
  (:set "value" (e (v :lstr)) (set-control-value e v))
  (:get "defaultValue" :str (e) (text-content e))
  (:set "defaultValue" (e (v :str)) (set-text-content e v))
  (:get "textLength" :num (e) (length (js-string (control-value e))))
  (:get "type" :str (e) "textarea"))
(define-reflections "HTMLTextAreaElement"
  ("name") ("disabled" "disabled" :bool) ("readOnly" "readonly" :bool)
  ("required" "required" :bool) ("placeholder") ("autocomplete") ("wrap")
  ("rows" "rows" :uint 2) ("cols" "cols" :uint 20) ("maxLength" "maxlength" :int -1)
  ("minLength" "minlength" :int -1) ("dirName" "dirname"))
(define-control-members "HTMLTextAreaElement")
(define-text-control-members "HTMLTextAreaElement")

(definterface "HTMLButtonElement" (:parent "HTMLElement" :type element)
  (:get "type" :str (e)
    (let ((type (ascii-downcase (or (get-attribute e "type") "submit"))))
      (if (member type '("submit" "reset" "button") :test #'string=) type "submit")))
  (:set "type" (e (v :str)) (set-attribute e "type" v)))
(defun define-popover-target-members (iface)
  (add-member iface :getter "popoverTargetElement"
              (lambda (this)
                (let* ((e (this-data this))
                       (id (get-attribute e "popovertarget"))
                       (target (and id (get-element-by-id (node-root e) id))))
                  (if (and target (popover-state target)) (wrap target) :null))))
  (add-member iface :setter "popoverTargetElement"
              (lambda (this v)
                (let ((e (this-data this)) (target (unwrap-node v)))
                  (if (and (element-p target) (element-id target))
                      (set-attribute e "popovertarget" (element-id target))
                      (remove-attribute e "popovertarget"))
                  :undefined))))
(define-popover-target-members "HTMLButtonElement")
(define-popover-target-members "HTMLInputElement")
(define-reflections "HTMLInputElement"
  ("popoverTargetAction" "popovertargetaction" :enum ("toggle" "show" "hide")))
(define-reflections "HTMLButtonElement"
  ("name") ("value") ("disabled" "disabled" :bool) ("formAction" "formaction" :url)
  ("formMethod" "formmethod") ("formEnctype" "formenctype") ("formTarget" "formtarget")
  ("formNoValidate" "formnovalidate" :bool)
  ("popoverTargetAction" "popovertargetaction" :enum ("toggle" "show" "hide"))
  ("command"))
(define-control-members "HTMLButtonElement")

(defun options-collection (select)
  (cached-collection select :options "HTMLOptionsCollection" #'select-options))

(defun select-add (select option before)
  (let ((before (if (integerp before) (nth before (select-options select)) before)))
    (dom-insert (if before (node-parent before) select) option before)))

(definterface "HTMLOptionsCollection" (:parent "HTMLCollection" :type collection
                                       :get (iface-get (gethash "HTMLCollection" *ifaces*))
                                       :own-keys #'collection-keys-hook)
  (:get "length" :num (c) (length (collection-vector c)))
  (:set "length" (c (v :int))
    (let ((options (select-options (collection-root c))))
      (loop for o in (nthcdr (max 0 v) options) do (remove-node o))))
  (:get "selectedIndex" :num (c)
    (let ((o (select-selected-option (collection-root c))))
      (if o (position o (select-options (collection-root c))) -1)))
  (:set "selectedIndex" (c (v :int))
    (let ((o (and (>= v 0) (nth v (select-options (collection-root c))))))
      (when o (set-option-selected o t))))
  (:method "add" :void (c (option :node!) &optional before)
    (select-add (collection-root c) option
                (cond ((nullish before) nil)
                      ((unwrap-node before))
                      (t (int before)))))
  (:method "remove" :void (c (index :int))
    (let ((o (and (>= index 0) (nth index (select-options (collection-root c))))))
      (when o (remove-node o)))))

(definterface "HTMLSelectElement" (:parent "HTMLElement" :type element)
  (:get "type" :str (e) (if (has-attribute e "multiple") "select-multiple" "select-one"))
  (:get "options" :any (e) (options-collection e))
  (:get "length" :num (e) (length (select-options e)))
  (:get "selectedOptions" :any (e)
    (static-node-list (if (has-attribute e "multiple")
                          (remove-if-not #'option-selected-p (select-options e))
                          (let ((o (select-selected-option e))) (and o (list o))))))
  (:get "selectedIndex" :num (e)
    (let ((o (select-selected-option e)))
      (if o (position o (select-options e)) -1)))
  (:set "selectedIndex" (e (v :int))
    (let ((o (and (>= v 0) (nth v (select-options e)))))
      (dolist (other (select-options e)) (setf (getf (node-plist other) :selected) :no))
      (when o (set-option-selected o t))
      (when (in-main-document-p e) (invalidate :control e))))
  (:get "value" :str (e) (control-value e))
  (:set "value" (e (v :str)) (set-control-value e v))
  (:method "item" :node (e (index :int)) (and (>= index 0) (nth index (select-options e))))
  (:method "namedItem" :node (e (name :str))
    (find-if (lambda (o) (or (equal (element-id o) name) (equal (get-attribute o "name") name)))
             (select-options e)))
  (:method "add" :void (e (option :node!) &optional before)
    (select-add e option (cond ((nullish before) nil)
                               ((unwrap-node before))
                               (t (int before)))))
  (:method "remove" :void (e &optional index)
    (if (eq index :undefined)
        (remove-node e)
        (let ((o (nth (max 0 (int index)) (select-options e))))
          (when o (remove-node o)))))
  (:method "showPicker" :void (e) nil))
(define-reflections "HTMLSelectElement"
  ("name") ("disabled" "disabled" :bool) ("required" "required" :bool)
  ("multiple" "multiple" :bool) ("size" "size" :uint 0) ("autocomplete"))
(define-control-members "HTMLSelectElement")

(definterface "HTMLOptionElement" (:parent "HTMLElement" :type element)
  (:get "value" :str (e) (option-value e))
  (:set "value" (e (v :str)) (set-attribute e "value" v))
  (:get "text" :str (e) (option-text e))
  (:set "text" (e (v :str)) (set-text-content e v))
  (:get "label" :str (e) (or (get-attribute e "label") (option-text e)))
  (:set "label" (e (v :str)) (set-attribute e "label" v))
  (:get "selected" :bool (e)
    (let ((select (option-select e)))
      (if (and select (not (has-attribute select "multiple")))
          (eq (select-selected-option select) e)
          (option-selected-p e))))
  (:set "selected" (e (v :bool)) (set-option-selected e v))
  (:get "defaultSelected" :bool (e) (has-attribute e "selected"))
  (:set "defaultSelected" (e (v :bool))
    (if v (set-attribute e "selected" "") (remove-attribute e "selected")))
  (:get "index" :num (e)
    (let ((select (option-select e)))
      (if select (position e (select-options select)) 0)))
  (:get "form" :node (e) (let ((select (option-select e))) (and select (control-form select)))))
(define-reflections "HTMLOptionElement" ("disabled" "disabled" :bool))

(definterface "HTMLLabelElement" (:parent "HTMLElement" :type element)
  (:get "control" :node (e) (label-control e))
  (:get "form" :node (e) (let ((c (label-control e))) (and c (control-form c)))))
(define-reflections "HTMLLabelElement" ("htmlFor" "for"))

(definterface "HTMLOutputElement" (:parent "HTMLElement" :type element)
  (:get "value" :str (e) (text-content e))
  (:set "value" (e (v :str)) (set-text-content e v))
  (:get "type" :str (e) "output")
  (:get "htmlFor" :any (e) (element-token-list e "for")))
(define-reflections "HTMLOutputElement" ("name"))
(define-control-members "HTMLOutputElement")

(defun form-named-element (form name)
  (and (plusp (length name))
       (let ((matches (remove-if-not (lambda (e)
                                       (or (equal (element-id e) name)
                                           (equal (get-attribute e "name") name)))
                                     (form-controls form))))
         (cond ((null matches) nil)
               ((null (rest matches)) (first matches))
               (t matches)))))

(definterface "HTMLFormControlsCollection"
    (:parent "HTMLCollection" :type collection
     :get (lambda (object key)
            (if (integerp key)
                (collection-get-hook object key)
                (let ((found (form-named-element (collection-root (host-object-data object))
                                                 (lisp-string key))))
                  (cond ((null found) :absent)
                        ((listp found) (static-node-list found))
                        (t (wrap found))))))
     :own-keys #'collection-keys-hook)
  (:method "namedItem" :any (c (name :str))
    (let ((found (form-named-element (collection-root c) name)))
      (cond ((null found) :null)
            ((listp found) (static-node-list found))
            (t (wrap found))))))

(definterface "HTMLFormElement"
    (:parent "HTMLElement" :type element
     :get (lambda (object key)
            (let ((form (host-object-data object)))
              (if (integerp key)
                  (let ((e (nth key (form-controls form))))
                    (if e (wrap e) :absent))
                  (let ((found (form-named-element form (lisp-string key))))
                    (cond ((null found) :absent)
                          ((listp found) (static-node-list found))
                          (t (wrap found))))))))
  (:get "elements" :any (e)
    (cached-collection e :form-elements "HTMLFormControlsCollection" #'form-controls))
  (:get "length" :num (e) (length (form-controls e)))
  (:get "action" :str (e)
    (let ((action (get-attribute e "action")))
      (or (resolve-url (or action "") (node-owner e)) "")))
  (:set "action" (e (v :str)) (set-attribute e "action" v))
  (:get "relList" :any (e) (element-token-list e "rel"))
  (:set "relList" (e (v :str)) (set-attribute e "rel" v))
  (:method "submit" :void (e) (submit-form e nil nil))
  (:method "requestSubmit" :void (e &optional (submitter :node)) (request-submit e submitter))
  (:method "reset" :void (e) (reset-form e))
  (:method "checkValidity" :bool (e) (every #'control-valid-p (form-controls e)))
  (:method "reportValidity" :bool (e) (every #'control-valid-p (form-controls e))))
(define-reflections "HTMLFormElement"
  ("name") ("method" "method" :enum ("get" "post" "dialog")) ("target") ("acceptCharset" "accept-charset")
  ("enctype" "enctype" :enum ("application/x-www-form-urlencoded" "multipart/form-data" "text/plain"))
  ("encoding" "enctype" :enum ("application/x-www-form-urlencoded" "multipart/form-data" "text/plain"))
  ("noValidate" "novalidate" :bool) ("autocomplete") ("rel"))

;;; ---- tables

(defun table-rows (table)
  (let ((head '()) (body '()) (foot '()))
    (do-children (c table)
      (when (element-p c)
        (let ((name (element-local-name c)))
          (cond ((string= name "tr") (push c body))
                ((member name '("thead" "tbody" "tfoot") :test #'string=)
                 (do-children (r c)
                   (when (and (element-p r) (string= (element-local-name r) "tr"))
                     (cond ((string= name "thead") (push r head))
                           ((string= name "tfoot") (push r foot))
                           (t (push r body))))))))))
    (append (nreverse head) (nreverse body) (nreverse foot))))

(defun child-named-elements (node &rest names)
  (remove-if-not (lambda (e) (member (element-local-name e) names :test #'string=))
                 (child-elements node)))

(defun insert-row (parent rows index)
  (let ((n (length rows)))
    (when (or (< index -1) (> index n))
      (dom-throw "IndexSizeError" "The index ~D is out of range" index))
    (let ((row (make-element (node-document parent) "tr")))
      (if (or (= index -1) (= index n))
          (append-child parent row)
          (insert-before (node-parent (nth index rows)) row (nth index rows)))
      row)))

(defun delete-indexed (items index)
  (let ((n (length items)))
    (when (or (< index -1) (>= index n))
      (unless (and (= index -1) (zerop n))
        (dom-throw "IndexSizeError" "The index ~D is out of range" index)))
    (let ((item (if (= index -1) (lastcar items) (nth index items))))
      (when item (remove-node item)))))

(definterface "HTMLTableElement" (:parent "HTMLElement" :type element)
  (:get "rows" :any (e) (cached-collection e :rows "HTMLCollection" #'table-rows))
  (:get "tBodies" :any (e)
    (cached-collection e :tbodies "HTMLCollection" (lambda (e) (child-named-elements e "tbody"))))
  (:get "tHead" :node (e) (first (child-named-elements e "thead")))
  (:get "tFoot" :node (e) (first (child-named-elements e "tfoot")))
  (:get "caption" :node (e) (first (child-named-elements e "caption")))
  (:method "createTHead" :node (e)
    (or (first (child-named-elements e "thead"))
        (let ((n (make-element (node-document e) "thead")))
          (insert-before e n (find-if (lambda (c) (not (member (element-local-name c)
                                                               '("caption" "colgroup")
                                                               :test #'string=)))
                                      (child-elements e)))
          n)))
  (:method "deleteTHead" :void (e)
    (let ((n (first (child-named-elements e "thead")))) (when n (remove-node n))))
  (:method "createTFoot" :node (e)
    (or (first (child-named-elements e "tfoot"))
        (append-child e (make-element (node-document e) "tfoot"))))
  (:method "deleteTFoot" :void (e)
    (let ((n (first (child-named-elements e "tfoot")))) (when n (remove-node n))))
  (:method "createCaption" :node (e)
    (or (first (child-named-elements e "caption"))
        (let ((n (make-element (node-document e) "caption")))
          (insert-before e n (node-first-child e))
          n)))
  (:method "deleteCaption" :void (e)
    (let ((n (first (child-named-elements e "caption")))) (when n (remove-node n))))
  (:method "createTBody" :node (e)
    (let ((n (make-element (node-document e) "tbody"))
          (last (lastcar (child-named-elements e "tbody"))))
      (insert-before e n (and last (node-next-sibling last)))
      n))
  (:method "insertRow" :node (e &optional (index :int))
    (let ((index (if (eq (arg %args 0) :undefined) -1 index))
          (rows (table-rows e)))
      (if (and (null rows) (null (child-named-elements e "tbody")))
          (let ((body (make-element (node-document e) "tbody")))
            (append-child e body)
            (insert-row body '() index))
          (insert-row (if rows
                          (node-parent (if (or (= index -1) (>= index (length rows)))
                                           (lastcar rows)
                                           (nth (max 0 index) rows)))
                          (lastcar (child-named-elements e "tbody")))
                      rows index))))
  (:method "deleteRow" :void (e (index :int)) (delete-indexed (table-rows e) index)))
(define-reflections "HTMLTableElement" ("border") ("cellPadding" "cellpadding")
  ("cellSpacing" "cellspacing") ("width") ("align") ("summary") ("bgColor" "bgcolor") ("frame")
  ("rules"))

(definterface "HTMLTableSectionElement" (:parent "HTMLElement" :type element)
  (:get "rows" :any (e)
    (cached-collection e :rows "HTMLCollection" (lambda (e) (child-named-elements e "tr"))))
  (:method "insertRow" :node (e &optional (index :int))
    (insert-row e (child-named-elements e "tr") (if (eq (arg %args 0) :undefined) -1 index)))
  (:method "deleteRow" :void (e (index :int))
    (delete-indexed (child-named-elements e "tr") index)))
(define-reflections "HTMLTableSectionElement" ("align") ("vAlign" "valign"))

(definterface "HTMLTableRowElement" (:parent "HTMLElement" :type element)
  (:get "cells" :any (e)
    (cached-collection e :cells "HTMLCollection" (lambda (e) (child-named-elements e "td" "th"))))
  (:get "rowIndex" :num (e)
    (let ((table (do ((p (node-parent e) (node-parent p)))
                     ((null p) nil)
                   (when (and (element-p p) (string= (element-local-name p) "table"))
                     (return p)))))
      (or (and table (position e (table-rows table))) -1)))
  (:get "sectionRowIndex" :num (e)
    (let ((parent (node-parent e)))
      (or (and parent (position e (child-named-elements parent "tr"))) -1)))
  (:method "insertCell" :node (e &optional (index :int))
    (let* ((index (if (eq (arg %args 0) :undefined) -1 index))
           (cells (child-named-elements e "td" "th"))
           (n (length cells)))
      (when (or (< index -1) (> index n))
        (dom-throw "IndexSizeError" "The index ~D is out of range" index))
      (let ((cell (make-element (node-document e) "td")))
        (insert-before e cell (if (or (= index -1) (= index n)) nil (nth index cells)))
        cell)))
  (:method "deleteCell" :void (e (index :int))
    (delete-indexed (child-named-elements e "td" "th") index)))
(define-reflections "HTMLTableRowElement" ("align") ("vAlign" "valign") ("bgColor" "bgcolor"))

(definterface "HTMLTableCellElement" (:parent "HTMLElement" :type element)
  (:get "cellIndex" :num (e)
    (let ((parent (node-parent e)))
      (or (and parent (position e (child-named-elements parent "td" "th"))) -1))))
(define-reflections "HTMLTableCellElement"
  ("colSpan" "colspan" :uint 1) ("rowSpan" "rowspan" :uint 1) ("headers") ("scope") ("abbr")
  ("align") ("vAlign" "valign") ("width") ("height") ("noWrap" "nowrap" :bool)
  ("bgColor" "bgcolor"))
