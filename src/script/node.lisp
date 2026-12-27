;;;; Node, Document, DocumentFragment, CharacterData, DocumentType and
;;;; DOMImplementation; what happens when the tree changes.

(defpackage :clairn/script/node
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*dom-version* #:*window* #:host #:host-flush-layout
                #:host-frame-removed #:host-get-cookies #:host-hit-test #:host-invalidate
                #:host-set-cookie #:host-title-changed #:host-viewport-size #:live-ranges #:wdata
                #:window #:window-closed #:window-current-script #:window-document #:window-focus
                #:window-host #:window-js #:window-ready-state #:window-realm #:window-version)
  (:import-from :clairn/encoding #:encode)
  (:import-from :clairn/script/binding #:%args #:%this #:*iface-types* #:*method-window* #:arg
                #:define-document-location #:definterface #:dict-bool #:dict-get
                #:document-realm-window #:dom-throw
                #:frame-tree-windows #:instance-for #:js-list #:js-type-error #:nan-p #:node-window
                #:nullish #:resolved-promise #:str #:target #:unwrap-node #:watch-document #:wclass
                #:with-window #:wrap)
  (:import-from :clairn/script/events #:body-handler-attribute-changed
                #:create-legacy-event #:node-host #:retarget)
  (:import-from :clairn/dom #:adopt-node #:append-child #:attr-local-name #:attr-name
                #:attr-namespace #:attr-prefix #:attr-value #:cdata-section-p #:character-data
                #:character-data-p #:child-count #:child-elements #:clone-node #:comment
                #:contains-p #:do-children #:do-descendants #:doctype #:doctype-name #:doctype-p
                #:doctype-public-id #:doctype-system-id #:document #:document-body
                #:document-content-type #:document-doctype #:document-element #:document-encoding
                #:document-fragment #:document-fragment-host #:document-fragment-p #:document-head
                #:document-mode #:document-mutation-hook #:document-p #:document-title
                #:document-url #:element #:element-attributes #:element-local-name
                #:element-namespace #:element-p #:element-prefix #:find-element #:find-elements
                #:first-element-child #:get-attribute #:get-element-by-id #:insert-before
                #:intern-name #:last-element-child #:make-attr #:make-comment #:make-doctype
                #:make-document #:make-document-fragment #:make-element
                #:make-processing-instruction #:make-text #:next-element-sibling #:next-in-tree
                #:next-skipping-children #:node #:node-document #:node-first-child #:node-js
                #:node-last-child #:node-next-sibling #:node-parent #:node-plist
                #:node-previous-sibling #:node-root #:node-type #:parent-element
                #:previous-element-sibling #:processing-instruction #:processing-instruction-target
                #:remove-all-children #:remove-child #:remove-node #:set-attribute
                #:set-text-content #:shadow-root-host #:text #:text-content #:text-data #:text-p)
  (:import-from :clairn/js #:call-function #:js-object-p #:js-string #:lisp-string
                #:make-host-object #:property #:realm-hook #:value-to-number)
  (:import-from :clairn/css)
  (:import-from :clairn/js/promise)
  (:import-from :clairn/js/types)
  (:import-from :clairn/url)
  (:export #:*data-replacement* #:*mutation-batch* #:build-html-document #:cd-replace #:cd-units
           #:check-insertion #:check-name #:compare-position #:create-element #:defmixin
           #:document-base #:document-window #:dom-clone #:dom-insert #:dom-replace
           #:element-from-point #:element-node-name #:elements-from-point #:hierarchy-error
           #:html-document-p #:in-main-document-p #:invalidate #:main-document-p
           #:namespace-from-uri #:namespace-uri #:node-owner #:parse-selector #:resolve-url
           #:shadow-connected-p #:shadow-including-root #:split-qualified-name #:u32
           #:with-mutation-batch)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; collections.lisp, element.lisp, html.lisp, style.lisp, context.lisp, origin.lisp, window.lisp, observers.lisp, traversal.lisp, range.lisp, opaque-range.lisp, loader.lisp, interaction.lisp, editing.lisp, canvas.lisp, media.lisp (which import them from here).
  (:export #:adopted-sheets-changed #:call-with-mutation-batch #:canvas-size-changed
           #:child-nodes-collection #:children-collection #:class-name-collection
           #:copy-clonable-shadows #:copy-clone-state #:custom-element-attribute-changed
           #:custom-element-connected #:custom-element-disconnected #:custom-element-moved
           #:destroy-window #:details-attribute-changed #:details-connected
           #:disconnect-opaque-ranges #:document-close #:document-open #:document-style-sheets
           #:document-write #:effective-domain #:element-created #:exec-command #:finite
           #:focus-element-1 #:focused-window #:forget-attr-owner #:forget-frame-window-proxy #:frame-source-changed
           #:frame-stopped-delaying-load #:hide-popover #:iframe-connected #:image-connected
           #:iterators-node-removed #:lazy-loading-p #:location-navigate #:make-attr-wrapper
           #:media-connected #:media-element-p #:media-hook #:named-collection
           #:object-data-changed #:observe-attribute #:observe-insert #:observe-remove
           #:observe-text #:opaque-ranges-node-removed #:popover-disconnected #:popover-state
           #:ranges-data-replaced #:ranges-node-inserted #:ranges-node-removed #:ranges-text-merged
           #:release-lazy-frame #:script-connected #:set-document-domain #:set-focus-ancestors
           #:sheet-owner-connected #:sheet-owner-disconnected #:split-text #:static-node-list
           #:style-element-changed #:sync-checked-state #:sync-frame-properties
           #:tag-name-collection #:tag-name-ns-collection #:update-image-data
           #:window-active-element #:window-inside-p #:window-js-for))
(in-package :clairn/script/node)

(defmacro defmixin ((&rest interfaces) &body members)
  "Give each of INTERFACES the MEMBERS."
  `(progn ,@(loop for name in interfaces
                  collect `(definterface ,name () ,@members))))

;; the types of the data of the interfaces that mixins extend before they are defined
(eval-when (:compile-toplevel :load-toplevel :execute)
  (loop for (name type) in '(("Node" node) ("Element" element) ("Document" document)
                             ("DocumentFragment" document-fragment)
                             ("CharacterData" character-data) ("DocumentType" doctype))
        do (setf (gethash name *iface-types*) type)))

;;; ---- URLs of the document

(defun document-base (document)
  "The URL (clairn/url) that relative URLs of DOCUMENT are resolved against."
  (let ((base (find-element document
                            (lambda (e) (and (string= (element-local-name e) "base")
                                             (get-attribute e "href"))))))
    (or (and base
             (clairn/url:parse-url (strip-ascii-whitespace (get-attribute base "href"))
                                   (document-url document)))
        (let ((url (document-url document)))
          (cond ((not (and url (not (stringp url)) (string= (clairn/url:url-scheme url) "about")))
                 url)
                ;; the document of an iframe from srcdoc or about:blank: that of its parent
                ((getf (node-plist document) :fallback-base))
                ;; a document that a script made (about:blank) resolves like its creator
                ((and *window* (not (eq document (window-document *window*)))
                      (window-document *window*))
                 (document-url (window-document *window*)))
                (t url))))))

(defun resolve-url (string &optional (document (window-document *window*)))
  "STRING resolved against the base URL of DOCUMENT: a URL string, or NIL.
The query is in DOCUMENT's encoding (HTML's encoding-parse a URL)."
  (let* ((encoding (and document (document-encoding document)))
         (clairn/url:*query-encoder*
           (and encoding (string/= encoding "UTF-8")
                (encode "" encoding)    ; (one there is an encoder of)
                (lambda (s) (encode s encoding))))
         (url (handler-case
                  (clairn/url:parse-url (strip-ascii-whitespace string)
                                        (and document (document-base document)))
                (error () nil))))
    (and url (clairn/url:url-string url))))

(defun document-url-string (document)
  (let ((url (document-url document)))
    (cond ((null url) "about:blank")
          ((stringp url) url)
          (t (clairn/url:url-string url)))))

;;; ---- names

(defun name-start-char-p (c)
  (let ((code (char-code c)))
    (or (ascii-alpha-p c) (char= c #\_) (char= c #\:)
        (and (>= code #xC0) (/= code #xD7) (/= code #xF7)
             (not (<= #x300 code #x36F)) (/= code #x37E)
             (not (<= #x2000 code #x200B)) (not (<= #x200E code #x206F))
             (not (<= #x2190 code #x2BFF)) (not (<= #x2FF0 code #x3000))
             (not (<= #xD800 code #xF8FF)) (not (<= #xFDD0 code #xFDEF))
             (/= code #xFFFE) (/= code #xFFFF)))))

(defun name-char-p (c)
  (let ((code (char-code c)))
    (or (name-start-char-p c) (ascii-digit-p c) (char= c #\-) (char= c #\.)
        (= code #xB7) (<= #x300 code #x36F) (<= #x203F code #x2040))))

(defun valid-name-p (name)
  (and (plusp (length name))
       (name-start-char-p (char name 0))
       (every #'name-char-p name)))

(defun forbidden-name-char-p (c &optional attribute)
  (or (ascii-whitespace-p c) (char= c (code-char 0)) (char= c #\>)
      (if attribute (or (char= c #\/) (char= c #\=)) nil)))

(defun valid-element-local-name-p (name)
  (and (plusp (length name))
       (let ((first (char name 0)))
         (if (ascii-alpha-p first)
             (notany (lambda (c) (or (forbidden-name-char-p c) (char= c #\/))) name)
             (and (or (char= first #\:) (char= first #\_) (>= (char-code first) #x80))
                  (every (lambda (c)
                           (or (ascii-alphanumeric-p c) (find c "-.:_") (>= (char-code c) #x80)))
                         name))))))

(defun valid-attribute-local-name-p (name)
  (and (plusp (length name))
       (notany (lambda (c) (forbidden-name-char-p c t)) name)))

(defun valid-namespace-prefix-p (name)
  (and (plusp (length name))
       (notany (lambda (c) (or (forbidden-name-char-p c) (char= c #\/))) name)))

(defun valid-doctype-name-p (name)
  (notany #'forbidden-name-char-p name))

(defun check-name (name &optional (kind :xml))
  "Throw InvalidCharacterError unless NAME is valid as KIND: :element,
:attribute, :doctype (the DOM Standard) or :xml (the Name production)."
  (unless (ecase kind
            (:xml (valid-name-p name))
            (:element (valid-element-local-name-p name))
            (:attribute (valid-attribute-local-name-p name))
            (:doctype (valid-doctype-name-p name)))
    (dom-throw "InvalidCharacterError" "~S is not a valid name" name)))

(defparameter *namespace-uris*
  '((:html . "http://www.w3.org/1999/xhtml") (:svg . "http://www.w3.org/2000/svg")
    (:mathml . "http://www.w3.org/1998/Math/MathML")
    (:xlink . "http://www.w3.org/1999/xlink") (:xml . "http://www.w3.org/XML/1998/namespace")
    (:xmlns . "http://www.w3.org/2000/xmlns/")))

(defun namespace-uri (namespace)
  (cond ((null namespace) nil)
        ((stringp namespace) namespace)
        (t (cdr (assoc namespace *namespace-uris*)))))

(defun namespace-from-uri (uri)
  "The namespace (a keyword for the known ones, else the string) of URI; NIL for none."
  (cond ((or (null uri) (string= uri "")) nil)
        ((car (rassoc uri *namespace-uris* :test #'string=)))
        (t uri)))

(defvar *upcased-names* (make-hash-table :test 'eq))

(defun element-node-name (element)
  (if (and (eq (element-namespace element) :html) (null (element-prefix element))
           (not (getf (node-plist (or (node-document element) element)) :xml)))
      (let ((name (element-local-name element)))
        (or (gethash name *upcased-names*)
            (setf (gethash name *upcased-names*) (ascii-upcase name))))
      (if (element-prefix element)
          (let ((name (concat (element-prefix element) ":" (element-local-name element))))
            (if (and (eq (element-namespace element) :html)
                     (not (getf (node-plist (or (node-document element) element)) :xml)))
                (ascii-upcase name)
                name))
          (element-local-name element))))

(defvar *mutation-batch* nil
  "While several children of a node are changed by one operation: a cons
whose car collects the changes, so that mutation observers get one record
for each parent (see observers.lisp).")

(defmacro with-mutation-batch ((primary) &body body)
  "PRIMARY: the node whose children the operation changes; its record comes last."
  `(call-with-mutation-batch ,primary (lambda () ,@body)))

;;; ---- what happens when the tree changes

(defun watch-document (window document &optional own)
  "Have WINDOW told of the mutations of DOCUMENT.  OWN: DOCUMENT is the
document of WINDOW (that of a frame was made in its parent's window, which
was told of it until then)."
  (when (or own (null (document-mutation-hook document)))
    (setf (document-mutation-hook document)
          (lambda (kind node &rest details)
            (dom-mutated window kind node details)))))

(defun document-window (document)
  "The window that shows DOCUMENT: the current one, one of its frames or its parent; or NIL."
  (let ((window *window*))
    (cond ((eq document (window-document window)) window)
          ((find document (wdata :frames window) :key #'window-document))
          ((let ((parent (wdata :parent-window window)))
             (and parent (eq document (window-document parent)) parent)))
          ;; a frame further away in the tree (a grandchild, a sibling)
          (t (find document (frame-tree-windows window) :key #'window-document)))))

(defun node-window (node)
  "The window that shows the document of NODE (that of a frame for a node
of the frame's document read from its parent), or else the current one."
  (document-realm-window (node-owner node)))

(defun document-realm-window (owner)
  "The window whose realm the nodes of the document OWNER are of."
  (or (document-window owner)
      ;; a document a script made: the window of that script, while it lives
      (let ((w (getf (node-plist owner) :realm-window)))
        (and w (not (window-closed w)) w))
      *window*))

(defun node-host (node)
  "The host of NODE-WINDOW: the layout that the geometry of NODE comes from."
  (window-host (node-window node)))

(defun frame-tree-windows (window)
  "The windows of the frame tree that WINDOW is in: its top-level window
and every frame below it, breadth first (no recursion)."
  (let* ((top (loop for w = window then (wdata :parent-window w)
                    while (wdata :parent-window w)
                    finally (return w)))
         (queue (list top))
         (all '()))
    (loop while queue
          do (let ((w (pop queue)))
               (push w all)
               (setf queue (append queue (wdata :frames w)))))
    (nreverse all)))

(defun main-document-p (document)
  (and *window* (eq document (window-document *window*))))

(defun shadow-including-root (node)
  "The root of NODE, going on from a shadow root to its host."
  (let ((root (node-root node)))
    (loop for host = (shadow-root-host root)
          while host
          do (setf root (node-root host)))
    root))

(defun shadow-connected-p (node)
  "True when NODE is in a document, shadow trees included (isConnected)."
  (document-p (shadow-including-root node)))

(defun in-main-document-p (node)
  "True when NODE is in the document of the window (shadow trees included)."
  (let ((window *window*))
    (and window
         (eq (shadow-including-root node) (window-document window)))))

(defun invalidate (kind node &optional detail)
  (funcall (host-invalidate (window-host *window*)) kind node detail))

(defun dom-mutated (window kind node details)
  (if (eq kind :before-remove)
      (blur-before-removal window node (first details))
      (dom-changed window kind node details)))

(defun blur-before-removal (window parent node)
  "NODE (NIL: every child of PARENT) is about to be removed from WINDOW's
document: as Chrome, a focused element in it loses the focus first, with its
events (change, blur, focusout), while it is still in the tree."
  (let ((focus (window-focus window)))
    (when (and focus (not (wdata :moving window))
               (if node
                   (shadow-including-inside-p focus node)
                   (and (not (eq focus parent)) (shadow-including-inside-p focus parent))))
      (with-window (window) (focus-element-1 nil)))))

(defun shadow-including-inside-p (node ancestor)
  "True when NODE is ANCESTOR or inside it, shadow trees included."
  (do ((n node (or (node-parent n) (shadow-root-host n))))
      ((null n) nil)
    (when (eq n ancestor) (return t))))

(defun dom-changed (window kind node details)
  (incf (window-version window))
  (incf *dom-version*)
  (if (eq window *window*)
      (dom-mutated-1 kind node details)
      ;; (a change from outside the scripts of WINDOW, as Stele's: what it
      ;; makes, a frame's WindowProxy, is of WINDOW's realm)
      (let ((*window* window))
        (clairn/js:with-realm ((window-realm window))
          (dom-mutated-1 kind node details)))))

(defun dom-mutated-1 (kind node details)
  (let ((window *window*))
    (ecase kind
      (:insert
       (let ((child (first details)))
         (when (wdata :observers window) (observe-insert node child))
         (when (live-ranges window) (ranges-node-inserted node child))
         (when (or (not (document-fragment-p node)) (getf (node-plist node) :shadow-mode))
           (when (in-main-document-p node)
             (invalidate :tree node child)
             (unless (wdata :moving window) (node-connected child))))
         ;; (a <track> gives its text track to its parent media element
         ;; out of the document too)
         (when (and (element-p child) (eq (element-namespace child) :html)
                    (eq (element-local-name child) (load-time-value (intern-name "track")))
                    (media-element-p node) (not (in-main-document-p node)))
           (media-hook "trackInserted" child))
         (when (and (text-p child) (element-p node))
           (text-parent-changed node))
         (when (and (element-p node) (eq (element-namespace node) :html)
                    (eq (element-local-name node) (load-time-value (intern-name "script")))
                    (not (wdata :moving window))
                    (in-main-document-p node))
           ;; children changed steps: a script that has not run yet runs
           ;; when it gets its text (after the nodes inserted with it are in)
           (post-connection #'script-post-connection node))))
      (:remove
       (let ((child (first details)))
         (when (wdata :observers window)
           (observe-remove node child (second details) (third details)))
         (when (wdata :node-iterators window)
           (iterators-node-removed child node (second details)))
         (when (live-ranges window)
           (ranges-node-removed node child (second details)))
         (when (wdata :opaque-elements window)
           (opaque-ranges-node-removed child))
         (when (in-main-document-p node)
           (invalidate :tree node child)
           (unless (wdata :moving window) (node-disconnected child)))
         ;; (a <track> takes its text track from its media element)
         (when (and (element-p child) (eq (element-namespace child) :html)
                    (eq (element-local-name child) (load-time-value (intern-name "track")))
                    (media-element-p node))
           (media-hook "trackRemoved" child node))
         (when (and (text-p child) (element-p node))
           (text-parent-changed node))))
      (:attribute
       (destructuring-bind (name old new) details
         (when (wdata :observers window) (observe-attribute node name old))
         (attribute-changed-steps node name old new)))
      (:text
       (when (wdata :observers window) (observe-text node (first details)))
       (when (live-ranges window) (ranges-data-replaced node (first details)))
       (let ((parent (node-parent node)))
         (when (and parent (in-main-document-p parent))
           (invalidate :text node))
         (when (element-p parent) (text-parent-changed parent)))))))

(defun text-parent-changed (element)
  "The text inside ELEMENT changed."
  (let ((name (element-local-name element)))
    (cond ((string= name "style") (style-element-changed element))
          ((string= name "title")
           (when (in-main-document-p element)
             (funcall (host-title-changed (window-host *window*)))))
          ((string= name "textarea")
           (unless (getf (node-plist element) :dirty-value)
             (invalidate :control element))))))

(defvar *post-connection* nil
  "While one insertion runs (appendChild, append, replaceChild...): a cons
whose car collects, newest first, the post-connection steps of the nodes it
connected, (WINDOW FUNCTION . ELEMENT).  They run when all the nodes are in
(DOM Standard, insert): a script then sees the later nodes, and frames get
their windows in tree order.")

(defun call-with-post-connection (function)
  (if *post-connection*
      (funcall function)
      (let ((queue (list '())))
        (multiple-value-prog1 (let ((*post-connection* queue)) (funcall function))
          (dolist (entry (reverse (car queue)))
            (destructuring-bind (window function . element) entry
              (unless (window-closed window)
                (with-window (window) (funcall function element)))))))))

(defmacro with-post-connection (&body body)
  `(call-with-post-connection (lambda () ,@body)))

(defun post-connection (function element)
  "Run FUNCTION on ELEMENT when the insertion that runs ends (now when none does)."
  (if *post-connection*
      (push (list* *window* function element) (car *post-connection*))
      (funcall function element)))

(defun script-post-connection (element)
  (when (in-main-document-p element) (script-connected element)))

(defun frame-post-connection (element)
  (remf (node-plist element) :frame-pending)
  (when (in-main-document-p element) (iframe-connected element)))

(defun node-connected (node)
  "NODE (with its descendants) was inserted into the window's document."
  (flet ((visit (n)
           (when (element-p n)
             (let ((name (element-local-name n)))
               (cond ((eq name (load-time-value (intern-name "script")))
                      (post-connection #'script-post-connection n))
                     ((or (eq name (load-time-value (intern-name "style")))
                          (eq name (load-time-value (intern-name "link"))))
                      (sheet-owner-connected n))
                     ((or (eq name (load-time-value (intern-name "iframe")))
                          (and (eq name (load-time-value (intern-name "frame")))
                               (eq (element-namespace n) :html)))
                      (when *post-connection*
                        ;; no window until its post-connection steps
                        (setf (getf (node-plist n) :frame-pending) t))
                      (post-connection #'frame-post-connection n))
                     ((and (eq name (load-time-value (intern-name "img")))
                           (eq (element-namespace n) :html))
                      (image-connected n))
                     ((and (member name (load-time-value (list (intern-name "object")
                                                               (intern-name "embed"))))
                           (eq (element-namespace n) :html))
                      (object-data-changed n))
                     ((eq name (load-time-value (intern-name "input")))
                      (sync-checked-state n))
                     ((or (eq name (load-time-value (intern-name "video")))
                          (eq name (load-time-value (intern-name "audio")))
                          (eq name (load-time-value (intern-name "source")))
                          (eq name (load-time-value (intern-name "track"))))
                      (media-connected n))
                     ((and (eq name (load-time-value (intern-name "details")))
                           (eq (element-namespace n) :html))
                      (details-connected n))))
             (when (wdata :custom-elements)
               (custom-element-connected n)))))
    (visit node)
    (when (or (node-first-child node) (and (element-p node) (node-plist node)))
      ;; the callbacks may change the tree: visit a snapshot
      (dolist (d (shadow-including-descendants node))
        (when (in-main-document-p d) (visit d))))))

(defun shadow-including-descendants (node)
  "The elements under NODE in tree order, those of shadow trees included."
  (let ((list '()))
    (labels ((walk (root)
               (let ((shadow (and (element-p root) (node-plist root)
                                  (getf (node-plist root) :shadow-root))))
                 (when shadow (walk shadow)))
               (do-children (child root)
                 (when (element-p child)
                   (push child list)
                   (walk child)))))
      (walk node))
    (nreverse list)))

(defun hand-over-microtasks (frame window)
  "The realm of the removed FRAME queues its microtasks in the realm of
WINDOW from now on (with those it has), since FRAME's own checkpoint no
longer runs: what the page does with the objects of the frame (its
streams, its promises) still settles."
  (let ((from (window-realm frame)) (to (window-realm window)))
    (unless (eq from to)
      (setf (realm-hook from :microtask-realm) to)
      (let ((jobs (clairn/js/types::realm-microtasks-head from)))
        (setf (clairn/js/types::realm-microtasks-head from) nil
              (clairn/js/types::realm-microtasks-tail from) nil)
        (dolist (job jobs) (clairn/js/promise::enqueue-microtask job to))))))

(defun node-disconnected (node)
  (let ((window *window*) (frames-removed nil))
    (flet ((visit (n)
             (when (element-p n)
               (let ((name (element-local-name n)))
                 (when (or (eq name (load-time-value (intern-name "style")))
                           (eq name (load-time-value (intern-name "link"))))
                   (sheet-owner-disconnected n)))
               (when (eq n (window-focus window))
                 (setf (window-focus window) nil)
                 (set-focus-ancestors window nil))
               (when (getf (node-plist n) :delaying-load)
                 (frame-stopped-delaying-load n))
               (let ((frame (getf (node-plist n) :content-window)))
                 ;; the window of a removed frame goes (and its workers)
                 (when (and frame (not (window-closed frame)))
                   (destroy-window frame :detached t)
                   (hand-over-microtasks frame window)
                   (setf frames-removed t
                         (wdata :frames window) (remove frame (wdata :frames window))))
                 ;; the element no longer has its browsing context: a
                 ;; script that keeps the element does not keep the
                 ;; documents and the windows of the frame, and the frame
                 ;; put back has a new one, which loads its src again
                 (when frame
                   (remf (node-plist n) :content-window)
                   (remf (node-plist n) :frame-started)
                   (funcall (host-frame-removed (window-host window)) n))
                 ;; (and its WindowProxy: the table of the top-level window
                 ;; would keep the frame's documents and windows)
                 (when (getf (node-plist n) :window-proxy)
                   (forget-frame-window-proxy n window)))
               (when (media-element-p n)
                 ;; (paused once it is no longer in the document)
                 (media-hook "mediaRemoved" n))
               (when (getf (node-plist n) :popover-open)
                 (popover-disconnected n))
               (when (getf (node-plist n) :modal)
                 ;; a modal dialog leaves the top layer (it stays open)
                 (setf (getf (node-plist n) :modal) nil)
                 (let ((document (window-document window)))
                   (setf (getf (node-plist document) :top-layer)
                         (remove n (getf (node-plist document) :top-layer)))))
               (when (wdata :custom-elements window)
                 (custom-element-disconnected n)))))
      (visit node)
      (when (node-first-child node)
        (do-descendants (d node) (visit d)))
      ;; window[i] of the frames that stay
      (when frames-removed (sync-frame-properties window)))))

(defun attribute-changed-steps (element name old new)
  (declare (ignorable old))
  (let ((connected (in-main-document-p element)))
    (when (and (eq (element-local-name element) (load-time-value (intern-name "img")))
               (eq (element-namespace element) :html)
               (or (member name '("src" "srcset" "sizes") :test #'string=)
                   ;; (no longer lazy: a deferred image loads now)
                   (and (string= name "loading")
                        (getf (node-plist element) :lazy-deferred)
                        (not (lazy-loading-p element))))
               (or new old))
      (update-image-data element))
    (when (and (eq (element-local-name element) (load-time-value (intern-name "iframe")))
               (member name '("src" "srcdoc") :test #'string=)
               (not (equal old new)))
      (frame-source-changed element))
    ;; (a lazy frame that is no longer lazy loads now)
    (when (and (eq (element-local-name element) (load-time-value (intern-name "iframe")))
               (string= name "loading")
               (getf (node-plist element) :lazy-deferred)
               (not (lazy-loading-p element)))
      (release-lazy-frame element))
    (when (and (eq (element-local-name element) (load-time-value (intern-name "iframe")))
               (string= name "name"))
      ;; (the name of the frame's browsing context follows the attribute)
      (let ((window (getf (node-plist element) :content-window)))
        (when window (setf (wdata :name window) (or new "")))))
    (when (and (eq (element-local-name element) (load-time-value (intern-name "canvas")))
               (eq (element-namespace element) :html)
               (member name '("width" "height") :test #'string=))
      (canvas-size-changed element))
    (when (and (string= name "src") new (media-element-p element))
      ;; (setting src, even to the same value, loads the element again)
      (media-hook "mediaSrcChanged" element))
    (when (and (string= name "src") (not (equal old new)) (eq (element-namespace element) :html)
               (eq (element-local-name element) (load-time-value (intern-name "track"))))
      ;; (the text track loads the file of the new URL)
      (media-hook "trackSrcChanged" element))
    (when (and connected (not (equal old new)) (eq (element-namespace element) :html)
               (or (and (string= name "data")
                        (eq (element-local-name element) (load-time-value (intern-name "object"))))
                   (and (string= name "src")
                        (eq (element-local-name element) (load-time-value (intern-name "embed"))))))
      (object-data-changed element))
    (when (and (string= name "checked")
               (eq (element-local-name element) (load-time-value (intern-name "input"))))
      (sync-checked-state element))
    (when (and (string= name "type") (getf (node-plist element) :opaque-ranges))
      ;; (a change of the type of an input disconnects its OpaqueRanges)
      (disconnect-opaque-ranges element))
    (when (and (member name '("open" "name") :test #'string=)
               (eq (element-local-name element) (load-time-value (intern-name "details")))
               (eq (element-namespace element) :html))
      (details-attribute-changed element name old new))
    (when (and (string= name "popover") (getf (node-plist element) :popover-open)
               (not (eq (popover-state element) (getf (node-plist element) :popover-kind))))
      ;; a showing popover whose kind changes is hidden
      (hide-popover element :focus-previous t :fire-events t))
    (when connected
      (unless (equal old new)
        (funcall (host-invalidate (window-host *window*)) :attribute element name old))
      (let ((local (element-local-name element)))
        (cond ((or (string= local "link") (string= local "style"))
               (when (member name '("href" "rel" "media" "disabled" "type") :test #'string=)
                 (sheet-owner-connected element)))
              ((string= local "script")
               (when (string= name "src") (script-connected element))))))
    (when (and (> (length name) 2) (char= (char name 0) #\o) (char= (char name 1) #\n)
               (member (element-local-name element) '("body" "frameset") :test #'string=)
               (eq (element-namespace element) :html)
               (main-document-p (node-document element)))
      (body-handler-attribute-changed element name new))
    (when (and (null new) (getf (node-plist element) :attr-wrappers))
      ;; the Attr objects of removed attributes lose their owner
      (setf (getf (node-plist element) :attr-wrappers)
            (remove-if (lambda (entry)
                         (unless (member (car entry) (element-attributes element))
                           (forget-attr-owner (cdr entry))
                           t))
                       (getf (node-plist element) :attr-wrappers))))
    (when (and (getf (node-plist element) :custom-definition))
      (custom-element-attribute-changed element name old new))))

;;; ---- validity of insertions (DOM Standard, "ensure pre-insertion validity")

(defun host-including-ancestor-p (ancestor node)
  "True when ANCESTOR is NODE or an ancestor of it, crossing hosts of fragments."
  (loop while node
        do (when (eq node ancestor) (return t))
           (setf node (or (node-parent node)
                          (and (document-fragment-p node) (document-fragment-host node))))))

(defun count-children (node predicate)
  (let ((n 0))
    (do-children (c node) (when (funcall predicate c) (incf n)))
    n))

(defun following-sibling-p (node predicate)
  (do ((s (and node (node-next-sibling node)) (node-next-sibling s)))
      ((null s) nil)
    (when (funcall predicate s) (return t))))

(defun preceding-sibling-p (node predicate)
  (do ((s (and node (node-previous-sibling node)) (node-previous-sibling s)))
      ((null s) nil)
    (when (funcall predicate s) (return t))))

(defun hierarchy-error (&optional (message "The operation would yield an incorrect node tree"))
  (dom-throw "HierarchyRequestError" "~A" message))

(defun check-insertion (parent node child &optional replacing)
  "Throw unless NODE may be inserted into PARENT before CHILD (or, when
REPLACING, in place of CHILD)."
  (unless (or (document-p parent) (document-fragment-p parent) (element-p parent))
    (hierarchy-error))
  (when (host-including-ancestor-p node parent)
    (hierarchy-error "The new child contains the parent"))
  (when (and child (not (eq (node-parent child) parent)))
    (dom-throw "NotFoundError" "The reference node is not a child of this node"))
  (when (document-p node) (hierarchy-error))
  (when (or (and (text-p node) (document-p parent))
            (and (doctype-p node) (not (document-p parent))))
    (hierarchy-error))
  (when (document-p parent)
    (flet ((other-element-p ()
             (plusp (count-children parent (lambda (c) (and (element-p c)
                                                            (not (and replacing (eq c child)))))))))
      (cond
        ((document-fragment-p node)
         (let ((elements (count-children node #'element-p)))
           (when (or (> elements 1)
                     (plusp (count-children node #'text-p)))
             (hierarchy-error))
           (when (and (= elements 1)
                      (or (other-element-p)
                          (if replacing
                              (following-sibling-p child #'doctype-p)
                              (or (doctype-p child)
                                  (and child (or (doctype-p child)
                                                 (following-sibling-p child #'doctype-p)))))))
             (hierarchy-error))))
        ((element-p node)
         (when (or (other-element-p)
                   (if replacing
                       (following-sibling-p child #'doctype-p)
                       (and child (or (doctype-p child)
                                      (following-sibling-p child #'doctype-p)))))
           (hierarchy-error)))
        ((doctype-p node)
         (when (or (plusp (count-children parent
                                          (lambda (c) (and (doctype-p c)
                                                           (not (and replacing (eq c child)))))))
                   (if replacing
                       (preceding-sibling-p child #'element-p)
                       (if child
                           (or (element-p child) (preceding-sibling-p child #'element-p))
                           (plusp (count-children parent #'element-p)))))
           (hierarchy-error)))))))

(defun dom-insert (parent node child)
  "insertBefore: NODE into PARENT before CHILD (NIL: at the end)."
  (check-insertion parent node child)
  (with-post-connection
    (if (document-fragment-p node)
        (with-mutation-batch (parent) (insert-before parent node child))
        (insert-before parent node child)))
  node)

(defun dom-replace (parent node child)
  (unless (or (document-p parent) (document-fragment-p parent) (element-p parent))
    (hierarchy-error))
  (when (host-including-ancestor-p node parent) (hierarchy-error))
  (unless (eq (node-parent child) parent)
    (dom-throw "NotFoundError" "The node to be replaced is not a child of this node"))
  (check-insertion parent node child t)
  (let ((reference (node-next-sibling child)))
    (when (eq reference node) (setf reference (node-next-sibling node)))
    ;; a child that moves within PARENT leaves it first (a record of its own)
    (when (eq (node-parent node) parent) (remove-child parent node))
    (with-post-connection
      (with-mutation-batch (parent)
        ;; (replacing a child with itself: it was removed just above, and goes back)
        (when (eq (node-parent child) parent) (remove-child parent child))
        (when (and reference (not (eq (node-parent reference) parent)))
          (setf reference nil))
        (insert-before parent node reference))))
  child)

(defun dom-move-before (parent node child)
  "moveBefore: NODE goes into PARENT before CHILD and keeps its state (it
is not disconnected: no script runs again, the focus stays)."
  (unless (or (document-p parent) (document-fragment-p parent) (element-p parent))
    (hierarchy-error))
  (when (host-including-ancestor-p node parent)
    (hierarchy-error "The new child contains the parent"))
  (unless (eq (shadow-including-root parent) (shadow-including-root node))
    (hierarchy-error "The node and the parent are in different trees"))
  (when (and child (not (eq (node-parent child) parent)))
    (dom-throw "NotFoundError" "The reference node is not a child of this node"))
  (unless (or (element-p node) (character-data-p node))
    (hierarchy-error))
  (when (and (text-p node) (document-p parent))
    (hierarchy-error))
  (when (and (document-p parent) (element-p node)
             (or (plusp (count-children parent (lambda (c) (and (element-p c) (not (eq c node))))))
                 (and child (or (doctype-p child) (following-sibling-p child #'doctype-p)))))
    (hierarchy-error))
  (let ((window *window*)
        (connected (in-main-document-p node)))
    (when (eq child node) (setf child (node-next-sibling node)))
    (let ((previous (wdata :moving window)))
      (setf (wdata :moving window) t)
      (unwind-protect (insert-before parent node child)
        (setf (wdata :moving window) previous)))
    (when (and connected (wdata :custom-elements window))
      (dolist (e (if (element-p node)
                     (cons node (shadow-including-descendants node))
                     '()))
        (custom-element-moved e))))
  node)

(defun dom-remove (parent child)
  (unless (eq (node-parent child) parent)
    (dom-throw "NotFoundError" "The node to be removed is not a child of this node"))
  (remove-child parent child)
  child)

(defun nodes-to-node (document values)
  "The node that a list of nodes and strings (arguments of append and the
like) stands for."
  (flet ((convert (v)
           (or (unwrap-node v) (make-text document (str v)))))
    (if (and values (null (rest values)))
        (convert (first values))
        (let ((fragment (make-document-fragment document)))
          (dolist (v values) (append-child fragment (convert v)))
          fragment))))

(defun node-owner (node)
  (if (document-p node) node (node-document node)))

;;; ---- comparisons

(defun node-ancestors (node)
  "NODE and its ancestors, the root first."
  (let ((list '()))
    (do ((n node (node-parent n))) ((null n)) (push n list))
    list))

(defun compare-position (reference other)
  "The bits of reference.compareDocumentPosition(other)."
  (if (eq reference other)
      0
      (let ((a (node-ancestors reference)) (b (node-ancestors other)))
        (if (not (eq (first a) (first b)))
            ;; disconnected: a consistent order
            (logior 1 32 (if (< (sxhash-node (first a)) (sxhash-node (first b))) 2 4))
            (loop
              (let ((x (second a)) (y (second b)))
                (cond ((null x) (return (logior 16 4)))    ; other is a descendant
                      ((null y) (return (logior 8 2)))     ; other is an ancestor
                      ((eq x y) (pop a) (pop b))
                      (t (return
                           (if (do ((s (node-next-sibling x) (node-next-sibling s)))
                                   ((null s) nil)
                                 (when (eq s y) (return t)))
                               4 2))))))))))

(defvar *node-ids* 0)
(defun sxhash-node (node)
  (or (getf (node-plist node) :order-id)
      (setf (getf (node-plist node) :order-id) (incf *node-ids*))))

(defun attrs-equal-p (a b)
  (and (= (length (element-attributes a)) (length (element-attributes b)))
       (every (lambda (x)
                (some (lambda (y)
                        (and (eq (attr-name x) (attr-name y))
                             (eq (attr-namespace x) (attr-namespace y))
                             (string= (attr-value x) (attr-value y))))
                      (element-attributes b)))
              (element-attributes a))))

(defun nodes-equal-p (a b)
  (and (= (node-type a) (node-type b))
       (typecase a
         (element (and (eq (element-local-name a) (element-local-name b))
                       (equal (element-namespace a) (element-namespace b))
                       (equal (element-prefix a) (element-prefix b))
                       (attrs-equal-p a b)))
         (processing-instruction
          (and (string= (processing-instruction-target a) (processing-instruction-target b))
               (string= (clairn/dom::character-data-data a) (clairn/dom::character-data-data b))))
         (character-data (string= (clairn/dom::character-data-data a) (clairn/dom::character-data-data b)))
         (doctype (and (string= (doctype-name a) (doctype-name b))
                       (string= (doctype-public-id a) (doctype-public-id b))
                       (string= (doctype-system-id a) (doctype-system-id b))))
         (t t))
       (= (child-count a) (child-count b))
       (do ((x (node-first-child a) (node-next-sibling x))
            (y (node-first-child b) (node-next-sibling y)))
           ((null x) t)
         (unless (nodes-equal-p x y) (return nil)))))

(defun dom-clone (node deep &optional (document (node-owner node)))
  "cloneNode: the copy also gets the script-visible state of NODE."
  (let ((copy (clone-node node deep document)))
    (copy-clone-state node copy deep)
    (copy-clonable-shadows node copy deep)
    copy))

;;; ---- namespaces in scope (DOM Standard, "locate a namespace")

(defun namespace-lookup-element (node)
  (typecase node
    (element node)
    (document (document-element node))
    ((or doctype document-fragment) nil)
    (t (parent-element node))))

(defun locate-namespace (element prefix)
  (cond ((equal prefix "xml") (namespace-uri :xml))
        ((equal prefix "xmlns") (namespace-uri :xmlns))
        (t
         (loop for e = element then (parent-element e)
               while e
               do (when (and (namespace-uri (element-namespace e))
                             (equal (element-prefix e) prefix))
                    (return (namespace-uri (element-namespace e))))
                  (dolist (a (element-attributes e))
                    (when (and (eq (attr-namespace a) :xmlns)
                               (if prefix
                                   (and (equal (attr-prefix a) "xmlns")
                                        (equal (attr-local-name a) prefix))
                                   (and (null (attr-prefix a))
                                        (equal (or (attr-local-name a) (attr-name a)) "xmlns"))))
                      (return-from locate-namespace
                        (if (zerop (length (attr-value a))) nil (attr-value a)))))))))

(defun locate-prefix (element namespace)
  (loop for e = element then (parent-element e)
        while e
        do (when (and (equal (namespace-uri (element-namespace e)) namespace)
                      (element-prefix e))
             (return (element-prefix e)))
           (dolist (a (element-attributes e))
             (when (and (equal (attr-prefix a) "xmlns") (string= (attr-value a) namespace))
               (return-from locate-prefix (attr-local-name a))))))

;;; ---- Node

(definterface "Node" (:parent "EventTarget" :type node)
  (:const "ELEMENT_NODE" 1) (:const "ATTRIBUTE_NODE" 2) (:const "TEXT_NODE" 3)
  (:const "CDATA_SECTION_NODE" 4) (:const "ENTITY_REFERENCE_NODE" 5)
  (:const "ENTITY_NODE" 6) (:const "PROCESSING_INSTRUCTION_NODE" 7)
  (:const "COMMENT_NODE" 8) (:const "DOCUMENT_NODE" 9) (:const "DOCUMENT_TYPE_NODE" 10)
  (:const "DOCUMENT_FRAGMENT_NODE" 11) (:const "NOTATION_NODE" 12)
  (:const "DOCUMENT_POSITION_DISCONNECTED" 1) (:const "DOCUMENT_POSITION_PRECEDING" 2)
  (:const "DOCUMENT_POSITION_FOLLOWING" 4) (:const "DOCUMENT_POSITION_CONTAINS" 8)
  (:const "DOCUMENT_POSITION_CONTAINED_BY" 16)
  (:const "DOCUMENT_POSITION_IMPLEMENTATION_SPECIFIC" 32)
  (:get "nodeType" :num (n) (node-type n))
  (:get "nodeName" :str (n)
    (etypecase n
      (element (element-node-name n))
      (text (if (cdata-section-p n) "#cdata-section" "#text"))
      (comment "#comment")
      (document "#document")
      (doctype (doctype-name n))
      (document-fragment "#document-fragment")
      (processing-instruction (processing-instruction-target n))))
  (:get "baseURI" :str (n)
    (let ((base (document-base (node-owner n))))
      (cond ((null base) "about:blank")
            ((stringp base) base)
            (t (clairn/url:url-string base)))))
  (:get "isConnected" :bool (n) (shadow-connected-p n))
  (:get "ownerDocument" :node (n) (node-document n))
  (:get "parentNode" :node (n) (node-parent n))
  (:get "parentElement" :node (n) (parent-element n))
  (:get "childNodes" :any (n) (child-nodes-collection n))
  (:get "firstChild" :node (n) (node-first-child n))
  (:get "lastChild" :node (n) (node-last-child n))
  (:get "previousSibling" :node (n) (node-previous-sibling n))
  (:get "nextSibling" :node (n) (node-next-sibling n))
  (:get "nodeValue" :str (n) (and (character-data-p n) (clairn/dom::character-data-data n)))
  (:set "nodeValue" (n (v :lstr))
    (when (character-data-p n) (set-text-content n v)))
  (:get "textContent" :str (n)
    (if (or (document-p n) (doctype-p n)) nil (text-content n)))
  (:set "textContent" (n v)
    (let ((v (if (nullish v) "" (str v))))
      (unless (or (document-p n) (doctype-p n))
        (with-mutation-batch (n) (set-text-content n v)))))
  (:method "getRootNode" :node (n &optional options)
    (let ((root (node-root n)))
      (when (dict-bool options "composed")
        (loop while (and (document-fragment-p root) (document-fragment-host root))
              do (setf root (node-root (document-fragment-host root)))))
      root))
  (:method "hasChildNodes" :bool (n) (node-first-child n))
  (:method "normalize" :void (n)
    (let ((node (node-first-child n)))
      (loop while node
            do (let ((next (next-in-tree node n)))
                 (when (and (text-p node) (not (cdata-section-p node)))
                   (cond ((zerop (length (text-data node)))
                          (setf next (next-skipping-children node n))
                          (remove-node node))
                         (t
                          (let ((siblings '()))
                            (loop for s = (node-next-sibling node) then (node-next-sibling s)
                                  while (and s (text-p s) (not (cdata-section-p s)))
                                  do (push s siblings))
                            (setf siblings (nreverse siblings))
                            (when siblings
                              (let ((length (length (cd-units node))))
                                (cd-replace node length 0
                                            (apply #'concat (mapcar #'text-data siblings)))
                                ;; the live ranges go to the merged node
                                (dolist (s siblings)
                                  (when (live-ranges)
                                    (ranges-text-merged node s length))
                                  (incf length (length (cd-units s))))
                                (dolist (s siblings) (remove-node s))))
                            (setf next (next-in-tree node n))))))
                 (setf node next)))))
  (:method "cloneNode" :node (n &optional (deep :bool))
    (when (getf (node-plist n) :shadow-mode)
      (dom-throw "NotSupportedError" "A shadow root cannot be cloned"))
    (dom-clone n deep))
  (:method "isEqualNode" :bool (n (other :node))
    (and other (nodes-equal-p n other)))
  (:method "isSameNode" :bool (n (other :node)) (eq n other))
  (:method "compareDocumentPosition" :num (n (other :node!)) (compare-position n other))
  (:method "contains" :bool (n (other :node)) (and other (contains-p n other)))
  (:method "lookupPrefix" :str (n (ns :str?))
    (let ((e (namespace-lookup-element n)))
      (and e ns (plusp (length ns)) (locate-prefix e ns))))
  (:method "lookupNamespaceURI" :str (n (prefix :str?))
    (let ((e (namespace-lookup-element n)))
      (and e (locate-namespace e (if (equal prefix "") nil prefix)))))
  (:method "isDefaultNamespace" :bool (n (ns :str?))
    (let ((e (namespace-lookup-element n))
          (ns (if (equal ns "") nil ns)))
      (equal ns (and e (locate-namespace e nil)))))
  (:method "insertBefore" :node (n (node :node!) (child :node))
    (dom-insert n node child))
  (:method "appendChild" :node (n (node :node!)) (dom-insert n node nil))
  (:method "replaceChild" :node (n (node :node!) (child :node!)) (dom-replace n node child))
  (:method "removeChild" :node (n (child :node!)) (dom-remove n child)))

;;; ---- mixins

(defmixin ("Document" "DocumentFragment" "Element")
  (:get "children" :any (n) (children-collection n))
  (:get "firstElementChild" :node (n) (first-element-child n))
  (:get "lastElementChild" :node (n) (last-element-child n))
  (:get "childElementCount" :num (n) (length (child-elements n)))
  (:method "prepend" :void (n &rest nodes)
    (let ((node (nodes-to-node (node-owner n) nodes)))
      (dom-insert n node (node-first-child n))))
  (:method "append" :void (n &rest nodes)
    (dom-insert n (nodes-to-node (node-owner n) nodes) nil))
  (:method "replaceChildren" :void (n &rest nodes)
    (let ((node (nodes-to-node (node-owner n) nodes)))
      (check-insertion n node nil)
      (with-post-connection
        (with-mutation-batch (n)
          (remove-all-children n)
          (insert-before n node nil)))))
  (:method "moveBefore" :void (n (node :node!) (child :node))
    (unless (or (nullish (arg %args 1)) child)
      (js-type-error "moveBefore: the reference is not a Node"))
    (dom-move-before n node child))
  (:method "querySelector" :node (n (selector :str)) (dom-query n selector nil))
  (:method "querySelectorAll" :any (n (selector :str))
    (static-node-list (dom-query n selector t))))

(defun parse-selector (selector)
  (let ((list (handler-case (clairn/css:selector-list-from-string selector)
                (error () :invalid))))
    (when (or (eq list :invalid) (null list))
      (dom-throw "SyntaxError" "'~A' is not a valid selector" selector))
    list))

(defun dom-query (root selector all)
  (let ((list (parse-selector selector))
        (clairn/css:*quirks-mode* (eq (document-mode (node-owner root)) :quirks)))
    (if all
        (clairn/css:query-selector-all root list)
        (clairn/css:query-selector root list))))

(defun viable-sibling (node nodes direction)
  "The first sibling of NODE in DIRECTION that is not among the values NODES."
  (let ((excluded (remove nil (mapcar #'unwrap-node nodes))))
    (do ((s (if (eq direction :next) (node-next-sibling node) (node-previous-sibling node))
            (if (eq direction :next) (node-next-sibling s) (node-previous-sibling s))))
        ((null s) nil)
      (unless (member s excluded) (return s)))))

(defmixin ("Element" "CharacterData" "DocumentType")
  (:method "before" :void (n &rest nodes)
    (let ((parent (node-parent n)))
      (when parent
        (let ((previous (viable-sibling n nodes :previous))
               (node (nodes-to-node (node-owner n) nodes)))
          (dom-insert parent node (if previous
                                      (node-next-sibling previous)
                                      (node-first-child parent)))))))
  (:method "after" :void (n &rest nodes)
    (let ((parent (node-parent n)))
      (when parent
        (let ((next (viable-sibling n nodes :next))
               (node (nodes-to-node (node-owner n) nodes)))
          (dom-insert parent node next)))))
  (:method "replaceWith" :void (n &rest nodes)
    (let ((parent (node-parent n)))
      (when parent
        (let ((next (viable-sibling n nodes :next))
               (node (nodes-to-node (node-owner n) nodes)))
          (if (eq (node-parent n) parent)
              (dom-replace parent node n)
              (dom-insert parent node next))))))
  (:method "remove" :void (n) (remove-node n)))

(defmixin ("Element" "CharacterData")
  (:get "previousElementSibling" :node (n) (previous-element-sibling n))
  (:get "nextElementSibling" :node (n) (next-element-sibling n)))

(defmixin ("Document" "DocumentFragment")
  (:method "getElementById" :node (n (id :str)) (get-element-by-id n id)))

;;; ---- DocumentFragment, DocumentType

(definterface "DocumentFragment"
    (:parent "Node" :type document-fragment
     :constructor (lambda (new-target args)
                    (declare (ignore args))
                    (let ((f (make-document-fragment (window-document *window*))))
                      (setf (node-js f) (instance-for new-target "DocumentFragment" f))))))

(definterface "DocumentType" (:parent "Node" :type doctype)
  (:get "name" :str (n) (doctype-name n))
  (:get "publicId" :str (n) (doctype-public-id n))
  (:get "systemId" :str (n) (doctype-system-id n)))

;;; ---- CharacterData, Text, Comment

(defun cd-units (node) (js-string (clairn/dom::character-data-data node)))

(defun u32 (value)
  "VALUE converted as WebIDL unsigned long does."
  (let ((n (if (integerp value) value (value-to-number value))))
    (cond ((integerp n) (mod n 4294967296))
          ((or (nan-p n) (> (abs n) 1d300)) 0)
          (t (mod (truncate n) 4294967296)))))

(defvar *data-replacement* nil
  "While CD-REPLACE changes the data of a node: (offset count length-of-the-new-part),
for the live ranges (range.lisp).")

(defun cd-replace (node offset count string)
  "Replace COUNT UTF-16 units at OFFSET of NODE's data by STRING."
  (let* ((data (cd-units node))
         (length (length data))
         (offset (u32 offset))
         (count (u32 count)))
    (when (> offset length)
      (dom-throw "IndexSizeError" "The offset ~D is larger than the length ~D" offset length))
    (let* ((end (min length (+ offset count)))
           (new (js-string string))
           (*data-replacement* (list offset (- end offset) (length new))))
      (set-text-content node (lisp-string (concat (subseq data 0 offset) new
                                                  (subseq data end)))))))

(definterface "CharacterData" (:parent "Node" :type character-data)
  (:get "data" :str (n) (clairn/dom::character-data-data n))
  (:set "data" (n (v :lstr)) (set-text-content n v))
  (:get "length" :num (n) (length (cd-units n)))
  (:method "substringData" :any (n offset count)
    (let* ((data (cd-units n)) (length (length data))
           (offset (u32 offset)) (count (u32 count)))
      (when (> offset length)
        (dom-throw "IndexSizeError" "The offset ~D is larger than the length ~D" offset length))
      (subseq data offset (min length (+ offset count)))))
  (:method "appendData" :void (n (data :str))
    (cd-replace n (length (cd-units n)) 0 data))
  (:method "insertData" :void (n offset (data :str)) (cd-replace n offset 0 data))
  (:method "deleteData" :void (n offset count) (cd-replace n offset count ""))
  (:method "replaceData" :void (n offset count (data :str))
    (cd-replace n offset count data)))

(definterface "Text"
    (:parent "CharacterData" :type text
     :constructor (lambda (new-target args)
                    (let ((n (make-text (window-document *window*)
                                        (if (eq (arg args 0) :undefined) "" (str (arg args 0))))))
                      (setf (node-js n) (instance-for new-target "Text" n)))))
  (:get "wholeText" :str (n)
    (let ((first n))
      (loop while (text-p (node-previous-sibling first))
            do (setf first (node-previous-sibling first)))
      (with-output-to-string (out)
        (loop for x = first then (node-next-sibling x)
              while (text-p x)
              do (write-string (text-data x) out)))))
  (:get "assignedSlot" :any (n) :null)
  (:method "splitText" :node (n offset)
    (split-text n (u32 offset))))

(definterface "CDATASection" (:parent "Text" :type text))

(definterface "Comment"
    (:parent "CharacterData" :type comment
     :constructor (lambda (new-target args)
                    (let ((n (make-comment (window-document *window*)
                                           (if (eq (arg args 0) :undefined) "" (str (arg args 0))))))
                      (setf (node-js n) (instance-for new-target "Comment" n))))))

(definterface "ProcessingInstruction" (:parent "CharacterData" :type processing-instruction)
  (:get "target" :str (n) (processing-instruction-target n)))

;;; ---- Document

(defun create-element (document name &optional namespace prefix)
  (let ((element (make-element document name :namespace (or namespace :html) :prefix prefix)))
    (when (and (eq (element-namespace element) :html)
               (eq (element-local-name element) (load-time-value (intern-name "script"))))
      ;; a script made by a script runs when it is inserted
      (setf (getf (node-plist element) :script-created) t))
    (element-created element)
    element))

(defun html-document-p (document)
  (not (getf (node-plist document) :xml)))

(defun split-qualified-name (namespace qname &optional (kind :element))
  "Validate and split QNAME (of an element or an attribute): prefix and local name."
  (let* ((colon (position #\: qname))
         (prefix (and colon (subseq qname 0 colon)))
         (local (if colon (subseq qname (1+ colon)) qname)))
    (when (or (and prefix (not (valid-namespace-prefix-p prefix)))
              (not (if (eq kind :element)
                       (valid-element-local-name-p local)
                       (valid-attribute-local-name-p local))))
      (dom-throw "InvalidCharacterError" "~S is not a valid qualified name" qname))
    (when (or (and prefix (null namespace))
              (and (equal prefix "xml") (not (eq namespace :xml)))
              (and (or (equal qname "xmlns") (equal prefix "xmlns"))
                   (not (eq namespace :xmlns)))
              (and (eq namespace :xmlns)
                   (not (or (equal qname "xmlns") (equal prefix "xmlns")))))
      (dom-throw "NamespaceError" "~S is not a valid qualified name" qname))
    (values prefix local)))

(defun new-document (&key (url (clairn/url:parse-url "about:blank")) xml
                       (content-type "text/html") window)
  (let ((d (make-document :url url :content-type content-type))
        ;; (the realm of the method that made it, or WINDOW: a frame's
        ;; createHTMLDocument called by its parent makes a document of the
        ;; frame)
        (window (or window *method-window* *window*)))
    (when xml (setf (getf (node-plist d) :xml) t))
    (setf (getf (node-plist d) :realm-window) window)
    (watch-document window d)
    d))

(defun build-html-document (title &optional window)
  (let* ((d (new-document :window window))
         (html (make-element d "html"))
         (head (make-element d "head"))
         (body (make-element d "body")))
    (append-child d (make-doctype d "html"))
    (append-child d html)
    (append-child html head)
    (when title
      (let ((e (make-element d "title")))
        (append-child head e)
        (append-child e (make-text d title))))
    (append-child html body)
    d))

(definterface "Document"
    (:parent "Node" :type document
     :constructor (lambda (new-target args)
                    (declare (ignore args))
                    (let ((d (new-document :xml t :content-type "application/xml")))
                      (setf (node-js d)
                            (let ((o (instance-for new-target "Document" d)))
                              (define-document-location o *window*)
                              o)))))
  (:get "implementation" :any (d)
    (or (getf (node-plist d) :implementation)
        (setf (getf (node-plist d) :implementation)
              ;; (of the realm of D: the documents it makes are of that window)
              (make-host-object (wclass "DOMImplementation" (node-window d)) d))))
  (:get "URL" :str (d) (document-url-string d))
  (:get "documentURI" :str (d) (document-url-string d))
  (:get "compatMode" :str (d) (if (eq (document-mode d) :quirks) "BackCompat" "CSS1Compat"))
  (:get "characterSet" :str (d) (document-encoding d))
  (:get "charset" :str (d) (document-encoding d))
  (:get "inputEncoding" :str (d) (document-encoding d))
  (:get "contentType" :str (d) (document-content-type d))
  (:get "doctype" :node (d) (document-doctype d))
  (:get "documentElement" :node (d) (document-element d))
  (:method "getElementsByTagName" :any (d (name :str)) (tag-name-collection d name))
  (:method "getElementsByTagNameNS" :any (d (ns :str?) (name :str))
    (tag-name-ns-collection d ns name))
  (:method "getElementsByClassName" :any (d (names :str)) (class-name-collection d names))
  (:method "createElement" :node (d (name :str) &optional options)
    (check-name name :element)
    (let ((e (create-element d (if (html-document-p d) (ascii-downcase name) name)
                             ;; the HTML namespace in HTML and XHTML documents only
                             (if (or (html-document-p d)
                                     (equal (document-content-type d) "application/xhtml+xml"))
                                 :html
                                 :none))))
      (let ((is (if (js-object-p options) (dict-get options "is") :undefined)))
        (unless (eq is :undefined)
          (setf (getf (node-plist e) :is) (str is))
          (element-created e)))
      e))
  (:method "createElementNS" :node (d (ns :str?) (qname :str) &optional options)
    (let ((namespace (namespace-from-uri ns)))
      (multiple-value-bind (prefix local) (split-qualified-name namespace qname)
        (create-element d local (or namespace :none) prefix))))
  (:method "createDocumentFragment" :node (d) (make-document-fragment d))
  (:method "createTextNode" :node (d (data :str)) (make-text d data))
  (:method "createCDATASection" :node (d (data :str))
    (let ((n (make-text d data)))
      (setf (clairn/dom::text-cdata n) t)
      n))
  (:method "createComment" :node (d (data :str)) (make-comment d data))
  (:method "createProcessingInstruction" :node (d (target :str) (data :str))
    (check-name target)
    (when (search "?>" data)
      (dom-throw "InvalidCharacterError" "The data contains ?>"))
    (make-processing-instruction d target data))
  (:method "importNode" :node (d (node :node!) &optional (deep :bool))
    (when (or (document-p node) (getf (node-plist node) :shadow-mode))
      (dom-throw "NotSupportedError" "The node cannot be imported"))
    (dom-clone node deep d))
  (:method "adoptNode" :node (d (node :node!))
    (when (document-p node)
      (dom-throw "NotSupportedError" "A document cannot be adopted"))
    (when (getf (node-plist node) :shadow-mode)
      (hierarchy-error "A shadow root cannot be adopted"))
    (adopt-node node d))
  (:method "createAttribute" :any (d (name :str))
    (check-name name :attribute)
    (make-attr-wrapper (make-attr (if (html-document-p d) (ascii-downcase name) name) "") nil))
  (:method "createAttributeNS" :any (d (ns :str?) (qname :str))
    (let ((namespace (namespace-from-uri ns)))
      (multiple-value-bind (prefix local) (split-qualified-name namespace qname :attribute)
        (make-attr-wrapper (make-attr qname "" namespace prefix local) nil))))
  (:method "createEvent" :any (d (name :str)) (create-legacy-event name))
  ;; -- HTML
  (:get "defaultView" :any (d)
    (let ((window (document-window d)))
      (if window (window-js-for window *window*) :null)))
  (:get "location" :any (d) (if (main-document-p d) (property (window-js *window*) "location") :null))
  (:set "location" (d (v :str))
    (when (main-document-p d) (location-navigate v)))
  (:get "domain" :str (d)
    (let ((window (document-window d))
          (url (document-url d)))
      (cond ((and window (eq (window-document window) d)) (or (effective-domain window) ""))
            ((and url (not (stringp url))) (or (clairn/url:url-host url) ""))
            (t ""))))
  (:set "domain" (d (v :str))
    (let ((window (document-window d)))
      (set-document-domain (and window (eq (window-document window) d) window) v)))
  (:get "referrer" :str (d) (or (getf (node-plist d) :referrer) ""))
  (:get "cookie" :str (d)
    (if (main-document-p d) (funcall (host-get-cookies (window-host *window*))) ""))
  (:set "cookie" (d (v :str))
    (when (main-document-p d) (funcall (host-set-cookie (window-host *window*)) v)))
  (:get "lastModified" :str (d) "01/01/2026 00:00:00")
  (:get "readyState" :str (d)
    (if (main-document-p d) (window-ready-state *window*) "complete"))
  (:get "title" :str (d) (document-title d))
  (:set "title" (d (v :str))
    (let ((title (find-element d (lambda (e) (string= (element-local-name e) "title")))))
      (unless title
        (let ((head (document-head d)))
          (when head
            (setf title (make-element d "title"))
            (append-child head title))))
      (when title (set-text-content title v))
      (when (main-document-p d)
        (funcall (host-title-changed (window-host *window*))))))
  (:get "dir" :str (d)
    (let ((root (document-element d))) (or (and root (get-attribute root "dir")) "")))
  (:set "dir" (d (v :str))
    (let ((root (document-element d))) (when root (set-attribute root "dir" v))))
  (:get "body" :node (d) (document-body d))
  (:set "body" (d (v :node))
    (unless (and v (element-p v)
                 (member (element-local-name v) '("body" "frameset") :test #'string=))
      (hierarchy-error "The new body is not a body or frameset element"))
    (let ((old (document-body d)) (root (document-element d)))
      (cond ((eq old v))
            (old (dom-replace (node-parent old) v old))
            (root (dom-insert root v nil))
            (t (hierarchy-error)))))
  (:get "head" :node (d) (document-head d))
  (:get "images" :any (d) (named-collection d :images))
  (:get "embeds" :any (d) (named-collection d :embeds))
  (:get "plugins" :any (d) (named-collection d :embeds))
  (:get "links" :any (d) (named-collection d :links))
  (:get "forms" :any (d) (named-collection d :forms))
  (:get "scripts" :any (d) (named-collection d :scripts))
  (:get "anchors" :any (d) (named-collection d :anchors))
  (:method "getElementsByName" :any (d (name :str))
    (static-node-list
     (find-elements d (lambda (e) (equal (get-attribute e "name") name)))))
  (:get "currentScript" :node (d)
    (and (main-document-p d) (window-current-script *window*)))
  (:method "open" :any (d &rest arguments)
    (if (>= (length arguments) 3)
        ;; open(url, name, features): window.open
        (let ((w (document-window d)))
          (if w
              (call-function (property (window-js w) "open") (window-js w)
                             (first arguments) (second arguments) (third arguments))
              (dom-throw "InvalidAccessError" "The document has no window")))
        (progn (document-open d) %this)))
  (:method "close" :void (d) (document-close d))
  (:method "write" :void (d &rest strings) (document-write d strings nil))
  (:method "writeln" :void (d &rest strings) (document-write d strings t))
  (:method "hasFocus" :bool (d)
    (let ((w (document-window d)))
      (or (null w) (window-inside-p (focused-window w) w))))
  (:get "designMode" :str (d) "off")
  (:set "designMode" (d v) nil)
  (:method "execCommand" :bool (d (command :lstr) &optional show value)
    (progn show
           (exec-command d command
                         (if (or (null value) (eq value :undefined)) "" (str value)))))
  (:method "queryCommandSupported" :bool (d) nil)
  (:method "queryCommandEnabled" :bool (d) nil)
  (:get "activeElement" :node (d)
    (let ((w (document-window d)))
      (if w (window-active-element w) (document-body d))))
  (:get "hidden" :bool (d) nil)
  (:get "visibilityState" :str (d) "visible")
  (:get "webkitHidden" :bool (d) nil)
  (:get "webkitVisibilityState" :str (d) "visible")
  (:get "fullscreenElement" :any (d) :null)
  (:get "fullscreenEnabled" :bool (d) nil)
  (:get "pictureInPictureElement" :any (d) :null)
  (:get "pointerLockElement" :any (d) :null)
  (:get "scrollingElement" :node (d) (document-element d))
  (:get "styleSheets" :any (d) (document-style-sheets d))
  (:get "adoptedStyleSheets" :any (d)
    (or (getf (node-plist d) :adopted-sheets)
        (setf (getf (node-plist d) :adopted-sheets) (js-list '()))))
  (:set "adoptedStyleSheets" (d v)
    (setf (getf (node-plist d) :adopted-sheets) v)
    (adopted-sheets-changed d))
  (:method "elementFromPoint" :node (d (x :num) (y :num)) (element-from-point d x y))
  (:method "elementsFromPoint" :any (d (x :num) (y :num)) (elements-from-point d x y))
  (:method "exitFullscreen" :any (d) (resolved-promise))
  (:method "hasStorageAccess" :any (d) (resolved-promise t))
  (:method "requestStorageAccess" :any (d) (resolved-promise)))

(defun hit-element (document x y)
  "The element at viewport point X Y of the page of DOCUMENT, as the boxes
have it (it may be inside a shadow tree): NIL outside the viewport, the root
element where no box is hit (the canvas)."
  (unless (and (finite x) (finite y))
    (js-type-error "elementFromPoint: the coordinate is non-finite"))
  (let ((host (node-host document)))
    (multiple-value-bind (width height) (funcall (host-viewport-size host))
      (unless (or (minusp x) (minusp y) (>= x width) (>= y height))
        (funcall (host-flush-layout host))
        (let ((node (funcall (host-hit-test host) x y)))
          (loop while (and node (not (element-p node)))
                do (setf node (shadow-including-parent node)))
          (or node (document-element document)))))))

(defun shadow-including-parent (node)
  "The parent of NODE, or the host when NODE is a shadow root."
  (or (node-parent node)
      (and (document-fragment-p node) (document-fragment-host node))))

(defun element-from-point (root x y)
  "elementFromPoint of ROOT (a document or a shadow root): the element at X Y
retargeted against ROOT, so that a shadow tree shows as its host (DOM)."
  (let ((e (hit-element (if (document-p root) root (node-document root)) x y)))
    (and e (retarget e root))))

(defun elements-from-point (root x y)
  "elementsFromPoint of ROOT: the element at X Y and its ancestors (going on
from shadow roots to their hosts), each retargeted against ROOT, once each."
  (let ((e (hit-element (if (document-p root) root (node-document root)) x y))
        (list '()))
    (loop while e
          do (when (element-p e)
               (let ((r (retarget e root)))
                 (unless (member r list) (push r list))))
             (setf e (shadow-including-parent e)))
    (js-list (mapcar #'wrap (nreverse list)))))

(definterface "HTMLDocument" (:parent "Document" :type document))
(definterface "XMLDocument" (:parent "Document" :type document))

(definterface "DOMImplementation" (:type document)
  (:method "createHTMLDocument" :node (d &optional (title :str?))
    ;; (in the realm of the DOMImplementation: that of its document)
    (build-html-document title (node-window d)))
  (:method "createDocument" :node (d (ns :str?) (qname :lstr) &optional (doctype :node))
    (unless (or doctype (nullish (arg %args 2)))
      (js-type-error "createDocument: the doctype is not a DocumentType"))
    (let* ((namespace (namespace-from-uri ns))
           (new (new-document :xml t :window (node-window d)
                              :content-type (case namespace
                                              (:html "application/xhtml+xml")
                                              (:svg "image/svg+xml")
                                              (t "application/xml")))))
      (when doctype (append-child new doctype))
      (when (plusp (length qname))
        (multiple-value-bind (prefix local) (split-qualified-name namespace qname)
          (append-child new (create-element new local (or namespace :none) prefix))))
      new))
  (:method "createDocumentType" :node (d (name :str) (public :str) (system :str))
    (check-name name :doctype)
    (make-doctype d name public system))
  (:method "hasFeature" :bool (d) t))
