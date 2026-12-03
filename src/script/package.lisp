;;;; Scripting: the bindings between the JavaScript engine (clairn.js) and
;;;; the DOM, the Web APIs of a window, and the loading of scripts.
;;;;
;;;; A WINDOW holds what one page's scripts see: a realm of the engine, the
;;;; document, the event loop and the HOST, a structure of closures through
;;;; which the browser answers what this system cannot know (layout,
;;;; navigation, the network).  Without a browser the defaults of HOST make
;;;; a window that works headlessly, which is what the tests use.
;;;;
;;;; The files:
;;;;   package      this file: WINDOW, HOST
;;;;   binding      DEFINTERFACE (WebIDL-shaped classes), conversions, wrappers
;;;;   events       Event and its subclasses, EventTarget, dispatch
;;;;   node         Node, Document, DocumentFragment, CharacterData, DocumentType
;;;;   element      Element, attributes, DOMTokenList, innerHTML
;;;;   collections  NodeList, HTMLCollection, NamedNodeMap, DOMStringMap
;;;;   html         HTMLElement and the element interfaces, form control state
;;;;   style        CSSStyleDeclaration, getComputedStyle, CSSOM
;;;;   window       the global object: timers, location, history, storage ...
;;;;   observers    MutationObserver, custom elements, shadow DOM
;;;;   net          XMLHttpRequest and fetch (the natives under the prelude)
;;;;   prelude      the parts of the Web APIs that are written in JavaScript
;;;;   loader       running scripts while parsing; the life cycle of a document
;;;;   worker       dedicated workers: a realm of their own on the page's loop
;;;;   interaction  default actions and the events of the user's input

(defpackage :clairn.script
  (:use :cl :clairn.util :clairn.dom)
  (:import-from :clairn.js
                #:make-realm #:with-realm #:evaluate #:evaluate-module
                #:module-loader #:global-object #:realm-hook
                #:js-condition #:js-condition-value #:js-condition-message
                #:js-condition-stack
                #:throw-js-error #:throw-js-value #:catching-js-exceptions
                #:js-string #:lisp-string #:js-number
                #:value-to-string #:value-to-number #:value-to-boolean
                #:type-of-value
                #:call-function #:invoke-method #:construct #:callable-p
                #:property #:has-property-p #:delete-property #:own-property-names
                #:define-property
                #:make-js-object #:object-prototype #:js-object-p
                #:make-js-array #:js-array-to-list #:js-array-to-vector #:js-array-p
                #:make-function #:define-method #:define-accessor
                #:define-host-class #:host-class-prototype #:host-class-constructor
                #:make-host-object #:host-object-p #:host-object-data
                #:step-budget #:interrupt-hook)
  (:export
   ;; windows
   #:window #:window-p #:make-window #:window-document #:window-realm #:window-loop
   #:window-host #:window-errors #:window-url #:*window* #:with-window
   #:window-eval #:window-eval-string #:window-console-hook #:*console-to-stderr* #:*block-popups*
   #:window-data #:destroy-window #:unload-window #:freeze-window #:thaw-window
   ;; service workers (worker.lisp)
   #:service-worker-for-navigation #:service-worker-navigation-response
   #:service-worker-subresource-response
   #:*navigation-controller*
   ;; the top-level browsing contexts (context.lisp)
   #:browsing-context #:make-browsing-context #:browsing-context-p #:attach-context
   #:apply-document-policies
   #:context-name #:context-opener #:context-closed #:context-by-script
   #:element-target #:link-open-flags
   ;; the host interface
   #:host #:make-host #:host-p
   #:host-flush-layout #:host-invalidate #:host-element-rect #:host-element-metric
   #:host-viewport-size #:host-scroll-position #:host-scroll-to #:host-hit-test
   #:host-navigate #:host-history-push #:host-history-go #:host-history-length #:host-frame-history #:host-frame-entry #:host-history-go-to #:traverse-frame #:frame-path #:frame-at-path #:restore-frame-entries
   ;; the Navigation API (navigation.lisp)
   #:make-nav-history #:*navigation-load* #:navigation-init #:window-nav-entry #:window-nav-history
   #:navigation-traverse #:navigation-traverse-away #:navigation-restored #:navigation-prune-forward
   #:host-alert #:host-confirm #:host-prompt
   #:host-fetch #:host-load-image #:host-resolve-url #:host-get-cookies #:host-set-cookie
   #:host-title-changed #:host-inner-text #:host-style-engine #:host-animation-frame #:host-frame-host #:host-frame-removed #:host-frame-response #:host-window-created #:*load-frames* #:frame-window #:host-user-agent #:host-device-pixel-ratio
   #:host-image-for-url #:host-image-url #:element-canvas-image #:element-video-image
   ;; loading
   #:make-scripting-parser #:run-document-scripts #:finish-document-load
   #:execute-script-text #:run-javascript-url #:load-document-with-scripts #:save-form-state
   #:restore-form-state
   #:user-choose-files #:user-drop-files #:user-drop-text #:user-drag-outside-over
   #:user-drag-outside-leave #:file-paths #:user-draggable-at #:user-element-drag-start
   #:user-drag-image
   ;; events of the user
   #:dispatch-mouse-event #:dispatch-key-event #:dispatch-simple-event #:user-click
   #:user-mouse-down #:user-mouse-up #:user-wheel #:user-select-at #:user-select-to #:user-select-none
   #:user-point-in-selection-p #:user-drag-start #:user-drag-over #:user-drop
   #:char-offset-units
   #:user-select-all #:selection-node-span #:selection-text-spans #:selection-intersects-p #:selection-intersection-test #:selection-string #:take-selection-dirty
   #:has-selection-p #:editable-caret #:user-select-in-editing-host #:user-clipboard-key #:user-control-select-at #:user-control-select-to
   #:text-control-p
   #:user-compose #:user-commit-composition #:user-cancel-composition #:user-finish-composition
   #:composing-p #:composition-spans
   #:user-type-text #:user-key #:focus-element #:focused-element #:blur-focused #:focus-fragment-target #:focus-start
   #:user-drag-cancel #:user-point-in-control-selection-p #:focused-window #:user-focus-window #:window-parent-window #:window-frame-element
   #:notify-scroll #:note-element-scroll #:hold-scrollend #:release-scrollend #:smooth-scroll-to #:smooth-behavior-p #:notify-resize #:notify-popstate #:notify-layout-done #:queue-content-visibility-events
   #:manual-scroll-restoration-p
   #:set-hover-target #:take-hover-stale #:run-animation-frames #:dispatch-animation-events #:window-time-origin
   #:open-select #:close-select #:select-option-labels #:choose-select-option
   ;; state of form controls
   #:control-value #:control-checked-p #:select-selected-option
   #:form-control-display-text
   ;; listeners of Lisp
   #:add-lisp-listener #:remove-lisp-listener #:event-property #:event-prevent-default
   #:event-stop-propagation #:event-p #:event-type #:event-target #:event-current-target
   #:dom-call #:dom-property #:set-dom-property
   ;; style sheets
   #:element-stylesheet #:document-adopted-stylesheets))

(in-package :clairn.script)

;;; ---- the host interface

(defun no-rect (element) (declare (ignore element)) (values 0d0 0d0 0d0 0d0))

(defstruct host
  "What the browser supplies.  Every slot is a function; the defaults do
nothing, so that a window works without a browser."
  ;; layout must be up to date now (called before a layout-dependent answer)
  (flush-layout (lambda ()))
  ;; (): the style sheets of the document that are to be loaded are loaded
  ;; now (a parser-inserted classic script waits for them)
  (load-style-sheets (lambda ()))
  ;; (kind node &optional detail old): the page changed.  KIND: :tree (NODE:
  ;; the parent, DETAIL: the child inserted or removed, when known) :style
  ;; :text :sheets :state :control :viewport :scroll, and :attribute
  ;; (DETAIL: its name, OLD: the value before)
  (invalidate (lambda (kind node &optional detail old) (declare (ignore kind node detail old))))
  ;; (element) -> x y width height of the border box, in page coordinates
  ;; (the viewport position plus the scroll: a box inside a fixed box
  ;; moves down with the scroll)
  (element-rect #'no-rect)
  ;; (element kind) -> a number.  KIND: :client-width :client-height
  ;; :client-top :client-left :scroll-width :scroll-height :offset-parent;
  ;; :fixed -> true when the element is inside a fixed box (it stays in
  ;; the viewport); :content-offset -> (x y), the content box of an iframe
  ;; from its border box (where its viewport is)
  (element-metric (lambda (element kind) (declare (ignore element)) (if (eq kind :fixed) nil 0)))
  (viewport-size (lambda () (values 1280 720)))
  (scroll-position (lambda () (values 0 0)))
  (scroll-to (lambda (x y) (declare (ignore x y))))
  ;; (element &optional block inline): scroll ELEMENT into view (the
  ;; scroll containers around it, then the page).  BLOCK and INLINE: as
  ;; scrollIntoView() aligns it (:start :end :center :nearest), or
  ;; :if-needed (the default) as focusing does: only as far as needed.
  ;; BEHAVIOR: :instant (the default), :smooth, or :auto (as the
  ;; scroll-behavior of each scroll container; SMOOTH-SCROLL-TO)
  (reveal (lambda (element &optional block inline behavior)
            (declare (ignore element block inline behavior))))
  (hit-test (lambda (x y) (declare (ignore x y)) nil))
  ;; (element) -> a list of (x y width height), page coordinates: the
  ;; border boxes of ELEMENT (an inline box: one for each line), or NIL
  ;; when the host does not know them (the ELEMENT-RECT then)
  (element-rects (lambda (element) (declare (ignore element)) nil))
  ;; (element) -> (x y width height): getBBox() of the SVG ELEMENT, in its
  ;; user space; NIL when the host does not know it
  (svg-bbox (lambda (element) (declare (ignore element)) nil))
  ;; (text-node from to) -> a list of (x y width height), page coordinates:
  ;; the characters FROM to TO of the text, one for each line they are on
  ;; (FROM = TO: the caret there, no width)
  (text-rects (lambda (node from to) (declare (ignore node from to)) nil))
  ;; (element from to) -> a list of (x y width height), page coordinates:
  ;; the characters FROM to TO of the value that the text control ELEMENT
  ;; shows, one for each row they are on (FROM = TO: the caret there, no
  ;; width); NIL when it shows no text
  (control-text-rects (lambda (element from to) (declare (ignore element from to)) nil))
  ;; (x y), viewport coordinates -> the text node and the character
  ;; offset nearest to the point, or NIL
  (caret-position (lambda (x y) (declare (ignore x y)) nil))
  ;; (element index direction goal-x) -> Up or Down (DIRECTION :up,
  ;; :down) in the text control ELEMENT from its caret at INDEX, by the
  ;; lines as drawn: the index, the x it went by (GOAL-X, else the caret's;
  ;; the next move keeps it) and true when the caret belongs to the end of
  ;; that line (it wraps there).  NIL when the host does not know them
  ;; (the caret then moves by the lines of the text)
  (vertical-caret (lambda (element index direction goal-x)
                    (declare (ignore element index direction goal-x))
                    nil))
  ;; (element index direction) -> Home or End (DIRECTION :home, :end) in
  ;; the text control ELEMENT from its caret at INDEX: the start or the end
  ;; of its line as drawn, and true when the caret belongs to the end of
  ;; that line (it wraps there).  NIL when the host does not know them
  (row-edge-caret (lambda (element index direction)
                    (declare (ignore element index direction))
                    nil))
  ;; (host node offset upstream direction goal-x) -> Up or Down in the
  ;; editing host HOST from the caret at OFFSET in NODE (a text node, or an
  ;; element without content and 0 before it, 1 after it; UPSTREAM: it is
  ;; drawn at the end of its line), by the lines as drawn: the node and
  ;; the offset (:start or :end from the first or the last line), the x it
  ;; went by and true when the caret belongs to the end of that line.  NIL
  ;; when the host does not know them
  (editable-vertical-caret (lambda (host node offset upstream direction goal-x)
                             (declare (ignore host node offset upstream direction goal-x))
                             nil))
  ;; (host node offset upstream direction) -> Home or End (DIRECTION
  ;; :home, :end) in the editing host HOST: the start or the end of the
  ;; line as drawn of the caret, the node, the offset and true when the
  ;; caret belongs to the end of that line.  NIL when the host does not
  ;; know them
  (editable-row-edge (lambda (host node offset upstream direction)
                       (declare (ignore host node offset upstream direction))
                       nil))
  ;; (url-string &key replace method body content-type download) : go to
  ;; another page; DOWNLOAD (the download attribute of a link): save the
  ;; file instead
  (navigate (lambda (url &key replace method body content-type download)
              (declare (ignore url replace method body content-type download))))
  ;; (url-string replace) : pushState / replaceState changed the URL
  ;; (url-string replace state) : pushState / replaceState / a fragment changed the URL
  (history-push (lambda (url replace state) (declare (ignore url replace state))))
  (history-go (lambda (delta) (declare (ignore delta))))
  ;; (nav-entry) -> true when the session history goes to the entry
  ;; NAV-ENTRY (navigation.traverseTo()); NIL: by its distance (HISTORY-GO)
  (history-go-to nil)
  (history-length (lambda () 1))
  ;; (iframe-element url-string replace state key old-url old-state old-key) :
  ;; a frame (of any depth) pushed or replaced an entry of the joint session
  ;; history: pushState, a fragment, a navigation to another document.  KEY
  ;; names the document of the entry (FRAME-DOCUMENT-KEY); the OLD- ones are
  ;; the frame's entry before (TRAVERSE-FRAME takes them back)
  ;; NEW-NAV and OLD-NAV: the NAV-ENTRY of the frame's entry and the one before
  (frame-history (lambda (element url replace state key old-url old-state old-key
                          &optional new-nav old-nav)
                   (declare (ignore element url replace state key old-url old-state old-key
                                    new-nav old-nav))))
  ;; (path) -> (url-string state key) or NIL: the entry of the session
  ;; history that the frame at PATH (FRAME-PATH) goes to as it is made
  ;; again, while the page or a frame loads the document of an entry
  ;; (HTML: the document state of the entry has the frames' entries)
  (frame-entry (lambda (path) (declare (ignore path)) nil))
  (alert (lambda (message) (declare (ignore message))))
  (confirm (lambda (message) (declare (ignore message)) t))
  (prompt (lambda (message default) (declare (ignore message)) default))
  ;; (url-string &key method headers body cache) -> status, status-text, headers
  ;; (alist), body (octets), final URL string; or NIL when the network fails.
  ;; Runs away from the main flow: it must not touch the page.
  (fetch (lambda (url &rest keys) (apply 'default-fetch url keys)))
  ;; (element callback): load the image that the img ELEMENT shows (its
  ;; src, srcset, <picture>), away from the main flow when it can; then
  ;; call CALLBACK in the main flow with the URL string and the natural
  ;; width and height, NIL and NIL when it could not be fetched or decoded
  (load-image (lambda (element callback) (default-load-image element callback)))
  ;; (element) -> the URL string of the image that the img ELEMENT would
  ;; load now (its srcset candidate for the viewport and devicePixelRatio)
  ;; and its density (image px per CSS px), or NIL when that is not known
  (image-url (lambda (element) (declare (ignore element)) nil))
  ;; (url-string) -> the decoded image (a clairn.platform:image) of a URL
  ;; that LOAD-IMAGE loaded, or NIL (drawImage needs its pixels)
  (image-for-url (lambda (url) (declare (ignore url)) nil))
  (get-cookies (lambda () ""))
  (set-cookie (lambda (string) (declare (ignore string))))
  (title-changed (lambda ()))
  ;; (element) -> the rendered text, or NIL when the host has no layout
  (inner-text (lambda (element) (declare (ignore element)) nil))
  ;; (iframe-element document) -> a HOST for the window of the frame whose
  ;; document DOCUMENT is being loaded, or NIL (the window then has a host
  ;; without layout)
  (frame-host (lambda (element document) (declare (ignore element document)) nil))
  ;; (iframe-element): the frame is removed and its window has gone: the
  ;; host lets go of what it kept for it in the element (a script may keep
  ;; the element)
  (frame-removed (lambda (element) (declare (ignore element))))
  ;; (status headers body final-url-string) -> how an iframe shows the
  ;; response to its navigation: :DOCUMENT and the HTML text of the
  ;; document to show; :DOWNLOAD when the response is a file, which the
  ;; host saved (the frame keeps its document, and fires no load); NIL when
  ;; the frame shows nothing (an empty document)
  (frame-response (lambda (status headers body final)
                    (declare (ignore status final))
                    (default-frame-response headers body)))
  ;; (window): the window that uses this host was made
  (window-created (lambda (window) (declare (ignore window))))
  ;; () -> the clairn.css style engine of the page, with styles up to date
  ;; after FLUSH-LAYOUT; NIL: the window keeps a style engine of its own
  (style-engine (lambda () nil))
  ;; (): a frame is about to run its requestAnimationFrame callbacks: bring
  ;; the animations up to now first (their styles, their events), as the
  ;; rendering update does before the callbacks
  (animation-frame (lambda ()))
  ;; Chrome's tokens, for the feature detection of scripts and of servers,
  ;; and who we really are (Wikimedia refuses a browser-like User-Agent
  ;; without a contact from a client that does not look like the browser)
  (user-agent "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36 Clairn/0.1 (+https://github.com/cxxxr/clairn)")
  ;; NIL: clairn.css:*device-pixel-ratio* (the zoom of the page)
  (device-pixel-ratio nil))

;;; ---- windows

(defvar *dom-version* 0
  "Counts the mutations of the DOM in all windows.  A live collection is
recomputed when it changed: a script may read the collections of the nodes
of another window (a frame), whose mutations that window counts.")

(defstruct (window (:constructor %make-window))
  realm
  document
  loop
  (host (make-host))
  (js nil)                   ; the global object
  (classes (make-hash-table :test 'equal))      ; interface name -> host class
  (tag-classes (make-hash-table :test 'eq))     ; local name -> host class
  (listeners '())            ; the window as an event target
  (helpers nil)              ; the object of JavaScript helpers the prelude returns
  (depth 0)                  ; entries into JavaScript that are active
  (version 0)                ; counts the mutations of the DOM
  (errors '())               ; messages of uncaught exceptions, newest first
  (console-hook nil)         ; (lambda (level text)), or NIL: stderr
  (data (make-hash-table :test 'eq))            ; for the other files
  (url nil)                  ; the URL of the document (a clairn.url:url)
  (parser nil)               ; the parser, while the document is parsed
  (ready-state "loading")
  (current-script nil)
  (focus nil)                ; the focused element
  (start-time 0)
  (deadline nil)             ; time (ms) after which the running script is stopped
  (closed nil))

(defvar *window* nil "The window whose scripts run.")

(defvar *console-to-stderr* t
  "When true, console messages and uncaught exceptions are written to *ERROR-OUTPUT*.")

(defmacro wdata (key &optional (window '*window*))
  `(gethash ,key (window-data ,window)))

(defun live-ranges-home (window)
  "The window that keeps the live ranges of WINDOW: the top of its frames, so
that a range made by one frame follows the changes another frame makes to
the same nodes."
  (loop for parent = (gethash :parent-window (window-data window))
        while parent do (setf window parent))
  window)

(defmacro live-ranges (&optional (window '*window*))
  "The live ranges (range.lisp) that the mutations seen by WINDOW adjust."
  `(wdata :live-ranges (live-ranges-home ,window)))

(defmethod print-object ((w window) stream)
  (print-unreadable-object (w stream :type t :identity t)))
