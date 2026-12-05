;;;; Element: attributes, selectors, innerHTML and the geometry that comes
;;;; from layout (through the host).

(defpackage :clairn/script/element
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host #:host-element-metric #:host-element-rect
                #:host-element-rects #:host-flush-layout #:host-reveal #:host-scroll-position
                #:host-scroll-to #:wdata #:window #:window-document #:window-host)
  (:import-from :clairn/script/binding #:arg #:call-helper #:definterface #:dict-bool #:dict-get
                #:dom-throw #:jnum #:js-entry #:js-list #:js-type-error #:node-window
                #:resolved-promise #:str #:target #:unwrap #:wclass #:with-window #:wrap)
  (:import-from :clairn/script/events #:fire-event #:node-host #:now-ms)
  (:import-from :clairn/script/node #:check-name #:copy-clonable-shadows #:dom-clone #:dom-insert
                #:dom-replace #:element-from-point #:element-node-name #:elements-from-point
                #:in-main-document-p #:invalidate #:make-attr-wrapper #:namespace-from-uri
                #:namespace-uri #:node-owner #:parse-selector #:split-qualified-name #:u32
                #:with-mutation-batch)
  (:import-from :clairn/script/collections #:attach-attr-node #:attr-lookup-name
                #:attr-qualified-name #:attr-ref-attr #:attr-ref-p #:detach-attr
                #:element-token-list #:find-attr-ns)
  (:import-from :clairn/dom #:append-child #:attr #:attr-name #:attr-value #:connected-p
                #:document-body #:document-element #:document-fragment #:document-fragment-host
                #:document-fragment-p #:document-p #:element #:element-attributes #:element-box
                #:element-local-name #:element-namespace #:element-p #:element-prefix
                #:element-style #:element-template-content #:find-attr #:get-attribute #:inner-html
                #:insert-before #:make-document-fragment #:make-element #:make-text #:next-in-tree
                #:node #:node-document #:node-first-child #:node-next-sibling #:node-parent
                #:node-plist #:outer-html #:remove-all-children #:remove-attribute #:remove-child
                #:set-attribute)
  (:import-from :clairn/js #:js-array-to-list #:js-object-p #:js-string #:lisp-string
                #:make-host-object #:property #:value-to-boolean)
  (:import-from :clairn/css)
  (:import-from :clairn/css/syntax)
  (:import-from :clairn/html)
  (:export #:element-client-rect #:element-scroll #:element-set-attribute #:fire-scroll-events
           #:flush-layout #:fragment-from-markup #:hold-scrollend #:make-dom-rect #:metric
           #:note-element-scroll #:release-scrollend #:round-px #:scroll-behavior-option
           #:scroll-viewport #:smooth-behavior-p #:smooth-scroll-to #:viewport-rects)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; style.lisp, context.lisp, window.lisp, interaction.lisp (which import them from here).
  (:export #:focused-element #:queue-task #:release-pointer-capture #:request-rendering-update
           #:retarget-to-root #:schedule-lazy-image-check #:scroll-arguments #:scroll-position
           #:set-window-timer #:top-window #:viewport-size #:window-scroll-to))
(in-package :clairn/script/element)

;;; ---- markup

(defun fragment-from-markup (context markup)
  "Parse MARKUP as the children of the element CONTEXT: a document fragment."
  (clairn/html:parse-html-fragment markup context :scripting t))

(defun set-inner-html (node markup)
  (with-mutation-batch ((or (and (element-p node) (element-template-content node)) node))
    (set-inner-html-1 node markup)))

(defun set-inner-html-1 (node markup)
  (let ((context (cond ((element-p node) node)
                        ((and (document-fragment-p node) (document-fragment-host node)))
                        (t (make-element (node-owner node) "body"))))
         (target (or (and (element-p node) (element-template-content node)) node)))
    (cond
      ((and (zerop (length markup)))
       (remove-all-children target))
      ((and (not (find #\< markup)) (not (find #\& markup))
            (element-p node) (eq (element-namespace node) :html)
            (not (member (element-local-name node)
                         '("textarea" "pre" "listing" "script" "style" "title" "select"
                           "table" "tbody" "thead" "tfoot" "tr" "colgroup" "frameset" "html"
                           "head" "template" "noscript" "xmp" "iframe" "noembed" "noframes"
                           "plaintext")
                         :test #'string=))
            (not (find (code-char 0) markup)) (not (find #\Return markup)))
       ;; plain text: no parser needed
       (remove-all-children target)
       (append-child target (make-text (node-owner node) markup)))
      (t
       (let ((fragment (fragment-from-markup context markup)))
         (remove-all-children target)
         (insert-before target fragment nil))))))

(defun get-inner-html (node)
  (inner-html node))

(defun insert-adjacent (element position node)
  "Insert NODE at POSITION (beforebegin ...) relative to ELEMENT; NIL when it cannot be."
  (let ((position (ascii-downcase position)))
    (cond ((string= position "beforebegin")
           (and (node-parent element) (dom-insert (node-parent element) node element)))
          ((string= position "afterbegin")
           (dom-insert element node (node-first-child element)))
          ((string= position "beforeend") (dom-insert element node nil))
          ((string= position "afterend")
           (and (node-parent element)
                (dom-insert (node-parent element) node (node-next-sibling element))))
          (t (dom-throw "SyntaxError" "'~A' is not a valid position" position)))))

;;; ---- geometry

(defun flush-layout (&optional node)
  "Bring the layout up to date: that of the window that shows NODE (NODE-HOST)."
  (funcall (host-flush-layout (if node (node-host node) (window-host *window*)))))

(defun element-client-rect (element)
  "x y width height of ELEMENT's border box relative to the viewport."
  (let ((host (node-host element)))
    (funcall (host-flush-layout host))
    (multiple-value-bind (x y w h) (funcall (host-element-rect host) element)
      (multiple-value-bind (sx sy) (funcall (host-scroll-position host))
        (values (- x sx) (- y sy) w h)))))

(defun viewport-rects (page-rects &optional (host (window-host *window*)))
  "PAGE-RECTS, a list of (x y w h) in page coordinates, relative to the
viewport (that of HOST)."
  (multiple-value-bind (sx sy) (funcall (host-scroll-position host))
    (mapcar (lambda (r) (list (- (first r) sx) (- (second r) sy) (third r) (fourth r)))
            page-rects)))

(defun element-client-rects (element)
  "The rectangles (x y w h) relative to the viewport of ELEMENT's border
boxes, as getClientRects() gives them: an inline box has one for each
line.  NIL when it has no box."
  (let ((host (node-host element)))
    (funcall (host-flush-layout host))
    (let ((rects (funcall (host-element-rects host) element)))
      (if rects
          (viewport-rects rects host)
          (multiple-value-bind (x y w h) (element-client-rect element)
            (if (and (zerop w) (zerop h) (null (element-box element)))
                '()
                (list (list x y w h))))))))

(defun make-dom-rect (x y w h)
  (call-helper "makeRect" (jnum x) (jnum y) (jnum w) (jnum h)))

(defun metric (element kind)
  ;; (by the host of the window that shows the element: that of a frame
  ;; for an element of the frame's document read from its parent)
  (let ((host (node-host element)))
    (funcall (host-flush-layout host))
    (funcall (host-element-metric host) element kind)))

(defun element-scroll (element)
  "How far the content of ELEMENT is scrolled: (x . y) in px (the layout
keeps it there, and the user's scrolling changes it)."
  (or (getf (node-plist element) :scroll) (cons 0d0 0d0)))

(defun element-scroll-limits (element)
  "How far the content of the scroll container ELEMENT goes: the largest
scrollLeft and scrollTop, and the smallest scrollLeft (negative in
vertical-rl or rtl, scrolled from the right: then the largest is 0) and
scrollTop (negative when it is vertical and scrolled from the bottom); NIL
for an element whose overflow is visible."
  (flush-layout element)
  (let ((style (element-style element)))
    (when (and style
               (not (and (eq (svref style clairn/css:+overflow-x+) :visible)
                         (eq (svref style clairn/css:+overflow-y+) :visible))))
      (let* ((across (max 0 (- (metric element :scroll-width) (metric element :client-width))))
             (down (max 0 (- (metric element :scroll-height) (metric element :client-height))))
             (mode (svref style clairn/css:+writing-mode+))
             (direction (svref style clairn/css:+direction+))
             (from-right (clairn/css:scrolls-from-the-right-p mode direction))
             (from-bottom (clairn/css:scrolls-from-the-bottom-p mode direction)))
        (values (if from-right 0 across) (if from-bottom 0 down)
                (if from-right (- across) 0) (if from-bottom (- down) 0))))))

(defun set-element-scroll (element x y)
  "element.scrollTop = ... : as far as the content goes; nothing for an
element whose overflow is visible."
  (multiple-value-bind (max-x max-y min-x min-y) (element-scroll-limits element)
    (when max-x
      (flet ((clamp (v most &optional (least 0))
               (let ((v (if (realp v) v 0)))
                 (coerce (max least (min (round v) most)) 'double-float))))
        (let ((new (cons (clamp x max-x min-x) (clamp y max-y min-y))))
          (unless (equal new (element-scroll element))
            (setf (getf (node-plist element) :scroll) new)
            (invalidate :scroll element)
            (note-element-scroll element)))))))

(defun note-element-scroll (element &optional (window *window*))
  "ELEMENT (a scroll container, or the document of WINDOW for its viewport)
was scrolled: as Chrome, a scroll event and then a scrollend event go to
it later, once however many times it was scrolled before that (those at
the document bubble to the window).  As Chrome, the next frame fires
them (the scroll steps of UPDATE-THE-RENDERING): the page's first, then
those of its frames in tree order, each in the order they were scrolled."
  (when window
    (schedule-lazy-image-check window)
    (setf (wdata :hover-stale (top-window window)) t)
    (unless (member element (wdata :scrolled-elements window))
      (push element (wdata :scrolled-elements window))
      (request-rendering-update window))))

(defun fire-scroll-events (window)
  "The scroll and scrollend events of the targets scrolled in WINDOW (NOTE-ELEMENT-SCROLL)."
  (let ((targets (reverse (wdata :scrolled-elements window))))
    (when targets
      (setf (wdata :scrolled-elements window) nil)
      (with-window (window)
        (dolist (e targets)
          (let ((bubbles (document-p e)))
            (fire-event e "scroll" :bubbles bubbles)
            ;; (a smooth scroll that goes on ends later)
            (unless (or (smooth-scroll-of (if bubbles :viewport e))
                        (member (if bubbles :viewport e) (wdata :held-scrollends window)))
              (fire-event e "scrollend" :bubbles bubbles))))
        (when (some #'document-p targets)
          (js-entry (call-helper "layoutChanged")))))))

;;; The browser scrolls smoothly for the user too (the keys, the wheel):
;;; its scroll events come each frame, and the scrollend only after the last.

(defun hold-scrollend (window target)
  "The browser scrolls TARGET (:viewport, or a scroll container) of WINDOW
in steps: no scrollend until RELEASE-SCROLLEND."
  (pushnew target (wdata :held-scrollends window)))

(defun release-scrollend (window target fire)
  "The steps of HOLD-SCROLLEND ended.  FIRE: it scrolled, but not in the
last step (whose scroll event brings the scrollend), so a scrollend goes to
it now, unless a scroll event for it is still to come."
  (setf (wdata :held-scrollends window) (remove target (wdata :held-scrollends window)))
  (let ((*window* window))
    (when (and fire
               (not (member (if (eq target :viewport) (window-document window) target)
                            (wdata :scrolled-elements window))))
      (queue-task (lambda ()
                    (if (eq target :viewport)
                        (fire-event (window-document *window*) "scrollend" :bubbles t)
                        (fire-event target "scrollend")))))))

;;; ---- smooth scrolling

;;; As Chrome: behavior: "smooth" (or scroll-behavior: smooth on the scroll
;;; container, the root element for the page, when behavior is "auto")
;;; scrolls in the frames after the call, along cubic-bezier(0.4, 0, 0, 1),
;;; in sqrt(distance) / 60 s, at most 1.48 s (measured in Chrome).  Each
;;; frame scrolls (a scroll event); a scrollend event follows the last.  An
;;; instant scroll of the same box, or the user's, stops it.

(defstruct (smooth-scroll (:conc-name smooth-))
  target                                ; :viewport or a scroll container
  from-x from-y to-x to-y start duration
  x y                                   ; where the last frame put it
  (moved nil))

(defun scroll-behavior-option (options)
  "The behavior member of the scroll options OPTIONS: :smooth, :instant or :auto."
  (let ((value (if (js-object-p options) (property options "behavior") :undefined)))
    (if (eq value :undefined)
        :auto
        (let ((name (str value)))
          (cond ((string= name "smooth") :smooth)
                ((string= name "instant") :instant)
                (t :auto))))))

(defun smooth-behavior-p (behavior element &optional (flush t))
  "Whether a scroll of ELEMENT (the root element for the page) with
BEHAVIOR (:smooth :instant :auto) is smooth: for :auto, as its
scroll-behavior (FLUSH: the styles are brought up to date first)."
  (case behavior
    (:smooth t)
    (:instant nil)
    (t (when flush (flush-layout element))
       (let ((style (and element (element-style element))))
         (and style (eq (svref style clairn/css:+scroll-behavior+) :smooth))))))

(defun smooth-scroll-of (target &optional (window *window*))
  (find target (wdata :smooth-scrolls window) :key #'smooth-target))

(defun cancel-smooth-scroll (target &optional (window *window*))
  (setf (wdata :smooth-scrolls window)
        (remove target (wdata :smooth-scrolls window) :key #'smooth-target)))

(defun scroll-target-position (target)
  (if (eq target :viewport)
      (scroll-position)
      (let ((s (element-scroll target))) (values (car s) (cdr s)))))

(defun put-scroll-target (target x y)
  (if (eq target :viewport)
      (funcall (host-scroll-to (window-host *window*)) x y)
      (set-element-scroll target x y)))

(defun scroll-ease (p)
  "cubic-bezier(0.4, 0, 0, 1) at P (0 to 1)."
  (let ((lo 0d0) (hi 1d0) (u 0.5d0))
    (dotimes (i 40)
      (setf u (/ (+ lo hi) 2))
      ;; x(u) = 3(1-u)^2 u 0.4 + u^3
      (if (< (+ (* 1.2d0 (- 1 u) (- 1 u) u) (* u u u)) p)
          (setf lo u)
          (setf hi u)))
    ;; y(u) = 3(1-u) u^2 + u^3
    (+ (* 3 (- 1 u) u u) (* u u u))))

(defun schedule-smooth-scroll-frame (window)
  (unless (wdata :smooth-scroll-frame window)
    (setf (wdata :smooth-scroll-frame window) t)
    (set-window-timer #'smooth-scroll-frame 16 nil window)))

(defun smooth-scroll-to (window target x y)
  "Scroll TARGET (:viewport, or a scroll container) of WINDOW smoothly to
X, Y (as far as it goes)."
  (let ((*window* window))
    (multiple-value-bind (max-x max-y min-x min-y)
        (if (eq target :viewport)
            (let ((root (document-element (window-document window))))
              (multiple-value-bind (w h) (viewport-size)
                (if root
                    (let ((across (max 0 (- (metric root :scroll-width) w))))
                      ;; (a vertical-rl or rtl page is scrolled from its
                      ;; right edge)
                      (if (and (element-style root)
                               (multiple-value-call #'clairn/css:scrolls-from-the-right-p
                                 (clairn/css:principal-writing-mode root)))
                          (values 0 (max 0 (- (metric root :scroll-height) h)) (- across) 0)
                          (values across (max 0 (- (metric root :scroll-height) h)) 0 0)))
                    (values 0 0 0 0))))
            (element-scroll-limits target))
      (when max-x
        (cancel-smooth-scroll target)
        (multiple-value-bind (sx sy) (scroll-target-position target)
          (flet ((clamp (v most &optional (least 0))
                   (coerce (max least (min (if (realp v) (round v) 0) most)) 'double-float)))
            (let* ((x (clamp x max-x min-x))
                   (y (clamp y max-y min-y))
                   (distance (max (abs (- x sx)) (abs (- y sy)))))
              (cond ((< distance 1) (put-scroll-target target x y))
                    (t
                     (push (make-smooth-scroll
                            :target target :from-x sx :from-y sy :to-x x :to-y y
                            :start (now-ms) :x sx :y sy
                            :duration (min 1480d0 (/ (* 1000 (sqrt (coerce distance 'double-float)))
                                                     60)))
                           (wdata :smooth-scrolls window))
                     (schedule-smooth-scroll-frame window))))))))))

(defun smooth-scroll-step (s now)
  "Put the smooth scroll S where it is at NOW (ms)."
  (let ((target (smooth-target s)))
    (multiple-value-bind (cx cy) (scroll-target-position target)
      (if (not (and (= cx (smooth-x s)) (= cy (smooth-y s))))
          ;; someone else scrolled it
          (cancel-smooth-scroll target)
          (let* ((p (min 1d0 (/ (- now (smooth-start s)) (smooth-duration s))))
                 (e (scroll-ease p))
                 (done (>= p 1)))
            (flet ((at (from to)
                     (if done to (coerce (round (+ from (* e (- to from)))) 'double-float))))
              (when done (cancel-smooth-scroll target))
              (put-scroll-target target (at (smooth-from-x s) (smooth-to-x s))
                                 (at (smooth-from-y s) (smooth-to-y s)))
              (multiple-value-bind (nx ny) (scroll-target-position target)
                (let ((changed (not (and (= nx cx) (= ny cy)))))
                  (when changed (setf (smooth-moved s) t))
                  (setf (smooth-x s) nx (smooth-y s) ny)
                  ;; (the scrollend of a scroll container or viewport that
                  ;; moved comes with its last scroll: NOTE-ELEMENT-SCROLL)
                  (when (and done (smooth-moved s) (not changed))
                    (queue-task (lambda ()
                                  (if (eq target :viewport)
                                      (fire-event (window-document *window*) "scrollend"
                                                  :bubbles t)
                                      (fire-event target "scrollend")))))))))))))

(defun smooth-scroll-frame ()
  "A frame of the smooth scrolls of the window."
  (let ((window *window*)
        (now (now-ms)))
    (setf (wdata :smooth-scroll-frame window) nil)
    (dolist (s (reverse (wdata :smooth-scrolls window)))
      (smooth-scroll-step s now))
    (when (wdata :smooth-scrolls window)
      (schedule-smooth-scroll-frame window))))

(defun scroll-element (element x y behavior)
  "Scroll the scroll container ELEMENT to X, Y, smoothly as BEHAVIOR and its
scroll-behavior ask."
  (if (smooth-behavior-p behavior element)
      (smooth-scroll-to (node-window element) element x y)
      (progn (cancel-smooth-scroll element (node-window element))
             (set-element-scroll element x y))))

(defun scroll-viewport (x y behavior &optional (window *window*))
  "Scroll the page of WINDOW to X, Y, smoothly as BEHAVIOR and the
scroll-behavior of the root element ask."
  (if (smooth-behavior-p behavior (document-element (window-document window)))
      (smooth-scroll-to window :viewport x y)
      (progn (cancel-smooth-scroll :viewport window)
             (funcall (host-scroll-to (window-host window)) x y))))

(defun element-scroll-to (element x y relative)
  "element.scrollTo(x, y) or scrollTo({left, top, behavior}); RELATIVE: scrollBy."
  (if (eq element (document-element (node-owner element)))
      (window-scroll-to x y relative (node-window element))
      (multiple-value-bind (nx ny) (scroll-arguments x y)
        (let ((old (element-scroll element)))
          (scroll-element element
                          (if nx (if relative (+ (car old) nx) nx) (car old))
                          (if ny (if relative (+ (cdr old) ny) ny) (cdr old))
                          (scroll-behavior-option x))))))

(defun scroll-alignment (value default)
  "The keyword for the block or inline option of scrollIntoView()."
  (let ((name (if (eq value :undefined) "" (lisp-string value))))
    (cond ((string= name "start") :start)
          ((string= name "end") :end)
          ((string= name "center") :center)
          ((string= name "nearest") :nearest)
          (t default))))

(defun round-px (x)
  (if (integerp x) x (values (round x))))

;;; ---- shadow roots

(defun element-shadow-root (element)
  (getf (node-plist element) :shadow-root))

(defun attach-shadow (element mode)
  (let ((root (element-shadow-root element)))
    (when root
      ;; a declarative shadow root (<template shadowrootmode>) of the same
      ;; mode is emptied and returned (the custom element takes it over)
      (unless (and (getf (node-plist root) :declarative)
                   (equal (getf (node-plist root) :shadow-mode) mode))
        (dom-throw "NotSupportedError" "The element already has a shadow root"))
      (loop while (node-first-child root)
            do (remove-child root (node-first-child root)))
      (setf (getf (node-plist root) :declarative) nil)
      (when (in-main-document-p element) (invalidate :tree element))
      (return-from attach-shadow root)))
  (let ((root (make-document-fragment (node-document element))))
    (setf (document-fragment-host root) element
          (getf (node-plist root) :shadow-mode) mode
          (getf (node-plist element) :shadow-root) root)
    (when (in-main-document-p element) (invalidate :tree element))
    root))

(defun copy-clonable-shadows (node copy deep)
  "Clone the clonable shadow roots of NODE (and of its descendants when DEEP)
into COPY, a clone of NODE: the copy gets a shadow root of the same mode
whose children are clones of the shadow root's (DOM Standard, clone a node)."
  (flet ((copy-one (from to)
           (let ((root (and (element-p from) (element-shadow-root from))))
             (when (and root (getf (node-plist root) :clonable)
                        (element-p to) (null (element-shadow-root to)))
               (let ((new (attach-shadow to (getf (node-plist root) :shadow-mode))))
                 (setf (getf (node-plist new) :clonable) t)
                 (loop for child = (node-first-child root) then (node-next-sibling child)
                       while child
                       do (append-child new (dom-clone child t (node-owner to)))))))))
    (copy-one node copy)
    (when (and deep (node-first-child node))
      (let ((a (node-first-child node)) (b (node-first-child copy)))
        (loop while (and a b)
              do (copy-one a b)
                 (setf a (next-in-tree a node)
                       b (next-in-tree b copy)))))))

(definterface "ShadowRoot" (:parent "DocumentFragment" :type document-fragment)
  (:get "mode" :str (r) (getf (node-plist r) :shadow-mode))
  (:get "clonable" :bool (r) (and (getf (node-plist r) :clonable) t))
  (:get "host" :node (r) (document-fragment-host r))
  (:get "innerHTML" :str (r) (get-inner-html r))
  (:set "innerHTML" (r (v :lstr)) (set-inner-html r v))
  (:get "activeElement" :any (r)
    (let ((focus (focused-element *window*)))
      (let ((target (and focus (retarget-to-root focus r))))
        (if target (wrap target) :null))))
  (:get "delegatesFocus" :bool (r) nil)
  (:get "slotAssignment" :str (r) "named")
  (:get "styleSheets" :any (r) (js-list '()))
  (:get "adoptedStyleSheets" :any (r)
    (or (getf (node-plist r) :adopted-sheets)
        (setf (getf (node-plist r) :adopted-sheets) (js-list '()))))
  (:set "adoptedStyleSheets" (r v)
    (setf (getf (node-plist r) :adopted-sheets) v
          ;; what the style engine reads (clairn/css: shadow-root-sheets)
          (getf (node-plist r) :adopted-css-sheets)
          (loop for o in (handler-case (js-array-to-list v) (error () nil))
                for sheet = (unwrap o)
                when (clairn/css/syntax::stylesheet-p sheet) collect sheet))
    (when (in-main-document-p r) (invalidate :sheets nil)))
  (:method "getSelection" :any (r) :null)
  (:method "elementFromPoint" :node (r (x :num) (y :num)) (element-from-point r x y))
  (:method "elementsFromPoint" :any (r (x :num) (y :num)) (elements-from-point r x y)))

;;; ---- Element

(defun element-set-attribute (element name value)
  (check-name name :attribute)
  (set-attribute element (attr-lookup-name element name) value))

(definterface "Element" (:parent "Node" :type element)
  (:get "namespaceURI" :str (e) (namespace-uri (element-namespace e)))
  (:get "prefix" :str (e) (element-prefix e))
  (:get "localName" :str (e) (element-local-name e))
  (:get "tagName" :str (e) (element-node-name e))
  (:get "id" :str (e) (or (get-attribute e "id") ""))
  (:set "id" (e (v :str)) (set-attribute e "id" v))
  (:get "className" :str (e) (or (get-attribute e "class") ""))
  (:set "className" (e (v :str)) (set-attribute e "class" v))
  (:get "classList" :any (e) (element-token-list e "class"))
  (:set "classList" (e (v :str)) (set-attribute e "class" v))
  (:get "part" :any (e) (element-token-list e "part"))
  (:get "slot" :str (e) (or (get-attribute e "slot") ""))
  (:set "slot" (e (v :str)) (set-attribute e "slot" v))
  (:get "role" :str (e) (get-attribute e "role"))
  (:set "role" (e (v :str)) (set-attribute e "role" v))
  (:get "attributes" :any (e)
    (or (getf (node-plist e) :attributes-map)
        (setf (getf (node-plist e) :attributes-map) (make-host-object (wclass "NamedNodeMap") e))))
  (:method "hasAttributes" :bool (e) (element-attributes e))
  (:method "getAttributeNames" :any (e)
    (js-list (mapcar (lambda (a) (js-string (attr-qualified-name a))) (element-attributes e))))
  (:method "getAttribute" :str (e (name :str))
    (get-attribute e (attr-lookup-name e name)))
  (:method "getAttributeNS" :str (e (ns :str?) (local :str))
    (let ((a (find-attr-ns e ns local))) (and a (attr-value a))))
  (:method "setAttribute" :void (e (name :str) (value :str))
    (element-set-attribute e name value))
  (:method "setAttributeNS" :void (e (ns :str?) (qname :str) (value :str))
    (let ((namespace (namespace-from-uri ns)))
      (multiple-value-bind (prefix local) (split-qualified-name namespace qname :attribute)
        (let ((a (find-attr-ns e ns local)))
          (if a
              (set-attribute e (attr-name a) value)
              (set-attribute e (if namespace qname local) value namespace prefix local))))))
  (:method "removeAttribute" :void (e (name :str))
    (remove-attribute e (attr-lookup-name e name)))
  (:method "removeAttributeNS" :void (e (ns :str?) (local :str))
    (let ((a (find-attr-ns e ns local)))
      (when a (remove-attribute e (attr-name a)))))
  (:method "toggleAttribute" :bool (e (name :str) &optional force)
    (check-name name :attribute)
    (let* ((name (attr-lookup-name e name))
           (present (get-attribute e name)))
      (cond (present
             (cond ((or (eq force :undefined) (not (value-to-boolean force)))
                    (remove-attribute e name) nil)
                   (t t)))
            ((or (eq force :undefined) (value-to-boolean force))
             (set-attribute e name "") t)
            (t nil))))
  (:method "hasAttribute" :bool (e (name :str))
    (get-attribute e (attr-lookup-name e name)))
  (:method "hasAttributeNS" :bool (e (ns :str?) (local :str)) (find-attr-ns e ns local))
  (:method "getAttributeNode" :any (e (name :str))
    (let ((a (find-attr e (attr-lookup-name e name))))
      (if a (make-attr-wrapper a e) :null)))
  (:method "getAttributeNodeNS" :any (e (ns :str?) (local :str))
    (let ((a (find-attr-ns e ns local)))
      (if a (make-attr-wrapper a e) :null)))
  (:method "setAttributeNode" :any (e attr) (attach-attr-node e attr))
  (:method "setAttributeNodeNS" :any (e attr) (attach-attr-node e attr))
  (:method "removeAttributeNode" :any (e attr)
    (let ((ref (unwrap attr)))
      (unless (and (attr-ref-p ref) (member (attr-ref-attr ref) (element-attributes e)))
        (dom-throw "NotFoundError" "The attribute is not an attribute of this element"))
      (detach-attr e (attr-ref-attr ref))))
  (:method "attachShadow" :node (e init)
    (let ((root (attach-shadow e (str (dict-get init "mode" "open")))))
      (when (dict-bool init "clonable")
        (setf (getf (node-plist root) :clonable) t))
      root))
  (:get "shadowRoot" :node (e)
    (let ((root (element-shadow-root e)))
      (and root (equal (getf (node-plist root) :shadow-mode) "open") root)))
  (:get "assignedSlot" :any (e) :null)
  (:method "closest" :node (e (selector :str))
    (let ((clairn/css:*scope-element* e))
      (clairn/css:element-closest e (parse-selector selector))))
  (:method "matches" :bool (e (selector :str))
    (let ((clairn/css:*scope-element* e))
      (clairn/css:matches-selector-list-p (parse-selector selector) e)))
  (:method "webkitMatchesSelector" :bool (e (selector :str))
    (let ((clairn/css:*scope-element* e))
      (clairn/css:matches-selector-list-p (parse-selector selector) e)))
  (:method "insertAdjacentElement" :node (e (position :str) (node :node!))
    (unless (element-p node) (js-type-error "The argument is not an Element"))
    (insert-adjacent e position node))
  (:method "insertAdjacentText" :void (e (position :str) (data :str))
    (insert-adjacent e position (make-text (node-document e) data)))
  (:method "insertAdjacentHTML" :void (e (position :str) (markup :str))
    (let* ((position (ascii-downcase position))
           (context (if (member position '("beforebegin" "afterend") :test #'string=)
                        (let ((parent (node-parent e)))
                          (cond ((element-p parent) parent)
                                ((or (null parent) (document-p parent))
                                 (dom-throw "NoModificationAllowedError"
                                            "The element has no parent element"))
                                (t (make-element (node-document e) "body"))))
                        e)))
      (insert-adjacent e position (fragment-from-markup context markup))))
  (:get "innerHTML" :str (e) (get-inner-html e))
  (:set "innerHTML" (e (v :lstr)) (set-inner-html e v))
  (:get "outerHTML" :str (e) (outer-html e))
  (:set "outerHTML" (e (v :lstr))
    (let ((parent (node-parent e)))
      (cond ((null parent))
            ((document-p parent)
             (dom-throw "NoModificationAllowedError" "The parent is a document"))
            (t
             (let ((fragment (fragment-from-markup
                              (if (element-p parent) parent (make-element (node-document e) "body"))
                              v)))
               (dom-replace parent fragment e))))))
  (:method "getHTML" :str (e) (get-inner-html e))
  (:method "setHTMLUnsafe" :void (e (v :str)) (set-inner-html e v))
  ;; -- geometry
  (:method "getBoundingClientRect" :any (e)
    (multiple-value-bind (x y w h) (element-client-rect e)
      (make-dom-rect x y w h)))
  (:method "getClientRects" :any (e)
    (js-list (mapcar (lambda (r) (apply #'make-dom-rect r)) (element-client-rects e))))
  (:method "checkVisibility" :bool (e)
    (flush-layout e)
    (element-box e))
  (:method "scrollIntoView" :void (e &optional arg)
    ;; (true or {block: "start", inline: "nearest"} by default; false: the end)
    (multiple-value-bind (block inline)
        (cond ((js-object-p arg)
               (values (scroll-alignment (property arg "block") :start)
                       (scroll-alignment (property arg "inline") :nearest)))
              ((or (eq arg :undefined) (value-to-boolean arg)) (values :start :nearest))
              (t (values :end :nearest)))
      (funcall (host-reveal (node-host e)) e block inline (scroll-behavior-option arg))))
  (:method "scrollIntoViewIfNeeded" :void (e)
    (funcall (host-reveal (node-host e)) e :if-needed :if-needed))
  (:method "scroll" :void (e &optional x y) (element-scroll-to e x y nil))
  (:method "scrollTo" :void (e &optional x y) (element-scroll-to e x y nil))
  (:method "scrollBy" :void (e &optional x y) (element-scroll-to e x y t))
  (:get "scrollTop" :num (e)
    (if (or (eq e (document-element (node-owner e))) (eq e (document-body (node-owner e))))
        (round-px (nth-value 1 (funcall (host-scroll-position (node-host e)))))
        ;; (a layout may scroll it: scroll anchoring)
        (progn (flush-layout e) (round-px (cdr (element-scroll e))))))
  (:set "scrollTop" (e (v :num))
    (if (or (eq e (document-element (node-owner e))) (eq e (document-body (node-owner e))))
        (scroll-viewport (nth-value 0 (funcall (host-scroll-position (node-host e)))) v
                         :auto (node-window e))
        (scroll-element e (car (element-scroll e)) v :auto)))
  (:get "scrollLeft" :num (e)
    (if (or (eq e (document-element (node-owner e))) (eq e (document-body (node-owner e))))
        (round-px (nth-value 0 (funcall (host-scroll-position (node-host e)))))
        ;; (a layout may scroll it: scroll anchoring)
        (progn (flush-layout e) (round-px (car (element-scroll e))))))
  (:set "scrollLeft" (e (v :num))
    (if (or (eq e (document-element (node-owner e))) (eq e (document-body (node-owner e))))
        (scroll-viewport v (nth-value 1 (funcall (host-scroll-position (node-host e))))
                         :auto (node-window e))
        (scroll-element e v (cdr (element-scroll e)) :auto)))
  (:get "scrollWidth" :num (e) (round-px (metric e :scroll-width)))
  (:get "scrollHeight" :num (e) (round-px (metric e :scroll-height)))
  (:get "clientTop" :num (e) (round-px (metric e :client-top)))
  (:get "clientLeft" :num (e) (round-px (metric e :client-left)))
  (:get "clientWidth" :num (e) (round-px (metric e :client-width)))
  (:get "clientHeight" :num (e) (round-px (metric e :client-height)))
  (:method "requestFullscreen" :any (e) (resolved-promise))
  (:method "requestPointerLock" :void (e) nil)
  ;; (one pointer: the mouse, pointerId 1)
  (:method "setPointerCapture" :void (e id)
    (unless (eql (u32 id) 1) (dom-throw "NotFoundError" "No active pointer with this id"))
    ;; only while a button is held; gotpointercapture fires before the
    ;; next pointer event
    (when (and (connected-p e) (plusp (or (wdata :buttons) 0)))
      (setf (wdata :pending-capture) e)))
  (:method "releasePointerCapture" :void (e id)
    (unless (eql (u32 id) 1) (dom-throw "NotFoundError" "No active pointer with this id"))
    (when (eq (wdata :pending-capture) e) (setf (wdata :pending-capture) nil))
    (when (eq (wdata :pointer-capture) e) (release-pointer-capture *window*)))
  (:method "hasPointerCapture" :bool (e id)
    (and (eql (u32 id) 1)
         (or (eq (wdata :pending-capture) e) (eq (wdata :pointer-capture) e))))
  (:method "computedStyleMap" :any (e) (call-helper "styleMap" (wrap e))))
