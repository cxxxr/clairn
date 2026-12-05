;;;; Top-level browsing contexts: window.open, window.opener, window.name of
;;;; a top-level browsing context, window.close, the targets of links and
;;;; forms (_blank, _self, _parent, _top and names), and the WindowProxy
;;;; that stands for a browsing context across its navigations.
;;;;
;;;; The browser makes a BROWSING-CONTEXT for each of its browsing contexts
;;;; and gives it to each window that it shows (ATTACH-CONTEXT); its
;;;; functions open, find, close and show browsing contexts (the browser
;;;; asks the application).  A window without one (the tests of this system)
;;;; opens nothing.

(defpackage :clairn/script/context
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host-history-length #:wdata
                #:window #:window-closed #:window-document #:window-host #:window-js
                #:window-listeners #:window-p
                #:window-url)
  (:import-from :clairn/script/binding #:*accessing-window* #:*agent-windows* #:*calling-window*
                #:arg #:call-helper #:dom-throw #:proxy-window #:target #:with-window)
  (:import-from :clairn/script/events #:now-ms)
  (:import-from :clairn/script/node #:document-base #:forget-frame-window-proxy #:node-owner
                #:resolve-url #:window-js-for)
  (:import-from :clairn/script/element #:top-window)
  (:import-from :clairn/script/html #:same-origin-windows-p)
  (:import-from :clairn/dom #:do-descendants #:document #:document-url #:element
                #:element-local-name #:element-p #:get-attribute #:node-plist)
  (:import-from :clairn/js #:define-accessor #:define-property #:js-object-p #:make-function)
  (:import-from :clairn/url)
  (:export #:*block-popups* #:*following-hyperlink* #:*navigation-source* #:*termination-nesting*
           #:*user-activation*
           #:attach-context #:browsing-context
           #:browsing-context-p #:close-window-from-script #:context-agent-cluster-keys
           #:context-by-script #:context-closed #:context-focus-fn #:context-link-click-fn
           #:context-loading #:context-name #:context-window #:frame-current-window
           #:navigate-window #:open-in-new-context
           #:context-opener #:element-target #:focus-window-from-script #:follow-hyperlink
           #:link-open-flags #:make-browsing-context #:navigate-target #:note-user-activation
           #:open-window-from-script #:target-self-p #:top-context #:user-activation-p
           #:window-context)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; origin.lisp, window.lisp, navigation.lisp (which import them from here).
  (:export #:add-sandbox-flags #:allowed-to-navigate-p #:connected-frames #:current-url-string
           #:navigate-to #:navigation-origin-changed #:origin-domain-document #:popup-sandbox-flags
           #:sandboxed-p #:window-origin #:window-origin-key))
(in-package :clairn/script/context)

(defstruct (browsing-context (:conc-name context-))
  (name "")                     ; window.name: it stays when the context navigates
  (opener nil)                  ; the window that opened the context, or NIL (noopener)
  (current (lambda () nil))     ; -> the window that the context shows now, or NIL
  ;; the window of the document that the context loads (ATTACH-CONTEXT):
  ;; its document is the active one while the browser makes the page
  (loading nil)
  (proxy nil)                   ; its WindowProxy, made when a script first needs it
  (closed nil)                  ; true once the context is closed (or is being closed)
  (by-script nil)               ; opened by a script or a link: scripts may close it
  (sandbox-flags :unset)        ; its popup sandboxing flag set (ATTACH-CONTEXT)
  (agent-cluster-keys nil)      ; the historical agent cluster key map of its group
                                ; (AGENT-CLUSTER-KEYS), made when first needed
  ;; what the browser does (it sets these):
  ;; (url &key name opener background method body content-type referrer) -> a new context
  (open-fn (lambda (url &rest keys) (declare (ignore url keys)) nil))
  ;; (name) -> the open context of that name, or NIL
  (find-fn (lambda (name) (declare (ignore name)) nil))
  (close-fn (lambda ()))        ; close the context (after the running script)
  (focus-fn (lambda ()))        ; show the context
  ;; (&key middle ctrl shift alt meta) -> NIL, :background or :foreground:
  ;; how a link that the user clicked with the middle button or modifier
  ;; keys opens (the application decides)
  (link-click-fn (lambda (&rest keys) (declare (ignore keys)) nil)))

(defvar *proxy-contexts* (make-hash-table :test 'eq)
  "The WindowProxy objects of the contexts -> the context.")

(defun window-context (window)
  "The browsing context of the top-level WINDOW, or NIL (a frame, or no browser)."
  (wdata :context window))

(defun top-window (window)
  (loop for w = window then (wdata :parent-window w)
        while (wdata :parent-window w)
        finally (return w)))

(defun top-context (window)
  (window-context (top-window window)))

(defun context-window (context)
  "The window that CONTEXT shows now (or whose document it loads), or NIL."
  (let ((window (or (let ((loading (context-loading context)))
                      (and loading (not (window-closed loading)) loading))
                    (funcall (context-current context)))))
    (and window (not (window-closed window)) window)))

(defun make-window-proxy (current)
  "A WindowProxy: CURRENT gives the window that it stands for now, or NIL."
  (call-helper
   "windowProxy"
   (make-function "" 0
                  (lambda (this args)
                    (declare (ignore this args))
                    (let ((w (funcall current)))
                      (if w (window-js w) :null))))
   (make-function "" 0
                  (lambda (this args)
                    (declare (ignore this args))
                    ;; (the window that accesses it, which may be another
                    ;; than that of the realm of the WindowProxy)
                    (let ((w (funcall current))
                          (accessor (or *accessing-window* *window*)))
                      (and w accessor (same-origin-windows-p w accessor) t))))
   (make-function "" 1
                  (lambda (this args)
                    (declare (ignore this))
                    ;; (a WindowProxy for the window that runs is its global
                    ;; object: popup.opener.popup === window)
                    (let* ((value (arg args 0))
                           (accessor (or *accessing-window* *window*))
                           (w (and accessor (js-object-p value) (proxy-window value))))
                      (if (eq w accessor) (window-js w) value))))))

(defun context-window-proxy (context)
  "The WindowProxy of CONTEXT: one object, whatever document the context shows."
  (or (context-proxy context)
      (let ((proxy (make-window-proxy
                    (lambda () (and (not (context-closed context)) (context-window context))))))
        (setf (gethash proxy *proxy-contexts*) context
              (context-proxy context) proxy))))

;;; As the tabs, each frame has its WindowProxy (made when a script first
;;; needs it): contentWindow, frames[i], parent and top give it, and it
;;; stands for the document that the frame shows now.  The top-level
;;; window of the frame keeps the table of them (its :window-proxies).

(defun frame-current-window (element)
  (let ((w (getf (node-plist element) :content-window)))
    (and w (not (window-closed w)) w)))

(defun frame-window-proxy (element window)
  "The WindowProxy of the frame ELEMENT, whose window is WINDOW."
  (or (getf (node-plist element) :window-proxy)
      ;; (once the frame is removed, the WindowProxy stands for the last
      ;; window that it showed, as HTML: its document is no longer fully
      ;; active, but a script that keeps it sees its members; BOX is
      ;; (last-window . removed))
      (let* ((box (cons nil nil))
             (proxy (make-window-proxy
                     (lambda ()
                       (if (cdr box)
                           (car box)
                           (let ((w (frame-current-window element)))
                             (when w (setf (car box) w))
                             w)))))
             (top (top-window window)))
        (setf (getf (node-plist element) :window-proxy-box) box)
        (setf (gethash proxy (or (wdata :window-proxies top)
                                 (setf (wdata :window-proxies top)
                                       (make-hash-table :test 'eq))))
              element
              (getf (node-plist element) :window-proxy) proxy))))

;;; A frame that is removed lets go of its WindowProxy (an iframe put back
;;; has a new browsing context, and a new WindowProxy): the table of the
;;; top-level window would otherwise keep the element, and with it the
;;; documents and windows that the frame showed, as long as the page.

(defun forget-frame-window-proxy (element window)
  "The iframe ELEMENT of WINDOW's document is removed: its WindowProxy is no
longer in the table of the top-level window."
  (let ((proxy (getf (node-plist element) :window-proxy)))
    (when proxy
      (let ((proxies (wdata :window-proxies (top-window window))))
        (when proxies (remhash proxy proxies)))
      (let ((box (getf (node-plist element) :window-proxy-box)))
        (when box (setf (cdr box) t)))
      (remf (node-plist element) :window-proxy-box)
      (remf (node-plist element) :window-proxy))))

(defun proxy-window (object)
  "The window that the WindowProxy OBJECT stands for now, or NIL."
  (let ((context (gethash object *proxy-contexts*)))
    (if context
        (context-window context)
        (let* ((proxies (and *window* (wdata :window-proxies (top-window *window*))))
               (owner (and proxies (gethash object proxies))))
          (cond ((window-p owner) owner)
                (owner (frame-current-window owner)))))))

(defun window-proxy (window)
  "The WindowProxy of WINDOW: that of its frame, or of its tab; else (a
window without a browser) one that stands for WINDOW only."
  (let ((element (wdata :frame-element window))
        (context (window-context window)))
    (cond ((and element (wdata :parent-window window)) (frame-window-proxy element window))
          (context (context-window-proxy context))
          ((wdata :window-proxy window))
          (t (let ((proxy (make-window-proxy (lambda () window)))
                   (table (or (wdata :window-proxies window)
                              (setf (wdata :window-proxies window) (make-hash-table :test 'eq)))))
               (setf (gethash proxy table) window
                     (wdata :window-proxy window) proxy))))))

(defun window-js-for (window seen-from)
  "The value that stands for WINDOW in the scripts of the window SEEN-FROM:
its global object for SEEN-FROM itself, else its WindowProxy (it stands
for what the frame or the tab shows, and lets a script of another origin
use only some of it)."
  (if (eq window seen-from)
      (window-js window)
      (window-proxy window)))

(defun opener-value (window)
  "window.opener of WINDOW, for the script that runs (in *WINDOW*)."
  (let ((opener (wdata :opener window)))
    (cond ((null opener) :null)
          ((window-context opener)
           (if (context-closed (window-context opener))
               :null
               (window-js-for opener *window*)))
          ((window-closed opener) :null)
          (t (window-js-for opener *window*)))))

(setf *agent-windows*
      ;; (a page opened by a script shares its event loop with its opener:
      ;; the opener, and the pages that the windows of WINDOW's page opened)
      (lambda (window)
        (let* ((context (top-context window))
               (opener (and context (context-opener context)))
               (opened '()))
          (let ((todo (list (top-window window))))
            (loop while todo
                  do (let ((w (pop todo)))
                       (setf (wdata :opened-contexts w)
                             (remove-if #'context-closed (wdata :opened-contexts w)))
                       (dolist (c (wdata :opened-contexts w))
                         (let ((cw (context-window c)))
                           (when cw (push cw opened))))
                       (dolist (f (wdata :frames w)) (push f todo)))))
          (append (and opener (not (window-closed opener)) (list opener))
                  (nreverse opened)))))

(defun carry-initial-listeners (window context)
  "As Chrome, the Window of the initial about:blank of a context that a
script opened is that of the first document of its URL when the two are
of the same origin: the listeners that the opener put on it (w.onload)
go to WINDOW, the window of that document."
  (let ((old (funcall (context-current context))))
    (when (and old (not (eq old window)) (not (window-closed old))
               (let ((plist (node-plist (window-document old))))
                 (and (getf plist :initial-about-blank) (getf plist :no-load-event)))
               (same-origin-windows-p old window))
      (setf (window-listeners window) (append (window-listeners old) (window-listeners window)))
      (let ((listened (wdata :listened old)))
        (when listened
          (let ((table (or (wdata :listened window)
                           (setf (wdata :listened window) (make-hash-table :test 'eq)))))
            (maphash (lambda (type v) (setf (gethash type table) v)) listened)))))))

(defun attach-context (window context)
  "WINDOW is shown in the browsing context CONTEXT: its name, its opener.  Called before
its scripts run."
  (carry-initial-listeners window context)
  (setf (wdata :context window) context
        ;; (until the browser shows its page: then CONTEXT-CURRENT gives it)
        (context-loading context) window)
  ;; (HTML: the popup sandboxing flag set of a context, from the document
  ;; that opened it, goes to each of its documents)
  (when (eq (context-sandbox-flags context) :unset)
    (setf (context-sandbox-flags context)
          (let ((opener (context-opener context)))
            (and opener (not (window-closed opener)) (popup-sandbox-flags opener)))))
  (add-sandbox-flags window (context-sandbox-flags context))
  (let ((opener (context-opener context)))
    (when opener
      (setf (wdata :opener window) opener)
      ;; the first document of a context that a script opened (about:blank) has
      ;; the origin and the base URL of the opener
      ;; (also when it waits for the response of another URL, or got a 204)
      (let* ((document (window-document window))
             (url (or (document-url document) (window-url window))))
        ;; (not about:srcdoc: a top-level one is an error page, of an
        ;; opaque origin)
        (when (and url (not (stringp url)) (string= (clairn/url:url-scheme url) "about")
                   (string/= (clairn/url:url-path-string url) "srcdoc")
                   (not (window-closed opener)))
          (setf (getf (node-plist document) :creator-origin) (window-origin opener)
                (getf (node-plist document) :creator-key) (window-origin-key opener)
                (getf (node-plist document) :creator-document) (origin-domain-document opener)
                (getf (node-plist document) :fallback-base)
                (document-base (window-document opener)))
          ;; (the origin key cached before: the Navigation API's first
          ;; entry asked for it when the window was made)
          (remf (node-plist document) :origin-key)
          (navigation-origin-changed window)))))
  (with-window (window)
    ;; window.opener: replaceable (a script may set it, or null to let go)
    (let ((global (window-js window)))
      (define-accessor global "opener"
        (lambda (this) (declare (ignore this)) (opener-value window))
        (lambda (this value)
          (declare (ignore this))
          (when (eq value :null) (setf (wdata :opener window) nil))
          (define-property global "opener" value :enumerable t)))))
  window)

;;; ---- user activation

(defun note-user-activation (window)
  "The user pressed a button or a key in WINDOW: what lets a script of its
browsing context open one for 5 s (HTML: transient activation; as in Chrome, it is
kept by the top window, so the frames share it).  Opening one uses it up."
  (setf (wdata :activation-time (top-window window)) (now-ms)))

(defun user-activation-p (window)
  "True when the user did something in the page of WINDOW in the last 5 s
(transient activation), without using it up."
  (let ((time (wdata :activation-time (top-window window))))
    (and time (< (- (now-ms) time) 5000))))

(defvar *block-popups* t
  "True: a script opens a tab only after the user acted (the popup blocker).
NIL lets any script open one (scripts/wpt-run, as WPT runs browsers).")

(defun consume-user-activation (window)
  "True when a script of WINDOW may open a browsing context now (the popup
blocker); it uses up the activation."
  (unless *block-popups* (return-from consume-user-activation t))
  (let* ((top (top-window window))
         (time (wdata :activation-time top)))
    (when (and time (< (- (now-ms) time) 5000))
      (setf (wdata :activation-time top) nil)
      t)))

;;; ---- choosing a navigable

(defun find-named-window (window name)
  "The window of the frame or the top-level browsing context that is called
NAME, seen from WINDOW (the frames of its own context first), or NIL."
  (let* ((top (top-window window))
         (context (window-context top)))
    (or (and context (string= (context-name context) name) top)
        ;; the frames of the context, in breadth-first order (no recursion)
        (let ((queue (list top)))
          (loop while queue
                do (let ((w (pop queue)))
                     (dolist (frame (connected-frames w))
                       (unless (window-closed frame)
                         (when (equal (wdata :name frame) name)
                           (return-from find-named-window frame))
                         (setf queue (append queue (list frame))))))))
        (and context
             (let ((other (funcall (context-find-fn context) name)))
               (and other (context-window other)))))))

(defun special-target (window lower)
  "The window that the target keyword LOWER (_self, _parent, _top) names, or NIL."
  (cond ((string= lower "_self") window)
        ((string= lower "_parent") (or (wdata :parent-window window) window))
        ((string= lower "_top") (top-window window))
        (t nil)))

(defun navigate-window (window url &rest keys)
  "Navigate WINDOW (the current one, a frame, a parent or another browsing context) to
URL, as location.href = URL in it."
  (if (eq window *window*)
      (apply #'navigate-in-self url keys)
      (let ((*calling-window* *window*))
        (with-window (window) (apply #'navigate-in-self url keys)))))

(defun navigate-in-self (url &key method body content-type replace)
  (navigate-to url :replace replace
                   :request (and method (list :method method :body body :content-type content-type))))

(defun open-in-new-context (window url &key name noopener noreferrer background method body
                                            content-type)
  "Open URL in a new top-level browsing context, from a script of WINDOW or
a link in it.  The new context, or NIL when there is no browser (or the
application opened none)."
  (let ((context (top-context window)))
    (when context
      (let ((new (apply (context-open-fn context) url
                        :name (or name "") :opener (unless noopener window) :background background
                        :referrer (unless noreferrer (current-url-string))
                        (and method (list :method method :body body :content-type content-type)))))
        ;; (the contexts it opened share its event loop: *AGENT-WINDOWS*)
        (when (and new (not noopener))
          (push new (wdata :opened-contexts window)))
        new))))

(defun navigate-target (window target url &rest keys
                        &key noopener noreferrer user-new-context method body content-type)
  "Follow a link or submit a form of WINDOW to URL in the navigable that
TARGET names (\"\" or NIL: WINDOW itself).  USER-NEW-CONTEXT: the user
asked for a new browsing context with a modifier key (:background or
:foreground: LINK-CLICK-NEW-CONTEXT)."
  (declare (ignore method body content-type))
  (let* ((request (loop for (k v) on keys by #'cddr
                        when (member k '(:method :body :content-type)) append (list k v)))
         (target (strip-ascii-whitespace (or target "")))
         (lower (ascii-downcase target)))
    (cond
      (user-new-context
       (apply #'open-in-new-context window url :noopener t :noreferrer noreferrer
              :background (eq user-new-context :background) request))
      ((or (string= lower "") (special-target window lower))
       (let ((target (if (string= lower "") window (special-target window lower))))
         (when (allowed-to-navigate-p window target)
           (apply #'navigate-window target url request))))
      (t
       (let ((existing (and (string/= lower "_blank") (find-named-window window target))))
         (cond
           ((and existing (not (allowed-to-navigate-p window existing))) nil)
           (existing
            (let ((context (window-context existing)))
              (when (and context (not (eq (top-window window) existing)))
                (funcall (context-focus-fn context))))
            (apply #'navigate-window existing url request))
           ;; (a document sandboxed without allow-popups opens none)
           ((sandboxed-p :auxiliary-navigation window) nil)
           ;; the popup blocker: a script that the user did not start opens nothing
           ((not (consume-user-activation window)) nil)
           (t
            (apply #'open-in-new-context window url
                   :name (if (string= lower "_blank") "" target)
                   :noopener (or noopener noreferrer)
                   :noreferrer noreferrer request))))))))

;;; ---- the link types and targets of elements

(defun rel-tokens (element)
  (mapcar #'ascii-downcase (split-ascii-whitespace (or (get-attribute element "rel") ""))))

(defun document-base-target (document)
  "The target of the first base element with one, or \"\"."
  (do-descendants (e document "")
    (when (and (element-p e) (string= (element-local-name e) "base")
               (get-attribute e "target"))
      (return (get-attribute e "target")))))

(defun element-target (element &optional submitter)
  "The target of the link or form ELEMENT (or of the form's SUBMITTER):
its target attribute, else the document's base target."
  (or (and submitter (get-attribute submitter "formtarget"))
      (get-attribute element "target")
      (document-base-target (node-owner element))))

(defun target-self-p (window target)
  "True when TARGET (of a link or a form of WINDOW) names WINDOW itself."
  (let ((lower (ascii-downcase (strip-ascii-whitespace target))))
    (or (string= lower "") (eq (special-target window lower) window))))

(defun link-open-flags (element target)
  "Whether following ELEMENT (a link or a form) to TARGET opens without an
opener, and without a referrer: its rel, and as Chrome, target=_blank
implies noopener unless rel=opener."
  (let* ((rel (rel-tokens element))
         (noreferrer (and (member "noreferrer" rel :test #'string=) t)))
    (values (or noreferrer
                (and (member "noopener" rel :test #'string=) t)
                (and (string= (ascii-downcase (strip-ascii-whitespace target)) "_blank")
                     (not (member "opener" rel :test #'string=))))
            noreferrer)))

(defvar *following-hyperlink* nil
  "True while a link is followed (FOLLOW-HYPERLINK): as Chrome, a frame that
navigates by a link before its load event ends is not replaced
(FRAME-NAVIGATION-HISTORY).")

(defvar *navigation-source* nil
  "While a link is followed or a form submitted: a plist, :SOURCE the
element (the sourceElement of the navigate event, Navigation API),
:FORM-DATA (a FormData, or :NULL) and :FORM (from a form: before its
document has loaded, the navigation replaces the entry).  NAVIGATE-TO
takes it.")

(defvar *user-activation* nil
  "True while the activation behavior of an element runs for an event that
the user caused (a trusted click): the navigation of a link or a form it
starts is user-initiated (the navigate event, Navigation API).")

(defun follow-hyperlink (element url &key user-new-context)
  "Follow the link ELEMENT (a or area) to URL (resolved), in its target."
  (let ((target (element-target element))
        (*following-hyperlink* t)
        (*navigation-source* (list :source element :user *user-activation*)))
    (multiple-value-bind (noopener noreferrer) (link-open-flags element target)
      (navigate-target *window* target url
                       :noopener noopener :noreferrer noreferrer
                       :user-new-context user-new-context))))

;;; ---- window.open, close, focus

(defun window-features (features)
  "The tokens of the features string of window.open: an alist (name . value)."
  (let ((tokens '()) (i 0) (n (length features)))
    (flet ((separator-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page #\= #\,))))
      (loop
        (loop while (and (< i n) (separator-p (char features i))) do (incf i))
        (when (>= i n) (return))
        (let ((start i))
          (loop while (and (< i n) (not (separator-p (char features i)))) do (incf i))
          (let ((name (ascii-downcase (subseq features start i))) (value ""))
            (loop while (and (< i n) (member (char features i) '(#\Space #\Tab #\Newline #\Return #\Page)))
                  do (incf i))
            (when (and (< i n) (char= (char features i) #\=))
              (incf i)
              (loop while (and (< i n) (separator-p (char features i))) do (incf i))
              (let ((vstart i))
                (loop while (and (< i n) (not (separator-p (char features i)))) do (incf i))
                (setf value (ascii-downcase (subseq features vstart i)))))
            (push (cons name value) tokens)))))
    (nreverse tokens)))

(defun feature-true-p (tokens name)
  "HTML: parse a boolean feature."
  (let ((token (assoc name tokens :test #'string=)))
    (and token
         (let ((value (cdr token)))
           (or (string= value "") (string= value "yes") (string= value "true")
               (let ((n (parse-integer value :junk-allowed t)))
                 (and n (/= n 0))))))))

(defvar *termination-nesting* 0
  "HTML, the termination nesting level of the event loop: above 0 while
beforeunload, pagehide or unload is dispatched (window.open does nothing).")

(defun open-window-from-script (window url target features)
  "window.open(URL, TARGET, FEATURES) in WINDOW: the WindowProxy of the
new browsing context, or null (noopener, the popup blocker, no browser,
an unload in progress)."
  (when (plusp *termination-nesting*)
    (return-from open-window-from-script :null))
  (let* ((tokens (window-features (or features "")))
         (noreferrer (feature-true-p tokens "noreferrer"))
         (noopener (or noreferrer (feature-true-p tokens "noopener")))
         (url (and url (plusp (length url))
                   (or (resolve-url url)
                       (dom-throw "SyntaxError" "Failed to execute 'open' on 'Window': Unable to open a window with invalid URL '~A'." url))))
         (target (if (or (null target) (string= target "")) "_blank" target))
         (lower (ascii-downcase target))
         (existing (or (special-target window lower)
                       (and (string/= lower "_blank") (find-named-window window target)))))
    (cond
      ((and existing (not (allowed-to-navigate-p window existing))) :null)
      (existing
       (when url (navigate-window existing url))
       (cond (noopener :null)
             (t (window-js-for existing window))))
      ;; (a document sandboxed without allow-popups opens none)
      ((sandboxed-p :auxiliary-navigation window) :null)
      ;; the popup blocker
      ((not (consume-user-activation window)) :null)
      (t
       ;; (a javascript: URL runs in the initial about:blank document of
       ;; the new context, which has the origin of the opener: HTML)
       (let* ((javascript (and url (> (length url) 11)
                               (string= (ascii-downcase (subseq url 0 11)) "javascript:")))
              (context (open-in-new-context window (if (or (null url) javascript) "about:blank" url)
                                            :name (if (string= lower "_blank") "" target)
                                            :noopener noopener :noreferrer noreferrer)))
         (when (and context javascript (context-window context))
           (navigate-window (context-window context) url))
         (cond ((null context) :null)
               (noopener :null)
               (t (setf (context-by-script context) t)
                  (context-window-proxy context))))))))

(defun close-window-from-script (window)
  "window.close(): a top-level browsing context that a script opened, or
that has one entry of history, closes after the script."
  (let ((context (window-context window)))
    (when (and context (not (context-closed context))
               (or (context-by-script context)
                   (<= (funcall (host-history-length (window-host window))) 1)))
      (setf (context-closed context) t)
      (funcall (context-close-fn context)))))

(defun focus-window-from-script (window)
  "window.focus() from the script of another window (the opener of a
browsing context focuses it): the context is shown."
  (let ((context (window-context window)))
    (when (and context (not (context-closed context))
               *calling-window* (not (eq *calling-window* window)))
      (funcall (context-focus-fn context)))))
