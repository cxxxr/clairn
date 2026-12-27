;;;; The window: the global object and what hangs from it (timers,
;;;; location, history, storage), and the natives the prelude builds on.

(defpackage :clairn/script/window
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:%make-window #:*window* #:default-frame-response #:host
                #:host-alert #:host-animation-frame #:host-confirm #:host-device-pixel-ratio
                #:host-fetch #:host-frame-entry #:host-frame-history #:host-frame-host
                #:host-frame-removed
                #:host-frame-response #:host-history-go #:host-history-go-to #:host-history-length
                #:host-history-push #:host-navigate #:host-prompt #:host-reveal
                #:host-scroll-position #:host-title-changed #:host-user-agent #:host-viewport-size
                #:host-window-created #:make-host #:wdata #:window #:window-closed #:window-current-script #:window-data
                #:window-depth #:window-document #:window-errors #:window-focus #:window-helpers #:window-host
                #:window-js #:window-loop #:window-parser #:window-ready-state
                #:window-realm #:window-start-time #:window-url #:window-version)
  (:import-from :clairn/script/binding #:%args #:%this #:*accessing-window* #:*calling-window*
                #:*entry-window* #:*ifaces* #:*script-entries* #:add-member #:arg #:arm-watchdog
                #:call-helper #:call-reporting #:check-brand #:console-output #:definterface #:describe-exception
                #:dom-throw #:frame-tree-windows #:iface #:iface-members #:install-interfaces #:int
                #:javascript-running-p #:jbool #:jnum #:js-entry #:js-list #:js-type-error #:jstr
                #:microtask-checkpoint #:nan-p #:nullish #:num #:parse-params #:proxy-window
                #:report-exception #:report-js-condition #:str #:target #:this-data #:watch-document
                #:wclass #:with-window #:wrap)
  (:import-from :clairn/script/events #:retarget #:define-event-handlers #:event-js #:event-target-data
                #:fire-event #:get-handler #:now-ms #:set-handler)
  (:import-from :clairn/script/node #:build-html-document #:destroy-window #:document-base
                #:document-close #:document-open #:document-write
                #:forget-frame-window-proxy #:frame-source-changed #:frame-stopped-delaying-load
                #:in-main-document-p #:invalidate #:lazy-loading-p #:location-navigate #:node-owner
                #:object-data-changed #:release-lazy-frame #:resolve-url #:sync-frame-properties
                #:window-js-for)
  (:import-from :clairn/script/element #:fire-scroll-events #:metric #:queue-task
                #:request-rendering-update #:round-px #:scroll-arguments #:scroll-behavior-option
                #:scroll-position #:scroll-viewport #:set-window-timer #:top-window #:viewport-size
                #:window-scroll-to)
  (:import-from :clairn/script/html #:*global-event-handlers* #:*url-parts* #:control-value
                #:frame-window #:html-named-p #:protocol-setter-scheme #:same-origin-windows-p
                #:url-component #:url-with-component)
  (:import-from :clairn/script/style #:computed-style-object #:defer-lazy-image
                #:finish-document-load #:frame-connected #:reselect-images)
  (:import-from :clairn/script/context #:*following-hyperlink* #:*navigation-source*
                #:*termination-nesting* #:add-sandbox-flags
                #:allowed-to-navigate-p #:close-window-from-script #:connected-frames
                #:context-closed #:context-name #:current-url-string #:focus-window-from-script
                #:navigate-to #:open-window-from-script #:origin-domain-document #:sandboxed-p
                #:user-activation-p #:window-context #:window-origin #:window-origin-key)
  (:import-from :clairn/script/origin #:apply-document-policies #:current-url
                #:csp-sandbox-flags #:document-referrer-policy #:frame-creation-sandbox-flags #:frame-sandbox-attribute-flags #:origin-keyed-p
                #:same-agent-cluster-p)
  (:import-from :clairn/dom #:connected-p #:document #:document-content-type
                #:document-mutation-hook #:document-p #:document-url #:element #:element-local-name
                #:element-namespace #:element-p #:escape-html-text #:find-element #:find-elements
                #:get-attribute #:get-element-by-id #:inner-html #:intern-name #:make-document
                #:node #:node-plist #:outer-html #:text)
  (:import-from :clairn/script/urlpattern-source #:*urlpattern-source*)
  (:import-from :clairn/js #:call-function #:callable-p #:catching-js-exceptions #:define-accessor
                #:define-method #:define-property #:delete-property #:evaluate #:global-object
                #:has-property-p #:host-class-prototype #:host-object-data #:host-object-p
                #:invoke-method
                #:js-array-to-list #:js-array-to-vector #:js-condition #:js-number #:js-object-p
                #:js-string #:lisp-string #:make-function #:make-host-object #:make-js-object
                #:make-realm #:module-loader #:object-prototype #:property #:realm-hook
                #:value-to-string)
  (:import-from :clairn/css)
  (:import-from :clairn/css/cascade)
  (:import-from :clairn/css/media)
  (:import-from :clairn/html)
  (:import-from :clairn/js/types)
  (:import-from :clairn/loop)
  (:import-from :clairn/net)
  (:import-from :clairn/platform)
  (:import-from :clairn/url)
  (:export #:*load-frames* #:*navigation-api-state* #:*navigation-client-id*
           #:*navigation-controller* #:*navigation-load*
           #:*prelude-function* #:defnative #:form-encode #:frame-at-path #:frame-loaded
           #:fire-beforeunload #:frame-path #:freeze-window #:make-window #:restore-frame-entries
           #:scroll-position #:scroll-to-fragment #:window-unloading-p
           #:set-current-url #:creation-url #:thaw-window #:traverse-frame #:unload-window #:url-rewritable-p
           #:window-eval #:window-eval-string)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; observers.lisp, loader.lisp, worker.lisp, interaction.lisp, navigation.lisp (which import them from here).
  (:export #:custom-element-registry #:decode-script #:fetch-through-service-worker
           #:focus-frame-from-script
           #:make-client-id
           #:focus-fragment-target #:load-document-with-scripts #:load-module #:navigation-commit
           #:navigation-fire #:navigation-init #:navigation-not-initial #:navigation-pending-state
           #:navigation-reload #:navigation-request-init #:navigation-traverse-away #:navigation-url-update
           #:notify-popstate #:render-after-input #:resolve-module-specifier #:run-javascript-url
           #:reset-initial-controller #:service-worker-client-gone #:service-worker-for-navigation
           #:service-workers-registered-p #:set-initial-controller
           #:run-destroy-hooks #:terminate-worker #:window-nav-entry))
(in-package :clairn/script/window)

;;; ---- natives for the prelude

(defvar *natives* '() "A list of (name function arity): the members of the $host object.")

(defmacro defnative (name (&rest params) &body body)
  "A function of the object that the prelude gets; BODY gives a JavaScript value."
  (multiple-value-bind (bindings required) (parse-params params '%args)
    `(progn
       (setf *natives* (remove ,name *natives* :key #'first :test #'string=))
       (push (list ,name
                   (lambda (%this %args)
                     (declare (ignore %this) (ignorable %args) (simple-vector %args))
                     (block %native
                       (let* (,@bindings)
                         (declare (ignorable ,@(mapcar #'first bindings)))
                         ,@body)))
                   ,required)
             *natives*)
       ,name)))

;;; ---- tasks

(defun window-task (window function)
  "A function for the event loop that runs FUNCTION inside WINDOW."
  (lambda ()
    (unless (window-closed window)
      (with-window (window)
        (handler-case (funcall function)
          (js-condition (c) (report-js-condition c)))))))

(defun queue-task (function &optional (window *window*))
  (clairn/loop:post-task (window-loop window) (window-task window function)))

(defun set-window-timer (function delay &optional interval (window *window*))
  (clairn/loop:set-timer (window-loop window) (window-task window function) delay interval))

;;; ---- updating the rendering
;;;
;;; As the event loop of HTML: between the tasks, a frame (every 16 ms, as
;;; the display of Chrome) updates the rendering of the documents of a
;;; frame tree that have something for it, in this order: the resize steps,
;;; the scroll steps, the media queries, the animations and their events,
;;; and the requestAnimationFrame callbacks; each step for the top-level
;;; document first, then its frames in tree order.  A timer due before the
;;; frame (setTimeout(f, 0) after a scroll) runs before it.

(defun top-window (window)
  (loop while (wdata :parent-window window)
        do (setf window (wdata :parent-window window)))
  window)

(defun frame-delay (elapsed start end)
  ;; Times are relative to the top window. A slow frame may have missed
  ;; a display tick. Serve the next request in that tick promptly, whether
  ;; from a callback or input queued while drawing. Still yield to timers.
  (if (and start (>= (- (or end elapsed) start) 16)
           (or (null end) (= (floor end 16) (floor elapsed 16))))
      1
      (max 1 (ceiling (- 16 (mod elapsed 16))))))

(defun request-rendering-update (&optional (window *window*))
  "WINDOW has something for the next frame (UPDATE-THE-RENDERING): one is
scheduled for its frame tree, accounting for an overrun of the current frame."
  (let ((top (top-window window)))
    (unless (or (wdata :rendering-update-queued top) (null (window-loop top)))
      (let ((delay (frame-delay (- (now-ms) (window-start-time top))
                                (wdata :frame-start top) (wdata :frame-end top))))
        (setf (wdata :rendering-update-queued top)
              (set-window-timer (lambda () (update-the-rendering top)) delay nil top))))))

(defun render-after-input (window)
  "The user clicked in WINDOW: as Chrome, whose scheduler puts the frame
after an input first, a frame that waits comes before the tasks that the
handlers queued (a click on a link to a fragment gives scroll before
hashchange)."
  (let* ((top (top-window window))
         (timer (wdata :rendering-update-queued top)))
    (when (and timer (not (window-closed top)))
      (clairn/loop:clear-timer (window-loop top) timer)
      (update-the-rendering top))))

(defun update-the-rendering (top)
  "A frame for the frame tree of the window TOP (REQUEST-RENDERING-UPDATE)."
  (let ((now (now-ms)) (origin (window-start-time top)))
    (setf (wdata :rendering-update-queued top) nil
          (wdata :frame-start top) (- now origin)
          (wdata :frame-end top) nil)
    (unwind-protect (render-frame-tree top now)
      (setf (wdata :frame-end top) (- (now-ms) origin)))))

(defun render-frame-tree (top now)
  (let ((windows (frame-tree-windows top))
        (resized '()))
    (flet ((each (function)
             (dolist (w windows)
               (unless (window-closed w)
                 (funcall (window-task w (lambda () (funcall function w))))))))
      ;; resize
      (each (lambda (w)
              (when (wdata :resize-pending w)
                (setf (wdata :resize-pending w) nil)
                (push w resized)
                (fire-event w "resize")
                (reselect-images w)
                (js-entry (call-helper "layoutChanged")))))
      ;; scroll (NOTE-ELEMENT-SCROLL)
      (each #'fire-scroll-events)
      ;; the media queries (matchMedia: change), of the viewports that
      ;; changed (what they depend on changes with them)
      (each (lambda (w)
              (when (member w resized)
                (js-entry (call-helper "viewportChanged")))))
      ;; the animations, so that the callbacks see them at this frame
      (each (lambda (w) (funcall (host-animation-frame (window-host w)))))
      ;; requestAnimationFrame (those that they ask for: at the next frame)
      (each (lambda (w)
              (let ((callbacks (reverse (wdata :animation-frame-callbacks w))))
                (when callbacks
                  (setf (wdata :animation-frame-callbacks w) nil
                        (wdata :running-animation-frame-callbacks w) callbacks)
                  (let ((time (js-number (- now (window-start-time w)))))
                    (unwind-protect
                         (dolist (cell callbacks)
                           ;; (not one cancelled by a callback before it)
                           (when (cdr cell)
                             (call-reporting (cdr cell) :undefined time)))
                      (setf (wdata :running-animation-frame-callbacks w) nil))))))))))

;;; ---- timers

(defun timer-callback (handler args)
  (let ((global (window-js *window*)))
    (cond ((callable-p handler)
           (lambda () (apply #'call-reporting handler global args)))
          (t
           (let ((source (value-to-string handler)))
             (lambda () (js-entry (evaluate source :name "timer"))))))))

(defun timer-delay (value)
  (let ((n (if (eq value :undefined) 0 (num value))))
    (if (or (nan-p n) (< n 0)) 0 (min n 2147483647d0))))

;;; ---- navigation

(defun current-url (&optional (window *window*))
  (or (window-url window) (document-url (window-document window))))

(defun origin-url (window)
  "The URL that the origin of WINDOW comes from: that of its document when
it is an about: document with the origin of its maker (the initial
about:blank of a popup stays while its navigation is pending, or ends
with a 204), else CURRENT-URL."
  (let* ((document (window-document window))
         (url (document-url document)))
    (if (and url (not (stringp url)) (string= (clairn/url:url-scheme url) "about")
             (getf (node-plist document) :creator-origin))
        url
        (current-url window))))

(defun window-origin (&optional (window *window*))
  "The serialized origin of WINDOW: that of its URL, or for a frame from
srcdoc or about:blank, that of the window that made it; \"null\" for a
document sandboxed without allow-same-origin."
  (let ((url (origin-url window)))
    (cond ((sandboxed-p :origin window) "null")
          ((and url (not (stringp url)) (string/= (clairn/url:url-scheme url) "about"))
           (clairn/url:url-origin url))
          ((getf (node-plist (window-document window)) :creator-origin))
          (t "null"))))

;; (an opaque origin is that of the document that made it: two data: URLs
;; are of two origins; the about:blank or srcdoc document of a frame, and a
;; tab opened by a script, have the origin of the window that made them.
;; It is that of the document as it was made: pushState does not change it)
(defun window-origin-key (&optional (window *window*))
  "What tells the origin of WINDOW from others: its serialized origin, or
for an opaque origin, the document that has it (EQUAL compares them)."
  (let ((document (window-document window)))
    (or (getf (node-plist document) :origin-key)
        (setf (getf (node-plist document) :origin-key)
              (let ((url (origin-url window))
                    (plist (node-plist document)))
                (cond ((member :origin (getf plist :sandbox-flags)) document)
                      ((and url (not (stringp url)) (string/= (clairn/url:url-scheme url) "about"))
                       (let ((origin (clairn/url:url-origin url)))
                         (if (string= origin "null") document origin)))
                      ((getf plist :creator-key))
                      ((let ((origin (getf plist :creator-origin)))
                         (and origin (string/= origin "null") origin)))
                      (t document)))))))

(defun creation-url (&optional (window *window*))
  "The creation URL of the environment of WINDOW (HTML): the URL its
document had before pushState or a fragment changed it (SET-CURRENT-URL),
else CURRENT-URL."
  (let ((kept (getf (node-plist (window-document window)) :creation-url)))
    (cond ((null kept) (current-url window))
          ((eq kept :none) nil)
          (t kept))))

(defun current-url-string ()
  (let ((url (current-url)))
    (cond ((null url) "about:blank")
          ((stringp url) url)
          (t (clairn/url:url-string url)))))

(defun set-current-url (url-string)
  "The URL of the document changes without loading (pushState, a fragment).
The URL it had before is kept as its creation URL (CREATION-URL)."
  (let ((url (clairn/url:parse-url url-string))
        (document (window-document *window*)))
    (when url
      (unless (getf (node-plist document) :creation-url)
        (setf (getf (node-plist document) :creation-url) (or (current-url) :none)))
      (setf (window-url *window*) url
            (document-url (window-document *window*)) url))))

(defun same-document-url-p (new)
  (let ((old (current-url)))
    (and old (not (stringp old))
         (clairn/url:url-fragment new)
         (clairn/url:url-equal new old :fragment nil))))

(defun scroll-to-fragment (fragment)
  "Scroll to the element that FRAGMENT (as in the URL, percent-encoded)
indicates: the element with that id, or the a element with that name; the
top of the document for \"\" and \"top\".  The element is focused when it
can be (otherwise nothing is).  (HTML: scroll to the fragment.)  The
target, :TOP or NIL (none)."
  (let* ((document (window-document *window*))
         (decoded (clairn/url:percent-decode-to-string fragment))
         (target
           (or (get-element-by-id document fragment)
               (get-element-by-id document decoded)
               (find-element document
                             (lambda (e) (and (html-named-p e "a")
                                              (equal (get-attribute e "name") decoded))))
               (and (or (zerop (length decoded)) (string= (ascii-downcase decoded) "top"))
                    :top)))
         (host (window-host *window*)))
    ;; :target matches it (before the scroll: its scroll-margin may come
    ;; from a :target rule)
    (dolist (e (clairn/css:set-target-element document (and (element-p target) target)))
      (invalidate :state e))
    ;; as scrollIntoView(): the scroll containers around the target too,
    ;; and across when it is not in view (scrolling does not move a fixed
    ;; element into view)
    ;; (smoothly as the scroll-behavior of the scroll containers asks)
    (cond ((eq target :top)
           (scroll-viewport (nth-value 0 (funcall (host-scroll-position host))) 0 :auto))
          (target (funcall (host-reveal host) target :start :nearest :auto)))
    ;; the focusing steps for the target, and Tab goes on from it
    (when (element-p target)
      (focus-fragment-target *window* target))
    target))

;; (as Chrome: a page that navigates or changes its history in a loop
;; would make the browser hang; after 200 in 10 s, the others are ignored
;; until 10 s have passed since the first)
(defconstant +navigation-limit+ 200)
(defconstant +navigation-limit-interval+ 10000)

(defun navigation-allowed-p (&optional (window *window*))
  "Count a navigation or a change of the history of WINDOW (a frame counts
its own); false when it goes over the limit, and it is ignored."
  (let ((count (setf (wdata :navigation-count window)
                     (1+ (or (wdata :navigation-count window) 0)))))
    (when (= count 1)
      (setf (wdata :navigation-count-start window) (now-ms)))
    (cond ((<= count +navigation-limit+) t)
          ((> (- (now-ms) (wdata :navigation-count-start window))
              +navigation-limit-interval+)
           (setf (wdata :navigation-count-start window) (now-ms)
                 (wdata :navigation-count window) 1
                 (wdata :navigation-limit-reported window) nil)
           t)
          (t
           (unless (wdata :navigation-limit-reported window)
             (setf (wdata :navigation-limit-reported window) t)
             (with-window (window)
               (console-output :warn "Throttling navigation to prevent the browser from hanging.")))
           nil))))

;;; (the Navigation API: navigation.lisp)
(defvar *navigation-load* nil
  "While the browser loads the document of a top-level navigable:
\(history kind target), the NAV-HISTORY of the navigable, how the document
goes into it (:push, :replace, :reload or :traverse) and, for :traverse,
the NAV-ENTRY it goes to.  NIL: a new navigable.")

(defvar *navigation-api-state* :none
  "While navigation.navigate() or reload() navigates: the state it gives
the new entry, in a list.  :NONE: none (another navigation).")

(defun navigate-to (string &key replace download request)
  "location.href = STRING and the like.  DOWNLOAD: the download attribute of
the link followed (the file is saved, the document stays).  REQUEST: the
method, body and content type of a form submitted (HOST-NAVIGATE).  The
link or form that navigates: *NAVIGATION-SOURCE*."
  (let* ((window *window*)
         (from *navigation-source*)
         (*navigation-source* nil)
         ;; (the navigate event: the link or form, the data of a form POST)
         (event-keys (append (and (getf from :source) (not (wdata :scripts-off window))
                                  ;; (retargeted against the document: one in
                                  ;; a shadow tree is its host)
                                  (list :source (wrap (retarget (getf from :source)
                                                                (window-document window)))))
                             (and (getf from :form-data)
                                  (list :form-data (getf from :form-data)))
                             (and (getf from :user) (list :user-initiated t))))
         ;; (HTML: a form of a document that has not completely loaded
         ;; replaces the entry)
         (replace (or replace (and (getf from :form) (not (wdata :scripts-off window))
                                   (case (getf from :loaded)
                                     (:yes nil)
                                     (:no t)
                                     (t (not (wdata :load-event-finished window)))))))
         ;; (relative to the document of the script that asked: a parent
         ;; that navigates its frame names a URL of its own)
         (source (or *entry-window* *calling-window* window))
         (resolved (resolve-url string (window-document source)))
         (url (and resolved (clairn/url:parse-url resolved))))
    (cond
      ((null url) nil)
      ((not (navigation-allowed-p window)) nil)
      ((string= (clairn/url:url-scheme url) "javascript")
       (navigate-to-javascript-url window resolved))
      (download
       (unless (eq (apply #'navigation-fire-for window :push resolved
                          :download (js-string download) event-keys)
                   :cancel)
         (funcall (host-navigate (window-host window)) resolved :download download)))
      ((and (null request) (same-document-url-p url))
       (let* ((old (current-url-string))
              (same (string= old resolved))
              (kind (if (or replace same) :replace :push)))
         ;; the navigate event (Navigation API): it may cancel the
         ;; navigation or take it over
         (when (eq (apply #'navigation-fire-for window kind resolved :same-document t
                                                                    :hash-change (not same)
                          :keep-state (eq *navigation-api-state* :none)
                          event-keys)
                   :continue)
           ;; (a listener may have navigated meanwhile: the URL now is the
           ;; old one of hashchange)
           (setf old (current-url-string)
                 same (string= old resolved))
           (cond (same (navigation-commit window :replace nil t))
                 (t
                  (set-current-url resolved)
                  ;; as Chrome (HTML, "update document for history step
                  ;; application"): the new entry has no state, and popstate
                  ;; fires at once, before the scroll; hashchange from a task
                  (setf (wdata :history-state window) :null)
                  ;; (before scrolling: the history keeps where the old entry was scrolled to)
                  (navigation-commit window kind
                                     (lambda ()
                                       (funcall (host-history-push (window-host window))
                                                resolved (eq kind :replace) :null))
                                     t)
                  (fire-event window "popstate" :iface "PopStateEvent"
                                     :fields (list "state" :null))))
           (scroll-to-fragment (clairn/url:url-fragment url))
           (unless same
             (queue-task
              (lambda ()
                (fire-event *window* "hashchange" :iface "HashChangeEvent"
                            :fields (list "oldURL" (js-string old)
                                          "newURL" (js-string resolved)))))))))
      (t
       ;; (HTML navigate: history handling "auto" to the URL of the
       ;; document, without a body, replaces; navigation.navigate() says
       ;; itself)
       (when (and (null request) (eq *navigation-api-state* :none)
                  (string= resolved (current-url-string)))
         (setf replace t))
       (when (eq (apply #'navigation-fire-for window
(if replace :replace :push)
                        resolved event-keys)
                 :continue)
         (when (and (string= (clairn/url:url-scheme url) "file")
                    (eql 0 (search "http" (window-origin source))))
           ;; as Chrome: a document of the web does not load a file (not
           ;; allowed to load a local resource); the navigation is dropped
           ;; and that of the Navigation API aborted
           (queue-task (lambda () (when (wdata :nav-history window) (call-helper "navStop"))))
           (return-from navigate-to nil))
         (fire-beforeunload window)
         (navigation-pending-state window)
         ;; (HTML: the referrer is the URL of the document that navigates,
         ;; as it is now: after its pushState)
         (apply (host-navigate (window-host window)) resolved :replace replace
                :referrer (document-url (window-document source))
                :referrer-policy (document-referrer-policy (window-document source))
                request))))))

(defun fire-beforeunload (window)
  "HTML, checking if unloading is canceled: beforeunload on WINDOW, then on
the windows of its frames, as its document is to be left.  (No prompt: as
for a document that the user has not activated, the navigation goes on.)
While it is dispatched, the unload counter of the document is above 0."
  (let ((windows (list window)))
    (loop while windows
          do (let ((w (pop windows)))
               (unless (window-closed w)
                 (setf (wdata :unload-counter w) (1+ (or (wdata :unload-counter w) 0)))
                 (unwind-protect
                      (with-window (w)
                        (handler-case
                            (let ((*termination-nesting* (1+ *termination-nesting*)))
                              (fire-event w "beforeunload" :iface "BeforeUnloadEvent"
                                                           :cancelable t)
                              (microtask-checkpoint w))
                          (js-condition (c) (report-js-condition c))))
                   (setf (wdata :unload-counter w) (1- (wdata :unload-counter w))))
                 (setf windows (append (connected-frames w) windows)))))))

(defun window-unloading-p (window)
  "HTML: the unload counter of the document of WINDOW is above 0 (its
beforeunload, pagehide or unload is being dispatched, or it was unloaded)."
  (or (wdata :unloading window) (plusp (or (wdata :unload-counter window) 0))))

(defun navigation-fire-for (window kind url &rest keys &key same-document &allow-other-keys)
  "NAVIGATION-FIRE for a navigation of WINDOW that a script or the user
started.  As HTML (navigate): a navigation to another document that a
document of another origin-domain started fires none; within the document
\(a fragment) it fires, without the element that started it."
  (let* ((source (or *entry-window* *calling-window*))
         (foreign (and source (not (eq source window))
                       (not (same-origin-windows-p window source)))))
    (cond ((and foreign (not same-document)) :continue)
          (foreign
           (let ((keys (copy-list keys)))
             (remf keys :source)
             (apply #'navigation-fire window kind url keys)))
          (t (apply #'navigation-fire window kind url keys)))))

(defun location-ancestor-origins (window)
  "location.ancestorOrigins of WINDOW: a DOMStringList, the same each time;
a new empty one once WINDOW has no document (its frame was removed or
navigated)."
  (let ((slot (if (window-closed window) :ancestor-origins-gone :ancestor-origins-list)))
    (or (wdata slot window)
        (setf (wdata slot window)
              (call-helper "domStringList"
                           (js-list (if (window-closed window)
                                        '()
                                        (mapcar (lambda (entry) (js-string (car entry)))
                                                (wdata :ancestor-origins window)))))))))

(defun location-navigate (string &key replace)
  "location.href = STRING, location.assign and location.replace: STRING is
resolved against the document of the script that calls (HTML: the entry
settings object; as Chrome, also for the Location of a frame); one that is
not a URL throws a SyntaxError.  (HTML: the Location of a window without a
browsing context does nothing.)"
  (when (window-closed *window*)
    (return-from location-navigate nil))
  (let ((url (resolve-url string (window-document (or *entry-window* *calling-window* *window*)))))
    (unless url
      (dom-throw "SyntaxError" (format nil "'~A' is not a valid URL." string)))
    ;; (HTML: the script of a sandboxed document may not navigate every window)
    (when (and *calling-window* (not (eq *calling-window* *window*))
               (not (allowed-to-navigate-p *calling-window* *window*)))
      (dom-throw "SecurityError" "Failed to set the 'href' property on 'Location': The current window does not have permission to navigate the target frame to '~A'." string))
    ;; (HTML: before the document has completely loaded, a script that the
    ;; user did not start replaces the entry)
    (navigate-to url :replace (or replace
                                  (and (not (wdata :load-event-finished *window*))
                                       (not (user-activation-p (or *entry-window* *window*))))))))

;; (HTML: Location is exotic; its prototype is null for a script of
;; another origin-domain (also one that document.domain made so), cannot be
;; changed, and it cannot be made non-extensible)
(definterface "Location" (:type window :brand t
                          :get-prototype-of (lambda (object)
                                              (unless (same-origin-windows-p
                                                       (this-data object) *window*)
                                                :null))
                          :set-prototype-of (lambda (object prototype)
                                              (eq prototype (object-prototype object)))
                          :prevent-extensions (lambda (object)
                                                (declare (ignore object))
                                                nil))
  (:get "href" :str (w) (current-url-string))
  (:set "href" (w (v :str)) (location-navigate v))
  (:get "origin" :str (w) (url-component (let ((u (current-url))) (and (not (stringp u)) u))
                                         :origin))
  (:get "ancestorOrigins" :any (w) (location-ancestor-origins w))
  (:method "assign" :void (w (url :str)) (location-navigate url))
  (:method "replace" :void (w (url :str)) (location-navigate url :replace t))
  (:method "reload" :void (w) (navigation-reload w))
  (:method "toString" :str (w) (current-url-string)))

(loop for (name . part) in *url-parts*
      do (let ((part part))
           (add-member "Location" :getter name
                       (lambda (this)
                         (with-window ((location-window this))
                           (let ((u (current-url)))
                             (js-string (url-component (and (not (stringp u)) u) part))))))
           (add-member "Location" :setter name
                       (lambda (this v)
                         (with-window ((location-window this))
                           (let* ((u (current-url))
                                  (value (str v))
                                  (new (and u (not (stringp u))
                                            (handler-case (url-with-component u part value)
                                              (error () nil)))))
                             (cond ((or (null u) (stringp u) (window-closed *window*))
                                    (setf new nil))
                                   ;; (HTML: setting the hash to the one there is does nothing;
                                   ;; no fragment counts as the empty one)
                                   ((eq part :hash)
                                    (when (and new (equal (clairn/url:url-fragment
                                                           (clairn/url:parse-url new))
                                                          (or (clairn/url:url-fragment u) "")))
                                      (setf new nil)))
                                   ((not (eq part :protocol)))
                                   ((eq (protocol-setter-scheme u value) :failure)
                                    (dom-throw "SyntaxError"
                                               (format nil "'~A' is an invalid protocol." value)))
                                   ((null new))
                                   ;; (only to another HTTP(S) URL)
                                   ((not (member (clairn/url:url-scheme (clairn/url:parse-url new))
                                                 '("http" "https") :test #'string=))
                                    (setf new nil)))
                             ;; (HTML: the Location-object navigate, as href)
                             (when new (location-navigate new))))
                         :undefined))))

(defun location-window (this)
  (let ((d (this-data this)))
    (check-brand this d "Location")
    d))

;; (HTML: every member throws in a document that is not fully active)
(definterface "History" (:type window)
  (:get "length" :num (w)
    (check-fully-active w)
    (funcall (host-history-length (window-host w))))
  (:get "state" :any (w) (check-fully-active w) (or (wdata :history-state w) :null))
  (:get "scrollRestoration" :str (w)
    (check-fully-active w)
    (or (wdata :scroll-restoration w) "auto"))
  (:set "scrollRestoration" (w (v :str))
    (check-fully-active w)
    (setf (wdata :scroll-restoration w) v))
  (:method "pushState" :void (w state &optional unused url) (history-set-state w state url nil))
  (:method "replaceState" :void (w state &optional unused url) (history-set-state w state url t))
  (:method "back" :void (w) (check-fully-active w) (funcall (host-history-go (window-host w)) -1))
  (:method "forward" :void (w) (check-fully-active w) (funcall (host-history-go (window-host w)) 1))
  (:method "go" :void (w &optional (delta :int))
    (check-fully-active w)
    (cond ((not (navigation-allowed-p w)))
          ((zerop delta) (navigation-reload w))
          (t (funcall (host-history-go (window-host w)) delta)))))

(defun url-rewritable-p (document-url target)
  "HTML, can have its URL rewritten: the URL of a document can become TARGET
(URLs) with pushState.  As Chrome, about:blank, about:srcdoc, data: and
javascript: documents can change only their fragment."
  (flet ((u (x) (if (stringp x) (clairn/url:parse-url x) x)))
    (let ((d (u document-url)) (n (u target)))
      (and d n
           (every (lambda (part) (equal (funcall part d) (funcall part n)))
                  (list #'clairn/url:url-scheme #'clairn/url:url-username
                        #'clairn/url:url-password #'clairn/url:url-host #'clairn/url:url-port))
           (or (member (clairn/url:url-scheme n) '("http" "https") :test #'string=)
               (if (string= (clairn/url:url-scheme n) "file")
                   ;; (file: only the query and fragment may change)
                   (equal (clairn/url:url-path-string d) (clairn/url:url-path-string n))
                   (clairn/url:url-equal d n :fragment nil)))))))

(defun check-fully-active (window)
  "HTML: the history of a window whose frame went (its document is no longer
fully active) throws."
  (when (window-closed window)
    (dom-throw "SecurityError" "The document is not fully active.")))

(defun history-set-state (window state url replace)
  (check-fully-active window)
  (let ((state (let ((clairn/js:*structured-clone-for-storage* t))
                 (call-function (property (window-js window) "structuredClone") :undefined state)))
        ;; (HTML: the empty string, as null, keeps the document's URL)
        (new (if (or (nullish url) (equal (str url) "")) (current-url-string) (resolve-url (str url)))))
    (unless new (dom-throw "SecurityError" "The URL is not valid"))
    (unless (url-rewritable-p (current-url-string) new)
      (dom-throw "SecurityError"
                 (format nil "A history state object with URL '~A' cannot be created in a document with URL '~A'."
                         new (current-url-string))))
    (when (and (navigation-allowed-p window)
               ;; the navigate event (Navigation API): it may cancel it, or
               ;; take it over (then it is done)
               (eq (navigation-fire window (if replace :replace :push) new
                                    :same-document t :classic-state state)
                   :continue))
      (let ((*navigation-api-state* :none))
        (navigation-url-update window new (if replace :replace :push) state)))))

;;; ---- storage
;;;
;;; localStorage is kept in the profile (clairn/net:save-profile), in the
;;; file local-storage: a record per item, origin name value.

(defvar *storages* (make-hash-table :test 'equal)
  "(origin . kind) -> a STORAGE; lives as long as the browser runs.")

(defstruct storage (items '()) (kind :session))   ; items: alist name -> value, in order

(defparameter *local-storage-header* "clairn-local-storage 1")

(defvar *local-storage-loaded-from* nil
  "The profile directory whose localStorage is in *STORAGES*.")

(defun ensure-local-storage-loaded ()
  "Add the localStorage of the profile to *STORAGES* the first time it is
used (the origins used since the browser started stay as they are)."
  (let ((dir (clairn/net:profile-directory)))
    (when (and dir (not (equal dir *local-storage-loaded-from*)))
      (setf *local-storage-loaded-from* dir)
      (let ((loaded (make-hash-table :test 'equal)))
        (dolist (record (handler-case
                            (clairn/net:read-records (concat dir "local-storage")
                                                     *local-storage-header*)
                          (error () nil)))
          (when (>= (length record) 3)
            (let ((key (cons (first record) :local)))
              (unless (gethash key *storages*)
                (let ((storage (or (gethash key loaded)
                                   (setf (gethash key loaded) (make-storage :kind :local)))))
                  (push (cons (second record) (third record)) (storage-items storage)))))))
        (maphash (lambda (key storage)
                   (setf (storage-items storage) (nreverse (storage-items storage))
                         (gethash key *storages*) storage))
                 loaded)))))

(defun save-local-storage (dir)
  (let ((origins '()))
    (maphash (lambda (key storage)
               (when (eq (storage-kind storage) :local)
                 (push (cons (car key) (storage-items storage)) origins)))
             *storages*)
    (clairn/net:write-records
     (concat dir "local-storage") *local-storage-header*
     ;; (the items of an origin in their order)
     (loop for (origin . items) in (sort origins #'string< :key #'car)
           append (loop for (name . value) in items collect (list origin name value))))))

(clairn/net:register-profile-part "local-storage" 'save-local-storage)

(defun storage-changed (storage)
  (when (eq (storage-kind storage) :local)
    (clairn/net:profile-changed "local-storage")))

(defun window-storage (kind)
  (let* ((origin (window-origin))
         (key (cons origin kind)))
    ;; (an opaque origin's storage is not kept)
    (when (and (eq kind :local) (string/= origin "null"))
      (ensure-local-storage-loaded))
    (or (gethash key *storages*)
        (setf (gethash key *storages*)
              (make-storage :kind (if (and (eq kind :local) (string/= origin "null"))
                                      :local
                                      :session))))))

(defun storage-set (storage name value)
  (let ((cell (assoc name (storage-items storage) :test #'string=)))
    (if cell
        (setf (cdr cell) value)
        (setf (storage-items storage)
              (append (storage-items storage) (list (cons name value)))))
    (storage-changed storage)))

(defun storage-remove (storage name)
  (when (assoc name (storage-items storage) :test #'string=)
    (setf (storage-items storage)
          (remove name (storage-items storage) :key #'car :test #'string=))
    (storage-changed storage)))

(definterface "Storage"
    (:type storage
     :get (lambda (object key)
            (let ((cell (assoc (if (integerp key) (format nil "~D" key) (lisp-string key))
                               (storage-items (host-object-data object)) :test #'string=)))
              (if cell (js-string (cdr cell)) :absent)))
     :set (lambda (object key value)
            (storage-set (host-object-data object)
                         (if (integerp key) (format nil "~D" key) (lisp-string key))
                         (str value))
            t)
     :delete (lambda (object key)
               (storage-remove (host-object-data object)
                               (if (integerp key) (format nil "~D" key) (lisp-string key)))
               t)
     :own-keys (lambda (object)
                 (mapcar #'car (storage-items (host-object-data object)))))
  (:get "length" :num (s) (length (storage-items s)))
  (:method "key" :str (s (index :int))
    (and (>= index 0) (car (nth index (storage-items s)))))
  (:method "getItem" :str (s (name :str))
    (cdr (assoc name (storage-items s) :test #'string=)))
  (:method "setItem" :void (s (name :str) (value :str)) (storage-set s name value))
  (:method "removeItem" :void (s (name :str)) (storage-remove s name))
  (:method "clear" :void (s)
    (when (storage-items s)
      (setf (storage-items s) '())
      (storage-changed s))))

(defun storage-object (kind)
  (let ((key (if (eq kind :local) :local-storage :session-storage)))
    (or (wdata key)
        (setf (wdata key) (make-host-object (wclass "Storage") (window-storage kind))))))

;;; ---- scrolling and sizes

(defun viewport-size ()
  (funcall (host-viewport-size (window-host *window*))))

(defun device-pixel-ratio (window)
  "devicePixelRatio of WINDOW: its host's, or else the zoom of the page."
  (or (host-device-pixel-ratio (window-host window)) clairn/css:*device-pixel-ratio*))

(defun scroll-position ()
  (funcall (host-scroll-position (window-host *window*))))

(defun scroll-arguments (x y)
  "The left and top that scrollTo(x, y) or scrollTo({left, top}) ask for:
NIL for one that is not given."
  (let ((nx nil) (ny nil))
    (cond ((js-object-p x)
           (let ((left (property x "left")) (top (property x "top")))
             (unless (eq left :undefined) (setf nx (num left)))
             (unless (eq top :undefined) (setf ny (num top)))))
          (t (unless (eq x :undefined) (setf nx (num x)))
             (unless (eq y :undefined) (setf ny (num y)))))
    (when (and nx (nan-p nx)) (setf nx 0))
    (when (and ny (nan-p ny)) (setf ny 0))
    (values nx ny)))

(defun window-scroll-to (x y relative &optional (window *window*))
  "scrollTo(x, y) or scrollTo({left, top, behavior}) of WINDOW; RELATIVE: scrollBy."
  (multiple-value-bind (sx sy) (funcall (host-scroll-position (window-host window)))
    (multiple-value-bind (nx ny) (scroll-arguments x y)
      (scroll-viewport (if nx (if relative (+ sx nx) nx) sx)
                       (if ny (if relative (+ sy ny) ny) sy)
                       (scroll-behavior-option x)
                       window))))

;;; ---- Window

(defun window-named-property (name)
  "Named access on the window: the element whose id (or name) is NAME."
  (let* ((window *window*)
         (document (and window (window-document window)))
         (name (lisp-string name)))
    (if (and document (plusp (length name)))
        (let ((e (get-element-by-id document name)))
          (cond (e (wrap e))
                ((wdata :frames window)
                 (let ((frame (find-if (lambda (w)
                                         (equal (get-attribute (wdata :frame-element w) "name")
                                                name))
                                       (connected-frames window))))
                   (if frame (window-js-for frame *window*) :absent)))
                (t :absent)))
        :absent)))

(definterface "Window" (:parent "EventTarget" :type window)
  (:get "document" :node (w) (window-document w))
  (:get "location" :any (w)
    (or (wdata :location w) (setf (wdata :location w) (make-host-object (wclass "Location") w))))
  (:set "location" (w (v :str)) (location-navigate v))
  (:get "history" :any (w)
    (or (wdata :history w) (setf (wdata :history w) (make-host-object (wclass "History") w))))
  (:get "localStorage" :any (w) (storage-object :local))
  (:get "sessionStorage" :any (w) (storage-object :session))
  (:get "customElements" :any (w) (custom-element-registry))
  (:get "event" :any (w)
    (let ((e (wdata :current-event w))) (if e (event-js e) :undefined)))
  (:get "innerWidth" :num (w) (nth-value 0 (viewport-size)))
  (:get "innerHeight" :num (w) (nth-value 1 (viewport-size)))
  ;; (the window's own size, in device px: the zoom of the page does not change it)
  (:get "outerWidth" :num (w) (round (* (nth-value 0 (viewport-size)) (device-pixel-ratio w))))
  (:get "outerHeight" :num (w)
    (+ 36 (round (* (nth-value 1 (viewport-size)) (device-pixel-ratio w)))))
  (:get "scrollX" :num (w) (round-px (nth-value 0 (scroll-position))))
  (:get "scrollY" :num (w) (round-px (nth-value 1 (scroll-position))))
  (:get "pageXOffset" :num (w) (round-px (nth-value 0 (scroll-position))))
  (:get "pageYOffset" :num (w) (round-px (nth-value 1 (scroll-position))))
  (:get "screenX" :num (w) 0) (:get "screenY" :num (w) 0)
  (:get "screenLeft" :num (w) 0) (:get "screenTop" :num (w) 0)
  (:get "devicePixelRatio" :num (w) (device-pixel-ratio w))
  (:get "length" :num (w) (if (window-closed w) 0 (length (connected-frames w))))
  (:get "closed" :bool (w)
    (let ((context (window-context w)))
      (if context (context-closed context) (window-closed w))))
  (:get "isSecureContext" :bool (w) t)
  (:get "crossOriginIsolated" :bool (w) nil)
  (:get "origin" :str (w) (window-origin))
  (:get "originAgentCluster" :bool (w) (origin-keyed-p w))
  ;; (null for a script of another origin than the document of the frame)
  (:get "frameElement" :node (w)
    (let ((parent (wdata :parent-window w)))
      (and parent (or (null *window*) (same-origin-windows-p parent *window*))
           (wdata :frame-element w))))
  (:get "name" :str (w)
    (let ((context (window-context w)))
      (if context (context-name context) (or (wdata :name w) ""))))
  (:set "name" (w (v :str))
    (let ((context (window-context w)))
      (if context (setf (context-name context) v) (setf (wdata :name w) v))))
  (:get "status" :str (w) (or (wdata :status w) ""))
  (:set "status" (w (v :str)) (setf (wdata :status w) v))
  (:method "setTimeout" :num (w handler &optional delay &rest args)
    (set-window-timer (timer-callback handler args) (timer-delay delay) nil w))
  (:method "setInterval" :num (w handler &optional delay &rest args)
    (let ((delay (timer-delay delay))
           (callback (timer-callback handler args))
           (id nil))
      (setf id (set-window-timer
                (lambda ()
                  (let ((before (wdata :terminations w)))
                    (funcall callback)
                    ;; a callback that had to be stopped is not called again
                    (unless (eql before (wdata :terminations w))
                      (clairn/loop:clear-timer (window-loop w) id))))
                delay (max 4 delay) w))))
  (:method "clearTimeout" :void (w &optional id)
    (unless (nullish id) (clairn/loop:clear-timer (window-loop w) (int id))))
  (:method "clearInterval" :void (w &optional id)
    (unless (nullish id) (clairn/loop:clear-timer (window-loop w) (int id))))
  (:method "requestAnimationFrame" :num (w (callback :fn))
    (unless callback (js-type-error "requestAnimationFrame: the callback is not a function"))
    (let ((id (incf (gethash :animation-frame-id (window-data w) 0))))
      (push (cons id callback) (wdata :animation-frame-callbacks w))
      (request-rendering-update w)
      id))
  (:method "cancelAnimationFrame" :void (w &optional id)
    (unless (nullish id)
      (let* ((id (int id))
             (cell (or (assoc id (wdata :animation-frame-callbacks w))
                       ;; (one of the frame that runs now)
                       (assoc id (wdata :running-animation-frame-callbacks w)))))
        (when cell
          (setf (cdr cell) nil
                (wdata :animation-frame-callbacks w)
                (delete cell (wdata :animation-frame-callbacks w)))))))
  (:method "getComputedStyle" :any (w (element :node!) &optional (pseudo :str?))
    (unless (element-p element) (js-type-error "getComputedStyle: the argument is not an Element"))
    (computed-style-object element pseudo))
  (:method "scrollTo" :void (w &optional x y) (window-scroll-to x y nil))
  (:method "scroll" :void (w &optional x y) (window-scroll-to x y nil))
  (:method "scrollBy" :void (w &optional x y) (window-scroll-to x y t))
  (:method "alert" :void (w &optional message)
    (funcall (host-alert (window-host w)) (if (eq message :undefined) "" (str message))))
  (:method "confirm" :bool (w &optional message)
    (funcall (host-confirm (window-host w)) (if (eq message :undefined) "" (str message))))
  (:method "prompt" :str (w &optional message default)
    (funcall (host-prompt (window-host w)) (if (eq message :undefined) "" (str message))
             (if (eq default :undefined) "" (str default))))
  (:method "open" :any (w &optional url target features)
    (open-window-from-script w (if (eq url :undefined) nil (str url))
                             (if (eq target :undefined) nil (str target))
                             (if (eq features :undefined) nil (str features))))
  (:method "close" :void (w) (close-window-from-script w))
  (:method "stop" :void (w)
    ;; (HTML: it aborts the parser of the document that loads; then
    ;; document.open does nothing.  The parser itself goes on here.)
    (when (and (window-parser w) (not (wdata :script-created w)))
      (setf (wdata :parser-aborted w) t))
    ;; (and the navigation that the navigate event is for: Navigation API)
    (when (wdata :nav-history w)
      (with-window (w) (call-helper "navStop"))))
  (:method "focus" :void (w)
    ;; (a frame in the page of the caller gets the focus: Chrome)
    (if (and (wdata :parent-window w) *calling-window*
             (not (eq *calling-window* w))
             (eq (top-window *calling-window*) (top-window w)))
        (focus-frame-from-script w)
        (focus-window-from-script w)))
  (:method "blur" :void (w) nil)
  (:method "print" :void (w) nil)
  (:method "moveTo" :void (w) nil) (:method "moveBy" :void (w) nil)
  (:method "resizeTo" :void (w) nil) (:method "resizeBy" :void (w) nil)
  (:method "captureEvents" :void (w) nil) (:method "releaseEvents" :void (w) nil)
  (:method "postMessage" :void (w message &rest args)
    ;; (serialized in the realm of W, whose method this is; the message is
    ;; dropped when W's origin is not the target origin when it arrives)
    (let* ((prepared (js-array-to-vector
                      (call-helper "windowPostMessage" message (js-list args))))
           (source (or *calling-window* w))
           (origin (window-origin source))
           (target (str (svref prepared 2)))
           (target (cond ((string= target "*") nil)
                         ((string= target "/") origin)
                         (t target))))
      (queue-task (lambda ()
                    (when (or (null target) (string= target (window-origin w)))
                      (let* ((failed nil)
                             (received (catching-js-exceptions
                                           ;; (HTML: a WebAssembly.Module does not
                                           ;; go to another agent cluster)
                                           ((let ((clairn/js:*structured-clone-for-storage*
                                                    (not (same-agent-cluster-p source w))))
                                              (call-helper "receiveMessage" (svref prepared 0)
                                                           (svref prepared 1))))
                                         (lambda (e) (declare (ignore e)) (setf failed t)))))
                        (if failed
                            (fire-event w "messageerror" :iface "MessageEvent"
                                        :fields (list "origin" (js-string origin)
                                                      "source" (window-js-for source w)))
                            (let ((received (js-array-to-vector received)))
                              (fire-event w "message" :iface "MessageEvent"
                                          :fields (list "data" (svref received 0)
                                                        "origin" (js-string origin)
                                                        "source" (window-js-for source w)
                                                        "ports" (svref received 1))))))))
                  w))))

(define-event-handlers "Window" *global-event-handlers*)
(define-event-handlers "Window"
  '("afterprint" "beforeprint" "beforeunload" "hashchange" "languagechange" "message"
    "messageerror" "offline" "online" "pagehide" "pageshow" "popstate" "rejectionhandled"
    "storage" "unhandledrejection" "unload" "devicemotion" "deviceorientation"
    "appinstalled" "beforeinstallprompt"))

;;; ---- natives used by the prelude

(defnative "clipboardRead" () (js-string (clairn/platform:clipboard-text)))
(defnative "clipboardWrite" ((text :str))
  (clairn/platform:set-clipboard-text text)
  :undefined)

(defnative "now" () (js-number (- (now-ms) (window-start-time *window*))))
(defnative "timeOrigin" () (js-number (window-start-time *window*)))
(defnative "userAgent" () (js-string (host-user-agent (window-host *window*))))
(defnative "viewportWidth" () (jnum (nth-value 0 (viewport-size))))
(defnative "viewportHeight" () (jnum (nth-value 1 (viewport-size))))

(defnative "mediaMatches" ((query :str))
  (multiple-value-bind (width height) (viewport-size)
    (let ((clairn/css/media::*media-width* (coerce width 'double-float))
          (clairn/css/media::*media-height* (coerce height 'double-float)))
      (jbool (handler-case
              (clairn/css:media-matches-p (clairn/css:component-values-from-string query)) (error () nil))))))

(defnative "cssSupports" ((property :str) &optional value)
  (jbool
   (handler-case
    (if (eq value :undefined)
        (clairn/css:supports-condition-p (clairn/css:component-values-from-string property))
        (or (string-prefix-p "--" property)
            (clairn/css:parse-property-value
             (ascii-downcase property)
             (clairn/css:component-values-from-string (str value))))) (error () nil))))

(defnative "cssRegisterProperty" ((name :str) (syntax :str) (inherits :bool) &optional initial)
  ;; CSS.registerProperty(): kept in the plist of the document, where
  ;; clairn/css/cascade::registered-properties finds it (above @property)
  (let ((document (window-document *window*)))
    (unless (string-prefix-p "--" name)
      (dom-throw "SyntaxError" "The name provided is not a custom property name."))
    (when (find name (getf (node-plist document) :registered-properties)
                :key #'clairn/css:registered-name :test #'string=)
      (dom-throw "InvalidModificationError" "The name provided has already been registered."))
    (let ((registered (clairn/css:build-registered-property
                       name syntax inherits
                       (and (not (eq initial :undefined))
                            (clairn/css:component-values-from-string (str initial))))))
      (case registered
        (:syntax (dom-throw "SyntaxError" "The syntax provided is not a valid custom property syntax."))
        (:initial (dom-throw "SyntaxError"
                             (if (eq initial :undefined)
                                 "An initial value must be provided if the syntax is not '*'"
                                 "The initial value provided does not parse for the given syntax.")))
        (:dependent (dom-throw "SyntaxError" "The initial value provided is not computationally independent.")))
      (setf (getf (node-plist document) :registered-properties)
            (append (getf (node-plist document) :registered-properties) (list registered)))
      (incf (window-version *window*))
      (invalidate :sheets nil :rules)
      :undefined)))

(defnative "cssEscape" ((ident :str))
  (js-string (with-output-to-string (out) (clairn/css:css-escape-ident ident out))))

(defun handler-target-data (this)
  "The event target of THIS for an on* property of a class of the prelude:
an instance, or a global object; another object (the prototype) throws,
which THIS-DATA would take for the current window."
  (when (and (js-object-p this) (not (host-object-p this))
             (not (eq this (window-js *window*)))
             (eq (this-data this) *window*))
    (js-type-error "Illegal invocation"))
  (event-target-data this))

(defnative "setHandlers" (prototype types)
  ;; give a class of the prelude its on* properties (WebIDL: enumerable)
  (dolist (type (mapcar #'str (js-array-to-list types)))
    (let ((type (intern-name type)))
      (define-accessor prototype (concat "on" type)
        (lambda (this) (get-handler (handler-target-data this) type))
        (lambda (this value) (set-handler (handler-target-data this) type value)))))
  :undefined)

(defnative "queueTask" ((function :fn))
  (when function
    (queue-task (lambda () (call-reporting function :undefined))))
  :undefined)

(defnative "taskQueuer" ()
  ;; a function that queues a task of this window (whatever window calls it)
  (let ((window *window*))
    (make-function "" 1
                   (lambda (this args)
                     (declare (ignore this))
                     (let ((function (arg args 0)))
                       (queue-task (lambda () (call-reporting function :undefined)) window))
                     :undefined))))

(defnative "randomBytes" ((n :int))
  (clairn/js:make-uint8-array (clairn/platform:random-octets (max 0 (min n 65536)))))

(defnative "parseURL" ((string :str) &optional base)
  ;; -> [href, protocol, username, password, host, hostname, port, pathname, search, hash, origin]
  (let* ((base-url (and (not (nullish base))
                        (or (handler-case (clairn/url:parse-url (str base)) (error () nil))
                            (return-from %native :null))))
         (url (handler-case (clairn/url:parse-url string base-url) (error () nil))))
    (if url
        (js-list (mapcar (lambda (part) (js-string (url-component url part)))
                         '(:href :protocol :username :password :host :hostname :port
                           :pathname :search :hash :origin)))
        :null)))

;; (URLPattern: src/script/urlpattern.js, which the prelude evaluates the
;; first time a script uses it)
(defnative "urlPatternModule" ()
  (evaluate *urlpattern-source* :name "clairn:urlpattern"))

(defnative "setURLPart" ((href :str) (part :str) (value :str))
  (let* ((url (clairn/url:parse-url href))
         (key (cdr (assoc part *url-parts* :test #'string=)))
         (new (and url key (handler-case (url-with-component url key value) (error () nil)))))
    (if new (js-string new) :null)))

(defnative "resolveURL" ((string :str))
  (jstr (resolve-url string)))

(defun form-encode (pairs)
  "application/x-www-form-urlencoded serialization of PAIRS ((name . value) ...)."
  (with-output-to-string (out)
    (let ((first t))
      (flet ((component (string)
               ;; the form set leaves no space; a space is written as +
               (let ((encoded (clairn/url:percent-encode string :form)) (i 0))
                 (loop while (< i (length encoded))
                       do (cond ((and (char= (char encoded i) #\%) (< (+ i 2) (length encoded))
                                      (char= (char encoded (+ i 1)) #\2)
                                      (char= (char encoded (+ i 2)) #\0))
                                 (write-char #\+ out)
                                 (incf i 3))
                                ((char= (char encoded i) #\Space) (write-char #\+ out) (incf i))
                                (t (write-char (char encoded i) out) (incf i)))))))
        (dolist (pair pairs)
          (if first (setf first nil) (write-char #\& out))
          (component (car pair))
          (write-char #\= out)
          (component (cdr pair)))))))

(defnative "encodeForm" (pairs)
  ;; [[name, value], ...] -> application/x-www-form-urlencoded
  (js-string (form-encode
              (mapcar (lambda (pair)
                        (let ((v (js-array-to-vector pair)))
                          (cons (str (svref v 0)) (str (svref v 1)))))
                      (js-array-to-list pairs)))))

(defnative "textareaHardValue" ((element :node!))
  ;; the value of a textarea with wrap=hard as it is sent: an LF where its
  ;; text wraps (HTML: the textarea wrapping transformation).  The offsets
  ;; are in the laid out text, which leaves out the line breaks.
  (let ((value (control-value element))
         (offsets (metric element :soft-wraps)))
    (js-string
     (if (and (consp offsets) (find-if #'integerp offsets))
         (with-output-to-string (out)
           (let ((k 0))                 ; offset in the laid out text
             (dotimes (i (length value))
               (let ((c (char value i)))
                 (cond ((char= c #\Newline) (write-char c out))
                       (t
                        (when (and (member k offsets) (plusp i)
                                   (char/= (char value (1- i)) #\Newline))
                          (write-char #\Newline out))
                        (write-char c out)
                        (incf k)))))))
         value))))

(defnative "decodeForm" ((string :str))
  (js-list
   (loop for part in (split-string string #\& :omit-empty t)
         collect (let* ((eq (position #\= part))
                        (name (substitute #\Space #\+ (subseq part 0 eq)))
                        (value (if eq (substitute #\Space #\+ (subseq part (1+ eq))) "")))
                   (js-list (list (js-string (clairn/url:percent-decode-to-string name))
                                  (js-string (clairn/url:percent-decode-to-string value))))))))

(defnative "parseHTML" ((markup :str) (type :str))
  (let* ((window *window*)
         (xml (not (string= type "text/html")))
         (document (clairn/html:parse-html markup :url (document-url (window-document window))
                                                :shadow-roots nil)))
    (setf (document-content-type document) type)
    (when xml (setf (getf (node-plist document) :xml) t))
    (watch-document window document)
    (wrap document)))

(defnative "serializeNode" ((node :node!))
  (js-string (if (document-p node) (inner-html node) (outer-html node))))

(defnative "currentWindow" () (window-js *window*))


;;; ---- making a window

(defvar *prelude-function* nil "Set by prelude.lisp: (lambda (window host-object)).")

(defparameter *replaceable-window-attributes*
  '("event" "innerWidth" "innerHeight" "outerWidth" "outerHeight" "scrollX" "scrollY"
    "pageXOffset" "pageYOffset" "screenX" "screenY" "screenLeft" "screenTop"
    "devicePixelRatio" "length" "origin")
  "The read-only attributes of Window that are [Replaceable] (Web IDL).")

(defun replacing-setter (global name)
  "The setter of the [Replaceable] attribute NAME of GLOBAL: the value
assigned takes its place, as a plain property."
  (lambda (this value)
    (declare (ignore this))
    (define-property global name value :enumerable t :writable t :configurable t)))

(defun install-global (window &optional worker)
  "The members of Window as own properties of the global object of WINDOW.
WORKER: the global of a worker, which has no window, frames or opener."
  (let ((global (window-js window))
         (iface (gethash "Window" *ifaces*))
         (proto (host-class-prototype (wclass "Window" window))))
    (setf (object-prototype global) proto)
    ;; the members of a global interface are own properties of the global object
    (dolist (m (iface-members iface))
      (destructuring-bind (kind name a b) m
        (ecase kind
          (:prop
           (define-accessor global name a
             (or b (and (member name *replaceable-window-attributes* :test #'string=)
                        (replacing-setter global name))))
           (delete-property proto name))
          (:method (define-method global name b a)
           (delete-property proto name))
          ((:static :static-get :const) nil))))
    (dolist (name (if worker '("self") '("window" "self" "frames" "parent" "top")))
      (define-property global name global :enumerable t
                                          :writable (not (string= name "window"))
                                          :configurable (not (string= name "window"))))
    (unless worker
      (define-property global "opener" :null :enumerable t)
      ;; (a function of this window called while another is current, as
      ;; by an event of a frame, finds the names of this one)
      (setf (realm-hook (window-realm window) :global-missing)
            (lambda (name) (with-window (window) (window-named-property name)))))))

(defvar *navigation-controller* :none
  "While a navigation makes its window: the service worker that controls it
\(or NIL), as SERVICE-WORKER-FOR-NAVIGATION gave it.  :NONE: not a
navigation (the window takes the controller of its parent when it is
about:blank).")

(defvar *navigation-client-id* nil
  "While a navigation that a service worker controls makes its window: the
id that the window takes as a client (the resultingClientId of the fetch
event), or NIL.")

(defun make-window (document &key (host (make-host)) (loop (clairn/loop:make-event-loop)) url
                               parent worker (scripts t))
  "A window for DOCUMENT: a new realm with the DOM and the Web APIs.
PARENT: the window of which this one is a frame.  WORKER: the window is the
global of a worker (worker.lisp) on LOOP, which belongs to its page.
SCRIPTS: when NIL, the scripts of the document do not run (as JavaScript
turned off): its script elements, event handler attributes and javascript:
URLs; what the user does goes through the window all the same."
  (let* ((realm (make-realm))
         (window (%make-window :realm realm :document document :loop loop :host host
                               :url (or url (document-url document))
                               :start-time (now-ms))))
    (setf (window-js window) (global-object realm)
          ;; (also for a document that no parser loads: the initial
          ;; about:blank of a frame, whose scripts a parent inserts)
          (module-loader realm) #'load-module)
    (unless scripts (setf (wdata :scripts-off window) t))
    (with-window (window)
      (install-interfaces window)
      (install-global window worker)
      (let ((host-object (make-js-object)))
        ;; (a function of the prelude of this window called by the script of
        ;; another, a frame's or its parent's, works for this window: its
        ;; animations, its document)
        (dolist (native *natives*)
          (let ((function (second native)))
            (define-method host-object (first native) (third native)
                           (lambda (this args)
                             (if (eq *window* window)
                                 (funcall function this args)
                                 (with-window (window) (funcall function this args)))))))
        (when *prelude-function*
          (funcall *prelude-function* window host-object)))
      (install-realm-hooks window))
    (unless worker (set-initial-controller window parent))
    (cond (worker)
          (parent
           (setf (wdata :parent-window window) parent)
           (push window (wdata :frames parent))
           ;; (HTML: the windows of a page share one microtask queue, that
           ;; of the top window here)
           (setf (realm-hook realm :microtask-realm) (window-realm parent))
           (with-window (window)
             ;; (their WindowProxy, asked for when a script reads them: the
             ;; tab of the top is not there yet)
             (let ((global (window-js window)))
               ;; (null once the window has no browsing context: its
               ;; frame, or one around it, was removed)
               (define-accessor global "top"
                 (lambda (this)
                   (declare (ignore this))
                   (if (window-detached-p window)
                       :null
                       (window-js-for (top-window window) window))))
               (define-accessor global "parent"
                 (lambda (this)
                   (declare (ignore this))
                   (if (window-detached-p window)
                       :null
                       (window-js-for parent window)))
                 (replacing-setter global "parent")))))
          (t
           (setf (clairn/loop::event-loop-after-task loop)
                 (lambda ()
                   (unless (window-closed window)
                     (with-window (window) (microtask-checkpoint window)))))))
    (watch-document window document t)
    window))

(defvar *load-frames* t
  "When true, the documents of iframes are fetched and their scripts run.")

(defparameter *frame-depth-limit* 3)

(defun window-depth-in-frames (window)
  (loop for w = window then (wdata :parent-window w)
        while (wdata :parent-window w)
        count t))

(defun make-frame-window (element document &optional headers)
  "A window for DOCUMENT in the iframe ELEMENT of the current window; it
replaces the window that the frame had.  HEADERS: those of the response
of DOCUMENT (APPLY-DOCUMENT-POLICIES)."
  (let* ((parent *window*)
         (old (getf (node-plist element) :content-window))
         (host (or (funcall (host-frame-host (window-host parent)) element document)
                   (make-host :fetch (host-fetch (window-host parent))
                              :user-agent (host-user-agent (window-host parent))))))
    ;; (HTML: the Window of the initial about:blank stays for a document of
    ;; its origin that replaces it)
    (when (and old (not (reuse-initial-window-p old element document headers parent)))
      ;; (the document that the frame showed is unloaded: pagehide, unload)
      (unless (window-closed old) (unload-window old))
      (destroy-window old)
      (setf (wdata :frames parent) (remove old (wdata :frames parent))))
    ;; the frame navigates itself; its pushState, fragments and navigations
    ;; are entries of the joint session history, which the top-level page
    ;; keeps (HOST-FRAME-HISTORY); it has no title of its own
    (setf (host-navigate host)
          (lambda (url &rest keys &key download replace reload method body content-type
                                      referrer referrer-policy
                   &allow-other-keys)
            (unless (window-closed parent)
              (cond
                ((null url)
                 ;; (window.stop(), or a navigation that the scripts took
                 ;; over: the document that the frame loads does not come)
                 (incf (getf (node-plist element) :frame-generation 0))
                 (with-window (parent) (frame-stopped-delaying-load element)))
                (download
                  ;; (a link with the download attribute: as Chrome, the
                  ;; browser saves the file and the frame stays; the
                  ;; frame's document is the referrer)
                  (apply (host-navigate (window-host parent)) url
                         :referrer (document-url document) keys))
                (t
                  (let ((posted (getf (node-plist element) :frame-request)))
                    (with-window (parent)
                      (load-frame-url
                       element url nil (if replace :replace :push)
                       (append
                        (cond (method (list :method method :body body
                                            :content-type content-type))
                              ;; (the reload of a form submission sends it again)
                              ((and reload posted (string= (first posted) url))
                               (list :method (second posted) :body (third posted)
                                     :content-type (cdr (assoc "Content-Type" (fourth posted)
                                                               :test #'string=))
                                     :reload t))
                              (reload (list :reload t)))
                        ;; (the document that navigates is the referrer)
                        (and referrer (list :referrer referrer
                                            :referrer-policy referrer-policy))))))))))
          (host-history-push host) (lambda (url replace state)
                                     (let ((window (getf (node-plist element) :content-window)))
                                       (when (and window (eq (window-host window) host))
                                         (frame-history-step window url replace state))))
          (host-history-go host) (lambda (delta)
                                   (unless (window-closed parent)
                                     (funcall (host-history-go (window-host parent)) delta)))
          (host-history-go-to host) (lambda (nav &optional allowed canceled)
                                      (let ((go-to (host-history-go-to (window-host parent))))
                                        (and go-to (not (window-closed parent))
                                             (funcall go-to nav allowed canceled))))
          (host-frame-history host) (lambda (&rest arguments)
                                      (unless (window-closed parent)
                                        (apply (host-frame-history (window-host parent))
                                               arguments)))
          (host-frame-removed host) (let ((own (host-frame-removed host)))
                                      ;; (the history entries of a frame of
                                      ;; the frame are those of the page: the
                                      ;; top window is told, found by a loop)
                                      (lambda (frame-element)
                                        (funcall own frame-element)
                                        (let ((top parent))
                                          (loop for up = (wdata :parent-window top)
                                                while (and up (not (window-closed up)))
                                                do (setf top up))
                                          (unless (window-closed top)
                                            (funcall (host-frame-removed (window-host top))
                                                     frame-element)))))
          (host-frame-entry host) (lambda (path)
                                    (unless (window-closed parent)
                                      (funcall (host-frame-entry (window-host parent)) path)))
          (host-title-changed host) (lambda ()))
    (if (and old (not (window-closed old)))
        (setup-frame-window old element document host headers parent old t)
        (setup-frame-window (make-window document :host host :loop (window-loop parent)
                                                   :url (document-url document) :parent parent)
                            element document host headers parent old nil))))

(defun window-detached-p (window)
  "True when WINDOW, a frame's, or a window around it is no longer shown."
  (loop for w = window then (wdata :parent-window w)
        while w
        thereis (window-closed w)))

(defun reuse-initial-window-p (old element document headers parent)
  "HTML (initialize the document object): the window OLD of the iframe
ELEMENT, which shows its initial about:blank, is that of the new DOCUMENT,
whose origin is the same."
  (let ((url (document-url document))
        (old-document (window-document old)))
    (and (not (window-closed old))
         (getf (node-plist old-document) :initial-about-blank)
         (not (getf (node-plist old-document) :reused))
         url (not (stringp url))
         (member (clairn/url:url-scheme url) '("http" "https") :test #'string=)
         (not (member :origin (frame-creation-sandbox-flags element parent)))
         (not (member :origin (csp-sandbox-flags headers)))
         (stringp (window-origin-key old))
         (string= (clairn/url:url-origin url) (window-origin old)))))

(defun reuse-frame-window (window document host)
  "WINDOW, of the initial about:blank of a frame, is that of DOCUMENT now:
what belonged to the old document goes (its frames, the state of its
parser, its focus, its entries); what belongs to the window stays (its
global object and what the scripts put there, its Location, History and
Navigation, its name, its custom elements)."
  (let ((old-document (window-document window)))
    (setf (getf (node-plist old-document) :reused) t)
    (dolist (frame (wdata :frames window))
      (unless (window-closed frame) (destroy-window frame)))
    (setf (document-mutation-hook old-document) nil)
    (dolist (key '(:frames :history :ancestor-origins-list :ancestor-origins-gone
                   :load-event-finished :history-state :frame-entry :nav-load-entry
                   :nav-document-token :nav-activation :parser-running :parser-aborted
                   :blocking-scripts :deferred-scripts :async-scripts :ordered-scripts
                   :script-created :load-waiting :load-pending :images-delaying-load :frames-delaying-load
                   :unloading :unload-counter :hover :hover-stale :active-chain :focus-chain
                   :focus-hosts :focus-start :pressed-node :selection :selection-dirty :sheet-links
                   :lazy-images :scrolled-elements :opaque-elements :written-depth
                   :ignore-destructive-writes :indexed-frames :computed-names
                   :history-restoring :held-scrollends :smooth-scrolls))
      (remhash key (window-data window)))
    (setf (window-document window) document
          (window-url window) (document-url document)
          (window-host window) host
          (window-ready-state window) "loading"
          (window-focus window) nil
          (window-current-script window) nil
          (window-parser window) nil)
    (watch-document window document t)))

(defun setup-frame-window (window element document host headers parent old reused)
  "The rest of MAKE-FRAME-WINDOW: WINDOW is the frame's, for DOCUMENT (REUSED:
it was OLD, that of the initial about:blank)."
  (when reused
    (reuse-frame-window window document host)
    (reset-initial-controller window parent))
  (let ((traversal (getf (node-plist element) :frame-traversal)))
      ;; (its sandboxing flags and agent cluster, before anything asks
      ;; for its origin)
      (add-sandbox-flags window (frame-creation-sandbox-flags element parent))
      (apply-document-policies window headers)
      (setf (wdata :frame-element window) element
            (wdata :ancestor-origins window) (frame-ancestor-origins window parent element))
      ;; the name of the browsing context: the name attribute of the iframe,
      ;; and it stays when the frame navigates (a safeframe of ads reads
      ;; its creative from window.name)
      (setf (wdata :name window)
            (if old (or (wdata :name old) "") (or (get-attribute element "name") "")))
      (setf (getf (node-plist element) :content-window) window)
      ;; the document of a history entry that the user went back or forward
      ;; to (TRAVERSE-FRAME) is that entry's, with its state; any other is new
      (cond ((and traversal (= (third traversal)
                               (getf (node-plist element) :frame-generation 0)))
             (remf (node-plist element) :frame-traversal)
             (setf (getf (node-plist element) :frame-key) (first traversal)
                   (wdata :history-state window) (second traversal)
                   ;; (its frames go to their entries too: FRAME-ENTRY-TO-RESTORE)
                   (wdata :history-restoring window) t))
            ;; (with the request of a form submission, which going back
            ;; or forward to the entry sends again)
            (t (setf (getf (node-plist element) :frame-key)
                     (list :document (getf (node-plist element) :frame-request)))))
      ;; its entry of the Navigation API (the navigable is the iframe)
      (let ((kind (getf (node-plist element) :nav-load))
            (target (and traversal
                         (= (third traversal) (getf (node-plist element) :frame-generation 0))
                         (fourth traversal))))
        (remf (node-plist element) :nav-load)
        (setf (getf (node-plist element) :nav-history)
              (navigation-init window (getf (node-plist element) :nav-history)
                               (if (and (eq kind :traverse) (null target)) :replace kind)
                               target)))
      (setf (wdata :frame-entry window)
            (list (clairn/url:url-string (document-url document))
                  (or (wdata :history-state window) :null)
                  (window-nav-entry window)))
      (funcall (host-window-created host) window)
      (sync-frame-properties parent)
      window))

(defun sync-frame-properties (window)
  "window[0], window[1] ... and window[name]: the frames of WINDOW."
  (let ((global (window-js window)) (i 0))
    (dolist (frame (connected-frames window))
      (setf (property global i) (window-js-for frame window))
      (incf i)
      (let ((name (get-attribute (wdata :frame-element frame) "name")))
        (when (and name (plusp (length name))
                   (not (has-property-p global name)))
          (let ((element (wdata :frame-element frame)))
            (define-accessor global name
              (lambda (this)
                (declare (ignore this))
                (let ((w (getf (node-plist element) :content-window)))
                  (if (and w (connected-p element) (not (window-closed window)))
                      (window-js-for w window)
                      :undefined))))))))
    ;; the indices of frames that went
    (loop for j from i below (or (wdata :indexed-frames window) 0)
          do (delete-property global j))
    (setf (wdata :indexed-frames window) i)))

;;; (HTML) location.ancestorOrigins: the origins of the documents the frame
;;; is in, from its parent to the top, as they were when its document was
;;; made.  An iframe whose referrerpolicy (as it was when the navigation
;;; began) would send no referrer to the document hides its parent's
;;; origin: "null", and so the origins after it that are its own (those of
;;; the documents of that origin the parent is in, up to another).

(defun frame-referrer-policy (element)
  "The referrerpolicy attribute of the iframe ELEMENT as a policy (\"\" when
none or not one); a frame or an object has none."
  (let ((value (and (eq (element-local-name element) (load-time-value (intern-name "iframe")))
                    (eq (element-namespace element) :html)
                    (get-attribute element "referrerpolicy"))))
    (if value
        (find (ascii-downcase value)
              '("no-referrer" "no-referrer-when-downgrade" "same-origin" "origin"
                "strict-origin" "origin-when-cross-origin" "strict-origin-when-cross-origin"
                "unsafe-url")
              :test #'string=)
        "")))

(defun snapshot-frame-referrer-policy (element)
  "The navigation of the frame ELEMENT begins: the referrer policy of its
container goes with it (HTML: beginning navigation), and so does its
sandboxing flag set (FRAME-CREATION-SANDBOX-FLAGS)."
  (setf (getf (node-plist element) :frame-referrer-policy)
        (or (frame-referrer-policy element) "")
        (getf (node-plist element) :frame-sandbox-flags)
        (frame-sandbox-attribute-flags element)))

(defun frame-ancestor-origins (window parent element)
  "The ancestor origins of the frame WINDOW, of PARENT and in ELEMENT: a
list of (serialized origin . origin key), from the parent up."
  (let* ((policy (or (getf (node-plist element) :frame-referrer-policy)
                     (frame-referrer-policy element) ""))
         (parent-key (window-origin-key parent))
         (key (window-origin-key window))
         (downgrade (and (string-prefix-p "https:" (window-origin parent))
                         (not (string-prefix-p "https:" (window-origin window)))))
         (mask (cond ((string= policy "no-referrer"))
                     ((string= policy "same-origin") (not (equal key parent-key)))
                     ((member policy '("strict-origin" "strict-origin-when-cross-origin"
                                       "no-referrer-when-downgrade")
                              :test #'string=)
                      downgrade)))
         (above (wdata :ancestor-origins parent)))
    (if mask
        (cons (cons "null" (vector))
              (loop for rest on above
                    while (equal (cdr (first rest)) parent-key)
                    collect (cons "null" (vector)) into masked
                    finally (return (append masked rest))))
        (cons (cons (window-origin parent) parent-key) above))))

(defun frame-window (element)
  "The window of the iframe ELEMENT (an about:blank document until its own is loaded)."
  (or (getf (node-plist element) :content-window)
      (let ((document (build-html-document nil)))
        ;; (of the origin of the parent, as the about:blank of a src)
        (setf (document-url document) (clairn/url:parse-url "about:blank")
              (getf (node-plist document) :fallback-base) (document-base (window-document *window*))
              (getf (node-plist document) :creator-origin) (window-origin *window*)
              (getf (node-plist document) :creator-key) (window-origin-key *window*)
              (getf (node-plist document) :creator-document) (origin-domain-document *window*)
              ;; (the initial about:blank: the Navigation API leaves it out)
              (getf (node-plist document) :initial-about-blank) t)
        (let ((window (make-frame-window element document)))
          (setf (window-ready-state window) "complete")
          window))))

(defun frame-history-step (window url replace state)
  "The frame WINDOW changed the URL or state of its entry (REPLACE) or added
one: the joint session history is told, with the entry before."
  (let* ((element (wdata :frame-element window))
         (old (or (wdata :frame-entry window) (list url :null)))
         (key (getf (node-plist element) :frame-key))
         (nav (window-nav-entry window)))
    (setf (wdata :frame-entry window) (list url state nav))
    (funcall (host-frame-history (window-host window))
             element url replace state key (first old) (second old) key
             nav (third old))))

(defun frame-navigation-history (element history)
  "How the navigation of the iframe ELEMENT to a new document, which starts
now, goes into the session history: HISTORY (:push, :replace or NIL, none)
as asked; as HTML, a frame that shows its initial about:blank is replaced;
as Chrome, so is one whose document has not finished its load event (and
pageshow), unless the user just did something or it follows a link (a
click, also a script's: LocalFrame::NavigationShouldReplaceCurrentHistoryEntry
leaves out kAnchorClick; WPT joint-session-history-only-fully-active)."
  (let ((old (getf (node-plist element) :content-window)))
    (cond ((or (null history) (null old) (window-closed old)) nil)
          ((or (string= (clairn/url:url-string (document-url (window-document old)))
                        "about:blank")
               (and (not (wdata :load-event-finished old))
                    (not *following-hyperlink*)
                    (not (user-activation-p old))))
           :replace)
          (t history))))

(defun load-frame-document (element html url &optional history content-type xml headers)
  "Parse HTML as the new document of the iframe ELEMENT and run its scripts.
HISTORY: :push or :replace, the new document goes into the session history
(as FRAME-NAVIGATION-HISTORY decided when the navigation started).  CONTENT-TYPE: that of the document, when it is
not text/html (a JSON response, an XML document).  XML: the text is an XML
document of CONTENT-TYPE, for the XML parser.  HEADERS: those of the
response (its Content-Security-Policy sandbox, Origin-Agent-Cluster)."
  (let* ((parent *window*)
         (old (getf (node-plist element) :content-window))
         (old-entry (and old (wdata :frame-entry old)))
         (old-key (getf (node-plist element) :frame-key))
         (old-nav (and old (window-nav-entry old)))
         (document (make-document :url url :content-type (or content-type "text/html")))
         (referrer (shiftf (getf (node-plist element) :frame-referrer) nil))
         (window (progn
                   (when referrer
                     (setf (getf (node-plist document) :referrer) referrer))
                   ;; (a JSON document is in no-quirks mode, as Chrome's; so is
                   ;; an iframe srcdoc document, whatever its doctype)
                   (when (or content-type
                             (string= (clairn/url:url-string url) "about:srcdoc"))
                     (setf (getf (node-plist document) :parser-cannot-change-mode) t))
                   ;; relative URLs of about:srcdoc go by the base URL of the parent
                   (setf (getf (node-plist document) :fallback-base)
                         (document-base (window-document parent))
                         (getf (node-plist document) :creator-origin) (window-origin parent)
                         (getf (node-plist document) :creator-key) (window-origin-key parent)
                         (getf (node-plist document) :creator-document) (origin-domain-document parent))
                   (make-frame-window element document headers))))
    (when (and history old-entry)
      ;; (before its scripts run: their pushState comes after)
      (funcall (host-frame-history (window-host parent))
               element (clairn/url:url-string url) (eq history :replace) :null
               (getf (node-plist element) :frame-key)
               (first old-entry) (second old-entry) old-key
               (window-nav-entry window) old-nav))
    (handler-case (load-document-with-scripts window html :xml (and xml content-type))
      (js-condition (c) (report-js-condition c)))
    window))

(defun fire-frame-load (element)
  (when (in-main-document-p element)
    (fire-event element "load"))
  (frame-stopped-delaying-load element))

;; (HTML: an iframe that loads a document delays the load event of the
;; document it is in, until its own load event; as Chrome, the page's load
;; comes after that of its frames)
(defun frame-delays-load (element)
  "The iframe ELEMENT of the current window starts loading a document: the
load event of the window waits for that of the frame."
  (let ((window *window*))
    (when (and (in-main-document-p element)
               (string/= (window-ready-state window) "complete")
               (null (getf (node-plist element) :delaying-load)))
      (setf (getf (node-plist element) :delaying-load) window
            (wdata :frames-delaying-load window)
            (1+ (or (wdata :frames-delaying-load window) 0))))))

(defun frame-stopped-delaying-load (element)
  "The iframe ELEMENT loaded, or went: the load event of its window no
longer waits for it."
  (let ((window (getf (node-plist element) :delaying-load)))
    (when window
      (remf (node-plist element) :delaying-load)
      (decf (wdata :frames-delaying-load window))
      (when (and (wdata :load-waiting window) (not (window-closed window)))
        (setf (wdata :load-waiting window) nil)
        (queue-task (lambda () (finish-document-load window)) window)))))

;;; (HTML) A navigation to a javascript: URL runs its script from a task, in
;;; the window navigated; when the script gives a string, that is the HTML of
;;; the new document of the window, with the URL of the document it replaces
;;; (Chrome: an iframe whose src is javascript:'foo' shows "foo" at
;;; about:blank, and fires load).  Only frames get the new document here.

(defun navigate-to-javascript-url (window url-string &optional initial)
  "Navigate WINDOW to the javascript: URL URL-STRING.  INITIAL: WINDOW is
the about:blank window of an iframe just inserted, whose load event comes
after the script whatever it gives."
  (let* ((element (wdata :frame-element window))
         (parent (wdata :parent-window window))
         (generation (and element (getf (node-plist element) :frame-generation 0))))
    (when (and element parent)
      (with-window (parent) (frame-delays-load element)))
    ;; (HTML navigate: the ongoing navigation of the Navigation API is
    ;; aborted now, before the task that runs the URL)
    (when (wdata :nav-history window)
      (with-window (window) (call-helper "navStop")))
    (with-window (window)
      (queue-task
       (lambda ()
         (let ((result (with-window (window) (run-javascript-url url-string))))
           ;; a top-level window: the string is its new document, with
           ;; the URL, the origin and the sandboxing flags of the one it
           ;; had (HTML; as Chrome, the window stays, as for the initial
           ;; about:blank of a popup)
           (when (and (null element) (typep result 'js-string)
                      (not (window-closed window)))
             (let ((document (window-document window)))
               (with-window (window)
                 (document-open document)
                 ;; (HTML: the document that the string makes is not the
                 ;; initial about:blank; as Chrome, its entry is not either)
                 (remf (node-plist document) :initial-about-blank)
                 (navigation-not-initial window)
                 (when (window-parser window)
                   (document-write document (list (lisp-string result)) nil)
                   (document-close document)))))
           (when (and element parent)
             (with-window (parent)
               (cond ((or (window-closed window) (window-closed parent)
                          (not (eq (getf (node-plist element) :content-window) window))
                          (/= generation (getf (node-plist element) :frame-generation 0)))
                      (frame-stopped-delaying-load element))
                     ((typep result 'js-string)
                      ;; (HTML: a javascript: URL replaces the entry)
                      (setf (getf (node-plist element) :nav-load) :replace)
                      (load-frame-document element (lisp-string result)
                                           (document-url (window-document window))
                                           :replace))
                     (initial (fire-frame-load element))
                     (t (frame-stopped-delaying-load element)))))))))))

(defparameter *frame-request-headers*
  '(("Sec-Fetch-Dest" . "iframe") ("Sec-Fetch-Mode" . "navigate")
    ("Upgrade-Insecure-Requests" . "1")
    ;; (that of clairn/net for an iframe; the fetch event of a service
    ;; worker sees it)
    ("Accept" . "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"))
  "The headers of the request for the document of an iframe.")

(defun with-request-fragment (final url-string url)
  "The URL of the document of the response at FINAL (or URL-STRING, the
URL asked, parsed as URL): as Fetch, the fragment of the URL asked when
FINAL has none (a reload of page.html#foo stays at #foo)."
  (let ((fragment (clairn/url:url-fragment url)))
    (cond ((null final) url-string)
          ;; (not redirected: the URL asked, also when the response is
          ;; that of the same URL with another fragment, from a cache)
          ((let ((f (position #\# final))
                 (u (position #\# url-string)))
             (string= final url-string :end1 f :end2 u))
           url-string)
          ((and fragment (not (find #\# final))) (concat final "#" fragment))
          (t final))))

(defun show-frame-about-blank (element parent url initial)
  "The iframe ELEMENT of the window PARENT shows a new about:blank document
(at URL, or about:blank when NIL; INITIAL: its initial about:blank)."
  (let ((document (build-html-document nil)))
    (setf (document-url document) (if url (clairn/url:copy-url url) (clairn/url:parse-url "about:blank"))
          (getf (node-plist document) :fallback-base) (document-base (window-document parent))
          (getf (node-plist document) :creator-origin) (window-origin parent)
          (getf (node-plist document) :creator-key) (window-origin-key parent)
          (getf (node-plist document) :creator-document) (origin-domain-document parent))
    (when initial (setf (getf (node-plist document) :initial-about-blank) t))
    (setf (window-ready-state (make-frame-window element document)) "complete")))

(defun load-frame-url (element url-string &optional initial history request)
  "Navigate the iframe ELEMENT of the current window to URL-STRING.
INITIAL: the iframe was just inserted; then about:blank fires the load
event at once, as in Chrome (a script that inserts an iframe and then sets
onload and src is not told of the about:blank document).  HISTORY: :push
or :replace, the document loaded goes into the session history.  REQUEST:
a plist, :method, :body and :content-type of a form submission, :reload
(location.reload()) or :traverse (a history traversal)."
  (let ((parent *window*)
         (url (handler-case (clairn/url:parse-url url-string) (error () nil)))
         (history (frame-navigation-history element history))
         (generation (progn (snapshot-frame-referrer-policy element)
                            (incf (getf (node-plist element) :frame-generation 0)))))
    ;; how the document goes into the entries of the Navigation API
    ;; (NAVIGATION-INIT, as the frame's window is made)
    ;; (that of a form submission: FETCH-FRAME-DOCUMENT's)
    (remf (node-plist element) :frame-request)
    (setf (getf (node-plist element) :nav-load)
          (cond ((getf request :traverse) :traverse)
                ((getf request :reload) :reload)
                ((eq history :push) :push)
                (t :replace)))
    (cond
      ((and (getf request :reload) url
            (string= (clairn/url:url-scheme url) "about")
            (string= (clairn/url:url-path-string url) "blank"))
       ;; (a reload of about:blank: as Chrome, the document goes on until
       ;; a task, not at once; WPT reload-initial-about-blank)
       (queue-task
        (lambda ()
          (when (and (not (window-closed parent))
                     (= generation (getf (node-plist element) :frame-generation 0)))
            (show-frame-about-blank element parent url nil)
            (fire-frame-load element)))))
      ((or (null url) (string= url-string "")
           ;; (HTML: matches about:blank, also with a query or a fragment,
           ;; which the document keeps: about:blank?foo)
           (and (string= (clairn/url:url-scheme url) "about")
                (string= (clairn/url:url-path-string url) "blank")))
       (show-frame-about-blank element parent url initial)
       (if initial
           (fire-frame-load element)
           (queue-task (lambda () (fire-frame-load element)))))
      ((string= (clairn/url:url-scheme url) "javascript")
       (navigate-to-javascript-url (frame-window element) url-string initial))
      ((or (not *load-frames*)
           (>= (window-depth-in-frames parent) *frame-depth-limit*))
       (frame-window element)
       (queue-task (lambda () (fire-frame-load element))))
      (t
       (frame-delays-load element)
       (let ((method (or (getf request :method) "GET"))
             (body (getf request :body))
             (headers (if (getf request :content-type)
                          (cons (cons "Content-Type" (getf request :content-type))
                                *frame-request-headers*)
                          *frame-request-headers*)))
         ;; (a reload of the document of a form submission sends it again)
         (setf (getf (node-plist element) :frame-request)
               (and (string/= method "GET") (list url-string method body headers)))
         (fetch-frame-document element parent generation url-string method body headers
                               request history (frame-navigation-client-id element url) 0))))))

(defun frame-navigation-client-id (element url)
  "The id of the client that the document of the navigation of the frame
ELEMENT to URL will be: as Chrome, that of its initial about:blank (which a
service worker may see while the document loads) when it goes to a URL of
its origin, the document taking the place of the about:blank; else a new
one.  (The about:blank that has no id yet takes it from the element's
:navigation-client-id, (origin . id).)"
  (let ((current (getf (node-plist element) :content-window))
        (id (make-client-id)))
    (cond ((and current (not (window-closed current))
                (getf (node-plist (window-document current)) :initial-about-blank))
           (if (and (equal (window-origin current) (clairn/url:url-origin url))
                    (wdata :client-id current))
               (wdata :client-id current)
               (progn (setf (getf (node-plist element) :navigation-client-id)
                            (cons (clairn/url:url-origin url) id))
                      id)))
          (t (setf (getf (node-plist element) :navigation-client-id)
                   (cons (clairn/url:url-origin url) id))
             id))))

(defun with-fetch-site (headers initiator-origin url)
  "HEADERS with Sec-Fetch-Site (Fetch Metadata) for a request of a document
of INITIATOR-ORIGIN for URL: same-origin, same-site or cross-site, the
widest of it and what HEADERS had (the request before a redirect).  Only
to an https URL."
  (let* ((order '("same-origin" "same-site" "cross-site"))
         (target (clairn/url:parse-url url))
         (from (and (string/= initiator-origin "null")
                    (clairn/url:parse-url initiator-origin)))
         (site (cond ((or (null target) (null from)) "cross-site")
                     ((string= initiator-origin (clairn/url:url-origin target)) "same-origin")
                     ((clairn/net:same-site-p from target) "same-site")
                     (t "cross-site")))
         (before (cdr (assoc "Sec-Fetch-Site" headers :test #'ascii-equal)))
         (rest (remove "Sec-Fetch-Site" headers :key #'car :test #'ascii-equal)))
    (when (and before (> (or (position before order :test #'string=) 0)
                         (position site order :test #'string=)))
      (setf site before))
    (if (and target (string= (clairn/url:url-scheme target) "https"))
        (cons (cons "Sec-Fetch-Site" site) rest)
        rest)))

(defun frame-request-origin (parent request referrer)
  "The serialized origin of the client of the request of a navigation of a
frame of PARENT (FETCH-FRAME-DOCUMENT): PARENT's, or that of REFERRER when
another document asked (REQUEST's :referrer)."
  (if (getf request :referrer)
      (let ((from (if (stringp referrer) (clairn/url:parse-url referrer) referrer)))
        (if from (clairn/url:url-origin from) "null"))
      (window-origin parent)))

(defun with-tainted-origin (headers origin url next)
  "HEADERS of the request that follows a redirect from URL to NEXT, of a
client of ORIGIN: with an Origin of null (for clairn/net:fetch: the origin
of the request) once the origin is tainted (Fetch: a redirect from another
origin than the client's to yet another)."
  (if (or (equal (cdr (assoc "Origin" headers :test #'ascii-equal)) "null")
          (and (string/= (clairn/url:url-origin next) (clairn/url:url-origin url))
               (string/= origin (clairn/url:url-origin url))))
      (cons (cons "Origin" "null")
            (remove "Origin" headers :key #'car :test #'ascii-equal))
      headers))

(defun redirected-request (status method body headers)
  "Fetch (HTTP-redirect fetch): the method, body and headers of the request
that follows a redirect of STATUS of a request of METHOD: GET without a
body after a 303 (but of HEAD), and after a 301 or 302 of a POST."
  (if (or (and (= status 303) (not (member method '("GET" "HEAD") :test #'string=)))
          (and (member status '(301 302)) (string= method "POST")))
      (values "GET" nil (remove "Content-Type" headers :key #'car :test #'ascii-equal))
      (values method body headers)))

(defun fetch-frame-document (element parent generation url-string method body headers request
                             history client-id redirects)
  "Fetch URL-STRING for the iframe ELEMENT of PARENT (LOAD-FRAME-URL, whose
navigation is GENERATION) and load its document.  CLIENT-ID is the id
reserved for the client of the document (the resultingClientId of the
fetch event); REDIRECTS, the redirects followed so far.  While some origin
has a service worker, a redirect is a request of its own (HTML: the
redirect mode of a navigation is manual): the service worker of its URL
answers it, and the reserved client goes when the origin changes."
  (let ((url (handler-case (clairn/url:parse-url url-string) (error () nil)))
        (fetch (host-fetch (window-host parent)))
        ;; (HTML: the document that started the navigation; the parent,
        ;; whose src it is, unless a document asked: REQUEST's :referrer)
        (referrer (or (getf request :referrer) (document-url (window-document parent))))
        ;; (Referrer Policy: that of the document that navigates; for the
        ;; parent, the referrerpolicy of the iframe first)
        (policy (if (getf request :referrer)
                    (or (getf request :referrer-policy) "")
                    (let ((own (or (getf (node-plist element) :frame-referrer-policy)
                                   (frame-referrer-policy element) "")))
                      (if (string/= own "")
                          own
                          (document-referrer-policy (window-document parent))))))
        (manual (service-workers-registered-p))
        ;; (as Chrome: a frame sandboxed into an opaque origin is no
        ;; client of a service worker, nor does one see its navigation; nor
        ;; that of an object or an embed: Fetch, whose service-workers mode
        ;; of their requests is none)
        (controller (and (not (member :origin (frame-creation-sandbox-flags element parent)))
                         (not (object-element-p element))
                         (service-worker-for-navigation url-string))))
    (setf headers (with-fetch-site (if (assoc "Origin" headers :test #'ascii-equal)
                                       headers
                                       (cons (cons "Origin" (frame-request-origin parent request
                                                                                  referrer))
                                             headers))
                                   (frame-request-origin parent request referrer)
                                   url-string))
    (fetch-through-service-worker
     parent url-string
     ;; (Fetch) the destination and the referrer of the request: servers
     ;; answer an iframe differently (MDN's runner.html is a warning page at
     ;; the top level, and forbidden without a Referer)
     (lambda () (funcall fetch url-string :cache (and (not manual) (string= method "GET"))
                                          :headers headers :method method :body body
                                          :referrer referrer :referrer-policy policy
                                          :destination :iframe
                                          :redirect (if manual :manual :follow)))
     (lambda (&optional status reason response-headers response-body final &rest more)
       (declare (ignore reason))
       ;; (as Chrome: a document that the service worker gave keeps the
       ;; URL of the navigation, whatever the URL of its response)
       (when (and (stringp (first more)) status (not (<= 300 status 399)))
         (setf final url-string))
       (unless (or (window-closed parent)
                   (/= generation (getf (node-plist element) :frame-generation 0)))
         (with-window (parent)
           (let* ((location (and manual (member status '(301 302 303 307 308))
                                 (cdr (assoc "location" response-headers
                                             :test #'ascii-equal))))
                  (next (and location url (< redirects 20)
                             (handler-case (clairn/url:parse-url location url)
                               (error () nil)))))
             (cond
               (next
                ;; (the fragment of the URL asked stays)
                (when (and (null (clairn/url:url-fragment next)) (clairn/url:url-fragment url))
                  (setf (clairn/url:url-fragment next) (clairn/url:url-fragment url)))
                (multiple-value-bind (method body headers)
                    (redirected-request status method body
                                        (with-tainted-origin
                                            headers (frame-request-origin parent request referrer)
                                          url next))
                  (fetch-frame-document
                   element parent generation (clairn/url:url-string next) method body headers
                   request history
                   (if (equal (clairn/url:url-origin next) (clairn/url:url-origin url))
                       client-id
                       (make-client-id))
                   (1+ redirects))))
               ;; (HTML: a 204 or 205 response is no document; the
               ;; navigation ends, the frame stays as it was)
               ((member status '(204 205))
                (frame-window element)
                (frame-stopped-delaying-load element))
               ((and status response-body (in-main-document-p element))
                (multiple-value-bind (kind html content-type xml)
                    (funcall (host-frame-response (window-host parent))
                             status response-headers response-body (or final url-string))
                  (case kind
                    (:document
                     (let ((*navigation-controller*
                             ;; (nor is one whose response sandboxes it so)
                             (if (member :origin (csp-sandbox-flags response-headers))
                                 nil
                                 controller))
                           (*navigation-client-id* client-id))
                       ;; (document.referrer: the Referer the request sent)
                       (setf (getf (node-plist element) :frame-referrer)
                             (clairn/net:request-referrer referrer (or final url-string)
                                                          policy))
                       (load-frame-document
                        element html
                        (or (handler-case (clairn/url:parse-url
                                           (with-request-fragment final url-string url))
                              (error () nil))
                            url)
                        history content-type xml response-headers)))
                    ;; as Chrome: a download leaves the frame as it was,
                    ;; without a load event
                    (:download (frame-window element)
                     (frame-stopped-delaying-load element))
                    ;; (an object shows no document for the others)
                    (t (unless (object-element-p element) (frame-window element))
                       (fire-frame-load element)))))
               (t (unless (object-element-p element) (frame-window element))
                  (fire-frame-load element)))))))
     :headers headers :method method :body body :mode "navigate" :destination "iframe"
     :worker controller :resulting-client-id (if controller client-id "")
     :init (list* '("redirect" . "manual")
                  (cons "referrer" (or (and referrer
                                            (clairn/net:request-referrer referrer url-string
                                                                         policy))
                                       ""))
                  (cons "referrerPolicy" (if (string= policy "")
                                             "strict-origin-when-cross-origin"
                                             policy))
                  (navigation-request-init :reload (getf request :reload)
                                           :history (getf request :traverse))))))

(defun default-frame-response (headers body)
  "The FRAME-RESPONSE of a host without a browser: an HTML (or XML)
response is parsed as HTML; plain text is a text document (in a <pre>, its
contentType text/plain); anything else shows nothing."
  (let ((type (clairn/net:content-type-mime
               (cdr (assoc "content-type" headers :test #'string=)))))
    (cond ((equal type "text/plain")
           (values :document
                   (with-output-to-string (out)
                     (write-string "<pre>" out)
                     (clairn/dom:escape-html-text (decode-script body headers nil) out)
                     (write-string "</pre>" out))
                   "text/plain"))
          ((or (null type) (search "html" type) (search "xml" type))
           (values :document (decode-script body headers nil))))))

(defun frame-elements (document)
  "The iframe and frame elements of DOCUMENT, in tree order."
  (find-elements document (lambda (e) (member (element-local-name e) '("iframe" "frame")
                                              :test #'string=))))

(defun frame-path (element &optional window)
  "Where the iframe ELEMENT of WINDOW (by default the window it is in) is
among the frames of the page: the indices of it and of the frames it is in,
from the top, among the frames of their documents in tree order.  (As the
unique name of a frame in Chrome, it finds the frame of a history entry in
the document made again.)"
  (let ((window (or window (let ((w (getf (node-plist element) :content-window)))
                             (and w (wdata :parent-window w)))))
        (path '()))
    (loop while (and element window)
          do (let ((i (position element (frame-elements (window-document window)))))
               (unless i (return-from frame-path nil))
               (push i path))
             (setf element (wdata :frame-element window)
                   window (wdata :parent-window window)))
    path))

(defun restore-frame-entries (window)
  "WINDOW loads the document of a history entry: the frames inserted as it
loads go to their entries of the session history (FRAME-ENTRY-TO-RESTORE)."
  (setf (wdata :history-restoring window) t))

(defun frame-at-path (window path)
  "The iframe element at PATH (FRAME-PATH) of the page whose window is WINDOW, or NIL."
  (let ((element nil))
    (dolist (i path element)
      (unless window (return nil))
      (setf element (nth i (frame-elements (window-document window))))
      (unless element (return nil))
      (setf window (getf (node-plist element) :content-window)))))

(defun frame-entry-to-restore (element)
  "(url state key): the entry of the session history that the iframe
ELEMENT, just inserted, goes to instead of its src: while the page or frame
it is in loads the document of an entry (the user went back or forward to
it, or reloaded it), each frame goes to its entry as it was."
  (let ((window *window*))
    (when (wdata :history-restoring window)
      (funcall (host-frame-entry (window-host window)) (frame-path element window)))))

(defun frame-source-changed (element &optional initial)
  "The src or srcdoc of the iframe ELEMENT changed, or it was inserted (INITIAL)."
  (when (in-main-document-p element)
    (let ((srcdoc (get-attribute element "srcdoc"))
          (src (get-attribute element "src"))
          (restore (and initial (frame-entry-to-restore element))))
      (when (and restore (string/= (first restore) "about:srcdoc"))
        (destructuring-bind (url state key &optional nav) restore
          (declare (ignore nav))
          ;; (LOAD-FRAME-URL counts the generation up by one)
          (setf (getf (node-plist element) :frame-traversal)
                (list key state (1+ (getf (node-plist element) :frame-generation 0))))
          (load-frame-url element url initial)
          (return-from frame-source-changed nil)))
      ;; (a deferred load of a lazy frame gives way to this one)
      (remf (node-plist element) :lazy-deferred)
      (remf (node-plist element) :lazy-frame-load)
      (cond (srcdoc
             ;; (a srcdoc set later navigates the frame: the navigate event
             ;; of its document, which may cancel it; a new entry)
             (let* ((old (and (not initial) (getf (node-plist element) :content-window)))
                    (history (and old (frame-navigation-history element :push))))
               (when (and old (not (window-closed old))
                          (eq (navigation-fire-for old :push "about:srcdoc") :cancel))
                 (return-from frame-source-changed nil))
               (incf (getf (node-plist element) :frame-generation 0))
               (snapshot-frame-referrer-policy element)
               (frame-delays-load element)
               (queue-task
                (lambda ()
                  (when (in-main-document-p element)
                    (setf (getf (node-plist element) :nav-load) (or history :replace))
                    (load-frame-document element srcdoc
                                         (clairn/url:parse-url "about:srcdoc")
                                         history))))))
            ((and src (plusp (length (strip-ascii-whitespace src))))
             (let* ((url (resolve-url src (node-owner element)))
                    (load (list (or url "about:blank") (and url initial)
                                ;; (as Chrome: a src set later is a new entry)
                                (and url (not initial) :push))))
               (if (and url (string/= url "about:blank") (lazy-loading-p element))
                   ;; (HTML: a lazy frame navigates when it comes near the
                   ;; viewport; it shows its about:blank until then)
                   (progn
                     (setf (getf (node-plist element) :lazy-frame-load) load)
                     (incf (getf (node-plist element) :frame-generation 0))
                     (defer-lazy-image element *window*))
                   ;; (a src that is not a URL loads about:blank later)
                   (apply #'load-frame-url element load))))
            (t (load-frame-url element "about:blank" initial))))))

(defun release-lazy-frame (element)
  "The lazy iframe ELEMENT came near the viewport (or is no longer lazy): it
loads what its src asked for."
  (let ((load (getf (node-plist element) :lazy-frame-load)))
    (remf (node-plist element) :lazy-deferred)
    (remf (node-plist element) :lazy-frame-load)
    (when (and load (in-main-document-p element))
      (apply #'load-frame-url element load))))

(defun traverse-frame (element url state key &optional nav)
  "The user went back or forward to the entry URL, STATE of the iframe
ELEMENT, whose document KEY names (NAV: its NAV-ENTRY): within the document the frame shows, its
scripts are told (popstate); otherwise the frame loads URL as the entry's
document, with its state.  Nothing when the frame is gone."
  (let* ((window (getf (node-plist element) :content-window))
         (parent (and window (wdata :parent-window window))))
    (when (and window parent (not (window-closed parent)) (not (window-closed window)))
      (cond ((eq key (getf (node-plist element) :frame-key))
             ;; (a traversal to another document that is still loading
             ;; goes nowhere: back() then forward())
             (let ((traversal (getf (node-plist element) :frame-traversal)))
               (when (and traversal (= (third traversal)
                                       (getf (node-plist element) :frame-generation 0)))
                 (remf (node-plist element) :frame-traversal)
                 (incf (getf (node-plist element) :frame-generation 0))
                 (with-window (parent) (frame-stopped-delaying-load element))))
             (let ((old (wdata :frame-entry window)))
               (setf (wdata :frame-entry window) (list url state nav))
               (unless (notify-popstate window url state nav)
                 (setf (wdata :frame-entry window) old))))
            (t
             ;; (LOAD-FRAME-URL counts the generation up by one)
             (setf (getf (node-plist element) :frame-traversal)
                   (list key state (1+ (getf (node-plist element) :frame-generation 0)) nav))
             ;; (HTML apply the history step: beforeunload is checked
             ;; before the navigate event of the traversal)
             (fire-beforeunload window)
             (navigation-traverse-away window nav)
             (let ((posted (second key)))
               (with-window (parent)
                 (load-frame-url element url nil nil
                                 (append
                                  ;; (HTML: the entry's POST resource is sent again)
                                  (and posted (string= (first posted) url)
                                       (list :method (second posted) :body (third posted)
                                             :content-type (cdr (assoc "Content-Type"
                                                                       (fourth posted)
                                                                       :test #'string=))))
                                  '(:traverse t))))))))))

(defun frame-connected (element)
  (unless (getf (node-plist element) :frame-started)
    (setf (getf (node-plist element) :frame-started) t)
    (frame-source-changed element t)
    ;; (HTML: an iframe inserted has a browsing context at once, which shows
    ;; the initial about:blank until its document comes: window[0] and
    ;; contentWindow are there before the load)
    (when (and (in-main-document-p element)
               (null (getf (node-plist element) :content-window)))
      (frame-window element))))

;;; (HTML) An object element whose data (an embed element whose src) is a
;;; document (HTML, XML, text) or about:blank shows it in its nested
;;; browsing context, as an iframe; it loads from a task.  (The object that shows an image or a plugin, and
;;; its fallback content, are not done here.)

(defun object-element-p (element)
  "Whether ELEMENT is an object or an embed element (HTML: whose nested
browsing context shows what its data or src is)."
  (and (member (element-local-name element)
               (load-time-value (list (intern-name "object") (intern-name "embed"))))
       (eq (element-namespace element) :html)))

(defun object-data-changed (element)
  "The object (or embed) ELEMENT was inserted, or its data (src) attribute
changed: its document is loaded from a task."
  (let ((generation (incf (getf (node-plist element) :object-generation 0))))
    (queue-task
     (lambda ()
       (when (and (in-main-document-p element)
                  (= generation (getf (node-plist element) :object-generation 0)))
         (let* ((data (get-attribute element (if (eq (element-local-name element)
                                                     (load-time-value (intern-name "embed")))
                                                 "src"
                                                 "data")))
                (url (and data (plusp (length (strip-ascii-whitespace data)))
                          (resolve-url data (node-owner element)))))
           (when url
             (load-frame-url element url))))))))

(defun frame-loaded (window)
  "The load event of WINDOW was fired: when it is a frame, that of its element follows."
  (let ((element (wdata :frame-element window))
        (parent (wdata :parent-window window)))
    (when (and element parent (not (window-closed parent))
               (eq (getf (node-plist element) :content-window) window))
      (with-window (parent) (fire-frame-load element)))))

(defun connected-frames (&optional (window *window*))
  "The windows of the iframes (and the frames, objects and embeds) of
WINDOW's document, in tree order."
  (let ((document (window-document window)))
    (and (wdata :frames window)
         (loop for e in (find-elements document
                                       (lambda (e) (member (element-local-name e)
                                                           '("iframe" "frame" "object" "embed")
                                                           :test #'string=)))
               for w = (getf (node-plist e) :content-window)
               when w collect w))))

(defun run-destroy-hooks (window)
  "Run the functions that the scripts of WINDOW asked to run when it goes
(a page that is left, a worker that stops): the connections of IndexedDB
close, and their transactions abort."
  (let ((hooks (wdata :destroy-hooks window)))
    (setf (wdata :destroy-hooks window) nil)
    (when hooks
      (with-window (window)
        (dolist (f hooks)
          (catching-js-exceptions ((call-function f :undefined)) (lambda (e) e)))))))

(defun destroy-window (window &key detached)
  "The page is left: its timers and tasks no longer run, nor do those of
its workers and frames.  DETACHED: its frame was removed (the navigations
that its scripts wait for are aborted first)."
  (when (and detached (not (window-closed window)))
    (with-window (window)
      (handler-case (call-helper "navDetached")
        (js-condition (c) (report-js-condition c)))))
  (setf (window-closed window) t)
  (run-destroy-hooks window)
  (dolist (worker (wdata :workers window))
    (terminate-worker worker))
  (service-worker-client-gone window)
  (dolist (frame (wdata :frames window))
    (unless (window-closed frame) (destroy-window frame :detached detached))
    ;; (the WindowProxies of the frames of the page that goes: the table of
    ;; the top-level window would keep them, when this is a frame)
    (let ((element (wdata :frame-element frame)))
      (when element (forget-frame-window-proxy element window))))
  ;; (a window whose frame was removed has no frames: window[0] and
  ;; window.length see none)
  (when detached
    (setf (wdata :frames window) nil)
    (with-window (window) (sync-frame-properties window)))
  (clairn/js:forget-finished-calls)
  (when (window-document window)
    (setf (document-mutation-hook (window-document window)) nil)))

;;; ---- the back/forward cache

(defun note-referrer-policy-on-leave (window)
  "The document of WINDOW is left: the entries of the Navigation API of
that document hide their URL from the documents after it when its
referrer policy is no-referrer or origin (HTML, NavigationHistoryEntry url)."
  (let ((token (wdata :nav-document-token window)))
    (when (and token (window-document window))
      (setf (getf (cdr token) :censored)
            (and (member (document-referrer-policy (window-document window))
                         '("no-referrer" "origin") :test #'string=)
                 t)))))

(defun unload-window (window)
  "The page of WINDOW is left and not kept (DESTROY-WINDOW follows).  As
HTML (unload a document and its descendants) and Chrome: pagehide (not
persisted), then unload, on WINDOW, then on the windows of its frames."
  (let ((windows (list window)))
    (loop while windows
          do (let ((w (pop windows)))
               (unless (window-closed w)
                 (note-referrer-policy-on-leave w)
                 ;; (HTML: document.open does nothing from now on, the
                 ;; ignore-opens-during-unload counter)
                 (setf (wdata :unloading w) t)
                 (with-window (w)
                   (handler-case
                       (let ((*termination-nesting* (1+ *termination-nesting*)))
                         (fire-event w "pagehide" :iface "PageTransitionEvent"
                                                  :fields (list "persisted" nil)
                                                  :legacy-target (window-document w))
                         (fire-event w "unload" :legacy-target (window-document w))
                         (microtask-checkpoint w))
                     (js-condition (c) (report-js-condition c))))
                 (setf windows (append (connected-frames w) windows)))))))

(defun window-and-frames (window)
  "WINDOW, then the windows of its frames and theirs, in tree order."
  (let ((result '()) (windows (list window)))
    (loop while windows
          do (let ((w (pop windows)))
               (unless (window-closed w)
                 (push w result)
                 (setf windows (append (connected-frames w) windows)))))
    (nreverse result)))

(defun freeze-window (window)
  "The page of WINDOW is left and kept in the back/forward cache.  As
HTML: pagehide (persisted), then freeze on the document, on WINDOW, then
on the windows of its frames; then its tasks, timers and the work that
finishes wait until THAW-WINDOW."
  (dolist (w (window-and-frames window))
    (note-referrer-policy-on-leave w)
    (setf (wdata :unload-counter w) (1+ (or (wdata :unload-counter w) 0)))
    (unwind-protect
         (with-window (w)
           (handler-case
               (let ((*termination-nesting* (1+ *termination-nesting*)))
                 (fire-event w "pagehide" :iface "PageTransitionEvent"
                                          :fields (list "persisted" t)
                                          :legacy-target (window-document w))
                 (when (window-document w)
                   (fire-event (window-document w) "freeze"))
                 (call-helper "navLeft")
                 (microtask-checkpoint w))
             (js-condition (c) (report-js-condition c))))
      (setf (wdata :unload-counter w) (1- (wdata :unload-counter w)))))
  (setf (clairn/loop:event-loop-frozen (window-loop window)) t))

(defun thaw-window (window)
  "The page of WINDOW comes back from the back/forward cache: resume on
the document, then pageshow (persisted), on WINDOW, then on the windows of
its frames; then what waited runs."
  (setf (clairn/loop:event-loop-frozen (window-loop window)) nil)
  (dolist (w (window-and-frames window))
    (with-window (w)
      (handler-case
          (progn
            (when (window-document w)
              (fire-event (window-document w) "resume"))
            (fire-event w "pageshow" :iface "PageTransitionEvent"
                                     :fields (list "persisted" t)
                                     :legacy-target (window-document w))
            (microtask-checkpoint w)
            ;; (Navigation API: the entries that went while it was away)
            (when (wdata :nav-history w)
              (call-helper "navDisposeGone")
              (microtask-checkpoint w)))
        (js-condition (c) (report-js-condition c)))))
  (clairn/platform:schedule-tick 0))

(defun install-realm-hooks (window)
  (let ((realm (window-realm window)))
    ;; (the window of a function of this realm: *ENTRY-WINDOW*)
    (setf (realm-hook realm :window) window)
    ;; a function of this window called by the script of another (a frame,
    ;; its parent) works for this window: its DOM, its DOMExceptions, its
    ;; microtasks.  A built-in one, as a member of Window, keeps the
    ;; caller as the incumbent (the source of postMessage)
    ;; (what a built-in one gives back is seen from the caller: this
    ;; window as its WindowProxy, the WindowProxy of the caller as its
    ;; global object)
    (setf (clairn/js/types::realm-enter realm)
          (lambda (thunk native)
            (declare (function thunk))
            (let* ((caller *window*)
                   (value (let ((*calling-window* (if native caller nil))
                                (*accessing-window* (if (and caller (not native)
                                                             (not (eq caller window)))
                                                        caller
                                                        *accessing-window*))
                                (*window* window)
                                (clairn/loop:*loop* (window-loop window)))
                            (funcall thunk))))
              (cond ((or (not native) (null caller) (eq caller window)) value)
                    ((eq value (window-js window)) (window-js-for window caller))
                    ((and (js-object-p value) (eq (proxy-window value) caller))
                     (window-js caller))
                    (t value)))))
    (setf (realm-hook realm :uncaught-exception)
          (lambda (value) (report-exception value)))
    (setf (realm-hook realm :structured-clone)
          (lambda (value)
            (let ((helpers (window-helpers window)))
              (and helpers
                   (let ((copy (call-function (property helpers "cloneSerializable")
                                              :undefined value)))
                     (and (js-object-p copy) copy))))))
    (setf (realm-hook realm :import-meta)
          (lambda (meta name)
            (let ((url (lisp-string name)))
              (setf (property meta "url") (js-string url))
              (define-method meta "resolve" 1
                (lambda (this args)
                  (declare (ignore this))
                  (let ((resolved (resolve-module-specifier (str (arg args 0)) url)))
                    (if resolved
                        (js-string resolved)
                        (js-type-error "Failed to resolve the module specifier"))))))))
    ;; import(): as Chrome, a specifier that cannot be resolved rejects at
    ;; once; the module comes in a task, also one that is loaded already
    (setf (realm-hook realm :queue-module-task)
          (lambda (specifier referrer thunk)
            (let ((specifier (lisp-string specifier)))
              (with-window (window)
                (unless (resolve-module-specifier
                         specifier (if (stringp referrer) (lisp-string referrer) ""))
                  (js-type-error (format nil "Failed to resolve the module specifier '~A'"
                                         specifier))))
              (queue-task (lambda () (js-entry (funcall thunk))) window))))
    (setf (realm-hook realm :promise-rejection)
          (lambda (promise operation)
            (if (eq operation :reject)
                (progn
                  (push promise (wdata :rejected window))
                  (unless (wdata :rejection-task window)
                    (setf (wdata :rejection-task window) t)
                    (queue-task (lambda () (report-rejections window)) window)))
                (setf (wdata :rejected window)
                      (remove promise (wdata :rejected window))))))))

(defun report-rejections (window)
  (setf (wdata :rejection-task window) nil)
  (let ((promises (reverse (wdata :rejected window))))
    (setf (wdata :rejected window) '())
    (dolist (promise promises)
      (js-entry
        (invoke-method
         promise "then" :undefined
         (make-function "" 1
                        (lambda (this args)
                          (declare (ignore this))
                          (let* ((reason (arg args 0))
                                 (text (describe-exception reason)))
                            (when (fire-event window "unhandledrejection"
                                              :iface "PromiseRejectionEvent" :cancelable t
                                              :fields (list "promise" promise "reason" reason))
                              (push text (window-errors window))
                              (console-output :error (concat "Uncaught (in promise) " text))))
                          :undefined)))))
    ;; the handlers we attached made them "handled": forget that
    (setf (wdata :rejected window) '())))

(defun window-eval (window source &key (name "eval"))
  "Run the script SOURCE in WINDOW and return its value (a JavaScript
value).  An exception is signalled as JS-CONDITION."
  (with-window (window)
    (let ((result :undefined) (failed nil))
      (when (zerop (window-depth window)) (arm-watchdog window))
      (incf (window-depth window))
      (let ((*script-entries* (1+ *script-entries*)))
        (unwind-protect
             (setf result (catching-js-exceptions ((evaluate source :name name))
                            (lambda (e) (setf failed (list e)) :undefined)))
          (decf (window-depth window))))
      (when (and (zerop (window-depth window)) (not (javascript-running-p)))
        (microtask-checkpoint window))
      (when failed
        (error 'js-condition :value (first failed)
                             :message (describe-exception (first failed)) :stack ""))
      result)))

(defun window-eval-string (window source)
  "Run SOURCE in WINDOW; its value as a Lisp string (ToString)."
  (with-window (window)
    (let ((v (window-eval window source)))
      (lisp-string v))))
