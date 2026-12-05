;;;; The Navigation API (window.navigation, HTML): the entries of the
;;;; session history of a navigable that its document sees, and the
;;;; navigate event.  This file keeps the entries of each navigable and tells
;;;; the prelude what happens; the objects, the promises and the events are
;;;; in prelude.js ("the Navigation API").
;;;;
;;;; A navigable keeps a NAV-HISTORY: the top-level one the browser (its
;;;; documents come and go: *NAVIGATION-LOAD*), a frame's the iframe
;;;; element.  Each window takes its place in it as it is made
;;;; (NAVIGATION-INIT), and the same-document navigations of its scripts
;;;; change it (NAVIGATION-COMMIT).

(defpackage :clairn/script/navigation
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host-history-go #:host-history-go-to
                #:host-history-push #:host-navigate #:wdata #:window #:window-closed
                #:window-document #:window-host #:window-js)
  (:import-from :clairn/script/binding #:call-helper #:exception-position #:exception-text #:jbool
                #:js-list #:report-js-condition #:target #:unwrap #:with-window)
  (:import-from :clairn/script/events #:dispatch-event #:event #:event-canceled #:event-dispatching
                #:event-target-data #:event-trusted)
  (:import-from :clairn/script/node #:invalidate #:resolve-url)
  (:import-from :clairn/script/element #:queue-task #:scroll-viewport)
  (:import-from :clairn/script/context #:allowed-to-navigate-p #:current-url-string #:navigate-to
                #:sandboxed-p #:top-window
                #:navigation-origin-changed #:window-origin #:window-origin-key)
  (:import-from :clairn/script/origin #:current-url)
  (:import-from :clairn/script/window #:*navigation-api-state* #:defnative #:navigation-commit
                #:navigation-fire #:navigation-init #:navigation-not-initial
                #:navigation-pending-state #:navigation-reload #:fire-beforeunload #:scroll-position
                #:navigation-traverse-away #:navigation-url-update #:scroll-to-fragment #:window-unloading-p
                #:set-current-url #:url-rewritable-p #:window-nav-entry)
  (:import-from :clairn/script/interaction #:navigation-focus-reset #:navigation-traverse
                #:navigation-traverse-commit)
  (:import-from :clairn/dom #:document #:node-plist)
  (:import-from :clairn/js #:call-function #:js-condition #:js-string #:lisp-string #:property
                #:value-to-boolean)
  (:import-from :clairn/platform)
  (:import-from :clairn/url)
  (:import-from :clairn/css)
  (:export #:make-nav-history #:navigation-frame-pruned #:navigation-prune-forward #:navigation-restored
           #:navigation-scroll-restorer #:window-nav-history))
(in-package :clairn/script/navigation)

(defstruct nav-entry
  (url "")
  (key "") (id "")
  (state :undefined)         ; the navigation API state (a JavaScript value, cloned)
  (document nil)             ; the token of the document of the entry (NAV-DOCUMENT-TOKEN)
  (origin nil)               ; WINDOW-ORIGIN-KEY of that document
  (initial nil))             ; true: the initial about:blank of a frame

(defstruct nav-history
  (entries (make-array 4 :adjustable t :fill-pointer 0))
  (index -1)
  ;; the state that navigation.navigate() or reload() gave the navigation
  ;; to another document that starts, for its entry (NAVIGATION-INIT)
  (pending-state :undefined))

(defun nav-uuid ()
  "A random UUID (version 4), the key or id of an entry."
  (let ((bytes (clairn/platform:random-octets 16)))
    (setf (aref bytes 6) (logior #x40 (logand (aref bytes 6) #x0f))
          (aref bytes 8) (logior #x80 (logand (aref bytes 8) #x3f)))
    (string-downcase
     (format nil "~{~2,'0x~}-~{~2,'0x~}-~{~2,'0x~}-~{~2,'0x~}-~{~2,'0x~}"
             (coerce (subseq bytes 0 4) 'list) (coerce (subseq bytes 4 6) 'list)
             (coerce (subseq bytes 6 8) 'list) (coerce (subseq bytes 8 10) 'list)
             (coerce (subseq bytes 10 16) 'list)))))

(defun window-url-string (window)
  (let ((url (current-url window)))
    (cond ((null url) "about:blank")
          ((stringp url) url)
          (t (clairn/url:url-string url)))))

(defun nav-history-current (history)
  (let ((v (nav-history-entries history))
        (i (nav-history-index history)))
    (and (<= 0 i (1- (length v))) (aref v i))))

(defun navigation-init (window history kind &optional target)
  "WINDOW, of a new document, takes its place in the NAV-HISTORY HISTORY of
its navigable (a new one when NIL): KIND (:push, :replace, :reload,
:traverse to the entry TARGET, or NIL) as the navigation that made it."
  (let* ((history (or history (make-nav-history)))
         (v (nav-history-entries history))
         (old (nav-history-current history))
         (document (nav-document-token window))
         (url (window-url-string window))
         (origin (window-origin-key window))
         (initial (getf (node-plist (window-document window)) :initial-about-blank))
         (state (shiftf (nav-history-pending-state history) :undefined))
         (entry nil))
    (cond ((null old) (setf kind :push))
          ((nav-entry-initial old) (setf kind :replace))
          ;; (a reload redirected to another origin: the document does
          ;; not get the key, the id or the state of the entry)
          ((and (eq kind :reload) (not (equal (nav-entry-origin old) origin)))
           (setf kind :replace state :undefined))
          ((and (eq kind :traverse) (not (and target (find target v)))) (setf kind :replace))
          ((null kind) (setf kind :replace)))
    (flet ((new-entry (key)
             (make-nav-entry :url url :key (or key (nav-uuid)) :id (nav-uuid)
                             :state state :document document :origin origin
                             :initial initial)))
      (ecase kind
        (:push
         (setf (fill-pointer v) (1+ (nav-history-index history)))
         (vector-push-extend (setf entry (new-entry nil)) v)
         (setf (nav-history-index history) (1- (length v))))
        (:replace
         ;; (a document of another origin does not get the key of the entry)
         (setf entry (new-entry (if (or (nav-entry-initial old)
                                        (not (equal (nav-entry-origin old) origin)))
                                    nil
                                    (nav-entry-key old)))
               (aref v (nav-history-index history)) entry))
        ((:reload :traverse)
         (setf entry (if (eq kind :reload) old target)
               (nav-history-index history) (position entry v))
         (unless (eq state :undefined) (setf (nav-entry-state entry) state))
         ;; (the entries of the document that the entry had are of this one)
         (let ((was (nav-entry-document entry)))
           (loop for e across v
                 do (when (and was (eq (nav-entry-document e) was))
                      (setf (nav-entry-document e) document
                            (nav-entry-origin e) origin))))
         (setf (nav-entry-url entry) url
               (nav-entry-document entry) document
               (nav-entry-origin entry) origin))))
    (setf (wdata :nav-history window) history
          (wdata :nav-load-entry window) entry
          (wdata :nav-activation window)
          (list (and old (not (nav-entry-initial old))
                     (equal (nav-entry-origin old) origin)
                     old)
                entry
                kind))
    history))

(defun window-nav-history (window)
  (wdata :nav-history window))

(defun window-nav-entry (window &optional load)
  "The current NAV-ENTRY of WINDOW, or NIL.  LOAD: the one its document got
as it was loaded instead (the scripts may have pushed others since)."
  (let ((history (and window (wdata :nav-history window))))
    (and history
         (if load
             (let ((entry (wdata :nav-load-entry window)))
               (and entry (find entry (nav-history-entries history)) entry))
             (nav-history-current history)))))

(defun navigation-origin-changed (window)
  "The origin of the document of WINDOW is known only now (the initial
about:blank of a context a script opened): its entry has it."
  (let ((entry (window-nav-entry window)))
    (when entry
      (setf (nav-entry-origin entry) (window-origin-key window)))))

(defun nav-document-token (window)
  "A token of the document of WINDOW, which the entries of that document
hold (not the document itself: the history would keep the documents of the
pages left alive)."
  (or (wdata :nav-document-token window)
      (setf (wdata :nav-document-token window) (list :document))))

(defun navigation-disabled-p (window)
  "HTML, has entries and events disabled: the document of WINDOW is not
fully active, is the initial about:blank, or has an opaque origin."
  (let ((entry (window-nav-entry window)))
    (or (window-closed window)
        (null entry)
        (not (eq (nav-entry-document entry) (nav-document-token window)))
        (nav-entry-initial entry)
        (string= (window-origin window) "null"))))

(defun navigation-visible-entries (window)
  "Two values: the entries that the navigation of WINDOW shows (those around
the current one of its origin), and where the current one is in them."
  (if (navigation-disabled-p window)
      (values '() -1)
      (let* ((history (wdata :nav-history window))
             (v (nav-history-entries history))
             (i (nav-history-index history))
             (origin (window-origin-key window))
             (start i)
             (end i))
        (loop while (and (plusp start) (equal (nav-entry-origin (aref v (1- start))) origin))
              do (decf start))
        (loop while (and (< end (1- (length v))) (equal (nav-entry-origin (aref v (1+ end))) origin))
              do (incf end))
        (values (coerce (subseq v start (1+ end)) 'list) (- i start)))))

(defun nav-known (window entry)
  "ENTRY, which the scripts of WINDOW know by its id from now on."
  (when entry
    (setf (gethash (nav-entry-id entry)
                   (or (wdata :nav-by-id window)
                       (setf (wdata :nav-by-id window) (make-hash-table :test 'equal))))
          entry))
  entry)

(defun nav-id (window entry)
  (if entry (js-string (nav-entry-id (nav-known window entry))) :null))

(defun nav-by-id (window id)
  (let ((table (wdata :nav-by-id window)))
    (and table (gethash id table))))

(defun navigation-current-id (window)
  (if (navigation-disabled-p window) :null (nav-id window (window-nav-entry window))))

;;; ---- firing the navigate event

(defun navigation-type-name (kind)
  (ecase kind (:push "push") (:replace "replace") (:reload "reload") (:traverse "traverse")))

(defun navigation-fire (window kind url &key same-document hash-change target
                                           (cancelable t) (classic-state :null)
                                           (form-data :null) (download :null)
                                           (source :null) user-initiated keep-state)
  "Fire the navigate event of WINDOW for a navigation KIND to URL (a
string); TARGET: the NAV-ENTRY of a traversal.  KEEP-STATE: the new entry
gets the navigation API state of the current one (a fragment).  :CONTINUE (the navigation
goes on), :INTERCEPT (the scripts took it over: for :push, :replace and
:reload, done or to be done when its precommit handlers fulfill), :DEFER (a
traversal that the scripts took over with precommit handlers: it is done
again once they fulfill, navTraverseCommit) or :CANCEL."
  (if (navigation-disabled-p window)
      :continue
      (with-window (window)
        (let* ((current (window-nav-entry window))
               (state-entry (cond ((eq kind :traverse) target)
                                  ((or (eq kind :reload) keep-state) current)))
               (index (if target
                          (multiple-value-bind (entries) (navigation-visible-entries window)
                            (or (position target entries) -1))
                          -1))
               (can-intercept (and (url-rewritable-p (current-url-string) url)
                                   (or (not (eq kind :traverse)) same-document))))
          (handler-case
              (let ((result (call-helper "navFire" (js-string (navigation-type-name kind))
                                         (js-string url)
                                         (if target (js-string (nav-entry-key target)) (js-string ""))
                                         (if target (nav-id window target) (js-string ""))
                                         index (jbool same-document) (jbool cancelable)
                                         (jbool can-intercept) (jbool user-initiated)
                                         (jbool hash-change) form-data download source
                                         classic-state
                                         (nav-id window state-entry))))
                (cond ((not (stringp result)) :continue)
                      ((string= (lisp-string result) "cancel") :cancel)
                      ((string= (lisp-string result) "intercept") :intercept)
                      ((string= (lisp-string result) "defer") :defer)
                      (t :continue)))
            (js-condition (c) (report-js-condition c) :continue))))))

(defun navigation-api-state (default)
  "The state that navigation.navigate() or reload() gives the entry, or DEFAULT."
  (if (eq *navigation-api-state* :none) default (car *navigation-api-state*)))

(defun navigation-pending-state (window)
  "The state for the entry that a navigation to another document of WINDOW
makes: that navigation.navigate() or reload() gave, or none."
  (let ((history (wdata :nav-history window)))
    (when history
      (setf (nav-history-pending-state history) (navigation-api-state :undefined)))))

(defun navigation-not-initial (window)
  "The document of WINDOW, which was the initial about:blank, is no longer
\(a javascript: URL gave it its content): its entry is not initial."
  (let ((entry (window-nav-entry window)))
    (when entry (setf (nav-entry-initial entry) nil))))

(defun navigation-commit (window kind &optional push keep-state)
  "A same-document navigation KIND of WINDOW commits: its entries change
\(:push a new one after the current one, :replace the current one, :reload
or :traverse nothing here), then PUSH (a function: the session history of
the browser is told), then the scripts (currententrychange).  KEEP-STATE:
the new entry has the navigation API state of the current one (a fragment),
unless navigation.navigate() gave one."
  (let* ((history (wdata :nav-history window))
         (disabled (or (null history) (navigation-disabled-p window)))
         (old (and history (nav-history-current history)))
         (state (navigation-api-state (if (and keep-state old) (nav-entry-state old) :undefined)))
         (disposed '()))
    (when (and history old)
      (let ((v (nav-history-entries history))
            (index (nav-history-index history)))
        (flet ((new-entry (key)
                 ;; (the initial about:blank stays so: its fragments)
                 (make-nav-entry :url (window-url-string window) :key (or key (nav-uuid))
                                 :id (nav-uuid) :state state
                                 :document (nav-document-token window)
                                 :origin (window-origin-key window)
                                 :initial (nav-entry-initial old))))
          (case kind
            (:push
             (setf disposed (coerce (subseq v (1+ index)) 'list)
                   (fill-pointer v) (1+ index))
             (vector-push-extend (new-entry nil) v)
             (setf (nav-history-index history) (1- (length v))))
            (:replace
             (setf disposed (list old)
                   (aref v index) (new-entry (nav-entry-key old))))
            (:reload
             (unless (eq *navigation-api-state* :none) (setf (nav-entry-state old) state)))))))
    (when push (funcall push))
    (unless disabled
      (with-window (window)
        (handler-case
            (call-helper "navCommitted" (js-string (navigation-type-name kind))
                         (nav-id window old)
                         (js-list (loop for e in disposed
                                        when (nav-by-id window (nav-entry-id e))
                                          collect (js-string (nav-entry-id e)))))
          (js-condition (c) (report-js-condition c)))))))

(defun navigation-url-update (window url kind classic-state)
  "HTML, the URL and history update steps: the document of WINDOW goes to
URL (a string) in a new entry (KIND :push) or the current one (:replace),
whose classic history state is CLASSIC-STATE; no event but currententrychange."
  (with-window (window)
    (set-current-url url)
    (setf (wdata :history-state window) classic-state)
    (navigation-commit window kind
                       (lambda ()
                         (funcall (host-history-push (window-host window))
                                  url (eq kind :replace) classic-state)))))

(defun navigation-traverse (window target)
  "The user (or history.back()) goes to TARGET, an entry of the document of
WINDOW: the navigate event, before anything changes.  False when it was
canceled."
  (cond ((or (null target) (eq target (window-nav-entry window))) t)
        ;; (the traversal again, after the precommit handlers: no event)
        ((and (wdata :nav-traverse-again window)
              (eq target (shiftf (wdata :nav-traverse-again window) nil)))
         t)
        (t
         (let ((result (navigation-fire window :traverse (nav-entry-url target)
                                        :same-document t :target target
                                        :hash-change (traverse-hash-change-p window target)
                                        :cancelable (null (wdata :parent-window window)))))
           ;; (intercepted: the scroll is restored by the Navigation API,
           ;; NAVIGATION-SCROLL-RESTORER)
           (when (eq result :intercept)
             (setf (wdata :nav-traverse-intercepted window) t))
           (not (member result '(:cancel :defer)))))))

(defun navigation-scroll-restorer (window restore)
  "A traversal of WINDOW within its document starts: RESTORE (a function, or
NIL) restores the scroll position of its entry, if the scripts intercept
it, when the Navigation API processes the scroll (HTML, restore scroll
position data: not when the document was scrolled since now)."
  (setf (wdata :nav-scroll-restorer window)
        (and restore
             (cons restore (with-window (window) (multiple-value-list (scroll-position)))))))

(defun traverse-hash-change-p (window target)
  (let ((old (current-url window))
        (new (clairn/url:parse-url (nav-entry-url target))))
    (and old new (not (stringp old))
         (clairn/url:url-equal old new :fragment nil)
         (not (equal (clairn/url:url-fragment old) (clairn/url:url-fragment new))))))

(defun navigation-traverse-commit (window target)
  "WINDOW is now at TARGET, an entry of its document (before popstate)."
  (let* ((history (wdata :nav-history window))
         (old (and history (nav-history-current history)))
         (moved (and history target (not (eq target old))
                     (find target (nav-history-entries history)))))
    (when moved
      (setf (nav-history-index history) (position target (nav-history-entries history))))
    (unless (or (null history) (navigation-disabled-p window))
      (with-window (window)
        (handler-case
            (call-helper "navCommitted" (js-string "traverse")
                         (if moved (nav-id window old) :null) (js-list '()))
          (js-condition (c) (report-js-condition c)))))))

(defun navigation-traverse-away (window target)
  "The navigable of WINDOW goes to TARGET, an entry of another document:
the navigate event (it cannot be canceled nor intercepted)."
  (when (and window target (not (window-closed window))
             (not (eq target (window-nav-entry window)))
             ;; (HTML: not to an entry of another origin)
             (equal (nav-entry-origin target) (window-origin-key window)))
    (navigation-fire window :traverse (nav-entry-url target) :target target :cancelable nil)))

(defun navigation-restored (window target)
  "WINDOW is shown again from the back/forward cache, at TARGET."
  (let ((history (wdata :nav-history window)))
    (when (and history target)
      (let ((old (nav-history-current history))
            (i (position target (nav-history-entries history))))
        (when i
          (setf (nav-history-index history) i
                (wdata :nav-activation window)
                (list (and old (equal (nav-entry-origin old) (window-origin-key window)) old)
                      target :traverse)))))))

(defun navigation-prune-forward (history &optional window)
  "The entries after the current one of HISTORY are gone (a frame added one).
WINDOW: the window that shows HISTORY, where dispose fires at the entries
that it knows, from a task."
  (when (and history (<= 0 (nav-history-index history)))
    (let* ((v (nav-history-entries history))
           (end (min (length v) (1+ (nav-history-index history))))
           (gone (coerce (subseq v end) 'list)))
      (setf (fill-pointer v) end)
      (when (and gone window (not (window-closed window)))
        (queue-task
         (lambda ()
           (unless (window-closed window)
             (let ((ids (loop for e in gone
                              when (nav-by-id window (nav-entry-id e))
                                collect (js-string (nav-entry-id e)))))
               (when ids
                 (with-window (window)
                   (handler-case (call-helper "navDispose" (js-list ids))
                     (js-condition (c) (report-js-condition c))))))))
         window)))))

(defun navigation-frame-pruned (element)
  "The joint session history lost the entries after the current one of the
navigable of the iframe ELEMENT (another navigable pushed one)."
  (let ((window (getf (node-plist element) :content-window)))
    (when (and window (not (window-closed window)))
      (navigation-prune-forward (wdata :nav-history window) window))))

(defun navigation-reload (window)
  "location.reload() and history.go(0) of WINDOW."
  (with-window (window)
    (let ((url (current-url-string)))
      (when (eq (navigation-fire window :reload url) :continue)
        (fire-beforeunload window)
        (navigation-pending-state window)
        (funcall (host-navigate (window-host window)) url :replace t :reload t)))))

;;; ---- the natives of the prelude

(defun nav-active-p () (not (window-closed *window*)))

(defnative "navActive" () (jbool (nav-active-p)))

(defnative "navUnloading" () (jbool (window-unloading-p *window*)))

(defnative "navEntries" ()
  (let ((window *window*))
    (js-list (mapcar (lambda (e) (nav-id window e)) (navigation-visible-entries window)))))

(defnative "navCurrent" () (navigation-current-id *window*))

(defnative "navInfo" ((id :str))
  ;; [url key id index sameDocument], or null when the document is not fully active
  (let* ((window *window*)
         (entry (nav-by-id window id)))
    (if (or (null entry) (window-closed window))
        :null
        (js-list (list (if (and (not (eq (nav-entry-document entry) (nav-document-token window)))
                                (getf (cdr (nav-entry-document entry)) :censored))
                           :null
                           (js-string (nav-entry-url entry)))
                       (js-string (nav-entry-key entry))
                       (js-string (nav-entry-id entry))
                       (or (position entry (navigation-visible-entries window)) -1)
                       (jbool (eq (nav-entry-document entry) (nav-document-token window))))))))

(defun nav-clone (value)
  (let ((clairn/js:*structured-clone-for-storage* t))
    (call-function (property (window-js *window*) "structuredClone") :undefined value)))

(defnative "navGetState" ((id :str))
  (let ((entry (nav-by-id *window* id)))
    (if (or (null entry) (window-closed *window*) (eq (nav-entry-state entry) :undefined))
        :undefined
        (nav-clone (nav-entry-state entry)))))

(defnative "navSerialize" (value) (nav-clone value))

(defnative "navSetState" (state)
  (let ((entry (window-nav-entry *window*)))
    (when entry (setf (nav-entry-state entry) state))
    :undefined))

(defnative "navActivation" ()
  (let ((window *window*)
        (activation (wdata :nav-activation *window*)))
    (if (or (null activation) (navigation-disabled-p window))
        :null
        (destructuring-bind (from entry kind) activation
          (js-list (list (nav-id window from) (nav-id window entry)
                         (js-string (navigation-type-name kind))))))))

(defnative "navResolve" ((url :str))
  (let ((resolved (resolve-url url (window-document *window*))))
    (if resolved (js-string resolved) :null)))

(defnative "navMustReplace" ((url :str))
  ;; HTML, navigation must be a replace: a javascript: URL, or from the
  ;; initial about:blank
  (jbool (or (string-prefix-p "javascript:" (ascii-downcase url))
             (getf (node-plist (window-document *window*)) :initial-about-blank))))

(defnative "navNavigate" ((url :str) (history :str) has-state state)
  ;; navigation.navigate(): HISTORY "auto" pushes, unless the URL is that
  ;; of the document
  ;; (HTML: without a state, the new entry's is undefined, not that of the
  ;; current one)
  (let ((*navigation-api-state* (list (if (value-to-boolean has-state) state :undefined)))
        (replace (or (string= history "replace")
                     (and (string= history "auto") (string= url (current-url-string))))))
    (navigate-to url :replace replace)
    :undefined))

(defnative "navReload" (has-state state)
  (let ((*navigation-api-state* (if (value-to-boolean has-state) (list state) :none)))
    (navigation-reload *window*)
    :undefined))

(defnative "navTraverse" ((key :str))
  ;; navigation.traverseTo(): to the nearest entry with KEY; "forbidden"
  ;; when sandboxing does not allow it
  (if (eq (nav-traverse-to-key key) :forbidden) (js-string "forbidden") :undefined))

(defnative "navStopLoad" ()
  ;; window.stop(): the navigation to another document that the browser
  ;; is to do is not done (HOST-NAVIGATE with no URL)
  (funcall (host-navigate (window-host *window*)) nil)
  :undefined)

(defnative "navTraverseCommit" ((key :str))
  ;; the precommit handlers of a traversal to KEY fulfilled: it is done
  ;; now, without the navigate event (NAVIGATION-TRAVERSE)
  (nav-traverse-to-key key t)
  :undefined)

(defun nav-traverse-to-key (key &optional again)
  (let* ((window *window*)
         (history (wdata :nav-history window))
         (v (nav-history-entries history))
         (i (nav-history-index history))
         (target (loop with best = nil
                       for e across v
                       for j from 0
                       do (when (and (string= (nav-entry-key e) key)
                                     (or (null best) (< (abs (- j i)) (abs (- best i)))))
                            (setf best j))
                       finally (return best))))
    (when target
      (when again (setf (wdata :nav-traverse-again window) (aref v target)))
      (let* ((go-to (host-history-go-to (window-host window)))
             (done (and go-to (funcall go-to (aref v target) (traversal-allowed window)
                                       (traversal-canceled window key)))))
        (cond ((eq done :forbidden) :forbidden)
              (done t)
              (t (funcall (host-history-go (window-host window)) (- target i)) t))))))

(defun traversal-canceled (window key)
  "What is done when the traversal to KEY that WINDOW asked for is canceled
by the navigate event of another document (the top-level one, which a
traversal of a frame moves too): the promises of traverseTo() are rejected."
  (lambda ()
    (unless (window-closed window)
      (with-window (window)
        (handler-case (call-helper "navTraverseCanceled" (js-string key))
          (js-condition (c) (report-js-condition c)))))))

(defun traversal-allowed (window)
  "For a traversal that WINDOW asks for, NIL when its document is not
sandboxed; else a function that tells whether WINDOW is allowed by
sandboxing to navigate a navigable that the traversal changes (an iframe
element, or :top) (HTML, perform a navigation API traversal)."
  (when (sandboxed-p :navigation window)
    (lambda (navigable)
      (let ((target (if (eq navigable :top)
                        (top-window window)
                        (getf (node-plist navigable) :content-window))))
        (or (null target) (allowed-to-navigate-p window target))))))

(defnative "navUpdate" ((url :str) (type :str) classic has-state state)
  ;; the scripts intercepted a navigation: it is done within the document
  ;; (HAS-STATE: the state that navigation.navigate() or reload() gave)
  (let ((window *window*)
        (*navigation-api-state* (if (value-to-boolean has-state) (list state) *navigation-api-state*)))
    (if (string= type "reload")
        (navigation-commit window :reload)
        (navigation-url-update window url (if (string= type "push") :push :replace) classic))
    :undefined))

(defnative "navRewritable" ((url :str))
  (jbool (url-rewritable-p (current-url-string) url)))

(defnative "navFocusChanges" ()
  (or (wdata :focus-changes *window*) 0))

(defnative "navFocusReset" ()
  (navigation-focus-reset *window*)
  :undefined)

(defnative "navDispatch" (target event)
  (let ((e (unwrap event)))
    (setf (event-trusted e) t)
    (jbool (dispatch-event (event-target-data target) e))))

(defnative "navCancel" (event)
  (let ((e (unwrap event)))
    (when (event-dispatching e) (setf (event-canceled e) t))
    :undefined))

(defnative "navErrorInfo" (value)
  ;; [message filename lineno colno] of the exception VALUE
  (multiple-value-bind (line column filename) (exception-position value)
    (js-list (list (js-string (exception-text value)) (js-string filename) line column))))

(defnative "navScroll" ((type :str) (url :str))
  ;; the scroll after an intercepted navigation (HTML, process scroll
  ;; behavior): a traversal restores the scroll position of its entry;
  ;; the others go to the fragment, or the top
  (if (string= type "traverse")
      (let ((restorer (shiftf (wdata :nav-scroll-restorer *window*) nil)))
        (when (and restorer (equal (cdr restorer) (multiple-value-list (scroll-position))))
          (funcall (car restorer))))
      ;; (no fragment, or none that is there: the top, and no :target)
      (let* ((parsed (clairn/url:parse-url url))
             (fragment (and parsed (clairn/url:url-fragment parsed))))
        (unless (and fragment (scroll-to-fragment fragment))
          (dolist (e (clairn/css:set-target-element (window-document *window*) nil))
            (invalidate :state e))
          (scroll-viewport 0 0 :auto))))
  :undefined)
