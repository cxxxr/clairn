;;;; Dedicated and shared workers.  A worker runs its script in a realm of
;;;; its own, whose global object is a DedicatedWorkerGlobalScope, and talks
;;;; with the page that made it by messages.  A shared worker (global
;;;; SharedWorkerGlobalScope) is one per origin, URL and name: each
;;;; SharedWorker of a page connects to it with a MessagePort (the connect
;;;; event of its global).  A service worker (global ServiceWorkerGlobalScope)
;;;; belongs to a registration (one per origin and scope), not to a page:
;;;; its window has an event loop of its own, a background loop of
;;;; clairn/loop, which runs whenever the loop of any page runs.  A
;;;; registration has up to three versions (installing, waiting, active);
;;;; the pages that have a ServiceWorkerRegistration for it follow them.
;;;; The active version is kept in the profile (its script, which runs
;;;; again when it is needed).
;;;;
;;;; The global of a worker is a WINDOW (made with :WORKER T) without the
;;;; members that belong to a document (window, document, history ...):
;;;; that way the timers, fetch, the event target and the prelude are those
;;;; of windows.  A worker has no thread of its own: it shares the event
;;;; loop of its page, and everything that crosses between the two (the
;;;; start of the script, each message, an error) is a task of that loop.
;;;;
;;;; The JavaScript side is in the prelude: the class Worker of the page,
;;;; and helpers.workerScope, which makes the global of a worker.

(defpackage :clairn/script/worker
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:default-fetch #:host #:host-device-pixel-ratio
                #:host-fetch #:host-get-cookies #:host-user-agent #:make-host #:wdata #:window
                #:window-closed #:window-console-hook #:window-document #:window-host #:window-js
                #:window-loop #:window-ready-state #:window-realm)
  (:import-from :clairn/script/binding #:call-helper #:call-reporting #:console-output #:jbool
                #:exception-text #:int #:js-entry #:js-list #:microtask-checkpoint #:nullish
                #:report-exception #:str #:with-window #:worker-error-to-parent)
  (:import-from :clairn/script/events #:fire-event #:has-listener-p)
  (:import-from :clairn/script/node #:focused-window #:window-inside-p)
  (:import-from :clairn/script/element #:queue-task #:top-window)
  (:import-from :clairn/script/events #:now-ms)
  (:import-from :clairn/script/context #:add-sandbox-flags #:connected-frames #:context-closed
                #:context-focus-fn #:context-opener #:context-window #:frame-current-window
                #:navigate-window #:open-in-new-context #:top-context #:window-context
                #:window-origin)
  (:import-from :clairn/script/origin #:current-url)
  (:import-from :clairn/script/window #:*navigation-client-id* #:*navigation-controller*
                #:decode-script #:defnative #:fetch-through-service-worker #:load-module
                #:creation-url #:make-client-id #:make-window
                #:navigation-request-init #:reset-initial-controller #:run-destroy-hooks
                #:service-worker-client-gone #:service-workers-registered-p
                #:service-worker-for-navigation #:set-initial-controller #:terminate-worker)
  (:import-from :clairn/script/net #:octets-object)
  (:import-from :clairn/script/loader #:javascript-mime-type-p #:run-module-script #:service-worker-response-now
                #:window-client-id #:worker-terminated)
  (:import-from :clairn/script/observers #:registration)
  (:import-from :clairn/dom #:document #:document-url #:make-document #:node-plist #:text)
  (:import-from :clairn/js #:catching-js-exceptions #:delete-property #:evaluate #:evaluate-module #:js-array-to-list
                #:js-array-to-vector #:js-number #:js-object-p #:js-string #:lisp-string
                #:module-loader #:property #:realm-hook #:value-to-boolean)
  (:import-from :clairn/loop)
  (:import-from :clairn/net)
  (:import-from :clairn/platform)
  (:import-from :clairn/url)
  (:export #:inherit-opener-controller #:navigation-client-id
           #:service-worker-navigation-response #:service-worker-subresource-response)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; interaction.lisp (which import them from here).
  (:export #:window-parent-window))
(in-package :clairn/script/worker)

(defstruct worker
  (id 0)
  parent                     ; the window that made the worker
  window                     ; the window of the worker, once its script is fetched
  callback                   ; (kind ...) in the parent: see the class Worker of the prelude
  url                        ; the URL string of the script
  (type :classic)            ; :classic or :module
  (name "")
  (shared nil)               ; a shared worker: (origin url name); a service worker:
                             ; (:service origin scope)
  (clients '())              ; the (window . callback) connected to a shared or service worker
  (state "parsed")           ; of a service worker
  (pending '())              ; (data . ports) posted before the script ran, newest first
                             ; (for a shared worker: (:connect . port); for a service
                             ; worker: (data ports source))
  (started nil)              ; the script has run: messages go to the worker
  (terminated nil)
  ;; of a service worker
  host                       ; the host its window is made with
  loop                       ; its event loop (a background loop)
  source                     ; the text of its script (it runs again when needed)
  registration               ; its SW-REGISTRATION
  (skip-waiting nil)         ; skipWaiting() was called
  (controlled '())           ; the windows it controls
  (fresh-until nil)          ; until when its script is fresh in the HTTP cache
  (imports '())              ; the scripts it imported: (url text . fresh-until)
  (routes nil)               ; the rules of its static router (addRoutes()), as JSON
  (busy 0))                  ; its message events not finished (their waitUntil())

(defparameter *worker-hidden-globals*
  '("document" "location" "history" "localStorage" "sessionStorage" "customElements"
    "frameElement" "length" "closed" "event" "status" "opener"
    "innerWidth" "innerHeight" "outerWidth" "outerHeight" "scrollX" "scrollY"
    "pageXOffset" "pageYOffset" "screenX" "screenY" "screenLeft" "screenTop"
    "devicePixelRatio" "getComputedStyle" "scrollTo" "scroll" "scrollBy"
    "alert" "confirm" "prompt" "open" "stop" "focus" "blur" "print"
    "moveTo" "moveBy" "resizeTo" "resizeBy" "captureEvents" "releaseEvents"
    "Window" "SharedWorker"
    ;; (the Navigation API)
    "navigation" "Navigation" "NavigationHistoryEntry" "NavigationDestination"
    "NavigationTransition" "NavigationActivation" "NavigationCurrentEntryChangeEvent"
    "NavigateEvent")
  "The members of the global of a window that the global of a worker does not have.")

(defparameter *shared-worker-hidden-globals* '("postMessage" "onmessage" "onmessageerror")
  "And those that the global of a shared worker does not have either.")

(defun service-worker-p (worker)
  (eq (first (worker-shared worker)) :service))

(defun worker-kind (worker)
  (cond ((service-worker-p worker) "service")
        ((worker-shared worker) "shared")
        (t "dedicated")))

(defvar *shared-workers* '() "The shared workers that run.")

(defvar *reserved-worker-clients* '()
  "The clients of workers whose scripts are being fetched (the reserved
clients of Service Workers: clients.get() of the resultingClientId finds
them): (client-id worker messages), MESSAGES those that service workers
posted to it meanwhile, newest first (see SERVICE-WORKER-CLIENT-POST).")

(defun release-reserved-client (worker)
  "WORKER is no longer fetching its script: the messages that service
workers posted to its reserved client, oldest first."
  (let ((entry (find worker *reserved-worker-clients* :key #'second)))
    (when entry
      (setf *reserved-worker-clients* (remove entry *reserved-worker-clients*))
      (reverse (third entry)))))

(defun find-worker (id &optional (window *window*))
  (find id (wdata :workers window) :key #'worker-id))

(defun worker-call-parent (worker &rest args)
  "Queue a task in the parent of WORKER that calls its callback with ARGS
\(Lisp strings become JavaScript strings)."
  (let ((parent (worker-parent worker)))
    (unless (or (null parent) (window-closed parent))
      (queue-task (lambda ()
                    (unless (worker-terminated worker)
                      (apply #'call-reporting (worker-callback worker) :undefined
                             (mapcar (lambda (a) (if (stringp a) (js-string a) a)) args))))
                  parent))))

(defun terminate-worker (worker)
  "The worker stops: its tasks and timers no longer run, its messages are dropped."
  (unless (worker-terminated worker)
    (setf (worker-terminated worker) t
          (worker-pending worker) '())
    (when (worker-loop worker)
      (clairn/loop:remove-background-loop (worker-loop worker)))
    (let ((window (worker-window worker)))
      (when window
        (setf (window-closed window) t)
        (run-destroy-hooks window)
        (dolist (w (wdata :workers window))
          (terminate-worker w))))))

(defun make-worker-window (worker url)
  "The window whose global is the DedicatedWorkerGlobalScope of WORKER;
URL: that of its script."
  (let* ((parent (worker-parent worker))
         (service (service-worker-p worker))
         (parent-host (if service (worker-host worker) (window-host parent)))
         (parsed (or (handler-case (clairn/url:parse-url url) (error () nil))
                     (clairn/url:parse-url "about:blank")))
         (document (make-document :url parsed))
         (host (make-host :fetch (host-fetch parent-host)
                          :get-cookies (host-get-cookies parent-host)
                          :user-agent (host-user-agent parent-host)
                          :device-pixel-ratio (host-device-pixel-ratio parent-host)))
         (window (make-window document :host host
                                       :loop (if service (worker-loop worker) (window-loop parent))
                                       :url parsed :worker t)))
    (setf (window-console-hook window) (and parent (window-console-hook parent))
          (window-ready-state window) "complete")
    ;; (the worker of a document of an opaque origin is of an opaque origin)
    (when (and parent (not service) (string= (window-origin parent) "null"))
      (add-sandbox-flags window (list :origin)))
    (with-window (window)
      (setf (wdata :worker) worker
            (wdata :name) (worker-name worker)
            (module-loader (window-realm window)) #'load-module)
      ;; (HTML: import() rejects in a service worker)
      (when service
        (setf (realm-hook (window-realm window) :dynamic-import) (constantly nil)))
      (let ((global (window-js window)))
        (dolist (name *worker-hidden-globals*)
          (delete-property global name))
        (cond ((service-worker-p worker) (delete-property global "postMessage"))
              ((worker-shared worker)
               (dolist (name *shared-worker-hidden-globals*)
                 (delete-property global name)))))
      (js-entry (call-helper "workerScope" (js-string url) (js-string (worker-kind worker))
                             (if (service-worker-p worker)
                                 (js-string (third (worker-shared worker)))
                                 :undefined)
                             (eq (worker-type worker) :module))))
    window))

(defun start-worker (worker source url &optional controller client-id)
  "Run SOURCE, the script of WORKER fetched from URL, in a new worker
global; then the messages that the page posted meanwhile.  CONTROLLER:
the service worker that controls the worker global; CLIENT-ID: its id as
a client (that of the fetch of its script).  The messages that service
workers posted to that client meanwhile come after the script ran (its
client message queue is enabled then)."
  (let ((client-messages (release-reserved-client worker)))
    (unless (or (worker-terminated worker) (window-closed (worker-parent worker)))
      (let ((window (make-worker-window worker url)))
        (setf (worker-window worker) window)
        (when controller
          (setf (wdata :controller window) controller))
        (when client-id
          (setf (wdata :client-id window) client-id))
        (with-window (window)
          (if (eq (worker-type worker) :module)
              (run-module-script source url)
              (js-entry (evaluate source :name url))))
        (setf (worker-started worker) t)
        (dolist (message (reverse (worker-pending worker)))
          (if (eq (car message) :connect)
              (connect-to-worker worker (cdr message))
              (deliver-to-worker worker (car message) (cdr message))))
        (setf (worker-pending worker) '())
        (dolist (message client-messages)
          (apply #'service-worker-client-post window message))))))

(defun worker-load-failed (worker &optional (kind "loaderror") status)
  (release-reserved-client worker)
  (when (string= kind "loaderror")
    (with-window ((worker-parent worker))
      (console-output :error (format nil "Failed to load the worker script ~A" (worker-url worker)))))
  (cond ((worker-shared worker)
         (setf *shared-workers* (remove worker *shared-workers*))
         (call-worker-clients worker kind (worker-url worker) (if status (js-number status) :null)))
        (t (worker-call-parent worker "loaderror"))))

(defun call-worker-clients (worker &rest args)
  "Queue a task in each window connected to the shared or service WORKER
that calls its callback with ARGS (Lisp strings become JavaScript strings)."
  (let ((args (mapcar (lambda (a) (if (stringp a) (js-string a) a)) args)))
    (dolist (client (reverse (worker-clients worker)))
      (let ((callback (cdr client)))
        (unless (window-closed (car client))
          (queue-task (lambda () (apply #'call-reporting callback :undefined args))
                      (car client)))))))

(defun connect-to-worker (worker port)
  "A task of the shared WORKER: the connect event of its global, with PORT."
  (deliver-to-worker worker :null (list port) "connect"))

(defun deliver-to-worker (worker data ports &optional (type "message") source)
  "A task of the worker: the message event (or TYPE) of its global, with a
copy of DATA (cloned in the page) made in the worker's realm.  SOURCE: the
CLIENT-INFO of the window that posted to a service worker, or
\(:service-worker WORKER-INFO origin) when a service worker posted."
  (let ((window (worker-window worker)))
    (queue-task
     (lambda ()
       (unless (worker-terminated worker)
         (let* ((failed nil)
                (received (js-entry
                            (catching-js-exceptions
                                ((call-helper "receiveMessage" data (js-list ports)))
                              (lambda (e) (declare (ignore e)) (setf failed t) :undefined)))))
           (if failed
               (fire-event window "messageerror" :iface "MessageEvent")
               (let* ((received (js-array-to-vector received))
                      (ports (svref received 1)))
                 (cond
                   ((and source (eq (first source) :service-worker))
                     ;; (an ExtendableMessageEvent from a service worker,
                     ;; whose source is a ServiceWorker)
                     (call-helper "serviceWorkerMessageEvent" (svref received 0) ports
                                  (info-js (second source)) (js-string (third source)) t))
                   (source
                     ;; (an ExtendableMessageEvent, whose source is a Client)
                     (call-helper "serviceWorkerMessageEvent" (svref received 0) ports
                                  (client-info-js source) (js-string (sixth source))))
                   (t
                     (fire-event window type :iface "MessageEvent"
                                             :fields (list* "data" (svref received 0)
                                                            "ports" ports
                                                            (and (string= type "connect")
                                                                 (list "source"
                                                                       (property ports "0"))))))))))))
     window)))

(defun exception-text (value)
  "\"Error: message\" for the thrown VALUE."
  (catching-js-exceptions ((lisp-string value))
    (lambda (e) (declare (ignore e)) "an exception")))

(defun worker-error-to-parent (worker value line column)
  "An uncaught exception VALUE in WORKER, thrown at LINE and COLUMN, that
its global did not cancel: the error event of the Worker object."
  (worker-call-parent worker "error" (concat "Uncaught " (exception-text value))
                      (worker-url worker) (js-number line) (js-number column)))

;;; ---- natives: the page side

(defnative "workerStart" ((url :str) source (type :str) (name :str) (callback :fn))
  ;; -> the id of the new worker.  SOURCE: the text of a blob: URL, or undefined
  (let* ((parent *window*)
         (worker (make-worker :id (setf (wdata :worker-count)
                                        (1+ (or (wdata :worker-count) 0)))
                              :parent parent :callback callback :url url
                              :type (if (string= type "module") :module :classic)
                              :name name)))
    (push worker (wdata :workers parent))
    (fetch-worker-script worker url source)
    (js-number (worker-id worker))))

(defun fetch-worker-script (worker url source)
  "Fetch the script of WORKER from URL (SOURCE: the text of a blob: URL,
or undefined) and start it."
  (let ((parent (worker-parent worker)))
    (if (nullish source)
        (let ((fetch (host-fetch (window-host parent)))
              (client-id (make-client-id)))
          (push (list client-id worker '()) *reserved-worker-clients*)
          ;; the script's request goes to the service worker whose scope
          ;; its URL is under, and again after a redirect that a service
          ;; worker answered with (one from the network is followed there);
          ;; the last service worker that saw it controls the worker
          (labels ((from (url last hops)
                     (let ((controller (service-worker-for-navigation url)))
                       (fetch-through-service-worker
                        parent url
                        (lambda () (funcall fetch url :cache t
                                            :referrer (document-url (window-document parent))
                                            :destination :script))
                        (lambda (&optional status reason headers body final type)
                          (declare (ignore reason))
                          (let ((location (and type controller status (<= 300 status 399)
                                               (cdr (assoc "location" headers
                                                           :test (lambda (name key)
                                                                   (string= name (ascii-downcase key))))))))
                            (cond ((or (window-closed parent) (worker-terminated worker))
                                   (release-reserved-client worker))
                                  ((and location (< hops 20))
                                   (from (handler-case
                                             (clairn/url:url-string
                                              (clairn/url:parse-url
                                               location (clairn/url:parse-url url)))
                                           (error () location))
                                         controller (1+ hops)))
                                  ((and status (< status 400) body)
                                   (start-worker worker (decode-script body headers nil)
                                                 (or final url) (or controller last)
                                                 client-id))
                                  (t (worker-load-failed worker "loaderror" status)))))
                        :mode "same-origin"
                        :destination (if (worker-shared worker) "sharedworker" "worker")
                        :worker controller :resulting-client-id client-id))))
            (from url nil 0)))
        (let ((text (str source)))
          ;; (a worker of a blob: URL has the controller of the page that
          ;; makes it)
          (queue-task (lambda ()
                        (start-worker worker text url
                                      (and (string-prefix-p "blob:" (str url))
                                           (wdata :controller parent))))
                      parent)))))

(defun live-worker-p (worker)
  "WORKER runs, and on the event loop of this window (a page of another
loop does not share it)."
  (not (or (worker-terminated worker)
           (window-closed (worker-parent worker))
           (and (worker-window worker) (window-closed (worker-window worker)))
           (not (eq (window-loop (worker-parent worker)) (window-loop *window*))))))

(defnative "sharedWorkerConnect" ((url :str) source (type :str) (name :str) port (callback :fn))
  ;; a SharedWorker: connect PORT to the shared worker of this origin, URL
  ;; and NAME, which starts when there is none
  (let* ((window *window*)
         (key (list (window-origin window) url name))
         (worker (find-if (lambda (w) (and (equal (worker-shared w) key) (live-worker-p w)))
                          *shared-workers*)))
    (setf *shared-workers* (remove-if (lambda (w) (or (worker-terminated w)
                                                     (window-closed (worker-parent w))))
                                    *shared-workers*))
    (unless worker
      (setf worker (make-worker :id (setf (wdata :worker-count)
                                          (1+ (or (wdata :worker-count) 0)))
                                :parent window :callback callback :url url
                                :type (if (string= type "module") :module :classic)
                                :name name :shared key))
      (push worker (wdata :workers window))
      (push worker *shared-workers*)
      (fetch-worker-script worker url source))
    (push (cons window callback) (worker-clients worker))
    (if (worker-started worker)
        (connect-to-worker worker port)
        (push (cons :connect port) (worker-pending worker))))
  :undefined)

(defnative "workerPost" ((id :int) data ports)
  (let ((worker (find-worker id)))
    (when (and worker (not (worker-terminated worker)))
      (let ((ports (if (js-object-p ports) (js-array-to-list ports) '())))
        (if (worker-started worker)
            (deliver-to-worker worker data ports)
            (push (cons data ports) (worker-pending worker))))))
  :undefined)

(defnative "workerTerminate" ((id :int))
  (let ((worker (find-worker id)))
    (when worker (terminate-worker worker)))
  :undefined)

;;; ---- natives: the worker side

(defnative "workerPostMessage" (data ports)
  (let ((worker (wdata :worker)))
    (when worker
      (worker-call-parent worker "message" data
                          (if (js-object-p ports) ports (js-list '())))))
  :undefined)

(defnative "workerEvaluate" ((source :str) (name :str))
  ;; run SOURCE as a classic script of the global of the worker (for
  ;; importScripts(): its let and const stay in the global scope)
  (evaluate source :name name))

(defnative "workerClose" ()
  ;; the tasks of the worker are dropped; what it posted is still delivered
  (let ((worker (wdata :worker)))
    (when worker
      (setf (worker-pending worker) '())
      (setf (window-closed *window*) t)
      ;; (its connections of IndexedDB close: no task of it runs again)
      (run-destroy-hooks *window*)))
  :undefined)

;;; ---- service workers
;;;
;;; A registration (origin, scope) has its versions: installing, waiting and
;;; active (WORKER structures).  The windows that have a
;;; ServiceWorkerRegistration for it follow it: their callback gets, in a
;;; task, ("update" installing waiting active), each [id, url, state] or
;;; null, whenever one of them changes; or ("loaderror" url status) and
;;; ("evalerror" url) when the script of a register() fails.

(defstruct (sw-registration (:conc-name registration-))
  origin scope
  installing waiting active
  (watchers '())             ; (window . callback)
  (update-via-cache "imports") ; "imports", "all" or "none"
  (preload nil)              ; navigation preload enabled
  (preload-header "true")    ; the value of Service-Worker-Navigation-Preload
  (removed nil))             ; unregistered

(defvar *service-worker-registrations* '())

(defvar *service-worker-clients* '()
  "The windows (not workers) that may be clients of service workers.")

(defvar *service-worker-client-count* 0
  "The windows made so far: the order of the clients of service workers.")

(defvar *service-worker-count* 0 "The ids of service workers (all windows share them).")

(defvar *service-workers-loaded-from* nil
  "The profile directory whose registrations are in *SERVICE-WORKER-REGISTRATIONS*.")

(defparameter *service-workers-header* "clairn-service-workers 1")

(defun ensure-service-workers-loaded ()
  "Add the registrations kept in the profile (their active versions, not
running) the first time they are looked at."
  (let ((dir (clairn/net:profile-directory)))
    (when (and dir (not (equal dir *service-workers-loaded-from*)))
      (setf *service-workers-loaded-from* dir)
      (dolist (record (handler-case
                          (clairn/net:read-records (concat dir "service-workers")
                                                   *service-workers-header*)
                        (error () nil)))
        (when (>= (length record) 4)
          (destructuring-bind (origin scope url source &optional type routes &rest more) record
            (declare (ignore more))
            (unless (find-registration origin scope)
              (let* ((reg (make-sw-registration :origin origin :scope scope))
                     (worker (make-service-worker reg url source nil
                                                  (if (equal type "module") :module :classic))))
                (setf (worker-state worker) "activated"
                      (worker-routes worker) (and routes (string/= routes "") routes)
                      (registration-active reg) worker)
                (setf *service-worker-registrations*
                      (append *service-worker-registrations* (list reg)))))))))))

(defun save-service-workers (dir)
  (clairn/net:write-records
   (concat dir "service-workers") *service-workers-header*
   (loop for reg in *service-worker-registrations*
         for active = (registration-active reg)
         when (and active (not (registration-removed reg)) (worker-source active))
           collect (list (registration-origin reg) (registration-scope reg)
                         (worker-url active) (worker-source active)
                         (if (eq (worker-type active) :module) "module" "classic")
                         (or (worker-routes active) "")))))

(clairn/net:register-profile-part "service-workers" 'save-service-workers)

(defun find-registration (origin scope)
  (find-if (lambda (r) (and (equal (registration-origin r) origin)
                            (equal (registration-scope r) scope)
                            (not (registration-removed r))))
           *service-worker-registrations*))

(defun window-registration (scope &optional (window *window*))
  (ensure-service-workers-loaded)
  (find-registration (window-origin window) scope))

(defun matching-registration (url-string)
  "The registration whose scope is the longest prefix of URL-STRING, or NIL."
  (ensure-service-workers-loaded)
  (let ((best nil))
    (dolist (reg *service-worker-registrations*)
      (let ((scope (registration-scope reg)))
        (when (and (not (registration-removed reg))
                   (string-prefix-p scope url-string)
                   (or (null best) (> (length scope) (length (registration-scope best)))))
          (setf best reg))))
    best))

(defun make-service-worker (reg url source &optional host (type :classic))
  (make-worker :id (incf *service-worker-count*) :url url :source source :host host
               :type type
               :registration reg
               :shared (list :service (registration-origin reg) (registration-scope reg))))

(defun worker-info (worker)
  "WORKER (or NIL) as the page sees it: (id url state)."
  (and worker (list (worker-id worker) (worker-url worker) (worker-state worker))))

(defun info-js (info)
  "INFO (of WORKER-INFO), made in the realm of *WINDOW*: [id, url, state] or null."
  (if info
      (js-list (list (js-number (first info)) (js-string (second info)) (js-string (third info))))
      :null))

(defun registration-snapshot (reg)
  (list (worker-info (registration-installing reg))
        (worker-info (registration-waiting reg))
        (worker-info (registration-active reg))))

(defun call-watchers (reg kind &rest args)
  "Queue a task in each window that follows REG that calls its callback
with KIND and ARGS (strings, numbers, :null, or the lists of WORKER-INFO)."
  (setf (registration-watchers reg)
        (remove-if (lambda (w) (window-closed (car w))) (registration-watchers reg)))
  (dolist (watcher (reverse (registration-watchers reg)))
    (let ((callback (cdr watcher)))
      (queue-task (lambda ()
                    (apply #'call-reporting callback :undefined (js-string kind)
                           (mapcar (lambda (a)
                                     (typecase a
                                       (string (js-string a))
                                       (list (info-js a))
                                       (integer (js-number a))
                                       (t a)))
                                   args)))
                  (car watcher)))))

(defun registration-snapshot-js (reg)
  "The versions of REG and its update via cache mode, in the realm of
*WINDOW*, as NOTIFY-REGISTRATION gives them."
  (js-list (append (mapcar #'info-js (registration-snapshot reg))
                   (list (js-string (registration-update-via-cache reg))))))

(defun notify-registration (reg)
  "The windows that follow REG are told its versions and their states, and
its update via cache mode."
  (apply #'call-watchers reg "update"
         (append (registration-snapshot reg) (list (registration-update-via-cache reg)))))

(defun watch-registration (reg callback &optional (window *window*))
  (let ((watcher (assoc window (registration-watchers reg))))
    (if watcher
        (setf (cdr watcher) callback)
        (push (cons window callback) (registration-watchers reg)))))

(defun live-controlled (worker)
  (setf (worker-controlled worker)
        (remove-if #'window-closed (worker-controlled worker))))

(defun make-redundant (worker)
  (unless (or (null worker) (string= (worker-state worker) "redundant"))
    (setf (worker-state worker) "redundant")
    (terminate-worker worker)))

(defun start-service-worker (worker)
  "Make the window of WORKER, on an event loop of its own, and run its
script.  True when the script ran without throwing."
  (let ((loop (clairn/loop:make-event-loop)))
    (setf (worker-loop worker) loop)
    (clairn/loop:add-background-loop loop)
    (let ((window (make-worker-window worker (worker-url worker)))
          (ok t))
      (setf (worker-window worker) window
            (clairn/loop::event-loop-after-task loop)
            (lambda ()
              (unless (window-closed window)
                (with-window (window) (microtask-checkpoint window)))))
      (with-window (window)
        (js-entry (catching-js-exceptions ((if (eq (worker-type worker) :module)
                                               (multiple-value-bind (namespace pending)
                                                   (evaluate-module (worker-source worker)
                                                                    :name (worker-url worker))
                                                 ;; (a service worker may not await at its
                                                 ;; top level)
                                                 (when pending (setf ok nil))
                                                 namespace)
                                               (evaluate (worker-source worker)
                                                         :name (worker-url worker))))
                    (lambda (e) (setf ok nil) (report-exception e) :undefined)))
        (when (eq (worker-type worker) :module)
          (note-imported-modules worker)))
      (setf (worker-started worker) t)
      ;; (the messages posted meanwhile: (data ports source))
      (dolist (message (reverse (worker-pending worker)))
        (apply #'deliver-to-worker worker (first message) (second message) "message"
               (cddr message)))
      (setf (worker-pending worker) '())
      ok)))

(defun note-imported-modules (worker)
  "The modules that the module script of WORKER imported (statically) are
its imported scripts, for the byte check of its updates."
  (dolist (module (reverse (wdata :module-sources)))
    (unless (assoc (car module) (worker-imports worker) :test #'string=)
      (setf (worker-imports worker)
            (append (worker-imports worker) (list (list (car module) (cdr module))))))))

(defun ensure-service-worker-running (worker &optional host)
  "WORKER (an active version) runs: its script runs again when it has no
window (a registration kept in the profile).  HOST: that of a window of
its origin, used when WORKER has none."
  (when (and host (null (worker-host worker)))
    (setf (worker-host worker) host))
  (when (and (not (worker-terminated worker)) (worker-host worker)
             (null (worker-window worker)))
    (start-service-worker worker))
  (and (worker-window worker) (not (window-closed (worker-window worker)))))

(defun newest-version (reg)
  (or (registration-installing reg) (registration-waiting reg) (registration-active reg)))

(defun cache-fresh-until (headers)
  "Until when (a universal time) a response with HEADERS is fresh in the HTTP
cache by its Cache-Control max-age, or NIL."
  (let* ((control (cdr (assoc "cache-control" headers
                              :test (lambda (name key) (string= name (ascii-downcase key))))))
         (at (and control (search "max-age=" (ascii-downcase control))))
         (seconds (and at (parse-integer control :start (+ at 8) :junk-allowed t))))
    (and seconds (plusp seconds) (+ (get-universal-time) seconds))))

(defun fresh-p (until)
  (and until (< (get-universal-time) until)))

(defun imports-changed-p (worker mode fetch)
  "Whether a script that WORKER imported is not the same any more: those
fresh in the HTTP cache are (unless MODE is \"none\"), the others are
fetched again (with FETCH, which blocks)."
  (loop for (url text . until) in (worker-imports worker)
        thereis (and (not (and (string/= mode "none") (fresh-p until)))
                     (multiple-value-bind (status reason headers body)
                         (funcall fetch url :destination :script)
                       (declare (ignore reason))
                       ;; (one that fails to load is not a change)
                       (and status (< status 400) body
                            (not (equal (decode-script body headers nil) text)))))))

(defun fetch-service-worker-script (reg url host loop &optional done (mode (registration-update-via-cache reg))
                                                                 type)
  "The update job of REG: fetch its script URL; when it differs from that
of the newest version (or a script it imported does), a new version
installs.  MODE: the update via cache mode of the job, which REG takes
when the script is fetched.  TYPE: :classic or :module (by default that
of the newest version).  DONE (when given) is called with NIL, or with the
kind and the status of the failure."
  (let* ((fetch (host-fetch host))
         (newest (newest-version reg))
         (type (or type (if newest (worker-type newest) :classic)))
         (same (and newest (string= (worker-url newest) url)
                    (eq (worker-type newest) type))))
    (clairn/loop:start-async
     loop
     (lambda ()
       (if (and same (string= mode "all") (fresh-p (worker-fresh-until newest)))
           ;; (the script comes from the HTTP cache)
           (values 200 "OK" '(("content-type" . "text/javascript")) :cached url
                   (imports-changed-p newest mode fetch))
           (multiple-value-bind (status reason headers body final)
               (funcall fetch url :destination :serviceworker :mode :same-origin
                                  :origin (registration-origin reg))
             (values status reason headers body final
                     (and same (< (or status 500) 400) body
                          (imports-changed-p newest mode fetch))))))
     (lambda (&optional status reason headers body final imports-changed &rest more)
       (declare (ignore reason more))
       (flet ((fail (kind status)
                (call-watchers reg kind url (or status :null))
                (forget-empty-registration reg)
                (when done (funcall done kind status))))
         (cond
           ((registration-removed reg))
           ;; (the script's request has redirect mode "error": a redirect
           ;; fails whatever its target answers)
           ((and final (string/= final url))
            (fail "redirect" nil))
           ((not (and status (< status 400) body))
            (fail "loaderror" status))
           ((not (javascript-mime-type-p
                  (cdr (assoc "content-type" headers
                              :test (lambda (name key) (string= name (ascii-downcase key)))))))
            (fail "mimeerror" nil))
           ;; (a cached script was checked when it was fetched)
           ((and (not (eq body :cached))
                 (scope-refusal (registration-scope reg) url headers))
            (fail "scope" (scope-refusal (registration-scope reg) url headers)))
           (t
            (let ((source (if (eq body :cached)
                              (worker-source newest)
                              (decode-script body headers nil)))
                  (newest (newest-version reg)))
              (cond ((and newest (string= (worker-url newest) url)
                          (eq (worker-type newest) type)
                          (equal (worker-source newest) source)
                          (not imports-changed))
                     (setf (registration-update-via-cache reg) mode)
                     (notify-registration reg)
                     (when done (funcall done nil nil)))
                    (t (install-service-worker reg url source host done
                                               (if (eq body :cached)
                                                   (worker-fresh-until newest)
                                                   (cache-fresh-until headers))
                                               mode type)))))))))))

(defun scope-refusal (scope url headers)
  "NIL when the path of SCOPE is under the max scope of the service worker
script URL: its directory, or the path of the Service-Worker-Allowed header
of HEADERS (which must be of the origin of URL).  Otherwise the reason."
  (let* ((script (clairn/url:parse-url url))
         (allowed (cdr (assoc "service-worker-allowed" headers
                              :test (lambda (name key) (string= name (ascii-downcase key))))))
         (max-url (and allowed (handler-case (clairn/url:parse-url allowed script)
                                 (error () nil))))
         (path (clairn/url:url-path-string (clairn/url:parse-url scope)))
         (max (cond (max-url (clairn/url:url-path-string max-url))
                    (t (let ((dir (clairn/url:url-path-string script)))
                         (subseq dir 0 (1+ (or (position #\/ dir :from-end t) -1))))))))
    (cond ((and allowed
                (or (null max-url)
                    (string/= (clairn/url:url-origin max-url) (clairn/url:url-origin script))))
           "The Service-Worker-Allowed header of the script is invalid or cross-origin.")
          ((not (and (<= (length max) (length path)) (string= max path :end2 (length max))))
           (format nil "The path of the provided scope ('~A') is not under the max scope allowed ('~A'). Adjust the scope, move the Service Worker script, or use the Service-Worker-Allowed HTTP header to allow the scope."
                   path max)))))

(defun install-service-worker (reg url source host &optional done fresh-until mode
                                                             (type :classic))
  "A new version of REG with the script SOURCE (of TYPE): it runs, then its
install event.  DONE: as for FETCH-SERVICE-WORKER-SCRIPT, called (with a
third argument, true) when it starts installing."
  (let ((worker (make-service-worker reg url source host type))
        (old-mode (registration-update-via-cache reg)))
    (setf (worker-fresh-until worker) fresh-until)
    ;; (its script imports scripts by the MODE of the job)
    (when mode (setf (registration-update-via-cache reg) mode))
    (cond ((start-service-worker worker)
           (make-redundant (registration-installing reg))
           (setf (registration-installing reg) worker
                 (worker-state worker) "installing")
           ;; (the job resolves first, then the windows see the version)
           (when done (funcall done nil nil t))
           (notify-registration reg)
           (with-window ((worker-window worker))
             (js-entry (call-helper "serviceWorkerInstall" (registration-snapshot-js reg)))))
          (t
           ;; a script that throws is not installed
           (setf (registration-update-via-cache reg) old-mode)
           (make-redundant worker)
           (call-watchers reg "evalerror" url)
           (when done (funcall done "evalerror" nil))
           (forget-empty-registration reg)))))

(defun forget-empty-registration (reg)
  (unless (newest-version reg)
    (setf *service-worker-registrations* (remove reg *service-worker-registrations*))))

(defun service-worker-installed (worker ok)
  (let ((reg (worker-registration worker)))
    (when (and reg (eq (registration-installing reg) worker))
      (setf (registration-installing reg) nil)
      (cond (ok
             (make-redundant (registration-waiting reg))
             (setf (registration-waiting reg) worker
                   (worker-state worker) "installed")
             (notify-registration reg)
             (try-activate reg))
            (t
             (make-redundant worker)
             (notify-registration reg)
             (forget-empty-registration reg))))))

(defun try-activate (reg)
  "The waiting version of REG becomes active when there is no active one,
when it called skipWaiting(), or when the active one controls no window
(and the active one has finished its message events)."
  (let ((waiting (registration-waiting reg))
        (active (registration-active reg)))
    (when (and waiting (not (registration-removed reg))
               ;; (the active version finishes its events first)
               (not (and active (plusp (worker-busy active))))
               (or (null active) (worker-skip-waiting waiting)
                   (null (live-controlled active))))
      (let ((clients (and active (live-controlled active))))
        (make-redundant active)
        (setf (registration-active reg) waiting
              (registration-waiting reg) nil
              (worker-state waiting) "activating")
        ;; the windows that the old version controlled are now controlled
        ;; by the new one
        (dolist (client clients)
          (set-window-controller client waiting))
        (notify-registration reg)
        (with-window ((worker-window waiting))
          (js-entry (call-helper "serviceWorkerActivate" (registration-snapshot-js reg))))))))

(defun set-window-controller (window worker &optional always)
  "WORKER now controls WINDOW (its controllerchange event, when WINDOW had
a controller or ALWAYS)."
  (let ((old (wdata :controller window)))
    (unless (eq old worker)
      (when old
        (setf (worker-controlled old) (remove window (worker-controlled old))))
      (setf (wdata :controller window) worker)
      (when worker (pushnew window (worker-controlled worker)))
      (when (or old always)
        (queue-task (lambda () (js-entry (call-helper "controllerChanged"))) window)))))

(defun service-worker-activated (worker)
  (when (and (string= (worker-state worker) "activating")
             (eq (registration-active (worker-registration worker)) worker))
    (setf (worker-state worker) "activated")
    (notify-registration (worker-registration worker))
    (clairn/net:profile-changed "service-workers")))

(defun find-service-worker-by-id (id)
  (dolist (reg *service-worker-registrations*)
    (dolist (w (list (registration-installing reg) (registration-waiting reg)
                     (registration-active reg)))
      (when (and w (= (worker-id w) id)) (return-from find-service-worker-by-id w)))))

(defun unregister-service-worker (reg)
  "REG goes: no window is controlled by it from now; its versions become
redundant once no window is controlled by them."
  (setf (registration-removed reg) t)
  (make-redundant (registration-installing reg))
  (make-redundant (registration-waiting reg))
  (setf (registration-installing reg) nil (registration-waiting reg) nil)
  (let ((active (registration-active reg)))
    (when (and active (null (live-controlled active)))
      (make-redundant active)
      (setf (registration-active reg) nil)))
  (notify-registration reg)
  (setf *service-worker-registrations* (remove reg *service-worker-registrations*))
  (clairn/net:profile-changed "service-workers"))

(defun service-worker-client-gone (window)
  "WINDOW, which a service worker may control, went: a waiting version may
now activate; the version of a registration that went becomes redundant."
  (setf *service-worker-clients* (remove window *service-worker-clients*))
  (let ((worker (wdata :controller window)))
    (when worker
      (setf (worker-controlled worker) (remove window (worker-controlled worker)))
      (let ((reg (worker-registration worker)))
        (cond ((and (registration-removed reg) (null (live-controlled worker)))
               (make-redundant worker))
              ((registration-waiting reg) (try-activate reg)))))))

;;; natives: the page side

(defun job-callback (window done)
  "A DONE function for FETCH-SERVICE-WORKER-SCRIPT that calls the JS function
DONE in WINDOW with the kind and the status of the failure (or null), and
1 when a new version starts installing."
  (lambda (kind status &optional installing)
    (queue-task (lambda ()
                  (call-reporting done :undefined (if kind (js-string kind) :null)
                                  (cond ((stringp status) (js-string status))
                                        (status (js-number status))
                                        (t :null))
                                  (if installing (js-number 1) :null)))
                window)))

(defnative "serviceWorkerRegister" ((url :str) (scope :str) (callback :fn) (mode :str) (type :str)
                                    (done :fn))
  ;; register the script URL (of TYPE, "classic" or "module") for SCOPE
  ;; with the update via cache MODE;
  ;; CALLBACK follows the registration, DONE gets the result of the job
  ;; (as for serviceWorkerUpdate)
  (note-service-worker-client)
  (let* ((window *window*)
         (reg (or (window-registration scope)
                  (let ((new (make-sw-registration :origin (window-origin window) :scope scope)))
                    (setf *service-worker-registrations*
                          (append *service-worker-registrations* (list new)))
                    new)))
         (newest (newest-version reg))
         (type (if (string= type "module") :module :classic)))
    (watch-registration reg callback)
    (if (and newest (string= (worker-url newest) url)
             (eq (worker-type newest) type)
             (string= mode (registration-update-via-cache reg)))
        (funcall (job-callback window done) nil nil)
        (fetch-service-worker-script reg url (window-host window) (window-loop window)
                                     (job-callback window done) mode type)))
  :undefined)

(defnative "serviceWorkerWatch" ((scope :str) (callback :fn))
  ;; -> [installing, waiting, active] of the registration of SCOPE, which
  ;; CALLBACK now follows, or null
  (note-service-worker-client)
  (let ((reg (window-registration scope)))
    (cond (reg (watch-registration reg callback)
               (js-list (append (mapcar #'info-js (registration-snapshot reg))
                                (list (js-string (registration-update-via-cache reg))))))
          (t :null))))

(defnative "serviceWorkerScopes" ()
  ;; -> the scopes registered for the origin of this window
  (note-service-worker-client)
  (ensure-service-workers-loaded)
  (let ((origin (window-origin)))
    (js-list (loop for reg in *service-worker-registrations*
                   when (and (equal (registration-origin reg) origin)
                             (not (registration-removed reg)))
                     collect (js-string (registration-scope reg))))))

(defnative "serviceWorkerSetPreload" ((scope :str) (what :str) (value :str))
  ;; the navigation preload of the registration of SCOPE: WHAT is "enable",
  ;; "disable" or "setHeaderValue" (to VALUE).  -> "ok", or "inactive" (no
  ;; active worker) or "gone"
  (let ((reg (window-registration scope)))
    (js-string
     (cond ((null reg) "gone")
           ((null (registration-active reg)) "inactive")
           ((string= what "setHeaderValue")
            (setf (registration-preload-header reg) value)
            "ok")
           (t (setf (registration-preload reg) (string= what "enable"))
              "ok")))))

(defnative "serviceWorkerPreloadState" ((scope :str))
  ;; -> [enabled, header value] of the registration of SCOPE, or null
  (let ((reg (window-registration scope)))
    (if reg
        (js-list (list (registration-preload reg) (js-string (registration-preload-header reg))))
        :null)))

(defnative "serviceWorkerUnregister" ((scope :str))
  (let ((reg (window-registration scope)))
    (cond (reg (unregister-service-worker reg) t)
          (t nil))))

(defnative "serviceWorkerUpdate" ((scope :str) (callback :fn))
  ;; fetch the script of the newest version again; CALLBACK gets null, or
  ;; the kind and the status of the failure
  (let* ((window *window*)
         (reg (window-registration scope))
         (newest (and reg (newest-version reg))))
    (if (null newest)
        (queue-task (lambda () (call-reporting callback :undefined (js-string "gone") :null)))
        (fetch-service-worker-script
         reg (worker-url newest) (window-host window) (window-loop window)
         (job-callback window callback))))
  :undefined)

(defnative "serviceWorkerPost" ((id :int) data ports)
  ;; (a service worker that runs its script for the first time is not yet a
  ;; version of its registration: it may still post to itself)
  (let* ((from (this-service-worker))
         (worker (or (find-service-worker-by-id id)
                     (and from (= (worker-id from) id) from))))
    (when (and worker (not (worker-terminated worker)))
      (let ((ports (if (js-object-p ports) (js-array-to-list ports) '()))
            (source (if from
                        (list :service-worker (worker-info from) (window-origin))
                        (client-info *window*))))
        (ensure-service-worker-running worker (window-host *window*))
        (if (worker-started worker)
            (deliver-to-worker worker data ports "message" source)
            (push (list data ports source) (worker-pending worker))))))
  :undefined)

(defnative "serviceWorkerController" ()
  ;; -> [id, url, state] of the service worker that controls this window, or null
  (note-service-worker-client)
  (let ((worker (wdata :controller)))
    (if (and worker (not (string= (worker-state worker) "redundant")))
        (info-js (worker-info worker))
        :null)))

;;; natives: the worker side

(defun this-service-worker ()
  (let ((worker (wdata :worker)))
    (and worker (service-worker-p worker) (not (worker-terminated worker)) worker)))

(defnative "serviceWorkerSelf" ()
  ;; -> [id, url, state] of this service worker, or null
  (info-js (worker-info (this-service-worker))))

(defnative "serviceWorkerBusy" ((delta :int))
  ;; this service worker started (1) or finished (-1) an event that may
  ;; keep it busy; a waiting version may activate once it is not
  (let ((worker (this-service-worker)))
    (when worker
      (setf (worker-busy worker) (max 0 (+ (worker-busy worker) delta)))
      (when (and (zerop (worker-busy worker)) (worker-registration worker)
                 (eq (registration-active (worker-registration worker)) worker))
        (try-activate (worker-registration worker)))))
  :undefined)

(defnative "serviceWorkerInstalled" (ok)
  (let ((worker (this-service-worker)))
    (when worker (service-worker-installed worker (value-to-boolean ok))))
  :undefined)

(defnative "serviceWorkerActivated" ()
  (let ((worker (this-service-worker)))
    (when worker (service-worker-activated worker)))
  :undefined)

(defnative "serviceWorkerImportedScript" ((url :str))
  ;; -> the text of the script at URL that this service worker imported (or
  ;; that the version before it imported and that is still fresh in the
  ;; HTTP cache), or null
  (let* ((worker (this-service-worker))
         (reg (and worker (worker-registration worker)))
         (own (and worker (assoc url (worker-imports worker) :test #'string=))))
    (cond (own (js-string (second own)))
          ((and reg (string/= (registration-update-via-cache reg) "none"))
           (let ((cached (loop for other in (list (registration-active reg)
                                                  (registration-waiting reg))
                               for entry = (and other (not (eq other worker))
                                                (assoc url (worker-imports other)
                                                       :test #'string=))
                               when (and entry (fresh-p (cddr entry))) return entry)))
             (cond (cached
                    (push cached (worker-imports worker))
                    (js-string (second cached)))
                   (t :null))))
          (t :null))))

(defnative "serviceWorkerImported" ((url :str) (text :str) (cache-control :str))
  ;; this service worker imported TEXT from URL
  (let ((worker (this-service-worker)))
    (when (and worker (not (assoc url (worker-imports worker) :test #'string=)))
      (setf (worker-imports worker)
            (append (worker-imports worker)
                    (list (list* url text (cache-fresh-until
                                           (list (cons "cache-control" cache-control)))))))))
  :undefined)

(defnative "serviceWorkerSkipWaiting" ()
  (let ((worker (this-service-worker)))
    (when worker
      (setf (worker-skip-waiting worker) t)
      (when (eq (registration-waiting (worker-registration worker)) worker)
        (try-activate (worker-registration worker)))))
  :undefined)

;;; The static router: the rules that InstallEvent.addRoutes() gave
;;; (checked and kept as JSON by the prelude, which evaluates them before
;;; the fetch event) stay with the version, for when its script runs again.

(defnative "serviceWorkerRoutes" ()
  ;; -> the JSON of the router rules of this service worker, or null
  (let ((worker (this-service-worker)))
    (if (and worker (worker-routes worker)) (js-string (worker-routes worker)) :null)))

(defnative "serviceWorkerSetRoutes" ((json :str))
  (let ((worker (this-service-worker)))
    (when worker (setf (worker-routes worker) json)))
  :undefined)

(defnative "serviceWorkerHasFetchHandler" ()
  ;; whether the global of this service worker listens to fetch events
  (jbool (has-listener-p *window* "fetch")))

;;; ---- the fetch event
;;;
;;; A window is controlled by the active version of the registration that
;;; its navigation matched (the controller); about:blank frames have that
;;; of their parent.  The requests of a controlled window (fetch(),
;;; XMLHttpRequest that is not synchronous) and the navigations (of the top
;;; level and of iframes) under the scope of a registration go first to the
;;; fetch event of the service worker; a response given to respondWith() is
;;; the response, else the request goes to the network.

(defvar *navigation-timeout-ms* 30000
  "How long a navigation waits for the response of a service worker.")

(defun service-worker-for-navigation (url-string)
  "The active service worker whose scope URL-STRING is under (an http: or
https: URL), or NIL."
  (when (and (stringp url-string)
             (or (string-prefix-p "http:" url-string) (string-prefix-p "https:" url-string)))
    (let* ((reg (matching-registration url-string))
           (active (and reg (registration-active reg))))
      (and active (not (worker-terminated active)) active))))

(defun set-initial-controller (window parent)
  "The controller of the new WINDOW (MAKE-WINDOW, not a worker)."
  (let* ((url (document-url (window-document window)))
         (scheme (and url (not (stringp url)) (clairn/url:url-scheme url)))
         (worker (cond ((and (eq *navigation-controller* :none)
                             (or (null url) (stringp url) (string= scheme "about")))
                        (and parent (wdata :controller parent)))
                       ;; (a document of a blob: URL of the origin of its
                       ;; parent has the controller of its parent)
                       ((and (member *navigation-controller* '(:none nil))
                             (equal scheme "blob") parent
                             (equal (window-origin window) (window-origin parent)))
                        (wdata :controller parent))
                       ((eq *navigation-controller* :none) nil)
                       (t *navigation-controller*))))
    (setf (wdata :client-order window) (incf *service-worker-client-count*))
    ;; only the windows of origins with registrations, and those that use
    ;; navigator.serviceWorker (NOTE-SERVICE-WORKER-CLIENT): the list holds
    ;; its windows until they go
    (when (or worker
              (let ((origin (window-origin window)))
                (some (lambda (reg) (equal (registration-origin reg) origin))
                      *service-worker-registrations*)))
      (pushnew window *service-worker-clients*))
    (when worker
      (setf (wdata :controller window) worker)
      (pushnew window (worker-controlled worker)))
    ;; (the resultingClientId of the fetch event of the navigation; the
    ;; frames that its document makes have ids of their own)
    (when (and *navigation-client-id* (not (eq *navigation-controller* :none)))
      (setf (wdata :client-id window) *navigation-client-id*
            *navigation-client-id* nil))))

(defun reset-initial-controller (window parent)
  "WINDOW, the Window of the initial about:blank of a frame, is that of a
new document now (REUSE-FRAME-WINDOW): it is a client of service workers
as a new window would be, with the controller and the id of the
navigation."
  (let ((old (wdata :controller window)))
    (when old
      (setf (worker-controlled old) (remove window (worker-controlled old)))))
  (setf (wdata :controller window) nil
        (wdata :client-id window) nil)
  (set-initial-controller window parent))

(defun inherit-opener-controller (window)
  "WINDOW, the initial about:blank of a context that a script opened (once
it has the origin of its opener: ATTACH-CONTEXT), has the controller of its
opener when it is of that origin (Service Workers: the creator's active
service worker)."
  (let* ((context (window-context window))
         (opener (and context (context-opener context)))
         (worker (and opener (not (window-closed opener)) (wdata :controller opener))))
    (when (and worker (null (wdata :controller window))
               (equal (window-origin window) (window-origin opener)))
      (setf (wdata :controller window) worker)
      (pushnew window (worker-controlled worker))
      (pushnew window *service-worker-clients*))))

(defun navigation-client-id (context url-string)
  "The id of the client that the document of a navigation of the top-level
browsing CONTEXT to URL-STRING will be: as Chrome (and as frames:
FRAME-NAVIGATION-CLIENT-ID), that of its initial about:blank when it goes
to a URL of its origin, the document taking the place of the about:blank;
else a new one."
  (let ((window (and context (context-window context)))
        (url (clairn/url:parse-url url-string)))
    (if (and window url (not (window-closed window))
             (getf (node-plist (window-document window)) :initial-about-blank)
             (equal (window-origin window) (clairn/url:url-origin url)))
        (window-client-id window)
        (make-client-id))))

(defun service-workers-registered-p ()
  "Whether some origin has a service worker registration: then each
redirect of a navigation is a request of its own, which the service
worker of its URL may answer."
  (ensure-service-workers-loaded)
  (and *service-worker-registrations* t))

(defun note-service-worker-client (&optional (window *window*))
  "WINDOW (a page, not a worker) uses navigator.serviceWorker: it may become
a client of a service worker of its origin (clients.claim, matchAll)."
  (unless (or (wdata :worker window) (window-closed window))
    (pushnew window *service-worker-clients*)))

(defun make-client-id ()
  "A new id of a client of service workers (a UUID)."
  (format nil "~8,'0x-~4,'0x-4~3,'0x-~4,'0x-~12,'0x"
          (random #x100000000) (random #x10000) (random #x1000)
          (logior #x8000 (random #x4000)) (random #x1000000000000)))

(defun window-client-id (&optional (window *window*))
  "The id of WINDOW as a client of service workers: that of the document
that its frame loads (FRAME-NAVIGATION-CLIENT-ID) when it is the initial
about:blank of the frame and that document is of its origin."
  (or (wdata :client-id window)
      (setf (wdata :client-id window)
            (let* ((element (wdata :frame-element window))
                   (reserved (and element
                                  (getf (node-plist (window-document window)) :initial-about-blank)
                                  (getf (node-plist element) :navigation-client-id))))
              (if (and reserved (equal (car reserved) (window-origin window))
                       (eq (getf (node-plist element) :content-window) window))
                  (cdr reserved)
                  (make-client-id))))))

(defvar *fetch-event-count* 0)

(defvar *fetch-event-callbacks* '() "(id . callback) of the fetch events not answered.")

(defun service-worker-host-for (worker)
  (or (worker-host worker)
      (setf (worker-host worker) (make-host :fetch #'default-fetch))))

(defun dispatch-fetch-event (worker callback &key url (method "GET") headers body
                                                  (mode "cors") (destination "")
                                                  (client-id "") (resulting-client-id "")
                                                  (referrer "") init)
  "Fire the fetch event of the service WORKER for a request; CALLBACK is
called in the main flow (in a task of the worker) with :FALLBACK (to the
network), NIL (a network error) or the list (status reason headers body
url type) of the response (TYPE: that of the Response, \"opaque\" for a
no-cors response of another origin).  INIT: ((name . value) ...), other
members of the Request (cache, credentials, redirect, integrity,
referrerPolicy, keepalive, isReloadNavigation, isHistoryNavigation; the
values are strings, \"true\" for a boolean that is)."
  (service-worker-host-for worker)
  (unless (ensure-service-worker-running worker)
    (return-from dispatch-fetch-event (funcall callback :fallback)))
  ;; (Service Workers: a navigation by GET whose registration has
  ;; navigation preload enabled is also sent to the network, with the
  ;; header value: the preloadResponse of the event)
  (let ((reg (worker-registration worker)))
    (when (and reg (registration-preload reg) (string= mode "navigate")
               (string= method "GET"))
      (setf init (append init (list (cons "navigationPreload"
                                          (registration-preload-header reg)))))))
  ;; (Fetch Metadata is not seen by the service worker: what the request
  ;; had so far goes with it hidden, for a fetch of it that passes it on)
  (let ((site (cdr (assoc "Sec-Fetch-Site" headers :test #'ascii-equal)))
        (origin (cdr (assoc "Origin" headers :test #'ascii-equal))))
    (setf headers (remove-if (lambda (h)
                               (or (string-prefix-p "sec-fetch-" (ascii-downcase (car h)))
                                   (ascii-equal (car h) "Origin")))
                             headers)
          init (append init
                       (and site (list (cons "_site" site)))
                       (and origin (list (cons "_origin" origin))))))
  (let ((id (incf *fetch-event-count*))
        (window (worker-window worker)))
    (push (cons id callback) *fetch-event-callbacks*)
    (queue-task
     (lambda ()
       (with-window (window)
         (js-entry
          (call-helper "serviceWorkerFetch" (js-number id) (js-string url) (js-string method)
                       (js-list (mapcar (lambda (h)
                                          (js-list (list (js-string (ascii-downcase (car h)))
                                                         (js-string (cdr h)))))
                                        headers))
                       (if body (octets-object body) :null)
                       (js-string mode) (js-string destination)
                       (js-string client-id) (js-string resulting-client-id)
                       (js-string referrer)
                       (js-list (mapcar (lambda (pair)
                                          (js-list (list (js-string (car pair))
                                                         (js-string (cdr pair)))))
                                        init))))))
     window)))

(defun answer-fetch-event (id result)
  (let ((entry (assoc id *fetch-event-callbacks*)))
    (when entry
      (setf *fetch-event-callbacks* (remove entry *fetch-event-callbacks*))
      (funcall (cdr entry) result))))

(defnative "serviceWorkerRespond" ((id :int) result)
  ;; RESULT: undefined (to the network), null (a network error) or
  ;; [status, statusText, [[name, value]...], bytes, url, type] (of an
  ;; opaque response, those of the response it hides)
  (answer-fetch-event
   id
   (cond ((eq result :undefined) :fallback)
         ((js-object-p result)
          (let ((v (js-array-to-vector result)))
            (list (int (svref v 0))
                  (str (svref v 1))
                  (mapcar (lambda (pair)
                            (let ((p (js-array-to-vector pair)))
                              (cons (str (svref p 0)) (str (svref p 1)))))
                          (js-array-to-list (svref v 2)))
                  (copy-seq (or (clairn/js:buffer-source-bytes (svref v 3)) (make-octets 0)))
                  (str (svref v 4))
                  (if (> (length v) 5) (str (svref v 5)) "default"))))
         (t nil)))
  :undefined)

(defun usable-fetch-result (result mode &optional init)
  "RESULT (of a fetch event) as the request of MODE may use it: Fetch, an
opaque response is a network error for a request that is not no-cors, a
cors one for a request in the same-origin mode, and
an opaqueredirect one for a request whose redirect mode (of INIT) is not
manual."
  (cond ((not (consp result)) result)
        ((and (string= (sixth result) "opaque") (not (string= mode "no-cors"))) nil)
        ((and (string= (sixth result) "cors") (string= mode "same-origin")) nil)
        ((and (string= (sixth result) "opaqueredirect")
              (not (equal (cdr (assoc "redirect" init :test #'string=)) "manual")))
         nil)
        (t result)))

(defun fetch-through-service-worker (window url network callback &key (method "GET") headers
                                                                      body (mode "cors")
                                                                      (destination "")
                                                                      (worker :controller)
                                                                      init
                                                                      (resulting-client-id ""))
  "Fetch URL for WINDOW: through the fetch event of WORKER (:CONTROLLER: the
controller of WINDOW) when there is one, else with NETWORK (a function
called away from the main flow that returns the values of a host fetch).
CALLBACK gets in the main flow, on the loop of WINDOW, status, reason,
headers, body, final URL and the type of the response of the service
worker (\"opaque\" ...; none from the network) (no values: a network
error).  INIT: as for DISPATCH-FETCH-EVENT."
  (let ((worker (if (eq worker :controller) (wdata :controller window) worker))
        (loop (window-loop window)))
    (flet ((from-network ()
             (clairn/loop:start-async loop network callback)))
      (if (and worker (not (worker-terminated worker))
               (or (string-prefix-p "http:" url) (string-prefix-p "https:" url)))
          (dispatch-fetch-event
           worker
           (lambda (result)
             (cond ((eq result :fallback)
                    (unless (window-closed window) (from-network)))
                   (t (setf result (usable-fetch-result result mode init))
                      (clairn/loop:post-task
                       loop (lambda ()
                              (unless (window-closed window)
                                (if result
                                    (destructuring-bind (status reason headers body final type)
                                        result
                                      (funcall callback status reason headers body
                                               (if (string= final "") url final)
                                               type))
                                    (funcall callback))))))))
           :url url :method method :headers headers :body body :mode mode
           :destination destination :init init
           :client-id (if (string= mode "navigate") "" (window-client-id window))
           :resulting-client-id resulting-client-id
           :referrer (or (cdr (assoc "referrer" init :test #'string=))
                         (let ((url (document-url (window-document window))))
                           (if (or (null url) (stringp url)) "" (clairn/url:url-string url)))))
          (from-network)))))

;; (a request that the main flow waits for: the worker's loop runs here
;; until the response comes)
(defun service-worker-response-now (worker url &key (method "GET") headers body (mode "no-cors")
                                                    (destination "") (client-id "")
                                                    (resulting-client-id "") (referrer "")
                                                    init)
  "Fire the fetch event of the service WORKER and wait for its response:
:FALLBACK (to the network), NIL (a network error) or (status reason headers
body final-url type).  INIT: as for DISPATCH-FETCH-EVENT."
  (let ((done nil) (result :fallback)
        (deadline (+ (clairn/platform:current-time-ms) *navigation-timeout-ms*)))
    (dispatch-fetch-event worker (lambda (r) (setf done t result r))
                          :url url :method method :headers headers :body body
                          :mode mode :destination destination :client-id client-id
                          :resulting-client-id resulting-client-id :referrer referrer
                          :init init)
    (loop until done
          do (clairn/loop:run-ready (worker-loop worker))
             (unless done
               (when (> (clairn/platform:current-time-ms) deadline) (return))
               (clairn/platform:wait-for-posted
                (min 20 (or (clairn/loop:next-delay (worker-loop worker)) 20)))))
    (cond ((not done) :fallback)
          ((consp result)
           (setf result (usable-fetch-result result mode
                                             (if (string= mode "navigate")
                                                 '(("redirect" . "manual"))
                                                 init)))
           (if (and result (string= (fifth result) ""))
               (list* (first result) (second result) (third result) (fourth result) url
                      (nthcdr 5 result))
               result))
          (t result))))

(defun navigation-request-init (&key reload history)
  "The INIT (DISPATCH-FETCH-EVENT) of the request of a navigation: RELOAD
(location.reload(), history.go(0)) or HISTORY (a traversal of the session
history)."
  (append (cond (reload '(("cache" . "no-cache")))
                ;; (HTML: a traversal takes its document from the cache when it can)
                (history '(("cache" . "force-cache"))))
          (and reload '(("isReloadNavigation" . "true")))
          (and history '(("isHistoryNavigation" . "true")))
          '(("credentials" . "include"))))

(defparameter *document-accept*
  '(("Accept" . "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"))
  "The Accept header of a navigation (that of clairn/net for a document),
which the fetch event sees.")

(defun service-worker-navigation-response (worker url &key (method "GET") headers body
                                                         reload history (resulting-client-id "")
                                                         referrer referrer-policy)
  "The response of the service WORKER to the navigation to URL (a
clairn/net response), NIL when it leaves it to the network (or does not
answer in time).  Signals an error when it gives a network error.  RELOAD
and HISTORY: as for NAVIGATION-REQUEST-INIT.  REFERRER: the referrer of the
request (a string, after its REFERRER-POLICY), NIL for none."
  (let ((result (service-worker-response-now worker url :method method
                                                        :headers (append headers
                                                                         *document-accept*)
                                                        :body body :mode "navigate"
                                                        :destination "document"
                                                        :resulting-client-id resulting-client-id
                                                        :referrer (or referrer "")
                                                        :init (append
                                                               (and referrer-policy
                                                                    (string/= referrer-policy "")
                                                                    (list (cons "referrerPolicy"
                                                                                referrer-policy)))
                                                               (navigation-request-init
                                                                :reload reload
                                                                :history history)))))
    (cond ((eq result :fallback) nil)
          ((null result) (error "The service worker gave a network error for ~A" url))
          (t (destructuring-bind (status reason headers body final &rest more) result
               (declare (ignore more))
               ;; (as Chrome: the document keeps the URL of the navigation,
               ;; whatever the URL of the response the worker gave; that of
               ;; a redirect is where its Location goes from)
               (clairn/net:make-response :status status :reason reason :headers headers
                                         :body body
                                         :url (clairn/url:parse-url
                                               (if (<= 300 status 399) final url))))))))

;;; The subresources of a controlled document that the browser fetches
;;; (style sheets, images, fonts) go through the fetch event too: the
;;; browser asks in the main flow, before it fetches.

(defun service-worker-subresource-response (window url &key (destination "") (mode "no-cors")
                                                            (credentials "include")
                                                            referrer (integrity ""))
  "The response of the controller of WINDOW to the request of URL (a
string) for a subresource of DESTINATION (\"style\", \"image\", \"font\"
...): :FALLBACK when WINDOW has no controller, or it leaves the request to
the network; NIL for a network error; else (status reason headers body
final-url type).  INTEGRITY: the integrity metadata of the request (an
integrity attribute).  Waits for the response."
  (let ((worker (and window (wdata :controller window))))
    (if (and worker (not (worker-terminated worker)) (not (window-closed window))
             (or (string-prefix-p "http:" url) (string-prefix-p "https:" url)))
        (service-worker-response-now
         worker url :mode mode :destination destination
                    :client-id (window-client-id window)
                    :referrer (cond ((stringp referrer) referrer)
                                    (referrer (clairn/url:url-string referrer))
                                    (t (let ((u (document-url (window-document window))))
                                         (if (or (null u) (stringp u))
                                             ""
                                             (clairn/url:url-string u)))))
                    :init (list (cons "credentials" credentials) (cons "integrity" integrity)))
        :fallback)))

;;; ---- clients
;;;
;;; The clients of a service worker are the windows of its origin (pages
;;; and frames) and its dedicated and shared workers (the globals of
;;; non-service workers): clients.matchAll() gives those it controls (or
;;; all of them), clients.claim() makes it the controller of those under
;;; its scope, Client.postMessage() posts to navigator.serviceWorker of the
;;; window or the worker.

(defun client-type (window)
  "The ClientType of WINDOW: \"window\", \"worker\" or \"sharedworker\"."
  (let ((worker (wdata :worker window)))
    (cond ((null worker) "window")
          ((worker-shared worker) "sharedworker")
          (t "worker"))))

(defun client-info (window)
  "WINDOW as a client: (id url frame-type focused visibility origin type).
Its URL is the creation URL (not one that pushState gave); a worker has
the frame type \"none\" and neither focus nor visibility."
  (let ((type (client-type window)))
    (list (window-client-id window)
          (let ((url (creation-url window)))
            (cond ((null url) "about:blank")
                  ((stringp url) url)
                  (t (clairn/url:url-string url))))
          ;; (a page that a script opened, with an opener, is auxiliary)
          (cond ((string/= type "window") "none")
                ((window-parent-window window) "nested")
                ((let ((context (window-context window)))
                   (and context (context-opener context)))
                 "auxiliary")
                (t "top-level"))
          ;; (as document.hasFocus())
          (and (string= type "window") (window-inside-p (focused-window window) window))
          "visible"
          (window-origin window)
          type)))

(defun client-info-js (info)
  "INFO (of CLIENT-INFO), made in the realm of *WINDOW*: [id, url,
frameType, focused, visibilityState, type]."
  (js-list (list (js-string (first info)) (js-string (second info)) (js-string (third info))
                 (and (fourth info) t) (js-string (fifth info)) (js-string (seventh info)))))

(defun worker-globals (windows)
  "The globals of the dedicated workers of WINDOWS (and theirs), and of the
shared workers, that run (not service workers)."
  (let ((found '())
        (stack (copy-list windows)))
    (flet ((add (w)
             (let ((global (and (not (service-worker-p w)) (not (worker-terminated w))
                                (worker-window w))))
               (when (and global (not (window-closed global)) (not (member global found)))
                 (push global found)
                 (push global stack)))))
      (dolist (w *shared-workers*)
        (add w))
      ;; (a stack, not recursion: the workers can nest deeply)
      (loop while stack
            do (dolist (w (wdata :workers (pop stack)))
                 (add w))))
    (nreverse found)))

(defun client-candidates (&optional workers)
  "The windows that may be clients: *SERVICE-WORKER-CLIENTS*, and the pages
and frames of their top-level windows (also frames made before the origin
had a registration); with WORKERS, also the globals of their workers."
  (let ((seen (make-hash-table :test 'eq))
        (queue '()))
    (dolist (w *service-worker-clients*)
      (unless (window-closed w)
        (push (top-window w) queue)
        (push w queue)))
    (loop while queue
          do (let ((w (pop queue)))
               (unless (or (gethash w seen) (window-closed w))
                 (setf (gethash w seen) t)
                 (dolist (frame (connected-frames w))
                   (push frame queue)))))
    (let ((windows (loop for w being the hash-keys of seen
                         unless (wdata :worker w) collect w)))
      (if workers
          (append windows (worker-globals windows))
          windows))))

(defun worker-clients-of (worker &optional all (type "window"))
  "The clients of the origin of the service WORKER, those that had the focus
last first, then the oldest first: those it controls, or ALL of them.
TYPE: the ClientType (\"window\", \"worker\", \"sharedworker\" or \"all\")."
  (let ((origin (registration-origin (worker-registration worker))))
    (remove-if-not (lambda (w)
                     (and (not (window-closed w))
                          (or (string= type "all") (string= type (client-type w)))
                          (or all (eq (wdata :controller w) worker))
                          (equal (window-origin w) origin)))
                   (stable-sort (sort (client-candidates (string/= type "window")) #'<
                                      :key (lambda (w) (or (wdata :client-order w) 0)))
                                #'> :key (lambda (w) (or (wdata :focus-order w) 0))))))

(defun find-client (worker id &optional (type "window"))
  (find id (worker-clients-of worker t type) :key #'window-client-id :test #'string=))

(defnative "serviceWorkerClients" (all (type :str))
  ;; -> [[id, url, frameType, focused, visibilityState, type] ...]: the
  ;; clients of TYPE that this worker controls, or ALL those of its origin
  (let ((worker (this-service-worker)))
    (js-list (and worker
                  (mapcar (lambda (w) (client-info-js (client-info w)))
                          (worker-clients-of worker (value-to-boolean all) type))))))

(defun find-reserved-client (worker id)
  "The entry of *RESERVED-WORKER-CLIENTS* of the client ID of a worker of the
origin of the service WORKER, whose script is being fetched."
  (let ((entry (find id *reserved-worker-clients* :key #'first :test #'string=)))
    (and entry
         (let ((client (second entry)))
           (and (not (worker-terminated client))
                (not (window-closed (worker-parent client)))
                (equal (window-origin (worker-parent client))
                       (registration-origin (worker-registration worker)))))
         entry)))

(defnative "serviceWorkerClientGet" ((id :str))
  ;; (also a worker whose script is being fetched: the resultingClientId
  ;; of the fetch event of its script, as Chrome)
  (let* ((worker (this-service-worker))
         (window (and worker (find-client worker id "all")))
         (reserved (and worker (null window) (find-reserved-client worker id))))
    (cond (window (client-info-js (client-info window)))
          (reserved
           (let ((client (second reserved)))
             (client-info-js (list id (worker-url client) "none" nil "visible"
                                   (window-origin (worker-parent client))
                                   (if (worker-shared client) "sharedworker" "worker")))))
          (t :null))))

(defnative "serviceWorkerClaim" ()
  ;; -> false when this worker is not the active version
  (let* ((worker (this-service-worker))
         (reg (and worker (worker-registration worker))))
    (when (and reg (eq (registration-active reg) worker)
               (member (worker-state worker) '("activating" "activated") :test #'string=))
      (dolist (window (worker-clients-of worker t))
        (let ((url (current-url window)))
          (when (and url (not (stringp url))
                     (eq (matching-registration (clairn/url:url-string url)) reg))
            (set-window-controller window worker t)
            (claim-dedicated-workers window worker))))
      t)))

(defun claim-dedicated-workers (window worker)
  "The dedicated workers of WINDOW (and theirs, also those of blob: URLs),
which it just claimed, are clients that the service WORKER controls now:
as Chrome, their fetches go to it."
  ;; (a stack, not recursion: the workers can nest deeply)
  (let ((stack (list window)))
    (loop while stack
          do (dolist (w (wdata :workers (pop stack)))
               (let ((global (and (not (worker-shared w)) (not (service-worker-p w))
                                  (not (worker-terminated w)) (worker-window w))))
                 (when (and global (not (window-closed global)))
                   (setf (wdata :controller global) worker)
                   (push global stack)))))))

;;; WindowClient.navigate(), focus() and clients.openWindow().  focus()
;;; and openWindow() need the service worker to be allowed to interact
;;; with windows (WINDOW-INTERACTION-ALLOWED-P: as Chrome, for a while
;;; after a notificationclick, which nothing fires yet).  navigate() and
;;; openWindow() give a token that the worker asks about
;;; (serviceWorkerNavigated) until the navigable shows another document.

(defvar *window-interaction-ms* 5000)

(defun allow-window-interaction (&optional (window *window*))
  "The service worker of WINDOW (its global) may focus and open windows for
a while (a notificationclick)."
  (setf (wdata :window-interaction-time window) (now-ms)))

(defun window-interaction-allowed-p (&optional (window *window*))
  (let ((time (wdata :window-interaction-time window)))
    (and time (< (- (now-ms) time) *window-interaction-ms*))))

(defvar *client-navigations* (make-hash-table)
  "Token -> (old-window current-fn deadline) of navigate() and openWindow().")

(defvar *client-navigation-count* 0)

(defun watch-client-navigation (old current-fn)
  (let ((token (incf *client-navigation-count*)))
    (setf (gethash token *client-navigations*)
          (list old current-fn (+ (now-ms) *navigation-timeout-ms*)))
    token))

(defun window-url-string (window)
  (let ((url (current-url window)))
    (cond ((null url) "about:blank")
          ((stringp url) url)
          (t (clairn/url:url-string url)))))

(defun http-url-p (url-string)
  (or (string-prefix-p "http:" url-string) (string-prefix-p "https:" url-string)))

(defnative "serviceWorkerClientNavigate" ((id :str) (url :str))
  ;; -> a token, or the message of the TypeError
  (let* ((worker (this-service-worker))
         (window (and worker (find-client worker id))))
    (cond ((null window) (js-string "The client was not found."))
          ((not (eq (wdata :controller window) worker))
           (js-string "This service worker is not the client's active service worker."))
          ((not (http-url-p url)) (js-string (format nil "Cannot navigate to URL: ~A" url)))
          ;; (Mixed Content: a frame of a secure page goes to no http: URL)
          ((and (wdata :frame-element window) (string-prefix-p "http:" url)
                (string-prefix-p "https:" (window-url-string (top-window window))))
           (js-string (format nil "Mixed Content: cannot navigate the frame to ~A" url)))
          (t
           (let* ((element (wdata :frame-element window))
                  (context (and (null element) (window-context window)))
                  (current (cond (element (lambda () (frame-current-window element)))
                                 (context (lambda () (context-window context)))
                                 (t (lambda () (and (not (window-closed window)) window))))))
             (queue-task (lambda ()
                           (unless (window-closed window)
                             (navigate-window window url :replace t)))
                         window)
             (js-number (watch-client-navigation window current)))))))

(defnative "serviceWorkerOpenWindow" ((url :str))
  ;; -> a token, the message of the TypeError (a string), or false (not
  ;; allowed: InvalidAccessError)
  (let* ((worker (this-service-worker))
         (opener (and worker (find-if (lambda (w) (top-context w))
                                      (worker-clients-of worker t)))))
    (cond ((null worker) (js-string "The service worker is gone."))
          ((not (http-url-p url)) (js-string (format nil "Cannot open URL: ~A" url)))
          ((not (window-interaction-allowed-p)) nil)
          ((null opener) (js-string "No window can be opened."))
          (t
           (setf (wdata :window-interaction-time *window*) nil)
           (let ((context (open-in-new-context opener url :noopener t)))
             (if context
                 (js-number (watch-client-navigation nil (lambda () (context-window context))))
                 (js-string "No window was opened.")))))))

(defnative "serviceWorkerNavigated" ((token :int))
  ;; -> undefined (not yet), false (it failed), null (another origin) or
  ;; the client of the new document
  (let ((entry (gethash token *client-navigations*))
        (worker (this-service-worker)))
    (if (null entry)
        nil
        (destructuring-bind (old current-fn deadline) entry
          (let ((new (funcall current-fn)))
            (cond ((and new (not (eq new old)) (not (window-closed new))
                        (not (string= (window-url-string new) "about:blank")))
                   (remhash token *client-navigations*)
                   (cond ((and worker (equal (window-origin new)
                                             (registration-origin (worker-registration worker))))
                          (note-service-worker-client new)
                          (client-info-js (client-info new)))
                         (t :null)))
                  ((or (null worker) (> (now-ms) deadline))
                   (remhash token *client-navigations*)
                   nil)
                  (t :undefined)))))))

(defnative "serviceWorkerClientFocus" ((id :str))
  ;; -> the client, or false (not allowed: InvalidAccessError)
  (let* ((worker (this-service-worker))
         (window (and worker (find-client worker id))))
    (cond ((or (null window) (not (window-interaction-allowed-p))) nil)
          (t (setf (wdata :window-interaction-time *window*) nil)
             (let ((context (top-context window)))
               (when (and context (not (context-closed context)))
                 (funcall (context-focus-fn context))))
             (client-info-js (client-info window))))))

(defun service-worker-client-post (window data ports info origin)
  "Queue a task in the client WINDOW (a window or the global of a worker):
the message event of its navigator.serviceWorker, with DATA and PORTS
\(cloned in the service worker), whose source is the service worker of
INFO (of WORKER-INFO) and whose origin is ORIGIN."
  (queue-task (lambda ()
                (unless (window-closed window)
                  (js-entry (call-helper "serviceWorkerMessage" data
                                         (if (js-object-p ports) ports (js-list '()))
                                         (info-js info) (js-string origin)))))
              window))

(defnative "serviceWorkerClientPost" ((id :str) data ports)
  ;; post DATA (cloned here) to navigator.serviceWorker of the client ID: a
  ;; window or a worker; a worker whose script is being fetched gets it
  ;; once its script ran
  (let* ((worker (this-service-worker))
         (window (and worker (find-client worker id "all")))
         (reserved (and worker (null window) (find-reserved-client worker id))))
    (when (or window reserved)
      (let ((message (list data ports (worker-info worker)
                           (window-origin (worker-window worker)))))
        (if window
            (apply #'service-worker-client-post window message)
            (push message (third reserved))))))
  :undefined)
