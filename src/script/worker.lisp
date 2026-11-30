;;;; Dedicated and shared workers.  A worker runs its script in a realm of
;;;; its own, whose global object is a DedicatedWorkerGlobalScope, and talks
;;;; with the page that made it by messages.  A shared worker (global
;;;; SharedWorkerGlobalScope) is one per origin, URL and name: each
;;;; SharedWorker of a page connects to it with a MessagePort (the connect
;;;; event of its global).  A service worker (global ServiceWorkerGlobalScope)
;;;; is one per origin and scope: its script runs, then the install and
;;;; activate events, and the pages that registered it follow its state.  It
;;;; does not see the requests of the pages (they have no controller).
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

(in-package :clairn.script)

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
                             ; (for a shared worker: (:connect . port))
  (started nil)              ; the script has run: messages go to the worker
  (terminated nil))

(defparameter *worker-hidden-globals*
  '("document" "location" "history" "localStorage" "sessionStorage" "customElements"
    "frameElement" "length" "closed" "event" "status" "opener"
    "innerWidth" "innerHeight" "outerWidth" "outerHeight" "scrollX" "scrollY"
    "pageXOffset" "pageYOffset" "screenX" "screenY" "screenLeft" "screenTop"
    "devicePixelRatio" "getComputedStyle" "scrollTo" "scroll" "scrollBy"
    "alert" "confirm" "prompt" "open" "stop" "focus" "blur" "print"
    "moveTo" "moveBy" "resizeTo" "resizeBy" "captureEvents" "releaseEvents"
    "Window" "SharedWorker")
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

(defun find-worker (id &optional (window *window*))
  (find id (wdata :workers window) :key #'worker-id))

(defun worker-call-parent (worker &rest args)
  "Queue a task in the parent of WORKER that calls its callback with ARGS
\(Lisp strings become JavaScript strings)."
  (let ((parent (worker-parent worker)))
    (unless (window-closed parent)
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
    (let ((window (worker-window worker)))
      (when window
        (setf (window-closed window) t)
        (dolist (w (wdata :workers window))
          (terminate-worker w))))))

(defun make-worker-window (worker url)
  "The window whose global is the DedicatedWorkerGlobalScope of WORKER;
URL: that of its script."
  (let* ((parent (worker-parent worker))
         (parent-host (window-host parent))
         (parsed (or (handler-case (clairn.url:parse-url url) (error () nil))
                     (clairn.url:parse-url "about:blank")))
         (document (make-document :url parsed))
         (host (make-host :fetch (host-fetch parent-host)
                          :get-cookies (host-get-cookies parent-host)
                          :user-agent (host-user-agent parent-host)
                          :device-pixel-ratio (host-device-pixel-ratio parent-host)))
         (window (make-window document :host host :loop (window-loop parent) :url parsed
                                       :worker t)))
    (setf (window-console-hook window) (window-console-hook parent)
          (window-ready-state window) "complete")
    (with-window (window)
      (setf (wdata :worker) worker
            (wdata :name) (worker-name worker)
            (module-loader (window-realm window)) #'load-module)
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
                                 :undefined))))
    window))

(defun start-worker (worker source url)
  "Run SOURCE, the script of WORKER fetched from URL, in a new worker
global; then the messages that the page posted meanwhile."
  (unless (or (worker-terminated worker) (window-closed (worker-parent worker)))
    (let ((window (make-worker-window worker url)))
      (setf (worker-window worker) window)
      (with-window (window)
        (cond ((eq (worker-type worker) :module)
               (run-module-script source url))
              ((service-worker-p worker)
               ;; a script that throws is not installed
               (let ((ok t))
                 (js-entry (catching-js-exceptions ((evaluate source :name url))
                             (lambda (e) (setf ok nil) (report-exception e) :undefined)))
                 (unless ok
                   (worker-load-failed worker "evalerror")
                   (terminate-worker worker)
                   (return-from start-worker nil))))
              (t (js-entry (evaluate source :name url)))))
      (setf (worker-started worker) t)
      (when (service-worker-p worker)
        (with-window (window)
          (js-entry (call-helper "serviceWorkerLifecycle"))))
      (dolist (message (reverse (worker-pending worker)))
        (if (eq (car message) :connect)
            (connect-to-worker worker (cdr message))
            (deliver-to-worker worker (car message) (cdr message))))
      (setf (worker-pending worker) '()))))

(defun worker-load-failed (worker &optional (kind "loaderror") status)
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

(defun set-service-worker-state (worker state)
  (setf (worker-state worker) state)
  (call-worker-clients worker "state" (worker-url worker) state))

(defun connect-to-worker (worker port)
  "A task of the shared WORKER: the connect event of its global, with PORT."
  (deliver-to-worker worker :null (list port) "connect"))

(defun deliver-to-worker (worker data ports &optional (type "message"))
  "A task of the worker: the message event (or TYPE) of its global, with a
copy of DATA (cloned in the page) made in the worker's realm."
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
                 (fire-event window type :iface "MessageEvent"
                                         :fields (list* "data" (svref received 0)
                                                        "ports" ports
                                                        (and (string= type "connect")
                                                             (list "source"
                                                                   (property ports "0"))))))))))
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
        (let ((fetch (host-fetch (window-host parent))))
          (clairn.loop:start-async
           (window-loop parent)
           (lambda () (funcall fetch url :cache t
                               :referrer (document-url (window-document parent))
                               :destination :script))
           (lambda (&optional status reason headers body final)
             (declare (ignore reason))
             (unless (or (window-closed parent) (worker-terminated worker))
               (if (and status (< status 400) body)
                   (start-worker worker (decode-script body headers nil) (or final url))
                   (worker-load-failed worker "loaderror" status))))))
        (let ((text (str source)))
          (queue-task (lambda () (start-worker worker text url)) parent)))))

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

(defnative "workerClose" ()
  ;; the tasks of the worker are dropped; what it posted is still delivered
  (let ((worker (wdata :worker)))
    (when worker
      (setf (worker-pending worker) '())
      (setf (window-closed *window*) t)))
  :undefined)

;;; ---- service workers

(defun find-service-worker (scope &optional (window *window*))
  (let ((key (list :service (window-origin window) scope)))
    (find-if (lambda (w) (and (equal (worker-shared w) key) (live-worker-p w)))
             *shared-workers*)))

(defun watch-service-worker (worker callback)
  "The window follows the state of WORKER with CALLBACK (one per window)."
  (let* ((window *window*)
         (client (assoc window (worker-clients worker))))
    (if client
        (setf (cdr client) callback)
        (push (cons window callback) (worker-clients worker)))))

(defnative "serviceWorkerRegister" ((url :str) (scope :str) (callback :fn))
  ;; register the script URL for SCOPE: CALLBACK gets ("state" url state)
  ;; as the worker goes on, or ("loaderror") / ("evalerror")
  (setf *shared-workers* (remove-if (lambda (w) (or (worker-terminated w)
                                                     (window-closed (worker-parent w))))
                                    *shared-workers*))
  (let ((window *window*)
         (worker (find-service-worker scope)))
    (cond ((and worker (string= (worker-url worker) url))
           (watch-service-worker worker callback)
           (let ((state (worker-state worker)))
             (queue-task (lambda () (call-reporting callback :undefined (js-string "state")
                                                    (js-string url) (js-string state)))
                         window)))
          (t
           (when worker
             (set-service-worker-state worker "redundant")
             (terminate-worker worker)
             (setf *shared-workers* (remove worker *shared-workers*)))
           (let ((new (make-worker :id (setf (wdata :worker-count)
                                             (1+ (or (wdata :worker-count) 0)))
                                   :parent window :callback callback :url url
                                   :shared (list :service (window-origin window) scope))))
             (push new (wdata :workers window))
             (push new *shared-workers*)
             (watch-service-worker new callback)
             (fetch-worker-script new url :undefined)))))
  :undefined)

(defnative "serviceWorkerWatch" ((scope :str) (callback :fn))
  ;; -> [url, state] of the service worker of SCOPE, which CALLBACK now
  ;; follows, or null
  (let ((worker (find-service-worker scope)))
    (cond (worker
           (watch-service-worker worker callback)
           (js-list (list (js-string (worker-url worker)) (js-string (worker-state worker)))))
          (t :null))))

(defnative "serviceWorkerScopes" ()
  ;; -> the scopes registered for the origin of this window
  (let ((origin (window-origin)))
    (js-list (loop for w in *shared-workers*
                   when (and (service-worker-p w) (live-worker-p w)
                             (equal (second (worker-shared w)) origin))
                     collect (js-string (third (worker-shared w)))))))

(defnative "serviceWorkerUnregister" ((scope :str))
  (let ((worker (find-service-worker scope)))
    (cond (worker
           (set-service-worker-state worker "redundant")
           (terminate-worker worker)
           (setf *shared-workers* (remove worker *shared-workers*))
           t)
          (t nil))))

(defnative "serviceWorkerPost" ((scope :str) data ports)
  (let ((worker (find-service-worker scope)))
    (when worker
      (let ((ports (if (js-object-p ports) (js-array-to-list ports) '())))
        (if (worker-started worker)
            (deliver-to-worker worker data ports)
            (push (cons data ports) (worker-pending worker))))))
  :undefined)

(defnative "serviceWorkerState" ((state :str))
  ;; the worker side: the service worker is in STATE
  (let ((worker (wdata :worker)))
    (when (and worker (service-worker-p worker) (not (worker-terminated worker)))
      (set-service-worker-state worker state)))
  :undefined)
