;;;; Dedicated and shared workers.  A worker runs its script in a realm of
;;;; its own, whose global object is a DedicatedWorkerGlobalScope, and talks
;;;; with the page that made it by messages.  A shared worker (global
;;;; SharedWorkerGlobalScope) is one per origin, URL and name: each
;;;; SharedWorker of a page connects to it with a MessagePort (the connect
;;;; event of its global).  A service worker (global ServiceWorkerGlobalScope)
;;;; belongs to a registration (one per origin and scope), not to a page:
;;;; its window has an event loop of its own, a background loop of
;;;; clairn.loop, which runs whenever the loop of any page runs.  A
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
  (terminated nil)
  ;; of a service worker
  host                       ; the host its window is made with
  loop                       ; its event loop (a background loop)
  source                     ; the text of its script (it runs again when needed)
  registration               ; its SW-REGISTRATION
  (skip-waiting nil)         ; skipWaiting() was called
  (controlled '()))          ; the windows it controls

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
      (clairn.loop:remove-background-loop (worker-loop worker)))
    (let ((window (worker-window worker)))
      (when window
        (setf (window-closed window) t)
        (dolist (w (wdata :workers window))
          (terminate-worker w))))))

(defun make-worker-window (worker url)
  "The window whose global is the DedicatedWorkerGlobalScope of WORKER;
URL: that of its script."
  (let* ((parent (worker-parent worker))
         (service (service-worker-p worker))
         (parent-host (if service (worker-host worker) (window-host parent)))
         (parsed (or (handler-case (clairn.url:parse-url url) (error () nil))
                     (clairn.url:parse-url "about:blank")))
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
        (if (eq (worker-type worker) :module)
            (run-module-script source url)
            (js-entry (evaluate source :name url))))
      (setf (worker-started worker) t)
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
  (removed nil))             ; unregistered

(defvar *service-worker-registrations* '())

(defvar *service-worker-count* 0 "The ids of service workers (all windows share them).")

(defvar *service-workers-loaded-from* nil
  "The profile directory whose registrations are in *SERVICE-WORKER-REGISTRATIONS*.")

(defparameter *service-workers-header* "clairn-service-workers 1")

(defun ensure-service-workers-loaded ()
  "Add the registrations kept in the profile (their active versions, not
running) the first time they are looked at."
  (let ((dir (clairn.net:profile-directory)))
    (when (and dir (not (equal dir *service-workers-loaded-from*)))
      (setf *service-workers-loaded-from* dir)
      (dolist (record (handler-case
                          (clairn.net:read-records (concat dir "service-workers")
                                                   *service-workers-header*)
                        (error () nil)))
        (when (>= (length record) 4)
          (destructuring-bind (origin scope url source &rest more) record
            (declare (ignore more))
            (unless (find-registration origin scope)
              (let* ((reg (make-sw-registration :origin origin :scope scope))
                     (worker (make-service-worker reg url source)))
                (setf (worker-state worker) "activated"
                      (registration-active reg) worker)
                (setf *service-worker-registrations*
                      (append *service-worker-registrations* (list reg)))))))))))

(defun save-service-workers (dir)
  (clairn.net:write-records
   (concat dir "service-workers") *service-workers-header*
   (loop for reg in *service-worker-registrations*
         for active = (registration-active reg)
         when (and active (not (registration-removed reg)) (worker-source active))
           collect (list (registration-origin reg) (registration-scope reg)
                         (worker-url active) (worker-source active)))))

(clairn.net:register-profile-part "service-workers" 'save-service-workers)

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

(defun make-service-worker (reg url source &optional host)
  (make-worker :id (incf *service-worker-count*) :url url :source source :host host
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

(defun notify-registration (reg)
  "The windows that follow REG are told its versions and their states."
  (apply #'call-watchers reg "update" (registration-snapshot reg)))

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
  (let ((loop (clairn.loop:make-event-loop)))
    (setf (worker-loop worker) loop)
    (clairn.loop:add-background-loop loop)
    (let ((window (make-worker-window worker (worker-url worker)))
          (ok t))
      (setf (worker-window worker) window
            (clairn.loop::event-loop-after-task loop)
            (lambda ()
              (unless (window-closed window)
                (with-window (window) (microtask-checkpoint window)))))
      (with-window (window)
        (js-entry (catching-js-exceptions ((evaluate (worker-source worker)
                                                     :name (worker-url worker)))
                    (lambda (e) (setf ok nil) (report-exception e) :undefined))))
      (setf (worker-started worker) t)
      (dolist (message (reverse (worker-pending worker)))
        (deliver-to-worker worker (car message) (cdr message)))
      (setf (worker-pending worker) '())
      ok)))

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

(defun fetch-service-worker-script (reg url host loop &optional done)
  "The update job of REG: fetch its script URL; when it differs from that
of the newest version, a new version installs.  DONE (when given) is
called with NIL, or with the kind and the status of the failure."
  (let ((fetch (host-fetch host)))
    (clairn.loop:start-async
     loop
     (lambda () (funcall fetch url :destination :script))
     (lambda (&optional status reason headers body final)
       (declare (ignore reason final))
       (cond
         ((registration-removed reg))
         ((not (and status (< status 400) body))
          (call-watchers reg "loaderror" url (or status :null))
          (forget-empty-registration reg)
          (when done (funcall done "loaderror" status)))
         (t
          (let ((source (decode-script body headers nil))
                (newest (newest-version reg)))
            (cond ((and newest (string= (worker-url newest) url)
                        (equal (worker-source newest) source))
                   (notify-registration reg)
                   (when done (funcall done nil nil)))
                  (t (install-service-worker reg url source host done))))))))))

(defun install-service-worker (reg url source host &optional done)
  "A new version of REG with the script SOURCE: it runs, then its install
event.  DONE: as for FETCH-SERVICE-WORKER-SCRIPT, called once it installs."
  (let ((worker (make-service-worker reg url source host)))
    (cond ((start-service-worker worker)
           (make-redundant (registration-installing reg))
           (setf (registration-installing reg) worker
                 (worker-state worker) "installing")
           (notify-registration reg)
           (when done (funcall done nil nil))
           (with-window ((worker-window worker))
             (js-entry (call-helper "serviceWorkerInstall"))))
          (t
           ;; a script that throws is not installed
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
when it called skipWaiting(), or when the active one controls no window."
  (let ((waiting (registration-waiting reg))
        (active (registration-active reg)))
    (when (and waiting (not (registration-removed reg))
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
          (js-entry (call-helper "serviceWorkerActivate")))))))

(defun set-window-controller (window worker)
  "WORKER now controls WINDOW (its controllerchange event)."
  (let ((old (wdata :controller window)))
    (unless (eq old worker)
      (when old
        (setf (worker-controlled old) (remove window (worker-controlled old))))
      (setf (wdata :controller window) worker)
      (when worker (pushnew window (worker-controlled worker)))
      (when old
        (queue-task (lambda () (js-entry (call-helper "controllerChanged"))) window)))))

(defun service-worker-activated (worker)
  (when (and (string= (worker-state worker) "activating")
             (eq (registration-active (worker-registration worker)) worker))
    (setf (worker-state worker) "activated")
    (notify-registration (worker-registration worker))
    (clairn.net:profile-changed "service-workers")))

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
  (clairn.net:profile-changed "service-workers"))

(defun service-worker-client-gone (window)
  "WINDOW, which a service worker may control, went: a waiting version may
now activate; the version of a registration that went becomes redundant."
  (let ((worker (wdata :controller window)))
    (when worker
      (setf (worker-controlled worker) (remove window (worker-controlled worker)))
      (let ((reg (worker-registration worker)))
        (cond ((and (registration-removed reg) (null (live-controlled worker)))
               (make-redundant worker))
              ((registration-waiting reg) (try-activate reg)))))))

;;; natives: the page side

(defnative "serviceWorkerRegister" ((url :str) (scope :str) (callback :fn))
  ;; register the script URL for SCOPE; CALLBACK follows the registration
  (let* ((window *window*)
         (reg (or (window-registration scope)
                  (let ((new (make-sw-registration :origin (window-origin window) :scope scope)))
                    (setf *service-worker-registrations*
                          (append *service-worker-registrations* (list new)))
                    new)))
         (newest (newest-version reg)))
    (watch-registration reg callback)
    (if (and newest (string= (worker-url newest) url))
        (let ((snapshot (mapcar #'info-js (registration-snapshot reg))))
          (queue-task (lambda () (apply #'call-reporting callback :undefined (js-string "update")
                                        snapshot))))
        (fetch-service-worker-script reg url (window-host window) (window-loop window))))
  :undefined)

(defnative "serviceWorkerWatch" ((scope :str) (callback :fn))
  ;; -> [installing, waiting, active] of the registration of SCOPE, which
  ;; CALLBACK now follows, or null
  (let ((reg (window-registration scope)))
    (cond (reg (watch-registration reg callback)
               (js-list (mapcar #'info-js (registration-snapshot reg))))
          (t :null))))

(defnative "serviceWorkerScopes" ()
  ;; -> the scopes registered for the origin of this window
  (ensure-service-workers-loaded)
  (let ((origin (window-origin)))
    (js-list (loop for reg in *service-worker-registrations*
                   when (and (equal (registration-origin reg) origin)
                             (not (registration-removed reg)))
                     collect (js-string (registration-scope reg))))))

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
         (lambda (kind status)
           (queue-task (lambda ()
                         (call-reporting callback :undefined (if kind (js-string kind) :null)
                                         (if status (js-number status) :null)))
                       window)))))
  :undefined)

(defnative "serviceWorkerPost" ((id :int) data ports)
  (let ((worker (find-service-worker-by-id id)))
    (when (and worker (not (worker-terminated worker)))
      (let ((ports (if (js-object-p ports) (js-array-to-list ports) '())))
        (ensure-service-worker-running worker (window-host *window*))
        (if (worker-started worker)
            (deliver-to-worker worker data ports)
            (push (cons data ports) (worker-pending worker))))))
  :undefined)

(defnative "serviceWorkerController" ()
  ;; -> [id, url, state] of the service worker that controls this window, or null
  (let ((worker (wdata :controller)))
    (if (and worker (not (string= (worker-state worker) "redundant")))
        (info-js (worker-info worker))
        :null)))

;;; natives: the worker side

(defun this-service-worker ()
  (let ((worker (wdata :worker)))
    (and worker (service-worker-p worker) (not (worker-terminated worker)) worker)))

(defnative "serviceWorkerInstalled" (ok)
  (let ((worker (this-service-worker)))
    (when worker (service-worker-installed worker (value-to-boolean ok))))
  :undefined)

(defnative "serviceWorkerActivated" ()
  (let ((worker (this-service-worker)))
    (when worker (service-worker-activated worker)))
  :undefined)

(defnative "serviceWorkerSkipWaiting" ()
  (let ((worker (this-service-worker)))
    (when worker
      (setf (worker-skip-waiting worker) t)
      (when (eq (registration-waiting (worker-registration worker)) worker)
        (try-activate (worker-registration worker)))))
  :undefined)
