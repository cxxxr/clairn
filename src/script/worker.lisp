;;;; Dedicated workers.  A worker runs its script in a realm of its own,
;;;; whose global object is a DedicatedWorkerGlobalScope, and talks with
;;;; the page that made it by messages.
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
  (pending '())              ; (data . ports) posted before the script ran, newest first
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
    "Window")
  "The members of the global of a window that the global of a worker does not have.")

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
          (delete-property global name)))
      (js-entry (call-helper "workerScope" (js-string url))))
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
        (deliver-to-worker worker (car message) (cdr message)))
      (setf (worker-pending worker) '()))))

(defun worker-load-failed (worker)
  (with-window ((worker-parent worker))
    (console-output :error (format nil "Failed to load the worker script ~A" (worker-url worker))))
  (worker-call-parent worker "loaderror"))

(defun deliver-to-worker (worker data ports)
  "A task of the worker: the message event of its global, with a copy of
DATA (cloned in the page) made in the worker's realm."
  (let ((window (worker-window worker)))
    (queue-task
     (lambda ()
       (unless (worker-terminated worker)
         (let* ((failed nil)
                (copy (js-entry
                        (catching-js-exceptions
                            ((call-helper "receiveMessage" data (js-list ports)))
                          (lambda (e) (declare (ignore e)) (setf failed t) :undefined)))))
           (if failed
               (fire-event window "messageerror" :iface "MessageEvent")
               (fire-event window "message" :iface "MessageEvent"
                                            :fields (list "data" copy
                                                          "ports" (js-list ports)))))))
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
                   (worker-load-failed worker))))))
        (let ((text (str source)))
          (queue-task (lambda () (start-worker worker text url)) parent)))
    (js-number (worker-id worker))))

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
