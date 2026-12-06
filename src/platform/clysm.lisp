;;;; The clysm host: Node.js (or Electron) through the JS package.

(defpackage :clairn/platform/clysm
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:*posted* #:*wake-window* #:background-result
                                        #:collect-garbage-when-idle #:command-line-arguments
                                        #:compile-native #:compile-native-later #:current-time-ms #:ensure-directory #:exchange #:exit
                                        #:file-exists-p #:getenv #:move-file #:network-error #:pmap
                                        #:post #:program-file #:random-octets #:read-file-octets
                                        #:remove-file #:run-async #:run-in-background #:run-main
                                        #:take-posted #:wait-for-posted #:with-global-lock
                                        #:write-file-octets)
  (:import-from :clairn/stages)
  (:export #:host #:node-module))

(in-package :clairn/platform/clysm)

(defun host ()
  "The object of electron/index.html when Clairn runs in the Electron
shell; NIL on plain Node.js."
  (let ((host (js:get (js:global) "clairnHost")))
    (and host (js:js-value-p host) host)))

(defun node-module (name)
  "The Node.js module NAME (js:require on Node.js; the page's require in
the Electron shell)."
  (let ((require (js:get (js:global) "require")))
    (if (and require (js:js-value-p require))
        (js:funcall require name)
        (js:require name))))

(defvar *exchange-function* nil)

(defun exchange-function ()
  (or *exchange-function*
      (setf *exchange-function*
            (js:eval "(mod, host, port, tls, bytes) => new Promise((resolve, reject) => {
  const chunks = [];
  const s = tls
    ? mod.connect({host, port, servername: host, ALPNProtocols: ['http/1.1']})
    : mod.connect({host, port});
  s.setTimeout(12000, () => s.destroy(new Error('timeout')));
  s.on(tls ? 'secureConnect' : 'connect', () => s.write(bytes));
  s.on('data', (c) => chunks.push(c));
  s.on('end', () => resolve(new Uint8Array(Buffer.concat(chunks))));
  s.on('error', (e) => chunks.length ? resolve(new Uint8Array(Buffer.concat(chunks))) : reject(e));
})"))))

(defvar *connect-function* nil)

(defun connect-function ()
  "A function (module host port tls bytes) that connects and sends BYTES:
an object whose next() is a promise of the next part that the server
sends (null at the end), and whose close() closes the connection."
  (or *connect-function*
      (setf *connect-function*
            (js:eval "(mod, host, port, tls, bytes) => {
  const parts = []; let wake = null; let done = false; let failure = null; let got = false;
  const s = tls
    ? mod.connect({host, port, servername: host, ALPNProtocols: ['http/1.1']})
    : mod.connect({host, port});
  const poke = () => { if (wake) { const w = wake; wake = null; w(); } };
  s.setTimeout(12000, () => s.destroy(new Error('timeout')));
  s.on(tls ? 'secureConnect' : 'connect', () => s.write(bytes));
  s.on('data', (c) => { got = true; parts.push(c); poke(); });
  s.on('end', () => { done = true; poke(); });
  s.on('close', () => { done = true; poke(); });
  s.on('error', (e) => { if (!got) failure = e; done = true; poke(); });
  return {
    next: () => new Promise((resolve, reject) => {
      const take = () => {
        if (parts.length) resolve(new Uint8Array(Buffer.concat(parts.splice(0))));
        else if (failure) reject(failure);
        else if (done) resolve(null);
        else wake = take;
      };
      take();
    }),
    close: () => s.destroy(),
  };
}"))))

(defun exchange (host port tls request &optional receive)
  "Connect to HOST:PORT (with TLS if TLS), send the octets REQUEST and
return every octet the server sends until it closes the connection.
RECEIVE: a function that gets instead each part as it arrives (octets),
and returns NIL to close the connection; EXCHANGE then returns NIL."
  (handler-case
      (if receive
          (let ((connection (js:funcall (connect-function)
                                        (node-module (if tls "node:tls" "node:net"))
                                        host port (if tls t nil)
                                        (js:from-octets request))))
            (loop
              (let ((part (js:await (js:call connection "next"))))
                (unless (and part (js:js-value-p part)
                             (funcall receive (js:to-octets part)))
                  (js:call connection "close")
                  (return nil)))))
          (js:to-octets
           (js:await (js:funcall (exchange-function)
                                 (node-module (if tls "node:tls" "node:net"))
                                 host port (if tls t nil)
                                 (js:from-octets request)))))
    (js:js-error (e)
      (error 'network-error
             :message (format nil "~A:~D: ~A" host port (js:js-error-message e))))))

(defun run-main (function)
  "Call FUNCTION where waiting for the network is allowed."
  (if (js:can-await-p)
      (funcall function)
      (js:async function)))

(defun exit (&optional (code 0))
  (finish-output)
  (finish-output *error-output*)
  (let ((host (host)))
    (if host
        (js:call host "exit" code)
        (js:call (js:global "process") "exit" code))))

(defun getenv (name)
  (let ((value (js:get (js:get (js:global "process") "env") name)))
    (and (stringp value) value)))

(defun command-line-arguments ()
  (sys::%command-line-arguments))

(defun program-file ()
  "NIL: the program is a module that Node.js runs, not a file of its own."
  nil)

(defun native-path (path)
  "The name of the file PATH for the system: a string as it is (* ? [ are
characters of the name, not wildcards)."
  (if (stringp path) path (namestring path)))

(defun read-file-octets (path)
  (js:to-octets (js:call (node-module "node:fs") "readFileSync" (native-path path))))

(defun write-file-octets (path octets)
  (js:call (node-module "node:fs") "writeFileSync" (native-path path) (js:from-octets octets))
  path)

(defun file-exists-p (path)
  (and (js:call (node-module "node:fs") "existsSync" (native-path path)) t))

(defun ensure-directory (path)
  "Make the directory PATH (a string ending in /) and those above it."
  (js:call (node-module "node:fs") "mkdirSync" (native-path path) (js:object "recursive" t))
  path)

(defun move-file (from to)
  "Rename the file FROM to TO (paths), replacing TO."
  (js:call (node-module "node:fs") "renameSync" (native-path from) (native-path to))
  to)

(defun remove-file (path)
  "Delete the file PATH."
  (js:call (node-module "node:fs") "unlinkSync" (native-path path))
  t)

(defun collect-garbage-when-idle ()
  "Collect garbage now when enough was allocated since the last
collection: called while the program waits (a window between its
frames), so that the collections come there and not in a frame.  True
when it collected."
  ;; (the JavaScript host collects by itself)
  nil)

(defun compile-native (form)
  "No compiler at run time here: NIL (the callers keep what they have)."
  (declare (ignore form))
  nil)

(defun compile-native-later (form done)
  "As on SBCL: here at once (COMPILE-NATIVE gives NIL)."
  (funcall done (let ((maker (compile-native form)))
                  (and maker (multiple-value-list (funcall maker))))))

(defun current-time-ms ()
  (values (floor (js:call (js:global "Date") "now"))))

;;; (the clock of the stages: performance.now(), finer than ms)
(setf clairn/stages:*clock*
      (lambda () (float (js:call (js:global "performance") "now") 1d0)))

(defvar *random-state-fallback* nil)

(defun random-octets (n)
  "N octets from the host's source of randomness (crypto.randomBytes of Node.js)."
  (or (and (plusp n)
           (handler-case
               (let ((octets (js:to-octets (js:call (node-module "node:crypto") "randomBytes" n))))
                 (and (= (length octets) n) (coerce octets 'octets)))
             (error () nil)))
      (let ((out (make-octets n))
            (state (or *random-state-fallback*
                       (setf *random-state-fallback* (make-random-state t)))))
        (dotimes (i n out) (setf (aref out i) (random 256 state))))))


;;; Work in the background: FUNCTION runs on
;;; another thread of the OS while the window goes on drawing frames.
;;; BACKGROUND-RESULT does not wait: (values done-p result error).  An error
;;; in FUNCTION gives the result NIL and the error (a condition) as the
;;; third value, which is NIL otherwise.
;;; (In a page there is no other thread: FUNCTION runs now.)

(defun run-in-background (function)
  (handler-case (list (funcall function) nil)
    (error (e) (list nil e))))

(defun background-result (handle)
  (values t (first handle) (second handle)))

(defun pmap (function list &key (limit 8))
  "Call FUNCTION on each element of LIST, several at a time (they wait for
the network); the results in order.  An error in a call gives NIL."
  ;; (the time goes to fetching: see WITH-STAGE)
  (clairn/stages:with-stage (:fetch)
    (pmap-1 function list limit)))

(defun pmap-1 (function list limit)
  (declare (ignore limit))
  (if (or (null list) (null (cdr list)) (not (js:can-await-p)))
      (mapcar (lambda (x) (handler-case (funcall function x) (error () nil))) list)
      (let ((results (make-array (length list) :initial-element nil)))
        (js:await-all
         (loop for x in list
               for i from 0
               collect (let ((x x) (i i))
                         (js:async (lambda ()
                                     (setf (aref results i)
                                           (handler-case (funcall function x) (error () nil)))
                                     nil)))))
        (coerce results 'list))))

(defmacro with-global-lock (&body body)
  "Run BODY while no other thread of PMAP runs a WITH-GLOBAL-LOCK body
(computations on clysm take turns: nothing to do)."
  `(progn ,@body))

;;; ---- things that happen later
;;;
;;; RUN-ASYNC runs a function as another computation (it may wait for the
;;; network); its callback is POSTed and runs in the main flow, which
;;; collects what was posted with TAKE-POSTED.

(defvar *posted* '())
(defvar *waiting* nil "The function that ends a WAIT-FOR-POSTED, while one waits.")
(defvar *wake-window* nil "A function that wakes the window's handler, if a window runs.")

(defun post (function)
  "Have FUNCTION called by the main flow (see TAKE-POSTED)."
  (push function *posted*)
  (when *waiting* (js:funcall *waiting* nil))
  (when *wake-window* (funcall *wake-window*))
  nil)

(defun take-posted ()
  "The functions posted since the last call, oldest first."
  (prog1 (reverse *posted*) (setf *posted* '())))

(defvar *make-wait* nil)

(defun wait-for-posted (timeout-ms)
  "Wait until something is posted, at most TIMEOUT-MS."
  (clairn/stages:with-stage (:idle)
    (wait-for-posted-1 timeout-ms)))

(defun wait-for-posted-1 (timeout-ms)
  (unless *posted*
    (let* ((maker (or *make-wait*
                      (setf *make-wait*
                            (js:eval "(ms) => { let wake; const p = new Promise((r) => { wake = r; setTimeout(r, ms); }); p.wake = wake; return p; }"))))
           (promise (js:funcall maker (max 0 timeout-ms))))
      (setf *waiting* (js:get promise "wake"))
      (unwind-protect (js:await promise)
        (setf *waiting* nil))))
  nil)

(defun run-async (function callback)
  "Call FUNCTION as another computation; then have CALLBACK called in the
main flow with its values (with NIL when it signalled an error)."
  (js:async (lambda ()
              (let ((values (multiple-value-list (handler-case (funcall function)
                                                                (error (c) (values nil c))))))
                (post (lambda () (apply callback values))))
              nil))
  nil)
