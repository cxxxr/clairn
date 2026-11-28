;;;; The clysm host: Node.js (or Electron) through the JS package.

(in-package :clairn.platform)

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
  s.setTimeout(30000, () => s.destroy(new Error('timeout')));
  s.on(tls ? 'secureConnect' : 'connect', () => s.write(bytes));
  s.on('data', (c) => chunks.push(c));
  s.on('end', () => resolve(new Uint8Array(Buffer.concat(chunks))));
  s.on('error', (e) => chunks.length ? resolve(new Uint8Array(Buffer.concat(chunks))) : reject(e));
})"))))

(defun exchange (host port tls request)
  "Connect to HOST:PORT (with TLS if TLS), send the octets REQUEST and
return every octet the server sends until it closes the connection."
  (handler-case
      (js:to-octets
       (js:await (js:funcall (exchange-function)
                             (node-module (if tls "node:tls" "node:net"))
                             host port (if tls t nil)
                             (js:from-octets request))))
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

(defun read-file-octets (path)
  (js:to-octets (js:call (node-module "node:fs") "readFileSync" (namestring path))))

(defun write-file-octets (path octets)
  (js:call (node-module "node:fs") "writeFileSync" (namestring path) (js:from-octets octets))
  path)

(defun current-time-ms ()
  (values (floor (js:call (js:global "Date") "now"))))

(defun pmap (function list &key (limit 8))
  "Call FUNCTION on each element of LIST, several at a time (they wait for
the network); the results in order.  An error in a call gives NIL."
  (declare (ignore limit))
  (if (or (null list) (null (cdr list)) (not (js:can-await-p)))
      (mapcar (lambda (x) (ignore-errors (funcall function x))) list)
      (let ((results (make-array (length list) :initial-element nil)))
        (js:await-all
         (loop for x in list
               for i from 0
               collect (let ((x x) (i i))
                         (js:async (lambda ()
                                     (setf (aref results i)
                                           (ignore-errors (funcall function x)))
                                     nil)))))
        (coerce results 'list))))

(defmacro with-global-lock (&body body)
  "Run BODY while no other thread of PMAP runs a WITH-GLOBAL-LOCK body
(computations on clysm take turns: nothing to do)."
  `(progn ,@body))
