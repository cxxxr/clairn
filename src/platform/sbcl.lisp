;;;; The SBCL host: BSD sockets, OpenSSL (cl+ssl).

(in-package :clairn.platform)

(defun read-all-octets (stream)
  "Read STREAM until end of file; one octet vector."
  (let ((chunks '()) (total 0))
    (loop
      (let* ((buffer (make-octets 16384))
             (n (read-sequence buffer stream)))
        (when (plusp n)
          (push (if (= n (length buffer)) buffer (subseq buffer 0 n)) chunks)
          (incf total n))
        (when (< n (length buffer)) (return))))
    (let ((result (make-octets total)) (pos 0))
      (dolist (chunk (nreverse chunks) result)
        (replace result chunk :start1 pos)
        (incf pos (length chunk))))))

(defun exchange (host port tls request)
  "Connect to HOST:PORT (with TLS if TLS), send the octets REQUEST and
return every octet the server sends until it closes the connection."
  (handler-case
      (let* ((address (let ((entry (sb-bsd-sockets:get-host-by-name host)))
                        (sb-bsd-sockets:host-ent-address entry)))
             (socket (make-instance 'sb-bsd-sockets:inet-socket
                                    :type :stream :protocol :tcp)))
        (unwind-protect
             (progn
               (sb-bsd-sockets:socket-connect socket address port)
               (let* ((raw (sb-bsd-sockets:socket-make-stream
                            socket :input t :output t
                                   :element-type '(unsigned-byte 8)
                                   :buffering :full))
                      (stream (if tls
                                  (cl+ssl:make-ssl-client-stream
                                   raw :hostname host :verify :required
                                       :alpn-protocols '("http/1.1"))
                                  raw)))
                 (write-sequence request stream)
                 (finish-output stream)
                 (handler-case (read-all-octets stream)
                   ;; servers that drop the connection without close_notify
                   (cl+ssl::ssl-error-syscall () (make-octets 0)))))
          (ignore-errors (sb-bsd-sockets:socket-close socket))))
    (network-error (e) (error e))
    (error (e)
      (error 'network-error :message (format nil "~A:~D: ~A" host port e)))))

(defun run-main (function)
  "Call FUNCTION where waiting for the network is allowed."
  (funcall function))

(defun exit (&optional (code 0))
  (finish-output)
  (sb-ext:exit :code code :abort t))

(defun getenv (name) (sb-ext:posix-getenv name))

(defun command-line-arguments () (rest sb-ext:*posix-argv*))

(defun read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((data (make-octets (file-length in))))
      (read-sequence data in)
      data)))

(defun write-file-octets (path octets)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out))
  path)

(defun current-time-ms ()
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))
