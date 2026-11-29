;;;; The network for scripts: the native under XMLHttpRequest and fetch
;;;; (which the prelude writes in JavaScript), and text decoding.

(in-package :clairn.script)

(defun default-fetch (url &key (method "GET") headers body cache)
  "Fetch with clairn.net.  Five values: status, reason, headers (alist),
body (octets), final URL string; NIL when the request fails."
  (declare (ignore cache))
  (let ((response (handler-case
                      (clairn.net:fetch url :method method :headers headers :body body)
                    (error () nil))))
    (and response
         (values (clairn.net:response-status response)
                 (clairn.net:response-reason response)
                 (clairn.net:response-headers response)
                 (clairn.net:response-body response)
                 (let ((final (clairn.net:response-url response)))
                   (cond ((null final) url)
                         ((stringp final) final)
                         (t (clairn.url:url-string final))))))))

(defun value-octets (value)
  "The octets of a request body: a string (as UTF-8), a BufferSource, or NIL."
  (cond ((nullish value) nil)
        ((stringp value) (string-to-utf8 (lisp-string value)))
        ((clairn.js:buffer-source-bytes value))
        (t (string-to-utf8 (str value)))))

(defun octets-object (octets)
  (clairn.js:make-uint8-array
   (if (typep octets '(simple-array (unsigned-byte 8) (*)))
       octets
       (coerce octets '(simple-array (unsigned-byte 8) (*))))))

(defun fetch-result (status reason headers body final)
  (js-list (list (js-number status) (js-string (or reason ""))
                 (js-list (mapcar (lambda (h)
                                    (js-list (list (js-string (car h)) (js-string (cdr h)))))
                                  headers))
                 (octets-object (or body (make-octets 0)))
                 (js-string final))))

(defnative "fetch" ((url :str) (method :str) headers body (sync :bool) &optional callback)
  ;; -> for a synchronous request: [status, reason, [[name, value]...], bytes, url] or null;
  ;; else the callback gets that later.
  (let* ((window *window*)
         (resolved (or (resolve-url url) url))
         (headers (mapcar (lambda (pair)
                            (let ((v (js-array-to-vector pair)))
                              (cons (str (svref v 0)) (str (svref v 1)))))
                          (if (js-object-p headers) (js-array-to-list headers) '())))
         (body (value-octets body))
         (fetch (host-fetch (window-host window))))
    (flet ((request ()
             (funcall fetch resolved :method method :headers headers :body body)))
      (cond
        (sync
         (multiple-value-bind (status reason response-headers response-body final) (request)
           (if status
               (fetch-result status reason response-headers response-body final)
               :null)))
        (t
         (clairn.loop:start-async
          (window-loop window)
          #'request
          (lambda (&optional status reason response-headers response-body final)
            (unless (window-closed window)
              (with-window (window)
                (when (callable-p callback)
                  (call-reporting callback :undefined
                                  (if status
                                      (fetch-result status reason response-headers
                                                    response-body final)
                                      :null)))))))
         :undefined)))))

(defnative "decodeText" (bytes (label :str))
  (let* ((octets (or (clairn.js:buffer-source-bytes bytes) (make-octets 0)))
         (encoding (or (clairn.encoding:get-encoding label) "UTF-8"))
         (start (if (and (string= encoding "UTF-8") (>= (length octets) 3)
                         (= (aref octets 0) #xEF) (= (aref octets 1) #xBB)
                         (= (aref octets 2) #xBF))
                    3 0)))
    (js-string (clairn.encoding:decode octets encoding :start start))))

;;; DecompressionStream: chipz's decompression state takes the chunks one by one

(defun inflate-chunk (state input)
  "The octets that INPUT, the next chunk of compressed data, gives with STATE,
and true as the second value when the data are not valid (the octets are
those before the fault).  Bytes after the end of the data are a fault."
  (let ((buffer (make-octets 16384)) (chunks '()) (total 0) (start 0) (n (length input))
        (failed nil))
    (handler-case
        (loop
          (when (and (chipz::dstate-done state) (< start n))
            (setf failed t)
            (return))
          (multiple-value-bind (consumed produced)
              (chipz:decompress buffer state input :input-start start :input-end n)
            (incf start consumed)
            (when (plusp produced)
              (push (subseq buffer 0 produced) chunks)
              (incf total produced))
            (when (and (zerop consumed) (< produced (length buffer)))
              (when (< start n) (setf failed t))
              (return))))
      (error () (setf failed t)))
    (let ((out (make-octets total)) (i total))
      (dolist (chunk chunks)
        (decf i (length chunk))
        (replace out chunk :start1 i))
      (values out failed))))

(defnative "inflater" ((format :str))
  ;; -> a function (bytes, end) that gives [the bytes that the next chunk of
  ;; data, compressed in FORMAT ("gzip", "deflate" or "deflate-raw"), stands
  ;; for, true when the data are not valid].  END: the data end with BYTES.
  (let ((state (chipz:make-dstate (cond ((string= format "gzip") 'chipz:gzip)
                                        ((string= format "deflate") 'chipz:zlib)
                                        (t 'chipz:deflate))))
        (failed nil))
    (make-function "inflate" 2
                   (lambda (this args)
                     (declare (ignore this))
                     (let ((input (or (and (> (length args) 0)
                                           (clairn.js:buffer-source-bytes (svref args 0)))
                                      (make-octets 0)))
                           (end (and (> (length args) 1) (value-to-boolean (svref args 1))))
                           (out (make-octets 0)))
                       (unless failed
                         (multiple-value-setq (out failed) (inflate-chunk state input))
                         (when (and end (not failed))
                           ;; chipz reads a byte ahead of the end of raw deflate data
                           (unless (chipz::dstate-done state)
                             (setf failed (nth-value 1 (inflate-chunk state (make-octets 1)))))
                           (unless (chipz::dstate-done state)
                             (setf failed t))))
                       (js-list (list (octets-object out) failed)))))))

(defnative "encodeText" ((string :str))
  (octets-object (string-to-utf8 string)))

(defnative "cookieGet" ()
  (js-string (funcall (host-get-cookies (window-host *window*)))))

(defun default-load-image (element callback)
  "The load-image of a window without a browser: the image is fetched, not
decoded (its natural size is 0 x 0)."
  (let* ((window *window*)
         (src (or (get-attribute element "src") ""))
         (url (resolve-url src (node-owner element))))
    (if (null url)
        (funcall callback src nil nil)
        (clairn.loop:start-async
         (window-loop window)
         (lambda () (default-fetch url))
         (lambda (&optional status &rest rest)
           (declare (ignore rest))
           (if (and status (< status 400))
               (funcall callback url 0 0)
               (funcall callback url nil nil)))))))
