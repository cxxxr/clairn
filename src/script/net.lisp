;;;; The network for scripts: the native under XMLHttpRequest and fetch
;;;; (which the prelude writes in JavaScript), and text decoding.

(in-package :clairn.script)

(defun default-fetch (url &key (method "GET") headers body cache referrer (destination :empty))
  "Fetch with clairn.net.  Five values: status, reason, headers (alist),
body (octets), final URL string; NIL when the request fails.  REFERRER and
DESTINATION are as for clairn.net:fetch."
  (declare (ignore cache))
  (let ((response (handler-case
                      (clairn.net:fetch url :method method :headers headers :body body
                                            :referrer referrer :destination destination)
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

(defun fetch-result (status reason headers body final &optional type)
  (js-list (list (js-number status) (js-string (or reason ""))
                 (js-list (mapcar (lambda (h)
                                    (js-list (list (js-string (car h)) (js-string (cdr h)))))
                                  headers))
                 (octets-object (or body (make-octets 0)))
                 (js-string final)
                 (js-string (or type "")))))

(defun string-pairs (value)
  "The JavaScript array of [name, value] pairs VALUE as an alist of strings."
  (mapcar (lambda (pair)
            (let ((v (js-array-to-vector pair)))
              (cons (str (svref v 0)) (str (svref v 1)))))
          (if (js-object-p value) (js-array-to-list value) '())))

(defnative "fetch" ((url :str) (method :str) headers body (sync :bool) &optional callback init)
  ;; -> for a synchronous request: [status, reason, [[name, value]...], bytes, url, type]
  ;; or null; else the callback gets that later.  INIT: [[name, value]...],
  ;; the other members of the Request (mode, destination, cache, credentials,
  ;; ...) that its fetch event sees; TYPE: "opaque" when the service worker
  ;; gave an opaque response, "" from the network.
  (let* ((window *window*)
         (resolved (or (resolve-url url) url))
         (headers (string-pairs headers))
         (init (string-pairs init))
         (mode (or (cdr (assoc "mode" init :test #'string=)) "cors"))
         (destination (or (cdr (assoc "destination" init :test #'string=)) ""))
         (init (remove-if (lambda (pair) (member (car pair) '("mode" "destination")
                                                 :test #'string=))
                          init))
         (body (value-octets body))
         (fetch (host-fetch (window-host window))))
    (flet ((request ()
             (funcall fetch resolved :method method :headers headers :body body
                                     :referrer (document-url (window-document window))
                                     :destination :empty)))
      (cond
        (sync
         (multiple-value-bind (status reason response-headers response-body final) (request)
           (if status
               (fetch-result status reason response-headers response-body final)
               :null)))
        (t
         ;; (through the service worker that controls the window)
         (fetch-through-service-worker
          window resolved #'request
          (lambda (&optional status reason response-headers response-body final type)
            (unless (window-closed window)
              (with-window (window)
                (when (callable-p callback)
                  (call-reporting callback :undefined
                                  (if status
                                      (fetch-result status reason response-headers
                                                    response-body final type)
                                      :null))))))
          :method method :headers headers :body body :mode mode :destination destination
          :init init)
         :undefined)))))

(defnative "decodeText" (bytes (label :str))
  (let* ((octets (or (clairn.js:buffer-source-bytes bytes) (make-octets 0)))
         (encoding (or (clairn.encoding:get-encoding label) "UTF-8"))
         (start (if (and (string= encoding "UTF-8") (>= (length octets) 3)
                         (= (aref octets 0) #xEF) (= (aref octets 1) #xBB)
                         (= (aref octets 2) #xBF))
                    3 0)))
    (js-string (clairn.encoding:decode octets encoding :start start))))

;;; blob: URLs: URL.createObjectURL puts the Blob in the store of the browser
;;; (clairn.net), where a navigation and the other windows find it

(defnative "registerBlobURL" ((url :str) (type :str) bytes)
  (clairn.net:register-blob-url
   url type (or (clairn.js:buffer-source-bytes bytes) (make-octets 0)))
  :undefined)

(defnative "revokeBlobURL" ((url :str))
  (clairn.net:revoke-blob-url url)
  :undefined)

(defnative "blobURLEntry" ((url :str))
  ;; -> [type, bytes] or null
  (multiple-value-bind (type bytes) (clairn.net:blob-url-entry url)
    (if bytes
        (js-list (list (js-string type) (octets-object (copy-seq bytes))))
        :null)))

;;; CompressionStream and DecompressionStream: the chunks go one by one

(defun compression-format (format)
  (cond ((string= format "gzip") :gzip)
        ((string= format "deflate") :zlib)
        ((string= format "brotli") :brotli)
        (t :deflate)))

(defun chunk-argument (args)
  (or (and (> (length args) 0) (clairn.js:buffer-source-bytes (svref args 0)))
      (make-octets 0)))

(defnative "inflater" ((format :str))
  ;; -> a function (bytes, end) that gives [the bytes that the next chunk of
  ;; data, compressed in FORMAT ("gzip", "deflate", "deflate-raw" or
  ;; "brotli"), stands for, true when the data are not valid].  END: the data
  ;; end with BYTES.
  (let ((d (clairn.compress:make-decompressor (compression-format format))))
    (make-function "inflate" 2
                   (lambda (this args)
                     (declare (ignore this))
                     (multiple-value-bind (out failed)
                         (clairn.compress:decompressor-feed
                          d (chunk-argument args)
                          :last (and (> (length args) 1) (value-to-boolean (svref args 1))))
                       (js-list (list (octets-object out) (and failed t))))))))

(defnative "deflater" ((format :str))
  ;; -> a function (bytes, end) that gives the bytes that the next chunk of
  ;; data compresses to in FORMAT.  END: the data end with BYTES.
  (let ((c (clairn.compress:make-compressor (compression-format format))))
    (make-function "deflate" 2
                   (lambda (this args)
                     (declare (ignore this))
                     (octets-object
                      (clairn.compress:compressor-feed
                       c (chunk-argument args)
                       :last (and (> (length args) 1) (value-to-boolean (svref args 1)))))))))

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
