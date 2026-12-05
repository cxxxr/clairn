;;;; The network for scripts: the native under XMLHttpRequest and fetch
;;;; (which the prelude writes in JavaScript), and text decoding.

(defpackage :clairn/script/net
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:default-fetch #:default-load-image #:host-fetch
                #:host-get-cookies #:window #:window-closed #:window-document #:window-host
                #:window-loop #:wdata)
  (:import-from :clairn/script/loader #:service-worker-response-now #:window-client-id
                #:worker-terminated)
  (:import-from :clairn/script/binding #:call-reporting #:js-list #:nullish #:str #:with-window)
  (:import-from :clairn/script/node #:node-owner #:resolve-url)
  (:import-from :clairn/script/context #:window-origin)
  (:import-from :clairn/script/origin #:current-url #:document-referrer-policy)
  (:import-from :clairn/script/window #:defnative #:fetch-through-service-worker)
  (:import-from :clairn/dom #:document-url #:element #:get-attribute)
  (:import-from :clairn/js #:callable-p #:js-array-to-list #:js-array-to-vector #:js-number
                #:js-object-p #:js-string #:lisp-string #:make-function #:value-to-boolean)
  (:import-from :clairn/compress)
  (:import-from :clairn/encoding)
  (:import-from :clairn/loop)
  (:import-from :clairn/net)
  (:import-from :clairn/url)
  (:export #:octets-object))
(in-package :clairn/script/net)

(defun body-receiver (url receive)
  "A clairn/net:*BODY-RECEIVER* for the RECEIVE of the fetch of the host
(the request for URL)."
  (lambda (head)
    (let ((final (clairn/net:response-url head)))
      (funcall receive (clairn/net:response-status head) (clairn/net:response-reason head)
               (clairn/net:response-headers head)
               (cond ((null final) url) ((stringp final) final) (t (clairn/url:url-string final)))
               (clairn/net:response-type head)))))

(defun default-fetch (url &key (method "GET") headers body cache referrer (destination :empty)
                             mode (credentials :same-origin) (redirect :follow) origin
                             force-preflight referrer-policy (referer-from :client) receive)
  "Fetch with clairn/net.  Six values: status, reason, headers (alist),
body (octets), final URL string and the type of the response; NIL when the
request fails.  RECEIVE: as for the fetch of the host.  The others are as
for clairn/net:fetch."
  (declare (ignore cache))
  (let ((response (handler-case
                      (let ((clairn/net:*body-receiver* (and receive (body-receiver url receive))))
                        (clairn/net:fetch url :method method :headers headers :body body
                                              :referrer referrer :destination destination
                                              :mode mode :credentials credentials
                                              :redirect redirect :origin origin
                                              :force-preflight force-preflight
                                              :referrer-policy referrer-policy
                                              :referer-from referer-from))
                    (error () nil))))
    (and response
         (values (clairn/net:response-status response)
                 (clairn/net:response-reason response)
                 (clairn/net:response-headers response)
                 (clairn/net:response-body response)
                 (let ((final (clairn/net:response-url response)))
                   (cond ((null final) url)
                         ((stringp final) final)
                         (t (clairn/url:url-string final))))
                 (clairn/net:response-type response)))))

(defun value-octets (value)
  "The octets of a request body: a string (as UTF-8), a BufferSource, or NIL."
  (cond ((nullish value) nil)
        ((stringp value) (string-to-utf8 (lisp-string value)))
        ((clairn/js:buffer-source-bytes value))
        (t (string-to-utf8 (str value)))))

(defun octets-object (octets)
  (clairn/js:make-uint8-array
   (if (typep octets '(simple-array (unsigned-byte 8) (*)))
       octets
       (coerce octets '(simple-array (unsigned-byte 8) (*))))))

(defun fetch-result (status reason headers body final &optional type network)
  "The result of $host.fetch: [status, reason, [[name, value]...], bytes,
url, type, network] (NETWORK: whether the request went to the network, not
to a service worker that answered it)."
  (js-list (list (js-number status) (js-string (or reason ""))
                 (js-list (mapcar (lambda (h)
                                    (js-list (list (js-string (car h)) (js-string (cdr h)))))
                                  headers))
                 (octets-object (or body (make-octets 0)))
                 (js-string final)
                 (js-string (or type ""))
                 (and network t))))

(defun string-pairs (value)
  "The JavaScript array of [name, value] pairs VALUE as an alist of strings."
  (mapcar (lambda (pair)
            (let ((v (js-array-to-vector pair)))
              (cons (str (svref v 0)) (str (svref v 1)))))
          (if (js-object-p value) (js-array-to-list value) '())))

(defun keyword-option (value choices default)
  "The keyword of CHOICES whose name is VALUE (a string of a member of a
Request: \"no-cors\" ...), else DEFAULT."
  (or (and value (find value choices :key (lambda (k) (ascii-downcase (symbol-name k)))
                               :test #'string=))
      default))

(defun fetch-in-parts (window url request callback &rest keys)
  "The fetch of $host.fetch whose INIT has _stream: CALLBACK gets
(\"response\", the result without the body, or null for a network error),
then (\"data\", bytes) for each part of the body as it arrives, then
(\"end\").  KEYS: those of FETCH-THROUGH-SERVICE-WORKER.  The value: a
function that stops the fetch (no more calls)."
  (let ((loop (window-loop window))
        (streamed nil)                ; the network gave the response a part at a time
        (stopped nil))
    (labels ((deliver (kind &optional value)
               ;; (VALUE: a function that makes the JS value, in the window)
               (unless (or stopped (window-closed window))
                 (with-window (window)
                   (if value
                       (call-reporting callback :undefined (js-string kind) (funcall value))
                       (call-reporting callback :undefined (js-string kind))))))
             (receiver (status reason response-headers final type)
               ;; (away from the main flow)
               (setf streamed t)
               (clairn/loop:post-from-async
                loop (lambda ()
                       (deliver "response" (lambda ()
                                             (fetch-result status reason response-headers nil
                                                           final type t)))))
               (lambda (octets)
                 (cond (stopped nil)
                       (octets
                        (clairn/loop:post-from-async
                         loop (lambda () (deliver "data" (lambda () (octets-object octets)))))
                        t)))))
      (apply #'fetch-through-service-worker
             window url
             (lambda () (funcall request #'receiver))
             (lambda (&optional status reason response-headers response-body final type network)
               (cond (streamed (deliver "end"))
                     (status
                      (deliver "response" (lambda ()
                                            (fetch-result status reason response-headers nil final
                                                          type network)))
                      (deliver "data" (lambda () (octets-object (or response-body (make-octets 0)))))
                      (deliver "end"))
                     (t (deliver "response" (lambda () :null)))))
             keys)
      (make-function "stop" 0 (lambda (this args)
                                (declare (ignore this args))
                                (setf stopped t)
                                :undefined)))))

(defnative "fetch" ((url :str) (method :str) headers body (sync :bool) &optional callback init)
  ;; -> for a synchronous request: [status, reason, [[name, value]...], bytes, url, type]
  ;; or null; else the callback gets that later.  INIT: [[name, value]...],
  ;; the other members of the Request (mode, destination, cache, credentials,
  ;; redirect ...) that its fetch event sees, and forcePreflight
  ;; (XMLHttpRequest with upload listeners).  The mode, credentials and
  ;; redirect of a request of a document with a URL make it a CORS request
  ;; (clairn/net:fetch).  TYPE: that of the response ("basic", "cors",
  ;; "opaque", "opaqueredirect"; that of the response of the service worker).
  (let* ((window *window*)
         (resolved (or (resolve-url url) url))
         (headers (string-pairs headers))
         (init (string-pairs init))
         (option (lambda (name) (cdr (assoc name init :test #'string=))))
         (mode (or (funcall option "mode") "cors"))
         (destination (or (funcall option "destination") ""))
         ;; (Fetch: the Accept header that fetch() and XMLHttpRequest do
         ;; not set, which the fetch event of a service worker sees too)
         (headers (if (or (string/= destination "")
                          (assoc "accept" headers :test #'ascii-equal))
                      headers
                      (append headers (list (cons "Accept" "*/*")))))
         (credentials (keyword-option (funcall option "credentials")
                                      '(:omit :same-origin :include) :same-origin))
         (redirect (keyword-option (funcall option "redirect")
                                   '(:follow :error :manual) :follow))
         (force-preflight (equal (funcall option "forcePreflight") "true"))
         ;; (Referrer Policy: that of the Request, else the document's; the
         ;; referrer that fetch() determined, "" for none)
         (referrer-policy (let ((policy (funcall option "referrerPolicy")))
                            (if (and policy (string/= policy ""))
                                policy
                                (document-referrer-policy (window-document window)))))
         (referer-from (let ((referrer (funcall option "referrer")))
                         (cond ((null referrer) :client)
                               ((string= referrer "") :none)
                               (t referrer))))
         (origin (let ((u (current-url window)))
                   (and u (not (stringp u)) (window-origin window))))
         ;; (Fetch Metadata of a navigation that a service worker passes
         ;; on: what the request had so far; scripts set no Sec- header)
         (headers (append (remove-if (lambda (h)
                                       (string-prefix-p "sec-fetch-" (ascii-downcase (car h))))
                                     headers)
                          (and (string= mode "navigate")
                               (append (list (cons "Sec-Fetch-Mode" "navigate"))
                                       (let ((site (funcall option "_site")))
                                         (and site (list (cons "Sec-Fetch-Site" site))))
                                       (let ((dest (funcall option "_dest")))
                                         (and dest (list (cons "Sec-Fetch-Dest" dest))))
                                       (let ((origin (funcall option "_origin")))
                                         (and origin (list (cons "Origin" origin))))))))
         (in-parts (and (not sync) (funcall option "_stream") (callable-p callback)))
         (init (remove-if (lambda (pair) (member (car pair) '("mode" "destination" "forcePreflight"
                                                               "_site" "_origin" "_dest" "_stream")
                                                 :test #'string=))
                          init))
         (body (value-octets body))
         (fetch (host-fetch (window-host window))))
    (flet ((request (&optional receive)
             (multiple-value-bind (status reason response-headers response-body final type)
                 (funcall fetch resolved :method method :headers headers :body body
                                         :receive receive
                                         :referrer (document-url (window-document window))
                                         :destination :empty
                                         :mode (keyword-option mode '(:cors :no-cors :same-origin)
                                                               nil)
                                         :credentials credentials :redirect redirect
                                         :origin origin :force-preflight force-preflight
                                         :referrer-policy referrer-policy
                                         :referer-from referer-from)
               ;; (Fetch: the manual mode filters a redirect status even
               ;; without a Location, also in the navigate mode, which the
               ;; network does not see)
               (values status reason response-headers response-body final
                       (if (and (string= mode "navigate") (eq redirect :manual)
                                (member status '(301 302 303 307 308)))
                           "opaqueredirect"
                           type)
                       ;; (from the network)
                       t))))
      (cond
        (sync
         ;; (the fetch event of the service worker that controls the
         ;; window first, waited for)
         (let* ((worker (wdata :controller window))
                (result (if (and worker (not (worker-terminated worker))
                                 (or (string-prefix-p "http:" resolved)
                                     (string-prefix-p "https:" resolved)))
                            (service-worker-response-now
                             worker resolved :method method :headers headers :body body
                                             :mode mode :destination destination
                                             :client-id (window-client-id window) :init init)
                            :fallback)))
           (cond ((eq result :fallback)
                  (multiple-value-bind (status reason response-headers response-body final type
                                        network)
                      (request)
                    (if status
                        (fetch-result status reason response-headers response-body final type
                                      network)
                        :null)))
                 ;; (an opaque response is a network error for a request
                 ;; that is not no-cors)
                 ((or (null result)
                      (and (string= (sixth result) "opaque") (string/= mode "no-cors")))
                  :null)
                 (t (destructuring-bind (status reason response-headers response-body final type)
                        result
                      (fetch-result status reason response-headers response-body
                                    (if (string= final "") resolved final) type))))))
        (in-parts
         (fetch-in-parts window resolved #'request callback
                         :method method :headers headers :body body :mode mode
                         :destination destination :init init))
        (t
         ;; (through the service worker that controls the window)
         (fetch-through-service-worker
          window resolved #'request
          (lambda (&optional status reason response-headers response-body final type network)
            (unless (window-closed window)
              (with-window (window)
                (when (callable-p callback)
                  (call-reporting callback :undefined
                                  (if status
                                      (fetch-result status reason response-headers
                                                    response-body final type network)
                                      :null))))))
          :method method :headers headers :body body :mode mode :destination destination
          :init init)
         :undefined)))))

(defnative "decodeText" (bytes (label :str))
  (let* ((octets (or (clairn/js:buffer-source-bytes bytes) (make-octets 0)))
         (encoding (or (clairn/encoding:get-encoding label) "UTF-8"))
         (start (if (and (string= encoding "UTF-8") (>= (length octets) 3)
                         (= (aref octets 0) #xEF) (= (aref octets 1) #xBB)
                         (= (aref octets 2) #xBF))
                    3 0)))
    (js-string (clairn/encoding:decode octets encoding :start start))))

;;; blob: URLs: URL.createObjectURL puts the Blob in the store of the browser
;;; (clairn/net), where a navigation and the other windows find it

(defnative "registerBlobURL" ((url :str) (type :str) bytes)
  (clairn/net:register-blob-url
   url type (or (clairn/js:buffer-source-bytes bytes) (make-octets 0)))
  :undefined)

(defnative "revokeBlobURL" ((url :str))
  (clairn/net:revoke-blob-url url)
  :undefined)

(defnative "blobURLEntry" ((url :str))
  ;; -> [type, bytes] or null
  (multiple-value-bind (type bytes) (clairn/net:blob-url-entry url)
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
  (or (and (> (length args) 0) (clairn/js:buffer-source-bytes (svref args 0)))
      (make-octets 0)))

(defnative "inflater" ((format :str))
  ;; -> a function (bytes, end) that gives [the bytes that the next chunk of
  ;; data, compressed in FORMAT ("gzip", "deflate", "deflate-raw" or
  ;; "brotli"), stands for, true when the data are not valid].  END: the data
  ;; end with BYTES.
  (let ((d (clairn/compress:make-decompressor (compression-format format))))
    (make-function "inflate" 2
                   (lambda (this args)
                     (declare (ignore this))
                     (multiple-value-bind (out failed)
                         (clairn/compress:decompressor-feed
                          d (chunk-argument args)
                          :last (and (> (length args) 1) (value-to-boolean (svref args 1))))
                       (js-list (list (octets-object out) (and failed t))))))))

(defnative "deflater" ((format :str))
  ;; -> a function (bytes, end) that gives the bytes that the next chunk of
  ;; data compresses to in FORMAT.  END: the data end with BYTES.
  (let ((c (clairn/compress:make-compressor (compression-format format))))
    (make-function "deflate" 2
                   (lambda (this args)
                     (declare (ignore this))
                     (octets-object
                      (clairn/compress:compressor-feed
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
        (clairn/loop:start-async
         (window-loop window)
         (lambda () (default-fetch url))
         (lambda (&optional status &rest rest)
           (declare (ignore rest))
           (if (and status (< status 400))
               (funcall callback url 0 0)
               (funcall callback url nil nil)))))))

(defnative "documentReferrerPolicy" ()
  ;; -> the referrer policy of the document ("" for the default)
  (js-string (if (window-document *window*)
                 (document-referrer-policy (window-document *window*))
                 "")))
