;;;; HTTP/1.1 (RFC 9112): requests are serialized and responses parsed here.
;;;; The connection itself (TCP, TLS) is CLAIRN/PLATFORM:EXCHANGE.

(defpackage :clairn/net/http
  (:use :cl :clairn/util)
  (:import-from :clairn/url
                #:url #:url-string #:url-scheme #:url-host #:url-port #:url-effective-port
                #:url-request-target)
  (:import-from :clairn/compress)
  (:import-from :clairn/platform)
  (:export #:response #:make-response #:response-status #:response-reason #:response-headers
           #:response-body #:response-url #:response-type #:response-header
           #:response-headers-all #:http-error #:serialize-request #:parse-response #:http-request
           #:*user-agent* #:*accept-language* #:*host-resolver-rules* #:map-host
           #:*body-receiver* #:copy-response))
(in-package :clairn/net/http)

(define-condition http-error (error)
  ((message :initarg :message :reader http-error-message))
  (:report (lambda (c stream) (format stream "HTTP error: ~A" (http-error-message c)))))

(defun http-error (control &rest args)
  (error 'http-error :message (apply #'format nil control args)))

(defstruct response
  (status 0 :type fixnum)
  (reason "" :type string)
  (headers '())            ; alist ((lowercase-name . value) ...), in order
  (body (make-octets 0))
  (url nil)                ; the URL that produced this response (after redirects)
  ;; (Fetch) the type of the filtered response of a request with a mode
  ;; (FETCH's :MODE): "basic", "cors", "opaque" or "opaqueredirect"; NIL
  ;; for one without
  (type nil))

(defun response-header (response name)
  "Value of the first header NAME (lowercase) of RESPONSE, or NIL."
  (cdr (assoc name (response-headers response) :test #'string=)))

(defun response-headers-all (response name)
  (loop for (n . v) in (response-headers response)
        when (string= n name) collect v))

(defvar *user-agent*
  "Mozilla/5.0 (X11; Linux x86_64) Clairn/0.1 (+https://github.com/cxxxr/clairn)")

(defvar *accept-language* "ja,en-US;q=0.9,en;q=0.8")

(defun serialize-request (method url &key headers body)
  "The octets of an HTTP/1.1 request.  HEADERS is an alist of extra headers."
  (let ((text
          (with-output-to-string (out)
            (flet ((line (control &rest args)
                     (apply #'format out control args)
                     (write-char #\Return out)
                     (write-char #\Newline out)))
              (line "~A ~A HTTP/1.1" method (url-request-target url))
              (line "Host: ~A~@[:~D~]" (url-host url) (url-port url))
              (unless (assoc "User-Agent" headers :test #'ascii-equal)
                (line "User-Agent: ~A" *user-agent*))
              (unless (assoc "Accept" headers :test #'ascii-equal)
                (line "Accept: */*"))
              (line "Accept-Language: ~A" *accept-language*)
              (line "Accept-Encoding: gzip, deflate, br")
              (line "Connection: close")
              (loop for (name . value) in headers
                    do (line "~A: ~A" name value))
              (when body
                (line "Content-Length: ~D" (length body)))
              (line "")))))
    (let ((head (string-to-utf8 text)))
      (if body
          (concatenate 'octets head body)
          head))))

;;; ---- parsing

(defun find-crlf (octets start end)
  (loop for i from start below (1- end)
        do (when (and (= (aref octets i) 13) (= (aref octets (1+ i)) 10))
             (return i))))

(defun parse-header-lines (octets start end)
  "Headers in OCTETS[START,END) as an alist, names lowercased."
  (let ((headers '()) (pos start))
    (loop
      (let ((eol (or (find-crlf octets pos end) end)))
        (when (<= eol pos) (return))
        (let* ((line (octets-to-latin1 octets :start pos :end eol))
               (colon (position #\: line)))
          (cond ((and (ascii-whitespace-p (char line 0)) headers)
                 ;; obsolete line folding
                 (setf (cdr (first headers))
                       (concat (cdr (first headers)) " " (strip-ascii-whitespace line))))
                (colon
                 (push (cons (ascii-downcase (strip-ascii-whitespace (subseq line 0 colon)))
                             (strip-ascii-whitespace (subseq line (1+ colon))))
                       headers))))
        (setf pos (+ eol 2))
        (when (>= pos end) (return))))
    (nreverse headers)))

(defun decode-chunked (octets start end)
  "The body of a chunked message in OCTETS[START,END)."
  (let ((chunks '()) (total 0) (pos start))
    (loop
      (let ((eol (find-crlf octets pos end)))
        (unless eol (return))
        (let ((size 0) (i pos))
          (loop while (and (< i eol) (hex-digit-value (code-char (aref octets i))))
                do (setf size (+ (* size 16) (hex-digit-value (code-char (aref octets i)))))
                   (incf i))
          (when (= i pos) (return))
          (when (zerop size) (return))
          (let* ((data-start (+ eol 2))
                 (data-end (min end (+ data-start size))))
            (push (cons data-start data-end) chunks)
            (incf total (- data-end data-start))
            (setf pos (+ data-end 2))
            (when (>= pos end) (return))))))
    (let ((body (make-octets total)) (j 0))
      (dolist (chunk (nreverse chunks) body)
        (replace body octets :start1 j :start2 (car chunk) :end2 (cdr chunk))
        (incf j (- (cdr chunk) (car chunk)))))))

(defun decompress (octets encoding)
  (handler-case
      (cond ((zerop (length octets)) octets)
            ((or (string= encoding "gzip") (string= encoding "x-gzip"))
             (clairn/compress:decompress-octets octets :gzip :lenient t))
            ((string= encoding "br")
             (clairn/compress:decompress-octets octets :brotli :lenient t))
            ((string= encoding "deflate")
             ;; zlib-wrapped by the specification, raw deflate from some servers
             (if (and (>= (length octets) 2)
                      (= (logand (aref octets 0) #x0F) 8)
                      (zerop (mod (+ (* 256 (aref octets 0)) (aref octets 1)) 31)))
                 (clairn/compress:decompress-octets octets :zlib :lenient t)
                 (clairn/compress:decompress-octets octets :deflate :lenient t)))
            (t octets))
    (error (e) (http-error "cannot decode Content-Encoding ~A: ~A" encoding e))))

(defun parse-response (octets &key head-only)
  "Parse the octets of a whole HTTP/1.1 response."
  (let* ((end (length octets))
         (line-end (or (find-crlf octets 0 end)
                       (http-error "no status line in ~D octets" end)))
         (status-line (octets-to-latin1 octets :start 0 :end line-end)))
    (unless (and (string-prefix-p "HTTP/" status-line)
                 (>= (length status-line) 12))
      (http-error "bad status line ~S" (subseq status-line 0 (min 40 (length status-line)))))
    (let* ((space (position #\Space status-line))
           (status (and space
                        (parse-decimal status-line :start (1+ space)
                                                   :end (min (length status-line) (+ space 4)))))
           (reason (if (and space (> (length status-line) (+ space 5)))
                       (subseq status-line (+ space 5))
                       ""))
           (head-end (or (search-octets #(13 10 13 10) octets :start line-end)
                         (http-error "headers do not end")))
           (headers (parse-header-lines octets (+ line-end 2) (+ head-end 2)))
           (body-start (+ head-end 4)))
      (unless status (http-error "bad status line ~S" status-line))
      (flet ((header (name) (cdr (assoc name headers :test #'string=))))
        (let* ((transfer (header "transfer-encoding"))
               (length (let ((v (header "content-length"))) (and v (parse-decimal v))))
               (body (cond ((or head-only (= status 204) (= status 304) (< status 200))
                            (make-octets 0))
                           ((and transfer (search "chunked" (ascii-downcase transfer)))
                            (decode-chunked octets body-start end))
                           (length
                            (subseq octets body-start (min end (+ body-start length))))
                           (t (subseq octets body-start end))))
               (encoding (header "content-encoding")))
          (when encoding
            (dolist (coding (reverse (split-string (ascii-downcase encoding) #\,)))
              (setf body (decompress body (strip-ascii-whitespace coding)))))
          (make-response :status status :reason reason :headers headers :body body))))))

;;; ---- a cache on disk, for development and tests
;;;
;;; With the environment variable CLAIRN_CACHE naming a directory, the
;;; octets of each successful GET are kept there and used again: pages can be
;;; examined repeatedly without the network (and without bothering servers).
;;; With CLAIRN_CACHE_OFFLINE too (any value), a request that is not in the
;;; cache fails instead of going to the network (scripts/bench-pages).

(defvar *cache-directory* :unknown)

(defvar *cache-offline* :unknown)

(defun cache-offline-p ()
  (when (eq *cache-offline* :unknown)
    (setf *cache-offline* (and (clairn/platform:getenv "CLAIRN_CACHE_OFFLINE") t)))
  *cache-offline*)

(defun cache-directory ()
  (when (eq *cache-directory* :unknown)
    (setf *cache-directory*
          (let ((dir (clairn/platform:getenv "CLAIRN_CACHE")))
            (and dir (plusp (length dir))
                 (if (char= (char dir (1- (length dir))) #\/) dir (concat dir "/"))))))
  *cache-directory*)

(defun cache-file-name (url-string)
  "A file name for URL-STRING: two 28-bit hashes in hexadecimal."
  (let ((a 5381) (b 261))
    (loop for c across url-string
          do (setf a (logand (+ (* a 33) (char-code c)) #xFFFFFFF)
                   b (logand (+ (* b 31) (char-code c) (ash a -7)) #xFFFFFFF)))
    (format nil "~A~7,'0X~7,'0X" (cache-directory) a b)))

;;; ---- host resolver rules, for tests
;;;
;;; The environment variable CLAIRN_HOST_RESOLVER_RULES (like Chrome's
;;; --host-resolver-rules) connects to another host than the URL names:
;;; "MAP *.web-platform.test 127.0.0.1, MAP web-platform.test 127.0.0.1"
;;; sends the requests for every web-platform-tests origin (www1.web-platform.test
;;; and so on) to a wptserve on this machine, without /etc/hosts.  A pattern
;;; is a host name, with at most one * that matches any characters.  Only the
;;; connection changes: the request (Host:, cookies, origins) keeps the URL's host.

(defvar *host-resolver-rules* :unknown
  "A list of (pattern . address), or :UNKNOWN until the environment is read.")

(defun parse-host-resolver-rules (string)
  (loop for rule in (split-string string #\,)
        for words = (split-ascii-whitespace rule)
        when (and (= (length words) 3) (ascii-equal (first words) "MAP"))
          collect (cons (ascii-downcase (second words)) (third words))))

(defun host-pattern-match-p (pattern host)
  (let ((star (position #\* pattern)))
    (if star
        (let ((prefix (subseq pattern 0 star)) (suffix (subseq pattern (1+ star))))
          (and (>= (length host) (+ (length prefix) (length suffix)))
               (string-prefix-p prefix host)
               (string-suffix-p suffix host)))
        (string= pattern host))))

(defun map-host (host)
  "The host to connect to for a URL whose host is HOST."
  (when (eq *host-resolver-rules* :unknown)
    (setf *host-resolver-rules*
          (parse-host-resolver-rules (or (clairn/platform:getenv "CLAIRN_HOST_RESOLVER_RULES") ""))))
  (let ((rule (find-if (lambda (rule) (host-pattern-match-p (car rule) (ascii-downcase host)))
                       *host-resolver-rules*)))
    (if rule (cdr rule) host)))

;;; ---- a body that comes a part at a time

(defvar *body-receiver* nil
  "NIL, or a function that HTTP-REQUEST gives the RESPONSE as soon as its
head is read (with no body).  When the function returns a function, that
one gets each part of the body (octets, decoded) as it arrives and NIL at
the end, and returns NIL to stop reading (the connection is closed); the
response that HTTP-REQUEST returns then has no body.  When it returns NIL,
the body is read whole as without it.")

(defun body-decoder (response sink)
  "A function that gets the octets of the body of RESPONSE as they come
off the connection (NIL: the connection ended) and gives SINK the body
they make (Transfer-Encoding, Content-Length, Content-Encoding).  It
returns NIL once SINK is done (the end of the body, or SINK said so)."
  (let* ((status (response-status response))
         (transfer (response-header response "transfer-encoding"))
         (chunked (and transfer (search "chunked" (ascii-downcase transfer))))
         (left (let ((v (response-header response "content-length")))
                 (and v (not chunked) (parse-decimal v))))
         (coding (let ((v (response-header response "content-encoding")))
                   (and v (ascii-downcase (strip-ascii-whitespace v)))))
         (decompressor (cond ((member coding '("gzip" "x-gzip") :test #'equal)
                              (clairn/compress:make-decompressor :gzip))
                             ((equal coding "br") (clairn/compress:make-decompressor :brotli))
                             ((equal coding "deflate") :deflate)))
         (pending (make-octets 0))     ; chunked: what is not a whole piece yet
         (chunk-left nil)              ; chunked: the octets left of the chunk, NIL: a size line
         (finished nil))
    (labels ((finish ()
               (unless finished
                 (setf finished t)
                 (when (and decompressor (not (eq decompressor :deflate)))
                   (let ((out (clairn/compress:decompressor-feed
                               decompressor (make-octets 0) :last t)))
                     (when (plusp (length out)) (funcall sink out))))
                 (funcall sink nil))
               nil)
             (give (octets)
               ;; (decoded; T while SINK wants more)
               (when (eq decompressor :deflate)
                 ;; (zlib-wrapped by the specification, raw from some servers)
                 (setf decompressor
                       (clairn/compress:make-decompressor
                        (if (and (>= (length octets) 2)
                                 (= (logand (aref octets 0) #x0F) 8)
                                 (zerop (mod (+ (* 256 (aref octets 0)) (aref octets 1)) 31)))
                            :zlib :deflate))))
               (let ((out (if decompressor
                              (clairn/compress:decompressor-feed decompressor octets)
                              octets)))
                 (or (zerop (length out))
                     (funcall sink out)
                     (progn (setf finished t) nil))))
             (dechunk (octets)
               (let ((data (concatenate 'octets pending octets)) (pos 0))
                 (loop
                   (cond ((null chunk-left)
                          (let ((eol (find-crlf data pos (length data))))
                            (unless eol (return))
                            (let ((size 0) (i pos))
                              (loop while (and (< i eol)
                                               (hex-digit-value (code-char (aref data i))))
                                    do (setf size (+ (* size 16)
                                                     (hex-digit-value (code-char (aref data i)))))
                                       (incf i))
                              (setf pos (+ eol 2))
                              (when (zerop size)
                                (return-from dechunk (finish)))
                              (setf chunk-left size))))
                         ((zerop chunk-left)
                          ;; (the CR LF after the data of a chunk)
                          (when (> (+ pos 2) (length data)) (return))
                          (setf pos (+ pos 2) chunk-left nil))
                         (t
                          (let ((end (min (length data) (+ pos chunk-left))))
                            (when (= end pos) (return))
                            (unless (give (subseq data pos end))
                              (return-from dechunk nil))
                            (decf chunk-left (- end pos))
                            (setf pos end)))))
                 (setf pending (subseq data pos))
                 t)))
      (lambda (octets)
        (cond (finished nil)
              ((null octets) (finish))
              ((or (= status 204) (= status 304) (< status 200)) (finish))
              (chunked (dechunk octets))
              (left
               (let ((part (if (> (length octets) left) (subseq octets 0 left) octets)))
                 (decf left (length part))
                 (cond ((not (give part)) nil)
                       ((zerop left) (finish))
                       (t t))))
              (t (give octets)))))))

(defun stream-response (host port tls request head-only)
  "Exchange REQUEST, giving *BODY-RECEIVER* the head of the response and,
if it wants it, the body a part at a time; the RESPONSE."
  (let ((receiver *body-receiver*)
        (data (make-octets 0))         ; what came before the end of the head
        (response nil)
        (decoder nil))                 ; the body goes to it (BODY-DECODER)
    (flet ((receive (octets)
             (cond
               (decoder (funcall decoder octets))
               (response (setf data (concatenate 'octets data octets)) t)
               (t
                (setf data (concatenate 'octets data octets))
                (let ((head-end (search-octets #(13 10 13 10) data)))
                  (if (null head-end)
                      t
                      (let ((head (parse-response (subseq data 0 (+ head-end 4)) :head-only t))
                            (rest (subseq data (+ head-end 4))))
                        (setf response head)
                        (let ((sink (and (not head-only) (funcall receiver head))))
                          (cond (sink (setf decoder (body-decoder head sink) data nil)
                                      (or (zerop (length rest)) (funcall decoder rest)))
                                (t t))))))))))
      (handler-case (clairn/platform:exchange host port tls request #'receive)
        (error (e)
          ;; (a connection that ends badly after the head: the end of the body)
          (unless decoder (error e))))
      (cond (decoder (funcall decoder nil) response)
            (t (parse-response data :head-only head-only))))))

;;; ---- one request

(defun http-request (url &key (method "GET") headers body)
  "Send one request for URL (a URL struct); the RESPONSE.  With
*BODY-RECEIVER*, the body may come a part at a time (STREAM-RESPONSE)."
  (let ((scheme (url-scheme url)))
    (unless (or (string= scheme "http") (string= scheme "https"))
      (http-error "cannot fetch a ~A: URL" scheme))
    (let* ((host (url-host url))
           (host (if (and (plusp (length host)) (char= (char host 0) #\[))
                     (subseq host 1 (1- (length host)))
                     host))
           (request (serialize-request method url :headers headers :body body))
           (response
             (flet ((attempt ()
                      (when *body-receiver*
                        (return-from attempt
                          (stream-response (map-host host) (url-effective-port url)
                                           (string= scheme "https") request
                                           (string= method "HEAD"))))
                      (let* ((cache (and (cache-directory) (string= method "GET") (null body)
                                         (cache-file-name (url-string url :fragment nil))))
                             (cached (and cache (probe-file cache)
                                          (handler-case
                                              (clairn/platform:read-file-octets cache)
                                            (error () nil))))
                             (octets (or cached
                                         (and (cache-directory) (cache-offline-p)
                                              (http-error "not in the cache: ~A"
                                                          (url-string url)))
                                         (clairn/platform:exchange
                                          (map-host host) (url-effective-port url)
                                          (string= scheme "https") request)))
                             (response (parse-response octets
                                                       :head-only (string= method "HEAD"))))
                        (when (and cache (null cached)
                                   (member (response-status response) '(200 301 302 303 307 308)))
                          (handler-case (clairn/platform:write-file-octets cache octets) (error () nil)))
                        response)))
               ;; a connection that fails at once or is cut short is tried once
               ;; more (not one that timed out)
               (if (string= method "GET")
                   (let ((start (clairn/platform:current-time-ms)))
                     (handler-case (attempt)
                       (error (e)
                         (if (< (- (clairn/platform:current-time-ms) start) 3000)
                             (attempt)
                             (error e)))))
                   (attempt)))))
      (setf (response-url response) url)
      response)))
