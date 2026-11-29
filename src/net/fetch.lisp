;;;; Fetching: redirects, cookies, and the decoding of documents to strings.

(in-package :clairn.net)

;;; ---- cookies (a small jar: name, value, domain, path, secure)

(defstruct cookie name value domain host-only path secure)

(defvar *cookie-jar* '())

(defun clear-cookies () (setf *cookie-jar* '()))

(defun domain-match-p (host domain)
  (or (string= host domain)
      (and (string-suffix-p domain host)
           (char= (char host (- (length host) (length domain) 1)) #\.))))

(defun default-cookie-path (url)
  (let* ((path (url-path-string url))
         (slash (position #\/ path :from-end t)))
    (if (or (null slash) (zerop slash)) "/" (subseq path 0 slash))))

(defun store-cookie (url header)
  "Record the cookie of a Set-Cookie HEADER received from URL."
  (ensure-cookies-loaded)
  (let* ((parts (split-string header #\;))
         (pair (first parts))
         (eq (position #\= pair)))
    (when eq
      (let ((cookie (make-cookie :name (strip-ascii-whitespace (subseq pair 0 eq))
                                 :value (strip-ascii-whitespace (subseq pair (1+ eq)))
                                 :domain (url-host url) :host-only t
                                 :path (default-cookie-path url)))
            (expired nil))
        (dolist (attribute (rest parts))
          (let* ((eq (position #\= attribute))
                 (name (ascii-downcase (strip-ascii-whitespace (subseq attribute 0 eq))))
                 (value (if eq (strip-ascii-whitespace (subseq attribute (1+ eq))) "")))
            (cond ((string= name "domain")
                   (let ((domain (ascii-downcase (string-left-trim "." value))))
                     (when (and (plusp (length domain))
                                (domain-match-p (url-host url) domain))
                       (setf (cookie-domain cookie) domain
                             (cookie-host-only cookie) nil))))
                  ((string= name "path")
                   (when (string-prefix-p "/" value) (setf (cookie-path cookie) value)))
                  ((string= name "secure") (setf (cookie-secure cookie) t))
                  ((string= name "max-age")
                   (let ((n (parse-integer value :junk-allowed t)))
                     (when (and n (<= n 0)) (setf expired t)))))))
        (clairn.platform:with-global-lock
          (setf *cookie-jar*
                (remove-if (lambda (c)
                             (and (string= (cookie-name c) (cookie-name cookie))
                                  (string= (cookie-domain c) (cookie-domain cookie))
                                  (string= (cookie-path c) (cookie-path cookie))))
                           *cookie-jar*))
          (unless expired (push cookie *cookie-jar*))
          (profile-changed "cookies"))))))

(defun cookie-header-for (url)
  "The value of the Cookie header for a request to URL, or NIL."
  (ensure-cookies-loaded)
  (let ((host (url-host url))
        (path (let ((p (url-path-string url))) (if (zerop (length p)) "/" p)))
        (secure (string= (url-scheme url) "https"))
        (pairs '()))
    (dolist (c *cookie-jar*)
      (when (and (if (cookie-host-only c)
                     (string= host (cookie-domain c))
                     (domain-match-p host (cookie-domain c)))
                 (or (string= path (cookie-path c))
                     (and (string-prefix-p (cookie-path c) path)
                          (or (string-suffix-p "/" (cookie-path c))
                              (char= (char path (length (cookie-path c))) #\/))))
                 (or secure (not (cookie-secure c))))
        (push (concat (cookie-name c) "=" (cookie-value c)) pairs)))
    (and pairs (join-strings pairs "; "))))

;;; ---- cookies in the profile (see profile.lisp)

(defparameter *cookies-header* "clairn-cookies 1")

(defvar *cookies-loaded-from* nil
  "The profile directory whose cookies are in the jar.")

(defun cookie-key-equal (a b)
  (and (string= (cookie-name a) (cookie-name b))
       (string= (cookie-domain a) (cookie-domain b))
       (string= (cookie-path a) (cookie-path b))))

(defun ensure-cookies-loaded ()
  "Add the cookies of the profile to the jar the first time it is used
(those set since the browser started stay)."
  (let ((dir (profile-directory)))
    (when (and dir (not (equal dir *cookies-loaded-from*)))
      (let ((records (handler-case (read-records (concat dir "cookies") *cookies-header*)
                       (error () nil))))
        (clairn.platform:with-global-lock
          (unless (equal dir *cookies-loaded-from*)
            (setf *cookies-loaded-from* dir)
            (dolist (record records)
              ;; name value domain host-only path secure (fields added later
              ;; are ignored by older readers)
              (when (>= (length record) 6)
                (destructuring-bind (name value domain host-only path secure &rest more) record
                  (declare (ignore more))
                  (let ((cookie (make-cookie :name name :value value :domain domain
                                             :host-only (string= host-only "1")
                                             :path path :secure (string= secure "1"))))
                    (unless (find-if (lambda (c) (cookie-key-equal c cookie)) *cookie-jar*)
                      (setf *cookie-jar* (append *cookie-jar* (list cookie))))))))))))))

(defun save-cookies (dir)
  (write-records (concat dir "cookies") *cookies-header*
                 (mapcar (lambda (c)
                           (list (cookie-name c) (cookie-value c) (cookie-domain c)
                                 (if (cookie-host-only c) "1" "0")
                                 (cookie-path c) (if (cookie-secure c) "1" "0")))
                         ;; (in the order of the jar: the newest first)
                         (clairn.platform:with-global-lock (copy-list *cookie-jar*)))))

(register-profile-part "cookies" 'save-cookies)

;;; ---- data: URLs

(defun base64-value (code)
  "The 6-bit value of the base64 character with CODE, or NIL."
  (cond ((<= 65 code 90) (- code 65))
        ((<= 97 code 122) (- code 71))
        ((<= 48 code 57) (+ code 4))
        ((= code 43) 62)
        ((= code 47) 63)
        (t nil)))

(defun base64-decode (octets)
  "Forgiving-base64 decode OCTETS (the codes of the characters).  NIL on failure."
  (let* ((codes (remove-if (lambda (b) (member b '(9 10 12 13 32))) octets))
         (n (length codes)))
    ;; one or two "=" at the end pad a multiple of four
    (when (zerop (mod n 4))
      (loop repeat 2
            while (and (plusp n) (= (aref codes (1- n)) 61))
            do (decf n)))
    (when (= (mod n 4) 1)
      (return-from base64-decode nil))
    (let ((out (make-array (floor (* 3 n) 4) :element-type 'octet :fill-pointer 0))
          (bits 0) (count 0))
      (dotimes (i n)
        (let ((v (base64-value (aref codes i))))
          (unless v (return-from base64-decode nil))
          (setf bits (logior (ash (logand bits #xFFF) 6) v))
          (setf count (mod (1+ count) 4))
          (case count
            (2 (vector-push (logand (ash bits -4) 255) out))
            (3 (vector-push (logand (ash bits -2) 255) out))
            (0 (vector-push (logand bits 255) out)))))
      (coerce out 'octets))))

(defun http-token-p (string)
  (and (plusp (length string))
       (every (lambda (c) (or (ascii-alphanumeric-p c) (find c "!#$%&'*+-.^_`|~"))) string)))

(defun data-url-mime-type (string)
  "The Content-Type for the MIME type STRING of a data: URL."
  (let* ((semi (position #\; string))
         (essence (strip-ascii-whitespace (subseq string 0 (or semi (length string)))))
         (slash (position #\/ essence)))
    (if (and slash
             (http-token-p (subseq essence 0 slash))
             (http-token-p (subseq essence (1+ slash))))
        string
        "text/plain;charset=US-ASCII")))

(defun data-url-response (url)
  "The response that the data: URL denotes (the Fetch standard's data: URL processor).
The query is part of the body; the fragment is not."
  (let* ((text (subseq (url-string url :fragment nil) 5)) ; without "data:"
         (comma (or (position #\, text) (http-error "bad data: URL")))
         (type (strip-ascii-whitespace (subseq text 0 comma)))
         (body (percent-decode (subseq text (1+ comma))))
         (semi (position #\; type :from-end t)))
    ;; ";" then spaces then "base64" at the end
    (when (and semi
               (let ((rest (string-left-trim " " (subseq type (1+ semi)))))
                 (ascii-equal rest "base64")))
      (setf body (or (base64-decode body) (http-error "bad base64 in data: URL"))
            type (string-right-trim " " (subseq type 0 semi))))
    (when (and (plusp (length type)) (char= (char type 0) #\;))
      (setf type (concat "text/plain" type)))
    (make-response :status 200 :reason "OK" :url url :body body
                   :headers (list (cons "content-type" (data-url-mime-type type))))))

;;; ---- fetch

(defvar *fetch-hook* nil
  "When true, a function called with the URL string of each request (for logs).")

(defun fetch (url &key (method "GET") headers body (max-redirects 20) referrer)
  "Fetch URL (a string or URL), following redirects.  The final RESPONSE."
  (let ((url (if (stringp url)
                 (or (parse-url url) (http-error "invalid URL ~S" url))
                 url)))
    (loop
      (when *fetch-hook* (funcall *fetch-hook* (url-string url)))
      (cond
        ((string= (url-scheme url) "data")
         (return (data-url-response url)))
        ((string= (url-scheme url) "file")
         (return (make-response
                  :status 200 :reason "OK" :url url
                  :body (clairn.platform:read-file-octets
                         (percent-decode-to-string (url-path-string url))))))
        ((string= (url-scheme url) "about")
         (return (make-response :status 200 :reason "OK" :url url
                                :headers '(("content-type" . "text/html;charset=utf-8"))))))
      (let* ((cookie (cookie-header-for url))
             (request-headers (append headers
                                      (and cookie (list (cons "Cookie" cookie)))
                                      (and referrer (list (cons "Referer" referrer)))))
             (response (http-request url :method method :headers request-headers :body body))
             (status (response-status response)))
        (dolist (set-cookie (response-headers-all response "set-cookie"))
          (store-cookie url set-cookie))
        (let ((location (response-header response "location")))
          (cond ((and location (member status '(301 302 303 307 308)))
                 (when (minusp (decf max-redirects))
                   (http-error "too many redirects"))
                 (let ((next (parse-url location url)))
                   (unless next (http-error "bad Location ~S" location))
                   (when (and (null (url-fragment next)) (url-fragment url))
                     (setf (url-fragment next) (url-fragment url)))
                   (when (or (= status 303)
                             (and (member status '(301 302)) (string= method "POST")))
                     (setf method "GET" body nil))
                   (setf url next)))
                (t (return response))))))))

;;; ---- which encoding a document is in

(defun content-type-mime (content-type)
  "The lowercase MIME type of a Content-Type value (no parameters)."
  (and content-type
       (ascii-downcase
        (strip-ascii-whitespace
         (subseq content-type 0 (or (position #\; content-type) (length content-type)))))))

(defun content-type-charset (content-type)
  "The charset parameter of a Content-Type value, or NIL."
  (and content-type
       (let ((pos (search "charset" (ascii-downcase content-type))))
         (and pos
              (extract-charset content-type (+ pos 7))))))

(defun extract-charset (string pos)
  "Parse  = value  at POS of STRING (a quoted or unquoted charset)."
  (let ((n (length string)))
    (loop while (and (< pos n) (ascii-whitespace-p (char string pos))) do (incf pos))
    (when (and (< pos n) (char= (char string pos) #\=))
      (incf pos)
      (loop while (and (< pos n) (ascii-whitespace-p (char string pos))) do (incf pos))
      (when (< pos n)
        (let ((quote (char string pos)))
          (if (or (char= quote #\") (char= quote #\'))
              (let ((close (position quote string :start (1+ pos))))
                (and close (subseq string (1+ pos) close)))
              (let ((end (or (position-if (lambda (c) (or (ascii-whitespace-p c) (char= c #\;)))
                                          string :start pos)
                             n)))
                (subseq string pos end))))))))

(defun prescan-meta-charset (octets)
  "Prescan the first 1024 octets for a <meta> declaring an encoding
(HTML Standard, \"prescan a byte stream to determine its encoding\").
The encoding's name, or NIL."
  (let ((end (min (length octets) 1024))
        (pos 0))
    (labels ((byte-at (i) (if (< i end) (aref octets i) 0))
             (space-p (b) (member b '(9 10 12 13 32)))
             (lower (b) (if (<= 65 b 90) (+ b 32) b))
             (match (string)
               (and (<= (+ pos (length string)) end)
                    (dotimes (i (length string) t)
                      (unless (= (lower (aref octets (+ pos i))) (char-code (char string i)))
                        (return nil)))))
             (get-attribute ()
               ;; returns (values name value) or NIL at the end of the tag
               (loop while (and (< pos end) (or (space-p (byte-at pos)) (= (byte-at pos) 47)))
                     do (incf pos))
               (when (or (>= pos end) (= (byte-at pos) 62))
                 (return-from get-attribute nil))
               (let ((name (make-buffer)) (value (make-buffer)))
                 (loop
                   (let ((b (byte-at pos)))
                     (cond ((>= pos end) (return-from get-attribute (values (buffer-string name) "")))
                           ((and (= b 61) (plusp (length name))) (incf pos) (return))
                           ((space-p b)
                            (loop while (and (< pos end) (space-p (byte-at pos))) do (incf pos))
                            (if (= (byte-at pos) 61)
                                (progn (incf pos) (return))
                                (return-from get-attribute (values (buffer-string name) ""))))
                           ((or (= b 47) (= b 62))
                            (return-from get-attribute (values (buffer-string name) "")))
                           (t (buffer-push (code-char (lower b)) name) (incf pos)))))
                 (loop while (and (< pos end) (space-p (byte-at pos))) do (incf pos))
                 (let ((b (byte-at pos)))
                   (cond ((or (= b 34) (= b 39))
                          (incf pos)
                          (loop
                            (cond ((>= pos end) (return))
                                  ((= (byte-at pos) b) (incf pos) (return))
                                  (t (buffer-push (code-char (lower (byte-at pos))) value)
                                     (incf pos)))))
                         ((= b 62))
                         (t
                          (loop
                            (let ((b (byte-at pos)))
                              (cond ((or (>= pos end) (space-p b) (= b 62)) (return))
                                    (t (buffer-push (code-char (lower b)) value) (incf pos))))))))
                 (values (buffer-string name) (buffer-string value)))))
      (loop while (< pos end)
            do (cond
                 ((match "<!--")
                  (let ((close (search-octets #(45 45 62) octets :start (+ pos 2) :end end)))
                    (if close (setf pos (+ close 3)) (return nil))))
                 ((and (match "<meta")
                       (or (space-p (byte-at (+ pos 5))) (= (byte-at (+ pos 5)) 47)))
                  (incf pos 6)
                  (let ((seen '()) (got-pragma nil) (need-pragma :unknown) (charset nil))
                    (loop
                      (multiple-value-bind (name value) (get-attribute)
                        (unless name (return))
                        (unless (member name seen :test #'string=)
                          (push name seen)
                          (cond ((string= name "http-equiv")
                                 (when (string= value "content-type") (setf got-pragma t)))
                                ((string= name "content")
                                 (let ((found (let ((p (search "charset" value)))
                                                (and p (extract-charset value (+ p 7))))))
                                   (when (and found (null charset))
                                     (let ((enc (clairn.encoding:get-encoding found)))
                                       (when enc (setf charset enc need-pragma t))))))
                                ((string= name "charset")
                                 (let ((enc (clairn.encoding:get-encoding value)))
                                   (setf charset enc need-pragma nil)))))))
                    (when (and charset
                               (not (eq need-pragma :unknown))
                               (or (not need-pragma) got-pragma))
                      (when (or (string= charset "UTF-16BE") (string= charset "UTF-16LE"))
                        (setf charset "UTF-8"))
                      (when (string= charset "x-user-defined")
                        (setf charset "windows-1252"))
                      (return charset))))
                 ((and (= (byte-at pos) 60)
                       (let ((b (lower (byte-at (+ pos (if (= (byte-at (1+ pos)) 47) 2 1))))))
                         (<= 97 b 122)))
                  (loop while (and (< pos end)
                                   (not (space-p (byte-at pos))) (/= (byte-at pos) 62))
                        do (incf pos))
                  (loop while (get-attribute)))
                 ((or (match "<!") (match "</") (match "<?"))
                  (let ((close (position 62 octets :start pos :end end)))
                    (if close (setf pos (1+ close)) (return nil))))
                 (t (incf pos)))))))

(defun response-encoding (response &key (default "windows-1252"))
  "The encoding of RESPONSE's body and how it was found
(:bom, :http, :meta or :default)."
  (let ((body (response-body response)))
    (multiple-value-bind (bom length) (clairn.encoding:sniff-bom body)
      (declare (ignore length))
      (cond (bom (values bom :bom))
            (t
             (let ((http (clairn.encoding:get-encoding
                          (content-type-charset (response-header response "content-type")))))
               (cond (http (values http :http))
                     (t
                      (let ((meta (prescan-meta-charset body)))
                        (if meta
                            (values meta :meta)
                            (values default :default)))))))))))

(defun decode-document (response &key (default "windows-1252"))
  "The body of RESPONSE as a string, and the encoding used."
  (let ((body (response-body response)))
    (multiple-value-bind (encoding source) (response-encoding response :default default)
      (let ((start (if (eq source :bom)
                       (nth-value 1 (clairn.encoding:sniff-bom body))
                       0)))
        (values (clairn.encoding:decode body encoding :start start) encoding)))))

(defun fetch-text (url &rest args)
  "Fetch URL; the decoded text, the response and the encoding."
  (let ((response (apply #'fetch url args)))
    (multiple-value-bind (text encoding) (decode-document response)
      (values text response encoding))))
