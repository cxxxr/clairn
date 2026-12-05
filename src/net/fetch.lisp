;;;; Fetching: redirects, cookies, and the decoding of documents to strings.

(defpackage :clairn/net/fetch
  (:use :cl :clairn/util)
  (:import-from :clairn/url
                #:url #:parse-url #:url-string #:copy-url #:url-scheme #:url-username
                #:url-password #:url-host #:url-fragment #:url-path-string #:url-origin
                #:percent-decode #:percent-decode-to-string)
  (:import-from :clairn/net/http
                #:response #:make-response #:response-status #:response-body #:response-url
                #:response-header #:response-headers #:response-headers-all #:response-type
                #:http-error #:http-request #:*body-receiver* #:copy-response)
  (:import-from :clairn/net/profile
                #:profile-changed #:profile-directory #:read-records #:register-profile-part
                #:write-records)
  (:import-from :clairn/net/public-suffix-data #:*public-suffix-rules*)
  (:import-from :clairn/encoding)
  (:import-from :clairn/platform)
  (:export #:fetch #:fetch-text #:decode-document
           #:prescan-meta-charset #:content-type-charset #:content-type-mime
           #:*cookie-jar* #:clear-cookies
           #:response-encoding #:cookie-header-for #:store-cookie
           #:*fetch-hook* #:data-url-response #:request-referrer #:request-headers
           #:cross-site-p #:frame-site-for-cookies #:same-site-p #:registrable-domain
           #:*http-transport* #:clear-preflight-cache #:clear-authentication-entries
           #:cors-unsafe-header-names
           #:register-blob-url #:revoke-blob-url #:blob-url-entry #:blob-url-response
           #:cors-check))
(in-package :clairn/net/fetch)

;;; ---- cookies (RFC 6265 and 6265bis, as Chrome does them)

;;; EXPIRY is the time (Unix seconds) the cookie expires, or NIL for a session
;;; cookie (gone when the browser quits: not saved in the profile).  SAME-SITE
;;; is :strict, :lax or :none.  CREATION orders the cookies of the same path.
(defstruct cookie name value domain host-only path secure
  expiry http-only (same-site :lax) (creation 0))

(defvar *cookie-jar* '())

(defvar *cookie-creation-counter* 0)

(defun clear-cookies () (setf *cookie-jar* '()))

(defun cookie-now ()
  "The time now in Unix seconds."
  (values (floor (clairn/platform:current-time-ms) 1000)))

(defparameter *cookie-max-lifetime* (* 400 24 60 60)
  "The longest a cookie may live (Chrome caps Expires and Max-Age at 400 days).")

(defun cookie-expired-p (cookie now)
  (let ((expiry (cookie-expiry cookie)))
    (and expiry (<= expiry now))))

(defun domain-match-p (host domain)
  (or (string= host domain)
      (and (string-suffix-p domain host)
           (char= (char host (- (length host) (length domain) 1)) #\.))))

(defun ip-address-host-p (host)
  (and (plusp (length host))
       (or (char= (char host 0) #\[)
           (every (lambda (c) (or (ascii-digit-p c) (char= c #\.))) host))))

;;; The registrable domain (eTLD+1) is found by the Public Suffix List
;;; (public-suffix-data.lisp, made by scripts/gen-public-suffixes).

(defvar *public-suffixes* nil
  "Rule string (\"co.jp\", \"*.ck\", \"!www.ck\") -> T, made from
*PUBLIC-SUFFIX-RULES* when first needed.")

(defun public-suffixes ()
  (or *public-suffixes*
      (clairn/platform:with-global-lock
        (or *public-suffixes*
            (let ((table (make-hash-table :test 'equal :size 12000)))
              (dolist (line (split-string *public-suffix-rules* #\Newline))
                (let* ((words (split-string line #\Space))
                       (tld (first words)))
                  (setf (gethash tld table) t)
                  (dolist (rest (rest words))
                    (if (char= (char rest 0) #\!)
                        (setf (gethash (concat "!" (subseq rest 1) "." tld) table) t)
                        (setf (gethash (concat rest "." tld) table) t)))))
              (setf *public-suffixes* table))))))

(defun public-suffix-start (labels)
  "The index in LABELS (of a host name) where its public suffix starts:
the longest rule of the list that matches, an exception rule (!) taking
one label off, a wildcard (*) matching any label; else the last label."
  (let ((table (public-suffixes))
        (n (length labels)))
    (loop for i from 0 below n
          for suffix = (join-strings (nthcdr i labels) ".")
          do (cond ((gethash (concat "!" suffix) table)
                    (return-from public-suffix-start (1+ i)))
                   ((or (gethash suffix table)
                        (and (< (1+ i) n)
                             (gethash (concat "*." (join-strings (nthcdr (1+ i) labels) "."))
                                      table)))
                    (return-from public-suffix-start i))))
    (max 0 (1- n))))

(defun public-suffix-p (domain)
  "Whether the lowercase DOMAIN is a public suffix (com, co.jp, github.io)."
  (zerop (public-suffix-start (split-string domain #\.))))

(defun registrable-domain (host)
  "The registrable domain (eTLD+1) of the lowercase HOST: its public suffix
and the label before it.  HOST itself when it is an IP address or a public
suffix (as Chrome, the site is then the host)."
  (let ((host (string-right-trim "." host)))
    (if (or (ip-address-host-p host) (zerop (length host)))
        host
        (let* ((labels (split-string host #\.))
               (start (public-suffix-start labels)))
          (if (zerop start)
              host
              (join-strings (nthcdr (1- start) labels) "."))))))

(defun secure-scheme-url-p (url)
  (and (member (url-scheme url) '("https" "wss") :test #'string=) t))

(defun same-site-p (a b)
  "Whether the URLs A and B are of the same site (scheme and registrable domain)."
  (and (eq (secure-scheme-url-p a) (secure-scheme-url-p b))
       (string= (registrable-domain (ascii-downcase (or (url-host a) "")))
                (registrable-domain (ascii-downcase (or (url-host b) ""))))))

(defun cross-site-p (url site-for-cookies)
  "Whether a request for URL is cross-site under SITE-FOR-COOKIES: the URL
of the top-level document (NIL for a top-level navigation), or :OPAQUE
when a frame between is of another site (as Chrome: then every request is)."
  (and site-for-cookies
       (or (eq site-for-cookies :opaque)
           (not (same-site-p (as-url url) (as-url site-for-cookies))))))

(defun frame-site-for-cookies (parent-site url)
  "The site for cookies of the document at URL in a frame of a document
whose site for cookies is PARENT-SITE (see CROSS-SITE-P).  A document of
about: or blob: is of its creator's site."
  (let ((url (as-url url)))
    (cond ((or (null parent-site) (eq parent-site :opaque)) parent-site)
          ((or (null url) (member (url-scheme url) '("about" "blob") :test #'string=))
           parent-site)
          ((same-site-p url (as-url parent-site)) parent-site)
          (t :opaque))))

(defun potentially-trustworthy-url-p (url)
  (or (secure-scheme-url-p url)
      (let ((host (url-host url)))   ; (none for data: and the like)
        (and host
             (or (string= host "localhost") (string-suffix-p ".localhost" host)
                 (string= host "127.0.0.1") (string= host "[::1]"))))))

(defun default-cookie-path (url)
  (let* ((path (url-path-string url))
         (slash (position #\/ path :from-end t)))
    (if (or (null slash) (zerop slash)) "/" (subseq path 0 slash))))

(defun cookie-path-match-p (path cookie-path)
  (or (string= path cookie-path)
      (and (string-prefix-p cookie-path path)
           (or (string-suffix-p "/" cookie-path)
               (char= (char path (length cookie-path)) #\/)))))

;;; the cookie date (RFC 6265, 5.1.1)

(defun cookie-delimiter-p (c)
  (let ((code (char-code c)))
    (or (= code 9) (<= 32 code 47) (<= 59 code 64) (<= 91 code 96) (<= 123 code 126))))

(defun leading-digits (token min max)
  "The number of the MIN to MAX digits at the start of TOKEN (anything may
follow them), or NIL."
  (let ((n (or (position-if-not #'ascii-digit-p token) (length token))))
    (and (<= min n max)
         (values (parse-integer token :end n)))))

(defun parse-cookie-time (token)
  "A list of hours, minutes and seconds of a token hh:mm:ss (one or two
digits each; only the seconds may be followed by other characters), or NIL."
  (let ((parts (split-string token #\:)))
    (and (= (length parts) 3)
         (every #'ascii-digit-p (first parts))
         (every #'ascii-digit-p (second parts))
         (let ((numbers (list (leading-digits (first parts) 1 2)
                              (leading-digits (second parts) 1 2)
                              (leading-digits (third parts) 1 2))))
           (and (every #'identity numbers) numbers)))))

(defun days-from-civil (year month day)
  "Days since 1970-01-01 of the proleptic Gregorian date."
  (let* ((y (if (<= month 2) (1- year) year))
         (era (floor y 400))
         (yoe (- y (* era 400)))
         (mp (mod (+ month 9) 12))
         (doy (+ (floor (+ (* 153 mp) 2) 5) (1- day)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defparameter *cookie-months*
  '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec"))

(defun parse-cookie-date (string)
  "The Unix time of a cookie date (the Expires attribute), or NIL."
  (let ((tokens '()) (start nil) (time nil) (day nil) (month nil) (year nil))
    (dotimes (i (1+ (length string)))
      (if (or (= i (length string)) (cookie-delimiter-p (char string i)))
          (when start (push (subseq string start i) tokens) (setf start nil))
          (unless start (setf start i))))
    (dolist (token (nreverse tokens))
      (let ((month-index (and (>= (length token) 3)
                              (position (ascii-downcase (subseq token 0 3)) *cookie-months*
                                        :test #'string=))))
        (cond ((and (null time) (parse-cookie-time token))
               (setf time (parse-cookie-time token)))
              ((and (null day) (leading-digits token 1 2))
               (setf day (leading-digits token 1 2)))
              ((and (null month) month-index)
               (setf month (1+ month-index)))
              ((and (null year) (leading-digits token 2 4))
               (setf year (leading-digits token 2 4))))))
    (when year
      (cond ((<= 70 year 99) (incf year 1900))
            ((<= 0 year 69) (incf year 2000))))
    (and time day month year
         (<= 1 day 31) (>= year 1601)
         (destructuring-bind (hour minute second) time
           (and (<= hour 23) (<= minute 59) (<= second 59)
                (+ (* (days-from-civil year month day) 86400)
                   (* hour 3600) (* minute 60) second))))))

;;; storing and sending

(defun parse-set-cookie (url header now)
  "The cookie of a Set-Cookie HEADER received from URL, or NIL when the
header is to be ignored (the checks that do not need the jar).  The second
value is the SameSite attribute as given (NIL when absent or unknown)."
  (let* ((parts (split-string header #\;))
         (pair (first parts))
         (eq (position #\= pair))
         (host (ascii-downcase (or (url-host url) "")))
         (cookie (make-cookie :name (strip-ascii-whitespace (if eq (subseq pair 0 eq) ""))
                              :value (strip-ascii-whitespace (if eq (subseq pair (1+ eq)) pair))
                              :domain host :host-only t
                              :path (default-cookie-path url)))
         (max-age nil) (expires nil) (same-site nil))
    (when (or (zerop (length host))
              (and (zerop (length (cookie-name cookie))) (zerop (length (cookie-value cookie)))))
      (return-from parse-set-cookie nil))
    (dolist (attribute (rest parts))
      (let* ((eq (position #\= attribute))
             (name (ascii-downcase (strip-ascii-whitespace (subseq attribute 0 eq))))
             (value (if eq (strip-ascii-whitespace (subseq attribute (1+ eq))) "")))
        (cond ((string= name "domain")
               (let ((domain (ascii-downcase (string-left-trim "." value))))
                 (when (plusp (length domain))
                   (cond ((not (domain-match-p host domain))
                          (return-from parse-set-cookie nil))
                         ((string= domain host)
                          (unless (ip-address-host-p host)
                            (setf (cookie-host-only cookie) nil)))
                         ;; (an IP address, or a public suffix: co.jp, github.io)
                         ((or (ip-address-host-p host) (public-suffix-p domain))
                          (return-from parse-set-cookie nil))
                         (t (setf (cookie-domain cookie) domain
                                  (cookie-host-only cookie) nil))))))
              ((string= name "path")
               (setf (cookie-path cookie)
                     (if (string-prefix-p "/" value) value (default-cookie-path url))))
              ((string= name "secure") (setf (cookie-secure cookie) t))
              ((string= name "httponly") (setf (cookie-http-only cookie) t))
              ((string= name "samesite")
               (let ((v (ascii-downcase value)))
                 (setf same-site (cond ((string= v "strict") :strict)
                                       ((string= v "lax") :lax)
                                       ((string= v "none") :none)))))
              ((string= name "max-age")
               (let ((digits (if (string-prefix-p "-" value) (subseq value 1) value)))
                 (when (and (plusp (length digits)) (every #'ascii-digit-p digits))
                   (setf max-age (parse-integer value)))))
              ((string= name "expires")
               (let ((time (parse-cookie-date value)))
                 (when time (setf expires time)))))))
    ;; Max-Age wins over Expires; both are capped at 400 days
    (setf (cookie-expiry cookie)
          (cond (max-age (if (<= max-age 0) 0 (+ now (min max-age *cookie-max-lifetime*))))
                (expires (min expires (+ now *cookie-max-lifetime*))))
          (cookie-same-site cookie) (or same-site :lax))
    (let ((name (cookie-name cookie)))
      (unless (or
               ;; Secure only from a secure origin
               (and (cookie-secure cookie) (not (potentially-trustworthy-url-p url)))
               ;; SameSite=None needs Secure (Chrome)
               (and (eq same-site :none) (not (cookie-secure cookie)))
               (and (string-prefix-p "__Secure-" name) (not (cookie-secure cookie)))
               (and (string-prefix-p "__Host-" name)
                    (not (and (cookie-secure cookie) (cookie-host-only cookie)
                              (string= (cookie-path cookie) "/")))))
        (values cookie same-site)))))

(defun store-cookie (url header &key from-script site-for-cookies)
  "Record the cookie of a Set-Cookie HEADER received from URL.  FROM-SCRIPT
is true for document.cookie (HttpOnly cookies cannot be set or replaced).
SITE-FOR-COOKIES is the URL of the top-level document of a subresource
request, or NIL for a top-level navigation."
  (ensure-cookies-loaded)
  (let* ((now (cookie-now))
         (cookie (parse-set-cookie url header now)))
    (when (or (null cookie)
              (and from-script (cookie-http-only cookie))
              ;; a cross-site response sets only SameSite=None cookies
              (and (cross-site-p url site-for-cookies)
                   (not (eq (cookie-same-site cookie) :none))))
      (return-from store-cookie nil))
    (clairn/platform:with-global-lock
      (let ((old (find-if (lambda (c) (cookie-key-equal c cookie)) *cookie-jar*)))
        (unless (or
                 ;; a script does not replace an HttpOnly cookie
                 (and old from-script (cookie-http-only old))
                 ;; an insecure origin leaves alone the Secure cookies of the
                 ;; same name whose domain and path match
                 (and (not (potentially-trustworthy-url-p url))
                      (find-if (lambda (c)
                                 (and (cookie-secure c)
                                      (string= (cookie-name c) (cookie-name cookie))
                                      (or (domain-match-p (cookie-domain c) (cookie-domain cookie))
                                          (domain-match-p (cookie-domain cookie) (cookie-domain c)))
                                      (cookie-path-match-p (cookie-path cookie) (cookie-path c))))
                               *cookie-jar*)))
          (setf (cookie-creation cookie)
                (if old (cookie-creation old) (incf *cookie-creation-counter*)))
          (setf *cookie-jar*
                (remove-if (lambda (c) (or (cookie-key-equal c cookie) (cookie-expired-p c now)))
                           *cookie-jar*))
          (unless (cookie-expired-p cookie now) (push cookie *cookie-jar*))
          ;; (session cookies are not saved, but one may replace a saved one)
          (when (or old (cookie-expiry cookie))
            (profile-changed "cookies"))
          t)))))

(defun cookie-header-for (url &key from-script site-for-cookies context)
  "The value of the Cookie header for a request to URL, or NIL.  FROM-SCRIPT
leaves out HttpOnly cookies (document.cookie).  SITE-FOR-COOKIES is the URL of
the top-level document of a subresource request (see CROSS-SITE-P): when it is
of another site, only SameSite=None cookies are sent.  CONTEXT, when given,
says which are sent instead: :same-site (all), :lax (a top-level navigation by
GET from another site: not Strict ones) or :cross-site (only None)."
  (ensure-cookies-loaded)
  (let ((host (ascii-downcase (or (url-host url) "")))
        (path (let ((p (url-path-string url))) (if (zerop (length p)) "/" p)))
        (secure (potentially-trustworthy-url-p url))
        (context (or context (if (cross-site-p url site-for-cookies) :cross-site :same-site)))
        (now (cookie-now))
        (matches '()))
    (dolist (c (clairn/platform:with-global-lock (copy-list *cookie-jar*)))
      (when (and (if (cookie-host-only c)
                     (string= host (cookie-domain c))
                     (domain-match-p host (cookie-domain c)))
                 (cookie-path-match-p path (cookie-path c))
                 (or secure (not (cookie-secure c)))
                 (not (cookie-expired-p c now))
                 (not (and from-script (cookie-http-only c)))
                 (case context
                   (:cross-site (eq (cookie-same-site c) :none))
                   (:lax (not (eq (cookie-same-site c) :strict)))
                   (t t)))
        (push c matches)))
    ;; longer paths first, then the older first (RFC 6265, 5.4)
    (setf matches (sort matches (lambda (a b)
                                  (let ((la (length (cookie-path a))) (lb (length (cookie-path b))))
                                    (or (> la lb)
                                        (and (= la lb) (< (cookie-creation a) (cookie-creation b))))))))
    (and matches
         (join-strings (mapcar (lambda (c)
                                 (if (zerop (length (cookie-name c)))
                                     (cookie-value c)
                                     (concat (cookie-name c) "=" (cookie-value c))))
                               matches)
                       "; "))))

;;; ---- cookies in the profile (see profile.lisp)

(defparameter *cookies-header* "clairn-cookies 1")

(defvar *cookies-loaded-from* nil
  "The profile directory whose cookies are in the jar.")

(defun cookie-key-equal (a b)
  (and (string= (cookie-name a) (cookie-name b))
       (string= (cookie-domain a) (cookie-domain b))
       (string= (cookie-path a) (cookie-path b))))

(defun same-site-name (same-site)
  (case same-site (:strict "strict") (:none "none") (t "lax")))

(defun ensure-cookies-loaded ()
  "Add the cookies of the profile to the jar the first time it is used
(those set since the browser started stay)."
  (let ((dir (profile-directory)))
    (when (and dir (not (equal dir *cookies-loaded-from*)))
      (let ((records (handler-case (read-records (concat dir "cookies") *cookies-header*)
                       (error () nil)))
            (now (cookie-now)))
        (clairn/platform:with-global-lock
          (unless (equal dir *cookies-loaded-from*)
            (setf *cookies-loaded-from* dir)
            (dolist (record records)
              ;; name value domain host-only path secure, then expiry http-only
              ;; same-site (fields added later are ignored by older readers).
              ;; A record without an expiry (written before it was kept) is
              ;; read as a session cookie.
              (when (>= (length record) 6)
                (destructuring-bind (name value domain host-only path secure
                                     &optional expiry http-only same-site &rest more)
                    record
                  (declare (ignore more))
                  (let ((cookie (make-cookie
                                 :name name :value value :domain domain
                                 :host-only (string= host-only "1")
                                 :path path :secure (string= secure "1")
                                 :expiry (and expiry (parse-integer expiry :junk-allowed t))
                                 :http-only (equal http-only "1")
                                 :same-site (cond ((equal same-site "strict") :strict)
                                                  ((equal same-site "none") :none)
                                                  (t :lax))
                                 :creation (incf *cookie-creation-counter*))))
                    (unless (or (cookie-expired-p cookie now)
                                (find-if (lambda (c) (cookie-key-equal c cookie)) *cookie-jar*))
                      (setf *cookie-jar* (append *cookie-jar* (list cookie))))))))))))))

(defun save-cookies (dir)
  "Write the persistent cookies (those whose expiry is still to come;
session cookies are not kept)."
  (let ((now (cookie-now)))
    (write-records (concat dir "cookies") *cookies-header*
                   (mapcar (lambda (c)
                             (list (cookie-name c) (cookie-value c) (cookie-domain c)
                                   (if (cookie-host-only c) "1" "0")
                                   (cookie-path c) (if (cookie-secure c) "1" "0")
                                   (princ-to-string (cookie-expiry c))
                                   (if (cookie-http-only c) "1" "0")
                                   (same-site-name (cookie-same-site c))))
                           ;; (the oldest first, so that loading keeps the order)
                           (sort (remove-if (lambda (c)
                                              (or (null (cookie-expiry c))
                                                  (cookie-expired-p c now)))
                                            (clairn/platform:with-global-lock
                                              (copy-list *cookie-jar*)))
                                 #'< :key #'cookie-creation)))))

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

;;; ---- blob: URLs (File API, the blob URL store)
;;;
;;; URL.createObjectURL registers its Blob here, so that every fetch of the
;;; URL (a navigation, an iframe, fetch() of another window) finds it.  The
;;; origin of a blob: URL is in its path (clairn/url:url-origin), that of
;;; the document that made it.

(defvar *blob-url-store* (make-hash-table :test 'equal)
  "The blob URL store: the URL (a string, without fragment) -> (TYPE . BYTES).")

(defun blob-url-key (url)
  (if (stringp url)
      (let ((hash (position #\# url))) (if hash (subseq url 0 hash) url))
      (url-string url :fragment nil)))

(defun register-blob-url (url type bytes)
  "Add URL (a string) to the blob URL store: a Blob of the MIME type TYPE
whose data are BYTES (octets)."
  (clairn/platform:with-global-lock
    (setf (gethash (blob-url-key url) *blob-url-store*) (cons type bytes)))
  url)

(defun revoke-blob-url (url)
  "Remove URL from the blob URL store."
  (clairn/platform:with-global-lock
    (remhash (blob-url-key url) *blob-url-store*)))

(defun blob-url-entry (url)
  "The type and the bytes of the Blob of the blob: URL (a string or URL; its
fragment does not count), or NIL when the store does not have it."
  (let ((entry (clairn/platform:with-global-lock
                 (gethash (blob-url-key url) *blob-url-store*))))
    (and entry (values (car entry) (cdr entry)))))

(defun blob-url-response (url method)
  "The response of the blob: URL (Fetch, scheme fetch): a network error
when METHOD is not GET or the store does not have the URL."
  (multiple-value-bind (type bytes) (blob-url-entry url)
    (unless (and bytes (string= method "GET"))
      (http-error "no Blob for ~A" (url-string url)))
    (make-response :status 200 :reason "OK" :url url :body bytes
                   :headers (list (cons "content-type" type)
                                  (cons "content-length"
                                        (princ-to-string (length bytes)))))))

;;; ---- fetch

(defvar *fetch-hook* nil
  "When true, a function called with the URL string of each request (for logs).")

(defun as-url (url)
  (if (stringp url) (parse-url url) url))

(defun request-referrer (from to &optional policy)
  "The Referer header of a request for the URL TO from a document (or style
sheet) at the URL FROM, under the Referrer Policy POLICY (a string; NIL or
\"\" for the default, strict-origin-when-cross-origin: the whole URL to the
same origin, the origin to another, nothing from https to http).  NIL when
none is sent."
  (let* ((from (and from (as-url from)))
         (to (as-url to))
         (scheme (and from (url-scheme from))))
    (if (not (member scheme '("http" "https") :test #'string=))
        nil
        (let ((same (string= (url-origin from) (url-origin to)))
              (downgrade (and (potentially-trustworthy-url-p from)
                              (not (potentially-trustworthy-url-p to))))
              (full (let ((url (copy-url from)))
                      (setf (url-username url) "" (url-password url) "")
                      (url-string url :fragment nil)))
              (origin (concat (url-origin from) "/"))
              (policy (if (or (null policy) (string= policy ""))
                          "strict-origin-when-cross-origin"
                          policy)))
          (cond ((string= policy "no-referrer") nil)
                ((string= policy "unsafe-url") full)
                ((string= policy "origin") origin)
                ((string= policy "same-origin") (and same full))
                ((string= policy "origin-when-cross-origin") (if same full origin))
                ((string= policy "strict-origin") (and (not downgrade) origin))
                ((string= policy "no-referrer-when-downgrade") (and (not downgrade) full))
                (downgrade nil)
                (same full)
                (t origin))))))

(defparameter *accept-headers*
  ;; as Chrome (AVIF left out: it is not decoded)
  '((:document . "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8")
    (:iframe . "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8")
    (:image . "image/webp,image/apng,image/svg+xml,image/*,*/*;q=0.8")
    (:style . "text/css,*/*;q=0.1"))
  "The Accept header of a request for each destination; */* for the others
(scripts, fonts, fetch() and XMLHttpRequest).")

(defun request-headers (url &key (method "GET") headers referrer (destination :document)
                                tainted-origin (referer-from referrer) origin
                                (cors (eq destination :empty)) referrer-policy)
  "The headers of a request for URL: HEADERS, then Accept (unless HEADERS
have one), Referer and Origin.  REFERRER is the URL of the document that
makes the request (NIL for one that the user typed).  DESTINATION is
:document, :iframe, :image, :style, :script, :font or :empty (fetch() and
XMLHttpRequest, which are CORS requests: Origin goes to another origin).
TAINTED-ORIGIN: the request was redirected from another origin than the
document's (Fetch: a redirect-tainted origin), so an Origin sent is null.
REFERER-FROM: the URL that Referer is made from, when it is not REFERRER
(after redirects: the Referer of the request before), or :NONE.  ORIGIN:
the serialized origin of the client when it is not that of REFERRER
(\"null\" is sent then).  CORS: the request is in the cors mode (Origin goes
to another origin even by GET); by default, one for :empty.
REFERRER-POLICY: the Referrer Policy of the request (NIL: the default)."
  (let* ((url (as-url url))
         (client (and referrer (as-url referrer)))
         (client-origin (or origin (and client (url-origin client))))
         (referer (and referer-from (not (eq referer-from :none))
                       (request-referrer referer-from url referrer-policy)))
         (origin
           (and client-origin (or origin (string/= client-origin "null"))
                (cond ((and cors
                            (or tainted-origin (string/= client-origin (url-origin url))))
                       client-origin)
                      ((member method '("GET" "HEAD") :test #'string=) nil)
                      ;; (Fetch) a request that is neither GET nor HEAD: its
                      ;; origin, "null" where the policy sends no referrer
                      ((eq destination :empty) client-origin)
                      ((and client (member (url-scheme client) '("http" "https")
                                           :test #'string=)
                            (null (request-referrer client url referrer-policy)))
                       "null")
                      (t client-origin)))))
    (when (and origin tainted-origin) (setf origin "null"))
    (append headers
            (and (not (assoc "Accept" headers :test #'ascii-equal))
                 (list (cons "Accept" (or (cdr (assoc destination *accept-headers*)) "*/*"))))
            (and referer (list (cons "Referer" referer)))
            (and origin (list (cons "Origin" origin))))))

(defvar *http-transport* nil
  "When true, a function that FETCH calls in place of HTTP-REQUEST (with the
same arguments) to get the response of each request: tests answer with it.")

(defun navigation-cookie-context (url method initiator)
  "Which SameSite cookies go with a top-level navigation to URL (see
COOKIE-HEADER-FOR) that the document at INITIATOR starts (NIL: the user)."
  (cond ((or (null initiator) (same-site-p url (as-url initiator))) :same-site)
        ((member method '("GET" "HEAD") :test #'string=) :lax)
        (t :cross-site)))

;;; ---- CORS (Fetch Standard)
;;;
;;; A request of fetch() or XMLHttpRequest has a mode, a credentials mode
;;; and a redirect mode (FETCH's :MODE, :CREDENTIALS, :REDIRECT).  Its
;;; response tainting starts "basic" and becomes "cors" (no-cors: "opaque")
;;; when the request goes to another origin than the client's: then the
;;; responses must pass the CORS check, and a request that is not simple
;;; is preceded by a preflight (OPTIONS).

(defparameter +cors-safelisted-methods+ '("GET" "HEAD" "POST"))

(defparameter +cors-safelisted-response-headers+
  '("cache-control" "content-language" "content-length" "content-type" "expires"
    "last-modified" "pragma"))

(defun cors-unsafe-char-p (c)
  "A CORS-unsafe request-header byte."
  (let ((code (char-code c)))
    (or (and (< code #x20) (/= code 9)) (= code #x7f)
        (find c "\"():<>?@[\\]{}"))))

(defun simple-range-p (value)
  "Fetch: a simple range header value, bytes=START-[END]."
  (and (string-prefix-p "bytes=" value)
       (let* ((rest (subseq value 6))
              (dash (position #\- rest))
              (start (and dash (subseq rest 0 dash)))
              (end (and dash (subseq rest (1+ dash)))))
         (and dash (plusp (length start))
              (every #'ascii-digit-p start) (every #'ascii-digit-p end)
              (or (zerop (length end))
                  (<= (parse-integer start) (parse-integer end)))))))

(defun cors-safelisted-request-header-p (name value)
  (let ((name (ascii-downcase name)))
    (and (<= (length value) 128)
         (cond ((string= name "accept") (notany #'cors-unsafe-char-p value))
               ((or (string= name "accept-language") (string= name "content-language"))
                (every (lambda (c) (or (ascii-alphanumeric-p c) (find c " *,-.;="))) value))
               ((string= name "content-type")
                (and (notany #'cors-unsafe-char-p value)
                     (member (content-type-mime value)
                             '("application/x-www-form-urlencoded" "multipart/form-data"
                               "text/plain")
                             :test #'string=)
                     t))
               ((string= name "range") (simple-range-p value))
               (t nil)))))

(defun cors-unsafe-header-names (headers)
  "Fetch: the CORS-unsafe request-header names of HEADERS (an alist),
lowercase, sorted and without duplicates."
  (let ((unsafe '()) (safelisted '()) (size 0))
    (loop for (name . value) in headers
          do (if (cors-safelisted-request-header-p name value)
                 (progn (push (ascii-downcase name) safelisted)
                        (incf size (length value)))
                 (push (ascii-downcase name) unsafe)))
    (when (> size 1024) (setf unsafe (append safelisted unsafe)))
    (sort (remove-duplicates unsafe :test #'string=) #'string<)))

(defun header-values (response name)
  "The values of the headers NAME of RESPONSE combined (\", \"), or NIL."
  (let ((values (response-headers-all response name)))
    (and values (format nil "~{~A~^, ~}" values))))

(defun cors-check (response origin include)
  "Fetch: the CORS check of RESPONSE for a request from ORIGIN (serialized)
that includes credentials when INCLUDE."
  (let ((allow (header-values response "access-control-allow-origin")))
    (and allow
         (or (and (string= allow "*") (not include))
             (and (string= allow origin)
                  (or (not include)
                      (equal (header-values response "access-control-allow-credentials")
                             "true")))))))

(defun header-list-values (response name)
  "The comma-separated values of the headers NAME, trimmed (empty ones left
out), or :FAIL when one is not a token."
  (let ((value (header-values response name)))
    (if (null value)
        '()
        (let ((items (loop for part in (split-string value #\,)
                           for item = (strip-ascii-whitespace part)
                           when (plusp (length item)) collect item)))
          (if (every (lambda (item)
                       (every (lambda (c) (or (ascii-alphanumeric-p c) (find c "!#$%&'*+-.^_`|~")))
                              item))
                     items)
              items
              :fail)))))

;;; The CORS-preflight cache: entries (origin url include kind name expiry),
;;; KIND :method or :header, EXPIRY in the milliseconds of CURRENT-TIME-MS.
(defvar *preflight-cache* '())

(defun clear-preflight-cache () (setf *preflight-cache* '()))

(defun preflight-cache-match-p (origin url include kind name)
  (let ((now (clairn/platform:current-time-ms)))
    (setf *preflight-cache* (delete-if (lambda (e) (<= (sixth e) now)) *preflight-cache*))
    (some (lambda (e)
            (destructuring-bind (o u i k n x) e
              (declare (ignore x))
              (and (string= o origin) (string= u url) (eq k kind) (eq i include)
                   (or (if (eq kind :method) (string= n name) (ascii-equal n name))
                       (and (string= n "*") (not include)
                            (not (and (eq kind :header) (ascii-equal name "authorization"))))))))
          *preflight-cache*)))

(defun preflight-cache-add (origin url include kind name max-age)
  (setf *preflight-cache*
        (cons (list origin url include kind name
                    (+ (clairn/platform:current-time-ms) (* 1000 max-age)))
              (delete-if (lambda (e)
                           (and (string= (first e) origin) (string= (second e) url)
                                (eq (third e) include) (eq (fourth e) kind)
                                (string= (fifth e) name)))
                         *preflight-cache*))))

;;; The authentication entries (Fetch): the Authorization that a URL with
;;; credentials (XMLHttpRequest's open() with a user and password) earned
;;; after a 401, kept as (origin directory authorization) and sent with the
;;; requests that include credentials to that directory and deeper (RFC 7617
;;; 2.2).  For this session only: never saved in the profile.
(defvar *authentication-entries* '())

(defun clear-authentication-entries () (setf *authentication-entries* '()))

(defun url-directory (url)
  "The path of URL up to its last slash."
  (let ((path (url-path-string url)))
    (subseq path 0 (1+ (or (position #\/ path :from-end t) -1)))))

(defun authentication-entry (url)
  "The Authorization value of the authentication entry for URL, or NIL."
  (let ((origin (url-origin url))
        (path (url-path-string url)))
    (third (find-if (lambda (e)
                      (and (string= (first e) origin)
                           (<= (length (second e)) (length path))
                           (string= (second e) path :end2 (length (second e)))))
                    *authentication-entries*))))

(defun add-authentication-entry (url authorization)
  (let ((origin (url-origin url))
        (directory (url-directory url)))
    (setf *authentication-entries*
          (cons (list origin directory authorization)
                (remove-if (lambda (e) (and (string= (first e) origin)
                                            (string= (second e) directory)))
                           *authentication-entries*)))))

(defun base64-encode (octets)
  "The base64 string of OCTETS."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (n (length octets)))
    (with-output-to-string (out)
      (loop for i from 0 below n by 3
            for b0 = (aref octets i)
            for b1 = (if (< (+ i 1) n) (aref octets (+ i 1)) 0)
            for b2 = (if (< (+ i 2) n) (aref octets (+ i 2)) 0)
            for bits = (logior (ash b0 16) (ash b1 8) b2)
            do (loop for k from 0 below 4
                     do (write-char (if (<= k (min 3 (1+ (- n i 1))))
                                        (char alphabet (ldb (byte 6 (- 18 (* 6 k))) bits))
                                        #\=)
                                    out))))))

(defun url-credentials-p (url)
  (or (plusp (length (url-username url))) (plusp (length (url-password url)))))

(defun url-basic-authorization (url)
  "The Basic Authorization of the user name and password of URL."
  (concat "Basic "
          (base64-encode (concatenate '(vector (unsigned-byte 8))
                                      (percent-decode (url-username url))
                                      (vector 58)
                                      (percent-decode (url-password url))))))

(defun basic-challenge-p (response)
  "RESPONSE (a 401) asks for Basic authentication."
  (some (lambda (value)
          (search "basic" (ascii-downcase value)))
        (response-headers-all response "www-authenticate")))

(defun normalized-method= (allowed method)
  "ALLOWED (of Access-Control-Allow-Methods) names METHOD: the methods that
Fetch normalizes compare without case."
  (if (member method '("DELETE" "GET" "HEAD" "OPTIONS" "POST" "PUT") :test #'string=)
      (ascii-equal allowed method)
      (string= allowed method)))

(defun cors-preflight (url method headers origin include referrer referer-from force
                      &optional referrer-policy)
  "Fetch: the CORS-preflight fetch for a request of METHOD with the author
HEADERS to URL from ORIGIN, unless the preflight cache answers for it.
INCLUDE: the request includes credentials.  FORCE: one is sent even for a
simple request (XMLHttpRequest with upload listeners).  Signals an
HTTP-ERROR when the preflight fails."
  (let* ((names (cors-unsafe-header-names headers))
         (key (url-string url))
         (method-needed (and (or force (not (member method +cors-safelisted-methods+
                                                    :test #'string=)))
                             (not (preflight-cache-match-p origin key include :method method))))
         (names-needed (remove-if (lambda (name)
                                    (preflight-cache-match-p origin key include :header name))
                                  names)))
    (when (or method-needed names-needed)
      (let* ((request-headers
               (append (list (cons "Accept" "*/*")
                             (cons "Access-Control-Request-Method" method))
                       (and names (list (cons "Access-Control-Request-Headers"
                                              (format nil "~{~A~^,~}" names))))
                       (remove "Accept"
                               (request-headers url :method "OPTIONS" :referrer referrer
                                                    :referer-from referer-from :origin origin
                                                    :referrer-policy referrer-policy
                                                    :destination :empty :cors t)
                               :key #'car :test #'ascii-equal)))
             (response (progn
                         (when *fetch-hook* (funcall *fetch-hook* (url-string url)))
                         (funcall (or *http-transport* #'http-request)
                                  url :method "OPTIONS" :headers request-headers :body nil)))
             (status (response-status response)))
        (unless (and (cors-check response origin include) (<= 200 status 299))
          (http-error "CORS preflight for ~A failed" (url-string url)))
        (let ((methods (header-list-values response "access-control-allow-methods"))
              (allowed (header-list-values response "access-control-allow-headers")))
          (when (or (eq methods :fail) (eq allowed :fail))
            (http-error "CORS preflight for ~A: bad header" (url-string url)))
          (when (and (null methods) force) (setf methods (list method)))
          (unless (or (member method +cors-safelisted-methods+ :test #'string=)
                      (some (lambda (m) (normalized-method= m method)) methods)
                      (and (member "*" methods :test #'string=) (not include)))
            (http-error "CORS preflight for ~A: method ~A is not allowed" (url-string url) method))
          (dolist (name names)
            (unless (or (member name allowed :test #'ascii-equal)
                        (and (member "*" allowed :test #'string=) (not include)
                             (string/= name "authorization")))
              (http-error "CORS preflight for ~A: header ~A is not allowed" (url-string url) name)))
          (let* ((age (header-values response "access-control-max-age"))
                 (max-age (if (and age (plusp (length age)) (every #'ascii-digit-p age))
                              (min (parse-integer age) 7200)
                              5)))
            (dolist (m methods)
              (preflight-cache-add origin key include :method
                                   (if (normalized-method= m method) method m) max-age))
            (dolist (name allowed)
              (preflight-cache-add origin key include :header (ascii-downcase name) max-age))))))))

(defun cors-filter-headers (response include)
  "The headers of the CORS filtered response of RESPONSE: the safelisted
ones and those of Access-Control-Expose-Headers (all of them for *, unless
the request includes credentials)."
  (let* ((exposed (header-list-values response "access-control-expose-headers"))
         (exposed (if (eq exposed :fail) '() exposed))
         (all (and (member "*" exposed :test #'string=) (not include))))
    (remove-if-not (lambda (header)
                     (let ((name (car header)))
                       (and (not (member name '("set-cookie" "set-cookie2") :test #'ascii-equal))
                            (or all
                                (member name +cors-safelisted-response-headers+
                                        :test #'ascii-equal)
                                (member name exposed :test #'ascii-equal)))))
                   (response-headers response))))

(defun filtered-response (response tainting include)
  "RESPONSE as the filtered response of the response TAINTING (:basic, :cors
or :opaque; INCLUDE: the request included credentials)."
  (ecase tainting
    (:basic (setf (response-headers response)
                  (remove-if (lambda (h) (member (car h) '("set-cookie" "set-cookie2")
                                                 :test #'ascii-equal))
                             (response-headers response))
                  (response-type response) "basic"))
    (:cors (setf (response-headers response) (cors-filter-headers response include)
                 (response-type response) "cors"))
    (:opaque (setf (response-type response) "opaque")))
  response)

(defun http-url-p (url)
  (and (member (url-scheme url) '("http" "https") :test #'string=) t))

;;; ---- Fetch Metadata (Sec-Fetch-Dest, -Mode, -Site and -User)
;;;
;;; Each request to a potentially trustworthy URL says what it is for (its
;;; destination), its mode, how its client's origin is related to the URLs
;;; it went through (the widest at each redirect) and, for a navigation
;;; that the user started, so.  A caller that knows more than FETCH (a
;;; navigation followed redirect by redirect, or a service worker that
;;; passes a navigation on) gives these headers itself: FETCH takes them as
;;; what the request had so far.  An Origin of "null" given so says that
;;; the origin of the request was tainted by an earlier redirect.

(defparameter +fetch-metadata-names+
  '("Sec-Fetch-Dest" "Sec-Fetch-Mode" "Sec-Fetch-Site" "Sec-Fetch-User"))

(defun request-hint-p (header)
  "Whether HEADER is one that a caller gives FETCH as what the request had
so far (Fetch Metadata, or an Origin)."
  (or (member (car header) +fetch-metadata-names+ :test #'ascii-equal)
      (ascii-equal (car header) "Origin")))

(defun destination-name (destination)
  "The Sec-Fetch-Dest of DESTINATION (a keyword of REQUEST-HEADERS, or a string)."
  (cond ((or (null destination) (eq destination :empty)) "empty")
        ((stringp destination) (if (string= destination "") "empty" destination))
        (t (ascii-downcase (symbol-name destination)))))

(defun default-fetch-mode (mode destination)
  "The Sec-Fetch-Mode of a request of MODE (a keyword or NIL) for DESTINATION."
  (cond (mode (ascii-downcase (symbol-name mode)))
        ((member destination '(:document :iframe)) "navigate")
        ((member destination '(:empty :font)) "cors")
        (t "no-cors")))

(defun request-site (origin url)
  "The Sec-Fetch-Site of a request for URL of a client of ORIGIN (serialized)."
  (let ((from (and origin (string/= origin "null") (parse-url origin))))
    (cond ((null from) "cross-site")
          ((string= origin (url-origin url)) "same-origin")
          ((same-site-p from url) "same-site")
          (t "cross-site"))))

(defun wider-site (a b)
  "The wider of the Sec-Fetch-Site values A and B (NIL: none known)."
  (let ((order '("same-origin" "same-site" "cross-site")))
    (cond ((null a) b)
          ((null b) a)
          ((> (or (position a order :test #'string=) 0)
              (or (position b order :test #'string=) 0))
           a)
          (t b))))

;;; ---- fetch, following redirects

(defun fetch-metadata-headers (dest mode site user)
  "The Fetch Metadata headers of a request for DEST in MODE, SITE as
REQUEST-SITE (\"none\": a navigation that the user started) and USER
(the Sec-Fetch-User given, NIL for none)."
  (append (list (cons "Sec-Fetch-Dest" dest) (cons "Sec-Fetch-Mode" mode)
                (cons "Sec-Fetch-Site" site))
          (cond (user (list (cons "Sec-Fetch-User" user)))
                ((and (string= site "none") (string= mode "navigate")
                      (string= dest "document"))
                 (list (cons "Sec-Fetch-User" "?1"))))))

(defun fetch (url &key (method "GET") headers body (max-redirects 20) referrer
                        site-for-cookies initiator (destination :document)
                        mode (credentials :same-origin) (redirect :follow) origin
                        force-preflight referrer-policy (referer-from :client))
  "Fetch URL (a string or URL), following redirects.  The final RESPONSE.
REFERRER (a URL or string) is the document that makes the request, and
DESTINATION what it is for (see REQUEST-HEADERS): they give Referer, Origin
and Accept.  SITE-FOR-COOKIES is the URL of the top-level document of a
subresource request (SameSite cookies are not sent to another site; see
CROSS-SITE-P), or NIL for a top-level navigation.  INITIATOR is the URL of
the document that starts a top-level navigation (NIL for the user): from
another site, the Strict cookies are not sent (nor the Lax ones but by GET).
MODE (:cors, :no-cors or :same-origin; NIL: a request without CORS) with
ORIGIN (the serialized origin of the client) makes a request of fetch() or
XMLHttpRequest: CREDENTIALS (:omit, :same-origin or :include) says when
cookies are sent and stored, REDIRECT (:follow, :error or :manual) what a
redirect does, and FORCE-PREFLIGHT sends a preflight even for a simple
request.  REFERRER-POLICY: the Referrer Policy of the request (NIL: the
default); REFERER-FROM: the referrer of the request when it is not
REFERRER (a URL, or :NONE for no Referer; :CLIENT: REFERRER).  Its response has a RESPONSE-TYPE and the headers of the filtered
response.  A network error signals an HTTP-ERROR."
  ;; (*BODY-RECEIVER*: the body of the final response may come a part at a
  ;; time; not those of redirects, of preflights ... FETCH-1)
  (clairn/stages:with-stage (:fetch)
    (fetch-1 url method
             (if (or (null mode) (assoc "Sec-Fetch-Mode" headers :test #'ascii-equal))
                 headers
                 (cons (cons "Sec-Fetch-Mode" (default-fetch-mode mode destination)) headers))
             body max-redirects referrer site-for-cookies initiator
             destination (and origin mode) credentials redirect origin force-preflight
             referrer-policy referer-from)))

(defun fetch-1 (url method headers body max-redirects referrer site-for-cookies initiator
                destination &optional mode (credentials :same-origin) (redirect :follow)
                              origin force-preflight referrer-policy (first-referer :client))
  (let* ((url (if (stringp url)
                  (or (parse-url url) (http-error "invalid URL ~S" url))
                  url))
         (referrer (and referrer (as-url referrer)))
         ;; (an Origin that the caller gives: the origin of the request,
         ;; "null" when tainted)
         (given-origin (let ((o (cdr (assoc "Origin" headers :test #'ascii-equal))))
                         (and o (string/= o "null") o)))
         (client-origin (or given-origin origin (and referrer (url-origin referrer))))
         ;; (Fetch) the referrer of the request: at each redirect, what the
         ;; Referer of the request before was (an origin stays an origin)
         (referer-from (cond ((eq first-referer :client) referrer)
                             ((eq first-referer :none) :none)
                             (t (as-url first-referer))))
         (hint (lambda (name) (cdr (assoc name headers :test #'ascii-equal))))
         (fetch-dest (or (funcall hint "Sec-Fetch-Dest") (destination-name destination)))
         (fetch-mode (or (funcall hint "Sec-Fetch-Mode") (default-fetch-mode nil destination)))
         (fetch-site (funcall hint "Sec-Fetch-Site"))
         (fetch-user (funcall hint "Sec-Fetch-User"))
         (tainted (equal (funcall hint "Origin") "null"))
         (headers (remove-if #'request-hint-p headers))
         ;; (Fetch) the response tainting of a request with a MODE
         (tainting :basic)
         (redirected nil)
         ;; (the Authorization of the credentials of the URL, after a 401)
         (url-authorization nil)
         ;; (the caller's *BODY-RECEIVER*: only the request whose response
         ;; is the final one gives it the response)
         (receiver *body-receiver*)
         (*body-receiver* nil)
         (streamed nil))
    (loop
      (when *fetch-hook* (funcall *fetch-hook* (url-string url)))
      (when mode
        (cond ((and redirected (not (http-url-p url)))
               (http-error "a redirect to ~A" (url-string url)))
              ((or (string= (url-scheme url) "data")
                   (and (eq tainting :basic)
                        (or (not (http-url-p url)) (string= (url-origin url) origin)))))
              ((eq mode :same-origin)
               (http-error "~A is not of the same origin" (url-string url)))
              ((eq mode :no-cors)
               (unless (eq redirect :follow)
                 (http-error "a no-cors request to ~A must follow redirects" (url-string url)))
               (setf tainting :opaque))
              ((eq tainting :opaque))
              (t (setf tainting :cors))))
      (cond
        ((string= (url-scheme url) "data")
         (return (let ((response (data-url-response url)))
                   (if mode (filtered-response response :basic nil) response))))
        ((string= (url-scheme url) "blob")
         (return (blob-url-response url method)))
        ((string= (url-scheme url) "file")
         (return (make-response
                  :status 200 :reason "OK" :url url
                  :body (clairn/platform:read-file-octets
                         (percent-decode-to-string (url-path-string url))))))
        ((string= (url-scheme url) "about")
         (return (make-response :status 200 :reason "OK" :url url
                                :headers '(("content-type" . "text/html;charset=utf-8"))))))
      ;; (Fetch Metadata: a navigation without a client is the user's)
      (setf fetch-site (cond ((equal fetch-site "none") fetch-site)
                             ((null client-origin) (or fetch-site "none"))
                             (t (wider-site fetch-site (request-site client-origin url)))))
      (let* ((include (or (null mode) (eq credentials :include)
                          (and (eq credentials :same-origin) (eq tainting :basic))))
             (cors-origin (if tainted "null" client-origin))
             (authorization
               (and include (http-url-p url)
                    (not (assoc "Authorization" headers :test #'ascii-equal))
                    (or url-authorization (authentication-entry url))))
             (cookie (and include
                          (cookie-header-for
                           url :site-for-cookies site-for-cookies
                               :context (and (null site-for-cookies)
                                             (navigation-cookie-context url method initiator)))))
             (request-headers
               (progn
                 (when (eq tainting :cors)
                   (cors-preflight url method headers cors-origin (eq credentials :include)
                                   referrer referer-from force-preflight referrer-policy))
                 (append (request-headers url :method method :headers headers
                                              :referrer referrer
                                              :referer-from referer-from
                                              :referrer-policy referrer-policy
                                              :destination destination
                                              :tainted-origin tainted
                                              :origin (and (or mode given-origin)
                                                           client-origin)
                                              :cors (if mode
                                                        (eq mode :cors)
                                                        (and (eq destination :empty)
                                                             (string/= fetch-mode
                                                                       "navigate"))))
                         (and cookie (list (cons "Cookie" cookie)))
                         (and authorization (list (cons "Authorization" authorization)))
                         (and (potentially-trustworthy-url-p url)
                              (fetch-metadata-headers fetch-dest fetch-mode fetch-site
                                                      fetch-user)))))
             (referer (cdr (assoc "Referer" request-headers :test #'ascii-equal)))
             (response
               (let ((*body-receiver*
                       (and receiver
                            (lambda (head)
                              (setf (response-url head) url)
                              (let ((status (response-status head)))
                                ;; (not a response that FETCH goes on from)
                                (unless (or (and (response-header head "location")
                                                 (member status '(301 302 303 307 308))
                                                 (not (eq redirect :manual)))
                                            (= status 401)
                                            (and (eq tainting :cors)
                                                 (not (cors-check head cors-origin
                                                                  (eq credentials :include)))))
                                  (when include
                                    (dolist (set-cookie (response-headers-all head "set-cookie"))
                                      (store-cookie url set-cookie
                                                    :site-for-cookies site-for-cookies)))
                                  (setf streamed t)
                                  (funcall receiver
                                           (if mode
                                               (filtered-response (copy-response head) tainting
                                                                  (eq credentials :include))
                                               head))))))))
                 (funcall (or *http-transport* #'http-request)
                          url :method method :headers request-headers :body body)))
             (status (response-status response)))
        (setf (response-url response) url)
        (when (and include (not streamed))
          (dolist (set-cookie (response-headers-all response "set-cookie"))
            (store-cookie url set-cookie :site-for-cookies site-for-cookies)))
        (when (and (eq tainting :cors)
                   (not (cors-check response cors-origin (eq credentials :include))))
          (http-error "the CORS check for ~A failed" (url-string url)))
        (when (and url-authorization (/= status 401))
          (add-authentication-entry url url-authorization))
        (let ((location (response-header response "location")))
          (cond ((and (= status 401) include (null url-authorization)
                      (not (eq tainting :cors)) (url-credentials-p url)
                      (not (assoc "Authorization" headers :test #'ascii-equal))
                      (basic-challenge-p response))
                 ;; (Fetch: a 401 asks again with the credentials of the URL)
                 (setf url-authorization (url-basic-authorization url)))
                ((and location (member status '(301 302 303 307 308)))
                 ;; (:manual also without a MODE: a navigation, whose
                 ;; redirects are requests of their own)
                 (when (or mode (eq redirect :manual))
                   (case redirect
                     (:error (http-error "a redirect from ~A" (url-string url)))
                     (:manual (setf (response-type response) "opaqueredirect")
                      (return response))))
                 (when (minusp (decf max-redirects))
                   (http-error "too many redirects"))
                 (let ((next (parse-url location url)))
                   (unless next (http-error "bad Location ~S" location))
                   (when (and (null (url-fragment next)) (url-fragment url))
                     (setf (url-fragment next) (url-fragment url)))
                   ;; (Fetch) a redirect to a URL with credentials, in the
                   ;; cors tainting or to another origin in the cors mode
                   (when (and mode
                              (or (plusp (length (url-username next)))
                                  (plusp (length (url-password next))))
                              (or (eq tainting :cors)
                                  (and (eq mode :cors)
                                       (string/= (url-origin next) client-origin))))
                     (http-error "a redirect to a URL with credentials"))
                   ;; (Fetch) a redirect to another origin drops the
                   ;; Authorization of the request
                   (unless (string= (url-origin next) (url-origin url))
                     (setf headers (remove "Authorization" headers
                                           :key #'car :test #'ascii-equal)))
                   (setf url-authorization nil)
                   (when (or (and (= status 303) (string/= method "HEAD"))
                             (and (member status '(301 302)) (string= method "POST")))
                     (setf method "GET" body nil
                           headers (remove-if (lambda (h)
                                                (member (car h)
                                                        '("content-encoding" "content-language"
                                                          "content-location" "content-type")
                                                        :test #'ascii-equal))
                                              headers)))
                   ;; (Fetch) from a URL of another origin than the document's
                   ;; to one of yet another: the origin is tainted
                   (when (and client-origin
                              (string/= (url-origin next) (url-origin url))
                              (string/= client-origin (url-origin url)))
                     (setf tainted t))
                   (setf url next
                         redirected t
                         referer-from (cond ((null referrer) nil)
                                            (referer (or (parse-url referer) :none))
                                            (t :none)))))
                ;; (Fetch: the manual mode filters a redirect status even
                ;; without a Location)
                ((and mode (eq redirect :manual) (member status '(301 302 303 307 308)))
                 (setf (response-type response) "opaqueredirect")
                 (return response))
                (mode (return (filtered-response response tainting
                                                 (eq credentials :include))))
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
                                     (let ((enc (clairn/encoding:get-encoding found)))
                                       (when enc (setf charset enc need-pragma t))))))
                                ((string= name "charset")
                                 (let ((enc (clairn/encoding:get-encoding value)))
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
    (multiple-value-bind (bom length) (clairn/encoding:sniff-bom body)
      (declare (ignore length))
      (cond (bom (values bom :bom))
            (t
             (let ((http (clairn/encoding:get-encoding
                          (content-type-charset (response-header response "content-type")))))
               (cond (http (values http :http))
                     (t
                      (let ((meta (prescan-meta-charset body)))
                        (if meta
                            (values meta :meta)
                            (values default :default)))))))))))

(defun decode-document (response &key (default "windows-1252"))
  "The body of RESPONSE as a string, and the encoding used."
  (clairn/stages:with-stage (:decode)
    (decode-document-1 response default)))

(defun decode-document-1 (response default)
  (let ((body (response-body response)))
    (multiple-value-bind (encoding source) (response-encoding response :default default)
      (let ((start (if (eq source :bom)
                       (nth-value 1 (clairn/encoding:sniff-bom body))
                       0)))
        (values (clairn/encoding:decode body encoding :start start) encoding)))))

(defun fetch-text (url &rest args)
  "Fetch URL; the decoded text, the response and the encoding."
  (let ((response (apply #'fetch url args)))
    (multiple-value-bind (text encoding) (decode-document response)
      (values text response encoding))))
