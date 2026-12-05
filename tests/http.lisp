(defpackage :clairn-tests/http
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/net #:*cookie-jar* #:*http-transport* #:*profile-directory*
                           #:blob-url-entry #:clear-preflight-cache #:content-type-charset
                           #:cookie-header-for #:fetch #:frame-site-for-cookies #:http-error
                           #:make-response #:parse-response #:prescan-meta-charset #:read-records
                           #:register-blob-url #:registrable-domain #:request-headers
                           #:request-referrer #:response #:response-body #:response-header
                           #:response-headers #:response-reason #:response-status #:response-type
                           #:revoke-blob-url #:same-site-p #:save-profile #:store-cookie
                           #:write-records)
  (:import-from :clairn/encoding)
  (:import-from :clairn/net/fetch)
  (:import-from :clairn/platform)
  (:import-from :clairn/url))

(in-package :clairn-tests/http)

(defun crlf (&rest lines)
  (string-to-utf8
   (with-output-to-string (out)
     (dolist (line lines)
       (write-string line out)
       (write-char #\Return out)
       (write-char #\Newline out)))))

(defun body-string (response)
  (clairn/encoding:decode-utf8 (response-body response)))

(deftest content-length
  (let ((r (parse-response
            (concatenate 'octets
                         (crlf "HTTP/1.1 200 OK" "Content-Type: text/html; charset=UTF-8"
                               "Content-Length: 5" "")
                         (string-to-utf8 "helloEXTRA")))))
    (is-equal 200 (response-status r))
    (is-equal "OK" (response-reason r))
    (is-equal "text/html; charset=UTF-8" (response-header r "content-type"))
    (is-equal "hello" (body-string r))))

(deftest chunked
  (let ((r (parse-response
            (crlf "HTTP/1.1 200 OK" "Transfer-Encoding: chunked" ""
                  "5" "hello" "7;ext=1" ", world" "0" ""))))
    (is-equal "hello, world" (body-string r))))

(deftest redirect-status
  (let ((r (parse-response
            (crlf "HTTP/1.1 301 Moved Permanently" "Location: https://www.wikipedia.org/"
                  "Content-Length: 0" ""))))
    (is-equal 301 (response-status r))
    (is-equal "https://www.wikipedia.org/" (response-header r "location"))))

(deftest gzip
  ;; "hello\n" compressed with gzip
  (let* ((gz #(#x1f #x8b #x08 #x00 #x00 #x00 #x00 #x00 #x00 #x03 #xcb #x48 #xcd #xc9 #xc9
               #xe7 #x02 #x00 #x20 #x30 #x3a #x36 #x06 #x00 #x00 #x00))
         (r (parse-response
             (concatenate 'octets
                          (crlf "HTTP/1.1 200 OK" "Content-Encoding: gzip"
                                (format nil "Content-Length: ~D" (length gz)) "")
                          gz))))
    (is-equal (format nil "hello~%") (body-string r))))

(deftest charset
  (is-equal "Shift_JIS" (content-type-charset "text/html; charset=Shift_JIS"))
  (is-equal "utf-8" (content-type-charset "text/html;charset=\"utf-8\""))
  (is-equal nil (content-type-charset "text/html"))
  (is-equal "Shift_JIS"
            (prescan-meta-charset
             (string-to-utf8 "<?xml version=\"1.0\"?><html><head>
<meta http-equiv=\"Content-Type\" content=\"text/html;charset=Shift_JIS\" />")))
  (is-equal "UTF-8" (prescan-meta-charset (string-to-utf8 "<!doctype html><meta charset=utf-8>")))
  (is-equal nil (prescan-meta-charset (string-to-utf8 "<!-- <meta charset=utf-8> --><p>"))))

(defun cookie-url (string) (clairn/url:parse-url string))

(deftest cookies
  (let ((*cookie-jar* '())
        (url (cookie-url "https://www.example.com/a/b")))
    (store-cookie url "sid=abc; Path=/; Secure; HttpOnly")
    (store-cookie url "x=1; Domain=example.com")
    ;; (x has the path /a: longer paths come first)
    (is-equal "x=1; sid=abc" (cookie-header-for url))
    (is-equal "x=1" (cookie-header-for (cookie-url "http://example.com/a/c")))
    (is-equal nil (cookie-header-for (cookie-url "https://other.org/")))))

(deftest cookie-dates
  (is-equal 1445412480 (clairn/net/fetch::parse-cookie-date "Wed, 21 Oct 2015 07:28:00 GMT"))
  (is-equal 784111777 (clairn/net/fetch::parse-cookie-date "Sunday, 06-Nov-94 08:49:37 GMT"))
  (is-equal 784111777 (clairn/net/fetch::parse-cookie-date "Sun Nov  6 08:49:37 1994"))
  (is-equal 0 (clairn/net/fetch::parse-cookie-date "Thu, 01 Jan 1970 00:00:00 GMT"))
  (is-equal 951782400 (clairn/net/fetch::parse-cookie-date "29 Feb 2000 00:00:00"))
  (is-equal nil (clairn/net/fetch::parse-cookie-date "tomorrow"))
  (is-equal nil (clairn/net/fetch::parse-cookie-date "Wed, 32 Oct 2015 07:28:00 GMT"))
  (is-equal nil (clairn/net/fetch::parse-cookie-date "Wed, 21 Oct 2015 25:28:00 GMT")))

(deftest cookie-expires-and-max-age
  (let ((*cookie-jar* '())
        (url (cookie-url "https://example.com/")))
    (store-cookie url "a=1")
    (store-cookie url "b=2; Max-Age=3600")
    (store-cookie url "c=3; Expires=Wed, 21 Oct 2099 07:28:00 GMT")
    (is-equal "a=1; b=2; c=3" (cookie-header-for url))
    (is-equal nil (clairn/net/fetch::cookie-expiry (find "a" *cookie-jar* :key #'clairn/net/fetch::cookie-name :test #'string=)))
    ;; (capped at 400 days)
    (is (<= (clairn/net/fetch::cookie-expiry (find "c" *cookie-jar* :key #'clairn/net/fetch::cookie-name :test #'string=))
            (+ (clairn/net/fetch::cookie-now) (* 400 86400))))
    ;; an Expires in the past removes the cookie
    (store-cookie url "a=; Expires=Thu, 01 Jan 1970 00:00:01 GMT")
    (is-equal "b=2; c=3" (cookie-header-for url))
    ;; Max-Age wins over Expires, whatever the order
    (store-cookie url "c=4; Max-Age=60; Expires=Thu, 01 Jan 1970 00:00:01 GMT")
    (is-equal "b=2; c=4" (cookie-header-for url))
    (store-cookie url "c=5; Expires=Wed, 21 Oct 2099 07:28:00 GMT; Max-Age=-1")
    (is-equal "b=2" (cookie-header-for url))
    ;; a bad Max-Age is ignored
    (store-cookie url "d=6; Max-Age=soon")
    (is-equal nil (clairn/net/fetch::cookie-expiry (find "d" *cookie-jar* :key #'clairn/net/fetch::cookie-name :test #'string=)))
    ;; when the time comes the cookie is no longer sent
    (setf (clairn/net/fetch::cookie-expiry (find "b" *cookie-jar* :key #'clairn/net/fetch::cookie-name :test #'string=))
          (1- (clairn/net/fetch::cookie-now)))
    (is-equal "d=6" (cookie-header-for url))))

(deftest cookie-path-and-domain
  (let ((*cookie-jar* '())
        (url (cookie-url "https://www.example.com/docs/a")))
    (store-cookie url "p=1")                 ; the path /docs
    (store-cookie url "q=2; Path=/docs/a")
    (store-cookie url "r=3; Path=/")
    (store-cookie url "s=4; Path=relative")  ; the default path
    (is-equal "q=2; p=1; s=4; r=3" (cookie-header-for url))
    (is-equal "p=1; s=4; r=3" (cookie-header-for (cookie-url "https://www.example.com/docs/")))
    (is-equal "r=3" (cookie-header-for (cookie-url "https://www.example.com/docsx")))
    ;; Domain must match the host, and not be a public suffix
    (is-equal nil (store-cookie url "t=5; Domain=other.com"))
    (is-equal nil (store-cookie url "t=5; Domain=com"))
    (is-equal nil (store-cookie url "t=5; Domain=sub.www.example.com"))
    (store-cookie url "u=6; Domain=.Example.com; Path=/")
    (is-equal "u=6" (cookie-header-for (cookie-url "https://shop.example.com/")))
    ;; host-only cookies are not sent to subdomains
    (is-equal "u=6" (cookie-header-for (cookie-url "https://m.www.example.com/")))))

(deftest cookie-secure-and-http-only
  (let ((*cookie-jar* '())
        (https (cookie-url "https://example.com/"))
        (http (cookie-url "http://example.com/")))
    ;; Secure only from a secure origin
    (is-equal nil (store-cookie http "s=1; Secure"))
    (store-cookie https "s=2; Secure")
    (is-equal nil (cookie-header-for http))
    (is-equal "s=2" (cookie-header-for https))
    ;; an insecure origin does not overwrite a Secure cookie
    (is-equal nil (store-cookie http "s=3"))
    (is-equal "s=2" (cookie-header-for https))
    ;; the prefixes
    (is-equal nil (store-cookie https "__Secure-a=1"))
    (is-equal nil (store-cookie https "__Host-a=1; Secure; Domain=example.com"))
    (is (store-cookie https "__Host-b=1; Secure; Path=/"))
    ;; HttpOnly: not seen, set or replaced by scripts
    (store-cookie https "h=1; HttpOnly")
    (is-equal "s=2; __Host-b=1" (cookie-header-for https :from-script t))
    (is-equal nil (store-cookie https "h=2" :from-script t))
    (is-equal nil (store-cookie https "k=1; HttpOnly" :from-script t))
    (is (store-cookie https "j=1" :from-script t))
    (is-equal "s=2; __Host-b=1; h=1; j=1" (cookie-header-for https))))

(deftest cookie-same-site
  (let ((*cookie-jar* '())
        (url (cookie-url "https://api.example.com/"))
        (same (cookie-url "https://www.example.com/page"))
        (other (cookie-url "https://news.other.org/page")))
    (store-cookie url "lax=1")                      ; Lax by default (Chrome)
    (store-cookie url "strict=1; SameSite=Strict")
    (store-cookie url "none=1; SameSite=None; Secure")
    ;; SameSite=None needs Secure
    (is-equal nil (store-cookie url "bad=1; SameSite=None"))
    (is-equal "lax=1; strict=1; none=1" (cookie-header-for url))
    (is-equal "lax=1; strict=1; none=1" (cookie-header-for url :site-for-cookies same))
    (is-equal "none=1" (cookie-header-for url :site-for-cookies other))
    ;; a cross-site response sets only SameSite=None cookies
    (is-equal nil (store-cookie url "x=1" :site-for-cookies other))
    (is (store-cookie url "y=1; SameSite=None; Secure" :site-for-cookies other))
    ;; http and https are different sites
    (is-equal "none=1; y=1"
              (cookie-header-for url :site-for-cookies (cookie-url "http://www.example.com/")))
    (is (clairn/net/fetch::same-site-p (cookie-url "https://a.example.co.jp/")
                                 (cookie-url "https://b.example.co.jp/")))
    (is (not (clairn/net/fetch::same-site-p (cookie-url "https://a.co.jp/")
                                      (cookie-url "https://b.co.jp/"))))))

;;; a fake network: *HTTP-TRANSPORT* answers from a table and keeps the requests

(defun fake-transport (routes log)
  "A transport for *HTTP-TRANSPORT*: ROUTES is a list of (URL-string status
. headers); LOG, a cons whose car collects (URL-string method . headers)."
  (lambda (url &key (method "GET") headers body)
    (declare (ignore body))
    (let* ((key (clairn/url:url-string url :fragment nil))
           (route (or (assoc key routes :test #'string=) (list key 200))))
      (push (list* key method headers) (car log))
      (make-response :status (second route) :reason "OK" :url url
                     :headers (cddr route) :body (make-octets 0)))))

(defun logged-header (log url name)
  "The header NAME of the last request for URL in LOG (FAKE-TRANSPORT)."
  (let ((entry (find url (car log) :key #'first :test #'string=)))
    (and entry (cdr (assoc name (cddr entry) :test #'string=)))))

(deftest registrable-domain-by-the-public-suffix-list
  (is-equal '("example.com" "example.co.jp" "metro.tokyo.jp" "alice.github.io"
              "www.ck" "a.b.ck" "city.kawasaki.jp" "com" "co.jp" "192.168.0.1"
              "example.co.uk" "example.xn--q9jyb4c")
            (mapcar #'registrable-domain
                    '("www.example.com" "a.b.example.co.jp" "www.metro.tokyo.jp"
                      "alice.github.io" "www.ck" "a.b.ck" "www.city.kawasaki.jp" "com"
                      "co.jp" "192.168.0.1" "example.co.uk." "www.example.xn--q9jyb4c")))
  (is (not (same-site-p (cookie-url "https://alice.github.io/")
                        (cookie-url "https://bob.github.io/"))))
  (is (same-site-p (cookie-url "https://www.example.co.uk/")
                   (cookie-url "https://shop.example.co.uk/")))
  ;; a cookie for a public suffix is refused
  (let ((*cookie-jar* '()))
    (is-equal nil (store-cookie (cookie-url "https://alice.github.io/") "a=1; Domain=github.io"))
    (is-equal nil (store-cookie (cookie-url "https://www.example.co.jp/") "a=1; Domain=co.jp"))
    (is (store-cookie (cookie-url "https://www.example.co.jp/") "a=1; Domain=example.co.jp"))))

(deftest same-site-cookies-of-requests-and-navigations
  (let* ((*cookie-jar* '())
         (log (list '()))
         (*http-transport* (fake-transport '() log))
         (url (cookie-url "https://www.example.com/")))
    (store-cookie url "lax=1")
    (store-cookie url "strict=1; SameSite=Strict")
    (store-cookie url "none=1; SameSite=None; Secure")
    (flet ((cookie (&rest keys)
             (setf (car log) '())
             (apply #'fetch "https://www.example.com/" keys)
             (logged-header log "https://www.example.com/" "Cookie")))
      ;; a subresource of a page of the same site, of another, of a frame
      ;; under one of another
      (is-equal "lax=1; strict=1; none=1"
                (cookie :site-for-cookies "https://shop.example.com/" :destination :image))
      (is-equal "none=1" (cookie :site-for-cookies "https://other.org/" :destination :image))
      (is-equal "none=1" (cookie :site-for-cookies :opaque :destination :image))
      ;; a top-level navigation: typed, from the same site, from another
      ;; (Lax but not Strict), a form that posts from another (only None)
      (is-equal "lax=1; strict=1; none=1" (cookie))
      (is-equal "lax=1; strict=1; none=1" (cookie :initiator "https://shop.example.com/a"))
      (is-equal "lax=1; none=1" (cookie :initiator "https://other.org/a"))
      (is-equal "none=1" (cookie :initiator "https://other.org/a" :method "POST")))
    ;; the site for cookies of frames
    (is-equal "https://a.example.com/"
              (frame-site-for-cookies "https://a.example.com/" "https://b.example.com/f"))
    (is-equal "https://a.example.com/" (frame-site-for-cookies "https://a.example.com/" "about:blank"))
    (is-equal :opaque (frame-site-for-cookies "https://a.example.com/" "https://other.org/f"))
    (is-equal :opaque (frame-site-for-cookies :opaque "https://a.example.com/f"))))

(deftest same-site-cookies-through-redirects
  ;; as Chrome (#170): each request of the redirects of a top-level
  ;; navigation is judged by the initiator and its URL alone; another site
  ;; on the way does not keep the Strict cookies back (Chrome does not look
  ;; at the chain: its CookieSameSiteConsidersRedirectChain is off)
  (let* ((*cookie-jar* '())
         (log (list '()))
         (*http-transport*
           (fake-transport '(("https://www.example.com/r" 302 ("location" . "https://other.org/r"))
                             ("https://other.org/r" 302 ("location" . "https://www.example.com/end"))
                             ("https://www.example.com/s" 302 ("location" . "https://www.example.com/end")))
                           log))
         (url (cookie-url "https://www.example.com/")))
    (store-cookie url "lax=1")
    (store-cookie url "strict=1; SameSite=Strict")
    (flet ((cookie (start &rest keys)
             (setf (car log) '())
             (apply #'fetch start keys)
             (logged-header log "https://www.example.com/end" "Cookie")))
      (is-equal "lax=1; strict=1" (cookie "https://www.example.com/r"
                                          :initiator "https://www.example.com/a"))
      (is-equal "lax=1; strict=1" (cookie "https://www.example.com/r"))
      (is-equal "lax=1" (cookie "https://www.example.com/s" :initiator "https://other.org/a")))))

(deftest the-referer-stays-an-origin-after-a-redirect-to-another-origin
  ;; as Chrome (Fetch: the request's referrer is what the Referer of the
  ;; request before was): back at the document's origin after a redirect
  ;; through another, the Referer is still the origin; from https to http
  ;; it is dropped and not sent again to https
  (let* ((log (list '()))
         (*cookie-jar* '())
         (*http-transport*
           (fake-transport '(("https://a.example/1" 302 ("location" . "https://b.example/2"))
                             ("https://b.example/2" 302 ("location" . "https://a.example/3"))
                             ("https://a.example/4" 302 ("location" . "https://a.example/5"))
                             ("https://a.example/6" 302 ("location" . "http://a.example/7"))
                             ("http://a.example/7" 302 ("location" . "https://a.example/8")))
                           log)))
    (fetch "https://a.example/1" :referrer "https://a.example/page")
    (is-equal '("https://a.example/page" "https://a.example/" "https://a.example/")
              (mapcar (lambda (url) (logged-header log url "Referer"))
                      '("https://a.example/1" "https://b.example/2" "https://a.example/3")))
    (fetch "https://a.example/4" :referrer "https://a.example/page")
    (is-equal "https://a.example/page" (logged-header log "https://a.example/5" "Referer"))
    (fetch "https://a.example/6" :referrer "https://a.example/page")
    (is-equal '(nil nil)
              (mapcar (lambda (url) (logged-header log url "Referer"))
                      '("http://a.example/7" "https://a.example/8")))))

(deftest origin-is-null-after-a-redirect-from-another-origin
  ;; (Fetch) a request redirected from a URL of another origin than the
  ;; document's has a tainted origin: Origin: null; the Referer stays
  (let* ((log (list '()))
         (*cookie-jar* '())
         (*http-transport*
           (fake-transport '(("https://a.example/1" 307 ("location" . "https://b.example/2"))
                             ("https://b.example/2" 307 ("location" . "https://c.example/3"))
                             ("https://a.example/s" 307 ("location" . "https://a.example/t")))
                           log)))
    (fetch "https://a.example/1" :method "POST" :referrer "https://a.example/page")
    (is-equal '("https://a.example" "https://a.example" "null")
              (mapcar (lambda (url) (logged-header log url "Origin"))
                      '("https://a.example/1" "https://b.example/2" "https://c.example/3")))
    (is-equal "https://a.example/" (logged-header log "https://c.example/3" "Referer"))
    (fetch "https://a.example/s" :destination :empty :referrer "https://other.org/page")
    (is-equal '("https://other.org" "https://other.org")
              (mapcar (lambda (url) (logged-header log url "Origin"))
                      '("https://a.example/s" "https://a.example/t")))))

(deftest basic-authentication-entries
  ;; (Fetch) a 401 that asks for Basic credentials is asked again with the
  ;; user name and password of the URL; the Authorization that earned a 200
  ;; is sent with the later requests to that directory that include
  ;; credentials, and a redirect to another origin drops it
  (let* ((clairn/net/fetch::*authentication-entries* '())
         (*cookie-jar* '())
         (log '())
         (*http-transport*
           (lambda (url &key (method "GET") headers body)
             (declare (ignore method body))
             (let ((key (clairn/url:url-string
                         (let ((u (clairn/url:copy-url url)))
                           (setf (clairn/url:url-username u) ""
                                 (clairn/url:url-password u) "")
                           u)
                         :fragment nil))
                   (authorization (cdr (assoc "Authorization" headers :test #'string-equal))))
               (push (cons key authorization) log)
               (cond ((search "/r" key)
                      (make-response :status 302 :reason "Found" :url url
                                     :headers '(("location" . "https://b.example/d/x"))
                                     :body (make-octets 0)))
                     ((and (search "/d/" key)
                           (not (equal authorization "Basic dXNlcjpwYXNz")))
                      (make-response :status 401 :reason "Unauthorized" :url url
                                     :headers '(("www-authenticate" . "Basic realm=\"r\""))
                                     :body (make-octets 0)))
                     (t (make-response :status 200 :reason "OK" :url url
                                       :body (make-octets 0))))))))
    (is-equal 200 (response-status (fetch "https://user:pass@a.example/d/login")))
    (is-equal '(("https://a.example/d/login" . "Basic dXNlcjpwYXNz")
                ("https://a.example/d/login"))
              log)
    (setf log '())
    ;; deeper in the directory: sent at once; elsewhere and without
    ;; credentials, not
    (is-equal 200 (response-status (fetch "https://a.example/d/e/f")))
    (is-equal 401 (response-status
                   (fetch "https://a.example/d/g" :mode :cors :origin "https://a.example"
                                                  :credentials :omit)))
    (fetch "https://a.example/other")
    (is-equal '(("https://a.example/other") ("https://a.example/d/g")
                ("https://a.example/d/e/f" . "Basic dXNlcjpwYXNz"))
              log)
    ;; the Authorization of the request: kept to the same origin, dropped
    ;; to another
    (setf log '())
    (fetch "https://a.example/r" :headers '(("Authorization" . "Basic eDp5")))
    (is-equal '(("https://b.example/d/x") ("https://a.example/r" . "Basic eDp5")) log)))

;;; CORS (Fetch: the CORS check, the preflight, filtered responses)

(defun fetch-error-p (thunk)
  "Whether THUNK signals an error (a network error of fetch)."
  (handler-case (progn (funcall thunk) nil)
    (error () t)))

(deftest cors-check-and-filtered-responses
  (let* ((log (list '()))
         (*cookie-jar* '())
         (*http-transport*
           (fake-transport '(("https://b.example/star" 200 ("access-control-allow-origin" . "*")
                              ("x-secret" . "1") ("content-type" . "text/plain"))
                             ("https://b.example/expose" 200 ("access-control-allow-origin" . "*")
                              ("access-control-expose-headers" . "x-secret")
                              ("x-secret" . "1") ("x-other" . "2"))
                             ("https://b.example/mine" 200
                              ("access-control-allow-origin" . "https://a.example")
                              ("access-control-allow-credentials" . "true"))
                             ("https://b.example/none" 200))
                           log)))
    (clear-preflight-cache)
    (flet ((get-cors (url &rest keys)
             (apply #'fetch url (append keys '(:destination :empty :mode :cors
                                                  :origin "https://a.example")))))
      ;; a response of another origin with Access-Control-Allow-Origin: *
      ;; is "cors" and shows only the safelisted headers
      (let ((r (get-cors "https://b.example/star")))
        (is-equal "cors" (response-type r))
        (is-equal "text/plain" (cdr (assoc "content-type" (response-headers r) :test #'string=)))
        (is-equal nil (assoc "x-secret" (response-headers r) :test #'string=)))
      ;; Access-Control-Expose-Headers shows more
      (let ((r (get-cors "https://b.example/expose")))
        (is-equal "1" (cdr (assoc "x-secret" (response-headers r) :test #'string=)))
        (is-equal nil (assoc "x-other" (response-headers r) :test #'string=)))
      ;; no Access-Control-Allow-Origin: a network error; *, with
      ;; credentials: an error too
      (is (fetch-error-p (lambda () (get-cors "https://b.example/none"))))
      (is (fetch-error-p (lambda () (get-cors "https://b.example/star" :credentials :include))))
      (is-equal "cors" (response-type (get-cors "https://b.example/mine" :credentials :include)))
      ;; no-cors: opaque; the same origin: basic
      (is-equal "opaque" (response-type (get-cors "https://b.example/none" :mode :no-cors)))
      (is-equal "basic" (response-type (get-cors "https://a.example/x")))
      ;; same-origin mode to another origin: an error
      (is (fetch-error-p (lambda () (get-cors "https://b.example/star" :mode :same-origin))))
      ;; without a mode, as before: no check
      (is-equal 200 (response-status (fetch "https://b.example/none"))))))

(deftest cors-preflight-for-unsafe-requests
  (let* ((log (list '()))
         (*cookie-jar* '())
         (*http-transport*
           (fake-transport '(("https://b.example/ok" 200 ("access-control-allow-origin" . "*")
                              ("access-control-allow-methods" . "PUT")
                              ("access-control-allow-headers" . "x-test"))
                             ("https://b.example/deny" 200 ("access-control-allow-origin" . "*")))
                           log)))
    (clear-preflight-cache)
    (flet ((methods () (mapcar #'second (reverse (car log))))
           (cors (url &rest keys)
             (setf (car log) '())
             (apply #'fetch url (append keys '(:destination :empty :mode :cors
                                                  :origin "https://a.example")))))
      ;; a simple request: no preflight
      (cors "https://b.example/ok" :headers '(("Content-Type" . "text/plain")))
      (is-equal '("GET") (methods))
      ;; PUT with x-test: OPTIONS first, with Access-Control-Request-*
      (cors "https://b.example/ok" :method "PUT" :headers '(("X-Test" . "1")))
      (is-equal '("OPTIONS" "PUT") (methods))
      (let ((options (find "OPTIONS" (car log) :key #'second :test #'string=)))
        (is-equal "PUT" (cdr (assoc "Access-Control-Request-Method" (cddr options)
                                    :test #'ascii-equal)))
        (is-equal "x-test" (cdr (assoc "Access-Control-Request-Headers" (cddr options)
                                       :test #'ascii-equal))))
      ;; the preflight is cached
      (cors "https://b.example/ok" :method "PUT" :headers '(("X-Test" . "1")))
      (is-equal '("PUT") (methods))
      ;; a preflight that does not allow the method: an error, no request
      (is (fetch-error-p (lambda () (cors "https://b.example/deny" :method "DELETE"))))
      (is-equal '("OPTIONS") (methods))
      (is-equal '("content-type" "x-a" "x-b")
                (clairn/net/fetch::cors-unsafe-header-names '(("X-B" . "1") ("Accept" . "*/*") ("x-a" . "2")
                                            ("Content-Type" . "application/json")
                                            ("Content-Language" . "en")))))))

(deftest cors-redirect-modes
  (let* ((log (list '()))
         (*cookie-jar* '())
         (*http-transport*
           (fake-transport '(("https://a.example/r" 302 ("location" . "https://a.example/end"))
                             ("https://a.example/to-b" 302 ("location" . "https://b.example/r"))
                             ("https://b.example/r" 302 ("location" . "https://a.example/end")
                              ("access-control-allow-origin" . "*"))
                             ("https://a.example/end" 200 ("access-control-allow-origin" . "null")))
                           log)))
    (clear-preflight-cache)
    (flet ((cors (url &rest keys)
             (setf (car log) '())
             (apply #'fetch url (append keys '(:destination :empty :mode :cors
                                                  :origin "https://a.example")))))
      (is-equal 200 (response-status (cors "https://a.example/r")))
      (is (fetch-error-p (lambda () (cors "https://a.example/r" :redirect :error))))
      (let ((r (cors "https://a.example/r" :redirect :manual)))
        (is-equal "opaqueredirect" (response-type r))
        (is-equal 1 (length (car log))))
      ;; back at a.example through b.example: the origin is tainted
      ;; (Origin: null; Access-Control-Allow-Origin: null passes)
      (let ((r (cors "https://a.example/to-b")))
        (is-equal "cors" (response-type r))
        (is-equal "null" (logged-header log "https://a.example/end" "Origin"))))
    ;; (a navigation, without a mode: :manual stops at the redirect too)
    (setf (car log) '())
    (let ((r (fetch "https://a.example/r" :redirect :manual)))
      (is-equal 302 (response-status r))
      (is-equal "https://a.example/end" (response-header r "location"))
      (is-equal 1 (length (car log))))))

;;; the profile: cookies are kept between runs

(defun temporary-profile ()
  (format nil "~A/clairn-profile-~D-~D/"
          (or (clairn/platform:getenv "TMPDIR") "/tmp")
          ;; (a new directory each run: RANDOM starts the same each time)
          (clairn/platform:current-time-ms) (random 1000000000)))

(deftest profile-records
  (let ((path (concat (clairn/platform:ensure-directory (temporary-profile)) "records")))
    (write-records path "test 1" '(("a" "b\tc") ("x	y" "1
2") ("日本" "")))
    (is-equal '(("a" "b\tc") ("x	y" "1
2") ("日本" "")) (read-records path "test 1"))
    (is-equal nil (read-records path "test 2"))
    (is-equal nil (read-records (concat path "-none") "test 1"))))

(deftest cookies-are-kept-in-the-profile
  (let* ((dir (temporary-profile))
         (*profile-directory* dir)
         (clairn/net/fetch::*cookies-loaded-from* nil)
         (*cookie-jar* '())
         (url (clairn/url:parse-url "https://www.example.com/a/b")))
    (store-cookie url "sid=abc; Path=/; Secure; HttpOnly; SameSite=Strict; Max-Age=3600")
    (store-cookie url "x=1; Domain=example.com; Expires=Wed, 21 Oct 2099 07:28:00 GMT")
    (store-cookie url "session=1; Path=/")
    (save-profile)
    ;; a new run: the jar is empty until it is used; session cookies are gone
    (setf *cookie-jar* '() clairn/net/fetch::*cookies-loaded-from* nil)
    (is-equal "x=1; sid=abc" (cookie-header-for url))
    ;; (Secure, HttpOnly and SameSite were kept)
    (is-equal "x=1" (cookie-header-for (clairn/url:parse-url "http://www.example.com/a/c")))
    (is-equal "x=1" (cookie-header-for url :from-script t))
    (is-equal nil (cookie-header-for url :site-for-cookies
                                     (clairn/url:parse-url "https://other.org/")))
    (let ((sid (find "sid" *cookie-jar* :key #'clairn/net/fetch::cookie-name :test #'string=)))
      (is-equal :strict (clairn/net/fetch::cookie-same-site sid))
      (is (<= (- (clairn/net/fetch::cookie-expiry sid) (clairn/net/fetch::cookie-now)) 3600)))
    ;; a cookie set again replaces the kept one; one removed is gone after saving
    (store-cookie url "x=2; Domain=example.com; Max-Age=60")
    (store-cookie url "sid=; Path=/; Secure; Max-Age=0")
    ;; a persistent cookie that becomes a session cookie is not kept either
    (store-cookie url "y=1; Max-Age=60")
    (store-cookie url "y=2")
    (save-profile)
    (setf *cookie-jar* '() clairn/net/fetch::*cookies-loaded-from* nil)
    (is-equal "x=2" (cookie-header-for url))
    ;; without a profile nothing is read or written
    (let ((*profile-directory* nil) (*cookie-jar* '()))
      (is-equal nil (cookie-header-for url)))))

;;; data: URLs (the Fetch standard's data: URL processor)

(defun data-url-body (url)
  "The body of the data: URL as a string, or :ERROR for a network error."
  (handler-case (body-string (fetch url))
    (http-error () :error)))

(deftest data-url-query
  ;; the query belongs to the body
  (is-equal "<p id=x>a?b</p>" (data-url-body "data:text/html,<p id=x>a?b</p>"))
  (is-equal "a?b?c" (data-url-body "data:,a%3Fb?c"))
  (is-equal "?" (data-url-body "data:,?"))
  (is-equal "text/html" (response-header (fetch "data:text/html,a?b") "content-type")))

(deftest data-url-fragment
  (is-equal "a" (data-url-body "data:,a#frag"))
  (is-equal "a?b" (data-url-body "data:,a?b#c?d"))
  (is-equal "abc" (data-url-body "data:text/plain;base64,YWJj#x")))

(deftest data-url-base64
  (is-equal "abc" (data-url-body "data:text/plain;base64,YWJj"))
  (is-equal "abc" (data-url-body "data:text/plain;base64,YW Jj"))
  (is-equal "ab" (data-url-body "data:;base64,YWI%3D"))
  (is-equal "a" (data-url-body "data:;base64,YQ"))
  (is-equal "abc" (data-url-body "data:text/plain; base64,YWJj"))
  ;; "?" is not in the base64 alphabet, nor are "-" and "_"
  (is-equal :error (data-url-body "data:text/plain;base64,YWJj?ZGVm"))
  (is-equal :error (data-url-body "data:;base64,YW-j"))
  (is-equal :error (data-url-body "data:;base64,YWJjZ"))
  (is-equal :error (data-url-body "data:;base64,YQ==="))
  (is-equal "text/plain" (response-header (fetch "data:text/plain;base64,YWJj") "content-type")))

(deftest data-url-mime-type
  (is-equal "text/plain;charset=US-ASCII" (response-header (fetch "data:,x") "content-type"))
  (is-equal "text/plain;charset=utf-8"
            (response-header (fetch "data:;charset=utf-8,x") "content-type"))
  (is-equal "text/plain;charset=US-ASCII" (response-header (fetch "data:foo,x") "content-type"))
  (is-equal :error (data-url-body "data:text/plain")))

(deftest referer-under-the-default-policy
  ;; strict-origin-when-cross-origin: the URL to the same origin (without the
  ;; fragment and the credentials), the origin to another, none to http
  (is-equal '(nil "https://example.com/" "https://example.com/a/?q" nil)
            (list (request-referrer "https://example.com/a/" "http://example.com/x")
                  (request-referrer "https://example.com/a/#f" "https://other.org/x")
                  (request-referrer "https://u:p@example.com/a/?q#f" "https://example.com/y")
                  (request-referrer "file:///tmp/a.html" "https://example.com/y")))
  (is-equal "http://example.com/" (request-referrer "http://example.com/a" "https://example.com/b")))

(deftest referer-under-each-policy
  ;; to the same origin, to another, and from https to http
  (flet ((referers (policy)
           (list (request-referrer "https://example.com/a?q" "https://example.com/b" policy)
                 (request-referrer "https://example.com/a?q" "https://other.org/b" policy)
                 (request-referrer "https://example.com/a?q" "http://other.org/b" policy))))
    (is-equal '(nil nil nil) (referers "no-referrer"))
    (is-equal '("https://example.com/a?q" "https://example.com/a?q" "https://example.com/a?q")
              (referers "unsafe-url"))
    (is-equal '("https://example.com/" "https://example.com/" "https://example.com/")
              (referers "origin"))
    (is-equal '("https://example.com/a?q" nil nil) (referers "same-origin"))
    (is-equal '("https://example.com/a?q" "https://example.com/" "https://example.com/")
              (referers "origin-when-cross-origin"))
    (is-equal '("https://example.com/" "https://example.com/" nil) (referers "strict-origin"))
    (is-equal '("https://example.com/a?q" "https://example.com/a?q" nil)
              (referers "no-referrer-when-downgrade")))
  ;; a POST whose policy sends no Referer has the Origin null
  (is-equal "null" (header-of "Origin" (request-headers "https://example.com/post"
                                                        :method "POST"
                                                        :referrer "https://example.com/page"
                                                        :referrer-policy "no-referrer"))))

(defun header-of (name headers)
  (cdr (assoc name headers :test #'string=)))

(deftest request-headers-by-destination
  (flet ((accept (destination)
           (header-of "Accept" (request-headers "https://example.com/x"
                                                :destination destination))))
    (is-equal "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"
              (accept :document))
    (is-equal "image/webp,image/apng,image/svg+xml,image/*,*/*;q=0.8" (accept :image))
    (is-equal "text/css,*/*;q=0.1" (accept :style))
    (is-equal "*/*" (accept :empty))
    (is-equal "*/*" (accept :script)))
  ;; an Accept that the request has is kept
  (is-equal '(("Accept" . "application/json"))
            (request-headers "https://example.com/x" :headers '(("Accept" . "application/json"))
                                                     :destination :empty))
  ;; a typed URL has no Referer
  (is-equal nil (header-of "Referer" (request-headers "https://example.com/x")))
  (is-equal "https://example.com/page"
            (header-of "Referer" (request-headers "https://example.com/x" :destination :image
                                                  :referrer "https://example.com/page#top"))))

(deftest request-headers-origin
  (flet ((origin (url &rest keys)
           (header-of "Origin" (apply #'request-headers url :referrer "https://example.com/page"
                                      keys))))
    ;; fetch() and XMLHttpRequest: to another origin, or not GET or HEAD
    (is-equal nil (origin "https://example.com/api" :destination :empty))
    (is-equal "https://example.com" (origin "https://api.example.com/x" :destination :empty))
    (is-equal "https://example.com" (origin "https://example.com/api" :destination :empty
                                                                      :method "POST"))
    ;; a form that posts, an image
    (is-equal "https://example.com" (origin "https://example.com/post" :method "POST"))
    (is-equal "null" (origin "http://example.com/post" :method "POST"))
    (is-equal nil (origin "https://other.org/i.png" :destination :image))
    (is-equal nil (origin "https://other.org/" :method "GET"))))

(deftest fetch-metadata-headers
  (let* ((log (list '()))
         (*cookie-jar* '())
         (*http-transport*
           (fake-transport '(("https://a.example/to-c" 307 ("location" . "https://c.org/r"))
                             ("https://c.org/r" 307 ("location" . "https://a.example/end"))
                             ("http://a.example/plain" 200))
                           log)))
    (flet ((metadata (url name)
             (logged-header log url name)))
      ;; a navigation that the user started
      (fetch "https://a.example/page")
      (is-equal "document" (metadata "https://a.example/page" "Sec-Fetch-Dest"))
      (is-equal "navigate" (metadata "https://a.example/page" "Sec-Fetch-Mode"))
      (is-equal "none" (metadata "https://a.example/page" "Sec-Fetch-Site"))
      (is-equal "?1" (metadata "https://a.example/page" "Sec-Fetch-User"))
      ;; an image of a page of the same site, and a fetch() to another site
      (fetch "https://img.a.example/i.png" :referrer "https://a.example/page"
                                           :destination :image)
      (is-equal "image" (metadata "https://img.a.example/i.png" "Sec-Fetch-Dest"))
      (is-equal "no-cors" (metadata "https://img.a.example/i.png" "Sec-Fetch-Mode"))
      (is-equal "same-site" (metadata "https://img.a.example/i.png" "Sec-Fetch-Site"))
      (is-equal nil (metadata "https://img.a.example/i.png" "Sec-Fetch-User"))
      (fetch "https://b.org/api" :referrer "https://a.example/page" :destination :empty
                                 :mode :no-cors :origin "https://a.example")
      (is-equal "empty" (metadata "https://b.org/api" "Sec-Fetch-Dest"))
      (is-equal "no-cors" (metadata "https://b.org/api" "Sec-Fetch-Mode"))
      (is-equal "cross-site" (metadata "https://b.org/api" "Sec-Fetch-Site"))
      ;; the widest at each redirect: back at a.example through c.org
      (fetch "https://a.example/to-c" :referrer "https://a.example/page" :method "POST"
                                      :body (make-octets 0))
      (is-equal "same-origin" (metadata "https://a.example/to-c" "Sec-Fetch-Site"))
      (is-equal "cross-site" (metadata "https://a.example/end" "Sec-Fetch-Site"))
      ;; (and the origin is tainted)
      (is-equal "https://a.example" (metadata "https://a.example/to-c" "Origin"))
      (is-equal "null" (metadata "https://a.example/end" "Origin"))
      ;; what the caller gives: the request so far
      (fetch "https://a.example/next" :referrer "https://a.example/page" :destination :iframe
                                      :headers '(("Sec-Fetch-Site" . "same-site")))
      (is-equal "same-site" (metadata "https://a.example/next" "Sec-Fetch-Site"))
      (is-equal "iframe" (metadata "https://a.example/next" "Sec-Fetch-Dest"))
      ;; none to a URL that is not potentially trustworthy
      (fetch "http://a.example/plain")
      (is-equal nil (metadata "http://a.example/plain" "Sec-Fetch-Mode")))))

;;; blob: URLs (File API, the blob URL store)

(deftest blob-url-store
  ;; a registered URL is fetched (without its fragment); GET only; once
  ;; revoked, a network error
  (let ((url "blob:https://example.com/0b6c3e2e-store-test"))
    (register-blob-url url "text/html" (string-to-utf8 "<p>b</p>"))
    (is-equal "<p>b</p>" (body-string (fetch url)))
    (is-equal "<p>b</p>" (body-string (fetch (concat url "#frag"))))
    (is-equal "text/html" (response-header (fetch url) "content-type"))
    (is-equal "8" (response-header (fetch url) "content-length"))
    (is-equal :error (handler-case (fetch url :method "POST") (http-error () :error)))
    (revoke-blob-url url)
    (is-equal nil (blob-url-entry url))
    (is-equal :error (data-url-body url))))
