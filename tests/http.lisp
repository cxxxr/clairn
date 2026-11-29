(defpackage :clairn.tests.http
  (:use :cl :clairn.test :clairn.net :clairn.util))

(in-package :clairn.tests.http)

(defun crlf (&rest lines)
  (string-to-utf8
   (with-output-to-string (out)
     (dolist (line lines)
       (write-string line out)
       (write-char #\Return out)
       (write-char #\Newline out)))))

(defun body-string (response)
  (clairn.encoding:decode-utf8 (response-body response)))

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

(deftest cookies
  (let ((*cookie-jar* '())
        (url (clairn.url:parse-url "https://www.example.com/a/b")))
    (store-cookie url "sid=abc; Path=/; Secure; HttpOnly")
    (store-cookie url "x=1; Domain=example.com")
    (is-equal "sid=abc; x=1" (cookie-header-for url))
    (is-equal "x=1" (cookie-header-for (clairn.url:parse-url "http://example.com/a/c")))
    (is-equal nil (cookie-header-for (clairn.url:parse-url "https://other.org/")))))

;;; the profile: cookies are kept between runs

(defun temporary-profile ()
  (format nil "~A/clairn-profile-~D-~D/"
          (or (clairn.platform:getenv "TMPDIR") "/tmp")
          ;; (a new directory each run: RANDOM starts the same each time)
          (clairn.platform:current-time-ms) (random 1000000000)))

(deftest profile-records
  (let ((path (concat (clairn.platform:ensure-directory (temporary-profile)) "records")))
    (write-records path "test 1" '(("a" "b\tc") ("x	y" "1
2") ("日本" "")))
    (is-equal '(("a" "b\tc") ("x	y" "1
2") ("日本" "")) (read-records path "test 1"))
    (is-equal nil (read-records path "test 2"))
    (is-equal nil (read-records (concat path "-none") "test 1"))))

(deftest cookies-are-kept-in-the-profile
  (let* ((dir (temporary-profile))
         (*profile-directory* dir)
         (clairn.net::*cookies-loaded-from* nil)
         (*cookie-jar* '())
         (url (clairn.url:parse-url "https://www.example.com/a/b")))
    (store-cookie url "sid=abc; Path=/; Secure")
    (store-cookie url "x=1; Domain=example.com")
    (save-profile)
    ;; a new run: the jar is empty until it is used
    (setf *cookie-jar* '() clairn.net::*cookies-loaded-from* nil)
    (is-equal "sid=abc; x=1" (cookie-header-for url))
    ;; (Secure was kept: not sent without TLS)
    (is-equal "x=1" (cookie-header-for (clairn.url:parse-url "http://www.example.com/a/c")))
    ;; a cookie set again replaces the kept one; one removed is gone after saving
    (store-cookie url "x=2; Domain=example.com")
    (store-cookie url "sid=; Path=/; Max-Age=0")
    (save-profile)
    (setf *cookie-jar* '() clairn.net::*cookies-loaded-from* nil)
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
