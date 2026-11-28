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
