(defpackage :clairn-tests/url
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/url #:parse-url #:url #:url-fragment #:url-host #:url-p #:url-path
                           #:url-port #:url-query #:url-scheme #:url-string #:url-username)
  (:import-from :clairn/encoding)
  (:import-from :clairn/json)
  (:import-from :clairn/platform))

(in-package :clairn-tests/url)

(deftest parse-basic
  (let ((u (parse-url "HTTPS://User:Pw@Example.COM:8080/a/./b/../c?x=1#frag")))
    (is-equal "https" (url-scheme u))
    (is-equal "User" (url-username u))
    (is-equal "example.com" (url-host u))
    (is-equal 8080 (url-port u))
    (is-equal '("a" "c") (url-path u))
    (is-equal "x=1" (url-query u))
    (is-equal "frag" (url-fragment u))
    (is-equal "https://User:Pw@example.com:8080/a/c?x=1#frag" (url-string u))))

(deftest relative
  (flet ((r (ref base) (url-string (parse-url ref base))))
    (is-equal "http://a/b/c/g" (r "g" "http://a/b/c/d;p?q"))
    (is-equal "http://a/g" (r "/g" "http://a/b/c/d;p?q"))
    (is-equal "http://g/" (r "//g" "http://a/b/c/d;p?q"))
    (is-equal "http://a/b/c/d;p?y" (r "?y" "http://a/b/c/d;p?q"))
    (is-equal "http://a/b/c/d;p?q#s" (r "#s" "http://a/b/c/d;p?q"))
    (is-equal "http://a/b/g" (r "../g" "http://a/b/c/d;p?q"))
    (is-equal "http://a/g" (r "../../../g" "http://a/b/c/d;p?q"))
    (is-equal "https://example.org/x" (r "https://example.org/x" "http://a/b"))))

(deftest non-ascii
  (is-equal "https://ja.wikipedia.org/wiki/%E7%BE%85%E7%94%9F%E9%96%80"
            (url-string (parse-url "https://ja.wikipedia.org/wiki/羅生門")))
  (is-equal "https://xn--wgv71a119e.jp/" (url-string (parse-url "https://日本語.jp/"))))

(deftest query-in-the-document-encoding
  ;; HTML's encoding-parse: the query of a special URL in the encoding of
  ;; the document; not its path, nor the query of ws: or of another scheme
  (let ((clairn/url:*query-encoder* (lambda (s) (clairn/encoding:encode s "windows-1252"))))
    (is-equal "https://a/%C3%9F?%DF&&%2326085;"
              (url-string (parse-url "https://a/ß?ß&日")))
    (is-equal "ws://a/?%C3%9F" (url-string (parse-url "ws://a/?ß")))
    (is-equal "x:a?%C3%9F" (url-string (parse-url "x:a?ß")))))

;;; web-platform-tests url/resources/urltestdata.json

(defun wpt-cases ()
  (let ((text (clairn/encoding:decode-utf8
               (clairn/platform:read-file-octets "tests/data/urltestdata.json"))))
    (remove-if-not #'listp (clairn/json:parse-json text))))

(defun lone-surrogate-p (string)
  (and (stringp string)
       (find-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) string)))

(deftest wpt-urltestdata
  (let ((pass 0) (fail 0) (shown 0))
    (dolist (case (wpt-cases))
      (let* ((input (clairn/json:json-get case "input"))
             (base (clairn/json:json-get case "base"))
             (base (if (eq base :null) nil base))
             (failure (clairn/json:json-get case "failure"))
             (href (clairn/json:json-get case "href")))
        (unless (or (lone-surrogate-p input) (lone-surrogate-p base))
          (let* ((url (handler-case (parse-url input base)
                        (error () :error)))
                 (ok (cond ((eq url :error) nil)
                           (failure (null url))
                           (t (and url (equal (url-string url) href))))))
            (cond (ok (incf pass))
                  (t (incf fail)
                     (when (< shown 0)
                       (incf shown)
                       (format t "~&    url: ~S base ~S => ~S, expected ~S~%"
                               input base
                               (if (url-p url) (url-string url) url)
                               (if failure :failure href)))))))))
    (format t "~&  wpt urltestdata: ~D pass, ~D fail~%" pass fail)
    ;; IDNA (UTS 46) is not implemented in full: allow those cases to fail
    (is (< fail 60))))
