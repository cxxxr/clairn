;;;; The wptserve substitution of scripts/wpt-run (src/wpt.lisp) and the
;;;; host resolver rules of the HTTP client.

(defpackage :clairn-tests/wpt
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/net/http #:*host-resolver-rules* #:map-host)
  (:import-from :clairn/wpt #:handler-response #:parse-headers-file #:pipe-headers #:pipe-status
                           #:sub-path-p #:substitute-template #:template-error #:wpt-host-p
                           #:wpt-port-p))

(in-package :clairn-tests/wpt)

(defparameter *page* "http://web-platform.test:8000/html/a/b.sub.html?x=1&y=a+b&x=2")

(defun sub (text &rest keys)
  (apply #'substitute-template text *page* keys))

(deftest wpt-sub-config
  (is-equal "web-platform.test" (sub "{{host}}"))
  (is-equal "8000 8001 8443" (sub "{{ports[http][0]}} {{ports[http][1]}} {{ports[https][0]}}"))
  (is-equal "www1.web-platform.test" (sub "{{domains[www1]}}"))
  (is-equal "www.www2.web-platform.test" (sub "{{domains[www.www2]}}"))
  (is-equal "xn--lve-6lad.web-platform.test" (sub "{{domains[élève]}}"))
  (is-equal "xn--n8j6ds53lwwkrqhv28a.web-platform.test" (sub "{{domains[天気の良い日]}}"))
  (is-equal "www.not-web-platform.test" (sub "{{hosts[alt][www]}}"))
  (is-equal "web-platform.test" (sub "{{hosts[][]}}"))
  (is-equal "nonexistent.web-platform.test" (sub "{{domains[nonexistent]}}")))

(deftest wpt-sub-request
  (is-equal "http://web-platform.test:8000" (sub "{{location[server]}}"))
  (is-equal "web-platform.test:8000|8000|/html/a/b.sub.html"
            (sub "{{location[host]}}|{{location[port]}}|{{location[path]}}"))
  (is-equal "?x=1&amp;y=a+b&amp;x=2" (sub "{{location[query]}}"))
  (is-equal "?x=1&y=a+b&x=2" (sub "{{location[query]}}" :escape :none))
  (is-equal "1|a b|" (sub "{{GET[x]}}|{{GET[y]}}|{{GET[z]}}"))
  (is-equal "text/x|none" (sub "{{headers[accept]}}|{{header_or_default(X-Test, none)}}"
                               :headers '(("Accept" . "text/x")))))

(deftest wpt-sub-variables-and-text
  (let ((out (sub "{{$id:uuid()}}={{$id}}")))
    (is (= 73 (length out)))
    (is-equal (subseq out 0 36) (subseq out 37)))
  (is-equal "a { b } {{ c" (sub "a { b } {{ c"))
  (is-equal "&lt;web-platform.test&gt;" (sub "&lt;{{host}}&gt;"))
  (is (handler-case (progn (sub "{{nothing}}") nil) (template-error () t)))
  (is-equal "/root/html/a/x.js|/root/common/y.js"
            (sub "{{fs_path(x.js)}}|{{fs_path(/common/y.js)}}" :root "/root/")))

(deftest wpt-origins
  (is (wpt-host-p "web-platform.test"))
  (is (wpt-host-p "www1.web-platform.test"))
  (is (wpt-host-p "www2.www.not-web-platform.test"))
  (is (not (wpt-host-p "example.com")))
  (is (wpt-port-p 8000))
  (is (wpt-port-p 8444))
  (is (not (wpt-port-p 80)))
  (is (sub-path-p "common/get-host-info.sub.js"))
  (is (not (sub-path-p "common/utils.js")))
  (is-equal '(("Content-Type" . "text/plain") ("X-A" . "b: c"))
            (parse-headers-file (format nil "Content-Type: text/plain~C~%X-A: b: c~%~%"
                                        #\Return))))

(deftest wpt-python-handlers
  (let ((oac "html/browsers/origin/origin-keyed-agent-clusters/resources/send-oac-header.py")
        (base "http://www1.web-platform.test:8000/html/browsers/origin/origin-keyed-agent-clusters/resources/send-oac-header.py"))
    (multiple-value-bind (status headers body)
        (handler-response oac (concat base "?header=%3F1&send-loaded-message="))
      (is (eql 200 status))
      (is-equal "?1" (cdr (assoc "origin-agent-cluster" headers :test #'string=)))
      (is-equal "text/html" (cdr (assoc "content-type" headers :test #'string=)))
      (is (search "send-header-page-script.mjs" body)))
    (multiple-value-bind (status headers) (handler-response oac base)
      (is (eql 200 status))
      (is (null (assoc "origin-agent-cluster" headers :test #'string=))))
    (multiple-value-bind (status headers)
        (handler-response oac (concat base "?header=%3F0&redirect-first="))
      (is (eql 302 status))
      (is-equal (concat "/" oac "?header=?0") (cdr (assoc "location" headers :test #'string=)))))
  ;; echo-content.py: the body of the request, its method and type
  (multiple-value-bind (status headers body)
      (handler-response "fetch/api/resources/echo-content.py"
                        "http://web-platform.test:8000/fetch/api/resources/echo-content.py"
                        :method "POST" :body "a=1"
                        :headers '(("Content-Type" . "application/x-www-form-urlencoded")))
    (is (eql 200 status))
    (is-equal "a=1" body)
    (is-equal '("POST" "3" "application/x-www-form-urlencoded" "text/plain")
              (mapcar (lambda (name) (cdr (assoc name headers :test #'string=)))
                      '("x-request-method" "x-request-content-length"
                        "x-request-content-type" "content-type"))))
  ;; xhr/resources/content.py: the body (or content=) with the charset of
  ;; response_charset_label=, and the method and query of the request
  (multiple-value-bind (status headers body)
      (handler-response "xhr/resources/content.py"
                        "http://web-platform.test:8000/xhr/resources/content.py?response_charset_label=utf-8"
                        :method "POST" :body "abc")
    (is (eql 200 status))
    (is-equal "abc" body)
    (is-equal '("text/plain;charset=utf-8" "POST" "response_charset_label=utf-8" "NO")
              (mapcar (lambda (name) (cdr (assoc name headers :test #'string=)))
                      '("content-type" "x-request-method" "x-request-query"
                        "x-request-content-type"))))
  (is-equal "x" (nth-value 2 (handler-response "xhr/resources/content.py"
                                               "http://web-platform.test:8000/xhr/resources/content.py?content=x")))
  ;; navigation-redirect-scope1.py (and scope2, out-scope): a redirect to
  ;; url=, else a page that tells its location
  (let ((name "service-workers/service-worker/resources/navigation-redirect-scope1.py")
        (base "https://web-platform.test:8443/service-workers/service-worker/resources/navigation-redirect-scope1.py"))
    (multiple-value-bind (status headers) (handler-response name (concat base "?url=https%3A%2F%2Fa.test%2F"))
      (is (eql 302 status))
      (is-equal "https://a.test/" (cdr (assoc "location" headers :test #'string=))))
    (multiple-value-bind (status headers body) (handler-response name base)
      (is (eql 200 status))
      (is-equal "text/html" (cdr (assoc "content-type" headers :test #'string=)))
      (is (search "location.href" body)))
    (is (eql 302 (handler-response name (concat base "?noLocationRedirect")))))
  (is (null (handler-response "a/unknown.py" "http://web-platform.test:8000/a/unknown.py")))
  ;; (the stash of fetch/api/resources: a value is taken once)
  (let ((base "http://web-platform.test:8000/fetch/api/resources/"))
    (is-equal "null" (nth-value 2 (handler-response "fetch/api/resources/stash-take.py" (concat base "stash-take.py?key=k1"))))
    (handler-response "fetch/api/resources/stash-put.py" (concat base "stash-put.py?key=k1&value=loaded"))
    (is-equal "\"loaded\"" (nth-value 2 (handler-response "fetch/api/resources/stash-take.py" (concat base "stash-take.py?key=k1"))))
    (is-equal "null" (nth-value 2 (handler-response "fetch/api/resources/stash-take.py" (concat base "stash-take.py?key=k1"))))))

(deftest wpt-pipe-headers
  ;; (wptserve's pipes) ?pipe=header(name,value) adds a header to the response
  (is-equal '(("content-security-policy" . "sandbox allow-scripts"))
            (pipe-headers "pipe=header(Content-Security-Policy,sandbox%20allow-scripts)"))
  (is-equal '(("a" . "x,y") ("b" . "1"))
            (pipe-headers "q=1&pipe=sub|header(A,x\\,y)|header(B,1)"))
  (is-equal nil (pipe-headers "pipe=sub"))
  (is-equal 204 (pipe-status "pipe=status(204)|header(Origin-Agent-Cluster,?1)"))
  (is-equal '(("origin-agent-cluster" . "?1"))
            (pipe-headers "pipe=status(204)|header(Origin-Agent-Cluster,?1)"))
  (is-equal nil (pipe-status "pipe=sub"))
  (is-equal nil (pipe-headers nil)))

(deftest wpt-cors-handlers
  ;; preflight.py: the stash of the token keeps whether a preflight came
  (let ((path "fetch/api/resources/preflight.py")
        (url "http://www1.web-platform.test:8000/fetch/api/resources/preflight.py?token=t1&allow_methods=PUT"))
    (multiple-value-bind (status headers)
        (handler-response path url :method "OPTIONS"
                                   :headers '(("Accept" . "*/*")
                                              ("Access-Control-Request-Method" . "PUT")))
      (is (eql 200 status))
      (is-equal "PUT" (cdr (assoc "access-control-allow-methods" headers :test #'string=))))
    (multiple-value-bind (status headers) (handler-response path url :method "PUT")
      (is (eql 200 status))
      (is-equal "1" (cdr (assoc "x-did-preflight" headers :test #'string=)))))
  ;; redirect.py: the query goes on, with the count
  (multiple-value-bind (status headers)
      (handler-response "fetch/api/resources/redirect.py"
                        "http://web-platform.test:8000/fetch/api/resources/redirect.py?redirect_status=307&location=http%3A%2F%2Fa.test%2Fx")
    (is (eql 307 status))
    (is-equal "http://a.test/x?redirect_status=307&location=http%3A%2F%2Fa.test%2Fx&count=1"
              (cdr (assoc "location" headers :test #'string=)))))

(deftest wpt-dispatcher-handlers
  ;; common/dispatcher/dispatcher.py: a queue of messages for each uuid
  (let ((path "common/dispatcher/dispatcher.py")
        (url "http://web-platform.test:8000/common/dispatcher/dispatcher.py?uuid=u-test-1"))
    (is-equal "not ready" (nth-value 2 (handler-response path url)))
    (is-equal "done" (nth-value 2 (handler-response path url :method "POST" :body "one")))
    (is-equal "done" (nth-value 2 (handler-response path url :method "POST" :body "two")))
    (is-equal "one" (nth-value 2 (handler-response path url)))
    (is-equal "two" (nth-value 2 (handler-response path url)))
    (is-equal "not ready" (nth-value 2 (handler-response path url)))
    (multiple-value-bind (status headers body)
        (handler-response path url :method "OPTIONS"
                                   :headers '(("Origin" . "http://www1.web-platform.test:8000")))
      (is (eql 200 status))
      (is-equal "" body)
      (is-equal "http://www1.web-platform.test:8000"
                (cdr (assoc "access-control-allow-origin" headers :test #'string=)))))
  ;; executor-window.py: the page of an executor of RemoteContextHelper
  (multiple-value-bind (status headers body)
      (handler-response "html/browsers/browsing-the-web/remote-context-helper/resources/executor-window.py"
                        "http://web-platform.test:8000/html/browsers/browsing-the-web/remote-context-helper/resources/executor-window.py?uuid=abc&script=%2Fa.js&startOn=pageshow"
                        :headers '(("Accept" . "text/html")))
    (is (eql 200 status))
    (is-equal "text/html" (cdr (assoc "content-type" headers :test #'string=)))
    (is (search "<base href=\"http://web-platform.test:8000/html/browsers/browsing-the-web/remote-context-helper/resources/executor-window.py?uuid=abc&amp;script=%2Fa.js&amp;startOn=pageshow\">" body))
    (is (search "<script src='/a.js'></script>" body))
    (is (search "window.__requestHeaders.append(\"accept\", \"text/html\");" body))
    (is (search "requestExecutor(\"abc\", 'pageshow');" body))))

(deftest host-resolver-rules
  (let ((*host-resolver-rules*
          (clairn/net/http::parse-host-resolver-rules
           "MAP *.web-platform.test 127.0.0.1, MAP web-platform.test 127.0.0.2")))
    (is-equal "127.0.0.1" (map-host "www1.web-platform.test"))
    (is-equal "127.0.0.1" (map-host "WWW.web-platform.test"))
    (is-equal "127.0.0.2" (map-host "web-platform.test"))
    (is-equal "example.com" (map-host "example.com"))))
