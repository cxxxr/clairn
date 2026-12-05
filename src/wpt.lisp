;;;; What web-platform-tests expects of its server (wptserve), for
;;;; scripts/wpt-run: the host names and ports of the test origins and the
;;;; template substitution of .sub. files ({{host}}, {{ports[http][0]}},
;;;; {{domains[www1]}}, {{location[host]}}, {{GET[name]}}, {{$id:uuid()}}, ...)
;;;; and the Python handlers (*.py) of the tests, written again in Lisp
;;;; (HANDLER-RESPONSE).
;;;; The names and ports are wptserve's defaults (tools/serve/serve.py); every
;;;; one of the host names reaches the same server.

(defpackage :clairn/wpt
  (:use :cl :clairn/util)
  (:import-from :clairn/url
                #:parse-url #:url-scheme #:url-host #:url-effective-port
                #:url-path-string #:url-query #:percent-decode-to-string #:url-string)
  (:export #:*browser-host* #:*alternate-host* #:+ports+
           #:wpt-domains #:wpt-host-p #:wpt-port-p
           #:sub-path-p #:substitute-template #:template-error
           #:parse-headers-file #:handler-response #:pipe-delay #:pipe-headers
           #:pipe-status))

(in-package :clairn/wpt)

(defvar *browser-host* "web-platform.test")

(defvar *alternate-host* "not-web-platform.test"
  "The host of {{hosts[alt][]}}: an origin of another site.")

(defparameter +ports+
  ;; wptserve picks the "auto" ports when it starts; these are fixed here
  '(("http" 8000 8001) ("https" 8443 8444) ("http-local" 8002) ("http-public" 8003)
    ("https-local" 8445) ("https-public" 8446) ("h2" 9000) ("ws" 8004) ("wss" 8447)
    ("webtransport-h3" 11000) ("websocket-h3" 11001) ("dns" 8053)))

(defparameter +subdomain-labels+
  ;; (label . its IDNA form)
  '(("www" . "www") ("www1" . "www1") ("www2" . "www2")
    ("天気の良い日" . "xn--n8j6ds53lwwkrqhv28a") ("élève" . "xn--lve-6lad")))

(defun subdomains (labels)
  "LABELS and every pair of them (A.B), as (name . IDNA name)."
  (append labels
          (loop for (a . ia) in labels
                append (loop for (b . ib) in labels
                             collect (cons (concat a "." b) (concat ia "." ib))))))

(defun wpt-domains (&optional (host *browser-host*))
  "The domains of HOST as wptserve's all_domains[...]: an alist from the
subdomain (\"\" for HOST itself) to the host name."
  (cons (cons "" host)
        (loop for (name . idna) in (append (subdomains +subdomain-labels+)
                                           (subdomains '(("nonexistent" . "nonexistent"))))
              collect (cons name (concat idna "." host)))))

(defun wpt-host-p (host)
  "True if HOST (a serialized host) is one of the test origins' host names."
  (and (stringp host)
       (or (member host (wpt-domains *browser-host*) :key #'cdr :test #'string=)
           (member host (wpt-domains *alternate-host*) :key #'cdr :test #'string=))
       t))

(defun wpt-port-p (port)
  (and (find port +ports+ :key #'rest :test #'member) t))

(defun sub-path-p (path)
  "True if wptserve substitutes templates in the file at PATH (a .sub. file)."
  (and (search ".sub." path) t))

;;; ---- the template language (wptserve's pipes.template)

(define-condition template-error (error)
  ((message :initarg :message :reader template-error-message))
  (:report (lambda (c s) (format s "template: ~A" (template-error-message c)))))

(defun template-fail (format &rest args)
  (error 'template-error :message (apply #'format nil format args)))

(defun word-char-p (c)
  (or (ascii-alphanumeric-p c) (char= c #\_)))

(defun tokenize (string)
  "The tokens of the inside of {{...}}: (:var name), (:ident name),
(:index key) and (:arguments list).  Like re.Scanner, it stops at the first
character no token matches."
  (let ((pos 0) (n (length string)) (tokens '()))
    (flet ((word-end (start)
             (or (position-if-not #'word-char-p string :start start) n)))
      (loop
        (when (>= pos n) (return))
        (let ((c (char string pos)))
          (cond
            ((and (char= c #\$) (< (1+ pos) n) (word-char-p (char string (1+ pos)))
                  (let ((end (word-end (1+ pos))))
                    (and (< end n) (char= (char string end) #\:))))
             (let ((end (word-end (1+ pos))))
               (push (list :var (subseq string pos end)) tokens)
               (setf pos (1+ end))))
            ((or (word-char-p c)
                 (and (char= c #\$) (< (1+ pos) n) (word-char-p (char string (1+ pos)))))
             (let ((end (word-end (1+ pos))))
               (push (list :ident (subseq string pos end)) tokens)
               (setf pos end)))
            ((and (char= c #\[) (position #\] string :start pos))
             (let* ((end (position #\] string :start pos))
                    (key (subseq string (1+ pos) end)))
               (push (list :index (if (and (plusp (length key)) (every #'ascii-digit-p key))
                                         (parse-integer key)
                                         key))
                     tokens)
               (setf pos (1+ end))))
            ((and (char= c #\() (position #\) string :start pos))
             (let* ((end (position #\) string :start pos))
                    (inside (subseq string (1+ pos) end)))
               (push (list :arguments
                           (if (zerop (length inside))
                               '()
                               (mapcar (lambda (s) (string-left-trim '(#\Space #\Tab #\Newline #\Return) s))
                                       (split-string inside #\,))))
                     tokens)
               (setf pos (1+ end))))
            (t (return))))))
    (nreverse tokens)))

(defun html-escape (string)
  "Python's html.escape(quote=True)."
  (with-output-to-string (out)
    (loop for c across string
          do (case c
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (#\' (write-string "&#x27;" out))
               (t (write-char c out))))))

(defun query-parameters (query)
  "The name/value pairs of the query string QUERY (form-urlencoded)."
  (when (and query (plusp (length query)))
    (loop for part in (split-string query #\&)
          when (plusp (length part))
            collect (let ((eq (position #\= part)))
                      (flet ((decode (s) (percent-decode-to-string (substitute #\Space #\+ s))))
                        (cons (decode (subseq part 0 eq))
                              (if eq (decode (subseq part (1+ eq))) "")))))))

(defun pipe-functions (query)
  "The functions of the ?pipe= of QUERY (wptserve's pipes), in order: a
list of (name argument...), as (\"header\" \"Name\" \"value\").  They are
separated by |; a backslash escapes a comma or a parenthesis in an argument."
  (let ((pipe (cdr (assoc "pipe" (query-parameters query) :test #'string=)))
        (functions '()))
    (when pipe
      (let ((i 0) (n (length pipe)))
        (loop while (< i n)
              do (let ((open (position #\( pipe :start i))
                        (bar (position #\| pipe :start i)))
                   (if (or (null open) (and bar (< bar open)))
                       ;; (a function without arguments: "sub")
                       (progn (push (list (string-trim " " (subseq pipe i (or bar n)))) functions)
                              (setf i (if bar (1+ bar) n)))
                       (let ((args '()) (current (make-string-output-stream)) (start i))
                         (setf i (1+ open))
                         (loop while (< i n)
                               do (let ((c (char pipe i)))
                                    (cond ((and (char= c #\\) (< (1+ i) n))
                                           (incf i)
                                           (write-char (char pipe i) current))
                                          ((char= c #\,)
                                           (push (get-output-stream-string current) args))
                                          ((char= c #\)) (return))
                                          (t (write-char c current))))
                                  (incf i))
                         (push (get-output-stream-string current) args)
                         (push (cons (string-trim " " (subseq pipe start open))
                                     (mapcar (lambda (a) (string-trim " " a)) (nreverse args)))
                               functions)
                         ;; (past the ")" and the "|" after it)
                         (setf i (let ((bar (position #\| pipe :start (min n (1+ i)))))
                                   (if bar (1+ bar) n))))))))
      (nreverse functions))))

(defun pipe-headers (query)
  "The headers that the header(name,value) pipes of the ?pipe= of QUERY
add (wptserve's pipes.header), names lowercase."
  (loop for (name . args) in (pipe-functions query)
        when (and (string= name "header") (>= (length args) 2))
          collect (cons (ascii-downcase (first args)) (second args))))

(defun pipe-status (query)
  "The status that a status(code) pipe of the ?pipe= of QUERY gives, or NIL."
  (loop for (name . args) in (pipe-functions query)
        when (and (string= name "status") args)
          return (parse-integer (first args) :junk-allowed t)))

(defun pipe-delay (query)
  "The seconds that the d<seconds> steps of a trickle(...) pipe of the
?pipe= of QUERY wait in all (0 without one)."
  (let ((total 0))
    (loop for (name . args) in (pipe-functions query)
          when (string= name "trickle")
            do (dolist (arg args)
                 (loop for start = 0 then (1+ end)
                       for end = (or (position #\: arg :start start) (length arg))
                       do (let ((step (strip-ascii-whitespace (subseq arg start end))))
                            (when (and (> (length step) 1) (char= (char step 0) #\d))
                              (let ((n (parse-integer step :start 1 :junk-allowed t)))
                                (when n (incf total n)))))
                       while (< end (length arg)))))
    total))

(defun random-uuid ()
  (let ((hex "0123456789abcdef"))
    (with-output-to-string (out)
      (dotimes (i 32)
        (when (member i '(8 12 16 20)) (write-char #\- out))
        (write-char (char hex (cond ((= i 12) 4)
                                    ((= i 16) (+ 8 (random 4)))
                                    (t (random 16))))
                    out)))))

(defun header-value (headers name)
  (cdr (assoc name headers :test #'ascii-equal)))

(defun dict (alist) (cons :dict alist))

(defun template-value (field url headers root)
  "The value of the template variable FIELD for a request for URL."
  (let ((port (url-effective-port url)))
    (cond
      ((string= field "uuid") (lambda () (random-uuid)))
      ((string= field "header_or_default")
       (lambda (name default) (or (header-value headers name) default)))
      ((string= field "fs_path")
       (lambda (path)
         (when (search ".." path) (template-fail "path outside the root: ~A" path))
         (let ((dir (let ((p (url-path-string url)))
                      (subseq p 0 (1+ (or (position #\/ p :from-end t) 0))))))
           (concat (or root "") (subseq (if (string-prefix-p "/" path) path (concat dir path)) 1)))))
      ((string= field "headers") (cons :headers headers))
      ((string= field "GET") (cons :get (query-parameters (url-query url))))
      ((string= field "hosts")
       (dict (list (cons "" (dict (wpt-domains *browser-host*)))
                   (cons "alt" (dict (wpt-domains *alternate-host*))))))
      ((string= field "domains") (dict (wpt-domains *browser-host*)))
      ((or (string= field "host") (string= field "browser_host")) *browser-host*)
      ((string= field "alternate_hosts") (dict (list (cons "alt" *alternate-host*))))
      ((string= field "ports")
       (dict (loop for (scheme . ports) in +ports+ collect (cons scheme (cons :list ports)))))
      ((string= field "location")
       (let ((scheme (url-scheme url)) (host (url-host url))
             (path (url-path-string url)))
         (dict (list (cons "server" (format nil "~A://~A:~D" scheme host port))
                     (cons "scheme" scheme)
                     (cons "host" (format nil "~A:~D" host port))
                     (cons "hostname" host)
                     (cons "port" port)
                     (cons "path" path)
                     (cons "pathname" path)
                     (cons "query" (concat "?" (or (url-query url) "")))))))
      ((string= field "url_base") "/")
      (t (template-fail "undefined variable ~A" field)))))

(defun index-value (value key)
  (flet ((missing () (template-fail "no ~S" key)))
    (cond ((and (consp value) (eq (car value) :dict))
           (let ((entry (assoc (princ-to-string key) (cdr value) :test #'string=)))
             (if entry (cdr entry) (missing))))
          ((and (consp value) (eq (car value) :list))
           (if (and (integerp key) (< -1 key (length (cdr value))))
               (nth key (cdr value))
               (missing)))
          ((and (consp value) (eq (car value) :headers))
           (or (header-value (cdr value) (princ-to-string key)) ""))
          ((and (consp value) (eq (car value) :get))
           ;; the first value; "" when there is none
           (or (cdr (assoc (princ-to-string key) (cdr value) :test #'string=)) ""))
          (t (missing)))))

(defun replace-one (inside variables url headers root)
  "The text of {{INSIDE}}."
  (let ((tokens (tokenize inside))
        (variable nil))
    (when (eq (first (first tokens)) :var)
      (setf variable (second (pop tokens))))
    (unless (eq (first (first tokens)) :ident)
      (template-fail "expected a name in {{~A}}" inside))
    (let* ((field (second (pop tokens)))
           (value (let ((v (assoc field variables :test #'string=)))
                    (if v (cdr v) (template-value field url headers root)))))
      (dolist (token tokens)
        (setf value (ecase (first token)
                      (:index (index-value value (second token)))
                      (:arguments
                       (if (functionp value)
                           (apply value (second token))
                           (template-fail "~A is not a function" field)))
                      ((:ident :var) (template-fail "unexpected ~A in {{~A}}"
                                                    (second token) inside)))))
      (unless (or (stringp value) (integerp value))
        (template-fail "{{~A}} is not a string" inside))
      (values (if (integerp value) (princ-to-string value) value)
              variable))))

(defun substitute-template (text url &key headers root (escape :html))
  "TEXT with each {{...}} replaced as wptserve's sub pipe does for a request
for URL (a string or a URL) with the request HEADERS (an alist).  ESCAPE is
:html (for markup) or :none.  ROOT is the directory of the tests (for
fs_path).  Signals TEMPLATE-ERROR when a variable is unknown."
  (let ((url (if (stringp url) (parse-url url) url))
        (variables '())
        (start 0))
    (with-output-to-string (out)
      (loop
        (let* ((open (search "{{" text :start2 start))
               (close (and open (position #\} text :start (+ open 2)))))
          (cond ((and open close (< (1+ close) (length text))
                      (char= (char text (1+ close)) #\}))
                 (write-string text out :start start :end open)
                 (multiple-value-bind (value variable)
                     (replace-one (subseq text (+ open 2) close) variables url headers root)
                   (when variable     ; "$id", used later as {{$id}}
                     (push (cons variable value) variables))
                   (write-string (if (eq escape :html) (html-escape value) value) out))
                 (setf start (+ close 2)))
                ((and open close)
                 ;; {{...} not followed by }: not a substitution
                 (write-string text out :start start :end (1+ close))
                 (setf start (1+ close)))
                (t
                 (write-string text out :start start)
                 (return))))))))

(defun parse-headers-file (text)
  "The (name . value) pairs of a wptserve .headers file."
  (loop for line in (split-string (remove #\Return text) #\Newline)
        for colon = (position #\: line)
        when (and colon (plusp (length (strip-ascii-whitespace line))))
          collect (cons (strip-ascii-whitespace (subseq line 0 colon))
                        (strip-ascii-whitespace (subseq line (1+ colon))))))

;;; ---- the Python handlers (*.py)
;;;
;;; wpt-run does not run Python: the handlers that the tests use are written
;;; here again, each as a function of the request (the URL and its headers)
;;; that returns the status, the response headers and the body.  A handler
;;; that is not here gets 501 from wpt-run.

(defun query-has-p (parameters name)
  (and (assoc name parameters :test #'string=) t))

(defun send-oac-header (url headers &key &allow-other-keys)
  "html/browsers/origin/origin-keyed-agent-clusters/resources/send-oac-header.py:
a page with the Origin-Agent-Cluster header of ?header= (none without it)
that answers the messages of helpers.mjs; ?redirect-first redirects (302)
to itself without that parameter first."
  (declare (ignore headers))
  (let ((get (query-parameters (url-query url))))
    (if (query-has-p get "redirect-first")
        (values 302
                (list (cons "location"
                            (with-output-to-string (out)
                              (write-string "/html/browsers/origin/origin-keyed-agent-clusters/resources/send-oac-header.py?" out)
                              (let ((pieces '()))
                                (when (query-has-p get "header")
                                  (push (concat "header=" (cdr (assoc "header" get :test #'string=)))
                                        pieces))
                                (when (query-has-p get "send-loaded-message")
                                  (push "send-loaded-message" pieces))
                                (format out "~{~A~^&~}" (nreverse pieces))))))
                "")
        (values 200
                (append (and (query-has-p get "header")
                             (list (cons "origin-agent-cluster"
                                         (cdr (assoc "header" get :test #'string=)))))
                        (list (cons "content-type" "text/html")))
                "
    <!DOCTYPE html>
    <meta charset=\"utf-8\">
    <title>Helper page for origin-keyed agent cluster tests</title>

    <body>
    <script type=\"module\" src=\"send-header-page-script.mjs\"></script>
    "))))

(defun redirect (url headers &key &allow-other-keys)
  "common/redirect.py: a redirect (?status=, 302 without it) to ?location=."
  (declare (ignore headers))
  (let ((get (query-parameters (url-query url))))
    (values (or (parse-integer (or (cdr (assoc "status" get :test #'string=)) "")
                               :junk-allowed t)
                302)
            (list (cons "location" (or (cdr (assoc "location" get :test #'string=)) ""))
                  (cons "content-type" "text/plain"))
            "")))

(defun echo-content (url headers &key (method "GET") body &allow-other-keys)
  "fetch/api/resources/echo-content.py: the body of the request as text/plain,
with its method, Content-Length and Content-Type in X-Request-* headers."
  (declare (ignore url))
  (flet ((header (name)
           (or (cdr (assoc name headers :test #'ascii-equal)) "NO")))
    (let ((body (or body "")))
      (values 200
              (list (cons "x-request-method" method)
                    (cons "x-request-content-length"
                          (if (plusp (length body))
                              (princ-to-string (length body))
                              (header "Content-Length")))
                    (cons "x-request-content-type" (header "Content-Type"))
                    (cons "content-type" "text/plain"))
              body))))

(defun xhr-content (url headers &key (method "GET") body &allow-other-keys)
  "xhr/resources/content.py: the content= of the query, or the body of the
request, as text/plain (with the charset of response_charset_label=), with
the method, the query, Content-Length and Content-Type in X-Request-*
headers."
  (let* ((query (url-query url))
         (get (query-parameters query))
         (charset (cdr (assoc "response_charset_label" get :test #'string=)))
         (content (cdr (assoc "content" get :test #'string=))))
    (flet ((header (name)
             (or (cdr (assoc name headers :test #'ascii-equal)) "NO")))
      (values 200
              (list (cons "content-type"
                          (if charset (concatenate 'string "text/plain;charset=" charset) "text/plain"))
                    (cons "x-request-method" method)
                    (cons "x-request-query" (if (plusp (length query)) query "NO"))
                    (cons "x-request-content-length" (header "Content-Length"))
                    (cons "x-request-content-type" (header "Content-Type")))
              (or content body "")))))

;;; ---- the stash (wptserve's request.server.stash): what one request of
;;; a test leaves for another, by a token

(defvar *stash* (make-hash-table :test 'equal))

(defun stash-put (key value)
  (setf (gethash key *stash*) value))

(defun stash-take (key)
  "The value put under KEY, which is taken away; NIL when there is none."
  (and key
       (multiple-value-bind (value found) (gethash key *stash*)
         (when found (remhash key *stash*))
         value)))

(defun param (get name)
  "The first value of the query parameter NAME (request.GET[name]), or NIL."
  (cdr (assoc name get :test #'string=)))

(defun lowercase-headers (headers)
  (mapcar (lambda (h) (cons (ascii-downcase (car h)) (cdr h))) headers))

(defun form-encode (string)
  "Python's urllib.parse.quote_plus of STRING (UTF-8)."
  (with-output-to-string (out)
    (loop for byte across (string-to-utf8 string)
          for c = (code-char byte)
          do (cond ((= byte 32) (write-char #\+ out))
                   ((and (< byte 128) (or (ascii-alphanumeric-p c) (find c "_.-~")))
                    (write-char c out))
                   (t (format out "%~2,'0X" byte))))))

(defun body-string (body)
  (cond ((null body) "")
        ((stringp body) body)
        (t (octets-to-latin1 body))))

(defun json-string (string)
  "STRING as a JSON string literal (Python's json.dumps)."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for c across string
          for code = (char-code c)
          do (case c
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (#\Tab (write-string "\\t" out))
               (t (if (or (< code 32) (> code 126))
                      (if (> code #xffff)
                          (let ((v (- code #x10000)))
                            (format out "\\u~(~4,'0X~)\\u~(~4,'0X~)"
                                    (+ #xd800 (ash v -10)) (+ #xdc00 (logand v #x3ff))))
                          (format out "\\u~(~4,'0X~)" code))
                      (write-char c out)))))
    (write-char #\" out)))

(defun json-object (alist)
  "The JSON object of ALIST: string keys to values that are strings,
integers or JSON texts (:json text)."
  (format nil "{~{~A~^, ~}}"
          (loop for (key . value) in alist
                collect (format nil "~A: ~A" (json-string key)
                                (cond ((stringp value) (json-string value))
                                      ((integerp value) (princ-to-string value))
                                      ((and (consp value) (eq (car value) :json)) (cdr value))
                                      (t "null"))))))

;;; fetch/api/resources

(defun fetch-preflight (url headers &key (method "GET") &allow-other-keys)
  "fetch/api/resources/preflight.py: Access-Control-Allow-* by the query
(?origin=, ?credentials, ?allow_headers= ...); the stash of ?token= tells
whether a preflight came (x-did-preflight) and with what headers."
  (let* ((get (query-parameters (url-query url)))
         (token (param get "token"))
         (data (or (stash-take token)
                   (list :control-request-headers "" :preflight "0" :preflight-referrer ""
                         :preflight-user-agent "" :options-count 0 :fail-next nil)))
         (out (list (cons "content-type" "text/plain"))))
    (flet ((add (name value) (setf out (append out (list (cons name value)))))
           (put () (when token (stash-put token data))))
      (if (and (string/= method "OPTIONS") (getf data :fail-next))
          (setf (getf data :fail-next) nil)
          (if (param get "origin")
              (dolist (origin (split-string-by (param get "origin") ", "))
                (add "access-control-allow-origin" origin))
              (add "access-control-allow-origin" "*")))
      (cond
        ((param get "clear-stash")
         (values 200 out (if (equal (getf data :preflight) "1") "1" "0")))
        ((param get "options-count")
         (put)
         (values 200 out (princ-to-string (getf data :options-count))))
        ((param get "fail-next")
         (setf (getf data :fail-next) t)
         (put)
         (values 200 out "1"))
        (t
         (when (param get "credentials") (add "access-control-allow-credentials" "true"))
         (cond
           ((string= method "OPTIONS")
            (cond
              ((not (header-value headers "Access-Control-Request-Method"))
               (values 400 out "ERROR: No access-control-request-method in preflight!"))
              ((not (equal (header-value headers "Accept") "*/*"))
               (values 400 out "ERROR: Invalid access in preflight!"))
              (t
               (when (param get "control_request_headers")
                 (setf (getf data :control-request-headers)
                       (or (header-value headers "Access-Control-Request-Headers") :none)))
               (when (param get "max_age") (add "access-control-max-age" (param get "max_age")))
               (when (param get "allow_headers")
                 (add "access-control-allow-headers" (param get "allow_headers")))
               (when (param get "allow_methods")
                 (add "access-control-allow-methods" (param get "allow_methods")))
               (setf (getf data :preflight) "1"
                     (getf data :preflight-referrer) (or (header-value headers "Referer") "")
                     (getf data :preflight-user-agent) (or (header-value headers "User-Agent") ""))
               (incf (getf data :options-count))
               (put)
               (values (or (parse-integer (or (param get "preflight_status") "") :junk-allowed t)
                           200)
                       out ""))))
           ((and (param get "checkUserAgentHeaderInPreflight")
                 (not (equal (header-value headers "User-Agent")
                             (getf data :preflight-user-agent))))
            (values 400 out "ERROR: No user-agent header in preflight"))
           (t
            (add "access-control-expose-headers"
                 "x-did-preflight, x-control-request-headers, x-referrer, x-preflight-referrer, x-origin")
            (add "x-did-preflight" (getf data :preflight))
            (unless (eq (getf data :control-request-headers) :none)
              (add "x-control-request-headers" (getf data :control-request-headers)))
            (add "x-preflight-referrer" (getf data :preflight-referrer))
            (add "x-referrer" (or (header-value headers "Referer") ""))
            (add "x-origin" (or (header-value headers "Origin") ""))
            (put)
            (values 200 out ""))))))))

(defun split-string-by (string separator)
  "STRING split at each SEPARATOR (a string)."
  (loop with start = 0
        for pos = (search separator string :start2 start)
        collect (subseq string start pos)
        while pos
        do (setf start (+ pos (length separator)))))

(defun fetch-redirect (url headers &key (method "GET") body &allow-other-keys)
  "fetch/api/resources/redirect.py: a redirect (?redirect_status=, 302) to
?location=, with the parameters of the query and &count=N added (unless
?simple); the stash of ?token= counts the redirects and preflights, and
?max_count= ends the redirects with the count."
  (let* ((get (query-parameters (url-query url)))
         (post (and (stringp (body-string body))
                    (query-parameters (body-string body))))
         (token (param get "token"))
         (data (or (stash-take token) (list :count 0 :preflight "0")))
         (out (list (cons "content-type" "text/plain") (cons "cache-control" "no-cache")
                    (cons "pragma" "no-cache")))
         (status 302))
    (flet ((add (name value) (setf out (append out (list (cons name value))))))
      (let ((origin (header-value headers "Origin")))
        (if origin
            (progn (add "access-control-allow-origin" origin)
                   (add "access-control-allow-credentials" "true"))
            (add "access-control-allow-origin" "*")))
      (when (string= method "OPTIONS")
        (when (param get "allow_headers")
          (add "access-control-allow-headers" (param get "allow_headers")))
        (setf (getf data :preflight) "1")
        (unless (param get "redirect_preflight")
          (when token (stash-put token data))
          (return-from fetch-redirect (values 200 out ""))))
      (let ((s (or (param get "redirect_status") (param post "redirect_status"))))
        (when s (setf status (or (parse-integer s :junk-allowed t) 302))))
      (incf (getf data :count))
      (let ((location (param get "location")))
        (when location
          (unless (param get "simple")
            (let* ((colon (position #\: location))
                   (scheme (and colon
                                (every (lambda (c) (or (ascii-alphanumeric-p c) (find c "+-.")))
                                       (subseq location 0 colon))
                                (ascii-downcase (subseq location 0 colon)))))
              (when (or (null scheme) (string= scheme "http") (string= scheme "https"))
                (setf location
                      (with-output-to-string (o)
                        (write-string location o)
                        (write-string (if (find #\? location) "&" "?") o)
                        (format o "~{~A~^&~}"
                                (loop for (k . v) in (remove-duplicates get :key #'car
                                                                            :test #'string=
                                                                            :from-end t)
                                      collect (concat (form-encode k) "=" (form-encode v))))
                        (format o "&count=~D" (getf data :count)))))))
          (add "location" location)))
      (when (param get "redirect_referrerpolicy")
        (add "referrer-policy" (param get "redirect_referrerpolicy")))
      (when token
        (stash-put token data)
        (let ((max (param get "max_count")))
          (when (and max (> (getf data :count) (parse-integer max :junk-allowed t)))
            (return-from fetch-redirect
              (values 200 '() (princ-to-string (1- (getf data :count))))))))
      (values status out ""))))

(defun clean-stash (url headers &key &allow-other-keys)
  "fetch/api/resources/clean-stash.py: \"1\" when ?token= had something in
the stash (taken), else \"0\"."
  (declare (ignore headers))
  (let ((token (param (query-parameters (url-query url)) "token")))
    (multiple-value-bind (value found) (gethash token *stash*)
      (declare (ignore value))
      (remhash token *stash*)
      (values 200 '() (if found "1" "0")))))

(defun inspect-headers (url headers &key &allow-other-keys)
  "fetch/api/resources/inspect-headers.py: the request headers of
?headers=a|b as x-request-a ...; ?cors allows every origin."
  (let* ((get (query-parameters (url-query url)))
         (checked (and (param get "headers") (split-string (param get "headers") #\|)))
         (out '()))
    (flet ((add (name value) (setf out (append out (list (cons name value))))))
      (dolist (name checked)
        (let ((value (header-value headers name)))
          (when value (add (ascii-downcase (concat "x-request-" name)) value))))
      (when (param get "cors")
        (add "access-control-allow-origin" (or (header-value headers "Origin") "*"))
        (add "access-control-allow-credentials" "true")
        (add "access-control-allow-methods" "GET, POST, HEAD")
        (add "access-control-expose-headers"
             (format nil "~{x-request-~A~^, ~}" checked))
        (add "access-control-allow-headers"
             (or (param get "allow_headers")
                 (format nil "~{~A~^, ~}" (mapcar (lambda (h) (ascii-downcase (car h))) headers)))))
      (add "content-type" "text/plain")
      (values 200 out ""))))

(defun fetch-method (url headers &key (method "GET") body &allow-other-keys)
  "fetch/api/resources/method.py: the method and content headers of the
request in x-request-* headers, its body as the body; ?cors allows CORS."
  (let ((get (query-parameters (url-query url))))
    (flet ((h (name) (or (header-value headers name) "NO")))
      (values 200
              (append (and (param get "cors")
                           '(("access-control-allow-origin" . "*")
                             ("access-control-allow-credentials" . "true")
                             ("access-control-allow-methods" . "GET, POST, PUT, FOO")
                             ("access-control-allow-headers" . "x-test, x-foo")
                             ("access-control-expose-headers" . "x-request-method")))
                      (list (cons "x-request-method" method)
                            (cons "x-request-content-type" (h "Content-Type"))
                            (cons "x-request-content-length" (h "Content-Length"))
                            (cons "x-request-content-encoding" (h "Content-Encoding"))
                            (cons "x-request-content-language" (h "Content-Language"))
                            (cons "x-request-content-location" (h "Content-Location"))))
              (or body "")))))

(defun redirect-on-second-visit (url headers &key &allow-other-keys)
  "navigation-api/navigation-history-entry/resources/redirect-on-second-visit.py:
a page the first time for ?key=, then a redirect to ?location=."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (key (list :second-visit (or (param get "key") "")))
         (visited (stash-take key)))
    (stash-put key t)
    (if visited
        (values 302 (list (cons "location" (or (param get "location") ""))
                          (cons "cache-control" "no-cache, no-store, must-revalidate")
                          (cons "content-type" "text/html"))
                "redirect_body")
        (values 200 '(("cache-control" . "no-cache, no-store, must-revalidate")
                      ("content-type" . "text/html"))
                "<!doctype html><body>first visit</body>"))))

(defun redirect-empty-location (url headers &key &allow-other-keys)
  "fetch/api/resources/redirect-empty-location.py: a redirect (?status=,
302) with an empty Location."
  (declare (ignore headers))
  (values (or (parse-integer (or (param (query-parameters (url-query url)) "status") "")
                             :junk-allowed t)
              302)
          '(("location" . ""))
          ""))

;;; service-workers/service-worker/resources

(defun cookie-value (headers name)
  "The value of the cookie NAME in the Cookie header of HEADERS, or NIL."
  (let ((cookie (header-value headers "Cookie")))
    (and cookie
         (loop for part in (split-string cookie #\;)
               for item = (strip-ascii-whitespace part)
               for eq = (position #\= item)
               when (and eq (string= (subseq item 0 eq) name))
                 return (subseq item (1+ eq))))))

(defparameter +png-image+
  ;; the 16x16 PNG of fetch-access-control.py
  "iVBORw0KGgoAAAANSUhEUgAAABAAAAAQCAYAAAAf8/9hAAAAAXNSR0IArs4c6QAAAARnQU1BAACxjwv8YQUAAAAJcEhZcwAADsQAAA7EAZUrDhsAAAAhSURBVDhPY3wro/KfgQLABKXJBqMGjBoAAqMGDLwBDAwAEsoCTFWunmQAAAAASUVORK5CYII=")

(defun base64-decode (string)
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (bytes '()) (bits 0) (count 0))
    (loop for c across string
          for v = (position c alphabet)
          when v
            do (setf bits (logior (ash (logand bits #xffff) 6) v))
               (incf count 6)
               (when (>= count 8)
                 (decf count 8)
                 (push (logand (ash bits (- count)) #xff) bytes)))
    (coerce (nreverse bytes) '(vector (unsigned-byte 8)))))

(defun partial-content-range (headers length)
  "The first and last byte that ?PartialContent of fetch-access-control.py
answers: the Range of HEADERS, but only the first byte for none or for
bytes=0- (the client is to ask for the rest)."
  (let* ((range (header-value headers "Range"))
         (spec (and range (string-prefix-p "bytes=" range) (subseq range 6)))
         (dash (and spec (position #\- spec)))
         (from (and dash (parse-integer spec :end dash :junk-allowed t)))
         (to (and dash (parse-integer spec :start (1+ dash) :junk-allowed t)))
         (start (or from 0))
         (end (cond ((null dash) start)
                    (to to)
                    ((eql from 0) start)
                    (t (1- length)))))
    (values (min start (1- length)) (min (max end start) (1- length)))))

(defun fetch-access-control (url headers &key (method "GET") body &allow-other-keys)
  "service-workers/service-worker/resources/fetch-access-control.py: the
Access-Control-Allow-* of ?ACAOrigin=, ?ACAHeaders=, ?ACAMethods=,
?ACACredentials= and ?ACEHeaders=; a PNG for ?PNGIMAGE, a video for ?VIDEO
(?mp4: MP4, else WebM), 401 for ?AuthFail
(and ?Auth without Basic credentials), else a script that calls report()
with the request (method, headers, GET, POST, body, username, password,
cookie)."
  (let* ((get (query-parameters (url-query url)))
         (body (body-string body))
         (user nil) (password nil)
         (out (cons (cons "x-serviceworker-serverheader" "SetInTheServer")
                    (access-control-query-headers get))))
    (multiple-value-setq (user password) (basic-credentials headers))
    (flet ((add (name value) (setf out (append out (list (cons name value))))))
      (cond
        ((or (and (param get "Auth") (not (present-p user))) (param get "AuthFail"))
         (add "www-authenticate" "Basic realm=\"Restricted\"")
         (values 401 out "Authentication canceled"))
        ((param get "PNGIMAGE")
         (add "content-type" "image/png")
         (values 200 out (base64-decode +png-image+)))
        ((param get "VIDEO")
         (let* ((mp4 (param get "mp4"))
                (data (read-test-file-octets (if mp4 "media/movie_5.mp4" "media/movie_5.webm"))))
           (add "content-type" (if mp4 "video/mp4" "video/webm"))
           (if (param get "PartialContent")
               (multiple-value-bind (start end) (partial-content-range headers (length data))
                 (add "accept-ranges" "bytes")
                 (add "content-length" (format nil "~D" (- (1+ end) start)))
                 (add "content-range" (format nil "bytes ~D-~D/~D" start end (length data)))
                 (values 206 out (subseq data start (1+ end))))
               (values 200 out data))))
        (t
         (let ((post (and (search "application/x-www-form-urlencoded"
                                  (or (header-value headers "Content-Type") ""))
                          (query-parameters body))))
           (values 200 out
                   (format nil "report( ~A )"
                           (json-object
                            (list (cons "jsonpResult" "success")
                                  (cons "method" method)
                                  (cons "headers"
                                        (cons :json (json-object
                                                     (remove-duplicates
                                                      (lowercase-headers headers)
                                                      :key #'car :test #'string= :from-end t))))
                                  (cons "body" body)
                                  (cons "files" (cons :json "[]"))
                                  (cons "GET" (cons :json (json-object
                                                           (remove-duplicates
                                                            get :key #'car :test #'string=
                                                                :from-end t))))
                                  (cons "POST" (cons :json (json-object
                                                            (remove-duplicates
                                                             post :key #'car :test #'string=
                                                                  :from-end t))))
                                  (cons "username" (if (present-p user) user "undefined"))
                                  (cons "password" (if (present-p user) password "undefined"))
                                  (cons "cookie" (or (cookie-value headers "cookie")
                                                     "undefined"))))))))))))

(defun access-control-query-headers (get)
  "The Access-Control-* headers of ?ACAOrigin=a,b, ?ACAHeaders=,
?ACAMethods=, ?ACACredentials= and ?ACEHeaders= (the service worker tests)."
  (append (and (param get "ACAOrigin")
               (mapcar (lambda (item) (cons "access-control-allow-origin" item))
                       (split-string (param get "ACAOrigin") #\,)))
          (loop for (suffix . name) in '(("Headers" . "headers") ("Methods" . "methods")
                                         ("Credentials" . "credentials"))
                for value = (param get (concat "ACA" suffix))
                when value collect (cons (concat "access-control-allow-" name) value))
          (and (param get "ACEHeaders")
               (list (cons "access-control-expose-headers" (param get "ACEHeaders"))))))

(defun sw-redirect (url headers &key &allow-other-keys)
  "service-workers/service-worker/resources/redirect.py (and scope1/): a redirect
(?Status=, 302) to ?Redirect=, with the Access-Control-* of the query."
  (declare (ignore headers))
  (let ((get (query-parameters (url-query url))))
    (values (or (parse-integer (or (param get "Status") "") :junk-allowed t) 302)
            (cons (cons "location" (or (param get "Redirect") ""))
                  (access-control-query-headers get))
            "")))

(defun sw-direct (url headers &key (method "GET") &allow-other-keys)
  "service-workers/service-worker/resources/direct.py: \"Network with METHOD
request\" (a 204 with ?server_no_content, a 404 with ?server_not_found;
0.2 seconds later with ?server_slow)."
  (declare (ignore headers))
  (let ((query (or (url-query url) "")))
    (flet ((has (word) (search word query)))
      ;; (the handlers run away from the main flow)
      (when (has "server_slow") (sleep 0.2))
      (values (cond ((has "server_no_content") 204) ((has "server_not_found") 404) (t 200))
              '(("content-type" . "text/plain"))
              (if (has "server_not_found")
                  "Not Found"
                  (format nil "Network with ~A request" method))))))

(defun sw-navigation-redirect (url headers &key &allow-other-keys)
  "service-workers/service-worker/resources/navigation-redirect-{scope1,
scope2,out-scope}.py: a redirect (302) to ?url=, else a page that answers
a message with its location.href (a 302 without Location with
?noLocationRedirect)."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (to (param get "url")))
    (if to
        (values 302 (list (cons "location" to)) "")
        (values (if (param get "noLocationRedirect") 302 200)
                (list (cons "content-type" "text/html"))
                (format nil "<!DOCTYPE html>~%<script>~%onmessage = event => {~%  ~
window.parent.postMessage({id: event.data.id, result: location.href}, '*');~%};~%</script>~%")))))

;;; xhr/resources (the CORS tests)

(defun js-quote (string)
  "STRING with its backslashes and single quotes escaped (inside '...')."
  (with-output-to-string (out)
    (loop for c across string
          do (when (member c '(#\\ #\')) (write-char #\\ out))
             (write-char c out))))

(defun navigation-headers-server (url headers &key &allow-other-keys)
  "service-workers/service-worker/resources/navigation-headers-server.py: a
page that posts its request's Origin, Referer and Sec-Fetch-* to its parent
when loaded."
  (declare (ignore url))
  (flet ((value (name) (js-quote (or (header-value headers name) "not set"))))
    (values 200 (list (cons "content-type" "text/html"))
            (format nil "<script>~%self.addEventListener('load', evt => {~%  ~
self.parent.postMessage({ origin: '~A', referer: '~A', 'sec-fetch-site': '~A', ~
'sec-fetch-mode': '~A', 'sec-fetch-dest': '~A' });~%});~%</script>"
                    (value "origin") (value "referer") (value "sec-fetch-site")
                    (value "sec-fetch-mode") (value "sec-fetch-dest")))))

(defun preload-redirect-scope (url headers &key &allow-other-keys)
  "service-workers/service-worker/navigation-preload/resources/redirect-scope.py:
OK for ?base, else the redirect of ?type= (normal, no-location,
no-location-with-body, redirect-to-scope{,2,3})."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (type (param get "type"))
         (custom '("custom-header" . "hello")))
    (flet ((to (location &rest more)
             (values 302 (cons (cons "location" location) more) "")))
      (cond ((param get "base") (values 200 '(("content-type" . "text/html")) "OK"))
            ((equal type "normal") (to "redirect-redirected.html" custom))
            ((equal type "no-location")
             (values 302 (list '("content-type" . "text/html") custom) ""))
            ((equal type "no-location-with-body")
             (values 302 (list '("content-type" . "text/html") custom) "<body>BODY</body>"))
            ((equal type "redirect-to-scope") (to "redirect-scope.py?type=redirect-to-scope2"))
            ((equal type "redirect-to-scope2") (to "redirect-scope.py?type=redirect-to-scope3"))
            ((equal type "redirect-to-scope3") (to "redirect-redirected.html" custom))
            (t (server-error))))))

(defun preload-chunked-scope (url headers &key &allow-other-keys)
  "navigation-preload/resources/chunked-encoding-scope.py: 0 to 9 (sent in
chunks there; the transport of the handlers has no chunks)."
  (declare (ignore url headers))
  (values 200 '(("content-type" . "text/html; charset=UTF-8")) "0123456789"))

(defun preload-request-headers-scope (url headers &key &allow-other-keys)
  "navigation-preload/resources/request-headers-scope.py: the headers of the
request as JSON, {NAME (upper case): [value, ...]}."
  (declare (ignore url))
  (let ((names (remove-duplicates (mapcar (lambda (h) (ascii-upcase (car h))) headers)
                                  :test #'string= :from-end t)))
    (values 200 '(("content-type" . "text/html"))
            (format nil "{~{~A~^, ~}}"
                    (mapcar (lambda (name)
                              (format nil "~A: [~{~A~^, ~}]" (json-string name)
                                      (loop for (n . v) in headers
                                            when (string= (ascii-upcase n) name)
                                              collect (json-string v))))
                            names)))))

(defun allow-origin (headers &optional credentials)
  "Access-Control-Allow-Origin with the Origin of the request (none when it
has none), and Access-Control-Allow-Credentials: true when CREDENTIALS."
  (append (let ((origin (header-value headers "Origin")))
            (and origin (list (cons "access-control-allow-origin" origin))))
          (and credentials (list (cons "access-control-allow-credentials" "true")))))

(defun server-error ()
  "What wptserve answers when a handler raises an exception."
  (values 500 '(("content-type" . "text/plain")) "Internal Server Error"))

(defun stash-state (token)
  "The state left under TOKEN (taken away), \"Uninitialized\" when there is
none or it is empty (getState of the xhr handlers)."
  (let ((state (stash-take token)))
    (if (or (null state) (equal state "")) "Uninitialized" state)))

(defun present-p (value)
  "Whether the header VALUE is there and not empty (Python's truth of it)."
  (and value (plusp (length value))))

(defun request-cookie-names (headers)
  "The names of the cookies in the Cookie header (request.cookies)."
  (let ((cookie (header-value headers "Cookie")))
    (and cookie
         (loop for part in (split-string cookie #\;)
               for item = (strip-ascii-whitespace part)
               for eq = (position #\= item)
               when (and eq (plusp eq)) collect (subseq item 0 eq)))))

(defun cookie-date (universal-time)
  "UNIVERSAL-TIME as the date of Expires (Wdy, DD Mon YYYY HH:MM:SS GMT)."
  (multiple-value-bind (s m h day month year weekday) (decode-universal-time universal-time 0)
    (format nil "~A, ~2,'0D ~A ~D ~2,'0D:~2,'0D:~2,'0D GMT"
            (nth weekday '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
            day (nth (1- month) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug"
                                  "Sep" "Oct" "Nov" "Dec"))
            year h m s)))

(defun set-cookie-header (name value seconds)
  "The Set-Cookie of wptserve's response.set_cookie(NAME, VALUE, expires=
timedelta(seconds=SECONDS))."
  (cons "set-cookie" (format nil "~A=~A; Path=/; Expires=~A" name value
                             (cookie-date (+ (get-universal-time) seconds)))))

(defun track-cors-tester (url headers &key (method "GET") &allow-other-keys)
  "html/semantics/embedded-content/media-elements/track/track-element/cors/
support/cors-tester.py: a WebVTT file (or a redirect to ?redirect=) that
logs the Origin header and the cookie ?id= of each request in the stash of
?id=; ?read gives the log, ?cleanup empties it, ?delete-cookie deletes the
cookie."
  (let* ((get (query-parameters (url-query url)))
         (id (param get "id"))
         (out '()))
    (cond
      ((string/= method "GET") (values 400 '() "Method was not GET"))
      ((not id) (values 400 '() "No id"))
      ((param get "read")
       (let ((data (stash-take id)))
         (if data
             (values 200 '(("content-type" . "text/plain")) data)
             (values 404 '() "Tried to read data not yet set"))))
      ((param get "cleanup") (stash-take id) (values 200 '() "OK"))
      ((param get "delete-cookie")
       (values 200 (list '("content-type" . "text/plain") (set-cookie-header id "" -86400)) "OK"))
      (t
       (when (param get "origin")
         (setf out (list (cons "access-control-allow-origin" (param get "origin"))
                         '("access-control-allow-credentials" . "true"))))
       (let ((line (format nil "cors = ~A | cookie = ~A"
                            (or (header-value headers "Origin") "no")
                            (or (cookie-value headers id) "no")))
              (data (stash-take id)))
         (stash-put id (if data (format nil "~A~%~A" data line) line)))
       (if (param get "redirect")
           (values 302 (append out (list (cons "location" (param get "redirect")))) "")
           (values 200 out (format nil "WEBVTT~%~%00:00:00.000 --> 00:00:10.000~%Test")))))))

(defun xhr-basic-allow (url headers &key &allow-other-keys)
  "xhr/resources/access-control-basic-allow.py: allows the origin of the
request, with credentials."
  (declare (ignore url))
  (values 200 (cons (cons "content-type" "text/plain") (allow-origin headers t))
          "PASS: Cross-domain access allowed."))

(defun xhr-basic-allow-star (url headers &key &allow-other-keys)
  "xhr/resources/access-control-basic-allow-star.py: allows every origin (*)."
  (declare (ignore url headers))
  (values 200 '(("content-type" . "text/plain") ("access-control-allow-origin" . "*"))
          "PASS: Cross-domain access allowed."))

(defun xhr-basic-allow-no-credentials (url headers &key &allow-other-keys)
  "xhr/resources/access-control-basic-allow-no-credentials.py: allows the
origin of the request, without credentials."
  (declare (ignore url))
  (values 200 (cons (cons "content-type" "text/plain") (allow-origin headers))
          "PASS: Cross-domain access allowed."))

(defun xhr-reset-token (url headers &key &allow-other-keys)
  "xhr/resources/reset-token.py: empties the stash of ?token=."
  (let ((token (param (query-parameters (url-query url)) "token")))
    (if token
        (progn (stash-put token "")
               (values 200 (allow-origin headers) "PASS"))
        (server-error))))

(defun xhr-preflight-denied (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-preflight-denied.py: a preflight that is
answered without allowing the method; the stash of ?token= tells whether
the request after it came (?command=reset, ?command=complete)."
  (let* ((get (query-parameters (url-query url)))
         (token (param get "token"))
         (state (stash-state token))
         (command (param get "command"))
         (out (append '(("cache-control" . "no-store"))
                      (allow-origin headers)
                      '(("access-control-max-age" . "1")))))
    (flet ((fail (message) (values 400 out (concat "FAIL: " message)))
           (put (state) (stash-put token state)))
      (cond ((equal command "reset")
             (if (string= method "GET")
                 (progn (put "") (values 200 out "Server state reset"))
                 (fail "Invalid Method.")))
            ((string= state "Uninitialized")
             (if (string= method "OPTIONS")
                 (progn (put "Denied") (values 200 out "This request should not be displayed."))
                 (fail state)))
            ((string= state "Denied")
             (if (and (string= method "GET") (equal command "complete"))
                 (progn (put "") (values 200 out "Request successfully blocked."))
                 (progn (put "Deny Ignored") (fail "The request was not denied."))))
            ((string= state "Deny Ignored")
             (put "")
             (fail state))
            (t (put "") (fail "Unknown Error."))))))

(defun xhr-redirect-cors (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/redirect-cors.py: a redirect (302) to ?location= (also of
the preflight with ?redirect_preflight); ?allow_origin allows the origin
and ?allow_header= the header."
  (let* ((get (query-parameters (url-query url)))
         (location (param get "location"))
         (status 200)
         (out '()))
    (unless location (return-from xhr-redirect-cors (server-error)))
    (flet ((add (name value) (setf out (append out (list (cons name value))))))
      (cond ((string= method "OPTIONS")
             (when (query-has-p get "redirect_preflight")
               (setf status 302)
               (add "location" location))
             (add "access-control-allow-methods" "GET")
             (add "access-control-max-age" "1"))
            ((string= method "GET")
             (setf status 302)
             (add "location" location)))
      (when (query-has-p get "allow_origin")
        (setf out (append out (allow-origin headers))))
      (when (query-has-p get "allow_header")
        (add "access-control-allow-headers" (param get "allow_header")))
      (values status out ""))))

(defun xhr-delay (url headers &key &allow-other-keys)
  "xhr/resources/delay.py: TEST_DELAY, allowing every origin (the delay of
?ms= is not waited for)."
  (declare (ignore url headers))
  (values 200 '(("access-control-allow-origin" . "*") ("access-control-allow-methods" . "YO")
                ("content-type" . "text/plain"))
          "TEST_DELAY"))

(defun xhr-basic-put-allow (url headers &key (method "GET") body &allow-other-keys)
  "xhr/resources/access-control-basic-put-allow.py: allows PUT (and its
preflight) from the origin of the request; the body of the PUT is echoed."
  (declare (ignore url))
  (let ((type '("content-type" . "text/plain")))
    (cond ((string= method "OPTIONS")
           (values 200 (append (list type '("access-control-allow-credentials" . "true")
                                     '("access-control-allow-methods" . "PUT"))
                               (allow-origin headers))
                   ""))
          ((string= method "PUT")
           (values 200 (cons type (allow-origin headers t))
                   (concat "PASS: Cross-domain access allowed." (string #\Newline)
                           (body-string body))))
          (t (values 200 (list type) (concat "Wrong method: " method))))))

(defun preflight-cache-states (url headers method states)
  "The state machine of the access-control-basic-preflight-cache*.py
handlers, by the stash of ?token=: an entry of STATES is (state methods
status headers content next-state); a request that no entry matches gets
\"FAIL method: state\" (status 200)."
  (let* ((token (param (query-parameters (url-query url)) "token"))
         (state (stash-state token))
         (entry (or (find-if (lambda (e) (and (string= (first e) state)
                                              (member method (second e) :test #'string=)))
                             states)
                    (list state '() 200 '() (concat "FAIL " method ": " state) nil))))
    (destructuring-bind (status extra content next) (cddr entry)
      (when next (stash-put token next))
      (values status (append (allow-origin headers t) extra) content))))

(defun xhr-basic-preflight-cache (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-basic-preflight-cache.py: a preflight for
PUT cached for 10 seconds; a second preflight fails the PUT after it."
  (multiple-value-bind (status out content)
      (preflight-cache-states
       url headers method
       '(("Uninitialized" ("OPTIONS") 200 (("access-control-allow-methods" . "PUT")
                                           ("access-control-max-age" . "10"))
          "" "OPTIONSSent")
         ("OPTIONSSent" ("PUT") 200 () "PASS: First PUT request." "FirstPUTSent")
         ("FirstPUTSent" ("PUT") 200 () "PASS: Second PUT request. Preflight worked." nil)
         ("FirstPUTSent" ("OPTIONS") 200 (("access-control-allow-methods" . "PUT"))
          "" "FAILSecondOPTIONSSent")
         ("FAILSecondOPTIONSSent" ("PUT") 400 ()
          "FAIL PUT: Second OPTIONS request was sent. Preflight failed." nil)))
    ;; (fail() of this handler answers 400)
    (values (if (string-prefix-p "FAIL" content) 400 status) out content)))

(defun xhr-basic-preflight-cache-invalidation (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-basic-preflight-cache-invalidation.py: a
cached preflight for PUT; a request with a new method or header needs a
second preflight."
  (preflight-cache-states
   url headers method
   '(("Uninitialized" ("OPTIONS") 200 (("access-control-allow-methods" . "PUT")
                                       ("access-control-max-age" . "10"))
      "" "OPTIONSSent")
     ("OPTIONSSent" ("PUT") 200 () "PASS: First PUT request." "FirstPUTSent")
     ("FirstPUTSent" ("OPTIONS") 200 (("access-control-allow-methods" . "PUT, XMETHOD")
                                      ("access-control-allow-headers" . "x-test"))
      "" "SecondOPTIONSSent")
     ("FirstPUTSent" ("PUT") 200 () "FAIL PUT: Second PUT request sent without preflight" nil)
     ("SecondOPTIONSSent" ("PUT" "XMETHOD") 200 () "PASS: Second OPTIONS request was sent."
      nil))))

(defun xhr-basic-preflight-cache-timeout (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-basic-preflight-cache-timeout.py: a
preflight cached for 1 second; the PUT after it needs a second preflight."
  (preflight-cache-states
   url headers method
   '(("Uninitialized" ("OPTIONS") 200 (("access-control-allow-methods" . "PUT")
                                       ("access-control-allow-headers" . "x-test")
                                       ("access-control-max-age" . "1"))
      "" "OPTIONSSent")
     ("OPTIONSSent" ("PUT") 200 () "PASS: First PUT request." "FirstPUTSent")
     ("FirstPUTSent" ("OPTIONS") 200 (("access-control-allow-methods" . "PUT")
                                      ("access-control-allow-headers" . "x-test"))
      "" "SecondOPTIONSSent")
     ("FirstPUTSent" ("PUT") 200 () "FAIL PUT: Second PUT request sent without preflight" nil)
     ("SecondOPTIONSSent" ("PUT") 200 () "PASS: Second OPTIONS request was sent." nil))))

(defun xhr-options-not-supported (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-basic-options-not-supported.py: allows the
origin of a simple request (500 without Origin); a preflight is 400."
  (declare (ignore url))
  (let ((out '(("cache-control" . "no-store"))))
    (cond ((string= method "OPTIONS") (values 400 out ""))
          ((header-value headers "Origin")
           (values 200 (append out (allow-origin headers t)) ""))
          (t (values 500 out "")))))

(defun xhr-preflight-invalid-status (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-preflight-request-invalid-status.py: the
preflight answers with the status ?code= (allowing x-pass)."
  (let* ((text (param (query-parameters (url-query url)) "code"))
         (code (and text (handler-case (parse-integer (strip-ascii-whitespace text))
                           (parse-error () nil))))
         (status 200)
         (out '()))
    (when (string= method "OPTIONS")
      (when (and code (/= code 0)) (setf status code))
      (setf out (list '("access-control-max-age" . "1")
                      '("access-control-allow-headers" . "x-pass"))))
    (values status (append out '(("cache-control" . "no-store")) (allow-origin headers)) "")))

(defun xhr-basic-denied (url headers &key &allow-other-keys)
  "xhr/resources/access-control-basic-denied.py: no Access-Control-* (CORS
fails)."
  (declare (ignore url headers))
  (values 200 '(("cache-control" . "no-store") ("content-type" . "text/plain"))
          "FAIL: Cross-domain access allowed."))

(defun xhr-no-custom-header-on-preflight (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/no-custom-header-on-preflight.py: 400 when the preflight
carries X-Test; the request after it answers PASS (from the stash of
?token=) when it carries X-Test."
  (let ((token (param (query-parameters (url-query url)) "token"))
        (out '(("access-control-allow-origin" . "*") ("access-control-allow-headers" . "x-test")
               ("access-control-max-age" . "0")))
        (test (present-p (header-value headers "X-Test"))))
    (cond ((string= method "OPTIONS")
           (if test
               (values 400 out "FAIL: Invalid header in preflight request.")
               (progn (stash-put token "PASS") (values 200 out ""))))
          (test (values 200 out (stash-state token)))
          (t (values 400 out "FAIL: X-Test header missing in request")))))

(defun xhr-origin-header (url headers &key &allow-other-keys)
  "xhr/resources/access-control-origin-header.py: the Origin of the request
in the body (allowing every origin)."
  (declare (ignore url))
  (let ((origin (header-value headers "Origin")))
    (if origin
        (values 200 '(("content-type" . "text/plain") ("cache-control" . "no-cache, no-store")
                      ("access-control-allow-external" . "true")
                      ("access-control-allow-origin" . "*"))
                (format nil "PASS: Cross-domain access allowed.~%HTTP_ORIGIN: ~A" origin))
        (server-error))))

(defun xhr-cookie (url headers &key &allow-other-keys)
  "xhr/resources/access-control-cookie.py: deletes the cookies of the
request and sets ?cookie_name= to COOKIE (allowing the origin with
credentials)."
  (let ((name (param (query-parameters (url-query url)) "cookie_name")))
    (values 200
            (append '(("cache-control" . "no-store"))
                    (allow-origin headers t)
                    (mapcar (lambda (cookie) (set-cookie-header cookie "deleted" -86400))
                            (request-cookie-names headers))
                    (and (present-p name)
                         (list (set-cookie-header name "COOKIE" 86400))))
            "")))

(defun xhr-allow-with-body (url headers &key &allow-other-keys)
  "xhr/resources/access-control-allow-with-body.py: PASS, allowing every
origin and method and X-Requested-With."
  (declare (ignore url headers))
  (values 200 '(("cache-control" . "no-store")
                ("access-control-allow-headers" . "X-Requested-With")
                ("access-control-max-age" . "0") ("access-control-allow-origin" . "*")
                ("access-control-allow-methods" . "*") ("vary" . "Accept-Encoding")
                ("content-type" . "text/plain"))
          "PASS"))

(defun xhr-preflight-no-cookie (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-preflight-request-must-not-contain-cookie.py:
400 when the preflight carries the cookie foo; the request after it
answers its value."
  (declare (ignore url))
  (let ((foo (cookie-value headers "foo")))
    (if (and (string= method "OPTIONS") (present-p foo))
        (values 400 '() "")
        (values 200 (append '(("cache-control" . "no-store"))
                            (allow-origin headers t)
                            '(("access-control-allow-headers" . "X-Proprietary-Header")
                              ("connection" . "close")))
                (or foo "")))))

(defun xhr-preflight-headers-origin (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-preflight-request-headers-origin.py: 400
when Access-Control-Request-Headers of the preflight names origin; the
request after it answers its X-Pass."
  (declare (ignore url))
  (let ((out '(("cache-control" . "no-store") ("access-control-allow-origin" . "*"))))
    (if (string= method "OPTIONS")
        (let ((requested (header-value headers "Access-Control-Request-Headers")))
          (cond ((null requested) (server-error))
                ((search "origin" (ascii-downcase requested))
                 (values 400 out "Error: 'origin' included in Access-Control-Request-Headers"))
                (t (values 200 (append out '(("access-control-allow-headers" . "x-pass"))) ""))))
        (let ((pass (header-value headers "X-Pass")))
          (if pass (values 200 out pass) (server-error))))))

(defun xhr-preflight-header-sorted (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-preflight-request-header-sorted.py: 400
unless Access-Control-Request-Headers of the preflight is sorted."
  (declare (ignore url))
  (let ((names "x-custom-s,x-custom-test,x-custom-u,x-custom-ua,x-custom-v")
        (out (cons '("cache-control" . "no-store") (allow-origin headers))))
    (cond ((string= method "OPTIONS")
           (values (if (equal names (header-value headers "Access-Control-Request-Headers"))
                       200 400)
                   (append out (list '("access-control-max-age" . "0")
                                     (cons "access-control-allow-headers" names)))
                   ""))
          ((present-p (header-value headers "X-Custom-S")) (values 200 out "PASS"))
          (t (values 400 out "FAIL")))))

(defun xhr-preflight-header-lowercase (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-preflight-request-header-lowercase.py:
allows X-Test when Access-Control-Request-Headers of the preflight names
x-test (lowercase), else 400."
  (declare (ignore url))
  (let ((out '(("cache-control" . "no-store") ("access-control-allow-origin" . "*")
               ("access-control-max-age" . "0"))))
    (cond ((string= method "OPTIONS")
           (let ((requested (header-value headers "Access-Control-Request-Headers")))
             (cond ((null requested) (server-error))
                   ((member "x-test" (mapcar (lambda (name) (string-trim " " name))
                                             (split-string requested #\,))
                            :test #'string=)
                    (values 200 (append out '(("access-control-allow-headers" . "X-Test"))) ""))
                   (t (values 400 out "")))))
          ((string= method "GET")
           (if (present-p (header-value headers "X-Test"))
               (values 200 out "PASS")
               (values 400 out "")))
          (t (values 200 out "")))))

(defun xhr-safelisted-response-headers (url headers &key &allow-other-keys)
  "xhr/resources/access-control-basic-cors-safelisted-response-headers.py:
the CORS-safelisted response headers and x-test, allowing every origin."
  (declare (ignore url headers))
  (values 200 '(("content-type" . "text/plain") ("cache-control" . "no cache")
                ("content-language" . "en") ("expires" . "Fri, 30 Oct 1998 14:19:41 GMT")
                ("last-modified" . "Tue, 15 Nov 1994 12:45:26 GMT") ("pragma" . "no-cache")
                ("x-test" . "foobar") ("access-control-allow-origin" . "*"))
          "PASS: Cross-domain access allowed."))

(defun xhr-safelisted-request-headers (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-basic-cors-safelisted-request-headers.py:
the Accept, Accept-Language, Content-Language and Content-Type of a POST
(a preflight is 400)."
  (declare (ignore url))
  (if (string/= method "POST")
      (values 400 '(("cache-control" . "no-store")) "")
      (values 200 (cons '("cache-control" . "no-store") (allow-origin headers t))
              (with-output-to-string (out)
                (dolist (name '("Accept" "Accept-Language" "Content-Language" "Content-Type"))
                  (let ((value (header-value headers name)))
                    (format out "~A: ~A~%" name (if (present-p value) value "<None>"))))))))

(defun xhr-preflight-returns-origin (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-preflight-request-header-returns-origin.py:
the preflight allows the origin and X-Test; the request after it allows
every origin and answers PASS when it carries X-Test."
  (declare (ignore url))
  (cond ((string= method "OPTIONS")
         (values 200 (append (allow-origin headers)
                             '(("access-control-allow-headers" . "X-Test")))
                 ""))
        ((string= method "GET")
         (if (present-p (header-value headers "X-Test"))
             (values 200 '(("access-control-allow-origin" . "*") ("content-type" . "text/plain"))
                     "PASS")
             (values 400 '(("access-control-allow-origin" . "*")) "")))
        (t (values 200 '() ""))))

(defun xhr-preflight-allow-headers-star (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-preflight-request-allow-headers-returns-star.py:
the preflight allows every origin and header (*); the request after it
answers PASS when it carries X-Test."
  (declare (ignore url))
  (cond ((string= method "OPTIONS")
         (values 200 '(("access-control-allow-origin" . "*")
                       ("access-control-allow-headers" . "*"))
                 ""))
        ((string= method "GET")
         (if (present-p (header-value headers "X-Test"))
             (values 200 '(("access-control-allow-origin" . "*") ("content-type" . "text/plain"))
                     "PASS")
             (values 400 '(("access-control-allow-origin" . "*")) "")))
        (t (values 200 '() ""))))

(defun xhr-allow-lists (url headers &key &allow-other-keys)
  "xhr/resources/access-control-allow-lists.py: Access-Control-Allow-Origin,
-Headers and -Methods of ?origin=, ?headers= and ?methods=; the request
headers as a JSON object."
  (let ((get (query-parameters (url-query url))))
    (values 200
            (loop for (key . name) in '(("origin" . "access-control-allow-origin")
                                        ("headers" . "access-control-allow-headers")
                                        ("methods" . "access-control-allow-methods"))
                  when (query-has-p get key) collect (cons name (param get key)))
            (json-object (remove-duplicates (lowercase-headers headers)
                                            :key #'car :test #'string= :from-end t)))))

(defun basic-credentials (headers)
  "The user name and password of the Basic Authorization of HEADERS
(request.auth): (values user password), NIL without it."
  (let ((authorization (header-value headers "Authorization")))
    (when (and authorization (> (length authorization) 6)
               (ascii-equal (subseq authorization 0 6) "Basic "))
      (let* ((text (octets-to-latin1
                    (base64-decode (strip-ascii-whitespace (subseq authorization 6)))))
             (colon (position #\: text)))
        (if colon
            (values (subseq text 0 colon) (subseq text (1+ colon)))
            (values text ""))))))

(defun xhr-auth-basic (url headers &key (method "GET") &allow-other-keys)
  "xhr/resources/access-control-auth-basic.py: 401 unless the Basic user
name is ?uid=; the user name and password in the body (a preflight allows
PUT)."
  (let ((uid (param (query-parameters (url-query url)) "uid"))
        (out (cons '("cache-control" . "no-store") (allow-origin headers t))))
    (if (string= method "OPTIONS")
        (values 200 (append out '(("access-control-allow-methods" . "PUT"))) "")
        (multiple-value-bind (user password) (basic-credentials headers)
          (if (or (not (present-p user)) (not (equal user uid)))
              (values 401 (append out '(("www-authenticate"
                                         . "Basic realm='Test Realm/Cross Origin'")))
                      "Authentication cancelled")
              (values 200 out (concat "User: " user ", Password: " password)))))))

(defun fetch-authentication (url headers &key &allow-other-keys)
  "fetch/api/resources/authentication.py (and stored-credentials/): 200
for the Basic user \"user\" with the password \"password\", else 401 that
asks for Basic credentials in the realm ?realm= (\"test\")."
  (multiple-value-bind (user password) (basic-credentials headers)
    (if (and (equal user "user") (equal password "password"))
        (values 200 '() "Authentication done")
        (values 401 (list (cons "www-authenticate"
                                (concat "Basic realm=\""
                                        (or (param (query-parameters (url-query url)) "realm")
                                            "test")
                                        "\"")))
                "Please login with credentials 'user' and 'password'"))))

(defun dump-authorization-header (url headers &key (method "GET") &allow-other-keys)
  "fetch/api/resources/dump-authorization-header.py (and stored-credentials/):
the Authorization of the request (\"none\" without it), for any origin; 500
for a preflight that asks for Authorization with ?strip_auth_header."
  (let ((out (append (list (cons "content-type" "text/html")
                           (cons "cache-control" "no-cache"))
                     (let ((origin (header-value headers "Origin")))
                       (if origin
                           (list (cons "access-control-allow-origin" origin)
                                 (cons "access-control-allow-credentials" "true"))
                           (list (cons "access-control-allow-origin" "*"))))
                     (list (cons "access-control-allow-headers" "Authorization")))))
    (if (and (param (query-parameters (url-query url)) "strip_auth_header")
             (string= method "OPTIONS")
             (search "authorization"
                     (ascii-downcase (or (header-value headers "Access-Control-Request-Headers")
                                         ""))))
        (values 500 out "fail")
        (values 200 out (or (header-value headers "Authorization") "none")))))

(defun xhr-redirect (url headers &key &allow-other-keys)
  "xhr/resources/redirect.py: a redirect (?code=, 302) to ?location= (by
default back here with ?followed, which answers \"MAGIC HAPPENED\")."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (code (or (parse-integer (or (param get "code") "") :junk-allowed t) 302))
         (location (or (param get "location") (concat (url-path-string url) "?followed"))))
    (when (string-prefix-p "redirect.py" location)
      (setf location (format nil "~A&code=~D" location code)))
    (if (assoc "followed" get :test #'string=)
        (values 200 '(("content:type" . "text/plain")) "MAGIC HAPPENED")
        (values code (list (cons "location" location)) "TEST"))))

(defun stash-put-handler (url headers &key &allow-other-keys)
  "fetch/api/resources/stash-put.py: keep ?value= under ?key=."
  (declare (ignore headers))
  (let ((get (query-parameters (url-query url))))
    (setf (gethash (or (cdr (assoc "key" get :test #'string=)) "") *stash*)
          (or (cdr (assoc "value" get :test #'string=)) ""))
    (values 200 (list (cons "content-type" "text/plain")
                      (cons "access-control-allow-origin" "*"))
            "done")))

(defun stash-take-handler (url headers &key &allow-other-keys)
  "fetch/api/resources/stash-take.py: the value kept under ?key= (taken
away), as JSON: null when there is none."
  (declare (ignore headers))
  (let* ((key (or (cdr (assoc "key" (query-parameters (url-query url)) :test #'string=)) ""))
         (value (gethash key *stash*)))
    (remhash key *stash*)
    (values 200 (list (cons "content-type" "application/json")
                      (cons "access-control-allow-origin" "*"))
            (if value
                (with-output-to-string (out)
                  (write-char #\" out)
                  (loop for c across value
                        do (when (member c '(#\" #\\)) (write-char #\\ out))
                           (write-char c out))
                  (write-char #\" out))
                "null"))))

;;; ---- service-workers/service-worker/resources: the worker scripts made
;;; by the server (a new script on each request, by a MIME type of the
;;; query, ...)

(defvar *read-file* nil
  "A function of a path relative to the root of the tests that returns the
file's text, or NIL; set by the runner (a handler that reads a file of the
checkout needs it).")

(defun read-test-file (path)
  (or (and *read-file* (funcall *read-file* path)) ""))

(defvar *read-file-octets* nil
  "As *READ-FILE*, the file's octets.")

(defun read-test-file-octets (path)
  (or (and *read-file-octets* (funcall *read-file-octets* path)) (make-octets 0)))

(defvar *stamp-count* 0)

(defun fresh-stamp ()
  "A number that grows with each call, as the text of Python's time.time():
it makes each response of a worker script differ from the one before."
  (incf *stamp-count*)
  (format nil "~D.~6,'0D" (- (get-universal-time) 2208988800) *stamp-count*))

(defparameter +no-cache-script-headers+
  '(("cache-control" . "no-cache, must-revalidate") ("pragma" . "no-cache")
    ("content-type" . "application/javascript")))

(defun visit-count (key)
  "How many times the stash's counter under KEY was counted, this request
included (the visited_count of the handlers)."
  (let ((count (1+ (or (stash-take key) 0))))
    (stash-put key count)
    count))

(defun sw-resource (name)
  (concat "service-workers/service-worker/resources/" name))

(defun mime-type-worker (url headers &key &allow-other-keys)
  "mime-type-worker.py: an empty script with the Content-Type of ?mime=
(none without it)."
  (declare (ignore headers))
  (let ((mime (param (query-parameters (url-query url)) "mime")))
    (values 200 (and mime (list (cons "content-type" mime))) "")))

(defun import-mime-type-worker (url headers &key &allow-other-keys)
  "import-mime-type-worker.py: a script that imports mime-type-worker.py with
the ?mime= of the query."
  (declare (ignore headers))
  (let ((mime (param (query-parameters (url-query url)) "mime")))
    (values 200 '(("content-type" . "application/javascript"))
            (if mime
                (format nil "importScripts('./mime-type-worker.py?mime=~A');" mime)
                "importScripts('./mime-type-worker.py');"))))

(defun mint-new-worker (url headers &key &allow-other-keys)
  "mint-new-worker.py: a new worker on each request that claims its clients
on activation and holds a message event while asked (skipWaiting() with
?skip-waiting)."
  (declare (ignore headers))
  (values 200 +no-cache-script-headers+
          (format nil "/* ~A */ ~A
onactivate = (e) => e.waitUntil(clients.claim());
var resolve_wait_until;
var wait_until = new Promise(resolve => {
    resolve_wait_until = resolve;
  });
onmessage = (e) => {
    if (e.data == 'wait')
      e.waitUntil(wait_until);
    if (e.data == 'go')
      resolve_wait_until();
  };"
                  (fresh-stamp)
                  (if (query-has-p (query-parameters (url-query url)) "skip-waiting")
                      "skipWaiting();" ""))))

(defun update-worker (url headers &key &allow-other-keys)
  "update-worker.py: a new script on each request; the second request for a
?Key= answers as ?Mode= asks (a bad MIME type, 404, a redirect, a syntax
error, an install handler that throws)."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (count (visit-count (concat "update-worker:" (or (param get "Key") ""))))
         (mode (and (= count 2) (param get "Mode"))))
    (flet ((ok (&optional (extra "") (type "application/javascript"))
             (values 200
                     (list (cons "cache-control" "no-cache, must-revalidate")
                           (cons "pragma" "no-cache") (cons "content-type" type))
                     (format nil "/* ~D */ ~A" count extra))))
      (cond ((equal mode "bad_mime_type") (ok "" "text/html"))
            ((equal mode "not_found")
             (values 404 '(("content-type" . "text/plain")) "Page not found"))
            ((equal mode "redirect")
             (values 301 (append +no-cache-script-headers+
                                 (list (cons "location" (or (param get "Redirect") "empty.js"))))
                     (format nil "/* ~D */" count)))
            ((equal mode "syntax_error") (ok "badsyntax(isbad;"))
            ((equal mode "throw_install")
             (ok "addEventListener('install', function(e) { throw new Error('boom'); });"))
            (t (ok))))))

(defun update-worker-from-file (url headers &key &allow-other-keys)
  "update-worker-from-file.py: the file ?First= for the first request of a
?Key=, ?Second= for the second."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (count (visit-count (concat "update-worker-from-file:" (or (param get "Key") ""))))
         (file (case count (1 (param get "First")) (2 (param get "Second")))))
    (if file
        (values 200 +no-cache-script-headers+ (read-test-file (sw-resource file)))
        (server-error))))

(defun about-blank-replacement-frame (url headers &key &allow-other-keys)
  "about-blank-replacement-{frame,ping-frame,popup-frame}.py: the page that
the script has in its second b\"\"\"...\"\"\" (a page that tells the
nested frame was not intercepted with ?nested)."
  (declare (ignore headers))
  (let* ((path (url-path-string url))
         (text (read-test-file (subseq path 1)))
         (start (search "b\"\"\"" text))
         (end (and start (search "\"\"\"" text :start2 (+ start 4)))))
    (values 200 '(("content-type" . "text/html"))
            (if (or (search "nested" (or (url-query url) "")) (null end))
                "failed: nested frame was not intercepted by the service worker"
                (subseq text (+ start 4) end)))))

(defun update-shell (url headers &key &allow-other-keys)
  "update_shell.py: a new script on each request, with the file ?filename=."
  (declare (ignore headers))
  (let ((file (param (query-parameters (url-query url)) "filename")))
    (values 200 +no-cache-script-headers+
            (format nil "// ~A~%~A" (fresh-stamp)
                    (if file (read-test-file (sw-resource file)) "")))))

(defun fresh-script (extra)
  "A handler that answers a new script on each request: a comment and EXTRA."
  (lambda (url headers &key &allow-other-keys)
    (declare (ignore url headers))
    (values 200 +no-cache-script-headers+ (format nil "/* ~A */ ~A" (fresh-stamp) extra))))

(defun update-max-aged-worker (url headers &key &allow-other-keys)
  "update-max-aged-worker.py: a script to cache a day (max-age) that keeps
the time it was made and imports update-max-aged-worker-imported-script.py."
  (declare (ignore headers))
  (values 200 '(("content-type" . "application/javascript")
                ("cache-control" . "max-age=86400"))
          (format nil "
        const mainTime = ~A;
        const testName = ~A;
        importScripts('update-max-aged-worker-imported-script.py');

        addEventListener('message', event => {
            event.source.postMessage({
                mainTime,
                importTime,
                test: ~:*~A
            });
        });
"
                  (fresh-stamp)
                  (json-string (or (param (query-parameters (url-query url)) "test") "")))))

(defun update-max-aged-imported (url headers &key &allow-other-keys)
  "update-max-aged-worker-imported-script.py"
  (declare (ignore url headers))
  (values 200 '(("content-type" . "application/javascript")
                ("cache-control" . "max-age=86400"))
          (format nil "const importTime = ~A;~%" (fresh-stamp))))

(defun bytecheck-worker (url headers &key &allow-other-keys)
  "bytecheck-worker.py: a script that differs on each request with
?main=time, importing bytecheck-worker-imported-script.py (from ?path=, a
new one on each request with ?imported=time; a module with ?type=module)."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (content (if (equal (param get "main") "time") (fresh-stamp) "default"))
         (import (format nil "~Abytecheck-worker-imported-script.py~A"
                         (or (param get "path") "")
                         (if (equal (param get "imported") "time") "?imported=time" ""))))
    (values 200 '(("content-type" . "application/javascript") ("cache-control" . "max-age=0"))
            (if (equal (param get "type") "module")
                (format nil "~%// ~A~%import '~A';~%" content import)
                (format nil "~%// ~A~%importScripts('~A');~%" content import)))))

(defun bytecheck-imported (url headers &key &allow-other-keys)
  "bytecheck-worker-imported-script.py"
  (declare (ignore headers))
  (values 200 '(("content-type" . "application/javascript") ("cache-control" . "max-age=0")
                ("access-control-allow-origin" . "*"))
          (format nil "~%// ~A~%"
                  (if (equal (param (query-parameters (url-query url)) "imported") "time")
                      (fresh-stamp)
                      "default"))))

(defparameter +malformed-scripts+
  '(("parse-error" . "var foo = function() {;")
    ("undefined-error" . "foo.bar = 42;")
    ("uncaught-exception" . "throw new DOMException(\"AbortError\");")
    ("caught-exception" . "try { throw new Error; } catch(e) {}")
    ("import-malformed-script" . "importScripts(\"malformed-worker.py?parse-error\");")
    ("import-no-such-script" . "importScripts(\"no-such-script.js\");")
    ("top-level-await" . "await Promise.resolve(1);")
    ("instantiation-error" . "import nonexistent from \"./imported-module-script.js\";")
    ("instantiation-error-and-top-level-await"
     . "import nonexistent from \"./imported-module-script.js\"; await Promise.resolve(1);")))

(defun malformed-worker (url headers &key &allow-other-keys)
  "malformed-worker.py: the broken script named by the query."
  (declare (ignore headers))
  (let ((script (assoc (or (url-query url) "") +malformed-scripts+ :test #'string=)))
    (if script
        (values 200 '(("content-type" . "application/javascript")) (cdr script))
        (server-error))))

(defun import-scripts-get (url headers &key &allow-other-keys)
  "import-scripts-get.py (and import-scripts-echo.py, which sets
echo_output): a script that sets the global ?output= to ?msg=."
  (declare (ignore headers))
  (let ((get (query-parameters (url-query url))))
    (values 200 +no-cache-script-headers+
            (format nil "~A = \"~A\";~%" (or (param get "output") "echo_output")
                    (or (param get "msg") "")))))

(defun import-scripts-version (url headers &key &allow-other-keys)
  "import-scripts-version.py: a script that sets version to the time."
  (declare (ignore url headers))
  (values 200 +no-cache-script-headers+ (format nil "version = \"~A\";~%" (fresh-stamp))))

(defun request-headers-json (headers)
  (json-object (mapcar (lambda (h) (cons (ascii-downcase (car h)) (cdr h))) headers)))

(defun request-headers (url headers &key &allow-other-keys)
  "request-headers.py: the headers of the request as a JSON object."
  (declare (ignore url))
  (values 200 '(("content-type" . "application/json")) (request-headers-json headers)))

(defun replace-all (string old new)
  (with-output-to-string (out)
    (loop with start = 0
          for at = (search old string :start2 start)
          do (write-string string out :start start :end (or at (length string)))
          while at
          do (write-string new out)
             (setf start (+ at (length old))))))

(defun headers-worker (file)
  "test-request-headers-worker.py and test-request-mode-worker.py: FILE with
%HEADERS% replaced by the headers of the request (JSON) and %UUID% by a new
UUID."
  (lambda (url headers &key &allow-other-keys)
    (declare (ignore url))
    (values 200 '(("etag" . "etag") ("content-type" . "text/javascript"))
            (replace-all (replace-all (read-test-file (sw-resource file))
                                      "%HEADERS%" (request-headers-json headers))
                         "%UUID%" (random-uuid)))))

(defun redirect-webworker (url headers &key &allow-other-keys)
  "worker_interception_redirect_webworker.py (also in scope2/ and subdir/):
worker-interception-redirect-webworker.js with %GREETING_TEXT% replaced by
?greeting=."
  (declare (ignore headers))
  (values 200 '(("content-type" . "text/javascript"))
          (replace-all (read-test-file (sw-resource "worker-interception-redirect-webworker.js"))
                       "%GREETING_TEXT%"
                       (or (param (query-parameters (url-query url)) "greeting") ""))))

(defun echo-cookie-worker (url headers &key &allow-other-keys)
  "echo-cookie-worker.py: a script that answers a message with the cookies
of its request (a new script on each request for a ?key=)."
  (let ((count (visit-count (concat "echo-cookie-worker:"
                                    (or (param (query-parameters (url-query url)) "key") ""))))
        (cookie (header-value headers "Cookie")))
    (values 200 '(("content-type" . "text/javascript"))
            (format nil "~%// ~D~%self.addEventListener('message', e => {~%  ~
e.source.postMessage({~{~A~^,~}})~%});"
                    count
                    (and cookie
                         (loop for part in (split-string cookie #\;)
                               for item = (strip-ascii-whitespace part)
                               for eq = (position #\= item)
                               when eq
                                 collect (format nil "\"~A\": \"~A\"" (subseq item 0 eq)
                                                 (subseq item (1+ eq)))))))))

(defun import-echo-cookie-worker-module (url headers &key &allow-other-keys)
  "import-echo-cookie-worker-module.py"
  (declare (ignore headers))
  (values 200 '(("content-type" . "text/javascript"))
          (format nil "import './echo-cookie-worker.py?key=~A'"
                  (or (param (query-parameters (url-query url)) "key") ""))))

(defun not-found (url headers &key &allow-other-keys)
  "404.py"
  (declare (ignore url headers))
  (values 404 '(("content-type" . "text/plain")) "Page not found"))

(defun update-registration-with-type (url headers &key &allow-other-keys)
  "update-registration-with-type.py: a classic script for the first request
of a ?key= and a module script after it (the other way round without
?classic_first=1)."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (first (= (visit-count (concat "update-registration-with-type:"
                                        (or (param get "key") "")))
                   1))
         (classic (if (equal (param get "classic_first") "1") first (not first))))
    (values 200 '(("content-type" . "application/javascript") ("pragma" . "no-store")
                  ("cache-control" . "no-store"))
            (if classic
                "
      importScripts('./imported-classic-script.js');
      self.onmessage = e => {
        e.source.postMessage(imported);
      };
"
                "
      import * as module from './imported-module-script.js';
      self.onmessage = e => {
        e.source.postMessage(module.imported);
      };
"))))

(defun update-recovery-worker (url headers &key &allow-other-keys)
  "update-recovery-worker.py: first a worker whose fetch handler breaks the
navigations (and a cookie that says so), then a worker without it."
  (declare (ignore url))
  (let ((mode (or (cookie-value headers "update-recovery-mode") "init")))
    (values 200
            (append (cond ((string= mode "init")
                           (list (set-cookie-header "update-recovery-mode" "bad" 3600)))
                          ((string= mode "bad")
                           (list (set-cookie-header "update-recovery-mode" "" -86400))))
                    +no-cache-script-headers+)
            (if (string= mode "init")
                "addEventListener('fetch', function(e) { e.respondWith(Promise.reject()); });"
                ""))))

(defun update-missing-import-main (url headers &key &allow-other-keys)
  "update-missing-import-scripts-main-worker.py: first a script that imports
update-missing-import-scripts-imported-worker.py, then one that does not."
  (declare (ignore headers))
  (let ((key (or (param (query-parameters (url-query url)) "key") "")))
    (values 200 '(("content-type" . "application/javascript"))
            (if (= (visit-count (concat "update-missing-import-main:" key)) 1)
                (format nil "importScripts(\"./update-missing-import-scripts-imported-worker.py?key=~A\")" key)
                "// removed importScripts()"))))

(defun update-missing-import-imported (url headers &key &allow-other-keys)
  "update-missing-import-scripts-imported-worker.py: a script the first time,
404 after it."
  (declare (ignore headers))
  (if (= (visit-count (concat "update-missing-import-imported:"
                              (or (param (query-parameters (url-query url)) "key") "")))
         1)
      (values 200 '(("content-type" . "application/javascript")) "// initial script")
      (values 404 '() "")))

(defun service-worker-header (url headers &key &allow-other-keys)
  "service-worker-header.py: 400 unless the Service-Worker: script header is
there (?header) or not there (?no-header); a script importing ?import=."
  (let ((get (query-parameters (url-query url)))
        (script (equal (header-value headers "Service-Worker") "script")))
    (if (or (and (query-has-p get "header") (not script))
            (and (query-has-p get "no-header") script))
        (values 400 '(("content-type" . "text/plain")) "Bad Request")
        (values 200 +no-cache-script-headers+
                (format nil "/* This is a service worker script */~%~@[importScripts('~A');~]"
                        (param get "import"))))))

(defun fetch-with-body-worker (url headers &key body &allow-other-keys)
  "fetch-with-body-worker.py"
  (declare (ignore url headers))
  (if (plusp (length (body-string body)))
      (values 200 '() "BODY")
      (values 400 '() "NO BODY")))

(defun sandboxed-iframe (url headers &key &allow-other-keys)
  "sandboxed-iframe-fetch-event-iframe.py: sample.js for ?test, else
sandboxed-iframe-fetch-event-iframe.html, sandboxed by the
Content-Security-Policy of ?sandbox=."
  (declare (ignore headers))
  (let ((get (query-parameters (url-query url))))
    (if (query-has-p get "test")
        (values 200 '(("content-type" . "text/html")) (read-test-file (sw-resource "sample.js")))
        (values 200 (list* '("content-type" . "text/html")
                           (and (query-has-p get "sandbox")
                                (list (cons "content-security-policy"
                                            (format nil "sandbox ~A" (param get "sandbox"))))))
                (read-test-file (sw-resource "sandboxed-iframe-fetch-event-iframe.html"))))))

(defun success (url headers &key &allow-other-keys)
  "success.py: a JSON success with the Access-Control-Allow-Origin of
?ACAOrigin=."
  (declare (ignore headers))
  (let ((origins (param (query-parameters (url-query url)) "ACAOrigin")))
    (values 200 (mapcar (lambda (o) (cons "access-control-allow-origin" o))
                        (and origins (split-string origins #\,)))
            "{ \"result\": \"success\" }")))

;;; ---- common/dispatcher (RemoteContextHelper and its executors)

(defun dispatcher (url headers &key (method "GET") body &allow-other-keys)
  "common/dispatcher/dispatcher.py: a queue of messages for each ?uuid= in
the stash.  POST adds its body (\"done\"), GET takes the first (\"not
ready\" when there is none); ?show-headers adds the request headers as a
JSON object."
  (let* ((get (query-parameters (url-query url)))
         (out (list (cons "access-control-allow-credentials" "true")
                    (cons "access-control-allow-methods" "OPTIONS, GET, POST")
                    (cons "access-control-allow-headers" "Content-Type")
                    (cons "access-control-allow-origin"
                          (or (header-value headers "Origin") "*"))
                    (cons "cache-control"
                          (if (query-has-p get "cacheable")
                              "max-age=31536000"
                              "no-cache, no-store, must-revalidate")))))
    (if (string= method "OPTIONS")
        (values 200 out "")
        (let* ((key (concat "/common/dispatcher/" (or (param get "uuid") "")))
               (queue (stash-take key))
               (answer
                 (cond ((query-has-p get "show-headers")
                        (setf queue (append queue
                                            (list (json-object
                                                   (lowercase-headers headers)))))
                        "")
                       ((string= method "POST")
                        (setf queue (append queue (list (or body ""))))
                        "done")
                       ((null queue) "not ready")
                       (t (pop queue)))))
          (stash-put key queue)
          (values 200 out answer)))))

(defun executor-window (url headers &key &allow-other-keys)
  "html/browsers/browsing-the-web/remote-context-helper/resources/executor-window.py:
the page of an executor of RemoteContextHelper (?uuid=, ?script= that it
loads first, ?startOn= the event that starts it, ?status=)."
  (let* ((get (query-parameters (url-query url)))
         (start-on (param get "startOn"))
         (href (url-string url)))
    (values (or (parse-integer (or (param get "status") "") :junk-allowed t) 200)
            (list (cons "content-type" "text/html"))
            (with-output-to-string (out)
              (format out "~%<!DOCTYPE HTML>~%<base href=\"~A\">~%~
<script src=\"/common/dispatcher/dispatcher.js\"></script>~%~
<script src=\"./executor-common.js\"></script>~%~
<script src=\"./executor-window.js\"></script>~%~%"
                      (html-escape href))
              (loop for (name . value) in get
                    when (string= name "script")
                      do (format out "<script src='~A'></script>~%" (html-escape value)))
              (format out "<body>~%<script>~%window.__requestHeaders = new Headers();~%")
              (loop for (name . value) in headers
                    do (format out "window.__requestHeaders.append(~A, ~A);~%"
                               (json-string (ascii-downcase name)) (json-string value)))
              (format out "requestExecutor(\"~A\", ~A);~%</script>~%"
                      (or (param get "uuid") "")
                      (if start-on (concat "'" start-on "'") "null"))))))

(defun on-second-visit (url headers &key (method "GET") &allow-other-keys)
  "navigation-api/navigation-methods/return-value/resources/
204-205-download-on-second-visit.py: a POST with ?action= stashes it under
?id=; a GET answers \"initial page\" when nothing is stashed, else a 204, a
205 or a download (Content-Disposition: attachment) as the action says."
  (declare (ignore headers))
  (let* ((get (query-parameters (url-query url)))
         (key (param get "id")))
    (if (string= method "POST")
        (progn (stash-put key (param get "action"))
               (values 204 '() ""))
        (let ((action (stash-take key)))
          (cond ((null action)
                 (values 200 (list (cons "content-type" "text/html")
                                   (cons "cache-control" "no-store"))
                         "initial page"))
                ((string= action "204") (values 204 '() ""))
                ((string= action "205") (values 205 '() ""))
                ((string= action "download")
                 (values 200 (list (cons "content-type" "text/plain")
                                   (cons "content-disposition" "attachment"))
                         "some text to download"))
                (t (values 400 '() "")))))))

;;; ---- fetch/metadata/resources: the Fetch Metadata that requests carry

(defun fetch-metadata-json (headers)
  "{dest, mode, site, user}: the Sec-Fetch-* of HEADERS (\"\" when not sent)."
  (json-object (mapcar (lambda (name)
                         (cons name (or (header-value headers (concat "sec-fetch-" name)) "")))
                       '("dest" "mode" "site" "user"))))

(defun request-parameter (url body name)
  "The query parameter NAME of URL, else that of the form BODY."
  (or (param (query-parameters (url-query url)) name)
      (let ((text (body-string body)))
        (and (plusp (length text)) (param (query-parameters text) name)))))

(defparameter +record-no-cache+
  '(("access-control-allow-origin" . "*")
    ("cache-control" . "no-cache, no-store, must-revalidate")
    ("pragma" . "no-cache") ("expires" . "0")))

(defun record-headers (url headers &key (method "GET") body &allow-other-keys)
  "fetch/metadata/resources/record-headers.py: keep the headers of the
request (a JSON object of lists of values) under ?key= (the first one
only), or with ?retrieve give them (taken away; 204 when none); ?mime= and
?body= make the response, ?requireOPTIONS records only a preflight."
  (let ((get (query-parameters (url-query url)))
        (key (concat "record-headers:" (or (request-parameter url body "key") ""))))
    (cond ((assoc "retrieve" get :test #'string=)
           (let ((recorded (stash-take key)))
             (if recorded (values 200 '() recorded) (values 204 '() ""))))
          ((and (assoc "requireOPTIONS" get :test #'string=) (string/= method "OPTIONS"))
           (values 200 '() ""))
          (t
           (multiple-value-bind (value found) (gethash key *stash*)
             (declare (ignore value))
             (unless found
               (let ((names (remove-duplicates (mapcar (lambda (h) (ascii-downcase (car h)))
                                                       headers)
                                               :test #'string= :from-end t)))
                 (stash-put key
                            (json-object
                             (mapcar (lambda (name)
                                       (cons name
                                             (cons :json
                                                   (format nil "[~{~A~^, ~}]"
                                                           (loop for (n . v) in headers
                                                                 when (ascii-equal n name)
                                                                   collect (json-string v))))))
                                     names))))))
           (values 200 (append +record-no-cache+
                               (let ((mime (param get "mime")))
                                 (and mime (list (cons "content-type" mime)))))
                   (or (request-parameter url body "body") ""))))))

(defun record-header (url headers &key body &allow-other-keys)
  "fetch/metadata/resources/record-header.py: keep the Fetch Metadata of
the request under ?file=, or with ?retrieve give it (taken away); the
response is of the kind the name of the file starts with (image, style,
script ...)."
  (let* ((get (query-parameters (url-query url)))
         (file (or (request-parameter url body "file") ""))
         (key (concat "record-header:" file)))
    (if (assoc "retrieve" get :test #'string=)
        (values 200 '(("connection" . "close"))
                (or (stash-take key) "No header has been recorded"))
        (progn
          (unless (nth-value 1 (gethash key *stash*))
            (stash-put key (fetch-metadata-json headers)))
          (flet ((answer (type body)
                   (values 200 (append +record-no-cache+ (list (cons "content-type" type)))
                           body)))
            (cond ((or (string-prefix-p "image" file) (string-prefix-p "redirect" file))
                   (answer "image/png" (base64-decode +png-image+)))
                  ((string-prefix-p "serviceworker" file) (answer "application/javascript" ""))
                  ((string-prefix-p "track" file) (answer "text/vtt" "WEBVTT"))
                  ((string-prefix-p "sharedworker" file)
                   (answer "application/javascript"
                           (read-test-file "fetch/metadata/resources/sharedWorker.js")))
                  ((string-prefix-p "font" file) (answer "application/x-font-ttf" ""))
                  ((string-prefix-p "audio" file) (answer "audio/mpeg" ""))
                  ((string-prefix-p "video" file) (answer "video/mp4" ""))
                  ((string-prefix-p "style" file) (answer "text/css" "div { }"))
                  ((or (string-prefix-p "embed" file) (string-prefix-p "object" file))
                   (answer "text/html" "<html>EMBED!</html>"))
                  ((string-prefix-p "text" file) (answer "text/plain" ""))
                  ((string-prefix-p "worker" file)
                   (answer "application/javascript" "self.postMessage('loaded');"))
                  ((string-prefix-p "worklet" file) (answer "application/javascript" ""))
                  ((string-prefix-p "script" file) (answer "application/javascript" "void 0;"))
                  (t (values 200 +record-no-cache+ ""))))))))

(defun echo-as-json (url headers &key (method "GET") &allow-other-keys)
  "fetch/metadata/resources/echo-as-json.py: the Fetch Metadata of the
request as JSON, for a CORS request too (a preflight passes when its
Sec-Fetch-Mode is cors)."
  (declare (ignore url))
  (let ((out (append '(("content-type" . "application/json")
                       ("access-control-allow-credentials" . "true"))
                     (let ((origin (header-value headers "origin")))
                       (and origin (list (cons "access-control-allow-origin" origin)))))))
    (cond ((string/= method "OPTIONS") (values 200 out (fetch-metadata-json headers)))
          ((equal (header-value headers "sec-fetch-mode") "cors")
           (values 200 (append out '(("access-control-allow-methods" . "*")
                                     ("access-control-allow-headers" . "*")))
                   ""))
          (t (values 403 '() "")))))

(defun echo-as-script (url headers &key &allow-other-keys)
  "fetch/metadata/resources/echo-as-script.py: var header = {Fetch Metadata};"
  (declare (ignore url))
  (values 200 '(("content-type" . "text/javascript"))
          (format nil "var header = ~A;" (fetch-metadata-json headers))))

(defun post-to-owner (url headers &key &allow-other-keys)
  "fetch/metadata/resources/post-to-owner.py: a page that posts the Fetch
Metadata of its request to its opener and its top window."
  (declare (ignore url))
  (values 200 '(("content-type" . "text/html")
                ("cache-control" . "no-cache, no-store, must-revalidate"))
          (format nil "<!DOCTYPE html>
<script>
  var data = ~A;
  if (window.opener)
    window.opener.postMessage(data, \"*\");
  if (window.top != window)
    window.top.postMessage(data, \"*\");
</script>" (fetch-metadata-json headers))))

(defun json-string-list (text)
  "The strings of the JSON array of strings TEXT (a backslash quotes the character after it)."
  (let ((out '()) (i 0) (n (length text)))
    (loop
      (let ((start (position #\" text :start i)))
        (unless start (return (nreverse out)))
        (let ((s (make-string-output-stream)) (j (1+ start)))
          (loop while (and (< j n) (char/= (char text j) #\"))
                do (if (and (char= (char text j) #\\) (< (1+ j) n))
                       (progn (write-char (char text (1+ j)) s) (incf j 2))
                       (progn (write-char (char text j) s) (incf j))))
          (push (get-output-stream-string s) out)
          (setf i (1+ j)))))))

(defun redirect-stashed (url headers &key body &allow-other-keys)
  "fetch/metadata/resources/redirect-stashed.py: a redirect through the
list of URLs of ?location= (a JSON array), the next ones kept in the stash
(the redirects after have no query)."
  (declare (ignore headers))
  (let* ((key "fetch-metadata-stashed-redirect")
         (raw (request-parameter url body "location"))
         (locations (if raw
                        (progn (stash-take key) (json-string-list raw))
                        (stash-take key)))
         (out '(("content-type" . "text/plain")
                ("cache-control" . "no-cache, no-store, must-revalidate")
                ("pragma" . "no-cache"))))
    (if (null locations)
        (values 400 out "Missing stashed redirect location")
        (progn
          (when (rest locations) (stash-put key (rest locations)))
          (values 302 (append out (list (cons "location" (first locations)))) "")))))

(defparameter +handlers+
  (list (cons "common/redirect.py" #'redirect)
        (cons "fetch/metadata/resources/record-headers.py" #'record-headers)
        (cons "fetch/metadata/resources/record-header.py" #'record-header)
        (cons "fetch/metadata/resources/echo-as-json.py" #'echo-as-json)
        (cons "fetch/metadata/resources/echo-as-script.py" #'echo-as-script)
        (cons "fetch/metadata/resources/post-to-owner.py" #'post-to-owner)
        (cons "fetch/metadata/resources/redirect-stashed.py" #'redirect-stashed)
        (cons "fetch/api/resources/stash-put.py" #'stash-put-handler)
        (cons "fetch/api/resources/stash-take.py" #'stash-take-handler)
        (cons "fetch/api/resources/echo-content.py" #'echo-content)
        (cons "fetch/api/resources/echo-content.h2.py" #'echo-content)
        (cons "fetch/api/resources/preflight.py" #'fetch-preflight)
        (cons "xhr/resources/redirect.py" #'xhr-redirect)
        (cons "xhr/resources/content.py" #'xhr-content)
        (cons "fetch/api/resources/redirect.py" #'fetch-redirect)
        (cons "fetch/api/resources/authentication.py" #'fetch-authentication)
        (cons "fetch/api/resources/stored-credentials/authentication.py"
              #'fetch-authentication)
        (cons "fetch/api/resources/dump-authorization-header.py" #'dump-authorization-header)
        (cons "fetch/api/resources/stored-credentials/dump-authorization-header.py"
              #'dump-authorization-header)
        (cons "fetch/api/resources/clean-stash.py" #'clean-stash)
        (cons "html/semantics/embedded-content/media-elements/track/track-element/cors/support/cors-tester.py"
              #'track-cors-tester)
        (cons "fetch/api/resources/inspect-headers.py" #'inspect-headers)
        (cons "fetch/api/resources/method.py" #'fetch-method)
        (cons "fetch/api/resources/redirect-empty-location.py" #'redirect-empty-location)
        (cons "navigation-api/navigation-history-entry/resources/redirect-on-second-visit.py"
              #'redirect-on-second-visit)
        (cons "service-workers/service-worker/resources/fetch-access-control.py"
              #'fetch-access-control)
        (cons "service-workers/service-worker/resources/redirect.py" #'sw-redirect)
        (cons "service-workers/service-worker/resources/scope1/redirect.py" #'sw-redirect)
        (cons "service-workers/service-worker/resources/echo-content.py" #'echo-content)
        (cons "service-workers/service-worker/resources/direct.py" #'sw-direct)
        (cons (sw-resource "mime-type-worker.py") #'mime-type-worker)
        (cons (sw-resource "import-mime-type-worker.py") #'import-mime-type-worker)
        (cons (sw-resource "mint-new-worker.py") #'mint-new-worker)
        (cons (sw-resource "update-worker.py") #'update-worker)
        (cons (sw-resource "update-worker-from-file.py") #'update-worker-from-file)
        (cons (sw-resource "update_shell.py") #'update-shell)
        (cons (sw-resource "about-blank-replacement-frame.py") #'about-blank-replacement-frame)
        (cons (sw-resource "about-blank-replacement-ping-frame.py") #'about-blank-replacement-frame)
        (cons (sw-resource "about-blank-replacement-popup-frame.py") #'about-blank-replacement-frame)
        (cons (sw-resource "update-nocookie-worker.py") (fresh-script ""))
        (cons (sw-resource "update-during-installation-worker.py") (fresh-script ""))
        (cons (sw-resource "update-fetch-worker.py")
              (fresh-script "self.onfetch = (event) => { event.respondWith(fetch(event.request)); };"))
        (cons (sw-resource "update-claim-worker.py")
              (fresh-script "
addEventListener('fetch', event => { return; });
addEventListener('install', event => { event.waitUntil(self.skipWaiting()); });
addEventListener('activate', event => { event.waitUntil(self.clients.claim()); });"))
        (cons (sw-resource "update-max-aged-worker.py") #'update-max-aged-worker)
        (cons (sw-resource "update-max-aged-worker-imported-script.py")
              #'update-max-aged-imported)
        (cons (sw-resource "bytecheck-worker.py") #'bytecheck-worker)
        (cons (sw-resource "bytecheck-worker-imported-script.py") #'bytecheck-imported)
        (cons (sw-resource "malformed-worker.py") #'malformed-worker)
        (cons (sw-resource "import-scripts-get.py") #'import-scripts-get)
        (cons (sw-resource "import-scripts-echo.py") #'import-scripts-get)
        (cons (sw-resource "scope2/import-scripts-echo.py") #'import-scripts-get)
        (cons (sw-resource "subdir/import-scripts-echo.py") #'import-scripts-get)
        (cons (sw-resource "worker_interception_redirect_webworker.py") #'redirect-webworker)
        (cons (sw-resource "scope2/worker_interception_redirect_webworker.py")
              #'redirect-webworker)
        (cons (sw-resource "subdir/worker_interception_redirect_webworker.py")
              #'redirect-webworker)
        (cons (sw-resource "import-scripts-version.py") #'import-scripts-version)
        (cons (sw-resource "request-headers.py") #'request-headers)
        (cons (sw-resource "test-request-headers-worker.py")
              (headers-worker "test-request-headers-worker.js"))
        (cons (sw-resource "test-request-mode-worker.py")
              (headers-worker "test-request-mode-worker.js"))
        (cons (sw-resource "echo-cookie-worker.py") #'echo-cookie-worker)
        (cons (sw-resource "import-echo-cookie-worker-module.py")
              #'import-echo-cookie-worker-module)
        (cons (sw-resource "404.py") #'not-found)
        (cons (sw-resource "update-registration-with-type.py") #'update-registration-with-type)
        (cons (sw-resource "update-recovery-worker.py") #'update-recovery-worker)
        (cons (sw-resource "update-missing-import-scripts-main-worker.py")
              #'update-missing-import-main)
        (cons (sw-resource "update-missing-import-scripts-imported-worker.py")
              #'update-missing-import-imported)
        (cons (sw-resource "service-worker-header.py") #'service-worker-header)
        (cons (sw-resource "fetch-with-body-worker.py") #'fetch-with-body-worker)
        (cons (sw-resource "success.py") #'success)
        (cons (sw-resource "sandboxed-iframe-fetch-event-iframe.py") #'sandboxed-iframe)
        (cons (sw-resource "navigation-headers-server.py") #'navigation-headers-server)
        (cons "service-workers/service-worker/navigation-preload/resources/redirect-scope.py"
              #'preload-redirect-scope)
        (cons "service-workers/service-worker/navigation-preload/resources/chunked-encoding-scope.py"
              #'preload-chunked-scope)
        (cons "service-workers/service-worker/navigation-preload/resources/request-headers-scope.py"
              #'preload-request-headers-scope)
        (cons "service-workers/service-worker/resources/navigation-redirect-scope1.py"
              #'sw-navigation-redirect)
        (cons "service-workers/service-worker/resources/navigation-redirect-scope2.py"
              #'sw-navigation-redirect)
        (cons "service-workers/service-worker/resources/navigation-redirect-out-scope.py"
              #'sw-navigation-redirect)
        (cons "html/browsers/origin/origin-keyed-agent-clusters/resources/send-oac-header.py"
              #'send-oac-header)
        (cons "xhr/resources/access-control-basic-allow.py" #'xhr-basic-allow)
        (cons "xhr/resources/access-control-basic-allow-star.py" #'xhr-basic-allow-star)
        (cons "xhr/resources/access-control-basic-allow-no-credentials.py"
              #'xhr-basic-allow-no-credentials)
        (cons "xhr/resources/reset-token.py" #'xhr-reset-token)
        (cons "xhr/resources/access-control-preflight-denied.py" #'xhr-preflight-denied)
        (cons "xhr/resources/redirect-cors.py" #'xhr-redirect-cors)
        (cons "xhr/resources/delay.py" #'xhr-delay)
        (cons "xhr/resources/access-control-basic-put-allow.py" #'xhr-basic-put-allow)
        (cons "xhr/resources/access-control-basic-preflight-cache.py"
              #'xhr-basic-preflight-cache)
        (cons "xhr/resources/access-control-basic-preflight-cache-invalidation.py"
              #'xhr-basic-preflight-cache-invalidation)
        (cons "xhr/resources/access-control-basic-preflight-cache-timeout.py"
              #'xhr-basic-preflight-cache-timeout)
        (cons "xhr/resources/access-control-basic-options-not-supported.py"
              #'xhr-options-not-supported)
        (cons "xhr/resources/access-control-preflight-request-invalid-status.py"
              #'xhr-preflight-invalid-status)
        (cons "xhr/resources/access-control-basic-denied.py" #'xhr-basic-denied)
        (cons "xhr/resources/no-custom-header-on-preflight.py"
              #'xhr-no-custom-header-on-preflight)
        (cons "xhr/resources/access-control-origin-header.py" #'xhr-origin-header)
        (cons "xhr/resources/access-control-cookie.py" #'xhr-cookie)
        (cons "xhr/resources/access-control-allow-with-body.py" #'xhr-allow-with-body)
        (cons "xhr/resources/access-control-preflight-request-must-not-contain-cookie.py"
              #'xhr-preflight-no-cookie)
        (cons "xhr/resources/access-control-preflight-request-headers-origin.py"
              #'xhr-preflight-headers-origin)
        (cons "xhr/resources/access-control-preflight-request-header-sorted.py"
              #'xhr-preflight-header-sorted)
        (cons "xhr/resources/access-control-preflight-request-header-lowercase.py"
              #'xhr-preflight-header-lowercase)
        (cons "xhr/resources/access-control-basic-cors-safelisted-response-headers.py"
              #'xhr-safelisted-response-headers)
        (cons "xhr/resources/access-control-basic-cors-safelisted-request-headers.py"
              #'xhr-safelisted-request-headers)
        (cons "xhr/resources/access-control-preflight-request-header-returns-origin.py"
              #'xhr-preflight-returns-origin)
        (cons "xhr/resources/access-control-preflight-request-allow-headers-returns-star.py"
              #'xhr-preflight-allow-headers-star)
        (cons "xhr/resources/access-control-allow-lists.py" #'xhr-allow-lists)
        (cons "xhr/resources/access-control-auth-basic.py" #'xhr-auth-basic)
        (cons "common/dispatcher/dispatcher.py" #'dispatcher)
        (cons "navigation-api/navigation-methods/return-value/resources/204-205-download-on-second-visit.py"
              #'on-second-visit)
        (cons "html/browsers/browsing-the-web/remote-context-helper/resources/executor-window.py"
              #'executor-window)))

(defun handler-response (path url &key headers (method "GET") body)
  "The response of the Python handler at PATH (relative to the root of the
tests, as \"a/b.py\") for a request for URL (a string or a URL) with the
request HEADERS, METHOD and BODY (a string or octets): (values status
headers body), the headers lowercase and the body a string or octets.  NIL
when the handler is not written here."
  (let ((entry (assoc path +handlers+ :test #'string=)))
    (when entry
      (funcall (cdr entry) (if (stringp url) (parse-url url) url) headers
               :method method :body body))))
