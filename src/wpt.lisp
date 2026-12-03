;;;; What web-platform-tests expects of its server (wptserve), for
;;;; scripts/wpt-run: the host names and ports of the test origins and the
;;;; template substitution of .sub. files ({{host}}, {{ports[http][0]}},
;;;; {{domains[www1]}}, {{location[host]}}, {{GET[name]}}, {{$id:uuid()}}, ...)
;;;; and the Python handlers (*.py) of the tests, written again in Lisp
;;;; (HANDLER-RESPONSE).
;;;; The names and ports are wptserve's defaults (tools/serve/serve.py); every
;;;; one of the host names reaches the same server.

(defpackage :clairn/wpt
  (:use :cl :clairn.util)
  (:import-from :clairn/url
                #:parse-url #:url-scheme #:url-host #:url-effective-port
                #:url-path-string #:url-query #:percent-decode-to-string)
  (:export #:*browser-host* #:*alternate-host* #:+ports+
           #:wpt-domains #:wpt-host-p #:wpt-port-p
           #:sub-path-p #:substitute-template #:template-error
           #:parse-headers-file #:handler-response #:pipe-headers #:pipe-status))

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

(defun send-oac-header (url headers)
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

(defun redirect (url headers)
  "common/redirect.py: a redirect (?status=, 302 without it) to ?location=."
  (declare (ignore headers))
  (let ((get (query-parameters (url-query url))))
    (values (or (parse-integer (or (cdr (assoc "status" get :test #'string=)) "")
                               :junk-allowed t)
                302)
            (list (cons "location" (or (cdr (assoc "location" get :test #'string=)) ""))
                  (cons "content-type" "text/plain"))
            "")))

(defvar *stash* (make-hash-table :test #'equal)
  "The values of fetch/api/resources/stash-put.py by their keys.")

(defun stash-put (url headers)
  "fetch/api/resources/stash-put.py: keep ?value= under ?key=."
  (declare (ignore headers))
  (let ((get (query-parameters (url-query url))))
    (setf (gethash (or (cdr (assoc "key" get :test #'string=)) "") *stash*)
          (or (cdr (assoc "value" get :test #'string=)) ""))
    (values 200 (list (cons "content-type" "text/plain")
                      (cons "access-control-allow-origin" "*"))
            "done")))

(defun stash-take (url headers)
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

(defparameter +handlers+
  (list (cons "common/redirect.py" #'redirect)
        (cons "fetch/api/resources/stash-put.py" #'stash-put)
        (cons "fetch/api/resources/stash-take.py" #'stash-take)
        (cons "html/browsers/origin/origin-keyed-agent-clusters/resources/send-oac-header.py"
              #'send-oac-header)))

(defun handler-response (path url &key headers)
  "The response of the Python handler at PATH (relative to the root of the
tests, as \"a/b.py\") for a request for URL (a string or a URL) with the
request HEADERS: (values status headers body), the headers lowercase and the
body a string.  NIL when the handler is not written here."
  (let ((entry (assoc path +handlers+ :test #'string=)))
    (when entry
      (funcall (cdr entry) (if (stringp url) (parse-url url) url) headers))))
