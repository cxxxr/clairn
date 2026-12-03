;;;; The runner of scripts/wpt-run: testharness.js tests of web-platform-tests
;;;; in a browsing context of the core (clairn.browser: session history,
;;;; layout), without a window, on SBCL.  The contexts that a test opens
;;;; (window.open) are made by the headless embedder of the core.  Every
;;;; request goes to SERVE (as *HTTP-TRANSPORT*), which answers as wptserve.

(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
    (ql:quickload '("clairn" "clairn/wpt") :silent t)))

(defpackage :clairn.wpt-run
  (:use :cl :clairn.util)
  (:import-from :clairn/wpt
                #:*browser-host* #:wpt-host-p #:wpt-port-p #:sub-path-p
                #:substitute-template #:parse-headers-file #:handler-response))
(in-package :clairn.wpt-run)

(defvar *root* (let ((r (sb-ext:posix-getenv "WPT_ROOT")))
                 (if (string-suffix-p "/" r) r (concat r "/"))))
(defvar *verbose* nil)
(defun origin (https)
  "The origin of the tests (wptserve's first http or https port)."
  (format nil "~A://~A:~D/" (if https "https" "http") *browser-host* (if https 8443 8000)))

(defvar *long* nil
  "True while a test with <meta name=timeout content=long> runs: then
testharness.js does not build the table of the results in the page (they
are read from __wpt), which takes longer than some of those tests (setup()
is not called for the others: it changes what some tests see).")

(defparameter *report-script*
  "add_completion_callback(function (tests, status) {
  var lines = [String(status.status) + '\\t' + String(status.message || '').replace(/[\\t\\n\\r]/g, ' ')];
  for (var i = 0; i < tests.length; i++) {
    var t = tests[i];
    lines.push(t.status + '\\t' + String(t.name).replace(/[\\t\\n\\r]/g, ' ') + '\\t' + String(t.message || '').replace(/[\\t\\n\\r]/g, ' '));
  }
  window.__wpt = lines.join('\\n');
});
")

(defvar *no-output* nil
  "True while a test runs whose results testharness.js should not show in
the page: the long ones (*LONG*) and those that use testdriver.js (the
automation of WPT runs them so; some replace the body, and with it the
table that testharness.js later fills).")

(defparameter *testdriver-vendor*
  "// (scripts/wpt-run) test_driver.send_keys: the runner takes the request
// from __wptActions and types the keys as the user.
(function () {
  var queue = [];
  window.__wptActions = queue;
  window.test_driver_internal.in_automation = true;
  window.test_driver_internal.send_keys = function (element, keys) {
    return new Promise(function (resolve, reject) {
      queue.push({ element: element, keys: String(keys), resolve: resolve, reject: reject });
    });
  };
})();
"
  "The testdriver-vendor.js of the run: the actions that it does as the user.")

(defparameter *webdriver-keys*
  ;; the WebDriver key codes (U+E000...) -> the keys of USER-KEY
  '((#\U+E003 . :backspace) (#\U+E017 . :delete) (#\U+E004 . :tab)
    (#\U+E006 . :return) (#\U+E007 . :enter) (#\U+E00C . :escape)
    (#\U+E010 . :end) (#\U+E011 . :home) (#\U+E012 . :left) (#\U+E013 . :up)
    (#\U+E014 . :right) (#\U+E015 . :down)))

(defun run-actions (window)
  "Do the actions that testdriver-vendor.js asked for (send_keys) in WINDOW."
  (loop
    (when (clairn.script::window-closed window) (return))
    (let ((element (clairn.script::unwrap-node
                    (clairn.script:window-eval
                     window "(window.__wptActions && window.__wptActions.length) ? window.__wptActions[0].element : null"))))
      (unless element (return))
      (let ((keys (clairn.script:window-eval-string window "window.__wptActions[0].keys")))
        (unless (eq (clairn.script::focused-element window) element)
          (clairn.script::focus-element window element))
        (loop for c across keys
              for key = (cdr (assoc c *webdriver-keys*))
              do (if key
                     (clairn.script::user-key window key)
                     (clairn.script::user-type-text window (string c))))
        (clairn.script:window-eval window "window.__wptActions.shift().resolve()")))))

(defun content-type (path)
  (cond ((string-suffix-p ".js" path) "text/javascript")
        ((string-suffix-p ".css" path) "text/css")
        ((string-suffix-p ".json" path) "application/json")
        ((or (string-suffix-p ".xml" path) (string-suffix-p ".xhtml" path)) "application/xml")
        ((string-suffix-p ".svg" path) "image/svg+xml")
        ((string-suffix-p ".txt" path) "text/plain")
        ((string-suffix-p ".wasm" path) "application/wasm")
        (t "text/html")))

(defvar *generated* nil "path -> text, for the wrappers of .window.js and .any.js tests")

(defun read-text (file)
  (clairn.encoding:decode (clairn.platform:read-file-octets file) "UTF-8"))

(defun headers-file (file url request-headers)
  "The headers of FILE from its .headers (or .sub.headers) file and those of
__dir__ beside it, as wptserve reads them."
  (flet ((load-headers (base)
           (let ((sub (concat base ".sub.headers")) (plain (concat base ".headers")))
             (cond ((probe-file sub)
                    (parse-headers-file
                     (substitute-template (read-text sub) url :headers request-headers
                                                              :root *root* :escape :none)))
                   ((probe-file plain) (parse-headers-file (read-text plain)))))))
    (append (load-headers (concat (directory-namestring file) "__dir__"))
            (load-headers file))))

(defun pipe-headers (query)
  "The headers that the pipe=header(NAME,VALUE)|... of QUERY sets, as wptserve's pipes."
  (let ((pipe (cdr (assoc "pipe" (clairn/wpt::query-parameters query) :test #'string=))))
    (when pipe
      (loop for start = (search "header(" pipe) then (search "header(" pipe :start2 end)
            for comma = (and start (position #\, pipe :start (+ start 7)))
            for end = (and comma (position #\) pipe :start comma))
            while end
            collect (let ((value (subseq pipe (1+ comma) end)))
                      ;; (header(NAME,VALUE,True): the third argument, append)
                      (dolist (flag '(",True" ",False"))
                        (when (string-suffix-p flag value)
                          (setf value (subseq value 0 (- (length value) (length flag))))))
                      (cons (ascii-downcase
                             (strip-ascii-whitespace (subseq pipe (+ start 7) comma)))
                            (strip-ascii-whitespace value)))))))

(defun serve (url &key method headers body cache &allow-other-keys)
  "The host's fetch: every host name and port of the test origins
(www1.web-platform.test:8000, web-platform.test:8443 ...) reaches the files
of the checkout, as with wptserve.  .sub. files have their templates
substituted."
  (declare (ignore cache))
  (let ((parsed (and (not (string-prefix-p "data:" url)) (clairn.url:parse-url url))))
    (cond
      ((string-prefix-p "data:" url) (clairn.script::default-fetch url))
      ((and parsed
            (member (clairn.url:url-scheme parsed) '("http" "https") :test #'string=)
            (wpt-host-p (clairn.url:url-host parsed))
            (wpt-port-p (clairn.url:url-effective-port parsed)))
       (let* ((path (subseq (clairn.url:url-path-string parsed) 1))
              (query (clairn.url:url-query parsed))
              (type (list (cons "content-type" (content-type path)))))
         (flet ((text (string &optional (headers type))
                  (values 200 "OK" headers (string-to-utf8 string) url)))
           (cond ((string= path "resources/testharnessreport.js")
                  (text (if *no-output*
                            (concat "setup({output: false});" *report-script*)
                            *report-script*)))
                 ((string= path "resources/testdriver-vendor.js")
                  (text *testdriver-vendor*))
                 ((and *generated* (string= path (car *generated*)))
                  (text (cdr *generated*)))
                 ((string-suffix-p ".py" path)
                  ;; a Python handler of wptserve, written in Lisp (src/wpt.lisp)
                  (multiple-value-bind (status response-headers body)
                      (handler-response path parsed :headers headers :method (or method "GET")
                                                    :body body)
                    (if status
                        (let ((body (if (stringp body) (string-to-utf8 body) body)))
                          ;; (wptserve sets Content-Length)
                          (values status (if (< status 300) "OK" "Found")
                                  (if (assoc "content-length" response-headers
                                             :test #'string=)
                                      response-headers
                                      (append response-headers
                                              (list (cons "content-length"
                                                          (princ-to-string
                                                           (length (or body "")))))))
                                  body url))
                        (values 501 "Not Implemented" type
                                (string-to-utf8 "the handler is not written in src/wpt.lisp")
                                url))))
                 (t
                  ;; (wptserve's alias)
                  (let* ((file (concat *root* (if (string= path "resources/WebIDLParser.js")
                                                  "resources/webidl2/lib/webidl2.js"
                                                  path)))
                         (found (probe-file file)))
                    (if (and found (pathname-name found))
                        (let* ((extra (append (pipe-headers query)
                                              (headers-file file parsed headers)))
                               (response-headers
                                 (append (if (assoc "content-type" extra :test #'ascii-equal)
                                             '()
                                             type)
                                         (mapcar (lambda (h) (cons (ascii-downcase (car h)) (cdr h)))
                                                 extra))))
                          (if (or (sub-path-p path) (search "pipe=sub" (or query "")))
                              (handler-case
                                  (text (substitute-template
                                         (read-text file) parsed
                                         :headers headers :root *root*
                                         :escape (if (some (lambda (e) (string-suffix-p e path))
                                                           '(".html" ".htm" ".xht" ".xhtml"
                                                             ".xml" ".svg"))
                                                     :html :none))
                                        response-headers)
                                (error (e)
                                  (values 500 "Internal Server Error" type
                                          (string-to-utf8 (princ-to-string e)) url)))
                              (values 200 "OK" response-headers
                                      (clairn.platform:read-file-octets file) url)))
                        (values 404 "Not Found" type (string-to-utf8 "not found") url))))))))
      (t nil))))

(defun transport (url &key (method "GET") headers body)
  "The *HTTP-TRANSPORT* of the run: SERVE, for the browser's fetch."
  (let ((string (if (stringp url) url (clairn.url:url-string url))))
    (multiple-value-bind (status reason response-headers octets)
        (serve string :method method :headers headers :body body)
      (clairn.net:make-response
       :status (or status 404) :reason (or reason "Not Found")
       :url string :headers (or response-headers '())
       :body (or octets (string-to-utf8 "unknown host"))))))

(defun read-results (window)
  "The results that *REPORT-SCRIPT* left in WINDOW, or \"\"."
  (if (clairn.script::window-closed window)
      ""
      (clairn.script:window-eval-string window "typeof __wpt === 'string' ? __wpt : ''")))

(defun js-wrapper (path)
  "The HTML that runs the .window.js / .any.js test at PATH."
  (let ((source (read-text (concat *root* path))))
    (with-output-to-string (out)
      (format out "<!doctype html><meta charset=utf-8>~%")
      ;; (as wptserve: the test is given the long timeout)
      (when (search (format nil "~%// META: timeout=long") (concat (string #\Newline) source))
        (format out "<meta name=timeout content=long>~%"))
      (format out "<script src=/resources/testharness.js></script>~%<script src=/resources/testharnessreport.js></script>~%")
      (dolist (line (split-string source #\Newline))
        (when (string-prefix-p "// META: script=" line)
          (format out "<script src=\"~A\"></script>~%"
                  (strip-ascii-whitespace (subseq line (length "// META: script="))))))
      (format out "<div id=log></div>~%<script src=\"/~A\"></script>~%" path))))

(defun run-file (path)
  "Run the test at PATH (relative to the root).  A list: the harness status
and (status name message) for each subtest; or (:error message)."
  (let* ((query (position #\? path))   ; FILE?QUERY runs FILE with that query
         (file (subseq path 0 query))
         (js (string-suffix-p ".js" file))
         ;; x.window.js runs in x.window.html, as with wptserve
         (page (if js (concat (subseq file 0 (- (length file) 3)) ".html") file))
         (*generated* (and js (cons page (js-wrapper file))))
         (url (concat (origin (search ".https." file)) page
                      (if query (subseq path query) "")))
         (html (if js (cdr *generated*) (read-text (concat *root* file))))
         ;; (WPT_CONSOLE=1: the console of the pages goes to stderr)
         (clairn.script:*console-to-stderr* (and (sb-ext:posix-getenv "WPT_CONSOLE") t))
         ;; (as WPT runs browsers: window.open needs no user activation)
         (clairn.script:*block-popups* nil)
         (clairn.browser::*script-log* nil)
         ;; <meta name=timeout content=long>: WPT gives such a test 6 times as long
         (*long* (search "name=timeout content=long" html))
         (clairn.script::*script-time-limit-ms* (if *long* 48000 8000))
         (browser (clairn.browser:make-browser
                   :width 800 :height 600 :scripting t
                   :embedder (clairn.browser:make-headless-embedder)))
         (window nil))
    ;; (set, not bound: frames load in other threads)
    ;; (testharnessreport.js differs with *NO-OUTPUT*: not from the cache of the session)
    (let ((cache clairn.browser::*resource-cache*))
      (loop for key in (loop for k being the hash-keys of cache
                             when (search "/resources/testharnessreport.js" k) collect k)
            do (remhash key cache)))
    (setf clairn.net:*http-transport* #'transport
          *no-output* (and (or *long* (search "/resources/testdriver.js" html)) t))
    (unwind-protect
         (progn
           (clairn.browser:browser-navigate browser url)
           (setf window (clairn.browser::browser-window browser))
           (unless window
             (return-from run-file
               (list :error (format nil "not loaded~@[ (~A)~]"
                                    (clairn.browser::browser-error browser)))))
           ;; Wait for the results as long as testharness.js waits for the
           ;; tests (its own timeout then reports the unfinished ones), and a
           ;; little more: a fixed shorter wait made the results depend on
           ;; how busy the machine was.
           (let ((limit (+ (if *long* 60000 10000) 5000))
                 (start (get-internal-real-time))
                 (result ""))
             (loop
               (clairn.browser:browser-wait browser 200)
               (run-actions window)
               (setf result (read-results window))
               (when (or (plusp (length result))
                         (clairn.script::window-closed window)
                         (>= (floor (* 1000 (- (get-internal-real-time) start))
                                    internal-time-units-per-second)
                             limit))
                 (return)))
             (if (zerop (length result))
                 (list :error (format nil "no result~@[ (~A)~]"
                                      (first (clairn.script:window-errors window))))
                 (let ((lines (split-string result #\Newline)))
                   (cons (first (split-string (first lines) #\Tab))
                         (mapcar (lambda (line)
                                   (let ((parts (split-string line #\Tab)))
                                     (list (parse-integer (first parts) :junk-allowed t)
                                           (second parts) (or (third parts) ""))))
                                 (rest lines)))))))
      (dolist (b (clairn.browser::related-contexts browser))
        (clairn.browser:browser-discard b)))))

(defun test-file-p (path)
  (and (not (search "/support/" path)) (not (search "/resources/" path))
       (not (search "/crashtests/" path)) (not (search "-manual." path))
       (not (search "/tools/" path))
       (or (string-suffix-p ".window.js" path) (string-suffix-p ".any.js" path)
           (and (or (string-suffix-p ".html" path) (string-suffix-p ".htm" path))
                (search "testharness.js" (read-text (concat *root* path)))))))

(defun files-under (path)
  (let ((full (concat *root* (subseq path 0 (position #\? path)))))
    (if (and (probe-file full) (pathname-name (probe-file full)))
        (list path)
        (sort (loop for f in (directory (concat full (if (string-suffix-p "/" full) "" "/")
                                                "**/*.*"))
                    for rel = (subseq (namestring f) (length (namestring (truename *root*))))
                    when (test-file-p rel) collect rel)
              #'string<))))

(defun run-all (paths)
  (let ((grand-pass 0) (grand-total 0) (grand-files 0) (grand-clean 0))
    (dolist (path paths)
      (let ((pass 0) (total 0) (files 0) (clean 0))
        (dolist (file (files-under path))
          (let ((result (handler-case
                            (sb-ext:with-timeout 180 (run-file file))
                          (sb-ext:timeout () (list :error "timeout"))
                          (storage-condition () (list :error "storage exhausted"))
                          (error (e) (list :error (remove #\Newline (format nil "~A" e)))))))
            (incf files)
            (cond ((eq (first result) :error)
                   (incf total)
                   (format t "ERROR 0/1 ~A: ~A~%" file
                           (let ((m (second result))) (subseq m 0 (min 200 (length m))))))
                  (t
                   (let* ((tests (rest result))
                          (ok (count 0 tests :key #'first))
                          (n (max 1 (length tests))))
                     (incf pass ok) (incf total n)
                     (when (and tests (= ok (length tests))) (incf clean))
                     (format t "~A ~D/~D ~A~@[ (harness status ~A)~]~%"
                             (if (and tests (= ok (length tests))) "PASS" "FAIL") ok n file
                             (and (string/= (first result) "0") (first result)))
                     (when *verbose*
                       (dolist (test tests)
                         (unless (eql (first test) 0)
                           (format t "    ~[PASS~;FAIL~;TIMEOUT~;NOTRUN~:;?~] ~A~%        ~A~%"
                                   (first test) (second test)
                                   ;; (the start and the end of a long message:
                                   ;; assert_throws_dom puts the function first)
                                   (let ((m (third test)))
                                     (if (> (length m) 400)
                                         (concat (subseq m 0 150) " ... "
                                                 (subseq m (- (length m) 250)))
                                         m)))))))))
            (finish-output)))
        (format t "== ~A: ~D of ~D subtests pass (~,1F%); ~D of ~D files pass completely~%"
                path pass total (if (plusp total) (* 100.0 (/ pass total)) 0) clean files)
        (incf grand-pass pass) (incf grand-total total)
        (incf grand-files files) (incf grand-clean clean)))
    (when (rest paths)
      (format t "== total: ~D of ~D subtests pass (~,1F%); ~D of ~D files pass completely~%"
              grand-pass grand-total
              (if (plusp grand-total) (* 100.0 (/ grand-pass grand-total)) 0)
              grand-clean grand-files))))

(let* ((args (rest (member "--" sb-ext:*posix-argv* :test #'string=)))
       (*verbose* (and (member "-v" args :test #'string=) t))
       (paths (remove "-v" args :test #'string=)))
  (run-all (or paths '("dom/nodes" "dom/events" "dom/collections" "dom/lists" "dom/traversal"))))
