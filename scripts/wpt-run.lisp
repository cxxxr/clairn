;;;; The runner of scripts/wpt-run: testharness.js tests of web-platform-tests
;;;; in a browsing context of the core (clairn/browser: session history,
;;;; layout), without a window, on SBCL.  The contexts that a test opens
;;;; (window.open) are made by the headless embedder of the core.  Every
;;;; request goes to SERVE (as *HTTP-TRANSPORT*), which answers as wptserve.

(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
    (ql:quickload '("clairn" "clairn/wpt") :silent t)))

(defpackage :clairn.wpt-run
  (:use :cl :clairn/util)
  (:import-from :clairn/wpt
                #:*browser-host* #:wpt-host-p #:wpt-port-p #:sub-path-p
                #:substitute-template #:parse-headers-file #:handler-response
                #:pipe-delay #:pipe-headers #:pipe-status))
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
  // test_driver.click: as WebDriver, the element is scrolled into view and
  // the runner clicks the middle of it, in the coordinates of the top window
  window.test_driver_internal.click = function (element) {
    return new Promise(function (resolve, reject) {
      element.scrollIntoView({ block: 'center', inline: 'center' });
      var r = element.getClientRects()[0] || element.getBoundingClientRect();
      var x = r.left + r.width / 2, y = r.top + r.height / 2, local = [x, y];
      for (var w = element.ownerDocument.defaultView; w && w !== w.parent; w = w.parent) {
        var f = w.frameElement;
        if (!f) break;
        var fr = f.getBoundingClientRect();
        x += fr.left + f.clientLeft; y += fr.top + f.clientTop;
      }
      queue.push({ element: element, click: [x, y], local: local, resolve: resolve, reject: reject });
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

(defun run-actions (window browser)
  "Do the actions that testdriver-vendor.js asked for (send_keys, click) in
WINDOW, the top window of BROWSER, and in its frames (a cross-origin one
too: test_driver.bless in a frame whose test context is its parent)."
  (dolist (w (clairn/script/binding::page-windows window))
    (unless (clairn/script/host::window-closed w)
      (run-window-actions w (eq w window) browser))))

(defun run-window-actions (window top browser)
  "RUN-ACTIONS in WINDOW (TOP: the top window of BROWSER, which the runner
clicks as the user does; a frame is clicked at the element itself)."
  (loop
    (when (clairn/script/host::window-closed window) (return))
    (let ((element (clairn/script/binding::unwrap-node
                    (clairn/script:window-eval
                     window "(window.__wptActions && window.__wptActions.length) ? window.__wptActions[0].element : null"))))
      (unless element (return))
      (when (string= (clairn/script:window-eval-string
                      window "window.__wptActions[0].click ? 'click' : ''")
                     "click")
        (clairn/script:window-eval window "window.__wptActions.__clicking = window.__wptActions.shift()")
        (if top
            ;; (the press and the release of the main button, as the user)
            (let ((x (clairn/script:window-eval window "window.__wptActions.__clicking.click[0]"))
                  (y (+ (clairn/script:window-eval window "window.__wptActions.__clicking.click[1]")
                        (clairn/browser/window::browser-view-top browser))))
              (clairn/browser/window::browser-mouse-down browser x y 1 1)
              (clairn/browser/window::browser-mouse-up browser x y 1))
            (clairn/script:user-click
             window element
             (clairn/script:window-eval window "window.__wptActions.__clicking.local[0]")
             (clairn/script:window-eval window "window.__wptActions.__clicking.local[1]")))
        (unless (clairn/script/host::window-closed window)
          (clairn/script:window-eval window "window.__wptActions.__clicking.resolve()"))
        (return))
      (let ((keys (clairn/script:window-eval-string window "window.__wptActions[0].keys")))
        (unless (eq (clairn/script:focused-element window) element)
          (clairn/script:focus-element window element))
        (loop for c across keys
              for key = (cdr (assoc c *webdriver-keys*))
              do (if key
                     (clairn/script:user-key window key)
                     (clairn/script:user-type-text window (string c))))
        (clairn/script:window-eval window "window.__wptActions.shift().resolve()")))))

(defun content-type (path)
  (cond ((string-suffix-p ".js" path) "text/javascript")
        ((string-suffix-p ".css" path) "text/css")
        ((string-suffix-p ".json" path) "application/json")
        ((or (string-suffix-p ".xml" path) (string-suffix-p ".xhtml" path)) "application/xml")
        ((string-suffix-p ".svg" path) "image/svg+xml")
        ((string-suffix-p ".txt" path) "text/plain")
        ((string-suffix-p ".wasm" path) "application/wasm")
        (t "text/html")))

(defvar *generated* '()
  "An alist path -> text: the wrappers of the .window.js or .any.js test
that runs (its page, and the script of its worker).")

(defun read-text (file)
  (clairn/encoding:decode (clairn/platform:read-file-octets file) "UTF-8"))

(setf clairn/wpt::*read-file*
      (lambda (path)
        (let ((file (concat *root* path)))
          (and (probe-file file) (read-text file)))))

(setf clairn/wpt::*read-file-octets*
      (lambda (path)
        (let ((file (concat *root* path)))
          (and (probe-file file) (clairn/platform:read-file-octets file)))))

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
  (let ((parsed (and (not (string-prefix-p "data:" url)) (clairn/url:parse-url url))))
    (cond
      ((string-prefix-p "data:" url) (clairn/script/net::default-fetch url))
      ((and parsed
            (member (clairn/url:url-scheme parsed) '("http" "https") :test #'string=)
            (wpt-host-p (clairn/url:url-host parsed))
            (wpt-port-p (clairn/url:url-effective-port parsed)))
       (let* ((path (subseq (clairn/url:url-path-string parsed) 1))
              (query (clairn/url:url-query parsed))
              (type (list (cons "content-type" (content-type path)))))
         (flet ((text (string &optional (headers type))
                  (values 200 "OK" headers (string-to-utf8 string) url)))
           (cond ((string= path "testharness_runner.html")
                  (text "<!doctype html><title>testharness runner</title>"))
                 ((string= path "resources/testharnessreport.js")
                  (text (if *no-output*
                            (concat "setup({output: false});" *report-script*)
                            *report-script*)))
                 ((string= path "resources/testdriver-vendor.js")
                  (text *testdriver-vendor*))
                 ((assoc path *generated* :test #'string=)
                  (text (cdr (assoc path *generated* :test #'string=))))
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
                                      (append response-headers (pipe-headers query))
                                      (append response-headers (pipe-headers query)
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
                              (let ((status (or (pipe-status query) 200)))
                                ;; (trickle(d<seconds>): the response comes
                                ;; late, at most 2 s here)
                                (let ((delay (pipe-delay query)))
                                  (when (plusp delay) (sleep (min delay 2))))
                                (values status (if (< status 300) "OK" "Status") response-headers
                                        (if (= status 204)
                                            (make-array 0 :element-type '(unsigned-byte 8))
                                            (clairn/platform:read-file-octets file))
                                        url))))
                        (values 404 "Not Found" type (string-to-utf8 "not found") url))))))))
      (t nil))))

(defun transport (url &key (method "GET") headers body)
  "The *HTTP-TRANSPORT* of the run: SERVE, for the browser's fetch."
  (let ((string (if (stringp url) url (clairn/url:url-string url))))
    (multiple-value-bind (status reason response-headers octets)
        (serve string :method method :headers headers :body body)
      (clairn/net:make-response
       :status (or status 404) :reason (or reason "Not Found")
       :url string :headers (or response-headers '())
       :body (or octets (string-to-utf8 "unknown host"))))))

(defun shared-resource-key-p (key)
  "True when KEY (of the resource cache) is a URL under /resources/ of the
checkout (testharness.js and the like)."
  (let* ((scheme (search "://" key))
         (slash (and scheme (position #\/ key :start (+ scheme 3)))))
    (and slash (string-prefix-p "/resources/" (subseq key slash)))))

(defun read-results (window)
  "The results that *REPORT-SCRIPT* left in WINDOW, or \"\"."
  (if (clairn/script/host::window-closed window)
      ""
      (clairn/script:window-eval-string window "typeof __wpt === 'string' ? __wpt : ''")))

(defparameter +any-globals+
  '(("window" . ".any.js")
    ("dedicatedworker" . ".any.worker.html")
    ("dedicatedworker-module" . ".any.worker-module.html")
    ("sharedworker" . ".any.sharedworker.html")
    ("sharedworker-module" . ".any.sharedworker-module.html")
    ("serviceworker" . ".any.serviceworker.html")
    ("serviceworker-module" . ".any.serviceworker-module.html"))
  "The globals that a .any.js test runs in, with the suffix of the file that
runs it there (as wptserve's x.any.worker.html; the window one keeps the
name of the test).")

(defun any-globals (source)
  "The globals (of +ANY-GLOBALS+) that the .any.js test SOURCE asks to run
in with // META: global=, as wptserve reads it: window and dedicatedworker
by default; worker is the three kinds of workers."
  (let ((line (find-if (lambda (l) (string-prefix-p "// META: global=" l))
                       (split-string source #\Newline))))
    (if (null line)
        (list "window" "dedicatedworker")
        (remove-duplicates
         (loop for name in (split-string (strip-ascii-whitespace
                                          (subseq line (length "// META: global=")))
                                         #\,)
               for g = (strip-ascii-whitespace name)
               append (if (string= g "worker")
                          (list "dedicatedworker" "sharedworker" "serviceworker")
                          (and (assoc g +any-globals+ :test #'string=) (list g))))
         :test #'string= :from-end t))))

(defun any-variant (path)
  "When PATH (without its query) names a worker variant of a .any.js test,
the test (x.any.js) and the global; otherwise nil."
  (loop for (global . suffix) in (rest +any-globals+)
        when (string-suffix-p suffix path)
          return (values (concat (subseq path 0 (- (length path) (length suffix))) ".any.js")
                         global)))

(defun meta-scripts (source)
  (loop for line in (split-string source #\Newline)
        when (string-prefix-p "// META: script=" line)
          collect (strip-ascii-whitespace (subseq line (length "// META: script=")))))

(defun long-timeout-p (source)
  (search (format nil "~%// META: timeout=long") (concat (string #\Newline) source)))

(defun js-wrapper (path)
  "The HTML that runs the .window.js / .any.js test at PATH in a window."
  (let ((source (read-text (concat *root* path))))
    (with-output-to-string (out)
      (format out "<!doctype html><meta charset=utf-8>~%")
      ;; (as wptserve: the test is given the long timeout)
      (when (long-timeout-p source)
        (format out "<meta name=timeout content=long>~%"))
      (when (string-suffix-p ".any.js" path)
        (format out "<script>self.GLOBAL = {isWindow: function () { return true; }, isWorker: function () { return false; }, isShadowRealm: function () { return false; }};</script>~%"))
      (format out "<script src=/resources/testharness.js></script>~%<script src=/resources/testharnessreport.js></script>~%")
      (dolist (script (meta-scripts source))
        (format out "<script src=\"~A\"></script>~%" script))
      (format out "<div id=log></div>~%<script src=\"/~A\"></script>~%" path))))

(defun any-worker-wrappers (test global page query)
  "The page (PAGE, a worker variant of the .any.js TEST in GLOBAL) and the
script of its worker, as wptserve writes them: an alist path -> text."
  (let* ((source (read-text (concat *root* test)))
         (module (string-suffix-p "-module" global))
         (script (concat (subseq test 0 (- (length test) 3))
                         (if module ".worker-module.js" ".worker.js")))
         (src (format nil "/~A~@[~A~]" script query))
         (options (if module ", {type: 'module'}" "")))
    (list
     (cons page
           (with-output-to-string (out)
             (format out "<!doctype html><meta charset=utf-8>~%")
             (when (long-timeout-p source)
               (format out "<meta name=timeout content=long>~%"))
             (format out "<script src=/resources/testharness.js></script>~%<script src=/resources/testharnessreport.js></script>~%<div id=log></div>~%<script>~%")
             (cond ((string-prefix-p "dedicatedworker" global)
                    (format out "fetch_tests_from_worker(new Worker(~S~A));~%" src options))
                   ((string-prefix-p "sharedworker" global)
                    (format out "fetch_tests_from_worker(new SharedWorker(~S~A));~%" src options))
                   (t
                    (format out "(async function () {
  const scope = 'does/not/exist';
  let reg = await navigator.serviceWorker.getRegistration(scope);
  if (reg) await reg.unregister();
  reg = await navigator.serviceWorker.register(~S, {scope~A});
  fetch_tests_from_worker(reg.installing);
})();~%" src (if module ", type: 'module'" ""))))
             (format out "</script>~%")))
     (cons script
           (with-output-to-string (out)
             (format out "self.GLOBAL = {isWindow: function () { return false; }, isWorker: function () { return true; }, isShadowRealm: function () { return false; }};~%")
             (flet ((load-script (url)
                      (if module
                          (format out "import ~S;~%" url)
                          (format out "importScripts(~S);~%" url))))
               (load-script "/resources/testharness.js")
               (dolist (s (meta-scripts source)) (load-script s))
               (load-script (concat "/" test)))
             (format out "done();~%"))))))

(defun got-focus (window)
  "WINDOW (a page) had the focus last: a client of the service workers of
its origin, ordered so in clients.matchAll()."
  (when window
    (clairn/script/worker::note-service-worker-client window)
    (setf (clairn/script/host::wdata :focus-order window)
          (incf clairn/script/interaction::*focus-count*))))

(defun run-file (path)
  "Run the test at PATH (relative to the root).  A list: the harness status
and (status name message) for each subtest; or (:error message)."
  (let* ((query (position #\? path))   ; FILE?QUERY runs FILE with that query
         (file (subseq path 0 query))
         (js (string-suffix-p ".js" file))
         (any-global (nth-value 1 (any-variant file)))
         ;; x.window.js runs in x.window.html, as with wptserve
         (page (if js (concat (subseq file 0 (- (length file) 3)) ".html") file))
         (generated (cond (js (list (cons page (js-wrapper file))))
                           (any-global
                            (any-worker-wrappers (any-variant file) any-global page
                                                 (and query (subseq path query))))))
         ;; (a service worker needs a secure context)
         (url (concat (origin (or (search ".https." file)
                                  (and any-global (search "serviceworker" any-global))))
                      page (if query (subseq path query) "")))
         (html (if generated (cdr (first generated)) (read-text (concat *root* file))))
         ;; (WPT_CONSOLE=1: the console of the pages goes to stderr)
         (clairn/script:*console-to-stderr* (and (sb-ext:posix-getenv "WPT_CONSOLE") t))
         ;; (as WPT runs browsers: window.open needs no user activation)
         (clairn/script:*block-popups* nil)
         (clairn/browser/scripting::*script-log* nil)
         ;; <meta name=timeout content=long>: WPT gives such a test 6 times as long
         (*long* (or (search "name=timeout content=long" html)
                     (search "name=\"timeout\" content=\"long\"" html)))
         (clairn/script/binding::*script-time-limit-ms* (if *long* 48000 8000))
         (browser (clairn/browser:make-browser
                   :width 800 :height 600 :scripting t
                   :embedder (clairn/browser:make-headless-embedder)))
         (window nil)
         ;; (as wptrunner: a window of /testharness_runner.html of the
         ;; origin, which opened the test's window and had the focus before
         ;; it; the service workers see it in clients.matchAll())
         (runner (and (string-prefix-p "service-workers/" file)
                      (clairn/browser:make-browser
                       :width 800 :height 600 :scripting t
                       :embedder (clairn/browser:make-headless-embedder)))))
    ;; (set, not bound: frames load in other threads)
    ;; (the cache of the session keeps the shared files of /resources/;
    ;; not testharnessreport.js, which differs with *NO-OUTPUT*, nor the
    ;; files of the tests: a .sub. file answers each request differently,
    ;; as its {{headers[referer]}})
    (let ((cache clairn/browser/loader::*resource-cache*))
      (loop for key in (loop for k being the hash-keys of cache
                             unless (and (shared-resource-key-p k)
                                         (not (search "/resources/testharnessreport.js" k)))
                               collect k)
            do (remhash key cache)))
    (setf clairn/net:*http-transport* #'transport
          *generated* generated
          *no-output* (and (or *long* (search "/resources/testdriver.js" html)) t))
    (unwind-protect
         (progn
           (when runner
             (clairn/browser:browser-navigate
              runner (concat (subseq url 0 (1+ (position #\/ url :start (+ 3 (search "://" url)))))
                             "testharness_runner.html"))
             (got-focus (clairn/browser/window::browser-window runner)))
           (clairn/browser:browser-navigate browser url)
           (setf window (clairn/browser/window::browser-window browser))
           ;; (as wptrunner, the runner opened the test's window)
           (when runner
             (let ((context (clairn/browser/window::browser-context browser))
                   (opener (clairn/browser/window::browser-window runner)))
               (when (and context opener)
                 (setf (clairn/script:context-opener context) opener)))
             (got-focus window))
           (unless window
             (return-from run-file
               (list :error (format nil "not loaded~@[ (~A)~]"
                                    (clairn/browser::browser-error browser)))))
           ;; Wait for the results as long as testharness.js waits for the
           ;; tests (its own timeout then reports the unfinished ones), and a
           ;; little more: a fixed shorter wait made the results depend on
           ;; how busy the machine was.
           (let ((limit (+ (if *long* 60000 10000) 5000))
                 (start (get-internal-real-time))
                 (result ""))
             (loop
               (clairn/browser:browser-wait browser 200)
               (run-actions window browser)
               (setf result (read-results window))
               (when (or (plusp (length result))
                         (clairn/script/host::window-closed window)
                         (>= (floor (* 1000 (- (get-internal-real-time) start))
                                    internal-time-units-per-second)
                             limit))
                 (return)))
             (if (zerop (length result))
                 (list :error (format nil "no result~@[ (~A)~]"
                                      (first (clairn/script:window-errors window))))
                 (let ((lines (split-string result #\Newline)))
                   (cons (first (split-string (first lines) #\Tab))
                         (mapcar (lambda (line)
                                   (let ((parts (split-string line #\Tab)))
                                     (list (parse-integer (first parts) :junk-allowed t)
                                           (second parts) (or (third parts) ""))))
                                 (rest lines)))))))
      (dolist (b (clairn/browser/embedder::related-contexts browser))
        (clairn/browser:browser-discard b))
      (when runner (clairn/browser:browser-discard runner)))))

(defun test-file-p (path)
  (and (not (search "/support/" path)) (not (search "/resources/" path))
       (not (search "/crashtests/" path)) (not (search "-manual." path))
       (not (search "/tools/" path))
       (or (string-suffix-p ".window.js" path) (string-suffix-p ".any.js" path)
           (and (or (string-suffix-p ".html" path) (string-suffix-p ".htm" path))
                (search "testharness.js" (read-text (concat *root* path)))))))

(defun variants (path)
  "PATH, once for each of its variants (as wptserve: <meta name=variant
content=?QUERY> of an HTML test, // META: variant=?QUERY of a .js one), or
alone when it has none or names its query."
  (if (position #\? path)
      (list path)
      (let* ((text (read-text (concat *root* path)))
             (found
               (if (string-suffix-p ".js" path)
                   (loop for line in (split-string text #\Newline)
                         when (string-prefix-p "// META: variant=" line)
                           collect (strip-ascii-whitespace
                                    (subseq line (length "// META: variant="))))
                   (loop with start = 0
                         for at = (search "<meta name=\"variant\" content=\"" text :start2 start)
                         while at
                         collect (let* ((from (+ at (length "<meta name=\"variant\" content=\"")))
                                        (end (position #\" text :start from)))
                                   (setf start (or end from))
                                   (subseq text from end))))))
        (let ((files (if (string-suffix-p ".any.js" path)
                         ;; (a .any.js test runs in each of its globals)
                         (loop with stem = (subseq path 0 (- (length path) (length ".any.js")))
                               for global in (any-globals text)
                               collect (concat stem (cdr (assoc global +any-globals+
                                                                :test #'string=))))
                         (list path))))
          (loop for file in files
                append (if found
                           (mapcar (lambda (query) (concat file query)) found)
                           (list file)))))))

(defun files-under (path)
  (let ((full (concat *root* (subseq path 0 (position #\? path)))))
    (cond
      ((any-variant (subseq path 0 (position #\? path)))
       ;; (a worker variant of a .any.js test, as x.any.worker.html)
       (list path))
      ((and (probe-file full) (pathname-name (probe-file full)))
       (variants path))
      (t
       (loop for rel in (sort (loop for f in (directory (concat full (if (string-suffix-p "/" full) "" "/")
                                                                "**/*.*"))
                                    for rel = (subseq (namestring f) (length (namestring (truename *root*))))
                                    when (test-file-p rel) collect rel)
                              #'string<)
             append (variants rel))))))

;;; ---- running the files
;;;
;;; Most of the time of a run is spent waiting: a test that never finishes
;;; keeps its file until the timeout of testharness.js (10 or 60 seconds),
;;; and the files ran one after another in one process, whose heap also grew
;;; until it was exhausted.  So the files are run by worker processes
;;; (WPT_JOBS of them at once, 6 by default), +BATCH-SIZE+ files a process.
;;; A worker that dies (an exhausted heap) costs the file it was running:
;;; the files after it go to a new worker.  The output is the same, in the
;;; same order, as one process would print.

(defparameter +batch-size+ 3)

(defun run-one (file)
  "The result of FILE: (status (code name message)...) or (:error message)."
  (handler-case (sb-ext:with-timeout 180 (run-file file))
    (sb-ext:timeout () (list :error "timeout"))
    (storage-condition () (list :error "storage exhausted"))
    (error (e) (list :error (remove #\Newline (format nil "~A" e))))))

(defun report (file result)
  "Print the lines of FILE's RESULT; return the passed and total subtests
and whether the file passed completely."
  (cond ((eq (first result) :error)
         (format t "ERROR 0/1 ~A: ~A~%" file
                 (let ((m (second result))) (subseq m 0 (min 200 (length m)))))
         (values 0 1 nil))
        (t
         (let* ((tests (rest result))
                (ok (count 0 tests :key #'first))
                (n (max 1 (length tests)))
                (clean (and tests (= ok (length tests)))))
           (format t "~A ~D/~D ~A~@[ (harness status ~A)~]~%"
                   (if clean "PASS" "FAIL") ok n file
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
                               m))))))
           (values ok n clean)))))

(defparameter +record-mark+ "@@wpt-run ")

(defun run-worker (files)
  "In a worker: run FILES; the result of each is a record: a mark line with
the counts and the file, then the lines that REPORT prints."
  (dolist (file files)
    (let* ((counts nil)
           (text (with-output-to-string (*standard-output*)
                   (setf counts (multiple-value-list (report file (run-one file)))))))
      (destructuring-bind (ok n clean) counts
        (format t "~A~D ~D ~D ~A~%~A" +record-mark+ ok n (if clean 1 0) file text))
      (finish-output))))

(defvar *here* (directory-namestring *load-truename*))

(defun start-worker (files output)
  (sb-ext:run-program "sbcl"
                      (append (list "--dynamic-space-size" "4GB" "--noinform" "--non-interactive"
                                    "--no-userinit"
                                    "--eval" "(setf sb-impl::*default-external-format* :utf-8)"
                                    "--load" (concat *here* "sbcl-load.lisp")
                                    "--load" (concat *here* "wpt-run.lisp")
                                    "--" "--worker")
                              (and *verbose* (list "-v"))
                              files)
                      :search t :wait nil :input nil :output output
                      :if-output-exists :supersede :error t))

(defun read-records (output)
  "The records in the file OUTPUT of a worker: (file ok n clean text)..."
  (let ((records '()) (current nil) (lines '()))
    (flet ((finish ()
             (when current
               (push (append current (list (format nil "~{~A~%~}" (reverse lines))))
                     records))
             (setf lines '())))
      (with-open-file (in output :external-format :utf-8 :if-does-not-exist nil)
        (when in
          (loop for line = (read-line in nil) while line
                do (if (string-prefix-p +record-mark+ line)
                       (let ((parts (split-string (subseq line (length +record-mark+)) #\Space)))
                         (finish)
                         (setf current
                               (list (format nil "~{~A~^ ~}" (nthcdr 3 parts))
                                     (parse-integer (first parts))
                                     (parse-integer (second parts))
                                     (string= (third parts) "1"))))
                       (when current (push line lines))))))
      (finish))
    (nreverse records)))

(defun jobs ()
  (let ((value (sb-ext:posix-getenv "WPT_JOBS")))
    (max 1 (or (and value (parse-integer value :junk-allowed t)) 6))))

(defun run-files (files on-result)
  "Run FILES in workers, calling ON-RESULT with the file and (ok n clean text)
as each worker finishes."
  (let ((queue (loop for rest on files by (lambda (l) (nthcdr +batch-size+ l))
                     collect (subseq rest 0 (min +batch-size+ (length rest)))))
        (done (make-hash-table :test #'equal))
        (running '())
        (count 0)
        (prefix (format nil "/tmp/clairn-wpt-~D-" (sb-unix:unix-getpid))))
    (loop
      (loop while (and queue (< (length running) (jobs)))
            do (let ((batch (pop queue))
                     (output (format nil "~A~D.out" prefix (incf count))))
                 (push (list (start-worker batch output) batch output) running)))
      (when (null running) (return))
      (sleep 0.2)
      (dolist (entry running)
        (destructuring-bind (process batch output) entry
          (unless (sb-ext:process-alive-p process)
            (setf running (remove entry running))
            (dolist (record (read-records output))
              (setf (gethash (first record) done) t)
              (funcall on-result (first record) (rest record)))
            (when (probe-file output) (delete-file output))
            ;; a worker that died: the first file without a result killed it,
            ;; and the rest go to another worker
            (let ((missing (remove-if (lambda (f) (gethash f done)) batch)))
              (when missing
                (setf (gethash (first missing) done) t)
                (funcall on-result (first missing)
                         (list 0 1 nil
                               (format nil "ERROR 0/1 ~A: the worker died (exit code ~A)~%"
                                       (first missing) (sb-ext:process-exit-code process))))
                (when (rest missing)
                  (push (rest missing) queue))))
            (sb-ext:process-close process)))))))

(defun run-all (paths)
  "Run the files under PATHS, printing their results in order (as soon as the
ones before them are known) and the totals of each path."
  (let* ((groups (mapcar (lambda (path) (cons path (files-under path))) paths))
         (order (loop for g in groups append (mapcar (lambda (f) (cons g f)) (rest g))))
         (results (make-hash-table :test #'equal))
         (sums (make-hash-table :test #'eq))
         (grand (list 0 0 0 0)))
    (labels ((summary (label sum)
               (destructuring-bind (pass total clean files) sum
                 (format t "== ~A: ~D of ~D subtests pass (~,1F%); ~D of ~D files pass completely~%"
                         label pass total (if (plusp total) (* 100.0 (/ pass total)) 0)
                         clean files)))
             (flush ()
               (loop while (and order (gethash (cdr (first order)) results))
                     do (destructuring-bind (group . file) (pop order)
                          (destructuring-bind (ok n clean text) (gethash file results)
                            (write-string text)
                            (let ((sum (or (gethash group sums)
                                           (setf (gethash group sums) (list 0 0 0 0)))))
                              (dolist (s (list sum grand))
                                (incf (first s) ok) (incf (second s) n)
                                (when clean (incf (third s)))
                                (incf (fourth s))))
                            ;; the last file of its path
                            (unless (and order (eq (car (first order)) group))
                              (summary (first group) (gethash group sums)))))
                        (finish-output))))
      ;; (paths without files)
      (dolist (g groups)
        (unless (rest g) (setf (gethash g sums) (list 0 0 0 0))))
      (run-files (remove-duplicates (mapcar #'cdr order) :test #'string= :from-end t)
                 (lambda (file result)
                   (setf (gethash file results) result)
                   (flush)))
      (dolist (g groups)
        (unless (rest g) (summary (first g) (gethash g sums))))
      (when (rest paths)
        (summary "total" grand)))))

(let* ((args (rest (member "--" sb-ext:*posix-argv* :test #'string=)))
       (worker (and (member "--worker" args :test #'string=) t))
       (*verbose* (and (member "-v" args :test #'string=) t))
       (paths (remove-if (lambda (a) (member a '("-v" "--worker") :test #'string=)) args)))
  (if worker
      (run-worker paths)
      (run-all (or paths '("dom/nodes" "dom/events" "dom/collections" "dom/lists" "dom/traversal")))))
