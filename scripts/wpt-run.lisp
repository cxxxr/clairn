;;;; The runner of scripts/wpt-run: testharness.js tests of web-platform-tests
;;;; in a clairn.script window (no layout), on SBCL.

(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
    (ql:quickload "clairn/script" :silent t)))

(defpackage :clairn.wpt (:use :cl :clairn.util))
(in-package :clairn.wpt)

(defvar *root* (let ((r (sb-ext:posix-getenv "WPT_ROOT")))
                 (if (string-suffix-p "/" r) r (concat r "/"))))
(defvar *verbose* nil)
(defvar *origin* "http://wpt.test/")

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

(defun content-type (path)
  (cond ((string-suffix-p ".js" path) "text/javascript")
        ((string-suffix-p ".css" path) "text/css")
        ((string-suffix-p ".json" path) "application/json")
        ((or (string-suffix-p ".xml" path) (string-suffix-p ".xhtml" path)) "application/xml")
        ((string-suffix-p ".svg" path) "image/svg+xml")
        ((string-suffix-p ".txt" path) "text/plain")
        (t "text/html")))

(defvar *generated* nil "path -> text, for the wrappers of .window.js and .any.js tests")

(defun serve (url &key method headers body cache &allow-other-keys)
  (declare (ignore method headers body cache))
  (cond
    ((string-prefix-p "data:" url) (clairn.script::default-fetch url))
    ((string-prefix-p *origin* url)
     (let* ((path (subseq url (length *origin*)))
            (path (subseq path 0 (or (position-if (lambda (c) (find c "?#")) path) (length path))))
            (headers (list (cons "content-type" (content-type path)))))
       (cond ((string= path "resources/testharnessreport.js")
              (values 200 "OK" headers
                      (string-to-utf8 (if *long*
                                          (concat "setup({output: false});" *report-script*)
                                          *report-script*))
                      url))
             ((and *generated* (string= path (car *generated*)))
              (values 200 "OK" headers (string-to-utf8 (cdr *generated*)) url))
             (t
              ;; (wptserve's alias)
              (let ((file (concat *root* (if (string= path "resources/WebIDLParser.js")
                                             "resources/webidl2/lib/webidl2.js"
                                             path))))
                (if (and (probe-file file) (pathname-name (probe-file file)))
                    (values 200 "OK" headers (clairn.platform:read-file-octets file) url)
                    (values 404 "Not Found" headers (string-to-utf8 "not found") url)))))))
    (t nil)))

(defun read-text (file)
  (clairn.encoding:decode (clairn.platform:read-file-octets file) "UTF-8"))

(defun js-wrapper (path)
  "The HTML that runs the .window.js / .any.js test at PATH."
  (let ((source (read-text (concat *root* path))))
    (with-output-to-string (out)
      (format out "<!doctype html><meta charset=utf-8>~%<script src=/resources/testharness.js></script>~%<script src=/resources/testharnessreport.js></script>~%")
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
         (html (if js (js-wrapper file) (read-text (concat *root* file))))
         (url (concat *origin* (if js (concat file ".html") file)
                      (if query (subseq path query) "")))
         (document (clairn.dom:make-document :url (clairn.url:parse-url url)))
         (host (clairn.script:make-host :fetch #'serve))
         (clairn.script:*console-to-stderr* nil)
         ;; <meta name=timeout content=long>: WPT gives such a test 6 times as long
         (*long* (search "name=timeout content=long" html))
         (clairn.script::*script-time-limit-ms* (if *long* 48000 8000))
         (window (clairn.script:make-window document :host host)))
    (unwind-protect
         (progn
           (clairn.script:load-document-with-scripts window html)
           ;; Wait for the results as long as testharness.js waits for the
           ;; tests (its own timeout then reports the unfinished ones), and a
           ;; little more: a fixed shorter wait made the results depend on
           ;; how busy the machine was.
           (let* ((limit (+ (if *long* 60000 10000) 5000))
                  (start (get-internal-real-time))
                  (result nil))
             (loop
               (let ((elapsed (floor (* 1000 (- (get-internal-real-time) start))
                                     internal-time-units-per-second)))
                 (clairn.loop:run-until-idle (clairn.script:window-loop window)
                                             :max-ms 500
                                             :ignore-timers-after (max 1 (- limit elapsed)))
                 (setf result (clairn.script:window-eval-string
                               window "typeof __wpt === 'string' ? __wpt : ''"))
                 (when (or (plusp (length result))
                           (>= elapsed limit)
                           (not (clairn.loop:loop-busy-p (clairn.script:window-loop window))))
                   (return))))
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
      (clairn.script:destroy-window window))))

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
