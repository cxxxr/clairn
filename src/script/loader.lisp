;;;; Running scripts: while the document is parsed (the parser's script
;;;; hook), deferred and asynchronous ones, modules, scripts that scripts
;;;; insert; and the life cycle of the document (DOMContentLoaded, load).

(defpackage :clairn/script/loader
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host-fetch #:host-load-style-sheets #:wdata
                #:window #:window-closed #:window-current-script #:window-data #:window-document
                #:window-helpers #:window-host #:window-js #:window-loop #:window-parser
                #:window-ready-state #:window-realm #:window-url)
  (:import-from :clairn/script/binding #:*calling-window* #:*entry-window* #:call-helper
                #:console-output #:js-entry #:str #:target #:with-window)
  (:import-from :clairn/script/events #:fire-event #:listeners-of)
  (:import-from :clairn/script/node #:document-base #:document-close #:document-open
                #:document-window #:document-write #:in-main-document-p #:node-owner #:resolve-url
                #:script-connected #:with-mutation-batch)
  (:import-from :clairn/script/element #:fragment-from-markup #:queue-task #:set-window-timer)
  (:import-from :clairn/script/html #:focus-element-1)
  (:import-from :clairn/script/style #:finish-document-load #:preload-module #:sheet-owner-p)
  (:import-from :clairn/script/context #:current-url-string #:navigate-to)
  (:import-from :clairn/script/origin #:sandboxed-p)
  (:import-from :clairn/script/origin #:current-url)
  (:import-from :clairn/script/window #:*prelude-function* #:decode-script
                #:fetch-through-service-worker #:frame-loaded #:load-document-with-scripts
                #:load-module #:navigation-reload #:resolve-module-specifier #:run-javascript-url)
  (:import-from :clairn/script/traversal #:install-collection-protocols)
  (:import-from :clairn/script/prelude-source #:*prelude-source*)
  (:import-from :clairn/dom #:connected-p #:do-children #:do-descendants #:document #:document-body
                #:document-encoding #:document-mode #:document-url #:element #:element-named-p
                #:find-element #:intern-name
                #:get-attribute #:has-attribute #:insert-before #:node #:node-first-child
                #:node-plist #:remove-child #:text #:text-content #:text-data #:text-p)
  (:import-from :clairn/js #:call-function #:evaluate #:evaluate-module #:js-object-p #:js-string
                #:lisp-string #:module-loader #:own-property-names #:property #:throw-js-error)
  (:import-from :clairn/encoding)
  (:import-from :clairn/html)
  (:import-from :clairn/loop)
  (:import-from :clairn/net)
  (:import-from :clairn/url)
  (:export #:execute-script-text #:run-module-script)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; worker.lisp, interaction.lisp (which import them from here).
  (:export #:restore-form-state #:service-worker-response-now #:window-client-id
           #:worker-terminated))
(in-package :clairn/script/loader)

(setf *prelude-function*
      (lambda (window host-object)
        (install-collection-protocols window)
        (let ((f (evaluate *prelude-source* :name "clairn:prelude")))
          (setf (window-helpers window) (call-function f :undefined host-object)))))

;;; ---- what a script element is

(defmacro incf-wdata (key &optional (window '*window*))
  `(setf (wdata ,key ,window) (1+ (or (wdata ,key ,window) 0))))

(defmacro decf-wdata (key &optional (window '*window*))
  `(setf (wdata ,key ,window) (1- (or (wdata ,key ,window) 0))))

(defparameter *javascript-types*
  '("text/javascript" "application/javascript" "application/ecmascript" "text/ecmascript"
    "application/x-javascript" "application/x-ecmascript" "text/javascript1.0"
    "text/javascript1.1" "text/javascript1.2" "text/javascript1.3" "text/javascript1.4"
    "text/javascript1.5" "text/jscript" "text/livescript" "text/x-javascript"
    "text/x-ecmascript"))

(defun script-kind (element)
  ":CLASSIC, :MODULE, :IMPORTMAP, or NIL for a data block."
  (let ((type (get-attribute element "type"))
        (language (get-attribute element "language")))
    (cond ((and type (plusp (length (strip-ascii-whitespace type))))
           (let ((type (ascii-downcase (strip-ascii-whitespace type))))
             (cond ((member (subseq type 0 (or (position #\; type) (length type)))
                            *javascript-types* :test #'string=)
                    :classic)
                   ((string= type "module") :module)
                   ((string= type "importmap") :importmap)
                   (t nil))))
          ((and (null type) language (plusp (length language)))
           (and (member (concat "text/" (ascii-downcase language)) *javascript-types*
                        :test #'string=)
                :classic))
          (t :classic))))

(defun javascript-mime-type-p (content-type)
  "Whether the essence of the Content-Type CONTENT-TYPE (a string or NIL) is
a JavaScript MIME type."
  (and content-type
       (let ((type (ascii-downcase (strip-ascii-whitespace
                                    (subseq content-type 0 (or (position #\; content-type)
                                                               (length content-type)))))))
         (and (member type *javascript-types* :test #'string=) t))))

(defun decode-script (octets headers element)
  "The text of a fetched script."
  (multiple-value-bind (bom length) (clairn/encoding:sniff-bom octets)
    (let ((encoding (or bom
                        (clairn/encoding:get-encoding
                         (clairn/net:content-type-charset
                          (cdr (assoc "content-type" headers :test #'string=))))
                        (and element
                             (clairn/encoding:get-encoding (get-attribute element "charset")))
                        "UTF-8")))
      (clairn/encoding:decode octets encoding :start (if bom length 0)))))

(defun fetch-script (url &optional element module)
  "The text of the script at URL (a string), or NIL.  Blocks.  ELEMENT: the
script element; MODULE: the script is a module (or is imported by one)."
  (multiple-value-bind (status reason headers body)
      (let* ((worker (wdata :controller))
             (result (if (and worker (not (worker-terminated worker))
                              (or (string-prefix-p "http:" url) (string-prefix-p "https:" url)))
                         ;; (the fetch event of the controller first)
                         (service-worker-response-now
                          worker url :destination "script" :client-id (window-client-id)
                                     :mode (if (or module (and element
                                                               (get-attribute element "crossorigin")))
                                               "cors"
                                               "no-cors")
                                     :init (list (cons "credentials"
                                                       (if (and element
                                                                (or (not module)
                                                                    (get-attribute element "crossorigin")))
                                                           (script-request-credentials element)
                                                           "same-origin"))
                                                 (cons "integrity"
                                                       (script-integrity
                                                        element url
                                                        (if module :module :classic)))))
                         :fallback)))
        (if (eq result :fallback)
            (funcall (host-fetch (window-host *window*)) url :cache t
                     :referrer (document-url (window-document *window*)) :destination :script)
            (values-list result)))
    (declare (ignore reason))
    (and status (< status 400) body
         (decode-script body headers element))))

(defun script-request-mode (element kind)
  "The mode of the request of the script ELEMENT (of KIND): as its
crossorigin attribute says (HTML's CORS settings); a module is cors."
  (if (or (eq kind :module) (get-attribute element "crossorigin")) "cors" "no-cors"))

(defun script-integrity (element url kind)
  "The integrity metadata of the request of the script at URL (of ELEMENT,
or NIL for an import): its integrity attribute, else for a module that of
the import map (HTML: resolve a module integrity metadata)."
  (or (and element (get-attribute element "integrity"))
      (and (eq kind :module)
           (cdr (assoc url (wdata :import-map-integrity) :test #'string=)))
      ""))

(defun script-request-credentials (element)
  (let ((value (get-attribute element "crossorigin")))
    (cond ((null value) (if (string= (ascii-downcase (or (get-attribute element "type") ""))
                                     "module")
                            "same-origin"
                            "include"))
          ((string= (ascii-downcase value) "use-credentials") "include")
          (t "same-origin"))))

(defun script-source-url (element)
  (let ((src (get-attribute element "src")))
    (and src (resolve-url src (node-owner element)))))

;;; ---- running

(defun run-classic-script (element source name &optional position)
  "POSITION: NIL, or (line . column) where SOURCE starts in the document."
  (let* ((window *window*)
         (previous (window-current-script window)))
    (setf (window-current-script window) element)
    (unwind-protect (js-entry (evaluate source :name name
                                               :line (if position (car position) 1)
                                               :column (if position (cdr position) 1)))
      (setf (window-current-script window) previous))))

(defun run-module-script (source name &optional position)
  (let* ((window *window*)
         (previous (window-current-script window)))
    (setf (window-current-script window) nil)
    (unwind-protect (js-entry (evaluate-module source :name name
                                                      :line (if position (car position) 1)
                                                      :column (if position (cdr position) 1)))
      (setf (window-current-script window) previous))))

(defun run-script-element (element source name &optional position)
  (when (wdata :scripts-off) (return-from run-script-element nil))
  (let ((*entry-window* nil))
    (ecase (script-kind element)
      (:classic (run-classic-script element source name position))
      (:module
       (run-module-script
        source
        (if (get-attribute element "src")
            name
            ;; an inline module: a name of its own that is a URL, so that its
            ;; relative imports resolve against the document
            (let ((url (current-url)))
              (format nil "~A#inline-module-~D"
                      (if (or (null url) (stringp url))
                          (or url "about:blank")
                          (clairn/url:url-string url :fragment nil))
                      (incf (gethash :inline-modules (window-data *window*) 0)))))
        position)))))

(defun inline-script-name (element)
  "The name of the source of an inline script: the URL of the document, as Chrome."
  (declare (ignore element))
  (current-url-string))

(defun inline-script-position (element)
  "Where the text of the inline script ELEMENT starts in the document, (line
. column), when the parser made it; else NIL."
  (getf (node-plist element) :source-position))

(defun run-external-script (element &optional text)
  "Fetch (unless TEXT is given) and run the external script of ELEMENT; its load or error event."
  (let* ((url (script-source-url element))
         (text (or text (and url (fetch-script url element (eq (script-kind element) :module))))))
    (cond (text
           ;; (HTML: its document.write does not open the document again)
           (incf-wdata :ignore-destructive-writes)
           (unwind-protect (run-script-element element text url)
             (decf-wdata :ignore-destructive-writes))
           (fire-event element "load"))
          (t
           (console-output :error (format nil "Failed to load the script ~A"
                                          (or url (get-attribute element "src"))))
           (fire-event element "error")))))

(defun register-import-map (element)
  (let ((map (js-entry (call-function (property (property (window-js *window*) "JSON") "parse")
                                      :undefined (js-string (text-content element))))))
    (when (js-object-p map)
      (let ((imports (property map "imports"))
            (integrity (property map "integrity")))
        (when (js-object-p imports)
          (dolist (name (own-property-names imports))
            (push (cons name (str (property imports name))) (wdata :import-map))))
        ;; (the URLs are resolved against the base URL of the document)
        (when (js-object-p integrity)
          (dolist (name (own-property-names integrity))
            (let ((url (resolve-module-specifier name "")))
              (when url
                (push (cons url (str (property integrity name)))
                      (wdata :import-map-integrity))))))))))

(defun resolve-module-specifier (specifier referrer)
  "The URL string of the module SPECIFIER imported from REFERRER, or NIL."
  (let ((mapped (loop for (name . target) in (wdata :import-map)
                      do (cond ((string= name specifier) (return target))
                               ((and (string-suffix-p "/" name) (string-prefix-p name specifier))
                                (return (concat target (subseq specifier (length name)))))))))
    (cond (mapped (resolve-url mapped))
          ((or (string-prefix-p "./" specifier) (string-prefix-p "../" specifier)
               (string-prefix-p "/" specifier) (search "://" specifier)
               (string-prefix-p "data:" specifier) (string-prefix-p "blob:" specifier))
           (let ((base (or (handler-case (clairn/url:parse-url referrer) (error () nil))
                           (document-base (window-document *window*)))))
             (let ((url (handler-case (clairn/url:parse-url specifier base) (error () nil))))
               (and url (clairn/url:url-string url)))))
          (t nil))))

(defun preload-module (link)
  "<link rel=modulepreload>: fetch the module of LINK (as an import would,
with its integrity) and keep it for the imports.  True when it was fetched."
  (let ((url (resolve-url (get-attribute link "href"))))
    (and url
         (or (assoc url (wdata :module-sources) :test #'string=)
             (let ((text (fetch-script url link t)))
               (when text
                 (push (cons url text) (wdata :module-sources))
                 t))))))

(defun load-module (specifier referrer)
  (let* ((specifier (lisp-string specifier))
         (referrer (if (stringp referrer) (lisp-string referrer) ""))
         (url (resolve-module-specifier specifier referrer)))
    (unless url
      (throw-js-error :type-error "Failed to resolve the module specifier '~A'" specifier))
    (let ((cached (assoc url (wdata :module-sources) :test #'string=)))
      (if cached
          (values (cdr cached) url)
          (let ((text (fetch-script url nil t)))
            (unless text
              (throw-js-error :type-error "Failed to fetch the module ~A" url))
            (push (cons url text) (wdata :module-sources))
            (values text url))))))

;;; ---- scripts of the parser

(defun script-hook (window)
  "The function for the :SCRIPT-HOOK of the parser of WINDOW's document."
  (lambda (element parser)
    (declare (ignorable parser))
    (with-window (window)
      (parser-script element))))

(defun parser-script (element)
  ;; (the scripts of a document whose scripts are off do not run: JavaScript
  ;; turned off, or sandboxed without allow-scripts)
  (when (wdata :scripts-off) (return-from parser-script nil))
  (when (and (not (getf (node-plist element) :script-started))
             (null (get-attribute element "src"))
             (zerop (length (text-content element))))
    ;; an empty script has not started: it runs when a script gives it text
    (setf (getf (node-plist element) :parser-passed) t)
    (return-from parser-script nil))
  (unless (getf (node-plist element) :script-started)
    (setf (getf (node-plist element) :script-started) t)
    (let ((kind (script-kind element))
          (src (get-attribute element "src")))
      (case kind
        (:importmap (register-import-map element))
        ((:classic :module)
         (cond
           ((and (eq kind :classic) (has-attribute element "nomodule")))
           ((eq kind :module)
            (if (has-attribute element "async")
                (push element (wdata :async-scripts))
                (push element (wdata :deferred-scripts))))
           ((null src)
            (let ((text (text-content element)))
              (when (plusp (length text))
                (await-script-blocking-sheets)
                (run-classic-script element text (inline-script-name element)
                                    (inline-script-position element)))))
           ((has-attribute element "async") (push element (wdata :async-scripts)))
           ((has-attribute element "defer") (push element (wdata :deferred-scripts)))
           ((and (plusp (or (wdata :written-depth) 0)) (window-parser *window*))
            ;; in the text of a document.write that is parsed as the script
            ;; that wrote it runs: as HTML, the parser stops; the script runs
            ;; when the one that wrote it ends (RUN-BLOCKING-SCRIPTS)
            (setf (wdata :blocking-scripts)
                  (append (wdata :blocking-scripts) (list element))
                  (clairn/html:parser-pause (window-parser *window*)) t))
           (t (await-script-blocking-sheets)
              (run-external-script element))))))
    (run-blocking-scripts)))

(defun run-blocking-scripts ()
  "Run the external scripts that the text of a document.write had while
the script that wrote it ran (PARSER-SCRIPT), as their parser comes back to
them: the parser goes on after each."
  (when (and (wdata :blocking-scripts) (zerop (or (wdata :written-depth) 0)))
    (loop for element = (pop (wdata :blocking-scripts))
          while element
          do (let ((parser (window-parser *window*)))
               ;; (its writes go where the parser is)
               (when parser (setf (clairn/html:parser-write-mark parser) nil))
               (await-script-blocking-sheets)
               (run-external-script element)))))

(defun await-script-blocking-sheets ()
  "A parser-inserted classic script is about to run: as Chrome, the style
sheets of the <link>s inserted before it (SHEET-OWNER-CONNECTED keeps them
in (WDATA :SHEET-LINKS)) that are not loaded yet, script-blocking style
sheets, are loaded first, so that the script sees them (document.styleSheets,
getComputedStyle)."
  (let ((links (wdata :sheet-links)))
    (when links
      (setf (wdata :sheet-links) '())
      (when (some (lambda (link)
                    (and (connected-p link) (sheet-owner-p link)
                         (not (getf (node-plist link) :sheet-cache))))
                  links)
        (funcall (host-load-style-sheets (window-host *window*)))))))

(defun run-pending-script (element)
  (when (connected-p element)
    (if (get-attribute element "src")
        (run-external-script element)
        (let ((text (text-content element)))
          (when (plusp (length text))
            (run-script-element element text (inline-script-name element)
                                (inline-script-position element)))))))

(defun set-ready-state (window state)
  (setf (window-ready-state window) state)
  (fire-event (window-document window) "readystatechange"))

(defun load-document-with-scripts (window html &key encoding prefetch form-state xml)
  "Parse HTML into the document of WINDOW, running its scripts; then
DOMContentLoaded.  The load event is queued on the loop.  PREFETCH: a
function called with the list of the URLs of the external scripts of
HTML before parsing starts.  FORM-STATE: what SAVE-FORM-STATE gave when
the page was left, given back to the form controls in a task.  XML: the
MIME type of the text when it is an XML document (the XML parser reads
it; the report of its first error goes in the document)."
  (with-window (window)
    (let ((document (window-document window)))
      ;; (the load event is to come: FINISH-SCRIPT-CREATED-PARSER)
      (setf (wdata :load-pending) t)
      (setf (module-loader (window-realm window)) #'load-module)
      (when encoding (setf (document-encoding document) encoding))
      (when prefetch
        (let ((urls (scan-script-urls html document)))
          (when urls (funcall prefetch urls))))
      (if xml
          (let ((errors (nth-value 1 (clairn/html:parse-xml html :document document
                                                                 :content-type xml
                                                                 :script-hook (script-hook window)))))
            (when errors (clairn/html:insert-xml-error-report document errors)))
          (let ((parser (clairn/html:make-parser html :document document :scripting (not (wdata :scripts-off window))
                                                      :encoding encoding
                                                      :script-hook (script-hook window))))
            (setf (window-parser window) parser)
            (incf-wdata :parser-running)
            (unwind-protect (clairn/html:run-parser parser)
              (decf-wdata :parser-running)
              (setf (window-parser window) nil))
            (run-blocking-scripts)))
      ;; The parsing ends: interactive, then the deferred and module scripts
      ;; run before DOMContentLoaded.
      (set-ready-state window "interactive")
      (call-helper "setTiming" (js-string "domInteractive"))
      (dolist (element (reverse (wdata :deferred-scripts)))
        (run-pending-script element))
      (setf (wdata :deferred-scripts) '())
      (fire-event document "DOMContentLoaded" :bubbles t)
      (call-helper "setTiming" (js-string "domContentLoadedEventEnd"))
      (dolist (element (reverse (wdata :async-scripts)))
        (run-pending-script element))
      (setf (wdata :async-scripts) '())
      (let ((autofocus (find-element document (lambda (e) (has-attribute e "autofocus")))))
        (when autofocus (focus-element-1 autofocus)))
      (queue-task (lambda () (finish-document-load window)))
      (when form-state
        (queue-task (lambda () (restore-form-state window form-state))))
      window)))

(defun finish-document-load (window)
  "The load event (once), when no image or frame of the document delays it."
  (with-window (window)
    (when (or (plusp (or (wdata :images-delaying-load) 0))
              (plusp (or (wdata :frames-delaying-load) 0)))
      (setf (wdata :load-waiting) t)
      (return-from finish-document-load nil))
    ;; (document.open() made a parser that is not closed yet: the load
    ;; event waits for document.close, FINISH-SCRIPT-CREATED-PARSER)
    (when (and (wdata :script-created) (window-parser window))
      (return-from finish-document-load nil))
    (unless (string= (window-ready-state window) "complete")
      ;; (the frames inserted from now on load their src: FRAME-ENTRY-TO-RESTORE)
      (setf (wdata :history-restoring) nil)
      (setf (wdata :load-pending) nil)
      (set-ready-state window "complete")
      (call-helper "setTiming" (js-string "domComplete"))
      (call-helper "setTiming" (js-string "loadEventStart"))
      ;; (with the document as their target: the legacy target override)
      (unless (getf (node-plist (window-document window)) :no-load-event)
        (fire-event window "load" :legacy-target (window-document window)))
      (call-helper "setTiming" (js-string "loadEventEnd"))
      ;; (a navigation of the frame from now on is not replaced:
      ;; FRAME-NAVIGATION-HISTORY)
      (setf (wdata :load-event-finished) t)
      ;; (as Chrome, the load event of the frame's element comes with that
      ;; of the window, before pageshow)
      (frame-loaded window)
      (unless (window-closed window)
        (fire-event window "pageshow" :iface "PageTransitionEvent"
                                      :legacy-target (window-document window)))
      (unless (window-closed window)
        (schedule-meta-refresh window)))))

;;; ---- <meta http-equiv=refresh>

(defun parse-refresh (content)
  "The seconds and the URL (NIL: that of the document) of the refresh
CONTENT (HTML, the shared declarative refresh steps), or NIL."
  (let ((i 0) (n (length content)))
    (flet ((skip-space ()
             (loop while (and (< i n) (member (char content i) '(#\Space #\Tab #\Newline #\Return #\Page)))
                   do (incf i))))
      (skip-space)
      (let ((start i))
        (loop while (and (< i n) (digit-char-p (char content i))) do (incf i))
        (let ((seconds (if (> i start) (parse-integer content :start start :end i) nil)))
          (when (and (null seconds) (not (and (< i n) (char= (char content i) #\.))))
            (return-from parse-refresh nil))
          (loop while (and (< i n) (or (digit-char-p (char content i)) (char= (char content i) #\.)))
                do (incf i))
          (let ((seconds (or seconds 0)))
            (skip-space)
            (when (>= i n) (return-from parse-refresh (values seconds nil)))
            (unless (member (char content i) '(#\; #\,))
              (return-from parse-refresh nil))
            (incf i)
            (skip-space)
            (when (>= i n) (return-from parse-refresh (values seconds nil)))
            ;; "url=" (optional)
            (let ((save i))
              (if (and (<= (+ i 3) n) (string= (ascii-downcase (subseq content i (+ i 3))) "url"))
                  (progn (incf i 3)
                         (skip-space)
                         (if (and (< i n) (char= (char content i) #\=))
                             (progn (incf i) (skip-space))
                             (setf i save)))
                  (setf i save)))
            (let* ((q (and (< i n) (member (char content i) '(#\" #\')) (char content i)))
                   (end (or (and q (position q content :start (1+ i))) n))
                   (url (string-right-trim '(#\Space #\Tab #\Newline #\Return #\Page)
                                           (subseq content (if q (1+ i) i) end))))
              (values seconds url))))))))

(defun schedule-meta-refresh (window)
  "The document of WINDOW completely loaded: its first <meta http-equiv=refresh>
that parses navigates it after its seconds (a refresh to the document's URL
reloads it; another URL replaces the entry).  Not in a document sandboxed
without automatic features."
  (let* ((document (window-document window))
         (meta (find-element document
                             (lambda (e)
                               (and (element-named-p e (load-time-value (intern-name "meta")))
                                    (string= (ascii-downcase (or (get-attribute e "http-equiv") "")) "refresh")
                                    (parse-refresh (or (get-attribute e "content") "")))))))
    (when (and meta (not (sandboxed-p :automatic-features window)))
      (multiple-value-bind (seconds url) (parse-refresh (get-attribute meta "content"))
        (let ((url (if (and url (plusp (length url))) (resolve-url url document) (current-url-string))))
          (when url
            (set-window-timer
             (lambda ()
               (when (eq (window-document window) document)
                 (if (string= url (current-url-string))
                     (navigation-reload window)
                     (navigate-to url :replace t))))
             (* 1000 (min seconds 100000000))
             nil window)))))))

(defun scan-script-urls (html document)
  "The URLs of the <script src> of the text HTML (a cheap scan, for fetching ahead)."
  (let ((urls '()) (start 0) (base (document-base document)))
    (loop
      (let ((pos (search "<script" html :start2 start :test #'char-equal)))
        (unless pos (return))
        (let* ((end (or (position #\> html :start pos) (length html)))
               (src (search "src=" html :start2 pos :end2 end :test #'char-equal)))
          (when (and src (find (char html (1- src)) '(#\Space #\Newline #\Tab #\" #\')))
            (let* ((i (+ src 4))
                   (quote (and (< i end) (find (char html i) "\"'")))
                   (from (if quote (1+ i) i))
                   (to (if quote
                           (or (position (char html i) html :start from :end end) end)
                           (or (position-if (lambda (c) (or (ascii-whitespace-p c) (char= c #\>)))
                                            html :start from :end end)
                               end)))
                   (raw (subseq html from to))
                   (url (handler-case
                            (clairn/url:parse-url
                             (strip-ascii-whitespace
                              (if (find #\& raw) (replace-amp raw) raw))
                             base)
                          (error () nil))))
              (when url (pushnew (clairn/url:url-string url) urls :test #'string=))))
          (setf start end))))
    (nreverse urls)))

(defun replace-amp (string)
  (let ((out (make-string-output-stream)) (start 0))
    (loop
      (let ((pos (search "&amp;" string :start2 start)))
        (write-string string out :start start :end (or pos (length string)))
        (unless pos (return))
        (write-char #\& out)
        (setf start (+ pos 5))))
    (get-output-stream-string out)))

;;; ---- scripts that scripts insert

(defun run-ordered-scripts (window)
  "Run the scripts inserted with async=false, in order, as far as they are fetched."
  (loop
    (let ((entry (first (wdata :ordered-scripts window))))
      (unless (and entry (not (eq (cdr entry) :pending))) (return))
      (pop (wdata :ordered-scripts window))
      (if (stringp (cdr entry))
          (run-external-script (car entry) (cdr entry))
          (fire-event (car entry) "error")))))

(defun child-text-content (element)
  "The data of the text children of ELEMENT, joined (the source of a script:
the text of a script inside it is not)."
  (let ((texts '()))
    (do-children (c element)
      (when (text-p c) (push (text-data c) texts)))
    (if (and texts (null (rest texts)))
        (first texts)
        (apply #'concat (nreverse texts)))))

(defun script-connected (element)
  "ELEMENT, a script made by a script, is in the document: run it."
  (let ((window *window*))
    (when (and (or (getf (node-plist element) :script-created)
                   ;; the parser passed it while it was empty
                   (getf (node-plist element) :parser-passed))
               (not (getf (node-plist element) :script-started))
               (in-main-document-p element))
      (let ((kind (script-kind element))
            (url (script-source-url element)))
        (when (and (member kind '(:classic :module))
                   (not (and (eq kind :classic) (has-attribute element "nomodule"))))
          (cond
            (url
             (setf (getf (node-plist element) :script-started) t)
             (let* ((ordered (and (getf (node-plist element) :not-async)
                                  (not (has-attribute element "async"))))
                    (entry (and ordered (cons element :pending)))
                    (fetch (host-fetch (window-host window))))
               (when entry
                 (setf (wdata :ordered-scripts window)
                       (append (wdata :ordered-scripts window) (list entry))))
               (fetch-through-service-worker
                window url
                (lambda () (funcall fetch url :cache t
                                    :referrer (document-url (window-document window))
                                    :destination :script))
                (lambda (&optional status reason headers body &rest more)
                  (declare (ignore reason more))
                  (unless (window-closed window)
                    (with-window (window)
                      (let ((text (and status (< status 400) body
                                       (decode-script body headers element))))
                        (cond (entry
                               (setf (cdr entry) (or text :failed))
                               (run-ordered-scripts window))
                              (text (run-external-script element text))
                              (t (fire-event element "error")))))))
                :mode (script-request-mode element kind) :destination "script"
                :init (list (cons "credentials" (script-request-credentials element))
                            (cons "integrity" (script-integrity element url kind))))))
            ((and (null (get-attribute element "src"))
                  (plusp (length (child-text-content element))))
             (setf (getf (node-plist element) :script-started) t)
             (run-script-element element (child-text-content element)
                                 (inline-script-name element)
                                 (inline-script-position element)))))))))

;;; ---- document.write, javascript: URLs

(defun document-write (document strings newline)
  "document.write and writeln (HTML: the document write steps)."
  (let ((window (document-window document))
        (text (with-output-to-string (out)
                (dolist (s strings) (write-string (str s) out))
                (when newline (write-char #\Newline out)))))
    (if window
        (with-window (window) (write-to-window window text))
        ;; (a document without a window, as createHTMLDocument makes: the
        ;; text is added to the body)
        (let ((body (document-body document)))
          (when body
            (insert-before body (fragment-from-markup body text) nil))))))

(defun write-to-window (window text)
  "TEXT goes into the input of the parser of the document of WINDOW at the
insertion point.  Without a parser (the document is parsed) the document is
opened again (DOCUMENT-OPEN), unless an external script writes (HTML: the
ignore-destructive-writes counter; as Chrome, the writes of async and
deferred scripts are dropped)."
  (let ((parser (window-parser window)))
    (unless parser
      (when (or (plusp (or (wdata :ignore-destructive-writes) 0))
                (wdata :unloading))
        (return-from write-to-window nil))
      (document-open (window-document window))
      (setf parser (window-parser window))
      (unless parser (return-from write-to-window nil)))
    (clairn/html:insert-input parser text)
    (cond
      ;; (the parser waits for a script that was written: what is written
      ;; now waits in the input, HTML)
      ((wdata :blocking-scripts))
      ((plusp (or (wdata :parser-running) 0))
       ;; (a script that the parser runs wrote: what it wrote is parsed now,
       ;; up to the insertion point)
       (incf-wdata :written-depth)
       (unwind-protect (clairn/html:parse-written-input parser)
         (decf-wdata :written-depth)))
      (t (run-script-created-parser window parser)))))

(defun run-script-created-parser (window parser)
  "Parse what was written to the parser that document.open made, as far as
it goes; after document.close, to its end (FINISH-SCRIPT-CREATED-PARSER)."
  (incf-wdata :parser-running)
  (unwind-protect (clairn/html:run-parser-partly parser 0)
    (decf-wdata :parser-running))
  (run-blocking-scripts)
  (when (and (wdata :close-requested)
             (eq parser (window-parser window))
             (zerop (or (wdata :parser-running) 0)))
    (finish-script-created-parser window parser)))

(defun finish-script-created-parser (window parser)
  "document.close: the parser that document.open made reads the end of its
input; then, as at the end of the parsing of a document, the document is
interactive, DOMContentLoaded, and complete."
  (setf (wdata :close-requested) nil)
  (incf-wdata :parser-running)
  (unwind-protect (clairn/html:run-parser parser)
    (decf-wdata :parser-running)
    (when (eq parser (window-parser window))
      (setf (window-parser window) nil
            (wdata :script-created) nil)))
  (run-blocking-scripts)
  (let ((document (window-document window)))
    (set-ready-state window "interactive")
    (fire-event document "DOMContentLoaded" :bubbles t)
    (if (wdata :load-pending window)
        ;; (opened before the load event of the document that the parser
        ;; loaded: that comes now, FINISH-DOCUMENT-LOAD)
        (queue-task (lambda () (finish-document-load window)))
        (set-ready-state window "complete"))))

(defun document-fully-active-p (window document)
  "HTML: DOCUMENT is the document of WINDOW, and WINDOW and the windows of
its parents are neither gone (a frame removed) nor left (the page or a
parent navigated away)."
  (and (eq (window-document window) document)
       (loop for w = window then (wdata :parent-window w)
             while w
             always (not (or (window-closed w)
                             (clairn/loop:event-loop-frozen (window-loop w)))))))

(defun document-open (document)
  "document.open() (HTML: the document open steps): the document loses its
nodes and its event listeners and those of its window, and gets a parser
whose input is what document.write gives it, until document.close.
Returns DOCUMENT."
  (let ((window (document-window document)))
    (when (or (null window)
              ;; the parser of the document runs (a script that it runs,
              ;; or one that was written)
              (and (window-parser window)
                   (plusp (or (wdata :parser-running window) 0)))
              ;; (the ignore-opens-during-unload counter)
              (wdata :unloading window)
              ;; (HTML: the active parser was aborted, by window.stop)
              (wdata :parser-aborted window))
      (return-from document-open document))
    (with-window (window)
      ;; the event listeners of the nodes, the document and the window
      (setf (listeners-of document) nil)
      (do-descendants (node document)
        (setf (listeners-of node) nil))
      (setf (listeners-of window) nil)
      (with-mutation-batch (document)
        (loop for child = (node-first-child document)
              while child
              do (remove-child document child)))
      ;; the URL is that of the document of the script that opens it (not
      ;; its fragment), when that is another document
      (let ((entry (and *calling-window* (window-document *calling-window*))))
        (when (and entry (not (eq entry document))
                   (document-fully-active-p window document))
          (let ((url (document-url entry)))
            (when (and url (not (stringp url)))
              (let ((copy (clairn/url:parse-url (clairn/url:url-string url))))
                (when copy
                  (setf (clairn/url:url-fragment copy) nil
                        (window-url window) copy
                        (document-url document) copy)))))))
      (setf (document-mode document) :no-quirks
            (wdata :script-created) t
            (wdata :close-requested) nil
            (wdata :blocking-scripts) nil
            (window-parser window)
            (clairn/html:make-parser "" :document document :scripting (not (wdata :scripts-off window))
                                        :script-hook (script-hook window)))
      (set-ready-state window "loading"))
    document))

(defun document-close (document)
  "document.close(): the parser that document.open made reads to the end
of its input (when its parser runs, once it stops)."
  (let ((window (document-window document)))
    (when (and window (window-parser window) (wdata :script-created window))
      (with-window (window)
        (let ((parser (window-parser window)))
          (progn
            (if (plusp (or (wdata :parser-running) 0))
                (setf (wdata :close-requested) t)
                (finish-script-created-parser window parser))))))))

(defun run-javascript-url (url)
  "Run the script of the javascript: URL (a string) in the current window
(not when its scripts do not run)."
  (when (wdata :scripts-off) (return-from run-javascript-url :undefined))
  (let* ((colon (position #\: url))
         (source (clairn/url:percent-decode-to-string (subseq url (1+ colon)))))
    (js-entry (evaluate source :name "javascript:"))))

(defun execute-script-text (window source &key (name "script"))
  "Run SOURCE as a classic script of WINDOW; errors are reported to the console."
  (with-window (window)
    (js-entry (evaluate source :name name))))
