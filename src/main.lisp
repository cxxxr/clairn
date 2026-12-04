;;;; The command line: `clairn COMMAND ARGS...`.

(defpackage :clairn/main
  (:nicknames :clairn)
  (:use :cl :clairn.util)
  (:import-from :clairn/browser)
  (:import-from :clairn/browser/bench)
  (:import-from :clairn/browser/loader)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/html)
  (:import-from :clairn/json)
  (:import-from :clairn/layout)
  (:import-from :clairn/net)
  (:import-from :clairn/paint)
  (:import-from :clairn/platform)
  (:import-from :clairn/url)
  (:export #:main #:run-command #:define-command #:*scripting* #:*call-command*)
  ;; for src/check.lisp
  (:export #:load-page*))
(in-package :clairn/main)

(defvar *commands* (make-hash-table :test 'equal))

(defvar *scripting* t
  "True when the pages run their scripts; the option --nojs turns it off.")

(defvar *call-command* #'funcall
  "The function that runs a command, called with a function of no arguments:
the application keeps its profile around it (docs/architecture.md).")

(defun load-page* (url &key (width 1280) (height 720))
  "The page at URL for a command: with scripts (run until the page is idle) or without."
  ;; (the commands wait longer than a window would: what they print should
  ;; not depend on how busy the machine is)
  (let ((page (clairn.browser:load-page-settled url :width width :height height
                                                    :scripting *scripting* :max-ms 20000)))
    ;; work that the page put off until it was idle (modules loaded lazily)
    (when *scripting*
      (loop repeat 3 do (clairn.browser:run-page-loop page :max-ms 3000)))
    page))

(defmacro define-command (name (&rest lambda-list) documentation &body body)
  `(setf (gethash ,name *commands*)
         (cons ,documentation (lambda ,lambda-list ,@body))))

(defun write-utf8-line (string)
  (write-string string)
  (terpri))

(define-command "fetch" (url)
  "fetch URL: print the page's HTML after decoding"
  (multiple-value-bind (text response encoding) (clairn.net:fetch-text url)
    (format *error-output* "~&; ~D ~A  ~A  ~A  ~D chars~%"
            (clairn.net:response-status response)
            (clairn.url:url-string (clairn.net:response-url response))
            (or (clairn.net:response-header response "content-type") "")
            encoding (length text))
    (write-string text)
    (fresh-line)))

(define-command "dump-dom-js" (url)
  "dump-dom-js URL: print the DOM tree of the page after its scripts ran"
  (let* ((*scripting* t)
         (page (load-page* url))
         (document (clairn.browser:page-document page)))
    (format t "#document ~A (~(~A~), ~A)~%"
            (clairn.url:url-string (clairn.browser:page-url page))
            (clairn.dom:document-mode document) (clairn.browser:page-encoding page))
    (clairn.dom:dump-tree document)
    (dolist (e (clairn.browser:page-errors page))
      (format *error-output* "~&; script error: ~A~%" e))))

(define-command "dump-dom" (url)
  "dump-dom URL: print the DOM tree of the page (html5lib format)"
  (multiple-value-bind (text response encoding) (clairn.net:fetch-text url)
    (let ((document (clairn.html:parse-html text :url (clairn.net:response-url response)
                                                 :encoding encoding)))
      (format t "#document ~A (~(~A~), ~A)~%"
              (clairn.url:url-string (clairn.net:response-url response))
              (clairn.dom:document-mode document) encoding)
      (clairn.dom:dump-tree document))))

(defparameter *style-properties*
  '("display" "position" "float" "clear" "visibility" "box-sizing" "overflow-x" "overflow-y"
    "color" "background-color" "font-family" "font-size" "font-weight" "font-style"
    "line-height" "text-align" "text-decoration-line" "text-transform" "text-indent"
    "white-space" "letter-spacing" "word-spacing" "vertical-align" "list-style-type"
    "margin-top" "margin-right" "margin-bottom" "margin-left"
    "padding-top" "padding-right" "padding-bottom" "padding-left"
    "border-top-width" "border-right-width" "border-bottom-width" "border-left-width"
    "border-top-style" "border-right-style" "border-bottom-style" "border-left-style"
    "border-top-color" "border-right-color" "border-bottom-color" "border-left-color"
    "width" "height" "min-width" "max-width" "min-height" "max-height"
    "border-collapse" "opacity" "z-index" "cursor")
  "The properties that the style command prints.")

(defun element-label (element)
  (with-output-to-string (out)
    (write-string (clairn.dom:element-local-name element) out)
    (when (plusp (length (clairn.dom:element-id element)))
      (format out "#~A" (clairn.dom:element-id element)))
    ;; (each class once, as a DOMTokenList has them)
    (let ((seen '()))
      (dolist (class (clairn.dom:element-class-list element))
        (unless (member class seen :test #'string=)
          (push class seen)
          (format out ".~A" class))))))

(define-command "style" (url &optional (width "1280") (height "720"))
  "style URL [WIDTH HEIGHT]: print the computed style of every element as JSON lines"
  (let ((page (clairn.browser:load-page url :width (parse-integer width)
                                            :height (parse-integer height)))
        (index 0))
    (clairn.dom:do-descendants (node (clairn.browser:page-document page))
      (when (clairn.dom:element-p node)
        (let ((style (clairn.dom:element-style node)))
          (format t "{\"i\":~D,\"el\":~A" index
                  (clairn.json:json-string (element-label node)))
          (when style
            (dolist (name *style-properties*)
              (format t ",~A:~A" (clairn.json:json-string name)
                      (clairn.json:json-string
                       (clairn.css:property-value-string
                        style name
                        (let ((parent (clairn.dom:node-parent node)))
                          (and (clairn.dom:element-p parent)
                               (clairn.dom:element-style parent))))))))
          (format t "}~%"))
        (incf index)))))

(defun round-2 (x)
  "X rounded to two decimals, as a string without trailing zeros."
  (clairn.css:format-px (/ (fround (* x 100d0)) 100d0)))

(define-command "rects" (url &optional (width "1280") (height "720"))
  "rects URL [WIDTH HEIGHT]: print the border box of every element as JSON lines"
  (let ((page (load-page* url :width (parse-integer width) :height (parse-integer height)))
        (index 0))
    (clairn.browser:load-images page)
    (clairn.browser:layout-page page)
    (clairn.dom:do-descendants (node (clairn.browser:page-document page))
      (when (clairn.dom:element-p node)
        (multiple-value-bind (x y w h) (clairn.browser:page-element-rect page node)
          ;; (d: how deep in the tree the element is)
          (format t "{\"i\":~D,\"d\":~D,\"el\":~A,\"x\":~A,\"y\":~A,\"w\":~A,\"h\":~A}~%"
                  index
                  (loop for p = (clairn.dom:node-parent node) then (clairn.dom:node-parent p)
                        while p count (clairn.dom:element-p p))
                  (clairn.json:json-string (element-label node))
                  (round-2 x) (round-2 y) (round-2 w) (round-2 h)))
        (incf index)))))

(define-command "boxes" (url &optional (width "1280") (height "720"))
  "boxes URL [WIDTH HEIGHT]: print the box tree after layout"
  (let ((page (load-page* url :width (parse-integer width) :height (parse-integer height))))
    (clairn.layout:dump-boxes (clairn.browser:layout-page page))))

(define-command "screenshot" (url file &optional (width "1280") (height "720") (full ""))
  "screenshot URL FILE.png [WIDTH HEIGHT [full]]: draw the page into a PNG file"
  (let* ((width (parse-integer width)) (height (parse-integer height))
         (page (load-page* url :width width :height height)))
    (clairn.browser:load-images page)
    (let* ((viewport (if *scripting*
                         (progn (clairn.browser:page-flush page)
                                (or (clairn.browser:page-boxes page)
                                    (clairn.browser:layout-page page)))
                         (clairn.browser:layout-page page)))
           (items (clairn.browser:paint-page page))
           (canvas-height (if (string= full "full")
                              (min 20000 (ceiling (clairn.layout:box-scroll-height viewport)))
                              height))
           (canvas (clairn.platform:make-canvas width canvas-height)))
      (clairn.paint:render-display-list items canvas)
      (clairn.platform:canvas-save-png canvas file)
      (format *error-output* "~&; ~A: ~D x ~D, ~D display items, page height ~D~%"
              file width canvas-height (length items)
              (round (clairn.layout:box-scroll-height viewport))))))

(define-command "eval" (url &rest sources)
  "eval URL JS...: load the page with its scripts, then print the value of each script JS"
  (let* ((*scripting* t)
         (page (load-page* url)))
    (dolist (source sources)
      (write-utf8-line (clairn.browser:page-eval page source))
      (clairn.browser:run-page-loop page :max-ms 2000))
    (dolist (e (clairn.browser:page-errors page))
      (format *error-output* "~&; script error: ~A~%" e))))

(define-command "time" (url &optional (width "1280") (height "720"))
  "time URL: load the page and print how long each stage takes"
  (let ((width (parse-integer width)) (height (parse-integer height))
        (last (clairn.platform:current-time-ms)))
    (flet ((lap (name &optional detail)
             (let ((now (clairn.platform:current-time-ms)))
               (format t "~10A ~6D ms~@[  ~A~]~%" name (- now last) detail)
               (setf last now))))
      (let* ((response (clairn.net:fetch url))
             (final (clairn.net:response-url response)))
        (lap "fetch" (format nil "~D bytes" (length (clairn.net:response-body response))))
        (multiple-value-bind (text encoding) (clairn.net:decode-document response)
          (lap "decode" (format nil "~D chars, ~A" (length text) encoding))
          (let ((document (clairn.html:parse-html text :url final)))
            (setf (clairn.dom:document-url document) final)
            (lap "parse")
            (let ((sheets (clairn.browser:collect-stylesheets document)))
              (lap "css" (format nil "~D sheets" (length sheets)))
              (let ((engine (clairn.css:make-style-engine document :author-sheets sheets
                                                                   :width width :height height)))
                (clairn.css:style-document engine)
                (lap "style")
                (let ((page (clairn/browser/loader::make-page :url final :document document
                                                              :engine engine :width width
                                                              :height height)))
                  (clairn.browser:load-images page)
                  (lap "images")
                  (clairn.browser:layout-page page)
                  (lap "layout")
                  (let ((items (clairn.browser:paint-page page)))
                    (lap "paint" (format nil "~D items" (length items)))
                    (let ((canvas (clairn.platform:make-canvas width height)))
                      (clairn.paint:render-display-list items canvas)
                      (lap "render"))))))))))))

(define-command "bench" (url &rest options)
  "bench URL [--runs N] [OP...]: open URL N times (5) and print how long
each stage took, then how long each OP (scroll DY, click-on SELECTOR,
key NAME, type TEXT, focus-on SELECTOR) took to show (scripts/bench-pages)"
  (let ((runs 5) (ops '()))
    (loop while options
          do (let ((option (pop options)))
               (if (string= option "--runs")
                   (setf runs (parse-integer (pop options)))
                   (push option ops))))
    (clairn/browser/bench::bench-page url :runs runs :scripting *scripting*
                                          :ops (reverse ops))))

(defun run-command (name &rest args)
  (let ((command (gethash name *commands*)))
    (unless command
      (format *error-output* "Unknown command ~A.  Commands:~%" name)
      (dolist (key (sort (hash-keys *commands*) #'string<))
        (format *error-output* "  ~A~%" (car (gethash key *commands*))))
      (return-from run-command nil))
    (let ((*scripting* (and *scripting* (not (member "--nojs" args :test #'string=))))
          (args (remove "--nojs" args :test #'string=)))
      (funcall *call-command* (lambda () (apply (cdr command) args))))
    t))

(defun main (&optional (args nil args-p))
  "Run the command named by ARGS (default: the command line) and exit."
  (let ((args (if args-p args (clairn.platform:command-line-arguments))))
    (clairn.platform:run-main
     (lambda ()
       (let ((ok (handler-case (apply #'run-command (or args '("help")))
                   (error (e)
                     (format *error-output* "~&error: ~A~%" e)
                     nil))))
         (finish-output)
         (finish-output *error-output*)
         (clairn.platform:exit (if ok 0 1)))))))
