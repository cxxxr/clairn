;;;; The command line: `clairn COMMAND ARGS...`.

(defpackage :clairn
  (:use :cl :clairn.util)
  (:export #:main #:run-command))

(in-package :clairn)

(defvar *commands* (make-hash-table :test 'equal))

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
    (when (clairn.dom:element-id element)
      (format out "#~A" (clairn.dom:element-id element)))
    (dolist (class (clairn.dom:element-class-list element))
      (format out ".~A" class))))

(define-command "style" (url &optional (width "1280") (height "720"))
  "style URL [WIDTH HEIGHT]: print the computed style of every element as JSON lines"
  (let* ((page (clairn.browser:load-page url :width (parse-integer width)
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

(defun run-command (name &rest args)
  (let ((command (gethash name *commands*)))
    (unless command
      (format *error-output* "Unknown command ~A.  Commands:~%" name)
      (dolist (key (sort (hash-keys *commands*) #'string<))
        (format *error-output* "  ~A~%" (car (gethash key *commands*))))
      (return-from run-command nil))
    (apply (cdr command) args)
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
