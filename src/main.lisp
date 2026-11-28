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
