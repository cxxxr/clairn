;;;; Development build of the JavaScript engine on SBCL: compiles and loads
;;;; clairn/js file by file into a private directory of fasls, printing only
;;;; the real problems.  Used by scripts/test262-sbcl; also handy by hand:
;;;;
;;;;   sbcl --load scripts/js-build.lisp --eval '(build-js)'
;;;;
;;;; JS_FASL_DIR names the directory of the fasls (default: build/js-fasl/).
(load "~/quicklisp/setup.lisp")
(push (truename (merge-pathnames "../" (directory-namestring *load-truename*)))
      asdf:*central-registry*)
(let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
  (asdf:load-system "clairn/regex"))
(defvar *fasl-dir*
  (let ((dir (or (sb-ext:posix-getenv "JS_FASL_DIR")
                 (namestring (merge-pathnames "../build/js-fasl/"
                                              (directory-namestring *load-truename*))))))
    (ensure-directories-exist (if (char= (char dir (1- (length dir))) #\/) dir (format nil "~A/" dir)))))
(defvar *ok* t)
(defvar *newest-source* 0 "the newest write date of the sources seen so far")
(defvar *core-builtins* '("builtins-object" "builtins-function" "builtins-error" "builtins-iterator" "builtins-global"))
(defun build-js (&key (system "clairn/js") (mine :all) (compile t))
  "MINE: :all, or a list of the builtins-* file names to load besides the core ones."
  (let ((sys (asdf:find-system system)))
    (dolist (c (asdf:component-children sys))
     (unless (and (listp mine)
                  (let ((name (pathname-name (asdf:component-pathname c))))
                    (and (>= (length name) 9) (string= "builtins-" name :end2 9)
                         (not (member name *core-builtins* :test #'string=))
                         (not (member name mine :test #'string=)))))
      (let* ((src (asdf:component-pathname c))
             (fasl (merge-pathnames (format nil "~A.fasl" (pathname-name src)) *fasl-dir*))
             (failed nil))
        ;; a fasl is stale when its source or any source before it is newer
        (setf *newest-source* (max *newest-source* (file-write-date src)))
        (when (and compile
                   (or (not (probe-file fasl))
                       (>= *newest-source* (file-write-date fasl))))
          (let ((out (make-string-output-stream)))
            (multiple-value-bind (f warn fail)
                (let ((real *standard-output*))
                  (let ((*error-output* out) (*standard-output* out))
                    (handler-bind ((style-warning #'muffle-warning)
                                   (error (lambda (e)
                                            (format real "~&==== ~A~%ERROR while compiling: ~A~%"
                                                    (pathname-name src) e)
                                            (finish-output real)
                                            (sb-ext:exit :code 1 :abort t))))
                      (compile-file src :output-file fasl))))
              (declare (ignorable f warn))
              (when fail
                (setf failed t)
                (let ((text (get-output-stream-string out)))
                  (format t "~&==== ~A~%" (pathname-name src))
                  ;; print only the caught WARNING/ERROR blocks
                  (let ((lines (uiop:split-string text :separator '(#\Newline))) (show 0))
                    (dolist (l lines)
                      (when (or (search "caught WARNING" l) (search "caught ERROR" l) (search "READ error" l) (search "rror" l))
                        (setf show 16))
                      (when (> show 0) (format t "~A~%" l) (decf show)))))))))
        (when failed (setf *ok* nil) (return-from build-js nil))
        (handler-bind ((error (lambda (e)
                                (format t "~&==== ~A~%ERROR while loading: ~A~%" (pathname-name src) e)
                                (finish-output)
                                (sb-ext:exit :code 1 :abort t))))
          (load fasl)))))
    t))
