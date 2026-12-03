;;;; A project of an application of clysm's ui (bin/stele): its system
;;;; of ASDF and its settings, read the same way to run it on SBCL
;;;; (dev.lisp) and to build it natively.
;;;;
;;;; A project is a directory with NAME.asd, a system that depends on
;;;; clysm-ui, whose :ENTRY-POINT ("package:function") mounts the
;;;; application (UI:DISPLAY of its interface) and whose static files of
;;;; type "css" are its style sheets, in their order.  An optional file
;;;; stele.sexp holds a plist of the window's settings:
;;;;   (:title "Notes" :width 1100 :height 720)
;;;; and :app-id, the name of the program for the desktop (the class of its
;;;; windows; scripts/ui-package's NAME) when it is not the name of the
;;;; system (on SBCL) or of the executable (built).
;;;; (Other keys are kept for other steps, as packaging.)
;;;;
;;;; For the build, BUILD-MAIN writes start.lisp, the last file of the
;;;; program (its style sheets and the form that opens its window), and
;;;; prints the settings for the shell.

(defpackage :clairn-ui/project
  (:use :cl)
  (:export #:project #:find-project #:project-directory #:project-asd #:project-system
           #:project-settings #:project-title #:project-width #:project-height
           #:project-entry #:project-css-files #:project-source-files #:project-app-id
           #:write-start-file #:project-error))

(in-package :clairn-ui/project)

(define-condition project-error (simple-error) ())

(defun project-error (control &rest args)
  (error 'project-error :format-control control :format-arguments args))

(defstruct project
  directory      ; pathname of the directory
  asd            ; pathname of the .asd
  system         ; name of the system (a string)
  (settings '())) ; plist of stele.sexp

(defun directory-pathname (namestring)
  (let ((path (pathname namestring)))
    (if (or (pathname-name path) (pathname-type path))
        (make-pathname :directory (append (or (pathname-directory path) (list :relative))
                                          (list (file-namestring path)))
                       :name nil :type nil :version nil :defaults path)
        path)))

(defun read-settings (directory)
  ;; (clairn-ui.sexp: a project made before the command was named stele)
  (let ((path (find-if #'probe-file (list (merge-pathnames "stele.sexp" directory)
                                          (merge-pathnames "clairn-ui.sexp" directory)))))
    (if path
        (with-open-file (in path :external-format :utf-8)
          (let* ((*read-eval* nil)
                 (settings (read in nil '())))
            (unless (and (listp settings) (evenp (length settings)))
              (project-error "~A: a plist was expected, as (:title \"App\" :width 1024 :height 768)"
                             path))
            settings))
        '())))

(defun find-project (directory &optional system)
  "The project in DIRECTORY: its .asd (SYSTEM.asd when SYSTEM is given, else
the only .asd there), loaded into ASDF."
  (let* ((directory (truename (directory-pathname directory)))
         (asds (directory (merge-pathnames "*.asd" directory)))
         (asd (cond (system
                     (or (find system asds :key #'pathname-name :test #'string=)
                         (let ((found (asdf:find-system system nil)))
                           (and found (asdf:system-source-file found)))
                         (project-error "no system ~A: no ~A.asd in ~A, and ASDF does not find it"
                                        system system (namestring directory))))
                    ((null asds)
                     (project-error "no .asd in ~A (make a project with: stele new NAME)"
                                    (namestring directory)))
                    ((rest asds)
                     (project-error "~D .asd files in ~A: choose one with --system NAME"
                                    (length asds) (namestring directory)))
                    (t (first asds)))))
    (asdf:load-asd asd)
    (let ((name (or system (pathname-name asd))))
      (unless (asdf:find-system name nil)
        (project-error "~A defines no system ~A" (namestring asd) name))
      (make-project :directory (make-pathname :name nil :type nil :version nil :defaults asd)
                    :asd asd
                    :system (asdf:coerce-name name)
                    :settings (read-settings directory)))))

(defun setting (project key default)
  (getf (project-settings project) key default))

(defun project-title (project)
  (setting project :title (project-system project)))

(defun project-app-id (project)
  "The name of the program for the desktop (the class of its windows):
:app-id, else the name of the system."
  (setting project :app-id (project-system project)))

(defun project-width (project) (setting project :width 1024))
(defun project-height (project) (setting project :height 768))

(defun project-entry (project)
  "The entry point of the system: a string \"package:function\", or NIL."
  (asdf/system:component-entry-point (asdf:find-system (project-system project))))

(defun components (project type)
  (let ((found '()) (stack (list (asdf:find-system (project-system project)))))
    (loop while stack
          do (let ((component (pop stack)))
               (cond ((typep component 'asdf:parent-component)
                      (setf stack (append (asdf:component-children component) stack)))
                     ((typep component type)
                      (push component found)))))
    (nreverse found)))

(defun project-css-files (project)
  "The paths of the style sheets of the application: the static files of
its system of type css, in their order."
  (loop for component in (components project 'asdf:static-file)
        for path = (asdf:component-pathname component)
        when (equalp (pathname-type path) "css")
          collect path))

(defun project-source-files (project)
  "The .asd and the Lisp files of the system (what bin/stele run --watch watches)."
  (cons (project-asd project)
        (mapcar #'asdf:component-pathname (components project 'asdf:cl-source-file))))

(defun write-start-file (project path)
  "Write PATH, the last file of the program built natively: its style
sheets (read when it is built), then the form that opens its window and
calls the entry point."
  (let ((entry (project-entry project)))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-case* :downcase))
          (format out ";;;; Written by bin/stele build: the last file of ~A.~%~%"
                  (project-system project))
          (format out "(clairn-ui/window:install-sheets~{ ~S~})~%~%"
                  (mapcar #'namestring (project-css-files project)))
          ;; (without :app-id the class of the windows is the name of the
          ;; executable, which scripts/ui-package gives the .desktop file)
          (let ((app-id (getf (project-settings project) :app-id)))
            (when app-id
              (format out "(setf clairn-ui/backend:*application-id* ~S)~%~%" app-id)))
          ;; (the entry point is read once the system is loaded: its package exists then)
          (format out "(clairn-ui/window:run-installed-application~%  :title ~S :width ~D :height ~D~%  :start ~A)~%"
                  (project-title project) (project-width project) (project-height project)
                  (if entry (format nil "(lambda () (~A))" entry) "nil")))))))

;;; ---- the script

(defun shell-quote (string)
  (with-output-to-string (out)
    (write-char #\' out)
    (loop for char across string
          do (if (char= char #\') (write-string "'\\''" out) (write-char char out)))
    (write-char #\' out)))

(defun build-main ()
  "For the build (bin/stele): the project in $CLAIRN_UI_DIR (the system
$CLAIRN_UI_SYSTEM, if not empty); write $CLAIRN_UI_OUT/start.lisp and print
the settings for the shell."
  (flet ((env (name) (let ((value (sb-ext:posix-getenv name)))
                       (and value (plusp (length value)) value))))
    (handler-case
        (let ((project (find-project (env "CLAIRN_UI_DIR") (env "CLAIRN_UI_SYSTEM")))
              (out (directory-pathname (env "CLAIRN_UI_OUT"))))
          (ensure-directories-exist out)
          (write-start-file project (merge-pathnames "start.lisp" out))
          (format t "SYSTEM=~A~%ASD=~A~%TITLE=~A~%DIR=~A~%"
                  (shell-quote (project-system project))
                  (shell-quote (namestring (project-asd project)))
                  (shell-quote (project-title project))
                  (shell-quote (namestring (project-directory project))))
          (unless (project-entry project)
            (format *error-output* "stele: warning: ~A has no :entry-point; its files must mount the application when they are loaded~%"
                    (project-system project))))
      (error (e)
        (format *error-output* "stele: ~A~%" e)
        (sb-ext:exit :code 1)))))
