;;;; Tests of the life of the application's window in the backend of clysm's
;;;; ui (stele/): the main interface, QUIT-APPLICATION and its confirm
;;;; functions, the files and the dialog that asks for a path.  Nothing here
;;;; lays out, so they run without fonts (and on SBCL: scripts/ui-sbcl --main).

(defpackage :clairn-tests/stele/lifecycle
  (:use :cl :clairn/test)
  (:import-from :stele/backend #:backend-ended #:backend-main-interface)
  (:import-from :stele/window #:application-backend #:application-flush #:make-application
                             #:with-application)
  (:import-from :clairn/css)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/util)
  (:import-from :stele/ui))

(in-package :clairn-tests/stele/lifecycle)

(stele/ui:define-interface note ()
  ()
  (:panes (text stele/ui:title-pane :text "note"))
  (:default-initargs :title "Note"))

(defun show-note (application &rest initargs)
  (with-application (application)
    (stele/ui:display (apply #'make-instance 'note initargs))))

(deftest ui-quit-application-ends-the-application
  (let* ((application (make-application :width 300 :height 200))
         (destroyed '())
         (note (show-note application :best-width 640 :best-height 400
                                      :destroy-callback (lambda (i) (push i destroyed)))))
    (is (eq note (backend-main-interface (application-backend application))))
    (is (stele/ui:interface-main note))
    (is (not (backend-ended (application-backend application))))
    (with-application (application)
      (is (stele/ui:quit-application)))
    (is (backend-ended (application-backend application)))
    (is-equal (list note) destroyed)))

(deftest ui-confirm-functions-keep-the-application
  (let* ((application (make-application :width 300 :height 200))
         (allow nil)
         (asked 0)
         (note (show-note application
                          :confirm-destroy-function (lambda (i) (declare (ignore i))
                                                      (incf asked) allow))))
    (with-application (application)
      ;; the close button of the window: QUIT-APPLICATION :CONFIRM T
      (is (not (stele/ui:quit-application :confirm t)))
      (is-equal 1 asked)
      (is (not (backend-ended (application-backend application))))
      (is (member note stele/ui:*interfaces*))
      ;; QUIT-INTERFACE asks too, unless :FORCE
      (is (not (stele/ui:quit-interface note)))
      (is-equal 2 asked)
      ;; the global function is asked first
      (let ((stele/ui:*confirm-quit-function* (constantly nil)))
        (setf allow t)
        (is (not (stele/ui:quit-application :confirm t)))
        (is-equal 2 asked))
      (is (stele/ui:quit-application :confirm t))
      (is-equal 3 asked))
    (is (backend-ended (application-backend application)))
    (is (not (member note stele/ui:*interfaces*)))))

(deftest ui-closing-the-main-interface-ends-the-application
  (let* ((application (make-application :width 300 :height 200))
         (note (show-note application)))
    (with-application (application)
      (is (stele/ui:quit-interface note)))
    (is (backend-ended (application-backend application)))))

(deftest ui-files-are-read-and-written-as-utf-8
  (let ((application (make-application :width 300 :height 200))
        (path (format nil "/var/tmp/stele-test-~D.txt" (random 1000000))))
    (with-application (application)
      (unwind-protect
           (progn
             (is-equal path (stele/ui:write-file path (format nil "ノート~%line")))
             (is-equal (format nil "ノート~%line") (stele/ui:read-file path)))
        (handler-case (delete-file path) (file-error () nil)))
      (is (null (stele/ui:read-file "/var/tmp/clairn-no-such-dir/x.txt")))
      (is (typep (handler-case (stele/ui:write-file "/var/tmp/clairn-no-such-dir/x.txt" "x")
                   (error (e) e))
                 'stele/ui:desktop-file-error)))))

(defun file-error-of (thunk)
  (handler-case (progn (funcall thunk) nil)
    (stele/ui:desktop-file-error (e) e)))

(deftest ui-read-file-tells-a-missing-file-from-an-unreadable-one
  ;; no file: NIL; a file that is there but cannot be read (a directory, not
  ;; UTF-8): DESKTOP-FILE-ERROR, or NIL with :IF-CANNOT-READ NIL (#304)
  (let* ((application (make-application :width 300 :height 200))
         (directory (format nil "/var/tmp/stele-test-~D/" (random 1000000)))
         (latin1 (clairn/util:concat directory "latin1.txt")))
    (with-application (application)
      (clairn/platform:ensure-directory directory)
      (unwind-protect
           (progn
             (is (null (stele/ui:read-file (clairn/util:concat directory "none.txt"))))
             (is (not (stele/ui:file-exists-p (clairn/util:concat directory "none.txt"))))
             (is (stele/ui:file-exists-p directory))
             (is (file-error-of (lambda () (stele/ui:read-file directory))))
             (is (null (stele/ui:read-file directory :if-cannot-read nil)))
             (clairn/platform:write-file-octets
              latin1 (make-array 4 :element-type '(unsigned-byte 8)
                                   :initial-contents '(#xE9 #x74 #xE9 #x0A)))
             (is (stele/ui:file-exists-p latin1))
             (let ((e (file-error-of (lambda () (stele/ui:read-file latin1)))))
               (is e)
               (is-equal latin1 (and e (stele/ui:desktop-file-error-path e))))
             (is (null (stele/ui:read-file latin1 :if-cannot-read nil))))
        (handler-case (clairn/platform:remove-file latin1) (error () nil))
        #+sbcl (handler-case (sb-ext:delete-directory directory) (error () nil))))))

(deftest ui-files-with-wildcard-characters-in-their-names
  ;; * ? [ are characters of a name, not wildcards of Lisp (#305)
  (let ((application (make-application :width 300 :height 200))
         (directory (format nil "/var/tmp/stele-test-~D-~D/" (clairn/platform:current-time-ms)
                            (random 1000000)))
         (names '("a[1].txt" "x*.txt" "q?.txt" "*")))
    (with-application (application)
      (clairn/platform:ensure-directory directory)
      (unwind-protect
           (progn
             (dolist (name names)
               (let ((path (clairn/util:concat directory name)))
                 (is (null (stele/ui:read-file path)))
                 (is (not (stele/ui:file-exists-p path)))
                 (is-equal path (stele/ui:write-file path name))
                 (is (stele/ui:file-exists-p path))
                 (is-equal name (stele/ui:read-file path))))
             ;; the other names were not touched by the one with *
             (is-equal "a[1].txt" (stele/ui:read-file (clairn/util:concat directory "a[1].txt")))
             (let ((from (clairn/util:concat directory "x*.txt"))
                   (to (clairn/util:concat directory "y[*].txt")))
               (clairn/platform:move-file from to)
               (is (not (clairn/platform:file-exists-p from)))
               (is-equal "x*.txt" (stele/ui:read-file to))
               (clairn/platform:remove-file to)
               (is (not (clairn/platform:file-exists-p to)))))
        (dolist (name (cons "y[*].txt" names))
          (handler-case (clairn/platform:remove-file (clairn/util:concat directory name))
            (error () nil)))
        #+sbcl (handler-case (sb-ext:delete-directory directory) (error () nil))))))

(deftest ui-file-dialog-without-a-window-asks-for-the-path
  ;; no window is open (and so no dialog of the system): the dialog of the
  ;; application that asks for the path, with the directory and the name
  (let ((application (make-application :width 300 :height 200))
        (answers '()))
    (show-note application)
    (with-application (application)
      (is (null (stele/ui:choose-file-to-save :directory "/var/tmp" :default-name "a.txt"
                                        :continuation (lambda (path) (push path answers)))))
      (is-equal 1 (length stele/ui::*dialogs*)))
    (application-flush application)
    (let ((input (first (clairn/css:query-selector-all
                         (stele/backend:backend-document (application-backend application))
                         "input"))))
      (is input)
      (is-equal "/var/tmp/a.txt" (and input (clairn/script:control-value input))))
    (with-application (application)
      (stele/ui:abort-dialog)
      (is (null stele/ui::*dialogs*))
      (stele/ui:quit-application))
    (is-equal '(nil) answers)))

(deftest ui-file-dialog-filters-lose-their-dots
  (is-equal '(("Notes" "md" "txt") ("All" "*"))
            (stele/backend::file-dialog-filters '(("Notes" ".md" "txt") ("All" "*")))))
