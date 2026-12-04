;;;; Tests of the projects of Stele's applications (stele/project.lisp):
;;;; the files that `stele run --watch` watches in a package-inferred-system
;;;; (#300), and the .asd of the project's directory rather than a system of
;;;; the same name elsewhere in ASDF's search (#303).  Each test writes its
;;;; projects in a temporary directory.  SBCL only (stele/dev).

(defpackage :clairn-tests/stele/project
  (:use :cl :clairn.test)
  (:import-from :stele/project #:find-project #:project-css-files #:project-directory
                              #:project-source-files)
  (:import-from :uiop/driver))

(in-package :clairn-tests/stele/project)

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

(defun call-with-temporary-directory (function)
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "stele-project-test-~36R" (random (expt 36 8)))
                               (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect (funcall function (truename dir))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defmacro with-temporary-directory ((var) &body body)
  `(call-with-temporary-directory (lambda (,var) ,@body)))

(defun write-inferred-project (dir name)
  "A package-inferred-system NAME in DIR: src/main.lisp uses src/util.lisp,
which uses src/deep/base.lisp; a style sheet in css/."
  (write-text (merge-pathnames (format nil "~A.asd" name) dir)
              (format nil "(defsystem ~S
  :class :package-inferred-system
  :pathname \"src/\"
  :depends-on (~S)
  :components ((:module \"css\" :pathname \"../css/\"
                :components ((:static-file \"app.css\")))))~%"
                      name (format nil "~A/main" name)))
  (write-text (merge-pathnames "src/main.lisp" dir)
              (format nil "(defpackage #:~A/main (:use #:cl #:~A/util))~%" name name))
  (write-text (merge-pathnames "src/util.lisp" dir)
              (format nil "(defpackage #:~A/util (:use #:cl) (:import-from #:~A/deep/base))~%"
                      name name))
  (write-text (merge-pathnames "src/deep/base.lisp" dir)
              (format nil "(defpackage #:~A/deep/base (:use #:cl))~%" name))
  (write-text (merge-pathnames "css/app.css" dir) "body { margin: 0 }
"))

(defun relative-names (paths dir)
  (sort (mapcar (lambda (path) (enough-namestring path dir)) paths) #'string<))

(defun unique-name (stem)
  (string-downcase (format nil "~A~36R" stem (random (expt 36 6)))))

(deftest stele-project-watches-the-files-of-a-package-inferred-system
  (with-temporary-directory (dir)
    (let ((name (unique-name "inferred")))
      (write-inferred-project dir name)
      (let ((project (find-project dir)))
        (is-equal (list (format nil "~A.asd" name)
                        "src/deep/base.lisp" "src/main.lisp" "src/util.lisp")
                  (relative-names (project-source-files project) dir))
        (is-equal '("css/app.css")
                  (relative-names (project-css-files project) dir))))))

(deftest stele-project-prefers-its-directory-to-asdf-search
  (with-temporary-directory (root)
    (let ((name (unique-name "twin"))
          (elsewhere (merge-pathnames "elsewhere/" root))
          (here (merge-pathnames "here/" root)))
      (write-inferred-project elsewhere name)
      (write-inferred-project here name)
      ;; ASDF finds the system elsewhere (as in ~/common-lisp/)
      (let ((asdf:*central-registry* (cons elsewhere asdf:*central-registry*)))
        (unwind-protect
             (let ((project (find-project here)))
               (is-equal (namestring here) (namestring (project-directory project)))
               (is-equal (namestring here)
                         (namestring (asdf:system-source-directory (asdf:find-system name))))
               (is (every (lambda (path) (uiop:subpathp path here))
                          (project-source-files project)))
               (is-equal 4 (length (project-source-files project))))
          (asdf:clear-system name))))))

(deftest stele-project-infers-stele-from-the-package-stele/ui
  ;; (stele.asd registers the package STELE/UI as the system stele's)
  (with-temporary-directory (dir)
    (let ((name (unique-name "uses")))
      (write-inferred-project dir name)
      (write-text (merge-pathnames "src/main.lisp" dir)
                  (format nil "(defpackage #:~A/main (:use #:cl #:stele/ui #:~A/util))~%"
                          name name))
      (find-project dir)
      (let ((depends (asdf:system-depends-on (asdf:find-system (format nil "~A/main" name)))))
        (is (member "stele" depends :test #'equal))
        (is (not (member "stele/ui" depends :test #'equal)))))))
