;;;; __NAME__.asd — __NAME__, a desktop application written with Stele
;;;; and drawn by Clairn (run it with `stele run`, build it with
;;;; `stele build`).

;;; Stele (the system stele, in Clairn): when ASDF does not know where it is,
;;; the directory in asdf.conf, which stele writes for this machine (it is not
;;; in git).  So SLIME, Lem or a plain SBCL can load this system too.
(unless (asdf:find-system "stele" nil)
  (let ((conf (merge-pathnames "asdf.conf" (or *load-truename* *default-pathname-defaults*))))
    (when (probe-file conf)
      (asdf:initialize-source-registry (uiop:read-file-form conf)))))

(defsystem "__NAME__"
  :description "__NAME__: Hello, world!"
  :version "0.1.0"
  ;; (a program that draws with native elements, clairn/native-element, or
  ;; uses clairn/platform: ("stele" "clairn/native-element"); guide 18.7)
  :depends-on ("stele")
  ;; the function that shows the window's contents when the program starts
  :entry-point "__NAME__:main"
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "main")))
               ;; the style sheets, in order (read again when saved, under `stele run`)
               (:module "css"
                :components ((:static-file "app.css")))))
