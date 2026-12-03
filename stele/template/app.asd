;;;; __NAME__.asd — __NAME__, a desktop application written with clysm's ui
;;;; and drawn by Clairn (run it with `stele run`, build it with
;;;; `stele build`).

(defsystem "__NAME__"
  :description "__NAME__: a list of items and an editor."
  :version "0.1.0"
  :depends-on ("clysm-ui")
  ;; the function that shows the window's contents when the program starts
  :entry-point "__NAME__:main"
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "main")))
               ;; the style sheets, in order (read again when saved, under `stele run`)
               (:module "css"
                :components ((:static-file "app.css")))))
