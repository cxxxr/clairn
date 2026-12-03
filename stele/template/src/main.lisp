;;;; __TITLE__: "Hello, world!" and a button.  Change this file or
;;;; css/app.css and save it while `stele run --watch` runs: the window
;;;; changes at once.

(in-package #:__NAME__)

;; what reads it (COMPUTED below) is shown again when it changes
(defstate *clicks* 0)

(defun click (data interface)
  (declare (ignore data interface))
  (incf *clicks*))

(define-interface main-window ()
  ()
  (:panes
   (greeting title-pane :text "Hello, world!" :class "greeting")
   ;; (a symbol, not #'click: a redefinition then takes effect at once)
   (button push-button :text "Click me" :callback 'click)
   (count title-pane :text (computed (format nil "Clicked ~D time~:P" *clicks*))))
  (:layouts
   (main column-layout '(greeting button count) :adjust :center :class "main"))
  (:default-initargs :title "__TITLE__" :class "app"))

(defun main ()
  "Show the window's contents (called once when the program starts)."
  (display (make-instance 'main-window)))
