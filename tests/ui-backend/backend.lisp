;;;; Tests of the backend of clysm's ui (ui-backend/): the framework's nodes
;;;; are the document of a browser, its listeners get the events of the
;;;; user, and what they change is drawn in the next frame.  Laying out
;;;; needs fonts: the native program only (scripts/test-native
;;;; clairn/ui-backend-tests).

(defpackage :clairn-ui.tests
  (:use :cl :clairn.test)
  (:import-from :clairn-ui/window
                #:make-application #:application-event #:application-browser
                #:application-backend #:application-flush #:with-application
                #:frame-total)
  (:import-from :clairn-ui/backend #:backend-document))

(in-package :clairn-ui.tests)

(defun app-document (application)
  (backend-document (application-backend application)))

(defun select-1 (application selector)
  (first (clairn.css:query-selector-all (app-document application) selector)))

(defun element-text (element)
  (with-output-to-string (out)
    (clairn.dom:do-descendants (node element)
      (when (clairn.dom:text-p node)
        (write-string (clairn.dom:text-data node) out)))))

(defun center-of (application element)
  (clairn.browser::element-center (application-browser application) element))

(defun click (application element)
  (multiple-value-bind (x y) (center-of application element)
    (application-event application (list :mouse-down x y 1))
    (application-event application (list :mouse-up x y 1))))

(ui:defstate *count* 0)

(ui:defcomponent counter ()
  (:div :class "counter"
    (:span :class "value" (princ-to-string *count*))
    (:button :class "plus" :on-click (lambda (event)
                                       (declare (ignore event))
                                       (incf *count*))
             "+")))

#+clysm-native
(deftest ui-markup-becomes-the-document
  (let ((application (make-application :width 400 :height 300)))
    (with-application (application)
      (ui:mount (ui:html (:div :id "box" :class "a b" :style "width: 50px" :data-x "1"
                           (:p "hello") (:input :type "text" :value "v" :disabled t)))
                nil))
    (application-flush application)
    (let ((box (select-1 application "#box"))
          (input (select-1 application "#box input")))
      (is box)
      (is-equal "a b" (clairn.dom:get-attribute box "class"))
      (is-equal "width: 50px" (clairn.dom:get-attribute box "style"))
      (is-equal "1" (clairn.dom:get-attribute box "data-x"))
      (is-equal "hello" (element-text (select-1 application "#box p")))
      (is-equal "v" (clairn.script:control-value input))
      (is (clairn.dom:get-attribute input "disabled")))))

#+clysm-native
(deftest ui-listeners-change-the-display
  (let ((application (make-application :width 400 :height 300)))
    (setf *count* 0)
    (with-application (application)
      (ui:mount (counter) nil))
    (application-flush application)
    (is-equal "0" (element-text (select-1 application ".value")))
    (click application (select-1 application ".plus"))
    (is-equal 1 *count*)
    (is-equal "1" (element-text (select-1 application ".value")))
    (multiple-value-bind (changed frame)
        (progn (click application (select-1 application ".plus"))
               (application-event application '(:tick)))
      (declare (ignore changed))
      (is (numberp (frame-total frame))))
    (is-equal "2" (element-text (select-1 application ".value")))))

(ui:define-interface greeter ()
  ()
  (:panes
   (field ui:text-input-pane :placeholder "Your name")
   (greeting ui:title-pane
             :text (ui:computed (format nil "Hello, ~A" (ui:text-input-pane-text field)))))
  (:layouts (main ui:column-layout '(field greeting)))
  (:default-initargs :title "Greeter"))

#+clysm-native
(deftest ui-panes-take-the-keys-of-the-user
  (let ((application (make-application :width 400 :height 300)))
    (with-application (application)
      (ui:display (make-instance 'greeter) :container nil))
    (application-flush application)
    (let ((input (select-1 application "input")))
      (is input)
      (click application input)
      (application-event application '(:text "Lisp"))
      (is-equal "Lisp" (clairn.script:control-value input))
      (is (search "Hello, Lisp" (element-text (clairn.dom:document-body (app-document application))))))))
