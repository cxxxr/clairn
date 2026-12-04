;;;; Tests of the windows of the system of an application of clysm's ui
;;;; (UI:DISPLAY :WINDOW :SYSTEM): each is an application of its own (a
;;;; browser, a document, a backend), the state is shared, and what one
;;;; window changes the other shows.  Without a window running, as the
;;;; events of the window loop come (APPLICATION-EVENT).  Clicking lays
;;;; out, which needs fonts: SBCL (scripts/ui-sbcl --main) and the native
;;;; program.

(defpackage :clairn-tests/stele/windows
  (:use :cl :clairn/test)
  (:import-from :stele/backend #:backend-closed #:backend-document #:backend-ended
                              #:backend-main-interface #:backend-primary #:backend-take-title)
  (:import-from :stele/window #:application-backend #:application-browser #:application-event
                             #:application-flush #:application-windows #:backend-application
                             #:make-application #:with-application)
  (:import-from :clairn/browser)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/platform)
  (:import-from :stele/ui))

(in-package :clairn-tests/stele/windows)

(defun body-text (application)
  (with-output-to-string (out)
    (clairn/dom:do-descendants (node (clairn/dom:document-body
                                      (backend-document (application-backend application))))
      (when (clairn/dom:text-p node)
        (write-string (clairn/dom:text-data node) out)))))

(defun select-all (application selector)
  (clairn/css:query-selector-all (backend-document (application-backend application)) selector))

(stele/ui:defstate *shared* "one")

(stele/ui:define-interface shared-view ()
  ()
  (:panes
   (text stele/ui:title-pane :text (stele/ui:computed (format nil "[~A]" *shared*)))
   (change stele/ui:push-button :text "Change"
           :callback (lambda (data interface)
                       (declare (ignore data))
                       (setf *shared* (format nil "~A+~A" *shared* (stele/ui:interface-title interface))))))
  (:default-initargs :title "Main"))

(defun open-two (&rest initargs)
  "A main window and another of the system: the application, the other
window's application and its interface."
  ;; (what earlier tests left to flush, for backends that are gone)
  (stele/ui:flush)
  (setf *shared* "one")
  (let ((application (make-application :width 400 :height 300))
        (second nil))
    (with-application (application)
      (stele/ui:display (make-instance 'shared-view) :container nil)
      (setf second (stele/ui:display (apply #'make-instance 'shared-view :title "Second" initargs)
                               :window :system)))
    (application-flush application)
    ;; (as the other window's first frame)
    (application-flush (first (application-windows application)))
    (values application (first (application-windows application)) second)))

(defun close-all (application)
  (with-application (application)
    (stele/ui:quit-application)))

(deftest ui-a-window-of-the-system-is-a-document-of-its-own
  (multiple-value-bind (application other second) (open-two :best-width 320 :best-height 200)
    (is other)
    (is-equal 1 (length (application-windows application)))
    (is (not (eq (backend-document (application-backend application))
                 (backend-document (application-backend other)))))
    (is (eq (backend-primary (application-backend other)) (application-backend application)))
    (is (eq other (backend-application (stele/ui:interface-system-window second))))
    ;; not a window inside the main page
    (is (null (stele/ui:interface-window second)))
    (is (not (stele/ui:interface-main second)))
    ;; its size, its title; the main window keeps its main interface
    (is-equal 320 (clairn/browser:browser-width (application-browser other)))
    (is-equal 200 (clairn/browser:browser-height (application-browser other)))
    (is-equal "Second" (backend-take-title (application-backend other)))
    (is-equal "Main" (backend-take-title (application-backend application)))
    (is (not (eq second (backend-main-interface (application-backend application)))))
    ;; each page shows its interface, with the style sheets of the application
    (is (search "[one]" (body-text application)))
    (is (search "[one]" (body-text other)))
    (is-equal 1 (length (select-all other ".ui-interface")))
    (is-equal 1 (length (select-all application ".ui-interface")))
    (is (equal (clairn/browser:browser-app-sheets (application-browser application))
               (clairn/browser:browser-app-sheets (application-browser other))))
    ;; its viewport is its own
    (with-application (other)
      (is-equal '(320 200) (multiple-value-list (stele/ui:viewport-size stele/ui:*backend*))))
    (close-all application)))

(deftest ui-the-state-is-shared-by-the-windows
  (multiple-value-bind (application other) (open-two)
    ;; a change of the state shows in both pages
    (with-application (application)
      (setf *shared* "two"))
    (application-event application '(:tick))
    (is (search "[two]" (body-text application)))
    (is (search "[two]" (body-text other)))
    ;; the other window's frame draws it (its page is laid out again)
    (is (application-event other '(:refresh)))
    (close-all application)))

#+(or sbcl clysm-native)
(deftest ui-each-window-takes-its-events
  (multiple-value-bind (application other) (open-two)
    (flet ((click (app element)
             (multiple-value-bind (x y)
                 (clairn/browser/window::element-center (application-browser app) element)
               (application-event app (list :mouse-down x y 1))
               (application-event app (list :mouse-up x y 1)))))
      ;; the button of the other window: its listener runs with its backend
      (click other (first (select-all other "button")))
      (is-equal "one+Second" *shared*)
      (is (search "[one+Second]" (body-text application)))
      (is (search "[one+Second]" (body-text other)))
      ;; the main window's
      (click application (first (select-all application "button")))
      (is-equal "one+Second+Main" *shared*)
      (is (search "[one+Second+Main]" (body-text other))))
    (close-all application)))

(deftest ui-what-a-window-opens-is-shown-there
  (multiple-value-bind (application other) (open-two)
    (with-application (other)
      (stele/ui:display-message "in the other window"))
    (application-flush other)
    (is (search "in the other window" (body-text other)))
    (is (not (search "in the other window" (body-text application))))
    (is-equal 1 (length (select-all other "dialog")))
    (is-equal 0 (length (select-all application "dialog")))
    (close-all application)))

(deftest ui-closing-a-window-of-the-system
  (let ((allow nil) (asked 0) (destroyed 0))
    (multiple-value-bind (application other second)
        (open-two :confirm-destroy-function (lambda (i) (declare (ignore i)) (incf asked) allow)
                  :destroy-callback (lambda (i) (declare (ignore i)) (incf destroyed)))
      (let ((handler (stele/window::window-handler other))
            (canvas (clairn/platform:make-canvas 320 200)))
        ;; its close button asks the interface's confirm function
        (is (not (eq :quit (funcall handler '(:close-requested) canvas))))
        (is-equal 1 asked)
        (is (member second stele/ui:*interfaces*))
        (is (not (backend-closed (application-backend other))))
        (setf allow t)
        (is (eq :quit (funcall handler '(:close-requested) canvas)))
        (is-equal 2 asked)
        (is-equal 1 destroyed)
        (is (backend-closed (application-backend other)))
        (is (null (application-windows application)))
        (is (not (member second stele/ui:*interfaces*)))
        (is (null (stele/ui:interface-system-window second)))
        ;; the application goes on
        (is (not (backend-ended (application-backend application))))
        (with-application (application)
          (setf *shared* "after"))
        (application-flush application)
        (is (search "[after]" (body-text application))))
      (close-all application))))

(deftest ui-quit-application-closes-every-window
  (multiple-value-bind (application other second) (open-two)
    (declare (ignore second))
    (with-application (application)
      (is (stele/ui:quit-application)))
    (is (backend-ended (application-backend application)))
    (is (backend-ended (application-backend other)))
    (is (backend-closed (application-backend other)))
    (is (null (application-windows application)))))

(deftest ui-the-application-ends-from-any-window
  (multiple-value-bind (application other) (open-two)
    (with-application (other)
      (stele/ui:quit-application))
    (is (backend-ended (application-backend application)))))
