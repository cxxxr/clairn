;;;; Tests of drag and drop in the backend of clysm's ui (stele/): the
;;;; drag and drop of presentations (define-drag-and-drop-translator, whose
;;;; elements are draggable and get dragstart, dragover and drop from the
;;;; core) and the files that another application drops on a pane
;;;; (:drop-callback).  Laying out needs fonts: SBCL (scripts/ui-sbcl --main)
;;;; and the native program, not WebAssembly.

(defpackage :clairn-tests/stele/drag
  (:use :cl :clairn.test)
  (:import-from :stele/backend #:backend-document)
  (:import-from :stele/window #:application-backend #:application-browser #:application-event
                             #:application-flush #:make-application #:with-application)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :stele/ui))

(in-package :clairn-tests/stele/drag)

(defun select-1 (application selector)
  (first (clairn.css:query-selector-all (backend-document (application-backend application))
                                        selector)))

(defun new-application ()
  (make-application :width 400 :height 300))

(defun center-of (application element)
  (clairn/browser/window::element-center (application-browser application) element))

(defun drag-to (application from to)
  "Press on the element FROM, move to the element TO in steps and a little
in it (as Chrome, the move that enters an element fires its dragenter,
the next one its dragover), release."
  (multiple-value-bind (x1 y1) (center-of application from)
    (multiple-value-bind (x2 y2) (center-of application to)
      (application-event application (list :mouse-move x1 y1))
      (application-event application (list :mouse-down x1 y1 1 1))
      (loop for i from 1 to 4
            do (application-event application
                                  (list :mouse-move (round (+ x1 (* (- x2 x1) (/ i 4))))
                                        (round (+ y1 (* (- y2 y1) (/ i 4)))))))
      (application-event application (list :mouse-move (1+ x2) y2))
      (application-event application (list :mouse-up (1+ x2) y2 1)))))

(stele/ui:defmodel thing ()
  ((name :initarg :name :accessor thing-name)
   (place :initarg :place :accessor thing-place)))

(stele/ui:define-presentation-type thing ())
(stele/ui:define-presentation-type place ())

(defmethod stele/ui:present-object ((thing thing) type)
  (declare (ignore type))
  (thing-name thing))

(stele/ui:defstate *things* '())

(stele/ui:define-command move-thing ((thing 'thing) (place 'place))
  (setf (thing-place thing) place))

(stele/ui:define-drag-and-drop-translator drop-thing-on-place
    (thing place move-thing :tester (lambda (thing place) (string/= (thing-place thing) place)))
    (object destination)
  (list object destination))

(defun show-places (application)
  (with-application (application)
    (stele/ui:contain
     (make-instance
      'stele/ui:application-pane
      :display-function
      (lambda (pane)
        (declare (ignore pane))
        (stele/ui:html
          (:div
            (mapcar (lambda (place)
                      (stele/ui:with-output-as-presentation (place 'place)
                        (:section :class place :style "height: 80px"
                          (:h3 place)
                          (mapcar (lambda (thing)
                                    (when (string= (thing-place thing) place)
                                      (stele/ui:present thing 'thing)))
                                  *things*))))
                    '("desk" "bag")))))))
    (application-flush application)))

#-(and clysm (not clysm-native))
(deftest ui-presentations-are-dragged-onto-others
  ;; as in a browser: the presentation is draggable, dragstart gives the
  ;; drag its text (begin-drag), the place where the translator applies
  ;; cancels dragover, and the drop runs the command
  (let ((application (new-application))
        (key (make-instance 'thing :name "key" :place "desk")))
    (setf *things* (list key (make-instance 'thing :name "wallet" :place "bag")))
    (show-places application)
    (let ((presentation (select-1 application ".desk .ui-presentation"))
          (bag (select-1 application ".bag h3")))
      (is presentation)
      (is-equal "true" (clairn.dom:get-attribute presentation "draggable"))
      (drag-to application presentation bag)
      (is-equal "bag" (thing-place key))
      ;; (UI:FLUSH: a test before may leave the framework's flush requested)
      (with-application (application) (stele/ui:flush))
      (application-flush application)
      ;; (and the display follows: the key is in the bag)
      (is (select-1 application ".bag .ui-presentation + .ui-presentation")))))

(stele/ui:define-interface drop-box ()
  ((dropped :initform '() :accessor dropped))
  (:panes
   (box stele/ui:title-pane :text "Drop files here" :height 100
                      :drop-callback (lambda (pane paths)
                                       (setf (dropped (stele/ui:pane-interface pane)) paths)))
   (other stele/ui:title-pane :text "Not here" :height 100))
  (:default-initargs :title "Drop"))

#-(and clysm (not clysm-native))
(deftest ui-panes-take-dropped-files
  ;; a pane with :drop-callback gets the paths of the files that another
  ;; application drops on it (the window's (:drag-files-over x y) and
  ;; (:drop-files x y paths)); dropped elsewhere they open nothing (the
  ;; document of the application stays)
  (let* ((application (new-application))
         (interface (with-application (application)
                      (stele/ui:display (make-instance 'drop-box) :container nil)))
         (paths (list (namestring (merge-pathnames "tests/data/files/hello.txt"))
                      (namestring (merge-pathnames "tests/data/files/data.json")))))
    (application-flush application)
    (let ((box (select-1 application ".ui-title-pane"))
          (browser (application-browser application)))
      (multiple-value-bind (x y) (center-of application box)
        (application-event application (list :drag-files-over (- x 10) y))
        (application-event application (list :drag-files-over x y))
        (application-event application (list :drop-files x y paths)))
      (is-equal paths (dropped interface))
      (setf (dropped interface) '())
      (multiple-value-bind (x y) (center-of application (second (clairn.css:query-selector-all
                                                                 (backend-document
                                                                  (application-backend application))
                                                                 ".ui-title-pane")))
        (application-event application (list :drop-files x y paths)))
      (is-equal '() (dropped interface))
      (is-equal nil (clairn/browser/window::browser-pending browser)))))
