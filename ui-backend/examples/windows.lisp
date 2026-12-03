;;;; Two windows of the system that edit the same state (docs/desktop-apps.md):
;;;; the main window greets someone and counts; its button opens the
;;;; settings in a window of their own (UI:DISPLAY :WINDOW :SYSTEM), where
;;;; the name and the count are changed too.  What one window changes, the
;;;; other shows at once: the state is the program's, each window draws it.
;;;; The settings' close button asks first while the name is empty.
;;;;
;;;;   scripts/ui-sbcl "Windows" ui-backend/examples/windows.css ui-backend/examples/windows.lisp
;;;;   scripts/ui-build build/windows "Windows" ui-backend/examples/windows.css \
;;;;     ui-backend/examples/windows.lisp
;;;;
;;;; In a browser (or Electron), :WINDOW :SYSTEM is a window inside the page.

(defpackage :clairn-ui/windows-example
  (:use :cl :ui)
  (:export #:*name* #:*count* #:main-window #:settings #:open-settings))

(in-package :clairn-ui/windows-example)

(defstate *name* "world" "Who is greeted.")
(defstate *count* 0 "What the buttons count.")

(defvar *settings* nil "The settings' interface while it is on the screen.")

(define-interface settings ()
  ()
  (:panes
   (name text-input-pane :text (binding *name*) :placeholder "A name")
   (count title-pane :text (computed (format nil "Count: ~D" *count*)))
   (less push-button :text "−1" :callback (lambda (data interface)
                                             (declare (ignore data interface))
                                             (decf *count*)))
   (more push-button :text "+1" :callback (lambda (data interface)
                                            (declare (ignore data interface))
                                            (incf *count*)))
   (done push-button :text "Close" :callback (lambda (data interface)
                                               (declare (ignore data))
                                               (quit-interface interface))))
  (:layouts
   (main column-layout '(name count buttons) :gap 10)
   (buttons row-layout '(less more done) :gap 8))
  (:default-initargs
   :title (computed (format nil "Settings — ~A" *name*))
   :best-width 360 :best-height 180
   ;; (an empty name: the user is asked before the window closes)
   :confirm-destroy-function (lambda (interface)
                               (declare (ignore interface))
                               (or (plusp (length *name*))
                                   (progn
                                     (prompt-for-confirmation
                                      "Close with an empty name?"
                                      :continuation (lambda (yes &optional answered)
                                                      (declare (ignore answered))
                                                      (when (and yes *settings*)
                                                        (quit-interface *settings* :force t))))
                                     nil)))
   :destroy-callback (lambda (interface)
                       (declare (ignore interface))
                       (setf *settings* nil))))

(defun open-settings ()
  "Show the settings in their window, or bring that window to the front."
  (if *settings*
      (raise-interface *settings*)
      (setf *settings* (display (make-instance 'settings) :window :system))))

(define-interface main-window ()
  ()
  (:panes
   (greeting title-pane :text (computed (format nil "Hello, ~A!" *name*)))
   (count title-pane :text (computed (format nil "Count: ~D" *count*)))
   (more push-button :text "+1" :callback (lambda (data interface)
                                            (declare (ignore data interface))
                                            (incf *count*)))
   (open push-button :text "Settings…" :callback (lambda (data interface)
                                                   (declare (ignore data interface))
                                                   (open-settings))))
  (:layouts
   (main column-layout '(greeting count buttons) :gap 10)
   (buttons row-layout '(more open) :gap 8))
  (:default-initargs
   :title (computed (format nil "Hello, ~A" *name*))
   :best-width 420 :best-height 200))

(display (make-instance 'main-window))
