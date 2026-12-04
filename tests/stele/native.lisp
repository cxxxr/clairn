;;;; Tests of the native elements (clairn/native-element) of an application
;;;; of Stele's framework: UI:NODE-CALL "focus" and "blur" on a native
;;;; element give and take the focus of the keys of its object (as
;;;; (SETF CLAIRN/BROWSER:NATIVE-FOCUSED-ELEMENT)), and keep the focus of
;;;; the DOM in agreement.  Without a window running, as the events of the
;;;; window loop come (APPLICATION-EVENT).  The application needs a canvas:
;;;; SBCL and the native program.

(defpackage :clairn-tests/stele/native
  (:use :cl :clairn/test)
  (:import-from :stele/backend #:backend-document #:backend-window)
  (:import-from :stele/window #:application-backend #:application-browser #:application-event
                             #:application-flush #:make-application #:with-application)
  (:import-from :clairn/browser)
  (:import-from :clairn/css)
  (:import-from :clairn/native-element)
  (:import-from :clairn/script)
  (:import-from :stele/ui))

(in-package :clairn-tests/stele/native)

;;; An object that keeps its events and takes them.
(defstruct (pad (:constructor make-pad ())) (events '()))

(defmethod clairn/native-element:native-event ((pad pad) event)
  (push event (pad-events pad))
  t)

(defvar *pads* '())

(defun mount-pad (node)
  (let ((pad (make-pad)))
    (push (cons node pad) *pads*)
    (clairn/native-element:attach-native-element node pad)))

(defun select-1 (application selector)
  (first (clairn/css:query-selector-all (backend-document (application-backend application))
                                        selector)))

#+(or sbcl clysm-native)
(deftest ui-node-call-focuses-a-native-element
  (let ((application (make-application :width 400 :height 300))
        (*pads* '()))
    (with-application (application)
      (stele/ui:mount (stele/ui:html (:div (:div :id "body" :on-mount #'mount-pad)
                                           (:input :id "field" :type "text")))
                      nil))
    (application-flush application)
    (let* ((backend (application-backend application))
           (browser (application-browser application))
           (window (backend-window backend))
           (body (select-1 application "#body"))
           (field (select-1 application "#field"))
           (pad (cdr (assoc body *pads*))))
      (is pad)
      (stele/ui:node-call backend field "focus")
      (is (eq field (clairn/script:focused-element window)))
      (is (null (clairn/browser:native-focused-element browser)))
      ;; "focus" on the native element: its object gets the keys, the
      ;; field loses the focus
      (stele/ui:node-call backend body "focus")
      (is (eq body (clairn/browser:native-focused-element browser)))
      (is (null (clairn/script:focused-element window)))
      (is-equal '((:focus)) (pad-events pad))
      (application-event application (list :text "a"))
      (is-equal '(:text "a") (first (pad-events pad)))
      (is-equal "" (clairn/script:control-value field))
      ;; "blur": no more
      (stele/ui:node-call backend body "blur")
      (is (null (clairn/browser:native-focused-element browser)))
      (is-equal '(:blur) (first (pad-events pad)))
      ;; (a field focused takes the focus from it)
      (stele/ui:node-call backend body "focus")
      (stele/ui:node-call backend field "focus")
      (is (null (clairn/browser:native-focused-element browser)))
      (is (eq field (clairn/script:focused-element window)))
      (is-equal '((:blur) (:focus)) (subseq (pad-events pad) 0 2)))))

#+(or sbcl clysm-native)
(deftest ui-native-element-focused-when-mounted
  ;; (as guide 18.7: the body of an editor takes the keys when the window opens)
  (let ((application (make-application :width 400 :height 300))
        (*pads* '()))
    (with-application (application)
      (stele/ui:mount (stele/ui:html (:div :id "body"
                                           :on-mount (lambda (node)
                                                       (mount-pad node)
                                                       (stele/ui:node-call stele/ui:*backend*
                                                                           node "focus"))))
                      nil))
    (application-flush application)
    (let ((body (select-1 application "#body")))
      (is (eq body (clairn/browser:native-focused-element (application-browser application))))
      (application-event application (list :key :a nil nil nil))
      (is-equal '((:key :a nil nil nil) (:focus)) (pad-events (cdr (assoc body *pads*)))))))
