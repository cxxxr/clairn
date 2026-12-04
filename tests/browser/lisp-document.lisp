;;;; Tests of documents built in Lisp (src/browser/document.lisp): shown
;;;; without navigating, styled by the sheets of the application, changed
;;;; in Lisp, with listeners of Lisp (docs/gui-engine.md 5.2).  Laying out
;;;; needs fonts: SBCL and the native program only.

(defpackage :clairn-tests/browser/lisp-document
  (:use :cl :clairn/test)
  (:import-from :clairn/browser #:browser-document #:browser-draw #:browser-event
                               #:browser-set-app-sheets #:browser-settle #:browser-show-document
                               #:browser-window-of-page #:make-blank-document #:make-browser)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/dom)
  (:import-from :clairn/platform)
  (:import-from :clairn/script))

(in-package :clairn-tests/browser/lisp-document)

(defun lisp-browser (&rest sheets)
  "A browser of 400x300 showing a blank document with SHEETS."
  (let ((browser (make-browser :width 400 :height 300)))
    (browser-show-document browser (make-blank-document) :app-sheets sheets)
    browser))

(defun add-box (browser id &optional (text ""))
  (let* ((document (browser-document browser))
         (div (clairn/dom:make-element document "div")))
    (clairn/dom:set-attribute div "id" id)
    (clairn/dom:set-text-content div text)
    (clairn/dom:append-child (clairn/dom:document-body document) div)
    div))

(defun pixel-at (browser x y)
  (let ((canvas (clairn/platform:make-canvas 400 300)))
    (browser-draw browser canvas)
    (aref (clairn/platform:canvas-pixels canvas) (+ (* y 400) x))))

(defun rgb-of (color) (logand color #xffffff))

#-(and clysm (not clysm-native))
(deftest lisp-document-is-styled-by-app-sheets
  (let ((browser (lisp-browser "body { margin: 0 } #a { height: 50px; background: rgb(255, 0, 0) }")))
    (add-box browser "a")
    (browser-settle browser)
    (is-equal #xff0000 (rgb-of (pixel-at browser 10 10)))
    (is-equal #xffffff (rgb-of (pixel-at browser 10 100)))
    ;; the sheets are replaced: the styles follow
    (browser-set-app-sheets browser
                            '("body { margin: 0 } #a { height: 120px; background: rgb(0, 0, 255) }"))
    (browser-settle browser)
    (is-equal #x0000ff (rgb-of (pixel-at browser 10 100)))))

#-(and clysm (not clysm-native))
(deftest lisp-document-follows-changes-in-lisp
  (let* ((browser (lisp-browser "body { margin: 0 } div { height: 40px }
                                 .on { background: rgb(0, 128, 0) }"))
         (div (add-box browser "a")))
    (browser-settle browser)
    (is-equal #xffffff (rgb-of (pixel-at browser 10 10)))
    (clairn/dom:set-attribute div "class" "on")
    (is (browser-settle browser))
    (is-equal #x008000 (rgb-of (pixel-at browser 10 10)))
    ;; a new element after it is laid out below it
    (let ((second (add-box browser "b")))
      (clairn/dom:set-attribute second "class" "on")
      (browser-settle browser)
      (is-equal #x008000 (rgb-of (pixel-at browser 10 60))))))

#-(and clysm (not clysm-native))
(deftest lisp-listeners-get-the-events-of-the-user
  (let* ((browser (lisp-browser "body { margin: 0 } #a { height: 50px }
                                 .on { background: rgb(0, 128, 0) }"))
         (div (add-box browser "a" "press"))
         (window (browser-window-of-page browser))
         (seen '()))
    (browser-settle browser)
    (clairn/script:add-lisp-listener
     window div "click"
     (lambda (event)
       (push (list (clairn/script:event-property event "type")
                   (clairn/script:event-property event "clientX")
                   (eq (clairn/script:event-property event "target") div))
             seen)
       (clairn/dom:set-attribute div "class" "on")))
    ;; (a listener of the body sees it bubble)
    (clairn/script:add-lisp-listener
     window (clairn/dom:document-body (browser-document browser)) "click"
     (lambda (event)
       (push (list :body (clairn/script:event-property event "type")) seen)))
    (browser-event browser (list :mouse-down 20 20 1))
    (browser-event browser (list :mouse-up 20 20 1))
    (is-equal '((:body "click") ("click" 20 t)) seen)
    (is-equal #x008000 (rgb-of (pixel-at browser 10 10)))))

#-(and clysm (not clysm-native))
(deftest lisp-listeners-can-stop-and-be-removed
  (let* ((browser (lisp-browser "body { margin: 0 } #a { height: 50px }"))
         (div (add-box browser "a" "press"))
         (body (clairn/dom:document-body (browser-document browser)))
         (window (browser-window-of-page browser))
         (seen '())
         (stopper (lambda (event)
                    (push :div seen)
                    (clairn/script:event-stop-propagation event))))
    (browser-settle browser)
    (clairn/script:add-lisp-listener window div "click" stopper)
    (clairn/script:add-lisp-listener window body "click" (lambda (event)
                                                           (declare (ignore event))
                                                           (push :body seen)))
    (browser-event browser (list :mouse-down 20 20 1))
    (browser-event browser (list :mouse-up 20 20 1))
    (is-equal '(:div) seen)
    (clairn/script:remove-lisp-listener window div "click" stopper)
    (browser-event browser (list :mouse-down 20 20 1))
    (browser-event browser (list :mouse-up 20 20 1))
    (is-equal '(:body :div) seen)))

#-(and clysm (not clysm-native))
(deftest lisp-listeners-get-keys-of-the-focused-element
  (let* ((browser (lisp-browser "body { margin: 0 }"))
         (document (browser-document browser))
         (input (clairn/dom:make-element document "input"))
         (window (browser-window-of-page browser))
         (keys '()))
    (clairn/dom:append-child (clairn/dom:document-body document) input)
    (browser-settle browser)
    (clairn/script:add-lisp-listener window input "keydown"
                                     (lambda (event)
                                       (push (clairn/script:event-property event "key") keys)))
    (clairn/script:add-lisp-listener window input "input"
                                     (lambda (event)
                                       (declare (ignore event))
                                       (push (clairn/script:control-value input) keys)))
    (multiple-value-bind (x y) (clairn/browser/window::element-center browser input)
      (browser-event browser (list :mouse-down x y 1))
      (browser-event browser (list :mouse-up x y 1)))
    (browser-event browser (list :key :a))
    (browser-event browser (list :text "a"))
    (browser-event browser (list :key :return))
    (is (member "Enter" keys :test #'equal))
    (is (member "a" keys :test #'equal))))

#-(and clysm (not clysm-native))
(deftest lisp-calls-the-dom-interfaces-without-scripts
  (let* ((browser (lisp-browser "body { margin: 0 }"))
         (document (browser-document browser))
         (input (clairn/dom:make-element document "input"))
         (dialog (clairn/dom:make-element document "dialog"))
         (window (browser-window-of-page browser)))
    (clairn/dom:append-child (clairn/dom:document-body document) input)
    (clairn/dom:append-child (clairn/dom:document-body document) dialog)
    (browser-settle browser)
    (clairn/script:set-dom-property window input "value" "hello")
    (is-equal "hello" (clairn/script:dom-property window input "value"))
    (is-equal "hello" (clairn/script:control-value input))
    (clairn/script:set-dom-property window input "disabled" t)
    (is-equal t (clairn/script:dom-property window input "disabled"))
    (clairn/script:set-dom-property window input "disabled" nil)
    (is-equal nil (clairn/script:dom-property window input "disabled"))
    (clairn/script:dom-call window input "focus")
    (is (eq input (clairn/script:focused-element window)))
    (is-equal nil (clairn/dom:get-attribute dialog "open"))
    (clairn/script:dom-call window dialog "showModal")
    (is-equal "" (clairn/dom:get-attribute dialog "open"))
    (clairn/script:dom-call window dialog "close")
    (is-equal nil (clairn/dom:get-attribute dialog "open"))))

#-(and clysm (not clysm-native))
(deftest lisp-reads-the-objects-that-dom-methods-give
  ;; (the rect of getBoundingClientRect, read with DOM-PROPERTY)
  (let* ((browser (lisp-browser "body { margin: 0 } #a { margin: 10px; width: 50px; height: 20px }"))
         (div (add-box browser "a"))
         (window (browser-window-of-page browser)))
    (browser-settle browser)
    (let ((rect (clairn/script:dom-call window div "getBoundingClientRect")))
      (is rect)
      (is-equal 10 (clairn/script:dom-property window rect "x"))
      (is-equal 10 (clairn/script:dom-property window rect "y"))
      (is-equal 50 (clairn/script:dom-property window rect "width"))
      (is-equal 20 (clairn/script:dom-property window rect "height")))))
