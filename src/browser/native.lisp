;;;; Native elements in the browser (docs/gui-engine.md 5.6; the protocol
;;;; is src/native-element.lisp).
;;;;
;;;; The page tells the native elements of its document what it does with
;;;; them: what their objects ask for (painting again, laying out again)
;;;; reaches the page through the :NATIVE-HOOK of the document, and the
;;;; events of the user in them go to their objects (NATIVE-PAGE-EVENT)
;;;; before the page does anything with them.
;;;;
;;;; A native element gets the focus of the keys when it is pressed, and
;;;; loses it when something else is; a program gives it with
;;;; (SETF NATIVE-FOCUSED-ELEMENT).  While a button pressed on it is held,
;;;; the moves of the pointer and the release go to it wherever the pointer is.

(defpackage :clairn/browser/native
  (:use :cl :clairn.util)
  (:import-from :clairn/browser/loader #:install-native-hook #:page-boxes #:page-data
                #:page-document)
  (:import-from :clairn/browser/scripting #:note-layout-dirty #:page-invalidate #:request-redraw)
  (:import-from :clairn/browser/embedder #:browser-view-top)
  (:import-from :clairn/browser/window #:*pointer* #:browser-page #:browser-scroll-x
                #:browser-scroll-y #:browser-zoom #:click-count #:native-caret-window-rect
                #:native-element-font #:native-focused-element #:native-page-event #:node-at
                #:view-rect-in-window)
  (:import-from :clairn/browser/document #:browser-window-of-page)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout)
  (:import-from :clairn/layout/box)
  (:import-from :clairn/native-element)
  (:import-from :clairn/script))
(in-package :clairn/browser/native)

(defun install-native-hook (page)
  "Have what the objects of the native elements of PAGE's document ask for
done in PAGE."
  (let ((document (page-document page)))
    (when document
      (setf (getf (clairn.dom:node-plist document) :native-hook)
            (lambda (kind element)
              (native-element-changed page kind element))))))

(defun native-element-changed (page kind element)
  ;; (the boxes around it forget the items they kept: those of ELEMENT
  ;; are among them)
  (do ((box (clairn.dom:element-box element) (clairn.layout:box-parent box)))
      ((null box))
    (remf (clairn/layout/box::box-plist box) :paint-kept))
  (ecase kind
    (:paint (page-invalidate page :paint element))
    (:size
     (note-layout-dirty page element :native)
     (request-redraw page))))

(defun native-element-font (element)
  "The font that the computed style of ELEMENT gives (to draw its text in
NATIVE-PAINT with what CSS says: font-family, font-size ...), or NIL when
it has no style."
  (let ((style (clairn.dom:element-style element)))
    (and style (clairn.layout:style-font style))))

(defun native-element-at (node)
  "The native element that is NODE or around it, or NIL."
  (loop for n = node then (clairn.dom:node-parent n)
        while n
        when (clairn.native-element:native-element-p n)
          return n))

(defun native-local-point (browser element x y)
  "The point of the view X, Y in px from the top left corner of the
content box of ELEMENT."
  (let ((box (clairn.dom:element-box element))
        (sx (browser-scroll-x browser)) (sy (browser-scroll-y browser)))
    (if (null box)
        (values 0d0 0d0)
        (multiple-value-bind (bx by) (clairn.layout:element-rect element :scroll-x sx :scroll-y sy
                                                                          :transforms nil)
          (values (coerce (- (+ x sx) bx (clairn.layout:box-border-left box)
                             (clairn.layout:box-padding-left box))
                          'double-float)
                  (coerce (- (+ (- y (browser-view-top browser)) sy) by
                             (clairn.layout:box-border-top box) (clairn.layout:box-padding-top box))
                          'double-float))))))

(defun send-native-event (element event)
  (clairn.native-element:native-event (clairn.native-element:native-object element) event))

(defun native-focused-element (browser)
  "The native element of the page of BROWSER that has the focus of the keys, or NIL.
An element of the page focused since outside of it (a field that a script
focused) takes the focus from it: its object then gets (:blur)."
  (let* ((page (browser-page browser))
         (element (and page (getf (page-data page) :native-focus))))
    (if (and element (clairn.dom:connected-p element)
             (clairn.native-element:native-element-p element)
             ;; (an element of the page focused since, as a field that a
             ;; script focused, takes the keys)
             (let ((focused (and page (clairn.script:focused-element
                                       (browser-window-of-page browser)))))
               (or (null focused) (eq (native-element-at focused) element))))
        element
        (progn (when page (remf (page-data page) :native-focus))
               ;; (its object hears that the keys stopped coming to it)
               (when (and element (clairn.native-element:native-element-p element))
                 (send-native-event element (list :blur)))
               nil))))

(defun set-native-focus (browser element)
  "Give the focus of the keys to the native ELEMENT (NIL: to none).  The
element of the page focused outside of ELEMENT (a field) loses its focus,
as it does when something that cannot be focused is pressed: the keys
are ELEMENT's."
  (let ((window (and element (browser-page browser) (browser-window-of-page browser))))
    (when window
      (let ((focused (clairn.script:focused-element window)))
        (when (and focused (not (eq (native-element-at focused) element)))
          (clairn.script:blur-focused window)))))
  (let ((page (browser-page browser))
        (old (native-focused-element browser)))
    (unless (eq old element)
      (when page
        (if element
            (setf (getf (page-data page) :native-focus) element)
            (remf (page-data page) :native-focus)))
      (when old (send-native-event old (list :blur)))
      (when element (send-native-event element (list :focus))))))

(defun (setf native-focused-element) (element browser)
  "Give the focus of the keys to the native ELEMENT, an element of the
document of the page of BROWSER (NIL: to none): the keys and the text then
go to its object, which gets (:focus) (and the one that had it (:blur)),
as when it is pressed.  An element of the page that had the focus outside
of ELEMENT loses it.  ELEMENT."
  (when element
    (unless (and (clairn.native-element:native-element-p element)
                 (browser-page browser)
                 (eq (clairn.dom:node-document element) (page-document (browser-page browser)))
                 (clairn.dom:connected-p element))
      (error "~S is not a native element of the page of ~S" element browser)))
  (set-native-focus browser element)
  element)

(defun native-page-event (browser event)
  "Give EVENT (positions of the view) to the native element it is for, if
any.  Returns whether the object took it, and EVENT, which the browser
handles when it did not (the click count of a press is counted here)."
  (let ((page (browser-page browser)))
    (unless (and page (page-boxes page))
      (return-from native-page-event (values nil event)))
    (flet ((under (x y)
             (and (>= y (browser-view-top browser))
                  (native-element-at (node-at browser x y))))
           (local (element x y)
             (native-local-point browser element x y)))
      (case (first event)
        (:mouse-down
         (destructuring-bind (x y &optional (button 1) count ctrl shift alt meta) (rest event)
           (let ((element (under x y)))
             (set-native-focus browser element)
             (if (null element)
                 (values nil event)
                 (let ((count (or count (if (= button 1) (click-count x y) 1))))
                   (setf (getf (page-data page) :native-press) (cons element button))
                   (setf *pointer* (cons x y))
                   (multiple-value-bind (lx ly) (local element x y)
                     (values (send-native-event element (list :mouse-down lx ly button count
                                                              ctrl shift alt meta))
                             (list :mouse-down x y button count ctrl shift alt meta))))))))
        (:mouse-up
         (destructuring-bind (x y &optional (button 1) ctrl shift alt meta) (rest event)
           (let ((press (getf (page-data page) :native-press)))
             (if (and press (eql (cdr press) button))
                 (let ((element (car press)))
                   (remf (page-data page) :native-press)
                   (setf *pointer* (cons x y))
                   (multiple-value-bind (lx ly) (local element x y)
                     (values (send-native-event element (list :mouse-up lx ly button ctrl shift alt meta))
                             event)))
                 (values nil event)))))
        (:mouse-move
         (destructuring-bind (x y &rest modifiers) (rest event)
           (declare (ignore modifiers))
           (let* ((press (getf (page-data page) :native-press))
                  (element (if press (car press) (under x y))))
             (if element
                 (progn
                   (setf *pointer* (cons x y))
                   (multiple-value-bind (lx ly) (local element x y)
                     (values (send-native-event element (list :mouse-move lx ly)) event)))
                 (values nil event)))))
        (:wheel
         (destructuring-bind (dx dy &optional ctrl) (rest event)
           (let ((element (and (not ctrl) *pointer* (under (car *pointer*) (cdr *pointer*)))))
             (if element
                 (let ((zoom (browser-zoom browser)))
                   (multiple-value-bind (lx ly) (local element (car *pointer*) (cdr *pointer*))
                     (values (send-native-event element (list :wheel (/ dx zoom) (/ dy zoom) lx ly))
                             event)))
                 (values nil event)))))
        ((:key :text :text-editing)
         (let ((element (native-focused-element browser)))
           (values (and element (send-native-event element event)) event)))
        (t (values nil event))))))

(defun native-caret-window-rect (browser element)
  "The caret of the native ELEMENT (NATIVE-CARET-RECT) in window px: (x y
w h), or NIL."
  (let ((rect (clairn.native-element:native-caret-rect
               (clairn.native-element:native-object element)))
        (box (clairn.dom:element-box element)))
    (when (and rect box)
      (destructuring-bind (x y w h) rect
        (let ((sx (browser-scroll-x browser)) (sy (browser-scroll-y browser)))
          (multiple-value-bind (bx by) (clairn.layout:element-rect element :scroll-x sx :scroll-y sy
                                                                            :transforms nil)
            (view-rect-in-window
             browser
             (+ (- bx sx) (clairn.layout:box-border-left box) (clairn.layout:box-padding-left box) x)
             (+ (- by sy) (browser-view-top browser)
                (clairn.layout:box-border-top box) (clairn.layout:box-padding-top box) y)
             w h)))))))
