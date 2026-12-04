;;;; Tests of native elements (src/native-element.lisp, src/browser/native.lisp;
;;;; docs/gui-engine.md 5.6): elements of the DOM that a Lisp object paints
;;;; and that get the events.  Laying out needs fonts: SBCL and the native
;;;; program only.

(defpackage :clairn-tests/browser/native-element
  (:use :cl :clairn.test)
  (:import-from :clairn/browser #:browser-document #:browser-draw #:browser-event #:browser-page
                               #:browser-settle #:browser-show-document #:browser-window-of-page
                               #:make-blank-document #:make-browser #:native-element-font
                               #:native-focused-element)
  (:import-from :clairn/native-element #:attach-native-element #:detach-native-element
                                      #:native-event #:native-intrinsic-size #:native-invalidate
                                      #:native-paint #:native-rect #:native-size-changed
                                      #:native-text)
  (:import-from :clairn/browser/scripting)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/script/element)
  (:import-from :clairn/script/interaction))

(in-package :clairn-tests/browser/native-element)

;;; An object that paints a rectangle of its color at 5, 5 (20 x 10) and
;;; one that goes out of its box, counts its paintings and keeps its events.
(defstruct (swatch (:constructor make-swatch (&key (color '(255 0 0)) size take)))
  color size take
  (paints 0) (sizes '()) (events '()))

(defmethod native-paint ((swatch swatch) width height)
  (incf (swatch-paints swatch))
  (push (list width height) (swatch-sizes swatch))
  (native-rect 5 5 20 10 (swatch-color swatch))
  ;; (clipped to the content box)
  (native-rect -50 60 400 10 (swatch-color swatch)))

(defmethod native-intrinsic-size ((swatch swatch))
  (let ((size (swatch-size swatch)))
    (and size (values (first size) (second size)))))

(defmethod native-event ((swatch swatch) event)
  (push event (swatch-events swatch))
  (swatch-take swatch))

(defun native-browser (sheet &optional (html ""))
  "A browser of 400x300 showing HTML (the body's inner HTML) styled by SHEET."
  (let ((browser (make-browser :width 400 :height 300))
        (document (make-blank-document)))
    (browser-show-document browser document :app-sheets (list sheet))
    (clairn.script:with-window ((browser-window-of-page browser))
      (clairn/script/element::set-inner-html (clairn.dom:document-body document) html))
    (browser-settle browser)
    browser))

(defun by-id (browser id)
  (clairn.dom:get-element-by-id (browser-document browser) id))

(defun draw (browser)
  (let ((canvas (clairn.platform:make-canvas 400 300)))
    (browser-draw browser canvas)
    canvas))

(defun rgb-at (canvas x y)
  (logand (aref (clairn.platform:canvas-pixels canvas) (+ (* y 400) x)) #xffffff))

(defun rect-of (element)
  (mapcar #'round (multiple-value-list (clairn.layout:element-rect element))))

(defun timing-count (browser name)
  (car (getf (clairn/browser/scripting::page-timings (browser-page browser)) name '(0))))

(defparameter *sheet*
  "body { margin: 0 }
   #n { display: block; margin: 10px; padding: 4px; border: 2px solid rgb(0, 255, 0);
        width: 120px; height: 80px }")

#-(and clysm (not clysm-native))
(deftest native-element-is-laid-out-by-css
  (let* ((browser (native-browser *sheet* "<div id=n><p>not shown</p></div><div id=after>x</div>"))
         (element (by-id browser "n"))
         (swatch (make-swatch)))
    (attach-native-element element swatch)
    (browser-settle browser)
    ;; (border box: margin 10, 120 + 2 * (4 + 2) wide)
    (is-equal '(10 10 132 92) (rect-of element))
    (is-equal '(120d0 80d0) (first (swatch-sizes swatch)))
    ;; its children have no boxes
    (is (null (clairn.dom:element-box (clairn.dom:first-element-child element))))
    (is-equal 112 (second (rect-of (by-id browser "after"))))
    ;; an ordinary element again
    (detach-native-element element)
    (browser-settle browser)
    (is (clairn.dom:element-box (clairn.dom:first-element-child element)))))

#-(and clysm (not clysm-native))
(deftest native-element-has-the-size-its-object-says
  (let* ((browser (native-browser "body { margin: 0 } span { display: inline-block; vertical-align: top }"
                                  "<div><span id=n></span><span id=m></span></div><div id=after>x</div>"))
         (element (by-id browser "n"))
         (other (by-id browser "m"))
         (swatch (make-swatch :size '(50 30))))
    (attach-native-element element swatch)
    (attach-native-element other (make-swatch))
    (browser-settle browser)
    (is-equal '(0 0 50 30) (rect-of element))
    ;; (no natural size: 300 x 150, as a replaced element)
    (is-equal '(300 150) (cddr (rect-of other)))
    (setf (swatch-size swatch) '(70 40))
    (native-size-changed element)
    (browser-settle browser)
    (is-equal '(0 0 70 40) (rect-of element))
    (is-equal '(70 0) (subseq (rect-of other) 0 2))))

#-(and clysm (not clysm-native))
(deftest native-element-paints-in-its-content-box
  (let* ((browser (native-browser *sheet* "<div id=n></div>"))
         (element (by-id browser "n")))
    (attach-native-element element (make-swatch))
    (browser-settle browser)
    (let ((canvas (draw browser)))
      ;; content box at 16, 16: the rectangle at 21..41, 21..31
      (is-equal #xff0000 (rgb-at canvas 22 22))
      (is-equal #xff0000 (rgb-at canvas 40 30))
      (is-equal #xffffff (rgb-at canvas 20 22))
      (is-equal #xffffff (rgb-at canvas 22 32))
      ;; the border of the element, painted by CSS
      (is-equal #x00ff00 (rgb-at canvas 11 50))
      ;; the band of y 76..86 is clipped to the content box (x 16..136)
      (is-equal #xff0000 (rgb-at canvas 17 80))
      (is-equal #xff0000 (rgb-at canvas 135 80))
      (is-equal #xffffff (rgb-at canvas 14 80))
      (is-equal #xffffff (rgb-at canvas 145 80))
      (is-equal #xffffff (rgb-at canvas 18 90)))))

#-(and clysm (not clysm-native))
(deftest native-element-is-under-a-popup
  (let* ((browser (native-browser (concatenate 'string *sheet*
                                               " #popup { position: absolute; left: 30px; top: 20px;
                                                  width: 50px; height: 40px; background: rgb(0, 0, 255) }")
                                  "<div id=n></div><div id=popup></div>"))
         (element (by-id browser "n"))
         (swatch (make-swatch)))
    (attach-native-element element swatch)
    (browser-settle browser)
    (let ((canvas (draw browser)))
      (is-equal #xff0000 (rgb-at canvas 22 22))
      ;; (where the popup is, over the rectangle)
      (is-equal #x0000ff (rgb-at canvas 35 25)))
    ;; a press on the popup is not the native element's
    (browser-event browser (list :mouse-down 35 25 1))
    (browser-event browser (list :mouse-up 35 25 1))
    (is (null (swatch-events swatch)))))

#-(and clysm (not clysm-native))
(deftest native-element-gets-events-in-its-coordinates
  (let* ((browser (native-browser (concatenate 'string *sheet* " #field { margin: 10px }")
                                  "<div id=n></div><input id=field>"))
         (element (by-id browser "n"))
         (swatch (make-swatch :take t)))
    (attach-native-element element swatch)
    (browser-settle browser)
    (browser-event browser (list :mouse-move 30 40))
    (browser-event browser (list :mouse-down 30 40 1))
    (is (eq element (native-focused-element browser)))
    ;; (held: the moves outside of it and the release are its own)
    (browser-event browser (list :mouse-move 200 250))
    (browser-event browser (list :mouse-up 200 250 1))
    (browser-event browser (list :key :a nil nil nil))
    (browser-event browser (list :text "a"))
    (browser-event browser (list :mouse-move 50 60))
    (browser-event browser (list :wheel 0 30))
    (is-equal '((:mouse-move 14d0 24d0)
                (:focus)
                (:mouse-down 14d0 24d0 1 1 nil nil nil nil)
                (:mouse-move 184d0 234d0)
                (:mouse-up 184d0 234d0 1 nil nil nil nil)
                (:key :a nil nil nil)
                (:text "a")
                (:mouse-move 34d0 44d0)
                (:wheel 0 30 34d0 44d0))
              (reverse (swatch-events swatch)))
    ;; a press elsewhere takes the focus away
    (multiple-value-bind (x y) (clairn/browser/window::element-center browser (by-id browser "field"))
      (browser-event browser (list :mouse-down x y 1))
      (browser-event browser (list :mouse-up x y 1)))
    (is (null (native-focused-element browser)))
    (is-equal '(:blur) (first (swatch-events swatch)))
    ;; the keys are then the page's: they reach the input
    (browser-event browser (list :text "z"))
    (is-equal "z" (clairn.script:control-value (by-id browser "field")))))

(defmethod clairn.native-element:native-caret-rect ((swatch swatch))
  (and (swatch-take swatch) (list 7 3 1 12)))

(deftest native-element-gets-the-text-composed
  ;; (what an input method composes comes before what it commits; the
  ;; object says where its caret is, for the input method's candidates)
  (let* ((browser (native-browser *sheet* "<div id=n></div>"))
         (element (by-id browser "n"))
         (swatch (make-swatch :take t)))
    (attach-native-element element swatch)
    (browser-settle browser)
    (browser-event browser (list :mouse-down 30 40 1))
    (browser-event browser (list :mouse-up 30 40 1))
    (setf (swatch-events swatch) '())
    (browser-event browser (list :text-editing "か" 1 0))
    (browser-event browser (list :text-editing "" 0 0))
    (browser-event browser (list :text "か"))
    (is-equal '((:text-editing "か" 1 0) (:text-editing "" 0 0) (:text "か"))
              (reverse (swatch-events swatch)))
    (multiple-value-bind (x y) (clairn.layout:element-rect element)
      ;; (the content box: inside a border of 2px and a padding of 4px)
      (is-equal (list (round (+ x 6 7)) (round (+ y 6 3)) 1 12)
                (clairn/browser/window::text-input-caret browser)))))

(deftest native-element-loses-the-keys-to-a-focused-field
  ;; (a field that the program focuses, as the input of a palette that a
  ;; key in the native element opened, takes the keys)
  (let* ((browser (native-browser *sheet* "<div id=n></div><input id=field>"))
         (element (by-id browser "n"))
         (swatch (make-swatch :take t)))
    (attach-native-element element swatch)
    (browser-settle browser)
    (browser-event browser (list :mouse-down 30 40 1))
    (browser-event browser (list :mouse-up 30 40 1))
    (is (eq element (native-focused-element browser)))
    (let ((clairn.script:*window* (browser-window-of-page browser)))
      (clairn/script/interaction::focus-element-1 (by-id browser "field")))
    (is (null (native-focused-element browser)))
    (browser-event browser (list :text "z"))
    (is-equal "z" (clairn.script:control-value (by-id browser "field")))))

(deftest native-element-focused-by-the-program
  ;; ((setf native-focused-element): as a press, without one; the field
  ;; focused before loses the focus, and the keys are the object's)
  (let* ((browser (native-browser *sheet* "<div id=n></div><div id=m></div><input id=field>"))
         (element (by-id browser "n"))
         (other (by-id browser "m"))
         (swatch (make-swatch :take t))
         (swatch-2 (make-swatch :take t))
         (window (browser-window-of-page browser))
         (blurs 0))
    (attach-native-element element swatch)
    (attach-native-element other swatch-2)
    (browser-settle browser)
    (clairn.script:focus-element window (by-id browser "field"))
    (clairn.script:add-lisp-listener window (by-id browser "field") "blur"
                                     (lambda (event) (declare (ignore event)) (incf blurs)))
    (is (eq element (setf (native-focused-element browser) element)))
    (is (eq element (native-focused-element browser)))
    (is (null (clairn.script:focused-element window)))
    (is-equal 1 blurs)
    (browser-event browser (list :text "a"))
    (is-equal '((:text "a") (:focus)) (swatch-events swatch))
    (is-equal "" (clairn.script:control-value (by-id browser "field")))
    ;; (again: nothing happens)
    (setf (native-focused-element browser) element)
    (is-equal '((:text "a") (:focus)) (swatch-events swatch))
    ;; to another
    (setf (native-focused-element browser) other)
    (is (eq other (native-focused-element browser)))
    (is-equal '(:blur) (first (swatch-events swatch)))
    (is-equal '((:focus)) (swatch-events swatch-2))
    ;; to none
    (is (null (setf (native-focused-element browser) nil)))
    (is (null (native-focused-element browser)))
    (is-equal '(:blur) (first (swatch-events swatch-2)))
    ;; (only a native element of the page)
    (is (handler-case (progn (setf (native-focused-element browser) (by-id browser "field")) nil)
          (error () t)))))

#-(and clysm (not clysm-native))
(deftest native-element-events-not-taken-go-on
  ;; (an object that does not take an event: the page gets it, its
  ;; listeners of Lisp too)
  (let* ((browser (native-browser *sheet* "<div id=n></div>"))
         (element (by-id browser "n"))
         (swatch (make-swatch :take nil))
         (clicks 0))
    (attach-native-element element swatch)
    (browser-settle browser)
    (clairn.script:add-lisp-listener (browser-window-of-page browser) element "click"
                                     (lambda (event) (declare (ignore event)) (incf clicks)))
    (browser-event browser (list :mouse-down 30 40 1))
    (browser-event browser (list :mouse-up 30 40 1))
    (is-equal 1 clicks)
    (is-equal 3 (length (swatch-events swatch)))))

(defun lines-html (n)
  (with-output-to-string (out)
    (write-string "<div class=lines>" out)
    (dotimes (i n)
      (if (= i 20)
          (write-string "<div id=n class=line></div>" out)
          (format out "<div class=line>line ~D</div>" i)))
    (write-string "</div>" out)))

#-(and clysm (not clysm-native))
(deftest native-element-paints-again-alone
  (let* ((browser (native-browser "body { margin: 0; font: 10px/12px monospace }
                                   .line { height: 12px } #n { display: block; width: 100px }"
                                  (lines-html 40)))
         (element (by-id browser "n"))
         (swatch (make-swatch)))
    (attach-native-element element swatch)
    (browser-settle browser)
    ;; (the line at y 240: the rectangle at 5, 245)
    (is-equal #xff0000 (rgb-at (draw browser) 10 246))
    (let ((items (clairn.browser:page-display-list (browser-page browser)))
          (layouts (timing-count browser :layout))
          (paints (timing-count browser :paint))
          (painted (swatch-paints swatch)))
      ;; the page painted again for another reason: the object's items are kept
      (clairn/browser/scripting::page-invalidate (browser-page browser) :paint nil)
      (browser-settle browser)
      (is-equal painted (swatch-paints swatch))
      ;; its picture changes
      (setf (swatch-color swatch) '(0 0 255))
      (native-invalidate element)
      (is (browser-settle browser))
      (is-equal (1+ painted) (swatch-paints swatch))
      (is-equal layouts (timing-count browser :layout))
      (is-equal (+ paints 2) (timing-count browser :paint))
      (is-equal #x0000ff (rgb-at (draw browser) 10 246))
      ;; the other lines painted what they had painted: the same items
      (let ((new (clairn.browser:page-display-list (browser-page browser)))
            (texts (remove-if-not (lambda (item) (eq (svref item 0) :text)) items)))
        (is (= 39 (length texts)))
        (is (every (lambda (item) (find item new :test #'eq)) texts))))))

;;; native-element-font is clairn.native-element's (a program that depends on
;;; clairn/native-element only uses it), with its old name in clairn.browser.
(deftest native-element-font-is-in-native-element
  (is (eq 'native-element-font
          (find-symbol "NATIVE-ELEMENT-FONT" "CLAIRN.NATIVE-ELEMENT")))
  (is (eq :external (nth-value 1 (find-symbol "NATIVE-ELEMENT-FONT" "CLAIRN.NATIVE-ELEMENT")))))

;;; An object that writes "MMMM" with a font, and keeps its width.
(defstruct label font width)

(defmethod native-paint ((label label) width height)
  (declare (ignore width height))
  (setf (label-width label) (native-text 0 30 "MMMM" (label-font label) '(0 0 0))))

#-(and clysm (not clysm-native))
(deftest native-element-draws-text-with-the-font-of-css
  (let* ((browser (native-browser "body { margin: 0 } #n { width: 200px; height: 40px;
                                    font: 20px monospace; color: rgb(0, 0, 0) }"
                                  "<div id=n></div>"))
         (element (by-id browser "n"))
         (object (make-label :font (native-element-font element)))
         (font (label-font object)))
    (attach-native-element element object)
    (browser-settle browser)
    (let ((width (label-width object)))
      (is (< 30 width 70))
      (is-equal 20d0 (clairn.platform:font-size font))
      ;; (some ink of the glyphs within their run)
      (let ((canvas (draw browser)))
        (is (loop for x from 0 below (ceiling width)
                  thereis (loop for y from 10 below 32
                                thereis (/= #xffffff (rgb-at canvas x y)))))
        (is (loop for x from (+ (ceiling width) 2) below 200
                  never (loop for y from 0 below 40
                              thereis (/= #xffffff (rgb-at canvas x y)))))))))
