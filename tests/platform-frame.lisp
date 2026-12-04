;;;; Tests of the frame that Clairn draws on its windows on GNOME's Wayland
;;;; (src/platform/window-frame.lisp): what the pointer does where, and the
;;;; title bar drawn.

(defpackage :clairn-tests/platform-frame
  (:use :cl :clairn/test)
  (:import-from :clairn/platform))

(in-package :clairn-tests/platform-frame)

#+(or sbcl clysm-native)
(deftest frame-hit-areas
  (let ((frame (clairn/platform/window-frame:make-frame :title "t")))
    (flet ((hit (x y &rest keys)
             (apply #'clairn/platform/window-frame:frame-hit frame 800 600 x y keys)))
      ;; the edges and the corners resize
      (is (eq :resize-left (hit 0 300)))
      (is (eq :resize-right (hit 799 300)))
      (is (eq :resize-top (hit 400 0)))
      (is (eq :resize-bottom (hit 400 599)))
      (is (eq :resize-top-left (hit 2 2)))
      ;; (near a corner along an edge: from the corner)
      (is (eq :resize-top-left (hit 10 1)))
      (is (eq :resize-top-right (hit 798 10)))
      (is (eq :resize-bottom-right (hit 797 598)))
      (is (eq :resize-bottom-left (hit 1 590)))
      ;; the title bar moves the window, but not on its buttons
      (is (eq :draggable (hit 400 20)))
      (is (eq :normal (hit (- 800 8 12) 18)))
      ;; the content
      (is (eq :normal (hit 400 300)))
      (is (eq :normal (hit 400 37)))
      ;; maximized: no edges
      (setf (clairn/platform/window-frame:frame-maximized frame) t)
      (is (eq :draggable (hit 400 0)))
      (is (eq :normal (hit 0 300)))
      ;; filling the screen: no frame at all
      (is (eq :normal (hit 400 20 :fullscreen t))))))

#+(or sbcl clysm-native)
(deftest frame-buttons
  (flet ((at (x y) (clairn/platform/window-frame:frame-button-at 800 x y)))
    ;; from the right: close, maximize, minimize, 24 px wide, 10 px apart
    (is (eq :close (at 780 18)))
    (is (eq :close (at 768 6)))
    (is (eq :maximize (at 746 18)))
    (is (eq :minimize (at 712 18)))
    (is (null (at 760 18)))
    (is (null (at 780 2)))
    (is (null (at 400 18)))))

#+(or sbcl clysm-native)
(deftest frame-title-place
  (let ((font (clairn/platform/common:open-font '(:sans-serif) 14 700 nil)))
    ;; centred on the window
    (multiple-value-bind (shown x)
        (clairn/platform/window-frame:frame-title-x font "Clairn" 800)
      (is (equal "Clairn" shown))
      (is (< (abs (- (+ x (/ (clairn/platform/common:text-width font shown) 2)) 400)) 1)))
    ;; too long: cut, and left of the buttons
    (let ((long (format nil "~{~A~}" (make-list 40 :initial-element "title "))))
      (multiple-value-bind (shown x)
          (clairn/platform/window-frame:frame-title-x font long 400)
        (is (< (length shown) (length long)))
        (is (char= #\… (char shown (1- (length shown)))))
        (is (<= (+ x (clairn/platform/common:text-width font shown)) (- 400 8 (* 3 24) (* 3 10))))
        (is (>= x 8))))))

#+(or sbcl clysm-native)
(deftest frame-drawn
  (let ((canvas (clairn/platform/common:make-canvas 400 37))
        (frame (clairn/platform/window-frame:make-frame :title "")))
    (flet ((gray (x y)
             (ldb (byte 8 0) (aref (clairn/platform/common:canvas-pixels canvas) (+ x (* y 400))))))
      (clairn/platform/window-frame:draw-frame canvas frame 400)
      (is (= 235 (gray 100 10)))
      ;; the line below it
      (is (= 214 (gray 100 36)))
      ;; a button: a darker disc
      (let ((disc (gray (- 400 8 12) 10)))
        (is (< disc 235))
        ;; darker under the pointer
        (setf (clairn/platform/window-frame:frame-hover frame) :close)
        (clairn/platform/window-frame:draw-frame canvas frame 400)
        (is (< (gray (- 400 8 12) 10) disc)))
      ;; paler when the window does not have the keyboard
      (setf (clairn/platform/window-frame:frame-active frame) nil)
      (clairn/platform/window-frame:draw-frame canvas frame 400)
      (is (= 246 (gray 100 10))))))

#+(or sbcl clysm-native)
(deftest frame-content-coordinates
  ;; a window with Clairn's frame: its handler gets the events of the mouse
  ;; and of drops at x, y of the content, below the title bar; a press on
  ;; the title bar is the frame's (no SDL window: SDL only for the state
  ;; of the modifier keys)
  (clairn/platform/sbcl-window::ensure-sdl)
  (let* ((events '())
         (window (clairn/platform/sbcl-window::%make-os-window
                  :handler (lambda (event canvas)
                             (declare (ignore canvas))
                             (push event events)
                             nil)
                  :canvas (clairn/platform/common:make-canvas 300 200)
                  :state :open
                  :frame (clairn/platform/window-frame:make-frame :title "t"))))
    (flet ((send (type x y &optional (button 1))
             (cffi:with-foreign-object (event :uint8 128)
               (dotimes (i 128) (setf (cffi:mem-aref event :uint8 i) 0))
               (setf (cffi:mem-ref event :uint32 0) type
                     (cffi:mem-ref event :uint8 24) button
                     (cffi:mem-ref event :uint8 26) 1
                     (cffi:mem-ref event :float 28) (float x 1.0)
                     (cffi:mem-ref event :float 32) (float y 1.0))
               (clairn/platform/sbcl-window::handle-sdl-event event window))))
      (is (= 37 (clairn/platform/sbcl-window::frame-top window)))
      (send #x400 10 50)
      (is (equal '(:mouse-move 10 13) (subseq (first events) 0 3)))
      (send #x401 20 100)
      (is (equal '(:mouse-down 20 63 1 1) (subseq (first events) 0 5)))
      (send #x402 20 100)
      (is (equal '(:mouse-up 20 63 1) (subseq (first events) 0 4)))
      ;; a drag that ends up over the title bar
      (send #x402 10 5)
      (is (equal '(:mouse-up 10 -32 1) (subseq (first events) 0 4)))
      ;; pressed on the title bar (away from its buttons): not the handler's
      (setf events '())
      (send #x401 100 20 2)
      (is (null events)))))
