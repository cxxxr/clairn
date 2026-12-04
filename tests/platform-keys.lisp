;;;; Tests of the names of the keys that the window gives (:key name ctrl
;;;; alt shift): SDL's key codes (src/platform/sbcl-window.lisp) and the DOM's
;;;; keyboard events (src/platform/clysm-canvas.lisp) have the same names.

(defpackage :clairn-tests/platform-keys
  (:use :cl :clairn.test)
  (:import-from :clairn/platform))

(in-package :clairn-tests/platform-keys)

#+(or sbcl clysm-native)
(deftest sdl-key-names
  (flet ((name (sym) (clairn/platform/sbcl-window::sdl-key-name sym)))
    (is (eq :a (name 97)))
    (is (eq :return (name 13)))
    ;; digits and signs: their characters without Shift
    (is (eq :|1| (name 49)))
    (is (eq :|0| (name 48)))
    (is (eq :|,| (name 44)))
    (is (eq :|.| (name 46)))
    (is (eq :/ (name 47)))
    (is (eq :|;| (name 59)))
    (is (eq :[ (name 91)))
    (is (eq := (name 61)))
    ;; F1 to F12
    (is (eq :f1 (name #x4000003A)))
    (is (eq :f3 (name #x4000003C)))
    (is (eq :f12 (name #x40000045)))
    ;; the keypad
    (is (eq :+ (name #x40000057)))
    (is (eq :|5| (name #x4000005D)))
    (is (eq :|0| (name #x40000062)))
    (is (null (name #x40000046)))))

#+(or sbcl clysm-native)
(deftest sdl-key-events
  ;; a digit or a sign is a key only with Ctrl or Alt (else it is text); the
  ;; letters and the function keys always are
  (flet ((key-p (sym mod)
           (clairn/platform/sbcl-window::key-event-p (clairn/platform/sbcl-window::sdl-key-name sym) mod)))
    (is (not (key-p 44 0)))
    (is (not (key-p 44 #x0001)))         ; Shift
    (is (key-p 44 #x0100))               ; Alt
    (is (key-p 47 #x0040))               ; Ctrl
    (is (key-p 61 #x0080))               ; Ctrl (right)
    (is (not (key-p 49 0)))
    (is (key-p 49 #x0200))
    (is (key-p 97 0))
    (is (key-p #x4000003C 0))
    (is (not (key-p #x40000046 #x0040)))))

#+(and clysm (not clysm-native))
(deftest dom-key-names
  (flet ((name (key &optional code shift) (clairn/platform/clysm-canvas::dom-key-name key code shift)))
    (is (eq :a (name "a" "KeyA")))
    (is (eq :a (name "A" "KeyA" t)))
    (is (eq :return (name "Enter" "Enter")))
    (is (eq :|1| (name "1" "Digit1")))
    (is (eq :|,| (name "," "Comma")))
    (is (eq :/ (name "/" "Slash")))
    ;; with Shift: the key's character without Shift, as SDL's
    (is (eq :|,| (name "<" "Comma" t)))
    (is (eq :|1| (name "!" "Digit1" t)))
    (is (eq := (name "+" "Equal" t)))
    (is (eq :+ (name "+" "NumpadAdd")))
    ;; a key the table does not know: the character typed
    (is (eq :|@| (name "@" "Unknown" t)))
    (is (eq :f1 (name "F1" "F1")))
    (is (eq :f12 (name "F12" "F12")))
    (is (null (name "F13" "F13")))
    (is (null (name "Shift" "ShiftLeft")))))
