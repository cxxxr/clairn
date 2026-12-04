;;;; Native elements (docs/gui-engine.md 5.6).
;;;;
;;;; A native element is an element of the DOM (a <div>, a custom tag)
;;;; that a Lisp object draws: ATTACH-NATIVE-ELEMENT gives the element the
;;;; object.  The element is then laid out as a replaced element (as an
;;;; <img>): CSS gives it its size and its place, from the size that the
;;;; object says it has (NATIVE-INTRINSIC-SIZE) when CSS does not set it;
;;;; its children are not shown.  When the page is painted, the object puts
;;;; the items of its picture (NATIVE-PAINT) into the display list of the
;;;; page, in the coordinates of the content box of the element, clipped to
;;;; it: what is painted after it (a popup positioned over it) is drawn
;;;; over it, as over any other box.  The events of the user in the element
;;;; (and the keys while it has the focus) go to NATIVE-EVENT, in the same
;;;; coordinates.
;;;;
;;;; The items are kept: the object is asked for them again only when it
;;;; says that its picture changed (NATIVE-INVALIDATE: the page is painted
;;;; again, not laid out, and the boxes around keep what they painted) or
;;;; when its size changes.  NATIVE-SIZE-CHANGED: the size it says it has
;;;; changed, the part of the page around it is laid out again.
;;;;
;;;; The browser that shows the document of the element is told of these
;;;; through a function that it puts in the plist of the document
;;;; (:NATIVE-HOOK, a function of a kind, :paint or :size, and the element):
;;;; it makes the boxes around the element forget the items they kept.

(defpackage :clairn/native-element
  (:nicknames :clairn.native-element)
  (:use :cl :clairn.util)
  (:import-from :clairn.dom #:node-plist #:node-document #:element-p)
  (:import-from :clairn.css #:make-color #:color-p)
  (:import-from :clairn.platform)
  (:import-from :clairn/layout/box #:style-font)
  (:export #:attach-native-element #:detach-native-element #:native-object #:native-element-p
           #:native-invalidate #:native-size-changed
           #:native-paint #:native-intrinsic-size #:native-event #:native-caret-rect
           #:*native-items* #:native-item #:native-rect #:native-rrect #:native-border
           #:native-text #:native-image #:native-clip #:native-unclip #:native-font
           #:native-element-font #:native-color
           #:native-element-items #:paint-native-element))

(in-package :clairn/native-element)

;;; ---- the protocol

(defgeneric native-paint (object width height)
  (:documentation "Put the items of the picture of OBJECT, whose element has a
content box of WIDTH x HEIGHT px, into the display list: with NATIVE-RECT,
NATIVE-TEXT ... (or NATIVE-ITEM), in px from the top left corner of the
content box.  What goes outside the box is clipped.")
  (:method (object width height)
    (declare (ignore object width height))
    nil))

(defgeneric native-intrinsic-size (object)
  (:documentation "The natural width and height (px) of OBJECT, used where CSS
does not set the size of its element (as those of an image), or NIL:
then 300 x 150, as an element without a natural size.  Either may be NIL.")
  (:method (object)
    (declare (ignore object))
    nil))

(defgeneric native-caret-rect (object)
  (:documentation "Where the caret of OBJECT is, while its element has the focus:
\(x y w h), px from the top left corner of the content box, or NIL.  An
input method shows its candidates there.")
  (:method (object)
    (declare (ignore object))
    nil))

(defgeneric native-event (object event)
  (:documentation "OBJECT gets EVENT, a list:
  (:mouse-down x y button count ctrl shift alt meta)
  (:mouse-up x y button ctrl shift alt meta)
  (:mouse-move x y)          the pointer moved over the element (or anywhere
                             while a button pressed on it is held)
  (:wheel dx dy x y)         DX, DY: px to scroll (positive: right, down)
  (:key name ctrl alt shift) NAME a keyword, as the window gives it: a
                             key that types a character is named by that
                             character without Shift (:A, :|1|, :|,|, :/;
                             Shift+, is :|,| with SHIFT true), the others
                             :return, :escape, :left, :page-up, :f1 to :f12
                             ...  A letter comes as a key always (with the
                             :text it types); a digit or a sign only with
                             Ctrl or Alt (else only its :text)
  (:text string)             text typed (or committed by an input method)
  (:text-editing string start length)
                             what an input method composes (its preedit),
                             not typed yet: the object draws it (\"\": it has
                             nothing now, as when it was canceled); from
                             START (characters), LENGTH are the clause it
                             converts (-1: not given).  The text it commits
                             comes as (:text string) after.
  (:focus) (:blur)           the keys come, or stop coming, to it
X, Y: px from the top left corner of the content box of the element.  The
keys and the text come while the element has the focus (it gets it when
it is pressed).  True when OBJECT took the event: the browser then does
not do what it would do with it (select text, scroll, its shortcuts).")
  (:method (object event)
    (declare (ignore object event))
    nil))

;;; ---- elements and their objects

(defun native-object (element)
  "The object of the native element ELEMENT, or NIL."
  (and (element-p element) (getf (node-plist element) :native-object)))

(defun native-element-p (element)
  "True when ELEMENT is a native element."
  (and (native-object element) t))

(defun notify-browser (element kind)
  (let* ((document (node-document element))
         (hook (and document (getf (node-plist document) :native-hook))))
    (when hook (funcall hook kind element))))

(defun attach-native-element (element object)
  "Make ELEMENT a native element drawn by OBJECT (in place of the object it
had).  The part of the page around it is laid out again.  ELEMENT."
  (setf (getf (node-plist element) :native-object) object)
  (remf (node-plist element) :native-items)
  (notify-browser element :size)
  element)

(defun detach-native-element (element)
  "Make ELEMENT an ordinary element again."
  (when (native-object element)
    (remf (node-plist element) :native-object)
    (remf (node-plist element) :native-items)
    (notify-browser element :size))
  element)

(defun native-invalidate (element)
  "The picture of the native element ELEMENT changed: it is painted again
(NATIVE-PAINT) when the page is, without laying out anything; the rest of
the page paints what it painted."
  (when (native-object element)
    (remf (node-plist element) :native-items)
    (notify-browser element :paint))
  nil)

(defun native-size-changed (element)
  "The size that the object of ELEMENT says it has (NATIVE-INTRINSIC-SIZE)
changed: the part of the page around ELEMENT is laid out again."
  (when (native-object element)
    (remf (node-plist element) :native-items)
    (notify-browser element :size))
  nil)

;;; ---- the items

(defvar *native-items* nil
  "While NATIVE-PAINT runs: the adjustable vector its items go to.")

(defun native-item (item)
  "Put ITEM, an item of the display list (see src/paint/paint.lisp) in the
coordinates of the content box, into the picture being painted."
  (vector-push-extend item *native-items*)
  item)

(defun native-color (color)
  "COLOR as the items have it: a color of clairn.css, or a list (r g b [a])
of 0-255 and an alpha from 0 to 1."
  (if (color-p color)
      color
      (destructuring-bind (r g b &optional (a 1)) color
        (make-color r g b a))))

(defun as-px (n) (coerce n 'double-float))

(defun native-rect (x y w h color)
  "A rectangle filled with COLOR (see NATIVE-COLOR)."
  (native-item (vector :rect (as-px x) (as-px y) (as-px w) (as-px h) (native-color color))))

(defun native-rrect (x y w h color radius)
  "A rectangle with corners rounded by RADIUS px, filled with COLOR."
  (let ((r (as-px radius)))
    (native-item (vector :rrect (as-px x) (as-px y) (as-px w) (as-px h) (native-color color)
                         (list r r r r)))))

(defun native-border (x y w h width color)
  "The solid border, WIDTH px wide, inside the rectangle X Y W H."
  (let ((width (as-px width)) (color (native-color color)))
    (native-item (vector :border (as-px x) (as-px y) (as-px w) (as-px h)
                         (list width width width width) (list color color color color)
                         (list :solid :solid :solid :solid)))))

(defun native-font (families size &key (weight 400) italic)
  "The font of the platform for FAMILIES, as a computed font-family is (a
list of names, and keywords for the generic families: (\"Noto Sans\"
:monospace)), at SIZE px."
  (clairn.platform:open-font families (as-px size) weight italic))

(defun native-element-font (element)
  "The font that the computed style of ELEMENT gives (to draw its text in
NATIVE-PAINT with what CSS says: font-family, font-size ...), or NIL when
it has no style."
  (let ((style (clairn.dom:element-style element)))
    (and style (style-font style))))

(defun native-text (x baseline string font color &key (start 0) (end (length string)))
  "The characters of STRING from START below END, drawn with FONT and COLOR
from X, on the line BASELINE.  The width they take (px)."
  (let ((ascent (clairn.platform:font-ascent font))
         (descent (clairn.platform:font-descent font))
         (width (clairn.platform:text-width font string start end))
         (baseline (as-px baseline)))
    (native-item (vector :text (as-px x) (- baseline ascent) width (+ ascent descent)
                         string start end font (native-color color) baseline))
    width))

(defun native-image (x y w h image)
  "IMAGE (of clairn.platform) drawn in the rectangle X Y W H."
  (native-item (vector :image (as-px x) (as-px y) (as-px w) (as-px h) image)))

(defun native-clip (x y w h)
  "What comes until the matching NATIVE-UNCLIP is clipped to X Y W H."
  (native-item (vector :clip (as-px x) (as-px y) (as-px w) (as-px h))))

(defun native-unclip ()
  (native-item (vector :unclip)))

;;; ---- painting (called by clairn.paint)

(defun native-element-items (element width height)
  "The items of the picture of the native ELEMENT for a content box of
WIDTH x HEIGHT: those it gave last time when it did not change since and
has the same size, else those that NATIVE-PAINT gives now.  A simple-vector."
  (let ((kept (getf (node-plist element) :native-items)))
    (if (and kept (= (svref kept 0) width) (= (svref kept 1) height))
        (svref kept 2)
        (let ((items (let ((*native-items* (make-array 16 :adjustable t :fill-pointer 0)))
                       (native-paint (native-object element) width height)
                       (coerce *native-items* 'simple-vector))))
          (setf (getf (node-plist element) :native-items) (vector width height items))
          items))))

(defun paint-native-element (element x y width height emit)
  "Put the picture of the native ELEMENT, whose content box is at X, Y (in
the coordinates of the display list) and WIDTH x HEIGHT, into the display
list: EMIT is called with each item."
  (when (and (plusp width) (plusp height))
    (funcall emit (vector :clip x y width height))
    (funcall emit (vector :origin x y 0d0 0d0))
    (loop for item across (native-element-items element width height)
          do (funcall emit item))
    (funcall emit (vector :unorigin))
    (funcall emit (vector :unclip))))
