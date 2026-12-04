;;;; OpaqueRange: a range in the value of a text control (input, textarea),
;;;; after the proposal of whatwg/html#11478 (tentative, as the WPT tests
;;;; dom/ranges/tentative/OpaqueRange-*.html have it).  It is an
;;;; AbstractRange whose containers are hidden (undefined): only the offsets
;;;; (UTF-16 units of the value) show.  It follows the changes of the value
;;;; as a live range follows the changes of a text node (replace data):
;;;; setRangeText and the user's editing move its boundaries, an assignment
;;;; to value that changes it collapses it to 0.  It is disconnected (0, 0,
;;;; and it no longer follows anything) by disconnect(), when its element is
;;;; removed from its parent (with an ancestor too), and when the type of
;;;; its input changes.

(defpackage :clairn/script/opaque-range
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:host #:host-control-text-rects #:host-flush-layout #:wdata)
  (:import-from :clairn/script/binding #:definterface #:dom-throw #:jbool #:js-list #:unwrap
                #:unwrap-node #:wclass)
  (:import-from :clairn/script/events #:node-host)
  (:import-from :clairn/script/node #:disconnect-opaque-ranges #:opaque-ranges-node-removed)
  (:import-from :clairn/script/element #:make-dom-rect #:viewport-rects)
  (:import-from :clairn/script/html #:control-value #:create-value-range #:dom-range-js
                #:html-named-p #:input-type #:opaque-ranges-replaced #:opaque-ranges-value-set)
  (:import-from :clairn/script/window #:defnative)
  (:import-from :clairn/script/range #:dom-range #:dom-range-end-offset #:dom-range-p
                #:dom-range-start-node #:dom-range-start-offset #:range-client-rects
                #:range-collapsed-p)
  (:import-from :clairn/dom #:connected-p #:contains-p #:document-p #:element #:element-box #:node
                #:node-plist #:node-root)
  (:import-from :clairn/js #:js-array-p #:js-array-to-list #:js-string #:make-host-object
                #:value-to-number)
  (:export #:opaque-ranges-value-changed))
(in-package :clairn/script/opaque-range)

(defstruct (opaque-range (:include dom-range))
  (element nil))

(defparameter +value-range-input-types+ '("text" "search" "url" "tel" "password")
  "The input types whose value can have OpaqueRanges (those to which the
selection API applies).")

(defun value-range-control-p (element)
  (or (html-named-p element "textarea")
      (and (html-named-p element "input")
           (member (input-type element) +value-range-input-types+ :test #'string=))))

(defun opaque-ranges-of (element)
  (getf (node-plist element) :opaque-ranges))

(defun create-value-range (element start end)
  (unless (value-range-control-p element)
    (dom-throw "NotSupportedError" "createValueRange is not supported for this element"))
  (let ((n (length (js-string (control-value element)))))
    (when (or (> start n) (> end n))
      (dom-throw "IndexSizeError" "The offsets ~D and ~D are out of the value (~D)" start end n))
    (let ((r (make-opaque-range :element element :start-offset start
                                :end-offset (max start end))))
      (setf (dom-range-js r) (make-host-object (wclass "OpaqueRange") r))
      (unless (opaque-ranges-of element)
        (pushnew element (wdata :opaque-elements)))
      (push r (getf (node-plist element) :opaque-ranges))
      r)))

(defun opaque-range-disconnect (r)
  (let ((element (opaque-range-element r)))
    (when element
      (setf (opaque-range-element r) nil
            (dom-range-start-offset r) 0
            (dom-range-end-offset r) 0)
      (let ((rest (remove r (opaque-ranges-of element))))
        (if rest
            (setf (getf (node-plist element) :opaque-ranges) rest)
            (progn
              (remf (node-plist element) :opaque-ranges)
              (setf (wdata :opaque-elements) (remove element (wdata :opaque-elements)))))))))

(defun disconnect-opaque-ranges (element)
  (dolist (r (opaque-ranges-of element))
    (opaque-range-disconnect r)))

(defun opaque-ranges-node-removed (child)
  "CHILD was removed from its parent: the ranges of the controls in it are
disconnected."
  (dolist (element (wdata :opaque-elements))
    (when (or (eq element child) (contains-p child element))
      (disconnect-opaque-ranges element))))

(defun opaque-ranges-replaced (element offset count added)
  "COUNT units of the value of ELEMENT from OFFSET were replaced by ADDED
units: its ranges move as live ranges do in a text node (DOM, replace data)."
  (flet ((adjust (o)
           (cond ((<= o offset) o)
                 ((<= o (+ offset count)) offset)
                 (t (+ o (- added count))))))
    (dolist (r (opaque-ranges-of element))
      (setf (dom-range-start-offset r) (adjust (dom-range-start-offset r))
            (dom-range-end-offset r) (adjust (dom-range-end-offset r))))))

(defun opaque-ranges-value-set (element)
  "The value of ELEMENT was set as a whole to another: its ranges collapse to 0."
  (dolist (r (opaque-ranges-of element))
    (setf (dom-range-start-offset r) 0 (dom-range-end-offset r) 0)))

(defun opaque-ranges-value-changed (element old new &optional start end)
  "The value of ELEMENT changed from OLD to NEW (Lisp strings) by an edit:
START to END of OLD (when known) were replaced.  Its ranges move as for a
replacement of the part that differs."
  (when (opaque-ranges-of element)
    (let* ((old (js-string old)) (new (js-string new))
           (ol (length old)) (nl (length new)))
      (if (and start end (<= 0 start end ol)
               (<= (+ start (- ol end)) nl)
               (string= old new :end1 start :end2 start)
               (string= old new :start1 end :start2 (- nl (- ol end))))
          (opaque-ranges-replaced element start (- end start) (- nl start (- ol end)))
          (let* ((prefix (or (mismatch old new) (min ol nl)))
                 (suffix (loop for k from 0 below (- (min ol nl) prefix)
                               while (char= (char old (- ol k 1)) (char new (- nl k 1)))
                               finally (return k))))
            (opaque-ranges-replaced element prefix (- ol prefix suffix) (- nl prefix suffix)))))))

;;; ---- geometry

(defun value-units-chars (value units)
  "The character offset in the Lisp string VALUE of the offset UNITS (UTF-16)."
  (let ((n 0))
    (loop for i from 0 below (length value)
          do (when (>= n units) (return i))
             (incf n (if (> (char-code (char value i)) #xFFFF) 2 1))
          finally (return (length value)))))

(defun opaque-range-rects (r)
  "The rectangles (x y w h, viewport) of the text of R in its control, one
for each row; a collapsed range: the caret there (no width).  NIL when it
is disconnected or its control is not drawn."
  (let ((element (opaque-range-element r)))
    (when (and element (connected-p element))
      (let ((host (node-host element)))
        (funcall (host-flush-layout host))
        (when (element-box element)
          (let* ((value (control-value element))
                 (from (value-units-chars value (dom-range-start-offset r)))
                 (to (value-units-chars value (dom-range-end-offset r))))
            (viewport-rects (funcall (host-control-text-rects host) element from to)
                            host)))))))

(defun opaque-range-client-rects (r)
  (and (not (range-collapsed-p r)) (opaque-range-rects r)))

(defun opaque-range-bounding-rect (r)
  (let ((rects (opaque-range-rects r)) (x0 nil) (y0 nil) (x1 nil) (y1 nil))
    (dolist (q rects)
      (destructuring-bind (x y w h) q
        (unless (or (zerop w) (zerop h))
          (setf x0 (if x0 (min x0 x) x) y0 (if y0 (min y0 y) y)
                x1 (if x1 (max x1 (+ x w)) (+ x w)) y1 (if y1 (max y1 (+ y h)) (+ y h))))))
    (cond (x0 (values x0 y0 (- x1 x0) (- y1 y0)))
          (rects (values-list (first rects)))
          (t (values 0 0 0 0)))))

(definterface "OpaqueRange" (:parent "AbstractRange" :type opaque-range)
  (:get "startContainer" :any (r) :undefined)
  (:get "endContainer" :any (r) :undefined)
  (:method "disconnect" :void (r) (opaque-range-disconnect r))
  (:method "getBoundingClientRect" :any (r)
    (multiple-value-call #'make-dom-rect (opaque-range-bounding-rect r)))
  (:method "getClientRects" :any (r)
    (js-list (mapcar (lambda (q) (apply #'make-dom-rect q)) (opaque-range-client-rects r)))))

;;; ---- CSS.highlights.highlightsFromPoint (the prelude asks)

(defun range-hit-p (r x y shadow-roots)
  "True when the point X, Y (viewport) is in a rectangle of the range R (a
live range or an OpaqueRange) whose root is the document or one of
SHADOW-ROOTS."
  (let ((node (if (opaque-range-p r) (opaque-range-element r) (dom-range-start-node r))))
    (when (and node (connected-p node)
               (let ((root (node-root node)))
                 (or (document-p root) (member root shadow-roots))))
      (some (lambda (q)
              (destructuring-bind (qx qy w h) q
                (and (<= qx x (+ qx w)) (<= qy y (+ qy h)))))
            (if (opaque-range-p r) (opaque-range-client-rects r) (range-client-rects r))))))

(defnative "rangeHit" (range x y roots)
  (let ((r (unwrap range))
        (x (value-to-number x))
        (y (value-to-number y)))
    (jbool (and (dom-range-p r) (realp x) (realp y)
                (range-hit-p r x y (and (js-array-p roots)
                                        (remove nil (mapcar #'unwrap-node
                                                            (js-array-to-list roots)))))))))
