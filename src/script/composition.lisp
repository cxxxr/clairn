;;;; Text composed with an input method (an IME), as Chrome does.
;;;;
;;;; While the user composes (the preedit of the input method: "かん" before
;;;; it is converted to "漢"), the text being composed is in the value of the
;;;; text control, or in the DOM of the editing host, at the caret (over
;;;; what was selected), and the page gets, at the focused element:
;;;;   compositionstart (data "")                 the first text
;;;;   compositionupdate, beforeinput, input      each change: inputType
;;;;     insertCompositionText, isComposing true (beforeinput cannot be
;;;;     canceled; the data of input is null when the text is "")
;;;;   ... compositionend                          the text is committed
;;;;     (after the last update), or taken away (an empty preedit, Escape),
;;;;     or kept as it is (the focus goes elsewhere: compositionend only).
;;;; No keydown, keypress or keyup comes with them (the input method has
;;;; the keys).  The browser draws the text being composed underlined
;;;; (COMPOSITION-SPANS).

(defpackage :clairn/script/composition
  (:use :cl :clairn.util)
  (:import-from :clairn/script/host #:*window* #:host #:wdata #:window #:window-js)
  (:import-from :clairn/script/binding #:jstr #:with-window)
  (:import-from :clairn/script/events #:fire-event)
  (:import-from :clairn/script/node #:cd-replace #:cd-units #:invalidate)
  (:import-from :clairn/script/element #:focused-element)
  (:import-from :clairn/script/html #:control-value #:opaque-ranges-replaced #:selection-range)
  (:import-from :clairn/script/range #:units-offset-chars)
  (:import-from :clairn/script/interaction #:delete-edit-selection #:edit-selection
                #:editing-host-p #:finish-composition #:insert-text-at-caret #:keyboard-input
                #:set-caret #:set-edit-selection #:text-control-p #:user-cancel-composition
                #:user-commit-composition #:window-composition)
  (:import-from :clairn/script/editing #:ensure-line-open #:point-before #:point-block)
  (:import-from :clairn/dom #:child-count #:connected-p #:contains-p #:node #:node-plist
                #:remove-node #:text)
  (:import-from :clairn/js #:js-string #:lisp-string)
  (:export #:composing-p #:composition-spans #:user-compose #:user-finish-composition))
(in-package :clairn/script/composition)

(defstruct composition
  host                ; the text control or the editing host that has the text
  node                ; in an editing host: the text node that has it (NIL before the first text)
  (start 0)           ; where it starts: UTF-16 units of the value, or of the data of NODE
  (length 0)          ; its length, in UTF-16 units
  (clause-start 0)    ; the clause that the input method converts, units from START
  (clause-end 0)
  (shown nil))        ; (text caret clause-length) given last

(defun composition-text-units (c)
  "The data (UTF-16 units) that the text of the composition C is in (NIL
in an editing host before its first text)."
  (cond ((composition-node c) (cd-units (composition-node c)))
        ((text-control-p (composition-host c)) (js-string (control-value (composition-host c))))
        (t nil)))

(defun composition-valid-p (c window)
  (let ((host (composition-host c))
        (node (composition-node c)))
    (and (connected-p host)
         (eq (focused-element window) host)
         (or (null node) (and (connected-p node) (contains-p host node)))
         (let ((units (composition-text-units c)))
           (or (null units)
               (<= (+ (composition-start c) (composition-length c)) (length units)))))))

(defun window-composition (window)
  "The composition going on in WINDOW, or NIL.  (One whose text a script
took away, or whose element lost the focus, is forgotten.)"
  (let ((c (wdata :composition window)))
    (when c
      (if (composition-valid-p c window)
          c
          (progn (setf (wdata :composition window) nil) nil)))))

(defun composing-p (window)
  "True while the user composes text with an input method in WINDOW."
  (and (window-composition window) t))

(defun fire-composition-event (host type data)
  (fire-event host type :iface "CompositionEvent" :bubbles t :cancelable t :composed t
                        :fields (list "data" (js-string data) "view" (window-js *window*))))

(defun fire-composition-input (host type data)
  (fire-event host type :iface "InputEvent" :bubbles t :composed t
                        :fields (list "inputType" (js-string "insertCompositionText")
                                      "data" (jstr data) "isComposing" t)))

(defun units-before (text chars)
  "The UTF-16 units of the first CHARS characters of TEXT."
  (length (js-string (subseq text 0 (max 0 (min chars (length text)))))))

(defun replace-composition (c text caret clause-length)
  "Put TEXT (a Lisp string) in place of the text of the composition C; the
caret goes after its CARET first characters, CLAUSE-LENGTH characters
from there are the clause converted."
  (setf (composition-shown c) (list text caret clause-length))
  (let ((host (composition-host c))
        (units (js-string text))
        (caret-units (units-before text caret))
        (clause-end (units-before text (+ caret (max 0 clause-length)))))
    (setf (composition-clause-start c) caret-units
          (composition-clause-end c) clause-end)
    (cond
      ((text-control-p host)
       (let* ((value (js-string (control-value host)))
              (start (min (composition-start c) (length value)))
              (end (min (+ start (composition-length c)) (length value))))
         (setf (getf (node-plist host) :value)
               (lisp-string (concat (subseq value 0 start) units (subseq value end)))
               (getf (node-plist host) :dirty-value) t)
         (opaque-ranges-replaced host start (- end start) (length units))
         (setf (composition-start c) start
               (composition-length c) (length units))
         (set-caret host (+ start caret-units))
         (invalidate :control host)))
      ((null (composition-node c))
       ;; the first text in an editing host: at the caret, over the selection
       (if (string= text "")
           (delete-edit-selection host)
           (progn
             (insert-text-at-caret host text :raw t)
             (multiple-value-bind (node offset) (edit-selection host)
               (setf (composition-node c) node
                     (composition-start c) (- offset (length units))
                     (composition-length c) (length units))
               (set-edit-selection node (+ (composition-start c) caret-units))))))
      (t
       (let ((node (composition-node c))
             (start (composition-start c)))
         (cd-replace node start (composition-length c) text)
         (setf (composition-length c) (length units))
         (if (and (string= text "") (zerop (length (cd-units node))))
             ;; (taken away: the text node left empty goes)
             (multiple-value-bind (parent index) (point-before node)
               (remove-node node)
               (setf (composition-node c) nil)
               (set-edit-selection parent (min index (child-count parent)))
               (ensure-line-open (point-block host parent)))
             (set-edit-selection node (+ start caret-units))))))))

(defun change-composition (window c text caret clause-length &key end)
  "The text of the composition C becomes TEXT, with the events of Chrome:
compositionupdate, beforeinput, the change, input.  END: then
compositionend, and the composition is over."
  (let ((host (composition-host c)))
    (flet ((going-on () (eq (window-composition window) c)))
      ;; (a listener that moves the focus ends the composition: FINISH-COMPOSITION)
      (fire-composition-event host "compositionupdate" text)
      (when (going-on)
        (fire-composition-input host "beforeinput" text))
      (when (going-on)
        (replace-composition c text caret clause-length)
        (fire-composition-input host "input" (if (string= text "") nil text))
        (when (and end (eq (wdata :composition window) c))
          (setf (wdata :composition window) nil)
          (fire-composition-event host "compositionend" text))))
    t))

(defun user-compose (window text &key caret (clause-length 0))
  "The input method shows TEXT (a string) being composed in WINDOW, at the
focused text control or editing host: CARET, the number of its
characters before the caret (NIL: all of them); CLAUSE-LENGTH, the
characters from there that it converts (underlined thick).  An empty TEXT
takes away what was being composed (as the input method does when it is
canceled).  True when WINDOW took it."
  (with-window (window)
    (let ((c (window-composition window))
          (caret (if (and caret (<= 0 caret (length text))) caret (length text))))
      (cond
        ((and c (equal (composition-shown c) (list text caret clause-length)))
         ;; (the same again: the compositor of Wayland sends what is
         ;; composed again when the window tells it where the caret is)
         nil)
        (c (change-composition window c text caret clause-length :end (string= text "")))
        ((string= text "") nil)
        (t
         (let ((host (focused-element window)))
           (when (and host (or (text-control-p host) (editing-host-p host)))
             (keyboard-input window)
             (let ((c (make-composition :host host)))
               (when (text-control-p host)
                 (multiple-value-bind (start end) (selection-range host)
                   (when (> start end) (rotatef start end))
                   (setf (composition-start c) start
                         (composition-length c) (- end start))))
               (setf (wdata :composition window) c)
               (fire-composition-event host "compositionstart" "")
               (if (window-composition window)
                   (change-composition window c text caret clause-length)
                   t)))))))))

(defun user-commit-composition (window text)
  "The input method commits TEXT in place of what was being composed in
WINDOW: true, or NIL when nothing was."
  (with-window (window)
    (let ((c (window-composition window)))
      (and c (change-composition window c text (length text) 0 :end t)))))

(defun user-cancel-composition (window)
  "What was being composed in WINDOW goes (Escape): true, or NIL when nothing was."
  (with-window (window)
    (let ((c (window-composition window)))
      (and c (change-composition window c "" 0 0 :end t)))))

(defun finish-composition (window)
  "What is being composed in WINDOW stays as it is and the composition
ends (the focus goes elsewhere: as Chrome, compositionend only).  True
when there was one."
  (let ((c (wdata :composition window)))
    (when c
      (setf (wdata :composition window) nil)
      (let ((host (composition-host c)))
        (when (connected-p host)
          (fire-composition-event
           host "compositionend"
           (if (or (composition-node c) (text-control-p host))
               (let* ((units (composition-text-units c))
                      (start (min (composition-start c) (length units))))
                 (lisp-string (subseq units start (min (+ start (composition-length c))
                                                       (length units)))))
               ""))))
      t)))

(defun user-finish-composition (window)
  "The user acts elsewhere (a press) while composing in WINDOW: the text
stays.  True when something was being composed."
  (with-window (window)
    (and (window-composition window) (finish-composition window))))

(defun composition-spans (window)
  "Where the text being composed in WINDOW is, to underline it: NIL, or
the text control or the text node that has it, and the start and end of
the text and of the clause converted, in UTF-16 units of the value of the
control, or in characters of the data of the text node."
  (let ((c (window-composition window)))
    (when (and c (plusp (composition-length c)))
      (let* ((start (composition-start c))
             (end (+ start (composition-length c)))
             (clause-start (+ start (composition-clause-start c)))
             (clause-end (+ start (composition-clause-end c)))
             (node (composition-node c)))
        (if node
            (values node (units-offset-chars node start) (units-offset-chars node end)
                    (units-offset-chars node clause-start) (units-offset-chars node clause-end))
            (values (composition-host c) start end clause-start clause-end))))))
