;;;; The application: a list of items on the left, the selected item's text
;;;; on the right, a status bar below, and a menu with commands and keys.

(in-package #:__NAME__)

;;; ---- the state (DEFSTATE: what reads it is shown again when it changes)

(defmodel item ()
  ((title :initarg :title :accessor item-title)
   (text :initarg :text :initform "" :accessor item-text)))

(defstate *items* (list (make-instance 'item :title "Welcome"
                                             :text "Edit src/main.lisp or css/app.css and save.")
                        (make-instance 'item :title "Second item")))
(defstate *current* nil "The selected item, or NIL.")
(defstate *status* "Ready" "The message of the status bar.")

(defun say (control &rest arguments)
  (setf *status* (apply #'format nil control arguments)))

(defun current-text ()
  (if *current* (item-text *current*) ""))

(defun (setf current-text) (text)
  (when *current*
    (setf (item-text *current*) text))
  text)

;;; ---- commands: menu items with keys

(define-command (new-item :menu "File" :label "New Item" :key "CmdOrCtrl+N") ()
  (let ((item (make-instance 'item :title (format nil "Item ~D" (1+ (length *items*))))))
    (setf *items* (append *items* (list item))
          *current* item)
    (say "Added ~A" (item-title item))))

(define-command (delete-item :menu "File" :label "Delete Item" :key "CmdOrCtrl+D"
                             :enabled *current*) ()
  (let ((item *current*))
    (setf *items* (remove item *items*)
          *current* nil)
    (say "Deleted ~A" (item-title item))))

;;; ---- the window

(defun status-text ()
  (format nil "~A — ~D item~:P" *status* (length *items*)))

(define-interface main-window ()
  ()
  (:panes
   (items list-panel
          :items (computed *items*)
          ;; (a symbol, not #'item-title: a redefinition then takes effect at once)
          :print-function 'item-title
          :selected-item (binding *current*)
          :class "item-list")
   (editor multi-line-text-input-pane
           :text (binding (current-text))
           :enabled (computed (and *current* t))
           :placeholder "Select an item"
           :stretch t)
   (status title-pane :text (computed (status-text)) :class "status-bar"))
  (:layouts
   (main column-layout '(body status) :gap 0)
   (body row-layout '(items :divider editor) :ratios '(1 nil 3) :stretch t :gap 0))
  (:default-initargs
   :title "__TITLE__"
   :menu-bar t
   :class "app"))

(defun main ()
  "Show the window's contents (called once when the program starts)."
  (display (make-instance 'main-window))
  (install-commands *backend*))
