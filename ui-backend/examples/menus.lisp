;;;; The menus of an application drawn by Clairn (docs/desktop-apps.md): a
;;;; menu bar at the top of the window whose menus open in popup windows of
;;;; the system, as GTK's do.  Items with keys, mnemonics (&), a menu
;;;; inside a menu, items that are disabled or have a check mark following
;;;; the state, the standard Edit and View menus and Quit; the menu of a
;;;; list (a right click) opens the same way.
;;;;
;;;;   scripts/ui-sbcl "Menus" ui-backend/examples/menus.css ui-backend/examples/menus.lisp
;;;;   scripts/ui-build build/menus "Menus" ui-backend/examples/menus.css \
;;;;     ui-backend/examples/menus.lisp
;;;;
;;;; CLAIRN_UI_MENUS=page shows the menus in the window instead (as where
;;;; there are no popup windows).

(defpackage :clairn-ui/menus-example
  (:use :cl :ui)
  (:export #:*notes* #:*current* #:*wrap* #:*dirty* #:*status* #:notes))

(in-package :clairn-ui/menus-example)

(defstate *notes* (list "Groceries" "Ideas" "Travel") "The titles of the notes.")
(defstate *current* "Groceries" "The note that is selected, or NIL.")
(defstate *wrap* t "Whether the text wraps.")
(defstate *dirty* nil "True when the note changed since it was saved.")
(defstate *status* "Ready" "The status bar.")

(defun say (control &rest arguments)
  (setf *status* (apply #'format nil control arguments)))

(defun new-note ()
  (let ((title (format nil "Note ~D" (1+ (length *notes*)))))
    (setf *notes* (append *notes* (list title))
          *current* title)
    (say "New: ~A" title)))

(defun delete-note ()
  (when *current*
    (say "Deleted: ~A" *current*)
    (setf *notes* (remove *current* *notes* :test #'equal)
          *current* (first *notes*))))

;;; the commands: in the menu bar ("Note"), with their keys
(define-command (new :menu "&Note" :label "&New" :key "CmdOrCtrl+N") ()
  (new-note))

(define-command (remove-note :menu "&Note" :label "&Delete" :key "CmdOrCtrl+D"
                             :enabled *current*) ()
  (delete-note))

(define-interface notes ()
  ()
  (:panes
   (items list-panel :items (computed *notes*) :selected-item (binding *current*)
                     :pane-menu 'item-menu :class "notes-list")
   (text multi-line-text-input-pane :text "Right click a note; open the menus with the pointer, F10 or Alt."
                                    :change-callback (lambda (&rest arguments)
                                                       (declare (ignore arguments))
                                                       (setf *dirty* t))
                                    :class (computed (if *wrap* "notes-text" "notes-text nowrap"))
                                    :stretch t)
   (status title-pane :text (computed *status*) :class "notes-status"))
  (:layouts
   (main column-layout '(body status) :gap 0)
   (body row-layout '(items text) :ratios '(1 3) :stretch t :gap 0))
  (:menus
   (file-menu "&File"
              (("&Open…" :key "CmdOrCtrl+O"
                         :callback (lambda (&rest arguments)
                                     (declare (ignore arguments))
                                     (say "Open…")))
               recent-menu
               :separator
               ("&Save" :key "CmdOrCtrl+S" :enabled (computed *dirty*)
                        :callback (lambda (&rest arguments)
                                    (declare (ignore arguments))
                                    (setf *dirty* nil)
                                    (say "Saved")))))
   (recent-menu "Open &Recent"
                (("todo.txt" :callback (lambda (&rest arguments)
                                         (declare (ignore arguments))
                                         (say "Open todo.txt")))
                 ("ideas.md" :callback (lambda (&rest arguments)
                                         (declare (ignore arguments))
                                         (say "Open ideas.md")))))
   (format-menu "F&ormat"
                (("&Wrap Lines" :checked (binding *wrap*)
                                :callback (lambda (&rest arguments)
                                            (declare (ignore arguments))
                                            (say "Wrap: ~:[off~;on~]" *wrap*)))))
   (item-menu "Note"
              (("&Rename…" :callback (lambda (&rest arguments)
                                       (declare (ignore arguments))
                                       (say "Rename ~A" *current*)))
               remove-note)))
  (:menu-bar file-menu :commands format-menu)
  (:default-initargs :title "Menus" :best-width 720 :best-height 440))

(display (make-instance 'notes))
(install-commands *backend*)
