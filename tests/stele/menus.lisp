;;;; Tests of the menus of an application of clysm's ui drawn by Clairn
;;;; (stele/menus.lisp): the menu bar that UI:INSTALL-COMMANDS makes,
;;;; its menus opened with the pointer and the keyboard, the items chosen,
;;;; disabled and checked as the state says, the menus of UI:POPUP-MENU.
;;;; Without a window there are no popup windows: the menus are in the page
;;;; (the same menus, at the place of the popups), as the events of the
;;;; window come (APPLICATION-EVENT).  Pointing lays out, which needs fonts:
;;;; SBCL (scripts/ui-sbcl --main) and the native program.

(defpackage :clairn-tests/stele/menus
  (:use :cl :clairn/test)
  (:import-from :stele/backend #:backend-document #:backend-errors #:element-rect)
  (:import-from :stele/menus #:level-height #:level-kind #:level-width #:level-x #:level-y
                            #:state-bar #:state-levels)
  (:import-from :stele/window #:application-backend #:application-browser #:application-event
                             #:application-flush #:make-application #:with-application)
  (:import-from :clairn/browser)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :stele/ui))

(in-package :clairn-tests/stele/menus)

(stele/ui:defstate *log* '() "What the items did, the latest first.")
(stele/ui:defstate *saved* t)
(stele/ui:defstate *wrap* nil)

(defun note (thing)
  (push thing *log*))

(stele/ui:define-interface menus-view ()
  ()
  (:panes
   (text stele/ui:title-pane :text "body" :stretch t)
   (button stele/ui:push-button :text "Press" :callback (lambda (&rest arguments)
                                                    (declare (ignore arguments))
                                                    (note :button))))
  ;; (the button is right of where the menus open)
  (:layouts (main stele/ui:row-layout '(text button)))
  (:menus
   (file-menu "&File"
              (("&New" :key "CmdOrCtrl+N" :callback (lambda (&rest a) (declare (ignore a)) (note :new)))
               recent-menu
               :separator
               ("&Save" :key "CmdOrCtrl+S" :enabled (stele/ui:computed (not *saved*))
                        :callback (lambda (&rest a) (declare (ignore a)) (note :save)))
               ("&Fail" :callback (lambda (&rest a) (declare (ignore a)) (error "the item failed")))))
   (recent-menu "Open &Recent"
                (("a.txt" :callback (lambda (&rest a) (declare (ignore a)) (note :a)))
                 ("b.txt" :callback (lambda (&rest a) (declare (ignore a)) (note :b)))))
   (view-menu "&Look"
              (("&Wrap" :checked (stele/ui:binding *wrap*)
                        :callback (lambda (&rest a) (declare (ignore a)) (note :wrap)))
               ("&Next" :key "Alt+ArrowRight"
                        :callback (lambda (&rest a) (declare (ignore a)) (note :next))))))
  (:menu-bar file-menu view-menu)
  (:default-initargs :title "Menus"))

(defun open-application (&key (install t) (width 640) (height 400))
  ;; (what earlier tests left to flush, for backends that are gone)
  (stele/ui:flush)
  (setf *log* '() *saved* t *wrap* nil)
  (let ((application (make-application :width width :height height)))
    (with-application (application)
      (stele/ui:display (make-instance 'menus-view))
      (when install
        (stele/ui:install-commands stele/ui:*backend*)))
    (application-flush application)
    application))

(defun close-application (application)
  (with-application (application)
    (stele/ui:quit-application)))

(defmacro with-menus ((application &rest arguments) &body body)
  "Evaluate BODY with APPLICATION a new application showing MENUS-VIEW;
then end it (its menus stop following the state)."
  `(let ((,application (open-application ,@arguments)))
     (unwind-protect (progn ,@body)
       (close-application ,application))))

(defun select-all (application selector)
  (clairn/css:query-selector-all (backend-document (application-backend application)) selector))

(defun text-of (element)
  (with-output-to-string (out)
    (clairn/dom:do-descendants (node element)
      (when (clairn/dom:text-p node)
        (write-string (clairn/dom:text-data node) out)))))

(defun texts (application selector)
  (mapcar #'text-of (select-all application selector)))

(defun state-of (application)
  (stele/backend:backend-menu-state (application-backend application)))

(defun open-menus (application)
  (state-levels (state-of application)))

(defun menu-items (application)
  "The texts of the items of the innermost menu open."
  (let ((menus (select-all application ".ui-native-menu")))
    (and menus (mapcar #'text-of (clairn/css:query-selector-all (car (last menus))
                                                               "li.ui-menu-item")))))

(defun selected-item (application)
  (let ((menus (select-all application ".ui-native-menu")))
    (and menus (mapcar #'text-of (clairn/css:query-selector-all (car (last menus))
                                                               "li.selected")))))

(defun key (application name &key ctrl alt shift)
  (application-event application (list :key name ctrl alt shift)))

(defun center (application element)
  (multiple-value-bind (x y width height) (element-rect (application-backend application) element)
    (values (round (+ x (/ width 2))) (round (+ y (/ height 2))))))

(defun title (application text)
  (find text (select-all application ".ui-native-menu-bar .ui-menu-title")
        :key #'text-of :test #'string=))

(defun item (application text)
  (let ((menus (select-all application ".ui-native-menu")))
    (find text (clairn/css:query-selector-all (car (last menus)) "li.ui-menu-item")
          :key #'text-of :test #'search)))

(defun press (application element &key (button 1) (release t))
  (multiple-value-bind (x y) (center application element)
    (application-event application (list :mouse-down x y button 1))
    (when release
      (application-event application (list :mouse-up x y button)))))

(defun point (application element)
  (multiple-value-bind (x y) (center application element)
    (application-event application (list :mouse-move x y))))

;;; ---- the menu bar

(deftest ui-install-commands-makes-the-menu-bar
  (with-menus (application :install nil)
    ;; without it, the interface has its menu bar in the page
    (is (not (stele/ui:native-menus-p (application-backend application))))
    (is-equal 1 (length (select-all application ".ui-interface .ui-menu-bar")))
    (with-application (application)
      (stele/ui:install-commands stele/ui:*backend* :edit-label "Edit2"))
    (application-flush application)
    (is (stele/ui:native-menus-p (application-backend application)))
    ;; one menu bar, the window's: the application's menus, Edit and View
    (is-equal 0 (length (select-all application ".ui-interface .ui-menu-bar")))
    (is-equal 1 (length (select-all application ".ui-native-menu-bar")))
    (is-equal '("File" "Look" "Edit2" "View") (texts application ".ui-native-menu-bar .ui-menu-title"))
    ;; the page is below it
    (let ((bar (first (select-all application ".ui-native-menu-bar")))
          (interface (first (select-all application ".ui-interface"))))
      (multiple-value-bind (x y width height) (element-rect (application-backend application) bar)
        (declare (ignore x width))
        (is-equal 0 (round y))
        (is (< 20 height 40))
        (multiple-value-bind (ix iy iw ih) (element-rect (application-backend application) interface)
          (declare (ignore ix iw))
          (is-equal (round height) (round iy))
          (is-equal (round (- 400 height)) (round ih)))))
    nil))

#+(or sbcl clysm-native)
(deftest ui-menus-open-with-the-pointer
  (with-menus (application)
    ;; a press on a title opens its menu, below it; Quit ends the first menu
    (press application (title application "File"))
    (is-equal 1 (length (open-menus application)))
    (is-equal '("NewCtrl+N" "Open Recent›" "SaveCtrl+S" "Fail" "QuitCtrl+Q")
              (menu-items application))
    (is-equal 1 (length (select-all application ".ui-native-menu-bar .ui-open")))
    (let ((level (first (open-menus application))))
      (is (>= (level-y level) 25)))
    ;; along the bar, the next menu opens
    (point application (title application "Look"))
    ;; (an arrow key shown as an arrow)
    (is-equal '("Wrap" "NextAlt+→") (menu-items application))
    (is-equal 1 (length (open-menus application)))
    ;; a press on the open title closes it
    (press application (title application "Look"))
    (is (null (open-menus application)))
    ;; a press outside closes the menu, and the page does not get it
    (press application (title application "File"))
    (application-event application '(:mouse-down 600 350 1 1))
    (application-event application '(:mouse-up 600 350 1))
    (is (null (open-menus application)))
    (press application (title application "File"))
    (press application (first (select-all application "button")))
    (is (null (open-menus application)))
    (is (null *log*))
    (press application (first (select-all application "button")))
    (is-equal '(:button) *log*)
    nil))

#+(or sbcl clysm-native)
(deftest ui-a-menu-item-is-chosen-with-the-pointer
  (with-menus (application)
    (press application (title application "File"))
    ;; (the release of the press that opened it chooses nothing)
    (is (open-menus application))
    (point application (item application "New"))
    (is-equal '("NewCtrl+N") (selected-item application))
    (press application (item application "New"))
    (is-equal '(:new) *log*)
    (is (null (open-menus application)))
    ;; a menu inside a menu opens beside it when the pointer is on its item
    (press application (title application "File"))
    (point application (item application "Open Recent"))
    (is-equal 2 (length (open-menus application)))
    (let ((outer (first (open-menus application)))
          (inner (second (open-menus application))))
      (is-equal :submenu (level-kind inner))
      (is (>= (level-x inner) (+ (level-x outer) (level-width outer) -8))))
    (is-equal '("a.txt" "b.txt") (menu-items application))
    (point application (item application "b.txt"))
    (press application (item application "b.txt"))
    (is-equal '(:b :new) *log*)
    (is (null (open-menus application)))
    ;; pressed on the title and let go on an item
    (press application (title application "File") :release nil)
    (multiple-value-bind (x y) (center application (item application "New"))
      (application-event application (list :mouse-move x y))
      (application-event application (list :mouse-up x y 1)))
    (is-equal '(:new :b :new) *log*)
    nil))

#+(or sbcl clysm-native)
(deftest ui-menus-follow-the-state
  (with-menus (application)
    (press application (title application "File"))
    ;; Save is disabled while saved; choosing it does nothing
    (is (member "disabled" (list (clairn/dom:get-attribute (item application "Save") "class"))
                :test #'search))
    (point application (item application "Save"))
    (press application (item application "Save"))
    (is (null *log*))
    (is (open-menus application))
    ;; the state changes while the menu is open: the menu shows it
    (with-application (application)
      (setf *saved* nil))
    (application-event application '(:tick))
    (is (not (search "disabled" (clairn/dom:get-attribute (item application "Save") "class"))))
    (point application (item application "New"))
    (point application (item application "Save"))
    (press application (item application "Save"))
    (is-equal '(:save) *log*)
    ;; a check mark follows its place
    (press application (title application "Look"))
    (is-equal "false" (clairn/dom:get-attribute (item application "Wrap") "aria-checked"))
    (point application (item application "Wrap"))
    (press application (item application "Wrap"))
    (is *wrap*)
    (press application (title application "Look"))
    (is-equal "true" (clairn/dom:get-attribute (item application "Wrap") "aria-checked"))
    (is-equal "✓" (text-of (first (clairn/css:query-selector-all (item application "Wrap")
                                                                 ".ui-menu-check"))))
    nil))

;;; ---- the keyboard

#+(or sbcl clysm-native)
(deftest ui-menus-open-with-the-keyboard
  (with-menus (application)
    ;; F10: the first menu, its first item selected
    (key application :f10)
    (is-equal '("NewCtrl+N") (selected-item application))
    ;; Down goes over the separator and what is disabled
    (key application :down)
    (is-equal '("Open Recent›") (selected-item application))
    (key application :down)
    (is-equal '("Fail") (selected-item application))
    (key application :down)
    (is-equal '("QuitCtrl+Q") (selected-item application))
    (key application :down)
    (is-equal '("NewCtrl+N") (selected-item application))
    (key application :up)
    (is-equal '("QuitCtrl+Q") (selected-item application))
    ;; Right on a menu inside: it opens, Left closes it
    (key application :home)
    (key application :down)
    (key application :right)
    (is-equal 2 (length (open-menus application)))
    (is-equal '("a.txt") (selected-item application))
    (key application :left)
    (is-equal 1 (length (open-menus application)))
    (is-equal '("Open Recent›") (selected-item application))
    (key application :up)
    ;; Right elsewhere: the next menu of the bar; Escape closes
    (key application :right)
    (is-equal 1 (state-bar (state-of application)))
    (is-equal '("Wrap") (menu-items application))
    (key application :escape)
    (is (null (open-menus application)))
    (is (null (state-bar (state-of application))))
    ;; the keys went to the menus only
    (is (null *log*))
    ;; Enter chooses
    (key application :f10)
    (key application :return)
    (is-equal '(:new) *log*)
    (is (null (open-menus application)))
    nil))

#+(or sbcl clysm-native)
(deftest ui-menus-alt-and-mnemonics
  (with-menus (application)
    ;; Alt and the mnemonic of a menu opens it; the mnemonic of an item chooses it
    (key application :alt :alt t)
    (key application :l :alt t)
    (is-equal '("Wrap") (menu-items application))
    ;; (the text of the key is not for the page)
    (is (application-event application '(:text "l")))
    (application-event application '(:key-up :alt))
    (key application :w)
    (is *wrap*)
    (is (null (open-menus application)))
    ;; Alt alone: the menu bar, then the arrows and Down
    (key application :alt :alt t)
    (application-event application '(:key-up :alt))
    (is-equal 0 (state-bar (state-of application)))
    (is (null (open-menus application)))
    (is-equal 1 (length (select-all application ".ui-native-menu-bar .ui-highlight")))
    ;; (the mnemonics are underlined)
    (is (plusp (length (select-all application ".ui-native-menu-bar u"))))
    (key application :right)
    (is-equal 1 (state-bar (state-of application)))
    (key application :down)
    (is-equal '("✓Wrap") (menu-items application))
    (key application :escape)
    ;; Alt alone again leaves the bar
    (key application :alt :alt t)
    (application-event application '(:key-up :alt))
    (is (state-bar (state-of application)))
    (key application :alt :alt t)
    (application-event application '(:key-up :alt))
    (is (null (state-bar (state-of application))))
    ;; Alt with another key is not for the menu bar
    (key application :alt :alt t)
    (key application :z :alt t)
    (application-event application '(:key-up :alt))
    (is (null (state-bar (state-of application))))
    nil))

#+(or sbcl clysm-native)
(deftest ui-menu-items-run-inside-the-error-dialog
  (with-menus (application)
    (key application :f10)
    (key application :end)
    (key application :up)
    (is-equal '("Fail") (selected-item application))
    (key application :return)
    (is (search "the item failed" (first (backend-errors (application-backend application)))))
    (is (null (open-menus application)))
    ;; the application goes on
    (key application :f10)
    (key application :return)
    (is-equal '(:new) *log*)
    nil))

;;; ---- the standard menus

#+(or sbcl clysm-native)
(deftest ui-the-view-menu-zooms
  (with-menus (application)
    (press application (title application "View"))
    (point application (item application "Zoom In"))
    (press application (item application "Zoom In"))
    (is (> (clairn/browser:browser-zoom (application-browser application)) 1))
    ;; its keys, which the page does not take
    (key application :|0| :ctrl t)
    (is (= 1 (clairn/browser:browser-zoom (application-browser application))))
    (key application :- :ctrl t)
    (is (< (clairn/browser:browser-zoom (application-browser application)) 1))
    (key application :|0| :ctrl t)
    ;; Quit
    (press application (title application "File"))
    (point application (item application "Quit"))
    (press application (item application "Quit"))
    (is (stele/backend:backend-ended (application-backend application)))))

;;; ---- the menus of POPUP-MENU

#+(or sbcl clysm-native)
(deftest ui-popup-menus-are-the-menus-of-the-window
  (let* ((application (open-application :width 400 :height 300))
         (chosen '())
         (items (list (stele/ui:make-menu-item "One" (lambda () (push 1 chosen)))
                      :separator
                      (stele/ui:make-menu-item "Two" (lambda () (push 2 chosen)) :enabled nil)
                      (stele/ui:make-menu-item "Three" (lambda () (push 3 chosen))))))
    (with-application (application)
      (stele/ui:popup-menu items 30 60))
    (application-flush application)
    ;; not the menu of ui's overlay: the window's
    (is-equal 0 (length (select-all application ".ui-popup-menu")))
    (is-equal 1 (length (open-menus application)))
    (is-equal :context (level-kind (first (open-menus application))))
    (is-equal '("One" "Two" "Three") (menu-items application))
    (point application (item application "Three"))
    (press application (item application "Three"))
    (is-equal '(3) chosen)
    (is (null (open-menus application)))
    ;; at the edges of the window it opens to the left and above the point
    (with-application (application)
      (stele/ui:popup-menu items 390 290))
    (application-flush application)
    (let ((level (first (open-menus application))))
      (is (<= (+ (level-x level) (level-width level)) 400))
      (is (<= (+ (level-y level) (level-height level)) 300))
      (is (< (level-x level) 390))
      (is (< (level-y level) 290)))
    (key application :escape)
    (is (null (open-menus application)))
    nil))
