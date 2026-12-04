;;;; The menus of an application of clysm's ui drawn by Clairn: a menu bar
;;;; at the top of the main window and menus in popup windows of the system
;;;; (docs/desktop-apps.md, docs/gui-engine.md 5.9).
;;;;
;;;; As GTK and Electron do on Linux (GNOME has no menu bar of its own for
;;;; the applications): the menu bar is in the window, at its top, and a
;;;; menu that opens is a popup window of the system (SDL_CreatePopupWindow
;;;; with SDL_WINDOW_POPUP_MENU: an xdg_popup on Wayland, a window that the
;;;; window manager does not manage on X11), which may go out of the window.
;;;;
;;;; The menu bar is an element of the main window's page, fixed at its top
;;;; above the interface (the body has room for it), rather than a band that
;;;; Clairn would draw outside the page: one document, drawn in one frame,
;;;; with the application's style sheets and the custom properties --ui-*
;;;; that they set, laid out by the same engine, without a second browser to
;;;; keep in step.  UI:NATIVE-MENUS-P is true once UI:INSTALL-COMMANDS has
;;;; made it: the interfaces then show no menu bar of their own.  Its menus
;;;; are UI:APPLICATION-MENUS (an AUTORUN follows what they read: what there
;;;; is, enabled, checked), the standard Edit and View menus, and Quit at
;;;; the end of the first menu (as ui/desktop.lisp for Electron).
;;;;
;;;; A menu that opens is a small document of its own (an APPLICATION whose
;;;; primary is the main window's, as a window of the system), shown in a
;;;; popup window of its size; the popup of a menu inside a menu is a popup
;;;; of that popup.  Where there are no popup windows (SDL's offscreen
;;;; driver, tests without a window, a failure, or STELE_MENUS=page) the
;;;; same menu is an element in the page of the window, where the popup
;;;; would have been.  The menus of UI:POPUP-MENU (right clicks, the menus
;;;; of presentations) are shown the same way (UI:DISPLAY-POPUP-MENU).
;;;;
;;;; The menus take the events of the windows before their pages
;;;; (stele/window:*event-filter*): the pointer and the keys while a menu
;;;; is open, a press on the menu bar, F10, Alt alone and Alt with the
;;;; mnemonic of a menu.  The function of the chosen item is called inside
;;;; UI:WITH-ERROR-DIALOG.
;;;;
;;;; The system keeps a popup on the screen by sliding it (SDL asks the
;;;; xdg_positioner of Wayland for SLIDE_X and SLIDE_Y, and moves it itself
;;;; on X11): it does not flip it.  Where it was put comes back (:moved, or
;;;; the position SDL gives); when it was slid over what it opens from, the
;;;; menu goes to the other side: above the menu bar, to the left of the
;;;; menu it opens from, above and to the left of the pointer.

(defpackage :stele/menus
  (:use :cl)
  (:import-from :stele/ui) (:import-from :clairn/platform) (:import-from :clairn/dom)
  (:import-from :clairn/css) (:import-from :clairn/script) (:import-from :clairn/browser)
  (:import-from :stele/backend
                #:clairn-backend #:backend-primary #:backend-primary-p #:backend-document
                #:backend-browser #:backend-owner #:backend-platform-window #:backend-popups
                #:backend-menu-state #:element-rect)
  (:import-from :stele/window
                #:make-application #:application-backend #:application-browser
                #:application-flush #:application-draw #:application-event #:with-application
                #:fit-browser)
  (:export #:menu-state #:state-menus #:state-levels #:state-bar #:state-installed
           #:level #:level-items #:level-selected #:level-popup #:level-kind #:level-owner
           #:level-x #:level-y #:level-width #:level-height
           #:menus-open-p #:close-menus #:*standard-labels* #:menu-element))

(in-package :stele/menus)

;;; ---- the state

(stele/ui:defmodel menu-state ()
  ((primary :initarg :primary :reader state-primary)
   ;; true once UI:INSTALL-COMMANDS made the menu bar
   (installed :initform nil :accessor state-installed)
   ;; the menus of the menu bar: ((title item...)...), items being
   ;; UI:MENU-ITEMs and :SEPARATOR
   (menus :initform '() :accessor state-menus)
   ;; the menus open, the outermost first (LEVEL)
   (levels :initform '() :accessor state-levels)
   ;; the index of the menu of the menu bar that is open, or highlighted
   ;; from the keyboard (F10, Alt), or NIL
   (bar :initform nil :accessor state-bar)
   ;; true: the mnemonics are underlined (the keyboard is used)
   (mnemonics :initform nil :accessor state-mnemonics)
   ;; what is not shown: the labels of the standard menus, the node of the
   ;; menu bar, ((backend . node)...) of the layers in the pages, true when
   ;; there are no popup windows, Alt pressed alone, a text to drop (the
   ;; character of Alt and a letter), the title pressed (index . moved),
   ;; when to look whether the program still has the keyboard
   (labels :initform '() :accessor state-labels)
   (bar-node :initform nil :accessor state-bar-node)
   (layers :initform '() :accessor state-layers)
   (no-popups :initform nil :accessor state-no-popups)
   (alt :initform nil :accessor state-alt)
   (drop-text :initform nil :accessor state-drop-text)
   (press :initform nil :accessor state-press)
   (reaction :initform nil :accessor state-reaction)
   (focus-check :initform nil :accessor state-focus-check)))

(defvar *level-count* 0)

(stele/ui:defmodel level ()
  ((id :initform (incf *level-count*) :reader level-id)
   (state :initarg :state :reader level-state)
   ;; the APPLICATION whose window the menu belongs to
   (owner :initarg :owner :reader level-owner)
   ;; :BAR (a menu of the menu bar), :SUBMENU (a menu inside a menu), :CONTEXT
   (kind :initarg :kind :reader level-kind)
   ;; a menu of the menu bar or inside one: (menu-index item-index...),
   ;; where it is in STATE-MENUS (followed when they change); else NIL and ITEMS
   (path :initarg :path :initform nil :reader level-path)
   (items :initarg :items :initform nil)
   (selected :initform nil :accessor level-selected)
   ;; the APPLICATION of its popup window, and the node mounted there; NIL:
   ;; it is in the page of the owner's window
   (popup :initform nil :accessor level-popup)
   (node :initform nil :accessor level-node)
   ;; where it is and its size, px of the owner's window
   (x :initform 0 :accessor level-x)
   (y :initform 0 :accessor level-y)
   (width :initform 0 :accessor level-width)
   (height :initform 0 :accessor level-height)
   ;; where it was asked to be: (x . y); what it opens from: (left top right
   ;; bottom), px of the owner's window; the axes it was turned over on
   (asked :initarg :asked :accessor level-asked)
   (anchor :initarg :anchor :accessor level-anchor)
   (flipped :initform '() :accessor level-flipped)))

(defun ensure-menu-state (backend)
  "The MENU-STATE of the application of BACKEND."
  (let ((primary (backend-primary backend)))
    (or (backend-menu-state primary)
        (setf (backend-menu-state primary) (make-instance 'menu-state :primary primary)))))

(defun backend-state (backend)
  (backend-menu-state (backend-primary backend)))

(defun menus-open-p (backend)
  "True while a menu of the application of BACKEND is open."
  (let ((state (backend-state backend)))
    (and state (state-levels state) t)))

(defun path-items (menus path)
  (let ((items (cdr (nth (first path) menus))))
    (dolist (index (rest path) items)
      (let ((item (nth index items)))
        (setf items (and (stele/ui:menu-item-p item) (stele/ui:menu-item-items item)))))))

(defun level-items (level)
  "The items of the menu LEVEL shows now."
  (if (level-path level)
      (path-items (state-menus (level-state level)) (level-path level))
      (slot-value level 'items)))

(defun item-enabled-p (item)
  (and (stele/ui:menu-item-p item) (stele/ui:menu-item-enabled item)))

;;; ---- labels: mnemonics and keys

(defun mnemonic (label &optional (first-letter t))
  "LABEL without the & of its mnemonic, and the position of the mnemonic:
the character after &, else (FIRST-LETTER) the first letter, else NIL."
  (multiple-value-bind (text position) (stele/ui:parse-mnemonic label)
    (values text
            (or position
                (and first-letter (position-if #'ascii-letter-p text))))))

(defun ascii-letter-p (char)
  (or (char<= #\a char #\z) (char<= #\A char #\Z) (char<= #\0 char #\9)))

(defun ascii-upcase (char)
  (if (char<= #\a char #\z) (code-char (- (char-code char) 32)) char))

(defun mnemonic-char (label)
  (multiple-value-bind (text position) (mnemonic label)
    (and position (ascii-upcase (char text position)))))

(defun key-char (name)
  "The character of the key NAME (:F, :|1|...), upper case, or NIL."
  (let ((string (symbol-name name)))
    (and (= (length string) 1) (ascii-letter-p (char string 0))
         (ascii-upcase (char string 0)))))

(defun key-label (key)
  "The key of a command as a menu shows it: Ctrl in place of CmdOrCtrl."
  (and key
       (let ((position (search "CmdOrCtrl" key)))
         (if position
             (concatenate 'string (subseq key 0 position) "Ctrl" (subseq key (+ position 9)))
             key))))

(defun label-nodes (label underline)
  "The children of an element that shows LABEL; UNDERLINE: its mnemonic underlined."
  (multiple-value-bind (text position) (mnemonic label)
    (if (and underline position)
        (remove "" (list (subseq text 0 position)
                         (stele/ui:html (:u (string (char text position))))
                         (subseq text (1+ position)))
                :test #'equal)
        text)))

;;; ---- what is shown

(defun item-node (item index selected checks mnemonics)
  (if (eq item :separator)
      (stele/ui:html (:li :class "ui-menu-separator" :role "separator"))
      (let ((enabled (stele/ui:menu-item-enabled item))
            (submenu (stele/ui:menu-item-items item))
            (checked (stele/ui:menu-item-checked item)))
        (stele/ui:html
          (:li :class (format nil "ui-menu-item~:[ disabled~;~]~:[~; selected~]~:[~; ui-submenu~]"
                              enabled (eql index selected) submenu)
               :role (if (or submenu (eq checked :none)) "menuitem" "menuitemcheckbox")
               :aria-checked (cond ((or submenu (eq checked :none)) nil) (checked "true") (t "false"))
               :aria-disabled (if enabled nil "true")
               :aria-haspopup (and submenu "menu")
               :data-index index
            (:span :class "ui-menu-label"
              (when checks
                (:span :class "ui-menu-check"
                  (if (and (not (eq checked :none)) checked) "✓" "")))
              (label-nodes (stele/ui:menu-item-label item) mnemonics))
            (cond (submenu (:span :class "ui-menu-key ui-menu-arrow" "›"))
                  ((stele/ui:menu-item-key item)
                   (:span :class "ui-menu-key" (key-label (stele/ui:menu-item-key item))))))))))

(defun level-style (level)
  "Where the menu of LEVEL is in the page of its owner's window (CSS px), or NIL in a popup."
  (unless (level-popup level)
    (let ((zoom (owner-zoom level)))
      (format nil "position:fixed;left:~Fpx;top:~Fpx"
              (/ (level-x level) zoom) (/ (level-y level) zoom)))))

(stele/ui:defcomponent menu-level-view (level)
  "A menu that is open."
  (let* ((items (level-items level))
         (selected (level-selected level))
         (mnemonics (state-mnemonics (level-state level)))
         (checks (some (lambda (item)
                         (and (stele/ui:menu-item-p item) (not (stele/ui:menu-item-items item))
                              (not (eq (stele/ui:menu-item-checked item) :none))))
                       items)))
    (:ul :class "ui-menu ui-native-menu" :role "menu" :style (level-style level)
         :data-level (level-id level)
      (loop for item in items
            for index from 0
            collect (item-node item index selected checks mnemonics)))))

(stele/ui:defcomponent menu-bar-view (state)
  "The menu bar of the main window."
  (let ((open (state-bar state))
        (levels (state-levels state))
        (mnemonics (state-mnemonics state)))
    (:div :class "ui-menu-bar ui-native-menu-bar" :role "menubar"
      (loop for menu in (state-menus state)
            for index from 0
            collect (:span :class (cond ((not (eql index open)) "ui-menu-title")
                                        (levels "ui-menu-title ui-open")
                                        (t "ui-menu-title ui-highlight"))
                           :role "menuitem" :aria-haspopup "menu" :data-index index
                      (label-nodes (car menu) mnemonics))))))

(stele/ui:defcomponent menu-layer-view (state owner)
  "The menus that are open in the page of the window of OWNER (an APPLICATION)."
  (:div :class "ui-native-menu-layer"
    (loop for level in (state-levels state)
          when (and (eq (level-owner level) owner) (null (level-popup level)))
            collect (stele/ui:keyed level (menu-level-view level)))))

(defun ensure-layer (state owner)
  "Mount the layer of the menus in the page of OWNER's window, once."
  (let ((backend (application-backend owner)))
    (unless (assoc backend (state-layers state))
      (push (cons backend (stele/ui:mount (menu-layer-view state owner) "body" :backend backend))
            (state-layers state)))))

;;; ---- places: px of a window

(defun owner-zoom (level)
  (clairn/browser:browser-zoom (application-browser (level-owner level))))

(defun element-box (application element)
  "The border box of ELEMENT of the page of APPLICATION, px of its window:
left, top, right, bottom."
  (let ((zoom (clairn/browser:browser-zoom (application-browser application))))
    (multiple-value-bind (x y width height) (element-rect (application-backend application) element)
      (values (* x zoom) (* y zoom) (* (+ x width) zoom) (* (+ y height) zoom)))))

(defun inside-p (x y left top right bottom)
  (and (<= left x) (< x right) (<= top y) (< y bottom)))

(defun menu-element (level)
  "The element of the menu LEVEL shows (in its popup's page or its owner's)."
  (let ((application (or (level-popup level) (level-owner level))))
    (first (clairn/css:query-selector-all
            (backend-document (application-backend application))
            (format nil ".ui-native-menu[data-level=\"~D\"]" (level-id level))))))

(defun item-at (level x y)
  "The index of the item of LEVEL at X, Y (px of the window it is shown
in: its popup's, else its owner's), or NIL."
  (let ((application (or (level-popup level) (level-owner level)))
        (menu (menu-element level)))
    (when menu
      (dolist (element (clairn/css:query-selector-all menu "li[data-index]"))
        (multiple-value-bind (left top right bottom) (element-box application element)
          (when (inside-p x y left top right bottom)
            (return (parse-integer (clairn/dom:get-attribute element "data-index")))))))))

(defun item-box (level index)
  "The box of the item INDEX of LEVEL, px of the owner's window."
  (let* ((application (or (level-popup level) (level-owner level)))
         (menu (menu-element level))
         (element (and menu (find (princ-to-string index)
                                  (clairn/css:query-selector-all menu "li[data-index]")
                                  :key (lambda (e) (clairn/dom:get-attribute e "data-index"))
                                  :test #'equal))))
    (if element
        (multiple-value-bind (left top right bottom) (element-box application element)
          (if (level-popup level)
              (values (+ left (level-x level)) (+ top (level-y level))
                      (+ right (level-x level)) (+ bottom (level-y level)))
              (values left top right bottom)))
        (values (level-x level) (level-y level)
                (+ (level-x level) (level-width level)) (+ (level-y level) (level-height level))))))

(defun title-at (state application x y)
  "The index of the menu of the menu bar at X, Y of the main window, or NIL."
  (when (and (state-installed state) (backend-primary-p (application-backend application)))
    (let ((bar (state-bar-element state)))
      (when bar
        (dolist (element (clairn/css:query-selector-all bar "[data-index]"))
          (multiple-value-bind (left top right bottom) (element-box application element)
            (when (inside-p x y left top right bottom)
              (return (parse-integer (clairn/dom:get-attribute element "data-index"))))))))))

(defun state-bar-element (state)
  (first (clairn/css:query-selector-all (backend-document (state-primary state))
                                        ".ui-native-menu-bar")))

(defun title-box (state index)
  (let* ((application (backend-owner (state-primary state)))
         (bar (state-bar-element state))
         (element (and bar (find (princ-to-string index)
                                 (clairn/css:query-selector-all bar "[data-index]")
                                 :key (lambda (e) (clairn/dom:get-attribute e "data-index"))
                                 :test #'equal))))
    (if element
        (element-box application element)
        (values 0 0 0 0))))

;;; ---- the look of the application in the popups: its custom properties

(defparameter *theme-properties*
  '("color-scheme" "--ui-font" "--ui-bg" "--ui-surface" "--ui-fg" "--ui-muted" "--ui-line"
    "--ui-hover" "--ui-accent" "--ui-accent-fg" "--ui-selected" "--ui-radius" "--ui-gap"
    "--ui-control-height" "--ui-shadow" "--ui-menu-hover")
  "What a popup takes from the page of its window: the properties of ui.css
that an application sets (on :root, or on the element of its interface).")

(defun theme-style (application)
  "The custom properties of the interface of APPLICATION's page, as a style attribute."
  (let* ((backend (application-backend application))
         (window (stele/backend:backend-window backend))
         (document (backend-document backend))
         (element (or (first (clairn/css:query-selector-all document ".ui-interface"))
                      (clairn/dom:document-body document))))
    (handler-case
        (let ((style (clairn/script:dom-call window window "getComputedStyle" element)))
          (with-output-to-string (out)
            (dolist (name *theme-properties*)
              (let ((value (clairn/script:dom-call window style "getPropertyValue" name)))
                (when (and (stringp value) (plusp (length (string-trim " " value))))
                  (format out "~A:~A;" name (string-trim " " value)))))))
      (error () nil))))

;;; ---- opening and closing menus

(defun popups-possible-p (state owner)
  (and (not (state-no-popups state))
       (not (equal (clairn/platform:getenv "STELE_MENUS") "page"))
       (backend-platform-window (application-backend owner))
       t))

(defun parent-window (level)
  "The window the popup of LEVEL is a popup of: the popup of the menu it
opens from, else its owner's window; and where that is (px of the owner's window)."
  (let* ((levels (state-levels (level-state level)))
         (before (loop for (a b) on levels when (eq b level) return a)))
    (if (and before (level-popup before) (eq (level-kind level) :submenu))
        (values (stele/backend:backend-os-window (application-backend (level-popup before)))
                (level-x before) (level-y before))
        (values (backend-platform-window (application-backend (level-owner level))) 0 0))))

(defun open-level (state level)
  "Show the menu LEVEL (its items, where it was asked to be): in a popup
window, else in the page of its owner's window."
  (setf (state-levels state) (append (state-levels state) (list level))
        ;; (the keyboard goes to the new popup: what lost it is not looked at)
        (state-focus-check state) nil)
  (unless (and (popups-possible-p state (level-owner level))
               (open-popup state level))
    (show-in-page state level))
  level)

(defun open-popup (state level)
  "Show LEVEL in a popup window.  False when there is none."
  (let* ((owner (level-owner level))
         (zoom (owner-zoom level))
         (primary (state-primary state))
         (popup (make-application :width 1200 :height 1600 :primary primary))
         (backend (application-backend popup))
         (document (backend-document backend))
         (root (clairn/dom:document-element document)))
    (clairn/dom:set-attribute root "class" "ui-menu-popup")
    (let ((theme (theme-style owner)))
      (when theme (clairn/dom:set-attribute root "style" theme)))
    (clairn/browser:browser-set-zoom (application-browser popup) zoom)
    (setf (level-popup level) popup
          (level-node level) (stele/ui:mount (menu-level-view level) nil :backend backend))
    (push backend (backend-popups primary))
    (application-flush popup)
    ;; its size: the menu's
    (let* ((menu (menu-element level))
           (width (if menu (multiple-value-bind (l to r) (element-box popup menu)
                             (declare (ignore to)) (ceiling (- r l)))
                      100))
           (height (if menu (multiple-value-bind (l to r b) (element-box popup menu)
                              (declare (ignore l r)) (ceiling (- b to)))
                       100)))
      (clairn/browser:browser-resize (application-browser popup) width height)
      (setf (level-width level) width (level-height level) height
            (level-x level) (round (car (level-asked level)))
            (level-y level) (round (cdr (level-asked level))))
      (multiple-value-bind (parent px py) (parent-window level)
        (let ((window (and parent
                           (clairn/platform:open-window (popup-handler state level popup)
                                                        :popup :menu :parent parent
                                                        :x (- (level-x level) px)
                                                        :y (- (level-y level) py)
                                                        :width width :height height))))
          (cond (window
                 (setf (stele/backend:backend-os-window backend) window)
                 t)
                (t
                 ;; (no popup windows here: the menus are in the pages from now on)
                 (setf (state-no-popups state) t)
                 (discard-popup state level)
                 nil)))))))

(defun discard-popup (state level)
  (let ((popup (level-popup level)))
    (when popup
      (let ((backend (application-backend popup)))
        (when (level-node level)
          (stele/ui:unmount (level-node level) :backend backend))
        (setf (backend-popups (state-primary state))
              (remove backend (backend-popups (state-primary state))))
        (when (stele/backend:backend-os-window backend)
          (clairn/platform:close-window (stele/backend:backend-os-window backend))))
      (setf (level-popup level) nil (level-node level) nil))))

(defun show-in-page (state level)
  "Show LEVEL in the page of its owner's window, where it was asked to be,
turned over at the edges of the window."
  (let* ((owner (level-owner level))
         (browser (application-browser owner)))
    (ensure-layer state owner)
    (setf (level-x level) (round (car (level-asked level)))
          (level-y level) (round (cdr (level-asked level))))
    (application-flush owner)
    (let ((menu (menu-element level)))
      (when menu
        (multiple-value-bind (left top right bottom) (element-box owner menu)
          (let ((width (- right left)) (height (- bottom top))
                (window-width (clairn/browser:browser-width browser))
                (window-height (clairn/browser:browser-height browser)))
            (setf (level-width level) (ceiling width) (level-height level) (ceiling height))
            (multiple-value-bind (x y) (placed level width height window-width window-height)
              (setf (level-x level) x (level-y level) y))))))))

(defun placed (level width height window-width window-height)
  "Where LEVEL goes in a window of WINDOW-WIDTH x WINDOW-HEIGHT: where it
was asked to be, turned over (or slid) when it would go out of it."
  (destructuring-bind (ask-x . ask-y) (level-asked level)
    (destructuring-bind (left top right bottom) (level-anchor level)
      (declare (ignore right bottom))
      (let ((x ask-x) (y ask-y))
        (when (> (+ x width) window-width)
          (setf x (if (and (member (level-kind level) '(:submenu :context))
                           (>= (- left width) 0))
                      (if (eq (level-kind level) :submenu) (+ (- left width) 3) (- ask-x width))
                      (- window-width width))))
        (when (> (+ y height) window-height)
          (setf y (cond ((and (eq (level-kind level) :bar) (>= (- top height) 0)) (- top height))
                        ((and (eq (level-kind level) :context) (>= (- ask-y height) 0))
                         (- ask-y height))
                        (t (- window-height height)))))
        (values (round (max 0 x)) (round (max 0 y)))))))

(defun level-moved (state level x y)
  "The system put the popup of LEVEL at X, Y relative to its parent: when it
slid the popup over what it opens from, turn it over."
  (declare (ignore state))
  (multiple-value-bind (parent px py) (parent-window level)
    (declare (ignore parent))
    (let ((x (+ x px)) (y (+ y py))
          (asked-x (level-x level)) (asked-y (level-y level))
          (moved nil))
      (destructuring-bind (left top right bottom) (level-anchor level)
        (declare (ignore right bottom))
        (when (and (< x asked-x) (not (member :x (level-flipped level)))
                   (member (level-kind level) '(:submenu :context)))
          (push :x (level-flipped level))
          (setf x (if (eq (level-kind level) :submenu)
                      (+ (- left (level-width level)) 3)
                      (- asked-x (level-width level)))
                moved t))
        (when (and (< y asked-y) (not (member :y (level-flipped level)))
                   (member (level-kind level) '(:bar :context)))
          (push :y (level-flipped level))
          (setf y (if (eq (level-kind level) :bar)
                      (- top (level-height level))
                      (- asked-y (level-height level)))
                moved t)))
      (setf (level-x level) (round x) (level-y level) (round y))
      (when moved
        (clairn/platform:set-window-position
         (- (level-x level) px) (- (level-y level) py)
         (stele/backend:backend-os-window (application-backend (level-popup level))))))))

(defun close-level (state level)
  (discard-popup state level)
  (setf (state-levels state) (remove level (state-levels state))))

(defun close-levels-after (state level)
  "Close the menus opened from LEVEL."
  (dolist (other (reverse (rest (member level (state-levels state)))))
    (close-level state other)))

(defun close-menus (state)
  "Close every menu, and leave the menu bar."
  (dolist (level (reverse (state-levels state)))
    (close-level state level))
  (setf (state-bar state) nil
        (state-mnemonics state) nil
        (state-press state) nil
        (state-alt state) nil))

(defun first-enabled (items &optional (from 0) (step 1))
  "The index of the first item from FROM (going by STEP, round) that can
be chosen, or NIL."
  (let ((n (length items)))
    (when (plusp n)
      (loop repeat n
            for index = (mod from n) then (mod (+ index step) n)
            when (item-enabled-p (nth index items)) return index))))

(defun open-bar-menu (state index &key select)
  "Open the menu INDEX of the menu bar (closing what is open); SELECT: its
first item is selected (from the keyboard)."
  (close-menus-only state)
  (let ((menus (state-menus state)))
    (when (and menus (< -1 index (length menus)))
      (setf (state-bar state) index)
      (multiple-value-bind (left top right bottom) (title-box state index)
        (declare (ignore right))
        ;; (below the menu bar)
        (let ((bar (state-bar-element state)))
          (when bar
            (setf bottom (nth-value 3 (element-box (backend-owner (state-primary state)) bar)))))
        (let ((level (make-instance 'level :state state :kind :bar
                                           :owner (backend-owner (state-primary state))
                                           :path (list index)
                                           :asked (cons left bottom)
                                           :anchor (list left top left bottom))))
          (when select
            (setf (level-selected level) (first-enabled (level-items level))))
          (open-level state level))))))

(defun close-menus-only (state)
  (dolist (level (reverse (state-levels state)))
    (close-level state level)))

(defun open-submenu (state level index &key select)
  "Open the menu of the item INDEX of LEVEL beside it."
  (close-levels-after state level)
  (let ((item (nth index (level-items level))))
    (when (and (item-enabled-p item) (stele/ui:menu-item-items item))
      (setf (level-selected level) index)
      (multiple-value-bind (left top right bottom) (item-box level index)
        (declare (ignore left bottom))
        (let* ((menu-left (level-x level))
               (menu-right (+ (level-x level) (level-width level)))
               (sub (make-instance 'level :state state :kind :submenu
                                          :owner (level-owner level)
                                          :path (and (level-path level)
                                                     (append (level-path level) (list index)))
                                          :items (stele/ui:menu-item-items item)
                                          :asked (cons (- menu-right 3) (- top 7))
                                          :anchor (list menu-left top right top))))
          (when select
            (setf (level-selected sub) (first-enabled (level-items sub))))
          (open-level state sub))))))

(defun activate (state level index)
  "Choose the item INDEX of LEVEL: open its menu, or close the menus and
call its function."
  (let ((item (nth index (level-items level))))
    (when (item-enabled-p item)
      (if (stele/ui:menu-item-items item)
          (open-submenu state level index :select t)
          (let ((owner (level-owner level)))
            (close-menus state)
            (with-application (owner)
              (stele/ui:with-error-dialog (funcall (stele/ui:menu-item-function item))))
            ;; (the owner's window draws what changed)
            (let ((window (backend-platform-window (application-backend owner))))
              (when window
                (clairn/platform:post-window-event window '(:refresh)))))))))

;;; ---- the events

(defun menu-event (application event)
  "The menus' part of EVENT of the window of APPLICATION: true when they took it."
  (let ((state (backend-state (application-backend application))))
    (and state (state-event state application event))))

(defun state-event (state application event)
  (let ((level (find application (state-levels state) :key #'level-popup)))
    (case (first event)
      ((:key :key-up :text) (key-event state application event))
      ((:mouse-down :mouse-up :mouse-move :wheel)
       (when (eq (first event) :mouse-down)
         (setf (state-alt state) nil))
       (if level
           (popup-pointer state level event)
           (window-pointer state application event)))
      (:moved
       (when level (level-moved state level (second event) (third event)))
       t)
      (:focus-out
       (setf (state-alt state) nil)
       (when (state-levels state)
         ;; (to another of the program's windows, or away: seen after the
         ;; focus has gone where it goes)
         (setf (state-focus-check state) (+ (clairn/platform:current-time-ms) 80))
         (clairn/platform:schedule-tick 100))
       t)
      (:tick
       (let ((at (state-focus-check state)))
         (when (and at (>= (clairn/platform:current-time-ms) at))
           (setf (state-focus-check state) nil)
           (unless (clairn/platform:focused-os-window)
             (close-menus state))))
       nil)
      (:resize
       (when (find application (state-levels state) :key #'level-owner)
         (close-menus state))
       nil)
      (t nil))))

(defun level-at (state application x y)
  "The innermost menu at X, Y of the window of APPLICATION, and the point
in the window of that menu: in a popup, X and Y less where it is."
  (dolist (level (reverse (state-levels state)))
    (when (eq (level-owner level) application)
      (let ((left (level-x level)) (top (level-y level)))
        (when (inside-p x y left top (+ left (level-width level)) (+ top (level-height level)))
          (return (if (level-popup level)
                      (values level (- x left) (- y top))
                      (values level x y))))))))

(defun window-pointer (state application event)
  "An event of the pointer in a window (not a popup of a menu)."
  (destructuring-bind (kind &optional (x 0) (y 0) &rest rest) event
    (declare (ignore rest))
    (let ((levels (state-levels state))
          (title (and (or (eq kind :mouse-down)
                          (and (member kind '(:mouse-move :mouse-up)) (state-levels state)))
                      (title-at state application x y))))
      (multiple-value-bind (level lx ly) (and levels (level-at state application x y))
        (case kind
          (:wheel (and levels t))
          (:mouse-down
           (cond (title
                  (if (and levels (eql title (state-bar state)) (eq (level-kind (first levels)) :bar))
                      (close-menus state)
                      (progn (open-bar-menu state title)
                             (setf (state-press state) (cons title nil))))
                  t)
                 (level (popup-pointer state level (list kind lx ly)) t)
                 (levels (close-menus state) t)
                 ;; (the menu bar highlighted from the keyboard: left)
                 (t (when (state-bar state) (close-menus state))
                    nil)))
          (:mouse-move
           (let ((press (state-press state)))
             (when (and press (not (eql title (car press))))
               (setf (cdr press) t)))
           (cond ((and title levels (eq (level-kind (first levels)) :bar)
                       (not (eql title (state-bar state))))
                  ;; along the menu bar, the menus open in turn
                  (open-bar-menu state title)
                  (when (state-press state) (setf (state-press state) (cons title t)))
                  t)
                 (level (popup-pointer state level (list kind lx ly)) t)
                 (levels t)
                 (t nil)))
          (:mouse-up
           (let ((press (shiftf (state-press state) nil)))
             (cond (level
                    ;; (pressed on the menu bar and let go on an item)
                    (popup-pointer state level (list kind lx ly) (and press t))
                    t)
                   (press t)
                   (levels t)
                   (t nil))))
          (t nil))))))

(defun popup-pointer (state level event &optional dragged)
  "An event of the pointer at a menu (LEVEL), in the window it is shown in.
DRAGGED: the button was pressed on the menu bar."
  (destructuring-bind (kind &optional (x 0) (y 0) &rest rest) event
    (declare (ignore rest))
    (let* ((index (item-at level x y))
           (item (and index (nth index (level-items level)))))
      (case kind
        (:mouse-move
         (when (and index (not (eql index (level-selected level))))
           (setf (level-selected level) (and (stele/ui:menu-item-p item) index))
           (if (and (item-enabled-p item) (stele/ui:menu-item-items item))
               (open-submenu state level index)
               (close-levels-after state level))))
        (:mouse-down
         (when (and (item-enabled-p item) (stele/ui:menu-item-items item))
           (open-submenu state level index)))
        (:mouse-up
         ;; (only on the item the pointer went to: not the release of the
         ;; press that opened the menu)
         (when (and index (or dragged (eql index (level-selected level)))
                    (item-enabled-p item) (not (stele/ui:menu-item-items item)))
           (activate state level index))))
      t)))

;;; ---- the keyboard

(defun bar-window-p (state application)
  (and (state-installed state) (state-menus state)
       (backend-primary-p (application-backend application))))

(defun menu-for-mnemonic (state char)
  (position char (state-menus state) :key (lambda (menu) (mnemonic-char (car menu)))))

(defun key-event (state application event)
  (let ((active (or (state-levels state) (state-bar state))))
    (case (first event)
      (:text
       (cond (active t)
             ((state-drop-text state) (setf (state-drop-text state) nil) t)
             (t nil)))
      (:key-up
       ;; Alt alone: into the menu bar (or out of it)
       (let ((alone (shiftf (state-alt state) nil)))
         (cond ((and alone active) (close-menus state) t)
               ((and alone (bar-window-p state application))
                (setf (state-bar state) 0 (state-mnemonics state) t)
                t)
               (t (unless active (setf (state-mnemonics state) nil))
                  nil))))
      (:key
       (destructuring-bind (name &optional ctrl alt shift) (rest event)
         (declare (ignore shift))
         (setf (state-drop-text state) nil)
         (cond
           ((eq name :alt)
            (setf (state-alt state) t)
            (when (bar-window-p state application)
              (setf (state-mnemonics state) t))
            (and active t))
           (t
            (setf (state-alt state) nil)
            (cond
              (active (active-key state name ctrl alt) t)
              ((not (bar-window-p state application)) nil)
              ((eq name :f10)
               (setf (state-mnemonics state) t)
               (open-bar-menu state 0 :select t)
               t)
              ((and alt (not ctrl) (key-char name) (menu-for-mnemonic state (key-char name)))
               (setf (state-mnemonics state) t
                     (state-drop-text state) t)
               (open-bar-menu state (menu-for-mnemonic state (key-char name)) :select t)
               t)
              (t (setf (state-mnemonics state) nil)
                 nil)))))))))

(defun active-key (state name ctrl alt)
  "A key while a menu is open, or the menu bar is highlighted."
  (let* ((levels (state-levels state))
         (level (car (last levels)))
         (bar (state-bar state))
         (count (length (state-menus state))))
    (flet ((move-bar (step)
             (let ((index (mod (+ bar step) count)))
               (if levels
                   (open-bar-menu state index :select t)
                   (setf (state-bar state) index)))))
      (cond
        ((or ctrl (eq name :f10)) (close-menus state))
        ((null level)
         ;; the menu bar is highlighted
         (case name
           ((:down :up :return :space) (open-bar-menu state bar :select t))
           (:left (move-bar -1))
           (:right (move-bar 1))
           (:escape (close-menus state))
           (t (let* ((char (key-char name))
                     (index (and char (menu-for-mnemonic state char))))
                (when index (open-bar-menu state index :select t))))))
        (t
         (let ((items (level-items level))
               (selected (level-selected level)))
           (case name
             (:escape
              (if (and (rest levels) (eq (level-kind level) :submenu))
                  (close-level state level)
                  (close-menus state)))
             (:down (setf (level-selected level)
                          (first-enabled items (if selected (1+ selected) 0))))
             (:up (setf (level-selected level)
                        (first-enabled items (if selected (1- selected) -1) -1)))
             (:home (setf (level-selected level) (first-enabled items 0)))
             (:end (setf (level-selected level) (first-enabled items -1 -1)))
             ((:return :space)
              (when selected (activate state level selected)))
             (:right
              (let ((item (and selected (nth selected items))))
                (cond ((and (item-enabled-p item) (stele/ui:menu-item-items item))
                       (open-submenu state level selected :select t))
                      (bar (move-bar 1)))))
             (:left
              (cond ((and (rest levels) (eq (level-kind level) :submenu))
                     (close-level state level))
                    (bar (move-bar -1))))
             (t
              (let ((char (key-char name)))
                (when char
                  (if (and alt bar (menu-for-mnemonic state char))
                      (open-bar-menu state (menu-for-mnemonic state char) :select t)
                      (item-mnemonic state level char))))))))))))

(defun item-mnemonic (state level char)
  "The key CHAR in the menu LEVEL: the only item with that mnemonic is
chosen; of several, the next is selected."
  (let* ((items (level-items level))
         (matches (loop for item in items
                        for index from 0
                        when (and (item-enabled-p item)
                                  (eql (mnemonic-char (stele/ui:menu-item-label item)) char))
                          collect index)))
    (cond ((null matches) nil)
          ((null (rest matches)) (activate state level (first matches)))
          (t (setf (level-selected level)
                   (or (find-if (lambda (i) (> i (or (level-selected level) -1))) matches)
                       (first matches)))))))

;;; ---- the popup windows

(defun popup-handler (state level popup)
  "The handler of the popup window of LEVEL, whose page is POPUP's: its
events are frames, and the menus take its input."
  (lambda (event canvas)
    (case (first event)
      (:init
       (fit-browser popup canvas)
       (application-flush popup)
       (application-draw popup canvas)
       ;; (once it is shown: where it is)
       (clairn/platform:post-window-event (clairn/platform:current-window) '(:placed))
       t)
      ;; where the system put it: on X11, SDL when it showed it; on Wayland
      ;; the compositor, later (:MOVED)
      (:placed
       (when (eq (level-popup level) popup)
         (multiple-value-bind (x y) (clairn/platform:window-position)
           (when x (level-moved state level x y))))
       nil)
      ;; (the system closed it: Wayland's popup_done)
      (:close-requested
       (when (eq (level-popup level) popup)
         (close-menus state))
       nil)
      (t (and (application-event popup event canvas) t)))))

;;; ---- the standard menus

(defparameter *standard-labels*
  '(:file "File" :edit "Edit" :view "View" :quit "Quit"
    :undo "Undo" :redo "Redo" :cut "Cut" :copy "Copy" :paste "Paste" :delete "Delete"
    :select-all "Select All" :actual-size "Actual Size" :zoom-in "Zoom In"
    :zoom-out "Zoom Out" :full-screen "Toggle Full Screen")
  "The labels of the standard menus and of their items (a plist).  The
labels given to UI:INSTALL-COMMANDS (:EDIT-LABEL, :VIEW-LABEL, :QUIT-LABEL)
are used in place of these.")

(defun standard-label (state key)
  (or (getf (state-labels state) key) (getf *standard-labels* key)))

(defun send-key (application name &key ctrl shift)
  "The key NAME pressed in the page of APPLICATION's window (as the user would)."
  (clairn/browser:browser-page-event (application-browser application)
                                     (list :key name ctrl nil shift)))

(defparameter *zoom-levels* '(0.5d0 0.67d0 0.75d0 0.8d0 0.9d0 1d0 1.1d0 1.25d0 1.5d0 1.75d0 2d0 2.5d0 3d0))

(defun zoom-application (state how)
  "Zoom the pages of the windows of the application: :IN, :OUT or :RESET."
  (let* ((primary (state-primary state))
         (zoom (clairn/browser:browser-zoom (backend-browser primary)))
         (new (ecase how
                (:reset 1d0)
                (:in (or (find-if (lambda (z) (> z (+ zoom 1d-3))) *zoom-levels*) zoom))
                (:out (or (find-if (lambda (z) (< z (- zoom 1d-3))) (reverse *zoom-levels*)) zoom)))))
    (close-menus state)
    (dolist (backend (stele/backend:backend-all-windows primary))
      (clairn/browser:browser-set-zoom (backend-browser backend) new)
      (let ((window (backend-platform-window backend)))
        (when window (clairn/platform:post-window-event window '(:refresh)))))))

(defun toggle-full-screen (state)
  (let ((window (backend-platform-window (state-primary state))))
    (when window
      (clairn/platform:set-window-fullscreen (not (clairn/platform:window-fullscreen-p window))
                                             window))))

(defun quit-item (state)
  (stele/ui:make-menu-item (standard-label state :quit)
                     (lambda () (stele/ui:quit-application :confirm t))
                     :key "Ctrl+Q"))

(defun standard-menus (state)
  (let ((main (backend-owner (state-primary state))))
    (flet ((item (key function &optional shortcut)
             (stele/ui:make-menu-item (standard-label state key) function :key shortcut))
           (edit (name &key ctrl shift)
             (lambda () (send-key main name :ctrl ctrl :shift shift))))
      (list (list* (standard-label state :edit)
                   (list (item :undo (edit :z :ctrl t) "Ctrl+Z")
                         (item :redo (edit :z :ctrl t :shift t) "Ctrl+Shift+Z")
                         :separator
                         (item :cut (edit :x :ctrl t) "Ctrl+X")
                         (item :copy (edit :c :ctrl t) "Ctrl+C")
                         (item :paste (edit :v :ctrl t) "Ctrl+V")
                         (item :delete (edit :delete) "Delete")
                         :separator
                         (item :select-all (edit :a :ctrl t) "Ctrl+A")))
            (list* (standard-label state :view)
                   (list (item :actual-size (lambda () (zoom-application state :reset)) "Ctrl+0")
                         (item :zoom-in (lambda () (zoom-application state :in)) "Ctrl+Plus")
                         (item :zoom-out (lambda () (zoom-application state :out)) "Ctrl+-")
                         :separator
                         (item :full-screen (lambda () (toggle-full-screen state)) "F11")))))))

(defun bar-menus (state)
  "The menus of the menu bar: the application's, Quit at the end of the
first, then Edit and View."
  (let ((menus (stele/ui:application-menus)))
    (append (if menus
                (cons (append (first menus) (list :separator (quit-item state)))
                      (rest menus))
                (list (list (standard-label state :file) (quit-item state))))
            (standard-menus state))))

(defun standard-key (state name ctrl alt shift)
  "The keys of the standard menus that the page did not take: true when
one was used."
  (declare (ignore shift))
  (cond (alt nil)
        ((and ctrl (member name '(:= :+))) (zoom-application state :in) t)
        ((and ctrl (eq name :-)) (zoom-application state :out) t)
        ((and ctrl (eq name :|0|)) (zoom-application state :reset) t)
        ((and ctrl (eq name :q))
         (let ((stele/ui:*backend* (state-primary state)))
           (stele/ui:with-error-dialog (stele/ui:quit-application :confirm t)))
         t)
        ((and (not ctrl) (eq name :f11)) (toggle-full-screen state) t)
        (t nil)))

;;; ---- the backend

(defun install-menu-bar (backend &key edit-label view-label quit-label)
  "Show the menu bar in the main window of BACKEND's application."
  (let* ((primary (backend-primary backend))
         (state (ensure-menu-state primary)))
    (setf (state-labels state)
          (append (and edit-label (list :edit edit-label))
                  (and view-label (list :view view-label))
                  (and quit-label (list :quit quit-label))))
    (unless (state-installed state)
      (setf (state-installed state) t)
      (let ((stele/ui:*backend* primary))
        (setf (state-bar-node state) (stele/ui:mount (menu-bar-view state) "body" :backend primary))
        (clairn/dom:set-attribute (clairn/dom:document-body (backend-document primary))
                                  "class" "ui-has-menu-bar")
        (setf (state-reaction state)
              (stele/ui:autorun (lambda () (setf (state-menus state) (bar-menus state))))))
      (setf (clairn/browser:browser-embedder (backend-browser primary))
            (clairn/browser:make-embedder
             :key-fn (lambda (browser name ctrl alt shift)
                       (declare (ignore browser))
                       (standard-key state name ctrl alt shift)))))
    state))

(defmethod stele/ui:install-commands :after ((backend clairn-backend)
                                       &key edit-label view-label quit-label &allow-other-keys)
  (install-menu-bar backend :edit-label edit-label :view-label view-label :quit-label quit-label))

(defmethod stele/ui:end-application :after ((backend clairn-backend))
  (let ((state (backend-state backend)))
    (when state
      (close-menus state)
      (when (state-reaction state)
        (stele/ui:stop (shiftf (state-reaction state) nil))))))

(defmethod stele/ui:native-menus-p ((backend clairn-backend))
  ;; (read as the interfaces are rendered: they are rendered again without
  ;; their menu bars once it is installed)
  (state-installed (ensure-menu-state backend)))

(defmethod stele/ui:display-popup-menu ((backend clairn-backend) items x y)
  (let* ((state (ensure-menu-state backend))
         (owner (backend-owner backend))
         (zoom (clairn/browser:browser-zoom (backend-browser backend)))
         (x (* x zoom))
         (y (* y zoom)))
    (close-menus state)
    (open-level state (make-instance 'level :state state :kind :context :owner owner
                                            :items items :asked (cons x y)
                                            :anchor (list x y x y)))
    t))

(setf stele/window:*event-filter* 'menu-event)
