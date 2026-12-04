;;;; The backend of Stele's GUI framework (stele/ui) that Clairn draws
;;;; (docs/gui-engine.md 5.1).
;;;;
;;;; The nodes of the display are the nodes of a document of clairn/dom shown
;;;; in a BROWSER (BROWSER-SHOW-DOCUMENT).  Properties follow the rule of the
;;;; framework's DOM backend (ui/dom.lisp): :CLASS is the class attribute,
;;;; :STYLE and names with a hyphen are attributes, the others are the
;;;; properties of the DOM interface of the element (value, checked,
;;;; disabled...), set as a script would set them (clairn/script:set-dom-property)
;;;; although the scripts of the page do not run.  The elements of drawings
;;;; are SVG, whose properties are all attributes.  Listeners are Lisp
;;;; functions (clairn/script:add-lisp-listener), called with the event of
;;;; clairn/script, which EVENT-GET reads.
;;;;
;;;; The framework asks for FLUSH (REQUEST-FLUSH): the window loop
;;;; (window.lisp) calls UI:FLUSH after each event, then brings the page up
;;;; to date and draws it.
;;;;
;;;; Each window of the system has a backend of its own, with its BROWSER
;;;; and document: the main window's (the primary backend, UI:*BACKEND*)
;;;; and one for each interface shown with UI:DISPLAY :WINDOW :SYSTEM (made
;;;; by UI:DISPLAY-SYSTEM-WINDOW, window.lisp).  The framework keeps with
;;;; each component and listener the backend it was made with, so nodes are
;;;; made in the right document, listeners run with their window's backend
;;;; and dialogs and menus opened there are shown there.  What belongs to the
;;;; application is the primary's: the flush asked for (UI:FLUSH runs every
;;;; observer, of every window), its end, the clipboard, the errors, the
;;;; keys of the commands.

(defpackage :stele/backend
  (:use :cl)
  (:import-from :stele/ui) (:import-from :stele/recent) (:import-from :clairn/util)
  (:import-from :clairn/platform) (:import-from :clairn/encoding) (:import-from :clairn/dom)
  (:import-from :clairn/css) (:import-from :clairn/native-element)
  (:import-from :clairn/script)
  (:import-from :clairn/browser
                #:browser #:browser-document #:browser-window-of-page #:browser-width
                #:browser-height)
  (:export #:clairn-backend #:backend-browser #:backend-window #:backend-document
           #:backend-flush-requested #:backend-title #:backend-take-title
           #:backend-errors #:backend-root #:backend-ended #:backend-main-interface
           #:apply-window-options
           #:backend-primary #:backend-primary-p #:backend-windows #:backend-all-windows
           #:backend-interface #:backend-os-window #:backend-closed #:backend-owner
           #:backend-platform-window #:install-window-commands
           #:backend-popups #:backend-every-page #:backend-menu-state #:element-rect
           #:menu-bar-height
           #:*application-id* #:application-id
           #:*message-box-function* #:*data-directory* #:data-directory))

(in-package :stele/backend)

(defclass clairn-backend ()
  ((browser :initarg :browser :reader backend-browser)
   ;; NIL in the main window's backend; in another window's, the main one's
   (primary :initarg :primary :initform nil)
   ;; in the primary: the backends of the other windows that are open, oldest first
   (windows :initform '() :accessor backend-windows)
   ;; in another window's: the interface it shows, its window of the
   ;; platform (or NIL without one: tests), true once it is closed
   (interface :initform nil :accessor backend-interface)
   (os-window :initform nil :accessor backend-os-window)
   (closed :initform nil :accessor backend-closed)
   ;; the APPLICATION (window.lisp) whose backend it is
   (owner :initform nil :accessor backend-owner)
   ;; in the primary: the arguments of each UI:INSTALL-COMMANDS, given to
   ;; every window
   (commands :initform '() :accessor backend-commands)
   ;; in the primary: the backends of the popup windows of the menus that
   ;; are open (menus.lisp), and the state of the menus
   (popups :initform '() :accessor backend-popups)
   (menu-state :initform nil :accessor backend-menu-state)
   ;; true: the framework asked for UI:FLUSH
   (flush-requested :initform nil)
   ;; the title the application asked for, until the window takes it
   (title :initform nil :accessor backend-title)
   (title-changed :initform nil :accessor title-changed)
   ;; the clipboard when the platform has none
   (clipboard :initform nil)
   ;; the messages of the errors that no restart was chosen for, newest first
   (errors :initform '())
   ;; true when the application has ended (UI:QUIT-APPLICATION): the window closes
   (ended :initform nil)
   ;; the main interface (UI:INTERFACE-DISPLAYED), whose size, minimum size
   ;; and icon the window has
   (main-interface :initform nil :accessor backend-main-interface))
  (:documentation "The backend of Stele's framework whose display is the document of
a Clairn BROWSER."))

(defun backend-primary (backend)
  "The backend of the main window of BACKEND's application."
  (or (slot-value backend 'primary) backend))

(defun backend-primary-p (backend)
  (null (slot-value backend 'primary)))

(defun backend-all-windows (backend)
  "The backends of every window of BACKEND's application, the main one first."
  (let ((primary (backend-primary backend)))
    (cons primary (backend-windows primary))))

(defun backend-every-page (backend)
  "The backends of every page of BACKEND's application: its windows' and
those of the popup windows of its menus."
  (let ((primary (backend-primary backend)))
    (append (backend-all-windows primary) (backend-popups primary))))

;; (what is the application's: the primary's)
(defun backend-flush-requested (backend)
  (slot-value (backend-primary backend) 'flush-requested))
(defun (setf backend-flush-requested) (value backend)
  (setf (slot-value (backend-primary backend) 'flush-requested) value))
(defun backend-ended (backend)
  (slot-value (backend-primary backend) 'ended))
(defun (setf backend-ended) (value backend)
  (setf (slot-value (backend-primary backend) 'ended) value))
(defun backend-clipboard (backend)
  (slot-value (backend-primary backend) 'clipboard))
(defun (setf backend-clipboard) (value backend)
  (setf (slot-value (backend-primary backend) 'clipboard) value))
(defun backend-errors (backend)
  (slot-value (backend-primary backend) 'errors))
(defun (setf backend-errors) (value backend)
  (setf (slot-value (backend-primary backend) 'errors) value))

(defun backend-platform-window (backend)
  "The window of the platform (a clairn/platform:os-window) BACKEND draws in, or NIL."
  (if (backend-primary-p backend)
      (clairn/platform:main-window)
      (backend-os-window backend)))

(defun backend-document (backend)
  (browser-document (backend-browser backend)))

(defun backend-window (backend)
  (browser-window-of-page (backend-browser backend)))

(defun backend-root (backend)
  "The element that MOUNT puts the application into by default: the body."
  (clairn/dom:document-body (backend-document backend)))

(defun backend-take-title (backend)
  "The title the application set since the last call, or NIL."
  (when (title-changed backend)
    (setf (title-changed backend) nil)
    (backend-title backend)))

;;; ---- nodes

(defparameter *svg-tags* '("svg" "g" "line" "rect" "circle" "ellipse" "polygon" "polyline"
                           "path" "text" "tspan" "image"))

(defun svg-node-p (node)
  (and (clairn/dom:element-p node) (eq (clairn/dom:element-namespace node) :svg)))

(defmethod stele/ui:make-element-node ((backend clairn-backend) tag)
  (clairn/dom:make-element (backend-document backend) tag
                           :namespace (if (member tag *svg-tags* :test #'string=) :svg :html)))

(defmethod stele/ui:make-text-node ((backend clairn-backend) string)
  (clairn/dom:make-text (backend-document backend) string))

(defmethod stele/ui:set-node-text ((backend clairn-backend) node string)
  (clairn/dom:set-text-content node string))

;;; ---- properties

(defun attribute-name (key)
  (case key
    (:class "class")
    (:for "for")
    (t (string-downcase (symbol-name key)))))

(defun svg-attribute-name (key)
  (if (eq key :viewbox) "viewBox" (attribute-name key)))

(defun attribute-property-p (key)
  "True when the property KEY is set as an attribute (as ui/dom.lisp does)."
  (or (member key '(:class :style :role :list :for))
      (find #\- (symbol-name key))))

(defparameter *property-names*
  '((:tabindex . "tabIndex") (:readonly . "readOnly") (:colspan . "colSpan")
    (:rowspan . "rowSpan") (:maxlength . "maxLength") (:selectedindex . "selectedIndex")
    (:contenteditable . "contentEditable") (:spellcheck . "spellcheck")
    (:autofocus . "autofocus") (:draggable . "draggable") (:innerhtml . "innerHTML"))
  "The names of the properties of the DOM interfaces that are not the
keyword in lower case.")

(defun property-name (key)
  (or (cdr (assoc key *property-names*))
      (string-downcase (symbol-name key))))

(defun attribute-value (value)
  (cond ((stringp value) value)
        ((eq value t) "")
        (t (princ-to-string value))))

(defmethod stele/ui:set-property ((backend clairn-backend) node name value)
  (cond ((svg-node-p node)
         (clairn/dom:set-attribute node (svg-attribute-name name) (attribute-value value)))
        ((attribute-property-p name)
         (clairn/dom:set-attribute node (attribute-name name) (attribute-value value)))
        ((eq name :value)
         ;; what the user may have changed: only a different value is set
         ;; (setting it moves the caret)
         (let ((window (backend-window backend)))
           (unless (equal (clairn/script:dom-property window node "value") value)
             (clairn/script:set-dom-property window node "value" value))))
        (t
         (clairn/script:set-dom-property (backend-window backend) node (property-name name)
                                         (if (eq value :false) nil value)))))

(defmethod stele/ui:remove-property ((backend clairn-backend) node name old-value)
  (cond ((svg-node-p node)
         (clairn/dom:remove-attribute node (svg-attribute-name name)))
        ((attribute-property-p name)
         (clairn/dom:remove-attribute node (attribute-name name)))
        ((eq name :value)
         (clairn/script:set-dom-property (backend-window backend) node "value" ""))
        ((or (eq name :checked) (eq old-value t))
         (clairn/script:set-dom-property (backend-window backend) node (property-name name) nil))
        (t (clairn/dom:remove-attribute node (attribute-name name)))))

;;; ---- listeners

(defmethod stele/ui:set-listener ((backend clairn-backend) node event function)
  (clairn/script:add-lisp-listener (backend-window backend) node event
                                   (lambda (e) (funcall function e))))

(defmethod stele/ui:set-global-listener ((backend clairn-backend) event function)
  ;; (the window's events, as "resize", at the window; the others at the
  ;; document, which they reach)
  (clairn/script:add-lisp-listener (backend-window backend)
                                   (if (member event '("resize") :test #'string=)
                                       (backend-window backend)
                                       (backend-document backend))
                                   event
                                   (lambda (e) (funcall function e))))

;;; ---- the tree

(defmethod stele/ui:insert-node ((backend clairn-backend) parent node before)
  (clairn/dom:insert-before parent node before))

(defmethod stele/ui:remove-node ((backend clairn-backend) node)
  (clairn/dom:remove-node node))

(defmethod stele/ui:replace-node ((backend clairn-backend) old new)
  (let ((parent (clairn/dom:node-parent old)))
    (when parent
      (clairn/dom:insert-before parent new old)
      (clairn/dom:remove-node old))))

(defmethod stele/ui:node-follows-p ((backend clairn-backend) node next)
  (eq (clairn/dom:node-next-sibling node) next))

(defmethod stele/ui:request-flush ((backend clairn-backend))
  (setf (backend-flush-requested backend) t))

(defmethod stele/ui:resolve-container ((backend clairn-backend) container)
  (cond ((null container)
         ;; (the page of another window: as the main one's "#app")
         (if (backend-primary-p backend)
             (backend-root backend)
             (or (first (clairn/css:query-selector-all (backend-document backend) "#app"))
                 (backend-root backend))))
        ((stringp container)
         (or (first (clairn/css:query-selector-all (backend-document backend) container))
             (error "UI: no element matches ~S" container)))
        (t container)))

;;; ---- events

(defmethod stele/ui:event-get ((backend clairn-backend) event name)
  (if (clairn/script:event-p event)
      (clairn/script:event-property event name)
      (and (listp event) (getf event (intern (string-upcase name) :keyword)))))

(defmethod stele/ui:event-target-get ((backend clairn-backend) event name)
  (let ((target (and (clairn/script:event-p event) (clairn/script:event-target event))))
    (and target
         (clairn/script:dom-property (backend-window backend) target name))))

(defmethod stele/ui:stop-event ((backend clairn-backend) event)
  (when (clairn/script:event-p event)
    (clairn/script:event-prevent-default event)
    (clairn/script:event-stop-propagation event)))

(defmethod stele/ui:node-call ((backend clairn-backend) node method &rest arguments)
  ;; (on a native element, "focus" and "blur" also give and take the focus
  ;; of the keys of its object: clairn/browser:native-focused-element)
  (multiple-value-prog1
      (apply #'clairn/script:dom-call (backend-window backend) node method arguments)
    (when (and (clairn/native-element:native-element-p node) (clairn/dom:connected-p node))
      (let ((browser (backend-browser backend)))
        (cond ((string= method "focus")
               (setf (clairn/browser:native-focused-element browser) node))
              ((and (string= method "blur")
                    (eq (clairn/browser:native-focused-element browser) node))
               (setf (clairn/browser:native-focused-element browser) nil)))))))

(defmethod stele/ui:overlay-container ((backend clairn-backend))
  (backend-root backend))

(defmethod stele/ui:set-title ((backend clairn-backend) string)
  (setf (backend-title backend) string
        (title-changed backend) t))

(defmethod stele/ui:viewport-size ((backend clairn-backend))
  (let ((browser (backend-browser backend)))
    (values (browser-width browser) (browser-height browser))))

(defmethod stele/ui:capture-pointer ((backend clairn-backend) event)
  (let ((node (and (clairn/script:event-p event) (clairn/script:event-current-target event))))
    (when (clairn/dom:element-p node)
      ;; (an element that cannot capture: nothing to do)
      (handler-case
          (clairn/script:dom-call (backend-window backend) node "setPointerCapture"
                                  (or (clairn/script:event-property event "pointerId") 1))
        (error () nil)))))

;;; ---- drag and drop (the core does it as Chrome: dragstart, dragover,
;;; drop... at the elements; files and text from other applications)

(defun event-data-transfer (event)
  (and (clairn/script:event-p event)
       (clairn/script:event-property event "dataTransfer")))

(defmethod stele/ui:begin-drag ((backend clairn-backend) event text)
  (let ((transfer (event-data-transfer event))
        (window (backend-window backend)))
    (when transfer
      (clairn/script:dom-call window transfer "setData" "text/plain" text)
      (clairn/script:set-dom-property window transfer "effectAllowed" "move"))))

(defmethod stele/ui:drag-files-p ((backend clairn-backend) event)
  (let ((transfer (event-data-transfer event))
        (window (backend-window backend)))
    (and transfer
         (clairn/script:dom-call window (clairn/script:dom-property window transfer "types")
                                 "includes" "Files")
         t)))

(defmethod stele/ui:event-files ((backend clairn-backend) event)
  (let ((transfer (event-data-transfer event)))
    (and transfer (clairn/script:file-paths (backend-window backend) transfer))))

(defun element-rect (backend element)
  "The border box of ELEMENT in the coordinates of the viewport: x, y, width, height."
  (let ((window (backend-window backend)))
    (let ((rect (clairn/script:dom-call window element "getBoundingClientRect")))
      (if rect
          (values (clairn/script:dom-property window rect "x")
                  (clairn/script:dom-property window rect "y")
                  (clairn/script:dom-property window rect "width")
                  (clairn/script:dom-property window rect "height"))
          (values 0 0 0 0)))))

(defmethod stele/ui:node-rect ((backend clairn-backend) node)
  (element-rect backend node))

(defmethod stele/ui:event-position ((backend clairn-backend) event)
  ;; the drawing is the svg element the event happened in, whose viewBox
  ;; has the size of the element (graphics.lisp)
  (let* ((target (clairn/script:event-current-target event))
         (svg (loop for node = target then (clairn/dom:node-parent node)
                    while node
                    when (and (svg-node-p node)
                              (string= (clairn/dom:element-local-name node) "svg"))
                      return node))
         (svg (or svg (and (clairn/dom:element-p target)
                           (first (clairn/css:query-selector-all target "svg"))))))
    (multiple-value-bind (x y) (if svg (element-rect backend svg) (values 0 0))
      (values (- (or (clairn/script:event-property event "clientX") 0) x)
              (- (or (clairn/script:event-property event "clientY") 0) y)))))

(defmethod stele/ui:previous-sibling-size ((backend clairn-backend) event)
  (let* ((target (clairn/script:event-target event))
         (previous (loop for node = (clairn/dom:node-previous-sibling target)
                           then (clairn/dom:node-previous-sibling node)
                         while (and node (not (clairn/dom:element-p node)))
                         finally (return node))))
    (stele/ui:capture-pointer backend event)
    (if previous
        (multiple-value-bind (x y width height) (element-rect backend previous)
          (declare (ignore x y))
          (values width height))
        (values 0 0))))

(defmethod stele/ui:reveal-selection ((backend clairn-backend) event)
  ;; once the display is up to date: the window does it after the flush
  (let ((node (and (clairn/script:event-p event)
                   (or (clairn/script:event-current-target event)
                       (clairn/script:event-target event)))))
    (when node
      (push node (pending-reveals backend)))))

(defvar *reveals* (make-hash-table :test 'eq))

(defun pending-reveals (backend)
  (gethash backend *reveals*))

(defun (setf pending-reveals) (list backend)
  (setf (gethash backend *reveals*) list))

(defun reveal-pending-selections (backend)
  "Scroll the selected items that REVEAL-SELECTION asked for into view."
  (dolist (node (shiftf (pending-reveals backend) '()))
    (let ((item (first (clairn/css:query-selector-all node ".selected"))))
      (when item
        (stele/ui:node-call backend item "scrollIntoView"
                      (list :block "nearest" :inline "nearest"))))))

;;; ---- the clipboard and files

(defmethod stele/ui:write-clipboard ((backend clairn-backend) text)
  (setf (backend-clipboard backend) text)
  ;; (a platform without a clipboard: the backend's own)
  (handler-case (clairn/platform:set-clipboard-text text)
    (error () nil))
  text)

(defmethod stele/ui:read-clipboard ((backend clairn-backend) continuation)
  (let ((text (or (handler-case (clairn/platform:clipboard-text) (error () nil))
                  (backend-clipboard backend))))
    (stele/ui:with-error-dialog (funcall continuation text))
    nil))

(defmethod stele/ui:choose-file ((backend clairn-backend) continuation &key accept)
  (declare (ignore accept))
  (stele/ui:choose-file-name backend
                       (lambda (path)
                         (funcall continuation path
                                  (and path (stele/ui:read-file path :if-cannot-read nil))))
                       :operation :open)
  nil)

;;; ---- the window of the application: its end, its size and icon, the
;;; dialogs of the system for files

(defmethod stele/ui:end-application ((backend clairn-backend))
  ;; (the window loop sees it after the event: RUN-APPLICATION)
  (setf (backend-ended backend) t))

(defmethod stele/ui:interface-displayed ((backend clairn-backend) interface container)
  ;; the interface shown in the page ("#app" or the body) of the main
  ;; window is the main one
  (when (and (backend-primary-p backend)
             (member container '(nil "#app" "body") :test #'equal))
    (setf (backend-main-interface backend) interface)
    (apply-window-options backend)
    t))

(defun apply-window-options (backend)
  "Give the window of BACKEND (if it is open) the size, minimum size and
icon of its interface: of the main interface for the main window.  (Called
again when the window opens.)"
  (let ((interface (if (backend-primary-p backend)
                       (backend-main-interface backend)
                       (backend-interface backend)))
        (window (backend-platform-window backend)))
    (when (and interface window)
      (let ((width (stele/ui:interface-best-width interface))
            (height (stele/ui:interface-best-height interface))
            (min-width (stele/ui:pane-min-width interface))
            (min-height (stele/ui:pane-min-height interface))
            (icon (stele/ui:interface-icon interface)))
        (when (and (integerp width) (integerp height))
          ;; (the menu bar is above the interface: menus.lisp)
          (clairn/platform:set-window-size width (+ height (menu-bar-height backend)) window))
        (when (or (integerp min-width) (integerp min-height))
          (clairn/platform:set-window-minimum-size (if (integerp min-width) min-width 0)
                                                   (if (integerp min-height) min-height 0)
                                                   window))
        (when icon
          (let ((octets (handler-case (clairn/platform:read-file-octets (namestring icon))
                          (error () nil))))
            (unless (and octets (clairn/platform:set-window-icon octets window))
              (format *error-output* "~&; stele: no icon from ~A~%" icon))))))))

;;; the other windows of the system (UI:DISPLAY-SYSTEM-WINDOW makes them:
;;; window.lisp)

(defmethod stele/ui:close-system-window ((backend clairn-backend))
  (unless (or (backend-primary-p backend) (backend-closed backend))
    (let ((primary (backend-primary backend)))
      (setf (backend-windows primary) (remove backend (backend-windows primary))
            (backend-closed backend) t)
      (when (backend-os-window backend)
        (clairn/platform:close-window (backend-os-window backend))))))

(defmethod stele/ui:raise-system-window ((backend clairn-backend))
  (let ((window (backend-platform-window backend)))
    (when window
      (clairn/platform:raise-window window))))

(defun menu-bar-height (backend)
  "The height (px of the window) of the menu bar of the window of BACKEND
\(menus.lisp), 0 when it has none."
  (let ((bar (first (clairn/css:query-selector-all (backend-document backend)
                                                   ".ui-native-menu-bar"))))
    (if bar
        (multiple-value-bind (x y width height) (element-rect backend bar)
          (declare (ignore x y width))
          (ceiling (* height (clairn/browser:browser-zoom (backend-browser backend)))))
        0)))

(defun file-dialog-filters (filters)
  ;; (name extension...): the extensions without their dot
  (mapcar (lambda (filter)
            (cons (first filter)
                  (mapcar (lambda (extension)
                            (string-left-trim "." (string extension)))
                          (rest filter))))
          filters))

(defmethod stele/ui:choose-file-name ((backend clairn-backend) continuation
                                &key operation title filters directory default-name many)
  ;; the dialog of the system (SDL's: on Linux the desktop portal), else
  ;; (CLAIRN_FILE_DIALOG=builtin, or no portal) a dialog that asks for the path
  (flet ((answer (value)
           (let ((stele/ui:*backend* backend))
             (stele/ui:with-error-dialog (funcall continuation value))))
         (ask ()
           (let ((stele/ui:*backend* backend))
             (stele/ui:prompt-for-file-name :continuation continuation :operation operation :title title
                                      :directory directory :default-name default-name :many many))))
    (let* ((dir (and directory (plusp (length directory))
                     (if (clairn/util:string-suffix-p "/" directory)
                         directory
                         (clairn/util:concat directory "/"))))
           (location (if (and (eq operation :save) default-name)
                         (clairn/util:concat (or dir "") default-name)
                         dir)))
      (unless (and (not (equal (clairn/platform:getenv "CLAIRN_FILE_DIALOG") "builtin"))
                   (clairn/platform:show-file-dialog
                    (ecase operation (:open :open) (:save :save) (:directory :directory))
                    (lambda (paths)
                      (if (eq (first paths) :error)
                          (progn
                            (format *error-output* "~&; stele: no file dialog of the system: ~A~%"
                                    (second paths))
                            (ask))
                          (answer (if many paths (first paths)))))
                    :title title :filters (file-dialog-filters filters)
                    :location location :many many
                    ;; (the dialog belongs to the window it was asked in)
                    :window (backend-platform-window backend)))
        (ask))))
  nil)

;;; ---- files: UTF-8

(defmethod stele/ui:backend-read-file ((backend clairn-backend) path)
  (handler-case
      (and (clairn/platform:file-exists-p path)
           (clairn/encoding:decode-utf8-strict (clairn/platform:read-file-octets path)))
    (clairn/encoding:invalid-utf8 () (values nil "not UTF-8"))
    (error (e) (values nil (princ-to-string e)))))

(defmethod stele/ui:backend-file-exists-p ((backend clairn-backend) path)
  (handler-case (clairn/platform:file-exists-p path)
    (error () nil)))

(defmethod stele/ui:backend-write-file ((backend clairn-backend) path text)
  (handler-case
      (progn (clairn/platform:write-file-octets path (clairn/encoding:encode-utf8 text))
             nil)
    (error (e) (princ-to-string e))))

;;; ---- the program for the desktop: its name, its message boxes, its
;;; recent documents

(defvar *application-id* nil
  "The name of the program for the desktop, or NIL: the class of its windows
\(the app_id of Wayland, WM_CLASS on X11), which the desktop matches with
its .desktop file (scripts/ui-package: NAME.desktop, StartupWMClass=NAME),
and the application of its recent documents.  bin/stele run sets it to
the project's (:app-id of stele.sexp, else the name of its system).")

(defun application-id ()
  "*APPLICATION-ID*, else the name of the executable (not sbcl's), else
\"stele\"."
  (or *application-id*
      (let* ((file (clairn/platform:program-file))
             (name (and file (subseq file (1+ (or (position #\/ file :from-end t) -1))))))
        (and name (plusp (length name)) (not (string= name "sbcl")) name))
      "stele"))

(defvar *message-box-function* 'clairn/platform:show-message-box
  "The function that shows a message box of the system, with the arguments
and the values of CLAIRN/PLATFORM:SHOW-MESSAGE-BOX (tests put another in
its place).")

(defun message-box-title (backend)
  (or (let ((title (backend-title backend)))
        (and title (plusp (length title)) title))
      (let ((main (backend-main-interface backend)))
        (and main (stele/ui:interface-title main)))
      (application-id)))

(defmethod stele/ui:backend-message-box ((backend clairn-backend) message &key detail buttons type cancel)
  ;; the system's (SDL's: on Linux zenity, kdialog, else X11's), which waits
  ;; for the answer; else (CLAIRN_MESSAGE_BOX=builtin, or none) a dialog of
  ;; the page (UI's default)
  (multiple-value-bind (chosen reason)
      (if (equal (clairn/platform:getenv "CLAIRN_MESSAGE_BOX") "builtin")
          (values nil "CLAIRN_MESSAGE_BOX=builtin")
          (funcall *message-box-function* (message-box-title backend)
                   (if (and detail (plusp (length detail)))
                       (format nil "~A~%~%~A" message detail)
                       message)
                   buttons
                   :type (cond ((equal type "error") :error)
                               ((equal type "warning") :warning)
                               (t :info))
                   :default 0 :cancel cancel))
    (or chosen
        (progn
          (format *error-output* "~&; stele: no message box of the system: ~A~%" reason)
          (call-next-method)))))

(defmethod stele/ui:backend-add-recent-document ((backend clairn-backend) path)
  (stele/recent:add-recent-document path :application (application-id)))

;;; ---- errors

(defmethod stele/ui:choose-restart ((backend clairn-backend) condition restarts)
  (let ((message (princ-to-string condition)))
    (push message (backend-errors backend))
    (format *error-output* "~&; stele: ~A~%" message)
    (cond ((and (null (cdr restarts)) stele/ui:*error-message-function*)
           (funcall stele/ui:*error-message-function* message)
           nil)
          ((and stele/ui:*restart-chooser* (stele/ui:can-wait-p backend))
           (funcall stele/ui:*restart-chooser* condition restarts))
          (t nil))))

;;; ---- commands: their keys

(defun event-key (event)
  "The key of the keyboard EVENT in the form of UI:PARSE-KEY."
  (flet ((property (name) (clairn/script:event-property event name)))
    (cons (string-upcase (property "key"))
          (append (and (property "altKey") '(:alt))
                  (and (or (property "ctrlKey") (property "metaKey")) '(:ctrl))
                  (and (property "shiftKey") '(:shift))))))

(defmethod stele/ui:install-commands ((backend clairn-backend) &rest arguments &key &allow-other-keys)
  ;; the keys of the commands work in every window: those open, and those
  ;; opened later (INSTALL-WINDOW-COMMANDS)
  (let ((primary (backend-primary backend)))
    (setf (backend-commands primary) (append (backend-commands primary) (list arguments)))
    (dolist (window (backend-all-windows primary))
      (apply #'install-key-listener window arguments))))

(defun install-window-commands (backend)
  "Give BACKEND, of a window just opened, the keys of the commands the
application installed."
  (dolist (arguments (backend-commands (backend-primary backend)))
    (apply #'install-key-listener backend arguments)))

(defun install-key-listener (backend &key (command-predicate (constantly t)) (handlers t)
                                     &allow-other-keys)
  (clairn/script:add-lisp-listener
   (backend-window backend) (backend-document backend) "keydown"
   (lambda (event)
     (let ((action (and (stringp (clairn/script:event-property event "key"))
                        (let ((stele/ui:*backend* backend))
                          (stele/ui:key-action (event-key event)
                                         :command-predicate command-predicate
                                         :handlers handlers)))))
       (when action
         (clairn/script:event-prevent-default event)
         (let ((stele/ui:*backend* backend))
           (stele/ui:with-error-dialog (funcall action))))))))

;;; ---- texts kept between runs and the files of the application's data
;;; (UI:USER-DATA-FILE): files of the data directory ($STELE_DATA, else
;;; $XDG_DATA_HOME/stele, else ~/.local/share/stele)

(defvar *data-directory* nil
  "The data directory in place of the environment's (tests), or NIL.")

(defun data-directory ()
  "The directory of the application's data, a string ending in /, or NIL."
  (let ((given (or *data-directory* (clairn/platform:getenv "STELE_DATA")))
        (xdg (clairn/platform:getenv "XDG_DATA_HOME"))
        (home (clairn/platform:getenv "HOME")))
    (flet ((dir (s) (if (clairn/util:string-suffix-p "/" s) s (clairn/util:concat s "/"))))
      (cond ((and given (plusp (length given))) (dir given))
            ((and xdg (plusp (length xdg))) (clairn/util:concat (dir xdg) "stele/"))
            (home (clairn/util:concat (dir home) ".local/share/stele/"))
            (t nil)))))

(defun stored-text-path (name)
  "The file that keeps the text NAME: its name with what is not a letter,
a digit, - or . as _."
  (let ((directory (data-directory)))
    (and directory
         (clairn/util:concat directory
                             (map 'string (lambda (c)
                                            (if (or (char<= #\a c #\z) (char<= #\A c #\Z)
                                                    (char<= #\0 c #\9) (member c '(#\- #\.)))
                                                c #\_))
                                  name)
                             ".txt"))))

(defmethod stele/ui:stored-text ((backend clairn-backend) name)
  (let ((path (stored-text-path name)))
    (and path (clairn/platform:file-exists-p path)
         (handler-case (clairn/encoding:decode-utf8 (clairn/platform:read-file-octets path))
           (error () nil)))))

(defmethod stele/ui:store-text ((backend clairn-backend) name text)
  (let ((path (stored-text-path name)))
    (when path
      ;; (what cannot be written is kept for this run only, by the caller's state)
      (handler-case
          (progn (clairn/platform:ensure-directory (data-directory))
                 (clairn/platform:write-file-octets path (clairn/encoding:encode-utf8 text)))
        (error (e) (format *error-output* "~&; stele: cannot keep ~A: ~A~%" name e)))))
  text)

(defmethod stele/ui:backend-user-data-file ((backend clairn-backend) name)
  (let ((directory (data-directory)))
    (if directory
        (let* ((path (clairn/util:concat directory name))
               (slash (position #\/ path :from-end t)))
          ;; (the directory is made: UI:WRITE-FILE writes there)
          (handler-case (clairn/platform:ensure-directory (subseq path 0 (1+ slash)))
            (error (e) (format *error-output* "~&; stele: cannot make the directory of ~A: ~A~%"
                               path e)))
          path)
        (call-next-method))))
