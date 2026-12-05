;;;; An application of clysm's ui drawn by Clairn: its window, its frames.
;;;;
;;;; An APPLICATION is a BROWSER showing a blank document (styled by the
;;;; framework's ui.css and the application's sheets) and the backend that
;;;; puts the framework's nodes into it.  Each event of the window is one
;;;; frame: the event goes to the page (the listeners of the application
;;;; run), UI:FLUSH brings the display up to date with the state, the page
;;;; is styled, laid out and painted (BROWSER-SETTLE), and drawn.  The time
;;;; of each stage of the frame is noted (FRAME); CLAIRN_FRAME_LOG=FILE
;;;; appends a line per frame to FILE.
;;;;
;;;; Without a window (tests, measurements) APPLICATION-EVENT does the same
;;;; with the events given to it.
;;;;
;;;; An interface shown with UI:DISPLAY :WINDOW :SYSTEM has a window of the
;;;; system of its own: an APPLICATION of its own too (a BROWSER, a
;;;; document, a backend whose primary is the main window's), whose events
;;;; are frames as the main window's are.  The state is the program's: when
;;;; a frame of one window runs UI:FLUSH, the others get (:refresh) and draw
;;;; what changed in their pages.  Without a window running, the other
;;;; window is only its APPLICATION (tests give it events).

(defpackage :stele/window
  (:use :cl)
  (:import-from :stele/ui) (:import-from :clairn) (:import-from :clairn/util)
  (:import-from :clairn/platform) (:import-from :clairn/encoding) (:import-from :clairn/dom)
  (:import-from :clairn/stages) (:import-from :clairn/layout) (:import-from :clairn/json)
  (:import-from :stele/backend
                #:clairn-backend #:backend-browser #:backend-flush-requested
                #:backend-take-title #:backend-ended #:backend-main-interface
                #:apply-window-options #:backend-primary #:backend-windows
                #:backend-interface #:backend-os-window
                #:backend-closed #:backend-owner #:backend-platform-window
                #:install-window-commands #:application-id)
  (:import-from :clairn/browser
                #:make-browser #:browser-show-document #:browser-set-app-sheets
                #:browser-page-event #:browser-settle #:browser-draw #:browser-resize
                #:make-blank-document)
  (:export #:application #:make-application #:application-backend #:application-browser
           #:application-event #:application-draw #:application-frames
           #:application-flush #:run-application #:with-application
           #:frame #:frame-event #:frame-total #:frame-stages #:frame-app
           #:frame-summary #:*ui-css* #:application-sheets #:set-application-sheets
           #:install-application #:install-sheets #:resource-directory #:resource-file #:run-installed-application #:*installed-application*
           #:application-windows #:backend-application #:*event-filter* #:fit-browser
           #:print-rects #:poll-while #:*watched-css-files* #:install-watched-sheets))

(in-package :stele/window)

;;; ---- the framework's style sheet, read when this file is compiled

(defmacro file-text (system name)
  (let ((path (asdf:system-relative-pathname system name)))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        (clairn/encoding:decode-utf8 octets)))))

(defparameter *ui-css* (file-text "stele" "stele/ui/ui.css")
  "The look of the panes of Stele's framework (stele/ui/ui.css).")

(defparameter *base-css*
  "html, body, #app { margin: 0; height: 100%; }
body { background: var(--ui-bg); color: var(--ui-fg); font: var(--ui-font); }"
  "What the page of an application has besides ui.css.")

(defparameter *menu-css*
  ":root {
  --ui-menu-bar-height: 30px;
  --ui-menu-hover: light-dark(rgba(0, 0, 0, .075), rgba(255, 255, 255, .1));
}
/* the menu bar of the window (menus.lisp): above the page, which is below it */
body.ui-has-menu-bar { padding-top: var(--ui-menu-bar-height); box-sizing: border-box; }
.ui-native-menu-bar {
  position: fixed; z-index: 996; top: 0; left: 0; right: 0; height: var(--ui-menu-bar-height);
  box-sizing: border-box; display: flex; align-items: center; gap: 2px; padding: 0 4px;
  background: var(--ui-bg); color: var(--ui-fg); font: var(--ui-font);
  border-bottom: 1px solid var(--ui-line); white-space: nowrap; overflow: hidden; user-select: none;
}
.ui-native-menu-bar .ui-menu-title { padding: 3px 10px; border-radius: calc(var(--ui-radius) - 1px); }
.ui-native-menu-bar .ui-menu-title.ui-open, .ui-native-menu-bar .ui-menu-title.ui-highlight {
  background: var(--ui-menu-hover);
}
/* its menus: in popup windows, else in the page */
.ui-native-menu-layer { position: fixed; left: 0; top: 0; z-index: 997; }
.ui-native-menu { padding: 6px; min-width: 11rem; box-sizing: border-box; }
.ui-native-menu .ui-menu-item { gap: 36px; padding: 5px 12px; border-radius: calc(var(--ui-radius) - 1px); }
.ui-native-menu .ui-menu-item:hover:not(.disabled) { background: none; color: inherit; }
.ui-native-menu .ui-menu-item.selected:not(.disabled) { background: var(--ui-menu-hover); }
.ui-native-menu .ui-menu-item.disabled { color: inherit; opacity: .45; }
.ui-native-menu .ui-menu-key { opacity: .55; font-size: inherit; }
.ui-native-menu .ui-menu-arrow { opacity: .7; }
.ui-native-menu .ui-menu-separator { margin: 5px 0; }
html.ui-menu-popup, html.ui-menu-popup body { background: var(--ui-surface); overflow: hidden; }
html.ui-menu-popup .ui-native-menu { border-radius: 0; box-shadow: none; max-width: none; }"
  "The look of the menu bar and of the menus of menus.lisp.")

;;; ---- frames

(defstruct frame
  event            ; the event that made it, as a list
  (app 0d0)        ; ms in the listeners of the application and UI:FLUSH
  (stages '())     ; plist: the time of each stage of clairn/stages (ms)
  (total 0d0))     ; ms from the event to the frame drawn

(defun stage-ms (frame stage)
  (getf (frame-stages frame) stage 0d0))

(defun frame-summary (frame)
  "One line about FRAME: the event and where the time went."
  (format nil "~(~A~) total ~,2F ms: app ~,2F style ~,2F layout ~,2F paint ~,2F render ~,2F other ~,2F"
          (first (frame-event frame)) (frame-total frame) (frame-app frame)
          (stage-ms frame :style) (stage-ms frame :layout) (stage-ms frame :paint)
          (stage-ms frame :render) (stage-ms frame :other)))

;;; ---- the application

(defstruct (application (:constructor %make-application))
  backend
  (frames '())       ; the frames, newest first (up to FRAMES-LIMIT)
  (frames-limit 10000)
  (log nil)          ; the file of CLAIRN_FRAME_LOG, or NIL
  (log-lines '()))   ; its lines, newest first

(defun application-browser (application)
  (backend-browser (application-backend application)))

(defun application-sheets (application)
  (clairn/browser:browser-app-sheets (application-browser application)))

(defun set-application-sheets (application sheets)
  "Use the style sheets SHEETS (CSS texts or sheets) after ui.css: the
look of the application, which a user's sheet given last overrides (in
each of its windows)."
  (let ((all (list* *ui-css* *base-css* *menu-css* sheets)))
    (dolist (backend (stele/backend:backend-every-page (application-backend application)))
      (browser-set-app-sheets (backend-browser backend) all))))

(defun backend-application (backend)
  "The APPLICATION whose backend is BACKEND."
  (backend-owner backend))

(defun application-windows (application)
  "The APPLICATIONs of the other windows of the system of APPLICATION's
program that are open (UI:DISPLAY :WINDOW :SYSTEM), oldest first."
  (mapcar #'backend-owner (backend-windows (backend-primary (application-backend application)))))

;;; ---- the program's resources (images, fonts ...)
;;;
;;; A program given with scripts/ui-package is PREFIX/bin/NAME and its
;;; resources are in PREFIX/share/NAME/ (fonts/ there are fontconfig's too,
;;; src/platform/sbcl-font.lisp).  The page of the application has that
;;; directory as its URL, so <img src="logo.png"> and url(logo.png) in the
;;; program's style sheets are files there, wherever the program is run
;;; from.  STELE_RESOURCES names the directory in place of it (while the
;;; program is developed: scripts/ui-sbcl, or a build not yet packaged).

(defun resource-directory ()
  "The directory of the program's resources, a string ending in /, or NIL
when there is none."
  (let ((given (clairn/platform:getenv "STELE_RESOURCES")))
    (if (and given (plusp (length given)))
        (if (clairn/util:string-suffix-p "/" given) given (clairn/util:concat given "/"))
        (let* ((file (clairn/platform:program-file))
               (slash (and file (position #\/ file :from-end t)))
               (bin (and slash (position #\/ file :end slash :from-end t)))
               (directory (and bin (clairn/util:concat (subseq file 0 bin) "/share/"
                                                        (subseq file (1+ slash)) "/"))))
          (and directory (clairn/platform:file-exists-p directory) directory)))))

(defun resource-file (name)
  "The path of the resource NAME (\"images/logo.png\") of the program, or
NIL when the program has no resource directory."
  (let ((directory (resource-directory)))
    (and directory (clairn/util:concat directory name))))

(defun default-url ()
  "The URL of the application's page: its resource directory, else about:blank."
  (let ((directory (resource-directory)))
    (if (and directory (plusp (length directory)) (char= (char directory 0) #\/))
        (clairn/util:concat "file://" directory)
        "about:blank")))

(defun make-application (&key (width 1024) (height 768) (sheets '()) (url (default-url))
                              primary)
  "A new application of WIDTH x HEIGHT whose page has ui.css and SHEETS.
UI:*BACKEND* is to be bound to its backend to mount into it.  Its body has
an empty element of id app, where programs written for a page mount
\(\"#app\").  PRIMARY: the backend of the main window, when this is another
window of its program (it has the main window's style sheets then)."
  (let* ((browser (make-browser :width width :height height :live-animations t
                                 :partial-redraw t))
         (backend (make-instance 'clairn-backend :browser browser :primary primary))
         (document (make-blank-document :url url))
         (app (clairn/dom:make-element document "div")))
    (clairn/dom:set-attribute app "id" "app")
    (clairn/dom:append-child (clairn/dom:document-body document) app)
    (browser-show-document browser document
                           :url url
                           :app-sheets (if primary
                                           (clairn/browser:browser-app-sheets
                                            (backend-browser primary))
                                           (list* *ui-css* *base-css* *menu-css* sheets)))
    (setf (backend-owner backend)
          (%make-application :backend backend
                             :log (and (null primary) (clairn/platform:getenv "CLAIRN_FRAME_LOG"))))))

(defmacro with-application ((application) &body body)
  "Evaluate BODY with UI:*BACKEND* the backend of APPLICATION."
  `(let ((stele/ui:*backend* (application-backend ,application)))
     ,@body))

(defun draw-later-p (event)
  "True when the page changed by EVENT need not be drawn now: more events
wait (keys repeated faster than a large window is drawn), and the last of
them draws it once.  Not a resize: the window shows the new size at once."
  (and (not (member (first event) '(:resize :close-requested)))
       (clairn/platform:events-pending-p)))

(defun application-flush (application)
  "Bring the display of the framework, then the page, up to date.  True
when the page changed."
  (with-application (application)
    (let ((backend (application-backend application)))
      (when (backend-flush-requested backend)
        (setf (backend-flush-requested backend) nil)
        (stele/ui:flush)
        (refresh-other-windows backend))
      (stele/backend::reveal-pending-selections backend)))
  (browser-settle (application-browser application)))

(defun refresh-other-windows (backend)
  "UI:FLUSH ran in the frame of BACKEND's window: what it changed in the
pages of the other windows is drawn in their next frames."
  (dolist (other (stele/backend:backend-every-page backend))
    (unless (eq other backend)
      (let ((window (backend-platform-window other)))
        (when window
          (clairn/platform:post-window-event window '(:refresh)))))))

(defun note-frame (application frame)
  (push frame (application-frames application))
  (let ((frames (application-frames application)))
    (when (> (length frames) (application-frames-limit application))
      (setf (application-frames application)
            (subseq frames 0 (floor (application-frames-limit application) 2)))))
  ;; (the lines of every window go to the main one's log)
  (let ((main (backend-owner (backend-primary (application-backend application)))))
    (when (application-log main)
      (push (frame-summary frame) (application-log-lines main))
      (when (zerop (mod (length (application-log-lines main)) 50))
        (write-frame-log main)))))

(defun write-frame-log (application)
  "Write the lines of the frames to the file of CLAIRN_FRAME_LOG."
  (let ((log (application-log application)))
    (when log
      (handler-case
          (clairn/platform:write-file-octets
           log (clairn/encoding:encode-utf8
                (format nil "~{~A~%~}" (reverse (application-log-lines application)))))
        (error (e) (format *error-output* "~&; cannot write ~A: ~A~%" log e))))))

(defvar *pollers* '()
  "Functions called before each frame (POLL-WHILE).")

(defun poll-while (function &optional (interval 16))
  "Call FUNCTION before frames, every INTERVAL ms at least, and ask the
window for frames (ticks) while it returns true: for the result of work in
the background (clairn/platform:run-in-background), which FUNCTION takes
into the state of the interface when it is done (and then returns NIL)."
  (push (list function interval 0) *pollers*)
  (clairn/platform:schedule-tick interval))

(defun run-pollers ()
  (when *pollers*
    (let ((now (clairn/platform:current-time-ms)))
      (setf *pollers*
            (remove-if-not (lambda (poller)
                             (destructuring-bind (function interval last) poller
                               (or (< (- now last) interval)
                                   (progn (setf (third poller) now)
                                          (funcall function)))))
                           *pollers*)))
    (when *pollers*
      (clairn/platform:schedule-tick (reduce #'min (mapcar #'second *pollers*))))))

(defvar *event-filter* nil
  "NIL, or a function of an APPLICATION and an event of its window that
returns true when it took the event, before the page: the menus (menus.lisp).")

(defun application-event (application event &optional canvas)
  "Handle EVENT (as the window gives it: (:mouse-down x y button), (:key
name ctrl alt shift), (:text string), (:resize w h), (:tick)...) as one
frame, drawn on CANVAS if given.  Three values: true when the page
changed, the FRAME, and where it was drawn on CANVAS (see
CLAIRN/BROWSER:BROWSER-DRAW)."
  (let ((start (clairn/stages:now-ms))
        (browser (application-browser application))
        (app 0d0))
    (clairn/stages:reset-stage-times)
    (let ((changed
            (with-application (application)
              (let ((app-start (clairn/stages:now-ms))
                    (result (case (first event)
                              ;; (what the menus take: the page does not get it)
                              ((:key :key-up :text :mouse-down :mouse-up :mouse-move :wheel
                                :moved :focus-out)
                               (if (and *event-filter* (funcall *event-filter* application event))
                                   t
                                   (browser-page-event browser event)))
                              (:tick (run-pollers)
                               (when *event-filter* (funcall *event-filter* application event))
                               (browser-page-event browser event))
                              ;; (another window changed the state)
                              (:refresh nil)
                              (:resize
                               (when *event-filter* (funcall *event-filter* application event))
                               (browser-resize browser (second event) (third event))
                               t)
                              (t (browser-page-event browser event)))))
                (prog1 (let ((flushed (application-flush application)))
                         (or flushed result))
                  (setf app (- (clairn/stages:now-ms) app-start)))))))
      (let* ((drawn (and changed canvas (application-draw application canvas)))
             (stages (clairn/stages:stage-times))
             (frame (make-frame :event event
                                :stages stages
                                :app (max 0d0 (- app (getf stages :style 0d0)
                                                 (getf stages :layout 0d0)
                                                 (getf stages :paint 0d0)
                                                 (getf stages :images 0d0)
                                                 (getf stages :css 0d0)))
                                :total (- (clairn/stages:now-ms) start))))
        (when (or changed (not (member (first event) '(:tick :mouse-move))))
          (note-frame application frame))
        (values changed frame drawn)))))

(defun application-draw (application canvas)
  "Draw the page of APPLICATION on CANVAS.  Returns where it drew (see
CLAIRN/BROWSER:BROWSER-DRAW)."
  (browser-draw (application-browser application) canvas))

;;; ---- the other windows of the system

(defmethod stele/ui:display-system-window ((backend clairn-backend) interface &key x y width height)
  (let* ((primary (backend-primary backend))
         (best-width (stele/ui:interface-best-width interface))
         (best-height (stele/ui:interface-best-height interface))
         (width (if (integerp best-width) best-width (or width 480)))
         (height (if (integerp best-height) best-height (or height 320)))
         (application (make-application :width width :height height :primary primary))
         (window-backend (application-backend application)))
    (setf (backend-interface window-backend) interface)
    ;; a window of the platform when one runs (else only the page, until
    ;; the main window opens: OPEN-PLATFORM-WINDOWS)
    (when (clairn/platform:window-open-p)
      (unless (open-platform-window application :x x :y y)
        ;; (a platform without other windows: a window in the page)
        (return-from stele/ui:display-system-window nil)))
    (setf (backend-windows primary) (append (backend-windows primary) (list window-backend)))
    (install-window-commands window-backend)
    window-backend))

(defun open-platform-window (application &key x y)
  "Open the window of the platform of APPLICATION, another window of its
program, at its size.  The window, or NIL."
  (let* ((backend (application-backend application))
         (browser (application-browser application))
         (window (clairn/platform:open-window
                  (window-handler application)
                  :title (or (stele/ui:pane-title (backend-interface backend)) "")
                  :width (clairn/browser:browser-width browser)
                  :height (clairn/browser:browser-height browser)
                  :x x :y y :confirm-close t)))
    (setf (backend-os-window backend) window)))

(defun open-platform-windows (application)
  "The main window of APPLICATION is open: the other windows its program
showed before (as it was loaded) get their windows of the platform."
  (dolist (backend (backend-windows (application-backend application)))
    (unless (backend-os-window backend)
      (open-platform-window (backend-owner backend)))))

(defun fit-browser (application canvas)
  "Lay the page of APPLICATION out at the size of CANVAS."
  (let ((browser (application-browser application)))
    (unless (and (= (clairn/browser:browser-width browser) (clairn/platform:canvas-width canvas))
                 (= (clairn/browser:browser-height browser) (clairn/platform:canvas-height canvas)))
      (browser-resize browser (clairn/platform:canvas-width canvas)
                      (clairn/platform:canvas-height canvas)))))

(defun window-handler (application)
  "The handler of the window of the system of APPLICATION, which shows an
interface of the program (UI:DISPLAY :WINDOW :SYSTEM): its events are frames
as the main window's are; its close button is UI:QUIT-INTERFACE (which asks
the interface's confirm function and closes it)."
  (lambda (event canvas)
    (let* ((backend (application-backend application))
           (changed
             (case (first event)
               (:init
                (fit-browser application canvas)
                (application-flush application)
                (application-draw application canvas)
                (apply-window-options backend)
                t)
               (:close-requested
                (with-application (application)
                  (stele/ui:with-error-dialog (stele/ui:quit-interface (backend-interface backend))))
                (unless (backend-closed backend)
                  (when (application-flush application)
                    (application-draw application canvas)
                    t)))
               (t (application-event application event canvas)))))
      (let ((new-title (backend-take-title backend)))
        (when new-title (clairn/platform:set-window-title new-title)))
      (cond ((backend-ended backend)
             ;; (the application ended in this window: the main one closes)
             (clairn/platform:close-window (clairn/platform:main-window))
             nil)
            ((backend-closed backend) :quit)
            (t (and changed t))))))

;;; ---- the window

(defun run-application (start &key (title "") (width 1024) (height 768) (sheets '())
                                   application)
  "Open a window for an application: START, a function of no arguments
called with UI:*BACKEND* the backend (or NIL), mounts it (into the body:
\(stele/ui:mount (my-interface) nil) or (stele/ui:display interface)).  APPLICATION:
the APPLICATION to show, made by MAKE-APPLICATION before (else one of
WIDTH x HEIGHT with SHEETS).  Handle the events of the window until it is
closed.  The APPLICATION."
  (let* ((given application)
         ;; the size of the main interface displayed before (INSTALL-APPLICATION)
         (main (and given (backend-main-interface (application-backend given))))
         (width (or (and main (integerp (stele/ui:interface-best-width main)) (stele/ui:interface-best-width main))
                    width))
         (height (or (and main (integerp (stele/ui:interface-best-height main))
                          (stele/ui:interface-best-height main))
                     height))
         (class-set nil)
         ;; true when an event changed the page and its drawing was left to
         ;; a later event (DRAW-LATER-P)
         (undrawn nil))
    ;; the class of the window: the program's name for the desktop (not
    ;; "sbcl"), which its .desktop file names (StartupWMClass)
    (clairn/platform:set-application-metadata :id (application-id)
                                              :name (and (plusp (length title)) title))
    (clairn/platform:run-window
     (lambda (event canvas)
       (cond
         ((eq (first event) :init)
          (setf application
                (or given (make-application :width width :height height :sheets sheets)))
          (fit-browser application canvas)
          (when start
            (with-application (application)
              (stele/ui:with-error-dialog (funcall start))))
          (application-flush application)
          (application-draw application canvas)
          (let ((new-title (backend-take-title (application-backend application))))
            (clairn/platform:set-window-title (or new-title title)))
          (apply-window-options (application-backend application))
          (open-platform-windows application)
          ;; (the ticks of what polls: asked before the window was open)
          (when *pollers* (clairn/platform:schedule-tick 16))
          (if (backend-ended (application-backend application)) :quit t))
         ((eq (first event) :quit) :quit)
         (t
          ;; (X11: the instance of WM_CLASS too, which SDL makes the name of
          ;; the executable when it shows the window: once it is shown)
          (unless class-set
            (setf class-set t)
            (clairn/platform:set-window-class (application-id)))
          (let ((later (draw-later-p event)))
            (multiple-value-bind (changed frame drawn)
                (if (eq (first event) :close-requested)
                    ;; the close button of the window: the application
                    ;; may ask first (UI:INTERFACE-CONFIRM-DESTROY-FUNCTION...)
                    (with-application (application)
                      (stele/ui:with-error-dialog (stele/ui:quit-application :confirm t))
                      (when (application-flush application)
                        (values t nil (application-draw application canvas))))
                    (application-event application event (unless later canvas)))
              (declare (ignore frame))
              (let ((new-title (backend-take-title (application-backend application))))
                (when new-title (clairn/platform:set-window-title new-title)))
              ;; (the window shows what was drawn: all of it, or only the
              ;; rectangle that changed)
              (cond ((backend-ended (application-backend application)) :quit)
                    (later
                     (when changed
                       (setf undrawn t)
                       ;; (a tick draws it if no event of this window comes)
                       (clairn/platform:schedule-tick 0))
                     nil)
                    ((and undrawn (not changed))
                     (setf undrawn nil)
                     (application-draw application canvas))
                    (t (setf undrawn nil)
                       drawn)))))))
     :title title :width width :height height :confirm-close t)
    ;; (what polled was for this window: another one, opened by the same
    ;; program from a REPL (stele/dev:run), starts without it)
    (setf *pollers* '())
    (when application (write-frame-log application))
    application))

;;; ---- a program written for a page
;;;
;;; A program of Stele's framework written for a page mounts its interface when it
;;; is loaded (its toplevel forms), into "#app".  Built natively with this
;;; backend, the system clairn/stele makes an application when the
;;; program starts, before those forms, and makes its backend UI:*BACKEND*;
;;; the last form of the program opens its window:
;;;   clysm build --target native --system clairn/stele app.lisp \
;;;     --eval '(stele/window:run-installed-application :title "App" :css-files ("app.css"))'

(defvar *installed-application* nil
  "The application of the program (INSTALL-APPLICATION), or NIL.")

(defun install-application (&key (width 1024) (height 768))
  "Make the application of the program and its backend STELE/UI:*BACKEND*,
unless it is made and has not ended (its window closed: a REPL opens
another, stele/dev:run).  The application."
  (or (and *installed-application*
           (not (backend-ended (application-backend *installed-application*)))
           *installed-application*)
      (let ((application (make-application :width width :height height)))
        (setf *installed-application* application
              stele/ui:*backend* (application-backend application))
        application)))

(defun read-css-file (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      (clairn/encoding:decode-utf8 octets))))

;;; The user's style sheets: STELE_CSS names CSS files (separated by
;;; colons), read when the program starts, after its own sheets (they
;;; override them), and read again when one is saved: the look of an
;;; application is changed as it runs.

(defvar *user-css* '() "(path write-date) of the user's style sheets.")

(defvar *watched-css-files* '()
  "Paths of style sheets read like the user's, before them (and watched the
same way): the application's own while it is developed (bin/stele run).")

(defun user-css-paths ()
  (append *watched-css-files* (env-css-paths)))

(defun env-css-paths ()
  (let ((value (clairn/platform:getenv "STELE_CSS")) (paths '()) (start 0))
    (when (and value (plusp (length value)))
      (loop for end = (or (position #\: value :start start) (length value))
            do (when (> end start) (push (subseq value start end) paths))
               (setf start (1+ end))
            while (< start (length value))))
    (nreverse paths)))

(defun file-date (path)
  "The write date of the file PATH, or NIL when there is none."
  (handler-case (file-write-date path) (file-error () nil)))

(defun read-user-css ()
  (setf *user-css* (mapcar (lambda (path) (list path (file-date path)))
                           (user-css-paths)))
  (loop for (path) in *user-css*
        for text = (handler-case (read-css-file path) (file-error () nil))
        when text collect text))

(defun user-css-changed-p ()
  (loop for (path date) in *user-css*
        thereis (not (eql date (file-date path)))))

(defun set-sheets-with-user-css (application sheets)
  "SHEETS, and the user's after them; watched while the window is open."
  (set-application-sheets application (append sheets (read-user-css)))
  (when *user-css*
    (poll-while (lambda ()
                  (when (user-css-changed-p)
                    (set-application-sheets application (append sheets (read-user-css))))
                  t)
                500)))

(defun install-watched-sheets ()
  "Give the application of the program (INSTALL-APPLICATION) the style
sheets of *WATCHED-CSS-FILES* and STELE_CSS, read again when one is saved."
  (set-sheets-with-user-css (install-application) '()))

(defmacro install-sheets (&rest css-files)
  "Give the application of the program (INSTALL-APPLICATION) the style
sheets of CSS-FILES (paths, read when this form is compiled): before the
forms of the program, as a page has its style sheets before its scripts
run (a program measures what it mounted as it starts)."
  `(set-sheets-with-user-css (install-application)
                             (list ,@(mapcar #'read-css-file css-files))))

(defmacro run-installed-application (&key (title "") (width 1024) (height 768) css-files main start)
  "Open the window of the application of the program (INSTALL-APPLICATION)
and handle its events until it is closed.  CSS-FILES: the paths of its
style sheets, read when this form is compiled.  MAIN: a form evaluated in
place of opening the window (a measurement, a test).  START: a form whose
value, a function of no arguments, mounts the program once the window is
open (as RUN-APPLICATION's START; a program built from a system with an
entry point, bin/stele build), else NIL (the program mounted itself)."
  `(progn
     ,@(when css-files
         `((set-application-sheets (install-application)
                                   (list ,@(mapcar #'read-css-file css-files)))))
     ,(or main
          `(run-application ,start :application (install-application)
                                :title ,title :width ,width :height ,height))))

;;; ---- comparing with Chrome

(defun print-rects (&key (application (install-application)) (width 1280) (height 720))
  "Print the border box of every element of the page of APPLICATION, laid
out at WIDTH x HEIGHT, as JSON lines: what the rects command prints for a
page, which scripts/compare-rects.py compares with Chrome's (scripts/ui-compare)."
  (let ((browser (application-browser application)))
    (browser-resize browser width height)
    (application-flush application)
    (let ((index 0))
      (clairn/dom:do-descendants (node (clairn/browser:browser-document browser))
        (when (clairn/dom:element-p node)
          (multiple-value-bind (x y w h) (clairn/layout:element-rect node)
            (format t "{\"i\":~D,\"d\":~D,\"el\":~A,\"x\":~A,\"y\":~A,\"w\":~A,\"h\":~A}~%"
                    index
                    (loop for p = (clairn/dom:node-parent node) then (clairn/dom:node-parent p)
                          while p count (clairn/dom:element-p p))
                    (clairn/json:json-string (clairn/main::element-label node))
                    (clairn/main::round-2 x) (clairn/main::round-2 y)
                    (clairn/main::round-2 w) (clairn/main::round-2 h)))
          (incf index))))
    (finish-output)))
