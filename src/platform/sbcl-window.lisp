;;;; The window on SBCL: SDL3.  The canvas is copied to the window's surface.

; mallet:suppress unused-imported-symbols -- os-window-p: the predicate of (defstruct os-window)
(defpackage :clairn/platform/sbcl-window
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:*posted* #:*wake-window* #:canvas #:canvas-height
                                        #:canvas-pixels #:canvas-save-png #:canvas-start-recording
                                        #:canvas-stop-recording #:canvas-width
                                        #:clear-text-composition #:clipboard-text #:close-window
                                        #:collect-garbage-when-idle #:current-window
                                        #:decode-image-now #:file-exists-p #:focused-os-window
                                        #:getenv #:gpu-present-recording #:gpu-release-window
                                        #:gpu-render-to-canvas #:gpu-window-p #:image #:image-data
                                        #:image-height #:image-width #:main-window #:make-canvas
                                        #:make-gpu #:open-window #:os-window #:os-window-p #:post
                                        #:post-window-event #:raise-window #:recording #:run-window
                                        #:schedule-tick #:events-pending-p #:set-application-metadata
                                        #:set-clipboard-text #:set-pointer-shape #:set-text-input-area
                                        #:set-window-class #:set-window-fullscreen #:set-window-icon
                                        #:set-window-minimum-size #:set-window-position
                                        #:set-window-size #:set-window-title #:show-file-dialog
                                        #:show-message-box #:wait-window-event #:window-fullscreen-p
                                        #:window-open-p #:window-position)
  (:import-from :clairn/platform/sbcl-canvas #:ensure-sdl-image #:libsdl3 #:sdl-surface-to-image)
  (:import-from :clairn/platform/window-frame #:+title-bar-height+ #:draw-frame
                                              #:frame-active #:frame-button-at #:frame-hit
                                              #:frame-hover #:frame-maximized #:frame-pressed
                                              #:frame-title #:make-frame)
  #+sbcl (:import-from :clairn/platform/sbcl)
  #+clysm-native (:import-from :clairn/platform/native)
  (:import-from :cffi))

(in-package :clairn/platform/sbcl-window)

;;; Several windows: RUN-WINDOW opens the main one and runs the loop of the
;;; events; while it runs, OPEN-WINDOW opens others (and popups of a window,
;;; at a place relative to it).  Each is an OS-WINDOW with its handler and
;;; its canvas; the events of SDL go to the window their windowID names.
;;; The functions that change a window (SET-WINDOW-TITLE...) take it as an
;;; optional argument: by default the window whose handler runs, else the
;;; main one.  Closing the main window ends RUN-WINDOW.

(defvar *window* nil "The SDL_Window of the main window, while RUN-WINDOW runs.")

(defstruct (os-window (:constructor %make-os-window))
  (sdl nil)            ; the SDL_Window (NIL once closed)
  (id 0)               ; its SDL_WindowID, which the events name
  (handler nil)        ; (funcall handler event canvas)
  (canvas nil)
  (shown nil)          ; with the GPU: the recording it shows
  (confirm-close nil)  ; true: its close button gives (:close-requested)
  (parent nil)         ; the OS-WINDOW it is a popup of, or stays above
  (popup nil)          ; NIL, :MENU or :TOOLTIP
  (position nil)       ; (x . y) on the screen where it opens, or NIL: centred
  (state :new)         ; :NEW (until it had (:init)), :OPEN, :CLOSING, :CLOSED
  (events '())         ; events posted to it (POST-WINDOW-EVENT), oldest first
  ;; Clairn's frame (*OWN-FRAMES*): its state, the canvas its title bar is
  ;; drawn on, what the pointer did there last (FRAME-HIT) and when it
  ;; last pressed the title bar
  (frame nil) (frame-canvas nil) (hit :normal) (title-pressed-at nil)
  ;; the surface its canvas was all shown on last (PRESENT-CANVAS): only
  ;; what changed is copied there next
  (surface nil))

(defvar *os-windows* '() "The OS-WINDOWs that are open, the main one first.")
(defvar *main-window* nil "The OS-WINDOW of RUN-WINDOW, while it runs.")
(defvar *current-window* nil "The OS-WINDOW whose handler runs.")
(defvar *focused-window* nil "The OS-WINDOW that has the keyboard, or NIL.")
(defvar *gpu-windows* nil "True when the windows draw with the GPU (CLAIRN_GPU=1).")

(defun main-window ()
  "The main window (an OS-WINDOW) while RUN-WINDOW runs, else NIL."
  *main-window*)

(defun current-window ()
  "The window whose handler runs (an OS-WINDOW), else the main one, else NIL."
  (or *current-window* *main-window*))

(defun focused-window ()
  "The window that has the keyboard (an OS-WINDOW), or NIL."
  (and *focused-window* (member *focused-window* *os-windows*) *focused-window*))

(defun focused-os-window ()
  "The window of the program that has the keyboard (an OS-WINDOW), or NIL
when another program has it."
  (focused-window))

(defun window-sdl (window)
  "The SDL_Window of WINDOW (an OS-WINDOW; NIL: CURRENT-WINDOW), or NIL."
  (let ((window (or window (current-window))))
    (and window (os-window-sdl window))))

(defvar *tick-at* nil "Internal real time at which the handler wants a (:tick) event.")

(defun schedule-tick (delay-ms)
  "Have the windows' handlers called with (:tick) in DELAY-MS (or earlier)."
  (let ((at (+ (get-internal-real-time)
               (floor (* (max 0 delay-ms) internal-time-units-per-second) 1000))))
    (when (or (null *tick-at*) (< at *tick-at*))
      (setf *tick-at* at))))

(defun events-pending-p ()
  "True when the window has events waiting to be handled: a handler can
leave the drawing to the last of them (see STELE/WINDOW:RUN-APPLICATION)."
  (plusp (cffi:foreign-funcall "SDL_PollEvent" :pointer (cffi:null-pointer) :uint8)))

(defun set-window-title (title &optional window)
  (let* ((window (or window (current-window)))
         (sdl (and window (os-window-sdl window))))
    (when sdl
      (cffi:with-foreign-string (p title :encoding :utf-8)
        (cffi:foreign-funcall "SDL_SetWindowTitle" :pointer sdl :pointer p :uint8))
      (let ((frame (os-window-frame window)))
        (when (and frame (string/= title (frame-title frame)))
          (setf (frame-title frame) title)
          (unless (eq (os-window-state window) :new)
            (present-window window)))))))

(defun window-open-p ()
  "True while RUN-WINDOW runs."
  (and *main-window* t))

(defun set-window-size (width height &optional window)
  "Make the content of WINDOW (by default the current one) WIDTH x HEIGHT."
  (let ((window (or window (current-window))))
    (when (and window (os-window-sdl window))
      (cffi:foreign-funcall "SDL_SetWindowSize" :pointer (os-window-sdl window) :int width
                                                :int (+ height (frame-top window)) :uint8))))

(defun set-window-minimum-size (width height &optional window)
  "The user cannot make the content of WINDOW smaller than WIDTH x HEIGHT
\(0: no limit)."
  (let ((window (or window (current-window))))
    (when (and window (os-window-sdl window))
      (cffi:foreign-funcall "SDL_SetWindowMinimumSize" :pointer (os-window-sdl window)
                                                       :int width
                                                       :int (if (plusp height)
                                                                (+ height (frame-top window))
                                                                0)
                                                       :uint8))))

(defun set-window-icon (octets &optional window)
  "Make the image file in OCTETS (PNG...) the icon of WINDOW.  True when it
could be decoded."
  (let ((sdl (window-sdl window)))
    (when (and sdl (ensure-sdl-image))
      (let ((image (decode-image-now octets)))
        (when image
          (cffi:with-pointer-to-vector-data (base (image-data image))
            (let ((surface (cffi:foreign-funcall "SDL_CreateSurfaceFrom"
                                                 :int (image-width image) :int (image-height image)
                                                 :uint32 #x16362004 ; SDL_PIXELFORMAT_ARGB8888
                                                 :pointer base :int (* 4 (image-width image))
                                                 :pointer)))
              (unless (cffi:null-pointer-p surface)
                ;; (SDL keeps a copy)
                (cffi:foreign-funcall "SDL_SetWindowIcon" :pointer sdl :pointer surface :uint8)
                (cffi:foreign-funcall "SDL_DestroySurface" :pointer surface :void)
                t))))))))

(defun window-position (&optional window)
  "Where WINDOW is: two values, X and Y, on the screen, or for a popup
relative to the window it is a popup of (where the system put it, which
may differ from where it was asked to be: it keeps popups on the screen).
NIL when there is no window."
  (let* ((window (or window (current-window)))
         (sdl (and window (os-window-sdl window))))
    (when sdl
      (cffi:with-foreign-object (xy :int32 2)
        (cffi:foreign-funcall "SDL_GetWindowPosition" :pointer sdl :pointer xy
                                                      :pointer (cffi:inc-pointer xy 4) :uint8)
        (values (cffi:mem-aref xy :int32 0)
                (- (cffi:mem-aref xy :int32 1) (popup-parent-top window)))))))

(defun popup-parent-top (window)
  "For a popup, how far below the top of the window it is a popup of that
window's content is (positions relative to it are positions in it)."
  (if (and (os-window-popup window) (os-window-parent window))
      (frame-top (os-window-parent window))
      0))

(defun set-window-position (x y &optional window)
  "Move WINDOW to X, Y: on the screen, or for a popup relative to the window
it is a popup of."
  (let* ((window (or window (current-window)))
         (sdl (and window (os-window-sdl window))))
    (when sdl
      (cffi:foreign-funcall "SDL_SetWindowPosition" :pointer sdl :int x
                                                    :int (+ y (popup-parent-top window)) :uint8))))

(defun window-fullscreen-p (&optional window)
  "True when WINDOW fills the screen."
  (let ((sdl (window-sdl window)))
    (and sdl (logtest (cffi:foreign-funcall "SDL_GetWindowFlags" :pointer sdl :uint64) #x1))))

(defun set-window-fullscreen (fullscreen &optional window)
  "Make WINDOW fill the screen (FULLSCREEN true), or not."
  (let ((sdl (window-sdl window)))
    (when sdl
      (cffi:foreign-funcall "SDL_SetWindowFullscreen" :pointer sdl :uint8 (if fullscreen 1 0)
                                                      :uint8))))

(defun raise-window (&optional window)
  "Put WINDOW in front of the other windows, with the keyboard."
  (let ((sdl (window-sdl window)))
    (when sdl
      (cffi:foreign-funcall "SDL_RaiseWindow" :pointer sdl :uint8))))

;;; ---- Clairn's frame (window-frame.lisp): on GNOME's Wayland the windows
;;; are borderless and Clairn draws their title bar, above the canvas of the
;;; handler.  SDL's hit test has the compositor move the window by the bar
;;; and resize it by its edges.  The handler's canvas and the coordinates
;;; of its events are those of the content: below the bar (FRAME-TOP).

(defvar *own-frames* nil
  "True when the windows that are not popups have Clairn's frame.")

(defun own-frames-p ()
  "Should the windows have Clairn's frame?  On GNOME's Wayland: its
compositor draws no frames, and the frames of libdecor, which SDL would
draw, make resizing lag (window-frame.lisp).  The environment variable
CLAIRN_WINDOW_FRAME chooses otherwise: \"own\" or \"system\".  (After
SDL_Init.)"
  (let ((choice (getenv "CLAIRN_WINDOW_FRAME")))
    (cond ((equal choice "own") t)
          ((equal choice "system") nil)
          (t (let ((desktop (getenv "XDG_CURRENT_DESKTOP")))
               (and (equal (cffi:foreign-funcall "SDL_GetCurrentVideoDriver" :string) "wayland")
                    desktop
                    (search "GNOME" (string-upcase desktop))
                    t))))))

(defun frame-top (window)
  "How far below the top of WINDOW (an OS-WINDOW) its content is: the height
of its title bar, 0 without (a window that fills the screen has none)."
  (if (and (os-window-frame window) (not (window-fullscreen-p window)))
      +title-bar-height+
      0))

(defun sdl-window-size (sdl)
  "Two values: the width and height of the SDL_Window SDL."
  (cffi:with-foreign-object (wh :int32 2)
    (cffi:foreign-funcall "SDL_GetWindowSize" :pointer sdl :pointer wh
                                              :pointer (cffi:inc-pointer wh 4) :uint8)
    (values (cffi:mem-aref wh :int32 0) (cffi:mem-aref wh :int32 1))))

(defun create-sdl-window (title width height)
  "A new SDL_Window, hidden and resizable, whose content is WIDTH x HEIGHT:
with Clairn's frame, borderless and taller by its title bar."
  (cffi:with-foreign-string (p title :encoding :utf-8)
    (cffi:foreign-funcall "SDL_CreateWindow" :pointer p :int width
                          :int (if *own-frames* (+ height +title-bar-height+) height)
                          ;; resizable, hidden (and borderless)
                          :uint64 (if *own-frames* #x38 #x28)
                          :pointer)))

(defparameter *hit-results*
  '(:normal :draggable :resize-top-left :resize-top :resize-top-right :resize-right
    :resize-bottom-right :resize-bottom :resize-bottom-left :resize-left)
  "The results of FRAME-HIT in the order of SDL_HitTestResult.")

(cffi:defcallback frame-hit-test :int ((sdl :pointer) (area :pointer) (data :pointer))
  ;; (SDL calls it as the pointer moves over the window, while it takes
  ;; the events; DATA: the SDL_WindowID)
  (let ((window (find (cffi:pointer-address data) *os-windows* :key #'os-window-id)))
    (if (and window (os-window-frame window))
        (multiple-value-bind (width height) (sdl-window-size sdl)
          (let ((hit (frame-hit (os-window-frame window) width height
                                (cffi:mem-aref area :int32 0) (cffi:mem-aref area :int32 1)
                                :fullscreen (window-fullscreen-p window))))
            (setf (os-window-hit window) hit)
            (position hit *hit-results*)))
        0)))

(defun give-frame (window title)
  "WINDOW (an OS-WINDOW, not a popup) gets Clairn's frame, when windows have it."
  (when *own-frames*
    (setf (os-window-frame window) (make-frame :title title))
    (cffi:foreign-funcall "SDL_SetWindowHitTest" :pointer (os-window-sdl window)
                                                 :pointer (cffi:callback frame-hit-test)
                                                 :pointer (cffi:make-pointer (os-window-id window))
                                                 :uint8)))

(defun fit-canvas (window)
  "When the content of WINDOW (an OS-WINDOW) changed size, its handler gets
a canvas of the new size and (:resize width height)."
  (multiple-value-bind (width height) (sdl-window-size (os-window-sdl window))
    (let ((height (max 1 (- height (frame-top window))))
          (canvas (os-window-canvas window)))
      (unless (and (= width (canvas-width canvas)) (= height (canvas-height canvas)))
        (setf (os-window-canvas window) (make-canvas width height))
        (dispatch-window window (list :resize width height))))))

(defun update-frame (window)
  "The state of the window changed what its frame shows: show it again."
  (let ((frame (os-window-frame window))
        (sdl (os-window-sdl window)))
    (when (and frame sdl)
      (setf (frame-maximized frame)
            (logtest (cffi:foreign-funcall "SDL_GetWindowFlags" :pointer sdl :uint64) #x80)
            (frame-active frame) (eq *focused-window* window))
      (present-window window))))

(defun set-frame-hover (window button)
  (let ((frame (os-window-frame window)))
    (unless (eq (frame-hover frame) button)
      (setf (frame-hover frame) button)
      (present-window window))))

(defun toggle-maximized (window)
  (let ((sdl (os-window-sdl window)))
    (if (logtest (cffi:foreign-funcall "SDL_GetWindowFlags" :pointer sdl :uint64) #x80)
        (cffi:foreign-funcall "SDL_RestoreWindow" :pointer sdl :uint8)
        (cffi:foreign-funcall "SDL_MaximizeWindow" :pointer sdl :uint8))))

(defun frame-mouse-down (window x y button)
  "A button of the mouse went down at X, Y on the title bar of WINDOW."
  (let ((frame (os-window-frame window)))
    (case button
      (1 (let ((pressed (frame-button-at (sdl-window-size (os-window-sdl window)) x y)))
           (when pressed
             (setf (frame-pressed frame) pressed)
             (present-window window))))
      ;; the menu of the window, as the compositor's frames have (it takes
      ;; the pointer: not a press that moves the window, FRAME-POINTER-LEFT)
      (3 (setf (os-window-hit window) :normal
               (os-window-title-pressed-at window) nil)
         (cffi:foreign-funcall "SDL_ShowWindowSystemMenu" :pointer (os-window-sdl window)
                                                          :int x :int y :uint8)))))

(defun frame-mouse-up (window x y)
  "The button pressed on a button of the title bar of WINDOW went up at X, Y."
  (let* ((frame (os-window-frame window))
         (pressed (frame-pressed frame)))
    (setf (frame-pressed frame) nil)
    (present-window window)
    (when (eq pressed (frame-button-at (sdl-window-size (os-window-sdl window)) x y))
      (ecase pressed
        (:close (close-requested window))
        (:maximize (toggle-maximized window))
        (:minimize (cffi:foreign-funcall "SDL_MinimizeWindow" :pointer (os-window-sdl window)
                                                             :uint8))))))

(defun frame-pointer-left (window)
  "The pointer left WINDOW (an OS-WINDOW with a frame).  Over the title bar
it is the compositor taking it to move the window, as the left button
went down there (the window gets no event of that button): twice in a
short time is a double click, which maximizes the window or restores it."
  (set-frame-hover window nil)
  (when (eq (os-window-hit window) :draggable)
    (let ((now (get-internal-real-time))
          (last (os-window-title-pressed-at window)))
      (if (and last (< (- now last) (floor (* 4 internal-time-units-per-second) 10)))
          (progn (setf (os-window-title-pressed-at window) nil)
                 (toggle-maximized window))
          (setf (os-window-title-pressed-at window) now)))))

(defun open-window (handler &key (title "") (width 640) (height 480) x y parent popup
                                 confirm-close)
  "Open another window while RUN-WINDOW runs; the OS-WINDOW, or NIL when no
window runs (or SDL cannot make one).  HANDLER is called as RUN-WINDOW's is,
with this window's events and canvas: (:init) first, once the caller's
handler has returned, then the window is shown.  When HANDLER returns :QUIT
the window closes (CLOSE-WINDOW).  CONFIRM-CLOSE: as for RUN-WINDOW, for
this window's close button.  X, Y: where on the screen (NIL: centred).
POPUP :MENU or :TOOLTIP opens a popup of the window PARENT (by default the
current one) at X, Y relative to it (SDL_CreatePopupWindow; a popup of
xdg-shell on Wayland): it has no frame, moves with PARENT and is closed with
it.  Else PARENT, if given, is a window the new one stays above."
  (unless *main-window*
    (return-from open-window nil))
  (let* ((parent (and (or parent popup) (or parent (current-window))))
         (sdl (if popup
                  (cffi:foreign-funcall "SDL_CreatePopupWindow" :pointer (os-window-sdl parent)
                                        :int (or x 0) :int (+ (or y 0) (frame-top parent))
                                        :int width :int height
                                        ;; hidden, and SDL_WINDOW_POPUP_MENU or SDL_WINDOW_TOOLTIP
                                        :uint64 (logior #x8 (ecase popup
                                                              (:menu #x80000)
                                                              (:tooltip #x40000)))
                                        :pointer)
                  (create-sdl-window title width height))))
    (when (cffi:null-pointer-p sdl)
      (format *error-output* "~&; cannot open a window: ~A~%"
              (cffi:foreign-funcall "SDL_GetError" :string))
      (return-from open-window nil))
    (when (and parent (not popup))
      (cffi:foreign-funcall "SDL_SetWindowParent" :pointer sdl :pointer (os-window-sdl parent)
                                                  :uint8))
    (let ((window (%make-os-window :sdl sdl
                                   :id (cffi:foreign-funcall "SDL_GetWindowID" :pointer sdl :uint32)
                                   :handler handler :canvas (make-canvas width height)
                                   :confirm-close confirm-close :parent parent :popup popup
                                   :position (and (not popup) x y (cons x y)))))
      (unless popup (give-frame window title))
      (when *gpu-windows* (make-gpu sdl))
      (unless (eq popup :tooltip)
        (cffi:foreign-funcall "SDL_StartTextInput" :pointer sdl :uint8))
      (setf *os-windows* (append *os-windows* (list window)))
      window)))

(defun close-window (&optional window)
  "Close WINDOW (by default the current one) once the handler that runs has
returned, and the popups of it.  Closing the main window ends RUN-WINDOW."
  (let ((window (or window (current-window))))
    (when (and window (member (os-window-state window) '(:new :open)))
      (setf (os-window-state window) :closing))))

(defun post-window-event (window event)
  "Have WINDOW's handler called with EVENT (a list) soon, after the handler
that runs: in the window's thread, the way to bring another window up to
date.  An event EQUAL to one already posted to WINDOW is not posted again."
  (when (and window (member (os-window-state window) '(:new :open))
             (not (member event (os-window-events window) :test #'equal)))
    (setf (os-window-events window) (append (os-window-events window) (list event)))))

(defun destroy-os-window (window)
  "Destroy WINDOW and the windows that are popups of it (or stay above it)."
  (dolist (child (copy-list *os-windows*))
    (when (eq (os-window-parent child) window)
      (destroy-os-window child)))
  (let ((sdl (os-window-sdl window)))
    (setf *os-windows* (remove window *os-windows*)
          (os-window-state window) :closed
          (os-window-sdl window) nil
          (os-window-events window) '())
    (when (eq *focused-window* window) (setf *focused-window* nil))
    (when sdl
      (gpu-release-window sdl)
      (cffi:foreign-funcall "SDL_StopTextInput" :pointer sdl :uint8)
      (cffi:foreign-funcall "SDL_DestroyWindow" :pointer sdl :void))))

;;; ---- file dialogs: SDL's, which ask the desktop (the XDG portal on
;;; Linux) and answer later, through a callback.  The callback only posts
;;; the answer (POST): the continuation runs in the window's loop.  On
;;; Linux only the portal is used: it answers while SDL takes the events,
;;; in this thread (zenity, SDL's other way, answers in a thread of its own,
;;; which a native program of clysm cannot be called back from).  The
;;; environment variable SDL_FILE_DIALOG_DRIVER chooses otherwise.

(defvar *file-dialogs* '()
  "(id continuation . foreign memory) of the file dialogs that are open.")

(defvar *file-dialog-id* 0)

(cffi:defcallback file-dialog-answered :void ((userdata :pointer) (filelist :pointer) (filter :int))
  (declare (ignore filter))
  (let* ((id (cffi:pointer-address userdata))
         (entry (assoc id *file-dialogs*))
         (answer (if (cffi:null-pointer-p filelist)
                     (list :error (cffi:foreign-funcall "SDL_GetError" :string))
                     (loop for i from 0
                           for p = (cffi:mem-aref filelist :pointer i)
                           until (cffi:null-pointer-p p)
                           collect (cffi:foreign-string-to-lisp p :encoding :utf-8)))))
    (when entry
      (setf *file-dialogs* (remove entry *file-dialogs*))
      (dolist (memory (cddr entry)) (cffi:foreign-free memory))
      (let ((continuation (second entry)))
        (post (lambda () (funcall continuation answer)))))))

(defun show-file-dialog (kind continuation &key title filters location many window)
  "Ask the user for files in a dialog of the system: KIND is :OPEN, :SAVE or
:DIRECTORY.  CONTINUATION is called later, in the loop of the window, with
the list of the paths chosen (NIL: the dialog was cancelled) or with
\(:ERROR message) when the system has no such dialog.  FILTERS: a list of
\(name extension...).  LOCATION: the directory or file to start from.  MANY:
several files may be chosen.  WINDOW: the OS-WINDOW the dialog belongs to
\(by default the current one).  NIL (and CONTINUATION is not called) when
no window runs."
  (let ((sdl (window-sdl window)))
    (if sdl
        (show-file-dialog-of sdl kind continuation title filters location many)
        nil)))

(defun show-file-dialog-of (sdl kind continuation title filters location many)
  (let* ((id (incf *file-dialog-id*))
         (memory '())
         (count (length filters))
         (array (and filters (cffi:foreign-alloc :pointer :count (* 2 count)))))
    (flet ((c-string (string)
             (let ((p (cffi:foreign-string-alloc string :encoding :utf-8)))
               (push p memory)
               p)))
      (when array
        (push array memory)
        (loop for (name . extensions) in filters
              for i from 0
              do (setf (cffi:mem-aref array :pointer (* 2 i)) (c-string name)
                       (cffi:mem-aref array :pointer (1+ (* 2 i)))
                       (c-string (if extensions
                                     (format nil "~{~A~^;~}" extensions)
                                     "*")))))
      (cffi:foreign-funcall "SDL_SetHintWithPriority" :string "SDL_FILE_DIALOG_DRIVER"
                                                      :string "portal" :int 0 :uint8)
      (push (list* id continuation memory) *file-dialogs*)
      (let ((props (cffi:foreign-funcall "SDL_CreateProperties" :uint32)))
        (when array
          (cffi:foreign-funcall "SDL_SetPointerProperty" :uint32 props :string "SDL.filedialog.filters"
                                                         :pointer array :uint8)
          (cffi:foreign-funcall "SDL_SetNumberProperty" :uint32 props :string "SDL.filedialog.nfilters"
                                                        :int64 count :uint8))
        (cffi:foreign-funcall "SDL_SetPointerProperty" :uint32 props :string "SDL.filedialog.window"
                                                       :pointer sdl :uint8)
        (when location
          (cffi:with-foreign-string (p location :encoding :utf-8)
            (cffi:foreign-funcall "SDL_SetStringProperty" :uint32 props :string "SDL.filedialog.location"
                                                          :pointer p :uint8)))
        (when title
          (cffi:with-foreign-string (p title :encoding :utf-8)
            (cffi:foreign-funcall "SDL_SetStringProperty" :uint32 props :string "SDL.filedialog.title"
                                                          :pointer p :uint8)))
        (cffi:foreign-funcall "SDL_SetBooleanProperty" :uint32 props :string "SDL.filedialog.many"
                                                       :uint8 (if many 1 0) :uint8)
        (cffi:foreign-funcall "SDL_ShowFileDialogWithProperties"
                              :int (ecase kind (:open 0) (:save 1) (:directory 2))
                              :pointer (cffi:callback file-dialog-answered)
                              :pointer (cffi:make-pointer id)
                              :uint32 props :void)
        (cffi:foreign-funcall "SDL_DestroyProperties" :uint32 props :void)))
    t))

;;; ---- message boxes and the name of the program for the system

(defun ensure-sdl ()
  "True when SDL3 is loaded (it is loaded on the first call, with SDL3_image
if it is there: loading a library again would unload it, and SDL's hints
with it)."
  (or (ensure-sdl-image)
      (cffi:foreign-library-loaded-p 'libsdl3)
      (handler-case (progn (cffi:use-foreign-library libsdl3) t)
        (error () nil))))

(cffi:define-foreign-library libx11 (t (:or "libX11.so.6" "libX11.so")))

(defun ensure-x11 ()
  "True when Xlib is loaded (it is loaded on the first call)."
  (or (cffi:foreign-library-loaded-p 'libx11)
      (handler-case (progn (cffi:use-foreign-library libx11) t)
        (error () nil))))

(defun program-on-path-p (name)
  "True when an executable NAME is in a directory of $PATH."
  (let ((path (getenv "PATH")) (start 0))
    (loop while (and path (< start (length path)))
          do (let* ((end (or (position #\: path :start start) (length path)))
                    (directory (subseq path start end)))
               (when (and (plusp (length directory))
                          (file-exists-p (concat directory "/" name)))
                 (return t))
               (setf start (1+ end))))))

(defun x-display-p ()
  "True when the X display of $DISPLAY opens."
  (let ((display (getenv "DISPLAY")))
    (and display (plusp (length display))
         (ensure-x11)
         (let ((connection (cffi:foreign-funcall "XOpenDisplay" :pointer (cffi:null-pointer)
                                                                :pointer)))
           (and (not (cffi:null-pointer-p connection))
                (progn (cffi:foreign-funcall "XCloseDisplay" :pointer connection :int)
                       t))))))

(defun message-box-flags (type)
  (logior (case type (:error #x10) (:warning #x20) (t #x40))
          #x80))                        ; SDL_MESSAGEBOX_BUTTONS_LEFT_TO_RIGHT

(defun show-message-box (title message buttons &key (type :info) (default 0) cancel)
  "Show MESSAGE in a message box of the system titled TITLE, with BUTTONS (a
list of strings, from left to right), and wait until the user answers:
the index of the button chosen, or CANCEL when the box is closed without
one.  TYPE: :INFO, :WARNING or :ERROR.  DEFAULT is the button of the Return
key, CANCEL that of Escape.  NIL, and the reason as the second value, when
the system shows none (SDL's message box: on Linux zenity, kdialog, else
its own on X11).  The window (while RUN-WINDOW runs) is its parent."
  (unless (ensure-sdl)
    (return-from show-message-box (values nil "no SDL3")))
  ;; (SDL 3.4 ends the program when it falls back to its box of X11 and no
  ;; X display opens: Wayland without zenity and kdialog)
  #-darwin
  (unless (or (program-on-path-p "zenity") (program-on-path-p "kdialog") (x-display-p))
    (return-from show-message-box (values nil "no zenity, kdialog or X display")))
  (let* ((n (length buttons))
         (memory '())
         ;; SDL_MessageBoxButtonData: flags (Uint32), buttonID (int), text
         (button-data (cffi:foreign-alloc :uint8 :count (* 16 (max n 1))))
         ;; SDL_MessageBoxData: flags, window, title, message, numbuttons,
         ;; buttons, colorScheme
         (data (cffi:foreign-alloc :uint8 :count 56)))
    (flet ((c-string (string)
             (let ((p (cffi:foreign-string-alloc string :encoding :utf-8)))
               (push p memory)
               p)))
      (unwind-protect
           (progn
             (loop for text in buttons
                   for i from 0
                   for base = (* 16 i)
                   do (setf (cffi:mem-ref button-data :uint32 base)
                            (logior (if (eql i default) 1 0) ; RETURNKEY_DEFAULT
                                    (if (eql i cancel) 2 0)) ; ESCAPEKEY_DEFAULT
                            (cffi:mem-ref button-data :int (+ base 4)) i
                            (cffi:mem-ref button-data :pointer (+ base 8)) (c-string text)))
             (setf (cffi:mem-ref data :uint32 0) (message-box-flags type)
                   (cffi:mem-ref data :pointer 8) (or *window* (cffi:null-pointer))
                   (cffi:mem-ref data :pointer 16) (c-string title)
                   (cffi:mem-ref data :pointer 24) (c-string message)
                   (cffi:mem-ref data :int 32) n
                   (cffi:mem-ref data :pointer 40) button-data
                   (cffi:mem-ref data :pointer 48) (cffi:null-pointer))
             (cffi:with-foreign-object (id :int)
               (setf (cffi:mem-ref id :int) -1)
               (if (zerop (cffi:foreign-funcall "SDL_ShowMessageBox" :pointer data :pointer id
                                                                     :uint8))
                   (values nil (cffi:foreign-funcall "SDL_GetError" :string))
                   (let ((chosen (cffi:mem-ref id :int)))
                     (if (and (<= 0 chosen) (< chosen n)) chosen cancel)))))
        (dolist (p memory) (cffi:foreign-free p))
        (cffi:foreign-free button-data)
        (cffi:foreign-free data)))))

(defun set-application-metadata (&key id name)
  "Name the program for the system, before RUN-WINDOW opens its window: ID
is the class of its windows (the app_id of Wayland, the class of X11's
WM_CLASS), which the desktop matches with the program's .desktop file
\(NAME.desktop, StartupWMClass=NAME); NAME is the name shown to the user.
Without an ID the class is the name of the executable (\"sbcl\" on SBCL)."
  (when (ensure-sdl)
    (flet ((property (key value)
             (cffi:with-foreign-string (p value :encoding :utf-8)
               (cffi:foreign-funcall "SDL_SetAppMetadataProperty" :string key :pointer p :uint8))))
      (when (and id (plusp (length id)))
        (cffi:with-foreign-string (p id :encoding :utf-8)
          (cffi:foreign-funcall "SDL_SetHint" :string "SDL_APP_ID" :pointer p :uint8))
        (property "SDL.app.metadata.identifier" id))
      (when (and name (plusp (length name)))
        (property "SDL.app.metadata.name" name))
      t)))

(defun set-window-class (id)
  "On X11, make ID the instance of the WM_CLASS of the window (while
RUN-WINDOW runs, before it is shown) as well as its class
\(SET-APPLICATION-METADATA): SDL makes the instance the name of the
executable.  True when it was set."
  (when (and *window* id (plusp (length id))
             (equal (cffi:foreign-funcall "SDL_GetCurrentVideoDriver" :string) "x11"))
    (let* ((props (cffi:foreign-funcall "SDL_GetWindowProperties" :pointer *window* :uint32))
           (display (cffi:foreign-funcall "SDL_GetPointerProperty" :uint32 props
                                          :string "SDL.window.x11.display"
                                          :pointer (cffi:null-pointer) :pointer))
           (xid (cffi:foreign-funcall "SDL_GetNumberProperty" :uint32 props
                                      :string "SDL.window.x11.window" :int64 0 :int64)))
      (when (and (not (cffi:null-pointer-p display)) (/= xid 0) (ensure-x11))
        (cffi:with-foreign-string (name id :encoding :utf-8)
          (cffi:with-foreign-object (hint :pointer 2)
            ;; XClassHint: res_name, res_class
            (setf (cffi:mem-aref hint :pointer 0) name
                  (cffi:mem-aref hint :pointer 1) name)
            (cffi:foreign-funcall "XSetClassHint" :pointer display :unsigned-long xid
                                                  :pointer hint :int)
            (cffi:foreign-funcall "XFlush" :pointer display :int)
            t))))))

(defun sdl-key-name (sym)
  "The keyword for an SDL key code, or NIL.  A key that types a character
is named by that character without Shift (SDL's key codes do not have the
modifiers applied): :A, :|1|, :|,|, :/ (Shift+, is :|,| with shift).  The
function keys are :F1 to :F12; the keypad's digits and signs are named as
the others."
  (cond ((= sym 13) :return) ((= sym 27) :escape) ((= sym 8) :backspace) ((= sym 9) :tab)
        ((= sym 32) :space) ((= sym 127) :delete)
        ((<= 97 sym 122) (intern (string (char-upcase (code-char sym))) :keyword))
        ;; (digits and signs: the key codes are their ASCII codes)
        ((<= 33 sym 126) (intern (string (code-char sym)) :keyword))
        ((= sym #x40000050) :left) ((= sym #x4000004F) :right)
        ((= sym #x40000052) :up) ((= sym #x40000051) :down)
        ((= sym #x4000004B) :page-up) ((= sym #x4000004E) :page-down)
        ((= sym #x4000004A) :home) ((= sym #x4000004D) :end)
        ((<= #x4000003A sym #x40000045)
         (intern (format nil "F~D" (- sym #x40000039)) :keyword))
        ;; (Alt alone: the menu bar)
        ((or (= sym #x400000E2) (= sym #x400000E6)) :alt)
        ;; (the keypad)
        ((= sym #x40000054) :/) ((= sym #x40000055) :*)
        ((= sym #x40000056) :-) ((= sym #x40000057) :+)
        ((<= #x40000059 sym #x40000061)
         (intern (string (code-char (+ 48 (- sym #x40000058)))) :keyword))
        ((= sym #x40000062) :|0|) ((= sym #x40000063) :|.|)
        (t nil)))

(defun text-key-p (name)
  "True for the keys that type a character other than a letter (digits,
signs): they come as keys (:key) only with Ctrl or Alt, else only as the
text they type (:text).  What they do then is the application's."
  (let ((string (symbol-name name)))
    (and (= (length string) 1) (not (alpha-char-p (char string 0))))))

(defun key-event-p (name mod)
  "True when the key NAME (SDL-KEY-NAME) pressed with the modifiers MOD
(SDL_Keymod) is to come as a key event (:key)."
  (and name (or (not (text-key-p name)) (logtest mod #x03C0))))

;;; ---- input methods: the window draws the text being composed (SDL's
;;; IME_IMPLEMENTED_UI "composition": the events :text-editing), the input
;;; method its list of candidates, where the caret is.

(defvar *text-input-area* nil
  "What SET-TEXT-INPUT-AREA gave SDL last: (window x y w h).")

(defun set-text-input-area (x y w h)
  "Tell the input method where the caret is (the rectangle X Y W H of the
window, px): it shows its candidates there."
  (let* ((window (current-window))
         (sdl (and window (os-window-sdl window)))
         (y (if window (+ y (frame-top window)) y)))
   (when sdl
    (let ((area (list (cffi:pointer-address sdl) x y w h)))
      (unless (equal area *text-input-area*)
        (setf *text-input-area* area)
        (cffi:with-foreign-object (rect :uint8 16)
          (setf (cffi:mem-ref rect :int32 0) x (cffi:mem-ref rect :int32 4) y
                (cffi:mem-ref rect :int32 8) w (cffi:mem-ref rect :int32 12) h)
          (cffi:foreign-funcall "SDL_SetTextInputArea" :pointer sdl :pointer rect :int 0
                                                       :uint8)))))))

(defun text-editing-event (event)
  "(:text-editing text start length) of SDL_EVENT_TEXT_EDITING: TEXT, what
the input method composes (\"\": nothing, as when it was canceled); from
START (characters), LENGTH characters are selected (the clause it
converts); -1: not given."
  (let ((p (cffi:mem-ref event :pointer 24)))
    (list :text-editing
          (if (cffi:null-pointer-p p) "" (cffi:foreign-string-to-lisp p :encoding :utf-8))
          (cffi:mem-ref event :int32 32) (cffi:mem-ref event :int32 36))))

(defun clear-text-composition ()
  "The text being composed was committed or taken away without the input
method: it forgets it too."
  (let ((sdl (window-sdl nil)))
    (when sdl
      (cffi:foreign-funcall "SDL_ClearComposition" :pointer sdl :uint8))))

(defvar *clipboard* "" "The clipboard when no window runs (SDL's needs its video).")

(defun clipboard-text ()
  "The text on the clipboard: the system's while the window runs."
  (if *window*
      (let ((p (cffi:foreign-funcall "SDL_GetClipboardText" :pointer)))
        (if (cffi:null-pointer-p p)
            ""
            (prog1 (cffi:foreign-string-to-lisp p :encoding :utf-8)
              (cffi:foreign-funcall "SDL_free" :pointer p :void))))
      *clipboard*))

(defun set-clipboard-text (text)
  (setf *clipboard* text)
  (when *window*
    (cffi:with-foreign-string (p text :encoding :utf-8)
      (cffi:foreign-funcall "SDL_SetClipboardText" :pointer p :uint8)))
  text)

(defparameter *pointer-shapes*
  '((:default . 0) (:text . 1) (:wait . 2) (:crosshair . 3) (:progress . 4)
    (:nwse-resize . 5) (:nesw-resize . 6) (:ew-resize . 7) (:ns-resize . 8) (:move . 9)
    (:not-allowed . 10) (:pointer . 11) (:nw-resize . 12) (:n-resize . 13) (:ne-resize . 14)
    (:e-resize . 15) (:se-resize . 16) (:s-resize . 17) (:sw-resize . 18) (:w-resize . 19))
  "The SDL_SystemCursor of each shape of the pointer.")

(defvar *pointer-cursors* nil "The SDL_Cursor made for each shape: an alist.")
(defvar *pointer-shape* :default "The shape of the pointer now.")

(defun set-pointer-shape (shape)
  "Show the pointer with SHAPE (a keyword named as a value of the CSS
cursor property; :default for another)."
  (let ((id (cdr (assoc shape *pointer-shapes*))))
    (unless id (setf shape :default id 0))
    (when (and *window* (not (eq shape *pointer-shape*)))
      (setf *pointer-shape* shape)
      (let ((cursor (or (cdr (assoc shape *pointer-cursors*))
                        (let ((new (cffi:foreign-funcall "SDL_CreateSystemCursor" :int id :pointer)))
                          (push (cons shape new) *pointer-cursors*)
                          new))))
        (unless (cffi:null-pointer-p cursor)
          (cffi:foreign-funcall "SDL_SetCursor" :pointer cursor :uint8))))
    shape))

(defun sdl-modifiers ()
  "The modifier keys held now: (ctrl shift alt meta)."
  (let ((mod (cffi:foreign-funcall "SDL_GetModState" :uint16)))
    (list (logtest mod #x00C0) (logtest mod #x0003) (logtest mod #x0300) (logtest mod #x0C00))))

(defun present-canvas (window canvas &optional (top 0) title-bar rect)
  "Copy CANVAS to the surface of WINDOW, TOP px below its top, and show it;
the canvas TITLE-BAR, if given, above it.  RECT: NIL, or (x0 y0 x1 y1),
the part of CANVAS that changed since it was copied onto the surface (the
same surface): only that part is copied and shown, without TITLE-BAR."
  (let ((surface (cffi:foreign-funcall "SDL_GetWindowSurface" :pointer window :pointer)))
    (when (and (not (cffi:null-pointer-p surface))
               (plusp (cffi:foreign-funcall "SDL_LockSurface" :pointer surface :uint8)))
      (let ((width (cffi:mem-ref surface :int 8))
            (height (cffi:mem-ref surface :int 12))
            (shown nil))
        (unwind-protect
             (let ((pitch (cffi:mem-ref surface :int 16))
                   (pixels (cffi:mem-ref surface :pointer 24))
                   (format (cffi:mem-ref surface :uint32 4)))
               (flet ((copy (canvas x0 y0 x1 y1 y)
                        ;; the part x0 y0 x1 y1 of CANVAS, Y px below the top
                        (let ((x1 (min x1 (canvas-width canvas) width))
                              (y1 (min y1 (canvas-height canvas) (- height y))))
                          (when (and (< x0 x1) (< y0 y1))
                            (cffi:with-pointer-to-vector-data (base (canvas-pixels canvas))
                              (cffi:foreign-funcall
                               "SDL_ConvertPixels"
                               :int (- x1 x0) :int (- y1 y0)
                               :uint32 #x16161804 ; SDL_PIXELFORMAT_XRGB8888
                               :pointer (cffi:inc-pointer base (* 4 (+ x0 (* y0 (canvas-width canvas)))))
                               :int (* 4 (canvas-width canvas))
                               :uint32 format
                               ;; (SDL_BYTESPERPIXEL: the low byte of the format)
                               :pointer (cffi:inc-pointer pixels (+ (* (+ y y0) pitch)
                                                                    (* x0 (ldb (byte 8 0) format))))
                               :int pitch :uint8))
                            (list x0 (+ y y0) (- x1 x0) (- y1 y0))))))
                 (if rect
                     (destructuring-bind (x0 y0 x1 y1) rect
                       (setf shown (copy canvas (max 0 x0) (max 0 y0) x1 y1 top)))
                     (progn
                       (when title-bar
                         (copy title-bar 0 0 (canvas-width title-bar) (canvas-height title-bar) 0))
                       (copy canvas 0 0 (canvas-width canvas) (canvas-height canvas) top)))))
          (cffi:foreign-funcall "SDL_UnlockSurface" :pointer surface :void))
        (cond ((null rect)
               (cffi:foreign-funcall "SDL_UpdateWindowSurface" :pointer window :uint8))
              (shown
               (cffi:with-foreign-object (r :int 4)
                 (loop for v in shown for i from 0 do (setf (cffi:mem-aref r :int i) v))
                 (cffi:foreign-funcall "SDL_UpdateWindowSurfaceRects"
                                       :pointer window :pointer r :int 1 :uint8))))
        ;; what tells the surface: a part is copied only onto the same
        (list (cffi:pointer-address surface) width height top)))))

;;; For tests: CLAIRN_WINDOW_TEST holds steps separated by ";" that are fed
;;; to the window as real SDL events (so the event decoding is tested too):
;;;   wheel N (notches down) | hwheel N (notches right) | click X Y
;;;   | key NAME [ctrl|alt|shift] | text STRING | mod [ctrl|alt|shift] | wait MS | shot FILE
;;;   | preedit START LENGTH [STRING] | drag-file X Y (another application drags
;;;   over the window) | drag-leave | drop-file X Y PATH... | drop-text X Y TEXT
;;;   | close | window N | windows | keyup NAME | quit
;;; "preedit" is what an input method composes (SDL_EVENT_TEXT_EDITING; no
;;; STRING: it has nothing, as when it is canceled).
;;; "shot" writes what is on the window's surface to a PNG file.  "close" asks
;;; the window to close, as the close button of its frame does.  The steps
;;; go to the main window, or after "window N" to the Nth window open (1 is
;;; the main one, 2 the first opened after it...: a popup is a window too).
;;; "windows" prints the titles of the windows open (a popup: "popup"),
;;; with their sizes.  "key" names: a letter, left, right, up, down,
;;; pagedown, end, home, return, backspace, escape, tab, f10, f11, alt;
;;; "keyup NAME" releases the key (alt: the menu bar).

(defvar *test-text-buffers* nil "UTF-8 strings referenced by queued test events.")

(defvar *test-window* nil "The OS-WINDOW the steps of CLAIRN_WINDOW_TEST go to (NIL: the main one).")

(defconstant +sdl-event-size+ 128) ; sizeof(SDL_Event)

(defun push-sdl-event (fill &optional window)
  "Push an SDL event that FILL fills, for WINDOW (an OS-WINDOW) if given."
  (cffi:with-foreign-object (event :uint8 +sdl-event-size+)
    (dotimes (i +sdl-event-size+) (setf (cffi:mem-aref event :uint8 i) 0))
    (when window
      (setf (cffi:mem-ref event :uint32 16) (os-window-id window)))
    (funcall fill event)
    (cffi:foreign-funcall "SDL_PushEvent" :pointer event :uint8)))

(defun save-window-surface (window path)
  "Write what WINDOW (an OS-WINDOW) shows to the PNG file PATH."
  (let ((canvas (os-window-canvas window)))
    (when (and *gpu-windows* (os-window-shown window))
      (let ((copy (make-canvas (canvas-width canvas) (canvas-height canvas))))
        (gpu-render-to-canvas (os-window-shown window) copy)
        (canvas-save-png copy path)
        (return-from save-window-surface))))
  (let ((surface (cffi:foreign-funcall "SDL_GetWindowSurface" :pointer (os-window-sdl window)
                                       :pointer)))
    (let ((image (sdl-surface-to-image surface))
          ;; (the content: below the title bar)
          (top (frame-top window)))
      (when image
        (let ((canvas (make-canvas (image-width image) (max 1 (- (image-height image) top)))))
          (replace (canvas-pixels canvas) (image-data image) :start2 (* top (image-width image)))
          (canvas-save-png canvas path))))))

;;; Drag and drop from other applications: SDL gives SDL_EVENT_DROP_BEGIN,
;;; SDL_EVENT_DROP_POSITION while it is over the window, then where it is
;;; dropped an SDL_EVENT_DROP_FILE for each file (or SDL_EVENT_DROP_TEXT),
;;; and SDL_EVENT_DROP_COMPLETE (alone when it left the window).  They are
;;; the events (:drag-files-over x y), then (:drop-files x y paths) or
;;; (:drop-text x y text), or (:drag-files-leave).

(defvar *drops* '()
  "For each window (an OS-WINDOW) that a drag is over, what was dropped
since SDL_EVENT_DROP_BEGIN: (window paths . texts), newest first.")

(defun sdl-drop-event (event window)
  "The event of WINDOW (an OS-WINDOW) for the SDL_DropEvent EVENT, or NIL."
  (let ((type (cffi:mem-ref event :uint32 0))
        (x (floor (cffi:mem-ref event :float 20)))
        (y (floor (cffi:mem-ref event :float 24)))
        (data (cffi:mem-ref event :pointer 40)))
    (flet ((data ()
             (and (not (cffi:null-pointer-p data))
                  (cffi:foreign-string-to-lisp data :encoding :utf-8)))
           (drop ()
             (cdr (or (assoc window *drops*)
                      (car (push (list* window '() '()) *drops*))))))
      (case type
        (#x1002 (setf *drops* (remove window *drops* :key #'car)) nil)  ; BEGIN
        (#x1004 (list :drag-files-over x y))                            ; POSITION
        (#x1000 (let ((path (data)))                                    ; FILE
                  (when path (push path (car (drop))))
                  nil))
        (#x1001 (let ((text (data)))                                    ; TEXT
                  (when text (push text (cdr (drop))))
                  nil))
        (#x1003 (let ((drop (cdr (assoc window *drops*))))              ; COMPLETE
                  (setf *drops* (remove window *drops* :key #'car))
                  (cond ((car drop) (list :drop-files x y (reverse (car drop))))
                        ((cdr drop) (list :drop-text x y
                                          (format nil "~{~A~^~%~}" (reverse (cdr drop)))))
                        (t (list :drag-files-leave)))))))))

(defun push-drop-event (window type x y &optional string)
  "For the tests: an SDL_DropEvent of TYPE at X, Y (STRING: its data) for
WINDOW (an OS-WINDOW)."
  (let ((buffer (and string
                     (cffi:with-foreign-string (p string :encoding :utf-8)
                       (cffi:foreign-funcall "SDL_strdup" :pointer p :pointer)))))
    (when buffer (push buffer *test-text-buffers*))
    (push-sdl-event (lambda (e)
                      (setf (cffi:mem-ref e :uint32 0) type
                            (cffi:mem-ref e :float 20) (float x 1.0)
                            (cffi:mem-ref e :float 24) (float y 1.0))
                      (when buffer (setf (cffi:mem-ref e :pointer 40) buffer)))
                    window)))

(defun window-title (window)
  (cffi:foreign-funcall "SDL_GetWindowTitle" :pointer (os-window-sdl window) :string))

(defun run-test-step (step)
  "Do one step of CLAIRN_WINDOW_TEST.  Returns :QUIT to end."
  (let* ((words (split-ascii-whitespace step))
         (name (first words))
         (window (if (and *test-window* (member *test-window* *os-windows*))
                     *test-window*
                     *main-window*))
         (mods (logior (if (member "ctrl" words :test #'string=) #x40 0)
                       (if (member "alt" words :test #'string=) #x100 0)
                       (if (member "shift" words :test #'string=) #x1 0)))
         (numbers (mapcar (lambda (s) (parse-integer s :junk-allowed t)) (rest words)))
         ;; (X Y are those of the content: below the title bar)
         (top (frame-top window)))
    (cond
      ((null name) nil)
      ((string= name "mod") (cffi:foreign-funcall "SDL_SetModState" :uint16 mods :void))
      ((string= name "window")
       (let ((chosen (nth (1- (or (first numbers) 1)) *os-windows*)))
         (if chosen
             (setf *test-window* chosen)
             (format t "no window ~A~%" (second words)))))
      ((string= name "windows")
       (format t "windows:~{ ~A~}~%"
               (mapcar (lambda (w)
                         (let ((canvas (os-window-canvas w)))
                           (format nil "~S(~Dx~D~@[ at ~{~D,~D~}~])"
                                   (if (os-window-popup w) "popup" (window-title w))
                                   (canvas-width canvas) (canvas-height canvas)
                                   (and (os-window-popup w)
                                        (multiple-value-list (window-position w))))))
                       *os-windows*)))
      ((string= name "wheel")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x403
                               (cffi:mem-ref e :float 28) (float (- (first numbers)) 1.0)))
                       window))
      ((string= name "hwheel")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x403
                               (cffi:mem-ref e :float 24) (float (first numbers) 1.0)))
                       window))
      ((member name '("click" "down" "up") :test #'string=)
       ;; click X Y | down X Y [right|middle] | up X Y [right|middle]
       (let ((button (cond ((member "right" words :test #'string=) 3)
                           ((member "middle" words :test #'string=) 2)
                           (t 1))))
         (flet ((press (type)
                  (push-sdl-event (lambda (e)
                                    (setf (cffi:mem-ref e :uint32 0) type
                                          (cffi:mem-ref e :uint8 24) button
                                          (cffi:mem-ref e :uint8 25) (if (= type #x401) 1 0)
                                          (cffi:mem-ref e :uint8 26) 1
                                          (cffi:mem-ref e :float 28) (float (first numbers) 1.0)
                                          (cffi:mem-ref e :float 32) (float (+ (second numbers) top) 1.0)))
                                  window)))
           (unless (string= name "up") (press #x401))
           (unless (string= name "down") (press #x402)))))
      ((string= name "move")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x400
                               (cffi:mem-ref e :float 28) (float (first numbers) 1.0)
                               (cffi:mem-ref e :float 32) (float (+ (second numbers) top) 1.0)))
                       window))
      ((member name '("key" "keyup") :test #'string=)
       (let* ((key (second words))
              (sym (cond ((string= key "left") #x40000050) ((string= key "right") #x4000004F)
                         ((string= key "down") #x40000051) ((string= key "up") #x40000052)
                         ((string= key "pagedown") #x4000004E) ((string= key "end") #x4000004D)
                         ((string= key "home") #x4000004A) ((string= key "return") 13)
                         ((string= key "backspace") 8) ((string= key "escape") 27)
                         ((string= key "tab") 9) ((string= key "f10") #x40000043)
                         ((string= key "f11") #x40000044) ((string= key "alt") #x400000E2)
                         (t (char-code (char key 0)))))
              (down (string= name "key")))
         (push-sdl-event (lambda (e)
                           (setf (cffi:mem-ref e :uint32 0) (if down #x300 #x301)
                                 (cffi:mem-ref e :uint8 36) (if down 1 0)
                                 (cffi:mem-ref e :uint32 28) sym
                                 (cffi:mem-ref e :uint16 32) mods))
                         window)))
      ((string= name "text")
       (let ((text (subseq step (min (length step) (+ (search "text" step) 5)))))
         (cffi:with-foreign-string (p text :encoding :utf-8)
           (let ((buffer (cffi:foreign-funcall "SDL_strdup" :pointer p :pointer)))
             (push buffer *test-text-buffers*)
             (push-sdl-event (lambda (e)
                               (setf (cffi:mem-ref e :uint32 0) #x303
                                     (cffi:mem-ref e :pointer 24) buffer))
                             window)))))
      ((string= name "preedit")
       ;; preedit START LENGTH [STRING]
       (let ((text (format nil "~{~A~^ ~}" (nthcdr 3 words))))
         (cffi:with-foreign-string (p text :encoding :utf-8)
           (let ((buffer (cffi:foreign-funcall "SDL_strdup" :pointer p :pointer)))
             (push buffer *test-text-buffers*)
             (push-sdl-event (lambda (e)
                               (setf (cffi:mem-ref e :uint32 0) #x302
                                     (cffi:mem-ref e :pointer 24) buffer
                                     (cffi:mem-ref e :int32 32) (or (first numbers) -1)
                                     (cffi:mem-ref e :int32 36) (or (second numbers) -1)))
                             window)))))
      ((string= name "drag-file")
       (push-drop-event window #x1002 0 0)
       (push-drop-event window #x1004 (first numbers) (+ (second numbers) top)))
      ((string= name "drag-leave") (push-drop-event window #x1003 0 0))
      ((member name '("drop-file" "drop-text") :test #'string=)
       (let ((x (first numbers)) (y (+ (second numbers) top)))
         (push-drop-event window #x1002 0 0)
         (push-drop-event window #x1004 x y)
         (if (string= name "drop-file")
             (dolist (path (cdddr words)) (push-drop-event window #x1000 x y path))
             ;; (the text: what is after X and Y)
             (let* ((step (string-left-trim " " step))
                    (a (position #\Space step))
                    (b (and a (position #\Space step :start (1+ a))))
                    (c (and b (position #\Space step :start (1+ b)))))
               (push-drop-event window #x1001 x y (if c (subseq step (1+ c)) ""))))
         (push-drop-event window #x1003 x y)))
      ((string= name "wait") (sleep (/ (or (first numbers) 100) 1000)))
      ((string= name "shot") (save-window-surface window (second words))
       (format t "shot ~A~%" (second words)))
      ((string= name "close")
       (push-sdl-event (lambda (e) (setf (cffi:mem-ref e :uint32 0) #x210)) window))
      ((string= name "quit") :quit))))

(defun utf-8-locale-for-x11 ()
  "On X11, SDL gives a title that is not ASCII to the window manager
\(_NET_WM_NAME) only when the C library's locale has UTF-8 characters, and
a program of SBCL keeps the locale \"C\": take the user's (LANG...), else
C.UTF-8.  (Only the characters, LC_CTYPE, of glibc.)"
  (when (equal (cffi:foreign-funcall "SDL_GetCurrentVideoDriver" :string) "x11")
    (flet ((utf-8-p (name)
             (and name (or (search "UTF-8" name) (search "utf8" name) (search "UTF8" name)
                           (search "utf-8" name))))
           (set-locale (name)
             (cffi:foreign-funcall "setlocale" :int 0 :string name :string)))
      (unless (utf-8-p (cffi:foreign-funcall "setlocale" :int 0 :pointer (cffi:null-pointer) :string))
        (unless (utf-8-p (set-locale ""))
          (set-locale "C.UTF-8"))))))

(defun present-window (window &optional rect)
  "Show what WINDOW (an OS-WINDOW) drew last, below its title bar if it has
one.  RECT: NIL, or (x0 y0 x1 y1), canvas px: the canvas changed only
there since it was shown (the rest is not copied again)."
  (let ((sdl (os-window-sdl window))
        (canvas (os-window-canvas window))
        (top (frame-top window)))
    (when sdl
      (if *gpu-windows*
          (when (os-window-shown window)
            (gpu-present-recording sdl (os-window-shown window)
                                   (canvas-width canvas) (canvas-height canvas)
                                   :title-bar (and (plusp top) (title-bar-canvas window))))
          ;; (a part only onto the surface it was all shown on, unchanged)
          (setf (os-window-surface window)
                (if (and rect (os-window-surface window)
                         (equal (window-surface-key sdl top) (os-window-surface window)))
                    (present-canvas sdl canvas top nil rect)
                    (present-canvas sdl canvas top
                                    (and (plusp top) (title-bar-canvas window)))))))))

(defun window-surface-key (sdl top)
  "What tells the surface of the SDL window SDL now, as PRESENT-CANVAS
returns it, or NIL."
  (let ((surface (cffi:foreign-funcall "SDL_GetWindowSurface" :pointer sdl :pointer)))
    (unless (cffi:null-pointer-p surface)
      (list (cffi:pointer-address surface) (cffi:mem-ref surface :int 8)
            (cffi:mem-ref surface :int 12) top))))

(defun title-bar-canvas (window)
  "A canvas with the title bar of WINDOW (an OS-WINDOW with a frame) drawn on it."
  (let ((width (canvas-width (os-window-canvas window)))
        (canvas (os-window-frame-canvas window)))
    (unless (and canvas (= (canvas-width canvas) width))
      (setf canvas (make-canvas width +title-bar-height+)
            (os-window-frame-canvas window) canvas))
    (draw-frame canvas (os-window-frame window) width)
    canvas))

(defun dispatch-window (window event)
  "Call the handler of WINDOW (an OS-WINDOW) with EVENT and its canvas; show
the canvas when it returns true, close WINDOW when it returns :QUIT."
  (when (member (os-window-state window) '(:new :open))
    (let ((*current-window* window)
          (canvas (os-window-canvas window)))
      (when *gpu-windows* (canvas-start-recording canvas))
      (let ((result (funcall (os-window-handler window) event canvas))
            (recording (and *gpu-windows* (canvas-stop-recording canvas))))
        (cond ((eq result :quit) (close-window window))
              (result
               (when *gpu-windows* (setf (os-window-shown window) recording))
               (present-window window (and (consp result) result))))))))

(defun start-window (window)
  "WINDOW (an OS-WINDOW) is new: its handler gets (:init), then it is shown."
  (dispatch-window window '(:init))
  (when (eq (os-window-state window) :new)
    (setf (os-window-state window) :open)
    (let ((sdl (os-window-sdl window)))
      (unless (os-window-popup window)
        ;; (at the size the handler may have given it)
        (let ((position (os-window-position window)))
          (cffi:foreign-funcall "SDL_SetWindowPosition" :pointer sdl
                                :int (if position (car position) #x2FFF0000)
                                :int (if position (cdr position) #x2FFF0000) :uint8)))
      (cffi:foreign-funcall "SDL_ShowWindow" :pointer sdl :uint8)
      (present-window window))))

(defun event-window (event)
  "The OS-WINDOW the SDL EVENT is for (its windowID), the main one for the
events of no window, NIL for a window that is closed."
  (let* ((type (cffi:mem-ref event :uint32 0))
         ;; (the events of a window, the keyboard, the mouse, drops)
         (id (and (or (<= #x200 type #x4FF) (<= #x1000 type #x10FF))
                  (cffi:mem-ref event :uint32 16))))
    (if (and id (plusp id))
        (find id *os-windows* :key #'os-window-id)
        *main-window*)))

(defun close-requested (window)
  "The user asked WINDOW to close (its close button; for the main window,
also the system asking the program to end)."
  (if (os-window-confirm-close window)
      (dispatch-window window '(:close-requested))
      (close-window window)))

(defun handle-sdl-event (event window)
  "Give WINDOW (an OS-WINDOW) what the SDL EVENT says: the one place where
the kinds of SDL's events are told apart."
  (let ((type (cffi:mem-ref event :uint32 0))
        (frame (os-window-frame window))
        ;; (the events of the mouse and of drops: at x, y of the content)
        (top (frame-top window)))
    (case type
      ((#x100 #x210)          ; SDL_EVENT_QUIT, SDL_EVENT_WINDOW_CLOSE_REQUESTED
       (close-requested window))
      (#x204 (present-window window))           ; SDL_EVENT_WINDOW_EXPOSED
      ;; SDL_EVENT_WINDOW_RESIZED, _ENTER_FULLSCREEN, _LEAVE_FULLSCREEN (no
      ;; title bar then)
      ((#x206 #x217 #x218) (fit-canvas window))
      ((#x20A #x20B) (update-frame window))     ; SDL_EVENT_WINDOW_MAXIMIZED, _RESTORED
      (#x20D (when frame (frame-pointer-left window))) ; SDL_EVENT_WINDOW_MOUSE_LEAVE
      (#x205                                    ; SDL_EVENT_WINDOW_MOVED
       ;; (a popup: where the system put it, relative to its parent; it
       ;; keeps popups on the screen by sliding them)
       (when (os-window-popup window)
         (dispatch-window window (list :moved (cffi:mem-ref event :int32 20)
                                       (- (cffi:mem-ref event :int32 24)
                                          (popup-parent-top window))))))
      (#x20E                                    ; SDL_EVENT_WINDOW_FOCUS_GAINED
       (setf *focused-window* window)
       (update-frame window))
      (#x20F                                    ; SDL_EVENT_WINDOW_FOCUS_LOST
       (when (eq *focused-window* window) (setf *focused-window* nil))
       (update-frame window)
       ;; (a popup menu has the keyboard while it is open: it loses it when
       ;; the user goes to another program; Alt pressed alone is forgotten)
       (dispatch-window window '(:focus-out)))
      (#x300                                    ; SDL_EVENT_KEY_DOWN
       (let* ((sym (cffi:mem-ref event :uint32 28))
              (mod (cffi:mem-ref event :uint16 32))
              (name (sdl-key-name sym)))
         (when (and (key-event-p name mod)
                    ;; (Alt held: once)
                    (not (and (eq name :alt) (plusp (cffi:mem-ref event :uint8 37)))))
           (dispatch-window window (list :key name (logtest mod #x00C0) (logtest mod #x0300)
                                         (logtest mod #x0003))))))
      (#x301                                    ; SDL_EVENT_KEY_UP
       ;; (only Alt: alone, it goes to the menu bar)
       (when (eq (sdl-key-name (cffi:mem-ref event :uint32 28)) :alt)
         (dispatch-window window '(:key-up :alt))))
      (#x302                                    ; SDL_EVENT_TEXT_EDITING
       (dispatch-window window (text-editing-event event)))
      (#x303                                    ; SDL_EVENT_TEXT_INPUT
       (let ((text (cffi:foreign-string-to-lisp (cffi:mem-ref event :pointer 24)
                                                :encoding :utf-8)))
         (when (plusp (length text))
           (dispatch-window window (list :text text)))))
      (#x400                                    ; SDL_EVENT_MOUSE_MOTION
       (let ((x (floor (cffi:mem-ref event :float 28)))
             (y (floor (cffi:mem-ref event :float 32))))
         (when frame
           (set-frame-hover window (and (< y top)
                                        (frame-button-at (sdl-window-size (os-window-sdl window))
                                                         x y))))
         ;; (above the content too: a drag that goes up)
         (dispatch-window window (list* :mouse-move x (- y top) (sdl-modifiers)))))
      (#x401                                    ; SDL_EVENT_MOUSE_BUTTON_DOWN
       (let ((button (cffi:mem-ref event :uint8 24))
             (x (floor (cffi:mem-ref event :float 28)))
             (y (floor (cffi:mem-ref event :float 32))))
         (if (< y top)
             (frame-mouse-down window x y button)
             (dispatch-window window (list* :mouse-down x (- y top)
                                            ;; SDL: 1 left, 2 middle, 3 right, 4 back, 5 forward
                                            button
                                            ;; the click count
                                            (max 1 (cffi:mem-ref event :uint8 26))
                                            (sdl-modifiers))))))
      (#x402                                    ; SDL_EVENT_MOUSE_BUTTON_UP
       (let ((x (floor (cffi:mem-ref event :float 28)))
             (y (floor (cffi:mem-ref event :float 32))))
         (if (and frame (frame-pressed frame))
             (frame-mouse-up window x y)
             (dispatch-window window (list* :mouse-up x (- y top)
                                            (cffi:mem-ref event :uint8 24)
                                            (sdl-modifiers))))))
      ((#x1000 #x1001 #x1002 #x1003 #x1004)     ; SDL_EVENT_DROP_*
       (let ((drop (sdl-drop-event event window)))
         (when drop
           (dispatch-window window (if (and (plusp top) (member (first drop) '(:drag-files-over
                                                                               :drop-files
                                                                               :drop-text)))
                                       (list* (first drop) (second drop) (- (third drop) top)
                                              (cdddr drop))
                                       drop)))))
      (#x403                                    ; SDL_EVENT_MOUSE_WHEEL
       (let ((dx (cffi:mem-ref event :float 24))
             (dy (cffi:mem-ref event :float 28)))
         ;; with shift held, the wheel scrolls across
         (when (and (zerop dx)
                    (logtest (cffi:foreign-funcall "SDL_GetModState" :uint16) #x0003))
           (setf dx (- dy) dy 0))
         ;; (with Ctrl it zooms)
         (dispatch-window window (list :wheel (round (* 100 dx)) (round (* -100 dy))
                                       (logtest (cffi:foreign-funcall "SDL_GetModState" :uint16)
                                                #x00C0))))))))

(defun settle-windows ()
  "What the handlers did to the windows: the new ones get (:init) and are
shown, those closed are destroyed, those posted to get their events.  False
when the main window is closed."
  (loop repeat 100
        do (dolist (window (copy-list *os-windows*))
             (when (eq (os-window-state window) :new)
               (start-window window)))
           (dolist (window (copy-list *os-windows*))
             (when (eq (os-window-state window) :closing)
               (when (eq window *main-window*)
                 (return-from settle-windows nil))
               (destroy-os-window window)))
           (let ((window (find-if #'os-window-events *os-windows*)))
             (if window
                 (dispatch-window window (pop (os-window-events window)))
                 (return))))
  t)

(defun run-window (handler &rest options &key title width height confirm-close)
  "Open a window and call HANDLER with each event and the canvas to draw
on (%RUN-WINDOW).  On SBCL, with the traps of floating point masked, as
clysm's programs (WebAssembly and native) run: where there is no GPU, SDL
draws the window with Mesa's llvmpipe, whose threads take the modes of the
thread that makes them, and a trap there (a thread that is not Lisp's)
ends the program with SIGFPE."
  (declare (ignore title width height confirm-close))
  #+sbcl (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
           (apply #'%run-window handler options))
  #-sbcl (apply #'%run-window handler options))

(defun %run-window (handler &key (title "Clairn") (width 1280) (height 800) confirm-close)
  "Open a window and call HANDLER with each event and the canvas to draw
on: (funcall handler event canvas).  The first event is (:init), before
the window is shown (the handler can set its size and icon).  When HANDLER
returns true the canvas is shown (a list (x0 y0 x1 y1): it changed only
there); when it returns :QUIT the window closes.
When the user asks the window to close (the close button of its frame, or
the system asks the program to end), it closes, or with CONFIRM-CLOSE true
HANDLER gets (:close-requested) and closes it by returning :QUIT.  Returns
when the window is closed.  It is the main window: while it is open,
OPEN-WINDOW opens others, and (:tick) goes to each window."
  (ensure-sdl-image)
  ;; (when SDL looks for a renderer, Mesa's Vulkan driver writes at its
  ;; level "info" that it cannot present where the X server has no DRI3:
  ;; Xvfb, X over the network; only its warnings and errors are written,
  ;; unless MESA_LOG_LEVEL is given)
  (unless (getenv "MESA_LOG_LEVEL")
    (cffi:foreign-funcall "setenv" :string "MESA_LOG_LEVEL" :string "warning" :int 0 :int))
  ;; (the close button of the last window would also be an SDL_EVENT_QUIT)
  (cffi:foreign-funcall "SDL_SetHint" :string "SDL_QUIT_ON_LAST_WINDOW_CLOSE"
                                      :string (if confirm-close "0" "1") :uint8)
  ;; (the window draws the text being composed with an input method)
  (cffi:foreign-funcall "SDL_SetHint" :string "SDL_IME_IMPLEMENTED_UI" :string "composition" :uint8)
  (when (zerop (cffi:foreign-funcall "SDL_Init" :uint32 #x20 :uint8))
    (error "SDL_Init failed: ~A" (cffi:foreign-funcall "SDL_GetError" :string)))
  (utf-8-locale-for-x11)
  (let* ((*own-frames* (own-frames-p))
         (sdl (create-sdl-window title width height))
         (main (and (not (cffi:null-pointer-p sdl))
                    (%make-os-window :sdl sdl
                                     :id (cffi:foreign-funcall "SDL_GetWindowID" :pointer sdl
                                                                                 :uint32)
                                     :handler handler :canvas (make-canvas width height)
                                     :confirm-close confirm-close)))
         ;; drawing with the GPU (CLAIRN_GPU=1): the canvas records, the
         ;; last frame recorded is drawn on the window
         (*gpu-windows* (and main (gpu-window-p) (progn (make-gpu sdl) t)))
         (*window* sdl)
         (*main-window* main)
         (*os-windows* (and main (list main)))
         (*current-window* nil)
         (*focused-window* nil)
         (*tick-at* nil)
         (*test-text-buffers* nil)
         (*test-window* nil)
         ;; another thread wakes the loop with a user event
         (*wake-window* (lambda ()
                          (push-sdl-event (lambda (e) (setf (cffi:mem-ref e :uint32 0) #x8000)))))
         (*pointer-cursors* nil)
         (*pointer-shape* :default)
         (test-steps (let ((script (getenv "CLAIRN_WINDOW_TEST")))
                       (and script (append (split-string script #\;) (list "quit"))))))
    (unless main
      (error "SDL_CreateWindow failed: ~A" (cffi:foreign-funcall "SDL_GetError" :string)))
    (give-frame main title)
    (cffi:foreign-funcall "SDL_StartTextInput" :pointer sdl :uint8)
    (unwind-protect
         (cffi:with-foreign-object (event :uint8 +sdl-event-size+)
           (loop
             (unless (settle-windows) (return))
             (when (and test-steps
                        (zerop (cffi:foreign-funcall "SDL_PollEvent" :pointer (cffi:null-pointer)
                                                                     :uint8)))
               ;; the queue is empty: the next step of the test
               (when (eq (run-test-step (pop test-steps)) :quit)
                 (return)))
             ;; a tick is due: what was posted by other threads, or a timer
             (when (or (and *tick-at* (>= (get-internal-real-time) *tick-at*))
                       *posted*)
               (setf *tick-at* nil)
               (dolist (window (copy-list *os-windows*))
                 (dispatch-window window '(:tick))))
             (unless (settle-windows) (return))
             ;; nothing to do until the next event: the time to collect
             (when (zerop (cffi:foreign-funcall "SDL_PollEvent" :pointer (cffi:null-pointer)
                                                :uint8))
               (collect-garbage-when-idle))
             (when (plusp (wait-window-event
                           event
                           (cond (test-steps 1)
                                 (*tick-at*
                                  (max 1 (min 100 (floor (* 1000 (- *tick-at*
                                                                   (get-internal-real-time)))
                                                         internal-time-units-per-second))))
                                 (t 100))))
               (let ((window (event-window event)))
                 (when window
                   (handle-sdl-event event window))))))
      (dolist (window (reverse *os-windows*))
        (unless (eq window main)
          (destroy-os-window window)))
      (gpu-release-window sdl)
      (cffi:foreign-funcall "SDL_StopTextInput" :pointer sdl :uint8)
      (dolist (c *pointer-cursors*)
        (unless (cffi:null-pointer-p (cdr c))
          (cffi:foreign-funcall "SDL_DestroyCursor" :pointer (cdr c) :void)))
      (cffi:foreign-funcall "SDL_DestroyWindow" :pointer sdl :void)
      (cffi:foreign-funcall "SDL_Quit" :void)
      (dolist (p *test-text-buffers*) (cffi:foreign-funcall "SDL_free" :pointer p :void)))))
