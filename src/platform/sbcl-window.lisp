;;;; The window on SBCL: SDL3.  The canvas is copied to the window's surface.

(in-package :clairn.platform)

(defvar *window* nil "The SDL_Window, while RUN-WINDOW runs.")

(defvar *tick-at* nil "Internal real time at which the handler wants a (:tick) event.")

(defun schedule-tick (delay-ms)
  "Have the window's handler called with (:tick) in DELAY-MS (or earlier)."
  (let ((at (+ (get-internal-real-time)
               (floor (* (max 0 delay-ms) internal-time-units-per-second) 1000))))
    (when (or (null *tick-at*) (< at *tick-at*))
      (setf *tick-at* at))))

(defun set-window-title (title)
  (when *window*
    (cffi:with-foreign-string (p title :encoding :utf-8)
      (cffi:foreign-funcall "SDL_SetWindowTitle" :pointer *window* :pointer p :uint8))))

(defun window-open-p ()
  "True while RUN-WINDOW runs."
  (and *window* t))

(defun set-window-size (width height)
  "Make the window (while RUN-WINDOW runs) WIDTH x HEIGHT."
  (when *window*
    (cffi:foreign-funcall "SDL_SetWindowSize" :pointer *window* :int width :int height :uint8)))

(defun set-window-minimum-size (width height)
  "The user cannot make the window smaller than WIDTH x HEIGHT (0: no limit)."
  (when *window*
    (cffi:foreign-funcall "SDL_SetWindowMinimumSize" :pointer *window*
                                                     :int width :int height :uint8)))

(defun set-window-icon (octets)
  "Make the image file in OCTETS (PNG...) the icon of the window.  True
when it could be decoded."
  (when (and *window* (ensure-sdl-image))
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
              (cffi:foreign-funcall "SDL_SetWindowIcon" :pointer *window* :pointer surface :uint8)
              (cffi:foreign-funcall "SDL_DestroySurface" :pointer surface :void)
              t)))))))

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

(defun show-file-dialog (kind continuation &key title filters location many)
  "Ask the user for files in a dialog of the system: KIND is :OPEN, :SAVE or
:DIRECTORY.  CONTINUATION is called later, in the loop of the window, with
the list of the paths chosen (NIL: the dialog was cancelled) or with
\(:ERROR message) when the system has no such dialog.  FILTERS: a list of
\(name extension...).  LOCATION: the directory or file to start from.  MANY:
several files may be chosen.  NIL (and CONTINUATION is not called) when no
window runs."
  (unless *window*
    (return-from show-file-dialog nil))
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
                                                       :pointer *window* :uint8)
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
  "The keyword for an SDL key code, or NIL."
  (cond ((= sym 13) :return) ((= sym 27) :escape) ((= sym 8) :backspace) ((= sym 9) :tab)
        ((= sym 32) :space) ((= sym 127) :delete)
        ((<= 97 sym 122) (intern (string (char-upcase (code-char sym))) :keyword))
        ((= sym #x40000050) :left) ((= sym #x4000004F) :right)
        ((= sym #x40000052) :up) ((= sym #x40000051) :down)
        ((= sym #x4000004B) :page-up) ((= sym #x4000004E) :page-down)
        ((= sym #x4000004A) :home) ((= sym #x4000004D) :end)
        ((= sym #x4000003E) :f5)
        ;; (with Ctrl only: see CTRL-ONLY-KEY-P)
        ((or (= sym 61) (= sym 43) (= sym 45) (= sym 48))
         (intern (string (code-char sym)) :keyword))
        ((= sym #x40000057) :+) ((= sym #x40000056) :-) ((= sym #x40000062) :|0|)
        (t nil)))

(defun ctrl-only-key-p (name)
  "True for the printable keys that are reported as keys only with Ctrl
(else they type text: a :text event).  What they do is the application's."
  (member name '(:= :+ :- :|0|)))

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

(defun sdl-modifiers ()
  "The modifier keys held now: (ctrl shift alt meta)."
  (let ((mod (cffi:foreign-funcall "SDL_GetModState" :uint16)))
    (list (logtest mod #x00C0) (logtest mod #x0003) (logtest mod #x0300) (logtest mod #x0C00))))

(defun present-canvas (window canvas)
  "Copy CANVAS to the surface of WINDOW and show it."
  (let ((surface (cffi:foreign-funcall "SDL_GetWindowSurface" :pointer window :pointer)))
    (when (and (not (cffi:null-pointer-p surface))
               (plusp (cffi:foreign-funcall "SDL_LockSurface" :pointer surface :uint8)))
      (unwind-protect
           (cffi:with-pointer-to-vector-data (base (canvas-pixels canvas))
             (cffi:foreign-funcall "SDL_ConvertPixels"
                                   :int (min (canvas-width canvas) (cffi:mem-ref surface :int 8))
                                   :int (min (canvas-height canvas) (cffi:mem-ref surface :int 12))
                                   :uint32 #x16161804 ; SDL_PIXELFORMAT_XRGB8888
                                   :pointer base :int (* 4 (canvas-width canvas))
                                   :uint32 (cffi:mem-ref surface :uint32 4)
                                   :pointer (cffi:mem-ref surface :pointer 24)
                                   :int (cffi:mem-ref surface :int 16) :uint8))
        (cffi:foreign-funcall "SDL_UnlockSurface" :pointer surface :void))
      (cffi:foreign-funcall "SDL_UpdateWindowSurface" :pointer window :uint8))))

;;; For tests: CLAIRN_WINDOW_TEST holds steps separated by ";" that are fed
;;; to the window as real SDL events (so the event decoding is tested too):
;;;   wheel N (notches down) | hwheel N (notches right) | click X Y
;;;   | key NAME [ctrl|alt|shift] | text STRING | mod [ctrl|alt|shift] | wait MS | shot FILE
;;;   | close | quit
;;; "shot" writes what is on the window's surface to a PNG file.  "close" asks
;;; the window to close, as the close button of its frame does.

(defvar *test-text-buffers* nil "UTF-8 strings referenced by queued test events.")

(defconstant +sdl-event-size+ 128) ; sizeof(SDL_Event)

(defun push-sdl-event (fill)
  (cffi:with-foreign-object (event :uint8 +sdl-event-size+)
    (dotimes (i +sdl-event-size+) (setf (cffi:mem-aref event :uint8 i) 0))
    (funcall fill event)
    (cffi:foreign-funcall "SDL_PushEvent" :pointer event :uint8)))

(defvar *gpu-shown* nil
  "When the window draws with the GPU: (recording width height) of what it
shows.")

(defun save-window-surface (window path)
  (when *gpu-shown*
    (destructuring-bind (recording width height) *gpu-shown*
      (let ((canvas (make-canvas width height)))
        (gpu-render-to-canvas recording canvas)
        (canvas-save-png canvas path)
        (return-from save-window-surface))))
  (let ((surface (cffi:foreign-funcall "SDL_GetWindowSurface" :pointer window :pointer)))
    (let ((image (sdl-surface-to-image surface)))
      (when image
        (let ((canvas (make-canvas (image-width image) (image-height image))))
          (replace (canvas-pixels canvas) (image-data image))
          (canvas-save-png canvas path))))))

(defun run-test-step (step window)
  "Do one step of CLAIRN_WINDOW_TEST.  Returns :QUIT to end."
  (let* ((words (split-ascii-whitespace step))
         (name (first words))
         (mods (logior (if (member "ctrl" words :test #'string=) #x40 0)
                       (if (member "alt" words :test #'string=) #x100 0)
                       (if (member "shift" words :test #'string=) #x1 0)))
         (numbers (mapcar (lambda (s) (parse-integer s :junk-allowed t)) (rest words))))
    (cond
      ((null name) nil)
      ((string= name "mod") (cffi:foreign-funcall "SDL_SetModState" :uint16 mods :void))
      ((string= name "wheel")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x403
                               (cffi:mem-ref e :float 28) (float (- (first numbers)) 1.0)))))
      ((string= name "hwheel")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x403
                               (cffi:mem-ref e :float 24) (float (first numbers) 1.0)))))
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
                                          (cffi:mem-ref e :float 32) (float (second numbers) 1.0))))))
           (unless (string= name "up") (press #x401))
           (unless (string= name "down") (press #x402)))))
      ((string= name "move")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x400
                               (cffi:mem-ref e :float 28) (float (first numbers) 1.0)
                               (cffi:mem-ref e :float 32) (float (second numbers) 1.0)))))
      ((string= name "key")
       (let* ((key (second words))
              (sym (cond ((string= key "left") #x40000050) ((string= key "right") #x4000004F)
                         ((string= key "down") #x40000051) ((string= key "up") #x40000052)
                         ((string= key "pagedown") #x4000004E) ((string= key "end") #x4000004D)
                         ((string= key "home") #x4000004A) ((string= key "return") 13)
                         (t (char-code (char key 0))))))
         (push-sdl-event (lambda (e)
                           (setf (cffi:mem-ref e :uint32 0) #x300
                                 (cffi:mem-ref e :uint8 36) 1
                                 (cffi:mem-ref e :uint32 28) sym
                                 (cffi:mem-ref e :uint16 32) mods)))))
      ((string= name "text")
       (let ((text (subseq step (min (length step) (+ (search "text" step) 5)))))
         (cffi:with-foreign-string (p text :encoding :utf-8)
           (let ((buffer (cffi:foreign-funcall "SDL_strdup" :pointer p :pointer)))
             (push buffer *test-text-buffers*)
             (push-sdl-event (lambda (e)
                               (setf (cffi:mem-ref e :uint32 0) #x303
                                     (cffi:mem-ref e :pointer 24) buffer)))))))
      ((string= name "wait") (sleep (/ (or (first numbers) 100) 1000)))
      ((string= name "shot") (save-window-surface window (second words))
       (format t "shot ~A~%" (second words)))
      ((string= name "close")
       (let ((id (cffi:foreign-funcall "SDL_GetWindowID" :pointer window :uint32)))
         (push-sdl-event (lambda (e)
                           (setf (cffi:mem-ref e :uint32 0) #x210
                                 (cffi:mem-ref e :uint32 16) id)))))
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

(defun run-window (handler &key (title "Clairn") (width 1280) (height 800) confirm-close)
  "Open a window and call HANDLER with each event and the canvas to draw
on: (funcall handler event canvas).  The first event is (:init), before
the window is shown (the handler can set its size and icon).  When HANDLER
returns true the canvas is shown; when it returns :QUIT the window closes.
When the user asks the window to close (the close button of its frame, or
the system asks the program to end), it closes, or with CONFIRM-CLOSE true
HANDLER gets (:close-requested) and closes it by returning :QUIT.  Returns
when the window is closed."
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
  (when (zerop (cffi:foreign-funcall "SDL_Init" :uint32 #x20 :uint8))
    (error "SDL_Init failed: ~A" (cffi:foreign-funcall "SDL_GetError" :string)))
  (utf-8-locale-for-x11)
  (let* ((window (cffi:with-foreign-string (p title :encoding :utf-8)
                   (cffi:foreign-funcall "SDL_CreateWindow" :pointer p
                                         :int width :int height
                                         :uint64 #x28                     ; resizable, hidden
                                         :pointer)))
         (canvas (make-canvas width height))
         ;; drawing with the GPU (CLAIRN_GPU=1): the canvas records, the
         ;; last frame recorded is drawn on the window
         (gpu (and (not (cffi:null-pointer-p window)) (gpu-window-p)
                   (progn (make-gpu window) t)))
         (shown nil)
         (*gpu-shown* nil)
         (*window* window)
         (*tick-at* nil)
         (*test-text-buffers* nil)
         ;; another thread wakes the loop with a user event
         (*wake-window* (lambda ()
                          (push-sdl-event (lambda (e) (setf (cffi:mem-ref e :uint32 0) #x8000)))))
         (hand (cffi:foreign-funcall "SDL_CreateSystemCursor" :int 11 :pointer))
         (arrow (cffi:foreign-funcall "SDL_CreateSystemCursor" :int 0 :pointer))
         (test-steps (let ((script (getenv "CLAIRN_WINDOW_TEST")))
                       (and script (append (split-string script #\;) (list "quit"))))))
    (when (cffi:null-pointer-p window)
      (error "SDL_CreateWindow failed: ~A" (cffi:foreign-funcall "SDL_GetError" :string)))
    (cffi:foreign-funcall "SDL_StartTextInput" :pointer window :uint8)
    (unwind-protect
         (cffi:with-foreign-object (event :uint8 +sdl-event-size+)
           (labels ((present ()
                      (if gpu
                          (when shown
                            (gpu-present-recording window shown (canvas-width canvas)
                                                   (canvas-height canvas)))
                          (present-canvas window canvas)))
                    (dispatch (lisp-event)
                      (when gpu (canvas-start-recording canvas))
                      (let ((result (funcall handler lisp-event canvas))
                            (recording (and gpu (canvas-stop-recording canvas))))
                        (cond ((eq result :quit) (return-from run-window nil))
                              (result
                               (when gpu
                                 (setf shown recording
                                       *gpu-shown* (list recording (canvas-width canvas)
                                                         (canvas-height canvas))))
                               (present))))))
             (dispatch '(:init))
             ;; (centred, at the size the handler may have given it)
             (cffi:foreign-funcall "SDL_SetWindowPosition" :pointer window
                                   :int #x2FFF0000 :int #x2FFF0000 :uint8)
             (cffi:foreign-funcall "SDL_ShowWindow" :pointer window :uint8)
             (present)
             (loop
               (when (and test-steps
                          (zerop (cffi:foreign-funcall "SDL_PollEvent" :pointer (cffi:null-pointer)
                                                                       :uint8)))
                 ;; the queue is empty: the next step of the test
                 (when (eq (run-test-step (pop test-steps) window) :quit)
                   (return)))
               ;; a tick is due: what was posted by other threads, or a timer
               (when (or (and *tick-at* (>= (get-internal-real-time) *tick-at*))
                         *posted*)
                 (setf *tick-at* nil)
                 (dispatch '(:tick)))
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
                 (let ((type (cffi:mem-ref event :uint32 0)))
                   (case type
                     ((#x100 #x210)          ; SDL_EVENT_QUIT, SDL_EVENT_WINDOW_CLOSE_REQUESTED
                      (if confirm-close
                          (dispatch '(:close-requested))
                          (return)))
                     (#x204 (present))                     ; SDL_EVENT_WINDOW_EXPOSED
                     (#x206                                 ; SDL_EVENT_WINDOW_RESIZED
                      (let ((w (cffi:mem-ref event :int32 20))
                            (h (cffi:mem-ref event :int32 24)))
                        (unless (and (= w (canvas-width canvas)) (= h (canvas-height canvas)))
                          (setf canvas (make-canvas w h))
                          (dispatch (list :resize w h)))))
                     (#x300                                ; SDL_EVENT_KEY_DOWN
                      (let* ((sym (cffi:mem-ref event :uint32 28))
                             (mod (cffi:mem-ref event :uint16 32))
                             (name (sdl-key-name sym)))
                        (when (and name (or (not (ctrl-only-key-p name)) (logtest mod #x00C0)))
                          (dispatch (list :key name (logtest mod #x00C0) (logtest mod #x0300)
                                          (logtest mod #x0003))))))
                     (#x303                                ; SDL_EVENT_TEXT_INPUT
                      (let ((text (cffi:foreign-string-to-lisp (cffi:mem-ref event :pointer 24)
                                                               :encoding :utf-8)))
                        (when (plusp (length text))
                          (dispatch (list :text text)))))
                     (#x400                                ; SDL_EVENT_MOUSE_MOTION
                      (dispatch (list* :mouse-move (floor (cffi:mem-ref event :float 28))
                                       (floor (cffi:mem-ref event :float 32))
                                       (sdl-modifiers))))
                     (#x401                                ; SDL_EVENT_MOUSE_BUTTON_DOWN
                      (let ((button (cffi:mem-ref event :uint8 24)))
                        (dispatch (list* :mouse-down (floor (cffi:mem-ref event :float 28))
                                         (floor (cffi:mem-ref event :float 32))
                                         ;; SDL: 1 left, 2 middle, 3 right, 4 back, 5 forward
                                         button
                                         ;; the click count
                                         (max 1 (cffi:mem-ref event :uint8 26))
                                         (sdl-modifiers)))))
                     (#x402                                ; SDL_EVENT_MOUSE_BUTTON_UP
                      (dispatch (list* :mouse-up (floor (cffi:mem-ref event :float 28))
                                       (floor (cffi:mem-ref event :float 32))
                                       (cffi:mem-ref event :uint8 24)
                                       (sdl-modifiers))))
                     (#x403                                ; SDL_EVENT_MOUSE_WHEEL
                      (let ((dx (cffi:mem-ref event :float 24))
                            (dy (cffi:mem-ref event :float 28)))
                        ;; with shift held, the wheel scrolls across
                        (when (and (zerop dx)
                                   (logtest (cffi:foreign-funcall "SDL_GetModState" :uint16)
                                            #x0003))
                          (setf dx (- dy) dy 0))
                        ;; (with Ctrl it zooms)
                        (dispatch (list :wheel (round (* 100 dx)) (round (* -100 dy))
                                        (logtest (cffi:foreign-funcall "SDL_GetModState" :uint16)
                                                 #x00C0)))))))))))
      (cffi:foreign-funcall "SDL_StopTextInput" :pointer window :uint8)
      (cffi:foreign-funcall "SDL_DestroyCursor" :pointer hand :void)
      (cffi:foreign-funcall "SDL_DestroyCursor" :pointer arrow :void)
      (cffi:foreign-funcall "SDL_DestroyWindow" :pointer window :void)
      (cffi:foreign-funcall "SDL_Quit" :void)
      (dolist (p *test-text-buffers*) (cffi:foreign-funcall "SDL_free" :pointer p :void)))))
