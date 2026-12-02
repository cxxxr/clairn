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
    (cffi:foreign-funcall "SDL_SetWindowTitle" :pointer *window* :string title :uint8)))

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
;;;   | key NAME [ctrl|alt|shift] | text STRING | mod [ctrl|alt|shift] | wait MS | shot FILE | quit
;;; "shot" writes what is on the window's surface to a PNG file.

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
      ((string= name "quit") :quit))))

(defun run-window (handler &key (title "Clairn") (width 1280) (height 800))
  "Open a window and call HANDLER with each event and the canvas to draw
on: (funcall handler event canvas).  The first event is (:init).  When
HANDLER returns true the canvas is shown; when it returns :QUIT the window
closes.  Returns when the window is closed."
  (ensure-sdl-image)
  ;; (when SDL looks for a renderer, Mesa's Vulkan driver writes at its
  ;; level "info" that it cannot present where the X server has no DRI3:
  ;; Xvfb, X over the network; only its warnings and errors are written,
  ;; unless MESA_LOG_LEVEL is given)
  (unless (getenv "MESA_LOG_LEVEL")
    (cffi:foreign-funcall "setenv" :string "MESA_LOG_LEVEL" :string "warning" :int 0 :int))
  (when (zerop (cffi:foreign-funcall "SDL_Init" :uint32 #x20 :uint8))
    (error "SDL_Init failed: ~A" (cffi:foreign-funcall "SDL_GetError" :string)))
  (let* ((window (cffi:foreign-funcall "SDL_CreateWindow" :string title
                                       :int width :int height
                                       :uint64 #x20                       ; resizable
                                       :pointer))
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
    (cffi:foreign-funcall "SDL_SetWindowPosition" :pointer window :int #x2FFF0000 :int #x2FFF0000 :uint8)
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
                     (#x100 (return))                      ; SDL_EVENT_QUIT
                     (#x204 (present))                     ; SDL_EVENT_WINDOW_EXPOSED
                     (#x206                                 ; SDL_EVENT_WINDOW_RESIZED
                      (let ((w (cffi:mem-ref event :int32 20))
                            (h (cffi:mem-ref event :int32 24)))
                        (unless (and (= w (canvas-width canvas)) (= h (canvas-height canvas)))
                          (setf canvas (make-canvas w h))
                          (dispatch (list :resize w h)))))
                     (#x210 (return))                      ; SDL_EVENT_WINDOW_CLOSE_REQUESTED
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
