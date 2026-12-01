;;;; The window on SBCL: SDL2.  The canvas is copied to the window's surface.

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
    (cffi:foreign-funcall "SDL_SetWindowTitle" :pointer *window* :string title :void)))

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
      (cffi:foreign-funcall "SDL_SetClipboardText" :pointer p :int)))
  text)

(defun sdl-modifiers ()
  "The modifier keys held now: (ctrl shift alt meta)."
  (let ((mod (cffi:foreign-funcall "SDL_GetModState" :int)))
    (list (logtest mod #x00C0) (logtest mod #x0003) (logtest mod #x0300) (logtest mod #x0C00))))

(defun present-canvas (window canvas)
  "Copy CANVAS to the surface of WINDOW and show it."
  (let ((surface (cffi:foreign-funcall "SDL_GetWindowSurface" :pointer window :pointer)))
    (unless (cffi:null-pointer-p surface)
      (let* ((w (cffi:mem-ref surface :int 16))
             (h (cffi:mem-ref surface :int 20))
             (pitch (cffi:mem-ref surface :int 24))
             (pixels (cffi:mem-ref surface :pointer 32))
             (cw (canvas-width canvas))
             (rows (min h (canvas-height canvas)))
             (bytes (* 4 (min w cw)))
             (source (canvas-pixels canvas)))
        (cffi:foreign-funcall "SDL_LockSurface" :pointer surface :int)
        (cffi:with-pointer-to-vector-data (base source)
          (dotimes (y rows)
            (cffi:foreign-funcall "memcpy"
                                  :pointer (cffi:inc-pointer pixels (* y pitch))
                                  :pointer (cffi:inc-pointer base (* 4 y cw))
                                  :unsigned-long bytes :pointer)))
        (cffi:foreign-funcall "SDL_UnlockSurface" :pointer surface :void)
        (cffi:foreign-funcall "SDL_UpdateWindowSurface" :pointer window :int)))))

;;; For tests: CLAIRN_WINDOW_TEST holds steps separated by ";" that are fed
;;; to the window as real SDL events (so the event decoding is tested too):
;;;   wheel N (notches down) | hwheel N (notches right) | click X Y
;;;   | key NAME [ctrl|alt|shift] | wait MS | shot FILE | quit
;;; "shot" writes what is on the window's surface to a PNG file.

(defun push-sdl-event (fill)
  (cffi:with-foreign-object (event :uint8 64)
    (dotimes (i 64) (setf (cffi:mem-aref event :uint8 i) 0))
    (funcall fill event)
    (cffi:foreign-funcall "SDL_PushEvent" :pointer event :int)))

(defun save-window-surface (window path)
  (let ((surface (cffi:foreign-funcall "SDL_GetWindowSurface" :pointer window :pointer)))
    (unless (cffi:null-pointer-p surface)
      (let* ((w (cffi:mem-ref surface :int 16))
             (h (cffi:mem-ref surface :int 20))
             (pitch (cffi:mem-ref surface :int 24))
             (pixels (cffi:mem-ref surface :pointer 32))
             (canvas (make-canvas w h))
             (target (canvas-pixels canvas)))
        (dotimes (y h)
          (dotimes (x w)
            (setf (aref target (+ (* y w) x))
                  (logand #xFFFFFF (cffi:mem-ref pixels :uint32 (+ (* y pitch) (* 4 x)))))))
        (canvas-save-png canvas path)))))

(defun run-test-step (step window)
  "Do one step of CLAIRN_WINDOW_TEST.  Returns :QUIT to end."
  (let* ((words (split-ascii-whitespace step))
         (name (first words))
         (numbers (mapcar (lambda (s) (parse-integer s :junk-allowed t)) (rest words))))
    (cond
      ((null name) nil)
      ((string= name "wheel")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x403
                               (cffi:mem-ref e :int32 20) (- (first numbers))))))
      ((string= name "hwheel")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x403
                               (cffi:mem-ref e :int32 16) (first numbers)))))
      ((member name '("click" "down" "up") :test #'string=)
       ;; click X Y | down X Y [right|middle] | up X Y [right|middle]
       (let ((button (cond ((member "right" words :test #'string=) 3)
                           ((member "middle" words :test #'string=) 2)
                           (t 1))))
         (flet ((press (type)
                  (push-sdl-event (lambda (e)
                                    (setf (cffi:mem-ref e :uint32 0) type
                                          (cffi:mem-ref e :uint8 16) button
                                          (cffi:mem-ref e :uint8 17) (if (= type #x401) 1 0)
                                          (cffi:mem-ref e :uint8 18) 1
                                          (cffi:mem-ref e :int32 20) (first numbers)
                                          (cffi:mem-ref e :int32 24) (second numbers))))))
           (unless (string= name "up") (press #x401))
           (unless (string= name "down") (press #x402)))))
      ((string= name "move")
       (push-sdl-event (lambda (e)
                         (setf (cffi:mem-ref e :uint32 0) #x400
                               (cffi:mem-ref e :int32 20) (first numbers)
                               (cffi:mem-ref e :int32 24) (second numbers)))))
      ((string= name "key")
       (let* ((key (second words))
              (sym (cond ((string= key "left") #x40000050) ((string= key "right") #x4000004F)
                         ((string= key "down") #x40000051) ((string= key "up") #x40000052)
                         ((string= key "pagedown") #x4000004E) ((string= key "end") #x4000004D)
                         ((string= key "home") #x4000004A) ((string= key "return") 13)
                         (t (char-code (char key 0)))))
              (mods (logior (if (member "ctrl" words :test #'string=) #x40 0)
                            (if (member "alt" words :test #'string=) #x100 0)
                            (if (member "shift" words :test #'string=) #x1 0))))
         (push-sdl-event (lambda (e)
                           (setf (cffi:mem-ref e :uint32 0) #x300
                                 (cffi:mem-ref e :uint8 12) 1
                                 (cffi:mem-ref e :int32 20) sym
                                 (cffi:mem-ref e :uint16 24) mods)))))
      ((string= name "text")
       ;; text STRING: what typing STRING gives (SDL_TEXTINPUT; up to 31 octets)
       (let ((text (subseq step (min (length step) (+ (search "text" step) 5)))))
         (push-sdl-event (lambda (e)
                           (setf (cffi:mem-ref e :uint32 0) #x303)
                           (cffi:lisp-string-to-foreign text (cffi:inc-pointer e 12) 32
                                                        :encoding :utf-8)))))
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
  (unless (zerop (cffi:foreign-funcall "SDL_Init" :uint32 #x20 :int))
    (error "SDL_Init failed: ~A" (cffi:foreign-funcall "SDL_GetError" :string)))
  (let* ((window (cffi:foreign-funcall "SDL_CreateWindow" :string title
                                       :int #x2FFF0000 :int #x2FFF0000   ; centered
                                       :int width :int height
                                       :uint32 #x20                       ; resizable
                                       :pointer))
         (canvas (make-canvas width height))
         (*window* window)
         (*tick-at* nil)
         ;; another thread wakes the loop with a user event
         (*wake-window* (lambda ()
                          (push-sdl-event (lambda (e) (setf (cffi:mem-ref e :uint32 0) #x8000)))))
         (hand (cffi:foreign-funcall "SDL_CreateSystemCursor" :int 11 :pointer))
         (arrow (cffi:foreign-funcall "SDL_CreateSystemCursor" :int 0 :pointer))
         (pointer-over-link nil)
         (test-steps (let ((script (getenv "CLAIRN_WINDOW_TEST")))
                       (and script (append (split-string script #\;) (list "quit"))))))
    (declare (ignorable hand arrow pointer-over-link))
    (when (cffi:null-pointer-p window)
      (error "SDL_CreateWindow failed: ~A" (cffi:foreign-funcall "SDL_GetError" :string)))
    (cffi:foreign-funcall "SDL_StartTextInput" :void)
    (unwind-protect
         (cffi:with-foreign-object (event :uint8 64)
           (flet ((dispatch (lisp-event)
                    (let ((result (funcall handler lisp-event canvas)))
                      (cond ((eq result :quit) (return-from run-window nil))
                            (result (present-canvas window canvas))))))
             (dispatch '(:init))
             (loop
               (when (and test-steps
                          (zerop (cffi:foreign-funcall "SDL_PollEvent" :pointer (cffi:null-pointer)
                                                                       :int)))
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
                     (#x100 (return))                      ; SDL_QUIT
                     (#x200                                ; SDL_WINDOWEVENT
                      (let ((kind (cffi:mem-ref event :uint8 12)))
                        (case kind
                          ((5 6)                           ; resized, size changed
                           (let ((w (cffi:mem-ref event :int32 16))
                                 (h (cffi:mem-ref event :int32 20)))
                             (unless (and (= w (canvas-width canvas))
                                          (= h (canvas-height canvas)))
                               (setf canvas (make-canvas w h))
                               (dispatch (list :resize w h)))))
                          (3 (present-canvas window canvas))   ; exposed
                          (14 (return)))))                 ; close
                     (#x300                                ; SDL_KEYDOWN
                      (let* ((sym (cffi:mem-ref event :int32 20))
                             (mod (cffi:mem-ref event :uint16 24))
                             (name (sdl-key-name sym)))
                        (when (and name (or (not (ctrl-only-key-p name)) (logtest mod #x00C0)))
                          (dispatch (list :key name (logtest mod #x00C0) (logtest mod #x0300)
                                          (logtest mod #x0003))))))
                     (#x303                                ; SDL_TEXTINPUT
                      (let ((text (cffi:foreign-string-to-lisp (cffi:inc-pointer event 12)
                                                               :encoding :utf-8)))
                        (when (plusp (length text))
                          (dispatch (list :text text)))))
                     (#x400                                ; SDL_MOUSEMOTION
                      (dispatch (list* :mouse-move (cffi:mem-ref event :int32 20)
                                       (cffi:mem-ref event :int32 24)
                                       (sdl-modifiers))))
                     (#x401                                ; SDL_MOUSEBUTTONDOWN
                      (let ((button (cffi:mem-ref event :uint8 16)))
                        (dispatch (list* :mouse-down (cffi:mem-ref event :int32 20)
                                         (cffi:mem-ref event :int32 24)
                                         ;; SDL: 1 left, 2 middle, 3 right, 4 back, 5 forward
                                         button
                                         ;; the click count
                                         (max 1 (cffi:mem-ref event :uint8 18))
                                         (sdl-modifiers)))))
                     (#x402                                ; SDL_MOUSEBUTTONUP
                      (dispatch (list* :mouse-up (cffi:mem-ref event :int32 20)
                                       (cffi:mem-ref event :int32 24)
                                       (cffi:mem-ref event :uint8 16)
                                       (sdl-modifiers))))
                     (#x403                                ; SDL_MOUSEWHEEL
                      (let ((dx (cffi:mem-ref event :int32 16))
                            (dy (cffi:mem-ref event :int32 20)))
                        ;; with shift held, the wheel scrolls across
                        (when (and (zerop dx)
                                   (logtest (cffi:foreign-funcall "SDL_GetModState" :int)
                                            #x0003))
                          (setf dx (- dy) dy 0))
                        ;; (with Ctrl it zooms)
                        (dispatch (list :wheel (* 100 dx) (* -100 dy)
                                        (logtest (cffi:foreign-funcall "SDL_GetModState" :int)
                                                 #x00C0)))))))))))
      (cffi:foreign-funcall "SDL_DestroyWindow" :pointer window :void)
      (cffi:foreign-funcall "SDL_Quit" :void))))
