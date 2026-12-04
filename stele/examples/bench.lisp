;;;; Measures the frames of the subject (editor.lisp) without a window
;;;; (docs/gui-engine.md 8): each operation is done several times as the
;;;; window would send its events, and the time of each stage of its frames
;;;; is printed (the median and the slowest of the frames that changed the
;;;; page).
;;;;
;;;;   scripts/ui-build --main '(stele/bench:run)' build/editor-bench "" \
;;;;     stele/examples/editor.css stele/examples/editor.lisp \
;;;;     stele/examples/bench.lisp && build/editor-bench

(defpackage :stele/bench
  (:use :cl)
  (:import-from :stele/window
                #:*installed-application* #:application-event #:application-browser
                #:application-flush #:frame-total #:frame-stages #:frame-app)
  (:export #:run))

(in-package :stele/bench)

(defvar *frames* '())
(defvar *canvas* nil "The canvas the frames are drawn on, as in a window.")

(defvar *gpu* (clairn.platform:gpu-window-p)
  "True when the frames are drawn with the GPU, as the window does with
CLAIRN_GPU=1: the canvas records, and the recording is drawn on a texture
(the stage :gpu of the frame is the work until the commands are submitted,
:gpu-wait the time then waited until the GPU has drawn them).")

(defvar *repeat*
  (let ((text (clairn.platform:getenv "CLAIRN_BENCH_REPEAT")))
    (or (and text (parse-integer text :junk-allowed t)) 1))
  "How many times the frames measured once are measured (their median).")

(defvar *print-frames* (clairn.platform:getenv "CLAIRN_BENCH_FRAMES")
  "When true, the time of each frame measured is printed.")

(defun send (event)
  "EVENT as the window sends it; its frame is kept when it changed the page."
  (when *gpu* (clairn.platform:canvas-start-recording *canvas*))
  (multiple-value-bind (changed frame) (application-event *installed-application* event *canvas*)
    (let ((recording (and *gpu* (clairn.platform:canvas-stop-recording *canvas*))))
      (when (and changed recording)
        (let ((start (clairn.stages:now-ms))
              (fence (clairn.platform:gpu-submit-offscreen
                      recording (clairn.platform:canvas-width *canvas*)
                      (clairn.platform:canvas-height *canvas*)))
              (submitted (clairn.stages:now-ms)))
          (clairn.platform:gpu-wait-fence fence)
          (let ((gpu (- submitted start))
                (wait (- (clairn.stages:now-ms) submitted)))
            (setf (frame-stages frame) (list* :gpu gpu :gpu-wait wait (frame-stages frame)))
            (incf (frame-total frame) (+ gpu wait))))))
    (when changed (push frame *frames*))
    changed))

(defun element (selector)
  (first (clairn.css:query-selector-all
          (clairn.browser:browser-document (application-browser *installed-application*))
          selector)))

(defun center (selector)
  (clairn/browser/window::element-center (application-browser *installed-application*) (element selector)))

(defun note (format &rest arguments)
  (format t "~&  ; ~?~%" format arguments)
  (finish-output))

(defun describe-node (node)
  (if (clairn.dom:element-p node)
      (format nil "<~A class=~S>" (clairn.dom:element-local-name node)
              (clairn.dom:get-attribute node "class"))
      (princ-to-string node)))

(defun focused ()
  (describe-node (clairn.script:focused-element
                  (clairn.browser:browser-window-of-page (application-browser *installed-application*)))))

(defun median (values)
  (let ((sorted (sort (copy-list values) #'<)))
    (if sorted (nth (floor (length sorted) 2) sorted) 0d0)))

(defun report (name frames)
  (flet ((column (key) (median (mapcar (lambda (f) (getf (frame-stages f) key 0d0)) frames))))
    (format t "~&~24A ~3D frames  median ~7,2F ms  max ~7,2F ms  | app ~6,2F style ~6,2F layout ~6,2F paint ~6,2F render ~6,2F~@[ gpu ~6,2F~]~@[ gpu-wait ~6,2F~]~%"
            name (length frames)
            (median (mapcar #'frame-total frames))
            (reduce #'max (mapcar #'frame-total frames) :initial-value 0d0)
            (median (mapcar #'frame-app frames))
            (column :style) (column :layout) (column :paint) (column :render)
            (and *gpu* (column :gpu)) (and *gpu* (column :gpu-wait)))
    ;; (CLAIRN_BENCH_FRAMES=1: the time of each frame, in order)
    (when *print-frames*
      (format t "~&  ; frames:~{ ~,1F~}~%" (reverse (mapcar #'frame-total frames))))
    ;; (and what the slowest one did)
    (let ((slowest (first (sort (copy-list frames) #'> :key #'frame-total))))
      (when (and slowest (cdr frames))
        (format t "~&  ; slowest: app ~,2F~{ ~(~A~) ~,2F~}~%"
                (frame-app slowest)
                (loop for (key value) on (frame-stages slowest) by #'cddr
                      when (> value 0.5) append (list key value)))))
    (finish-output)))

(defvar *trace* (clairn.platform:getenv "CLAIRN_TRACE_PARTIAL")
  "When true, where each frame starts is written to *ERROR-OUTPUT* (with
what the browser writes there).")

(defun idle ()
  "What the window does while it waits for the next event (run-window):
collect garbage when enough was allocated, out of the frames."
  (clairn.platform:collect-garbage-when-idle))

(defmacro measure ((name &key (times 10)) &body body)
  "Do BODY TIMES times, each time an action of the user, the window waiting
for the next one after it."
  `(let ((*frames* '()))
     (dotimes (i ,times)
       (when *trace* (format *error-output* "~&; -- ~A ~D~%" ,name i))
       ,@body
       (idle))
     (report ,name *frames*)))

(defun run ()
  (let* ((application *installed-application*)
         (canvas (clairn.platform:make-canvas 1280 800))
         (*canvas* canvas)
         (start (clairn.stages:now-ms)))
    (clairn.browser:browser-resize (application-browser application) 1280 800)
    (application-flush application)
    (clairn.browser:browser-draw (application-browser application) canvas)
    (format t "~&first frame: ~,1F ms (~D lines, ~D folders)~%"
            (- (clairn.stages:now-ms) start)
            (length stele/editor-example:*lines*) (length stele/editor-example:*folders*))
    ;; (the native body gets the keys once pressed: editor.lisp)
    (when stele/editor-example::*native-body*
      (multiple-value-bind (x y) (center ".body")
        (send (list :mouse-down x y 1))
        (send (list :mouse-up x y 1))))
    ;; (a key, then its text, as the window sends them)
    (measure ("type in the body")
      (send '(:key :x))
      (send '(:text "x")))
    (note "focus: ~A, line 1: ~S" (focused) (stele/editor-example:line-text (svref stele/editor-example:*lines* 0)))
    ;; (typing while a search goes over the lines on another thread: the
    ;; frames are not to wait for it)
    (let ((start (clairn.stages:now-ms)))
      (stele/editor-example:search-body "line 9")
      (measure ("type while searching")
        (send '(:key :x))
        (send '(:text "x"))
        (send '(:tick)))
      (note "search after the frames: ~S" stele/editor-example:*search*)
      (loop while (eq stele/editor-example:*search* :running)
            do (send '(:tick)))
      (note "search: ~S lines, ~,1F ms in all" stele/editor-example:*search*
            (- (clairn.stages:now-ms) start)))
    ;; (CLAIRN_BENCH_REPEAT: opened that many times, closed between them)
    (measure ("open the palette" :times *repeat*)
      (send '(:key :p t nil nil))
      (when (< i (1- *repeat*))
        (let ((*frames* '()))
          (send '(:key :escape))
          ;; (the keys go to the body again once pressed)
          (multiple-value-bind (x y) (center ".body")
            (send (list :mouse-down x y 1))
            (send (list :mouse-up x y 1))))))
    (note "palette open: ~A, focus: ~A, ~D rows" stele/editor-example:*palette-open* (focused)
          (length (clairn.css:query-selector-all
                   (clairn.browser:browser-document (application-browser *installed-application*))
                   ".command")))
    ;; (the wheel scrolls the list smoothly over the frames of the next
    ;; 200 ms or so, a frame every 16 ms as in a window; each one fires a
    ;; scroll event, which puts the rows now in view)
    (multiple-value-bind (x y) (center ".commands")
      (send (list :mouse-move x y))
      (measure ("scroll the palette" :times 5)
        (send '(:wheel 0 200))
        (let ((start (clairn.stages:now-ms)))
          (loop for frame-start = (clairn.stages:now-ms)
                while (< (- frame-start start) 300)
                do (send '(:tick))
                   (idle)
                   (let ((left (- 16 (- (clairn.stages:now-ms) frame-start))))
                     (when (plusp left) (sleep (/ left 1000)))))))
      (note "palette scrolled to ~,0F px, rows ~S .. ~S"
            (nth-value 1 (clairn.layout:box-scroll-offset
                          (clairn.dom:element-box (element ".commands"))))
            (clairn.dom:text-content (element ".command"))
            (let ((rows (clairn.css:query-selector-all
                         (clairn.browser:browser-document (application-browser *installed-application*))
                         ".command")))
              (clairn.dom:text-content (first (last rows))))))
    (measure ("type in the palette" :times 4)
      (send (list :text (string (char "save" i)))))
    (note "palette text: ~S, ~D matches" stele/editor-example:*palette-text*
          (length (stele/editor-example:palette-matches)))
    (send '(:key :escape))
    (note "palette open after Escape: ~A, focus: ~A" stele/editor-example:*palette-open* (focused))
    (multiple-value-bind (x y) (center ".body")
      (send (list :mouse-move x y))
      (measure ("scroll the body")
        (send '(:wheel 0 100)))
      ;; (a press, then a drag over ten lines)
      (let ((x0 (- x 300)) (y0 (- y 150)))
        (send (list :mouse-down x0 y0 1))
        (measure ("select by dragging")
          (send (list :mouse-move (+ x0 (* 23 i)) (+ y0 (* 20 i)))))
        (send (list :mouse-up (+ x0 230) (+ y0 200) 1))
        (when stele/editor-example::*native-body*
          (note "selection: ~S" (stele/editor-example::body-view-selection
                                 stele/editor-example::*body-view*))))
      ;; (a click, a press and its release, at the center of the body and
      ;; 40 px below it in turn: no double click)
      (measure ("click in the body")
        (let ((y (+ y (* 40 (mod i 2)))))
          (send (list :mouse-down x y 1))
          (send (list :mouse-up x y 1)))))
    ;; (the first folder, opened and closed: a folder further down would be
    ;; below the part of the tree that is shown once one is open)
    (measure ("open/close a folder" :times 6)
      (multiple-value-bind (x y) (center ".folder:nth-child(1) > .folder-name")
        (when (zerop i)
          (note "click at ~A, ~A: ~A" x y
                (describe-node (clairn/browser/window::node-at (application-browser *installed-application*) x y))))
        (send (list :mouse-down x y 1))
        (send (list :mouse-up x y 1))))
    (note "open folders: ~D" (count-if #'stele/editor-example:folder-open stele/editor-example:*folders*))))
