;;;; The frames of the editor of ui-backend/examples/editor.lisp (with
;;;; editor.css) on SBCL, without clysm: the same DOM is built here in Lisp
;;;; (a body of 10,000 lines, 50 folders, a palette of 2,000 commands) and
;;;; each operation is one frame (the change, then settling and drawing),
;;;; whose stages are printed (ms, the median of the runs).
;;;;
;;;;   sbcl --dynamic-space-size 4096 --non-interactive --load scripts/sbcl-load.lisp \
;;;;     --eval '(ql:quickload "clairn" :silent t)' --load scripts/bench-editor-frames.lisp \
;;;;     --eval '(clairn-bench/editor:run)'
;;;;
;;;; (run :check t) also compares, after each frame, the styles and the
;;;; rectangles of all elements with those of styling and laying out all of
;;;; the page again.  CLAIRN_VERIFY_PARTIAL=1 and CLAIRN_VERIFY_PAINT=1 check
;;;; the partial layouts and the reused display items.
;;;;
;;;; With CLAIRN_BENCH_CV=H the items of the palette have content-visibility:
;;;; auto and contain-intrinsic-size: auto Hpx (H: the height of their
;;;; contents, 19.5: the height of an item printed after the frames, less
;;;; its padding): only those near the view are laid out.
;;;;
;;;; With CLAIRN_GPU=1 (and a GPU device: SDL_VIDEO_DRIVER=offscreen without
;;;; a window system) the canvas records and the GPU draws the recording:
;;;; gpu is the time until it is sent (the quads made and uploaded), gpu-wait
;;;; the time the GPU takes after.

(defpackage :clairn-bench/editor
  (:use :cl)
  (:export #:run #:make-editor #:frame))

(in-package :clairn-bench/editor)

(defparameter *ui-css-path* (merge-pathnames "src/clysm/ui/ui.css" (user-homedir-pathname)))

(defun file-text (path)
  (with-open-file (in path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
    (if in
        (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
          (read-sequence octets in)
          (clairn.encoding:decode-utf8 octets))
        "")))

(defparameter *here* (directory-namestring (or *load-truename* *default-pathname-defaults*)))

(defun sheets ()
  (list (file-text *ui-css-path*)
        "html, body { margin: 0; height: 100%; }
body { background: var(--ui-bg); color: var(--ui-fg); font: var(--ui-font); }"
        (file-text (merge-pathnames "../ui-backend/examples/editor.css" *here*))
        (let ((height (clairn.platform:getenv "CLAIRN_BENCH_CV")))
          (if (and height (plusp (length height)))
              (format nil ".command { content-visibility: auto; contain-intrinsic-size: auto ~Apx }"
                      height)
              ""))))

(defparameter *commands*
  (let ((verbs '("open" "close" "save" "find" "replace" "go to" "toggle" "split" "join"
                 "format" "rename" "delete" "copy" "move" "select" "fold" "unfold" "run"
                 "debug" "show"))
        (things '("file" "buffer" "line" "symbol" "definition" "reference" "panel" "tab"
                  "window" "project" "terminal" "selection" "word" "paragraph" "comment"
                  "outline" "diagnostics" "history" "bookmark" "workspace")))
    (let ((commands '()))
      (dolist (verb verbs)
        (dolist (thing things)
          (dotimes (k 5)
            (push (format nil "~A ~A~[~:; ~:*~D~]" verb thing k) commands))))
      (nreverse commands))))

(defvar *browser*)
(defvar *document*)

(defun el (tag class &rest children)
  (let ((element (clairn.dom:make-element *document* tag)))
    (when class (clairn.dom:set-attribute element "class" class))
    (dolist (child children element)
      (clairn.dom:append-child element (if (stringp child)
                                           (clairn.dom:make-text *document* child)
                                           child)))))

(defun line-text (i)
  (format nil "~[(defun f~D (x)~;  (let ((y (* x ~D)))~;    (+ y (length \"line ~D\"))))~:;  ;; ~D~]"
          (mod i 4) i))

(defvar *canvas* nil)

(defvar *gpu* (clairn.platform:gpu-window-p)
  "True with CLAIRN_GPU=1 (and a GPU device): the canvas records, and the
recording is drawn by the GPU on a texture not shown, as the window does.
The frame's stage :gpu is the time of that work (until the commands are
submitted), :gpu-wait the time then waited until the GPU has drawn it.")

(defvar *gpu-times* '())

(defun draw ()
  (unless *canvas* (setf *canvas* (clairn.platform:make-canvas 1280 800)))
  (if *gpu*
      (progn
        (clairn.platform:canvas-start-recording *canvas*)
        (clairn.browser:browser-draw *browser* *canvas*)
        (let* ((recording (clairn.platform:canvas-stop-recording *canvas*))
               (start (clairn.stages:now-ms))
               (fence (clairn.platform:gpu-submit-offscreen recording 1280 800))
               (submitted (clairn.stages:now-ms)))
          (clairn.platform:gpu-wait-fence fence)
          (setf *gpu-times* (list :gpu (- submitted start)
                                  :gpu-wait (- (clairn.stages:now-ms) submitted)))))
      (clairn.browser:browser-draw *browser* *canvas*)))

(defvar *queried* (make-hash-table :test 'equal))

(defun make-editor ()
  (clrhash *queried*)
  (setf *browser* (clairn.browser:make-browser :width 1280 :height 800 :live-animations t
                                                 :partial-redraw t)
        *document* (clairn.browser:make-blank-document))
  (let ((app (el "div" nil)))
    (clairn.dom:set-attribute app "id" "app")
    (clairn.dom:append-child (clairn.dom:document-body *document*) app)
    (clairn.browser:browser-show-document *browser* *document* :app-sheets (sheets))
    (let ((tree (el "nav" "tree"
                    (apply #'el "ul" nil
                           (loop for i below 50
                                 collect (el "li" "folder"
                                             (el "div" "folder-name" (format nil "module-~3,'0D" i)))))))
          (main (el "main" "main"
                    (apply #'el "div" "tabs"
                           (loop for name in '("editor.lisp" "window.lisp" "backend.lisp"
                                               "paint.lisp" "layout.lisp")
                                 for i from 0
                                 collect (el "button" (if (= i 0) "tab current" "tab") name)))
                    (let ((body (apply #'el "div" "body"
                                       (loop for i below 10000
                                             collect (el "div" "line"
                                                         (el "span" "number" (princ-to-string (1+ i)))
                                                         (el "span" "text" (line-text i)))))))
                      (clairn.dom:set-attribute body "tabindex" "0")
                      body))))
      (clairn.dom:append-child app (el "div" "editor" tree main (el "footer" "status" "Ln 1, Col 1"))))
    (clairn.browser:browser-settle *browser*)
    (draw)))

(defun window () (clairn.browser:browser-window-of-page *browser*))


(defun query (selector)
  "The first element matching SELECTOR, which stays the same: kept, as the
framework keeps the elements it made (a query walks the 30,000 elements of
the body before the palette)."
  (or (gethash selector *queried*)
      (setf (gethash selector *queried*) (clairn.css:query-selector *document* selector))))

(defvar *palette* nil "The .palette-back and the .commands of the open palette.")

(defvar *check* nil)
(defvar *mismatches* 0)

(defun page-snapshot ()
  (let ((list '()))
    (clairn.dom:do-descendants (node *document*)
      (when (clairn.dom:element-p node)
        (let ((style (clairn.dom:element-style node)))
          (push (list node (and style (copy-seq style))
                      (multiple-value-list (clairn.layout:element-rect node)))
                list))))
    (nreverse list)))

(defun check-whole (name)
  ;; the canvas, drawn again only where it changed, as drawing all
  (let ((fresh (clairn.platform:make-canvas 1280 800)))
    (clairn.browser::draw-whole *browser* fresh)
    (unless (equalp (clairn.platform:canvas-pixels *canvas*) (clairn.platform:canvas-pixels fresh))
      (incf *mismatches*)
      (format t "~&PIXELS DIFFER after ~A~%" name)))
  (let ((page (clairn.browser:browser-page *browser*))
        (now (page-snapshot)))
    (setf (clairn.browser::page-style-dirty page) t)
    (clairn.browser::note-layout-dirty page)
    (clairn.browser:browser-settle *browser*)
    (let ((whole (page-snapshot)))
      (unless (equalp now whole)
        (incf *mismatches*)
        (format t "~&MISMATCH after ~A~%" name)
        (loop for a in now for b in whole
              for i from 0
              unless (equalp a b)
                do (format t "  ~A ~S~%    ~S~%    ~S~%" (clairn.dom:element-local-name (first a))
                           (clairn.dom:get-attribute (first a) "class")
                           (rest a) (rest b))
                and count t into n
              while (< n 5))))))

(defvar *times* (make-hash-table :test 'equal))

(defun frame (name function)
  "Run FUNCTION as one frame named NAME, counting its stages."
  (clairn.stages:reset-stage-times)
  (setf *gpu-times* '())
  (let ((start (clairn.stages:now-ms))
        (gc sb-ext:*gc-run-time*)
        (consed (sb-ext:get-bytes-consed)))
    (funcall function)
    (clairn.browser:browser-settle *browser*)
    (draw)
    (let ((total (- (clairn.stages:now-ms) start))
          (stages (clairn.stages:stage-times)))
      (push (list* :total total
                   ;; (SBCL: the time of the collections in it, and the MB allocated)
                   :gc (/ (* 1000d0 (- sb-ext:*gc-run-time* gc)) internal-time-units-per-second)
                   :mb (/ (- (sb-ext:get-bytes-consed) consed) 1d6)
                   (append *gpu-times* stages))
            (gethash name *times*))))
  (when *check* (check-whole name)))

(defun open-palette ()
  (let* ((input (el "input" "palette-input"))
         (list (apply #'el "ul" "commands"
                      (mapcar (lambda (command) (el "li" "command" command)) *commands*)))
         (back (el "div" "palette-back" (el "div" "palette" input list))))
    (clairn.dom:set-attribute input "placeholder" "Command")
    (setf *palette* (cons back list))
    (clairn.dom:append-child (query ".editor") back)
    (clairn.script:dom-call (window) input "focus")))

(defun filter-palette (text)
  "Type the last character of TEXT into the field and show the commands
that contain TEXT, as the framework does: the texts of the first items
change, the items left over are removed."
  (clairn.browser:browser-page-event *browser* (list :text (string (char text (1- (length text))))))
  (let* ((matches (remove-if-not (lambda (command) (search text command)) *commands*))
         (list (cdr *palette*))
         (items (clairn.dom:child-elements list)))
    (loop for item in items
          for rest on matches
          do (let ((node (clairn.dom:node-first-child item)))
               (unless (string= (clairn.dom:text-data node) (first rest))
                 (clairn.dom:set-text-content node (first rest)))))
    (dolist (item (nthcdr (length matches) items))
      (clairn.dom:remove-node item))))

(defun close-palette ()
  (clairn.dom:remove-node (car *palette*))
  (clairn.script:dom-call (window) (query ".body") "focus"))

(defun median (values)
  (let ((sorted (sort (copy-list values) #'<)))
    (nth (floor (length sorted) 2) sorted)))

(defparameter *names* '("open" "scroll" "type 1" "type 2" "type 3" "type 4" "close" "edit line"))

(defun scroll-palette (k)
  "Scroll the list of the open palette down by 400px (the K-th time)."
  (clairn.script:set-dom-property (window) (cdr *palette*) "scrollTop" (* 400 (1+ k))))

(defun note-items ()
  "Print the height of an item of the palette and how many are laid out."
  (open-palette)
  (clairn.browser:browser-settle *browser*)
  (let ((items (clairn.dom:child-elements (cdr *palette*))))
    (format t "~&.command: ~,2Fpx, ~D of ~D laid out with their contents~%"
            (nth-value 3 (clairn.layout:element-rect (first items)))
            (count-if (lambda (item)
                        ;; (not skipped: see CLAIRN.LAYOUT::CV-SKIP-CONTENTS-P)
                        (let ((plist (clairn.dom:node-plist item)))
                          (or (not (getf plist :cv-state)) (eq (getf plist :cv-state) :relevant)
                              (getf plist :cv-kept))))
                      items)
            (length items)))
  (close-palette)
  (clairn.browser:browser-settle *browser*))

(defun edit-line (i)
  "Change one character of the text of the first line of the body."
  (let ((text (clairn.dom:node-first-child (query ".line .text"))))
    (clairn.dom:set-text-content text (format nil "(defun f~D (x)" (mod i 10)))))

(defun report ()
  (dolist (name *names*)
    (let ((runs (gethash name *times*)))
      (when runs
        (format t "~&~10A total ~6,2F |~{ ~(~A~) ~5,2F~}~%" name
                (median (mapcar (lambda (r) (getf r :total)) runs))
                (loop for key in (append '(:style :layout :images :paint :render :script :other :gc :mb)
                                         (and *gpu* '(:gpu :gpu-wait)))
                      collect key
                      collect (median (mapcar (lambda (r) (getf r key 0d0)) runs))))))))

(defun run (&key (runs 7) check)
  (let ((*check* check) (*mismatches* 0))
    (clrhash *times*)
    (make-editor)
    (dotimes (i runs)
      (frame "open" #'open-palette)
      (dotimes (k 3)
        (let ((k k)) (frame "scroll" (lambda () (scroll-palette k)))))
      (clairn.script:set-dom-property (window) (cdr *palette*) "scrollTop" 0)
      (loop for text in '("o" "op" "ope" "open")
            for name in (nthcdr 2 *names*)
            do (let ((text text)) (frame name (lambda () (filter-palette text)))))
      (frame "close" #'close-palette)
      (dotimes (k 5)
        (let ((k k)) (frame "edit line" (lambda () (edit-line (+ k (* 5 i))))))))
    (report)
    (note-items)
    (when check (format t "~&mismatches: ~D~%" *mismatches*))))
