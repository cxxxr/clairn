;;;; The subject of the measurements of the GUI engine (docs/gui-engine.md 8):
;;;; a screen in the manner of Zed, written with clysm's ui.  A tree of 5000
;;;; files, tabs, a body of 10,000 lines and a command palette that filters
;;;; 2000 commands.  The operations measured: typing a character in the
;;;; body, typing one in the palette, scrolling the body, opening a folder
;;;; of the tree (bench.lisp drives them without a window).
;;;;
;;;; Each line and each folder is a model: typing a character changes the
;;;; text of one line, which renders only the component of that line.
;;;;
;;;; With CLAIRN_NATIVE_BODY=1, the body is one native element of Clairn
;;;; (docs/gui-engine.md 5.6, stage 4): a Lisp object draws the lines that
;;;; are shown, scrolls and takes the keys itself; the page has no element
;;;; for each line.
;;;;
;;;;   scripts/ui-build build/editor "Editor" stele/examples/editor.css \
;;;;     stele/examples/editor.lisp

(defpackage :stele/editor-example
  (:use :cl :stele/ui)
  (:export #:*lines* #:*folders* #:*palette-open* #:*palette-text* #:*cursor* #:*search*
           #:search-body
           #:folder #:folder-open #:line #:line-text #:insert-character
           #:open-palette #:close-palette #:palette-matches))

(in-package :stele/editor-example)

;;; ---- the state

(defmodel line ()
  ((text :initarg :text :accessor line-text)))

(defmodel folder ()
  ((name :initarg :name :reader folder-name)
   (files :initarg :files :reader folder-files)
   (open :initform nil :accessor folder-open)))

(defun make-lines (n)
  (let ((lines (make-array n)))
    (dotimes (i n lines)
      (setf (svref lines i)
            (make-instance 'line
                           :text (format nil "~[(defun f~D (x)~;  (let ((y (* x ~D)))~;    (+ y (length \"line ~D\"))))~:;  ;; ~D~]"
                                         (mod i 4) i))))))

(defun make-folders (folders files)
  (loop for i below folders
        collect (make-instance 'folder
                               :name (format nil "module-~3,'0D" i)
                               :files (loop for j below files
                                            collect (format nil "file-~3,'0D-~3,'0D.lisp" i j)))))

(defstate *lines* (make-lines 10000) "The lines of the body (a vector of LINE).")
(defstate *folders* (make-folders 50 100) "The folders of the tree: 50 x 100 = 5000 files.")
(defstate *tabs* '("editor.lisp" "window.lisp" "backend.lisp" "paint.lisp" "layout.lisp"))
(defstate *current-tab* 0)
(defstate *cursor* (cons 0 0) "The line and the column of the caret.")
(defstate *palette-open* nil)
(defstate *palette-text* "")

(defparameter *palette-commands*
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
      (nreverse commands)))
  "2000 commands of the palette.")

(defun palette-matches ()
  (let ((text *palette-text*))
    (remove-if-not (lambda (command) (search text command)) *palette-commands*)))

;;; ---- what the user does

(defun insert-character (char)
  "Insert CHAR at the caret."
  (destructuring-bind (row . column) *cursor*
    (let* ((line (svref *lines* row))
           (text (line-text line))
           (column (min column (length text))))
      (setf (line-text line) (concatenate 'string (subseq text 0 column) (string char)
                                          (subseq text column)))
      (body-view-changed)
      (setf *cursor* (cons row (1+ column))))))

(defstate *search* nil
  "The search of the body (Ctrl+F): NIL, :RUNNING, or the number of lines found.")

(defparameter *search-passes* 100
  "How many times the search goes over the lines (to be long enough to see
that the window goes on drawing frames meanwhile).")

(defun search-body (text)
  "Count the lines that have TEXT, on another thread (docs/gui-engine.md
5.7): the window goes on with its frames, and *SEARCH* gets the number."
  (let* ((lines (map 'list #'line-text *lines*))    ; (the texts now)
         (handle (clairn/platform:run-in-background
                  (lambda ()
                    (let ((n 0))
                      (dotimes (pass *search-passes* n)
                        (setf n (count-if (lambda (line) (search text line)) lines))))))))
    (setf *search* :running)
    (stele/window:poll-while
     (lambda ()
       (multiple-value-bind (done n) (clairn/platform:background-result handle)
         (if done (progn (setf *search* n) nil) t))))))

(defun open-palette () (setf *palette-text* "" *palette-open* t))
(defun close-palette () (setf *palette-open* nil))

(defun body-key (event)
  (let ((key (event-get *backend* event "key"))
        (ctrl (or (event-get *backend* event "ctrlKey") (event-get *backend* event "metaKey"))))
    (cond ((and ctrl (equal key "p")) (open-palette) (stop-event *backend* event))
          ((and ctrl (equal key "f")) (search-body "line 9") (stop-event *backend* event))
          ((and (stringp key) (= (length key) 1) (not ctrl))
           (insert-character (char key 0))
           (stop-event *backend* event))
          ((equal key "ArrowDown")
           (setf *cursor* (cons (min (1- (length *lines*)) (1+ (car *cursor*))) (cdr *cursor*))))
          ((equal key "ArrowUp")
           (setf *cursor* (cons (max 0 (1- (car *cursor*))) (cdr *cursor*)))))))

;;; ---- the components

(defcomponent folder-item (folder)
  (:li :class (if (folder-open folder) "folder open" "folder")
    (:div :class "folder-name"
          :on-click (lambda (e) (declare (ignore e))
                      (setf (folder-open folder) (not (folder-open folder))))
      (folder-name folder))
    (when (folder-open folder)
      (:ul :class "files"
        (mapcar (lambda (file) (:li :class "file" file)) (folder-files folder))))))

(defcomponent tree ()
  (:nav :class "tree"
    (:ul (mapcar (lambda (folder) (keyed folder (folder-item folder))) *folders*))))

(defcomponent tabs ()
  (:div :class "tabs"
    (loop for name in *tabs* for i from 0
          collect (let ((i i))
                    (:button :class (if (= i *current-tab*) "tab current" "tab")
                             :on-click (lambda (e) (declare (ignore e)) (setf *current-tab* i))
                             name)))))

(defcomponent line-view (line number)
  (:div :class "line"
    (:span :class "number" (princ-to-string (1+ number)))
    (:span :class "text" (line-text line))))

(defvar *native-body* (equal (clairn/platform:getenv "CLAIRN_NATIVE_BODY") "1")
  "True when the body is a native element (BODY-VIEW).")

;;; The native body: it draws the lines from TOP (px scrolled) that its box
;;; shows, as the elements of LINE-VIEW are drawn (editor.css: .line,
;;; .number, .text): 20 px a line, the number right-aligned in 56 px less 12
;;; of padding.

(defparameter +line-height+ 20)

(defstruct body-view
  element
  (top 0)                               ; px scrolled
  (height 0)                            ; of the box, when it was painted
  cached-font
  ;; the selection: from ANCHOR to POINT, each (line . column); DRAGGING
  ;; while the button pressed on the body is held
  anchor point dragging
  ;; what an input method composes at the caret (not in the line yet), and
  ;; the characters of it before its caret
  (preedit "") (preedit-caret 0))

(defvar *body-view* nil)

(defun body-view-font (view)
  (or (body-view-cached-font view)
      (setf (body-view-cached-font view)
            (or (clairn/native-element:native-element-font (body-view-element view))
                (clairn/native-element:native-font '(:monospace) 13)))))

(defun body-view-changed (&optional (view *body-view*))
  (when (and view (body-view-element view))
    (clairn/native-element:native-invalidate (body-view-element view))))

(defun body-view-char-width (view)
  (let ((font (body-view-font view)))
    (clairn/platform:text-width font "0" 0 1)))

(defun body-view-position (view x y)
  "The (line . column) of the character boundary nearest to X, Y."
  (let* ((line (max 0 (min (1- (length *lines*))
                           (floor (+ y (body-view-top view)) +line-height+))))
         (text (line-text (svref *lines* line)))
         (column (round (- x 56) (body-view-char-width view))))
    (cons line (max 0 (min (length text) column)))))

(defun position< (a b)
  (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

(defun body-view-selection (view)
  "The selection of VIEW as (start . end), or NIL when it is empty."
  (let ((anchor (body-view-anchor view)) (point (body-view-point view)))
    (when (and anchor point (not (equal anchor point)))
      (if (position< anchor point) (cons anchor point) (cons point anchor)))))

(defun paint-selection (view first last)
  "The rectangles of the selection on the lines FIRST below LAST."
  (let ((selection (body-view-selection view))
        (cw (body-view-char-width view)))
    (when selection
      (destructuring-bind ((start-line . start-column) . (end-line . end-column)) selection
        (loop for i from (max first start-line) to (min (1- last) end-line)
              for text = (line-text (svref *lines* i))
              for from = (if (= i start-line) start-column 0)
              for to = (if (= i end-line) end-column (1+ (length text)))   ; (and the line break)
              when (> to from)
                do (clairn/native-element:native-rect
                    (+ 56 (* from cw)) (- (* i +line-height+) (body-view-top view))
                    (* (- to from) cw) +line-height+ '(#x2c #x3e #x5c)))))))

(defmethod clairn/native-element:native-paint ((view body-view) width height)
  (declare (ignore width))
  (setf (body-view-height view) height)
  (let* ((font (body-view-font view))
         (ascent (clairn/platform:font-ascent font))
         (descent (clairn/platform:font-descent font))
         (half-leading (/ (- +line-height+ ascent descent) 2))
         (top (body-view-top view))
         (first (floor top +line-height+))
         (last (min (length *lines*) (ceiling (+ top height) +line-height+))))
    (paint-selection view first last)
    (loop for i from first below last
          for y = (- (* i +line-height+) top)
          for baseline = (+ y half-leading ascent)
          do (let ((number (princ-to-string (1+ i)))
                   (text (line-text (svref *lines* i)))
                   (preedit (body-view-preedit view)))
               (clairn/native-element:native-text
                (- 44 (clairn/platform:text-width font number 0 (length number)))
                baseline number font '(#x8a #x8c #x91))
               (if (and (= i (car *cursor*)) (plusp (length preedit)))
                   ;; what is composed, underlined, at the caret
                   (let* ((column (min (cdr *cursor*) (length text)))
                          (x (+ 56 (clairn/platform:text-width font text 0 column)))
                          (w (clairn/platform:text-width font preedit 0 (length preedit))))
                     (clairn/native-element:native-text
                      56 baseline (concatenate 'string (subseq text 0 column) preedit
                                               (subseq text column))
                      font '(#xd8 #xd8 #xd4))
                     (clairn/native-element:native-rect x (+ baseline 2) w 1 '(#xd8 #xd8 #xd4)))
                   (clairn/native-element:native-text 56 baseline text font '(#xd8 #xd8 #xd4)))))))

(defmethod clairn/native-element:native-caret-rect ((view body-view))
  ;; (the input method shows its candidates there)
  (let* ((font (body-view-font view))
         (text (line-text (svref *lines* (car *cursor*))))
         (column (min (cdr *cursor*) (length text)))
         (preedit (body-view-preedit view)))
    (list (+ 56 (clairn/platform:text-width font text 0 column)
             (clairn/platform:text-width font preedit 0 (body-view-preedit-caret view)))
          (- (* (car *cursor*) +line-height+) (body-view-top view))
          1 +line-height+)))

(defun body-view-scroll (view dy)
  (let* ((most (max 0 (- (* (length *lines*) +line-height+) (body-view-height view))))
         (top (max 0 (min most (+ (body-view-top view) dy)))))
    (unless (= top (body-view-top view))
      (setf (body-view-top view) top)
      (body-view-changed view))))

(defmethod clairn/native-element:native-event ((view body-view) event)
  (case (first event)
    (:wheel (body-view-scroll view (third event)) t)
    (:text (setf (body-view-anchor view) nil (body-view-point view) nil
                 (body-view-preedit view) "")
     (map nil #'insert-character (second event)) t)
    (:text-editing
     (destructuring-bind (text &optional (start -1) length) (rest event)
       (declare (ignore length))
       (setf (body-view-preedit view) text
             (body-view-preedit-caret view) (if (<= 0 start (length text)) start (length text)))
       (body-view-changed view))
     t)
    (:key
     (destructuring-bind (name &optional ctrl &rest more) (rest event)
       (declare (ignore more))
       (cond ((and ctrl (eq name :p)) (open-palette) t)
             ((and ctrl (eq name :f)) (search-body "line 9") t)
             ((eq name :down)
              (setf *cursor* (cons (min (1- (length *lines*)) (1+ (car *cursor*))) (cdr *cursor*)))
              t)
             ((eq name :up) (setf *cursor* (cons (max 0 (1- (car *cursor*))) (cdr *cursor*))) t)
             ;; (a character comes as :text after its key)
             ((and (not ctrl) (= (length (symbol-name name)) 1)) t))))
    ;; a press puts the caret; a drag selects
    (:mouse-down
     (let ((position (body-view-position view (second event) (third event))))
       (setf (body-view-anchor view) position (body-view-point view) position
             (body-view-dragging view) t
             *cursor* (cons (car position) (cdr position)))
       (body-view-changed view))
     t)
    (:mouse-move
     (when (body-view-dragging view)
       (let ((position (body-view-position view (second event) (third event))))
         (unless (equal position (body-view-point view))
           (setf (body-view-point view) position
                 *cursor* (cons (car position) (cdr position)))
           (body-view-changed view))))
     t)
    (:mouse-up (setf (body-view-dragging view) nil) t)
    ((:focus :blur) t)))

(defun native-body-mounted (node)
  (let ((view (make-body-view :element node)))
    (setf *body-view* view)
    (clairn/native-element:attach-native-element node view)))

(defcomponent body ()
  (if *native-body*
      (:div :class "body native-body" :on-mount #'native-body-mounted)
      (:div :class "body" :tabindex 0 :on-keydown #'body-key
            :on-mount (lambda (node) (node-call *backend* node "focus"))
        (loop for line across *lines* for i from 0
              collect (keyed line (line-view line i))))))

(defcomponent palette ()
  (when *palette-open*
    (:div :class "palette-back"
      (:div :class "palette"
        (:input :class "palette-input" :value *palette-text* :placeholder "Command"
                :on-mount (lambda (node) (node-call *backend* node "focus"))
                :on-input (lambda (e)
                            (setf *palette-text* (or (event-target-get *backend* e "value") "")))
                :on-keydown (lambda (e)
                              (when (equal (event-get *backend* e "key") "Escape")
                                (close-palette))))
        ;; (only the rows in view are made: 2000 commands would take a
        ;; frame of their own to lay out)
        (virtual-list (palette-matches)
                      (lambda (command i)
                        (declare (ignore i))
                        (:li :class "command" command))
                      :class "commands" :body-tag "ul" :row-height 24)))))

(defcomponent status ()
  (:footer :class "status"
    (format nil "Ln ~D, Col ~D~@[  |  ~A~]" (1+ (car *cursor*)) (1+ (cdr *cursor*))
            (case *search*
              ((nil) nil)
              (:running "searching...")
              (t (format nil "~D lines found" *search*))))))

(defcomponent editor ()
  (:div :class "editor"
    (tree)
    (:main :class "main" (tabs) (body))
    (status)
    (palette)))

(mount (editor) "#app")
