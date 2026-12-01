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
;;;;   scripts/ui-build build/editor "Editor" ui-backend/examples/editor.css \
;;;;     ui-backend/examples/editor.lisp

(defpackage :clairn-ui/editor
  (:use :cl :ui)
  (:export #:*lines* #:*folders* #:*palette-open* #:*palette-text* #:*cursor*
           #:folder #:folder-open #:line #:line-text #:insert-character
           #:open-palette #:close-palette #:palette-matches))

(in-package :clairn-ui/editor)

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
      (nreverse commands)))
  "2000 commands of the palette.")

(defun palette-matches ()
  (let ((text *palette-text*))
    (remove-if-not (lambda (command) (search text command)) *commands*)))

;;; ---- what the user does

(defun insert-character (char)
  "Insert CHAR at the caret."
  (destructuring-bind (row . column) *cursor*
    (let* ((line (svref *lines* row))
           (text (line-text line))
           (column (min column (length text))))
      (setf (line-text line) (concatenate 'string (subseq text 0 column) (string char)
                                          (subseq text column)))
      (setf *cursor* (cons row (1+ column))))))

(defun open-palette () (setf *palette-text* "" *palette-open* t))
(defun close-palette () (setf *palette-open* nil))

(defun body-key (event)
  (let ((key (event-get *backend* event "key"))
        (ctrl (or (event-get *backend* event "ctrlKey") (event-get *backend* event "metaKey"))))
    (cond ((and ctrl (equal key "p")) (open-palette) (stop-event *backend* event))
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

(defcomponent body ()
  (:div :class "body" :tabindex 0 :on-keydown #'body-key
        :on-mount (lambda (node) (node-call *backend* node "focus"))
    (loop for line across *lines* for i from 0
          collect (keyed line (line-view line i)))))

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
        (:ul :class "commands"
          (mapcar (lambda (command) (:li :class "command" command)) (palette-matches)))))))

(defcomponent status ()
  (:footer :class "status"
    (format nil "Ln ~D, Col ~D" (1+ (car *cursor*)) (1+ (cdr *cursor*)))))

(defcomponent editor ()
  (:div :class "editor"
    (tree)
    (:main :class "main" (tabs) (body))
    (status)
    (palette)))

(mount (editor) "#app")
