;;;; editor.lisp — a text editor written only in Common Lisp
;;;;
;;;; The editing component is stele/ui/editor/ (the pane STELE/EDITOR:CODE-EDITOR); this
;;;; file is the application around it: a toolbar, a status line, and where
;;;; the text is kept.  In the browser the text is kept in localStorage; in
;;;; the desktop application (build-desktop.sh, Electron) it is a file, with
;;;; the menu bar and native dialogs.
;;;; Build with stele/examples/web/editor/build.sh and open build/editor/index.html.

(defpackage "EDITOR-DEMO"
  (:use "CL" "STELE/UI"))

(in-package "EDITOR-DEMO")

(defparameter +sample+ ";;;; Clysm Editor へようこそ
;;;;
;;;; このエディタは、エディタ部品も含めてすべて Common Lisp で書かれ、
;;;; Clysm で WebAssembly にコンパイルされています。
;;;;
;;;; 試せること:
;;;;   Return / Tab        Lisp の字下げ
;;;;   C-M-Right / Left    S 式単位の移動 (C-M-f / C-M-b)
;;;;   Mod-/               コメントの切り替え
;;;;   M-Up / M-Down       行の移動
;;;;   Mod-Z / Mod-Shift-Z 元に戻す / やり直す
;;;;   ツールバーで Emacs のキーにも切り替えられます (C-x C-s, C-k, C-y...)

(defun fizzbuzz (n)
  \"1 から N までの FizzBuzz を返す。\"
  (loop for i from 1 to n
        collect (cond ((zerop (mod i 15)) \"FizzBuzz\")
                      ((zerop (mod i 3)) \"Fizz\")
                      ((zerop (mod i 5)) \"Buzz\")
                      (t i))))

(defmacro with-timing ((&key (label \"time\")) &body body)
  `(let ((start (get-internal-real-time)))
     (multiple-value-prog1 (progn ,@body)
       (format t \"~A: ~D~%\" ,label (- (get-internal-real-time) start)))))

#| 複数行の
   コメント |#
(defvar *table* (make-hash-table :test 'equal))

(flet ((square (x)
         (* x x)))
  (mapcar #'square '(1 2 3 #\\a :key)))
")

(defparameter +storage-key+ "clysm-editor-text")
(defparameter +filters+ '(("Lisp" "lisp" "asd" "lsp") ("テキスト" "txt" "md")))

(defstate *file* nil "In the desktop application, the path of the file (NIL: none).")
(defstate *modified* nil)
(defstate *find-text* "")

(defun file-name (path)
  (subseq path (1+ (or (position-if (lambda (c) (member c '(#\/ #\\))) path :from-end t) -1))))

(defun file-language (path)
  (let ((dot (position #\. path :from-end t)))
    (if dot (subseq path (1+ dot)) "text")))

(defun storage () (js:global "localStorage"))

(declaim (ftype function save-file))

(defvar *editor*
  (make-instance 'stele/editor:code-editor
                 :text +sample+ :language "lisp"
                 :change-callback (lambda (pane)
                                    (setf *modified* (stele/editor:editor-modified (stele/editor:code-editor-editor pane)))
                                    (unless (desktop-p)
                                      (ignore-errors
                                       (js:call (storage) "setItem" +storage-key+ (stele/editor:code-editor-text pane)))))
                 :save-callback (lambda (pane) (declare (ignore pane)) (save-file))))

(defun editor-model () (stele/editor:code-editor-editor *editor*))

;;; ------------------------------------------------------------------
;;; Files (the desktop application)

(defun open-path (path)
  (let ((text (read-file path)))
    (when text
      (setf (stele/editor:code-editor-text *editor*) text
            (stele/editor:code-editor-language *editor*) (file-language path)
            *file* path
            *modified* nil)
      (add-recent-document path)
      (stele/editor:code-editor-focus *editor*))))

(define-command (open-file :menu "ファイル" :label "開く…" :key "CmdOrCtrl+O" :enabled (desktop-p)) ()
  (let ((path (choose-file-to-open :filters +filters+)))
    (when path (open-path path))))

(define-command (save-file-as :menu "ファイル" :label "名前を付けて保存…" :key "CmdOrCtrl+Shift+S"
                              :enabled (desktop-p))
    ()
  (let ((path (choose-file-to-save :default-name (if *file* (file-name *file*) "untitled.lisp")
                                   :filters +filters+)))
    (when path
      (setf *file* path)
      (save-file))))

(define-command (save-file :menu "ファイル" :label "保存" :enabled (desktop-p)) ()
  (cond ((not (desktop-p))
         (setf (stele/editor:editor-message (editor-model)) "ブラウザでは自動で localStorage に保存されます"))
        ((null *file*) (save-file-as))
        (t
         (restart-case (progn (write-file *file* (stele/editor:code-editor-text *editor*))
                              (stele/editor:mark-saved (editor-model))
                              (setf *modified* nil)
                              (setf (stele/editor:editor-message (editor-model)) (format nil "~A に保存しました" (file-name *file*))))
           (save-elsewhere () :report "別の場所に保存する…" (save-file-as))))))

;;; ------------------------------------------------------------------
;;; The toolbar and the status line

(defun option (value label selected)
  (html (:option :value value :selected (and (equal value selected) t) label)))

(defcomponent toolbar ()
  (let ((language (stele/editor::language-name (stele/editor:code-editor-language *editor*))))
    (:header :class "toolbar"
      (:span :class "title"
        (if *file* (file-name *file*) "Clysm Editor")
        (when *modified* (:span :class "dot" :title "保存されていない変更があります" "●")))
      (when (desktop-p)
        (list (:button :on-click (command open-file) "開く")
              (:button :on-click (command save-file) "保存")))
      (:label "言語 "
        (:select :on-change (lambda (e)
                              (setf (stele/editor:code-editor-language *editor*) (js:get (js:get e "target") "value"))
                              (stele/editor:code-editor-focus *editor*))
          (option "lisp" "Common Lisp" (if (string= language "Common Lisp") "lisp" "text"))
          (option "text" "テキスト" (if (string= language "Common Lisp") "lisp" "text"))))
      (:label "キー "
        (:select :on-change (lambda (e)
                              (setf (stele/editor:code-editor-keymap *editor*)
                                    (if (equal (js:get (js:get e "target") "value") "emacs") :emacs :standard))
                              (stele/editor:code-editor-focus *editor*))
          (option "standard" "標準" (string-downcase (stele/editor:code-editor-keymap *editor*)))
          (option "emacs" "Emacs" (string-downcase (stele/editor:code-editor-keymap *editor*)))))
      (:label
        (:input :type "checkbox" :checked (and (stele/editor:code-editor-wrap *editor*) t)
                :on-change (lambda (e)
                             (setf (stele/editor:code-editor-wrap *editor*) (eq (js:get (js:get e "target") "checked") t))
                             (stele/editor:code-editor-focus *editor*)))
        " 折り返す")
      (:input :type "search" :class "find" :placeholder "検索 (Enter / Shift+Enter)"
              :value *find-text*
              :on-input (lambda (e) (setf *find-text* (js:get (js:get e "target") "value")))
              :on-keydown (lambda (e)
                            (cond ((and (equal (js:get e "key") "Enter") (not (js:get e "isComposing")))
                                   (js:call e "preventDefault")
                                   (unless (stele/editor:code-editor-find *editor* *find-text*
                                                                    :backward (eq (js:get e "shiftKey") t))
                                     (setf (stele/editor:editor-message (editor-model)) "見つかりません")))
                                  ((equal (js:get e "key") "Escape")
                                   (stele/editor:code-editor-focus *editor*))))))))

(defcomponent status-line ()
  (multiple-value-bind (line col) (stele/editor:code-editor-cursor *editor*)
    (let* ((model (editor-model))
           (selected (and (not (stele/editor:selection-empty-p model))
                          (length (stele/editor:selected-text model)))))
      (:footer :class "status"
        (:span (format nil "~D 行, ~D 列" (1+ line) (1+ col)))
        (when selected (:span (format nil "~D 文字選択" selected)))
        (:span :class "message" (or (stele/editor:code-editor-message *editor*) ""))
        (:span (format nil "~D 行" (stele/editor:line-count (stele/editor:editor-document model))))
        (:span (stele/editor::language-name (stele/editor:code-editor-language *editor*)))
        (:span (if (eq (stele/editor:code-editor-keymap *editor*) :emacs) "Emacs" "標準"))))))

(defcomponent app ()
  (:div :class "app"
    (toolbar)
    (pane-node *editor*)
    (status-line)))

;;; ------------------------------------------------------------------
;;; Startup

(unless (desktop-p)
  (let ((saved (ignore-errors (js:call (storage) "getItem" +storage-key+))))
    (when (and (stringp saved) (plusp (length saved)))
      (setf (stele/editor:code-editor-text *editor*) saved))))

;; the files the desktop application is asked to open: its command line
;; (electron . FILE), or a second start
(when (desktop-p)
  (let ((desktop (js:global "desktop")))
    (when (js:js-value-p (js:get desktop "onOpen"))
      (js:call desktop "onOpen"
               (lambda (path)
                 (with-error-dialog (open-path path))
                 nil)))))

(setf *abort-label* "キャンセル")
(mount (app) "#app")
(install-commands *backend* :edit-label "編集" :view-label "表示" :quit-label "終了")
(autorun (lambda ()
           (set-title *backend* (format nil "~:[~;● ~]~A — Clysm Editor"
                                        *modified* (if *file* (file-name *file*) "untitled")))))
(stele/editor:code-editor-focus *editor*)
