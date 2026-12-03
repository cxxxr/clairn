;;;; アルバム: 写真をドロップすると並ぶ、小さなデスクトップアプリ。clysm の ui で書き、
;;;; Clairn が描く(ブラウザも Electron も使わない)。見せたいものを 1 つずつ使っている。
;;;;
;;;;   - ファイルマネージャから写真をドロップする(ペインの :drop-callback)
;;;;   - メニューバー、メニューは OS のポップアップ(F10、Alt+文字でも開く)
;;;;   - 説明を日本語で書く(変換中の文字が下線付きで出る)
;;;;   - ダブルクリックで写真を別の OS ウィンドウに出す(display :window :system)。
;;;;     説明を変えると、そのウィンドウの題と文字もすぐ変わる
;;;;   - アルバムから外す前に OS のダイアログで確かめる(message-box)
;;;;
;;;;   scripts/ui-sbcl "アルバム" ui-backend/examples/album.css ui-backend/examples/album.lisp
;;;;   scripts/ui-build build/album "アルバム" ui-backend/examples/album.css \
;;;;     ui-backend/examples/album.lisp

(defpackage :clairn-ui/album-example
  (:use :cl :ui)
  (:export #:*photos* #:*selected* #:*large* #:add-photos #:album #:viewer))

(in-package :clairn-ui/album-example)

;;; ---- 状態

(defmodel photo ()
  ((path :initarg :path :reader photo-path)
   (caption :initarg :caption :initform "" :accessor photo-caption)))

(defstate *photos* '() "アルバムの写真(PHOTO)。")
(defstate *selected* nil "選んでいる写真、または NIL。")
(defstate *large* nil "サムネイルを大きく出すか。")

(defvar *viewer* nil "写真のウィンドウが開いていれば、そのインターフェース。")

(defparameter *image-types* '("png" "jpg" "jpeg" "webp" "gif" "bmp"))

(defun base-name (path)
  (let* ((slash (position #\/ path :from-end t))
         (name (subseq path (if slash (1+ slash) 0)))
         (dot (position #\. name :from-end t)))
    (if (and dot (plusp dot)) (subseq name 0 dot) name)))

(defun image-path-p (path)
  (let ((dot (position #\. path :from-end t)))
    (and dot (member (string-downcase (subseq path (1+ dot))) *image-types* :test #'string=))))

(defun file-url (path)
  ;; (# と ? と % はパスの文字のまま残るように)
  (with-output-to-string (out)
    (write-string "file://" out)
    (loop for c across path
          do (case c
               (#\% (write-string "%25" out))
               (#\# (write-string "%23" out))
               (#\? (write-string "%3F" out))
               (t (write-char c out))))))

(defun add-photos (paths)
  "PATHS のうち、画像でまだアルバムにないものを足して、最初のものを選ぶ。"
  (let ((new (loop for path in paths
                   when (and (image-path-p path)
                             (not (find path *photos* :key #'photo-path :test #'string=)))
                     collect (make-instance 'photo :path path
                                                   :caption (substitute #\Space #\_ (base-name path))))))
    (when new
      (setf *photos* (append *photos* new)
            *selected* (first new)))))

(defun selected-caption ()
  (if *selected* (photo-caption *selected*) ""))

(defun (setf selected-caption) (text)
  (when *selected*
    (setf (photo-caption *selected*) text)))

;;; ---- 操作

(defun open-photos ()
  (choose-file-to-open :title "写真を開く" :many t
                       :filters '(("画像" "png" "jpg" "jpeg" "webp" "gif" "bmp"))
                       :continuation (lambda (paths) (add-photos paths))))

(defun remove-selected ()
  (when *selected*
    ;; (0: 外す、1: やめる。ダイアログを閉じても 1)
    (when (eql 0 (message-box (format nil "「~A」をアルバムから外しますか?" (photo-caption *selected*))
                              :detail "写真のファイルは消えません。"
                              :buttons '("外す" "やめる") :type "question" :cancel 1))
      (let ((index (position *selected* *photos*)))
        (setf *photos* (remove *selected* *photos*)
              *selected* (or (nth index *photos*) (car (last *photos*))))))))

(defun open-viewer ()
  (if *viewer*
      (raise-interface *viewer*)
      (setf *viewer* (display (make-instance 'viewer) :window :system))))

(defun about ()
  (message-box "アルバム"
               :detail "Common Lisp(clysm の ui)で書き、Clairn が描いています。ブラウザも Electron も使っていません。"))

;;; ---- 写真の一覧

(defcomponent photo-card (photo)
  (:figure :class (if (eq photo *selected*) "album-card selected" "album-card")
           :on-click (lambda (event) (declare (ignore event)) (setf *selected* photo))
           :on-dblclick (lambda (event)
                          (declare (ignore event))
                          (setf *selected* photo)
                          (open-viewer))
    (:img :src (file-url (photo-path photo)) :alt (photo-caption photo))
    (:figcaption (photo-caption photo))))

(defun show-photos (pane)
  (declare (ignore pane))
  (if (null *photos*)
      (html (:div :class "album-empty"
              (:div :class "album-drop"
                (:div :class "album-plus" "+")
                (:p :class "album-invite" "ここに写真をドロップ")
                (:p :class "album-hint" "または ファイル → 写真を開く…(Ctrl+O)"))))
      (html (:div :class (if *large* "album-grid large" "album-grid")
              (mapcar (lambda (photo) (keyed photo (photo-card photo))) *photos*)))))

;;; ---- 写真のウィンドウ(OS の別のウィンドウ)

(define-interface viewer ()
  ()
  (:panes
   (picture application-pane
            :display-function (lambda (pane)
                                (declare (ignore pane))
                                (if *selected*
                                    (html (:div :class "viewer"
                                            (:img :src (file-url (photo-path *selected*))
                                                  :alt (photo-caption *selected*))
                                            (:p :class "viewer-caption" (photo-caption *selected*))))
                                    (html (:div :class "viewer viewer-none" "写真を選んでください"))))
            :stretch t))
  (:layouts
   (main column-layout '(picture) :gap 0 :class "album-main"))
  (:default-initargs
   :title (computed (if *selected* (photo-caption *selected*) "写真"))
   :best-width 720 :best-height 520
   :destroy-callback (lambda (interface)
                       (declare (ignore interface))
                       (setf *viewer* nil))))

;;; ---- アルバムのウィンドウ

(define-interface album ()
  ()
  (:panes
   (photos application-pane :display-function 'show-photos
                            :drop-callback (lambda (pane paths)
                                             (declare (ignore pane))
                                             (add-photos paths))
                            :class "album-photos" :stretch t)
   (label title-pane :text "説明" :class "album-label")
   (caption text-input-pane :text (binding (selected-caption))
                            :placeholder "写真を選ぶと、ここで説明を書けます"
                            :enabled (computed (and *selected* t)) :stretch t)
   (show push-button :text "別のウィンドウで見る"
                     :enabled (computed (and *selected* t))
                     :callback (lambda (data interface)
                                 (declare (ignore data interface))
                                 (open-viewer)))
   (status title-pane :class "album-status"
                      :text (computed (if *photos*
                                          (format nil "~D 枚 ・ ダブルクリックで大きく見る ・ ドロップで足す"
                                                  (length *photos*))
                                          "写真はまだありません"))))
  (:layouts
   (main column-layout '(photos editor status) :gap 0 :class "album-main")
   (editor row-layout '(label caption show) :gap 10 :stretch nil :class "album-editor"))
  (:menus
   (file-menu "ファイル(&F)"
              (("写真を開く(&O)…" :key "CmdOrCtrl+O"
                                  :callback (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (open-photos)))
               ("アルバムから外す(&R)…" :key "CmdOrCtrl+D"
                                        :enabled (computed (and *selected* t))
                                        :callback (lambda (&rest arguments)
                                                    (declare (ignore arguments))
                                                    (remove-selected)))))
   (view-menu "表示(&V)"
              (("大きなサムネイル(&L)" :checked (binding *large*))
               ("別のウィンドウで見る(&W)" :key "CmdOrCtrl+Enter"
                                           :enabled (computed (and *selected* t))
                                           :callback (lambda (&rest arguments)
                                                       (declare (ignore arguments))
                                                       (open-viewer)))))
   (help-menu "ヘルプ(&H)"
              (("このアプリについて(&A)" :callback (lambda (&rest arguments)
                                                     (declare (ignore arguments))
                                                     (about))))))
  (:menu-bar file-menu view-menu help-menu)
  (:default-initargs :title "アルバム" :best-width 920 :best-height 620))

(display (make-instance 'album))
(install-commands *backend* :edit-label "編集(&E)" :view-label "ズーム(&Z)" :quit-label "終了(&Q)")
