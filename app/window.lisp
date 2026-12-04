;;;; The window: its events go to the tab strip, the toolbar and the
;;;; shortcuts of the browser, and the rest to the page of the tab that is
;;;; shown (CLAIRN.BROWSER:BROWSER-PAGE-EVENT).  The scripts of the other tabs
;;;; run too.

(defpackage :clairn-app/window
  (:use :cl :clairn.util)
  (:import-from :clairn/net) (:import-from :clairn/platform)
  (:import-from :clairn.browser
                #:browser-navigate #:browser-back #:browser-forward #:browser-reload
                #:browser-url #:browser-title #:browser-page-event #:browser-settle
                #:browser-resize #:browser-dragging-p #:browser-cancel-press
                #:browser-pending-p #:browser-run-ready #:browser-view-top)
  (:import-from :clairn-app/zoom #:zoom-step #:zoom-key-command)
  (:import-from :clairn-app/tabs
                #:tab-browser #:tab-set #:tab-url-text #:tab-url-focus #:tab-set-tabs
                #:tab-set-current #:tab-set-quit #:make-window-tabs #:show-tab #:close-tab
                #:switch-tab #:new-tab)
  (:import-from :clairn-app/toolbar #:tab-strip-hit #:draw-tab)
  (:import-from :clairn-app/profile #:use-window-profile)
  (:export #:window-event #:run-browser))

(in-package :clairn-app/window)

(defun go-to-typed-url (tab)
  (let* ((text (strip-ascii-whitespace (tab-url-text tab)))
         (url (cond ((search "://" text) text)
                    ((string-prefix-p "about:" text) text)
                    (t (concat "https://" text)))))
    (setf (tab-url-focus tab) nil)
    (browser-navigate (tab-browser tab) url)))

(defun tab-strip-event (tab event)
  "The keys and the clicks for the tabs (Ctrl+T, Ctrl+W, Ctrl+Tab, the tab
strip).  Two values: true when EVENT was for them, and the result."
  (let ((set (tab-set tab))
        (browser (tab-browser tab)))
    (case (first event)
      (:key
       (destructuring-bind (name &optional ctrl alt shift) (rest event)
         (cond ((not (and ctrl (not alt))) nil)
               ((eq name :t) (new-tab set) (values t t))
               ((eq name :w) (values t (or (eq (close-tab tab) :quit) t)))
               ((and (eq name :tab) (not shift)) (switch-tab set 1) (values t t))
               ((eq name :tab) (switch-tab set -1) (values t t))
               ((eq name :page-down) (values t (switch-tab set 1)))
               ((eq name :page-up) (values t (switch-tab set -1)))
               (t nil))))
      (:mouse-down
       (destructuring-bind (x y &optional (button 1) &rest more) (rest event)
         (declare (ignore more))
         (let ((hit (and (< y (browser-view-top browser))
                         (tab-strip-hit set (clairn.browser:browser-width browser) x))))
           (when hit
             (browser-cancel-press browser)
             (destructuring-bind (hit-tab . part) hit
               (cond ((or (eq part :close) (= button 2))
                      (values t (or (eq (close-tab hit-tab) :quit) t)))
                     ((= button 1) (show-tab hit-tab) (values t t))
                     (t (values t nil))))))))
      (t nil))))

(defun toolbar-click (tab x button)
  "A press on the toolbar at X: back, forward, reload, the URL field."
  (let ((browser (tab-browser tab)))
    (cond ((/= button 1) nil)
          ((< x 34) (setf (tab-url-focus tab) nil) (browser-back browser) t)
          ((< x 66) (setf (tab-url-focus tab) nil) (browser-forward browser) t)
          ((< x 100) (setf (tab-url-focus tab) nil) (browser-reload browser) t)
          (t (setf (tab-url-focus tab) t
                   (tab-url-text tab) (browser-url browser))
             t))))

(defun url-field-key (tab name ctrl alt)
  "A key while the URL field has the focus."
  (let ((browser (tab-browser tab)))
    (cond
      ((zoom-key-command browser name ctrl alt))
      (t
       (case name
         (:return (go-to-typed-url tab) t)
         (:escape (setf (tab-url-focus tab) nil
                        (tab-url-text tab) (browser-url browser))
          t)
         (:backspace
          (let ((text (tab-url-text tab)))
            (when (plusp (length text))
              (setf (tab-url-text tab) (subseq text 0 (1- (length text)))))
            t))
         (t (when (and ctrl (eq name :a))
              (setf (tab-url-text tab) "")
              t)))))))

(defun browser-key (tab name ctrl alt)
  "The shortcuts of the browser that come before the page (Ctrl+Q, Ctrl+L,
Ctrl+R, F5, Alt+arrows) and the keys of the URL field.  Two values: true
when the key was for them, and the result."
  (let ((browser (tab-browser tab)))
    (cond
      ((and ctrl (eq name :q)) (values t :quit))
      ((and ctrl (eq name :l))
       (setf (tab-url-focus tab) t
             (tab-url-text tab) (browser-url browser))
       (values t t))
      ;; (while text is dragged the keys go to the drag)
      ((browser-dragging-p browser) nil)
      ((or (and ctrl (eq name :r)) (eq name :f5)) (browser-reload browser) (values t t))
      ((and alt (eq name :left)) (browser-back browser) (values t t))
      ((and alt (eq name :right)) (browser-forward browser) (values t t))
      ((tab-url-focus tab) (values t (url-field-key tab name ctrl alt)))
      (t nil))))

(defun tab-event (tab event)
  "EVENT in the tab that is shown: the toolbar, the URL field and the
shortcuts take theirs, the page (BROWSER-PAGE-EVENT) the rest."
  (let ((browser (tab-browser tab)))
    (flet ((page () (browser-page-event browser event)))
      (case (first event)
        (:quit :quit)
        (:wheel
         ;; with Ctrl the wheel zooms (as Chrome)
         (destructuring-bind (dx dy &optional ctrl) (rest event)
           (declare (ignore dx))
           (if ctrl
               (and (/= dy 0) (zoom-step browser (if (minusp dy) 1 -1)))
               (page))))
        (:text
         (cond ((tab-url-focus tab)
                (setf (tab-url-text tab) (concat (tab-url-text tab) (second event)))
                t)
               (t (page))))
        ;; (what an input method composes: the URL field has none)
        (:text-editing (and (not (tab-url-focus tab)) (page)))
        (:key
         (destructuring-bind (name &optional ctrl alt shift) (rest event)
           (declare (ignore shift))
           (multiple-value-bind (handled result) (browser-key tab name ctrl alt)
             (if handled result (page)))))
        (:mouse-down
         (destructuring-bind (x y &optional (button 1) &rest more) (rest event)
           (declare (ignore more))
           (if (< y (browser-view-top browser))
               (progn (page) (toolbar-click tab x button))
               (let ((was-focused (tab-url-focus tab)))
                 (setf (tab-url-focus tab) nil)
                 (case button
                   ;; the "back" and "forward" mouse buttons
                   (4 (page) (browser-back browser) t)
                   (5 (page) (browser-forward browser) t)
                   (t (or (page) was-focused)))))))
        (t (page))))))

(defun window-event (set event)
  "Handle EVENT of the window showing the tabs of SET.  Returns true when
the window has to be drawn again, and :QUIT when it is to be closed."
  (let* ((tab (tab-set-current set))
         (result (multiple-value-bind (handled result) (tab-strip-event tab event)
                   (if handled result (tab-event tab event)))))
    (case (first event)
      ;; the scripts of the other tabs run too; they all have the window's size
      (:tick (dolist (other (tab-set-tabs set))
               (unless (eq other tab)
                 (browser-run-ready (tab-browser other)))))
      (:resize (dolist (other (tab-set-tabs set))
                 (unless (eq other tab)
                   (browser-resize (tab-browser other) (second event) (third event))))))
    (if (eq result :quit)
        :quit
        (let ((changed (browser-settle (tab-browser tab))))
          ;; what the scripts of the other tabs asked for (a tab that a
          ;; script opened goes to its URL; window.close())
          (dolist (other (tab-set-tabs set))
            (when (and (not (eq other tab)) (browser-pending-p (tab-browser other)))
              (browser-settle (tab-browser other))))
          (cond ((tab-set-quit set) :quit)
                ((not (eq tab (tab-set-current set)))
                 (let ((shown (tab-browser (tab-set-current set))))
                   (browser-cancel-press shown)
                   (browser-settle shown))
                 t)
                (t (or changed result)))))))

(defun run-browser (url &key (width 1280) (height 800) (scripting t))
  "Open a window showing URL and handle its events until it is closed."
  (use-window-profile)
  (let ((set (make-window-tabs :width width :height height :scripting scripting
                               :live-animations t))
        (saved (clairn.platform:current-time-ms)))
    (clairn.platform:run-window
     (lambda (event canvas)
       (let ((result (if (eq (first event) :init)
                         (progn (browser-navigate (tab-browser (tab-set-current set)) url) t)
                         (window-event set event))))
         ;; what changed is saved every few seconds, and when the window closes
         (let ((now (clairn.platform:current-time-ms)))
           (when (or (eq result :quit) (> (- now saved) 2000))
             (setf saved now)
             (clairn.net:save-profile)))
         (cond ((eq result :quit) :quit)
               (result
                (when canvas
                  (let ((tab (tab-set-current set)))
                    (draw-tab tab canvas)
                    (clairn.platform:set-window-title
                     (concat (browser-title (tab-browser tab)) " — Clairn"))))
                t)
               (t nil))))
     :title "Clairn" :width width :height height)
    (clairn.net:save-profile)))
