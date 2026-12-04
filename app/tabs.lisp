;;;; The tabs of the window.  A tab has a browsing context of the core
;;;; (CLAIRN/BROWSER:BROWSER) and what the toolbar shows of it: the text of
;;;; the URL field, the downloads.  The tabs answer what the pages ask of
;;;; the application (CLAIRN/BROWSER:EMBEDDER): window.open, a link to
;;;; another target, window.close, a file to save, a link clicked with
;;;; Ctrl or the middle button.

(defpackage :clairn-app/tabs
  (:use :cl :clairn/util)
  (:import-from :clairn/platform) (:import-from :clairn/script)
  (:import-from :clairn/browser
                #:make-browser #:make-embedder #:browser-width #:browser-height
                #:browser-scripting #:browser-live-animations #:browser-navigate
                #:browser-navigate-soon #:browser-url #:browser-script-context #:browser-discard
                #:browser-name #:browser-closed-p #:browser-back #:browser-forward)
  (:import-from :clairn-app/zoom #:url-zoom #:zoom-key-command)
  (:import-from :clairn-app/downloads #:save-to-downloads)
  (:export #:+toolbar-height+ #:tab #:tab-p #:tab-browser #:tab-set #:tab-url-text
           #:tab-url-focus #:tab-status #:tab-downloads #:tab-opener
           #:tab-set-tabs #:tab-set-current #:tab-set-quit #:make-window-tabs
           #:tab-list #:open-tab #:open-tab-for-page #:find-tab-named #:show-tab
           #:close-tab #:switch-tab #:new-tab))

(in-package :clairn-app/tabs)

(defconstant +toolbar-height+ 36
  "The height of the toolbar: the page area of each tab starts below it.")

(defstruct tab-set
  (tabs '())                 ; the tabs in the order they are shown
  (current nil)              ; the tab that is shown
  (quit nil))                ; true: the last tab was closed (the window closes)

(defstruct tab
  (browser nil)              ; its browsing context (CLAIRN/BROWSER:BROWSER)
  (set nil)                  ; the TAB-SET it is in
  (opener nil)               ; the tab that opened it, or NIL
  (url-text "")              ; the text of the URL field
  (url-focus nil)            ; true: the keys go to the URL field
  (status nil)               ; text shown in the toolbar while something happens
  (downloads '()))           ; the paths of the files saved, newest first

(defun tab-list (tab)
  "The tabs TAB is in, in their order."
  (tab-set-tabs (tab-set tab)))

(defun link-click-tab (browser &key middle ctrl shift alt meta)
  "How a link clicked with the middle button or modifier keys opens, as
Chrome: the middle button or Ctrl (or Meta) in a tab in the background,
Shift (also with them) in a tab in front (Chrome: a new window)."
  (declare (ignore browser alt))
  (cond (middle (if shift :foreground :background))
        (shift :foreground)
        ((or ctrl meta) :background)))

(defun tab-embedder (tab)
  "What the page of TAB asks of the application, answered by the tabs."
  (make-embedder
   :open-fn (lambda (browser url &rest keys)
              (declare (ignore browser))
              (tab-browser (apply #'open-tab-for-page tab url keys)))
   :find-fn (lambda (browser name)
              (declare (ignore browser))
              (let ((found (find-tab-named tab name)))
                (and found (tab-browser found))))
   :focus-fn (lambda (browser) (declare (ignore browser)) (show-tab tab))
   :close-fn (lambda (browser) (declare (ignore browser)) (close-tab tab))
   :download-fn (lambda (browser response suggested)
                  (declare (ignore browser))
                  (let ((path (save-to-downloads response suggested)))
                    (push path (tab-downloads tab))
                    path))
   :link-click-fn #'link-click-tab
   :url-changed-fn (lambda (browser) (setf (tab-url-text tab) (browser-url browser)))
   :zoom-fn (lambda (browser url) (declare (ignore browser)) (url-zoom url))
   :key-fn (lambda (browser name ctrl alt shift)
             ;; the keys the page did not take: Ctrl+plus zooms, Backspace
             ;; goes back and Shift+Backspace forward
             (cond ((zoom-key-command browser name ctrl alt))
                   ((eq name :backspace)
                    (if shift (browser-forward browser) (browser-back browser))
                    t)))
   :contexts-fn (lambda (browser)
                  (declare (ignore browser))
                  (mapcar #'tab-browser (tab-list tab)))))

(defun make-tab-in (set &key (width 1280) (height 800) scripting live-animations opener)
  (let ((tab (make-tab :set set :opener opener)))
    (setf (tab-browser tab)
          (make-browser :width width :height height :scripting scripting
                        :live-animations live-animations
                        :view-top +toolbar-height+ :embedder (tab-embedder tab)))
    tab))

(defun make-window-tabs (&key (width 1280) (height 800) scripting live-animations)
  "The tabs of a new window: one empty tab, shown."
  (let* ((set (make-tab-set))
         (tab (make-tab-in set :width width :height height :scripting scripting
                               :live-animations live-animations)))
    (setf (tab-set-tabs set) (list tab)
          (tab-set-current set) tab)
    set))

(defun find-tab-named (tab name)
  "The open tab whose window.name is NAME, of those TAB is in, or NIL."
  (and (plusp (length name))
       (find-if (lambda (other)
                  (and (string= (browser-name (tab-browser other)) name)
                       (not (browser-closed-p (tab-browser other)))))
                (tab-list tab))))

(defun show-tab (tab)
  "Show TAB (window.focus(), a link to a named tab, the tab strip)."
  (let ((set (tab-set tab)))
    (when (member tab (tab-set-tabs set))
      (setf (tab-set-current set) tab)
      (clairn/platform:schedule-tick 0))))

(defun open-tab (tab &key background (opener tab))
  "A new empty tab next to TAB (after those it opened before, as Chrome);
it is shown unless BACKGROUND."
  (let* ((set (tab-set tab))
         (browser (tab-browser tab))
         (new (make-tab-in set :width (browser-width browser) :height (browser-height browser)
                               :scripting (browser-scripting browser)
                               :live-animations (browser-live-animations browser)
                               :opener opener))
         (tabs (tab-set-tabs set))
         (at (1+ (or (position tab tabs) (1- (length tabs))))))
    (loop while (and (< at (length tabs)) (eq (tab-opener (nth at tabs)) tab))
          do (incf at))
    (setf (tab-set-tabs set) (append (subseq tabs 0 at) (list new) (nthcdr at tabs)))
    (unless background (setf (tab-set-current set) new))
    new))

(defun open-tab-for-page (tab url &rest request
                          &key (name "") opener background referrer &allow-other-keys)
  "A page of TAB opens URL in a new tab (a link, a form, window.open).
NAME: its window.name; OPENER: the clairn/script window that opened it
(NIL: noopener); REQUEST: the method, body and content type of a form.
As Chrome, the tab first has an empty document (about:blank, which a
script that opened it may use at once), then goes to URL."
  (let* ((new (open-tab tab :background background))
         (browser (tab-browser new))
         (context (browser-script-context browser))
         (request (loop for (k v) on request by #'cddr
                        unless (member k '(:name :opener :background :referrer))
                          append (list k v))))
    (setf (clairn/script:context-name context) name
          (clairn/script:context-opener context) opener)
    (cond ((not (browser-scripting browser))
           (apply #'browser-navigate browser url :referrer referrer request))
          (t
           (browser-navigate browser "about:blank")
           (unless (string= url "about:blank")
             (apply #'browser-navigate-soon browser url :replace t :referrer referrer request))))
    new))

(defun close-tab (tab)
  "Close TAB; the tab that opened it is shown, else the one to its right, else
the one to its left.  Closing the last tab closes the window (:QUIT)."
  (let* ((set (tab-set tab))
         (tabs (tab-set-tabs set))
         (at (position tab tabs)))
    (cond
      ((null at) nil)
      ((null (rest tabs))
       (setf (tab-set-quit set) t)
       :quit)
      (t
       (browser-discard (tab-browser tab))
       (setf (tab-set-tabs set) (remove tab tabs))
       (when (eq (tab-set-current set) tab)
         (setf (tab-set-current set)
               (let ((opener (tab-opener tab)))
                 (if (and opener (member opener (tab-set-tabs set)))
                     opener
                     (or (nth at (tab-set-tabs set)) (nth (1- at) (tab-set-tabs set)))))))
       (setf (tab-opener tab) nil)
       t))))

(defun switch-tab (set delta)
  "Show the tab DELTA places from the one that is shown (wrapping around)."
  (let* ((tabs (tab-set-tabs set))
         (at (position (tab-set-current set) tabs)))
    (when (and at (rest tabs))
      (show-tab (nth (mod (+ at delta) (length tabs)) tabs))
      t)))

(defun new-tab (set)
  "Ctrl+T: an empty tab at the end, its URL field ready for typing."
  (let ((tab (open-tab (car (last (tab-set-tabs set))) :opener nil)))
    (browser-navigate (tab-browser tab) "about:blank")
    (setf (tab-url-focus tab) t (tab-url-text tab) "")
    tab))
