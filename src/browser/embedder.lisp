;;;; What the core asks the application (docs/architecture.md).
;;;;
;;;; A BROWSER is one browsing context: its page, history, scrolling, zoom,
;;;; selection and input.  It knows nothing of tabs or of a toolbar.  When a
;;;; page or the user asks for something outside the context (window.open,
;;;; a link to another target, window.close, a file to save, a link clicked
;;;; with a modifier key), the core calls the closures of the EMBEDDER the
;;;; application gave the browser.

(defpackage :clairn/browser/embedder
  (:use :cl :clairn/util)
  (:export #:*default-embedder* #:embedder #:embedder-p #:make-embedder #:note-url-changed
           #:related-contexts #:request-close #:request-download #:request-find #:request-focus
           #:request-key #:request-link-click #:request-open #:request-zoom)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; window.lisp (which import them from here).
  (:export #:browser-embedder #:browser-view-top))
(in-package :clairn/browser/embedder)

(defstruct embedder
  ;; (browser url &rest keys) -> the new browser, or NIL: window.open, a
  ;; link to a new target.  KEYS: :name, :opener, :background, :referrer
  ;; and those of a form (:method, :body, :content-type)
  (open-fn nil)
  ;; (browser name) -> the browser of that window.name, or NIL
  (find-fn nil)
  ;; (browser): show it (window.focus(), a link to a named target)
  (focus-fn nil)
  ;; (browser): window.close()
  (close-fn nil)
  ;; (browser response suggested) -> the path saved to, or NIL: the page
  ;; or one of its frames got a file to save (a download; SUGGESTED: the
  ;; download attribute of the link, or NIL).  The application chooses
  ;; where (SAVE-DOWNLOAD); without it the file is not saved
  (download-fn nil)
  ;; (browser &key middle ctrl shift alt meta) -> NIL, :background or
  ;; :foreground: the user clicked a link with the middle button (MIDDLE)
  ;; or with modifier keys; NIL follows it as a click does (a middle click:
  ;; nothing), else it opens in a new browsing context (OPEN-FN with
  ;; :background true for :background)
  (link-click-fn nil)
  ;; (browser): the URL that is shown changed (navigation, history)
  (url-changed-fn nil)
  ;; (browser url) -> the zoom to show the page at URL with, or NIL (the
  ;; zoom BROWSER has): the zoom kept for its site
  (zoom-fn nil)
  ;; (browser name ctrl alt shift) -> true when the application took the
  ;; key: a key that the page did not take (its shortcuts, as Ctrl+plus)
  (key-fn nil)
  ;; (browser) -> the browsing contexts whose scripts run with those of
  ;; BROWSER without a window (BROWSER-RUN-LOOP), BROWSER among them
  (contexts-fn nil))

(defvar *default-embedder* nil
  "The embedder of the browsers made without one.")

(defun request-open (browser url &rest keys)
  "The page of BROWSER opens URL in a new browsing context: the new browser, or NIL."
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-open-fn embedder))))
    (and fn (apply fn browser url keys))))

(defun request-find (browser name)
  "The browser whose window.name is NAME, of those the application has, or NIL."
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-find-fn embedder))))
    (and fn (funcall fn browser name))))

(defun request-focus (browser)
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-focus-fn embedder))))
    (when fn (funcall fn browser))))

(defun request-close (browser)
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-close-fn embedder))))
    (when fn (funcall fn browser))))

(defun request-download (browser response suggested)
  "The page of BROWSER got the file RESPONSE to save: the path the application saved it to, or NIL."
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-download-fn embedder))))
    (and fn (funcall fn browser response suggested))))

(defun request-link-click (browser &rest keys &key middle ctrl shift alt meta)
  "How a link that the user clicked in BROWSER with the middle button or
modifier keys opens: NIL (as a click), :background or :foreground (a new
browsing context)."
  (declare (ignore middle ctrl shift alt meta))
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-link-click-fn embedder))))
    (and fn (apply fn browser keys))))

(defun note-url-changed (browser)
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-url-changed-fn embedder))))
    (when fn (funcall fn browser))))

(defun request-zoom (browser url)
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-zoom-fn embedder))))
    (and fn (funcall fn browser url))))

(defun request-key (browser name ctrl alt shift)
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-key-fn embedder))))
    (and fn (funcall fn browser name ctrl alt shift))))

(defun related-contexts (browser)
  "BROWSER and the browsing contexts whose scripts run with its own."
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-contexts-fn embedder))))
    (or (and fn (funcall fn browser)) (list browser))))
