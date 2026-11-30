;;;; What the core asks the application (docs/architecture.md).
;;;;
;;;; A BROWSER is one browsing context: its page, history, scrolling, zoom,
;;;; selection and input.  It knows nothing of tabs or of a toolbar.  When a
;;;; page asks for something outside the context (window.open, a link to
;;;; another target, window.close, a file saved), the core calls the
;;;; closures of the EMBEDDER the application gave the browser.

(in-package :clairn.browser)

(export '(embedder make-embedder embedder-p browser-embedder browser-view-top))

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
  ;; (browser path): the page saved a file at PATH
  (download-fn nil)
  ;; (browser): the URL that is shown changed (navigation, history)
  (url-changed-fn nil))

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

(defun note-download (browser path)
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-download-fn embedder))))
    (when fn (funcall fn browser path))))

(defun note-url-changed (browser)
  (let* ((embedder (browser-embedder browser))
         (fn (and embedder (embedder-url-changed-fn embedder))))
    (when fn (funcall fn browser))))
