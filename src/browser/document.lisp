;;;; Documents built in Lisp (docs/gui-engine.md 5.2).
;;;;
;;;; A program that draws its own screen with Clairn (a GUI) does not
;;;; navigate: it builds a document with clairn.dom, shows it in a BROWSER
;;;; (BROWSER-SHOW-DOCUMENT) and changes it in Lisp.  The page gets a window
;;;; whose scripts do not run, so that what the user does goes through the
;;;; same dispatch and default actions as on the Web; its listeners are
;;;; Lisp functions (clairn.script:add-lisp-listener).  The changes of the
;;;; tree mark the page dirty as those of scripts do, and BROWSER-SETTLE
;;;; brings it up to date.
;;;;
;;;; The style sheets of the application (BROWSER-SET-APP-SHEETS) come before
;;;; those of the document: a user's sheet given after them overrides them.

(defpackage :clairn/browser/document
  (:use :cl :clairn.util)
  (:import-from :clairn/browser/loader #:collect-stylesheets #:make-page #:page-data
                #:page-document #:page-engine #:page-height #:page-sheets-dirty #:page-url
                #:page-width #:page-window)
  (:import-from :clairn/browser/scripting #:attach-scriptless-window #:request-redraw)
  (:import-from :clairn/browser/window #:*cache-left-page* #:browser-error #:browser-history
                #:browser-hover #:browser-index #:browser-page #:browser-scroll-x #:browser-scroll-y
                #:install-page-hooks #:leave-page #:prepare-page #:view-height #:view-width)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/html)
  (:import-from :clairn/url)
  (:export #:browser-app-sheets #:browser-document #:browser-set-app-sheets #:browser-show-document
           #:browser-window-of-page #:make-blank-document))
(in-package :clairn/browser/document)

(defun make-blank-document (&key (url "about:blank"))
  "A new document in no-quirks mode with an empty head and body."
  (let ((document (clairn.html:parse-html "<!DOCTYPE html><html><head></head><body></body></html>"
                                          :url (if (stringp url) (clairn.url:parse-url url) url))))
    document))

(defun as-stylesheet (sheet &optional base-url)
  "SHEET, or the CSS text SHEET parsed: its relative URLs (url(logo.png))
are those of the page, BASE-URL."
  (if (stringp sheet)
      (if base-url
          (clairn.css:parse-stylesheet sheet :url base-url)
          (clairn.css:parse-stylesheet sheet))
      sheet))

(defun page-app-sheets (page)
  (getf (page-data page) :app-sheets))

(defun browser-document (browser)
  "The document shown in BROWSER, or NIL."
  (let ((page (browser-page browser)))
    (and page (page-document page))))

(defun browser-window-of-page (browser)
  "The clairn.script window of the page of BROWSER (for ADD-LISP-LISTENER), or NIL."
  (let ((page (browser-page browser)))
    (and page (page-window page))))

(defun browser-app-sheets (browser)
  "The style sheets of the application in the page of BROWSER."
  (let ((page (browser-page browser)))
    (and page (page-app-sheets page))))

(defun browser-set-app-sheets (browser sheets)
  "Make SHEETS (style sheets of clairn.css, or CSS texts, which are parsed)
the style sheets of the application in the page of BROWSER, in place of
those it had (the URLs in the texts are relative to the page's).  The
styles are computed again at the next BROWSER-SETTLE.  The parsed sheets."
  (let* ((page (browser-page browser))
         (sheets (mapcar (lambda (sheet) (as-stylesheet sheet (and page (page-url page))))
                         sheets)))
    (when page
      (setf (getf (page-data page) :app-sheets) sheets
            (page-sheets-dirty page) t)
      (request-redraw page))
    sheets))

(defun browser-show-document (browser document &key (url "about:blank") app-sheets)
  "Show DOCUMENT, a document of clairn.dom built by the program, in BROWSER
in place of its page, without fetching anything (style sheets that it
links to are fetched).  APP-SHEETS: the style sheets of the application
(see BROWSER-SET-APP-SHEETS).  The history has this one entry.  The page."
  (let* ((url (if (stringp url) (clairn.url:parse-url url) url))
         (sheets (mapcar (lambda (sheet) (as-stylesheet sheet url)) app-sheets))
         (page (make-page :url url :document document :width (view-width browser)
                          :height (view-height browser) :encoding "UTF-8"
                          ;; (:shown-document: no file dropped on it is opened)
                          :data (list :app-sheets sheets :shown-document t))))
    (setf (clairn.dom:document-url document) url)
    (setf (page-engine page)
          (clairn.css:make-style-engine document
                                        :author-sheets (append sheets (collect-stylesheets document))
                                        :width (page-width page) :height (page-height page)))
    (let ((current (browser-page browser)))
      (when current
        (let ((*cache-left-page* nil))
          (leave-page browser current))))
    (attach-scriptless-window page)
    (setf (page-sheets-dirty page) t)
    (install-page-hooks browser page)
    (setf (browser-page browser) page
          (browser-scroll-x browser) 0d0
          (browser-scroll-y browser) 0d0
          (browser-error browser) nil
          (browser-hover browser) nil)
    (let ((history (browser-history browser)))
      (setf (fill-pointer history) 0)
      (vector-push-extend (list (clairn.url:url-string url) 0d0 nil page 0d0 nil) history)
      (setf (browser-index browser) 0))
    (prepare-page browser page)
    page))
