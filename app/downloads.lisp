;;;; Where the downloads are saved.  The core gives the application each
;;;; file that a page asks to save (EMBEDDER-DOWNLOAD-FN); the tabs save it
;;;; here (CLAIRN.BROWSER:SAVE-DOWNLOAD) and list it.

(defpackage :clairn-app/downloads
  (:use :cl :clairn.util)
  (:import-from :clairn/platform)
  (:import-from :clairn.browser #:save-download)
  (:export #:*downloads-directory* #:downloads-directory #:save-to-downloads))

(in-package :clairn-app/downloads)

(defvar *downloads-directory* nil
  "When true, the directory where downloads are saved (for tests).")

(defun downloads-directory ()
  "Where downloads are saved: *DOWNLOADS-DIRECTORY*, $CLAIRN_DOWNLOADS, else
~/Downloads (a string ending in /)."
  (let ((dir (or *downloads-directory*
                 (let ((d (clairn.platform:getenv "CLAIRN_DOWNLOADS")))
                   (and d (plusp (length d)) d))
                 (let ((home (clairn.platform:getenv "HOME")))
                   (and home (plusp (length home)) (concat home "/Downloads")))
                 "Downloads")))
    (if (string-suffix-p "/" dir) dir (concat dir "/"))))

(defun save-to-downloads (response suggested)
  "Save the file RESPONSE (SUGGESTED: the download attribute of the link) in
the downloads directory: the path saved to."
  (save-download response (downloads-directory) suggested))
