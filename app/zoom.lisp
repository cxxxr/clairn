;;;; The zoom of each site (Chrome: Ctrl+plus, Ctrl+minus, Ctrl+0).
;;;;
;;;; The core shows a page at the zoom that the application gives for its
;;;; URL (EMBEDDER-ZOOM-FN).  Each host keeps its zoom, and the profile keeps
;;;; them between runs.

(defpackage :clairn-app/zoom
  (:use :cl :clairn/util)
  (:import-from :clairn/net) (:import-from :clairn/url)
  (:import-from :clairn/browser
                #:browser-page #:browser-zoom #:browser-set-zoom #:page-url)
  (:export #:*zoom-levels* #:*host-zooms* #:url-zoom #:set-site-zoom #:zoom-step
           #:zoom-key-command))

(in-package :clairn-app/zoom)

(defparameter *zoom-levels*
  (list 0.25d0 (/ 1d0 3) 0.5d0 (/ 2d0 3) 0.75d0 0.8d0 0.9d0 1d0 1.1d0 1.25d0 1.5d0
        1.75d0 2d0 2.5d0 3d0 4d0 5d0)
  "The zooms that Ctrl+plus and Ctrl+minus go through (Chrome's).")

(defvar *host-zooms* nil
  "host -> its zoom when it is not 1 (an EQUAL hash table), or NIL before
it is loaded from the profile.")

(defparameter *zoom-header* "clairn zoom 1")

(defun nearest-zoom-level (zoom)
  (let ((best 1d0))
    (dolist (level *zoom-levels* best)
      (when (< (abs (- level zoom)) (abs (- best zoom)))
        (setf best level)))))

(defun host-zooms ()
  (or *host-zooms*
      (let ((table (make-hash-table :test 'equal))
            (dir (clairn/net:profile-directory)))
        (when dir
          ;; records: host, zoom in thousandths
          (dolist (record (clairn/net:read-records (concat dir "zoom") *zoom-header*))
            (let ((n (and (second record) (parse-integer (second record) :junk-allowed t))))
              (when (and n (plusp n))
                (setf (gethash (first record) table) (nearest-zoom-level (/ n 1000d0)))))))
        (setf *host-zooms* table))))

(defun save-zooms (dir)
  (let ((records '()))
    (maphash (lambda (host zoom)
               (push (list host (princ-to-string (round (* zoom 1000)))) records))
             (host-zooms))
    (clairn/net:write-records (concat dir "zoom") *zoom-header*
                              (sort records #'string< :key #'first))))

(clairn/net:register-profile-part "zoom" 'save-zooms)

(defun zoom-key (url)
  "What the zoom of the page at URL is kept under: its host (\"\" for none)."
  (or (and url (clairn/url:url-host url)) ""))

(defun url-zoom (url)
  "The zoom of the pages at URL (EMBEDDER-ZOOM-FN)."
  (gethash (zoom-key url) (host-zooms) 1d0))

(defun set-site-zoom (browser zoom)
  "Zoom the page that is shown, and the other pages of its host, to ZOOM.  True."
  (let ((zoom (coerce zoom 'double-float))
        (page (browser-page browser)))
    (when page
      (let ((key (zoom-key (page-url page))))
        (unless (= zoom (gethash key (host-zooms) 1d0))
          (if (= zoom 1)
              (remhash key (host-zooms))
              (setf (gethash key (host-zooms)) zoom))
          (clairn/net:profile-changed "zoom"))))
    (browser-set-zoom browser zoom)))

(defun zoom-step (browser direction)
  "Zoom in (DIRECTION 1) or out (-1) to the next of *ZOOM-LEVELS*.  True."
  (let* ((zoom (browser-zoom browser))
         (next (if (plusp direction)
                   (find-if (lambda (level) (> level (+ zoom 1d-6))) *zoom-levels*)
                   (find-if (lambda (level) (< level (- zoom 1d-6))) *zoom-levels*
                            :from-end t))))
    (set-site-zoom browser (or next zoom))))

(defun zoom-key-command (browser name ctrl alt)
  "Ctrl+plus (or Ctrl+=), Ctrl+minus, Ctrl+0: zoom.  True when NAME was one."
  (when (and ctrl (not alt))
    (case name
      ((:|=| :|+|) (zoom-step browser 1))
      (:|-| (zoom-step browser -1))
      (:|0| (set-site-zoom browser 1d0))
      (t nil))))
