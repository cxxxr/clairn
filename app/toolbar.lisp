;;;; The toolbar: back, forward and reload, the URL field (with the zoom at
;;;; its right end) and the tab strip.  The page area of each tab is below
;;;; it (CLAIRN.BROWSER:BROWSER-VIEW-TOP).

(defpackage :clairn-app/toolbar
  (:use :cl :clairn.util)
  (:import-from :clairn/platform)
  (:import-from :clairn.browser
                #:browser-width #:browser-title #:browser-zoom #:browser-hover
                #:browser-can-go-p #:browser-draw)
  (:import-from :clairn-app/tabs
                #:+toolbar-height+ #:tab-browser #:tab-set #:tab-set-tabs #:tab-set-current
                #:tab-url-text #:tab-url-focus #:tab-status)
  (:export #:tab-strip-hit #:draw-tab))

(in-package :clairn-app/toolbar)

(defvar *toolbar-font* nil)

(defun toolbar-font ()
  (or *toolbar-font*
      (setf *toolbar-font* (clairn.platform:open-font '(:sans-serif) 14 400 nil))))

(defun tab-strip-geometry (set width)
  "Where the tabs of SET are drawn in a toolbar WIDTH wide, at its right
when there are two or more: a list of (tab x width)."
  (let ((tabs (tab-set-tabs set)))
    (when (rest tabs)
      (let* ((total (min (* 180 (length tabs)) (floor (* width 11) 20)))
             (each (floor total (length tabs)))
             (start (- width 4 (* each (length tabs)))))
        (loop for tab in tabs
              for i from 0
              collect (list tab (+ start (* i each)) each))))))

(defun url-field-end (set width)
  "The right end of the URL field (the tabs are after it)."
  (let ((geometry (tab-strip-geometry set width)))
    (if geometry
        (- (second (first geometry)) 8)
        (- width 8))))

(defun tab-strip-hit (set width x)
  "The tab at X in the toolbar: (tab . :tab), or (tab . :close) on its ×; or NIL."
  (loop for (tab tx tw) in (tab-strip-geometry set width)
        when (and (<= tx x) (< x (+ tx tw)))
          return (cons tab (if (>= x (+ tx tw -22)) :close :tab))))

(defun draw-tab-strip (set width canvas font baseline)
  (let ((shown (tab-set-current set)))
    (loop for (tab x w) in (tab-strip-geometry set width)
          do (let ((current (eq tab shown))
                   (title (let ((title (browser-title (tab-browser tab))))
                            (if (plusp (length title)) title "新しいタブ"))))
               (if current
                   (clairn.platform:canvas-fill-rect canvas x 4 (- w 2) 28 255 255 255)
                   (clairn.platform:canvas-fill-rect canvas x 4 (- w 2) 28 222 222 226))
               (clairn.platform:canvas-push-clip canvas (+ x 6) 4 (max 1 (- w 32)) 28)
               (let ((shade (if current 20 90)))
                 (clairn.platform:canvas-draw-text canvas font title 0 (length title)
                                                   (+ x 8d0) baseline shade shade shade))
               (clairn.platform:canvas-pop-clip canvas)
               (clairn.platform:canvas-draw-text canvas font "×" 0 1 (+ x w -18d0) baseline
                                                 110 110 110)))))

(defun draw-toolbar (tab canvas)
  (let* ((browser (tab-browser tab))
         (set (tab-set tab))
         (width (browser-width browser))
         (font (toolbar-font))
         (baseline (+ 10d0 (clairn.platform:font-ascent font)))
         (can-back (browser-can-go-p browser -1))
         (can-forward (browser-can-go-p browser 1)))
    (clairn.platform:canvas-fill-rect canvas 0 0 width +toolbar-height+ 240 240 242)
    (clairn.platform:canvas-fill-rect canvas 0 (1- +toolbar-height+) width 1 200 200 204)
    (flet ((button (x label enabled)
             (let ((shade (if enabled 40 170)))
               (clairn.platform:canvas-draw-text canvas font label 0 (length label)
                                                 (+ x 8d0) baseline shade shade shade))))
      (button 4 "◀" can-back)
      (button 36 "▶" can-forward)
      (button 68 "↻" t))
    (draw-tab-strip set width canvas font baseline)
    ;; the URL field (and at its right end the zoom, when it is not 100%)
    (let* ((zoom (browser-zoom browser))
           (label (and (/= zoom 1) (format nil "~D%" (round (* zoom 100)))))
           (label-width (if label (+ 16 (clairn.platform:text-width font label)) 0))
           (x 104) (w (max 50 (- (url-field-end set width) 104 label-width))))
      (when label
        (clairn.platform:canvas-draw-text canvas font label 0 (length label)
                                          (+ x w 8d0) baseline 60 60 60))
      (clairn.platform:canvas-fill-rect canvas x 5 w 26 255 255 255)
      (if (tab-url-focus tab)
          (clairn.platform:canvas-fill-rect canvas x 30 w 2 60 120 220)
          (clairn.platform:canvas-fill-rect canvas x 30 w 1 200 200 204))
      (clairn.platform:canvas-push-clip canvas (+ x 4) 5 (- w 8) 26)
      (let ((text (cond ((tab-url-focus tab) (tab-url-text tab))
                         ((tab-status tab))
                         ((browser-hover browser))
                         (t (tab-url-text tab))))
             (shade (if (or (tab-url-focus tab)
                            (not (or (tab-status tab) (browser-hover browser))))
                        20 110)))
        (clairn.platform:canvas-draw-text canvas font text 0 (length text)
                                          (+ x 8d0) baseline shade shade shade)
        (when (tab-url-focus tab)
          (let ((caret (+ x 8d0 (clairn.platform:text-width font text))))
            (clairn.platform:canvas-fill-rect canvas caret 9 1 18 20 20 20))))
      (clairn.platform:canvas-pop-clip canvas))))

(defun draw-tab (tab canvas)
  "Draw the window showing TAB on CANVAS: its page, then the toolbar."
  (browser-draw (tab-browser tab) canvas)
  (draw-toolbar tab canvas))
