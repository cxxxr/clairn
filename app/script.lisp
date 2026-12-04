;;;; The `open` command with a script: the window without a window.  The
;;;; commands act on the tab that is shown, as a user does.

(defpackage :clairn-app/script
  (:use :cl :clairn/util)
  (:import-from :clairn/browser
                #:browser-page #:browser-url #:browser-navigate #:browser-run-loop
                #:browser-script-command #:browser-record-frames)
  (:import-from :clairn-app/tabs
                #:tab-browser #:tab-downloads #:tab-set-tabs #:tab-set-current
                #:make-window-tabs #:show-tab #:close-tab)
  (:import-from :clairn-app/window #:window-event)
  (:import-from :clairn-app/toolbar #:draw-tab)
  (:export #:run-browser-script))

(in-package :clairn-app/script)

(defun print-new-downloads (tab printed)
  "Print the paths of the files TAB saved after the first PRINTED; how many it saved."
  (let ((downloads (tab-downloads tab)))
    (dolist (path (reverse (subseq downloads 0 (- (length downloads) printed))))
      (format t "downloaded ~A~%" path))
    (length downloads)))

(defun run-browser-script (url commands &key (width 1280) (height 800) (scripting t))
  "Drive a browser without a window: go to URL, then run COMMANDS, a list
of strings: those of CLAIRN/BROWSER:BROWSER-SCRIPT-COMMAND, and
  record-frames on|off: after each command, print the pictures the window
  would show while the scripts run (see BROWSER-RECORD-FRAMES)
the tabs (the commands act on the tab that is shown):
  print-tabs | switch-tab N (from 1) | close-tab
Returns the browser of the first tab."
  (let* ((set (make-window-tabs :width width :height height :scripting scripting))
         (start-tab (tab-set-current set))
         (frames nil)
         (step 0)
         (printed 0))                   ; the downloads printed
    (browser-navigate (tab-browser start-tab) url)
    (browser-run-loop (tab-browser start-tab) :max-ms 8000)
    (setf printed (print-new-downloads start-tab printed))
    (dolist (command commands)
      (incf step)
      (let* ((tab (tab-set-current set))
             (browser (tab-browser tab))
             (page-before (browser-page browser))
             (space (position #\Space command))
             (name (if space (subseq command 0 space) command))
             (rest (if space (strip-ascii-whitespace (subseq command space)) ""))
             (numbers (mapcar (lambda (s) (parse-integer s :junk-allowed t))
                              (split-ascii-whitespace rest))))
        (cond
          ((string= name "print-tabs")
           ;; tabs N, then a line for each: * for the one shown, its URL
           (let ((tabs (tab-set-tabs set)))
             (format t "tabs ~D~%" (length tabs))
             (loop for other in tabs
                   for i from 1
                   do (format t "tab ~D~A ~A~%" i (if (eq other tab) " *" "")
                              (browser-url (tab-browser other))))))
          ((string= name "switch-tab")
           (let ((other (and (first numbers) (nth (1- (first numbers)) (tab-set-tabs set)))))
             (if other (show-tab other) (format t "no tab ~A~%" rest))))
          ((string= name "close-tab") (close-tab tab))
          ((string= name "record-frames") (setf frames (string= rest "on")))
          ((browser-script-command browser command
                                   :event-fn (lambda (browser event)
                                               (declare (ignore browser))
                                               (window-event set event))
                                   :draw-fn (lambda (browser canvas)
                                              (declare (ignore browser))
                                              (draw-tab tab canvas))))
          (t (format t "unknown command ~A~%" command)))
        (when (and frames
                   (member name '("click" "click-on" "dblclick-on" "hover-on" "scroll" "hscroll"
                                  "key" "back" "forward" "type")
                           :test #'string=))
          (browser-record-frames browser step))
        ;; (then until the scripts are idle, as long as for the first page
        ;; when the command loaded another: the next command sees the page
        ;; when it is built, as the frames did not wait for what is in flight)
        (let ((shown (tab-browser (tab-set-current set))))
          (browser-run-loop shown :max-ms (if (eq page-before (browser-page shown)) 3000 8000)))
        (when (eq tab (tab-set-current set))
          (setf printed (print-new-downloads tab printed)))))
    (tab-browser start-tab)))
