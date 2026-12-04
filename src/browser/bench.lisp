;;;; Measuring how fast pages open and answer the user (scripts/bench-pages).

(defpackage :clairn/browser/bench
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:*image-cache* #:clear-resource-cache #:page-window)
  (:import-from :clairn/browser/window #:browser-draw #:browser-error #:browser-event
                #:browser-navigate #:browser-page #:browser-run-loop #:browser-settle
                #:browser-user-scrolls #:browser-wait #:browser-window #:element-center
                #:make-browser #:selected-element #:shown-element)
  (:import-from :clairn/dom)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/stages))
(in-package :clairn/browser/bench)

(defun elapsed-ms (start)
  "ms since START (from CLAIRN/STAGES:NOW-MS)."
  (- (clairn/stages:now-ms) start))

(defun bench-frame (browser canvas event)
  "Handle EVENT as the window does and draw the window if it changed."
  (when (browser-event browser event)
    (browser-draw browser canvas)))

(defun bench-op (browser canvas op)
  "Do OP (a string, as the commands of RUN-BROWSER-SCRIPT) the way a user
does and print how long the window took to show its result:
  scroll DY: the frame that answers the wheel, then the mean of the frames
    of the smooth scroll;
  click-on SELECTOR, key NAME, type TEXT: the frame that answers it (and
    the tick after it, for what the scripts did in a task).
focus-on SELECTOR and wait MS are done but not measured."
  (let* ((space (position #\Space op))
         (name (if space (subseq op 0 space) op))
         (rest (if space (strip-ascii-whitespace (subseq op space)) ""))
         (tick '(:tick)))
    (flet ((settle ()
             ;; what the op started goes on to its end, unmeasured
             (browser-run-loop browser :max-ms 1000)
             (bench-frame browser canvas tick))
           (report (label ms &rest more)
             (format t "op ~A ~,2F~{ ~A~}~%" label ms more)))
      (cond
        ((string= name "scroll")
         (let ((start (clairn/stages:now-ms))
               (dy (or (parse-integer rest :junk-allowed t) 400)))
           (bench-frame browser canvas (list :wheel 0 dy))
           (let ((first (elapsed-ms start))
                 (frames 0)
                 (frame-ms 0d0))
             (loop while (browser-user-scrolls browser)
                   repeat 200
                   do (let* ((start (clairn/stages:now-ms))
                             (next (+ start 16)))
                        (bench-frame browser canvas tick)
                        (incf frames)
                        (incf frame-ms (elapsed-ms start))
                        (let ((left (- next (clairn/stages:now-ms))))
                          (when (plusp left) (sleep (/ left 1000))))))
             (report "scroll" first)
             (report "scroll-frame" (if (plusp frames) (/ frame-ms frames) 0d0)
                     (format nil "~D frames" frames))
             (settle))))
        ((member name '("click-on" "key" "type") :test #'string=)
         (let ((events
                 (cond
                   ((string= name "click-on")
                    (let ((element (or (shown-element browser rest)
                                       (selected-element browser rest))))
                      (if (and element (clairn/dom:element-box element))
                          (multiple-value-bind (x y) (element-center browser element)
                            (list (list :mouse-down x y 1 1) (list :mouse-up x y 1)))
                          (progn (format t "op ~A no element~%" name)
                                 (return-from bench-op)))))
                   ((string= name "key")
                    (list (list :key (intern (string-upcase rest) :keyword) nil nil nil)))
                   (t (list (list :text rest)))))
               (start (clairn/stages:now-ms)))
           (dolist (event events) (bench-frame browser canvas event))
           (bench-frame browser canvas tick)
           (report name (elapsed-ms start))
           (settle)))
        ((string= name "focus-on")
         (let ((element (selected-element browser rest)))
           (when (and element (browser-window browser))
             (clairn/script:focus-element (browser-window browser) element))
           (settle)))
        ((string= name "wait")
         (browser-wait browser (or (parse-integer rest :junk-allowed t) 100)))
        (t (format t "op ~A unknown~%" name))))))

(defun bench-page (url &key (runs 5) (width 1280) (height 800) (scripting t) ops)
  "Open URL RUNS times, each time in a new browser with empty caches of
resources and images, as a window would (until its scripts are idle, and
drawn), and do OPS on it (see BENCH-OP).  Prints for each run a line with
the time of each stage of the loading (CLAIRN/STAGES), then a line for
each op."
  (dotimes (run runs)
    (clear-resource-cache)
    (clrhash *image-cache*)
    (let ((canvas (clairn/platform:make-canvas width height))
          (browser (make-browser :width width :height height :scripting scripting))
          (start (clairn/stages:now-ms)))
      (clairn/stages:reset-stage-times)
      (browser-navigate browser url)
      (browser-run-loop browser :max-ms 8000)
      (browser-settle browser)
      (browser-draw browser canvas)
      (let* ((wall (elapsed-ms start))
             (times (clairn/stages:stage-times))
             (busy (loop for (stage ms) on times by #'cddr
                         unless (eq stage :idle) sum ms)))
        (format t "run ~D~{ ~(~A~)=~,1F~} total=~,1F wall=~,1F~@[ error=~S~]~%"
                (1+ run) times busy wall (browser-error browser)))
      (dolist (op ops)
        (bench-op browser canvas op))
      (let ((page (browser-page browser)))
        (when (and page (page-window page))
          (clairn/script:destroy-window (page-window page))))
      (finish-output))))
