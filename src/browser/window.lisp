;;;; The browser window: a toolbar, the page, scrolling, links and history.
;;;;
;;;; This file knows nothing of the platform: BROWSER-EVENT takes events
;;;; (lists such as (:wheel dx dy) or (:mouse-down x y button)) and
;;;; BROWSER-DRAW draws on a canvas.  CLAIRN.PLATFORM:RUN-WINDOW feeds it.

(in-package :clairn.browser)

(export '(browser make-browser browser-page browser-navigate browser-back browser-forward
          browser-reload browser-event browser-draw browser-scroll-y browser-url
          browser-width browser-height run-browser run-browser-script browser-title))

(defconstant +toolbar-height+ 36)

(defstruct browser
  (page nil)
  (history (make-array 8 :adjustable t :fill-pointer 0))   ; entries: (url-string . scroll-y)
  (index -1)
  (scroll-y 0d0)
  (width 1280)
  (height 800)
  (url-text "")
  (url-focus nil)
  (status nil)               ; text shown in the toolbar while something happens
  (hover nil)                ; URL of the link under the pointer
  (error nil))

(defun browser-url (browser)
  (let ((page (browser-page browser)))
    (if page (clairn.url:url-string (page-url page)) "")))

(defun browser-title (browser)
  (let ((page (browser-page browser)))
    (if page
        (let ((title (clairn.dom:document-title (page-document page))))
          (if (plusp (length title)) title (browser-url browser)))
        "Clairn")))

(defun page-area-height (browser)
  (max 1 (- (browser-height browser) +toolbar-height+)))

(defun content-height (browser)
  (let ((boxes (and (browser-page browser) (page-boxes (browser-page browser)))))
    (if boxes (clairn.layout:box-scroll-height boxes) 0d0)))

(defun max-scroll (browser)
  (max 0d0 (- (content-height browser) (page-area-height browser))))

(defun set-scroll (browser y)
  (let ((new (max 0d0 (min (max-scroll browser) (coerce y 'double-float)))))
    (unless (= new (browser-scroll-y browser))
      (setf (browser-scroll-y browser) new)
      t)))

;;; ---- loading

(defun prepare-page (browser page)
  "Images, layout and display list of PAGE for the window's size."
  (setf (page-width page) (browser-width browser)
        (page-height page) (page-area-height browser))
  (clairn.css:engine-set-viewport (page-engine page) (page-width page) (page-height page))
  (restyle-page page)
  (load-images page)
  (layout-page page)
  (paint-page page)
  page)

(defun scroll-to-fragment (browser fragment)
  "Scroll to the element whose id (or the anchor whose name) is FRAGMENT."
  (let* ((page (browser-page browser))
         (document (page-document page))
         (name (clairn.url:percent-decode-to-string fragment))
         (target (or (clairn.dom:get-element-by-id document name)
                     (clairn.dom:find-element
                      document
                      (lambda (e) (and (string= (clairn.dom:element-local-name e) "a")
                                       (equal (clairn.dom:get-attribute e "name") name)))))))
    (cond (target
           (multiple-value-bind (x y) (clairn.layout:element-rect target)
             (declare (ignore x))
             (set-scroll browser y)))
          ((zerop (length name)) (set-scroll browser 0d0)))))

(defun browser-load (browser url-string scroll-y)
  "Show the page at URL-STRING.  True when it could be loaded."
  (handler-case
      (let* ((url (or (clairn.url:parse-url url-string)
                      (error "~S is not a URL" url-string)))
             (current (browser-page browser)))
        (cond
          ((and current (clairn.url:url-fragment url)
                (clairn.url:url-equal url (page-url current) :fragment nil))
           ;; the same document: only scroll
           (setf (page-url current) url))
          (t
           (let ((page (load-page url :width (browser-width browser)
                                      :height (page-area-height browser))))
             (when (clairn.url:url-fragment url)
               (setf (clairn.url:url-fragment (page-url page)) (clairn.url:url-fragment url)))
             (setf (browser-page browser) page)
             (prepare-page browser page))))
        (setf (browser-scroll-y browser) 0d0
              (browser-error browser) nil
              (browser-hover browser) nil
              (browser-url-text browser) (browser-url browser))
        (if scroll-y
            (set-scroll browser scroll-y)
            (when (clairn.url:url-fragment url)
              (scroll-to-fragment browser (clairn.url:url-fragment url))))
        t)
    (error (e)
      (setf (browser-error browser) (format nil "~A" e))
      nil)))

(defun remember-scroll (browser)
  (let ((index (browser-index browser)))
    (when (<= 0 index (1- (length (browser-history browser))))
      (setf (cdr (aref (browser-history browser) index)) (browser-scroll-y browser)))))

(defun browser-navigate (browser url-string)
  "Go to URL-STRING, adding it to the history."
  (remember-scroll browser)
  (when (browser-load browser url-string nil)
    (let ((history (browser-history browser)))
      (setf (fill-pointer history) (1+ (browser-index browser)))
      (vector-push-extend (cons (browser-url browser) 0d0) history)
      (setf (browser-index browser) (1- (length history))))
    t))

(defun browser-go (browser delta)
  (let* ((history (browser-history browser))
         (index (+ (browser-index browser) delta)))
    (when (<= 0 index (1- (length history)))
      (remember-scroll browser)
      (let ((entry (aref history index)))
        (when (browser-load browser (car entry) (cdr entry))
          (setf (browser-index browser) index)
          t)))))

(defun browser-back (browser) (browser-go browser -1))
(defun browser-forward (browser) (browser-go browser 1))

(defun browser-reload (browser)
  (when (browser-page browser)
    (let ((url (browser-url browser)) (scroll (browser-scroll-y browser)))
      (clear-resource-cache)
      (setf (browser-page browser) nil)
      (browser-load browser url scroll))))

(defun browser-resize (browser width height)
  (setf (browser-width browser) (max 100 width)
        (browser-height browser) (max 100 height))
  (when (browser-page browser)
    (prepare-page browser (browser-page browser))
    (set-scroll browser (browser-scroll-y browser)))
  t)

;;; ---- links

(defun link-at (browser x y)
  "The URL string of the link at the window position X, Y, or NIL."
  (let ((page (browser-page browser)))
    (when (and page (page-boxes page) (>= y +toolbar-height+))
      (let ((node (clairn.layout:hit-test (page-boxes page) x
                                          (+ (- y +toolbar-height+)
                                             (browser-scroll-y browser)))))
        (do ((n node (clairn.dom:node-parent n)))
            ((null n) nil)
          (when (and (clairn.dom:element-p n)
                     (member (clairn.dom:element-local-name n) '("a" "area") :test #'string=)
                     (clairn.dom:get-attribute n "href"))
            (let ((url (resolve-url (page-document page) (clairn.dom:get-attribute n "href"))))
              (return (and url (clairn.url:url-string url))))))))))

;;; ---- drawing

(defvar *ui-font* nil)

(defun ui-font ()
  (or *ui-font*
      (setf *ui-font* (clairn.platform:open-font '(:sans-serif) 14 400 nil))))

(defun draw-toolbar (browser canvas)
  (let* ((width (browser-width browser))
         (font (ui-font))
         (baseline (+ 10d0 (clairn.platform:font-ascent font)))
         (can-back (> (browser-index browser) 0))
         (can-forward (< (browser-index browser) (1- (length (browser-history browser))))))
    (clairn.platform:canvas-fill-rect canvas 0 0 width +toolbar-height+ 240 240 242)
    (clairn.platform:canvas-fill-rect canvas 0 (1- +toolbar-height+) width 1 200 200 204)
    (flet ((button (x label enabled)
             (let ((shade (if enabled 40 170)))
               (clairn.platform:canvas-draw-text canvas font label 0 (length label)
                                                 (+ x 8d0) baseline shade shade shade))))
      (button 4 "◀" can-back)
      (button 36 "▶" can-forward)
      (button 68 "↻" t))
    ;; the URL field
    (let ((x 104) (w (max 50 (- width 112))))
      (clairn.platform:canvas-fill-rect canvas x 5 w 26 255 255 255)
      (if (browser-url-focus browser)
          (clairn.platform:canvas-fill-rect canvas x 30 w 2 60 120 220)
          (clairn.platform:canvas-fill-rect canvas x 30 w 1 200 200 204))
      (clairn.platform:canvas-push-clip canvas (+ x 4) 5 (- w 8) 26)
      (let* ((text (cond ((browser-url-focus browser) (browser-url-text browser))
                         ((browser-status browser))
                         ((browser-hover browser))
                         (t (browser-url-text browser))))
             (shade (if (or (browser-url-focus browser)
                            (not (or (browser-status browser) (browser-hover browser))))
                        20 110)))
        (clairn.platform:canvas-draw-text canvas font text 0 (length text)
                                          (+ x 8d0) baseline shade shade shade)
        (when (browser-url-focus browser)
          (let ((caret (+ x 8d0 (clairn.platform:text-width font text))))
            (clairn.platform:canvas-fill-rect canvas caret 9 1 18 20 20 20))))
      (clairn.platform:canvas-pop-clip canvas))))

(defun draw-scrollbar (browser canvas)
  (let ((total (content-height browser))
        (area (page-area-height browser)))
    (when (> total (+ area 1))
      (let* ((track area)
             (thumb (max 24d0 (* track (/ area total))))
             (top (+ +toolbar-height+
                     (* (- track thumb) (/ (browser-scroll-y browser) (- total area))))))
        (clairn.platform:canvas-fill-rect canvas (- (browser-width browser) 8) top 6 thumb
                                          120 120 120 0.5d0)))))

(defun browser-draw (browser canvas)
  "Draw the window's contents on CANVAS."
  (let ((width (browser-width browser)) (height (browser-height browser))
        (page (browser-page browser)))
    (clairn.platform:canvas-clear canvas 255 255 255)
    (clairn.platform:canvas-push-clip canvas 0 +toolbar-height+ width (page-area-height browser))
    (cond ((browser-error browser)
           (let ((font (ui-font)) (text (concat "読み込めませんでした: " (browser-error browser))))
             (clairn.platform:canvas-draw-text canvas font text 0 (length text) 24d0
                                               (+ +toolbar-height+ 40d0) 160 30 30)))
          ((and page (page-display-list page))
           (clairn.paint:render-display-list (page-display-list page) canvas
                                             :scroll-y (browser-scroll-y browser)
                                             :origin-y (coerce +toolbar-height+ 'double-float))))
    (clairn.platform:canvas-pop-clip canvas)
    (draw-scrollbar browser canvas)
    (draw-toolbar browser canvas)
    (values width height)))

;;; ---- events

(defun go-to-typed-url (browser)
  (let* ((text (strip-ascii-whitespace (browser-url-text browser)))
         (url (cond ((search "://" text) text)
                    ((string-prefix-p "about:" text) text)
                    (t (concat "https://" text)))))
    (setf (browser-url-focus browser) nil)
    (browser-navigate browser url)))

(defvar *pointer* nil "The last known position of the pointer in the window: (x . y).")

(defun scroll-container-under-pointer (browser dx dy)
  "Scroll the innermost scroll container under the pointer that can still
scroll by DX, DY.  True when one did (the page is painted again)."
  (let ((page (browser-page browser)))
    (when (and page *pointer* (page-boxes page) (>= (cdr *pointer*) +toolbar-height+))
      (dolist (box (clairn.layout:scroll-container-at
                    (page-boxes page) (car *pointer*)
                    (+ (- (cdr *pointer*) +toolbar-height+) (browser-scroll-y browser)))
                   nil)
        (when (clairn.layout:scroll-box-by box dx dy)
          (paint-page page)
          (return t))))))

(defun browser-event (browser event)
  "Handle EVENT.  Returns true when the window has to be drawn again, and
:QUIT when the window is to be closed."
  (let ((line 48d0)
        (page-step (* 0.9d0 (page-area-height browser))))
    (case (first event)
      (:quit :quit)
      (:init t)
      (:resize (browser-resize browser (second event) (third event)))
      (:wheel
       ;; (:wheel dx dy): positive dy scrolls down, in px.  A scroll container
       ;; under the pointer scrolls first; when it is at its end, the page does.
       (or (scroll-container-under-pointer browser (second event) (third event))
           (set-scroll browser (+ (browser-scroll-y browser) (third event)))))
      (:mouse-move
       (setf *pointer* (cons (second event) (third event)))
       (let ((link (link-at browser (second event) (third event))))
         (unless (equal link (browser-hover browser))
           (setf (browser-hover browser) link)
           t)))
      (:mouse-down
       (setf *pointer* (cons (second event) (third event)))
       (destructuring-bind (x y &optional (button 1)) (rest event)
         (cond
           ((< y +toolbar-height+)
            (cond ((< x 34) (setf (browser-url-focus browser) nil) (browser-back browser) t)
                  ((< x 66) (setf (browser-url-focus browser) nil) (browser-forward browser) t)
                  ((< x 100) (setf (browser-url-focus browser) nil) (browser-reload browser) t)
                  (t (setf (browser-url-focus browser) t
                           (browser-url-text browser) (browser-url browser))
                     t)))
           ((= button 1)
            (let ((link (link-at browser x y))
                  (was-focused (browser-url-focus browser)))
              (setf (browser-url-focus browser) nil)
              (cond (link (browser-navigate browser link) t)
                    (t was-focused))))
           ((= button 4) (browser-back browser) t)       ; the "back" mouse button
           ((= button 5) (browser-forward browser) t)
           (t nil))))
      (:text
       (when (browser-url-focus browser)
         (setf (browser-url-text browser)
               (concat (browser-url-text browser) (second event)))
         t))
      (:key
       ;; (:key name ctrl alt shift), NAME a keyword
       (destructuring-bind (name &optional ctrl alt shift) (rest event)
         (cond
           ((and ctrl (eq name :q)) :quit)
           ((and ctrl (eq name :l))
            (setf (browser-url-focus browser) t
                  (browser-url-text browser) (browser-url browser))
            t)
           ((or (and ctrl (eq name :r)) (eq name :f5)) (browser-reload browser) t)
           ((and alt (eq name :left)) (browser-back browser) t)
           ((and alt (eq name :right)) (browser-forward browser) t)
           ((browser-url-focus browser)
            (case name
              (:return (go-to-typed-url browser) t)
              (:escape (setf (browser-url-focus browser) nil
                             (browser-url-text browser) (browser-url browser))
               t)
              (:backspace
               (let ((text (browser-url-text browser)))
                 (when (plusp (length text))
                   (setf (browser-url-text browser) (subseq text 0 (1- (length text)))))
                 t))
              (t (when (and ctrl (eq name :a))
                   (setf (browser-url-text browser) "")
                   t))))
           (t
            (case name
              (:down (set-scroll browser (+ (browser-scroll-y browser) line)))
              (:up (set-scroll browser (- (browser-scroll-y browser) line)))
              ((:page-down) (set-scroll browser (+ (browser-scroll-y browser) page-step)))
              (:space (set-scroll browser (if shift
                                              (- (browser-scroll-y browser) page-step)
                                              (+ (browser-scroll-y browser) page-step))))
              (:page-up (set-scroll browser (- (browser-scroll-y browser) page-step)))
              (:home (set-scroll browser 0d0))
              (:end (set-scroll browser (max-scroll browser)))
              (:backspace (if shift (browser-forward browser) (browser-back browser)) t)
              (t nil))))))
      (t nil))))

;;; ---- running

(defun run-browser (url &key (width 1280) (height 800))
  "Open a window showing URL and handle its events until it is closed."
  (let ((browser (make-browser :width width :height height)))
    (clairn.platform:run-window
     (lambda (event canvas)
       (let ((result (if (eq (first event) :init)
                         (progn (browser-navigate browser url) t)
                         (browser-event browser event))))
         (cond ((eq result :quit) :quit)
               (result
                (when canvas
                  (browser-draw browser canvas)
                  (clairn.platform:set-window-title (concat (browser-title browser)
                                                            " — Clairn")))
                t)
               (t nil))))
     :title "Clairn" :width width :height height)))

(defun run-browser-script (url commands &key (width 1280) (height 800))
  "Drive a browser without a window: go to URL, then run COMMANDS, a list
of strings:
  click X Y | scroll DY | key NAME | back | forward | reload | goto URL
  type TEXT | resize W H | screenshot FILE | print-url | print-title
  print-scroll | print-link X Y | print-text
Returns the browser."
  (let ((browser (make-browser :width width :height height)))
    (browser-navigate browser url)
    (dolist (command commands)
      (let* ((space (position #\Space command))
             (name (if space (subseq command 0 space) command))
             (rest (if space (strip-ascii-whitespace (subseq command space)) ""))
             (numbers (mapcar (lambda (s) (parse-integer s :junk-allowed t))
                              (split-ascii-whitespace rest))))
        (cond
          ((string= name "click")
           (browser-event browser (list :mouse-down (first numbers) (second numbers) 1)))
          ((string= name "scroll") (browser-event browser (list :wheel 0 (first numbers))))
          ((string= name "key")
           (let* ((parts (split-string rest #\+))
                  (key (intern (string-upcase (lastcar parts)) :keyword)))
             (browser-event browser
                            (list :key key
                                  (and (member "Ctrl" parts :test #'string=) t)
                                  (and (member "Alt" parts :test #'string=) t)
                                  (and (member "Shift" parts :test #'string=) t)))))
          ((string= name "back") (browser-back browser))
          ((string= name "forward") (browser-forward browser))
          ((string= name "reload") (browser-reload browser))
          ((string= name "goto") (browser-navigate browser rest))
          ((string= name "type") (browser-event browser (list :text rest)))
          ((string= name "resize")
           (browser-event browser (list :resize (first numbers) (second numbers))))
          ((string= name "screenshot")
           (let ((canvas (clairn.platform:make-canvas (browser-width browser)
                                                      (browser-height browser))))
             (browser-draw browser canvas)
             (clairn.platform:canvas-save-png canvas rest)
             (format t "screenshot ~A~%" rest)))
          ((string= name "print-url") (format t "url ~A~%" (browser-url browser)))
          ((string= name "print-title") (format t "title ~A~%" (browser-title browser)))
          ((string= name "print-scroll")
           (format t "scroll ~D of ~D~%" (round (browser-scroll-y browser))
                   (round (max-scroll browser))))
          ((string= name "print-link")
           (format t "link ~A~%" (link-at browser (first numbers) (second numbers))))
          ((string= name "print-error") (format t "error ~A~%" (browser-error browser)))
          (t (format t "unknown command ~A~%" command)))))
    browser))
