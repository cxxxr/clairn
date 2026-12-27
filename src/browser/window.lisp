;;;; A browsing context: the page, scrolling, links and history.
;;;;
;;;; This file knows nothing of the platform nor of the application:
;;;; BROWSER-PAGE-EVENT takes events (lists such as (:wheel dx dy) or
;;;; (:mouse-down x y button)) and BROWSER-DRAW-PAGE draws the page area of
;;;; a canvas.  The application feeds it the events of its window.

; mallet:suppress unused-imported-symbols -- browser-embedder: an accessor of (defstruct browser)
(defpackage :clairn/browser/window
  (:use :cl :clairn/util)
  (:import-from :clairn/browser/loader #:*page-context* #:*verify-reused-paint*
                #:clear-resource-cache #:download-response #:download-response-filename
                #:download-response-response #:element-image-items #:layout-page #:load-images
                #:load-page #:no-content-response #:note-scroll-anchor #:note-scroll-timelines #:page-boxes #:page-data
                #:page-display-list #:page-document #:page-engine #:page-flush #:page-height
                #:page-hooks #:page-loop #:page-paint-dirty #:page-response #:page-scripting
                #:page-scroll-x #:page-scroll-y #:page-style-dirty #:page-url #:page-width
                #:page-window #:paint-page #:refresh-scroll-states #:resolve-url #:restyle-page
                #:schedule-animation-tick)
  (:import-from :clairn/browser/scripting #:*frame-restore* #:*initial-about-blank*
                #:*load-history-position*
                #:*restore-form-state* #:animation-tick-due-p #:attach-scriptless-window
                #:frame-page #:note-content-visibility-change #:note-layout-dirty #:note-time
                #:page-dirty-p #:page-errors #:page-eval #:page-invalidate #:page-timings
                #:reveal-element #:run-page-loop #:scroll-frame-page #:tick-animations)
  (:import-from :clairn/browser/embedder #:*default-embedder* #:browser-embedder #:browser-view-top
                #:make-embedder #:note-url-changed #:related-contexts #:request-close
                #:request-download #:request-find #:request-focus #:request-key
                #:request-link-click #:request-open #:request-zoom)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/json)
  (:import-from :clairn/layout)
  (:import-from :clairn/loop)
  (:import-from :clairn/native-element #:native-element-font)
  (:import-from :clairn/net)
  (:import-from :clairn/paint)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/url)
  (:export #:*cache-left-page* #:*pointer* #:browser #:browser-back #:browser-can-go-p
           #:browser-cancel-press #:browser-closed-p #:browser-discard #:browser-dragging-p
           #:browser-draw #:browser-draw-page #:browser-error #:browser-event #:browser-forward
           #:browser-height #:browser-history #:browser-hover #:browser-index
           #:browser-live-animations #:browser-name #:browser-navigate #:browser-navigate-opened
           #:browser-navigate-soon
           #:browser-page #:browser-page-event #:browser-pending-p #:browser-record-frames
           #:browser-reload #:browser-resize #:browser-run-loop #:browser-run-ready
           #:browser-script-command #:browser-script-context #:browser-scripting #:browser-scroll-x
           #:browser-scroll-y #:browser-set-zoom #:browser-settle #:browser-title #:browser-url
           #:browser-user-scrolls #:browser-wait #:browser-width #:browser-window #:browser-zoom
           #:click-count #:element-center #:install-page-hooks #:leave-page #:make-browser
           #:make-headless-embedder #:node-at #:prepare-page #:selected-element #:shown-element
           #:view-height #:view-rect-in-window #:view-width)
  ;; (defined in clairn/native-element: a program with native elements uses it
  ;; without the browser; the name stays here and in clairn/browser)
  (:export #:native-element-font)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; native.lisp (which import them from here).
  (:export #:native-caret-window-rect #:native-focused-element
           #:native-page-event))
(in-package :clairn/browser/window)

(defstruct browser
  (page nil)
  ;; entries: (url-string scroll-y state page scroll-x form-state frame-step);
  ;; FRAME-STEP: an entry that a frame of the page added (see FRAME-HISTORY-STEP)
  (history (make-array 8 :adjustable t :fill-pointer 0))
  (index -1)
  (scroll-x 0d0)
  (scroll-y 0d0)
  (zoom 1d0)                 ; the zoom of the page (Ctrl+plus): window px per CSS px
  (width 1280)               ; the size of the canvas (window px)
  (height 800)
  (view-top 0)               ; where the page area starts on the canvas (window px)
  (embedder *default-embedder*) ; what the application is asked (EMBEDDER), or NIL
  (hover nil)                ; URL of the link under the pointer
  (error nil)
  (scripting nil)            ; true: the pages run their scripts
  (press nil)                ; the press of a button that is held: a plist (see BROWSER-MOUSE-DOWN)
  (select-frame nil)         ; the page of the frame pressed last (its selection is drawn), or NIL
  (live-animations nil)      ; true in a window: animations move (else they are shown as they end)
  (pending nil)              ; what scripts asked for: (:navigate url . keys) or (:go delta ...)
  (after-traversal '())      ; traversals asked for during one (AFTER-TRAVERSAL)
  (scrolled nil)             ; true: a script scrolled the page since it was last drawn
  (user-scrolls '())         ; the smooth scrolls of the user going on (USER-SCROLL)
  (cached '())               ; the pages left that history entries keep (the back/forward cache)
  (partial-redraw nil)       ; true: the canvas keeps what BROWSER-DRAW drew last, nothing else draws on it
  (drawn nil)                ; what BROWSER-DRAW drew last (a DRAWN), when PARTIAL-REDRAW
  (space-key nil)            ; true: the last event was the space key (see BROWSER-PAGE-EVENT)
  (context nil)              ; its clairn/script browsing context (window.open, window.name)
  ;; the entries of the Navigation API of its documents (the tenth of each
  ;; history entry: ENTRY-NAV)
  (navigation (clairn/script:make-nav-history)))

(defparameter *page-cache-limit* 3
  "How many pages that were left the back/forward cache keeps (Chrome: 6).")

(defvar *cache-left-page* t
  "False while a navigation replaces the current entry: the page left has
no entry to come back to.")

(defun entry-nav (entry)
  "The NAV-ENTRY (Navigation API) of the history ENTRY of the page, or NIL."
  (nth 9 entry))

(defun (setf entry-nav) (nav entry)
  (loop while (< (length entry) 10)
        do (setf (cdr (last entry)) (list nil)))
  (setf (nth 9 entry) nav))

(defun page-nav (page)
  "The current NAV-ENTRY of the document of PAGE, or NIL."
  (and page (page-window page) (clairn/script:window-nav-entry (page-window page))))

(defun browser-url (browser)
  (let ((page (browser-page browser)))
    (if page (clairn/url:url-string (page-url page)) "")))

(defun browser-title (browser)
  (let ((page (browser-page browser)))
    (if page
        (let ((title (clairn/dom:document-title (page-document page))))
          (if (plusp (length title)) title (browser-url browser)))
        "Clairn")))

(defun page-area-height (browser)
  "The height of the page area in window px."
  (max 1 (- (browser-height browser) (browser-view-top browser))))

(defun view-width (browser)
  "The width of the viewport in CSS px (the page area at the zoom)."
  (max 1 (round (browser-width browser) (browser-zoom browser))))

(defun view-height (browser)
  (max 1 (round (page-area-height browser) (browser-zoom browser))))

;;; Positions in the window are window px.  The code below works with view
;;; positions: those of the window, except that in the page area (below
;;; BROWSER-VIEW-TOP) a px is a CSS px of the page (x / zoom, top + (y - top) / zoom).

(defun view-point (browser x y)
  "The view position of the window position X, Y."
  (let ((zoom (browser-zoom browser)))
    (if (or (= zoom 1) (< y (browser-view-top browser)))
        (values x y)
        (values (/ x zoom) (+ (browser-view-top browser) (/ (- y (browser-view-top browser)) zoom))))))

(defun window-point (browser x y &optional page)
  "The window position of the view position X, Y.  PAGE: X, Y is a point of
the page even when it is above the page area (a box scrolled out)."
  (let ((zoom (browser-zoom browser)))
    (if (or (= zoom 1) (and (not page) (< y (browser-view-top browser))))
        (values x y)
        (values (* x zoom) (+ (browser-view-top browser) (* (- y (browser-view-top browser)) zoom))))))

(defvar *overlay-marks* nil
  "While what is drawn over the page is measured (OVERLAY-SIGNATURE): a
cons whose car is the list of the rectangles that FILL-VIEW-RECT would
fill (window px and color: x y w h r g b a), which it adds there instead.")

(defun fill-view-rect (browser canvas x y w h r g b &optional (a 1))
  "Fill the rectangle X Y W H of the page in the view (see VIEW-POINT) on
the window's CANVAS."
  (let ((zoom (browser-zoom browser)))
    (multiple-value-bind (wx wy) (window-point browser x y t)
      (if *overlay-marks*
          (push (list wx wy (* w zoom) (* h zoom) r g b a) (car *overlay-marks*))
          (clairn/platform:canvas-fill-rect canvas wx wy (* w zoom) (* h zoom) r g b a)))))

;;; ---- the zoom of the page
;;;
;;; As Chrome: a zoom is the device px per CSS px.  The viewport is the page
;;; area divided by it (innerWidth, the width media feature), devicePixelRatio
;;; and the resolution media feature are it.  The application keeps the zoom
;;; of each site and gives it for a page that is shown (EMBEDDER-ZOOM-FN).

(defun page-zoom (browser url)
  "The zoom to show the page at URL with: the application's, else the zoom
that BROWSER has."
  (or (request-zoom browser url) (browser-zoom browser)))

(defun use-zoom (browser zoom)
  "Show the pages at ZOOM from now on."
  (setf (browser-zoom browser) zoom
        clairn/css:*device-pixel-ratio* zoom))

(defun browser-set-zoom (browser zoom)
  "Zoom the page that is shown to ZOOM.  True."
  (let ((zoom (coerce zoom 'double-float)))
    (unless (= zoom (browser-zoom browser))
      (use-zoom browser zoom)
      (fit-page-to-window browser))
    t))

(defun content-height (browser)
  (let ((boxes (and (browser-page browser) (page-boxes (browser-page browser)))))
    (if boxes (clairn/layout:box-scroll-height boxes) 0d0)))

(defun max-scroll (browser)
  (max 0d0 (- (content-height browser) (view-height browser))))

(defun content-width (browser)
  (let ((boxes (and (browser-page browser) (page-boxes (browser-page browser)))))
    (if boxes (clairn/layout:box-scroll-width boxes) 0d0)))

(defun min-scroll-x (browser)
  "Where the page is scrolled across at its left edge: 0, or negative when
it grows to the left (the root element is vertical-rl)."
  (let ((boxes (and (browser-page browser) (page-boxes (browser-page browser)))))
    (if boxes (clairn/layout:viewport-min-scroll-x boxes) 0d0)))

(defun max-scroll-x (browser)
  (+ (min-scroll-x browser) (max 0d0 (- (content-width browser) (view-width browser)))))

(defun user-scroll-x (browser dx)
  "Where the user scrolls the page across by DX: nowhere when the overflow
of the viewport is hidden across (scripts still can)."
  (let ((boxes (and (browser-page browser) (page-boxes (browser-page browser)))))
    (if (and boxes (member (clairn/layout:viewport-overflow-x boxes) '(:hidden :clip)))
        (browser-scroll-x browser)
        (+ (browser-scroll-x browser) dx))))

(defun set-scroll (browser y &optional (x (browser-scroll-x browser)))
  "Scroll the page to Y (and X), as far as it goes.  True when the scroll
position changed."
  (let ((new (max 0d0 (min (max-scroll browser) (coerce y 'double-float))))
        (new-x (max (min-scroll-x browser) (min (max-scroll-x browser) (coerce x 'double-float)))))
    (unless (and (= new (browser-scroll-y browser)) (= new-x (browser-scroll-x browser)))
      (setf (browser-scroll-y browser) new
            (browser-scroll-x browser) new-x)
      (let ((page (browser-page browser)))
        (when page
          (setf (page-scroll-y page) new
                (page-scroll-x page) new-x)
          (note-content-visibility-change page)
          ;; boxes with position: sticky follow the scrolling
          (when (or (and (page-boxes page)
                         (or (clairn/layout:apply-sticky-positions (page-boxes page) new new-x)
                             ;; (or what scroll-state() says changes)
                             (refresh-scroll-states page)))
                    ;; (animations on the scroll() timeline of the page)
                    (note-scroll-timelines page))
            (paint-page page))
          (when (page-window page)
            (clairn/script:notify-scroll (page-window page)))))
      t)))

;;; ---- loading

(defun prepare-page (browser page)
  "Images, layout and display list of PAGE for the window's size."
  (let* ((engine (page-engine page))
         ;; (the styles were computed for this viewport, zoom and way of
         ;; showing the animations: only the layout is done again)
         (same (and (= (clairn/css:engine-width engine) (view-width browser))
                    (= (clairn/css:engine-height engine) (view-height browser))
                    (= (clairn/css:engine-resolution engine) clairn/css:*device-pixel-ratio*)
                    (or (eq (clairn/css:engine-animations-live engine)
                            (browser-live-animations browser))
                        (null (clairn/css:engine-animations engine))))))
    (setf (page-width page) (view-width browser)
          (page-height page) (view-height browser)
          (getf (page-data page) :zoom) (browser-zoom browser))
    (unless same
      (clairn/css:engine-set-viewport engine (page-width page) (page-height page)))
    (setf (clairn/css:engine-animations-live engine) (browser-live-animations browser))
    (prepare-page-1 page same))
  (paint-page page)
  page)

(defun prepare-page-1 (page same)
  (cond ((page-window page)
         (unless same
           (setf (page-style-dirty page) t)
           (remf (page-data page) :style-dirty-by-roots))
         (note-layout-dirty page nil :prepare)   ; (laid out again)
         (page-flush page))
        (t
         (note-scroll-anchor page)
         (restyle-page page)
         (load-images page)
         (layout-page page))))

(defun install-page-hooks (browser page)
  "Connect what the scripts of PAGE ask for (navigation, history, scrolling) to BROWSER."
  (setf (page-hooks page)
        (list :navigate (lambda (url &rest keys)
                          (cond ((null url)
                                 ;; window.stop(): not the navigation it asked for
                                 (when (eq (first (browser-pending browser)) :navigate)
                                   (setf (browser-pending browser) nil)))
                                (t
                                 ;; (the page that navigates is the referrer)
                                 (setf (browser-pending browser)
                                       (list* :navigate url
                                              (append keys (list :referrer (page-url page)))))
                                 (clairn/platform:schedule-tick 0))))
              :scroll-to (lambda (x y)
                           ;; (from a task, as a smooth scroll does: the
                           ;; window draws it in BROWSER-SETTLE)
                           (when (and (eq page (browser-page browser))
                                      (set-scroll browser y x))
                             (setf (browser-scrolled browser) t)))
              :history-go (lambda (delta)
                            ;; HTML: the traversals are queued and done in
                            ;; order, each from where the one before went
                            ;; (BROWSER-GO-QUEUED)
                            (after-traversal
                             browser
                             (lambda ()
                               (if (eq (first (browser-pending browser)) :go)
                                   (setf (browser-pending browser)
                                         (append (browser-pending browser) (list delta)))
                                   (setf (browser-pending browser)
                                         (list :go (traversal-target browser delta))))
                               (clairn/platform:schedule-tick 0))))
              ;; navigation.traverseTo(): to the entry NAV of the page or
              ;; of a frame (false when there is none)
              :history-go-to (lambda (nav &optional allowed canceled)
                               ;; (CANCELED: called when the navigate event
                               ;; of the page cancels it, BROWSER-GO-QUEUED)
                               (let ((index (nav-entry-index browser page nav)))
                                 (labels ((distance ()
                                            ;; (from where the traversals
                                            ;; before went; none when they
                                            ;; reached its entry)
                                            (let ((index (nav-entry-index browser page nav)))
                                              (and index (- index (browser-index browser)))))
                                          (queue-behind ()
                                            (setf (browser-pending browser)
                                                  (append (if (traversal-pending-p browser)
                                                              (browser-pending browser)
                                                              (list :go))
                                                          (list (cons #'distance canceled))))
                                            (clairn/platform:schedule-tick 0)))
                                   (cond ((null index) nil)
                                         ((and allowed
                                               (not (traversal-allowed-p browser index allowed)))
                                          :forbidden)
                                         ;; (asked while a traversal is done:
                                         ;; once it is)
                                         ((traversal-going-p browser)
                                          (after-traversal browser #'queue-behind)
                                          t)
                                         ;; (behind the traversals queued)
                                         ((traversal-pending-p browser)
                                          (queue-behind)
                                          t)
                                         (t
                                          (setf (browser-pending browser)
                                                (list :go (cons (traversal-target
                                                                 browser (- index (browser-index browser)))
                                                                canceled)))
                                          (clairn/platform:schedule-tick 0)
                                          t)))))
              ;; a frame of the page got a file to save
              :download (lambda (response suggested)
                          (request-download browser response suggested))
              :redraw (lambda () (clairn/platform:schedule-tick 0)))))

(defun install-history-hooks (browser page)
  "Connect pushState and history.length of PAGE's scripts to the session
history, once PAGE has its entry.  Until then (a script that runs as the
window shows the page) they are kept with the page (ADOPT-LOAD-HISTORY)."
  (setf (getf (page-hooks page) :history-push)
        (lambda (url replace state)
          (when (eq page (browser-page browser))
            (history-push-state browser page url replace state)))
        (getf (page-hooks page) :history-length)
        (lambda () (length (browser-history browser)))
        (getf (page-hooks page) :frame-history)
        (lambda (&rest arguments)
          (when (eq page (browser-page browser))
            (apply #'frame-history-step browser page arguments)))
        (getf (page-hooks page) :frame-removed)
        (lambda (element)
          (when (eq page (browser-page browser))
            (forget-frame-steps browser page element)))
        (getf (page-hooks page) :frame-entry)
        (lambda (path)
          (let ((history (browser-history browser))
                (index (browser-index browser)))
            (when (and (eq page (browser-page browser))
                       (<= 0 index (1- (length history)))
                       (eq (fourth (aref history index)) page))
              (frame-entry-at browser page nil index path))))))

(defun nav-entry-index (browser page nav)
  "The index of the history entry of PAGE where it (or a frame) is at the
NAV-ENTRY NAV, nearest the current one; NIL when there is none."
  (let ((history (browser-history browser))
        (index (browser-index browser))
        (best nil))
    (when nav
      (loop for i from 0 below (length history)
            for entry = (aref history i)
            do (when (and (eq (fourth entry) page)
                          (if (seventh entry)
                              ;; (an entry that a frame added: the page is
                              ;; still at the entry before)
                              (or (eq (sixth (seventh entry)) nav)
                                  (eq (entry-nav (aref history (top-entry-index browser i)))
                                      nav))
                              (eq (entry-nav entry) nav)))
                 (when (or (null best) (< (abs (- i index)) (abs (- best index))))
                   (setf best i))))
      ;; the entry where a frame was before it added its first
      (unless best
        (let ((initial (find nav (getf (page-data page) :frame-initial) :key #'sixth)))
          (when initial
            (loop for i from 0 below (length history)
                  for step = (seventh (aref history i))
                  do (when (and step (eq (fourth (aref history i)) page)
                                (frame-step-p step (first initial) (fifth initial)))
                       (return (setf best (1- i)))))))))
    best))

(defun traversal-allowed-p (browser index allowed)
  "True when ALLOWED (a function of an iframe element, or :top) accepts every
navigable that going from the current entry to the entry INDEX changes:
the frame of each entry between them, or the page for its own entries."
  (let ((history (browser-history browser))
        (current (browser-index browser)))
    (loop for i from (1+ (min index current)) to (max index current)
          for step = (seventh (aref history i))
          always (funcall allowed (if step (first step) :top)))))

(defun prune-frame-entries (browser page except)
  "The entries after the current one are to go: the frames of PAGE whose
entries they are, but the iframe EXCEPT (which pushes one), lose their
entries after the current one (Navigation API: dispose)."
  (let ((history (browser-history browser))
        (elements '()))
    (loop for i from (1+ (browser-index browser)) below (length history)
          for step = (seventh (aref history i))
          do (when (and step (eq (fourth (aref history i)) page) (first step)
                        (not (eq (first step) except)))
               (pushnew (first step) elements)))
    (dolist (element (nreverse elements))
      (clairn/script:navigation-frame-pruned element))))

(defun history-push-state (browser page url replace state &optional (nav (page-nav page)))
  "pushState, replaceState or a new fragment: the URL changes, the document
stays.  NAV: the NAV-ENTRY of the entry."
  (let ((history (browser-history browser))
        (parsed (clairn/url:parse-url url)))
    (when parsed (setf (page-url page) parsed))
    (cond ((and replace (<= 0 (browser-index browser) (1- (length history))))
           ;; (the entries that frames added after it are of the same entry
           ;; of the page)
           (loop with top = (top-entry-index browser (browser-index browser))
                 for i from top below (length history)
                 for entry = (aref history i)
                 while (or (= i top) (and (seventh entry) (eq (fourth entry) page)))
                 do (setf (first entry) url (third entry) state (fourth entry) page
                          (entry-nav entry) nav)))
          (t
           (remember-scroll browser)
           (prune-frame-entries browser page nil)
           (setf (fill-pointer history) (1+ (browser-index browser)))
           (let ((entry (list url (browser-scroll-y browser) state page
                              (browser-scroll-x browser) nil)))
             (setf (entry-nav entry) nav)
             (vector-push-extend entry history))
           (setf (browser-index browser) (1- (length history)))
           (trim-page-cache browser)))
    (note-url-changed browser)))

(defun adopt-load-history (browser)
  "The replaceState and pushState of the scripts that ran while the page
shown loaded, applied now that the page has its history entry."
  (let ((page (browser-page browser)))
    (when page
      (when (page-window page)
        (install-history-hooks browser page))
      (let ((changes (getf (page-data page) :load-history))
            (frame-changes (getf (page-data page) :load-frame-history)))
        (remf (page-data page) :load-history)
        (remf (page-data page) :load-frame-history)
        (loop for (url replace state nav) in changes
              do (history-push-state browser page url replace state nav))
        ;; (and the entries of its frames)
        (dolist (arguments frame-changes)
          (apply #'frame-history-step browser page arguments))))))

(defun fragment-target (browser fragment)
  "The element whose id (or the anchor whose name) is FRAGMENT, or nil."
  (let ((document (page-document (browser-page browser)))
        (name (clairn/url:percent-decode-to-string fragment)))
    (and (plusp (length name))
         (or (clairn/dom:get-element-by-id document name)
             (clairn/dom:find-element
              document
              (lambda (e) (and (string= (clairn/dom:element-local-name e) "a")
                               (equal (clairn/dom:get-attribute e "name") name))))))))

(defun scroll-to-fragment (browser fragment &key smooth)
  "Scroll to the element whose id (or the anchor whose name) is FRAGMENT.
SMOOTH: as Chrome, a page without scripts whose scroll-behavior is smooth
(the root element for the page, else the scroll container) goes there in
the frames after (the scripts of a page do it themselves)."
  (let ((target (fragment-target browser fragment))
        (page (browser-page browser)))
    ;; :target matches it (before the scroll: its scroll-margin may come
    ;; from a :target rule)
    (dolist (e (clairn/css:set-target-element (page-document page) target))
      (page-invalidate page :state e))
    (cond (target
           ;; as scrollIntoView(): the scroll containers around it too, and
           ;; across when it is not in view (not a fixed element)
           (reveal-element page target :block :start :inline :nearest
                                       :scroll-to (lambda (x y) (set-scroll browser y x))
                                       :behavior (if smooth :auto :instant)
                                       :smooth-to (and smooth (null (page-window page))
                                                       (lambda (target x y)
                                                         (user-scroll-to
                                                          browser
                                                          (if (eq target :viewport)
                                                              (list* :viewport nil nil)
                                                              (list* :box target nil))
                                                          x y :fragment))))
           (when (and (page-paint-dirty page) (null (page-window page)))
             (paint-page page)))
          ((zerop (length fragment)) (set-scroll browser 0d0)))))

(defun focus-fragment-target (browser fragment)
  "As Chrome: the target of a fragment is focused when it can be; otherwise
the focus (of the link that was clicked) goes, and Tab goes on from the
target.  Nothing changes when there is no target."
  (let ((target (fragment-target browser fragment))
        (window (browser-window browser)))
    (when (and target window)
      (clairn/script:focus-fragment-target window target))))

;;; ---- the entries of frames
;;;
;;; As HTML (the joint session history), the pushState, fragments and
;;; navigations of the iframes of the page shown are entries of the session
;;; history, after the page's own.  Such an entry has the URL, state and
;;; scroll of the page's entry before it, and in its seventh a frame step:
;;; (iframe-element url state key path), the entry of the frame (KEY names
;;; its document: CLAIRN/SCRIPT:FRAME-DOCUMENT-KEY; PATH, where the frame is
;;; among those of the page: CLAIRN/SCRIPT:FRAME-PATH, which finds it when
;;; the page or a frame was made again).  Where a frame was before its
;;; first step is kept with the page (:FRAME-INITIAL of its data).  Going
;;; back or forward among the entries of the page takes each frame whose
;;; entry differs to its entry (CLAIRN/SCRIPT:TRAVERSE-FRAME); a page or
;;; frame that loads the document of an entry gives its frames their
;;; entries as they are made (*FRAME-RESTORE*, CLAIRN/SCRIPT:HOST-FRAME-ENTRY).

(defun same-page-entry-p (a b)
  "True when the history entries A and B are of the same document (also
when it was let go: FORGET-PAGE)."
  (if (fourth a)
      (eq (fourth a) (fourth b))
      (and (null (fourth b)) (nth 8 a) (eq (nth 8 a) (nth 8 b)))))

(defun frame-step-p (step element path)
  "True when the frame STEP is of the iframe ELEMENT, or of the frame at PATH."
  (and step (or (and element (eq (first step) element))
                (and path (equal (fifth step) path)))))

(defun top-entry-index (browser index)
  "The index of the page's own entry that the entry INDEX belongs to: INDEX,
or the one before the entries that frames added."
  (let ((history (browser-history browser)))
    (loop while (and (plusp index) (seventh (aref history index))
                     (eq (fourth (aref history index)) (fourth (aref history (1- index)))))
          do (decf index))
    index))

(defun frame-history-step (browser page element url replace state key old-url old-state old-key
                           &optional new-nav old-nav)
  "A frame of PAGE (the iframe ELEMENT) added an entry URL, STATE of its
document KEY, or replaced its entry with it (REPLACE).  OLD-URL, OLD-STATE
and OLD-KEY: the frame's entry before.  NEW-NAV and OLD-NAV: their
NAV-ENTRY (Navigation API)."
  (let* ((history (browser-history browser))
         (index (browser-index browser))
         (current (and (<= 0 index (1- (length history))) (aref history index)))
         (path (clairn/script:frame-path element)))
    (when (and current (eq (fourth current) page))
      (cond
        (replace
         (let ((step (loop for i from index downto 0
                           for entry = (aref history i)
                           while (eq (fourth entry) page)
                           do (when (frame-step-p (seventh entry) element path)
                                (return (seventh entry))))))
           (cond (step (setf (rest step) (list url state key path new-nav)))
                 (t (let ((initial (find-if (lambda (s) (frame-step-p s element path))
                                            (getf (page-data page) :frame-initial))))
                      (when initial
                        (setf (rest initial) (list url state key path new-nav))))))))
        (t
         (unless (find-if (lambda (s) (frame-step-p s element path))
                          (getf (page-data page) :frame-initial))
           (push (list element old-url old-state old-key path old-nav)
                 (getf (page-data page) :frame-initial)))
         (remember-scroll browser)
         (prune-frame-entries browser page element)
         (setf (fill-pointer history) (1+ index))
         ;; (the entries of the page after it are gone)
         (clairn/script:navigation-prune-forward (browser-navigation browser)
                                                 (page-window page))
         (let ((entry (list (first current) (second current) (third current) page
                            (fifth current) nil (list element url state key path new-nav))))
           (setf (entry-nav entry) (entry-nav current))
           (vector-push-extend entry history))
         (setf (browser-index browser) (1- (length history)))
         (trim-page-cache browser))))))

(defun forget-frame-steps (browser page element)
  "The iframe ELEMENT of PAGE was removed: its entries no longer take a
frame anywhere (HTML: destroy a child navigable), and a frame put in its
place starts again (where it is first is its own)."
  (loop for entry across (browser-history browser)
        for step = (seventh entry)
        do (when (and step (eq (fourth entry) page) (eq (first step) element))
             (setf (first step) nil (fifth step) nil)))
  (setf (getf (page-data page) :frame-initial)
        (remove element (getf (page-data page) :frame-initial) :key #'first)))

(defun frame-entry-at (browser page element index
                       &optional (path (and element (clairn/script:frame-path element))))
  "(url state key nav): the entry of the frame ELEMENT (or the one at PATH)
of PAGE at the entry INDEX."
  (let* ((history (browser-history browser))
         (step (or (loop for i from index downto 0
                         for entry = (aref history i)
                         while (eq (fourth entry) page)
                         do (when (frame-step-p (seventh entry) element path)
                              (return (seventh entry))))
                   (find-if (lambda (s) (frame-step-p s element path))
                            (getf (page-data page) :frame-initial)))))
    (and step (list (second step) (third step) (fourth step) (sixth step)))))

(defun frame-restore-table (browser index same-p)
  "((path url state key) ...): the entries of the frames at the entry INDEX,
from the entries before it that SAME-P is true of (those of its document)."
  (let ((history (browser-history browser))
        (table '()))
    (loop for i from (min index (1- (length history))) downto 0
          for entry = (aref history i)
          for step = (seventh entry)
          while (funcall same-p entry)
          do (when (and step (fifth step)
                        (not (assoc (fifth step) table :test #'equal)))
               (push (cons (fifth step) (subseq (rest step) 0 3)) table)))
    table))

(defun traverse-frames (browser page from to)
  "The entry of PAGE shown goes from FROM to TO: each frame that added an
entry between them goes to its entry at TO.  (A frame that was made again
since is found where it is: its path.)"
  (let ((history (browser-history browser))
        (steps '()))
    (loop for i from (1+ (min from to)) to (max from to)
          for step = (seventh (aref history i))
          do (when (and step (not (find-if (lambda (s) (frame-step-p s (first step) (fifth step)))
                                           steps)))
               (push step steps)))
    (dolist (step (nreverse steps))
      (let* ((path (fifth step))
             (element (or (and path (page-window page)
                               (clairn/script:frame-at-path (page-window page) path))
                          (first step)))
             (entry (frame-entry-at browser page element to path)))
        (when entry
          (destructuring-bind (url state key &optional nav) entry
            (clairn/script:traverse-frame element url state key nav)))))))

;;; ---- the back/forward cache
;;;
;;; As Chrome, a page that is left stays in its history entries (the
;;; fourth of the entry), its scripts frozen; going back or forward shows
;;; it as it was: the values of its fields, the focus, the state of its
;;; scripts.  BROWSER-CACHED lists these pages; TRIM-PAGE-CACHE lets go of
;;; those that no entry refers to and of the farthest beyond the limit.

(defun page-cacheable-p (page)
  "As Chrome: not a page sent with Cache-Control: no-store.  (Listeners for
unload do not keep a page out, as in Chrome since unload is deprecated: the
pages of Yahoo! JAPAN have one, from their advertisements.)"
  (let* ((response (page-response page))
         (control (and response (clairn/net:response-header response "cache-control"))))
    (not (and control (search "no-store" (ascii-downcase control))))))

(defun opener-related-p (browser page)
  "As Chrome: the page of a tab that a script opened (with an opener), or a
page whose scripts opened one, is not kept in the back/forward cache: going
back loads it again (WPT history_back_1.html counts its load events)."
  (let ((context (browser-context browser))
        (window (page-window page)))
    (or (and context (clairn/script:context-opener context) t)
        (and window
             (some (lambda (other)
                     (let ((c (and (not (eq other browser)) (browser-context other))))
                       (and c (eq (clairn/script:context-opener c) window))))
                   (related-contexts browser))))))

(defun forget-page (browser page)
  "PAGE is not kept: its scripts stop; going back to its entries loads it again."
  (when (page-window page)
    (clairn/script:destroy-window (page-window page)))
  (setf (browser-cached browser) (remove page (browser-cached browser)))
  (let ((referrer (page-navigation-referrer page))
        (posted (getf (page-data page) :navigation-request))
        (mark (list :forgotten)))
    (loop for entry across (browser-history browser)
          do (when (eq (fourth entry) page)
               ;; (the referrer stays with the entry: ENTRY-REFERRER; and
               ;; which entries were of the page: SAME-PAGE-ENTRY-P)
               (loop while (< (length entry) 9)
                     do (setf (cdr (last entry)) (list nil)))
               (setf (nth 7 entry) referrer
                     (nth 8 entry) mark
                     (fourth entry) nil)
               ;; (and the request of a form that posted it: ENTRY-REQUEST)
               (when posted
                 (loop while (< (length entry) 11)
                       do (setf (cdr (last entry)) (list nil)))
                 (setf (nth 10 entry) posted))))))

(defun leave-page (browser page)
  "PAGE is no longer shown: it goes to the back/forward cache when it can,
else its scripts stop."
  (let* ((index (browser-index browser))
         (history (browser-history browser))
         (entry (and (<= 0 index (1- (length history))) (aref history index))))
    (when (and entry (page-window page) (eq (fourth entry) page))
      ;; the history entry that is left keeps the values of the form
      ;; controls (the sixth of the entry), for when it is loaded again
      (setf (sixth entry) (clairn/script:save-form-state (page-window page))))
    (cond ((and *cache-left-page* (plusp *page-cache-limit*)
                (find page history :key #'fourth) (page-cacheable-p page)
                (not (opener-related-p browser page)))
           (setf (getf (page-data page) :cached-entry) entry)
           (when (page-window page)
             (clairn/script:freeze-window (page-window page)))
           (pushnew page (browser-cached browser)))
          (t (when (page-window page)
               (clairn/script:unload-window (page-window page)))
             (forget-page browser page)))))

(defun trim-page-cache (browser)
  "Let go of the pages left that no history entry refers to, and of the
farthest from the current entry beyond *PAGE-CACHE-LIMIT*."
  (let ((history (browser-history browser))
        (index (browser-index browser))
        (kept '()))
    (dolist (page (browser-cached browser))
      (let ((distance nil))
        (loop for entry across history
              for i from 0
              do (when (eq (fourth entry) page)
                   (let ((d (abs (- i index))))
                     (when (or (null distance) (< d distance)) (setf distance d)))))
        (if (and distance (not (eq page (browser-page browser))))
            (push (cons distance page) kept)
            (forget-page browser page))))
    (let ((sorted (stable-sort (nreverse kept) #'< :key #'car)))
      (loop for (nil . page) in (nthcdr *page-cache-limit* sorted)
            do (forget-page browser page)))))

(defun restore-cached-page (browser index)
  "Show again the page of the entry INDEX, from the back/forward cache."
  (let* ((entry (aref (browser-history browser) index))
         (page (fourth entry))
         (current (browser-page browser)))
    (when current (leave-page browser current))
    (setf (browser-cached browser) (remove page (browser-cached browser))
          (browser-page browser) page
          (browser-index browser) index
          (browser-error browser) nil
          (browser-hover browser) nil)
    (use-zoom browser (page-zoom browser (page-url page)))
    (unless (and (= (page-width page) (view-width browser))
                 (= (page-height page) (view-height browser))
                 (eql (getf (page-data page) :zoom) (browser-zoom browser)))
      (prepare-page browser page))
    ;; where the page was scrolled: no scroll event, as Chrome
    (setf (browser-scroll-y browser) (min (page-scroll-y page) (max-scroll browser))
          (browser-scroll-x browser) (max (min-scroll-x browser)
                                          (min (page-scroll-x page) (max-scroll-x browser))))
    (let ((parsed (clairn/url:parse-url (first entry)))
          (window (page-window page)))
      (when parsed (setf (page-url page) parsed))
      (when window
        (clairn/script:navigation-restored window (entry-nav entry))
        (clairn/script:thaw-window window)
        (unless (eq entry (getf (page-data page) :cached-entry))
          ;; another entry of the document than the one that was left
          (let ((from (position (getf (page-data page) :cached-entry)
                                (browser-history browser))))
            (when (or (null from)
                      (/= (top-entry-index browser from) (top-entry-index browser index)))
              (clairn/script:notify-popstate window (first entry) (third entry) (entry-nav entry))
              (set-scroll browser (second entry) (or (fifth entry) 0d0)))
            (when from (traverse-frames browser page from index)))))
      (remf (page-data page) :cached-entry))
    (note-url-changed browser)
    (trim-page-cache browser)
    t))

(defun browser-load (browser url-string scroll-y &rest request)
  "Show the page at URL-STRING.  True when it could be loaded.  REQUEST:
:method, :body and :content-type of a form submission, :referrer (the URL
of the page that navigates)."
  (handler-case
      (let* ((url (or (clairn/url:parse-url url-string)
                      (error "~S is not a URL" url-string)))
             (current (browser-page browser))
             (fragment (clairn/url:url-fragment url))   ; the fragment to scroll to
             (same-document nil)       ; true: the page stays, only the fragment changes
             (script-y nil)            ; where the scripts scrolled while the page loaded
             (script-x 0d0))
        (cond
          ((and current (clairn/url:url-fragment url)
                (loop for (key) on request by #'cddr
                      always (member key '(:referrer :referrer-policy :history)))
                (clairn/url:url-equal url (page-url current) :fragment nil))
           ;; the same document: only scroll
           (setf (page-url current) url
                 same-document t))
          (t
           (let* ((old-zoom (browser-zoom browser))
                  (page (handler-case
                            (let ((*page-context* (and (browser-scripting browser)
                                                       (browser-script-context browser))))
                              ;; (the scripts of the page see its zoom while it loads)
                              (use-zoom browser (page-zoom browser url))
                              (unwind-protect
                                   (apply #'load-page url :width (view-width browser)
                                                          :height (view-height browser)
                                                          :scripting (browser-scripting browser)
                                                          request)
                                ;; (the page is shown, or not loaded: the
                                ;; context shows BROWSER-PAGE)
                                (when (browser-context browser)
                                  (setf (clairn/script:context-loading (browser-context browser))
                                        nil))))
                          (download-response (c)
                            (use-zoom browser old-zoom)
                            (return-from browser-load (browser-download browser c)))
                          ;; (a 204 or 205: the page that was shown stays, as
                          ;; the initial about:blank of a new window)
                          (no-content-response ()
                            (use-zoom browser old-zoom)
                            (return-from browser-load nil))
                          (error (e)
                            (use-zoom browser old-zoom)
                            (error e)))))
             ;; the referrer is kept: going back to the page, or reloading
             ;; it, sends the Referer again (and the same SameSite cookies)
             (let ((referrer (getf request :referrer)))
               (setf (getf (page-data page) :navigation-referrer)
                     (if (or (null referrer) (stringp referrer))
                         referrer
                         (clairn/url:url-string referrer))))
             ;; the request of a form that posted the document (not when a
             ;; redirect made it a GET): going back to its entry, or
             ;; reloading it, sends it again (HTML: the POST resource of the
             ;; document state)
             (let ((method (getf request :method)))
               (when (and method (string/= method "GET")
                          (clairn/url:url-equal url (page-url page) :fragment nil))
                 (setf (getf (page-data page) :navigation-request)
                       (list (clairn/url:url-string (page-url page)) method
                             (getf request :body) (getf request :content-type)))))
             (when (and (clairn/url:url-fragment url)
                        (null (clairn/url:url-fragment (page-url page))))
               (setf (clairn/url:url-fragment (page-url page)) (clairn/url:url-fragment url)))
             (when current (leave-page browser current))
             (setf (browser-page browser) page)
             ;; as Chrome: the fragment of the URL that the scripts gave the
             ;; page while it loaded (replaceState, pushState)
             (let ((last (car (last (getf (page-data page) :load-history)))))
               (when last
                 (let ((parsed (clairn/url:parse-url (first last))))
                   (when parsed (setf fragment (clairn/url:url-fragment parsed))))))
             (when (or (plusp (page-scroll-y page)) (/= 0 (page-scroll-x page)))
               (setf script-y (page-scroll-y page)
                     script-x (page-scroll-x page)
                     (page-scroll-y page) 0d0
                     (page-scroll-x page) 0d0))
             (when (page-window page)
               (install-page-hooks browser page)
               ;; a navigation that the scripts asked for while the page loaded
               (let ((pending (getf (page-data page) :pending-navigation))
                     (delta (getf (page-data page) :pending-go)))
                 (remf (page-data page) :pending-go)
                 (cond (pending
                        (setf (browser-pending browser) (list* :navigate pending)))
                       ;; (after BROWSER-NAVIGATE adds the entries of its
                       ;; pushState: BROWSER-SETTLE)
                       (delta (setf (browser-pending browser) (list :go delta))))))
             (prepare-page browser page))))
        (unless same-document
          (setf (browser-scroll-y browser) 0d0
                (browser-scroll-x browser) 0d0))
        (setf (browser-error browser) nil
              (browser-hover browser) nil)
        (note-url-changed browser)
        (cond (scroll-y (set-scroll browser scroll-y))
              (fragment (scroll-to-fragment browser fragment :smooth same-document)
                        (focus-fragment-target browser fragment))
              (script-y (set-scroll browser script-y script-x)))
        t)
    (error (e)
      (setf (browser-error browser) (format nil "~A" e))
      nil)))

(defun browser-download (browser condition)
  "The response that BROWSER-LOAD got is a file: the application saves it
(REQUEST-DOWNLOAD); the page stays."
  (handler-case
      (request-download browser (download-response-response condition)
                        (download-response-filename condition))
    (error (e)
      (setf (browser-error browser) (format nil "download failed: ~A" e))))
  nil)

(defun remember-scroll (browser)
  (let ((index (browser-index browser)))
    (when (<= 0 index (1- (length (browser-history browser))))
      (let ((entry (aref (browser-history browser) index)))
        (setf (second entry) (browser-scroll-y browser))
        (if (cddddr entry)
            (setf (fifth entry) (browser-scroll-x browser))
            (setf (cdr (last entry)) (list (browser-scroll-x browser))))))))

(defun browser-navigate (browser url-string &rest request &key replace &allow-other-keys)
  "Go to URL-STRING, adding it to the history (REPLACE: in place of the current entry)."
  (remember-scroll browser)
  (when (let* ((index (browser-index browser))
               (new (if (and replace (>= index 0)) index (1+ index)))
               (*load-history-position* (cons (1+ new) new))
               (*cache-left-page* (not (and replace (>= index 0))))
               (clairn/script:*navigation-load*
                 (list (browser-navigation browser)
                       (cond ((getf request :reload) :reload)
                             ((and replace (>= index 0)) :replace)
                             (t :push)))))
          (apply #'browser-load browser url-string nil
                 (loop for (k v) on request by #'cddr
                       unless (eq k :replace) append (list k v))))
    (let ((history (browser-history browser))
          (entry (list (browser-url browser) 0d0 nil (browser-page browser) 0d0 nil)))
      ;; (the entry that the document got as it loaded: those of the
      ;; pushState of its scripts follow, ADOPT-LOAD-HISTORY)
      (setf (entry-nav entry) (let ((page (browser-page browser)))
                                (or (and page (page-window page)
                                         (clairn/script:window-nav-entry (page-window page) t))
                                    (page-nav page))))
      (cond ((and replace (<= 0 (browser-index browser) (1- (length history))))
             (setf (aref history (browser-index browser)) entry))
            (t
             ;; (the frames of the page left lose their entries after the
             ;; current one: dispose when it comes back)
             (let ((index (browser-index browser)))
               (when (<= 0 index (1- (length history)))
                 (let ((left (fourth (aref history index))))
                   (when left (prune-frame-entries browser left nil)))))
             (setf (fill-pointer history) (1+ (browser-index browser)))
             (vector-push-extend entry history)
             (setf (browser-index browser) (1- (length history)))))
      (trim-page-cache browser)
      (adopt-load-history browser))
    t))

(defun browser-go (browser delta)
  (let ((history (browser-history browser))
         (index (+ (browser-index browser) delta)))
    (when (<= 0 index (1- (length history)))
      (remember-scroll browser)
      (let ((entry (aref history index))
            (page (browser-page browser)))
        (cond
          ((and page (page-window page) (eq (fourth entry) page))
           ;; an entry of the document that is shown: the scripts are told
           (let ((from (browser-index browser))
                 (old-url (page-url page)))
             (setf (browser-index browser) index)
             ;; (not when only the entries of frames differ)
             (when (/= (top-entry-index browser from) (top-entry-index browser index))
               (let ((parsed (clairn/url:parse-url (first entry))))
                 (when parsed (setf (page-url page) parsed)))
               ;; (if the scripts take it over (the Navigation API), the
               ;; scroll position of the entry is restored when they say)
               (let ((x (second entry)) (y (or (fifth entry) 0d0)))
                 (clairn/script:navigation-scroll-restorer
                  (page-window page)
                  (lambda ()
                    (when (eq (browser-page browser) page)
                      (set-scroll browser x y)))))
               (let ((result (clairn/script:notify-popstate (page-window page) (first entry)
                                                            (third entry) (entry-nav entry))))
                 (unless result
                   ;; the navigate event canceled it: the page stays
                   (setf (browser-index browser) from
                         (page-url page) old-url)
                   (return-from browser-go nil))
                 (note-url-changed browser)
                 (unless (eq result :intercepted)
                   (clairn/script:navigation-scroll-restorer (page-window page) nil))
                 (cond
                   ((eq result :intercepted))
                   ;; scroll restoration "auto": as Chrome, an entry with a fragment
                   ;; whose target is there goes to the target; otherwise to where the
                   ;; entry was scrolled when it was left
                   ((not (clairn/script:manual-scroll-restoration-p (page-window page)))
                    (let ((fragment (clairn/url:url-fragment (page-url page))))
                      (if (and fragment (fragment-target browser fragment))
                          (progn (scroll-to-fragment browser fragment)
                                 (focus-fragment-target browser fragment))
                          (set-scroll browser (second entry) (or (fifth entry) 0d0))))))))
             (traverse-frames browser page from index))
           t)
          ((and (fourth entry) (member (fourth entry) (browser-cached browser)))
           (when (and page (page-window page))
             (clairn/script:navigation-traverse-away (page-window page) (entry-nav entry)))
           (restore-cached-page browser index))
          ((let ((*load-history-position* (cons (length history) index))
                 (clairn/script:*navigation-load*
                   (progn
                     (when (and page (page-window page))
                       (clairn/script:navigation-traverse-away (page-window page)
                                                               (entry-nav entry)))
                     (list (browser-navigation browser) :traverse (entry-nav entry))))
                 (*restore-form-state* (sixth entry))
                 ;; (its frames go to their entries)
                 (*frame-restore* (frame-restore-table
                                   browser index (lambda (e) (same-page-entry-p e entry)))))
             (apply #'browser-load browser (first entry) (second entry)
                    :referrer (entry-referrer entry) :history t
                    ;; (HTML: the POST of a form is sent again)
                    (entry-request entry)))
           (setf (browser-index browser) index
                 (fourth entry) (browser-page browser))
           (let ((nav (page-nav (browser-page browser)))
                 (old (entry-nav entry)))
             ;; (the entries that had the document left are of this one)
             (when nav
               (loop for e across history
                     do (when (or (eq e entry) (and old (eq (entry-nav e) old)))
                          (setf (entry-nav e) nav)))))
           (when (fifth entry)
             (set-scroll browser (browser-scroll-y browser) (fifth entry)))
           (trim-page-cache browser)
           (adopt-load-history browser)
           t))))))

(defun page-navigation-referrer (page)
  "The URL string of the page that navigated to PAGE, or NIL (BROWSER-LOAD)."
  (and page (getf (page-data page) :navigation-referrer)))

(defun entry-referrer (entry)
  "The referrer of the history ENTRY: of its page, or kept when the page
was let go (FORGET-PAGE)."
  (or (page-navigation-referrer (fourth entry)) (nth 7 entry)))

(defun entry-request (entry)
  "The request to send again for the history ENTRY: :method, :body and
:content-type of the form that posted its document (BROWSER-LOAD), when
ENTRY is the entry of that URL; else NIL (a GET)."
  (let ((posted (or (let ((page (fourth entry)))
                      (and page (getf (page-data page) :navigation-request)))
                    (nth 10 entry)))
        (url (clairn/url:parse-url (first entry))))
    (when (and posted url
               (clairn/url:url-equal url (clairn/url:parse-url (first posted)) :fragment nil))
      (list :method (second posted) :body (third posted) :content-type (fourth posted)))))

(defun browser-navigate-soon (browser url-string &rest request)
  "Go to URL-STRING (BROWSER-NAVIGATE with REQUEST) when BROWSER next
settles (BROWSER-SETTLE), as a navigation that a script asked for."
  (setf (browser-pending browser) (list* :navigate url-string request))
  (clairn/platform:schedule-tick 0))

(defun browser-back (browser) (browser-go browser -1))
(defun browser-forward (browser) (browser-go browser 1))

(defun browser-can-go-p (browser delta)
  "True when the session history has an entry DELTA entries from the current one."
  (<= 0 (+ (browser-index browser) delta) (1- (length (browser-history browser)))))

(defun browser-reload (browser)
  (let ((old (browser-page browser)))
    (when old
      (let ((url (browser-url browser)) (scroll (browser-scroll-y browser))
            (scroll-x (browser-scroll-x browser))
            (history (browser-history browser))
            (index (browser-index browser))
            ;; (the POST of a form is sent again, as Chrome after it asks)
            (posted (and (<= 0 (browser-index browser) (1- (length (browser-history browser))))
                         (entry-request (aref (browser-history browser)
                                              (browser-index browser))))))
        (clear-resource-cache)
        ;; the old page is left: its scripts stop
        (when (page-window old)
          (clairn/script:unload-window (page-window old))
          (clairn/script:destroy-window (page-window old)))
        (setf (browser-page browser) nil)
        (let* ((loaded (let ((*load-history-position*
                               (cons (max 1 (length history)) (max 0 index)))
                             (clairn/script:*navigation-load*
                               (list (browser-navigation browser) :reload)))
                         (apply #'browser-load browser url scroll
                                :referrer (page-navigation-referrer old)
                                :reload t posted)))
               (new (and loaded (browser-page browser))))
          ;; as Chrome: the entries of the old document are those of the
          ;; new one (going back to one of them is within the document)
          ;; (as Chrome, the frames load their src again; the entries of
          ;; the frames find them by where they are: FRAME-STEP-P)
          (loop for entry across history
                for i from 0
                do (when (or (eq (fourth entry) old) (= i index))
                     (setf (fourth entry) new)))
          (when new
            (setf (getf (page-data new) :frame-initial)
                  (getf (page-data old) :frame-initial)))
          (when loaded
            (set-scroll browser (browser-scroll-y browser) scroll-x)
            (adopt-load-history browser)
            t))))))

(defun browser-resize (browser width height)
  (setf (browser-width browser) (max 100 width)
        (browser-height browser) (max 100 height))
  (fit-page-to-window browser))

(defun fit-page-to-window (browser)
  "The window's size or zoom changed: the page is laid out for it again.  True."
  (when (browser-page browser)
    (prepare-page browser (browser-page browser))
    (adopt-anchored-scroll browser)
    (set-scroll browser (browser-scroll-y browser))
    (when (page-window (browser-page browser))
      (clairn/script:notify-resize (page-window (browser-page browser)))))
  t)

;;; ---- the browsing context of the scripts

(defun browser-script-context (browser)
  "The clairn/script browsing context of BROWSER, which the windows of its pages get."
  (or (browser-context browser)
      (setf (browser-context browser)
            (clairn/script:make-browsing-context
             :current (lambda () (browser-window browser))
             :open-fn (lambda (url &rest keys)
                        (let ((opened (apply #'request-open browser url keys)))
                          (and opened (browser-script-context opened))))
             :find-fn (lambda (name)
                        (let ((found (request-find browser name)))
                          (and found (browser-script-context found))))
             :close-fn (lambda ()
                         (setf (browser-pending browser) (list :close))
                         (clairn/platform:schedule-tick 0))
             :focus-fn (lambda () (request-focus browser))
             :link-click-fn (lambda (&rest keys) (apply #'request-link-click browser keys))))))

(defun browser-name (browser)
  "The window.name of BROWSER (\"\" when its scripts never ran)."
  (let ((context (browser-context browser)))
    (if context (clairn/script:context-name context) "")))

(defun browser-closed-p (browser)
  "True when BROWSER was closed (BROWSER-DISCARD)."
  (let ((context (browser-context browser)))
    (and context (clairn/script:context-closed context) t)))

(defun browser-forget-pages (browser)
  "The scripts of the pages of BROWSER stop."
  (let ((page (browser-page browser)))
    (when (and page (page-window page))
      (clairn/script:destroy-window (page-window page))))
  (dolist (page (browser-cached browser))
    (when (page-window page)
      (clairn/script:destroy-window (page-window page))))
  (setf (browser-cached browser) '()))

(defun browser-discard (browser)
  "BROWSER is closed (the application closed it): window.closed is true, the
scripts of its pages stop."
  (when (browser-context browser)
    (setf (clairn/script:context-closed (browser-context browser)) t))
  (browser-forget-pages browser))

;;; ---- browsing contexts without a window

(defun browser-navigate-opened (browser url &rest request)
  "BROWSER, a browsing context that a page just opened (REQUEST: the keys of
BROWSER-NAVIGATE), goes to URL.  As Chrome, with scripts it first has its
initial about:blank document, which the page that opened it may use at
once, then goes to URL; HTML (the window open steps): a URL that matches
about:blank (about:blank#foo) is that of the initial document."
  (let* ((parsed (clairn/url:parse-url url))
         (blank (and parsed
                     (string= (clairn/url:url-scheme parsed) "about")
                     (string= (clairn/url:url-path-string parsed) "blank"))))
    (cond ((not (browser-scripting browser))
           (apply #'browser-navigate browser url request))
          (t
           (let ((*initial-about-blank* t))
             (browser-navigate browser (if blank url "about:blank")))
           ;; (as Chrome: the initial about:blank of a context that goes on
           ;; to its URL has no load event, so that the opener's onload
           ;; is that of the document of the URL)
           (unless (or blank (null (browser-page browser)))
             (setf (getf (clairn/dom:node-plist (page-document (browser-page browser)))
                         :no-load-event)
                   t))
           (unless blank
             (apply #'browser-navigate-soon browser url :replace t request))))))

(defun make-headless-embedder ()
  "An embedder for runs without a window (the tools of the core, the
tests, scripts/wpt-run): the browsing contexts that the pages open
(window.open, a link to a new target) are made, shown nowhere, and their
scripts run with those of the others (BROWSER-RUN-LOOP).  As in Chrome, a
new context first has an empty document (about:blank, which the script
that opened it may use at once), then goes to its URL."
  (let ((browsers '()) (embedder nil))
    (labels ((note (browser)
               (unless (member browser browsers)
                 (setf browsers (append browsers (list browser)))))
             (open-context (browser url &rest request
                            &key (name "") opener background referrer &allow-other-keys)
               (declare (ignore background))
               (note browser)
               (let* ((new (make-browser :width (browser-width browser)
                                         :height (browser-height browser)
                                         :view-top (browser-view-top browser)
                                         :scripting (browser-scripting browser)
                                         :embedder embedder))
                      (context (browser-script-context new))
                      (request (loop for (k v) on request by #'cddr
                                     unless (member k '(:name :opener :background :referrer))
                                       append (list k v))))
                 (note new)
                 (setf (clairn/script:context-name context) name
                       (clairn/script:context-opener context) opener
                       (clairn/script:context-by-script context) t)
                 (apply #'browser-navigate-opened new url :referrer referrer request)
                 new)))
      (setf embedder
            (make-embedder
             :open-fn #'open-context
             :find-fn (lambda (browser name)
                        (note browser)
                        (and (plusp (length name))
                             (find-if (lambda (b)
                                        (and (string= (browser-name b) name)
                                             (not (browser-closed-p b))))
                                      browsers)))
             :close-fn (lambda (browser)
                         (browser-discard browser)
                         (setf browsers (remove browser browsers)))
             :contexts-fn (lambda (browser)
                            (note browser)
                            browsers))))
    embedder))

;;; ---- scripts

(defun browser-window (browser)
  "The clairn/script window of the page that is shown, or NIL."
  (let ((page (browser-page browser)))
    (and page (page-window page))))

(defun ensure-input-window (browser)
  "The page shown, when it has no scripts, gets a window whose scripts do
not run as the user first acts on it (ATTACH-SCRIPTLESS-WINDOW): its form
controls, selection and links then work as on a page with scripts.  The
window of the page, or NIL."
  (let ((page (browser-page browser)))
    (when (and page (null (page-window page)) (not (page-scripting page))
               (page-document page))
      (attach-scriptless-window page)
      (install-page-hooks browser page)
      (install-history-hooks browser page))
    (browser-window browser)))

(defun static-frame-node-p (browser node)
  "True when NODE is in the document of a frame of a page without scripts
(a frame without a window: its links are followed as without scripts)."
  (let ((page (browser-page browser))
        (document (and node (clairn/dom:node-document node))))
    (and page document (not (page-scripting page))
         (not (eq document (page-document page)))
         (not (pressed-frame browser node)))))

(defun node-at (browser x y)
  "The DOM node at the window position X, Y, or NIL."
  (let ((page (browser-page browser)))
    (and page (page-boxes page) (>= y (browser-view-top browser))
         (clairn/layout:hit-test (page-boxes page) (+ x (browser-scroll-x browser))
                                 (+ (- y (browser-view-top browser)) (browser-scroll-y browser))
                                 :scroll-x (browser-scroll-x browser)
                                 :scroll-y (browser-scroll-y browser)))))

(defun click-window (browser node)
  "The window that gets a click on NODE: that of the frame whose document
NODE is in (a link there goes where its target says: the frame, the page,
another browsing context)."
  (let ((top (browser-window browser))
         (page (browser-page browser))
         (document (clairn/dom:node-document node)))
    (or (and document page (not (eq document (page-document page)))
             (let ((frame (frame-page-of-document page document 0)))
               (and frame (page-window frame))))
        top)))

(defun frame-page-of-document (page document depth)
  "The page of the frame under PAGE that shows DOCUMENT, or NIL."
  (when (< depth 4)
    (clairn/dom:do-descendants (node (page-document page) nil)
      (when (and (clairn/dom:element-p node)
                 (string= (clairn/dom:element-local-name node) "iframe"))
        (let ((frame (frame-page node)))
          (when frame
            (when (eq (page-document frame) document) (return frame))
            (let ((inner (frame-page-of-document frame document (1+ depth))))
              (when inner (return inner)))))))))

(defvar *pending-hover* nil
  "Where the pointer moved to, when the page has not been told yet: (time x
y ctrl shift alt meta still); STILL: it did not move, what is under it did
(a scroll).")

(defconstant +held-move-ms+ 16
  "While a button is held, the page is told where the pointer is at most
this often (ms): about once a frame, as Chrome sends its pointermove.")

(defun held-press-p (browser)
  "True while a button pressed on the page is held (and what it drags is
not the selected text or an element, which gets drag events instead)."
  (let ((press (browser-press browser)))
    (and (eq (getf press :kind) :page) (not (getf press :dragging)))))

(defun held-move-due-p (browser)
  "True when the page is to be told now where the held pointer moved: a
drag follows the pointer (the page's pointermove moves what it drags),
without the pointer resting first as the hover waits for.  The first move
of a press at once, then once a frame (the press keeps when it last told
the page, as :HELD-AT)."
  (and *pending-hover* (held-press-p browser)
       (let ((at (getf (browser-press browser) :held-at)))
         (or (null at)
             (>= (- (clairn/platform:current-time-ms) at) +held-move-ms+)))))

(defun apply-held-move (browser)
  "Tell the page where the held pointer is (HELD-MOVE-DUE-P)."
  (setf (getf (browser-press browser) :held-at) (clairn/platform:current-time-ms))
  (apply-pending-hover browser))

(defun apply-pending-hover (browser &optional (press (browser-press browser)))
  "Tell the scripts and the styles (:hover) where the pointer is.  PRESS:
the button held (BROWSER-PRESS), whose frame has the mouse events."
  (let ((pending *pending-hover*)
        (window (browser-window browser)))
    (setf *pending-hover* nil)
    (when (and pending window)
      (destructuring-bind (x y &optional ctrl shift alt meta still) (rest pending)
        (clairn/script:set-hover-target window (or (pressed-frame-node browser press x y)
                                                   (node-at browser x y)
                                                   ;; (as Chrome, where no box is:
                                                   ;; the root element)
                                                   (and (>= y (browser-view-top browser))
                                                        (clairn/dom:document-element
                                                         (page-document (browser-page browser)))))
                                        x (- y (browser-view-top browser))
                                        :ctrl ctrl :shift shift :alt alt :meta meta
                                        :move (not still))))))

(defun hover-after-scroll (browser)
  "As Chrome, when a script or the user scrolled the page, a frame or a
scroll container, what the pointer is over now has its mouseover (and
:hover) at once, without a mousemove.  True when the hover state changed."
  (let ((window (browser-window browser))
        (press (browser-press browser)))
    (when (and window (clairn/script:take-hover-stale window)
               *pointer* (null *pending-hover*)
               (not (getf press :dragging)))
      (setf *pending-hover* (list (clairn/platform:current-time-ms)
                                  (car *pointer*) (cdr *pointer*) nil nil nil nil t))
      (apply-pending-hover browser))))

(defun pressed-frame-node (browser press x y)
  "While the button of PRESS (BROWSER-PRESS) pressed in a frame is held, the
node that the mouse events at X, Y go to: as Chrome, those of the
document of that frame (what is there in it, or its root element), even
outside the frame.  NIL when it was not pressed in a frame."
  (let* ((frame (and (eq (getf press :kind) :page)
                     (eq (getf press :page) (browser-page browser))
                     (getf press :frame)))
         (view (and frame (view-of-frame browser frame))))
    (when view
      (let ((node (node-at browser x y))
            (document (page-document frame)))
        (if (and node (eq (clairn/dom:node-document node) document))
            node
            (or (and (page-boxes frame)
                     (let ((hit (clairn/layout:hit-test
                                 (page-boxes frame)
                                 (+ (- x (frame-view-x view)) (frame-view-sx view))
                                 (+ (- y (frame-view-y view)) (frame-view-sy view))
                                 :scroll-x (frame-view-sx view)
                                 :scroll-y (frame-view-sy view))))
                       (and hit (eq (clairn/dom:node-document hit) document) hit)))
                (clairn/dom:document-element document)))))))

(defun traversal-target (browser delta)
  "What BROWSER-GO-QUEUED does for history.go(DELTA) asked when no traversal
is queued: as Chrome, the entry DELTA from the current one is the target,
found now; a pushState or fragment that the scripts add before it is done
does not move it (WPT the-history-interface/001), and one that the
pushState removed is not gone to.  (A delta of 0, a reload, stays.)"
  (let ((history (browser-history browser))
        (index (+ (browser-index browser) delta)))
    (if (and (/= delta 0) (<= 0 index (1- (length history))))
        (let ((entry (aref history index)))
          (lambda ()
            (let ((i (position entry (browser-history browser))))
              (and i (- i (browser-index browser))))))
        delta)))

(defvar *traversal-going* nil
  "While BROWSER-GO-QUEUED goes through the entries of a browser: a cons of
the browser and the functions of the traversals that its scripts asked for
meanwhile (in its navigate, popstate or pagehide events).")

(defun traversal-going-p (browser)
  (and *traversal-going* (eq (car *traversal-going*) browser)))

(defun after-traversal (browser function)
  "Call FUNCTION, which queues a traversal that the scripts of BROWSER asked
for, now; or, during a traversal of BROWSER, at the next BROWSER-SETTLE,
after the tasks that the traversal queued and those of the other contexts
(as Chrome, whose browser process does them: the hashchange of the one
before comes first; WPT navigate-history-traversal-during-onnavigate)."
  (if (traversal-going-p browser)
      (push function (cdr *traversal-going*))
      (funcall function)))

(defun browser-go-queued (browser deltas)
  "history.go of each of DELTAS, in order.  HTML: a traversal that the
document which asked for it no longer shows does nothing; as Chrome, once
one leaves the document, the rest are dropped (WPT traverse_the_history_2;
fragments of one document all go, the-history-interface/004)."
  (let ((asked (let ((*traversal-going* (list browser)))
                 (browser-go-queued-1 browser deltas)
                 (cdr *traversal-going*))))
    (when asked
      (setf (browser-after-traversal browser)
            (append (browser-after-traversal browser) (reverse asked)))
      (clairn/platform:schedule-tick 0))))

(defun browser-go-queued-1 (browser deltas)
  (let ((page (browser-page browser)))
    (dolist (delta deltas)
      (unless (eq (browser-page browser) page) (return))
      (let ((canceled (and (consp delta) (cdr delta)))
            (delta (if (consp delta) (car delta) delta)))
        (if (functionp delta)
            ;; (navigation.traverseTo(): its distance once the ones before
            ;; are done; none when they reached its entry)
            (let ((d (funcall delta)))
              (when (and d (/= d 0) (not (browser-go browser d)) canceled)
                ;; (the navigate event of the page canceled it)
                (funcall canceled)))
            (when (and (not (browser-go browser delta)) canceled (/= delta 0))
              (funcall canceled)))))))

(defun browser-settle (browser)
  "After scripts ran: do what they asked for (a navigation) and bring the
page up to date.  True when the window has to be drawn again."
  (let ((changed nil))
    (mapc #'funcall (shiftf (browser-after-traversal browser) '()))
    (loop repeat 4
          do (let ((pending (browser-pending browser)))
               (unless pending (return))
               (setf (browser-pending browser) nil)
               (setf changed t)
               (ecase (first pending)
                 (:navigate (apply #'browser-navigate browser (rest pending)))
                 (:go (browser-go-queued browser (rest pending)))
                 ;; window.close()
                 (:close (request-close browser) (return)))))
    (let ((page (browser-page browser)))
      (when (and page (page-window page) (page-dirty-p page))
        (page-flush page)
        (when (page-paint-dirty page)
          (let ((start (clairn/platform:current-time-ms)))
            (paint-page page)
            (note-time page :paint start)))
        (adopt-anchored-scroll browser)
        (set-scroll browser (browser-scroll-y browser))
        (setf changed t))
      ;; (a layout that a script asked for may have moved the anchor)
      (when (and page (adopt-anchored-scroll browser))
        (setf changed t))
      (when (browser-scrolled browser)
        (setf (browser-scrolled browser) nil changed t))
      (when (and page (hover-after-scroll browser))
        (page-flush page)
        (setf changed t)))
    (or (take-selection-redraw browser) changed)))

(defun adopt-anchored-scroll (browser)
  "When the layout scrolled the page to keep its anchor in place (scroll
anchoring), the window follows; a smooth scroll of the user that is going on
goes to the same content (as Chrome).  True when it did."
  (let ((page (browser-page browser)))
    (when (and page (getf (page-data page) :scroll-anchored))
      (remf (page-data page) :scroll-anchored)
      (let ((x (browser-scroll-x browser)) (y (browser-scroll-y browser))
            (going (user-scroll-of browser '(:viewport nil))))
        (set-scroll browser (page-scroll-y page) (page-scroll-x page))
        (when (and going (= x (uscroll-x going)) (= y (uscroll-y going)))
          (move-user-scroll going (- (browser-scroll-x browser) x)
                            (- (browser-scroll-y browser) y))))
      t)))

(defun browser-run-loop (browser &key (max-ms 3000))
  "Without a window: let the scripts of the page run until they are idle;
those of the browsing contexts that run with it too (EMBEDDER-CONTEXTS-FN:
one that a script opened loads)."
  (apply-pending-hover browser)
  (finish-user-scrolls browser)
  (loop repeat 3
        do (dolist (context (cons browser (remove browser (related-contexts browser))))
             (when (member context (related-contexts browser))
               (context-run-loop context max-ms)))
           (unless (some (lambda (b) (or (browser-pending b) (browser-after-traversal b)))
                         (related-contexts browser))
             (return)))
  browser)

(defun traversal-pending-p (browser)
  (eq (first (browser-pending browser)) :go))

(defun context-run-loop (browser max-ms)
  "Without a window: run the scripts of the page of BROWSER, one browsing
context, until they are idle (up to MAX-MS ms each time)."
  (loop repeat 5
        do (let ((page (browser-page browser)))
             (when (and page (page-loop page))
               ;; (a traversal that the scripts asked for is done as soon
               ;; as their task ends, as a window does at its next tick:
               ;; not after the timers that come later)
               (run-page-loop page :max-ms max-ms
                                   :until (lambda () (traversal-pending-p browser))))
             (browser-settle browser)
             (unless (browser-pending browser) (return)))))

(defun browser-wait (browser ms)
  "Without a window: let MS ms pass for the scripts of the page (the
`wait` command).  The timers that become due meanwhile fire, also those
more than a second ahead that BROWSER-RUN-LOOP leaves; it returns earlier
when nothing more would happen in that time.  A page that a script goes
to meanwhile has the rest of the time."
  (let ((end (+ (clairn/platform:current-time-ms) ms)))
    (apply-pending-hover browser)
    ;; a dragged selection with the pointer beyond an edge: it scrolls as
    ;; with the ticks of a window, each 16 ms
    (loop repeat (floor ms 16)
          while (selection-autoscroll browser)
          do (let ((page (browser-page browser)))
               (when (and page (page-loop page))
                 (clairn/loop:run-for (page-loop page) 16)
                 (page-flush page))))
    (loop
      (let ((page (browser-page browser))
            (left (- end (clairn/platform:current-time-ms))))
        (when (and page (page-loop page) (plusp left))
          ;; (a traversal that the scripts asked for is done as soon as
          ;; their task ends, then the time goes on)
          (clairn/loop:run-for (page-loop page) left :until (lambda () (traversal-pending-p browser)))
          (page-flush page))
        (let ((traversal (traversal-pending-p browser)))
          (browser-settle browser)
          (when (and (not traversal)
                     (eq page (browser-page browser)) (null (browser-pending browser)))
            (return)))
        (when (<= (- end (clairn/platform:current-time-ms)) 0)
          (return))))
    ;; then as after any command: until the scripts are idle
    (browser-run-loop browser :max-ms 100))
  browser)

;;; ---- links

(defun link-at (browser x y)
  "The URL string of the link at the window position X, Y, or NIL; then its
download attribute and the element."
  (let ((page (browser-page browser)))
    (when (and page (page-boxes page) (>= y (browser-view-top browser)))
      (let ((node (clairn/layout:hit-test (page-boxes page) (+ x (browser-scroll-x browser))
                                          (+ (- y (browser-view-top browser))
                                             (browser-scroll-y browser))
                                          :scroll-x (browser-scroll-x browser)
                                          :scroll-y (browser-scroll-y browser))))
        (do ((n node (clairn/dom:node-parent n)))
            ((null n) nil)
          (when (and (clairn/dom:element-p n)
                     (member (clairn/dom:element-local-name n) '("a" "area") :test #'string=)
                     (clairn/dom:get-attribute n "href"))
            ;; (the link may be in the document of a frame)
            (let ((url (resolve-url (or (clairn/dom:node-document n) (page-document page))
                                    (clairn/dom:get-attribute n "href"))))
              (return (and url (values (clairn/url:url-string url)
                                       (clairn/dom:get-attribute n "download")
                                       n))))))))))

;;; ---- drawing

(defvar *ui-font* nil)

(defun ui-font ()
  (or *ui-font*
      (setf *ui-font* (clairn/platform:open-font '(:sans-serif) 14 400 nil))))

(defun scrollbar-thumb (browser axis)
  "Where the thumb of the page's scroll bar AXIS (:y at the right edge, :x
at the bottom edge) is drawn in the window (window px): start (top or
left), length, and the length of the track it moves along; NIL when the
page does not scroll that way."
  (if (eq axis :y)
      (let ((total (content-height browser))
            (area (view-height browser)))
        (when (> total (+ area 1))
          (let* ((track (page-area-height browser))
                 (thumb (max 24d0 (* track (/ area total)))))
            (values (+ (browser-view-top browser)
                       (* (- track thumb) (/ (browser-scroll-y browser) (- total area))))
                    thumb track))))
      (let ((total (content-width browser))
            (area (view-width browser)))
        (when (> total (+ area 1))
          (let* ((track (- (browser-width browser) 10))
                 (thumb (max 24d0 (* track (/ area total)))))
            (values (* (- track thumb) (/ (- (browser-scroll-x browser) (min-scroll-x browser))
                                          (- total area)))
                    thumb track))))))

(defun draw-scrollbar (browser canvas)
  (multiple-value-bind (top thumb) (scrollbar-thumb browser :y)
    (when top
      (clairn/platform:canvas-fill-rect canvas (- (browser-width browser) 8) top 6 thumb
                                        120 120 120 0.5d0)))
  ;; across, at the bottom edge
  (multiple-value-bind (left thumb) (scrollbar-thumb browser :x)
    (when left
      (clairn/platform:canvas-fill-rect canvas left (- (browser-height browser) 8) thumb 6
                                        120 120 120 0.5d0))))

;;; ---- dragging the thumbs of the scroll bars

(defun page-thumb-at (browser x y)
  "When X, Y (in the view) is on a thumb of the page's scroll bars: the
press that drags it, a plist (:kind :scrollbar :axis A :grab G)."
  (multiple-value-setq (x y) (window-point browser x y))
  (multiple-value-bind (top thumb) (scrollbar-thumb browser :y)
    (when (and top (>= x (- (browser-width browser) 12)) (<= top y (+ top thumb)))
      (return-from page-thumb-at (list :kind :scrollbar :axis :y :grab (- y top)))))
  (multiple-value-bind (left thumb) (scrollbar-thumb browser :x)
    (when (and left (>= y (- (browser-height browser) 12)) (<= left x (+ left thumb)))
      (list :kind :scrollbar :axis :x :grab (- x left)))))

(defun container-thumb (box)
  "Where the thumb that PAINT-SCROLLBAR draws for the scroll container BOX
is, in page coordinates: left, top, length and the length of its track;
NIL when it has none."
  (multiple-value-bind (content-width content-height) (clairn/layout:box-scroll-extent box)
    (declare (ignore content-width))
    (let ((view (- (clairn/layout:box-height box) (clairn/layout:box-border-top box)
                   (clairn/layout:box-border-bottom box))))
      (when (and (> content-height (+ view 1)) (> view 20)
                 (member (svref (clairn/layout:box-style box) clairn/css:+overflow-y+)
                         '(:auto :scroll)))
        (multiple-value-bind (bx by) (clairn/layout:box-absolute-position box)
          (multiple-value-bind (sx sy) (clairn/layout:box-scroll-offset box)
            (declare (ignore sx))
            (let* ((track (clairn/paint:scrollbar-track box view))
                   (thumb (max 16d0 (* track (/ view content-height))))
                   (range (max 0d0 (- track thumb))))
              (values (- (+ bx (clairn/layout:box-width box))
                         (clairn/layout:box-border-right box) 7)
                      (+ by (clairn/layout:box-border-top box)
                         (* range (/ (- sy (clairn/layout:box-min-scroll-y box))
                                     (- content-height view))))
                      thumb range (- content-height view)))))))))

(defun container-thumb-at (browser x y)
  "When X, Y (in the window) is on the thumb of a scroll container: the
press that drags it, (:kind :scrollbar :box BOX :grab G)."
  (let ((page (browser-page browser)))
    (when (and page (page-boxes page) (>= y (browser-view-top browser)))
      (let ((px (+ x (browser-scroll-x browser)))
            (py (+ (- y (browser-view-top browser)) (browser-scroll-y browser))))
        (dolist (box (clairn/layout:scroll-container-at (page-boxes page) px py) nil)
          (multiple-value-bind (left top thumb) (container-thumb box)
            (when (and left (<= (- left 4) px (+ left 7)) (<= top py (+ top thumb)))
              (return (list :kind :scrollbar :box box :grab (- py top))))))))))

(defun drag-thumb (browser press x y)
  "Move the thumb that PRESS holds so that the point it was held at is at
X, Y.  True when something scrolled."
  (let ((box (getf press :box)) (grab (getf press :grab)))
    (cond
      (box
       (let ((page (browser-page browser)))
         (multiple-value-bind (left top thumb range content-range) (container-thumb box)
           (declare (ignore left thumb))
           (when (and top (plusp range))
             (let* ((py (+ (- y (browser-view-top browser)) (browser-scroll-y browser)))
                    ;; (from the smallest y: negative when it scrolls from
                    ;; the bottom)
                    (sy (- (nth-value 1 (clairn/layout:box-scroll-offset box))
                           (clairn/layout:box-min-scroll-y box)))
                    (track-top (- top (* range (/ sy content-range))))
                    (want (* content-range (/ (max 0d0 (min range (- py grab track-top))) range)))
                    (dy (- want sy)))
               (when (clairn/layout:scroll-box-by box 0d0 dy)
                 (unless (clairn/paint:scroll-layer-box-p box)
                   (paint-page page))
                 ;; the element's scroll event
                 (when (page-window page)
                   (clairn/script:note-element-scroll (clairn/layout:box-node box)
                                                      (page-window page)))
                 t))))))
      ((progn (multiple-value-setq (x y) (window-point browser x y)) nil))
      ((eq (getf press :axis) :y)
       (multiple-value-bind (top thumb track) (scrollbar-thumb browser :y)
         (declare (ignore top))
         (when (and thumb (> track thumb))
           (set-scroll browser (* (max-scroll browser)
                                  (/ (- y grab (browser-view-top browser)) (- track thumb)))))))
      (t
       (multiple-value-bind (left thumb track) (scrollbar-thumb browser :x)
         (declare (ignore left))
         (when (and thumb (> track thumb))
           (set-scroll browser (browser-scroll-y browser)
                       (+ (min-scroll-x browser)
                          (* (- (max-scroll-x browser) (min-scroll-x browser))
                             (/ (- x grab) (- track thumb)))))))))))

;;; ---- the list of an open select element (clairn/script keeps which one is open)

(defun select-list-geometry (browser)
  "The open select of the page and where its list is drawn in the window:
select, x, y, width, row height, labels; NIL when no list is open."
  (let* ((window (browser-window browser))
         (select (and window (clairn/script:open-select window))))
    (when (and select (clairn/dom:element-box select))
      (multiple-value-bind (x y w h)
          (clairn/layout:element-rect select :scroll-x (browser-scroll-x browser)
                                             :scroll-y (browser-scroll-y browser))
        (let* ((labels (clairn/script:select-option-labels select))
               (font (ui-font))
               (width (max w (+ 24 (reduce #'max labels :initial-value 0
                                           :key (lambda (l)
                                                  (clairn/platform:text-width font (first l))))))))
          (values select (- x (browser-scroll-x browser))
                  (+ (- (+ y h) (browser-scroll-y browser)) (browser-view-top browser))
                  width 22 labels))))))

(defun draw-select-list (browser canvas)
  (multiple-value-bind (select x y width row labels) (select-list-geometry browser)
    (when select
      (let* ((zoom (browser-zoom browser))
             (font (if (= zoom 1)
                       (ui-font)
                       (clairn/platform:open-font '(:sans-serif) (* 14 zoom) 400 nil)))
             (height (* row (length labels) zoom)))
        (multiple-value-setq (x y) (window-point browser x y t))
        (setf width (* width zoom) row (* row zoom))
        (clairn/platform:canvas-fill-rect canvas (1- x) (1- y) (+ width 2) (+ height 2) 120 120 120)
        (clairn/platform:canvas-fill-rect canvas x y width height 255 255 255)
        (loop for (label selected disabled) in labels
              for top from y by row
              do (when selected
                   (clairn/platform:canvas-fill-rect canvas x top width row 210 228 255))
                 (let ((shade (if disabled 150 20)))
                   (clairn/platform:canvas-draw-text
                    canvas font label 0 (length label) (+ x (* 8d0 zoom))
                    (+ top (* 4d0 zoom) (clairn/platform:font-ascent font))
                    shade shade shade)))))))

(defun select-list-click (browser x y)
  "A click while a select list is open: an entry is chosen, or the list
closes.  True when the click was for the list."
  (multiple-value-bind (select lx ly width row labels) (select-list-geometry browser)
    (when select
      (let ((window (browser-window browser)))
        (cond ((and (<= lx x (+ lx width)) (<= ly y (+ ly (* row (length labels)))))
               (clairn/script:choose-select-option
                window select (min (1- (length labels)) (floor (- y ly) row)))
               t)
              ;; a click on the select itself: the page gets it, and its
              ;; click closes the list (TOGGLE-SELECT-LIST)
              ((let ((node (pointer-node browser x y)))
                 (loop for n = node then (clairn/dom:node-parent n)
                       while n thereis (eq n select)))
               nil)
              (t (clairn/script:close-select window) nil))))))

(defstruct frame-view
  "Where the window shows the viewport of a document: that of the page,
or of a frame in it."
  window page                    ; the window and the page of the document
  (x 0d0) (y 0d0)                ; the top left corner of the viewport, in the window
  (sx 0d0) (sy 0d0)              ; how far the document is scrolled
  clip)                          ; (x y w h): the part of the window that shows it

(defun top-view (browser)
  "The view of the page itself."
  (let ((top (coerce (browser-view-top browser) 'double-float)))
    (make-frame-view :window (browser-window browser) :page (browser-page browser)
                     :x 0d0 :y top
                     :sx (browser-scroll-x browser) :sy (browser-scroll-y browser)
                     :clip (list 0d0 top (coerce (view-width browser) 'double-float)
                                 (coerce (view-height browser) 'double-float)))))

(defun frame-path (page document depth)
  "The iframes from PAGE down to the frame that shows DOCUMENT: a list of
(iframe . page of the frame), or NIL."
  (when (< depth 4)
    (clairn/dom:do-descendants (node (page-document page) nil)
      (when (and (clairn/dom:element-p node)
                 (string= (clairn/dom:element-local-name node) "iframe"))
        (let ((frame (frame-page node)))
          (when frame
            (when (eq (page-document frame) document)
              (return (list (cons node frame))))
            (let ((inner (frame-path frame document (1+ depth))))
              (when inner (return (cons (cons node frame) inner))))))))))

(defun clip-intersection (a b)
  (destructuring-bind (ax ay aw ah) a
    (destructuring-bind (bx by bw bh) b
      (let ((x (max ax bx)) (y (max ay by)))
        (list x y (max 0d0 (- (min (+ ax aw) (+ bx bw)) x))
              (max 0d0 (- (min (+ ay ah) (+ by bh)) y)))))))

(defun view-of-frame (browser frame)
  "The view of the page of a frame FRAME (NIL: of the page itself), or
NIL when the page does not show it (any more)."
  (let ((view (top-view browser))
        (page (browser-page browser)))
    (cond
      ((null frame) view)
      ((null page) nil)
      (t
       (let ((path (frame-path page (page-document frame) 0)))
         (when path
           (dolist (step path view)
             (let* ((iframe (car step))
                    (box (clairn/dom:element-box iframe)))
               (unless (and box (page-window (cdr step))) (return nil))
               (multiple-value-bind (bx by)
                   (clairn/layout:element-rect iframe :scroll-x (frame-view-sx view)
                                                      :scroll-y (frame-view-sy view))
                 (let ((x (+ (frame-view-x view) (- bx (frame-view-sx view))
                             (clairn/layout:box-border-left box)
                             (clairn/layout:box-padding-left box)))
                       (y (+ (frame-view-y view) (- by (frame-view-sy view))
                             (clairn/layout:box-border-top box)
                             (clairn/layout:box-padding-top box))))
                   (setf view (make-frame-view
                               :window (page-window (cdr step)) :page (cdr step) :x x :y y
                               :sx (page-scroll-x (cdr step)) :sy (page-scroll-y (cdr step))
                               :clip (clip-intersection
                                      (frame-view-clip view)
                                      (list x y (clairn/layout:box-content-width box)
                                            (clairn/layout:box-content-height box)))))))))))))))

(defun drawn-views (browser)
  "The views whose selections are drawn: the page, and the frame where
the last press was."
  (let ((frame (and (browser-select-frame browser)
                    (view-of-frame browser (browser-select-frame browser)))))
    (if frame (list (top-view browser) frame) (list (top-view browser)))))

(defun fill-frame-rect (browser canvas view rect)
  "Fill the rectangle RECT (x y w h, page coordinates of the document of
VIEW) with the color of the highlight."
  (destructuring-bind (x y w h) rect
    (fill-view-rect browser canvas (+ (frame-view-x view) (- x (frame-view-sx view)))
                    (+ (frame-view-y view) (- y (frame-view-sy view)))
                    w h 51 144 255 0.4d0)))

(defun push-view-clip (browser canvas x y w h)
  "Clip the drawing on CANVAS to the rectangle X Y W H of the view (see
VIEW-POINT)."
  (let ((zoom (browser-zoom browser)))
    (multiple-value-bind (wx wy) (window-point browser x y t)
      (clairn/platform:canvas-push-clip canvas wx wy (* w zoom) (* h zoom)))))

(defun selection-span-functions (window)
  "The SPAN and WITHIN functions for CLAIRN/LAYOUT:TEXT-SELECTION-RECTS
of the selection of WINDOW: the text nodes of the range are found first,
not each node compared with it, and only the boxes of their ancestors are
walked."
  (let ((spans (clairn/script:selection-text-spans window))
        (ancestors (make-hash-table :test 'eq)))
    (loop for node being the hash-keys of spans
          do (loop for e = (clairn/dom:node-parent node)
                     then (or (clairn/dom:shadow-root-host e) (clairn/dom:node-parent e))
                   while (and e (not (gethash e ancestors)))
                   do (setf (gethash e ancestors) t)))
    (values (lambda (node)
              (let ((span (gethash node spans)))
                (and span (values (car span) (cdr span)))))
            ;; (the boxes of slotted nodes are below the box of their slot)
            (lambda (element)
              (or (gethash element ancestors)
                  (string= (clairn/dom:element-local-name element) "slot"))))))

(defun draw-selection (browser canvas)
  "The selected text of the page (and of the frame pressed last) is
highlighted (over the text: the color of the highlight with the text
showing through)."
  (unless (browser-error browser)
    (dolist (view (drawn-views browser))
      (let ((window (frame-view-window view))
            (page (frame-view-page view)))
        (when (and window page (page-boxes page)
                   (clairn/script:has-selection-p window))
          (apply #'push-view-clip browser canvas (frame-view-clip view))
          (dolist (rect (multiple-value-bind (span within) (selection-span-functions window)
                          (clairn/layout:text-selection-rects
                           (page-boxes page) span :within within
                           :scroll-x (frame-view-sx view) :scroll-y (frame-view-sy view))))
            (fill-frame-rect browser canvas view rect))
          (clairn/platform:canvas-pop-clip canvas))))))

(defun draw-control-selection (browser canvas)
  "The text selected in the focused text control is highlighted."
  (dolist (view (drawn-views browser))
    (let* ((window (frame-view-window view))
           (control (and window (clairn/script:focused-element window))))
      (when (and control (clairn/script:text-control-p control)
                 (clairn/dom:element-box control))
        (let* ((plist (clairn/dom:node-plist control))
               (start (getf plist :selection-start)) (end (getf plist :selection-end)))
          (apply #'push-view-clip browser canvas (frame-view-clip view))
          (if (and (integerp start) (integerp end) (< start end))
              (dolist (rect (clairn/layout:control-selection-rects
                             control (clairn/script:control-value control) start end
                             :scroll-x (frame-view-sx view) :scroll-y (frame-view-sy view)))
                (fill-frame-rect browser canvas view rect))
              (draw-control-caret browser view canvas control))
          (clairn/platform:canvas-pop-clip canvas))))))

(defun draw-control-caret (browser view canvas control)
  "The caret of the focused text control CONTROL (nothing is selected in
it): a line 1px wide where its selection ends, in the color of its text,
inside its padding box."
  (let* ((value (clairn/script:control-value control))
         (end (getf (clairn/dom:node-plist control) :selection-end))
         (sx (frame-view-sx view)) (sy (frame-view-sy view))
         (rect (clairn/layout:control-caret-rect
                control value (if (and (integerp end) (<= 0 end (length value)))
                                  end
                                  (length value))
                :scroll-x sx :scroll-y sy))
         (box (clairn/dom:element-box control)))
    (when rect
      (destructuring-bind (x y w h) rect
        (multiple-value-bind (bx by bw bh)
            (clairn/layout:element-rect control :scroll-x sx :scroll-y sy)
          ;; (inside the padding box: a caret scrolled out is not drawn; at
          ;; its right edge, as Chrome, it is drawn inside.  A caret wider
          ;; than high is that of a vertical line: the same, down the box)
          (let ((ox (- (frame-view-x view) sx)) (oy (- (frame-view-y view) sy)))
            (if (> w h)
                (let* ((top (+ by (clairn/layout:box-border-top box)))
                       (bottom (- (+ by bh) (clairn/layout:box-border-bottom box)))
                       (y (if (<= (- bottom h) y bottom) (- bottom h) y)))
                  (when (<= top y (- bottom h))
                    (push-view-clip browser canvas (+ bx ox) (+ top oy) bw (- bottom top))
                    (multiple-value-bind (r g b) (caret-color control)
                      (fill-view-rect browser canvas (+ x ox) (+ y oy) w h r g b))
                    (clairn/platform:canvas-pop-clip canvas)))
                (let* ((left (+ bx (clairn/layout:box-border-left box)))
                       (right (- (+ bx bw) (clairn/layout:box-border-right box)))
                       (x (if (<= (- right w) x right) (- right w) x)))
                  (when (<= left x (- right w))
                    (push-view-clip browser canvas (+ left ox) (+ by oy) (- right left) bh)
                    (multiple-value-bind (r g b) (caret-color control)
                      (fill-view-rect browser canvas (+ x ox) (+ y oy) w h r g b))
                    (clairn/platform:canvas-pop-clip canvas))))))))))

(defun draw-editable-caret (browser canvas)
  "The caret of the editing host (contenteditable) that has the focus,
where the selection is collapsed in it: a line 1px wide in the color of
the text there (or its caret-color)."
  (let ((window (browser-window browser))
        (page (browser-page browser)))
    (when (and window page (page-boxes page) (null (browser-error browser)))
      (multiple-value-bind (node offset upstream) (clairn/script:editable-caret window)
        (let* ((sx (browser-scroll-x browser)) (sy (browser-scroll-y browser))
               (rect (and node (clairn/layout:editable-caret-rect node offset :upstream upstream
                                                                              :scroll-x sx
                                                                              :scroll-y sy)))
               (element (and node (if (clairn/dom:element-p node)
                                      node
                                      (clairn/dom:node-parent node)))))
          (when (and rect (clairn/dom:element-p element))
            (destructuring-bind (x y w h) rect
              (multiple-value-bind (r g b) (caret-color element)
                (fill-view-rect browser canvas (- x sx) (+ (- y sy) (browser-view-top browser))
                                w h r g b)))))))))

(defun draw-composition (browser canvas)
  "The text being composed with an input method is underlined, as Chrome:
a line 1px thick in the color of the text, 2px under the clause that the
input method converts."
  (dolist (view (drawn-views browser))
    (let ((window (frame-view-window view))
          (page (frame-view-page view)))
      (when (and window page (page-boxes page))
        (multiple-value-bind (where start end clause-start clause-end)
            (clairn/script:composition-spans window)
          (when where
            (let* ((control (clairn/dom:element-p where))
                   (element (if control where (clairn/dom:node-parent where)))
                   (sx (frame-view-sx view)) (sy (frame-view-sy view))
                   (value (and control (clairn/script:control-value where))))
              (flet ((rects (from to)
                       (if control
                           (clairn/layout:control-selection-rects where value from to
                                                                  :scroll-x sx :scroll-y sy
                                                                  :baselines t)
                           (clairn/layout:text-selection-rects
                            (page-boxes page)
                            (lambda (node) (and (eq node where) (values from to)))
                            :within (lambda (e) (clairn/dom:contains-p e where))
                            :scroll-x sx :scroll-y sy :baselines t))))
                (when (and (clairn/dom:element-p element) (clairn/dom:element-box element))
                  (apply #'push-view-clip browser canvas (frame-view-clip view))
                  (when control
                    ;; (inside the padding box of the control)
                    (let ((box (clairn/dom:element-box where)))
                      (multiple-value-bind (bx by bw bh)
                          (clairn/layout:element-rect where :scroll-x sx :scroll-y sy)
                        (let ((left (+ bx (clairn/layout:box-border-left box))))
                          (push-view-clip browser canvas
                                          (+ left (frame-view-x view) (- sx))
                                          (+ by (frame-view-y view) (- sy))
                                          (- (+ bx bw) (clairn/layout:box-border-right box) left)
                                          bh)))))
                  (multiple-value-bind (r g b) (caret-color element)
                    (flet ((underline (rects thickness)
                             (dolist (rect rects)
                               (destructuring-bind (x y w h baseline) rect
                                 (if (vertical-text-element-p element)
                                     ;; (down a vertical line: along the
                                     ;; left edge of the text, as Chrome)
                                     (fill-view-rect browser canvas
                                                     (+ (frame-view-x view) (- x sx))
                                                     (+ (frame-view-y view) (- y sy))
                                                     thickness h r g b)
                                     (fill-view-rect browser canvas
                                                     (+ (frame-view-x view) (- x sx))
                                                     (+ (frame-view-y view) (- baseline sy)
                                                        (underline-gap element))
                                                     w thickness r g b))))))
                      (underline (rects start end) 1)
                      (when (< clause-start clause-end)
                        (underline (rects clause-start clause-end) 2))))
                  (when control (clairn/platform:canvas-pop-clip canvas))
                  (clairn/platform:canvas-pop-clip canvas))))))))))

(defun vertical-text-element-p (element)
  "True when the text of ELEMENT is set in vertical lines."
  (let ((style (clairn/dom:element-style element)))
    (and style (clairn/css:vertical-writing-mode-p (svref style clairn/css:+writing-mode+)))))

(defun underline-gap (element)
  "How far below the baseline the line under the text being composed in
ELEMENT goes: a third of the descent of its font."
  (let ((font (native-element-font element)))
    (if font (max 1 (round (clairn/platform:font-descent font) 3)) 1)))

(defun view-rect-in-window (browser x y w h)
  "The rectangle X Y W H of the view (see VIEW-POINT) in window px, as
integers: (x y w h)."
  (let ((zoom (browser-zoom browser)))
    (multiple-value-bind (wx wy) (window-point browser x y t)
      (list (round wx) (round wy) (max 1 (round (* w zoom))) (max 1 (round (* h zoom)))))))

(defun text-input-caret (browser)
  "Where the user types in BROWSER (the caret of the focused text control,
editing host or native element), in window px: (x y w h), or NIL."
  (let ((native (native-focused-element browser)))
    (if native
        (native-caret-window-rect browser native)
        (let* ((window (key-window browser))
               (view (and window (find window (drawn-views browser) :key #'frame-view-window)))
               (element (and view (clairn/script:focused-element window)))
               (sx (and view (frame-view-sx view))) (sy (and view (frame-view-sy view)))
               (rect
                 (cond ((or (null element) (null (clairn/dom:element-box element))) nil)
                       ((clairn/script:text-control-p element)
                        (let ((value (clairn/script:control-value element))
                              (end (getf (clairn/dom:node-plist element) :selection-end)))
                          (clairn/layout:control-caret-rect
                           element value (if (and (integerp end) (<= 0 end (length value)))
                                             end
                                             (length value))
                           :scroll-x sx :scroll-y sy)))
                       (t
                        (multiple-value-bind (node offset upstream)
                            (clairn/script:editable-caret window)
                          (and node (clairn/layout:editable-caret-rect
                                     node offset :upstream upstream :scroll-x sx :scroll-y sy)))))))
          (when rect
            (destructuring-bind (x y w h) rect
              (view-rect-in-window browser (+ (frame-view-x view) (- x sx))
                                   (+ (frame-view-y view) (- y sy)) w h)))))))

(defun tell-text-input-area (browser)
  "Tell the input method where the user types (it shows its candidates there)."
  (let ((rect (text-input-caret browser)))
    (when rect
      (apply #'clairn/platform:set-text-input-area rect))))

(defun draw-drag (browser canvas)
  "While the selected text or an element is dragged, as Chrome: a caret
where text would be dropped, and its picture (of the text, only the
text), translucent, moved with the pointer."
  (let ((press (browser-press browser)))
    (when (and (eq (getf press :kind) :page) (getf press :dragging)
               (eq (getf press :page) (browser-page browser))
               (null (browser-error browser)))
      (draw-drop-caret browser canvas (getf press :drop-caret))
      (if (getf press :drag-element)
          (draw-element-drag-image browser canvas press)
          (draw-drag-image browser canvas press)))))

(defun draw-drop-caret (browser canvas caret)
  "The caret CARET (see DROP-CARET): a line 1px wide in the color of the
text there."
  (when caret
    (destructuring-bind (frame node index) caret
      (let* ((view (or (and frame (view-of-frame browser frame)) (top-view browser)))
             (sx (frame-view-sx view)) (sy (frame-view-sy view))
             (control (clairn/dom:element-p node))
             (rect (if control
                       (clairn/layout:control-caret-rect node (clairn/script:control-value node)
                                                         index :scroll-x sx :scroll-y sy)
                       (clairn/layout:editable-caret-rect node index :scroll-x sx :scroll-y sy)))
             (element (if control node (clairn/dom:node-parent node))))
        (when (and rect (clairn/dom:element-p element))
          (destructuring-bind (x y w h) rect
            (apply #'push-view-clip browser canvas (frame-view-clip view))
            (multiple-value-bind (r g b) (caret-color element)
              (fill-view-rect browser canvas (+ (frame-view-x view) (- x sx))
                              (+ (frame-view-y view) (- y sy)) w h r g b))
            (clairn/platform:canvas-pop-clip canvas)))))))

(defun drag-source-rects (view source)
  "The rectangles (x y w h, page coordinates of the document of VIEW) of
the dragged text: the selection of the text control SOURCE, or that of
the document."
  (let ((sx (frame-view-sx view)) (sy (frame-view-sy view)))
    (if (and (clairn/dom:element-p source) (clairn/script:text-control-p source))
        (let* ((plist (clairn/dom:node-plist source))
               (start (getf plist :selection-start)) (end (getf plist :selection-end)))
          (and (integerp start) (integerp end) (< start end)
               (clairn/dom:element-box source)
               (clairn/layout:control-selection-rects
                source (clairn/script:control-value source) start end
                :scroll-x sx :scroll-y sy)))
        (let ((window (frame-view-window view))
              (page (frame-view-page view)))
          (and window page (page-boxes page)
               (multiple-value-bind (span within) (selection-span-functions window)
                 (clairn/layout:text-selection-rects
                  (page-boxes page) span :within within :scroll-x sx :scroll-y sy)))))))

(defun drag-image-items (items)
  "The display list ITEMS without what paints boxes (backgrounds,
borders, shadows): what the picture of dragged text shows."
  (remove-if (lambda (item)
               (member (svref item 0) '(:rect :rrect :ring :border :shadow :gradient)))
             items))

(defun draw-drag-image (browser canvas press)
  "The picture of the dragged text: what is drawn in its rectangles, 75%
opaque (as Chrome), moved by as much as the pointer moved since the
press."
  (let* ((page (browser-page browser))
         (from (getf press :drag-from))
         (at (getf press :drag-at))
         (frame (getf press :frame))
         (view (or (and frame (view-of-frame browser frame)) (top-view browser)))
         (rects (and page (page-display-list page) from at
                     (drag-source-rects view (getf press :drag-source)))))
    (when rects
      (let ((zoom (browser-zoom browser))
            (dx (coerce (- (first at) (first from)) 'double-float))
            (dy (coerce (- (second at) (second from)) 'double-float))
            (items (let ((cached (getf press :drag-items)))
                     (if (eq (car cached) (page-display-list page))
                         (cdr cached)
                         (let ((items (drag-image-items (page-display-list page))))
                           (setf (getf (browser-press browser) :drag-items)
                                 (cons (page-display-list page) items))
                           items))))
            (boxes '()))
        ;; (the rectangles in the window, where the text is)
        (dolist (rect rects)
          (destructuring-bind (x y w h) rect
            (multiple-value-bind (wx wy)
                (window-point browser (+ (frame-view-x view) (- x (frame-view-sx view)))
                              (+ (frame-view-y view) (- y (frame-view-sy view))) t)
              (push (list wx wy (* w zoom) (* h zoom)) boxes))))
        (let ((x0 (reduce #'min boxes :key #'first))
              (y0 (reduce #'min boxes :key #'second))
              (x1 (reduce #'max boxes :key (lambda (b) (+ (first b) (third b)))))
              (y1 (reduce #'max boxes :key (lambda (b) (+ (second b) (fourth b))))))
          (clairn/platform:canvas-push-layer canvas (+ x0 dx) (+ y0 dy) (- x1 x0) (- y1 y0)
                                             (list 0d0 0d0 0d0 0d0) 0.75d0)
          (dolist (box boxes)
            (destructuring-bind (x y w h) box
              (clairn/platform:canvas-push-clip canvas (+ x dx) (+ y dy) w h)
              (clairn/paint:render-display-list
               items canvas
               :scroll-x (browser-scroll-x browser) :scroll-y (browser-scroll-y browser)
               :origin-x dx :origin-y (+ (coerce (browser-view-top browser) 'double-float) dy)
               :zoom zoom)
              (clairn/platform:canvas-pop-clip canvas)))
          (clairn/platform:canvas-pop-layer canvas))))))

(defun element-drag-items (browser press element page)
  "What the picture of the dragged ELEMENT of PAGE shows: the element
alone (as Chrome), or for an inline one (a link) its text.  Kept in
PRESS while the display list of the page is the same."
  (let ((cached (getf press :drag-items))
        (key (list (page-display-list page) element)))
    (if (equal (car cached) key)
        (cdr cached)
        (let* ((box (clairn/dom:element-box element))
               (items (if (and box (not (member (clairn/layout:box-kind box)
                                                '(:inline :text :br))))
                          (element-image-items page element)
                          (drag-image-items (page-display-list page)))))
          (setf (getf (browser-press browser) :drag-items) (cons key items))
          items))))

(defun draw-element-drag-image (browser canvas press)
  "The picture of the dragged element, 75% opaque (as Chrome): where it
is, moved by as much as the pointer moved since the press, or the
element the page gave (setDragImage) with the pointer at the point it
said."
  (let* ((image (getf press :drag-image))
         (element (if image (first image) (getf press :drag-element)))
         (frame (pressed-frame browser element))
         (view (or (and frame (view-of-frame browser frame)) (top-view browser)))
         (page (frame-view-page view))
         (from (getf press :drag-from))
         (at (getf press :drag-at))
         (zoom (browser-zoom browser)))
    (when (and page (page-display-list page) from at (clairn/dom:connected-p element)
               (clairn/dom:element-box element))
      (multiple-value-bind (x y w h)
          (clairn/layout:element-rect element :scroll-x (frame-view-sx view)
                                              :scroll-y (frame-view-sy view))
        (when (and (plusp w) (plusp h))
          (multiple-value-bind (wx wy)
              (window-point browser (+ (frame-view-x view) (- x (frame-view-sx view)))
                            (+ (frame-view-y view) (- y (frame-view-sy view))) t)
            (let ((dx (coerce (if image
                                  (- (first at) (* zoom (second image)) wx)
                                  (- (first at) (first from)))
                              'double-float))
                  (dy (coerce (if image
                                  (- (second at) (* zoom (third image)) wy)
                                  (- (second at) (second from)))
                              'double-float))
                  (items (element-drag-items browser press element page)))
              (clairn/platform:canvas-push-layer canvas (+ wx dx) (+ wy dy) (* w zoom) (* h zoom)
                                                 (list 0d0 0d0 0d0 0d0) 0.75d0)
              (clairn/platform:canvas-push-clip canvas (+ wx dx) (+ wy dy) (* w zoom) (* h zoom))
              (clairn/paint:render-display-list
               items canvas
               :scroll-x (frame-view-sx view) :scroll-y (frame-view-sy view)
               :origin-x (+ (frame-view-x view) dx) :origin-y (+ (frame-view-y view) dy)
               :zoom zoom)
              (clairn/platform:canvas-pop-clip canvas)
              (clairn/platform:canvas-pop-layer canvas))))))))

(defun caret-color (element)
  "The color of the caret in ELEMENT: its caret-color, or (auto) the color
of its text.  Red, green and blue."
  (let* ((style (clairn/dom:element-style element))
         (color (and style (svref style clairn/css:+caret-color+))))
    (unless (clairn/css:color-p color)
      (setf color (and style (svref style clairn/css:+color+))))
    (if (clairn/css:color-p color)
        (values (clairn/css:color-r color) (clairn/css:color-g color) (clairn/css:color-b color))
        (values 0 0 0))))

(defun browser-draw (browser canvas)
  "Draw BROWSER on CANVAS, which has nothing else.  When the browser was
made with :PARTIAL-REDRAW true, CANVAS still has what the last call drew
on it (nothing else draws on it), and only what changed since is drawn
again (FRAME-DAMAGE).  Returns where it drew: NIL (nothing changed), a
rectangle (x0 y0 x1 y1, canvas px) or T (all the canvas)."
  (let ((damage (and (browser-partial-redraw browser) (frame-damage browser canvas))))
    (cond ((eq damage :none) nil)
          (damage
           (incf *partial-redraws*)
           (destructuring-bind (x0 y0 x1 y1) damage
             (clairn/platform:canvas-push-clip canvas x0 y0 (- x1 x0) (- y1 y0))
             (clairn/platform:canvas-fill-rect canvas x0 y0 (- x1 x0) (- y1 y0) 255 255 255)
             (browser-draw-page browser canvas :cleared t :bounds damage)
             (clairn/platform:canvas-pop-clip canvas))
           (when *verify-reused-paint* (verify-partial-redraw browser canvas))
           damage)
          (t (draw-whole browser canvas)
             t))))

(defun draw-whole (browser canvas)
  (clairn/platform:canvas-clear canvas 255 255 255)
  ;; (the page area is white already)
  (browser-draw-page browser canvas :cleared t))

;;; ---- drawing again only what changed
;;;
;;; A window whose canvas keeps its pixels from one frame to the next draws
;;; again only the rectangle around what changed: the items of the display
;;; list that draw something (CLAIRN/PAINT:DISPLAY-LIST-EXTENTS) and what is
;;; drawn over the page (the selection, the caret, the scroll bars) are
;;; compared with those of the last frame.  The rectangle is filled white
;;; and all is drawn again clipped to it (the items outside it skipped).

(defstruct drawn
  canvas width height view-top scroll-x scroll-y zoom page extents overlays)

(defparameter *partial-redraw-limit* 0.6d0
  "The part of the page area above which all of it is drawn again.")

(defvar *partial-redraws* 0
  "How many times BROWSER-DRAW drew again only a part of the canvas.")

(defvar *partial-redraw-mismatches* 0
  "How many partial drawings differed from drawing all (see
VERIFY-PARTIAL-REDRAW).")

(defun overlay-signature (browser canvas)
  "What is drawn over the page of BROWSER now (the selection, the caret,
the thumbs of the page's scroll bars): a list to compare with EQUAL whose
rest are the rectangles filled (window px and color), or :UNKNOWN."
  (if (or (browser-error browser) (getf (browser-press browser) :dragging)
          (select-list-geometry browser))
      :unknown
      (let ((*overlay-marks* (list '())))
        (draw-selection browser canvas)
        (draw-control-selection browser canvas)
        (draw-editable-caret browser canvas)
        (draw-composition browser canvas)
        (cons (append (multiple-value-list (scrollbar-thumb browser :y))
                      (multiple-value-list (scrollbar-thumb browser :x)))
              (reverse (car *overlay-marks*))))))

(defun frame-damage (browser canvas)
  "Where CANVAS, with what BROWSER-DRAW drew on it last, is to be drawn
again for BROWSER now: :NONE, a rectangle (x0 y0 x1 y1, window px), or NIL
\(all of it).  What is drawn now is kept for the next time."
  (let ((old (browser-drawn browser)))
    (setf (browser-drawn browser) nil)
    (unless (clairn/platform:canvas-keeps-pixels-p canvas)
      (return-from frame-damage nil))
    (let* ((page (browser-page browser))
           (items (and page (null (browser-error browser)) (page-display-list page)))
           (top (browser-view-top browser))
           (width (clairn/platform:canvas-width canvas))
           (height (clairn/platform:canvas-height canvas))
           (extents (and items
                         (clairn/paint:display-list-extents
                          items :scroll-x (browser-scroll-x browser)
                                :scroll-y (browser-scroll-y browser)
                                :origin-y (coerce top 'double-float)
                                :zoom (browser-zoom browser) :width width :height height)))
           (overlays (and extents (overlay-signature browser canvas))))
      (unless (and extents (not (eq overlays :unknown)))
        (return-from frame-damage nil))
      (setf (browser-drawn browser)
            (make-drawn :canvas canvas :width width :height height :view-top top
                        :scroll-x (browser-scroll-x browser) :scroll-y (browser-scroll-y browser)
                        :zoom (browser-zoom browser) :page page :extents extents
                        :overlays overlays))
      (unless (and old (eq (drawn-canvas old) canvas) (eq (drawn-page old) page)
                   (= (drawn-width old) width) (= (drawn-height old) height)
                   (= (drawn-view-top old) top) (= (drawn-zoom old) (browser-zoom browser))
                   (= (drawn-scroll-x old) (browser-scroll-x browser))
                   (= (drawn-scroll-y old) (browser-scroll-y browser))
                   ;; (the thumbs of the scroll bars are where they were)
                   (equal (car (drawn-overlays old)) (car overlays)))
        (return-from frame-damage nil))
      (let ((rects (clairn/paint:extents-damage (drawn-extents old) extents)))
        (unless (equal (drawn-overlays old) overlays)
          (dolist (mark (append (cdr (drawn-overlays old)) (cdr overlays)))
            (destructuring-bind (x y w h &rest color) mark
              (declare (ignore color))
              (push (list (floor x) (floor y) (ceiling (+ x w)) (ceiling (+ y h))) rects))))
        (if (null rects)
            :none
            ;; one rectangle around all, inside the page area
            (let ((x0 (max 0 (reduce #'min rects :key #'first)))
                  (y0 (max top (reduce #'min rects :key #'second)))
                  (x1 (min (browser-width browser) width (reduce #'max rects :key #'third)))
                  (y1 (min (+ top (page-area-height browser)) height
                           (reduce #'max rects :key #'fourth))))
              (cond ((or (>= x0 x1) (>= y0 y1)) :none)
                    ((> (* (- x1 x0) (- y1 y0))
                        (* *partial-redraw-limit* (browser-width browser) (page-area-height browser)))
                     nil)
                    (t (list x0 y0 x1 y1)))))))))

(defun verify-partial-redraw (browser canvas)
  "Compare CANVAS, drawn again only where it changed, with drawing all of
BROWSER: print a difference (CLAIRN_VERIFY_PAINT)."
  (let ((fresh (clairn/platform:make-canvas (clairn/platform:canvas-width canvas)
                                            (clairn/platform:canvas-height canvas))))
    (draw-whole browser fresh)
    (let ((a (clairn/platform:canvas-pixels canvas))
          (b (clairn/platform:canvas-pixels fresh)))
      (when (and a b (not (equalp a b)))
        (incf *partial-redraw-mismatches*)
        (let ((at (mismatch a b :test #'eql))
              (w (clairn/platform:canvas-width canvas)))
          (format *error-output* "~&; drawing again only what changed differs from drawing all at ~D px, the first at ~D, ~D~%"
                  (count nil (map 'vector #'eql a b)) (mod at w) (floor at w)))))))

(defun browser-draw-page (browser canvas &key cleared bounds)
  "Draw the page area of CANVAS (from BROWSER-VIEW-TOP down): the page, the
selection and caret, the scroll bars, the list of a select element.  The
application draws the rest of the canvas after.  CLEARED: the canvas was
just cleared to white (the page area is not filled again).  BOUNDS: NIL,
or the rectangle (x0 y0 x1 y1) the canvas is clipped to."
  (let ((width (browser-width browser)) (height (browser-height browser))
        (page (browser-page browser)))
    (unless cleared
      (clairn/platform:canvas-fill-rect canvas 0 (browser-view-top browser)
                                        width (page-area-height browser) 255 255 255))
    (clairn/platform:canvas-push-clip canvas 0 (browser-view-top browser) width (page-area-height browser))
    (cond ((browser-error browser)
           (let ((font (ui-font)) (text (concat "読み込めませんでした: " (browser-error browser))))
             (clairn/platform:canvas-draw-text canvas font text 0 (length text) 24d0
                                               (+ (browser-view-top browser) 40d0) 160 30 30)))
          ((and page (page-display-list page))
           (clairn/paint:render-display-list (page-display-list page) canvas
                                             :scroll-x (browser-scroll-x browser)
                                             :scroll-y (browser-scroll-y browser)
                                             :origin-y (coerce (browser-view-top browser) 'double-float)
                                             :zoom (browser-zoom browser)
                                             :bounds bounds)))
    (draw-selection browser canvas)
    (draw-control-selection browser canvas)
    (draw-editable-caret browser canvas)
    (draw-composition browser canvas)
    (draw-drag browser canvas)
    (clairn/platform:canvas-pop-clip canvas)
    (when (clairn/platform:window-open-p)
      (tell-text-input-area browser))
    (draw-select-list browser canvas)
    (draw-scrollbar browser canvas)
    (values width height)))

;;; ---- events

(defvar *pointer* nil "The last known position of the pointer in the window: (x . y).")

(defun key-scroll-container (browser key shift &optional (zoom 1d0))
  "The keys that scroll (KEY: :down, :page-down, :home ...) scroll first the
scroll container around the focused element, or around what was clicked
last (as Chrome), and those around it, that can still scroll that way.
True when one did."
  (flet ((key-dy (view)
           (let ((page-step (coerce (floor (* 0.875d0 view)) 'double-float)))
             (case key
               (:down (/ 40d0 zoom))
               (:up (/ -40d0 zoom))
               (:page-down page-step)
               (:page-up (- page-step))
               (:space (if shift (- page-step) page-step))
               (:home -1d9)
               (:end 1d9)))))
    ;; from the window with the focus (a frame: its scroll containers, its
    ;; viewport, then on from its iframe) out to the page
    (let* ((top (browser-window browser))
           (window (and top (key-window browser)))
           (node (and window (or (clairn/script:focused-element window)
                                 (clairn/script:pressed-node window)))))
      (dotimes (depth 8 nil)
        (let* ((frame (and window (not (eq window top))
                           (browser-page browser)
                           (frame-page-of-document (browser-page browser)
                                                   (clairn/script:window-document window) 0)))
               (page (if frame frame (browser-page browser)))
               (box (do ((n node (clairn/dom:node-parent n)))
                        ((null n) nil)
                      (when (and (clairn/dom:element-p n) (clairn/dom:element-box n))
                        (return (clairn/dom:element-box n))))))
          (when (or (null window) (null page) (and (not (eq window top)) (null frame)))
            (return nil))
          (when box
            (dolist (c (rest (clairn/layout:containing-block-chain box)))
              (when (clairn/layout:box-scrollable-p c)
                (let ((dy (key-dy (- (clairn/layout:box-height c) (clairn/layout:box-border-top c)
                                     (clairn/layout:box-border-bottom c)))))
                  (when (and dy (user-scroll-by browser
                                                (list* :box (clairn/layout:box-node c) frame)
                                                0d0 dy :key))
                    (return-from key-scroll-container t))))))
          (when (eq window top) (return nil))
          ;; the viewport of the frame
          (let ((dy (key-dy (page-height frame))))
            (when (and dy (page-boxes frame)
                       (user-scroll-by browser (list* :viewport nil frame) 0d0 dy :key))
              (return t)))
          ;; (Chrome: the space bar does not go on out of a frame)
          (when (eq key :space) (return t))
          (setf node (clairn/script:window-frame-element window)
                window (clairn/script:window-parent-window window)))))))

(defvar *last-click* nil
  "Time (ms), position and count of the last click: (time x y count).")

(defun click-count (x y)
  "1, or 2, 3 ... when this click at X, Y follows the one before closely
(a double click, a triple click)."
  (let* ((now (clairn/platform:current-time-ms))
         (last *last-click*)
         (count (if (and last (< (- now (first last)) 400)
                         (< (abs (- x (second last))) 5) (< (abs (- y (third last))) 5))
                    (1+ (fourth last))
                    1)))
    (setf *last-click* (list now x y count))
    count))

(defun pressed-frame (browser node)
  "The page of the frame whose document NODE is in, or NIL (the page itself)."
  (let ((page (browser-page browser))
        (document (and node (clairn/dom:node-document node))))
    (and page document (not (eq document (page-document page)))
         (let ((frame (frame-page-of-document page document 0)))
           (and frame (page-window frame) frame)))))

(defun dom-button (button)
  "The DOM number of the platform's BUTTON (1 left, 2 middle, 3 right, 4 back, 5 forward)."
  (case button (1 0) (2 1) (3 2) (4 3) (5 4) (t 0)))

(defun browser-drop-files (browser x y paths)
  "The files at PATHS (strings) are dropped at X, Y: the page gets the drag
events and a file input takes them; when nothing takes them, the first
file is opened (as Chrome; not in place of a document that the program
shows, BROWSER-SHOW-DOCUMENT).  True when it has to be drawn again."
  (let ((node (pointer-node browser x y)))
    (when (ensure-input-window browser)
      (multiple-value-bind (taken path)
          (clairn/script:user-drop-files (browser-window browser) node
                                         x (- y (browser-view-top browser)) paths)
        (when (and (not taken) path (plusp (length path)) (char= (char path 0) #\/)
                   (browser-page browser)
                   (not (getf (page-data (browser-page browser)) :shown-document)))
          (browser-navigate-soon browser (concat "file://" path)))
        t))))

(defun drop-position (browser node x y)
  "Where text dropped at NODE (X, Y in the window) goes: the character of
the value of the text control there (INDEX), or the text node and the
character of an editing host (TEXT, OFFSET).  Three values."
  (let* ((view (or (and node (view-of-frame browser (pressed-frame browser node)))
                   (top-view browser)))
         (control (and node (form-control-around node)))
         (index (and control (clairn/script:text-control-p control)
                     (control-index view control x y))))
    (multiple-value-bind (text offset) (if control (values nil nil) (page-text-position view x y))
      (values index text offset))))

(defun browser-drop-text (browser x y text)
  "TEXT from another application is dropped at X, Y: the page gets the drag
events and a text control or an editing host there takes it.  True when
it has to be drawn again."
  (let ((node (pointer-node browser x y)))
    (when (ensure-input-window browser)
      (multiple-value-bind (index text-node offset) (drop-position browser node x y)
        (clairn/script:user-drop-text (browser-window browser) node
                                      x (- y (browser-view-top browser)) text
                                      :index index :text-node text-node :offset offset))
      (take-selection-redraw browser)
      t)))

(defun browser-drag-outside (browser x y)
  "What another application drags is over X, Y: the page gets dragenter,
dragover and dragleave."
  (setf *pointer* (cons x y))
  (when (and (browser-page browser) (ensure-input-window browser))
    (clairn/script:user-drag-outside-over (browser-window browser) (pointer-node browser x y)
                                          x (- y (browser-view-top browser)))
    nil))

(defun browser-drag-outside-leave (browser)
  "What another application dragged left the window: dragleave."
  (when (browser-window browser)
    (clairn/script:user-drag-outside-leave
     (browser-window browser)
     (if *pointer* (car *pointer*) 0)
     (- (if *pointer* (cdr *pointer*) 0) (browser-view-top browser)))
    nil))

(defun pointer-node (browser x y)
  "The node that a press at X, Y in the page area goes to: what is there,
or below the content the root element (as in Chrome)."
  (or (node-at browser x y)
      (and (>= y (browser-view-top browser)) (browser-page browser)
           (clairn/dom:document-element (page-document (browser-page browser))))))

;;; ---- the resize handle (CSS resize) and the shape of the pointer

(defun resizer-at (browser node x y)
  "The element of the page whose resize handle is at X, Y (in the view),
NODE being what is there; else NIL.  As Chrome, the handle of the box that
paints NODE (the nearest scroll container or positioned box around it)."
  (let ((page (browser-page browser)))
    (when (and page node (page-boxes page)
               (eq (clairn/dom:node-document node) (page-document page)))
      (let ((px (+ x (browser-scroll-x browser)))
            (py (+ (- y (browser-view-top browser)) (browser-scroll-y browser))))
        (do ((n (if (clairn/dom:element-p node) node (clairn/dom:node-parent node))
                (clairn/dom:node-parent n)))
            ((not (clairn/dom:element-p n)) nil)
          (let* ((box (clairn/dom:element-box n))
                 (style (and box (clairn/layout:box-style box))))
            (when style
              (when (and (clairn/paint:resizer-p box)
                         (eq (svref style clairn/css:+visibility+) :visible))
                (multiple-value-bind (left top size) (clairn/paint:resizer-corner box)
                  (multiple-value-bind (bx by) (clairn/layout:box-absolute-position box)
                    (when (and (<= (+ bx left) px) (< px (+ bx left size))
                               (<= (+ by top) py) (< py (+ by top size)))
                      (return n)))))
              (unless (and (eq (svref style clairn/css:+overflow-x+) :visible)
                           (eq (svref style clairn/css:+position+) :static))
                (return nil)))))))))

(defun start-resize (element x y)
  "The resize of ELEMENT that a press at X, Y (in the view) on its handle
begins: (element width height x y), with the size of its border box then."
  (let ((box (clairn/dom:element-box element)))
    (list element (clairn/layout:box-width box) (clairn/layout:box-height box) x y)))

(defun used-resize (style)
  "The resize of STYLE in physical axes: :both, :horizontal or :vertical
\(block and inline as the writing mode turns them), or :none."
  (let ((resize (svref style clairn/css:+resize+))
        (vertical (clairn/css:vertical-writing-mode-p (svref style clairn/css:+writing-mode+))))
    (case resize
      (:block (if vertical :horizontal :vertical))
      (:inline (if vertical :vertical :horizontal))
      (t resize))))

(defun drag-resize (browser press x y)
  "The pointer moved to X, Y (in the view) while it holds the resize handle
of an element: as Chrome, the element's style gets the width and the
height that make its border box as much larger as the pointer moved (at
least 15 px, the size of the handle).  True when something changed."
  (destructuring-bind (element width height x0 y0) (getf press :resize)
    (let ((box (clairn/dom:element-box element)))
      (when (and box (clairn/paint:resizer-p box))
        (let* ((style (clairn/layout:box-style box))
               (axes (used-resize style))
               (border-box (eq (svref style clairn/css:+box-sizing+) :border-box))
               ;; (the handle on the left: the box grows as it moves left)
               (new-width (max 15 (floor (+ width (if (clairn/paint:resizer-left-p box)
                                                       (- x0 x)
                                                       (- x x0))))))
               (new-height (max 15 (floor (+ height (- y y0)))))
               (style-width
                 (and (member axes '(:both :horizontal))
                      (/= new-width (clairn/layout:box-width box))
                      (round (- new-width
                                (if border-box
                                    0
                                    (+ (clairn/layout:box-border-left box)
                                       (clairn/layout:box-padding-left box)
                                       (clairn/layout:box-padding-right box)
                                       (clairn/layout:box-border-right box)))))))
               (style-height
                 (and (member axes '(:both :vertical))
                      (/= new-height (clairn/layout:box-height box))
                      (round (- new-height
                                (if border-box
                                    0
                                    (+ (clairn/layout:box-border-top box)
                                       (clairn/layout:box-padding-top box)
                                       (clairn/layout:box-padding-bottom box)
                                       (clairn/layout:box-border-bottom box))))))))
          (when (or style-width style-height)
            (clairn/script:user-resize-element (getf press :window) element
                                               style-width style-height)
            (browser-settle browser)
            t))))))

(defun pointer-shape (browser x y)
  "The shape of the pointer at X, Y (in the view), as Chrome's
SelectCursor: on a scroll bar's thumb the arrow; on a resize handle the
arrows of its directions; else the cursor property of what is there (auto:
the I-beam on text or an editable element, else the arrow).  NIL keeps the
shape it has (while a resize handle is held)."
  (let ((press (browser-press browser)))
    (cond
      ((getf press :resize) nil)
      ((< y (browser-view-top browser)) :default)
      ((or (page-thumb-at browser x y) (container-thumb-at browser x y)) :default)
      (t
       (let* ((node (node-at browser x y))
              (element (and node (if (clairn/dom:element-p node)
                                     node
                                     (clairn/dom:node-parent node))))
              (resizer (and node (resizer-at browser node x y))))
         (cond
           (resizer
            (let ((box (clairn/dom:element-box resizer)))
              (case (used-resize (clairn/layout:box-style box))
                (:vertical :ns-resize)
                (:horizontal :ew-resize)
                (t (if (clairn/paint:resizer-left-p box) :sw-resize :se-resize)))))
           ((not (clairn/dom:element-p element)) :default)
           (t
            (let* ((style (clairn/dom:element-style element))
                   (cursor (and style (svref style clairn/css:+cursor+))))
              (case cursor
                ((nil :auto)
                 (if (or (and (not (clairn/dom:element-p node))
                              (not (eq (svref style clairn/css:+user-select+) :none)))
                         (editable-element-p element))
                     :text
                     :default))
                (:vertical-text :text)
                (t cursor))))))))))

(defun editable-element-p (element)
  "True when the user types into ELEMENT: a text control or an element in
an editing host."
  (or (clairn/script:text-control-p element)
      (do ((n element (clairn/dom:node-parent n)))
          ((not (clairn/dom:element-p n)) nil)
        (let ((value (clairn/dom:get-attribute n "contenteditable")))
          (when value
            (return (not (equal (ascii-downcase value) "false"))))))))

(defun browser-mouse-down (browser x y &optional (button 1) count ctrl shift alt meta)
  "(:mouse-down x y button count ctrl shift alt meta): a button is pressed.
COUNT is the click count the platform gives (or run-browser-script); when
NIL it is counted by the timing.  The page gets pointerdown and mousedown
now, the rest when the button is released (BROWSER-MOUSE-UP)."
  (setf *pointer* (cons x y))
  (let ((count (or count (if (= button 1) (click-count x y) 1))))
    (cond
      ((< y (browser-view-top browser))
       ;; (above the page area: the application's)
       (setf (browser-press browser) nil)
       nil)
      ;; (the "back" and "forward" mouse buttons: the application's)
      ((member button '(4 5)) nil)
      ((progn (ensure-input-window browser) nil))
      ((and (= button 1) (browser-window browser) (select-list-click browser x y))
       (setf (browser-press browser) nil)
       t)
      ((and (= button 1) (or (page-thumb-at browser x y) (container-thumb-at browser x y)))
       ;; a thumb of a scroll bar: it follows the pointer until the release
       (setf (browser-press browser)
             (list* :button button
                    (or (page-thumb-at browser x y) (container-thumb-at browser x y))))
       nil)
      ((and (browser-window browser)
            (not (static-frame-node-p browser (pointer-node browser x y))))
       ;; the scripts get the press; the rest comes with the release
       (apply-pending-hover browser)
       (browser-settle browser)
       (let* ((node (pointer-node browser x y))
              (window (if node (click-window browser node) (browser-window browser)))
              (frame (pressed-frame browser node)))
         (setf (browser-press browser) (list :kind :page :button button :count count
                                             :window window :page (browser-page browser)
                                             :frame frame))
         (when (= button 1)
           (setf (browser-select-frame browser) frame))
         ;; the keys go to the document pressed (as Chrome's focused frame)
         (clairn/script:user-focus-window window)
         (when (and (let ((resizer (and (= button 1) (resizer-at browser node x y))))
                      (cond ((not (clairn/script:user-mouse-down
                                   window node x (- y (browser-view-top browser))
                                   :button (dom-button button) :count count
                                   :ctrl ctrl :shift shift :alt alt :meta meta
                                   :resizer (and resizer t)))
                             nil)
                            (resizer
                             ;; the resize handle: it follows the pointer
                             ;; (BROWSER-DRAG), nothing is selected
                             (setf (getf (browser-press browser) :resize)
                                   (start-resize resizer x y))
                             nil)
                            (t t)))
                    (= button 1)
                    (or frame (eq window (browser-window browser))))
           ;; the default action of the press: a selection starts (in the
           ;; document of the frame that was pressed)
           (let* ((view (view-of-frame browser frame))
                  ;; on the selected text: it may be dragged (BROWSER-DRAG)
                  (drag (and view (not shift) (eql count 1)
                             (selected-text-at view node x y)))
                  ;; on a draggable element, a link, an image: it may be
                  ;; dragged, and the pointer does not select (as Chrome)
                  (element (and view (not drag) (not shift) (eql count 1)
                                (multiple-value-list
                                 (clairn/script:user-draggable-at window node))))
                  (select (and view (not drag)
                               (start-selection view node x y count shift))))
             (when drag
               (setf (getf (browser-press browser) :drag) (list* x y drag)))
             (when (first element)
               (setf (getf (browser-press browser) :element-drag) (list* x y element)))
             (when (and select (not (first element)))
               (setf (getf (browser-press browser) :select) select))))
         (take-selection-redraw browser)))
      (t
       ;; without scripts: a link is followed when the button is released on it
       (multiple-value-bind (link download element) (link-at browser x y)
         (setf (browser-press browser) (list :kind :link :button button
                                             :link link :download download
                                             :element element)))
       nil))))

(defun browser-mouse-up (browser x y &optional (button 1) ctrl shift alt meta)
  "(:mouse-up x y button ctrl shift alt meta): a button is released."
  (setf *pointer* (cons x y))
  (let ((press (browser-press browser)))
    (when (eql (getf press :button) button)
      (setf (browser-press browser) nil)
      (case (getf press :kind)
        (:page
         (let ((window (getf press :window)))
           ;; (the page that got the press may be gone: a script navigated)
           (when (and (eq (getf press :page) (browser-page browser))
                      (browser-window browser))
             (let ((node (pointer-node browser x y)))
               (cond
                 ((getf press :canceled)
                  ;; (a drag canceled with Escape: no mouseup or click)
                  nil)
                 ((getf press :dragging)
                  ;; what is dragged is dropped there (no mouseup or click)
                  (multiple-value-bind (index text offset) (drop-position browser node x y)
                    (clairn/script:user-drop window node x (- y (browser-view-top browser))
                                             :index index :text text :offset offset))
                  ;; (drawn again: the picture of the dragged text goes)
                  (take-selection-redraw browser)
                  (return-from browser-mouse-up t))
                 (t
                  ;; (as Chrome: those of a press in a frame go to its
                  ;; document, also when released outside it)
                  (apply-pending-hover browser press)
                  (clairn/script:user-mouse-up window (or (pressed-frame-node browser press x y)
                                                          node)
                                               x (- y (browser-view-top browser))
                                               :button (dom-button button)
                                               :count (getf press :count)
                                               :ctrl ctrl :shift shift :alt alt :meta meta)
                  (clairn/script:render-after-input window)
                  (let ((drag (getf press :drag)))
                    (when (and drag (= x (first drag)) (= y (second drag)))
                      ;; a click on the selected text: the selection
                      ;; collapses there (as Chrome, only when the pointer
                      ;; did not move)
                      (if (clairn/dom:element-p (third drag))
                          (clairn/script:user-control-select-at window (third drag) (fourth drag))
                          (clairn/script:user-select-at window (third drag) (fourth drag)))
                      (return-from browser-mouse-up (take-selection-redraw browser))))))))
           nil))
        (:link
         (let ((link (getf press :link)))
           (when (and link (member button '(1 2)) (equal link (link-at browser x y)))
             ;; with the middle button or modifier keys the application
             ;; says whether it opens in a new browsing context
             (let ((new-context (request-link-click browser :middle (= button 2) :ctrl ctrl
                                                            :shift shift :alt alt :meta meta)))
               (when (or new-context (/= button 2))
                 (follow-link-without-scripts browser (getf press :element) link
                                              (getf press :download) new-context)))
             t)))
        (t nil)))))

(defun follow-link-without-scripts (browser element link download new-context)
  "Follow the link ELEMENT (to LINK) of a page without scripts, in its
target as with scripts (clairn/script:follow-hyperlink): this browsing
context, one of that name or a new one.  NEW-CONTEXT: the user asked for a
new browsing context (:background, :foreground: REQUEST-LINK-CLICK)."
  (let* ((referrer (and (browser-page browser) (page-url (browser-page browser))))
         (target (if element (clairn/script:element-target element) ""))
         (lower (ascii-downcase (strip-ascii-whitespace target))))
    (multiple-value-bind (noopener noreferrer)
        (if element (clairn/script:link-open-flags element target) (values nil nil))
      (declare (ignore noopener))
      (let ((referrer (and (not noreferrer) referrer)))
        (cond
          (new-context
           (request-open browser link :background (eq new-context :background)
                                      :referrer referrer))
          (download (browser-navigate browser link :download download :referrer referrer))
          ((member lower '("" "_self" "_parent" "_top") :test #'string=)
           (browser-navigate browser link :referrer referrer))
          ((and (string/= lower "_blank") (request-find browser target))
           (let ((found (request-find browser target)))
             (request-focus found)
             (browser-navigate found link :referrer referrer)))
          (t
           (request-open browser link :name (if (string= lower "_blank") "" target)
                                      :referrer referrer)))))))

(defun user-select-none-p (node)
  "True when NODE is where the user cannot select (user-select: none on it
or, as auto computes, on an ancestor)."
  (do ((n node (clairn/dom:node-parent n)))
      ((null n) nil)
    (when (clairn/dom:element-p n)
      (let* ((style (clairn/dom:element-style n))
             (value (and style (svref style clairn/css:+user-select+))))
        (cond ((eq value :none) (return t))
              ((member value '(:text :all :contain)) (return nil)))))))

(defun form-control-around (node)
  "The form control (input, textarea, select, button) NODE is in, or NIL."
  (do ((n node (clairn/dom:node-parent n)))
      ((null n) nil)
    (when (and (clairn/dom:element-p n)
               (member (clairn/dom:element-local-name n) '("input" "textarea" "select" "button")
                       :test #'string=))
      (return n))))

(defun page-text-position (view x y)
  "The text node and the character offset in it nearest to the window
position X, Y (where a selection made with the mouse goes) in the
document of VIEW, or NIL.  A third value: X is to the right of the end of
that line (TEXT-POSITION-AT)."
  (let ((page (frame-view-page view)))
    (when (and page (page-boxes page))
      (multiple-value-bind (node offset past-end)
          (clairn/layout:text-position-at (page-boxes page)
                                          (+ (- x (frame-view-x view)) (frame-view-sx view))
                                          (+ (- (max y (second (frame-view-clip view)))
                                                (frame-view-y view))
                                             (frame-view-sy view))
                                          :scroll-x (frame-view-sx view)
                                          :scroll-y (frame-view-sy view))
        (when (and node (eq (clairn/dom:node-document node) (page-document page))
                   (not (user-select-none-p node)))
          (values node offset past-end))))))

(defun selected-text-at (view node x y)
  "When the press at NODE (X, Y in the window) is on the selected text of
the document of VIEW (the character drawn there is selected, as Chrome):
the text node (or the text control) and the place nearest to it (where a
click collapses the selection), as a list."
  (let ((window (frame-view-window view))
        (control (and node (form-control-around node))))
    (cond
      ((null window) nil)
      ((and control (clairn/script:text-control-p control))
       ;; the selected text of a text control
       (let ((under (let ((clairn/layout:*char-under-point* t))
                      (control-index view control x y)))
             (index (control-index view control x y)))
         (and under index
              (clairn/script:user-point-in-control-selection-p window control under)
              (list control index))))
      ((and node (not control))
       (multiple-value-bind (under-text under) (let ((clairn/layout:*char-under-point* t))
                                                 (page-text-position view x y))
         (multiple-value-bind (text offset) (page-text-position view x y)
           (when (and text under-text
                      (do ((n under-text (clairn/dom:node-parent n)))
                          ((null n) nil)
                        (when (eq n node) (return t)))
                      (clairn/script:user-point-in-selection-p window under-text under))
             (list text offset)))))
      (t nil))))

(defun start-selection (view node x y count shift)
  "The main button was pressed at NODE (X, Y in the window) and the page
let it have its default action: the selection of the document of VIEW
collapses at the text there, or takes the word there (COUNT 2) or the
paragraph (COUNT 3), or goes on to there (SHIFT).  True when a selection
is being made (dragging changes it)."
  (let ((window (frame-view-window view))
        (control (and node (form-control-around node)))
        (paragraph (and (integerp count) (>= count 3))))
    (cond
      ((null window) nil)
      (control
       ;; a text control has its own selection: the caret goes where it
       ;; was pressed (the control is what is dragged over)
       (when (clairn/script:text-control-p control)
         (clairn/script:user-select-none window)
         (let ((index (control-index view control x y)))
           (when index
             (clairn/script:user-control-select-at window control index
                                                   :extend shift :word (eql count 2)
                                                   :paragraph paragraph)
             control))))
      ((and node (user-select-none-p node)) nil)
      (t
       (multiple-value-bind (text offset past-end) (page-text-position view x y)
         (cond ((and (not shift)
                     (clairn/script:user-select-in-editing-host window node text))
                t)
               (text
                (clairn/script:user-select-at window text offset :extend shift
                                                                  :word (eql count 2)
                                                                  :paragraph paragraph
                                                                  :past-end past-end)
                t)
               ((not shift) (clairn/script:user-select-none window) nil)))))))

(defun control-index (view control x y)
  "The character of the value of the text control CONTROL nearest to the
window position X, Y, or NIL."
  (clairn/layout:control-text-index control (clairn/script:control-value control)
                                    (+ (- x (frame-view-x view)) (frame-view-sx view))
                                    (+ (- y (frame-view-y view)) (frame-view-sy view))
                                    :scroll-x (frame-view-sx view)
                                    :scroll-y (frame-view-sy view)))

(defun take-selection-redraw (browser)
  "True when the selection of the page (or of the frame pressed last)
changed since it was last drawn."
  (let ((changed nil))
    (dolist (view (drawn-views browser) changed)
      (let ((window (frame-view-window view)))
        (when (and window (clairn/script:take-selection-dirty window))
          (setf changed t))))))

(defun key-window (browser)
  "The window that the keys go to (and Ctrl+C and Ctrl+A act in): the one
with the focus, the page or a frame (a click or Tab moves it there)."
  (let ((top (browser-window browser)))
    (and top (clairn/script:focused-window top))))

;;; While a selection is dragged with the pointer near or beyond the edge
;;; of a scroll container, of a frame or of the page, they scroll toward
;;; the pointer, as Chrome (AutoscrollController, LayoutBox::Autoscroll).
;;; What scrolls is found at the first move, from the node under the
;;; pointer: the innermost box or viewport that can scroll, and from a
;;; frame that cannot, the page around it.  Each frame, the pointer is
;;; moved 20 px further out when it is within 20 px of an edge of that box
;;; (the "belt"), and the point there is scrolled into view, in that box
;;; and in each one around it.  The selection then goes on to what is at
;;; the pointer.

(defconstant +autoscroll-belt+ 20)

(defun box-overflows-p (box)
  "True when the scroll container BOX has content beyond its padding box."
  (multiple-value-bind (cw ch) (clairn/layout:box-scroll-extent box)
    (or (> ch (+ (- (clairn/layout:box-height box) (clairn/layout:box-border-top box)
                    (clairn/layout:box-border-bottom box))
                 0.5d0))
        (> cw (+ (- (clairn/layout:box-width box) (clairn/layout:box-border-left box)
                    (clairn/layout:box-border-right box))
                 0.5d0)))))

(defun viewport-overflows-p (page)
  "True when the document of PAGE is larger than its viewport."
  (let ((boxes (page-boxes page)))
    (and boxes
         (or (> (clairn/layout:box-scroll-height boxes) (+ (page-height page) 0.5d0))
             (> (clairn/layout:box-scroll-width boxes) (+ (page-width page) 0.5d0))))))

(defun drag-pointer-node (browser press x y)
  "The node at X, Y for a drag after PRESS: one pressed in a frame has the
moves (as Chrome), anywhere in the window: what is there in its document
(else in the page)."
  (let* ((frame (getf press :frame))
         (view (and frame (view-of-frame browser frame))))
    (if (null view)
        (pointer-node browser x y)
        (or (clairn/layout:hit-test (page-boxes frame)
                                    (+ (- x (frame-view-x view)) (frame-view-sx view))
                                    (+ (- y (frame-view-y view)) (frame-view-sy view))
                                    :scroll-x (frame-view-sx view)
                                    :scroll-y (frame-view-sy view))
            (pointer-node browser x y)))))

(defun autoscroll-chain (browser node &key wheel)
  "What a selection dragged from NODE (under the pointer at the first move)
scrolls: the scroll containers and the viewports from the innermost one
that can scroll out to the page, each (:box box . frame) or (:viewport nil
. frame), FRAME the page of a frame or NIL (the page).  NIL when NODE is
in a box fixed to the viewport (as Chrome).  WHEEL: what the wheel over
NODE may scroll, every scroll container and viewport around it (fixed or
not, overflowing or not)."
  (let ((chain '()) (started wheel) (n node))
    (loop
      (when (null n) (return))
      (let* ((frame (pressed-frame browser n))
             (page (or frame (browser-page browser)))
             (box (do ((m n (clairn/dom:node-parent m)))
                      ((null m) nil)
                    (when (and (clairn/dom:element-p m) (clairn/dom:element-box m))
                      (return (clairn/dom:element-box m))))))
        (when (or (null page) (null (page-boxes page))) (return))
        ;; (the chain of containing blocks: an absolute box does not
        ;; scroll the scroll containers inside its containing block)
        (dolist (c (if box (clairn/layout:containing-block-chain box) '()))
          (when (and (not started) (clairn/layout:viewport-fixed-p c))
            (return-from autoscroll-chain nil))
          (when (and (clairn/layout:box-scrollable-p c)
                     (or started (box-overflows-p c)))
            (setf started t)
            (push (list* :box c frame) chain)))
        (when (or started (viewport-overflows-p page))
          (setf started t)
          (push (list* :viewport nil frame) chain))
        ;; on out of a frame, from its iframe
        (setf n (and frame
                     (car (lastcar (frame-path (browser-page browser)
                                               (page-document frame) 0)))))))
    (nreverse chain)))

(defun scroller-rect (browser scroller)
  "The part of the window that SCROLLER of an autoscroll chain shows:
x0 y0 x1 y1, or NIL when it is not shown."
  (destructuring-bind (kind box . frame) scroller
    (let ((view (view-of-frame browser frame)))
      (cond
        ((null view) nil)
        ((and (eq kind :viewport) frame)
         (values (frame-view-x view) (frame-view-y view)
                 (+ (frame-view-x view) (page-width frame))
                 (+ (frame-view-y view) (page-height frame))))
        ((eq kind :viewport)
         (values 0d0 (coerce (browser-view-top browser) 'double-float)
                 (coerce (view-width browser) 'double-float)
                 (coerce (+ (browser-view-top browser) (view-height browser)) 'double-float)))
        ((eq (clairn/dom:element-box (clairn/layout:box-node box)) box)
         ;; the padding box, in the window
         (multiple-value-bind (bx by bw bh) (clairn/layout:box-absolute-rect box)
           (let ((x0 (+ (frame-view-x view) (- bx (frame-view-sx view))
                        (clairn/layout:box-border-left box)))
                 (y0 (+ (frame-view-y view) (- by (frame-view-sy view))
                        (clairn/layout:box-border-top box))))
             (values x0 y0
                     (+ x0 (- bw (clairn/layout:box-border-left box)
                              (clairn/layout:box-border-right box)))
                     (+ y0 (- bh (clairn/layout:box-border-top box)
                              (clairn/layout:box-border-bottom box)))))))
        (t nil)))))

(defun scroll-scroller-by (browser scroller dx dy)
  "Scroll SCROLLER of an autoscroll chain by DX, DY as far as it goes: how
far it scrolled, across and down."
  (destructuring-bind (kind box . frame) scroller
    (cond
      ((and (eq kind :viewport) (null frame))
       (let ((x (browser-scroll-x browser)) (y (browser-scroll-y browser)))
         (set-scroll browser (+ y dy) (user-scroll-x browser dx))
         (values (- (browser-scroll-x browser) x) (- (browser-scroll-y browser) y))))
      ((eq kind :viewport)
       (let ((x (page-scroll-x frame)) (y (page-scroll-y frame)))
         (scroll-frame-page frame (+ x dx) (+ y dy))
         (values (- (page-scroll-x frame) x) (- (page-scroll-y frame) y))))
      (t
       (multiple-value-bind (x y) (clairn/layout:box-scroll-offset box)
         (when (clairn/layout:scroll-box-by box dx dy)
           (let ((page (or frame (browser-page browser))))
             (when (page-window page)
               (clairn/script:note-element-scroll (clairn/layout:box-node box)
                                                  (page-window page)))))
         (multiple-value-bind (nx ny) (clairn/layout:box-scroll-offset box)
           (values (- nx x) (- ny y))))))))

(defun wheel-event (browser dx dy)
  "The wheel event of a turn by DX, DY (CSS px) at what is under the
pointer, in the document of its frame.  True unless the page canceled it
(without scripts, or with the pointer outside the page, true)."
  (let* ((x (car *pointer*)) (y (cdr *pointer*))
         (node (and *pointer* (browser-window browser) (node-at browser x y))))
    (or (null node)
        (static-frame-node-p browser node)
        (clairn/script:user-wheel (click-window browser node) node
                                  x (- y (browser-view-top browser)) dx dy))))

(defun wheel-scroll (browser dx dy)
  "The wheel scrolls by DX, DY (CSS px) the innermost scroll container or
viewport around what is under the pointer that can still scroll that way,
out of frames to the page (as Chrome); with nothing there, the page.  True
when one did."
  (let* ((node (and *pointer* (node-at browser (car *pointer*) (cdr *pointer*))))
         (chain (or (and node (autoscroll-chain browser node :wheel t))
                    (list (list* :viewport nil nil)))))
    (dolist (scroller chain nil)
      (when (user-scroll-by browser (if (eq (first scroller) :box)
                                        (list* :box (clairn/layout:box-node (second scroller))
                                               (cddr scroller))
                                        scroller)
                            dx dy :wheel)
        (return t)))))

;;; ---- smooth scrolling of the user
;;;
;;; As Chrome, what the keys and the wheel scroll goes there in the frames
;;; after: ease-in-out, in 150 ms for a key, and for the wheel in 6 to 12
;;; frames (fewer the farther: 12 up to 120 px, 6 from 480 px).  Another
;;; key or turn of the wheel meanwhile goes on from where it was going.  A
;;; fragment on a page without scripts whose scroll-behavior is smooth
;;; scrolls as the scripts' smooth scrolls (CLAIRN/SCRIPT:SMOOTH-SCROLL-TO).
;;; Each frame fires a scroll event, the last a scrollend.  It stops when
;;; something else scrolls the same thing.

(defstruct (user-scroll (:conc-name uscroll-))
  scroller          ; (:viewport nil . frame) or (:box element . frame), FRAME NIL for the page
  page              ; the page of the browser it began in
  from-x from-y to-x to-y start duration easing
  x y               ; where the last step put it
  (moved nil))

(defun scroller-box (scroller)
  "The scroll container that the (:box element . frame) SCROLLER is now, or NIL."
  (let ((box (clairn/dom:element-box (second scroller))))
    (and box (clairn/layout:box-scrollable-p box) box)))

(defun scroller-position (browser scroller)
  "Where SCROLLER (see USER-SCROLL) is scrolled: x and y; NIL when it is gone."
  (let ((frame (cddr scroller)))
    (cond ((and (eq (first scroller) :viewport) frame)
           (values (page-scroll-x frame) (page-scroll-y frame)))
          ((eq (first scroller) :viewport)
           (values (browser-scroll-x browser) (browser-scroll-y browser)))
          (t (let ((box (scroller-box scroller)))
               (and box (clairn/layout:box-scroll-offset box)))))))

(defun scroller-limits (browser scroller)
  "How far SCROLLER can be scrolled: the largest x and y, and the smallest
x and y (negative when it is scrolled from the right, as in vertical-rl, or
from the bottom)."
  (let ((frame (cddr scroller)))
    (cond ((and (eq (first scroller) :viewport) frame)
           (let ((boxes (page-boxes frame)))
             (if boxes
                 (let ((min-x (clairn/layout:viewport-min-scroll-x boxes)))
                   (values (+ min-x (max 0d0 (- (clairn/layout:box-scroll-width boxes)
                                                (page-width frame))))
                           (max 0d0 (- (clairn/layout:box-scroll-height boxes) (page-height frame)))
                           min-x 0d0))
                 (values 0d0 0d0 0d0 0d0))))
          ((eq (first scroller) :viewport)
           (values (max-scroll-x browser) (max-scroll browser) (min-scroll-x browser) 0d0))
          (t (clairn/layout:box-scroll-limits (scroller-box scroller))))))

(defun scroller-script-target (browser scroller)
  "The window of the page that SCROLLER is in (or NIL), and what its
scripts see scrolled: :viewport or the element."
  (let ((page (or (cddr scroller) (browser-page browser))))
    (values (and page (page-window page))
            (if (eq (first scroller) :viewport) :viewport (second scroller)))))

(defun user-scroll-of (browser scroller)
  (find scroller (browser-user-scrolls browser) :key #'uscroll-scroller :test #'equal))

(defun user-scroll-by (browser scroller dx dy kind)
  "Scroll SCROLLER (see USER-SCROLL) smoothly by DX, DY from where it is
going, as far as it goes; KIND :key or :wheel.  True when it moves."
  (when (and (eq (first scroller) :viewport) (null (cddr scroller)))
    ;; (the user does not scroll across a page whose overflow is hidden across)
    (setf dx (- (user-scroll-x browser dx) (browser-scroll-x browser))))
  (multiple-value-bind (x y) (scroller-position browser scroller)
    (when x
      (let ((going (user-scroll-of browser scroller)))
        (user-scroll-to browser scroller
                        (+ (if going (uscroll-to-x going) x) dx)
                        (+ (if going (uscroll-to-y going) y) dy)
                        kind)))))

(defun user-scroll-to (browser scroller x y kind)
  "Scroll SCROLLER smoothly to X, Y (as far as it goes): KIND :key, :wheel
or :fragment says how.  True when it moves."
  (multiple-value-bind (cx cy) (scroller-position browser scroller)
    (when cx
      (multiple-value-bind (max-x max-y min-x min-y) (scroller-limits browser scroller)
        (let* ((tx (max min-x (min max-x (coerce (round x) 'double-float))))
               (ty (max min-y (min max-y (coerce (round y) 'double-float))))
               (going (user-scroll-of browser scroller))
               (distance (max (abs (- tx cx)) (abs (- ty cy)))))
          (cond
            ((and going (= tx (uscroll-to-x going)) (= ty (uscroll-to-y going))) t)
            ((zerop distance)
             (when going (end-user-scroll browser going nil))
             nil)
            (t
             (when going
               (setf (browser-user-scrolls browser) (remove going (browser-user-scrolls browser))))
             (push (make-user-scroll
                    :scroller scroller :page (browser-page browser)
                    :from-x cx :from-y cy :to-x tx :to-y ty
                    :start (clairn/platform:current-time-ms)
                    :duration (ecase kind
                                (:key 150d0)
                                (:wheel (/ (* 1000d0 (max 6d0 (min 12d0 (- 14d0 (/ distance 60d0)))))
                                           60d0))
                                (:fragment (min 1480d0 (/ (* 1000d0 (sqrt distance)) 60d0))))
                    :easing (if (eq kind :fragment) '(:cubic-bezier 0.4d0 0d0 0d0 1d0) :ease-in-out)
                    :x cx :y cy :moved (and going (uscroll-moved going)))
                   (browser-user-scrolls browser))
             (multiple-value-bind (window target) (scroller-script-target browser scroller)
               (when window (clairn/script:hold-scrollend window target)))
             (clairn/platform:schedule-tick 16)
             t)))))))

(defun move-user-scroll (s dx dy)
  "The content that S scrolls to moved by DX, DY: so does all of S."
  (incf (uscroll-from-x s) dx)
  (incf (uscroll-to-x s) dx)
  (incf (uscroll-x s) dx)
  (incf (uscroll-from-y s) dy)
  (incf (uscroll-to-y s) dy)
  (incf (uscroll-y s) dy))

(defun end-user-scroll (browser s fire)
  "S is over (FIRE: see CLAIRN/SCRIPT:RELEASE-SCROLLEND)."
  (setf (browser-user-scrolls browser) (remove s (browser-user-scrolls browser)))
  (multiple-value-bind (window target) (scroller-script-target browser (uscroll-scroller s))
    (when window (clairn/script:release-scrollend window target fire))))

(defun put-scroller (browser scroller x y)
  "Scroll SCROLLER to X, Y (and draw the page again)."
  (multiple-value-bind (cx cy) (scroller-position browser scroller)
    (let ((real (if (eq (first scroller) :box)
                    (list* :box (scroller-box scroller) (cddr scroller))
                    scroller)))
      (multiple-value-bind (sx sy) (scroll-scroller-by browser real (- x cx) (- y cy))
        (unless (or (and (zerop sx) (zerop sy))
                    (and (eq (first scroller) :viewport) (null (cddr scroller)))
                    ;; (a scroll layer is drawn where it is scrolled)
                    (and (eq (first scroller) :box)
                         (clairn/paint:scroll-layer-box-p (scroller-box scroller))
                         (not (page-paint-dirty (browser-page browser)))))
          ;; (the page scrolled draws itself: SET-SCROLL)
          (paint-page (browser-page browser)))))))

(defun step-user-scrolls (browser)
  "A frame of the smooth scrolls of the user.  True when something moved."
  (adopt-anchored-scroll browser)
  (let ((now (clairn/platform:current-time-ms))
        (moved nil))
    (dolist (s (reverse (browser-user-scrolls browser)) moved)
      (let ((scroller (uscroll-scroller s)))
        (multiple-value-bind (cx cy) (scroller-position browser scroller)
          (if (or (null cx) (not (eq (uscroll-page s) (browser-page browser)))
                  (/= cx (uscroll-x s)) (/= cy (uscroll-y s)))
              ;; it is gone, or something else scrolled it
              (end-user-scroll browser s nil)
              (let* ((p (min 1d0 (/ (- now (uscroll-start s)) (uscroll-duration s))))
                     (e (clairn/css:apply-easing (uscroll-easing s) p))
                     (done (>= p 1d0)))
                (flet ((at (from to)
                         (if done to (coerce (round (+ from (* e (- to from)))) 'double-float))))
                  (put-scroller browser scroller (at (uscroll-from-x s) (uscroll-to-x s))
                                (at (uscroll-from-y s) (uscroll-to-y s)))
                  (multiple-value-bind (nx ny) (scroller-position browser scroller)
                    (let ((changed (not (and (eql nx cx) (eql ny cy)))))
                      (when changed (setf (uscroll-moved s) t moved t))
                      (setf (uscroll-x s) nx (uscroll-y s) ny)
                      (when (or done (null nx))
                        (end-user-scroll browser s (and (uscroll-moved s) (not changed))))))))))))))

(defun finish-user-scrolls (browser &key (max-ms 2000))
  "Without a window: the smooth scrolls of the user go on to their end, a
step each 16 ms, while the scripts of the page run."
  (let ((end (+ (clairn/platform:current-time-ms) max-ms)))
    (loop while (and (browser-user-scrolls browser)
                     (< (clairn/platform:current-time-ms) end))
          do (let ((next (+ (clairn/platform:current-time-ms) 16))
                   (page (browser-page browser)))
               (when (and page (page-loop page))
                 (clairn/loop:run-for (page-loop page) 16))
               (let ((left (- next (clairn/platform:current-time-ms))))
                 (when (plusp left) (sleep (/ left 1000))))
               (step-user-scrolls browser)
               (browser-settle browser)))
    (dolist (s (browser-user-scrolls browser))
      (end-user-scroll browser s nil))))

(defun autoscroll-need (v low high)
  "How far to scroll so that the pixel at V is within LOW .. HIGH."
  (cond ((< v low) (- v low))
        ((> (+ v 1) high) (- (+ v 1) high))
        (t 0d0)))

(defun selection-autoscroll (browser)
  "One step of the scrolling while a selection is dragged with the pointer
near or beyond an edge.  True when something scrolled (the selection then
extends, and the window has to be drawn again)."
  (let ((press (browser-press browser))
        (page (browser-page browser)))
    (when (and press *pointer* page (page-boxes page)
               (eq (getf press :kind) :page) (getf press :select)
               (getf press :autoscroll) (eq (getf press :page) page))
      (let ((px (coerce (car *pointer*) 'double-float))
            (py (coerce (cdr *pointer*) 'double-float))
            (moved nil))
        ;; the point, moved out by the belt of the first one
        (multiple-value-bind (x0 y0 x1 y1)
            (scroller-rect browser (first (getf press :autoscroll)))
          (unless x0 (return-from selection-autoscroll nil))
          (cond ((< px (+ x0 +autoscroll-belt+)) (decf px +autoscroll-belt+))
                ((> px (- x1 +autoscroll-belt+)) (incf px +autoscroll-belt+)))
          (cond ((< py (+ y0 +autoscroll-belt+)) (decf py +autoscroll-belt+))
                ((> py (- y1 +autoscroll-belt+)) (incf py +autoscroll-belt+))))
        ;; the pixel there into view, in each one from the inside out
        (dolist (scroller (getf press :autoscroll))
          (multiple-value-bind (x0 y0 x1 y1) (scroller-rect browser scroller)
            (unless x0 (return))
            (let ((dx (autoscroll-need px x0 x1)) (dy (autoscroll-need py y0 y1)))
              (unless (and (zerop dx) (zerop dy))
                (multiple-value-bind (sx sy) (scroll-scroller-by browser scroller dx dy)
                  (unless (and (zerop sx) (zerop sy)) (setf moved t))
                  (setf px (- px sx) py (- py sy))))
              ;; (where it is now, within what this one shows)
              (setf px (max x0 (min (- x1 1) px))
                    py (max y0 (min (- y1 1) py))))))
        (when moved
          (paint-page page)
          ;; (as Chrome: to what is now at the pointer)
          (browser-drag browser (car *pointer*) (cdr *pointer*))
          t)))))

(defun browser-drag (browser x y)
  "The pointer moved to X, Y while a button is held: what the browser
itself drags.  True when the window has to be drawn again."
  (let ((press (browser-press browser)))
    (case (getf press :kind)
      (:scrollbar (drag-thumb browser press x y))
      (:page
       (cond
         ((not (eq (getf press :page) (browser-page browser))) nil)
         ((getf press :resize) (drag-resize browser press x y))
         ((getf press :dragging)
          ;; the selected text or the element is dragged (its picture
          ;; follows the pointer)
          (drag-over browser x y)
          t)
         ((getf press :element-drag)
          ;; pressed on an element that may be dragged: moved far enough
          ;; (Chrome's threshold, 4 px), it is
          (destructuring-bind (px py element kind) (getf press :element-drag)
            (when (>= (max (abs (- x px)) (abs (- y py))) 4)
              (setf (getf (browser-press browser) :element-drag) nil)
              ;; (as Chrome: the page gets the mousemove of this move first)
              (setf *pending-hover* (list (clairn/platform:current-time-ms) x y))
              (apply-pending-hover browser)
              (setf (getf (browser-press browser) :hovered) (list x y))
              (when (clairn/script:user-element-drag-start (getf press :window) element kind
                                                           px (- py (browser-view-top browser)))
                (pointer-cancel browser press x y)
                (setf (getf (browser-press browser) :dragging) t
                      (getf (browser-press browser) :drag-element) element
                      (getf (browser-press browser) :drag-image)
                      (multiple-value-bind (image ix iy)
                          (clairn/script:user-drag-image (getf press :window))
                        (and image (list image ix iy)))
                      (getf (browser-press browser) :drag-from) (list px py))
                ;; (as Chrome: dragenter, then dragover, where it starts)
                (drag-over browser x y)
                (drag-over browser x y)
                t))))
         ((getf press :drag)
          ;; pressed on the selected text: moved far enough, it is dragged
          (destructuring-bind (px py text offset) (getf press :drag)
            (declare (ignore offset))
            (when (>= (max (abs (- x px)) (abs (- y py))) 4)
              (setf (getf (browser-press browser) :drag) nil)
              ;; (as Chrome: the page gets the mousemove of this move first,
              ;; then no more mouse events until the drop)
              (setf *pending-hover* (list (clairn/platform:current-time-ms) x y))
              (apply-pending-hover browser)
              (setf (getf (browser-press browser) :hovered) (list x y))
              (when (clairn/script:user-drag-start (getf press :window) text
                                                   px (- py (browser-view-top browser)))
                (pointer-cancel browser press x y)
                (setf (getf (browser-press browser) :dragging) t
                      (getf (browser-press browser) :drag-source) text
                      (getf (browser-press browser) :drag-from) (list px py))
                ;; (as Chrome: dragenter, then dragover, where it starts)
                (drag-over browser x y)
                (drag-over browser x y)
                t))))
         (t
          (unless (or (getf press :autoscroll-found) (null (getf press :select)))
            ;; (as Chrome: what scrolls is found at the first move)
            (setf (getf (browser-press browser) :autoscroll-found) t
                  (getf (browser-press browser) :autoscroll)
                  (autoscroll-chain browser (drag-pointer-node browser press x y))))
          (drag-selection browser press x y))))
      (t nil))))

(defun pointer-cancel (browser press x y)
  "A drag began: as Chrome, pointercancel at what is under the pointer
\(X, Y), without a position."
  (let ((node (or (pressed-frame-node browser press x y) (pointer-node browser x y))))
    (when node
      (clairn/script:dispatch-mouse-event (getf press :window) "pointercancel" node 0 0
                                          :cancelable nil))))

(defun drag-over (browser x y)
  "What is dragged is over X, Y: the page gets dragenter, dragover and the
rest; the press keeps where the pointer is (:drag-at) and where the caret
that shows where the text would go is (:drop-caret, see DROP-CARET)."
  (let ((press (browser-press browser))
        (node (pointer-node browser x y)))
    (multiple-value-bind (accept into)
        (clairn/script:user-drag-over (getf press :window) node x (- y (browser-view-top browser)))
      (declare (ignore accept))
      (let ((caret (and into node (drop-caret browser node into x y))))
        (when (getf (browser-press browser) :dragging)
          (setf (getf (browser-press browser) :drag-at) (list x y)
                (getf (browser-press browser) :drop-caret) caret))))))

(defun drop-caret (browser node into x y)
  "Where the text dragged over NODE at X, Y would go into INTO (a text
control or an editing host): (frame control index), the character of
the value of the control, or (frame text offset), a text node and an
offset in UTF-16 units.  FRAME: the page of the frame (or NIL).  NIL
when it would not go there."
  (let* ((frame (pressed-frame browser node))
         (view (or (and frame (view-of-frame browser frame)) (top-view browser))))
    (if (clairn/script:text-control-p into)
        (let ((index (control-index view into x y)))
          (and index (list frame into index)))
        (multiple-value-bind (text offset) (page-text-position view x y)
          (and text (clairn/dom:contains-p into text)
               (list frame text (clairn/script:char-offset-units text offset)))))))

(defun drag-selection (browser press x y)
  "The pointer moved to X, Y with the button held after a press that
started a selection: it goes on to there.  True when the window has to
be drawn again."
  (let* ((select (getf press :select))
         (view (and select (view-of-frame browser (getf press :frame)))))
    (when view
      (if (eq select t)
          (multiple-value-bind (text offset) (page-text-position view x y)
            (when text
              (clairn/script:user-select-to (frame-view-window view) text offset)
              (take-selection-redraw browser)))
          (let ((index (control-index view select x y)))
            (when index
              (clairn/script:user-control-select-to (frame-view-window view) select index)
              t))))))

(defun browser-event (browser event)
  "Handle EVENT in BROWSER (BROWSER-PAGE-EVENT), then do what its scripts
asked for (BROWSER-SETTLE).  True when it has to be drawn again."
  (let ((result (browser-page-event browser event)))
    (or (browser-settle browser) result)))

(defun browser-pending-p (browser)
  "True when the scripts of BROWSER asked for something that BROWSER-SETTLE does
(a navigation, window.close())."
  (and (browser-pending browser) t))

(defun browser-run-ready (browser)
  "Run the tasks of the page of BROWSER that are due (a context that is not
shown: its timers and its loads go on)."
  (let ((page (browser-page browser)))
    (when (and page (page-loop page))
      (clairn/loop:run-ready (page-loop page)))))

(defun browser-dragging-p (browser)
  "True while text is dragged in BROWSER (the keys go to the drag)."
  (and (getf (browser-press browser) :dragging) t))

(defun browser-cancel-press (browser)
  "Forget the press of a button that is held (the application took the
pointer: its own controls, another browsing context shown)."
  (setf (browser-press browser) nil))

(defun browser-page-event (browser event)
  "Handle EVENT, of the window of the application, in BROWSER: what the
page and its default actions do with it.  Positions are those of the
canvas (BROWSER-VIEW-TOP is the top of the page area).  True when BROWSER
has to be drawn again.  The application calls BROWSER-SETTLE after."
  (let ((after-space (browser-space-key browser))
        (composing (browser-composing-p browser)))
    ;; the space key types a space (see USER-KEY); the window of SDL also
    ;; reports the text of the same press, (:text " "), which is not typed
    ;; again (the Electron shell reports the key only).  A space typed
    ;; otherwise (an input method) comes without the key.  (While text is
    ;; composed, the keys are the input method's: they type nothing.)
    (unless (member (first event) '(:tick :text-editing))
      (setf (browser-space-key browser)
            (and (eq (first event) :key) (eq (second event) :space)
                 (not (third event)) (not (fourth event)) (not composing))))
    (when (and composing (eq (first event) :mouse-down))
      ;; (a press elsewhere: what is composed stays, as Chrome)
      (clairn/script:user-finish-composition (key-window browser)))
    (when composing
      (unless (member (first event) '(:text :text-editing))
        ;; (the composition that ends otherwise than by the input method,
        ;; with Escape, a press, a script: it forgets it too)
        (return-from browser-page-event
          (multiple-value-prog1 (browser-page-event-1 browser event after-space)
            (unless (browser-composing-p browser)
              (clairn/platform:clear-text-composition))))))
    (browser-page-event-1 browser event after-space)))

(defun browser-composing-p (browser)
  "True while text is composed with an input method in the window that
has the keys."
  (let ((window (key-window browser)))
    (and window (clairn/script:composing-p window))))

(defun browser-page-event-1 (browser event after-space)
  ;; as Chrome: an arrow key scrolls 40 px (of the window: fewer CSS px
  ;; when the page is zoomed in), a page 87.5 % of the view
  (let ((line (/ 40d0 (browser-zoom browser)))
        (page-step (coerce (floor (* 0.875d0 (view-height browser))) 'double-float)))
    (when (member (first event) '(:mouse-move :mouse-down :mouse-up :drop-files :drop-text
                                  :drag-files-over))
      ;; (from here on positions are those of the view: see VIEW-POINT)
      (multiple-value-bind (x y) (view-point browser (second event) (third event))
        (setf event (list* (first event) x y (nthcdr 3 event)))))
    ;; (the native elements get theirs first: native.lisp)
    (multiple-value-bind (taken rest) (native-page-event browser event)
      (when taken
        (return-from browser-page-event-1 t))
      (setf event rest))
    (case (first event)
      (:init t)
      (:tick
       (when (selection-autoscroll browser)
         (clairn/platform:schedule-tick 16))
       (when (browser-user-scrolls browser)
         (step-user-scrolls browser)
         (when (browser-user-scrolls browser)
           (clairn/platform:schedule-tick 16))
         ;; (the window is drawn again: BROWSER-SETTLE)
         (setf (browser-scrolled browser) t))
       (cond ((held-move-due-p browser) (apply-held-move browser))
             ((and *pending-hover*
                   (>= (- (clairn/platform:current-time-ms) (first *pending-hover*)) 30))
              (apply-pending-hover browser)))
       (let ((page (browser-page browser)))
         (when (and page (null (page-loop page)) (animation-tick-due-p page))
           (tick-animations page))
         (and page (page-loop page)
              (clairn/loop:run-ready (page-loop page))
              nil)))
      (:resize (browser-resize browser (second event) (third event)))
      (:wheel
       ;; (:wheel dx dy ctrl): positive dy scrolls down, in window px.  A
       ;; scroll container under the pointer scrolls first; when it is at its
       ;; end, the page does.  (With Ctrl the application zooms.)
       ;; The page gets a wheel event at what is under the pointer first;
       ;; canceled, nothing scrolls (as Chrome).
       (destructuring-bind (dx dy &optional ctrl) (rest event)
         (unless ctrl
           (let ((dx (/ dx (browser-zoom browser))) (dy (/ dy (browser-zoom browser))))
             (when (wheel-event browser dx dy)
               (wheel-scroll browser dx dy))))))
      (:mouse-move
       ;; (:mouse-move x y ctrl shift alt meta)
       (setf *pointer* (cons (second event) (third event)))
       (let ((shape (pointer-shape browser (second event) (third event))))
         (when shape
           (clairn/platform:set-pointer-shape shape)))
       (let ((link (link-at browser (second event) (third event)))
             (dragged (browser-drag browser (second event) (third event))))
         (when (getf (browser-press browser) :select)
           ;; (beyond an edge, the selection scrolls it: SELECTION-AUTOSCROLL)
           (clairn/platform:schedule-tick 16))
         (when (and (browser-window browser) (not (getf (browser-press browser) :dragging))
                    ;; (the page got the mousemove of this move: a drag
                    ;; that the page did not let begin)
                    (not (equal (getf (browser-press browser) :hovered)
                                (list (second event) (third event)))))
           ;; (while text is dragged, the page gets drag events, not
           ;; mouse events)
           ;; the hover state and the mouse events wait until the pointer
           ;; rests a moment (APPLY-PENDING-HOVER): each change of :hover
           ;; makes the page compute its styles again
           (setf *pending-hover* (list* (clairn/platform:current-time-ms) (rest event)))
           ;; (a button held: the page follows the drag once a frame)
           (cond ((held-move-due-p browser) (apply-held-move browser))
                 ((held-press-p browser) (clairn/platform:schedule-tick +held-move-ms+))
                 (t (clairn/platform:schedule-tick 40))))
         (or (unless (equal link (browser-hover browser))
               (setf (browser-hover browser) link)
               t)
             dragged)))
      (:mouse-down (apply #'browser-mouse-down browser (rest event)))
      (:mouse-up (apply #'browser-mouse-up browser (rest event)))
      ;; from another application: (:drag-files-over x y) while it is
      ;; dragged over the window (what it is is not known yet),
      ;; (:drag-files-leave) when it leaves, then (:drop-files x y paths) or
      ;; (:drop-text x y text) where it is dropped
      (:drag-files-over (browser-drag-outside browser (second event) (third event)))
      (:drag-files-leave (browser-drag-outside-leave browser))
      (:drop-files
       (destructuring-bind (x y paths) (rest event)
         (browser-drop-files browser x y paths)))
      (:drop-text
       (destructuring-bind (x y text) (rest event)
         (browser-drop-text browser x y text)))
      (:text-editing
       ;; (:text-editing text start length): what the input method composes
       (destructuring-bind (text &optional start length) (rest event)
         (and (ensure-input-window browser)
              (clairn/script:user-compose (key-window browser) text
                                          :caret (and start (>= start 0) start)
                                          :clause-length (if (and length (plusp length))
                                                             length
                                                             0))
              t)))
      (:text
       (let ((text (if (and after-space (plusp (length (second event)))
                            (char= (char (second event) 0) #\Space))
                       (subseq (second event) 1)
                       (second event))))
         (when (and (plusp (length text)) (ensure-input-window browser))
           (clairn/script:user-type-text (key-window browser) text))))
      (:key
       ;; (:key name ctrl alt shift), NAME a keyword
       (destructuring-bind (name &optional ctrl alt shift) (rest event)
         (cond
           ((getf (browser-press browser) :dragging)
            ;; while text is dragged the keys go to the drag: Escape
            ;; cancels it (as Chrome), the others do nothing
            (when (eq name :escape)
              (let ((press (browser-press browser)))
                (setf (getf (browser-press browser) :dragging) nil
                      (getf (browser-press browser) :canceled) t)
                (clairn/script:user-drag-cancel (getf press :window)
                                                (if *pointer* (car *pointer*) 0)
                                                (- (if *pointer* (cdr *pointer*) 0)
                                                   (browser-view-top browser))))
              ;; (and its picture goes)
              t))
           ((and (ensure-input-window browser)
                 (clairn/script:user-key (key-window browser) name
                                         :ctrl ctrl :alt alt :shift shift))
            ;; the page took the key
            nil)
           ;; (the application's shortcuts: Ctrl+plus zooms)
           ((request-key browser name ctrl alt shift))
           ((and ctrl (not alt) (member name '(:c :x :v :a)) (browser-window browser))
            ;; the clipboard, and select all
            (clairn/script:user-clipboard-key (key-window browser) name)
            (take-selection-redraw browser))
           ((key-scroll-container browser name shift (browser-zoom browser)) t)
           (t
            (flet ((by (dx dy) (user-scroll-by browser (list* :viewport nil nil) dx dy :key)))
              (case name
                (:down (by 0d0 line))
                (:up (by 0d0 (- line)))
                (:right (by line 0d0))
                (:left (by (- line) 0d0))
                ((:page-down) (by 0d0 page-step))
                (:space (by 0d0 (if shift (- page-step) page-step)))
                (:page-up (by 0d0 (- page-step)))
                (:home (by 0d0 -1d9))
                (:end (by 0d0 1d9))
                (t nil)))))))
      (t nil))))

;;; ---- running

(defun selected-element (browser selector)
  (let ((page (browser-page browser)))
    (and page
         (handler-case (clairn/css:query-selector (page-document page) selector) (error () nil)))))

(defun shown-element (browser selector)
  "The first element matching SELECTOR that has a box with an area (what
a user could click), scrolled into view."
  (let* ((page (browser-page browser))
         (element
           (and page
                (find-if (lambda (e)
                           (and (clairn/dom:element-box e)
                                (multiple-value-bind (x y w h) (clairn/layout:element-rect e)
                                  (declare (ignore x y))
                                  (and (plusp w) (plusp h)))))
                         (handler-case
                          (clairn/css:query-selector-all (page-document page) selector) (error () nil))))))
    (when element
      (multiple-value-bind (x y w h)
          (clairn/layout:element-rect element :scroll-x (browser-scroll-x browser)
                                              :scroll-y (browser-scroll-y browser))
        (let ((middle (+ y (/ h 2)))
              (top (browser-scroll-y browser))
              (area (view-height browser))
              (center (+ x (/ w 2)))
              (left (browser-scroll-x browser))
              (width (view-width browser)))
          (unless (< top middle (+ top area))
            (set-scroll browser (- middle (/ area 2))))
          (unless (< left center (+ left width))
            (set-scroll browser (browser-scroll-y browser) (- center (/ width 2)))))))
    element))

(defun element-center (browser element)
  "The window position of the middle of ELEMENT."
  (multiple-value-bind (x y w h)
      (clairn/layout:element-rect element :scroll-x (browser-scroll-x browser)
                                          :scroll-y (browser-scroll-y browser))
    (multiple-value-bind (wx wy)
        (window-point browser (- (+ x (/ w 2)) (browser-scroll-x browser))
                      (+ (- (+ y (/ h 2)) (browser-scroll-y browser)) (browser-view-top browser)))
      (values (round wx) (round wy)))))

;;; ---- frames: what the window would show, one picture after another

(defun element-label (element)
  "tag#id.class.class: to name ELEMENT in a report."
  (let ((id (clairn/dom:get-attribute element "id"))
        (classes (clairn/dom:get-attribute element "class")))
    (format nil "~A~@[#~A~]~{.~A~}" (clairn/dom:element-local-name element)
            (and id (plusp (length id)) id)
            (let ((names (split-ascii-whitespace (or classes ""))))
              (subseq names 0 (min 2 (length names)))))))

(defun frame-snapshot (browser ids)
  "The elements that the page area shows: a list of (index label x y w h),
X Y relative to the page area.  INDEX names the element: IDS (an EQ hash
table) keeps the index of each element met, so that an element has the
same index in each picture (the place in document order changes when
elements are inserted before it)."
  (let* ((page (browser-page browser))
         (top (browser-scroll-y browser))
         (left (browser-scroll-x browser))
         (bottom (+ top (view-height browser)))
         (out '()))
    (when (and page (page-boxes page))
      (clairn/dom:do-descendants (node (page-document page))
        (when (and (clairn/dom:element-p node) (clairn/dom:element-box node))
          (multiple-value-bind (x y w h)
              (clairn/layout:element-rect node :scroll-x left :scroll-y top)
            (when (and (plusp w) (plusp h) (< y bottom) (> (+ y h) top))
              (push (list (or (gethash node ids)
                              (setf (gethash node ids) (1+ (hash-table-count ids))))
                          (element-label node) (round (- x left)) (round (- y top))
                          (round w) (round h))
                    out))))))
    (nreverse out)))

(defun print-frame (step number frame)
  "FRAME: (scroll-y . snapshot)."
  (format t "frame ~D ~D ~D [~{~A~^,~}]~%" step number
          (round (car frame))
          (mapcar (lambda (e)
                    (destructuring-bind (index label x y w h) e
                      (format nil "[~D,~A,~D,~D,~D,~D]" index (clairn/json:json-string label)
                              x y w h)))
                  (cdr frame))))

(defun browser-record-frames (browser step &key (ms 1500))
  "After an input: run the page as the window does (what is ready, then
bring the page up to date: one picture each time), for MS ms, and print
each picture that differs from the one before (\"frame STEP N SCROLL-Y
[[index,label,x,y,w,h],...]\").  A box that moves and comes back
without input is a flicker."
  (let ((start (clairn/platform:current-time-ms))
        (last nil)
        (number 0)
        (ids (make-hash-table :test #'eq)))
    (flet ((snap ()
             (let ((frame (cons (browser-scroll-y browser) (frame-snapshot browser ids))))
               (unless (equal frame last)
                 (print-frame step number frame)
                 (setf last frame)
                 (incf number)))))
      (snap)
      (loop while (< (- (clairn/platform:current-time-ms) start) ms)
            do (let ((page (browser-page browser)))
                 (when (and page (page-loop page))
                   (clairn/loop:run-ready (page-loop page)))
                 (step-user-scrolls browser)
                 (browser-settle browser)
                 (snap)
                 (sleep 0.016))))))

(defun browser-script-command (browser command &key (event-fn #'browser-event)
                                                    (draw-fn #'browser-draw))
  "Run COMMAND, a string, in BROWSER as a user would (the commands of the
`open` command that are for one browsing context):
  click X Y | scroll DY | hscroll DX | key NAME | back | forward | reload | goto URL
  mouse-down X Y [left|middle|right] [ctrl] [shift] [alt] [meta] [count=N]
  mouse-up X Y [BUTTON] [MODIFIERS] | mouse-move X Y [MODIFIERS] | drag X1 Y1 X2 Y2
  type TEXT | resize W H | screenshot FILE | print-url | print-title
  print-scroll | print-link X Y | print-error
  live-animations on|off: show the animations moving, as a window does
and, for pages with scripts:
  click-on SELECTOR | dblclick-on SELECTOR | hover-on SELECTOR | focus-on SELECTOR
  choose-files SELECTOR PATH... (as a file chooser would) | drop-files X Y PATH...
  drag-files X Y (dragged from another application) | drag-leave | drop-text X Y TEXT
  eval JS | wait MS | print-text SELECTOR | print-value SELECTOR
  print-count SELECTOR | print-html SELECTOR | print-errors | dump-dom
EVENT-FN (browser event) handles an event of the window (the
application's: its keys and its toolbar first); DRAW-FN (browser canvas)
draws the window.  True; NIL when COMMAND is none of these (nothing is done)."
  (let* ((space (position #\Space command))
         (name (if space (subseq command 0 space) command))
         (rest (if space (strip-ascii-whitespace (subseq command space)) ""))
         (numbers (mapcar (lambda (s) (parse-integer s :junk-allowed t))
                          (split-ascii-whitespace rest))))
    (cond
      ((string= name "click")
       (funcall event-fn browser (list :mouse-down (first numbers) (second numbers) 1 1))
       (funcall event-fn browser (list :mouse-up (first numbers) (second numbers) 1)))
      ((member name '("mouse-down" "mouse-up" "mouse-move") :test #'string=)
       ;; mouse-down X Y [left|middle|right] [ctrl] [shift] [alt] [meta] [count=N]
       (let* ((words (split-ascii-whitespace rest))
              (x (first numbers)) (y (second numbers))
              (button (cond ((member "middle" words :test #'string=) 2)
                            ((member "right" words :test #'string=) 3)
                            (t 1)))
              (count (let ((w (find-if (lambda (w) (string-prefix-p "count=" w)) words)))
                       (if w (or (parse-integer w :start 6 :junk-allowed t) 1) 1)))
              (mods (mapcar (lambda (m) (and (member m words :test #'string=) t))
                            '("ctrl" "shift" "alt" "meta"))))
         (cond ((not (and x y)) (format t "bad command ~A~%" command))
               ((string= name "mouse-down")
                (funcall event-fn browser (list* :mouse-down x y button count mods)))
               ((string= name "mouse-up")
                (funcall event-fn browser (list* :mouse-up x y button mods)))
               (t (funcall event-fn browser (list* :mouse-move x y mods))
                  (apply-pending-hover browser)
                  (browser-settle browser)))))
      ((string= name "drag")
       ;; drag X1 Y1 X2 Y2: press at the first point, move to the second
       ;; in steps, release there
       (destructuring-bind (&optional x1 y1 x2 y2) numbers
         (if (and x1 y1 x2 y2)
             (progn
               (funcall event-fn browser (list :mouse-move x1 y1))
               (apply-pending-hover browser)
               (funcall event-fn browser (list :mouse-down x1 y1 1 1))
               (loop for i from 1 to 5
                     do (funcall event-fn browser
                                 (list :mouse-move
                                       (round (+ x1 (* (- x2 x1) (/ i 5))))
                                       (round (+ y1 (* (- y2 y1) (/ i 5))))))
                        (browser-run-loop browser :max-ms 100))
               (funcall event-fn browser (list :mouse-up x2 y2 1)))
             (format t "bad command ~A~%" command))))
      ((member name '("click-on" "dblclick-on" "hover-on") :test #'string=)
       (let ((element (or (shown-element browser rest) (selected-element browser rest))))
         (if (and element (clairn/dom:element-box element))
             (multiple-value-bind (x y) (element-center browser element)
               (funcall event-fn browser (list :mouse-move x y))
               (unless (string= name "hover-on")
                 (funcall event-fn browser (list :mouse-down x y 1 1))
                 (funcall event-fn browser (list :mouse-up x y 1)))
               (when (string= name "dblclick-on")
                 (funcall event-fn browser (list :mouse-down x y 1 2))
                 (funcall event-fn browser (list :mouse-up x y 1))))
             (format t "no element ~A~%" rest))))
      ((string= name "focus-on")
       (let ((element (selected-element browser rest)))
         (if (and element (ensure-input-window browser))
             (clairn/script:focus-element (browser-window browser) element)
             (format t "no element ~A~%" rest))))
      ((string= name "choose-files")
       ;; choose-files SELECTOR PATH...: what the user picks in a file chooser
       (let* ((words (split-ascii-whitespace rest))
              (element (and words (selected-element browser (first words)))))
         (unless (and element (ensure-input-window browser)
                      (clairn/script:user-choose-files (click-window browser element)
                                                       element (rest words)))
           (format t "no file input ~A~%" (first words)))))
      ((string= name "drag-files")
       (if (and (first numbers) (second numbers))
           (funcall event-fn browser (list :drag-files-over (first numbers) (second numbers)))
           (format t "bad command ~A~%" command)))
      ((string= name "drag-leave")
       (funcall event-fn browser (list :drag-files-leave)))
      ((string= name "drop-text")
       ;; drop-text X Y TEXT (the rest of the line)
       (let* ((a (position #\Space rest))
              (b (and a (position #\Space rest :start (1+ a)))))
         (if (and (first numbers) (second numbers) b)
             (funcall event-fn browser (list :drop-text (first numbers) (second numbers)
                                             (subseq rest (1+ b))))
             (format t "bad command ~A~%" command))))
      ((string= name "drop-files")
       (let ((words (split-ascii-whitespace rest)))
         (if (and (first numbers) (second numbers))
             (funcall event-fn browser (list :drop-files (first numbers) (second numbers)
                                             (cddr words)))
             (format t "bad command ~A~%" command))))
      ((string= name "eval")
       (format t "~A~%" (if (browser-page browser)
                            (page-eval (browser-page browser) rest)
                            "error: no page")))
      ((string= name "print-memory")
       ;; the size of the heap in use after a full collection (SBCL only)
       #+sbcl (progn (sb-ext:gc :full t)
                     (format t "memory ~D MB~%" (round (sb-kernel:dynamic-usage) 1048576)))
       #-sbcl (format t "memory unknown~%"))
      ((string= name "wait")
       (browser-wait browser (or (first numbers) 100)))
      ((string= name "print-text")
       (let ((element (selected-element browser rest)))
         (format t "text ~A~%"
                 (if element
                     (collapse-ascii-whitespace (clairn/dom:text-content element))
                     "(no element)"))))
      ((string= name "select-option")
       ;; select-option SELECTOR VALUE: choose the option as the user does in the list
       (let* ((space (position #\Space rest :from-end t))
              (element (and space (selected-element browser (subseq rest 0 space)))))
         (unless (and element (ensure-input-window browser)
                      (clairn/script:choose-select-option
                       (browser-window browser) element (subseq rest (1+ space))))
           (format t "no option ~A~%" rest))))
      ((string= name "print-value")
       (let ((element (selected-element browser rest)))
         (format t "value ~A~%"
                 (if element (clairn/script:control-value element) "(no element)"))))
      ((string= name "print-count")
       (format t "count ~D~%"
               (let ((page (browser-page browser)))
                 (if page
                     (length (handler-case
                              (clairn/css:query-selector-all (page-document page) rest) (error () nil)))
                     0))))
      ((string= name "print-html")
       (let ((element (selected-element browser rest)))
         (format t "html ~A~%" (if element (clairn/dom:outer-html element) "(no element)"))))
      ((string= name "print-timings")
       ;; what keeping the page up to date has cost: count and total ms
       (format t "timings~{ ~(~A~) ~{~D x, ~D ms~}~}~%"
               (loop for (key cell) on (and (browser-page browser)
                                            (page-timings (browser-page browser)))
                     by #'cddr
                     append (list key (list (car cell) (round (cdr cell)))))))
      ((string= name "print-errors")
       (dolist (e (and (browser-page browser) (page-errors (browser-page browser))))
         (format t "script error: ~A~%" e)))
      ((string= name "dump-dom")
       (when (browser-page browser)
         (clairn/dom:dump-tree (page-document (browser-page browser)))))
      ((string= name "scroll") (funcall event-fn browser (list :wheel 0 (first numbers))))
      ((string= name "hscroll") (funcall event-fn browser (list :wheel (first numbers) 0)))
      ((string= name "key")
       (let* ((parts (split-string rest #\+))
              ;; ("Ctrl++": the last part is empty)
              (key (intern (if (string= (lastcar parts) "") "+" (string-upcase (lastcar parts))) ; unicode-case (a keyword)
                           :keyword)))
         (funcall event-fn browser
                  (list :key key
                        (and (member "Ctrl" parts :test #'string=) t)
                        (and (member "Alt" parts :test #'string=) t)
                        (and (member "Shift" parts :test #'string=) t)))))
      ((string= name "back") (browser-back browser))
      ((string= name "forward") (browser-forward browser))
      ((string= name "reload") (browser-reload browser))
      ((string= name "goto") (browser-navigate browser rest))
      ((string= name "type") (funcall event-fn browser (list :text rest)))
      ((string= name "resize")
       (funcall event-fn browser (list :resize (first numbers) (second numbers))))
      ((string= name "screenshot")
       (let ((canvas (clairn/platform:make-canvas (browser-width browser)
                                                  (browser-height browser))))
         (funcall draw-fn browser canvas)
         (clairn/platform:canvas-save-png canvas rest)
         (format t "screenshot ~A~%" rest)))
      ((string= name "print-url") (format t "url ~A~%" (browser-url browser)))
      ((string= name "print-title") (format t "title ~A~%" (browser-title browser)))
      ((string= name "print-scroll")
       (format t "scroll ~D of ~D~%" (round (browser-scroll-y browser))
               (round (max-scroll browser))))
      ((string= name "print-link")
       (format t "link ~A~%" (multiple-value-call #'link-at browser
                               (view-point browser (first numbers) (second numbers)))))
      ((string= name "print-error") (format t "error ~A~%" (browser-error browser)))
      ((string= name "live-animations")
       ;; on: the animations are shown moving, as in a window (else as they end)
       (setf (browser-live-animations browser) (string= rest "on"))
       (let ((page (browser-page browser)))
         (when (and page (page-engine page))
           (setf (clairn/css:engine-animations-live (page-engine page))
                 (browser-live-animations browser))
           (setf (page-style-dirty page) t)
           ;; (the next tick was put off for animations shown as they end)
           (when (and (page-loop page) (clairn/css:engine-animations (page-engine page)))
             (schedule-animation-tick page 0)))))
      (t (return-from browser-script-command nil))))
  t)
