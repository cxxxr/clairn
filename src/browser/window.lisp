;;;; The browser window: a toolbar, the page, scrolling, links and history.
;;;;
;;;; This file knows nothing of the platform: BROWSER-EVENT takes events
;;;; (lists such as (:wheel dx dy) or (:mouse-down x y button)) and
;;;; BROWSER-DRAW draws on a canvas.  CLAIRN.PLATFORM:RUN-WINDOW feeds it.

(in-package :clairn.browser)

(export '(browser make-browser browser-page browser-navigate browser-back browser-forward
          browser-reload browser-event browser-draw browser-scroll-x browser-scroll-y browser-url
          browser-width browser-height run-browser run-browser-script browser-title
          browser-zoom browser-set-zoom browser-zoom-step))

(defconstant +toolbar-height+ 36)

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
  (view-top +toolbar-height+) ; where the page area starts on the canvas (window px)
  (embedder *default-embedder*) ; what the application is asked (EMBEDDER), or NIL
  (url-text "")
  (url-focus nil)
  (status nil)               ; text shown in the toolbar while something happens
  (hover nil)                ; URL of the link under the pointer
  (error nil)
  (scripting nil)            ; true: the pages run their scripts
  (downloads '())            ; the paths of the files saved, newest first
  (press nil)                ; the press of a button that is held: a plist (see BROWSER-MOUSE-DOWN)
  (select-frame nil)         ; the page of the frame pressed last (its selection is drawn), or NIL
  (live-animations nil)      ; true in a window: animations move (else they are shown as they end)
  (pending nil)              ; what scripts asked for: (:navigate url . keys) or (:go delta)
  (scrolled nil)             ; true: a script scrolled the page since it was last drawn
  (user-scrolls '())         ; the smooth scrolls of the user going on (USER-SCROLL)
  (cached '())               ; the pages left that history entries keep (the back/forward cache)
  ;; -- tabs: a browser is one tab
  (tabs nil)                 ; the TAB-SET it is in, or NIL: the only tab
  (context nil)              ; its clairn.script browsing context (window.open, window.name)
  (opener-tab nil))          ; the tab that opened it, or NIL

(defstruct tab-set
  (tabs '())                 ; the tabs in the order they are shown
  (current nil)              ; the tab that is shown
  (quit nil))                ; true: the last tab was closed (the window closes)

(defparameter *page-cache-limit* 3
  "How many pages that were left the back/forward cache keeps (Chrome: 6).")

(defvar *cache-left-page* t
  "False while a navigation replaces the current entry: the page left has
no entry to come back to.")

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
  "The height of the page area in window px."
  (max 1 (- (browser-height browser) (browser-view-top browser))))

(defun view-width (browser)
  "The width of the viewport in CSS px (the page area at the zoom)."
  (max 1 (round (browser-width browser) (browser-zoom browser))))

(defun view-height (browser)
  (max 1 (round (page-area-height browser) (browser-zoom browser))))

;;; Positions in the window are window px.  The code below works with view
;;; positions: those of the window, except that below the toolbar a px is
;;; a CSS px of the page (x / zoom, toolbar + (y - toolbar) / zoom).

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

(defun fill-view-rect (browser canvas x y w h r g b &optional (a 1))
  "Fill the rectangle X Y W H of the page in the view (see VIEW-POINT) on
the window's CANVAS."
  (let ((zoom (browser-zoom browser)))
    (multiple-value-bind (wx wy) (window-point browser x y t)
      (clairn.platform:canvas-fill-rect canvas wx wy (* w zoom) (* h zoom) r g b a))))

;;; ---- the zoom of the page (Chrome: Ctrl+plus, Ctrl+minus, Ctrl+0)
;;;
;;; As Chrome: a zoom is the device px per CSS px.  The viewport is the page
;;; area divided by it (innerWidth, the width media feature), devicePixelRatio
;;; and the resolution media feature are it.  Each host keeps its zoom, and
;;; the profile keeps them between runs.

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
            (dir (clairn.net:profile-directory)))
        (when dir
          ;; records: host, zoom in thousandths
          (dolist (record (clairn.net:read-records (concat dir "zoom") *zoom-header*))
            (let ((n (and (second record) (parse-integer (second record) :junk-allowed t))))
              (when (and n (plusp n))
                (setf (gethash (first record) table) (nearest-zoom-level (/ n 1000d0)))))))
        (setf *host-zooms* table))))

(defun save-zooms (dir)
  (let ((records '()))
    (maphash (lambda (host zoom)
               (push (list host (princ-to-string (round (* zoom 1000)))) records))
             (host-zooms))
    (clairn.net:write-records (concat dir "zoom") *zoom-header*
                              (sort records #'string< :key #'first))))

(clairn.net:register-profile-part "zoom" 'save-zooms)

(defun zoom-key (url)
  "What the zoom of the page at URL is kept under: its host (\"\" for none)."
  (or (and url (clairn.url:url-host url)) ""))

(defun url-zoom (url)
  (gethash (zoom-key url) (host-zooms) 1d0))

(defun use-zoom (browser zoom)
  "Show the pages at ZOOM from now on."
  (setf (browser-zoom browser) zoom
        clairn.css:*device-pixel-ratio* zoom))

(defun browser-set-zoom (browser zoom)
  "Zoom the page that is shown, and the other pages of its host, to ZOOM.  True."
  (let ((zoom (coerce zoom 'double-float))
        (page (browser-page browser)))
    (when page
      (let ((key (zoom-key (page-url page))))
        (unless (= zoom (gethash key (host-zooms) 1d0))
          (if (= zoom 1)
              (remhash key (host-zooms))
              (setf (gethash key (host-zooms)) zoom))
          (clairn.net:profile-changed "zoom"))))
    (unless (= zoom (browser-zoom browser))
      (use-zoom browser zoom)
      (fit-page-to-window browser))
    t))

(defun browser-zoom-step (browser direction)
  "Zoom in (DIRECTION 1) or out (-1) to the next of *ZOOM-LEVELS*.  True."
  (let* ((zoom (browser-zoom browser))
         (next (if (plusp direction)
                   (find-if (lambda (level) (> level (+ zoom 1d-6))) *zoom-levels*)
                   (find-if (lambda (level) (< level (- zoom 1d-6))) *zoom-levels*
                            :from-end t))))
    (browser-set-zoom browser (or next zoom))))

(defun zoom-key-command (browser name ctrl alt)
  "Ctrl+plus (or Ctrl+=), Ctrl+minus, Ctrl+0: zoom.  True when NAME was one."
  (when (and ctrl (not alt))
    (case name
      ((:|=| :|+|) (browser-zoom-step browser 1))
      (:|-| (browser-zoom-step browser -1))
      (:|0| (browser-set-zoom browser 1d0))
      (t nil))))

(defun content-height (browser)
  (let ((boxes (and (browser-page browser) (page-boxes (browser-page browser)))))
    (if boxes (clairn.layout:box-scroll-height boxes) 0d0)))

(defun max-scroll (browser)
  (max 0d0 (- (content-height browser) (view-height browser))))

(defun content-width (browser)
  (let ((boxes (and (browser-page browser) (page-boxes (browser-page browser)))))
    (if boxes (clairn.layout:box-scroll-width boxes) 0d0)))

(defun max-scroll-x (browser)
  (max 0d0 (- (content-width browser) (view-width browser))))

(defun user-scroll-x (browser dx)
  "Where the user scrolls the page across by DX: nowhere when the overflow
of the viewport is hidden across (scripts still can)."
  (let ((boxes (and (browser-page browser) (page-boxes (browser-page browser)))))
    (if (and boxes (member (clairn.layout:viewport-overflow-x boxes) '(:hidden :clip)))
        (browser-scroll-x browser)
        (+ (browser-scroll-x browser) dx))))

(defun set-scroll (browser y &optional (x (browser-scroll-x browser)))
  "Scroll the page to Y (and X), as far as it goes.  True when the scroll
position changed."
  (let ((new (max 0d0 (min (max-scroll browser) (coerce y 'double-float))))
        (new-x (max 0d0 (min (max-scroll-x browser) (coerce x 'double-float)))))
    (unless (and (= new (browser-scroll-y browser)) (= new-x (browser-scroll-x browser)))
      (setf (browser-scroll-y browser) new
            (browser-scroll-x browser) new-x)
      (let ((page (browser-page browser)))
        (when page
          (setf (page-scroll-y page) new
                (page-scroll-x page) new-x)
          ;; boxes with position: sticky follow the scrolling
          (when (or (and (page-boxes page)
                         (or (clairn.layout:apply-sticky-positions (page-boxes page) new new-x)
                             ;; (or what scroll-state() says changes)
                             (refresh-scroll-states page)))
                    ;; (animations on the scroll() timeline of the page)
                    (note-scroll-timelines page))
            (paint-page page))
          (when (page-window page)
            (clairn.script:notify-scroll (page-window page)))))
      t)))

;;; ---- loading

(defun prepare-page (browser page)
  "Images, layout and display list of PAGE for the window's size."
  (setf (page-width page) (view-width browser)
        (page-height page) (view-height browser)
        (getf (page-data page) :zoom) (browser-zoom browser))
  (clairn.css:engine-set-viewport (page-engine page) (page-width page) (page-height page))
  (setf (clairn.css:engine-animations-live (page-engine page)) (browser-live-animations browser))
  (cond ((page-window page)
         (setf (page-style-dirty page) t)
         (remf (page-data page) :style-dirty-by-roots)   ; (laid out again)
         (page-flush page))
        (t
         (note-scroll-anchor page)
         (restyle-page page)
         (load-images page)
         (layout-page page)))
  (paint-page page)
  page)

(defun install-page-hooks (browser page)
  "Connect what the scripts of PAGE ask for (navigation, history, scrolling) to BROWSER."
  (setf (page-hooks page)
        (list :navigate (lambda (url &rest keys)
                          ;; (the page that navigates is the referrer)
                          (setf (browser-pending browser)
                                (list* :navigate url
                                       (append keys (list :referrer (page-url page)))))
                          (clairn.platform:schedule-tick 0))
              :scroll-to (lambda (x y)
                           ;; (from a task, as a smooth scroll does: the
                           ;; window draws it in BROWSER-SETTLE)
                           (when (and (eq page (browser-page browser))
                                      (set-scroll browser y x))
                             (setf (browser-scrolled browser) t)))
              :history-go (lambda (delta)
                            (setf (browser-pending browser) (list :go delta))
                            (clairn.platform:schedule-tick 0))
              ;; a frame of the page saved a file
              :download (lambda (path) (note-download browser path))
              :redraw (lambda () (clairn.platform:schedule-tick 0)))))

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
            (apply #'frame-history-step browser page arguments)))))

(defun history-push-state (browser page url replace state)
  "pushState, replaceState or a new fragment: the URL changes, the document stays."
  (let ((history (browser-history browser))
        (parsed (clairn.url:parse-url url)))
    (when parsed (setf (page-url page) parsed))
    (cond ((and replace (<= 0 (browser-index browser) (1- (length history))))
           ;; (the entries that frames added after it are of the same entry
           ;; of the page)
           (loop with top = (top-entry-index browser (browser-index browser))
                 for i from top below (length history)
                 for entry = (aref history i)
                 while (or (= i top) (and (seventh entry) (eq (fourth entry) page)))
                 do (setf (first entry) url (third entry) state (fourth entry) page)))
          (t
           (remember-scroll browser)
           (setf (fill-pointer history) (1+ (browser-index browser)))
           (vector-push-extend (list url (browser-scroll-y browser) state page
                                     (browser-scroll-x browser) nil)
                               history)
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
      (let ((changes (getf (page-data page) :load-history)))
        (remf (page-data page) :load-history)
        (loop for (url replace state) in changes
              do (history-push-state browser page url replace state))))))

(defun fragment-target (browser fragment)
  "The element whose id (or the anchor whose name) is FRAGMENT, or nil."
  (let ((document (page-document (browser-page browser)))
        (name (clairn.url:percent-decode-to-string fragment)))
    (and (plusp (length name))
         (or (clairn.dom:get-element-by-id document name)
             (clairn.dom:find-element
              document
              (lambda (e) (and (string= (clairn.dom:element-local-name e) "a")
                               (equal (clairn.dom:get-attribute e "name") name))))))))

(defun scroll-to-fragment (browser fragment &key smooth)
  "Scroll to the element whose id (or the anchor whose name) is FRAGMENT.
SMOOTH: as Chrome, a page without scripts whose scroll-behavior is smooth
(the root element for the page, else the scroll container) goes there in
the frames after (the scripts of a page do it themselves)."
  (let ((target (fragment-target browser fragment))
        (page (browser-page browser)))
    ;; :target matches it (before the scroll: its scroll-margin may come
    ;; from a :target rule)
    (dolist (e (clairn.css:set-target-element (page-document page) target))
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
      (clairn.script:focus-fragment-target window target))))

;;; ---- the entries of frames
;;;
;;; As HTML (the joint session history), the pushState, fragments and
;;; navigations of the iframes of the page shown are entries of the session
;;; history, after the page's own.  Such an entry has the URL, state and
;;; scroll of the page's entry before it, and in its seventh a frame step:
;;; (iframe-element url state key), the entry of the frame (KEY names its
;;; document: CLAIRN.SCRIPT:FRAME-DOCUMENT-KEY).  Where a frame was before
;;; its first step is kept with the page (:FRAME-INITIAL of its data).
;;; Going back or forward among the entries of the page takes each frame
;;; whose entry differs to its entry (CLAIRN.SCRIPT:TRAVERSE-FRAME).

(defun top-entry-index (browser index)
  "The index of the page's own entry that the entry INDEX belongs to: INDEX,
or the one before the entries that frames added."
  (let ((history (browser-history browser)))
    (loop while (and (plusp index) (seventh (aref history index))
                     (eq (fourth (aref history index)) (fourth (aref history (1- index)))))
          do (decf index))
    index))

(defun frame-history-step (browser page element url replace state key old-url old-state old-key)
  "A frame of PAGE (the iframe ELEMENT) added an entry URL, STATE of its
document KEY, or replaced its entry with it (REPLACE).  OLD-URL, OLD-STATE
and OLD-KEY: the frame's entry before."
  (let* ((history (browser-history browser))
         (index (browser-index browser))
         (current (and (<= 0 index (1- (length history))) (aref history index))))
    (when (and current (eq (fourth current) page))
      (cond
        (replace
         (let ((step (loop for i from index downto 0
                           for entry = (aref history i)
                           while (eq (fourth entry) page)
                           do (when (and (seventh entry) (eq (first (seventh entry)) element))
                                (return (seventh entry))))))
           (cond (step (setf (rest step) (list url state key)))
                 (t (let ((initial (assoc element (getf (page-data page) :frame-initial))))
                      (when initial (setf (rest initial) (list url state key))))))))
        (t
         (unless (assoc element (getf (page-data page) :frame-initial))
           (push (list element old-url old-state old-key)
                 (getf (page-data page) :frame-initial)))
         (remember-scroll browser)
         (setf (fill-pointer history) (1+ index))
         (vector-push-extend (list (first current) (second current) (third current) page
                                   (fifth current) nil (list element url state key))
                             history)
         (setf (browser-index browser) (1- (length history)))
         (trim-page-cache browser))))))

(defun frame-entry-at (browser page element index)
  "(url state key): the entry of the frame ELEMENT of PAGE at the entry INDEX."
  (let ((history (browser-history browser)))
    (or (loop for i from index downto 0
              for entry = (aref history i)
              while (eq (fourth entry) page)
              do (when (and (seventh entry) (eq (first (seventh entry)) element))
                   (return (rest (seventh entry)))))
        (rest (assoc element (getf (page-data page) :frame-initial))))))

(defun traverse-frames (browser page from to)
  "The entry of PAGE shown goes from FROM to TO: each frame that added an
entry between them goes to its entry at TO."
  (let ((history (browser-history browser))
        (elements '()))
    (loop for i from (1+ (min from to)) to (max from to)
          for step = (seventh (aref history i))
          do (when step (pushnew (first step) elements)))
    (dolist (element (nreverse elements))
      (let ((entry (frame-entry-at browser page element to)))
        (when entry
          (destructuring-bind (url state key) entry
            (clairn.script:traverse-frame element url state key)))))))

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
         (control (and response (clairn.net:response-header response "cache-control"))))
    (not (and control (search "no-store" (ascii-downcase control))))))

(defun forget-page (browser page)
  "PAGE is not kept: its scripts stop; going back to its entries loads it again."
  (when (page-window page)
    (clairn.script:destroy-window (page-window page)))
  (setf (browser-cached browser) (remove page (browser-cached browser)))
  (let ((referrer (page-navigation-referrer page)))
    (loop for entry across (browser-history browser)
          do (when (eq (fourth entry) page)
               ;; (the referrer stays with the entry: ENTRY-REFERRER)
               (when referrer
                 (loop while (< (length entry) 8)
                       do (setf (cdr (last entry)) (list nil)))
                 (setf (nth 7 entry) referrer))
               (setf (fourth entry) nil)))))

(defun leave-page (browser page)
  "PAGE is no longer shown: it goes to the back/forward cache when it can,
else its scripts stop."
  (let* ((index (browser-index browser))
         (history (browser-history browser))
         (entry (and (<= 0 index (1- (length history))) (aref history index))))
    (when (and entry (page-window page) (eq (fourth entry) page))
      ;; the history entry that is left keeps the values of the form
      ;; controls (the sixth of the entry), for when it is loaded again
      (setf (sixth entry) (clairn.script:save-form-state (page-window page))))
    (cond ((and *cache-left-page* (plusp *page-cache-limit*)
                (find page history :key #'fourth) (page-cacheable-p page))
           (setf (getf (page-data page) :cached-entry) entry)
           (when (page-window page)
             (clairn.script:freeze-window (page-window page)))
           (pushnew page (browser-cached browser)))
          (t (forget-page browser page)))))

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
    (use-zoom browser (url-zoom (page-url page)))
    (unless (and (= (page-width page) (view-width browser))
                 (= (page-height page) (view-height browser))
                 (eql (getf (page-data page) :zoom) (browser-zoom browser)))
      (prepare-page browser page))
    ;; where the page was scrolled: no scroll event, as Chrome
    (setf (browser-scroll-y browser) (min (page-scroll-y page) (max-scroll browser))
          (browser-scroll-x browser) (min (page-scroll-x page) (max-scroll-x browser)))
    (let ((parsed (clairn.url:parse-url (first entry)))
          (window (page-window page)))
      (when parsed (setf (page-url page) parsed))
      (when window
        (clairn.script:thaw-window window)
        (unless (eq entry (getf (page-data page) :cached-entry))
          ;; another entry of the document than the one that was left
          (let ((from (position (getf (page-data page) :cached-entry)
                                (browser-history browser))))
            (when (or (null from)
                      (/= (top-entry-index browser from) (top-entry-index browser index)))
              (clairn.script:notify-popstate window (first entry) (third entry))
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
      (let* ((url (or (clairn.url:parse-url url-string)
                      (error "~S is not a URL" url-string)))
             (current (browser-page browser))
             (fragment (clairn.url:url-fragment url))   ; the fragment to scroll to
             (same-document nil)       ; true: the page stays, only the fragment changes
             (script-y nil)            ; where the scripts scrolled while the page loaded
             (script-x 0d0))
        (cond
          ((and current (clairn.url:url-fragment url)
                (loop for (key) on request by #'cddr always (eq key :referrer))
                (clairn.url:url-equal url (page-url current) :fragment nil))
           ;; the same document: only scroll
           (setf (page-url current) url
                 same-document t))
          (t
           (let* ((old-zoom (browser-zoom browser))
                  (page (handler-case
                            (let ((*page-context* (and (browser-scripting browser)
                                                       (tab-context browser))))
                              ;; (the scripts of the page see its zoom while it loads)
                              (use-zoom browser (url-zoom url))
                              (apply #'load-page url :width (view-width browser)
                                                     :height (view-height browser)
                                                     :scripting (browser-scripting browser)
                                                     request))
                          (download-response (c)
                            (use-zoom browser old-zoom)
                            (return-from browser-load (browser-download browser c)))
                          (error (e)
                            (use-zoom browser old-zoom)
                            (error e)))))
             ;; the referrer is kept: going back to the page, or reloading
             ;; it, sends the Referer again (and the same SameSite cookies)
             (let ((referrer (getf request :referrer)))
               (setf (getf (page-data page) :navigation-referrer)
                     (if (or (null referrer) (stringp referrer))
                         referrer
                         (clairn.url:url-string referrer))))
             (when (and (clairn.url:url-fragment url)
                        (null (clairn.url:url-fragment (page-url page))))
               (setf (clairn.url:url-fragment (page-url page)) (clairn.url:url-fragment url)))
             (when current (leave-page browser current))
             (setf (browser-page browser) page)
             ;; as Chrome: the fragment of the URL that the scripts gave the
             ;; page while it loaded (replaceState, pushState)
             (let ((last (car (last (getf (page-data page) :load-history)))))
               (when last
                 (let ((parsed (clairn.url:parse-url (first last))))
                   (when parsed (setf fragment (clairn.url:url-fragment parsed))))))
             (when (or (plusp (page-scroll-y page)) (plusp (page-scroll-x page)))
               (setf script-y (page-scroll-y page)
                     script-x (page-scroll-x page)
                     (page-scroll-y page) 0d0
                     (page-scroll-x page) 0d0))
             (when (page-window page)
               (install-page-hooks browser page)
               ;; a navigation that the scripts asked for while the page loaded
               (let ((pending (getf (page-data page) :pending-navigation)))
                 (when pending
                   (setf (browser-pending browser) (list* :navigate pending)))))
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
  "The response that BROWSER-LOAD got is a file: save it; the page stays."
  (handler-case
      (note-download browser (save-download (download-response-response condition)
                                            (download-response-filename condition)))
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
               (*cache-left-page* (not (and replace (>= index 0)))))
          (apply #'browser-load browser url-string nil
                 (loop for (k v) on request by #'cddr
                       unless (eq k :replace) append (list k v))))
    (let ((history (browser-history browser))
          (entry (list (browser-url browser) 0d0 nil (browser-page browser) 0d0 nil)))
      (cond ((and replace (<= 0 (browser-index browser) (1- (length history))))
             (setf (aref history (browser-index browser)) entry))
            (t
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
           (let ((from (browser-index browser)))
             (setf (browser-index browser) index)
             ;; (not when only the entries of frames differ)
             (when (/= (top-entry-index browser from) (top-entry-index browser index))
               (let ((parsed (clairn.url:parse-url (first entry))))
                 (when parsed (setf (page-url page) parsed)))
               (clairn.script:notify-popstate (page-window page) (first entry) (third entry))
               (note-url-changed browser)
               ;; scroll restoration "auto": as Chrome, an entry with a fragment
               ;; whose target is there goes to the target; otherwise to where the
               ;; entry was scrolled when it was left
               (unless (clairn.script:manual-scroll-restoration-p (page-window page))
                 (let ((fragment (clairn.url:url-fragment (page-url page))))
                   (if (and fragment (fragment-target browser fragment))
                       (scroll-to-fragment browser fragment)
                       (set-scroll browser (second entry) (or (fifth entry) 0d0))))))
             (traverse-frames browser page from index))
           t)
          ((and (fourth entry) (member (fourth entry) (browser-cached browser)))
           (restore-cached-page browser index))
          ((let ((*load-history-position* (cons (length history) index))
                 (*restore-form-state* (sixth entry)))
             (browser-load browser (first entry) (second entry)
                           :referrer (entry-referrer entry)))
           (setf (browser-index browser) index
                 (fourth entry) (browser-page browser))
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

(defun browser-back (browser) (browser-go browser -1))
(defun browser-forward (browser) (browser-go browser 1))

(defun browser-reload (browser)
  (let ((old (browser-page browser)))
    (when old
      (let ((url (browser-url browser)) (scroll (browser-scroll-y browser))
            (scroll-x (browser-scroll-x browser))
            (history (browser-history browser))
            (index (browser-index browser)))
        (clear-resource-cache)
        ;; the old page is left: its scripts stop
        (when (page-window old)
          (clairn.script:destroy-window (page-window old)))
        (setf (browser-page browser) nil)
        (let* ((loaded (let ((*load-history-position*
                               (cons (max 1 (length history)) (max 0 index))))
                         (browser-load browser url scroll
                                       :referrer (page-navigation-referrer old))))
               (new (and loaded (browser-page browser))))
          ;; as Chrome: the entries of the old document are those of the
          ;; new one (going back to one of them is within the document)
          (loop for entry across history
                for i from 0
                do (when (or (eq (fourth entry) old) (= i index))
                     (setf (fourth entry) new)))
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
      (clairn.script:notify-resize (page-window (browser-page browser)))))
  t)

;;; ---- tabs

(defun active-tab (browser)
  "The tab that is shown, of the tabs BROWSER is in."
  (let ((set (browser-tabs browser)))
    (if set (tab-set-current set) browser)))

(defun tab-list (browser)
  "The tabs BROWSER is in, in their order."
  (let ((set (browser-tabs browser)))
    (if set (tab-set-tabs set) (list browser))))

(defun ensure-tab-set (browser)
  (or (browser-tabs browser)
      (setf (browser-tabs browser) (make-tab-set :tabs (list browser) :current browser))))

(defun tab-context (browser)
  "The browsing context of the tab BROWSER, which the windows of its pages get."
  (or (browser-context browser)
      (setf (browser-context browser)
            (clairn.script:make-browsing-context
             :current (lambda () (browser-window browser))
             :open-fn (lambda (url &rest keys)
                        (let ((opened (apply #'request-open browser url keys)))
                          (and opened (tab-context opened))))
             :find-fn (lambda (name)
                        (let ((found (request-find browser name)))
                          (and found (tab-context found))))
             :close-fn (lambda ()
                         (setf (browser-pending browser) (list :close))
                         (clairn.platform:schedule-tick 0))
             :focus-fn (lambda () (request-focus browser))))))

(defun tab-name (browser)
  (let ((context (browser-context browser)))
    (if context (clairn.script:context-name context) "")))

(defun find-tab-named (browser name)
  "The open tab whose window.name is NAME, of those BROWSER is in, or NIL."
  (and (plusp (length name))
       (find-if (lambda (tab)
                  (and (string= (tab-name tab) name)
                       (not (and (browser-context tab)
                                 (clairn.script:context-closed (browser-context tab))))))
                (tab-list browser))))

(defun show-tab (tab)
  "Show TAB (window.focus(), a link to a named tab, the tab strip)."
  (let ((set (browser-tabs tab)))
    (when (and set (member tab (tab-set-tabs set)))
      (setf (tab-set-current set) tab)
      (clairn.platform:schedule-tick 0))))

(defun open-tab (browser &key background (opener-tab browser))
  "A new empty tab next to BROWSER (after those it opened before, as
Chrome); it is shown unless BACKGROUND."
  (let* ((set (ensure-tab-set browser))
         (tab (make-browser :width (browser-width browser) :height (browser-height browser)
                            :scripting (browser-scripting browser)
                            :live-animations (browser-live-animations browser)
                            :tabs set :opener-tab opener-tab))
         (tabs (tab-set-tabs set))
         (at (1+ (or (position browser tabs) (1- (length tabs))))))
    (loop while (and (< at (length tabs)) (eq (browser-opener-tab (nth at tabs)) browser))
          do (incf at))
    (setf (tab-set-tabs set) (append (subseq tabs 0 at) (list tab) (nthcdr at tabs)))
    (unless background (setf (tab-set-current set) tab))
    tab))

(defun open-tab-for-page (browser url &rest request
                          &key (name "") opener background referrer &allow-other-keys)
  "A page of BROWSER opens URL in a new tab (a link, a form, window.open).
NAME: its window.name; OPENER: the clairn.script window that opened it
(NIL: noopener); REQUEST: the method, body and content type of a form.
As Chrome, the tab first has an empty document (about:blank, which a
script that opened it may use at once), then goes to URL."
  (let* ((tab (open-tab browser :background background))
         (context (tab-context tab))
         (request (loop for (k v) on request by #'cddr
                        unless (member k '(:name :opener :background :referrer))
                          append (list k v))))
    (setf (clairn.script:context-name context) name
          (clairn.script:context-opener context) opener)
    (cond ((not (browser-scripting tab))
           (apply #'browser-navigate tab url :referrer referrer request))
          (t
           (browser-navigate tab "about:blank")
           (unless (string= url "about:blank")
             (setf (browser-pending tab)
                   (list* :navigate url :replace t :referrer referrer request))
             (clairn.platform:schedule-tick 0))))
    tab))

(defun browser-forget-pages (browser)
  "The tab BROWSER is closed: the scripts of its pages stop."
  (let ((page (browser-page browser)))
    (when (and page (page-window page))
      (clairn.script:destroy-window (page-window page))))
  (dolist (page (browser-cached browser))
    (when (page-window page)
      (clairn.script:destroy-window (page-window page))))
  (setf (browser-cached browser) '()))

(defun close-tab (tab)
  "Close TAB; the tab that opened it is shown, else the one to its right, else
the one to its left.  Closing the last tab closes the window (:QUIT)."
  (let* ((set (ensure-tab-set tab))
         (tabs (tab-set-tabs set))
         (at (position tab tabs)))
    (cond
      ((null at) nil)
      ((null (rest tabs))
       (setf (tab-set-quit set) t)
       :quit)
      (t
       (when (browser-context tab)
         (setf (clairn.script:context-closed (browser-context tab)) t))
       (browser-forget-pages tab)
       (setf (tab-set-tabs set) (remove tab tabs))
       (when (eq (tab-set-current set) tab)
         (setf (tab-set-current set)
               (let ((opener (browser-opener-tab tab)))
                 (if (and opener (member opener (tab-set-tabs set)))
                     opener
                     (or (nth at (tab-set-tabs set)) (nth (1- at) (tab-set-tabs set)))))))
       (setf (browser-opener-tab tab) nil)
       t))))

(defun switch-tab (browser delta)
  "Show the tab DELTA places from the one that is shown (wrapping around)."
  (let* ((tabs (tab-list browser))
         (at (position (active-tab browser) tabs)))
    (when (and at (rest tabs))
      (show-tab (nth (mod (+ at delta) (length tabs)) tabs))
      t)))

(defun new-tab (browser)
  "Ctrl+T: an empty tab at the end, its URL field ready for typing."
  (let ((tab (open-tab (car (last (tab-list browser))) :opener-tab nil)))
    (browser-navigate tab "about:blank")
    (setf (browser-url-focus tab) t (browser-url-text tab) "")
    tab))

(defparameter *tab-embedder*
  (make-embedder :open-fn #'open-tab-for-page
                 :find-fn #'find-tab-named
                 :focus-fn #'show-tab
                 :close-fn #'close-tab
                 :download-fn (lambda (browser path) (push path (browser-downloads browser)))
                 :url-changed-fn (lambda (browser)
                                   (setf (browser-url-text browser) (browser-url browser))))
  "The tabs of the window answer what the pages ask (EMBEDDER).")

(setf *default-embedder* *tab-embedder*)

;;; ---- scripts

(defun browser-window (browser)
  "The clairn.script window of the page that is shown, or NIL."
  (let ((page (browser-page browser)))
    (and page (page-window page))))

(defun node-at (browser x y)
  "The DOM node at the window position X, Y, or NIL."
  (let ((page (browser-page browser)))
    (and page (page-boxes page) (>= y (browser-view-top browser))
         (clairn.layout:hit-test (page-boxes page) (+ x (browser-scroll-x browser))
                                 (+ (- y (browser-view-top browser)) (browser-scroll-y browser))
                                 :scroll-x (browser-scroll-x browser)
                                 :scroll-y (browser-scroll-y browser)))))

(defun click-window (browser node)
  "The window that gets a click on NODE: that of the frame whose document
NODE is in (a link there goes where its target says: the frame, the page,
another tab)."
  (let ((top (browser-window browser))
         (page (browser-page browser))
         (document (clairn.dom:node-document node)))
    (or (and document page (not (eq document (page-document page)))
             (let ((frame (frame-page-of-document page document 0)))
               (and frame (page-window frame))))
        top)))

(defun frame-page-of-document (page document depth)
  "The page of the frame under PAGE that shows DOCUMENT, or NIL."
  (when (< depth 4)
    (clairn.dom:do-descendants (node (page-document page) nil)
      (when (and (clairn.dom:element-p node)
                 (string= (clairn.dom:element-local-name node) "iframe"))
        (let ((frame (frame-page node)))
          (when frame
            (when (eq (page-document frame) document) (return frame))
            (let ((inner (frame-page-of-document frame document (1+ depth))))
              (when inner (return inner)))))))))

(defvar *pending-hover* nil
  "Where the pointer moved to, when the page has not been told yet: (time x
y ctrl shift alt meta still); STILL: it did not move, what is under it did
(a scroll).")

(defun apply-pending-hover (browser &optional (press (browser-press browser)))
  "Tell the scripts and the styles (:hover) where the pointer is.  PRESS:
the button held (BROWSER-PRESS), whose frame has the mouse events."
  (let ((pending *pending-hover*)
        (window (browser-window browser)))
    (setf *pending-hover* nil)
    (when (and pending window)
      (destructuring-bind (x y &optional ctrl shift alt meta still) (rest pending)
        (clairn.script:set-hover-target window (or (pressed-frame-node browser press x y)
                                                   (node-at browser x y)
                                                   ;; (as Chrome, where no box is:
                                                   ;; the root element)
                                                   (and (>= y (browser-view-top browser))
                                                        (clairn.dom:document-element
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
    (when (and window (clairn.script:take-hover-stale window)
               *pointer* (null *pending-hover*)
               (not (getf press :dragging)))
      (setf *pending-hover* (list (clairn.platform:current-time-ms)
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
        (if (and node (eq (clairn.dom:node-document node) document))
            node
            (or (and (page-boxes frame)
                     (let ((hit (clairn.layout:hit-test
                                 (page-boxes frame)
                                 (+ (- x (frame-view-x view)) (frame-view-sx view))
                                 (+ (- y (frame-view-y view)) (frame-view-sy view))
                                 :scroll-x (frame-view-sx view)
                                 :scroll-y (frame-view-sy view))))
                       (and hit (eq (clairn.dom:node-document hit) document) hit)))
                (clairn.dom:document-element document)))))))

(defun browser-settle (browser)
  "After scripts ran: do what they asked for (a navigation) and bring the
page up to date.  True when the window has to be drawn again."
  (let ((changed nil))
    (loop repeat 4
          do (let ((pending (browser-pending browser)))
               (unless pending (return))
               (setf (browser-pending browser) nil)
               (setf changed t)
               (ecase (first pending)
                 (:navigate (apply #'browser-navigate browser (rest pending)))
                 (:go (browser-go browser (second pending)))
                 ;; window.close()
                 (:close (request-close browser) (return)))))
    (let ((page (browser-page browser)))
      (when (and page (page-window page) (page-dirty-p page))
        (page-flush page)
        (when (page-paint-dirty page)
          (let ((start (clairn.platform:current-time-ms)))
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
anchoring), the window follows.  True when it did."
  (let ((page (browser-page browser)))
    (when (and page (getf (page-data page) :scroll-anchored))
      (remf (page-data page) :scroll-anchored)
      (set-scroll browser (page-scroll-y page) (page-scroll-x page))
      t)))

(defun browser-run-loop (browser &key (max-ms 3000))
  "Without a window: let the scripts of the page run until they are idle;
those of the other tabs too (a tab that a script opened loads)."
  (apply-pending-hover browser)
  (finish-user-scrolls browser)
  (loop repeat 3
        do (dolist (tab (cons browser (remove browser (tab-list browser))))
             (when (member tab (tab-list browser))
               (tab-run-loop tab max-ms)))
           (unless (some #'browser-pending (tab-list browser)) (return)))
  browser)

(defun tab-run-loop (browser max-ms)
  (loop repeat 5
        do (let ((page (browser-page browser)))
             (when (and page (page-loop page))
               (run-page-loop page :max-ms max-ms))
             (browser-settle browser)
             (unless (browser-pending browser) (return)))))

(defun browser-wait (browser ms)
  "Without a window: let MS ms pass for the scripts of the page (the
`wait` command).  The timers that become due meanwhile fire, also those
more than a second ahead that BROWSER-RUN-LOOP leaves; it returns earlier
when nothing more would happen in that time.  A page that a script goes
to meanwhile has the rest of the time."
  (let ((end (+ (clairn.platform:current-time-ms) ms)))
    (apply-pending-hover browser)
    ;; a dragged selection with the pointer beyond an edge: it scrolls as
    ;; with the ticks of a window, each 16 ms
    (loop repeat (floor ms 16)
          while (selection-autoscroll browser)
          do (let ((page (browser-page browser)))
               (when (and page (page-loop page))
                 (clairn.loop:run-for (page-loop page) 16)
                 (page-flush page))))
    (loop
      (let ((page (browser-page browser))
            (left (- end (clairn.platform:current-time-ms))))
        (when (and page (page-loop page) (plusp left))
          (clairn.loop:run-for (page-loop page) left)
          (page-flush page))
        (browser-settle browser)
        (when (and (eq page (browser-page browser)) (null (browser-pending browser)))
          (return))
        (when (<= (- end (clairn.platform:current-time-ms)) 0)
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
      (let ((node (clairn.layout:hit-test (page-boxes page) (+ x (browser-scroll-x browser))
                                          (+ (- y (browser-view-top browser))
                                             (browser-scroll-y browser))
                                          :scroll-x (browser-scroll-x browser)
                                          :scroll-y (browser-scroll-y browser))))
        (do ((n node (clairn.dom:node-parent n)))
            ((null n) nil)
          (when (and (clairn.dom:element-p n)
                     (member (clairn.dom:element-local-name n) '("a" "area") :test #'string=)
                     (clairn.dom:get-attribute n "href"))
            ;; (the link may be in the document of a frame)
            (let ((url (resolve-url (or (clairn.dom:node-document n) (page-document page))
                                    (clairn.dom:get-attribute n "href"))))
              (return (and url (values (clairn.url:url-string url)
                                       (clairn.dom:get-attribute n "download")
                                       n))))))))))

;;; ---- drawing

(defvar *ui-font* nil)

(defun ui-font ()
  (or *ui-font*
      (setf *ui-font* (clairn.platform:open-font '(:sans-serif) 14 400 nil))))

(defun tab-strip-geometry (browser)
  "Where the tabs are drawn, at the right of the toolbar when there are two
or more: a list of (tab x width)."
  (let ((tabs (tab-list browser)))
    (when (rest tabs)
      (let* ((width (browser-width browser))
             (total (min (* 180 (length tabs)) (floor (* width 11) 20)))
             (each (floor total (length tabs)))
             (start (- width 4 (* each (length tabs)))))
        (loop for tab in tabs
              for i from 0
              collect (list tab (+ start (* i each)) each))))))

(defun url-field-end (browser)
  "The right end of the URL field (the tabs are after it)."
  (let ((geometry (tab-strip-geometry browser)))
    (if geometry
        (- (second (first geometry)) 8)
        (- (browser-width browser) 8))))

(defun tab-strip-hit (browser x)
  "The tab at X in the toolbar: (tab . :tab), or (tab . :close) on its ×; or NIL."
  (loop for (tab tx tw) in (tab-strip-geometry browser)
        when (and (<= tx x) (< x (+ tx tw)))
          return (cons tab (if (>= x (+ tx tw -22)) :close :tab))))

(defun draw-tab-strip (browser canvas font baseline)
  (let ((shown (active-tab browser)))
    (loop for (tab x w) in (tab-strip-geometry browser)
          do (let ((current (eq tab shown))
                   (title (let ((title (browser-title tab)))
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
    (draw-tab-strip browser canvas font baseline)
    ;; the URL field (and at its right end the zoom, when it is not 100%)
    (let* ((zoom (browser-zoom browser))
           (label (and (/= zoom 1) (format nil "~D%" (round (* zoom 100)))))
           (label-width (if label (+ 16 (clairn.platform:text-width font label)) 0))
           (x 104) (w (max 50 (- (url-field-end browser) 104 label-width))))
      (when label
        (clairn.platform:canvas-draw-text canvas font label 0 (length label)
                                          (+ x w 8d0) baseline 60 60 60))
      (clairn.platform:canvas-fill-rect canvas x 5 w 26 255 255 255)
      (if (browser-url-focus browser)
          (clairn.platform:canvas-fill-rect canvas x 30 w 2 60 120 220)
          (clairn.platform:canvas-fill-rect canvas x 30 w 1 200 200 204))
      (clairn.platform:canvas-push-clip canvas (+ x 4) 5 (- w 8) 26)
      (let ((text (cond ((browser-url-focus browser) (browser-url-text browser))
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
            (values (* (- track thumb) (/ (browser-scroll-x browser) (- total area)))
                    thumb track))))))

(defun draw-scrollbar (browser canvas)
  (multiple-value-bind (top thumb) (scrollbar-thumb browser :y)
    (when top
      (clairn.platform:canvas-fill-rect canvas (- (browser-width browser) 8) top 6 thumb
                                        120 120 120 0.5d0)))
  ;; across, at the bottom edge
  (multiple-value-bind (left thumb) (scrollbar-thumb browser :x)
    (when left
      (clairn.platform:canvas-fill-rect canvas left (- (browser-height browser) 8) thumb 6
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
  (multiple-value-bind (content-width content-height) (clairn.layout:box-scroll-extent box)
    (declare (ignore content-width))
    (let ((view (- (clairn.layout:box-height box) (clairn.layout:box-border-top box)
                   (clairn.layout:box-border-bottom box))))
      (when (and (> content-height (+ view 1)) (> view 20)
                 (member (svref (clairn.layout:box-style box) clairn.css:+overflow-y+)
                         '(:auto :scroll)))
        (multiple-value-bind (bx by) (clairn.layout:box-absolute-position box)
          (multiple-value-bind (sx sy) (clairn.layout:box-scroll-offset box)
            (declare (ignore sx))
            (let ((thumb (max 16d0 (* view (/ view content-height)))))
              (values (- (+ bx (clairn.layout:box-width box))
                         (clairn.layout:box-border-right box) 7)
                      (+ by (clairn.layout:box-border-top box)
                         (* (- view thumb) (/ sy (- content-height view))))
                      thumb (- view thumb) (- content-height view)))))))))

(defun container-thumb-at (browser x y)
  "When X, Y (in the window) is on the thumb of a scroll container: the
press that drags it, (:kind :scrollbar :box BOX :grab G)."
  (let ((page (browser-page browser)))
    (when (and page (page-boxes page) (>= y (browser-view-top browser)))
      (let ((px (+ x (browser-scroll-x browser)))
            (py (+ (- y (browser-view-top browser)) (browser-scroll-y browser))))
        (dolist (box (clairn.layout:scroll-container-at (page-boxes page) px py) nil)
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
                    (track-top (- top (* range (/ (nth-value 1 (clairn.layout:box-scroll-offset box))
                                                  content-range))))
                    (want (* content-range (/ (max 0d0 (min range (- py grab track-top))) range)))
                    (dy (- want (nth-value 1 (clairn.layout:box-scroll-offset box)))))
               (when (clairn.layout:scroll-box-by box 0d0 dy)
                 (paint-page page)
                 ;; the element's scroll event
                 (when (page-window page)
                   (clairn.script:note-element-scroll (clairn.layout:box-node box)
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
                       (* (max-scroll-x browser) (/ (- x grab) (- track thumb))))))))))

;;; ---- the list of an open select element (clairn.script keeps which one is open)

(defun select-list-geometry (browser)
  "The open select of the page and where its list is drawn in the window:
select, x, y, width, row height, labels; NIL when no list is open."
  (let* ((window (browser-window browser))
         (select (and window (clairn.script:open-select window))))
    (when (and select (clairn.dom:element-box select))
      (multiple-value-bind (x y w h)
          (clairn.layout:element-rect select :scroll-x (browser-scroll-x browser)
                                             :scroll-y (browser-scroll-y browser))
        (let* ((labels (clairn.script:select-option-labels select))
               (font (ui-font))
               (width (max w (+ 24 (reduce #'max labels :initial-value 0
                                           :key (lambda (l)
                                                  (clairn.platform:text-width font (first l))))))))
          (values select (- x (browser-scroll-x browser))
                  (+ (- (+ y h) (browser-scroll-y browser)) (browser-view-top browser))
                  width 22 labels))))))

(defun draw-select-list (browser canvas)
  (multiple-value-bind (select x y width row labels) (select-list-geometry browser)
    (when select
      (let* ((zoom (browser-zoom browser))
             (font (if (= zoom 1)
                       (ui-font)
                       (clairn.platform:open-font '(:sans-serif) (* 14 zoom) 400 nil)))
             (height (* row (length labels) zoom)))
        (multiple-value-setq (x y) (window-point browser x y t))
        (setf width (* width zoom) row (* row zoom))
        (clairn.platform:canvas-fill-rect canvas (1- x) (1- y) (+ width 2) (+ height 2) 120 120 120)
        (clairn.platform:canvas-fill-rect canvas x y width height 255 255 255)
        (loop for (label selected disabled) in labels
              for top from y by row
              do (when selected
                   (clairn.platform:canvas-fill-rect canvas x top width row 210 228 255))
                 (let ((shade (if disabled 150 20)))
                   (clairn.platform:canvas-draw-text
                    canvas font label 0 (length label) (+ x (* 8d0 zoom))
                    (+ top (* 4d0 zoom) (clairn.platform:font-ascent font))
                    shade shade shade)))))))

(defun select-list-click (browser x y)
  "A click while a select list is open: an entry is chosen, or the list
closes.  True when the click was for the list."
  (multiple-value-bind (select lx ly width row labels) (select-list-geometry browser)
    (when select
      (let ((window (browser-window browser)))
        (cond ((and (<= lx x (+ lx width)) (<= ly y (+ ly (* row (length labels)))))
               (clairn.script:choose-select-option
                window select (min (1- (length labels)) (floor (- y ly) row)))
               t)
              ;; a click on the select itself: the page gets it, and its
              ;; click closes the list (TOGGLE-SELECT-LIST)
              ((let ((node (pointer-node browser x y)))
                 (loop for n = node then (clairn.dom:node-parent n)
                       while n thereis (eq n select)))
               nil)
              (t (clairn.script:close-select window) nil))))))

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
    (clairn.dom:do-descendants (node (page-document page) nil)
      (when (and (clairn.dom:element-p node)
                 (string= (clairn.dom:element-local-name node) "iframe"))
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
                    (box (clairn.dom:element-box iframe)))
               (unless (and box (page-window (cdr step))) (return nil))
               (multiple-value-bind (bx by)
                   (clairn.layout:element-rect iframe :scroll-x (frame-view-sx view)
                                                      :scroll-y (frame-view-sy view))
                 (let ((x (+ (frame-view-x view) (- bx (frame-view-sx view))
                             (clairn.layout:box-border-left box)
                             (clairn.layout:box-padding-left box)))
                       (y (+ (frame-view-y view) (- by (frame-view-sy view))
                             (clairn.layout:box-border-top box)
                             (clairn.layout:box-padding-top box))))
                   (setf view (make-frame-view
                               :window (page-window (cdr step)) :page (cdr step) :x x :y y
                               :sx (page-scroll-x (cdr step)) :sy (page-scroll-y (cdr step))
                               :clip (clip-intersection
                                      (frame-view-clip view)
                                      (list x y (clairn.layout:box-content-width box)
                                            (clairn.layout:box-content-height box)))))))))))))))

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
      (clairn.platform:canvas-push-clip canvas wx wy (* w zoom) (* h zoom)))))

(defun draw-selection (browser canvas)
  "The selected text of the page (and of the frame pressed last) is
highlighted (over the text: the color of the highlight with the text
showing through)."
  (unless (browser-error browser)
    (dolist (view (drawn-views browser))
      (let ((window (frame-view-window view))
            (page (frame-view-page view)))
        (when (and window page (page-boxes page)
                   (clairn.script:has-selection-p window))
          (apply #'push-view-clip browser canvas (frame-view-clip view))
          (dolist (rect (clairn.layout:text-selection-rects
                         (page-boxes page)
                         (lambda (node) (clairn.script:selection-node-span window node))
                         :scroll-x (frame-view-sx view) :scroll-y (frame-view-sy view)))
            (fill-frame-rect browser canvas view rect))
          (clairn.platform:canvas-pop-clip canvas))))))

(defun draw-control-selection (browser canvas)
  "The text selected in the focused text control is highlighted."
  (dolist (view (drawn-views browser))
    (let* ((window (frame-view-window view))
           (control (and window (clairn.script:focused-element window))))
      (when (and control (clairn.script:text-control-p control)
                 (clairn.dom:element-box control))
        (let* ((plist (clairn.dom:node-plist control))
               (start (getf plist :selection-start)) (end (getf plist :selection-end)))
          (apply #'push-view-clip browser canvas (frame-view-clip view))
          (if (and (integerp start) (integerp end) (< start end))
              (dolist (rect (clairn.layout:control-selection-rects
                             control (clairn.script:control-value control) start end
                             :scroll-x (frame-view-sx view) :scroll-y (frame-view-sy view)))
                (fill-frame-rect browser canvas view rect))
              (draw-control-caret browser view canvas control))
          (clairn.platform:canvas-pop-clip canvas))))))

(defun draw-control-caret (browser view canvas control)
  "The caret of the focused text control CONTROL (nothing is selected in
it): a line 1px wide where its selection ends, in the color of its text,
inside its padding box."
  (let* ((value (clairn.script:control-value control))
         (end (getf (clairn.dom:node-plist control) :selection-end))
         (sx (frame-view-sx view)) (sy (frame-view-sy view))
         (rect (clairn.layout:control-caret-rect
                control value (if (and (integerp end) (<= 0 end (length value)))
                                  end
                                  (length value))
                :scroll-x sx :scroll-y sy))
         (box (clairn.dom:element-box control)))
    (when rect
      (destructuring-bind (x y w h) rect
        (multiple-value-bind (bx by bw bh)
            (clairn.layout:element-rect control :scroll-x sx :scroll-y sy)
          ;; (inside the padding box: a caret scrolled out is not drawn; at
          ;; its right edge, as Chrome, it is drawn inside)
          (let* ((left (+ bx (clairn.layout:box-border-left box)))
                 (right (- (+ bx bw) (clairn.layout:box-border-right box)))
                 (x (if (<= (- right w) x right) (- right w) x))
                 (ox (- (frame-view-x view) sx)) (oy (- (frame-view-y view) sy)))
            (when (<= left x (- right w))
              (push-view-clip browser canvas (+ left ox) (+ by oy) (- right left) bh)
              (multiple-value-bind (r g b) (caret-color control)
                (fill-view-rect browser canvas (+ x ox) (+ y oy) w h r g b))
              (clairn.platform:canvas-pop-clip canvas))))))))

(defun draw-editable-caret (browser canvas)
  "The caret of the editing host (contenteditable) that has the focus,
where the selection is collapsed in it: a line 1px wide in the color of
the text there (or its caret-color)."
  (let ((window (browser-window browser))
        (page (browser-page browser)))
    (when (and window page (page-boxes page) (null (browser-error browser)))
      (multiple-value-bind (node offset upstream) (clairn.script:editable-caret window)
        (let* ((sx (browser-scroll-x browser)) (sy (browser-scroll-y browser))
               (rect (and node (clairn.layout:editable-caret-rect node offset :upstream upstream
                                                                              :scroll-x sx
                                                                              :scroll-y sy)))
               (element (and node (if (clairn.dom:element-p node)
                                      node
                                      (clairn.dom:node-parent node)))))
          (when (and rect (clairn.dom:element-p element))
            (destructuring-bind (x y w h) rect
              (multiple-value-bind (r g b) (caret-color element)
                (fill-view-rect browser canvas (- x sx) (+ (- y sy) (browser-view-top browser))
                                w h r g b)))))))))

(defun draw-drag (browser canvas)
  "While the selected text is dragged, as Chrome: a caret where it would
be dropped, and its picture (only the text), translucent, moved with the
pointer."
  (let ((press (browser-press browser)))
    (when (and (eq (getf press :kind) :page) (getf press :dragging)
               (eq (getf press :page) (browser-page browser))
               (null (browser-error browser)))
      (draw-drop-caret browser canvas (getf press :drop-caret))
      (draw-drag-image browser canvas press))))

(defun draw-drop-caret (browser canvas caret)
  "The caret CARET (see DROP-CARET): a line 1px wide in the color of the
text there."
  (when caret
    (destructuring-bind (frame node index) caret
      (let* ((view (or (and frame (view-of-frame browser frame)) (top-view browser)))
             (sx (frame-view-sx view)) (sy (frame-view-sy view))
             (control (clairn.dom:element-p node))
             (rect (if control
                       (clairn.layout:control-caret-rect node (clairn.script:control-value node)
                                                         index :scroll-x sx :scroll-y sy)
                       (clairn.layout:editable-caret-rect node index :scroll-x sx :scroll-y sy)))
             (element (if control node (clairn.dom:node-parent node))))
        (when (and rect (clairn.dom:element-p element))
          (destructuring-bind (x y w h) rect
            (apply #'push-view-clip browser canvas (frame-view-clip view))
            (multiple-value-bind (r g b) (caret-color element)
              (fill-view-rect browser canvas (+ (frame-view-x view) (- x sx))
                              (+ (frame-view-y view) (- y sy)) w h r g b))
            (clairn.platform:canvas-pop-clip canvas)))))))

(defun drag-source-rects (view source)
  "The rectangles (x y w h, page coordinates of the document of VIEW) of
the dragged text: the selection of the text control SOURCE, or that of
the document."
  (let ((sx (frame-view-sx view)) (sy (frame-view-sy view)))
    (if (and (clairn.dom:element-p source) (clairn.script:text-control-p source))
        (let* ((plist (clairn.dom:node-plist source))
               (start (getf plist :selection-start)) (end (getf plist :selection-end)))
          (and (integerp start) (integerp end) (< start end)
               (clairn.dom:element-box source)
               (clairn.layout:control-selection-rects
                source (clairn.script:control-value source) start end
                :scroll-x sx :scroll-y sy)))
        (let ((window (frame-view-window view))
              (page (frame-view-page view)))
          (and window page (page-boxes page)
               (clairn.layout:text-selection-rects
                (page-boxes page)
                (lambda (node) (clairn.script:selection-node-span window node))
                :scroll-x sx :scroll-y sy))))))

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
          (clairn.platform:canvas-push-layer canvas (+ x0 dx) (+ y0 dy) (- x1 x0) (- y1 y0)
                                             (list 0d0 0d0 0d0 0d0) 0.75d0)
          (dolist (box boxes)
            (destructuring-bind (x y w h) box
              (clairn.platform:canvas-push-clip canvas (+ x dx) (+ y dy) w h)
              (clairn.paint:render-display-list
               items canvas
               :scroll-x (browser-scroll-x browser) :scroll-y (browser-scroll-y browser)
               :origin-x dx :origin-y (+ (coerce (browser-view-top browser) 'double-float) dy)
               :zoom zoom)
              (clairn.platform:canvas-pop-clip canvas)))
          (clairn.platform:canvas-pop-layer canvas))))))

(defun caret-color (element)
  "The color of the caret in ELEMENT: its caret-color, or (auto) the color
of its text.  Red, green and blue."
  (let* ((style (clairn.dom:element-style element))
         (color (and style (svref style clairn.css:+caret-color+))))
    (unless (clairn.css:color-p color)
      (setf color (and style (svref style clairn.css:+color+))))
    (if (clairn.css:color-p color)
        (values (clairn.css:color-r color) (clairn.css:color-g color) (clairn.css:color-b color))
        (values 0 0 0))))

(defun browser-draw (browser canvas)
  "Draw the window's contents on CANVAS."
  (let ((width (browser-width browser)) (height (browser-height browser))
        (page (browser-page browser)))
    (clairn.platform:canvas-clear canvas 255 255 255)
    (clairn.platform:canvas-push-clip canvas 0 (browser-view-top browser) width (page-area-height browser))
    (cond ((browser-error browser)
           (let ((font (ui-font)) (text (concat "読み込めませんでした: " (browser-error browser))))
             (clairn.platform:canvas-draw-text canvas font text 0 (length text) 24d0
                                               (+ (browser-view-top browser) 40d0) 160 30 30)))
          ((and page (page-display-list page))
           (clairn.paint:render-display-list (page-display-list page) canvas
                                             :scroll-x (browser-scroll-x browser)
                                             :scroll-y (browser-scroll-y browser)
                                             :origin-y (coerce (browser-view-top browser) 'double-float)
                                             :zoom (browser-zoom browser))))
    (draw-selection browser canvas)
    (draw-control-selection browser canvas)
    (draw-editable-caret browser canvas)
    (draw-drag browser canvas)
    (clairn.platform:canvas-pop-clip canvas)
    (draw-select-list browser canvas)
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
           (node (and window (or (clairn.script:focused-element window)
                                 (clairn.script:focus-start window)))))
      (dotimes (depth 8 nil)
        (let* ((frame (and window (not (eq window top))
                           (browser-page browser)
                           (frame-page-of-document (browser-page browser)
                                                   (clairn.script:window-document window) 0)))
               (page (if frame frame (browser-page browser)))
               (box (do ((n node (clairn.dom:node-parent n)))
                        ((null n) nil)
                      (when (and (clairn.dom:element-p n) (clairn.dom:element-box n))
                        (return (clairn.dom:element-box n))))))
          (when (or (null window) (null page) (and (not (eq window top)) (null frame)))
            (return nil))
          (when box
            (dolist (c (rest (clairn.layout:containing-block-chain box)))
              (when (clairn.layout:box-scrollable-p c)
                (let ((dy (key-dy (- (clairn.layout:box-height c) (clairn.layout:box-border-top c)
                                     (clairn.layout:box-border-bottom c)))))
                  (when (and dy (user-scroll-by browser
                                                (list* :box (clairn.layout:box-node c) frame)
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
          (setf node (clairn.script:window-frame-element window)
                window (clairn.script:window-parent-window window)))))))

(defvar *last-click* nil
  "Time (ms), position and count of the last click: (time x y count).")

(defun click-count (x y)
  "1, or 2, 3 ... when this click at X, Y follows the one before closely
(a double click, a triple click)."
  (let* ((now (clairn.platform:current-time-ms))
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
        (document (and node (clairn.dom:node-document node))))
    (and page document (not (eq document (page-document page)))
         (let ((frame (frame-page-of-document page document 0)))
           (and frame (page-window frame) frame)))))

(defun dom-button (button)
  "The DOM number of the platform's BUTTON (1 left, 2 middle, 3 right, 4 back, 5 forward)."
  (case button (1 0) (2 1) (3 2) (4 3) (5 4) (t 0)))

(defun pointer-node (browser x y)
  "The node that a press at X, Y in the page area goes to: what is there,
or below the content the root element (as in Chrome)."
  (or (node-at browser x y)
      (and (>= y (browser-view-top browser)) (browser-page browser)
           (clairn.dom:document-element (page-document (browser-page browser))))))

(defun browser-mouse-down (browser x y &optional (button 1) count ctrl shift alt meta)
  "(:mouse-down x y button count ctrl shift alt meta): a button is pressed.
COUNT is the click count the platform gives (or run-browser-script); when
NIL it is counted by the timing.  The page gets pointerdown and mousedown
now, the rest when the button is released (BROWSER-MOUSE-UP)."
  (setf *pointer* (cons x y))
  (let ((count (or count (if (= button 1) (click-count x y) 1))))
    (cond
      ((< y (browser-view-top browser))
       (setf (browser-press browser) nil)
       (cond ((/= button 1) nil)
             ((< x 34) (setf (browser-url-focus browser) nil) (browser-back browser) t)
             ((< x 66) (setf (browser-url-focus browser) nil) (browser-forward browser) t)
             ((< x 100) (setf (browser-url-focus browser) nil) (browser-reload browser) t)
             (t (setf (browser-url-focus browser) t
                      (browser-url-text browser) (browser-url browser))
                t)))
      ((= button 4) (browser-back browser) t)       ; the "back" mouse button
      ((= button 5) (browser-forward browser) t)
      ((and (= button 1) (browser-window browser) (select-list-click browser x y))
       (setf (browser-press browser) nil)
       t)
      ((and (= button 1) (or (page-thumb-at browser x y) (container-thumb-at browser x y)))
       ;; a thumb of a scroll bar: it follows the pointer until the release
       (setf (browser-press browser)
             (list* :button button
                    (or (page-thumb-at browser x y) (container-thumb-at browser x y))))
       nil)
      ((browser-window browser)
       ;; the scripts get the press; the rest comes with the release
       (apply-pending-hover browser)
       (browser-settle browser)
       (let* ((was-focused (browser-url-focus browser))
              (node (pointer-node browser x y))
              (window (if node (click-window browser node) (browser-window browser)))
              (frame (pressed-frame browser node)))
         (setf (browser-url-focus browser) nil
               (browser-press browser) (list :kind :page :button button :count count
                                             :window window :page (browser-page browser)
                                             :frame frame))
         (when (= button 1)
           (setf (browser-select-frame browser) frame))
         ;; the keys go to the document pressed (as Chrome's focused frame)
         (clairn.script:user-focus-window window)
         (when (and (clairn.script:user-mouse-down window node x (- y (browser-view-top browser))
                                                   :button (dom-button button) :count count
                                                   :ctrl ctrl :shift shift :alt alt :meta meta)
                    (= button 1)
                    (or frame (eq window (browser-window browser))))
           ;; the default action of the press: a selection starts (in the
           ;; document of the frame that was pressed)
           (let* ((view (view-of-frame browser frame))
                  ;; on the selected text: it may be dragged (BROWSER-DRAG)
                  (drag (and view (not shift) (eql count 1)
                             (selected-text-at view node x y)))
                  (select (and view (not drag)
                               (start-selection view node x y count shift))))
             (when drag
               (setf (getf (browser-press browser) :drag) (list* x y drag)))
             (when select
               (setf (getf (browser-press browser) :select) select))))
         (or was-focused (take-selection-redraw browser))))
      (t
       ;; without scripts: a link is followed when the button is released on it
       (let ((was-focused (browser-url-focus browser)))
         (multiple-value-bind (link download element) (link-at browser x y)
           (setf (browser-url-focus browser) nil
                 (browser-press browser) (list :kind :link :button button
                                               :link link :download download
                                               :element element)))
         was-focused)))))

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
                  ;; the dragged text is dropped there (no mouseup or click)
                  (let* ((view (or (and node (view-of-frame browser (pressed-frame browser node)))
                                   (top-view browser)))
                         (control (and node (form-control-around node)))
                         (index (and control (clairn.script:text-control-p control)
                                     (control-index view control x y))))
                    (multiple-value-bind (text offset)
                        (if control (values nil nil) (page-text-position view x y))
                      (clairn.script:user-drop window node x (- y (browser-view-top browser))
                                               :index index :text text :offset offset)))
                  ;; (drawn again: the picture of the dragged text goes)
                  (take-selection-redraw browser)
                  (return-from browser-mouse-up t))
                 (t
                  ;; (as Chrome: those of a press in a frame go to its
                  ;; document, also when released outside it)
                  (apply-pending-hover browser press)
                  (clairn.script:user-mouse-up window (or (pressed-frame-node browser press x y)
                                                          node)
                                               x (- y (browser-view-top browser))
                                               :button (dom-button button)
                                               :count (getf press :count)
                                               :ctrl ctrl :shift shift :alt alt :meta meta)
                  (let ((drag (getf press :drag)))
                    (when (and drag (= x (first drag)) (= y (second drag)))
                      ;; a click on the selected text: the selection
                      ;; collapses there (as Chrome, only when the pointer
                      ;; did not move)
                      (if (clairn.dom:element-p (third drag))
                          (clairn.script:user-control-select-at window (third drag) (fourth drag))
                          (clairn.script:user-select-at window (third drag) (fourth drag)))
                      (return-from browser-mouse-up (take-selection-redraw browser))))))))
           nil))
        (:link
         (let ((link (getf press :link)))
           (when (and link (member button '(1 2)) (equal link (link-at browser x y)))
             (follow-link-without-scripts browser (getf press :element) link
                                          (getf press :download)
                                          (cond ((= button 2) (if shift :foreground :background))
                                                (shift :foreground)
                                                ((or ctrl meta) :background)))
             t)))
        (t nil)))))

(defun follow-link-without-scripts (browser element link download new-tab)
  "Follow the link ELEMENT (to LINK) of a page without scripts, in its
target as with scripts (clairn.script:follow-hyperlink): this tab, a tab
of that name or a new one.  NEW-TAB: the user asked for a new tab
(:background, :foreground)."
  (let* ((referrer (and (browser-page browser) (page-url (browser-page browser))))
         (target (if element (clairn.script:element-target element) ""))
         (lower (ascii-downcase (strip-ascii-whitespace target))))
    (multiple-value-bind (noopener noreferrer)
        (if element (clairn.script:link-open-flags element target) (values nil nil))
      (declare (ignore noopener))
      (let ((referrer (and (not noreferrer) referrer)))
        (cond
          (new-tab
           (request-open browser link :background (eq new-tab :background)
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
  (do ((n node (clairn.dom:node-parent n)))
      ((null n) nil)
    (when (clairn.dom:element-p n)
      (let* ((style (clairn.dom:element-style n))
             (value (and style (svref style clairn.css:+user-select+))))
        (cond ((eq value :none) (return t))
              ((member value '(:text :all :contain)) (return nil)))))))

(defun form-control-around (node)
  "The form control (input, textarea, select, button) NODE is in, or NIL."
  (do ((n node (clairn.dom:node-parent n)))
      ((null n) nil)
    (when (and (clairn.dom:element-p n)
               (member (clairn.dom:element-local-name n) '("input" "textarea" "select" "button")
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
          (clairn.layout:text-position-at (page-boxes page)
                                          (+ (- x (frame-view-x view)) (frame-view-sx view))
                                          (+ (- (max y (second (frame-view-clip view)))
                                                (frame-view-y view))
                                             (frame-view-sy view))
                                          :scroll-x (frame-view-sx view)
                                          :scroll-y (frame-view-sy view))
        (when (and node (eq (clairn.dom:node-document node) (page-document page))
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
      ((and control (clairn.script:text-control-p control))
       ;; the selected text of a text control
       (let ((under (let ((clairn.layout:*char-under-point* t))
                      (control-index view control x y)))
             (index (control-index view control x y)))
         (and under index
              (clairn.script:user-point-in-control-selection-p window control under)
              (list control index))))
      ((and node (not control))
       (multiple-value-bind (under-text under) (let ((clairn.layout:*char-under-point* t))
                                                 (page-text-position view x y))
         (multiple-value-bind (text offset) (page-text-position view x y)
           (when (and text under-text
                      (do ((n under-text (clairn.dom:node-parent n)))
                          ((null n) nil)
                        (when (eq n node) (return t)))
                      (clairn.script:user-point-in-selection-p window under-text under))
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
       (when (clairn.script:text-control-p control)
         (clairn.script:user-select-none window)
         (let ((index (control-index view control x y)))
           (when index
             (clairn.script:user-control-select-at window control index
                                                   :extend shift :word (eql count 2)
                                                   :paragraph paragraph)
             control))))
      ((and node (user-select-none-p node)) nil)
      (t
       (multiple-value-bind (text offset past-end) (page-text-position view x y)
         (cond ((and (not shift)
                     (clairn.script:user-select-in-editing-host window node text))
                t)
               (text
                (clairn.script:user-select-at window text offset :extend shift
                                                                  :word (eql count 2)
                                                                  :paragraph paragraph
                                                                  :past-end past-end)
                t)
               ((not shift) (clairn.script:user-select-none window) nil)))))))

(defun control-index (view control x y)
  "The character of the value of the text control CONTROL nearest to the
window position X, Y, or NIL."
  (clairn.layout:control-text-index control (clairn.script:control-value control)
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
        (when (and window (clairn.script:take-selection-dirty window))
          (setf changed t))))))

(defun key-window (browser)
  "The window that the keys go to (and Ctrl+C and Ctrl+A act in): the one
with the focus, the page or a frame (a click or Tab moves it there)."
  (let ((top (browser-window browser)))
    (and top (clairn.script:focused-window top))))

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
  (multiple-value-bind (cw ch) (clairn.layout:box-scroll-extent box)
    (or (> ch (+ (- (clairn.layout:box-height box) (clairn.layout:box-border-top box)
                    (clairn.layout:box-border-bottom box))
                 0.5d0))
        (> cw (+ (- (clairn.layout:box-width box) (clairn.layout:box-border-left box)
                    (clairn.layout:box-border-right box))
                 0.5d0)))))

(defun viewport-overflows-p (page)
  "True when the document of PAGE is larger than its viewport."
  (let ((boxes (page-boxes page)))
    (and boxes
         (or (> (clairn.layout:box-scroll-height boxes) (+ (page-height page) 0.5d0))
             (> (clairn.layout:box-scroll-width boxes) (+ (page-width page) 0.5d0))))))

(defun drag-pointer-node (browser press x y)
  "The node at X, Y for a drag after PRESS: one pressed in a frame has the
moves (as Chrome), anywhere in the window: what is there in its document
(else in the page)."
  (let* ((frame (getf press :frame))
         (view (and frame (view-of-frame browser frame))))
    (if (null view)
        (pointer-node browser x y)
        (or (clairn.layout:hit-test (page-boxes frame)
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
             (box (do ((m n (clairn.dom:node-parent m)))
                      ((null m) nil)
                    (when (and (clairn.dom:element-p m) (clairn.dom:element-box m))
                      (return (clairn.dom:element-box m))))))
        (when (or (null page) (null (page-boxes page))) (return))
        ;; (the chain of containing blocks: an absolute box does not
        ;; scroll the scroll containers inside its containing block)
        (dolist (c (if box (clairn.layout:containing-block-chain box) '()))
          (when (and (not started) (clairn.layout:viewport-fixed-p c))
            (return-from autoscroll-chain nil))
          (when (and (clairn.layout:box-scrollable-p c)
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
        ((eq (clairn.dom:element-box (clairn.layout:box-node box)) box)
         ;; the padding box, in the window
         (multiple-value-bind (bx by bw bh) (clairn.layout:box-absolute-rect box)
           (let ((x0 (+ (frame-view-x view) (- bx (frame-view-sx view))
                        (clairn.layout:box-border-left box)))
                 (y0 (+ (frame-view-y view) (- by (frame-view-sy view))
                        (clairn.layout:box-border-top box))))
             (values x0 y0
                     (+ x0 (- bw (clairn.layout:box-border-left box)
                              (clairn.layout:box-border-right box)))
                     (+ y0 (- bh (clairn.layout:box-border-top box)
                              (clairn.layout:box-border-bottom box)))))))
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
       (multiple-value-bind (x y) (clairn.layout:box-scroll-offset box)
         (when (clairn.layout:scroll-box-by box dx dy)
           (let ((page (or frame (browser-page browser))))
             (when (page-window page)
               (clairn.script:note-element-scroll (clairn.layout:box-node box)
                                                  (page-window page)))))
         (multiple-value-bind (nx ny) (clairn.layout:box-scroll-offset box)
           (values (- nx x) (- ny y))))))))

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
                                        (list* :box (clairn.layout:box-node (second scroller))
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
;;; scrolls as the scripts' smooth scrolls (CLAIRN.SCRIPT:SMOOTH-SCROLL-TO).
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
  (let ((box (clairn.dom:element-box (second scroller))))
    (and box (clairn.layout:box-scrollable-p box) box)))

(defun scroller-position (browser scroller)
  "Where SCROLLER (see USER-SCROLL) is scrolled: x and y; NIL when it is gone."
  (let ((frame (cddr scroller)))
    (cond ((and (eq (first scroller) :viewport) frame)
           (values (page-scroll-x frame) (page-scroll-y frame)))
          ((eq (first scroller) :viewport)
           (values (browser-scroll-x browser) (browser-scroll-y browser)))
          (t (let ((box (scroller-box scroller)))
               (and box (clairn.layout:box-scroll-offset box)))))))

(defun scroller-limits (browser scroller)
  "How far SCROLLER can be scrolled: the largest x and y."
  (let ((frame (cddr scroller)))
    (cond ((and (eq (first scroller) :viewport) frame)
           (let ((boxes (page-boxes frame)))
             (if boxes
                 (values (max 0d0 (- (clairn.layout:box-scroll-width boxes) (page-width frame)))
                         (max 0d0 (- (clairn.layout:box-scroll-height boxes) (page-height frame))))
                 (values 0d0 0d0))))
          ((eq (first scroller) :viewport) (values (max-scroll-x browser) (max-scroll browser)))
          (t (clairn.layout:box-scroll-limits (scroller-box scroller))))))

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
      (multiple-value-bind (max-x max-y) (scroller-limits browser scroller)
        (let* ((tx (max 0d0 (min max-x (coerce (round x) 'double-float))))
               (ty (max 0d0 (min max-y (coerce (round y) 'double-float))))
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
                    :start (clairn.platform:current-time-ms)
                    :duration (ecase kind
                                (:key 150d0)
                                (:wheel (/ (* 1000d0 (max 6d0 (min 12d0 (- 14d0 (/ distance 60d0)))))
                                           60d0))
                                (:fragment (min 1480d0 (/ (* 1000d0 (sqrt distance)) 60d0))))
                    :easing (if (eq kind :fragment) '(:cubic-bezier 0.4d0 0d0 0d0 1d0) :ease-in-out)
                    :x cx :y cy :moved (and going (uscroll-moved going)))
                   (browser-user-scrolls browser))
             (multiple-value-bind (window target) (scroller-script-target browser scroller)
               (when window (clairn.script:hold-scrollend window target)))
             (clairn.platform:schedule-tick 16)
             t)))))))

(defun end-user-scroll (browser s fire)
  "S is over (FIRE: see CLAIRN.SCRIPT:RELEASE-SCROLLEND)."
  (setf (browser-user-scrolls browser) (remove s (browser-user-scrolls browser)))
  (multiple-value-bind (window target) (scroller-script-target browser (uscroll-scroller s))
    (when window (clairn.script:release-scrollend window target fire))))

(defun put-scroller (browser scroller x y)
  "Scroll SCROLLER to X, Y (and draw the page again)."
  (multiple-value-bind (cx cy) (scroller-position browser scroller)
    (let ((real (if (eq (first scroller) :box)
                    (list* :box (scroller-box scroller) (cddr scroller))
                    scroller)))
      (multiple-value-bind (sx sy) (scroll-scroller-by browser real (- x cx) (- y cy))
        (unless (or (and (zerop sx) (zerop sy))
                    (and (eq (first scroller) :viewport) (null (cddr scroller))))
          ;; (the page scrolled draws itself: SET-SCROLL)
          (paint-page (browser-page browser)))))))

(defun step-user-scrolls (browser)
  "A frame of the smooth scrolls of the user.  True when something moved."
  (let ((now (clairn.platform:current-time-ms))
        (moved nil))
    (dolist (s (reverse (browser-user-scrolls browser)) moved)
      (let ((scroller (uscroll-scroller s)))
        (multiple-value-bind (cx cy) (scroller-position browser scroller)
          (if (or (null cx) (not (eq (uscroll-page s) (browser-page browser)))
                  (/= cx (uscroll-x s)) (/= cy (uscroll-y s)))
              ;; it is gone, or something else scrolled it
              (end-user-scroll browser s nil)
              (let* ((p (min 1d0 (/ (- now (uscroll-start s)) (uscroll-duration s))))
                     (e (clairn.css:apply-easing (uscroll-easing s) p))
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
  (let ((end (+ (clairn.platform:current-time-ms) max-ms)))
    (loop while (and (browser-user-scrolls browser)
                     (< (clairn.platform:current-time-ms) end))
          do (let ((next (+ (clairn.platform:current-time-ms) 16))
                   (page (browser-page browser)))
               (when (and page (page-loop page))
                 (clairn.loop:run-for (page-loop page) 16))
               (let ((left (- next (clairn.platform:current-time-ms))))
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
         ((getf press :dragging)
          ;; the selected text is dragged (its picture follows the pointer)
          (drag-over browser x y)
          t)
         ((getf press :drag)
          ;; pressed on the selected text: moved far enough, it is dragged
          (destructuring-bind (px py text offset) (getf press :drag)
            (declare (ignore offset))
            (when (>= (max (abs (- x px)) (abs (- y py))) 4)
              (setf (getf (browser-press browser) :drag) nil)
              ;; (as Chrome: the page gets the mousemove of this move first,
              ;; then no more mouse events until the drop)
              (setf *pending-hover* (list (clairn.platform:current-time-ms) x y))
              (apply-pending-hover browser)
              (when (clairn.script:user-drag-start (getf press :window) text
                                                   px (- py (browser-view-top browser)))
                (setf (getf (browser-press browser) :dragging) t
                      (getf (browser-press browser) :drag-source) text
                      (getf (browser-press browser) :drag-from) (list px py))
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

(defun drag-over (browser x y)
  "The dragged text is over X, Y: the page gets dragenter, dragover and the
rest; the press keeps where the pointer is (:drag-at) and where the caret
that shows where the text would go is (:drop-caret, see DROP-CARET)."
  (let ((press (browser-press browser))
        (node (pointer-node browser x y)))
    (multiple-value-bind (accept into)
        (clairn.script:user-drag-over (getf press :window) node x (- y (browser-view-top browser)))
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
    (if (clairn.script:text-control-p into)
        (let ((index (control-index view into x y)))
          (and index (list frame into index)))
        (multiple-value-bind (text offset) (page-text-position view x y)
          (and text (clairn.dom:contains-p into text)
               (list frame text (clairn.script:char-offset-units text offset)))))))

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
              (clairn.script:user-select-to (frame-view-window view) text offset)
              (take-selection-redraw browser)))
          (let ((index (control-index view select x y)))
            (when index
              (clairn.script:user-control-select-to (frame-view-window view) select index)
              t))))))

(defun browser-event (browser event)
  "Handle EVENT in the tab that is shown, of those BROWSER is in.  Returns
true when the window has to be drawn again, and :QUIT when the window is
to be closed."
  (let* ((tab (active-tab browser))
         (result (multiple-value-bind (handled result) (tab-strip-event tab event)
                   (if handled result (browser-event-1 tab event)))))
    (case (first event)
      ;; the scripts of the other tabs run too; they all have the window's size
      (:tick (dolist (other (tab-list browser))
               (let ((page (browser-page other)))
                 (when (and (not (eq other tab)) page (page-loop page))
                   (clairn.loop:run-ready (page-loop page))))))
      (:resize (dolist (other (tab-list browser))
                 (unless (eq other tab)
                   (browser-resize other (second event) (third event))))))
    (if (eq result :quit)
        :quit
        (let ((changed (browser-settle tab)))
          ;; what the scripts of the other tabs asked for (a tab that a
          ;; script opened goes to its URL; window.close())
          (dolist (other (tab-list browser))
            (when (and (not (eq other tab)) (browser-pending other))
              (browser-settle other)))
          (cond ((and (browser-tabs browser) (tab-set-quit (browser-tabs browser))) :quit)
                ((not (eq tab (active-tab browser)))
                 (let ((shown (active-tab browser)))
                   (setf (browser-press shown) nil)
                   (browser-settle shown))
                 t)
                (t (or changed result)))))))

(defun tab-strip-event (browser event)
  "The keys and the clicks for the tabs (Ctrl+T, Ctrl+W, Ctrl+Tab, the tab
strip).  Two values: true when EVENT was for them, and the result."
  (case (first event)
    (:key
     (destructuring-bind (name &optional ctrl alt shift) (rest event)
       (cond ((not (and ctrl (not alt))) nil)
             ((eq name :t) (new-tab browser) (values t t))
             ((eq name :w) (values t (or (eq (close-tab browser) :quit) t)))
             ((and (eq name :tab) (not shift)) (switch-tab browser 1) (values t t))
             ((eq name :tab) (switch-tab browser -1) (values t t))
             ((eq name :page-down) (values t (switch-tab browser 1)))
             ((eq name :page-up) (values t (switch-tab browser -1)))
             (t nil))))
    (:mouse-down
     (destructuring-bind (x y &optional (button 1) &rest more) (rest event)
       (declare (ignore more))
       (let ((hit (and (< y +toolbar-height+) (tab-strip-hit browser x))))
         (when hit
           (setf (browser-press browser) nil)
           (destructuring-bind (tab . part) hit
             (cond ((or (eq part :close) (= button 2))
                    (values t (or (eq (close-tab tab) :quit) t)))
                   ((= button 1) (show-tab tab) (values t t))
                   (t (values t nil))))))))
    (t nil)))

(defun browser-event-1 (browser event)
  ;; as Chrome: an arrow key scrolls 40 px (of the window: fewer CSS px
  ;; when the page is zoomed in), a page 87.5 % of the view
  (let ((line (/ 40d0 (browser-zoom browser)))
        (page-step (coerce (floor (* 0.875d0 (view-height browser))) 'double-float)))
    (when (member (first event) '(:mouse-move :mouse-down :mouse-up))
      ;; (from here on positions are those of the view: see VIEW-POINT)
      (multiple-value-bind (x y) (view-point browser (second event) (third event))
        (setf event (list* (first event) x y (nthcdr 3 event)))))
    (case (first event)
      (:quit :quit)
      (:init t)
      (:tick
       (when (selection-autoscroll browser)
         (clairn.platform:schedule-tick 16))
       (when (browser-user-scrolls browser)
         (step-user-scrolls browser)
         (when (browser-user-scrolls browser)
           (clairn.platform:schedule-tick 16))
         ;; (the window is drawn again: BROWSER-SETTLE)
         (setf (browser-scrolled browser) t))
       (when (and *pending-hover*
                  (>= (- (clairn.platform:current-time-ms) (first *pending-hover*)) 30))
         (apply-pending-hover browser))
       (let ((page (browser-page browser)))
         (when (and page (null (page-loop page)) (animation-tick-due-p page))
           (tick-animations page))
         (and page (page-loop page)
              (clairn.loop:run-ready (page-loop page))
              nil)))
      (:resize (browser-resize browser (second event) (third event)))
      (:wheel
       ;; (:wheel dx dy ctrl): positive dy scrolls down, in window px.  A
       ;; scroll container under the pointer scrolls first; when it is at its
       ;; end, the page does.  With Ctrl the wheel zooms (as Chrome).
       (destructuring-bind (dx dy &optional ctrl) (rest event)
         (if ctrl
             (and (/= dy 0) (browser-zoom-step browser (if (minusp dy) 1 -1)))
             (let ((dx (/ dx (browser-zoom browser))) (dy (/ dy (browser-zoom browser))))
               (wheel-scroll browser dx dy)))))
      (:mouse-move
       ;; (:mouse-move x y ctrl shift alt meta)
       (setf *pointer* (cons (second event) (third event)))
       (let ((link (link-at browser (second event) (third event)))
             (dragged (browser-drag browser (second event) (third event))))
         (when (getf (browser-press browser) :select)
           ;; (beyond an edge, the selection scrolls it: SELECTION-AUTOSCROLL)
           (clairn.platform:schedule-tick 16))
         (when (and (browser-window browser) (not (getf (browser-press browser) :dragging)))
           ;; (while text is dragged, the page gets drag events, not
           ;; mouse events)
           ;; the hover state and the mouse events wait until the pointer
           ;; rests a moment (APPLY-PENDING-HOVER): each change of :hover
           ;; makes the page compute its styles again
           (setf *pending-hover* (list* (clairn.platform:current-time-ms) (rest event)))
           (clairn.platform:schedule-tick 40))
         (or (unless (equal link (browser-hover browser))
               (setf (browser-hover browser) link)
               t)
             dragged)))
      (:mouse-down (apply #'browser-mouse-down browser (rest event)))
      (:mouse-up (apply #'browser-mouse-up browser (rest event)))
      (:text
       (cond ((browser-url-focus browser)
              (setf (browser-url-text browser)
                    (concat (browser-url-text browser) (second event)))
              t)
             ((browser-window browser)
              (clairn.script:user-type-text (key-window browser) (second event)))))
      (:key
       ;; (:key name ctrl alt shift), NAME a keyword
       (destructuring-bind (name &optional ctrl alt shift) (rest event)
         (cond
           ((and ctrl (eq name :q)) :quit)
           ((and ctrl (eq name :l))
            (setf (browser-url-focus browser) t
                  (browser-url-text browser) (browser-url browser))
            t)
           ((getf (browser-press browser) :dragging)
            ;; while text is dragged the keys go to the drag: Escape
            ;; cancels it (as Chrome), the others do nothing
            (when (eq name :escape)
              (let ((press (browser-press browser)))
                (setf (getf (browser-press browser) :dragging) nil
                      (getf (browser-press browser) :canceled) t)
                (clairn.script:user-drag-cancel (getf press :window)
                                                (if *pointer* (car *pointer*) 0)
                                                (- (if *pointer* (cdr *pointer*) 0)
                                                   (browser-view-top browser))))
              ;; (and its picture goes)
              t))
           ((or (and ctrl (eq name :r)) (eq name :f5)) (browser-reload browser) t)
           ((and alt (eq name :left)) (browser-back browser) t)
           ((and alt (eq name :right)) (browser-forward browser) t)
           ((and (browser-url-focus browser) (zoom-key-command browser name ctrl alt)))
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
           ((and (browser-window browser)
                 (clairn.script:user-key (key-window browser) name
                                         :ctrl ctrl :alt alt :shift shift))
            ;; the page took the key
            nil)
           ((zoom-key-command browser name ctrl alt))
           ((and ctrl (not alt) (member name '(:c :x :v :a)) (browser-window browser))
            ;; the clipboard, and select all
            (clairn.script:user-clipboard-key (key-window browser) name)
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
                (:backspace (if shift (browser-forward browser) (browser-back browser)) t)
                (t nil)))))))
      (t nil))))

;;; ---- running

(defun run-browser (url &key (width 1280) (height 800) (scripting t))
  "Open a window showing URL and handle its events until it is closed."
  ;; (the window keeps cookies and localStorage, in CLAIRN_PROFILE or else
  ;; in the default profile)
  (unless (clairn.net:profile-directory)
    (setf clairn.net:*profile-directory* (clairn.net:default-profile-directory)))
  (let ((browser (make-browser :width width :height height :scripting scripting
                               :live-animations t))
        (saved (clairn.platform:current-time-ms)))
    (clairn.platform:run-window
     (lambda (event canvas)
       (let ((result (if (eq (first event) :init)
                         (progn (browser-navigate browser url) t)
                         (browser-event browser event))))
         ;; what changed is saved every few seconds, and when the window closes
         (let ((now (clairn.platform:current-time-ms)))
           (when (or (eq result :quit) (> (- now saved) 2000))
             (setf saved now)
             (clairn.net:save-profile)))
         (cond ((eq result :quit) :quit)
               (result
                (when canvas
                  (let ((tab (active-tab browser)))
                    (browser-draw tab canvas)
                    (clairn.platform:set-window-title (concat (browser-title tab)
                                                              " — Clairn"))))
                t)
               (t nil))))
     :title "Clairn" :width width :height height)
    (clairn.net:save-profile)))

(defun selected-element (browser selector)
  (let ((page (browser-page browser)))
    (and page
         (handler-case (clairn.css:query-selector (page-document page) selector) (error () nil)))))

(defun shown-element (browser selector)
  "The first element matching SELECTOR that has a box with an area (what
a user could click), scrolled into view."
  (let* ((page (browser-page browser))
         (element
           (and page
                (find-if (lambda (e)
                           (and (clairn.dom:element-box e)
                                (multiple-value-bind (x y w h) (clairn.layout:element-rect e)
                                  (declare (ignore x y))
                                  (and (plusp w) (plusp h)))))
                         (handler-case
                          (clairn.css:query-selector-all (page-document page) selector) (error () nil))))))
    (when element
      (multiple-value-bind (x y w h)
          (clairn.layout:element-rect element :scroll-x (browser-scroll-x browser)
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
      (clairn.layout:element-rect element :scroll-x (browser-scroll-x browser)
                                          :scroll-y (browser-scroll-y browser))
    (multiple-value-bind (wx wy)
        (window-point browser (- (+ x (/ w 2)) (browser-scroll-x browser))
                      (+ (- (+ y (/ h 2)) (browser-scroll-y browser)) (browser-view-top browser)))
      (values (round wx) (round wy)))))

;;; ---- frames: what the window would show, one picture after another

(defun element-label (element)
  "tag#id.class.class: to name ELEMENT in a report."
  (let ((id (clairn.dom:get-attribute element "id"))
        (classes (clairn.dom:get-attribute element "class")))
    (format nil "~A~@[#~A~]~{.~A~}" (clairn.dom:element-local-name element)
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
      (clairn.dom:do-descendants (node (page-document page))
        (when (and (clairn.dom:element-p node) (clairn.dom:element-box node))
          (multiple-value-bind (x y w h)
              (clairn.layout:element-rect node :scroll-x left :scroll-y top)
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
                      (format nil "[~D,~A,~D,~D,~D,~D]" index (clairn.json:json-string label)
                              x y w h)))
                  (cdr frame))))

(defun record-frames (browser step &key (ms 1500))
  "After an input: run the page as the window does (what is ready, then
bring the page up to date: one picture each time), for MS ms, and print
each picture that differs from the one before (\"frame STEP N SCROLL-Y
[[index,label,x,y,w,h],...]\").  A box that moves and comes back
without input is a flicker."
  (let ((start (clairn.platform:current-time-ms))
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
      (loop while (< (- (clairn.platform:current-time-ms) start) ms)
            do (let ((page (browser-page browser)))
                 (when (and page (page-loop page))
                   (clairn.loop:run-ready (page-loop page)))
                 (step-user-scrolls browser)
                 (browser-settle browser)
                 (snap)
                 (sleep 0.016))))))

(defun run-browser-script (url commands &key (width 1280) (height 800) (scripting t))
  "Drive a browser without a window: go to URL, then run COMMANDS, a list
of strings:
  click X Y | scroll DY | hscroll DX | key NAME | back | forward | reload | goto URL
  mouse-down X Y [left|middle|right] [ctrl] [shift] [alt] [meta] [count=N]
  mouse-up X Y [BUTTON] [MODIFIERS] | mouse-move X Y [MODIFIERS] | drag X1 Y1 X2 Y2
  type TEXT | resize W H | screenshot FILE | print-url | print-title
  print-scroll | print-link X Y | print-error
  record-frames on|off: after each command, print the pictures the window
  would show while the scripts run (see RECORD-FRAMES)
  live-animations on|off: show the animations moving, as a window does
and, for pages with scripts:
  click-on SELECTOR | dblclick-on SELECTOR | hover-on SELECTOR | focus-on SELECTOR
  eval JS | wait MS | print-text SELECTOR | print-value SELECTOR
  print-count SELECTOR | print-html SELECTOR | print-errors | dump-dom
the tabs (the commands act on the tab that is shown):
  print-tabs | switch-tab N (from 1) | close-tab
Returns the first tab."
  (let ((start-tab (make-browser :width width :height height :scripting scripting))
        (frames nil)
        (step 0)
        (printed 0))                    ; the downloads printed
    (browser-navigate start-tab url)
    (browser-run-loop start-tab :max-ms 8000)
    (setf printed (print-new-downloads start-tab printed))
    (dolist (command commands)
      (incf step)
      (let* ((browser (active-tab start-tab))
             (page-before (browser-page browser))
             (space (position #\Space command))
             (name (if space (subseq command 0 space) command))
             (rest (if space (strip-ascii-whitespace (subseq command space)) ""))
             (numbers (mapcar (lambda (s) (parse-integer s :junk-allowed t))
                              (split-ascii-whitespace rest))))
        (cond
          ((string= name "click")
           (browser-event browser (list :mouse-down (first numbers) (second numbers) 1 1))
           (browser-event browser (list :mouse-up (first numbers) (second numbers) 1)))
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
                    (browser-event browser (list* :mouse-down x y button count mods)))
                   ((string= name "mouse-up")
                    (browser-event browser (list* :mouse-up x y button mods)))
                   (t (browser-event browser (list* :mouse-move x y mods))
                      (apply-pending-hover browser)
                      (browser-settle browser)))))
          ((string= name "drag")
           ;; drag X1 Y1 X2 Y2: press at the first point, move to the second
           ;; in steps, release there
           (destructuring-bind (&optional x1 y1 x2 y2) numbers
             (if (and x1 y1 x2 y2)
                 (progn
                   (browser-event browser (list :mouse-move x1 y1))
                   (apply-pending-hover browser)
                   (browser-event browser (list :mouse-down x1 y1 1 1))
                   (loop for i from 1 to 5
                         do (browser-event browser (list :mouse-move
                                                         (round (+ x1 (* (- x2 x1) (/ i 5))))
                                                         (round (+ y1 (* (- y2 y1) (/ i 5))))))
                            (browser-run-loop browser :max-ms 100))
                   (browser-event browser (list :mouse-up x2 y2 1)))
                 (format t "bad command ~A~%" command))))
          ((member name '("click-on" "dblclick-on" "hover-on") :test #'string=)
           (let ((element (or (shown-element browser rest) (selected-element browser rest))))
             (if (and element (clairn.dom:element-box element))
                 (multiple-value-bind (x y) (element-center browser element)
                   (browser-event browser (list :mouse-move x y))
                   (unless (string= name "hover-on")
                     (browser-event browser (list :mouse-down x y 1 1))
                     (browser-event browser (list :mouse-up x y 1)))
                   (when (string= name "dblclick-on")
                     (browser-event browser (list :mouse-down x y 1 2))
                     (browser-event browser (list :mouse-up x y 1))))
                 (format t "no element ~A~%" rest))))
          ((string= name "focus-on")
           (let ((element (selected-element browser rest)))
             (if (and element (browser-window browser))
                 (clairn.script:focus-element (browser-window browser) element)
                 (format t "no element ~A~%" rest))))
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
                         (collapse-ascii-whitespace (clairn.dom:text-content element))
                         "(no element)"))))
          ((string= name "select-option")
           ;; select-option SELECTOR VALUE: choose the option as the user does in the list
           (let* ((space (position #\Space rest :from-end t))
                  (element (and space (selected-element browser (subseq rest 0 space)))))
             (unless (and element (browser-window browser)
                          (clairn.script:choose-select-option
                           (browser-window browser) element (subseq rest (1+ space))))
               (format t "no option ~A~%" rest))))
          ((string= name "print-value")
           (let ((element (selected-element browser rest)))
             (format t "value ~A~%"
                     (if element (clairn.script:control-value element) "(no element)"))))
          ((string= name "print-count")
           (format t "count ~D~%"
                   (let ((page (browser-page browser)))
                     (if page
                         (length (handler-case
                                  (clairn.css:query-selector-all (page-document page) rest) (error () nil)))
                         0))))
          ((string= name "print-html")
           (let ((element (selected-element browser rest)))
             (format t "html ~A~%" (if element (clairn.dom:outer-html element) "(no element)"))))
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
             (clairn.dom:dump-tree (page-document (browser-page browser)))))
          ((string= name "scroll") (browser-event browser (list :wheel 0 (first numbers))))
          ((string= name "hscroll") (browser-event browser (list :wheel (first numbers) 0)))
          ((string= name "key")
           (let* ((parts (split-string rest #\+))
                  ;; ("Ctrl++": the last part is empty)
                  (key (intern (if (string= (lastcar parts) "") "+" (string-upcase (lastcar parts)))
                               :keyword)))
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
           (format t "link ~A~%" (multiple-value-call #'link-at browser
                                   (view-point browser (first numbers) (second numbers)))))
          ((string= name "print-error") (format t "error ~A~%" (browser-error browser)))
          ((string= name "print-tabs")
           ;; tabs N, then a line for each: * for the one shown, its URL
           (let ((tabs (tab-list start-tab)))
             (format t "tabs ~D~%" (length tabs))
             (loop for tab in tabs
                   for i from 1
                   do (format t "tab ~D~A ~A~%" i (if (eq tab browser) " *" "")
                              (browser-url tab)))))
          ((string= name "switch-tab")
           (let ((tab (and (first numbers) (nth (1- (first numbers)) (tab-list start-tab)))))
             (if tab (show-tab tab) (format t "no tab ~A~%" rest))))
          ((string= name "close-tab") (close-tab browser))
          ((string= name "record-frames") (setf frames (string= rest "on")))
          ((string= name "live-animations")
           ;; on: the animations are shown moving, as in a window (else as they end)
           (setf (browser-live-animations browser) (string= rest "on"))
           (let ((page (browser-page browser)))
             (when (and page (page-engine page))
               (setf (clairn.css:engine-animations-live (page-engine page))
                     (browser-live-animations browser))
               (setf (page-style-dirty page) t))))
          (t (format t "unknown command ~A~%" command)))
        (when (and frames
                   (member name '("click" "click-on" "dblclick-on" "hover-on" "scroll" "hscroll"
                                  "key" "back" "forward" "type")
                           :test #'string=))
          (record-frames browser step))
        ;; (then until the scripts are idle, as long as for the first page
        ;; when the command loaded another: the next command sees the page
        ;; when it is built, as the frames did not wait for what is in flight)
        (browser-run-loop (active-tab start-tab)
                          :max-ms (if (eq page-before (browser-page (active-tab start-tab)))
                                      3000
                                      8000))
        (when (eq browser (active-tab start-tab))
          (setf printed (print-new-downloads browser printed)))))
    start-tab))

(defun print-new-downloads (browser printed)
  "Print the paths of the files BROWSER saved after the first PRINTED; how many it saved."
  (let ((downloads (browser-downloads browser)))
    (dolist (path (reverse (subseq downloads 0 (- (length downloads) printed))))
      (format t "downloaded ~A~%" path))
    (length downloads)))
