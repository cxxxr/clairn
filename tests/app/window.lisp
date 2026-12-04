;;;; Tests of the application: the tabs, the toolbar and its shortcuts, the
;;;; zoom of each site, the downloads, and the `open` command with a script.
;;;; The helpers of the tests of the core (tests/browser/window.lisp) make
;;;; the pages; here a browser is the browsing context of a tab.

(defpackage :clairn-tests/app/window
  (:use :cl :clairn.test)
  (:import-from :clairn-app/tabs #:make-window-tabs #:tab-browser #:tab-downloads #:tab-set
                                #:tab-set-current #:tab-set-tabs)
  (:import-from :clairn-app/window #:window-event)
  (:import-from :clairn-tests/browser/window #:*png-20x20* #:browser-js #:drawn-image-widths
                                            #:request-header #:requests-for #:svg-rect-url
                                            #:test-data-url #:window-pixel #:with-fake-sites)
  (:import-from :clairn-app/downloads)
  (:import-from :clairn-app/script)
  (:import-from :clairn-app/toolbar)
  (:import-from :clairn-app/zoom)
  (:import-from :clairn-tests/browser/svg-image)
  (:import-from :clairn/browser)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/css)
  (:import-from :clairn/net)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/url)
  (:import-from :clairn/util))

(in-package :clairn-tests/app/window)

(defvar *test-sets* '()
  "The tabs of the windows the tests opened (to find the tab of a browser).")

(defun make-test-tab ()
  "The browser of the tab of a new window, 800 x 600, with scripts."
  (let ((set (make-window-tabs :width 800 :height 600 :scripting t)))
    (push set *test-sets*)
    (tab-browser (tab-set-current set))))

(defun tab-of (browser)
  (dolist (set *test-sets*)
    (let ((tab (find browser (tab-set-tabs set) :key #'tab-browser)))
      (when tab (return tab)))))

(defun active-tab (browser)
  "The browser of the tab that is shown in the window of BROWSER."
  (tab-browser (tab-set-current (tab-set (tab-of browser)))))

(defun tab-list (browser)
  "The browsers of the tabs of the window of BROWSER."
  (mapcar #'tab-browser (tab-set-tabs (tab-set (tab-of browser)))))

(defun browser-downloads (browser)
  (tab-downloads (tab-of browser)))

(defun tab-strip-geometry (browser)
  (clairn-app/toolbar::tab-strip-geometry (tab-set (tab-of browser))
                                          (clairn.browser:browser-width browser)))

(defun app-event (browser event)
  "EVENT in the window of BROWSER (CLAIRN-APP/WINDOW:WINDOW-EVENT)."
  (window-event (tab-set (tab-of browser)) event))

(defun open-test-browser (html)
  (let ((browser (make-test-tab))
        (clairn.script:*console-to-stderr* nil))
    (clairn.browser:browser-navigate browser (test-data-url html))
    (is-equal nil (clairn.browser::browser-error browser))
    (clairn.browser::browser-run-loop browser)
    browser))

(defun press-key (browser name &key ctrl alt shift)
  (app-event browser (list :key name ctrl alt shift))
  (clairn.browser::browser-run-loop browser))

(defun script-output (url commands)
  (let ((clairn.script:*console-to-stderr* nil))
    (clairn.util:split-string
     (with-output-to-string (*standard-output*)
       (clairn-app/script:run-browser-script url commands :width 800 :height 600))
     #\Newline)))

#-(and clysm (not clysm-native))
(deftest record-frames-prints-what-the-window-shows
  ;; scripts/explore.py reads these lines: a box with position: sticky is
  ;; at the top of the page area after a scroll, in every picture
  (let* ((clairn.script:*console-to-stderr* nil)
         (output (with-output-to-string (*standard-output*)
                   (clairn-app/script:run-browser-script
                    "data:text/html,<body style='margin:0'><div style='height:3000px'><nav id=side style='position:sticky;top:0;height:50px'>side</nav><p id=mark></p></div><script>addEventListener('scroll', () => { mark.textContent = 'y' + scrollY })</script>"
                    '("record-frames on" "scroll 500")
                    :width 800 :height 600)))
         (frames (remove-if-not (lambda (line) (clairn.util:string-prefix-p "frame 2 " line))
                                (clairn.util:split-string output #\Newline))))
    (is (plusp (length frames)))
    (dolist (frame frames)
      (is (search "\"nav#side\",0,0,800,50]" frame)))))

#-(and clysm (not clysm-native))
(deftest record-frames-names-an-element-the-same-in-each-picture
  ;; an element inserted before a box does not take the box's index
  ;; (scripts/explore.py matches the boxes of the pictures by it: the
  ;; footer of a page that scripts build was taken for the header)
  (let* ((lines (script-output
                 "data:text/html,<body style='margin:0'><div id=w><p class=x style='margin:0;height:20px'>b</p></div><button id=b>go</button><script>b.onclick = () => setTimeout(() => w.insertAdjacentHTML('afterbegin', '<p class=x style=margin:0;height:20px>a</p>'), 100)</script>"
                 '("record-frames on" "click-on #b")))
         (frames (remove-if-not (lambda (line) (clairn.util:string-prefix-p "frame 2 " line))
                                lines))
         (first-frame (first frames))
         (start (search ",\"p.x\",0,0,800,20]" first-frame))
         (index (subseq first-frame (1+ (position #\[ first-frame :end start :from-end t)) start)))
    (is (< 1 (length frames)))
    ;; the first p.x is pushed down by the new one, and keeps its index
    (is (search (format nil "[~A,\"p.x\",0,20,800,20]" index) (car (last frames))))))

#-(and clysm (not clysm-native))
(deftest record-frames-lets-the-scripts-finish-before-the-next-command
  ;; the pictures are taken for a while; then the page runs until its
  ;; scripts are idle, so that the next command sees the page they built
  (let ((lines (script-output
                "data:text/html,<button id=b>go</button><script>b.onclick = () => setTimeout(() => { document.title = 'done' }, 1700)</script>"
                '("record-frames on" "click-on #b" "print-title"))))
    (is (member "title done" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest downloads-are-saved-and-the-page-stays
  ;; as Chrome: a link with the download attribute, and a response that
  ;; cannot be shown, save the file in the downloads directory; the page
  ;; and the history stay (the page was left for the file shown as text)
  (let* ((dir (format nil "~A/clairn-downloads-~D/"
                      (or (clairn.platform:getenv "TMPDIR") "/tmp") (random 1000000000)))
         (clairn-app/downloads:*downloads-directory* dir)
         (browser (open-test-browser
                   "<a id=d href='data:application/zip;base64,UEsDBA==' download='f.zip'>d</a><a id=z href='data:application/octet-stream,PK'>z</a><a id=t href='data:text/plain,abc' download>t</a>")))
    (unwind-protect
         (progn
           (flet ((click (id)
                    (browser-js browser (format nil "document.getElementById('~A').click(); 1" id))
                    (clairn.browser::browser-run-loop browser)))
             (click "d")
             (click "z")
             (click "t")
             (click "d"))
           (is-equal "3 1" (browser-js browser "document.links.length + ' ' + history.length"))
           (is-equal (mapcar (lambda (name) (clairn.util:concat dir name))
                             '("f.zip" "download" "download.txt" "f (1).zip"))
                     (reverse (browser-downloads browser)))
           (is-equal '(80 75 3 4)
                     (coerce (clairn.platform:read-file-octets (clairn.util:concat dir "f.zip")) 'list)))
      (dolist (path (browser-downloads browser))
        (handler-case (delete-file path) (error () nil)))
      #+sbcl (handler-case (sb-ext:delete-directory dir) (error () nil)))))

#-(and clysm (not clysm-native))
(deftest frames-show-and-download-responses-as-chrome
  ;; as Chrome: a frame shows text in a <pre> (its tags were parsed as
  ;; HTML) and an image in the image document of a frame (at the top left,
  ;; on no background); a file is saved, and the frame stays about:blank
  ;; without a load event (it was an empty document that fired load), named with the
  ;; extension of its type; a link with the download attribute in a frame saves the file and the
  ;; frame keeps its document (the frame navigated to it)
  (let* ((dir (format nil "~A/clairn-downloads-~D/"
                      (or (clairn.platform:getenv "TMPDIR") "/tmp") (random 1000000000)))
         (clairn-app/downloads:*downloads-directory* dir)
         (browser (open-test-browser
                   (format nil "<script>var log = []</script><iframe id=t src='data:text/plain,a <b>b</b>' onload=\"log.push('t')\"></iframe><iframe id=i src='~A' onload=\"log.push('i')\"></iframe><iframe id=z src='data:application/zip;base64,UEsDBA==' onload=\"log.push('z')\"></iframe><iframe id=f srcdoc=\"<a id=d href='data:text/plain,abc' download=d.txt>d</a>\" onload=\"log.push('f')\"></iframe>"
                           *png-20x20*))))
    (unwind-protect
         (flet ((frame (id expression)
                  (browser-js browser (format nil "(function (d) { return ~A })(document.getElementById('~A').contentDocument)"
                                              expression id)))
                ;; (a frame of a data: URL is of another origin: its own script)
                (inside (id expression)
                  (clairn-tests/browser/window::frame-js
                   browser id (format nil "(function (d) { return ~A })(document)" expression))))
           (clairn.browser::browser-run-loop browser)
           (is-equal "f,i,t" (browser-js browser "log.slice().sort().join()"))
           (is-equal "<pre style=\"word-wrap: break-word; white-space: pre-wrap;\">a &lt;b&gt;b&lt;/b&gt;</pre> 0"
                     (inside "t" "d.body.innerHTML + ' ' + d.getElementsByTagName('b').length"))
           (is-equal "display: block;-webkit-user-select: none; 20 0 0"
                     (inside "i" "d.images[0].getAttribute('style') + ' ' + d.images[0].naturalWidth + ' ' + d.images[0].getBoundingClientRect().left + ' ' + d.images[0].getBoundingClientRect().top"))
           (is-equal "about:blank" (frame "z" "d.URL"))
           (is-equal (list (clairn.util:concat dir "download.zip"))
                     (browser-downloads browser))
           (frame "f" "d.getElementById('d').click()")
           (clairn.browser::browser-run-loop browser)
           (is-equal "about:srcdoc 1 f,i,t 1"
                     (frame "f" "d.URL + ' ' + d.links.length + ' ' + log.slice().sort().join() + ' ' + history.length"))
           (is-equal (clairn.util:concat dir "d.txt")
                     (first (browser-downloads browser)))
           (is-equal '(97 98 99)
                     (coerce (clairn.platform:read-file-octets (clairn.util:concat dir "d.txt")) 'list)))
      (dolist (path (browser-downloads browser))
        (handler-case (delete-file path) (error () nil)))
      #+sbcl (handler-case (sb-ext:delete-directory dir) (error () nil)))))

(defmacro with-fresh-zooms (&body body)
  `(let ((clairn-app/zoom:*host-zooms* (make-hash-table :test 'equal))
         (clairn.css:*device-pixel-ratio* 1d0))
     ,@body))

#-(and clysm (not clysm-native))
(deftest ctrl-plus-zooms-the-page-as-chrome
  ;; as Chrome: each Ctrl+plus goes to the next zoom (110 %, 125 %), the
  ;; viewport in CSS px shrinks, devicePixelRatio and the media queries
  ;; follow; Ctrl+minus goes back, Ctrl+0 resets
  (with-fresh-zooms
    (let ((browser (open-test-browser
                    "<style>p{color:red} @media (min-resolution:1.2dppx){p{color:blue}}
                     @media (max-width:700px){#w{color:green}}</style>
                     <body style='margin:0'><p id=p>a</p><p id=w>b</p>
                     <div style='height:5000px'></div>")))
      (flet ((state ()
               (browser-js browser "[innerWidth, innerHeight, devicePixelRatio,
                 getComputedStyle(p).color, getComputedStyle(w).color,
                 matchMedia('(min-resolution: 1.2dppx)').matches].join(' ')")))
        (is-equal "800 564 1 rgb(255, 0, 0) rgb(255, 0, 0) false" (state))
        (press-key browser :+ :ctrl t)
        (is-equal "727 513 1.1 rgb(255, 0, 0) rgb(255, 0, 0) false" (state))
        (press-key browser := :ctrl t)
        (is-equal "640 451 1.25 rgb(0, 0, 255) rgb(0, 128, 0) true" (state))
        ;; screen is in CSS px too (#159)
        (is-equal "1024 640 1024 640"
                  (browser-js browser "[screen.width, screen.height, screen.availWidth,
                                        screen.availHeight].join(' ')"))
        (press-key browser :- :ctrl t)
        (is-equal "727 513 1.1 rgb(255, 0, 0) rgb(255, 0, 0) false" (state))
        (is-equal "1164 727" (browser-js browser "[screen.width, screen.height].join(' ')"))
        (press-key browser :|0| :ctrl t)
        (is-equal "1280 800" (browser-js browser "[screen.width, screen.height].join(' ')"))
        (is-equal "800 564 1 rgb(255, 0, 0) rgb(255, 0, 0) false" (state))
        (press-key browser :- :ctrl t)
        (is-equal "889 627 0.9" (browser-js browser
                                            "[innerWidth, innerHeight, devicePixelRatio].join(' ')"))
        (press-key browser :|0| :ctrl t)))))

#-(and clysm (not clysm-native))
(deftest backspace-and-the-mouse-buttons-go-back-and-forward
  ;; the shortcuts of the application: Backspace (that the page did not
  ;; take) goes back, Shift+Backspace forward; the "back" and "forward"
  ;; buttons of the mouse (4 and 5) too
  (let ((browser (open-test-browser "<p>one")))
    (flet ((text () (browser-js browser "document.body.textContent")))
      (clairn.browser:browser-navigate browser (test-data-url "<p>two"))
      (clairn.browser::browser-run-loop browser)
      (is-equal "two" (text))
      (press-key browser :backspace)
      (is-equal "one" (text))
      (press-key browser :backspace :shift t)
      (is-equal "two" (text))
      (app-event browser '(:mouse-down 100 100 4))
      (clairn.browser::browser-run-loop browser)
      (is-equal "one" (text))
      (app-event browser '(:mouse-down 100 100 5))
      (clairn.browser::browser-run-loop browser)
      (is-equal "two" (text)))))

#-(and clysm (not clysm-native))
(deftest a-page-that-takes-ctrl-plus-is-not-zoomed
  (with-fresh-zooms
    (let ((browser (open-test-browser
                    "<script>addEventListener('keydown', e => e.preventDefault())</script>")))
      (press-key browser :+ :ctrl t)
      (is-equal "1" (browser-js browser "devicePixelRatio")))))

#-(and clysm (not clysm-native))
(deftest the-zoom-is-kept-for-the-host-and-resize-fires
  ;; the zoom stays with the host (here the "" of data: URLs) for the next
  ;; page; the page gets a resize event
  (with-fresh-zooms
    (let ((browser (open-test-browser
                    "<script>var n = 0; addEventListener('resize', () => n++)</script>")))
      (press-key browser :+ :ctrl t)
      (is-equal "1" (browser-js browser "n"))
      (clairn.browser:browser-navigate browser (test-data-url "<p>next"))
      (clairn.browser::browser-run-loop browser)
      (is-equal "1.1" (browser-js browser "devicePixelRatio"))
      (press-key browser :|0| :ctrl t)
      (is-equal 0 (hash-table-count clairn-app/zoom:*host-zooms*)))))

#-(and clysm (not clysm-native))
(deftest clicks-and-drawing-follow-the-zoom
  ;; at 200 % the box at 100,100 (CSS px) is drawn at 200,200 of the page
  ;; area, and a click there hits it
  (with-fresh-zooms
    (let ((browser (open-test-browser
                    "<body style='margin:0'><div id=d style='position:absolute;left:100px;
                     top:100px;width:50px;height:50px;background:#00f'
                     onclick='this.textContent=1'></div>")))
      (dotimes (i 5) (press-key browser :+ :ctrl t))
      (is-equal "2" (browser-js browser "devicePixelRatio"))
      (is-equal #x0000ff (window-pixel browser 250 250))
      (is-equal #xffffff (window-pixel browser 150 150))
      (dolist (type '(:mouse-move :mouse-down :mouse-up))
        (app-event browser (list type 250 (+ 36 250) 1)))
      (clairn.browser::browser-run-loop browser)
      (is-equal "1" (browser-js browser "d.textContent"))
      (press-key browser :|0| :ctrl t))))

#-(and clysm (not clysm-native))
(deftest zoomed-pages-choose-images-by-device-pixel-ratio
  ;; at 200 % (#157): the 2x candidate of srcset is loaded (load fires
  ;; again) and is its natural size over 2; image-set() too
  (with-fresh-zooms
    (let ((browser (open-test-browser
                    (format nil "<body style='margin:0'><img id=i onload='n++' srcset='~A 1x, ~A 2x'
                                 style='display:block'>
                                 <div style='width:300px;height:100px;background:no-repeat
                                  image-set(\"~A\" 1x, \"~A\" 2x)'></div>
                                 <script>var n = 0</script>"
                            (svg-rect-url "red" 100 50) (svg-rect-url "blue" 200 100)
                            (svg-rect-url "red" 100 50) (svg-rect-url "lime" 200 100)))))
      (flet ((state () (browser-js browser "[n, i.naturalWidth, i.naturalHeight, i.width,
                                              /blue/.test(i.currentSrc)].join(' ')")))
        (is-equal "1 100 50 100 false" (state))
        (dotimes (k 5) (press-key browser :+ :ctrl t))
        (clairn.browser::browser-run-loop browser)
        (is-equal "2" (browser-js browser "devicePixelRatio"))
        (is-equal "2 100 50 100 true" (state))
        ;; the image fills 200 x 100 window px; the background (lime) too
        (is-equal #x0000ff (window-pixel browser 190 90))
        (is-equal #xffffff (window-pixel browser 210 90))
        (is-equal #x00ff00 (window-pixel browser 190 (+ 100 90)))
        (is-equal #xffffff (window-pixel browser 210 (+ 100 90)))
        (press-key browser :|0| :ctrl t)))))

#-(and clysm (not clysm-native))
(deftest zoomed-out-pages-keep-the-loaded-srcset-candidate
  ;; as Chrome (#179): back at 100 %, the 2x candidate that is loaded is
  ;; kept (it is not loaded again, and currentSrc stays)
  (with-fresh-zooms
    (let ((browser (open-test-browser
                    (format nil "<body style='margin:0'><img id=i onload='n++' srcset='~A 1x, ~A 2x'>
                                 <script>var n = 0</script>"
                            (svg-rect-url "maroon" 100 50) (svg-rect-url "navy" 200 100)))))
      (flet ((state () (browser-js browser "[n, i.naturalWidth, i.width,
                                              /navy/.test(i.currentSrc)].join(' ')")))
        (is-equal "1 100 100 false" (state))
        (dotimes (k 5) (press-key browser :+ :ctrl t))
        (clairn.browser::browser-run-loop browser)
        (is-equal "2 100 100 true" (state))
        (press-key browser :|0| :ctrl t)
        (clairn.browser::browser-run-loop browser)
        (is-equal "1" (browser-js browser "devicePixelRatio"))
        (is-equal "2 100 100 true" (state))
        ;; the image is drawn at its 100 x 50 px
        (is-equal #x000080 (window-pixel browser 95 45))
        (is-equal #xffffff (window-pixel browser 105 45))))))

#-(and clysm (not clysm-native))
(deftest zoomed-pages-rasterize-svg-at-the-zoomed-size
  ;; at 200 % (#158): inline SVG, an SVG file in an img, a background and
  ;; a mask are rasterized at 80 window px for their 40 px, as Chrome
  (with-fresh-zooms
    (let ((browser (open-test-browser
                    (format nil "<body style='margin:0'><div style='display:flex'>
                                 <svg width=40 height=40><rect width=40 height=40 fill=red /></svg>
                                 <img src='~A'>
                                 <div style='width:40px;height:40px;background:url(\"~A\")'></div>
                                 <div style='width:40px;height:40px;background:green;
                                  mask-image:url(\"~A\")'></div></div>"
                            (svg-rect-url "blue" 40 40) (svg-rect-url "lime" 40 40)
                            (svg-rect-url "black" 40 40)))))
      (clairn.browser:browser-draw browser (clairn.platform:make-canvas 800 600))
      (is-equal '(40) (drawn-image-widths browser))
      (dotimes (k 5) (press-key browser :+ :ctrl t))
      (clairn.browser:browser-draw browser (clairn.platform:make-canvas 800 600))
      (is-equal '(80) (drawn-image-widths browser))
      (is-equal #xff0000 (window-pixel browser 79 79))
      (is-equal #x0000ff (window-pixel browser 159 79))
      (press-key browser :|0| :ctrl t))))

(defun tab-urls (browser)
  "The URLs of the tabs of BROWSER, the shown one marked with a \"*\"."
  (let ((shown (active-tab browser)))
    (mapcar (lambda (tab)
              (format nil "~A~:[~;*~]"
                      (let ((url (clairn.browser:browser-url tab)))
                        (if (stringp url) url (clairn.url:url-string url)))
                      (eq tab shown)))
            (tab-list browser))))

(defun mouse-click (browser selector &key (button 1) ctrl shift)
  (let* ((tab (active-tab browser))
         (element (clairn/browser/window::shown-element tab selector)))
    (multiple-value-bind (x y) (clairn/browser/window::element-center tab element)
      (app-event browser (list :mouse-move x y))
      (app-event browser (list :mouse-down x y button 1 ctrl shift nil nil))
      (app-event browser (list :mouse-up x y button ctrl shift nil nil)))
    (clairn.browser::browser-run-loop browser)))

#-(and clysm (not clysm-native))
(deftest a-blank-link-opens-a-new-tab
  ;; target=_blank opens the page in a new tab in front, after the tab of
  ;; the link, which stays; it has no opener (as Chrome: _blank is
  ;; noopener) unless rel=opener; a named target opens a tab once and
  ;; then navigates that one
  (let ((lines (script-output
                (test-data-url "<title>One</title><a id=a href=\"data:text/html,<script>document.title=String(window.opener)</script>\" target=_blank>a</a><a id=b href=\"data:text/html,<script>document.title=String(window.opener===null)</script>\" target=_blank rel=opener>b</a><a id=c href=\"data:text/html,<title>C</title>\" target=other>c</a><a id=d href=\"data:text/html,<title>D</title>\" target=other>d</a>")
                '("click-on #a" "print-title" "print-tabs"
                  "switch-tab 1" "print-title" "click-on #b" "print-title"
                  "switch-tab 1" "click-on #c" "print-title" "switch-tab 1" "click-on #d"
                  "print-title" "print-tabs" "close-tab" "print-tabs"))))
    (is-equal '("title null" "tabs 2" "title One" "title false" "title C" "title D" "tabs 4" "tabs 3")
              (remove-if-not (lambda (line)
                               (or (clairn.util:string-prefix-p "title " line)
                                   (clairn.util:string-prefix-p "tabs " line)))
                             lines))
    ;; closing the tab that #c opened goes back to the tab that opened it
    (is (member "tab 1 *" lines :test (lambda (a b) (clairn.util:string-prefix-p a b))))))

#-(and clysm (not clysm-native))
(deftest window-open-from-a-click-opens-a-tab-with-an-opener
  ;; window.open in a click: a tab whose opener is the page; its document
  ;; may be written to (about:blank, same origin); window.close() closes
  ;; it and shows the opener again; with no click, the popup blocker
  ;; gives null
  (let ((browser (open-test-browser
                  "<button id=b onclick=\"w = window.open('about:blank', 'pop'); w.document.title = 'Pop'; r = String(w.opener === window)\">open</button><script>blocked = String(window.open('about:blank'))</script>")))
    (is-equal "null" (browser-js browser "blocked"))
    (is-equal 1 (length (tab-urls browser)))
    (mouse-click browser "#b")
    (is-equal '("about:blank*") (rest (tab-urls browser)))
    (is-equal "Pop" (browser-js (active-tab browser) "document.title"))
    (is-equal "pop true" (browser-js (active-tab browser) "window.name + ' ' + String(opener.w === window)"))
    (is-equal "true" (browser-js browser "r"))
    (browser-js browser "w.close()")
    (clairn.browser::browser-run-loop browser)
    (is-equal 1 (length (tab-urls browser)))
    (is (eq browser (active-tab browser)))
    (is-equal "true" (browser-js browser "String(w.closed)"))))

#-(and clysm (not clysm-native))
(deftest a-link-clicked-with-ctrl-or-the-middle-button-is-not-followed
  ;; as Chrome: the page stays (the link opens in a new tab); a click
  ;; follows it (tests/browser/window.lisp: other-buttons-and-modifier-keys)
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><a id=a href='%23x' style='display:block;height:50px'>link</a><div id=d style='height:50px'>div</div>"
                '("mouse-down 10 60 middle" "mouse-up 10 60 middle" "eval location.hash || 'none'"
                  "mouse-down 10 60 ctrl" "mouse-up 10 60 ctrl" "eval location.hash || 'none'"
                  "click 10 60" "eval location.hash"))))
    (is-equal '("none" "none" "#x") (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest ctrl-or-middle-click-opens-a-link-in-a-background-tab
  ;; Ctrl+click and a middle click open the link in a tab behind (the
  ;; page stays); Shift+click opens it in front; a base target applies
  ;; to links without one
  (let ((browser (open-test-browser
                  "<a id=a href='data:text/html,A'>a</a> <a id=b href='data:text/html,B'>b</a> <a id=c href='data:text/html,C'>c</a>")))
    (mouse-click browser "#a" :ctrl t)
    (mouse-click browser "#b" :button 2)
    (is-equal 3 (length (tab-urls browser)))
    (is (eq browser (active-tab browser)))
    ;; a tab opened from a tab goes after those it opened before
    (is-equal '("data:text/html,A" "data:text/html,B") (rest (tab-urls browser)))
    (mouse-click browser "#c" :shift t)
    (is-equal "data:text/html,C*" (car (last (tab-urls browser))))
    ;; the tabs are drawn at the right of the toolbar; a click on one shows it
    (let ((tab (active-tab browser)))
      (is (integerp (window-pixel tab 0 0)))
      (let ((x (+ 10 (second (first (tab-strip-geometry tab))))))
        (app-event tab (list :mouse-down x 18 1))
        (app-event tab (list :mouse-up x 18 1))))
    (is (eq browser (active-tab browser))))
  (let ((browser (open-test-browser
                  "<base target=_blank><a id=a href='data:text/html,A'>a</a> <a id=s href='data:text/html,S' target=_self>s</a>")))
    (mouse-click browser "#a")
    (is-equal 2 (length (tab-urls browser)))
    (app-event browser '(:key :tab t nil nil))
    (clairn.browser::browser-run-loop browser)
    (is (eq browser (active-tab browser)))
    (mouse-click browser "#s")
    (is-equal '("data:text/html,S*" "data:text/html,A") (tab-urls browser))))

#-(and clysm (not clysm-native))
(deftest a-form-with-a-target-is-sent-in-a-new-tab
  (let ((browser (open-test-browser
                  "<form id=f action='data:text/html,sent' target=_blank><button id=go>go</button></form>")))
    (mouse-click browser "#go")
    (is-equal 2 (length (tab-urls browser)))
    (is (search "data:text/html,sent" (second (tab-urls browser))))))

#-(and clysm (not clysm-native))
(deftest requests-of-a-frame-are-of-the-top-level-site
  ;; SameSite: the requests of a frame of another site are cross-site (the
  ;; site for cookies is the top-level document's), those of a frame of the
  ;; same site are not; a download link in a frame sends the frame's URL as
  ;; the Referer (#128)
  (let* ((dir (format nil "~A/clairn-downloads-~D/"
                      (or (clairn.platform:getenv "TMPDIR") "/tmp") (random 1000000000)))
         (clairn-app/downloads:*downloads-directory* dir))
    (with-fake-sites (log '(("https://a.test/top.html" "text/html"
                             "<script>var n = 0</script><iframe id=x src='https://b.test/f.html'></iframe><iframe id=y src='https://www.a.test/g.html'></iframe>")
                            ("https://b.test/f.html" "text/html"
                             "<img src='https://b.test/i.png'><script>fetch('https://b.test/api')</script>")
                            ("https://www.a.test/g.html" "text/html"
                             "<img src='https://a.test/j.png'><a id=d href='/file.txt' download>d</a>")
                            ("https://www.a.test/file.txt" "text/plain" "abc")))
      (dolist (site '("https://b.test/" "https://a.test/"))
        (clairn.net:store-cookie (clairn.url:parse-url site) "lax=1")
        (clairn.net:store-cookie (clairn.url:parse-url site) "none=1; SameSite=None; Secure"))
      (let ((browser (make-test-tab)))
        (unwind-protect
             (progn
               (clairn.browser:browser-navigate browser "https://a.test/top.html")
               (clairn.browser::browser-run-loop browser)
               (flet ((cookie (url) (request-header (first (requests-for log url)) "Cookie")))
                 (is-equal '("none=1" "none=1" "none=1" "lax=1; none=1")
                           (mapcar #'cookie '("https://b.test/f.html" "https://b.test/i.png"
                                              "https://b.test/api" "https://a.test/j.png"))))
               ;; (the frame is of another origin: its own script)
               (clairn-tests/browser/window::frame-js browser "y" "document.getElementById('d').click()")
               (clairn.browser::browser-run-loop browser)
               (is-equal "https://www.a.test/g.html"
                         (request-header (first (requests-for log "https://www.a.test/file.txt"))
                                         "Referer")))
          (dolist (path (browser-downloads browser))
            (handler-case (delete-file path) (error () nil)))
          #+sbcl (handler-case (sb-ext:delete-directory dir) (error () nil)))))))

#-(and clysm (not clysm-native))
(deftest downloads-are-named-as-chrome
  ;; as Chrome (#128): a name from the URL, the download attribute or
  ;; "download" gets the extension of the type when it has none; one from a
  ;; URL with a query gets it in place of another; the file name of a
  ;; Content-Disposition is kept as it is, also over the download attribute
  (let* ((dir (format nil "~A/clairn-downloads-~D/"
                      (or (clairn.platform:getenv "TMPDIR") "/tmp") (random 1000000000)))
         (clairn-app/downloads:*downloads-directory* dir))
    (flet ((site (path type &optional disposition)
             (list* (clairn.util:concat "https://a.test" path) type "PK"
                    (and disposition (list (cons "content-disposition" disposition))))))
      (with-fake-sites (log (list (list "https://a.test/p.html" "text/html"
                                        "<a id=a href='/zip' download>a</a><a id=b href='/zip' download=foo>b</a><a id=c href='/cd' download=foo>c</a><a id=d href='/zip' download=foo.dat>d</a>")
                                  (site "/zip" "application/zip")
                                  (site "/a.bin" "application/zip")
                                  (site "/a.bin?q=1" "application/zip")
                                  (site "/x.jpg?q=1" "image/jpeg" "attachment")
                                  (site "/dir/" "application/zip")
                                  (site "/octet" "application/octet-stream")
                                  (site "/cd" "application/zip" "attachment; filename=\"bar\"")
                                  (site "/att?q=1" "text/plain" "attachment")))
        (let ((browser (make-test-tab)))
          (unwind-protect
               (progn
                 (dolist (url '("/zip" "/a.bin" "/a.bin?q=1" "/x.jpg?q=1" "/dir/" "/octet" "/cd"
                                "/att?q=1"))
                   (clairn.browser:browser-navigate browser (clairn.util:concat "https://a.test" url))
                   (clairn.browser::browser-run-loop browser))
                 (clairn.browser:browser-navigate browser "https://a.test/p.html")
                 (clairn.browser::browser-run-loop browser)
                 (dolist (id '("a" "b" "c" "d"))
                   (browser-js browser (format nil "document.getElementById('~A').click(); 1" id))
                   (clairn.browser::browser-run-loop browser))
                 (is-equal '("zip.zip" "a.bin" "a.zip" "x.jpg" "download.zip" "octet" "bar" "att.txt"
                             "zip (1).zip" "foo.zip" "bar (1)" "foo.dat")
                           (mapcar (lambda (path) (subseq path (length dir)))
                                   (reverse (browser-downloads browser)))))
            (dolist (path (browser-downloads browser))
              (handler-case (delete-file path) (error () nil)))
            #+sbcl (handler-case (sb-ext:delete-directory dir) (error () nil))))))))

#-(and clysm (not clysm-native))
(deftest svg-images-in-segments-on-zoomed-pages
  ;; at 200 %, the images between the shapes and the clips are scaled too
  (flet ((page-pixel (browser x y)
           (logand #xffffff (window-pixel browser x y))))
    (with-fresh-zooms
      (let ((browser (open-test-browser
                      ;; (the page is a data: URL: a "%" in it is written %25)
                      (format nil "<body style='margin:0'><svg width=200 height=100 style='display:block'>~{~A~^%25~}</svg>"
                              (clairn.util:split-string
                               (format nil "<clipPath id=c><rect width=10 height=10 /></clipPath><rect width=30 height=30 fill='#0000ff' /><image x=10 y=10 width=40 height=20 href=\"~A\" /><rect x=40 y=0 width=20 height=40 fill='#ffff00' /><image width=40 height=20 clip-path='url(#c)' transform='translate(100 50)' href=\"~A\" />"
                                       clairn-tests/browser/svg-image::+square+ clairn-tests/browser/svg-image::+square+)
                               #\%)))))
        (dotimes (k 5) (press-key browser :+ :ctrl t))
        (is-equal #x0000ff (page-pixel browser 10 10))
        (is-equal #xff0000 (page-pixel browser 40 30))
        (is-equal #xffff00 (page-pixel browser 90 30))
        (is-equal #xff0000 (page-pixel browser 210 110))
        (is-equal #xffffff (page-pixel browser 230 110))
        (press-key browser :|0| :ctrl t)))))
