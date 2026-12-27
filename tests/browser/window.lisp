;;;; Tests of the browser window without a window: BROWSER-EVENT and what
;;;; the page shows afterwards.  Pages come from data: URLs (no network).
;;;; Laying out a page needs fonts: on clysm they come from the canvas of
;;;; the Electron shell, which scripts/test-clysm does not have, so the
;;;; tests are for SBCL only.

(defpackage :clairn-tests/browser/window
  (:use :cl :clairn/test)
  (:import-from :clairn/browser)
  (:import-from :clairn/browser/embedder)
  (:import-from :clairn/browser/loader)
  (:import-from :clairn/browser/media)
  (:import-from :clairn/browser/scripting)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/css)
  (:import-from :clairn/css/animation)
  (:import-from :clairn/css/values)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout)
  (:import-from :clairn/layout/box)
  (:import-from :clairn/layout/tree)
  (:import-from :clairn/loop)
  (:import-from :clairn/net)
  (:import-from :clairn/net/fetch)
  (:import-from :clairn/paint)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/script/host)
  (:import-from :clairn/script/worker)
  (:import-from :clairn/url)
  (:import-from :clairn/util)
  (:export #:*png-20x20* #:+view-top+ #:browser-js #:drawn-image-widths #:open-test-browser #:press-key
          #:request-header #:requests-for #:svg-rect-url #:test-data-url #:window-pixel
          #:with-fake-sites)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; stacking.lisp (which imports them from here).
  (:export #:page-pixel))

(in-package :clairn-tests/browser/window)

(defconstant +view-top+ 36
  "Where the page area starts in the window of the tests (as below the
toolbar of the application).")

(defun test-data-url (html)
  ;; (a "#" would start the fragment of the data: URL; a "?" is part of
  ;; the body, as in browsers)
  (format nil "data:text/html,~{~A~^%23~}" (clairn/util:split-string html #\#)))

(defun open-test-browser (html)
  (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t))
        (clairn/script:*console-to-stderr* nil))
    (clairn/browser:browser-navigate browser (test-data-url html))
    (is-equal nil (clairn/browser::browser-error browser))
    (clairn/browser::browser-run-loop browser)
    browser))

(defun open-live-test-browser (html)
  "A browser whose animations run as time passes (as in a window), not
shown as they end."
  (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t))
        (clairn/script:*console-to-stderr* nil))
    (setf (clairn/browser::browser-live-animations browser) t)
    (clairn/browser:browser-navigate browser (test-data-url html))
    (is-equal nil (clairn/browser::browser-error browser))
    (clairn/browser::browser-run-loop browser)
    browser))

(defun window-pixel (browser x y)
  "The color #xRRGGBB that the window draws at X, Y of the page area."
  (let ((canvas (clairn/platform:make-canvas (clairn/browser:browser-width browser)
                                             (clairn/browser:browser-height browser))))
    (clairn/browser:browser-draw browser canvas)
    (aref (clairn/platform:canvas-pixels canvas)
          (+ (* (+ y +view-top+) (clairn/platform:canvas-width canvas))
             x))))

(defun browser-js (browser source)
  (clairn/browser:page-eval (clairn/browser:browser-page browser) source))

(defun frame-js (browser ids source)
  "Run SOURCE in the frame of the iframe of id IDS (or of a list: the
frame of a frame...), as its own script: its document is of another origin
than the page when it is a data: URL."
  (let ((window (clairn/browser::page-window (clairn/browser:browser-page browser))))
    (dolist (id (if (listp ids) ids (list ids)))
      (let ((element (and window
                          (clairn/dom:get-element-by-id (clairn/script:window-document window) id))))
        (setf window (and element (getf (clairn/dom:node-plist element) :content-window)))))
    (if window
        (handler-case (clairn/script:window-eval-string window source)
          (error (e) (format nil "error: ~A" e)))
        "-")))

#-(and clysm (not clysm-native))
(deftest a-data-url-keeps-its-query
  ;; the query of a data: URL is part of the document (it was dropped,
  ;; and with it the rest of the page)
  (let ((browser (open-test-browser
                  "<p id=x>a?b</p><script>var t = 1 ? 'yes' : 'no'</script>")))
    (is-equal "<p id=\"x\">a?b</p>" (browser-js browser "x.outerHTML"))
    (is-equal "yes" (browser-js browser "t"))))

#-(and clysm (not clysm-native))
(deftest sticky-stays-when-scripts-change-the-page-on-scroll
  ;; a scroll listener changes the page, which is laid out again: the
  ;; sticky box stays where it sticks (it did go back to the top)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:3000px'><nav id=side style='position:sticky;top:0;height:50px'>side</nav><p id=mark></p></div><script>addEventListener('scroll', () => { mark.textContent = 'y' + scrollY })</script>")))
    (clairn/browser:browser-event browser '(:wheel 0 500))
    (clairn/browser::browser-run-loop browser)
    (is-equal "y500 side 0"
              (browser-js browser "mark.textContent + ' ' + document.elementFromPoint(10, 10).id + ' ' + side.getBoundingClientRect().top"))))

#-(and clysm (not clysm-native))
(deftest fixed-box-stays-in-the-viewport-after-a-scroll
  ;; a fixed box is drawn at the same place of the viewport whatever the
  ;; scroll: so are its rectangle and what is hit there (they moved with
  ;; the page)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=bar style='position:fixed;top:100px;left:0;width:300px;height:50px'><span id=label>bar</span></div><div style='height:3000px'></div>")))
    (clairn/browser:browser-event browser '(:wheel 0 500))
    (clairn/browser::browser-run-loop browser)
    (is-equal "500 100 100 bar null"
              (browser-js browser "[scrollY, bar.getBoundingClientRect().top, bar.offsetTop, document.elementFromPoint(250, 120).id, String(bar.offsetParent)].join(' ')"))
    ;; a click in the window at the box
    (is-equal "bar"
              (clairn/dom:get-attribute
               (clairn/browser/window::node-at browser 250 (+ +view-top+ 120))
               "id"))))

#-(and clysm (not clysm-native))
(deftest transformed-fixed-box-stays-in-the-viewport-after-a-scroll
  ;; a fixed box with a transform (the "back to the top" link of Yahoo!
  ;; JAPAN: a translated aside of height 0 with an absolutely positioned
  ;; link above it), and one that a transform scales: their rectangles
  ;; and what is hit there, as in Chrome (the point in the scaled box
  ;; hit nothing)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><aside id=a style='position:fixed;left:50%;top:400px;bottom:20px;width:100px;height:0;transform:matrix(1,0,0,1,-360,5)'><a id=l href=#top style='position:absolute;display:block;top:-44px;left:10px;width:40px;height:44px;overflow:hidden'>top</a></aside><div id=s style='position:fixed;top:100px;left:100px;width:100px;height:100px;transform:scale(2)'><div id=sc style='position:absolute;top:10px;left:10px;width:10px;height:10px'></div></div><div style='height:3000px'></div>")))
    (clairn/browser:browser-event browser '(:wheel 0 400))
    (clairn/browser::browser-run-loop browser)
    (is-equal "400 405 361 50 50 70 70 l sc"
              (browser-js browser "[scrollY, a.getBoundingClientRect().top, l.getBoundingClientRect().top, l.getBoundingClientRect().left, s.getBoundingClientRect().top, sc.getBoundingClientRect().top, sc.getBoundingClientRect().left, document.elementFromPoint(65, 380).id, document.elementFromPoint(85, 75).id].join(' ')"))
    (is-equal '("l" "sc")
              (mapcar (lambda (point)
                        (let ((node (clairn/browser/window::node-at
                                     browser (first point)
                                     (+ +view-top+ (second point)))))
                          (unless (or (null node) (clairn/dom:element-p node))
                            (setf node (clairn/dom:node-parent node)))
                          (and node (clairn/dom:get-attribute node "id"))))
                      '((65 380) (85 75))))))

#-(and clysm (not clysm-native))
(deftest fixed-box-in-a-transformed-box-scrolls-with-the-page
  ;; an ancestor with a transform, a filter, contain: paint, will-change:
  ;; transform or a perspective is the containing block of a fixed box:
  ;; the box is placed in it and scrolls with the page (it stayed in the
  ;; viewport).  Its offsetParent is that ancestor, as in Chrome.
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:300px'></div><div id=t style='transform:translateX(0);height:100px'><div id=f style='position:fixed;top:10px;left:20px;width:50px;height:30px;background:red'></div></div><div id=g style='filter:blur(0);height:100px'><div id=gf style='position:fixed;bottom:0;left:0;width:50px;height:30px'></div></div><div id=c style='contain:paint;height:100px'><div id=cf style='position:fixed;top:0;left:0;width:50px;height:30px'></div></div><div id=w style='will-change:transform;height:100px'><div id=wf style='position:fixed;top:0;left:0;width:50px;height:30px'></div></div><div id=p style='perspective:100px;height:100px'><div id=pf style='position:fixed;top:0;left:0;width:50px;height:30px'></div></div><div style='height:3000px'></div>")))
    (clairn/browser:browser-event browser '(:wheel 0 200))
    (clairn/browser::browser-run-loop browser)
    (is-equal "200 110 20 270 300 400 500 f t 10"
              (browser-js browser "[scrollY, f.getBoundingClientRect().top, f.getBoundingClientRect().left, gf.getBoundingClientRect().top, cf.getBoundingClientRect().top, wf.getBoundingClientRect().top, pf.getBoundingClientRect().top, document.elementFromPoint(30, 115).id, f.offsetParent.id, f.offsetTop].join(' ')"))
    ;; a click in the window, and the painting: the red box is where
    ;; the page has it
    (is-equal "f"
              (clairn/dom:get-attribute
               (clairn/browser/window::node-at browser 30 (+ +view-top+ 115))
               "id"))
    (is-equal #xFF0000 (window-pixel browser 30 115))))

#-(and clysm (not clysm-native))
(deftest wheel-gives-the-page-a-wheel-event
  ;; the wheel gives a wheel event at what is under the pointer, which
  ;; bubbles; canceled, nothing scrolls (as Chrome).  A listener of the
  ;; document is passive: it cannot stop the scroll.
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=a style='height:100px'>a</div><div id=b style='height:100px'>b</div><div style='height:3000px'></div><script>log = []; document.body.addEventListener('wheel', e => log.push(e.type + ':' + e.target.id + ':' + e.deltaY + ':' + e.clientY + ':' + e.cancelable)); b.addEventListener('wheel', e => e.preventDefault()); document.addEventListener('wheel', e => e.preventDefault())</script>")))
    (clairn/browser:browser-event browser (list :mouse-move 10 (+ +view-top+ 50)))
    (clairn/browser:browser-event browser '(:wheel 0 100))
    (clairn/browser::browser-run-loop browser)
    (is-equal "wheel:a:100:50:true 100"
              (browser-js browser "log.splice(0).join(' ') + ' ' + scrollY"))
    (browser-js browser "scrollTo(0, 0)")
    (clairn/browser:browser-event browser (list :mouse-move 10 (+ +view-top+ 150)))
    (clairn/browser:browser-event browser '(:wheel 0 100))
    (clairn/browser::browser-run-loop browser)
    (is-equal "wheel:b:100:150:true 0"
              (browser-js browser "log.splice(0).join(' ') + ' ' + scrollY"))))

#-(and clysm (not clysm-native))
(deftest fixed-box-in-a-scroll-container-stays-in-the-viewport
  ;; a fixed box inside a scroll container (and in a positioned box in
  ;; it): the container neither scrolls nor clips it.  It moved up with
  ;; the content of the container and was clipped away.
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:100px'></div><div id=s style='overflow:auto;height:200px;width:300px'><div style='height:50px'></div><div id=f style='position:fixed;top:400px;left:400px;width:50px;height:30px;background:red'><div id=fa style='position:absolute;top:5px;left:5px;width:10px;height:10px'></div></div><div id=r style='position:relative'><div id=rf style='position:fixed;top:450px;left:500px;width:50px;height:30px;background:blue'></div></div><div style='height:2000px'></div></div><div style='height:3000px'></div>")))
    ;; the wheel over the container scrolls it, then the page
    (clairn/browser:browser-event browser (list :mouse-move 100 (+ +view-top+ 150)))
    (clairn/browser:browser-event browser '(:wheel 0 100))
    (clairn/browser:browser-event browser (list :mouse-move 700 (+ +view-top+ 550)))
    (clairn/browser:browser-event browser '(:wheel 0 150))
    (clairn/browser::browser-run-loop browser)
    (is-equal "150 400 405 450 f rf 400 3300"
              (browser-js browser "[scrollY, f.getBoundingClientRect().top, fa.getBoundingClientRect().top, rf.getBoundingClientRect().top, document.elementFromPoint(420, 420).id, document.elementFromPoint(510, 460).id, f.offsetTop, document.documentElement.scrollHeight].join(' ')"))
    (is-equal "f"
              (clairn/dom:get-attribute
               (clairn/browser/window::node-at browser 440 (+ +view-top+ 420))
               "id"))
    (is-equal '(#xFF0000 #x0000FF)
              (list (window-pixel browser 440 420) (window-pixel browser 540 470)))))

#-(and clysm (not clysm-native))
(deftest absolute-box-outside-a-scroll-container-does-not-scroll
  ;; an absolute box in a scroll container whose containing block is
  ;; outside it: the container neither scrolls nor clips it (as it is
  ;; drawn).  Its rectangle and offsetTop moved with the content.  A box
  ;; whose containing block is inside the container scrolls.
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=cb style='position:relative'><div id=s style='overflow:auto;height:100px;width:200px;margin-top:20px'><div style='height:30px'></div><div id=a style='position:absolute;top:10px;left:300px;width:50px;height:20px;background:red'><div id=c style='height:10px'></div></div><div id=r style='position:relative;height:80px'><div id=b style='position:absolute;top:5px;left:5px;width:20px;height:20px;background:blue'></div></div><div style='height:100px'></div></div></div><script>s.scrollTop = 40</script>")))
    (is-equal "30 300 30 15 c b 10 0 5 30"
              (browser-js browser "[a.getBoundingClientRect().top, a.getBoundingClientRect().left, c.getBoundingClientRect().top, b.getBoundingClientRect().top, document.elementFromPoint(320, 35).id, document.elementFromPoint(10, 20).id, a.offsetTop, c.offsetTop, b.offsetTop, r.offsetTop].join(' ')"))
    (is-equal '(#xFF0000 #x0000FF)
              (list (window-pixel browser 320 45) (window-pixel browser 10 20)))))

#-(and clysm (not clysm-native))
(deftest offsets-leave-out-transforms
  ;; offsetLeft, offsetTop, offsetWidth and offsetHeight are where the
  ;; layout puts the box: without its transform and its ancestors' (as in
  ;; Chrome).  They had the translation of the transform in them.
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0}</style><div id=a style='width:100px;height:50px;transform:translateX(10px)'>x</div><div id=p style='position:relative;margin-left:50px;width:200px;height:100px;transform:translate(5px,7px) rotate(30deg)'><div id=b style='margin-left:20px;width:100px;height:50px;transform:translate(3px,4px) scale(2)'></div></div>")))
    (is-equal "0 10 50 50 200 20 0 100 50 p"
              (browser-js browser "[a.offsetLeft, a.getBoundingClientRect().left, p.offsetLeft, p.offsetTop, p.offsetWidth, b.offsetLeft, b.offsetTop, b.offsetWidth, b.offsetHeight, b.offsetParent.id].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest computed-transform-is-matrix3d-in-three-dimensions
  ;; getComputedStyle's transform: the transform property alone (not
  ;; translate, rotate, scale nor transform-origin), matrix3d() when it
  ;; leaves the plane, with 6 significant digits (as in Chrome)
  (let ((browser (open-test-browser
                  "<!doctype html><style>div{width:100px;height:50px}</style><div id=a style='transform:rotate(30deg) translate(10px, 5%)'></div><div id=b style='transform:rotateY(60deg)'></div><div id=c style='transform:perspective(500px) translateZ(100px)'></div><div id=d style='transform:rotateX(0deg) translateZ(0)'></div><div id=e style='translate:10px;rotate:20deg;transform-origin:0 0;transform:scale(2)'></div><div id=f style='transform:rotate(90deg) scale(1234567)'></div><div id=g style='rotate:45deg'></div>")))
    (is-equal "matrix(0.866025, 0.5, -0.5, 0.866025, 7.41025, 7.16506)|matrix3d(0.5, 0, -0.866025, 0, 0, 1, 0, 0, 0.866025, 0, 0.5, 0, 0, 0, 0, 1)|matrix3d(1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, -0.002, 0, 0, 100, 0.8)|matrix(1, 0, 0, 1, 0, 0)|matrix(2, 0, 0, 2, 0, 0)|matrix(0, 1.23457e+06, -1.23457e+06, 0, 0, 0)|none"
              (browser-js browser "[...'abcdefg'].map(i => getComputedStyle(document.getElementById(i)).transform).join('|')"))))

#-(and clysm (not clysm-native))
(deftest page-scrolls-across
  ;; a page wider than the window scrolls across: the wheel, the right
  ;; key and scrollTo; scrollX, the rectangles, what is hit and what is
  ;; drawn follow (a fixed box stays, a box with position: sticky and
  ;; left sticks).  scrollX was always 0 and the page did not move.
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0'><div id=row style='width:3000px;height:100px;position:relative'><div id=st style='position:sticky;left:10px;width:80px;height:50px;background:green'></div><div id=n style='position:absolute;left:500px;top:60px;width:100px;height:30px;background:blue'></div></div><div id=fx style='position:fixed;left:100px;top:200px;width:60px;height:40px;background:red'></div><div style='width:2000px;height:2000px'></div>"))
        (expression "[scrollX, pageXOffset, scrollY, document.documentElement.scrollLeft, n.getBoundingClientRect().left, fx.getBoundingClientRect().left, st.getBoundingClientRect().left, document.elementFromPoint(250, 70).id, document.elementFromPoint(120, 210).id, document.elementFromPoint(20, 20).id, fx.offsetLeft, n.offsetLeft].join(' ')"))
    (clairn/browser:browser-event browser '(:wheel 300 0))
    (clairn/browser::browser-run-loop browser)
    ;; (as in Chrome)
    (is-equal "300 300 0 300 200 100 10 n fx st 100 500" (browser-js browser expression))
    (is-equal '("n" "fx" "st")
              (mapcar (lambda (point)
                        (clairn/dom:get-attribute
                         (clairn/browser/window::node-at browser (first point)
                                                  (+ +view-top+
                                                     (second point)))
                         "id"))
                      '((250 70) (120 210) (20 20))))
    (is-equal '(#x0000FF #xFF0000 #x008000)
              (list (window-pixel browser 250 70) (window-pixel browser 120 210)
                    (window-pixel browser 20 20)))
    (clairn/browser:browser-event browser '(:key :right))
    (clairn/browser/window::finish-user-scrolls browser)
    (is-equal 340 (round (clairn/browser::browser-scroll-x browser)))
    (browser-js browser "scrollTo(310, 50)")
    (clairn/browser::browser-run-loop browser)
    (is-equal "310 310 50 310 190 100 10  fx row 100 500" (browser-js browser expression))
    (is-equal 310 (round (clairn/browser::browser-scroll-x browser)))
    ;; not further than the page goes
    (browser-js browser "scrollBy(5000, 0)")
    (is-equal "2200" (browser-js browser "String(scrollX)")))
  ;; overflow-x: hidden on body: the wheel does not scroll across, a
  ;; script does (as in Chrome)
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0;overflow-x:hidden'><div style='width:3000px;height:2000px'></div>")))
    (clairn/browser:browser-event browser '(:wheel 300 0))
    (is-equal "0 200" (browser-js browser "[scrollX, (scrollTo(200, 0), scrollX)].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest following-a-fragment-link-scrolls-to-its-target
  ;; the id is not ASCII: the URL has it percent-encoded
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><body style='margin:0'><a id=go href='#意味'>go</a><a id=up href='#top'>top</a><div style='height:2000px'></div><h2 id=意味 style='margin:0'>x</h2><div style='height:2000px'></div>")))
    (browser-js browser "go.click()")
    (clairn/browser::browser-run-loop browser)
    (is-equal "0" (browser-js browser "String(document.getElementById('意味').getBoundingClientRect().top)"))
    (clairn/browser:browser-back browser)
    (is-equal "0" (browser-js browser "String(scrollY)"))
    (browser-js browser "scrollTo(0, 500); up.click()")
    (clairn/browser::browser-run-loop browser)
    (is-equal "0" (browser-js browser "String(scrollY)"))))

#-(and clysm (not clysm-native))
(deftest clicking-a-link-whose-text-ignores-the-pointer
  ;; the text of the link does not take the pointer: the click goes to the
  ;; innermost inline box there that does (the link, not the sup around it)
  (let* ((browser (open-test-browser
                   "<body style='margin:0'><p>see <sup id=s><a id=go href='#x'><span style='pointer-events:none'><span>[</span>1<span>]</span></span></a></sup> here</p><div style='height:2000px'></div><p id=x>x</p><div style='height:2000px'></div>"))
         (link (first (clairn/css:query-selector-all
                       (clairn/browser::page-document (clairn/browser:browser-page browser))
                       "#go"))))
    (multiple-value-bind (x y) (clairn/browser/window::element-center browser link)
      (is-equal "go" (browser-js browser (format nil "document.elementFromPoint(~D, ~D).id"
                                                 x (- y +view-top+))))
      (clairn/browser:browser-event browser (list :mouse-down x y 1))
      (clairn/browser:browser-event browser (list :mouse-up x y 1)))
    (clairn/browser::browser-run-loop browser)
    (is-equal "#x" (browser-js browser "location.hash"))))

#-(and clysm (not clysm-native))
(deftest going-back-to-a-fragment-entry-scrolls-to-its-target
  ;; as Chrome: going back or forward to an entry of the same document with
  ;; a fragment scrolls to its target, not to where the page was scrolled
  ;; when it was left; history.scrollRestoration = 'manual' leaves the scroll
  (let ((browser (open-test-browser
                  "<body style='margin:0'><a id=a1 href='#t1'>1</a><div style='height:2000px'></div><p id=t1 style='margin:0'>t1 <a id=a2 href='#t2'>2</a></p><div style='height:2000px'></div><p id=t2 style='margin:0'>t2</p><div style='height:2000px'></div>")))
    (flet ((top (id)
             (browser-js browser (format nil "String(document.getElementById('~A').getBoundingClientRect().top)" id))))
      (browser-js browser "a1.click()")
      (clairn/browser::browser-run-loop browser)
      (is-equal "0" (top "t1"))
      (browser-js browser "scrollTo(0, scrollY + 300); a2.click()")
      (clairn/browser::browser-run-loop browser)
      (is-equal "0" (top "t2"))
      (clairn/browser:browser-back browser)
      (is-equal "#t1" (browser-js browser "location.hash"))
      (is-equal "0" (top "t1"))
      (browser-js browser "scrollTo(0, scrollY + 300)")
      (clairn/browser:browser-forward browser)
      (is-equal "0" (top "t2"))
      (browser-js browser "history.scrollRestoration = 'manual'")
      (clairn/browser:browser-back browser)
      (is-equal "#t1" (browser-js browser "location.hash"))
      (is-equal "0" (top "t2")))))

(defun run-test-script (url commands &key (scripting t))
  "Go to URL in a browser 800 x 600 and run COMMANDS in it, as the `open`
command does (BROWSER-SCRIPT-COMMAND, then until the scripts are idle)."
  (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                              :scripting scripting)))
    (clairn/browser:browser-navigate browser url)
    (clairn/browser:browser-run-loop browser :max-ms 8000)
    (dolist (command commands)
      (let ((page-before (clairn/browser:browser-page browser)))
        (unless (clairn/browser:browser-script-command browser command)
          (format t "unknown command ~A~%" command))
        (clairn/browser:browser-run-loop
         browser :max-ms (if (eq page-before (clairn/browser:browser-page browser)) 3000 8000))))
    browser))

(defun script-output (url commands &key (scripting t))
  (let ((clairn/script:*console-to-stderr* nil))
    (clairn/util:split-string
     (with-output-to-string (*standard-output*)
       (run-test-script url commands :scripting scripting))
     #\Newline)))

#-(and clysm (not clysm-native))
(deftest history-state-set-while-the-page-loads-is-kept
  ;; replaceState and pushState of the scripts that run while the page
  ;; loads go into its history entries: going back gives their state (as
  ;; Next.js expects); it was null
  (let ((browser (open-test-browser
                  "<script>history.replaceState({page: 'first'}, '', '#a'); history.pushState({page: 'load'}, '', '#b'); addEventListener('popstate', e => { document.title = 'pop:' + JSON.stringify(e.state) })</script>")))
    (is-equal "2" (browser-js browser "history.length"))
    (is (clairn/util:string-suffix-p "#b" (clairn/browser:browser-url browser)))
    (browser-js browser "history.pushState({page: 'second'}, ''); 1")
    (is-equal "3" (browser-js browser "history.length"))
    (clairn/browser:browser-back browser)
    (is-equal "pop:{\"page\":\"load\"} #b"
              (browser-js browser "document.title + ' ' + location.hash"))
    (clairn/browser:browser-back browser)
    (is-equal "pop:{\"page\":\"first\"} #a {\"page\":\"first\"}"
              (browser-js browser "document.title + ' ' + location.hash + ' ' + JSON.stringify(history.state)"))
    (is (clairn/util:string-suffix-p "#a" (clairn/browser:browser-url browser)))))

#-(and clysm (not clysm-native))
(deftest history-back-while-the-page-loads
  ;; history.back() in a script that runs as the page loads goes back once
  ;; the page has its entries (WPT history_back.html); it was dropped
  (let ((browser (open-test-browser
                  "<script>history.pushState(1, '', '#x1'); history.pushState(2, '', '#x2'); addEventListener('popstate', e => { document.title = 'pop:' + e.state }); history.back()</script>")))
    (clairn/browser:browser-wait browser 100)
    (is-equal "pop:1 #x1" (browser-js browser "document.title + ' ' + location.hash"))
    (is-equal "3" (browser-js browser "history.length"))))

#-(and clysm (not clysm-native))
(deftest history-go-calls-are-queued
  ;; HTML: the history.go calls of one task are done after it, in order,
  ;; each from where the one before went (WPT the-history-interface/004);
  ;; it did only the last
  (let ((browser (open-test-browser
                  "<script>history.pushState(1, '', '#x1'); history.pushState(2, '', '#x2'); history.pushState(3, '', '#x3')</script>")))
    (is-equal "#x3" (browser-js browser "history.go(-1); history.go(-2); location.hash"))
    (clairn/browser:browser-wait browser 100)
    ;; #x3 -> #x2 -> the first entry
    (is-equal "null|" (browser-js browser "String(history.state) + '|' + location.hash"))))

#-(and clysm (not clysm-native))
(deftest history-go-goes-to-the-entry-of-when-it-was-called
  ;; as Chrome (WPT the-history-interface/001): the entry history.go(-1)
  ;; goes to is found when it is called; a pushState after it does not
  ;; move it
  (let ((browser (open-test-browser
                  "<script>history.pushState(1, '', '#x1'); history.pushState(2, '', '#x2')</script>")))
    (is-equal "#x9" (browser-js browser "history.go(-1); history.pushState(9, '', '#x9'); location.hash"))
    (clairn/browser:browser-wait browser 100)
    (is-equal "1|#x1" (browser-js browser "String(history.state) + '|' + location.hash"))))

#-clysm
(deftest window-open-with-the-headless-embedder
  ;; without a window, window.open makes a browsing context shown nowhere:
  ;; it has about:blank at once, then loads its URL; its name finds it.
  ;; (Without the popup blocker, as scripts/wpt-run: no user acts here.)
  (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                              :scripting t
                                              :embedder (clairn/browser:make-headless-embedder)))
        (clairn/script:*console-to-stderr* nil)
        (clairn/script:*block-popups* nil))
    (clairn/browser:browser-navigate
     browser (test-data-url "<script>var w = window.open('data:text/html,<title>t</title>', 'n'); var early = w.document.URL</script>"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "about:blank" (browser-js browser "early"))
    (is-equal "true" (browser-js browser "window.open('', 'n') === w && w.opener === window"))
    (let ((contexts (clairn/browser/embedder::related-contexts browser)))
      (is-equal 2 (length contexts))
      (is-equal "t" (clairn/browser:browser-title (second contexts))))))

#-(and clysm (not clysm-native))
(deftest scroll-by-scripts-while-the-page-loads-is-shown
  ;; window.scrollTo while the page loads: the window shows the page
  ;; scrolled there (it showed the top while scrollY said 1000)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:5000px'>x</div><script>scrollTo(0, 1000)</script>")))
    (is (= 1000 (clairn/browser:browser-scroll-y browser)))
    (is-equal "1000" (browser-js browser "scrollY"))))

#-(and clysm (not clysm-native))
(deftest history-length-while-the-page-loads
  ;; as Chrome: the scripts of a page that loads see the entries of the
  ;; session before it and its own, also after a pushState (it was 1).
  ;; (Without the back/forward cache.)
  (let* ((clairn/browser/window::*page-cache-limit* 0)
         (browser (open-test-browser "<p>first</p>"))
        (clairn/script:*console-to-stderr* nil)
        (lengths "[L1, L2, L3, history.length].join(' ')"))
    (clairn/browser:browser-navigate
     browser (test-data-url "<script>L1 = history.length; history.pushState(null, '', '#p'); L2 = history.length; setTimeout(() => { L3 = history.length }, 0)</script>"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "2 3 3 3" (browser-js browser lengths))
    (clairn/browser:browser-back browser)
    (clairn/browser:browser-back browser)
    (is-equal "first" (browser-js browser "document.body.textContent"))
    ;; going forward loads the page again: its pushState replaces the
    ;; entries after it
    (clairn/browser:browser-forward browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "3 3 3 3" (browser-js browser lengths))
    (clairn/browser:browser-reload browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "3 4 4 4" (browser-js browser lengths))))

#-(and clysm (not clysm-native))
(deftest a-replace-state-while-the-page-loads-changes-the-fragment-scrolled-to
  ;; as Chrome: the page is scrolled to the fragment of its URL after the
  ;; scripts that ran while it loaded, not to that of the URL requested
  (flet ((open-at-x (script)
           (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t))
                 (clairn/script:*console-to-stderr* nil))
             (clairn/browser:browser-navigate
              browser
              (clairn/util:concat
               (test-data-url
                (clairn/util:concat
                 "<body style='margin:0'><div style='height:2000px'></div><div id=x style='height:2000px'>x</div><div id=y style='height:4000px'>y</div><script>"
                 script "</script>"))
               "#x"))
             (clairn/browser::browser-run-loop browser)
             browser)))
    (is (= 2000 (clairn/browser:browser-scroll-y (open-at-x ""))))
    (let ((browser (open-at-x "history.replaceState(null, '', '#y')")))
      (is (= 4000 (clairn/browser:browser-scroll-y browser)))
      (is-equal "#y" (browser-js browser "location.hash")))
    (let ((browser (open-at-x "history.replaceState(null, '', location.href.split('#')[0])")))
      (is (= 0 (clairn/browser:browser-scroll-y browser)))
      (is-equal "" (browser-js browser "location.hash")))))

#-(and clysm (not clysm-native))
(deftest reload-leaves-the-old-page
  ;; the old page's scripts stop, and the entries of its document are
  ;; those of the new one: as in Chrome, going back to one is within the
  ;; document (popstate), not a new load
  (let* ((browser (open-test-browser
                   "<script>n = 0; setInterval(() => { n++ }, 1); addEventListener('popstate', () => { document.title = 'pop' })</script>"))
         (old (clairn/browser:browser-page browser)))
    (browser-js browser "history.pushState(null, '', '#a'); 1")
    (clairn/browser:browser-reload browser)
    (clairn/browser::browser-run-loop browser :max-ms 50)
    (is (not (eq old (clairn/browser:browser-page browser))))
    (is (clairn/script/host::window-closed (clairn/browser:page-window old)))
    (let ((count (clairn/browser:page-eval old "n")))
      (clairn/browser:run-page-loop old :max-ms 50)
      (is-equal count (clairn/browser:page-eval old "n")))
    (browser-js browser "marker = 'new'")
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser :max-ms 50)
    (is-equal "pop new " (browser-js browser "document.title + ' ' + marker + ' ' + location.hash"))))

#-(and clysm (not clysm-native))
(deftest popstate-and-hashchange-on-back-within-the-document
  ;; as Chrome (HTML: traverse the history): popstate fires before the
  ;; scroll is restored, hashchange is a task that comes after it
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:1000px'></div><div id=a style='height:2000px'>a</div><div id=b style='height:4000px'>b</div><script>L = []; addEventListener('popstate', () => { L.push('pop ' + scrollY + ' ' + location.hash); setTimeout(() => L.push('timeout ' + scrollY), 0); Promise.resolve().then(() => L.push('micro ' + scrollY)) }); addEventListener('hashchange', () => L.push('hash ' + scrollY + ' ' + location.hash))</script>")))
    (browser-js browser "location.hash = 'a'")
    (clairn/browser::browser-run-loop browser)
    (browser-js browser "location.hash = 'b'")
    (clairn/browser::browser-run-loop browser)
    (is (= 3000 (clairn/browser:browser-scroll-y browser)))
    (browser-js browser "L.length = 0")
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "pop 3000 #a, micro 3000, hash 1000 #a, timeout 1000"
              (browser-js browser "L.join(', ')"))
    (browser-js browser "L.length = 0")
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "pop 1000 , micro 1000, hash 0 , timeout 0"
              (browser-js browser "L.join(', ')"))))

#-(and clysm (not clysm-native))
(deftest a-modal-dialog-is-in-the-top-layer
  ;; showModal(): the dialog is centered in the viewport and drawn with its
  ;; ::backdrop over everything (whatever the z-index, overflow and opacity
  ;; of its ancestors); what is behind it gets no click and no hit; Escape
  ;; closes it
  (let ((browser (open-test-browser
                  "<style>body { margin: 0 } #wrap { position: relative; z-index: 1; overflow: hidden; width: 10px; height: 10px; opacity: 0.5 } #cover { position: fixed; z-index: 9999; top: 0; left: 0; right: 0; bottom: 0; background: red } dialog { width: 200px; height: 100px; padding: 0; border: 0; background: lime } dialog::backdrop { background: blue }</style><div id=wrap><dialog id=d><button id=in>in</button></dialog></div><div id=cover><button id=behind style='margin: 100px'>behind</button></div><div style='height: 3000px'></div><script>var log = []; behind.onclick = () => log.push('behind')</script>"))
        (canvas (clairn/platform:make-canvas 800 600)))
    (flet ((color-at (x y)
             (clairn/browser:browser-draw browser canvas)
             (logand #xFFFFFF (aref (clairn/platform:canvas-pixels canvas)
                                    (+ (* (+ y +view-top+) 800) x)))))
      (multiple-value-bind (bx by)
          (clairn/browser/window::element-center
           browser (clairn/dom:get-element-by-id
                    (clairn/browser::page-document (clairn/browser:browser-page browser))
                    "behind"))
        (clairn/browser:browser-event browser '(:wheel 0 200))
        (browser-js browser "d.showModal()")
        (clairn/browser::browser-run-loop browser)
        (let ((height (- 600 +view-top+)))
          (is-equal (format nil "300 ~D d d in" (round (- height 100) 2))
                    (browser-js browser (format nil "[d.getBoundingClientRect().left, d.getBoundingClientRect().top, document.elementFromPoint(400, ~D).id, document.elementFromPoint(5, 5).id, document.activeElement.id].join(' ')" (round height 2))))
          (is-equal #x00FF00 (color-at 400 (round height 2)))
          (is-equal #x0000FF (color-at 5 5)))
        ;; the button behind gets no click (the backdrop does: as in
        ;; Chrome, the dialog takes the focus)
        (clairn/browser:browser-event browser (list :mouse-down bx by 1))
        (clairn/browser:browser-event browser (list :mouse-up bx by 1))
        (clairn/browser::browser-run-loop browser)
        (is-equal "d" (browser-js browser "log.join() + document.activeElement.id"))
        (clairn/browser:browser-event browser '(:key :escape))
        (clairn/browser::browser-run-loop browser)
        (is-equal "false" (browser-js browser "String(d.open)"))
        (is-equal #xFF0000 (color-at 5 5))))))

#-(and clysm (not clysm-native))
(deftest a-popover-has-a-backdrop
  ;; as Chrome: a showing popover's ::backdrop covers the viewport under it;
  ;; it takes no pointer events (pointer-events: none), so a click goes to
  ;; the button behind (and closes the popover)
  (let ((browser (open-test-browser
                  "<style>body { margin: 0 } #p { width: 200px; height: 100px; padding: 0; border: 0; background: lime } #p::backdrop { background: blue }</style><button id=behind style='margin: 100px'>behind</button><div id=p popover></div><script>var log = []; behind.onclick = () => log.push('behind')</script>"))
        (canvas (clairn/platform:make-canvas 800 600)))
    (flet ((color-at (x y)
             (clairn/browser:browser-draw browser canvas)
             (logand #xFFFFFF (aref (clairn/platform:canvas-pixels canvas)
                                    (+ (* (+ y +view-top+) 800) x)))))
      (is-equal #xFFFFFF (color-at 5 5))
      (browser-js browser "p.showPopover()")
      (clairn/browser::browser-run-loop browser)
      (let ((height (- 600 +view-top+)))
        (is-equal #x00FF00 (color-at 400 (round height 2))))
      (is-equal #x0000FF (color-at 5 5))
      (is-equal "behind" (browser-js browser "document.elementFromPoint(110, 110).id"))
      (click-element browser "#behind")
      (is-equal "behind false" (browser-js browser "log.join() + ' ' + p.matches(':popover-open')"))
      (is-equal #xFFFFFF (color-at 5 5)))))

#-(and clysm (not clysm-native))
(deftest computed-style-of-backdrops
  ;; as Chrome: the ::backdrop of an element not in the top layer is
  ;; absolute and block, without the UA background of modal dialogs; in
  ;; the top layer it is fixed and as large as the viewport
  (let ((browser (open-test-browser
                  "<!doctype html><div id=d>x</div><dialog id=o open>open</dialog><dialog id=m>modal</dialog><div id=p popover>pop</div><div id=q popover>pop2</div><style>#q::backdrop{width:10px;background:red}</style>")))
    (browser-js browser "m.showModal(); p.showPopover()")
    (clairn/browser::browser-run-loop browser)
    (is-equal "d absolute block rgba(0, 0, 0, 0) auto|o absolute block rgba(0, 0, 0, 0) auto|m fixed block rgba(0, 0, 0, 0.1) 0px|p fixed block rgba(0, 0, 0, 0) 0px|q absolute block rgb(255, 0, 0) 10px|true true"
              (browser-js browser "[...'dompq'].map(i => { const s = getComputedStyle(document.getElementById(i), '::backdrop'); return i + ' ' + s.position + ' ' + s.display + ' ' + s.backgroundColor + ' ' + (i == 'q' ? s.width : s.top) }).join('|') + '|' + ['m', 'p'].map(i => getComputedStyle(document.getElementById(i), '::backdrop').width == innerWidth + 'px').join(' ')"))))

;;; ---- focus and the keyboard

(defun click-element (browser selector)
  "Click the middle of the element SELECTOR with the mouse, as the user does."
  (let ((element (clairn/browser/window::shown-element browser selector)))
    (multiple-value-bind (x y) (clairn/browser/window::element-center browser element)
      (clairn/browser:browser-event browser (list :mouse-move x y))
      (clairn/browser:browser-event browser (list :mouse-down x y 1))
      (clairn/browser:browser-event browser (list :mouse-up x y 1)))
    (clairn/browser::browser-run-loop browser)))

(defun press-key (browser name &key ctrl alt shift)
  (clairn/browser:browser-event browser (list :key name ctrl alt shift))
  (clairn/browser::browser-run-loop browser))

(defun active-id (browser)
  (browser-js browser "document.activeElement.id"))

#-(and clysm (not clysm-native))
(deftest a-fragment-link-focuses-its-target-or-nothing
  ;; as Chrome: the click focuses the link; the navigation to the fragment
  ;; focuses the target when it can be focused, and otherwise takes the
  ;; focus away and makes Tab go on from the target
  (let ((browser (open-test-browser
                  "<body style='margin:0'><a href='#t1' id=l1>1</a> <a href='#t2' id=l2>2</a> <a href='#none' id=l3>3</a><div style='height:1500px'></div><div id=t1>t1</div><div id=t2 tabindex=-1>t2</div><input id=t3><div style='height:1500px'></div>")))
    (click-element browser "#l1")
    (is-equal "#t1" (browser-js browser "location.hash"))
    (is-equal "" (active-id browser))
    (press-key browser :tab)
    (is-equal "t3" (active-id browser))
    (click-element browser "#l2")
    (is-equal "t2" (active-id browser))
    (click-element browser "#l3")
    (is-equal "l3" (active-id browser))))

#-(and clysm (not clysm-native))
(deftest tab-goes-to-what-the-user-can-reach
  ;; as Chrome (HTML: the sequential navigation order): positive tabindex
  ;; first; not what is not rendered (display: none, visibility: hidden, a
  ;; closed details) nor what is inert; a radio group is one stop (its
  ;; checked button, or the first one)
  (let ((browser (open-test-browser
                  "<a href='#1' id=s>start</a> <span tabindex=3 id=t3>t3</span><span tabindex=1 id=t1a>t1a</span><span tabindex=1 id=t1b>t1b</span><span tabindex=x id=tx>tx</span><div tabindex=0 id=d0>d0</div>
<button id=dn style='display:none'>dn</button><div style='display:none'><a href='#2' id=dnp>p</a></div><button id=dis disabled>dis</button>
<div style='visibility:hidden'><a href='#3' id=vh>vh</a><span style='visibility:visible'><a href='#v' id=vis>vis</a></span></div>
<details><summary id=sum>sum</summary><a href='#4' id=det>det</a></details><div inert><a href='#5' id=in>in</a></div>
<input type=radio name=g id=g1><input type=radio name=g id=g2><input type=radio name=g id=g3>
<input type=radio name=h id=h1><input type=radio name=h id=h2 checked><input type=radio id=n1>
<p id=text>text</p><a href='#6' id=e>end</a>")))
    (flet ((tabs (n &optional shift)
             (format nil "~{~A~^ ~}"
                     (loop repeat n
                           collect (progn (press-key browser :tab :shift shift)
                                          (active-id browser))))))
      (is-equal "t1a t1b t3 s d0 vis sum g1 h2 n1 e" (tabs 11))
      (browser-js browser "t3.focus(), t3.blur()")
      ;; Tab goes on from the element that was focused, or the one clicked
      (is-equal "t1b t1a" (tabs 2 t))
      (click-element browser "#text")
      (is-equal "e" (tabs 1))
      (click-element browser "#text")
      (is-equal "n1 h2 g1 sum" (tabs 4 t))
      ;; focus() does nothing to what cannot be focused
      (is-equal "sum" (browser-js browser "dn.focus(), vh.focus(), det.focus(), document.getElementById('in').focus(), document.activeElement.id")))))

#-(and clysm (not clysm-native))
(deftest a-scroll-container-that-overflows-is-focusable
  ;; as Chrome (keyboard focusable scrollers): focus(), a dialog and Tab
  ;; focus a scroll container whose content overflows it in a direction in
  ;; which it scrolls; Tab only when it goes to nothing in it; a press
  ;; does not focus it
  (let ((browser (open-test-browser
                  "<button id=a>a</button>
<div id=s1 style='overflow:auto;height:50px'><div style='height:200px'><button id=b1>b1</button></div></div>
<div id=s2 style='overflow:auto;height:50px'><div style='height:200px'>t</div></div>
<div id=s3 style='overflow:auto;height:50px'><div style='height:200px'><span tabindex=-1>x</span><button style='display:none'>x</button></div></div>
<div id=s4 style='overflow:auto;height:50px'><div style='height:200px'><div id=s5 style='overflow:auto;height:50px'><div style='height:200px'>t</div></div></div></div>
<div id=s6 style='overflow:auto;height:50px;visibility:hidden'><div style='height:200px'>t</div></div>
<div id=s7 style='overflow-y:hidden;overflow-x:auto;height:50px'><div style='height:200px'>t</div></div>
<div id=s8 style='overflow:scroll;height:50px'><div style='height:20px'>t</div></div>
<div id=s9 style='overflow:hidden;height:50px'><div style='height:200px'>t</div></div>
<button id=z>z</button>
<dialog id=d><div id=ds style='overflow:auto;height:50px'><div style='height:200px'><button id=db>db</button></div></div></dialog>
<dialog id=e><div id=es style='overflow:auto;height:50px'><div style='height:20px'><button id=eb>eb</button></div></div></dialog>")))
    (flet ((tabs (n &optional shift)
             (format nil "~{~A~^ ~}"
                     (loop repeat n
                           collect (progn (press-key browser :tab :shift shift)
                                          (active-id browser))))))
      (is-equal "a b1 s2 s3 s5 z" (tabs 6))
      (is-equal "s5 s3 s2 b1 a" (tabs 5 t))
      (is-equal "s1 s1 s1 s1"
                (browser-js browser "[s1, s7, s8, s9].map(e => (e.focus(), document.activeElement.id)).join(' ')"))
      (is-equal "-1" (browser-js browser "String(s2.tabIndex)"))
      (click-element browser "#s2")
      (is-equal "" (active-id browser))
      (is-equal "ds eb" (browser-js browser "[d, e].map(x => (x.showModal(), document.activeElement.id + (x.close(), ''))).join(' ')")))))

#-(and clysm (not clysm-native))
(deftest focus-scrolls-the-element-into-view-if-needed
  ;; as Chrome: Tab and focus() scroll the scroll container around the
  ;; element and the page so that the element is in the middle, unless it
  ;; is in view already; preventScroll does not scroll
  (let ((browser (open-test-browser
                  "<body style='margin:0'><a href='#1' id=a>a</a><div id=box style='height:200px;overflow:auto'><div style='height:500px'></div><a href='#2' id=b style='display:block;height:20px'>b</a><div style='height:500px'></div></div><div style='height:1000px'></div><a href='#3' id=c style='display:block;height:20px'>c</a><div style='height:1000px'></div><a href='#4' id=d style='display:block;height:20px'>d</a>")))
    (flet ((middle (id)
             (browser-js browser (format nil "(r => String(Math.round(r.top + r.height / 2)))(document.getElementById('~A').getBoundingClientRect())" id))))
      (press-key browser :tab)
      (is-equal "a 0 0" (browser-js browser "[document.activeElement.id, scrollY, box.scrollTop].join(' ')"))
      (press-key browser :tab)
      ;; the box scrolls (the middle of b in the middle of the box)
      (is-equal "b 0 410" (browser-js browser "[document.activeElement.id, scrollY, box.scrollTop].join(' ')"))
      (press-key browser :tab)
      (is-equal "282" (middle "c"))     ; the page area is 564 px high
      ;; in view already: no scroll
      (browser-js browser "c.blur(), scrollBy(0, 100), c.focus()")
      (is-equal "182" (middle "c"))
      (is-equal "0" (browser-js browser "String((scrollTo(0, 0), d.focus({preventScroll: true}), scrollY))"))
      (is-equal "d" (active-id browser))
      (browser-js browser "c.focus()")
      (is-equal "282" (middle "c"))
      ;; scrollTop of a scroll container: what the user scrolled; a script
      ;; scrolls it as far as it goes
      (is-equal "820 300" (browser-js browser "box.scrollTop = 5000; box.scrollTop + ' ' + (box.scrollTop = 300, box.scrollTop)")))))

#-(and clysm (not clysm-native))
(deftest keyboard-focus-shows-a-focus-ring
  ;; as Chrome: Tab, a key, and the focus() of scripts after them show the
  ;; ring (:focus-visible); a click on a button or a check box does not,
  ;; nor does focus() after it; a text field always does.  The ring is
  ;; painted (outline: auto)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><button id=b>button</button> <a href='#x' id=l style='margin-left:50px'>link</a> <input type=checkbox id=c> <input id=t> <span id=s>text</span>")))
    (flet ((state ()
             (browser-js browser "document.activeElement.id + ' ' + document.activeElement.matches(':focus-visible')")))
      (browser-js browser "b.focus()")
      (is-equal "b true" (state))
      (click-element browser "#c")
      (is-equal "c false" (state))
      (click-element browser "#t")
      (is-equal "t true" (state))
      (browser-js browser "l.focus()")
      (is-equal "l false" (state))
      (press-key browser :tab)
      (is-equal "c true" (state))
      (browser-js browser "l.focus()")
      (clairn/browser::browser-run-loop browser)
      (is-equal "l true" (state))
      ;; the ring around the link: dark, outside its box
      (multiple-value-bind (x y) (clairn/browser/window::element-center browser (clairn/browser/window::selected-element browser "#l"))
        (declare (ignore x))
        (let ((left (parse-integer (browser-js browser "String(Math.floor(l.getBoundingClientRect().left))")))
              (y (- y +view-top+)))
          (is-equal #x101010 (window-pixel browser (- left 1) y))
          (click-element browser "#b")
          (is-equal "b false" (state))
          (is-equal #xFFFFFF (window-pixel browser (- left 1) y))
          (press-key browser :a)
          (is-equal "b true" (state)))))))

#-(and clysm (not clysm-native))
(deftest key-scroll-steps-are-chrome-s
  ;; as Chrome: an arrow key scrolls 40 px, a page (PageDown, Space) 87.5 %
  ;; of the view (564 px here), in whole pixels
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:5000px'></div>")))
    (is-equal '(40 533 1026 533 493)
              (loop for (key shift) in '((:down) (:page-down) (:space) (:space t) (:up))
                    collect (progn (press-key browser key :shift shift)
                                   (round (clairn/browser:browser-scroll-y browser)))))))

#-(and clysm (not clysm-native))
(deftest arrow-keys-check-the-next-radio-button
  ;; as Chrome: the arrow keys focus and click the next (previous) radio
  ;; button of the group, going round and passing by the disabled and the
  ;; hidden ones; the page does not scroll.  A radio button alone lets the
  ;; page scroll
  (let ((browser (open-test-browser
                  "<body style='margin:0'><input type=radio name=g id=g1><input type=radio name=g id=g2 disabled><input type=radio name=g id=g3 checked><input type=radio name=g id=g4 style='display:none'><input type=radio id=n1><div style='height:3000px'></div>
<script>L=[];for(const t of ['click','input','change','focus']) document.addEventListener(t,e=>L.push(t+':'+e.target.id+':'+e.isTrusted),true)</script>")))
    (flet ((state ()
             (prog1 (browser-js browser "document.activeElement.id+' '+document.querySelector(':checked').id+' '+scrollY+' '+L.join(',')")
               (browser-js browser "L.length = 0"))))
      (browser-js browser "g3.focus(), L.length = 0")
      (press-key browser :down)
      (is-equal "g1 g1 0 focus:g1:true,click:g1:true,input:g1:true,change:g1:true" (state))
      (press-key browser :right)
      (is-equal "g3 g3 0 focus:g3:true,click:g3:true,input:g3:true,change:g3:true" (state))
      (press-key browser :up)
      (press-key browser :left)
      (is-equal "g3 g3 0 focus:g1:true,click:g1:true,input:g1:true,change:g1:true,focus:g3:true,click:g3:true,input:g3:true,change:g3:true" (state))
      (browser-js browser "n1.focus(), L.length = 0")
      (press-key browser :down)
      (is-equal "n1 g3 40 " (state)))))

#-(and clysm (not clysm-native))
(deftest keys-scroll-the-scroll-container-clicked-in
  ;; as Chrome: the keys scroll the scroll container around the focused
  ;; element, or around what was clicked last, by its own page (87.5 % of
  ;; its height); at its end, the page scrolls
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=box style='height:300px;overflow:auto'><p id=p1 style='height:200px;margin:0'>a</p><p style='height:200px;margin:0'>b</p><a href='#' id=l style='display:block;height:200px'>c</a><p style='height:400px;margin:0'>d</p></div><p id=out style='height:2000px'>page</p>")))
    (flet ((state () (browser-js browser "box.scrollTop+' '+scrollY")))
      (click-element browser "#p1")
      (is-equal '("262 0" "302 0" "262 0" "700 0" "700 493" "0 493" "0 0")
                (loop for (key shift) in '((:page-down) (:down) (:up) (:end) (:space) (:home) (:home))
                      collect (progn (press-key browser key :shift shift) (state))))
      (browser-js browser "l.focus(), scrollTo(0, 0)")
      (press-key browser :page-down)
      (is-equal "612 0" (state))
      (click-element browser "#out")
      (let ((y (round (clairn/browser:browser-scroll-y browser))))
        (press-key browser :page-down)
        (is-equal (format nil "612 ~D" (+ y 493)) (state))))))

#-(and clysm (not clysm-native))
(deftest dblclick-on-sends-a-double-click
  ;; run-browser-script's dblclick-on gives the click count with the
  ;; second press (the :mouse-down handler took only x, y and the button)
  (let ((lines (script-output
                "data:text/html,<button id=b style='width:100px;height:40px'>go</button><script>n = []; b.onclick = e => n.push('click' + e.detail); b.ondblclick = e => { n.push('dbl' + e.detail); document.title = n.join(' ') }</script>"
                '("dblclick-on #b" "print-title"))))
    (is (member "title click1 click2 dbl2" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest enter-submits-a-form-as-chrome-does
  ;; HTML implicit submission, as Chrome does it: the first submit button
  ;; gets a click, and nothing happens when it is disabled; without one,
  ;; the form is submitted only from its one text field.  Check boxes and
  ;; date fields submit only with a submit button that is not disabled.
  (let ((browser (open-test-browser
                  "<script>L = ''; function sub(e) { e.preventDefault(); L += ' ' + e.target.id + (e.submitter ? '/' + e.submitter.id : '') }</script>
<form id=f1 onsubmit='sub(event)'><input id=a1><input></form>
<form id=f2 onsubmit='sub(event)'><input type=checkbox id=a2><input></form>
<form id=f3 onsubmit='sub(event)'><input id=a3><button type=submit disabled>x</button><input type=submit></form>
<form id=f4 onsubmit='sub(event)'><input id=a4><input type=date><input type=hidden></form>
<form id=f5 onsubmit='sub(event)'><input type=checkbox id=a5><input type=submit disabled><input type=submit id=s5></form>
<form id=f6 onsubmit='sub(event)'><input type=date id=a6><input type=image id=s6 alt=go></form>
<form id=f7 onsubmit='sub(event)'><input type=number id=a7><button type=button>b</button><fieldset><button id=s7>x</button></fieldset></form>
<form id=f8 onsubmit='sub(event)'><input id=a8><fieldset disabled><button>x</button></fieldset></form>")))
    (flet ((enter (id)
             (browser-js browser (format nil "L = ''; ~A.focus(); 1" id))
             (clairn/browser:browser-event browser '(:key :return))
             (clairn/browser::browser-run-loop browser :max-ms 50)
             (browser-js browser "L")))
      (is-equal "" (enter "a1"))
      (is-equal "" (enter "a2"))
      (is-equal "" (enter "a3"))
      (is-equal " f4" (enter "a4"))
      (is-equal " f5/s5" (enter "a5"))
      (is-equal " f6/s6" (enter "a6"))
      (is-equal " f7/s7" (enter "a7"))
      (is-equal "" (enter "a8")))))

#-(and clysm (not clysm-native))
(deftest a-textarea-with-wrap-hard-sends-its-lines
  ;; HTML: the textarea wrapping transformation.  As Chrome: where the text
  ;; wraps, the value sent has a line break (CR LF); the value has not
  (let ((browser (open-test-browser
                  "<form action='data:text/html,r'><textarea name=t cols=10 wrap=hard>aaaa bbbb cccc dddd&#10;ee</textarea></form>")))
    (is-equal "aaaa bbbb cccc dddd\\nee"
              (browser-js browser "JSON.stringify(document.forms[0].t.value).slice(1, -1)"))
    (browser-js browser "document.forms[0].submit(); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "data:text/html,r?t=aaaa+bbbb+%0D%0Acccc+dddd%0D%0Aee"
              (clairn/browser::browser-url browser))))

#-(and clysm (not clysm-native))
(deftest going-back-gives-the-form-controls-their-values
  ;; as Chrome: the history entry that is left keeps the values of the form
  ;; controls; going back loads the page again and gives them back after
  ;; DOMContentLoaded, without events.  Not passwords, hidden inputs, nor
  ;; with autocomplete=off.  (Without the back/forward cache.)
  (let* ((clairn/browser/window::*page-cache-limit* 0)
         (browser (open-test-browser
                  "<form><input name=q id=q value=ab><input type=password id=pw><input id=ac autocomplete=off><input type=checkbox id=c><input type=radio name=r id=r1 checked><input type=radio name=r id=r2><select id=s><option>a<option>b</select><select id=m multiple><option selected>x<option>y</select><textarea id=t>t</textarea><input type=hidden id=h value=h0></form><form autocomplete=off><input id=fo></form><script>V = () => [q.value, pw.value, ac.value, c.checked, r2.checked, s.value, [...m.selectedOptions].map(o => o.value).join('+'), t.value, h.value, fo.value].join('|'); document.addEventListener('DOMContentLoaded', () => { D = V() }); q.oninput = q.onchange = () => { E = 1 }; E = 0</script>")))
    (browser-js browser "q.value = 'zz'; pw.value = 'p'; ac.value = 'a'; c.checked = true; r2.checked = true; s.value = 'b'; m.options[1].selected = true; t.value = 'l1\\nl2'; h.value = 'h1'; fo.value = 'f'; 1")
    (clairn/browser:browser-navigate browser "data:text/html,other")
    (clairn/browser::browser-run-loop browser)
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "ab|||false|false|a|x|t|h0|" (browser-js browser "D"))
    (is-equal "zz|||true|true|b|x+y|l1\\nl2|h0|"
              (browser-js browser "JSON.stringify(V()).slice(1, -1)"))
    (is-equal "0" (browser-js browser "E"))))

#-(and clysm (not clysm-native))
(deftest going-back-shows-the-page-from-the-back-forward-cache
  ;; as Chrome: the page left is kept, its scripts frozen; going back shows
  ;; it as it was (the fields, also with autocomplete=off, the focus, the
  ;; state of the scripts), with pagehide and pageshow persisted and no
  ;; load.  Its timers do not run meanwhile.
  (let ((browser (open-test-browser
                  "<input id=ac autocomplete=off><a id=l href='data:text/html,b'>b</a><script>L = 0; E = []; onload = () => L++; onpagehide = e => { E.push('hide ' + e.persisted); if (e.persisted) setTimeout(() => { T = 1 }, 0) }; onpageshow = e => E.push('show ' + e.persisted + ' ' + typeof T); document.addEventListener('freeze', () => E.push('freeze')); document.addEventListener('resume', () => E.push('resume'))</script>")))
    (browser-js browser "ac.value = 'typed'; l.focus(); X = {k: 1}; 1")
    (clairn/browser:browser-navigate browser "data:text/html,other")
    (clairn/browser::browser-wait browser 100)
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "typed l 1 1 1" (browser-js browser "[ac.value, document.activeElement.id, X.k, L, T].join(' ')"))
    ;; (the timer set as the page was left ran only when it came back)
    (is-equal "show false undefined,hide true,freeze,resume,show true undefined"
              (browser-js browser "E.join(',')"))
    (is-equal 2 (length (clairn/browser/window::browser-history browser)))
    (is-equal 0 (clairn/browser/window::browser-index browser))
    ;; forward: the other page also comes from the cache
    (let ((other (clairn/browser/window::browser-cached browser)))
      (clairn/browser:browser-forward browser)
      (is (eq (first other) (clairn/browser:browser-page browser))))))

#-(and clysm (not clysm-native))
(deftest the-back-forward-cache-keeps-a-few-pages
  ;; the pages that no entry refers to (a navigation from the middle of the
  ;; history, a replacing one) are let go of, and those beyond the limit
  (let ((browser (open-test-browser "<p>0</p>")))
    (loop for i from 1 to 5
          do (clairn/browser:browser-navigate browser (test-data-url (format nil "<p>~D</p>" i))))
    (is-equal clairn/browser/window::*page-cache-limit* (length (clairn/browser/window::browser-cached browser)))
    (is-equal nil (fourth (aref (clairn/browser/window::browser-history browser) 0)))
    (clairn/browser:browser-back browser)
    (clairn/browser:browser-back browser)
    (clairn/browser:browser-navigate browser (test-data-url "<p>n</p>"))
    (is-equal 5 (length (clairn/browser/window::browser-history browser)))
    (is (every (lambda (page) (find page (clairn/browser/window::browser-history browser) :key #'fourth))
               (clairn/browser/window::browser-cached browser)))
    (let ((before (length (clairn/browser/window::browser-cached browser))))
      (clairn/browser:browser-navigate browser (test-data-url "<p>r</p>") :replace t)
      (is-equal before (length (clairn/browser/window::browser-cached browser))))))

#-(and clysm (not clysm-native))
(deftest push-state-before-the-page-has-its-entry-acts-on-its-own-entry
  ;; a script that runs while the window shows the new page, before the
  ;; page has its history entry (here a scroll listener, as the window
  ;; scrolls to the fragment): its pushState comes after the page's entry,
  ;; not after the entry that was left
  (let ((browser (open-test-browser "<p>a</p>")))
    (clairn/browser:browser-navigate
     browser (clairn/util:concat (test-data-url "<body style='margin:0'><div style='height:2000px'></div><p id=t style='height:2000px'>b</p><script>addEventListener('scroll', () => { if (!window.done) { done = 1; history.pushState(null, '', '#s') } })</script>") "#t"))
    (clairn/browser::browser-run-loop browser)
    (let ((history (clairn/browser/window::browser-history browser)))
      (is-equal 3 (length history))
      (is-equal 2 (clairn/browser/window::browser-index browser))
      (is (search "<p>a" (first (aref history 0))))
      (is (clairn/util:string-suffix-p "#t" (first (aref history 1))))
      (is (clairn/util:string-suffix-p "#s" (first (aref history 2))))
      (is-equal "3 #s" (browser-js browser "history.length + ' ' + location.hash")))))

#-(and clysm (not clysm-native))
(deftest a-frame-has-the-length-of-the-session-history
  ;; as Chrome: history.length in a frame is that of the joint session
  ;; history, also while the frame loads (it was 1)
  (let ((browser (open-test-browser "<p>a</p>")))
    (clairn/browser:browser-navigate
     browser (test-data-url "<iframe id=f srcdoc=\"<script>parent.FL = history.length</script>\"></iframe>"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "2 2 2" (browser-js browser "history.length + ' ' + FL + ' ' + f.contentWindow.history.length"))
    (is-equal "3" (browser-js browser "history.pushState(null, '', '#p'); String(f.contentWindow.history.length)"))))

#-(and clysm (not clysm-native))
(deftest a-classic-script-waits-for-the-style-sheets-before-it
  ;; as Chrome: a parser-inserted classic script runs once the style sheets
  ;; of the links before it are loaded (script-blocking style sheets)
  (let ((browser (open-test-browser "<!doctype html><link rel=stylesheet href='data:text/css,p{color:red}'><p id=p>x</p><script>window.seen = document.styleSheets.length + ',' + document.styleSheets[0].href.slice(0, 8) + ',' + getComputedStyle(p).color</script><link rel=stylesheet href='data:text/css,p{color:blue}'><script>window.seen2 = document.styleSheets.length + ',' + getComputedStyle(p).color</script>")))
    (is-equal "1,data:tex,rgb(255, 0, 0)" (browser-js browser "seen"))
    (is-equal "2,rgb(0, 0, 255)" (browser-js browser "seen2"))))

#-(and clysm (not clysm-native))
(deftest a-srcdoc-frame-measures-its-viewport
  ;; as Chrome: a srcdoc document is in no-quirks mode, so its root's
  ;; clientHeight is the frame's viewport, also read from the parent
  (let ((browser (open-test-browser "<!doctype html><iframe id=f style='height:100px' srcdoc=\"<body style='margin:0'><p style='margin:0;height:600px'>x</p>\"></iframe>")))
    (clairn/browser::browser-run-loop browser)
    (is-equal "CSS1Compat,100,600"
              (browser-js browser "[f.contentDocument.compatMode, f.contentDocument.documentElement.clientHeight, f.contentDocument.scrollingElement.scrollHeight].join()"))))

#-(and clysm (not clysm-native))
(deftest a-class-change-is-seen-by-the-rules-of-sheets-that-came-later
  ;; a script changed the document before its sheets were read (while it was
  ;; parsed), or a sheet came later: what the selectors look at is read
  ;; again, and the descendants are styled when the class changes
  (let ((browser (open-test-browser
                  "<style>#c.on ~ .p .w { display: none }</style><div id=c></div><script>c.className = 'on'</script><div class=p><p class=w id=w>w</div>")))
    (is-equal "none" (browser-js browser "getComputedStyle(w).display"))
    (is-equal "block" (browser-js browser "c.className = ''; getComputedStyle(w).display"))
    (is-equal "none" (browser-js browser "c.className = 'on'; getComputedStyle(w).display")))
  (let ((browser (open-test-browser "<div id=c><p><b id=w>w</b></p></div>")))
    (browser-js browser "w.offsetTop; c.className = 'x'; w.offsetTop")
    (browser-js browser "var s = document.createElement('style'); s.textContent = '.open b { color: red }'; document.head.append(s); w.offsetTop")
    (is-equal "rgb(255, 0, 0)" (browser-js browser "c.className = 'open'; getComputedStyle(w).color"))
    (is-equal "rgb(0, 0, 0)" (browser-js browser "c.className = ''; getComputedStyle(w).color"))))

#-(and clysm (not clysm-native))
(deftest the-focus-leaves-what-is-not-rendered
  ;; HTML (focus fixup), as Chrome: the focused element that is hidden or
  ;; disabled loses the focus, after the script, with blur
  (dolist (change '("d.style.display = 'none'" "i.style.visibility = 'hidden'"
                    "d.hidden = true" "i.disabled = true"))
    (let ((browser (open-test-browser
                    "<div id=d><input id=i></div><script>var L = []; i.onblur = () => L.push('blur')</script>")))
      (is-equal "i" (browser-js browser (format nil "i.focus(); ~A; d.offsetWidth; document.activeElement.id" change)))
      (clairn/browser::browser-run-loop browser)
      (is-equal "BODY blur" (browser-js browser "document.activeElement.nodeName + ' ' + L"))))
  ;; what stays rendered keeps it
  (let ((browser (open-test-browser "<div id=d><input id=i></div>")))
    (browser-js browser "i.focus(); d.style.width = '50px'; d.offsetWidth")
    (clairn/browser::browser-run-loop browser)
    (is-equal "i" (browser-js browser "document.activeElement.id")))
  ;; a label does not focus its control with display: none
  (let ((browser (open-test-browser
                  "<label id=l for=c>label</label><input type=checkbox id=c style='display:none'>")))
    (is-equal "true BODY" (browser-js browser "l.click(); c.checked + ' ' + document.activeElement.nodeName"))))

#-(and clysm (not clysm-native))
(deftest a-placeholder-has-the-style-of-placeholder
  ;; the placeholder of a text field is drawn in the style of its
  ;; ::placeholder pseudo-element: grey (#757575) as in Chrome, unless the
  ;; page says otherwise; the value is drawn in the field's color
  (let ((browser (open-test-browser
                  "<style>#c::placeholder { color: red }</style><input id=a placeholder=ph><input id=b value=v placeholder=ph><input id=c placeholder=ph><textarea id=d placeholder=ph></textarea><style>#e::-webkit-input-placeholder { color: blue }</style><input id=e placeholder=ph>")))
    (flet ((text-color (id)
             (let* ((e (clairn/dom:get-element-by-id
                        (clairn/browser:page-document (clairn/browser:browser-page browser)) id))
                    (text (find :text (clairn/layout:box-children (clairn/dom:element-box e))
                                :key #'clairn/layout:box-kind))
                    (color (svref (clairn/layout:box-style text) clairn/css:+color+)))
               (list (clairn/css:color-r color) (clairn/css:color-g color) (clairn/css:color-b color)))))
      (is-equal '(117 117 117) (text-color "a"))
      (is-equal '(0 0 0) (text-color "b"))
      (is-equal '(255 0 0) (text-color "c"))
      (is-equal '(117 117 117) (text-color "d"))
      ;; (its old name, as Chrome)
      (is-equal '(0 0 255) (text-color "e"))
      (browser-js browser "a.value = 'x'; 1")
      (clairn/browser::browser-run-loop browser)
      (is-equal '(0 0 0) (text-color "a")))))

#-(and clysm (not clysm-native))
(deftest closed-details-hide-content-with-a-display
  ;; as Chrome (the ::details-content slot is hidden): the content of a
  ;; closed details is not shown even when the page gives it a display
  ;; (NHK's menu), nor are its text nodes; the slot takes the styles of
  ;; details::details-content when the details is open
  (let ((browser (open-test-browser
                  "<style>body{margin:8px} #o::details-content{padding:5px}</style><details id=d><summary id=s>S</summary><div id=c style='display:block'>Content</div>text node</details><details id=o open><summary>S2</summary><div id=c2>C2</div></details>")))
    (is-equal "true true 13"
              (browser-js browser "[d.offsetHeight == s.offsetHeight, document.elementFromPoint(20, s.offsetHeight + 12) != c, c2.getBoundingClientRect().left].join(' ')"))
    (is-equal "true" (browser-js browser "String(o.offsetHeight == s.offsetHeight + c2.offsetHeight + 10)"))
    (browser-js browser "d.open = true; 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "true" (browser-js browser "String(d.offsetHeight > s.offsetHeight + c.offsetHeight)"))))

#-(and clysm (not clysm-native))
(deftest a-popover-is-drawn-in-the-top-layer
  ;; as Chrome: a closed popover has no box; a showing one is fixed in the
  ;; middle of the viewport (inset 0, margin auto, fit-content) above the
  ;; page, with a border and a padding of 0.25em, and stays there when
  ;; the page scrolls
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='position:relative;z-index:10;height:3000px;background:#ff0000'><div id=p popover style='width:200px;height:100px'>pop</div></div>")))
    (is-equal "0" (browser-js browser "String(p.offsetHeight)"))
    (browser-js browser "p.showPopover(); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "{\"x\":293,\"y\":225,\"width\":214,\"height\":114} solid 3px 4px p"
              (browser-js browser "var r = p.getBoundingClientRect(); var cs = getComputedStyle(p); JSON.stringify({x: r.x, y: r.y, width: r.width, height: r.height}) + ' ' + cs.borderTopStyle + ' ' + cs.borderTopWidth + ' ' + cs.paddingTop + ' ' + document.elementFromPoint(400, 300).id"))
    (is-equal #xFFFFFF (window-pixel browser 300 300))
    (clairn/browser:browser-event browser '(:wheel 0 500))
    (clairn/browser::browser-run-loop browser)
    (is-equal "225 p" (browser-js browser "p.getBoundingClientRect().y + ' ' + document.elementFromPoint(400, 300).id"))))

#-(and clysm (not clysm-native))
(deftest tab-leaves-the-page-before-going-round-and-stays-in-a-modal-dialog
  ;; as Chrome: after the last element, Tab leaves the page (for the
  ;; browser's own controls: the active element is the body), then goes
  ;; to the first one; Shift+Tab the same way back; in a modal dialog,
  ;; Tab goes round its elements only
  (let ((browser (open-test-browser
                  "<button id=a>a</button><dialog id=d><button id=d1>d1</button><input id=d2></dialog><button id=b>b</button>")))
    (flet ((tabs (n &optional shift)
             (format nil "~{~A~^ ~}"
                     (loop repeat n
                           collect (progn (press-key browser :tab :shift shift)
                                          (browser-js browser "document.activeElement.id || document.activeElement.localName"))))))
      (is-equal "a b body a b body a" (tabs 7))
      (is-equal "body b a body b" (tabs 5 t))
      (browser-js browser "d.showModal(); 1")
      (is-equal "d2 body d1 d2 body d1" (tabs 6))
      (is-equal "body d2 d1 body" (tabs 4 t)))))

#-(and clysm (not clysm-native))
(deftest workers-of-a-frame-end-with-its-window
  ;; the workers that a frame started are terminated when the window of
  ;; the frame goes: the frame is removed, or navigates to another document
  (let* ((browser (open-test-browser
                   "<iframe id=f srcdoc=\"<script>var w = new Worker('data:text/javascript,setInterval(() => postMessage(1), 1)'); w.onmessage = () => parent.n = (parent.n || 0) + 1</script>\"></iframe><iframe id=g srcdoc=\"<script>var w = new Worker('data:text/javascript,1')</script>\"></iframe>"))
         (window (clairn/browser::page-window (clairn/browser:browser-page browser))))
    (flet ((frame-workers (id)
             (let* ((e (clairn/dom:get-element-by-id (clairn/script:window-document window) id))
                    (w (getf (clairn/dom:node-plist e) :content-window)))
               (gethash :workers (clairn/script:window-data w)))))
      (let ((wf (frame-workers "f")) (wg (frame-workers "g")))
        (is-equal 1 (length wf))
        (is-equal 1 (length wg))
        (is-equal "true" (browser-js browser "String(n > 0)"))
        (browser-js browser "f.remove(); g.srcdoc = 'other'; 1")
        (clairn/browser::browser-run-loop browser)
        (is (clairn/script/worker::worker-terminated (first wf)))
        (is (clairn/script/worker::worker-terminated (first wg)))))))

#-(and clysm (not clysm-native))
(deftest element-scroll-methods-scroll-the-box
  ;; as Chrome: scrollTo, scroll and scrollBy of a scroll container take
  ;; (x, y) or {left, top}; the element gets a
  ;; scroll and a scrollend event in a task, once for several scrolls.
  ;; offsetTop does not change with the scroll
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=box style='width:300px;height:200px;overflow:auto'><div style='width:1000px;height:600px'></div><p id=inner style='margin:0;height:1400px'></p></div><div id=track style='display:flex;overflow-x:auto;width:300px'><div style='flex:0 0 300px;height:50px'>1</div><div style='flex:0 0 300px'>2</div><div style='flex:0 0 300px'>3</div></div><script>var log = []; box.onscroll = () => log.push('s' + box.scrollTop); box.onscrollend = () => log.push('e' + box.scrollTop)</script>")))
    (is-equal "400" (browser-js browser "box.scrollTo(0, 400), String(box.scrollTop)"))
    (is-equal "450" (browser-js browser "box.scrollBy(0, 50), String(box.scrollTop)"))
    (is-equal "10 0" (browser-js browser "box.scroll({top: 10}), box.scrollTop + ' ' + box.scrollLeft"))
    (is-equal "10 30" (browser-js browser "box.scrollTo({left: 30}), box.scrollTop + ' ' + box.scrollLeft"))
    (is-equal "1800 2000" (browser-js browser "box.scrollBy(0, 5000), box.scrollTop + ' ' + box.scrollHeight"))
    (is-equal "" (browser-js browser "log.join()"))
    ;; offsetTop is as if the box were not scrolled
    (is-equal "600" (browser-js browser "String(inner.offsetTop)"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "s1800,e1800" (browser-js browser "log.join()"))
    ;; across: the content of a flex box that overflows
    (is-equal "900 600" (browser-js browser "track.scrollBy({left: 600}), track.scrollWidth + ' ' + track.scrollLeft"))
    (is-equal "0" (browser-js browser "track.scrollBy(-600, 0), String(track.scrollLeft)"))))

#-(and clysm (not clysm-native))
(deftest smooth-scroll-of-the-page-takes-frames
  ;; as Chrome: behavior: 'smooth' (or scroll-behavior: smooth on the root
  ;; element) does not scroll at once: the page goes there in the frames
  ;; after, with a scroll event in each and a scrollend at the end.
  ;; 'instant' scrolls at once, and stops a smooth scroll
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:5000px'></div><script>var log = []; onscroll = () => log.push('s'); document.onscrollend = () => log.push('e' + scrollY)</script>")))
    (is-equal "0" (browser-js browser "scrollTo({top: 1000, behavior: 'smooth'}), String(scrollY)"))
    (clairn/browser::browser-wait browser 150)
    (is (< 0 (parse-integer (browser-js browser "String(scrollY)")) 1000))
    (clairn/browser::browser-run-loop browser)
    (is-equal "1000" (browser-js browser "String(scrollY)"))
    (let ((log (browser-js browser "log.join('')")))
      (is (> (length log) 5))
      (is-equal "se1000" (subseq log (- (length log) 6)))
      (is-equal 1 (count #\e log)))
    ;; scroll-behavior: smooth on the root element: scrollTo(x, y), scrollBy
    ;; and scrollTop too
    (is-equal "1000" (browser-js browser "document.documentElement.style.scrollBehavior = 'smooth', scrollTo(0, 3000), String(scrollY)"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "3000" (browser-js browser "String(scrollY)"))
    (is-equal "3000" (browser-js browser "document.documentElement.scrollTop = 2000, String(scrollY)"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "2000" (browser-js browser "String(scrollY)"))
    ;; as far as it goes
    (browser-js browser "scrollBy(0, 1e6)")
    (clairn/browser::browser-run-loop browser)
    (is-equal "true" (browser-js browser "String(scrollY == document.documentElement.scrollHeight - innerHeight)"))
    ;; an instant scroll stops it
    (browser-js browser "scrollTo({top: 0}); scrollTo({top: 100, behavior: 'instant'})")
    (is-equal "100" (browser-js browser "String(scrollY)"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "100" (browser-js browser "String(scrollY)"))))

#-(and clysm (not clysm-native))
(deftest smooth-scroll-of-a-scroll-container
  ;; as Chrome: a scroll container scrolls smoothly as behavior or its
  ;; scroll-behavior ask; scroll events as it goes, one scrollend at the end
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=box style='height:200px;overflow:auto'><div style='height:3000px'></div></div><script>var log = []; box.onscroll = () => log.push('s'); box.onscrollend = () => log.push('e' + box.scrollTop)</script>")))
    (is-equal "0" (browser-js browser "box.scrollTo({top: 800, behavior: 'smooth'}), String(box.scrollTop)"))
    (clairn/browser::browser-wait browser 150)
    (is (< 0 (parse-integer (browser-js browser "String(box.scrollTop)")) 800))
    (clairn/browser::browser-run-loop browser)
    (is-equal "800" (browser-js browser "String(box.scrollTop)"))
    (let ((log (browser-js browser "log.join('')")))
      (is (> (length log) 5))
      (is-equal "se800" (subseq log (- (length log) 5)))
      (is-equal 1 (count #\e log)))
    (is-equal "800" (browser-js browser "box.style.scrollBehavior = 'smooth', box.scrollTop = 100, String(box.scrollTop)"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "100" (browser-js browser "String(box.scrollTop)"))
    (is-equal "50" (browser-js browser "box.scrollBy({top: -50, behavior: 'instant'}), String(box.scrollTop)"))))

#-(and clysm (not clysm-native))
(deftest smooth-scroll-into-view-and-to-a-fragment
  ;; as Chrome: scrollIntoView({behavior: 'smooth'}) scrolls the scroll
  ;; containers and the page smoothly to where an instant one goes; a
  ;; fragment does as the scroll-behavior of the root element asks
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='height:1000px'></div><div id=box style='height:200px;overflow:auto'><div style='height:1000px'></div><p id=item style='margin:0;height:20px'>x</p><div style='height:1000px'></div></div><div style='height:2000px'></div><p id=far style='margin:0'>far</p><div style='height:2000px'></div>")))
    (flet ((state () (browser-js browser "box.scrollTop + ',' + scrollY")))
      (browser-js browser "item.scrollIntoView({behavior: 'smooth'})")
      (is-equal "0,0" (state))
      (clairn/browser::browser-run-loop browser)
      (is-equal "1000,1000" (state))
      (browser-js browser "scrollTo(0, 0); box.scrollTop = 0; item.scrollIntoView()")
      (is-equal "1000,1000" (state))
      (browser-js browser "scrollTo(0, 0); document.documentElement.style.scrollBehavior = 'smooth'; location.hash = '#far'")
      (is-equal "0,0" (browser-js browser "box.scrollTop = 0, state = box.scrollTop + ',' + scrollY"))
      (clairn/browser::browser-run-loop browser)
      (is-equal "0,3200" (state)))))

#-(and clysm (not clysm-native))
(deftest scroll-into-view-aligns-in-scroll-containers
  ;; as Chrome: scrollIntoView() scrolls the scroll containers around the
  ;; element and the page, aligned as block and inline ask (start and
  ;; nearest by default; false: the end), across too
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=list style='height:100px;overflow:auto'></div><div id=track style='display:flex;overflow-x:auto;width:300px'><div style='flex:0 0 300px;height:50px'>1</div><div style='flex:0 0 300px'>2</div><div style='flex:0 0 300px'>3</div></div><div id=far style='margin-left:3000px;width:100px;height:20px'></div><script>for (let i = 0; i < 60; i++) { const d = document.createElement('div'); d.id = 'it' + i; d.style.height = '20px'; list.append(d) }</script>")))
    (flet ((state () (browser-js browser "[list.scrollTop, track.scrollLeft, scrollX, scrollY].join()")))
      (browser-js browser "it40.scrollIntoView({block: 'nearest'})")
      (is-equal "720,0,0,0" (state))
      (browser-js browser "it5.scrollIntoView()")
      (is-equal "100,0,0,0" (state))
      (browser-js browser "it30.scrollIntoView({block: 'center'})")
      (is-equal "560,0,0,0" (state))
      (browser-js browser "it30.scrollIntoView(false)")
      (is-equal "520,0,0,0" (state))
      (browser-js browser "track.children[2].scrollIntoView({block: 'nearest'})")
      (is-equal "520,600,0,0" (state))
      (browser-js browser "track.children[1].scrollIntoView({block: 'nearest', inline: 'center'})")
      (is-equal "520,300,0,0" (state))
      ;; the page across: as far as the element is in view
      (browser-js browser "far.scrollIntoView({block: 'nearest'})")
      (is-equal "520,300,2300,0" (state)))))

#-(and clysm (not clysm-native))
(deftest fragment-scrolls-containers-and-across
  ;; as Chrome: going to a fragment scrolls the scroll container around
  ;; the target, and the page across when the target is not in view
  (let ((browser (open-test-browser
                  "<body style='margin:0'><a id=l1 href='#far'>far</a> <a id=l2 href='#inbox'>inbox</a><div id=box style='height:100px;overflow:auto'><div style='height:500px'></div><p id=inbox style='margin:0;height:20px'>in box</p><div style='height:500px'></div></div><div id=far style='margin-left:3000px;width:100px;height:20px'>far</div><div style='height:2000px'></div>")))
    (click-element browser "#l2")
    (is-equal "500 0" (browser-js browser "box.scrollTop + ' ' + scrollX"))
    (click-element browser "#l1")
    (is-equal "2300" (browser-js browser "String(scrollX)"))))

#-(and clysm (not clysm-native))
(deftest scroll-margin-and-padding-place-the-target
  ;; as Chrome: scrollIntoView() and fragments show the target's border box
  ;; grown by its scroll-margin (here from a :target rule, which matches
  ;; before the scroll), in the view less the scroll container's
  ;; scroll-padding (the page: the root element's)
  (let ((browser (open-test-browser
                  "<html style='scroll-padding-top:20px'><style>:target { scroll-margin-block-start: 98px }</style><body style='margin:0'><a id=l1 href='#h'>h</a><div style='height:1000px'></div><h2 id=h style='margin:0;height:20px'>h</h2><div id=box style='height:100px;overflow:auto;scroll-padding:5px 0 15px'><div style='height:500px'></div><p id=inbox style='margin:0;height:20px;scroll-margin:7px'>in box</p><div style='height:500px'></div></div><div style='height:3000px'></div>")))
    (flet ((js (source) (browser-js browser source)))
      (click-element browser "#l1")
      (is-equal "118 true 98px 98px"
                (js "[h.getBoundingClientRect().top, h.matches(':target'), getComputedStyle(h).scrollMarginBlockStart, getComputedStyle(h).scrollMarginTop].join(' ')"))
      ;; without :target, only the scroll-padding of the root
      (is-equal "0 false" (js "location.hash = '', scrollY + ' ' + h.matches(':target')"))
      (is-equal "20" (js "h.scrollIntoView(), String(h.getBoundingClientRect().top)"))
      (is-equal "488" (js "inbox.scrollIntoView(), String(box.scrollTop)"))
      (is-equal "442" (js "inbox.scrollIntoView(false), String(box.scrollTop)"))
      (is-equal "442" (js "inbox.scrollIntoView({block: 'nearest'}), String(box.scrollTop)"))
      (is-equal "0px 5px 0px 15px 7px"
                (js "[getComputedStyle(h).scrollMarginTop, getComputedStyle(box).scrollPadding, getComputedStyle(inbox).scrollMargin].join(' ')")))))

#-(and clysm (not clysm-native))
(deftest scroll-anchoring-keeps-the-content-in-view
  ;; as Chrome (CSS Scroll Anchoring): when content above the view grows
  ;; or shrinks, the page scrolls by as much; not at the top, not with
  ;; overflow-anchor: none, nor when the margin or padding around the
  ;; anchor changes (a suppression trigger).  scrollY sees it at once
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=tp></div><div id=wrap><div id=c></div></div><div style='height:5000px'></div><script>for (let i = 0; i < 50; i++) { const p = document.createElement('p'); p.id = 'q' + i; p.style.cssText = 'height:100px;margin:0'; c.append(p) }</script>")))
    (flet ((js (source) (browser-js browser source))
           (scroll () (round (clairn/browser:browser-scroll-y browser))))
      (is-equal "0" (js "tp.style.height = '100px', String(scrollY)"))
      (clairn/browser:browser-event browser '(:wheel 0 900))
      (clairn/browser/window::finish-user-scrolls browser)
      (is-equal 900 (scroll))
      (is-equal "1000" (js "tp.style.height = '200px', String(scrollY)"))
      (clairn/browser::browser-run-loop browser)
      (is-equal 1000 (scroll))
      ;; a timer: the window follows
      (js "setTimeout(() => { tp.style.height = '50px' }, 10)")
      (clairn/browser::browser-run-loop browser)
      (is-equal 850 (scroll))
      (is-equal "850 100" (js "scrollY + ' ' + q9.getBoundingClientRect().top"))
      ;; content removed above
      (is-equal "750" (js "q1.remove(), String(scrollY)"))
      ;; the margin of an element around the anchor changes: no adjustment
      (is-equal "750" (js "wrap.style.marginTop = '50px', String(scrollY)"))
      (is-equal "750" (js "document.body.style.overflowAnchor = 'none', tp.style.height = '150px', String(scrollY)"))
      (clairn/browser::browser-run-loop browser)
      (is-equal 750 (scroll)))))

#-(and clysm (not clysm-native))
(deftest scroll-anchoring-on-resize
  ;; as Chrome: when the window is resized, the paragraph at the top of
  ;; the view (its text: the anchor) stays there, though the text above
  ;; it wraps into more lines
  (let ((browser (open-test-browser
                  (format nil "<body style='margin:8px;font:16px sans-serif'>~{<p id=p~D>~A</p>~}"
                          (loop for i below 60
                                append (list i (format nil "Paragraph ~D~A" i
                                                       (apply (function clairn/util:concat)
                                                        (make-list 30 :initial-element " lorem ipsum")))))))))
    (clairn/browser:browser-event browser '(:wheel 0 3000))
    (clairn/browser/window::finish-user-scrolls browser)
    (let ((anchor (browser-js browser "(() => { for (const p of document.querySelectorAll('p')) if (p.getBoundingClientRect().bottom > 0) return p.id + ' ' + Math.round(p.getBoundingClientRect().top) })()")))
      (clairn/browser:browser-event browser '(:resize 500 600))
      (clairn/browser::browser-run-loop browser)
      (is (> (clairn/browser:browser-scroll-y browser) 3500))
      (is-equal anchor (browser-js browser (format nil "(p => p.id + ' ' + Math.round(p.getBoundingClientRect().top))(document.getElementById('~A'))"
                                                   (subseq anchor 0 (position #\Space anchor))))))))
#-(and clysm (not clysm-native))
(deftest scroll-anchoring-in-scroll-containers
  ;; as Chrome: a scroll container scrolled down keeps the content in its
  ;; view when content above it grows or goes (not at the top, not with
  ;; overflow-anchor: none on it or around the anchor, nor when the
  ;; margin of an element around the anchor in it changes; a change
  ;; outside it does not suppress); only in the block axis: a scroll
  ;; container scrolled sideways does not follow content that widens
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=box style='height:200px;width:300px;overflow:auto'><div id=tp></div><div id=c></div></div><div id=hb style='width:300px;height:100px;overflow:auto;white-space:nowrap'><span id=hl style='display:inline-block;width:0'></span><span id=hc></span></div><script>for (let i = 0; i < 50; i++) { const p = document.createElement('p'); p.style.cssText = 'height:100px;margin:0'; p.id = 'q' + i; c.append(p); const s = document.createElement('span'); s.style.cssText = 'display:inline-block;width:100px;height:20px'; hc.append(s) }</script>")))
    (flet ((js (source) (browser-js browser source)))
      (is-equal "0" (js "tp.style.height = '100px', String(box.scrollTop)"))
      (is-equal "1100 1000"
                (js "box.scrollTop = 1000, hb.scrollLeft = 1000, box.offsetTop, tp.style.height = '200px', hl.style.width = '100px', box.scrollTop + ' ' + hb.scrollLeft"))
      (is-equal "1000" (js "q1.remove(), String(box.scrollTop)"))
      (is-equal "1000" (js "c.style.marginTop = '50px', String(box.scrollTop)"))
      (is-equal "1100" (js "document.body.style.paddingTop = '30px', tp.style.height = '300px', String(box.scrollTop)"))
      (is-equal "1100" (js "box.style.overflowAnchor = 'none', tp.style.height = '100px', String(box.scrollTop)"))
      (is-equal "1100" (js "box.style.overflowAnchor = '', box.offsetTop, c.style.overflowAnchor = 'none', tp.style.height = '50px', String(box.scrollTop)"))
      ;; the adjustment is a scroll of the container: a scroll event
      (js "c.style.overflowAnchor = '', box.offsetTop, window.n = 0, box.onscroll = () => n++, tp.style.height = '150px', box.offsetTop")
      (clairn/browser::browser-run-loop browser)
      (is-equal "1 1200" (js "n + ' ' + box.scrollTop")))))

(defparameter *png-20x20*
  "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAABQAAAAUCAIAAAAC64paAAAAG0lEQVR4nGP4z8BANiJf56jmUc2jmkc1U0UzADHNjoAymaoJAAAAAElFTkSuQmCC")

#-(and clysm (not clysm-native))
(deftest images-report-load-error-and-natural-size
  ;; as Chrome: an image of the HTML fires load or error (they fired
  ;; nothing), the handler of the attribute runs before a listener added
  ;; later, the window's load waits for the images, a broken image set by
  ;; a script fires error (it fired load), and the natural size is that of
  ;; the image (it was 0)
  (let ((browser (open-test-browser
                  (format nil "<img id=a src='~A' onload=\"L('a-load')\"><img id=m src='data:image/png;base64,AAAA' onerror=\"L('m-err')\"><script>var log = []; function L(s) { log.push(s) } a.addEventListener('load', () => L('a-listener')); addEventListener('load', () => L('win:' + a.complete + m.complete)); var n = new Image(); n.onload = () => L('n-load'); n.onerror = () => L('n-err'); n.src = 'data:image/png;base64,AAAA'; L('n:' + n.complete)</script>"
                          *png-20x20*))))
    (let ((log (browser-js browser "log.join(' ')")))
      (is (search "a-load a-listener" log))
      (is (search "m-err" log))
      (is (search "n-err" log))
      (is (not (search "n-load" log)))
      (is (search "n:false" log))
      ;; the window's load after the images of the document
      (is (< (search "a-listener" log) (search "win:truetrue" log)))
      (is (< (search "m-err" log) (search "win:" log))))
    (is-equal "20 20 0" (browser-js browser "a.naturalWidth + ' ' + a.naturalHeight + ' ' + m.naturalWidth"))
    (browser-js browser "var r = []; a.decode().then(() => r.push('ok')); m.decode().catch(e => r.push(e.name)); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "ok,EncodingError" (browser-js browser "r.join()"))))

#-(and clysm (not clysm-native))
(deftest lazy-images-wait-to-come-near-the-viewport
  ;; as Chrome: an image with loading=lazy is fetched when it comes within
  ;; 1250px of the viewport (they were all fetched at once); until then it
  ;; is not complete, fires nothing and shows nothing (not its alt text); one
  ;; that is not in the document is not fetched; one made eager is fetched;
  ;; its decode() waits
  (let ((browser (open-test-browser
                  (format nil "<img id=a loading=lazy src='~A' onload=\"L('a')\"><div style='height:5000px'></div><img id=b loading=lazy alt='some words' src='~A' onload=\"L('b')\"><div style='height:5000px'></div><img id=c loading=lazy src='~A' onload=\"L('c')\"><div style='height:5000px'></div><script>var log = []; function L(s) { log.push(s) } var n = new Image(); n.loading = 'lazy'; n.onload = () => L('n'); n.src = a.src</script>"
                          *png-20x20* *png-20x20* *png-20x20*))))
    (clairn/browser::browser-run-loop browser)
    (is-equal "a|true false false false|20 0 0"
              (browser-js browser "log.join() + '|' + [a, b, c, n].map(i => i.complete).join(' ') + '|' + [a, b, c].map(i => i.getBoundingClientRect().width).join(' ')"))
    ;; decode() of a lazy image waits for it to load (it is not rejected)
    (browser-js browser "var d = []; b.decode().then(() => d.push('ok'), e => d.push(e.name)); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "" (browser-js browser "d.join()"))
    (clairn/browser:browser-event browser '(:wheel 0 4000))
    (clairn/browser::browser-run-loop browser)
    (is-equal "ok" (browser-js browser "d.join()"))
    (is-equal "a,b|true true false|20 20 0"
              (browser-js browser "log.join() + '|' + [a, b, c].map(i => i.complete).join(' ') + '|' + [a, b, c].map(i => i.getBoundingClientRect().width).join(' ')"))
    (browser-js browser "c.loading = 'eager'; 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "a,b,c 20" (browser-js browser "log.join() + ' ' + c.getBoundingClientRect().width"))))

#-(and clysm (not clysm-native))
(deftest lazy-frames-wait-to-come-near-the-viewport
  ;; as Chrome: an iframe with loading=lazy loads when it comes within
  ;; 2500px of the viewport (it loaded at once); until then its window
  ;; shows about:blank and the window's load does not wait for it; one
  ;; with display:none does not load; one made eager loads
  (let ((browser (open-test-browser
                  "<body style='margin:0;height:20000px'><script>var log = []; function L(s) { log.push(s) }</script><iframe id=a loading=lazy src='data:text/html,a' onload=\"L('a')\"></iframe><iframe id=n loading=lazy src='data:text/html,n' style='display:none' onload=\"L('n')\"></iframe><iframe id=b loading=lazy src='data:text/html,b' style='position:absolute;top:6000px' onload=\"L('b')\"></iframe><iframe id=c loading=lazy src='data:text/html,c' style='position:absolute;top:15000px' onload=\"L('c')\"></iframe><script>L('len' + frames.length + ':' + b.contentWindow.location.href); addEventListener('load', () => L('load'))</script></body>")))
    (clairn/browser::browser-run-loop browser)
    (is-equal "len4:about:blank,a|true" (browser-js browser "log.filter(s => s != 'load').join() + '|' + log.includes('load')"))
    (clairn/browser:browser-event browser '(:wheel 0 4000))
    (clairn/browser::browser-run-loop browser)
    (is-equal "len4:about:blank,a,b" (browser-js browser "log.filter(s => s != 'load').join()"))
    (browser-js browser "c.loading = 'eager'; 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "len4:about:blank,a,b,c" (browser-js browser "log.filter(s => s != 'load').join()"))
    (is-equal "b" (frame-js browser "b" "document.body.textContent"))))

#-(and clysm (not clysm-native))
(deftest text-and-images-are-shown-as-chrome-shows-them
  ;; as Chrome: a text response is shown in a <pre>, as it is (its tags
  ;; were parsed as HTML), and an image alone in the middle of the
  ;; viewport (its bytes were shown as text)
  (let ((browser (open-test-browser "<p>a</p>")))
    (clairn/browser:browser-navigate browser "data:text/plain,line1 <b>not bold</b>")
    (clairn/browser::browser-run-loop browser)
    (is-equal "<pre style=\"word-wrap: break-word; white-space: pre-wrap;\">line1 &lt;b&gt;not bold&lt;/b&gt;</pre> 0"
              (browser-js browser "document.body.innerHTML + ' ' + document.getElementsByTagName('b').length"))
    (clairn/browser:browser-navigate browser "data:application/json,{\"a\":1}")
    (clairn/browser::browser-run-loop browser)
    (is-equal "{\"a\":1}" (browser-js browser "document.querySelector('pre').textContent"))
    (clairn/browser:browser-navigate browser *png-20x20*)
    (clairn/browser::browser-run-loop browser)
    (is-equal "20 390 272"
              (browser-js browser "var i = document.images[0], r = i.getBoundingClientRect(); i.naturalWidth + ' ' + r.left + ' ' + r.top"))))

#-(and clysm (not clysm-native))
(deftest frames-are-drawn-also-in-shadow-trees
  ;; the window draws the document of a frame when it has loaded (the page
  ;; was not painted again for it), and that of a frame in a shadow tree
  ;; (it was not loaded: MDN's examples are in such frames)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><iframe style='border:0;width:100px;height:100px;display:block' srcdoc=\"<body style='margin:0;background:red'>\"></iframe><div id=h></div><script>h.attachShadow({mode: 'open'}).innerHTML = '<iframe style=\"border:0;width:100px;height:100px;display:block\" srcdoc=\"<body style=background:lime>\"></iframe>'</script>")))
    (is-equal #xFF0000 (window-pixel browser 50 50))
    (is-equal #x00FF00 (window-pixel browser 50 150))
    (is-equal "lime" (browser-js browser "h.shadowRoot.querySelector('iframe').contentDocument.body.style.background"))))

#-(and clysm (not clysm-native))
(deftest a-click-on-a-range-sets-its-value
  ;; as Chrome: a press on the track of a range field takes the value
  ;; there (the 16 px thumb moves between the ends), with input and
  ;; change; a press on the thumb leaves it
  (let ((browser (open-test-browser "<body style='margin:0'><input type=range id=r min=0 max=100 value=50 style='margin:0'><script>var log = []; r.oninput = () => log.push('input'); r.onchange = () => log.push('change');</script>")))
    (flet ((click-at (fraction)
             (let ((y (+ +view-top+ 8)))
               (clairn/browser:browser-event browser (list :mouse-down (round (* 129 fraction)) y 1))
               (clairn/browser:browser-event browser (list :mouse-up (round (* 129 fraction)) y 1))
               (clairn/browser::browser-run-loop browser))))
      (is-equal "129" (browser-js browser "String(r.getBoundingClientRect().width)"))
      (click-at 1/4)
      (is-equal "21 input,change" (browser-js browser "r.value + ' ' + log.join()"))
      (click-at 0.03)
      (is-equal "0" (browser-js browser "r.value"))
      (browser-js browser "log = []")
      (click-at 0.08)                   ; on the thumb
      (is-equal "0 " (browser-js browser "r.value + ' ' + log.join()")))))
;;; ---- the mouse: press, move, release

#-(and clysm (not clysm-native))
(deftest press-and-release-are-separate
  ;; the press gives pointerdown and mousedown; moving with the button held
  ;; gives pointermove and mousemove with buttons 1; the release gives
  ;; pointerup, mouseup and the click, at the nearest common ancestor of
  ;; where it was pressed and released (as Chrome).  (The whole sequence
  ;; came with the press.)
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><div id=p style='height:200px'><div id=a style='height:50px'>a</div><div id=b style='height:50px'>b</div></div><script>log = []; for (const t of ['pointerdown', 'mousedown', 'pointermove', 'mousemove', 'pointerup', 'mouseup', 'click']) addEventListener(t, e => log.push(t + ':' + e.target.id + ':' + e.buttons))</script>"
                '("mouse-move 10 60" "eval log.splice(0).join(' ')"
                  "mouse-down 10 60" "eval log.splice(0).join(' ')"
                  "mouse-move 10 110" "eval log.splice(0).join(' ')"
                  "mouse-up 10 110" "eval log.splice(0).join(' ')"))))
    (is-equal '("pointermove:a:0 mousemove:a:0"
                "pointerdown:a:1 mousedown:a:1"
                "pointermove:b:1 mousemove:b:1"
                "pointerup:b:0 mouseup:b:0 click:p:0")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest drag-command-and-pointer-capture
  ;; drag X1 Y1 X2 Y2; an element that captures the pointer gets the moves
  ;; and the release, and gotpointercapture and lostpointercapture
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><div id=a style='height:50px'>a</div><div id=b style='height:50px'>b</div><script>log = []; a.onpointerdown = e => a.setPointerCapture(e.pointerId); for (const t of ['gotpointercapture', 'lostpointercapture', 'pointerup', 'click']) addEventListener(t, e => log.push(t + ':' + e.target.id)); b.onpointermove = () => log.push('b moved'); a.onpointermove = e => log.push('a moved ' + e.buttons + ' ' + a.hasPointerCapture(1))</script>"
                '("drag 10 46 10 116" "eval log.join(' ')"))))
    (is (member "a moved 0 false gotpointercapture:a a moved 1 true a moved 1 true a moved 1 true a moved 1 true a moved 1 true pointerup:a lostpointercapture:a click:a"
                lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest dragging-the-thumb-of-a-scroll-bar-scrolls
  ;; the thumb of the page's scroll bar follows the pointer, and so does
  ;; the one that a scroll container paints; the page gets no click
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><div id=box style='margin-top:100px;width:300px;height:200px;overflow:auto'><div style='height:1000px'>in</div></div><div style='height:3000px'></div><script>clicks = 0; onclick = () => clicks++; scrolls = 0; box.onscroll = () => scrolls++</script>"
                ;; the page: 3300 px in 564, the thumb 96 px tall from 36: 220 px
                ;; of the 468 it moves along
                '("drag 795 50 795 270" "print-scroll" "eval clicks"
                  "eval scrollTo(0, 0)"
                  ;; the box: 1000 px in 200 (from y 136 in the window), its
                  ;; thumb 40 px at x 293 to 298
                  "drag 295 140 295 220" "eval box.scrollTop + ' ' + clicks + ' ' + (scrolls > 0)"))))
    (is (member "scroll 1287 of 2736" lines :test #'string=))
    (is (member "0" lines :test #'string=))
    (is (member "400 0 true" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest dragging-over-text-selects-it
  ;; as Chrome: a drag selects the text from where it was pressed to where
  ;; the pointer is (getSelection(), its text as rendered, selectionchange,
  ;; the highlight); Shift+click extends it; a double click selects a word
  ;; and dragging on goes by words; a press where there is no text below
  ;; the content puts the caret at the nearest text
  (let* ((url "data:text/html,<body style='margin:0;font:16px sans-serif'><p id=p>hello   world here</p><p id=q>second line</p><button id=b>btn</button><script>n=0; document.onselectionchange = () => n++</script>")
         (lines (script-output
                 url
                 '("drag 10 50 80 50"
                   "eval getSelection().toString() + '|' + (n > 0) + '|' + getSelection().type + '|' + getSelection().anchorOffset + '|' + getSelection().focusOffset + '|' + getSelection().direction"
                   "click 300 300"
                   "eval JSON.stringify(getSelection().toString()) + getSelection().type + getSelection().anchorNode.nodeName + getSelection().anchorOffset"
                   "drag 80 50 10 50"
                   "eval getSelection().toString() + '|' + getSelection().anchorOffset + '|' + getSelection().focusOffset + '|' + getSelection().direction"
                   "click 300 300" "drag 30 50 40 90" "eval JSON.stringify(getSelection().toString())"
                   "mouse-down 60 90 shift" "mouse-up 60 90 shift"
                   "eval JSON.stringify(getSelection().toString())"
                   "click 300 300" "mouse-down 60 50" "mouse-up 60 50"
                   "mouse-down 60 50 count=2" "mouse-up 60 50 count=2"
                   "eval JSON.stringify(getSelection().toString()) + getSelection().type"
                   "mouse-down 60 50" "mouse-up 60 50" "mouse-down 60 50 count=2"
                   "mouse-move 100 70" "mouse-move 30 90" "mouse-up 30 90"
                   "eval JSON.stringify(getSelection().toString())")))
         (browser (open-test-browser
                   "<body style='margin:0;font:16px sans-serif'><p style='margin:0'>hello world</p>")))
    (is-equal '("ello world|true|Range|1|13|forward"
                "\"\"Caret#text3"
                "ello world|13|1|backward"
                "\"o world here\\n\\nsecon\""
                "\"o world here\\n\\nsecond l\""
                "\"world\"Range"
                "\"world here\\n\\nsecond\"")
              (remove-if (lambda (l) (or (string= l "") (search "screenshot" l))) lines))
    ;; the highlight
    (is-equal #xFFFFFF (window-pixel browser 60 2))
    (clairn/browser:browser-event browser (list :mouse-down 2 46 1 1))
    (clairn/browser:browser-event browser (list :mouse-move 200 46))
    (clairn/browser:browser-event browser (list :mouse-up 200 46 1))
    (is (/= #xFFFFFF (window-pixel browser 60 2)))))

(deftest dragging-over-text-asks-for-a-frame
  ;; each move that changes the selection asks for a frame (its highlight)
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:16px sans-serif'><p style='margin:0'>hello world and more text</p>")))
    (clairn/browser:browser-event browser (list :mouse-down 2 (+ 6 (clairn/browser::browser-view-top browser)) 1))
    (is (clairn/browser:browser-event browser (list :mouse-move 60 (+ 6 (clairn/browser::browser-view-top browser)))))
    (is (clairn/browser:browser-event browser (list :mouse-move 120 (+ 6 (clairn/browser::browser-view-top browser)))))))

#-(and clysm (not clysm-native))
(deftest dragging-a-range-sets-its-value
  ;; as Chrome: the value follows the pointer on the steps (input each
  ;; time), the field keeps the pointer when it leaves it, and change
  ;; comes with the release
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><input type=range id=r value=50 style='margin:0;width:216px;height:20px'><input type=range id=s min=0 max=10 step=2 value=4 style='margin:0;width:216px;height:20px'><script>log = []; for (const t of ['input', 'change', 'click', 'mouseup', 'pointermove']) addEventListener(t, e => { if (t != 'pointermove' || e.buttons) log.push(t + ':' + e.target.value) })</script>"
                '("mouse-move 108 46" "mouse-down 108 46" "mouse-move 133 46" "mouse-move 158 46"
                  "mouse-move 300 46" "mouse-move 160 46" "mouse-up 160 46"
                  "eval log.splice(0).join(' ') + ' | ' + r.value"
                  "mouse-move 304 46" "mouse-down 304 46" "mouse-move 330 46" "mouse-up 330 46"
                  "eval log.splice(0).join(' ') + ' | ' + s.value"))))
    (is (member "pointermove:50 input:63 pointermove:63 input:75 pointermove:75 input:100 pointermove:100 input:76 mouseup:76 change:76 click:76 | 76"
                lines :test #'string=))
    (is (member "pointermove:4 input:6 mouseup:6 change:6 click:6 | 6" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest other-buttons-and-modifier-keys
  ;; as Chrome on Linux: the right button gives contextmenu with the press
  ;; and auxclick with the release; the middle button auxclick, and a link
  ;; is not followed (the application may open it in a new browsing
  ;; context: with Ctrl too, the application's tests); the modifier keys are
  ;; on the events
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><a id=a href='%23x' style='display:block;height:50px'>link</a><div id=d style='height:50px'>div</div><script>log = []; for (const t of ['pointerdown', 'mousedown', 'contextmenu', 'pointerup', 'mouseup', 'click', 'auxclick']) addEventListener(t, e => log.push(t + ':' + e.target.id + ':' + e.button + ':' + e.buttons + (e.ctrlKey ? 'C' : '') + (e.shiftKey ? 'S' : '') + (e.altKey ? 'A' : '') + (e.metaKey ? 'M' : ''))); d.oncontextmenu = e => e.preventDefault()</script>"
                '("mouse-down 10 60 right" "mouse-up 10 60 right" "eval log.splice(0).join(' ')"
                  "mouse-down 10 60 middle" "mouse-up 10 60 middle"
                  "eval log.splice(0).join(' ') + ' ' + location.hash"
                  "mouse-down 10 110 ctrl shift alt" "mouse-up 10 110 ctrl shift alt"
                  "eval log.splice(0).join(' ')"
                  "click 10 60" "eval location.hash"))))
    (is-equal '("pointerdown:a:2:2 mousedown:a:2:2 contextmenu:a:2:2 pointerup:a:2:0 mouseup:a:2:0 auxclick:a:2:0"
                "pointerdown:a:1:4 mousedown:a:1:4 pointerup:a:1:0 mouseup:a:1:0 auxclick:a:1:0 "
                "pointerdown:d:0:1CSA mousedown:d:0:1CSA pointerup:d:0:0CSA mouseup:d:0:0CSA click:d:0:0CSA"
                "#x")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest copy-the-selection-and-select-all
  ;; Ctrl+C copies what was selected with the mouse (as Chrome), Ctrl+V
  ;; pastes it into the focused field; Ctrl+A outside a field selects the page
  (let ((lines (script-output
                "data:text/html,<body style='margin:0;font:16px sans-serif'><p id=p style='margin:0'>hello world</p><input id=t><script>log = []; addEventListener('copy', e => log.push('copy:' + e.target.id))</script>"
                '("drag 2 46 40 46" "key Ctrl+C" "focus-on #t" "key Ctrl+V"
                  "eval log.join() + ' ' + t.value"
                  "eval document.activeElement.blur(); 1" "key Ctrl+A"
                  "eval JSON.stringify(getSelection().toString())"))))
    ;; (the space after "hello" is selected: the drag ends after it)
    (is (member "copy:p hello " lines :test #'string=))
    ;; (Chrome: the p gives two line breaks before the input)
    (is (member "\"hello world\\n\\n\"" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest inner-text-puts-the-line-break-of-a-block-in-a-cell-before-the-tab
  ;; as Chrome (note.com's link cards): the line break after a block at
  ;; the end of a table cell comes before the tab between the cells
  (let ((browser (open-test-browser
                  "<div id=a><div style='display:table'><a style='display:table-cell'><strong style='display:block'>T</strong><em style='display:block'>u.com</em></a><a style='display:table-cell'></a></div></div><div id=c><span style='display:table-cell'><div>m</div></span><span style='display:table-cell'>n</span>after</div>")))
    (is-equal "[\"T\\nu.com\\n\\t\",\"m\\n\\tnafter\"]"
              (browser-js browser "JSON.stringify([a.innerText, c.innerText])"))))

#-(and clysm (not clysm-native))
(deftest inner-text-line-breaks-of-p-and-table-rows
  ;; as Chrome (and the spec): a p asks for two line breaks before it too;
  ;; a row that is not the last of its table gives a line feed of its own,
  ;; not merged with that of a block at its end; row groups give none
  (let ((browser (open-test-browser
                  "<div id=a><div>x</div><table><tr><td><p>x</p></td><td>y</td><td><div>z</div></td></tr><tr><td>1</td><td></td><td>3</td></tr></table><div>after</div></div><div id=b><div>a</div><p>b</p>c</div><div id=c><table><tbody><tr><td>r1</td></tr></tbody><tbody><tr><td>r2</td></tr></tbody></table></div>")))
    (is-equal "[\"x\\n\\nx\\n\\n\\ty\\t\\nz\\n\\n1\\t\\t3\\nafter\",\"a\\n\\nb\\n\\nc\",\"r1\\nr2\"]"
              (browser-js browser "JSON.stringify([a.innerText, b.innerText, c.innerText])"))))

#-(and clysm (not clysm-native))
(deftest select-all-line-breaks-as-chrome
  ;; the text of a selection has the line breaks of Chrome, not those of
  ;; innerText: a block gives one before it (a p too) and a p two after
  ;; it; a line break is not doubled after a <br>; the end of the page
  ;; leaves out a last <br> or preserved line break, and a selection that
  ;; ends at the start of a text keeps the line breaks before it
  (let ((lines (script-output
                "data:text/html,<h1>T</h1><div>x</div><p id=a>a</p><div>b<br></div><blockquote>q</blockquote>c<br><pre>p%0A%0A</pre><p id=b>z</p><p id=c>w</p>"
                '("key Ctrl+A" "eval JSON.stringify(getSelection().toString())"
                  "eval getSelection().setBaseAndExtent(a.firstChild, 0, c.firstChild, 0); JSON.stringify(getSelection().toString())"
                  "eval getSelection().setBaseAndExtent(b.firstChild, 0, document.body, document.body.childNodes.length); JSON.stringify(getSelection().toString())"))))
    (is-equal '("\"T\\nx\\na\\n\\nb\\nq\\nc\\np\\n\\nz\\n\\nw\""
                "\"a\\n\\nb\\nq\\nc\\np\\n\\nz\\n\\n\""
                "\"z\\n\\nw\"")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest selection-text-keeps-a-space-after-content-at-its-start
  ;; as Chrome: a selection from the space at the start of a text node
  ;; keeps it when content comes before it in its line, not when a space
  ;; or the start of the block does
  (let ((browser (open-test-browser
                  "<div id=a><span>ab</span><span>ww</span> same</div><div id=b><span>ab </span> same</div><div id=c> same</div><div id=d><img width=5 height=5> x</div>")))
    (is-equal "[\" same\",\"same\",\"same\",\" x\",\"ww same\"]"
              (browser-js browser "var s = getSelection(), out = []; for (var e of [a, b, c]) { s.setBaseAndExtent(e.lastChild, 0, e.lastChild, 5); out.push(s.toString()) } s.setBaseAndExtent(d.lastChild, 0, d.lastChild, 2); out.push(s.toString()); s.setBaseAndExtent(a.childNodes[1].firstChild, 0, a.lastChild, 5); out.push(s.toString()); JSON.stringify(out)"))))

#-(and clysm (not clysm-native))
(deftest pressing-and-dragging-in-a-text-field
  ;; as Chrome: the caret goes where the field is pressed (not to the
  ;; end), a drag selects (selectionchange at the field), a double click
  ;; selects a word, in a textarea across lines; the selection is painted
  (let ((lines (script-output
                "data:text/html,<body style='margin:0;font:16px sans-serif'><input id=t value='hello world again' style='margin:0;width:300px;font:16px sans-serif;padding:0 2px;border:1px solid'><br><textarea id=ta style='margin:0;width:300px;height:60px;font:16px sans-serif'>first line%0Asecond line</textarea><script>n = 0; t.addEventListener('selectionchange', () => n++)</script>"
                '("click 40 46" "eval t.selectionStart + ',' + t.selectionEnd"
                  "drag 10 46 80 46"
                  "eval t.selectionStart + ',' + t.selectionEnd + ',' + t.selectionDirection + ',' + (n > 0)"
                  "mouse-down 60 46" "mouse-up 60 46" "mouse-down 60 46 count=2"
                  "mouse-up 60 46 count=2" "eval t.selectionStart + ',' + t.selectionEnd"
                  "drag 20 70 40 90"
                  "eval ta.selectionStart + ',' + ta.selectionEnd"))))
    (is-equal '("5,5" "1,10,forward,true" "6,11" "3,15")
              (remove "" lines :test #'string=)))
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:16px sans-serif'><input id=t value='hello world' style='margin:0;width:300px;font:16px sans-serif'>")))
    (clairn/browser:browser-event browser '(:mouse-down 4 46 1 1))
    (clairn/browser:browser-event browser '(:mouse-move 70 46))
    (clairn/browser:browser-event browser '(:mouse-up 70 46 1))
    (is (/= #xFFFFFF (window-pixel browser 30 4)))))

#-(and clysm (not clysm-native))
(deftest a-text-field-scrolls-to-its-caret
  ;; as Chrome: a value wider than the field scrolls it as little as shows
  ;; the caret (no further than the end of the text), Home goes
  ;; back to the start, a press finds the character under the scrolled
  ;; text, and the field shows the start again when it loses the focus
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><input id=t style='margin:0;width:100px;font:16px sans-serif;padding:0;border:1px solid'>"
                '("click-on #t" "type the quick brown fox jumps over"
                  "eval (t.scrollLeft > 0) + ',' + (t.scrollLeft === t.scrollWidth - t.clientWidth)"
                  "key Home" "eval t.scrollLeft" "key End" "key Left" "key Left"
                  "eval t.scrollLeft === t.scrollWidth - t.clientWidth"
                  "click 100 10" "eval t.selectionStart >= t.value.length - 2"
                  "eval t.blur(), t.scrollLeft"))))
    (is-equal '("true,true" "0" "true" "true" "0")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest up-and-down-in-a-textarea-go-by-the-lines-as-drawn
  ;; as Chrome: Up and Down go to the row above or below (a line that
  ;; wraps has several), nearest to the x where the moves began; at the end
  ;; of a row that wraps the caret stays on that row (it is drawn there)
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><textarea id=ta cols=10 rows=10 style='margin:0;font:16px monospace'>aaaa bbbb cccc dd%0A%0Aeeeeee ffffff gg</textarea>"
                '("click-on #ta" "key Ctrl+End"
                  "key Up" "eval ta.selectionStart" "key Up" "eval ta.selectionStart"
                  "key Up" "eval ta.selectionStart" "key Up" "eval ta.selectionStart"
                  "key Up" "eval ta.selectionStart"
                  "key Down" "eval ta.selectionStart" "key Down" "eval ta.selectionStart"
                  "key Down" "eval ta.selectionStart" "key Down" "eval ta.selectionStart"
                  "key Down" "eval ta.selectionStart"
                  "key Shift+Up" "eval ta.selectionStart + ',' + ta.selectionEnd"))))
    (is-equal '("26" "18" "17" "9" "0" "17" "18" "26" "35" "35" "26,35")
              (remove "" lines :test #'string=)))
  (let* ((browser (open-test-browser
                   "<body style='margin:0'><textarea id=t cols=10 style='margin:0;border:0;padding:0;font:16px monospace'>aaaa bbbb cccc dd%0A%0Aeeeeee ffffff gg</textarea>"))
         (field (clairn/dom:get-element-by-id
                 (clairn/browser::page-document (clairn/browser:browser-page browser)) "t")))
    (browser-js browser "t.focus(); t.setSelectionRange(35, 35)")
    (clairn/browser:browser-event browser '(:key :up))
    (clairn/browser::browser-run-loop browser)
    (is-equal "26" (browser-js browser "String(t.selectionStart)"))
    ;; (at the end of the row of "eeeeee ", not at the start of the next)
    (destructuring-bind (x y w h)
        (clairn/layout:control-caret-rect field (clairn/script:control-value field) 26)
      (declare (ignore w h))
      (destructuring-bind (x5 y5 w5 h5)
          (clairn/layout:control-caret-rect field (clairn/script:control-value field) 35)
        (declare (ignore w5 h5))
        (is (> x (/ x5 2)))
        (is (< y y5))))))

#-(and clysm (not clysm-native))
(deftest a-textarea-scrolls-to-its-caret
  ;; as Chrome: typing and the arrow keys scroll a textarea as little as
  ;; shows the caret in its padding box (not when it shows it already);
  ;; scrolling it away from the caret stays until the caret moves
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><textarea id=ta rows=2 style='margin:0;font:16px/30px monospace;padding:5px'></textarea>"
                '("click-on #ta" "type 1" "key Return" "type 2" "key Return" "type 3"
                  "key Return" "type 4" "key Return" "type 5" "eval ta.scrollTop"
                  "key Up" "eval ta.scrollTop" "key Up" "eval ta.scrollTop"
                  "key Up" "eval ta.scrollTop" "key Up" "eval ta.scrollTop"
                  "key Down" "eval ta.scrollTop" "key Down" "eval ta.scrollTop"
                  "eval ta.scrollTop = 50, ta.scrollTop" "type x" "eval ta.scrollTop"
                  "eval ta.scrollTop = 0, ta.style.color = 'red', ta.offsetHeight, ta.scrollTop"
                  "key Left" "eval ta.scrollTop"))))
    (is-equal '("82" "82" "68" "38" "8" "8" "22" "50" "50" "0" "22")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest home-and-end-in-a-textarea-go-to-the-ends-of-the-rows-as-drawn
  ;; as Chrome: Home and End go to the start and the end of the row as it
  ;; is drawn (a line that wraps has several); at the end of a row that
  ;; wraps the caret stays on that row
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><textarea id=ta cols=10 style='font:16px monospace'>aaaa bbbb cccc dd</textarea>"
                '("click-on #ta" "key Ctrl+Home" "key End" "eval ta.selectionStart"
                  "key Home" "eval ta.selectionStart"
                  "key Down" "key Home" "eval ta.selectionStart"
                  "key End" "eval ta.selectionStart"
                  "key Up" "eval ta.selectionStart"
                  "key End" "key Shift+Home" "eval ta.selectionStart + ',' + ta.selectionEnd"
                  "key Ctrl+Home" "key End" "type X" "eval ta.value"))))
    (is-equal '("10" "0" "10" "17" "7" "0,10" "aaaa bbbb Xcccc dd")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest the-keys-in-contenteditable-go-by-the-lines-as-drawn
  ;; as Chrome: Up and Down go to the line above or below as drawn (the
  ;; x where they began is kept; from the last line to the end), Home and
  ;; End to the ends of the line as drawn, Ctrl+Left and Ctrl+Right by
  ;; words (the end of a block is a stop of its own), Ctrl+End to the end
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><div id=e contenteditable style='width:100px;font:16px monospace'>aaaa bbbb cccc dd<div><br></div><div>ee <b>ff</b> gg.hh, ii</div></div><script>function P(){var s=getSelection();var n=s.focusNode;return (n.nodeType==3?n.data.slice(0,2):n.nodeName)+':'+s.focusOffset}</script>"
                '("click-on #e" "key Ctrl+Home"
                  "key Down" "eval P()" "key Down" "eval P()" "key Down" "eval P()"
                  "key Down" "eval P()" "key Down" "eval P()"
                  "key Up" "eval P()" "key Up" "eval P()" "key Up" "eval P()"
                  "key Ctrl+Home" "key Right" "key Right" "key Down" "eval P()"
                  "key Down" "eval P()" "key Down" "eval P()"
                  "key Ctrl+Home" "key Ctrl+Right" "eval P()" "key Ctrl+Right" "eval P()"
                  "key Ctrl+Right" "eval P()" "key Ctrl+Right" "eval P()"
                  "key Ctrl+Right" "eval P()" "key Ctrl+Right" "eval P()"
                  "key Ctrl+Right" "eval P()" "key Ctrl+Right" "eval P()"
                  "key Ctrl+Right" "eval P()"
                  "key Ctrl+Left" "eval P()" "key Ctrl+Left" "eval P()"
                  "key Ctrl+Left" "eval P()" "key Ctrl+Left" "eval P()"
                  "key Ctrl+Home" "key End" "eval P()" "key Home" "eval P()"
                  "key Down" "key End" "eval P()"
                  "key Ctrl+End" "eval P()" "key Shift+Ctrl+Left"
                  "eval getSelection().toString()"))))
    (is-equal '("aa:10" "DIV:0" "ee:0" " g:8" " g:10" "ee:0" "DIV:0" "aa:10"
                "aa:12" "DIV:0" "ee:2"
                "aa:4" "aa:9" "aa:14" "aa:17" "DIV:0" "ee:0" "ee:2" "ff:2" " g:3"
                " g:1" "ee:3" "ee:0" "DIV:0"
                "aa:10" "aa:0" "aa:17" " g:10" "ii")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest contenteditable-draws-its-caret
  ;; the caret of a focused contenteditable is a line 1px wide in its
  ;; caret-color; at the end of a line that wraps it is drawn there; in an
  ;; empty one (clicked) at the start of its content
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=e contenteditable style='width:100px;font:16px monospace;outline:none;color:blue;caret-color:red'>aaaa bbbb cccc</div><div id=f contenteditable style='margin-top:10px;font:16px monospace;outline:none;caret-color:red;height:30px'></div>")))
    (browser-js browser "e.focus(); getSelection().collapse(e.firstChild, 0)")
    (clairn/browser::browser-run-loop browser)
    (is-equal #xFF0000 (window-pixel browser 0 8))
    (clairn/browser:browser-event browser '(:key :end))
    (clairn/browser::browser-run-loop browser)
    (is-equal "10" (browser-js browser "String(getSelection().focusOffset)"))
    (is-equal #xFF0000 (window-pixel browser 72 8))
    (is (/= #xFF0000 (window-pixel browser 0 27)))
    (clairn/browser:browser-event browser '(:key :right))
    (clairn/browser:browser-event browser '(:key :left))
    (clairn/browser::browser-run-loop browser)
    (is (/= #xFF0000 (window-pixel browser 72 8)))
    (is-equal #xFF0000 (window-pixel browser 0 27))
    (browser-js browser "f.focus(); getSelection().collapse(f, 0)")
    (clairn/browser::browser-run-loop browser)
    (is-equal #xFF0000 (window-pixel browser 0 66)))
  (let ((lines (script-output
                "data:text/html,<body style='margin:0'><div id=e contenteditable>x</div><div id=f contenteditable style='height:30px'></div>"
                '("click-on #f" "eval getSelection().anchorNode.id + document.activeElement.id"))))
    (is-equal '("ff") (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest a-text-field-draws-its-caret
  ;; the caret of a focused text field is a line 1px wide in the color of
  ;; the text (or caret-color), also in an empty field; it is not a "|"
  ;; in the text
  (let* ((browser (open-test-browser
                   "<body style='margin:0'><input id=t style='margin:0;border:0;padding:0 4px;font:16px sans-serif;width:100px;outline:none;color:blue'>"))
         (field (clairn/dom:get-element-by-id
                 (clairn/browser::page-document (clairn/browser:browser-page browser)) "t")))
    (browser-js browser "t.focus()")
    (is-equal #x0000FF (window-pixel browser 4 9))
    (is-equal #xFFFFFF (window-pixel browser 6 9))
    (browser-js browser "t.value = 'ab'; t.style.caretColor = 'red'; t.setSelectionRange(0, 0)")
    (clairn/browser::browser-run-loop browser)
    (is-equal #xFF0000 (window-pixel browser 4 9))
    (is-equal "ab" (clairn/layout/box::box-text
                    (first (clairn/layout/box::box-children (clairn/dom:element-box field)))))
    ;; (at the right edge of a field without padding: inside it)
    (browser-js browser "t.style.padding = '0'; t.value = 'x'.repeat(40); t.setSelectionRange(40, 40)")
    (clairn/browser::browser-run-loop browser)
    (is-equal #xFF0000 (window-pixel browser 99 9)))
  ;; in a textarea: before a line break at the end of the line, on an
  ;; empty line (and after the last line break) at the start of the line
  (let* ((browser (open-test-browser
                   "<body style='margin:0'><textarea id=t style='margin:0;border:0;padding:0;font:16px/30px sans-serif'></textarea>"))
         (field (clairn/dom:get-element-by-id
                 (clairn/browser::page-document (clairn/browser:browser-page browser)) "t"))
         (value (format nil "a~%~%b~%")))
    (browser-js browser "t.value = 'a\\n\\nb\\n'")
    (clairn/browser::browser-run-loop browser)
    (is-equal '((0 0) (t 0) (0 1) (0 2) (t 2) (0 3))
              (loop for i from 0 to 5
                    collect (destructuring-bind (x y w h)
                                (clairn/layout:control-caret-rect field value i)
                              (declare (ignore w h))
                              (list (if (zerop x) 0 t) (floor y 30)))))))

#-(and clysm (not clysm-native))
(deftest pressing-and-dragging-in-contenteditable
  ;; as Chrome: a press puts the caret where it is (it went to the end), a
  ;; drag selects in the editing host, and the clipboard keys cut, copy
  ;; and paste there (beforeinput/input with their inputType)
  (let ((lines (script-output
                "data:text/html,<body style='margin:0;font:16px sans-serif'><div id=e contenteditable style='width:400px'>hello world again</div><p id=p style='margin:0'>other text</p><script>log = []; addEventListener('input', e => log.push(e.inputType))</script>"
                '("click 40 46" "eval getSelection().anchorOffset + ',' + (document.activeElement === e)"
                  "type X" "eval e.textContent"
                  "drag 2 46 30 46" "key Ctrl+X" "eval e.textContent + '|' + log.join()"
                  "click 60 46" "key Ctrl+V" "eval e.textContent + '|' + log.join()"
                  "drag 2 66 40 66" "key Ctrl+C" "click 20 46" "key Ctrl+V" "eval e.textContent"))))
    (is-equal '("6,true" "hello Xworld again" "o Xworld again|insertText,deleteByCut"
                "o Xworlhelld again|insertText,deleteByCut,insertFromPaste"
                "o Xotherworlhelld again")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest css-animation-with-forwards-fill-ends-visible
  ;; an element that fades in with @keyframes and forwards stays visible
  ;; (the keyframes were not used: it stayed at opacity 0); element.animate()
  ;; with fill: forwards keeps its last keyframe, and getAnimations lists both
  (let ((browser (open-test-browser
                  "<style>@keyframes fadeIn{to{opacity:1;transform:none}} .hero{opacity:0;transform:translateY(30px);animation:fadeIn .4s ease forwards}</style><div class=hero id=h>Hello</div><div id=w>x</div><script>var a=w.animate([{color:'black'},{color:'red'}],{duration:100,fill:'forwards'}); a.onfinish=()=>{document.title='finished '+getComputedStyle(w).color}</script>")))
    ;; (to none from a translation: the identity translation, as in Chrome)
    (is-equal "1 matrix(1, 0, 0, 1, 0, 0)"
              (browser-js browser "getComputedStyle(h).opacity + ' ' + getComputedStyle(h).transform"))
    (is-equal "finished rgb(255, 0, 0)" (browser-js browser "document.title"))
    (is-equal "2" (browser-js browser "String(document.getAnimations().length)"))))

#-(and clysm (not clysm-native))
(deftest css-transition-fires-its-events
  ;; a transitioned property ends at its new value; transitionrun and
  ;; transitionend fire with the elapsed time
  (let ((browser (open-test-browser
                  "<style>#b{width:100px;transition:width .1s}#b.on{width:300px}</style><div id=b>b</div><script>var log=[];b.addEventListener('transitionrun',e=>log.push('run '+e.propertyName));b.addEventListener('transitionend',e=>log.push('end '+e.propertyName+' '+e.elapsedTime));requestAnimationFrame(()=>requestAnimationFrame(()=>b.classList.add('on')))</script>")))
    (clairn/browser::browser-run-loop browser)
    (is-equal "300px|run width,end width 0.1"
              (browser-js browser "getComputedStyle(b).width + '|' + log.join()"))))
#-(and clysm (not clysm-native))
(deftest css-animation-cancel-events-follow-chrome
  ;; an animation that a script removes while it runs is cancelled then
  ;; (it ran until its end, then had animationcancel with 0); one removed
  ;; after its animationend has no animationcancel
  (let ((browser (open-test-browser
                  "<style>@keyframes k{from{opacity:0}to{opacity:1}}#e{animation:k 1s}#f{animation:k .1s}</style><div id=e>e</div><div id=f>f</div><script>var log=[];document.addEventListener('animationend',e=>log.push('end '+e.target.id));document.addEventListener('animationcancel',e=>log.push('cancel '+e.target.id+' '+(e.elapsedTime>0.2&&e.elapsedTime<0.6)));e.addEventListener('animationstart',()=>setTimeout(()=>{e.style.animation='none'},300));f.addEventListener('animationend',()=>{f.style.animation='none'})</script>")))
    (clairn/browser::browser-wait browser 1300)
    (is-equal "end f,cancel e true" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest animation-frame-callbacks-see-the-animations-at-their-time
  ;; getComputedStyle in a requestAnimationFrame callback gives the value
  ;; of an animation at the time of the frame (it gave the value of the
  ;; frame before: a fade-in on Zenn lagged and ended 50 ms late), as
  ;; Chrome updates the animations before the callbacks
  (let ((lines (remove-if (lambda (line) (zerop (length line)))
                          (script-output
                           "data:text/html,<style>@keyframes k{from{opacity:0}to{opacity:1}}.on{animation:k 2s linear}</style><div id=e>e</div>"
                           '("live-animations on"
                             "eval var worst = 0, n = 0; e.className = 'on'; e.offsetWidth; var a = e.getAnimations()[0]; function f() { var d = Math.abs(parseFloat(getComputedStyle(e).opacity) - a.currentTime / 2000); if (d > worst) worst = d; if (++n < 12) requestAnimationFrame(f) } requestAnimationFrame(f); 'ok'"
                             "wait 600"
                             "eval n + ' ' + (worst < 0.006)")))))
    (is-equal '("ok" "12 true") lines)))

#-(and clysm (not clysm-native))
(deftest display-transition-with-allow-discrete
  ;; with transition-behavior: allow-discrete, an element going to
  ;; display: none stays shown until its transition ends (it went at once,
  ;; and the opacity transition beside it was cancelled); without it, it
  ;; goes at once, as in Chrome
  (flet ((run (behavior)
           (let ((browser (open-live-test-browser
                           (format nil "<style>#b{display:block;transition:display .3s~A, opacity .3s}#b.off{display:none;opacity:0}</style><div id=b>b</div><script>var log=[];b.addEventListener('transitionend',e=>log.push('end '+e.propertyName));b.addEventListener('transitioncancel',e=>log.push('cancel '+e.propertyName));requestAnimationFrame(()=>requestAnimationFrame(()=>{b.classList.add('off');getComputedStyle(b).opacity;setTimeout(()=>log.push(getComputedStyle(b).display+' '+(getComputedStyle(b).opacity>0&&getComputedStyle(b).opacity<1)),100);setTimeout(()=>log.push(getComputedStyle(b).display),500)}))</script>" behavior))))
             (browser-js browser "log.join()"))))
    (is-equal "block true,end display,end opacity,none" (run " allow-discrete"))
    (is-equal "none false,none" (run ""))
    (is-equal "display 0.3s allow-discrete"
              (browser-js (open-test-browser "<div id=b style='transition:display .3s allow-discrete'></div>")
                          "getComputedStyle(b).transition"))))

#-(and clysm (not clysm-native))
(deftest animation-pending-and-ready
  ;; a new animation is pending until its first frame: then ready resolves
  ;; (with the animation) and the start time is set; cancel rejects ready;
  ;; pause() is pending too.  The values are Chrome's
  (let ((browser (open-live-test-browser
                  "<div id=b>b</div><script>var log=[];var a=b.animate([{opacity:0},{opacity:1}],{duration:200});log.push(a.pending,a.startTime,a.currentTime,a.playState);a.ready.then(x=>log.push('ready',x===a,a.pending,a.startTime!==null));a.finished.then(()=>log.push('fin'));var c=b.animate([{color:'red'},{color:'blue'}],1000);c.ready.catch(e=>log.push('rej '+e.name));c.cancel();</script>")))
    (clairn/browser::browser-wait browser 500)
    (is-equal "true,,0,running,rej AbortError,ready,true,false,true,fin"
              (browser-js browser "log.join()")))
  (let ((browser (open-live-test-browser
                  "<div id=b>b</div><script>var log=[];var a=b.animate([{opacity:0},{opacity:1}],{duration:1000});a.ready.then(()=>{a.pause();log.push(a.pending,a.playState);var r=a.ready;r.then(()=>log.push('paused-ready',a.pending))})</script>")))
    (clairn/browser::browser-wait browser 300)
    (is-equal "true,paused,paused-ready,false" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest replaced-animations-are-removed
  ;; a finished, filling animation whose properties a later one all sets is
  ;; removed (a remove event, replaceState "removed"); one with a property
  ;; of its own stays; persist() keeps a removed one.  As in Chrome
  (let ((browser (open-live-test-browser
                  "<div id=b>b</div><script>var log=[];var a1=b.animate({opacity:0.5},{duration:50,fill:'forwards'});var a2=b.animate({opacity:0.2},{duration:50,fill:'forwards'});var a3=b.animate({color:'red'},{duration:50,fill:'forwards'});a1.onremove=e=>log.push('remove1 '+e.type+' '+a1.replaceState);a3.onremove=()=>log.push('remove3');a2.finished.then(()=>log.push('fin2 '+a1.replaceState))</script>")))
    (clairn/browser::browser-wait browser 300)
    (is-equal "fin2 removed,remove1 remove removed|2 0.2 removed active"
              (browser-js browser "log.join()+'|'+document.getAnimations().length+' '+getComputedStyle(b).opacity+' '+a1.replaceState+' '+a2.replaceState")))
  (let ((browser (open-live-test-browser
                  "<div id=b>b</div><script>var log=[];var a1=b.animate({marginLeft:'100px'},{duration:50,fill:'forwards'});var a2=b.animate({marginLeft:'50px'},{duration:50,fill:'forwards',composite:'add'});a1.onremove=()=>{log.push('removed');a1.persist();log.push(a1.replaceState)}</script>")))
    (clairn/browser::browser-wait browser 300)
    (is-equal "removed,persisted|2 150px"
              (browser-js browser "log.join()+'|'+document.getAnimations().length+' '+getComputedStyle(b).marginLeft"))))

#-(and clysm (not clysm-native))
(deftest css-transition-object-outlives-its-end
  ;; the Animation object of a CSS transition that getAnimations() gave
  ;; still works after the transition ends (its finish threw
  ;; InvalidStateError: The animation is gone).  As in Chrome
  (let ((browser (open-live-test-browser
                  "<style>#b{width:100px;transition:width .1s}</style><div id=b>b</div><script>var log=[];window.onerror=e=>log.push('err '+e);addEventListener('unhandledrejection',e=>log.push('rej '+e.reason));requestAnimationFrame(()=>requestAnimationFrame(()=>{b.style.width='300px';var t=b.getAnimations()[0];t.finished.then(()=>log.push('fin '+t.playState+' '+b.getAnimations().length));b.addEventListener('transitionend',()=>setTimeout(()=>log.push('end '+t.playState+' '+t.currentTime+' '+t.replaceState),0))}))</script>")))
    (clairn/browser::browser-wait browser 500)
    (is-equal "fin finished 0,end finished 100 active" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest animations-without-markup-or-timeline
  ;; a CSS animation and transition that the style no longer has are as
  ;; those of the scripts once played again (replaced); an animation
  ;; without a timeline stays pending at its hold time; updateTiming() of a
  ;; transition.  As in Chrome.  getAnimations({pseudoElement}) as the
  ;; spec (and WPT) say: Chrome does not know the option.
  ;; The timeline's clock is the test's: the 1 ms transition is not over
  ;; before getAnimations() looks for it (a GC in between made it fail), and
  ;; the animations end when the clock is moved on, not as the time passes
  (let* ((browser (open-live-test-browser
                   "<style>@keyframes k{to{opacity:.5}}#c::before{content:'x';animation:k 10s}#c{animation:k 1ms forwards;transition:color 1ms}</style><div id=c>c</div><script>var log=[]</script>"))
         (engine (clairn/browser:page-engine (clairn/browser:browser-page browser)))
         (now (clairn/css/animation::timeline-time engine)))
    (setf (clairn/css:engine-clock engine) (lambda () now))
    (browser-js browser "
log.push(c.getAnimations().length+' '+c.getAnimations({pseudoElement:'::before'}).length+' '+c.getAnimations({pseudoElement:':before'})[0].effect.pseudoElement+' '+c.getAnimations({pseudoElement:'::after'}).length);
try{c.getAnimations({pseudoElement:''})}catch(e){log.push(e.name)}
var n=new Animation(new KeyframeEffect(c,{opacity:[0,1]},1000),null);n.play();log.push('null '+n.timeline+' '+n.pending+' '+n.playState+' '+n.currentTime);
var a=c.getAnimations()[0];c.style.animationName='none';log.push('css '+a.playState);a.play();
c.style.color='red';var t=c.getAnimations().find(x=>x.transitionProperty);t.effect.updateTiming({fill:'forwards'});log.push('tr '+t.effect.getTiming().fill);c.style.transitionProperty='none';log.push('tr '+t.playState);t.play();
var s=c.animate({opacity:1,color:'blue'},{duration:1,fill:'forwards'});
s.finished.then(()=>requestAnimationFrame(()=>requestAnimationFrame(()=>{log.push('fin '+a.replaceState+' '+t.replaceState+' '+s.replaceState+' '+n.pending+' '+n.currentTime+' '+c.getAnimations().length);
n.timeline=document.timeline;log.push('back '+n.pending)})));0")
    ;; the frames start the animations at NOW; then they all end
    (clairn/browser::browser-wait browser 50)
    (incf now 100)
    (loop repeat 100
          until (search "back" (browser-js browser "log.join()"))
          do (clairn/browser::browser-wait browser 50))
    (is-equal "1 1 ::before 0,SyntaxError,null null true running 0,css idle,tr forwards,tr idle,fin removed removed active true 0 2,back true"
              (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest transitions-from-the-starting-style
  ;; an element styled for the first time, or shown again, transitions from
  ;; its style with the rules in @starting-style; one styled before without
  ;; them does not.  As in Chrome
  (let ((browser (open-live-test-browser
                  "<style>.x{opacity:1;transition:opacity 10s linear}@starting-style{.x{opacity:0}}#h{display:none}#h.on{display:block}</style><div id=p class=x>p</div><div id=h class=x>h</div><script>var log=[];
requestAnimationFrame(()=>requestAnimationFrame(()=>{
log.push('static '+p.getAnimations().length);
var d=document.createElement('div');d.className='x';document.body.append(d);
log.push('new '+d.getAnimations().length+' '+d.getAnimations()[0].transitionProperty+' '+d.getAnimations()[0].effect.getKeyframes().length);
h.classList.add('on');log.push('shown '+h.getAnimations().length);
var e=document.createElement('div');document.body.append(e);getComputedStyle(e).opacity;e.className='x';log.push('later '+e.getAnimations().length);
}));</script>")))
    (clairn/browser::browser-wait browser 300)
    (is-equal "static 1,new 1 opacity 2,shown 1,later 0"
              (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest pseudo-elements-transition-from-the-starting-style
  ;; a ::before styled for the first time, or shown again with its element,
  ;; transitions from its style with the rules in @starting-style.  As in Chrome
  (let ((browser (open-live-test-browser
                  "<style>.x::before{content:'x';opacity:1;transition:opacity 10s linear}@starting-style{.x::before{opacity:0}}.n{display:none}</style><script>var log=[];
requestAnimationFrame(()=>requestAnimationFrame(()=>{
var d=document.createElement('div');d.className='x';document.body.append(d);
var o=()=>getComputedStyle(d,'::before').opacity<0.1;
log.push('new '+d.getAnimations({subtree:true}).length+' '+o());
setTimeout(()=>{log.push('moved '+!o());d.classList.add('n');getComputedStyle(d).display;d.classList.remove('n');log.push('shown '+d.getAnimations({subtree:true}).length+' '+o());
var e=document.createElement('div');document.body.append(e);getComputedStyle(e,'::before').opacity;e.className='x';log.push('later '+e.getAnimations({subtree:true}).length);},1200);
}));</script>")))
    (clairn/browser::browser-wait browser 1500)
    (is-equal "new 1 true,moved true,shown 1 true,later 1"
              (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest transition-started-in-a-frame-moves
  ;; a transition started in a requestAnimationFrame callback is near its
  ;; start in the next frames (getComputedStyle), as in Chrome
  (let ((browser (open-live-test-browser
                  "<div id=q style='opacity:0;transition:opacity 10s linear'>x</div><script>var log=[];
requestAnimationFrame(()=>{q.style.opacity=1;log.push(getComputedStyle(q).opacity);
requestAnimationFrame(()=>requestAnimationFrame(()=>log.push(getComputedStyle(q).opacity<0.05)))});</script>")))
    (clairn/browser::browser-wait browser 300)
    (is-equal "0,true" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest pending-animation-holds-its-time
  ;; play() of a new animation holds the time 0 until its first frame,
  ;; however long the script runs meanwhile (Chrome)
  (let ((browser (open-live-test-browser
                  "<div id=b>b</div><script>var a=b.animate({opacity:0},1000);var t=performance.now();while(performance.now()-t<30);var r=a.pending+' '+a.currentTime;a.pause();a.play();r+=' '+a.pending+' '+a.currentTime</script>")))
    (is-equal "true 0 true 0" (browser-js browser "r"))))

#-(and clysm (not clysm-native))
(deftest animations-in-nested-frames
  ;; a frame inserted into the document of a frame loads (its load event),
  ;; and an animation there runs on its timeline and is replaced by a
  ;; later one (remove event).  As in Chrome
  (let ((browser (open-live-test-browser
                  "<body><script>var log=[];
function load(f,parent){return new Promise(r=>{f.onload=r;parent.body.appendChild(f)})}
(async()=>{const o=document.createElement('iframe');await load(o,document);
const i=document.createElement('iframe');await load(i,o.contentDocument);
const doc=i.contentDocument;const d=doc.createElement('div');doc.body.appendChild(d);
const a=d.animate({opacity:0.5},{duration:50,fill:'forwards'});
log.push(a.timeline===doc.timeline,a.timeline===document.timeline,Object.getPrototypeOf(a)===i.contentWindow.Animation.prototype);
const b=d.animate({opacity:0.2},{duration:50,fill:'forwards'});
a.onremove=()=>log.push('removed '+a.replaceState);})();</script>")))
    (clairn/browser::browser-wait browser 500)
    (is-equal "true,false,true,removed removed" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest logical-properties-are-replaced-in-their-context
  ;; whether a later animation replaces an earlier one is decided with the
  ;; logical properties mapped by the writing-mode and direction of the
  ;; target (margin-inline-start is margin-top in vertical-lr).  As in Chrome
  (let ((browser (open-live-test-browser
                  "<div id=b style='writing-mode:vertical-lr'>b</div><script>var log=[];
var a=b.animate({marginInlineStart:'10px'},{duration:50,fill:'forwards'});
var c=b.animate({marginTop:'20px'},{duration:50,fill:'forwards'});
var e=b.animate({marginLeft:'5px'},{duration:50,fill:'forwards'});
var f=b.animate({marginBlockStart:'7px'},{duration:50,fill:'forwards'});
c.finished.then(()=>setTimeout(()=>log.push(a.replaceState,e.replaceState),50));</script>")))
    (clairn/browser::browser-wait browser 400)
    (is-equal "removed,removed" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest commands-without-a-window-do-not-wait-for-endless-iterations
  ;; without a window an animation that repeats forever is not drawn: the
  ;; loop is idle at once, not at the next boundary of its iterations
  ;; (a spinner made each screenshot wait about 4 s); its
  ;; animationiteration still fires when the page runs on
  (let* ((start (clairn/platform:current-time-ms))
         (browser (open-test-browser
                   "<style>@keyframes spin{to{transform:rotate(360deg)}}#s{animation:spin .5s linear infinite}</style><div id=s>s</div><script>var n=0;s.addEventListener('animationiteration',()=>n++)</script>"))
         (loop (clairn/browser::page-loop (clairn/browser:browser-page browser))))
    (is (< (- (clairn/platform:current-time-ms) start) 2500))
    (is-equal nil (clairn/loop:next-delay loop t))
    (is (clairn/loop:next-delay loop))
    (clairn/browser::browser-wait browser 1200)
    (is (member (browser-js browser "String(n)") '("1" "2" "3") :test #'string=))))

#-(and clysm (not clysm-native))
(deftest animation-composite-adds-to-underlying-value
  ;; composite add puts the keyframe value on top of the value under it
  ;; (lengths are summed, transform lists appended); accumulate combines
  ;; the functions (scale 1 + 2 - 1); animation-composition does it for CSS
  ;; animations.  As in Chrome
  (let ((browser (open-live-test-browser
                  "<div id=b style='margin-left:10px;transform:translateX(10px)'>b</div><script>var a=b.animate([{marginLeft:'20px',transform:'translateX(20px)'},{marginLeft:'20px',transform:'translateX(20px)'}],{duration:1000,composite:'add'});a.pause();var c=b.animate([{transform:'scale(2)'},{transform:'scale(2)'}],{duration:1000,composite:'accumulate'});c.pause();</script>")))
    (clairn/browser::browser-wait browser 50)
    (is-equal "30px matrix(2, 0, 0, 2, 30, 0)"
              (browser-js browser "getComputedStyle(b).marginLeft+' '+getComputedStyle(b).transform"))
    (is-equal "accumulate replace"
              (browser-js browser "var e=new KeyframeEffect(b,[{marginLeft:'1px',composite:'replace'},{marginLeft:'2px'}],{composite:'accumulate'});e.composite+' '+e.getKeyframes()[0].composite")))
  (let ((browser (open-live-test-browser
                  "<style>@keyframes k{from{margin-left:5px}to{margin-left:5px}}#b{margin-left:10px;animation:k 10s;animation-composition:add}</style><div id=b>b</div>")))
    (clairn/browser::browser-wait browser 50)
    (is-equal "15px add"
              (browser-js browser "getComputedStyle(b).marginLeft+' '+getComputedStyle(b).animationComposition"))))

#-(and clysm (not clysm-native))
(deftest used-values-are-in-layout-units
  ;; the used sizes are in 1/64px (flexed items, fr tracks, lengths and
  ;; percentages), and getComputedStyle writes them with 6 significant
  ;; digits; a margin or padding that is a length keeps its value.  As
  ;; in Chrome
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0} .f{display:flex;width:160px} .f>div{flex:1;height:30px} #g{display:grid;grid-template-columns:1fr 2fr} #p{padding-left:10.3px;width:20.37px;height:10.1px} #pc{width:33.333%} #w{width:1234.5678px}</style><div class=f><div id=g><i>1</i><i>2</i></div><div id=b></div><div></div></div><div id=p></div><div style='width:100.1px'><div id=pc>x</div></div><div id=w></div>")))
    (is-equal "17.7656px 35.5625px|26.6641px 15px|53.328125|20.3594px|10.3px|10.0938px|15.3281px 5.04688px|30.65625|33.3594px|1234.56px"
              (browser-js browser "var e = id => document.getElementById(id), c = id => getComputedStyle(e(id)); [c('g').gridTemplateColumns, c('g').transformOrigin, e('b').getBoundingClientRect().left, c('p').width, c('p').paddingLeft, c('p').height, c('p').transformOrigin, e('p').getBoundingClientRect().width, c('pc').width, c('w').width].join('|')"))))

(deftest subgrid-adopts-the-tracks-of-its-parent
  ;; grid-template-rows/columns: subgrid.  The items of a subgrid size the
  ;; tracks of the parent that it spans (with its padding, border and
  ;; margin at the edges) and are placed in them, as in Chrome
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0} .g{display:grid;grid-template-columns:100px 100px;column-gap:10px;row-gap:4px} .s{display:grid;grid-template-rows:subgrid [a] [b c];grid-row:span 2;padding:3px;border:1px solid} .c{display:grid;grid-template-columns:auto 1fr;width:300px} .l{display:grid;grid-template-columns:subgrid;grid-column:1/-1}</style><div class=g><div class=s><div id=a style='height:20px'></div><div id=b style='height:10px'></div></div><div class=s><div id=c style='height:40px'></div><div id=d style='height:30px'></div></div></div><div class=c><div class=l><div id=e style='width:50px;height:5px'></div><div id=f style='height:5px'></div></div><div class=l><div id=g style='width:80px;height:5px'></div><div id=h style='height:5px'></div></div></div>")))
    (is-equal "4,4,92,20 4,48,92,10 114,4,92,40 114,48,92,30 0,82,50,5 80,82,220,5 0,87,80,5 80,87,220,5"
              (browser-js browser "[...'abcdefgh'].map(i => { const r = document.getElementById(i).getBoundingClientRect(); return [r.x, r.y, r.width, r.height].join(',') }).join(' ')"))
    (is-equal "subgrid [a] [b c] []|subgrid [] [] []|auto"
              (browser-js browser "var c = s => getComputedStyle(document.querySelector(s)); [c('.s').gridTemplateRows, c('.l').gridTemplateColumns, c('.s').gridAutoRows].join('|')"))))

(deftest nested-subgrids-size-the-tracks-of-the-root-grid
  ;; the items of a subgrid in a subgrid size the tracks of the outer grid
  ;; (with the edges of both subgrids), a subgrid with a gap of its own
  ;; counts half the difference at each gutter, and the automatic
  ;; placement keeps the items in the tracks of a subgrid, as in Chrome
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0} .g{display:grid;grid-template-columns:auto auto auto;column-gap:10px;justify-content:start} .s{display:grid;grid-template-columns:subgrid;grid-column:1/-1;padding-left:3px} .n{display:grid;grid-template-columns:subgrid;grid-column:2/4;padding-right:5px} .w{display:grid;grid-template-columns:subgrid;grid-column:1/-1;column-gap:30px} .p{display:grid;grid-template-columns:50px 50px 50px} .q{display:grid;grid-template-columns:subgrid;grid-column:1/-1} i{height:5px}</style><div class=g><div class=s><i id=a style='width:20px'></i><div class=n><i id=b style='width:40px'></i><i id=c style='width:60px'></i></div></div><div class=w><i id=d style='width:30px'></i><i id=e style='width:30px'></i><i id=f style='width:30px'></i></div></div><div class=p><div class=q><i id=h style='grid-column:-5'></i><i id=j></i><i id=k style='grid-column:span 2'></i><i id=l style='grid-column:span 5'></i></div></div>")))
    (is-equal "3,0,20 50,0,40 110,0,60 0,5,30 60,5,30 120,5,30 0,10,50 50,10,50 100,10,50 0,15,150"
              (browser-js browser "[...'abcdefhjkl'].map(i => { const r = document.getElementById(i).getBoundingClientRect(); return [r.x, r.y, r.width].join(',') }).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest css-animation-keyframes-fill-their-ends
  ;; getKeyframes() of a CSS animation: a property that the keyframes at 0
  ;; or 1 do not give takes the value of the element, in the keyframe at
  ;; that offset or in one added (composite replace, the easing of the
  ;; animation); a transform prints its functions; each keyframe lists
  ;; the properties in one order.  Also before the animation starts.  As
  ;; in Chrome
  (let ((browser (open-test-browser
                  "<style>@keyframes fade{50%{opacity:0.25}} @keyframes c{to{left:10px}50%{opacity:0}} @keyframes t{50%{transform:translateX(10px) skew(1rad)}} #a{animation:fade 10s} #c{animation:c 10s steps(2);position:relative;left:3px} #t{animation:t 10s}</style><div id=a>a</div><div id=c>c</div><div id=t>t</div><script>var k=(e)=>e.getAnimations()[0].effect.getKeyframes().map(f=>Object.keys(f).map(p=>p+'='+f[p]).join(' ')).join('|');window.R=[k(a),k(c),k(t)]</script>")))
    (is-equal "offset=0 easing=ease composite=replace opacity=1 computedOffset=0|offset=0.5 easing=ease composite=auto opacity=0.25 computedOffset=0.5|offset=1 easing=ease composite=replace opacity=1 computedOffset=1"
              (browser-js browser "R[0]"))
    (is-equal "offset=0 easing=steps(2) composite=replace opacity=1 left=3px computedOffset=0|offset=0.5 easing=steps(2) composite=auto opacity=0 computedOffset=0.5|offset=1 easing=steps(2) composite=auto opacity=1 left=10px computedOffset=1"
              (browser-js browser "R[1]"))
    (is-equal "none|translateX(10px) skew(57.2958deg, 0deg)|none"
              (browser-js browser "R[2].split('|').map(s=>s.split('transform=')[1].split(' computed')[0]).join('|')"))))

#-(and clysm (not clysm-native))
(deftest animations-move-in-an-iframe
  ;; the animations of a frame move as those of the page do (they were
  ;; shown as they end): a CSS animation is part way at 400ms, the events
  ;; and promises come as in Chrome, and the window draws the frame again
  ;; as its animation goes on
  (let ((browser (open-live-test-browser
                  "<iframe id=f srcdoc=\"<style>@keyframes k{from{margin-left:0}to{margin-left:100px}}.c{animation:k 4s linear}</style><div id=d class=c>x</div><script>var log=[];var d=document.getElementById('d');var a=d.animate([{opacity:0},{opacity:1}],{duration:200});a.ready.then(()=>log.push('ready'));a.finished.then(()=>log.push('fin'));d.addEventListener('animationstart',()=>log.push('start'));setTimeout(()=>log.push(parseFloat(getComputedStyle(d).marginLeft)>5,document.getAnimations().length,a.playState),400)</script>\"></iframe>")))
    (clairn/browser::browser-wait browser 700)
    (is-equal "ready,start,fin,true,1,finished|0"
              (browser-js browser "f.contentWindow.log.join()+'|'+document.getAnimations().length")))
  (let ((browser (open-live-test-browser
                  "<body style=margin:0><iframe style='border:0;display:block' srcdoc=\"<body style=margin:0><div id=d style='height:100px;background:red'></div><script>document.getElementById('d').animate([{background:'red'},{background:'blue'}],{duration:1500,fill:'forwards'})</script>\"></iframe>")))
    (let ((first (window-pixel browser 20 20)))
      (is (and (/= first #x0000FF) (/= first #xFF0000))))
    (clairn/browser::browser-wait browser 1700)
    (is-equal #x0000FF (window-pixel browser 20 20))))

#-(and clysm (not clysm-native))
(deftest pseudo-element-animations
  ;; CSS animations and transitions of ::before and ::after (their events,
  ;; getAnimations), animate() with pseudoElement, the cancel when the
  ;; pseudo-element goes away, and a target and pseudoElement set later.
  ;; As in Chrome
  (let ((browser (open-live-test-browser
                  "<style>@keyframes k{from{margin-left:0px}to{margin-left:100px}}#b::before{content:'x';animation:k 4s linear}#b::after{content:'y';transition:color 2s linear;color:red}#b.on::after{color:blue}</style><div id=b>b</div><script>var log=[];b.addEventListener('animationstart',e=>log.push(e.type+' '+e.animationName+' '+e.pseudoElement));b.addEventListener('transitionstart',e=>log.push(e.type+' '+e.propertyName+' '+e.pseudoElement));requestAnimationFrame(()=>requestAnimationFrame(()=>{getComputedStyle(b,'::after').color;b.classList.add('on');getComputedStyle(b,'::after').color}));setTimeout(()=>{var m=parseFloat(getComputedStyle(b,'::before').marginLeft);log.push(m>2&&m<40,getComputedStyle(b,'::after').color!='rgb(0, 0, 255)');var as=document.getAnimations();log.push(as.length,as.map(a=>a.constructor.name+':'+a.effect.pseudoElement+':'+(a.effect.target===b)).join(' '),b.getAnimations().length,b.getAnimations({subtree:true}).length)},500)</script>")))
    (clairn/browser::browser-wait browser 800)
    (is-equal "animationstart k ::before,transitionstart color ::after,true,true,2,CSSTransition:::after:true CSSAnimation:::before:true,0,2" (browser-js browser "log.join()")))
  (let ((browser (open-live-test-browser
                  "<style>#b::before{content:'x'}</style><div id=b>b</div><script>var log=[];var a=b.animate([{marginLeft:'0px'},{marginLeft:'100px'}],{duration:4000,pseudoElement:'::before'});log.push(a.effect.pseudoElement);var c=b.animate({opacity:[0,1]},{duration:4000,pseudoElement:':after'});log.push(c.effect.pseudoElement);try{b.animate({opacity:[0,1]},{duration:10,pseudoElement:'before'})}catch(e){log.push(e.name)}setTimeout(()=>{var m=parseFloat(getComputedStyle(b,'::before').marginLeft);log.push(m>2&&m<40,getComputedStyle(b).marginLeft,b.getAnimations().length,b.getAnimations({subtree:true}).length,document.getAnimations().length)},500)</script>")))
    (clairn/browser::browser-wait browser 800)
    (is-equal "::before,::after,SyntaxError,true,0px,0,1,2" (browser-js browser "log.join()")))
  (let ((browser (open-live-test-browser
                  "<style>@keyframes k{from{margin-left:0px}to{margin-left:100px}}#b::before{content:'x';animation:k 4s linear}#b.no::before{content:none}</style><div id=b>b</div><script>var log=[];b.addEventListener('animationcancel',e=>log.push('cancel '+e.pseudoElement));setTimeout(()=>{log.push(document.getAnimations().length);b.className='no';getComputedStyle(b,'::before').marginLeft;},300);setTimeout(()=>log.push(document.getAnimations().length),600)</script>")))
    (clairn/browser::browser-wait browser 900)
    (is-equal "1,cancel ::before,0" (browser-js browser "log.join()")))
  (let ((browser (open-live-test-browser
                  "<style>.before::before{content:'foo';display:inline-block}.pseudoa::before{margin-left:10px}</style><body><script>var log=[];var d=document.createElement('div');document.body.appendChild(d);d.classList.add('pseudoa');d.classList.add('before');var effect=new KeyframeEffect(null,{marginLeft:['0px','100px']},100000);var anim=new Animation(effect,document.timeline);anim.play();anim.currentTime=50000;log.push(getComputedStyle(d,'::before').marginLeft);effect.target=d;effect.pseudoElement='::before';log.push(getComputedStyle(d,'::before').marginLeft,getComputedStyle(d).marginLeft)</script>")))
    (clairn/browser::browser-wait browser 100)
    (is-equal "10px,50px,0px" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest range-rects-are-those-of-its-text
  ;; the rectangles of a range are those of its text (one for each line)
  ;; and of the elements it contains, not the box of the element around
  ;; it; an inline element has one rectangle for each line; and
  ;; caretPositionFromPoint finds the place in the text
  (let ((browser (open-test-browser
                  "<body style='margin:0'><p id=p style='margin:0'>Hello <b id=b>world</b> again</p><div style='width:120px'><span id=s>one two three four five six</span></div>")))
    (is-equal "1 true 4 true 2 0 true"
              (browser-js browser "var t = p.firstChild, r = document.createRange(); r.setStart(t, 0); r.setEnd(t, 5);
var r5 = r.getBoundingClientRect(), all = document.createRange(); all.selectNodeContents(p);
var c = document.createRange(); c.setStart(t, 2); c.collapse(true);
[r.getClientRects().length, r5.width > 0 && r5.width < b.getBoundingClientRect().left,
 all.getClientRects().length, all.getBoundingClientRect().width < p.getBoundingClientRect().width / 2,
 s.getClientRects().length, c.getClientRects()[0].width, c.getClientRects()[0].left > 0].join(' ')"))
    (is-equal "true 0 true 5 true"
              (browser-js browser "var t = p.firstChild, r = document.createRange(); r.setStart(t, 0); r.setEnd(t, 5);
var q = r.getBoundingClientRect(), a = document.caretPositionFromPoint(1, q.top + 5), z = document.caretRangeFromPoint(q.right - 1, q.top + 5);
[a.offsetNode === t, a.offset, z.startContainer === t, z.startOffset, z.collapsed].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest a-point-on-the-middle-of-a-character-is-before-it
  ;; as Chrome: the point just on the middle of a character (monospace,
  ;; 8px a character) is before it; caretRangeFromPoint truncates the
  ;; point (its arguments are longs), caretPositionFromPoint does not;
  ;; a drop there puts the text before the character
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:16px/20px monospace'><p id=p style='margin:0'>hello world</p><div id=e contenteditable>ab cd efghij</div>")))
    (is-equal "4 7 0 1 4 4 4 5 | 4 5 5"
              (browser-js browser "[36, 60, 4, 12, 35.9, 36.1, 36.9, 37].map(x => document.caretRangeFromPoint(x, 30).startOffset).join(' ') + ' | ' + [36, 36.5, 37].map(x => document.caretPositionFromPoint(x, 30).offset).join(' ')"))
    (browser-js browser "getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5)")
    (dolist (event '((:mouse-move 10 46) (:mouse-down 10 46 1 1) (:mouse-move 15 46)
                     (:mouse-move 36 66) (:mouse-up 36 66 1)))
      (clairn/browser:browser-event browser event))
    (is-equal "ab c hello d efghij" (browser-js browser "e.textContent"))))

#-(and clysm (not clysm-native))
(deftest range-rects-of-white-space-that-is-not-drawn
  ;; as Chrome: a range of only a space where the line wraps has the
  ;; places of the caret at its two ends (the end of the line, the start
  ;; of the next), and its bounding rectangle is the first one (it was
  ;; 0,0); collapsed white space has the place of the caret there.  The
  ;; text of the selection keeps a space that is rendered (content
  ;; follows it in its block), not one at the end of a block
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:16px monospace'><div id=w style='width:100px'>aaaa bbbb cccc dd</div><div id=a>a   b</div><div id=d>aa </div><div>x</div>")))
    (is-equal "2 true true 0 true true|1 0 true"
              (browser-js browser "function rg(e, a, b) { var r = document.createRange(); r.setStart(e.firstChild, a); r.setEnd(e.firstChild, b); return r; }
var r = rg(w, 9, 10), q = r.getClientRects(), b = r.getBoundingClientRect(), l1 = rg(w, 0, 9).getBoundingClientRect(), l2 = rg(w, 10, 11).getBoundingClientRect();
var c = rg(a, 2, 3).getClientRects();
[q.length, Math.abs(q[0].left - l1.right) < 0.1, q[0].top === l1.top, q[0].width,
 q[1].left === l2.left && q[1].top === l2.top, b.left === q[0].left && b.top === q[0].top && b.width === 0].join(' ') + '|' + [c.length, c[0].width, c[0].left > 0].join(' ')"))
    (is-equal "[\"aaaa bbbb \",\" \",\"\",\"a \",\"aa\"]"
              (browser-js browser "function sel(e, a, b) { var s = getSelection(); s.setBaseAndExtent(e.firstChild, a, e.firstChild, b); return s.toString(); }
JSON.stringify([sel(w, 0, 10), sel(a, 1, 2), sel(a, 2, 3), sel(a, 0, 2), sel(d, 0, 3)])"))))

#-(and clysm (not clysm-native))
(deftest the-selection-is-in-the-focused-text-control
  ;; as Chrome: when a text field or a textarea has the focus (or its
  ;; selection changes while it has), the selection of the document is
  ;; collapsed at the place of the control and its text is what the
  ;; control has selected; it stays there after a blur until the document
  ;; selection is changed; select() focuses the control
  (let ((browser (open-test-browser
                  "<body><p id=p>before text</p><div id=d><span>x</span><input id=i value='hello world'><textarea id=t>abc def</textarea></div>")))
    (is-equal "before text,Range,P0|,Caret,DIV1|hello,Range,DIV1,true|def,Range,DIV2|def|before text,Range,P0|el,Range,DIV1|hello world,i|,Caret,DIV1"
              (browser-js browser "var s = getSelection(), out = [];
function d() { return [s.toString(), s.type, s.anchorNode.nodeName + s.anchorOffset].join(); }
s.selectAllChildren(p); out.push(d());
i.focus(); out.push(d());
i.setSelectionRange(0, 5); out.push(d() + ',' + s.isCollapsed);
t.focus(); t.setSelectionRange(4, 7); out.push(d());
t.blur(); out.push(s.toString());
i.focus(); s.selectAllChildren(p); out.push(d());
i.setSelectionRange(1, 3); out.push(d());
i.blur(); s.selectAllChildren(p); i.select(); out.push(s.toString() + ',' + document.activeElement.id);
i.remove(); out.push(d());
out.join('|')"))))

#-(and clysm (not clysm-native))
(deftest the-wait-command-fires-later-timers
  ;; `wait MS` lets that time pass for the scripts: a timer due more than
  ;; a second ahead fires (the loop left those, so wait 5000 never saw a
  ;; setTimeout of 1500); a shorter wait does not reach it, and a wait
  ;; with nothing to do returns at once
  (let ((start (get-internal-real-time)))
    (is-equal '("a 0" "a 1" "b 1")
              (remove-if (lambda (line) (zerop (length line)))
                         (script-output
                          "data:text/html,<script>var n = 0; setTimeout(() => n++, 1500)</script>"
                          '("wait 200" "eval 'a ' + n" "wait 1600" "eval 'a ' + n" "wait 5000" "eval 'b ' + n"))))
    ;; (the second wait has no timer left: it does not take 5 s)
    (is (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 4.5))))
#-(and clysm (not clysm-native))
(deftest sticky-header-of-a-table-and-in-a-scroll-container
  ;; the header cells of a long table stick to the top of the viewport
  ;; until the end of the table (they were held in their row), and a
  ;; sticky thead sticks inside its scroll container when the container
  ;; is scrolled, by a script or by the wheel: its rectangle, what is
  ;; hit there and what is drawn (they stayed where they were), as Chrome
  (let ((browser (open-test-browser
                  "<body style='margin:0'><table style='border-collapse:collapse'><thead><tr><th id=h style='position:sticky;top:0;height:20px'>H</th></tr></thead><tbody><tr><td style='height:2000px'>x</td></tr></tbody></table><div id=w style='height:200px;overflow:auto;border:2px solid blue'><table><thead id=t style='position:sticky;top:0;background:rgb(255,0,0)'><tr><th id=a style='height:20px;width:100px'>A</th></tr></thead><tbody><tr><td style='height:1000px'>y</td></tr></tbody></table></div>")))
    (clairn/browser:browser-event browser '(:wheel 0 800))
    (clairn/browser::browser-run-loop browser)
    (is-equal "0 h" (browser-js browser "h.getBoundingClientRect().top + ' ' + document.elementFromPoint(5, 5).id"))
    (browser-js browser "w.scrollIntoView(); w.scrollTop = 500")
    (is-equal "2 a" (browser-js browser "var r = w.getBoundingClientRect(); t.getBoundingClientRect().top - r.top + ' ' + document.elementFromPoint(r.left + 10, r.top + 10).id"))
    (clairn/browser::browser-run-loop browser)
    (let ((top (parse-integer (browser-js browser "String(Math.round(w.getBoundingClientRect().top))"))))
      (is-equal #xff0000 (logand #xffffff (window-pixel browser 80 (+ top 10))))
      ;; the wheel over the container scrolls it: the header stays
      (clairn/browser:browser-event browser (list :mouse-move 50 (+ +view-top+ top 100)))
      (clairn/browser:browser-event browser '(:wheel 0 -300))
      (clairn/browser::browser-run-loop browser)
      (is-equal "200 2" (browser-js browser "w.scrollTop + ' ' + (t.getBoundingClientRect().top - w.getBoundingClientRect().top)"))
      (is-equal #xff0000 (logand #xffffff (window-pixel browser 80 (+ top 10)))))))

#-(and clysm (not clysm-native))
(deftest controls-drawn-as-chrome-draws-them
  ;; progress and meter bars, a checkbox in its accent color, the swatch
  ;; of a color input, a range, and a list box whose selected option is
  ;; gray (they were not drawn, or drawn as text); a click in the list
  ;; box chooses the option there
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='position:absolute;top:0;left:0'><progress id=p value=50 max=100 style='accent-color:rgb(255,0,0)'></progress></div><div style='position:absolute;top:30px;left:0'><meter id=m min=0 max=100 low=30 high=70 optimum=90 value=50></meter></div><div style='position:absolute;top:60px;left:0'><input type=checkbox checked id=c style='margin:0;accent-color:rgb(0,128,0)'></div><div style='position:absolute;top:90px;left:0'><input type=color value='#0000ff' id=k style='margin:0'></div><div style='position:absolute;top:130px;left:0'><select size=3 id=s><option>One<option selected>Two<option>Three<option>Four</select></div><div style='position:absolute;top:200px;left:0'><input type=range id=r style='margin:0;accent-color:rgb(255,0,0)'></div><script>var changes = 0; s.onchange = () => changes++</script>")))
    (flet ((pixel (x y) (logand #xffffff (window-pixel browser x y))))
      (is-equal "160 16 80 16 41 53" (browser-js browser "[p.offsetWidth, p.offsetHeight, m.offsetWidth, m.offsetHeight, s.offsetWidth, s.offsetHeight].join(' ')"))
      ;; the value of the progress in the accent color, the rest of the track gray
      (is-equal #xff0000 (pixel 40 8))
      (is-equal #xefefef (pixel 120 8))
      ;; a value of the meter in the suboptimal region: yellow
      (is-equal #xffb900 (pixel 20 38))
      (is-equal #x008000 (pixel 10 70))
      ;; the swatch in the color input
      (is-equal #x0000ff (pixel 25 103))
      ;; the thumb of the range in the middle, in the accent color
      (is-equal #xff0000 (pixel 64 208))
      ;; Two is selected: gray; One is not
      (is-equal #xcecece (pixel 30 (+ 131 17 14)))
      (is-equal #xffffff (pixel 30 (+ 131 14)))
      (let ((y (+ +view-top+ 131 (* 2 17) 8)))
        (clairn/browser:browser-event browser (list :mouse-down 10 y 1))
        (clairn/browser:browser-event browser (list :mouse-up 10 y 1)))
      (clairn/browser::browser-run-loop browser)
      (is-equal "2 1" (browser-js browser "s.selectedIndex + ' ' + changes"))
      (is-equal #xcecece (pixel 30 (+ 131 34 14)))
      (is-equal #xffffff (pixel 30 (+ 131 17 14))))))

#-(and clysm (not clysm-native))
(deftest a-line-broken-at-a-soft-hyphen-ends-with-a-hyphen
  ;; a line that breaks at a soft hyphen shows a hyphen (it was not
  ;; drawn), outside the inline boxes as in Chrome; with hyphens: none
  ;; the word is not broken there
  (let* ((browser (open-test-browser
                   "<body style='margin:0;font:20px/30px sans-serif'><div style='width:130px'><span id=s>extra&shy;ordinary&shy;ily</span></div><span id=e>extra</span><div style='width:130px;hyphens:none'><span id=n>extra&shy;ordinary</span></div>"))
         (canvas (clairn/platform:make-canvas (clairn/browser:browser-width browser)
                                              (clairn/browser:browser-height browser)))
         (pixels (progn (clairn/browser:browser-draw browser canvas)
                        (clairn/platform:canvas-pixels canvas)))
         (dark nil))
    (is-equal "2 true 1"
              (browser-js browser "var r = s.getClientRects();
[r.length, Math.abs(r[0].width - e.getBoundingClientRect().width) < 1, n.getClientRects().length].join(' ')"))
    ;; something is drawn on the first line after "extra" (about 46 px)
    (loop for y from 0 below 30
          do (loop for x from 50 below 130
                   do (when (< (ldb (byte 8 8)
                                    (aref pixels (+ (* (+ y +view-top+)
                                                       (clairn/platform:canvas-width canvas))
                                                    x)))
                               128)
                        (setf dark t))))
    (is dark)))

#-(and clysm (not clysm-native))   ; (text is measured by the canvas of the Electron shell)
(deftest a-word-split-anywhere-is-cut-at-its-shaped-width
  ;; overflow-wrap: anywhere cuts a word where its shaped width (the font
  ;; kerns "AV") no longer fits, not where the sum of the widths of its
  ;; characters does: a line as wide as the first ten characters set
  ;; together holds all ten
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:20px/30px sans-serif'><span id=s style='white-space:nowrap'>AVAVAVAVAV</span><div id=d style='overflow-wrap:anywhere'>AVAVAVAVAVAVAVAV</div>")))
    (is-equal "10"
              (browser-js browser "d.style.width = (s.getBoundingClientRect().width + 0.005) + 'px';
var t = d.firstChild, top = null, n = 0;
for (var i = 0; i < t.length; i++) {
  var r = document.createRange(); r.setStart(t, i); r.setEnd(t, i + 1);
  var y = r.getBoundingClientRect().top;
  if (top === null) top = y;
  if (Math.abs(y - top) < 1) n++;
}
String(n)"))))

(defparameter +line-starts-js+
  "Array.from(document.querySelectorAll('.t'), function (d) {
  var walker = document.createTreeWalker(d, 4), t, lines = [], top = null, cur = '';
  while ((t = walker.nextNode())) {
    for (var i = 0; i < t.length; i++) {
      var r = document.createRange(); r.setStart(t, i); r.setEnd(t, i + 1);
      var b = r.getBoundingClientRect();
      // (a space where the line wraps has no width: the caret there)
      if ((b.width === 0 && b.height === 0) || (b.width === 0 && t.data[i] === ' ')) continue;
      if (top !== null && Math.abs(b.top - top) > 1) { lines.push(cur); cur = ''; }
      top = b.top; cur += t.data[i];
    }
  }
  lines.push(cur);
  return lines.join('|');
}).join(' / ')"
  "The text of each line of the elements of class t, lines joined by |.")

#-(and clysm (not clysm-native))
(deftest overflow-wrap-cuts-a-word-only-without-another-break
  ;; overflow-wrap cuts a word only when its line has no other place to
  ;; break: the word that does not fit after "see " and after "aaaa-"
  ;; starts the next line, and is cut there
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:20px/30px monospace'><div class=t style='width:120px;overflow-wrap:anywhere'>see bbbbbbbbbbbbbbb</div><div class=t style='width:120px;overflow-wrap:break-word'>aaaa-bbbbbbbbbbbbbbb</div>")))
    (is-equal "see|bbbbbbbbbbbb|bbb / aaaa-|bbbbbbbbbbbb|bbb"
              (browser-js browser +line-starts-js+))))

#-(and clysm (not clysm-native))   ; (text is measured by the canvas of the Electron shell)
(deftest break-all-counts-the-kerning-between-letters
  ;; word-break: break-all makes every letter a word of its own; the
  ;; kerning between them ("AV") still counts, so a line as wide as the
  ;; first ten characters set together holds all ten
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:20px/30px sans-serif'><span id=s style='white-space:nowrap'>AVAVAVAVAV</span><div id=d class=t style='word-break:break-all'>AVAVAVAVAVAVAVAV</div>")))
    (is-equal "AVAVAVAVAV|AVAVAV"
              (browser-js browser (concatenate 'string "d.style.width = (s.getBoundingClientRect().width + 0.005) + 'px';"
                                               +line-starts-js+)))))

#-(and clysm (not clysm-native))
(deftest a-run-of-flags-breaks-between-pairs
  ;; regional indicators pair into flags: a line may break after every
  ;; second one (and after a lone one at the end), not inside a flag
  (when (clairn/platform/sbcl-font::emoji-char
         (clairn/platform::open-font '("sans-serif") 16d0 400 nil) #x1F1EF)
    (let ((browser (open-test-browser
                    (concatenate
                     'string
                     "<body style='margin:0;font:16px sans-serif'><span id=s>&#x1F1EF;&#x1F1F5;</span>"
                     "<div id=d class=t>&#x1F1EF;&#x1F1F5;&#x1F1FA;&#x1F1F8;&#x1F1EB;&#x1F1F7;"
                     "&#x1F1E9;&#x1F1EA;&#x1F1EC;&#x1F1E7;&#x1F1EE;&#x1F1F9;&#x1F1E8;</div>"))))
      (is-equal (format nil "~{~A~}|~{~A~}|~{~A~}"
                        (mapcar #'code-char '(#x1F1EF #x1F1F5 #x1F1FA #x1F1F8 #x1F1EB #x1F1F7))
                        (mapcar #'code-char '(#x1F1E9 #x1F1EA #x1F1EC #x1F1E7 #x1F1EE #x1F1F9))
                        (mapcar #'code-char '(#x1F1E8)))
                (browser-js browser (concatenate 'string "d.style.width = (s.getBoundingClientRect().width * 3.5) + 'px';"
                                                 +line-starts-js+))))))

#-(and clysm (not clysm-native))
(deftest date-and-time-inputs-show-fields-and-an-icon
  ;; as Chrome in Japanese: the fields with separators (placeholders when
  ;; empty), as wide as the fields with room for a six-digit year, and a
  ;; calendar (a clock for a time) drawn at the end
  (let* ((browser (open-test-browser
                   "<body style='margin:0'><input type=date id=a><input type=date id=b value=2024-03-05><input type=time id=c value='13:45'><input type=week id=d value=bad><br><select id=s><option>One</select>"))
         (document (clairn/browser:page-document (clairn/browser:browser-page browser))))
    (flet ((box (id) (clairn/dom:element-box (clairn/dom:get-element-by-id document id))))
      (is-equal " 年 /月/日" (clairn/layout/tree::form-control-text (clairn/dom:get-element-by-id document "a")))
      (is-equal "2024/03/05" (clairn/layout/tree::form-control-text (clairn/dom:get-element-by-id document "b")))
      (is-equal "13:45" (clairn/layout/tree::form-control-text (clairn/dom:get-element-by-id document "c")))
      (is-equal "----年第--週" (clairn/layout/tree::form-control-text (clairn/dom:get-element-by-id document "d")))
      (is-equal '("2024" "/" "03" "/" "05" " " "07" ":" "08" ":" "09")
                (clairn/layout/tree::date-input-fields "datetime-local" "2024-03-05T07:08:09"))
      (is-equal '("2024" "年" "12" "月") (clairn/layout/tree::date-input-fields "month" "2024-12"))
      (is-equal '("--" ":" "--") (clairn/layout/tree::date-input-fields "time" "25:00"))
      ;; Chrome: 108.33 px and 71 px with the same fonts
      (is (< (abs (- (clairn/layout:box-width (box "a")) (clairn/layout:box-width (box "b")))) 0.01))
      (is (< 90 (clairn/layout:box-width (box "a")) 130))
      (is (< 55 (clairn/layout:box-width (box "c")) 90))
      ;; the calendar: its top is a dark band 2.5 px below the top of the
      ;; content box, at its right end
      (let* ((a (box "a"))
             (x (round (- (clairn/layout:box-width a) 2 6.6)))
             (y (+ 2 (round (/ (clairn/layout:box-height a) 2)) -5)))
        (is (< (ldb (byte 8 8) (window-pixel browser x y)) 128)))
      ;; the arrow of a drop-down select
      (let* ((s (box "s"))
             (top (+ (clairn/layout:box-y s)))
             (x (round (- (clairn/layout:box-width s) 9.5)))
             (y (round (+ top (/ (clairn/layout:box-height s) 2) 1))))
        (is (< (ldb (byte 8 8) (window-pixel browser x y)) 128))
        (is (> (ldb (byte 8 8) (window-pixel browser (- x 6) (- y 4))) 128))))))

#-(and clysm (not clysm-native))
(deftest date-input-fields-have-padding
  ;; each field of a date or time input is in a box with 1px of padding on
  ;; each side (Chrome's ::-webkit-datetime-edit-*-field): the separator
  ;; after the year starts 2px after the year's text; a disabled input
  ;; has no picker icon
  (let* ((browser (open-test-browser
                   "<body style='margin:0'><input type=date id=a value=2024-03-05><br><input type=date id=b disabled value=2024-03-05>"))
         (document (clairn/browser:page-document (clairn/browser:browser-page browser)))
         (a (clairn/dom:element-box (clairn/dom:get-element-by-id document "a")))
         (children (clairn/layout:box-children a))
         (year (first children)))
    (is-equal '(:inline :text :inline :text :inline)
              (mapcar #'clairn/layout:box-kind children))
    (is-equal '(1d0 1d0) (list (clairn/layout:box-padding-left year)
                               (clairn/layout:box-padding-right year)))
    (is-equal "2024" (clairn/layout/box::box-text (first (clairn/layout:box-children year))))
    ;; the calendar of the enabled input is drawn, that of the disabled one not
    (let ((b (clairn/dom:element-box (clairn/dom:get-element-by-id document "b")))
           (x (round (- (clairn/layout:box-width a) 2 6.6))))
      (is (< (ldb (byte 8 8) (window-pixel browser x (+ 2 (round (/ (clairn/layout:box-height a) 2)) -5)))
             128))
      (is (> (ldb (byte 8 8) (window-pixel browser x (round (+ (clairn/layout:box-y b) 2
                                                                  (/ (clairn/layout:box-height b) 2) -5))))
             200)))))

#-(and clysm (not clysm-native))
(deftest buttons-drawn-with-a-thin-line
  ;; a button that the page does not decorate is drawn as Chrome draws it:
  ;; a 1px gray line (fainter when disabled) around the fill, not the 2px
  ;; outset border; a decorated one keeps its CSS border
  (let ((browser (open-test-browser
                  "<body style='margin:0'><button style='width:60px;height:30px'></button><br><button disabled style='width:60px;height:30px'></button><br><button style='width:60px;height:30px;border-color:#00f'></button>")))
    (flet ((pixel (x y) (logand #xFFFFFF (window-pixel browser x y))))
      (is-equal #x767676 (pixel 0 15))
      (is-equal #xEFEFEF (pixel 1 15))
      ;; disabled: a faint line and fill (Chrome: 208 and 238 over white)
      (is (<= 200 (ldb (byte 8 0) (pixel 0 45)) 215))
      (is (<= 233 (ldb (byte 8 0) (pixel 1 45)) 243))
      (is-equal #x0000FF (pixel 1 75)))))

#-(and clysm (not clysm-native))
(deftest an-indeterminate-progress-bar-moves
  ;; the piece of an indeterminate progress bar goes to and fro with the
  ;; time: where it is drawn follows *progress-phase*
  (let* ((browser (open-test-browser "<body style='margin:0'><progress></progress><progress value=1></progress>"))
         (boxes (clairn/browser::page-boxes (clairn/browser:browser-page browser))))
    (flet ((piece-x (phase)
             (let* ((clairn/paint:*progress-phase* phase)
                    (clairn/paint:*painted-indeterminate-progress* nil)
                    (items (clairn/paint:paint-document boxes))
                    (piece (find-if (lambda (item)
                                      (and (eq (svref item 0) :rrect)
                                           (let ((c (svref item 5)))
                                             (and (= (clairn/css:color-b c) 255)
                                                  (= (clairn/css:color-g c) 117)))))
                                    items)))
               (is clairn/paint:*painted-indeterminate-progress*)
               (svref piece 1))))
      (is (< (piece-x 0) 1))
      (is (< 120 (piece-x 1) 130))       ; 0.8 of 160 px
      (is (< 60 (piece-x 0.5d0) 70)))
    (let ((p (clairn/browser/loader::progress-phase))) (is (<= 0 p 1)))))

#-(and clysm (not clysm-native))
(deftest block-aspect-ratio-and-flex-max-content
  ;; aspect-ratio gives a block its height (or, with a definite height, its
  ;; width); max-width: max-content limits a growing flex item
  (let ((browser (open-test-browser "<body style='margin:0'><div id=a style='width:400px;aspect-ratio:4/1'></div><div id=b style='width:400px;aspect-ratio:4/1;padding:10px;box-sizing:border-box'></div><div id=c style='height:50px;aspect-ratio:2;float:left'></div><div style='display:flex;width:600px;clear:both'><span id=d style='flex:1;max-width:max-content'>abc</span><span id=e style='flex:1'>x</span></div>")))
    (is-equal "100 100 100 true"
              (browser-js browser "[a.offsetHeight, b.offsetHeight, c.offsetWidth, d.offsetWidth < 100].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest aspect-ratio-intrinsic-keyword-width
  ;; with a definite height, the min-content and max-content widths are
  ;; the width that the ratio gives (also with content wider than that)
  (let ((browser (open-test-browser "<body style='margin:0'><div id=a style='display:flex;aspect-ratio:4/1;height:50px;width:max-content'></div><div id=b style='aspect-ratio:4/1;height:20px;width:max-content'>some long text that is wider</div><div style='float:left'><div id=c style='aspect-ratio:4/1;height:50px'></div></div>")))
    (is-equal "200 80 200"
              (browser-js browser "[a.offsetWidth, b.offsetWidth, c.parentNode.offsetWidth].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest line-clamp-counts-lines-of-descendant-blocks
  ;; -webkit-line-clamp counts the lines in the blocks inside; the box (and
  ;; the block with the last line shown) ends after that line
  (let ((browser (open-test-browser "<body style='margin:0;font:12px/18px sans-serif'><div id=a style='display:-webkit-box;-webkit-box-orient:vertical;-webkit-line-clamp:3;overflow:hidden;width:300px'><p id=b style='margin:0'>one two</p><p id=c style='margin:0 0 5px'>three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen sixteen seventeen eighteen nineteen twenty twenty-one twenty-two twenty-three</p><p style='margin:0'>after</p></div>")))
    (is-equal "54 18 36"
              (browser-js browser "[a.offsetHeight, b.offsetHeight, c.offsetHeight].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest collapsible-space-before-inline-box-end
  ;; a collapsible space at the end of a line is removed also when the end
  ;; of an inline box follows it, and that end stays on the line
  (let ((browser (open-test-browser "<body style='margin:0;font:12px sans-serif'><div><span id=a>abc </span></div><div><span id=b>abc</span></div><div style='float:left'><span id=c style='padding-right:4px'>abc </span></div><div style='clear:left;width:60px'><a id=d>aaa bbb </a><a>ccc ddd </a>eee</div>")))
    (is-equal "true true 17"
              (browser-js browser "[a.getBoundingClientRect().width == b.getBoundingClientRect().width, c.getBoundingClientRect().height == 17 && c.parentNode.offsetHeight == 17, d.getBoundingClientRect().height].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest scrollbar-thumb-over-layers-inside
  ;; the thumb of a scroll container that is not a stacking context is
  ;; painted over the positioned boxes inside it (and only once); with a
  ;; layer of z-index 1 inside, over that one too
  (dolist (html '("<body style='margin:0'><div style='overflow:auto;width:200px;height:100px'><div style='position:relative;height:300px;background:rgb(255,0,0)'></div><div style='position:relative;height:10px;background:rgb(0,0,255)'></div></div><div style='position:relative;height:10px;background:rgb(0,255,0)'></div>"
                  "<body style='margin:0'><div style='position:relative;overflow:auto;width:200px;height:100px'><div style='position:absolute;width:100px;height:300px;background:rgb(255,0,0)'></div><div style='position:relative;z-index:1;height:10px;background:rgb(0,0,255)'></div></div>"))
    (let* ((browser (open-test-browser html))
           (boxes (clairn/browser::page-boxes (clairn/browser:browser-page browser)))
           (items (clairn/paint:paint-document boxes)))
      (flet ((position-of (test)
               (position-if (lambda (item)
                              (some (lambda (v) (and (typep v 'clairn/css/values::color) (funcall test v)))
                                    item))
                            items)))
        (let ((thumb (position-of (lambda (c) (= (clairn/css:color-r c) (clairn/css:color-g c) 120))))
              (red (position-of (lambda (c) (= (clairn/css:color-r c) 255))))
              (blue (position-of (lambda (c) (= (clairn/css:color-b c) 255))))
              (green (position-of (lambda (c) (= (clairn/css:color-g c) 255)))))
          (is (and thumb red blue (< red thumb) (< blue thumb)))
          ;; (and under what comes after the scroll container)
          (is (or (null green) (< thumb green)))
          (is (= 1 (count-if (lambda (item)
                               (and (eq (svref item 0) :rrect)
                                    (= (clairn/css:color-r (svref item 5)) 120)))
                             items))))))))

#-(and clysm (not clysm-native))
(deftest inline-block-baselines-of-controls
  ;; as Chrome: an empty button sits on the bottom of its content box; the
  ;; text of a button too short for it starts at its top (not centered
  ;; above it); a textarea sits on its bottom margin edge; a last block
  ;; child that clips its overflow gives its bottom margin edge
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:16px sans-serif'>
<div><span id=r1 style='display:inline-block;width:40px;height:40px'></span><button id=b style='width:40px;height:40px;margin:0'></button></div>
<div><span id=s>x</span><button id=t style='font:inherit;padding:0;border:0;margin:0;height:10px'>x</button></div>
<div><span id=r2 style='display:inline-block;width:10px;height:10px'></span><textarea id=a style='margin:0'>a</textarea></div>
<div><span id=r3 style='display:inline-block;width:10px;height:10px'></span><span id=o style='display:inline-block;padding-bottom:20px'><div>a</div><div style='overflow:hidden;height:30px;margin-bottom:7px'>b</div></span></div>")))
    (is-equal "3 0 0 20"
              (browser-js browser "function r(id) { return document.getElementById(id).getBoundingClientRect() }
[r('b').top - r('r1').top, r('t').top - r('s').top, r('a').bottom - r('r2').bottom,
 r('o').bottom - r('r3').bottom].join(' ')"))))

(defun page-layout-count (browser)
  "How many times the page of BROWSER has been laid out."
  (let ((cell (getf (clairn/browser/scripting::page-timings (clairn/browser:browser-page browser)) :layout)))
    (if cell (car cell) 0)))

#-(and clysm (not clysm-native))
(deftest opacity-and-transform-changes-are-only-painted
  ;; a script that changes the opacity or the transform of an element
  ;; (as a fade-in does each frame) does not make the page laid out again:
  ;; the boxes take the new styles, the transform moves the box and what
  ;; is in it; the page then looks and measures as when laid out anew
  (let* ((html "<style>body{margin:0}#a{width:100px;height:50px;background:rgb(255,0,0);transform:translateX(10px)}#b{position:fixed;left:0;top:0;width:10px;height:10px;background:blue}</style><div id=a><span id=s>x</span><div id=b></div></div><div id=c>c</div>")
         (browser (open-test-browser html)))
    (is-equal "10" (browser-js browser "String(a.getBoundingClientRect().left)"))
    (let ((before (page-layout-count browser)))
      (is-equal "40 40 40 0.5"
                (browser-js browser "a.style.transform = 'translateX(40px)'; a.style.opacity = '0.5'; [a.getBoundingClientRect().left, s.getBoundingClientRect().left, b.getBoundingClientRect().left, getComputedStyle(a).opacity].join(' ')"))
      (is-equal before (page-layout-count browser))
      (clairn/browser::browser-settle browser)
      (let ((pixel (window-pixel browser 70 25)))
        (is-equal before (page-layout-count browser))
        ;; as the page with those styles from the start
        (let ((fresh (open-test-browser
                      (clairn/util:concat html "<style>#a{transform:translateX(40px);opacity:.5}</style>"))))
          (is-equal (window-pixel fresh 70 25) pixel)
          (is-equal (window-pixel fresh 45 5) (window-pixel browser 45 5))))
      ;; from none to a transform: the fixed box is placed in it (laid out)
      (browser-js browser "a.style.transform = 'none'; c.style.transform = 'translateY(5px)'; a.offsetWidth")
      (is (> (page-layout-count browser) before)))))

#-(and clysm (not clysm-native))
(deftest animations-of-opacity-are-only-painted
  ;; a running fade-in (of an element and of a ::before) paints its frames
  ;; without laying the page out each frame
  (let ((browser (open-live-test-browser
                  "<style>@keyframes k{from{opacity:0;transform:translateY(20px)}to{opacity:1;transform:translateY(0)}}#e{animation:k .5s linear}#f::before{content:'b';animation:k .5s linear}</style><div id=e>e</div><div id=f>f</div>")))
    (let ((before (page-layout-count browser)))
      (dotimes (i 5)
        (clairn/browser::browser-wait browser 60)
        (window-pixel browser 0 0))
      (is (< (- (page-layout-count browser) before) 2))
      (is (plusp (getf (clairn/browser::page-data (clairn/browser:browser-page browser))
                       :paint-only-restyles 0))))))

#-(and clysm (not clysm-native))
(deftest settled-infinite-animations-do-not-restyle-each-frame
  ;; without a window an animation that repeats forever is not shown: its
  ;; element is not restyled each frame (it was, every 16 ms, and the
  ;; commands waited until their time ran out); one that ends shows its end
  (let* ((browser (open-test-browser
                   "<style>@keyframes k{from{opacity:.2}to{opacity:.6}}#e{animation:k 2s infinite}#f{animation:k 10s forwards}</style><div id=e>e</div><div id=f>f</div>"))
         (page (clairn/browser:browser-page browser)))
    (setf (getf (clairn/browser::page-data page) :timings) nil)
    (let ((start (clairn/platform:current-time-ms)))
      (clairn/browser::browser-run-loop browser)
      (is (< (- (clairn/platform:current-time-ms) start) 1000)))
    (is-equal nil (clairn/browser/scripting::page-timings page))
    (is-equal "1 0.6" (browser-js browser "getComputedStyle(e).opacity + ' ' + getComputedStyle(f).opacity"))))

#-(and clysm (not clysm-native))
(deftest style-changes-restyle-only-the-element-despite-has
  ;; with :has() in the sheets, a change of the style attribute (or of an
  ;; animation) computes again only the styles under the element (the
  ;; whole document was), as no selector depends on it; unless a selector
  ;; looks at the style attribute
  (let ((browser (open-test-browser
                  "<style>body:has(#x) p{color:green} #a[style*=opacity]~p{color:rgb(255,0,0)}</style><div id=a>a</div><p id=p>p</p><div id=x></div>")))
    (is-equal "rgb(255, 0, 0) 0.5"
              (browser-js browser "a.style.opacity = '0.5'; getComputedStyle(p).color + ' ' + getComputedStyle(a).opacity")))
  (let* ((browser (open-test-browser
                   "<style>body:has(#x) p{color:green}</style><div id=a>a</div><p id=p>p</p><div id=x></div>"))
         (page (clairn/browser:browser-page browser)))
    (setf (getf (clairn/browser::page-data page) :timings) nil)
    (is-equal "rgb(0, 128, 0) 0.5"
              (browser-js browser "a.style.opacity = '0.5'; getComputedStyle(p).color + ' ' + getComputedStyle(a).opacity"))
    (is-equal nil (getf (clairn/browser/scripting::page-timings page) :style))
    (is (getf (clairn/browser/scripting::page-timings page) :style-part))))

#-(and clysm (not clysm-native))
(deftest links-that-are-not-sheets-do-not-restyle-the-document
  ;; a <link> that is no style sheet (preload), put in or taken out, leaves
  ;; the list of sheets as it was: the styles are not all computed again.
  ;; A sheet added, a rule inserted, the media of a sheet changed, or a
  ;; <style> in a shadow tree do
  (let* ((browser (open-test-browser
                   "<style>p{color:green}</style><p id=p>p</p><div id=h></div>"))
         (page (clairn/browser:browser-page browser)))
    (flet ((full-restyles (js)
             (setf (getf (clairn/browser::page-data page) :timings) nil)
             (browser-js browser js)
             (car (getf (clairn/browser/scripting::page-timings page) :style '(0)))))
      (is-equal 0 (full-restyles "var l = document.createElement('link'); l.rel = 'preload'; l.href = 'x.js'; document.head.append(l); p.offsetWidth; l.remove(); p.offsetWidth"))
      (is-equal "rgb(0, 128, 0)" (browser-js browser "getComputedStyle(p).color"))
      (is-equal 1 (full-restyles "document.styleSheets[0].insertRule('p{color:rgb(1,2,3)}', 1); p.offsetWidth"))
      (is-equal "rgb(1, 2, 3)" (browser-js browser "getComputedStyle(p).color"))
      (is-equal 1 (full-restyles "var s = document.createElement('style'); s.textContent = 'p{color:rgb(4,5,6)}'; document.head.append(s); p.offsetWidth"))
      (is-equal "rgb(4, 5, 6)" (browser-js browser "getComputedStyle(p).color"))
      (is-equal 1 (full-restyles "s.media = 'print'; p.offsetWidth"))
      (is-equal "rgb(1, 2, 3)" (browser-js browser "getComputedStyle(p).color"))
      (is-equal 1 (full-restyles "var r = h.attachShadow({mode: 'open'}); r.innerHTML = '<style>b{color:rgb(7,8,9)}</style><b id=b>b</b>'; h.offsetWidth"))
      (is-equal "rgb(7, 8, 9)" (browser-js browser "getComputedStyle(h.shadowRoot.getElementById('b')).color")))))

#-(and clysm (not clysm-native))
(deftest form-state-is-matched-by-the-signature-of-the-form
  ;; as Chrome: a control gets the state of the control of the same name and
  ;; type in the form of the same signature (its action without the query,
  ;; the names of its first two controls, how many forms before it had the
  ;; same), not in the form at the same position.  select-one and
  ;; select-multiple are not the same type.  (Without the back/forward cache.)
  (let* ((clairn/browser/window::*page-cache-limit* 0)
         (browser (open-test-browser
                  "<script>var k = history.length; if (k > 1) document.write('<form action=http://e.test/x><input name=q id=n></form><select name=s id=s0><option>a<option>b</select>')</script><form action='http://e.test/y?s=1'><input name=q id=q></form><form action='http://e.test/y?s=2'><input name=q id=q2></form><select name=s id=s multiple><option>a<option>b</select>")))
    (browser-js browser "q.value = 'A'; q2.value = 'B'; s.options[1].selected = true; 1")
    (clairn/browser:browser-navigate browser "data:text/html,other")
    (clairn/browser::browser-run-loop browser)
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "2||A|B|a|true"
              (browser-js browser "[k, n.value, q.value, q2.value, s0.value, s.options[1].selected].join('|')"))))

#-(and clysm (not clysm-native))
(deftest frame-push-state-is-in-the-session-history
  ;; as Chrome (the joint session history): pushState in an iframe adds an
  ;; entry; going back and forward gives the frame its entries (popstate in
  ;; the frame), the page keeps its URL.  The frame's history.back() goes
  ;; back too.  (They were not in the history: back left the page.)
  (let ((browser (open-test-browser
                  "<iframe id=f srcdoc=\"<script>addEventListener('popstate', e => { parent.pops = (parent.pops || '') + JSON.stringify(e.state) })</script>\"></iframe>")))
    (clairn/browser::browser-run-loop browser)
    (let ((top (clairn/browser:browser-url browser)))
      ;; (a fragment alone resolves against the base URL of the srcdoc
      ;; document, that of the page, a data: URL: it cannot replace
      ;; about:srcdoc, a SecurityError as in Chrome)
      (browser-js browser "f.contentWindow.history.pushState({n: 1}, '', 'about:srcdoc#one'); 1")
      (browser-js browser "f.contentWindow.history.pushState({n: 2}, '', 'about:srcdoc#two'); 1")
      (is-equal "3" (browser-js browser "history.length"))
      (is-equal "3" (browser-js browser "f.contentWindow.history.length"))
      (clairn/browser:browser-back browser)
      (clairn/browser::browser-run-loop browser)
      (is-equal top (clairn/browser:browser-url browser))
      (is-equal "{\"n\":1} #one {\"n\":1}"
                (browser-js browser "pops + ' ' + f.contentWindow.location.hash + ' ' + JSON.stringify(f.contentWindow.history.state)"))
      (browser-js browser "f.contentWindow.history.back(); 1")
      (clairn/browser::browser-settle browser)
      (clairn/browser::browser-run-loop browser)
      (is-equal "{\"n\":1}null  null"
                (browser-js browser "pops + ' ' + f.contentWindow.location.hash + ' ' + JSON.stringify(f.contentWindow.history.state)"))
      (clairn/browser:browser-forward browser)
      (clairn/browser:browser-forward browser)
      (clairn/browser::browser-run-loop browser)
      (is-equal "#two {\"n\":2}"
                (browser-js browser "f.contentWindow.location.hash + ' ' + JSON.stringify(f.contentWindow.history.state)"))
      (is-equal top (clairn/browser:browser-url browser)))))

#-(and clysm (not clysm-native))
(deftest frame-navigation-is-in-the-session-history
  ;; as Chrome: a frame that goes to another document (a src set later, a
  ;; link in it) adds an entry; back loads the frame's document before, and
  ;; the page stays (it went to the page before)
  (let ((browser (open-test-browser "<p>first</p>")))
    (clairn/browser:browser-navigate
     browser (test-data-url "<iframe id=f src='data:text/html,<p>A'></iframe>"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "A" (frame-js browser "f" "document.body.textContent"))
    (browser-js browser "f.src = 'data:text/html,<p>B'; 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "B" (frame-js browser "f" "document.body.textContent"))
    (is-equal "3" (browser-js browser "history.length"))
    (browser-js browser "window.mark = 1; 1")
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "A 1" (format nil "~A ~A" (frame-js browser "f" "document.body.textContent")
                            (browser-js browser "window.mark")))
    (clairn/browser:browser-forward browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "B 3" (frame-js browser "f" "document.body.textContent + ' ' + history.length"))
    (clairn/browser:browser-back browser)
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "first" (browser-js browser "document.body.textContent"))))

#-(and clysm (not clysm-native))
(deftest a-removed-frame-leaves-its-entries-to-no-frame
  ;; HTML (destroy a child navigable): the entries of a frame that was
  ;; removed do not take the frame put in its place anywhere; back from
  ;; that frame's own entry goes to its first document
  (let ((browser (open-test-browser "<iframe id=f src='data:text/html,<p>A'></iframe>")))
    (browser-js browser "f.src = 'data:text/html,<p>B'; 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "B" (frame-js browser "f" "document.body.textContent"))
    (browser-js browser "f.remove(); var g = document.createElement('iframe'); g.id = 'g'; g.src = 'data:text/html,<p>C'; document.body.append(g); 1")
    (clairn/browser::browser-run-loop browser)
    (browser-js browser "g.src = 'data:text/html,<p>D'; 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "D" (frame-js browser "g" "document.body.textContent"))
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "C" (frame-js browser "g" "document.body.textContent"))))

#-(and clysm (not clysm-native))
(deftest the-first-blank-document-of-a-frame-navigates
  ;; as Chrome (#277): location.href set on the about:blank that a frame
  ;; has before its src loads navigates the frame; a relative URL is
  ;; resolved against the document of the script that sets it
  (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                              :scripting t))
        (clairn/script:*console-to-stderr* nil))
    (clairn/browser:browser-navigate
     browser (concatenate 'string "file://"
                          (namestring (truename "tests/data/frames/blank-href.html"))))
    (clairn/browser::browser-run-loop browser)
    (is-equal "sub" (frame-js browser "f" "document.body.textContent.trim()"))))

#-(and clysm (not clysm-native))
(deftest a-frame-navigation-before-its-load-replaces
  ;; as Chrome (#277): a frame that navigates itself before its load event
  ;; and pageshow end (while it is parsed, in onload) replaces its entry;
  ;; once they ended (a timer), it adds one; a link followed (also by a
  ;; script's click) adds one (#296)
  (flet ((run (script)
           (let ((browser (open-test-browser
                           (format nil "<iframe id=f src=\"data:text/html,<p>A</p><script>~A</script>\"></iframe>"
                                   script))))
             (format nil "~A ~A" (frame-js browser "f" "document.body.textContent")
                     (browser-js browser "history.length")))))
    (is-equal "S 1" (run "location.href = 'data:text/html,S'"))
    (is-equal "S 1" (run "onload = () => location.href = 'data:text/html,S'"))
    (is-equal "S 2" (run "onload = () => setTimeout(() => location.href = 'data:text/html,S', 10)"))
    (is-equal "S 2" (run "onload = () => { const a = document.createElement('a'); a.href = 'data:text/html,S'; document.body.append(a); a.click() }"))))

#-(and clysm (not clysm-native))
(deftest navigation-to-a-blob-url
  ;; File API (#285): an iframe and location go to a blob: URL that
  ;; URL.createObjectURL made (the store is the browser's, so another
  ;; window can fetch it too); a revoked URL loads nothing.  (The page is of
  ;; a data: URL, so the frame is of another, opaque, origin.)
  (let ((browser (open-test-browser
                  "<script>var u = URL.createObjectURL(new Blob(['<p>B</p>'], {type: 'text/html'}))</script><iframe id=f></iframe><script>f.src = u</script>")))
    (is-equal "B blob:null/" (frame-js browser "f" "document.body.textContent + ' ' + location.href.slice(0, 10)"))
    (frame-js browser "f" "fetch(location.href).then(r => r.text()).then(t => window.got = t); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "<p>B</p>" (frame-js browser "f" "window.got"))
    (is-equal "#h" (frame-js browser "f" "history.pushState(null, '', location.href + '#h'); location.hash"))
    (browser-js browser "URL.revokeObjectURL(u); var g = document.createElement('iframe'); g.id = 'g'; g.src = u; document.body.append(g); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "" (frame-js browser "g" "document.body ? document.body.textContent : ''"))
    (browser-js browser "location.href = URL.createObjectURL(new Blob(['<p>top</p>'], {type: 'text/html'})); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "top blob:" (browser-js browser "document.body.textContent + ' ' + location.protocol"))))

#-(and clysm (not clysm-native))
(deftest frame-in-a-frame-navigation-is-in-the-session-history
  ;; as Chrome (WPT joint-session-history-only-fully-active): a link
  ;; followed in a frame of a frame, then one in the frame: two entries;
  ;; back gives the frame its first document again.  (Its frame is loaded
  ;; anew: Chrome gives it its last entry.)
  (let ((browser (open-test-browser
                  "<iframe id=f src=\"data:text/html,<a id=l href='data:text/html,<p>F2'>x</a><iframe id=g src='data:text/html,<a id=m href=data:text/html,G2>y</a><script>if (history.length == 1) onload = () => setTimeout(() => m.click(), 10)</script>'></iframe><script>if (history.length == 1) setTimeout(() => l.click(), 500)</script>\"></iframe>")))
    (clairn/browser::browser-run-loop browser)
    (is-equal "3 F2" (frame-js browser "f" "history.length + ' ' + document.body.textContent"))
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "3 x" (frame-js browser "f" "history.length + ' ' + document.body.textContent.slice(0, 1)"))))

#-(and clysm (not clysm-native))
(deftest frames-of-frames-return-to-their-entries
  ;; as Chrome (#147): the frame of a frame loaded again goes to the entry
  ;; that is traversed to; and so do the frames of a page loaded again
  ;; (not in the back/forward cache); reload loads the frames' src
  (let* ((clairn/browser/window::*cache-left-page* nil)
         (browser (open-test-browser
                   "<iframe id=f src=\"data:text/html,<a id=l href='data:text/html,<p>F2'>x</a><iframe id=g src='data:text/html,<a id=m href=data:text/html,G2>y</a><script>if (history.length == 1) onload = () => setTimeout(() => m.click(), 10)</script>'></iframe><script>if (history.length == 1) setTimeout(() => l.click(), 500)</script>\"></iframe>")))
    (flet ((frames ()
             (clairn/browser::browser-run-loop browser)
             (format nil "~A ~A"
                     (frame-js browser "f" "history.length + ' ' + document.body.textContent.slice(0, 1)")
                     (frame-js browser '("f" "g") "document.body.firstChild.textContent"))))
      (is-equal "3 F -" (frames))
      (clairn/browser:browser-back browser)
      (is-equal "3 x G2" (frames))
      (clairn/browser:browser-back browser)
      (is-equal "3 x y" (frames))
      (clairn/browser:browser-forward browser)
      (is-equal "3 x G2" (frames))
      (clairn/browser:browser-reload browser)
      (is-equal "3 x y" (frames))
      (clairn/browser:browser-forward browser)
      (is-equal "3 F -" (frames))
      ;; (the page is left and loaded again: entry 1)
      (clairn/browser:browser-back browser)
      (frames)
      (clairn/browser:browser-navigate browser "data:text/html,other")
      (clairn/browser::browser-run-loop browser)
      (clairn/browser:browser-back browser)
      (is-equal "3 x G2" (frames))
      (clairn/browser:browser-back browser)
      (is-equal "3 x y" (frames)))))

;;; ---- the device pixel ratio (srcset, image-set)

;; (the SVG image of a W x H rectangle of COLOR, as a data: URL in the
;; HTML of TEST-DATA-URL: its escapes are escaped)
(defun svg-rect-url (color w h)
  (format nil "data:image/svg+xml,%253Csvg%2520xmlns=%2522http://www.w3.org/2000/svg%2522%2520width=%2522~D%2522%2520height=%2522~D%2522%253E%253Crect%2520width=%2522~D%2522%2520height=%2522~D%2522%2520fill=%2522~A%2522/%253E%253C/svg%253E"
          w h w h color))

(deftest srcset-candidates-follow-the-device-pixel-ratio
  ;; as Chrome (#157): the lowest density that is enough, else the highest;
  ;; a w descriptor's density is its width over sizes; src is the 1x
  ;; candidate when there is none; a data: URL keeps its comma
  (let ((clairn/browser/media::*viewport-for-images* (cons 800d0 600d0)))
    (flet ((pick (ratio srcset &optional sizes src)
             (let ((clairn/css:*device-pixel-ratio* ratio))
               (multiple-value-list
                (clairn/browser/media::best-srcset-candidate srcset sizes src)))))
      (is-equal '("a" 1d0) (pick 1d0 "a 1x, b 1.5x, c 2x"))
      (is-equal '("b" 1.5d0) (pick 1.1d0 "a 1x, b 1.5x, c 2x"))
      (is-equal '("c" 2d0) (pick 1.75d0 "c 2x, a, b 1.5x"))
      (is-equal '("c" 2d0) (pick 3d0 "a 1x, b 1.5x, c 2x"))
      (is-equal '("s" 1d0) (pick 1d0 "c 2x" nil "s"))
      (is-equal '("c" 2d0) (pick 1.1d0 "c 2x" nil "s"))
      (is-equal '("c" 3d0) (pick 1d0 "c 3x"))
      (is-equal '("b" 1.5d0) (pick 1.25d0 "a 100w, b 150w, c 200w" "100px" "s"))
      (is-equal '("a" 2d0) (pick 1.5d0 "a 100w, c 200w" "(min-width: 900px) 100px, 50px"))
      (is-equal '("data:x,y" 2d0) (pick 2d0 "data:x,y 2x,data:z,w"))
      (is-equal '("data:z,w" 1d0) (pick 1d0 "data:x,y 2x,data:z,w"))
      (is-equal '("u,v" 1d0) (pick 1d0 "u,v,, x 2x")))))

(deftest image-set-follows-the-device-pixel-ratio
  ;; image-set(): the candidate for devicePixelRatio, with its resolution
  (let ((url (clairn/css:parse-image
              (first (clairn/css:component-values-from-string
                      "image-set('a.png' 1x, url(b.png) 2x, 'c.png' type('image/x') 3x)")))))
    (let ((clairn/css:*device-pixel-ratio* 1d0))
      (is (search "a.png" (clairn/css:css-url-string url)))
      (is-equal 1d0 (clairn/css:css-url-resolution url)))
    (let ((clairn/css:*device-pixel-ratio* 1.25d0))
      (is (search "b.png" (clairn/css:css-url-string url)))
      (is-equal 2d0 (clairn/css:css-url-resolution url)))
    (let ((clairn/css:*device-pixel-ratio* 4d0))
      (is (search "b.png" (clairn/css:css-url-string url))))))

(defun drawn-image-widths (browser)
  "The widths in px of the images that the display list of BROWSER's page
draws (those of :image and :mask items, and of masks of :layer items)."
  (let ((widths '()))
    (loop for item across (clairn/browser::page-display-list (clairn/browser::browser-page browser))
          do (loop for slot across item
                   do (dolist (value (if (consp slot) slot (list slot)))
                        (when (clairn/platform:image-p value)
                          (pushnew (clairn/platform:image-width value) widths)))))
    (sort widths #'<)))

#-(and clysm (not clysm-native))
(deftest triple-click-selects-a-paragraph
  ;; as Chrome: a triple click selects the paragraph, to the start of the
  ;; next one (the element after it, or after the line break); dragging
  ;; on goes by paragraphs; in a textarea, the line with its line break.
  ;; A selection from a line end has its line break (#131), and after
  ;; Ctrl+A the anchor and the focus are the first and the last caret
  ;; positions.
  (let* ((html "<body style='margin:0;font:16px/20px sans-serif'><p id=a style='margin:0'>alpha beta</p><p id=b style='margin:0'>second</p><div id=c>third<br>fourth</div><textarea id=t style='display:block;margin:0;font:16px/20px monospace'>one&#10;two&#10;three</textarea><script>s=getSelection(); f=n=>n.nodeType==3?n.data:n.id||n.nodeName; p=()=>JSON.stringify(s.toString())+' '+f(s.anchorNode)+'/'+s.anchorOffset+' '+f(s.focusNode)+'/'+s.focusOffset</script>")
         (lines (flet ((triple (x y &optional (up t))
                         (append (list (format nil "mouse-down ~D ~D count=1" x y)
                                       (format nil "mouse-up ~D ~D" x y)
                                       (format nil "mouse-down ~D ~D count=2" x y)
                                       (format nil "mouse-up ~D ~D" x y)
                                       (format nil "mouse-down ~D ~D count=3" x y))
                                 (and up (list (format nil "mouse-up ~D ~D" x y))))))
                  (script-output
                   (test-data-url html)
                   (append (triple 20 46) '("eval p()")
                           (triple 20 86) '("eval p()")
                           (triple 20 106 nil)
                           '("mouse-move 20 86" "mouse-move 20 66" "mouse-up 20 66" "eval p()"
                             "eval s.setBaseAndExtent(a.firstChild,10,c.firstChild,2); p()"
                             "key Ctrl+A" "eval p()")
                           (triple 10 150)
                           '("eval t.selectionStart+' '+t.selectionEnd"))))))
    (is-equal '("\"alpha beta\\n\\n\" alpha beta/0 b/0"
                "\"third\\n\" third/0 c/2"
                "\"second\\n\\nthird\\nfourth\\n\" BODY/3 second/0"
                "\"\\nsecond\\n\\nth\" alpha beta/10 third/2"
                "\"alpha beta\\n\\nsecond\\n\\nthird\\nfourth\\n\" alpha beta/0 BODY/4"
                "4 8")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest double-click-right-of-a-line-selects-its-line-break
  ;; as Chrome (#169): a double click to the right of the end of a line
  ;; that a <br> or the end of a block ends selects that line break (from
  ;; the end of the text to the next block), and at the end of the
  ;; document or of a line that wraps, the word nearest
  (let* ((html "<body style='margin:0;font:16px/20px monospace'><div id=a>one two<br>three</div><div id=b style='width:130px'>aaaa bbbb cccc dddd</div><p id=c style='margin:0'>end <b>bold</b></p><p id=d style='margin:0'>trail   </p><p id=e style='margin:0'>last</p><script>s=getSelection(); f=n=>n.nodeType==3?n.data:n.id||n.nodeName; p=()=>JSON.stringify(s.toString())+' '+f(s.anchorNode)+'/'+s.anchorOffset+' '+f(s.focusNode)+'/'+s.focusOffset</script>")
         (lines (flet ((double (x y)
                         (list (format nil "mouse-down ~D ~D count=1" x y)
                               (format nil "mouse-up ~D ~D" x y)
                               (format nil "mouse-down ~D ~D count=2" x y)
                               (format nil "mouse-up ~D ~D" x y)
                               "eval p()")))
                  (script-output (test-data-url html)
                                 (append (double 600 46) (double 600 66) (double 125 86)
                                         (double 600 126) (double 600 146) (double 600 166))))))
    (is-equal '("\"\\n\" a/1 a/2" "\"\\n\" three/5 b/0" "\"cccc\" aaaa bbbb cccc dddd/10 aaaa bbbb cccc dddd/14"
                "\"\\n\" bold/4 d/0" "\"\\n\" trail   /8 e/0" "\"last\" last/0 last/4")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest selecting-in-an-iframe
  ;; a drag, a triple click and Ctrl+A in a frame select in its document
  (let ((lines (script-output
                (test-data-url
                 "<body style='margin:0;font:16px/20px sans-serif'><p style='margin:0'>top text here</p><iframe id=f style='border:0;margin:0;display:block;width:400px;height:100px' srcdoc=\"<body style='margin:0;font:16px/20px sans-serif'><p style='margin:0'>inner alpha beta</p><p style='margin:0'>inner second</p></body>\"></iframe>")
                '("wait 300" "drag 10 60 100 80"
                  "eval JSON.stringify([getSelection().toString(), f.contentWindow.getSelection().toString()])"
                  "mouse-down 30 60 count=1" "mouse-up 30 60" "mouse-down 30 60 count=2"
                  "mouse-up 30 60" "mouse-down 30 60 count=3" "mouse-up 30 60"
                  "eval JSON.stringify([getSelection().toString(), f.contentWindow.getSelection().toString()])"
                  "key Ctrl+A"
                  "eval JSON.stringify([getSelection().toString(), f.contentWindow.getSelection().toString()])"))))
    (is-equal '("[\"\",\"ner alpha beta\\n\\ninner second\"]"
                "[\"\",\"inner alpha beta\\n\\n\"]"
                "[\"\",\"inner alpha beta\\n\\ninner second\"]")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest a-dragged-selection-scrolls-at-the-edge
  ;; the pointer near or beyond the edge of the scroll container under the
  ;; pointer at the first move, or of the page: it scrolls each 16 ms by
  ;; as far as the pointer is beyond the edge and 21 px more (as Chrome),
  ;; and the selection goes on to what is at the pointer
  (let ((lines (script-output
                (test-data-url
                 (format nil "<body style='margin:0;font:16px/20px sans-serif'><div id=box style='overflow:auto;height:100px;width:300px'>~{<p style='margin:0'>inner ~D</p>~}</div>~{<p style='margin:0'>line ~D</p>~}</body>"
                         (loop for i below 30 collect i) (loop for i below 100 collect i)))
                '("mouse-move 20 46" "mouse-down 20 46" "mouse-move 20 100" "mouse-move 20 200"
                  "wait 50"
                  "eval [scrollY, box.scrollTop, getSelection().focusNode.data].join()"
                  "mouse-up 20 200" "click 600 500"
                  "mouse-move 20 166" "mouse-down 20 166" "mouse-move 20 300" "mouse-move 20 650"
                  "wait 50"
                  "eval [scrollY, getSelection().focusNode.data].join()"
                  "mouse-up 20 650"))))
    ;; the container: 200 is 64 px below it, 85 a step; the page: 650 is
    ;; 50 px below the window, 71 a step; 3 steps
    (is-equal '("0,255,line 3" "213,line 36")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest a-dragged-selection-scrolls-a-frame
  ;; a frame is drawn and hit as far as it is scrolled; a selection
  ;; dragged in it scrolls it (the moves go to it, also outside it), and
  ;; within 20 px of its edge too (as Chrome); one from the page scrolls
  ;; the page (the scroll events of the scrollTo before come in a task:
  ;; wait for them before the log is emptied)
  (let ((lines (script-output
                (test-data-url
                 (format nil "<body style='margin:0;font:16px/20px sans-serif'><p style='margin:0'>top</p><iframe id=f style='border:0;display:block;width:300px;height:100px' srcdoc=\"<body style='margin:0;font:16px/20px sans-serif'>~{<p style=margin:0>inner ~D</p>~}\"></iframe>~{<p style='margin:0'>line ~D</p>~}<script>var fw, log = []; onload = () => { fw = f.contentWindow; fw.onscroll = () => log.push('f' + fw.scrollY) }; onscroll = () => log.push('w' + scrollY)</script></body>"
                         (loop for i below 30 collect i) (loop for i below 100 collect i)))
                '("wait 50"
                  "eval fw.scrollTo(0, 100); ''" "wait 30" "eval log.length = 0; ''"
                  "mouse-down 20 66" "mouse-up 20 66"
                  "eval fw.getSelection().anchorNode.data"
                  "eval fw.scrollTo(0, 0); ''" "wait 30" "eval log.length = 0; ''"
                  "mouse-down 20 66" "mouse-move 20 186" "wait 50"
                  "eval [log.join(' '), scrollY, fw.getSelection().focusNode.data].join()"
                  "mouse-up 20 186" "click 600 500"
                  "eval fw.scrollTo(0, 0); ''" "wait 30" "eval log.length = 0; ''"
                  "mouse-down 20 66" "mouse-move 20 150" "wait 50"
                  "eval log.join(' ')"
                  "mouse-up 20 150" "click 600 500"
                  "eval fw.scrollTo(0, 0); ''" "wait 30" "eval log.length = 0; ''"
                  "mouse-down 20 300" "mouse-move 20 640" "wait 50"
                  "eval [log.join(' '), fw.scrollY].join()"
                  "mouse-up 20 640"))))
    ;; 186 is 30 px below the frame: 51 a step; 150 is 6 px inside: 15; 640
    ;; is 40 px below the window: 61 (the page, under the pointer)
    (is-equal '("inner 5" "f51 f102 f153,0,inner 14" "f15 f30 f45" "w61 w122 w183,0")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest the-wheel-scrolls-what-is-under-the-pointer-in-a-frame
  ;; as Chrome (#191): the innermost scroll container under the pointer in
  ;; a frame, then (at its end) the frame's document, then the page
  (let* ((probe "eval log.join()+' '+f.contentDocument.getElementById('s').scrollTop+' '+f.contentWindow.scrollY+' '+scrollY")
         (lines (script-output
                 (test-data-url "<!doctype html><body style='margin:0;height:3000px'><iframe id=f style='border:0;margin:0;width:400px;height:200px;display:block' srcdoc=\"<!doctype html><body style='margin:0;height:600px'><div id=s style='overflow:auto;width:200px;height:100px;margin-left:200px'><div style='height:250px'></div></div>\"></iframe><script>log = []; onload = () => { f.contentWindow.onscrollend = () => log.push('fv' + f.contentWindow.scrollY); f.contentDocument.getElementById('s').onscrollend = (e) => log.push('fs' + e.target.scrollTop); onscrollend = () => log.push('top' + scrollY) }</script>")
                 (list "wait 100" "mouse-move 300 86" "scroll 100" "wait 50" probe
                       "scroll 100" "wait 50" probe "scroll 300" "wait 50" probe
                       "mouse-move 50 86" "scroll 300" "wait 50" probe
                       "scroll 100" "wait 50" probe))))
    (is-equal '("fs100 100 0 0" "fs100,fs150 150 0 0" "fs100,fs150,fv300 150 300 0"
                "fs100,fs150,fv300,fv400 150 400 0"
                "fs100,fs150,fv300,fv400,top100 150 400 100")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest fixed-boxes-of-a-frame-stay-in-its-viewport
  ;; as Chrome (#181): a fixed box of a frame's document is placed in the
  ;; frame's viewport, however far the frame and the page are scrolled;
  ;; it is drawn and hit there
  (let ((browser (open-test-browser
                  "<body style='margin:0;height:2000px'><iframe id=f style='margin:100px;width:300px;height:150px' srcdoc=\"<body style='height:1000px'><div id=r style='position:fixed;top:0;left:0;width:50px;height:20px;background:#f00'></div><div id=b style='position:fixed;bottom:5px;right:5px;width:30px;height:30px;background:#00f'></div><script>onload = () => { scrollTo(0, 100); parent.scrollTo(0, 50); parent.hit = [document.elementFromPoint(10, 10).id, document.elementFromPoint(270, 120).id].join() }</script>\"></iframe>")))
    ;; the frame's viewport is at 102, 52 of the page's
    (is-equal '(#xFF0000 #x0000FF #xFFFFFF)
              (list (page-pixel browser 110 60) (page-pixel browser 380 180)
                    (page-pixel browser 110 40)))
    (is-equal "r,b" (browser-js browser "hit"))
    (is-equal "0 115" (browser-js browser "var d = f.contentDocument; [d.getElementById('r').getBoundingClientRect().top, d.getElementById('b').getBoundingClientRect().top].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest the-geometry-of-a-frame-document-comes-from-its-layout
  ;; as Chrome (#212): the methods of a frame's document and its elements,
  ;; called from the parent, ask the frame's layout and scroll the frame
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0;height:2000px'><div style='height:50px'>top</div><iframe id=f style='border:0;width:300px;height:200px;display:block' srcdoc=\"<body style='margin:0;height:1000px'><div id=a style='height:30px'>aaa</div><div id=b style='height:30px'>bbb</div>\"></iframe>")))
    (is-equal "b,b BODY HTML,bbb,30,30,20,20,0,10,b"
              (browser-js browser "var d = f.contentDocument, b = d.getElementById('b'); [d.elementFromPoint(10, 40).id, d.elementsFromPoint(10, 40).map(e => e.id || e.nodeName).join(' '), d.caretPositionFromPoint(2, 40).offsetNode.data, b.getClientRects()[0].top, b.offsetTop, (d.documentElement.scrollTop = 20, d.documentElement.scrollTop), f.contentWindow.scrollY, scrollY, b.getBoundingClientRect().top, d.elementFromPoint(10, 15).id].join()"))))

#-(and clysm (not clysm-native))
(deftest scroll-events-of-scripts-come-later-once
  ;; as Chrome (#213): scrollTo and scrollTop = ... fire no event in the
  ;; call; scroll and scrollend come later, once a target however often
  ;; it was scrolled, in the order of the scrolls, the page's first, then
  ;; those of its frames
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='height:3000px'><iframe id=f srcdoc=\"<body style='height:2000px'>\"></iframe><div id=s style='overflow:auto;height:50px'><div style='height:500px'></div></div><div id=s2 style='overflow:auto;height:50px'><div style='height:500px'></div></div><script>log = []; onload = () => { var fw = f.contentWindow; fw.onscroll = () => log.push('f' + fw.scrollY); fw.onscrollend = () => log.push('fe'); onscroll = () => log.push('p' + scrollY); onscrollend = () => log.push('pe'); s.onscroll = () => log.push('s'); s.onscrollend = () => log.push('se'); s2.onscroll = () => log.push('s2'); s2.onscrollend = () => log.push('s2e'); fw.scrollTo(0, 10); fw.scrollTo(0, 5000); s.scrollTop = 20; s2.scrollTop = 5; s.scrollTop = 30; scrollTo(0, 10); scrollTo(0, 30); log.push('sync') }</script>")
                (list "wait 100" "eval log.join()"))))
    (is-equal '("sync,s,se,s2,s2e,p30,pe,f1866,fe") (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest form-controls-work-without-scripts
  ;; as Chrome with JavaScript off (#139): the text fields, check boxes,
  ;; radio buttons and lists of a page without scripts can be used, Enter
  ;; submits the form; the handler attributes and javascript: URLs do not
  ;; run; going back gives the controls their values again (also when the
  ;; page is loaded again)
  (dolist (cache '(t nil))
    (let* ((clairn/browser/window::*cache-left-page* cache)
           (lines (script-output
                   (test-data-url "<title>t</title><body style='margin:0'><form action='about:blank' style='margin:0'><input id=t name=t style='position:absolute;left:0;top:0;width:200px;height:30px'><input id=c name=c type=checkbox style='position:absolute;left:0;top:50px;width:20px;height:20px;margin:0'><input name=r value=a type=radio checked style='position:absolute;left:0;top:80px;width:20px;height:20px;margin:0'><input name=r value=b type=radio style='position:absolute;left:40px;top:80px;width:20px;height:20px;margin:0'><select id=s name=s style='position:absolute;left:0;top:120px'><option>one<option>two</select><textarea id=ta name=ta style='position:absolute;left:0;top:160px;width:200px;height:50px' onfocus=\"this.value='js'\"></textarea></form><a id=j href=\"javascript:document.title='js'\" style='position:absolute;left:300px;top:0'>j</a>")
                   '("click 10 51" "type hello" "click 10 96" "click 50 126"
                     "select-option #s two" "click 10 216" "type abc" "click 305 45"
                     "print-title" "print-value #ta"
                     "click 10 51" "key Return" "print-url" "back"
                     "print-value #t" "print-value #ta" "print-html #c")
                   :scripting nil)))
      (is-equal (list "title t" "value abc"
                      "url about:blank?t=hello&c=on&r=b&s=two&ta=abc"
                      "value hello" "value abc")
                (subseq (remove "" lines :test #'string=) 0 5))
      ;; (checked: the state of the control, not its attribute)
      (is (search "id=\"c\"" (sixth (remove "" lines :test #'string=)))))))

#-(and clysm (not clysm-native))
(deftest files-are-given-to-file-inputs
  ;; as Chrome (#138): the files chosen for a file input (choose-files, as
  ;; a file chooser) or dropped on it are its FileList (one unless it is
  ;; multiple), with input and change; a drop elsewhere goes to the page;
  ;; the form's entries have the files; reset empties the list
  (let ((lines (remove "" (script-output
                           (test-data-url "<title>t</title><body style='margin:0'><form id=fm><input type=file id=m name=m multiple style='position:absolute;left:0;top:0;width:300px;height:30px'><input type=file id=s name=s style='position:absolute;left:0;top:100px;width:300px;height:30px'></form><div id=d style='position:absolute;left:0;top:200px;width:200px;height:100px'></div><script>var log = []; for (const t of ['input', 'change']) m.addEventListener(t, (e) => log.push(t + ':' + e.bubbles + ':' + m.files.length)); d.addEventListener('dragenter', (e) => log.push('enter:' + e.dataTransfer.files.length + ':' + e.dataTransfer.types)); d.addEventListener('dragover', (e) => e.preventDefault()); d.addEventListener('drop', (e) => { e.preventDefault(); log.push('drop:' + e.dataTransfer.files[0].name); }); s.addEventListener('change', () => s.files[0].text().then((t) => log.push('text:' + t.trim())));</script>")
                           '("choose-files #m tests/data/files/hello.txt tests/data/files/data.json"
                             "eval log.join()"
                             "eval [m.value, m.files.length, m.files[1].name, m.files[1].type, m.files.item(0).size, m.files === m.files, m.files instanceof FileList].join()"
                             "drop-files 50 151 tests/data/files/hello.txt tests/data/files/data.json"
                             "drop-files 50 286 tests/data/files/hello.txt"
                             "wait 50"
                             "eval [s.files.length, s.value].join() + '|' + log.slice(2).join('|')"
                             "eval [...new FormData(fm)].map(([k, v]) => k + '=' + v.name).join()"
                             "eval (fm.reset(), m.files.length + ':' + m.value + ':' + s.files.length)"))
                       :test #'string=)))
    (is-equal (list "input:true:2,change:true:2"
                    "C:\\fakepath\\hello.txt,2,data.json,application/json,6,true,true"
                    "1,C:\\fakepath\\hello.txt|text:hello|enter:0:Files|drop:hello.txt"
                    "m=hello.txt,m=data.json,s=hello.txt"
                    "0::0")
              lines)))

(defparameter *drag-page*
  "<body style='margin:0'><div id=s draggable=true style='width:100px;height:50px'>drag me</div><div id=d style='width:200px;height:100px;margin-top:50px'>drop</div><a id=l href='https://example.com/x' style='display:block;width:100px'>link</a><textarea id=t style='display:block;margin:0;width:200px;height:40px'>ab</textarea><input type=file id=f style='display:block;width:200px;height:30px'><script>var log = [], mode = {}; for (const t of ['dragstart', 'drag', 'dragenter', 'dragover', 'dragleave', 'drop', 'dragend']) document.addEventListener(t, (e) => { const x = e.dataTransfer; log.push(t + '@' + (e.target.id || e.target.nodeName) + ':' + x.effectAllowed + ':' + x.dropEffect + ':' + x.types.join('+') + ':' + x.getData('text/plain') + (t === 'drop' ? ':' + [...x.files].map((f) => f.name) : '')); }, true); for (const t of ['mousedown', 'mouseup', 'click', 'change', 'input']) document.addEventListener(t, (e) => log.push(t + '@' + (e.target.id || e.target.nodeName)), true); s.addEventListener('dragstart', (e) => { e.dataTransfer.setData('text/plain', 'hi'); e.dataTransfer.setData('x-a', 'a'); if (mode.ea) e.dataTransfer.effectAllowed = mode.ea; if (mode.cancel) e.preventDefault(); }); d.addEventListener('dragover', (e) => { e.preventDefault(); if (mode.de) e.dataTransfer.dropEffect = mode.de; }); d.addEventListener('drop', (e) => e.preventDefault()); document.addEventListener('mousedown', (e) => { if (mode.nodrag) e.preventDefault(); });</script>"
  "A page to drag on: S is draggable, D cancels dragover (and sets the
dropEffect MODE.DE), L is a link, T a textarea and F a file input; LOG has
the drag events (type@target:effectAllowed:dropEffect:types:text).  MODE.EA
is the effectAllowed that dragstart sets, MODE.CANCEL cancels dragstart,
MODE.NODRAG mousedown.")

#-(and clysm (not clysm-native))
(deftest elements-are-dragged-as-chrome-drags-them
  ;; as Chrome: past 4 pixels a draggable element gets dragstart, then each
  ;; move fires drag at it and dragenter (and dragleave at the last one) or
  ;; dragover at the element under the pointer; the drop where dragover was
  ;; canceled, with the dropEffect that effectAllowed allows, and dragend.
  ;; A dropEffect that effectAllowed does not allow fails the drop
  ;; (dragleave, dragend with none); a canceled dragstart leaves the mouse
  ;; events, a canceled mousedown starts no drag
  (let ((lines (script-output
                (test-data-url *drag-page*)
                '("mouse-move 20 56" "mouse-down 20 56" "mouse-move 24 56" "mouse-move 30 166" "mouse-move 32 166" "mouse-up 32 166" "eval log.join(' ')" "eval mode = {}; log = []; ''"
                  "eval mode.ea = 'copyMove'; mode.de = 'link'; ''" "mouse-move 20 56" "mouse-down 20 56" "mouse-move 24 56" "mouse-move 30 166" "mouse-move 32 166" "mouse-up 32 166" "eval log.join(' ')" "eval mode = {}; log = []; ''"
                  "eval mode.cancel = 1; ''" "mouse-move 20 56" "mouse-down 20 56" "mouse-move 24 56" "mouse-move 30 166" "mouse-move 32 166" "mouse-up 32 166" "eval log.join(' ')" "eval mode = {}; log = []; ''"
                  "eval mode.nodrag = 1; ''" "mouse-move 20 56" "mouse-down 20 56" "mouse-move 24 56" "mouse-move 30 166" "mouse-move 32 166" "mouse-up 32 166" "eval log.join(' ')"))))
    (is-equal (list "mousedown@s dragstart@s:uninitialized:none:: drag@s:uninitialized:none:text/plain+x-a: dragenter@s:all:copy:text/plain+x-a: dragover@s:all:copy:text/plain+x-a: drag@s:uninitialized:none:text/plain+x-a: dragenter@d:all:copy:text/plain+x-a: dragleave@s:all:none:text/plain+x-a: dragover@d:all:copy:text/plain+x-a: drop@d:uninitialized:copy:text/plain+x-a:hi: dragend@s:uninitialized:copy:text/plain+x-a:"
                    "mousedown@s dragstart@s:uninitialized:none:: drag@s:copyMove:none:text/plain+x-a: dragenter@s:copyMove:move:text/plain+x-a: dragover@s:copyMove:move:text/plain+x-a: drag@s:copyMove:none:text/plain+x-a: dragenter@d:copyMove:move:text/plain+x-a: dragleave@s:copyMove:none:text/plain+x-a: dragover@d:copyMove:move:text/plain+x-a: drag@s:copyMove:none:text/plain+x-a: dragleave@d:copyMove:none:text/plain+x-a: dragend@s:copyMove:none:text/plain+x-a:"
                    "mousedown@s dragstart@s:uninitialized:none:: mouseup@d click@BODY"
                    "mousedown@s mouseup@d click@BODY")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest links-and-files-from-outside-are-dropped
  ;; as Chrome: a link carries its URL (text/uri-list, text/plain and
  ;; text/html), and dropped in a textarea inserts it; files from another
  ;; application show as Files, go to a file input (input, change) or to
  ;; the element that canceled dragover; text from one goes into a textarea
  ;; where it is dropped
  (let ((lines (script-output
                (test-data-url *drag-page*)
                '("mouse-move 20 245" "mouse-down 20 245" "mouse-move 25 245" "mouse-move 30 275"
                  "mouse-move 32 275" "mouse-up 32 275" "eval t.value" "eval log.join(' ')" "eval mode = {}; log = []; ''"
                  "drag-files 30 166" "drag-files 32 320" "drag-files 33 320"
                  "drop-files 33 320 tests/data/files/hello.txt" "eval log.join(' ')" "eval mode = {}; log = []; ''"
                  "drag-files 30 166" "drop-files 30 166 tests/data/files/hello.txt tests/data/files/data.json"
                  "eval log.join(' ')" "eval mode = {}; log = []; ''" "drag-files 30 280" "drag-leave" "drop-text 30 280 yo" "eval t.value + ' ' + log.join(' ')"))))
    (is-equal (list "abhttps://example.com/x"
                    "mousedown@l dragstart@l:uninitialized:none:text/uri-list+text/plain+text/html:https://example.com/x drag@l:uninitialized:none:text/uri-list+text/plain+text/html: dragenter@l:all:copy:text/plain+text/uri-list+text/html: dragover@l:all:copy:text/plain+text/uri-list+text/html: drag@l:uninitialized:none:text/uri-list+text/plain+text/html: dragenter@t:all:copy:text/plain+text/uri-list+text/html: dragleave@l:all:none:text/plain+text/uri-list+text/html: dragover@t:all:copy:text/plain+text/uri-list+text/html: drop@t:uninitialized:copy:text/plain+text/uri-list+text/html:https://example.com/x: input@t dragend@l:uninitialized:copy:text/uri-list+text/plain+text/html:"
                    "dragenter@d:all:copy:Files: dragover@d:all:copy:Files: dragenter@f:all:copy:Files: dragleave@d:all:none:Files: dragover@f:all:copy:Files: drop@f:all:copy:Files::hello.txt input@f change@f"
                    "dragenter@d:all:copy:Files: dragover@d:all:copy:Files: drop@d:all:copy:Files::hello.txt,data.json"
                    "abhtyotps://example.com/x dragenter@t:all:copy:Files: dragover@t:all:copy:Files: dragleave@t:all:none:Files: dragenter@t:all:copy:text/plain: dragover@t:all:copy:text/plain: drop@t:all:copy:text/plain:yo: input@t")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest data-transfer-holds-the-data-of-a-drag
  ;; as Chrome: DataTransfer's types (lowercase, text as text/plain, frozen),
  ;; getData, items, clearData; dropEffect and effectAllowed only in a drag;
  ;; draggable reflects the attribute (true for links and images)
  (is-equal (list "text/plain+text/uri-list+x-foo+text/html,a,f,4,string/text/plain,none,none,true,none,none,text/plain+x-foo+text/html,x-foo+text/html,0,0,true,false,true,true,true,false,false")
            (remove "" (script-output (test-data-url *drag-page*)
                                      '("eval (() => { const x = new DataTransfer(); x.setData('text', 'a'); x.setData('text/uri-list', 'u'); x.setData('X-Foo', 'f'); x.items.add('b', 'text/html'); const r = [x.types.join('+'), x.getData('text/plain'), x.getData('x-foo'), x.items.length, x.items[0].kind + '/' + x.items[0].type, x.effectAllowed, x.dropEffect, Object.isFrozen(x.types)]; x.dropEffect = 'bogus'; x.dropEffect = 'link'; x.effectAllowed = 'copyLink'; r.push(x.dropEffect, x.effectAllowed); x.clearData('text/uri-list'); r.push(x.types.join('+')); x.items.remove(0); r.push(x.types.join('+'), x.files.length); x.clearData(); r.push(x.types.length, s.draggable, d.draggable, l.draggable, String(document.createElement('img').draggable)); d.draggable = true; r.push(d.getAttribute('draggable')); l.draggable = false; r.push(l.getAttribute('draggable'), l.draggable); return r.join(); })()"))
                    :test #'string=)))

#-(and clysm (not clysm-native))
(deftest frames-are-shown-without-scripts
  ;; as Chrome with JavaScript off (#211): the documents of iframes (srcdoc
  ;; and src, and those in them) are loaded and drawn; their scripts do
  ;; not run, and their noscript is shown
  (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting nil)))
    (clairn/browser:browser-navigate
     browser
     (test-data-url "<body style='margin:0'><iframe style='border:0;width:300px;height:150px;display:block' srcdoc=\"<body style='margin:0;background:rgb(0,0,255)'><iframe style='border:0;width:100px;height:60px;display:block' src='data:text/html,<body style=margin:0;background:rgb(255,255,0)>'></iframe><noscript><div style='width:40px;height:40px;background:rgb(0,255,255)'></div></noscript><script>document.body.style.background = 'red'</script>\"></iframe>"))
    (is-equal nil (clairn/browser::browser-error browser))
    (is-equal '(#xFFFF00 #x00FFFF #x0000FF #xFFFFFF)
              (list (page-pixel browser 10 10) (page-pixel browser 10 70)
                    (page-pixel browser 200 100) (page-pixel browser 400 100)))))

#-(and clysm (not clysm-native))
(deftest dragging-the-selected-text
  ;; as Chrome: a press on the selected text and a move drag it
  ;; (dragstart at the text, dragenter, dragleave, dragover, drop and
  ;; dragend, and no more mouse events; the move that enters an element
  ;; fires its dragenter, not its dragover); a drop into a textarea inserts
  ;; it there and selects it; from an editing host it is moved; a click on
  ;; the selection collapses it; a page that cancels dragover gets the drop
  (let* ((html "<body style='margin:0;font:16px/20px sans-serif'><p id=p style='margin:0'>hello world here</p><textarea id=t style='display:block;margin:0;width:300px;height:60px'>xy</textarea><div id=e contenteditable style='height:40px'>ed</div><script>log=[];for (const k of ['mousedown','mouseup','click','mousemove','dragstart','dragenter','dragover','dragleave','drop','dragend','input']) document.addEventListener(k, ev => { if ((k=='mousemove'||k=='dragover') && log.length && log[log.length-1].startsWith(k)) return; log.push(k + '@' + (ev.target.id||ev.target.nodeName) + (ev.dataTransfer?('['+ev.dataTransfer.getData('text/plain')+'|'+ev.dataTransfer.dropEffect+']'):'') + (k=='input'?ev.inputType:'')) }, true)</script>")
         (lines (script-output
                 (test-data-url html)
                 '("eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); log.length=0; ''"
                   "mouse-move 20 46" "mouse-down 20 46" "mouse-move 25 46" "mouse-move 40 70"
                   "mouse-up 40 70"
                   "eval JSON.stringify([log.join(' '), t.value, t.selectionStart, t.selectionEnd, document.activeElement.id])"
                   "eval getSelection().setBaseAndExtent(e.firstChild,0,e.firstChild,1); log.length=0; ''"
                   "mouse-move 4 140" "mouse-down 4 140" "mouse-move 10 140" "mouse-move 40 70"
                   "mouse-up 40 70"
                   "eval JSON.stringify([log.join(' '), t.value, e.textContent])"
                   "eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); log.length=0; p.ondragover = ev => ev.preventDefault(); p.ondrop = ev => { ev.preventDefault(); log.push('got ' + ev.dataTransfer.getData('text')) }; ''"
                   "mouse-down 10 46" "mouse-move 20 46" "mouse-move 100 46" "mouse-up 100 46"
                   "eval JSON.stringify([log.join(' '), p.textContent])"
                   "mouse-down 20 46" "mouse-up 20 46"
                   "eval JSON.stringify([getSelection().toString(), getSelection().anchorOffset])"))))
    (is-equal '("[\"mousemove@p mousedown@p mousemove@p dragstart@#text[hello|none] dragenter@p[|copy] dragover@p[|copy] dragenter@t[|copy] dragleave@p[|none] drop@t[hello|copy] input@tinsertFromDrop dragend@#text[|copy]\",\"xyhello\",2,7,\"t\"]"
                "[\"mousemove@e mousedown@e mousemove@e dragstart@#text[e|none] dragenter@e[|copy] dragover@e[|copy] dragenter@t[|copy] dragleave@e[|none] drop@t[e|move] input@edeleteByDrag input@tinsertFromDrop dragend@#text[|move]\",\"xyhelleo\",\"d\"]"
                "[\"mousedown@p mousemove@p dragstart@#text[hello|none] dragenter@p[|copy] dragover@p[|copy] drop@p[hello|copy] got hello dragend@#text[|copy]\",\"hello world here\"]"
                "[\"\",2]")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest scroll-timeline-follows-its-scroll-container
  ;; animation-timeline: scroll(): the animation shows how far its scroll
  ;; container is scrolled, and none when it does not overflow (GitHub's
  ;; "More" button of its tabs is shown so only when they overflow: it
  ;; was never shown, and custom properties of keyframes did not animate);
  ;; scroll(self) follows the block axis; the animation shorthand resets
  ;; the timeline
  (let ((browser (open-test-browser
                  "<style>@keyframes show{from,to{--more:flex}} @keyframes fade{from{opacity:0}to{opacity:1}} .w{--more:none;width:100px;height:30px;overflow:hidden;animation:linear show;animation-timeline:scroll(self)} .b{display:var(--more,flex)} #s{height:100px;overflow:auto} #p,#q{height:50px} #p{animation:fade linear;animation-timeline:scroll()} #q{animation-timeline:scroll();animation:fade linear}</style><div class=w id=a><span>short</span><i class=b id=ba></i></div><div class=w id=o><span>a text that is much wider than the box</span><i class=b id=bo></i></div><div id=s><div id=p>p</div><div id=q>q</div><div style='height:100px'></div></div>")))
    (is-equal "none flex"
              (browser-js browser "getComputedStyle(ba).display + ' ' + getComputedStyle(bo).display"))
    (is-equal "scroll(self) scroll() auto"
              (browser-js browser "[a, p, q].map(e => getComputedStyle(e).animationTimeline).join(' ')"))
    (browser-js browser "s.scrollTop = 50")
    ;; (#q: on the document timeline, of duration 0: no effect)
    (is-equal "0.5 1"
              (browser-js browser "getComputedStyle(p).opacity + ' ' + getComputedStyle(q).opacity"))
    (browser-js browser "s.scrollTop = 1000")
    (is-equal "1" (browser-js browser "getComputedStyle(p).opacity"))))

#-(and clysm (not clysm-native))
(deftest named-and-view-timelines-follow-the-scrolling
  ;; scroll-timeline and view-timeline name timelines for the element and
  ;; its descendants (timeline-scope: for the elements under it too);
  ;; view() follows the element through the view of its scroll container;
  ;; animation-range puts the animation on a part of the timeline (values
  ;; compared with Chrome, 800x564)
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0} @keyframes fade{from{opacity:0}to{opacity:1}}
#s{height:100px;overflow:auto;scroll-timeline:--s} .c{height:50px}
#a{animation:fade linear both;animation-timeline:--s} #b{animation:fade linear both;animation-timeline:--s;animation-range:20% 60%}
#t{timeline-scope:--late} #u{animation:fade linear both;animation-timeline:--late} #l{height:100px;overflow:auto;scroll-timeline-name:--late}
#v{height:50px;margin-top:300px;animation:fade linear both;animation-timeline:view()}
#e{height:50px;animation:fade linear both;animation-timeline:view();animation-range:entry}
#x{height:50px;animation:fade linear both;animation-timeline:view();animation-range:contain 0% contain 100%}
#n{height:50px;view-timeline:--n} #m{animation:fade linear both;animation-timeline:--n}
#r{animation:fade linear;animation-timeline:view();animation-range:exit} #z{animation:fade linear both;animation-timeline:--nowhere}</style>
<div id=s><div class=c id=a>a</div><div class=c id=b>b</div><div class=c></div><div class=c></div></div>
<div style='height:100px'></div>
<div id=t><div id=u>u</div><div id=l><div class=c></div><div class=c></div><div class=c></div></div></div>
<div id=v>v</div><div id=e>e</div><div id=x>x</div><div id=n><div id=m>m</div></div><div id=r>r</div><div id=z>z</div>
<div style='height:2000px'></div><script>
function op() { return [a, b, u, v, e, x, m, r, z].map(i => (+getComputedStyle(i).opacity).toFixed(3)).join(' ') }</script>")))
    (is-equal "0.000 0.000 0.000 0.000 0.000 0.000 0.000 1.000 1.000" (browser-js browser "op()"))
    (is-equal "0.500 0.750 1.000 0.000 0.000 0.000 0.000 1.000 1.000"
              (browser-js browser "s.scrollTop = 50; l.scrollTop = 100; op()"))
    (is-equal "0.500 0.750 1.000 0.228 1.000 0.000 0.000 1.000 1.000"
              (browser-js browser "scrollTo(0, 200); op()"))
    (is-equal "0.500 0.750 1.000 0.554 1.000 0.370 0.309 1.000 1.000"
              (browser-js browser "scrollTo(0, 400); op()"))
    (is-equal "0.500 0.750 1.000 0.879 1.000 0.759 0.635 1.000 1.000"
              (browser-js browser "scrollTo(0, 600); op()"))
    ;; (the values of the properties, as Chrome gives them)
    (is-equal "--s|block|--s|normal|normal|view()|entry|contain|--n|none|--late"
              (browser-js browser "var c = i => getComputedStyle(i); [c(s).scrollTimelineName, c(s).scrollTimelineAxis, c(s).scrollTimeline, c(a).animationRange, c(a).animationRangeStart, c(e).animationTimeline, c(e).animationRange, c(x).animationRange, c(n).viewTimeline, c(n).timelineScope, c(t).timelineScope].join('|')"))
    (is-equal "entry 10% exit 90%, contain|entry 10%, contain|exit 90%, contain|--a x, --b|view(inline 10px auto)|100px cover 50%|normal 10%"
              (browser-js browser "var d = document.createElement('div'); document.body.append(d); var g = p => { d.style.cssText = p; return getComputedStyle(d) };
[g('animation-range: entry 10% exit 90%, contain').animationRange, g('animation-range: entry 10% exit 90%, contain').animationRangeStart, g('animation-range: entry 10% exit 90%, contain').animationRangeEnd,
 g('scroll-timeline: --a x, --b').scrollTimeline, g('animation-timeline: view(inline 10px auto)').animationTimeline,
 g('animation-range: 100px; animation-range-end: cover 50%').animationRange, g('animation-range: normal 10%').animationRange].join('|')"))))

#-(and clysm (not clysm-native))
(deftest view-timeline-offsets-take-calc-and-scroll-padding
  ;; offsets of animation-range and view-timeline-inset may be calc() and
  ;; em; an inset auto is the scroll container's scroll-padding (values
  ;; compared with Chrome)
  (let ((browser (open-test-browser
                  "<!doctype html><style>@keyframes f{from{opacity:0}to{opacity:1}}
.s{overflow:auto;height:200px;width:200px;scroll-padding:50px 0 30px;margin:0}
.s div.sp{height:300px} .s div.t{height:50px;animation:f linear both;animation-timeline:view()}
#b .t{animation-range:entry calc(10% + 1em) exit calc(100% - 2em)}
#c .t{animation-timeline:view(block 1em calc(5% + 4px))}
#d{animation-range:entry calc(10% + 2em) exit 3em;view-timeline:--v;view-timeline-inset:1em calc(5% + 4px)}</style>
<div class=s id=a><div class=sp></div><div class=t></div><div class=sp></div></div>
<div class=s id=b><div class=sp></div><div class=t></div><div class=sp></div></div>
<div class=s id=c><div class=sp></div><div class=t></div><div class=sp></div></div><div id=d></div>
<script>for (var id of ['a','b','c']) document.getElementById(id).scrollTop = 200;
function op() { return ['a','b','c'].map(id => getComputedStyle(document.querySelector('#'+id+' .t')).opacity).join(',') }</script>")))
    (is-equal "0.411765,0.418803,0.390909" (browser-js browser "op()"))
    (is-equal "entry calc(10% + 32px)|exit 48px|16px calc(5% + 4px)"
              (browser-js browser "var c = getComputedStyle(d); [c.animationRangeStart, c.animationRangeEnd, c.viewTimelineInset].join('|')"))))

#-(and clysm (not clysm-native))
(deftest registered-custom-properties-animate-by-their-type
  ;; @property gives a custom property a type, an initial value and
  ;; whether it inherits; @keyframes interpolate one of a type, and var()
  ;; of it on the element takes the animated value (values compared with
  ;; Chrome; an unregistered one changes at the middle)
  (let ((browser (open-test-browser
                  "<!doctype html><style>
@property --x{syntax:'<length>';inherits:false;initial-value:0px}
@property --c{syntax:'<color>';inherits:true;initial-value:red}
@property --n{syntax:'<number>';inherits:true;initial-value:0}
@property --p{syntax:'<percentage>';inherits:true;initial-value:0%}
@property --a{syntax:'<angle>';inherits:true;initial-value:0deg}
@property --i{syntax:'<integer>';inherits:true;initial-value:0}
@property --lp{syntax:'<length-percentage>';inherits:true;initial-value:0px}
@keyframes a{from{--x:0px;--c:red;--n:0;--u:0;--p:0%;--a:0deg;--i:0;--lp:0px}
 to{--x:100px;--c:blue;--n:10;--u:10;--p:50%;--a:90deg;--i:5;--lp:50%}}
@keyframes b{to{--x:2em}} @keyframes c{to{--v:40px}}
#d{animation:a 10s linear paused -3s;width:var(--x);background:var(--c);opacity:calc(var(--n) / 10)}
#e{width:var(--x)} #f{font-size:10px;animation:b 10s linear paused -5s;width:var(--x)}
#g{--v:0px;animation:c 10s linear paused -3s;width:var(--v)}</style>
<div id=d><span id=k></span></div><div id=e></div><div id=f></div><div id=g></div>
<script>function q(i) { return getComputedStyle(document.getElementById(i)) }
function report() { var d = q('d'); return ['--x','--c','--n','--u','--p','--a','--i','--lp'].map(n => d.getPropertyValue(n)).join(',')
 + '|' + [d.width, d.backgroundColor, d.opacity].join(',') + '|' + q('k').getPropertyValue('--x') + ',' + q('k').getPropertyValue('--c')
 + '|' + q('e').width + ',' + q('e').getPropertyValue('--x') + '|' + q('f').width + ',' + q('f').getPropertyValue('--x')
 + '|' + q('g').width + ',' + q('g').getPropertyValue('--v') }</script>")))
    (is-equal "30px,rgb(179, 0, 77),3,0,15%,27deg,2,15%|30px,rgb(179, 0, 77),0.3|0px,rgb(179, 0, 77)|0px,0px|10px,10px|0px,0px"
              (browser-js browser "report()"))))

#-(and clysm (not clysm-native))
(deftest registered-custom-properties-compute-and-validate
  ;; as Chrome: a registered value is computed for its type (2em as px with
  ;; the font size of the element, which the children inherit); one that
  ;; does not match is invalid at computed-value time (the initial value,
  ;; or the parent's of one that inherits); a syntax may have alternatives,
  ;; lists and keywords; CSS.registerProperty() registers one
  (let ((browser (open-test-browser
                  "<!doctype html><style>
@property --l{syntax:'<length>';inherits:true;initial-value:0px}
@property --np{syntax:'<length> | <percentage>';inherits:false;initial-value:0px}
@property --ls{syntax:'<length>+';inherits:false;initial-value:0px}
@property --lc{syntax:'<length>#';inherits:false;initial-value:1px}
@property --k{syntax:'small | big';inherits:false;initial-value:small}
@property --t{syntax:'<transform-list>';inherits:false;initial-value:scale(1)}
@property --bad{syntax:'<length>';inherits:false}
@keyframes m{from{--ls:0px 0px;--np:0px;--t:translateX(0px)}to{--ls:10px 20px;--np:50%;--t:translateX(100px)}}
#a{font-size:10px;--l:2em;--np:50%;--ls:1px 2em;--lc:1px,2px;--k:big;--bad:2em}
#b{font-size:20px} #c{--l:red;--np:red;--k:huge;--lc:initial}
#d{animation:m 10s linear paused -3s}</style>
<div id=a><div id=b></div><div id=c></div></div><div id=d></div>
<script>function v(i, names) { var s = getComputedStyle(document.getElementById(i)); return names.map(n => s.getPropertyValue(n)).join(',') }
function t(f) { try { f(); return 'ok' } catch (e) { return e.name } }</script>")))
    (is-equal "20px,50%,1px 20px,1px, 2px,big,2em"
              (browser-js browser "v('a', ['--l','--np','--ls','--lc','--k','--bad'])"))
    (is-equal "20px,0px,0px,small" (browser-js browser "v('b', ['--l','--np','--ls','--k'])"))
    (is-equal "20px,0px,small,1px" (browser-js browser "v('c', ['--l','--np','--k','--lc'])"))
    (is-equal "0px,scale(1)" (browser-js browser "v('d', ['--l']) + ',' + v('a', ['--t'])"))
    (is-equal "3px 6px,0px,translateX(30px)" (browser-js browser "v('d', ['--ls','--np','--t'])"))
    (is-equal "ok,5px,7px,InvalidModificationError,SyntaxError,SyntaxError,SyntaxError,TypeError,SyntaxError"
              (browser-js browser "[t(() => CSS.registerProperty({name:'--r', syntax:'<length>', inherits:false, initialValue:'5px'})),
 v('a', ['--r']),
 (document.getElementById('a').style.setProperty('--r', '7px'), v('a', ['--r'])),
 t(() => CSS.registerProperty({name:'--r', inherits:false})),
 t(() => CSS.registerProperty({name:'--s', syntax:'<foo>', inherits:false, initialValue:'1px'})),
 t(() => CSS.registerProperty({name:'--s', syntax:'<length>', inherits:false, initialValue:'1em'})),
 t(() => CSS.registerProperty({name:'--s', syntax:'<length>', inherits:false})),
 t(() => CSS.registerProperty({name:'--s', syntax:'<length>', initialValue:'1px'})),
 t(() => CSS.registerProperty({name:'s', inherits:false}))].join(',')"))))

#-(and clysm (not clysm-native))
(deftest registered-custom-properties-transition
  ;; a registered custom property transitions by its type (named in
  ;; transition-property, or with all), and var() of it takes the value
  ;; (as Chrome)
  (let ((browser (open-test-browser
                  "<!doctype html><style>
@property --x{syntax:'<length>';inherits:false;initial-value:0px}
#b{--x:0px;width:var(--x);transition:--x 10s linear} #b.on{--x:100px}
#c{--x:0px;transition:all 10s linear} #c.on{--x:50px}
#d{--u:0px;transition:--u 10s linear} #d.on{--u:50px}</style>
<div id=b></div><div id=c></div><div id=d></div><script>
for (var e of [b, c, d]) getComputedStyle(e).width;
for (var e of [b, c, d]) e.classList.add('on');
var r = [];
for (var a of document.getAnimations()) { a.pause(); a.currentTime = 3000 }
r.push(document.getAnimations().map(a => a.transitionProperty).join(' '), getComputedStyle(b).getPropertyValue('--x'),
       getComputedStyle(b).width, getComputedStyle(c).getPropertyValue('--x'), getComputedStyle(d).getPropertyValue('--u'))</script>")))
    (is-equal "--x --x,30px,30px,15px,50px" (browser-js browser "r.join()"))))

;;; ---- requests: Referer, Origin and SameSite cookies (a fake network)

(defun fake-site-transport (routes log)
  "A clairn/net:*http-transport* that answers from ROUTES, a list of
(URL-string content-type body . headers), and pushes each request,
(URL-string method . headers), on the car of LOG.  BODY is a string or
octets; content-type :redirect redirects (302) to the URL BODY."
  (lambda (url &key (method "GET") headers body)
    (declare (ignore body))
    (let* ((key (clairn/url:url-string url :fragment nil))
           (route (assoc key routes :test #'string=)))
      ;; (frames and scripts fetch in other threads at the same time)
      (clairn/platform:with-global-lock
        (push (list* key method headers) (car log)))
      (cond
        ((and route (eq (second route) :redirect))
         (clairn/net:make-response :status 302 :reason "Found" :url url
                                   :headers (list (cons "location" (third route)))
                                   :body (clairn/util:make-octets 0)))
        (route
          (clairn/net:make-response
           :status 200 :reason "OK" :url url
           :headers (list* (cons "content-type" (second route)) (cdddr route))
           :body (if (stringp (third route))
                     (clairn/util:string-to-utf8 (third route))
                     (third route))))
        (t
          (clairn/net:make-response :status 404 :reason "Not Found" :url url
                                    :body (clairn/util:make-octets 0)))))))

(defun requests-for (log url)
  "The requests for URL in LOG, the latest first."
  (remove url (clairn/platform:with-global-lock (car log)) :key #'first :test-not #'string=))

(defun request-header (request name)
  (cdr (assoc name (cddr request) :test #'string=)))

(defmacro with-fake-sites ((log routes) &body body)
  "Run BODY with the network of ROUTES (FAKE-SITE-TRANSPORT) and an empty
cookie jar.  The variables are set, not bound: frames load in other threads."
  (let ((symbols '(clairn/net:*http-transport* clairn/net:*cookie-jar*
                   clairn/net/fetch::*cookies-loaded-from* clairn/net::*profile-directory*))
        (saved (gensym)))
    `(let* ((,log (list '()))
            (,saved (mapcar #'symbol-value ',symbols))
            (clairn/script:*console-to-stderr* nil))
       (unwind-protect
            (progn
              (setf clairn/net:*http-transport* (fake-site-transport ,routes ,log)
                    clairn/net:*cookie-jar* '()
                    clairn/net/fetch::*cookies-loaded-from* t
                    clairn/net::*profile-directory* nil)
              (clairn/browser:clear-resource-cache)
              (clrhash clairn/browser/loader::*image-cache*)
              ,@body)
         (mapc #'set ',symbols ,saved)
         (clairn/browser:clear-resource-cache)
         (clrhash clairn/browser/loader::*image-cache*)))))

#-(and clysm (not clysm-native))
(deftest no-store-responses-are-not-cached
  ;; HTTP caching: a response with Cache-Control: no-store is asked from
  ;; the network each time; the others come from the cache
  (with-fake-sites (log `(("https://a.test/n.css" "text/css" "p {}" ("cache-control" . "No-Store"))
                          ("https://a.test/c.css" "text/css" "p {}")))
    (dotimes (i 2)
      (clairn/browser:fetch-resource "https://a.test/n.css")
      (clairn/browser:fetch-resource "https://a.test/c.css"))
    (is-equal 2 (length (requests-for log "https://a.test/n.css")))
    (is-equal 1 (length (requests-for log "https://a.test/c.css")))))

#-(and clysm (not clysm-native))
(deftest service-worker-answers-subresources
  ;; as Chrome: the style sheets (also @import) of a page that a service
  ;; worker controls go to its fetch event (destination style, mode no-cors
  ;; or as crossorigin says) and its response is used; what it leaves goes
  ;; to the network
  (with-fake-sites (log `(("https://a.test/r.html" "text/html"
                           "<script>navigator.serviceWorker.register('sw.js')</script>")
                          ("https://a.test/sw.js" "text/javascript"
                           "self.addEventListener('install', e => skipWaiting());
self.addEventListener('fetch', e => {
  const r = e.request, p = new URL(r.url).pathname;
  if (p.endsWith('.css') && p !== '/net.css')
    e.respondWith(new Response((p === '/s.css' ? '@import \"i.css\"; ' : '') + 'p' + p.slice(1, 2) + ' { --d: \"' + [r.destination, r.mode, r.credentials].join(' ') + '\" }', {headers: {'content-type': 'text/css'}}));
});")
                          ("https://a.test/p.html" "text/html"
                           "<link rel=stylesheet href=s.css><link rel=stylesheet href=c.css crossorigin><link rel=stylesheet href=net.css><ps>s</ps><pi>i</pi><pc>c</pc><pn>n</pn>")
                          ("https://a.test/net.css" "text/css" "pn { --d: \"network\" }")))
    (let ((saved (list clairn/script/worker::*service-worker-registrations*
                       clairn/script/worker::*service-workers-loaded-from*)))
      (setf clairn/script/worker::*service-worker-registrations* '()
            clairn/script/worker::*service-workers-loaded-from* nil)
      (unwind-protect
           (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                       :scripting t)))
             (clairn/browser:browser-navigate browser "https://a.test/r.html")
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-navigate browser "https://a.test/p.html")
             (clairn/browser::browser-run-loop browser)
             (is-equal "\"style no-cors include\",\"style no-cors include\",\"style cors same-origin\",\"network\""
                       (browser-js browser "['ps', 'pi', 'pc', 'pn'].map(n => getComputedStyle(document.querySelector(n)).getPropertyValue('--d')).join()"))
             (is (null (requests-for log "https://a.test/s.css")))
             (is (requests-for log "https://a.test/net.css")))
        (dolist (reg clairn/script/worker::*service-worker-registrations*)
          (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))
        (setf clairn/script/worker::*service-worker-registrations* (first saved)
              clairn/script/worker::*service-workers-loaded-from* (second saved))))))

#-(and clysm (not clysm-native))
(deftest images-of-another-origin-taint-canvases
  ;; HTML: an image of another origin fetched without CORS, also one
  ;; redirected there from the page's origin, taints the canvas it is drawn
  ;; on, and so does a pattern of it set as a style
  (let ((png (clairn/net/fetch::base64-decode
              (map 'vector #'char-code
                   "iVBORw0KGgoAAAANSUhEUgAAABAAAAAQCAYAAAAf8/9hAAAAAXNSR0IArs4c6QAAAARnQU1BAACxjwv8YQUAAAAJcEhZcwAADsQAAA7EAZUrDhsAAAAhSURBVDhPY3wro/KfgQLABKXJBqMGjBoAAqMGDLwBDAwAEsoCTFWunmQAAAAASUVORK5CYII="))))
    (with-fake-sites (log `(("https://a.test/p.html" "text/html"
                             "<img id=s src=i.png><img id=o src='https://b.test/i.png'><img id=r src=r.png>")
                            ("https://a.test/i.png" "image/png" ,png)
                            ("https://b.test/i.png" "image/png" ,png)
                            ("https://a.test/r.png" :redirect "https://b.test/i.png")))
      (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                  :scripting t)))
        (clairn/browser:browser-navigate browser "https://a.test/p.html")
        (clairn/browser::browser-run-loop browser)
        (is-equal "clean tainted tainted clean tainted"
                  (browser-js browser "function read(draw) { var c = document.createElement('canvas'); draw(c.getContext('2d')); try { c.toDataURL(); return 'clean' } catch (e) { return 'tainted' } }
[...['s', 'o', 'r'].map(id => read(x => x.drawImage(document.getElementById(id), 0, 0))),
 read(x => x.createPattern(document.getElementById('o'), 'repeat')),
 read(x => { x.fillStyle = x.createPattern(document.getElementById('o'), 'repeat') })].join(' ')"))))))

#-(and clysm (not clysm-native))
(deftest urls-in-a-style-sheet-have-the-sheet-as-referrer
  ;; as Chrome: the Referer of a background image and of a font of a style
  ;; sheet is the URL of the sheet; an image of the document has the
  ;; document's.  The requests to another site send no Lax cookie
  (with-fake-sites (log `(("https://a.test/p.html" "text/html"
                           "<link rel=stylesheet href='https://cdn.test/css/s.css'><p>text</p><img src='https://cdn.test/i.png'>")
                          ("https://cdn.test/css/s.css" "text/css"
                           "@font-face { font-family: F; src: url(f.woff2) format('woff2') } p { font-family: F; background-image: url(bg.png) }")))
    (clairn/net:store-cookie (clairn/url:parse-url "https://cdn.test/") "lax=1")
    (clairn/net:store-cookie (clairn/url:parse-url "https://cdn.test/") "none=1; SameSite=None; Secure")
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t)))
      (clairn/browser:browser-navigate browser "https://a.test/p.html")
      (clairn/browser::browser-run-loop browser)
      (flet ((referer (url) (request-header (first (requests-for log url)) "Referer"))
             (cookie (url) (request-header (first (requests-for log url)) "Cookie")))
        (is-equal "https://cdn.test/css/s.css" (referer "https://cdn.test/css/bg.png"))
        (is-equal "https://cdn.test/css/s.css" (referer "https://cdn.test/css/f.woff2"))
        (is-equal "https://a.test/" (referer "https://cdn.test/i.png"))
        (is-equal "https://a.test/" (referer "https://cdn.test/css/s.css"))
        (is-equal '("none=1" "none=1" "none=1")
                  (mapcar #'cookie '("https://cdn.test/css/s.css" "https://cdn.test/css/bg.png"
                                     "https://cdn.test/i.png")))))))

#-(and clysm (not clysm-native))
(deftest urls-from-variables-and-cssom-have-the-sheet-as-referrer
  ;; as Chrome (#170): a url() that var() puts into a declaration is of the
  ;; declaration's sheet (its URL resolves it and is the Referer), wherever
  ;; the variable was set; a rule that insertRule puts into a sheet is of
  ;; that sheet, one of a constructed sheet of the document
  (with-fake-sites (log `(("https://a.test/dir/p.html" "text/html"
                           "<link rel=stylesheet href='/css/v.css'><style>:root { --x: url(x.png) } .b { background-image: var(--u) }</style><div class=b>b</div><div class=i>i</div><div class=e>e</div><div class=f>f</div><script>onload = function () { document.styleSheets[0].insertRule('.e { background-image: url(e.png) }', 0); var c = new CSSStyleSheet(); c.replaceSync('.f { background-image: url(f.png) }'); document.adoptedStyleSheets = [c] }</script>")
                          ("https://a.test/css/v.css" "text/css"
                           ":root { --u: url(u.png) } .i { background-image: var(--x) }")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t)))
      (clairn/browser:browser-navigate browser "https://a.test/dir/p.html")
      (clairn/browser::browser-run-loop browser)
      (flet ((referer (url)
               (let ((request (first (requests-for log url))))
                 (if request (request-header request "Referer") :none))))
        (is-equal '("https://a.test/dir/p.html" "https://a.test/css/v.css"
                    "https://a.test/css/v.css" "https://a.test/dir/p.html")
                  (mapcar #'referer '("https://a.test/dir/u.png" "https://a.test/css/x.png"
                                      "https://a.test/css/e.png" "https://a.test/dir/f.png")))))))

#-(and clysm (not clysm-native))
(deftest back-and-reload-send-the-referer-again
  ;; as Chrome: going back to a page, or reloading it, requests it with the
  ;; Referer it had; a page that another site led to has no Strict cookie
  (with-fake-sites (log '(("https://a.test/a.html" "text/html" "<a href='https://b.test/b.html'>b</a>")
                          ("https://b.test/b.html" "text/html" "<p>b</p>")
                          ("https://c.test/c.html" "text/html" "<p>c</p>")))
    (clairn/net:store-cookie (clairn/url:parse-url "https://b.test/") "lax=1")
    (clairn/net:store-cookie (clairn/url:parse-url "https://b.test/") "strict=1; SameSite=Strict")
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t))
          (clairn/browser/window::*page-cache-limit* 0))
      (clairn/browser:browser-navigate browser "https://a.test/a.html")
      (clairn/browser:browser-navigate browser "https://b.test/b.html"
                                       :referrer (clairn/url:parse-url "https://a.test/a.html"))
      (clairn/browser:browser-navigate browser "https://c.test/c.html")
      (clairn/browser:browser-back browser)
      (clairn/browser:browser-reload browser)
      (let ((requests (requests-for log "https://b.test/b.html")))
        (is-equal 3 (length requests))
        (is-equal '("https://a.test/" "https://a.test/" "https://a.test/")
                  (mapcar (lambda (r) (request-header r "Referer")) requests))
        (is-equal '("lax=1" "lax=1" "lax=1")
                  (mapcar (lambda (r) (request-header r "Cookie")) requests)))
      ;; a typed URL: no Referer, all the cookies
      (clairn/browser:browser-navigate browser "https://b.test/b.html")
      (clairn/browser:browser-reload browser)
      (is-equal '((nil "lax=1; strict=1") (nil "lax=1; strict=1"))
                (mapcar (lambda (r) (list (request-header r "Referer") (request-header r "Cookie")))
                        (subseq (requests-for log "https://b.test/b.html") 0 2))))))

#-(and clysm (not clysm-native))
(deftest functions-of-the-page-find-its-names-when-a-frame-calls-them
  ;; as Chrome (#190): a function of the page that a frame calls, or that
  ;; is the handler of an event of the frame, finds the named properties
  ;; of the page's window (the element f).  A script's scrollTo in a frame
  ;; goes as far as its document and fires scroll there
  (let ((browser (open-test-browser
                  "<iframe id=f srcdoc=\"<!doctype html><body style='height:1000px'><script>onload = () => parent.report()</script>\"></iframe><script>log = []; function report() { log.push('r' + f.id) }; onload = () => { f.contentWindow.onscroll = () => log.push('s' + f.id + f.contentWindow.scrollY); f.contentWindow.scrollTo(0, 5000) }</script>")))
    (is-equal "rf,sf866" (browser-js browser "log.sort().join()"))))

#-(and clysm (not clysm-native))
(deftest elements-and-locations-of-another-window-act-in-it
  ;; as Chrome (#148): a script of the page that clicks a link in a frame
  ;; navigates the frame, and the page stays; the location of a frame of a
  ;; frame is that frame's; the contentWindow of an iframe in a frame's
  ;; document is that frame's window
  (with-fake-sites (log '(("https://a.test/top.html" "text/html"
                           "<iframe id=f src='https://a.test/f.html'></iframe>")
                          ("https://a.test/f.html" "text/html"
                           "<a id=l href='b.html'>x</a><iframe id=g src='g.html'></iframe>")
                          ("https://a.test/g.html" "text/html" "<p>G")
                          ("https://a.test/b.html" "text/html" "<p>B")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t)))
      (clairn/browser:browser-navigate browser "https://a.test/top.html")
      (clairn/browser::browser-run-loop browser)
      (is-equal "https://a.test/g.html https://a.test/g.html true G"
                (browser-js browser "var g = f.contentDocument.getElementById('g'); [f.contentWindow.frames[0].location.href, g.contentWindow.location.href, g.contentWindow === f.contentWindow.frames[0], g.contentDocument.body.textContent].join(' ')"))
      (browser-js browser "f.contentDocument.getElementById('l').click(); 1")
      (clairn/browser::browser-run-loop browser)
      (is-equal "https://a.test/top.html https://a.test/b.html B"
                (browser-js browser "[location.href, f.contentWindow.location.href, f.contentDocument.body.textContent].join(' ')")))))

#-(and clysm (not clysm-native))
(deftest json-responses-are-shown-as-chrome
  ;; as Chrome's JSON viewer (#128): the text in a <pre> with no style, and
  ;; the bar of the Pretty-print checkbox (in a closed shadow root) fixed at
  ;; the top; the document is in no-quirks mode with the type of the
  ;; response, at the top level and in a frame
  (with-fake-sites (log '(("https://a.test/j" "application/json" "{\"a\":\"<b>\"}")
                          ("https://a.test/f.html" "text/html" "<iframe id=f src='/l'></iframe>")
                          ("https://a.test/l" "application/ld+json" "[1]")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t)))
      (clairn/browser:browser-navigate browser "https://a.test/j")
      (clairn/browser::browser-run-loop browser)
      (is-equal "<html><head><meta name=\"color-scheme\" content=\"light dark\"><meta charset=\"utf-8\"></head><body><pre>{\"a\":\"&lt;b&gt;\"}</pre><div class=\"json-formatter-container\"></div></body></html> CSS1Compat application/json"
                (browser-js browser "document.documentElement.outerHTML + ' ' + document.compatMode + ' ' + document.contentType"))
      (is-equal "0 13 pre-wrap break-word 0 0 800 20 fixed"
                (browser-js browser "var p = document.querySelector('pre').getBoundingClientRect(), d = document.querySelector('div'), r = d.getBoundingClientRect(), s = getComputedStyle(document.querySelector('pre')); [p.left, p.top, s.whiteSpace.split(' ')[0], s.overflowWrap, r.left, r.top, r.width, r.height, getComputedStyle(d).position].join(' ')"))
      (clairn/browser:browser-navigate browser "https://a.test/f.html")
      (clairn/browser::browser-run-loop browser)
      (is-equal "<pre>[1]</pre><div class=\"json-formatter-container\"></div> CSS1Compat application/ld+json"
                (browser-js browser "var d = f.contentDocument; d.body.innerHTML + ' ' + d.compatMode + ' ' + d.contentType")))))

#-(and clysm (not clysm-native))
(deftest a-click-in-a-shadow-tree-is-a-click
  ;; as Chrome: pressing and releasing on a check box in a shadow tree
  ;; clicks it, and input (composed) reaches the host, change (not composed)
  ;; does not (there was no click, as the shadow tree was not taken to be
  ;; in the document)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=d><template shadowrootmode=open><input type=checkbox style='margin:0;width:20px;height:20px'></template></div><script>var log = []; d.addEventListener('click', e => log.push(e.type)); d.addEventListener('input', e => log.push(e.type)); d.addEventListener('change', e => log.push(e.type));</script>"))
        (y (+ 10 +view-top+)))
    (clairn/browser:browser-event browser (list :mouse-down 10 y 1))
    (clairn/browser:browser-event browser (list :mouse-up 10 y 1))
    (clairn/browser::browser-run-loop browser)
    (is-equal "click,input true" (browser-js browser "log + ' ' + d.shadowRoot.firstChild.checked"))))

#-(and clysm (not clysm-native))
(deftest the-json-viewer-pretty-prints
  ;; as Chrome (#182): checking Pretty-print puts the JSON in the <pre>
  ;; with two spaces of indent, the keys in their order, an array of
  ;; numbers, booleans and nulls on one line; unchecking it puts back the
  ;; text of the response; text that is not JSON stays as it is
  (with-fake-sites (log '(("https://a.test/j" "application/json"
                           "{\"a\":1,\"b\":[true,null,\"x\"],\"c\":{\"d\":{},\"e\":[]},\"b\":[1,2e18]}")
                          ("https://a.test/bad" "application/json" "[1,]")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting t)))
      (clairn/browser:browser-navigate browser "https://a.test/j")
      (clairn/browser::browser-run-loop browser)
      (flet ((click ()
               (clairn/browser:browser-event browser (list :mouse-down 81 45 1 1))
               (clairn/browser:browser-event browser (list :mouse-up 81 45 1))
               (clairn/browser::browser-run-loop browser))
             (text () (browser-js browser "document.querySelector('pre').textContent")))
        (click)
        (is-equal (format nil "{~%  \"a\": 1,~%  \"b\": [1, 2e+18],~%  \"c\": {~%    \"d\": {~%~%    },~%    \"e\": []~%  }~%}~%")
                  (text))
        (click)
        (is-equal "{\"a\":1,\"b\":[true,null,\"x\"],\"c\":{\"d\":{},\"e\":[]},\"b\":[1,2e18]}" (text))
        (clairn/browser:browser-navigate browser "https://a.test/bad")
        (clairn/browser::browser-run-loop browser)
        (click)
        (is-equal "[1,]" (text))))))

#-(and clysm (not clysm-native))
(deftest the-keys-go-to-the-frame-with-the-focus
  ;; as Chrome: a click in a frame gives it the focus (blur and focus of
  ;; the windows, activeElement the iframe, hasFocus); Tab goes into and
  ;; out of frames; typing goes to the frame; a click on the page takes
  ;; the focus back
  (let* ((input "style='display:block;margin:0;height:20px;width:200px;box-sizing:border-box;border:1px solid;padding:0;font:12px sans-serif'")
         (lines (script-output
                 (test-data-url
                  (format nil "<body style='margin:0;font:16px/20px sans-serif'><input id=a ~A><iframe id=f style='border:0;display:block;width:300px;height:100px' srcdoc=\"<body style='margin:0;font:16px/20px sans-serif'><input id=b ~A><input id=c ~A><p style=margin:0>frame text</p>\"></iframe><input id=d ~A><p style='margin:0'>top text</p><script>var log=[];function name(t){return t&&(t.id||t.nodeName||'win')};function hook(w,p){for(const k of ['focus','blur','keydown']) w.addEventListener(k,e=>log.push(p+k+'@'+(e.target===w?'win':name(e.target))+(k=='keydown'?':'+e.key:'')),true)};hook(window,'T.');onload=()=>{hook(f.contentWindow,'F.')};function st(){const fd=f.contentDocument;return log.splice(0).join(' ')+' | '+[name(document.activeElement),name(fd.activeElement),document.hasFocus(),fd.hasFocus(),'['+fd.getElementById('b').value+']'].join(' ')}</script>"
                          input input input input))
                 '("wait 50" "eval log.length=0;''"
                   "click 20 106" "eval st()"
                   "key Tab" "eval st()"
                   "key Shift+Tab" "eval st()"
                   "click 20 46" "eval log.length=0;''"
                   "key Tab" "eval st()"
                   "type q" "eval st()"
                   "click 20 186" "eval st()"
                   "click 20 76" "eval st()"))))
    (is-equal '("T.blur@win F.focus@win | f BODY true true []"
                "F.keydown@BODY:Tab F.blur@win T.focus@win T.focus@d | d BODY true false []"
                "T.keydown@d:Tab T.blur@d T.blur@win F.focus@win F.focus@c | f c true true []"
                "T.keydown@a:Tab T.blur@a T.blur@win F.focus@win F.focus@b | f b true true []"
                "F.keydown@b:q | f b true true [q]"
                "F.blur@b F.blur@win T.focus@win | BODY BODY true false [q]"
                "T.blur@win F.focus@win F.focus@c | f c true true [q]")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest the-keys-scroll-the-frame-with-the-focus
  ;; as Chrome: the arrow and page keys scroll the frame with the focus,
  ;; then the page when it is at its end (the space bar does not go on);
  ;; Tab into a frame with nothing to focus focuses its document
  (let ((lines (script-output
                (test-data-url
                 (format nil "<body style='margin:0;font:16px/20px sans-serif'><input id=a><iframe id=f style='border:0;display:block;width:300px;height:100px' srcdoc=\"<body style='margin:0;font:16px/20px sans-serif'>~{<p style=margin:0>in ~D</p>~}\"></iframe>~{<p style='margin:0'>line ~D</p>~}<script>function st(){return [document.activeElement.id, scrollY, f.contentWindow.scrollY].join()}</script>"
                         (loop for i below 30 collect i) (loop for i below 60 collect i)))
                '("wait 50" "click 20 100"
                  "key Down" "key Down" "eval st()"
                  "key End" "key space" "eval st()"
                  "key Down" "eval st()"
                  "key Home" "key Up" "eval st()"
                  "click 20 46" "key Tab" "eval st()"
                  "key Shift+Tab" "eval st()"))))
    (is-equal '("f,0,80" "f,0,500" "f,40,500" "f,0,0" "f,0,0" "a,0,0")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest dragging-text-into-an-editing-host-and-from-a-text-control
  ;; as Chrome: a drop into an editing host puts spaces between the text
  ;; and the words beside it (smart replace), and its input events have
  ;; the text in dataTransfer; the selected text of a text control can be
  ;; dragged (and is moved); Escape cancels a drag (dragleave and dragend
  ;; with dropEffect none, no drop); a press on the selection that moves
  ;; a little does not collapse it
  (let* ((html "<body style='margin:0;font:16px/20px sans-serif'><p id=p style='margin:0'>hello world here</p><textarea id=t style='display:block;margin:0;width:300px;height:60px'>xy</textarea><div id=e contenteditable style='height:40px'>ab cd</div><input id=i style='display:block;margin:0;width:300px' value='one two three'><script>log=[];for (const k of ['dragstart','dragenter','dragleave','drop','dragend','input','mouseup']) document.addEventListener(k, ev => { log.push(k + '@' + (ev.target.id||ev.target.nodeName) + (ev.dataTransfer?('['+ev.dataTransfer.getData('text/plain')+'|'+ev.dataTransfer.dropEffect+']'):'') + (k=='input'?ev.inputType:'')) }, true)</script>")
         (lines (script-output
                 (test-data-url html)
                 '("eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); log.length=0; ''"
                   "mouse-move 20 46" "mouse-down 20 46" "mouse-move 25 46" "mouse-move 30 140"
                   "mouse-up 30 140"
                   "eval JSON.stringify([log.join(' '), e.textContent, getSelection().toString()])"
                   "eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); log.length=0; ''"
                   "mouse-move 20 46" "mouse-down 20 46" "mouse-move 25 46" "mouse-move 40 80"
                   "key Escape" "mouse-move 45 80" "mouse-up 45 80"
                   "eval JSON.stringify([log.join(' '), t.value])"
                   "eval log.length=0; i.focus(); i.setSelectionRange(4,7); ''"
                   "mouse-move 50 172" "mouse-down 50 172" "mouse-move 55 172" "mouse-move 40 80"
                   "mouse-up 40 80"
                   "eval JSON.stringify([log.join(' '), t.value, i.value])"
                   "eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); ''"
                   "mouse-down 20 46" "mouse-move 21 46" "mouse-up 21 46"
                   "eval getSelection().toString()"))))
    (is-equal '("[\"dragstart@#text[hello|none] dragenter@p[|copy] dragenter@e[|copy] dragleave@p[|none] drop@e[hello|copy] input@e[hello|none]insertFromDrop dragend@#text[|copy]\",\"ab c hello d\",\" hello \"]"
                "[\"dragstart@#text[hello|none] dragenter@p[|copy] dragenter@t[|copy] dragleave@p[|none] dragleave@t[|none] dragend@#text[|none]\",\"xy\"]"
                "[\"dragstart@i[two|none] dragenter@i[|copy] dragenter@t[|copy] dragleave@i[|none] drop@t[two|move] input@ideleteByDrag input@tinsertFromDrop dragend@i[|move]\",\"xytwo\",\"one  three\"]"
                "hello")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest dragged-text-is-drawn-with-a-caret-where-it-would-go
  ;; as Chrome: while the selected text is dragged, its picture (only the
  ;; text, translucent) moves with the pointer, and over an editing host a
  ;; caret shows where the text would go; both go when the drag ends
  (let ((browser (open-test-browser "<body style='margin:0;font:16px/20px sans-serif'><p id=p style='margin:0;background:yellow'>hello world</p><div style='height:100px'></div><div id=e contenteditable style='caret-color:red'>ab cd</div>"))
        (canvas (clairn/platform:make-canvas 800 600)))
    (flet ((count-in (x0 y0 x1 y1 test)
             (clairn/browser:browser-draw browser canvas)
             (loop for y from y0 below y1
                   sum (loop for x from x0 below x1
                             count (let ((c (aref (clairn/platform:canvas-pixels canvas)
                                                  (+ (* (+ y +view-top+) 800)
                                                     x))))
                                     (funcall test (ldb (byte 8 16) c) (ldb (byte 8 8) c)
                                              (ldb (byte 8 0) c))))))
           (drag-to (x y)
             (browser-js browser "getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5)")
             (clairn/browser:browser-event browser '(:mouse-move 10 46))
             (clairn/browser:browser-event browser '(:mouse-down 10 46 1 1))
             (clairn/browser:browser-event browser '(:mouse-move 15 46))
             (clairn/browser:browser-event browser (list :mouse-move x y))))
      (flet ((ink (r g b) (< (+ r g b) 600))
             (yellow (r g b) (and (> r 200) (> g 200) (< b 100)))
             (red (r g b) (and (> r 200) (< g 80) (< b 80))))
        ;; 50px below the text: its picture, without the background
        (is-equal 0 (count-in 0 50 80 70 #'ink))
        (drag-to 10 96)
        (is (plusp (count-in 0 50 80 70 #'ink)))
        (is-equal 0 (count-in 0 50 80 70 #'yellow))
        (is-equal 0 (count-in 0 120 200 140 #'red))
        (clairn/browser:browser-event browser '(:key :escape))
        (clairn/browser:browser-event browser '(:mouse-up 10 96 1))
        (is-equal 0 (count-in 0 50 80 70 #'ink))
        ;; over the editing host: the caret, in its caret-color
        (drag-to 22 166)
        (is (plusp (count-in 0 120 200 140 #'red)))
        (clairn/browser:browser-event browser '(:mouse-up 22 166 1))
        (is-equal 0 (count-in 0 120 200 140 #'red))
        (is-equal "ab hello cd" (browser-js browser "e.textContent"))))))

#-(and clysm (not clysm-native))
(deftest dropping-text-into-an-editing-host-rebalances-the-spaces
  ;; as Chrome (its innerHTML): where smart replace puts no space, the
  ;; first space after the dropped text is a no-break space, the spaces
  ;; before it are one, and spaces that collapse at the end of the line or
  ;; between spaces go; a drop at the end of an inline element goes after it
  (let ((lines (script-output
                (test-data-url "<body style='margin:0;font:16px/20px monospace'><p id=p style='margin:0 0 40px'>hello world here</p><div contenteditable>ab cd ef</div><div contenteditable>ab c  world d</div><div contenteditable>ab   cd</div><div contenteditable>ab </div><div contenteditable><b>ab</b> cd</div>")
                '("eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); ''"
                   "mouse-move 10 46" "mouse-down 10 46" "mouse-move 15 46"
                   "mouse-move 41 106" "mouse-up 41 106"
                   "eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); ''"
                   "mouse-move 10 46" "mouse-down 10 46" "mouse-move 15 46"
                   "mouse-move 41 126" "mouse-up 41 126"
                   "eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); ''"
                   "mouse-move 10 46" "mouse-down 10 46" "mouse-move 15 46"
                   "mouse-move 17 146" "mouse-up 17 146"
                   "eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); ''"
                   "mouse-move 10 46" "mouse-down 10 46" "mouse-move 15 46"
                   "mouse-move 17 166" "mouse-up 17 166"
                   "eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); ''"
                   "mouse-move 10 46" "mouse-down 10 46" "mouse-move 15 46"
                   "mouse-move 17 186" "mouse-up 17 186"
                   "eval JSON.stringify([...document.querySelectorAll('div')].map(d=>d.innerHTML))"))))
    (is-equal '("[\"ab cd hello&nbsp;ef\",\"ab c hello world d\",\"ab hello&nbsp;  cd\",\"ab hello\",\"<b>ab</b> hello&nbsp;cd\"]")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest dropped-text-keeps-its-style
  ;; as Chrome (its innerHTML): the dropped text is in a span with the
  ;; style it had where it differs at the drop (the inherited properties,
  ;; the background color and the text decorations in effect; a weight
  ;; only as bold or not); after an inline element at the end of the text
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='margin:0;font:16px/20px monospace'><p id=p style='margin:0;font-family:serif;font-style:italic;letter-spacing:2px;text-decoration:underline;text-transform:uppercase;word-spacing:3px;color:red;background:yellow;font-weight:300'>hello world here</p><div id=e contenteditable>ab cd</div><div style='background:lime'><p id=q style='margin:0'>qq ww</p></div><div id=g contenteditable style='background:yellow;text-decoration:underline'>xy</div><div id=h contenteditable><span style='color:red'>ab</span></div><p id=s style='margin:0'>same</p>")
                '("eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); ''"
                   "mouse-move 10 46" "mouse-down 10 46" "mouse-move 15 46"
                   "mouse-move 100 66" "mouse-up 100 66"
                   "eval getSelection().setBaseAndExtent(q.firstChild,0,q.firstChild,2); ''"
                   "mouse-move 5 86" "mouse-down 5 86" "mouse-move 8 86"
                   "mouse-move 100 106" "mouse-up 100 106"
                   "eval getSelection().setBaseAndExtent(q.firstChild,3,q.firstChild,5); ''"
                   "mouse-move 29 86" "mouse-down 29 86" "mouse-move 32 86"
                   "mouse-move 100 126" "mouse-up 100 126"
                   "eval getSelection().setBaseAndExtent(s.firstChild,0,s.firstChild,4); ''"
                   "mouse-move 5 146" "mouse-down 5 146" "mouse-move 8 146"
                   "mouse-move 100 126" "mouse-up 100 126"
                   "eval JSON.stringify([e.innerHTML, g.innerHTML, h.innerHTML, getSelection().getRangeAt(0).toString()])"))))
    (is-equal '("[\"ab cd<span style=\\\"color: rgb(255, 0, 0); font-family: serif; font-style: italic; letter-spacing: 2px; text-transform: uppercase; word-spacing: 3px; background-color: rgb(255, 255, 0); text-decoration: underline;\\\"> hello</span>\",\"xy<span style=\\\"background-color: rgb(0, 255, 0);\\\"> qq</span>\",\"<span style=\\\"color:red\\\">ab</span><span style=\\\"background-color: rgb(0, 255, 0);\\\"> ww</span> same\",\" same\"]")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest dropped-text-carries-the-inline-elements
  ;; as Chrome (its innerHTML): a dragged range across inline elements
  ;; carries them; each text of the element the range is in goes in a span
  ;; with its style, each element gets the inherited properties it had and
  ;; does not have at the drop before its own style (not the background);
  ;; the elements inside them are as they were
  (let ((lines (script-output
                (test-data-url "<!doctype html><style>.k{color:green;font-style:italic}</style><body style='margin:0;font:16px/20px monospace'><p id=p1 style='margin:0;color:red;font-weight:bold;background:yellow;text-decoration:underline'> a <i>bb</i> <b>c</b> <span style='font-size:20px'>d<u>e</u></span> f</p><div id=e1 contenteditable>xy</div><p id=p2 style='margin:0;color:red;background:yellow'> a <i>bbbb</i> <span class=k>k</span> f</p><div id=e2 contenteditable>xy</div><p id=p3 style='margin:0;color:red'><i>x<b style='background:lime'>y</b></i><em>q</em></p><div id=e3 contenteditable>xy</div><p id=p4 style='margin:0;color:red'><span>ab<i>cd</i></span>ef</p><div id=e4 contenteditable>xy</div>")
                '("eval getSelection().setBaseAndExtent(p1.firstChild,0,p1.lastChild,2); ''"
                   "mouse-move 5 46"
                   "mouse-down 5 46"
                   "mouse-move 10 46"
                   "mouse-move 100 66"
                   "mouse-up 100 66"
                   "eval getSelection().setBaseAndExtent(p2.querySelector('i').firstChild,2,p2.lastChild,2); ''"
                   "mouse-move 60 86"
                   "mouse-down 60 86"
                   "mouse-move 65 86"
                   "mouse-move 100 106"
                   "mouse-up 100 106"
                   "eval getSelection().setBaseAndExtent(p3,0,p3,2); ''"
                   "mouse-move 5 126"
                   "mouse-down 5 126"
                   "mouse-move 10 126"
                   "mouse-move 100 146"
                   "mouse-up 100 146"
                   "eval getSelection().setBaseAndExtent(p4.firstChild.firstChild,1,p4.lastChild,1); ''"
                   "mouse-move 15 166"
                   "mouse-down 15 166"
                   "mouse-move 20 166"
                   "mouse-move 100 186"
                   "mouse-up 100 186"
                   "eval JSON.stringify([e1.innerHTML, e2.innerHTML, e3.innerHTML, e4.innerHTML])"))))
    (is-equal (list "[\"xy<span style=\\\"color: rgb(255, 0, 0); font-weight: 700; background-color: rgb(255, 255, 0); text-decoration: underline;\\\"> a </span><i style=\\\"color: rgb(255, 0, 0); font-weight: 700;\\\">bb</i><span style=\\\"color: rgb(255, 0, 0); font-weight: 700; background-color: rgb(255, 255, 0); text-decoration: underline;\\\"> </span><b style=\\\"color: rgb(255, 0, 0);\\\">c</b><span style=\\\"color: rgb(255, 0, 0); font-weight: 700; background-color: rgb(255, 255, 0); text-decoration: underline;\\\"> </span><span style=\\\"color: rgb(255, 0, 0); font-weight: 700; font-size: 20px;\\\">d<u>e</u></span><span style=\\\"color: rgb(255, 0, 0); font-weight: 700; background-color: rgb(255, 255, 0); text-decoration: underline;\\\"> f</span>\",\"xy<i style=\\\"color: rgb(255, 0, 0);\\\"> bb</i><span style=\\\"color: rgb(255, 0, 0); background-color: rgb(255, 255, 0);\\\"> </span><span class=\\\"k\\\">k</span><span style=\\\"color: rgb(255, 0, 0); background-color: rgb(255, 255, 0);\\\"> f</span>\",\"xy<i style=\\\"color: rgb(255, 0, 0);\\\"> x<b style=\\\"background: lime;\\\">y</b></i><em style=\\\"color: rgb(255, 0, 0);\\\">q</em>\",\"xy<span style=\\\"color: rgb(255, 0, 0);\\\"> b<i>cd</i></span><span style=\\\"color: rgb(255, 0, 0);\\\">e</span>\"]")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest dropped-blocks-and-line-breaks
  ;; as Chrome (its innerHTML, ReplaceSelectionCommand): a dragged range across
  ;; blocks or line breaks carries them; the line of the first block joins the
  ;; line of the drop, that of the last the rest of the line after it (a line
  ;; break before it, or the block there is split), the others are blocks; a
  ;; heading or the last block at the end of the line stays a block
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='margin:0;font:16px/20px monospace'><div id=s1 style='height:40px'><p style='margin:0'>one <b>two</b></p><p style='margin:0'>three</p></div><div id=e1 contenteditable style='height:40px'>xy</div><div id=s2 style='height:40px'>one<br>two</div><div id=e2 contenteditable style='height:40px'>xy</div><div id=s3 style='height:40px'><p style='margin:0'>one</p><p style='margin:0'>two</p></div><div id=e3 contenteditable style='height:40px'><p style='margin:0'>xy</p></div><div id=s4 style='height:60px'><p style='margin:0'>aa</p><p style='margin:0'>bb</p>cc</div><div id=e4 contenteditable style='height:40px'>xy</div><div id=s5 style='height:40px'>ab<div>cd</div></div><div id=e5 contenteditable style='height:40px'><div>xy</div></div><div id=s6 style='height:40px;color:red'><p style='margin:0'>one</p><p style='margin:0;color:blue'>two <i>ii</i></p></div><div id=e6 contenteditable style='height:40px'>xy</div><div id=s7 style='height:40px'><p style='margin:0'>ab</p><h3 style='margin:0;font-size:16px'>cd</h3></div><div id=e7 contenteditable style='height:40px'>xy</div>")
                '("eval getSelection().setBaseAndExtent(s1.firstChild.firstChild,1,s1.lastChild.firstChild,3); ''"
                   "mouse-move 20 46"
                   "mouse-down 20 46"
                   "mouse-move 25 46"
                   "mouse-move 10 86"
                   "mouse-up 10 86"
                   "eval getSelection().setBaseAndExtent(s2.firstChild,1,s2.lastChild,2); ''"
                   "mouse-move 20 126"
                   "mouse-down 20 126"
                   "mouse-move 25 126"
                   "mouse-move 10 166"
                   "mouse-up 10 166"
                   "eval getSelection().setBaseAndExtent(s3.firstChild.firstChild,0,s3.lastChild.firstChild,3); ''"
                   "mouse-move 5 206"
                   "mouse-down 5 206"
                   "mouse-move 10 206"
                   "mouse-move 10 246"
                   "mouse-up 10 246"
                   "eval getSelection().setBaseAndExtent(s4.firstChild.firstChild,0,s4.lastChild,2); ''"
                   "mouse-move 5 286"
                   "mouse-down 5 286"
                   "mouse-move 10 286"
                   "mouse-move 10 346"
                   "mouse-up 10 346"
                   "eval getSelection().setBaseAndExtent(s5.firstChild,0,s5.lastChild.firstChild,2); ''"
                   "mouse-move 5 386"
                   "mouse-down 5 386"
                   "mouse-move 10 386"
                   "mouse-move 10 426"
                   "mouse-up 10 426"
                   "eval getSelection().setBaseAndExtent(s6.firstChild.firstChild,0,s6.lastChild.lastChild.firstChild,1); ''"
                   "mouse-move 5 466"
                   "mouse-down 5 466"
                   "mouse-move 10 466"
                   "mouse-move 100 506"
                   "mouse-up 100 506"
                   "eval getSelection().setBaseAndExtent(s7.firstChild.firstChild,0,s7.lastChild.firstChild,2); ''"
                   "mouse-move 5 546"
                   "mouse-down 5 546"
                   "mouse-move 10 546"
                   "mouse-move 10 586"
                   "mouse-up 10 586"
                   "eval [e1,e2,e3,e4,e5,e6,e7].map(e => e.innerHTML).join('\\n')"))))
    (is-equal (list "x ne <b>two<br></b>thr y"
                    "x ne<br>tw y"
                    "<p style=\"margin:0\">x one</p><p style=\"margin:0\">two y</p>"
                    "x aa<p style=\"margin: 0px;\">bb</p>cc y"
                    "<div>x ab</div><div>cd y</div>"
                    "xy<span style=\"color: rgb(255, 0, 0);\"> one</span><p style=\"margin: 0px; color: blue;\">two <i>i</i></p>"
                    "x ab<h3 style=\"margin: 0px; font-size: 16px;\">cd</h3>y")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest dragging-text-into-and-out-of-a-frame
  ;; as Chrome (its log): the selected text is dragged from the page into
  ;; a textarea of a frame, and from the frame to a textarea of the page;
  ;; the events go to the documents under the pointer
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='margin:0;font:16px/20px sans-serif'><p id=p style='margin:0'>hello world here</p><textarea id=t style='display:block;margin:0;width:300px;height:60px'>xy</textarea><iframe id=f style='border:0;display:block;width:300px;height:80px' srcdoc='<body style=&#39;margin:0;font:16px/20px sans-serif&#39;><p id=fp style=&#39;margin:0&#39;>frame words here</p><textarea id=ft style=&#39;display:block;margin:0;width:200px;height:40px&#39;>fx</textarea><script>var P=&#39;F.&#39;;var log=parent.log;for (const k of [&#39;dragstart&#39;,&#39;dragenter&#39;,&#39;dragleave&#39;,&#39;drop&#39;,&#39;dragend&#39;,&#39;input&#39;,&#39;mousedown&#39;,&#39;mouseup&#39;]) document.addEventListener(k, ev => { if (k==&#39;dragover&#39; && log.length && log[log.length-1].startsWith(P+k)) return; log.push(P+k + &#39;@&#39; + (ev.target.id||ev.target.nodeName) + (ev.dataTransfer?(&#39;[&#39;+ev.dataTransfer.getData(&#39;text/plain&#39;)+&#39;|&#39;+ev.dataTransfer.dropEffect+&#39;]&#39;):&#39;&#39;) + (k==&#39;input&#39;?ev.inputType:&#39;&#39;)) }, true)</script>'></iframe><script>var log=[];var P='T.';for (const k of ['dragstart','dragenter','dragleave','drop','dragend','input','mousedown','mouseup']) document.addEventListener(k, ev => { if (k=='dragover' && log.length && log[log.length-1].startsWith(P+k)) return; log.push(P+k + '@' + (ev.target.id||ev.target.nodeName) + (ev.dataTransfer?('['+ev.dataTransfer.getData('text/plain')+'|'+ev.dataTransfer.dropEffect+']'):'') + (k=='input'?ev.inputType:'')) }, true)</script>")
                '("eval getSelection().setBaseAndExtent(p.firstChild,0,p.firstChild,5); log.length=0; ''"
                  "mouse-move 20 46"
                  "mouse-down 20 46"
                  "mouse-move 25 46"
                  "mouse-move 40 130"
                  "mouse-move 40 160"
                  "mouse-up 40 160"
                  "eval 'into frame: '+JSON.stringify([log.join(' '), f.contentDocument.getElementById('ft').value])"
                  "eval var fd=f.contentDocument; fd.getSelection().setBaseAndExtent(fd.getElementById('fp').firstChild,0,fd.getElementById('fp').firstChild,5); log.length=0; ''"
                  "eval log.length=0; ''"
                  "mouse-move 20 132"
                  "mouse-down 20 132"
                  "mouse-move 25 132"
                  "mouse-move 40 100"
                  "mouse-move 42 100"
                  "mouse-up 42 100"
                  "eval 'from frame: '+JSON.stringify([log.join(' '), t.value])"))))
    (is-equal '("into frame: [\"T.mousedown@p T.dragstart@#text[hello|none] T.dragenter@p[|copy] F.dragenter@fp[|copy] T.dragleave@p[|none] F.dragenter@ft[|copy] F.dragleave@fp[|none] F.drop@ft[hello|copy] F.input@ftinsertFromDrop T.dragend@#text[|copy]\",\"fxhello\"]"
                "from frame: [\"F.mousedown@fp F.dragstart@#text[frame|none] F.dragenter@fp[|copy] T.dragenter@t[|copy] F.dragleave@fp[|none] T.drop@t[frame|copy] T.input@tinsertFromDrop F.dragend@#text[|copy]\",\"xyframe\"]")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest mouse-events-of-a-press-in-a-frame-go-to-the-frame
  ;; as Chrome (its log): pressed in a frame and released outside it, the
  ;; mouseup (and the moves while the button is held) go to the document
  ;; of the frame, at its root element there, and the click at the common
  ;; ancestor; once released, the moves go to the page again
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='margin:0;font:16px/20px sans-serif'><p id=p style='margin:0'>hello world here</p><textarea id=t style='display:block;margin:0;width:300px;height:60px'>xy</textarea><iframe id=f style='border:0;display:block;width:300px;height:80px' srcdoc='<body style=&#39;margin:0;font:16px/20px sans-serif&#39;><p id=fp style=&#39;margin:0&#39;>frame words here</p><script>var P=&#39;F.&#39;;var log=parent.log;for (const k of [&#39;mousedown&#39;,&#39;mouseup&#39;,&#39;mousemove&#39;,&#39;click&#39;]) document.addEventListener(k, ev => { if (log.length && log[log.length-1]==P+k+&#39;@&#39;+(ev.target.id||ev.target.nodeName)) return; log.push(P+k + &#39;@&#39; + (ev.target.id||ev.target.nodeName)) }, true)</script>'></iframe><script>var log=[];var P='T.';for (const k of ['mousedown','mouseup','mousemove','click']) document.addEventListener(k, ev => { if (log.length && log[log.length-1]==P+k+'@'+(ev.target.id||ev.target.nodeName)) return; log.push(P+k + '@' + (ev.target.id||ev.target.nodeName)) }, true)</script>")
                '("mouse-move 20 132" "mouse-down 20 132" "mouse-move 30 133" "mouse-move 40 80"
                  "mouse-move 42 82" "mouse-up 42 82" "mouse-move 45 82"
                  "eval log.join(' ')"))))
    (is-equal '("F.mousemove@fp F.mousedown@fp F.mousemove@fp F.mousemove@HTML F.mouseup@HTML F.click@HTML T.mousemove@t")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest pointer-over-a-frame-is-over-its-iframe-in-the-page
  ;; as Chrome (its log): each document has what the pointer is over, in
  ;; the page the iframe; coming into the frame, the page's events come
  ;; first, then the frame's; leaving it, the frame's first; the
  ;; relatedTarget is in the same document (none from another);
  ;; mouseenter and mouseleave go to the document too
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='margin:0'><div style='height:50px'></div><iframe id=f style='border:3px solid;padding:5px;width:200px;height:100px;margin:0;display:block' srcdoc='<body style=&#39;margin:0&#39;><p id=fp style=&#39;margin:5px 0;height:20px&#39;>p</p><div style=&#39;height:300px&#39;></div>'></iframe><textarea id=t></textarea><div style='height:2000px'></div><script>var log=[];function lab(e) { return e.id || e.nodeName; }function add(doc, pre) { for (const k of ['mouseover','mouseout','mouseenter','mouseleave','mousemove']) doc.addEventListener(k, e => log.push(pre+'.'+e.type+'@'+lab(e.target)+'('+e.clientX+','+e.clientY+')'+(e.relatedTarget ? '>'+lab(e.relatedTarget) : '')), true); }add(document, 'T'); f.onload = () => add(f.contentDocument, 'F');</script>")
                '("mouse-move 600 300" "eval log.length = 0; ''" "mouse-move 20 100" "mouse-move 20 60"
                  "mouse-move 40 135" "mouse-move 30 210"
                  "eval log.filter(s => !/mousemove/.test(s)).join(' ')"))))
    (is-equal '("T.mouseout@DIV(20,64)>f T.mouseleave@DIV(20,64)>f T.mouseover@f(20,64)>DIV T.mouseenter@f(20,64)>DIV F.mouseover@fp(12,6) F.mouseenter@#document(12,6) F.mouseenter@HTML(12,6) F.mouseenter@BODY(12,6) F.mouseenter@fp(12,6) F.mouseout@fp(12,-34) F.mouseleave@fp(12,-34) F.mouseleave@BODY(12,-34) F.mouseleave@HTML(12,-34) F.mouseleave@#document(12,-34) T.mouseout@f(20,24)>DIV T.mouseleave@f(20,24)>DIV T.mouseover@DIV(20,24)>f T.mouseenter@DIV(20,24)>f T.mouseout@DIV(40,99)>f T.mouseleave@DIV(40,99)>f T.mouseover@f(40,99)>DIV T.mouseenter@f(40,99)>DIV F.mouseover@DIV(32,41) F.mouseenter@#document(32,41) F.mouseenter@HTML(32,41) F.mouseenter@BODY(32,41) F.mouseenter@DIV(32,41) F.mouseout@DIV(22,116) F.mouseleave@DIV(22,116) F.mouseleave@BODY(22,116) F.mouseleave@HTML(22,116) F.mouseleave@#document(22,116) T.mouseout@f(30,174)>t T.mouseleave@f(30,174)>t T.mouseover@t(30,174)>f T.mouseenter@t(30,174)>f")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest a-scroll-moves-the-hover-without-a-move-of-the-pointer
  ;; as Chrome (its log): when a script scrolls a frame or the page under
  ;; the pointer, what is under it now has its mouseover at once (no
  ;; mousemove until the pointer moves)
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='margin:0'><div style='height:50px'></div><iframe id=f style='border:3px solid;padding:5px;width:200px;height:100px;margin:0;display:block' srcdoc='<body style=&#39;margin:0&#39;><p id=fp style=&#39;margin:5px 0;height:20px&#39;>p</p><div style=&#39;height:300px&#39;></div>'></iframe><textarea id=t></textarea><div style='height:2000px'></div><script>var log=[];function lab(e) { return e.id || e.nodeName; }function add(doc, pre) { for (const k of ['mouseover','mouseout','mouseenter','mouseleave','mousemove']) doc.addEventListener(k, e => log.push(pre+'.'+e.type+'@'+lab(e.target)+'('+e.clientX+','+e.clientY+')'+(e.relatedTarget ? '>'+lab(e.relatedTarget) : '')), true); }add(document, 'T'); f.onload = () => add(f.contentDocument, 'F');</script>")
                '("mouse-move 50 104" "mouse-move 50 105"
                  "eval log.length = 0; f.contentWindow.scrollTo(0,30); ''" "mouse-move 51 105"
                  "eval window.first = log.join(' '); ''" "mouse-move 50 215"
                  "eval log.length = 0; scrollTo(0,100); ''"
                  "eval first + ' | ' + log.join(' ')"))))
    (is-equal '("F.mouseout@fp(42,11)>DIV F.mouseleave@fp(42,11)>DIV F.mouseover@DIV(42,11)>fp F.mouseenter@DIV(42,11)>fp F.mousemove@DIV(43,11) | T.mouseout@t(50,179)>DIV T.mouseleave@t(50,179)>DIV T.mouseover@DIV(50,179)>t T.mouseenter@DIV(50,179)>t")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest a-held-pointer-is-followed-once-a-frame
  ;; as Chrome, which sends pointermove once a frame: while a button is
  ;; held, the page gets the moves of the pointer at once, not when it
  ;; rests (as the hover waits), so that what it drags follows; moves
  ;; less than a frame apart wait for the next frame (a tick)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=a style='height:300px'></div><script>log=[];a.onpointermove=e=>log.push(e.clientX+':'+e.buttons)</script>"))
        (top +view-top+))
    (flet ((send (&rest event) (clairn/browser:browser-page-event browser event))
           (moves () (browser-js browser "log.join(' ')")))
      (send :mouse-move 10 (+ top 10))
      (send :tick)
      (clairn/browser:browser-wait browser 50)
      (send :tick)
      (send :mouse-down 10 (+ top 10) 1 1)
      (browser-js browser "log.length = 0; ''")
      (send :mouse-move 30 (+ top 12))
      ;; (at once, with no rest)
      (is-equal "30:1" (moves))
      (send :mouse-move 40 (+ top 12))
      ;; (less than a frame later: not yet)
      (is-equal "30:1" (moves))
      (clairn/browser:browser-wait browser 20)
      (send :tick)
      ;; (at the next frame)
      (is-equal "30:1 40:1" (moves))
      (send :mouse-up 40 (+ top 12) 1))))

#-(and clysm (not clysm-native))
(deftest mouse-events-in-a-frame-have-the-frame-s-coordinates
  ;; as Chrome (its log): clientX and clientY of the mouse events of a
  ;; frame's document are in the frame's viewport (from the content box
  ;; of the iframe, less its scroll), also outside it while the button
  ;; pressed in it is held (negative); view is the frame's window and
  ;; pageY adds its scroll; a range field there takes the value under the
  ;; pointer
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='margin:0;font:16px/20px sans-serif'><p style='margin:0;height:86px'>hello</p><iframe id=f style='border:3px solid;padding:5px;display:block;width:300px;height:80px' srcdoc='<body style=&#39;margin:0;font:16px/20px sans-serif&#39;><p id=fp style=&#39;margin:0&#39;>frame words here</p><input type=range id=r style=&#39;margin:0;width:200px;display:block&#39;><p style=&#39;height:300px&#39;></p><script>var log=parent.log;for (const k of [&#39;mousedown&#39;,&#39;mouseup&#39;,&#39;mousemove&#39;]) document.addEventListener(k, ev => log.push(&#39;F.&#39;+k+&#39;@&#39;+(ev.target.id||ev.target.nodeName)+&#39;(&#39;+ev.clientX+&#39;,&#39;+ev.clientY+&#39;)&#39;+ev.pageY+(ev.view===window?&#39;&#39;:&#39;!view&#39;)), true)</script>'></iframe><script>var log=[];document.addEventListener('mousemove', ev => log.push('T.mousemove@'+(ev.target.id||ev.target.nodeName)+'('+ev.clientX+','+ev.clientY+')'), true)</script>")
                '("mouse-move 20 140" "mouse-down 20 140" "mouse-move 40 80" "mouse-up 42 82"
                  "mouse-move 45 82"
                  "eval f.contentWindow.scrollTo(0,30); ''" "mouse-move 50 145"
                  "eval f.contentWindow.scrollTo(0,0); ''"
                  "mouse-move 158 158" "mouse-down 158 158" "mouse-up 158 158"
                  "eval log.join(' ') + ' ' + f.contentDocument.getElementById('r').value"))))
    (is-equal '("F.mousemove@fp(12,10)10 F.mousedown@fp(12,10)10 F.mousemove@HTML(32,-50)-50 F.mouseup@HTML(34,-48)-48 T.mousemove@P(45,46) F.mousemove@BODY(42,15)45 F.mousemove@r(150,28)28 F.mousedown@r(150,28)28 F.mouseup@r(150,28)28 77")
              (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest a-selection-dragged-below-the-text-goes-to-the-end-of-its-last-line
  ;; as Chrome (#189): below the content of the document, or below the
  ;; last line of a block (in its padding), the selection goes to the end
  ;; of the last line, not to the place under the pointer in it
  (flet ((focus-after-drag (html y)
           (remove "" (script-output
                       (test-data-url html)
                       (list "mouse-down 5 46" (format nil "mouse-move 30 ~D" y)
                             (format nil "mouse-up 30 ~D" y)
                             "eval [getSelection().focusNode.data, getSelection().focusOffset].join()"))
                   :test #'string=)))
    (is-equal '("second line,11")
              (focus-after-drag "<!doctype html><body style='margin:0;font:16px/20px sans-serif'><p style='margin:0'>first line</p><p style='margin:0'>second line</p>" 300))
    (is-equal '("second line,11")
              (focus-after-drag "<!doctype html><body style='margin:0;font:16px/20px sans-serif;padding-bottom:200px'><p style='margin:0'>first line</p><p style='margin:0'>second line</p>" 300))
    (is-equal '("more words,10")
              (focus-after-drag "<!doctype html><body style='margin:0;font:16px/20px sans-serif'><p style='margin:0'>first line</p><div style='padding-bottom:200px'>second line<br>more words</div><p style='margin:0'>third</p>" 186))))

#-(and clysm (not clysm-native))
(deftest inside-disc-marker-gap
  ;; the text after an inside disc marker starts as in Chrome: the bullet,
  ;; then a 1em gap; a text field is as tall as its own font's line, even
  ;; when its value falls back to another font
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><body style='margin:0;font:16px sans-serif'>
<ul style='list-style-position:inside;padding:0;margin:0'><li><span id=a>disc</span></li></ul>
<ul style='list-style-position:inside;padding:0;margin:0;font-size:32px'><li><span id=b>disc</span></li></ul>
<input id=c><input id=d value='日本語'>")))
    (flet ((rect (id side)
             (parse-integer
              (browser-js browser
                          (format nil "String(Math.round(document.getElementById('~A').getBoundingClientRect().~A))"
                                  id side)))))
      (is-equal 23 (rect "a" "left"))
      (is-equal 45 (rect "b" "left"))
      (is-equal (rect "c" "height") (rect "d" "height")))))

#-(and clysm (not clysm-native))
(deftest scroll-into-view-in-a-frame-scrolls-the-page-around-it
  ;; as Chrome: scrollIntoView() of an element in a frame scrolls the frame,
  ;; then the page around it so that the element is in view there too
  (let ((browser (open-test-browser "<!doctype html><body style='margin:0;height:2000px'><div style='height:50px'>top</div><iframe id=f style='border:0;width:300px;height:200px;display:block' srcdoc=\"<body style='margin:0;height:1000px'><div style='height:30px'></div><div id=b style='height:30px'>bbb</div>\"></iframe>")))
    (clairn/browser::browser-run-loop browser)
    (is-equal "30,50"
              (browser-js browser "f.contentDocument.documentElement.scrollTop = 20; f.contentDocument.getElementById('b').scrollIntoView(); [f.contentWindow.scrollY, scrollY].join()"))
    ;; (block: 'nearest' when it is in view: neither moves)
    (is-equal "30,50"
              (browser-js browser "f.contentDocument.getElementById('b').scrollIntoView({block: 'nearest'}); [f.contentWindow.scrollY, scrollY].join()"))))

#-(and clysm (not clysm-native))
(deftest scroll-events-come-in-the-frame-after-the-timers
  ;; as Chrome (#222): the scroll events come in the rendering update of
  ;; the next frame, after a setTimeout(0) queued after the scroll and
  ;; just before the requestAnimationFrame callbacks; the callbacks of a
  ;; frame get the same time, one cancelled by a callback before it does
  ;; not run, and resize comes in the frame too.  (The scroll is made
  ;; when no frame is pending: a frame already due runs before a later
  ;; timer.)
  (let ((lines (script-output
                (test-data-url "<!doctype html><body style='height:3000px'><script>log = []; start = () => { onscroll = () => log.push('p' + scrollY); onscrollend = () => log.push('pe'); scrollTo(0, 30); log.push('sync'); setTimeout(() => log.push('t0'), 0); requestAnimationFrame(() => log.push('raf')); return '' }; var times = [], id2; requestAnimationFrame(t => { times.push(t); cancelAnimationFrame(id2) }); id2 = requestAnimationFrame(() => times.push('no')); requestAnimationFrame(t => times.push(t))</script>")
                (list "wait 100" "eval start()" "wait 100" "eval log.join()" "eval String(times.length == 2 && times[0] == times[1])"))))
    (is-equal '("sync,t0,p30,pe,raf" "true") (remove "" lines :test #'string=))))

#-(and clysm (not clysm-native))
(deftest a-page-without-a-window-gets-scroll-and-scrollend
  ;; as Chrome: scrollTo of a page that no window shows (the eval command)
  ;; goes as far as the document does, and scroll then scrollend come at
  ;; the document (they did not come)
  (let* ((clairn/script:*console-to-stderr* nil)
         (page (clairn/browser:load-page-settled
                (test-data-url "<!doctype html><body style='margin:0;height:3000px'><script>var log = ''; document.onscroll = () => log += 's'; document.onscrollend = () => log += 'e'; onscrollend = () => log += 'w'; scrollTo(0, 500); scrollTo(0, 1e6)</script>")
                :width 800 :height 600)))
    (is-equal "sew" (clairn/browser:page-eval page "log"))
    (is-equal "2400" (clairn/browser:page-eval page "String(scrollY)"))))

#-(and clysm (not clysm-native))
(deftest wheel-and-scroll-into-view-follow-containing-blocks
  ;; as Chrome: the wheel over an absolute box whose containing block is
  ;; outside a scroll container scrolls the page, not the container, and
  ;; scrollIntoView of what is in it does not scroll the container either
  ;; (both went up the boxes it is in, through the container).  A box
  ;; whose containing block is inside the container scrolls it.
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0;height:3000px'><div id=cb style='position:relative'><div id=s style='overflow:auto;height:100px;width:200px;margin-top:20px'><div style='height:30px'></div><div id=a style='position:absolute;top:10px;left:300px;width:50px;height:60px'><div id=c style='height:10px'></div></div><div id=r style='position:relative;height:80px'><div id=b style='position:absolute;top:5px;left:5px;width:20px;height:20px'></div></div><div style='height:400px'></div><div id=a2 style='position:absolute;top:10px;left:10px;width:30px;height:30px'></div></div></div>")))
    (clairn/browser:browser-event browser (list :mouse-move 320 (+ +view-top+ 44)))
    (clairn/browser:browser-event browser '(:wheel 0 100))
    (clairn/browser::browser-run-loop browser)
    (is-equal "0,100" (browser-js browser "[s.scrollTop, scrollY].join()"))
    (is-equal "0,30" (browser-js browser "scrollTo(0, 0), c.scrollIntoView(), [s.scrollTop, scrollY].join()"))
    (is-equal "0,30" (browser-js browser "a2.scrollIntoView(), [s.scrollTop, scrollY].join()"))
    (is-equal "35,20" (browser-js browser "scrollTo(0, 0), b.scrollIntoView(), [s.scrollTop, scrollY].join()"))))

#-(and clysm (not clysm-native))
(deftest text-indent-in-shrink-to-fit-widths
  ;; the text-indent (inherited) widens the first line of an absolutely
  ;; positioned box, a float and an inline-block; an absolutely positioned
  ;; box that was inline starts after the indent of its parent's line
  (let* ((browser (open-test-browser
                   "<body style='margin:0;font:16px sans-serif'>
<div style='text-indent:20px;position:relative'><span id=a style='position:absolute'>I</span>x</div>
<div style='position:relative'><span id=b style='position:absolute'>I</span>x</div>
<div style='text-indent:-10px;height:30px'><span id=c style='float:left'>neg</span></div>
<div style='height:30px'><span id=d style='float:left'>neg</span></div>
<div style='text-indent:30px;position:relative;height:20px'><span id=e style='position:absolute'>e</span></div>
<div style='text-indent:30px;position:relative;height:20px'><div id=f style='position:absolute'>f</div></div>"))
         (document (clairn/browser:page-document (clairn/browser:browser-page browser))))
    (flet ((box (id) (clairn/dom:element-box (clairn/dom:get-element-by-id document id))))
      (is (< (abs (- (clairn/layout:box-width (box "a")) (clairn/layout:box-width (box "b")) 20)) 0.01))
      (is (< (abs (- (clairn/layout:box-width (box "d")) (clairn/layout:box-width (box "c")) 10)) 0.01))
      (is (< (abs (- (clairn/layout:box-x (box "e")) 30)) 0.01))
      (is (< (abs (clairn/layout:box-x (box "f"))) 0.01)))))

#-(and clysm (not clysm-native))
(deftest rtl-text-indent-on-the-right
  ;; in a right-to-left block the text-indent is on the start side, the
  ;; right, also with text-align:left; an absolutely positioned box on
  ;; the line starts after it too
  (let* ((browser (open-test-browser
                   "<body style='margin:0;font:16px sans-serif'>
<div dir=rtl style='text-indent:30px;position:relative;width:300px;height:20px'><span id=a style='position:absolute'>abs</span><span id=t style='display:inline-block'>text</span></div>
<div dir=rtl style='text-indent:30px;width:300px;text-align:left'><span id=l style='display:inline-block'>text</span></div>"))
         (document (clairn/browser:page-document (clairn/browser:browser-page browser))))
    (flet ((box (id) (clairn/dom:element-box (clairn/dom:get-element-by-id document id))))
      (let ((tb (box "t")))
        (is (< (abs (- (+ (clairn/layout:box-x tb) (clairn/layout:box-width tb)) 270)) 0.01)))
      (let ((ab (box "a")))
        (is (< (abs (- (+ (clairn/layout:box-x ab) (clairn/layout:box-width ab)) 270)) 0.01)))
      (is (< (abs (clairn/layout:box-x (box "l"))) 0.01)))))

#-(and clysm (not clysm-native))
(deftest block-form-controls-shrink-to-fit
  ;; as Chrome, a button or a drop-down list with display:block and an
  ;; automatic width is as wide as its contents (auto margins center it);
  ;; a flex item still stretches
  (let* ((browser (open-test-browser
                   "<body style='margin:0;font:16px sans-serif'>
<button id=a style='display:block'>blk</button><button id=b style='display:inline-block'>blk</button>
<button id=c style='display:block;margin:0 auto'>blk</button>
<select id=s style='display:block'><option>abc</select>
<div style='display:flex;flex-direction:column'><button id=f>blk</button></div>"))
         (document (clairn/browser:page-document (clairn/browser:browser-page browser))))
    (flet ((box (id) (clairn/dom:element-box (clairn/dom:get-element-by-id document id))))
      (let ((width (clairn/layout:box-width (box "b"))))
        (is (< 20 width 100))
        (is (< (abs (- (clairn/layout:box-width (box "a")) width)) 0.01))
        (is (< (abs (- (clairn/layout:box-x (box "c")) (/ (- 800 width) 2))) 0.01)))
      (is (< (clairn/layout:box-width (box "s")) 100))
      (is (< (abs (- (clairn/layout:box-width (box "f")) 800)) 0.01)))))

#-(and clysm (not clysm-native))
(deftest legend-align-and-justify-self
  ;; as Chrome, the align attribute of a legend moves the box itself
  ;; (through justify-self), outside a fieldset as on its border; a
  ;; block's justify-self aligns it (an automatic width shrinks to fit)
  (let* ((browser (open-test-browser
                   "<body style='margin:0;font:16px sans-serif'>
<legend id=a align=right style='display:block;width:400px'>r</legend>
<legend id=b align=center style='display:block;width:400px'>c</legend>
<div dir=rtl><legend id=c align=left style='display:block;width:400px'>l</legend></div>
<legend id=d style='display:block;width:400px;text-align:right'>t</legend>
<div id=e style='justify-self:end'>end</div>
<fieldset style='margin:0;border:2px solid;padding:0 10px'><legend id=f align=right style='width:100px'>x</legend></fieldset>"))
         (document (clairn/browser:page-document (clairn/browser:browser-page browser))))
    (flet ((box (id) (clairn/dom:element-box (clairn/dom:get-element-by-id document id))))
      (let ((width (clairn/layout:box-width (box "a"))))
        (is (< (abs (- (clairn/layout:box-x (box "a")) (- 800 width))) 0.01))
        (is (< (abs (- (clairn/layout:box-x (box "b")) (/ (- 800 width) 2))) 0.01)))
      (is (< (abs (clairn/layout:box-x (box "c"))) 0.01))
      (is (< (abs (clairn/layout:box-x (box "d"))) 0.01))
      (let ((e (box "e")))
        (is (< (clairn/layout:box-width e) 100))
        (is (< (abs (- (+ (clairn/layout:box-x e) (clairn/layout:box-width e)) 800)) 0.01)))
      (let ((f (box "f")))
        (is (< (abs (- (+ (clairn/layout:box-x f) (clairn/layout:box-width f)) 788)) 0.01))))))

#-(and clysm (not clysm-native))
(deftest text-field-client-area-is-the-inner-editor
  ;; as Chrome, the clientWidth, clientLeft and scrollWidth of a one-line
  ;; text field are of its inner editor (without the left and right
  ;; padding); the height keeps the padding; the largest scrollLeft is
  ;; as before.  A textarea and a button are as other boxes.
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:16px sans-serif'><input id=a style='width:177px'><input id=b style='width:177px' value='a long long long long value that overflows the field for sure yes'><input id=c style='width:177px;padding:5px 20px;border:3px solid'><input id=d type=button value=btn style='width:31px;padding:0;border:2px solid'><textarea id=e style='width:153px;padding:0;border:1px solid'></textarea>")))
    (is-equal "177 4 177 17" (browser-js browser "[a.clientWidth, a.clientLeft, a.scrollWidth, a.clientHeight].join(' ')"))
    (is-equal "177 23 25" (browser-js browser "[c.clientWidth, c.clientLeft, c.clientHeight].join(' ')"))
    (is-equal "true" (browser-js browser "b.scrollLeft = 10000, b.scrollWidth > 177 && b.scrollLeft === b.scrollWidth - b.clientWidth"))
    (is-equal "4 2" (browser-js browser "[d.offsetWidth - d.clientWidth, d.clientLeft].join(' ')"))
    (is-equal "153 1" (browser-js browser "[e.clientWidth, e.clientLeft].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest glyph-advances-scaled-as-freetype
  ;; as Chrome (FreeType's 16.16 scale): an ideograph of a font of 1000
  ;; units per em is a little wider than 16px at 16px, so a drop-down
  ;; list of three of them is 71px wide (49px of text), not 70
  (let* ((browser (open-test-browser
                   "<meta charset=utf-8><body style='margin:0'><select id=s style='font:16px sans-serif'><option>日本語</select>"))
         (document (clairn/browser:page-document (clairn/browser:browser-page browser)))
         (box (clairn/dom:element-box (clairn/dom:get-element-by-id document "s")))
         (width (clairn/platform:text-width (clairn/layout/box::style-font (clairn/layout:box-style box))
                                            "日本語")))
    (is (< 48d0 width 48.001d0))
    (is-equal 71d0 (clairn/layout:box-width box))))

#-(and clysm (not clysm-native))
(deftest textarea-columns-and-select-lines
  ;; a textarea is as wide as cols average characters of its own font (and
  ;; a scroll bar); a drop-down list of Japanese text sits on the line as one
  ;; of Latin text (fallback fonts do not lower its baseline), and is as
  ;; wide as its text rounded up
  (let* ((browser (open-test-browser
                   "<body style='margin:0;font:16px sans-serif'>
<textarea id=a style='font:16px sans-serif'></textarea><textarea id=b style='font:16px sans-serif' cols=10></textarea><br>
<select id=s><option>日本語</select><select id=e><option>English</select>"))
         (document (clairn/browser:page-document (clairn/browser:browser-page browser))))
    (flet ((box (id) (clairn/dom:element-box (clairn/dom:get-element-by-id document id))))
      (let ((width (clairn/platform:text-area-width (clairn/layout/box::style-font
                                                     (clairn/layout:box-style (box "a")))
                                                    20)))
        ;; (Chrome: 193 px; half an em a character would be 175)
        (is (< 185 width 200))
        (is (< (abs (- (clairn/layout:box-width (box "a")) width 6)) 0.01)))
      (is (< (clairn/layout:box-width (box "b")) (clairn/layout:box-width (box "a"))))
      (is (< (abs (- (clairn/layout:box-y (box "s")) (clairn/layout:box-y (box "e")))) 0.01))
      (is-equal (clairn/layout:box-width (box "s")) (fround (clairn/layout:box-width (box "s")))))))

#-(and clysm (not clysm-native))
(deftest list-symbol-markers-are-shapes
  ;; disc, circle and square markers are drawn as shapes (as Chrome), not
  ;; as characters, outside and inside
  (dolist (position '("outside" "inside"))
    (let* ((browser (open-test-browser
                     (format nil "<body style='margin:0;font:16px sans-serif;color:rgb(255,0,0)'><ul style='list-style-position:~A'><li>a<li style='list-style-type:circle'>b<li style='list-style-type:square'>c</ul>" position)))
           (boxes (clairn/browser::page-boxes (clairn/browser:browser-page browser)))
           (items (clairn/paint:paint-document boxes)))
      (flet ((shape (kind)
               (find-if (lambda (item)
                          (and (eq (svref item 0) kind)
                               (typep (svref item 5) 'clairn/css/values::color)
                               (= (clairn/css:color-r (svref item 5)) 255)))
                        items)))
        (let ((disc (shape :rrect)) (circle (shape :ring)) (square (shape :rect)))
          (is (and disc circle square))
          (when (and disc square)
            ;; the same size, the bullet of a 16px font
            (is (= (svref disc 3) (svref disc 4) (svref square 3)))
            (is (<= 4 (svref disc 3) 6))
            ;; left of the text (40px in) and in its line
            (is (< (svref disc 1) (if (string= position "outside") 40 50)))
            (is (< 0 (svref disc 2) 18))))
        (is (notany (lambda (item)
                      (and (eq (svref item 0) :text)
                           (find (char (svref item 5) (svref item 6)) '(#\• #\◦ #\▪))))
                    items))))))

#-(and clysm (not clysm-native))
(deftest keys-and-the-wheel-scroll-smoothly
  ;; as Chrome (#120): a key or the wheel does not jump, the page (or the
  ;; scroll container) goes there in the frames after, ease-in-out in 150
  ;; ms for a key; each frame fires scroll, the last scrollend.  A second
  ;; key meanwhile goes on from where the first was going
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0;height:5000px'><div id=s style='overflow:auto;width:300px;height:200px'><div style='height:2000px'></div></div><script>var log = ''; onscroll = () => log += 's'; onscrollend = () => log += 'E'; s.onscroll = () => log += 'c'; s.onscrollend = () => log += 'C'</script>")))
    (clairn/browser:browser-event browser '(:key :down))
    (is-equal 0 (round (clairn/browser:browser-scroll-y browser)))
    (sleep 0.08)
    (clairn/browser/window::step-user-scrolls browser)
    (let ((y (clairn/browser:browser-scroll-y browser)))
      (is (< 0 y 40)))
    (clairn/browser:browser-event browser '(:key :down))
    (clairn/browser::browser-run-loop browser)
    (is-equal 80 (round (clairn/browser:browser-scroll-y browser)))
    (let ((log (browser-js browser "log")))
      (is (> (length log) 3))
      (is-equal "E" (subseq log (1- (length log))))
      (is-equal 1 (count #\E log))
      (is-equal 0 (count #\c log)))
    (browser-js browser "log = ''")
    ;; the wheel over the scroll container
    (clairn/browser:browser-event browser (list :mouse-move 100 (+ +view-top+ 50)))
    (clairn/browser:browser-event browser '(:wheel 0 100))
    (is-equal "0" (browser-js browser "String(s.scrollTop)"))
    (clairn/browser::browser-run-loop browser)
    (is-equal "100 80" (browser-js browser "s.scrollTop + ' ' + scrollY"))
    (let ((log (browser-js browser "log")))
      (is (> (length log) 3))
      (is-equal "C" (subseq log (1- (length log))))
      (is-equal 1 (count #\C log)))))

#-(and clysm (not clysm-native))
(deftest a-fragment-without-scripts-scrolls-smoothly
  ;; as Chrome (#119): on a page without scripts whose scroll-behavior is
  ;; smooth, a link to a fragment of it goes there in the frames after
  ;; (it jumped); a page whose scroll-behavior is auto jumps
  (dolist (behavior '("smooth" "auto"))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600 :scripting nil))
          (url (test-data-url (format nil "<!doctype html><html style='scroll-behavior:~A'><body style='margin:0'><div style='height:3000px'></div><p id=far style='margin:0'>far</p><div style='height:3000px'></div>" behavior))))
      (clairn/browser:browser-navigate browser url)
      (clairn/browser:browser-navigate browser (clairn/util:concat url "#far"))
      (if (string= behavior "smooth")
          (progn
            (is-equal 0 (round (clairn/browser:browser-scroll-y browser)))
            (sleep 0.2)
            (clairn/browser/window::step-user-scrolls browser)
            (is (< 0 (clairn/browser:browser-scroll-y browser) 3000))
            (clairn/browser::browser-run-loop browser))
          (is-equal nil (clairn/browser/window::browser-user-scrolls browser)))
      (is-equal 3000 (round (clairn/browser:browser-scroll-y browser))))))

#-(and clysm (not clysm-native))
(deftest computed-relative-offset-percentages
  ;; top and bottom in % of a relative box: the height of the containing
  ;; block in 1/64px (down); the auto opposite side is the other negated,
  ;; not rounded; sticky ones are of the viewport (563.906px high here), as Chrome
  (let ((browser (open-test-browser
                  "<!doctype html><style>#w{width:100.1px;height:100.3px} #a{position:relative;top:10.01%;left:10.01%} #b{position:relative;bottom:10.5%} #c{position:relative;top:-2.5px} #e{position:sticky;top:10%}</style><div id=w><div id=a>a</div><div id=b>b</div><div id=c>c</div><div id=e>e</div></div>")))
    (is-equal "10.0312px -10.0397px 10.0156px|-10.5312px 10.5156px 0px|-2.5px 2.5px 0px|56.3906px auto auto"
              (browser-js browser "[...'abce'].map(i => { const s = getComputedStyle(document.getElementById(i)); return [s.top, s.bottom, s.left].join(' ') }).join('|')"))))

#-(and clysm (not clysm-native))
(deftest size-containment-of-range-and-file-inputs
  ;; as Chrome: a range and a file input have a natural size; under size
  ;; containment their height is 0 and their width is kept, and a date
  ;; input's fields do not count under inline-size containment
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div><input type=range id=r1 style='height:auto;width:auto'></div><div><input type=range id=r2 style='container-type:size'></div><div><input type=file id=f1></div><div><input type=file id=f2 style='container-type:size'></div><div><input type=range id=r3 style='container-type:size;height:16px'></div><div><input type=date id=d1 style='container-type:inline-size'></div>")))
    (is-equal "129x16 129x0 253x25 253x0 129x16 5x25"
              (browser-js browser "['r1','r2','f1','f2','r3','d1'].map(i => { const r = document.getElementById(i).getBoundingClientRect(); return r.width + 'x' + r.height }).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest the-space-key-types-one-space
  ;; the window of SDL reports a press of the space key twice: the key,
  ;; then its text (:text " "); one space is typed (the Electron shell
  ;; reports the key only).  Enter types one line break.
  (let ((browser (open-test-browser "<body style='margin:0'><input id=i style='display:block'><textarea id=t></textarea><div id=e contenteditable style='height:30px'>x</div>")))
    (flet ((type-in (id events)
             (click-element browser (format nil "#~A" id))
             (dolist (event events)
               (clairn/browser:browser-event browser event))
             (browser-js browser (format nil "JSON.stringify(~A.value ?? ~A.innerHTML)" id id))))
      (let ((sdl '((:text "a") (:key :space nil nil nil) (:text " ") (:text "b")
                   (:key :return nil nil nil) (:text "c"))))
        (is-equal "\"a bc\"" (type-in "i" sdl))
        (is-equal "\"a b\\nc\"" (type-in "t" sdl))
        (is-equal "\"xa b<div>c</div>\"" (type-in "e" sdl)))
      ;; the key alone; a space typed without the key (an input method)
      (is-equal "\"a bc  d\"" (type-in "i" '((:key :space nil nil nil) (:text " ") (:text " d")))))))

#-(and clysm (not clysm-native))
(deftest text-composed-with-an-input-method
  ;; the events of SDL's window for an input method (docs/desktop-apps.md):
  ;; what it composes, (:text-editing text start length), goes into the
  ;; field; what it commits, (:text ...), takes its place, once, whether
  ;; the empty preedit that ends it comes after or before; the keys that
  ;; reach the window meanwhile (the space that converts) type nothing
  (let ((browser (open-test-browser "<body style='margin:0'><input id=i style='display:block;font:16px monospace'><textarea id=t></textarea><div id=e contenteditable style='height:30px'>x</div>")))
    (flet ((type-in (id events)
             (click-element browser (format nil "#~A" id))
             (dolist (event events)
               (clairn/browser:browser-event browser event))
             (browser-js browser (format nil "JSON.stringify(~A.value ?? ~A.innerHTML)" id id))))
      (let ((ime '((:text "a") (:text-editing "か" 1 0) (:text-editing "かん" 2 0)
                   (:key :space nil nil nil) (:text-editing "漢" 0 1) (:text "漢")
                   (:text-editing "" 0 0) (:key :space nil nil nil) (:text " ") (:text "b"))))
        (is-equal "\"a漢 b\"" (type-in "i" ime))
        (is-equal "\"a漢 b\"" (type-in "t" ime))
        (is-equal "\"xa漢 b\"" (type-in "e" ime)))
      (is-equal "\"a漢 bか\"" (type-in "i" '((:key :end nil nil nil) (:text-editing "か" 1 0)
                                                (:text-editing "" 0 0) (:text "か"))))
      ;; Escape takes it away
      (is-equal "\"a漢 bか\"" (type-in "i" '((:key :end nil nil nil) (:text-editing "ん" 1 0)
                                                (:key :escape nil nil nil))))
      (is (not (clairn/browser/window::browser-composing-p browser))))
    ;; while it composes: underlined (a line 1px thick, 2px under the clause
    ;; converted), and the input method is told where the caret is
    (click-element browser "#i")
    (browser-js browser "i.value = ''")
    (clairn/browser:browser-event browser '(:text-editing "漢字" 0 1))
    (clairn/browser:browser-settle browser)
    (let* ((canvas (clairn/platform:make-canvas 800 600))
           ;; (the caret is drawn too)
           (marks (remove-if (lambda (m) (> (fourth m) 2))
                             (cdr (clairn/browser/window::overlay-signature browser canvas))))
           (caret (clairn/browser/window::text-input-caret browser)))
      (is-equal '(1 2) (sort (remove-duplicates (mapcar (lambda (m) (round (fourth m))) marks)) #'<))
      ;; (the thin line under both characters, the thick one under the first)
      (let ((thin (find 1 marks :key (lambda (m) (round (fourth m)))))
            (thick (find 2 marks :key (lambda (m) (round (fourth m))))))
        (is (and thin thick (= (first thin) (first thick))
                 (< (* 1.5 (third thick)) (third thin)))))
      (is caret)
      (when caret
        (destructuring-bind (x y w h) caret
          ;; (at the start of the field: the caret is before the clause)
          (is (<= 0 x 4))
          (is (<= +view-top+ y (+ +view-top+ 6)))
          (is (= w 1))
          (is (<= 14 h 24)))))
    (clairn/browser:browser-event browser '(:text "漢字"))
    (is-equal "漢字" (browser-js browser "i.value"))))

#-(and clysm (not clysm-native))
(deftest opaque-range-geometry
  ;; the rectangles of an OpaqueRange come from the text in the control; a
  ;; collapsed one is the caret, a hidden or disconnected one is empty
  (let ((browser (open-test-browser
                  "<body style='margin:0'><input id=i value='Hello world' style='font:16px monospace;width:300px'></body>")))
    (browser-js browser "var i = document.getElementById('i'), r = i.createValueRange(0, 5), c = i.createValueRange(3, 3), b = i.getBoundingClientRect()")
    (is-equal "1 true true true"
              (browser-js browser "var q = r.getBoundingClientRect(); [r.getClientRects().length, q.width > 20, q.left >= b.left && q.right <= b.right, q.top >= b.top && q.bottom <= b.bottom].join(' ')"))
    (is-equal "0 0 true"
              (browser-js browser "var k = c.getBoundingClientRect(); [c.getClientRects().length, k.width, k.height > 0].join(' ')"))
    (is-equal "0 0"
              (browser-js browser "i.style.display = 'none'; var z = r.getBoundingClientRect(); [z.width, z.height].join(' ')"))))

#-clysm
(deftest window-open-onload-is-that-of-the-document-of-the-url
  ;; as Chrome: the initial about:blank of a context opened to a URL fires
  ;; no load, and when the document of the URL has the same origin, the
  ;; onload that the opener set on the window is that document's
  (with-fake-sites (log '(("https://a.test/o.html" "text/html" "<p>opener</p>")
                          ("https://a.test/b.html" "text/html" "<title>b</title>")
                          ("https://b.test/c.html" "text/html" "<title>c</title>")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                :scripting t
                                                :embedder (clairn/browser:make-headless-embedder)))
          (clairn/script:*block-popups* nil))
      (clairn/browser:browser-navigate browser "https://a.test/o.html")
      (clairn/browser::browser-run-loop browser)
      (browser-js browser "var L = []; var w = window.open('b.html'); w.onload = () => L.push(w.document.title);
var v = window.open('https://b.test/c.html'); v.onload = () => L.push('c'); 'x'")
      (clairn/browser::browser-run-loop browser)
      (clairn/browser:browser-wait browser 200)
      (is-equal "b" (browser-js browser "L.join()"))
      (is (requests-for log "https://b.test/c.html")))))

#-clysm
(deftest popup-shares-the-event-loop-of-its-opener
  ;; HTML: a page that a script opened shares the event loop (and the
  ;; microtask queue) of its opener: a promise of the popup's realm that a
  ;; script of the opener uses settles at the opener's checkpoint.  Service
  ;; Workers: the popup is an auxiliary client
  (with-fake-sites (log '(("https://a.test/o.html" "text/html"
                           "<script>navigator.serviceWorker.register('sw.js')</script>")
                          ("https://a.test/sw.js" "text/javascript"
                           "self.addEventListener('install', e => skipWaiting());
self.addEventListener('activate', e => e.waitUntil(clients.claim()));
self.addEventListener('message', e => clients.matchAll({includeUncontrolled: true}).then(l => e.source.postMessage(l.map(c => c.frameType).sort().join())));")
                          ("https://a.test/b.html" "text/html" "<title>b</title>")))
    (let ((saved (list clairn/script/worker::*service-worker-registrations*
                       clairn/script/worker::*service-workers-loaded-from*)))
      (setf clairn/script/worker::*service-worker-registrations* '()
            clairn/script/worker::*service-workers-loaded-from* nil)
      (unwind-protect
           (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                       :scripting t
                                                       :embedder (clairn/browser:make-headless-embedder)))
                 (clairn/script:*block-popups* nil))
             (clairn/browser:browser-navigate browser "https://a.test/o.html")
             (clairn/browser::browser-run-loop browser)
             (browser-js browser "var L = []; var w = window.open('b.html'); 'x'")
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-wait browser 200)
             (is-equal "x" (browser-js browser "w.Promise.resolve('popup').then(v => L.push(v)); w.navigator.serviceWorker.getRegistration().then(r => { w.navigator.serviceWorker.onmessage = e => L.push(e.data); r.active.postMessage('x'); }); 'x'"))
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-wait browser 200)
             (is-equal "popup,auxiliary,top-level" (browser-js browser "L.join()")))
        (dolist (reg clairn/script/worker::*service-worker-registrations*)
          (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))
        (setf clairn/script/worker::*service-worker-registrations* (first saved)
              clairn/script/worker::*service-workers-loaded-from* (second saved))))))

#-clysm
(deftest popup-initial-about-blank-has-the-controller-of-its-opener
  ;; Service Workers: the initial about:blank of a popup of the origin of
  ;; its opener has the opener's controller (clients.matchAll() sees it
  ;; while the popup's document loads); as Chrome, the document of a URL
  ;; of that origin takes its place, with its client id
  (with-fake-sites (log '(("https://a.test/o.html" "text/html"
                           "<script>navigator.serviceWorker.register('sw.js')</script>")
                          ("https://a.test/sw.js" "text/javascript"
                           "self.addEventListener('install', e => skipWaiting());
self.addEventListener('activate', e => e.waitUntil(clients.claim()));
self.addEventListener('fetch', e => {
  if (e.request.url.endsWith('/p.html'))
    e.respondWith(clients.matchAll().then(l => { const c = l.find(c => c.url === 'about:blank'); return new Response(c ? c.id : 'none', {headers: {'content-type': 'text/html'}}); }));
});
self.addEventListener('message', e => clients.matchAll().then(l => e.source.postMessage(l.filter(c => c.url.endsWith('/p.html')).map(c => c.id).join())));")))
    (let ((saved (list clairn/script/worker::*service-worker-registrations*
                       clairn/script/worker::*service-workers-loaded-from*)))
      (setf clairn/script/worker::*service-worker-registrations* '()
            clairn/script/worker::*service-workers-loaded-from* nil)
      (unwind-protect
           (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                       :scripting t
                                                       :embedder (clairn/browser:make-headless-embedder)))
                 (clairn/script:*block-popups* nil))
             (clairn/browser:browser-navigate browser "https://a.test/o.html")
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-wait browser 200)
             (browser-js browser "var L = []; var w = window.open('p.html'); 'x'")
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-wait browser 200)
             (browser-js browser "navigator.serviceWorker.onmessage = e => L.push(e.data === w.document.body.textContent, w.document.body.textContent !== 'none'); navigator.serviceWorker.controller.postMessage('x'); 'x'")
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-wait browser 200)
             (is-equal "true,true" (browser-js browser "L.join()")))
        (dolist (reg clairn/script/worker::*service-worker-registrations*)
          (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))
        (setf clairn/script/worker::*service-worker-registrations* (first saved)
              clairn/script/worker::*service-workers-loaded-from* (second saved))))))

#-clysm
(deftest service-worker-navigates-no-frame-to-mixed-content
  ;; Service Workers: WindowClient.navigate() of a frame of an https: page
  ;; to an http: URL is Mixed Content and rejects with a TypeError; the
  ;; frame stays
  (with-fake-sites (log '(("https://a.test/o.html" "text/html"
                           "<script>navigator.serviceWorker.register('sw.js')</script>")
                          ("https://a.test/sw.js" "text/javascript"
                           "self.addEventListener('install', e => skipWaiting());
self.addEventListener('activate', e => e.waitUntil(clients.claim()));
self.addEventListener('message', e => clients.get(e.source.id).then(c => c.navigate(e.data)).then(() => 'resolved', x => x.name).then(v => e.source.postMessage(v)));")
                          ("https://a.test/f.html" "text/html" "<title>f</title>")
                          ("http://b.test/g.html" "text/html" "<title>g</title>")))
    (let ((saved (list clairn/script/worker::*service-worker-registrations*
                       clairn/script/worker::*service-workers-loaded-from*)))
      (setf clairn/script/worker::*service-worker-registrations* '()
            clairn/script/worker::*service-workers-loaded-from* nil)
      (unwind-protect
           (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                       :scripting t)))
             (clairn/browser:browser-navigate browser "https://a.test/o.html")
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-wait browser 200)
             (browser-js browser "var L = []; var f = document.createElement('iframe'); f.src = 'f.html'; document.body.append(f); 'x'")
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-wait browser 200)
             (browser-js browser "var s = f.contentWindow.navigator.serviceWorker; s.onmessage = e => L.push(e.data); s.controller.postMessage('http://b.test/g.html'); 'x'")
             (clairn/browser::browser-run-loop browser)
             (clairn/browser:browser-wait browser 300)
             (is-equal "TypeError f" (browser-js browser "L.join() + ' ' + f.contentDocument.title"))
             (is (not (requests-for log "http://b.test/g.html"))))
        (dolist (reg clairn/script/worker::*service-worker-registrations*)
          (clairn/script/worker::make-redundant (clairn/script/worker::registration-active reg)))
        (setf clairn/script/worker::*service-worker-registrations* (first saved)
              clairn/script/worker::*service-workers-loaded-from* (second saved))))))

#-(and clysm (not clysm-native))
(deftest going-back-to-a-frame-form-submission-posts-it-again
  ;; HTML: the entry of a document that a form posted keeps its request;
  ;; back or forward to it in a frame sends the POST again
  (with-fake-sites (log `(("https://a.test/p.html" "text/html" "<iframe id=f src=f.html></iframe>")
                          ("https://a.test/f.html" "text/html"
                           "<form method=post action=q.html><input name=n value=v></form>")
                          ("https://a.test/q.html" "text/html" "<p>q")
                          ("https://a.test/o.html" "text/html" "<p>o")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                :scripting t)))
      (clairn/browser:browser-navigate browser "https://a.test/p.html")
      (clairn/browser::browser-run-loop browser)
      (frame-js browser "f" "document.forms[0].submit(); 1")
      (clairn/browser::browser-run-loop browser)
      (is-equal "q" (frame-js browser "f" "document.body.textContent"))
      (browser-js browser "f.src = 'o.html'; 1")
      (clairn/browser::browser-run-loop browser)
      (is-equal "o" (frame-js browser "f" "document.body.textContent"))
      (clairn/browser:browser-back browser)
      (clairn/browser::browser-run-loop browser)
      (is-equal "q" (frame-js browser "f" "document.body.textContent"))
      (is-equal '("POST" "POST") (mapcar #'second (requests-for log "https://a.test/q.html"))))))

#-(and clysm (not clysm-native))
(deftest going-back-to-a-top-level-form-submission-posts-it-again
  ;; HTML: the entry of the document that a form posted keeps its request;
  ;; back or forward to it (not from the back/forward cache), and a reload,
  ;; send the POST again with the same body
  (with-fake-sites (log `(("https://a.test/p.html" "text/html"
                           "<form method=post action=q.html><input name=n value=v></form>")
                          ("https://a.test/q.html" "text/html" "<p>q")
                          ("https://a.test/o.html" "text/html" "<p>o")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                :scripting t))
          (clairn/browser/window::*page-cache-limit* 0))
      (clairn/browser:browser-navigate browser "https://a.test/p.html")
      (clairn/browser::browser-run-loop browser)
      (browser-js browser "document.forms[0].submit(); 1")
      (clairn/browser::browser-run-loop browser)
      (is-equal "q" (browser-js browser "document.body.textContent"))
      (clairn/browser:browser-navigate browser "https://a.test/o.html")
      (clairn/browser::browser-run-loop browser)
      (clairn/browser:browser-back browser)
      (clairn/browser::browser-run-loop browser)
      (is-equal "q" (browser-js browser "document.body.textContent"))
      (clairn/browser:browser-reload browser)
      (clairn/browser::browser-run-loop browser)
      (is-equal "q" (browser-js browser "document.body.textContent"))
      (let ((requests (requests-for log "https://a.test/q.html")))
        (is-equal '("POST" "POST" "POST") (mapcar #'second requests)))
      ;; (the entry before it is a GET)
      (clairn/browser:browser-back browser)
      (clairn/browser::browser-run-loop browser)
      (is-equal '("GET" "GET") (mapcar #'second (requests-for log "https://a.test/p.html"))))))

;;; ---- a server on this machine whose responses do not end (#+sbcl: its
;;; sockets and threads)

#+sbcl
(defun start-test-server (handler)
  "Listen on 127.0.0.1 (a free port); HANDLER gets the path, the octet
stream and the socket of each request (in a thread of its own) and writes
the response.
The port and a function that stops listening."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
    (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
    (sb-bsd-sockets:socket-listen socket 8)
    (sb-thread:make-thread
     (lambda ()
       (loop
         (let ((client (handler-case (sb-bsd-sockets:socket-accept socket) (error () (return)))))
           (sb-thread:make-thread
            (lambda ()
              (let ((stream (sb-bsd-sockets:socket-make-stream
                             client :input t :output t :element-type '(unsigned-byte 8)
                                    :buffering :full)))
                (handler-case
                    (let ((head (make-array 0 :element-type '(unsigned-byte 8)
                                              :adjustable t :fill-pointer 0)))
                      ;; (the request line and the headers)
                      (loop until (and (>= (length head) 4)
                                       (equalp (subseq head (- (length head) 4)) #(13 10 13 10)))
                            do (vector-push-extend (read-byte stream) head))
                      (let* ((line (map 'string #'code-char
                                        (subseq head 0 (position 13 head))))
                             (start (1+ (position #\Space line)))
                             (path (subseq line start (position #\Space line :start start))))
                        (funcall handler path stream client)))
                  (error () nil))
                (handler-case (sb-bsd-sockets:socket-close client) (error () nil))))
            :name "test server connection"))))
     :name "test server")
    (values (nth-value 1 (sb-bsd-sockets:socket-name socket))
            (lambda () (handler-case (sb-bsd-sockets:socket-close socket) (error () nil))))))

#+sbcl
(defun write-text (stream text)
  (write-sequence (clairn/util:string-to-utf8 text) stream)
  (finish-output stream))

#+sbcl
(deftest event-source-gets-the-events-of-a-stream-that-does-not-end
  ;; HTML server-sent events: each event is dispatched as its part of the
  ;; body arrives (#323), also one split between parts of the body;
  ;; close() ends the connection
  (let ((state (list :open t)))
    (multiple-value-bind (port stop)
        (start-test-server
         (lambda (path stream client)
           (cond
             ((string= path "/")
              (write-text stream (format nil "HTTP/1.1 200 OK~C~%Content-Type: text/html~C~%~C~%~A"
                                         #\Return #\Return #\Return
                                         "<script>var log = []; var es = new EventSource('/events');
es.onopen = () => log.push('open'); es.onmessage = e => log.push(e.data);
es.onerror = () => log.push('error');</script>")))
             (t
              (write-text stream (format nil "HTTP/1.1 200 OK~C~%Content-Type: text/event-stream~C~%~C~%"
                                         #\Return #\Return #\Return))
              (write-text stream (format nil "data: one~%~%data: t"))
              (sleep 0.2)
              (write-text stream (format nil "wo~%~%"))
              ;; (the client sends nothing more: the end of what it sends is
              ;; the end of the connection)
              (sb-thread:make-thread
               (lambda ()
                 (handler-case (sb-bsd-sockets:socket-receive client nil 1) (error () nil))
                 (setf (getf state :open) nil)))
              ;; (then only comments, until the client closes the connection)
              (handler-case
                  (loop repeat 100
                        while (getf state :open)
                        do (sleep 0.05)
                           (write-text stream (format nil ":~%")))
                (error () nil))))))
      (unwind-protect
           (with-fake-sites (log '())
             ;; (the real network, to the server above)
             (setf clairn/net:*http-transport* nil)
             (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800
                                                         :height 600 :scripting t)))
               (clairn/browser:browser-navigate browser (format nil "http://127.0.0.1:~D/" port))
               ;; (the response goes on: the events come before its end)
               (loop repeat 40 until (equal (browser-js browser "log.join()") "open,one,two")
                     do (clairn/browser:browser-wait browser 50) (sleep 0.05))
               (is-equal "open,one,two" (browser-js browser "log.join()"))
               (is (getf state :open))
               (browser-js browser "es.close(); 1")
               ;; (the connection ends with the part that arrives next)
               (loop repeat 40 while (getf state :open)
                     do (clairn/browser:browser-wait browser 50) (sleep 0.05))
               (is (null (getf state :open)))
               (is-equal "open,one,two" (browser-js browser "log.join()"))
               (is (null (car log)))))
        (funcall stop)))))

#-(and clysm (not clysm-native))
(deftest letter-spacing-is-drawn
  ;; the letters are drawn as far apart as the layout puts them
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0;font:20px/20px sans-serif'><div style='letter-spacing:60px'>ll</div>")))
    (flet ((dark-p (x0 x1)
             (loop for x from x0 below x1
                   thereis (loop for y from 2 below 18
                                 thereis (< (ldb (byte 8 8) (window-pixel browser x y)) 128)))))
      (is (dark-p 0 10))
      (is (not (dark-p 10 60)))
      (is (dark-p 60 80)))))

#-(and clysm (not clysm-native))
(deftest imported-sheets-count-for-restyling
  ;; the selectors of a sheet that @import brings are looked at too when
  ;; a class changes
  (let ((browser (open-test-browser
                  "<!doctype html><style>@import url('data:text/css,.on b{display:none}');</style><p id=p><b id=b>x</b></p>")))
    (is-equal "inline" (browser-js browser "getComputedStyle(b).display"))
    (is-equal "none" (browser-js browser "p.className = 'on'; getComputedStyle(b).display"))
    (is-equal "inline" (browser-js browser "p.className = ''; getComputedStyle(b).display"))))

#-(and clysm (not clysm-native))
(deftest back-to-a-fragment-moves-the-focus
  ;; going back to an entry with a fragment focuses its target (or
  ;; nothing), as following the link does
  (let ((browser (open-test-browser
                  "<!doctype html><a id=l href='#t'>go</a><p style='height:2000px'>x</p><h2 id=t tabindex=-1>t</h2><a id=m href='#u'>on</a><h2 id=u>u</h2>")))
    (browser-js browser "l.click(); 1")
    (clairn/browser::browser-run-loop browser)
    (browser-js browser "m.focus(); m.click(); m.focus(); 1")
    (clairn/browser::browser-run-loop browser)
    (is-equal "m" (browser-js browser "document.activeElement.id"))
    (clairn/browser:browser-back browser)
    (clairn/browser::browser-run-loop browser)
    (is-equal "t" (browser-js browser "document.activeElement.id"))))

#-(and clysm (not clysm-native))
(deftest press-in-an-open-details
  ;; the content of an open details is a box of the details itself: the
  ;; search for the text under the point goes down from box to box (it did
  ;; not end)
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0'><details open style='padding-bottom:60px'><summary>s</summary><div>some text</div></details>")))
    (clairn/browser:browser-event browser '(:mouse-down 20 110))
    (clairn/browser:browser-event browser '(:mouse-up 20 110))
    (is-equal "true" (browser-js browser "String(document.querySelector('details').open)"))))

#-(and clysm (not clysm-native))
(deftest defined-pseudo-class
  ;; :defined: not a custom element that no script defined yet
  (let ((browser (open-test-browser
                  "<!doctype html><style>x-a:not(:defined){display:none}</style><x-a id=a>a</x-a><p id=p is=x-p>p</p><i id=i>i</i>")))
    (is-equal "none false false true"
              (browser-js browser "[getComputedStyle(a).display, a.matches(':defined'), p.matches(':defined'), i.matches(':defined')].join(' ')"))
    (is-equal "inline true"
              (browser-js browser "customElements.define('x-a', class extends HTMLElement {}); [getComputedStyle(a).display, a.matches(':defined')].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest link-inserted-while-parsing-fires-load
  ;; a script that inserts a style sheet while the document is parsed and
  ;; listens to its load (as Vite's preloading does)
  (let ((browser (open-test-browser
                  "<!doctype html><script>var log = []; var l = document.createElement('link'); l.rel = 'stylesheet'; l.href = 'data:text/css,b{}'; document.head.appendChild(l); l.addEventListener('load', () => log.push('load'));</script><p>x</p>")))
    (is-equal "load" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest search-field-fires-search
  ;; as Chrome: a search event at Enter (after the submission) and when
  ;; Escape empties the field, not when it is empty
  (let ((browser (open-test-browser
                  "<!doctype html><form onsubmit='log.push(\"submit\"); return false'><input type=search id=q></form><script>var log = []; q.onsearch = e => log.push('search ' + q.value + e.bubbles); q.focus();</script>")))
    (clairn/browser:browser-event browser '(:text "a"))
    (clairn/browser:browser-event browser '(:key :return))
    (is-equal "submit,search atrue" (browser-js browser "log.join()"))
    (browser-js browser "log = []; 1")
    (clairn/browser:browser-event browser '(:key :escape))
    (clairn/browser:browser-event browser '(:key :escape))
    (is-equal "search true" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest removing-the-focused-element-blurs-it
  ;; as Chrome (#333): blur and focusout are fired before the element goes
  ;; (it is still in the document), also when what is around it is removed
  (let ((browser (open-test-browser
                  "<!doctype html><div id=d></div><script>var log; function run(remove) { d.innerHTML = '<p id=p><input id=i></p>'; log = []; const f = i; for (const t of ['blur', 'focusout']) f.addEventListener(t, e => log.push(t + e.target.isConnected + document.activeElement.tagName)); f.focus(); remove(f); return log.join() + ' ' + document.activeElement.tagName }</script>")))
    (dolist (remove '("f => f.remove()" "f => p.remove()" "f => d.textContent = ''"
                      "f => d.innerHTML = '<b></b>'" "f => p.replaceWith('x')"))
      (is-equal "blurtrueBODY,focusouttrueBODY BODY"
                (browser-js browser (format nil "run(~A)" remove))))))

#-(and clysm (not clysm-native))
(deftest a-key-scrolls-what-was-pressed-after-following-a-fragment
  ;; as Chrome (#344): the keys scroll the container of what the mouse
  ;; pressed last, though the link moved the focus to the fragment
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><body style='margin:0'><div id=d style='height:100px;overflow:auto'><a href='#t'>go</a><p style='height:500px'>p</p></div><p style='height:900px'>p</p><h2 id=t>t</h2><p style='height:3000px'>")))
    (clairn/browser:browser-event browser (list :mouse-down 8 (+ +view-top+ 8)))
    (clairn/browser:browser-event browser (list :mouse-up 8 (+ +view-top+ 8)))
    (clairn/browser::browser-run-loop browser)
    (let ((y (browser-js browser "String(scrollY)")))
      (is (not (equal y "0")))
      (clairn/browser:browser-event browser '(:key :page-down))
      (clairn/browser::browser-run-loop browser)
      (is-equal (format nil "~A true" y)
                (browser-js browser "scrollY + ' ' + (d.scrollTop > 0)")))))

#-(and clysm (not clysm-native))
(deftest a-click-on-a-fragment-link-scrolls-before-hashchange
  ;; as Chrome (#343): the frame after an input comes before the tasks
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><body style='margin:0'><a href='#t' style='display:block;height:30px'>go</a><p style='height:3000px'>p</p><h2 id=t>t</h2><p style='height:2000px'><script>var log = []; for (const t of ['popstate', 'hashchange', 'scroll']) addEventListener(t, () => log.push(t))</script>")))
    (clairn/browser:browser-event browser (list :mouse-down 8 (+ +view-top+ 8)))
    (clairn/browser:browser-event browser (list :mouse-up 8 (+ +view-top+ 8)))
    (clairn/browser::browser-run-loop browser)
    (is-equal "popstate,scroll,hashchange" (browser-js browser "log.join()"))))

#-(and clysm (not clysm-native))
(deftest a-style-sheet-that-fails-fires-error
  ;; HTML (#339): error, not load, at a <link> whose sheet, or one that it
  ;; imports, is not there
  (with-fake-sites (log `(("https://a.test/p.html" "text/html"
                           "<!doctype html><script>var log = []; const on = (e, l) => log.push(l.id + ':' + e.type)</script>
<link id=parsed rel=stylesheet href=none.css onload='on(event, this)' onerror='on(event, this)'>
<script>for (const [id, href] of [['none', 'none2.css'], ['import', 'i.css'], ['good', 'g.css']]) { const l = document.createElement('link'); l.id = id; l.rel = 'stylesheet'; l.href = href; l.onload = l.onerror = e => on(e, l); document.head.append(l) }</script>")
                          ("https://a.test/i.css" "text/css" "@import 'none3.css'; b {}")
                          ("https://a.test/g.css" "text/css" "b {}")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                :scripting t)))
      (clairn/browser:browser-navigate browser "https://a.test/p.html")
      (clairn/browser::browser-run-loop browser)
      (is-equal "good:load,import:error,none:error,parsed:error"
                (browser-js browser "log.sort().join()")))))

#-(and clysm (not clysm-native))
(deftest scroll-anchoring-moves-the-target-of-a-smooth-scroll
  ;; as Chrome (#342): when the page gets shorter above while the wheel
  ;; scrolls it, the scroll goes on to the same content (it stopped there)
  (let ((browser (open-test-browser
                  "<!doctype html><body style='margin:0'><div id=h style='height:100px'></div><p style='height:300px'>a</p><p style='height:300px'>b</p><p style='height:5000px'>c</p><script>onscroll = () => { if (scrollY > 200) h.style.height = '40px' }</script>")))
    (browser-js browser "scrollTo(0, 200)")
    (clairn/browser::browser-run-loop browser)
    (clairn/browser:browser-event browser '(:wheel 0 400))
    (clairn/browser::browser-run-loop browser)
    (is-equal "540" (browser-js browser "String(scrollY)"))))

#-(and clysm (not clysm-native))
(deftest background-svg-with-only-proportions
  ;; as Chrome (#341): an SVG file with a viewBox and no size is as large
  ;; as fits in the background area, not as large as its viewBox
  (flet ((pixels (attributes)
           (let ((browser (open-test-browser
                           (format nil "<!doctype html><body style='margin:0'><div style='width:60px;height:40px;background:url(\"data:image/svg+xml,<svg xmlns=%2522http://www.w3.org/2000/svg%2522 ~A><rect fill=%2522blue%2522 width=%25222%2522 height=%25222%2522/></svg>\")'>"
                                   attributes))))
             (loop for x in '(5 15 25 35 45)
                   collect (if (= (window-pixel browser x 5) #x0000ff) 1 0)))))
    (is-equal '(1 1 0 0 1) (pixels "viewBox=%25220 0 4 4%2522"))
    (is-equal '(1 0 1 0 1) (pixels "width=%252220%2522 viewBox=%25220 0 4 4%2522"))))

#-(and clysm (not clysm-native))
(deftest a-use-of-another-svg-file
  ;; #340: <use> draws an element of another file of the same origin, with
  ;; the resources and the style sheet of that file; the custom properties
  ;; come from the <use>, and percentages are of the viewBox around
  (with-fake-sites (log `(("https://a.test/p.html" "text/html"
                           "<!doctype html><body style='margin:0'><svg style='display:block;--b:blue' width=100 height=20 viewBox='0 0 100 20'><use href='s.svg#full' width=40 height=20 /><use href='s.svg#class' x=40 /><use href='https://b.test/s.svg#class' x=60 /></svg>")
                          ("https://a.test/s.svg" "image/svg+xml"
                           "<svg xmlns='http://www.w3.org/2000/svg' id='full' viewBox='0 0 400 200'><style>.g { fill: #008000 }</style><symbol id='half' viewBox='0 0 10 10' fill='#ff0000'><rect width='5' height='10'/><rect x='5' width='5' height='10' fill='var(--b, black)'/></symbol><defs><rect id='class' class='g' width='20' height='20'/></defs><use href='#half' x='-100'/></svg>")
                          ("https://b.test/s.svg" "image/svg+xml"
                           "<svg xmlns='http://www.w3.org/2000/svg'><rect id='class' width='20' height='20'/></svg>")))
    (let ((browser (clairn/browser:make-browser :view-top +view-top+ :width 800 :height 600
                                                :scripting t)))
      (clairn/browser:browser-navigate browser "https://a.test/p.html")
      (clairn/browser::browser-run-loop browser)
      (is-equal '(#xff0000 #x0000ff #xffffff #x008000 #xffffff)
                (mapcar (lambda (x) (window-pixel browser x 10)) '(5 15 30 50 70)))
      (is-equal 0 (length (requests-for log "https://b.test/s.svg"))))))
