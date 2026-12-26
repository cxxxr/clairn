;;;; Tests of laying out (and painting) only the parts of a page that changed
;;;; (CLAIRN/LAYOUT:RELAYOUT-PARTS): after each change, the boxes of every
;;;; element are where a whole layout puts them.  Laying out needs fonts:
;;;; SBCL and the native program only.

(defpackage :clairn-tests/browser/partial-layout
  (:use :cl :clairn/test)
  (:import-from :clairn/browser #:browser-document #:browser-page #:browser-settle
                               #:browser-show-document #:make-blank-document #:make-browser)
  (:import-from :clairn/browser/loader)
  (:import-from :clairn/browser/scripting)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout)
  (:import-from :clairn/layout/block)
  (:import-from :clairn/layout/box)
  (:import-from :clairn/layout/intrinsic)
  (:import-from :clairn/paint)
  (:import-from :clairn/paint/paint)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/script/element)
  (:import-from :clairn/script/interaction))

(in-package :clairn-tests/browser/partial-layout)

(defun partial-browser (sheet html)
  "A browser of 600x400 showing HTML (the body's inner HTML) styled by SHEET."
  (let ((browser (make-browser :width 600 :height 400))
        (document (make-blank-document)))
    (browser-show-document browser document :app-sheets (list sheet))
    (set-html browser (clairn/dom:document-body document) html)
    (browser-settle browser)
    browser))

(defun set-html (browser element html)
  (clairn/script:with-window ((clairn/browser:browser-window-of-page browser))
    (clairn/script/element::set-inner-html element html)))

(defun all-rects (document)
  (let ((rects '()))
    (clairn/dom:do-descendants (node document)
      (when (clairn/dom:element-p node)
        (push (multiple-value-list (clairn/layout:element-rect node)) rects)))
    (nreverse rects)))

(defun partial-count (browser)
  (getf (clairn/browser::page-data (browser-page browser)) :partial-layouts 0))

(defun laid-out-as-whole-p (browser)
  "True when the boxes of BROWSER's page are where a whole layout puts them."
  (let* ((page (browser-page browser))
         (document (browser-document browser))
         (partial (all-rects document)))
    (clairn/browser/scripting::note-layout-dirty page)
    (browser-settle browser)
    (let ((whole (all-rects document)))
      (or (equal partial whole)
          (progn (format t "~&; partial ~S~%; whole   ~S~%"
                         (find-if-not (lambda (r) (member r whole :test #'equal)) partial)
                         (find-if-not (lambda (r) (member r partial :test #'equal)) whole))
                 nil)))))

(defun nth-element (browser selector n)
  (nth n (clairn/css:query-selector-all (browser-document browser) selector)))

(defparameter *lines-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .lines { height: 200px; overflow: auto }
   .line { display: flex; white-space: pre; height: 20px }
   .wrap { width: 100px }")

(defun lines-html (n)
  (with-output-to-string (out)
    (write-string "<div class=lines>" out)
    (dotimes (i n)
      (format out "<div class=line><span class=n>~D</span><span class=t>line ~D</span></div>" i i))
    (write-string "</div><div class=wrap><p>a b c</p></div>" out)))

#-(and clysm (not clysm-native))
(deftest partial-layout-of-a-changed-line
  (let ((browser (partial-browser *lines-sheet* (lines-html 50))))
    (let ((before (partial-count browser)))
      (clairn/dom:set-text-content (nth-element browser ".t" 7) "a longer line of text")
      (browser-settle browser)
      (is (> (partial-count browser) before))
      (is (laid-out-as-whole-p browser)))))

#-(and clysm (not clysm-native))
(deftest partial-layout-falls-back-when-sizes-change
  (let ((browser (partial-browser *lines-sheet* (lines-html 10))))
    ;; the paragraph wraps to more lines: what follows moves
    (clairn/dom:set-text-content (nth-element browser "p" 0) "a b c d e f g h i j k l m n o p")
    (browser-settle browser)
    (is (laid-out-as-whole-p browser))
    ;; a new line in the list
    (let* ((document (browser-document browser))
           (line (clairn/dom:make-element document "div")))
      (clairn/dom:set-attribute line "class" "line")
      (clairn/dom:set-text-content line "new")
      (clairn/dom:append-child (nth-element browser ".lines" 0) line)
      (browser-settle browser)
      (is (laid-out-as-whole-p browser)))))

(defparameter *shrink-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .box { display: inline-block; border: 1px solid }
   .grid { display: grid; grid-template-columns: auto 1fr }
   .flex { display: flex } .flex > div { flex: none }")

#-(and clysm (not clysm-native))
(deftest partial-layout-follows-intrinsic-widths
  ;; containers whose widths are those of their content: a change of the
  ;; width of the content changes them
  (let ((browser (partial-browser *shrink-sheet*
                                  "<div class=box><div class=a>abc</div><div>de</div></div>
                                   <div class=grid><div><div class=b>xy</div></div><div>z</div></div>
                                   <div class=flex><div><div class=c>12</div></div><div>3</div></div>")))
    (dolist (selector '(".a" ".b" ".c"))
      (clairn/dom:set-text-content (nth-element browser selector 0) "a much longer text")
      (browser-settle browser)
      (is (laid-out-as-whole-p browser))
      (clairn/dom:set-text-content (nth-element browser selector 0) "x")
      (browser-settle browser)
      (is (laid-out-as-whole-p browser)))))

(defun random-html (random depth)
  "A random tree of blocks, flex and grid containers, inline-blocks and text."
  (with-output-to-string (out)
    (dotimes (i (1+ (funcall random 4)))
      (let ((kind (funcall random (if (plusp depth) 9 2))))
        (case kind
          (0 (format out "<span>w~D ~A</span>" i (make-string (funcall random 12) :initial-element #\x)))
          (1 (format out "<div>t~D</div>" i))
          (2 (format out "<div style=\"display:flex\">~A</div>" (random-html random (1- depth))))
          (3 (format out "<div style=\"display:grid;grid-template-columns:auto 1fr\">~A</div>"
                     (random-html random (1- depth))))
          (4 (format out "<div style=\"display:inline-block\">~A</div>" (random-html random (1- depth))))
          (6 (format out "<div style=\"position:absolute;top:~Dpx;left:~Dpx\">~A</div>"
                     (funcall random 50) (funcall random 50) (random-html random (1- depth))))
          (7 (format out "<div style=\"position:relative;padding:2px\">~A</div>"
                     (random-html random (1- depth))))
          (t (format out "<div style=\"margin:~Dpx 0\">~A</div>" (funcall random 10)
                     (random-html random (1- depth)))))))))

#-(and clysm (not clysm-native))
(deftest partial-layout-of-random-changes
  (let* ((seed 12345)
         (random (lambda (n)
                   (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648))
                   (mod (floor seed 65536) n))))
    (dotimes (round 8)
      (let ((browser (partial-browser "body { margin: 0; font: 16px/20px monospace } div { min-height: 4px }"
                                      (random-html random 4))))
        (dotimes (edit 12)
          (let* ((document (browser-document browser))
                 (elements (let ((list '()))
                             (clairn/dom:do-descendants (node (clairn/dom:document-body document))
                               (when (and (clairn/dom:element-p node)
                                          (not (eq node (clairn/dom:document-body document))))
                                 (push node list)))
                             list)))
            (when elements
              (let ((element (nth (funcall random (length elements)) elements)))
                (if (zerop (funcall random 3))
                    (set-html browser element (random-html random 1))
                    (clairn/dom:set-text-content
                     element (make-string (funcall random 30) :initial-element #\y))))
              (browser-settle browser)
              (is (laid-out-as-whole-p browser)))))))))

;;; ---- scroll layers (CLAIRN/PAINT:SCROLL-LAYER-BOX-P): scrolling a scroll
;;; container draws its content where it is scrolled, without painting

(defun draw-pixels (browser)
  (let ((canvas (clairn/platform:make-canvas 600 400)))
    (clairn/browser::browser-draw browser canvas)
    (copy-seq (clairn/platform:canvas-pixels canvas))))

(defun scroll-with-wheel (browser element dy)
  (multiple-value-bind (x y) (clairn/browser/window::element-center browser element)
    (clairn/browser::browser-event browser (list :mouse-move x y))
    (clairn/browser::browser-event browser (list :wheel 0 dy))
    (loop while (clairn/browser/window::browser-user-scrolls browser)
          repeat 200
          do (clairn/browser::browser-event browser '(:tick))
             (browser-settle browser)
             (sleep 0.01))))

(defun drawn-as-painted-p (browser)
  "True when what BROWSER draws is what it draws after painting again all
of the page (nothing left out as out of view: CLAIRN/PAINT::*INK-ROOM*)."
  (let ((drawn (draw-pixels browser)))
    (setf (clairn/browser/loader::page-paint-dirty (browser-page browser)) t)
    (browser-settle browser)
    (let ((clairn/paint/paint::*ink-room* 1d6)
          (clairn/browser/loader::*reuse-paint* nil))
      (clairn/browser::paint-page (browser-page browser)))
    (equalp drawn (draw-pixels browser))))

(defparameter *scroll-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .lines { height: 200px; overflow: auto }
   .line:nth-child(odd) { background: #c0e0ff }
   .lines.positioned .line { position: relative }")

#-(and clysm (not clysm-native))
(deftest scroll-layer-scrolls-without-painting
  (let* ((browser (partial-browser *scroll-sheet* (lines-html 40)))
         (lines (nth-element browser ".lines" 0))
         (page (browser-page browser)))
    (draw-pixels browser)
    (is (clairn/paint:scroll-layer-box-p (clairn/dom:element-box lines)))
    (let ((items (clairn/browser::page-display-list page)))
      (scroll-with-wheel browser lines 150)
      (is (plusp (nth-value 1 (clairn/layout:box-scroll-offset (clairn/dom:element-box lines)))))
      ;; (the same display list, drawn where the box is scrolled)
      (is (eq items (clairn/browser::page-display-list page))))
    (is (drawn-as-painted-p browser))))

#-(and clysm (not clysm-native))
(deftest scroll-container-with-layers-is-painted
  ;; positioned boxes inside: painted again when it scrolls
  (let* ((browser (partial-browser *scroll-sheet* (lines-html 40)))
         (lines (nth-element browser ".lines" 0)))
    (clairn/dom:set-attribute lines "class" "lines positioned")
    (browser-settle browser)
    (draw-pixels browser)
    (is (not (clairn/paint:scroll-layer-box-p (clairn/dom:element-box lines))))
    (scroll-with-wheel browser lines 150)
    (is (plusp (nth-value 1 (clairn/layout:box-scroll-offset (clairn/dom:element-box lines)))))
    (is (drawn-as-painted-p browser))))

(defparameter *app-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .app { display: grid; grid-template-rows: 30px 1fr auto; height: 300px }
   .bar { display: flex; gap: 4px } .bar > span { flex: none }
   .grow { display: flex } .grow > div { flex: 1 }")

#-(and clysm (not clysm-native))
(deftest partial-layout-of-flex-and-grid-items
  ;; a status bar in a grid, the items of a flex row: laid out alone when
  ;; they take the same room, as a whole when they do not
  (let ((browser (partial-browser *app-sheet*
                                  "<div class=app><div class=bar><span>a</span><span class=s>b</span></div>
                                   <div class=grow><div class=g>x</div><div>y</div></div>
                                   <footer>Ln 1, Col 1</footer></div>")))
    (let ((before (partial-count browser)))
      (clairn/dom:set-text-content (nth-element browser "footer" 0) "Ln 1, Col 2")
      (browser-settle browser)
      (is (> (partial-count browser) before))
      (is (laid-out-as-whole-p browser)))
    (let ((before (partial-count browser)))
      (clairn/dom:set-text-content (nth-element browser ".g" 0) "z")
      (browser-settle browser)
      (is (> (partial-count browser) before))
      (is (laid-out-as-whole-p browser)))
    ;; wider or taller: the items around move
    (clairn/dom:set-text-content (nth-element browser ".s" 0) "a longer span")
    (browser-settle browser)
    (is (laid-out-as-whole-p browser))
    (set-html browser (nth-element browser "footer" 0) "two<br>lines")
    (browser-settle browser)
    (is (laid-out-as-whole-p browser))
    (clairn/dom:set-text-content (nth-element browser ".g" 0) "a text that wraps in its half of the row, which is narrow enough")
    (browser-settle browser)
    (is (laid-out-as-whole-p browser))))

#-(and clysm (not clysm-native))
(deftest scroll-layer-is-painted-again-far-away
  ;; what is far out of view is not painted: scrolled that far, it is
  (let* ((browser (partial-browser *scroll-sheet* (lines-html 400)))
         (lines (nth-element browser ".lines" 0))
         (page (browser-page browser)))
    (draw-pixels browser)
    (let ((items (clairn/browser::page-display-list page)))
      (is (< (length items) 600))       ; (not all of the 800 texts)
      (dotimes (i 5) (scroll-with-wheel browser lines 1000))
      (is (> (nth-value 1 (clairn/layout:box-scroll-offset (clairn/dom:element-box lines))) 3000))
      (is (not (eq items (clairn/browser::page-display-list page)))))
    (is (drawn-as-painted-p browser))
    ;; a line changed there
    (clairn/dom:set-text-content (nth-element browser ".t" 200) "changed")
    (browser-settle browser)
    (is (drawn-as-painted-p browser))))

(defparameter *tree-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   nav { height: 200px; overflow: auto } .item { padding: 2px 0 2px 8px }
   .margins .item { margin: 2px 0 }")

(defun tree-html (n)
  (with-output-to-string (out)
    (write-string "<nav>" out)
    (dotimes (i n)
      (format out "<div class=folder><div class=name>folder ~D</div><div class=items></div></div>" i))
    (write-string "</nav><p>after the tree</p>" out)
    (dotimes (i n)
      (format out "<div class=folder><div class=name>page folder ~D</div><div class=items></div></div>" i))))

#-(and clysm (not clysm-native))
(deftest partial-layout-of-a-taller-part
  ;; a folder opened: what follows it moves, the blocks around it grow
  (let ((browser (partial-browser *tree-sheet* (tree-html 30))))
    (flet ((page-height ()
             (clairn/layout:box-scroll-height (clairn/browser:page-boxes (browser-page browser)))))
      (dolist (n '(3 40))               ; in the scroll container; in the page
        (let ((before (partial-count browser))
              (items (nth-element browser ".items" n)))
          (set-html browser items "<div class=item>a</div><div class=item>b</div>")
          (browser-settle browser)
          (is (> (partial-count browser) before))
          (is (laid-out-as-whole-p browser))
          (set-html browser items "")
          (browser-settle browser)
          (is (laid-out-as-whole-p browser))))
      ;; (the page can be scrolled farther)
      (let ((height (page-height)))
        (set-html browser (nth-element browser ".items" 50) "<div class=item>c</div>")
        (browser-settle browser)
        (is (= (round (+ height 24)) (round (page-height)))))
      ;; (margins that collapse through the folder: laid out otherwise)
      (clairn/dom:set-attribute (clairn/dom:document-body (browser-document browser)) "class" "margins")
      (browser-settle browser)
      (set-html browser (nth-element browser ".items" 45) "<div class=item>d</div>")
      (browser-settle browser)
      (is (laid-out-as-whole-p browser)))))

(defparameter *grid-tree-sheet*
  "html, body { height: 100%; margin: 0; font: 16px/20px monospace }
   .editor { display: grid; grid-template-columns: 200px 1fr; grid-template-rows: 1fr 24px; height: 100% }
   nav { overflow: auto } .item { padding-left: 8px }")

#-(and clysm (not clysm-native))
(deftest partial-layout-in-a-grid-item
  ;; the tree of an editor in a grid: its container is laid out again in
  ;; place, the other items keep their layouts
  (let ((browser (partial-browser *grid-tree-sheet*
                                  (concatenate 'string "<div class=editor>" (tree-html 30)
                                               "<main>text</main><footer>status</footer></div>"))))
    (dolist (n '(2 28))
      (let ((before (partial-count browser))
            (items (nth-element browser ".items" n)))
        (set-html browser items "<div class=item>a</div><div class=item>b</div>")
        (browser-settle browser)
        (is (> (partial-count browser) before))
        (is (laid-out-as-whole-p browser))
        (set-html browser items "")
        (browser-settle browser)
        (is (laid-out-as-whole-p browser))))))

(defparameter *overlay-sheet*
  "html, body { height: 100%; margin: 0; font: 16px/20px monospace }
   .app { display: grid; grid-template-rows: 1fr 24px; height: 100% }
   .back { position: fixed; inset: 0; display: flex; justify-content: center; align-items: flex-start }
   .box { width: 300px; max-height: 200px; display: flex; flex-direction: column; margin-top: 40px }
   .list { overflow: auto } .pop { position: absolute; top: 4px; right: 4px }")

#-(and clysm (not clysm-native))
(deftest partial-layout-of-overlays
  ;; a palette that comes, changes and goes; a popup in it
  (let* ((browser (partial-browser *overlay-sheet*
                                   "<div class=app><main>text</main><footer>status</footer></div>"))
         (app (nth-element browser ".app" 0))
         (document (browser-document browser)))
    (flet ((partial-p (thunk)
             (let ((before (partial-count browser)))
               (funcall thunk)
               (browser-settle browser)
               (> (partial-count browser) before))))
      (let ((back (clairn/dom:make-element document "div")))
        (clairn/dom:set-attribute back "class" "back")
        (set-html browser back "<div class=box><input><ul class=list><li>a<li>b</ul><span class=pop>x</span></div>")
        (is (partial-p (lambda () (clairn/dom:append-child app back))))
        (is (laid-out-as-whole-p browser))
        (is (partial-p (lambda () (set-html browser (nth-element browser ".list" 0)
                                            "<li>one<li>two<li>three<li>four<li>five"))))
        (is (laid-out-as-whole-p browser))
        (is (partial-p (lambda () (clairn/dom:set-text-content (nth-element browser ".pop" 0) "a longer one"))))
        (is (laid-out-as-whole-p browser))
        (is (partial-p (lambda () (clairn/dom:remove-child app back))))
        (is (laid-out-as-whole-p browser))
        (is (null (clairn/css:query-selector-all document ".back")))))))

#-(and clysm (not clysm-native))
(deftest partial-layout-of-positioned-children-and-a-changed-sibling
  ;; an absolutely positioned child that comes (or goes) with the style
  ;; of its sibling changed at the same time: the sibling is laid out
  ;; again too (it kept its old box, #309)
  (let* ((browser (partial-browser
                   ".r { position: relative; height: 300px } .b { position: absolute; top: 10px; height: 100px }"
                   "<div class=r><div class=b id=a style=\"left: 10px; width: 400px\"></div></div>"))
         (document (browser-document browser))
         (r (nth-element browser ".r" 0))
         (a (nth-element browser "#a" 0))
         (b (clairn/dom:make-element document "div")))
    (clairn/dom:set-attribute b "class" "b")
    (clairn/dom:set-attribute b "style" "left: 450px; width: 100px")
    (clairn/dom:set-attribute a "style" "left: 10px; width: 150px")
    (clairn/dom:append-child r b)
    (browser-settle browser)
    (is-equal 150 (round (third (multiple-value-list (clairn/layout:element-rect a)))))
    (is (laid-out-as-whole-p browser))
    (clairn/dom:remove-child r b)
    (clairn/dom:set-attribute a "style" "left: 10px; width: 400px")
    (browser-settle browser)
    (is-equal 400 (round (third (multiple-value-list (clairn/layout:element-rect a)))))
    (is (laid-out-as-whole-p browser))))

#-(and clysm (not clysm-native))
(deftest unchanged-lines-paint-what-they-painted
  (let* ((browser (partial-browser *scroll-sheet* (lines-html 40)))
         (page (browser-page browser)))
    (draw-pixels browser)
    (let ((before (clairn/browser::page-display-list page)))
      (clairn/dom:set-text-content (nth-element browser ".t" 3) "changed")
      (browser-settle browser)
      (draw-pixels browser)
      (let ((after (clairn/browser::page-display-list page)))
        ;; (the items of the other lines are those painted before)
        (is (> (count-if (lambda (item) (find item before)) after)
               (* 0.9 (length after)))))
      (is (drawn-as-painted-p browser))
      ;; (the new box of the line is hit)
      (let ((element (nth-element browser ".t" 3)))
        (multiple-value-bind (x y) (clairn/browser/window::element-center browser element)
          (let ((hit (clairn/layout:hit-test (clairn/browser::page-boxes page) x y)))
            (is (loop for n = hit then (clairn/dom:node-parent n)
                      while n thereis (eq n element))))))
      ;; a line in the middle taller: those after it move
      (set-html browser (nth-element browser ".t" 5) "two<br>lines")
      (browser-settle browser)
      (is (drawn-as-painted-p browser)))))

#-(and clysm (not clysm-native))
(deftest focus-ring-is-only-painted
  ;; the first key shows the focus ring of what a script focused (as
  ;; Chrome): an outline, only painted
  (let* ((browser (partial-browser *lines-sheet*
                                   (concatenate 'string "<div class=box tabindex=0>"
                                                (lines-html 30) "</div>")))
         (page (browser-page browser))
         (box (nth-element browser ".box" 0)))
    ;; (focused by a click: no ring until a key)
    (multiple-value-bind (x y) (clairn/browser/window::element-center browser box)
      (clairn/browser:browser-event browser (list :mouse-down x y 1))
      (clairn/browser:browser-event browser (list :mouse-up x y 1)))
    (browser-settle browser)
    (is (eq box (clairn/script:focused-element (clairn/browser:browser-window-of-page browser))))
    (draw-pixels browser)
    (let ((restyles (getf (clairn/browser::page-data page) :paint-only-restyles 0))
          (boxes (clairn/browser::page-boxes page)))
      (clairn/browser:browser-event browser (list :key :x))
      (browser-settle browser)
      (is (> (getf (clairn/browser::page-data page) :paint-only-restyles 0) restyles))
      (is (eq boxes (clairn/browser::page-boxes page)))
      (is (drawn-as-painted-p browser))
      (is (laid-out-as-whole-p browser))))
  ;; the ring and a change of the document, in one frame: the change is
  ;; laid out alone
  (let* ((browser (partial-browser *lines-sheet*
                                   (concatenate 'string "<div class=box tabindex=0>"
                                                (lines-html 30) "</div>")))
         (box (nth-element browser ".box" 0)))
    (multiple-value-bind (x y) (clairn/browser/window::element-center browser box)
      (clairn/browser:browser-event browser (list :mouse-down x y 1))
      (clairn/browser:browser-event browser (list :mouse-up x y 1)))
    (browser-settle browser)
    (let ((before (partial-count browser))
          (line (clairn/dom:element-box (nth-element browser ".line" 20))))
      ;; (as a listener of the key changes the document)
      (let ((window (clairn/browser:browser-window-of-page browser)))
        (clairn/script:with-window (window)
          (clairn/script/interaction::keyboard-input window)))
      (clairn/dom:set-text-content (nth-element browser ".t" 3) "changed")
      (browser-settle browser)
      (is (> (partial-count browser) before))
      ;; (the other lines are not laid out again)
      (is (eq line (clairn/dom:element-box (nth-element browser ".line" 20))))
      (is (drawn-as-painted-p browser))
      (is (laid-out-as-whole-p browser)))))

(defparameter *editor-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .editor { display: grid; grid-template-columns: 100px 1fr; grid-template-rows: 300px 24px; height: 324px }
   .main { display: flex; flex-direction: column; min-height: 0 }
   .lines { flex: 1; overflow: auto }
   .line { display: flex; white-space: pre; height: 20px }
   .status { grid-column: 1 / 3 }")

#-(and clysm (not clysm-native))
(deftest grid-item-whose-width-changes-lays-out-its-grid-only
  ;; the text of a status bar (an item of the grid) gets longer: the grid
  ;; is laid out again, its other items are kept
  (let* ((browser (partial-browser *editor-sheet*
                                   (concatenate 'string "<div class=editor><nav>tree</nav><div class=main>"
                                                (lines-html 40)
                                                "</div><footer class=status>Ln 1, Col 9</footer></div>")))
         (line (clairn/dom:element-box (nth-element browser ".line" 20)))
         (before (partial-count browser)))
    (clairn/dom:set-text-content (nth-element browser ".status" 0) "Ln 1, Col 10 and more")
    (browser-settle browser)
    (is (> (partial-count browser) before))
    (is (eq line (clairn/dom:element-box (nth-element browser ".line" 20))))
    (is (drawn-as-painted-p browser))
    (is (laid-out-as-whole-p browser))))

;;; the value of a textarea keeps its line breaks however often its box is
;;; laid out: its text box was given the value, then held the text after
;;; white-space processing (the line breaks out), and a second layout of
;;; the same box made one line of that.  A flex item whose height comes
;;; from its content is laid out twice (measured, then at its size), as
;;; the textarea in the columns and rows of clysm's ui.

(defparameter *textarea-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .column { display: flex; flex-direction: column; height: 300px }
   .column > div { display: flex; flex: 1; min-height: 0 }
   .column > div > div { display: flex; flex-direction: column; flex: 1; min-width: 0 }
   textarea { height: 100%; min-width: 0; min-height: 0 }")

(defun textarea-browser (&optional (sheet *textarea-sheet*))
  "A browser showing a textarea in nested flex containers, whose value,
set as a script sets it, has three lines; and the textarea."
  (let* ((browser (partial-browser sheet "<div class=column><div><div></div></div></div>"))
         (document (browser-document browser))
         (textarea (clairn/dom:make-element document "textarea")))
    (clairn/script:set-dom-property (clairn/browser:browser-window-of-page browser) textarea
                                    "value" (format nil "one~%two~%three"))
    (clairn/dom:append-child (nth-element browser ".column > div > div" 0) textarea)
    (browser-settle browser)
    (values browser textarea)))

(defun textarea-line-count (textarea)
  (length (clairn/layout/box::box-lines (clairn/dom:element-box textarea))))

#-(and clysm (not clysm-native))
(deftest textarea-keeps-its-line-breaks-in-a-flex-column
  (multiple-value-bind (browser textarea) (textarea-browser)
    (declare (ignore browser))
    (is-equal 3 (textarea-line-count textarea))))

#-(and clysm (not clysm-native))
(deftest textarea-keeps-its-line-breaks-when-the-sheets-change
  ;; first the textarea fills the column (laid out once); the new sheets
  ;; (another theme) give it the height of the column: it is measured
  (let ((fill (concatenate 'string *textarea-sheet* " textarea { height: auto; flex: 1 }")))
    (multiple-value-bind (browser textarea) (textarea-browser fill)
      (is-equal 3 (textarea-line-count textarea))
      (clairn/browser:browser-set-app-sheets
       browser (list (concatenate 'string *textarea-sheet* " body { color: #333 }")))
      (browser-settle browser)
      (is-equal 3 (textarea-line-count textarea)))))

#-(and clysm (not clysm-native))
(deftest textarea-keeps-its-line-breaks-when-an-overlay-goes
  ;; a dialog over the page comes and goes, and a heading comes before the
  ;; textarea and changes: what changed is laid out again
  (multiple-value-bind (browser textarea) (textarea-browser)
    (let* ((document (browser-document browser))
           (dialog (clairn/dom:make-element document "div"))
           (column (nth-element browser ".column > div > div" 0))
           (heading (clairn/dom:make-element document "div")))
      (clairn/dom:set-attribute dialog "style" "position: fixed; top: 10px; left: 10px; width: 100px")
      (clairn/dom:set-text-content dialog "dialog")
      (clairn/dom:append-child (clairn/dom:document-body document) dialog)
      (browser-settle browser)
      (is-equal 3 (textarea-line-count textarea))
      (clairn/dom:remove-node dialog)
      (browser-settle browser)
      (is-equal 3 (textarea-line-count textarea))
      (clairn/dom:set-text-content heading "heading")
      (clairn/dom:insert-before column heading textarea)
      (browser-settle browser)
      (is-equal 3 (textarea-line-count textarea))
      (clairn/dom:set-text-content heading "a longer heading")
      (browser-settle browser)
      (is-equal 3 (textarea-line-count textarea))
      (is (laid-out-as-whole-p browser)))))

;;; the min-content and max-content widths of a container of many lines
;;; follow the change of one line without counting the others again; the
;;; lines of an editor's body are not laid out again when one of them
;;; changes (the box of the body lays its lines out as an item of a grid
;;; and a flex container, whose sizes ask for its widths)

(defparameter *shrink-lines-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .box { display: inline-block; border: 1px solid }
   .line { display: flex; white-space: pre; height: 20px }")

#-(and clysm (not clysm-native))
(deftest intrinsic-widths-follow-one-changed-line
  (let ((browser (partial-browser *shrink-lines-sheet*
                                  (concatenate 'string "<div class=box>" (lines-html 30) "</div>"))))
    ;; longer than every other line, then shorter again, then a line that
    ;; stays shorter than the longest
    (dolist (change '((7 "a much longer line of text") (7 "x") (3 "line 3!") (12 "")))
      (clairn/dom:set-text-content (nth-element browser ".t" (first change)) (second change))
      (browser-settle browser)
      (is (laid-out-as-whole-p browser)))))

#-(and clysm (not clysm-native))
(deftest one-changed-line-of-an-editor-keeps-the-others
  (let ((browser (partial-browser *editor-sheet*
                                  (concatenate 'string "<div class=editor><nav>tree</nav><div class=main>"
                                               (lines-html 40)
                                               "</div><footer class=status>Ln 1</footer></div>"))))
    ;; (the longest line, which the changes do not reach)
    (clairn/dom:set-text-content (nth-element browser ".t" 0) "the longest line of all of them")
    (browser-settle browser)
    (dolist (text '("line 7 and more" "line" "line 7 and some more"))
      (let ((line (clairn/dom:element-box (nth-element browser ".line" 20)))
            (before (partial-count browser)))
        (clairn/dom:set-text-content (nth-element browser ".t" 7) text)
        (browser-settle browser)
        (is (> (partial-count browser) before))
        (is (eq line (clairn/dom:element-box (nth-element browser ".line" 20))))
        (let* ((lines (clairn/dom:element-box (nth-element browser ".lines" 0)))
               (min (clairn/layout/box::box-min-content lines))
               (max (clairn/layout/box::box-max-content lines)))
          (is (laid-out-as-whole-p browser))
          ;; (the widths of the new box, counted from all of its lines)
          (let ((lines (clairn/dom:element-box (nth-element browser ".lines" 0))))
            (when min
              (is (= min (clairn/layout/intrinsic::min-content-width lines)))
              (is (= max (clairn/layout/intrinsic::max-content-width lines))))))))))

;;; a folder opened in a tree that scrolls, an item of a grid whose rows do
;;; not depend on it: only what follows the folder moves, the grid and its
;;; other items stay (a layout at the height its grid gave it is not a
;;; measure of its content)

(defparameter *scrolling-tree-sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .editor { display: grid; grid-template-columns: 100px 1fr;
             grid-template-rows: 1fr 20px; height: 300px }
   .tree { overflow: auto; grid-row: 1; grid-column: 1 }
   .main { grid-row: 1; grid-column: 2; display: flex; flex-direction: column; min-height: 0 }
   .status { grid-row: 2; grid-column: 1 / 3 }
   .hidden { display: none }")

#-(and clysm (not clysm-native))
(deftest folder-opened-in-a-scrolling-grid-item-keeps-the-grid
  (let ((browser (partial-browser *scrolling-tree-sheet*
                                  (concatenate 'string "<div class=editor><div class=tree>"
                                               "<ul class=folder><li>a<ul class=hidden><li>b<li>c</ul></ul>"
                                               (lines-html 30)
                                               "</div><div class=main>main</div><div class=status>status</div></div>"))))
    (dotimes (i 2)
      (let ((main (clairn/dom:element-box (nth-element browser ".main" 0)))
            (line (clairn/dom:element-box (nth-element browser ".line" 20)))
            (before (partial-count browser)))
        (clairn/dom:set-attribute (nth-element browser "ul ul" 0) "class" (if (zerop i) "" "hidden"))
        (browser-settle browser)
        (is (> (partial-count browser) before))
        (is (eq main (clairn/dom:element-box (nth-element browser ".main" 0))))
        (is (eq line (clairn/dom:element-box (nth-element browser ".line" 20))))
        ;; (the height of the tree stays that which its grid gave it: the
        ;; next change ends there)
        (is (eq :fixed (clairn/layout/block::height-sizing
                        (clairn/dom:element-box (nth-element browser ".tree" 0)))))
        (is (laid-out-as-whole-p browser))))))

#-(and clysm (not clysm-native))
(deftest inline-boxes-keep-their-rects-in-shrink-to-fit
  ;; the intrinsic widths of a part laid out again are measured after it was
  ;; laid out (the float or flex item around it uses them): that must not
  ;; take the fragments of its inline boxes and texts away (the link had no
  ;; rectangle for getBoundingClientRect after :active changed its color)
  (dolist (around '("float: right" "display: flex" "display: inline-block" "position: absolute"))
    (let* ((browser (partial-browser
                     (format nil "body { margin: 0; font: 16px/20px monospace } .around { ~A }" around)
                     "<div class=\"around\"><p>see <a>About</a> it</p></div>"))
           (link (nth-element browser "a" 0))
           (before (partial-count browser))
           (rect (multiple-value-list (clairn/layout:element-rect link))))
      (is (plusp (third rect)))
      (clairn/dom:set-attribute link "style" "color: red")
      (browser-settle browser)
      ;; (what an inline-block holds is laid out with the whole page)
      (unless (string= around "display: inline-block")
        (is (> (partial-count browser) before)))
      (is-equal rect (multiple-value-list (clairn/layout:element-rect link)))
      (is (every #'clairn/layout/box:box-fragments
                 (clairn/layout/box:box-children (clairn/dom:element-box link))))
      (is (laid-out-as-whole-p browser)))))

(deftest svg-attribute-change-paints-again
  ;; an attribute of an element of an inline <svg> (font-size, d, fill...)
  ;; says what its picture is: the <svg> is painted again even when no
  ;; style or box changed
  (let* ((browser (partial-browser "body { margin: 0 }"
                                   "<svg width=\"200\" height=\"100\"><text x=\"0\" y=\"40\" font-size=\"30px\">Hello</text></svg>"))
         (text (nth-element browser "text" 0))
         (page (browser-page browser)))
    (draw-pixels browser)
    (let ((items (clairn/browser::page-display-list page)))
      (clairn/dom:set-attribute text "font-size" "60px")
      (is (clairn/browser/loader::page-paint-dirty page))
      (browser-settle browser)
      (draw-pixels browser)
      (is (not (eq items (clairn/browser::page-display-list page)))))))
