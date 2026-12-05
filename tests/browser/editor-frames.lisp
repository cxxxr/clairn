;;;; Tests of the frames of an editor-like page (a long list in an overflow
;;;; box, a menu that opens over it, hover and focus): what a change
;;;; restyles and lays out is a part of the page, and the results are those
;;;; of styling, laying out and finding again all of the page.  Laying out
;;;; needs fonts: SBCL and the native program only.

(defpackage :clairn-tests/browser/editor-frames
  (:use :cl :clairn/test)
  (:import-from :clairn/browser #:browser-document #:browser-page #:browser-settle
                               #:browser-show-document #:make-blank-document #:make-browser)
  (:import-from :clairn/browser/loader)
  (:import-from :clairn/browser/scripting)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/css)
  (:import-from :clairn/css/style)
  (:import-from :clairn/dom)
  (:import-from :clairn/html)
  (:import-from :clairn/layout)
  (:import-from :clairn/layout/block)
  (:import-from :clairn/layout/tree)
  (:import-from :clairn/paint)
  (:import-from :clairn/paint/paint)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/script/element)
  (:import-from :clairn/script/host)
  (:import-from :clairn/script/range)
  (:import-from :clairn/util))

(in-package :clairn-tests/browser/editor-frames)

(defun editor-browser (sheet html)
  "A browser of 600x400 showing HTML (the body's inner HTML) styled by SHEET."
  (let ((browser (make-browser :width 600 :height 400))
        (document (make-blank-document)))
    (browser-show-document browser document :app-sheets (list sheet))
    (clairn/script:with-window ((clairn/browser:browser-window-of-page browser))
      (clairn/script/element::set-inner-html (clairn/dom:document-body document) html))
    (browser-settle browser)
    browser))

(defun editor-window (browser)
  (clairn/browser:browser-window-of-page browser))

(defun first-match (browser selector)
  (first (clairn/css:query-selector-all (browser-document browser) selector)))

(defun page-snapshot (browser)
  "The style and the rectangle of every element of BROWSER's page."
  (let ((list '()))
    (clairn/dom:do-descendants (node (browser-document browser))
      (when (clairn/dom:element-p node)
        (let ((style (clairn/dom:element-style node)))
          (push (list (and style (copy-seq style))
                      (multiple-value-list (clairn/layout:element-rect node)))
                list))))
    (nreverse list)))

(defun same-as-whole-p (browser)
  "True when the styles and boxes of BROWSER's page are those of styling
and laying out all of it again."
  (let ((page (browser-page browser))
        (now (page-snapshot browser)))
    (setf (clairn/browser/loader::page-style-dirty page) t)
    (clairn/browser/scripting::note-layout-dirty page)
    (browser-settle browser)
    (equalp now (page-snapshot browser))))

(defmacro counting-styles (&body body)
  "The number of element styles computed while BODY runs."
  `(let ((before clairn/css/style:*computed-styles*))
     ,@body
     (- clairn/css/style:*computed-styles* before)))

(defparameter *editor-sheet*
  "body { margin: 0; font: 14px/18px monospace }
   .side { height: 200px; overflow: auto }
   .item { padding: 0 4px }
   .item:hover { background: rgb(200, 220, 255) }
   :is(.side, .other):focus-visible .item { color: rgb(255, 0, 0) }
   input:focus { outline: 2px solid rgb(0, 0, 255) }
   .menu { position: absolute; top: 20px; left: 20px; width: 300px }
   .commands { list-style: none; margin: 0; padding: 0; height: 120px; overflow: auto }")

(defun editor-html (n)
  (with-output-to-string (out)
    (write-string "<input class=field><div class=side>" out)
    (dotimes (i n)
      (format out "<div class=item>item ~D</div>" i))
    (write-string "</div><ol class=numbers start=5><li>a<li value=20>b<li>c</ol>" out)
    (write-string "<ol class=down reversed><li>a<li>b<li>c</ol>" out)))

#-(and clysm (not clysm-native))
(deftest editor-hover-restyles-the-items-only
  (let* ((browser (editor-browser *editor-sheet* (editor-html 300)))
         (a (nth 3 (clairn/dom:child-elements (first-match browser ".side"))))
         (b (nth 4 (clairn/dom:child-elements (first-match browser ".side")))))
    (dolist (item (list a b a))
      (multiple-value-bind (x y) (clairn/browser/window::element-center browser item)
        (let ((count (counting-styles
                       (clairn/browser::browser-event browser (list :mouse-move x y))
                       (browser-settle browser))))
          ;; (the items left and entered, and the elements above them)
          (is (< count 20))
          (is (same-as-whole-p browser)))))))

#-(and clysm (not clysm-native))
(deftest editor-focus-restyles-the-field-only
  (let* ((browser (editor-browser *editor-sheet* (editor-html 300)))
         (field (first-match browser ".field")))
    (let ((count (counting-styles
                   (clairn/script:dom-call (editor-window browser) field "focus")
                   (browser-settle browser))))
      (is (< count 20))
      (is (same-as-whole-p browser)))))

#-(and clysm (not clysm-native))
(deftest editor-list-ordinals
  (let ((browser (editor-browser *editor-sheet* (editor-html 3))))
    (flet ((ordinals (selector)
             (mapcar #'clairn/layout/tree::list-item-ordinal
                     (clairn/dom:child-elements (first-match browser selector)))))
      (is-equal '(5 20 21) (ordinals ".numbers"))
      (is-equal '(3 2 1) (ordinals ".down"))
      ;; (the same numbers with the table of a layout)
      (let ((clairn/layout/tree::*list-ordinals* (make-hash-table :test 'eq)))
        (is-equal '(5 20 21) (ordinals ".numbers"))
        (is-equal '(3 2 1) (ordinals ".down"))))))

(defun menu-html (n)
  (with-output-to-string (out)
    (format out "<div class=menu><ul class=commands>")
    (dotimes (i n)
      (format out "<li class=command>command ~D</li>" i))
    (format out "</ul></div>")))

#-(and clysm (not clysm-native))
(deftest editor-menu-opens-and-filters-as-a-whole-layout
  (let* ((browser (editor-browser *editor-sheet* (editor-html 100)))
         (body (clairn/dom:document-body (browser-document browser)))
         (window (editor-window browser)))
    ;; (the menu of many items comes, then fewer, then goes)
    (let ((holder (clairn/dom:make-element (browser-document browser) "div")))
      (clairn/dom:append-child body holder)
      (clairn/script:with-window (window)
        (clairn/script/element::set-inner-html holder (menu-html 500)))
      (browser-settle browser)
      (is (same-as-whole-p browser))
      (let ((list (first-match browser ".commands")))
        (loop for child = (clairn/dom:node-last-child list)
              repeat 400
              do (clairn/dom:remove-node child))
        (browser-settle browser)
        (is (same-as-whole-p browser))
        ;; (a change in the scroll container: the scroll containers found
        ;; stay those of the page)
        (let ((before (getf (clairn/browser::page-data (browser-page browser)) :partial-layouts 0)))
          (clairn/dom:set-text-content (clairn/dom:node-first-child list) "a longer command name")
          (browser-settle browser)
          (is (> (getf (clairn/browser::page-data (browser-page browser)) :partial-layouts 0)
                 before)))
        (let* ((viewport (clairn/browser:page-boxes (browser-page browser)))
               (cached (clairn/browser/loader::scrollable-boxes viewport)))
          (is (null (set-exclusive-or cached (clairn/layout/block::subtree-scrollers viewport))))
          (is (= 2 (length cached)))))
      (clairn/dom:remove-node holder)
      (browser-settle browser)
      (is (same-as-whole-p browser)))))

;;; Paragraphs and line breaks are found in the block around the text, as
;;; they were in all of the body.

(defun whole-paragraph-bounds (node)
  "PARAGRAPH-BOUNDS from the caret items of all of the body."
  (let* ((root (clairn/dom:document-body (clairn/dom:node-document node)))
         (items (clairn/script/range::caret-items root))
         (i (position node items :key #'cdr)))
    (when i
      (let* ((first (loop for j downfrom i to 0
                          while (clairn/script/range::content-item-p (aref items j))
                          finally (return (1+ j))))
             (boundary (loop for j from i below (length items)
                             while (clairn/script/range::content-item-p (aref items j))
                             finally (return j)))
             (last (1- boundary)))
        (multiple-value-bind (sn so) (clairn/script/range::item-start (aref items first))
          (let ((next (loop for j from (1+ boundary) below (length items)
                            unless (eq (car (aref items j)) :exit)
                              return (aref items j))))
            (multiple-value-bind (en eo)
                (cond ((null next) (clairn/script/range::item-end (aref items last)))
                      ((eq (car next) :enter) (values (cdr next) 0))
                      (t (values (clairn/dom:node-parent (cdr next))
                                 (clairn/dom:node-index (cdr next)))))
              (list sn so en eo))))))))

(defun whole-line-break-bounds (node offset)
  "LINE-BREAK-BOUNDS from the caret items of all of the body."
  (let* ((root (clairn/dom:document-body (clairn/dom:node-document node)))
         (items (clairn/script/range::caret-items root))
         (i (position node items :key #'cdr)))
    (multiple-value-bind (start end) (clairn/script/range::text-visible-span node)
      (declare (ignore start))
      (when (and i end (>= offset end) (< (1+ i) (length items))
                 (not (clairn/script/range::content-item-p (aref items (1+ i)))))
        (let ((after (aref items (1+ i))))
          (if (eq (car after) :br)
              (let ((br (cdr after)))
                (list (clairn/dom:node-parent br) (clairn/dom:node-index br)
                      (clairn/dom:node-parent br) (1+ (clairn/dom:node-index br))))
              (let ((next (loop for j from (1+ i) below (length items)
                                unless (member (car (aref items j)) '(:exit :br))
                                  return (aref items j))))
                (when next
                  (multiple-value-bind (en eo)
                      (if (eq (car next) :enter)
                          (values (cdr next) 0)
                          (values (clairn/dom:node-parent (cdr next))
                                  (clairn/dom:node-index (cdr next))))
                    (list node (clairn/script:char-offset-units
                                node (length (clairn/dom:text-data node)))
                          en eo))))))))))

(defparameter *paragraphs-html*
  "<p>one <b>two</b> three</p>text after<div><p>in <i>a</i><br>div</p><span>tail</span>
<div>deep <div>deeper</div> back</div><img src='x.png' width=4 height=4> img</div>
<ul><li>a<li>b <span style='display:none'>hidden</span></ul><p>   </p><pre>pre
line</pre>last")

#-(and clysm (not clysm-native))
(deftest editor-paragraph-bounds-in-the-block
  (let ((browser (editor-browser *editor-sheet* *paragraphs-html*))
         (texts '()))
    (clairn/dom:do-descendants (node (browser-document browser))
      (when (clairn/dom:text-p node) (push node texts)))
    (is (> (length texts) 15))
    (clairn/script:with-window ((editor-window browser))
     (dolist (node texts)
      (is-equal (whole-paragraph-bounds node)
                (let ((bounds (multiple-value-list (clairn/script/range::paragraph-bounds node))))
                  (and (first bounds) bounds)))
      (let ((length (length (clairn/dom:text-data node))))
        (is-equal (whole-line-break-bounds node length)
                  (let ((bounds (multiple-value-list
                                 (clairn/script/range::line-break-bounds node length))))
                    (and (first bounds) bounds))))))))

#-(and clysm (not clysm-native))
(deftest editor-selection-rects-of-the-range-only
  (let* ((browser (editor-browser *editor-sheet* (clairn/util:concat (editor-html 50)
                                                                     *paragraphs-html*)))
         (window (editor-window browser))
         (texts '()))
    (clairn/dom:do-descendants (node (browser-document browser))
      (when (and (clairn/dom:text-p node) (clairn/script/range::text-visible-span node))
        (push node texts)))
    (setf texts (nreverse texts))
    (loop for (from to) in '((3 10) (40 60) (52 53) (0 70))
          do (let ((a (nth from texts)) (b (nth (min to (1- (length texts))) texts)))
               (clairn/script:user-select-at window a 1)
               (clairn/script:user-select-at window b 1 :extend t)
               (let ((viewport (clairn/browser:page-boxes (browser-page browser))))
                 (multiple-value-bind (span within) (clairn/browser/window::selection-span-functions window)
                   (let ((fast (clairn/layout:text-selection-rects viewport span :within within))
                         (slow (clairn/layout:text-selection-rects
                                viewport (lambda (node) (clairn/script:selection-node-span window node)))))
                     (is (consp fast))
                     (is (equal fast slow)))))))))

#-(and clysm (not clysm-native))
(deftest editor-base-element-follows-changes
  (let* ((browser (editor-browser *editor-sheet* "<p>x</p>"))
         (document (browser-document browser)))
    (is (null (clairn/dom:document-base-element document)))
    (let ((base (clairn/dom:make-element document "base")))
      (clairn/dom:append-child (clairn/dom:document-body document) base)
      (is (null (clairn/dom:document-base-element document)))
      (clairn/dom:set-attribute base "href" "http://example.com/")
      (is (eq base (clairn/dom:document-base-element document)))
      (clairn/dom:remove-attribute base "href")
      (is (null (clairn/dom:document-base-element document)))
      (clairn/dom:set-attribute base "href" "http://example.com/")
      (clairn/dom:remove-node base)
      (is (null (clairn/dom:document-base-element document))))))

;;; A palette: a column of a limited height whose list scrolls, of many
;;; items of plain text (their lines are copies of the first one's).

(defparameter *palette-sheet*
  "body { margin: 0; font: 14px/18px sans-serif }
   .palette { position: absolute; top: 10px; left: 10px; width: 260px; max-height: 300px;
              display: flex; flex-direction: column; border: 1px solid rgb(0, 0, 0);
              border-radius: 8px; box-shadow: 0 12px 32px rgba(0, 0, 0, 0.3) }
   .commands { list-style: none; margin: 0; padding: 4px 0; overflow: auto }
   .command { padding: 2px 10px; white-space: nowrap; overflow: hidden }
   .command.bold { font-weight: bold }
   .command.wrap { white-space: normal }")

(defun palette-html (texts)
  (with-output-to-string (out)
    (format out "<div class=palette><input class=filter><ul class=commands>")
    (dolist (text texts)
      (format out "<li class=command>~A</li>" text))
    (format out "</ul></div>")))

#-(and clysm (not clysm-native))
(deftest palette-lines-from-templates-are-those-of-a-full-layout
  ;; (*VERIFY-INLINE-TEMPLATES*: each line copied from a template is
  ;; compared with the full layout of its text, an error when they differ)
  (let ((clairn/layout/block::*verify-inline-templates* t)
        (texts (append (loop for i below 200 collect (format nil "command ~D" i))
                       (list "<b>bold</b> part" "a b c" "")
                       (loop for i below 50 collect (format nil "~R" i)))))
    (let* ((browser (editor-browser *palette-sheet* "<main>editor</main>"))
           (body (clairn/dom:document-body (browser-document browser)))
           (holder (clairn/dom:make-element (browser-document browser) "div")))
      (clairn/dom:append-child body holder)
      (clairn/script:with-window ((editor-window browser))
        (clairn/script/element::set-inner-html holder (palette-html texts)))
      (browser-settle browser)
      (is (same-as-whole-p browser))
      (let* ((list (first-match browser ".commands"))
             (items (clairn/dom:child-elements list)))
        ;; other styles in the list: bold, wrapping (a long text that does
        ;; not fit on a line)
        (clairn/dom:set-attribute (nth 5 items) "class" "command bold")
        (clairn/dom:set-attribute (nth 7 items) "class" "command wrap")
        (clairn/dom:set-text-content (nth 7 items)
                                     "a text much too long for one line of the palette, which wraps")
        (browser-settle browser)
        (is (same-as-whole-p browser))
        ;; filtering: texts change, the items after the matches go
        (loop for item in items
              for i from 0 below 120
              do (clairn/dom:set-text-content item (format nil "match ~D" (* i 7))))
        (dolist (item (nthcdr 120 items)) (clairn/dom:remove-node item))
        (browser-settle browser)
        (is (same-as-whole-p browser))
        ;; a text too long for the width of the palette (cut, no wrap)
        (clairn/dom:set-text-content (first (clairn/dom:child-elements list))
                                     "a very long command name that is wider than the palette")
        (browser-settle browser)
        (is (same-as-whole-p browser))
        ;; the palette gets narrower: the template of the old width is not used
        (clairn/dom:set-attribute (first-match browser ".palette") "style" "width: 180px")
        (browser-settle browser)
        (is (same-as-whole-p browser)))
      (clairn/dom:remove-node holder)
      (browser-settle browser)
      (is (same-as-whole-p browser)))))

#-(and clysm (not clysm-native))
(deftest many-changed-nodes-are-laid-out-as-parts
  ;; (more than 16 nodes changed: they are kept in a table)
  (let* ((browser (editor-browser *editor-sheet* (editor-html 100)))
         (items (clairn/dom:child-elements (first-match browser ".side")))
         (before (getf (clairn/browser::page-data (browser-page browser)) :partial-layouts 0)))
    (loop for item in items
          for i from 0 below 40
          do (clairn/dom:set-text-content item (format nil "changed ~D ~D" i i))
             ;; (the same node again)
             (clairn/dom:set-text-content item (format nil "changed ~D" i)))
    (browser-settle browser)
    (is (> (getf (clairn/browser::page-data (browser-page browser)) :partial-layouts 0) before))
    (is (same-as-whole-p browser))))

(defparameter *tiny-png*
  "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAABQAAAAUCAIAAAAC64paAAAAG0lEQVR4nGP4z8BANiJf56jmUc2jmkc1U0UzADHNjoAymaoJAAAAAElFTkSuQmCC")

#-(and clysm (not clysm-native))
(deftest images-of-inserted-and-restyled-elements-load
  ;; a layout in parts looks for images under the inserted elements and
  ;; on the elements whose styles changed only
  (let* ((inserted (format nil "~A#a" *tiny-png*))
         (styled (format nil "~A#b" *tiny-png*))
         (img (format nil "~A#c" *tiny-png*))
         (browser (editor-browser
                   (format nil "~A .pic { background-image: url(~A) }" *editor-sheet* styled)
                   (editor-html 20)))
         (document (browser-document browser))
         (side (first-match browser ".side")))
    (dolist (url (list inserted styled img)) (remhash url clairn/browser/loader::*image-cache*))
    (flet ((loaded-p (url) (nth-value 1 (gethash url clairn/browser/loader::*image-cache*))))
      (let ((div (clairn/dom:make-element document "div")))
        (clairn/dom:set-attribute div "style"
                                  (format nil "background-image: url(~A); height: 4px" inserted))
        (clairn/dom:append-child side div)
        (browser-settle browser)
        (is (loaded-p inserted)))
      (is (not (loaded-p styled)))
      (clairn/dom:set-attribute (third (clairn/dom:child-elements side)) "class" "item pic")
      (browser-settle browser)
      (is (loaded-p styled))
      ;; (an img deep in an element that is inserted)
      (let ((div (clairn/dom:make-element document "div")))
        (clairn/script:with-window ((editor-window browser))
          (clairn/script/element::set-inner-html div (format nil "<p><span><img src='~A'></span></p>" img)))
        (clairn/dom:append-child side div)
        (browser-settle browser)
        (is (loaded-p img)))
      (is (same-as-whole-p browser)))))

#-(and clysm (not clysm-native))
(deftest selections-replaced-stop-following-the-tree
  ;; (the ranges of selections that no script has seen are not live after)
  (let* ((browser (editor-browser *editor-sheet* (editor-html 20)))
         (window (editor-window browser))
         (texts (loop for item in (clairn/dom:child-elements (first-match browser ".side"))
                      collect (clairn/dom:node-first-child item))))
    (dolist (text texts)
      (clairn/script:user-select-at window text 1))
    (is (<= (length (clairn/script/host::live-ranges window)) 1))
    ;; a range that a script has stays live
    (clairn/script:window-eval-string window "var kept = getSelection().getRangeAt(0)")
    (clairn/script:user-select-at window (first texts) 2)
    (is (= (length (clairn/script/host::live-ranges window)) 2))))

(deftest name-member-compares-names
  (is-equal '("b" "c") (clairn/dom:name-member "b" '("a" "b" "c")))
  (is-equal '("ab") (clairn/dom:name-member (copy-seq "ab") '("a" "abc" "ab")))
  (is (null (clairn/dom:name-member "ab" '("a" "abc" "AB"))))
  (is (null (clairn/dom:name-member "" '("a"))))
  (is-equal '("") (clairn/dom:name-member "" '("a" ""))))

;;; Rounded rectangles (borders, shadows) are drawn as when the cover of
;;; each pixel is found from its distance to them (the parts of rows whose
;;; cover is known are filled or skipped).

#-(and clysm (not clysm-native))
(defun reference-rounded-rect (canvas x y w h radii r g b a blur inner)
  (let ((pixels (clairn/platform:canvas-pixels canvas))
        (width (clairn/platform:canvas-width canvas))
        (height (clairn/platform:canvas-height canvas))
        (x (coerce x 'double-float)) (y (coerce y 'double-float))
        (w (coerce w 'double-float)) (h (coerce h 'double-float))
        (soft (max 1d0 (coerce blur 'double-float)))
        (opacity (* 255d0 (max 0 (min 1 a)))))
    (multiple-value-bind (tl tr br bl) (clairn/platform/sbcl-canvas::clamp-radii w h radii)
      (multiple-value-bind (itl itr ibr ibl)
          (if inner
              (clairn/platform/sbcl-canvas::clamp-radii (third inner) (fourth inner) (fifth inner))
              (values 0d0 0d0 0d0 0d0))
        (dotimes (py height)
          (dotimes (px width)
            (let* ((fx (+ px 0.5d0)) (fy (+ py 0.5d0))
                   (d (clairn/platform/sbcl-canvas::rrect-distance fx fy (+ x (/ w 2)) (+ y (/ h 2))
                                                       (/ w 2) (/ h 2) tl tr br bl))
                   (coverage (max 0d0 (min 1d0 (- 0.5d0 (/ d soft))))))
              (when (and inner (plusp coverage))
                (destructuring-bind (jx jy jw jh jr) inner
                  (declare (ignore jr))
                  (let ((di (clairn/platform/sbcl-canvas::rrect-distance
                             fx fy (+ jx (/ jw 2d0)) (+ jy (/ jh 2d0)) (/ jw 2d0) (/ jh 2d0)
                             itl itr ibr ibl)))
                    (setf coverage (* coverage (max 0d0 (min 1d0 (+ 0.5d0 di))))))))
              (when (plusp coverage)
                (let ((alpha (round (* coverage opacity))) (i (+ (* py width) px)))
                  (when (plusp alpha)
                    (setf (aref pixels i)
                          (if (>= alpha 255)
                              (logior (ash r 16) (ash g 8) b)
                              (clairn/platform/sbcl-canvas::blend-pixel (aref pixels i) r g b alpha)))))))))))))

#-(and clysm (not clysm-native))
(deftest rounded-rects-cover-pixels-by-their-distance
  (dolist (case '((10 10 100 60 (12 12 12 12) 1 0d0 (13 13 94 54 (9 9 9 9)))
                  (10.5 8.25 90 70 (30 0 20 5) 0.8 0d0 (15 16 80 54 (25 0 12 0)))
                  (20 30 80 40 (8 8 8 8) 0.3 32d0 (20 18 80 40 (8 8 8 8)))
                  (16 14 92 52 (10 10 10 10) 0.4 6d0 (20 16 84 44 (8 8 8 8)))
                  (30 20 70 50 (20 20 20 20) 1 0d0 nil)
                  (30.5 20.5 70 50 (0 5 20 35) 0.5 12.5d0 nil)
                  (5 5 110 70 (0 0 0 0) 1 0d0 (6 6 108 68 (0 0 0 0)))
                  (40 30 10 10 (5 5 5 5) 1 3d0 (41 31 8 8 (4 4 4 4)))
                  ;; tall shadows: the columns of the rows away from the
                  ;; corners (a box over the shadow, moved down; inside it)
                  (30 22 80 70 (8 8 8 8) 0.3 16d0 (30 10 80 70 (8 8 8 8)))
                  (25.5 12.25 90 76 (4 12 0 20) 0.6 10.5d0 (27 8 84 60 (6 10 3 0)))
                  (20 10 100 80 (0 0 0 0) 1 7d0 (24 14 92 72 (0 0 0 0)))
                  (20 10 100 80 (9 9 9 9) 0.8 5d0 (24.5 30.5 60 30 (12 12 12 12)))
                  (35 15 70 75 (30 30 30 30) 0.5 20d0 nil)
                  (12.75 9.5 110 82 (2 3 4 5) 1 2d0 nil)))
    (destructuring-bind (x y w h radii a blur inner) case
      (let ((fast (clairn/platform:make-canvas 140 100))
            (slow (clairn/platform:make-canvas 140 100)))
        (dolist (c (list fast slow))
          (clairn/platform:canvas-fill-rect c 0 0 140 100 30 200 90))
        (clairn/platform:canvas-fill-rounded-rect fast x y w h radii 10 20 30 a blur inner)
        (reference-rounded-rect slow x y w h radii 10 20 30 a blur inner)
        (is (equalp (clairn/platform:canvas-pixels fast) (clairn/platform:canvas-pixels slow)))))))

(defparameter *repeat-sheet*
  "body { margin: 0; font: 14px sans-serif }
   ul { list-style: none; margin: 0; padding: 4px 0; width: 300px }
   li { padding: 3px 12px }
   .m li { margin: 6px 0 -2px }
   .mh li { min-height: 30px }
   .b li { border-top: 2px solid; border-left: 5px solid }
   .ind li { text-indent: 20px }
   .ctr li { text-align: center }
   .dot { list-style: disc inside }
   .dot2 { list-style: square outside }
   .bef li::before { content: '> ' }
   .wide li { white-space: normal }
   .fl::before { content: ''; float: left; width: 40px; height: 50px }
   .cl li:nth-child(3) { clear: both }
   .ovf li { overflow: hidden }
   .x { color: red; padding-left: 30px }
   .h { height: 10px }
   .pct li { width: 50% }
   .ab li { margin: 0 auto; width: 120px }
   .neg li { margin-top: -5px }
   .emp li:empty { margin: 9px }
   .fl.ovf::before { width: 60px; height: 200px }
   .fl.cl::before { height: 20px }
   .fl.cl li { clear: left }
   .btn button { display: block; width: 100px; padding: 0 }
   .btn button:nth-child(3) { padding: 9px 0 }")

(defun repeat-lists-html ()
  (with-output-to-string (out)
    (dolist (class '("" "m" "mh" "b" "ind" "ctr" "dot" "dot2" "bef" "wide" "fl" "cl" "ovf"
                     "pct" "ab" "neg" "emp" "fl ovf" "fl cl"))
      (format out "<ul class='~A'>" class)
      (loop for i below 12
            do (format out "<li~A>~A</li>"
                       (case i (4 " class=x") (6 " class=h") (t ""))
                       (case i
                         (2 "")
                         (5 "a text much too long for the width of the list, which may wrap or not")
                         (8 "two <b>words</b>")
                         (t (format nil "item ~D" i)))))
      (format out "</ul>"))
    (format out "<div class=btn>~{<button>b ~D</button>~}</div>" '(1 2 3 4 5))))

#-(and clysm (not clysm-native))
(deftest repeated-blocks-are-laid-out-as-in-full
  ;; a block like the block before it copies its layout (REPEAT-MODEL):
  ;; the same rectangles as laying out every block in full, with margins
  ;; that collapse, min-height, borders, markers, floats, clearance, BFCs,
  ;; other classes, empty and wrapping items
  (let* ((browser (editor-browser *repeat-sheet* (repeat-lists-html)))
         (copied (page-snapshot browser))
         (page (browser-page browser)))
    (is (not (null (clairn/layout:element-rect (first-match browser "li")))))
    (let ((clairn/layout/block::*repeat-blocks* nil))
      (clairn/browser/scripting::note-layout-dirty page)
      (browser-settle browser)
      (is (equalp copied (page-snapshot browser))))
    ;; and under *VERIFY-INLINE-TEMPLATES* (each copy compared with the
    ;; full layout of its block: an error when they differ)
    (let ((clairn/layout/block::*verify-inline-templates* t))
      (clairn/browser/scripting::note-layout-dirty page)
      (browser-settle browser)
      (is (equalp copied (page-snapshot browser))))))

#-(and clysm (not clysm-native))
(deftest repeated-blocks-are-copied
  ;; the items of a long list are copied, not laid out one by one
  (let ((browser (editor-browser *repeat-sheet*
                                (format nil "<ul>~{<li>command ~D</li>~}</ul>"
                                        (loop for i below 100 collect i))))
        (before clairn/layout/block::*repeated-blocks*))
    (clairn/browser/scripting::note-layout-dirty (browser-page browser))
    (browser-settle browser)
    (is (>= (- clairn/layout/block::*repeated-blocks* before) 90))))

;;; RENDER-ITEMS skips what is outside the clips open: what it draws is
;;; what the canvas keeps of drawing everything.

(defparameter *clip-page*
  "<style>
   body { margin: 0; font: 14px sans-serif }
   .s { height: 120px; width: 200px; overflow: auto; margin: 10px; border: 2px solid }
   .s p { margin: 0; line-height: 6px; font-size: 24px }
   .h { overflow: hidden; height: 40px; width: 150px; position: relative }
   .sh { box-shadow: 0 0 20px 4px rgb(0,0,80); margin: 30px; height: 20px }
   .rot { transform: rotate(20deg); width: 80px; height: 30px; background: rgb(200,0,0) }
   .big { font-size: 60px; line-height: 10px; font-style: italic }
   .r { border-radius: 9px; background: rgb(0,150,0); height: 16px }
   .hx { overflow: hidden; position: relative; width: 150px; height: 300px; margin-left: 100px }
   .hx span { position: absolute; font: italic 60px serif; line-height: 60px }
   </style>
   <div class=s id=a>~{<p>line ~D gjÅ</p>~}<div class=sh>shadow</div><div class=rot>rot</div></div>
   <div class=h><div class=big>Ågjy big</div><div style='margin-top: 50px' class=big>Åbelow</div>
   <div class=r style='margin-top:-60px'></div></div>
   <div class=s id=b style='overflow: hidden'><div class=sh>x</div>~{<p class=r>~D</p>~}</div>
   <div class=hx>~:{<span style='top: ~Dpx; right: calc(100% + ~Dpx)'>ffy</span>~}</div>")

#-(and clysm (not clysm-native))
(deftest render-skips-what-clips-leave-out
  (let* ((html (format nil *clip-page* (loop for i below 60 collect i) (loop for i below 30 collect i)
                      (loop for i from 0 for d in '(1 2 3 4 6 8) collect (list (* i 45) d))))
         (browser (make-browser :width 400 :height 400))
         (document (clairn/html:parse-html html)))
    (browser-show-document browser document)
    (browser-settle browser)
    (dolist (scroll '(0 37 155 400))
      (dolist (id '("a" "b"))
        (setf (getf (clairn/dom:node-plist (clairn/dom:get-element-by-id document id)) :scroll)
              (cons 0d0 (coerce scroll 'double-float))))
      (clairn/browser/scripting::note-layout-dirty (browser-page browser))
      (browser-settle browser)
      (let ((culled (clairn/platform:make-canvas 400 400))
            (whole (clairn/platform:make-canvas 400 400))
            (before clairn/paint/paint::*culled-items*))
        (clairn/browser:browser-draw browser culled)
        (is (> clairn/paint/paint::*culled-items* before))
        (let ((clairn/paint/paint::*cull-clipped* nil))
          (clairn/browser:browser-draw browser whole))
        (is (equalp (clairn/platform:canvas-pixels culled)
                    (clairn/platform:canvas-pixels whole)))))))

;;; The widths of plain texts are remembered for one font: another font
;;; measures again.

#-(and clysm (not clysm-native))
(deftest plain-text-widths-are-those-of-their-font
  (let ((small (clairn/platform:open-font '(:sans-serif) 12 400 nil))
        (large (clairn/platform:open-font '(:sans-serif) 30 400 nil))
        (clairn/layout/block::*plain-text-widths* nil))
    (dolist (font (list small large small))
      (dolist (text '("open file" "close buffer 3" "open file"))
        (is (= (clairn/layout/block::plain-text-width font text)
               (clairn/layout/block::compute-plain-text-width font text)))))
    (is (/= (clairn/layout/block::plain-text-width small "open file")
            (clairn/layout/block::plain-text-width large "open file")))))

;;; BUILD-ELEMENT asks the elements with boxes of their own (br, img, form
;;; controls...) what they are; the others, of HTML, are built plainly.

(deftest plain-build-elements-by-name
  (let ((document (clairn/html:parse-html
                   "<div><li>a</li><br><img alt=x><input><textarea></textarea><select></select>
                    <svg><rect/></svg><span>b</span><canvas></canvas><video></video></div>")))
    (flet ((plain (name)
             (clairn/layout/tree::plain-build-element-p
              (first (clairn/css:query-selector-all document name)))))
      (dolist (name '("div" "li" "span"))
        (is (plain name)))
      (dolist (name '("br" "img" "input" "textarea" "select" "svg" "rect" "canvas" "video"))
        (is (not (plain name)))))))

;;; A browser made with :PARTIAL-REDRAW draws again only the rectangle
;;; around what changed (the canvas keeps the rest): the pixels are those of
;;; drawing all.

(defparameter *redraw-page*
  "<style>
   body { margin: 0; font: 14px sans-serif }
   .s { height: 120px; width: 200px; overflow: auto; margin: 10px; border: 2px solid }
   .s p { margin: 0; line-height: 16px }
   .box { width: 100px; height: 30px; background: rgb(200,0,0); margin: 8px;
          box-shadow: 0 4px 10px rgba(0,0,0,.5); border-radius: 6px }
   .fixed { position: fixed; right: 10px; top: 10px; width: 60px; height: 20px;
            background: rgb(0,0,200); opacity: .7 }
   </style>
   <div class=s id=s>~{<p>line ~D</p>~}</div>
   <div class=box id=b>text</div><div class=box id=c></div><input id=i value=abc>
   <div class=fixed id=f></div>")

#-(and clysm (not clysm-native))
(deftest partial-redraw-draws-as-whole
  (let ((document (clairn/html:parse-html
                    (format nil *redraw-page* (loop for i below 40 collect i))))
         (browser (make-browser :width 400 :height 400 :partial-redraw t))
         (canvas (clairn/platform:make-canvas 400 400))
         (window nil))
    (browser-show-document browser document)
    (browser-settle browser)
    (setf window (editor-window browser))
    (clairn/browser:browser-draw browser canvas)
    (flet ((check (change &optional (partial t))
             (clairn/script:with-window (window) (funcall change))
             (browser-settle browser)
             (let ((before clairn/browser/window::*partial-redraws*)
                   (whole (clairn/platform:make-canvas 400 400))
                   (drawn (clairn/browser:browser-draw browser canvas)))
               (when partial
                 (is (= (1+ before) clairn/browser/window::*partial-redraws*))
                 ;; (where it drew: the rectangle)
                 (is (and (consp drawn) (= (length drawn) 4))))
               (clairn/browser/window::draw-whole browser whole)
               (is (equalp (clairn/platform:canvas-pixels canvas)
                           (clairn/platform:canvas-pixels whole)))))
           (element (id) (clairn/dom:get-element-by-id document id)))
      ;; a color, a text, a shadow that moves, a scroll inside, what is
      ;; drawn over the page (the caret), a layer
      (check (lambda () (clairn/dom:set-attribute (element "b") "style" "background: rgb(0,160,0)")))
      (check (lambda () (clairn/dom:set-text-content (clairn/dom:node-first-child (element "b")) "other")))
      (check (lambda () (clairn/dom:set-attribute (element "c") "style" "margin-left: 40px")))
      (check (lambda ()
               (setf (getf (clairn/dom:node-plist (element "s")) :scroll) (cons 0d0 37d0))
               (clairn/browser/scripting::note-layout-dirty (browser-page browser))))
      ;; (scrolled as the wheel scrolls it: its items are not painted again)
      (let ((box (clairn/dom:element-box (element "s"))))
        (is (clairn/paint:scroll-layer-box-p box))
        (check (lambda () (clairn/layout:scroll-box-by box 0d0 21d0))))
      ;; a selection of texts
      (let ((texts (loop for p in (clairn/dom:child-elements (element "s"))
                         collect (clairn/dom:node-first-child p))))
        (check (lambda ()
                 (clairn/script:user-select-at window (nth 3 texts) 1)
                 (clairn/script:user-select-at window (nth 5 texts) 2 :extend t))))
      (check (lambda () (clairn/script:dom-call window (element "i") "focus")) nil)
      (check (lambda () (clairn/dom:set-attribute (element "f") "style" "opacity: .3")))
      ;; nothing changed: nothing drawn
      (check (lambda ()) nil)
      (is (null (clairn/browser:browser-draw browser canvas)))
      ;; the page scrolled: all drawn
      (check (lambda () (setf (clairn/browser::browser-scroll-y browser) 20d0)) nil))))

;;; The items of a frame or a native element (between :origin and
;;; :unorigin) are where RENDER-DISPLAY-LIST draws them: a change there
;;; damages only the rectangle of what changed.

(deftest extents-of-an-origin
  (flet ((items (color)
           (vector (vector :rect 0d0 0d0 400d0 300d0 (clairn/css:make-color 255 255 255))
                   (vector :clip 50d0 60d0 200d0 100d0)
                   (vector :origin 50d0 60d0 0d0 0d0)
                   (vector :rect 10d0 20d0 30d0 40d0 color)
                   (vector :unorigin)
                   (vector :unclip)
                   (vector :rect 300d0 200d0 20d0 20d0 (clairn/css:make-color 0 0 0))))
         (extents (items)
           (clairn/paint:display-list-extents items :width 400 :height 300)))
    (let ((old (extents (items (clairn/css:make-color 200 0 0))))
          (new (extents (items (clairn/css:make-color 0 160 0)))))
      (is (and old new))
      (is (equal '((59 79 91 121) (59 79 91 121)) (clairn/paint:extents-damage old new)))
      ;; (the item after :unorigin is back where the page puts it)
      (is (= 299d0 (svref (svref new 2) 8))))))
