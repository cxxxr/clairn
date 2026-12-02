;;;; Tests of the frames of an editor-like page (a long list in an overflow
;;;; box, a menu that opens over it, hover and focus): what a change
;;;; restyles and lays out is a part of the page, and the results are those
;;;; of styling, laying out and finding again all of the page.  Laying out
;;;; needs fonts: SBCL and the native program only.

(defpackage :clairn.browser.editor-frames-tests
  (:use :cl :clairn.test)
  (:import-from :clairn.browser
                #:make-browser #:browser-show-document #:browser-document #:browser-settle
                #:make-blank-document #:browser-page))

(in-package :clairn.browser.editor-frames-tests)

(defun editor-browser (sheet html)
  "A browser of 600x400 showing HTML (the body's inner HTML) styled by SHEET."
  (let ((browser (make-browser :width 600 :height 400))
        (document (make-blank-document)))
    (browser-show-document browser document :app-sheets (list sheet))
    (clairn.script:with-window ((clairn.browser:browser-window-of-page browser))
      (clairn.script::set-inner-html (clairn.dom:document-body document) html))
    (browser-settle browser)
    browser))

(defun editor-window (browser)
  (clairn.browser:browser-window-of-page browser))

(defun first-match (browser selector)
  (first (clairn.css:query-selector-all (browser-document browser) selector)))

(defun page-snapshot (browser)
  "The style and the rectangle of every element of BROWSER's page."
  (let ((list '()))
    (clairn.dom:do-descendants (node (browser-document browser))
      (when (clairn.dom:element-p node)
        (let ((style (clairn.dom:element-style node)))
          (push (list (and style (copy-seq style))
                      (multiple-value-list (clairn.layout:element-rect node)))
                list))))
    (nreverse list)))

(defun same-as-whole-p (browser)
  "True when the styles and boxes of BROWSER's page are those of styling
and laying out all of it again."
  (let ((page (browser-page browser))
        (now (page-snapshot browser)))
    (setf (clairn.browser::page-style-dirty page) t)
    (clairn.browser::note-layout-dirty page)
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
         (a (nth 3 (clairn.dom:child-elements (first-match browser ".side"))))
         (b (nth 4 (clairn.dom:child-elements (first-match browser ".side")))))
    (dolist (item (list a b a))
      (multiple-value-bind (x y) (clairn.browser::element-center browser item)
        (let ((count (counting-styles
                       (clairn.browser::browser-event browser (list :mouse-move x y))
                       (browser-settle browser))))
          ;; (the items left and entered, and the elements above them)
          (is (< count 20))
          (is (same-as-whole-p browser)))))))

#-(and clysm (not clysm-native))
(deftest editor-focus-restyles-the-field-only
  (let* ((browser (editor-browser *editor-sheet* (editor-html 300)))
         (field (first-match browser ".field")))
    (let ((count (counting-styles
                   (clairn.script:dom-call (editor-window browser) field "focus")
                   (browser-settle browser))))
      (is (< count 20))
      (is (same-as-whole-p browser)))))

#-(and clysm (not clysm-native))
(deftest editor-list-ordinals
  (let ((browser (editor-browser *editor-sheet* (editor-html 3))))
    (flet ((ordinals (selector)
             (mapcar #'clairn.layout::list-item-ordinal
                     (clairn.dom:child-elements (first-match browser selector)))))
      (is-equal '(5 20 21) (ordinals ".numbers"))
      (is-equal '(3 2 1) (ordinals ".down"))
      ;; (the same numbers with the table of a layout)
      (let ((clairn.layout::*list-ordinals* (make-hash-table :test 'eq)))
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
         (body (clairn.dom:document-body (browser-document browser)))
         (window (editor-window browser)))
    ;; (the menu of many items comes, then fewer, then goes)
    (let ((holder (clairn.dom:make-element (browser-document browser) "div")))
      (clairn.dom:append-child body holder)
      (clairn.script:with-window (window)
        (clairn.script::set-inner-html holder (menu-html 500)))
      (browser-settle browser)
      (is (same-as-whole-p browser))
      (let ((list (first-match browser ".commands")))
        (loop for child = (clairn.dom:node-last-child list)
              repeat 400
              do (clairn.dom:remove-node child))
        (browser-settle browser)
        (is (same-as-whole-p browser))
        ;; (a change in the scroll container: the scroll containers found
        ;; stay those of the page)
        (let ((before (getf (clairn.browser::page-data (browser-page browser)) :partial-layouts 0)))
          (clairn.dom:set-text-content (clairn.dom:node-first-child list) "a longer command name")
          (browser-settle browser)
          (is (> (getf (clairn.browser::page-data (browser-page browser)) :partial-layouts 0)
                 before)))
        (let* ((viewport (clairn.browser:page-boxes (browser-page browser)))
               (cached (clairn.browser::scrollable-boxes viewport)))
          (is (null (set-exclusive-or cached (clairn.layout::subtree-scrollers viewport))))
          (is (= 2 (length cached)))))
      (clairn.dom:remove-node holder)
      (browser-settle browser)
      (is (same-as-whole-p browser)))))

;;; Paragraphs and line breaks are found in the block around the text, as
;;; they were in all of the body.

(defun whole-paragraph-bounds (node)
  "PARAGRAPH-BOUNDS from the caret items of all of the body."
  (let* ((root (clairn.dom:document-body (clairn.dom:node-document node)))
         (items (clairn.script::caret-items root))
         (i (position node items :key #'cdr)))
    (when i
      (let* ((first (loop for j downfrom i to 0
                          while (clairn.script::content-item-p (aref items j))
                          finally (return (1+ j))))
             (boundary (loop for j from i below (length items)
                             while (clairn.script::content-item-p (aref items j))
                             finally (return j)))
             (last (1- boundary)))
        (multiple-value-bind (sn so) (clairn.script::item-start (aref items first))
          (let ((next (loop for j from (1+ boundary) below (length items)
                            unless (eq (car (aref items j)) :exit)
                              return (aref items j))))
            (multiple-value-bind (en eo)
                (cond ((null next) (clairn.script::item-end (aref items last)))
                      ((eq (car next) :enter) (values (cdr next) 0))
                      (t (values (clairn.dom:node-parent (cdr next))
                                 (clairn.dom:node-index (cdr next)))))
              (list sn so en eo))))))))

(defun whole-line-break-bounds (node offset)
  "LINE-BREAK-BOUNDS from the caret items of all of the body."
  (let* ((root (clairn.dom:document-body (clairn.dom:node-document node)))
         (items (clairn.script::caret-items root))
         (i (position node items :key #'cdr)))
    (multiple-value-bind (start end) (clairn.script::text-visible-span node)
      (declare (ignore start))
      (when (and i end (>= offset end) (< (1+ i) (length items))
                 (not (clairn.script::content-item-p (aref items (1+ i)))))
        (let ((after (aref items (1+ i))))
          (if (eq (car after) :br)
              (let ((br (cdr after)))
                (list (clairn.dom:node-parent br) (clairn.dom:node-index br)
                      (clairn.dom:node-parent br) (1+ (clairn.dom:node-index br))))
              (let ((next (loop for j from (1+ i) below (length items)
                                unless (member (car (aref items j)) '(:exit :br))
                                  return (aref items j))))
                (when next
                  (multiple-value-bind (en eo)
                      (if (eq (car next) :enter)
                          (values (cdr next) 0)
                          (values (clairn.dom:node-parent (cdr next))
                                  (clairn.dom:node-index (cdr next))))
                    (list node (clairn.script::char-offset-units
                                node (length (clairn.dom:text-data node)))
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
    (clairn.dom:do-descendants (node (browser-document browser))
      (when (clairn.dom:text-p node) (push node texts)))
    (is (> (length texts) 15))
    (clairn.script:with-window ((editor-window browser))
     (dolist (node texts)
      (is-equal (whole-paragraph-bounds node)
                (let ((bounds (multiple-value-list (clairn.script::paragraph-bounds node))))
                  (and (first bounds) bounds)))
      (let ((length (length (clairn.dom:text-data node))))
        (is-equal (whole-line-break-bounds node length)
                  (let ((bounds (multiple-value-list
                                 (clairn.script::line-break-bounds node length))))
                    (and (first bounds) bounds))))))))

#-(and clysm (not clysm-native))
(deftest editor-selection-rects-of-the-range-only
  (let* ((browser (editor-browser *editor-sheet* (clairn.util:concat (editor-html 50)
                                                                     *paragraphs-html*)))
         (window (editor-window browser))
         (texts '()))
    (clairn.dom:do-descendants (node (browser-document browser))
      (when (and (clairn.dom:text-p node) (clairn.script::text-visible-span node))
        (push node texts)))
    (setf texts (nreverse texts))
    (loop for (from to) in '((3 10) (40 60) (52 53) (0 70))
          do (let ((a (nth from texts)) (b (nth (min to (1- (length texts))) texts)))
               (clairn.script::user-select-at window a 1)
               (clairn.script::user-select-at window b 1 :extend t)
               (let ((viewport (clairn.browser:page-boxes (browser-page browser))))
                 (multiple-value-bind (span within) (clairn.browser::selection-span-functions window)
                   (let ((fast (clairn.layout:text-selection-rects viewport span :within within))
                         (slow (clairn.layout:text-selection-rects
                                viewport (lambda (node) (clairn.script:selection-node-span window node)))))
                     (is (consp fast))
                     (is (equal fast slow)))))))))

#-(and clysm (not clysm-native))
(deftest editor-base-element-follows-changes
  (let* ((browser (editor-browser *editor-sheet* "<p>x</p>"))
         (document (browser-document browser)))
    (is (null (clairn.dom:document-base-element document)))
    (let ((base (clairn.dom:make-element document "base")))
      (clairn.dom:append-child (clairn.dom:document-body document) base)
      (is (null (clairn.dom:document-base-element document)))
      (clairn.dom:set-attribute base "href" "http://example.com/")
      (is (eq base (clairn.dom:document-base-element document)))
      (clairn.dom:remove-attribute base "href")
      (is (null (clairn.dom:document-base-element document)))
      (clairn.dom:set-attribute base "href" "http://example.com/")
      (clairn.dom:remove-node base)
      (is (null (clairn.dom:document-base-element document))))))
