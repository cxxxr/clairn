;;;; Tests of CLAIRN.LAYOUT:SCROLL-CONTAINER-AT, which looks only at the
;;;; children whose scroll reach is at the point: at every point of the
;;;; page, the scroll containers it finds are those that going over every
;;;; box finds (the walk it had before, kept here), in the same order.
;;;; Laying out needs fonts: SBCL and the native program only.

(defpackage :clairn-tests/browser/scroll-container-at
  (:use :cl :clairn.test)
  (:import-from :clairn/browser #:browser-document #:browser-page #:browser-settle
                               #:browser-show-document #:make-blank-document #:make-browser)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout)
  (:import-from :clairn/layout/dump)
  (:import-from :clairn/script)
  (:import-from :clairn/script/element))

(in-package :clairn-tests/browser/scroll-container-at)

(defun walk-scroll-containers (viewport x y)
  "The scroll containers at X, Y, innermost first, found by going over every
box (with a stack): what SCROLL-CONTAINER-AT must find."
  (let ((found '())
        (x (coerce x 'double-float)) (y (coerce y 'double-float))
        (stack (list (list viewport 0d0 0d0))))
    (loop while stack
          do (destructuring-bind (box ox oy) (pop stack)
               (let* ((inline (eq (clairn.layout:box-kind box) :inline))
                      (bx (if inline ox (+ ox (clairn.layout:box-x box))))
                      (by (if inline oy (+ oy (clairn.layout:box-y box)))))
                 (unless (member (clairn.layout:box-kind box) '(:text :br))
                   (let ((inside (or inline
                                     (and (>= x bx) (< x (+ bx (clairn.layout:box-width box)))
                                          (>= y by) (< y (+ by (clairn.layout:box-height box)))))))
                     (when (and inside (clairn/layout/dump::box-scrollable-p box)) (push box found))
                     (when (or inside (not (clairn.layout:box-clips-p box)))
                       (multiple-value-bind (sx sy) (clairn.layout:box-scroll-offset box)
                         (dolist (child (reverse (clairn.layout:box-children box)))
                           (push (list child (- bx sx) (- by sy)) stack)))))))))
    found))

(defun reach-browser (sheet html &key (width 600) (height 400))
  (let ((browser (make-browser :width width :height height))
        (document (make-blank-document)))
    (browser-show-document browser document :app-sheets (list sheet))
    (clairn.script:with-window ((clairn.browser:browser-window-of-page browser))
      (clairn/script/element::set-inner-html (clairn.dom:document-body document) html))
    (browser-settle browser)
    browser))

(defun boxes (browser)
  (clairn.browser::page-boxes (browser-page browser)))

(defun element-box (browser selector)
  (let ((element (first (clairn.css:query-selector-all (browser-document browser) selector))))
    (block found
      (clairn.layout:do-boxes (box (boxes browser))
        (when (and (eq (clairn.layout:box-node box) element)
                   (null (clairn.layout:box-pseudo box)))
          (return-from found box))))))

(defun same-everywhere-p (browser &key (width 700) (height 1200) (step 3))
  "True when SCROLL-CONTAINER-AT finds what going over every box finds at
every STEP px of WIDTH x HEIGHT (from -20, -20), and it found some."
  (let ((viewport (boxes browser)) (some nil))
    (loop for y from -20 below height by step
          do (loop for x from -20 below width by step
                   do (let ((walked (walk-scroll-containers viewport x y))
                            (found (clairn.layout:scroll-container-at viewport x y)))
                        (when walked (setf some t))
                        (unless (and (= (length walked) (length found))
                                     (every #'eq walked found))
                          (format t "~&; at ~D, ~D: ~D found, ~D walked~%"
                                  x y (length found) (length walked))
                          (return-from same-everywhere-p nil)))))
    some))

(defparameter *sheet*
  "body { margin: 0; font: 16px/20px monospace }
   .s { overflow: auto; width: 80px; height: 40px; background: #eee }
   .s > div { height: 100px; width: 200px }")

#-(and clysm (not clysm-native))
(deftest scroll-container-at-overflowing-descendants
  ;; (scroll containers below a box that does not clip, outside it; and in
  ;; an inline box)
  (is (same-everywhere-p
       (reach-browser *sheet*
                      "<div style='height: 10px'>
                         <div style='height: 5px; width: 20px'>
                           <div style='margin-top: 30px; margin-left: 200px' class=s><div></div></div>
                         </div>
                       </div>
                       <div style='height: 10px; overflow: hidden'>
                         <div class=s><div></div></div>
                       </div>
                       <p>text <span>in <span style='display: inline-block' class=s><div></div></span>
                          a span</span> and more</p>"))))

#-(and clysm (not clysm-native))
(deftest scroll-container-at-positioned
  ;; (positioned and transformed scroll containers outside their parents,
  ;; fixed, sticky)
  (let ((browser (reach-browser
                  *sheet*
                  "<div style='position: relative; height: 20px; width: 50px'>
                     <div class=s style='position: absolute; left: 300px; top: 100px'><div></div></div>
                     <div class=s style='position: absolute; left: -10px; top: 200px; z-index: -1'><div></div></div>
                   </div>
                   <div class=s style='position: fixed; right: 0; bottom: 0'><div></div></div>
                   <div style='transform: translate(100px, 50px); height: 30px'>
                     <div class=s style='margin-left: 50px'><div></div></div>
                   </div>
                   <div class=outer style='overflow: auto; height: 200px; width: 300px'>
                     <div style='position: sticky; top: 0; height: 30px; background: white'>
                       <div class=s style='margin-left: 100px'><div></div></div>
                     </div>
                     <div style='height: 600px'></div>
                   </div>
                   <div style='position: sticky; top: 0; height: 30px; background: white'>
                     <div class=s style='margin-left: 200px'><div></div></div>
                   </div>
                   <div style='height: 1000px'></div>")))
    (is (same-everywhere-p browser))
    ;; (a scroll container scrolled, and the sticky boxes where they stick
    ;; when the page is scrolled down)
    (clairn.layout:scroll-box-by (element-box browser ".outer") 0d0 120d0)
    (is (clairn.layout:apply-sticky-positions (boxes browser) 400d0))
    (is (same-everywhere-p browser))))

#-(and clysm (not clysm-native))
(deftest scroll-container-at-nested-and-scrolled
  (let ((browser (reach-browser
                  *sheet*
                  "<div class=a style='overflow: auto; width: 300px; height: 200px'>
                     <div style='height: 50px'></div>
                     <div class=b style='overflow: auto; width: 200px; height: 100px'>
                       <div style='height: 30px'></div>
                       <div class=s><div></div></div>
                       <div style='height: 300px; width: 600px'></div>
                     </div>
                     <div style='height: 500px'></div>
                   </div>")))
    (is (same-everywhere-p browser))
    (clairn.layout:scroll-box-by (element-box browser ".a") 0d0 40d0)
    (clairn.layout:scroll-box-by (element-box browser ".b") 30d0 20d0)
    (is (same-everywhere-p browser))))

(defun many-lines-html (n)
  ;; (lines one below the other, some with a scroll container, one that
  ;; overflows down over the next ones, and one sticking out to the left)
  (with-output-to-string (out)
    (dotimes (i n)
      (format out "<div class=line style='height: 20px~:[~;; margin-left: 40px~]'>~A</div>"
              (= i 30)
              (cond ((and (evenp i) (/= i 20) (/= i 30))
                     (format nil "<div class=s style='height: 15px'><div></div></div>"))
                    ((= i 20)
                     "<div style='height: 5px'><div class=s style='margin-top: 60px'><div></div></div></div>")
                    ((= i 30)
                     "<div class=s style='margin-left: -40px; height: 15px'><div></div></div>")
                    (t (format nil "line ~D" i)))))))

#-(and clysm (not clysm-native))
(deftest scroll-container-at-many-children
  ;; (many children: indexed by their tops)
  (let ((browser (reach-browser *sheet* (many-lines-html 80))))
    (is (same-everywhere-p browser))
    ;; (a line changed (laid out again in part): the reach of its new box)
    (let ((line (nth 3 (clairn.css:query-selector-all (browser-document browser) ".line"))))
      (clairn.script:with-window ((clairn.browser:browser-window-of-page browser))
        (clairn/script/element::set-inner-html
         line "<div class=s style='margin-left: 300px; height: 30px'><div></div></div>"))
      (browser-settle browser)
      (is (same-everywhere-p browser))
      (clairn.script:with-window ((clairn.browser:browser-window-of-page browser))
        (clairn/script/element::set-inner-html line "plain text"))
      (browser-settle browser)
      (is (same-everywhere-p browser)))))
