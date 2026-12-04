;;;; Commands that report what a page shows, for the "readable" checks of
;;;; scripts/check-readable.py.

(defpackage :clairn/check
  (:use :cl :clairn/util)
  (:import-from :clairn/main #:define-command #:load-page*)
  (:import-from :clairn/browser)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout))
(in-package :clairn/check)

(define-command "shown" (url &optional (width "1280") (height "720"))
  "shown URL [WIDTH HEIGHT]: print what the page shows, one item a line:
text X Y W H VISIBLE% string | image X Y W H | link X Y W H href | page W H |
clamped string (text cut off by -webkit-line-clamp)"
  (let ((page (load-page* url :width (parse-integer width) :height (parse-integer height))))
    (clairn/browser:load-images page)
    (let ((viewport (clairn/browser:layout-page page))
          (items (clairn/browser:paint-page page))
          (clips '()))
      (format t "page ~D ~D~%"
              (round (clairn/layout:box-scroll-width viewport))
              (round (clairn/layout:box-scroll-height viewport)))
      (flet ((visible-rect (x y w h)
               ;; the part of the rectangle inside every clip, or NIL
               (let ((x0 x) (y0 y) (x1 (+ x w)) (y1 (+ y h)))
                 (dolist (clip clips)
                   (setf x0 (max x0 (first clip)) y0 (max y0 (second clip))
                         x1 (min x1 (third clip)) y1 (min y1 (fourth clip))))
                 (and (> x1 x0) (> y1 y0) (list x0 y0 (- x1 x0) (- y1 y0))))))
        (loop for item across items
              do (case (svref item 0)
                   ((:clip :layer)
                    (push (list (svref item 1) (svref item 2)
                                (+ (svref item 1) (svref item 3))
                                (+ (svref item 2) (svref item 4)))
                          clips))
                   ((:unclip :unlayer) (pop clips))
                   ;; (a scroll layer: CHECK-PAGE looks at pages as loaded,
                   ;; not scrolled)
                   ((:scroll :unscroll :scrollbar))
                   (:text
                    (let ((rect (visible-rect (svref item 1) (svref item 2) (svref item 3)
                                              (svref item 4)))
                          (text (subseq (svref item 5) (svref item 6) (svref item 7))))
                      (when (and rect (find-if-not #'ascii-whitespace-p text))
                        ;; the rectangle as laid out, and how much of it is visible
                        (format t "text ~D ~D ~D ~D ~D ~A~%"
                                (round (svref item 1)) (round (svref item 2))
                                (round (svref item 3)) (round (svref item 4))
                                (round (* 100 (/ (* (third rect) (fourth rect))
                                                 (max 1d0 (* (svref item 3) (svref item 4))))))
                                (substitute #\Space #\Newline text)))))
                   (:image
                    (when (visible-rect (svref item 1) (svref item 2) (svref item 3)
                                        (svref item 4))
                      (format t "image ~D ~D ~D ~D~%"
                              (round (svref item 1)) (round (svref item 2))
                              (round (svref item 3)) (round (svref item 4))))))))
      ;; text that -webkit-line-clamp leaves out (it is in Chrome's innerText)
      (clairn/layout:do-boxes (box viewport)
        (let ((text (getf (clairn/layout:box-plist box) :clamped-text)))
          (when text
            (format t "clamped ~A~%" (substitute #\Space #\Newline text)))))
      (clairn/dom:do-descendants (node (clairn/browser:page-document page))
        (when (and (clairn/dom:element-p node)
                   (string= (clairn/dom:element-local-name node) "a")
                   (clairn/dom:get-attribute node "href")
                   (clairn/dom:element-box node))
          (multiple-value-bind (x y w h) (clairn/layout:element-rect node)
            (when (and (plusp w) (plusp h))
              (format t "link ~D ~D ~D ~D ~A~%" (round x) (round y) (round w) (round h)
                      (clairn/dom:get-attribute node "href")))))))))
