;;;; Quirks mode: what a document without a doctype lays out differently.

(defpackage :clairn-tests/browser/quirks
  (:use :cl :clairn/test)
  (:import-from :clairn/browser)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout)
  (:import-from :clairn/util))

(in-package :clairn-tests/browser/quirks)

#-(and clysm (not clysm-native))
(defun quirks-box-height (element)
  (round (clairn/layout:box-height (clairn/dom:element-box element))))

;; (text needs the canvas of the Electron shell on clysm: scripts/layout-diff
;; --clysm checks tests/layout/block/quirks-fill-*.html there)
#-(and clysm (not clysm-native))
(deftest quirks-html-and-body-fill-the-viewport
  ;; the html element fills the viewport (less its margins) and body fills
  ;; the content box of html (less its own margins)
  (let* ((page (clairn/browser:load-page
                "data:text/html,<html style='margin:5px 0 7px;padding:3px'><body><div>x</div>"
                :width 800 :height 600))
         (document (clairn/browser:page-document page)))
    (clairn/browser:layout-page page)
    (is-equal 588 (quirks-box-height (clairn/dom:document-element document)))
    (is-equal 566 (quirks-box-height (clairn/dom:document-body document))))
  ;; not with a doctype, nor for a floating body
  (dolist (source '("<!DOCTYPE html><body><div>x</div>"
                    "<body style='float:left'><div>x</div>"))
    (let* ((page (clairn/browser:load-page (clairn/util:concat "data:text/html," source)
                                           :width 800 :height 600))
           (document (clairn/browser:page-document page)))
      (clairn/browser:layout-page page)
      (is (< (quirks-box-height (clairn/dom:document-body document)) 100)))))
