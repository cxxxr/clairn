;;;; Tests of right-to-left text: the dir attribute, direction, the
;;;; logical properties and the placement of right-to-left lines.
;;;; SBCL only: the pages are laid out, which needs the fonts of the host
;;;; canvas, and Node (scripts/test-clysm) has none.

(defpackage :clairn-tests/browser/bidi
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window #:browser-js #:open-test-browser))

(in-package :clairn-tests/browser/bidi)

#-(and clysm (not clysm-native))
(defun computed (browser id property)
  (browser-js browser (format nil "getComputedStyle(document.getElementById('~A')).~A"
                              id property)))

#-(and clysm (not clysm-native))
(deftest logical-properties-follow-direction
  (let ((browser (open-test-browser
                  "<meta charset=utf-8>
<div id=a dir=rtl style='margin-inline-start:30px;padding-inline-end:7px;border-inline-start:3px solid red'></div>
<div id=b style='direction:rtl;margin-left:5px;margin-inline-start:30px'>x</div>
<div id=c style='direction:rtl;margin-inline-start:30px;margin-right:5px'>x</div>
<div id=d style='margin-inline:1px 2px'></div>
<ul id=u dir=rtl><li>a</li></ul>")))
    (is-equal "30px" (computed browser "a" "marginRight"))
    (is-equal "0px" (computed browser "a" "marginLeft"))
    (is-equal "7px" (computed browser "a" "paddingLeft"))
    (is-equal "3px" (computed browser "a" "borderRightWidth"))
    ;; the later declaration wins, logical or physical
    (is-equal "5px" (computed browser "b" "marginLeft"))
    (is-equal "30px" (computed browser "b" "marginRight"))
    (is-equal "5px" (computed browser "c" "marginRight"))
    (is-equal "1px" (computed browser "d" "marginLeft"))
    (is-equal "2px" (computed browser "d" "marginRight"))
    ;; the list indent of the UA sheet is on the start side
    (is-equal "40px" (computed browser "u" "paddingRight"))
    (is-equal "0px" (computed browser "u" "paddingLeft"))))

#-(and clysm (not clysm-native))
(deftest dir-auto-takes-the-first-strong-character
  (let ((browser (open-test-browser
                  "<meta charset=utf-8>
<p id=a dir=auto>שלום abc</p><p id=b dir=auto>abc שלום</p>
<p id=c dir=auto>123 <span dir=ltr>abc</span> שלום</p>
<bdi id=d>שלום</bdi><span id=e dir=auto>123</span>
<div dir=rtl><span id=f>x</span></div><p id=g dir=RTL>x</p>")))
    (is-equal "rtl" (computed browser "a" "direction"))
    (is-equal "ltr" (computed browser "b" "direction"))
    ;; an element with its own dir is skipped
    (is-equal "rtl" (computed browser "c" "direction"))
    (is-equal "rtl" (computed browser "d" "direction"))
    (is-equal "ltr" (computed browser "e" "direction"))
    (is-equal "rtl" (computed browser "f" "direction"))
    (is-equal "rtl" (computed browser "g" "direction"))
    (is-equal "isolate" (computed browser "a" "unicodeBidi"))
    (is-equal "6" (browser-js browser "document.querySelectorAll(':dir(rtl)').length"))
    (is-equal "true" (browser-js browser "f.matches(':dir(rtl)') && b.matches(':dir(ltr)')"))))

#-(and clysm (not clysm-native))
(defun left-of (browser id)
  (browser-js browser (format nil "Math.round(document.getElementById('~A').getBoundingClientRect().left)" id)))

#-(and clysm (not clysm-native))
(deftest right-to-left-boxes-start-on-the-right
  ;; (the viewport is 800 wide)
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><body style='margin:0' dir=rtl>
<div id=a style='width:100px;height:5px;margin-left:30px'></div>
<div style='width:400px'><div id=b style='float:inline-start;width:50px;height:5px'></div></div>
<div style='display:flex;width:300px'><div id=c style='width:50px;height:5px'></div><div id=d style='width:60px;height:5px'></div></div>
<table style='width:300px;border-spacing:0'><tr><td id=e style='padding:0'>a</td><td id=f style='padding:0'>b</td></tr></table>
<p style='width:300px'><span id=g>abc</span> <span id=h>שלום</span></p>")))
    ;; an over-constrained block is against the right edge
    (is-equal "700" (left-of browser "a"))
    (is-equal "750" (left-of browser "b"))
    ;; a flex row, table columns and the text of a line run from the right
    (is-equal "750" (left-of browser "c"))
    (is-equal "690" (left-of browser "d"))
    (is (< (parse-integer (left-of browser "f")) (parse-integer (left-of browser "e"))))
    (is (< (parse-integer (left-of browser "h")) (parse-integer (left-of browser "g"))))))

#-(and clysm (not clysm-native))
(deftest absolute-box-in-right-to-left-line-starts-on-the-right
  ;; the static position of an absolutely positioned box in a right-to-left
  ;; line is where its right edge goes: at the right end of an empty line,
  ;; and left of the text before it
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><body style='margin:0;font:16px sans-serif'>
<div dir=rtl style='width:300px;position:relative'><span id=a style='position:absolute;top:0'>A2</span>text</div>
<p dir=rtl style='width:300px;position:relative'>שלום <span id=b style='position:absolute'>ABS</span> עולם</p>
<div style='width:300px;position:relative;text-align:right'>abc<span id=c style='position:absolute'>R</span></div>")))
    (flet ((edge (id side)
             (parse-integer
              (browser-js browser
                          (format nil "String(Math.round(document.getElementById('~A').getBoundingClientRect().~A))"
                                  id side)))))
      (is-equal 300 (edge "a" "right"))
      (is (< 230 (edge "b" "right") 290))
      ;; (an aligned line moves the static position with it)
      (is-equal 300 (edge "c" "left")))))
