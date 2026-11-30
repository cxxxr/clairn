;;;; Tests of right-to-left text: the dir attribute, direction, the
;;;; logical properties and the placement of right-to-left lines.

(in-package :clairn.browser.tests)

(defun computed (browser id property)
  (browser-js browser (format nil "getComputedStyle(document.getElementById('~A')).~A"
                              id property)))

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
