;;;; Tests of vertical writing modes (writing-mode: vertical-rl and
;;;; vertical-lr).  SBCL only: the pages are laid out, which needs the fonts
;;;; of the host canvas.

(in-package :clairn.browser.tests)

#-(and clysm (not clysm-native))
(defun element-rect (browser id)
  "The left, top, width and height of the element ID, rounded to whole px."
  (let ((value (browser-js browser (format nil "(() => { const r = document.getElementById('~A').getBoundingClientRect(); return [r.left, r.top, r.width, r.height].map(Math.round).join(' '); })()" id))))
    (read-from-string (concatenate 'string "(" value ")"))))

#-(and clysm (not clysm-native))
(deftest vertical-writing-mode-blocks
  ;; 16px/20px: a fullwidth character is 16px tall, a line 20px wide
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif'>
<div id=rl style='writing-mode:vertical-rl;height:48px'><p id=p1 style='margin:0'>あいうえお</p><p id=p2 style='margin-block-start:10px;margin-block-end:0'>か</p></div>
<div id=lr style='writing-mode:vertical-lr'><p id=p3 style='margin:0'>あい</p><p id=p4 style='margin:0'>う</p></div>")))
    ;; vertical-rl: the lines go from right to left; the first paragraph
    ;; wraps after three characters (48px), in two lines
    (is-equal '(0 0 70 48) (element-rect browser "rl"))
    (is-equal '(30 0 40 48) (element-rect browser "p1"))
    ;; its margin-block-start is on the right
    (is-equal '(0 0 20 48) (element-rect browser "p2"))
    ;; vertical-lr: from left to right; the inline size shrinks to fit
    (is-equal '(0 48 40 32) (element-rect browser "lr"))
    (is-equal '(0 48 20 32) (element-rect browser "p3"))
    (is-equal '(20 48 20 32) (element-rect browser "p4"))))
