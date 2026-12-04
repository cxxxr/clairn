;;;; Tests of vertical writing modes (writing-mode: vertical-rl and
;;;; vertical-lr).  SBCL only: the pages are laid out, which needs the fonts
;;;; of the host canvas.

(defpackage :clairn-tests/browser/writing-mode
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window #:browser-js #:open-test-browser)
  (:import-from :clairn/paint/paint)
  (:import-from :clairn/platform))

(in-package :clairn-tests/browser/writing-mode)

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

#-(and clysm (not clysm-native))
(defparameter *vertical-rl-page*
  "<!DOCTYPE html><html lang=ja style='writing-mode:vertical-rl'><meta charset=utf-8>
<style>body { font: 16px/20px sans-serif; margin: 0 } p { margin: 0; block-size: 100px }</style>
<body><p id=a>一</p><p id=b>二</p><p id=c>三</p><p id=d>四</p><p id=e>五</p><p id=f>六</p><p id=g>七</p><p id=h>八</p><p id=i>九</p><p id=j>十</p><p id=k>十一</p><p id=l>十二</p>"
  "Twelve columns 100px wide from the right, 1200px in an 800px wide view.")

#-(and clysm (not clysm-native))
(deftest vertical-rl-root-scrolls-to-the-left
  ;; the page of a vertical-rl root grows to the left: scrollX is 0 at its
  ;; right and goes negative (as in Chrome)
  (let ((browser (open-test-browser *vertical-rl-page*)))
    (is-equal "0 1200 0" (browser-js browser "[scrollX, document.documentElement.scrollWidth, document.documentElement.scrollLeft].join(' ')"))
    (is-equal "-150 850 -400 0 -30 -30"
              (browser-js browser "[(scrollTo(-150,0), scrollX), document.getElementById('a').getBoundingClientRect().left, (scrollTo(-100000,0), scrollX), (scrollTo(50,0), scrollX), (scrollBy(-30,0), scrollX), document.scrollingElement.scrollLeft].join(' ')"))
    ;; scrollIntoView puts the block-start (right) edge at the right of the view
    (is-equal "-400 700" (browser-js browser "scrollTo(0,0), document.getElementById('e').scrollIntoView(), [scrollX, document.getElementById('e').getBoundingClientRect().left].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest vertical-rl-scroll-anchoring-is-across
  ;; in a vertical writing mode the scroll anchor keeps its place across
  ;; (the block axis): a column growing before it scrolls the page left
  (let ((browser (open-test-browser *vertical-rl-page*)))
    (is-equal "-600 800" (browser-js browser "scrollTo(-400,0), document.getElementById('b').style.blockSize='300px', [scrollX, document.getElementById('d').getBoundingClientRect().left].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest vertical-scroll-containers-scroll-along-the-block-axis
  ;; a vertical-rl scroll container is scrolled from its right edge
  ;; (scrollLeft 0) to the left (negative), and its anchor keeps its place
  ;; across; a vertical-lr one from its left edge (as Chrome)
  (let ((browser (open-test-browser "<!DOCTYPE html><html lang=ja><meta charset=utf-8><style>
body { font: 16px/20px sans-serif; margin: 0 }
#s { writing-mode: vertical-rl; overflow: auto; width: 300px; height: 200px }
#t { writing-mode: vertical-lr; overflow: auto; width: 300px; height: 200px }
p { margin: 0; block-size: 100px }
</style><div id=s><p id=a>一</p><p id=b>二</p><p id=c>三</p><p id=d>四</p><p id=e>五</p><p id=f>六</p></div>
<div id=t><p id=ta>一</p><p id=tb>二</p><p id=tc>三</p><p id=td>四</p><p id=te>五</p><p id=tf>六</p></div>")))
    (is-equal "0 600 300 200 -300" (browser-js browser "[s.scrollLeft, s.scrollWidth, s.clientWidth, a.getBoundingClientRect().left, f.getBoundingClientRect().left].join(' ')"))
    (is-equal "-100 -300 0 -120 320" (browser-js browser "[(s.scrollLeft=-100, s.scrollLeft), (s.scrollLeft=-10000, s.scrollLeft), (s.scrollLeft=50, s.scrollLeft), (s.scrollTo(-120,0), s.scrollLeft), a.getBoundingClientRect().left].join(' ')"))
    (is-equal "-350 100" (browser-js browser "s.scrollLeft=-200, b.style.blockSize='250px', [s.scrollLeft, d.getBoundingClientRect().left].join(' ')"))
    (is-equal "100 600 -100" (browser-js browser "[(t.scrollLeft=100, t.scrollLeft), t.scrollWidth, ta.getBoundingClientRect().left].join(' ')"))
    (is-equal "100 150" (browser-js browser "tb.style.blockSize='150px', [t.scrollLeft, tc.getBoundingClientRect().left].join(' ')"))
    (is-equal "-450 0 100" (browser-js browser "s.scrollLeft=0, e.scrollIntoView(), [s.scrollLeft, scrollX, e.getBoundingClientRect().left].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest text-combine-upright-sets-short-runs-of-numbers-in-1em
  ;; text-combine-upright: digits N: in a vertical line a run of at most N
  ;; ASCII digits is set across the line in 1em (as all would set it);
  ;; a longer run stays sideways
  (let ((browser (open-test-browser "<!DOCTYPE html><html lang=ja><meta charset=utf-8>
<style>body { font: 16px sans-serif; margin: 0 } div { writing-mode: vertical-rl; height: 300px; float: left }</style>
<div style='text-combine-upright: digits'>令和<span id=a>12</span>年<span id=b>3</span>月<span id=c>2024</span>日</div>
<div style='text-combine-upright: digits 4'>令和<span id=d>2024</span>日<span id=e>12345</span><span id=f>第1a99号</span></div>")))
    (is-equal "16 16 36 16 44 73"
              (browser-js browser "['a','b','c','d','e','f'].map((id) => Math.round(document.getElementById(id).getBoundingClientRect().height)).join(' ')"))
    (is-equal "digits 2|digits 4|none|all"
              (browser-js browser "(() => { const d = document.createElement('div'); const v = []; for (const s of ['digits', 'digits 4', 'digits 5', 'all']) { d.style.textCombineUpright = ''; d.style.textCombineUpright = s; document.body.append(d); v.push(getComputedStyle(d).textCombineUpright); } return v.join('|'); })()"))))

#-(and clysm (not clysm-native))
(deftest upright-punctuation-is-set-half-width-next-to-other
  ;; text-orientation: upright advances each character 1em, but fullwidth
  ;; punctuation next to other punctuation is set in half of it (as Chrome)
  (let ((browser (open-test-browser "<!DOCTYPE html><html lang=ja><meta charset=utf-8>
<style>body { font: 16px sans-serif; margin: 0 } div { writing-mode: vertical-rl; text-orientation: upright; height: 300px }</style>
<div><span id=a>、。</span><span id=b>縦」、</span></div>")))
    (is-equal "24 40"
              (browser-js browser "['a','b'].map((id) => Math.round(document.getElementById(id).getBoundingClientRect().height)).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest vertical-lines-use-the-vertical-forms-of-the-font
  ;; a vertical line draws brackets, the long vowel mark and the comma in
  ;; the vertical forms of the font (vert) when it has them: the brackets
  ;; then stand upright instead of being turned
  (let ((font (clairn/platform:open-font '(:sans-serif) 16 400 nil)))
    (when (clairn/paint/paint::vertical-form-p font #\「)
      (is (clairn/paint/paint::upright-char-p #\「 :mixed font))
      (is (clairn/paint/paint::upright-char-p #\ー :mixed font))
      (is (clairn/paint/paint::vertical-form-p font #\、))
      (is (not (clairn/paint/paint::vertical-form-p font #\縦)))
      (is (not (clairn/paint/paint::upright-char-p #\a :mixed font))))
    ;; without the font, the brackets are turned
    (is (not (clairn/paint/paint::upright-char-p #\「 :mixed)))
    (is (clairn/paint/paint::upright-char-p #\あ :mixed))))
