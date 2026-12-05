;;;; Tests of vertical writing modes (writing-mode: vertical-rl and
;;;; vertical-lr) and of pages and scroll containers scrolled from the right
;;;; (vertical-rl, direction: rtl).  SBCL only: the pages are laid out, which needs the fonts
;;;; of the host canvas.

(defpackage :clairn-tests/browser/writing-mode
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window #:+view-top+ #:browser-js #:open-test-browser #:press-key
                #:window-pixel)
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
(defparameter *vertical-text-page*
  "<!DOCTYPE html><html lang=ja><meta charset=utf-8><style>
body { margin: 0; font: 16px/20px sans-serif } div { margin: 0; outline: none }
#rl { writing-mode: vertical-rl; height: 80px } #lr { writing-mode: vertical-lr; height: 80px }
</style><div id=rl>あいうえおかきくけこ</div><div id=lr>さしすせそたちつてと</div>
<div id=en style='writing-mode: vertical-rl; height: 200px'>Latin text here</div>
<div id=kana style='writing-mode: vertical-lr'><span id=k>さしすせそ</span></div>
<script>
function rects(id, from, to) { const r = document.createRange(), t = document.getElementById(id).firstChild; r.setStart(t, from); r.setEnd(t, to); return [...r.getClientRects()].map(x => [x.left, x.top, x.width, x.height].map(Math.round).join(',')).join(' ') }
function bounds(id, from, to) { const r = document.createRange(), t = document.getElementById(id).firstChild; r.setStart(t, from); r.setEnd(t, to); const b = r.getBoundingClientRect(); return [b.left, b.top, b.width, b.height].map(Math.round).join(',') }
function at(x, y) { const c = document.caretPositionFromPoint(x, y), r = document.caretRangeFromPoint(x, y); return c.offsetNode.parentNode.id + c.offset + '/' + r.startContainer.parentNode.id + r.startOffset }
</script>"
  "Two lines of five characters in vertical-rl (from x 40 to the left) and
in vertical-lr (from x 0 to the right), Latin text turned in a column and
a line of kana as long as it is.")

#-(and clysm (not clysm-native))
(deftest vertical-text-rects-go-down-the-columns
  ;; the rectangles of a range in vertical lines go down the columns, as
  ;; wide as the text (24px, the line is 20px), one for each line; the
  ;; caret is across the column, of no height (values of Chrome)
  (let ((browser (open-test-browser *vertical-text-page*)))
    (is-equal "18,32,24,48 -2,0,24,32" (browser-js browser "rects('rl', 2, 7)"))
    (is-equal "-2,0,44,80" (browser-js browser "bounds('rl', 2, 7)"))
    (is-equal "-2,112,24,48 18,80,24,32" (browser-js browser "rects('lr', 2, 7)"))
    ;; (the wide characters are not kerned down a column: し is 16px)
    (is-equal "-2,96,24,16 -2,144,24,16" (browser-js browser "rects('lr', 1, 2) + ' ' + rects('lr', 4, 5)"))
    ;; (nor in the length of the line)
    (is-equal "80 80" (browser-js browser "[k.getBoundingClientRect().height, kana.getBoundingClientRect().height].map(h => Math.round(h * 10) / 10).join(' ')"))
    ;; Latin text, turned: as on a horizontal line
    (is-equal "-2,177,24,30" (browser-js browser "rects('en', 2, 7)"))
    (is-equal "18,0,24,0 18,48,24,0 -2,128,24,0 -2,188,24,0"
              (browser-js browser "[rects('rl', 0, 0), rects('rl', 3, 3), rects('lr', 3, 3), rects('en', 4, 4)].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest vertical-text-is-hit-down-the-columns
  ;; caretPositionFromPoint and caretRangeFromPoint measure the place in a
  ;; vertical line by the y; the line by the x (values of Chrome)
  (let ((browser (open-test-browser *vertical-text-page*)))
    (is-equal "rl0/rl0 rl2/rl2 rl3/rl3 rl6/rl6 rl7/rl7 rl5/rl5"
              (browser-js browser "[at(30, 5), at(30, 25), at(30, 41), at(10, 10), at(10, 30), at(39, 79)].join(' ')"))
    (is-equal "lr1/lr1 lr6/lr6 lr8/lr8 en1/en1 en3/en3 en15/en15"
              (browser-js browser "[at(5, 90), at(25, 90), at(25, 130), at(10, 170), at(10, 185), at(10, 300)].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest dragging-down-a-vertical-line-selects-its-text
  ;; a drag down a column selects its characters, highlighted down the
  ;; column; the caret of a vertical contenteditable is a line 1px high
  ;; across the column
  (let ((browser (open-test-browser *vertical-text-page*)))
    (clairn/browser:browser-event browser (list :mouse-down 30 (+ 5 +view-top+) 1))
    (clairn/browser:browser-event browser (list :mouse-move 30 (+ 41 +view-top+)))
    (clairn/browser:browser-event browser (list :mouse-up 30 (+ 41 +view-top+) 1))
    (is-equal "あいう 0 3" (browser-js browser "[getSelection(), getSelection().anchorOffset, getSelection().focusOffset].join(' ')"))
    ;; the highlight: in the column (on its side, out of the glyphs) to
    ;; the end of う, not below
    (is (/= #xFFFFFF (window-pixel browser 19 40)))
    (is-equal #xFFFFFF (window-pixel browser 19 56)))
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><html lang=ja><meta charset=utf-8><body style='margin:0;font:16px/20px sans-serif'><div id=e contenteditable style='writing-mode:vertical-rl;height:80px;outline:none;caret-color:red'>あいうえお</div>")))
    (browser-js browser "e.focus(); getSelection().collapse(e.firstChild, 2)")
    (clairn/browser::browser-run-loop browser)
    (is-equal #xFF0000 (window-pixel browser 2 32))
    (is (/= #xFF0000 (window-pixel browser 2 40)))))

(defparameter *rtl-page*
  "<!DOCTYPE html><html dir=rtl><meta charset=utf-8>
<style>body { font: 16px/20px sans-serif; margin: 0 } .r { display: flex } .r div { flex: none; width: 100px; height: 50px }</style>
<body><div class=r><div id=a>a</div><div id=b>b</div><div id=c>c</div><div id=d>d</div><div id=e>e</div><div id=f>f</div><div id=g>g</div><div id=h>h</div><div id=i>i</div><div id=j>j</div><div id=k>k</div><div id=l>l</div></div>
<div id=s style='overflow:auto;width:300px;height:100px'><div class=r><div id=sa>a</div><div id=sb>b</div><div id=sc>c</div><div id=sd>d</div><div id=se>e</div><div id=sf>f</div></div></div>"
  "Twelve boxes 100px wide from the right, 1200px in an 800px wide view,
and a scroll container of six.")

#-(and clysm (not clysm-native))
(deftest rtl-root-scrolls-to-the-left
  ;; the page of a horizontal rtl root grows to the left: scrollX is 0 at
  ;; its right and goes negative (as in Chrome)
  (let ((browser (open-test-browser *rtl-page*)))
    (is-equal "0 1200 0 700 -400" (browser-js browser "[scrollX, document.documentElement.scrollWidth, document.documentElement.scrollLeft, a.getBoundingClientRect().left, l.getBoundingClientRect().left].join(' ')"))
    (is-equal "-150 850 -400 0 -30 -30"
              (browser-js browser "[(scrollTo(-150,0), scrollX), a.getBoundingClientRect().left, (scrollTo(-100000,0), scrollX), (scrollTo(50,0), scrollX), (scrollBy(-30,0), scrollX), document.scrollingElement.scrollLeft].join(' ')"))
    ;; scrollIntoView: the inline start is the right edge
    (is-equal "-400 0,0 -200 -350 -300"
              (browser-js browser "[(scrollTo(0,0), l.scrollIntoView({inline:'start'}), scrollX), (() => { const r = l.getBoundingClientRect(); return r.left + ',' + r.top })(), (scrollTo(0,0), j.scrollIntoView({inline:'end'}), scrollX), (scrollTo(0,0), h.scrollIntoView({inline:'center'}), scrollX), (scrollTo(0,0), k.scrollIntoView({inline:'nearest'}), scrollX)].join(' ')"))
    ;; the user scrolls it between its left and right edges
    (browser-js browser "scrollTo(0,0)")
    (clairn/browser:browser-event browser '(:key :left))
    (clairn/browser/window::finish-user-scrolls browser)
    (clairn/browser:browser-event browser '(:key :left))
    (clairn/browser/window::finish-user-scrolls browser)
    (is-equal "-80" (browser-js browser "String(scrollX)"))
    (dotimes (i 3)
      (clairn/browser:browser-event browser '(:key :right))
      (clairn/browser/window::finish-user-scrolls browser))
    (is-equal "0" (browser-js browser "String(scrollX)"))))

#-(and clysm (not clysm-native))
(deftest body-direction-is-that-of-the-page
  ;; the root is laid out in the writing mode and direction of body (the
  ;; principal writing mode), and the page with it, as Chrome
  (let ((browser (open-test-browser
                  ;; (*RTL-PAGE* with dir=rtl on body instead of html)
                  (let* ((page (subseq *rtl-page* (length "<!DOCTYPE html><html dir=rtl>")))
                         (body (+ (search "<body>" page) (length "<body"))))
                    (concatenate 'string "<!DOCTYPE html><html>" (subseq page 0 body)
                                 " dir=rtl" (subseq page body))))))
    (is-equal "ltr 0 1200 700 -400"
              (browser-js browser "[getComputedStyle(document.documentElement).direction, scrollX, document.documentElement.scrollWidth, a.getBoundingClientRect().left, l.getBoundingClientRect().left].join(' ')"))
    (is-equal "-150 -400 -200 -300"
              (browser-js browser "[(scrollTo(-150,0), scrollX), (scrollTo(0,0), l.scrollIntoView({inline:'start'}), scrollX), (scrollTo(0,0), j.scrollIntoView({inline:'end'}), scrollX), (scrollTo(0,0), k.scrollIntoView({inline:'nearest'}), scrollX)].join(' ')")))
  ;; body's writing mode: the root (300px wide) is put at the right
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><html style='width:300px'><body style='margin:0;writing-mode:vertical-rl'><div style='width:2000px;height:10px'></div>")))
    (is-equal "horizontal-tb 500 300 564 -1200 2000 -500"
              (browser-js browser "(() => { const h = document.documentElement.getBoundingClientRect(), b = document.body.getBoundingClientRect(); return [getComputedStyle(document.documentElement).writingMode, h.left, h.width, h.height, b.left, document.scrollingElement.scrollWidth, (scrollTo(-500,0), scrollX)].join(' ') })()"))))

#-(and clysm (not clysm-native))
(deftest rtl-scroll-containers-scroll-from-the-right
  ;; an rtl scroll container is scrolled from its right edge (scrollLeft 0)
  ;; to the left (negative), as Chrome
  (let ((browser (open-test-browser *rtl-page*)))
    (is-equal "0 600 300 700 200" (browser-js browser "[s.scrollLeft, s.scrollWidth, s.clientWidth, sa.getBoundingClientRect().left, sf.getBoundingClientRect().left].join(' ')"))
    (is-equal "-100 800 -300 0" (browser-js browser "[(s.scrollLeft=-100, s.scrollLeft), sa.getBoundingClientRect().left, (s.scrollLeft=-10000, s.scrollLeft), (s.scrollLeft=50, s.scrollLeft)].join(' ')"))
    (is-equal "-300 700 -100" (browser-js browser "se.scrollIntoView({inline:'start'}), [s.scrollLeft, se.getBoundingClientRect().left, scrollX].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest vertical-rtl-scroll-containers-scroll-from-the-bottom
  ;; a vertical rtl scroll container is scrolled from its bottom edge
  ;; (scrollTop 0, where its inline axis starts) up (negative), as Chrome
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><body style='margin:0'><div id=s style='writing-mode:vertical-rl;direction:rtl;width:200px;height:200px;overflow:auto'><div id=t style='width:50px;height:1000px'></div></div>")))
    (is-equal "0 1000 -800 -800 0 -400 -100 -150"
              (browser-js browser "[s.scrollTop, s.scrollHeight, t.getBoundingClientRect().top, (t.scrollIntoView({inline:'end'}), s.scrollTop), (t.scrollIntoView({inline:'start'}), s.scrollTop), (t.scrollIntoView({inline:'center'}), s.scrollTop), (s.scrollTop=-100, s.scrollTop), (s.scrollBy(0,-50), s.scrollTop)].join(' ')"))
    (is-equal "-800 0" (browser-js browser "[(s.scrollTop=-5000, s.scrollTop), (s.scrollTop=300, s.scrollTop)].join(' ')"))
    ;; the user scrolls it up from its bottom edge, and back
    (clairn/browser:browser-event browser (list :mouse-move 100 (+ +view-top+ 100)))
    (clairn/browser:browser-event browser (list :wheel 0 -100))
    (clairn/browser/window::finish-user-scrolls browser)
    (is-equal "-100" (browser-js browser "String(s.scrollTop)"))
    (clairn/browser:browser-event browser (list :wheel 0 300))
    (clairn/browser/window::finish-user-scrolls browser)
    (is-equal "0" (browser-js browser "String(s.scrollTop)"))))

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

#-(and clysm (not clysm-native))
(deftest collapsed-range-at-a-wrap-has-both-places
  ;; a collapsed range where a line wraps between two characters has two
  ;; rectangles, the end of the line and the start of the next one (also
  ;; down a column); before a line break that is kept, the end of the
  ;; line only, and after it the start of the next line only (as Chrome)
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif'>
<div id=j style='width:48px'>あいうえお</div>
<div id=p style='width:48px;white-space:pre-wrap'>あい&#10;うえ</div>
<div id=v style='writing-mode:vertical-rl;height:48px'>あいうえお</div>")))
    (is-equal "48,0 0,20|32,40|0,60|18,130 -2,82"
              (browser-js browser "[['j',3],['p',2],['p',3],['v',3]].map(([id,o])=>{const r=document.createRange(); r.setStart(document.getElementById(id).firstChild,o); r.collapse(true);
return [...r.getClientRects()].map(q=>[q.left,q.top+2].map(Math.round).join(',')).join(' ')}).join('|')"))))

#-(and clysm (not clysm-native))
(deftest hit-testing-counts-letter-spacing
  ;; the places of the characters (where a point hits, where a collapsed
  ;; range is) count letter-spacing, down a vertical line (the turned
  ;; characters and the upright ones) and along a horizontal one
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif'>
<div id=v style='writing-mode:vertical-rl;height:400px;letter-spacing:10px'>あいabcう</div>
<div id=h style='letter-spacing:10px;position:absolute;left:200px;top:0'>あいabc</div>")))
    (is-equal "26 52 71|226 252 271|1 2 3|1 2 3"
              (browser-js browser "const pos = (id, o) => { const r = document.createRange(); r.setStart(document.getElementById(id).firstChild, o); r.collapse(true); return r.getClientRects()[0]; };
const v = document.getElementById('v').getBoundingClientRect();
[[1,2,3].map(o => Math.round(pos('v', o).top)).join(' '), [1,2,3].map(o => Math.round(pos('h', o).left)).join(' '),
 [30,45,80].map(y => document.caretPositionFromPoint(v.left + v.width / 2, y).offset).join(' '),
 [230,245,280].map(x => document.caretPositionFromPoint(x, 10).offset).join(' ')].join('|')"))))

#-(and clysm (not clysm-native))
(deftest arrow-keys-in-a-vertical-editing-host
  ;; as Chrome, in a vertical-rl editing host (four characters a line):
  ;; Up and Down go along the line, Left to the next line and Right to the
  ;; line before (from the first one: to the start, from the last one: to
  ;; the end), Home and End to the ends of the line
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif'>
<div id=e contenteditable style='writing-mode:vertical-rl;height:64px;width:200px'>あいうえおかきくけこさしすせそ</div>
<script>function at(o){getSelection().collapse(e.firstChild,o)} function sel(){const s=getSelection(); return s.anchorOffset+(s.isCollapsed?'':'-'+s.focusOffset)}</script>")))
    (browser-js browser "e.focus()")
    (flet ((keys (from &rest keys)
             (browser-js browser (format nil "at(~D)" from))
             (format nil "~{~A~^ ~}"
                     (loop for key in keys
                           collect (progn (if (consp key)
                                              (press-key browser (first key) :shift t)
                                              (press-key browser key))
                                          (browser-js browser "sel()"))))))
      (is-equal "6 5 4" (keys 5 :down :up :up))
      (is-equal "9 13 9 5" (keys 5 :left :left :right :right))
      (is-equal "4 8" (keys 6 :home :end))
      (is-equal "15" (keys 13 :left))
      (is-equal "0" (keys 1 :right))
      (is-equal "5-9" (keys 5 '(:left))))))

#-(and clysm (not clysm-native))
(deftest caret-of-an-empty-vertical-editing-host
  ;; as Chrome: the caret of an empty vertical editing host lies across the
  ;; middle of its first line, at the top, on the right in vertical-rl
  ;; (content 25 to 125: the line from 105 to 125) and on the left in
  ;; vertical-lr; it is 1px high
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif'>
<div id=f contenteditable style='writing-mode:vertical-rl;height:64px;width:100px;outline:none;margin:20px;padding:5px'></div>
<div id=g contenteditable style='writing-mode:vertical-lr;height:64px;width:100px;outline:none;margin:20px;padding:5px;position:absolute;left:200px;top:0'></div>")))
    (browser-js browser "f.focus()")
    (is (/= #xFFFFFF (window-pixel browser 115 25)))
    (is-equal #xFFFFFF (window-pixel browser 115 26))
    (is-equal #xFFFFFF (window-pixel browser 30 25))
    (browser-js browser "g.focus()")
    (is (/= #xFFFFFF (window-pixel browser 235 25)))
    (is-equal #xFFFFFF (window-pixel browser 235 26))))

#-(and clysm (not clysm-native))
(deftest composition-is-underlined-down-a-vertical-line
  ;; as Chrome: the text being composed in a vertical line is underlined
  ;; down the column, along the left edge of the text (the line from 80 to
  ;; 120, the text 46px wide across it: from 77), in vertical-rl and
  ;; vertical-lr (the line from 20 to 60: from 17)
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:32px/40px sans-serif'>
<div id=f contenteditable style='writing-mode:vertical-rl;height:300px;width:100px;outline:none;margin:20px;caret-color:transparent'>あ</div>
<div id=g contenteditable style='writing-mode:vertical-lr;height:300px;width:100px;outline:none;margin:20px;caret-color:transparent;position:absolute;left:200px;top:0'>あ</div>")))
    (flet ((compose (id)
             (browser-js browser (format nil "~A.focus(); getSelection().collapse(~:*~A.firstChild, 1)" id))
             (clairn/browser:browser-event browser (list :text-editing "かきく" 3 0))
             (clairn/browser::browser-run-loop browser)))
      (compose "f")
      (is-equal '(#xFFFFFF 0 #xFFFFFF)
                (loop for x from 76 to 78 collect (window-pixel browser x 100)))
      (compose "g")
      (is-equal '(#xFFFFFF 0 #xFFFFFF)
                (loop for x from 216 to 218 collect (window-pixel browser x 100))))))

#-(and clysm (not clysm-native))
(defparameter *vertical-fields-page*
  "<!DOCTYPE html><meta charset=utf-8><html lang=ja><body style='margin:8px;font:16px sans-serif'>
<style>input, textarea { font: 16px monospace }</style>
<input id=i style='writing-mode:vertical-rl' value=abcdefgh><textarea id=t style='writing-mode:vertical-rl'>abcdef&#10;ghij</textarea><textarea id=u style='writing-mode:vertical-lr'>abcdef&#10;ghij</textarea>"
  "A vertical text field and two vertical textareas (the values of Chrome
in the tests below).")

#-(and clysm (not clysm-native))
(deftest vertical-text-fields-are-laid-out-down
  ;; as Chrome: a vertical text field is as high as its size characters
  ;; and as wide as a line; a vertical textarea as high as its cols and as
  ;; wide as its rows; on a horizontal line they sit on their bottom edges
  (let ((browser (open-test-browser *vertical-fields-page*)))
    (is-equal '(8 21 30 169) (element-rect browser "i"))
    (is-equal '(38 8 54 182) (element-rect browser "t"))
    (is-equal '(92 8 54 182) (element-rect browser "u"))))

#-(and clysm (not clysm-native))
(deftest caret-and-clicks-in-vertical-text-fields
  ;; as Chrome: a click goes to the character nearest along the column of
  ;; the line it is on; the caret lies across the column, 1px high
  (let ((browser (open-test-browser *vertical-fields-page*)))
    (flet ((click (x y)
             (dolist (event (list (list :mouse-move x (+ y +view-top+))
                                  (list :mouse-down x (+ y +view-top+) 1 1)
                                  (list :mouse-up x (+ y +view-top+) 1 1)))
               (clairn/browser:browser-event browser event))
             (clairn/browser::browser-run-loop browser)))
      (click 22 60)
      (is-equal "4" (browser-js browser "i.selectionStart"))
      ;; the caret: across the column from 12 to 34, at y 57
      (is-equal '(#xFFFFFF 0 #xFFFFFF)
                (loop for y from 56 to 58 collect (window-pixel browser 33 y)))
      (click 75 50)
      (is-equal "5" (browser-js browser "t.selectionStart"))
      (click 48 50)
      (is-equal "11" (browser-js browser "t.selectionStart"))
      (click 100 50)
      (is-equal "5" (browser-js browser "u.selectionStart"))
      (click 125 50)
      (is-equal "11" (browser-js browser "u.selectionStart")))))

#-(and clysm (not clysm-native))
(deftest arrow-keys-in-vertical-text-fields
  ;; as Chrome (the values of Chrome): in a vertical text field Up and
  ;; Down go along the column and Left and Right to the column before or
  ;; after (vertical-rl: Left to the next one), Home and End to the ends of
  ;; the column (a textarea of 4 characters a column)
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:8px'>
<style>input, textarea { font: 16px monospace }</style>
<input id=i style='writing-mode:vertical-rl' value=abcdefgh><textarea id=t style='writing-mode:vertical-rl;height:60px'>abcdefghijkl&#10;mnop</textarea><textarea id=u style='writing-mode:vertical-lr'>abcdef&#10;ghij</textarea>")))
    (flet ((keys (id from &rest keys)
             (browser-js browser (format nil "~A.focus(); ~:*~A.setSelectionRange(~D, ~:*~D)" id from))
             (format nil "~{~A~^ ~}"
                     (loop for key in keys
                           collect (progn (press-key browser key)
                                          (browser-js browser (format nil "~A.selectionStart" id)))))))
      (is-equal "4 3 2 8 0" (keys "i" 3 :down :up :up :left :right))
      (is-equal "9 15 9 10 12 7" (keys "t" 2 :left :left :right :down :end :home))
      (is-equal "9 2 3" (keys "u" 2 :right :left :down)))))

#-(and clysm (not clysm-native))
(deftest caret-of-an-empty-horizontal-editing-host
  ;; as Chrome: an empty editing host is a line high (40px here) and its
  ;; caret, as high as the font (ascent and descent), is in the middle of
  ;; the line; margins still collapse through the host (10px after it)
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><body style='margin:0;font:16px sans-serif'>
<p style='margin:0 0 10px'>x</p><div id=f contenteditable style='outline:none;line-height:40px'></div><p id=n style='margin:10px 0 0'>y</p>")))
    (is-equal "[40,50]" (browser-js browser "JSON.stringify([f.offsetHeight, n.offsetTop - f.offsetTop])"))
    (browser-js browser "f.focus()")
    (let* ((top (read-from-string (browser-js browser "f.offsetTop")))
           (caret (loop for y from top below (+ top 40)
                        when (/= #xFFFFFF (window-pixel browser 0 y)) collect (- y top))))
      (is (and caret (<= 7 (first caret) 9) (<= 30 (car (last caret)) 32))))))

(defparameter *sideways-page*
  "<!DOCTYPE html><html lang=en><meta charset=utf-8><body style='margin:0;font:16px/20px sans-serif'>
<div id=lr style='writing-mode:sideways-lr;height:100px'><span id=a>abcde fghij klmno</span></div>
<div id=s style='writing-mode:sideways-lr;width:200px;height:200px;overflow:auto;position:absolute;left:300px;top:0'><div id=t style='width:50px;height:1000px'></div></div>
<div id=rl style='writing-mode:sideways-rl;height:100px;position:absolute;left:150px;top:0'><span id=b>abcde fghij</span></div>
<script>
function rects(id, s, e) { const r = document.createRange(); const n = document.getElementById(id).firstChild; r.setStart(n, s); r.setEnd(n, e); return [...r.getClientRects()].map(q => [q.left, q.top, q.width, q.height].map(Math.round).join(',')).join(' '); }
function at(x, y) { const p = document.caretPositionFromPoint(x, y); return p.offsetNode.parentNode.id + p.offset; }
</script>"
  "Three lines in sideways-lr (from x 0 to the right, each going up from
y 100), two in sideways-rl (from x 190 to the left, going down) and a
sideways-lr scroll container.")

#-(and clysm (not clysm-native))
(deftest sideways-lr-text-goes-up-the-columns
  ;; sideways-lr: the lines go up, from the left to the right; the
  ;; rectangles, the hit tests and the scroll from the bottom are those of
  ;; Chrome
  (let ((browser (open-test-browser *sideways-page*)))
    (is-equal "-2,73,24,27 -2,27,24,54 -2,100,24,0 148,9,24,28"
              (browser-js browser "[rects('a', 0, 3), rects('a', 2, 9), rects('a', 0, 0), rects('b', 1, 4)].join(' ')"))
    (is-equal "a1 a4 a15 b1 b3"
              (browser-js browser "[at(10, 95), at(10, 60), at(30, 70), at(160, 10), at(160, 30)].join(' ')"))
    ;; its scroll container is scrolled from its bottom edge up
    (is-equal "0 1000 -800 -100 0"
              (browser-js browser "[s.scrollTop, s.scrollHeight, t.getBoundingClientRect().top, (s.scrollTop=-100, s.scrollTop), (s.scrollTop=50, s.scrollTop)].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest caret-and-keys-in-sideways-text-fields
  ;; as Chrome (its values): in sideways-lr Up goes to the end of the line
  ;; and Down to its start, Left and Right across the lines; a click past
  ;; the end of a line goes before its line break
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:8px'>
<style>input, textarea { font: 16px monospace }</style>
<input id=i style='writing-mode:sideways-lr' value=abcdefgh><textarea id=t style='writing-mode:sideways-lr;height:60px'>abcdefghijkl&#10;mnop</textarea><textarea id=u style='writing-mode:sideways-rl'>abcdef&#10;ghij</textarea>
<div id=e contenteditable style='writing-mode:sideways-lr;height:64px;width:200px;font:16px/20px monospace'>abcd efgh ijkl mnop</div>")))
    (flet ((keys (id from &rest keys)
             (browser-js browser (format nil "~A.focus(); ~:*~A.setSelectionRange(~D, ~:*~D)" id from))
             (format nil "~{~A~^ ~}"
                     (loop for key in keys
                           collect (progn (press-key browser key)
                                          (browser-js browser (format nil "~A.selectionStart" id))))))
           (click (x y)
             (dolist (event (list (list :mouse-move x (+ y +view-top+))
                                  (list :mouse-down x (+ y +view-top+) 1 1)
                                  (list :mouse-up x (+ y +view-top+) 1 1)))
               (clairn/browser:browser-event browser event))
             (clairn/browser::browser-run-loop browser)
             (browser-js browser "document.activeElement.id + document.activeElement.selectionStart")))
      (is-equal "2 3 4 0 8" (keys "i" 3 :down :up :up :left :right))
      (is-equal "0 0 9 8 12 7" (keys "t" 2 :left :left :right :down :end :home))
      (is-equal "0 9 10" (keys "u" 2 :right :left :down))
      (is-equal "i8 t5 t1 t12 t8 u7 u0"
                (format nil "~{~A~^ ~}"
                        (loop for (x y) in '((22 24) (45 144) (45 179) (70 144) (70 179) (100 14) (125 14))
                              collect (click x y))))
      ;; the editing host: four characters a line
      (browser-js browser "e.focus(); getSelection().collapse(e.firstChild, 2)")
      (is-equal "3 2 1 6 1 0 5"
                (format nil "~{~A~^ ~}"
                        (loop for key in '(:up :down :down :right :left :home :end)
                              collect (progn (press-key browser key)
                                             (browser-js browser "String(getSelection().focusOffset)"))))))))

#-(and clysm (not clysm-native))
(deftest buttons-and-selects-are-laid-out-down
  ;; a button and a drop-down list in a vertical writing mode are laid out
  ;; down their column (the sizes of Chrome); the arrow of the list is at
  ;; the end of its line and points to where the lines go
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:0;font:16px sans-serif'>
<button id=b style='writing-mode:vertical-rl'>Push me</button><select id=v style='writing-mode:vertical-rl'><option>One</option></select><select id=l style='writing-mode:vertical-lr'><option>One</option></select>
<script>function r(e) { const q = e.getBoundingClientRect(); return [q.left, q.top, q.width, q.height].map(Math.round).join(','); }</script>")))
    (is-equal "0,0,21,69 21,13,19,48 40,13,19,48" (browser-js browser "[r(b), r(v), r(l)].join(' ')"))
    (flet ((dark-columns (x0 y)
             ;; the columns of the dark pixels of row Y of the list at X0
             (loop for x from (+ x0 2) below (+ x0 17)
                   when (< (logand (window-pixel browser x y) #xFF) #x80) collect (- x x0))))
      ;; (the middle of the arrow is 9.5px above the bottom, y 51.5)
      (let ((middle (dark-columns 21 51)) (above (dark-columns 21 48)))
        (is (and middle above (< (first middle) (first above)))))
      (let ((middle (dark-columns 40 51)) (above (dark-columns 40 48)))
        (is (and middle above (> (car (last middle)) (car (last above)))))))))

#-(and clysm (not clysm-native))
(deftest textareas-show-a-resize-handle
  ;; a textarea (resize: both in the UA sheet) and a box with resize and an
  ;; overflow that clips have the handle of Chrome in the bottom right
  ;; corner of their padding box: two diagonal lines of gray pixels; none
  ;; with resize: none
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:0;font:16px sans-serif'>
<textarea id=a>abc</textarea><br><textarea id=n style='resize:none'>abc</textarea><br><div id=d style='resize:both;overflow:auto;width:60px;height:30px;border:1px solid'>div</div>
<script>function r(e) { const q = e.getBoundingClientRect(); return [q.left, q.top, q.width, q.height].map(Math.round).join(','); }</script>")))
    (is-equal "0,0,155,44 0,49,155,44 0,98,62,32"
              (browser-js browser "[r(a), r(n), r(d)].join(' ')"))
    (flet ((dark-p (x y) (< (logand (window-pixel browser x y) #xFF) #x80)))
      ;; (the inner corner of the textarea at 154, 43: the long line from
      ;; 151, 34 down to the left, the short one from 151, 38)
      (is (and (dark-p 151 34) (dark-p 145 40) (dark-p 151 38) (dark-p 149 40)))
      (is (not (dark-p 150 34)))
      (is (not (or (dark-p 151 83) (dark-p 145 89))))
      (is (and (dark-p 58 120) (dark-p 52 126))))))

#-(and clysm (not clysm-native))
(deftest drop-down-lists-look-like-chrome
  ;; as Chrome: a drop-down list that the page does not decorate is white
  ;; (not its buttonface background-color); one with a background keeps it,
  ;; even buttonface (an author value equal to that of the UA sheet); right
  ;; to left, the arrow is at the left; the corners are whole pixels, not
  ;; anti-aliased
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:0;font:16px sans-serif'>
<div><select id=a style='display:block;width:100px'><option></select></div>
<div><select id=b style='display:block;width:100px;background-color:yellow'><option>x</select></div>
<div><select id=c style='display:block;width:100px' dir=rtl><option></select></div>
<div><select id=d style='display:block;width:100px;background-color:buttonface'><option></select></div>
<script>function r(e) { const q = e.getBoundingClientRect(); return [q.left, q.top, q.width, q.height].map(Math.round).join(','); }</script>")))
    (is-equal "0,0,100,19 0,19,100,19 0,38,100,19 0,57,100,19"
              (browser-js browser "[r(a), r(b), r(c), r(d)].join(' ')"))
    (is-equal #xFFFFFF (logand (window-pixel browser 50 9) #xFFFFFF))
    (is-equal #xFFFF00 (logand (window-pixel browser 50 28) #xFFFFFF))
    (is-equal #xEFEFEF (logand (window-pixel browser 50 66) #xFFFFFF))
    ;; (Chrome's pixels: 0, 0 and 1, 1 white, 1, 0 and 0, 1 the line's #767676)
    (is-equal '(#xFFFFFF #xFFFFFF #x767676 #x767676 #xFFFFFF #xFFFFFF)
              (mapcar (lambda (p) (logand (window-pixel browser (car p) (cdr p)) #xFFFFFF))
                      '((0 . 0) (1 . 1) (1 . 0) (0 . 1) (99 . 0) (98 . 1))))
    (flet ((dark-p (x y) (< (logand (window-pixel browser x y) #xFF) #x80)))
      (is (loop for x from 4 below 16 thereis (dark-p x 47)))
      (is (not (loop for x from 84 below 96 thereis (dark-p x 47))))
      (is (loop for x from 84 below 96 thereis (dark-p x 9)))
      ;; the dark columns of the arrow: as Chrome's, its middle is 9px from
      ;; the right edge, 8px from the left one when right to left
      (flet ((columns (top)
               ;; (inside the border)
               (loop for x from 2 below 98
                     when (loop for y from (+ top 2) below (+ top 17) thereis (dark-p x y))
                       collect x)))
        (is-equal '(87 . 94) (let ((c (columns 0))) (cons (first c) (car (last c)))))
        (is-equal '(4 . 11) (let ((c (columns 38))) (cons (first c) (car (last c)))))))))

#-(and clysm (not clysm-native))
(deftest dragging-the-resize-handle-resizes-the-box
  ;; as Chrome: the border box grows as much as the pointer moved, in the
  ;; axes of resize, and the inline style gets the width and the height
  ;; (155x44 dragged by 50, 25: "width: 199px; height: 63px;", 205x69); a
  ;; mousedown canceled by the page does not begin it
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:0;font:16px sans-serif'>
<textarea id=a>abc</textarea><br><textarea id=v style='resize:vertical'>abc</textarea><br><textarea id=c onmousedown='event.preventDefault()'>abc</textarea>
<script>function r(e) { const q = e.getBoundingClientRect(); return [q.left, q.top, q.width, q.height].map(Math.round).join(','); }</script>")))
    (flet ((drag (x y dx dy)
             (let ((y (+ +view-top+ y)))
               (clairn/browser:browser-event browser (list :mouse-down x y 1))
               (clairn/browser:browser-event browser (list :mouse-move (+ x dx) (+ y dy)))
               (clairn/browser:browser-event browser (list :mouse-up (+ x dx) (+ y dy) 1)))))
      (drag 148 37 50 25)
      (is-equal "width: 199px; height: 63px;|0,0,205,69"
                (browser-js browser "a.getAttribute('style') + '|' + r(a)"))
      ;; (v is now at 0, 74)
      (drag 148 111 50 25)
      (is-equal "resize: vertical; height: 63px;|0,74,155,69" (browser-js browser "v.getAttribute('style') + '|' + r(v)"))
      (drag 148 185 50 25)
      (is-equal "null" (browser-js browser "String(c.getAttribute('style'))"))
      ;; a press elsewhere in the box does not resize it
      (drag 100 10 50 25)
      (is-equal "0,0,205,69" (browser-js browser "r(a)")))))

#-(and clysm (not clysm-native))
(deftest the-pointer-takes-the-shape-of-what-is-under-it
  ;; as Chrome's SelectCursor: the arrows of a resize handle's directions
  ;; (se-resize, ns-resize for resize: vertical, sw-resize right to left);
  ;; else the cursor property; auto: the I-beam on text and in a text
  ;; control, the arrow elsewhere
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:0;font:16px sans-serif'>
<textarea id=a>abc</textarea><br><textarea id=v style='resize:vertical'>abc</textarea><br><textarea id=r dir=rtl>abc</textarea>
<div style='cursor:pointer;width:100px'>link</div><div style='width:300px;height:20px'>text</div><div style='cursor:vertical-text;height:20px'></div>"))
        (shapes '()))
    (let ((real (fdefinition 'clairn/platform:set-pointer-shape)))
      (unwind-protect
           (progn
             (setf (fdefinition 'clairn/platform:set-pointer-shape)
                   (lambda (shape) (push shape shapes)))
             (flet ((shape-at (x y)
                      (setf shapes '())
                      (clairn/browser:browser-event
                       browser (list :mouse-move x (+ +view-top+ y)))
                      (first shapes)))
               ;; (the textareas are 155x44 at y 0, 49 and 98)
               (is-equal :se-resize (shape-at 148 37))
               (is-equal :text (shape-at 50 20))
               (is-equal :ns-resize (shape-at 148 86))
               (is-equal :sw-resize (shape-at 6 135))
               (is-equal :pointer (shape-at 10 155))
               (is-equal :text (shape-at 10 175))
               (is-equal :default (shape-at 200 175))
               (is-equal :text (shape-at 200 195))
               ;; (holding the handle keeps the shape it has)
               (clairn/browser:browser-event browser (list :mouse-down 148 (+ +view-top+ 37) 1))
               (is-equal nil (shape-at 160 50))
               (clairn/browser:browser-event browser (list :mouse-up 160 (+ +view-top+ 50) 1))))
        (setf (fdefinition 'clairn/platform:set-pointer-shape) real)))))

#-(and clysm (not clysm-native))
(deftest points-out-of-vertical-text-find-it-down-the-blocks
  ;; as Chrome: a point out of the text goes down the blocks by their block
  ;; direction (the horizontal body: by the y) into a vertical one, then
  ;; past its last line (to the left in vertical-rl, to the right in
  ;; vertical-lr) is the end of that line, before its first line the start;
  ;; the fragments (24px) of lines 20px apart reach into the next line,
  ;; whose line box has the point; caretPositionFromPoint,
  ;; caretRangeFromPoint and a click agree (values of Chrome)
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:0;font:16px/20px sans-serif'>
<div id=rl style='writing-mode:vertical-rl;height:100px;width:200px;margin:20px'>abcdefghij klmnop qrstu</div>
<div id=lr style='writing-mode:vertical-lr;height:100px;width:200px;margin:20px'>abcdefghij klmnop qrstu</div>
<script>
function at(x, y) { const p = document.caretPositionFromPoint(x, y), r = document.caretRangeFromPoint(x, y); return p.offsetNode.parentNode.id + p.offset + (r.startContainer == p.offsetNode && r.startOffset == p.offset ? '' : '!'); }
function all(points) { return points.map(([x, y]) => at(x, y)).join(' '); }
</script>")))
    ;; (the lines of rl are from x 220 to the left, of lr from x 20 to the
    ;; right: abcdefghij, klmnop, qrstu at 0, 11 and 18)
    (is-equal "rl23 rl23 rl23 rl0 rl4 lr23 lr18 lr23"
              (browser-js browser "all([[100, 60], [10, 60], [5, 5], [250, 60], [215, 60], [100, 125], [60, 125], [215, 125]])"))
    (is-equal "lr7 lr23 lr0 lr17 lr23 lr23"
              (browser-js browser "all([[40, 200], [235, 200], [10, 200], [40, 330], [215, 330], [235, 290]])"))
    (flet ((click-at (x y)
             (clairn/browser:browser-event browser (list :mouse-down x (+ +view-top+ y) 1 1))
             (clairn/browser:browser-event browser (list :mouse-up x (+ +view-top+ y) 1))
             (browser-js browser "getSelection().anchorNode.parentNode.id + getSelection().anchorOffset")))
      (is-equal "rl23" (click-at 10 60))
      (is-equal "lr23" (click-at 235 290))
      (is-equal "rl0" (click-at 250 60)))))

#-(and clysm (not clysm-native))
(deftest points-before-the-first-line-are-its-start
  ;; as Chrome on Linux: a point before the line box of the first line (in
  ;; the padding, or out of the element) is the start of that line, in
  ;; horizontal and vertical lines; one in the leading of a line is placed
  ;; in that line by its x (values of Chrome)
  (let ((browser (open-test-browser
                  "<!DOCTYPE html><meta charset=utf-8><body style='margin:0;font:16px/40px sans-serif'>
<div id=h style='width:100px;margin:20px;padding-top:10px'>abcdefghij klmnop qrstu</div>
<div id=v style='writing-mode:vertical-rl;height:100px;margin:20px'>abcdefghij klmnop qrstu</div>
<script>
function at(x, y) { const p = document.caretPositionFromPoint(x, y); return p.offsetNode.parentNode.id + p.offset; }
function all(points) { return points.map(([x, y]) => at(x, y)).join(' '); }
</script>")))
    ;; (the lines of h are from y 30, 40px apart; v is at y 170)
    (is-equal "h0 h0 h4 h15 h15 h23"
              (browser-js browser "all([[60, 5], [60, 25], [60, 32], [60, 72], [60, 78], [60, 112]])"))
    (is-equal "v0 v0 v15"
              (browser-js browser "all([[790, 200], [700, 200], [70, 210]])"))))
