;;;; Tests of the spacing of Japanese text: text-spacing-trim,
;;;; text-autospace and font-feature-settings.  SBCL only: the pages are
;;;; laid out, which needs the fonts of the host canvas.

(defpackage :clairn-tests/browser/cjk-spacing
  (:use :cl :clairn.test)
  (:import-from :clairn-tests/browser/window #:browser-js #:open-test-browser)
  (:export #:span-box))

(in-package :clairn-tests/browser/cjk-spacing)

#-(and clysm (not clysm-native))
(defun span-box (browser id)
  "The left edge and the width of the element ID, rounded to 1/10 px."
  (let ((value (browser-js browser (format nil "(() => { const r = document.getElementById('~A').getBoundingClientRect(); return Math.round(r.left * 10) / 10 + ' ' + Math.round(r.width * 10) / 10; })()" id))))
    (let ((space (position #\Space value)))
      (list (read-from-string value t nil :end space)
            (read-from-string value t nil :start (1+ space))))))

#-(and clysm (not clysm-native))
(deftest text-spacing-trim-values
  ;; 16px: a fullwidth character is 16px wide, a trimmed one 8px
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif'>
<div style='width:172px'><span id=a>」「</span><span id=b style='text-spacing-trim:space-all'>」「</span></div>
<div style='width:172px;text-spacing-trim:trim-start'><span id=c>「あ」</span>ああああああああ<span id=d>「い」</span>う<br><span id=e>「え」</span></div>
<div style='width:172px;text-spacing-trim:space-first'><span id=f>「あ」</span>あああああああ<span id=g>「い」</span>う<br><span id=h>「え」</span></div>
<div style='width:172px'>ああああああああああ<span id=i>「い」</span></div>")))
    ;; normal: the closing bracket before the opening one is half-width
    (is-equal '(0 24) (span-box browser "a"))
    (is-equal '(32) (last (span-box browser "b")))
    ;; trim-start: at the start of every line
    (is-equal '(0 40) (span-box browser "c"))
    (is-equal '(0 40) (span-box browser "d"))
    (is-equal '(0 40) (span-box browser "e"))
    ;; space-first: only on a line after a soft wrap
    (is-equal '(0 48) (span-box browser "f"))
    (is-equal '(0 40) (span-box browser "g"))
    (is-equal '(0 48) (span-box browser "h"))
    ;; normal: not at the start of a line
    (is-equal '(0 48) (span-box browser "i"))))

#-(and clysm (not clysm-native))
(deftest text-autospace-values
  ;; 16px: 1/8 em is 2px; a fullwidth character is 16px wide
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif;text-autospace:normal'>
<div><span id=a>あ</span>A</div>
<div><span id=b>あ</span><span style='text-autospace:no-autospace'>A</span></div>
<div><span id=c>あ</span>、A</div>
<div><span id=d>あ</span>Ａ</div>
<div style='text-autospace:no-autospace'><span id=e>あ</span>A</div>
<div style='width:64px'><span id=f>ああああ</span>A</div>
<div style='width:64px'><span id=g>ああああAAA</span></div>")))
    ;; between an ideograph and a letter, also across elements
    (is-equal '(0 18) (span-box browser "a"))
    ;; not when one of the two has no-autospace
    (is-equal '(0 16) (span-box browser "b"))
    ;; not next to punctuation nor a fullwidth letter
    (is-equal '(0 16) (span-box browser "c"))
    (is-equal '(0 16) (span-box browser "d"))
    (is-equal '(0 16) (span-box browser "e"))
    ;; the space at the end of a line does not count for whether it fits
    (is-equal '(0 66) (span-box browser "f"))
    ;; and inside a text it goes where the line breaks
    (is-equal '(0 64) (span-box browser "g"))))

#-(and clysm (not clysm-native))
(deftest font-feature-palt
  ;; bold 16px Noto Sans CJK JP: palt narrows the kana and the punctuation
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:bold 16px/20px \"Noto Sans CJK JP\"'>
<div><span id=a style='font-feature-settings:\"palt\" 1'>「バグ」を、見つけて直す。（テスト）</span></div>
<div><span id=b>「バグ」を、見つけて直す。（テスト）</span></div>
<div><span id=c style='font-feature-settings:\"palt\"'>あいう、えお。</span></div>
<div><span id=d style='font-feature-settings:\"palt\" off, \"kern\" 0'>あいう、えお。</span></div>
<div><span id=e style='font-feature-settings:\"palt\" 2x'>あいう、えお。</span></div>")))
    (is-equal '(0 226.8) (span-box browser "a"))
    (is-equal '(0 278.4) (span-box browser "b"))
    (is-equal '(0 90.6) (span-box browser "c"))
    ;; off, and a value that is not valid
    (is-equal '(0 112) (span-box browser "d"))
    (is-equal '(0 112) (span-box browser "e"))))

#-(and clysm (not clysm-native))
(deftest text-autospace-placement
  ;; 16px: 1/8 em is 2px.  As Chrome, the space between two elements goes
  ;; at the end of the first when the last space was decided there (or
  ;; there was none), else at the start of the second: after an element
  ;; with no-autospace that held a letter
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif;text-autospace:normal'>
<div>あ<span id=a>A</span>い</div>
<div>い<span style='text-autospace:no-autospace'>B</span>う<span id=b>C</span></div>
<div>い<span style='text-autospace:no-autospace'>B</span>う<span id=c>C</span>え</div>
<div><span style='text-autospace:no-autospace'>い</span><span id=d>う</span>C</div>
<div style='width:50px'>い<span style='text-autospace:no-autospace'>B</span>う<span id=e>C</span></div>")))
    (let ((a (span-box browser "a")))
      (is-equal 18 (first a)))
    ;; the space before C is in its span
    (let ((b (span-box browser "b")) (c (span-box browser "c")))
      (is (< (abs (- (+ (first b) (second b)) (+ 16 10.5 16 2 10.2))) 0.3))
      (is (< (abs (- (second c) (second b) 2)) 0.3)))
    (is-equal '(16 18) (span-box browser "d"))
    ;; and it stays at the start of a line
    (is-equal 0 (first (span-box browser "e")))))

#-(and clysm (not clysm-native))
(deftest text-autospace-min-content
  ;; 16px: 1/8 em is 2px.  A word that may break anywhere: its widest
  ;; character with the space next to it
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif;text-autospace:normal'>
<div id=a style='width:min-content;word-break:break-all'>A約B</div>
<div id=b style='width:min-content;word-break:break-all;text-autospace:no-autospace'>A約B</div>")))
    (is-equal '(0 18) (span-box browser "a"))
    (is-equal '(0 16) (span-box browser "b"))))

#-(and clysm (not clysm-native))
(deftest kerning-in-range-rects
  ;; bold 16px Noto Sans CJK JP kerns す。 by -1.6px.  As Chrome, the
  ;; kerning is in the advance of す, also when 。 is set half-width
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:bold 16px/20px \"Noto Sans CJK JP\"'>
<div id=a>直す。（テスト）</div>
<div><span id=b>す。」</span></div>")))
    (flet ((char-width (i)
             (browser-js browser (format nil "(() => { const t = document.getElementById('a').firstChild; const r = document.createRange(); r.setStart(t, ~D); r.setEnd(t, ~D); return String(Math.round(r.getBoundingClientRect().width * 10) / 10); })()" i (1+ i)))))
      (is-equal "14.4" (char-width 1))
      (is-equal "16" (char-width 2)))
    (is-equal '(0 38.4) (span-box browser "b"))))

#-(and clysm (not clysm-native))
(deftest keep-all-keeps-ideographs-with-letters
  ;; word-break: keep-all: no break between ideographs and digits or
  ;; letters either (#185), but around an emoji and after punctuation
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif;text-autospace:no-autospace'>
<div id=a style='width:min-content;word-break:keep-all'>約2,896円</div>
<div id=b style='width:max-content'>約2,896円</div>
<div id=c style='width:min-content;word-break:keep-all'>漢字abc漢字</div>
<div id=d style='width:max-content'>漢字abc漢字</div>
<div id=e style='width:min-content;word-break:keep-all'>漢字😀漢字</div>
<div id=f style='width:min-content;word-break:keep-all'>漢字、漢字</div>")))
    (is-equal (span-box browser "b") (span-box browser "a"))
    (is-equal (span-box browser "d") (span-box browser "c"))
    (is-equal '(0 32) (span-box browser "e"))
    (is-equal '(0 48) (span-box browser "f"))))

#-(and clysm (not clysm-native))
(deftest hyphen-after-ideograph-breaks-after
  ;; a hyphen after an ideograph: no break before it, a break after it
  ;; before a letter but not before a digit (#200); as Chrome, after any
  ;; hyphen, before another one too
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif'>
<div style='width:min-content'>漢字-abc</div>
<div style='width:min-content;word-break:keep-all'>漢字-abc</div>
<div style='width:min-content'>漢字-123</div>
<div style='width:min-content'>xy--abc</div>
<div style='width:min-content'>xy -12</div>")))
    (is-equal "60 40 40 60 40"
              (browser-js browser "[...document.querySelectorAll('div')].map(d => d.offsetHeight).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest line-break-anywhere-starts-next-line-when-nothing-fits
  ;; line-break: anywhere: a long word after あああ in 52px fills the line,
  ;; but when not even its first character fits it starts the next line
  ;; (#183)
  (let ((browser (open-test-browser
                  "<meta charset=utf-8><html lang=ja><body style='margin:0;font:16px/20px sans-serif'>
<div style='width:52px;line-break:anywhere'>あああ<span id=a>abcdefghijkl</span></div>")))
    (is-equal "0 true" (browser-js browser "(() => { const r = document.getElementById('a').getClientRects()[0]; return Math.round(r.left) + ' ' + (r.top >= 15); })()"))))
