;;;; Tests of web fonts (src/browser/fonts.lisp and the fonts of the
;;;; platform): faces with a unicode-range.

(defpackage :clairn.fonts.tests
  (:use :cl :clairn.test))

(in-package :clairn.fonts.tests)

;;; Two tiny TrueType fonts (made by a script): each character is a box
;;; of its advance.  A: U+E000 and U+E001, 1 em wide; B: U+E001, 1/2 em.
(defparameter +font-a+
  "AAEAAAAKAIAAAwAgT1MvMlPgcr8AAACsAAAAVmNtYXDgFOA8AAABBAAAADRnbHlmDGEMYAAAATgAAABEaGVhZGL7Q6EAAAF8AAAANmhoZWEHCgMkAAABtAAAACRobXR4CcQAlgAAAdgAAAAMbG9jYQARACIAAAHkAAAACG1heHAABQAGAAAB7AAAACBuYW1lAAYAAAAAAgwAAAAGcG9zdP+fADIAAAIUAAAAIAABAfQBkAAFAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABub25lAADgAP//AyD/OAAAAyAAyAAAAAAAAAAAAAAAAAABAAMAAQAAAAwABAAoAAAABgAEAAEAAuAA4AH//wAA4ADgAf//IAEgAQABAAAAAAAAAAEAMgAAA7YCvAADAAABAQEBADIAAAOEAAAAAAK8AAD9RAABADIAAAO2ArwAAwAAAQEBAQAyAAADhAAAAAACvAAA/UQAAQAAAAEAAAAAAABfDzz1AAAD6AAAAAAAAAAAAAAAAAAAAAAAAAAAA+gCvAAAAAgAAgAAAAAAAAABAAADIP84AAAD6AAAAAAD6AABAAAAAAAAAAAAAAAAAAAAAwH0ADID6AAyA+gAMgAAAAAAEQAiAAEAAAADAAQAAQAAAAAAAgAAAAAAAAAAAAAAAAAAAAAAAAAAAAYAAAADAAAAAAAA/5wAMgAAAAAAAAAAAAAAAAAAAAAAAAAA")

(defparameter +font-b+
  "AAEAAAAKAIAAAwAgT1MvMlPgcr8AAACsAAAAVmNtYXAADOA0AAABBAAAACxnbHlmA74EugAAATAAAAAiaGVhZGEHQ6EAAAFUAAAANmhoZWEFFgEvAAABjAAAACRobXR4A+gAZAAAAbAAAAAIbG9jYQARAAAAAAG4AAAABm1heHAABAAGAAABwAAAACBuYW1lAAYAAAAAAeAAAAAGcG9zdP+fADIAAAHoAAAAIAABAfQBkAAFAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABub25lAADgAP//AyD/OAAAAyAAyAAAAAAAAAAAAAAAAAABAAMAAQAAAAwABAAgAAAABAAEAAEAAOAB//8AAOAB//8gAAABAAAAAAABADIAAAHCArwAAwAAAQEBAQAyAAABkAAAAAACvAAA/UQAAAABAAAAAQAAAAAAAF8PPPUAAAPoAAAAAAAAAAAAAAAAAAAAAAAAAAAB9AK8AAAACAACAAAAAAAAAAEAAAMg/zgAAAH0AAAAAAH0AAEAAAAAAAAAAAAAAAAAAAACAfQAMgH0ADIAAAAAABEAAAABAAAAAgAEAAEAAAAAAAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAGAAAAAwAAAAAAAP+cADIAAAAAAAAAAAAAAAAAAAAAAAAAAA==")

(defun font-face-rule (family font range &optional (tag ""))
  (format nil "@font-face{font-family:~A;src:url(data:font/ttf;~Abase64,~A) format('truetype');unicode-range:~A}"
          family tag font range))

#-clysm
(deftest web-fonts-with-a-unicode-range
  ;; a face whose unicode-range leaves out ASCII was never loaded (icon
  ;; fonts in the private use area, the subsets of CJK families); the
  ;; faces of a family are chosen character by character by their range,
  ;; and a face for characters the page does not use is not fetched
  (let ((browser (clairn.browser.tests::open-test-browser
                  (concatenate
                   'string
                   "<style>"
                   (font-face-rule "T" +font-a+ "U+E000")
                   (font-face-rule "T" +font-b+ "U+E001")
                   (font-face-rule "T" +font-b+ "U+E100-E1FF" "unused=1;")
                   (font-face-rule "Icon" +font-a+ "U+E000-F8FF")
                   "body{margin:0;font-size:40px}</style>"
                   "<span id=s style='font-family:T'>&#xE000;&#xE001;</span><br>"
                   "<span id=t style='font-family:T'>&#xE001;</span><br>"
                   "<span id=u style='font-family:Icon,sans-serif'>&#xE000;&#xE000;</span>"))))
    (is-equal "60 20 80"
              (clairn.browser.tests::browser-js
               browser "[s, t, u].map(e => Math.round(e.getBoundingClientRect().width)).join(' ')"))
    (is (notany (lambda (key) (search "unused=1" (first key)))
                clairn.browser::*registered-fonts*))))

#-clysm
(deftest emoji-sequences-are-one-glyph
  ;; ZWJ sequences, VS16, keycaps, skin tones, flags and tag sequences are
  ;; shaped by the color emoji font into one glyph, as wide as one emoji,
  ;; and a line does not break inside them; U+2764 without VS16 is text
  (when (clairn.platform::emoji-char
         (clairn.platform::open-font '("sans-serif") 16d0 400 nil) #x1F600)
    (let ((browser (clairn.browser.tests::open-test-browser
                    (concatenate
                     'string
                     "<body style='margin:0;font:16px sans-serif'>"
                     "<span>&#x1F600;</span><br>"
                     "<span>&#x1F468;&#x200D;&#x1F469;&#x200D;&#x1F467;</span><br>"
                     "<span>&#x2764;&#xFE0F;&#x200D;&#x1F525;</span><br>"
                     "<span>&#x2764;&#xFE0F;</span><br>"
                     "<span>1&#xFE0F;&#x20E3;</span><br>"
                     "<span>&#x1F44D;&#x1F3FD;</span><br>"
                     "<span>&#x1F1EF;&#x1F1F5;</span><br>"
                     "<span>&#x1F3F4;&#xE0067;&#xE0062;&#xE0065;&#xE006E;&#xE0067;&#xE007F;</span>"
                     "<div id=narrow style='width:1px'>&#x1F468;&#x200D;&#x1F469;&#x200D;&#x1F467;"
                     "&#x1F44D;&#x1F3FD;&#x1F1EF;&#x1F1F5;</div>"
                     "<span id=heart>&#x2764;</span>"))))
      (let ((widths (clairn.browser.tests::browser-js
                     browser "[...document.querySelectorAll('br + span, body > span:first-child')].map(e => Math.round(e.getBoundingClientRect().width)).join(' ')"))
            (lines (clairn.browser.tests::browser-js
                    browser "Math.round(narrow.getBoundingClientRect().height / document.querySelector('span').getBoundingClientRect().height)"))
            (heart (clairn.browser.tests::browser-js
                    browser "heart.getBoundingClientRect().width < document.querySelector('span').getBoundingClientRect().width")))
        (is (= 1 (length (remove-duplicates (clairn.util:split-string widths #\Space)
                                            :test #'string=))))
        (is-equal 8 (length (clairn.util:split-string widths #\Space)))
        (is-equal "3" lines)
        (is-equal "true" heart)))))
