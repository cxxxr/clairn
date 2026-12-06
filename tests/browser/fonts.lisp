;;;; Tests of web fonts (src/browser/fonts.lisp and the fonts of the
;;;; platform): faces with a unicode-range.

(defpackage :clairn-tests/browser/fonts
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/browser/window)
  (:import-from :clairn/browser/fonts)
  (:import-from :clairn/platform)
  (:import-from :clairn/util))

(in-package :clairn-tests/browser/fonts)

;;; Two tiny TrueType fonts (made by a script): each character is a box
;;; of its advance.  A: U+E000 and U+E001, 1 em wide; B: U+E001, 1/2 em.
(defparameter +font-a+
  "AAEAAAAKAIAAAwAgT1MvMlPgcr8AAACsAAAAVmNtYXDgFOA8AAABBAAAADRnbHlmDGEMYAAAATgAAABEaGVhZGL7Q6EAAAF8AAAANmhoZWEHCgMkAAABtAAAACRobXR4CcQAlgAAAdgAAAAMbG9jYQARACIAAAHkAAAACG1heHAABQAGAAAB7AAAACBuYW1lAAYAAAAAAgwAAAAGcG9zdP+fADIAAAIUAAAAIAABAfQBkAAFAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABub25lAADgAP//AyD/OAAAAyAAyAAAAAAAAAAAAAAAAAABAAMAAQAAAAwABAAoAAAABgAEAAEAAuAA4AH//wAA4ADgAf//IAEgAQABAAAAAAAAAAEAMgAAA7YCvAADAAABAQEBADIAAAOEAAAAAAK8AAD9RAABADIAAAO2ArwAAwAAAQEBAQAyAAADhAAAAAACvAAA/UQAAQAAAAEAAAAAAABfDzz1AAAD6AAAAAAAAAAAAAAAAAAAAAAAAAAAA+gCvAAAAAgAAgAAAAAAAAABAAADIP84AAAD6AAAAAAD6AABAAAAAAAAAAAAAAAAAAAAAwH0ADID6AAyA+gAMgAAAAAAEQAiAAEAAAADAAQAAQAAAAAAAgAAAAAAAAAAAAAAAAAAAAAAAAAAAAYAAAADAAAAAAAA/5wAMgAAAAAAAAAAAAAAAAAAAAAAAAAA")

(defparameter +font-b+
  "AAEAAAAKAIAAAwAgT1MvMlPgcr8AAACsAAAAVmNtYXAADOA0AAABBAAAACxnbHlmA74EugAAATAAAAAiaGVhZGEHQ6EAAAFUAAAANmhoZWEFFgEvAAABjAAAACRobXR4A+gAZAAAAbAAAAAIbG9jYQARAAAAAAG4AAAABm1heHAABAAGAAABwAAAACBuYW1lAAYAAAAAAeAAAAAGcG9zdP+fADIAAAHoAAAAIAABAfQBkAAFAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABub25lAADgAP//AyD/OAAAAyAAyAAAAAAAAAAAAAAAAAABAAMAAQAAAAwABAAgAAAABAAEAAEAAOAB//8AAOAB//8gAAABAAAAAAABADIAAAHCArwAAwAAAQEBAQAyAAABkAAAAAACvAAA/UQAAAABAAAAAQAAAAAAAF8PPPUAAAPoAAAAAAAAAAAAAAAAAAAAAAAAAAAB9AK8AAAACAACAAAAAAAAAAEAAAMg/zgAAAH0AAAAAAH0AAEAAAAAAAAAAAAAAAAAAAACAfQAMgH0ADIAAAAAABEAAAABAAAAAgAEAAEAAAAAAAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAGAAAAAwAAAAAAAP+cADIAAAAAAAAAAAAAAAAAAAAAAAAAAA==")

(defun font-face-rule (family font range &optional (tag ""))
  (format nil "@font-face{font-family:~A;src:url(data:font/ttf;~Abase64,~A) format('truetype');unicode-range:~A}"
          family tag font range))

#-(and clysm (not clysm-native))
(deftest web-fonts-with-a-unicode-range
  ;; a face whose unicode-range leaves out ASCII was never loaded (icon
  ;; fonts in the private use area, the subsets of CJK families); the
  ;; faces of a family are chosen character by character by their range,
  ;; and a face for characters the page does not use is not fetched
  (let ((browser (clairn-tests/browser/window::open-test-browser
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
              (clairn-tests/browser/window::browser-js
               browser "[s, t, u].map(e => Math.round(e.getBoundingClientRect().width)).join(' ')"))
    (is (notany (lambda (key) (search "unused=1" (first key)))
                clairn/browser/fonts::*registered-fonts*))))

#-(and clysm (not clysm-native))
(deftest web-fonts-not-for-text-not-shown
  ;; the text under display: none (a script, a hidden element) loads no
  ;; face, as in Chrome (a page with megabytes of data in a script spent
  ;; its time noting the characters of it)
  (let ((browser (clairn-tests/browser/window::open-test-browser
                  (concatenate
                   'string
                   "<style>"
                   (font-face-rule "T" +font-a+ "U+E000")
                   (font-face-rule "T" +font-b+ "U+E100-E1FF" "hidden=1;")
                   "body{margin:0;font-size:40px;font-family:T}</style>"
                   "<span id=s>&#xE000;</span>"
                   "<div style='display:none'>&#xE100;</div>"
                   ;; (no character reference in a script: the character)
                   "<script type=application/json>\"" (string (code-char #xE101))
                   "\"</script>"))))
    (is-equal "40"
              (clairn-tests/browser/window::browser-js
               browser "String(Math.round(s.getBoundingClientRect().width))"))
    (is (notany (lambda (key) (search "hidden=1" (first key)))
                clairn/browser/fonts::*registered-fonts*))))

#-(and clysm (not clysm-native))
(deftest emoji-sequences-are-one-glyph
  ;; ZWJ sequences, VS16, keycaps, skin tones, flags and tag sequences are
  ;; shaped by the color emoji font into one glyph, as wide as one emoji,
  ;; and a line does not break inside them; U+2764 without VS16 is text
  (when (clairn/platform/sbcl-font::emoji-char
         (clairn/platform::open-font '("sans-serif") 16d0 400 nil) #x1F600)
    (let ((browser (clairn-tests/browser/window::open-test-browser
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
      (let ((widths (clairn-tests/browser/window::browser-js
                     browser "[...document.querySelectorAll('br + span, body > span:first-child')].map(e => Math.round(e.getBoundingClientRect().width)).join(' ')"))
            (lines (clairn-tests/browser/window::browser-js
                    browser "Math.round(narrow.getBoundingClientRect().height / document.querySelector('span').getBoundingClientRect().height)"))
            (heart (clairn-tests/browser/window::browser-js
                    browser "heart.getBoundingClientRect().width < document.querySelector('span').getBoundingClientRect().width")))
        (is (= 1 (length (remove-duplicates (clairn/util:split-string widths #\Space)
                                            :test #'string=))))
        (is-equal 8 (length (clairn/util:split-string widths #\Space)))
        (is-equal "3" lines)
        (is-equal "true" heart)))))

#-(and clysm (not clysm-native))
(deftest web-font-size-adjust
  ;; size-adjust of @font-face scales the glyphs of the face (and not
  ;; font-size: em units stay)
  (let ((browser (clairn-tests/browser/window::open-test-browser
                  (concatenate
                   'string
                   "<style>"
                   (format nil "@font-face{font-family:H;src:url(data:font/ttf;base64,~A) format('truetype');size-adjust:50%}" +font-a+)
                   "body{margin:0;font-size:40px}</style>"
                   "<span id=s style='font-family:H'>&#xE000;&#xE000;</span>"
                   "<div id=d style='font-family:H;width:1em'></div>"))))
    (is-equal "40 40"
              (clairn-tests/browser/window::browser-js
               browser "[s, d].map(e => Math.round(e.getBoundingClientRect().width)).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest ch-unit-is-the-advance-of-zero
  ;; ch is the advance of "0" in the first font of the element that has it
  ;; (Z has no "0": sans-serif's), not half an em
  (let ((browser (clairn-tests/browser/window::open-test-browser
                  (concatenate
                   'string
                   "<style>"
                   (font-face-rule "Z" +font-b+ "U+E001")
                   "body{margin:0}</style>"
                   "<div id=a style='font:16px Z,sans-serif;width:10ch'></div>"
                   "<span id=b style='font:16px sans-serif'>0000000000</span><br>"
                   "<div id=c style='font:bold 24px monospace;width:4ch'></div>"
                   "<span id=d style='font:bold 24px monospace'>0000</span>"))))
    (is-equal "true true"
              (clairn-tests/browser/window::browser-js
               browser "[[a, b], [c, d]].map(([x, y]) => Math.abs(x.getBoundingClientRect().width - y.getBoundingClientRect().width) < 0.1).join(' ')"))))

;;; A variable font (made by a script): U+E000 is a box 1/2 em wide at
;;; wght 400 and opsz 10, 1 em at wght 900, 1/4 em at opsz 40.
(defparameter +font-variable+
  "AAEAAAAMAIAAAwBAT1MvMiD3MTgAAAFIAAAAYGNtYXAADOBTAAABsAAAADRmdmFy7J7eEQAAAvwAAAA4Z2x5Zk0WZIAAAAHsAAAAMGd2YXK5NUtQAAADNAAAAEhoZWFkL2+b1AAAAMwAAAA2aGhlYQUWAS4AAAEEAAAAJGhtdHgB9AAAAAABqAAAAAZsb2NhABgADAAAAeQAAAAGbWF4cAAEAAYAAAEoAAAAIG5hbWVg0/wOAAACHAAAALRwb3N0cH4DYgAAAtAAAAAqAAEAAAABAACf/VkbXw889QADA+gAAAAA5zKsHAAAAADnMqwcAAAAAAH0ArwAAAADAAIAAAAAAAAAAQAAAyD/OAAAAfQAAAAAAfQAAQAAAAAAAAAAAAAAAAAAAAEAAQAAAAIABAABAAAAAAACAAAAAAAAAAAAAAAAAAAAAAADAfQBkAAFAAQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAA/Pz8/AADgAOAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAAAH0AAAAAAAAAAAAAgAAAAMAAAAUAAMAAQAAABQABAAgAAAABAAEAAEAAOAA//8AAOAA//8gAQABAAAAAAAAAAwAGAAAAAEAAAAAAfQCvAADAAAxESERAfQCvP1EAAEAAAAAAfQCvAADAAAxESERAfQCvP1EAAAACABmAAEAAAAAAAEAAQAAAAEAAAAAAAIABwABAAEAAAAAAQAABgAIAAEAAAAAAQEADAAOAAMAAQQJAAEAAgAaAAMAAQQJAAIADgAcAAMAAQQJAQAADAAqAAMAAQQJAQEAGAA2VlJlZ3VsYXJXZWlnaHRPcHRpY2FsIHNpemUAVgBSAGUAZwB1AGwAYQByAFcAZQBpAGcAaAB0AE8AcAB0AGkAYwBhAGwAIABzAGkAegBlAAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAgAAAQIDYm94AAAAAQAAABAAAgACABQAAAAMd2dodABkAAABkAAAA4QAAAAAAQBvcHN6AAoAAAAKAAAAKAAAAAABAQABAAAAAgAAAAAAGgACAAAAAAAaAAAAAAAXgAIAFAAMgABAAAAAAAyAAAAAQAAAgUEB9AH0gEAB9IGHgUH/Bv8GgED/BoGHAA==")

#-(and clysm (not clysm-native))
(deftest variable-font-weight-and-optical-size
  ;; the wght axis takes font-weight (within the font-weight of the
  ;; @font-face, any weight without it), the opsz axis the font size
  ;; (font-optical-sizing: auto), with size-adjust
  (let ((browser (clairn-tests/browser/window::open-test-browser
                  (concatenate
                   'string
                   "<style>"
                   (format nil "@font-face{font-family:V;src:url(data:font/ttf;base64,~A);font-weight:100 700}" +font-variable+)
                   (format nil "@font-face{font-family:N;src:url(data:font/ttf;base64,~A)}" +font-variable+)
                   (format nil "@font-face{font-family:W;src:url(data:font/ttf;base64,~A);size-adjust:50%}" +font-variable+)
                   "body{margin:0}span{font-family:V}</style>"
                   "<span style='font-size:10px'>&#xE000;</span>"
                   "<span style='font-size:10px;font-weight:900'>&#xE000;</span>"
                   "<span style='font-size:10px;font-weight:900;font-family:N'>&#xE000;</span>"
                   "<span style='font-size:40px'>&#xE000;</span>"
                   "<span style='font-size:40px;font-family:W'>&#xE000;</span>"))))
    (is-equal "5.0 8.0 10.0 10.0 8.3"
              (clairn-tests/browser/window::browser-js
               browser "[...document.querySelectorAll('span')].map(e => e.getBoundingClientRect().width.toFixed(1)).join(' ')"))))

;;; A variable font with more axes (made by a script): U+E000 is a box 1/2
;;; em wide at wght 400, opsz 10, wdth 100 and TEST 0; wght 900 adds 1/2
;;; em, opsz 40 takes 1/4 em, wdth 200 adds 1/4 em and wdth 50 takes 1/8
;;; em, TEST 100 adds 3/2 em.  Ascent 0.8 em, descent 0.2 em.
(defparameter +font-variable-axes+
  "AAEAAAAMAIAAAwBAT1MvMiThM9AAAAFIAAAAYGNtYXAADOBTAAABsAAAADRmdmFyugyn2gAAA0gAAABgZ2x5Zk0WZIAAAAHsAAAAMGd2YXIwmbsAAAADqAAAAJRoZWFkL2+rtgAAAMwAAAA2aGhlYQUWAS4AAAEEAAAAJGhtdHgB9AAAAAABqAAAAAZsb2NhABgADAAAAeQAAAAGbWF4cAAEAAYAAAEoAAAAIG5hbWU3sf0vAAACHAAAAP9wb3N0cH4DYgAAAxwAAAAqAAEAAAABAABgyL0oXw889QADA+gAAAAA5zK0DQAAAADnMrQNAAAAAAH0ArwAAAADAAIAAAAAAAAAAQAAAyD/OAAAAfQAAAAAAfQAAQAAAAAAAAAAAAAAAAAAAAEAAQAAAAIABAABAAAAAAACAAAAAAAAAAAAAAAAAAAAAAAEAfQBkAAFAAQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAA/Pz8/AEDgAOAAAyD/OAAAAyAAyAAAAAAAAAAAAAAAAAAAACAAAAH0AAAAAAAAAAAAAgAAAAMAAAAUAAMAAQAAABQABAAgAAAABAAEAAEAAOAA//8AAOAA//8gAQABAAAAAAAAAAwAGAAAAAEAAAAAAfQCvAADAAAxESERAfQCvP1EAAEAAAAAAfQCvAADAAAxESERAfQCvP1EAAAADACWAAEAAAAAAAEAAQAAAAEAAAAAAAIABwABAAEAAAAAAQAABgAIAAEAAAAAAQEADAAOAAEAAAAAAQIABQAaAAEAAAAAAQMABAAfAAMAAQQJAAEAAgAjAAMAAQQJAAIADgAlAAMAAQQJAQAADAAzAAMAAQQJAQEAGAA/AAMAAQQJAQIACgBXAAMAAQQJAQMACABhVlJlZ3VsYXJXZWlnaHRPcHRpY2FsIHNpemVXaWR0aFRlc3QAVgBSAGUAZwB1AGwAYQByAFcAZQBpAGcAaAB0AE8AcAB0AGkAYwBhAGwAIABzAGkAegBlAFcAaQBkAHQAaABUAGUAcwB0AAACAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAIAAAECA2JveAAAAAEAAAAQAAIABAAUAAAAFHdnaHQAZAAAAZAAAAOEAAAAAAEAb3BzegAKAAAACgAAACgAAAAAAQF3ZHRoADIAAABkAAAAyAAAAAABAlRFU1QAAAAAAAAAAABkAAAAAAEDAAEAAAAEAAAAAAAaAAIAAAAAABoAAAAAAD2ABQBAAAyAAEAAAAAAAAAAAAyAAAAAQAAAAAAAAAyAAAAAAABAAAAAAAiAAAAAAADAAAAAAAyAAAAAAAAAAEAAAIFBAfQB9IBAAfSBh4FB/wb/BoBA/waBh4FBAPoA+oBAAPqBh4EDg4MAg4GHgUEF3AXcgEAF3IGHAA==")

;;; The same with MVAR: at wght 900 the typo ascender is 1 em and the
;;; descender 0.3 em.  +FONT-VARIABLE-MVAR+ uses the typo metrics
;;; (USE_TYPO_METRICS), +FONT-VARIABLE-MVAR-HHEA+ those of hhea.
(defparameter +font-variable-mvar+
  "AAEAAAANAIAAAwBQTVZBUhGmJrIAAANYAAAAUE9TLzIk4TRQAAABWAAAAGBjbWFwAAzgUwAAAcAAAAA0ZnZhcroMp9oAAAOoAAAAYGdseWZNFmSAAAAB/AAAADBndmFyMJm7AAAABAgAAACUaGVhZC9vq7YAAADcAAAANmhoZWEFFgEuAAABFAAAACRobXR4AfQAAAAAAbgAAAAGbG9jYQAYAAwAAAH0AAAABm1heHAABAAGAAABOAAAACBuYW1lN7H9LwAAAiwAAAD/cG9zdHB+A2IAAAMsAAAAKgABAAAAAQAA8CUoWl8PPPUAAwPoAAAAAOcytA0AAAAA5zK0DQAAAAAB9AK8AAAAAwACAAAAAAAAAAEAAAMg/zgAAAH0AAAAAAH0AAEAAAAAAAAAAAAAAAAAAAABAAEAAAACAAQAAQAAAAAAAgAAAAAAAAAAAAAAAAAAAAAABAH0AZAABQAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAEAAAAAAAAAAAAAAAPz8/PwDA4ADgAAMg/zgAAAMgAMgAAAAAAAAAAAAAAAAAAAAgAAAB9AAAAAAAAAAAAAIAAAADAAAAFAADAAEAAAAUAAQAIAAAAAQABAABAADgAP//AADgAP//IAEAAQAAAAAAAAAMABgAAAABAAAAAAH0ArwAAwAAMREhEQH0Arz9RAABAAAAAAH0ArwAAwAAMREhEQH0Arz9RAAAAAwAlgABAAAAAAABAAEAAAABAAAAAAACAAcAAQABAAAAAAEAAAYACAABAAAAAAEBAAwADgABAAAAAAECAAUAGgABAAAAAAEDAAQAHwADAAEECQABAAIAIwADAAEECQACAA4AJQADAAEECQEAAAwAMwADAAEECQEBABgAPwADAAEECQECAAoAVwADAAEECQEDAAgAYVZSZWd1bGFyV2VpZ2h0T3B0aWNhbCBzaXplV2lkdGhUZXN0AFYAUgBlAGcAdQBsAGEAcgBXAGUAaQBnAGgAdABPAHAAdABpAGMAYQBsACAAcwBpAHoAZQBXAGkAZAB0AGgAVABlAHMAdAAAAgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAABAgNib3gAAAABAAAAAAAIAAIAHGhhc2MAAAAAaGRzYwAAAAEAAQAAAAwAAQAAACgABAABAABAAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAIAAQABAAAAyP+cAAEAAAAQAAIABAAUAAAAFHdnaHQAZAAAAZAAAAOEAAAAAAEAb3BzegAKAAAACgAAACgAAAAAAQF3ZHRoADIAAABkAAAAyAAAAAABAlRFU1QAAAAAAAAAAABkAAAAAAEDAAEAAAAEAAAAAAAaAAIAAAAAABoAAAAAAD2ABQBAAAyAAEAAAAAAAAAAAAyAAAAAQAAAAAAAAAyAAAAAAABAAAAAAAiAAAAAAADAAAAAAAyAAAAAAAAAAEAAAIFBAfQB9IBAAfSBh4FB/wb/BoBA/waBh4FBAPoA+oBAAPqBh4EDg4MAg4GHgUEF3AXcgEAF3IGHAA==")

(defparameter +font-variable-mvar-hhea+
  "AAEAAAANAIAAAwBQTVZBUhGmJrIAAANYAAAAUE9TLzIk4TPQAAABWAAAAGBjbWFwAAzgUwAAAcAAAAA0ZnZhcroMp9oAAAOoAAAAYGdseWZNFmSAAAAB/AAAADBndmFyMJm7AAAABAgAAACUaGVhZC9vq7YAAADcAAAANmhoZWEFFgEuAAABFAAAACRobXR4AfQAAAAAAbgAAAAGbG9jYQAYAAwAAAH0AAAABm1heHAABAAGAAABOAAAACBuYW1lN7H9LwAAAiwAAAD/cG9zdHB+A2IAAAMsAAAAKgABAAAAAQAA8CUpWl8PPPUAAwPoAAAAAOcytA0AAAAA5zK0DQAAAAAB9AK8AAAAAwACAAAAAAAAAAEAAAMg/zgAAAH0AAAAAAH0AAEAAAAAAAAAAAAAAAAAAAABAAEAAAACAAQAAQAAAAAAAgAAAAAAAAAAAAAAAAAAAAAABAH0AZAABQAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAEAAAAAAAAAAAAAAAPz8/PwBA4ADgAAMg/zgAAAMgAMgAAAAAAAAAAAAAAAAAAAAgAAAB9AAAAAAAAAAAAAIAAAADAAAAFAADAAEAAAAUAAQAIAAAAAQABAABAADgAP//AADgAP//IAEAAQAAAAAAAAAMABgAAAABAAAAAAH0ArwAAwAAMREhEQH0Arz9RAABAAAAAAH0ArwAAwAAMREhEQH0Arz9RAAAAAwAlgABAAAAAAABAAEAAAABAAAAAAACAAcAAQABAAAAAAEAAAYACAABAAAAAAEBAAwADgABAAAAAAECAAUAGgABAAAAAAEDAAQAHwADAAEECQABAAIAIwADAAEECQACAA4AJQADAAEECQEAAAwAMwADAAEECQEBABgAPwADAAEECQECAAoAVwADAAEECQEDAAgAYVZSZWd1bGFyV2VpZ2h0T3B0aWNhbCBzaXplV2lkdGhUZXN0AFYAUgBlAGcAdQBsAGEAcgBXAGUAaQBnAGgAdABPAHAAdABpAGMAYQBsACAAcwBpAHoAZQBXAGkAZAB0AGgAVABlAHMAdAAAAgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAACAAABAgNib3gAAAABAAAAAAAIAAIAHGhhc2MAAAAAaGRzYwAAAAEAAQAAAAwAAQAAACgABAABAABAAEAAAAAAAAAAAAAAAAAAAAAAAAAAAAIAAQABAAAAyP+cAAEAAAAQAAIABAAUAAAAFHdnaHQAZAAAAZAAAAOEAAAAAAEAb3BzegAKAAAACgAAACgAAAAAAQF3ZHRoADIAAABkAAAAyAAAAAABAlRFU1QAAAAAAAAAAABkAAAAAAEDAAEAAAAEAAAAAAAaAAIAAAAAABoAAAAAAD2ABQBAAAyAAEAAAAAAAAAAAAyAAAAAQAAAAAAAAAyAAAAAAABAAAAAAAiAAAAAAADAAAAAAAyAAAAAAAAAAEAAAIFBAfQB9IBAAfSBh4FB/wb/BoBA/waBh4FBAPoA+oBAAPqBh4EDg4MAg4GHgUEF3AXcgEAF3IGHAA==")

#-(and clysm (not clysm-native))
(deftest variable-font-variations
  ;; font-stretch sets wdth, font-optical-sizing: none leaves opsz at its
  ;; default, font-variation-settings sets any axis (over the others)
  (let ((browser (clairn-tests/browser/window::open-test-browser
                  (concatenate
                   'string
                   "<style>"
                   (format nil "@font-face{font-family:VX;src:url(data:font/ttf;base64,~A)}" +font-variable-axes+)
                   "body{margin:0}span{font-family:VX;font-size:10px}</style>"
                   "<span style='font-stretch:200%'>&#xE000;</span>"
                   "<span style='font-stretch:condensed'>&#xE000;</span>"
                   "<span style='font-size:40px;font-optical-sizing:none'>&#xE000;</span>"
                   "<span style=\"font-variation-settings:'TEST' 100\">&#xE000;</span>"
                   "<span style=\"font-variation-settings:'TEST' 50, 'wdth' 200\">&#xE000;</span>"
                   "<span style=\"font-size:40px;font-variation-settings:'opsz' 10\">&#xE000;</span>"
                   "<span style=\"font-weight:900;font-variation-settings:'wght' 400\">&#xE000;</span>"))))
    (is-equal "7.5 4.4 20.0 20.0 15.0 20.0 5.0"
              (clairn-tests/browser/window::browser-js
               browser "[...document.querySelectorAll('span')].map(e => e.getBoundingClientRect().width.toFixed(1)).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest variable-font-stretch-of-font-face
  ;; font-stretch sets wdth within the font-stretch of the @font-face, and
  ;; chooses the face first (at or below 100% the narrower, above it the
  ;; wider; a face without font-stretch is for 100%)
  (let ((browser (clairn-tests/browser/window::open-test-browser
                  (concatenate
                   'string
                   "<style>"
                   (format nil "@font-face{font-family:SA;src:url(data:font/ttf;base64,~A);font-stretch:100%}" +font-variable-axes+)
                   (format nil "@font-face{font-family:SB;src:url(data:font/ttf;base64,~A);font-stretch:150% 200%}" +font-variable-axes+)
                   (format nil "@font-face{font-family:SC;src:url(data:font/ttf;base64,~A);font-stretch:100%}" +font-variable-axes+)
                   (format nil "@font-face{font-family:SC;src:url(data:font/ttf;base64,~A);font-stretch:150% 200%}" +font-variable-axes+)
                   (format nil "@font-face{font-family:SD;src:url(data:font/ttf;base64,~A)}" +font-variable-axes+)
                   (format nil "@font-face{font-family:SD;src:url(data:font/ttf;base64,~A);font-stretch:200%}" +font-variable-axes+)
                   (format nil "@font-face{font-family:SF;src:url(data:font/ttf;base64,~A);font-stretch:condensed}" +font-variable-axes+)
                   "body{margin:0}span{font-size:10px}</style>"
                   "<span style='font-family:SA;font-stretch:200%'>&#xE000;</span>"
                   "<span style='font-family:SB'>&#xE000;</span>"
                   "<span style='font-family:SC;font-stretch:125%'>&#xE000;</span>"
                   "<span style='font-family:SC;font-stretch:90%'>&#xE000;</span>"
                   "<span style='font-family:SD;font-stretch:150%'>&#xE000;</span>"
                   "<span style='font-family:SD'>&#xE000;</span>"
                   "<span style='font-family:SF;font-stretch:200%'>&#xE000;</span>"
                   "<span style=\"font-family:SA;font-stretch:200%;font-variation-settings:'wdth' 200\">&#xE000;</span>"))))
    (is-equal "5.00 6.25 6.25 5.00 7.50 5.00 4.38 7.50"
              (clairn-tests/browser/window::browser-js
               browser "[...document.querySelectorAll('span')].map(e => e.getBoundingClientRect().width.toFixed(2)).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest variable-font-mvar-metrics
  ;; the vertical metrics follow the axes (MVAR), of the typo values and
  ;; of hhea
  (let ((browser (clairn-tests/browser/window::open-test-browser
                  (concatenate
                   'string
                   "<style>"
                   (format nil "@font-face{font-family:TM;src:url(data:font/ttf;base64,~A)}" +font-variable-mvar+)
                   (format nil "@font-face{font-family:HM;src:url(data:font/ttf;base64,~A)}" +font-variable-mvar-hhea+)
                   "body{margin:0}span{font-size:20px}</style>"
                   "<span style='font-family:TM'>&#xE000;</span>"
                   "<span style='font-family:TM;font-weight:900'>&#xE000;</span>"
                   "<span style='font-family:HM;font-weight:900'>&#xE000;</span>"
                   "<span style=\"font-family:TM;font-variation-settings:'wght' 900\">&#xE000;</span>"))))
    (is-equal "20 26 26 26"
              (clairn-tests/browser/window::browser-js
               browser "[...document.querySelectorAll('span')].map(e => Math.round(e.getBoundingClientRect().height)).join(' ')"))))
