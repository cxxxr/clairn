;;;; Tests of font-variant-caps: small capitals synthesized as Chrome
;;;; does (src/layout/inline.lisp).  SBCL only: the pages are laid out,
;;;; which needs the fonts of the host canvas.

(defpackage :clairn-tests/browser/small-caps
  (:use :cl :clairn.test)
  (:import-from :clairn-tests/browser/cjk-spacing #:span-box)
  (:import-from :clairn-tests/browser/window #:open-test-browser))

(in-package :clairn-tests/browser/small-caps)

#-(and clysm (not clysm-native))
(deftest synthesized-small-caps-widths
  ;; a lowercase letter is an uppercase one 0.7 times the size: in a
  ;; monospace font, whose letters are all as wide, "hello" is 0.7 times
  ;; as wide; uppercase letters keep their size; all-small-caps makes
  ;; every letter smaller
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:20px monospace'>
<span id=a>hello</span><br>
<span id=b style='font-variant:small-caps'>hello</span><br>
<span id=c style='font-variant:small-caps'>HELLO</span><br>
<span id=d style='font-variant-caps:all-small-caps'>HeLLo</span><br>
<span id=e style='font-variant-caps:small-caps'>hello</span>
<span id=f style='font-variant-caps:small-caps;text-transform:uppercase'>hello</span>")))
    (let ((normal (second (span-box browser "a"))))
      (is (plusp normal))
      (is-equal (/ (round (* normal 7)) 10) (second (span-box browser "b")))
      (is-equal normal (second (span-box browser "c")))
      (is-equal (second (span-box browser "b")) (second (span-box browser "d")))
      (is-equal (second (span-box browser "b")) (second (span-box browser "e")))
      ;; text-transform first: no letter is lowercase any more
      (is-equal normal (second (span-box browser "f"))))))
