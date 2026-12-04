;;;; Tests of the Unicode bidirectional algorithm (UAX #9).  The whole of
;;;; BidiCharacterTest.txt passes too; these are a few cases of each part.

(defpackage :clairn-tests/bidi
  (:use :cl :clairn/test)
  (:import-from :clairn/bidi #:+bc-al+ #:+bc-an+ #:+bc-en+ #:+bc-l+ #:+bc-nsm+ #:+bc-r+
                            #:bidi-class #:bidi-levels #:bidi-mirror #:bidi-visual-order
                            #:strong-direction))

(in-package :clairn-tests/bidi)

(defun codes (string) (map 'vector #'char-code string))

(defun levels (string &optional paragraph-level)
  (coerce (bidi-levels (codes string) paragraph-level) 'list))

(defun visual (string &optional paragraph-level)
  "STRING in visual order (left to right)."
  (let ((order (bidi-visual-order (bidi-levels (codes string) paragraph-level))))
    (map 'string (lambda (i) (char string i)) order)))

(defparameter +shalom+ (coerce (mapcar #'code-char '(#x5E9 #x5DC #x5D5 #x5DD)) 'string))

(deftest bidi-classes-and-mirrors
  (is-equal +bc-l+ (bidi-class (char-code #\a)))
  (is-equal +bc-r+ (bidi-class #x5D0))
  (is-equal +bc-al+ (bidi-class #x627))
  (is-equal +bc-en+ (bidi-class (char-code #\1)))
  (is-equal +bc-an+ (bidi-class #x661))
  (is-equal +bc-nsm+ (bidi-class #x5B0))
  (is-equal (char-code #\)) (bidi-mirror (char-code #\()))
  (is-equal nil (bidi-mirror (char-code #\a)))
  (is-equal :rtl (strong-direction #x5D0))
  (is-equal :ltr (strong-direction (char-code #\x)))
  (is-equal nil (strong-direction (char-code #\1))))

(deftest bidi-resolves-levels
  ;; the paragraph level comes from the first strong character
  (is-equal '(0 0 0 0 1 1 1 1) (levels (concatenate 'string "abc " +shalom+)))
  (is-equal '(1 1 1 1 1 2 2 2) (levels (concatenate 'string +shalom+ " abc")))
  ;; numbers after right-to-left letters are at the level above them
  (is-equal '(1 1 2 2) (levels (concatenate 'string (subseq +shalom+ 0 2) "12") 1))
  ;; brackets around left-to-right text after a right-to-left letter are
  ;; right to left (N0)
  (is-equal '(1 1 1 2 1) (levels (concatenate 'string (subseq +shalom+ 0 1) " (a)") 1))
  ;; an isolate does not affect the text around it
  (is-equal '(0 0 2 0 1 0) (levels (format nil "a~Cb~C~Cc" (code-char #x2067)
                                           (code-char #x2069) (code-char #x5D0))
                                   0)))

(deftest bidi-reorders-a-line
  (is-equal (concatenate 'string "abc " (reverse +shalom+))
            (visual (concatenate 'string "abc " +shalom+)))
  (is-equal (concatenate 'string "abc " (reverse +shalom+))
            (visual (concatenate 'string +shalom+ " abc")))
  (is-equal (concatenate 'string "12" (reverse (subseq +shalom+ 0 2)))
            (visual (concatenate 'string (subseq +shalom+ 0 2) "12") 1)))
