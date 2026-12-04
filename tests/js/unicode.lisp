;;;; Tests of src/js/unicode.lisp: UTF-16 and UTF-8, white space, case
;;;; conversion and normalization.
;;;;
;;;; A string is written as the hexadecimal codes of its UTF-16 code units
;;;; ("41 D83D DE00"), so that this file is ASCII.  The expected values of
;;;; *UNICODE-CASES* are those of Node.js, for characters of Unicode 16.

(defpackage :clairn-tests/js/unicode
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/js/unicode)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; engine.lisp (which imports them from here).
  (:export #:js))

(in-package :clairn-tests/js/unicode)

(defun unicode-units (text &key (start 0) (end (length text)))
  "The UTF-16 string whose code units are written in hexadecimal in TEXT."
  (let ((chars '()) (n 0) (have nil))
    (loop for i from start below end
          do (let ((d (hex-digit-value (char text i))))
               (cond (d (setf n (+ (* n 16) d) have t))
                     (have (push (code-char n) chars) (setf n 0 have nil)))))
    (when have (push (code-char n) chars))
    (coerce (nreverse chars) 'simple-string)))

(defun unicode-hex (string)
  (format nil "~{~X~^ ~}" (map 'list #'char-code string)))

(defun unicode-octets (&rest octets)
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(defmacro is-unicode-units (expected form)
  "Check that FORM is the string written in hexadecimal as EXPECTED."
  `(is-equal ,expected (unicode-hex ,form)))

;;; ---- white space

(deftest unicode-whitespace
  (dolist (code '(9 10 11 12 13 32 #xA0 #x1680 #x2000 #x2005 #x200A #x2028 #x2029
                  #x202F #x205F #x3000 #xFEFF))
    (is (clairn/js/unicode::js-whitespace-char-p (code-char code))))
  (dolist (code '(0 8 14 31 33 #x85 #x9F #xA1 #x180E #x1FFF #x200B #x200C #x2060
                  #x2027 #x202A #x3001 #xFFFE #xFEFE))
    (is (not (clairn/js/unicode::js-whitespace-char-p (code-char code)))))
  ;; exactly 25 characters of the BMP
  (is-equal 25 (loop for code below #x10000
                     count (clairn/js/unicode::js-whitespace-char-p (code-char code)))))

(deftest unicode-trim
  (is-equal "a b" (clairn/js/unicode::js-string-trim "  a b  "))
  (is-equal "a b  " (clairn/js/unicode::js-string-trim-start "  a b  "))
  (is-equal "  a b" (clairn/js/unicode::js-string-trim-end "  a b  "))
  (is-equal "" (clairn/js/unicode::js-string-trim ""))
  (is-equal "" (clairn/js/unicode::js-string-trim (unicode-units "9 A B C D 20 A0 FEFF 2028 2029 3000")))
  (is-equal "" (clairn/js/unicode::js-string-trim-start "   "))
  (is-equal "" (clairn/js/unicode::js-string-trim-end "   "))
  (is-unicode-units "200B 61 85" (clairn/js/unicode::js-string-trim (unicode-units "FEFF 1680 200B 61 85 2003 202F 205F")))
  (is-unicode-units "61 20 A0" (clairn/js/unicode::js-string-trim-start (unicode-units "2000 200A 61 20 A0")))
  (is-unicode-units "A0 61" (clairn/js/unicode::js-string-trim-end (unicode-units "A0 61 D A 9 B C")))
  ;; the same string when nothing is removed
  (let ((s (copy-seq "a b")))
    (is (eq s (clairn/js/unicode::js-string-trim s)))
    (is (eq s (clairn/js/unicode::js-string-trim-start s)))
    (is (eq s (clairn/js/unicode::js-string-trim-end s)))))

;;; ---- UTF-16

(deftest unicode-code-points
  (let ((s (unicode-units "61 D83D DE00 D800 62 DC00 D83D")))
    (is-equal '(#x61 1) (multiple-value-list (clairn/js/unicode::code-point-at s 0)))
    (is-equal '(#x1F600 2) (multiple-value-list (clairn/js/unicode::code-point-at s 1)))
    (is-equal '(#xDE00 1) (multiple-value-list (clairn/js/unicode::code-point-at s 2)))
    (is-equal '(#xD800 1) (multiple-value-list (clairn/js/unicode::code-point-at s 3)))
    (is-equal '(#xDC00 1) (multiple-value-list (clairn/js/unicode::code-point-at s 5)))
    (is-equal '(#xD83D 1) (multiple-value-list (clairn/js/unicode::code-point-at s 6))))
  (is-unicode-units "41" (clairn/js/unicode::code-point-string #x41))
  (is-unicode-units "FFFF" (clairn/js/unicode::code-point-string #xFFFF))
  (is-unicode-units "D800" (clairn/js/unicode::code-point-string #xD800))
  (is-unicode-units "D800 DC00" (clairn/js/unicode::code-point-string #x10000))
  (is-unicode-units "D83D DE00" (clairn/js/unicode::code-point-string #x1F600))
  (is-unicode-units "DBFF DFFF" (clairn/js/unicode::code-point-string #x10FFFF)))

(deftest unicode-well-formed
  (dolist (case '(("" t "") ("61 62" t "61 62") ("D83D DE00" t "D83D DE00")
                  ("D83D" nil "FFFD") ("DE00" nil "FFFD")
                  ("DE00 D83D" nil "FFFD FFFD")
                  ("61 D83D 62" nil "61 FFFD 62")
                  ("D83D D83D DE00 DE00" nil "FFFD D83D DE00 FFFD")
                  ("D800 DC00 DBFF DFFF D800" nil "D800 DC00 DBFF DFFF FFFD")))
    (destructuring-bind (input well-formed result) case
      (let ((s (unicode-units input)))
        (is-equal well-formed (clairn/js/unicode::utf16-well-formed-p s))
        (is-unicode-units result (clairn/js/unicode::utf16-to-well-formed s))
        (when well-formed
          (is (eq s (clairn/js/unicode::utf16-to-well-formed s))))))))

(deftest unicode-lisp-strings
  (let* ((js (unicode-units "61 D83D DE00 D800 62 DC00 D800 DC00"))
         (lisp (clairn/js/unicode::utf16-to-lisp-string js)))
    (is-equal '(#x61 #x1F600 #xD800 #x62 #xDC00 #x10000) (map 'list #'char-code lisp))
    (is-equal js (clairn/js/unicode::lisp-string-to-utf16 lisp)))
  ;; the same string when there is nothing to do
  (let ((s (unicode-units "61 D800 E9 DC00 3042")))
    (is (eq s (clairn/js/unicode::utf16-to-lisp-string s)))
    (is (eq s (clairn/js/unicode::lisp-string-to-utf16 s))))
  (is-equal "" (clairn/js/unicode::utf16-to-lisp-string ""))
  (is-unicode-units "DBFF DFFF 41"
            (clairn/js/unicode::lisp-string-to-utf16 (coerce (list (code-char #x10FFFF) #\A) 'string))))

;;; ---- UTF-8

(deftest unicode-utf8-encode
  (flet ((encode (units) (coerce (clairn/js/unicode::utf8-encode-utf16 (unicode-units units)) 'list)))
    (is-equal '() (encode ""))
    (is-equal '(#x61 #x7F) (encode "61 7F"))
    (is-equal '(#xC2 #x80 #xDF #xBF) (encode "80 7FF"))
    (is-equal '(#xE0 #xA0 #x80 #xEF #xBF #xBF) (encode "800 FFFF"))
    (is-equal '(#xED #x9F #xBF #xEE #x80 #x80) (encode "D7FF E000"))
    (is-equal '(#xF0 #x90 #x80 #x80 #xF4 #x8F #xBF #xBF) (encode "D800 DC00 DBFF DFFF"))
    (is-equal '(#xF0 #x9F #x98 #x80) (encode "D83D DE00"))
    ;; lone surrogates become U+FFFD
    (is-equal '(#xEF #xBF #xBD) (encode "D83D"))
    (is-equal '(#xEF #xBF #xBD #xEF #xBF #xBD) (encode "DE00 D83D"))
    (is-equal '(#x61 #xEF #xBF #xBD #x62) (encode "61 D800 62"))
    (is-equal '(#xEF #xBF #xBD #xF0 #x9F #x98 #x80) (encode "D83D D83D DE00")))
  (is (typep (clairn/js/unicode::utf8-encode-utf16 "abc") '(simple-array (unsigned-byte 8) (*)))))

(defparameter *unicode-utf8-cases*
  ;; octets, what TextDecoder gives, well-formed?
  '((() "" t)
    ((#x61 #x7F) "61 7F" t)
    ((#xC2 #x80 #xDF #xBF) "80 7FF" t)
    ((#xE0 #xA0 #x80 #xEF #xBF #xBF) "800 FFFF" t)
    ((#xED #x9F #xBF #xEE #x80 #x80) "D7FF E000" t)
    ((#xF0 #x90 #x80 #x80 #xF4 #x8F #xBF #xBF) "D800 DC00 DBFF DFFF" t)
    ((#xEF #xBB #xBF #x61) "FEFF 61" t)                 ; a byte order mark is kept
    ((#x80) "FFFD" nil)
    ((#xBF #x61) "FFFD 61" nil)
    ((#xC0 #x80) "FFFD FFFD" nil)                       ; overlong
    ((#xC1 #xBF) "FFFD FFFD" nil)
    ((#xE0 #x80 #x80) "FFFD FFFD FFFD" nil)
    ((#xE0 #x9F #xBF) "FFFD FFFD FFFD" nil)
    ((#xF0 #x80 #x80 #x80) "FFFD FFFD FFFD FFFD" nil)
    ((#xF0 #x8F #xBF #xBF) "FFFD FFFD FFFD FFFD" nil)
    ((#xED #xA0 #x80) "FFFD FFFD FFFD" nil)             ; a surrogate
    ((#xED #xBF #xBF) "FFFD FFFD FFFD" nil)
    ((#xED #xA0 #xBD #xED #xB8 #x80) "FFFD FFFD FFFD FFFD FFFD FFFD" nil)
    ((#xF4 #x90 #x80 #x80) "FFFD FFFD FFFD FFFD" nil)   ; beyond U+10FFFF
    ((#xF5 #x80 #x80 #x80) "FFFD FFFD FFFD FFFD" nil)
    ((#xFE) "FFFD" nil)
    ((#xFF #x41) "FFFD 41" nil)
    ((#xC2) "FFFD" nil)                                 ; truncated
    ((#xE3 #x81) "FFFD" nil)
    ((#xF0 #x9F #x98) "FFFD" nil)
    ((#xC2 #x41) "FFFD 41" nil)
    ((#xE3 #x81 #x41) "FFFD 41" nil)
    ((#xF0 #x9F #x98 #x41) "FFFD 41" nil)
    ((#xF0 #x9F #x41 #x80) "FFFD 41 FFFD" nil)
    ((#xE3 #x81 #xE3 #x81 #x82) "FFFD 3042" nil)
    ((#xF0 #x9F #x98 #xF0 #x9F #x98 #x80) "FFFD D83D DE00" nil)
    ((#xE0 #xA0) "FFFD" nil)
    ((#xE0 #x41) "FFFD 41" nil)
    ((#xF4 #x8F #xBF) "FFFD" nil)
    ((#xF4 #xBF #xBF #xBF) "FFFD FFFD FFFD FFFD" nil)
    ((#x41 #xC3 #xA9 #xE3 #x81 #x82 #xF0 #x9F #x98 #x80 #x42) "41 E9 3042 D83D DE00 42" t)))

(deftest unicode-utf8-decode
  (dolist (case *unicode-utf8-cases*)
    (destructuring-bind (octets lenient well-formed) case
      (let ((v (apply #'unicode-octets octets)))
        (is-equal (list octets lenient)
                  (list octets (unicode-hex (clairn/js/unicode::utf8-decode-to-utf16-lenient v))))
        (is-equal (list octets (and well-formed lenient))
                  (list octets (let ((s (clairn/js/unicode::utf8-decode-to-utf16 v)))
                                 (and s (unicode-hex s)))))
        ;; within a longer vector
        (let ((padded (concatenate '(simple-array (unsigned-byte 8) (*))
                                   (unicode-octets #xE3 #x81) v (unicode-octets #x82))))
          (is-equal lenient
                    (unicode-hex (clairn/js/unicode::utf8-decode-to-utf16-lenient
                                  padded :start 2 :end (+ 2 (length v)))))
          (is-equal well-formed
                    (and (clairn/js/unicode::utf8-decode-to-utf16 padded :start 2 :end (+ 2 (length v)))
                         t))))))
  ;; an ordinary vector of octets
  (is-equal "a" (clairn/js/unicode::utf8-decode-to-utf16 (vector 97)))
  (is-equal "bc" (clairn/js/unicode::utf8-decode-to-utf16 (unicode-octets 97 98 99) :start 1)))

;;; ---- case conversion

(deftest unicode-case-ascii
  (is-equal "HELLO, WORLD! 123" (clairn/js/unicode::js-string-upcase "Hello, World! 123"))
  (is-equal "hello, world! 123" (clairn/js/unicode::js-string-downcase "Hello, World! 123"))
  (is-equal "" (clairn/js/unicode::js-string-upcase ""))
  (is-equal "@[`{" (clairn/js/unicode::js-string-upcase "@[`{"))
  (is-equal "@[`{" (clairn/js/unicode::js-string-downcase "@[`{"))
  ;; the same string when nothing changes
  (let ((upper (copy-seq "ABC 123")) (lower (copy-seq "abc 123"))
        (kana (unicode-units "3042 30A2 4E00 D83D DE00 D800")))
    (is (eq upper (clairn/js/unicode::js-string-upcase upper)))
    (is (eq lower (clairn/js/unicode::js-string-downcase lower)))
    (is (eq kana (clairn/js/unicode::js-string-upcase kana)))
    (is (eq kana (clairn/js/unicode::js-string-downcase kana)))
    (is (eq kana (clairn/js/unicode::js-string-locale-upcase kana "tr")))
    (is (eq kana (clairn/js/unicode::js-string-locale-downcase kana "lt"))))
  ;; a string that is not simple
  (let ((s (make-array 3 :element-type 'character :adjustable t :fill-pointer 3
                         :initial-contents "aBc")))
    (is-equal "ABC" (clairn/js/unicode::js-string-upcase s))
    (is-equal "abc" (clairn/js/unicode::js-string-downcase s))))

(deftest unicode-case-locales
  (flet ((up (units locale) (unicode-hex (clairn/js/unicode::js-string-locale-upcase (unicode-units units) locale)))
         (down (units locale) (unicode-hex (clairn/js/unicode::js-string-locale-downcase (unicode-units units) locale))))
    ;; no language, or one without rules of its own
    (is-equal "49 130 49" (up "69 130 131" nil))
    (is-equal "49" (up "69" "en-US"))
    (is-equal "69 69 307 131" (down "49 130 131" "de"))
    (is-equal "49" (up "69" "trk"))
    ;; Turkish and Azerbaijani
    (dolist (locale '("tr" "TR" "tr-TR" "tr_TR" "az" "az-Latn-AZ"))
      (is-equal "130 49 49 130" (up "69 131 49 130" locale))
      (is-equal "131 69 131 69" (down "49 130 131 69" locale)))
    (is-equal "69" (down "49 307" "tr"))
    (is-equal "69 323" (down "49 323 307" "tr"))
    (is-equal "131 301 307" (down "49 301 307" "tr"))
    (is-equal "131 61 307" (down "49 61 307" "tr"))
    (is-equal "61 307" (down "41 307" "tr"))
    (is-equal "69 69" (down "49 307 49 307" "tr"))
    (is-equal "130 53 54 41 4E 42 55 4C" (up "69 73 74 61 6E 62 75 6C" "tr"))
    (is-equal "53 53 130" (up "DF 69" "tr"))
    (is-equal "3C3 3C2 20 131" (down "3A3 3A3 20 49" "tr"))
    ;; Lithuanian
    (is-equal "69 307 300" (down "49 300" "lt"))
    (is-equal "6A 307 301" (down "4A 301" "lt"))
    (is-equal "12F 307 303" (down "12E 303" "lt"))
    (is-equal "69 307 323 301" (down "49 323 301" "lt"))
    (is-equal "69 323" (down "49 323" "lt"))
    (is-equal "69 61 301" (down "49 61 301" "lt"))
    (is-equal "69 307 300 69 307 301 69 307 303" (down "CC CD 128" "lt"))
    (is-equal "69 6A 12F" (down "49 4A 12E" "lt"))
    (is-equal "49 4A 12E" (up "69 307 6A 307 12F 307" "lt"))
    (is-equal "49 323" (up "69 323 307" "lt"))
    (is-equal "49 301 307" (up "69 301 307" "lt"))
    (is-equal "41 307" (up "61 307" "lt"))
    (is-equal "1E2C 406 D835 DC22" (up "1E2D 307 456 307 D835 DC22 307" "lt"))
    (is-equal "49 307" (up "69 307" "en"))
    (is-equal "69 307 307 301" (down "49 307 301" "lt-LT"))))

(defun unicode-case-fields (text)
  "The fields of a line of *UNICODE-CASES*, as strings of code units."
  (let* ((parts (split-string text #\;))
         (input (unicode-units (first parts))))
    (cons input
          (mapcar (lambda (part) (if (string= part "=") input (unicode-units part)))
                  (rest parts)))))

(defparameter *unicode-cases*
  ;; input; toUpperCase; toLowerCase; NFC; NFD; NFKC; NFKD  (= is the input)
  '(
    "48 65 6C 6C 6F 2C 20 57 6F 72 6C 64 21;48 45 4C 4C 4F 2C 20 57 4F 52 4C 44 21;68 65 6C 6C 6F 2C 20 77 6F 72 6C 64 21;=;=;=;="
    "73 74 72 61 DF 65;53 54 52 41 53 53 45;=;=;=;=;="
    "149;2BC 4E;=;=;=;2BC 6E;2BC 6E"
    "FB01 FB03 FB06;46 49 46 46 49 53 54;=;=;=;66 69 66 66 69 73 74;66 69 66 66 69 73 74"
    "390 3B0;399 308 301 3A5 308 301;=;=;3B9 308 301 3C5 308 301;=;3B9 308 301 3C5 308 301"
    "1F80 1FB3 1FBC 1FF7;1F08 399 391 399 391 399 3A9 342 399;1F80 1FB3 1FB3 1FF7;=;3B1 313 345 3B1 345 391 345 3C9 342 345;=;3B1 313 345 3B1 345 391 345 3C9 342 345"
    "130;=;69 307;=;49 307;=;49 307"
    "131;49;=;=;=;=;="
    "49 307;=;69 307;130;=;130;="
    "69 307;49 307;=;=;=;=;="
    "1C4 1C5 1C6;1C4 1C4 1C4;1C6 1C6 1C6;=;=;44 17D 44 17E 64 17E;44 5A 30C 44 7A 30C 64 7A 30C"
    "17F;53;=;=;=;73;73"
    "212A 212B 2126;=;6B E5 3C9;4B C5 3A9;4B 41 30A 3A9;4B C5 3A9;4B 41 30A 3A9"
    "B5;39C;=;=;=;3BC;3BC"
    "FF;178;=;=;79 308;=;79 308"
    "1E9E;=;DF;=;=;=;="
    "1E96 1E97 1E98 1E99 1E9A;48 331 54 308 57 30A 59 30A 41 2BE;=;=;68 331 74 308 77 30A 79 30A 1E9A;1E96 1E97 1E98 1E99 61 2BE;68 331 74 308 77 30A 79 30A 61 2BE"
    "587;535 552;=;=;=;565 582;565 582"
    "FB13 FB17;544 546 544 53D;=;=;=;574 576 574 56D;574 576 574 56D"
    "10D0 1C90;1C90 1C90;10D0 10D0;=;=;=;="
    "13A0 AB70 13F8;13A0 13A0 13F0;AB70 AB70 13F8;=;=;=;="
    "2C00 2C30;2C00 2C00;2C30 2C30;=;=;=;="
    "A64A 1C88;A64A A64A;A64B 1C88;=;=;=;="
    "2170 2160 24D0 24B6;2160 2160 24B6 24B6;2170 2170 24D0 24D0;=;=;69 49 61 41;69 49 61 41"
    "D801 DC00 D801 DC28;D801 DC00 D801 DC00;D801 DC28 D801 DC28;=;=;=;="
    "D801 DCB0 D801 DCD8;D801 DCB0 D801 DCB0;D801 DCD8 D801 DCD8;=;=;=;="
    "D803 DC80 D803 DCC0;D803 DC80 D803 DC80;D803 DCC0 D803 DCC0;=;=;=;="
    "D83A DD00 D83A DD22;D83A DD00 D83A DD00;D83A DD22 D83A DD22;=;=;=;="
    "D803 DD50 D803 DD70;D803 DD50 D803 DD50;D803 DD70 D803 DD70;=;=;=;="
    "D81B DE40 D81B DE60;D81B DE40 D81B DE40;D81B DE60 D81B DE60;=;=;=;="
    "D806 DCA0 D806 DCC0;D806 DCA0 D806 DCA0;D806 DCC0 D806 DCC0;=;=;=;="
    "D801 DD70 D801 DD97;D801 DD70 D801 DD70;D801 DD97 D801 DD97;=;=;=;="
    "1C89 1C8A;1C89 1C89;1C8A 1C8A;=;=;=;="
    "A7CB A7CC A7DA A7DB A7DC;A7CB A7CC A7DA A7DA A7DC;264 A7CD A7DB A7DB 19B;=;=;=;="
    "19B 264;A7DC A7CB;=;=;=;=;="
    "3A3;=;3C3;=;=;=;="
    "391 3A3;=;3B1 3C2;=;=;=;="
    "391 3A3 20;=;3B1 3C2 20;=;=;=;="
    "391 3A3 391;=;3B1 3C3 3B1;=;=;=;="
    "391 2E 3A3;=;3B1 2E 3C2;=;=;=;="
    "391 3A3 2E;=;3B1 3C2 2E;=;=;=;="
    "391 3A3 2E 391;=;3B1 3C3 2E 3B1;=;=;=;="
    "391 3A3 2019 391;=;3B1 3C3 2019 3B1;=;=;=;="
    "391 AD 3A3;=;3B1 AD 3C2;=;=;=;="
    "3A3 301;=;3C3 301;=;=;=;="
    "391 301 3A3 301;=;3B1 301 3C2 301;386 3A3 301;=;386 3A3 301;="
    "391 3A3 301 391;=;3B1 3C3 301 3B1;=;=;=;="
    "61 345 3A3;41 399 3A3;61 345 3C2;=;=;=;="
    "D801 DC00 3A3;=;D801 DC28 3C2;=;=;=;="
    "2B0 3A3;=;2B0 3C3;=;=;68 3A3;68 3A3"
    "3A3 3A3;=;3C3 3C2;=;=;=;="
    "39F 394 39F 3A3 20 39F 394 39F 3A3;=;3BF 3B4 3BF 3C2 20 3BF 3B4 3BF 3C2;=;=;=;="
    "31 3A3;=;31 3C3;=;=;=;="
    "391 3A3 DB40 DC01;=;3B1 3C2 DB40 DC01;=;=;=;="
    "391 3A3 DB40 DC01 391;=;3B1 3C3 DB40 DC01 3B1;=;=;=;="
    "391 3A3 3A 391;=;3B1 3C3 3A 3B1;=;=;=;="
    "391 27 3A3;=;3B1 27 3C2;=;=;=;="
    "AA 3A3;=;AA 3C2;=;=;61 3A3;61 3A3"
    "391 3A3 D800;=;3B1 3C2 D800;=;=;=;="
    "D801 3A3;=;D801 3C3;=;=;=;="
    "391 3A3 1D2C;=;3B1 3C2 1D2C;=;=;391 3A3 41;391 3A3 41"
    "41 3A3 308 301 B7;=;61 3C2 308 301 B7;=;=;=;="
    "D800;=;=;=;=;=;="
    "DC00;=;=;=;=;=;="
    "DC00 D800;=;=;=;=;=;="
    "61 D83D;41 D83D;=;=;=;=;="
    "D83D DE00;=;=;=;=;=;="
    "DE00 D83D;=;=;=;=;=;="
    "D801 61;D801 41;=;=;=;=;="
    "DC28 D801;=;=;=;=;=;="
    "C5;=;E5;=;41 30A;=;41 30A"
    "41 30A;=;61 30A;C5;=;C5;="
    "212B;=;E5;C5;41 30A;C5;41 30A"
    "1E9B 323;1E60 323;=;=;17F 323 307;1E69;73 323 307"
    "1E0B 323;1E0A 323;=;1E0D 307;64 323 307;1E0D 307;64 323 307"
    "71 307 323;51 307 323;=;71 323 307;71 323 307;71 323 307;71 323 307"
    "FB01;46 49;=;=;=;66 69;66 69"
    "32 2075;=;=;=;=;32 35;32 35"
    "344;=;=;308 301;308 301;308 301;308 301"
    "340 341 343 374 37E 387;=;=;300 301 313 2B9 3B B7;300 301 313 2B9 3B B7;300 301 313 2B9 3B B7;300 301 313 2B9 3B B7"
    "958 9DC F43 FB1D FB4E;=;=;915 93C 9A1 9BC F42 FB7 5D9 5B4 5E4 5BF;915 93C 9A1 9BC F42 FB7 5D9 5B4 5E4 5BF;915 93C 9A1 9BC F42 FB7 5D9 5B4 5E4 5BF;915 93C 9A1 9BC F42 FB7 5D9 5B4 5E4 5BF"
    "2126 212A;=;3C9 6B;3A9 4B;3A9 4B;3A9 4B;3A9 4B"
    "F900 FA0E FA10;=;=;8C48 FA0E 585A;8C48 FA0E 585A;8C48 FA0E 585A;8C48 FA0E 585A"
    "D87E DC00 D87E DE1D;=;=;4E3D D869 DE00;4E3D D869 DE00;4E3D D869 DE00;4E3D D869 DE00"
    "FDFA;=;=;=;=;635 644 649 20 627 644 644 647 20 639 644 64A 647 20 648 633 644 645;635 644 649 20 627 644 644 647 20 639 644 64A 647 20 648 633 644 645"
    "3300 3392;=;=;=;=;30A2 30D1 30FC 30C8 4D 48 7A;30A2 30CF 309A 30FC 30C8 4D 48 7A"
    "1100 1161;=;=;AC00;=;AC00;="
    "1100 1161 11A8;=;=;AC01;=;AC01;="
    "AC00 11A8;=;=;AC01;1100 1161 11A8;AC01;1100 1161 11A8"
    "AC01 11A8;=;=;=;1100 1161 11A8 11A8;=;1100 1161 11A8 11A8"
    "AC00 11A7;=;=;=;1100 1161 11A7;=;1100 1161 11A7"
    "1100 AC00;=;=;=;1100 1100 1161;=;1100 1100 1161"
    "1161 11A8;=;=;=;=;=;="
    "D4DB;=;=;=;1111 1171 11B6;=;1111 1171 11B6"
    "3131 314F 3200 FFA1;=;=;=;=;AC00 28 1100 29 1100;1100 1161 28 1100 29 1100"
    "61 301 323;41 301 323;=;1EA1 301;61 323 301;1EA1 301;61 323 301"
    "61 323 301;41 323 301;=;1EA1 301;=;1EA1 301;="
    "61 315 300 5AE 300 62;41 315 300 5AE 300 42;=;E0 5AE 300 315 62;61 5AE 300 300 315 62;E0 5AE 300 315 62;61 5AE 300 300 315 62"
    "61 300 315 300 5AE;41 300 315 300 5AE;=;E0 5AE 300 315;61 5AE 300 300 315;E0 5AE 300 315;61 5AE 300 300 315"
    "B47 B3E;=;=;B4B;=;B4B;="
    "B47 300 B3E;=;=;=;=;=;="
    "1025 102E;=;=;1026;=;1026;="
    "9C7 9BE 9C7 9D7;=;=;9CB 9CC;=;9CB 9CC;="
    "D804 DFC2 D804 DFC5;=;=;D804 DFC5 D804 DFC2;D804 DFC2 D804 DFC2 D804 DFC2;D804 DFC5 D804 DFC2;D804 DFC2 D804 DFC2 D804 DFC2"
    "D804 DFC2 D804 DFC2 D804 DFC2;=;=;D804 DFC5 D804 DFC2;=;D804 DFC5 D804 DFC2;="
    "D806 DD35 D806 DD30;=;=;D806 DD38;=;D806 DD38;="
    "D818 DD1E D818 DD1E D818 DD1F;=;=;D818 DD26;=;D818 DD26;="
    "D81B DD63 D81B DD67 D81B DD67;=;=;D81B DD6A;=;D81B DD6A;="
    "D81B DD6A;=;=;=;D81B DD63 D81B DD67 D81B DD67;=;D81B DD63 D81B DD67 D81B DD67"
    "D801 DDC9 D801 DDE4;=;=;=;D801 DDD2 307 D801 DDDA 307;=;D801 DDD2 307 D801 DDDA 307"
    "D834 DD5E D834 DDBB;=;=;D834 DD57 D834 DD65 D834 DDB9 D834 DD65;D834 DD57 D834 DD65 D834 DDB9 D834 DD65;D834 DD57 D834 DD65 D834 DDB9 D834 DD65;D834 DD57 D834 DD65 D834 DDB9 D834 DD65"
    "D834 DD57 D834 DD65 D834 DD6E;=;=;=;=;=;="
    "F73 F75 F81;=;=;F71 F71 F71 F72 F80 F74;F71 F71 F71 F72 F80 F74;F71 F71 F71 F72 F80 F74;F71 F71 F71 F72 F80 F74"
    "F71 F72 F71 F74 F71 F80;=;=;F71 F71 F71 F72 F80 F74;F71 F71 F71 F72 F80 F74;F71 F71 F71 F72 F80 F74;F71 F71 F71 F72 F80 F74"
    "FB2 F71 F80;=;=;=;=;=;="
    "A0 2002 3000 2011;=;=;=;=;20 20 20 2010;20 20 20 2010"
    "BD 2153 2460 3250;=;=;=;=;31 2044 32 31 2044 33 31 50 54 45;31 2044 32 31 2044 33 31 50 54 45"
    "FF21 FF41 FF76 FF9E;FF21 FF21 FF76 FF9E;FF41 FF41 FF76 FF9E;=;=;41 61 30AC;41 61 30AB 3099"
    "30AB 3099;=;=;30AC;=;30AC;="
    "304B 3099 309B;=;=;304C 309B;=;304C 20 3099;304B 3099 20 3099"
    "1E69;1E68;=;=;73 323 307;=;73 323 307"
    "73 323 307;53 323 307;=;1E69;=;1E69;="
    "73 307 323;53 307 323;=;1E69;73 323 307;1E69;73 323 307"
    "1D5;=;1D6;=;55 308 304;=;55 308 304"
    "55 308 304;=;75 308 304;1D5;=;1D5;="
    "55 304 308;=;75 304 308;1E7A;=;1E7A;="
    "65 301 301;45 301 301;=;E9 301;=;E9 301;="
    "E9 301;C9 301;=;=;65 301 301;=;65 301 301"
    "301;=;=;=;=;=;="
    "301 61;301 41;=;=;=;=;="
    "20 301;=;=;=;=;=;="
    "41 328 30A;=;61 328 30A;104 30A;=;104 30A;="
    "1FC1 1FED 385;=;=;=;A8 342 A8 300 A8 301;20 308 342 20 308 300 20 308 301;20 308 342 20 308 300 20 308 301"
    "3D3 3D4;=;=;=;3D2 301 3D2 308;38E 3AB;3A5 301 3A5 308"
    "2000 2001;=;=;2002 2003;2002 2003;20 20;20 20"
    "2ADC;=;=;2ADD 338;2ADD 338;2ADD 338;2ADD 338"
    "D4A D4B D4C;=;=;=;D46 D3E D47 D3E D46 D57;=;D46 D3E D47 D3E D46 D57"
    "DDA DDC DDD DDE;=;=;=;DD9 DCA DD9 DCF DD9 DCF DCA DD9 DDF;=;DD9 DCA DD9 DCF DD9 DCF DCA DD9 DDF"
    "1B06 1B3B 1B43;=;=;=;1B05 1B35 1B3A 1B35 1B42 1B35;=;1B05 1B35 1B3A 1B35 1B42 1B35"
    "C48 CC0 CCA CCB;=;=;=;C46 C56 CBF CD5 CC6 CC2 CC6 CC2 CD5;=;C46 C56 CBF CD5 CC6 CC2 CC6 CC2 CD5"
    "BCA BCB BCC B94;=;=;=;BC6 BBE BC7 BBE BC6 BD7 B92 BD7;=;BC6 BBE BC7 BBE BC6 BD7 B92 BD7"
    "D804 DC9A D804 DCAB D804 DD2E D804 DF4B D805 DCBB D805 DDBA;=;=;=;D804 DC99 D804 DCBA D804 DCA5 D804 DCBA D804 DD31 D804 DD27 D804 DF47 D804 DF3E D805 DCB9 D805 DCBA D805 DDB8 D805 DDAF;=;D804 DC99 D804 DCBA D804 DCA5 D804 DCBA D804 DD31 D804 DD27 D804 DF47 D804 DF3E D805 DCB9 D805 DCBA D805 DDB8 D805 DDAF"
    "61 308 345 301;41 308 399 301;=;E4 301 345;61 308 301 345;E4 301 345;61 308 301 345"
    "1F00 345;1F08 399;=;1F80;3B1 313 345;1F80;3B1 313 345"
    "3B1 313 345;391 313 399;=;1F80;=;1F80;="
    "3B1 345 313;391 399 313;=;1F80;3B1 313 345;1F80;3B1 313 345"
    "627 653 654 655;=;=;625 653 654;627 655 653 654;625 653 654;627 655 653 654"
    "622 623 624 625 626;=;=;=;627 653 627 654 648 654 627 655 64A 654;=;627 653 627 654 648 654 627 655 64A 654"
    "6D3 6C0 6C2;=;=;=;6D2 654 6D5 654 6C1 654;=;6D2 654 6D5 654 6C1 654"
    "FB2C FB2D;=;=;5E9 5BC 5C1 5E9 5BC 5C2;5E9 5BC 5C1 5E9 5BC 5C2;5E9 5BC 5C1 5E9 5BC 5C2;5E9 5BC 5C1 5E9 5BC 5C2"
    "5E9 5BC 5C1;=;=;=;=;=;="
    "5E9 5C1 5BC;=;=;5E9 5BC 5C1;5E9 5BC 5C1;5E9 5BC 5C1;5E9 5BC 5C1"
    "FEF5 FEFB;=;=;=;=;644 622 644 627;644 627 653 644 627"
    "2260 226E 2204;=;=;=;3D 338 3C 338 2203 338;=;3D 338 3C 338 2203 338"
    "C7 301;=;E7 301;1E08;43 327 301;1E08;43 327 301"
    "63 327 301;43 327 301;=;1E09;=;1E09;="
    "63 301 327;43 301 327;=;1E09;63 327 301;1E09;63 327 301"
    "1E08;=;1E09;=;43 327 301;=;43 327 301"
    "EC CC CD 128 12E 12F;CC CC CD 128 12E 12E;EC EC ED 129 12F 12F;=;69 300 49 300 49 301 49 303 49 328 69 328;=;69 300 49 300 49 301 49 303 49 328 69 328"
    "6A 307 301;4A 307 301;=;=;=;=;="
    "1ECB 307;1ECA 307;=;=;69 323 307;=;69 323 307"
    "456 307 308;406 307 308;=;=;=;=;="
    "45 300 304;=;65 300 304;C8 304;=;C8 304;="
    "1E0C 31B 307;=;1E0D 31B 307;=;44 31B 323 307;=;44 31B 323 307"
    "1C4 323;=;1C6 323;=;=;44 1E92 30C;44 5A 323 30C"
    "FEF7 656;=;=;=;=;644 623 656;644 627 656 654"
    "1E0C 307;=;1E0D 307;=;44 323 307;=;44 323 307"
    "44 307 323;=;64 307 323;1E0C 307;44 323 307;1E0C 307;44 323 307"
    "3332 334;=;=;=;=;30D5 30A1 30E9 30C3 30C9 334;30D5 30A1 30E9 30C3 30C8 334 3099"
    "1E0A 31B;=;1E0B 31B;=;44 31B 307;=;44 31B 307"
    "1100 AC00 11A8;=;=;1100 AC01;1100 1100 1161 11A8;1100 AC01;1100 1100 1161 11A8"
    "334B 334;=;=;=;=;30E1 30AC 334;30E1 30AB 334 3099"
    "BA;=;=;=;=;6F;6F"
    "331E 334;=;=;=;=;30B3 30FC 30DD 334;30B3 30FC 30DB 334 309A"
    "112;=;113;=;45 304;=;45 304"
    "1E0A 323;=;1E0B 323;1E0C 307;44 323 307;1E0C 307;44 323 307"
    "44 323 307;=;64 323 307;1E0C 307;=;1E0C 307;="
    "1C6 323;1C4 323;=;=;=;64 1E93 30C;64 7A 323 30C"
    "1C5 323;1C4 323;1C6 323;=;=;44 1E93 30C;44 7A 323 30C"
    "B9;=;=;=;=;31;31"
    "45 304;=;65 304;112;=;112;="
    "FEFA 334;=;=;=;=;644 625 334;644 627 334 655"
    "333B 334;=;=;=;=;30DA 30FC 30B8 334;30D8 309A 30FC 30B7 334 3099"
    "FEF9 334;=;=;=;=;644 625 334;644 627 334 655"
    "AF;=;=;=;=;20 304;20 304"
    "1E0C 31B;=;1E0D 31B;=;44 31B 323;=;44 31B 323"
    "BF75;=;=;=;1108 116A 11C0;=;1108 116A 11C0"
    "32DA;=;=;=;=;30B5;30B5"
    "D5A8;=;=;=;1112 1163 11BF;=;1112 1163 11BF"
    "2FC2;=;=;=;=;9B5A;9B5A"
    "BF2E;=;=;=;1108 1168 11B1;=;1108 1168 11B1"
    "2F60;=;=;=;=;74DC;74DC"
    "B3ED;=;=;=;1103 116A 11B4;=;1103 116A 11B4"
    "C7F3;=;=;=;110C 1164 11B6;=;110C 1164 11B6"
    "F9E4;=;=;7406;7406;7406;7406"
    "B558;=;=;=;1104 1162 11B3;=;1104 1162 11B3"
    "B1F5;=;=;=;1102 116D 11B4;=;1102 116D 11B4"
    "CA5E;=;=;=;110D 1165 11B9;=;110D 1165 11B9"
    "BA04;=;=;=;1106 1163 11AB;=;1106 1163 11AB"
    "B012;=;=;=;1101 1171 11AD;=;1101 1171 11AD"
    "BAEE;=;=;=;1106 116B 11B5;=;1106 116B 11B5"
    "D28C;=;=;=;1110 1171 11B3;=;1110 1171 11B3"
    "AF5A;=;=;=;1101 116A 11B9;=;1101 116A 11B9"
    "32F8;=;=;=;=;30EB;30EB"
    "3290;=;=;=;=;65E5;65E5"
    "BD3E;=;=;=;1107 116B 11B9;=;1107 116B 11B9"
    "D83B DE1A;=;=;=;=;638;638"
    "FB43;=;=;5E3 5BC;5E3 5BC;5E3 5BC;5E3 5BC"
    "CB17;=;=;=;110D 116C 11AE;=;110D 116C 11AE"
    "D835 DC49;=;=;=;=;56;56"
    "FF1E;=;=;=;=;3E;3E"
    "D12A;=;=;=;1110 1164 11BD;=;1110 1164 11BD"
    "C940;=;=;=;110C 1170 11B3;=;110C 1170 11B3"
    "C2AE;=;=;=;1109 1173 11B1;=;1109 1173 11B1"
    "B9E4;=;=;=;1106 1162;=;1106 1162"
    "C220;=;=;=;1109 116E 11AF;=;1109 116E 11AF"
    "AD5C;=;=;=;1100 116D 11B3;=;1100 116D 11B3"
    "C950;=;=;=;110C 1171;=;110C 1171"
    "D838 DC5C;=;=;=;=;43E;43E"
    "CED9;=;=;=;110F 1164 11B8;=;110F 1164 11B8"
    "FE8C;=;=;=;=;626;64A 654"
    "C7BD;=;=;=;110C 1162 11B8;=;110C 1162 11B8"
    "AC40;=;=;=;1100 1163 11AF;=;1100 1163 11AF"
    "B1FE;=;=;=;1102 116D 11BD;=;1102 116D 11BD"
    "D87E DCF7;=;=;D84E DE8D;D84E DE8D;D84E DE8D;D84E DE8D"
    "F9C3;=;=;907C;907C;907C;907C"
    "61 827 315 300 5AE 62;41 827 315 300 5AE 42;=;61 5AE 827 300 315 62;61 5AE 827 300 315 62;61 5AE 827 300 315 62;61 5AE 827 300 315 62"
    "61 302F D834 DD6D 302E 59A 62;41 302F D834 DD6D 302E 59A 42;=;61 59A 302F 302E D834 DD6D 62;61 59A 302F 302E D834 DD6D 62;61 59A 302F 302E D834 DD6D 62;61 59A 302F 302E D834 DD6D 62"
    "61 315 300 5AE 74A 62;41 315 300 5AE 74A 42;=;E0 5AE 74A 315 62;61 5AE 300 74A 315 62;E0 5AE 74A 315 62;61 5AE 300 74A 315 62"
    "B47 334 B57;=;=;=;=;=;="
    "61 D806 DC39 5B0 94D 3099 62;41 D806 DC39 5B0 94D 3099 42;=;61 3099 D806 DC39 94D 5B0 62;61 3099 D806 DC39 94D 5B0 62;61 3099 D806 DC39 94D 5B0 62;61 3099 D806 DC39 94D 5B0 62"
    "61 315 300 5AE 30F 62;41 315 300 5AE 30F 42;=;E0 5AE 30F 315 62;61 5AE 300 30F 315 62;E0 5AE 30F 315 62;61 5AE 300 30F 315 62"
    "1F29 301 345;1F29 301 399;1F21 301 345;1F9D;397 314 301 345;1F9D;397 314 301 345"
    "61 35E 345 35D 35C 62;41 35E 399 35D 35C 42;=;61 35C 35E 35D 345 62;61 35C 35E 35D 345 62;61 35C 35E 35D 345 62;61 35C 35E 35D 345 62"
    "168 301;=;169 301;1E78;55 303 301;1E78;55 303 301"
    "D4 309;=;F4 309;1ED4;4F 302 309;1ED4;4F 302 309"
    "61 20D9 D81B DFF0 334 62;41 20D9 D81B DFF0 334 42;=;61 20D9 334 D81B DFF0 62;61 20D9 334 D81B DFF0 62;61 20D9 334 D81B DFF0 62;61 20D9 334 D81B DFF0 62"
    "61 302B 300 5AE D834 DD6D 62;41 302B 300 5AE D834 DD6D 42;=;E0 D834 DD6D 302B 5AE 62;61 D834 DD6D 302B 5AE 300 62;E0 D834 DD6D 302B 5AE 62;61 D834 DD6D 302B 5AE 300 62"
    "1FA9 301;1F69 399 301;1FA1 301;1FAD;3A9 314 301 345;1FAD;3A9 314 301 345"
    "61 315 300 5AE A6F1 62;41 315 300 5AE A6F1 42;=;E0 5AE A6F1 315 62;61 5AE 300 A6F1 315 62;E0 5AE A6F1 315 62;61 5AE 300 A6F1 315 62"
    "1F19 340;=;1F11 340;1F1B;395 314 300;1F1B;395 314 300"
    "1102 334 116B;=;=;=;=;=;="
    "1A0 323;=;1A1 323;1EE2;4F 31B 323;1EE2;4F 31B 323"
    "61 315 300 5AE D838 DC06 62;41 315 300 5AE D838 DC06 42;=;E0 5AE D838 DC06 315 62;61 5AE 300 D838 DC06 315 62;E0 5AE D838 DC06 315 62;61 5AE 300 D838 DC06 315 62"
    "61 34B 315 300 5AE 62;41 34B 315 300 5AE 42;=;61 5AE 34B 300 315 62;61 5AE 34B 300 315 62;61 5AE 34B 300 315 62;61 5AE 34B 300 315 62"
    "61 59B 59A 316 1DFA 62;41 59B 59A 316 1DFA 42;=;61 1DFA 59B 316 59A 62;61 1DFA 59B 316 59A 62;61 1DFA 59B 316 59A 62;61 1DFA 59B 316 59A 62"
    "61 1CDB 315 300 5AE 62;41 1CDB 315 300 5AE 42;=;61 5AE 1CDB 300 315 62;61 5AE 1CDB 300 315 62;61 5AE 1CDB 300 315 62;61 5AE 1CDB 300 315 62"
    "61 D838 DD33 315 300 5AE 62;41 D838 DD33 315 300 5AE 42;=;61 5AE D838 DD33 300 315 62;61 5AE D838 DD33 300 315 62;61 5AE D838 DD33 300 315 62;61 5AE D838 DD33 300 315 62"
    "1F6E 345;1F6E 399;1F66 345;1FAE;3A9 313 342 345;1FAE;3A9 313 342 345"
    "1F29 345 340;1F29 399 340;1F21 345 340;1F9B;397 314 300 345;1F9B;397 314 300 345"
    "61 315 300 5AE 344 62;41 315 300 5AE 344 42;=;E0 5AE 308 301 315 62;61 5AE 300 308 301 315 62;E0 5AE 308 301 315 62;61 5AE 300 308 301 315 62"
    "61 59A 316 1DFA 33B 62;41 59A 316 1DFA 33B 42;=;61 1DFA 316 33B 59A 62;61 1DFA 316 33B 59A 62;61 1DFA 316 33B 59A 62;61 1DFA 316 33B 59A 62"
    "1FB3 342;391 399 342;=;1FB7;3B1 342 345;1FB7;3B1 342 345"
    "61 315 300 5AE 20D1 62;41 315 300 5AE 20D1 42;=;E0 5AE 20D1 315 62;61 5AE 300 20D1 315 62;E0 5AE 20D1 315 62;61 5AE 300 20D1 315 62"
    "1F20 300 345;1F28 300 399;=;1F92;3B7 313 300 345;1F92;3B7 313 300 345"
    "1A0 309;=;1A1 309;1EDE;4F 31B 309;1EDE;4F 31B 309"
    "1F65 345;1F6D 399;=;1FA5;3C9 314 301 345;1FA5;3C9 314 301 345"
    "61 D834 DD81 59A 316 1DFA 62;41 D834 DD81 59A 316 1DFA 42;=;61 1DFA D834 DD81 316 59A 62;61 1DFA D834 DD81 316 59A 62;61 1DFA D834 DD81 316 59A 62;61 1DFA D834 DD81 316 59A 62"
    "61 1DCD 345 35D 35C 62;41 1DCD 399 35D 35C 42;=;61 35C 1DCD 35D 345 62;61 35C 1DCD 35D 345 62;61 35C 1DCD 35D 345 62;61 35C 1DCD 35D 345 62"
    "D804 DFC2 D804 DFC5 D804 DFB8;=;=;D804 DFC5 D804 DFC7;D804 DFC2 D804 DFC2 D804 DFC2 D804 DFB8;D804 DFC5 D804 DFC7;D804 DFC2 D804 DFC2 D804 DFC2 D804 DFB8"
    "61 315 300 5AE D803 DD26 62;41 315 300 5AE D803 DD26 42;=;E0 5AE D803 DD26 315 62;61 5AE 300 D803 DD26 315 62;E0 5AE D803 DD26 315 62;61 5AE 300 D803 DD26 315 62"
    "1F29 341 345;1F29 341 399;1F21 341 345;1F9D;397 314 301 345;1F9D;397 314 301 345"
    "61 A67A 315 300 5AE 62;41 A67A 315 300 5AE 42;=;61 5AE A67A 300 315 62;61 5AE A67A 300 315 62;61 5AE A67A 300 315 62;61 5AE A67A 300 315 62"
    "D87E DDF8;=;=;4A6E;4A6E;4A6E;4A6E"
    "61 D838 DC12 315 300 5AE 62;41 D838 DC12 315 300 5AE 42;=;61 5AE D838 DC12 300 315 62;61 5AE D838 DC12 300 315 62;61 5AE D838 DC12 300 315 62;61 5AE D838 DC12 300 315 62"
    "61 A8E6 315 300 5AE 62;41 A8E6 315 300 5AE 42;=;61 5AE A8E6 300 315 62;61 5AE A8E6 300 315 62;61 5AE A8E6 300 315 62;61 5AE A8E6 300 315 62"
    "61 59A 316 1DFA 85A 62;41 59A 316 1DFA 85A 42;=;61 1DFA 316 85A 59A 62;61 1DFA 316 85A 59A 62;61 1DFA 316 85A 59A 62;61 1DFA 316 85A 59A 62"
    "1F51 341;1F59 341;=;1F55;3C5 314 301;1F55;3C5 314 301"
    "61 617 315 300 5AE 62;41 617 315 300 5AE 42;=;61 5AE 617 300 315 62;61 5AE 617 300 315 62;61 5AE 617 300 315 62;61 5AE 617 300 315 62"
    "F5B 334 FB7;=;=;=;=;=;="
    "61 337 D81B DFF0 334 62;41 337 D81B DFF0 334 42;=;61 337 334 D81B DFF0 62;61 337 334 D81B DFF0 62;61 337 334 D81B DFF0 62;61 337 334 D81B DFF0 62"
    "61 ECA F71 EC8 EB8 62;41 ECA F71 EC8 EB8 42;=;61 EB8 ECA EC8 F71 62;61 EB8 ECA EC8 F71 62;61 EB8 ECA EC8 F71 62;61 EB8 ECA EC8 F71 62"
    "61 1DD3 315 300 5AE 62;41 1DD3 315 300 5AE 42;=;61 5AE 1DD3 300 315 62;61 5AE 1DD3 300 315 62;61 5AE 1DD3 300 315 62;61 5AE 1DD3 300 315 62"
    "61 670 711 670 652 62;41 670 711 670 652 42;=;61 652 670 670 711 62;61 652 670 670 711 62;61 652 670 670 711 62;61 652 670 670 711 62"
    "61 315 300 5AE 1ABC 62;41 315 300 5AE 1ABC 42;=;E0 5AE 1ABC 315 62;61 5AE 300 1ABC 315 62;E0 5AE 1ABC 315 62;61 5AE 300 1ABC 315 62"
    "61 D803 DF83 59A 316 1DFA 62;41 D803 DF83 59A 316 1DFA 42;=;61 1DFA D803 DF83 316 59A 62;61 1DFA D803 DF83 316 59A 62;61 1DFA D803 DF83 316 59A 62;61 1DFA D803 DF83 316 59A 62"
    "61 D803 DEFE 59A 316 1DFA 62;41 D803 DEFE 59A 316 1DFA 42;=;61 1DFA D803 DEFE 316 59A 62;61 1DFA D803 DEFE 316 59A 62;61 1DFA D803 DEFE 316 59A 62;61 1DFA D803 DEFE 316 59A 62"
    "1101 334 1173;=;=;=;=;=;="
    "61 315 300 5AE 365 62;41 315 300 5AE 365 42;=;E0 5AE 365 315 62;61 5AE 300 365 315 62;E0 5AE 365 315 62;61 5AE 300 365 315 62"
    "61 82B 315 300 5AE 62;41 82B 315 300 5AE 42;=;61 5AE 82B 300 315 62;61 5AE 82B 300 315 62;61 5AE 82B 300 315 62;61 5AE 82B 300 315 62"
    "61 D834 DD8A 59A 316 1DFA 62;41 D834 DD8A 59A 316 1DFA 42;=;61 1DFA D834 DD8A 316 59A 62;61 1DFA D834 DD8A 316 59A 62;61 1DFA D834 DD8A 316 59A 62;61 1DFA D834 DD8A 316 59A 62"
    "61 D804 DD00 315 300 5AE 62;41 D804 DD00 315 300 5AE 42;=;61 5AE D804 DD00 300 315 62;61 5AE D804 DD00 300 315 62;61 5AE D804 DD00 300 315 62;61 5AE D804 DD00 300 315 62"
    "228 306;=;229 306;1E1C;45 327 306;1E1C;45 327 306"
    "61 315 300 5AE 1DC0 62;41 315 300 5AE 1DC0 42;=;E0 5AE 1DC0 315 62;61 5AE 300 1DC0 315 62;E0 5AE 1DC0 315 62;61 5AE 300 1DC0 315 62"
    "61 59A 316 1DFA 6EA 62;41 59A 316 1DFA 6EA 42;=;61 1DFA 316 6EA 59A 62;61 1DFA 316 6EA 59A 62;61 1DFA 316 6EA 59A 62;61 1DFA 316 6EA 59A 62"
    "61 D81A DEF1 D81B DFF0 334 62;41 D81A DEF1 D81B DFF0 334 42;=;61 D81A DEF1 334 D81B DFF0 62;61 D81A DEF1 334 D81B DFF0 62;61 D81A DEF1 334 D81B DFF0 62;61 D81A DEF1 334 D81B DFF0 62"
    "49 344;=;69 344;1E2E;49 308 301;1E2E;49 308 301"
    "61 315 300 5AE 1DC1 62;41 315 300 5AE 1DC1 42;=;E0 5AE 1DC1 315 62;61 5AE 300 1DC1 315 62;E0 5AE 1DC1 315 62;61 5AE 300 1DC1 315 62"
    "3C5 344;3A5 344;=;3B0;3C5 308 301;3B0;3C5 308 301"
    "61 D804 DFCF 5B0 94D 3099 62;41 D804 DFCF 5B0 94D 3099 42;=;61 3099 D804 DFCF 94D 5B0 62;61 3099 D804 DFCF 94D 5B0 62;61 3099 D804 DFCF 94D 5B0 62;61 3099 D804 DFCF 94D 5B0 62"
    "61 A8ED 315 300 5AE 62;41 A8ED 315 300 5AE 42;=;61 5AE A8ED 300 315 62;61 5AE A8ED 300 315 62;61 5AE A8ED 300 315 62;61 5AE A8ED 300 315 62"
    "1F61 345 341;1F69 399 341;=;1FA5;3C9 314 301 345;1FA5;3C9 314 301 345"
    "61 315 300 5AE D800 DF7A 62;41 315 300 5AE D800 DF7A 42;=;E0 5AE D800 DF7A 315 62;61 5AE 300 D800 DF7A 315 62;E0 5AE D800 DF7A 315 62;61 5AE 300 D800 DF7A 315 62"
    "61 135E 315 300 5AE 62;41 135E 315 300 5AE 42;=;61 5AE 135E 300 315 62;61 5AE 135E 300 315 62;61 5AE 135E 300 315 62;61 5AE 135E 300 315 62"
    "61 59A 316 1DFA 748 62;41 59A 316 1DFA 748 42;=;61 1DFA 316 748 59A 62;61 1DFA 316 748 59A 62;61 1DFA 316 748 59A 62;61 1DFA 316 748 59A 62"
    "61 369 315 300 5AE 62;41 369 315 300 5AE 42;=;61 5AE 369 300 315 62;61 5AE 369 300 315 62;61 5AE 369 300 315 62;61 5AE 369 300 315 62"
    "94 CD A7 96 244 EB 75 88 10D 226 E1 18A D835 DEF4 1B9 23C 216 121;94 CD A7 96 244 CB 55 88 10C 226 C1 18A D835 DEF4 1B8 23B 216 120;94 ED A7 96 289 EB 75 88 10D 227 E1 257 D835 DEF4 1B9 23C 217 121;=;94 49 301 A7 96 244 65 308 75 88 63 30C 41 307 61 301 18A D835 DEF4 1B9 23C 55 311 67 307;94 CD A7 96 244 EB 75 88 10D 226 E1 18A 3A3 1B9 23C 216 121;94 49 301 A7 96 244 65 308 75 88 63 30C 41 307 61 301 18A 3A3 1B9 23C 55 311 67 307"
    "2DF2 1171 330 3A3 AD 104 FE2A 343 4DF 232;2DF2 1171 330 3A3 AD 104 FE2A 343 4DE 232;2DF2 1171 330 3C3 AD 105 FE2A 343 4DF 233;2DF2 1171 330 3A3 AD 104 FE2A 313 4DF 232;2DF2 1171 330 3A3 AD 41 328 FE2A 313 437 308 59 304;2DF2 1171 330 3A3 AD 104 FE2A 313 4DF 232;2DF2 1171 330 3A3 AD 41 328 FE2A 313 437 308 59 304"
    "A0 15F A8E2 A4 AD;A0 15E A8E2 A4 AD;=;=;A0 73 327 A8E2 A4 AD;20 15F A8E2 A4 AD;20 73 327 A8E2 A4 AD"
    "116B 11AF D6B2 748 110E 1174;=;=;116B 11AF D6B2 748 CE3C;116B 11AF 1112 116D 11B1 748 110E 1174;116B 11AF D6B2 748 CE3C;116B 11AF 1112 116D 11B1 748 110E 1174"
    "A677 B3C 95F D82B DFF1 4C2;A677 B3C 95F D82B DFF1 4C1;=;B3C A677 92F 93C D82B DFF1 4C2;B3C A677 92F 93C D82B DFF1 436 306;B3C A677 92F 93C D82B DFF1 4C2;B3C A677 92F 93C D82B DFF1 436 306"
    "D83E DEC6 8FE;=;=;=;=;=;="
    "130 307;=;69 307 307;=;49 307 307;=;49 307 307"
    "653;=;=;=;=;=;="
    "210E 10E 1C5 1DFD 62 A76E A6F0;210E 10E 1C4 1DFD 42 A76E A6F0;210E 10F 1C6 1DFD 62 A76F A6F0;=;210E 44 30C 1C5 1DFD 62 A76E A6F0;68 10E 44 17E 1DFD 62 A76E A6F0;68 44 30C 44 7A 1DFD 30C 62 A76E A6F0"
    "45C D2;40C D2;45C F2;=;43A 301 4F 300;=;43A 301 4F 300"
    "DC03 C43E 1FE6 DBF5 1AC1 FF4C B3;DC03 C43E 3A5 342 DBF5 1AC1 FF2C B3;=;=;DC03 110A 116C 11B9 3C5 342 DBF5 1AC1 FF4C B3;DC03 C43E 1FE6 DBF5 1AC1 6C 33;DC03 110A 116C 11B9 3C5 342 DBF5 1AC1 6C 33"
    "A7A7 33A1 D801 DC21;A7A6 33A1 D801 DC21;A7A7 33A1 D801 DC49;=;=;A7A7 6D 32 D801 DC21;A7A7 6D 32 D801 DC21"
    "39 20E 248 16C 173 1FE C2 4B 228 1D5 1A2 182 15A EA 12F 226 23A 13C D83B DE10 29 1AF 121 11F 24 142;39 20E 248 16C 172 1FE C2 4B 228 1D5 1A2 182 15A CA 12E 226 23A 13B D83B DE10 29 1AF 120 11E 24 141;39 20F 249 16D 173 1FF E2 6B 229 1D6 1A3 183 15B EA 12F 227 2C65 13C D83B DE10 29 1B0 121 11F 24 142;=;39 4F 311 248 55 306 75 328 D8 301 41 302 4B 45 327 55 308 304 1A2 182 53 301 65 302 69 328 41 307 23A 6C 327 D83B DE10 29 55 31B 67 307 67 306 24 142;39 20E 248 16C 173 1FE C2 4B 228 1D5 1A2 182 15A EA 12F 226 23A 13C 641 29 1AF 121 11F 24 142;39 4F 311 248 55 306 75 328 D8 301 41 302 4B 45 327 55 308 304 1A2 182 53 301 65 302 69 328 41 307 23A 6C 327 641 29 55 31B 67 307 67 306 24 142"
    "A953;=;=;=;=;=;="
    "D802 DE39 22C;=;D802 DE39 22D;=;D802 DE39 4F 303 304;=;D802 DE39 4F 303 304"
    "203 243;202 243;203 180;=;61 311 243;=;61 311 243"
    "1171 1104 318 A8E0 ECA 11BF 11AC;=;=;1171 1104 ECA 318 A8E0 11BF 11AC;1171 1104 ECA 318 A8E0 11BF 11AC;1171 1104 ECA 318 A8E0 11BF 11AC;1171 1104 ECA 318 A8E0 11BF 11AC"
    "20F;20E;=;=;6F 311;=;6F 311"
    "1F00 D85A DC7A DFFE 9A DFF0 108 FEDA D835 DDD6 CE0 248;1F08 D85A DC7A DFFE 9A DFF0 108 FEDA D835 DDD6 CE0 248;1F00 D85A DC7A DFFE 9A DFF0 109 FEDA D835 DDD6 CE0 249;=;3B1 313 D85A DC7A DFFE 9A DFF0 43 302 FEDA D835 DDD6 CE0 248;1F00 D85A DC7A DFFE 9A DFF0 108 643 43 CE0 248;3B1 313 D85A DC7A DFFE 9A DFF0 43 302 643 43 CE0 248"
    "2D15 2DF2 1111;10B5 2DF2 1111;=;=;=;=;="
    "A8F0 739 D834 DDAB D83A DCD1 1166;=;=;739 D83A DCD1 A8F0 D834 DDAB 1166;739 D83A DCD1 A8F0 D834 DDAB 1166;739 D83A DCD1 A8F0 D834 DDAB 1166;739 D83A DCD1 A8F0 D834 DDAB 1166"
    "11AE;=;=;=;=;=;="
    "152;=;153;=;=;=;="
    "1B4 150 35 14B 18D 170 1F0 148 55 166 14A 58 7EE 40 200 228 D9;1B3 150 35 14A 18D 170 4A 30C 147 55 166 14A 58 7EE 40 200 228 D9;1B4 151 35 14B 18D 171 1F0 148 75 167 14B 78 7EE 40 201 229 F9;=;1B4 4F 30B 35 14B 18D 55 30B 6A 30C 6E 30C 55 166 14A 58 7EE 40 41 30F 45 327 55 300;=;1B4 4F 30B 35 14B 18D 55 30B 6A 30C 6E 30C 55 166 14A 58 7EE 40 41 30F 45 327 55 300"
    "1A1 205 142 206 108 249 D835 DCB2 140 104;1A0 204 141 206 108 248 D835 DCB2 13F 104;1A1 205 142 207 109 249 D835 DCB2 140 105;=;6F 31B 65 30F 142 45 311 43 302 249 D835 DCB2 140 41 328;1A1 205 142 206 108 249 57 6C B7 104;6F 31B 65 30F 142 45 311 43 302 249 57 6C B7 41 328"
    "CAF3 3A3 1CD8 DC0D 1B0 7F1 1107;CAF3 3A3 1CD8 DC0D 1AF 7F1 1107;CAF3 3C3 1CD8 DC0D 1B0 7F1 1107;=;110D 116A 11C2 3A3 1CD8 DC0D 75 31B 7F1 1107;=;110D 116A 11C2 3A3 1CD8 DC0D 75 31B 7F1 1107"
    "D81B DE54 B3 D83C DDAD 515 229 DE D805 DC01 215 3A3 2F25;D81B DE54 B3 D83C DDAD 514 228 DE D805 DC01 214 3A3 2F25;D81B DE74 B3 D83C DDAD 515 229 FE D805 DC01 215 3C2 2F25;=;D81B DE54 B3 D83C DDAD 515 65 327 DE D805 DC01 75 30F 3A3 2F25;D81B DE54 33 D83C DDAD 515 229 DE D805 DC01 215 3A3 5973;D81B DE54 33 D83C DDAD 515 65 327 DE D805 DC01 75 30F 3A3 5973"
    "235 189 D835 DCF9 B8 E7 163 94;235 189 D835 DCF9 B8 C7 162 94;235 256 D835 DCF9 B8 E7 163 94;=;235 189 D835 DCF9 B8 63 327 74 327 94;235 189 70 20 327 E7 163 94;235 189 70 20 327 63 327 74 327 94"
    "677 486 AD 17C D802 DE39 1D4 AAB7 20E7 1E3 D838 DC5B;677 486 AD 17B D802 DE39 1D3 AAB7 20E7 1E2 D838 DC5B;=;=;677 486 AD 7A D802 DE39 307 75 30C AAB7 20E7 E6 304 D838 DC5B;6C7 674 486 AD 17C D802 DE39 1D4 AAB7 20E7 1E3 43B;6C7 674 486 AD 7A D802 DE39 307 75 30C AAB7 20E7 E6 304 43B"
    "A8C4;=;=;=;=;=;="
    "2E 1B4 182 6DA 1EF1 11C2 D80D D803 DFBA 1D6 ABA3;2E 1B3 182 6DA 1EF0 11C2 D80D D803 DFBA 1D5 13D3;2E 1B4 183 6DA 1EF1 11C2 D80D D803 DFBA 1D6 ABA3;=;2E 1B4 182 6DA 75 31B 323 11C2 D80D D803 DFBA 75 308 304 ABA3;=;2E 1B4 182 6DA 75 31B 323 11C2 D80D D803 DFBA 75 308 304 ABA3"
    "11B6 1108 F8;11B6 1108 D8;=;=;=;=;="
    "8F1 1C1 4B;=;8F1 1C1 6B;=;=;=;="
    "D83C DD3B 6E7 D801 DDB5;D83C DD3B 6E7 D801 DD8E;=;=;=;4C 6E7 D801 DDB5;4C 6E7 D801 DDB5"
    "D835 DE58 1DD4;=;=;=;=;63 1DD4;63 1DD4"
    "B0D0 D22D CC20 1112 11A7 116A C160 110C 1172 B465;=;=;B0D0 D22D CC20 1112 11A7 116A C160 C96C B465;1102 1163 1110 116E 11A8 110D 1175 11BB 1112 11A7 116A 1109 1167 11B3 110C 1172 1103 116E 11BC;B0D0 D22D CC20 1112 11A7 116A C160 C96C B465;1102 1163 1110 116E 11A8 110D 1175 11BB 1112 11A7 116A 1109 1167 11B3 110C 1172 1103 116E 11BC"
    "58C4 DFF0 CE2B 10C3 9F D804 DDC0 1A76 D838 DC27 FA2 1CD9;=;58C4 DFF0 CE2B 2D23 9F D804 DDC0 1A76 D838 DC27 FA2 1CD9;58C4 DFF0 CE2B 10C3 9F D804 DDC0 1A76 D838 DC27 FA1 FB7 1CD9;58C4 DFF0 110E 1173 11B2 10C3 9F D804 DDC0 1A76 D838 DC27 FA1 FB7 1CD9;58C4 DFF0 CE2B 10C3 9F D804 DDC0 1A76 D838 DC27 FA1 FB7 1CD9;58C4 DFF0 110E 1173 11B2 10C3 9F D804 DDC0 1A76 D838 DC27 FA1 FB7 1CD9"
    "1E8 D803 DD50 D800 DEE0 CEC6;=;1E9 D803 DD70 D800 DEE0 CEC6;=;4B 30C D803 DD50 D800 DEE0 110F 1163 11C1;=;4B 30C D803 DD50 D800 DEE0 110F 1163 11C1"
    "81C 1161 D833 DF98 FC CBC 220C;81C 1161 D833 DF98 DC CBC 220C;=;=;81C 1161 D833 DF98 75 CBC 308 220B 338;=;81C 1161 D833 DF98 75 CBC 308 220B 338"
    "41 307 130 49 2B0;=;61 307 69 307 69 2B0;226 130 49 2B0;41 307 49 307 49 2B0;226 130 49 68;41 307 49 307 49 68"
    "D835 DF63 110F DFF4;=;=;=;=;39E 110F DFF4;39E 110F DFF4"
    "1173 FE29 1174 C85B BCD B741 1CED;=;=;=;1173 FE29 1174 110C 1168 11AE BCD 1104 1173 11C0 1CED;=;1173 FE29 1174 110C 1168 11AE BCD 1104 1173 11C0 1CED"
    "B532 11B8 11A7 1111 D834 DD7F D811 DC3B 230 D1;=;B532 11B8 11A7 1111 D834 DD7F D811 DC3B 231 F1;=;1104 1161 11A9 11B8 11A7 1111 D834 DD7F D811 DC3B 4F 307 304 4E 303;=;1104 1161 11A9 11B8 11A7 1111 D834 DD7F D811 DC3B 4F 307 304 4E 303"
    "12E;=;12F;=;49 328;=;49 328"
    "1AB0 8D3 596 1EF 7E 19D D835 DC0B 301 4B;1AB0 8D3 596 1EE 7E 19D D835 DC0B 301 4B;1AB0 8D3 596 1EF 7E 272 D835 DC0B 301 6B;8D3 596 1AB0 1EF 7E 19D D835 DC0B 301 4B;8D3 596 1AB0 292 30C 7E 19D D835 DC0B 301 4B;8D3 596 1AB0 1EF 7E 19D 139 4B;8D3 596 1AB0 292 30C 7E 19D 4C 301 4B"
    "D835 DFCA 13C8;=;D835 DFCA AB98;=;=;3DC 13C8;3DC 13C8"
    "1DD3 1161 1164 D5E1 C33F;=;=;=;1DD3 1161 1164 1112 1165 11C0 110A 1163 11B6;=;1DD3 1161 1164 1112 1165 11C0 110A 1163 11B6"
    "C12A 2DFD D860 DD3E C9 F9FD D80F DE05 15C A7CC 20D0 D887 DF22;=;C12A 2DFD D860 DD3E E9 F9FD D80F DE05 15D A7CD 20D0 D887 DF22;C12A 2DFD D860 DD3E C9 4EC0 D80F DE05 15C A7CC 20D0 D887 DF22;1109 1165 11B5 2DFD D860 DD3E 45 301 4EC0 D80F DE05 53 302 A7CC 20D0 D887 DF22;C12A 2DFD D860 DD3E C9 4EC0 D80F DE05 15C A7CC 20D0 D887 DF22;1109 1165 11B5 2DFD D860 DD3E 45 301 4EC0 D80F DE05 53 302 A7CC 20D0 D887 DF22"
    "D846 DCD2 248 FA4A 23B 1B1;=;D846 DCD2 249 FA4A 23C 28A;D846 DCD2 248 7422 23B 1B1;D846 DCD2 248 7422 23B 1B1;D846 DCD2 248 7422 23B 1B1;D846 DCD2 248 7422 23B 1B1"
    "FD 22F 1BB 1CE6;DD 22E 1BB 1CE6;=;=;79 301 6F 307 1BB 1CE6;=;79 301 6F 307 1BB 1CE6"
    "18A 2E 6E4;=;257 2E 6E4;=;=;=;="
    "CB57 1106 C1D2 11C1 1DCA CF89 A8E7 483 11B3 1110;=;=;=;110D 116E 11B6 1106 1109 116B 11B5 11C1 1DCA 110F 116A 11C0 A8E7 483 11B3 1110;=;110D 116E 11B6 1106 1109 116B 11B5 11C1 1DCA 110F 116A 11C0 A8E7 483 11B3 1110"
    "1B3 DFFD CB AB70 72 245 D804 DD34;1B3 DFFD CB 13A0 52 245 D804 DD34;1B4 DFFD EB AB70 72 28C D804 DD34;=;1B3 DFFD 45 308 AB70 72 245 D804 DD34;=;1B3 DFFD 45 308 AB70 72 245 D804 DD34"
    "337 FE86 1175 14F EB D80A 3231 A6F1 95 FC5D;337 FE86 1175 14E CB D80A 3231 A6F1 95 FC5D;=;=;337 FE86 1175 6F 306 65 308 D80A 3231 A6F1 95 FC5D;337 624 1175 14F EB D80A 28 682A 29 A6F1 95 649 670;337 648 654 1175 6F 306 65 308 D80A 28 682A 29 A6F1 95 649 670"
    "1B6F A8EF D83E DFF3 D83B DE16 1AC9 30AC 24E 302D D835 DF52 1B73;=;1B6F A8EF D83E DFF3 D83B DE16 1AC9 30AC 24F 302D D835 DF52 1B73;=;1B6F A8EF D83E DFF3 D83B DE16 1AC9 30AB 3099 24E 302D D835 DF52 1B73;1B6F A8EF 33 62B 1AC9 30AC 24E 302D 3BA 1B73;1B6F A8EF 33 62B 1AC9 30AB 3099 24E 302D 3BA 1B73"
    "DF DF 130 AD 12F CD 300;53 53 53 53 130 AD 12E CD 300;DF DF 69 307 AD 12F ED 300;=;DF DF 49 307 AD 69 328 49 301 300;=;DF DF 49 307 AD 69 328 49 301 300"
    "D803 DCA0 27 FC44 D80F DF5E 1A7A D3B B619 3A9;=;D803 DCE0 27 FC44 D80F DF5E 1A7A D3B B619 3C9;D803 DCA0 27 FC44 D80F DF5E D3B 1A7A B619 3A9;D803 DCA0 27 FC44 D80F DF5E D3B 1A7A 1104 1169 11B0 3A9;D803 DCA0 27 644 64A D80F DF5E D3B 1A7A B619 3A9;D803 DCA0 27 644 64A D80F DF5E D3B 1A7A 1104 1169 11B0 3A9"
    "98 FB FAD9 12C D838 DC48 FE25 357 32EE 170;98 DB FAD9 12C D838 DC48 FE25 357 32EE 170;98 FB FAD9 12D D838 DC48 FE25 357 32EE 171;98 FB 9F8E 12C D838 DC48 FE25 357 32EE 170;98 75 302 9F8E 49 306 D838 DC48 FE25 357 32EE 55 30B;98 FB 9F8E 12C 44D FE25 357 30DE 170;98 75 302 9F8E 49 306 44D FE25 357 30DE 55 30B"
    "5A7 11A7 1169 D5AF 302B;=;=;=;5A7 11A7 1169 1112 1164 11AA 302B;=;5A7 11A7 1169 1112 1164 11AA 302B"
    "2E;=;=;=;=;=;="
    ))

(deftest unicode-case-conversion
  (dolist (line *unicode-cases*)
    (destructuring-bind (input upper lower &rest forms) (unicode-case-fields line)
      (declare (ignore forms))
      (let ((name (unicode-hex input)))
        (is-equal (list name :upper (unicode-hex upper))
                  (list name :upper (unicode-hex (clairn/js/unicode::js-string-upcase input))))
        (is-equal (list name :lower (unicode-hex lower))
                  (list name :lower (unicode-hex (clairn/js/unicode::js-string-downcase input))))
        (when (string= upper input)
          (is (eq input (clairn/js/unicode::js-string-upcase input))))
        (when (string= lower input)
          (is (eq input (clairn/js/unicode::js-string-downcase input))))))))

(deftest unicode-normalization
  (dolist (line *unicode-cases*)
    (destructuring-bind (input upper lower nfc nfd nfkc nfkd) (unicode-case-fields line)
      (declare (ignore upper lower))
      (let ((name (unicode-hex input)))
        (loop for form in '(:nfc :nfd :nfkc :nfkd)
              for expected in (list nfc nfd nfkc nfkd)
              do (is-equal (list name form (unicode-hex expected))
                           (list name form (unicode-hex (clairn/js/unicode::js-string-normalize input form))))
                 (when (string= expected input)
                   (is (eq input (clairn/js/unicode::js-string-normalize input form))))
                 ;; a normalized string stays as it is
                 (is (eq expected (clairn/js/unicode::js-string-normalize expected form)))
                 ;; after text that needs nothing: only the end is rebuilt
                 (is-equal (list name form :prefix (unicode-hex expected))
                           (list name form :prefix
                                 (unicode-hex
                                  (subseq (clairn/js/unicode::js-string-normalize
                                           (concatenate 'string "ab 1" input) form)
                                          4)))))))))

(deftest unicode-normalization-long
  ;; more marks than the buffer starts with, in the wrong order
  (let* ((n 300)
         (input (make-string (1+ (* 2 n))))
         (expected (make-string (1+ (* 2 n)))))
    (setf (char input 0) #\a (char expected 0) #\a)
    (dotimes (i n)
      (setf (char input (+ 1 (* 2 i))) (code-char #x301)
            (char input (+ 2 (* 2 i))) (code-char #x323)
            (char expected (+ 1 i)) (code-char #x323)
            (char expected (+ 1 n i)) (code-char #x301)))
    (is-equal expected (clairn/js/unicode::js-string-normalize input :nfd))
    (setf (char expected 0) (code-char #x1EA1))
    (is-equal (concatenate 'string (subseq expected 0 1) (subseq expected 2))
              (clairn/js/unicode::js-string-normalize input :nfc)))
  ;; a long decomposition at the end of a long string
  (let* ((input (concatenate 'string (make-string 200 :initial-element (code-char #xE9))
                             (string (code-char #xFDFA))))
         (result (clairn/js/unicode::js-string-normalize input :nfkd)))
    (is-equal (+ 400 18) (length result))
    (is-equal #x65 (char-code (char result 0)))
    (is-equal #x301 (char-code (char result 399)))
    (is-equal #x645 (char-code (char result 417))))
  ;; Hangul: every syllable
  (let ((bad 0))
    (loop for code from #xAC00 to #xD7A3
          do (let* ((s (string (code-char code)))
                    (d (clairn/js/unicode::js-string-normalize s :nfd)))
               (unless (and (= (length d) (if (zerop (mod (- code #xAC00) 28)) 2 3))
                            (string= s (clairn/js/unicode::js-string-normalize d :nfc))
                            (eq s (clairn/js/unicode::js-string-normalize s :nfkc))
                            (string= d (clairn/js/unicode::js-string-normalize s :nfkd)))
                 (incf bad))))
    (is-equal 0 bad)))
