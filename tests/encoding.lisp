(defpackage :clairn.tests.encoding
  (:use :cl :clairn.test :clairn.encoding :clairn.util))

(in-package :clairn.tests.encoding)

(defun octets (&rest bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))

(defun codes (string) (map 'list #'char-code string))

(deftest encoding-labels
  (is-equal "UTF-8" (get-encoding "utf8"))
  (is-equal "Shift_JIS" (get-encoding " SJIS "))
  (is-equal "Shift_JIS" (get-encoding "x-sjis"))
  (is-equal "windows-1252" (get-encoding "ISO-8859-1"))
  (is-equal "EUC-JP" (get-encoding "euc-jp"))
  (is-equal nil (get-encoding "no-such")))

(deftest utf8
  (is-equal "aé日😀" (decode (string-to-utf8 "aé日😀") "UTF-8"))
  (is-equal '(#xFFFD) (codes (decode (octets #x80) "UTF-8")))
  (is-equal '(#xFFFD #x41) (codes (decode (octets #xE3 #x81 #x41) "UTF-8")))
  (is-equal '(#xFFFD #xFFFD #xFFFD) (codes (decode (octets #xED #xA0 #x80) "UTF-8")))
  (is-equal '(#xFFFD) (codes (decode (octets #xF0 #x9F #x98) "UTF-8")))
  (is-equal '(#xFFFD #xFFFD) (codes (decode (octets #xC0 #xAF) "UTF-8"))))

(deftest shift-jis
  ;; 羅生門
  (is-equal "羅生門" (decode (octets #x97 #x85 #x90 #xB6 #x96 #xE5) "Shift_JIS"))
  (is-equal "ｱA" (decode (octets #xB1 #x41) "Shift_JIS"))
  (is-equal (list #xFFFD #x20) (codes (decode (octets #x81 #x20) "Shift_JIS")))
  (is-equal '(#xFFFD) (codes (decode (octets #x97) "Shift_JIS"))))

(deftest euc-jp
  (is-equal "日本語" (decode (octets #xC6 #xFC #xCB #xDC #xB8 #xEC) "EUC-JP"))
  (is-equal "ｱ" (decode (octets #x8E #xB1) "EUC-JP")))

(deftest iso-2022-jp
  (is-equal "日本語abc"
            (decode (octets #x1B #x24 #x42 #x46 #x7C #x4B #x5C #x38 #x6C #x1B #x28 #x42
                            #x61 #x62 #x63)
                    "ISO-2022-JP")))

(deftest other-encodings
  (is-equal "é€" (decode (octets #xE9 #x80) "windows-1252"))
  (is-equal "aあ" (decode (octets #x61 #x00 #x42 #x30) "UTF-16LE"))
  (is-equal "한" (decode (octets #xC7 #xD1) "EUC-KR"))
  (is-equal "中" (decode (octets #xD6 #xD0) "GBK"))
  (is-equal "中" (decode (octets #xA4 #xA4) "Big5")))

(deftest bom
  (is-equal "UTF-8" (sniff-bom (octets #xEF #xBB #xBF #x41)))
  (is-equal "UTF-16LE" (sniff-bom (octets #xFF #xFE)))
  (is-equal nil (sniff-bom (octets #x41))))
