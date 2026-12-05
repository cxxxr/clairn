(defpackage :clairn-tests/encoding
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/encoding #:decode #:decode-utf8-strict #:encode #:get-encoding #:invalid-utf8
                                #:make-stream-decoder #:sniff-bom #:stream-decode))

(in-package :clairn-tests/encoding)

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

(deftest encoders
  ;; UTF-8 and the single-byte encodings; what the encoding has not is &#N;
  (is-equal '(#x61 #xDF #x80) (coerce (encode "aß€" "windows-1252") 'list))
  (is-equal (codes "a&#26085;") (coerce (encode "a日" "windows-1252") 'list))
  (is-equal '(#xC3 #x9F) (coerce (encode "ß" "UTF-8") 'list))
  (is-equal '(#xC3 #x9F) (coerce (encode "ß" "UTF-16LE") 'list))
  (is-equal nil (encode "ß" "Shift_JIS")))

(deftest utf8
  (is-equal "aé日😀" (decode (string-to-utf8 "aé日😀") "UTF-8"))
  (is-equal '(#xFFFD) (codes (decode (octets #x80) "UTF-8")))
  (is-equal '(#xFFFD #x41) (codes (decode (octets #xE3 #x81 #x41) "UTF-8")))
  (is-equal '(#xFFFD #xFFFD #xFFFD) (codes (decode (octets #xED #xA0 #x80) "UTF-8")))
  (is-equal '(#xFFFD) (codes (decode (octets #xF0 #x9F #x98) "UTF-8")))
  (is-equal '(#xFFFD #xFFFD) (codes (decode (octets #xC0 #xAF) "UTF-8"))))

(deftest utf8-strict
  (is-equal "aé日😀" (decode-utf8-strict (string-to-utf8 "aé日😀")))
  ;; U+FFFD itself is valid
  (is-equal '(#xFFFD) (codes (decode-utf8-strict (string-to-utf8 (string (code-char #xFFFD))))))
  (is-equal "" (decode-utf8-strict (octets)))
  (flet ((invalid-p (&rest bytes)
           (typep (handler-case (decode-utf8-strict (apply #'octets bytes)) (error (e) e))
                  'invalid-utf8)))
    (is (invalid-p #xE9 #x74 #xE9 #x0A))     ; Latin-1
    (is (invalid-p #x41 #x80))
    (is (invalid-p #xED #xA0 #x80))          ; a surrogate
    (is (invalid-p #xF0 #x9F #x98))          ; cut short
    (is (invalid-p #xC0 #xAF))))             ; overlong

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

(defun decode-by-bytes (octets encoding)
  "Decode OCTETS one byte a chunk, as TextDecoder with {stream: true} does:
the string and whether there was an error."
  (let ((decoder (make-stream-decoder encoding))
        (out '()) (errors nil))
    (flet ((chunk (bytes stream)
             (multiple-value-bind (s e) (stream-decode decoder bytes :stream stream)
               (push s out)
               (when e (setf errors t)))))
      (loop for b across octets do (chunk (octets b) t))
      (chunk (octets) nil))
    (values (apply #'concatenate 'string (nreverse out)) errors)))

(deftest stream-decode-chunks
  ;; one byte a chunk gives what decoding the whole does
  (dolist (c '(("Shift_JIS" #x93 #xFA #x96 #x7B #x61 #x82 #xA0 #x81)
                  ("Shift_JIS" #x81 #x20 #xA1 #x82)
                  ("EUC-JP" #xC6 #xFC #x8F #xB0 #xA1 #x8E #xB1 #x8F #xA1 #x41 #xC6)
                  ("ISO-2022-JP" #x1B #x24 #x42 #x46 #x7C #x4B #x5C #x1B #x28 #x42 #x61
                   #x1B #x28 #x49 #x31 #x1B #x28 #x4A #x5C #x1B #x24 #x42 #x46)
                  ("ISO-2022-JP" #x1B #x24 #x41 #x61 #x1B #x41 #x1B #x24 #x42 #x1B #x28 #x42 #x62 #x1B)
                  ("ISO-2022-JP" #x1B #x24 #x42 #x46 #x1B #x28 #x42 #x1B #x24)
                  ("EUC-KR" #xC7 #xD1 #x41 #xC7 #x20 #xC7)
                  ("Big5" #xA4 #xA4 #x88 #x62 #xA4)
                  ("gb18030" #xD6 #xD0 #x81 #x30 #x81 #x30 #x81 #x30 #x41 #x81 #x30 #x81)
                  ("UTF-16LE" #xFF #xFE #x41 #x00 #x3D #xD8 #x00 #xDE #x00 #xD8 #x41 #x00 #x41)
                  ("UTF-16BE" #xD8 #x3D #xDE #x00 #xDC #x00 #xD8 #x00)
                  ("windows-1252" #x41 #x80 #x81)))
    (let ((bytes (apply #'octets (rest c))))
      (is-equal (decode bytes (first c)) (decode-by-bytes bytes (first c)))))
  (is-equal '("日本" nil) (multiple-value-list (decode-by-bytes (octets #x93 #xFA #x96 #x7B) "Shift_JIS")))
  (is-equal (list (format nil "日~C" (code-char #xFFFD)) t) (multiple-value-list (decode-by-bytes (octets #x93 #xFA #x96) "Shift_JIS")))
  (is-equal '("A" nil) (multiple-value-list (stream-decode (make-stream-decoder "UTF-16LE") (octets #x41 0))))
  (is-equal '("" nil) (multiple-value-list (stream-decode (make-stream-decoder "UTF-16LE") (octets #x41) :stream t))))
