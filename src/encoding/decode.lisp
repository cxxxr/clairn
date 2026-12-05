;;;; Decoders of the WHATWG Encoding Standard, and the encoders of UTF-8
;;;; and the single-byte encodings.
;;;;
;;;; (decode octets "Shift_JIS") => string.  Malformed input becomes U+FFFD,
;;;; as the standard's "replacement" error mode says.

(defpackage :clairn/encoding/decode
  (:use :cl :clairn/util)
  (:import-from :clairn/encoding/tables
                #:*single-byte-indexes* #:*index-jis0208-source* #:*index-jis0212-source*
                #:*index-euc-kr-source* #:*index-big5-source* #:*index-gb18030-source*
                #:*gb18030-ranges*)
  (:import-from :clairn/encoding/labels #:*encoding-labels*)
  (:export #:get-encoding #:decode #:encode #:sniff-bom #:decode-utf8 #:encode-utf8
           #:utf8-decode-without-bom #:decode-utf8-strict #:invalid-utf8
           #:make-stream-decoder #:stream-decode #:stream-decoder-reset))
(in-package :clairn/encoding/decode)

;;; ---- labels

(defvar *label-table*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry *encoding-labels* table)
      (dolist (label (rest entry))
        (setf (gethash label table) (first entry))))))

(defun get-encoding (label)
  "The name of the encoding that LABEL names, or NIL."
  (and label
       (values (gethash (ascii-downcase (strip-ascii-whitespace label)) *label-table*))))

;;; ---- indexes, decoded from their hexadecimal source on first use

(defun parse-hex-table (width source)
  (let* ((n (floor (length source) width))
         (table (make-array n :element-type '(unsigned-byte 32))))
    (dotimes (i n table)
      (let ((value 0))
        (dotimes (j width)
          (setf value (+ (* value 16)
                         (hex-digit-value (char source (+ (* i width) j))))))
        (setf (aref table i) value)))))

(defmacro define-index (name source)
  (let ((cache (intern (format nil "*~A-CACHE*" name))))
    `(progn
       (defvar ,cache nil)
       (defun ,name ()
         (or ,cache
             (setf ,cache (parse-hex-table (car ,source) (cdr ,source))))))))

(define-index index-jis0208 *index-jis0208-source*)
(define-index index-jis0212 *index-jis0212-source*)
(define-index index-euc-kr *index-euc-kr-source*)
(define-index index-big5 *index-big5-source*)
(define-index index-gb18030 *index-gb18030-source*)

(defvar *single-byte-cache* (make-hash-table :test 'equal))

(defun single-byte-index (name)
  (or (gethash name *single-byte-cache*)
      (let ((source (cdr (assoc name *single-byte-indexes* :test #'string=))))
        (and source
             (setf (gethash name *single-byte-cache*) (parse-hex-table 4 source))))))

(defvar *single-byte-encoder-cache* (make-hash-table :test 'equal))

(defun single-byte-encoder (name)
  "A table from the code points of the encoding NAME (above U+007F) to its
bytes, or NIL when NAME is not a single-byte encoding."
  (or (gethash name *single-byte-encoder-cache*)
      (let ((index (single-byte-index name)))
        (and index
             (let ((table (make-hash-table)))
               (dotimes (pointer (length index))
                 (let ((code (aref index pointer)))
                   (when (and (/= code 0) (not (gethash code table)))
                     (setf (gethash code table) (+ pointer #x80)))))
               (setf (gethash name *single-byte-encoder-cache*) table))))))

(defun encode (string encoding)
  "STRING in ENCODING (a name as GET-ENCODING returns) as an octet vector;
a character the encoding does not have becomes &#N; (the standard's html
error mode).  NIL for an encoding of more than one byte a character other
than UTF-8: there is no encoder of those."
  (if (member encoding '("UTF-8" "UTF-16LE" "UTF-16BE" "replacement") :test #'string=)
      (string-to-utf8 string)          ; (the standard encodes those in UTF-8)
      (let ((table (single-byte-encoder encoding)))
        (and table
             (let ((out (make-array (length string) :element-type '(unsigned-byte 8)
                                                    :fill-pointer 0 :adjustable t)))
               (loop for ch across string
                     do (let* ((code (char-code ch))
                               (byte (if (< code #x80) code (gethash code table))))
                          (if byte
                              (vector-push-extend byte out)
                              (loop for c across (format nil "&#~D;" code)
                                    do (vector-push-extend (char-code c) out)))))
               (coerce out '(simple-array (unsigned-byte 8) (*))))))))

(declaim (inline index-ref))
(defun index-ref (table pointer)
  "Code point at POINTER in TABLE, or NIL."
  (and pointer
       (< -1 pointer (length table))
       (let ((code (aref table pointer)))
         (and (/= code 0) code))))

;;; ---- output

(defconstant +replacement+ #xFFFD)

(defvar *errors* 0
  "The number of decoding errors so far (each became U+FFFD).")

(defvar *stream* nil
  "True while decoding a chunk that more bytes follow: a decoder then leaves
an unfinished sequence at the end alone and returns, as its second value,
the index where that sequence begins.")

(defun replacement ()
  "U+FFFD, counting a decoding error."
  (incf *errors*)
  +replacement+)

(defmacro with-decoding ((emit octets start end &key (byte 'byte) (index 'i)) &body body)
  "Run BODY for each octet BYTE of OCTETS[START,END) at INDEX; (EMIT code)
appends a code point.  BODY may change INDEX to look ahead or back up."
  (let ((out (gensym "OUT")) (o (gensym "O")) (e (gensym "E")))
    `(let* ((,o ,octets) (,e ,end)
            (,out (make-array (max 16 (- ,e ,start)) :element-type 'character
                                                    :adjustable t :fill-pointer 0))
            (,index ,start))
       (declare (fixnum ,index ,e))
       (flet ((,emit (code) (vector-push-extend (code-char code) ,out)))
         (declare (inline ,emit))
         (loop while (< ,index ,e)
               do (let ((,byte (aref ,o ,index)))
                    (incf ,index)
                    ,@body)))
       (values ,out))))

;;; ---- UTF-8

(defun decode-utf8 (octets &key (start 0) (end (length octets)))
  "Decode OCTETS as UTF-8.  A leading BOM is not removed."
  (declare (fixnum start end))
  (let ((out (make-string (- end start)))
        (j 0) (i start))
    (declare (fixnum i j))
    (macrolet ((emit (code) `(progn (setf (char out j) (code-char ,code)) (incf j))))
      (loop while (< i end)
            do (let ((b (aref octets i)))
                 (declare (type (unsigned-byte 8) b))
                 (cond
                   ((< b #x80) (emit b) (incf i))
                   ((< b #xC2) (emit (replacement)) (incf i))
                   ((< b #xE0)
                    (if (and (< (+ i 1) end)
                             (= (logand (aref octets (+ i 1)) #xC0) #x80))
                        (progn
                          (emit (logior (ash (logand b #x1F) 6)
                                        (logand (aref octets (+ i 1)) #x3F)))
                          (incf i 2))
                        (progn (emit (replacement)) (incf i))))
                   ((< b #xF0)
                    (let ((lower (if (= b #xE0) #xA0 #x80))
                          (upper (if (= b #xED) #x9F #xBF)))
                      (cond ((not (and (< (+ i 1) end)
                                       (<= lower (aref octets (+ i 1)) upper)))
                             (emit (replacement)) (incf i))
                            ((not (and (< (+ i 2) end)
                                       (= (logand (aref octets (+ i 2)) #xC0) #x80)))
                             (emit (replacement)) (incf i 2))
                            (t
                             (emit (logior (ash (logand b #x0F) 12)
                                           (ash (logand (aref octets (+ i 1)) #x3F) 6)
                                           (logand (aref octets (+ i 2)) #x3F)))
                             (incf i 3)))))
                   ((< b #xF5)
                    (let ((lower (if (= b #xF0) #x90 #x80))
                          (upper (if (= b #xF4) #x8F #xBF)))
                      (cond ((not (and (< (+ i 1) end)
                                       (<= lower (aref octets (+ i 1)) upper)))
                             (emit (replacement)) (incf i))
                            ((not (and (< (+ i 2) end)
                                       (= (logand (aref octets (+ i 2)) #xC0) #x80)))
                             (emit (replacement)) (incf i 2))
                            ((not (and (< (+ i 3) end)
                                       (= (logand (aref octets (+ i 3)) #xC0) #x80)))
                             (emit (replacement)) (incf i 3))
                            (t
                             (emit (logior (ash (logand b #x07) 18)
                                           (ash (logand (aref octets (+ i 1)) #x3F) 12)
                                           (ash (logand (aref octets (+ i 2)) #x3F) 6)
                                           (logand (aref octets (+ i 3)) #x3F)))
                             (incf i 4)))))
                   (t (emit (replacement)) (incf i))))))
    (if (= j (length out)) out (subseq out 0 j))))

(define-condition invalid-utf8 (error)
  ()
  (:documentation "Signalled by DECODE-UTF8-STRICT when the octets are not UTF-8.")
  (:report "The octets are not valid UTF-8."))

(defun decode-utf8-strict (octets &key (start 0) (end (length octets)))
  "Decode OCTETS as UTF-8 like DECODE-UTF8, but signal INVALID-UTF8 where
that would put U+FFFD for a malformed sequence.  A leading BOM is not
removed."
  (let* ((*errors* 0)
         (string (decode-utf8 octets :start start :end end)))
    (when (plusp *errors*)
      (error 'invalid-utf8))
    string))

(defun encode-utf8 (string) (string-to-utf8 string))

(defun utf8-decode-without-bom (octets)
  "Decode OCTETS as UTF-8, dropping a leading BOM."
  (if (and (>= (length octets) 3)
           (= (aref octets 0) #xEF) (= (aref octets 1) #xBB) (= (aref octets 2) #xBF))
      (decode-utf8 octets :start 3)
      (decode-utf8 octets)))

;;; ---- UTF-16

(defun decode-utf16 (octets start end big-endian)
  (let ((out (make-buffer (floor (- end start) 2)))
        (i start) (lead nil) (lead-pos 0))
    (flet ((emit (code) (buffer-push (code-char code) out)))
      (loop while (< (1+ i) end)
            do (let ((unit (if big-endian
                               (logior (ash (aref octets i) 8) (aref octets (1+ i)))
                               (logior (ash (aref octets (1+ i)) 8) (aref octets i)))))
                 (incf i 2)
                 (cond (lead
                        (cond ((<= #xDC00 unit #xDFFF)
                               (emit (+ #x10000 (ash (- lead #xD800) 10) (- unit #xDC00)))
                               (setf lead nil))
                              (t (emit (replacement))
                                 (setf lead nil)
                                 (decf i 2))))
                       ((<= #xD800 unit #xDBFF) (setf lead unit lead-pos (- i 2)))
                       ((<= #xDC00 unit #xDFFF) (emit (replacement)))
                       (t (emit unit)))))
      (when (and *stream* (or lead (< i end)))
        (return-from decode-utf16 (values (buffer-string out) (if lead lead-pos i))))
      (when (or lead (< i end)) (emit (replacement))))
    (buffer-string out)))

;;; ---- single-byte encodings

(defun decode-single-byte (octets start end index)
  (let ((out (make-string (- end start))))
    (loop for i from start below end
          for j from 0
          do (let ((b (aref octets i)))
               (setf (char out j)
                     (code-char (if (< b #x80)
                                    b
                                    (or (index-ref index (- b #x80)) (replacement)))))))
    out))

;;; ---- Japanese

(defun finish-with-lead (string lead lead-pos)
  "STRING, with U+FFFD appended when a lead byte (at LEAD-POS) was left
pending.  When *STREAM*, the lead is left for the next chunk instead, and
the second value is LEAD-POS."
  (cond ((or (null lead) (= lead 0)) string)
        (*stream* (values string lead-pos))
        (t (vector-push-extend (code-char (replacement)) string) string)))

(defun decode-shift-jis (octets start end)
  (let ((index (index-jis0208)) (lead 0) (lead-pos 0))
    (finish-with-lead
     (with-decoding (emit octets start end)
          (cond
            ((/= lead 0)
             (let* ((l lead)
                    (offset (if (< byte #x7F) #x40 #x41))
                    (lead-offset (if (< l #xA0) #x81 #xC1))
                    (pointer (and (or (<= #x40 byte #x7E) (<= #x80 byte #xFC))
                                  (+ (* (- l lead-offset) 188) (- byte offset)))))
               (setf lead 0)
               (cond ((and pointer (<= 8836 pointer 10715))
                      (emit (+ #xE000 (- pointer 8836))))
                     ((index-ref index pointer)
                      (emit (index-ref index pointer)))
                     (t
                      (when (< byte #x80) (decf i))
                      (emit (replacement))))))
            ((or (< byte #x80) (= byte #x80)) (emit byte))
            ((<= #xA1 byte #xDF) (emit (+ #xFF61 (- byte #xA1))))
            ((or (<= #x81 byte #x9F) (<= #xE0 byte #xFC)) (setf lead byte lead-pos (1- i)))
            (t (emit (replacement)))))
     lead lead-pos)))

(defun decode-euc-jp (octets start end)
  (let ((jis0208 (index-jis0208)) (jis0212 nil) (use-0212 nil) (lead 0) (lead-pos 0))
    (finish-with-lead
     (with-decoding (emit octets start end)
       (cond
         ((and (= lead #x8E) (<= #xA1 byte #xDF))
          (setf lead 0)
          (emit (+ #xFF61 (- byte #xA1))))
         ((and (= lead #x8F) (<= #xA1 byte #xFE))
          (setf use-0212 t lead byte))
         ((/= lead 0)
          (let ((l lead) (code nil))
            (setf lead 0)
            (when (and (<= #xA1 l #xFE) (<= #xA1 byte #xFE))
              (let ((pointer (+ (* (- l #xA1) 94) (- byte #xA1))))
                (setf code (if use-0212
                               (index-ref (or jis0212 (setf jis0212 (index-jis0212))) pointer)
                               (index-ref jis0208 pointer)))))
            (setf use-0212 nil)
            (cond (code (emit code))
                  (t (when (< byte #x80) (decf i))
                     (emit (replacement))))))
         ((< byte #x80) (emit byte))
         ((or (= byte #x8E) (= byte #x8F) (<= #xA1 byte #xFE)) (setf lead byte lead-pos (1- i)))
         (t (emit (replacement)))))
     lead lead-pos)))

(defun decode-iso-2022-jp (octets start end
                           &optional (state :ascii) (output-state :ascii) (output nil))
  "Decode starting in STATE.  When *STREAM*, the values are the string, the
index where an unfinished sequence begins (or NIL), and the STATE,
OUTPUT-STATE and OUTPUT to go on with from that index."
  (let ((jis0208 (index-jis0208))
        (lead 0) (lead-pos 0) (esc-pos 0) (esc-state :ascii)
        (out (make-buffer (- end start)))
        (i start))
    (flet ((emit (code) (buffer-push (code-char code) out)))
      (loop
        (let ((byte (if (< i end) (aref octets i) nil)))
          (when (and *stream* (null byte))
            (return-from decode-iso-2022-jp
              (case state
                (:trail (values (buffer-string out) lead-pos :lead output-state output))
                ((:escape-start :escape)
                 (values (buffer-string out) esc-pos esc-state output-state output))
                (t (values (buffer-string out) nil state output-state output)))))
          (when (eql byte #x1B)
            (setf esc-pos i esc-state (if (eq state :trail) :lead state)))
          (incf i)
          (ecase state
            ((:ascii :roman :katakana)
             (cond ((null byte) (return))
                   ((= byte #x1B) (setf state :escape-start))
                   ((or (= byte #x0E) (= byte #x0F))
                    (setf output nil) (emit (replacement)))
                   ((eq state :ascii)
                    (setf output nil)
                    (emit (if (< byte #x80) byte (replacement))))
                   ((eq state :roman)
                    (setf output nil)
                    (emit (cond ((= byte #x5C) #xA5)
                                ((= byte #x7E) #x203E)
                                ((< byte #x80) byte)
                                (t (replacement)))))
                   (t
                    (setf output nil)
                    (emit (if (<= #x21 byte #x5F) (+ #xFF61 (- byte #x21)) (replacement))))))
            (:lead
             (cond ((null byte) (return))
                   ((= byte #x1B) (setf state :escape-start))
                   ((<= #x21 byte #x7E) (setf output nil lead byte lead-pos (1- i) state :trail))
                   (t (setf output nil) (emit (replacement)))))
            (:trail
             (cond ((null byte) (emit (replacement)) (return))
                   ((= byte #x1B) (setf state :escape-start) (emit (replacement)))
                   ((<= #x21 byte #x7E)
                    (setf state :lead)
                    (let ((code (index-ref jis0208 (+ (* (- lead #x21) 94) (- byte #x21)))))
                      (emit (or code (replacement)))))
                   (t (setf state :lead) (emit (replacement)))))
            (:escape-start
             (cond ((and byte (or (= byte #x24) (= byte #x28)))
                    (setf lead byte state :escape))
                   (t (decf i)
                      (setf output nil state output-state)
                      (emit (replacement))
                      (when (null byte) (return)))))
            (:escape
             (let ((l lead) (new nil))
               (setf lead 0)
               (cond ((and (= l #x28) (eql byte #x42)) (setf new :ascii))
                     ((and (= l #x28) (eql byte #x4A)) (setf new :roman))
                     ((and (= l #x28) (eql byte #x49)) (setf new :katakana))
                     ((and (= l #x24) (or (eql byte #x40) (eql byte #x42))) (setf new :lead)))
               (cond (new
                      (setf state new output-state new)
                      (let ((was output))
                        (setf output t)
                        (when was (emit (replacement)))))
                     (t
                      (decf i 2)
                      (setf output nil state output-state)
                      (emit (replacement))
                      (when (null byte) (decf i 0)))))))))
      (buffer-string out))))

;;; ---- Korean and Chinese

(defun decode-euc-kr (octets start end)
  (let ((index (index-euc-kr)) (lead 0) (lead-pos 0))
    (finish-with-lead
     (with-decoding (emit octets start end)
       (cond
         ((/= lead 0)
          (let* ((l lead)
                 (pointer (and (<= #x41 byte #xFE)
                               (+ (* (- l #x81) 190) (- byte #x41))))
                 (code (index-ref index pointer)))
            (setf lead 0)
            (cond (code (emit code))
                  (t (when (< byte #x80) (decf i))
                     (emit (replacement))))))
         ((< byte #x80) (emit byte))
         ((<= #x81 byte #xFE) (setf lead byte lead-pos (1- i)))
         (t (emit (replacement)))))
     lead lead-pos)))

(defun decode-big5 (octets start end)
  (let ((index (index-big5)) (lead 0) (lead-pos 0))
    (finish-with-lead
     (with-decoding (emit octets start end)
       (cond
         ((/= lead 0)
          (let* ((l lead)
                 (offset (if (< byte #x7F) #x40 #x62))
                 (pointer (and (or (<= #x40 byte #x7E) (<= #xA1 byte #xFE))
                               (+ (* (- l #x81) 157) (- byte offset)))))
            (setf lead 0)
            (cond ((eql pointer 1133) (emit #xCA) (emit #x304))
                  ((eql pointer 1135) (emit #xCA) (emit #x30C))
                  ((eql pointer 1164) (emit #xEA) (emit #x304))
                  ((eql pointer 1166) (emit #xEA) (emit #x30C))
                  ((index-ref index pointer) (emit (index-ref index pointer)))
                  (t (when (< byte #x80) (decf i))
                     (emit (replacement))))))
         ((< byte #x80) (emit byte))
         ((<= #x81 byte #xFE) (setf lead byte lead-pos (1- i)))
         (t (emit (replacement)))))
     lead lead-pos)))

(defun gb18030-ranges-code-point (pointer)
  (cond ((or (and (> pointer 39419) (< pointer 189000)) (> pointer 1237575)) nil)
        ((= pointer 7457) #xE7C7)
        (t (let ((offset 0) (code-point-offset 0))
             (loop for entry across *gb18030-ranges*
                   while (<= (car entry) pointer)
                   do (setf offset (car entry) code-point-offset (cdr entry)))
             (+ code-point-offset (- pointer offset))))))

(defun decode-gb18030 (octets start end)
  (let ((index (index-gb18030)) (first 0) (second 0) (third 0) (first-pos 0))
    (let ((result
            (with-decoding (emit octets start end)
              (cond
                ((/= third 0)
                 (cond ((not (<= #x30 byte #x39))
                        (decf i 3)
                        (setf first 0 second 0 third 0)
                        (emit (replacement)))
                       (t
                        (let ((code (gb18030-ranges-code-point
                                     (+ (* (+ (* (+ (* (- first #x81) 10) (- second #x30)) 126)
                                              (- third #x81))
                                           10)
                                        (- byte #x30)))))
                          (setf first 0 second 0 third 0)
                          (emit (or code (replacement)))))))
                ((/= second 0)
                 (cond ((<= #x81 byte #xFE) (setf third byte))
                       (t (decf i 2)
                          (setf first 0 second 0)
                          (emit (replacement)))))
                ((/= first 0)
                 (cond ((<= #x30 byte #x39) (setf second byte))
                       (t
                        (let* ((lead first)
                               (offset (if (< byte #x7F) #x40 #x41))
                               (pointer (and (or (<= #x40 byte #x7E) (<= #x80 byte #xFE))
                                             (+ (* (- lead #x81) 190) (- byte offset))))
                               (code (index-ref index pointer)))
                          (setf first 0)
                          (cond (code (emit code))
                                (t (when (< byte #x80) (decf i))
                                   (emit (replacement))))))))
                ((< byte #x80) (emit byte))
                ((= byte #x80) (emit #x20AC))
                ((<= #x81 byte #xFE) (setf first byte first-pos (1- i)))
                (t (emit (replacement)))))))
      (finish-with-lead result (logior first second third) first-pos))))

;;; ---- others

(defun decode-x-user-defined (octets start end)
  (let ((out (make-string (- end start))))
    (loop for i from start below end
          for j from 0
          do (let ((b (aref octets i)))
               (setf (char out j) (code-char (if (< b #x80) b (+ #xF780 (- b #x80)))))))
    out))

;;; ---- entry points

(defun sniff-bom (octets)
  "If OCTETS begin with a byte order mark: the encoding's name and the
length of the mark.  Otherwise NIL."
  (let ((n (length octets)))
    (cond ((and (>= n 3) (= (aref octets 0) #xEF) (= (aref octets 1) #xBB)
                (= (aref octets 2) #xBF))
           (values "UTF-8" 3))
          ((and (>= n 2) (= (aref octets 0) #xFE) (= (aref octets 1) #xFF))
           (values "UTF-16BE" 2))
          ((and (>= n 2) (= (aref octets 0) #xFF) (= (aref octets 1) #xFE))
           (values "UTF-16LE" 2))
          (t nil))))

(defun %decode (octets encoding start end)
  "Decode OCTETS[START,END) in ENCODING; the values of the decoder."
  (cond ((string= encoding "UTF-8") (decode-utf8 octets :start start :end end))
        ((string= encoding "UTF-16LE") (decode-utf16 octets start end nil))
        ((string= encoding "UTF-16BE") (decode-utf16 octets start end t))
        ((string= encoding "Shift_JIS") (decode-shift-jis octets start end))
        ((string= encoding "EUC-JP") (decode-euc-jp octets start end))
        ((string= encoding "ISO-2022-JP") (decode-iso-2022-jp octets start end))
        ((string= encoding "EUC-KR") (decode-euc-kr octets start end))
        ((string= encoding "Big5") (decode-big5 octets start end))
        ((or (string= encoding "GBK") (string= encoding "gb18030"))
         (decode-gb18030 octets start end))
        ((string= encoding "x-user-defined")
         (decode-x-user-defined octets start end))
        ((string= encoding "replacement")
         (if (< start end) (string (code-char (replacement))) ""))
        (t
         (let ((index (single-byte-index encoding)))
           (if index
               (decode-single-byte octets start end index)
               (error "Unknown encoding ~S" encoding))))))

(defun decode (octets encoding &key (start 0) (end (length octets)))
  "Decode OCTETS[START,END) in ENCODING (a name as GET-ENCODING returns)."
  (let ((result (let ((*stream* nil)) (values (%decode octets encoding start end)))))
    (if (simple-string-p result) result (coerce result 'simple-string))))

;;; ---- decoding in chunks

(defstruct (stream-decoder (:constructor %make-stream-decoder (encoding)))
  "A decoder that keeps, between chunks, the bytes of an unfinished sequence
(and the state of ISO-2022-JP)."
  (encoding "UTF-8" :type string)
  (pending nil)
  (state :ascii) (output-state :ascii) (output nil))

(defun make-stream-decoder (encoding)
  "A decoder for ENCODING (a name as GET-ENCODING returns)."
  (%make-stream-decoder encoding))

(defun stream-decoder-reset (decoder)
  (setf (stream-decoder-pending decoder) nil
        (stream-decoder-state decoder) :ascii
        (stream-decoder-output-state decoder) :ascii
        (stream-decoder-output decoder) nil)
  decoder)

(defun stream-decode (decoder octets &key stream)
  "Decode the chunk OCTETS with DECODER.  STREAM true means that more chunks
follow; otherwise the decoder is flushed and starts afresh.  Two values: the
string, and whether there was an error (that became U+FFFD).  UTF-8 is not
held across chunks: TextDecoder decodes it itself."
  (let* ((pending (stream-decoder-pending decoder))
         (bytes (if pending
                    (concatenate '(vector (unsigned-byte 8)) pending octets)
                    octets))
         (n (length bytes))
         (encoding (stream-decoder-encoding decoder))
         (*stream* stream)
         (*errors* 0))
    (multiple-value-bind (string pending-pos state output-state output)
        (if (string= encoding "ISO-2022-JP")
            (decode-iso-2022-jp bytes 0 n (stream-decoder-state decoder)
                                (stream-decoder-output-state decoder)
                                (stream-decoder-output decoder))
            (%decode bytes encoding 0 n))
      (cond (stream
             (setf (stream-decoder-pending decoder)
                   (and pending-pos (< pending-pos n) (subseq bytes pending-pos)))
             (when state
               (setf (stream-decoder-state decoder) state
                     (stream-decoder-output-state decoder) output-state
                     (stream-decoder-output decoder) output)))
            (t (stream-decoder-reset decoder)))
      (values (if (simple-string-p string) string (coerce string 'simple-string))
              (> *errors* 0)))))
