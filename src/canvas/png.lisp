;;;; PNG files of bitmaps (toDataURL, toBlob) and base64.  Deflate with
;;;; the fixed Huffman codes, where runs of equal bytes (after the Sub
;;;; filter) are copies of the byte before.  Every number stays within 16
;;;; bits or so: the CRC is kept as two halves.

(defpackage :clairn/canvas/png
  (:use :cl :clairn/util)
  (:import-from :clairn/canvas/raster #:bitmap #:bitmap-width #:bitmap-height #:bitmap-rgba)
  (:export #:encode-png #:base64-encode))
(in-package :clairn/canvas/png)

;;; ---- CRC-32 in two halves of 16 bits

(defvar *crc-table* nil "256 entries: (high . low).")

(defun crc-table ()
  (or *crc-table*
      (setf *crc-table*
            (let ((table (make-array 256)))
              (dotimes (n 256 table)
                (let ((hi 0) (lo n))
                  (dotimes (k 8)
                    (let ((odd (logbitp 0 lo)))
                      (setf lo (logior (ash lo -1) (ash (logand hi 1) 15))
                            hi (ash hi -1))
                      (when odd
                        (setf hi (logxor hi #xEDB8) lo (logxor lo #x8320)))))
                  (setf (svref table n) (cons hi lo))))))))

(defun crc32-halves (octets &optional (start 0) (end (length octets)))
  "The CRC-32 of OCTETS[START,END) as its high and low 16 bits."
  (let ((table (crc-table)) (hi #xFFFF) (lo #xFFFF))
    (loop for i from start below end
          do (let ((entry (svref table (logand (logxor lo (aref octets i)) #xFF)))
                    (shifted-lo (logior (ash lo -8) (ash (logand hi #xFF) 8))))
               (setf lo (logxor shifted-lo (cdr entry))
                     hi (logxor (ash hi -8) (car entry)))))
    (values (logxor hi #xFFFF) (logxor lo #xFFFF))))

;;; ---- writing bits (least significant first)

(defstruct (bit-writer (:constructor make-bit-writer ()))
  (out (make-array 1024 :element-type 'octet :adjustable t :fill-pointer 0))
  (byte 0) (count 0))

(defun put-bits (writer value n)
  "Write the N low bits of VALUE, least significant first."
  (dotimes (i n)
    (when (logbitp i value)
      (setf (bit-writer-byte writer)
            (logior (bit-writer-byte writer) (ash 1 (bit-writer-count writer)))))
    (when (= (incf (bit-writer-count writer)) 8)
      (vector-push-extend (bit-writer-byte writer) (bit-writer-out writer))
      (setf (bit-writer-byte writer) 0 (bit-writer-count writer) 0))))

(defun put-code (writer code n)
  "Write the Huffman CODE of N bits, most significant first."
  (loop for i from (1- n) downto 0
        do (put-bits writer (if (logbitp i code) 1 0) 1)))

(defun flush-bits (writer)
  (when (plusp (bit-writer-count writer))
    (vector-push-extend (bit-writer-byte writer) (bit-writer-out writer))
    (setf (bit-writer-byte writer) 0 (bit-writer-count writer) 0)))

;;; ---- deflate

(defparameter +length-bases+
  #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defparameter +length-extra+
  #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))

(defun put-symbol (writer symbol)
  "A literal or length symbol (0..287) with the fixed codes."
  (cond ((<= symbol 143) (put-code writer (+ #x30 symbol) 8))
        ((<= symbol 255) (put-code writer (+ #x190 (- symbol 144)) 9))
        ((<= symbol 279) (put-code writer (- symbol 256) 7))
        (t (put-code writer (+ #xC0 (- symbol 280)) 8))))

(defun put-copy (writer length)
  "A copy of LENGTH (3..258) bytes from one byte back."
  (let ((i (position-if (lambda (base) (> base length)) +length-bases+)))
    (setf i (if i (1- i) (1- (length +length-bases+))))
    (put-symbol writer (+ 257 i))
    (put-bits writer (- length (svref +length-bases+ i)) (svref +length-extra+ i))
    (put-code writer 0 5)))                ; distance 1

(defun deflate-runs (octets)
  "OCTETS compressed (raw deflate, one block of fixed codes)."
  (let ((writer (make-bit-writer)) (n (length octets)) (i 0))
    (put-bits writer 1 1)                  ; the last block
    (put-bits writer 1 2)                  ; fixed codes
    (loop while (< i n)
          do (let ((b (aref octets i)) (run 1))
               (put-symbol writer b)
               (loop while (and (< (+ i run) n) (= (aref octets (+ i run)) b))
                     do (incf run))
               (let ((left (1- run)))
                 (loop while (>= left 3)
                       do (let ((chunk (min 258 left)))
                            (when (and (< chunk left) (< (- left chunk) 3))
                              (setf chunk (- left 3)))
                            (put-copy writer chunk)
                            (decf left chunk)))
                 (dotimes (k left) (put-symbol writer b)))
               (incf i run)))
    (put-symbol writer 256)
    (flush-bits writer)
    (bit-writer-out writer)))

(defun zlib-compress (octets)
  (let ((body (deflate-runs octets))
        (a 1) (b 0))
    (loop for x across octets
          do (setf a (mod (+ a x) 65521) b (mod (+ b a) 65521)))
    (let ((out (make-octets (+ 2 (length body) 4))))
      (setf (aref out 0) #x78 (aref out 1) #x01)
      (replace out body :start1 2)
      (let ((end (+ 2 (length body))))
        (setf (aref out end) (ash b -8) (aref out (+ end 1)) (logand b #xFF)
              (aref out (+ end 2)) (ash a -8) (aref out (+ end 3)) (logand a #xFF)))
      out)))

;;; ---- PNG

(defun encode-png (bitmap)
  "The PNG file (octets) of BITMAP: RGBA, not premultiplied."
  (let* ((w (bitmap-width bitmap)) (h (bitmap-height bitmap))
         (rgba (bitmap-rgba bitmap))
         (raw (make-octets (* h (1+ (* 4 w)))))
         (chunks '()))
    ;; each row with the Sub filter
    (dotimes (y h)
      (let ((o (* y (1+ (* 4 w)))) (s (* y 4 w)))
        (setf (aref raw o) 1)
        (dotimes (k (* 4 w))
          (setf (aref raw (+ o 1 k))
                (logand (- (aref rgba (+ s k)) (if (>= k 4) (aref rgba (+ s k -4)) 0)) #xFF)))))
    (flet ((u32 (n) (list (ldb (byte 8 24) n) (ldb (byte 8 16) n) (ldb (byte 8 8) n)
                          (ldb (byte 8 0) n)))
           (chunk (type data)
             (let ((body (make-octets (+ 4 (length data)))))
               (replace body (ascii-to-octets type))
               (replace body data :start1 4)
               (multiple-value-bind (hi lo) (crc32-halves body)
                 (push (concatenate 'octets
                                    (list (ldb (byte 8 24) (length data))
                                          (ldb (byte 8 16) (length data))
                                          (ldb (byte 8 8) (length data))
                                          (ldb (byte 8 0) (length data)))
                                    body
                                    (list (ash hi -8) (logand hi #xFF)
                                          (ash lo -8) (logand lo #xFF)))
                       chunks)))))
      (chunk "IHDR" (concatenate 'octets (u32 w) (u32 h) '(8 6 0 0 0)))
      (chunk "IDAT" (zlib-compress raw))
      (chunk "IEND" (make-octets 0))
      (apply #'concatenate 'octets #(137 80 78 71 13 10 26 10) (reverse chunks)))))

;;; ---- base64

(defun base64-encode (octets)
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (n (length octets)))
    (with-output-to-string (out)
      (loop for i from 0 below n by 3
            do (let ((b0 (aref octets i))
                      (b1 (if (< (+ i 1) n) (aref octets (+ i 1)) 0))
                      (b2 (if (< (+ i 2) n) (aref octets (+ i 2)) 0)))
                 (write-char (char alphabet (ash b0 -2)) out)
                 (write-char (char alphabet (logior (ash (logand b0 3) 4) (ash b1 -4))) out)
                 (write-char (if (< (+ i 1) n)
                                 (char alphabet (logior (ash (logand b1 15) 2) (ash b2 -6)))
                                 #\=)
                             out)
                 (write-char (if (< (+ i 2) n) (char alphabet (logand b2 63)) #\=) out))))))
