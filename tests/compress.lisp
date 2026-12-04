(defpackage :clairn-tests/compress
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/compress #:adler32 #:compress-octets #:compressor-feed #:crc32
                                #:decompress-error #:decompress-octets #:decompressor-feed
                                #:make-compressor #:make-decompressor)
  (:import-from :clairn/encoding)
  (:import-from :clairn/net))

(in-package :clairn-tests/compress)

;;; tests/data/compress/: sample.txt and its compressed forms, made by Node's
;;; zlib and Brotli (scripts/gen-compress-test-data.mjs)

(defun read-data (name)
  (with-open-file (s (concatenate 'string "tests/data/compress/" name)
                     :element-type '(unsigned-byte 8))
    (let ((v (make-octets (file-length s))))
      (read-sequence v s)
      v)))

(defun hex (string)
  (let ((v (make-octets (floor (length string) 2))))
    (dotimes (i (length v) v)
      (setf (aref v i) (+ (* 16 (hex-digit-value (char string (* 2 i))))
                          (hex-digit-value (char string (1+ (* 2 i)))))))))

(defun text (string) (string-to-utf8 string))

(defun feed-in-pieces (d octets size)
  "The output of OCTETS given to D SIZE bytes at a time, and the fault."
  (let ((parts '()) (failed nil))
    (loop for s from 0 below (length octets) by size
          do (multiple-value-bind (out f)
                 (decompressor-feed d octets :start s :end (min (length octets) (+ s size)))
               (push out parts)
               (setf failed (or failed f))))
    (multiple-value-bind (out f) (decompressor-feed d (make-octets 0) :last t)
      (push out parts)
      (values (apply #'concatenate 'octets (nreverse parts)) (or failed f)))))

(defun fault (octets format)
  "The kind of fault of OCTETS, or nil."
  (nth-value 1 (decompressor-feed (make-decompressor format) octets :last t)))

(deftest checksums
  (is-equal #xCBF43926 (crc32 (text "123456789")))
  (is-equal #x091E01DE (adler32 (text "123456789")))
  (is-equal 0 (crc32 (make-octets 0)))
  (is-equal 1 (adler32 (make-octets 0))))

(deftest decompress-node-output
  (let ((sample (read-data "sample.txt")))
    (dolist (e '(("sample.gz" :gzip) ("sample.zz" :zlib) ("sample.q0.br" :brotli)
                 ("sample.q4.br" :brotli) ("sample.q11.br" :brotli) ("sample.lw.br" :brotli)))
      (let ((data (read-data (first e))))
        (is (equalp sample (decompress-octets data (second e))))
        ;; the same, a few bytes at a time
        (multiple-value-bind (out failed)
            (feed-in-pieces (make-decompressor (second e)) data 997)
          (is (null failed))
          (is (equalp sample out)))))))

(deftest brotli-small-streams
  (is-equal "The quick brown fox jumps over the lazy dog. Information about the Government, international relations."
            (clairn/encoding:decode-utf8
             (decompress-octets
              (hex "1b6600a09c09762c64328ab0435e5385a1bd493233b63cc3d36b1097b9bc4e397008dad2208fa8ab1e1c87d7973d9148a6b12158623b081981ff7e567e9e4f93b76522a302")
              :brotli)))
  ;; the empty stream; the large window (WPT)
  (is-equal 0 (length (decompress-octets (hex "06") :brotli)))
  (is-equal "Hello World"
            (clairn/encoding:decode-utf8
             (decompress-octets (hex "111914000248656c6c6f20576f726c6403") :brotli)))
  (is-equal :truncated (fault (hex "1b6600a09c09762c") :brotli))
  (is-equal :junk (fault (hex "0600") :brotli))
  ;; padding bits after the last meta-block must be zero
  (is-equal :corrupt (fault (hex "16") :brotli)))

(deftest decompress-faults
  (let ((gz (hex "1f8b0800000000000003cb48cdc9c9070086a6103605000000")))
    (is-equal "hello" (clairn/encoding:decode-utf8 (decompress-octets gz :gzip)))
    (flet ((changed (i value)
             (let ((v (copy-seq gz))) (setf (aref v i) value) v)))
      (is-equal :corrupt (fault (changed 2 0) :gzip))                ; CM
      (is-equal :corrupt (fault (changed 3 #x80) :gzip))             ; reserved flag
      (is-equal :corrupt (fault (changed 17 0) :gzip))               ; CRC
      (is-equal :corrupt (fault (changed 21 6) :gzip))               ; ISIZE
      (is-equal :corrupt (fault (changed 0 0) :gzip)))
    (is-equal :truncated (fault (subseq gz 0 (1- (length gz))) :gzip))
    (is-equal :truncated (fault (subseq gz 0 12) :gzip))
    (is-equal :junk (fault (concatenate 'octets gz (hex "00")) :gzip))
    ;; lenient: what comes before the end is given
    (is-equal "hello" (clairn/encoding:decode-utf8
                       (decompress-octets (subseq gz 0 (- (length gz) 3)) :gzip :lenient t)))
    (is (handler-case (progn (decompress-octets (subseq gz 0 20) :gzip) nil)
          (decompress-error () t))))
  (let ((zz (hex "789ccb48cdc9c90700062c0215")))
    (is-equal "hello" (clairn/encoding:decode-utf8 (decompress-octets zz :zlib)))
    (let ((v (copy-seq zz))) (setf (aref v 12) 0) (is-equal :corrupt (fault v :zlib)))
    (let ((v (copy-seq zz))) (setf (aref v 1) #x9d) (is-equal :corrupt (fault v :zlib)))
    (is-equal :corrupt (fault (hex "78bb") :zlib)))          ; a preset dictionary
  ;; deflate: block type 3, a distance too far back
  (is-equal :corrupt (fault (hex "07") :deflate))
  (is-equal :corrupt (fault (hex "030200") :deflate)))

(deftest gzip-header-fields
  ;; FHCRC, FEXTRA, FNAME and FCOMMENT
  (let* ((body (compress-octets (text "fields") :deflate))
         (header (concatenate 'octets (hex "1f8b08") (vector (logior 2 4 8 16))
                              (hex "000000000003") (hex "0300") (text "abc")
                              (text "name") (hex "00") (text "comment") (hex "00")))
         (hcrc (logand (crc32 header) #xFFFF))
         (crc (crc32 (text "fields")))
         (data (concatenate 'octets header (vector (logand hcrc 255) (ash hcrc -8)) body
                            (loop for i below 4 collect (ldb (byte 8 (* 8 i)) crc))
                            (vector 6 0 0 0))))
    (is-equal "fields" (clairn/encoding:decode-utf8 (decompress-octets data :gzip)))
    (let ((v (copy-seq data)))
      (incf (aref v (length header)))
      (is-equal :corrupt (fault v :gzip)))))

(deftest compress-round-trip
  (let ((sample (read-data "sample.txt")))
    (dolist (format '(:gzip :zlib :deflate :brotli))
      (let ((c (compress-octets sample format)))
        ;; well compressed: Node's gzip -9 gives 10102 bytes
        (is (< (length c) 11000))
        (is (equalp sample (decompress-octets c format))))
      ;; in chunks, with an empty one
      (let ((k (make-compressor format)) (parts '()))
        (loop for s from 0 below (length sample) by 5000
              do (push (compressor-feed k sample :start s :end (min (length sample) (+ s 5000)))
                       parts))
        (push (compressor-feed k (make-octets 0)) parts)
        (push (compressor-feed k (make-octets 0) :last t) parts)
        (is (equalp sample (decompress-octets (apply #'concatenate 'octets (nreverse parts))
                                              format))))
      (dolist (s '("" "a" "abcabcabcabcabcabc"))
        (is (equalp (text s) (decompress-octets (compress-octets (text s) format) format)))))
    ;; data that do not compress take little more room
    (let ((noise (make-octets 70000)) (x 1))
      (dotimes (i (length noise))
        (setf x (mod (+ (* x 69069) 1) 4294967296)
              (aref noise i) (ldb (byte 8 24) x)))
      (dolist (format '(:gzip :brotli))
        (let ((c (compress-octets noise format)))
          (is (< (length c) 70100))
          (is (equalp noise (decompress-octets c format))))))))

(deftest http-content-encoding
  (let* ((body (compress-octets (text "<p>hello</p>") :brotli))
         (r (clairn/net:parse-response
             (concatenate 'octets
                          (text (format nil "HTTP/1.1 200 OK~C~CContent-Encoding: br~C~CContent-Length: ~D~C~C~C~C"
                                        #\Return #\Newline #\Return #\Newline (length body)
                                        #\Return #\Newline #\Return #\Newline))
                          body))))
    (is-equal "<p>hello</p>" (clairn/encoding:decode-utf8 (clairn/net:response-body r)))))
