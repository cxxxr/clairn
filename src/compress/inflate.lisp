;;;; Inflate: deflate data (RFC 1951), raw or in the zlib (RFC 1950) or gzip
;;;; (RFC 1952) wrapper.  The wrappers' headers and checksums are checked as
;;;; zlib checks them.

(defpackage :clairn/compress/inflate
  (:use :cl :clairn/util)
  (:import-from :clairn/compress/common
                #:corrupt #:crc32 #:crc32-value #:decoder-format #:decoder-phase
                #:decoder-crc-hi #:decoder-crc-lo #:decoder-adler-a #:decoder-adler-b
                #:decoder-final #:decoder-lit #:decoder-dist #:decoder-remaining
                #:output-position #:read-bits #:align-to-byte #:input-left-p
                #:read-aligned-byte #:emit-byte #:copy-back #:update-check
                #:make-huff #:huff-single #:huff-symbols #:build-huff #:decode-symbol
                #:wait-for-input #:decoder-pos #:decoder-end)
  (:export #:inflate-step #:fixed-lengths
           #:*code-length-order* #:*length-base* #:*length-extra*
           #:*distance-base* #:*distance-extra*))
(in-package :clairn/compress/inflate)

(defparameter *length-base*
  #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defparameter *length-extra*
  #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defparameter *distance-base*
  #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
    4097 6145 8193 12289 16385 24577))
(defparameter *distance-extra*
  #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))

(defun fixed-lengths ()
  (let ((v (make-array 288)))
    (dotimes (i 288 v)
      (setf (svref v i) (cond ((< i 144) 8) ((< i 256) 9) ((< i 280) 7) (t 8))))))

(defvar *fixed-lit* (build-huff (fixed-lengths)))
(defvar *fixed-dist* (build-huff (make-array 32 :initial-element 5)))

;;; ---- wrappers

(defun zlib-header-step (d)
  (let ((cmf (read-bits d 8)) (flg (read-bits d 8)))
    (unless (= (logand cmf 15) 8) (corrupt "unknown compression method"))
    (when (> (ash cmf -4) 7) (corrupt "invalid window size"))
    (unless (zerop (mod (+ (* cmf 256) flg) 31)) (corrupt "incorrect header check"))
    (when (logbitp 5 flg) (corrupt "a preset dictionary is needed"))
    (setf (decoder-phase d) :block)))

(defun gzip-header-step (d)
  (let ((header '()))
    (flet ((byte8 ()
             (let ((b (read-bits d 8)))
               (push b header)
               b)))
      (unless (and (= (byte8) #x1F) (= (byte8) #x8B)) (corrupt "incorrect header check"))
      (unless (= (byte8) 8) (corrupt "unknown compression method"))
      (let ((flags (byte8)))
        (unless (zerop (logand flags #xE0)) (corrupt "unknown header flags set"))
        (dotimes (i 6) (byte8))         ; MTIME, XFL, OS
        (when (logbitp 2 flags)         ; FEXTRA
          (let ((xlen (logior (byte8) (ash (byte8) 8))))
            (dotimes (i xlen) (byte8))))
        (when (logbitp 3 flags)         ; FNAME
          (loop until (zerop (byte8))))
        (when (logbitp 4 flags)         ; FCOMMENT
          (loop until (zerop (byte8))))
        (when (logbitp 1 flags)         ; FHCRC
          (let* ((bytes (coerce (reverse header) 'octets))
                 (crc (logand (crc32 bytes) #xFFFF))
                 (stored (logior (read-bits d 8) (ash (read-bits d 8) 8))))
            (unless (= crc stored) (corrupt "header crc mismatch"))))
        (setf (decoder-phase d) :block)))))

(defun trailer-step (d)
  (align-to-byte d)
  (update-check d)
  (ecase (decoder-format d)
    (:gzip
     (let ((crc 0) (size 0))
       (dotimes (i 4) (setf crc (logior crc (ash (read-aligned-byte d) (* 8 i)))))
       (dotimes (i 4) (setf size (logior size (ash (read-aligned-byte d) (* 8 i)))))
       (unless (= crc (crc32-value (decoder-crc-hi d) (decoder-crc-lo d)))
         (corrupt "incorrect data check"))
       (unless (= size (ldb (byte 32 0) (output-position d)))
         (corrupt "incorrect length check"))))
    (:zlib
     (let ((adler 0))
       (dotimes (i 4) (setf adler (logior (ash adler 8) (read-aligned-byte d))))
       (unless (= adler (logior (ash (decoder-adler-b d) 16) (decoder-adler-a d)))
         (corrupt "incorrect data check"))))
    (:deflate nil))
  (setf (decoder-phase d) :done))

;;; ---- blocks

(defparameter *code-length-order* #(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))

(defun read-dynamic-codes (d)
  "-> the literal/length code and the distance code of a dynamic block."
  (let ((hlit (+ (read-bits d 5) 257))
         (hdist (+ (read-bits d 5) 1))
         (hclen (+ (read-bits d 4) 4))
         (cl-lengths (make-array 19 :initial-element 0)))
    (when (or (> hlit 286) (> hdist 30))
      (corrupt "too many length or distance symbols"))
    (dotimes (i hclen)
      (setf (svref cl-lengths (svref *code-length-order* i)) (read-bits d 3)))
    (let ((cl (build-huff cl-lengths :strict t))
          (lengths (make-array (+ hlit hdist) :initial-element 0))
          (i 0))
      (when (and (null (huff-single cl)) (zerop (length (huff-symbols cl))))
        (corrupt "invalid code lengths set"))
      (loop while (< i (+ hlit hdist))
            do (let ((sym (decode-symbol d cl)))
                 (if (< sym 16)
                     (progn (setf (svref lengths i) sym) (incf i))
                     (multiple-value-bind (value repeat)
                         (case sym
                           (16 (when (zerop i) (corrupt "invalid bit length repeat"))
                            (values (svref lengths (1- i)) (+ 3 (read-bits d 2))))
                           (17 (values 0 (+ 3 (read-bits d 3))))
                           (t (values 0 (+ 11 (read-bits d 7)))))
                       (when (> (+ i repeat) (+ hlit hdist))
                         (corrupt "invalid bit length repeat"))
                       (dotimes (k repeat)
                         (setf (svref lengths i) value)
                         (incf i))))))
      (when (zerop (svref lengths 256))
        (corrupt "invalid code -- missing end-of-block"))
      (let ((dist-lengths (subseq lengths hlit)))
        (values (build-huff lengths :n hlit)
                (if (every #'zerop dist-lengths)
                    (make-huff)
                    (build-huff dist-lengths)))))))

(defun block-step (d)
  (let ((final (= (read-bits d 1) 1)) (type (read-bits d 2)))
    (case type
      (0 (align-to-byte d)
       (let ((len (logior (read-aligned-byte d) (ash (read-aligned-byte d) 8)))
             (nlen (logior (read-aligned-byte d) (ash (read-aligned-byte d) 8))))
         (unless (= len (logxor nlen #xFFFF)) (corrupt "invalid stored block lengths"))
         (setf (decoder-final d) final (decoder-remaining d) len
               (decoder-phase d) :stored)))
      (1 (setf (decoder-final d) final (decoder-lit d) *fixed-lit*
               (decoder-dist d) *fixed-dist* (decoder-phase d) :codes))
      (2 (multiple-value-bind (lit dist) (read-dynamic-codes d)
           (setf (decoder-final d) final (decoder-lit d) lit (decoder-dist d) dist
                 (decoder-phase d) :codes)))
      (t (corrupt "invalid block type")))))

(defun end-of-block (d)
  (setf (decoder-phase d) (cond ((not (decoder-final d)) :block)
                                ((eq (decoder-format d) :deflate) :done)
                                (t :trailer))))

(defun stored-step (d)
  (loop while (and (> (decoder-remaining d) 0) (input-left-p d))
        do (emit-byte d (read-aligned-byte d))
           (decf (decoder-remaining d)))
  (if (zerop (decoder-remaining d))
      (end-of-block d)
      (wait-for-input)))

(defun codes-step (d)
  ;; symbols one after another while the input surely holds the next one
  ;; (at most 48 bits): an underflow then can only come in the first, and
  ;; DECODER-RUN takes the step again from it
  (loop
    (let ((sym (decode-symbol d (decoder-lit d))))
      (cond ((< sym 256) (emit-byte d sym))
            ((= sym 256) (end-of-block d) (return))
            ((> sym 285) (corrupt "invalid literal/length code"))
            (t
             (let* ((k (- sym 257))
                    (length (+ (svref *length-base* k) (read-bits d (svref *length-extra* k))))
                    (dsym (decode-symbol d (decoder-dist d))))
               (when (>= dsym 30) (corrupt "invalid distance code"))
               (let ((distance (+ (svref *distance-base* dsym)
                                  (read-bits d (svref *distance-extra* dsym)))))
                 (when (> distance (output-position d))
                   (corrupt "invalid distance too far back"))
                 (copy-back d distance length))))))
    (when (< (- (decoder-end d) (decoder-pos d)) 8)
      (return))))

(defun inflate-step (d)
  (ecase (decoder-phase d)
    (:codes (codes-step d))
    (:block (block-step d))
    (:stored (stored-step d))
    (:zlib-header (zlib-header-step d))
    (:gzip-header (gzip-header-step d))
    (:trailer (trailer-step d))))
