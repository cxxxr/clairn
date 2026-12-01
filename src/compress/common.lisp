;;;; The decompressor: input buffer, bit reader, output history, prefix
;;;; codes and checksums.
;;;;
;;;; A decompressor takes its input a chunk at a time.  Decoding goes in steps
;;;; (a block header, a symbol, a stretch of stored bytes): a step that runs
;;;; out of input throws UNDERFLOW, and the step is taken again from its start
;;;; when more input comes.  A step changes the decoder's state (other than the
;;;; bit reader and the output, which are put back) only after its last read.

(defpackage :clairn/compress/common
  (:use :cl :clairn.util)
  (:export #:decompress-error #:corrupt
           #:crc32 #:crc32-update #:crc32-value #:adler32 #:adler32-update
           #:%make-decoder #:decoder-done-p #:decoder-step #:decoder-format #:decoder-phase
           #:decoder-out #:decoder-out-len #:decoder-window #:decoder-crc-hi #:decoder-crc-lo
           #:decoder-adler-a #:decoder-adler-b #:decoder-final #:decoder-lit #:decoder-dist
           #:decoder-remaining #:decoder-brotli #:decoder-pos #:decoder-end
           #:output-position #:read-bits #:read-long-bits #:align-to-byte #:input-left-p
           #:read-aligned-byte #:emit-byte #:copy-back #:update-check
           #:make-huff #:huff-single #:huff-symbols #:reverse-bits #:build-huff #:single-huff
           #:decode-symbol #:wait-for-input #:decompressor-feed))
(in-package :clairn/compress/common)

(define-condition decompress-error (error)
  ((kind :initarg :kind :initform :corrupt :reader decompress-error-kind)
   (message :initarg :message :initform "invalid data" :reader decompress-error-message))
  (:report (lambda (c stream)
             (format stream "~A" (decompress-error-message c)))))

(defun corrupt (message)
  (error 'decompress-error :kind :corrupt :message message))

;;; ---- checksums

;;; The register is kept as two 16-bit halves (a fixnum of clysm).  Four
;;; tables (slicing by 4) let the loop take four bytes at a time: table K
;;; is the register after the byte N and K zero bytes.

(deftype crc-table () '(simple-array (unsigned-byte 16) (256)))

(defun make-crc-tables ()
  "The CRC-32 tables (polynomial #xEDB88320): a vector of four (high
halves . low halves)."
  (let ((tables (make-array 4)))
    (let ((hi (make-array 256 :element-type '(unsigned-byte 16)))
          (lo (make-array 256 :element-type '(unsigned-byte 16))))
      (dotimes (n 256)
        (let ((h 0) (l n))
          (dotimes (k 8)
            (if (logbitp 0 l)
                (setf l (logxor #x8320 (logior (ash l -1) (ash (logand h 1) 15)))
                      h (logxor #xEDB8 (ash h -1)))
                (setf l (logior (ash l -1) (ash (logand h 1) 15))
                      h (ash h -1))))
          (setf (aref hi n) h (aref lo n) l)))
      (setf (svref tables 0) (cons hi lo)))
    (loop for k from 1 below 4
          do (let ((ph (car (svref tables (1- k)))) (pl (cdr (svref tables (1- k))))
                   (h0 (car (svref tables 0))) (l0 (cdr (svref tables 0)))
                   (hi (make-array 256 :element-type '(unsigned-byte 16)))
                   (lo (make-array 256 :element-type '(unsigned-byte 16))))
               (dotimes (n 256)
                 (let ((h (aref ph n)) (l (aref pl n)))
                   (setf (aref lo n) (logxor (logior (ash l -8) (ash (logand h 255) 8))
                                             (aref l0 (logand l 255)))
                         (aref hi n) (logxor (ash h -8) (aref h0 (logand l 255))))))
               (setf (svref tables k) (cons hi lo))))
    tables))

(defvar *crc-tables* (make-crc-tables))

(defun crc32-update (hi lo octets start end)
  "The CRC-32 register (its two 16-bit halves, inverted) after OCTETS from
START to END."
  (let* ((tables *crc-tables*)
         (h0 (car (svref tables 0))) (l0 (cdr (svref tables 0)))
         (h1 (car (svref tables 1))) (l1 (cdr (svref tables 1)))
         (h2 (car (svref tables 2))) (l2 (cdr (svref tables 2)))
         (h3 (car (svref tables 3))) (l3 (cdr (svref tables 3)))
         (hi hi) (lo lo))
    (declare (type crc-table h0 l0 h1 l1 h2 l2 h3 l3)
             (type (unsigned-byte 16) hi lo))
    (macrolet ((one (octets i)
                 `(let ((x (logand (logxor lo (aref ,octets ,i)) 255)))
                    (setf lo (logxor (logior (ash lo -8) (ash (logand hi 255) 8)) (aref l0 x))
                          hi (logxor (ash hi -8) (aref h0 x)))))
               (run (octets)
                 `(let ((i start))
                    (declare (type fixnum i))
                    (loop while (<= (+ i 4) end)
                          do (let ((x (logxor lo (logior (aref ,octets i)
                                                         (ash (aref ,octets (+ i 1)) 8))))
                                   (y (logxor hi (logior (aref ,octets (+ i 2))
                                                         (ash (aref ,octets (+ i 3)) 8)))))
                               (let ((a (logand x 255)) (b (ash x -8))
                                     (c (logand y 255)) (e (ash y -8)))
                                 (setf lo (logxor (aref l3 a) (aref l2 b) (aref l1 c) (aref l0 e))
                                       hi (logxor (aref h3 a) (aref h2 b) (aref h1 c) (aref h0 e)))))
                             (incf i 4))
                    (loop while (< i end)
                          do (one ,octets i)
                             (incf i)))))
      (if (typep octets 'octets)
          (let ((octets octets))
            (declare (type octets octets) (type fixnum start end))
            (run octets))
          (run octets)))
    (values hi lo)))

(defun crc32-value (hi lo)
  (logxor #xFFFFFFFF (logior (ash hi 16) lo)))

(defun crc32 (octets &key (start 0) (end (length octets)))
  "The CRC-32 of OCTETS (as in gzip and PNG)."
  (multiple-value-bind (hi lo) (crc32-update #xFFFF #xFFFF octets start end)
    (crc32-value hi lo)))

(defun adler32-update (a b octets start end)
  (let ((a a) (b b))
    (declare (type (integer 0 65520) a b))
    (macrolet ((run (octets)
                 `(loop for i of-type fixnum from start below end
                        do (let ((na (+ a (aref ,octets i))))
                             (setf a (if (>= na 65521) (- na 65521) na)))
                           (let ((nb (+ b a)))
                             (setf b (if (>= nb 65521) (- nb 65521) nb))))))
      (if (typep octets 'octets)
          (let ((octets octets))
            (declare (type octets octets) (type fixnum start end))
            (run octets))
          (run octets)))
    (values a b)))

(defun adler32 (octets &key (start 0) (end (length octets)))
  "The Adler-32 of OCTETS (as in zlib)."
  (multiple-value-bind (a b) (adler32-update 1 0 octets start end)
    (logior (ash b 16) a)))

;;; ---- the decoder

(defstruct (decoder (:constructor %make-decoder))
  (format :gzip)
  (step nil)                            ; the function that takes one step
  (buf (make-octets 0) :type octets)    ; input; POS..END not read yet
  (pos 0 :type fixnum)
  (end 0 :type fixnum)
  (bits 0 :type fixnum)                 ; bits read ahead (fewer than 24)
  (nbits 0 :type fixnum)
  (out (make-octets 4096) :type octets) ; output, with the history copies need
  (out-len 0 :type fixnum)
  (base 0)                              ; output bytes dropped before OUT[0]
  (emitted 0 :type fixnum)              ; OUT from EMITTED not given back yet
  (checked 0 :type fixnum)              ; OUT from CHECKED not in the checksum
  (crc-hi #xFFFF) (crc-lo #xFFFF) (adler-a 1) (adler-b 0)
  (window 32768)                        ; the history to keep
  (phase nil)
  (failed nil)                          ; nil, :corrupt, :truncated or :junk
  (message nil)
  ;; deflate
  (final nil) (lit nil) (dist nil) (remaining 0)
  ;; Brotli
  (brotli nil))

(defun decoder-done-p (d)
  (eq (decoder-phase d) :done))

(defun output-position (d)
  "The number of bytes the data have given so far."
  (+ (decoder-base d) (decoder-out-len d)))

;;; ---- bit reader (least significant bit first)

(defun next-byte (d)
  (let ((pos (decoder-pos d)))
    (when (>= pos (decoder-end d))
      (throw 'underflow nil))
    (setf (decoder-pos d) (1+ pos))
    (aref (decoder-buf d) pos)))

(defun read-bits (d n)
  "The next N (at most 16) bits."
  (declare (type (integer 0 16) n))
  (let ((bits (decoder-bits d)) (nbits (decoder-nbits d)))
    (declare (type (unsigned-byte 24) bits) (type (integer 0 23) nbits))
    (loop while (< nbits n)
          do (setf bits (logior bits (ash (next-byte d) nbits)))
             (incf nbits 8))
    (setf (decoder-bits d) (ash bits (- n))
          (decoder-nbits d) (- nbits n))
    (logand bits (1- (ash 1 n)))))

(defun read-long-bits (d n)
  "The next N bits, any number of them."
  (when (<= n 16)
    (return-from read-long-bits (read-bits d n)))
  (let ((value 0) (shift 0))
    (loop while (> n 0)
          do (let ((k (min n 16)))
               (setf value (logior value (ash (read-bits d k) shift)))
               (incf shift k)
               (decf n k)))
    value))

(defun align-to-byte (d)
  "Drop the bits up to the next byte boundary; they are the value."
  (let ((k (mod (decoder-nbits d) 8)))
    (prog1 (logand (decoder-bits d) (1- (ash 1 k)))
      (setf (decoder-bits d) (ash (decoder-bits d) (- k))
            (decoder-nbits d) (- (decoder-nbits d) k)))))

(defun input-left-p (d)
  "True when whole bytes of input are not read yet."
  (or (< (decoder-pos d) (decoder-end d)) (>= (decoder-nbits d) 8)))

(defun read-aligned-byte (d)
  "The next byte, the bit reader being at a byte boundary."
  (if (>= (decoder-nbits d) 8)
      (read-bits d 8)
      (next-byte d)))

;;; ---- output

(defun reserve-output (d n)
  (let ((out (decoder-out d)) (need (+ (decoder-out-len d) n)))
    (when (> need (length out))
      (let ((new (make-octets (max need (* 2 (length out))))))
        (replace new out :end2 (decoder-out-len d))
        (setf (decoder-out d) new)))))

(defun emit-byte (d byte)
  (reserve-output d 1)
  (let ((i (decoder-out-len d)))
    (setf (aref (decoder-out d) i) byte
          (decoder-out-len d) (1+ i))))

(defun copy-back (d distance length)
  "Copy LENGTH bytes from DISTANCE bytes back (DISTANCE at most OUT-LEN)."
  (reserve-output d length)
  (let* ((out (decoder-out d)) (o (decoder-out-len d)) (s (- o distance)))
    (declare (type octets out) (type fixnum o s length))
    (if (>= distance length)
        (replace out out :start1 o :start2 s :end2 (+ s length))
        (dotimes (i length)
          (setf (aref out (+ o i)) (aref out (+ s i)))))
    (setf (decoder-out-len d) (+ o length))))

(defun update-check (d)
  "Add the output from CHECKED to the checksum."
  (let ((from (decoder-checked d)) (to (decoder-out-len d)) (out (decoder-out d)))
    (when (< from to)
      (case (decoder-format d)
        (:gzip (multiple-value-bind (hi lo)
                   (crc32-update (decoder-crc-hi d) (decoder-crc-lo d) out from to)
                 (setf (decoder-crc-hi d) hi (decoder-crc-lo d) lo)))
        (:zlib (multiple-value-bind (a b)
                   (adler32-update (decoder-adler-a d) (decoder-adler-b d) out from to)
                 (setf (decoder-adler-a d) a (decoder-adler-b d) b))))
      (setf (decoder-checked d) to))))

(defun trim-output (d)
  "Drop the output that is given back and is older than the window."
  (let ((keep (decoder-window d)) (len (decoder-out-len d)))
    (when (> len (+ keep 65536))
      (let ((drop (- len keep)) (out (decoder-out d)))
        (replace out out :start2 drop :end2 len)
        (incf (decoder-base d) drop)
        (setf (decoder-out-len d) keep
              (decoder-emitted d) (- (decoder-emitted d) drop)
              (decoder-checked d) (- (decoder-checked d) drop))))))

;;; ---- prefix (Huffman) codes, canonical, as in deflate and Brotli

(defstruct huff
  (single nil)                          ; the one symbol of a code of no bits
  (count (make-array 16 :initial-element 0) :type simple-vector)
  (symbols #() :type simple-vector)     ; by code length, then by value
  ;; by the next TABLE-BITS bits: (symbol << 4) | length, or 0 when the
  ;; code is longer
  (table-bits 8 :type fixnum)
  (table (make-array 256 :initial-element 0) :type simple-vector))

(defun reverse-bits (code length)
  (let ((r 0))
    (dotimes (i length r)
      (setf r (logior (ash r 1) (logand code 1))
            code (ash code -1)))))

(defun build-huff (lengths &key (n (length lengths)) (deflate t) strict)
  "The prefix code of the code LENGTHS of symbols 0 to N - 1.  An
over-subscribed code is an error; so is, when DEFLATE, an incomplete one
other than a single code of one bit, and when STRICT, any incomplete one."
  (let ((count (make-array 16 :initial-element 0)) (max-length 0) (total 0))
    (dotimes (s n)
      (let ((l (aref lengths s)))
        (when (> l 0)
          (incf (svref count l))
          (incf total)
          (setf max-length (max max-length l)))))
    (let ((left 1))
      (loop for l from 1 to 15
            do (setf left (- (* 2 left) (svref count l)))
               (when (< left 0) (corrupt "over-subscribed prefix code")))
      (when (and (> left 0) (or strict (and deflate (> max-length 1))))
        (corrupt "incomplete prefix code")))
    (let* ((offsets (make-array 16 :initial-element 0))
           (symbols (make-array total))
           (table-bits (max 1 (min 10 max-length)))
           (size (ash 1 table-bits))
           (table (make-array size :initial-element 0)))
      (loop for l from 1 below 15
            do (setf (svref offsets (1+ l)) (+ (svref offsets l) (svref count l))))
      (dotimes (s n)
        (let ((l (aref lengths s)))
          (when (> l 0)
            (setf (svref symbols (svref offsets l)) s)
            (incf (svref offsets l)))))
      (let ((code 0) (i 0))
        (loop for l from 1 to 15
              do (dotimes (k (svref count l))
                   (when (<= l table-bits)
                     (let ((entry (logior (ash (svref symbols i) 4) l)))
                       (loop for j from (reverse-bits code l) below size by (ash 1 l)
                             do (setf (svref table j) entry))))
                   (incf code)
                   (incf i))
                 (setf code (ash code 1))))
      (make-huff :count count :symbols symbols :table-bits table-bits :table table))))

(defun single-huff (symbol)
  (make-huff :single symbol))

(defun decode-slow (d h)
  (let ((code 0) (first 0) (index 0) (count (huff-count h)))
    (loop for l from 1 to 15
          do (setf code (logior code (read-bits d 1)))
             (let ((c (svref count l)))
               (when (< (- code first) c)
                 (return-from decode-slow (svref (huff-symbols h) (+ index (- code first)))))
               (incf index c)
               (incf first c)
               (setf first (ash first 1) code (ash code 1))))
    (corrupt "invalid prefix code")))

(defun decode-symbol (d h)
  (let ((single (huff-single h)))
    (when single
      (return-from decode-symbol single)))
  (let ((bits (decoder-bits d)) (nbits (decoder-nbits d))
        (buf (decoder-buf d)) (pos (decoder-pos d)) (end (decoder-end d)))
    (declare (type (unsigned-byte 24) bits) (type (integer 0 23) nbits)
             (type fixnum pos end) (type octets buf))
    ;; (at most 23 bits ahead: they stay a fixnum of clysm)
    (loop while (and (< nbits 16) (< pos end))
          do (setf bits (logior bits (ash (aref buf pos) nbits)))
             (incf pos)
             (incf nbits 8))
    (setf (decoder-pos d) pos)
    (let* ((tb (huff-table-bits h))
           (e (svref (huff-table h) (logand bits (1- (ash 1 tb)))))
           (l (logand e 15)))
      (declare (type (integer 1 10) tb))
      (declare (type fixnum e l))
      (cond ((and (/= e 0) (<= l nbits))
             (setf (decoder-bits d) (ash bits (- l))
                   (decoder-nbits d) (- nbits l))
             (ash e -4))
            (t
             (setf (decoder-bits d) bits (decoder-nbits d) nbits)
             (decode-slow d h))))))

;;; ---- feeding

(defun wait-for-input ()
  "End the steps for now, keeping what the step has done."
  (throw 'underflow :wait))

(defun decoder-run (d)
  "Take steps until the data end or the input runs out."
  (let ((step (decoder-step d)) pos bits nbits out-len)
    (unless (catch 'underflow
              (loop
                (when (eq (decoder-phase d) :done)
                  (return t))
                (setf pos (decoder-pos d) bits (decoder-bits d)
                      nbits (decoder-nbits d) out-len (decoder-out-len d))
                (funcall step d)))
      ;; the step ran out of input: take it again from its start
      (setf (decoder-pos d) pos (decoder-bits d) bits
            (decoder-nbits d) nbits (decoder-out-len d) out-len))))

(defun append-input (d octets start end)
  (let* ((buf (decoder-buf d)) (pos (decoder-pos d)) (left (- (decoder-end d) pos))
         (n (- end start)))
    (cond ((<= (+ left n) (length buf))
           (replace buf buf :start2 pos :end2 (decoder-end d)))
          (t
           (let ((new (make-octets (max (+ left n) (* 2 (length buf))))))
             (replace new buf :start2 pos :end2 (decoder-end d))
             (setf buf new (decoder-buf d) new))))
    (replace buf octets :start1 left :start2 start :end2 end)
    (setf (decoder-pos d) 0 (decoder-end d) (+ left n))))

(defun fail (d kind message)
  (setf (decoder-failed d) kind (decoder-message d) message))

(defun decoder-feed-1 (d octets start end last)
  (unless (decoder-failed d)
    (append-input d octets start end)
    (handler-case
        (progn
          (decoder-run d)
          (cond ((and (decoder-done-p d) (input-left-p d))
                 (fail d :junk "data after the end of the compressed data"))
                ((and last (not (decoder-done-p d)))
                 (fail d :truncated "the compressed data end too soon"))))
      (decompress-error (e)
        (fail d (decompress-error-kind e) (decompress-error-message e))))))

(defun decompressor-feed (d octets &key (start 0) (end (length octets)) last)
  "Give D the next chunk of compressed data (LAST: the data end with it).
-> the bytes that the data give from it, and, when the data are not valid,
the kind of fault (:corrupt, :truncated or :junk) and a message.  The bytes
before a fault are given."
  ;; Long input goes in pieces, so that the output history stays short.
  (let ((chunks '()) (total 0))
    (flet ((take ()
             (update-check d)
             (let ((from (decoder-emitted d)) (to (decoder-out-len d)))
               (when (< from to)
                 (push (subseq (decoder-out d) from to) chunks)
                 (incf total (- to from)))
               (setf (decoder-emitted d) to))
             (trim-output d)))
      (loop for s from start below end by 65536
            do (decoder-feed-1 d octets s (min end (+ s 65536)) nil)
               (take))
      (when last
        (decoder-feed-1 d octets end end t)
        (take)))
    (let ((result (make-octets total)) (i total))
      (dolist (chunk chunks)
        (decf i (length chunk))
        (replace result chunk :start1 i))
      (values result (decoder-failed d) (decoder-message d)))))
