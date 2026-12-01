;;;; Brotli decompression (RFC 7932), with the large window of the reference
;;;; decoder.  The steps are those of common.lisp: a meta-block's header is
;;;; read in a few steps, then a command, each literal and each copy is one.

(defpackage :clairn/compress/brotli
  (:use :cl :clairn.util)
  (:import-from :clairn/compress/common
                #:corrupt #:decoder-phase #:decoder-out #:decoder-out-len #:decoder-window
                #:decoder-remaining #:decoder-brotli
                #:output-position #:read-bits #:read-long-bits #:align-to-byte #:input-left-p
                #:read-aligned-byte #:emit-byte #:copy-back
                #:build-huff #:single-huff #:decode-symbol #:wait-for-input
                #:decoder-pos #:decoder-end)
  (:import-from :clairn/compress/brotli-data
                #:*brotli-dictionary-hex* #:*brotli-transform-source*)
  (:export #:make-brotli #:brotli-step
           #:*code-length-code-order* #:*insert-base* #:*insert-extra* #:*copy-base*
           #:*copy-extra* #:*command-insert-start* #:*command-copy-start*))
(in-package :clairn/compress/brotli)

(defun hex-octets (parts)
  (let* ((total (reduce #'+ parts :key #'length))
         (out (make-octets (floor total 2)))
         (o 0))
    (dolist (part parts out)
      (loop for i from 0 below (length part) by 2
            do (setf (aref out o) (+ (* 16 (hex-digit-value (char part i)))
                                     (hex-digit-value (char part (1+ i)))))
               (incf o)))))

(defvar *brotli-dictionary* (hex-octets *brotli-dictionary-hex*))
(defvar *brotli-transforms*
  (map 'vector (lambda (entry)
                 (list (coerce (first entry) 'octets) (second entry)
                       (coerce (third entry) 'octets)))
       *brotli-transform-source*))

(defparameter *dictionary-bits*
  #(0 0 0 0 10 10 11 11 10 10 10 10 10 9 9 8 7 7 8 7 7 6 6 5 5))

(defvar *dictionary-offsets*
  (let ((v (make-array 25 :initial-element 0)))
    (loop for l from 4 below 24
          do (setf (svref v (1+ l)) (+ (svref v l) (* l (ash 1 (svref *dictionary-bits* l))))))
    v))

(defparameter *insert-base*
  #(0 1 2 3 4 5 6 8 10 14 18 26 34 50 66 98 130 194 322 578 1090 2114 6210 22594))
(defparameter *insert-extra*
  #(0 0 0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 7 8 9 10 12 14 24))
(defparameter *copy-base*
  #(2 3 4 5 6 7 8 9 10 12 14 18 22 30 38 54 70 102 134 198 326 582 1094 2118))
(defparameter *copy-extra*
  #(0 0 0 0 0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 7 8 9 10 24))
(defparameter *block-count-base*
  #(1 5 9 13 17 25 33 41 49 65 81 97 113 145 177 209 241 305 369 497 753 1265 2289
    4337 8433 16625))
(defparameter *block-count-extra*
  #(2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 6 6 7 8 9 10 11 12 13 24))
;; the insert and copy length codes that each 64 command codes start from
(defparameter *command-insert-start* #(0 0 0 0 8 8 0 16 8 16 16))
(defparameter *command-copy-start* #(0 8 0 8 0 8 16 0 16 8 16))

(defparameter *code-length-code-order* #(1 2 3 4 0 5 17 6 16 7 8 9 10 11 12 13 14 15))

;;; ---- literal contexts (section 7.1)

(defvar *lut0*
  (let ((v (make-array 256 :initial-element 0))
        (head #(0 0 0 0 0 0 0 0 0 4 4 0 0 4 0 0
                0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
                8 12 16 12 12 20 12 16 24 28 12 12 32 12 36 12
                44 44 44 44 44 44 44 44 44 44 32 32 24 40 28 12
                12 48 52 52 52 48 52 52 52 48 52 52 52 52 52 48
                52 52 52 52 52 48 52 52 52 52 52 24 12 28 12 12
                12 56 60 60 60 56 60 60 60 56 60 60 60 60 60 56
                60 60 60 60 60 56 60 60 60 60 60 24 12 28 12 0)))
    (dotimes (i 256 v)
      (setf (svref v i) (cond ((< i 128) (svref head i))
                              ((< i 192) (logand i 1))
                              (t (+ 2 (logand i 1))))))))

(defvar *lut1*
  (let ((v (make-array 256 :initial-element 0))
        (head #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
                0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
                0 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
                2 2 2 2 2 2 2 2 2 2 1 1 1 1 1 1
                1 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2
                2 2 2 2 2 2 2 2 2 2 2 1 1 1 1 1
                1 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3
                3 3 3 3 3 3 3 3 3 3 3 1 1 1 1 0)))
    (dotimes (i 256 v)
      (setf (svref v i) (cond ((< i 128) (svref head i))
                              ((< i 224) 0)
                              (t 2))))))

(defvar *lut2*
  (let ((v (make-array 256 :initial-element 0)))
    (dotimes (i 256 v)
      (setf (svref v i) (cond ((= i 0) 0) ((< i 16) 1) ((< i 64) 2) ((< i 128) 3)
                              ((< i 192) 4) ((< i 240) 5) ((< i 255) 6) (t 7))))))

(defun literal-context (mode p1 p2)
  (case mode
    (0 (logand p1 63))
    (1 (ash p1 -2))
    (2 (logior (svref *lut0* p1) (svref *lut1* p2)))
    (t (logior (ash (svref *lut2* p1) 3) (svref *lut2* p2)))))

;;; ---- state

(defconstant +no-switch+ (ash 1 28)
  "The block length of a category with one block type: it never switches.")

(defstruct brotli
  (large nil) (max-backward 0)
  (last nil) (mlen 0)                   ; the last meta-block; bytes left in it
  (nbltypes (vector 1 1 1))             ; literal, command, distance
  (type-codes (vector nil nil nil))
  (count-codes (vector nil nil nil))
  (blen (vector 0 0 0))
  (btype (vector 0 0 0))
  (rb (vector 1 0 1 0 1 0))             ; second last and last block type
  (npostfix 0) (ndirect 0)
  (cmodes #()) (lit-map #()) (dist-map #())
  (lit-trees #()) (cmd-trees #()) (dist-trees #()) (trees-read 0)
  (dist-rb (vector 16 15 11 4)) (dist-idx 0)
  (insert 0) (copy 0) (implicit nil))

;;; ---- reading prefix codes (section 3)

(defun read-varlen8 (d)
  (if (zerop (read-bits d 1))
      0
      (let ((n (read-bits d 3)))
        (if (zerop n) 1 (+ (ash 1 n) (read-bits d n))))))

(defun read-code-length-length (d)
  (case (read-bits d 2)
    (0 0) (1 4) (2 3)
    (t (cond ((zerop (read-bits d 1)) 2)
             ((zerop (read-bits d 1)) 1)
             (t 5)))))

(defun read-simple-code (d size)
  (let* ((n (1+ (read-bits d 2)))
         (bits (integer-length (1- size)))
         (symbols (make-array n)))
    (dotimes (i n)
      (let ((s (read-bits d bits)))
        (when (>= s size) (corrupt "invalid simple prefix code"))
        (when (find s symbols :end i) (corrupt "duplicate symbol in a simple prefix code"))
        (setf (svref symbols i) s)))
    (if (= n 1)
        (single-huff (svref symbols 0))
        (let ((lengths (make-array size :initial-element 0)))
          (map nil (lambda (s l) (setf (svref lengths s) l))
               symbols
               (case n
                 (2 '(1 1))
                 (3 '(1 2 2))
                 (t (if (zerop (read-bits d 1)) '(2 2 2 2) '(1 2 3 3)))))
          (build-huff lengths :deflate nil)))))

(defun read-complex-code (d size hskip)
  (let ((cl (make-array 18 :initial-element 0)) (space 32) (count 0) (only nil))
    (loop for i from hskip below 18
          do (let ((v (read-code-length-length d)) (s (svref *code-length-code-order* i)))
               (setf (svref cl s) v)
               (unless (zerop v)
                 (decf space (ash 32 (- v)))
                 (incf count)
                 (setf only s)
                 (when (<= space 0) (return)))))
    (unless (or (= count 1) (zerop space)) (corrupt "invalid code length code"))
    (let ((cl-code (if (= count 1) (single-huff only) (build-huff cl :deflate nil)))
          (lengths (make-array size :initial-element 0))
          (symbol 0) (previous 8) (repeat 0) (repeat-length 0) (space 32768))
      (loop while (and (< symbol size) (> space 0))
            do (let ((c (decode-symbol d cl-code)))
                 (cond ((< c 16)
                        (setf (svref lengths symbol) c repeat 0)
                        (incf symbol)
                        (unless (zerop c)
                          (setf previous c)
                          (decf space (ash 32768 (- c)))))
                       (t
                        (let ((extra (if (= c 16) 2 3))
                              (new-length (if (= c 16) previous 0)))
                          (unless (= repeat-length new-length)
                            (setf repeat 0 repeat-length new-length))
                          (let ((old repeat))
                            (when (> repeat 0)
                              (setf repeat (ash (- repeat 2) extra)))
                            (incf repeat (+ 3 (read-bits d extra)))
                            (let ((delta (- repeat old)))
                              (when (> (+ symbol delta) size)
                                (corrupt "invalid prefix code repeat"))
                              (dotimes (k delta)
                                (setf (svref lengths symbol) repeat-length)
                                (incf symbol))
                              (unless (zerop repeat-length)
                                (decf space (* delta (ash 32768 (- repeat-length))))))))))))
      (unless (zerop space) (corrupt "invalid prefix code"))
      (build-huff lengths :deflate nil))))

(defun read-prefix-code (d size)
  (let ((hskip (read-bits d 2)))
    (if (= hskip 1)
        (read-simple-code d size)
        (read-complex-code d size hskip))))

(defun read-block-count (d code)
  (let ((s (decode-symbol d code)))
    (+ (svref *block-count-base* s) (read-long-bits d (svref *block-count-extra* s)))))

(defun read-context-map (d size ntrees)
  (let ((map (make-array size :initial-element 0)))
    (when (> ntrees 1)
      (let* ((rlemax (if (zerop (read-bits d 1)) 0 (1+ (read-bits d 4))))
             (code (read-prefix-code d (+ ntrees rlemax)))
             (i 0))
        (loop while (< i size)
              do (let ((c (decode-symbol d code)))
                   (cond ((zerop c) (incf i))
                         ((<= c rlemax)
                          (let ((reps (+ (ash 1 c) (read-bits d c))))
                            (when (> (+ i reps) size) (corrupt "invalid context map"))
                            (incf i reps)))
                         (t (setf (svref map i) (- c rlemax))
                            (incf i)))))
        (unless (zerop (read-bits d 1))
          ;; inverse move-to-front
          (let ((mtf (make-array 256)))
            (dotimes (k 256) (setf (svref mtf k) k))
            (dotimes (k size)
              (let* ((index (svref map k)) (value (svref mtf index)))
                (setf (svref map k) value)
                (replace mtf mtf :start1 1 :end1 (1+ index) :start2 0 :end2 index)
                (setf (svref mtf 0) value)))))))
    map))

;;; ---- steps

(defun stream-header-step (d)
  (let ((b (decoder-brotli d)) (large nil)
        (wbits (if (zerop (read-bits d 1))
                   16
                   (let ((n (read-bits d 3)))
                     (if (/= n 0)
                         (+ 17 n)
                         (let ((m (read-bits d 3)))
                           (cond ((= m 1) nil)
                                 ((/= m 0) (+ 8 m))
                                 (t 17))))))))
    (unless wbits
      ;; the large window: a reserved bit, then 6 bits of WBITS
      (unless (zerop (read-bits d 1)) (corrupt "invalid window bits"))
      (setf wbits (read-bits d 6) large t)
      (unless (<= 10 wbits 30) (corrupt "invalid window bits")))
    (setf (brotli-large b) large
          (brotli-max-backward b) (- (ash 1 wbits) 16)
          (decoder-window d) (ash 1 wbits)
          (decoder-phase d) :mb-header)))

(defun check-padding (d)
  (unless (zerop (align-to-byte d)) (corrupt "nonzero padding bits")))

(defun end-meta-block (d)
  (if (brotli-last (decoder-brotli d))
      (progn (check-padding d) (setf (decoder-phase d) :done))
      (setf (decoder-phase d) :mb-header)))

(defun meta-block-header-step (d)
  (let ((b (decoder-brotli d)) (last (= (read-bits d 1) 1)))
    (when (and last (= (read-bits d 1) 1))
      ;; ISLASTEMPTY
      (check-padding d)
      (setf (decoder-phase d) :done)
      (return-from meta-block-header-step))
    (let ((nibbles (read-bits d 2)))
      (if (= nibbles 3)
          ;; metadata
          (let ((skip-bytes 0) (skip 0))
            (unless (zerop (read-bits d 1)) (corrupt "reserved bit set"))
            (setf skip-bytes (read-bits d 2))
            (dotimes (i skip-bytes)
              (let ((v (read-bits d 8)))
                (when (and (> skip-bytes 1) (= i (1- skip-bytes)) (zerop v))
                  (corrupt "exuberant metadata length"))
                (setf skip (logior skip (ash v (* 8 i))))))
            (when (> skip-bytes 0) (incf skip))
            (check-padding d)
            (setf (brotli-last b) last (decoder-remaining d) skip
                  (decoder-phase d) :metadata))
          (let ((n (+ 4 nibbles)) (mlen 0))
            (dotimes (i n)
              (let ((v (read-bits d 4)))
                (when (and (> n 4) (= i (1- n)) (zerop v))
                  (corrupt "exuberant meta-block length"))
                (setf mlen (logior mlen (ash v (* 4 i))))))
            (incf mlen)
            (let ((uncompressed (and (not last) (= (read-bits d 1) 1))))
              (when uncompressed (check-padding d))
              (setf (brotli-last b) last (brotli-mlen b) mlen
                    (decoder-remaining d) mlen
                    (decoder-phase d) (if uncompressed :uncompressed :mb-blocks))))))))

(defun copy-input-step (d emit)
  "Copy (EMIT) or skip the REMAINING bytes of input."
  (loop while (and (> (decoder-remaining d) 0) (input-left-p d))
        do (let ((byte (read-aligned-byte d)))
             (when emit (emit-byte d byte)))
           (decf (decoder-remaining d)))
  (if (zerop (decoder-remaining d))
      (end-meta-block d)
      (wait-for-input)))

(defun meta-block-blocks-step (d)
  (let ((nbltypes (vector 1 1 1)) (type-codes (vector nil nil nil))
        (count-codes (vector nil nil nil)) (blen (vector +no-switch+ +no-switch+ +no-switch+)))
    (dotimes (c 3)
      (let ((n (1+ (read-varlen8 d))))
        (setf (svref nbltypes c) n)
        (when (>= n 2)
          (setf (svref type-codes c) (read-prefix-code d (+ n 2))
                (svref count-codes c) (read-prefix-code d 26)
                (svref blen c) (read-block-count d (svref count-codes c))))))
    (let* ((npostfix (read-bits d 2))
           (ndirect (ash (read-bits d 4) npostfix))
           (cmodes (make-array (svref nbltypes 0))))
      (dotimes (i (length cmodes))
        (setf (svref cmodes i) (read-bits d 2)))
      (let ((b (decoder-brotli d)))
        (setf (brotli-nbltypes b) nbltypes (brotli-type-codes b) type-codes
              (brotli-count-codes b) count-codes (brotli-blen b) blen
              (brotli-btype b) (vector 0 0 0) (brotli-rb b) (vector 1 0 1 0 1 0)
              (brotli-npostfix b) npostfix (brotli-ndirect b) ndirect
              (brotli-cmodes b) cmodes
              (decoder-phase d) :mb-lit-map)))))

(defun meta-block-map-step (d)
  (let* ((b (decoder-brotli d))
         (literal (eq (decoder-phase d) :mb-lit-map))
         (ntrees (1+ (read-varlen8 d)))
         (map (read-context-map d (* (if literal 64 4)
                                     (svref (brotli-nbltypes b) (if literal 0 2)))
                                ntrees)))
    (if literal
        (setf (brotli-lit-map b) map (brotli-lit-trees b) (make-array ntrees)
              (decoder-phase d) :mb-dist-map)
        (setf (brotli-dist-map b) map (brotli-dist-trees b) (make-array ntrees)
              (brotli-cmd-trees b) (make-array (svref (brotli-nbltypes b) 1))
              (brotli-trees-read b) 0
              (decoder-phase d) :mb-trees))))

(defun distance-alphabet-size (b)
  (+ 16 (brotli-ndirect b)
     (ash (if (brotli-large b) 124 48) (brotli-npostfix b))))

(defun meta-block-trees-step (d)
  (let* ((b (decoder-brotli d)) (k (brotli-trees-read b))
         (nl (length (brotli-lit-trees b))) (ni (length (brotli-cmd-trees b)))
         (nd (length (brotli-dist-trees b))))
    (multiple-value-bind (trees index size)
        (cond ((< k nl) (values (brotli-lit-trees b) k 256))
              ((< k (+ nl ni)) (values (brotli-cmd-trees b) (- k nl) 704))
              (t (values (brotli-dist-trees b) (- k nl ni) (distance-alphabet-size b))))
      (setf (svref trees index) (read-prefix-code d size))
      (setf (brotli-trees-read b) (1+ k))
      (when (= (1+ k) (+ nl ni nd))
        (setf (decoder-phase d) :command)))))

(defun block-switch-step (d c)
  (let* ((b (decoder-brotli d))
         (s (decode-symbol d (svref (brotli-type-codes b) c)))
         (count (read-block-count d (svref (brotli-count-codes b) c)))
         (rb (brotli-rb b)) (n (svref (brotli-nbltypes b) c))
         (new (case s
                (0 (svref rb (* 2 c)))
                (1 (1+ (svref rb (1+ (* 2 c)))))
                (t (- s 2)))))
    (when (>= new n) (decf new n))
    (setf (svref rb (* 2 c)) (svref rb (1+ (* 2 c)))
          (svref rb (1+ (* 2 c))) new
          (svref (brotli-btype b) c) new
          (svref (brotli-blen b) c) count)))

(defun command-step (d)
  (let* ((b (decoder-brotli d)) (blen (brotli-blen b)))
    (when (zerop (svref blen 1))
      (block-switch-step d 1)
      (return-from command-step))
    (let* ((s (decode-symbol d (svref (brotli-cmd-trees b) (svref (brotli-btype b) 1))))
           (range (ash s -6))
           (ic (+ (svref *command-insert-start* range) (logand (ash s -3) 7)))
           (cc (+ (svref *command-copy-start* range) (logand s 7)))
           (insert (+ (svref *insert-base* ic) (read-long-bits d (svref *insert-extra* ic))))
           (copy (+ (svref *copy-base* cc) (read-long-bits d (svref *copy-extra* cc)))))
      (decf (svref blen 1))
      (setf (brotli-insert b) insert (brotli-copy b) copy
            (brotli-implicit b) (< range 2)
            (decoder-phase d) :literals))))

(defun literal-step (d)
  (let* ((b (decoder-brotli d)) (blen (brotli-blen b)))
    (cond ((zerop (brotli-insert b))
           (if (zerop (brotli-mlen b))
               (end-meta-block d)
               (setf (decoder-phase d) :distance)))
          ((zerop (svref blen 0))
           (block-switch-step d 0))
          ((zerop (brotli-mlen b))
           (corrupt "the insert length exceeds the meta-block"))
          (t
           ;; literals one after another while the block, the insert and
           ;; the meta-block go on and the input surely holds the next one
           ;; (at most 15 bits): an underflow then can only come in the
           ;; first, and DECODER-RUN takes the step again from it
           (let* ((type (svref (brotli-btype b) 0))
                  (mode (svref (brotli-cmodes b) type))
                  (trees (brotli-lit-trees b)) (map (brotli-lit-map b))
                  (base (* 64 type))
                  (insert (brotli-insert b)) (mlen (brotli-mlen b)) (left (svref blen 0)))
             (declare (type fixnum insert mlen left base))
             (loop
               (let* ((out (decoder-out d)) (n (decoder-out-len d))
                      (p1 (if (> n 0) (aref out (- n 1)) 0))
                      (p2 (if (> n 1) (aref out (- n 2)) 0))
                      (context (literal-context mode p1 p2))
                      (tree (svref trees (svref map (+ base context))))
                      (literal (decode-symbol d tree)))
                 (declare (type octets out) (type fixnum n))
                 (emit-byte d literal)
                 (decf left)
                 (decf insert)
                 (decf mlen)
                 (when (or (zerop left) (zerop insert) (zerop mlen)
                           (< (- (decoder-end d) (decoder-pos d)) 4))
                   (return))))
             (setf (svref blen 0) left (brotli-insert b) insert (brotli-mlen b) mlen))))))

(defun ring-distance (b code)
  "The distance of the distance CODE below 16, from the last distances."
  (let* ((rb (brotli-dist-rb b)) (idx (brotli-dist-idx b))
         (last (svref rb (logand (- idx 1) 3)))
         (second (svref rb (logand (- idx 2) 3))))
    (case code
      (0 last)
      (1 second)
      (2 (svref rb (logand (- idx 3) 3)))
      (3 (svref rb (logand (- idx 4) 3)))
      (t (let ((base (if (< code 10) last second))
               (delta (svref #(-1 1 -2 2 -3 3) (mod (- code 4) 6))))
           (+ base delta))))))

(defun transform-word (word type)
  (let ((w (cond ((<= 3 type 11) (subseq word (min (length word) (- type 2))))
                 ((<= 12 type 20) (subseq word 0 (max 0 (- (length word) (- type 11)))))
                 (t (copy-seq word)))))
    (flet ((ferment (pos)
             (let ((c (aref w pos)) (len (length w)))
               (cond ((< c 192)
                      (when (<= 97 c 122) (setf (aref w pos) (logxor c 32)))
                      1)
                     ((< c 224)
                      (when (< (1+ pos) len)
                        (setf (aref w (1+ pos)) (logxor (aref w (1+ pos)) 32)))
                      2)
                     (t
                      (when (< (+ pos 2) len)
                        (setf (aref w (+ pos 2)) (logxor (aref w (+ pos 2)) 5)))
                      3)))))
      (case type
        (1 (when (> (length w) 0) (ferment 0)))
        (2 (let ((i 0))
             (loop while (< i (length w)) do (incf i (ferment i)))))))
    w))

(defun dictionary-word (length word-id)
  (unless (<= 4 length 24) (corrupt "invalid dictionary reference"))
  (let* ((nbits (svref *dictionary-bits* length))
         (index (logand word-id (1- (ash 1 nbits))))
         (transform-id (ash word-id (- nbits))))
    (when (>= transform-id 121) (corrupt "invalid dictionary transform"))
    (let* ((start (+ (svref *dictionary-offsets* length) (* index length)))
           (word (subseq *brotli-dictionary* start (+ start length)))
           (transform (svref *brotli-transforms* transform-id)))
      (concatenate 'octets (first transform)
                   (transform-word word (second transform))
                   (third transform)))))

(defun distance-step (d)
  (let* ((b (decoder-brotli d)) (blen (brotli-blen b))
         (copy (brotli-copy b)) (code 0) (distance 0))
    (declare (type fixnum copy code))
    (cond ((brotli-implicit b)
           (setf distance (ring-distance b 0)))
          ((zerop (svref blen 2))
           (block-switch-step d 2)
           (return-from distance-step))
          (t
           (let* ((type (svref (brotli-btype b) 2))
                  (context (if (> copy 4) 3 (- copy 2)))
                  (tree (svref (brotli-dist-trees b)
                               (svref (brotli-dist-map b) (+ (* 4 type) context))))
                  (s (decode-symbol d tree))
                  (ndirect (brotli-ndirect b)) (npostfix (brotli-npostfix b)))
             (declare (type fixnum s ndirect) (type (integer 0 3) npostfix))
             (setf code s
                   distance
                   (cond ((< s 16) (ring-distance b s))
                         ((< s (+ 16 ndirect)) (- s 15))
                         (t (let* ((x (- s ndirect 16))
                                   (nbits (1+ (ash x (- (1+ npostfix)))))
                                   (hcode (ash x (- npostfix)))
                                   (lcode (logand x (1- (ash 1 npostfix))))
                                   (offset (- (ash (+ 2 (logand hcode 1)) nbits) 4)))
                              (+ (ash (+ offset (read-long-bits d nbits)) npostfix)
                                 lcode ndirect 1)))))
             (decf (svref blen 2)))))
    (when (<= distance 0) (corrupt "invalid distance"))
    (let ((max-distance (min (brotli-max-backward b) (output-position d))))
      (if (> distance max-distance)
          (let ((word (dictionary-word copy (- distance max-distance 1))))
            (when (> (length word) (brotli-mlen b))
              (corrupt "the copy length exceeds the meta-block"))
            (loop for byte across word do (emit-byte d byte))
            (decf (brotli-mlen b) (length word)))
          (progn
            (when (> copy (brotli-mlen b))
              (corrupt "the copy length exceeds the meta-block"))
            (unless (zerop code)              ; code 0 and implicit distances keep the ring
              (let ((idx (brotli-dist-idx b)))
                (setf (svref (brotli-dist-rb b) (logand idx 3)) distance
                      (brotli-dist-idx b) (logand (1+ idx) 3))))
            (copy-back d distance copy)
            (decf (brotli-mlen b) copy))))
    (if (zerop (brotli-mlen b))
        (end-meta-block d)
        (setf (decoder-phase d) :command))))

(defun brotli-step (d)
  (ecase (decoder-phase d)
    (:literals (literal-step d))
    (:command (command-step d))
    (:distance (distance-step d))
    (:mb-header (meta-block-header-step d))
    (:mb-blocks (meta-block-blocks-step d))
    ((:mb-lit-map :mb-dist-map) (meta-block-map-step d))
    (:mb-trees (meta-block-trees-step d))
    (:uncompressed (copy-input-step d t))
    (:metadata (copy-input-step d nil))
    (:stream-header (stream-header-step d))))
