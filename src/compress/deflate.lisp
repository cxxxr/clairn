;;;; The decompressor's constructor, and compression: LZ77 (hash chains, one
;;;; step of lazy matching) with Huffman codes, written as deflate blocks
;;;; (raw, zlib or gzip) or as Brotli meta-blocks.

(defpackage :clairn/compress/deflate
  (:use :cl :clairn/util)
  (:import-from :clairn/compress/common
                #:decompress-error #:crc32-update #:crc32-value #:adler32-update
                #:%make-decoder #:decoder-done-p #:decoder-step #:decoder-phase #:decoder-brotli
                #:reverse-bits #:decompressor-feed)
  (:import-from :clairn/compress/inflate
                #:inflate-step #:fixed-lengths
                #:*code-length-order* #:*length-base* #:*length-extra*
                #:*distance-base* #:*distance-extra*)
  (:import-from :clairn/compress/brotli
                #:make-brotli #:brotli-step
                #:*code-length-code-order* #:*insert-base* #:*insert-extra* #:*copy-base*
                #:*copy-extra* #:*command-insert-start* #:*command-copy-start*)
  (:export #:make-decompressor #:decompressor-done-p #:decompress-octets
           #:make-compressor #:compressor-feed #:compress-octets))
(in-package :clairn/compress/deflate)

;;; ---- decompression

(defun make-decompressor (format)
  "A decompressor of FORMAT: :gzip, :zlib, :deflate (raw) or :brotli."
  (let ((d (%make-decoder :format format)))
    (ecase format
      (:gzip (setf (decoder-step d) #'inflate-step (decoder-phase d) :gzip-header))
      (:zlib (setf (decoder-step d) #'inflate-step (decoder-phase d) :zlib-header))
      (:deflate (setf (decoder-step d) #'inflate-step (decoder-phase d) :block))
      (:brotli (setf (decoder-step d) #'brotli-step (decoder-phase d) :stream-header
                     (decoder-brotli d) (make-brotli))))
    d))

(defun decompressor-done-p (d)
  (decoder-done-p d))

(defun decompress-octets (octets format &key lenient)
  "OCTETS decompressed.  Faulty data are an error (DECOMPRESS-ERROR), but when
LENIENT, data that end too soon or have bytes after their end are not: they
give the bytes they give."
  (multiple-value-bind (out failed message)
      (decompressor-feed (make-decompressor format) octets :last t)
    (when (and failed (not (and lenient (member failed '(:truncated :junk)))))
      (error 'decompress-error :kind failed :message message))
    out))

;;; ---- bit writer (least significant bit first)

(defstruct (bit-writer (:conc-name bw-))
  (out (make-octets 1024) :type octets)
  (len 0 :type fixnum)
  (bits 0 :type fixnum)                 ; fewer than 8 bits not written yet
  (nbits 0 :type fixnum))

(defun put-byte (w byte)
  (let ((out (bw-out w)) (len (bw-len w)))
    (when (= len (length out))
      (let ((new (make-octets (* 2 (length out)))))
        (replace new out)
        (setf out new (bw-out w) new)))
    (setf (aref out len) byte
          (bw-len w) (1+ len))))

(defun put-bits (w value n)
  "Write the N (at most 16) low bits of VALUE."
  (let ((bits (logior (bw-bits w) (ash value (bw-nbits w)))) (nbits (+ (bw-nbits w) n)))
    (loop while (>= nbits 8)
          do (put-byte w (logand bits 255))
             (setf bits (ash bits -8))
             (decf nbits 8))
    (setf (bw-bits w) bits (bw-nbits w) nbits)))

(defun put-long-bits (w value n)
  (loop while (> n 0)
        do (let ((k (min n 16)))
             (put-bits w (logand value (1- (ash 1 k))) k)
             (setf value (ash value (- k)))
             (decf n k))))

(defun flush-bits (w)
  "Write the bits up to the next byte boundary (zeros)."
  (when (> (bw-nbits w) 0)
    (put-bits w 0 (- 8 (bw-nbits w)))))

(defun bw-position (w)
  (+ (* 8 (bw-len w)) (bw-nbits w)))

(defun take-output (w)
  "The whole bytes written, which are then dropped from W."
  (prog1 (subseq (bw-out w) 0 (bw-len w))
    (setf (bw-len w) 0)))

(defmacro cheapest (w &rest writers)
  "Run the forms WRITERS one after another from the same place of W, and keep
the output of the one that writes the fewest bits."
  (let ((len (gensym)) (bits (gensym)) (nbits (gensym)) (best (gensym)) (best-i (gensym))
        (i (gensym)))
    `(let ((,len (bw-len ,w)) (,bits (bw-bits ,w)) (,nbits (bw-nbits ,w))
           (,best nil) (,best-i 0))
       (flet ((rewind ()
                (setf (bw-len ,w) ,len (bw-bits ,w) ,bits (bw-nbits ,w) ,nbits)))
         (let ((,i 0))
           (dolist (f (list ,@(mapcar (lambda (form) `(lambda () ,form)) writers)))
             (rewind)
             (funcall f)
             (when (or (null ,best) (< (bw-position ,w) ,best))
               (setf ,best (bw-position ,w) ,best-i ,i))
             (incf ,i)))
         (unless (= ,best-i ,(1- (length writers)))
           (rewind)
           (case ,best-i
             ,@(loop for form in (butlast writers) for k from 0 collect `(,k ,form))))))))

;;; ---- Huffman codes

(defun huffman-lengths (freqs limit)
  "Code lengths (at most LIMIT) for symbols of the frequencies FREQS: a
complete code of at least two symbols (symbols of no frequency are added
when fewer are used)."
  (let* ((n (length freqs))
         (used (loop for s below n when (> (aref freqs s) 0) collect s))
         (lengths (make-array n :initial-element 0)))
    (loop for s below n
          while (< (length used) 2)
          unless (member s used) do (push s used))
    (let* ((leaves (stable-sort (coerce used 'simple-vector) #'<
                                :key (lambda (s) (max 1 (aref freqs s)))))
           (m (length leaves))
           (weight (make-array (- (* 2 m) 1)))
           (parent (make-array (- (* 2 m) 1) :initial-element 0))
           (depth (make-array (- (* 2 m) 1) :initial-element 0))
           (count (make-array (1+ limit) :initial-element 0)))
      (dotimes (i m)
        (setf (svref weight i) (max 1 (aref freqs (svref leaves i)))))
      ;; two queues: the leaves in order of weight, and the new nodes, which
      ;; come in order of weight too
      (let ((leaf 0) (node m))
        (loop for k from m below (- (* 2 m) 1)
              do (flet ((smallest ()
                          (if (and (< leaf m)
                                   (or (>= node k) (<= (svref weight leaf) (svref weight node))))
                              (prog1 leaf (incf leaf))
                              (prog1 node (incf node)))))
                   (let ((a (smallest)) (b (smallest)))
                     (setf (svref weight k) (+ (svref weight a) (svref weight b))
                           (svref parent a) k (svref parent b) k)))))
      (loop for k from (- (* 2 m) 3) downto 0
            do (setf (svref depth k) (1+ (svref depth (svref parent k)))))
      (dotimes (i m)
        (incf (svref count (min limit (svref depth i)))))
      ;; make the lengths fit LIMIT and the code complete
      (let ((kraft 0) (target (ash 1 limit)))
        (loop for l from 1 to limit
              do (incf kraft (* (svref count l) (ash 1 (- limit l)))))
        (loop while (> kraft target)
              do (let ((l (loop for l from (1- limit) downto 1
                                when (> (svref count l) 0) return l)))
                   (decf (svref count l))
                   (incf (svref count (1+ l)))
                   (decf kraft (ash 1 (- limit l 1)))))
        (loop while (< kraft target)
              do (let ((l (loop for l from limit downto 2
                                when (and (> (svref count l) 0)
                                          (<= (ash 1 (- limit l)) (- target kraft)))
                                  return l)))
                   (decf (svref count l))
                   (incf (svref count (1- l)))
                   (incf kraft (ash 1 (- limit l))))))
      ;; the longest codes to the least frequent symbols
      (let ((i 0))
        (loop for l from limit downto 1
              do (dotimes (k (svref count l))
                   (setf (svref lengths (svref leaves i)) l)
                   (incf i)))))
    lengths))

(defun huffman-codes (lengths)
  "The canonical codes of LENGTHS, bit-reversed for writing."
  (let* ((n (length lengths)) (count (make-array 16 :initial-element 0))
         (next (make-array 16 :initial-element 0)) (codes (make-array n :initial-element 0)))
    (dotimes (s n)
      (incf (svref count (aref lengths s))))
    (setf (svref count 0) 0)
    (let ((code 0))
      (loop for l from 1 to 15
            do (setf code (ash (+ code (svref count (1- l))) 1)
                     (svref next l) code)))
    (dotimes (s n codes)
      (let ((l (aref lengths s)))
        (when (> l 0)
          (setf (svref codes s) (reverse-bits (svref next l) l))
          (incf (svref next l)))))))

;;; ---- LZ77

(defconstant +max-distance+ 32768)
(defconstant +max-match+ 258)
(defconstant +max-chain+ 128)

(defun hash3 (data p)
  (logand (logxor (ash (aref data p) 10) (ash (aref data (+ p 1)) 5) (aref data (+ p 2)))
          32767))

(defun lz77 (data window start end)
  "The tokens of DATA from START to END, with matches back to WINDOW: a byte
(below 256) or a match, LENGTH * 65536 + DISTANCE."
  (declare (type octets data) (type fixnum window start end))
  (let ((head (make-array 32768 :initial-element -1))
        (prev (make-array (max 1 (- end window)) :initial-element -1))
        (tokens '()))
    (labels ((insert (p)
               (when (< (+ p 2) end)
                 (let ((h (hash3 data p)))
                   (setf (svref prev (- p window)) (svref head h)
                         (svref head h) p))))
             (longest (p)
               (let ((max-length (min +max-match+ (- end p))) (best 2) (best-distance 0)
                     (chain 0))
                 (declare (type fixnum max-length best chain))
                 (when (< max-length 3)
                   (return-from longest (values 0 0)))
                 (let ((c (svref head (hash3 data p))))
                   (declare (type fixnum c))
                   (loop while (and (>= c 0) (<= (- p c) +max-distance+) (< chain +max-chain+))
                         do (when (= (aref data (+ c best)) (aref data (+ p best)))
                              (let ((l 0))
                                (declare (type fixnum l))
                                (loop while (and (< l max-length)
                                                 (= (aref data (+ c l)) (aref data (+ p l))))
                                      do (incf l))
                                (when (> l best)
                                  (setf best l best-distance (- p c))
                                  (when (>= l max-length) (return)))))
                            (setf c (svref prev (- c window)))
                            (incf chain)))
                 (if (> best-distance 0) (values best best-distance) (values 0 0)))))
      (loop for p from window below start do (insert p))
      (let ((p start))
        (loop while (< p end)
              do (multiple-value-bind (length distance) (longest p)
                   (insert p)
                   (cond ((and (>= length 3) (< length 32) (< (1+ p) end)
                               (> (longest (1+ p)) length))
                          (push (aref data p) tokens)
                          (incf p))
                         ((>= length 3)
                          (push (+ (* length 65536) distance) tokens)
                          (loop for q from (1+ p) below (+ p length) do (insert q))
                          (incf p length))
                         (t
                          (push (aref data p) tokens)
                          (incf p)))))))
    (coerce (nreverse tokens) 'simple-vector)))

(defun table-code (base value)
  "The largest index of BASE whose value is at most VALUE."
  (let ((i (1- (length base))))
    (loop while (> (svref base i) value) do (decf i))
    i))

;;; ---- deflate blocks

(defvar *fixed-lit-lengths* (fixed-lengths))
(defvar *fixed-lit-codes* (huffman-codes (fixed-lengths)))
(defvar *fixed-dist-lengths* (make-array 30 :initial-element 5))
(defvar *fixed-dist-codes* (huffman-codes (make-array 30 :initial-element 5)))

(defun write-tokens (w tokens lit-lengths lit-codes dist-lengths dist-codes)
  (loop for token across tokens
        do (if (< token 256)
               (put-bits w (svref lit-codes token) (aref lit-lengths token))
               (let* ((length (ash token -16)) (distance (logand token 65535))
                      (k (table-code *length-base* length))
                      (dk (table-code *distance-base* distance)))
                 (put-bits w (svref lit-codes (+ 257 k)) (aref lit-lengths (+ 257 k)))
                 (put-bits w (- length (svref *length-base* k)) (svref *length-extra* k))
                 (put-bits w (svref dist-codes dk) (aref dist-lengths dk))
                 (put-bits w (- distance (svref *distance-base* dk))
                           (svref *distance-extra* dk)))))
  (put-bits w (svref lit-codes 256) (aref lit-lengths 256)))

(defun length-runs (lengths)
  "The code length code's symbols for LENGTHS: (symbol . extra) of 0 to 15,
16 (repeat the previous 3 to 6 times), 17 (3 to 10 zeros), 18 (11 to 138)."
  (let ((runs '()) (n (length lengths)) (i 0))
    (loop while (< i n)
          do (let* ((v (aref lengths i))
                    (run (loop for j from i below n while (= (aref lengths j) v) count t)))
               (incf i run)
               (if (zerop v)
                   (loop while (> run 0)
                         do (cond ((>= run 11)
                                   (let ((k (min run 138))) (push (cons 18 (- k 11)) runs) (decf run k)))
                                  ((>= run 3) (push (cons 17 (- run 3)) runs) (setf run 0))
                                  (t (push (cons 0 nil) runs) (decf run))))
                   (progn
                     (push (cons v nil) runs)
                     (decf run)
                     (loop while (> run 0)
                           do (if (>= run 3)
                                  (let ((k (min run 6))) (push (cons 16 (- k 3)) runs) (decf run k))
                                  (progn (push (cons v nil) runs) (decf run))))))))
    (nreverse runs)))

(defun write-dynamic-block (w tokens final)
  (let ((lit-freq (make-array 286 :initial-element 0))
        (dist-freq (make-array 30 :initial-element 0)))
    (loop for token across tokens
          do (if (< token 256)
                 (incf (aref lit-freq token))
                 (progn
                   (incf (aref lit-freq (+ 257 (table-code *length-base* (ash token -16)))))
                   (incf (aref dist-freq (table-code *distance-base* (logand token 65535)))))))
    (setf (aref lit-freq 256) 1)
    (let* ((lit-lengths (huffman-lengths lit-freq 15))
           (dist-lengths (huffman-lengths dist-freq 15))
           (hlit (max 257 (1+ (position-if #'plusp lit-lengths :from-end t))))
           (hdist (max 1 (1+ (position-if #'plusp dist-lengths :from-end t))))
           (runs (length-runs (concatenate 'simple-vector (subseq lit-lengths 0 hlit)
                                           (subseq dist-lengths 0 hdist))))
           (cl-freq (make-array 19 :initial-element 0)))
      (dolist (r runs) (incf (aref cl-freq (car r))))
      (let* ((cl-lengths (huffman-lengths cl-freq 7))
             (cl-codes (huffman-codes cl-lengths))
             (hclen (max 4 (1+ (position-if (lambda (s) (plusp (aref cl-lengths s)))
                                            *code-length-order* :from-end t)))))
        (put-bits w (if final 1 0) 1)
        (put-bits w 2 2)
        (put-bits w (- hlit 257) 5)
        (put-bits w (- hdist 1) 5)
        (put-bits w (- hclen 4) 4)
        (dotimes (i hclen)
          (put-bits w (aref cl-lengths (svref *code-length-order* i)) 3))
        (dolist (r runs)
          (put-bits w (svref cl-codes (car r)) (aref cl-lengths (car r)))
          (case (car r)
            (16 (put-bits w (cdr r) 2))
            (17 (put-bits w (cdr r) 3))
            (18 (put-bits w (cdr r) 7))))
        (write-tokens w tokens lit-lengths (huffman-codes lit-lengths)
                      dist-lengths (huffman-codes dist-lengths))))))

(defun write-fixed-block (w tokens final)
  (put-bits w (if final 1 0) 1)
  (put-bits w 1 2)
  (write-tokens w tokens *fixed-lit-lengths* *fixed-lit-codes*
                *fixed-dist-lengths* *fixed-dist-codes*))

(defun write-stored-blocks (w data start end final)
  (loop for s = start then (+ s 65535)
        do (let ((e (min end (+ s 65535))))
             (put-bits w (if (and final (= e end)) 1 0) 1)
             (put-bits w 0 2)
             (flush-bits w)
             (let ((n (- e s)))
               (put-bits w n 16)
               (put-bits w (logxor n #xFFFF) 16))
             (loop for i from s below e do (put-byte w (aref data i)))
             (when (= e end) (return)))))

(defun write-deflate-chunk (w data window start end final)
  (let ((tokens (lz77 data window start end)))
    (cheapest w
              (write-stored-blocks w data start end final)
              (write-fixed-block w tokens final)
              (write-dynamic-block w tokens final))))

;;; ---- Brotli meta-blocks

(defun write-brotli-code (w freqs size)
  "Write a prefix code over SIZE symbols for FREQS. -> the lengths and codes."
  (let ((used (loop for s below size when (> (aref freqs s) 0) collect s)))
    (if (<= (length used) 4)
        ;; a simple prefix code
        (let* ((symbols (if used
                            (stable-sort used #'> :key (lambda (s) (aref freqs s)))
                            (list 0)))
               (n (length symbols))
               (lengths (make-array size :initial-element 0)))
          (put-bits w 1 2)
          (put-bits w (1- n) 2)
          (dolist (s symbols)
            (put-bits w s (integer-length (1- size))))
          (when (= n 4) (put-bits w 0 1))
          (when (> n 1)
            (map nil (lambda (s l) (setf (svref lengths s) l))
                 symbols (case n (2 '(1 1)) (3 '(1 2 2)) (t '(2 2 2 2)))))
          (values lengths (huffman-codes lengths)))
        (let* ((lengths (huffman-lengths freqs 15))
               (last (position-if #'plusp lengths :from-end t))
               (runs '()))
          ;; the code lengths: 0 to 15, and 17 for 3 to 10 zeros (never two
          ;; 17s in a row, which would mean a longer run)
          (let ((i 0) (after-17 nil))
            (loop while (<= i last)
                  do (let ((v (aref lengths i)))
                       (if (plusp v)
                           (progn (push (cons v nil) runs) (incf i) (setf after-17 nil))
                           (let ((run (loop for j from i to last
                                            while (zerop (aref lengths j)) count t)))
                             (if (and (>= run 3) (not after-17))
                                 (let ((k (min run 10)))
                                   (push (cons 17 (- k 3)) runs)
                                   (incf i k)
                                   (setf after-17 t))
                                 (progn (push (cons 0 nil) runs) (incf i)
                                        (setf after-17 nil))))))))
          (setf runs (nreverse runs))
          (let ((cl-freq (make-array 18 :initial-element 0)))
            (dolist (r runs) (incf (aref cl-freq (car r))))
            (let* ((cl-used (count-if #'plusp cl-freq))
                   (cl-lengths (if (= cl-used 1)
                                   (let ((v (make-array 18 :initial-element 0)))
                                     (setf (aref v (position-if #'plusp cl-freq)) 1)
                                     v)
                                   (huffman-lengths cl-freq 5)))
                   (cl-codes (huffman-codes cl-lengths))
                   (end (if (= cl-used 1)
                            18
                            (1+ (position-if (lambda (s) (plusp (aref cl-lengths s)))
                                             *code-length-code-order* :from-end t)))))
              (put-bits w 0 2)          ; HSKIP
              (dotimes (i end)
                (case (aref cl-lengths (svref *code-length-code-order* i))
                  (0 (put-bits w 0 2))
                  (1 (put-bits w 7 4))
                  (2 (put-bits w 3 3))
                  (3 (put-bits w 2 2))
                  (4 (put-bits w 1 2))
                  (t (put-bits w 15 4))))
              (dolist (r runs)
                (unless (= cl-used 1)
                  (put-bits w (svref cl-codes (car r)) (aref cl-lengths (car r))))
                (when (= (car r) 17) (put-bits w (cdr r) 3)))))
          (values lengths (huffman-codes lengths))))))

(defun brotli-commands (tokens)
  "The commands of TOKENS: (insert-start insert-length copy-length distance),
distance nil for the last, which only inserts."
  (let ((commands '()) (pos 0) (literals 0))
    (loop for token across tokens
          do (if (< token 256)
                 (incf literals)
                 (let ((length (ash token -16)))
                   (push (list (- pos literals) literals length (logand token 65535)) commands)
                   (incf pos length)
                   (setf literals 0)))
             (when (< token 256) (incf pos)))
    (when (> literals 0)
      (push (list (- pos literals) literals 2 nil) commands))
    (nreverse commands)))

(defun brotli-distance-code (distance)
  "-> the distance code (NPOSTFIX and NDIRECT 0), its extra bits and their number."
  (let* ((x (+ distance 3)) (nbits (- (integer-length x) 2))
         (top (ash x (- nbits))))
    (values (+ 16 (* 2 (1- nbits)) (- top 2))
            (- x (ash top nbits))
            nbits)))

(defun brotli-command-code (insert copy)
  (let* ((ic (table-code *insert-base* insert)) (cc (table-code *copy-base* copy))
         (range (loop for r from 2 below 11
                      when (and (= (svref *command-insert-start* r) (* 8 (floor ic 8)))
                                (= (svref *command-copy-start* r) (* 8 (floor cc 8))))
                        return r)))
    (values (+ (* 64 range) (* 8 (logand ic 7)) (logand cc 7)) ic cc)))

(defun write-meta-block-length (w n uncompressed)
  (put-bits w 0 1)                      ; ISLAST
  (let ((nibbles (cond ((<= n 65536) 4) ((<= n 1048576) 5) (t 6))))
    (put-bits w (- nibbles 4) 2)
    (put-long-bits w (1- n) (* 4 nibbles)))
  (put-bits w (if uncompressed 1 0) 1))

(defun write-brotli-compressed (w data start end tokens)
  (let ((commands (brotli-commands tokens))
        (lit-freq (make-array 256 :initial-element 0))
        (cmd-freq (make-array 704 :initial-element 0))
        (dist-freq (make-array 64 :initial-element 0)))
    (dolist (c commands)
      (destructuring-bind (from insert copy distance) c
        (loop for i from (+ start from) below (+ start from insert)
              do (incf (aref lit-freq (aref data i))))
        (incf (aref cmd-freq (brotli-command-code insert copy)))
        (when distance
          (incf (aref dist-freq (brotli-distance-code distance))))))
    (write-meta-block-length w (- end start) nil)
    (put-bits w 0 1) (put-bits w 0 1) (put-bits w 0 1) ; one block type each
    (put-bits w 0 2) (put-bits w 0 4)                   ; NPOSTFIX, NDIRECT
    (put-bits w 0 2)                                    ; the context mode
    (put-bits w 0 1) (put-bits w 0 1)                   ; one tree each
    (multiple-value-bind (lit-lengths lit-codes) (write-brotli-code w lit-freq 256)
      (multiple-value-bind (cmd-lengths cmd-codes) (write-brotli-code w cmd-freq 704)
        (multiple-value-bind (dist-lengths dist-codes) (write-brotli-code w dist-freq 64)
          (dolist (c commands)
            (destructuring-bind (from insert copy distance) c
              (multiple-value-bind (code ic cc) (brotli-command-code insert copy)
                (put-bits w (svref cmd-codes code) (svref cmd-lengths code))
                (put-long-bits w (- insert (svref *insert-base* ic)) (svref *insert-extra* ic))
                (put-long-bits w (- copy (svref *copy-base* cc)) (svref *copy-extra* cc))
                (loop for i from (+ start from) below (+ start from insert)
                      do (let ((b (aref data i)))
                           (put-bits w (svref lit-codes b) (svref lit-lengths b))))
                (when distance
                  (multiple-value-bind (dc extra nbits) (brotli-distance-code distance)
                    (put-bits w (svref dist-codes dc) (svref dist-lengths dc))
                    (put-long-bits w extra nbits)))))))))))

(defun write-brotli-uncompressed (w data start end)
  (write-meta-block-length w (- end start) t)
  (flush-bits w)
  (loop for i from start below end do (put-byte w (aref data i))))

(defun write-brotli-chunk (w data window start end)
  (let ((tokens (lz77 data window start end)))
    (cheapest w
              (write-brotli-uncompressed w data start end)
              (write-brotli-compressed w data start end tokens))))

;;; ---- the compressor

(defconstant +chunk+ 65536)

(defstruct (compressor (:constructor %make-compressor))
  (format :gzip)
  (writer (make-bit-writer))
  (data (make-octets 0) :type octets)   ; the history, then the bytes to compress
  (start 0 :type fixnum)                ; DATA from START not compressed yet
  (end 0 :type fixnum)
  (started nil)
  (finished nil)
  (crc-hi #xFFFF) (crc-lo #xFFFF) (adler-a 1) (adler-b 0) (size 0))

(defun make-compressor (format)
  "A compressor to FORMAT: :gzip, :zlib, :deflate (raw) or :brotli."
  (check-type format (member :gzip :zlib :deflate :brotli))
  (%make-compressor :format format))

(defun write-header (c)
  (let ((w (compressor-writer c)))
    (case (compressor-format c)
      (:gzip (dolist (b '(#x1F #x8B 8 0 0 0 0 0 0 3)) (put-byte w b)))
      (:zlib (put-byte w #x78) (put-byte w #x9C))
      (:brotli (put-bits w 0 1)))))     ; WBITS 16

(defun write-trailer (c)
  (let ((w (compressor-writer c)))
    (case (compressor-format c)
      (:brotli (put-bits w 3 2) (flush-bits w)) ; ISLAST, ISLASTEMPTY
      (:gzip
       (flush-bits w)
       (let ((crc (crc32-value (compressor-crc-hi c) (compressor-crc-lo c)))
             (size (ldb (byte 32 0) (compressor-size c))))
         (dotimes (i 4) (put-byte w (ldb (byte 8 (* 8 i)) crc)))
         (dotimes (i 4) (put-byte w (ldb (byte 8 (* 8 i)) size)))))
      (:zlib
       (flush-bits w)
       (let ((a (compressor-adler-a c)) (b (compressor-adler-b c)))
         (dolist (v (list (ash b -8) (logand b 255) (ash a -8) (logand a 255)))
           (put-byte w v))))
      (t (flush-bits w)))))

(defun compress-chunk (c end final)
  "Compress the data from START to END; FINAL: the data end with them."
  (let* ((data (compressor-data c)) (start (compressor-start c))
         (window (max 0 (- start +max-distance+))) (w (compressor-writer c)))
    (if (eq (compressor-format c) :brotli)
        (when (< start end)
          (write-brotli-chunk w data window start end))
        (write-deflate-chunk w data window start end final))
    (setf (compressor-start c) end)))

(defun compressor-feed (c octets &key (start 0) (end (length octets)) last)
  "Give C the next bytes (LAST: the data end with them). -> the compressed
bytes that come of them."
  (when (compressor-finished c)
    (error "the compressor is finished"))
  (unless (compressor-started c)
    (write-header c)
    (setf (compressor-started c) t))
  (multiple-value-bind (hi lo)
      (crc32-update (compressor-crc-hi c) (compressor-crc-lo c) octets start end)
    (setf (compressor-crc-hi c) hi (compressor-crc-lo c) lo))
  (multiple-value-bind (a b)
      (adler32-update (compressor-adler-a c) (compressor-adler-b c) octets start end)
    (setf (compressor-adler-a c) a (compressor-adler-b c) b))
  (incf (compressor-size c) (- end start))
  ;; keep the history and the bytes not compressed, then add OCTETS
  (let* ((data (compressor-data c))
         (keep (max 0 (- (compressor-start c) +max-distance+)))
         (old (- (compressor-end c) keep))
         (new (make-octets (+ old (- end start)))))
    (replace new data :start2 keep :end2 (compressor-end c))
    (replace new octets :start1 old :start2 start :end2 end)
    (setf (compressor-data c) new
          (compressor-start c) (- (compressor-start c) keep)
          (compressor-end c) (length new)))
  (loop while (>= (- (compressor-end c) (compressor-start c)) (if last (1+ +chunk+) +chunk+))
        do (compress-chunk c (+ (compressor-start c) +chunk+) nil))
  (when last
    (compress-chunk c (compressor-end c) t)
    (write-trailer c)
    (setf (compressor-finished c) t))
  (take-output (compressor-writer c)))

(defun compress-octets (octets format)
  "OCTETS compressed to FORMAT (:gzip, :zlib, :deflate or :brotli)."
  (compressor-feed (make-compressor format) octets :last t))
