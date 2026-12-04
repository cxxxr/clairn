;;;; SHA-1, SHA-256, SHA-384 and SHA-512 (FIPS 180-4); HMAC (RFC 2104),
;;;; PBKDF2 (RFC 8018) and HKDF (RFC 5869).  Words are integers kept below
;;;; 2^32 or 2^64 with LOGAND: on clysm (31-bit fixnums) they are boxed.

(defpackage :clairn/crypto/hash
  (:use :cl :clairn/util)
  (:import-from :clairn/platform)
  (:export #:random-octets #:octets-integer #:integer-octets #:concat-octets #:xor-octets
           #:digest #:hash-length #:hmac #:pbkdf2 #:hkdf))
(in-package :clairn/crypto/hash)

(defun random-octets (n)
  "N octets from the host's source of randomness."
  (clairn/platform:random-octets n))

(defun octets-integer (octets &key (start 0) (end (length octets)))
  "The big-endian unsigned integer of OCTETS."
  (let ((n 0))
    (loop for i from start below end
          do (setf n (logior (ash n 8) (aref octets i))))
    n))

(defun integer-octets (n length)
  "The LENGTH big-endian octets of the integer N (0 <= N < 256^LENGTH)."
  (let ((out (make-octets length)))
    (loop for i from (1- length) downto 0
          for shift from 0 by 8
          do (setf (aref out i) (ldb (byte 8 shift) n)))
    out))

(defun concat-octets (&rest vectors)
  (let ((out (make-octets (reduce #'+ vectors :key #'length))) (pos 0))
    (dolist (v vectors out)
      (replace out v :start1 pos)
      (incf pos (length v)))))

(defun xor-octets (a b)
  (let ((out (make-octets (length a))))
    (dotimes (i (length a) out)
      (setf (aref out i) (logxor (aref a i) (aref b i))))))

;;; ---- the hash functions

(defparameter +sha256-k+
  (coerce '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
            #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
            #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
            #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
            #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
            #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
            #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
            #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
          'simple-vector))

(defparameter +sha512-k+
  (coerce '(#x428a2f98d728ae22 #x7137449123ef65cd #xb5c0fbcfec4d3b2f #xe9b5dba58189dbbc
            #x3956c25bf348b538 #x59f111f1b605d019 #x923f82a4af194f9b #xab1c5ed5da6d8118
            #xd807aa98a3030242 #x12835b0145706fbe #x243185be4ee4b28c #x550c7dc3d5ffb4e2
            #x72be5d74f27b896f #x80deb1fe3b1696b1 #x9bdc06a725c71235 #xc19bf174cf692694
            #xe49b69c19ef14ad2 #xefbe4786384f25e3 #x0fc19dc68b8cd5b5 #x240ca1cc77ac9c65
            #x2de92c6f592b0275 #x4a7484aa6ea6e483 #x5cb0a9dcbd41fbd4 #x76f988da831153b5
            #x983e5152ee66dfab #xa831c66d2db43210 #xb00327c898fb213f #xbf597fc7beef0ee4
            #xc6e00bf33da88fc2 #xd5a79147930aa725 #x06ca6351e003826f #x142929670a0e6e70
            #x27b70a8546d22ffc #x2e1b21385c26c926 #x4d2c6dfc5ac42aed #x53380d139d95b3df
            #x650a73548baf63de #x766a0abb3c77b2a8 #x81c2c92e47edaee6 #x92722c851482353b
            #xa2bfe8a14cf10364 #xa81a664bbc423001 #xc24b8b70d0f89791 #xc76c51a30654be30
            #xd192e819d6ef5218 #xd69906245565a910 #xf40e35855771202a #x106aa07032bbd1b8
            #x19a4c116b8d2d0c8 #x1e376c085141ab53 #x2748774cdf8eeb99 #x34b0bcb5e19b48a8
            #x391c0cb3c5c95a63 #x4ed8aa4ae3418acb #x5b9cca4f7763e373 #x682e6ff3d6b2b8a3
            #x748f82ee5defb2fc #x78a5636f43172f60 #x84c87814a1f0ab72 #x8cc702081a6439ec
            #x90befffa23631e28 #xa4506cebde82bde9 #xbef9a3f7b2c67915 #xc67178f2e372532b
            #xca273eceea26619c #xd186b8c721c0c207 #xeada7dd6cde0eb1e #xf57d4f7fee6ed178
            #x06f067aa72176fba #x0a637dc5a2c898a6 #x113f9804bef90dae #x1b710b35131c471b
            #x28db77f523047d84 #x32caab7b40c72493 #x3c9ebe0a15c9bebc #x431d67c49c100d4c
            #x4cc5d4becb3e42b6 #x597f299cfc657e2a #x5fcb6fab3ad6faec #x6c44198c4a475817)
          'simple-vector))

(defmacro add32 (&rest xs) `(logand #xFFFFFFFF (+ ,@xs)))
(defmacro add64 (&rest xs) `(logand #xFFFFFFFFFFFFFFFF (+ ,@xs)))

(declaim (inline rotr32 rotl32 rotr64))
(defun rotr32 (x n)
  (declare (type (unsigned-byte 32) x) (type (integer 1 31) n))
  (logior (ash x (- n)) (logand #xFFFFFFFF (ash x (- 32 n)))))
(defun rotl32 (x n) (rotr32 x (- 32 n)))
(defun rotr64 (x n)
  (declare (type (unsigned-byte 64) x) (type (integer 1 63) n))
  (logior (ash x (- n)) (logand #xFFFFFFFFFFFFFFFF (ash x (- 64 n)))))

(defun hash-length (name)
  "The length in octets of the digest of the hash NAME (\"SHA-256\"...), or NIL."
  (cond ((string= name "SHA-1") 20)
        ((string= name "SHA-256") 32)
        ((string= name "SHA-384") 48)
        ((string= name "SHA-512") 64)
        (t nil)))

(defun hash-block-size (name)
  (if (or (string= name "SHA-384") (string= name "SHA-512")) 128 64))

(defun md-pad (data block word)
  "DATA padded for a Merkle-Damgard hash with BLOCK-octet blocks and a
length of WORD*2 octets."
  (let* ((n (length data))
         (lsize (* 2 word))
         (total (* block (ceiling (+ n 1 lsize) block)))
         (m (make-octets total)))
    (replace m data)
    (setf (aref m n) #x80)
    (let ((bits (* 8 n)))
      (loop for i from (1- total) downto (- total lsize)
            for shift from 0 by 8
            do (setf (aref m i) (ldb (byte 8 shift) bits))))
    m))

(defun read-word (m pos size)
  (let ((w 0))
    (dotimes (i size w)
      (setf w (logior (ash w 8) (aref m (+ pos i)))))))

(defun words-octets (words size count)
  (let ((out (make-octets (* size count))))
    (dotimes (i count out)
      (let ((w (aref words i)))
        (dotimes (j size)
          (setf (aref out (+ (* i size) j)) (ldb (byte 8 (* 8 (- size 1 j))) w)))))))

(defun sha1 (data)
  (let ((m (md-pad data 64 4))
        (h (vector #x67452301 #xefcdab89 #x98badcfe #x10325476 #xc3d2e1f0))
        (w (make-array 80)))
    (loop for off from 0 below (length m) by 64
          do (dotimes (i 16) (setf (svref w i) (read-word m (+ off (* 4 i)) 4)))
             (loop for i from 16 below 80
                   do (setf (svref w i)
                            (rotl32 (logxor (svref w (- i 3)) (svref w (- i 8))
                                            (svref w (- i 14)) (svref w (- i 16)))
                                    1)))
             (let ((a (svref h 0)) (b (svref h 1)) (c (svref h 2)) (d (svref h 3)) (e (svref h 4)))
               (dotimes (i 80)
                 (let* ((f (cond ((< i 20) (logior (logand b c) (logand (logxor b #xFFFFFFFF) d)))
                                 ((< i 40) (logxor b c d))
                                 ((< i 60) (logior (logand b c) (logand b d) (logand c d)))
                                 (t (logxor b c d))))
                        (k (cond ((< i 20) #x5a827999) ((< i 40) #x6ed9eba1)
                                 ((< i 60) #x8f1bbcdc) (t #xca62c1d6)))
                        (temp (add32 (rotl32 a 5) f e k (svref w i))))
                   (setf e d d c c (rotl32 b 30) b a a temp)))
               (setf (svref h 0) (add32 (svref h 0) a) (svref h 1) (add32 (svref h 1) b)
                     (svref h 2) (add32 (svref h 2) c) (svref h 3) (add32 (svref h 3) d)
                     (svref h 4) (add32 (svref h 4) e))))
    (words-octets h 4 5)))

(defun sha256 (data)
  (let ((m (md-pad data 64 4))
        (h (vector #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
                   #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
        (w (make-array 64)))
    (loop for off from 0 below (length m) by 64
          do (dotimes (i 16) (setf (svref w i) (read-word m (+ off (* 4 i)) 4)))
             (loop for i from 16 below 64
                   do (let ((x (svref w (- i 15))) (y (svref w (- i 2))))
                        (setf (svref w i)
                              (add32 (svref w (- i 16))
                                   (logxor (rotr32 x 7) (rotr32 x 18) (ash x -3))
                                   (svref w (- i 7))
                                   (logxor (rotr32 y 17) (rotr32 y 19) (ash y -10))))))
             (let ((a (svref h 0)) (b (svref h 1)) (c (svref h 2)) (d (svref h 3))
                   (e (svref h 4)) (f (svref h 5)) (g (svref h 6)) (hh (svref h 7)))
               (dotimes (i 64)
                 (let ((t1 (add32 hh (logxor (rotr32 e 6) (rotr32 e 11) (rotr32 e 25))
                                 (logxor (logand e f) (logand (logxor e #xFFFFFFFF) g))
                                 (svref +sha256-k+ i) (svref w i)))
                        (t2 (add32 (logxor (rotr32 a 2) (rotr32 a 13) (rotr32 a 22))
                                 (logxor (logand a b) (logand a c) (logand b c)))))
                   (setf hh g g f f e e (add32 d t1) d c c b b a a (add32 t1 t2))))
               (let ((v (vector a b c d e f g hh)))
                 (dotimes (i 8)
                   (setf (svref h i) (add32 (svref h i) (svref v i)))))))
    (words-octets h 4 8)))

(defun sha512 (data &optional sha384)
  (let ((m (md-pad data 128 8))
        (h (if sha384
               (vector #xcbbb9d5dc1059ed8 #x629a292a367cd507 #x9159015a3070dd17 #x152fecd8f70e5939
                       #x67332667ffc00b31 #x8eb44a8768581511 #xdb0c2e0d64f98fa7 #x47b5481dbefa4fa4)
               (vector #x6a09e667f3bcc908 #xbb67ae8584caa73b #x3c6ef372fe94f82b #xa54ff53a5f1d36f1
                       #x510e527fade682d1 #x9b05688c2b3e6c1f #x1f83d9abfb41bd6b #x5be0cd19137e2179)))
        (w (make-array 80)))
    (loop for off from 0 below (length m) by 128
          do (dotimes (i 16) (setf (svref w i) (read-word m (+ off (* 8 i)) 8)))
             (loop for i from 16 below 80
                   do (let ((x (svref w (- i 15))) (y (svref w (- i 2))))
                        (setf (svref w i)
                              (add64 (svref w (- i 16))
                                   (logxor (rotr64 x 1) (rotr64 x 8) (ash x -7))
                                   (svref w (- i 7))
                                   (logxor (rotr64 y 19) (rotr64 y 61) (ash y -6))))))
             (let ((a (svref h 0)) (b (svref h 1)) (c (svref h 2)) (d (svref h 3))
                   (e (svref h 4)) (f (svref h 5)) (g (svref h 6)) (hh (svref h 7)))
               (dotimes (i 80)
                 (let ((t1 (add64 hh (logxor (rotr64 e 14) (rotr64 e 18) (rotr64 e 41))
                                 (logxor (logand e f) (logand (logxor e #xFFFFFFFFFFFFFFFF) g))
                                 (svref +sha512-k+ i) (svref w i)))
                        (t2 (add64 (logxor (rotr64 a 28) (rotr64 a 34) (rotr64 a 39))
                                 (logxor (logand a b) (logand a c) (logand b c)))))
                   (setf hh g g f f e e (add64 d t1) d c c b b a a (add64 t1 t2))))
               (let ((v (vector a b c d e f g hh)))
                 (dotimes (i 8)
                   (setf (svref h i) (add64 (svref h i) (svref v i)))))))
    (words-octets h 8 (if sha384 6 8))))

(defun digest (name data)
  "The digest of the octets DATA with the hash NAME (\"SHA-1\", \"SHA-256\",
\"SHA-384\" or \"SHA-512\")."
  (cond ((string= name "SHA-1") (sha1 data))
        ((string= name "SHA-256") (sha256 data))
        ((string= name "SHA-384") (sha512 data t))
        ((string= name "SHA-512") (sha512 data))
        (t (error "unknown hash ~A" name))))

;;; ---- HMAC, PBKDF2, HKDF

(defun hmac (hash key data)
  (let* ((block (hash-block-size hash))
         (key (if (> (length key) block) (digest hash key) key))
         (k (make-octets block)))
    (replace k key)
    (let ((ipad (map 'octets (lambda (b) (logxor b #x36)) k))
          (opad (map 'octets (lambda (b) (logxor b #x5c)) k)))
      (digest hash (concat-octets opad (digest hash (concat-octets ipad data)))))))

(defun pbkdf2 (hash password salt iterations length)
  "LENGTH octets derived from PASSWORD and SALT."
  (let ((hlen (hash-length hash))
         (out (make-octets length)))
    (loop for i from 1
          for pos from 0 below length by hlen
          do (let* ((u (hmac hash password (concat-octets salt (integer-octets i 4))))
                    (acc (copy-seq u)))
               (loop repeat (1- iterations)
                     do (setf u (hmac hash password u))
                        (dotimes (j hlen) (setf (aref acc j) (logxor (aref acc j) (aref u j)))))
               (replace out acc :start1 pos)))
    out))

(defun hkdf (hash ikm salt info length)
  "LENGTH octets derived from IKM with SALT and INFO."
  (let* ((hlen (hash-length hash))
         (prk (hmac hash (if (zerop (length salt)) (make-octets hlen) salt) ikm))
         (out (make-octets length))
         (prev (make-octets 0)))
    (loop for i from 1
          for pos from 0 below length by hlen
          do (setf prev (hmac hash prk (concat-octets prev info (integer-octets i 1))))
             (replace out prev :start1 pos))
    out))
