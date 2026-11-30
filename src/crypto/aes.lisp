;;;; AES (FIPS 197) and its modes: CBC with PKCS #7 padding, CTR as Web
;;;; Crypto counts (the low LENGTH bits of the block), GCM (NIST SP 800-38D)
;;;; and key wrap (RFC 3394).

(defpackage :clairn/crypto/aes
  (:use :cl :clairn.util)
  (:import-from :clairn/crypto/hash #:octets-integer #:integer-octets #:concat-octets #:xor-octets)
  (:export #:aes-supported-key-p #:aes-cbc-encrypt #:aes-cbc-decrypt #:aes-ctr #:aes-gcm-encrypt
           #:aes-gcm-decrypt #:aes-kw-wrap #:aes-kw-unwrap))
(in-package :clairn/crypto/aes)

(defun gf8-mul (a b)
  "A times B in GF(2^8) with the polynomial of AES."
  (let ((p 0))
    (loop repeat 8
          do (when (logbitp 0 b) (setf p (logxor p a)))
             (setf a (if (logbitp 7 a) (logxor (logand (ash a 1) #xff) #x1b) (ash a 1))
                   b (ash b -1)))
    p))

(defun make-sbox ()
  (let ((sbox (make-octets 256)))
    (dotimes (x 256 sbox)
      (let* ((inv (if (zerop x) 0 (loop for y from 1 below 256 when (= 1 (gf8-mul x y)) return y)))
             (s inv))
        (dotimes (i 4)
          (setf inv (logand #xff (logior (ash inv 1) (ash inv -7))))
          (setf s (logxor s inv)))
        (setf (aref sbox x) (logxor s #x63))))))

(defparameter +sbox+ (make-sbox))

(defparameter +inv-sbox+
  (let ((inv (make-octets 256)))
    (dotimes (i 256 inv) (setf (aref inv (aref +sbox+ i)) i))))

(defun mul-table (k)
  (let ((table (make-octets 256)))
    (dotimes (i 256 table) (setf (aref table i) (gf8-mul i k)))))

(defparameter +mul2+ (mul-table 2))
(defparameter +mul3+ (mul-table 3))
(defparameter +mul9+ (mul-table 9))
(defparameter +mul11+ (mul-table 11))
(defparameter +mul13+ (mul-table 13))
(defparameter +mul14+ (mul-table 14))

(defun aes-supported-key-p (key)
  (member (length key) '(16 24 32)))

(defun aes-expand-key (key)
  "The round keys of KEY (16, 24 or 32 octets): 16 * (rounds + 1) octets."
  (let* ((nk (floor (length key) 4))
         (rounds (+ nk 6))
         (total (* 4 (1+ rounds)))
         (w (make-octets (* 4 total)))
         (rcon 1))
    (replace w key)
    (loop for i from nk below total
          do (let ((temp (subseq w (* 4 (1- i)) (* 4 i))))
               (cond ((zerop (mod i nk))
                      (setf temp (vector (logxor (aref +sbox+ (aref temp 1)) rcon)
                                         (aref +sbox+ (aref temp 2))
                                         (aref +sbox+ (aref temp 3))
                                         (aref +sbox+ (aref temp 0))))
                      (setf rcon (gf8-mul rcon 2)))
                     ((and (> nk 6) (= (mod i nk) 4))
                      (setf temp (map 'vector (lambda (b) (aref +sbox+ b)) temp))))
               (dotimes (j 4)
                 (setf (aref w (+ (* 4 i) j))
                       (logxor (aref w (+ (* 4 (- i nk)) j)) (aref temp j))))))
    w))

(defun add-round-key (state w round)
  (dotimes (i 16)
    (setf (aref state i) (logxor (aref state i) (aref w (+ (* 16 round) i))))))

(defun aes-encrypt-block (w input &optional (start 0))
  "The encryption of the 16 octets of INPUT at START with the round keys W."
  (let ((state (make-octets 16))
        (tmp (make-octets 16))
        (rounds (1- (floor (length w) 16))))
    (replace state input :start2 start :end2 (+ start 16))
    (add-round-key state w 0)
    (loop for round from 1 to rounds
          do ;; SubBytes and ShiftRows (the state is in columns: byte r + 4c)
             (dotimes (c 4)
               (dotimes (r 4)
                 (setf (aref tmp (+ r (* 4 c)))
                       (aref +sbox+ (aref state (+ r (* 4 (mod (+ c r) 4))))))))
             (if (< round rounds)
                 (dotimes (c 4)          ; MixColumns
                   (let ((a0 (aref tmp (* 4 c))) (a1 (aref tmp (+ 1 (* 4 c))))
                         (a2 (aref tmp (+ 2 (* 4 c)))) (a3 (aref tmp (+ 3 (* 4 c)))))
                     (setf (aref state (* 4 c))
                           (logxor (aref +mul2+ a0) (aref +mul3+ a1) a2 a3)
                           (aref state (+ 1 (* 4 c)))
                           (logxor a0 (aref +mul2+ a1) (aref +mul3+ a2) a3)
                           (aref state (+ 2 (* 4 c)))
                           (logxor a0 a1 (aref +mul2+ a2) (aref +mul3+ a3))
                           (aref state (+ 3 (* 4 c)))
                           (logxor (aref +mul3+ a0) a1 a2 (aref +mul2+ a3)))))
                 (replace state tmp))
             (add-round-key state w round))
    state))

(defun aes-decrypt-block (w input &optional (start 0))
  (let ((state (make-octets 16))
        (tmp (make-octets 16))
        (rounds (1- (floor (length w) 16))))
    (replace state input :start2 start :end2 (+ start 16))
    (add-round-key state w rounds)
    (loop for round from (1- rounds) downto 0
          do ;; InvShiftRows and InvSubBytes
             (dotimes (c 4)
               (dotimes (r 4)
                 (setf (aref tmp (+ r (* 4 (mod (+ c r) 4))))
                       (aref +inv-sbox+ (aref state (+ r (* 4 c)))))))
             (replace state tmp)
             (add-round-key state w round)
             (when (plusp round)
               (dotimes (c 4)            ; InvMixColumns
                 (let ((a0 (aref state (* 4 c))) (a1 (aref state (+ 1 (* 4 c))))
                       (a2 (aref state (+ 2 (* 4 c)))) (a3 (aref state (+ 3 (* 4 c)))))
                   (setf (aref state (* 4 c))
                         (logxor (aref +mul14+ a0) (aref +mul11+ a1) (aref +mul13+ a2) (aref +mul9+ a3))
                         (aref state (+ 1 (* 4 c)))
                         (logxor (aref +mul9+ a0) (aref +mul14+ a1) (aref +mul11+ a2) (aref +mul13+ a3))
                         (aref state (+ 2 (* 4 c)))
                         (logxor (aref +mul13+ a0) (aref +mul9+ a1) (aref +mul14+ a2) (aref +mul11+ a3))
                         (aref state (+ 3 (* 4 c)))
                         (logxor (aref +mul11+ a0) (aref +mul13+ a1) (aref +mul9+ a2) (aref +mul14+ a3)))))))
    state))

;;; ---- CBC

(defun aes-cbc-encrypt (key iv data)
  (let* ((w (aes-expand-key key))
         (pad (- 16 (mod (length data) 16)))
         (n (+ (length data) pad))
         (out (make-octets n))
         (prev iv))
    (replace out data)
    (fill out pad :start (length data))
    (loop for pos from 0 below n by 16
          do (let ((block (subseq out pos (+ pos 16))))
               (dotimes (i 16) (setf (aref block i) (logxor (aref block i) (aref prev i))))
               (setf prev (aes-encrypt-block w block))
               (replace out prev :start1 pos)))
    out))

(defun aes-cbc-decrypt (key iv data)
  "The plaintext, or NIL when DATA or its padding is not valid."
  (let ((n (length data)))
    (when (or (zerop n) (plusp (mod n 16)))
      (return-from aes-cbc-decrypt nil))
    (let ((w (aes-expand-key key))
          (out (make-octets n))
          (prev iv))
      (loop for pos from 0 below n by 16
            do (let ((block (aes-decrypt-block w data pos)))
                 (dotimes (i 16)
                   (setf (aref out (+ pos i)) (logxor (aref block i) (aref prev i))))
                 (setf prev (subseq data pos (+ pos 16)))))
      (let ((pad (aref out (1- n))))
        (and (<= 1 pad 16)
             (loop for i from (- n pad) below n always (= (aref out i) pad))
             (subseq out 0 (- n pad)))))))

;;; ---- CTR

(defun aes-ctr (key counter length data)
  "DATA encrypted (or decrypted) with the 16-octet COUNTER block whose low
LENGTH bits count."
  (let* ((w (aes-expand-key key))
         (c (octets-integer counter))
         (modulus (ash 1 length))
         (low (mod c modulus))
         (high (- c low))
         (n (length data))
         (out (make-octets n)))
    (loop for pos from 0 below n by 16
          for i from 0
          do (let ((stream (aes-encrypt-block
                            w (integer-octets (+ high (mod (+ low i) modulus)) 16))))
               (loop for j from pos below (min n (+ pos 16))
                     do (setf (aref out j) (logxor (aref data j) (aref stream (- j pos)))))))
    out))

;;; ---- GCM

(defun gf128-table (h)
  "The products of H by the 256 polynomials of degree < 8 placed at the top
(i * x^0..7, bit-reflected as GCM orders them): a 256-entry vector."
  ;; entry i (an octet, MSB first) is H * (i as the first octet of a block)
  (let ((table (make-array 256 :initial-element 0))
        (v h))
    ;; powers: the bit 7 of the octet (the first bit) multiplies by x^0
    (let ((powers (make-array 8)))
      (dotimes (k 8)
        (setf (svref powers (- 7 k)) v)
        (setf v (if (logbitp 0 v)
                    (logxor (ash v -1) (ash #xe1 120))
                    (ash v -1))))
      (dotimes (i 256 table)
        (let ((acc 0))
          (dotimes (bit 8)
            (when (logbitp bit i) (setf acc (logxor acc (svref powers bit)))))
          (setf (svref table i) acc))))))

(defparameter +gcm-reduce+
  ;; the reduction of the 8 bits shifted out at the right: entry b is the
  ;; value to xor at the top when the low octet b leaves
  (let ((table (make-array 256)))
    (dotimes (b 256 table)
      (let ((v b))
        ;; shifting right by 8 one bit at a time: each 1 bit leaving xors R
        (let ((acc 0) (x v))
          (dotimes (k 8)
            (when (logbitp 0 x)
              (setf acc (logxor acc (ash #xe1 (- 120 (- 7 k))))))
            (setf x (ash x -1)))
          (setf (svref table b) acc))))))

(defun gf128-mul-table (table x)
  "X times H, where TABLE is (gf128-table H)."
  ;; Horner's rule over the 16 octets of X, last first: Z = (Z * x^8) + byte*H
  (let ((z 0))
    (loop for i from 0 below 16
          do (let ((b (ldb (byte 8 (* 8 i)) x)))  ; octet 15 - i of the block
               ;; multiply z by x^8: shift right by 8 with reduction
               (setf z (logxor (ash z -8) (svref +gcm-reduce+ (logand z #xff))))
               (setf z (logxor z (svref table b)))))
    z))

(defun ghash (table data)
  "GHASH of DATA (a multiple of 16 octets) under the table of H."
  (let ((y 0))
    (loop for pos from 0 below (length data) by 16
          do (setf y (gf128-mul-table table
                                      (logxor y (octets-integer data :start pos :end (+ pos 16))))))
    y))

(defun pad16 (data)
  (let ((rem (mod (length data) 16)))
    (if (zerop rem) data (concat-octets data (make-octets (- 16 rem))))))

(defun gcm-setup (w iv)
  (let* ((h (octets-integer (aes-encrypt-block w (make-octets 16))))
         (table (gf128-table h))
         (j0 (if (= (length iv) 12)
                 (concat-octets iv (vector 0 0 0 1))
                 (integer-octets (ghash table (concat-octets (pad16 iv) (make-octets 8)
                                                             (integer-octets (* 8 (length iv)) 8)))
                                 16))))
    (values table j0)))

(defun gcm-ctr (w j0 data)
  (let* ((c (octets-integer j0))
         (high (- c (mod c (ash 1 32))))
         (low (mod c (ash 1 32)))
         (n (length data))
         (out (make-octets n)))
    (loop for pos from 0 below n by 16
          for i from 1
          do (let ((stream (aes-encrypt-block
                            w (integer-octets (+ high (mod (+ low i) (ash 1 32))) 16))))
               (loop for j from pos below (min n (+ pos 16))
                     do (setf (aref out j) (logxor (aref data j) (aref stream (- j pos)))))))
    out))

(defun gcm-tag (w table j0 aad ciphertext tag-length)
  (let* ((s (ghash table (concat-octets (pad16 aad) (pad16 ciphertext)
                                        (integer-octets (* 8 (length aad)) 8)
                                        (integer-octets (* 8 (length ciphertext)) 8))))
         (full (xor-octets (aes-encrypt-block w j0) (integer-octets s 16))))
    (subseq full 0 tag-length)))

(defun aes-gcm-encrypt (key iv aad data tag-length)
  "The ciphertext of DATA followed by its tag of TAG-LENGTH octets."
  (let ((w (aes-expand-key key)))
    (multiple-value-bind (table j0) (gcm-setup w iv)
      (let ((c (gcm-ctr w j0 data)))
        (concat-octets c (gcm-tag w table j0 aad c tag-length))))))

(defun aes-gcm-decrypt (key iv aad data tag-length)
  "The plaintext of DATA (the ciphertext and its tag), or NIL when the tag
does not match."
  (when (< (length data) tag-length)
    (return-from aes-gcm-decrypt nil))
  (let ((w (aes-expand-key key))
         (c (subseq data 0 (- (length data) tag-length)))
         (tag (subseq data (- (length data) tag-length))))
    (multiple-value-bind (table j0) (gcm-setup w iv)
      (and (equalp tag (gcm-tag w table j0 aad c tag-length))
           (gcm-ctr w j0 c)))))

;;; ---- key wrap (RFC 3394)

(defparameter +kw-iv+ #xA6A6A6A6A6A6A6A6)

(defun aes-kw-wrap (key data)
  "DATA (a multiple of 8 octets, at least 16) wrapped with KEY."
  (let* ((w (aes-expand-key key))
         (n (floor (length data) 8))
         (a +kw-iv+)
         (r (make-array n)))
    (dotimes (i n) (setf (svref r i) (subseq data (* 8 i) (* 8 (1+ i)))))
    (dotimes (j 6)
      (dotimes (i n)
        (let ((b (aes-encrypt-block w (concat-octets (integer-octets a 8) (svref r i)))))
          (setf a (logxor (octets-integer b :end 8) (+ (* n j) i 1))
                (svref r i) (subseq b 8)))))
    (apply #'concat-octets (integer-octets a 8) (coerce r 'list))))

(defun aes-kw-unwrap (key data)
  "The key that DATA wraps, or NIL when its check fails."
  (let ((n (1- (floor (length data) 8))))
    (when (or (< n 2) (plusp (mod (length data) 8)))
      (return-from aes-kw-unwrap nil))
    (let ((w (aes-expand-key key))
          (a (octets-integer data :end 8))
          (r (make-array n)))
      (dotimes (i n) (setf (svref r i) (subseq data (* 8 (1+ i)) (* 8 (+ i 2)))))
      (loop for j from 5 downto 0
            do (loop for i from (1- n) downto 0
                     do (let ((b (aes-decrypt-block
                                  w (concat-octets (integer-octets (logxor a (+ (* n j) i 1)) 8)
                                                   (svref r i)))))
                          (setf a (octets-integer b :end 8)
                                (svref r i) (subseq b 8)))))
      (and (= a +kw-iv+)
           (apply #'concat-octets (coerce r 'list))))))
