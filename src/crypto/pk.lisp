;;;; Public-key cryptography over integers: the NIST curves (ECDSA with the
;;;; deterministic nonces of RFC 6979, ECDH), Curve25519 (Ed25519 of RFC
;;;; 8032, X25519 of RFC 7748) and RSA (PKCS #1 v2.2: v1.5 and PSS
;;;; signatures, OAEP).

(defpackage :clairn/crypto/pk
  (:use :cl :clairn.util)
  (:import-from :clairn/crypto/hash
                #:random-octets #:octets-integer #:integer-octets #:concat-octets #:xor-octets
                #:digest #:hash-length #:hmac)
  (:export #:+curves+ #:curve-name #:curve-p #:curve-oid #:curve-size #:curve-n #:curve-by-name
           #:ec-generate #:ec-public-key #:ec-valid-point-p #:ec-decompress
           #:ecdsa-sign #:ecdsa-verify #:ecdh
           #:ed25519-public-key #:ed25519-sign #:ed25519-verify #:x25519 #:integer-le
           #:rsa-generate #:rsa-complete #:rsa-pkcs1-sign #:rsa-pkcs1-verify #:rsa-pss-sign
           #:rsa-pss-verify #:rsa-oaep-encrypt #:rsa-oaep-decrypt))
(in-package :clairn/crypto/pk)

;;; ---- modular arithmetic

(defun mod-expt (base exponent modulus)
  (let ((result 1) (base (mod base modulus)))
    (loop for i from (1- (integer-length exponent)) downto 0
          do (setf result (mod (* result result) modulus))
             (when (logbitp i exponent)
               (setf result (mod (* result base) modulus))))
    (mod result modulus)))

(defun mod-inverse (a m)
  "The inverse of A modulo M, or NIL when there is none."
  (let ((r0 m) (r1 (mod a m)) (t0 0) (t1 1))
    (loop until (zerop r1)
          do (let ((q (floor r0 r1)))
               (psetf r0 r1 r1 (- r0 (* q r1)))
               (psetf t0 t1 t1 (- t0 (* q t1)))))
    (and (= r0 1) (mod t0 m))))

(defun random-integer-below (n)
  "A uniformly random integer in [1, N)."
  (let ((bytes (+ 8 (ceiling (integer-length n) 8))))
    (loop (let ((k (mod (octets-integer (random-octets bytes)) n)))
            (when (plusp k) (return k))))))

;;; ---- the NIST curves (y^2 = x^3 - 3x + b over GF(p))

(defstruct curve name p b gx gy n size oid)

(defparameter +curves+
  (list
   (make-curve :name "P-256" :size 32 :oid '(1 2 840 10045 3 1 7)
               :p #xffffffff00000001000000000000000000000000ffffffffffffffffffffffff
               :b #x5ac635d8aa3a93e7b3ebbd55769886bc651d06b0cc53b0f63bce3c3e27d2604b
               :gx #x6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296
               :gy #x4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5
               :n #xffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551)
   (make-curve :name "P-384" :size 48 :oid '(1 3 132 0 34)
               :p #xfffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffeffffffff0000000000000000ffffffff
               :b #xb3312fa7e23ee7e4988e056be3f82d19181d9c6efe8141120314088f5013875ac656398d8a2ed19d2a85c8edd3ec2aef
               :gx #xaa87ca22be8b05378eb1c71ef320ad746e1d3b628ba79b9859f741e082542a385502f25dbf55296c3a545e3872760ab7
               :gy #x3617de4a96262c6f5d9e98bf9292dc29f8f41dbd289a147ce9da3113b5f0b8c00a60b1ce1d7e819d7a431d7c90ea0e5f
               :n #xffffffffffffffffffffffffffffffffffffffffffffffffc7634d81f4372ddf581a0db248b0a77aecec196accc52973)
   (make-curve :name "P-521" :size 66 :oid '(1 3 132 0 35)
               :p (1- (ash 1 521))
               :b #x0051953eb9618e1c9a1f929a21a0b68540eea2da725b99b315f3b8b489918ef109e156193951ec7e937b1652c0bd3bb1bf073573df883d2c34f1ef451fd46b503f00
               :gx #x00c6858e06b70404e9cd9e3ecb662395b4429c648139053fb521f828af606b4d3dbaa14b5e77efe75928fe1dc127a2ffa8de3348b3c1856a429bf97e7e31c2e5bd66
               :gy #x011839296a789a3bc0045c8a5fb42c7d1bd998f54449579b446817afbd17273e662c97ee72995ef42640c550b9013fad0761353c7086a272c24088be94769fd16650
               :n #x01fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffa51868783bf2f966b7fcc0148f709a5d03bb5c9b8899c47aebb6fb71e91386409)))

(defun curve-by-name (name)
  (find name +curves+ :key #'curve-name :test #'string=))

;;; points in Jacobian coordinates (x y z): the affine point is (x/z^2, y/z^3);
;;; z = 0 is the point at infinity

(defun ec-double (curve pt)
  (destructuring-bind (x y z) pt
    (let ((p (curve-p curve)))
      (if (or (zerop z) (zerop y))
          (list 1 1 0)
          (let* ((delta (mod (* z z) p))
                 (gamma (mod (* y y) p))
                 (beta (mod (* x gamma) p))
                 (alpha (mod (* 3 (- x delta) (+ x delta)) p))
                 (x3 (mod (- (* alpha alpha) (* 8 beta)) p))
                 (z3 (mod (- (* (+ y z) (+ y z)) gamma delta) p))
                 (y3 (mod (- (* alpha (- (* 4 beta) x3)) (* 8 gamma gamma)) p)))
            (list x3 y3 z3))))))

(defun ec-add (curve p1 p2)
  (destructuring-bind (x1 y1 z1) p1
    (destructuring-bind (x2 y2 z2) p2
      (cond
        ((zerop z1) p2)
        ((zerop z2) p1)
        (t
         (let* ((p (curve-p curve))
                (z1z1 (mod (* z1 z1) p))
                (z2z2 (mod (* z2 z2) p))
                (u1 (mod (* x1 z2z2) p))
                (u2 (mod (* x2 z1z1) p))
                (s1 (mod (* y1 z2 z2z2) p))
                (s2 (mod (* y2 z1 z1z1) p)))
           (if (= u1 u2)
               (if (= s1 s2) (ec-double curve p1) (list 1 1 0))
               (let* ((h (mod (- u2 u1) p))
                      (r (mod (- s2 s1) p))
                      (hh (mod (* h h) p))
                      (hhh (mod (* h hh) p))
                      (v (mod (* u1 hh) p))
                      (x3 (mod (- (* r r) hhh (* 2 v)) p))
                      (y3 (mod (- (* r (- v x3)) (* s1 hhh)) p))
                      (z3 (mod (* h z1 z2) p)))
                 (list x3 y3 z3)))))))))

(defun ec-multiply (curve k pt)
  "K times the point PT (Jacobian)."
  (let ((result (list 1 1 0)))
    (loop for i from (1- (integer-length k)) downto 0
          do (setf result (ec-double curve result))
             (when (logbitp i k) (setf result (ec-add curve result pt))))
    result))

(defun ec-affine (curve pt)
  "The affine (x y) of PT, or NIL at infinity."
  (destructuring-bind (x y z) pt
    (unless (zerop z)
      (let* ((p (curve-p curve))
             (zi (mod-inverse z p))
             (zi2 (mod (* zi zi) p)))
        (list (mod (* x zi2) p) (mod (* y zi2 zi) p))))))

(defun ec-base (curve) (list (curve-gx curve) (curve-gy curve) 1))

(defun ec-valid-point-p (curve x y)
  (let ((p (curve-p curve)))
    (and (< -1 x p) (< -1 y p)
         (= (mod (* y y) p) (mod (+ (* x x x) (* -3 x) (curve-b curve)) p)))))

(defun ec-decompress (curve x odd)
  "The y of the point of CURVE with X whose y is odd when ODD, or NIL."
  (let* ((p (curve-p curve))
         (rhs (mod (+ (* x x x) (* -3 x) (curve-b curve)) p))
         (y (mod-expt rhs (floor (1+ p) 4) p)))   ; p = 3 (mod 4) for these curves
    (when (= (mod (* y y) p) rhs)
      (if (eq (oddp y) (and odd t)) y (mod (- y) p)))))

(defun ec-public-key (curve d)
  "The affine (x y) of the public key of the private scalar D."
  (ec-affine curve (ec-multiply curve d (ec-base curve))))

(defun ec-generate (curve)
  "A new key pair: the private scalar and the public (x y)."
  (let ((d (random-integer-below (curve-n curve))))
    (values d (ec-public-key curve d))))

(defun bits-to-integer (octets qlen)
  "The leftmost QLEN bits of OCTETS as an integer (bits2int of RFC 6979)."
  (let ((x (octets-integer octets))
        (blen (* 8 (length octets))))
    (if (> blen qlen) (ash x (- qlen blen)) x)))

(defun rfc6979-nonce (curve hash d h1)
  "The nonces for the private key D and the digest H1: a function giving the
next candidate each time it is called."
  (let* ((n (curve-n curve))
         (qlen (integer-length n))
         (rlen (ceiling qlen 8))
         (hlen (hash-length hash))
         (v (make-octets hlen 1))
         (k (make-octets hlen 0))
         (x (integer-octets d rlen))
         (h (integer-octets (mod (bits-to-integer h1 qlen) n) rlen)))
    (setf k (hmac hash k (concat-octets v (vector 0) x h))
          v (hmac hash k v)
          k (hmac hash k (concat-octets v (vector 1) x h))
          v (hmac hash k v))
    (let ((first t))
      (lambda ()
        (unless first
          (setf k (hmac hash k (concat-octets v (vector 0)))
                v (hmac hash k v)))
        (setf first nil)
        (loop
          (let ((tt (make-octets 0)))
            (loop while (< (length tt) rlen)
                  do (setf v (hmac hash k v)
                           tt (concat-octets tt v)))
            (let ((candidate (bits-to-integer tt qlen)))
              (when (< 0 candidate n) (return candidate))
              (setf k (hmac hash k (concat-octets v (vector 0)))
                    v (hmac hash k v)))))))))

(defun ecdsa-sign (curve hash d data)
  "The signature r || s of DATA with the private scalar D."
  (let* ((n (curve-n curve))
         (h1 (digest hash data))
         (e (bits-to-integer h1 (integer-length n)))
         (nonce (rfc6979-nonce curve hash d h1))
         (size (ceiling (integer-length n) 8)))
    (loop
      (let* ((k (funcall nonce))
             (r (mod (first (ec-affine curve (ec-multiply curve k (ec-base curve)))) n))
             (s (mod (* (mod-inverse k n) (+ e (* r d))) n)))
        (when (and (plusp r) (plusp s))
          (return (concat-octets (integer-octets r size) (integer-octets s size))))))))

(defun ecdsa-verify (curve hash x y signature data)
  (let* ((n (curve-n curve))
         (size (ceiling (integer-length n) 8)))
    (when (/= (length signature) (* 2 size))
      (return-from ecdsa-verify nil))
    (let ((r (octets-integer signature :end size))
          (s (octets-integer signature :start size))
          (e (bits-to-integer (digest hash data) (integer-length n))))
      (and (< 0 r n) (< 0 s n)
           (let* ((w (mod-inverse s n))
                  (pt (ec-affine curve
                                 (ec-add curve
                                         (ec-multiply curve (mod (* e w) n) (ec-base curve))
                                         (ec-multiply curve (mod (* r w) n) (list x y 1))))))
             (and pt (= (mod (first pt) n) r)))))))

(defun ecdh (curve d x y)
  "The shared secret (the x of D times the point), or NIL."
  (let ((pt (ec-affine curve (ec-multiply curve d (list x y 1)))))
    (and pt (integer-octets (first pt) (curve-size curve)))))

;;; ---- Curve25519

(defparameter +p25519+ (- (ash 1 255) 19))
(defparameter +l25519+ (+ (ash 1 252) 27742317777372353535851937790883648493))
(defparameter +d25519+ (mod (* -121665 (mod-inverse 121666 +p25519+)) +p25519+))
(defparameter +sqrt-m1+ (mod-expt 2 (floor (1- +p25519+) 4) +p25519+))

(defun le-integer (octets)
  (octets-integer (reverse octets)))

(defun integer-le (n length)
  (reverse (integer-octets n length)))

;;; points of edwards25519 in extended coordinates (x y z t)

(defun ed-add (p1 p2)
  (let ((p +p25519+))
    (destructuring-bind (x1 y1 z1 t1) p1
      (destructuring-bind (x2 y2 z2 t2) p2
        (let* ((a (mod (* (- y1 x1) (- y2 x2)) p))
               (b (mod (* (+ y1 x1) (+ y2 x2)) p))
               (c (mod (* 2 t1 t2 +d25519+) p))
               (d (mod (* 2 z1 z2) p))
               (e (- b a)) (f (- d c)) (g (+ d c)) (h (+ b a)))
          (list (mod (* e f) p) (mod (* g h) p) (mod (* f g) p) (mod (* e h) p)))))))

(defun ed-multiply (k pt)
  (let ((result (list 0 1 1 0)))
    (loop for i from (1- (integer-length k)) downto 0
          do (setf result (ed-add result result))
             (when (logbitp i k) (setf result (ed-add result pt))))
    result))

(defun ed-recover-x (y sign)
  (let* ((p +p25519+)
         (x2 (mod (* (- (* y y) 1) (mod-inverse (+ (* +d25519+ y y) 1) p)) p)))
    (if (zerop x2)
        (and (zerop sign) 0)
        (let ((x (mod-expt x2 (floor (+ p 3) 8) p)))
          (unless (= (mod (* x x) p) x2) (setf x (mod (* x +sqrt-m1+) p)))
          (and (= (mod (* x x) p) x2)
               (if (= (logand x 1) sign) x (- p x)))))))

(defparameter +ed-base+
  (let* ((p +p25519+)
         (y (mod (* 4 (mod-inverse 5 p)) p))
         (x (ed-recover-x y 0)))
    (list x y 1 (mod (* x y) p))))

(defun ed-encode (pt)
  (destructuring-bind (x y z tt) pt
    (declare (ignore tt))
    (let* ((p +p25519+)
           (zi (mod-inverse z p))
           (x (mod (* x zi) p))
           (y (mod (* y zi) p)))
      (integer-le (logior y (ash (logand x 1) 255)) 32))))

(defun ed-decode (octets)
  (when (= (length octets) 32)
    (let* ((n (le-integer octets))
           (y (ldb (byte 255 0) n))
           (sign (ldb (byte 1 255) n)))
      (when (< y +p25519+)
        (let ((x (ed-recover-x y sign)))
          (and x (list x y 1 (mod (* x y) +p25519+))))))))

(defun ed-secret (seed)
  "The scalar and the prefix of the 32-octet SEED."
  (let* ((h (digest "SHA-512" seed))
         (a (le-integer (subseq h 0 32))))
    (setf a (logior (logand a (- (ash 1 254) 8)) (ash 1 254)))
    (values a (subseq h 32))))

(defun ed25519-public-key (seed)
  (ed-encode (ed-multiply (ed-secret seed) +ed-base+)))

(defun ed25519-sign (seed data)
  (multiple-value-bind (a prefix) (ed-secret seed)
    (let* ((public (ed-encode (ed-multiply a +ed-base+)))
           (r (mod (le-integer (digest "SHA-512" (concat-octets prefix data))) +l25519+))
           (rr (ed-encode (ed-multiply r +ed-base+)))
           (k (mod (le-integer (digest "SHA-512" (concat-octets rr public data))) +l25519+))
           (s (mod (+ r (* k a)) +l25519+)))
      (concat-octets rr (integer-le s 32)))))

(defun ed25519-verify (public signature data)
  (when (= (length signature) 64)
    (let ((a (ed-decode public))
          (r (ed-decode (subseq signature 0 32)))
          (s (le-integer (subseq signature 32))))
      (and a r (< s +l25519+)
           (let ((k (mod (le-integer (digest "SHA-512" (concat-octets (subseq signature 0 32)
                                                                       public data)))
                         +l25519+)))
             (equalp (ed-encode (ed-multiply s +ed-base+))
                     (ed-encode (ed-add r (ed-multiply k a)))))))))

(defun x25519 (scalar u-octets)
  "The X25519 function of RFC 7748: 32 octets."
  (let* ((p +p25519+)
         (k (let ((k (le-integer scalar)))
              (logior (logand k (- (ash 1 254) 8)) (ash 1 254))))
         (u (mod (ldb (byte 255 0) (le-integer u-octets)) p))
         (x1 u) (x2 1) (z2 0) (x3 u) (z3 1) (swap 0))
    (loop for i from 254 downto 0
          do (let ((bit (ldb (byte 1 i) k)))
               (setf swap (logxor swap bit))
               (when (= swap 1) (rotatef x2 x3) (rotatef z2 z3))
               (setf swap bit)
               (let* ((a (+ x2 z2)) (aa (mod (* a a) p))
                      (b (- x2 z2)) (bb (mod (* b b) p))
                      (e (- aa bb))
                      (c (+ x3 z3)) (d (- x3 z3))
                      (da (mod (* d a) p)) (cb (mod (* c b) p)))
                 (setf x3 (mod (* (+ da cb) (+ da cb)) p)
                       z3 (mod (* x1 (- da cb) (- da cb)) p)
                       x2 (mod (* aa bb) p)
                       z2 (mod (* e (+ aa (* 121665 e))) p)))))
    (when (= swap 1) (rotatef x2 x3) (rotatef z2 z3))
    (integer-le (mod (* x2 (mod-expt z2 (- p 2) p)) p) 32)))

;;; ---- RSA
;;;
;;; A key is a list (n e d p q dp dq qi); a public key has NIL for the rest.

(defparameter +small-primes+
  (loop for k from 3 below 2000 by 2
        when (loop for j from 3 to (isqrt k) by 2 never (zerop (mod k j)))
          collect k))

(defun probable-prime-p (n &optional (rounds 12))
  (cond ((< n 2) nil)
        ((member n '(2 3)) t)
        ((evenp n) nil)
        ((some (lambda (q) (and (< q n) (zerop (mod n q)))) +small-primes+) nil)
        (t
         (let ((d (1- n)) (s 0))
           (loop while (evenp d) do (setf d (ash d -1)) (incf s))
           (loop repeat rounds
                 always (let ((x (mod-expt (1+ (random-integer-below (- n 3))) d n)))
                          (or (= x 1) (= x (1- n))
                              (loop repeat (1- s)
                                    thereis (= (setf x (mod (* x x) n)) (1- n))))))))))

(defun random-prime (bits e)
  "A prime of BITS bits with its two top bits set, P - 1 prime to E."
  (loop
    (let ((p (logior (ldb (byte bits 0) (octets-integer (random-octets (ceiling bits 8))))
                     (ash 3 (- bits 2)) 1)))
      (when (and (= 1 (gcd e (1- p))) (probable-prime-p p))
        (return p)))))

(defun rsa-complete (n e d p q)
  "The key (n e d p q dp dq qi)."
  (list n e d p q (mod d (1- p)) (mod d (1- q)) (mod-inverse q p)))

(defun rsa-generate (bits e)
  "A new key of BITS bits with the public exponent E."
  (loop
    (let* ((p (random-prime (- bits (floor bits 2)) e))
           (q (random-prime (floor bits 2) e))
           (n (* p q)))
      (when (and (/= p q) (= (integer-length n) bits))
        (when (< p q) (rotatef p q))
        (let ((d (mod-inverse e (lcm (1- p) (1- q)))))
          (return (rsa-complete n e d p q)))))))

(defun rsa-public-op (key m)
  (mod-expt m (second key) (first key)))

(defun rsa-private-op (key c)
  (destructuring-bind (n e d &optional p q dp dq qi) key
    (declare (ignore e))
    (if (and p q dp dq qi)
        (let* ((m1 (mod-expt c dp p))
               (m2 (mod-expt c dq q))
               (h (mod (* qi (- m1 m2)) p)))
          (+ m2 (* h q)))
        (mod-expt c d n))))

(defun rsa-size (key) (ceiling (integer-length (first key)) 8))

(defparameter +digest-info+
  '(("SHA-1" . #(#x30 #x21 #x30 #x09 #x06 #x05 #x2b #x0e #x03 #x02 #x1a #x05 #x00 #x04 #x14))
    ("SHA-256" . #(#x30 #x31 #x30 #x0d #x06 #x09 #x60 #x86 #x48 #x01 #x65 #x03 #x04 #x02 #x01
                   #x05 #x00 #x04 #x20))
    ("SHA-384" . #(#x30 #x41 #x30 #x0d #x06 #x09 #x60 #x86 #x48 #x01 #x65 #x03 #x04 #x02 #x02
                   #x05 #x00 #x04 #x30))
    ("SHA-512" . #(#x30 #x51 #x30 #x0d #x06 #x09 #x60 #x86 #x48 #x01 #x65 #x03 #x04 #x02 #x03
                   #x05 #x00 #x04 #x40))))

(defun pkcs1-encoding (hash data k)
  "EMSA-PKCS1-v1_5 of DATA in K octets, or NIL when K is too small."
  (let* ((tt (concat-octets (coerce (cdr (assoc hash +digest-info+ :test #'string=)) 'octets)
                            (digest hash data)))
         (ps (- k (length tt) 3)))
    (when (>= ps 8)
      (concat-octets (vector 0 1) (make-octets ps #xff) (vector 0) tt))))

(defun rsa-pkcs1-sign (key hash data)
  (let* ((k (rsa-size key))
         (em (pkcs1-encoding hash data k)))
    (and em (integer-octets (rsa-private-op key (octets-integer em)) k))))

(defun rsa-pkcs1-verify (key hash signature data)
  (let ((k (rsa-size key)))
    (and (= (length signature) k)
         (let ((s (octets-integer signature)))
           (and (< s (first key))
                (equalp (integer-octets (rsa-public-op key s) k)
                        (pkcs1-encoding hash data k)))))))

(defun mgf1 (hash seed length)
  (let ((out (make-octets 0)))
    (loop for counter from 0
          while (< (length out) length)
          do (setf out (concat-octets out (digest hash (concat-octets seed (integer-octets counter 4))))))
    (subseq out 0 length)))

(defun rsa-pss-sign (key hash data salt-length)
  "The signature, or NIL when the key is too short for SALT-LENGTH."
  (let* ((mod-bits (integer-length (first key)))
         (em-bits (1- mod-bits))
         (em-len (ceiling em-bits 8))
         (hlen (hash-length hash))
         (m-hash (digest hash data)))
    (when (< em-len (+ hlen salt-length 2))
      (return-from rsa-pss-sign nil))
    (let* ((salt (random-octets salt-length))
           (h (digest hash (concat-octets (make-octets 8) m-hash salt)))
           (db (concat-octets (make-octets (- em-len salt-length hlen 2)) (vector 1) salt))
           (masked (xor-octets db (mgf1 hash h (- em-len hlen 1)))))
      (setf (aref masked 0) (logand (aref masked 0) (ash #xff (- (- (* 8 em-len) em-bits)))))
      (integer-octets (rsa-private-op key (octets-integer (concat-octets masked h (vector #xbc))))
                      (rsa-size key)))))

(defun rsa-pss-verify (key hash signature data salt-length)
  (let* ((k (rsa-size key))
         (mod-bits (integer-length (first key)))
         (em-bits (1- mod-bits))
         (em-len (ceiling em-bits 8))
         (hlen (hash-length hash)))
    (and (= (length signature) k)
         (< (octets-integer signature) (first key))
         (>= em-len (+ hlen salt-length 2))
         (let* ((m (rsa-public-op key (octets-integer signature)))
                (em (and (< (integer-length m) (1+ (* 8 em-len))) (integer-octets m em-len))))
           (and em
                (= (aref em (1- em-len)) #xbc)
                (let ((masked (subseq em 0 (- em-len hlen 1)))
                       (h (subseq em (- em-len hlen 1) (1- em-len)))
                       (top (- (* 8 em-len) em-bits)))
                  (and (zerop (ash (aref masked 0) (- (- 8 top))))
                       (let ((db (xor-octets masked (mgf1 hash h (- em-len hlen 1)))))
                         (setf (aref db 0) (logand (aref db 0) (ash #xff (- top))))
                         (let ((ps (- em-len hlen salt-length 2)))
                           (and (every #'zerop (subseq db 0 ps))
                                (= (aref db ps) 1)
                                (equalp h (digest hash (concat-octets
                                                        (make-octets 8) (digest hash data)
                                                        (subseq db (1+ ps)))))))))))))))

(defun rsa-oaep-encrypt (key hash label data)
  "The ciphertext, or NIL when DATA is too long."
  (let ((k (rsa-size key))
         (hlen (hash-length hash)))
    (when (> (length data) (- k (* 2 hlen) 2))
      (return-from rsa-oaep-encrypt nil))
    (let* ((db (concat-octets (digest hash label)
                              (make-octets (- k (length data) (* 2 hlen) 2))
                              (vector 1) data))
           (seed (random-octets hlen))
           (masked-db (xor-octets db (mgf1 hash seed (- k hlen 1))))
           (masked-seed (xor-octets seed (mgf1 hash masked-db hlen))))
      (integer-octets (rsa-public-op key (octets-integer (concat-octets (vector 0) masked-seed masked-db)))
                      k))))

(defun rsa-oaep-decrypt (key hash label data)
  "The plaintext, or NIL when DATA does not decrypt."
  (let ((k (rsa-size key))
         (hlen (hash-length hash)))
    (when (or (/= (length data) k) (< k (+ (* 2 hlen) 2))
              (>= (octets-integer data) (first key)))
      (return-from rsa-oaep-decrypt nil))
    (let* ((em (integer-octets (rsa-private-op key (octets-integer data)) k))
           (masked-seed (subseq em 1 (1+ hlen)))
           (masked-db (subseq em (1+ hlen)))
           (seed (xor-octets masked-seed (mgf1 hash masked-db hlen)))
           (db (xor-octets masked-db (mgf1 hash seed (- k hlen 1))))
           (one (position-if #'plusp db :start hlen)))
      (and (zerop (aref em 0))
           (equalp (subseq db 0 hlen) (digest hash label))
           one (= (aref db one) 1)
           (subseq db (1+ one))))))
