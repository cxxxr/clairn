;;;; The natives under crypto.subtle (the prelude writes SubtleCrypto and
;;;; CryptoKey in JavaScript): each takes and gives octets (Uint8Arrays);
;;;; the arithmetic is clairn.crypto's.  A key travels as its parts, as a
;;;; JWK names them: EC (d x y), OKP (d x), RSA (n e d p q dp dq qi).

(defpackage :clairn/script/crypto
  (:use :cl :clairn.util)
  (:import-from :clairn/script/binding #:dom-throw #:jbool #:js-list #:nullish #:str)
  (:import-from :clairn/script/window #:defnative)
  (:import-from :clairn/script/net #:octets-object)
  (:import-from :clairn/js #:js-array-to-list #:js-condition #:js-string)
  (:import-from :clairn/crypto)
  (:import-from :clairn/crypto/der)
  (:import-from :clairn/crypto/pk)
  (:import-from :clairn/net/fetch))
(in-package :clairn/script/crypto)

(defun crypto-bytes (value)
  "The octets of the BufferSource VALUE (a copy), or an empty vector."
  (let ((octets (and (not (nullish value)) (clairn.js:buffer-source-bytes value))))
    (if octets (coerce octets 'octets) (make-octets 0))))

(defun crypto-integer (value)
  (and (not (nullish value)) (clairn.crypto:octets-integer (crypto-bytes value))))

(defun minimal-octets (n)
  (clairn.crypto:integer-octets n (max 1 (ceiling (integer-length n) 8))))

(defun crypto-array (items)
  "A JavaScript array of the octet vectors ITEMS (NIL items are null)."
  (js-list (mapcar (lambda (o) (if o (octets-object o) :null)) items)))

(defun crypto-curve (name)
  (or (clairn.crypto:curve-by-name name) (dom-throw "NotSupportedError" "Unsupported curve")))

(defun curve-octets (curve n)
  (clairn.crypto:integer-octets n (clairn.crypto:curve-size curve)))

(defun rsa-key-of (parts)
  "The key list (n e d p q dp dq qi) of the JavaScript array PARTS."
  (mapcar #'crypto-integer (js-array-to-list parts)))

(defun crypto-key-parts (key)
  "The parts of a clairn.crypto key plist, as the prelude has them:
[kind, curve, parts...]."
  (ecase (getf key :kind)
    (:ec (let ((curve (crypto-curve (getf key :curve))))
           (js-list (list (js-string "EC") (js-string (getf key :curve))
                          (crypto-array (list (and (getf key :d) (curve-octets curve (getf key :d)))
                                              (curve-octets curve (getf key :x))
                                              (curve-octets curve (getf key :y))))))))
    (:okp (js-list (list (js-string "OKP") (js-string (getf key :curve))
                         (crypto-array (list (getf key :d) (getf key :x))))))
    (:rsa (js-list (list (js-string "RSA") :null
                         (crypto-array (mapcar (lambda (n) (and n (minimal-octets n)))
                                               (getf key :rsa))))))))

(defmacro crypto-guard (&body body)
  "BODY; an error of the arithmetic or of malformed input is a DataError."
  `(handler-case (progn ,@body)
     (js-condition (c) (error c))
     (error () (dom-throw "DataError" "The key data is not valid"))))

(defnative "cryptoDigest" ((hash :str) data)
  (octets-object (clairn.crypto:digest hash (crypto-bytes data))))

(defnative "cryptoHmac" ((hash :str) key data)
  (octets-object (clairn.crypto:hmac hash (crypto-bytes key) (crypto-bytes data))))

(defnative "cryptoPbkdf2" ((hash :str) password salt (iterations :int) (length :int))
  (octets-object (clairn.crypto:pbkdf2 hash (crypto-bytes password) (crypto-bytes salt)
                                       iterations length)))

(defnative "cryptoHkdf" ((hash :str) ikm salt info (length :int))
  (if (> length (* 255 (clairn.crypto:hash-length hash)))
      :null
      (octets-object (clairn.crypto:hkdf hash (crypto-bytes ikm) (crypto-bytes salt)
                                         (crypto-bytes info) length))))

(defnative "cryptoAes" ((mode :str) (encrypt :bool) key iv data &optional aad (n :int))
  ;; -> the result, or null when decrypting fails.  N: the tag length in
  ;; octets (GCM), the counter length in bits (CTR).
  (let ((key (crypto-bytes key)) (iv (crypto-bytes iv)) (data (crypto-bytes data)))
    (let ((result
            (cond ((string= mode "AES-CBC")
                   (if encrypt
                       (clairn.crypto:aes-cbc-encrypt key iv data)
                       (clairn.crypto:aes-cbc-decrypt key iv data)))
                  ((string= mode "AES-CTR") (clairn.crypto:aes-ctr key iv n data))
                  ((string= mode "AES-GCM")
                   (if encrypt
                       (clairn.crypto:aes-gcm-encrypt key iv (crypto-bytes aad) data n)
                       (clairn.crypto:aes-gcm-decrypt key iv (crypto-bytes aad) data n)))
                  ((string= mode "AES-KW")
                   (if encrypt
                       (clairn.crypto:aes-kw-wrap key data)
                       (clairn.crypto:aes-kw-unwrap key data))))))
      (if result (octets-object result) :null))))

(defnative "cryptoGenerate" ((kind :str) (curve :str) &optional (bits :int) exponent)
  ;; -> the parts of a new key pair: EC [d, x, y]; OKP [d, x]; RSA [n, e, d, p, q, dp, dq, qi]
  (cond
    ((string= kind "EC")
     (let ((c (crypto-curve curve)))
       (multiple-value-bind (d public) (clairn.crypto:ec-generate c)
         (crypto-array (list (curve-octets c d) (curve-octets c (first public))
                             (curve-octets c (second public)))))))
    ((string= kind "OKP")
     (let ((seed (clairn.crypto:random-octets 32)))
       (crypto-array (list seed (if (string= curve "Ed25519")
                                    (clairn.crypto:ed25519-public-key seed)
                                    (clairn.crypto:x25519 seed (clairn.crypto:integer-octets
                                                                (ash 9 248) 32)))))))
    (t
     (crypto-array (mapcar #'minimal-octets
                           (clairn.crypto:rsa-generate bits (crypto-integer exponent)))))))

(defnative "cryptoCompleteKey" ((kind :str) (curve :str) parts)
  ;; -> the parts of a private key checked and completed (the public point
  ;; of an EC key without one; dp, dq, qi of RSA); throws a DataError
  (crypto-guard
    (let ((parts (js-array-to-list parts)))
      (cond
        ((string= kind "EC")
         (let ((c (crypto-curve curve))
                (d (crypto-integer (first parts)))
                (x (crypto-integer (second parts)))
                (y (crypto-integer (third parts))))
           (when d
             (unless (< 0 d (clairn/crypto/pk::curve-n c)) (error "bad d"))
             (destructuring-bind (px py) (clairn.crypto:ec-public-key c d)
               (when (and x (or (/= x px) (/= y py))) (error "the key does not match"))
               (setf x px y py)))
           (unless (and x y (clairn.crypto:ec-valid-point-p c x y)) (error "bad point"))
           (crypto-array (list (and d (curve-octets c d)) (curve-octets c x) (curve-octets c y)))))
        ((string= kind "OKP")
         (let ((d (and (not (nullish (first parts))) (crypto-bytes (first parts))))
               (x (and (not (nullish (second parts))) (crypto-bytes (second parts)))))
           (when (or (and d (/= (length d) 32)) (and x (/= (length x) 32)) (not (or d x)))
             (error "bad length"))
           (when d
             (let ((public (if (string= curve "Ed25519")
                               (clairn.crypto:ed25519-public-key d)
                               (clairn.crypto:x25519 d (clairn.crypto:integer-octets (ash 9 248) 32)))))
               (when (and x (not (equalp x public))) (error "the key does not match"))
               (setf x public)))
           (crypto-array (list d x))))
        (t
         (destructuring-bind (n e &optional d p q dp dq qi) (mapcar (lambda (v) (and (not (nullish v)) (crypto-integer v))) parts)
           (unless (and n e (plusp n) (plusp e)) (error "bad key"))
           (when d
             (unless (and p q) (error "no primes"))
             (unless (= n (* p q)) (error "bad primes"))
             (let ((full (clairn.crypto:rsa-complete n e d p q)))
               (setf dp (or dp (sixth full)) dq (or dq (seventh full)) qi (or qi (eighth full)))))
           (crypto-array (mapcar (lambda (v) (and v (minimal-octets v)))
                                 (list n e d p q dp dq qi)))))))))

(defnative "cryptoEcPoint" ((curve :str) bytes)
  ;; -> [x, y] of an uncompressed or compressed point, or null
  (let ((c (crypto-curve curve)))
    (handler-case
        (destructuring-bind (x y) (clairn/crypto/der::parse-ec-point c (crypto-bytes bytes))
          (crypto-array (list (curve-octets c x) (curve-octets c y))))
      (error () :null))))

(defnative "cryptoSign" ((alg :str) key data &optional (hash :str) (salt :int))
  ;; ALG: ECDSA (key [curve, d]), Ed25519 (key: the seed), RSASSA-PKCS1-v1_5
  ;; or RSA-PSS (key: the RSA parts)
  (let ((data (crypto-bytes data)))
    (octets-object
     (or (cond
           ((string= alg "ECDSA")
            (let ((parts (js-array-to-list key)))
              (clairn.crypto:ecdsa-sign (crypto-curve (str (first parts))) hash
                                        (crypto-integer (second parts)) data)))
           ((string= alg "Ed25519") (clairn.crypto:ed25519-sign (crypto-bytes key) data))
           ((string= alg "RSA-PSS")
            (clairn.crypto:rsa-pss-sign (rsa-key-of key) hash data salt))
           (t (clairn.crypto:rsa-pkcs1-sign (rsa-key-of key) hash data)))
         (dom-throw "OperationError" "The key is too small")))))

(defnative "cryptoVerify" ((alg :str) key signature data &optional (hash :str) (salt :int))
  (let ((data (crypto-bytes data)) (signature (crypto-bytes signature)))
    (jbool
     (handler-case
      (cond
        ((string= alg "ECDSA")
         (let ((parts (js-array-to-list key)))
           (clairn.crypto:ecdsa-verify (crypto-curve (str (first parts))) hash
                                       (crypto-integer (second parts)) (crypto-integer (third parts))
                                       signature data)))
        ((string= alg "Ed25519") (clairn.crypto:ed25519-verify (crypto-bytes key) signature data))
        ((string= alg "RSA-PSS")
         (clairn.crypto:rsa-pss-verify (rsa-key-of key) hash signature data salt))
        (t (clairn.crypto:rsa-pkcs1-verify (rsa-key-of key) hash signature data)))
       (error () nil)))))

(defnative "cryptoOaep" ((encrypt :bool) key (hash :str) label data)
  ;; -> the result, or null when it fails
  (let ((result (funcall (if encrypt #'clairn.crypto:rsa-oaep-encrypt #'clairn.crypto:rsa-oaep-decrypt)
                         (rsa-key-of key) hash (crypto-bytes label) (crypto-bytes data))))
    (if result (octets-object result) :null)))

(defnative "cryptoAgree" ((alg :str) (curve :str) private public)
  ;; ECDH: PRIVATE is d, PUBLIC [x, y]; X25519: the two keys.  -> the secret or null
  (let ((secret
          (if (string= alg "X25519")
              (let ((s (clairn.crypto:x25519 (crypto-bytes private) (crypto-bytes public))))
                (and (notevery #'zerop s) s))
              (let ((parts (js-array-to-list public)))
                (clairn.crypto:ecdh (crypto-curve curve) (crypto-integer private)
                                    (crypto-integer (first parts)) (crypto-integer (second parts)))))))
    (if secret (octets-object secret) :null)))

(defun parts-key (kind curve parts)
  "The clairn.crypto key plist of the parts that the prelude has."
  (let ((parts (js-array-to-list parts)))
    (cond ((string= kind "EC")
           (list :kind :ec :curve curve :d (crypto-integer (first parts))
                 :x (crypto-integer (second parts)) :y (crypto-integer (third parts))))
          ((string= kind "OKP")
           (list :kind :okp :curve curve
                 :d (and (not (nullish (first parts))) (crypto-bytes (first parts)))
                 :x (crypto-bytes (second parts))))
          (t (list :kind :rsa :rsa (mapcar #'crypto-integer parts))))))

(defnative "cryptoExportDer" ((format :str) (kind :str) (curve :str) parts)
  (octets-object (funcall (if (string= format "spki") #'clairn.crypto:encode-spki
                              #'clairn.crypto:encode-pkcs8)
                          (parts-key kind curve parts))))

(defnative "cryptoImportDer" ((format :str) bytes)
  ;; -> [kind, curve, parts]; throws a DataError
  (crypto-guard
    (crypto-key-parts (funcall (if (string= format "spki") #'clairn.crypto:decode-spki
                                   #'clairn.crypto:decode-pkcs8)
                               (crypto-bytes bytes)))))

;;; base64url, for JWK

(defnative "base64url" (bytes)
  (let ((octets (crypto-bytes bytes))
         (alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"))
    (js-string
     (with-output-to-string (out)
       (loop for i from 0 below (length octets) by 3
             do (let* ((n (min 3 (- (length octets) i)))
                       (v (ash (loop for j from 0 below 3
                                     sum (ash (if (< j n) (aref octets (+ i j)) 0) (* 8 (- 2 j))))
                               0)))
                  (dotimes (k (1+ n))
                    (write-char (char alphabet (ldb (byte 6 (* 6 (- 3 k))) v)) out))))))))

(defnative "base64urlDecode" ((string :str))
  ;; -> the octets, or null when STRING is not base64url
  (let ((codes (map 'octets (lambda (c)
                              (let ((code (char-code c)))
                                (cond ((= code 45) 43) ((= code 95) 47)
                                      ((or (= code 43) (= code 47) (> code 127)) 0)
                                      (t code))))
                    string)))
    (let ((octets (and (notany (lambda (c) (or (char= c #\=) (char= c #\+) (char= c #\/)
                                               (> (char-code c) 127)))
                               string)
                       (clairn/net/fetch::base64-decode codes))))
      (if octets (octets-object octets) :null))))
