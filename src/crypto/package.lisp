;;;; Cryptography for the Web Crypto API (crypto.subtle): hashes, HMAC,
;;;; PBKDF2, HKDF, AES, elliptic curves (ECDSA, ECDH, Ed25519, X25519), RSA
;;;; and the DER of keys.  Only ANSI Common Lisp: the big numbers are
;;;; integers (bignums on both hosts).  Nothing here tries to resist timing
;;;; attacks.

(defpackage :clairn.crypto
  (:use :cl :clairn.util)
  (:export #:random-octets #:octets-integer #:integer-octets
           #:digest #:hash-length #:hmac #:pbkdf2 #:hkdf
           #:aes-supported-key-p #:aes-cbc-encrypt #:aes-cbc-decrypt #:aes-ctr #:aes-gcm-encrypt
           #:aes-gcm-decrypt #:aes-kw-wrap #:aes-kw-unwrap
           #:curve-by-name #:curve-size #:ec-generate #:ec-public-key #:ec-valid-point-p
           #:ec-decompress #:ecdsa-sign #:ecdsa-verify #:ecdh
           #:ed25519-public-key #:ed25519-sign #:ed25519-verify #:x25519
           #:rsa-generate #:rsa-complete #:rsa-pkcs1-sign #:rsa-pkcs1-verify #:rsa-pss-sign
           #:rsa-pss-verify #:rsa-oaep-encrypt #:rsa-oaep-decrypt
           #:encode-spki #:encode-pkcs8 #:decode-spki #:decode-pkcs8))
