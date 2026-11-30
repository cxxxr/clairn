;;;; Cryptography for the Web Crypto API (crypto.subtle): hashes, HMAC,
;;;; PBKDF2, HKDF, AES, elliptic curves (ECDSA, ECDH, Ed25519, X25519), RSA
;;;; and the DER of keys.  Only ANSI Common Lisp: the big numbers are
;;;; integers (bignums on both hosts).  Nothing here tries to resist timing
;;;; attacks.  The entry of src/crypto/, which re-exports the names the other
;;;; parts use.  The nickname clairn.crypto is the name the callers have used.

(defpackage :clairn/crypto
  (:nicknames :clairn.crypto)
  (:use)
  (:import-from :clairn/crypto/hash
                #:random-octets #:octets-integer #:integer-octets
                #:digest #:hash-length #:hmac #:pbkdf2 #:hkdf)
  (:import-from :clairn/crypto/aes
                #:aes-supported-key-p #:aes-cbc-encrypt #:aes-cbc-decrypt #:aes-ctr
                #:aes-gcm-encrypt #:aes-gcm-decrypt #:aes-kw-wrap #:aes-kw-unwrap)
  (:import-from :clairn/crypto/pk
                #:curve-by-name #:curve-size #:ec-generate #:ec-public-key #:ec-valid-point-p
                #:ec-decompress #:ecdsa-sign #:ecdsa-verify #:ecdh
                #:ed25519-public-key #:ed25519-sign #:ed25519-verify #:x25519
                #:rsa-generate #:rsa-complete #:rsa-pkcs1-sign #:rsa-pkcs1-verify #:rsa-pss-sign
                #:rsa-pss-verify #:rsa-oaep-encrypt #:rsa-oaep-decrypt)
  (:import-from :clairn/crypto/der #:encode-spki #:encode-pkcs8 #:decode-spki #:decode-pkcs8)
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
