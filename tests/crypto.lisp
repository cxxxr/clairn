;;;; Tests of clairn/crypto: the test vectors of the standards (FIPS 180-4,
;;;; RFC 4231, 6070, 5869, FIPS 197, the GCM paper, RFC 3394, 6979, 8032,
;;;; 7748) and signatures that Chrome made.

(defpackage :clairn-tests/crypto
  (:use :cl :clairn/test)
  (:import-from :clairn/crypto #:aes-cbc-decrypt #:aes-cbc-encrypt #:aes-ctr #:aes-gcm-decrypt
                              #:aes-gcm-encrypt #:aes-kw-unwrap #:aes-kw-wrap #:curve-by-name
                              #:decode-pkcs8 #:decode-spki #:digest #:ec-generate #:ec-public-key
                              #:ec-valid-point-p #:ecdsa-sign #:ecdsa-verify #:ed25519-public-key
                              #:ed25519-sign #:ed25519-verify #:encode-pkcs8 #:encode-spki #:hkdf
                              #:hmac #:pbkdf2 #:random-octets #:rsa-generate #:rsa-oaep-decrypt
                              #:rsa-oaep-encrypt #:rsa-pkcs1-sign #:rsa-pkcs1-verify #:rsa-pss-sign
                              #:rsa-pss-verify #:x25519)
  (:import-from :clairn/crypto/aes)
  (:import-from :clairn/crypto/pk))

(in-package :clairn-tests/crypto)

(defun hex-octets (&rest strings)
  (let* ((s (apply #'concatenate 'string strings))
         (o (make-array (floor (length s) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length o) o)
      (setf (aref o i) (parse-integer s :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun octets-hex (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)))

(defun ascii (string) (map '(vector (unsigned-byte 8)) #'char-code string))

(deftest sha-digests
  (is-equal "a9993e364706816aba3e25717850c26c9cd0d89d" (octets-hex (digest "SHA-1" (ascii "abc"))))
  (is-equal "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
            (octets-hex (digest "SHA-256" (ascii "abc"))))
  (is-equal "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
            (octets-hex (digest "SHA-256" (ascii "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"))))
  (is-equal (concatenate 'string "cb00753f45a35e8bb5a03d699ac65007272c32ab0eded163"
                         "1a8b605a43ff5bed8086072ba1e7cc2358baeca134c825a7")
            (octets-hex (digest "SHA-384" (ascii "abc"))))
  (is-equal (concatenate 'string "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a"
                         "2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f")
            (octets-hex (digest "SHA-512" (ascii "abc"))))
  ;; a message of two blocks of SHA-512
  (is-equal (concatenate 'string "8e959b75dae313da8cf4f72814fc143f8f7779c6eb9f7fa17299aeadb6889018"
                         "501d289e4900f7e4331b99dec4b5433ac7d329eeb6dd26545e96e55b874be909")
            (octets-hex (digest "SHA-512" (ascii (concatenate 'string
                                                              "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmn"
                                                              "hijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"))))))

(deftest hmac-and-kdfs
  ;; RFC 4231, test case 2
  (is-equal "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
            (octets-hex (hmac "SHA-256" (ascii "Jefe") (ascii "what do ya want for nothing?"))))
  (is-equal (concatenate 'string "164b7a7bfcf819e2e395fbe73b56e0a387bd64222e831fd610270cd7ea250554"
                         "9758bf75c05a994a6d034f65f8f0e6fdcaeab1a34d4a6b4b636e070a38bce737")
            (octets-hex (hmac "SHA-512" (ascii "Jefe") (ascii "what do ya want for nothing?"))))
  ;; RFC 6070
  (is-equal "0c60c80f961f0e71f3a9b524af6012062fe037a6"
            (octets-hex (pbkdf2 "SHA-1" (ascii "password") (ascii "salt") 1 20)))
  (is-equal "4b007901b765489abead49d926f721d065a429c1"
            (octets-hex (pbkdf2 "SHA-1" (ascii "password") (ascii "salt") 4096 20)))
  ;; RFC 5869, test case 1
  (is-equal "3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf34007208d5b887185865"
            (octets-hex (hkdf "SHA-256" (make-array 22 :element-type '(unsigned-byte 8) :initial-element 11)
                              (hex-octets "000102030405060708090a0b0c") (hex-octets "f0f1f2f3f4f5f6f7f8f9")
                              42))))

(deftest aes-modes
  (let ((pt (hex-octets "00112233445566778899aabbccddeeff")))
    ;; FIPS 197, appendix C
    (is-equal "69c4e0d86a7b0430d8cdb78070b4c55a"
              (octets-hex (clairn/crypto/aes::aes-encrypt-block
                           (clairn/crypto/aes::aes-expand-key (hex-octets "000102030405060708090a0b0c0d0e0f")) pt)))
    (let ((w (clairn/crypto/aes::aes-expand-key
              (hex-octets "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f"))))
      (is-equal "8ea2b7ca516745bfeafc49904b496089" (octets-hex (clairn/crypto/aes::aes-encrypt-block w pt)))
      (is-equal pt (clairn/crypto/aes::aes-decrypt-block w (hex-octets "8ea2b7ca516745bfeafc49904b496089")))))
  ;; GCM, test cases 2 and 4 of McGrew and Viega
  (is-equal "0388dace60b6a392f328c2b971b2fe78ab6e47d42cec13bdf53a67b21257bddf"
            (octets-hex (aes-gcm-encrypt (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
                                         (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0)
                                         #() (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)
                                         16)))
  (let ((key (hex-octets "feffe9928665731c6d6a8f9467308308"))
        (iv (hex-octets "cafebabefacedbaddecaf888"))
        (aad (hex-octets "feedfacedeadbeeffeedfacedeadbeefabaddad2"))
        (pt (hex-octets "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a72"
                        "1c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39"))
        (ct (hex-octets "42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e"
                        "21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e091"
                        "5bc94fbc3221a5db94fae95ae7121a47")))
    (is-equal ct (aes-gcm-encrypt key iv aad pt 16))
    (is-equal pt (aes-gcm-decrypt key iv aad ct 16))
    (let ((bad (copy-seq ct)))
      (setf (aref bad 0) (logxor (aref bad 0) 1))
      (is (null (aes-gcm-decrypt key iv aad bad 16)))))
  ;; CBC with its padding, CTR wrapping its low bits
  (let ((key (hex-octets "000102030405060708090a0b0c0d0e0f"))
        (iv (hex-octets "0f0e0d0c0b0a09080706050403020100")))
    (dolist (n '(0 5 16 33))
      (let ((data (make-array n :element-type '(unsigned-byte 8) :initial-element 7)))
        (is-equal (* 16 (1+ (floor n 16))) (length (aes-cbc-encrypt key iv data)))
        (is-equal data (aes-cbc-decrypt key iv (aes-cbc-encrypt key iv data)))
        (is-equal data (aes-ctr key iv 8 (aes-ctr key iv 8 data))))))
  ;; RFC 3394, 4.1 and 4.6
  (is-equal "1fa68b0a8112b447aef34bd8fb5a7b829d3e862371d2cfe5"
            (octets-hex (aes-kw-wrap (hex-octets "000102030405060708090a0b0c0d0e0f")
                                     (hex-octets "00112233445566778899aabbccddeeff"))))
  (is-equal (hex-octets "00112233445566778899AABBCCDDEEFF000102030405060708090A0B0C0D0E0F")
            (aes-kw-unwrap (hex-octets "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f")
                           (hex-octets "28C9F404C4B810F4CBCCB35CFB87F8263F5786E2D80ED326"
                                       "CBC7F0E71A99F43BFB988B9B7A02DD21"))))

(deftest ecdsa-p256-rfc6979
  ;; RFC 6979, A.2.5: the key, and the signature of "sample" with SHA-256
  (let ((curve (curve-by-name "P-256"))
        (d #xC9AFA9D845BA75166B5C215767B1D6934E50C3DB36E89B127B8A622B120F6721))
    (destructuring-bind (x y) (ec-public-key curve d)
      (is-equal #x60FED4BA255A9D31C961EB74C6356D68C049B8923B61FA6CE669622E60F29FB6 x)
      (is-equal #x7903FE1008B8BC99A41AE9E95628BC64F2F1B20C2D7E9F5177A3C294D4462299 y)
      (let ((signature (ecdsa-sign curve "SHA-256" d (ascii "sample"))))
        (is-equal (concatenate 'string "efd48b2aacb6a8fd1140dd9cd45e81d69d2c877b56aaf991c34d0ea84eaf3716"
                               "f7cb1c942d657c41d436c7a1b6e29f65f3e900dbb9aff4064dc4ab2f843acda8")
                  (octets-hex signature))
        (is (ecdsa-verify curve "SHA-256" x y signature (ascii "sample")))
        (is (not (ecdsa-verify curve "SHA-256" x y signature (ascii "samplf"))))))))

(deftest curves-have-their-order
  (dolist (name '("P-256" "P-384" "P-521"))
    (let ((curve (curve-by-name name)))
      (is (ec-valid-point-p curve (clairn/crypto/pk::curve-gx curve) (clairn/crypto/pk::curve-gy curve)))
      ;; n G is the point at infinity
      (is (null (clairn/crypto/pk::ec-affine curve (clairn/crypto/pk::ec-multiply
                                                 curve (clairn/crypto/pk::curve-n curve)
                                                 (clairn/crypto/pk::ec-base curve)))))
      (multiple-value-bind (d public) (ec-generate curve)
        (let ((key (list :kind :ec :curve name :d d :x (first public) :y (second public))))
          (is-equal key (decode-pkcs8 (encode-pkcs8 key)))
          (is-equal (list :kind :ec :curve name :x (first public) :y (second public))
                    (decode-spki (encode-spki key))))))))

(deftest curve25519-rfc-vectors
  ;; RFC 8032, 7.1, test 1
  (let ((seed (hex-octets "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60")))
    (is-equal "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"
              (octets-hex (ed25519-public-key seed)))
    (let ((signature (ed25519-sign seed #())))
      (is-equal (concatenate 'string "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e06522490155"
                             "5fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b")
                (octets-hex signature))
      (is (ed25519-verify (ed25519-public-key seed) signature #()))
      (is (not (ed25519-verify (ed25519-public-key seed) signature (ascii "x"))))))
  ;; RFC 7748, 5.2
  (is-equal "c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552"
            (octets-hex (x25519 (hex-octets "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4")
                                (hex-octets "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c")))))

;;; keys and signatures from Chrome (crypto.subtle of Chrome 14x)

(defparameter +chrome-rsa+
  (hex-octets
   "30820277020100300d06092a864886f70d0101010500048202613082025d02010002818100f2db44"
   "56604295a6261b708e63f5c0ec538a99c0b2a39c2b1f6a0070664284a329a0f05ee020650ca0abfa"
   "99dc621ad574551919f57f19f3a1dbf5099267ea26c0c4758cd89b82f0442c232cd150c5609f0df6"
   "6d634bb2d1c32a47258b713a087091a5d3435178bf0d396dc2798557365745ee2144e247f3a31521"
   "0853fb9fd302030100010281800d092bb20e93b465b3e8f2d1e9d8060589771df403d81813667f1c"
   "4bec3e9e265b49da17e04ef782f082f01389e0083c5f4a0c16b7cb47f0d5c631467f6c82db26911c"
   "19620ef337044ba8f5f2aa9b155717c261055477376758ff897ca9c60b2c38f9aa62903c180a5cfb"
   "f272cc23c47ecf3506ecd5b929c01e45075696fb59024100fbc195cc381941a4925ac41895b76e82"
   "70d36ac6075a41c5f8f23d7191985543763071af6e1ea26f4540d733d834dd540a6185a9038424f6"
   "0e7e656909dad7ab024100f6f346cf72eac8ccb7fd992193c5436adc449a2cf730f1a7eaefe48dd1"
   "136f92ed896b1aed02b613ede22d0dfff5cc217f4efb884fc7259cbc998f71153310790241009bcb"
   "1454287318b82b0998484e7e11190f9105863e8e901d5f0d2910dab4962f0538bd617e97de955519"
   "e712e23cf4aa493248706b089f86d5394ab051b4e7b9024100c87f41f981cabf96feb70611ede0d5"
   "d8b7d776f9950486df176f07b8608c9024d178a59de9da2eac4592419441417627a82e1f284fe557"
   "534708c21e44e0fdb902405fc806f4a6c93994eef9d57c5d847b883d11eead2af3f28013290139f2"
   "5c8297fd7443d89f43c55b073af20bfebf9a623ae8d6f7bf362c3f21758b6fb44c8f67"))
(defparameter +chrome-rsasig+
  (hex-octets
   "11fe59ac194ab76dfae28351024004d9652b79fc37759681b3d07bf32d4ac89c7b062577487fa5c7"
   "666345dbba980840be8b0ae328a124fc25b5ca5783a5605db80c1cf387b7b62690c531d6ea978ffe"
   "bc40d9713683158fd0bdf02c04be77e1dd6c7d9613d96945493108203345f7e73295786eadfc6026"
   "3a325c9376213dba"))
(defparameter +chrome-ec+
  (hex-octets
   "3076301006072a8648ce3d020106052b8104002203620004d6b795f2e860f13ace332fc5eca13a45"
   "0834707e90144fd66367aaa90ee6fabfd374436acec41a2e180e44c70269f51b0cff76d6a9f354f8"
   "eb8478ab772f74a80ee9c4ed28f08fcaf5f73a8ebef2894c1292043d91e13c0bd166b004f7cde487"))
(defparameter +chrome-ecsig+
  (hex-octets
   "cc59d7280ddff794525eb97ef5eb62c348c68b5464e87d849d55b74d77382dfc5738efad4d9bc82e"
   "77f7f9162ba7d4b47da35a56a935249f282de3b6b9b020cf18a5e7450ee1ef6463bda0f5986e87ba"
   "c8676aac708331e8cbcb830a978237ee"))
(defparameter +chrome-pss+
  (hex-octets
   "30819f300d06092a864886f70d010101050003818d00308189028181009461e9299f1ec2c54c83b2"
   "75df0d3667c09e34d18df4dd0d066e2c94145088a2a9b7e73bf8183ca17d935a7ecec12943c88294"
   "b59365e287ea2a00717da92deab77ddb4c7ee3a1302fdebf6e1c57d77aeda058f8103b8402d080e6"
   "d7e5c5d865ca46f1738b12b7c4d4f4d1f2654ccbb9a0c28dcd970f44d935e54ed83fb3dfbf020301"
   "0001"))
(defparameter +chrome-psssig+
  (hex-octets
   "15b95116265e1b2f541407a104b0178c96e0d0b038199b97a5f490bb5fd791122a08fa53f4972309"
   "a8332619ffeeb1b0f084721fc19030cb712f8764cf5d3938d9362757e3cf43139214d7ba3614a323"
   "2679e23ae3803f3569b24c2b076021eb0f8ed1332b0b311493ef6ec1fe52d9df1e67a86809c926f5"
   "be24cfd915d7a892"))

(deftest chrome-signatures
  (let ((key (decode-pkcs8 +chrome-rsa+)))
    ;; PKCS #1 v1.5 signatures are deterministic: the same octets as Chrome
    (is-equal +chrome-rsasig+ (rsa-pkcs1-sign (getf key :rsa) "SHA-256" (ascii "abc")))
    (is (rsa-pkcs1-verify (getf key :rsa) "SHA-256" +chrome-rsasig+ (ascii "abc")))
    (is-equal +chrome-rsa+ (encode-pkcs8 key))
    (let ((message (ascii "a secret")))
      (is-equal message (rsa-oaep-decrypt (getf key :rsa) "SHA-256" #()
                                          (rsa-oaep-encrypt (getf key :rsa) "SHA-256" #() message)))))
  (let ((key (decode-spki +chrome-ec+)))
    (is-equal "P-384" (getf key :curve))
    (is (ecdsa-verify (curve-by-name "P-384") "SHA-384" (getf key :x) (getf key :y)
                      +chrome-ecsig+ (ascii "abc")))
    (is (not (ecdsa-verify (curve-by-name "P-384") "SHA-384" (getf key :x) (getf key :y)
                           +chrome-ecsig+ (ascii "abd"))))
    (is-equal +chrome-ec+ (encode-spki key)))
  (let ((key (getf (decode-spki +chrome-pss+) :rsa)))
    (is (rsa-pss-verify key "SHA-256" +chrome-psssig+ (ascii "abc") 20))
    (is (not (rsa-pss-verify key "SHA-256" +chrome-psssig+ (ascii "abc") 32)))))

(deftest rsa-key-generation
  (let ((key (rsa-generate 512 65537)))
    (is-equal 512 (integer-length (first key)))
    (is (rsa-pss-verify key "SHA-1" (rsa-pss-sign key "SHA-1" (ascii "m") 20) (ascii "m") 20))
    (is (rsa-pkcs1-verify key "SHA-256" (rsa-pkcs1-sign key "SHA-256" (ascii "m")) (ascii "m")))))

(deftest random-octets-differ
  (is-equal 16 (length (random-octets 16)))
  (is (not (equalp (random-octets 16) (random-octets 16)))))
