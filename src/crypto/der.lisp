;;;; The DER of keys: SubjectPublicKeyInfo (RFC 5280) and PKCS #8
;;;; PrivateKeyInfo (RFC 5208) for EC (RFC 5480, 5915), RSA (RFC 8017) and
;;;; the Curve25519 keys (RFC 8410).
;;;;
;;;; A key is a plist: (:kind :ec :curve "P-256" :d D :x X :y Y),
;;;; (:kind :rsa :rsa (n e d p q dp dq qi)) or (:kind :okp :curve "Ed25519"
;;;; :d SEED :x PUBLIC), where D X Y are integers and SEED PUBLIC octets.

(defpackage :clairn/crypto/der
  (:use :cl :clairn/util)
  (:import-from :clairn/crypto/hash #:octets-integer #:integer-octets #:concat-octets)
  (:import-from :clairn/crypto/pk
                #:+curves+ #:curve-name #:curve-p #:curve-oid #:curve-size #:curve-n #:curve-by-name
                #:ec-public-key #:ec-valid-point-p #:ec-decompress
                #:ed25519-public-key #:x25519 #:integer-le)
  (:export #:encode-spki #:encode-pkcs8 #:decode-spki #:decode-pkcs8))
(in-package :clairn/crypto/der)

(defparameter +oid-ec+ '(1 2 840 10045 2 1))
(defparameter +oid-rsa+ '(1 2 840 113549 1 1 1))
(defparameter +oid-ed25519+ '(1 3 101 112))
(defparameter +oid-x25519+ '(1 3 101 110))

;;; ---- encoding

(defun der-length (n)
  (if (< n 128)
      (vector n)
      (let ((bytes (ceiling (integer-length n) 8)))
        (concat-octets (vector (logior #x80 bytes)) (integer-octets n bytes)))))

(defun der (tag &rest contents)
  (let ((body (apply #'concat-octets contents)))
    (concat-octets (vector tag) (der-length (length body)) body)))

(defun der-integer (n)
  (let ((bytes (1+ (floor (integer-length n) 8))))   ; a leading 0 keeps it positive
    (der 2 (integer-octets n bytes))))

(defun der-oid (oid)
  (let ((out (list (+ (* 40 (first oid)) (second oid)))))
    (dolist (arc (cddr oid))
      (let ((groups (list (logand arc 127))))
        (loop while (> arc 127)
              do (setf arc (ash arc -7))
                 (push (logior #x80 (logand arc 127)) groups))
        (setf out (append out groups))))
    (der 6 (coerce out 'octets))))

(defun der-null () (der 5))
(defun der-octets (octets) (der 4 octets))
(defun der-bits (octets) (der 3 (vector 0) octets))
(defun der-sequence (&rest parts) (apply #'der #x30 parts))

(defun ec-point-octets (curve x y)
  (let ((size (curve-size curve)))
    (concat-octets (vector 4) (integer-octets x size) (integer-octets y size))))

(defun algorithm-identifier (key)
  (ecase (getf key :kind)
    (:ec (der-sequence (der-oid +oid-ec+) (der-oid (curve-oid (curve-by-name (getf key :curve))))))
    (:rsa (der-sequence (der-oid +oid-rsa+) (der-null)))
    (:okp (der-sequence (der-oid (if (string= (getf key :curve) "Ed25519")
                                      +oid-ed25519+ +oid-x25519+))))))

(defun encode-spki (key)
  (der-sequence
   (algorithm-identifier key)
   (der-bits
    (ecase (getf key :kind)
      (:ec (ec-point-octets (curve-by-name (getf key :curve)) (getf key :x) (getf key :y)))
      (:rsa (let ((rsa (getf key :rsa)))
              (der-sequence (der-integer (first rsa)) (der-integer (second rsa)))))
      (:okp (getf key :x))))))

(defun encode-pkcs8 (key)
  (der-sequence
   (der-integer 0)
   (algorithm-identifier key)
   (der-octets
    (ecase (getf key :kind)
      (:ec (let ((curve (curve-by-name (getf key :curve))))
             ;; as Chrome: no parameters, with the public key
             (der-sequence (der-integer 1)
                           (der-octets (integer-octets (getf key :d) (curve-size curve)))
                           (der #xa1 (der-bits (ec-point-octets curve (getf key :x) (getf key :y)))))))
      (:rsa (apply #'der-sequence (der-integer 0) (mapcar #'der-integer (getf key :rsa))))
      (:okp (der-octets (getf key :d)))))))

;;; ---- decoding
;;;
;;; A node is (tag . octets) for a primitive and (tag . nodes) for a
;;; constructed one.  Malformed input signals an error.

(defun der-parse (octets &optional (start 0) (end (length octets)))
  "The nodes of OCTETS from START to END."
  (let ((nodes '()) (pos start))
    (loop while (< pos end)
          do (let ((tag (aref octets pos))
                   (len (aref octets (1+ pos)))
                   (body (+ pos 2)))
               (when (= (logand tag 31) 31) (error "DER: long tag"))
               (when (>= len 128)
                 (let ((count (logand len 127)))
                   (when (or (zerop count) (> count 4)) (error "DER: bad length"))
                   (setf len (octets-integer octets :start body :end (+ body count)))
                   (incf body count)))
               (when (> (+ body len) end) (error "DER: truncated"))
               (push (if (logbitp 5 tag)
                         (cons tag (der-parse octets body (+ body len)))
                         (cons tag (subseq octets body (+ body len))))
                     nodes)
               (setf pos (+ body len))))
    (nreverse nodes)))

(defun der-one (octets)
  (let ((nodes (der-parse octets)))
    (unless (and nodes (null (cdr nodes))) (error "DER: not one value"))
    (first nodes)))

(defun node-of (node tag)
  (unless (and (consp node) (eql (car node) tag)) (error "DER: expected tag ~D" tag))
  (cdr node))

(defun node-integer (node) (octets-integer (node-of node 2)))

(defun node-oid (node)
  (let* ((bytes (node-of node 6))
         (arcs (list (floor (aref bytes 0) 40) (mod (aref bytes 0) 40)))
         (arc 0))
    (loop for i from 1 below (length bytes)
          do (setf arc (logior (ash arc 7) (logand (aref bytes i) 127)))
             (unless (logbitp 7 (aref bytes i))
               (setf arcs (append arcs (list arc)) arc 0)))
    arcs))

(defun node-bits (node)
  (let ((bytes (node-of node 3)))
    (unless (and (plusp (length bytes)) (zerop (aref bytes 0))) (error "DER: bad bit string"))
    (subseq bytes 1)))

(defun parse-ec-point (curve octets)
  "The (x y) of the uncompressed or compressed point OCTETS, checked."
  (let ((size (curve-size curve)))
    (cond ((and (= (length octets) (1+ (* 2 size))) (= (aref octets 0) 4))
           (let ((x (octets-integer octets :start 1 :end (1+ size)))
                 (y (octets-integer octets :start (1+ size))))
             (unless (ec-valid-point-p curve x y) (error "EC: point not on the curve"))
             (list x y)))
          ((and (= (length octets) (1+ size)) (member (aref octets 0) '(2 3)))
           (let* ((x (octets-integer octets :start 1))
                  (y (and (< x (curve-p curve)) (ec-decompress curve x (= (aref octets 0) 3)))))
             (unless y (error "EC: point not on the curve"))
             (list x y)))
          (t (error "EC: bad point")))))

(defun decode-algorithm (node)
  "The kind and curve of an AlgorithmIdentifier node."
  (let* ((parts (node-of node #x30))
         (oid (node-oid (first parts))))
    (cond ((equal oid +oid-ec+)
           (let ((curve (find (node-oid (second parts)) +curves+ :key #'curve-oid :test #'equal)))
             (unless curve (error "EC: unknown curve"))
             (values :ec (curve-name curve))))
          ((equal oid +oid-rsa+) (values :rsa nil))
          ((equal oid +oid-ed25519+) (values :okp "Ed25519"))
          ((equal oid +oid-x25519+) (values :okp "X25519"))
          (t (error "unknown key algorithm")))))

(defun decode-spki (octets)
  "The public key plist of the SubjectPublicKeyInfo OCTETS."
  (let ((parts (node-of (der-one octets) #x30)))
    (multiple-value-bind (kind curve) (decode-algorithm (first parts))
      (let ((bits (node-bits (second parts))))
        (ecase kind
          (:ec (destructuring-bind (x y) (parse-ec-point (curve-by-name curve) bits)
                 (list :kind :ec :curve curve :x x :y y)))
          (:rsa (let ((seq (node-of (der-one bits) #x30)))
                  (list :kind :rsa :rsa (list (node-integer (first seq)) (node-integer (second seq))
                                              nil nil nil nil nil nil))))
          (:okp (unless (= (length bits) 32) (error "bad key length"))
                (list :kind :okp :curve curve :x bits)))))))

(defun decode-pkcs8 (octets)
  "The private key plist of the PrivateKeyInfo OCTETS."
  (let ((parts (node-of (der-one octets) #x30)))
    (multiple-value-bind (kind curve) (decode-algorithm (second parts))
      (let ((inner (node-of (third parts) 4)))
        (ecase kind
          (:ec
           (let* ((seq (node-of (der-one inner) #x30))
                  (c (curve-by-name curve))
                  (d (octets-integer (node-of (second seq) 4)))
                  (public (find #xa1 (cddr seq) :key #'car)))
             (unless (< 0 d (curve-n c)) (error "EC: bad private key"))
             (destructuring-bind (x y)
                 (if public
                     (parse-ec-point c (node-bits (first (cdr public))))
                     (ec-public-key c d))
               (list :kind :ec :curve curve :d d :x x :y y))))
          (:rsa
           (let ((seq (node-of (der-one inner) #x30)))
             (list :kind :rsa :rsa (mapcar #'node-integer (subseq (rest seq) 0 8)))))
          (:okp
           (let ((seed (node-of (der-one inner) 4)))
             (unless (= (length seed) 32) (error "bad key length"))
             (list :kind :okp :curve curve :d seed
                   :x (if (string= curve "Ed25519")
                          (ed25519-public-key seed)
                          (x25519 seed (integer-le 9 32)))))))))))
