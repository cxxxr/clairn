;;;; Tests of SEARCH-OCTETS (src/util.lisp): the fast way through simple
;;;; vectors of octets and the general one find the same.

(defpackage :clairn-tests/octets
  (:use :cl :clairn/util :clairn/test))

(in-package :clairn-tests/octets)

(defun ascii-octets (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun adjustable-octets (string)
  (let ((v (make-array (length string) :element-type '(unsigned-byte 8) :adjustable t)))
    (replace v (ascii-octets string))))

(deftest search-octets-simple-and-not
  (dolist (haystack (list (ascii-octets "xx<sv<svg a<svg") (adjustable-octets "xx<sv<svg a<svg")
                          (coerce (ascii-octets "xx<sv<svg a<svg") 'simple-vector)))
    (is-equal 5 (search-octets (ascii-octets "<svg") haystack))
    (is-equal 11 (search-octets (ascii-octets "<svg") haystack :start 6))
    (is-equal nil (search-octets (ascii-octets "<svg") haystack :end 8))
    (is-equal 5 (search-octets (ascii-octets "<svg") haystack :end 9))
    (is-equal nil (search-octets (ascii-octets "<text") haystack))
    (is-equal 3 (search-octets (ascii-octets "") haystack :start 3))
    (is-equal nil (search-octets (ascii-octets "<svg a<svg!") haystack))))
