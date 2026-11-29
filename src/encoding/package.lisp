;;;; Character encodings after the WHATWG Encoding Standard.

(defpackage :clairn.encoding
  (:use :cl :clairn.util)
  (:export #:get-encoding #:decode #:sniff-bom #:decode-utf8 #:encode-utf8
           #:utf8-decode-without-bom
           #:make-stream-decoder #:stream-decode #:stream-decoder-reset))
