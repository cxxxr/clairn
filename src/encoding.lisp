;;;; Character encodings after the WHATWG Encoding Standard: the entry of
;;;; src/encoding/, which re-exports the names the other parts use.

(defpackage :clairn/encoding
  (:use)
  (:import-from :clairn/encoding/decode
                #:get-encoding #:decode #:encode #:sniff-bom #:decode-utf8 #:encode-utf8
                #:utf8-decode-without-bom #:decode-utf8-strict #:invalid-utf8
                #:make-stream-decoder #:stream-decode #:stream-decoder-reset)
  (:export #:get-encoding #:decode #:encode #:sniff-bom #:decode-utf8 #:encode-utf8
           #:utf8-decode-without-bom #:decode-utf8-strict #:invalid-utf8
           #:make-stream-decoder #:stream-decode #:stream-decoder-reset))
