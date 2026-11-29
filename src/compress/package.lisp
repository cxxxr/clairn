;;;; Compressed data: deflate (RFC 1951) in the zlib (RFC 1950) and gzip
;;;; (RFC 1952) wrappers, and Brotli (RFC 7932).  Decompression takes the
;;;; data a chunk at a time; compression writes LZ77 with Huffman codes.

(defpackage :clairn.compress
  (:use :cl :clairn.util)
  (:export #:decompress-error
           #:make-decompressor #:decompressor-feed #:decompressor-done-p
           #:decompress-octets
           #:make-compressor #:compressor-feed #:compress-octets
           #:crc32 #:adler32))
