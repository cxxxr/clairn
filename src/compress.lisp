;;;; Compressed data: deflate (RFC 1951) in the zlib (RFC 1950) and gzip
;;;; (RFC 1952) wrappers, and Brotli (RFC 7932).  Decompression takes the
;;;; data a chunk at a time; compression writes LZ77 with Huffman codes.
;;;; The entry of src/compress/, which re-exports the names the other parts
;;;; use.  The nickname clairn.compress is the name the callers have used.

(defpackage :clairn/compress
  (:nicknames :clairn.compress)
  (:use)
  (:import-from :clairn/compress/common
                #:decompress-error #:decompressor-feed #:crc32 #:adler32)
  (:import-from :clairn/compress/deflate
                #:make-decompressor #:decompressor-done-p #:decompress-octets
                #:make-compressor #:compressor-feed #:compress-octets)
  (:export #:decompress-error
           #:make-decompressor #:decompressor-feed #:decompressor-done-p
           #:decompress-octets
           #:make-compressor #:compressor-feed #:compress-octets
           #:crc32 #:adler32))
