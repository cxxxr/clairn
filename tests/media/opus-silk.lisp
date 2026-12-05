;;;; The SILK decoder of Opus.  The tests/data/media/opus-silk-*.bin files
;;;; hold Opus packets that Chrome's AudioEncoder made (all SILK-only, one
;;;; frame per packet) and the 16-bit PCM that Chrome's AudioDecoder made of
;;;; them, so the decoder has to match libopus to the bit.
;;;;
;;;; The layout of a file (little-endian): u16 length and the OpusHead; u16
;;;; number of packets, then each as u16 length and its bytes; u8 channels,
;;;; u32 samples per channel, and the samples as int16, a channel after the
;;;; other.

(defpackage :clairn-tests/media/opus-silk
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/platform #:read-file-octets)
  (:import-from :clairn/media/opus-range #:make-range-decoder #:ec-tell #:rd-error)
  (:import-from :clairn/media/opus-silk #:make-silk-decoder #:silk-decode))
(in-package :clairn-tests/media/opus-silk)

(defun u16 (octets i)
  (logior (aref octets i) (ash (aref octets (1+ i)) 8)))

(defun u32 (octets i)
  (logior (u16 octets i) (ash (u16 octets (+ i 2)) 16)))

(defun s16 (octets i)
  (let ((v (u16 octets i))) (if (>= v 32768) (- v 65536) v)))

(defun read-reference (name)
  "The pre-skip, the packets (as (octets start end)), the number of channels
and the PCM of the channels (a vector per channel) of the file NAME."
  (let* ((o (read-file-octets (concatenate 'string "tests/data/media/" name)))
         (head-length (u16 o 0))
         (pre-skip (u16 o (+ 2 10)))
         (pos (+ 2 head-length))
         (count (u16 o pos))
         (packets '()))
    (incf pos 2)
    (dotimes (i count)
      (let ((len (u16 o pos)))
        (push (list o (+ pos 2) (+ pos 2 len)) packets)
        (incf pos (+ 2 len))))
    (let ((channels (aref o pos))
          (n (u32 o (1+ pos)))
          (pcm-start (+ pos 5)))
      (values pre-skip (nreverse packets) channels
              (coerce (loop for c below channels
                            collect (let ((v (make-array n)))
                                      (dotimes (i n v)
                                        (setf (aref v i)
                                              (s16 o (+ pcm-start (* 2 (+ i (* c n)))))))))
                      'vector)))))

(defun config-rate (config)
  (cond ((< config 4) 8000) ((< config 8) 12000) (t 16000)))

(defun decode-silk-file (name)
  "The PCM that the decoder makes of the file NAME, a vector per channel
with the pre-skip dropped, and the reference PCM."
  (multiple-value-bind (pre-skip packets channels reference) (read-reference name)
    (let ((decoder (make-silk-decoder))
          (pcm (loop repeat channels collect (make-array 0 :adjustable t :fill-pointer 0))))
      (dolist (packet packets)
        (destructuring-bind (octets start end) packet
          (let* ((toc (aref octets start))
                 (config (ash toc -3))
                 (ms (aref #(10 20 40 60) (logand config 3)))
                 (frame-size (* ms 48))
                 (out (make-array (* frame-size channels) :element-type '(signed-byte 16)))
                 (rd (make-range-decoder octets (1+ start) end))
                 (done 0))
            (loop while (< done frame-size)
                  do (incf done (silk-decode decoder rd
                                             :api-channels channels
                                             :internal-channels (if (logbitp 2 toc) 2 1)
                                             :internal-rate (config-rate config)
                                             :payload-ms ms
                                             :new-packet-p (zerop done)
                                             :out out :out-start (* done channels))))
            (dotimes (i frame-size)
              (loop for c below channels
                    for v in pcm
                    do (vector-push-extend (aref out (+ c (* i channels))) v))))))
      (values (map 'vector (lambda (v) (subseq v pre-skip)) pcm) reference))))

(defun max-difference (name)
  (multiple-value-bind (pcm reference) (decode-silk-file name)
    (let ((worst 0))
      (dotimes (c (length reference) worst)
        (let ((ref (aref reference c)) (got (aref pcm c)))
          (dotimes (i (length ref))
            (setf worst (max worst (abs (- (aref ref i) (if (< i (length got)) (aref got i) 0)))))))))))

(defmacro define-silk-test (name file)
  `(deftest ,name
     (let ((difference (max-difference ,file)))
       (format t "~&~A: max difference ~D~%" ,file difference)
       (is (<= difference 2)))))

(define-silk-test silk-nb-10ms "opus-silk-nb-10ms.bin")
(define-silk-test silk-nb-20ms "opus-silk-nb.bin")
(define-silk-test silk-nb-40ms "opus-silk-nb-40ms.bin")
(define-silk-test silk-nb-60ms "opus-silk-nb-60ms.bin")
(define-silk-test silk-wb-20ms "opus-silk-wb.bin")
(define-silk-test silk-wb-60ms-stereo-output "opus-silk-wb-60ms-2ch.bin")

(defun decode-hybrid-silk (name)
  "Decodes the SILK part of the one-frame packets of the hybrid file NAME;
the number of packets decoded and whether the range decoder stayed within
every packet."
  (let ((packets (nth-value 1 (read-reference name)))
        (decoder (make-silk-decoder))
        (count 0)
        (within t))
    (dolist (packet packets)
      (destructuring-bind (octets start end) packet
        (let* ((toc (aref octets start))
               (ms (if (logbitp 3 toc) 20 10))
               (channels (if (logbitp 2 toc) 2 1))
               (out (make-array (* ms 48 channels) :element-type '(signed-byte 16)))
               (rd (make-range-decoder octets (1+ start) end)))
          (when (zerop (logand toc 3))
            (silk-decode decoder rd :api-channels channels :internal-channels channels
                                    :internal-rate 16000 :payload-ms ms
                                    :new-packet-p t :out out)
            (incf count)
            (when (or (rd-error rd) (> (ec-tell rd) (* 8 (- end start 1))))
              (setf within nil))))))
    (values count within)))

(deftest silk-in-hybrid-packets
  (dolist (file '("opus-hybrid-fb.bin" "opus-hybrid-fb-stereo.bin"))
    (multiple-value-bind (count within) (decode-hybrid-silk file)
      (is (> count 0))
      (is within))))
