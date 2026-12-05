;;;; The Opus decoder against Chrome.  Each tests/data/media/opus-*.bin file
;;;; holds the OpusHead and the packets that Chrome's AudioEncoder made, and
;;;; what Chrome's AudioDecoder made of them (floats times 32768, rounded to
;;;; 16 bits, the pre-skip already dropped).  The layout is described in
;;;; tests/media/opus-silk.lisp.
;;;;
;;;; SILK is in integers, so it matches to the bit.  CELT is in floats, which
;;;; libopus may sum in another order (SIMD), so it is compared with a bound
;;;; on the largest difference and on the signal-to-noise ratio.

(defpackage :clairn-tests/media/opus
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/platform #:read-file-octets)
  (:import-from :clairn/media/opus
                #:make-opus-decoder #:opus-decode-packet #:opus-packet-samples)
  (:import-from :clairn/media #:audio-decode-packet #:audio-decoder-channels
                #:audio-decoder-rate #:audio-decoder-reset #:frame-offset #:frame-size
                #:frame-time #:make-audio-decoder #:media-audio-codec #:media-audio-data
                #:media-audio-frames #:media-audio-private #:media-data #:media-duration)
  (:import-from :clairn/media/container #:media-error)
  (:import-from :clairn-tests/media/demux #:media-file))
(in-package :clairn-tests/media/opus)

(defun u16 (octets i)
  (logior (aref octets i) (ash (aref octets (1+ i)) 8)))

(defun s16 (octets i)
  (let ((v (u16 octets i))) (if (>= v 32768) (- v 65536) v)))

(defun decode-file (name)
  "The PCM the decoder makes of the file NAME and the reference PCM, each a
vector of a vector of samples (in units of 1/32768) per channel."
  (let* ((o (read-file-octets (concatenate 'string "tests/data/media/" name)))
         (head-length (u16 o 0))
         (decoder (make-opus-decoder (subseq o 2 (+ 2 head-length))))
         (pos (+ 2 head-length))
         (count (u16 o pos))
         (pcm nil))
    (incf pos 2)
    (dotimes (k count)
      (let ((len (u16 o pos)))
        (multiple-value-bind (channels n) (opus-decode-packet decoder o (+ pos 2) (+ pos 2 len))
          (unless pcm
            (setf pcm (map 'vector (lambda (c) (declare (ignore c)) (make-array 0 :adjustable t :fill-pointer 0))
                           channels)))
          (loop for c across channels for v across pcm
                do (dotimes (i n) (vector-push-extend (* 32768 (aref c i)) v))))
        (incf pos (+ 2 len))))
    (let* ((channels (aref o pos))
           (n (logior (u16 o (1+ pos)) (ash (u16 o (+ pos 3)) 16)))
           (start (+ pos 5))
           (reference (coerce (loop for c below channels
                                    collect (let ((v (make-array n)))
                                              (dotimes (i n v)
                                                (setf (aref v i) (s16 o (+ start (* 2 (+ i (* c n)))))))))
                              'vector)))
      (values pcm reference))))

(defun compare-file (name)
  "The largest difference from Chrome (in units of 1/32768) and the
signal-to-noise ratio in dB."
  (multiple-value-bind (pcm reference) (decode-file name)
    (let ((worst 0) (signal 0d0) (noise 0d0))
      (is (= (length pcm) (length reference)))
      (loop for got across pcm for ref across reference
            do (is (>= (length got) (length ref)))
               (dotimes (i (min (length got) (length ref)))
                 (let* ((r (aref ref i))
                        (g (max -32768 (min 32767 (round (aref got i)))))
                        (d (abs (- g r))))
                   (setf worst (max worst d))
                   (incf signal (* r r))
                   (incf noise (* d d)))))
      (values worst (if (= noise 0) 999d0 (* 10 (log (/ signal noise) 10d0)))))))

(defmacro define-opus-test (name file max-difference min-snr)
  `(deftest ,name
     (multiple-value-bind (difference snr) (compare-file ,file)
       (format t "~&~A: max difference ~D, SNR ~,1F dB~%" ,file difference snr)
       (is (<= difference ,max-difference))
       (is (>= snr ,min-snr)))))

(define-opus-test opus-silk-nb "opus-silk-nb.bin" 1 90)
(define-opus-test opus-silk-nb-60ms "opus-silk-nb-60ms.bin" 1 90)
(define-opus-test opus-silk-wb-stereo-output "opus-silk-wb-60ms-2ch.bin" 1 90)
(define-opus-test opus-celt-fb "opus-celt-fb.bin" 2 90)
(define-opus-test opus-celt-fb-stereo "opus-celt-fb-stereo.bin" 2 90)
(define-opus-test opus-celt-10ms-stereo "opus-celt-10ms-stereo.bin" 2 90)
(define-opus-test opus-celt-2.5ms "opus-celt-2.5ms.bin" 2 90)
(define-opus-test opus-celt-nb-5ms "opus-celt-nb-5ms.bin" 2 90)
(define-opus-test opus-celt-40ms "opus-celt-40ms.bin" 2 90)
(define-opus-test opus-hybrid-fb "opus-hybrid-fb.bin" 2 90)
(define-opus-test opus-hybrid-fb-stereo "opus-hybrid-fb-stereo.bin" 2 90)
(define-opus-test opus-hybrid-swb-60ms "opus-hybrid-swb-60ms.bin" 2 90)
(define-opus-test opus-hybrid-fb-40ms-stereo "opus-hybrid-fb-40ms-stereo.bin" 2 90)

(deftest opus-pre-skip-spans-packets
  ;; The packets of 2.5 ms are 120 samples, so a pre-skip of 312 (set in the
  ;; OpusHead here) takes the first two and 72 samples of the third.
  (let* ((o (read-file-octets "tests/data/media/opus-celt-2.5ms.bin"))
         (head-length (u16 o 0))
         (head (subseq o 2 (+ 2 head-length)))
         (pos (+ 4 head-length)))
    (setf (aref head 10) (logand 312 255) (aref head 11) (ash 312 -8))
    (let ((decoder (make-opus-decoder head)))
      (dolist (expected '(0 0 48 120))
        (let ((len (u16 o pos)))
          (multiple-value-bind (channels n) (opus-decode-packet decoder o (+ pos 2) (+ pos 2 len))
            (is (= expected n))
            (is (= expected (length (aref channels 0)))))
          (incf pos (+ 2 len)))))))

(deftest opus-packet-framing
  ;; Code 3 with padding and frames of different sizes; the samples come from
  ;; the TOC and the frame count alone.
  (is (= 960 (opus-packet-samples #(#x08 1 2 3))))
  (is (= 1920 (opus-packet-samples #(#x09 1 2))))
  (is (= 1920 (opus-packet-samples #(#x0A 1 1 2 3))))
  (is (= 2880 (opus-packet-samples #(#x0B #xC3 2 1 2 0 0 0 0 0 0))))
  (is (= 360 (opus-packet-samples #(#x83 3 1 2 3)))))

;;; ---- in files, through the audio decoders' interface
;;;
;;; opus-hybrid-stereo.opus (Ogg) and .webm hold the packets of
;;; opus-hybrid-fb-stereo.bin (scripts/gen-opus-media-files.py makes them).

(defun decode-media (media &key (from 0) reset)
  "The samples of MEDIA's audio from its packet FROM on (after a reset when
RESET), each channel a vector in units of 1/32768, and the decoder."
  (let* ((decoder (make-audio-decoder (media-audio-codec media) (media-audio-private media)))
         (data (or (media-audio-data media) (media-data media)))
         (frames (media-audio-frames media))
         (out (coerce (loop repeat (audio-decoder-channels decoder)
                            collect (make-array 0 :adjustable t :fill-pointer 0))
                      'vector)))
    (when reset (audio-decoder-reset decoder))
    (loop for i from from below (length frames)
          for frame = (aref frames i)
          do (multiple-value-bind (channels count)
                 (audio-decode-packet decoder data (frame-offset frame)
                                      (+ (frame-offset frame) (frame-size frame)))
               (loop for c across channels for v across out
                     do (dotimes (k count) (vector-push-extend (* 32768 (aref c k)) v)))))
    (values out decoder)))

(defun largest-difference (a b &key (offset 0))
  "The largest difference of the samples of A and those of B from OFFSET on."
  (loop for x across a for y across b
        maximize (loop for i from 0 below (min (length x) (- (length y) offset))
                       maximize (abs (- (round (aref x i)) (round (aref y (+ i offset))))))))

(defun check-opus-file (name)
  (let ((m (media-file name))
        (reference (nth-value 1 (decode-file "opus-hybrid-fb-stereo.bin"))))
    (is-equal :opus (media-audio-codec m))
    (is-equal 11 (length (media-audio-frames m)))
    (multiple-value-bind (pcm decoder) (decode-media m)
      (is-equal '(48000 2) (list (audio-decoder-rate decoder) (audio-decoder-channels decoder)))
      (is-equal (length (aref reference 0)) (length (aref pcm 0)))
      (is (<= (largest-difference pcm reference) 2)))
    ;; 11 packets of 20 ms, less the pre-skip
    (is (< (abs (- (media-duration m) (/ (- (* 11 960) 312) 48000d0))) 1d-3))))

(deftest opus-ogg-file
  (check-opus-file "opus-hybrid-stereo.opus"))

(deftest opus-webm-file
  (check-opus-file "opus-hybrid-stereo.webm"))

(deftest opus-packet-times
  ;; a packet's time is that of its first sample after the pre-skip
  (let ((frames (media-audio-frames (media-file "opus-hybrid-stereo.opus"))))
    (is-equal 0d0 (frame-time (aref frames 0)))
    (loop for k from 1 below 11
          do (is (< (abs (- (frame-time (aref frames k)) (/ (- (* k 960) 312) 48000d0))) 1d-9)))))

(deftest opus-reset-starts-again
  ;; after a reset the next packet only primes the decoder; the samples
  ;; after it are those of the packets after it, not to the bit (the
  ;; predictions of SILK and of CELT's energies start again from nothing,
  ;; as in libopus) but nearer with each packet: here (in units of 1/32768,
  ;; peaks of 15000) 2569 in the first packet, 182, 84, 68 and 42 after
  (let* ((m (media-file "opus-hybrid-stereo.opus"))
         (whole (decode-media m))
         (later (decode-media m :from 5 :reset t))
         (offset (- (* 6 960) 312)))
    ;; packet 5 gave none: packet 6 starts at 6 * 960 - 312 of the whole
    (is-equal (- (length (aref whole 0)) offset) (length (aref later 0)))
    (is (< (largest-difference later whole :offset offset) 4000))
    (let ((rest (map 'vector (lambda (v) (subseq v 960)) later)))
      (is (< (largest-difference rest whole :offset (+ offset 960)) 300)))))

(deftest opus-bad-head
  (dolist (head (list nil (make-octets 19 7)))
    (is (handler-case (progn (make-audio-decoder :opus head) nil) (media-error () t)))))
