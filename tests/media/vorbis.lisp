;;;; The Vorbis decoder against Chrome: the PCM of sound_5.oga (WPT's
;;;; media/, mono 22050 Hz) as Chrome's WebCodecs AudioDecoder gives it, and
;;;; sound_5-vorbis.webm (the same packets in WebM, some blocks laced).
;;;; Vorbis decodes in floating point: the samples are to agree within 1e-5.

(defpackage :clairn-tests/media/vorbis
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/media #:audio-decode-packet #:audio-decoder-channels
                #:audio-decoder-rate #:audio-decoder-reset #:frame-offset #:frame-size
                #:frame-time #:make-audio-decoder #:media-audio-codec #:media-audio-data
                #:media-audio-frames #:media-audio-private #:media-data)
  (:import-from :clairn-tests/media/demux #:media-file))
(in-package :clairn-tests/media/vorbis)

(defun decode-all (media &key (from 0))
  "Every sample of the first channel of MEDIA's audio, from its packet FROM
on, as one float vector."
  (let ((decoder (make-audio-decoder (media-audio-codec media) (media-audio-private media)))
         (data (or (media-audio-data media) (media-data media)))
         (frames (media-audio-frames media))
         (chunks '()) (total 0))
    (loop for i from from below (length frames)
          for frame = (aref frames i)
          do (multiple-value-bind (channels count)
                 (audio-decode-packet decoder data (frame-offset frame)
                                      (+ (frame-offset frame) (frame-size frame)))
               (push (subseq (aref channels 0) 0 count) chunks)
               (incf total count)))
    (let ((out (make-array total :element-type 'single-float)) (pos 0))
      (dolist (chunk (nreverse chunks) out)
        (replace out chunk :start1 pos)
        (incf pos (length chunk))))))

(defparameter +chrome-start+
  '(0.0169303 0.0118866 0.0053449 0.0161286 0.0105977 0.0013112 -0.0226644 -0.0238151))

(defparameter +chrome-44000+
  ;; samples 44000, 44013, ... 44507 (a loud part)
  '(0.0099280 -0.0092470 0.0099325 0.0234381 0.0257875 -0.0122960 0.0024134 -0.0023526
    -0.0255136 0.7589856 -0.4311524 -0.0571743 0.1150979 -0.0337972 0.0500033 -0.0408539
    0.0159220 0.0334693 0.0421765 0.0168059 0.0124627 0.0046444 -0.0192513 -0.0619860
    0.0065839 0.0074089 0.0165493 -0.0437353 0.0278943 -0.0046317 -0.0278323 -0.0238354
    -0.0267938 0.0008261 0.0087099 0.0091691 -0.0292213 -0.0084303 -0.0042785 -0.0089043))

(defun near-p (a b) (< (abs (- a b)) 1d-5))

(defun check-sound-5 (pcm)
  (is-equal 110464 (length pcm))
  (is (every #'near-p +chrome-start+ (coerce (subseq pcm 0 8) 'list)))
  (is (every #'near-p +chrome-44000+ (loop for k below 40 collect (aref pcm (+ 44000 (* 13 k))))))
  ;; the energy of the whole (Chrome: 25.81547)
  (is (< (abs (- 25.81547d0 (loop for x across pcm sum (* x x)))) 1d-3)))

(deftest vorbis-ogg-against-chrome
  (let ((m (media-file "sound_5.oga")))
    (is-equal :vorbis (media-audio-codec m))
    (is-equal 231 (length (media-audio-frames m)))
    (let ((d (make-audio-decoder :vorbis (media-audio-private m))))
      (is-equal '(22050 1) (list (audio-decoder-rate d) (audio-decoder-channels d))))
    (check-sound-5 (decode-all m))))

(deftest vorbis-webm-laced
  (let ((m (media-file "sound_5-vorbis.webm")))
    (is-equal :vorbis (media-audio-codec m))
    (is-equal 231 (length (media-audio-frames m)))
    (check-sound-5 (decode-all m))))

(deftest vorbis-packet-times
  ;; the packets of the Ogg file are timed by their samples
  (let* ((m (media-file "sound_5.oga"))
         (frames (media-audio-frames m)))
    (is-equal 0d0 (frame-time (aref frames 0)))
    (is (every (lambda (a b) (<= (frame-time a) (frame-time b)))
               frames (subseq frames 1)))
    (is (< 4.9d0 (frame-time (aref frames (1- (length frames)))) 5.1d0))))

(deftest vorbis-reset-starts-again
  ;; after a reset the next packet only primes the overlap; the samples
  ;; after it are those of a decoding from the start
  (let* ((m (media-file "sound_5.oga"))
         (whole (decode-all m))
         (later (decode-all m :from 100))
         (skipped (- (length whole) (length later))))
    (is (< (loop for i below 2000 maximize (abs (- (aref later i) (aref whole (+ i skipped)))))
           1d-6))
    (let ((d (make-audio-decoder :vorbis (media-audio-private m))))
      (is-equal 0 (nth-value 1 (audio-decode-packet d (media-audio-data m) 0 0)))
      (audio-decoder-reset d))))

(defun fails-p (private)
  (handler-case (progn (make-audio-decoder :vorbis private) nil)
    (clairn/media/container:media-error () t)))

(deftest vorbis-bad-headers
  (is (fails-p nil))
  (is (fails-p (make-octets 40 7))))
