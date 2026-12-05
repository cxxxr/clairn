;;;; The audio decoders behind one interface: the codec of a MEDIA's audio
;;;; track (MEDIA-AUDIO-CODEC) and its set-up data (MEDIA-AUDIO-PRIVATE) make
;;;; a decoder, which turns each packet into PCM.
;;;;
;;;;   (make-audio-decoder codec codec-private) -> AUDIO-DECODER, or signals
;;;;     MEDIA-ERROR (a codec not read, or set-up data that are not valid)
;;;;   (audio-decode-packet decoder octets start end)
;;;;     -> a simple-vector of one (simple-array single-float (*)) per
;;;;        channel, of at least COUNT samples each (in -1..1), and COUNT
;;;;        (0 is allowed: a packet that only primes the decoder);
;;;;        signals MEDIA-ERROR for a packet that is not valid
;;;;   (audio-decoder-rate decoder), (audio-decoder-channels decoder)
;;;;   (audio-decoder-reset decoder): forget the state of the packets before
;;;;     (a seek), so that the next packet decodes as after a gap
;;;;
;;;; Each codec has a file of its own (vorbis.lisp, opus.lisp, aac.lisp)
;;;; with the same five functions under its name: make-CODEC-decoder,
;;;; CODEC-decode-packet, CODEC-decoder-rate, CODEC-decoder-channels and
;;;; CODEC-decoder-reset.  A decoder drops the samples its codec says are
;;;; not to be played at the start (Opus's pre-skip), so that the samples it
;;;; gives are those to play.

(defpackage :clairn/media/audio-decoder
  (:use :cl :clairn/util)
  (:import-from :clairn/media/container #:media-error)
  (:import-from :clairn/media/vorbis #:make-vorbis-decoder #:vorbis-decode-packet
                #:vorbis-decoder-rate #:vorbis-decoder-channels #:vorbis-decoder-reset)
  (:import-from :clairn/media/aac #:make-aac-decoder #:aac-decode-packet
                #:aac-decoder-rate #:aac-decoder-channels #:aac-decoder-reset)
  (:import-from :clairn/media/opus #:make-opus-decoder #:opus-decode-packet
                #:opus-decoder-channels #:opus-decoder-reset)
  (:export #:audio-decoder #:audio-decoder-p #:make-audio-decoder #:audio-decode-packet
           #:audio-decoder-codec #:audio-decoder-rate #:audio-decoder-channels
           #:audio-decoder-reset))
(in-package :clairn/media/audio-decoder)

(defstruct (audio-decoder (:constructor %make-audio-decoder))
  (codec nil)          ; :vorbis :opus :aac
  (state nil)          ; the codec's decoder
  (rate 0)             ; samples per second
  (channels 0))

(defun make-audio-decoder (codec codec-private)
  "A decoder of the audio CODEC (:vorbis, :opus, :aac) with the set-up data
CODEC-PRIVATE; signals MEDIA-ERROR when it cannot be made."
  (multiple-value-bind (state rate channels)
      (case codec
        (:vorbis (let ((d (make-vorbis-decoder codec-private)))
                   (values d (vorbis-decoder-rate d) (vorbis-decoder-channels d))))
        (:aac (let ((d (make-aac-decoder codec-private)))
                (values d (aac-decoder-rate d) (aac-decoder-channels d))))
        ;; (Opus decodes at 48 kHz whatever the OpusHead says the input was)
        (:opus (let ((d (handler-case (make-opus-decoder codec-private)
                          (error () (error 'media-error)))))
                 (values d 48000 (opus-decoder-channels d))))
        (t (error 'media-error)))
    (%make-audio-decoder :codec codec :state state :rate rate :channels channels)))

(defun audio-decode-packet (decoder octets start end)
  "The PCM of the packet in OCTETS from START to END: the channels and the
number of samples (see above)."
  (let ((state (audio-decoder-state decoder)))
    (case (audio-decoder-codec decoder)
      (:vorbis (vorbis-decode-packet state octets start end))
      (:aac (aac-decode-packet state octets start end))
      (:opus (handler-case (opus-decode-packet state octets start end)
               (error () (error 'media-error))))
      (t (error 'media-error)))))

(defun audio-decoder-reset (decoder)
  (let ((state (audio-decoder-state decoder)))
    (case (audio-decoder-codec decoder)
      (:vorbis (vorbis-decoder-reset state))
      (:aac (aac-decoder-reset state))
      (:opus (opus-decoder-reset state))
      (t nil))
    decoder))
