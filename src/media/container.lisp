;;;; What the demuxers find in a media file: the duration, the size and the
;;;; codec of the video track, and where each of its frames is.

(defpackage :clairn/media/container
  (:use :cl :clairn/util)
  (:export #:media #:make-media #:media-p #:media-duration #:media-width #:media-height
           #:media-video-codec #:media-audio-codec #:media-frames #:media-codec-private
           #:media-data #:media-decoder #:media-audio-private #:media-audio-frames
           #:media-audio-data
           #:frame #:make-frame #:frame-time #:frame-offset #:frame-size #:frame-key
           #:frame-index-at #:read-be #:read-ieee-float #:media-error))
(in-package :clairn/media/container)

(define-condition media-error (error) ()
  (:documentation "The media data are not valid (or not supported)."))

(defstruct media
  (duration nil)        ; seconds (a double), or NIL when it is not known
  (width nil)           ; the video track: its size in pixels, or NIL
  (height nil)
  (video-codec nil)     ; :vp8 :vp9 :av1 :avc, another string, or NIL (no video)
  (audio-codec nil)     ; :opus :vorbis :aac :mp3 another string, or NIL (no audio)
  (frames #())          ; the video frames in decoding order (FRAME)
  (codec-private nil)   ; the video codec's set-up data (avcC), octets or NIL
  ;; the audio track: the set-up data of its codec (octets or NIL: for
  ;; Vorbis the three headers in Xiph lacing as Matroska's CodecPrivate, for
  ;; Opus the OpusHead, for AAC the AudioSpecificConfig), its packets in
  ;; decoding order (FRAME, the KEY of each true) and the octets their
  ;; offsets are in (NIL: DATA; an Ogg file's packets are copied out of its
  ;; pages)
  (audio-private nil)
  (audio-frames #())
  (audio-data nil)
  (data nil)            ; the octets of the file
  (decoder nil))        ; the state of the video decoder, made when a frame is wanted

(defstruct frame
  (time 0d0)            ; the presentation time, in seconds
  (offset 0)            ; where its data are in the file
  (size 0)
  (key nil))            ; true for a frame that decodes on its own

(defun read-be (octets start count)
  "The unsigned big-endian integer of COUNT octets at START."
  (let ((n 0))
    (dotimes (i count n)
      (setf n (+ (* n 256) (aref octets (+ start i)))))))

(defun read-ieee-float (octets start count)
  "The IEEE 754 binary32 (COUNT 4) or binary64 (COUNT 8) number at START,
as a double; NIL for a NaN or an infinity."
  (let* ((bits (read-be octets start count))
         (exp-bits (if (= count 4) 8 11))
         (frac-bits (if (= count 4) 23 52))
         (bias (if (= count 4) 127 1023))
         (sign (if (logbitp (+ exp-bits frac-bits) bits) -1d0 1d0))
         (e (ldb (byte exp-bits frac-bits) bits))
         (f (ldb (byte frac-bits 0) bits)))
    (cond ((= e (1- (ash 1 exp-bits))) nil)
          ((zerop e) (* sign (scale-float (coerce f 'double-float) (- 1 bias frac-bits))))
          (t (* sign (scale-float (coerce (+ f (ash 1 frac-bits)) 'double-float)
                                  (- e bias frac-bits)))))))

(defun frame-index-at (media time)
  "The index (in MEDIA-FRAMES) of the frame that shows at TIME (seconds):
the last one, in presentation order, that starts at or before it; NIL when
there are no frames."
  (let ((best nil) (best-time nil))
    (loop for frame across (media-frames media)
          for i from 0
          for start = (frame-time frame)
          do (when (and (<= start (+ time 1d-9))
                        (or (null best-time) (>= start best-time)))
               (setf best i best-time start)))
    (or best (and (plusp (length (media-frames media)))
                  ;; before the first frame: the earliest one
                  (let ((first 0))
                    (loop for frame across (media-frames media)
                          for i from 0
                          do (when (< (frame-time frame)
                                      (frame-time (aref (media-frames media) first)))
                               (setf first i)))
                    first)))))
