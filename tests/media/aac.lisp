;;;; The AAC-LC decoder.  The references (aac-*.ref) are what Chrome's
;;;; WebCodecs AudioDecoder made of the same packets, as 16-bit samples of
;;;; every second frame.  aac-sfx.mp4 is from the WPT (mono, short windows
;;;; and noise substitution); aac-clicks.adts and aac-sweep.adts were made
;;;; with libfdk-aac (stereo: mid/side, intensity, TNS, short windows; the
;;;; clicks also noise substitution).  The noise of PNS is random, so where
;;;; there is some only its level can match: those streams have looser bounds.

(defpackage :clairn-tests/media/aac
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/platform #:read-file-octets)
  (:import-from :clairn/media #:parse-media #:media-audio-codec #:media-audio-private
                #:media-audio-frames #:frame-offset #:frame-size #:frame-time
                #:make-audio-decoder #:audio-decode-packet #:audio-decoder-rate
                #:audio-decoder-channels)
  (:import-from :clairn/media/aac-filterbank #:imdct)
  (:import-from :clairn/media/aac
                #:make-aac-decoder #:aac-error #:parse-audio-specific-config
                #:audio-config-object-type #:audio-config-sample-rate
                #:audio-config-channels #:audio-config-sbr #:audio-config-ps))

(in-package :clairn-tests/media/aac)

(defun data-file (name)
  (read-file-octets (concatenate 'string "tests/data/media/" name)))

(defun adts-stream (octets)
  "The AudioSpecificConfig and the raw packets (start end) of an ADTS stream."
  (let ((packets '()) (config nil) (pos 0))
    (loop while (< (+ pos 7) (length octets))
          do (let* ((h (lambda (i) (aref octets (+ pos i))))
                    (profile (ash (funcall h 2) -6))
                    (index (ldb (byte 4 2) (funcall h 2)))
                    (channels (logior (ash (logand (funcall h 2) 1) 2) (ash (funcall h 3) -6)))
                    (size (logior (ash (logand (funcall h 3) 3) 11) (ash (funcall h 4) 3)
                                  (ash (funcall h 5) -5)))
                    (header (if (logbitp 0 (funcall h 1)) 7 9)))
               (unless config
                 (setf config (make-array 2 :element-type '(unsigned-byte 8)
                                            :initial-contents
                                            (list (logior (ash (1+ profile) 3) (ash index -1))
                                                  (logior (ash (logand index 1) 7)
                                                          (ash channels 3))))))
               (push (list (+ pos header) (+ pos size)) packets)
               (incf pos size)))
    (values config (nreverse packets))))

(defun decode-all (config octets packets)
  "The decoded samples of PACKETS ((start end)...) as one vector a channel,
by the decoder that <audio> uses."
  (let* ((decoder (make-audio-decoder :aac config))
         (channels (audio-decoder-channels decoder))
         (out (loop repeat channels
                    collect (make-array (* 1024 (length packets)) :element-type 'single-float)))
         (pos 0))
    (dolist (p packets)
      (multiple-value-bind (planes count)
          (audio-decode-packet decoder octets (first p) (second p))
        (loop for plane across planes
              for o in out
              do (replace o plane :start1 pos :end2 count))
        (incf pos count)))
    (values out pos decoder)))

(defun compare (out ref channels)
  "The largest difference and the signal to noise ratio (dB) of the decoded
channels OUT against the 16-bit reference REF (every second frame)."
  (let ((worst 0d0) (signal 0d0) (noise 0d0))
    (dotimes (i (floor (length ref) (* 2 channels)))
      (dotimes (c channels)
        (let* ((at (* 2 (+ (* i channels) c)))
               (r (/ (let ((v (logior (aref ref at) (ash (aref ref (1+ at)) 8))))
                       (if (>= v 32768) (- v 65536) v))
                     32768d0))
               (d (abs (- r (aref (nth c out) (* 2 i))))))
          (setf worst (max worst d))
          (incf signal (* r r))
          (incf noise (* d d)))))
    (values worst (if (zerop noise) 1000d0 (* 10 (log (/ signal noise) 10d0))))))

(defun check-against-chrome (out ref channels max-diff min-snr)
  (multiple-value-bind (worst snr) (compare out ref channels)
    (is (<= worst max-diff))
    (is (>= snr min-snr))))

(deftest aac-imdct-matches-the-definition
  ;; 256 outputs of a few coefficients against the sum of the definition
  (let* ((n 256)
         (in (make-array (/ n 2) :element-type 'single-float :initial-element 0f0))
         (out (make-array n :element-type 'single-float :initial-element 0f0)))
    (setf (aref in 0) 1f0 (aref in 5) -0.5f0 (aref in 77) 0.25f0 (aref in 127) 0.125f0)
    (imdct (clairn/media/aac-filterbank::make-imdct-plan n) in 0 out)
    (is (loop for i below n
              always (< (abs (- (aref out i)
                                (loop for k below (/ n 2)
                                      sum (* (aref in k)
                                             (cos (* (/ (* 2 pi) n) (+ i (/ n 4) 0.5d0)
                                                     (+ k 0.5d0)))))))
                        1d-4)))))

(deftest aac-audio-specific-config
  (let ((c (parse-audio-specific-config #(#x12 #x10))))
    (is-equal '(2 44100 2 nil nil)
              (list (audio-config-object-type c) (audio-config-sample-rate c)
                    (audio-config-channels c) (audio-config-sbr c) (audio-config-ps c))))
  ;; HE-AAC (explicit SBR, 24 kHz core of 48 kHz): the core is decoded
  (let ((c (parse-audio-specific-config #(#x2B #x09 #x88 #x00))))
    (is-equal '(2 24000 1 t)
              (list (audio-config-object-type c) (audio-config-sample-rate c)
                    (audio-config-channels c) (audio-config-sbr c))))
  ;; AAC Main is not decoded
  (is (handler-case (progn (make-aac-decoder #(#x0A #x10)) nil)
        (aac-error () t))))

(deftest aac-sfx-mp4-matches-chrome
  (let* ((file (data-file "aac-sfx.mp4"))
         (media (parse-media file))
         (frames (media-audio-frames media)))
    (is-equal :aac (media-audio-codec media))
    (is-equal 10 (length frames))
    ;; the edit list starts at the second packet's time (1024 samples of priming)
    (is (< (abs (+ (frame-time (aref frames 0)) (/ 1024 48000d0))) 1d-6))
    (let ((config (media-audio-private media)))
      (multiple-value-bind (out count decoder)
          (decode-all config file (map 'list (lambda (f)
                                               (list (frame-offset f)
                                                     (+ (frame-offset f) (frame-size f))))
                                       frames))
        (is-equal '(48000 1 10240)
                  (list (audio-decoder-rate decoder) (audio-decoder-channels decoder) count))
        ;; noise in every frame
        (check-against-chrome out (data-file "aac-sfx.ref") 1 2d-3 70d0)))))

(deftest aac-stereo-matches-chrome
  (let ((file (data-file "aac-sweep.adts")))
    (multiple-value-bind (config packets) (adts-stream file)
      (multiple-value-bind (out count decoder) (decode-all config file packets)
        (is-equal '(32000 2 9216)
                  (list (audio-decoder-rate decoder) (audio-decoder-channels decoder) count))
        ;; no noise: as close as the 16 bits of the reference
        (check-against-chrome out (data-file "aac-sweep.ref") 2 1d-4 85d0))))
  (let ((file (data-file "aac-clicks.adts")))
    (multiple-value-bind (config packets) (adts-stream file)
      (let ((out (decode-all config file packets)))
        (check-against-chrome out (data-file "aac-clicks.ref") 2 4d-3 60d0)))))
