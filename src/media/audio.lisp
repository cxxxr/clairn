;;;; The audio files: Ogg (Vorbis, Opus), MP3 and WAV.  What the media
;;;; element needs of them: the codec and the duration, and the packets of
;;;; an Ogg stream for its decoder.

(defpackage :clairn/media/audio
  (:use :cl :clairn/util)
  (:import-from :clairn/media/container #:make-media #:make-frame #:read-be #:media-error)
  (:import-from :clairn/media/vorbis #:make-vorbis-decoder #:vorbis-packet-samples)
  (:export #:ogg-p #:parse-ogg #:mp3-p #:parse-mp3 #:wav-p #:parse-wav #:xiph-lace
           #:opus-packet-samples))
(in-package :clairn/media/audio)

(defun read-le (octets start count)
  "The unsigned little-endian integer of COUNT octets at START."
  (let ((n 0))
    (loop for i from (1- count) downto 0
          do (setf n (+ (* n 256) (aref octets (+ start i)))))
    n))

(defun octets-match-p (octets start string)
  (and (<= (+ start (length string)) (length octets))
       (loop for i from 0 below (length string)
             always (= (aref octets (+ start i)) (char-code (char string i))))))

;;; ---- Ogg

(defun ogg-p (octets) (octets-match-p octets 0 "OggS"))

(defun join-octets (vectors)
  "One octet vector of the octet vectors VECTORS one after another."
  (let ((result (make-octets (loop for v in vectors sum (length v)))) (pos 0))
    (dolist (v vectors result)
      (replace result v :start1 pos)
      (incf pos (length v)))))

(defun ogg-packets (octets serial)
  "The packets of the logical stream SERIAL of the Ogg file OCTETS, in
order, as octet vectors (a packet may go on over several pages); a packet
cut short at the end of the file is dropped."
  (let ((end (length octets)) (pos 0) (packets '()) (partial '()))
    (loop while (and (<= (+ pos 27) end) (octets-match-p octets pos "OggS"))
          do (let* ((segments (aref octets (+ pos 26)))
                    (data (+ pos 27 segments))
                    (mine (= (read-le octets (+ pos 14) 4) serial)))
               (when (> data end) (return))
               (when (and mine (not (logbitp 0 (aref octets (+ pos 5)))))
                 ;; (not a continued packet: drop what a lost page left)
                 (setf partial '()))
               (dotimes (i segments)
                 (let* ((size (aref octets (+ pos 27 i)))
                        (stop (min end (+ data size))))
                   (when mine
                     (push (subseq octets data stop) partial)
                     (when (< size 255)
                       (push (join-octets (reverse partial)) packets)
                       (setf partial '())))
                   (setf data stop)))
               (setf pos data)))
    (nreverse packets)))

(defun xiph-lace (packets)
  "The octets of PACKETS (octet vectors) in Xiph lacing: as Matroska's
CodecPrivate of Vorbis."
  (let ((head (list (1- (length packets)))))
    (dolist (p (butlast packets))
      (let ((size (length p)))
        (loop while (>= size 255) do (push 255 head) (decf size 255))
        (push size head)))
    (join-octets (cons (coerce (reverse head) 'octets) packets))))

(defun opus-packet-samples (octets start end)
  "The samples (at 48 kHz) of the Opus packet in OCTETS from START to END
(RFC 6716, 3.1)."
  (if (>= start end)
      0
      (let* ((toc (aref octets start))
             (config (ash toc -3))
             (frame (cond ((< config 12) (aref #(480 960 1920 2880) (mod config 4)))
                          ((< config 16) (aref #(480 960) (mod config 2)))
                          (t (aref #(120 240 480 960) (mod config 4)))))
             (frames (case (logand toc 3)
                       (0 1) ((1 2) 2)
                       (t (if (< (1+ start) end) (logand (aref octets (1+ start)) 63) 0)))))
        (* frame frames))))

(defun audio-track (codec packets rate pre-skip)
  "The set-up data, the frames and the octets of the packets of the stream
of CODEC (:vorbis or :opus) whose packets are PACKETS."
  (let* ((private (case codec
                    (:vorbis (and (>= (length packets) 3) (xiph-lace (subseq packets 0 3))))
                    (:opus (first packets))))
         (audio (nthcdr (if (eq codec :vorbis) 3 2) packets))
         (data (join-octets audio))
         (vorbis (and (eq codec :vorbis) private
                      (handler-case (make-vorbis-decoder private) (media-error () nil))))
         (frames '()) (offset 0) (samples (- pre-skip)) (previous nil))
    (dolist (p audio)
      (let ((size (length p)))
        (push (make-frame :time (/ (max 0 samples) (coerce rate 'double-float))
                          :offset offset :size size :key t)
              frames)
        (case codec
          (:vorbis (when vorbis
                     (multiple-value-bind (n count)
                         (vorbis-packet-samples vorbis data offset (+ offset size) previous)
                       (when n (setf previous n) (incf samples count)))))
          (:opus (incf samples (opus-packet-samples data offset (+ offset size)))))
        (incf offset size)))
    (values private (coerce (nreverse frames) 'simple-vector) data)))

(defun parse-ogg (octets)
  "The MEDIA of the Ogg file OCTETS: the codec of its first stream, its
duration from the granule position of the last page of that stream, and its
packets."
  (let ((end (length octets)) (pos 0) (serial nil) (codec nil) (rate nil)
        (pre-skip 0) (granule nil))
    (loop while (and (<= (+ pos 27) end) (octets-match-p octets pos "OggS"))
          do (let* ((segments (aref octets (+ pos 26)))
                    (data (+ pos 27 segments))
                    (size (loop for i from 0 below segments
                                sum (if (< (+ pos 27 i) end) (aref octets (+ pos 27 i)) 0)))
                    (page-serial (read-le octets (+ pos 14) 4))
                    (page-granule (read-le octets (+ pos 6) 8)))
               (when (> data end) (return))
               (cond ((null serial)
                      (setf serial page-serial)
                      (cond ((octets-match-p octets (+ data 1) "vorbis")
                             (setf codec :vorbis rate (read-le octets (+ data 12) 4)))
                            ((octets-match-p octets data "OpusHead")
                             (setf codec :opus rate 48000
                                   pre-skip (read-le octets (+ data 10) 2)))
                            ((octets-match-p octets data "fLaC")
                             (setf codec :flac))
                            (t (error 'media-error))))
                     ((and (= page-serial serial) (/= page-granule (1- (ash 1 64))))
                      (setf granule page-granule)))
               (setf pos (+ data size))))
    (unless codec (error 'media-error))
    (multiple-value-bind (private frames data)
        (if (member codec '(:vorbis :opus))
            (audio-track codec (ogg-packets octets serial) rate pre-skip)
            (values nil #() nil))
      (make-media :audio-codec codec
                  :duration (and granule rate (plusp rate)
                                 (/ (max 0 (- granule pre-skip)) (coerce rate 'double-float)))
                  :data octets
                  :audio-private private :audio-frames frames :audio-data data))))

;;; ---- MP3

(defun id3-end (octets)
  "The position after the ID3v2 tag at the start of OCTETS, or 0."
  (if (and (octets-match-p octets 0 "ID3") (>= (length octets) 10))
      (+ 10 (logior (ash (logand (aref octets 6) 127) 21) (ash (logand (aref octets 7) 127) 14)
                    (ash (logand (aref octets 8) 127) 7) (logand (aref octets 9) 127))
         (if (logbitp 4 (aref octets 5)) 10 0))
      0))

(defparameter +mp3-bitrates+
  ;; kbit/s by [version 1 or 2] [layer 1 2 3] [index]
  #(#(#(0 32 64 96 128 160 192 224 256 288 320 352 384 416 448)
      #(0 32 48 56 64 80 96 112 128 160 192 224 256 320 384)
      #(0 32 40 48 56 64 80 96 112 128 160 192 224 256 320))
    #(#(0 32 48 56 64 80 96 112 128 144 160 176 192 224 256)
      #(0 8 16 24 32 40 48 56 64 80 96 112 128 144 160)
      #(0 8 16 24 32 40 48 56 64 80 96 112 128 144 160))))

(defun mp3-frame (octets pos)
  "The size of the MPEG audio frame at POS and its samples, or NIL."
  (when (<= (+ pos 4) (length octets))
    (let ((h (read-be octets pos 4)))
      (when (= (ldb (byte 11 21) h) #x7FF)
        (let ((version (ldb (byte 2 19) h))     ; 3: MPEG 1, 2: MPEG 2, 0: MPEG 2.5
              (layer (- 4 (ldb (byte 2 17) h))) ; 1 2 3
              (index (ldb (byte 4 12) h))
              (rate-index (ldb (byte 2 10) h))
              (padding (ldb (byte 1 9) h)))
          (when (and (/= version 1) (<= 1 layer 3) (< 0 index 15) (< rate-index 3))
            (let* ((v1 (= version 3))
                   (bitrate (* 1000 (aref (aref (aref +mp3-bitrates+ (if v1 0 1)) (1- layer)) index)))
                   (rate (/ (aref #(44100 48000 32000) rate-index) (case version (3 1) (2 2) (t 4))))
                   (samples (cond ((= layer 1) 384) ((or (= layer 2) v1) 1152) (t 576)))
                   (size (if (= layer 1)
                             (* 4 (+ (floor (* 12 bitrate) rate) padding))
                             (+ (floor (* (/ samples 8) bitrate) rate) padding))))
              (and (> size 4) (values size samples rate)))))))))

(defun mp3-p (octets)
  (or (octets-match-p octets 0 "ID3")
      (and (mp3-frame octets 0) t)))

(defun parse-mp3 (octets)
  "The MEDIA of the MP3 file OCTETS; the duration counts its frames."
  (let ((pos (id3-end octets)) (end (length octets)) (samples 0) (rate nil))
    ;; (some junk before the first frame)
    (loop while (and (< pos (- end 4)) (null (mp3-frame octets pos)))
          do (incf pos))
    (multiple-value-bind (size count frame-rate) (mp3-frame octets pos)
      (let ((xing (and size (loop for p from (+ pos 4) below (min (+ pos size) (- end 12))
                                  when (or (octets-match-p octets p "Xing")
                                           (octets-match-p octets p "Info"))
                                    return p))))
        (when (and xing (logbitp 0 (read-be octets (+ xing 4) 4)))
          ;; the first frame tells how many follow, and the LAME tag after it
          ;; how many samples the encoder added at the start and the end
          (let* ((frames (read-be octets (+ xing 8) 4))
                 (lame (loop for p from xing below (min (+ pos size) (- end 24))
                             when (octets-match-p octets p "LAME") return p))
                 (total (* frames count))
                 (padding (if lame
                              (+ (ash (aref octets (+ lame 21)) 4)
                                 (ash (aref octets (+ lame 22)) -4)
                                 (ash (logand (aref octets (+ lame 22)) 15) 8)
                                 (aref octets (+ lame 23)))
                              0)))
            (return-from parse-mp3
              (make-media :audio-codec :mp3
                          :duration (/ (if (< padding (floor total 2)) (- total padding) total)
                                       (coerce frame-rate 'double-float))
                          :data octets))))))
    (loop
      (multiple-value-bind (size count frame-rate) (mp3-frame octets pos)
        (unless size (return))
        (setf rate (or rate frame-rate))
        (incf samples count)
        (incf pos size)))
    (unless rate (error 'media-error))
    (make-media :audio-codec :mp3 :duration (/ samples (coerce rate 'double-float))
                :data octets)))

;;; ---- WAV

(defun wav-p (octets)
  (and (octets-match-p octets 0 "RIFF") (octets-match-p octets 8 "WAVE")))

(defun parse-wav (octets)
  (let ((pos 12) (end (length octets)) (byte-rate nil) (data-size nil))
    (loop while (<= (+ pos 8) end)
          do (let ((size (read-le octets (+ pos 4) 4)))
               (cond ((octets-match-p octets pos "fmt ")
                      (setf byte-rate (read-le octets (+ pos 16) 4)))
                     ((octets-match-p octets pos "data")
                      (setf data-size (min size (- end pos 8)))))
               (setf pos (+ pos 8 size (logand size 1)))))
    (unless byte-rate (error 'media-error))
    (make-media :audio-codec :pcm
                :duration (and data-size (plusp byte-rate)
                               (/ data-size (coerce byte-rate 'double-float)))
                :data octets)))
