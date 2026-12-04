;;;; The demuxers against the files of tests/data/media/ (from WPT's media/).
;;;; The durations and sizes are what Chrome reports for them.

(defpackage :clairn-tests/media/demux
  (:use :cl :clairn.util :clairn.test)
  (:import-from :clairn/media #:frame-index-at #:frame-key #:frame-time #:media-audio-codec
                             #:media-duration #:media-frames #:media-height #:media-video-codec
                             #:media-width #:parse-media)
  (:import-from :clairn/platform #:read-file-octets)
  (:export #:media-file))
(in-package :clairn-tests/media/demux)

(defun media-file (name)
  (parse-media (read-file-octets (concatenate 'string "tests/data/media/" name))))

(defun near (a b) (and a b (< (abs (- a b)) 1d-3)))

(deftest webm-metadata
  (let ((m (media-file "rgb100.webm")))
    (is (near 0.6d0 (media-duration m)))
    (is-equal '(100 100 :vp8 nil)
              (list (media-width m) (media-height m) (media-video-codec m) (media-audio-codec m)))
    (is-equal 3 (length (media-frames m)))
    (is (every #'frame-key (media-frames m))))
  (let ((m (media-file "2x2-green.webm")))
    (is (near 0.096d0 (media-duration m)))
    (is-equal '(2 2 :vp8 :opus)
              (list (media-width m) (media-height m) (media-video-codec m) (media-audio-codec m))))
  (let ((m (media-file "white.webm")))
    (is (near 10d0 (media-duration m)))
    (is-equal '(320 240) (list (media-width m) (media-height m)))))

(deftest webm-without-duration
  ;; no Duration in the Info: Chrome says Infinity
  (let ((m (media-file "400x300-red-resize-200x150-green.webm")))
    (is-equal nil (media-duration m))
    (is-equal '(400 300) (list (media-width m) (media-height m)))
    (is-equal 119 (length (media-frames m)))
    (is (near 1.968d0 (frame-time (aref (media-frames m) 118))))))

(deftest mp4-metadata
  (let ((m (media-file "400x300-red-resize-200x150-green.mp4")))
    (is (near 1.964d0 (media-duration m)))
    (is-equal '(400 300 :avc nil)
              (list (media-width m) (media-height m) (media-video-codec m) (media-audio-codec m)))
    (is-equal 119 (length (media-frames m)))
    (is (frame-key (aref (media-frames m) 0))))
  ;; the edit lists: Chrome's 0.156009, not the movie header's 0.182
  (let ((m (media-file "2x2-green.mp4")))
    (is (near 0.156d0 (media-duration m)))
    (is-equal '(2 2 :avc :aac)
              (list (media-width m) (media-height m) (media-video-codec m) (media-audio-codec m)))))

(deftest media-frame-at-time
  (let ((m (media-file "rgb100.webm")))
    ;; the frames at 0, 0.2 and 0.4
    (is-equal 0 (frame-index-at m 0d0))
    (is-equal 0 (frame-index-at m 0.19d0))
    (is-equal 1 (frame-index-at m 0.2d0))
    (is-equal 2 (frame-index-at m 0.59d0))))

(deftest media-not-media
  (is-equal nil (parse-media (make-array 10 :element-type '(unsigned-byte 8)
                                            :initial-element 0)))
  (is-equal nil (parse-media (make-array 0 :element-type '(unsigned-byte 8))))
  ;; a file cut short reads as far as it goes
  (let* ((octets (read-file-octets "tests/data/media/white.webm"))
         (m (parse-media (subseq octets 0 (floor (length octets) 2)))))
    (is-equal 320 (and m (media-width m)))
    (is (< 0 (length (media-frames m)) 300))))

(deftest audio-metadata
  ;; Chrome: 5.000227 (the frames the Xing header counts, less the LAME
  ;; tag's padding) and 5.011837 (Clairn: the last granule position, 5.000227)
  (let ((m (media-file "sound_5.mp3")))
    (is (near 5.000227d0 (media-duration m)))
    (is-equal '(nil :mp3) (list (media-video-codec m) (media-audio-codec m))))
  (let ((m (media-file "sound_5.oga")))
    (is (< 4.99d0 (media-duration m) 5.02d0))
    (is-equal :vorbis (media-audio-codec m))))
