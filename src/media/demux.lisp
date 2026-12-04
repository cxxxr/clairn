;;;; Which demuxer reads a media file.

(defpackage :clairn/media/demux
  (:use :cl :clairn/util)
  (:import-from :clairn/media/container #:media-error)
  (:import-from :clairn/media/webm #:webm-p #:parse-webm)
  (:import-from :clairn/media/mp4 #:mp4-p #:parse-mp4)
  (:import-from :clairn/media/audio
                #:ogg-p #:parse-ogg #:mp3-p #:parse-mp3 #:wav-p #:parse-wav)
  (:export #:parse-media))
(in-package :clairn/media/demux)

(defun parse-media (octets)
  "The MEDIA of the file OCTETS (WebM, MP4, Ogg, WAV or MP3), or NIL when it is neither or
is not valid."
  (handler-case
      (cond ((webm-p octets) (parse-webm octets))
            ((mp4-p octets) (parse-mp4 octets))
            ((ogg-p octets) (parse-ogg octets))
            ((wav-p octets) (parse-wav octets))
            ((mp3-p octets) (parse-mp3 octets))
            (t nil))
    (media-error () nil)
    ;; (an index out of the octets of a broken file)
    (error () nil)))
