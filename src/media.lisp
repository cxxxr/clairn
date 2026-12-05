;;;; Audio and video files: the demuxers (WebM, MP4, Ogg), the video decoders
;;;; and the audio decoders.
;;;; The entry of src/media/, which re-exports the names the other parts use.

(defpackage :clairn/media
  (:use)
  (:import-from :clairn/media/container
                #:media #:media-p #:media-duration #:media-width #:media-height
                #:media-video-codec #:media-audio-codec #:media-frames #:media-codec-private
                #:media-data #:media-decoder #:media-audio-private #:media-audio-frames
                #:media-audio-data
                #:frame-time #:frame-key #:frame-offset #:frame-size #:frame-index-at)
  (:import-from :clairn/media/demux #:parse-media)
  (:import-from :clairn/media/vp8 #:make-vp8-decoder #:vp8-decode-frame #:vp8-key-frame-size
                #:+vp8-max-pixels+)
  (:import-from :clairn/media/vp9 #:make-vp9-decoder #:vp9-decode-frame #:vp9-key-frame-size
                #:+vp9-max-pixels+)
  (:import-from :clairn/media/av1 #:make-av1-decoder #:av1-decode-frame)
  (:import-from :clairn/media/audio-decoder #:audio-decoder #:audio-decoder-p #:make-audio-decoder
                #:audio-decode-packet #:audio-decoder-codec #:audio-decoder-rate
                #:audio-decoder-channels #:audio-decoder-reset)
  (:import-from :clairn/media/h264 #:make-h264-decoder #:h264-decode-frame #:h264-take-output
                #:h264-error #:+h264-max-pixels+)
  (:export #:media #:media-p #:media-duration #:media-width #:media-height
           #:media-video-codec #:media-audio-codec #:media-frames #:media-codec-private
           #:media-data #:media-decoder #:media-audio-private #:media-audio-frames
           #:media-audio-data
           #:frame-time #:frame-key #:frame-offset #:frame-size #:frame-index-at
           #:parse-media
           #:make-vp8-decoder #:vp8-decode-frame #:vp8-key-frame-size #:+vp8-max-pixels+
           #:make-vp9-decoder #:vp9-decode-frame #:vp9-key-frame-size #:+vp9-max-pixels+
           #:make-av1-decoder #:av1-decode-frame
           #:audio-decoder #:audio-decoder-p #:make-audio-decoder #:audio-decode-packet
           #:audio-decoder-codec #:audio-decoder-rate #:audio-decoder-channels
           #:audio-decoder-reset
           #:make-h264-decoder #:h264-decode-frame #:h264-take-output #:h264-error
           #:+h264-max-pixels+))
