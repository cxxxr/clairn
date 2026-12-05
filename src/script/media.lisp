;;;; <video> and <audio>: the natives under the media elements of the prelude
;;;; (HTMLMediaElement's state, events and clock are there).  The media data
;;;; are parsed here (clairn/media) and kept on the element, where layout
;;;; finds the size of the video and paint the frame to show.  The sound is
;;;; decoded here too and queued on an output of the platform, a little
;;;; ahead of what it plays; the prelude's clock follows what it played.

(defpackage :clairn/script/media
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host-invalidate #:window-helpers #:window-host)
  (:import-from :clairn/script/binding #:call-reporting #:js-list #:unwrap-node #:wrap)
  (:import-from :clairn/script/node #:in-main-document-p #:media-connected #:media-element-p
                #:media-hook)
  (:import-from :clairn/script/window #:defnative)
  (:import-from :clairn/dom #:element #:element-local-name #:element-namespace #:element-p
                #:get-attribute #:intern-name #:node #:node-parent #:node-plist)
  (:import-from :clairn/js #:callable-p #:js-array-to-list #:js-number #:lisp-string #:property)
  (:import-from :clairn/css)
  (:import-from :clairn/media)
  (:import-from :clairn/platform)
  (:export #:element-video-image #:*play-sound*))
(in-package :clairn/script/media)

(defun media-changed (element kind)
  "Layout (KIND :image) or paint (:paint) is to look at ELEMENT again."
  (when (in-main-document-p element)
    (funcall (host-invalidate (window-host *window*)) kind element)))

(defun media-element-p (node)
  (and (element-p node) (eq (element-namespace node) :html)
       (let ((name (element-local-name node)))
         (or (eq name (load-time-value (intern-name "video")))
             (eq name (load-time-value (intern-name "audio")))))))

(defun media-hook (name element &optional other)
  "Tell the media element ELEMENT what the DOM did to it (the helper NAME of
the prelude, with the node OTHER too when given); nothing while no script
runs in the window."
  (let ((helpers (and *window* (window-helpers *window*))))
    (when (and helpers (not (eq helpers :undefined)))
      (let ((function (property helpers name)))
        (when (callable-p function)
          (if other
              (call-reporting function :undefined (wrap element) (wrap other))
              (call-reporting function :undefined (wrap element))))))))

(defun media-connected (node)
  "NODE was inserted into the document: a media element with a src
attribute starts loading, a <source> element gives its parent media
element another resource to try, and a <track> element adds its text track
to those of its parent media element."
  (cond ((media-element-p node) (media-hook "mediaConnected" node))
        ((and (eq (element-local-name node) (load-time-value (intern-name "source")))
              (media-element-p (node-parent node)))
         (media-hook "mediaSourceInserted" (node-parent node)))
        ((and (eq (element-local-name node) (load-time-value (intern-name "track")))
              (media-element-p (node-parent node)))
         (media-hook "trackInserted" node))))

(defnative "mediaParse" (node bytes &optional (tainted :bool))
  ;; TAINTED: the response was opaque (HTML: the media data are not
  ;; CORS-same-origin, and taint the canvases a frame is drawn on).
  ;; -> [duration (-1: not known, an endless stream), video width, video
  ;;     height, has video, has audio], or null when the data are not media
  ;;     that Clairn reads
  (let* ((element (unwrap-node node))
         (octets (clairn/js:buffer-source-bytes bytes))
         (media (and element octets (clairn/media:parse-media octets))))
    (cond
      ((null media) :null)
      (t
       (let ((width (clairn/media:media-width media))
             (height (clairn/media:media-height media))
             (video (and (clairn/media:media-video-codec media) t)))
         (setf (getf (node-plist element) :media) media
               (getf (node-plist element) :media-time) 0d0
               ;; (the controls show it)
               (getf (node-plist element) :media-duration) (clairn/media:media-duration media))
         (remf (node-plist element) :video-frame)
         (setf (getf (node-plist element) :image-tainted) tainted)
         (when (and video width height)
           (setf (getf (node-plist element) :video-size) (cons width height))
           (media-changed element :image))
         (js-list (list (js-number (or (clairn/media:media-duration media) -1))
                        (js-number (if video (or width 0) 0))
                        (js-number (if video (or height 0) 0))
                        video
                        (and (clairn/media:media-audio-codec media) t))))))))

(defnative "mediaForget" (node)
  ;; the element has no media data any more (the load algorithm runs again)
  (let ((element (unwrap-node node)))
    (when element
      (let ((had-size (getf (node-plist element) :video-size)))
        (remf (node-plist element) :media)
        (remf (node-plist element) :media-duration)
        (remf (node-plist element) :video-size)
        (remf (node-plist element) :media-time)
        (remf (node-plist element) :video-frame)
        (stop-sound element)
        (setf (getf (node-plist element) :show-poster) t)
        (when had-size (media-changed element :image))))
    :undefined))

(defun video-size-at (media time)
  "The size of the video of MEDIA at TIME (seconds), as (width . height):
the size its key frame before the frame at TIME says (a VP8 or VP9 stream may
change its size at a key frame), else the size of the track; NIL when
MEDIA has no video."
  (when (clairn/media:media-video-codec media)
    (let* ((frames (clairn/media:media-frames media))
           (index (clairn/media:frame-index-at media time))
           (key (and index
                     (member (clairn/media:media-video-codec media) '(:vp8 :vp9))
                     (loop for i downfrom index to 0
                           when (clairn/media:frame-key (aref frames i)) return i))))
      (multiple-value-bind (width height)
          (and key
               (let ((frame (aref frames key)))
                 (funcall (if (eq (clairn/media:media-video-codec media) :vp9)
                              #'clairn/media:vp9-key-frame-size
                              #'clairn/media:vp8-key-frame-size)
                  (clairn/media:media-data media)
                  :start (clairn/media:frame-offset frame)
                  :end (+ (clairn/media:frame-offset frame) (clairn/media:frame-size frame)))))
        (if width
            (cons width height)
            (let ((width (clairn/media:media-width media))
                  (height (clairn/media:media-height media)))
              (and width height (cons width height))))))))

(defnative "mediaShow" (node (time :num) (poster :bool))
  ;; the frame at TIME (seconds) is the one to paint, or the poster frame
  ;; while POSTER is true.  -> the size of the video at TIME, [width,
  ;; height] (it changes where a key frame of another size starts), or null
  (let ((element (unwrap-node node)))
    (when element
      (let ((plist (node-plist element)))
        (unless (and (eql (getf plist :media-time) time)
                     (eq (getf plist :show-poster) poster))
          (setf (getf (node-plist element) :media-time) time
                (getf (node-plist element) :show-poster) poster)
          (media-changed element :paint)
          (let* ((media (getf plist :media))
                 (size (and media (video-size-at media time))))
            (when (and size (plusp (car size)) (plusp (cdr size))
                       (not (equal size (getf plist :video-size))))
              (setf (getf (node-plist element) :video-size) size)
              (media-changed element :image)))))
      (let ((size (and (getf (node-plist element) :media)
                       (getf (node-plist element) :video-size))))
        (if size
            (js-list (list (js-number (car size)) (js-number (cdr size))))
            :null)))))

(defun one-p (value) (and (realp value) (= value 1)))

(defun cue-color (value)
  "The color of the CSS text VALUE as (r g b a), or NIL."
  (let ((values (clairn/css:strip-ws
                 (clairn/css:component-values-from-string (lisp-string value)))))
    (and values (null (cdr values))
         (let ((color (clairn/css:light-color
                       (handler-case (clairn/css:parse-color (first values)) (error () nil)))))
           (and (typep color 'clairn/css:color)
                (list (clairn/css:color-r color) (clairn/css:color-g color)
                      (clairn/css:color-b color) (coerce (clairn/css:color-a color) 'double-float)))))))

(defnative "mediaCues" (node cues)
  ;; the cues to show over the video NODE now (as the prelude's
  ;; cueRendering makes them): kept for paint as (runs left width align
  ;; placement line line-align vertical region region-width lines anchor-x anchor-y
  ;; viewport-x viewport-y scroll), the numbers double-floats, each run
  ;; (text color background bold italic underline ruby-text)
  (let ((element (unwrap-node node))
        (list (mapcar (lambda (cue)
                        (destructuring-bind (runs &rest numbers) (js-array-to-list cue)
                          (cons (mapcar (lambda (run)
                                          (destructuring-bind (text color back bold italic underline ruby)
                                              (js-array-to-list run)
                                            (list (lisp-string text) (cue-color color)
                                                  (cue-color back) (one-p bold) (one-p italic)
                                                  (one-p underline) (lisp-string ruby))))
                                        (js-array-to-list runs))
                                (mapcar (lambda (n) (if (realp n) (coerce n 'double-float) 0d0))
                                        numbers))))
                      (js-array-to-list cues))))
    (when (and element (not (equal list (getf (node-plist element) :cues))))
      (setf (getf (node-plist element) :cues) list)
      (media-changed element :paint))
    :undefined))

;;; ---- the sound

(defvar *play-sound* t
  "False: media play silently (their clock is the wall clock), as when
there is no audio device.  The tests set it.")

(defconstant +sound-ahead+ 0.5d0
  "How far (seconds) the PCM queued on the output goes ahead of what it plays.")

(defstruct (sound (:constructor %make-sound))
  media decoder output
  (rate 1 :type fixnum)
  ;; the packet to decode next (an index of MEDIA-AUDIO-FRAMES)
  (next 0 :type index)
  ;; the position (seconds) of the first sample queued, and the samples
  ;; (of each channel) queued since
  (start 0d0)
  (written 0)
  ;; the samples still to drop before the position the sound starts at
  ;; (NIL: not known before the first samples come)
  (skip nil))

(defun sound-packet-before (media time)
  "The index of the last audio packet of MEDIA that starts at or before TIME."
  (let ((frames (clairn/media:media-audio-frames media)))
    (loop with found = 0
          for i from 0 below (length frames)
          while (<= (clairn/media:frame-time (aref frames i)) time)
          do (setf found i)
          finally (return found))))

(defun fill-sound (sound)
  "Decode and queue packets until the output has +SOUND-AHEAD+ seconds to
play, or the packets run out."
  (let* ((media (sound-media sound))
         (frames (clairn/media:media-audio-frames media))
         (data (or (clairn/media:media-audio-data media) (clairn/media:media-data media)))
         (output (sound-output sound))
         (rate (sound-rate sound)))
    (loop while (and (< (sound-next sound) (length frames))
                     (< (clairn/platform:audio-output-queued output) (* rate +sound-ahead+)))
          do (let* ((frame (aref frames (sound-next sound)))
                    (start (clairn/media:frame-offset frame)))
               (incf (sound-next sound))
               (multiple-value-bind (pcm count)
                   (clairn/media:audio-decode-packet (sound-decoder sound) data start
                                                     (+ start (clairn/media:frame-size frame)))
                 (when (plusp count)
                   (unless (sound-skip sound)
                     ;; the first samples: those of this packet's time
                     (let ((skip (round (* (- (sound-start sound) (clairn/media:frame-time frame))
                                           rate))))
                       (setf (sound-skip sound) (max skip 0))
                       (when (minusp skip)
                         (setf (sound-start sound) (clairn/media:frame-time frame)))))
                   (let ((drop (min count (sound-skip sound))))
                     (decf (sound-skip sound) drop)
                     (when (< drop count)
                       (clairn/platform:audio-output-write
                        output
                        (if (zerop drop)
                            pcm
                            (map 'vector (lambda (v) (subseq v drop count)) pcm))
                        (- count drop))
                       (incf (sound-written sound) (- count drop))))))))))

(defun stop-sound (element)
  (let ((sound (getf (node-plist element) :sound)))
    (when sound
      (remf (node-plist element) :sound)
      (clairn/platform:close-audio-output (sound-output sound)))))

(defun start-sound (element time gain)
  "Play the sound of ELEMENT's media from TIME (seconds) at GAIN; NIL when
it cannot be played (no sound, a codec Clairn does not decode, no output)."
  (stop-sound element)
  (let ((media (getf (node-plist element) :media)))
    (when (and *play-sound* media (clairn/media:media-audio-codec media)
               (plusp (length (clairn/media:media-audio-frames media))))
      (let ((decoder (handler-case
                         (clairn/media:make-audio-decoder (clairn/media:media-audio-codec media)
                                                          (clairn/media:media-audio-private media))
                       (error () nil))))
        (when decoder
          (let ((output (clairn/platform:open-audio-output
                         (clairn/media:audio-decoder-rate decoder)
                         (clairn/media:audio-decoder-channels decoder))))
            (when output
              (clairn/platform:set-audio-output-gain output gain)
              (let ((sound (%make-sound
                            :media media :decoder decoder :output output
                            :rate (clairn/media:audio-decoder-rate decoder)
                            ;; (from the packet before: a packet decoded first
                            ;; gives no samples, only the overlap of the next)
                            :next (max 0 (1- (sound-packet-before media time)))
                            :start time)))
                ;; from a packet after the first: as after a seek (Opus
                ;; would otherwise drop its pre-skip from that packet)
                (when (plusp (sound-next sound)) (clairn/media:audio-decoder-reset decoder))
                (setf (getf (node-plist element) :sound) sound)
                (if (handler-case (progn (fill-sound sound) t) (error () nil))
                    t
                    (progn (stop-sound element) nil))))))))))

(defun sound-position (sound)
  "The position (seconds) of what the output of SOUND plays now; NIL when
it has played all."
  (let ((queued (clairn/platform:audio-output-queued (sound-output sound))))
    (unless (and (zerop queued)
                 (>= (sound-next sound) (length (clairn/media:media-audio-frames (sound-media sound)))))
      (+ (sound-start sound) (/ (- (sound-written sound) queued) (sound-rate sound) 1d0)))))

(defnative "mediaAudioStart" (node (time :num) (gain :num))
  ;; play the sound from TIME at GAIN: -> true, or false when there is none
  (let ((element (unwrap-node node)))
    (and element (start-sound element time gain))))

(defnative "mediaAudioPump" (node)
  ;; queue more of the sound: -> the position it plays at, or -1 when it
  ;; has played all (or failed)
  (let* ((element (unwrap-node node))
         (sound (and element (getf (node-plist element) :sound)))
         (position (and sound
                        (handler-case (progn (fill-sound sound) (sound-position sound))
                          (error () nil)))))
    (js-number (or position -1))))

(defnative "mediaAudioGain" (node (gain :num))
  (let* ((element (unwrap-node node))
         (sound (and element (getf (node-plist element) :sound))))
    (when sound
      (clairn/platform:set-audio-output-gain (sound-output sound) gain))
    :undefined))

(defnative "mediaAudioStop" (node)
  (let ((element (unwrap-node node)))
    (when element (stop-sound element))
    :undefined))

;;; ---- the frame to paint

(defun decode-video-frames (media from to)
  "Decode the frames FROM to TO (indexes of MEDIA-FRAMES) with MEDIA's
decoder; the RGBA octets, width and height of the last, or NIL."
  (let ((frames (clairn/media:media-frames media))
        (data (clairn/media:media-data media))
        (decoder (car (clairn/media:media-decoder media)))
        rgba width height)
    (loop for i from from to to
          do (let ((frame (aref frames i)))
               (multiple-value-setq (rgba width height)
                 (funcall (case (clairn/media:media-video-codec media)
                            (:vp9 #'clairn/media:vp9-decode-frame)
                            (:av1 #'clairn/media:av1-decode-frame)
                            (:avc #'clairn/media:h264-decode-frame)
                            (t #'clairn/media:vp8-decode-frame))
                          decoder data :start (clairn/media:frame-offset frame)
                                       :end (+ (clairn/media:frame-offset frame)
                                               (clairn/media:frame-size frame))))
               (setf (cdr (clairn/media:media-decoder media)) i)))
    (and rgba (values rgba width height))))

(defun video-frame-octets (media index)
  "The RGBA octets, width and height of the frame INDEX of MEDIA, decoded
from the key frame before it (or on from the frame decoded last)."
  (let* ((frames (clairn/media:media-frames media))
         (state (clairn/media:media-decoder media))
         (start (loop for i downfrom index to 0
                      when (clairn/media:frame-key (aref frames i)) return i)))
    (when start
      (if (and state (cdr state) (<= start (cdr state)) (< (cdr state) index))
          ;; on from the frame decoded last (no key frame between)
          (decode-video-frames media (1+ (cdr state)) index)
          (progn
            (setf (clairn/media:media-decoder media)
                  (cons (case (clairn/media:media-video-codec media)
                          (:vp9 (clairn/media:make-vp9-decoder))
                          (:av1 (clairn/media:make-av1-decoder))
                          (:avc (clairn/media:make-h264-decoder
                                 (clairn/media:media-codec-private media)))
                          (t (clairn/media:make-vp8-decoder)))
                        nil))
            (decode-video-frames media start index))))))

(defun element-video-image (element &key current-frame)
  "For the painter: the platform image of the frame the <video> ELEMENT
shows (at its current position), or NIL (the poster frame shows, or the
frames are not decoded).  CURRENT-FRAME: that of the current position even
while the poster shows (drawImage)."
  (let* ((plist (node-plist element))
         (media (getf plist :media)))
    (when (and media (member (clairn/media:media-video-codec media) '(:vp8 :vp9 :av1 :avc))
               (or current-frame
                   (not (getf plist :show-poster t))
                   (null (get-attribute element "poster"))))
      (let ((index (clairn/media:frame-index-at media (getf plist :media-time 0d0)))
            (cached (getf plist :video-frame)))
        (cond
          ((null index) nil)
          ((and cached (eql (car cached) index)) (cdr cached))
          (t
           (let ((image (handler-case
                            (multiple-value-bind (rgba width height) (video-frame-octets media index)
                              (and rgba (clairn/platform:make-image-from-rgba width height rgba)))
                          (error ()
                            (setf (clairn/media:media-decoder media) nil)
                            nil))))
             (setf (getf (node-plist element) :video-frame) (cons index image))
             image)))))))
