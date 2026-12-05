;;;; <video> and <audio>: the natives under the media elements of the prelude
;;;; (HTMLMediaElement's state, events and clock are there).  The media data
;;;; are parsed here (clairn/media) and kept on the element, where layout
;;;; finds the size of the video and paint the frame to show.

(defpackage :clairn/script/media
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host-invalidate #:window-helpers #:window-host)
  (:import-from :clairn/script/binding #:call-reporting #:js-list #:unwrap-node #:wrap)
  (:import-from :clairn/script/node #:in-main-document-p #:media-connected #:media-element-p
                #:media-hook)
  (:import-from :clairn/script/window #:defnative)
  (:import-from :clairn/dom #:element #:element-local-name #:element-namespace #:element-p
                #:get-attribute #:intern-name #:node #:node-parent #:node-plist)
  (:import-from :clairn/js #:callable-p #:js-number #:property)
  (:import-from :clairn/media)
  (:import-from :clairn/platform)
  (:export #:element-video-image))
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

(defun media-hook (name element)
  "Tell the media element ELEMENT what the DOM did to it (the helper NAME of
the prelude); nothing while no script runs in the window."
  (let ((helpers (and *window* (window-helpers *window*))))
    (when (and helpers (not (eq helpers :undefined)))
      (let ((function (property helpers name)))
        (when (callable-p function)
          (call-reporting function :undefined (wrap element)))))))

(defun media-connected (node)
  "NODE was inserted into the document: a media element with a src
attribute starts loading, and a <source> element gives its parent media
element another resource to try."
  (cond ((media-element-p node) (media-hook "mediaConnected" node))
        ((and (eq (element-local-name node) (load-time-value (intern-name "source")))
              (media-element-p (node-parent node)))
         (media-hook "mediaSourceInserted" (node-parent node)))))

(defnative "mediaParse" (node bytes)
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

(defun element-video-image (element)
  "For the painter: the platform image of the frame the <video> ELEMENT
shows (at its current position), or NIL (the poster frame shows, or the
frames are not decoded)."
  (let* ((plist (node-plist element))
         (media (getf plist :media)))
    (when (and media (member (clairn/media:media-video-codec media) '(:vp8 :vp9 :av1 :avc))
               (or (not (getf plist :show-poster t))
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
