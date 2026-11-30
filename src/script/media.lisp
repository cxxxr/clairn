;;;; <video> and <audio>: the natives under the media elements of the prelude
;;;; (HTMLMediaElement's state, events and clock are there).  The media data
;;;; are parsed here (clairn.media) and kept on the element, where layout
;;;; finds the size of the video and paint the frame to show.

(in-package :clairn.script)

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
         (octets (clairn.js:buffer-source-bytes bytes))
         (media (and element octets (clairn.media:parse-media octets))))
    (cond
      ((null media) :null)
      (t
       (let ((width (clairn.media:media-width media))
             (height (clairn.media:media-height media))
             (video (and (clairn.media:media-video-codec media) t)))
         (setf (getf (node-plist element) :media) media
               (getf (node-plist element) :media-time) 0d0)
         (when (and video width height)
           (setf (getf (node-plist element) :video-size) (cons width height))
           (media-changed element :image))
         (js-list (list (js-number (or (clairn.media:media-duration media) -1))
                        (js-number (if video (or width 0) 0))
                        (js-number (if video (or height 0) 0))
                        video
                        (and (clairn.media:media-audio-codec media) t))))))))

(defnative "mediaForget" (node)
  ;; the element has no media data any more (the load algorithm runs again)
  (let ((element (unwrap-node node)))
    (when element
      (let ((had-size (getf (node-plist element) :video-size)))
        (remf (node-plist element) :media)
        (remf (node-plist element) :video-size)
        (remf (node-plist element) :media-time)
        (setf (getf (node-plist element) :show-poster) t)
        (when had-size (media-changed element :image))))
    :undefined))

(defnative "mediaShow" (node (time :num) (poster :bool))
  ;; the frame at TIME (seconds) is the one to paint, or the poster frame
  ;; while POSTER is true
  (let ((element (unwrap-node node)))
    (when element
      (let ((plist (node-plist element)))
        (unless (and (eql (getf plist :media-time) time)
                     (eq (getf plist :show-poster) poster))
          (setf (getf (node-plist element) :media-time) time
                (getf (node-plist element) :show-poster) poster)
          (media-changed element :paint))))
    :undefined))
