;;;; What differs between hosts.  Each function here is defined once for SBCL
;;;; (sbcl.lisp: native libraries) and once for clysm (clysm.lisp: the
;;;; JavaScript host).  The rest of Clairn calls only these.

(defpackage :clairn/platform/common
  (:use :cl :clairn/util)
  (:export #:exchange #:run-main #:exit #:getenv #:command-line-arguments #:program-file
           #:read-file-octets #:write-file-octets #:file-exists-p #:ensure-directory #:move-file
           #:remove-file #:current-time-ms #:compile-native #:compile-native-later #:random-octets #:pmap #:collect-garbage-when-idle
           #:run-in-background #:background-result #:network-error #:network-error-message #:font
           #:font-p #:font-key #:font-size #:font-ascent #:font-descent #:font-line-gap
           #:font-x-height #:font-cap-height #:font-underline-offset #:font-underline-thickness
           #:font-data #:font-families #:font-weight #:font-italic #:font-space-width #:open-font
           #:text-width #:char-width #:default-font-family #:register-web-font #:text-extent
           #:text-control-width #:text-area-width #:font-stretch-score #:font-with-features
           #:glyphs-differ-p #:image #:image-p
           #:image-width #:image-height #:image-data #:decode-image #:make-image #:canvas
           #:make-canvas #:canvas-width #:canvas-height #:canvas-pixels #:canvas-clear
           #:canvas-fill-rect #:canvas-draw-text #:canvas-stroke-text #:canvas-draw-image
           #:canvas-push-clip #:canvas-pop-clip #:canvas-save-png #:canvas-fill-gradient
           #:canvas-fill-gradient-tiles #:canvas-fill-rounded-rect #:canvas-push-layer
           #:canvas-pop-layer #:canvas-fill-mask #:canvas-fill-polygon #:canvas-draw-transformed
           #:canvas-coverage #:canvas-keeps-pixels-p #:canvas-start-recording
           #:canvas-stop-recording #:canvas-replay-recording #:make-gpu #:gpu-available-p
           #:gpu-render-to-canvas #:gpu-render-recording #:gpu-render-offscreen
           #:gpu-submit-offscreen #:gpu-wait-fence #:gpu-window-p #:*gpu-fallbacks*
           #:image-rgba-octets #:make-image-from-rgba #:decode-svg #:svg-use-supported-p
           #:svg-text-supported-p #:svg-marker-supported-p #:svg-image-supported-p
           #:svg-clip-supported-p #:svg-filter-supported-p #:image-decoder-available-p #:run-window
           #:set-window-title #:with-global-lock #:window-open-p #:set-window-size
           #:set-window-minimum-size #:set-window-icon #:show-file-dialog #:os-window #:os-window-p
           #:open-window #:close-window #:raise-window #:post-window-event #:main-window
           #:current-window #:focused-os-window #:window-position #:set-window-position
           #:window-fullscreen-p #:set-window-fullscreen #:show-message-box
           #:set-application-metadata #:set-window-class #:clipboard-text #:set-clipboard-text
           #:set-pointer-shape #:set-text-input-area #:clear-text-composition #:run-async #:post #:take-posted
           #:wait-for-posted #:schedule-tick #:events-pending-p #:run-shell-command #:open-audio-output
           #:audio-output-write #:audio-output-queued #:set-audio-output-gain
           #:close-audio-output)
  ;; for the other files of src/platform/ (not exported by clairn/platform):
  ;; what the host files define and use from one another (the
  ;; definitions differ from host to host, or come in a later file)
  (:export #:*posted* #:*wake-window* #:decode-image-now #:gpu-present-recording
           #:gpu-release-window #:record-op #:record-pop-layer #:record-push-layer #:recording
           #:recording-clear #:recording-groups #:recording-ops #:wait-window-event)
  ;; what this file defines for them
  (:export #:lazy-decoded-image #:make-font))

(in-package :clairn/platform/common)

(define-condition network-error (error)
  ((message :initarg :message :reader network-error-message))
  (:report (lambda (c stream)
             (format stream "Network error: ~A" (network-error-message c)))))

;;; ---- fonts
;;;
;;; (open-font families size weight italic &optional features variations stretch) gives a
;;; FONT: FAMILIES is the computed font-family (strings and generic
;;; keywords), SIZE is in px, FEATURES the OpenType features to apply (a
;;; list of (tag . value), from font-feature-settings), VARIATIONS the
;;; axes of variable fonts (from font-variation-settings) and STRETCH the
;;; font-stretch (a percentage: it chooses among the faces of a web font
;;; and sets the wdth axis within their font-stretch).  The
;;; platform chooses the faces (with fallbacks for characters the first
;;; face lacks) and measures text with them.

(defstruct font
  key                        ; (families size weight italic), EQUAL-comparable
  families
  (size 16d0 :type double-float)
  (weight 400)
  (italic nil)
  (ascent 0d0 :type double-float)    ; px above the baseline (rounded)
  (descent 0d0 :type double-float)   ; px below the baseline (rounded)
  (line-gap 0d0 :type double-float)
  (x-height 0d0 :type double-float)
  (cap-height 0d0 :type double-float)
  (space-width 0d0 :type double-float)
  (underline-offset 0d0 :type double-float)      ; px below the baseline
  (underline-thickness 1d0 :type double-float)
  data)                      ; what the platform needs

;;; (glyphs-differ-p font other string) is true when FONT and OTHER (the
;;; same font with other OpenType features) draw STRING with different
;;; glyphs: whether a feature such as vert has an alternate for it.

(defun font-with-features (font features)
  "FONT with the OpenType FEATURES (a list of (tag . value)) applied after
its own, as open-font makes it (and keeps it)."
  (destructuring-bind (families size weight italic &optional own variations (stretch 100))
      (font-key font)
    (open-font families size weight italic (append own features) variations stretch)))

;;; The font matching of CSS Fonts by font-stretch (the same on every host).

(defun font-stretch-score (range stretch)
  "How far the font-stretch RANGE (min . max) of a face is from the wanted
STRETCH, a percentage (0: in the range).  At or below 100%, the narrower
faces come first (the nearest first), then the wider; above 100%, the
wider first."
  (let ((min (car range)) (max (cdr range)))
    (cond ((<= min stretch max) 0)
          ((<= stretch 100)
           (if (< max stretch) (- stretch max) (+ 10000 (- min stretch))))
          (t (if (> min stretch) (- min stretch) (+ 10000 (- stretch max)))))))

;;; ---- images

(defstruct (image (:constructor %make-image (width height %data decoder)))
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  %data                      ; platform data: pixels, or a host object
  ;; a function that returns the data, while it is not decoded yet (as
  ;; Chrome, an image is decoded when it is first drawn: its size comes
  ;; from the header of the file)
  decoder)

(defun make-image (&key (width 0) (height 0) data decoder)
  (%make-image width height data decoder))

(defun image-data (image)
  "The platform data of IMAGE (decoding it the first time)."
  (let ((decoder (image-decoder image)))
    (when decoder
      (setf (image-decoder image) nil
            (image-%data image) (funcall decoder))))
  (image-%data image))

(defun (setf image-data) (data image)
  (setf (image-decoder image) nil
        (image-%data image) data))

(defvar *eager-image-decoding* nil
  "True: DECODE-IMAGE decodes the pixels at once (to check IMAGE-HEADER-SIZE).")

(defun image-header-size (octets)
  "The width and height in the header of the PNG, GIF, JPEG or WebP file in
OCTETS, or NIL (another kind of file, or a header not understood)."
  (let ((n (length octets)))
    (labels ((u8 (i) (if (< i n) (aref octets i) 0))
             (be16 (i) (logior (ash (u8 i) 8) (u8 (1+ i))))
             (le16 (i) (logior (u8 i) (ash (u8 (1+ i)) 8)))
             (be32 (i) (logior (ash (be16 i) 16) (be16 (+ i 2))))
             (le24 (i) (logior (le16 i) (ash (u8 (+ i 2)) 16)))
             (tag-p (i string) (loop for c across string for j from i
                                     always (= (u8 j) (char-code c))))
             (good (w h) (and (plusp w) (plusp h) (<= (* w h) 100000000) (values w h))))
      (cond ((< n 30) nil)
            ((and (= (u8 0) #x89) (tag-p 1 "PNG") (tag-p 12 "IHDR"))
             (good (be32 16) (be32 20)))
            ((or (tag-p 0 "GIF87a") (tag-p 0 "GIF89a"))
             (good (le16 6) (le16 8)))
            ((and (tag-p 0 "RIFF") (tag-p 8 "WEBP"))
             (cond ((tag-p 12 "VP8X") (good (1+ (le24 24)) (1+ (le24 27))))
                   ((tag-p 12 "VP8L")
                    (and (= (u8 20) #x2f)
                         (let ((bits (logior (u8 21) (ash (u8 22) 8) (ash (u8 23) 16)
                                             (ash (u8 24) 24))))
                           (good (1+ (ldb (byte 14 0) bits)) (1+ (ldb (byte 14 14) bits))))))
                   ((tag-p 12 "VP8 ")
                    (and (= (u8 23) #x9d) (= (u8 24) #x01) (= (u8 25) #x2a)
                         (good (logand (le16 26) #x3fff) (logand (le16 28) #x3fff))))))
            ((and (= (u8 0) #xff) (= (u8 1) #xd8))
             ;; JPEG: the first start of frame (SOF0..SOF15 but DHT, JPG,
             ;; DAC).  (EXIF orientation: SDL_image does not turn the image
             ;; either.)
             (let ((i 2))
               (loop
                 (when (>= (+ i 9) n) (return nil))
                 (unless (= (u8 i) #xff) (return nil))
                 (let ((marker (u8 (1+ i))))
                   (cond ((= marker #xff) (incf i))
                         ((or (= marker #x01) (<= #xd0 marker #xd7)) (incf i 2))
                         ((or (= marker #xd9) (= marker #xda)) (return nil))
                         ((and (<= #xc0 marker #xcf) (/= marker #xc4) (/= marker #xc8)
                               (/= marker #xcc))
                          (return (good (be16 (+ i 7)) (be16 (+ i 5)))))
                         (t (incf i (+ 2 (be16 (+ i 2))))))))))
            (t nil)))))

(defun lazy-decoded-image (octets decode transparent)
  "An IMAGE of the size in the header of the image file OCTETS whose data is
decoded the first time it is asked for (by DECODE, a function of the
octets that returns an IMAGE or NIL; TRANSPARENT, a function of the width
and height, gives the data when it cannot be decoded), or NIL when the
header gives no size."
  (multiple-value-bind (w h) (and (not *eager-image-decoding*) (image-header-size octets))
    (when w
      (make-image :width w :height h
                  :decoder (lambda ()
                             (let ((image (funcall decode octets)))
                               (if (and image (= (image-width image) w)
                                        (= (image-height image) h))
                                   (image-data image)
                                   (funcall transparent w h))))))))
