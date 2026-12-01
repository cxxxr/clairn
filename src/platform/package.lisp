;;;; What differs between hosts.  Each function here is defined once for SBCL
;;;; (sbcl.lisp: native libraries) and once for clysm (clysm.lisp: the
;;;; JavaScript host).  The rest of Clairn calls only these.

(defpackage :clairn.platform
  (:use :cl :clairn.util)
  (:export #:exchange #:run-main #:exit #:getenv #:command-line-arguments
           #:read-file-octets #:write-file-octets #:file-exists-p #:ensure-directory
           #:current-time-ms #:random-octets #:pmap
           #:network-error #:network-error-message
           ;; fonts and text
           #:font #:font-p #:font-key #:font-size #:font-ascent #:font-descent #:font-line-gap
           #:font-x-height #:font-cap-height #:font-underline-offset #:font-underline-thickness #:font-data
           #:font-families #:font-weight #:font-italic #:font-space-width
           #:open-font #:text-width #:char-width #:default-font-family
           #:register-web-font #:text-extent #:text-control-width #:text-area-width
           #:font-stretch-score
           ;; images
           #:image #:image-p #:image-width #:image-height #:image-data #:decode-image
           #:make-image
           ;; canvases
           #:canvas #:make-canvas #:canvas-width #:canvas-height #:canvas-pixels #:canvas-clear
           #:canvas-fill-rect #:canvas-draw-text #:canvas-stroke-text #:canvas-draw-image #:canvas-push-clip
           #:canvas-pop-clip #:canvas-save-png #:canvas-fill-gradient
           #:canvas-fill-gradient-tiles
           #:canvas-fill-rounded-rect #:canvas-push-layer #:canvas-pop-layer #:canvas-fill-mask
           #:canvas-draw-transformed #:canvas-coverage
           #:image-rgba-octets #:make-image-from-rgba
           #:decode-svg #:svg-use-supported-p #:svg-text-supported-p
           #:svg-marker-supported-p #:svg-image-supported-p #:svg-clip-supported-p
           #:svg-filter-supported-p
           #:image-decoder-available-p
           ;; windows
           #:run-window #:set-window-title #:with-global-lock
           #:clipboard-text #:set-clipboard-text
           ;; things that happen later
           #:run-async #:post #:take-posted #:wait-for-posted #:schedule-tick
           #:run-shell-command))

(in-package :clairn.platform)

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
