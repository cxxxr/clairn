;;;; Drawing on SBCL: a software canvas (a pixel buffer), image decoding
;;;; with SDL3_image, and PNG output with zlib.

(defpackage :clairn/platform/sbcl-canvas
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:canvas #:canvas-clear #:canvas-coverage
                                        #:canvas-draw-image #:canvas-draw-text
                                        #:canvas-draw-transformed #:canvas-fill-gradient
                                        #:canvas-fill-gradient-tiles #:canvas-fill-mask
                                        #:canvas-fill-polygon #:canvas-fill-rect
                                        #:canvas-fill-rounded-rect #:canvas-height
                                        #:canvas-keeps-pixels-p #:canvas-pixels #:canvas-pop-clip
                                        #:canvas-pop-layer #:canvas-push-clip #:canvas-push-layer
                                        #:canvas-save-png #:canvas-stroke-text #:canvas-width
                                        #:decode-image #:decode-image-now #:decode-svg #:font
                                        #:image #:image-data #:image-decoder-available-p
                                        #:image-height #:image-rgba-octets #:image-width
                                        #:lazy-decoded-image #:make-canvas #:make-image
                                        #:make-image-from-rgba #:record-op #:record-pop-layer
                                        #:record-push-layer #:recording #:recording-clear
                                        #:recording-groups #:recording-ops #:svg-clip-supported-p
                                        #:svg-filter-supported-p #:svg-image-supported-p
                                        #:svg-marker-supported-p #:svg-text-supported-p
                                        #:svg-use-supported-p)
  (:import-from :clairn/platform/svg-colors #:svg-with-hex-colors)
  (:import-from :clairn/platform/sbcl-font #:glyph #:glyph-color #:glyph-coverage #:glyph-left
                                           #:glyph-rows #:glyph-top #:glyph-width #:render-glyph
                                           #:shape-text #:shaped #:shaped-advance #:shaped-glyph
                                           #:shaped-sized #:shaped-x-offset #:shaped-y-offset
                                           #:sized-face-scale #:stroked-glyph)
  (:import-from :cffi)
  (:export #:canvas-clip-x0 #:canvas-clip-x1 #:canvas-clip-y0 #:canvas-clip-y1 #:canvas-clips
           #:canvas-recording #:clamp-radii #:ensure-sdl-image #:gradient-axis #:libsdl3
           #:sdl-surface-to-image))

(in-package :clairn/platform/sbcl-canvas)

(defstruct (canvas (:constructor %make-canvas))
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (pixels nil :type (simple-array (unsigned-byte 32) (*)))   ; #x00RRGGBB
  ;; the clip rectangle and the stack of outer ones
  (clip-x0 0 :type fixnum) (clip-y0 0 :type fixnum)
  (clip-x1 0 :type fixnum) (clip-y1 0 :type fixnum)
  (clips '())
  ;; when not NIL, what is drawn is recorded there, not rasterized (to be
  ;; drawn by the GPU: gpu.lisp)
  (recording nil))

(defun make-canvas (width height)
  (let ((width (max 1 width)) (height (max 1 height)))
    (%make-canvas :width width :height height
                  :pixels (make-array (* width height) :element-type '(unsigned-byte 32)
                                                       :initial-element #xFFFFFF)
                  :clip-x1 width :clip-y1 height)))

(defun canvas-clear (canvas r g b)
  (when (canvas-recording canvas)
    (let ((recording (canvas-recording canvas)))
      (setf (fill-pointer (recording-ops recording)) 0
            (recording-groups recording) '()
            (recording-clear recording) (logior (ash r 16) (ash g 8) b))))
  (unless (canvas-recording canvas)
    (fill (canvas-pixels canvas) (logior (ash r 16) (ash g 8) b)))
  (setf (canvas-clip-x0 canvas) 0 (canvas-clip-y0 canvas) 0
        (canvas-clip-x1 canvas) (canvas-width canvas)
        (canvas-clip-y1 canvas) (canvas-height canvas)
        (canvas-clips canvas) '())
  canvas)

(defun canvas-push-clip (canvas x y w h)
  (push (list (canvas-clip-x0 canvas) (canvas-clip-y0 canvas)
              (canvas-clip-x1 canvas) (canvas-clip-y1 canvas))
        (canvas-clips canvas))
  ;; the clip stays inside the outer one (and so inside the canvas):
  ;; OUTER-X0 <= X0 <= X1 <= OUTER-X1.  A clip past an edge is empty, and
  ;; its corner stays on the canvas, since layers copy rows from it.
  (flet ((clamp (v lo hi) (max lo (min hi v))))
    (let* ((ox0 (canvas-clip-x0 canvas)) (oy0 (canvas-clip-y0 canvas))
           (ox1 (canvas-clip-x1 canvas)) (oy1 (canvas-clip-y1 canvas))
           (x0 (clamp (round x) ox0 ox1)) (y0 (clamp (round y) oy0 oy1))
           (x1 (clamp (round (+ x w)) x0 ox1)) (y1 (clamp (round (+ y h)) y0 oy1)))
      (setf (canvas-clip-x0 canvas) x0 (canvas-clip-y0 canvas) y0
            (canvas-clip-x1 canvas) x1 (canvas-clip-y1 canvas) y1))))

(defun canvas-pop-clip (canvas)
  (let ((saved (pop (canvas-clips canvas))))
    (when saved
      (setf (canvas-clip-x0 canvas) (first saved) (canvas-clip-y0 canvas) (second saved)
            (canvas-clip-x1 canvas) (third saved) (canvas-clip-y1 canvas) (fourth saved)))))

(declaim (inline blend-pixel))
(defun blend-pixel (dst r g b alpha)
  "DST (#xRRGGBB) with the color R,G,B at ALPHA (0..255) over it."
  (declare (type (unsigned-byte 32) dst) (type (integer 0 255) r g b alpha)
           (optimize (speed 3) (safety 0)))
  (let ((inverse (- 255 alpha))
         (dr (ldb (byte 8 16) dst)) (dg (ldb (byte 8 8) dst)) (db (ldb (byte 8 0) dst)))
    (logior (ash (floor (+ (* r alpha) (* dr inverse) 127) 255) 16)
            (ash (floor (+ (* g alpha) (* dg inverse) 127) 255) 8)
            (floor (+ (* b alpha) (* db inverse) 127) 255))))

(defun canvas-fill-rect (canvas x y w h r g b &optional (a 1))
  "Fill the rectangle with the color R,G,B (0..255) at opacity A (0..1)."
  (when (canvas-recording canvas)
    (return-from canvas-fill-rect (record-op canvas (list 'canvas-fill-rect x y w h r g b a))))
  (let ((pixels (canvas-pixels canvas))
         (width (canvas-width canvas))
         (x0 (max (canvas-clip-x0 canvas) (round x)))
         (y0 (max (canvas-clip-y0 canvas) (round y)))
         (x1 (min (canvas-clip-x1 canvas) (max (round (+ x w)) (if (> w 0.3) (1+ (round x)) 0))))
         (y1 (min (canvas-clip-y1 canvas) (max (round (+ y h)) (if (> h 0.3) (1+ (round y)) 0))))
         (alpha (round (* 255 (max 0 (min 1 a))))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
             (fixnum width x0 y0 x1 y1 alpha))
    (when (and (< x0 x1) (< y0 y1) (plusp alpha))
      (if (= alpha 255)
          (let ((color (logior (ash r 16) (ash g 8) b)))
            (loop for py from y0 below y1
                  do (fill pixels color :start (+ (* py width) x0) :end (+ (* py width) x1))))
          (loop for py from y0 below y1
                do (loop for i from (+ (* py width) x0) below (+ (* py width) x1)
                         do (setf (aref pixels i) (blend-pixel (aref pixels i) r g b alpha))))))
    canvas))

(defun gradient-axis (angle)
  "The direction (values dx dy) of a linear gradient at ANGLE degrees (0 =
to top), rounded to single-float precision as the GPU has it (gpu.lisp):
a pixel exactly between two stops (stripes at 45deg, where the sine and
the cosine differ in their last bit) then falls on the same side on both."
  (let ((radians (* angle (/ pi 180d0))))
    (values (coerce (coerce (sin radians) 'single-float) 'double-float)
            (coerce (coerce (- (cos radians)) 'single-float) 'double-float))))

(defun canvas-fill-gradient (canvas x y w h angle stops)
  "A linear gradient at ANGLE degrees (0 = to top, 90 = to right) over the
rectangle.  STOPS: a list of (position r g b a), positions 0..1 ascending."
  (when (canvas-recording canvas)
    (return-from canvas-fill-gradient (record-op canvas (list 'canvas-fill-gradient x y w h angle stops))))
  (let ((pixels (canvas-pixels canvas))
        (width (canvas-width canvas))
        (x0 (max (canvas-clip-x0 canvas) (round x)))
        (y0 (max (canvas-clip-y0 canvas) (round y)))
        (x1 (min (canvas-clip-x1 canvas) (round (+ x w))))
        (y1 (min (canvas-clip-y1 canvas) (round (+ y h))))
        (dx 0d0) (dy 0d0) (length 0d0)
        (cx (+ x (/ w 2))) (cy (+ y (/ h 2))))
    (multiple-value-setq (dx dy) (gradient-axis angle))
    (setf length (+ (abs (* w dx)) (abs (* h dy))))
    (when (and (< x0 x1) (< y0 y1) stops (plusp length))
      (loop for py from y0 below y1
            do (loop for px from x0 below x1
                     do (let* ((tt (+ 0.5d0 (/ (+ (* (- (+ px 0.5d0) cx) dx)
                                                  (* (- (+ py 0.5d0) cy) dy))
                                               length)))
                               (tt (max 0d0 (min 1d0 tt)))
                               (lower (first stops)) (upper (first stops)))
                          (dolist (stop stops)
                            (if (<= (first stop) tt)
                                (setf lower stop upper stop)
                                (progn (setf upper stop) (return))))
                          (let* ((span (- (first upper) (first lower)))
                                 (f (if (plusp span) (/ (- tt (first lower)) span) 0d0)))
                            (flet ((mix (a b) (round (+ a (* f (- b a))))))
                              (let ((a (+ (fifth lower) (* f (- (fifth upper) (fifth lower))))))
                                (setf (aref pixels (+ (* py width) px))
                                      (blend-pixel (aref pixels (+ (* py width) px))
                                                   (mix (second lower) (second upper))
                                                   (mix (third lower) (third upper))
                                                   (mix (fourth lower) (fourth upper))
                                                   (round (* 255 (max 0 (min 1 a)))))))))))))
    canvas))

(defun canvas-draw-text (canvas font string start end x baseline r g b &optional (a 1))
  "Draw STRING[START,END) in FONT with its origin at X and BASELINE."
  (declare (string string) (fixnum start end))
  (when (canvas-recording canvas)
    (return-from canvas-draw-text (record-op canvas (list 'canvas-draw-text font string start end x baseline r g b a))))
  (let ((pixels (canvas-pixels canvas))
         (width (canvas-width canvas))
         (cx0 (canvas-clip-x0 canvas)) (cy0 (canvas-clip-y0 canvas))
         (cx1 (canvas-clip-x1 canvas)) (cy1 (canvas-clip-y1 canvas))
         (pen (coerce x 'double-float))
         (by (round baseline))
         (opacity (round (* 255 (max 0 (min 1 a))))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
             (fixnum width cx0 cy0 cx1 cy1 by opacity) (double-float pen))
    (when (and (< (- by 200) cy1) (> (+ by 200) cy0))
      (dolist (shaped (shape-text font string start end))
        (let* ((sized (shaped-sized shaped))
               (glyph (render-glyph sized (shaped-glyph shaped)))
               (coverage (glyph-coverage glyph))
               (gx0 (+ pen (shaped-x-offset shaped)))
               (gy0 (- by (round (shaped-y-offset shaped)))))
          (when coverage
            (cond
              ((glyph-color glyph)
               (draw-color-glyph canvas glyph sized gx0 gy0))
              (t
               (let ((gw (glyph-width glyph)) (gh (glyph-rows glyph))
                      (gx (+ (round gx0) (glyph-left glyph)))
                      (gy (- gy0 (glyph-top glyph))))
                 (declare (fixnum gw gh gx gy)
                          (type (simple-array (unsigned-byte 8) (*)) coverage))
                 (loop for row from (max 0 (- cy0 gy)) below (min gh (- cy1 gy))
                       do (loop for col from (max 0 (- cx0 gx)) below (min gw (- cx1 gx))
                                do (let ((c (aref coverage (+ (* row gw) col))))
                                     (when (plusp c)
                                       (let ((index (+ (* (+ gy row) width) gx col))
                                             (alpha (if (= opacity 255)
                                                        c
                                                        (floor (* c opacity) 255))))
                                         (setf (aref pixels index)
                                               (blend-pixel (aref pixels index)
                                                            r g b alpha)))))))))))
          (incf pen (shaped-advance shaped)))))
    canvas))

(defun canvas-stroke-text (canvas font string x baseline line-width join miter-limit)
  "Draw the outline of the glyphs of STRING in black, a line LINE-WIDTH
wide (JOIN: :miter, :round or :bevel); NIL when a glyph cannot be
stroked (then nothing is drawn)."
  (when (canvas-recording canvas)
    (return-from canvas-stroke-text (record-op canvas (list 'canvas-stroke-text font string x baseline line-width join miter-limit))))
  (let ((pixels (canvas-pixels canvas))
        (width (canvas-width canvas)) (height (canvas-height canvas))
        (pen (coerce x 'double-float))
        (by (round baseline))
        (glyphs '()))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels))
    (dolist (shaped (shape-text font string 0 (length string)))
      (multiple-value-bind (coverage gw gh left top)
          (stroked-glyph (shaped-sized shaped) (shaped-glyph shaped) line-width join miter-limit)
        (cond (coverage
               (push (list coverage gw gh
                           (+ (round (+ pen (shaped-x-offset shaped))) left)
                           (- (- by (round (shaped-y-offset shaped))) top))
                     glyphs))
              ((let ((glyph (render-glyph (shaped-sized shaped) (shaped-glyph shaped))))
                 (glyph-coverage glyph))
               ;; ink that cannot be stroked (a bitmap face)
               (return-from canvas-stroke-text nil))))
      (incf pen (shaped-advance shaped)))
    (loop for (coverage gw gh gx gy) in glyphs
          do (loop for row from (max 0 (- gy)) below (min gh (- height gy))
                   do (loop for col from (max 0 (- gx)) below (min gw (- width gx))
                            do (let ((c (aref coverage (+ (* row gw) col))))
                                 (when (plusp c)
                                   (let ((index (+ (* (+ gy row) width) gx col)))
                                     (setf (aref pixels index)
                                           (blend-pixel (aref pixels index) 0 0 0 c))))))))
    t))

(defun draw-color-glyph (canvas glyph sized pen baseline)
  "Draw a color bitmap glyph (BGRA, premultiplied) scaled to the font size."
  (let* ((pixels (canvas-pixels canvas))
         (width (canvas-width canvas))
         (scale (sized-face-scale sized))
         (gw (glyph-width glyph)) (gh (glyph-rows glyph))
         (source (glyph-coverage glyph))
         (dw (max 1 (round (* gw scale)))) (dh (max 1 (round (* gh scale))))
         (dx (+ (round pen) (round (* (glyph-left glyph) scale))))
         (dy (- baseline (round (* (glyph-top glyph) scale)))))
    (loop for row from 0 below dh
          do (let ((py (+ dy row)))
               (when (and (>= py (canvas-clip-y0 canvas)) (< py (canvas-clip-y1 canvas)))
                 (loop for col from 0 below dw
                       do (let ((px (+ dx col)))
                            (when (and (>= px (canvas-clip-x0 canvas))
                                       (< px (canvas-clip-x1 canvas)))
                              (let* ((sx (min (1- gw) (floor (* col gw) dw)))
                                     (sy (min (1- gh) (floor (* row gh) dh)))
                                     (o (* 4 (+ (* sy gw) sx)))
                                     (b (aref source o)) (g (aref source (+ o 1)))
                                     (r (aref source (+ o 2))) (a (aref source (+ o 3))))
                                (when (plusp a)
                                  ;; premultiplied source over the destination
                                  (let ((dst (aref pixels (+ (* py width) px)))
                                         (inverse (- 255 a)))
                                    (setf (aref pixels (+ (* py width) px))
                                          (logior
                                           (ash (min 255 (+ r (floor (* (ldb (byte 8 16) dst)
                                                                         inverse)
                                                                      255)))
                                                16)
                                           (ash (min 255 (+ g (floor (* (ldb (byte 8 8) dst)
                                                                         inverse)
                                                                      255)))
                                                8)
                                           (min 255 (+ b (floor (* (ldb (byte 8 0) dst) inverse)
                                                                255))))))))))))))))

;;; ---- images

(cffi:define-foreign-library libsdl3
  (:darwin (:or "/opt/homebrew/lib/libSDL3.dylib" "/usr/local/lib/libSDL3.dylib"
                "libSDL3.0.dylib" "libSDL3.dylib"))
  (t (:or "libSDL3.so.0" "libSDL3.so")))
(cffi:define-foreign-library libsdl3-image
  (:darwin (:or "/opt/homebrew/lib/libSDL3_image.dylib" "/usr/local/lib/libSDL3_image.dylib"
                "libSDL3_image.0.dylib" "libSDL3_image.dylib"))
  (t (:or "libSDL3_image.so.0" "libSDL3_image.so")))

(defvar *sdl-image-loaded* nil
  "NIL before the first try, :YES when SDL3 and SDL3_image are loaded, :NO
when they cannot be loaded.")

(defun ensure-sdl-image ()
  "True when SDL3_image is loaded (it is loaded on the first call).  Without
it no image is decoded: a warning is written once and the images are
broken, as an image that cannot be decoded."
  (when (null *sdl-image-loaded*)
    (setf *sdl-image-loaded*
          (handler-case
              (progn
                ;; (not again when it is loaded: CFFI closes a library before
                ;; loading it, and SDL, unloaded while its threads run (the
                ;; PipeWire thread of the audio), crashes them)
                (unless (cffi:foreign-library-loaded-p 'libsdl3)
                  (cffi:use-foreign-library libsdl3))
                (cffi:use-foreign-library libsdl3-image)
                :yes)
            (error (e)
              (format *error-output* "~&clairn: images and SVG are not decoded (install SDL3_image): ~A~%" e)
              :no))))
  (eq *sdl-image-loaded* :yes))

(defun image-decoder-available-p ()
  "True when images and SVG can be decoded (SDL3_image is installed)."
  (ensure-sdl-image))

(defun decode-image (octets)
  "Decode the image file in OCTETS (PNG, JPEG, GIF, WebP, SVG ...).  An
IMAGE whose data is a vector of #xAARRGGBB pixels (not premultiplied), or
NIL when it cannot be decoded (see LAZY-DECODED-IMAGE)."
  (unless (ensure-sdl-image)
    (return-from decode-image nil))
  (or (lazy-decoded-image octets #'decode-image-now
                          (lambda (w h)
                            (make-array (* w h) :element-type '(unsigned-byte 32)
                                                :initial-element 0)))
      (decode-image-now octets)))

(defun sdl-surface-to-image (surface)
  "Copy an SDL3 surface into Clairn's packed ARGB8888 pixels."
  (unless (cffi:null-pointer-p surface)
    ;; SDL_ConvertSurface also resolves indexed images through their palette.
    (let ((converted (cffi:foreign-funcall "SDL_ConvertSurface" :pointer surface
                                           :uint32 #x16362004 :pointer)))
      (unless (cffi:null-pointer-p converted)
        (unwind-protect
             (let* ((w (cffi:mem-ref converted :int 8))
                    (h (cffi:mem-ref converted :int 12))
                    (pitch (cffi:mem-ref converted :int 16))
                    (source (cffi:mem-ref converted :pointer 24))
                    (pixels (make-array (* w h) :element-type '(unsigned-byte 32))))
               (cffi:with-pointer-to-vector-data (base pixels)
                 (dotimes (y h)
                   (cffi:foreign-funcall "memcpy"
                                         :pointer (cffi:inc-pointer base (* 4 y w))
                                         :pointer (cffi:inc-pointer source (* y pitch))
                                         :unsigned-long (* 4 w) :pointer)))
               (make-image :width w :height h :data pixels))
          (cffi:foreign-funcall "SDL_DestroySurface" :pointer converted :void))))))

(defun decode-image-now (octets)
  (when (svg-octets-p octets)
    (setf octets (svg-for-rasterizer octets)))
  (when (plusp (length octets))
    (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
      (handler-case
          (cffi:with-pointer-to-vector-data (base octets)
            (let ((io (cffi:foreign-funcall "SDL_IOFromConstMem" :pointer base
                                            :unsigned-long (length octets) :pointer)))
              (unless (cffi:null-pointer-p io)
                (let ((surface (cffi:foreign-funcall "IMG_Load_IO" :pointer io :uint8 1 :pointer)))
                  (unwind-protect (sdl-surface-to-image surface)
                    (cffi:foreign-funcall "SDL_DestroySurface" :pointer surface :void))))))
        (error () nil)))))

(defun canvas-draw-image (canvas image x y w h)
  "Draw IMAGE scaled to the rectangle X,Y,W,H."
  (when (canvas-recording canvas)
    (return-from canvas-draw-image (record-op canvas (list 'canvas-draw-image image x y w h))))
  (let* ((pixels (canvas-pixels canvas))
         (width (canvas-width canvas))
         (source (image-data image))
         (iw (image-width image)) (ih (image-height image))
         (x0 (round x)) (y0 (round y))
         (dw (max 1 (- (round (+ x w)) x0))) (dh (max 1 (- (round (+ y h)) y0)))
         (px0 (max (canvas-clip-x0 canvas) x0)) (py0 (max (canvas-clip-y0 canvas) y0))
         (px1 (min (canvas-clip-x1 canvas) (+ x0 dw)))
         (py1 (min (canvas-clip-y1 canvas) (+ y0 dh))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels source)
             (fixnum width iw ih x0 y0 dw dh px0 py0 px1 py1))
    (when (and (plusp iw) (plusp ih) (< px0 px1) (< py0 py1))
      (if (and (<= (* 2 dw) iw) (<= (* 2 dh) ih))
          ;; shrinking by two or more: average the source pixels of each pixel
          (loop for py from py0 below py1
                do (let* ((sy0 (floor (* (- py y0) ih) dh))
                          (sy1 (max (1+ sy0) (min ih (floor (* (1+ (- py y0)) ih) dh)))))
                     (loop for px from px0 below px1
                           do (let* ((sx0 (floor (* (- px x0) iw) dw))
                                     (sx1 (max (1+ sx0) (min iw (floor (* (1+ (- px x0)) iw) dw))))
                                     (ra 0) (ga 0) (ba 0) (aa 0) (n 0))
                                ;; (sums of products of 16 bits: more than 31 bits, clysm's fixnum)
                                (declare (type (unsigned-byte 62) ra ga ba aa) (fixnum n))
                                (loop for sy from sy0 below sy1
                                      do (loop for sx from sx0 below sx1
                                               do (let* ((p (aref source (+ (* sy iw) sx)))
                                                         (a (ldb (byte 8 24) p)))
                                                    (incf ra (* a (ldb (byte 8 16) p)))
                                                    (incf ga (* a (ldb (byte 8 8) p)))
                                                    (incf ba (* a (ldb (byte 8 0) p)))
                                                    (incf aa a)
                                                    (incf n))))
                                (when (plusp aa)
                                  (let ((index (+ (* py width) px)))
                                    (setf (aref pixels index)
                                          (blend-pixel (aref pixels index)
                                                       (min 255 (floor ra aa))
                                                       (min 255 (floor ga aa))
                                                       (min 255 (floor ba aa))
                                                       (min 255 (floor aa n))))))))))
          (if (and (= dw iw) (= dh ih))
              ;; same size: copy
              (loop for py from py0 below py1
                    do (let ((sy (- py y0)))
                         (loop for px from px0 below px1
                               do (let* ((p (aref source (+ (* sy iw) (- px x0))))
                                         (a (ldb (byte 8 24) p)))
                                    (when (plusp a)
                                      (let ((index (+ (* py width) px)))
                                        (setf (aref pixels index)
                                              (if (= a 255)
                                                  (logand p #xFFFFFF)
                                                  (blend-pixel (aref pixels index)
                                                               (ldb (byte 8 16) p)
                                                               (ldb (byte 8 8) p)
                                                               (ldb (byte 8 0) p) a)))))))))
              ;; otherwise: bilinear interpolation (weights in 1/256,
              ;; colors premultiplied by alpha)
              (loop for py from py0 below py1
                    do (let* ((fy (max 0 (- (floor (* (+ (* 2 (- py y0)) 1) ih 128) dh) 128)))
                              (sy (min (1- ih) (ash fy -8)))
                              (sy2 (min (1- ih) (1+ sy)))
                              (wy (logand fy 255)))
                         (declare (fixnum fy sy sy2 wy))
                         (loop for px from px0 below px1
                               do (let* ((fx (max 0 (- (floor (* (+ (* 2 (- px x0)) 1) iw 128) dw)
                                                       128)))
                                         (sx (min (1- iw) (ash fx -8)))
                                         (sx2 (min (1- iw) (1+ sx)))
                                         (wx (logand fx 255))
                                         (ra 0) (ga 0) (ba 0) (aa 0))
                                    ;; (RA GA BA reach 65536 * 255 * 255: more than
                                    ;; 31 bits, clysm's fixnum)
                                    (declare (fixnum fx sx sx2 wx aa)
                                             (type (unsigned-byte 32) ra ga ba))
                                    (flet ((add (x y w)
                                             (declare (fixnum x y w))
                                             (when (plusp w)
                                               (let* ((p (aref source (+ (* y iw) x)))
                                                      (a (* w (ldb (byte 8 24) p))))
                                                 (declare (fixnum a))
                                                 (incf aa a)
                                                 (incf ra (* a (ldb (byte 8 16) p)))
                                                 (incf ga (* a (ldb (byte 8 8) p)))
                                                 (incf ba (* a (ldb (byte 8 0) p)))))))
                                      (declare (inline add))
                                      (add sx sy (* (- 256 wx) (- 256 wy)))
                                      (add sx2 sy (* wx (- 256 wy)))
                                      (add sx sy2 (* (- 256 wx) wy))
                                      (add sx2 sy2 (* wx wy)))
                                    (when (plusp aa)
                                      (let ((index (+ (* py width) px))
                                            (a (min 255 (ash (+ aa 32768) -16))))
                                        (when (plusp a)
                                          (setf (aref pixels index)
                                                (if (= a 255)
                                                    (logior (ash (min 255 (floor ra aa)) 16)
                                                            (ash (min 255 (floor ga aa)) 8)
                                                            (min 255 (floor ba aa)))
                                                    (blend-pixel (aref pixels index)
                                                                 (min 255 (floor ra aa))
                                                                 (min 255 (floor ga aa))
                                                                 (min 255 (floor ba aa))
                                                                 a)))))))))))))
    canvas))

;;; ---- PNG

(cffi:define-foreign-library libz (:darwin "/usr/lib/libz.1.dylib") (t (:or "libz.so.1" "libz.so")))

(defun canvas-save-png (canvas path &optional (height (canvas-height canvas)))
  "Write the top HEIGHT rows of CANVAS to PATH as a PNG file."
  ;; (once: loading it again closes it first)
  (unless (cffi:foreign-library-loaded-p 'libz)
    (cffi:use-foreign-library libz))
  (let* ((width (canvas-width canvas))
         (height (min height (canvas-height canvas)))
         (pixels (canvas-pixels canvas))
         (raw-size (* height (1+ (* 3 width))))
         (bound (+ raw-size (floor raw-size 1000) 64)))
    (cffi:with-foreign-objects ((raw :uint8 raw-size) (out :uint8 bound) (out-size :ulong))
      (let ((i 0))
        (dotimes (y height)
          (setf (cffi:mem-aref raw :uint8 i) 0)
          (incf i)
          (dotimes (x width)
            (let ((p (aref pixels (+ (* y width) x))))
              (setf (cffi:mem-aref raw :uint8 i) (ldb (byte 8 16) p)
                    (cffi:mem-aref raw :uint8 (+ i 1)) (ldb (byte 8 8) p)
                    (cffi:mem-aref raw :uint8 (+ i 2)) (ldb (byte 8 0) p))
              (incf i 3)))))
      (setf (cffi:mem-ref out-size :ulong) bound)
      (unless (zerop (cffi:foreign-funcall "compress2" :pointer out :pointer out-size
                                                       :pointer raw :ulong raw-size
                                                       :int 6 :int))
        (error "zlib compress2 failed"))
      (let ((compressed (make-octets (cffi:mem-ref out-size :ulong))))
        (dotimes (j (length compressed))
          (setf (aref compressed j) (cffi:mem-aref out :uint8 j)))
        (with-open-file (stream path :direction :output :if-exists :supersede
                                     :element-type '(unsigned-byte 8))
          (flet ((u32 (n) (loop for shift in '(24 16 8 0)
                                do (write-byte (ldb (byte 8 shift) n) stream)))
                 (crc (type data)
                   (let ((bytes (concatenate 'octets (ascii-to-octets type) data)))
                     (cffi:with-foreign-object (buffer :uint8 (max 1 (length bytes)))
                       (dotimes (j (length bytes))
                         (setf (cffi:mem-aref buffer :uint8 j) (aref bytes j)))
                       (cffi:foreign-funcall "crc32" :ulong 0 :pointer buffer
                                                     :uint (length bytes) :ulong)))))
            (flet ((chunk (type data)
                     (u32 (length data))
                     (write-sequence (ascii-to-octets type) stream)
                     (write-sequence data stream)
                     (u32 (crc type data))))
              (write-sequence #(137 80 78 71 13 10 26 10) stream)
              (chunk "IHDR" (let ((header (make-octets 13)))
                              (loop for shift in '(24 16 8 0) for j from 0
                                    do (setf (aref header j) (ldb (byte 8 shift) width)
                                             (aref header (+ 4 j)) (ldb (byte 8 shift) height)))
                              (setf (aref header 8) 8 (aref header 9) 2)
                              header))
              (chunk "IDAT" compressed)
              (chunk "IEND" (make-octets 0))))))))
  path)

;;; ---- rounded rectangles, layers, masks

(declaim (inline rrect-distance))
(defun rrect-distance (px py cx cy hw hh rtl rtr rbr rbl)
  "Signed distance (negative inside) from the point PX,PY to the rounded
rectangle centered at CX,CY with half sizes HW,HH and the corner radii."
  (declare (double-float px py cx cy hw hh rtl rtr rbr rbl))
  (let* ((dx (- px cx)) (dy (- py cy))
         (r (if (< dx 0d0) (if (< dy 0d0) rtl rbl) (if (< dy 0d0) rtr rbr)))
         (qx (- (abs dx) (- hw r)))
         (qy (- (abs dy) (- hh r))))
    (declare (double-float dx dy r qx qy))
    (- (+ (min (max qx qy) 0d0)
          (let ((mx (max qx 0d0)) (my (max qy 0d0)))
            (sqrt (+ (* mx mx) (* my my)))))
       r)))

(defun clamp-radii (w h radii)
  "The four radii (top-left, top-right, bottom-right, bottom-left) as
double-floats, reduced so that they fit in a W x H rectangle."
  (let* ((limit (/ (min w h) 2d0))
         (list (mapcar (lambda (r) (max 0d0 (min (coerce r 'double-float) limit))) radii)))
    (values (first list) (second list) (third list) (fourth list))))

(defun canvas-fill-rounded-rect (canvas x y w h radii r g b &optional (a 1) (blur 0d0)
                                                             inner)
  "Fill the rounded rectangle X,Y,W,H (RADII: top-left, top-right,
bottom-right, bottom-left).  BLUR > 0 makes the edge soft over that many
px (for shadows).  INNER: (x y w h radii) of a rounded rectangle that is
left out (a border ring, or the box that casts a shadow)."
  (when (canvas-recording canvas)
    (return-from canvas-fill-rounded-rect (record-op canvas (list 'canvas-fill-rounded-rect x y w h radii r g b a blur inner))))
  (let* ((x (coerce x 'double-float)) (y (coerce y 'double-float))
         (w (coerce w 'double-float)) (h (coerce h 'double-float))
         (blur (coerce blur 'double-float))
         (pixels (canvas-pixels canvas))
         (width (canvas-width canvas))
         ;; (a pixel whose center is SOFT/2 or more outside is not
         ;; covered: the distance to the rounded rectangle is at least
         ;; that to its bounds)
         (pad (if (plusp blur) (ceiling (+ (* 0.5d0 (max 1d0 blur)) 0.5d0)) 1))
         (x0 (max (canvas-clip-x0 canvas) (- (floor x) pad)))
         (y0 (max (canvas-clip-y0 canvas) (- (floor y) pad)))
         (x1 (min (canvas-clip-x1 canvas) (+ (ceiling (+ x w)) pad)))
         (y1 (min (canvas-clip-y1 canvas) (+ (ceiling (+ y h)) pad)))
         (opacity (* 255d0 (max 0 (min 1 a))))
         (cx (+ x (/ w 2))) (cy (+ y (/ h 2))) (hw (/ w 2)) (hh (/ h 2))
         (soft (max 1d0 blur)))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
             (fixnum width x0 y0 x1 y1) (double-float x y w h cx cy hw hh soft opacity)
             (type (integer 0 255) r g b))
    (when (and (> w 0) (> h 0) (< x0 x1) (< y0 y1))
      (multiple-value-bind (rtl rtr rbr rbl) (clamp-radii w h radii)
        (let ((ix 0d0) (iy 0d0) (ihw 0d0) (ihh 0d0)
               (itl 0d0) (itr 0d0) (ibr 0d0) (ibl 0d0)
               (has-inner nil))
          (declare (double-float ix iy ihw ihh itl itr ibr ibl))
          (when inner
            (destructuring-bind (jx jy jw jh jradii) inner
              (when (and (> jw 0) (> jh 0))
                (setf has-inner t
                      ix (+ jx (/ jw 2d0)) iy (+ jy (/ jh 2d0))
                      ihw (/ jw 2d0) ihh (/ jh 2d0))
                (multiple-value-setq (itl itr ibr ibl) (clamp-radii jw jh jradii)))))
          (let ((solid (logior (ash r 16) (ash g 8) b))
                (rmax (max rtl rtr rbr rbl))
                (inside-alpha (round opacity))
                ;; the alpha of each column in the rows where it depends
                ;; on the column only (-1 until known): where INNER
                ;; leaves out what is inside it, and where it does not
                ;; reach (or there is none)
                (cols-in nil) (cols-out nil))
            (declare (type (unsigned-byte 24) solid) (double-float rmax)
                     (type (integer 0 255) inside-alpha))
            (flet ((put (index alpha)
                     (declare (fixnum index) (type (integer 0 255) alpha))
                     (when (plusp alpha)
                       (setf (aref pixels index)
                             (if (>= alpha 255)
                                 solid
                                 (blend-pixel (aref pixels index) r g b alpha))))))
              (declare (inline put))
              (loop for py of-type fixnum from y0 below y1
                    do (let ((fy (+ py 0.5d0)) (sx0 x1) (sx1 x1))
                         (declare (fixnum sx0 sx1))
                         ;; the pixels away from the corners and the edges
                         ;; are covered: [SX0, SX1) of the row; with INNER,
                         ;; those well inside it are not: [SX0, SX1) is
                         ;; left as it is (the cover there is 0)
                         ;; (a pixel whose center is 0.51 or more inside
                         ;; INNER away from its corners is not covered: its
                         ;; distance to INNER is at most -0.51)
                         (when has-inner
                           (let ((ady (abs (- fy iy)))
                                 (m (max itl itr ibr ibl 0.51d0)))
                             (when (and (<= ady (- ihh 0.51d0)) (>= (- ihw m) 0d0))
                               (let ((a (max x0 (min x1 (ceiling (- ix (- ihw m) 0.5d0)))))
                                     (b (max x0 (min x1 (1+ (floor (- (+ ix (- ihw m)) 0.5d0)))))))
                                 (when (< a b) (setf sx0 a sx1 b))))))
                         (unless has-inner
                           (let ((ady (abs (- fy cy)))
                                 (lim (min (- hw rmax) (- hw (* 0.5d0 soft)))))
                             (when (and (<= ady (- hh rmax)) (<= (- ady hh) (* -0.5d0 soft))
                                        (>= lim 0d0))
                               (let ((a (max x0 (min x1 (ceiling (- cx lim 0.5d0)))))
                                     (b (max x0 (min x1 (1+ (floor (- (+ cx lim) 0.5d0)))))))
                                 (when (< a b) (setf sx0 a sx1 b))))))
                         ;; (where the nearest part of a rounded rectangle
                         ;; is its top or bottom edge, the distance is that
                         ;; of the row, QY - R: what RRECT-DISTANCE gives,
                         ;; to the bit, as the square root of QY^2 is QY;
                         ;; the left and right halves have their radii)
                         (multiple-value-bind (lr lq rr rq ilr ilq irr irq)
                             (let* ((dy (- fy cy)) (idy (- fy iy))
                                    (lr (if (< dy 0d0) rtl rbl)) (rr (if (< dy 0d0) rtr rbr))
                                    (ilr (if (< idy 0d0) itl ibl)) (irr (if (< idy 0d0) itr ibr)))
                               (declare (double-float dy idy lr rr ilr irr))
                               (values lr (- (abs dy) (- hh lr)) rr (- (abs dy) (- hh rr))
                                       ilr (- (abs idy) (- ihh ilr)) irr (- (abs idy) (- ihh irr))))
                           (declare (double-float lr lq rr rq ilr ilq irr irq))
                         ;; (where both distances are those of the row, the
                         ;; alpha is the same along it: kept for each half
                         ;; of each rectangle, -1 until known)
                         (let ((same-ll -1) (same-lr -1) (same-rl -1) (same-rr -1)
                               ;; (away from the corners, where the cover
                               ;; that the distance to the row gives is 1,
                               ;; the distance that counts is that to the
                               ;; column, the same in each such row: the
                               ;; alpha of a column is too.  So with
                               ;; INNER, where its cover that the row gives
                               ;; is 0, or 1 at least half a px past it)
                               (cols
                                 (when (and (<= lq 0d0) (<= rq 0d0)
                                            (>= (- 0.5d0 (/ (- lq lr) soft)) 1d0)
                                            (>= (- 0.5d0 (/ (- rq rr) soft)) 1d0))
                                   (flet ((cols () (make-array (- x1 x0) :element-type 'fixnum
                                                                         :initial-element -1)))
                                     (cond ((or (not has-inner)
                                                (and (> ilq 0d0) (> irq 0d0)
                                                     (>= (- ilq ilr) 0.5d0) (>= (- irq irr) 0.5d0)))
                                            (or cols-out (setf cols-out (cols))))
                                           ((and (<= ilq 0d0) (<= irq 0d0)
                                                 (<= (- ilq ilr) -0.5d0) (<= (- irq irr) -0.5d0))
                                            (or cols-in (setf cols-in (cols))))
                                           (t nil))))))
                           (declare (fixnum same-ll same-lr same-rl same-rr)
                                    (type (or null (simple-array fixnum (*))) cols))
                         (flet ((edge (px)
                                  (declare (fixnum px))
                                  (let* ((fx (+ px 0.5d0))
                                         (dx (- fx cx))
                                         (left (< dx 0d0))
                                         (r (if left lr rr)) (qy (if left lq rq))
                                         (same (<= (- (abs dx) (- hw r)) (min qy 0d0)))
                                         (idx (- fx ix))
                                         (ileft (< idx 0d0))
                                         (ir (if ileft ilr irr)) (iqy (if ileft ilq irq))
                                         (isame (or (not has-inner)
                                                    (<= (- (abs idx) (- ihw ir)) (min iqy 0d0))))
                                         (known (cond (cols (aref cols (- px x0)))
                                                      ((and same isame)
                                                       (if left
                                                           (if ileft same-ll same-lr)
                                                           (if ileft same-rl same-rr)))
                                                      (t -1))))
                                    (declare (double-float fx dx r qy idx ir iqy) (fixnum known))
                                    (if (>= known 0)
                                        (put (+ (* py width) px) known)
                                        (let* ((d (if same
                                                      (- qy r)
                                                      (rrect-distance fx fy cx cy hw hh
                                                                      rtl rtr rbr rbl)))
                                               (coverage (max 0d0 (min 1d0 (- 0.5d0 (/ d soft)))))
                                               (alpha 0))
                                          (declare (double-float d coverage)
                                                   (type (integer 0 255) alpha))
                                          (when (and has-inner (plusp coverage))
                                            (let ((di (if isame
                                                          (- iqy ir)
                                                          (rrect-distance fx fy ix iy ihw ihh
                                                                          itl itr ibr ibl))))
                                              (declare (double-float di))
                                              (setf coverage
                                                    (* coverage (max 0d0 (min 1d0 (+ 0.5d0 di)))))))
                                          (when (plusp coverage)
                                            (setf alpha (round (* coverage opacity)))
                                            (put (+ (* py width) px) alpha))
                                          (when cols (setf (aref cols (- px x0)) alpha))
                                          (when (and same isame)
                                            (if left
                                                (if ileft (setf same-ll alpha) (setf same-lr alpha))
                                                (if ileft (setf same-rl alpha) (setf same-rr alpha)))))))))
                           (declare (inline edge))
                           (loop for px of-type fixnum from x0 below sx0 do (edge px))
                           (unless has-inner
                             (if (>= inside-alpha 255)
                                 (fill pixels solid :start (+ (* py width) sx0)
                                                    :end (+ (* py width) sx1))
                                 (loop for index of-type fixnum from (+ (* py width) sx0)
                                         below (+ (* py width) sx1)
                                       do (put index inside-alpha))))
                           (loop for px of-type fixnum from sx1 below x1 do (edge px))))))))))))
    canvas))

;;; A transformed group (rotation, skew, a mirror): what it draws is drawn
;;; untransformed on two canvases, one white and one black.  Where the
;;; group covers a pixel with alpha A in a color C, the white canvas has
;;; C A + 255 (1 - A) and the black one C A: their difference gives what
;;; shows through.  The group is drawn twice as large (text at twice its
;;; size), and each pixel of CANVAS takes the mean of four points of the
;;; group under it, through the inverse matrix, each sampled bilinearly:
;;; sampling the group at its own size blurs it (text most).

(defun transform-bounds (a b c d e f x0 y0 x1 y1)
  "The bounding box of the rectangle X0 Y0 X1 Y1 through the matrix."
  (let ((xs '()) (ys '()))
    (dolist (p (list (cons x0 y0) (cons x1 y0) (cons x0 y1) (cons x1 y1)))
      (push (+ (* a (car p)) (* c (cdr p)) e) xs)
      (push (+ (* b (car p)) (* d (cdr p)) f) ys))
    (values (reduce #'min xs) (reduce #'min ys) (reduce #'max xs) (reduce #'max ys))))

(defun h3-point (h x y)
  "X, Y through the 3x3 matrix H (a row-major vector of 9), and its w."
  (let ((q (+ (* (svref h 6) x) (* (svref h 7) y) (svref h 8))))
    (values (/ (+ (* (svref h 0) x) (* (svref h 1) y) (svref h 2)) q)
            (/ (+ (* (svref h 3) x) (* (svref h 4) y) (svref h 5)) q)
            q)))

(defun h3-invert (h)
  "The inverse of the 3x3 matrix H, or NIL."
  (flet ((e (i) (coerce (svref h i) 'double-float)))
    (let* ((c0 (- (* (e 4) (e 8)) (* (e 5) (e 7))))
           (c1 (- (* (e 5) (e 6)) (* (e 3) (e 8))))
           (c2 (- (* (e 3) (e 7)) (* (e 4) (e 6))))
           (det (+ (* (e 0) c0) (* (e 1) c1) (* (e 2) c2))))
      (unless (< (abs det) 1d-12)
        (map 'vector (lambda (v) (/ v det))
             (list c0 (- (* (e 2) (e 7)) (* (e 1) (e 8))) (- (* (e 1) (e 5)) (* (e 2) (e 4)))
                   c1 (- (* (e 0) (e 8)) (* (e 2) (e 6))) (- (* (e 2) (e 3)) (* (e 0) (e 5)))
                   c2 (- (* (e 1) (e 6)) (* (e 0) (e 7))) (- (* (e 0) (e 4)) (* (e 1) (e 3)))))))))

(defun h3-bounds (h x0 y0 x1 y1)
  "The bounding box of the rectangle X0 Y0 X1 Y1 through the 3x3 matrix H,
or NIL when a corner goes behind the viewer."
  (let ((xs '()) (ys '()))
    (dolist (p (list (cons x0 y0) (cons x1 y0) (cons x0 y1) (cons x1 y1)))
      (multiple-value-bind (px py q) (h3-point h (car p) (cdr p))
        (when (<= q 1d-6) (return-from h3-bounds nil))
        (push px xs) (push py ys)))
    (values (reduce #'min xs) (reduce #'min ys) (reduce #'max xs) (reduce #'max ys))))

(defun canvas-draw-projected (canvas h x y w hh function)
  "CANVAS-DRAW-TRANSFORMED through the 3x3 matrix H."
  (when (canvas-recording canvas)
    (return-from canvas-draw-projected (record-op canvas (list 'canvas-draw-projected h x y w hh function))))
  (let ((inverse (h3-invert h)))
    (unless inverse (return-from canvas-draw-projected canvas))
    (multiple-value-bind (tx0 ty0 tx1 ty1) (h3-bounds h x y (+ x w) (+ y hh))
      (let ((px0 (if tx0 (max (canvas-clip-x0 canvas) (floor tx0)) (canvas-clip-x0 canvas)))
            (py0 (if tx0 (max (canvas-clip-y0 canvas) (floor ty0)) (canvas-clip-y0 canvas)))
            (px1 (if tx0 (min (canvas-clip-x1 canvas) (ceiling tx1)) (canvas-clip-x1 canvas)))
            (py1 (if tx0 (min (canvas-clip-y1 canvas) (ceiling ty1)) (canvas-clip-y1 canvas))))
        (when (and (< px0 px1) (< py0 py1))
          (multiple-value-bind (ux0 uy0 ux1 uy1) (h3-bounds inverse px0 py0 px1 py1)
            (let* ((lx0 (if ux0 (max (floor x) (1- (floor ux0))) (floor x)))
                   (ly0 (if ux0 (max (floor y) (1- (floor uy0))) (floor y)))
                   (lx1 (if ux0 (min (ceiling (+ x w)) (+ 1 (ceiling ux1))) (ceiling (+ x w))))
                   (ly1 (if ux0 (min (ceiling (+ y hh)) (+ 1 (ceiling uy1))) (ceiling (+ y hh))))
                   (lw (- lx1 lx0)) (lh (- ly1 ly0)))
              (when (and (plusp lw) (plusp lh) (<= (* lw lh) (* 4096 4096)))
                (let* ((zoom (if (<= (* lw lh) (* 2048 2048)) 2 1))
                       (zw (* zoom lw)) (zh (* zoom lh))
                       (white (make-canvas zw zh))
                       (black (canvas-clear (make-canvas zw zh) 0 0 0)))
                  (funcall function white (- lx0) (- ly0) (coerce zoom 'double-float))
                  (funcall function black (- lx0) (- ly0) (coerce zoom 'double-float))
                  (flet ((e (i) (coerce (svref inverse i) 'double-float)))
                    ;; texel u = zoom (gx / gw - lx0) = zoom (gx - lx0 gw) / gw
                    (composite-transformed canvas (canvas-pixels white) (canvas-pixels black)
                                           zw zh px0 py0 px1 py1
                                           (* zoom (- (e 0) (* lx0 (e 6))))
                                           (* zoom (- (e 3) (* ly0 (e 6))))
                                           (* zoom (- (e 1) (* lx0 (e 7))))
                                           (* zoom (- (e 4) (* ly0 (e 7))))
                                           (* zoom (- (e 2) (* lx0 (e 8))))
                                           (* zoom (- (e 5) (* ly0 (e 8))))
                                           zoom (e 6) (e 7) (e 8))))))))))
    canvas))

(defun canvas-draw-transformed (canvas a b c d e f x y w h function &optional homography)
  "Draw what FUNCTION draws through the matrix A B C D E F (the point x, y
goes to a x + c y + e, b x + d y + f), or, when HOMOGRAPHY is given,
through that 3x3 matrix (a row-major vector of 9).  What it draws lies in
the rectangle X Y W H.  FUNCTION is called with a canvas, an offset dx dy
that it adds to its coordinates, and a zoom by which it then multiplies
them."
  (when (canvas-recording canvas)
    (return-from canvas-draw-transformed (record-op canvas (list 'canvas-draw-transformed a b c d e f x y w h function homography))))
  (when homography
    (return-from canvas-draw-transformed
      (canvas-draw-projected canvas homography x y w h function)))
  (let* ((a (coerce a 'double-float)) (b (coerce b 'double-float))
         (c (coerce c 'double-float)) (d (coerce d 'double-float))
         (e (coerce e 'double-float)) (f (coerce f 'double-float))
         (det (- (* a d) (* b c))))
    (when (< (abs det) 1d-9) (return-from canvas-draw-transformed canvas))
    (let ((ia (/ d det)) (ic (/ (- c) det)) (ib (/ (- b) det)) (id (/ a det))
           (itx (/ (- (* c f) (* d e)) det)) (ity (/ (- (* b e) (* a f)) det)))
      (multiple-value-bind (tx0 ty0 tx1 ty1) (transform-bounds a b c d e f x y (+ x w) (+ y h))
        (let ((px0 (max (canvas-clip-x0 canvas) (floor tx0)))
              (py0 (max (canvas-clip-y0 canvas) (floor ty0)))
              (px1 (min (canvas-clip-x1 canvas) (ceiling tx1)))
              (py1 (min (canvas-clip-y1 canvas) (ceiling ty1))))
          (when (and (< px0 px1) (< py0 py1))
            ;; the part of the group that lands in that box
            (multiple-value-bind (ux0 uy0 ux1 uy1)
                (transform-bounds ia ib ic id itx ity px0 py0 px1 py1)
              (let* ((lx0 (max (floor x) (1- (floor ux0))))
                     (ly0 (max (floor y) (1- (floor uy0))))
                     (lx1 (min (ceiling (+ x w)) (+ 1 (ceiling ux1))))
                     (ly1 (min (ceiling (+ y h)) (+ 1 (ceiling uy1))))
                     (lw (- lx1 lx0)) (lh (- ly1 ly0)))
                (when (and (plusp lw) (plusp lh) (<= (* lw lh) (* 4096 4096)))
                  (let* ((zoom (if (<= (* lw lh) (* 2048 2048)) 2 1))
                         (zw (* zoom lw)) (zh (* zoom lh))
                         (white (make-canvas zw zh))
                         (black (canvas-clear (make-canvas zw zh) 0 0 0)))
                    (funcall function white (- lx0) (- ly0) (coerce zoom 'double-float))
                    (funcall function black (- lx0) (- ly0) (coerce zoom 'double-float))
                    (composite-transformed canvas (canvas-pixels white) (canvas-pixels black)
                                           zw zh px0 py0 px1 py1
                                           (* zoom ia) (* zoom ib) (* zoom ic) (* zoom id)
                                           (* zoom (- itx lx0)) (* zoom (- ity ly0))
                                           zoom)))))))))
    canvas))

(defun composite-transformed (canvas white black lw lh px0 py0 px1 py1 ia ib ic id itx ity
                              samples &optional (iw0 0d0) (iw1 0d0) (iw2 1d0))
  "Draw the group on WHITE and BLACK (LW x LH) over the pixels PX0..PX1,
PY0..PY1 of CANVAS; the inverse matrix gives the point of the group
(divided by IW0 x + IW1 y + IW2: a projective one).  Each pixel is the
mean of SAMPLES x SAMPLES points."
  (declare (type (simple-array (unsigned-byte 32) (*)) white black)
           (fixnum lw lh px0 py0 px1 py1 samples) (double-float ia ib ic id itx ity)
           (double-float iw0 iw1 iw2)
           (optimize (speed 3) (safety 0)))
  (let ((pixels (canvas-pixels canvas))
        (width (canvas-width canvas))
        (step (/ 1d0 samples))
        (weight (/ 1d0 (* samples samples)))
        (sums (make-array 6 :element-type 'double-float)))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels) (fixnum width)
             (double-float step weight)
             (type (simple-array double-float (6)) sums))
    (flet ((texel (array col row outside)
             (declare (type (simple-array (unsigned-byte 32) (*)) array) (fixnum col row)
                      (type (unsigned-byte 32) outside))
             (if (and (< -1 col lw) (< -1 row lh))
                 (aref array (+ (* row lw) col))
                 outside)))
      (declare (inline texel))
      (loop for py of-type fixnum from py0 below py1
            do (loop for px of-type fixnum from px0 below px1
                     do (let ((hit nil))
                          ;; sums: white r g b, black r g b
                          (fill sums 0d0)
                          (dotimes (sy samples)
                            (dotimes (sx samples)
                              (let* ((cx (+ px (* step (+ sx 0.5d0))))
                                     (cy (+ py (* step (+ sy 0.5d0))))
                                     (q (+ (* iw0 cx) (* iw1 cy) iw2))
                                     (q (if (> q 1d-9) q 1d-9))
                                     ;; the point of the group, from the texel centers
                                     (u (- (/ (+ (* ia cx) (* ic cy) itx) q) 0.5d0))
                                     (v (- (/ (+ (* ib cx) (* id cy) ity) q) 0.5d0)))
                                (declare (double-float cx cy q u v))
                                (if (and (> u -1d0) (> v -1d0) (< u (coerce lw 'double-float))
                                         (< v (coerce lh 'double-float)))
                                    (let* ((col (floor u)) (row (floor v))
                                           (fu (- u col)) (fv (- v row))
                                           (w00 (* weight (- 1 fu) (- 1 fv)))
                                           (w10 (* weight fu (- 1 fv)))
                                           (w01 (* weight (- 1 fu) fv))
                                           (w11 (* weight fu fv))
                                           (wa (texel white col row #xFFFFFF))
                                           (wb (texel white (1+ col) row #xFFFFFF))
                                           (wc (texel white col (1+ row) #xFFFFFF))
                                           (wd (texel white (1+ col) (1+ row) #xFFFFFF))
                                           (ka (texel black col row 0))
                                           (kb (texel black (1+ col) row 0))
                                           (kc (texel black col (1+ row) 0))
                                           (kd (texel black (1+ col) (1+ row) 0)))
                                      (declare (fixnum col row) (double-float fu fv w00 w10 w01 w11)
                                               (type (unsigned-byte 32) wa wb wc wd ka kb kc kd))
                                      (setf hit t)
                                      (loop for shift of-type fixnum in '(16 8 0)
                                            for i of-type fixnum from 0
                                            do (flet ((channel (p)
                                                        (declare (type (unsigned-byte 32) p))
                                                        (coerce (ldb (byte 8 shift) p) 'double-float)))
                                                 (incf (aref sums i)
                                                       (+ (* w00 (channel wa)) (* w10 (channel wb))
                                                          (* w01 (channel wc)) (* w11 (channel wd))))
                                                 (incf (aref sums (+ i 3))
                                                       (+ (* w00 (channel ka)) (* w10 (channel kb))
                                                          (* w01 (channel kc)) (* w11 (channel kd)))))))
                                    ;; outside the group: nothing (white over black)
                                    (dotimes (i 3) (incf (aref sums i) (* weight 255d0)))))))
                          (when hit
                            (let* ((index (+ (* py width) px))
                                   (dst (aref pixels index))
                                   (result 0))
                              (declare (fixnum index) (type (unsigned-byte 32) dst result))
                              (loop for shift of-type fixnum in '(16 8 0)
                                    for i of-type fixnum from 0
                                    do (let* ((wv (aref sums i)) (kv (aref sums (+ i 3)))
                                              (out (+ kv (* (coerce (ldb (byte 8 shift) dst) 'double-float)
                                                            (/ (max 0d0 (- wv kv)) 255d0)))))
                                         (declare (double-float wv kv out))
                                         (setf result
                                               (logior result
                                                       (ash (max 0 (min 255 (round out))) shift)))))
                              (setf (aref pixels index) result))))))))
  canvas)

;;; A layer saves the pixels of a region; when it ends, what was drawn in
;;; the region is kept only where the rounded rectangle covers it, and with
;;; the layer's opacity.  This gives rounded clips and group opacity.

(defun gradient-stops-vector (stops)
  "The gradient STOPS (position r g b a) as a vector of doubles, five for
each stop (GRADIENT-STOPS-COLOR)."
  (let ((vector (make-array (* 5 (length stops)) :element-type 'double-float))
        (i 0))
    (dolist (stop stops vector)
      (dotimes (k 5)
        (setf (aref vector i) (coerce (nth k stop) 'double-float))
        (incf i)))))

(declaim (inline gradient-stops-color))
(defun gradient-stops-color (stops tt &optional repeating)
  "The color (values r g b a), r g b 0..255 and a 0..1, of the gradient
STOPS (GRADIENT-STOPS-VECTOR) at TT.  REPEATING: the stops repeat."
  (declare (type (simple-array double-float (*)) stops) (double-float tt)
           (optimize (speed 3) (safety 0)))
  (let* ((n (length stops))
         (first (aref stops 0)) (last (aref stops (- n 5))))
    (when (and repeating (> (- last first) 1d-9))
      (setf tt (+ first (mod (- tt first) (- last first)))))
    (let ((lower 0) (upper 0))
      (declare (fixnum lower upper))
      (loop for i of-type fixnum from 0 below n by 5
            do (if (<= (aref stops i) tt)
                   (setf lower i upper i)
                   (progn (setf upper i) (return))))
      (let* ((span (- (aref stops upper) (aref stops lower)))
             (f (if (plusp span) (/ (- tt (aref stops lower)) span) 0d0)))
        (flet ((mix (k)
                 (let ((a (aref stops (+ lower k))) (b (aref stops (+ upper k))))
                   (+ a (* f (- b a))))))
          (declare (inline mix))
          (values (mix 1) (mix 2) (mix 3) (max 0d0 (min 1d0 (mix 4)))))))))

(declaim (inline packed-color))
(defun packed-color (r g b a)
  "The color R G B (reals 0..255) at A (0..1) as (values #xRRGGBB alpha),
both rounded to integers, alpha 0..255."
  (flet ((octet (x)
           ;; (the range told to the compiler: ROUND neither conses nor
           ;; calls out)
           (the (integer 0 255) (round (max 0d0 (min 255d0 (float x 1d0)))))))
    (declare (inline octet))
    (values (logior (ash (octet r) 16) (ash (octet g) 8) (octet b))
            (octet (* 255 a)))))

(defun tiles-color-function (tiles &optional packed)
  "A function of a point x, y that gives the color (values r g b a) of
TILES there, or NIL outside them.  TILES: (kind tx ty tw th period-x
period-y . data), the first tile TX TY TW TH (repeated every PERIOD-X,
PERIOD-Y along the axes; NIL: not repeated) of an image: KIND :linear, DATA (angle stops
repeating) (STOPS: (position r g b a)); :radial, DATA (cx cy rx ry stops
repeating), the center from the tile's corner; :conic, DATA (cx cy angle
stops repeating); :image, DATA (image).
PACKED: a function of the pixel px, py (integers; the point is its
center) that gives the color as PACKED-COLOR does, without boxing a
number (CANVAS-FILL-GRADIENT-TILES calls it for each pixel)."
  (destructuring-bind (kind tx ty tw th period-x period-y &rest data) tiles
    (let ((tx (coerce tx 'double-float)) (ty (coerce ty 'double-float))
          (tw (coerce tw 'double-float)) (th (coerce th 'double-float))
          (period-x (and period-x (coerce period-x 'double-float)))
          (period-y (and period-y (coerce period-y 'double-float))))
      (declare (double-float tx ty tw th))
      (flet ((local (p origin period)
               ;; P from the origin of the tile it is in (in a gap between
               ;; the tiles with background-repeat space when not below
               ;; the size of the tile)
               (declare (double-float p origin))
               (if period
                   (mod (- p origin) (the double-float period))
                   (- p origin)))
             (inside (u size)
               (declare (double-float u size))
               (not (or (< u 0d0) (>= u size)))))
        (declare (inline local inside))
        (macrolet ((color-lambda ((u v) &body body)
                     ;; BODY gives (values r g b a) at U, V in the tile
                     `(if packed
                          (lambda (px py)
                            (declare (fixnum px py))
                            (let ((,u (local (+ px 0.5d0) tx period-x))
                                  (,v (local (+ py 0.5d0) ty period-y)))
                              (declare (double-float ,u ,v))
                              (if (and (inside ,u tw) (inside ,v th))
                                  (multiple-value-bind (r g b a) (progn ,@body)
                                    (packed-color r g b a))
                                  nil)))
                          (lambda (x y)
                            (let ((,u (local (coerce x 'double-float) tx period-x))
                                  (,v (local (coerce y 'double-float) ty period-y)))
                              (declare (double-float ,u ,v))
                              (if (and (inside ,u tw) (inside ,v th))
                                  (progn ,@body)
                                  nil))))))
          (if (or (< tw 1d-6) (< th 1d-6) (and (not (eq kind :image)) (null (car (last data 2)))))
              (lambda (x y) (declare (ignore x y)) nil)
              (ecase kind
                (:linear
                 (destructuring-bind (angle stops repeating) data
                   (multiple-value-bind (dx dy) (gradient-axis angle)
                     (let ((stops (gradient-stops-vector stops))
                           (length (+ (abs (* tw dx)) (abs (* th dy)))))
                       (declare (double-float dx dy length))
                       (if (and packed
                                (<= (abs (* dx tw)) (* 1d-9 length)))
                           ;; a vertical gradient (to bottom: dx is not quite
                           ;; 0): the same color along a row (the pixels are
                           ;; given row by row)
                           (let ((row nil) (row-rgb 0) (row-alpha 0))
                             (declare (type (unsigned-byte 24) row-rgb)
                                      (type (integer 0 255) row-alpha))
                             (lambda (px py)
                               (declare (fixnum px py))
                               (let ((u (local (+ px 0.5d0) tx period-x)))
                                 (declare (double-float u))
                                 (when (inside u tw)
                                   (unless (eql row py)
                                     (let ((v (local (+ py 0.5d0) ty period-y)))
                                       (declare (double-float v))
                                       (setf row nil)
                                       (when (inside v th)
                                         (multiple-value-setq (row-rgb row-alpha)
                                           (multiple-value-bind (r g b a)
                                               (gradient-stops-color
                                                stops
                                                (if (plusp length)
                                                    (+ 0.5d0 (/ (* (- v (/ th 2)) dy) length))
                                                    0d0)
                                                repeating)
                                             (packed-color r g b a)))
                                         (setf row py))))
                                   (and row (values row-rgb row-alpha))))))
                       (color-lambda (u v)
                         (gradient-stops-color
                          stops
                          (if (plusp length)
                              (+ 0.5d0 (/ (+ (* (- u (/ tw 2)) dx) (* (- v (/ th 2)) dy))
                                          length))
                              0d0)
                          repeating)))))))
                (:radial
                 (destructuring-bind (cx cy rx ry stops repeating) data
                   (let ((stops (gradient-stops-vector stops))
                         (cx (coerce cx 'double-float)) (cy (coerce cy 'double-float))
                         (rx (coerce rx 'double-float)) (ry (coerce ry 'double-float)))
                     (declare (double-float cx cy rx ry))
                     (color-lambda (u v)
                       (gradient-stops-color
                        stops
                        (if (and (plusp rx) (plusp ry))
                            (let ((p (/ (- u cx) rx)) (q (/ (- v cy) ry)))
                              (sqrt (+ (* p p) (* q q))))
                            1d300)
                        (and repeating (plusp rx) (plusp ry)))))))
                (:conic
                 (destructuring-bind (cx cy angle stops repeating) data
                   (let ((stops (gradient-stops-vector stops)))
                     (color-lambda (u v)
                       (let ((du (- u cx)) (dv (- v cy)))
                         (gradient-stops-color
                          stops
                          (coerce (mod (/ (- (* (atan du (- dv)) (/ 180d0 pi)) angle) 360d0)
                                       1d0)
                                  'double-float)
                          repeating))))))
                (:image
                 (let* ((image (first data))
                        (source (image-data image))
                        (iw (image-width image)) (ih (image-height image)))
                   (declare (type (simple-array (unsigned-byte 32) (*)) source)
                            (fixnum iw ih))
                   (color-lambda (u v)
                     (if (and (plusp iw) (plusp ih))
                         (let* ((sx (max 0 (min (1- iw) (floor (* u iw) tw))))
                                (sy (max 0 (min (1- ih) (floor (* v ih) th))))
                                (p (aref source (+ (* sy iw) sx))))
                           (values (ldb (byte 8 16) p) (ldb (byte 8 8) p) (ldb (byte 8 0) p)
                                   (/ (ldb (byte 8 24) p) 255d0)))
                         (values 0 0 0 0d0))))))))))))

(defun mask-layer-alpha-function (layer)
  "A function of a point x, y that gives the alpha (0..1) of the mask
LAYER there: (composite mode clip tiles), CLIP (x y w h) out of which it
is transparent (NIL: no clip), TILES (TILES-COLOR-FUNCTION; NIL:
transparent), MODE :alpha or :luminance."
  (destructuring-bind (composite mode clip tiles) layer
    (declare (ignore composite))
    (if (null tiles)
        (lambda (x y) (declare (ignore x y)) 0d0)
        (let ((color (tiles-color-function tiles))
              (luminance (eq mode :luminance)))
          (destructuring-bind (&optional (cx 0) (cy 0) (cw 0) (ch 0)) clip
            (lambda (x y)
              (if (and clip (or (< x cx) (< y cy) (>= x (+ cx cw)) (>= y (+ cy ch))))
                  0d0
                  (multiple-value-bind (r g b a) (funcall color x y)
                    (cond ((null r) 0d0)
                          (luminance
                           (* a (/ (+ (* 0.2125d0 r) (* 0.7154d0 g) (* 0.0721d0 b)) 255d0)))
                          (t a))))))))))

(defun mask-composite (operator source destination)
  "The alpha of a mask layer SOURCE put on the layers under it,
DESTINATION, with the mask-composite OPERATOR."
  (ecase operator
    (:add (+ source (* destination (- 1 source))))
    (:subtract (* source (- 1 destination)))
    (:intersect (* source destination))
    (:exclude (+ (* source (- 1 destination)) (* destination (- 1 source))))))

(defun mask-alpha-function (mask)
  "A function of a point x, y that gives the alpha (0..1) of MASK there:
a list of groups whose alphas are added, a group a list of layers
\(MASK-LAYER-ALPHA-FUNCTION) top first, each put on those under it with
its mask-composite operator (the bottom layer's is not used)."
  (let ((groups (mapcar (lambda (group)
                          (reverse (mapcar (lambda (layer)
                                             (cons (first layer)
                                                   (mask-layer-alpha-function layer)))
                                           group)))
                        mask)))
    (lambda (x y)
      (let ((sum 0d0))
        (dolist (group groups)
          (let ((alpha (funcall (cdr (first group)) x y)))
            (dolist (layer (rest group))
              (setf alpha (mask-composite (car layer) (funcall (cdr layer) x y) alpha)))
            (incf sum alpha)))
        (min 1d0 sum)))))

(defun canvas-fill-gradient-tiles (canvas x y w h tiles)
  "Fill the rectangle with the gradient TILES (TILES-COLOR-FUNCTION)."
  (when (canvas-recording canvas)
    (return-from canvas-fill-gradient-tiles (record-op canvas (list 'canvas-fill-gradient-tiles x y w h tiles))))
  (let ((pixels (canvas-pixels canvas))
        (width (canvas-width canvas))
        (x0 (max (canvas-clip-x0 canvas) (round x)))
        (y0 (max (canvas-clip-y0 canvas) (round y)))
        (x1 (min (canvas-clip-x1 canvas) (round (+ x w))))
        (y1 (min (canvas-clip-y1 canvas) (round (+ y h))))
        (color (tiles-color-function tiles t)))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
             (fixnum width x0 y0 x1 y1) (function color))
    (when (and (< x0 x1) (< y0 y1))
      (loop for py of-type fixnum from y0 below y1
            do (loop for px of-type fixnum from x0 below x1
                     do (multiple-value-bind (rgb alpha)
                            (funcall color px py)
                          ;; (an alpha that rounds to 0 leaves the pixel as it is)
                          (when (and rgb (plusp alpha))
                            (let ((index (+ (* py width) px)))
                              (setf (aref pixels index)
                                    (blend-pixel (aref pixels index) (ldb (byte 8 16) rgb)
                                                 (ldb (byte 8 8) rgb) (ldb (byte 8 0) rgb)
                                                 alpha))))))))
    canvas))

(defun canvas-push-layer (canvas x y w h radii opacity &optional mask)
  "What is drawn until CANVAS-POP-LAYER is clipped to the rounded rectangle
and drawn with OPACITY.  MASK (MASK-ALPHA-FUNCTION): an image whose alpha
masks it too."
  (when (canvas-recording canvas)
    (record-push-layer canvas (list x y w h radii opacity mask))
    (return-from canvas-push-layer (canvas-push-clip canvas x y w h)))
  (canvas-push-clip canvas x y w h)
  (let* ((x0 (canvas-clip-x0 canvas)) (y0 (canvas-clip-y0 canvas))
         (x1 (canvas-clip-x1 canvas)) (y1 (canvas-clip-y1 canvas))
         ;; an empty clip saves nothing (and draws nothing)
         (empty (or (<= x1 x0) (<= y1 y0)))
         (lw (if empty 0 (- x1 x0))) (lh (if empty 0 (- y1 y0)))
         (saved (make-array (* lw lh) :element-type '(unsigned-byte 32)))
         (pixels (canvas-pixels canvas))
         (width (canvas-width canvas)))
    (dotimes (row lh)
      (replace saved pixels :start1 (* row lw)
                            :start2 (+ (* (+ y0 row) width) x0)
                            :end2 (+ (* (+ y0 row) width) x1)))
    ;; mark the clip entry as a layer
    (setf (first (canvas-clips canvas))
          (append (first (canvas-clips canvas))
                  (list (list saved x0 y0 lw lh
                              (coerce x 'double-float) (coerce y 'double-float)
                              (coerce w 'double-float) (coerce h 'double-float)
                              radii opacity mask))))
    canvas))

(defun canvas-pop-layer (canvas)
  (when (canvas-recording canvas)
    (record-pop-layer canvas)
    (return-from canvas-pop-layer (canvas-pop-clip canvas)))
  (let* ((entry (first (canvas-clips canvas)))
         (layer (fifth entry)))
    (when layer
      (destructuring-bind (saved x0 y0 lw lh x y w h radii opacity mask) layer
        (declare (type (simple-array (unsigned-byte 32) (*)) saved)
                 (fixnum x0 y0 lw lh) (double-float x y w h))
        (let ((pixels (canvas-pixels canvas))
              (width (canvas-width canvas))
              (rounded (and radii (some #'plusp radii)))
              (cx (+ x (/ w 2))) (cy (+ y (/ h 2))) (hw (/ w 2)) (hh (/ h 2))
              (alpha (coerce (max 0 (min 1 opacity)) 'double-float))
              (mask-alpha (and mask (mask-alpha-function mask))))
          (declare (fixnum width) (double-float cx cy hw hh alpha)
                   (type (simple-array (unsigned-byte 32) (*)) pixels))
          (multiple-value-bind (rtl rtr rbr rbl)
              (if rounded (clamp-radii w h radii) (values 0d0 0d0 0d0 0d0))
            (declare (double-float rtl rtr rbr rbl))
            ;; PLAIN: the pixels the layer covers fully are left as they are
            ;; (all of them when it is not rounded)
            (let ((plain (and (>= alpha 1d0) (null mask-alpha)))
                  (rmax (max rtl rtr rbr rbl)))
              (declare (double-float rmax))
              (unless (and plain (not rounded))
                (dotimes (row lh)
                  (let ((skip0 lw) (skip1 lw))
                    (declare (fixnum skip0 skip1))
                    (when plain
                      (let ((ady (abs (- (+ y0 row 0.5d0) cy)))
                            (lim (min (- hw rmax) (- hw 0.5d0))))
                        (when (and (<= ady (- hh rmax)) (<= (- ady hh) -0.5d0) (>= lim 0d0))
                          (let ((a (max 0 (min lw (- (ceiling (- cx lim 0.5d0)) x0))))
                                (b (max 0 (min lw (- (1+ (floor (- (+ cx lim) 0.5d0))) x0)))))
                            (when (< a b) (setf skip0 a skip1 b))))))
                    (let ((col 0))
                      (declare (fixnum col))
                      (loop while (< col lw)
                            do (if (= col skip0)
                                   (setf col skip1)
                                   (let* ((px (+ x0 col)) (py (+ y0 row))
                                          (coverage
                                            (* alpha
                                               (if rounded
                                                   (max 0d0 (min 1d0
                                                                 (- 0.5d0 (rrect-distance
                                                                           (+ px 0.5d0) (+ py 0.5d0)
                                                                           cx cy hw hh rtl rtr rbr rbl))))
                                                   1d0)
                                               (if mask-alpha
                                                   (funcall mask-alpha (+ px 0.5d0) (+ py 0.5d0))
                                                   1d0))))
                                     (declare (fixnum px py) (double-float coverage))
                                     (when (< coverage 1d0)
                                       (let* ((index (+ (* py width) px))
                                              (old (aref saved (+ (* row lw) col)))
                                              (new (aref pixels index)))
                                         (setf (aref pixels index)
                                               (if (<= coverage 0d0)
                                                   old
                                                   (blend-pixel old (ldb (byte 8 16) new)
                                                                (ldb (byte 8 8) new)
                                                                (ldb (byte 8 0) new)
                                                                (round (* 255 coverage)))))))
                                     (incf col)))))))))))))
    (canvas-pop-clip canvas)))

(defun canvas-fill-polygon (canvas points r g b &optional (a 1))
  "Fill the polygon POINTS (a list x0 y0 x1 y1 ..., closed, the nonzero
rule) with the color R,G,B (0..255) at opacity A (0..1), its edges
antialiased: the coverage of a pixel is exact across and from 16 rows of
samples down."
  (when (canvas-recording canvas)
    (return-from canvas-fill-polygon (record-op canvas (list 'canvas-fill-polygon points r g b a))))
  (let* ((n (floor (length points) 2))
         (xs (make-array n :element-type 'double-float))
         (ys (make-array n :element-type 'double-float))
         (opacity (max 0d0 (min 1d0 (coerce a 'double-float)))))
    (loop for i from 0 for (px py) on points by #'cddr
          while (< i n)
          do (setf (aref xs i) (coerce px 'double-float) (aref ys i) (coerce py 'double-float)))
    (when (and (>= n 3) (plusp opacity))
      (let* ((pixels (canvas-pixels canvas))
             (width (canvas-width canvas))
             (px0 (max (canvas-clip-x0 canvas) (floor (reduce #'min xs))))
             (px1 (min (canvas-clip-x1 canvas) (ceiling (reduce #'max xs))))
             (py0 (max (canvas-clip-y0 canvas) (floor (reduce #'min ys))))
             (py1 (min (canvas-clip-y1 canvas) (ceiling (reduce #'max ys))))
             (cells (max 0 (- px1 px0)))
             (row (make-array (1+ cells) :element-type 'double-float))
             (crossings '()))
        (declare (type (simple-array (unsigned-byte 32) (*)) pixels))
        (when (and (< px0 px1) (< py0 py1))
          (flet ((cover (from to weight)
                   ;; add WEIGHT times the part of each cell between FROM and TO
                   (let ((from (max from (coerce px0 'double-float)))
                         (to (min to (coerce px1 'double-float))))
                     (when (< from to)
                       (let ((c0 (- (floor from) px0)) (c1 (- (floor to) px0)))
                         (if (= c0 c1)
                             (incf (aref row c0) (* weight (- to from)))
                             (progn
                               (incf (aref row c0) (* weight (- (+ px0 c0 1) from)))
                               (loop for c from (1+ c0) below c1
                                     do (incf (aref row c) weight))
                               (when (< c1 cells)
                                 (incf (aref row c1) (* weight (- to (+ px0 c1))))))))))))
            (loop for py from py0 below py1
                  do (fill row 0d0)
                     (dotimes (k 16)
                       (let ((sy (+ py (/ (+ k 0.5d0) 16))))
                         (setf crossings '())
                         (dotimes (i n)
                           (let* ((j (if (= i (1- n)) 0 (1+ i)))
                                  (ya (aref ys i)) (yb (aref ys j)))
                             (when (or (and (<= ya sy) (< sy yb)) (and (<= yb sy) (< sy ya)))
                               (let ((xa (aref xs i)) (xb (aref xs j)))
                                 (push (cons (+ xa (* (- sy ya) (/ (- xb xa) (- yb ya))))
                                             (if (< ya yb) 1 -1))
                                       crossings)))))
                         (setf crossings (sort crossings #'< :key #'car))
                         (let ((winding 0) (start 0d0))
                           (dolist (c crossings)
                             (let ((before winding))
                               (incf winding (cdr c))
                               (cond ((and (zerop before) (/= winding 0)) (setf start (car c)))
                                     ((and (/= before 0) (zerop winding))
                                      (cover start (car c) (/ 1d0 16)))))))))
                     (loop for c from 0 below cells
                           do (let ((alpha (round (* 255 opacity (min 1d0 (aref row c))))))
                                (when (plusp alpha)
                                  (let ((index (+ (* py width) px0 c)))
                                    (setf (aref pixels index)
                                          (blend-pixel (aref pixels index) r g b alpha)))))))))))
    canvas))

(defun canvas-fill-mask (canvas image x y w h r g b &optional (a 1))
  "Fill the rectangle with the color where IMAGE (scaled to it) is opaque."
  (when (canvas-recording canvas)
    (return-from canvas-fill-mask (record-op canvas (list 'canvas-fill-mask image x y w h r g b a))))
  (let* ((pixels (canvas-pixels canvas))
         (width (canvas-width canvas))
         (source (image-data image))
         (iw (image-width image)) (ih (image-height image))
         (x0 (round x)) (y0 (round y))
         (dw (max 1 (- (round (+ x w)) x0))) (dh (max 1 (- (round (+ y h)) y0)))
         (px0 (max (canvas-clip-x0 canvas) x0)) (py0 (max (canvas-clip-y0 canvas) y0))
         (px1 (min (canvas-clip-x1 canvas) (+ x0 dw)))
         (py1 (min (canvas-clip-y1 canvas) (+ y0 dh)))
         (opacity (max 0 (min 1 a))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels source))
    (when (and (plusp iw) (plusp ih))
      (loop for py from py0 below py1
            do (let ((sy (min (1- ih) (floor (* (- py y0) ih) dh))))
                 (loop for px from px0 below px1
                       do (let* ((sx (min (1- iw) (floor (* (- px x0) iw) dw)))
                                 (alpha (round (* opacity (ldb (byte 8 24)
                                                              (aref source (+ (* sy iw) sx)))))))
                            (when (plusp alpha)
                              (let ((index (+ (* py width) px)))
                                (setf (aref pixels index)
                                      (blend-pixel (aref pixels index) r g b
                                                   (min 255 alpha))))))))))
    canvas))

(defun svg-octets-p (octets)
  "True when the file in OCTETS looks like an SVG document."
  (let ((tag (map '(vector (unsigned-byte 8)) #'char-code "<svg")))
    (search-octets tag octets :end (min (length octets) 1024))))

(defun svg-use-supported-p ()
  "False: the rasterizer does not follow <use> (the caller expands them)."
  nil)

(defun svg-text-supported-p ()
  "False: the rasterizer does not draw <text> (the caller draws it)."
  nil)

(defun svg-marker-supported-p ()
  "False: the rasterizer does not draw markers (the caller writes them out)."
  nil)

(defun svg-image-supported-p ()
  "False: the rasterizer does not draw <image> (the caller draws it)."
  nil)

(defun svg-filter-supported-p ()
  "False: the rasterizer ignores filters (the caller applies them)."
  nil)

(defun svg-clip-supported-p ()
  "False: the rasterizer ignores clip-path (the caller clips the layers)."
  nil)

(defun spaced-arc-flags (data)
  "The SVG path DATA with the two flags of every elliptical arc set apart
by spaces.  (\"a5 5 0 110-10\" is valid and common in minified files; the
rasterizer reads the flags as part of a number.)"
  (declare (string data))
  (if (not (find-if (lambda (c) (char-equal c #\a)) data))
      data
      (with-output-to-string (out)
        (let ((i 0) (n (length data)) (command nil) (argument 0))
          (flet ((separator-p (c) (or (char= c #\,) (char= c #\Space) (char= c #\Tab)
                                      (char= c #\Newline) (char= c #\Return)))
                 (number-end (start)
                   ;; the end of the number that starts at START
                   (let ((j start) (dot nil))
                     (when (and (< j n) (find (char data j) "+-")) (incf j))
                     (loop while (< j n)
                           do (let ((c (char data j)))
                                (cond ((digit-char-p c) (incf j))
                                      ((and (char= c #\.) (not dot)) (setf dot t) (incf j))
                                      ((and (char-equal c #\e) (< (1+ j) n)
                                            (or (digit-char-p (char data (1+ j)))
                                                (find (char data (1+ j)) "+-")))
                                       (incf j 2) (setf dot t))
                                      (t (return)))))
                     j)))
            (loop while (< i n)
                  do (let ((c (char data i)))
                       (cond
                         ((alpha-char-p c)
                          (setf command c argument 0)
                          (write-char c out) (incf i))
                         ((separator-p c) (write-char #\Space out) (incf i))
                         ((and command (char-equal command #\a))
                          (cond ((member (mod argument 7) '(3 4))
                                 ;; a flag: one character
                                 (write-char c out) (write-char #\Space out) (incf i))
                                (t (let ((end (max (1+ i) (number-end i))))
                                     (write-string data out :start i :end end)
                                     (write-char #\Space out)
                                     (setf i end))))
                          (incf argument))
                         (t (write-char c out) (incf i))))))))))

(defun svg-for-rasterizer (octets)
  "The SVG document in OCTETS with its path data written as the rasterizer
needs them (SPACED-ARC-FLAGS), and its color keywords as #rrggbb
(nanosvg knows only a few names and draws the others gray)."
  (let* ((latin1 (map 'string #'code-char octets))
         (text (svg-with-hex-colors latin1))
         (changed (not (eq text latin1))))
    (let ((result
            (with-output-to-string (out)
              (let ((start 0))
                (loop
                  (let* ((at (search " d=" text :start2 start))
                         (quote (and at (< (+ at 3) (length text)) (char text (+ at 3))))
                         (end (and quote (find quote "\"'")
                                   (position quote text :start (+ at 4)))))
                    (unless end
                      (write-string text out :start start)
                      (return))
                    (let* ((data (subseq text (+ at 4) end))
                           (spaced (spaced-arc-flags data)))
                      (unless (eq spaced data) (setf changed t))
                      (write-string text out :start start :end (+ at 4))
                      (write-string spaced out)
                      (setf start end))))))))
      (if changed
          (map '(simple-array (unsigned-byte 8) (*)) #'char-code result)
          octets))))

(defun decode-svg (octets width height)
  "Rasterize the SVG document in OCTETS at WIDTH x HEIGHT px."
  (unless (ensure-sdl-image)
    (return-from decode-svg nil))
  (setf octets (svg-for-rasterizer octets))
  (handler-case
      (let ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
        (cffi:with-pointer-to-vector-data (base octets)
          (let ((io (cffi:foreign-funcall "SDL_IOFromConstMem" :pointer base
                                          :unsigned-long (length octets) :pointer)))
            (unless (cffi:null-pointer-p io)
              (unwind-protect
                   (let ((surface (cffi:foreign-funcall "IMG_LoadSizedSVG_IO" :pointer io
                                                        :int (max 1 (round width))
                                                        :int (max 1 (round height)) :pointer)))
                     (unwind-protect (sdl-surface-to-image surface)
                       (cffi:foreign-funcall "SDL_DestroySurface" :pointer surface :void)))
                (cffi:foreign-funcall "SDL_CloseIO" :pointer io :uint8))))))
    (error () nil)))

(defun canvas-keeps-pixels-p (canvas)
  "True when what is drawn on CANVAS stays in its pixels until drawn over
\(a frame may draw again only what changed): not while it is recorded."
  (null (canvas-recording canvas)))

;;; ---- pixels for the 2D context of <canvas> (clairn/canvas)

(defun canvas-coverage (canvas)
  "How dark each pixel of CANVAS is (255 - blue): what was drawn in black
on white, as coverage octets."
  (let ((pixels (canvas-pixels canvas)))
   (let ((out (make-array (length pixels) :element-type '(unsigned-byte 8))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels))
    (dotimes (i (length pixels) out)
      (setf (aref out i) (- 255 (ldb (byte 8 0) (aref pixels i))))))))

(defun image-rgba-octets (image)
  "The pixels of IMAGE as RGBA octets (not premultiplied), or NIL."
  (let ((data (image-data image)))
    (when (typep data '(simple-array (unsigned-byte 32) (*)))
      (let ((out (make-array (* 4 (length data)) :element-type '(unsigned-byte 8))))
        (dotimes (i (length data) out)
          (let ((p (aref data i)))
            (setf (aref out (* 4 i)) (ldb (byte 8 16) p)
                  (aref out (+ 1 (* 4 i))) (ldb (byte 8 8) p)
                  (aref out (+ 2 (* 4 i))) (ldb (byte 8 0) p)
                  (aref out (+ 3 (* 4 i))) (ldb (byte 8 24) p))))))))

(defun make-image-from-rgba (width height octets)
  "An IMAGE of the RGBA octets (not premultiplied) WIDTH x HEIGHT."
  (let* ((n (* width height))
         (pixels (make-array n :element-type '(unsigned-byte 32)))
         (octets (coerce octets '(simple-array (unsigned-byte 8) (*)))))
    (declare (fixnum n) (type (simple-array (unsigned-byte 8) (*)) octets))
    (dotimes (i n)
      (let ((o (* 4 i)))
        (declare (fixnum o))
        (setf (aref pixels i)
              (logior (ash (aref octets (+ o 3)) 24) (ash (aref octets o) 16)
                      (ash (aref octets (+ o 1)) 8) (aref octets (+ o 2))))))
    (make-image :width width :height height :data pixels)))
