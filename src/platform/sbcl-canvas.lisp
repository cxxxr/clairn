;;;; Drawing on SBCL: a software canvas (a pixel buffer), image decoding
;;;; with SDL2_image, and PNG output with zlib.

(in-package :clairn.platform)

(defstruct (canvas (:constructor %make-canvas))
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (pixels nil :type (simple-array (unsigned-byte 32) (*)))   ; #x00RRGGBB
  ;; the clip rectangle and the stack of outer ones
  (clip-x0 0 :type fixnum) (clip-y0 0 :type fixnum)
  (clip-x1 0 :type fixnum) (clip-y1 0 :type fixnum)
  (clips '()))

(defun make-canvas (width height)
  (let ((width (max 1 width)) (height (max 1 height)))
    (%make-canvas :width width :height height
                  :pixels (make-array (* width height) :element-type '(unsigned-byte 32)
                                                       :initial-element #xFFFFFF)
                  :clip-x1 width :clip-y1 height)))

(defun canvas-clear (canvas r g b)
  (fill (canvas-pixels canvas) (logior (ash r 16) (ash g 8) b))
  (setf (canvas-clip-x0 canvas) 0 (canvas-clip-y0 canvas) 0
        (canvas-clip-x1 canvas) (canvas-width canvas)
        (canvas-clip-y1 canvas) (canvas-height canvas)
        (canvas-clips canvas) '())
  canvas)

(defun canvas-push-clip (canvas x y w h)
  (push (list (canvas-clip-x0 canvas) (canvas-clip-y0 canvas)
              (canvas-clip-x1 canvas) (canvas-clip-y1 canvas))
        (canvas-clips canvas))
  (let ((x0 (round x)) (y0 (round y)) (x1 (round (+ x w))) (y1 (round (+ y h))))
    (setf (canvas-clip-x0 canvas) (max (canvas-clip-x0 canvas) x0)
          (canvas-clip-y0 canvas) (max (canvas-clip-y0 canvas) y0)
          (canvas-clip-x1 canvas) (max (canvas-clip-x0 canvas)
                                       (min (canvas-clip-x1 canvas) x1))
          (canvas-clip-y1 canvas) (max (canvas-clip-y0 canvas)
                                       (min (canvas-clip-y1 canvas) y1)))))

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
  (let* ((inverse (- 255 alpha))
         (dr (ldb (byte 8 16) dst)) (dg (ldb (byte 8 8) dst)) (db (ldb (byte 8 0) dst)))
    (logior (ash (floor (+ (* r alpha) (* dr inverse) 127) 255) 16)
            (ash (floor (+ (* g alpha) (* dg inverse) 127) 255) 8)
            (floor (+ (* b alpha) (* db inverse) 127) 255))))

(defun canvas-fill-rect (canvas x y w h r g b &optional (a 1))
  "Fill the rectangle with the color R,G,B (0..255) at opacity A (0..1)."
  (let* ((pixels (canvas-pixels canvas))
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

(defun canvas-fill-gradient (canvas x y w h angle stops)
  "A linear gradient at ANGLE degrees (0 = to top, 90 = to right) over the
rectangle.  STOPS: a list of (position r g b a), positions 0..1 ascending."
  (let* ((pixels (canvas-pixels canvas))
         (width (canvas-width canvas))
         (x0 (max (canvas-clip-x0 canvas) (round x)))
         (y0 (max (canvas-clip-y0 canvas) (round y)))
         (x1 (min (canvas-clip-x1 canvas) (round (+ x w))))
         (y1 (min (canvas-clip-y1 canvas) (round (+ y h))))
         (radians (* angle (/ pi 180d0)))
         (dx (sin radians)) (dy (- (cos radians)))
         (length (+ (abs (* w dx)) (abs (* h dy))))
         (cx (+ x (/ w 2))) (cy (+ y (/ h 2))))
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
  (let* ((pixels (canvas-pixels canvas))
         (width (canvas-width canvas))
         (cx0 (canvas-clip-x0 canvas)) (cy0 (canvas-clip-y0 canvas))
         (cx1 (canvas-clip-x1 canvas)) (cy1 (canvas-clip-y1 canvas))
         (pen (coerce x 'double-float))
         (by (round baseline))
         (opacity (round (* 255 (max 0 (min 1 a))))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels)
             (fixnum width cx0 cy0 cx1 cy1 by opacity) (double-float pen))
    (when (and (< (- by 200) cy1) (> (+ by 200) cy0))
      (loop for i from start below end
            do (let ((code (char-code (char string i))))
                 (unless (zero-width-code-p code)
                   (let* ((entry (font-char font code))
                          (sized (car entry))
                          (glyph (render-glyph sized (cdr entry)))
                          (coverage (glyph-coverage glyph)))
                     (when coverage
                       (cond
                         ((glyph-color glyph)
                          (draw-color-glyph canvas glyph sized pen by))
                         (t
                          (let* ((gw (glyph-width glyph)) (gh (glyph-rows glyph))
                                 (gx (+ (round pen) (glyph-left glyph)))
                                 (gy (- by (glyph-top glyph))))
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
                     (incf pen (glyph-advance glyph)))))))
    canvas))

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
                                  (let* ((dst (aref pixels (+ (* py width) px)))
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

(cffi:define-foreign-library libsdl2
  (t (:or "libSDL2-2.0.so.0" "libSDL2.so")))
(cffi:define-foreign-library libsdl2-image
  (t (:or "libSDL2_image-2.0.so.0" "libSDL2_image.so")))

(defvar *sdl-image-loaded* nil)

(defun ensure-sdl-image ()
  (unless *sdl-image-loaded*
    (cffi:use-foreign-library libsdl2)
    (cffi:use-foreign-library libsdl2-image)
    (setf *sdl-image-loaded* t)))

(defun decode-image (octets)
  "Decode the image file in OCTETS (PNG, JPEG, GIF, WebP, SVG ...).  An
IMAGE whose data is a vector of #xAARRGGBB pixels (not premultiplied), or
NIL when it cannot be decoded."
  (ensure-sdl-image)
  (when (plusp (length octets))
    (handler-case
        (cffi:with-foreign-object (buffer :uint8 (length octets))
          (dotimes (i (length octets))
            (setf (cffi:mem-aref buffer :uint8 i) (aref octets i)))
          (let* ((rw (cffi:foreign-funcall "SDL_RWFromConstMem" :pointer buffer
                                                                :int (length octets) :pointer))
                 (surface (if (cffi:null-pointer-p rw)
                              rw
                              (cffi:foreign-funcall "IMG_Load_RW" :pointer rw :int 1 :pointer))))
            (unless (cffi:null-pointer-p surface)
              (let ((converted (cffi:foreign-funcall "SDL_ConvertSurfaceFormat"
                                                     :pointer surface
                                                     :uint32 #x16362004    ; ARGB8888
                                                     :uint32 0 :pointer)))
                (cffi:foreign-funcall "SDL_FreeSurface" :pointer surface :void)
                (unless (cffi:null-pointer-p converted)
                  (let* ((w (cffi:mem-ref converted :int 16))
                         (h (cffi:mem-ref converted :int 20))
                         (pitch (cffi:mem-ref converted :int 24))
                         (source (cffi:mem-ref converted :pointer 32))
                         (pixels (make-array (* w h) :element-type '(unsigned-byte 32))))
                    (dotimes (y h)
                      (dotimes (x w)
                        (setf (aref pixels (+ (* y w) x))
                              (cffi:mem-ref source :uint32 (+ (* y pitch) (* 4 x))))))
                    (cffi:foreign-funcall "SDL_FreeSurface" :pointer converted :void)
                    (make-image :width w :height h :data pixels)))))))
      (error () nil))))

(defun canvas-draw-image (canvas image x y w h)
  "Draw IMAGE scaled to the rectangle X,Y,W,H."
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
                                (declare (fixnum ra ga ba aa n))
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
          (loop for py from py0 below py1
                do (let ((sy (min (1- ih) (floor (* (- py y0) ih) dh))))
                     (loop for px from px0 below px1
                           do (let* ((sx (min (1- iw) (floor (* (- px x0) iw) dw)))
                                     (p (aref source (+ (* sy iw) sx)))
                                     (a (ldb (byte 8 24) p)))
                                (when (plusp a)
                                  (let ((index (+ (* py width) px)))
                                    (setf (aref pixels index)
                                          (if (= a 255)
                                              (logand p #xFFFFFF)
                                              (blend-pixel (aref pixels index)
                                                           (ldb (byte 8 16) p)
                                                           (ldb (byte 8 8) p)
                                                           (ldb (byte 8 0) p) a)))))))))))
    canvas))

;;; ---- PNG

(cffi:define-foreign-library libz (t (:or "libz.so.1" "libz.so")))

(defun canvas-save-png (canvas path &optional (height (canvas-height canvas)))
  "Write the top HEIGHT rows of CANVAS to PATH as a PNG file."
  (cffi:use-foreign-library libz)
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
