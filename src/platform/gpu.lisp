;;;; Drawing with the GPU (SDL3's GPU API: Vulkan, Metal, Direct3D 12).
;;;;
;;;; A canvas that records (CANVAS-RECORDING, see sbcl-canvas.lisp) keeps
;;;; what is drawn on it as a list of operations.  GPU-RENDER-RECORDING
;;;; draws them: rectangles, rounded rectangles (borders, blurred shadows),
;;;; gradients, glyphs and images are quads of one pipeline (gpu/quad.vert,
;;;; gpu/quad.frag: a mode a vertex); the glyphs come from an atlas of their
;;;; coverages, the images from textures, the gradient stops from a texture
;;;; of floats.  A group with an opacity (or rounded) is drawn on a texture
;;;; of its own first, then as a quad.  What the shaders do not draw
;;;; (transforms, masks, images as tiles, color glyphs...) is drawn by the
;;;; software rasterizer, as before, on white and on black, which gives its
;;;; colors and its alpha: that image is then drawn as a quad, in its place
;;;; among the others.

(defpackage :clairn/platform/gpu
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:*gpu-fallbacks* #:canvas #:canvas-clear
                                        #:canvas-draw-image #:canvas-draw-text
                                        #:canvas-fill-gradient #:canvas-fill-gradient-tiles
                                        #:canvas-fill-mask #:canvas-fill-polygon #:canvas-fill-rect
                                        #:canvas-fill-rounded-rect #:canvas-height #:canvas-pixels
                                        #:canvas-pop-clip #:canvas-pop-layer #:canvas-push-clip
                                        #:canvas-push-layer #:canvas-replay-recording
                                        #:canvas-start-recording #:canvas-stop-recording
                                        #:canvas-width #:font #:getenv #:gpu-available-p
                                        #:gpu-present-recording #:gpu-release-window
                                        #:gpu-render-offscreen #:gpu-render-recording
                                        #:gpu-render-to-canvas #:gpu-submit-offscreen
                                        #:gpu-wait-fence #:gpu-window-p #:image #:image-data
                                        #:image-height #:image-width #:make-canvas #:make-gpu
                                        #:record-op #:record-pop-layer #:record-push-layer
                                        #:recording #:recording-clear #:recording-groups
                                        #:recording-ops)
  (:import-from :clairn/platform/sbcl-font #:glyph #:glyph-color #:glyph-coverage #:glyph-left
                                           #:glyph-rows #:glyph-top #:glyph-width #:render-glyph
                                           #:shape-text #:shaped #:shaped-advance #:shaped-glyph
                                           #:shaped-sized #:shaped-x-offset #:shaped-y-offset)
  (:import-from :clairn/platform/sbcl-canvas #:canvas-clip-x0 #:canvas-clip-x1 #:canvas-clip-y0
                                             #:canvas-clip-y1 #:canvas-clips #:canvas-recording
                                             #:clamp-radii #:ensure-sdl-image #:gradient-axis)
  (:import-from :clairn/platform/gpu-shaders #:*fragment-msl* #:*fragment-spirv* #:*vertex-msl*
                                             #:*vertex-spirv*)
  #+sbcl (:import-from :clairn/platform/sbcl)
  #+clysm-native (:import-from :clairn/platform/native)
  (:import-from :cffi))

(in-package :clairn/platform/gpu)

;;; ---- the operations recorded

(defstruct (recording (:constructor make-recording ()))
  (ops (make-array 256 :adjustable t :fill-pointer 0))
  ;; the stack of groups being recorded (CANVAS-PUSH-LAYER)
  (groups '())
  (clear nil))                          ; #xRRGGBB of CANVAS-CLEAR, if any

(defun record-op (canvas op)
  "Add OP (a list: the canvas function, then its arguments after the canvas)
to the recording of CANVAS, with the clip it has now."
  (let ((recording (canvas-recording canvas))
        (entry (cons (vector (canvas-clip-x0 canvas) (canvas-clip-y0 canvas)
                             (canvas-clip-x1 canvas) (canvas-clip-y1 canvas))
                     op)))
    (if (recording-groups recording)
        (push entry (cdr (first (recording-groups recording))))
        (vector-push-extend entry (recording-ops recording)))
    canvas))

(defun canvas-start-recording (canvas)
  "From now on, what is drawn on CANVAS is recorded (and not rasterized):
CANVAS-RECORDED-OPS has it.  The recording starts empty."
  (setf (canvas-recording canvas) (make-recording))
  canvas)

(defun canvas-stop-recording (canvas)
  (prog1 (canvas-recording canvas)
    (setf (canvas-recording canvas) nil)))

(defun record-push-layer (canvas args)
  "CANVAS-PUSH-LAYER on a recording canvas: what follows, up to the
CANVAS-POP-LAYER, is a group, drawn together."
  (let ((recording (canvas-recording canvas)))
    (push (cons (vector (canvas-clip-x0 canvas) (canvas-clip-y0 canvas)
                        (canvas-clip-x1 canvas) (canvas-clip-y1 canvas)
                        args)
                '())
          (recording-groups recording))))

(defun record-pop-layer (canvas)
  (let* ((recording (canvas-recording canvas))
         (group (pop (recording-groups recording))))
    (when group
      (let ((head (car group)))
        (record-op-with-clip canvas (vector (svref head 0) (svref head 1)
                                            (svref head 2) (svref head 3))
                             (list :group (svref head 4) (reverse (cdr group))))))))

(defun record-op-with-clip (canvas clip op)
  (let ((recording (canvas-recording canvas))
        (entry (cons clip op)))
    (if (recording-groups recording)
        (push entry (cdr (first (recording-groups recording))))
        (vector-push-extend entry (recording-ops recording)))))

;;; ---- replaying operations on a software canvas

(defun replay-op (canvas op)
  "Do the recorded OP on the software CANVAS (which does not record)."
  (if (eq (first op) :group)
      (destructuring-bind (args entries) (rest op)
        (apply #'canvas-push-layer canvas args)
        (dolist (entry entries)
          (replay-entry canvas entry))
        (canvas-pop-layer canvas))
      (apply (first op) canvas (rest op))))

(defun replay-entry (canvas entry)
  "Do ENTRY (clip . op) on CANVAS, inside its clip."
  (let ((clip (car entry)))
    (canvas-push-clip canvas (svref clip 0) (svref clip 1)
                      (- (svref clip 2) (svref clip 0)) (- (svref clip 3) (svref clip 1)))
    (replay-op canvas (cdr entry))
    (canvas-pop-clip canvas)))

(defun canvas-replay-recording (canvas recording)
  "Rasterize RECORDING on CANVAS (as if it had been drawn on it)."
  (when (recording-clear recording)
    (let ((c (recording-clear recording)))
      (canvas-clear canvas (ldb (byte 8 16) c) (ldb (byte 8 8) c) (ldb (byte 8 0) c))))
  (loop for entry across (recording-ops recording)
        do (replay-entry canvas entry))
  canvas)

;;; ---- the device

(defconstant +gpu-quad-floats+ 33
  "Floats a quad (an instance of gpu/quad.vert, which makes its six
vertices): rect 4, uv 4, color 4, center 2, half 2, radii 4, mode 1, p0 4,
p1 4, p2 4.")

(defconstant +gpu-stops-width+ 512
  "The width of the texture of the gradient stops (texels; two a stop).")

(defconstant +gpu-stops-height+ 64)

(defstruct (gpu (:constructor %make-gpu))
  (device nil)
  (windows '())                         ; the SDL_Windows claimed

  (pipelines '())                       ; (format . pipeline)
  (vertex-shader nil) (fragment-shader nil)
  (nearest nil) (linear nil)
  ;; the atlas of glyph coverages: an R8 texture, filled in shelves
  (atlas nil) (atlas-size 2048)
  (atlas-x 0) (atlas-y 0) (atlas-row 0)
  (glyphs (make-hash-table :test 'eq)) ; glyph -> #(u0 v0 u1 v1) or :none
  (pending '())                         ; (x y w h octets) to upload to the atlas
  (white nil)                           ; a 1x1 texture for the binding not used
  (stops nil)                           ; the gradient stops of a frame (RGBA32F)
  (images (make-hash-table :test 'eq)) ; image -> texture
  (title-bars '())                      ; (width height texture) of GPU-RENDER-RECORDING, newest first
  (vertex-buffer nil) (vertex-capacity 0)
  ;; kept from frame to frame: the floats of the quads, the gradient stops,
  ;; the transfer buffers of the vertices and of the texture uploads (with
  ;; their sizes)
  (floats (make-array 8192 :element-type 'single-float))
  (stops-floats (make-array 256 :element-type 'single-float :adjustable t :fill-pointer 0))
  (vertex-transfer nil) (vertex-transfer-size 0)
  (upload-transfer nil) (upload-transfer-size 0)
  ;; the textures of the groups, kept for the next frames: (w . h) ->
  ;; list of #(texture frame)
  (group-textures (make-hash-table :test 'equal))
  (offscreen nil) (offscreen-size nil)
  ;; software canvases for what the shaders do not draw: on white, on black
  (on-white nil) (on-black nil)
  ;; their textures, kept while they are drawn: (bounds clip op) ->
  ;; #(texture frame), and the number of the frame
  (fallbacks (make-hash-table :test 'equalp))
  (frame 0))

(defvar *gpu* nil "The GPU device that draws, once made (MAKE-GPU).")

(defun sdl-error ()
  (cffi:foreign-funcall "SDL_GetError" :string))

(defun gpu-shader (device stage)
  "The shader of STAGE (:vertex or :fragment) for DEVICE."
  (let* ((formats (cffi:foreign-funcall "SDL_GetGPUShaderFormats" :pointer device :uint32))
         (msl (and (zerop (logand formats 2)) (logtest formats 16)))
         (code (if msl
                   (let ((s (if (eq stage :vertex) *vertex-msl* *fragment-msl*)))
                     (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))
                   (if (eq stage :vertex) *vertex-spirv* *fragment-spirv*))))
    (cffi:with-foreign-object (info :uint8 56)
      (dotimes (i 56) (setf (cffi:mem-aref info :uint8 i) 0))
      (cffi:with-foreign-string (entry (if msl "main0" "main"))
        (let ((buffer (cffi:foreign-alloc :uint8 :count (1+ (length code)))))
          (unwind-protect
               (progn
                 (dotimes (i (length code)) (setf (cffi:mem-aref buffer :uint8 i) (aref code i)))
                 (setf (cffi:mem-aref buffer :uint8 (length code)) 0)
                 (setf (cffi:mem-ref info :uint64 0) (length code)
                       (cffi:mem-ref info :pointer 8) buffer
                       (cffi:mem-ref info :pointer 16) entry
                       (cffi:mem-ref info :uint32 24) (if msl 16 2)
                       (cffi:mem-ref info :uint32 28) (if (eq stage :vertex) 0 1)
                       (cffi:mem-ref info :uint32 32) (if (eq stage :vertex) 0 3)
                       (cffi:mem-ref info :uint32 44) (if (eq stage :vertex) 1 0))
                 (let ((shader (cffi:foreign-funcall "SDL_CreateGPUShader" :pointer device
                                                     :pointer info :pointer)))
                   (when (cffi:null-pointer-p shader)
                     (error "SDL_CreateGPUShader failed: ~A" (sdl-error)))
                   shader))
            (cffi:foreign-free buffer)))))))

(defun gpu-pipeline (gpu format)
  "The pipeline that draws the quads on a texture of FORMAT."
  (or (cdr (assoc format (gpu-pipelines gpu)))
      (let ((pipeline (make-gpu-pipeline gpu format)))
        (push (cons format pipeline) (gpu-pipelines gpu))
        pipeline)))

(defun make-gpu-pipeline (gpu format)
  (cffi:with-foreign-objects ((info :uint8 168) (description :uint8 16)
                              (attributes :uint8 (* 16 10)) (target :uint8 36))
    (dolist (area (list (cons info 168) (cons description 16) (cons attributes 160) (cons target 36)))
      (dotimes (i (cdr area)) (setf (cffi:mem-aref (car area) :uint8 i) 0)))
    ;; one vertex buffer of quads of 33 floats, one an instance
    (setf (cffi:mem-ref description :uint32 0) 0
          (cffi:mem-ref description :uint32 4) (* 4 +gpu-quad-floats+)
          (cffi:mem-ref description :uint32 8) 1)  ; input rate: instance
    (loop for (location format offset) in '((0 12 0) (1 12 16) (2 12 32) (3 10 48)
                                            (4 10 56) (5 12 64) (6 9 80)
                                            (7 12 84) (8 12 100) (9 12 116))
          do (let ((a (cffi:inc-pointer attributes (* 16 location))))
               (setf (cffi:mem-ref a :uint32 0) location
                     (cffi:mem-ref a :uint32 4) 0
                     (cffi:mem-ref a :uint32 8) format
                     (cffi:mem-ref a :uint32 12) offset)))
    ;; straight alpha over what is there (as BLEND-PIXEL)
    (setf (cffi:mem-ref target :uint32 0) format
          (cffi:mem-ref target :uint32 4) 7      ; src color: source alpha
          (cffi:mem-ref target :uint32 8) 8      ; dst color: 1 - source alpha
          (cffi:mem-ref target :uint32 12) 1     ; add
          (cffi:mem-ref target :uint32 16) 2     ; src alpha: one
          (cffi:mem-ref target :uint32 20) 8     ; dst alpha: 1 - source alpha
          (cffi:mem-ref target :uint32 24) 1
          (cffi:mem-ref target :uint8 29) 1)     ; enable_blend
    (setf (cffi:mem-ref info :pointer 0) (gpu-vertex-shader gpu)
          (cffi:mem-ref info :pointer 8) (gpu-fragment-shader gpu)
          (cffi:mem-ref info :pointer 16) description
          (cffi:mem-ref info :uint32 24) 1
          (cffi:mem-ref info :pointer 32) attributes
          (cffi:mem-ref info :uint32 40) 10
          (cffi:mem-ref info :uint32 48) 0       ; triangle list
          (cffi:mem-ref info :pointer 136) target
          (cffi:mem-ref info :uint32 144) 1)
    (let ((pipeline (cffi:foreign-funcall "SDL_CreateGPUGraphicsPipeline" :pointer (gpu-device gpu)
                                          :pointer info :pointer)))
      (when (cffi:null-pointer-p pipeline)
        (error "SDL_CreateGPUGraphicsPipeline failed: ~A" (sdl-error)))
      pipeline)))

(defun make-gpu-sampler (device filter)
  (cffi:with-foreign-object (info :uint8 52)
    (dotimes (i 52) (setf (cffi:mem-aref info :uint8 i) 0))
    (setf (cffi:mem-ref info :uint32 0) filter
          (cffi:mem-ref info :uint32 4) filter
          (cffi:mem-ref info :uint32 12) 2
          (cffi:mem-ref info :uint32 16) 2
          (cffi:mem-ref info :uint32 20) 2)
    (cffi:foreign-funcall "SDL_CreateGPUSampler" :pointer device :pointer info :pointer)))

(defun make-gpu-texture (device format width height &key target)
  "A 2D texture of FORMAT (4 RGBA8, 2 R8) that shaders sample (and that is
drawn on, when TARGET)."
  (cffi:with-foreign-object (info :uint8 36)
    (dotimes (i 36) (setf (cffi:mem-aref info :uint8 i) 0))
    (setf (cffi:mem-ref info :uint32 4) format
          (cffi:mem-ref info :uint32 8) (if target 3 1)
          (cffi:mem-ref info :uint32 12) width
          (cffi:mem-ref info :uint32 16) height
          (cffi:mem-ref info :uint32 20) 1
          (cffi:mem-ref info :uint32 24) 1)
    (let ((texture (cffi:foreign-funcall "SDL_CreateGPUTexture" :pointer device :pointer info
                                         :pointer)))
      (when (cffi:null-pointer-p texture)
        (error "SDL_CreateGPUTexture failed: ~A" (sdl-error)))
      texture)))

(defun gpu-available-p ()
  "True when a GPU device can be made (SDL3 and a driver are there)."
  (handler-case (and (make-gpu) t)
    (error () nil)))

(defun make-gpu (&optional window)
  "The GPU device (made once), claiming WINDOW (an SDL_Window) when given
\(each window that draws with it is claimed once, GPU-RELEASE-WINDOW)."
  (unless *gpu*
    (unless (ensure-sdl-image)
      (error "SDL3 is not installed"))
    ;; (the device needs the video of SDL: a window system, or the
    ;; offscreen driver of SDL_VIDEO_DRIVER)
    (when (zerop (logand (cffi:foreign-funcall "SDL_WasInit" :uint32 #x20 :uint32) #x20))
      (when (zerop (cffi:foreign-funcall "SDL_InitSubSystem" :uint32 #x20 :uint8))
        (error "SDL_InitSubSystem failed: ~A" (sdl-error))))
    (let ((device (cffi:foreign-funcall "SDL_CreateGPUDevice" :uint32 (logior 2 16)
                                        :uint8 0 :pointer (cffi:null-pointer) :pointer)))
      (when (cffi:null-pointer-p device)
        (error "SDL_CreateGPUDevice failed: ~A" (sdl-error)))
      (let ((gpu (%make-gpu :device device)))
        (setf (gpu-vertex-shader gpu) (gpu-shader device :vertex)
              (gpu-fragment-shader gpu) (gpu-shader device :fragment)
              (gpu-nearest gpu) (make-gpu-sampler device 0)
              (gpu-linear gpu) (make-gpu-sampler device 1)
              (gpu-atlas gpu) (make-gpu-texture device 2 (gpu-atlas-size gpu) (gpu-atlas-size gpu))
              (gpu-white gpu) (make-gpu-texture device 4 1 1)
              (gpu-stops gpu) (make-gpu-texture device 32 +gpu-stops-width+ +gpu-stops-height+))
        (setf *gpu* gpu))))
  (when (and window (not (member window (gpu-windows *gpu*) :test #'cffi:pointer-eq)))
    (unless (/= 0 (cffi:foreign-funcall "SDL_ClaimWindowForGPUDevice" :pointer (gpu-device *gpu*)
                                        :pointer window :uint8))
      (error "SDL_ClaimWindowForGPUDevice failed: ~A" (sdl-error)))
    (push window (gpu-windows *gpu*)))
  *gpu*)

(defun gpu-release-window (window)
  "WINDOW (an SDL_Window) is about to be destroyed: the GPU device no longer
draws on it."
  (when (and *gpu* (member window (gpu-windows *gpu*) :test #'cffi:pointer-eq))
    (cffi:foreign-funcall "SDL_ReleaseWindowFromGPUDevice" :pointer (gpu-device *gpu*)
                                                           :pointer window :void)
    (setf (gpu-windows *gpu*) (remove window (gpu-windows *gpu*) :test #'cffi:pointer-eq))))

;;; ---- uploads

(defun gpu-transfer-buffer (gpu which size)
  "The transfer buffer WHICH (:vertices or :uploads) of GPU, of SIZE octets
at least, kept from frame to frame (made again larger when needed).  It is
mapped with cycling, so filling it while the GPU still reads the last
frame's does not wait."
  (flet ((make (size)
           (cffi:with-foreign-object (info :uint8 12)
             (setf (cffi:mem-ref info :uint32 0) 0
                   (cffi:mem-ref info :uint32 4) size
                   (cffi:mem-ref info :uint32 8) 0)
             (cffi:foreign-funcall "SDL_CreateGPUTransferBuffer" :pointer (gpu-device gpu)
                                                                 :pointer info :pointer))))
    (let ((vertices (eq which :vertices)))
      (when (< (if vertices (gpu-vertex-transfer-size gpu) (gpu-upload-transfer-size gpu)) size)
        (let ((old (if vertices (gpu-vertex-transfer gpu) (gpu-upload-transfer gpu)))
              (size (max size 65536
                         (* 2 (if vertices
                                  (gpu-vertex-transfer-size gpu)
                                  (gpu-upload-transfer-size gpu))))))
          (when old
            (cffi:foreign-funcall "SDL_ReleaseGPUTransferBuffer" :pointer (gpu-device gpu)
                                                                 :pointer old :void))
          (if vertices
              (setf (gpu-vertex-transfer gpu) (make size) (gpu-vertex-transfer-size gpu) size)
              (setf (gpu-upload-transfer gpu) (make size) (gpu-upload-transfer-size gpu) size))))
      (if vertices (gpu-vertex-transfer gpu) (gpu-upload-transfer gpu)))))

(defun upload-offsets (uploads)
  "The offsets in the transfer buffer of the data of UPLOADS ((texture x y w
h data)...), each at a multiple of 16, and the size of them all."
  (let ((offset 0) (offsets '()))
    (dolist (upload uploads)
      (push offset offsets)
      (setf offset (* 16 (ceiling (+ offset (data-octet-size (sixth upload))) 16))))
    (values (nreverse offsets) offset)))

(defun gpu-upload-textures (gpu copy-pass uploads)
  "In COPY-PASS, put the data of each of UPLOADS ((texture x y w h data):
DATA a vector of (unsigned-byte 8), or of single-floats, rows of W texels)
into the rectangle X Y W H of its texture, all through one transfer buffer."
  (when uploads
    (multiple-value-bind (offsets size) (upload-offsets uploads)
      (let* ((device (gpu-device gpu))
             (buffer (gpu-transfer-buffer gpu :uploads size))
             (p (cffi:foreign-funcall "SDL_MapGPUTransferBuffer" :pointer device :pointer buffer
                                      :uint8 1 :pointer)))
        (loop for upload in uploads
              for offset in offsets
              do (copy-data-to-foreign (sixth upload) (cffi:inc-pointer p offset)))
        (cffi:foreign-funcall "SDL_UnmapGPUTransferBuffer" :pointer device :pointer buffer :void)
        (cffi:with-foreign-objects ((source :uint8 24) (region :uint8 40))
          (dotimes (i 24) (setf (cffi:mem-aref source :uint8 i) 0))
          (dotimes (i 40) (setf (cffi:mem-aref region :uint8 i) 0))
          (loop for (texture x y w h) in uploads
                for offset in offsets
                do (setf (cffi:mem-ref source :pointer 0) buffer
                         (cffi:mem-ref source :uint32 8) offset
                         (cffi:mem-ref source :uint32 12) w
                         (cffi:mem-ref source :uint32 16) h
                         (cffi:mem-ref region :pointer 0) texture
                         (cffi:mem-ref region :uint32 16) x
                         (cffi:mem-ref region :uint32 20) y
                         (cffi:mem-ref region :uint32 28) w
                         (cffi:mem-ref region :uint32 32) h
                         (cffi:mem-ref region :uint32 36) 1)
                   ;; (not cycled: the atlas keeps what it has)
                   (cffi:foreign-funcall "SDL_UploadToGPUTexture" :pointer copy-pass :pointer source
                                                                  :pointer region :uint8 0 :void)))))))

(defun copy-octets-to-foreign (octets pointer)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (cffi:with-pointer-to-vector-data (source octets)
    (cffi:foreign-funcall "memcpy" :pointer pointer :pointer source
                                   :unsigned-long (length octets) :pointer)))

(defun data-octet-size (data)
  (if (typep data '(simple-array single-float (*)))
      (* 4 (length data))
      (length data)))

(defun copy-data-to-foreign (data pointer &optional (count (length data)))
  "Copy DATA (octets, or single-floats: the first COUNT) to POINTER.
(Natively too, a vector of single-floats has them packed, as C's floats.)"
  (if (typep data '(simple-array single-float (*)))
      (let ((floats data))
        (declare (type (simple-array single-float (*)) floats))
        (cffi:with-pointer-to-vector-data (source floats)
          (cffi:foreign-funcall "memcpy" :pointer pointer :pointer source
                                         :unsigned-long (* 4 count) :pointer)))
      (copy-octets-to-foreign data pointer)))

(defun gpu-upload-vertices (gpu copy-pass floats &optional (count (length floats)))
  "Put the first COUNT of FLOATS (single-floats) into the vertex buffer
(made larger when needed), through the transfer buffer kept for them."
  (declare (type (simple-array single-float (*)) floats))
  (let ((device (gpu-device gpu))
        (size (* 4 count)))
    (when (< (gpu-vertex-capacity gpu) size)
      (when (gpu-vertex-buffer gpu)
        (cffi:foreign-funcall "SDL_ReleaseGPUBuffer" :pointer device
                                                     :pointer (gpu-vertex-buffer gpu) :void))
      (let ((capacity (max size (* 2 (gpu-vertex-capacity gpu)) 65536)))
        (setf (gpu-vertex-buffer gpu)
              (cffi:with-foreign-object (info :uint8 12)
                (setf (cffi:mem-ref info :uint32 0) 1
                      (cffi:mem-ref info :uint32 4) capacity
                      (cffi:mem-ref info :uint32 8) 0)
                (cffi:foreign-funcall "SDL_CreateGPUBuffer" :pointer device :pointer info
                                                            :pointer))
              (gpu-vertex-capacity gpu) capacity)))
    (when (plusp size)
      (let* ((buffer (gpu-transfer-buffer gpu :vertices size))
             (p (cffi:foreign-funcall "SDL_MapGPUTransferBuffer" :pointer device :pointer buffer
                                      :uint8 1 :pointer)))
        (copy-data-to-foreign floats p count)
        (cffi:foreign-funcall "SDL_UnmapGPUTransferBuffer" :pointer device :pointer buffer :void)
        (cffi:with-foreign-objects ((source :uint8 16) (region :uint8 16))
          (setf (cffi:mem-ref source :pointer 0) buffer
                (cffi:mem-ref source :uint32 8) 0
                (cffi:mem-ref region :pointer 0) (gpu-vertex-buffer gpu)
                (cffi:mem-ref region :uint32 8) 0
                (cffi:mem-ref region :uint32 12) size)
          ;; (cycled: the last frame may still draw from it)
          (cffi:foreign-funcall "SDL_UploadToGPUBuffer" :pointer copy-pass :pointer source
                                                        :pointer region :uint8 1 :void))))))

;;; ---- the atlas of glyphs

(defun atlas-place (gpu glyph)
  "Where GLYPH (with a coverage) is in the atlas: #(u0 v0 u1 v1), or NIL
when the atlas is full (it is emptied for the next frame)."
  (let ((place (gethash glyph (gpu-glyphs gpu))))
    (or place
        (let ((w (glyph-width glyph)) (h (glyph-rows glyph))
               (size (gpu-atlas-size gpu)))
          (when (> (+ (gpu-atlas-x gpu) w 1) size)
            (setf (gpu-atlas-x gpu) 0
                  (gpu-atlas-y gpu) (+ (gpu-atlas-y gpu) (gpu-atlas-row gpu) 1)
                  (gpu-atlas-row gpu) 0))
          (if (or (> (+ (gpu-atlas-y gpu) h) size) (> w size))
              (progn (setf (gpu-atlas-x gpu) size (gpu-atlas-y gpu) size)
                     nil)
              (let ((x (gpu-atlas-x gpu)) (y (gpu-atlas-y gpu)))
                (setf (gpu-atlas-x gpu) (+ x w 1)
                      (gpu-atlas-row gpu) (max (gpu-atlas-row gpu) h))
                (when (and (plusp w) (plusp h))
                  (push (list x y w h (glyph-coverage glyph)) (gpu-pending gpu)))
                (setf (gethash glyph (gpu-glyphs gpu))
                      (vector (/ x (float size 1f0)) (/ y (float size 1f0))
                              (/ (+ x w) (float size 1f0)) (/ (+ y h) (float size 1f0))))))))))

(defun atlas-full-p (gpu)
  (>= (gpu-atlas-y gpu) (gpu-atlas-size gpu)))

(defun atlas-reset (gpu)
  (clrhash (gpu-glyphs gpu))
  (setf (gpu-atlas-x gpu) 0 (gpu-atlas-y gpu) 0 (gpu-atlas-row gpu) 0
        (gpu-pending gpu) '()))

;;; ---- turning the operations into quads
;;;
;;; A batch: the quads from FIRST, COUNT of them, the image texture they
;;; sample (or NIL) and the scissor #(x0 y0 x1 y1).  A pass: the batches
;;; drawn on a texture: the canvas, or that of a group (drawn before).

(defstruct (frame-build (:conc-name fb-) (:constructor %make-frame-build))
  gpu width height
  ;; the quads: FILL floats of FLOATS (the array of the GPU, kept from frame
  ;; to frame: what is after FILL is of an older frame)
  (floats nil :type (simple-array single-float (*)))
  (fill 0 :type fixnum)
  (batches '())
  ;; the groups drawn on their textures, the last first: #(texture x0 y0
  ;; w h batches)
  (passes '())
  ;; the gradient stops: four floats a texel, two texels a stop
  (stops nil)
  (uploads '())                         ; (texture x y w h octets), for this frame
  (temporary '())                       ; textures released after the frame
  (groups '()))                         ; #(texture frame) of the groups, kept after

(defun make-frame-build (gpu width height)
  (let ((stops (gpu-stops-floats gpu)))
    (setf (fill-pointer stops) 0)
    (%make-frame-build :gpu gpu :width width :height height
                       :floats (gpu-floats gpu) :stops stops)))

(defun fb-quad-count (fb)
  (floor (fb-fill fb) +gpu-quad-floats+))

(defun fb-batch (fb texture clip)
  "The batch that the next quads go to: a new one when TEXTURE or CLIP
differ from those of the last."
  (let ((last (first (fb-batches fb))))
    (if (and last (eq (svref last 2) texture)
             (let ((c (svref last 3)))
               (or (eq c clip)
                   (and (= (svref c 0) (svref clip 0)) (= (svref c 1) (svref clip 1))
                        (= (svref c 2) (svref clip 2)) (= (svref c 3) (svref clip 3))))))
        last
        (let ((batch (vector (fb-quad-count fb) 0 texture clip)))
          (push batch (fb-batches fb))
          batch))))

(defun fb-reserve (fb n)
  "Room for N more floats in the quads of FB: the index of the first.  (A
larger array is kept by the GPU for the next frames.)"
  (let ((start (fb-fill fb)))
    (when (> (+ start n) (length (fb-floats fb)))
      (let ((bigger (make-array (max (* 2 (length (fb-floats fb))) (+ start n))
                                :element-type 'single-float)))
        (replace bigger (fb-floats fb) :end2 start)
        (setf (fb-floats fb) bigger
              (gpu-floats (fb-gpu fb)) bigger)))
    (setf (fb-fill fb) (+ start n))
    start))

(defun fb-put-quad (fb clip texture x0 y0 x1 y1 u0 v0 u1 v1 r g b a mode)
  "The quad of the rectangle X0 Y0 X1 Y1 (canvas px), of the texture
coordinates U0 V0 U1 V1, the color R G B (0..255) A (0..1) and MODE, its
rounded rectangle its own (no radii), its P0 P1 P2 zeros: the index of its
first float (FB-QUAD sets the others)."
  (let ((batch (fb-batch fb texture clip))
        (start (fb-reserve fb +gpu-quad-floats+))
        (floats (fb-floats fb))
        (x0 (float x0 1f0)) (y0 (float y0 1f0)) (x1 (float x1 1f0)) (y1 (float y1 1f0)))
    (declare (type (simple-array single-float (*)) floats) (fixnum start)
             (single-float x0 y0 x1 y1))
    (setf (aref floats start) x0
          (aref floats (+ start 1)) y0
          (aref floats (+ start 2)) x1
          (aref floats (+ start 3)) y1
          (aref floats (+ start 4)) (float u0 1f0)
          (aref floats (+ start 5)) (float v0 1f0)
          (aref floats (+ start 6)) (float u1 1f0)
          (aref floats (+ start 7)) (float v1 1f0)
          (aref floats (+ start 8)) (/ r 255f0)
          (aref floats (+ start 9)) (/ g 255f0)
          (aref floats (+ start 10)) (/ b 255f0)
          (aref floats (+ start 11)) (float a 1f0)
          (aref floats (+ start 12)) (/ (+ x0 x1) 2)
          (aref floats (+ start 13)) (/ (+ y0 y1) 2)
          (aref floats (+ start 14)) (/ (- x1 x0) 2)
          (aref floats (+ start 15)) (/ (- y1 y0) 2)
          (aref floats (+ start 20)) (float mode 1f0))
    (loop for i from (+ start 16) below (+ start 20)
          do (setf (aref floats i) 0f0))
    (loop for i from (+ start 21) below (+ start +gpu-quad-floats+)
          do (setf (aref floats i) 0f0))
    (incf (svref batch 1))
    start))

(defun fb-quad (fb clip texture x0 y0 x1 y1 &key (u0 0f0) (v0 0f0) (u1 0f0) (v1 0f0)
                                               (r 0) (g 0) (b 0) (a 1)
                                               (mode 0) radii center half p0 p1 p2)
  "The quad of the rectangle X0 Y0 X1 Y1 (canvas px).  CENTER and HALF
(lists of two): the rounded rectangle that the fragments are drawn from
(the quad's by default); RADII P0 P1 P2: lists of four (zeros by
default)."
  (let ((start (fb-put-quad fb clip texture x0 y0 x1 y1 u0 v0 u1 v1 r g b a mode))
        (floats (fb-floats fb)))
    (declare (type (simple-array single-float (*)) floats) (fixnum start))
    (when center
      (setf (aref floats (+ start 12)) (float (first center) 1f0)
            (aref floats (+ start 13)) (float (second center) 1f0)))
    (when half
      (setf (aref floats (+ start 14)) (float (first half) 1f0)
            (aref floats (+ start 15)) (float (second half) 1f0)))
    (flet ((put4 (offset list)
             (loop for i from (+ start offset)
                   for value in list
                   do (setf (aref floats i) (float value 1f0)))))
      (put4 16 radii) (put4 21 p0) (put4 25 p1) (put4 29 p2))
    start))

(defun clip-empty-p (clip)
  (or (>= (svref clip 0) (svref clip 2)) (>= (svref clip 1) (svref clip 3))))

(defun build-entry (fb entry)
  (let ((clip (car entry)) (op (cdr entry)))
    (unless (clip-empty-p clip)
      (or (gpu-draw-op fb clip op)
          (fallback-op fb clip op)))))

(defun gpu-draw-op (fb clip op)
  "Make the quads of OP when the shaders draw it: true; else NIL."
  (case (first op)
    (canvas-fill-rect
     (destructuring-bind (x y w h r g b &optional (a 1)) (rest op)
       (let ((x0 (round x)) (y0 (round y))
             (x1 (max (round (+ x w)) (if (> w 0.3) (1+ (round x)) 0)))
             (y1 (max (round (+ y h)) (if (> h 0.3) (1+ (round y)) 0))))
         (when (and (< x0 x1) (< y0 y1) (plusp a))
           (fb-put-quad fb clip nil x0 y0 x1 y1 0 0 0 0 r g b (min 1 a) 0))
         t)))
    (canvas-fill-rounded-rect
     (destructuring-bind (x y w h radii r g b &optional (a 1) (blur 0d0) inner) (rest op)
       (gpu-rounded-rect fb clip x y w h radii r g b a blur inner)))
    (canvas-fill-gradient
     (destructuring-bind (x y w h angle stops) (rest op)
       (gpu-linear-gradient fb clip x y w h angle stops)))
    (canvas-fill-gradient-tiles
     (destructuring-bind (x y w h tiles) (rest op)
       (gpu-gradient-tiles fb clip x y w h tiles)))
    (:group
     (destructuring-bind (args entries) (rest op)
       (gpu-group fb clip op args entries)))
    (canvas-draw-text
     (destructuring-bind (font string start end x baseline r g b &optional (a 1)) (rest op)
       (gpu-text fb clip font string start end x baseline r g b a)))
    (canvas-draw-image
     (destructuring-bind (image x y w h) (rest op)
       (let ((texture (gpu-image-texture fb image)))
         (when texture
           (let ((x0 (round x)) (y0 (round y)))
             (fb-put-quad fb clip texture x0 y0 (+ x0 (max 1 (- (round (+ x w)) x0)))
                          (+ y0 (max 1 (- (round (+ y h)) y0)))
                          0 0 1 1 0 0 0 1 3))
           t))))
    (t nil)))

(defun gpu-rounded-rect (fb clip x y w h radii r g b a blur inner)
  "The quad of CANVAS-FILL-ROUNDED-RECT (mode 1): the edge is BLUR px wide
when BLUR > 0 (the coverage goes down linearly, as the rasterizer's), and
the rounded rectangle INNER is left out."
  (when (and (> w 0) (> h 0) (plusp a))
    (let* ((x (coerce x 'double-float)) (y (coerce y 'double-float))
           (w (coerce w 'double-float)) (h (coerce h 'double-float))
           (blur (coerce blur 'double-float))
           (pad (if (plusp blur) (ceiling blur) 1))
           (cx (+ x (/ w 2))) (cy (+ y (/ h 2)))
           (p0 nil) (p1 nil) (has-inner 0))
      (when inner
        (destructuring-bind (jx jy jw jh jradii) inner
          (when (and (> jw 0) (> jh 0))
            (let ((jw (coerce jw 'double-float)) (jh (coerce jh 'double-float)))
              (setf has-inner 1
                    p0 (list (- (+ jx (/ jw 2)) cx) (- (+ jy (/ jh 2)) cy) (/ jw 2) (/ jh 2))
                    p1 (multiple-value-list (clamp-radii jw jh jradii)))))))
      (fb-quad fb clip nil (- (floor x) pad) (- (floor y) pad)
               (+ (ceiling (+ x w)) pad) (+ (ceiling (+ y h)) pad)
               :r r :g g :b b :a (min 1 a) :mode 1
               :center (list cx cy) :half (list (/ w 2) (/ h 2))
               :radii (multiple-value-list (clamp-radii w h radii))
               :p0 p0 :p1 p1 :p2 (list (max 1d0 blur) has-inner 0 0))))
  t)

(defun fb-add-stops (fb stops)
  "Put the gradient STOPS ((position r g b a)...) in the texture of the
stops: the index of the first texel, or NIL when it is full."
  (let* ((floats (fb-stops fb))
         (start (floor (fill-pointer floats) 4)))
    (when (<= (+ start (* 2 (length stops))) (* +gpu-stops-width+ +gpu-stops-height+))
      (dolist (stop stops start)
        (destructuring-bind (position r g b a) stop
          (dolist (value (list position 0 0 0 r g b a))
            (vector-push-extend (float value 1f0) floats)))))))

(defun gpu-gradient-quad (fb clip x y w h stops tile period kind values repeating clamp)
  "The quad (mode 5) of the gradient STOPS over the rectangle X Y W H
(its pixels as CANVAS-FILL-GRADIENT-TILES rounds it), of the tile TILE (x
y w h) repeated every PERIOD (x y; 0: not): KIND 0 linear, 1 radial, 2
conic, VALUES its four numbers (quad.frag).  NIL when the stops do not fit."
  (let ((x0 (round x)) (y0 (round y)) (x1 (round (+ x w))) (y1 (round (+ y h))))
    (or (not (and (< x0 x1) (< y0 y1)))
        (let ((start (fb-add-stops fb stops)))
          (when start
            (fb-quad fb clip nil x0 y0 x1 y1 :u0 start :u1 start
                                             :v0 (length stops) :v1 (length stops)
                                             :mode 5 :radii values :p0 tile
                                             :p1 (list (first period) (second period) 0 0)
                                             :p2 (list kind (if repeating 1 0) (if clamp 1 0) 0))
            t)))))

(defun gradient-direction (angle w h)
  "dx dy length (and 0) of a linear gradient at ANGLE over W x H, as the
rasterizer has them."
  (multiple-value-bind (dx dy) (gradient-axis angle)
    (list dx dy (+ (abs (* w dx)) (abs (* h dy))) 0)))

(defun gpu-linear-gradient (fb clip x y w h angle stops)
  "CANVAS-FILL-GRADIENT: the tile is the rectangle, t is clamped to 0..1."
  (let ((direction (gradient-direction angle w h)))
    (if (and stops (plusp (third direction)))
        (gpu-gradient-quad fb clip x y w h stops (list x y w h) '(0 0) 0 direction nil t)
        t)))

(defun gpu-gradient-tiles (fb clip x y w h tiles)
  "CANVAS-FILL-GRADIENT-TILES of a linear, radial or conic gradient: NIL
for an image."
  (destructuring-bind (kind tx ty tw th period-x period-y &rest data) tiles
    (cond ((or (eq kind :image)
               (and period-x (<= period-x 0)) (and period-y (<= period-y 0)))
           nil)
          ((or (< tw 1d-6) (< th 1d-6) (null (car (last data 2))))
           t)
          (t
           (let ((tile (list tx ty tw th))
                 (period (list (or period-x 0) (or period-y 0))))
             (ecase kind
               (:linear
                (destructuring-bind (angle stops repeating) data
                  (gpu-gradient-quad fb clip x y w h stops tile period 0
                                     (gradient-direction angle tw th) repeating nil)))
               (:radial
                (destructuring-bind (cx cy rx ry stops repeating) data
                  (gpu-gradient-quad fb clip x y w h stops tile period 1
                                     (list cx cy rx ry) repeating nil)))
               (:conic
                (destructuring-bind (cx cy angle stops repeating) data
                  (gpu-gradient-quad fb clip x y w h stops tile period 2
                                     (list cx cy angle 0) repeating nil)))))))))

(defun gpu-group (fb clip op args entries)
  "A group (CANVAS-PUSH-LAYER) without a mask: what it draws is drawn on a
texture of its own (in a pass before the canvas's), which is then drawn
with its opacity, in its rounded rectangle (mode 4).  NIL with a mask."
  (destructuring-bind (x y w h radii opacity &optional mask) args
    (unless mask
      (let ((opacity (max 0 (min 1 opacity)))
            (rounded (and radii (some #'plusp radii))))
        (if (and (>= opacity 1) (not rounded))
            ;; (nothing to do but to clip, as the entries are)
            (dolist (entry entries)
              (build-entry fb entry))
            (multiple-value-bind (x0 y0 x1 y1) (op-bounds op clip)
              (when (and (< x0 x1) (< y0 y1))
                (let ((texture (fb-group-texture fb (- x1 x0) (- y1 y0)))
                      (outer (fb-batches fb))
                      (w (coerce w 'double-float)) (h (coerce h 'double-float)))
                  (setf (fb-batches fb) '())
                  (dolist (entry entries)
                    (build-entry fb entry))
                  (push (vector texture x0 y0 (- x1 x0) (- y1 y0) (fb-batches fb))
                        (fb-passes fb))
                  (setf (fb-batches fb) outer)
                  (fb-quad fb clip texture x0 y0 x1 y1
                           :u0 x0 :v0 y0 :u1 x0 :v1 y0 :a opacity :mode 4
                           :center (list (+ x (/ w 2)) (+ y (/ h 2)))
                           :half (list (/ w 2) (/ h 2))
                           :radii (and rounded (multiple-value-list (clamp-radii w h radii)))
                           :p2 (list 0 (if rounded 1 0) 0 0))))))
        t))))

(defun fb-group-texture (fb w h)
  "A texture of W x H that the GPU draws on, for a group of this frame:
one kept from the last frames when there is one of that size (it is
cleared when drawn on)."
  (let* ((gpu (fb-gpu fb))
         (key (cons w h))
         (free (gethash key (gpu-group-textures gpu)))
         (kept (if free
                   (progn (setf (gethash key (gpu-group-textures gpu)) (rest free))
                          (first free))
                   (vector (make-gpu-texture (gpu-device gpu) 4 w h :target t) 0 w h))))
    (push kept (fb-groups fb))
    (svref kept 0)))

(defun keep-group-textures (fb)
  "After the frame: the textures of its groups are free for the next ones."
  (let ((gpu (fb-gpu fb)))
    (dolist (kept (fb-groups fb))
      (setf (svref kept 1) (gpu-frame gpu))
      (push kept (gethash (cons (svref kept 2) (svref kept 3)) (gpu-group-textures gpu))))
    (setf (fb-groups fb) '())))

(defun forget-old-group-textures (gpu)
  "Release the textures of groups not drawn for a few frames."
  (let ((empty '()))
    (maphash (lambda (key list)
               (let ((old (remove-if-not (lambda (kept) (> (- (gpu-frame gpu) (svref kept 1)) 10))
                                         list)))
                 (when old
                   (dolist (kept old)
                     (cffi:foreign-funcall "SDL_ReleaseGPUTexture" :pointer (gpu-device gpu)
                                                                   :pointer (svref kept 0) :void))
                   (let ((rest (set-difference list old)))
                     (if rest
                         (setf (gethash key (gpu-group-textures gpu)) rest)
                         (push key empty))))))
             (gpu-group-textures gpu))
    (dolist (key empty) (remhash key (gpu-group-textures gpu)))))

(defun gpu-group-texture-count (&optional (gpu *gpu*))
  "How many textures of groups are kept for the next frames."
  (let ((count 0))
    (maphash (lambda (key list) (declare (ignore key)) (incf count (length list)))
             (gpu-group-textures gpu))
    count))

(defun gpu-text (fb clip font string start end x baseline r g b a)
  "The quads of the glyphs of STRING[START,END), as CANVAS-DRAW-TEXT places
them.  NIL (drawn by the software rasterizer) for a color glyph, or when
the atlas is full: the quads made are then taken back."
  (let* ((gpu (fb-gpu fb))
         (pen (coerce x 'double-float))
         (by (round baseline))
         (a (max 0 (min 1 a)))
         ;; (what to go back to)
         (fill (fb-fill fb))
         (batches (fb-batches fb))
         (count (and batches (svref (first batches) 1))))
    (dolist (shaped (shape-text font string start end) t)
      (let* ((sized (shaped-sized shaped))
             (glyph (render-glyph sized (shaped-glyph shaped))))
        (when (glyph-coverage glyph)
          (let ((place (and (not (glyph-color glyph)) (atlas-place gpu glyph))))
            (unless place
              (setf (fb-fill fb) fill
                    (fb-batches fb) batches)
              (when batches (setf (svref (first batches) 1) count))
              (return-from gpu-text nil))
            (let ((gx (+ (round (+ pen (shaped-x-offset shaped))) (glyph-left glyph)))
                  (gy (- (- by (round (shaped-y-offset shaped))) (glyph-top glyph))))
              (fb-put-quad fb clip nil gx gy (+ gx (glyph-width glyph)) (+ gy (glyph-rows glyph))
                           (svref place 0) (svref place 1) (svref place 2) (svref place 3)
                           r g b a 2))))
        (incf pen (shaped-advance shaped))))))

(defun gpu-image-texture (fb image)
  "The texture of IMAGE (its pixels, made once)."
  (let* ((gpu (fb-gpu fb))
         (cached (gethash image (gpu-images gpu))))
    (or cached
        (let ((data (image-data image))
              (w (image-width image)) (h (image-height image)))
          (when (and (typep data '(simple-array (unsigned-byte 32) (*)))
                     (plusp w) (plusp h) (<= w 8192) (<= h 8192))
            (when (> (hash-table-count (gpu-images gpu)) 512)
              (maphash (lambda (key texture)
                         (declare (ignore key))
                         (push texture (fb-temporary fb)))
                       (gpu-images gpu))
              (clrhash (gpu-images gpu)))
            (let ((texture (make-gpu-texture (gpu-device gpu) 4 w h))
                  (octets (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
              (dotimes (i (* w h))
                (let ((p (aref data i)))
                  (setf (aref octets (* 4 i)) (ldb (byte 8 16) p)
                        (aref octets (+ 1 (* 4 i))) (ldb (byte 8 8) p)
                        (aref octets (+ 2 (* 4 i))) (ldb (byte 8 0) p)
                        (aref octets (+ 3 (* 4 i))) (ldb (byte 8 24) p))))
              (push (list texture 0 0 w h octets) (fb-uploads fb))
              (setf (gethash image (gpu-images gpu)) texture)))))))

;;; ---- what the shaders do not draw

(defun op-bounds (op clip)
  "The rectangle (x0 y0 x1 y1, integers) that OP can draw on: in CLIP, and
in the rectangle of the operation when it says one."
  (let ((x0 (svref clip 0)) (y0 (svref clip 1)) (x1 (svref clip 2)) (y1 (svref clip 3)))
    (multiple-value-bind (ox oy ow oh pad) (op-rectangle op)
      (when ox
        (setf x0 (max x0 (- (floor ox) pad)) y0 (max y0 (- (floor oy) pad))
              x1 (min x1 (+ (ceiling (+ ox ow)) pad)) y1 (min y1 (+ (ceiling (+ oy oh)) pad)))))
    (values x0 y0 x1 y1)))

(defun op-rectangle (op)
  "X Y W H and a margin of what OP draws, when its arguments say it."
  (case (first op)
    ((canvas-fill-rect canvas-fill-gradient canvas-fill-gradient-tiles)
     (destructuring-bind (x y w h &rest rest) (rest op)
       (declare (ignore rest))
       (values x y w h 2)))
    ((canvas-draw-image canvas-fill-mask)
     (destructuring-bind (image x y w h &rest rest) (rest op)
       (declare (ignore image rest))
       (values x y w h 2)))
    (canvas-fill-rounded-rect
     (destructuring-bind (x y w h radii r g b &optional (a 1) (blur 0d0) inner) (rest op)
       (declare (ignore radii r g b a inner))
       (values x y w h (+ 2 (ceiling (* 2 blur))))))
    (canvas-fill-polygon
     (let ((points (second op)))
       (let ((x0 (loop for v in points by #'cddr minimize v))
             (y0 (loop for v in (rest points) by #'cddr minimize v))
             (x1 (loop for v in points by #'cddr maximize v))
             (y1 (loop for v in (rest points) by #'cddr maximize v)))
         (values x0 y0 (- x1 x0) (- y1 y0) 2))))
    (:group
     (destructuring-bind (x y w h &rest rest) (second op)
       (declare (ignore rest))
       (values x y w h 2)))
    (t nil)))

(defvar *gpu-fallbacks* nil
  "When a hash table, FALLBACK-OP counts there the operations it draws, by
their kind (the canvas function, or :group): what the shaders do not draw.")

(defun fallback-op (fb clip op)
  "Draw OP with the software rasterizer on white and on black, and its
pixels (their alpha from the difference) as an image quad.  (The texture is
kept for the next frames that draw the same.)"
  (when *gpu-fallbacks*
    (incf (gethash (first op) *gpu-fallbacks* 0)))
  (multiple-value-bind (x0 y0 x1 y1) (op-bounds op clip)
    (when (and (< x0 x1) (< y0 y1))
      (let* ((gpu (fb-gpu fb))
             (key (list x0 y0 x1 y1 clip op))
             (kept (gethash key (gpu-fallbacks gpu))))
        (when kept
          (setf (svref kept 1) (gpu-frame gpu))
          (when (svref kept 0)
            (fb-put-quad fb clip (svref kept 0) x0 y0 x1 y1 0 0 1 1 0 0 0 1 3))
          (return-from fallback-op t))
        (let ((texture (fallback-texture fb clip op x0 y0 x1 y1)))
          (setf (gethash key (gpu-fallbacks gpu)) (vector texture (gpu-frame gpu)))
          (when texture
            (fb-put-quad fb clip texture x0 y0 x1 y1 0 0 1 1 0 0 0 1 3)))))
    t))

(defun forget-old-fallbacks (gpu)
  "Release the textures of what was not drawn for a while."
  (let ((old '()))
    (maphash (lambda (key kept)
               (when (> (- (gpu-frame gpu) (svref kept 1)) 30)
                 (push key old)
                 (when (svref kept 0)
                   (cffi:foreign-funcall "SDL_ReleaseGPUTexture" :pointer (gpu-device gpu)
                                                                 :pointer (svref kept 0) :void))))
             (gpu-fallbacks gpu))
    (dolist (key old) (remhash key (gpu-fallbacks gpu)))))

(defun fallback-texture (fb clip op x0 y0 x1 y1)
  "The texture of what OP draws in X0 Y0 X1 Y1, or NIL when it draws nothing."
  (progn
      (let ((gpu (fb-gpu fb))
             (white (fb-software-canvas fb :on-white))
             (black (fb-software-canvas fb :on-black))
             (w (- x1 x0)) (h (- y1 y0)))
        (dolist (canvas (list white black))
          (let ((value (if (eq canvas white) 255 0)))
            (setf (canvas-clips canvas) '()
                  (canvas-clip-x0 canvas) 0 (canvas-clip-y0 canvas) 0
                  (canvas-clip-x1 canvas) (canvas-width canvas)
                  (canvas-clip-y1 canvas) (canvas-height canvas))
            (canvas-fill-rect canvas x0 y0 w h value value value)
            (canvas-push-clip canvas x0 y0 w h)
            (replay-entry canvas (cons clip op))
            (canvas-pop-clip canvas)))
        (let ((octets (make-array (* 4 w h) :element-type '(unsigned-byte 8)))
              (on-white (canvas-pixels white)) (on-black (canvas-pixels black))
              (width (canvas-width white))
              (drawn nil))
          (declare (type (simple-array (unsigned-byte 32) (*)) on-white on-black))
          (dotimes (row h)
            (dotimes (col w)
              (let* ((i (+ (* (+ y0 row) width) x0 col))
                     (pw (aref on-white i)) (pb (aref on-black i))
                     (o (* 4 (+ (* row w) col))))
                (unless (and (= pw #xFFFFFF) (= pb 0))
                  (setf drawn t)
                  ;; over white: c a + 255 (1 - a); over black: c a
                  (let ((alpha (- 255 (- (ldb (byte 8 8) pw) (ldb (byte 8 8) pb)))))
                    (setf alpha (max 0 (min 255 alpha)))
                    (flet ((channel (shift)
                             (if (zerop alpha) 0
                                 (min 255 (round (* 255 (ldb (byte 8 shift) pb)) alpha)))))
                      (setf (aref octets o) (channel 16)
                            (aref octets (+ o 1)) (channel 8)
                            (aref octets (+ o 2)) (channel 0)
                            (aref octets (+ o 3)) alpha)))))))
          (when drawn
            (let ((texture (make-gpu-texture (gpu-device gpu) 4 w h)))
              (push (list texture 0 0 w h octets) (fb-uploads fb))
              texture))))))

(defun fb-software-canvas (fb which)
  (let* ((gpu (fb-gpu fb))
         (canvas (if (eq which :on-white) (gpu-on-white gpu) (gpu-on-black gpu))))
    (unless (and canvas (= (canvas-width canvas) (fb-width fb))
                 (= (canvas-height canvas) (fb-height fb)))
      (setf canvas (make-canvas (fb-width fb) (fb-height fb)))
      (if (eq which :on-white)
          (setf (gpu-on-white gpu) canvas)
          (setf (gpu-on-black gpu) canvas)))
    canvas))

;;; ---- drawing a recording

(defun build-recording (gpu recording width height)
  "The quads of RECORDING (a FRAME-BUILD)."
  (incf (gpu-frame gpu))
  (forget-old-fallbacks gpu)
  (forget-old-group-textures gpu)
  (let ((fb (make-frame-build gpu width height)))
    (loop for entry across (recording-ops recording)
          do (build-entry fb entry))
    (when (atlas-full-p gpu)
      ;; (the atlas was full: empty, and the frame made again)
      (atlas-reset gpu)
      (dolist (texture (fb-temporary fb))
        (cffi:foreign-funcall "SDL_ReleaseGPUTexture" :pointer (gpu-device gpu)
                                                      :pointer texture :void))
      (keep-group-textures fb)
      (setf fb (make-frame-build gpu width height))
      (loop for entry across (recording-ops recording)
            do (build-entry fb entry)))
    fb))

(defun fb-title-bar (fb canvas)
  "Draw the software CANVAS above the canvas of FB (at negative y, as
high as it is): the title bar of a window (sbcl-window.lisp).  Its pixels
go to a texture of its size, kept for the next frames (the last few sizes)."
  (let* ((gpu (fb-gpu fb))
         (w (canvas-width canvas)) (h (canvas-height canvas))
         (kept (find-if (lambda (entry) (and (= (first entry) w) (= (second entry) h)))
                        (gpu-title-bars gpu)))
         (texture (if kept
                      (third kept)
                      (make-gpu-texture (gpu-device gpu) 4 w h)))
         (pixels (canvas-pixels canvas))
         (octets (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (declare (type (simple-array (unsigned-byte 32) (*)) pixels))
    (setf (gpu-title-bars gpu)
          (cons (or kept (list w h texture)) (remove kept (gpu-title-bars gpu))))
    (when (> (length (gpu-title-bars gpu)) 4)
      (push (third (car (last (gpu-title-bars gpu)))) (fb-temporary fb))
      (setf (gpu-title-bars gpu) (butlast (gpu-title-bars gpu))))
    (dotimes (i (* w h))
      (let ((p (aref pixels i)))
        (setf (aref octets (* 4 i)) (ldb (byte 8 16) p)
              (aref octets (+ 1 (* 4 i))) (ldb (byte 8 8) p)
              (aref octets (+ 2 (* 4 i))) (ldb (byte 8 0) p)
              (aref octets (+ 3 (* 4 i))) 255)))
    (push (list texture 0 0 w h octets) (fb-uploads fb))
    (fb-put-quad fb (vector 0 (- h) w 0) texture 0 (- h) w 0 0 0 1 1 0 0 0 1 3)))

(defun gpu-render-recording (recording texture width height &key (gpu *gpu*) command-buffer
                                                                    title-bar)
  "Draw RECORDING on TEXTURE (WIDTH x HEIGHT, of the format of the
pipeline).  With COMMAND-BUFFER, the commands go to it (submitted by the
caller); else to one submitted here.  TITLE-BAR: a software canvas as
wide, drawn above the canvas of RECORDING, which is then drawn that many
px down a texture that much taller (the title bar of a window,
sbcl-window.lisp)."
  (let* ((device (gpu-device gpu))
         (fb (build-recording gpu recording width height))
         (top (if title-bar (canvas-height title-bar) 0))
         (cmd (or command-buffer
                  (cffi:foreign-funcall "SDL_AcquireGPUCommandBuffer" :pointer device :pointer))))
    (when title-bar (fb-title-bar fb title-bar))
    ;; uploads: the new glyphs, the images, the gradient stops, the vertices
    (let ((copy (cffi:foreign-funcall "SDL_BeginGPUCopyPass" :pointer cmd :pointer)))
      (let ((uploads (fb-uploads fb)))
        (dolist (pending (gpu-pending gpu))
          (destructuring-bind (x y w h coverage) pending
            (push (list (gpu-atlas gpu) x y w h
                        (coerce coverage '(simple-array (unsigned-byte 8) (*))))
                  uploads)))
        (setf (gpu-pending gpu) '())
        (let ((texels (floor (fill-pointer (fb-stops fb)) 4)))
          (when (plusp texels)
            (let* ((rows (ceiling texels +gpu-stops-width+))
                   (stops (make-array (* 4 rows +gpu-stops-width+) :element-type 'single-float
                                                                    :initial-element 0f0)))
              (replace stops (fb-stops fb))
              (push (list (gpu-stops gpu) 0 0 +gpu-stops-width+ rows stops) uploads))))
        (gpu-upload-textures gpu copy uploads))
      (gpu-upload-vertices gpu copy (fb-floats fb) (fb-fill fb))
      (cffi:foreign-funcall "SDL_EndGPUCopyPass" :pointer copy :void))
    ;; the groups (each on its texture, clear), then the canvas
    (dolist (pass (reverse (fb-passes fb)))
      (gpu-render-pass gpu cmd (svref pass 0) (svref pass 3) (svref pass 4)
                       (svref pass 1) (svref pass 2) (svref pass 5) (plusp (fb-fill fb))
                       nil :cycle t))
    (gpu-render-pass gpu cmd texture width (+ height top) 0 (- top) (fb-batches fb)
                     (plusp (fb-fill fb)) (or (recording-clear recording) #xFFFFFF))
    (unless command-buffer
      (cffi:foreign-funcall "SDL_SubmitGPUCommandBuffer" :pointer cmd :uint8))
    ;; (the textures of this frame only: released once the GPU is done)
    (dolist (texture (fb-temporary fb))
      (cffi:foreign-funcall "SDL_ReleaseGPUTexture" :pointer device :pointer texture :void))
    (keep-group-textures fb)
    fb))

(defun gpu-render-pass (gpu cmd texture width height origin-x origin-y batches vertices clear
                        &key cycle)
  "A render pass of CMD that draws BATCHES on TEXTURE (WIDTH x HEIGHT, at
ORIGIN-X ORIGIN-Y on the canvas), cleared to CLEAR (#xRRGGBB; NIL:
transparent).  VERTICES: the vertex buffer has some.  CYCLE: TEXTURE may
be given a new memory if the GPU still draws with it (it is cleared)."
  (cffi:with-foreign-objects ((target :uint8 64) (binding :uint8 16)
                              (samplers :uint8 48) (rect :int32 4) (uniform :float 4))
    (dotimes (i 64) (setf (cffi:mem-aref target :uint8 i) 0))
    (setf (cffi:mem-ref target :pointer 0) texture
          (cffi:mem-ref target :float 16) (if clear (/ (ldb (byte 8 16) clear) 255f0) 0f0)
          (cffi:mem-ref target :float 20) (if clear (/ (ldb (byte 8 8) clear) 255f0) 0f0)
          (cffi:mem-ref target :float 24) (if clear (/ (ldb (byte 8 0) clear) 255f0) 0f0)
          (cffi:mem-ref target :float 28) (if clear 1f0 0f0)
          (cffi:mem-ref target :uint32 32) 1   ; clear
          (cffi:mem-ref target :uint32 36) 0   ; store
          (cffi:mem-ref target :uint8 56) (if cycle 1 0))
    (let ((pass (cffi:foreign-funcall "SDL_BeginGPURenderPass" :pointer cmd :pointer target
                                      :uint32 1 :pointer (cffi:null-pointer) :pointer)))
      (cffi:foreign-funcall "SDL_BindGPUGraphicsPipeline" :pointer pass
                            :pointer (gpu-pipeline gpu (gpu-target-format gpu texture)) :void)
      (setf (cffi:mem-aref uniform :float 0) (float width 1f0)
            (cffi:mem-aref uniform :float 1) (float height 1f0)
            (cffi:mem-aref uniform :float 2) (float origin-x 1f0)
            (cffi:mem-aref uniform :float 3) (float origin-y 1f0))
      (cffi:foreign-funcall "SDL_PushGPUVertexUniformData" :pointer cmd :uint32 0
                                                           :pointer uniform :uint32 16 :void)
      (when vertices
        (dolist (batch (reverse batches))
          (let* ((clip (svref batch 3))
                 (x0 (max 0 (min width (- (svref clip 0) origin-x))))
                 (y0 (max 0 (min height (- (svref clip 1) origin-y))))
                 (x1 (max x0 (min width (- (svref clip 2) origin-x))))
                 (y1 (max y0 (min height (- (svref clip 3) origin-y)))))
            (when (and (< x0 x1) (< y0 y1))
              (setf (cffi:mem-aref rect :int32 0) x0
                    (cffi:mem-aref rect :int32 1) y0
                    (cffi:mem-aref rect :int32 2) (- x1 x0)
                    (cffi:mem-aref rect :int32 3) (- y1 y0))
              (cffi:foreign-funcall "SDL_SetGPUScissor" :pointer pass :pointer rect :void)
              (setf (cffi:mem-ref samplers :pointer 0) (gpu-atlas gpu)
                    (cffi:mem-ref samplers :pointer 8) (gpu-nearest gpu)
                    (cffi:mem-ref samplers :pointer 16) (or (svref batch 2) (gpu-white gpu))
                    (cffi:mem-ref samplers :pointer 24) (gpu-linear gpu)
                    (cffi:mem-ref samplers :pointer 32) (gpu-stops gpu)
                    (cffi:mem-ref samplers :pointer 40) (gpu-nearest gpu))
              (cffi:foreign-funcall "SDL_BindGPUFragmentSamplers" :pointer pass :uint32 0
                                                                  :pointer samplers :uint32 3 :void)
              ;; (the quads of the batch, one an instance of six vertices:
              ;; the buffer is bound from its first)
              (setf (cffi:mem-ref binding :pointer 0) (gpu-vertex-buffer gpu)
                    (cffi:mem-ref binding :uint32 8) (* 4 +gpu-quad-floats+ (svref batch 0)))
              (cffi:foreign-funcall "SDL_BindGPUVertexBuffers" :pointer pass :uint32 0
                                                               :pointer binding :uint32 1 :void)
              (cffi:foreign-funcall "SDL_DrawGPUPrimitives" :pointer pass
                                                            :uint32 6 :uint32 (svref batch 1)
                                                            :uint32 0 :uint32 0
                                                            :void)))))
      (cffi:foreign-funcall "SDL_EndGPURenderPass" :pointer pass :void))))

(defvar *gpu-target-formats* (make-hash-table :test 'equal)
  "The format of the textures drawn on (the swapchain's, the offscreen's).")

(defun gpu-target-format (gpu texture)
  (declare (ignore gpu))
  (gethash (cffi:pointer-address texture) *gpu-target-formats* 4))

;;; ---- drawing offscreen and reading the pixels back (tests, screenshots)

(defun gpu-offscreen-texture (gpu width height)
  "A texture of WIDTH x HEIGHT to draw on, not shown (made again when the
size changes)."
  (unless (equal (gpu-offscreen-size gpu) (cons width height))
    (when (gpu-offscreen gpu)
      (cffi:foreign-funcall "SDL_ReleaseGPUTexture" :pointer (gpu-device gpu)
                                                    :pointer (gpu-offscreen gpu) :void))
    (setf (gpu-offscreen gpu) (make-gpu-texture (gpu-device gpu) 4 width height :target t)
          (gpu-offscreen-size gpu) (cons width height)))
  (gpu-offscreen gpu))

(defun gpu-wait-fence (fence &key (gpu *gpu*))
  "Wait until the GPU has done the commands of FENCE, and release it."
  (let ((device (gpu-device gpu)))
    (cffi:with-foreign-object (fences :pointer 1)
      (setf (cffi:mem-aref fences :pointer 0) fence)
      (cffi:foreign-funcall "SDL_WaitForGPUFences" :pointer device :uint8 1
                                                   :pointer fences :uint32 1 :uint8))
    (cffi:foreign-funcall "SDL_ReleaseGPUFence" :pointer device :pointer fence :void)))

(defun gpu-wait (gpu cmd)
  "Submit the command buffer CMD and wait until the GPU has done it."
  (gpu-wait-fence (cffi:foreign-funcall "SDL_SubmitGPUCommandBufferAndAcquireFence"
                                        :pointer cmd :pointer)
                  :gpu gpu))

(defun gpu-submit-offscreen (recording width height &key (gpu *gpu*))
  "Draw RECORDING on a texture that is not shown: the commands are made and
submitted, and the fence of their end is returned (for GPU-WAIT-FENCE).
(The time until it returns is the work of the CPU; the wait after, the
GPU's.)"
  (let ((cmd (cffi:foreign-funcall "SDL_AcquireGPUCommandBuffer" :pointer (gpu-device gpu)
                                   :pointer)))
    (gpu-render-recording recording (gpu-offscreen-texture gpu width height) width height
                          :gpu gpu :command-buffer cmd)
    (cffi:foreign-funcall "SDL_SubmitGPUCommandBufferAndAcquireFence" :pointer cmd :pointer)))

(defun gpu-render-offscreen (recording width height &key (gpu *gpu*))
  "Draw RECORDING on a texture that is not shown, and wait until it is drawn
(to measure what a frame costs)."
  (gpu-wait-fence (gpu-submit-offscreen recording width height :gpu gpu) :gpu gpu))

(defun gpu-render-to-canvas (recording canvas &key (gpu *gpu*) title-bar)
  "Draw RECORDING with the GPU and put the pixels on the software CANVAS
(its size; with TITLE-BAR, GPU-RENDER-RECORDING, RECORDING is below it):
how the GPU drew it, to compare."
  (let ((device (gpu-device gpu))
         (width (canvas-width canvas)) (height (canvas-height canvas)))
    (let* ((texture (gpu-offscreen-texture gpu width height))
           (cmd (cffi:foreign-funcall "SDL_AcquireGPUCommandBuffer" :pointer device :pointer))
           (size (* 4 width height))
           (download (cffi:with-foreign-object (info :uint8 12)
                       (setf (cffi:mem-ref info :uint32 0) 1
                             (cffi:mem-ref info :uint32 4) size
                             (cffi:mem-ref info :uint32 8) 0)
                       (cffi:foreign-funcall "SDL_CreateGPUTransferBuffer" :pointer device
                                                                           :pointer info :pointer))))
      (gpu-render-recording recording texture width
                            (- height (if title-bar (canvas-height title-bar) 0))
                            :gpu gpu :command-buffer cmd :title-bar title-bar)
      (let ((copy (cffi:foreign-funcall "SDL_BeginGPUCopyPass" :pointer cmd :pointer)))
        (cffi:with-foreign-objects ((region :uint8 40) (destination :uint8 24))
          (dotimes (i 40) (setf (cffi:mem-aref region :uint8 i) 0))
          (dotimes (i 24) (setf (cffi:mem-aref destination :uint8 i) 0))
          (setf (cffi:mem-ref region :pointer 0) texture
                (cffi:mem-ref region :uint32 28) width
                (cffi:mem-ref region :uint32 32) height
                (cffi:mem-ref region :uint32 36) 1
                (cffi:mem-ref destination :pointer 0) download
                (cffi:mem-ref destination :uint32 12) width
                (cffi:mem-ref destination :uint32 16) height)
          (cffi:foreign-funcall "SDL_DownloadFromGPUTexture" :pointer copy :pointer region
                                                             :pointer destination :void))
        (cffi:foreign-funcall "SDL_EndGPUCopyPass" :pointer copy :void))
      (gpu-wait gpu cmd)
      (let ((p (cffi:foreign-funcall "SDL_MapGPUTransferBuffer" :pointer device :pointer download
                                     :uint8 0 :pointer))
            (pixels (canvas-pixels canvas)))
        (dotimes (i (* width height))
          (setf (aref pixels i)
                (logior (ash (cffi:mem-aref p :uint8 (* 4 i)) 16)
                        (ash (cffi:mem-aref p :uint8 (+ 1 (* 4 i))) 8)
                        (cffi:mem-aref p :uint8 (+ 2 (* 4 i))))))
        (cffi:foreign-funcall "SDL_UnmapGPUTransferBuffer" :pointer device :pointer download :void))
      (cffi:foreign-funcall "SDL_ReleaseGPUTransferBuffer" :pointer device :pointer download :void)
      canvas)))

;;; ---- the window

(defun gpu-window-p ()
  "True when the window draws with the GPU: CLAIRN_GPU is 1 and a device
can be made."
  (and (equal (getenv "CLAIRN_GPU") "1")
       (gpu-available-p)))

(defun gpu-present-recording (window recording width height &key title-bar)
  "Draw RECORDING (of a canvas WIDTH x HEIGHT) on the swapchain of WINDOW,
below TITLE-BAR (GPU-RENDER-RECORDING), and show it."
  (let* ((gpu (make-gpu window))
         (device (gpu-device gpu))
         (cmd (cffi:foreign-funcall "SDL_AcquireGPUCommandBuffer" :pointer device :pointer)))
    (cffi:with-foreign-objects ((texture :pointer) (tw :uint32) (th :uint32))
      (setf (cffi:mem-ref texture :pointer) (cffi:null-pointer))
      (when (and (/= 0 (cffi:foreign-funcall "SDL_WaitAndAcquireGPUSwapchainTexture"
                                             :pointer cmd :pointer window :pointer texture
                                             :pointer tw :pointer th :uint8))
                 (not (cffi:null-pointer-p (cffi:mem-ref texture :pointer))))
        (let ((target (cffi:mem-ref texture :pointer)))
          (setf (gethash (cffi:pointer-address target) *gpu-target-formats*)
                (cffi:foreign-funcall "SDL_GetGPUSwapchainTextureFormat" :pointer device
                                                                         :pointer window :uint32))
          (gpu-render-recording recording target width height :gpu gpu :command-buffer cmd
                                                                :title-bar title-bar))))
    (cffi:foreign-funcall "SDL_SubmitGPUCommandBuffer" :pointer cmd :uint8)))
