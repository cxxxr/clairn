;;;; Sound on SBCL and the native build: an audio stream of SDL3 on the
;;;; default playback device.  SDL plays what is queued on a thread of its
;;;; own; Clairn puts the PCM (32-bit floats, the channels interleaved) and
;;;; asks how much of it is still to play.  Without an audio device (or
;;;; without SDL3) no output opens, and the caller plays silently.

(defpackage :clairn/platform/sbcl-audio
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:open-audio-output #:audio-output-write
                                        #:audio-output-queued #:set-audio-output-gain
                                        #:close-audio-output)
  (:import-from :clairn/platform/sbcl-canvas #:libsdl3)
  (:import-from :cffi))
(in-package :clairn/platform/sbcl-audio)

(defconstant +sdl-init-audio+ #x10)
(defconstant +default-playback+ #xFFFFFFFF)
(defconstant +audio-f32le+ #x8120)

(defvar *audio-state* nil
  "NIL before the first output, :YES when SDL's audio started, :NO when it
cannot (no SDL3, no audio device).")

(defstruct (audio-output (:constructor %make-audio-output))
  (stream nil)          ; the SDL_AudioStream, NIL once closed
  (channels 1))

(defun ensure-audio ()
  (when (null *audio-state*)
    (setf *audio-state*
          (handler-case
              (progn
                ;; (not again when it is loaded: CFFI closes it first, and
                ;; SDL unloaded under its running threads crashes them)
                (unless (cffi:foreign-library-loaded-p 'libsdl3)
                  (cffi:use-foreign-library libsdl3))
                (if (or (/= 0 (logand (cffi:foreign-funcall "SDL_WasInit" :uint32 +sdl-init-audio+
                                                                          :uint32)
                                      +sdl-init-audio+))
                        (/= 0 (cffi:foreign-funcall "SDL_InitSubSystem" :uint32 +sdl-init-audio+
                                                                        :uint8)))
                    :yes
                    :no))
            (error () :no))))
  (eq *audio-state* :yes))

(defun open-audio-output (rate channels)
  "An output that plays CHANNELS channels of RATE samples a second, or NIL
when no sound can be played."
  (when (and (plusp rate) (<= 1 channels 8) (ensure-audio))
    (cffi:with-foreign-object (spec :int32 3)
      (setf (cffi:mem-aref spec :int32 0) +audio-f32le+
            (cffi:mem-aref spec :int32 1) channels
            (cffi:mem-aref spec :int32 2) rate)
      (let ((stream (cffi:foreign-funcall "SDL_OpenAudioDeviceStream"
                                          :uint32 +default-playback+ :pointer spec
                                          :pointer (cffi:null-pointer) :pointer (cffi:null-pointer)
                                          :pointer)))
        (unless (cffi:null-pointer-p stream)
          (cffi:foreign-funcall "SDL_ResumeAudioStreamDevice" :pointer stream :uint8)
          (%make-audio-output :stream stream :channels channels))))))

(defun audio-output-write (output pcm count)
  "Queue COUNT samples of each channel of PCM (a vector of single-float
vectors) on OUTPUT."
  (let ((stream (audio-output-stream output))
        (channels (audio-output-channels output)))
    (when (and stream (plusp count))
      (let ((n (* count channels)))
        (cffi:with-foreign-object (buffer :float n)
          (dotimes (c channels)
            (let ((v (aref pcm (min c (1- (length pcm))))))
              (dotimes (i count)
                (setf (cffi:mem-aref buffer :float (+ (* i channels) c))
                      (coerce (aref v i) 'single-float)))))
          (cffi:foreign-funcall "SDL_PutAudioStreamData" :pointer stream :pointer buffer
                                                         :int (* 4 n) :uint8))))
    output))

(defun audio-output-queued (output)
  "The samples (of each channel) queued on OUTPUT that are still to play."
  (let ((stream (audio-output-stream output)))
    (if stream
        (let ((bytes (cffi:foreign-funcall "SDL_GetAudioStreamQueued" :pointer stream :int)))
          (if (minusp bytes) 0 (floor bytes (* 4 (audio-output-channels output)))))
        0)))

(defun set-audio-output-gain (output gain)
  "Play OUTPUT at GAIN (0: silent, 1: as it is)."
  (let ((stream (audio-output-stream output)))
    (when stream
      (cffi:foreign-funcall "SDL_SetAudioStreamGain" :pointer stream
                                                     :float (coerce gain 'single-float) :uint8))
    output))

(defun close-audio-output (output)
  "Stop OUTPUT (what is queued is dropped)."
  (let ((stream (audio-output-stream output)))
    (when stream
      (setf (audio-output-stream output) nil)
      (cffi:foreign-funcall "SDL_DestroyAudioStream" :pointer stream :void))
    nil))
