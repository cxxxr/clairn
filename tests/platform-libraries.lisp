;;;; Tests of the loading of the native libraries on SBCL: CFFI closes a
;;;; library before it loads it, and SDL closed while its threads run (the
;;;; PipeWire thread of the audio) crashed them.  What asks for a library
;;;; that is loaded does not load it again.

(defpackage :clairn-tests/platform-libraries
  (:use :cl :clairn/test)
  (:import-from :clairn/platform))

(in-package :clairn-tests/platform-libraries)

#+sbcl
(defun libraries-closed-by (function)
  "The libraries that CFFI closed while FUNCTION ran."
  (let ((closed '()))
    (sb-int:encapsulate 'cffi:close-foreign-library 'closed
                        (lambda (close library)
                          (push library closed)
                          (funcall close library)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'cffi:close-foreign-library 'closed))
    closed))

#+sbcl
(deftest loaded-libraries-are-not-loaded-again
  ;; (SDL3 and SDL3_image loaded, then asked for again by the images and
  ;; the audio as they start)
  (is (clairn/platform:image-decoder-available-p))
  (let ((closed (libraries-closed-by
                 (lambda ()
                   (let ((clairn/platform/sbcl-canvas::*sdl-image-loaded* nil))
                     (clairn/platform/sbcl-canvas::ensure-sdl-image))
                   (let ((clairn/platform/sbcl-audio::*audio-state* nil))
                     (clairn/platform/sbcl-audio::ensure-audio))))))
    (is (not (member 'clairn/platform/sbcl-canvas::libsdl3 closed))))
  ;; zlib, for each PNG written
  (let ((canvas (clairn/platform:make-canvas 4 4))
        (path (format nil "~A/clairn-libraries-~D.png"
                      (string-right-trim "/" (or (clairn/platform:getenv "TMPDIR") "/tmp"))
                      (random 1000000))))
    (unwind-protect
         (progn
           (clairn/platform:canvas-save-png canvas path)
           (is (not (member 'clairn/platform/sbcl-canvas::libz
                            (libraries-closed-by
                             (lambda () (clairn/platform:canvas-save-png canvas path)))))))
      (when (probe-file path) (delete-file path)))))
