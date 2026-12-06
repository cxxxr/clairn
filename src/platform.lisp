;;;; What differs between hosts: the entry of src/platform/.
;;;;
;;;; Each host has its own files (sbcl.lisp and the files of SBCL and the
;;;; native build, or clysm.lisp and clysm-canvas.lisp for the JavaScript
;;;; host), which define the functions that common.lisp names; the rest of
;;;; Clairn calls only these, through this package.  The nameless :import-from
;;;; below have ASDF load the files of the host: package-inferred systems read
;;;; them with the features of the Lisp that builds.

(defpackage :clairn/platform
  (:use)
  (:import-from :clairn/platform/common #:exchange #:run-main #:exit #:getenv
                                        #:command-line-arguments #:program-file #:read-file-octets
                                        #:write-file-octets #:file-exists-p #:ensure-directory
                                        #:move-file #:remove-file #:current-time-ms #:compile-native
                                        #:compile-native-later
                                        #:random-octets
                                        #:pmap #:collect-garbage-when-idle #:run-in-background
                                        #:background-result #:network-error #:network-error-message
                                        #:font #:font-p #:font-key #:font-size #:font-ascent
                                        #:font-descent #:font-line-gap #:font-x-height
                                        #:font-cap-height #:font-underline-offset
                                        #:font-underline-thickness #:font-data #:font-families
                                        #:font-weight #:font-italic #:font-space-width #:open-font
                                        #:text-width #:char-width #:default-font-family
                                        #:register-web-font #:text-extent #:text-control-width
                                        #:text-area-width #:font-stretch-score #:font-with-features
                                        #:glyphs-differ-p #:image #:image-p
                                        #:image-width #:image-height #:image-data #:decode-image
                                        #:make-image #:canvas #:make-canvas #:canvas-width
                                        #:canvas-height #:canvas-pixels #:canvas-clear
                                        #:canvas-fill-rect #:canvas-draw-text #:canvas-stroke-text
                                        #:canvas-draw-image #:canvas-push-clip #:canvas-pop-clip
                                        #:canvas-save-png #:canvas-fill-gradient
                                        #:canvas-fill-gradient-tiles #:canvas-fill-rounded-rect
                                        #:canvas-push-layer #:canvas-pop-layer #:canvas-fill-mask
                                        #:canvas-fill-polygon #:canvas-draw-transformed
                                        #:canvas-coverage #:canvas-keeps-pixels-p
                                        #:canvas-start-recording #:canvas-stop-recording
                                        #:canvas-replay-recording #:make-gpu #:gpu-available-p
                                        #:gpu-render-to-canvas #:gpu-render-recording
                                        #:gpu-render-offscreen #:gpu-submit-offscreen
                                        #:gpu-wait-fence #:gpu-window-p #:*gpu-fallbacks*
                                        #:image-rgba-octets #:make-image-from-rgba #:decode-svg
                                        #:svg-use-supported-p #:svg-text-supported-p
                                        #:svg-marker-supported-p #:svg-image-supported-p
                                        #:svg-clip-supported-p #:svg-filter-supported-p
                                        #:image-decoder-available-p #:run-window #:set-window-title
                                        #:with-global-lock #:window-open-p #:set-window-size
                                        #:set-window-minimum-size #:set-window-icon
                                        #:show-file-dialog #:os-window #:os-window-p #:open-window
                                        #:close-window #:raise-window #:post-window-event
                                        #:main-window #:current-window #:focused-os-window
                                        #:window-position #:set-window-position
                                        #:window-fullscreen-p #:set-window-fullscreen
                                        #:show-message-box #:set-application-metadata
                                        #:set-window-class #:clipboard-text #:set-clipboard-text
                                        #:set-pointer-shape #:set-text-input-area #:clear-text-composition #:run-async
                                        #:post #:take-posted #:wait-for-posted #:schedule-tick #:events-pending-p
                                        #:run-shell-command #:open-audio-output
                                        #:audio-output-write #:audio-output-queued
                                        #:set-audio-output-gain #:close-audio-output)
  (:import-from :clairn/platform/svg-colors)
  #+sbcl (:import-from :clairn/platform/sbcl)
  #+clysm-native (:import-from :clairn/platform/native)
  #+(or sbcl clysm-native) (:import-from :clairn/platform/sbcl-window)
  #+(or sbcl clysm-native) (:import-from :clairn/platform/gpu)
  #+(or sbcl clysm-native) (:import-from :clairn/platform/sbcl-audio)
  #+(and clysm (not clysm-native)) (:import-from :clairn/platform/clysm-canvas)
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
           #:close-audio-output))
