;;;; The browser: the entry of the part (docs/packages.md).
;;;;
;;;; Each file of src/browser/ is a package of its own (clairn/browser/loader,
;;;; clairn/browser/window, ...).  This file imports every file in the order
;;;; they load and exports again the names the rest of Clairn and the
;;;; application use.  The nickname clairn.browser is the name the callers
;;;; have used.

(defpackage :clairn/browser
  (:nicknames :clairn.browser)
  (:use)
  (:import-from :clairn/browser/loader #:*log-fetches* #:clear-resource-cache #:collect-stylesheets
                #:document-base-url #:element-image-url #:fetch-resource #:frame-page-laid-out
                #:layout-page #:load-images #:load-page #:load-page-from-string #:load-web-fonts
                #:page #:page-boxes #:page-data #:page-display-list #:page-document #:page-encoding
                #:page-engine #:page-flush #:page-height #:page-hooks #:page-image #:page-loop
                #:page-p #:page-response #:page-scripting #:page-scroll-x #:page-scroll-y
                #:page-url #:page-width #:page-window #:paint-page #:resolve-url #:restyle-page
                #:save-download)
  (:import-from :clairn/browser/scripting #:frame-page #:load-page-settled #:page-dirty-p
                #:page-element-rect #:page-errors #:page-eval #:run-page-loop)
  (:import-from :clairn/browser/embedder #:browser-embedder #:browser-view-top #:embedder
                #:embedder-p #:make-embedder)
  (:import-from :clairn/browser/window #:browser #:browser-back #:browser-can-go-p
                #:browser-cancel-press #:browser-closed-p #:browser-discard #:browser-dragging-p
                #:browser-draw #:browser-draw-page #:browser-error #:browser-event
                #:browser-forward #:browser-height #:browser-hover #:browser-live-animations
                #:browser-name #:browser-navigate #:browser-navigate-soon #:browser-page
                #:browser-page-event #:browser-pending-p #:browser-record-frames #:browser-reload
                #:browser-resize #:browser-run-loop #:browser-run-ready #:browser-script-command
                #:browser-script-context #:browser-scripting #:browser-scroll-x #:browser-scroll-y
                #:browser-set-zoom #:browser-settle #:browser-title #:browser-url #:browser-wait
                #:browser-width #:browser-zoom #:make-browser #:make-headless-embedder
                #:native-element-font #:native-focused-element)
  (:import-from :clairn/browser/document #:browser-app-sheets #:browser-document
                #:browser-set-app-sheets #:browser-show-document #:browser-window-of-page
                #:make-blank-document)
  (:import-from :clairn/browser/native)
  (:import-from :clairn/browser/fonts)
  (:import-from :clairn/browser/media)
  (:import-from :clairn/browser/svg-text)
  (:import-from :clairn/browser/svg-image)
  (:import-from :clairn/browser/svg-paint)
  (:import-from :clairn/browser/svg-filter)
  (:import-from :clairn/browser/svg-geometry)
  (:import-from :clairn/browser/bench)
  (:export #:*log-fetches* #:browser #:browser-app-sheets #:browser-back #:browser-can-go-p
           #:browser-cancel-press #:browser-closed-p #:browser-discard #:browser-document
           #:browser-dragging-p #:browser-draw #:browser-draw-page #:browser-embedder
           #:browser-error #:browser-event #:browser-forward #:browser-height #:browser-hover
           #:browser-live-animations #:browser-name #:browser-navigate #:browser-navigate-soon
           #:browser-page #:browser-page-event #:browser-pending-p #:browser-record-frames
           #:browser-reload #:browser-resize #:browser-run-loop #:browser-run-ready
           #:browser-script-command #:browser-script-context #:browser-scripting #:browser-scroll-x
           #:browser-scroll-y #:browser-set-app-sheets #:browser-set-zoom #:browser-settle
           #:browser-show-document #:browser-title #:browser-url #:browser-view-top #:browser-wait
           #:browser-width #:browser-window-of-page #:browser-zoom #:clear-resource-cache
           #:collect-stylesheets #:document-base-url #:element-image-url #:embedder #:embedder-p
           #:fetch-resource #:frame-page #:frame-page-laid-out #:layout-page #:load-images
           #:load-page #:load-page-from-string #:load-page-settled #:load-web-fonts
           #:make-blank-document #:make-browser #:make-embedder #:make-headless-embedder
           #:native-element-font #:native-focused-element #:page #:page-boxes #:page-data
           #:page-dirty-p #:page-display-list #:page-document #:page-element-rect #:page-encoding
           #:page-engine #:page-errors #:page-eval #:page-flush #:page-height #:page-hooks
           #:page-image #:page-loop #:page-p #:page-response #:page-scripting #:page-scroll-x
           #:page-scroll-y #:page-url #:page-width #:page-window #:paint-page #:resolve-url
           #:restyle-page #:run-page-loop #:save-download))
