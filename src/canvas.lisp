;;;; The bitmap of a <canvas> and its 2D context (CanvasRenderingContext2D),
;;;; drawn by Clairn itself: paths are flattened, stroked into polygons and
;;;; filled with antialiasing into a premultiplied RGBA bitmap.  Only text
;;;; (its glyphs) and the pixels of decoded images come from the platform.
;;;;
;;;; Pixels are kept as octets (four per pixel), never packed into one
;;;; integer: clysm's fixnums have 31 bits.
;;;;
;;;; The entry of src/canvas/, which re-exports the names the other parts
;;;; use.  The nickname clairn.canvas is the name the callers have used.

(defpackage :clairn/canvas
  (:nicknames :clairn.canvas)
  (:use)
  (:import-from :clairn/canvas/raster #:bitmap #:bitmap-p #:make-bitmap #:bitmap-width
                #:bitmap-height #:bitmap-pixels #:bitmap-tile-count #:bitmap-generation
                #:bitmap-image #:bitmap-on-change #:bitmap-empty-p #:resize-bitmap #:bitmap-rgba
                #:put-rgba #:image-premultiplied)
  (:import-from :clairn/canvas/context #:context #:context-p #:make-context #:context-bitmap
                #:context-owner #:reset-context #:fill-style #:stroke-style #:set-fill-style
                #:set-stroke-style #:style-string #:make-linear-gradient #:make-radial-gradient
                #:make-conic-gradient #:gradient-add-stop #:make-pattern #:pattern-set-transform
                #:canvas-gradient-p #:canvas-pattern-p #:canvas-gradient-js #:canvas-pattern-js
                #:line-width #:line-cap #:line-join #:miter-limit #:line-dash #:line-dash-offset
                #:set-line-dash #:global-alpha #:composite-operation #:context-font
                #:set-context-font #:text-align #:text-baseline #:text-direction #:shadow-blur
                #:shadow-color #:set-shadow-color #:shadow-offset-x #:shadow-offset-y
                #:image-smoothing #:context-filter #:set-context-filter #:letter-spacing
                #:set-letter-spacing #:word-spacing #:set-word-spacing #:save-state
                #:restore-state #:context-transform #:set-transform #:transform-by #:translate
                #:scale-by #:rotate-by #:reset-transform #:begin-path #:close-path #:move-to
                #:line-to #:quadratic-curve-to #:bezier-curve-to #:arc #:arc-to #:ellipse #:rect
                #:round-rect #:swap-path #:fill-path #:stroke-path #:clip-path #:point-in-path-p
                #:point-in-stroke-p #:fill-rect #:stroke-rect #:clear-rect #:fill-text
                #:stroke-text #:measure-text #:draw-image #:get-image-data #:put-image-data
                #:draw-rgba-polygon)
  (:import-from :clairn/canvas/png #:encode-png #:base64-encode)
  (:export
   ;; bitmaps
   #:bitmap #:bitmap-p #:make-bitmap #:bitmap-width #:bitmap-height
   #:bitmap-pixels #:bitmap-tile-count #:bitmap-generation #:bitmap-image #:bitmap-on-change #:bitmap-empty-p
   #:resize-bitmap #:bitmap-rgba #:put-rgba #:image-premultiplied
   ;; the 2D context
   #:context #:context-p #:make-context #:context-bitmap #:context-owner
   #:reset-context
   #:fill-style #:stroke-style #:set-fill-style #:set-stroke-style
   #:style-string #:make-linear-gradient #:make-radial-gradient #:make-conic-gradient
   #:gradient-add-stop #:make-pattern #:pattern-set-transform #:canvas-gradient-p
   #:canvas-pattern-p #:canvas-gradient-js #:canvas-pattern-js
   #:line-width #:line-cap #:line-join #:miter-limit #:line-dash #:line-dash-offset
   #:set-line-dash #:global-alpha #:composite-operation #:context-font #:set-context-font
   #:text-align #:text-baseline #:text-direction #:shadow-blur #:shadow-color
   #:set-shadow-color #:shadow-offset-x #:shadow-offset-y #:image-smoothing
   #:context-filter #:set-context-filter #:letter-spacing #:set-letter-spacing
   #:word-spacing #:set-word-spacing
   #:save-state #:restore-state #:context-transform #:set-transform #:transform-by
   #:translate #:scale-by #:rotate-by #:reset-transform
   #:begin-path #:close-path #:move-to #:line-to #:quadratic-curve-to #:bezier-curve-to
   #:arc #:arc-to #:ellipse #:rect #:round-rect #:swap-path
   #:fill-path #:stroke-path #:clip-path #:point-in-path-p #:point-in-stroke-p
   #:fill-rect #:stroke-rect #:clear-rect
   #:fill-text #:stroke-text #:measure-text
   #:draw-image #:get-image-data #:put-image-data
   #:encode-png #:base64-encode
   ;; for the painter
   #:draw-rgba-polygon))
