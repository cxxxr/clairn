;;;; Paint: the display list of a laid out box tree, and its rendering on a
;;;; canvas.
;;;;
;;;; The entry of src/paint/, which re-exports the names the other parts
;;;; use.  The nickname clairn.paint is the name the callers have used.

(defpackage :clairn/paint
  (:nicknames :clairn.paint)
  (:use)
  (:import-from :clairn/paint/paint #:*canvas-image* #:*frame-items* #:*image-at-scale*
                #:*image-for-url* #:*painted-indeterminate-progress* #:*progress-phase*
                #:*reuse-paint* #:*svg-image* #:*svg-mask* #:*video-image* #:canvas-background
                #:display-list-extents #:extents-damage #:paint-box-image #:paint-document
                #:render-display-list #:scroll-layer-box-p)
  (:export #:*canvas-image* #:*frame-items* #:*image-at-scale* #:*image-for-url*
           #:*painted-indeterminate-progress* #:*progress-phase* #:*reuse-paint* #:*svg-image*
           #:*svg-mask* #:*video-image* #:canvas-background #:display-list-extents #:extents-damage
           #:paint-box-image #:paint-document #:render-display-list #:scroll-layer-box-p))
