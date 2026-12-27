;;;; Paint: the display list of a laid out box tree, and its rendering on a
;;;; canvas.
;;;;
;;;; The entry of src/paint/, which re-exports the names the other parts use.

(defpackage :clairn/paint
  (:use)
  (:import-from :clairn/paint/paint #:*canvas-image* #:*frame-items* #:*image-at-scale*
                #:*image-for-url* #:*painted-indeterminate-progress* #:*progress-phase*
                #:*reuse-paint* #:*svg-image* #:*svg-mask* #:*svg-proportions* #:*video-image* #:canvas-background
                #:display-list-extents #:extents-damage #:paint-box-image #:paint-document
                #:render-display-list #:resizer-corner #:resizer-left-p #:resizer-p #:scrollbar-track
                #:scroll-layer-box-p)
  (:export #:*canvas-image* #:*frame-items* #:*image-at-scale* #:*image-for-url*
           #:*painted-indeterminate-progress* #:*progress-phase* #:*reuse-paint* #:*svg-image*
           #:*svg-mask* #:*svg-proportions* #:*video-image* #:canvas-background #:display-list-extents #:extents-damage
           #:paint-box-image #:paint-document #:render-display-list #:resizer-corner
           #:resizer-left-p #:resizer-p #:scroll-layer-box-p #:scrollbar-track))
