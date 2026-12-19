;;;; Bitmaps, coverage masks, the polygon rasterizer and compositing.

(defpackage :clairn/canvas/raster
  (:use :cl :clairn/util)
  (:import-from :clairn/css)
  (:import-from :clairn/platform)
  (:export #:bitmap #:make-bitmap #:bitmap-p #:bitmap-width #:bitmap-height #:bitmap-generation
           #:bitmap-on-change #:fill-bitmap #:resize-bitmap #:bitmap-empty-p #:bitmap-tile-count #:div255
           #:bitmap-rgba #:bitmap-pixels #:put-rgba #:image-premultiplied #:color-paint
           #:bitmap-image #:mask #:make-mask #:mask-x #:mask-y #:mask-width #:mask-height
           #:mask-data #:polygon-mask #:point-in-polygons-p #:intersect-clip #:blur-mask
           #:*unbounded-operations* #:composite))
(in-package :clairn/canvas/raster)

;;; ---- bitmaps: premultiplied RGBA, four octets a pixel
;;;
;;; The pixels are kept in tiles of +TILE+ x +TILE+, each made when
;;; something is first drawn on it: a large canvas costs only what is
;;; drawn on it.  A missing tile is transparent black.

(defconstant +tile-shift+ 7)
(defconstant +tile+ 128)
(defconstant +tile-octets+ (* 4 128 128))

(defparameter *max-bitmap-side* 32767
  "The longest side a canvas can have (as Chrome's).")
(defparameter *max-bitmap-pixels* (* 32768 8192)
  "A canvas larger than this has no bitmap (as Chrome's).")
(defparameter *display-pixels* (* 4096 4096)
  "A canvas larger than this is shown through a smaller image.")

(defstruct (bitmap (:constructor %make-bitmap (width height tiles-x tiles)))
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (tiles-x 0 :type fixnum)                 ; tiles in a row
  (tiles #() :type simple-vector)          ; octets of each tile, or NIL
  (generation 0 :type fixnum)  ; counts the changes (wraps)
  (cached-image nil)           ; the platform image last made of it
  (cached-generation -1)
  (cached-pixels nil)          ; what BITMAP-PIXELS last gave
  (pixels-generation -1)
  (on-change nil)              ; called (without arguments) when it changes
  (empty t))                   ; nothing was drawn since it was made or cleared

(defun bitmap-size-allowed-p (width height)
  (and (<= width *max-bitmap-side*) (<= height *max-bitmap-side*)
       (<= (* width height) *max-bitmap-pixels*)))

(defun make-bitmap (width height)
  (let ((width (max 0 width)) (height (max 0 height)))
    (unless (bitmap-size-allowed-p width height)
      (setf width 0 height 0))
    (let ((tx (ceiling width +tile+)) (ty (ceiling height +tile+)))
      (%make-bitmap width height tx (make-array (* tx ty) :initial-element nil)))))

(defun resize-bitmap (bitmap width height)
  "Give BITMAP a new size: every pixel becomes transparent black."
  (let ((fresh (make-bitmap width height)))
    (setf (bitmap-width bitmap) (bitmap-width fresh)
          (bitmap-height bitmap) (bitmap-height fresh)
          (bitmap-tiles-x bitmap) (bitmap-tiles-x fresh)
          (bitmap-tiles bitmap) (bitmap-tiles fresh)
          (bitmap-empty bitmap) t)
    (bitmap-changed bitmap)
    bitmap))

(defun bitmap-changed (bitmap)
  (setf (bitmap-generation bitmap) (logand (1+ (bitmap-generation bitmap)) #xFFFFFF))
  (let ((function (bitmap-on-change bitmap)))
    (when function (funcall function)))
  bitmap)

(defun bitmap-empty-p (bitmap)
  (bitmap-empty bitmap))

(declaim (inline tile-index tile-offset))
(defun tile-index (bitmap x y)
  "The index in the tiles of BITMAP of the tile of the pixel X Y."
  (declare (fixnum x y))
  (+ (* (ash y (- +tile-shift+)) (bitmap-tiles-x bitmap)) (ash x (- +tile-shift+))))

(defun tile-offset (x y)
  "Where the pixel X Y is in the octets of its tile."
  (declare (fixnum x y))
  (* 4 (+ (* (logand y (1- +tile+)) +tile+) (logand x (1- +tile+)))))

(defun ensure-tile (bitmap index)
  (or (svref (bitmap-tiles bitmap) index)
      (setf (svref (bitmap-tiles bitmap) index) (make-octets +tile-octets+))))

(defun fill-bitmap (bitmap paint)
  "Cover a nonempty bitmap with one opaque color. Build a single tile
by doubling the initialized prefix, then copy it to the other tiles."
  (let ((tiles (bitmap-tiles bitmap))
        (first (ensure-tile bitmap 0)))
    (declare (type octets first))
    (replace first paint :end1 4)
    (loop for n = 4 then (* 2 n) while (< n +tile-octets+)
          do (replace first first :start1 n :end1 (* 2 n) :end2 n))
    (loop for i from 1 below (length tiles)
          do (replace (the octets (ensure-tile bitmap i)) first))
    (setf (bitmap-empty bitmap) nil)
    (bitmap-changed bitmap)))

(defun bitmap-tile-count (bitmap)
  "How many tiles of BITMAP have pixels (made since it was cleared)."
  (count-if-not #'null (bitmap-tiles bitmap)))

(declaim (inline div255))
(defun div255 (x)
  "X / 255, rounded (X a fixnum, 0 <= X <= 255 * 255 * 255)."
  (declare (fixnum x))
  (floor (+ x 127) 255))

(defun copy-premultiplied (bitmap out x y w h)
  "Copy the premultiplied pixels of the rectangle X Y W H of BITMAP into
OUT (W x H, already transparent black)."
  (let ((bw (bitmap-width bitmap)) (bh (bitmap-height bitmap))
        (tiles (bitmap-tiles bitmap)))
    (loop for row from (max 0 (- y)) below (min h (- bh y))
          for sy = (+ y row)
          do (let ((col (max 0 (- x))) (end (min w (- bw x))))
               (loop while (< col end)
                     do (let* ((sx (+ x col))
                               ;; the run of pixels in this tile
                               (run (min (- end col) (- +tile+ (logand sx (1- +tile+)))))
                               (tile (svref tiles (tile-index bitmap sx sy))))
                          (when tile
                            (let ((i (tile-offset sx sy)))
                              (replace out tile :start1 (* 4 (+ (* row w) col))
                                                :start2 i :end2 (+ i (* 4 run)))))
                          (incf col run)))))
    out))

(defun unpremultiply (octets)
  "OCTETS (premultiplied RGBA) made not premultiplied, in place."
  (declare (type octets octets))
  (loop for o of-type fixnum from 0 below (length octets) by 4
        do (let ((a (aref octets (+ o 3))))
             (when (and (plusp a) (< a 255))
               (dotimes (k 3)
                 (setf (aref octets (+ o k))
                       (min 255 (floor (+ (* (aref octets (+ o k)) 255) (floor a 2)) a)))))))
  octets)

(defun bitmap-rgba (bitmap &optional (x 0) (y 0) (w (bitmap-width bitmap))
                             (h (bitmap-height bitmap)))
  "The pixels of the rectangle X Y W H of BITMAP, not premultiplied (as
getImageData gives them); outside the bitmap they are transparent black."
  (unpremultiply (copy-premultiplied bitmap (make-octets (* 4 w h)) x y w h)))

(defun bitmap-pixels (bitmap)
  "All the premultiplied pixels of BITMAP as one vector (to draw it as an
image).  It is kept until BITMAP changes: it must not be changed."
  (if (and (bitmap-cached-pixels bitmap)
           (= (bitmap-pixels-generation bitmap) (bitmap-generation bitmap)))
      (bitmap-cached-pixels bitmap)
      (let ((w (bitmap-width bitmap)) (h (bitmap-height bitmap)))
        (setf (bitmap-pixels-generation bitmap) (bitmap-generation bitmap)
              (bitmap-cached-pixels bitmap)
              (copy-premultiplied bitmap (make-octets (* 4 w h)) 0 0 w h)))))

(defun put-rgba (bitmap octets w h dx dy &optional (x0 0) (y0 0) (x1 w) (y1 h))
  "Write the pixels OCTETS (W x H, not premultiplied) at DX DY: only the
part X0..X1 x Y0..Y1 of them.  No compositing: the pixels are replaced."
  (let ((bw (bitmap-width bitmap)) (bh (bitmap-height bitmap)))
    (loop for row from (max 0 y0) below (min h y1)
          for ty = (+ dy row)
          when (< -1 ty bh)
            do (loop for col from (max 0 x0) below (min w x1)
                     for tx = (+ dx col)
                     when (< -1 tx bw)
                       do (let* ((i (* 4 (+ (* row w) col)))
                                 (a (aref octets (+ i 3)))
                                 (index (tile-index bitmap tx ty))
                                 (tile (svref (bitmap-tiles bitmap) index)))
                            (when (or tile (plusp a))
                              (let ((tile (or tile (ensure-tile bitmap index)))
                                    (o (tile-offset tx ty)))
                                (dotimes (k 3)
                                  (setf (aref tile (+ o k))
                                        (div255 (* (aref octets (+ i k)) a))))
                                (setf (aref tile (+ o 3)) a))))))
    (setf (bitmap-empty bitmap) nil)
    (bitmap-changed bitmap)))

(defun image-premultiplied (octets)
  "The RGBA pixels OCTETS (not premultiplied) premultiplied, as a new vector."
  (let ((out (make-octets (length octets))))
    (loop for i from 0 below (length octets) by 4
          do (let ((a (aref octets (+ i 3))))
               (if (= a 255)
                   (replace out octets :start1 i :start2 i :end2 (+ i 4))
                   (progn
                     (dotimes (k 3)
                       (setf (aref out (+ i k)) (div255 (* (aref octets (+ i k)) a))))
                     (setf (aref out (+ i 3)) a)))))
    out))

(defun color-paint (color alpha-factor)
  "A premultiplied #(r g b a) of COLOR."
  (let ((a (floor (+ 1/2 (* 255 (max 0 (min 1 (* alpha-factor (clairn/css/values::color-a color)))))))))
    (vector (div255 (* (clairn/css/values::color-r color) a)) (div255 (* (clairn/css/values::color-g color) a))
            (div255 (* (clairn/css/values::color-b color) a)) a)))

(defun display-factor (bitmap)
  "By how much the image that shows BITMAP is smaller than it (1: not)."
  (let ((w (bitmap-width bitmap)) (h (bitmap-height bitmap)))
    (loop for k from 1
          when (<= (* (ceiling w k) (ceiling h k)) *display-pixels*)
            return k)))

(defun bitmap-display-rgba (bitmap k)
  "The pixels of BITMAP made K times smaller (each the mean of K x K),
not premultiplied: octets, width and height."
  (let* ((bw (bitmap-width bitmap)) (bh (bitmap-height bitmap))
         (w (ceiling bw k)) (h (ceiling bh k))
         (out (make-octets (* 4 w h)))
         (row-pixels (make-octets (* 4 bw)))
         (sums (make-array (* 4 w) :initial-element 0)))
    (dotimes (y h)
      (fill sums 0)
      (let ((rows (- (min bh (* (1+ y) k)) (* y k))))
        (dotimes (r rows)
          (fill row-pixels 0)
          (copy-premultiplied bitmap row-pixels 0 (+ (* y k) r) bw 1)
          (dotimes (sx bw)
            (let ((o (* 4 (floor sx k))) (i (* 4 sx)))
              (dotimes (c 4)
                (incf (svref sums (+ o c)) (aref row-pixels (+ i c)))))))
        (dotimes (x w)
          (let ((n (* rows (- (min bw (* (1+ x) k)) (* x k)))))
            (dotimes (c 4)
              (setf (aref out (+ (* 4 (+ (* y w) x)) c))
                    (min 255 (round (svref sums (+ (* 4 x) c)) n))))))))
    (values (unpremultiply out) w h)))

(defun bitmap-image (bitmap)
  "A platform image of BITMAP (made again only when it changed), or NIL
when nothing was drawn on it.  A bitmap larger than *DISPLAY-PIXELS* is
shown through a smaller image."
  (cond ((or (bitmap-empty bitmap) (zerop (bitmap-width bitmap)) (zerop (bitmap-height bitmap)))
         nil)
        ((and (bitmap-cached-image bitmap)
              (= (bitmap-cached-generation bitmap) (bitmap-generation bitmap)))
         (bitmap-cached-image bitmap))
        (t
         (setf (bitmap-cached-generation bitmap) (bitmap-generation bitmap)
               (bitmap-cached-image bitmap)
               (handler-case
                   (let ((k (display-factor bitmap)))
                     (if (= k 1)
                         (clairn/platform:make-image-from-rgba
                          (bitmap-width bitmap) (bitmap-height bitmap) (bitmap-rgba bitmap))
                         (multiple-value-bind (rgba w h) (bitmap-display-rgba bitmap k)
                           (clairn/platform:make-image-from-rgba w h rgba))))
                 (error () nil))))))

;;; ---- coverage masks

(defstruct (mask (:constructor make-mask (x y width height data)))
  (x 0 :type fixnum) (y 0 :type fixnum)
  (width 0 :type fixnum) (height 0 :type fixnum)
  ;; Optional [start,end) pixel ranges for sparse scan lines.
  (ranges nil :type (or null (simple-array fixnum (*))))
  (data (make-octets 0) :type octets))     ; coverage 0..255, WIDTH x HEIGHT

;;; ---- the rasterizer
;;;
;;; Each row of pixels is sampled on +SUBSAMPLES+ horizontal lines; on each
;;; line the spans inside the polygons (by the fill rule) are found from
;;; the crossings of the edges, and each pixel gets the part of it that
;;; the spans cover, exactly in x.

(defconstant +subsamples+ 5)
(defconstant +unit+ (* 16 51))           ; 16 times the coverage a line gives a full pixel

(defun polygons-bounds (polygons)
  "MIN-X MIN-Y MAX-X MAX-Y of the points of POLYGONS, or NIL."
  (let ((min-x nil) (min-y nil) (max-x nil) (max-y nil))
    (dolist (polygon polygons)
      (loop for i from 0 below (1- (length polygon)) by 2
            do (let ((x (aref polygon i)) (y (aref polygon (1+ i))))
                 (when (or (null min-x) (< x min-x)) (setf min-x x))
                 (when (or (null max-x) (> x max-x)) (setf max-x x))
                 (when (or (null min-y) (< y min-y)) (setf min-y y))
                 (when (or (null max-y) (> y max-y)) (setf max-y y)))))
    (and min-x (values min-x min-y max-x max-y))))

(defun finite-polygons (polygons)
  "POLYGONS without those that have a point that is not a finite number."
  (remove-if-not (lambda (polygon)
                   (every (lambda (v) (and (realp v) (< -1d9 v 1d9))) polygon))
                 polygons))

(defun prepare-polygons (polygons)
  "Validate device points, measure bounds and count non-horizontal edges
in one pass. Keep the general arithmetic for other coordinate types."
  (declare (optimize (speed 3)))
  (let ((left 1d9) (top 1d9) (right -1d9) (bottom -1d9) (count 0))
    (declare (double-float left top right bottom))
    (flet ((general ()
             (let ((valid (finite-polygons polygons)))
               (multiple-value-bind (x y u v) (polygons-bounds valid)
                 (values valid x y u v nil)))))
      (dolist (p polygons)
        (unless (and (simple-vector-p p) (evenp (length p)) (plusp (length p)))
          (return-from prepare-polygons (general)))
        (let ((previous (svref p (1- (length p)))))
          (unless (typep previous 'double-float)
            (return-from prepare-polygons (general)))
          (loop for i from 0 below (length p) by 2
                for x = (svref p i) for y = (svref p (1+ i))
                do (unless (and (typep x 'double-float) (typep y 'double-float)
                                (< -1d9 x 1d9) (< -1d9 y 1d9))
                     (return-from prepare-polygons (general)))
                   (setf left (min left x) top (min top y)
                         right (max right x) bottom (max bottom y))
                   (unless (= previous y) (incf count))
                   (setf previous y))))
      (values polygons (and polygons left) top right bottom count))))

(defstruct (edge (:constructor make-edge (top bottom x slope direction)))
  (top 0d0 :type double-float)
  (bottom 0d0 :type double-float)
  (x 0d0 :type double-float)
  (slope 0d0 :type double-float)
  (direction 1 :type fixnum))

(declaim (inline rising-edge))
(defun rising-edge (x0 y0 x1 y1 direction)
  ;; Preserve exact arithmetic until the final conversion for rational
  ;; coordinates. Device coordinates are usually already doubles.
  (let ((slope (if (and (typep x0 'double-float) (typep y0 'double-float)
                        (typep x1 'double-float) (typep y1 'double-float))
                   (/ (- x1 x0) (- y1 y0))
                   (coerce (/ (- x1 x0) (- y1 y0)) 'double-float))))
    (make-edge (coerce y0 'double-float) (coerce y1 'double-float)
               (coerce x0 'double-float) slope direction)))

(defun sort-edges (edges)
  "Heap sort by top, comparing unboxed coordinates in the inner loop."
  (declare (simple-vector edges) (optimize (speed 3)))
  (flet ((sink (i end)
           (declare (fixnum i end))
           (let* ((edge (svref edges i)) (top (edge-top edge)))
             ;; Check for a leaf before doubling the index.
             (loop with limit = (floor end 2)
                   while (< i limit) do
                   (let ((child (1+ (* i 2))))
                     ;; Choose the left child on ties and leave equal parents
                     ;; in place. The crossing order can affect rounding.
                     (when (and (< (1+ child) end)
                                (< (edge-top (svref edges child))
                                   (edge-top (svref edges (1+ child)))))
                       (incf child))
                     (unless (< top (edge-top (svref edges child))) (return))
                     (setf (svref edges i) (svref edges child) i child)))
             (setf (svref edges i) edge))))
    (let ((n (length edges)))
      (loop for i downfrom (1- (floor n 2)) to 0 do (sink i n))
      (loop for end downfrom (1- n) above 0 do
        (rotatef (svref edges 0) (svref edges end))
        (sink 0 end))))
  edges)

(defun polygon-edges (polygons count)
  "The non-horizontal edges of the closed POLYGONS, sorted by top."
  (declare (optimize (speed 3)))
  ;; Fill backwards to preserve the order at tied vertices.
  (let ((edges (and count (make-array count))) (remaining count) (others nil))
    (flet ((add (edge)
             (if edges
                 (setf (svref edges (decf remaining)) edge)
                 (push edge others))))
      (declare (inline add))
      ;; A count from PREPARE-POLYGONS also guarantees simple vectors of
      ;; doubles. Keep exact arithmetic for the other coordinate types.
      (macrolet ((walk (access coordinate)
                   `(dolist (polygon polygons)
                      (let ((end (* 2 (floor (length polygon) 2))))
                        (declare (fixnum end))
                        (when (>= end 4)
                          (let ((x0 (,access polygon 0)) (y0 (,access polygon 1)))
                            (declare (type ,coordinate x0 y0))
                            (loop for i of-type fixnum from 2 to end by 2
                                  for j = (if (= i end) 0 i)
                                  for x1 of-type ,coordinate = (,access polygon j)
                                  for y1 of-type ,coordinate = (,access polygon (1+ j))
                                  do (cond ((< y0 y1) (add (rising-edge x0 y0 x1 y1 1)))
                                           ((> y0 y1) (add (rising-edge x1 y1 x0 y0 -1))))
                                     (setf x0 x1 y0 y1))))))))
        (if count (walk svref double-float) (walk aref t))))
    (sort-edges (or edges (coerce others 'simple-vector)))))

(defun polygon-mask (polygons rule width height)
  "The coverage of POLYGONS (vectors x0 y0 x1 y1 ..., in pixels, each
closed) by the fill RULE (:nonzero or :evenodd) on a WIDTH x HEIGHT
bitmap: a MASK, or NIL when nothing is covered."
  (declare (optimize (speed 3)))
  (multiple-value-bind (polygons min-x min-y max-x max-y edge-count)
      (prepare-polygons polygons)
    (when min-x
      (let* ((x0 (max 0 (floor min-x))) (y0 (max 0 (floor min-y)))
             (x1 (min width (ceiling max-x))) (y1 (min height (ceiling max-y)))
             (w (- x1 x0)) (h (- y1 y0)))
        (when (or (<= w 0) (<= h 0)) (return-from polygon-mask nil))
        (let* ((edges (polygon-edges polygons edge-count))
               (count (length edges))
               (next 0) (repeat-end 0) (change-y 0d0)
               (active 0)
               ;; the crossings of a line, in order of x, and their directions
               (xs (make-array (min count 16) :element-type 'double-float :initial-element 0d0))
               (dirs (make-array (min count 16) :element-type 'fixnum :initial-element 0))
               (nxs 0)
               ;; Coverage changes at each pixel boundary. The sentinel
               ;; after the final touched pixel cancels the last change.
               (delta (make-array (+ w 2) :element-type 'fixnum :initial-element 0))
               (data (make-octets (* w h)))
               ;; Long diagonal lines cover only a few pixels per row.
               (ranges (and (>= w 16) (>= (* w h) 256)
                            (make-array (* h 2) :element-type 'fixnum)))
               (left (coerce x0 'double-float))
               (right (coerce x1 'double-float))
               (evenodd (eq rule :evenodd))
               ;; the part of DELTA that the spans of the row touched
               (lo (+ w 2)) (hi -1)
               (any nil))
          (declare (simple-vector edges) (fixnum count next repeat-end active nxs w h lo hi)
                   (type (simple-array double-float (*)) xs)
                   (type (simple-array fixnum (*)) dirs delta)
                   (type octets data) (double-float left right change-y))
          (flet ((crossing (edge sy)
                   (declare (double-float sy))
                   (+ (edge-x edge) (* (- sy (edge-top edge)) (edge-slope edge))))
                 (add-span (xa xb)
                   (declare (double-float xa xb))
                   ;; (within 0 .. w: the bounds of the mask)
                   (let ((a (- (max left xa) left)) (b (- (min right xb) left)))
                     (declare (double-float a b))
                     (when (< a b)
                       (let ((ia (floor a)) (ib (floor b)))
                         (declare (fixnum ia ib))
                         (setf lo (min lo ia) hi (max hi ib))
                         (if (= ia ib)
                             (let ((v (round (* (- b a) +unit+))))
                               (incf (aref delta ia) v)
                               (decf (aref delta (1+ ia)) v))
                             (let ((first (round (* (- (1+ ia) a) +unit+)))
                                   (last (round (* (- b ib) +unit+))))
                               ;; Ramp up to full coverage, then back down.
                               ;; Adjacent endpoints share the middle entry.
                               (incf (aref delta ia) first)
                               (incf (aref delta (1+ ia)) (- +unit+ first))
                               (decf (aref delta ib) (- +unit+ last))
                               (decf (aref delta (1+ ib)) last))))))))
            (declare (inline crossing add-span))
            (loop for py of-type fixnum from y0 below y1
                  if (< py repeat-end)
                    do (let ((base (* (- py y0) w)))
                         (replace data data :start1 base :end1 (+ base w) :start2 (- base w))
                         (when ranges
                           (let ((i (* 2 (- py y0))))
                             (setf (aref ranges i) (aref ranges (- i 2))
                                   (aref ranges (1+ i)) (aref ranges (1- i))))))
                  else do (dotimes (k +subsamples+)
                       (let ((sy (+ py (/ (+ k 0.5d0) +subsamples+))))
                         (declare (double-float sy))
                         ;; Keep active edges in the consumed prefix of EDGES.
                         ;; No list or predicate closure per sample line.
                         ;; Between endpoints the same edges remain active.
                         (when (>= sy change-y)
                           (loop while (and (< next count)
                                            (<= (edge-top (svref edges next)) sy))
                                 do (setf (svref edges active) (svref edges next))
                                    (incf active)
                                    (incf next))
                           (setf change-y (if (< next count)
                                              (edge-top (svref edges next))
                                              (coerce y1 'double-float)))
                           (let ((keep 0))
                             (dotimes (i active)
                               (let ((edge (svref edges i)))
                                 (when (> (edge-bottom edge) sy)
                                   (setf change-y (min change-y (edge-bottom edge))
                                         (svref edges keep) edge)
                                   (incf keep))))
                             (setf active keep)))
                         ;; A band bounded by vertical edges has identical rows.
                         ;; Stop before the first row where any edge starts or ends.
                         (when (zerop k)
                           (setf repeat-end
                                 (if (loop for i below active
                                           always (zerop (edge-slope (svref edges i))))
                                     (min y1 (floor change-y))
                                     py)))
                         ;; Two crossings delimit a single span. Avoid building
                         ;; and sorting a crossing array for this common case.
                         (when (= active 2)
                           (let ((a (svref edges 0)) (b (svref edges 1)))
                             (when (or evenodd (/= (edge-direction a) (edge-direction b)))
                               (let ((xa (crossing a sy)) (xb (crossing b sy)))
                                 (if (< xa xb) (add-span xa xb) (add-span xb xa)))))
                           (go next-sample))
                         (setf nxs 0)
                         ;; Newest first, as ties at a shared vertex can split
                         ;; a span and affect the rounding of its coverage.
                         (loop for j downfrom (1- active) to 0 do
                           (let* ((e (svref edges j))
                                  (x (crossing e sy))
                                  (dir (edge-direction e)))
                             (declare (double-float x) (fixnum dir))
                             (when (= nxs (length xs))
                               (setf xs (replace (make-array (* 2 nxs) :element-type 'double-float
                                                                       :initial-element 0d0)
                                                 xs)
                                     dirs (replace (make-array (* 2 nxs) :element-type 'fixnum
                                                                         :initial-element 0)
                                                   dirs)))
                             ;; insertion in order of x
                             (let ((i nxs))
                               (declare (fixnum i))
                               (loop while (and (plusp i) (> (aref xs (1- i)) x))
                                     do (setf (aref xs i) (aref xs (1- i))
                                              (aref dirs i) (aref dirs (1- i)))
                                        (decf i))
                               (setf (aref xs i) x (aref dirs i) dir))
                             (incf nxs)))
                         (let ((winding 0) (start 0d0))
                           (declare (fixnum winding) (double-float start))
                           (dotimes (i nxs)
                             (let ((was (if evenodd (oddp winding) (/= winding 0))))
                               (incf winding (aref dirs i))
                               (let ((now (if evenodd (oddp winding) (/= winding 0))))
                                 (cond ((and now (not was)) (setf start (aref xs i)))
                                       ((and was (not now)) (add-span start (aref xs i)))))))))
                       next-sample)
                     ;; the row (only the part the spans touched: elsewhere
                     ;; DELTA is 0)
                     (let ((running 0) (base (* (- py y0) w)))
                       (declare (fixnum running) (type index base))
                       (when ranges
                         (let ((i (* 2 (- py y0))))
                           (setf (aref ranges i) lo (aref ranges (1+ i)) (min w (1+ hi)))))
                       (loop for i of-type fixnum from lo to hi
                             do (when (< i w)
                                  (incf running (aref delta i))
                                  (let ((c (ash (+ running 8) -4)))
                                    (declare (fixnum c))
                                    (when (plusp c)
                                      (setf any t)
                                      (setf (aref data (+ base i)) (min 255 c)))))
                                (setf (aref delta i) 0))
                       (setf (aref delta (1+ hi)) 0)
                       (setf lo (+ w 2) hi -1))))
          (when any
            (let ((mask (make-mask x0 y0 w h data)))
              (setf (mask-ranges mask) ranges)
              mask)))))))

(defun point-in-polygons-p (polygons rule x y)
  "True when the point X Y is inside POLYGONS by the fill RULE."
  (let ((winding 0))
    (dolist (polygon polygons)
      (let ((n (floor (length polygon) 2)))
        (dotimes (i n)
          (let* ((j (mod (1+ i) n))
                 (x0 (aref polygon (* 2 i))) (y0 (aref polygon (1+ (* 2 i))))
                 (x1 (aref polygon (* 2 j))) (y1 (aref polygon (1+ (* 2 j)))))
            (when (or (and (<= y0 y) (< y y1)) (and (<= y1 y) (< y y0)))
              (let ((cx (+ x0 (* (- y y0) (/ (- x1 x0) (- y1 y0))))))
                (when (> cx x)
                  (incf winding (if (< y0 y1) 1 -1)))))))))
    (if (eq rule :evenodd) (oddp winding) (/= winding 0))))


;;; ---- clips: masks (nothing passes outside them)

(declaim (inline mask-coverage))
(defun mask-coverage (mask x y)
  "The coverage of MASK at the pixel X Y (0 outside it)."
  (declare (fixnum x y))
  (let ((mx (- x (mask-x mask))) (my (- y (mask-y mask))))
    (if (and (< -1 mx (mask-width mask)) (< -1 my (mask-height mask)))
        (aref (mask-data mask) (+ (* my (mask-width mask)) mx))
        0)))

(defun empty-mask () (make-mask 0 0 0 0 (make-octets 0)))

(defun intersect-clip (clip mask)
  "The clip that both CLIP (a mask, or NIL: everything passes) and MASK (or
NIL: nothing) let through."
  (cond ((null mask) (empty-mask))
        ((null clip) mask)
        (t
         (let ((x0 (max (mask-x clip) (mask-x mask))) (y0 (max (mask-y clip) (mask-y mask)))
                (x1 (min (+ (mask-x clip) (mask-width clip)) (+ (mask-x mask) (mask-width mask))))
                (y1 (min (+ (mask-y clip) (mask-height clip))
                         (+ (mask-y mask) (mask-height mask)))))
           (if (or (<= x1 x0) (<= y1 y0))
               (empty-mask)
               (let* ((w (- x1 x0)) (h (- y1 y0)) (data (make-octets (* w h))))
                 (dotimes (row h)
                   (dotimes (col w)
                     (let ((px (+ x0 col)) (py (+ y0 row)))
                       (setf (aref data (+ (* row w) col))
                             (div255 (* (mask-coverage clip px py)
                                        (mask-coverage mask px py)))))))
                 (make-mask x0 y0 w h data)))))))

;;; ---- blur (shadows)

(defun box-blur-pass (data w h radius horizontal)
  (let ((out (make-octets (length data)))
        (size (1+ (* 2 radius))))
    (if horizontal
        (dotimes (row h)
          (let ((base (* row w)) (sum 0))
            (loop for i from (- radius) to radius
                  do (when (< -1 i w) (incf sum (aref data (+ base i)))))
            (dotimes (x w)
              (setf (aref out (+ base x)) (min 255 (round sum size)))
              (let ((leaving (- x radius)) (entering (+ x radius 1)))
                (when (< -1 leaving w) (decf sum (aref data (+ base leaving))))
                (when (< -1 entering w) (incf sum (aref data (+ base entering))))))))
        (dotimes (col w)
          (let ((sum 0))
            (loop for i from (- radius) to radius
                  do (when (< -1 i h) (incf sum (aref data (+ col (* i w))))))
            (dotimes (y h)
              (setf (aref out (+ col (* y w))) (min 255 (round sum size)))
              (let ((leaving (- y radius)) (entering (+ y radius 1)))
                (when (< -1 leaving h) (decf sum (aref data (+ col (* leaving w)))))
                (when (< -1 entering h) (incf sum (aref data (+ col (* entering w))))))))))
    out))

(defun blur-mask (mask sigma)
  "MASK blurred (a Gaussian of SIGMA, as three box blurs), grown to hold it."
  (let* ((d (max 1 (floor (+ (* sigma 3 (sqrt (* 2 pi)) 1/4) 0.5d0))))
         (radius (floor d 2))
         (grow (* 3 (1+ radius)))
         (w (+ (mask-width mask) (* 2 grow))) (h (+ (mask-height mask) (* 2 grow)))
         (data (make-octets (* w h))))
    (dotimes (row (mask-height mask))
      (replace data (mask-data mask) :start1 (+ (* (+ row grow) w) grow)
                                     :start2 (* row (mask-width mask))
                                     :end2 (* (1+ row) (mask-width mask))))
    (dotimes (i 3)
      (setf data (box-blur-pass data w h radius t))
      (setf data (box-blur-pass data w h radius nil)))
    (make-mask (- (mask-x mask) grow) (- (mask-y mask) grow) w h data)))

;;; ---- compositing

(defparameter *unbounded-operations* '(:copy :source-in :source-out :destination-in
                                        :destination-atop)
  "The operations that change the pixels outside what is drawn.")

(defparameter *blend-operations*
  '(:multiply :screen :overlay :darken :lighten :color-dodge :color-burn :hard-light
    :soft-light :difference :exclusion :hue :saturation :color :luminosity)
  "The blend modes (Compositing and Blending): drawn as source-over, with the
color mixed with the one under it.")

(declaim (inline porter-duff))
(defun porter-duff (op sa da)
  "The factors Fa Fb (0..255) of the operation OP for the alphas SA DA."
  (declare (fixnum sa da))
  (case op
    (:source-over (values 255 (- 255 sa)))
    (:destination-over (values (- 255 da) 255))
    (:source-in (values da 0))
    (:source-out (values (- 255 da) 0))
    (:source-atop (values da (- 255 sa)))
    (:destination-in (values 0 sa))
    (:destination-out (values 0 (- 255 sa)))
    (:destination-atop (values (- 255 da) sa))
    (:xor (values (- 255 da) (- 255 sa)))
    (:copy (values 255 0))
    (:lighter (values 255 255))
    (t (values 255 (- 255 sa)))))

;;; the blend functions, of colors 0..1 (not premultiplied): CB the
;;; backdrop, CS the source

(defun blend-channel (op cb cs)
  (flet ((multiply (b s) (* b s))
         (screen (b s) (- (+ b s) (* b s))))
    (flet ((hard-light (b s)
             (if (<= s 0.5d0) (multiply b (* 2 s)) (screen b (- (* 2 s) 1)))))
      (case op
        (:multiply (multiply cb cs))
        (:screen (screen cb cs))
        (:overlay (hard-light cs cb))
        (:darken (min cb cs))
        (:lighten (max cb cs))
        (:color-dodge (cond ((<= cb 0) 0d0)
                            ((>= cs 1) 1d0)
                            (t (min 1d0 (/ cb (- 1 cs))))))
        (:color-burn (cond ((>= cb 1) 1d0)
                           ((<= cs 0) 0d0)
                           (t (- 1 (min 1d0 (/ (- 1 cb) cs))))))
        (:hard-light (hard-light cb cs))
        (:soft-light (if (<= cs 0.5d0)
                         (- cb (* (- 1 (* 2 cs)) cb (- 1 cb)))
                         (+ cb (* (- (* 2 cs) 1)
                                  (- (if (<= cb 0.25d0)
                                         (* (+ (* (- (* 16 cb) 12) cb) 4) cb)
                                         (sqrt cb))
                                     cb)))))
        (:difference (abs (- cb cs)))
        (:exclusion (- (+ cb cs) (* 2 cb cs)))
        (t cs)))))

(defun luminosity (r g b) (+ (* 0.3d0 r) (* 0.59d0 g) (* 0.11d0 b)))

(defun clip-color (r g b)
  (let ((l (luminosity r g b)) (n (min r g b)) (x (max r g b)))
    (flet ((fix (c)
             (when (< n 0) (setf c (+ l (/ (* (- c l) l) (- l n)))))
             (when (> x 1) (setf c (+ l (/ (* (- c l) (- 1 l)) (- x l)))))
             c))
      (values (fix r) (fix g) (fix b)))))

(defun set-luminosity (r g b l)
  (let ((d (- l (luminosity r g b))))
    (clip-color (+ r d) (+ g d) (+ b d))))

(defun saturation (r g b) (- (max r g b) (min r g b)))

(defun set-saturation (r g b s)
  (let ((x (max r g b)) (n (min r g b)))
    (if (> x n)
        (flet ((f (c) (/ (* (- c n) s) (- x n))))
          (values (f r) (f g) (f b)))
        (values 0d0 0d0 0d0))))

(defun blend-color (op br bg bb sr sg sb)
  "The color of the blend mode OP for the backdrop BR BG BB and the source
SR SG SB (0..1)."
  (case op
    (:hue (multiple-value-bind (r g b) (set-saturation sr sg sb (saturation br bg bb))
            (set-luminosity r g b (luminosity br bg bb))))
    (:saturation (multiple-value-bind (r g b) (set-saturation br bg bb (saturation sr sg sb))
                   (set-luminosity r g b (luminosity br bg bb))))
    (:color (set-luminosity sr sg sb (luminosity br bg bb)))
    (:luminosity (set-luminosity br bg bb (luminosity sr sg sb)))
    (t (values (blend-channel op br sr) (blend-channel op bg sg) (blend-channel op bb sb)))))

(defun blend-mode-pixel (op sr sg sb sa dr dg db da)
  "The premultiplied pixel (0..255) that the source SR SG SB SA over the
backdrop DR DG DB DA gives with the blend mode OP."
  (if (or (zerop sa) (zerop da))
      ;; nothing to mix with: source-over
      (let ((fb (- 255 sa)))
        (values (+ sr (div255 (* dr fb))) (+ sg (div255 (* dg fb)))
                (+ sb (div255 (* db fb))) (+ sa (div255 (* da fb)))))
      (let ((as (/ sa 255d0)) (ab (/ da 255d0)))
        (multiple-value-bind (r g b)
            (blend-color op (/ dr (* 1d0 da)) (/ dg (* 1d0 da)) (/ db (* 1d0 da))
                         (/ sr (* 1d0 sa)) (/ sg (* 1d0 sa)) (/ sb (* 1d0 sa)))
          (flet ((channel (s d mixed)
                   (max 0 (min 255 (round (+ (* s (- 1 ab)) (* d (- 1 as))
                                             (* 255 as ab (max 0d0 (min 1d0 mixed)))))))))
            (values (channel sr dr r) (channel sg dg g) (channel sb db b)
                    (min 255 (+ sa (div255 (* da (- 255 sa)))))))))))

(declaim (inline div255-product))
(defun div255-product (x)
  "Round X / 255 for the product of two bytes. Multiplying by 257
gives the same result as DIV255 over 0..65025 without division."
  (declare (type (integer 0 65025) x))
  (ash (* (+ x 128) 257) -16))

(defun solid-row (r g b)
  "One opaque tile row to copy into full-coverage spans."
  (let ((row (make-octets (* 4 +tile+))))
    (declare (type octets row))
    (setf (aref row 0) r (aref row 1) g (aref row 2) b (aref row 3) 255)
    (loop for n = 4 then (* 2 n) while (< n (length row))
          do (replace row row :start1 n :end1 (* 2 n) :end2 n))
    row))

(defun composite-solid-over (bitmap mask clip alpha sr0 sg0 sb0 sa0)
  "COMPOSITE of the color SR0 SG0 SB0 SA0 (premultiplied) with source-over,
where MASK covers (the most common case): the pixels of a row of a tile one
after the other.  The same pixels as COMPOSITE's general way (a pixel left
transparent black gets no tile, one not covered is not changed)."
  (declare (optimize (speed 3)) (type (integer 0 255) alpha sr0 sg0 sb0 sa0))
  (let ((opaque (and (null clip) (= alpha 255) (= sa0 255)))
        ;; Scale the paint once for all fully covered pixels.
        (red (div255-product (* sr0 alpha)))
        (green (div255-product (* sg0 alpha)))
        (blue (div255-product (* sb0 alpha)))
        (opacity (div255-product (* sa0 alpha)))
        (source nil)
        (tiles (bitmap-tiles bitmap))
        (bw (bitmap-width bitmap)) (bh (bitmap-height bitmap))
        (mx (mask-x mask)) (my (mask-y mask))
        (ranges (mask-ranges mask))
        (mw (mask-width mask)) (mdata (mask-data mask)))
    (declare (type (or null octets) source) (simple-vector tiles) (fixnum bw bh mx my mw) (type octets mdata))
    ;; (not a mask wholly outside, such as a shadow far away: its offsets
    ;; may be so far that their negations are no fixnum)
    (unless (or (>= mx bw) (<= (+ mx mw) 0) (>= my bh) (<= (+ my (mask-height mask)) 0))
      (loop for row of-type fixnum from (max 0 (- my)) below (min (mask-height mask) (- bh my))
            do (let ((py (+ my row))
                     (col (max 0 (- mx)))
                     (end (min mw (- bw mx)))
                     (mbase (* row mw)))
                 (declare (fixnum py col end) (type index mbase))
                 (when ranges
                   (setf col (max col (aref ranges (* 2 row)))
                         end (min end (aref ranges (1+ (* 2 row))))))
                 (loop while (< col end)
                       do (let* ((px (+ mx col))
                                 ;; the pixels of this row in this tile
                                 (run-end (min end (+ col (- +tile+ (logand px (1- +tile+))))))
                                 (index (tile-index bitmap px py))
                                 (tile (svref tiles index))
                                 (o (tile-offset px py)))
                            (declare (fixnum px run-end index o) (type (or null octets) tile))
                            ;; Interior spans may start or end at a fractional
                            ;; edge inside this tile. Skip transparent runs and
                            ;; copy opaque runs even on these mixed rows.
                            (loop while (< col run-end) do
                              (let ((coverage (aref mdata (+ mbase col))))
                                (declare (type (integer 0 255) coverage))
                                (cond
                                  ((and (or (zerop coverage) (and opaque (= coverage 255)))
                                        (>= (- run-end col) 8)
                                        (= coverage (aref mdata (+ mbase col 1))))
                                   (let ((start col))
                                     (incf col 2)
                                     (loop while (and (< col run-end)
                                                      (= coverage (aref mdata (+ mbase col))))
                                           do (incf col))
                                     (let ((next (+ o (* 4 (- col start)))))
                                       (when (plusp coverage)
                                         (unless source (setf source (solid-row sr0 sg0 sb0)))
                                         (unless tile (setf tile (ensure-tile bitmap index)))
                                         (replace tile source :start1 o :end1 next))
                                       (setf o next))))
                                  (t
                                    (when (and clip (plusp coverage))
                                      (setf coverage (div255-product
                                                      (* coverage (mask-coverage clip (+ mx col) py)))))
                                    (let ((m (if (= alpha 255) coverage (div255-product (* coverage alpha)))))
                                      (declare (type (integer 0 255) m))
                                      (when (plusp m)
                                        (let* ((full (= coverage 255))
                                               (sr (if full red (div255-product (* sr0 m))))
                                               (sg (if full green (div255-product (* sg0 m))))
                                               (sb (if full blue (div255-product (* sb0 m))))
                                               (sa (cond (full opacity) ((= sa0 255) m) (t (div255-product (* sa0 m))))))
                                          (declare (type (integer 0 255) sr sg sb sa))
                                          (cond
                                            ((= sa 255)
                                             ;; Fully covered opaque pixels replace the destination.
                                             (unless tile (setf tile (ensure-tile bitmap index)))
                                             (setf (aref tile o) sr (aref tile (+ o 1)) sg
                                                   (aref tile (+ o 2)) sb (aref tile (+ o 3)) 255))
                                            (tile
                                             (let ((fb (- 255 sa)) (da (aref tile (+ o 3))))
                                               (flet ((mix (limit)
                                                        (declare (type (integer 0 255) limit))
                                                        (flet ((channel (s d)
                                                                 (declare (type (integer 0 255) s d))
                                                                 (min limit (+ s (div255-product (* d fb))))))
                                                          (declare (inline channel))
                                                          (setf (aref tile o) (channel sr (aref tile o))
                                                                (aref tile (+ o 1)) (channel sg (aref tile (+ o 1)))
                                                                (aref tile (+ o 2)) (channel sb (aref tile (+ o 2)))))))
                                                 (declare (inline mix))
                                                 ;; An opaque destination stays opaque.
                                                 (if (= da 255)
                                                     (mix 255)
                                                     (let ((ra (+ sa (div255-product (* da fb)))))
                                                       (mix ra)
                                                       (setf (aref tile (+ o 3)) ra))))))
                                            ((plusp sa)
                                             (setf tile (ensure-tile bitmap index))
                                             (setf (aref tile o) (min sr sa) (aref tile (+ o 1)) (min sg sa)
                                                   (aref tile (+ o 2)) (min sb sa) (aref tile (+ o 3)) sa))))))
                                    (incf col)
                                    (incf o 4))))))))))
    (setf (bitmap-empty bitmap) nil)
    (bitmap-changed bitmap)))

(defun composite (bitmap mask paint op alpha clip)
  "Draw PAINT where MASK covers BITMAP, through CLIP (a mask, or NIL), with
the opacity ALPHA (0..255) and the operation OP.  PAINT: a vector #(r g b
a) (premultiplied) or a function of a pixel's x y giving r g b a
(premultiplied)."
  (let* ((tiles (bitmap-tiles bitmap))
         (bw (bitmap-width bitmap)) (bh (bitmap-height bitmap))
         (unbounded (member op *unbounded-operations*))
         (blend (member op *blend-operations*))
         (solid (and (vectorp paint) paint))
         (sr0 (if solid (svref solid 0) 0)) (sg0 (if solid (svref solid 1) 0))
         (sb0 (if solid (svref solid 2) 0)) (sa0 (if solid (svref solid 3) 0)))
    (declare (simple-vector tiles) (fixnum bw bh) (type (integer 0 255) alpha sr0 sg0 sb0 sa0))
    (when (or (zerop bw) (zerop bh) (and (null mask) (not unbounded)))
      (return-from composite nil))
    (when (and solid (eq op :source-over))
      (return-from composite (composite-solid-over bitmap mask clip alpha sr0 sg0 sb0 sa0)))
    (flet ((pixel (px py coverage clip-coverage)
             (declare (fixnum px py) (type (integer 0 255) coverage clip-coverage))
             (let* ((index (tile-index bitmap px py))
                    (tile (svref tiles index))
                    (o (tile-offset px py))
                    (m (div255 (* coverage alpha))))
               (declare (type (or null octets) tile) (fixnum index o) (type (integer 0 255) m))
               (multiple-value-bind (sr sg sb sa)
                   (cond ((zerop m) (values 0 0 0 0))
                         (solid (values sr0 sg0 sb0 sa0))
                         (t (funcall paint px py)))
                 (declare (type (integer 0 255) sr sg sb sa))
                 (unless (= m 255)
                   (setf sr (div255 (* sr m)) sg (div255 (* sg m))
                         sb (div255 (* sb m)) sa (div255 (* sa m))))
                 (let ((dr (if tile (aref tile o) 0)) (dg (if tile (aref tile (+ o 1)) 0))
                       (db (if tile (aref tile (+ o 2)) 0)) (da (if tile (aref tile (+ o 3)) 0)))
                   (declare (type (integer 0 255) dr dg db da))
                   (multiple-value-bind (rr rg rb ra)
                       (if blend
                           (blend-mode-pixel op sr sg sb sa dr dg db da)
                           (multiple-value-bind (fa fb) (porter-duff op sa da)
                             (declare (type (integer 0 255) fa fb))
                             (values (min 255 (div255 (+ (* sr fa) (* dr fb))))
                                     (min 255 (div255 (+ (* sg fa) (* dg fb))))
                                     (min 255 (div255 (+ (* sb fa) (* db fb))))
                                     (min 255 (div255 (+ (* sa fa) (* da fb)))))))
                     (declare (type (integer 0 255) rr rg rb ra))
                     (unless (= clip-coverage 255)
                       (flet ((lerp (from to)
                                (+ from (round (* (- to from) clip-coverage) 255))))
                         (setf rr (lerp dr rr) rg (lerp dg rg) rb (lerp db rb) ra (lerp da ra))))
                     ;; (a pixel that stays transparent needs no tile)
                     (when (or tile (plusp ra))
                       (let ((tile (or tile (ensure-tile bitmap index))))
                         ;; (a premultiplied color has no channel above its alpha)
                         (setf (aref tile o) (min rr ra) (aref tile (+ o 1)) (min rg ra)
                               (aref tile (+ o 2)) (min rb ra) (aref tile (+ o 3)) ra)))))))))
      (if unbounded
          ;; every pixel of the tiles that have any, and those the mask
          ;; covers (elsewhere a missing tile stays transparent)
          (let ((tiles-x (bitmap-tiles-x bitmap)))
            (dotimes (index (length tiles))
              (let* ((x0 (* (mod index tiles-x) +tile+)) (y0 (* (floor index tiles-x) +tile+))
                     (x1 (min bw (+ x0 +tile+))) (y1 (min bh (+ y0 +tile+))))
                (unless (svref tiles index)
                  (if mask
                      (setf x0 (max x0 (mask-x mask)) y0 (max y0 (mask-y mask))
                            x1 (min x1 (+ (mask-x mask) (mask-width mask)))
                            y1 (min y1 (+ (mask-y mask) (mask-height mask))))
                      (setf x1 x0)))
                (loop for py from y0 below y1
                      do (loop for px from x0 below x1
                               do (let ((clip-coverage (if clip (mask-coverage clip px py) 255)))
                                    (when (plusp clip-coverage)
                                      (pixel px py (if mask (mask-coverage mask px py) 0)
                                             clip-coverage))))))))
          (let ((mx (mask-x mask)) (my (mask-y mask))
                (mw (mask-width mask)) (mdata (mask-data mask)))
            (declare (fixnum mx my mw) (type octets mdata))
            (loop for row from (max 0 (- my)) below (min (mask-height mask) (- bh my))
                  do (loop for col from (max 0 (- mx)) below (min mw (- bw mx))
                           do (let ((px (+ mx col)) (py (+ my row))
                                     (coverage (aref mdata (+ (* row mw) col))))
                                (when (plusp coverage)
                                  (when clip
                                    (setf coverage (div255 (* coverage
                                                              (mask-coverage clip px py)))))
                                  (when (plusp coverage)
                                    (pixel px py coverage 255)))))))))
    (setf (bitmap-empty bitmap) nil)
    (bitmap-changed bitmap)))
