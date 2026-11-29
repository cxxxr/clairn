;;;; Bitmaps, coverage masks, the polygon rasterizer and compositing.

(in-package :clairn.canvas)

;;; ---- bitmaps: premultiplied RGBA, four octets a pixel

(defparameter *max-bitmap-pixels* (* 4096 4096)
  "A canvas larger than this has no bitmap (as a browser that cannot allocate it).")

(defstruct (bitmap (:constructor %make-bitmap (width height data)))
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (data (make-octets 0) :type octets)
  (generation 0 :type fixnum)  ; counts the changes (wraps)
  (cached-image nil)           ; the platform image last made of it
  (cached-generation -1)
  (on-change nil)              ; called (without arguments) when it changes
  (empty t))                   ; nothing was drawn since it was made or cleared

(defun make-bitmap (width height)
  (let ((width (max 0 width)) (height (max 0 height)))
    (when (> (* width height) *max-bitmap-pixels*)
      (setf width 0 height 0))
    (%make-bitmap width height (make-octets (* 4 width height)))))

(defun resize-bitmap (bitmap width height)
  "Give BITMAP a new size: every pixel becomes transparent black."
  (let ((fresh (make-bitmap width height)))
    (setf (bitmap-width bitmap) (bitmap-width fresh)
          (bitmap-height bitmap) (bitmap-height fresh)
          (bitmap-data bitmap) (bitmap-data fresh)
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

(declaim (inline div255))
(defun div255 (x)
  "X / 255, rounded (X a fixnum, 0 <= X <= 255 * 255 * 255)."
  (declare (fixnum x))
  (floor (+ x 127) 255))

(defun bitmap-rgba (bitmap &optional (x 0) (y 0) (w (bitmap-width bitmap))
                             (h (bitmap-height bitmap)))
  "The pixels of the rectangle X Y W H of BITMAP, not premultiplied (as
getImageData gives them); outside the bitmap they are transparent black."
  (let ((out (make-octets (* 4 w h)))
         (bw (bitmap-width bitmap)) (bh (bitmap-height bitmap))
         (data (bitmap-data bitmap)))
    (loop for row from 0 below h
          for sy = (+ y row)
          when (< -1 sy bh)
            do (loop for col from 0 below w
                     for sx = (+ x col)
                     when (< -1 sx bw)
                       do (let* ((i (* 4 (+ (* sy bw) sx)))
                                 (o (* 4 (+ (* row w) col)))
                                 (a (aref data (+ i 3))))
                            (cond ((= a 255)
                                   (replace out data :start1 o :start2 i :end2 (+ i 4)))
                                  ((plusp a)
                                   (dotimes (k 3)
                                     (setf (aref out (+ o k))
                                           (min 255 (floor (+ (* (aref data (+ i k)) 255)
                                                              (floor a 2))
                                                           a))))
                                   (setf (aref out (+ o 3)) a))))))
    out))

(defun put-rgba (bitmap octets w h dx dy &optional (x0 0) (y0 0) (x1 w) (y1 h))
  "Write the pixels OCTETS (W x H, not premultiplied) at DX DY: only the
part X0..X1 x Y0..Y1 of them.  No compositing: the pixels are replaced."
  (let ((bw (bitmap-width bitmap)) (bh (bitmap-height bitmap))
        (data (bitmap-data bitmap)))
    (loop for row from (max 0 y0) below (min h y1)
          for ty = (+ dy row)
          when (< -1 ty bh)
            do (loop for col from (max 0 x0) below (min w x1)
                     for tx = (+ dx col)
                     when (< -1 tx bw)
                       do (let* ((i (* 4 (+ (* row w) col)))
                                 (o (* 4 (+ (* ty bw) tx)))
                                 (a (aref octets (+ i 3))))
                            (dotimes (k 3)
                              (setf (aref data (+ o k)) (div255 (* (aref octets (+ i k)) a))))
                            (setf (aref data (+ o 3)) a))))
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

(defun bitmap-image (bitmap)
  "A platform image of BITMAP (made again only when it changed), or NIL
when nothing was drawn on it."
  (cond ((or (bitmap-empty bitmap) (zerop (bitmap-width bitmap)) (zerop (bitmap-height bitmap)))
         nil)
        ((and (bitmap-cached-image bitmap)
              (= (bitmap-cached-generation bitmap) (bitmap-generation bitmap)))
         (bitmap-cached-image bitmap))
        (t
         (setf (bitmap-cached-generation bitmap) (bitmap-generation bitmap)
               (bitmap-cached-image bitmap)
               (handler-case
                (clairn.platform:make-image-from-rgba
                 (bitmap-width bitmap) (bitmap-height bitmap) (bitmap-rgba bitmap)) (error () nil))))))

;;; ---- coverage masks

(defstruct (mask (:constructor make-mask (x y width height data)))
  (x 0 :type fixnum) (y 0 :type fixnum)
  (width 0 :type fixnum) (height 0 :type fixnum)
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
                   (every (lambda (v) (and (realp v) (< (abs v) 1d9))) polygon))
                 polygons))

(defun polygon-edges (polygons)
  "The edges of POLYGONS (each closed) that are not horizontal, as vectors
#(top bottom x-at-top dx/dy direction), sorted by top."
  (let ((edges '()))
    (dolist (polygon polygons)
      (let ((n (floor (length polygon) 2)))
        (when (>= n 2)
          (dotimes (i n)
            (let* ((j (mod (1+ i) n))
                   (x0 (aref polygon (* 2 i))) (y0 (aref polygon (1+ (* 2 i))))
                   (x1 (aref polygon (* 2 j))) (y1 (aref polygon (1+ (* 2 j)))))
              (unless (= y0 y1)
                (if (< y0 y1)
                    (push (vector y0 y1 x0 (/ (- x1 x0) (- y1 y0)) 1) edges)
                    (push (vector y1 y0 x1 (/ (- x0 x1) (- y0 y1)) -1) edges))))))))
    (sort (coerce edges 'simple-vector) #'< :key (lambda (e) (svref e 0)))))

(defun polygon-mask (polygons rule width height)
  "The coverage of POLYGONS (vectors x0 y0 x1 y1 ..., in pixels, each
closed) by the fill RULE (:nonzero or :evenodd) on a WIDTH x HEIGHT
bitmap: a MASK, or NIL when nothing is covered."
  (let ((polygons (finite-polygons polygons)))
    (multiple-value-bind (min-x min-y max-x max-y) (polygons-bounds polygons)
      (unless min-x (return-from polygon-mask nil))
      (let* ((x0 (max 0 (floor min-x))) (y0 (max 0 (floor min-y)))
             (x1 (min width (ceiling max-x))) (y1 (min height (ceiling max-y)))
             (w (- x1 x0)) (h (- y1 y0)))
        (when (or (<= w 0) (<= h 0)) (return-from polygon-mask nil))
        (let* ((edges (polygon-edges polygons))
               (count (length edges))
               (next 0)
               (active '())
               (xs (make-array 16 :adjustable t :fill-pointer 0))
               (dirs (make-array 16 :adjustable t :fill-pointer 0))
               (acc (make-array (+ w 2) :initial-element 0))
               (run (make-array (+ w 2) :initial-element 0))
               (data (make-octets (* w h)))
               (left (coerce x0 'double-float))
               (right (coerce x1 'double-float))
               (evenodd (eq rule :evenodd))
               (any nil))
          (flet ((add-span (xa xb)
                   (let ((a (- (max left xa) left)) (b (- (min right xb) left)))
                     (when (< a b)
                       (let ((ia (floor a)) (ib (floor b)))
                         (if (= ia ib)
                             (incf (svref acc ia) (round (* (- b a) +unit+)))
                             (progn
                               (incf (svref acc ia) (round (* (- (1+ ia) a) +unit+)))
                               (incf (svref run (1+ ia)) +unit+)
                               (decf (svref run ib) +unit+)
                               (incf (svref acc ib) (round (* (- b ib) +unit+))))))))))
            (loop for py from y0 below y1
                  do (dotimes (k +subsamples+)
                       (let ((sy (+ py (/ (+ k 0.5d0) +subsamples+))))
                         (loop while (and (< next count) (<= (svref (svref edges next) 0) sy))
                               do (push (svref edges next) active)
                                  (incf next))
                         (setf active (delete-if (lambda (e) (<= (svref e 1) sy)) active))
                         (setf (fill-pointer xs) 0 (fill-pointer dirs) 0)
                         (dolist (e active)
                           (let ((x (+ (svref e 2) (* (- sy (svref e 0)) (svref e 3))))
                                 (dir (svref e 4)))
                             ;; insertion in order of x
                             (vector-push-extend x xs)
                             (vector-push-extend dir dirs)
                             (let ((i (1- (fill-pointer xs))))
                               (loop while (and (plusp i) (> (aref xs (1- i)) x))
                                     do (setf (aref xs i) (aref xs (1- i))
                                              (aref dirs i) (aref dirs (1- i)))
                                        (decf i))
                               (setf (aref xs i) x (aref dirs i) dir))))
                         (let ((winding 0) (start 0d0))
                           (dotimes (i (fill-pointer xs))
                             (let ((was (if evenodd (oddp winding) (/= winding 0))))
                               (incf winding (aref dirs i))
                               (let ((now (if evenodd (oddp winding) (/= winding 0))))
                                 (cond ((and now (not was)) (setf start (aref xs i)))
                                       ((and was (not now)) (add-span start (aref xs i))))))))))
                     ;; the row
                     (let ((running 0) (base (* (- py y0) w)))
                       (dotimes (i w)
                         (incf running (svref run i))
                         (let ((c (floor (+ running (svref acc i) 8) 16)))
                           (when (plusp c)
                             (setf any t)
                             (setf (aref data (+ base i)) (min 255 c))))
                         (setf (svref acc i) 0 (svref run i) 0))
                       (setf (svref acc w) 0 (svref run w) 0 (svref acc (1+ w)) 0
                             (svref run (1+ w)) 0))))
          (and any (make-mask x0 y0 w h data)))))))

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

;;; ---- masks of whole bitmaps (clips)

(defun mask-to-full (mask width height)
  "MASK as a WIDTH x HEIGHT vector of coverage (zero outside it)."
  (let ((full (make-octets (* width height))))
    (when mask
      (dotimes (row (mask-height mask))
        (replace full (mask-data mask)
                 :start1 (+ (* (+ row (mask-y mask)) width) (mask-x mask))
                 :start2 (* row (mask-width mask))
                 :end2 (* (1+ row) (mask-width mask)))))
    full))

(defun intersect-clip (clip full)
  "The coverage that both CLIP (or NIL: everything) and FULL give."
  (if (null clip)
      full
      (let ((out (make-octets (length full))))
        (dotimes (i (length full) out)
          (setf (aref out i) (div255 (* (aref clip i) (aref full i))))))))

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

(defun composite (bitmap mask paint op alpha clip)
  "Draw PAINT where MASK covers BITMAP, through CLIP (a vector of coverage
of the whole bitmap, or NIL), with the opacity ALPHA (0..255) and the
operation OP.  PAINT: a vector #(r g b a) (premultiplied) or a function of
a pixel's x y giving r g b a (premultiplied)."
  (let* ((data (bitmap-data bitmap))
         (bw (bitmap-width bitmap)) (bh (bitmap-height bitmap))
         (unbounded (member op *unbounded-operations*))
         (solid (and (vectorp paint) paint))
         (sr0 (if solid (svref solid 0) 0)) (sg0 (if solid (svref solid 1) 0))
         (sb0 (if solid (svref solid 2) 0)) (sa0 (if solid (svref solid 3) 0)))
    (when (or (zerop bw) (zerop bh) (and (null mask) (not unbounded)))
      (return-from composite nil))
    (flet ((pixel (px py coverage clip-coverage)
             (let ((o (* 4 (+ (* py bw) px)))
                   (m (div255 (* coverage alpha))))
               (multiple-value-bind (sr sg sb sa)
                   (cond ((zerop m) (values 0 0 0 0))
                         (solid (values sr0 sg0 sb0 sa0))
                         (t (funcall paint px py)))
                 (unless (= m 255)
                   (setf sr (div255 (* sr m)) sg (div255 (* sg m))
                         sb (div255 (* sb m)) sa (div255 (* sa m))))
                 (let ((dr (aref data o)) (dg (aref data (+ o 1)))
                       (db (aref data (+ o 2))) (da (aref data (+ o 3))))
                   (multiple-value-bind (fa fb) (porter-duff op sa da)
                     (let ((rr (min 255 (div255 (+ (* sr fa) (* dr fb)))))
                           (rg (min 255 (div255 (+ (* sg fa) (* dg fb)))))
                           (rb (min 255 (div255 (+ (* sb fa) (* db fb)))))
                           (ra (min 255 (div255 (+ (* sa fa) (* da fb))))))
                       (unless (= clip-coverage 255)
                         (flet ((lerp (from to)
                                  (+ from (round (* (- to from) clip-coverage) 255))))
                           (setf rr (lerp dr rr) rg (lerp dg rg) rb (lerp db rb) ra (lerp da ra))))
                       ;; (a premultiplied color has no channel above its alpha)
                       (setf (aref data o) (min rr ra) (aref data (+ o 1)) (min rg ra)
                             (aref data (+ o 2)) (min rb ra) (aref data (+ o 3)) ra))))))))
      (if unbounded
          (dotimes (py bh)
            (dotimes (px bw)
              (let ((clip-coverage (if clip (aref clip (+ (* py bw) px)) 255))
                     (coverage (if (and mask
                                        (< -1 (- px (mask-x mask)) (mask-width mask))
                                        (< -1 (- py (mask-y mask)) (mask-height mask)))
                                   (aref (mask-data mask)
                                         (+ (* (- py (mask-y mask)) (mask-width mask))
                                            (- px (mask-x mask))))
                                   0)))
                (when (plusp clip-coverage)
                  (pixel px py coverage clip-coverage)))))
          (let ((mx (mask-x mask)) (my (mask-y mask))
                (mw (mask-width mask)) (mdata (mask-data mask)))
            (loop for row from (max 0 (- my)) below (min (mask-height mask) (- bh my))
                  do (loop for col from (max 0 (- mx)) below (min mw (- bw mx))
                           do (let ((px (+ mx col)) (py (+ my row))
                                     (coverage (aref mdata (+ (* row mw) col))))
                                (when (plusp coverage)
                                  (when clip
                                    (setf coverage (div255 (* coverage
                                                              (aref clip (+ (* py bw) px))))))
                                  (when (plusp coverage)
                                    (pixel px py coverage 255)))))))))
    (setf (bitmap-empty bitmap) nil)
    (bitmap-changed bitmap)))
