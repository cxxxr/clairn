;;;; Transforms, paths (flattened as they are made, in the bitmap's pixels),
;;;; strokes (made of convex polygons filled together) and dashes.

(defpackage :clairn/canvas/path
  (:use :cl :clairn/util)
  (:export #:identity-transform #:multiply-transform #:invert-transform #:apply-transform
           #:transform-scale #:transform-polygon #:path #:make-path #:path-current
           #:path-last-point #:path-move-to #:path-line-to #:path-close #:flatten-cubic
           #:arc-segments #:arc-sweep #:path-polygons #:stroke-polygons))
(in-package :clairn/canvas/path)

;;; ---- transforms: #(a b c d e f), the point x y going to
;;; a x + c y + e, b x + d y + f

(defun identity-transform () (vector 1d0 0d0 0d0 1d0 0d0 0d0))

(defun multiply-transform (m n)
  "The transform that applies N first, then M."
  (let ((a (svref m 0)) (b (svref m 1)) (c (svref m 2))
        (d (svref m 3)) (e (svref m 4)) (f (svref m 5)))
    (vector (+ (* a (svref n 0)) (* c (svref n 1)))
            (+ (* b (svref n 0)) (* d (svref n 1)))
            (+ (* a (svref n 2)) (* c (svref n 3)))
            (+ (* b (svref n 2)) (* d (svref n 3)))
            (+ (* a (svref n 4)) (* c (svref n 5)) e)
            (+ (* b (svref n 4)) (* d (svref n 5)) f))))

(defun invert-transform (m)
  "The inverse of M, or NIL when it has none."
  (let* ((a (svref m 0)) (b (svref m 1)) (c (svref m 2))
         (d (svref m 3)) (e (svref m 4)) (f (svref m 5))
         (det (- (* a d) (* b c))))
    (and (/= det 0) (< 1d-12 (abs det))
         (vector (/ d det) (/ (- b) det) (/ (- c) det) (/ a det)
                 (/ (- (* c f) (* d e)) det) (/ (- (* b e) (* a f)) det)))))

(declaim (inline apply-transform))
(defun apply-transform (m x y)
  (let ((a (svref m 0)) (b (svref m 1)) (c (svref m 2))
        (d (svref m 3)) (e (svref m 4)) (f (svref m 5)))
    ;; The fast expansion keeps both products in floating point registers.
    (macrolet ((transform (type)
                 `(locally
                      (declare (type ,type a b c d e f x y))
                    (values (+ (* a x) (* c y) e) (+ (* b x) (* d y) f)))))
      (if (and (typep x 'double-float) (typep y 'double-float)
               (typep a 'double-float) (typep b 'double-float)
               (typep c 'double-float) (typep d 'double-float)
               (typep e 'double-float) (typep f 'double-float))
          (transform double-float)
          (transform t)))))

(defun transform-scale (m)
  "How much M enlarges lengths (on average)."
  (sqrt (abs (- (* (svref m 0) (svref m 3)) (* (svref m 1) (svref m 2))))))

(defun transform-polygon (m polygon)
  (let ((out (make-array (length polygon))))
    (loop for i from 0 below (1- (length polygon)) by 2
          do (multiple-value-bind (x y) (apply-transform m (aref polygon i) (aref polygon (1+ i)))
               (setf (svref out i) x (svref out (1+ i)) y)))
    out))

;;; ---- paths

(defstruct (subpath (:constructor make-subpath ()))
  (points (make-array 8 :adjustable t :fill-pointer 0))   ; x0 y0 x1 y1 ... in pixels
  (closed nil))

(defstruct (path (:constructor make-path ()))
  (subpaths '())             ; newest first
  (current nil))             ; the subpath points are added to, or NIL

(defun path-point-count (subpath)
  (floor (fill-pointer (subpath-points subpath)) 2))

(defun path-last-point (path)
  "The last point (in pixels) of the current subpath, or NIL."
  (let ((current (path-current path)))
    (and current (plusp (path-point-count current))
         (let ((points (subpath-points current)))
           (values (aref points (- (fill-pointer points) 2))
                   (aref points (- (fill-pointer points) 1)))))))

(defun path-move-to (path x y)
  (let ((subpath (make-subpath)))
    (vector-push-extend x (subpath-points subpath))
    (vector-push-extend y (subpath-points subpath))
    (push subpath (path-subpaths path))
    (setf (path-current path) subpath)))

(defun path-line-to (path x y)
  (if (path-current path)
      (let ((points (subpath-points (path-current path))))
        (vector-push-extend x points)
        (vector-push-extend y points))
      (path-move-to path x y)))

(defun path-close (path)
  (let ((current (path-current path)))
    (when (and current (plusp (path-point-count current)))
      (setf (subpath-closed current) t)
      (let ((points (subpath-points current)))
        (path-move-to path (aref points 0) (aref points 1))))))

(defun flatten-cubic (path x0 y0 x1 y1 x2 y2 x3 y3)
  "Add the cubic Bezier curve from X0 Y0 to X3 Y3 (pixels) as lines."
  (let* ((length (+ (sqrt (+ (expt (- x1 x0) 2) (expt (- y1 y0) 2)))
                    (sqrt (+ (expt (- x2 x1) 2) (expt (- y2 y1) 2)))
                    (sqrt (+ (expt (- x3 x2) 2) (expt (- y3 y2) 2)))))
         (n (max 1 (min 500 (ceiling (* 1.5d0 (sqrt length)))))))
    (loop for i from 1 to n
          do (let* ((tt (/ i n)) (u (- 1 tt))
                    (a (* u u u)) (b (* 3 u u tt)) (c (* 3 u tt tt)) (d (* tt tt tt)))
               (path-line-to path (+ (* a x0) (* b x1) (* c x2) (* d x3))
                             (+ (* a y0) (* b y1) (* c y2) (* d y3)))))))

(defun arc-segments (radius sweep)
  "Lines enough for an arc of RADIUS pixels through SWEEP radians."
  (max 1 (min 2000 (ceiling (* (abs sweep) (sqrt (/ (max radius 0.01d0) 0.3d0)))))))

(defun arc-sweep (start end anticlockwise)
  "The signed angle an arc from START to END goes through (Canvas: a full
turn at most)."
  (let ((two-pi (* 2 pi)))
    (if anticlockwise
        (if (>= (- start end) two-pi)
            (- two-pi)
            (let ((s (mod (- start end) two-pi)))
              (- s)))
        (if (>= (- end start) two-pi)
            two-pi
            (mod (- end start) two-pi)))))

;;; ---- polygons of a path

(defun subpath-polygon (subpath)
  (let ((points (subpath-points subpath)))
    (coerce points 'simple-vector)))

(defun path-polygons (path)
  "The polygons that filling PATH fills (each subpath closed)."
  (let ((polygons '()))
    (dolist (subpath (path-subpaths path))
      (when (>= (path-point-count subpath) 3)
        (push (subpath-polygon subpath) polygons)))
    polygons))

;;; ---- strokes

(defun polygon-area (polygon)
  (declare (simple-vector polygon) (optimize (speed 3)))
  (let ((end (length polygon)) (sum 0d0))
    (loop for i from 0 below end by 2
          for j = (if (= (+ i 2) end) 0 (+ i 2))
          for x = (svref polygon i) for y = (svref polygon (1+ i))
          for u = (svref polygon j) for v = (svref polygon (1+ j))
          ;; Keep double arithmetic unboxed without coercing exact coordinates.
          do (incf sum (if (and (typep x 'double-float) (typep y 'double-float)
                                (typep u 'double-float) (typep v 'double-float))
                           (- (* x v) (* u y))
                           (- (* x v) (* u y)))))
    sum))

(defun oriented (polygon)
  "Orient a fresh stroke polygon in place so that overlapping strokes add."
  (when (minusp (polygon-area polygon))
    (loop for i from 0 by 2 for j downfrom (- (length polygon) 2) by 2
          while (< i j)
          do (rotatef (svref polygon i) (svref polygon j))
             (rotatef (svref polygon (1+ i)) (svref polygon (1+ j)))))
  polygon)

(defun circle-polygon (cx cy r scale)
  (let* ((n (max 8 (min 256 (* 4 (ceiling (sqrt (max 1d0 (* r scale 4))))))))
         (out (make-array (* 2 n))))
    (dotimes (i n out)
      (let ((angle (/ (* 2 pi i) n)))
        (setf (svref out (* 2 i)) (+ cx (* r (cos angle)))
              (svref out (1+ (* 2 i))) (+ cy (* r (sin angle))))))))

(defun dedupe-points (points)
  "Return a coordinate buffer and the number of distinct consecutive points."
  (declare (optimize (speed 3)))
  (let ((out (make-array (length points))) (used 0))
    (declare (fixnum used))
    (loop for i from 0 below (1- (length points)) by 2
          for x = (aref points i) for y = (aref points (1+ i))
          unless (and (>= used 2)
                      (< (abs (- x (svref out (- used 2)))) 1d-9)
                      (< (abs (- y (svref out (1- used)))) 1d-9))
            do (setf (svref out used) x (svref out (1+ used)) y)
               (incf used 2))
    (values out (ash used -1))))

(defmacro define-stroke-body (name coordinate)
  ;; Device coordinates usually arrive as doubles. Keep the normals and
  ;; join calculations unboxed in that case, and retain exact arithmetic
  ;; for paths containing integers or rationals.
  `(defun ,name (points n closed hw cap join miter-limit scale out)
    (declare (simple-vector points) (fixnum n) (type ,coordinate hw)
             (optimize (speed 3)))
    (when (and closed (> n 2)
               (< (abs (- (aref points 0) (aref points (* 2 (1- n))))) 1d-9)
               (< (abs (- (aref points 1) (aref points (1+ (* 2 (1- n)))))) 1d-9))
      (decf n))
    (flet ((px (i) (the ,coordinate (svref points (* 2 (if (= i n) 0 i)))))
           (py (i) (the ,coordinate (svref points (1+ (* 2 (if (= i n) 0 i))))))
           (emit (x0 y0 x1 y1 x2 y2 &optional x3 y3)
             (push (oriented (if x3 (vector x0 y0 x1 y1 x2 y2 x3 y3)
                                 (vector x0 y0 x1 y1 x2 y2)))
                   (car out))))
      (declare (inline px py emit))
      (cond
        ((zerop n))
        ((= n 1)
         ;; a point: only caps show it
         (let ((x (px 0)) (y (py 0)))
           (case cap
             (:round (push (circle-polygon x y hw scale) (car out)))
             (:square (emit (- x hw) (- y hw) (+ x hw) (- y hw) (+ x hw) (+ y hw)
                            (- x hw) (+ y hw))))))
        (t
         ;; Joins and caps use the same unit directions as the segments.
         (let* ((segments (if closed n (1- n)))
                (directions (make-array (* 2 segments) :element-type ',coordinate)))
           (declare (type (simple-array ,coordinate (*)) directions))
           (flet ((direction (i)
                    (let ((j (* 2 (if (minusp i) (1- segments) i))))
                      (values (aref directions j) (aref directions (1+ j))))))
             (declare (inline direction))
             (dotimes (i segments)
               (let* ((x0 (px i)) (y0 (py i)) (x1 (px (1+ i))) (y1 (py (1+ i)))
                      (sx (- x1 x0)) (sy (- y1 y0))
                      (length (sqrt (+ (* sx sx) (* sy sy))))
                      (dx (/ sx length)) (dy (/ sy length)))
                 (setf (aref directions (* 2 i)) dx
                       (aref directions (1+ (* 2 i))) dy)
                 (let ((nx (* (- dy) hw)) (ny (* dx hw)))
                   (emit (+ x0 nx) (+ y0 ny) (+ x1 nx) (+ y1 ny)
                         (- x1 nx) (- y1 ny) (- x0 nx) (- y0 ny)))))
             ;; the joins
             (loop for v from (if closed 0 1) below (if closed n (1- n))
                   do (multiple-value-bind (ax ay) (direction (1- v))
                        (multiple-value-bind (bx by) (direction v)
                          (let ((cross (- (* ax by) (* ay bx)))
                                 (dot (+ (* ax bx) (* ay by)))
                                 (x (px v)) (y (py v)))
                            (unless (and (< (abs cross) 1d-9) (> dot 0))
                              (if (eq join :round)
                                  (push (circle-polygon x y hw scale) (car out))
                                  (let* ((s (if (> cross 0) -1 1))
                                         (n0x (* s (- ay))) (n0y (* s ax))
                                         (n1x (* s (- by))) (n1y (* s bx))
                                         (a-x (+ x (* hw n0x))) (a-y (+ y (* hw n0y)))
                                         (b-x (+ x (* hw n1x))) (b-y (+ y (* hw n1y)))
                                         (mx (+ n0x n1x)) (my (+ n0y n1y))
                                         (m2 (+ (* mx mx) (* my my))))
                                    (if (and (eq join :miter) (> m2 1d-12)
                                             (<= (/ 2 (sqrt m2)) miter-limit))
                                        (let ((tip-x (+ x (/ (* 2 hw mx) m2)))
                                              (tip-y (+ y (/ (* 2 hw my) m2))))
                                          (emit x y a-x a-y tip-x tip-y b-x b-y))
                                        (emit x y a-x a-y b-x b-y)))))))))
             ;; the caps
             (unless closed
               (flet ((cap-at (x y dx dy)
                        ;; DX DY: the unit vector out of the line at this end
                        (case cap
                          (:round (push (circle-polygon x y hw scale) (car out)))
                          (:square
                           (let ((nx (* (- dy) hw)) (ny (* dx hw))
                                 (ex (* dx hw)) (ey (* dy hw)))
                             (emit (+ x nx) (+ y ny) (+ x nx ex) (+ y ny ey)
                                   (- (+ x ex) nx) (- (+ y ey) ny) (- x nx) (- y ny)))))))
                 (multiple-value-bind (dx dy) (direction 0)
                   (cap-at (px 0) (py 0) (- dx) (- dy)))
                 (multiple-value-bind (dx dy) (direction (- n 2))
                   (cap-at (px (1- n)) (py (1- n)) dx dy)))))))))))

(define-stroke-body stroke-doubles double-float)
(define-stroke-body stroke-general t)

(defun stroke-polyline (points closed hw cap join miter-limit scale out)
  "Push onto the list in the cons OUT the convex polygons of the stroke of
the polyline POINTS (user space) with half width HW."
  (declare (optimize (speed 3)))
  (multiple-value-bind (points n) (dedupe-points points)
    (declare (simple-vector points) (fixnum n))
    (if (and (typep hw 'double-float)
             (loop for i below (* 2 n) always (typep (svref points i) 'double-float)))
        (stroke-doubles points n closed hw cap join miter-limit scale out)
        (stroke-general points n closed hw cap join miter-limit scale out))))

(defun dash-polylines (points closed dashes offset)
  "The dashes of the polyline POINTS: a list of open polylines."
  (let ((points (if closed
                     (let ((v (make-array (+ (length points) 2) :fill-pointer 0)))
                       (loop for p across points do (vector-push p v))
                       (vector-push (aref points 0) v)
                       (vector-push (aref points 1) v)
                       v)
                     points))
         (count (length dashes))
         (total (reduce #'+ dashes))
         (result '()))
    (when (or (zerop count) (<= total 0))
      (return-from dash-polylines (list points)))
    ;; where in the pattern the line starts
    (let ((phase (mod offset total)) (index 0) (left 0d0) (on t) (current nil))
      (loop while (>= phase (aref dashes index))
            do (decf phase (aref dashes index))
               (setf index (mod (1+ index) count) on (not on)))
      (setf left (- (aref dashes index) phase))
      (flet ((start (x y)
               (setf current (make-array 4 :adjustable t :fill-pointer 0))
               (vector-push-extend x current) (vector-push-extend y current))
             (add (x y)
               (vector-push-extend x current) (vector-push-extend y current))
             (finish ()
               (when current (push current result) (setf current nil))))
        (when on (start (aref points 0) (aref points 1)))
        (loop for i from 0 below (- (length points) 2) by 2
              do (let* ((x0 (aref points i)) (y0 (aref points (+ i 1)))
                        (x1 (aref points (+ i 2))) (y1 (aref points (+ i 3)))
                        (length (sqrt (+ (expt (- x1 x0) 2) (expt (- y1 y0) 2))))
                        (pos 0d0))
                   (loop while (> (- length pos) left)
                         do (incf pos left)
                            (let* ((f (if (plusp length) (/ pos length) 0))
                                   (x (+ x0 (* f (- x1 x0)))) (y (+ y0 (* f (- y1 y0)))))
                              (if on
                                  (progn (add x y) (finish))
                                  (start x y))
                              (setf on (not on)
                                    index (mod (1+ index) count)
                                    left (aref dashes index))))
                   (decf left (- length pos))
                   (when on (add x1 y1))))
        (finish)))
    (nreverse result)))

(defun line-stroke (points hw)
  "A single open segment with butt caps has no joins or winding conflicts.
Use the same normal and duplicate-point tolerance as STROKE-POLYLINE."
  (let* ((x (aref points 0)) (y (aref points 1))
         (u (aref points 2)) (v (aref points 3))
         (dx (- u x)) (dy (- v y)))
    (unless (and (< (abs dx) 1d-9) (< (abs dy) 1d-9))
      (let* ((len (sqrt (+ (* dx dx) (* dy dy))))
             (nx (* (- (/ dy len)) hw)) (ny (* (/ dx len) hw)))
        (list (vector (- x nx) (- y ny) (- u nx) (- v ny)
                      (+ u nx) (+ v ny) (+ x nx) (+ y ny)))))))

(defun outside-stroke-p (points margin width height)
  "True if every point lies beyond the same side of the padded bitmap."
  (declare (optimize (speed 3)))
  (let ((right (+ width margin)) (bottom (+ height margin)) (low (- margin)))
    (or (loop for i from 0 below (length points) by 2 always (< (aref points i) low))
        (loop for i from 0 below (length points) by 2 always (> (aref points i) right))
        (loop for i from 1 below (length points) by 2 always (< (aref points i) low))
        (loop for i from 1 below (length points) by 2 always (> (aref points i) bottom)))))

(defun stroke-polygons (path transform width cap join miter-limit dashes dash-offset
                        &optional bitmap-width bitmap-height)
  "The polygons (in pixels) that stroking PATH with the current TRANSFORM
covers."
  (let* ((identity (equalp transform #(1 0 0 1 0 0)))
         (inverse (unless identity (invert-transform transform)))
         (subpaths (path-subpaths path))
         (out (list '())))
    (when (and (or identity inverse) (> width 0))
      (let ((hw (/ width 2d0)) (scale (if identity 1d0 (transform-scale transform))))
        ;; Cull only a whole path. Removing individual subpaths can change
        ;; the rasterizer's bounds and the rounding of edge coverage.
        (when (and identity subpaths (null (cdr subpaths)))
          (let* ((sub (car subpaths))
                 (points (subpath-points sub))
                 (line (and (eq cap :butt) (zerop (length dashes))
                            (not (subpath-closed sub)) (= (path-point-count sub) 2))))
            ;; Allow two half-widths for square caps and the miter limit
            ;; for sharp joins. Hit tests have no bitmap bounds.
            (when (and bitmap-width bitmap-height
                       (outside-stroke-p points
                                         (if (and (not line) (eq join :miter))
                                             (* hw (max 2 miter-limit)) width)
                                         bitmap-width bitmap-height))
              (return-from stroke-polygons nil))
            (when line (return-from stroke-polygons (line-stroke points hw)))))
        (dolist (subpath (reverse subpaths))
          (let* ((device (subpath-points subpath))
                 (user (if identity device (transform-polygon inverse device))))
            (if (and dashes (plusp (length dashes)))
                (dolist (line (dash-polylines user (subpath-closed subpath) dashes dash-offset))
                  (stroke-polyline line nil hw cap join miter-limit scale out))
                (when (or (> (length user) 2) (subpath-closed subpath))
                  (stroke-polyline user (subpath-closed subpath) hw cap join miter-limit
                                   scale out)))))
        (if identity (car out)
            (mapcar (lambda (polygon) (transform-polygon transform polygon)) (car out)))))))
