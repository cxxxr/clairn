;;;; Transforms, paths (flattened as they are made, in the bitmap's pixels),
;;;; strokes (made of convex polygons filled together) and dashes.

(defpackage :clairn/canvas/path
  (:use :cl :clairn.util)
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
  (values (+ (* (svref m 0) x) (* (svref m 2) y) (svref m 4))
          (+ (* (svref m 1) x) (* (svref m 3) y) (svref m 5))))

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
  (let ((n (floor (length polygon) 2)) (sum 0d0))
    (dotimes (i n sum)
      (let ((j (mod (1+ i) n)))
        (incf sum (- (* (aref polygon (* 2 i)) (aref polygon (1+ (* 2 j))))
                     (* (aref polygon (* 2 j)) (aref polygon (1+ (* 2 i))))))))))

(defun oriented (polygon)
  "POLYGON going round the positive way (so that strokes add up)."
  (if (minusp (polygon-area polygon))
      (let ((n (floor (length polygon) 2)) (out (make-array (length polygon))))
        (dotimes (i n out)
          (setf (svref out (* 2 i)) (aref polygon (* 2 (- n 1 i)))
                (svref out (1+ (* 2 i))) (aref polygon (1+ (* 2 (- n 1 i)))))))
      polygon))

(defun circle-polygon (cx cy r scale)
  (let* ((n (max 8 (min 256 (* 4 (ceiling (sqrt (max 1d0 (* r scale 4))))))))
         (out (make-array (* 2 n))))
    (dotimes (i n out)
      (let ((angle (/ (* 2 pi i) n)))
        (setf (svref out (* 2 i)) (+ cx (* r (cos angle)))
              (svref out (1+ (* 2 i))) (+ cy (* r (sin angle))))))))

(defun dedupe-points (points)
  "POINTS (x y ...) without points equal to the one before."
  (let ((out (make-array (length points) :fill-pointer 0)))
    (loop for i from 0 below (1- (length points)) by 2
          do (let ((x (aref points i)) (y (aref points (1+ i))))
               (let ((n (fill-pointer out)))
                 (unless (and (>= n 2)
                              (< (abs (- x (aref out (- n 2)))) 1d-9)
                              (< (abs (- y (aref out (- n 1)))) 1d-9))
                   (vector-push x out)
                   (vector-push y out)))))
    out))

(defun stroke-polyline (points closed hw cap join miter-limit scale out)
  "Push onto the list in the cons OUT the convex polygons of the stroke of
the polyline POINTS (user space) with half width HW."
  (let* ((points (dedupe-points points))
         (n (floor (length points) 2)))
    (when (and closed (> n 2)
               (< (abs (- (aref points 0) (aref points (* 2 (1- n))))) 1d-9)
               (< (abs (- (aref points 1) (aref points (1+ (* 2 (1- n)))))) 1d-9))
      (decf n))
    (flet ((px (i) (aref points (* 2 (mod i n))))
           (py (i) (aref points (1+ (* 2 (mod i n)))))
           (emit (&rest coordinates) (push (oriented (coerce coordinates 'simple-vector))
                                           (car out))))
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
         (let ((segments (if closed n (1- n))))
           (flet ((direction (i)
                    (let* ((dx (- (px (1+ i)) (px i))) (dy (- (py (1+ i)) (py i)))
                           (length (sqrt (+ (* dx dx) (* dy dy)))))
                      (values (/ dx length) (/ dy length)))))
             ;; the segments
             (dotimes (i segments)
               (multiple-value-bind (dx dy) (direction i)
                 (let ((nx (* (- dy) hw)) (ny (* dx hw))
                       (x0 (px i)) (y0 (py i)) (x1 (px (1+ i))) (y1 (py (1+ i))))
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

(defun stroke-polygons (path transform width cap join miter-limit dashes dash-offset)
  "The polygons (in pixels) that stroking PATH with the current TRANSFORM
covers."
  (let ((inverse (invert-transform transform))
        (out (list '())))
    (when (and inverse (> width 0))
      (let ((hw (/ width 2d0)) (scale (transform-scale transform)))
        (dolist (subpath (reverse (path-subpaths path)))
          (let* ((device (subpath-points subpath))
                 (user (make-array (length device))))
            (loop for i from 0 below (1- (length device)) by 2
                  do (multiple-value-bind (x y)
                         (apply-transform inverse (aref device i) (aref device (1+ i)))
                       (setf (svref user i) x (svref user (1+ i)) y)))
            (if (and dashes (plusp (length dashes)))
                (dolist (line (dash-polylines user (subpath-closed subpath) dashes dash-offset))
                  (stroke-polyline line nil hw cap join miter-limit scale out))
                (when (or (> (length user) 2) (subpath-closed subpath))
                  (stroke-polyline user (subpath-closed subpath) hw cap join miter-limit
                                   scale out)))))
        (mapcar (lambda (polygon) (transform-polygon transform polygon)) (car out))))))
