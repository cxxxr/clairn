;;;; Layout: the transforms of boxes (2D and 3D matrices, perspective, the
;;;; homographies of the boxes seen through a perspective).

(defpackage :clairn/layout/transform
  (:use :cl :clairn.util)
  (:import-from :clairn/layout/box #:box #:box-container #:box-height #:box-kind #:box-node
                #:box-plist #:box-style #:box-width #:box-x #:box-y #:sref)
  (:import-from :clairn/layout/sizing #:px)
  (:import-from :clairn/css #:+backface-visibility+ #:+clip-path+ #:+filter+ #:+isolation+
                #:+mask-image+ #:+mix-blend-mode+ #:+opacity+ #:+overflow-x+ #:+overflow-y+
                #:+perspective+ #:+perspective-origin+ #:+rotate+ #:+scale+ #:+transform+
                #:+transform-origin+ #:+transform-style+ #:+translate+
                #:individual-transform-functions #:origin-x #:origin-y #:origin-z #:pct-p
                #:pct-value #:resolve-lp #:transformed-style-p #:value-keyword)
  (:export #:box-accumulated-3d #:box-backface-hidden-p #:box-in-3d-context-p #:box-page-homography
           #:box-paint-homography #:box-paint-transform #:box-preserves-3d-p #:box-transform-matrix
           #:box-transformed-point #:h3-apply #:h3-inverse #:h3-mul #:m4-apply #:raw-none-p
           #:transform-functions-matrix))
(in-package :clairn/layout/transform)

(defun m4-identity ()
  (let ((m (make-array 16 :initial-element 0d0)))
    (dotimes (i 4 m) (setf (svref m (* i 5)) 1d0))))

(defun m4-mul (m n)
  "The 4x4 matrix M N (row-major vectors of 16; points are columns)."
  (let ((r (make-array 16 :initial-element 0d0)))
    (dotimes (i 4 r)
      (dotimes (j 4)
        (let ((sum 0d0))
          (dotimes (k 4) (incf sum (* (svref m (+ (* i 4) k)) (svref n (+ (* k 4) j)))))
          (setf (svref r (+ (* i 4) j)) sum))))))

(defun m4 (&rest rows)
  "The matrix of the 16 numbers ROWS, row by row."
  (map 'vector (lambda (v) (coerce v 'double-float)) rows))

(defun m4-apply (m x y z)
  "The point x y z through M, before the division: x y z w."
  (flet ((row (i) (+ (* (svref m (* i 4)) x) (* (svref m (+ (* i 4) 1)) y)
                     (* (svref m (+ (* i 4) 2)) z) (svref m (+ (* i 4) 3)))))
    (values (row 0) (row 1) (row 2) (row 3))))

(defun m4-minor (m skip-row skip-col)
  "The determinant of M without the row SKIP-ROW and the column SKIP-COL."
  (let ((rows (remove skip-row '(0 1 2 3))) (cols (remove skip-col '(0 1 2 3))))
    (flet ((e (i j) (svref m (+ (* (nth i rows) 4) (nth j cols)))))
      (+ (* (e 0 0) (- (* (e 1 1) (e 2 2)) (* (e 1 2) (e 2 1))))
         (- (* (e 0 1) (- (* (e 1 0) (e 2 2)) (* (e 1 2) (e 2 0)))))
         (* (e 0 2) (- (* (e 1 0) (e 2 1)) (* (e 1 1) (e 2 0))))))))

(defun m4-determinant (m)
  (let ((sum 0d0))
    (dotimes (j 4 sum)
      (incf sum (* (if (evenp j) 1d0 -1d0) (svref m j) (m4-minor m 0 j))))))

(defun exact-sin (r)
  "The sine of R radians: exactly 0, 1 or -1 at the multiples of a quarter
turn (as Chrome: rotate(90deg) is matrix(0, 1, -1, 0, 0, 0))."
  (let* ((quarter (/ pi 2))
         (n (round r quarter)))
    (if (< (abs (- r (* n quarter))) 1d-12)
        (case (mod n 4) (0 0d0) (1 1d0) (2 0d0) (t -1d0))
        (sin r))))

(defun transform-functions-matrix (box transform translate &optional individual)
  "The 4x4 matrix of the translate property TRANSLATE, the transform
functions INDIVIDUAL (of the rotate and scale properties) and the
transform list TRANSFORM of BOX (its lengths and percentages resolved),
in that order (CSS Transforms 2)."
  (let ((m (m4-identity)))
    (labels ((x (v) (or (resolve-lp v (box-width box) nil) 0d0))
             (y (v) (or (resolve-lp v (box-height box) nil) 0d0))
             (z (v) (or (resolve-lp v 0d0 nil) 0d0))
             (num (v default)
               (cond ((realp v) (coerce v 'double-float))
                     ((pct-p v) (* 0.01d0 (pct-value v)))
                     (t default)))
             (angle (v)                 ; radians
               (cond ((and (consp v) (eq (car v) :deg) (realp (cdr v)))
                      (* (coerce (cdr v) 'double-float) (/ pi 180d0)))
                     ((realp v) (* (coerce v 'double-float) (/ pi 180d0)))
                     (t 0d0)))
             (mul (n) (setf m (m4-mul m n)))
             (move (tx ty tz) (mul (m4 1 0 0 tx  0 1 0 ty  0 0 1 tz  0 0 0 1)))
             (stretch (sx sy sz) (mul (m4 sx 0 0 0  0 sy 0 0  0 0 sz 0  0 0 0 1)))
             (affine (a b c d e f) (mul (m4 a c 0 e  b d 0 f  0 0 1 0  0 0 0 1)))
             (turn (ux uy uz r)
               ;; about the axis ux uy uz (CSS Transforms 2, rotate3d())
               (let ((len (sqrt (+ (* ux ux) (* uy uy) (* uz uz)))))
                 (when (> len 1d-12)
                   (let* ((ux (/ ux len)) (uy (/ uy len)) (uz (/ uz len))
                          (s (exact-sin r)) (co (exact-sin (+ r (/ pi 2)))) (k (- 1 co)))
                     (mul (m4 (+ co (* k ux ux)) (- (* k ux uy) (* s uz)) (+ (* k ux uz) (* s uy)) 0
                              (+ (* k ux uy) (* s uz)) (+ co (* k uy uy)) (- (* k uy uz) (* s ux)) 0
                              (- (* k ux uz) (* s uy)) (+ (* k uy uz) (* s ux)) (+ co (* k uz uz)) 0
                              0 0 0 1)))))))
      (when (consp translate)
        (move (x (first translate)) (y (second translate))
              (if (third translate) (z (third translate)) 0d0)))
      (when (or (consp transform) individual)
        (dolist (fn (append individual (and (consp transform) transform)))
          (let ((args (rest fn)))
            (case (first fn)
              ((:translate :translate3d)
               (move (if (first args) (x (first args)) 0d0)
                     (if (second args) (y (second args)) 0d0)
                     (if (third args) (z (third args)) 0d0)))
              (:translatex (move (if (first args) (x (first args)) 0d0) 0d0 0d0))
              (:translatey (move 0d0 (if (first args) (y (first args)) 0d0) 0d0))
              (:translatez (move 0d0 0d0 (if (first args) (z (first args)) 0d0)))
              (:scale
               (let ((sx (num (first args) 1d0)))
                 (stretch sx (if (second args) (num (second args) 1d0) sx) 1d0)))
              (:scale3d
               (stretch (num (first args) 1d0) (num (second args) 1d0) (num (third args) 1d0)))
              (:scalex (stretch (num (first args) 1d0) 1d0 1d0))
              (:scaley (stretch 1d0 (num (first args) 1d0) 1d0))
              (:scalez (stretch 1d0 1d0 (num (first args) 1d0)))
              ((:rotate :rotatez) (turn 0d0 0d0 1d0 (angle (first args))))
              (:rotatex (turn 1d0 0d0 0d0 (angle (first args))))
              (:rotatey (turn 0d0 1d0 0d0 (angle (first args))))
              (:rotate3d
               (when (and (= (length args) 4) (every #'realp (subseq args 0 3)))
                 (turn (num (first args) 0d0) (num (second args) 0d0)
                       (num (third args) 0d0) (angle (fourth args)))))
              (:skewx (affine 1d0 0d0 (tan (angle (first args))) 1d0 0d0 0d0))
              (:skewy (affine 1d0 (tan (angle (first args))) 0d0 1d0 0d0 0d0))
              (:skew (affine 1d0 (if (second args) (tan (angle (second args))) 0d0)
                             (tan (angle (first args))) 1d0 0d0 0d0))
              (:matrix
               (when (and (= (length args) 6) (every #'realp args))
                 (apply #'affine (mapcar (lambda (v) (coerce v 'double-float)) args))))
              (:matrix3d
               ;; column by column
               (when (and (= (length args) 16) (every #'realp args))
                 (let ((n (make-array 16)))
                   (dotimes (i 16)
                     (setf (svref n (+ (* (mod i 4) 4) (floor i 4)))
                           (coerce (nth i args) 'double-float)))
                   (mul n))))
              (:perspective
               ;; perspective(none) and perspective(d): d below 1 counts as 1
               (let ((d (first args)))
                 (when (and d (realp d))
                   (mul (m4 1 0 0 0  0 1 0 0  0 0 1 0  0 0 (/ -1d0 (max 1d0 d)) 1)))))
              (t nil)))))
      m)))

(defun box-perspective (box)
  "The perspective that the containing block of BOX gives it: the distance
and the point px, py of BOX's coordinates it is seen from, or NIL."
  (let* ((container (box-container box))
         (style (and container (box-style container)))
         (distance (and style (box-node container) (sref style +perspective+))))
    (when (realp distance)
      (let* ((origin (sref style +perspective-origin+))
             (px (or (and (consp origin) (resolve-lp (car origin) (box-width container) nil))
                     (/ (box-width container) 2)))
             (py (or (and (consp origin) (resolve-lp (cdr origin) (box-height container) nil))
                     (/ (box-height container) 2)))
             ;; where BOX is before its transform moves it
             (shift (getf (box-plist box) :transform-shift)))
        (values (max 1d0 (coerce distance 'double-float))
                (- px (- (box-x box) (if shift (car shift) 0d0)))
                (- py (- (box-y box) (if shift (cdr shift) 0d0))))))))

(defun box-preserves-3d-p (box)
  "True when the children of BOX are in the same 3D space as BOX
(transform-style: preserve-3d, not flattened by overflow, opacity, a
filter, a clip, a mask or a blend)."
  (let ((style (box-style box)))
    (and style (box-node box)
         (eq (sref style +transform-style+) :preserve-3d)
         (not (member (box-kind box) '(:text :marker :inline :viewport)))
         (eq (sref style +overflow-x+) :visible)
         (eq (sref style +overflow-y+) :visible)
         (let ((opacity (sref style +opacity+))) (not (and (realp opacity) (< opacity 1))))
         (raw-none-p (sref style +filter+))
         (raw-none-p (sref style +clip-path+))
         (equal (sref style +mask-image+) '(:none))
         (member (sref style +mix-blend-mode+) '(:normal nil))
         (not (eq (sref style +isolation+) :isolate)))))

(defun box-in-3d-context-p (box)
  "True when BOX is in the 3D space of its containing block (one that
preserves it)."
  (let ((container (box-container box)))
    (and container (box-style box)
         (not (member (box-kind box) '(:text :marker :inline :viewport)))
         (box-preserves-3d-p container))))

(defun box-local-3d (box)
  "The 4x4 matrix that takes BOX's coordinates to those of its containing
block, through its transform (before the layout moved it by the
translation)."
  (let ((shift (getf (box-plist box) :transform-shift))
        (m (box-own-transform-3d box)))
    (m4-mul (m4 1 0 0 (- (box-x box) (if shift (car shift) 0d0))
                0 1 0 (- (box-y box) (if shift (cdr shift) 0d0))
                0 0 1 0  0 0 0 1)
            (or m (box-perspective-3d box) (m4 1 0 0 0  0 1 0 0  0 0 1 0  0 0 0 1)))))

(defun box-perspective-3d (box)
  "The 4x4 matrix of the perspective that the containing block of BOX
gives it (in BOX's coordinates), or NIL."
  (multiple-value-bind (distance px py) (box-perspective box)
    (when distance
      (m4-mul (m4 1 0 0 px  0 1 0 py  0 0 1 0  0 0 0 1)
              (m4-mul (m4 1 0 0 0  0 1 0 0  0 0 1 0  0 0 (/ -1d0 distance) 1)
                      (m4 1 0 0 (- px)  0 1 0 (- py)  0 0 1 0  0 0 0 1))))))

(defun box-accumulated-3d (box)
  "The 4x4 matrix that takes BOX's coordinates to those of the containing
block of the root of its 3D space (the boxes whose containing blocks
preserve it), through all their transforms."
  (let ((m (box-local-3d box)))
    (do ((b box (box-container b)))
        ((not (box-in-3d-context-p b)) m)
      (setf m (m4-mul (box-local-3d (box-container b)) m)))))

(defun flat-3x3 (m)
  "The 3x3 matrix of the 4x4 M for the points of the plane z = 0, seen
in the plane."
  (map 'vector (lambda (i) (svref m i)) '(0 1 3 4 5 7 12 13 15)))

(defun box-transform-3d (box)
  "The 4x4 matrix that maps BOX's coordinates (border box) to where it is
drawn in them: its transform about transform-origin, seen through the
perspective of its containing block; and the origin ox, oy.  In a 3D
space (transform-style: preserve-3d) it is the one that takes BOX, drawn
in its containing block as that is drawn, to where all the transforms
together put it.  NIL when it has no transform."
  (multiple-value-bind (m ox oy) (box-own-transform-3d box)
    (when (and m (box-in-3d-context-p box))
      (let ((inverse (h3-inverse (flat-3x3 (box-accumulated-3d (box-container box))))))
        (when inverse
          (let* ((shift (getf (box-plist box) :transform-shift))
                 (h (h3-mul (h3-translation (- (if shift (car shift) 0d0) (box-x box))
                                            (- (if shift (cdr shift) 0d0) (box-y box)))
                            (h3-mul inverse (flat-3x3 (box-accumulated-3d box))))))
            (setf m (m4 (svref h 0) (svref h 1) 0 (svref h 2)
                        (svref h 3) (svref h 4) 0 (svref h 5)
                        0 0 1 0
                        (svref h 6) (svref h 7) 0 (svref h 8)))))))
    (values m ox oy)))

(defun box-own-transform-3d (box)
  "BOX-TRANSFORM-3D of BOX on its own (not in a 3D space of its
containing block)."
  (let* ((style (box-style box))
         (transform (and style (sref style +transform+)))
         (translate (and style (sref style +translate+))))
    (when (and style (transformed-style-p style))
      (let* ((origin (sref style +transform-origin+))
             (ox (or (and (origin-x origin) (resolve-lp (origin-x origin) (box-width box) nil))
                     (/ (box-width box) 2)))
             (oy (or (and (origin-y origin) (resolve-lp (origin-y origin) (box-height box) nil))
                     (/ (box-height box) 2)))
             (oz (coerce (or (resolve-lp (origin-z origin) 0d0 nil) 0d0) 'double-float))
             (m (m4-mul (m4 1 0 0 ox  0 1 0 oy  0 0 1 oz  0 0 0 1)
                        (m4-mul (transform-functions-matrix
                                 box transform translate
                                 (individual-transform-functions (sref style +rotate+)
                                                                 (sref style +scale+)))
                                (m4 1 0 0 (- ox)  0 1 0 (- oy)  0 0 1 (- oz)  0 0 0 1)))))
        (multiple-value-bind (distance px py) (box-perspective box)
          (when distance
            (setf m (m4-mul (m4 1 0 0 px  0 1 0 py  0 0 1 0  0 0 0 1)
                            (m4-mul (m4 1 0 0 0  0 1 0 0  0 0 1 0  0 0 (/ -1d0 distance) 1)
                                    (m4-mul (m4 1 0 0 (- px)  0 1 0 (- py)  0 0 1 0  0 0 0 1)
                                            m))))))
        (values m ox oy)))))

(defun box-backface-hidden-p (box)
  "True when BOX has backface-visibility: hidden and its transform turns
its back to the viewer: it is not drawn (nor hit)."
  (let ((m (and (box-style box) (eq (sref (box-style box) +backface-visibility+) :hidden)
                (not (member (box-kind box) '(:text :marker :inline :viewport)))
                ;; (in a 3D space: turned by all the transforms together)
                (if (box-in-3d-context-p box)
                    (box-accumulated-3d box)
                    (box-own-transform-3d box)))))
    (and m
         (let ((det (m4-determinant m)))
           (and (> (abs det) 1d-12)
                ;; the z of the inverse's z axis
                (minusp (/ (m4-minor m 2 2) det)))))))

(defun h3-apply (h x y)
  "The point X, Y through the 3x3 matrix H (a row-major vector of 9): x y,
and the w it was divided by.  (A point behind the viewer, w <= 0, is
taken without the division.)"
  (let ((q (+ (* (svref h 6) x) (* (svref h 7) y) (svref h 8))))
    (when (< q 1d-6) (setf q 1d0))
    (values (/ (+ (* (svref h 0) x) (* (svref h 1) y) (svref h 2)) q)
            (/ (+ (* (svref h 3) x) (* (svref h 4) y) (svref h 5)) q)
            q)))

(defun h3-mul (g h)
  "The 3x3 matrix G H."
  (let ((r (make-array 9 :initial-element 0d0)))
    (dotimes (i 3 r)
      (dotimes (j 3)
        (let ((sum 0d0))
          (dotimes (k 3) (incf sum (* (svref g (+ (* i 3) k)) (svref h (+ (* k 3) j)))))
          (setf (svref r (+ (* i 3) j)) sum))))))

(defun h3-inverse (h)
  "The inverse of the 3x3 matrix H, or NIL when it has none."
  (flet ((e (i) (svref h i)))
    (let* ((c0 (- (* (e 4) (e 8)) (* (e 5) (e 7))))
           (c1 (- (* (e 5) (e 6)) (* (e 3) (e 8))))
           (c2 (- (* (e 3) (e 7)) (* (e 4) (e 6))))
           (det (+ (* (e 0) c0) (* (e 1) c1) (* (e 2) c2))))
      (unless (< (abs det) 1d-12)
        (map 'vector (lambda (v) (/ v det))
             (list c0 (- (* (e 2) (e 7)) (* (e 1) (e 8))) (- (* (e 1) (e 5)) (* (e 2) (e 4)))
                   c1 (- (* (e 0) (e 8)) (* (e 2) (e 6))) (- (* (e 2) (e 3)) (* (e 0) (e 5)))
                   c2 (- (* (e 1) (e 6)) (* (e 0) (e 7))) (- (* (e 0) (e 4)) (* (e 1) (e 3)))))))))

(defun h3-translation (dx dy)
  (vector 1d0 0d0 (coerce dx 'double-float) 0d0 1d0 (coerce dy 'double-float) 0d0 0d0 1d0))

(defun box-homography (box)
  "The 3x3 matrix (a row-major vector of 9) that takes a point of BOX
(from the corner of its border box) to where its transform draws it in
the plane (from where that corner was before the layout moved it by the
translation), or NIL when it has no transform."
  (let ((m (box-transform-3d box)))
    (when m
      ;; (the points of BOX have z 0; the z they get is not seen)
      (map 'vector (lambda (i) (svref m i)) '(0 1 3 4 5 7 12 13 15)))))

(defun box-paint-homography (box)
  "When the transform of BOX is seen through a perspective, so that it
does not keep the lines parallel, or BOX is in a 3D space: its 3x3 matrix in BOX's coordinates as
it is laid out (the corner of its border box at 0, 0, moved by the
translation).  BOX is painted and hit through it.  Else NIL."
  (let ((style (box-style box)))
    (when (and style (transformed-style-p style)
               (not (member (box-kind box) '(:text :marker :inline :viewport))))
      (let ((h (box-homography box)))
        (when (and h (or (> (abs (svref h 6)) 1d-9) (> (abs (svref h 7)) 1d-9)
                         ;; (in a 3D space, where the translation that the
                         ;; layout takes out depends on the containing blocks)
                         (box-in-3d-context-p box)))
          (let ((shift (getf (box-plist box) :transform-shift)))
            (if shift
                (h3-mul (h3-translation (- (car shift)) (- (cdr shift))) h)
                h)))))))

(defun box-page-homography (box x y)
  "BOX-PAINT-HOMOGRAPHY of BOX, for the coordinates in which its border box
is at X, Y; or NIL."
  (let ((h (box-paint-homography box)))
    (when h
      (h3-mul (h3-translation x y) (h3-mul h (h3-translation (- x) (- y)))))))

(defun box-transformed-point (box bx by x y)
  "Where the transform of BOX (border box at BX, BY: moved by its
translation) takes the point X, Y, in three dimensions: not flattened as
BOX-TRANSFORM-MATRIX is."
  (let ((h (box-homography box))
        (shift (getf (box-plist box) :transform-shift)))
    (if (null h)
        (values x y)
        ;; (H acts on BOX's coordinates from where it was before the move)
        (multiple-value-bind (px py) (h3-apply h (- x bx) (- y by))
          (values (+ (- bx (if shift (car shift) 0d0)) px)
                  (+ (- by (if shift (cdr shift) 0d0)) py))))))

(defun box-transform-matrix (box)
  "The matrix a b c d e f of the translate and transform properties of BOX
(as in the CSS matrix() function), or NIL when it has none.  It acts
about transform-origin.  A transform in three dimensions, and the
perspective of the containing block, are flattened to the plane: the
matrix of the plane closest to where they take the corners of BOX."
  (multiple-value-bind (m ox oy) (box-transform-3d box)
    (when m
      (let ((w (if (> (box-width box) 1d-9) (box-width box) 1d0))
             (h (if (> (box-height box) 1d-9) (box-height box) 1d0))
             (points '()))
        (dolist (corner (list (cons 0d0 0d0) (cons w 0d0) (cons 0d0 h) (cons w h)))
          (multiple-value-bind (x y z q) (m4-apply m (car corner) (cdr corner) 0d0)
            (declare (ignore z))
            ;; (a corner behind the viewer: seen without the perspective)
            (when (< q 1d-6) (setf q 1d0))
            (push (cons (/ x q) (/ y q)) points)))
        (destructuring-bind (p11 p01 p10 p00) points
          ;; least squares over the four corners (exact for a matrix of the plane)
          (let* ((a (/ (- (+ (car p10) (car p11)) (car p00) (car p01)) (* 2 w)))
                 (b (/ (- (+ (cdr p10) (cdr p11)) (cdr p00) (cdr p01)) (* 2 w)))
                 (c (/ (- (+ (car p01) (car p11)) (car p00) (car p10)) (* 2 h)))
                 (d (/ (- (+ (cdr p01) (cdr p11)) (cdr p00) (cdr p10)) (* 2 h)))
                 ;; the center goes to the mean of the corners
                 (mx (/ (+ (car p00) (car p01) (car p10) (car p11)) 4))
                 (my (/ (+ (cdr p00) (cdr p01) (cdr p10) (cdr p11)) 4))
                 (kx (- mx (* a (/ w 2)) (* c (/ h 2))))
                 (ky (- my (* b (/ w 2)) (* d (/ h 2)))))
            ;; p -> k + L p, as o + L (p - o) + (e, f)
            (values a b c d
                    (- (+ kx (* a ox) (* c oy)) ox)
                    (- (+ ky (* b ox) (* d oy)) oy))))))))

(defun box-paint-transform (box)
  "When the transform of BOX does more than move it: the matrix a b c d
of what is left (scaling, rotation, skew), and the point ox, oy of its
border box that stays in place (transform-origin).  Else NIL."
  (let ((style (box-style box)))
    (when (and style
               (transformed-style-p style)
               (not (member (box-kind box) '(:text :marker :inline :viewport))))
      (multiple-value-bind (a b c d) (box-transform-matrix box)
        (when (and a (not (and (< (abs (- a 1d0)) 1d-9) (< (abs b) 1d-9)
                               (< (abs c) 1d-9) (< (abs (- d 1d0)) 1d-9))))
          (let ((origin (sref style +transform-origin+)))
            (values a b c d
                    (or (and (origin-x origin) (resolve-lp (origin-x origin) (box-width box) nil))
                        (/ (box-width box) 2))
                    (or (and (origin-y origin) (resolve-lp (origin-y origin) (box-height box) nil))
                        (/ (box-height box) 2)))))))))

(defun raw-none-p (value)
  "True when VALUE (a :raw property) is none."
  (or (member value '(:none nil))
      (and (consp value) (eq (car value) :raw) (= (length value) 2)
           (eq (handler-case (value-keyword (second value)) (error () nil)) :none))))
