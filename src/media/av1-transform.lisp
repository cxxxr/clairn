;;;; AV1 dequantization, reconstruction and the inverse transforms
;;;; (sections 7.12.2, 7.12.3 and 7.13 of the specification).
;;;;
;;;; The 1D transforms work in place on an array T (here a simple-vector of
;;;; 64 integers passed as TT).  B and H of 7.13.2.1 are BUTTERFLY and
;;;; HADAMARD.  The 2D transform (7.13.3) takes its inputs as arguments so
;;;; that it can be used and tested alone; RECONSTRUCT (7.12.3) reads the
;;;; state variables and calls it with Dequant and Residual.

(defpackage :clairn/media/av1-transform
  (:use :cl :clairn/util)
  (:import-from :clairn/media/av1-common #:round2 #:clip3 #:clip1)
  (:import-from :clairn/media/av1-state
                #:*bit-depth* #:*curr-frame* #:*quant* #:*dequant* #:*residual*
                #:*plane-tx-type* #:*lossless* #:*using-qmatrix* #:*seg-qm-level*
                #:*segment-id* #:*segmentation-enabled* #:*feature-enabled*
                #:*feature-data* #:*base-q-idx* #:*delta-q-present*
                #:*current-q-index* #:*delta-qy-dc* #:*delta-qu-dc* #:*delta-qv-dc*
                #:*delta-qu-ac* #:*delta-qv-ac*)
  (:import-from :clairn/media/av1-tables-data
                #:*dc-qlookup* #:*ac-qlookup* #:*cos128-lookup*
                #:*transform-row-shift* #:*tx-width-log2* #:*tx-height-log2*
                #:*qm-offset* #:*quantizer-matrix* #:+seg-lvl-alt-q+
                #:+sinpi-1-9+ #:+sinpi-2-9+ #:+sinpi-3-9+ #:+sinpi-4-9+
                #:+dct-dct+ #:+adst-dct+ #:+dct-adst+ #:+adst-adst+
                #:+flipadst-dct+ #:+dct-flipadst+ #:+flipadst-flipadst+
                #:+adst-flipadst+ #:+flipadst-adst+ #:+idtx+
                #:+v-dct+ #:+h-dct+ #:+v-adst+ #:+h-adst+
                #:+v-flipadst+ #:+h-flipadst+
                #:+tx-32x32+ #:+tx-16x32+ #:+tx-32x16+ #:+tx-16x64+ #:+tx-64x16+
                #:+tx-64x64+ #:+tx-32x64+ #:+tx-64x32+)
  (:export #:dc-q #:ac-q #:get-qidx #:get-dc-quant #:get-ac-quant
           #:seg-feature-active-idx #:reconstruct
           #:inverse-transform-2d #:make-dequant-array #:make-residual-array
           #:brev #:cos128 #:sin128 #:inverse-dct #:inverse-adst
           #:inverse-wht #:inverse-identity))
(in-package :clairn/media/av1-transform)

(declaim (inline flag))
(defun flag (x)
  "True when the spec's flag X (0/1, or nil/t) is set."
  (and x (not (eql x 0))))

;;; ---- 7.12.2 Dequantization functions

(defun dc-q (b)
  (aref *dc-qlookup* (ash (- *bit-depth* 8) -1) (clip3 0 255 b)))

(defun ac-q (b)
  (aref *ac-qlookup* (ash (- *bit-depth* 8) -1) (clip3 0 255 b)))

(defun seg-feature-active-idx (idx feature)
  "seg_feature_active_idx of 5.9.x: segmentation_enabled && FeatureEnabled[idx][feature]."
  (and (flag *segmentation-enabled*)
       (flag (aref *feature-enabled* idx feature))))

(defun get-qidx (ignore-delta-q segment-id)
  "get_qindex( ignoreDeltaQ, segmentId ) of 7.12.2."
  (let ((use-delta (and (not (flag ignore-delta-q)) (flag *delta-q-present*))))
    (cond ((seg-feature-active-idx segment-id +seg-lvl-alt-q+)
           (let* ((data (aref *feature-data* segment-id +seg-lvl-alt-q+))
                  (qindex (+ *base-q-idx* data)))
             (when use-delta
               (setf qindex (+ *current-q-index* data)))
             (clip3 0 255 qindex)))
          (use-delta *current-q-index*)
          (t *base-q-idx*))))

(defun get-dc-quant (plane)
  (dc-q (+ (get-qidx 0 *segment-id*)
           (case plane (0 *delta-qy-dc*) (1 *delta-qu-dc*) (t *delta-qv-dc*)))))

(defun get-ac-quant (plane)
  (ac-q (+ (get-qidx 0 *segment-id*)
           (case plane (0 0) (1 *delta-qu-ac*) (t *delta-qv-ac*)))))

;;; ---- 7.13.2.1 Butterfly functions

(defun brev (num-bits x)
  (let ((r 0))
    (dotimes (i num-bits r)
      (setf r (+ r (ash (logand (ash x (- i)) 1) (- num-bits 1 i)))))))

(defun cos128 (angle)
  (let ((angle2 (logand angle 255)))
    (cond ((<= angle2 64) (aref *cos128-lookup* angle2))
          ((<= angle2 128) (- (aref *cos128-lookup* (- 128 angle2))))
          ((<= angle2 192) (- (aref *cos128-lookup* (- angle2 128))))
          (t (aref *cos128-lookup* (- 256 angle2))))))

(defun sin128 (angle)
  (cos128 (- angle 64)))

(defun butterfly (tt a b angle flip)
  "B( a, b, angle, flip, r ); r only bounds conformant values."
  (let* ((ta (svref tt a)) (tb (svref tt b))
         (c (cos128 angle)) (s (sin128 angle))
         (x (- (* ta c) (* tb s)))
         (y (+ (* ta s) (* tb c))))
    (if (eql flip 0)
        (setf (svref tt a) (round2 x 12) (svref tt b) (round2 y 12))
        (setf (svref tt a) (round2 y 12) (svref tt b) (round2 x 12)))))

(defun hadamard (tt a b flip r)
  "H( a, b, flip, r )."
  (if (eql flip 0)
      (let ((x (svref tt a)) (y (svref tt b))
             (lo (- (ash 1 (- r 1)))) (hi (1- (ash 1 (- r 1)))))
        (setf (svref tt a) (clip3 lo hi (+ x y))
              (svref tt b) (clip3 lo hi (- x y))))
      (hadamard tt b a 0 r)))

;;; ---- 7.13.2.2 / 7.13.2.3 Inverse DCT

(defun inverse-dct-array-permutation (tt n)
  (let ((copy (copy-seq tt)))
    (dotimes (i (ash 1 n))
      (setf (svref tt i) (svref copy (brev n i))))))

(defun inverse-dct (tt n r)
  "The inverse DCT process of 7.13.2.3 on T of length 2^n, 2 <= n <= 6."
  (macrolet ((for ((var count) &body body)
               `(loop for ,var of-type fixnum from 0 below ,count do (progn ,@body))))
    (inverse-dct-array-permutation tt n)
    (when (= n 6)
      (for (i 16) (butterfly tt (+ 32 i) (- 63 i) (- 63 (* 4 (brev 4 i))) 0)))
    (when (>= n 5)
      (for (i 8) (butterfly tt (+ 16 i) (- 31 i) (+ 6 (ash (brev 3 (- 7 i)) 3)) 0)))
    (when (= n 6)
      (for (i 16) (hadamard tt (+ 32 (* i 2)) (+ 33 (* i 2)) (logand i 1) r)))
    (when (>= n 4)
      (for (i 4) (butterfly tt (+ 8 i) (- 15 i) (+ 12 (ash (brev 2 (- 3 i)) 4)) 0)))
    (when (>= n 5)
      (for (i 8) (hadamard tt (+ 16 (* 2 i)) (+ 17 (* 2 i)) (logand i 1) r)))
    (when (= n 6)
      (for (i 4)
        (for (j 2)
          (butterfly tt (- 62 (* i 4) j) (+ 33 (* i 4) j)
                     (+ (- 60 (* 16 (brev 2 i))) (* 64 j)) 1))))
    (when (>= n 3)
      (for (i 2) (butterfly tt (+ 4 i) (- 7 i) (- 56 (* 32 i)) 0)))
    (when (>= n 4)
      (for (i 4) (hadamard tt (+ 8 (* 2 i)) (+ 9 (* 2 i)) (logand i 1) r)))
    (when (>= n 5)
      (for (i 2)
        (for (j 2)
          (butterfly tt (- 30 (* 4 i) j) (+ 17 (* 4 i) j)
                     (+ 24 (ash j 6) (ash (- 1 i) 5)) 1))))
    (when (= n 6)
      (for (i 8)
        (for (j 2) (hadamard tt (+ 32 (* i 4) j) (- (+ 35 (* i 4)) j) (logand i 1) r))))
    (for (i 2) (butterfly tt (* 2 i) (+ (* 2 i) 1) (+ 32 (* 16 i)) (- 1 i)))
    (when (>= n 3)
      (for (i 2) (hadamard tt (+ 4 (* 2 i)) (+ 5 (* 2 i)) i r)))
    (when (>= n 4)
      (for (i 2) (butterfly tt (- 14 i) (+ 9 i) (+ 48 (* 64 i)) 1)))
    (when (>= n 5)
      (for (i 4)
        (for (j 2) (hadamard tt (+ 16 (* 4 i) j) (- (+ 19 (* 4 i)) j) (logand i 1) r))))
    (when (= n 6)
      (for (i 2)
        (for (j 4)
          (butterfly tt (- 61 (* i 8) j) (+ 34 (* i 8) j)
                     (+ (- 56 (* i 32)) (* (ash j -1) 64)) 1))))
    (for (i 2) (hadamard tt i (- 3 i) 0 r))
    (when (>= n 3)
      (butterfly tt 6 5 32 1))
    (when (>= n 4)
      (for (i 2)
        (for (j 2) (hadamard tt (+ 8 (* 4 i) j) (- (+ 11 (* 4 i)) j) i r))))
    (when (>= n 5)
      (for (i 4) (butterfly tt (- 29 i) (+ 18 i) (+ 48 (* (ash i -1) 64)) 1)))
    (when (= n 6)
      (for (i 4)
        (for (j 4) (hadamard tt (+ 32 (* 8 i) j) (- (+ 39 (* 8 i)) j) (logand i 1) r))))
    (when (>= n 3)
      (for (i 4) (hadamard tt i (- 7 i) 0 r)))
    (when (>= n 4)
      (for (i 2) (butterfly tt (- 13 i) (+ 10 i) 32 1)))
    (when (>= n 5)
      (for (i 2)
        (for (j 4) (hadamard tt (+ 16 (* i 8) j) (- (+ 23 (* i 8)) j) i r))))
    (when (= n 6)
      (for (i 8) (butterfly tt (- 59 i) (+ 36 i) (if (< i 4) 48 112) 1)))
    (when (>= n 4)
      (for (i 8) (hadamard tt i (- 15 i) 0 r)))
    (when (>= n 5)
      (for (i 4) (butterfly tt (- 27 i) (+ 20 i) 32 1)))
    (when (= n 6)
      (for (i 8)
        (hadamard tt (+ 32 i) (- 47 i) 0 r)
        (hadamard tt (+ 48 i) (- 63 i) 1 r)))
    (when (>= n 5)
      (for (i 16) (hadamard tt i (- 31 i) 0 r)))
    (when (= n 6)
      (for (i 8) (butterfly tt (- 55 i) (+ 40 i) 32 1)))
    (when (= n 6)
      (for (i 32) (hadamard tt i (- 63 i) 0 r)))))

;;; ---- 7.13.2.4 - 7.13.2.9 Inverse ADST

(defun inverse-adst-input-array-permutation (tt n)
  (let ((n0 (ash 1 n)) (copy (copy-seq tt)))
    (dotimes (i n0)
      (setf (svref tt i)
            (svref copy (if (oddp i) (- i 1) (- n0 i 1)))))))

(defun inverse-adst-output-array-permutation (tt n)
  (let ((n0 (ash 1 n)) (copy (copy-seq tt)))
    (dotimes (i n0)
      (let* ((a (logand (ash i -3) 1))
             (b (logxor (logand (ash i -2) 1) (logand (ash i -3) 1)))
             (c (logxor (logand (ash i -1) 1) (logand (ash i -2) 1)))
             (d (logxor (logand i 1) (logand (ash i -1) 1)))
             (idx (ash (logior (ash d 3) (ash c 2) (ash b 1) a) (- (- 4 n)))))
        (setf (svref tt i)
              (if (oddp i) (- (svref copy idx)) (svref copy idx)))))))

(defun inverse-adst4 (tt)
  (let* ((t0 (svref tt 0)) (t1 (svref tt 1)) (t2 (svref tt 2)) (t3 (svref tt 3))
         (s0 (* +sinpi-1-9+ t0))
         (s1 (* +sinpi-2-9+ t0))
         (s2 (* +sinpi-3-9+ t1))
         (s3 (* +sinpi-4-9+ t2))
         (s4 (* +sinpi-1-9+ t2))
         (s5 (* +sinpi-2-9+ t3))
         (s6 (* +sinpi-4-9+ t3))
         (a7 (- t0 t2))
         (b7 (+ a7 t3)))
    (setf s0 (+ s0 s3)
          s1 (- s1 s4)
          s3 s2
          s2 (* +sinpi-3-9+ b7))
    (setf s0 (+ s0 s5)
          s1 (- s1 s6))
    (let ((x0 (+ s0 s3))
           (x1 (+ s1 s3))
           (x2 s2)
           (x3 (- (+ s0 s1) s3)))
      (setf (svref tt 0) (round2 x0 12)
            (svref tt 1) (round2 x1 12)
            (svref tt 2) (round2 x2 12)
            (svref tt 3) (round2 x3 12)))))

(defun inverse-adst8 (tt r)
  (inverse-adst-input-array-permutation tt 3)
  (dotimes (i 4) (butterfly tt (* 2 i) (+ (* 2 i) 1) (- 60 (* 16 i)) 1))
  (dotimes (i 4) (hadamard tt i (+ 4 i) 0 r))
  (dotimes (i 2) (butterfly tt (+ 4 (* 3 i)) (+ 5 i) (- 48 (* 32 i)) 1))
  (dotimes (i 2)
    (dotimes (j 2) (hadamard tt (+ (* 4 j) i) (+ 2 (* 4 j) i) 0 r)))
  (dotimes (i 2) (butterfly tt (+ 2 (* 4 i)) (+ 3 (* 4 i)) 32 1))
  (inverse-adst-output-array-permutation tt 3))

(defun inverse-adst16 (tt r)
  (inverse-adst-input-array-permutation tt 4)
  (dotimes (i 8) (butterfly tt (* 2 i) (+ (* 2 i) 1) (- 62 (* 8 i)) 1))
  (dotimes (i 8) (hadamard tt i (+ 8 i) 0 r))
  (dotimes (i 2)
    (butterfly tt (+ 8 (* 2 i)) (+ 9 (* 2 i)) (- 56 (* 32 i)) 1)
    (butterfly tt (+ 13 (* 2 i)) (+ 12 (* 2 i)) (+ 8 (* 32 i)) 1))
  (dotimes (i 4)
    (dotimes (j 2) (hadamard tt (+ (* 8 j) i) (+ 4 (* 8 j) i) 0 r)))
  (dotimes (i 2)
    (dotimes (j 2)
      (butterfly tt (+ 4 (* 8 j) (* 3 i)) (+ 5 (* 8 j) i) (- 48 (* 32 i)) 1)))
  (dotimes (i 2)
    (dotimes (j 4) (hadamard tt (+ (* 4 j) i) (+ 2 (* 4 j) i) 0 r)))
  (dotimes (i 4) (butterfly tt (+ 2 (* 4 i)) (+ 3 (* 4 i)) 32 1))
  (inverse-adst-output-array-permutation tt 4))

(defun inverse-adst (tt n r)
  (case n
    (2 (inverse-adst4 tt))
    (3 (inverse-adst8 tt r))
    (t (inverse-adst16 tt r))))

;;; ---- 7.13.2.10 Inverse Walsh-Hadamard transform

(defun inverse-wht (tt shift)
  (let ((a (ash (svref tt 0) (- shift)))
         (c (ash (svref tt 1) (- shift)))
         (d (ash (svref tt 2) (- shift)))
         (b (ash (svref tt 3) (- shift)))
         (e 0))
    (incf a c)
    (decf d b)
    (setf e (ash (- a d) -1))
    (setf b (- e b))
    (setf c (- e c))
    (decf a b)
    (incf d c)
    (setf (svref tt 0) a (svref tt 1) b (svref tt 2) c (svref tt 3) d)))

;;; ---- 7.13.2.11 - 7.13.2.15 Inverse identity transforms

(defun inverse-identity (tt n)
  (dotimes (i (ash 1 n))
    (setf (svref tt i)
          (case n
            (2 (round2 (* (svref tt i) 5793) 12))
            (3 (* (svref tt i) 2))
            (4 (round2 (* (svref tt i) 11586) 12))
            (t (* (svref tt i) 4))))))

;;; ---- 7.13.3 2D inverse transform

(defun make-dequant-array ()
  "Dequant[ 32 ][ 32 ]."
  (make-array '(32 32) :initial-element 0))

(defun make-residual-array ()
  "Residual[ 64 ][ 64 ]."
  (make-array '(64 64) :initial-element 0))

(defun row-dct-p (tx-type)
  (member tx-type (list +dct-dct+ +adst-dct+ +flipadst-dct+ +h-dct+)))

(defun row-adst-p (tx-type)
  (member tx-type (list +dct-adst+ +adst-adst+ +dct-flipadst+ +flipadst-flipadst+
                     +adst-flipadst+ +flipadst-adst+ +h-adst+ +h-flipadst+)))

(defun col-dct-p (tx-type)
  (member tx-type (list +dct-dct+ +dct-adst+ +dct-flipadst+ +v-dct+)))

(defun col-adst-p (tx-type)
  (member tx-type (list +adst-dct+ +adst-adst+ +flipadst-dct+ +flipadst-flipadst+
                     +adst-flipadst+ +flipadst-adst+ +v-adst+ +v-flipadst+)))

(defun inverse-transform-2d (tx-sz plane-tx-type lossless bit-depth dequant residual)
  "The 2D inverse transform process of 7.13.3.  Reads DEQUANT (at least
32x32, indexed (i j)) and writes RESIDUAL (at least 64x64, indexed (i j))."
  (let* ((lossless (flag lossless))
         (log2w (aref *tx-width-log2* tx-sz))
         (log2h (aref *tx-height-log2* tx-sz))
         (w (ash 1 log2w))
         (h (ash 1 log2h))
         (row-shift (if lossless 0 (aref *transform-row-shift* tx-sz)))
         (col-shift (if lossless 0 4))
         (row-clamp-range (+ bit-depth 8))
         (col-clamp-range (max (+ bit-depth 6) 16))
         (tt (make-array 64 :initial-element 0)))
    (declare (type fixnum log2w log2h w h))
    ;; Row transforms.
    (dotimes (i h)
      (dotimes (j w)
        (setf (svref tt j) (if (and (< i 32) (< j 32)) (aref dequant i j) 0)))
      (when (= (abs (- log2w log2h)) 1)
        (dotimes (j w)
          (setf (svref tt j) (round2 (* (svref tt j) 2896) 12))))
      (cond (lossless (inverse-wht tt 2))
            ((row-dct-p plane-tx-type) (inverse-dct tt log2w row-clamp-range))
            ((row-adst-p plane-tx-type) (inverse-adst tt log2w row-clamp-range))
            (t (inverse-identity tt log2w)))
      (dotimes (j w)
        (setf (aref residual i j) (round2 (svref tt j) row-shift))))
    ;; Intermediate clamping.
    (let ((lo (- (ash 1 (- col-clamp-range 1))))
          (hi (1- (ash 1 (- col-clamp-range 1)))))
      (dotimes (i h)
        (dotimes (j w)
          (setf (aref residual i j) (clip3 lo hi (aref residual i j))))))
    ;; Column transforms.
    (dotimes (j w)
      (dotimes (i h)
        (setf (svref tt i) (aref residual i j)))
      (cond (lossless (inverse-wht tt 0))
            ((col-dct-p plane-tx-type) (inverse-dct tt log2h col-clamp-range))
            ((col-adst-p plane-tx-type) (inverse-adst tt log2h col-clamp-range))
            (t (inverse-identity tt log2h)))
      (dotimes (i h)
        (setf (aref residual i j) (round2 (svref tt i) col-shift))))
    residual))

;;; ---- 7.12.3 Reconstruct process

(defun reconstruct (plane x y tx-sz)
  "Dequantizes Quant, inverse transforms it into Residual and adds it to
CurrFrame[ plane ] at (x, y)."
  (unless (and *dequant* (>= (array-dimension *dequant* 0) 32))
    (setf *dequant* (make-dequant-array)))
  (unless (and *residual* (>= (array-dimension *residual* 0) 64))
    (setf *residual* (make-residual-array)))
  (let* ((dq-denom (cond ((member tx-sz (list +tx-32x32+ +tx-16x32+ +tx-32x16+
                                              +tx-16x64+ +tx-64x16+))
                          2)
                         ((member tx-sz (list +tx-64x64+ +tx-32x64+ +tx-64x32+)) 4)
                         (t 1)))
         (log2w (aref *tx-width-log2* tx-sz))
         (log2h (aref *tx-height-log2* tx-sz))
         (w (ash 1 log2w))
         (h (ash 1 log2h))
         (tw (min 32 w))
         (th (min 32 h))
         (tx-type *plane-tx-type*)
         (flip-ud (member tx-type (list +flipadst-dct+ +flipadst-adst+ +v-flipadst+
                                     +flipadst-flipadst+)))
         (flip-lr (member tx-type (list +dct-flipadst+ +adst-flipadst+ +h-flipadst+
                                     +flipadst-flipadst+)))
         (dc-quant (get-dc-quant plane))
         (ac-quant (get-ac-quant plane))
         (qm-level (if (and (flag *using-qmatrix*) (< tx-type +idtx+))
                       (aref *seg-qm-level* plane *segment-id*)
                       15))
         (qm-offset (aref *qm-offset* tx-sz))
         (limit (ash 1 (+ 7 *bit-depth*)))
         (dequant *dequant*)
         (residual *residual*)
         (quant *quant*)
         (frame (aref *curr-frame* plane)))
    (declare (type fixnum log2w log2h w h tw th))
    ;; Step 1: dequantization.
    (dotimes (i th)
      (dotimes (j tw)
        (let* ((q (if (and (= i 0) (= j 0)) dc-quant ac-quant))
               (q2 (if (< qm-level 15)
                       (round2 (* q (aref *quantizer-matrix* qm-level (if (> plane 0) 1 0)
                                          (+ qm-offset (* i tw) j)))
                               5)
                       q))
               (dq (* (aref quant (+ (* i tw) j)) q2))
               (dq2 (let ((m (truncate (logand (abs dq) #xFFFFFF) dq-denom)))
                      (if (< dq 0) (- m) m))))
          (setf (aref dequant i j) (clip3 (- limit) (1- limit) dq2)))))
    ;; Step 2: inverse transform.
    (inverse-transform-2d tx-sz tx-type *lossless* *bit-depth* dequant residual)
    ;; Step 3: add the residual.
    (dotimes (i h)
      (dotimes (j w)
        (let ((xx (if flip-lr (- w j 1) j))
              (yy (if flip-ud (- h i 1) i)))
          (setf (aref frame (+ y yy) (+ x xx))
                (clip1 (+ (aref frame (+ y yy) (+ x xx)) (aref residual i j)))))))))
