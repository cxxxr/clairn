;;;; AV1 dequantization and inverse transforms: results computed by hand
;;;; (DC-only blocks are flat, the WHT and identity scales) and the 1D
;;;; transforms compared with their floating-point definitions.

(defpackage :clairn-tests/media/av1-transform
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/media/av1-transform
                #:inverse-transform-2d #:make-dequant-array #:make-residual-array
                #:inverse-dct #:inverse-adst #:reconstruct #:dc-q #:ac-q #:get-qidx)
  (:import-from :clairn/media/av1-common #:make-frame-planes)
  (:import-from :clairn/media/av1-state
                #:*bit-depth* #:*curr-frame* #:*quant* #:*plane-tx-type* #:*lossless*
                #:*using-qmatrix* #:*seg-qm-level* #:*segment-id*
                #:*segmentation-enabled* #:*feature-enabled* #:*feature-data*
                #:*base-q-idx* #:*delta-q-present* #:*current-q-index*
                #:*delta-qy-dc* #:*delta-qu-dc* #:*delta-qv-dc* #:*delta-qu-ac*
                #:*delta-qv-ac*)
  (:import-from :clairn/media/av1-tables-data
                #:+tx-4x4+ #:+tx-8x8+ #:+tx-16x16+ #:+tx-32x32+ #:+tx-64x64+
                #:+tx-8x4+ #:+dct-dct+ #:+adst-adst+ #:+flipadst-flipadst+
                #:+flipadst-dct+ #:+dct-flipadst+ #:+idtx+
                #:+adst-dct+ #:+dct-adst+))

(in-package :clairn-tests/media/av1-transform)

(defun transform-dc (tx-sz type lossless dc)
  "The residual of a block whose only coefficient is DC."
  (let ((dequant (make-dequant-array)))
    (setf (aref dequant 0 0) dc)
    (inverse-transform-2d tx-sz type lossless 8 dequant (make-residual-array))))

(defun flat-p (residual w h value)
  (dotimes (i h t)
    (dotimes (j w)
      (unless (= (aref residual i j) value)
        (return-from flat-p nil)))))

(deftest av1-dct-dc-only-is-flat
  ;; DC 1024: rows give 1024*2896/4096 = 724, shifted by Transform_Row_Shift,
  ;; columns multiply by 2896/4096 again and shift by 4.
  (is (flat-p (transform-dc +tx-4x4+ +dct-dct+ 0 1024) 4 4 32))
  (is (flat-p (transform-dc +tx-8x8+ +dct-dct+ 0 1024) 8 8 16))
  (is (flat-p (transform-dc +tx-16x16+ +dct-dct+ 0 1024) 16 16 8))
  ;; 32x32: row shift 2 (181), column 128, then 8.
  (is (flat-p (transform-dc +tx-32x32+ +dct-dct+ 0 1024) 32 32 8))
  (is (flat-p (transform-dc +tx-64x64+ +dct-dct+ 0 1024) 64 64 8)))

(deftest av1-wht-dc-only
  ;; Rows: 32 >> 2 = 8 gives (4 4 4 4); columns give 2 everywhere.
  (is (flat-p (transform-dc +tx-4x4+ +dct-dct+ 1 32) 4 4 2)))

(deftest av1-identity-scales
  ;; 4: x 5793/4096 twice, then >> 4.
  (let ((r (transform-dc +tx-4x4+ +idtx+ 0 4096)))
    (is-equal 512 (aref r 0 0))
    (is-equal 0 (aref r 0 1))
    (is-equal 0 (aref r 1 0)))
  ;; 8: x2, row shift 1, x2, >> 4.
  (let ((r (transform-dc +tx-8x8+ +idtx+ 0 64)))
    (is-equal 8 (aref r 0 0))
    (is-equal 0 (aref r 7 7)))
  ;; 16: x 11586/4096 twice, row shift 2, >> 4: 4096 -> 11586 -> 2897 -> 8194 -> 512.
  (is-equal 512 (aref (transform-dc +tx-16x16+ +idtx+ 0 4096) 0 0))
  ;; 32: x4, row shift 2, x4, >> 4.
  (is-equal 16 (aref (transform-dc +tx-32x32+ +idtx+ 0 64) 0 0)))

(deftest av1-rectangular-scale
  ;; 8x4: the rows are scaled by 2896/4096 first; row shift 0.
  ;; 1024 -> 724 -> 512 (row DCT) -> 362 (column DCT) -> 23.
  (is (flat-p (transform-dc +tx-8x4+ +dct-dct+ 0 1024) 8 4 23)))

(defun reference-idct (in n)
  (let ((size (ash 1 n)))
    (loop for i below size
          collect (loop for k below size
                        sum (* (aref in k) (if (= k 0) (/ 1 (sqrt 2d0)) 1)
                               (cos (/ (* pi (+ (* 2 i) 1) k) (* 2 size))))))))

(defun reference-iadst (in n)
  (let ((size (ash 1 n)))
    (loop for i below size
          collect (loop for k below size
                        sum (* (aref in k)
                               (sin (/ (* pi (+ (* 2 i) 1) (+ (* 2 k) 1)) (* 4 size))))))))

(defun close-to-reference-p (fn reference n)
  (let ((state (make-random-state nil)))
    (loop repeat 20
          always (let* ((size (ash 1 n))
                        (in (make-array size))
                        (tt (make-array 64 :initial-element 0)))
                   (dotimes (k size)
                     (setf (aref in k) (- (random 2000 state) 1000)
                           (svref tt k) (aref in k)))
                   (funcall fn tt n 24)
                   (loop for got across (subseq tt 0 size)
                         for want in (funcall reference in n)
                         always (<= (abs (- got want)) (* 2 n)))))))

(deftest av1-dct-matches-definition
  (dolist (n '(2 3 4 5 6))
    (is (close-to-reference-p #'inverse-dct #'reference-idct n))))

(deftest av1-adst-matches-definition
  (dolist (n '(3 4))
    (is (close-to-reference-p #'inverse-adst #'reference-iadst n))))

(defun set-plain-quantizer ()
  (setf *bit-depth* 8 *lossless* 0 *using-qmatrix* 0 *segment-id* 0
        *segmentation-enabled* 0 *delta-q-present* 0 *base-q-idx* 0
        *current-q-index* 0 *delta-qy-dc* 0 *delta-qu-dc* 0 *delta-qv-dc* 0
        *delta-qu-ac* 0 *delta-qv-ac* 0
        *feature-enabled* (make-array '(8 8) :initial-element 0)
        *feature-data* (make-array '(8 8) :initial-element 0)
        *seg-qm-level* (make-array '(3 8) :initial-element 15)))

(deftest av1-quantizer-index
  (let ((*bit-depth* 8) (*segment-id* 0) (*segmentation-enabled* 1)
        (*feature-enabled* (make-array '(8 8) :initial-element 0))
        (*feature-data* (make-array '(8 8) :initial-element 0))
        (*base-q-idx* 100) (*delta-q-present* 1) (*current-q-index* 120))
    (is-equal 120 (get-qidx 0 0))
    (is-equal 100 (get-qidx 1 0))
    (setf (aref *feature-enabled* 0 0) 1 (aref *feature-data* 0 0) -255)
    (is-equal 0 (get-qidx 0 0))
    (is-equal 4 (dc-q 0))
    (is-equal 1828 (ac-q 300))))

(defun reconstruct-into-grey (type coefficients)
  "Reconstructs a 4x4 block of TYPE from COEFFICIENTS (row-major Quant)
onto a plane of 128s; returns the 4x4 samples as a list of rows."
  (let ((*curr-frame* (make-frame-planes 8 8 1 1))
        (*quant* (make-array 1024 :initial-element 0))
        (*plane-tx-type* type))
    (set-plain-quantizer)
    (let ((p (aref *curr-frame* 0)))
      (dotimes (i 8) (dotimes (j 8) (setf (aref p i j) 128)))
      (loop for c in coefficients for k from 0 do (setf (aref *quant* k) c))
      (reconstruct 0 0 0 +tx-4x4+)
      (loop for i below 4 collect (loop for j below 4 collect (aref p i j))))))

(deftest av1-reconstruct-flips
  (let* ((coefficients '(40 -25 13 0 30 0 -9 0 6 0 0 0 0 0 0 0))
         (plain (reconstruct-into-grey +adst-adst+ coefficients))
         (both (reconstruct-into-grey +flipadst-flipadst+ coefficients)))
    (is (not (equal plain (reverse plain))))
    (is-equal (reverse (mapcar #'reverse plain)) both))
  ;; DC-only DCT at q index 0 (dc_q = 4): 40 * 4 = 160 -> 113 -> 80 -> 5.
  (is-equal '((133 133 133 133) (133 133 133 133) (133 133 133 133) (133 133 133 133))
            (reconstruct-into-grey +dct-dct+ '(40)))
  ;; FLIPADST_DCT flips rows only, DCT_FLIPADST columns only.
  (let ((coefficients '(40 -25 13 0 30 0 -9 0 6 0 0 0 0 0 0 0)))
    (is-equal (reverse (reconstruct-into-grey +adst-dct+ coefficients))
              (reconstruct-into-grey +flipadst-dct+ coefficients))
    (is-equal (mapcar #'reverse (reconstruct-into-grey +dct-adst+ coefficients))
              (reconstruct-into-grey +dct-flipadst+ coefficients))))

(defun reference-iadst4 (in n)
  (declare (ignore n))
  (loop for i below 4
        collect (loop for k below 4
                      sum (* (aref in k) (/ (* 2 (sqrt 2d0)) 3)
                             (sin (/ (* pi (+ i 1) (+ (* 2 k) 1)) 9))))))

(deftest av1-adst4-matches-definition
  (is (close-to-reference-p #'inverse-adst #'reference-iadst4 2)))
