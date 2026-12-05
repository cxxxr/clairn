;;;; AV1 intra prediction: results that can be worked out by hand or from a
;;;; property of the prediction (a flat edge gives a flat block).

(defpackage :clairn-tests/media/av1-intra
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/media/av1-common #:make-frame-planes)
  (:import-from :clairn/media/av1-state
                #:*curr-frame* #:*bit-depth* #:*subsampling-x* #:*subsampling-y*
                #:*mi-rows* #:*mi-cols* #:*mi-row* #:*mi-col*
                #:*avail-u* #:*avail-l* #:*avail-u-chroma* #:*avail-l-chroma*
                #:*angle-delta-y* #:*angle-delta-uv* #:*use-filter-intra*
                #:*filter-intra-mode* #:*enable-intra-edge-filter*
                #:*y-modes* #:*uv-modes* #:*ref-frames*
                #:*palette-colors-y* #:*color-map-y*
                #:*cfl-alpha-u* #:*max-luma-w* #:*max-luma-h*)
  (:import-from :clairn/media/av1-tables-data
                #:+dc-pred+ #:+v-pred+ #:+h-pred+ #:+d45-pred+ #:+d67-pred+
                #:+smooth-pred+ #:+smooth-v-pred+ #:+smooth-h-pred+ #:+paeth-pred+
                #:+tx-4x4+)
  (:import-from :clairn/media/av1-intra
                #:predict-intra #:predict-palette #:predict-chroma-from-luma
                #:intra-edge-filter-strength-selection #:intra-edge-upsample-selection
                #:get-filter-type))

(in-package :clairn-tests/media/av1-intra)

(defmacro with-frame ((&key (edge-filter 0)) &body body)
  "Runs BODY with a 64x64 4:2:0 8-bit CurrFrame and no neighbouring modes."
  `(let ((*curr-frame* (make-frame-planes 64 64 1 1))
         (*bit-depth* 8) (*subsampling-x* 1) (*subsampling-y* 1)
         (*mi-rows* 16) (*mi-cols* 16) (*mi-row* 4) (*mi-col* 4)
         (*avail-u* 0) (*avail-l* 0) (*avail-u-chroma* 0) (*avail-l-chroma* 0)
         (*angle-delta-y* 0) (*angle-delta-uv* 0)
         (*use-filter-intra* 0) (*filter-intra-mode* 0)
         (*enable-intra-edge-filter* ,edge-filter)
         (*y-modes* (make-array '(16 16) :initial-element 0))
         (*uv-modes* (make-array '(16 16) :initial-element 0))
         (*ref-frames* (make-array '(16 16 2) :initial-element 0)))
     ,@body))

(defun luma (y x)
  (aref (aref *curr-frame* 0) y x))

(defun block-samples (plane x y w h)
  (loop for i below h
        append (loop for j below w collect (aref (aref *curr-frame* plane) (+ y i) (+ x j)))))

(defun fill-edges (plane x y w h above left corner)
  "Writes the row above, the column to the left and the corner of a block."
  (let ((p (aref *curr-frame* plane)))
    (dotimes (j (* 2 w)) (setf (aref p (1- y) (+ x j)) (funcall above j)))
    (dotimes (i (* 2 h)) (setf (aref p (+ y i) (1- x)) (funcall left i)))
    (setf (aref p (1- y) (1- x)) corner)))

(defun constant-p (samples value)
  (every (lambda (s) (= s value)) samples))

(deftest av1-intra-dc-without-neighbours
  (with-frame ()
    (predict-intra 0 16 16 0 0 0 0 +dc-pred+ 3 3)
    (is (constant-p (block-samples 0 16 16 8 8) 128))
    (setf *bit-depth* 10)
    (predict-intra 0 0 0 nil nil nil nil +dc-pred+ 2 2)
    (is (constant-p (block-samples 0 0 0 4 4) 512))))

(deftest av1-intra-dc-averages
  (with-frame ()
    ;; Above 100, left 50: (8*100 + 8*50 + 8) / 16 = 75.
    (fill-edges 0 16 16 8 8 (constantly 100) (constantly 50) 0)
    (predict-intra 0 16 16 1 1 0 0 +dc-pred+ 3 3)
    (is (constant-p (block-samples 0 16 16 8 8) 75))
    ;; Only the left column.
    (fill-edges 0 32 16 4 4 (constantly 0) (lambda (i) (* 10 (1+ i))) 0)
    (predict-intra 0 32 16 1 0 0 0 +dc-pred+ 2 2)
    (is (constant-p (block-samples 0 32 16 4 4) 25))))

(deftest av1-intra-v-and-h
  (with-frame ()
    (fill-edges 0 16 16 8 4 (lambda (j) (* 7 j)) (lambda (i) (+ 200 i)) 9)
    (predict-intra 0 16 16 1 1 0 0 +v-pred+ 3 2)
    (is (equal (block-samples 0 16 16 8 4)
               (loop repeat 4 append (loop for j below 8 collect (* 7 j)))))
    (fill-edges 0 16 32 8 4 (lambda (j) (* 7 j)) (lambda (i) (+ 200 i)) 9)
    (predict-intra 0 16 32 1 1 0 0 +h-pred+ 3 2)
    (is (equal (block-samples 0 16 32 8 4)
               (loop for i below 4 append (loop repeat 8 collect (+ 200 i)))))
    ;; With the edge filter on, V_PRED is not filtered (pAngle 90).
    (setf *enable-intra-edge-filter* 1)
    (fill-edges 0 32 32 8 8 (lambda (j) (* 7 j)) (constantly 3) 9)
    (predict-intra 0 32 32 1 1 1 1 +v-pred+ 3 3)
    (is (equal (block-samples 0 32 32 8 1) (loop for j below 8 collect (* 7 j))))))

(deftest av1-intra-smooth-of-a-constant-edge
  (with-frame ()
    (dolist (mode (list +smooth-pred+ +smooth-v-pred+ +smooth-h-pred+ +paeth-pred+))
      (fill-edges 0 16 16 16 8 (constantly 77) (constantly 77) 77)
      (predict-intra 0 16 16 1 1 1 1 mode 4 3)
      (is (constant-p (block-samples 0 16 16 16 8) 77)))))

(deftest av1-intra-directional-of-a-constant-edge
  (with-frame (:edge-filter 1)
    (dolist (mode (list +d45-pred+ +d67-pred+ 4 5 6 7))
      (dolist (delta '(-3 0 2))
        (setf *angle-delta-y* delta)
        (fill-edges 0 16 16 8 8 (constantly 140) (constantly 140) 140)
        (predict-intra 0 16 16 1 1 1 1 mode 3 3)
        (is (constant-p (block-samples 0 16 16 8 8) 140))
        ;; A small block where the edge is upsampled.
        (fill-edges 0 40 16 4 4 (constantly 60) (constantly 60) 60)
        (predict-intra 0 40 16 1 1 1 1 mode 2 2)
        (is (constant-p (block-samples 0 40 16 4 4) 60))))))

(deftest av1-intra-filter-intra-of-a-constant-edge
  (with-frame ()
    (setf *use-filter-intra* 1)
    (dotimes (m 5)
      (setf *filter-intra-mode* m)
      (fill-edges 0 16 16 8 8 (constantly 90) (constantly 90) 90)
      (predict-intra 0 16 16 1 1 0 0 +dc-pred+ 3 3)
      (is (constant-p (block-samples 0 16 16 8 8) 90)))))

(deftest av1-intra-paeth
  (with-frame ()
    ;; Corner 10, above 20, left 30: base = 40, nearest is left (30).
    (fill-edges 0 16 16 4 4 (constantly 20) (constantly 30) 10)
    (predict-intra 0 16 16 1 1 0 0 +paeth-pred+ 2 2)
    (is (constant-p (block-samples 0 16 16 4 4) 30))))

(deftest av1-intra-edge-selection
  (is (= 0 (intra-edge-filter-strength-selection 4 4 0 10)))
  (is (= 1 (intra-edge-filter-strength-selection 4 4 0 -60)))
  (is (= 3 (intra-edge-filter-strength-selection 32 32 0 3)))
  (is (= 2 (intra-edge-filter-strength-selection 16 16 0 4)))
  (is (= 1 (intra-edge-upsample-selection 8 8 0 20)))
  (is (= 0 (intra-edge-upsample-selection 8 8 1 20)))
  (is (= 0 (intra-edge-upsample-selection 4 4 0 0))))

(deftest av1-intra-palette
  (with-frame ()
    (let ((*palette-colors-y* (vector 10 20 30))
          (*color-map-y* (make-array '(16 16) :initial-element 0)))
      (dotimes (i 16) (dotimes (j 16) (setf (aref *color-map-y* i j) (mod (+ i j) 3))))
      ;; The second 4x4 transform block of the row: map columns 4..7.
      (predict-palette 0 20 8 1 0 +tx-4x4+)
      (is (equal (block-samples 0 20 8 4 4)
                 (loop for i below 4
                       append (loop for j from 4 below 8
                                    collect (aref #(10 20 30) (mod (+ i j) 3)))))))))

(deftest av1-intra-cfl
  (with-frame ()
    ;; Luma with texture, chroma DC predicted.
    (dotimes (y 32) (dotimes (x 32) (setf (aref (aref *curr-frame* 0) y x) (* 4 (+ x y)))))
    (setf *max-luma-w* 16 *max-luma-h* 16)
    (fill-edges 1 8 8 4 4 (constantly 100) (constantly 60) 0)
    (predict-intra 1 8 8 1 1 0 0 +dc-pred+ 2 2)
    (let ((dc (block-samples 1 8 8 4 4)))
      (is (constant-p dc 80))
      ;; Alpha 0: CfL leaves the DC prediction.
      (fill-edges 1 4 4 4 4 (constantly 100) (constantly 60) 0)
      (predict-intra 1 4 4 1 1 0 0 +dc-pred+ 2 2)
      (setf *cfl-alpha-u* 0)
      (predict-chroma-from-luma 1 4 4 +tx-4x4+)
      (is (constant-p (block-samples 1 4 4 4 4) 80))
      ;; Alpha 8 over a luma ramp: the result rises to the right.
      (fill-edges 1 12 12 4 4 (constantly 100) (constantly 60) 0)
      (predict-intra 1 12 12 1 1 0 0 +dc-pred+ 2 2)
      (setf *max-luma-w* 32 *max-luma-h* 32 *cfl-alpha-u* 8)
      (predict-chroma-from-luma 1 12 12 +tx-4x4+)
      (let ((row (block-samples 1 12 12 4 1)))
        (is (apply #'< row))))))

(deftest av1-intra-edge-clamped-to-frame
  ;; The row above stops at maxX: samples past the frame repeat the last one.
  (with-frame ()
    (setf *mi-cols* 5)                  ; maxX = 19
    (fill-edges 0 16 16 4 4 (lambda (j) (+ 50 j)) (constantly 0) 0)
    (setf (aref (aref *curr-frame* 0) 15 20) 250)
    ;; D45 4x4: pred[ 0 ][ 3 ] = AboveRow[ 4 ] = CurrFrame[ 15 ][ Min( 19, 20 ) ].
    (predict-intra 0 16 16 1 1 1 0 +d45-pred+ 2 2)
    (is (= (luma 16 19) 53))))

(deftest av1-intra-filter-type
  (with-frame ()
    (is (= 0 (get-filter-type 0)))
    (setf *avail-u* 1)
    (setf (aref *y-modes* 3 4) +smooth-v-pred+)
    (is (= 1 (get-filter-type 0)))
    ;; Chroma at an even MiCol looks at the column to the right.
    (setf *avail-u-chroma* 1)
    (setf (aref *uv-modes* 3 5) +smooth-pred+)
    (is (= 1 (get-filter-type 1)))
    (setf (aref *ref-frames* 3 5 0) 1)
    (is (= 0 (get-filter-type 1)))))
