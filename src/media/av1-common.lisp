;;;; The functions of the AV1 specification that every part of the decoder
;;;; uses (section 4.7 of the specification and a few helpers of the syntax),
;;;; and the shape of the arrays the parts share.
;;;;
;;;; The arrays of the specification keep their indexes: MiSizes[ row ][ col ]
;;;; is (aref *mi-sizes* row col), Mvs[ row ][ col ][ list ][ comp ] is
;;;; (aref *mvs* row col list comp).  A frame (CurrFrame, a slot of
;;;; FrameStore, CdefFrame, LrFrame...) is a simple-vector of three planes,
;;;; each a 2D array (y x) of (unsigned-byte 16); CurrFrame[ plane ][ y ][ x ]
;;;; is (aref (aref *curr-frame* plane) y x).  The planes are big enough for
;;;; every sample the decoding process writes (whole superblocks).

(defpackage :clairn/media/av1-common
  (:use :cl :clairn/util)
  (:import-from :clairn/media/av1-state
                #:*bit-depth* #:*subsampling-x* #:*subsampling-y*
                #:*mi-col-start* #:*mi-col-end* #:*mi-row-start* #:*mi-row-end*)
  (:import-from :clairn/media/av1-tables-data #:*subsampled-size*)
  (:export #:av1-error #:av1-fail
           #:round2 #:round2-signed #:clip3 #:clip1 #:floor-log2 #:ceil-log2
           #:get-plane-residual-size #:is-inside #:frame-sample #:make-plane
           #:make-frame-planes #:plane-width #:plane-height))
(in-package :clairn/media/av1-common)

(define-condition av1-error (error)
  ((text :initarg :text :reader av1-error-text))
  (:report (lambda (c stream) (format stream "AV1: ~A" (av1-error-text c)))))

(defun av1-fail (text)
  (error 'av1-error :text text))

(declaim (inline round2 round2-signed clip3 clip1))

(defun round2 (x n)
  (if (= n 0) x (ash (+ x (ash 1 (- n 1))) (- n))))

(defun round2-signed (x n)
  (if (>= x 0) (round2 x n) (- (round2 (- x) n))))

(defun clip3 (lo hi x)
  (cond ((< x lo) lo) ((> x hi) hi) (t x)))

(defun clip1 (x)
  (clip3 0 (1- (ash 1 *bit-depth*)) x))

(defun floor-log2 (x)
  (1- (integer-length x)))

(defun ceil-log2 (x)
  (if (< x 2) 0 (integer-length (1- x))))

(defun get-plane-residual-size (subsize plane)
  (let ((subx (if (> plane 0) *subsampling-x* 0))
        (suby (if (> plane 0) *subsampling-y* 0)))
    (aref *subsampled-size* subsize subx suby)))

(defun is-inside (candidate-r candidate-c)
  (and (>= candidate-c *mi-col-start*) (< candidate-c *mi-col-end*)
       (>= candidate-r *mi-row-start*) (< candidate-r *mi-row-end*)))

(defun make-plane (height width)
  (make-array (list height width) :element-type '(unsigned-byte 16) :initial-element 0))

(defun make-frame-planes (height width subx suby)
  "A frame of three planes for a luma HEIGHT x WIDTH (rounded up to whole
superblocks by the caller), the chroma planes subsampled by SUBX and SUBY."
  (let ((ch (ash (+ height suby) (- suby)))
        (cw (ash (+ width subx) (- subx))))
    (vector (make-plane height width) (make-plane ch cw) (make-plane ch cw))))

(defun plane-width (frame plane)
  (array-dimension (aref frame plane) 1))

(defun plane-height (frame plane)
  (array-dimension (aref frame plane) 0))

(declaim (inline frame-sample))
(defun frame-sample (frame plane y x)
  (aref (the (simple-array (unsigned-byte 16) (* *)) (aref frame plane)) y x))
