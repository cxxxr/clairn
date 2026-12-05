;;;; AV1 inter prediction (7.11.3): results that follow from the filters'
;;;; properties (every filter sums to 128) or can be computed by hand.

(defpackage :clairn-tests/media/av1-inter
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/media/av1-inter
                #:predict-inter #:setup-shear #:resolve-divisor #:distance-weights
                #:warp-estimation #:initialise-wedge-masks #:intra-mode-variant-mask)
  (:import-from :clairn/media/av1-common #:make-frame-planes)
  (:import-from :clairn/media/av1-tables-data
                #:+affine+ #:+block-16x16+ #:+block-sizes+ #:+compound-average+
                #:+eighttap+ #:+eighttap-sharp+ #:+eighttap-smooth+ #:+bilinear+
                #:+globalmv+ #:+ii-dc-pred+ #:+simple+ #:+wedge-types+
                #:*wedge-bits* #:*num-4x4-blocks-wide* #:*num-4x4-blocks-high*)
  (:import-from :clairn/media/av1-state
                #:*bit-depth* #:*subsampling-x* #:*subsampling-y* #:*frame-store*
                #:*curr-frame* #:*ref-upscaled-width* #:*ref-frame-height*
                #:*ref-frame-width* #:*ref-frame-idx* #:*ref-frames* #:*ref-frame*
                #:*mvs* #:*mv* #:*interp-filters* #:*frame-width* #:*frame-height*
                #:*upscaled-width* #:*mi-cols* #:*mi-rows* #:*y-mode* #:*motion-mode*
                #:*compound-type* #:*is-inter-intra* #:*interintra* #:*use-intrabc*
                #:*force-integer-mv* #:*gm-type* #:*gm-params* #:*enable-order-hint*
                #:*order-hint-bits* #:*order-hint* #:*order-hints* #:*fwd-weight*
                #:*bck-weight* #:*mi-size* #:*mi-row* #:*mi-col* #:*cand-list*
                #:*num-samples* #:*local-valid* #:*local-warp-params* #:*wedge-masks*
                #:*mask* #:*interintra-mode*))

(in-package :clairn-tests/media/av1-inter)

(defmacro with-inter-state ((&key (fill '(lambda (plane y x) (declare (ignore plane y x)) 100)))
                            &body body)
  "Binds the state for a 64x64 4:2:0 8-bit frame predicted from LAST_FRAME
(slot 0 of FrameStore, filled by FILL), single reference, SIMPLE motion."
  `(let* ((*bit-depth* 8) (*subsampling-x* 1) (*subsampling-y* 1)
          (*frame-width* 64) (*frame-height* 64) (*upscaled-width* 64)
          (*mi-cols* 16) (*mi-rows* 16)
          (*ref-upscaled-width* (make-array 8 :initial-element 64))
          (*ref-frame-width* (make-array 8 :initial-element 64))
          (*ref-frame-height* (make-array 8 :initial-element 64))
          (*ref-frame-idx* (make-array 7 :initial-element 0))
          (*ref-frame* (vector 1 -1))
          (*ref-frames* (make-ref-frames))
          (*mvs* (make-array '(32 32 2 2) :initial-element 0))
          (*interp-filters* (make-array '(32 32 2) :initial-element 0))
          (*frame-store* (make-array 8 :initial-element nil))
          (*curr-frame* (make-frame-planes 64 64 1 1))
          (*y-mode* 0) (*motion-mode* +simple+) (*compound-type* +compound-average+)
          (*is-inter-intra* 0) (*interintra* 0) (*use-intrabc* 0) (*force-integer-mv* 0)
          (*gm-type* (make-array 8 :initial-element 0))
          (*gm-params* (make-identity-gm-params))
          (*mask* nil))
     (setf (aref *frame-store* 0) (make-filled-frame ,fill))
     ,@body))

(defun make-ref-frames ()
  (let ((a (make-array '(32 32 2) :initial-element 0)))
    (dotimes (r 32 a)
      (dotimes (c 32)
        (setf (aref a r c 0) 1 (aref a r c 1) -1)))))

(defun make-identity-gm-params ()
  (let ((a (make-array '(8 6) :initial-element 0)))
    (dotimes (r 8 a)
      (setf (aref a r 2) 65536 (aref a r 5) 65536))))

(defun make-filled-frame (fill)
  (let ((frame (make-frame-planes 64 64 1 1)))
    (dotimes (plane 3 frame)
      (let ((p (aref frame plane)))
        (dotimes (y (array-dimension p 0))
          (dotimes (x (array-dimension p 1))
            (setf (aref p y x) (funcall fill plane y x))))))))

(defun set-block-mv (row col mv-row mv-col filter)
  (dotimes (r 4)
    (dotimes (c 4)
      (setf (aref *mvs* (+ row r) (+ col c) 0 0) mv-row
            (aref *mvs* (+ row r) (+ col c) 0 1) mv-col
            (aref *interp-filters* (+ row r) (+ col c) 0) filter
            (aref *interp-filters* (+ row r) (+ col c) 1) filter))))

(defun region-every (plane x y w h predicate)
  (let ((p (aref *curr-frame* plane)))
    (loop for i below h
          always (loop for j below w
                       always (funcall predicate (aref p (+ y i) (+ x j)) i j)))))

(deftest av1-inter-constant-reference
  ;; every filter sums to 128, so a flat reference stays flat for any MV
  (dolist (filter (list +eighttap+ +eighttap-smooth+ +eighttap-sharp+ +bilinear+))
    (dolist (mv '((3 -5) (-13 21) (100 -77)))
      (with-inter-state ()
        (set-block-mv 4 4 (first mv) (second mv) filter)
        (predict-inter 0 16 16 16 16 4 4)
        (predict-inter 1 8 8 8 8 4 4)
        (predict-inter 0 0 0 4 4 4 4)
        (is (region-every 0 16 16 16 16 (lambda (v i j) (declare (ignore i j)) (= v 100))))
        (is (region-every 1 8 8 8 8 (lambda (v i j) (declare (ignore i j)) (= v 100))))
        (is (region-every 0 0 0 4 4 (lambda (v i j) (declare (ignore i j)) (= v 100))))))))

(defun pattern (plane y x)
  (mod (+ (* 3 x) (* 7 y) (* 50 plane)) 256))

(deftest av1-inter-whole-pel-copy
  ;; MV (-2, +3) luma samples (in 1/8 units), and (-1, +1) chroma samples for (-16, +16)
  (with-inter-state (:fill #'pattern)
    (set-block-mv 4 4 -16 24 +eighttap-sharp+)
    (predict-inter 0 16 16 16 16 4 4)
    (is (region-every 0 16 16 16 16
                      (lambda (v i j) (= v (pattern 0 (+ 16 i -2) (+ 16 j 3)))))))
  (with-inter-state (:fill #'pattern)
    (set-block-mv 4 4 -16 16 +eighttap+)
    (predict-inter 1 8 8 8 8 4 4)
    (predict-inter 2 8 8 8 8 4 4)
    (is (region-every 1 8 8 8 8 (lambda (v i j) (= v (pattern 1 (+ 8 i -1) (+ 8 j 1))))))
    (is (region-every 2 8 8 8 8 (lambda (v i j) (= v (pattern 2 (+ 8 i -1) (+ 8 j 1))))))))

(deftest av1-inter-compound-average
  ;; two whole-pel references with values 100 and 50 average to 75
  (with-inter-state ()
    (setf (aref *frame-store* 1) (make-filled-frame (lambda (p y x) (declare (ignore p y x)) 50)))
    (setf (aref *ref-frame-idx* 1) 1)
    (dotimes (r 4)
      (dotimes (c 4)
        (setf (aref *ref-frames* (+ 4 r) (+ 4 c) 1) 2)))
    (predict-inter 0 16 16 16 16 4 4)
    (is (region-every 0 16 16 16 16 (lambda (v i j) (declare (ignore i j)) (= v 75))))))

(deftest av1-inter-global-warp-constant
  ;; an affine global motion (useWarp 2) from a flat reference stays flat
  (with-inter-state ()
    (setf *y-mode* +globalmv+
          (aref *gm-type* 1) +affine+
          (aref *gm-params* 1 0) 12345
          (aref *gm-params* 1 1) -54321
          (aref *gm-params* 1 2) 66000
          (aref *gm-params* 1 3) 300
          (aref *gm-params* 1 4) -200
          (aref *gm-params* 1 5) 65000)
    (is-equal 1 (setup-shear (vector 12345 -54321 66000 300 -200 65000)))
    (predict-inter 0 16 16 16 16 4 4)
    (predict-inter 1 8 8 8 8 4 4)
    (is (region-every 0 16 16 16 16 (lambda (v i j) (declare (ignore i j)) (= v 100))))
    (is (region-every 1 8 8 8 8 (lambda (v i j) (declare (ignore i j)) (= v 100))))))

(deftest av1-inter-setup-shear
  (is-equal '(1 0 0 0 0) (multiple-value-list (setup-shear (vector 0 0 65536 0 0 65536))))
  (is-equal '(30 16384) (multiple-value-list (resolve-divisor 65536)))
  (is-equal '(14 -16384) (multiple-value-list (resolve-divisor -1)))
  ;; 3 = 2 + 1: n = 1, f = 1 << 7 = 128, Div_Lut[ 128 ] = 10923
  (is-equal '(15 10923) (multiple-value-list (resolve-divisor 3)))
  ;; a large shear is not valid
  (is-equal 0 (setup-shear (vector 0 0 (+ 65536 20000) 0 0 65536))))

(deftest av1-inter-distance-weights
  (let ((*enable-order-hint* 1) (*order-hint-bits* 7) (*order-hint* 5)
        (*order-hints* (vector 0 4 8 5 0 0 0 0))
        (*ref-frames* (make-array '(1 1 2) :initial-element 0))
        (*fwd-weight* nil) (*bck-weight* nil))
    (flet ((weights (r0 r1)
             (setf (aref *ref-frames* 0 0 0) r0 (aref *ref-frames* 0 0 1) r1)
             (distance-weights 0 0)
             (list *fwd-weight* *bck-weight*)))
      ;; d0 = 3, d1 = 1, order 0: 3*2 < 1*7 first at i = 2
      (is-equal '(12 4) (weights 1 2))
      ;; d0 = d1 = 1, order 1: 1*3 > 1*2 at i = 0
      (is-equal '(7 9) (weights 1 1))
      ;; a zero distance: Quant_Dist_Lookup[ 3 ]
      (is-equal '(3 13) (weights 1 3)))))

(deftest av1-inter-warp-estimation-translation
  ;; samples that all move by the block's MV give the identity with that translation
  (let* ((*mi-size* +block-16x16+) (*mi-row* 4) (*mi-col* 4)
         (*mv* (make-array '(2 2) :initial-contents '((8 16) (0 0))))
         (*cand-list* (make-array '(8 4) :initial-element 0))
         (*num-samples* 3) (*local-valid* nil) (*local-warp-params* nil))
    (loop for i from 0
          for (sy sx) in '((120 152) (152 248) (232 120))
          do (setf (aref *cand-list* i 0) sy (aref *cand-list* i 1) sx
                   (aref *cand-list* i 2) (+ sy 8) (aref *cand-list* i 3) (+ sx 16)))
    (warp-estimation)
    (is-equal 1 *local-valid*)
    (is (< (abs (- (aref *local-warp-params* 2) 65536)) 64))
    (is (< (abs (- (aref *local-warp-params* 5) 65536)) 64))
    (is-equal 0 (aref *local-warp-params* 3))
    (is-equal 0 (aref *local-warp-params* 4))
    (is (< (abs (- (aref *local-warp-params* 0) (* 16 8192))) (* 23 64)))
    (is (< (abs (- (aref *local-warp-params* 1) (* 8 8192))) (* 23 64))))
  (let ((*num-samples* 0) (*local-valid* nil) (*mi-size* +block-16x16+)
        (*mi-row* 0) (*mi-col* 0) (*mv* (make-array '(2 2) :initial-element 0))
        (*cand-list* (make-array '(8 4) :initial-element 0)))
    (warp-estimation)
    (is-equal 0 *local-valid*)))

(deftest av1-inter-wedge-masks
  ;; the two signs of a wedge are complements
  (let ((*wedge-masks* nil) (clairn/media/av1-state:*master-mask* nil))
    (initialise-wedge-masks)
    (is (loop for b below +block-sizes+
              always (or (= 0 (aref *wedge-bits* b))
                         (loop for wedge below +wedge-types+
                               always (loop for i below (* 4 (aref *num-4x4-blocks-high* b))
                                            always (loop for j below (* 4 (aref *num-4x4-blocks-wide* b))
                                                         always (= 64 (+ (aref *wedge-masks* b 0 wedge i j)
                                                                         (aref *wedge-masks* b 1 wedge i j)))))))))
    (is (loop for i below (array-total-size *wedge-masks*)
              always (<= 0 (row-major-aref *wedge-masks* i) 64)))))

(deftest av1-inter-intra-mask-dc
  (let ((*mask* nil) (*interintra-mode* +ii-dc-pred+))
    (intra-mode-variant-mask 8 8)
    (is (loop for i below 8 always (loop for j below 8 always (= 32 (aref *mask* i j)))))))
