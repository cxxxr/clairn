;;;; AV1 CDF selection: contexts worked out by hand from the tables of the
;;;; specification, with the default CDFs loaded as at the start of a tile.

(defpackage :clairn-tests/media/av1-cdfsel
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/media/av1-cdfsel #:select-cdf)
  (:import-from :clairn/media/av1-cdf
                #:*frame-cdfs* #:*tile-cdfs* #:init-non-coeff-cdfs #:init-coeff-cdfs
                #:init-tile-cdfs #:tile-cdf)
  (:import-from :clairn/media/av1-state
                #:*base-q-idx* #:*mi-size* #:*mi-row* #:*mi-col* #:*mi-rows* #:*mi-cols*
                #:*avail-u* #:*avail-l* #:*y-modes*
                #:*above-level-context* #:*left-level-context*
                #:*above-dc-context* #:*left-dc-context*
                #:*tx-types* #:*lossless* #:*is-inter* #:*reduced-tx-set* #:*quant*
                #:*subsampling-x* #:*subsampling-y*))

(in-package :clairn-tests/media/av1-cdfsel)

(defmacro with-default-cdfs (&body body)
  `(let ((*frame-cdfs* nil) (*tile-cdfs* nil) (*base-q-idx* 0))
     (init-non-coeff-cdfs)
     (init-coeff-cdfs)
     (init-tile-cdfs)
     ,@body))

(defun selection (element &rest args)
  "The array, offset and n of the CDF selected for ELEMENT, as a list."
  (multiple-value-bind (array offset n) (apply #'select-cdf element args)
    (list array offset n)))

(deftest av1-cdfsel-y-mode
  (with-default-cdfs
    ;; BLOCK_8X8 is 3, Size_Group[ 3 ] is 1: the second row of 14 values.
    (let ((*mi-size* 3))
      (destructuring-bind (array offset n) (selection :y-mode)
        (is (eq array (tile-cdf :y-mode)))
        (is-equal 14 offset)
        (is-equal 13 n)))))

(deftest av1-cdfsel-intra-frame-y-mode
  (with-default-cdfs
    ;; The mode above is 5 (D157_PRED), Intra_Mode_Context 4; no left: DC_PRED, 0.
    (let ((*mi-row* 1) (*mi-col* 1) (*avail-u* 1) (*avail-l* 0)
          (*y-modes* (make-array '(2 2) :initial-element 0)))
      (setf (aref *y-modes* 0 1) 5)
      (destructuring-bind (array offset n) (selection :intra-frame-y-mode)
        (is (eq array (tile-cdf :intra-frame-y-mode)))
        (is-equal (* (+ (* 4 5) 0) 14) offset)
        (is-equal 13 n)))))

(deftest av1-cdfsel-split-or-horz
  (with-default-cdfs
    ;; BLOCK_16X16 (6), no neighbours: ctx 0 of Default_Partition_W16_Cdf,
    ;; { 15597, 20929, 24571, 26706, 27664, 28821, 29601, 30571, 31902, 32768 }.
    ;; psum = VERT 3642 + SPLIT 2135 + HORZ_A 958 + VERT_A 780 + VERT_B 970
    ;;        + VERT_4 866 = 9351.
    (let ((*mi-size* 6) (*avail-u* 0) (*avail-l* 0))
      (destructuring-bind (array offset n)
          (selection :split-or-horz :b-size 6 :r 0 :c 0)
        (is-equal '(23417 32768 0) (coerce array 'list))
        (is-equal 0 offset)
        (is-equal 2 n))
      ;; The partition itself: W16, ctx 0.
      (destructuring-bind (array offset n) (selection :partition :b-size 6 :r 0 :c 0)
        (is (eq array (tile-cdf :partition-w16)))
        (is-equal 0 offset)
        (is-equal 10 n)))))

(defmacro with-luma-4x4-block (&body body)
  "A BLOCK_8X8 at the top left of a 2x2 MI frame, a TX_4X4 DCT_DCT, no neighbours."
  `(let ((*mi-size* 3) (*mi-row* 0) (*mi-col* 0) (*mi-rows* 2) (*mi-cols* 2)
         (*avail-u* 0) (*avail-l* 0) (*subsampling-x* 1) (*subsampling-y* 1)
         (*above-level-context* (make-array '(3 2) :initial-element 0))
         (*left-level-context* (make-array '(3 2) :initial-element 0))
         (*above-dc-context* (make-array '(3 2) :initial-element 0))
         (*left-dc-context* (make-array '(3 2) :initial-element 0))
         (*tx-types* (make-array '(2 2) :initial-element 0))
         (*lossless* 0) (*is-inter* 0) (*reduced-tx-set* 0)
         (*quant* (make-array 16 :initial-element 0)))
     ,@body))

(deftest av1-cdfsel-coefficient-contexts
  (with-default-cdfs
    (with-luma-4x4-block
      ;; all_zero: the block is bigger than the transform and both sides are
      ;; zero, ctx 1 of TileTxbSkipCdf[ 0 ] (13 contexts of 3 values).
      (destructuring-bind (array offset n)
          (selection :all-zero :c 0 :h4 1 :i 0 :plane 0 :tx-sz 0 :tx-sz-ctx 0
                               :w4 1 :x4 0 :y4 0)
        (is (eq array (tile-cdf :txb-skip)))
        (is-equal 3 offset)
        (is-equal 2 n))
      ;; coeff_base at position 0 is ctx 0; at position 1 (row 0, column 1)
      ;; with zero neighbours ctx is Coeff_Base_Ctx_Offset[ 0 ][ 0 ][ 1 ] = 1.
      (let ((scan #(0 1 4 8)))
        (is-equal 0 (second (selection :coeff-base :c 0 :plane 0 :ptype 0 :scan scan
                                                   :tx-sz 0 :tx-sz-ctx 0 :x4 0 :y4 0)))
        (is-equal 5 (second (selection :coeff-base :c 1 :plane 0 :ptype 0 :scan scan
                                                   :tx-sz 0 :tx-sz-ctx 0 :x4 0 :y4 0)))
        ;; Quant[ 2 ] = 5 is the (0, 2) neighbour of position 1: mag 3, ctx 2 + 1.
        (setf (aref *quant* 2) 5)
        (is-equal 15 (second (selection :coeff-base :c 1 :plane 0 :ptype 0 :scan scan
                                                    :tx-sz 0 :tx-sz-ctx 0 :x4 0 :y4 0)))
        ;; coeff_base_eob: c 0 is ctx 0, c 1 <= 16 / 8 is ctx 1 (4 values each).
        (is-equal 0 (second (selection :coeff-base-eob :c 0 :plane 0 :ptype 0 :scan scan
                                                       :tx-sz 0 :tx-sz-ctx 0 :x4 0 :y4 0)))
        (is-equal 4 (second (selection :coeff-base-eob :c 1 :plane 0 :ptype 0 :scan scan
                                                       :tx-sz 0 :tx-sz-ctx 0 :x4 0 :y4 0))))
      ;; eob_pt_16 of a 2D transform: ctx 0; dc_sign with no signs: ctx 0.
      (is-equal 0 (second (selection :eob-pt-16 :c 0 :plane 0 :ptype 0 :tx-sz 0
                                                :x4 0 :y4 0)))
      (setf (aref *above-dc-context* 0 0) 2)
      (is-equal 6 (second (selection :dc-sign :c 0 :h4 1 :w4 1 :plane 0 :ptype 0
                                              :x4 0 :y4 0))))))
