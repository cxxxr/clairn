;;;; AV1 motion vector prediction: small cases worked out by hand from the
;;;; specification (7.9, 7.10.2, 7.19).

(defpackage :clairn-tests/media/av1-mvpred
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/media/av1-mvpred
                #:get-relative-dist #:lower-precision #:get-mv-projection
                #:find-mv-stack #:has-overlappable-candidates
                #:motion-field-motion-vector-storage)
  (:import-from :clairn/media/av1-tables-data
                #:+block-8x8+ #:+newmv+ #:+nearestmv+ #:+last-frame+ #:+identity+
                #:+ref-cat-level+)
  (:import-from :clairn/media/av1-state
                #:*enable-order-hint* #:*order-hint-bits* #:*order-hint*
                #:*allow-high-precision-mv* #:*force-integer-mv*
                #:*mi-row* #:*mi-col* #:*mi-size* #:*mi-rows* #:*mi-cols*
                #:*mi-row-start* #:*mi-row-end* #:*mi-col-start* #:*mi-col-end*
                #:*ref-frame* #:*mi-sizes* #:*ref-frames* #:*mvs* #:*is-inters*
                #:*y-modes* #:*gm-params* #:*gm-type* #:*use-ref-frame-mvs*
                #:*ref-frame-sign-bias* #:*avail-u* #:*avail-l*
                #:*num-mv-found* #:*new-mv-count* #:*global-mvs* #:*weight-stack*
                #:*ref-stack-mv* #:*zero-mv-context* #:*drl-ctx-stack*
                #:*new-mv-context* #:*ref-mv-context* #:*found-match*
                #:*close-matches* #:*total-matches*
                #:*ref-id-count* #:*ref-diff-count* #:*ref-id-mvs* #:*ref-diff-mvs*
                #:*ref-frame-idx* #:*ref-order-hint* #:*mf-ref-frames* #:*mf-mvs*))

(in-package :clairn-tests/media/av1-mvpred)

(deftest av1-get-relative-dist
  (let ((*enable-order-hint* 1) (*order-hint-bits* 7))
    (is-equal 2 (get-relative-dist 1 127))
    (is-equal -2 (get-relative-dist 127 1))
    (is-equal 3 (get-relative-dist 10 7))
    (is-equal -64 (get-relative-dist 64 0)))
  (let ((*enable-order-hint* 0) (*order-hint-bits* 7))
    (is-equal 0 (get-relative-dist 1 127))))

(deftest av1-lower-precision
  (let ((*allow-high-precision-mv* 1) (*force-integer-mv* 0))
    (is-equal 5 (lower-precision 5)))
  (let ((*allow-high-precision-mv* 0) (*force-integer-mv* 0))
    (is-equal '(4 -4 4 0) (mapcar #'lower-precision '(5 -5 4 0))))
  (let ((*allow-high-precision-mv* 0) (*force-integer-mv* 1))
    ;; (|v| + 3) >> 3 whole samples, the sign kept
    (is-equal '(8 0 -8 8 -16 0) (mapcar #'lower-precision '(5 4 -12 9 -13 0)))))

(deftest av1-get-mv-projection
  ;; Div_Mult[ 2 ] = 8192: halving
  (is-equal '(8 -8) (multiple-value-list (get-mv-projection 16 -16 1 2)))
  ;; clipped to +-(2^14 - 1)
  (is-equal '(16383 -16383) (multiple-value-list (get-mv-projection 16000 -16000 31 1))))

(defmacro with-frame ((&key (mi-row 2) (mi-col 2)) &body body)
  "An 8x8 MI frame of one tile with nothing decoded, and a BLOCK_8X8 block
predicted from LAST_FRAME at MI-ROW, MI-COL."
  `(let* ((*mi-rows* 8) (*mi-cols* 8)
          (*mi-row-start* 0) (*mi-row-end* 8) (*mi-col-start* 0) (*mi-col-end* 8)
          (*mi-row* ,mi-row) (*mi-col* ,mi-col) (*mi-size* +block-8x8+)
          (*ref-frame* (vector +last-frame+ -1))
          (*mi-sizes* (make-array '(8 8) :initial-element +block-8x8+))
          (*ref-frames* (make-array '(8 8 2) :initial-element -1))
          (*mvs* (make-array '(8 8 2 2) :initial-element 0))
          (*is-inters* (make-array '(8 8) :initial-element 0))
          (*y-modes* (make-array '(8 8) :initial-element 0))
          (*gm-params* (make-array '(8 6) :initial-element 0))
          (*gm-type* (make-array 8 :initial-element +identity+))
          (*ref-frame-sign-bias* (make-array 8 :initial-element 0))
          (*allow-high-precision-mv* 1) (*force-integer-mv* 0)
          (*use-ref-frame-mvs* 0) (*avail-u* 0) (*avail-l* 0)
          (*num-mv-found* nil) (*new-mv-count* nil) (*global-mvs* nil)
          (*weight-stack* nil) (*ref-stack-mv* nil) (*zero-mv-context* nil)
          (*drl-ctx-stack* nil) (*new-mv-context* nil) (*ref-mv-context* nil)
          (*found-match* nil) (*close-matches* nil) (*total-matches* nil)
          (*ref-id-count* nil) (*ref-diff-count* nil) (*ref-id-mvs* nil)
          (*ref-diff-mvs* nil))
     ,@body))

(defun stack-mv (idx list)
  (list (aref *ref-stack-mv* idx list 0) (aref *ref-stack-mv* idx list 1)))

(deftest av1-find-mv-stack-no-neighbours
  (with-frame (:mi-row 0 :mi-col 0)
    (find-mv-stack 0)
    (is-equal 0 *num-mv-found*)
    (is-equal 0 *new-mv-context*)
    (is-equal 0 *ref-mv-context*)
    (is-equal 0 *zero-mv-context*)
    ;; the extra search pads the stack with the (zero) global motion
    (is-equal '(0 0) (stack-mv 0 0))
    (is-equal '(0 0) (stack-mv 1 0)))
  ;; the same in the middle of a frame where nothing around is inter
  (with-frame ()
    (find-mv-stack 0)
    (is-equal 0 *num-mv-found*)
    (is-equal 0 *new-mv-context*)))

(deftest av1-find-mv-stack-left-newmv
  (with-frame ()
    ;; an 8x8 NEWMV block to the left, rows 2-3, cols 0-1
    (loop for r from 2 to 3
          do (loop for c from 0 to 1
                   do (setf (aref *is-inters* r c) 1
                            (aref *y-modes* r c) +newmv+
                            (aref *ref-frames* r c 0) +last-frame+
                            (aref *mvs* r c 0 0) 8
                            (aref *mvs* r c 0 1) -6)))
    (setf *avail-l* 1)
    (find-mv-stack 0)
    (is-equal 1 *num-mv-found*)
    (is-equal '(8 -6) (stack-mv 0 0))
    ;; weight 2 * len + REF_CAT_LEVEL for a nearest candidate
    (is-equal (+ 4 +ref-cat-level+) (aref *weight-stack* 0))
    (is-equal 1 *close-matches*)
    (is-equal 1 *total-matches*)
    (is-equal 2 *new-mv-context*)
    (is-equal 3 *ref-mv-context*)
    (is-equal 0 (aref *drl-ctx-stack* 0))
    (is-equal '(0 0) (stack-mv 1 0))
    (is-equal 1 (has-overlappable-candidates)))
  ;; the same block coded NEARESTMV counts no new motion vector
  (with-frame ()
    (setf (aref *is-inters* 2 1) 1 (aref *y-modes* 2 1) +nearestmv+
          (aref *ref-frames* 2 1 0) +last-frame+ (aref *mvs* 2 1 0 0) 8)
    (find-mv-stack 0)
    (is-equal 1 *num-mv-found*)
    (is-equal 3 *new-mv-context*)))

(deftest av1-motion-field-motion-vector-storage
  (let ((*mi-rows* 2) (*mi-cols* 2)
        (*enable-order-hint* 1) (*order-hint-bits* 7) (*order-hint* 5)
        (*ref-frame-idx* (vector 0 1 1 1 1 1 1))
        (*ref-order-hint* (vector 3 9 0 0 0 0 0 0))
        (*ref-frames* (make-array '(2 2 2) :initial-element -1))
        (*mvs* (make-array '(2 2 2 2) :initial-element 0))
        (*mf-ref-frames* (make-array '(2 2) :initial-element 99))
        (*mf-mvs* (make-array '(2 2 2) :initial-element 99)))
    ;; (0 0): LAST is in the past, kept; (0 1): LAST2 is in the future, dropped
    (setf (aref *ref-frames* 0 0 0) 1 (aref *mvs* 0 0 0 0) 12 (aref *mvs* 0 0 0 1) -4
          (aref *ref-frames* 0 1 0) 2 (aref *mvs* 0 1 0 0) 12)
    (motion-field-motion-vector-storage)
    (is-equal 1 (aref *mf-ref-frames* 0 0))
    (is-equal '(12 -4) (list (aref *mf-mvs* 0 0 0) (aref *mf-mvs* 0 0 1)))
    (is-equal -1 (aref *mf-ref-frames* 0 1))
    (is-equal 0 (aref *mf-mvs* 0 1 0))
    (is-equal -1 (aref *mf-ref-frames* 1 1))))
