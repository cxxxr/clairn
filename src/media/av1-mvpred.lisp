;;;; AV1 motion vector prediction (spec 7.10.2-7.10.4), the motion field
;;;; estimation (7.9), and the motion field motion vector storage (7.19).
;;;;
;;;; Arrays read and written keep the spec's indexes:
;;;;   MiSizes[ row ][ col ], IsInters[ row ][ col ], YModes[ row ][ col ]
;;;;   RefFrames[ row ][ col ][ list ], Mvs[ row ][ col ][ list ][ comp ]
;;;;   MotionFieldMvs[ ref ][ row >> 1 ][ col >> 1 ][ comp ] (ref 0..7)
;;;;   SavedMvs[ i ][ row ][ col ][ comp ], SavedRefFrames[ i ][ row ][ col ]
;;;;   SavedOrderHints[ i ][ ref ], OrderHints[ ref ], gm_params[ ref ][ j ]
;;;;   MfRefFrames[ row ][ col ], MfMvs[ row ][ col ][ comp ]
;;;;   Mv[ list ][ comp ]
;;;; The per-block arrays (RefStackMv[ idx ][ list ][ comp ], WeightStack,
;;;; GlobalMvs[ list ][ comp ], DrlCtxStack, CandList[ i ][ j ], RefIdMvs,
;;;; RefDiffMvs and their counts) are allocated here when they are nil.
;;;;
;;;; "RefFrames[ row ][ col ][ 0 ] has been written for this frame" (7.10.2.4,
;;;; 7.10.4.2) is tested as RefFrames[ row ][ col ][ 0 ] /= NONE (-1): the
;;;; frame-level code must fill RefFrames[ .. ][ .. ][ 0 ] with -1 before it
;;;; decodes the tiles of each frame.

(defpackage :clairn/media/av1-mvpred
  (:use :cl :clairn/util)
  (:import-from :clairn/media/av1-state
                #:*mi-row* #:*mi-col* #:*mi-size* #:*mi-rows* #:*mi-cols*
                #:*ref-frame* #:*mi-sizes* #:*ref-frames* #:*mvs* #:*is-inters*
                #:*y-modes* #:*gm-params* #:*gm-type* #:*mv*
                #:*allow-high-precision-mv* #:*force-integer-mv*
                #:*enable-order-hint* #:*order-hint-bits* #:*order-hint*
                #:*order-hints* #:*saved-order-hints* #:*saved-mvs*
                #:*saved-ref-frames* #:*ref-frame-sign-bias* #:*ref-frame-idx*
                #:*ref-mi-rows* #:*ref-mi-cols* #:*ref-frame-type*
                #:*ref-order-hint* #:*use-ref-frame-mvs* #:*avail-u* #:*avail-l*
                #:*motion-field-mvs* #:*pos-x8* #:*pos-y8*
                #:*num-mv-found* #:*new-mv-count* #:*global-mvs* #:*found-match*
                #:*close-matches* #:*total-matches* #:*weight-stack*
                #:*ref-stack-mv* #:*zero-mv-context* #:*drl-ctx-stack*
                #:*new-mv-context* #:*ref-mv-context*
                #:*ref-id-count* #:*ref-diff-count* #:*ref-id-mvs* #:*ref-diff-mvs*
                #:*num-samples* #:*num-samples-scanned* #:*cand-list*
                #:*mf-ref-frames* #:*mf-mvs*)
  (:import-from :clairn/media/av1-tables-data
                #:*num-4x4-blocks-wide* #:*num-4x4-blocks-high* #:*div-mult*
                #:+max-frame-distance+ #:+mfmv-stack-size+
                #:+max-offset-width+ #:+max-offset-height+
                #:+mi-size+ #:+mi-size-log2+ #:+max-ref-mv-stack-size+
                #:+ref-cat-level+ #:+mv-border+ #:+refmvs-limit+
                #:+least-squares-samples-max+ #:+warpedmodel-prec-bits+
                #:+intra-frame+ #:+last-frame+ #:+last2-frame+ #:+golden-frame+
                #:+bwdref-frame+ #:+altref2-frame+ #:+altref-frame+
                #:+identity+ #:+translation+ #:+globalmv+ #:+global-globalmv+
                #:+newmv+ #:+new-newmv+ #:+near-newmv+ #:+new-nearmv+
                #:+nearest-newmv+ #:+new-nearestmv+
                #:+key-frame+ #:+intra-only-frame+
                #:+block-8x8+ #:+block-64x64+)
  (:import-from :clairn/media/av1-common #:round2-signed #:clip3 #:is-inside)
  (:export #:get-relative-dist #:clamp-mv-row #:clamp-mv-col
           #:motion-field-estimation #:get-mv-projection #:get-block-position
           #:find-mv-stack #:lower-precision #:has-newmv
           #:has-overlappable-candidates #:find-warp-samples
           #:motion-field-motion-vector-storage #:ref-frame-written-p
           #:+invalid-mv+))
(in-package :clairn/media/av1-mvpred)

(defconstant +none+ -1 "The reference frame NONE.")
(defconstant +invalid-mv+ (- (ash 1 15)) "-1 << 15, an empty motion field entry.")

(defun block-width (size) (* 4 (aref *num-4x4-blocks-wide* size)))
(defun block-height (size) (* 4 (aref *num-4x4-blocks-high* size)))

;;; ---- helpers of the syntax (5.9.x, 5.11.x)

(defun get-relative-dist (a b)
  "get_relative_dist: the signed distance between two order hints."
  (if (or (not *enable-order-hint*) (eql *enable-order-hint* 0))
      0
      (let ((diff (- a b))
            (m (ash 1 (- *order-hint-bits* 1))))
        (- (logand diff (- m 1)) (logand diff m)))))

(defun clamp-mv-row (mvec border)
  (let* ((bh4 (aref *num-4x4-blocks-high* *mi-size*))
         (mb-to-top-edge (- (* *mi-row* +mi-size+ 8)))
         (mb-to-bottom-edge (* (- *mi-rows* bh4 *mi-row*) +mi-size+ 8)))
    (clip3 (- mb-to-top-edge border) (+ mb-to-bottom-edge border) mvec)))

(defun clamp-mv-col (mvec border)
  (let* ((bw4 (aref *num-4x4-blocks-wide* *mi-size*))
         (mb-to-left-edge (- (* *mi-col* +mi-size+ 8)))
         (mb-to-right-edge (* (- *mi-cols* bw4 *mi-col*) +mi-size+ 8)))
    (clip3 (- mb-to-left-edge border) (+ mb-to-right-edge border) mvec)))

(defun ref-frame-written-p (row col)
  "Whether RefFrames[ ROW ][ COL ][ 0 ] has been written for this frame."
  (/= (aref *ref-frames* row col 0) +none+))

;;; ---- 7.9 motion field estimation

(defun ensure-motion-field ()
  (let ((h8 (ash *mi-rows* -1)) (w8 (ash *mi-cols* -1)))
    (unless (and *motion-field-mvs*
                 (>= (array-dimension *motion-field-mvs* 1) h8)
                 (>= (array-dimension *motion-field-mvs* 2) w8))
      (setf *motion-field-mvs*
            (make-array (list 8 (max h8 1) (max w8 1) 2) :initial-element 0)))))

(defun motion-field-estimation ()
  "7.9.1: fill MotionFieldMvs from the saved motion vectors of the references."
  (ensure-motion-field)
  (let ((w8 (ash *mi-cols* -1))
        (h8 (ash *mi-rows* -1)))
    (loop for ref from +last-frame+ to +altref-frame+
          do (dotimes (y h8)
               (dotimes (x w8)
                 (setf (aref *motion-field-mvs* ref y x 0) +invalid-mv+
                       (aref *motion-field-mvs* ref y x 1) +invalid-mv+)))))
  (let* ((last-idx (aref *ref-frame-idx* 0))
         (cur-gold-order-hint (aref *order-hints* +golden-frame+))
         (last-alt-order-hint (aref *saved-order-hints* last-idx +altref-frame+))
         (use-last (/= last-alt-order-hint cur-gold-order-hint))
         (ref-stamp (- +mfmv-stack-size+ 2)))
    (when use-last
      (projection +last-frame+ -1))
    (when (> (get-relative-dist (aref *order-hints* +bwdref-frame+) *order-hint*) 0)
      (when (projection +bwdref-frame+ 1)
        (decf ref-stamp)))
    (when (> (get-relative-dist (aref *order-hints* +altref2-frame+) *order-hint*) 0)
      (when (projection +altref2-frame+ 1)
        (decf ref-stamp)))
    (when (and (> (get-relative-dist (aref *order-hints* +altref-frame+) *order-hint*) 0)
               (>= ref-stamp 0))
      (when (projection +altref-frame+ 1)
        (decf ref-stamp)))
    (when (>= ref-stamp 0)
      (projection +last2-frame+ -1))))

(defun projection (src dst-sign)
  "7.9.2: project the motion vectors of reference SRC; true if SRC was usable."
  (let ((src-idx (aref *ref-frame-idx* (- src +last-frame+)))
        (w8 (ash *mi-cols* -1))
        (h8 (ash *mi-rows* -1)))
    (when (or (/= (aref *ref-mi-rows* src-idx) *mi-rows*)
              (/= (aref *ref-mi-cols* src-idx) *mi-cols*)
              (= (aref *ref-frame-type* src-idx) +intra-only-frame+)
              (= (aref *ref-frame-type* src-idx) +key-frame+))
      (return-from projection nil))
    (dotimes (y8 h8)
      (dotimes (x8 w8)
        (let* ((row (+ (* 2 y8) 1))
               (col (+ (* 2 x8) 1))
               (src-ref (aref *saved-ref-frames* src-idx row col)))
          (when (> src-ref +intra-frame+)
            (let* ((ref-to-cur (get-relative-dist (aref *order-hints* src) *order-hint*))
                   (ref-offset (get-relative-dist
                                (aref *order-hints* src)
                                (aref *saved-order-hints* src-idx src-ref)))
                   (pos-valid (and (<= (abs ref-to-cur) +max-frame-distance+)
                                   (<= (abs ref-offset) +max-frame-distance+)
                                   (> ref-offset 0))))
              (when pos-valid
                (let ((mv0 (aref *saved-mvs* src-idx row col 0))
                      (mv1 (aref *saved-mvs* src-idx row col 1)))
                  (multiple-value-bind (p0 p1)
                      (get-mv-projection mv0 mv1 (* ref-to-cur dst-sign) ref-offset)
                    (when (get-block-position x8 y8 dst-sign p0 p1)
                      (loop for dst from +last-frame+ to +altref-frame+
                            do (let ((ref-to-dst (get-relative-dist
                                                  *order-hint* (aref *order-hints* dst))))
                                 (multiple-value-bind (q0 q1)
                                     (get-mv-projection mv0 mv1 ref-to-dst ref-offset)
                                   (setf (aref *motion-field-mvs* dst *pos-y8* *pos-x8* 0) q0
                                         (aref *motion-field-mvs* dst *pos-y8* *pos-x8* 1)
                                         q1)))))))))))))
    t))

(defun get-mv-projection (mv0 mv1 numerator denominator)
  "7.9.3: the motion vector (MV0, MV1) scaled by NUMERATOR / DENOMINATOR,
returned as two values."
  (let ((clipped-denominator (min +max-frame-distance+ denominator))
        (clipped-numerator (clip3 (- +max-frame-distance+) +max-frame-distance+ numerator)))
    (flet ((proj (v)
             (clip3 (+ (- (ash 1 14)) 1) (- (ash 1 14) 1)
                    (round2-signed (* v clipped-numerator
                                      (aref *div-mult* clipped-denominator))
                                   14))))
      (values (proj mv0) (proj mv1)))))

(defun get-block-position (x8 y8 dst-sign proj-mv0 proj-mv1)
  "7.9.4: set PosY8 and PosX8; return posValid as a boolean."
  (let ((pos-valid t))
    (flet ((project (v8 delta max8 max-off8)
             (let ((base8 (ash (ash v8 -3) 3))
                   (offset8 (if (>= delta 0)
                                (ash delta (- (+ 3 1 +mi-size-log2+)))
                                (- (ash (- delta) (- (+ 3 1 +mi-size-log2+)))))))
               (incf v8 (* dst-sign offset8))
               (when (or (< v8 0) (>= v8 max8)
                         (< v8 (- base8 max-off8))
                         (>= v8 (+ base8 8 max-off8)))
                 (setf pos-valid nil))
               v8)))
      (setf *pos-y8* (project y8 proj-mv0 (ash *mi-rows* -1) +max-offset-height+))
      (setf *pos-x8* (project x8 proj-mv1 (ash *mi-cols* -1) +max-offset-width+)))
    pos-valid))

;;; ---- 7.10.2 find MV stack

(defun ensure-stack-arrays ()
  (unless *ref-stack-mv*
    (setf *ref-stack-mv* (make-array (list +max-ref-mv-stack-size+ 2 2) :initial-element 0)))
  (unless *weight-stack*
    (setf *weight-stack* (make-array +max-ref-mv-stack-size+ :initial-element 0)))
  (unless *global-mvs*
    (setf *global-mvs* (make-array '(2 2) :initial-element 0)))
  (unless *drl-ctx-stack*
    (setf *drl-ctx-stack* (make-array +max-ref-mv-stack-size+ :initial-element 0)))
  (unless *ref-id-count*
    (setf *ref-id-count* (make-array 2 :initial-element 0)))
  (unless *ref-diff-count*
    (setf *ref-diff-count* (make-array 2 :initial-element 0)))
  (unless *ref-id-mvs*
    (setf *ref-id-mvs* (make-array '(2 2 2) :initial-element 0)))
  (unless *ref-diff-mvs*
    (setf *ref-diff-mvs* (make-array '(2 2 2) :initial-element 0))))

(defun lower-precision (v)
  "7.10.2.10 on one component V of a motion vector; returns the new value."
  (cond ((eql *allow-high-precision-mv* 1) v)
        ((eql *force-integer-mv* 1)
         (let ((a-int (ash (+ (abs v) 3) -3)))
           (if (> v 0) (ash a-int 3) (- (ash a-int 3)))))
        ((oddp v) (if (> v 0) (- v 1) (+ v 1)))
        (t v)))

(defun has-newmv (mode)
  (or (= mode +newmv+) (= mode +new-newmv+) (= mode +near-newmv+)
      (= mode +new-nearmv+) (= mode +nearest-newmv+) (= mode +new-nearestmv+)))

(defun find-mv-stack (is-compound)
  "7.10.2: build RefStackMv, WeightStack and NumMvFound and the contexts
NewMvContext, RefMvContext, ZeroMvContext and DrlCtxStack.  IS-COMPOUND is 0 or 1."
  (ensure-stack-arrays)
  (let ((bw4 (aref *num-4x4-blocks-wide* *mi-size*))
        (bh4 (aref *num-4x4-blocks-high* *mi-size*))
        (found-above-match 0) (found-left-match 0)
        (num-nearest 0) (num-new 0))
    (setf *num-mv-found* 0
          *new-mv-count* 0)
    (multiple-value-bind (m0 m1) (setup-global-mv 0)
      (setf (aref *global-mvs* 0 0) m0 (aref *global-mvs* 0 1) m1))
    (when (= is-compound 1)
      (multiple-value-bind (m0 m1) (setup-global-mv 1)
        (setf (aref *global-mvs* 1 0) m0 (aref *global-mvs* 1 1) m1)))
    (setf *found-match* 0)
    (scan-row -1 is-compound)
    (setf found-above-match *found-match* *found-match* 0)
    (scan-col -1 is-compound)
    (setf found-left-match *found-match* *found-match* 0)
    (when (<= (max bw4 bh4) 16)
      (scan-point -1 bw4 is-compound))
    (when (= *found-match* 1) (setf found-above-match 1))
    (setf *close-matches* (+ found-above-match found-left-match))
    (setf num-nearest *num-mv-found*
          num-new *new-mv-count*)
    (dotimes (idx num-nearest)
      (incf (aref *weight-stack* idx) +ref-cat-level+))
    (setf *zero-mv-context* 0)
    (when (eql *use-ref-frame-mvs* 1)
      (temporal-scan is-compound))
    (scan-point -1 -1 is-compound)
    (when (= *found-match* 1) (setf found-above-match 1))
    (setf *found-match* 0)
    (scan-row -3 is-compound)
    (when (= *found-match* 1) (setf found-above-match 1))
    (setf *found-match* 0)
    (scan-col -3 is-compound)
    (when (= *found-match* 1) (setf found-left-match 1))
    (setf *found-match* 0)
    (when (> bh4 1) (scan-row -5 is-compound))
    (when (= *found-match* 1) (setf found-above-match 1))
    (setf *found-match* 0)
    (when (> bw4 1) (scan-col -5 is-compound))
    (when (= *found-match* 1) (setf found-left-match 1))
    (setf *total-matches* (+ found-above-match found-left-match))
    (sort-stack 0 num-nearest is-compound)
    (sort-stack num-nearest *num-mv-found* is-compound)
    (when (< *num-mv-found* 2)
      (extra-search is-compound))
    (context-and-clamping is-compound num-new)))

(defun setup-global-mv (ref-list)
  "7.10.2.1: the global motion vector of RefFrame[ REF-LIST ], as two values."
  (let* ((ref (aref *ref-frame* ref-list))
         (typ (if (/= ref +intra-frame+) (aref *gm-type* ref) +identity+))
         (bw (block-width *mi-size*))
         (bh (block-height *mi-size*))
         (mv0 0) (mv1 0))
    (cond ((or (= ref +intra-frame+) (= typ +identity+)))
          ((= typ +translation+)
           (setf mv0 (ash (aref *gm-params* ref 0) (- (- +warpedmodel-prec-bits+ 3)))
                 mv1 (ash (aref *gm-params* ref 1) (- (- +warpedmodel-prec-bits+ 3)))))
          (t
           (let* ((x (+ (* *mi-col* +mi-size+) (floor bw 2) -1))
                  (y (+ (* *mi-row* +mi-size+) (floor bh 2) -1))
                  (xc (+ (* (- (aref *gm-params* ref 2) (ash 1 +warpedmodel-prec-bits+)) x)
                         (* (aref *gm-params* ref 3) y)
                         (aref *gm-params* ref 0)))
                  (yc (+ (* (aref *gm-params* ref 4) x)
                         (* (- (aref *gm-params* ref 5) (ash 1 +warpedmodel-prec-bits+)) y)
                         (aref *gm-params* ref 1))))
             (if (eql *allow-high-precision-mv* 1)
                 (setf mv0 (round2-signed yc (- +warpedmodel-prec-bits+ 3))
                       mv1 (round2-signed xc (- +warpedmodel-prec-bits+ 3)))
                 (setf mv0 (* 2 (round2-signed yc (- +warpedmodel-prec-bits+ 2)))
                       mv1 (* 2 (round2-signed xc (- +warpedmodel-prec-bits+ 2))))))))
    (values (lower-precision mv0) (lower-precision mv1))))

(defun scan-row (delta-row is-compound)
  "7.10.2.2"
  (let* ((bw4 (aref *num-4x4-blocks-wide* *mi-size*))
         (end4 (min bw4 (- *mi-cols* *mi-col*) 16))
         (delta-col 0)
         (use-step16 (>= bw4 16)))
    (when (> (abs delta-row) 1)
      (incf delta-row (logand *mi-row* 1))
      (setf delta-col (- 1 (logand *mi-col* 1))))
    (let ((i 0))
      (loop while (< i end4)
            do (let ((mv-row (+ *mi-row* delta-row))
                     (mv-col (+ *mi-col* delta-col i)))
                 (unless (is-inside mv-row mv-col)
                   (return))
                 (let ((len (min bw4 (aref *num-4x4-blocks-wide*
                                           (aref *mi-sizes* mv-row mv-col)))))
                   (when (> (abs delta-row) 1) (setf len (max 2 len)))
                   (when use-step16 (setf len (max 4 len)))
                   (add-ref-mv-candidate mv-row mv-col is-compound (* len 2))
                   (incf i len)))))))

(defun scan-col (delta-col is-compound)
  "7.10.2.3"
  (let* ((bh4 (aref *num-4x4-blocks-high* *mi-size*))
         (end4 (min bh4 (- *mi-rows* *mi-row*) 16))
         (delta-row 0)
         (use-step16 (>= bh4 16)))
    (when (> (abs delta-col) 1)
      (setf delta-row (- 1 (logand *mi-row* 1)))
      (incf delta-col (logand *mi-col* 1)))
    (let ((i 0))
      (loop while (< i end4)
            do (let ((mv-row (+ *mi-row* delta-row i))
                     (mv-col (+ *mi-col* delta-col)))
                 (unless (is-inside mv-row mv-col)
                   (return))
                 (let ((len (min bh4 (aref *num-4x4-blocks-high*
                                           (aref *mi-sizes* mv-row mv-col)))))
                   (when (> (abs delta-col) 1) (setf len (max 2 len)))
                   (when use-step16 (setf len (max 4 len)))
                   (add-ref-mv-candidate mv-row mv-col is-compound (* len 2))
                   (incf i len)))))))

(defun scan-point (delta-row delta-col is-compound)
  "7.10.2.4"
  (let ((mv-row (+ *mi-row* delta-row))
        (mv-col (+ *mi-col* delta-col)))
    (when (and (is-inside mv-row mv-col)
               (ref-frame-written-p mv-row mv-col))
      (add-ref-mv-candidate mv-row mv-col is-compound 4))))

(defun temporal-scan (is-compound)
  "7.10.2.5"
  (let* ((bw4 (aref *num-4x4-blocks-wide* *mi-size*))
         (bh4 (aref *num-4x4-blocks-high* *mi-size*))
         (step-w4 (if (>= bw4 16) 4 2))
         (step-h4 (if (>= bh4 16) 4 2)))
    (loop for delta-row from 0 below (min bh4 16) by step-h4
          do (loop for delta-col from 0 below (min bw4 16) by step-w4
                   do (add-tpl-ref-mv delta-row delta-col is-compound)))
    (let ((allow-extension
            (and (>= bh4 (aref *num-4x4-blocks-high* +block-8x8+))
                 (< bh4 (aref *num-4x4-blocks-high* +block-64x64+))
                 (>= bw4 (aref *num-4x4-blocks-wide* +block-8x8+))
                 (< bw4 (aref *num-4x4-blocks-wide* +block-64x64+)))))
      (when allow-extension
        (dolist (pos (list (list bh4 -2) (list bh4 bw4) (list (- bh4 2) bw4)))
          (destructuring-bind (delta-row delta-col) pos
            (when (check-sb-border delta-row delta-col)
              (add-tpl-ref-mv delta-row delta-col is-compound))))))))

(defun check-sb-border (delta-row delta-col)
  (let ((row (+ (logand *mi-row* 15) delta-row))
        (col (+ (logand *mi-col* 15) delta-col)))
    (and (>= row 0) (< row 16) (>= col 0) (< col 16))))

(defun add-tpl-ref-mv (delta-row delta-col is-compound)
  "7.10.2.6 temporal sample process."
  (let ((mv-row (logior (+ *mi-row* delta-row) 1))
        (mv-col (logior (+ *mi-col* delta-col) 1)))
    (unless (is-inside mv-row mv-col)
      (return-from add-tpl-ref-mv))
    (let ((x8 (ash mv-col -1))
          (y8 (ash mv-row -1))
          (at-origin (and (= delta-row 0) (= delta-col 0))))
      (when at-origin
        (setf *zero-mv-context* 1))
      (if (= is-compound 0)
          (let ((ref (aref *ref-frame* 0)))
            (when (= (aref *motion-field-mvs* ref y8 x8 0) +invalid-mv+)
              (return-from add-tpl-ref-mv))
            (let ((c0 (lower-precision (aref *motion-field-mvs* ref y8 x8 0)))
                  (c1 (lower-precision (aref *motion-field-mvs* ref y8 x8 1))))
              (when at-origin
                (setf *zero-mv-context*
                      (if (or (>= (abs (- c0 (aref *global-mvs* 0 0))) 16)
                              (>= (abs (- c1 (aref *global-mvs* 0 1))) 16))
                          1 0)))
              (let ((idx (loop for idx from 0 below *num-mv-found*
                               when (and (= c0 (aref *ref-stack-mv* idx 0 0))
                                         (= c1 (aref *ref-stack-mv* idx 0 1)))
                                 return idx)))
                (cond (idx (incf (aref *weight-stack* idx) 2))
                      ((< *num-mv-found* +max-ref-mv-stack-size+)
                       (setf (aref *ref-stack-mv* *num-mv-found* 0 0) c0
                             (aref *ref-stack-mv* *num-mv-found* 0 1) c1
                             (aref *weight-stack* *num-mv-found*) 2)
                       (incf *num-mv-found*))))))
          (let ((ref0 (aref *ref-frame* 0))
                (ref1 (aref *ref-frame* 1)))
            (when (= (aref *motion-field-mvs* ref0 y8 x8 0) +invalid-mv+)
              (return-from add-tpl-ref-mv))
            (when (= (aref *motion-field-mvs* ref1 y8 x8 0) +invalid-mv+)
              (return-from add-tpl-ref-mv))
            (let ((a0 (lower-precision (aref *motion-field-mvs* ref0 y8 x8 0)))
                  (a1 (lower-precision (aref *motion-field-mvs* ref0 y8 x8 1)))
                  (b0 (lower-precision (aref *motion-field-mvs* ref1 y8 x8 0)))
                  (b1 (lower-precision (aref *motion-field-mvs* ref1 y8 x8 1))))
              (when at-origin
                (setf *zero-mv-context*
                      (if (or (>= (abs (- a0 (aref *global-mvs* 0 0))) 16)
                              (>= (abs (- a1 (aref *global-mvs* 0 1))) 16)
                              (>= (abs (- b0 (aref *global-mvs* 1 0))) 16)
                              (>= (abs (- b1 (aref *global-mvs* 1 1))) 16))
                          1 0)))
              (let ((idx (loop for idx from 0 below *num-mv-found*
                               when (and (= a0 (aref *ref-stack-mv* idx 0 0))
                                         (= a1 (aref *ref-stack-mv* idx 0 1))
                                         (= b0 (aref *ref-stack-mv* idx 1 0))
                                         (= b1 (aref *ref-stack-mv* idx 1 1)))
                                 return idx)))
                (cond (idx (incf (aref *weight-stack* idx) 2))
                      ((< *num-mv-found* +max-ref-mv-stack-size+)
                       (setf (aref *ref-stack-mv* *num-mv-found* 0 0) a0
                             (aref *ref-stack-mv* *num-mv-found* 0 1) a1
                             (aref *ref-stack-mv* *num-mv-found* 1 0) b0
                             (aref *ref-stack-mv* *num-mv-found* 1 1) b1
                             (aref *weight-stack* *num-mv-found*) 2)
                       (incf *num-mv-found*))))))))))

(defun add-ref-mv-candidate (mv-row mv-col is-compound weight)
  "7.10.2.7 add reference motion vector process."
  (when (eql (aref *is-inters* mv-row mv-col) 0)
    (return-from add-ref-mv-candidate))
  (if (= is-compound 0)
      (dotimes (cand-list 2)
        (when (= (aref *ref-frames* mv-row mv-col cand-list) (aref *ref-frame* 0))
          (search-stack mv-row mv-col cand-list weight)))
      (when (and (= (aref *ref-frames* mv-row mv-col 0) (aref *ref-frame* 0))
                 (= (aref *ref-frames* mv-row mv-col 1) (aref *ref-frame* 1)))
        (compound-search-stack mv-row mv-col weight))))

(defun search-stack (mv-row mv-col cand-list weight)
  "7.10.2.8"
  (let* ((cand-mode (aref *y-modes* mv-row mv-col))
         (cand-size (aref *mi-sizes* mv-row mv-col))
         (large (>= (min (block-width cand-size) (block-height cand-size)) 8))
         (c0 0) (c1 0))
    (if (and (or (= cand-mode +globalmv+) (= cand-mode +global-globalmv+))
             (> (aref *gm-type* (aref *ref-frame* 0)) +translation+)
             large)
        (setf c0 (aref *global-mvs* 0 0) c1 (aref *global-mvs* 0 1))
        (setf c0 (aref *mvs* mv-row mv-col cand-list 0)
              c1 (aref *mvs* mv-row mv-col cand-list 1)))
    (setf c0 (lower-precision c0) c1 (lower-precision c1))
    (when (has-newmv cand-mode)
      (incf *new-mv-count*))
    (setf *found-match* 1)
    (let ((idx (loop for idx from 0 below *num-mv-found*
                     when (and (= c0 (aref *ref-stack-mv* idx 0 0))
                               (= c1 (aref *ref-stack-mv* idx 0 1)))
                       return idx)))
      (cond (idx (incf (aref *weight-stack* idx) weight))
            ((< *num-mv-found* +max-ref-mv-stack-size+)
             (setf (aref *ref-stack-mv* *num-mv-found* 0 0) c0
                   (aref *ref-stack-mv* *num-mv-found* 0 1) c1
                   (aref *weight-stack* *num-mv-found*) weight)
             (incf *num-mv-found*))))))

(defun compound-search-stack (mv-row mv-col weight)
  "7.10.2.9"
  (let ((cand (make-array '(2 2)))
        (cand-mode (aref *y-modes* mv-row mv-col)))
    (dotimes (l 2)
      (dotimes (c 2)
        (setf (aref cand l c) (aref *mvs* mv-row mv-col l c))))
    (when (= cand-mode +global-globalmv+)
      (dotimes (ref-list 2)
        (when (> (aref *gm-type* (aref *ref-frame* ref-list)) +translation+)
          (setf (aref cand ref-list 0) (aref *global-mvs* ref-list 0)
                (aref cand ref-list 1) (aref *global-mvs* ref-list 1)))))
    (dotimes (l 2)
      (dotimes (c 2)
        (setf (aref cand l c) (lower-precision (aref cand l c)))))
    (setf *found-match* 1)
    (let ((idx (loop for idx from 0 below *num-mv-found*
                     when (and (= (aref cand 0 0) (aref *ref-stack-mv* idx 0 0))
                               (= (aref cand 0 1) (aref *ref-stack-mv* idx 0 1))
                               (= (aref cand 1 0) (aref *ref-stack-mv* idx 1 0))
                               (= (aref cand 1 1) (aref *ref-stack-mv* idx 1 1)))
                       return idx)))
      (cond (idx (incf (aref *weight-stack* idx) weight))
            ((< *num-mv-found* +max-ref-mv-stack-size+)
             (dotimes (l 2)
               (dotimes (c 2)
                 (setf (aref *ref-stack-mv* *num-mv-found* l c) (aref cand l c))))
             (setf (aref *weight-stack* *num-mv-found*) weight)
             (incf *num-mv-found*))))
    (when (has-newmv cand-mode)
      (incf *new-mv-count*))))

(defun sort-stack (start end is-compound)
  "7.10.2.11 sorting process: a stable bubble sort by weight."
  (flet ((swap-stack (i j)
           (rotatef (aref *weight-stack* i) (aref *weight-stack* j))
           (dotimes (list (+ 1 is-compound))
             (dotimes (comp 2)
               (rotatef (aref *ref-stack-mv* i list comp)
                        (aref *ref-stack-mv* j list comp))))))
    (loop while (> end start)
          do (let ((new-end start))
               (loop for idx from (+ start 1) below end
                     do (when (< (aref *weight-stack* (- idx 1)) (aref *weight-stack* idx))
                          (swap-stack (- idx 1) idx)
                          (setf new-end idx)))
               (setf end new-end)))))

(defun extra-search (is-compound)
  "7.10.2.12"
  (dotimes (list 2)
    (setf (aref *ref-id-count* list) 0
          (aref *ref-diff-count* list) 0))
  (let* ((w4 (min 16 (aref *num-4x4-blocks-wide* *mi-size*)))
         (h4 (min 16 (aref *num-4x4-blocks-high* *mi-size*)))
         (w4 (min w4 (- *mi-cols* *mi-col*)))
         (h4 (min h4 (- *mi-rows* *mi-row*)))
         (num4x4 (min w4 h4)))
    (dotimes (pass 2)
      (let ((idx 0))
        (loop while (and (< idx num4x4) (< *num-mv-found* 2))
              do (let ((mv-row (if (= pass 0) (- *mi-row* 1) (+ *mi-row* idx)))
                       (mv-col (if (= pass 0) (+ *mi-col* idx) (- *mi-col* 1))))
                   (unless (is-inside mv-row mv-col)
                     (return))
                   (add-extra-mv-candidate mv-row mv-col is-compound)
                   (incf idx (if (= pass 0)
                                 (aref *num-4x4-blocks-wide* (aref *mi-sizes* mv-row mv-col))
                                 (aref *num-4x4-blocks-high* (aref *mi-sizes* mv-row mv-col)))))))))
  (if (= is-compound 1)
      ;; combinedMvs[ compCount ][ list ][ comp ]
      (let ((combined (make-array '(2 2 2) :initial-element 0)))
        (dotimes (list 2)
          (let ((comp-count 0))
            (flet ((put (c0 c1)
                     (setf (aref combined comp-count list 0) c0
                           (aref combined comp-count list 1) c1)
                     (incf comp-count)))
              (dotimes (idx (aref *ref-id-count* list))
                (put (aref *ref-id-mvs* list idx 0) (aref *ref-id-mvs* list idx 1)))
              (loop for idx from 0
                    while (and (< idx (aref *ref-diff-count* list)) (< comp-count 2))
                    do (put (aref *ref-diff-mvs* list idx 0) (aref *ref-diff-mvs* list idx 1)))
              (loop while (< comp-count 2)
                    do (put (aref *global-mvs* list 0) (aref *global-mvs* list 1))))))
        (flet ((push-combined (k)
                 (dotimes (list 2)
                   (dotimes (comp 2)
                     (setf (aref *ref-stack-mv* *num-mv-found* list comp)
                           (aref combined k list comp))))
                 (setf (aref *weight-stack* *num-mv-found*) 2)
                 (incf *num-mv-found*)))
          (if (= *num-mv-found* 1)
              (push-combined
               (if (and (= (aref combined 0 0 0) (aref *ref-stack-mv* 0 0 0))
                        (= (aref combined 0 0 1) (aref *ref-stack-mv* 0 0 1))
                        (= (aref combined 0 1 0) (aref *ref-stack-mv* 0 1 0))
                        (= (aref combined 0 1 1) (aref *ref-stack-mv* 0 1 1)))
                   1 0))
              (dotimes (k 2) (push-combined k)))))
      (loop for idx from *num-mv-found* below 2
            do (setf (aref *ref-stack-mv* idx 0 0) (aref *global-mvs* 0 0)
                     (aref *ref-stack-mv* idx 0 1) (aref *global-mvs* 0 1)))))

(defun add-extra-mv-candidate (mv-row mv-col is-compound)
  "7.10.2.13"
  (if (= is-compound 1)
      (dotimes (cand-list 2)
        (let ((cand-ref (aref *ref-frames* mv-row mv-col cand-list)))
          (when (> cand-ref +intra-frame+)
            (dotimes (list 2)
              (let ((c0 (aref *mvs* mv-row mv-col cand-list 0))
                    (c1 (aref *mvs* mv-row mv-col cand-list 1)))
                (cond ((and (= cand-ref (aref *ref-frame* list))
                            (< (aref *ref-id-count* list) 2))
                       (let ((n (aref *ref-id-count* list)))
                         (setf (aref *ref-id-mvs* list n 0) c0
                               (aref *ref-id-mvs* list n 1) c1)
                         (incf (aref *ref-id-count* list))))
                      ((< (aref *ref-diff-count* list) 2)
                       (when (/= (aref *ref-frame-sign-bias* cand-ref)
                                 (aref *ref-frame-sign-bias* (aref *ref-frame* list)))
                         (setf c0 (- c0) c1 (- c1)))
                       (let ((n (aref *ref-diff-count* list)))
                         (setf (aref *ref-diff-mvs* list n 0) c0
                               (aref *ref-diff-mvs* list n 1) c1)
                         (incf (aref *ref-diff-count* list))))))))))
      (dotimes (cand-list 2)
        (let ((cand-ref (aref *ref-frames* mv-row mv-col cand-list)))
          (when (> cand-ref +intra-frame+)
            (let ((c0 (aref *mvs* mv-row mv-col cand-list 0))
                  (c1 (aref *mvs* mv-row mv-col cand-list 1)))
              (when (/= (aref *ref-frame-sign-bias* cand-ref)
                        (aref *ref-frame-sign-bias* (aref *ref-frame* 0)))
                (setf c0 (- c0) c1 (- c1)))
              (unless (loop for idx from 0 below *num-mv-found*
                            thereis (and (= c0 (aref *ref-stack-mv* idx 0 0))
                                         (= c1 (aref *ref-stack-mv* idx 0 1))))
                (let ((idx *num-mv-found*))
                  (setf (aref *ref-stack-mv* idx 0 0) c0
                        (aref *ref-stack-mv* idx 0 1) c1
                        (aref *weight-stack* idx) 2)
                  (incf *num-mv-found*)))))))))

(defun context-and-clamping (is-compound num-new)
  "7.10.2.14"
  (let ((bw (block-width *mi-size*))
        (bh (block-height *mi-size*))
        (num-lists (if (= is-compound 1) 2 1)))
    (dotimes (idx *num-mv-found*)
      (let ((z 0))
        (when (< (+ idx 1) *num-mv-found*)
          (let ((w0 (aref *weight-stack* idx))
                (w1 (aref *weight-stack* (+ idx 1))))
            (if (>= w0 +ref-cat-level+)
                (when (< w1 +ref-cat-level+) (setf z 1))
                (setf z 2))))
        (setf (aref *drl-ctx-stack* idx) z)))
    (dotimes (list num-lists)
      (dotimes (idx *num-mv-found*)
        (setf (aref *ref-stack-mv* idx list 0)
              (clamp-mv-row (aref *ref-stack-mv* idx list 0) (+ +mv-border+ (* bh 8)))
              (aref *ref-stack-mv* idx list 1)
              (clamp-mv-col (aref *ref-stack-mv* idx list 1) (+ +mv-border+ (* bw 8))))))
    (cond ((= *close-matches* 0)
           (setf *new-mv-context* (min *total-matches* 1)
                 *ref-mv-context* *total-matches*))
          ((= *close-matches* 1)
           (setf *new-mv-context* (- 3 (min num-new 1))
                 *ref-mv-context* (+ 2 *total-matches*)))
          (t
           (setf *new-mv-context* (- 5 (min num-new 1))
                 *ref-mv-context* 5)))))

;;; ---- 7.10.3 has overlappable candidates

(defun has-overlappable-candidates ()
  "7.10.3: 1 if an inter block is above or to the left, else 0."
  (when (eql *avail-u* 1)
    (let ((w4 (aref *num-4x4-blocks-wide* *mi-size*)))
      (loop for x4 from *mi-col* below (min *mi-cols* (+ *mi-col* w4)) by 2
            do (when (> (aref *ref-frames* (- *mi-row* 1) (logior x4 1) 0) +intra-frame+)
                 (return-from has-overlappable-candidates 1)))))
  (when (eql *avail-l* 1)
    (let ((h4 (aref *num-4x4-blocks-high* *mi-size*)))
      (loop for y4 from *mi-row* below (min *mi-rows* (+ *mi-row* h4)) by 2
            do (when (> (aref *ref-frames* (logior y4 1) (- *mi-col* 1) 0) +intra-frame+)
                 (return-from has-overlappable-candidates 1)))))
  0)

;;; ---- 7.10.4 find warp samples

(defun find-warp-samples ()
  "7.10.4: set NumSamples, NumSamplesScanned and CandList[ i ][ 0..3 ]."
  (unless *cand-list*
    (setf *cand-list* (make-array (list +least-squares-samples-max+ 4) :initial-element 0)))
  (setf *num-samples* 0
        *num-samples-scanned* 0)
  (let ((w4 (aref *num-4x4-blocks-wide* *mi-size*))
        (h4 (aref *num-4x4-blocks-high* *mi-size*))
        (do-top-left t)
        (do-top-right t))
    (when (eql *avail-u* 1)
      (let* ((src-size (aref *mi-sizes* (- *mi-row* 1) *mi-col*))
             (src-w (aref *num-4x4-blocks-wide* src-size)))
        (if (<= w4 src-w)
            (let ((col-offset (- (logand *mi-col* (- src-w 1)))))
              (when (< col-offset 0) (setf do-top-left nil))
              (when (> (+ col-offset src-w) w4) (setf do-top-right nil))
              (add-sample -1 0))
            (let ((i 0))
              (loop while (< i (min w4 (- *mi-cols* *mi-col*)))
                    do (let* ((src-size (aref *mi-sizes* (- *mi-row* 1) (+ *mi-col* i)))
                              (src-w (aref *num-4x4-blocks-wide* src-size))
                              (mi-step (min w4 src-w)))
                         (add-sample -1 i)
                         (incf i mi-step)))))))
    (when (eql *avail-l* 1)
      (let* ((src-size (aref *mi-sizes* *mi-row* (- *mi-col* 1)))
             (src-h (aref *num-4x4-blocks-high* src-size)))
        (if (<= h4 src-h)
            (let ((row-offset (- (logand *mi-row* (- src-h 1)))))
              (when (< row-offset 0) (setf do-top-left nil))
              (add-sample 0 -1))
            (let ((i 0))
              (loop while (< i (min h4 (- *mi-rows* *mi-row*)))
                    do (let* ((src-size (aref *mi-sizes* (+ *mi-row* i) (- *mi-col* 1)))
                              (src-h (aref *num-4x4-blocks-high* src-size))
                              (mi-step (min h4 src-h)))
                         (add-sample i -1)
                         (incf i mi-step)))))))
    (when do-top-left
      (add-sample -1 -1))
    (when (and do-top-right (<= (max w4 h4) 16))
      (add-sample -1 w4))
    (when (and (= *num-samples* 0) (> *num-samples-scanned* 0))
      (setf *num-samples* 1))))

(defun add-sample (delta-row delta-col)
  "7.10.4.2"
  (when (>= *num-samples-scanned* +least-squares-samples-max+)
    (return-from add-sample))
  (let ((mv-row (+ *mi-row* delta-row))
        (mv-col (+ *mi-col* delta-col)))
    (unless (and (is-inside mv-row mv-col)
                 (ref-frame-written-p mv-row mv-col)
                 (= (aref *ref-frames* mv-row mv-col 0) (aref *ref-frame* 0))
                 (= (aref *ref-frames* mv-row mv-col 1) +none+))
      (return-from add-sample))
    (let* ((cand-sz (aref *mi-sizes* mv-row mv-col))
           (cand-w4 (aref *num-4x4-blocks-wide* cand-sz))
           (cand-h4 (aref *num-4x4-blocks-high* cand-sz))
           (cand-row (logand mv-row (lognot (- cand-h4 1))))
           (cand-col (logand mv-col (lognot (- cand-w4 1))))
           (mid-y (+ (* cand-row 4) (* cand-h4 2) -1))
           (mid-x (+ (* cand-col 4) (* cand-w4 2) -1))
           (threshold (clip3 16 112 (max (block-width *mi-size*) (block-height *mi-size*))))
           (cmv0 (aref *mvs* cand-row cand-col 0 0))
           (cmv1 (aref *mvs* cand-row cand-col 0 1))
           (mv-diff-row (abs (- cmv0 (aref *mv* 0 0))))
           (mv-diff-col (abs (- cmv1 (aref *mv* 0 1))))
           (valid (<= (+ mv-diff-row mv-diff-col) threshold)))
      (incf *num-samples-scanned*)
      (when (and (not valid) (> *num-samples-scanned* 1))
        (return-from add-sample))
      (setf (aref *cand-list* *num-samples* 0) (* mid-y 8)
            (aref *cand-list* *num-samples* 1) (* mid-x 8)
            (aref *cand-list* *num-samples* 2) (+ (* mid-y 8) cmv0)
            (aref *cand-list* *num-samples* 3) (+ (* mid-x 8) cmv1))
      (when valid
        (incf *num-samples*)))))

;;; ---- 7.19 motion field motion vector storage

(defun motion-field-motion-vector-storage ()
  "7.19: fill MfRefFrames and MfMvs from RefFrames and Mvs for the frame."
  (dotimes (row *mi-rows*)
    (dotimes (col *mi-cols*)
      (setf (aref *mf-ref-frames* row col) +none+
            (aref *mf-mvs* row col 0) 0
            (aref *mf-mvs* row col 1) 0)
      (dotimes (list 2)
        (let ((r (aref *ref-frames* row col list)))
          (when (> r +intra-frame+)
            (let* ((ref-idx (aref *ref-frame-idx* (- r +last-frame+)))
                   (dist (get-relative-dist (aref *ref-order-hint* ref-idx) *order-hint*)))
              (when (< dist 0)
                (let ((mv-row (aref *mvs* row col list 0))
                      (mv-col (aref *mvs* row col list 1)))
                  (when (and (<= (abs mv-row) +refmvs-limit+)
                             (<= (abs mv-col) +refmvs-limit+))
                    (setf (aref *mf-ref-frames* row col) r
                          (aref *mf-mvs* row col 0) mv-row
                          (aref *mf-mvs* row col 1) mv-col)))))))))))
