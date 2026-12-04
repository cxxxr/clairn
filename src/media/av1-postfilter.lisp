;;;; The in-loop filters that run after the tiles of an AV1 frame are
;;;; decoded (7.14 to 7.17 of the specification): the loop filter
;;;; (deblocking), CDEF, the superres upscaling and the loop restoration
;;;; (Wiener and self guided filters), and the sequence in which the decode
;;;; frame wrapup process (7.4) chains them.
;;;;
;;;; Mode info is read from the frame-sized arrays of av1-state indexed in
;;;; 4x4 (MI) units: MiSizes, Skips, RefFrames, YModes, SegmentIds, DeltaLFs
;;;; [ row ][ col ][ 0..3 ], LoopfilterTxSizes [ plane ][ row >> subY ][ col
;;;; >> subX ], and cdef_idx [ row ][ col ] where only the entries at the top
;;;; left of each 64x64 block (row and col multiples of 16) are read.

(defpackage :clairn/media/av1-postfilter
  (:use :cl :clairn/util)
  (:import-from :clairn/media/av1-state
                #:*curr-frame* #:*cdef-frame* #:*upscaled-cdef-frame*
                #:*upscaled-curr-frame* #:*lr-frame*
                #:*num-planes* #:*subsampling-x* #:*subsampling-y* #:*bit-depth*
                #:*mi-rows* #:*mi-cols* #:*frame-width* #:*frame-height*
                #:*upscaled-width* #:*use-superres*
                #:*mi-sizes* #:*loopfilter-tx-sizes* #:*skips* #:*ref-frames*
                #:*y-modes* #:*segment-ids*
                #:*delta-lf-multi* #:*loop-filter-level* #:*loop-filter-sharpness*
                #:*loop-filter-delta-enabled* #:*loop-filter-ref-deltas*
                #:*loop-filter-mode-deltas*
                #:*segmentation-enabled* #:*feature-enabled* #:*feature-data*
                #:*cdef-idx* #:*cdef-damping* #:*cdef-y-pri-strength*
                #:*cdef-y-sec-strength* #:*cdef-uv-pri-strength*
                #:*cdef-uv-sec-strength*
                #:*uses-lr* #:*frame-restoration-type* #:*loop-restoration-size*
                #:*lr-type* #:*lr-wiener* #:*lr-sgr-set* #:*lr-sgr-xqd*
                #:*stripe-start-y* #:*stripe-end-y* #:*plane-end-x* #:*plane-end-y*)
  (:import-from :clairn/media/av1-tables-data
                #:*num-4x4-blocks-wide* #:*num-4x4-blocks-high*
                #:*tx-width* #:*tx-height*
                #:*cdef-uv-dir* #:*div-table* #:*cdef-pri-taps* #:*cdef-sec-taps*
                #:*cdef-directions* #:*upscale-filter* #:*sgr-params*
                #:+mi-size+ #:+mi-size-log2+ #:+intra-frame+ #:+max-loop-filter+
                #:+seg-lvl-alt-lf-y-v+ #:+nearestmv+ #:+globalmv+ #:+global-globalmv+
                #:+block-8x8+ #:+block-64x64+ #:+filter-bits+
                #:+restore-none+ #:+restore-wiener+ #:+restore-sgrproj+
                #:+sgrproj-mtable-bits+ #:+sgrproj-prj-bits+ #:+sgrproj-recip-bits+
                #:+sgrproj-rst-bits+ #:+sgrproj-sgr-bits+
                #:+superres-scale-bits+ #:+superres-scale-mask+
                #:+superres-extra-bits+ #:+superres-filter-taps+
                #:+superres-filter-offset+)
  (:import-from :clairn/media/av1-common
                #:round2 #:clip3 #:clip1 #:floor-log2 #:get-plane-residual-size
                #:make-frame-planes)
  (:export #:*delta-lfs*
           #:postfilter-frame
           #:loop-filter-frame #:loop-filter-plane-pass #:edge-loop-filter
           #:cdef-frame #:cdef-block
           #:upscaling-process
           #:loop-restoration-frame #:loop-restore-block
           #:copy-frame))
(in-package :clairn/media/av1-postfilter)

(defvar *delta-lfs* nil
  "DeltaLFs[ row ][ col ][ i ] (i below FRAME_LF_COUNT), set by decode_block.")

(deftype plane () '(simple-array (unsigned-byte 16) (* *)))

(defun copy-frame (frame)
  "A fresh frame with the planes of FRAME copied."
  (map 'vector (lambda (p)
                 (let ((new (make-array (array-dimensions p)
                                        :element-type '(unsigned-byte 16))))
                   (dotimes (i (array-total-size p) new)
                     (setf (row-major-aref new i) (row-major-aref p i)))))
       frame))

(defun blank-frame-like (frame)
  (map 'vector (lambda (p)
                 (make-array (array-dimensions p) :element-type '(unsigned-byte 16)
                                                  :initial-element 0))
       frame))

;;; ---- 7.4: the post-processing steps of the decode frame wrapup

(defun postfilter-frame ()
  "Steps 1 to 5 of the decode frame wrapup process (7.4) for
show_existing_frame = 0: filters CurrFrame in place and sets CdefFrame,
UpscaledCdefFrame, UpscaledCurrFrame and LrFrame."
  (when (or (/= (aref *loop-filter-level* 0) 0) (/= (aref *loop-filter-level* 1) 0))
    (loop-filter-frame))
  (cdef-frame)
  (setf *upscaled-cdef-frame* (upscaling-process *cdef-frame*))
  (setf *upscaled-curr-frame* (upscaling-process *curr-frame*))
  (loop-restoration-frame)
  *lr-frame*)

;;; ---- 7.14: loop filter

(defun loop-filter-frame ()
  "The loop filter process (7.14.1): every edge of every plane, vertical
edges before horizontal ones.  Modifies CurrFrame."
  (dotimes (plane *num-planes*)
    (when (or (= plane 0) (/= (aref *loop-filter-level* (+ 1 plane)) 0))
      (dotimes (pass 2)
        (loop-filter-plane-pass plane pass)))))

(defun loop-filter-plane-pass (plane pass)
  "The edges of one PLANE in one PASS (0 vertical, 1 horizontal) of 7.14.1."
  (let ((row-step (if (= plane 0) 1 (ash 1 *subsampling-y*)))
        (col-step (if (= plane 0) 1 (ash 1 *subsampling-x*))))
    (loop for row fixnum from 0 below *mi-rows* by row-step
          do (loop for col fixnum from 0 below *mi-cols* by col-step
                   do (edge-loop-filter plane pass row col)))))

(defun edge-loop-filter (plane pass row col)
  "The edge loop filter process (7.14.2)."
  (let* ((sub-x (if (= plane 0) 0 *subsampling-x*))
         (sub-y (if (= plane 0) 0 *subsampling-y*))
         (dx (if (= pass 0) 1 0))
         (dy (if (= pass 0) 0 1))
         (x (* col +mi-size+))
         (y (* row +mi-size+))
         (row (logior row sub-y))
         (col (logior col sub-x))
         (on-screen (cond ((>= x *frame-width*) nil)
                          ((>= y *frame-height*) nil)
                          ((and (= pass 0) (= x 0)) nil)
                          ((and (= pass 1) (= y 0)) nil)
                          (t t))))
    (when on-screen
      (let* ((xp (ash x (- sub-x)))
             (yp (ash y (- sub-y)))
             (prev-row (- row (ash dy sub-y)))
             (prev-col (- col (ash dx sub-x)))
             (mi-size (aref *mi-sizes* row col))
             (tx-sz (aref *loopfilter-tx-sizes* plane (ash row (- sub-y)) (ash col (- sub-x))))
             (plane-size (get-plane-residual-size mi-size plane))
             (skip (aref *skips* row col))
             (is-intra (<= (aref *ref-frames* row col 0) +intra-frame+))
             (prev-tx-sz (aref *loopfilter-tx-sizes* plane
                               (ash prev-row (- sub-y)) (ash prev-col (- sub-x))))
             (is-block-edge
               (if (= pass 0)
                   (zerop (mod xp (* 4 (aref *num-4x4-blocks-wide* plane-size))))
                   (zerop (mod yp (* 4 (aref *num-4x4-blocks-high* plane-size))))))
             (is-tx-edge
               (if (= pass 0)
                   (zerop (mod xp (aref *tx-width* tx-sz)))
                   (zerop (mod yp (aref *tx-height* tx-sz)))))
             (apply-filter (and is-tx-edge
                                (or is-block-edge (eql skip 0) is-intra)))
             (filter-size (filter-size tx-sz prev-tx-sz pass plane)))
        (multiple-value-bind (lvl limit blimit thresh)
            (adaptive-filter-strength row col plane pass)
          (when (= lvl 0)
            (multiple-value-setq (lvl limit blimit thresh)
              (adaptive-filter-strength prev-row prev-col plane pass)))
          (when (and apply-filter (> lvl 0))
            (dotimes (i +mi-size+)
              (sample-filter (+ xp (* dy i)) (+ yp (* dx i)) plane
                             limit blimit thresh dx dy filter-size))))))))

(defun filter-size (tx-sz prev-tx-sz pass plane)
  "The filter size process (7.14.3)."
  (let ((base-size (if (= pass 0)
                       (min (aref *tx-width* prev-tx-sz) (aref *tx-width* tx-sz))
                       (min (aref *tx-height* prev-tx-sz) (aref *tx-height* tx-sz)))))
    (if (= plane 0) (min 16 base-size) (min 8 base-size))))

(defun adaptive-filter-strength (row col plane pass)
  "The adaptive filter strength process (7.14.4): lvl, limit, blimit, thresh."
  (let* ((segment (aref *segment-ids* row col))
         (ref (aref *ref-frames* row col 0))
         (mode (aref *y-modes* row col))
         (mode-type (if (and (>= mode +nearestmv+) (/= mode +globalmv+)
                             (/= mode +global-globalmv+))
                        1 0))
         (delta-lf (if (eql *delta-lf-multi* 1)
                       (aref *delta-lfs* row col (if (= plane 0) pass (+ plane 1)))
                       (aref *delta-lfs* row col 0)))
         (lvl (adaptive-filter-strength-selection segment ref mode-type delta-lf
                                                  plane pass))
         (sharpness *loop-filter-sharpness*)
         (shift (cond ((> sharpness 4) 2) ((> sharpness 0) 1) (t 0)))
         (limit (if (> sharpness 0)
                    (clip3 1 (- 9 sharpness) (ash lvl (- shift)))
                    (max 1 (ash lvl (- shift))))))
    (values lvl limit (+ (* 2 (+ lvl 2)) limit) (ash lvl -4))))

(defun seg-feature-active-idx (idx feature)
  (and (eql *segmentation-enabled* 1)
       (eql (aref *feature-enabled* idx feature) 1)))

(defun adaptive-filter-strength-selection (segment ref mode-type delta-lf plane pass)
  "The adaptive filter strength selection process (7.14.5)."
  (let* ((i (if (= plane 0) pass (+ plane 1)))
         (lvl-seg (clip3 0 +max-loop-filter+ (+ delta-lf (aref *loop-filter-level* i))))
         (feature (+ +seg-lvl-alt-lf-y-v+ i)))
    (when (seg-feature-active-idx segment feature)
      (setf lvl-seg (clip3 0 +max-loop-filter+
                           (+ (aref *feature-data* segment feature) lvl-seg))))
    (when (eql *loop-filter-delta-enabled* 1)
      (let ((n-shift (ash lvl-seg -5)))
        (if (= ref +intra-frame+)
            (incf lvl-seg (ash (aref *loop-filter-ref-deltas* +intra-frame+) n-shift))
            (incf lvl-seg (+ (ash (aref *loop-filter-ref-deltas* ref) n-shift)
                             (ash (aref *loop-filter-mode-deltas* mode-type) n-shift))))
        (setf lvl-seg (clip3 0 +max-loop-filter+ lvl-seg))))
    lvl-seg))

;;; 7.14.6: sample filtering

(defun sample-filter (x y plane limit blimit thresh dx dy filter-size)
  "The sample filtering process (7.14.6.1)."
  (multiple-value-bind (hev-mask filter-mask flat-mask flat-mask2)
      (filter-mask x y plane limit blimit thresh dx dy filter-size)
    (cond ((not filter-mask))
          ((or (= filter-size 4) (not flat-mask))
           (narrow-filter hev-mask x y plane dx dy))
          ((or (= filter-size 8) (not flat-mask2))
           (wide-filter x y plane dx dy 3))
          (t (wide-filter x y plane dx dy 4)))))

(defun filter-mask (x y plane limit blimit thresh dx dy filter-size)
  "The filter mask process (7.14.6.2): hevMask, filterMask, flatMask and
flatMask2 as generalized booleans."
  (let* ((frame (the plane (aref *curr-frame* plane)))
         (bd (- *bit-depth* 8))
         (q0 (aref frame y x))
         (q1 (aref frame (+ y dy) (+ x dx)))
         (q2 (aref frame (+ y (* dy 2)) (+ x (* dx 2))))
         (q3 (aref frame (+ y (* dy 3)) (+ x (* dx 3))))
         (p0 (aref frame (- y dy) (- x dx)))
         (p1 (aref frame (- y (* dy 2)) (- x (* dx 2))))
         (p2 (aref frame (- y (* dy 3)) (- x (* dx 3))))
         (p3 (aref frame (- y (* dy 4)) (- x (* dx 4))))
         (thresh-bd (ash thresh bd))
         (hev-mask (or (> (abs (- p1 p0)) thresh-bd) (> (abs (- q1 q0)) thresh-bd)))
         (filter-len (cond ((= filter-size 4) 4) ((/= plane 0) 6)
                           ((= filter-size 8) 8) (t 16)))
         (limit-bd (ash limit bd))
         (blimit-bd (ash blimit bd))
         (threshold-bd (ash 1 bd))
         (filter-mask
           (not (or (> (abs (- p1 p0)) limit-bd)
                    (> (abs (- q1 q0)) limit-bd)
                    (> (+ (* (abs (- p0 q0)) 2) (floor (abs (- p1 q1)) 2)) blimit-bd)
                    (and (>= filter-len 6)
                         (or (> (abs (- p2 p1)) limit-bd) (> (abs (- q2 q1)) limit-bd)))
                    (and (>= filter-len 8)
                         (or (> (abs (- p3 p2)) limit-bd) (> (abs (- q3 q2)) limit-bd))))))
         (flat-mask
           (and (>= filter-size 8)
                (not (or (> (abs (- p1 p0)) threshold-bd)
                         (> (abs (- q1 q0)) threshold-bd)
                         (> (abs (- p2 p0)) threshold-bd)
                         (> (abs (- q2 q0)) threshold-bd)
                         (and (>= filter-len 8)
                              (or (> (abs (- p3 p0)) threshold-bd)
                                  (> (abs (- q3 q0)) threshold-bd)))))))
         (flat-mask2
           (and (>= filter-size 16)
                (let ((q4 (aref frame (+ y (* dy 4)) (+ x (* dx 4))))
                      (q5 (aref frame (+ y (* dy 5)) (+ x (* dx 5))))
                      (q6 (aref frame (+ y (* dy 6)) (+ x (* dx 6))))
                      (p4 (aref frame (- y (* dy 5)) (- x (* dx 5))))
                      (p5 (aref frame (- y (* dy 6)) (- x (* dx 6))))
                      (p6 (aref frame (- y (* dy 7)) (- x (* dx 7)))))
                  (not (or (> (abs (- p6 p0)) threshold-bd)
                           (> (abs (- q6 q0)) threshold-bd)
                           (> (abs (- p5 p0)) threshold-bd)
                           (> (abs (- q5 q0)) threshold-bd)
                           (> (abs (- p4 p0)) threshold-bd)
                           (> (abs (- q4 q0)) threshold-bd)))))))
    (values hev-mask filter-mask flat-mask flat-mask2)))

(defun narrow-filter (hev-mask x y plane dx dy)
  "The narrow filter process (7.14.6.3)."
  (let* ((frame (the plane (aref *curr-frame* plane)))
         (lo (- (ash 1 (- *bit-depth* 1))))
         (hi (- (ash 1 (- *bit-depth* 1)) 1))
         (half (ash #x80 (- *bit-depth* 8)))
         (q0 (aref frame y x))
         (q1 (aref frame (+ y dy) (+ x dx)))
         (p0 (aref frame (- y dy) (- x dx)))
         (p1 (aref frame (- y (* dy 2)) (- x (* dx 2))))
         (ps1 (- p1 half))
         (ps0 (- p0 half))
         (qs0 (- q0 half))
         (qs1 (- q1 half))
         (filter (if hev-mask (clip3 lo hi (- ps1 qs1)) 0))
         (filter (clip3 lo hi (+ filter (* 3 (- qs0 ps0)))))
         (filter1 (ash (clip3 lo hi (+ filter 4)) -3))
         (filter2 (ash (clip3 lo hi (+ filter 3)) -3)))
    (setf (aref frame y x) (+ (clip3 lo hi (- qs0 filter1)) half)
          (aref frame (- y dy) (- x dx)) (+ (clip3 lo hi (+ ps0 filter2)) half))
    (unless hev-mask
      (let ((filter (round2 filter1 1)))
        (setf (aref frame (+ y dy) (+ x dx)) (+ (clip3 lo hi (- qs1 filter)) half)
              (aref frame (- y (* dy 2)) (- x (* dx 2)))
              (+ (clip3 lo hi (+ ps1 filter)) half))))))

(defun wide-filter (x y plane dx dy log2-size)
  "The wide filter process (7.14.6.4)."
  (let* ((frame (the plane (aref *curr-frame* plane)))
         (n (cond ((= log2-size 4) 6) ((= plane 0) 3) (t 2)))
         (n2 (if (and (= log2-size 3) (= plane 0)) 0 1))
         ;; F[ i ] is (aref f (+ i n)).
         (f (make-array (* 2 n))))
    (loop for i from (- n) below n
          do (let ((tt 0))
               (loop for j from (- n) to n
                     do (let ((p (clip3 (- (+ n 1)) n (+ i j)))
                              (tap (if (<= (abs j) n2) 2 1)))
                          (incf tt (* (aref frame (+ y (* p dy)) (+ x (* p dx))) tap))))
               (setf (aref f (+ i n)) (round2 tt log2-size))))
    (loop for i from (- n) below n
          do (setf (aref frame (+ y (* i dy)) (+ x (* i dx))) (aref f (+ i n))))))

;;; ---- 7.15: CDEF

(defun cdef-frame ()
  "The CDEF process (7.15): sets CdefFrame from CurrFrame."
  (setf *cdef-frame* (blank-frame-like *curr-frame*))
  (let* ((step4 (aref *num-4x4-blocks-wide* +block-8x8+))
         (cdef-size4 (aref *num-4x4-blocks-wide* +block-64x64+))
         (cdef-mask4 (lognot (- cdef-size4 1))))
    (loop for r from 0 below *mi-rows* by step4
          do (loop for c from 0 below *mi-cols* by step4
                   do (let ((base-r (logand r cdef-mask4))
                            (base-c (logand c cdef-mask4)))
                        (cdef-block r c (aref *cdef-idx* base-r base-c))))))
  *cdef-frame*)

(defun cdef-block (r c idx)
  "The CDEF block process (7.15.1)."
  (let ((start-y (* r +mi-size+))
        (start-x (* c +mi-size+)))
    (let ((end-y (+ start-y (* +mi-size+ 2)))
          (end-x (+ start-x (* +mi-size+ 2))))
      (copy-block 0 start-y end-y start-x end-x)
      (when (> *num-planes* 1)
        (let ((sy (ash start-y (- *subsampling-y*))) (ey (ash end-y (- *subsampling-y*)))
              (sx (ash start-x (- *subsampling-x*))) (ex (ash end-x (- *subsampling-x*))))
          (copy-block 1 sy ey sx ex)
          (copy-block 2 sy ey sx ex)))))
  (unless (= idx -1)
    (let ((coeff-shift (- *bit-depth* 8))
          (skip (and (eql (aref *skips* r c) 1) (eql (aref *skips* (+ r 1) c) 1)
                     (eql (aref *skips* r (+ c 1)) 1)
                     (eql (aref *skips* (+ r 1) (+ c 1)) 1))))
      (unless skip
        (multiple-value-bind (y-dir var) (cdef-direction r c)
          (let* ((pri-str (ash (aref *cdef-y-pri-strength* idx) coeff-shift))
                 (sec-str (ash (aref *cdef-y-sec-strength* idx) coeff-shift))
                 (dir (if (= pri-str 0) 0 y-dir))
                 (var-str (if (/= (ash var -6) 0) (min (floor-log2 (ash var -6)) 12) 0))
                 (pri-str (if (/= var 0) (ash (+ (* pri-str (+ 4 var-str)) 8) -4) 0))
                 (damping (+ *cdef-damping* coeff-shift)))
            (cdef-filter 0 r c pri-str sec-str damping dir))
          (when (> *num-planes* 1)
            (let* ((pri-str (ash (aref *cdef-uv-pri-strength* idx) coeff-shift))
                   (sec-str (ash (aref *cdef-uv-sec-strength* idx) coeff-shift))
                   (dir (if (= pri-str 0) 0
                            (aref *cdef-uv-dir* *subsampling-x* *subsampling-y* y-dir)))
                   (damping (+ *cdef-damping* coeff-shift -1)))
              (cdef-filter 1 r c pri-str sec-str damping dir)
              (cdef-filter 2 r c pri-str sec-str damping dir))))))))

(defun copy-block (plane start-y end-y start-x end-x)
  (let ((src (the plane (aref *curr-frame* plane)))
        (dst (the plane (aref *cdef-frame* plane))))
    (loop for y from start-y below end-y
          do (loop for x from start-x below end-x
                   do (setf (aref dst y x) (aref src y x))))))

(defun cdef-direction (r c)
  "The CDEF direction process (7.15.2): yDir and var."
  (let ((cost (make-array 8 :initial-element 0))
        (partial (make-array '(8 15) :initial-element 0))
        (best-cost 0)
        (y-dir 0)
        (x0 (ash c +mi-size-log2+))
        (y0 (ash r +mi-size-log2+))
        (frame (the plane (aref *curr-frame* 0))))
    (dotimes (i 8)
      (dotimes (j 8)
        (let ((x (- (ash (aref frame (+ y0 i) (+ x0 j)) (- 8 *bit-depth*)) 128)))
          (incf (aref partial 0 (+ i j)) x)
          (incf (aref partial 1 (+ i (floor j 2))) x)
          (incf (aref partial 2 i) x)
          (incf (aref partial 3 (- (+ 3 i) (floor j 2))) x)
          (incf (aref partial 4 (- (+ 7 i) j)) x)
          (incf (aref partial 5 (+ (- 3 (floor i 2)) j)) x)
          (incf (aref partial 6 j) x)
          (incf (aref partial 7 (+ (floor i 2) j)) x))))
    (flet ((sq (i j) (* (aref partial i j) (aref partial i j))))
      (dotimes (i 8)
        (incf (aref cost 2) (sq 2 i))
        (incf (aref cost 6) (sq 6 i)))
      (setf (aref cost 2) (* (aref cost 2) (aref *div-table* 8))
            (aref cost 6) (* (aref cost 6) (aref *div-table* 8)))
      (dotimes (i 7)
        (incf (aref cost 0) (* (+ (sq 0 i) (sq 0 (- 14 i))) (aref *div-table* (+ i 1))))
        (incf (aref cost 4) (* (+ (sq 4 i) (sq 4 (- 14 i))) (aref *div-table* (+ i 1)))))
      (incf (aref cost 0) (* (sq 0 7) (aref *div-table* 8)))
      (incf (aref cost 4) (* (sq 4 7) (aref *div-table* 8)))
      (loop for i from 1 below 8 by 2
            do (dotimes (j 5)
                 (incf (aref cost i) (sq i (+ 3 j))))
               (setf (aref cost i) (* (aref cost i) (aref *div-table* 8)))
               (dotimes (j 3)
                 (incf (aref cost i) (* (+ (sq i j) (sq i (- 10 j)))
                                        (aref *div-table* (+ (* 2 j) 2)))))))
    (dotimes (i 8)
      (when (> (aref cost i) best-cost)
        (setf best-cost (aref cost i) y-dir i)))
    (values y-dir (ash (- best-cost (aref cost (logand (+ y-dir 4) 7))) -10))))

(defun constrain (diff threshold damping)
  (if (= threshold 0)
      0
      (let ((damping-adj (max 0 (- damping (floor-log2 threshold)))))
        (* (if (< diff 0) -1 1)
           (clip3 0 (abs diff) (- threshold (ash (abs diff) (- damping-adj))))))))

(defun is-inside-filter-region (candidate-r candidate-c)
  (and (>= candidate-c 0) (< candidate-c *mi-cols*)
       (>= candidate-r 0) (< candidate-r *mi-rows*)))

(defun cdef-filter (plane r c pri-str sec-str damping dir)
  "The CDEF filter process (7.15.3): writes CdefFrame from CurrFrame."
  (let* ((coeff-shift (- *bit-depth* 8))
         (sub-x (if (> plane 0) *subsampling-x* 0))
         (sub-y (if (> plane 0) *subsampling-y* 0))
         (x0 (ash (* c +mi-size+) (- sub-x)))
         (y0 (ash (* r +mi-size+) (- sub-y)))
         (w (ash 8 (- sub-x)))
         (h (ash 8 (- sub-y)))
         (src (the plane (aref *curr-frame* plane)))
         (dst (the plane (aref *cdef-frame* plane)))
         (tap-set (logand (ash pri-str (- coeff-shift)) 1)))
    ;; cdef_get_at: the sample and CdefAvailable as two values.
    (flet ((cdef-get-at (i j dir k sign)
             (let ((y (+ y0 i (* sign (aref *cdef-directions* dir k 0))))
                   (x (+ x0 j (* sign (aref *cdef-directions* dir k 1)))))
               (if (is-inside-filter-region (ash (ash y sub-y) (- +mi-size-log2+))
                                            (ash (ash x sub-x) (- +mi-size-log2+)))
                   (values (aref src y x) t)
                   (values 0 nil)))))
      (dotimes (i h)
        (dotimes (j w)
          (let* ((sum 0)
                 (x (aref src (+ y0 i) (+ x0 j)))
                 (max x)
                 (min x))
            (dotimes (k 2)
              (loop for sign from -1 to 1 by 2
                    do (multiple-value-bind (p available) (cdef-get-at i j dir k sign)
                         (when available
                           (incf sum (* (aref *cdef-pri-taps* tap-set k)
                                        (constrain (- p x) pri-str damping)))
                           (setf max (max p max) min (min p min))))
                       (loop for dir-off from -2 to 2 by 4
                             do (multiple-value-bind (s available)
                                    (cdef-get-at i j (logand (+ dir dir-off) 7) k sign)
                                  (when available
                                    (incf sum (* (aref *cdef-sec-taps* tap-set k)
                                                 (constrain (- s x) sec-str damping)))
                                    (setf max (max s max) min (min s min)))))))
            (setf (aref dst (+ y0 i) (+ x0 j))
                  (clip3 min max (+ x (ash (- (+ 8 sum) (if (< sum 0) 1 0)) -4))))))))))

;;; ---- 7.16: upscaling

(defun upscaling-process (input-frame)
  "The upscaling process (7.16): INPUT-FRAME when use_superres is 0,
otherwise a new frame UpscaledWidth wide."
  (if (not (eql *use-superres* 1))
      input-frame
      (let* ((luma (aref input-frame 0))
             (output-frame (make-frame-planes (array-dimension luma 0)
                                              (* 128 (ceiling *upscaled-width* 128))
                                              *subsampling-x* *subsampling-y*)))
        (dotimes (plane *num-planes*)
          (let* ((sub-x (if (> plane 0) *subsampling-x* 0))
                 (sub-y (if (> plane 0) *subsampling-y* 0))
                 (src (the plane (aref input-frame plane)))
                 (dst (the plane (aref output-frame plane)))
                 (downscaled-plane-w (round2 *frame-width* sub-x))
                 (upscaled-plane-w (round2 *upscaled-width* sub-x))
                 (plane-h (round2 *frame-height* sub-y))
                 (step-x (truncate (+ (ash downscaled-plane-w +superres-scale-bits+)
                                      (truncate upscaled-plane-w 2))
                                   upscaled-plane-w))
                 (err (- (* upscaled-plane-w step-x)
                         (ash downscaled-plane-w +superres-scale-bits+)))
                 (initial-subpel-x
                   (logand (- (+ (truncate (+ (- (ash (- upscaled-plane-w downscaled-plane-w)
                                                      (- +superres-scale-bits+ 1)))
                                              (truncate upscaled-plane-w 2))
                                           upscaled-plane-w)
                                 (ash 1 (- +superres-extra-bits+ 1)))
                              (truncate err 2))
                           +superres-scale-mask+))
                 (mi-w (ash *mi-cols* (- sub-x)))
                 (min-x 0)
                 (max-x (- (* mi-w +mi-size+) 1)))
            (dotimes (y plane-h)
              (dotimes (x upscaled-plane-w)
                (let* ((src-x (+ (- (ash 1 +superres-scale-bits+)) initial-subpel-x
                                 (* x step-x)))
                       (src-x-px (ash src-x (- +superres-scale-bits+)))
                       (src-x-subpel (ash (logand src-x +superres-scale-mask+)
                                          (- +superres-extra-bits+)))
                       (sum 0))
                  (dotimes (k +superres-filter-taps+)
                    (let ((sample-x (clip3 min-x max-x
                                           (+ src-x-px (- k +superres-filter-offset+)))))
                      (incf sum (* (aref src y sample-x)
                                   (aref *upscale-filter* src-x-subpel k)))))
                  (setf (aref dst y x) (clip1 (round2 sum +filter-bits+))))))))
        output-frame)))

;;; ---- 7.17: loop restoration

(defun count-units-in-frame (unit-size frame-size)
  (max (floor (+ frame-size (ash unit-size -1)) unit-size) 1))

(defun loop-restoration-frame ()
  "The loop restoration process (7.17): sets LrFrame from UpscaledCdefFrame
and UpscaledCurrFrame.  The 4x4 blocks of the specification are merged into
blocks that lie in one stripe and one restoration unit, which the note of
7.17 says gives the same output."
  (setf *lr-frame* (copy-frame *upscaled-cdef-frame*))
  (when (eql *uses-lr* 1)
    (dotimes (plane *num-planes*)
      (unless (= (aref *frame-restoration-type* plane) +restore-none+)
        (loop-restoration-plane plane))))
  *lr-frame*)

(defun loop-restoration-plane (plane)
  "Runs loop-restore-block over all 4x4 blocks of PLANE, merged into runs of
blocks with the same stripe and restoration unit."
  (let ((rows (ceiling *frame-height* +mi-size+))
        (cols (ceiling *upscaled-width* +mi-size+)))
    (flet ((stripe (row) (floor (+ (* row +mi-size+) 8) 64))
           (unit-col (col) (loop-restore-unit-col plane col)))
      (let ((row 0))
        (loop while (< row rows)
              do (let ((row-end row))
                   (loop while (and (< (+ row-end 1) rows)
                                    (= (stripe (+ row-end 1)) (stripe row)))
                         do (incf row-end))
                   (let ((col 0))
                     (loop while (< col cols)
                           do (let ((col-end col))
                                (loop while (and (< (+ col-end 1) cols)
                                                 (= (unit-col (+ col-end 1)) (unit-col col)))
                                      do (incf col-end))
                                (loop-restore-block plane row col
                                                    (+ 1 (- row-end row))
                                                    (+ 1 (- col-end col)))
                                (setf col (+ col-end 1)))))
                   (setf row (+ row-end 1))))))))

(defun loop-restore-unit-col (plane col)
  (let* ((sub-x (if (= plane 0) 0 *subsampling-x*))
         (unit-size (aref *loop-restoration-size* plane))
         (unit-cols (count-units-in-frame unit-size (round2 *upscaled-width* sub-x))))
    (min (- unit-cols 1) (floor (ash (* col +mi-size+) (- sub-x)) unit-size))))

(defun loop-restore-block (plane row col &optional (rows 1) (cols 1))
  "The loop restore block process (7.17.1) for the 4x4 block at ROW, COL
(in luma units); ROWS and COLS extend it to that many 4x4 blocks, which
must lie in one stripe and one restoration unit."
  (let* ((luma-y (* row +mi-size+))
         (stripe-num (floor (+ luma-y 8) 64))
         (sub-x (if (= plane 0) 0 *subsampling-x*))
         (sub-y (if (= plane 0) 0 *subsampling-y*))
         (unit-size (aref *loop-restoration-size* plane))
         (unit-rows (count-units-in-frame unit-size (round2 *frame-height* sub-y)))
         (unit-cols (count-units-in-frame unit-size (round2 *upscaled-width* sub-x)))
         (unit-row (min (- unit-rows 1)
                        (floor (ash (+ (* row +mi-size+) 8) (- sub-y)) unit-size)))
         (unit-col (min (- unit-cols 1)
                        (floor (ash (* col +mi-size+) (- sub-x)) unit-size))))
    (setf *stripe-start-y* (ash (+ -8 (* stripe-num 64)) (- sub-y))
          *stripe-end-y* (+ *stripe-start-y* (ash 64 (- sub-y)) -1)
          *plane-end-x* (- (round2 *upscaled-width* sub-x) 1)
          *plane-end-y* (- (round2 *frame-height* sub-y) 1))
    (let* ((x (ash (* col +mi-size+) (- sub-x)))
           (y (ash (* row +mi-size+) (- sub-y)))
           (w (min (ash (* cols +mi-size+) (- sub-x)) (+ (- *plane-end-x* x) 1)))
           (h (min (ash (* rows +mi-size+) (- sub-y)) (+ (- *plane-end-y* y) 1)))
           (r-type (aref *lr-type* plane unit-row unit-col)))
      (cond ((= r-type +restore-wiener+)
             (wiener-filter plane unit-row unit-col x y w h))
            ((= r-type +restore-sgrproj+)
             (self-guided-filter plane unit-row unit-col x y w h))))))

(defun self-guided-filter (plane unit-row unit-col x y w h)
  "The self guided filter process (7.17.2)."
  (let* ((set (aref *lr-sgr-set* plane unit-row unit-col))
         (flt0 (box-filter plane x y w h set 0))
         (flt1 (box-filter plane x y w h set 1))
         (w0 (aref *lr-sgr-xqd* plane unit-row unit-col 0))
         (w1 (aref *lr-sgr-xqd* plane unit-row unit-col 1))
         (w2 (- (ash 1 +sgrproj-prj-bits+) w0 w1))
         (r0 (aref *sgr-params* set 0))
         (r1 (aref *sgr-params* set 2))
         (cdef (the plane (aref *upscaled-cdef-frame* plane)))
         (lr (the plane (aref *lr-frame* plane))))
    (dotimes (i h)
      (dotimes (j w)
        (let* ((u (ash (aref cdef (+ y i) (+ x j)) +sgrproj-rst-bits+))
               (v (* w1 u)))
          (incf v (if (/= r0 0) (* w0 (aref flt0 i j)) (* w0 u)))
          (incf v (if (/= r1 0) (* w2 (aref flt1 i j)) (* w2 u)))
          (setf (aref lr (+ y i) (+ x j))
                (clip1 (round2 v (+ +sgrproj-rst-bits+ +sgrproj-prj-bits+)))))))))

(defun box-filter (plane x y w h set pass)
  "The box filter process (7.17.3): the array F (h x w), or nil when the
radius is 0."
  (let ((r (aref *sgr-params* set (* pass 2))))
    (when (/= r 0)
      (let* ((eps (aref *sgr-params* set (+ (* pass 2) 1)))
             ;; A[ i ][ j ] is (aref a (+ i 1) (+ j 1)), i and j from -1.
             (a-arr (make-array (list (+ h 2) (+ w 2)) :initial-element 0))
             (b-arr (make-array (list (+ h 2) (+ w 2)) :initial-element 0))
             (f (make-array (list h w) :initial-element 0))
             (n (* (+ (* 2 r) 1) (+ (* 2 r) 1)))
             (n2e (* n n eps))
             (s (floor (+ (ash 1 +sgrproj-mtable-bits+) (floor n2e 2)) n2e))
             (one-over-n (floor (+ (ash 1 +sgrproj-recip-bits+) (floor n 2)) n))
             (cdef (the plane (aref *upscaled-cdef-frame* plane))))
        (loop for i from -1 below (+ h 1)
              do (loop for j from -1 below (+ w 1)
                       do (let ((a 0) (b 0))
                            (loop for dy from (- r) to r
                                  do (loop for dx from (- r) to r
                                           do (let ((c (get-source-sample
                                                        plane (+ x j dx) (+ y i dy))))
                                                (incf a (* c c))
                                                (incf b c))))
                            (let* ((a (round2 a (* 2 (- *bit-depth* 8))))
                                   (d (round2 b (- *bit-depth* 8)))
                                   (p (max 0 (- (* a n) (* d d))))
                                   (z (round2 (* p s) +sgrproj-mtable-bits+))
                                   (a2 (cond ((>= z 255) 256)
                                             ((= z 0) 1)
                                             (t (floor (+ (ash z +sgrproj-sgr-bits+)
                                                          (floor z 2))
                                                       (+ z 1)))))
                                   (b2 (* (- (ash 1 +sgrproj-sgr-bits+) a2) b one-over-n)))
                              (setf (aref a-arr (+ i 1) (+ j 1)) a2
                                    (aref b-arr (+ i 1) (+ j 1))
                                    (round2 b2 +sgrproj-recip-bits+))))))
        (dotimes (i h)
          (let ((shift (if (and (= pass 0) (oddp i)) 4 5)))
            (dotimes (j w)
              (let ((a 0) (b 0))
                (loop for dy from -1 to 1
                      do (loop for dx from -1 to 1
                               do (let ((weight (if (= pass 0)
                                                    (if (oddp (+ i dy))
                                                        (if (= dx 0) 6 5)
                                                        0)
                                                    (if (or (= dx 0) (= dy 0)) 4 3))))
                                    (incf a (* weight (aref a-arr (+ i dy 1) (+ j dx 1))))
                                    (incf b (* weight (aref b-arr (+ i dy 1) (+ j dx 1)))))))
                (let ((v (+ (* a (aref cdef (+ y i) (+ x j))) b)))
                  (setf (aref f i j)
                        (round2 v (- (+ +sgrproj-sgr-bits+ shift) +sgrproj-rst-bits+))))))))
        f))))

(defun wiener-filter (plane unit-row unit-col x y w h)
  "The Wiener filter process (7.17.4)."
  (multiple-value-bind (inter-round0 inter-round1)
      ;; 7.11.3.2 with isCompound = 0
      (if (= *bit-depth* 12) (values 5 9) (values 3 11))
    (let* ((vfilter (wiener-coefficient plane unit-row unit-col 0))
           (hfilter (wiener-coefficient plane unit-row unit-col 1))
           (offset (ash 1 (- (+ *bit-depth* +filter-bits+) inter-round0 1)))
           (limit (- (ash 1 (- (+ *bit-depth* 1 +filter-bits+) inter-round0)) 1))
           (intermediate (make-array (list (+ h 6) w) :initial-element 0))
           (lr (the plane (aref *lr-frame* plane))))
      (dotimes (r (+ h 6))
        (dotimes (c w)
          (let ((s 0))
            (dotimes (tt 7)
              (incf s (* (aref hfilter tt)
                         (get-source-sample plane (+ x c tt -3) (+ y r -3)))))
            (setf (aref intermediate r c)
                  (clip3 (- offset) (- limit offset) (round2 s inter-round0))))))
      (dotimes (r h)
        (dotimes (c w)
          (let ((s 0))
            (dotimes (tt 7)
              (incf s (* (aref vfilter tt) (aref intermediate (+ r tt) c))))
            (setf (aref lr (+ y r) (+ x c)) (clip1 (round2 s inter-round1)))))))))

(defun wiener-coefficient (plane unit-row unit-col pass)
  "The Wiener coefficient process (7.17.5) for LrWiener[ plane ][ unitRow ]
[ unitCol ][ pass ]: the 7 taps."
  (let ((filter (make-array 7 :initial-element 0)))
    (setf (aref filter 3) 128)
    (dotimes (i 3)
      (let ((c (aref *lr-wiener* plane unit-row unit-col pass i)))
        (setf (aref filter i) c
              (aref filter (- 6 i)) c)
        (decf (aref filter 3) (* 2 c))))
    filter))

(defun get-source-sample (plane x y)
  "The get source sample process (7.17.6)."
  (let ((x (max 0 (min *plane-end-x* x)))
        (y (max 0 (min *plane-end-y* y))))
    (cond ((< y *stripe-start-y*)
           (aref (the plane (aref *upscaled-curr-frame* plane))
                 (max (- *stripe-start-y* 2) y) x))
          ((> y *stripe-end-y*)
           (aref (the plane (aref *upscaled-curr-frame* plane))
                 (min (+ *stripe-end-y* 2) y) x))
          (t (aref (the plane (aref *upscaled-cdef-frame* plane)) y x)))))
