;;;; AV1 intra prediction (specification 7.11.2), palette prediction
;;;; (7.11.4) and chroma from luma prediction (7.11.5).  Each process
;;;; writes its prediction into CurrFrame.
;;;;
;;;; AboveRow and LeftCol are local to one invocation of predict_intra (no
;;;; other process of the specification reads them): fixnum vectors where
;;;; AboveRow[ i ] is (aref above (+ i +edge-offset+)), so that the
;;;; indexes -2 and -1 of the specification fit.

(defpackage :clairn/media/av1-intra
  (:use :cl :clairn/util)
  (:import-from :clairn/media/av1-common #:round2 #:round2-signed #:clip3 #:clip1)
  (:import-from :clairn/media/av1-state
                #:*curr-frame* #:*bit-depth* #:*subsampling-x* #:*subsampling-y*
                #:*mi-rows* #:*mi-cols* #:*mi-row* #:*mi-col*
                #:*avail-u* #:*avail-l* #:*avail-u-chroma* #:*avail-l-chroma*
                #:*angle-delta-y* #:*angle-delta-uv* #:*use-filter-intra*
                #:*filter-intra-mode* #:*enable-intra-edge-filter*
                #:*y-modes* #:*uv-modes* #:*ref-frames*
                #:*palette-colors-y* #:*palette-colors-u* #:*palette-colors-v*
                #:*color-map-y* #:*color-map-uv*
                #:*cfl-alpha-u* #:*cfl-alpha-v* #:*max-luma-w* #:*max-luma-h*)
  (:import-from :clairn/media/av1-tables-data
                #:+mi-size+ #:+angle-step+ #:+intra-filter-scale-bits+ #:+intra-edge-taps+
                #:+intra-frame+ #:+v-pred+ #:+d67-pred+ #:+dc-pred+
                #:+smooth-pred+ #:+smooth-v-pred+ #:+smooth-h-pred+
                #:*mode-to-angle* #:*dr-intra-derivative* #:*intra-filter-taps*
                #:*intra-edge-kernel* #:*sm-weights-tx-4x4* #:*sm-weights-tx-8x8*
                #:*sm-weights-tx-16x16* #:*sm-weights-tx-32x32* #:*sm-weights-tx-64x64*
                #:*tx-width* #:*tx-height* #:*tx-width-log2* #:*tx-height-log2*)
  (:export #:predict-intra #:predict-palette #:predict-chroma-from-luma
           #:is-directional-mode #:get-filter-type
           #:intra-edge-filter-strength-selection #:intra-edge-upsample-selection))
(in-package :clairn/media/av1-intra)

(defconstant +edge-offset+ 16
  "Where index 0 of AboveRow and LeftCol is in the local vectors.")

(defconstant +edge-length+ 320
  "Room for indexes -16..303: the largest edge is w + h = 128 samples.")

(defmacro edge (array i)
  `(aref ,array (+ ,i +edge-offset+)))

(defun make-edge ()
  (make-array +edge-length+ :element-type 'fixnum :initial-element 0))

(defun is-directional-mode (mode)
  (and (>= mode +v-pred+) (<= mode +d67-pred+)))

(defun sm-weights (log2-size)
  (ecase log2-size
    (2 *sm-weights-tx-4x4*)
    (3 *sm-weights-tx-8x8*)
    (4 *sm-weights-tx-16x16*)
    (5 *sm-weights-tx-32x32*)
    (6 *sm-weights-tx-64x64*)))

(defun make-pred (w h)
  (make-array (list h w) :element-type 'fixnum :initial-element 0))

;;; 7.11.2.1

(defun predict-intra (plane x y have-left have-above have-above-right have-below-left
                      mode log2w log2h)
  "The intra prediction process (7.11.2.1): predicts the w x h samples of
CurrFrame[ PLANE ] at X, Y.  The have-* arguments are generalized booleans
(0 or nil is false)."
  (let ((have-left (flag have-left))
         (have-above (flag have-above))
         (have-above-right (flag have-above-right))
         (have-below-left (flag have-below-left))
         (w (ash 1 log2w))
         (h (ash 1 log2h))
         (max-x (if (> plane 0)
                    (1- (ash (* *mi-cols* +mi-size+) (- *subsampling-x*)))
                    (1- (* *mi-cols* +mi-size+))))
         (max-y (if (> plane 0)
                    (1- (ash (* *mi-rows* +mi-size+) (- *subsampling-y*)))
                    (1- (* *mi-rows* +mi-size+))))
         (frame (aref *curr-frame* plane))
         (above-row (make-edge))
         (left-col (make-edge))
         (half (ash 1 (1- *bit-depth*))))
    (declare (type fixnum w h max-x max-y))
    ;; AboveRow[ i ] for i = 0..w+h-1
    (cond ((and (not have-above) have-left)
           (let ((v (aref frame y (1- x))))
             (dotimes (i (+ w h)) (setf (edge above-row i) v))))
          ((and (not have-above) (not have-left))
           (dotimes (i (+ w h)) (setf (edge above-row i) (1- half))))
          (t
           (let ((above-limit (min max-x (+ x (if have-above-right (* 2 w) w) -1))))
             (dotimes (i (+ w h))
               (setf (edge above-row i) (aref frame (1- y) (min above-limit (+ x i))))))))
    ;; LeftCol[ i ] for i = 0..w+h-1
    (cond ((and (not have-left) have-above)
           (let ((v (aref frame (1- y) x)))
             (dotimes (i (+ w h)) (setf (edge left-col i) v))))
          ((and (not have-left) (not have-above))
           (dotimes (i (+ w h)) (setf (edge left-col i) (1+ half))))
          (t
           (let ((left-limit (min max-y (+ y (if have-below-left (* 2 h) h) -1))))
             (dotimes (i (+ w h))
               (setf (edge left-col i) (aref frame (min left-limit (+ y i)) (1- x)))))))
    ;; AboveRow[ -1 ] and LeftCol[ -1 ]
    (setf (edge above-row -1)
          (cond ((and have-above have-left) (aref frame (1- y) (1- x)))
                (have-above (aref frame (1- y) x))
                (have-left (aref frame y (1- x)))
                (t half)))
    (setf (edge left-col -1) (edge above-row -1))
    (let ((pred
            (cond ((and (= plane 0) (flag *use-filter-intra*))
                   (recursive-intra-prediction-process above-row left-col w h))
                  ((is-directional-mode mode)
                   (directional-intra-prediction-process
                    above-row left-col plane x y have-left have-above mode w h max-x max-y))
                  ((or (= mode +smooth-pred+) (= mode +smooth-v-pred+) (= mode +smooth-h-pred+))
                   (smooth-intra-prediction-process above-row left-col mode log2w log2h w h))
                  ((= mode +dc-pred+)
                   (dc-intra-prediction-process above-row left-col have-left have-above
                                                log2w log2h w h))
                  (t
                   (basic-intra-prediction-process above-row left-col w h)))))
      (dotimes (i h)
        (dotimes (j w)
          (setf (aref frame (+ y i) (+ x j)) (aref pred i j)))))))

(defun flag (v)
  "A flag of the specification (0/1 or a boolean) as a boolean."
  (and v (not (eql v 0))))

;;; 7.11.2.2

(defun basic-intra-prediction-process (above-row left-col w h)
  "PAETH_PRED."
  (let ((pred (make-pred w h))
        (top-left (edge above-row -1)))
    (dotimes (i h)
      (dotimes (j w)
        (let* ((base (- (+ (edge above-row j) (edge left-col i)) top-left))
               (p-left (abs (- base (edge left-col i))))
               (p-top (abs (- base (edge above-row j))))
               (p-top-left (abs (- base top-left))))
          (setf (aref pred i j)
                (cond ((and (<= p-left p-top) (<= p-left p-top-left)) (edge left-col i))
                      ((<= p-top p-top-left) (edge above-row j))
                      (t top-left))))))
    pred))

;;; 7.11.2.3

(defun recursive-intra-prediction-process (above-row left-col w h)
  "Filter intra: each 4x2 block is filtered from 7 neighbouring samples."
  (let ((pred (make-pred w h))
        (w4 (ash w -2))
        (h2 (ash h -1))
        (p (make-array 7 :element-type 'fixnum :initial-element 0))
        (mode *filter-intra-mode*))
    (dotimes (i2 h2)
      (dotimes (j4 w4)
        (dotimes (i 7)
          (setf (aref p i)
                (if (< i 5)
                    (cond ((= i2 0) (edge above-row (+ (ash j4 2) i -1)))
                          ((and (= j4 0) (= i 0)) (edge left-col (1- (ash i2 1))))
                          (t (aref pred (1- (ash i2 1)) (+ (ash j4 2) i -1))))
                    (if (= j4 0)
                        (edge left-col (+ (ash i2 1) i -5))
                        (aref pred (+ (ash i2 1) i -5) (1- (ash j4 2)))))))
        (dotimes (i1 2)
          (dotimes (j1 4)
            (let ((pr 0))
              (declare (type fixnum pr))
              (dotimes (i 7)
                (incf pr (* (aref *intra-filter-taps* mode (+ (ash i1 2) j1) i)
                            (aref p i))))
              (setf (aref pred (+ (ash i2 1) i1) (+ (ash j4 2) j1))
                    (clip1 (round2-signed pr +intra-filter-scale-bits+))))))))
    pred))

;;; 7.11.2.4

(defun directional-intra-prediction-process (above-row left-col plane x y have-left have-above
                                             mode w h max-x max-y)
  "Directional prediction; filters and upsamples ABOVE-ROW and LEFT-COL in place."
  (let* ((angle-delta (if (= plane 0) *angle-delta-y* *angle-delta-uv*))
         (p-angle (+ (aref *mode-to-angle* mode) (* angle-delta +angle-step+)))
         (upsample-above 0)
         (upsample-left 0)
         (pred (make-pred w h)))
    (declare (type fixnum p-angle upsample-above upsample-left))
    (when (flag *enable-intra-edge-filter*)
      (let ((filter-type 0))
        (when (and (/= p-angle 90) (/= p-angle 180))
          (when (and (> p-angle 90) (< p-angle 180) (>= (+ w h) 24))
            (let ((corner (filter-corner-process above-row left-col)))
              (setf (edge left-col -1) corner
                    (edge above-row -1) corner)))
          (setf filter-type (get-filter-type plane))
          (when have-above
            (let ((strength (intra-edge-filter-strength-selection w h filter-type (- p-angle 90)))
                  (num-px (+ (min w (+ (- max-x x) 1)) (if (< p-angle 90) h 0) 1)))
              (intra-edge-filter-process above-row left-col num-px strength 0)))
          (when have-left
            (let ((strength (intra-edge-filter-strength-selection w h filter-type (- p-angle 180)))
                  (num-px (+ (min h (+ (- max-y y) 1)) (if (> p-angle 180) w 0) 1)))
              (intra-edge-filter-process above-row left-col num-px strength 1))))
        (setf upsample-above (intra-edge-upsample-selection w h filter-type (- p-angle 90)))
        (when (= upsample-above 1)
          (intra-edge-upsample-process above-row left-col (+ w (if (< p-angle 90) h 0)) 0))
        (setf upsample-left (intra-edge-upsample-selection w h filter-type (- p-angle 180)))
        (when (= upsample-left 1)
          (intra-edge-upsample-process above-row left-col (+ h (if (> p-angle 180) w 0)) 1))))
    (let ((dx (cond ((< p-angle 90) (aref *dr-intra-derivative* p-angle))
                    ((and (> p-angle 90) (< p-angle 180))
                     (aref *dr-intra-derivative* (- 180 p-angle)))
                    (t 0)))
          (dy (cond ((and (> p-angle 90) (< p-angle 180))
                     (aref *dr-intra-derivative* (- p-angle 90)))
                    ((> p-angle 180) (aref *dr-intra-derivative* (- 270 p-angle)))
                    (t 0))))
      (declare (type fixnum dx dy))
      (cond
        ((< p-angle 90)
         (let ((max-base-x (ash (+ w h -1) upsample-above)))
           (dotimes (i h)
             (dotimes (j w)
               (let* ((idx (* (1+ i) dx))
                      (base (+ (ash idx (- (- 6 upsample-above))) (ash j upsample-above)))
                      (shift (logand (ash (ash idx upsample-above) -1) #x1f)))
                 (declare (type fixnum idx base shift))
                 (setf (aref pred i j)
                       (if (< base max-base-x)
                           (round2 (+ (* (edge above-row base) (- 32 shift))
                                      (* (edge above-row (1+ base)) shift))
                                   5)
                           (edge above-row max-base-x))))))))
        ((and (> p-angle 90) (< p-angle 180))
         (dotimes (i h)
           (dotimes (j w)
             (let* ((idx (- (ash j 6) (* (1+ i) dx)))
                    (base (ash idx (- (- 6 upsample-above)))))
               (declare (type fixnum idx base))
               (if (>= base (- (ash 1 upsample-above)))
                   (let ((shift (logand (ash (ash idx upsample-above) -1) #x1f)))
                     (setf (aref pred i j)
                           (round2 (+ (* (edge above-row base) (- 32 shift))
                                      (* (edge above-row (1+ base)) shift))
                                   5)))
                   (let* ((idx (- (ash i 6) (* (1+ j) dy)))
                          (base (ash idx (- (- 6 upsample-left))))
                          (shift (logand (ash (ash idx upsample-left) -1) #x1f)))
                     (declare (type fixnum idx base shift))
                     (setf (aref pred i j)
                           (round2 (+ (* (edge left-col base) (- 32 shift))
                                      (* (edge left-col (1+ base)) shift))
                                   5))))))))
        ((> p-angle 180)
         (dotimes (i h)
           (dotimes (j w)
             (let* ((idx (* (1+ j) dy))
                    (base (+ (ash idx (- (- 6 upsample-left))) (ash i upsample-left)))
                    (shift (logand (ash (ash idx upsample-left) -1) #x1f)))
               (declare (type fixnum idx base shift))
               (setf (aref pred i j)
                     (round2 (+ (* (edge left-col base) (- 32 shift))
                                (* (edge left-col (1+ base)) shift))
                             5))))))
        ((= p-angle 90)
         (dotimes (i h)
           (dotimes (j w)
             (setf (aref pred i j) (edge above-row j)))))
        (t                              ; p-angle = 180
         (dotimes (i h)
           (dotimes (j w)
             (setf (aref pred i j) (edge left-col i)))))))
    pred))

;;; 7.11.2.5

(defun dc-intra-prediction-process (above-row left-col have-left have-above log2w log2h w h)
  (let ((pred (make-pred w h))
        (value
          (cond ((and have-left have-above)
                 (let ((sum 0))
                   (dotimes (k h) (incf sum (edge left-col k)))
                   (dotimes (k w) (incf sum (edge above-row k)))
                   (incf sum (ash (+ w h) -1))
                   (floor sum (+ w h))))
                (have-left
                 (let ((sum 0))
                   (dotimes (k h) (incf sum (edge left-col k)))
                   (clip1 (ash (+ sum (ash h -1)) (- log2h)))))
                (have-above
                 (let ((sum 0))
                   (dotimes (k w) (incf sum (edge above-row k)))
                   (clip1 (ash (+ sum (ash w -1)) (- log2w)))))
                (t (ash 1 (1- *bit-depth*))))))
    (dotimes (i h)
      (dotimes (j w)
        (setf (aref pred i j) value)))
    pred))

;;; 7.11.2.6

(defun smooth-intra-prediction-process (above-row left-col mode log2w log2h w h)
  (let ((pred (make-pred w h)))
    (cond
      ((= mode +smooth-pred+)
       (let ((weights-x (sm-weights log2w))
             (weights-y (sm-weights log2h)))
         (dotimes (i h)
           (dotimes (j w)
             (setf (aref pred i j)
                   (round2 (+ (* (aref weights-y i) (edge above-row j))
                              (* (- 256 (aref weights-y i)) (edge left-col (1- h)))
                              (* (aref weights-x j) (edge left-col i))
                              (* (- 256 (aref weights-x j)) (edge above-row (1- w))))
                           9))))))
      ((= mode +smooth-v-pred+)
       (let ((weights (sm-weights log2h)))
         (dotimes (i h)
           (dotimes (j w)
             (setf (aref pred i j)
                   (round2 (+ (* (aref weights i) (edge above-row j))
                              (* (- 256 (aref weights i)) (edge left-col (1- h))))
                           8))))))
      (t
       (let ((weights (sm-weights log2w)))
         (dotimes (i h)
           (dotimes (j w)
             (setf (aref pred i j)
                   (round2 (+ (* (aref weights j) (edge left-col i))
                              (* (- 256 (aref weights j)) (edge above-row (1- w))))
                           8)))))))
    pred))

;;; 7.11.2.7

(defun filter-corner-process (above-row left-col)
  (round2 (+ (* (edge left-col 0) 5) (* (edge above-row -1) 6) (* (edge above-row 0) 5)) 4))

;;; 7.11.2.8

(defun get-filter-type (plane)
  "The intra filter type process: 1 if the block above or to the left uses a
smooth mode."
  (let ((above-smooth nil)
        (left-smooth nil))
    (when (flag (if (= plane 0) *avail-u* *avail-u-chroma*))
      (let ((r (1- *mi-row*))
            (c *mi-col*))
        (when (> plane 0)
          (when (and (flag *subsampling-x*) (not (logbitp 0 *mi-col*)))
            (incf c))
          (when (and (flag *subsampling-y*) (logbitp 0 *mi-row*))
            (decf r)))
        (setf above-smooth (is-smooth r c plane))))
    (when (flag (if (= plane 0) *avail-l* *avail-l-chroma*))
      (let ((r *mi-row*)
            (c (1- *mi-col*)))
        (when (> plane 0)
          (when (and (flag *subsampling-x*) (logbitp 0 *mi-col*))
            (decf c))
          (when (and (flag *subsampling-y*) (not (logbitp 0 *mi-row*)))
            (incf r)))
        (setf left-smooth (is-smooth r c plane))))
    (if (or above-smooth left-smooth) 1 0)))

(defun is-smooth (row col plane)
  (let ((mode (if (= plane 0)
                  (aref *y-modes* row col)
                  (if (> (aref *ref-frames* row col 0) +intra-frame+)
                      nil
                      (aref *uv-modes* row col)))))
    (and mode
         (or (= mode +smooth-pred+) (= mode +smooth-v-pred+) (= mode +smooth-h-pred+)))))

;;; 7.11.2.9

(defun intra-edge-filter-strength-selection (w h filter-type delta)
  (let ((d (abs delta))
        (blk-wh (+ w h))
        (strength 0))
    (if (= filter-type 0)
        (cond ((<= blk-wh 8) (when (>= d 56) (setf strength 1)))
              ((<= blk-wh 12) (when (>= d 40) (setf strength 1)))
              ((<= blk-wh 16) (when (>= d 40) (setf strength 1)))
              ((<= blk-wh 24)
               (when (>= d 8) (setf strength 1))
               (when (>= d 16) (setf strength 2))
               (when (>= d 32) (setf strength 3)))
              ((<= blk-wh 32)
               (setf strength 1)
               (when (>= d 4) (setf strength 2))
               (when (>= d 32) (setf strength 3)))
              (t (setf strength 3)))
        (cond ((<= blk-wh 8)
               (when (>= d 40) (setf strength 1))
               (when (>= d 64) (setf strength 2)))
              ((<= blk-wh 16)
               (when (>= d 20) (setf strength 1))
               (when (>= d 48) (setf strength 2)))
              ((<= blk-wh 24) (when (>= d 4) (setf strength 3)))
              (t (setf strength 3))))
    strength))

;;; 7.11.2.10

(defun intra-edge-upsample-selection (w h filter-type delta)
  (let ((d (abs delta))
        (blk-wh (+ w h)))
    (cond ((or (<= d 0) (>= d 40)) 0)
          ((= filter-type 0) (if (<= blk-wh 16) 1 0))
          (t (if (<= blk-wh 8) 1 0)))))

;;; 7.11.2.11

(defun intra-edge-upsample-process (above-row left-col num-px dir)
  "Upsamples AboveRow (DIR 0) or LeftCol (DIR 1) in place."
  (let ((buf (if (= dir 0) above-row left-col))
        (dup (make-array (+ num-px 3) :element-type 'fixnum :initial-element 0)))
    (setf (aref dup 0) (edge buf -1))
    (loop for i from -1 below num-px
          do (setf (aref dup (+ i 2)) (edge buf i)))
    (setf (aref dup (+ num-px 2)) (edge buf (1- num-px)))
    (setf (edge buf -2) (aref dup 0))
    (dotimes (i num-px)
      (let ((s (- (+ (* 9 (aref dup (+ i 1))) (* 9 (aref dup (+ i 2))))
                  (aref dup i) (aref dup (+ i 3)))))
        (setf (edge buf (1- (* 2 i))) (clip1 (round2 s 4)))
        (setf (edge buf (* 2 i)) (aref dup (+ i 2)))))))

;;; 7.11.2.12

(defun intra-edge-filter-process (above-row left-col sz strength left)
  "Filters LeftCol (LEFT 1) or AboveRow (LEFT 0) in place."
  (unless (= strength 0)
    (let ((buf (if (= left 1) left-col above-row))
          (edge (make-array sz :element-type 'fixnum :initial-element 0)))
      (dotimes (i sz)
        (setf (aref edge i) (edge buf (1- i))))
      (loop for i from 1 below sz
            do (let ((s 0))
                 (dotimes (j +intra-edge-taps+)
                   (let ((k (clip3 0 (1- sz) (+ i -2 j))))
                     (incf s (* (aref *intra-edge-kernel* (1- strength) j) (aref edge k)))))
                 (setf (edge buf (1- i)) (ash (+ s 8) -4)))))))

;;; 7.11.4

(defun predict-palette (plane start-x start-y x y tx-sz)
  "The palette prediction process: X and Y are in 4x4 units within the block."
  (let ((w (aref *tx-width* tx-sz))
        (h (aref *tx-height* tx-sz))
        (palette (case plane
                   (0 *palette-colors-y*)
                   (1 *palette-colors-u*)
                   (t *palette-colors-v*)))
        (map (if (= plane 0) *color-map-y* *color-map-uv*))
        (frame (aref *curr-frame* plane)))
    (dotimes (i h)
      (dotimes (j w)
        (setf (aref frame (+ start-y i) (+ start-x j))
              (aref palette (aref map (+ (* y 4) i) (+ (* x 4) j))))))))

;;; 7.11.5

(defun predict-chroma-from-luma (plane start-x start-y tx-sz)
  "Adds the scaled luma AC to the DC prediction already in CurrFrame[ PLANE ]."
  (let* ((w (aref *tx-width* tx-sz))
         (h (aref *tx-height* tx-sz))
         (sub-x *subsampling-x*)
         (sub-y *subsampling-y*)
         (alpha (if (= plane 1) *cfl-alpha-u* *cfl-alpha-v*))
         (luma (aref *curr-frame* 0))
         (frame (aref *curr-frame* plane))
         (l (make-pred w h))
         (luma-avg 0))
    (dotimes (i h)
      (let ((luma-y (min (ash (+ start-y i) sub-y) (- *max-luma-h* (ash 1 sub-y)))))
        (dotimes (j w)
          (let ((luma-x (min (ash (+ start-x j) sub-x) (- *max-luma-w* (ash 1 sub-x))))
                (tt 0))
            (loop for dy from 0 to sub-y
                  do (loop for dx from 0 to sub-x
                           do (incf tt (aref luma (+ luma-y dy) (+ luma-x dx)))))
            (let ((v (ash tt (- 3 sub-x sub-y))))
              (setf (aref l i j) v)
              (incf luma-avg v))))))
    (setf luma-avg (round2 luma-avg (+ (aref *tx-width-log2* tx-sz) (aref *tx-height-log2* tx-sz))))
    (dotimes (i h)
      (dotimes (j w)
        (let ((dc (aref frame (+ start-y i) (+ start-x j)))
              (scaled-luma (round2-signed (* alpha (- (aref l i j) luma-avg)) 6)))
          (setf (aref frame (+ start-y i) (+ start-x j)) (clip1 (+ dc scaled-luma))))))))
