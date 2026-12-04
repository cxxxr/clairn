;;;; The CDF selection process of AV1 (section 8.3.2 of the specification,
;;;; "Cdf selection process" in the parsing process): which Tile CDF array
;;;; and which context a syntax element is decoded with.
;;;;
;;;; SELECT-CDF returns (values ARRAY OFFSET N): the CDF is the N+1 values
;;;; (row-major-aref ARRAY (+ OFFSET k)) for k = 0..N, the last being the
;;;; symbol counter, which is what READ-SYMBOL-CDF takes.  The local variables
;;;; of the calling syntax function that a selection reads are passed as
;;;; keyword arguments in kebab case (txSzCtx is :tx-sz-ctx); every other
;;;; variable is a special of clairn/media/av1-state, read with the indexes
;;;; of the specification.

(defpackage :clairn/media/av1-cdfsel
  (:use :cl :clairn/util)
  (:import-from :clairn/media/av1-common #:av1-fail #:get-plane-residual-size)
  (:import-from :clairn/media/av1-cdf #:tile-cdf)
  (:import-from :clairn/media/av1-mvpred #:get-relative-dist)
  (:import-from :clairn/media/av1-state
                #:*mi-row* #:*mi-col* #:*mi-rows* #:*mi-cols* #:*mi-size*
                #:*avail-u* #:*avail-l* #:*mi-sizes* #:*is-inters* #:*skips*
                #:*inter-tx-sizes* #:*y-modes* #:*skip-modes* #:*tx-types*
                #:*above-level-context* #:*above-dc-context*
                #:*left-level-context* #:*left-dc-context*
                #:*above-seg-pred-context* #:*left-seg-pred-context*
                #:*above-ref-frame* #:*left-ref-frame* #:*above-intra* #:*left-intra*
                #:*above-single* #:*left-single*
                #:*ref-frames* #:*ref-frame* #:*interp-filters*
                #:*comp-group-idxs* #:*compound-idxs* #:*palette-sizes*
                #:*order-hints* #:*order-hint*
                #:*new-mv-context* #:*zero-mv-context* #:*ref-mv-context*
                #:*drl-ctx-stack* #:*mv-ctx* #:*mv-class0-bit*
                #:*lossless* #:*y-mode* #:*uv-mode* #:*is-inter* #:*reduced-tx-set*
                #:*subsampling-x* #:*subsampling-y* #:*quant*
                #:*use-filter-intra* #:*filter-intra-mode*
                #:*palette-size-y* #:*palette-size-uv* #:*color-context-hash*
                #:*delta-lf-multi*)
  (:import-from :clairn/media/av1-tables-data
                #:+block-4x4+ #:+block-128x128+ #:+dc-pred+ #:+v-pred+ #:+dct-dct+
                #:+v-dct+ #:+h-dct+ #:+v-adst+ #:+h-adst+ #:+v-flipadst+ #:+h-flipadst+
                #:+tx-class-2d+ #:+tx-class-horiz+ #:+tx-class-vert+
                #:+tx-16x16+ #:+tx-32x32+ #:+tx-sizes+ #:+tx-sizes-all+
                #:+tx-set-intra-1+ #:+tx-set-intra-2+
                #:+tx-set-inter-1+ #:+tx-set-inter-2+ #:+tx-set-inter-3+
                #:+partition-horz+ #:+partition-vert+ #:+partition-split+
                #:+partition-horz-a+ #:+partition-horz-b+ #:+partition-vert-a+
                #:+partition-vert-b+ #:+partition-horz-4+ #:+partition-vert-4+
                #:+intra-frame+ #:+last-frame+ #:+last2-frame+ #:+last3-frame+
                #:+golden-frame+ #:+bwdref-frame+ #:+altref2-frame+ #:+altref-frame+
                #:+comp-newmv-ctxs+ #:+sig-coef-contexts+ #:+sig-coef-contexts-eob+
                #:+sig-ref-diff-offset-num+ #:+coeff-base-range+ #:+num-base-levels+
                #:*intra-mode-context* #:*compound-mode-ctx-map*
                #:*coeff-base-ctx-offset* #:*coeff-base-pos-ctx-offset*
                #:*mag-ref-offset-with-tx-class* #:*filter-intra-mode-to-intra-dir*
                #:*sig-ref-diff-offset* #:*adjusted-tx-size* #:*palette-color-context*
                #:*mi-width-log2* #:*mi-height-log2* #:*num-4x4-blocks-wide*
                #:*num-4x4-blocks-high* #:*size-group* #:*max-tx-depth*
                #:*tx-width* #:*tx-height* #:*tx-width-log2* #:*tx-size-sqr*
                #:*tx-size-sqr-up* #:*tx-type-in-set-intra* #:*tx-type-in-set-inter*
                #:*mode-to-txfm*)
  (:export #:select-cdf #:compute-tx-type #:get-tx-set #:get-tx-class
           #:find-tx-size #:get-above-tx-width #:get-left-tx-height))
(in-package :clairn/media/av1-cdfsel)

(defconstant +tx-set-dctonly+ 0)

(defparameter +palette-y-color-keys+
  '(:palette-size-2-y-color :palette-size-3-y-color :palette-size-4-y-color
    :palette-size-5-y-color :palette-size-6-y-color :palette-size-7-y-color
    :palette-size-8-y-color)
  "TilePaletteSize<n>YColorCdf for n = 2..8.")

(defparameter +palette-uv-color-keys+
  '(:palette-size-2-uv-color :palette-size-3-uv-color :palette-size-4-uv-color
    :palette-size-5-uv-color :palette-size-6-uv-color :palette-size-7-uv-color
    :palette-size-8-uv-color)
  "TilePaletteSize<n>UVColorCdf for n = 2..8.")

;;; ---------------------------------------------------------------- helpers

(defun flag (x)
  "A boolean of the specification, held as 0/1 or NIL/T."
  (and x (not (eql x 0))))

(defun bit01 (x)
  (if (flag x) 1 0))

(defun block-width (bsize) (* 4 (aref *num-4x4-blocks-wide* bsize)))
(defun block-height (bsize) (* 4 (aref *num-4x4-blocks-high* bsize)))

(defun tile-ref (key &rest indexes)
  "The CDF of Tile array KEY at INDEXES, as (values array offset n)."
  (let* ((a (tile-cdf key))
         (rank (array-rank a))
         (subs (append indexes
                       (make-list (- rank (length indexes)) :initial-element 0))))
    (values a (apply #'array-row-major-index a subs)
            (1- (array-dimension a (1- rank))))))

(defun constructed-cdf (cdf0)
  "The CDF of two symbols { cdf0, 1 << 15, 0 }."
  (let ((v (make-array 3)))
    (setf (aref v 0) cdf0 (aref v 1) (ash 1 15) (aref v 2) 0)
    (values v 0 2)))

;;; ----------------------------------------------------- transform helpers

(defun find-tx-size (w h)
  "find_tx_size: the transform size W by H."
  (dotimes (tx-sz +tx-sizes-all+ (av1-fail "no transform size"))
    (when (and (= (aref *tx-width* tx-sz) w) (= (aref *tx-height* tx-sz) h))
      (return tx-sz))))

(defun get-tx-set (tx-sz)
  "get_tx_set (5.11.48)."
  (let ((tx-sz-sqr (aref *tx-size-sqr* tx-sz))
        (tx-sz-sqr-up (aref *tx-size-sqr-up* tx-sz)))
    (cond ((> tx-sz-sqr-up +tx-32x32+) +tx-set-dctonly+)
          ((flag *is-inter*)
           (cond ((or (flag *reduced-tx-set*) (= tx-sz-sqr-up +tx-32x32+)) +tx-set-inter-3+)
                 ((= tx-sz-sqr +tx-16x16+) +tx-set-inter-2+)
                 (t +tx-set-inter-1+)))
          ((= tx-sz-sqr-up +tx-32x32+) +tx-set-dctonly+)
          ((flag *reduced-tx-set*) +tx-set-intra-2+)
          ((= tx-sz-sqr +tx-16x16+) +tx-set-intra-2+)
          (t +tx-set-intra-1+))))

(defun is-tx-type-in-set (tx-set tx-type)
  (= 1 (if (flag *is-inter*)
           (aref *tx-type-in-set-inter* tx-set tx-type)
           (aref *tx-type-in-set-intra* tx-set tx-type))))

(defun compute-tx-type (plane tx-sz block-x block-y)
  "compute_tx_type (5.11.40)."
  (let ((tx-sz-sqr-up (aref *tx-size-sqr-up* tx-sz)))
    (when (or (flag *lossless*) (> tx-sz-sqr-up +tx-32x32+))
      (return-from compute-tx-type +dct-dct+))
    (let ((tx-set (get-tx-set tx-sz)))
      (when (= plane 0)
        (return-from compute-tx-type (aref *tx-types* block-y block-x)))
      (if (flag *is-inter*)
          (let* ((x4 (max *mi-col* (ash block-x *subsampling-x*)))
                 (y4 (max *mi-row* (ash block-y *subsampling-y*)))
                 (tx-type (aref *tx-types* y4 x4)))
            (if (is-tx-type-in-set tx-set tx-type) tx-type +dct-dct+))
          (let ((tx-type (aref *mode-to-txfm* *uv-mode*)))
            (if (is-tx-type-in-set tx-set tx-type) tx-type +dct-dct+))))))

(defun get-tx-class (tx-type)
  (cond ((or (= tx-type +v-dct+) (= tx-type +v-adst+) (= tx-type +v-flipadst+))
         +tx-class-vert+)
        ((or (= tx-type +h-dct+) (= tx-type +h-adst+) (= tx-type +h-flipadst+))
         +tx-class-horiz+)
        (t +tx-class-2d+)))

(defun get-above-tx-width (row col)
  (when (= row *mi-row*)
    (cond ((not (flag *avail-u*)) (return-from get-above-tx-width 64))
          ((and (flag (aref *skips* (1- row) col)) (flag (aref *is-inters* (1- row) col)))
           (return-from get-above-tx-width
             (block-width (aref *mi-sizes* (1- row) col))))))
  (aref *tx-width* (aref *inter-tx-sizes* (1- row) col)))

(defun get-left-tx-height (row col)
  (when (= col *mi-col*)
    (cond ((not (flag *avail-l*)) (return-from get-left-tx-height 64))
          ((and (flag (aref *skips* row (1- col))) (flag (aref *is-inters* row (1- col))))
           (return-from get-left-tx-height
             (block-height (aref *mi-sizes* row (1- col)))))))
  (aref *tx-height* (aref *inter-tx-sizes* row (1- col))))

;;; ------------------------------------------------- reference frame contexts

(defun check-backward (ref-frame)
  (and (>= ref-frame +bwdref-frame+) (<= ref-frame +altref-frame+)))

(defun count-refs (frame-type)
  (let ((c 0))
    (when (flag *avail-u*)
      (when (= (aref *above-ref-frame* 0) frame-type) (incf c))
      (when (= (aref *above-ref-frame* 1) frame-type) (incf c)))
    (when (flag *avail-l*)
      (when (= (aref *left-ref-frame* 0) frame-type) (incf c))
      (when (= (aref *left-ref-frame* 1) frame-type) (incf c)))
    c))

(defun ref-count-ctx (counts0 counts1)
  (cond ((< counts0 counts1) 0) ((= counts0 counts1) 1) (t 2)))

(defun comp-ref-ctx ()
  (ref-count-ctx (+ (count-refs +last-frame+) (count-refs +last2-frame+))
                 (+ (count-refs +last3-frame+) (count-refs +golden-frame+))))

(defun comp-ref-p1-ctx ()
  (ref-count-ctx (count-refs +last-frame+) (count-refs +last2-frame+)))

(defun comp-ref-p2-ctx ()
  (ref-count-ctx (count-refs +last3-frame+) (count-refs +golden-frame+)))

(defun comp-bwdref-ctx ()
  (ref-count-ctx (+ (count-refs +bwdref-frame+) (count-refs +altref2-frame+))
                 (count-refs +altref-frame+)))

(defun comp-bwdref-p1-ctx ()
  (ref-count-ctx (count-refs +bwdref-frame+) (count-refs +altref2-frame+)))

(defun single-ref-p1-ctx ()
  (ref-count-ctx (+ (count-refs +last-frame+) (count-refs +last2-frame+)
                    (count-refs +last3-frame+) (count-refs +golden-frame+))
                 (+ (count-refs +bwdref-frame+) (count-refs +altref2-frame+)
                    (count-refs +altref-frame+))))

(defun uni-comp-ref-p1-ctx ()
  (ref-count-ctx (count-refs +last2-frame+)
                 (+ (count-refs +last3-frame+) (count-refs +golden-frame+))))

(defun is-samedir-ref-pair (ref0 ref1)
  (eq (>= ref0 +bwdref-frame+) (>= ref1 +bwdref-frame+)))

(defun comp-mode-ctx ()
  (let ((avail-u (flag *avail-u*)) (avail-l (flag *avail-l*))
        (above-single (flag *above-single*)) (left-single (flag *left-single*))
        (above0 (aref *above-ref-frame* 0)) (left0 (aref *left-ref-frame* 0)))
    (cond ((and avail-u avail-l)
           (cond ((and above-single left-single)
                  (logxor (bit01 (check-backward above0)) (bit01 (check-backward left0))))
                 (above-single
                  (+ 2 (bit01 (or (check-backward above0) (flag *above-intra*)))))
                 (left-single
                  (+ 2 (bit01 (or (check-backward left0) (flag *left-intra*)))))
                 (t 4)))
          (avail-u (if above-single (bit01 (check-backward above0)) 3))
          (avail-l (if left-single (bit01 (check-backward left0)) 3))
          (t 1))))

(defun comp-ref-type-ctx ()
  (let* ((above0 (aref *above-ref-frame* 0)) (above1 (aref *above-ref-frame* 1))
         (left0 (aref *left-ref-frame* 0)) (left1 (aref *left-ref-frame* 1))
         (avail-u (flag *avail-u*)) (avail-l (flag *avail-l*))
         (above-intra (flag *above-intra*)) (left-intra (flag *left-intra*))
         (above-comp-inter (and avail-u (not above-intra) (not (flag *above-single*))))
         (left-comp-inter (and avail-l (not left-intra) (not (flag *left-single*))))
         (above-uni-comp (and above-comp-inter (is-samedir-ref-pair above0 above1)))
         (left-uni-comp (and left-comp-inter (is-samedir-ref-pair left0 left1))))
    (cond ((and avail-u (not above-intra) avail-l (not left-intra))
           (let ((samedir (bit01 (is-samedir-ref-pair above0 left0))))
             (cond ((and (not above-comp-inter) (not left-comp-inter))
                    (+ 1 (* 2 samedir)))
                   ((not above-comp-inter)
                    (if (not left-uni-comp) 1 (+ 3 samedir)))
                   ((not left-comp-inter)
                    (if (not above-uni-comp) 1 (+ 3 samedir)))
                   ((and (not above-uni-comp) (not left-uni-comp)) 0)
                   ((or (not above-uni-comp) (not left-uni-comp)) 2)
                   (t (+ 3 (bit01 (eq (= above0 +bwdref-frame+)
                                      (= left0 +bwdref-frame+))))))))
          ((and avail-u avail-l)
           (cond (above-comp-inter (+ 1 (* 2 (bit01 above-uni-comp))))
                 (left-comp-inter (+ 1 (* 2 (bit01 left-uni-comp))))
                 (t 2)))
          (above-comp-inter (* 4 (bit01 above-uni-comp)))
          (left-comp-inter (* 4 (bit01 left-uni-comp)))
          (t 2))))

(defun comp-group-idx-ctx ()
  (let ((ctx 0))
    (when (flag *avail-u*)
      (cond ((not (flag *above-single*))
             (incf ctx (aref *comp-group-idxs* (1- *mi-row*) *mi-col*)))
            ((= (aref *above-ref-frame* 0) +altref-frame+) (incf ctx 3))))
    (when (flag *avail-l*)
      (cond ((not (flag *left-single*))
             (incf ctx (aref *comp-group-idxs* *mi-row* (1- *mi-col*))))
            ((= (aref *left-ref-frame* 0) +altref-frame+) (incf ctx 3))))
    (min 5 ctx)))

(defun compound-idx-ctx ()
  (let* ((fwd (abs (get-relative-dist (aref *order-hints* (aref *ref-frame* 0)) *order-hint*)))
         (bck (abs (get-relative-dist (aref *order-hints* (aref *ref-frame* 1)) *order-hint*)))
         (ctx (if (= fwd bck) 3 0)))
    (when (flag *avail-u*)
      (cond ((not (flag *above-single*))
             (incf ctx (aref *compound-idxs* (1- *mi-row*) *mi-col*)))
            ((= (aref *above-ref-frame* 0) +altref-frame+) (incf ctx))))
    (when (flag *avail-l*)
      (cond ((not (flag *left-single*))
             (incf ctx (aref *compound-idxs* *mi-row* (1- *mi-col*))))
            ((= (aref *left-ref-frame* 0) +altref-frame+) (incf ctx))))
    ctx))

;;; ----------------------------------------------------- block mode contexts

(defun intra-frame-y-mode-ctx ()
  "(values abovemode leftmode)."
  (values (aref *intra-mode-context*
                (if (flag *avail-u*) (aref *y-modes* (1- *mi-row*) *mi-col*) +dc-pred+))
          (aref *intra-mode-context*
                (if (flag *avail-l*) (aref *y-modes* *mi-row* (1- *mi-col*)) +dc-pred+))))

(defun partition-cdf (bsize r c)
  "The partition CDF for block size BSIZE at R, C, as (values array offset n)."
  (let* ((bsl (aref *mi-width-log2* bsize))
         (above (and (flag *avail-u*)
                     (< (aref *mi-width-log2* (aref *mi-sizes* (1- r) c)) bsl)))
         (left (and (flag *avail-l*)
                    (< (aref *mi-height-log2* (aref *mi-sizes* r (1- c))) bsl)))
         (ctx (+ (* 2 (bit01 left)) (bit01 above))))
    (tile-ref (case bsl
                (1 :partition-w8) (2 :partition-w16) (3 :partition-w32)
                (4 :partition-w64) (t :partition-w128))
              ctx)))

(defun split-cdf (bsize r c parts part4)
  "split_or_horz / split_or_vert: the CDF built from the partition CDF."
  (multiple-value-bind (a off) (partition-cdf bsize r c)
    (flet ((p (k) (- (row-major-aref a (+ off k)) (row-major-aref a (+ off k -1)))))
      (let ((psum (reduce #'+ (mapcar #'p parts))))
        (when (/= bsize +block-128x128+)
          (incf psum (p part4)))
        (constructed-cdf (- (ash 1 15) psum))))))

(defun tx-depth-ctx (max-rect-tx-size)
  (let* ((max-tx-width (aref *tx-width* max-rect-tx-size))
         (max-tx-height (aref *tx-height* max-rect-tx-size))
         (above-w (cond ((and (flag *avail-u*)
                              (flag (aref *is-inters* (1- *mi-row*) *mi-col*)))
                         (block-width (aref *mi-sizes* (1- *mi-row*) *mi-col*)))
                        ((flag *avail-u*) (get-above-tx-width *mi-row* *mi-col*))
                        (t 0)))
         (left-h (cond ((and (flag *avail-l*)
                             (flag (aref *is-inters* *mi-row* (1- *mi-col*))))
                        (block-height (aref *mi-sizes* *mi-row* (1- *mi-col*))))
                       ((flag *avail-l*) (get-left-tx-height *mi-row* *mi-col*))
                       (t 0))))
    (+ (bit01 (>= above-w max-tx-width)) (bit01 (>= left-h max-tx-height)))))

(defun txfm-split-ctx (row col tx-sz)
  (let* ((above (bit01 (< (get-above-tx-width row col) (aref *tx-width* tx-sz))))
         (left (bit01 (< (get-left-tx-height row col) (aref *tx-height* tx-sz))))
         (size (min 64 (max (block-width *mi-size*) (block-height *mi-size*))))
         (max-tx-sz (find-tx-size size size))
         (tx-sz-sqr-up (aref *tx-size-sqr-up* tx-sz)))
    (+ (* 3 (bit01 (/= tx-sz-sqr-up max-tx-sz)))
       (* 6 (- +tx-sizes+ 1 max-tx-sz))
       above left)))

(defun segment-id-ctx (prev-ul prev-u prev-l)
  (cond ((< prev-ul 0) 0)
        ((and (= prev-ul prev-u) (= prev-ul prev-l)) 2)
        ((or (= prev-ul prev-u) (= prev-ul prev-l) (= prev-u prev-l)) 1)
        (t 0)))

(defun is-inter-ctx ()
  (let ((left-intra (flag *left-intra*)) (above-intra (flag *above-intra*)))
    (cond ((and (flag *avail-u*) (flag *avail-l*))
           (if (and left-intra above-intra) 3 (bit01 (or left-intra above-intra))))
          ((or (flag *avail-u*) (flag *avail-l*))
           (* 2 (bit01 (if (flag *avail-u*) above-intra left-intra))))
          (t 0))))

(defun interp-filter-ctx (dir)
  (let ((ctx (* 4 (+ (* 2 (logand dir 1))
                     (bit01 (> (aref *ref-frame* 1) +intra-frame+)))))
        (left-type 3) (above-type 3) (ref0 (aref *ref-frame* 0)))
    (when (flag *avail-l*)
      (when (or (= (aref *ref-frames* *mi-row* (1- *mi-col*) 0) ref0)
                (= (aref *ref-frames* *mi-row* (1- *mi-col*) 1) ref0))
        (setf left-type (aref *interp-filters* *mi-row* (1- *mi-col*) dir))))
    (when (flag *avail-u*)
      (when (or (= (aref *ref-frames* (1- *mi-row*) *mi-col* 0) ref0)
                (= (aref *ref-frames* (1- *mi-row*) *mi-col* 1) ref0))
        (setf above-type (aref *interp-filters* (1- *mi-row*) *mi-col* dir))))
    (+ ctx (cond ((= left-type above-type) left-type)
                 ((= left-type 3) above-type)
                 ((= above-type 3) left-type)
                 (t 3)))))

(defun has-palette-y-ctx ()
  (+ (bit01 (and (flag *avail-u*)
                 (> (aref *palette-sizes* 0 (1- *mi-row*) *mi-col*) 0)))
     (bit01 (and (flag *avail-l*)
                 (> (aref *palette-sizes* 0 *mi-row* (1- *mi-col*)) 0)))))

(defun uv-mode-cdf ()
  (let ((allowed (if (flag *lossless*)
                     (= (get-plane-residual-size *mi-size* 1) +block-4x4+)
                     (<= (max (block-width *mi-size*) (block-height *mi-size*)) 32))))
    (tile-ref (if allowed :uv-mode-cfl-allowed :uv-mode-cfl-not-allowed) *y-mode*)))

;;; ------------------------------------------------------ coefficient contexts

(defun max-x4-y4 (plane)
  (if (> plane 0)
      (values (ash *mi-cols* (- *subsampling-x*)) (ash *mi-rows* (- *subsampling-y*)))
      (values *mi-cols* *mi-rows*)))

(defun all-zero-ctx (plane tx-sz x4 y4 w4 h4)
  (multiple-value-bind (max-x4 max-y4) (max-x4-y4 plane)
    (let* ((w (aref *tx-width* tx-sz))
           (h (aref *tx-height* tx-sz))
           (bsize (get-plane-residual-size *mi-size* plane))
           (bw (block-width bsize))
           (bh (block-height bsize)))
      (if (= plane 0)
          (let ((top 0) (left 0))
            (dotimes (k w4)
              (when (< (+ x4 k) max-x4)
                (setf top (max top (aref *above-level-context* plane (+ x4 k))))))
            (dotimes (k h4)
              (when (< (+ y4 k) max-y4)
                (setf left (max left (aref *left-level-context* plane (+ y4 k))))))
            (setf top (min top 255) left (min left 255))
            (cond ((and (= bw w) (= bh h)) 0)
                  ((and (= top 0) (= left 0)) 1)
                  ((or (= top 0) (= left 0)) (+ 2 (bit01 (> (max top left) 3))))
                  ((<= (max top left) 3) 4)
                  ((<= (min top left) 3) 5)
                  (t 6)))
          (let ((above 0) (left 0))
            (dotimes (i w4)
              (when (< (+ x4 i) max-x4)
                (setf above (logior above
                                    (aref *above-level-context* plane (+ x4 i))
                                    (aref *above-dc-context* plane (+ x4 i))))))
            (dotimes (i h4)
              (when (< (+ y4 i) max-y4)
                (setf left (logior left
                                   (aref *left-level-context* plane (+ y4 i))
                                   (aref *left-dc-context* plane (+ y4 i))))))
            (+ (bit01 (/= above 0)) (bit01 (/= left 0)) 7
               (if (> (* bw bh) (* w h)) 3 0)))))))

(defun eob-pt-ctx (plane tx-sz x4 y4)
  (if (= (get-tx-class (compute-tx-type plane tx-sz x4 y4)) +tx-class-2d+) 0 1))

(defun get-coeff-base-ctx (tx-sz plane block-x block-y pos c is-eob)
  (let* ((adj-tx-sz (aref *adjusted-tx-size* tx-sz))
         (bwl (aref *tx-width-log2* adj-tx-sz))
         (width (ash 1 bwl))
         (height (aref *tx-height* adj-tx-sz))
         (tx-type (compute-tx-type plane tx-sz block-x block-y)))
    (when (flag is-eob)
      (return-from get-coeff-base-ctx
        (cond ((= c 0) (- +sig-coef-contexts+ 4))
              ((<= c (floor (ash height bwl) 8)) (- +sig-coef-contexts+ 3))
              ((<= c (floor (ash height bwl) 4)) (- +sig-coef-contexts+ 2))
              (t (- +sig-coef-contexts+ 1)))))
    (let* ((tx-class (get-tx-class tx-type))
           (row (ash pos (- bwl)))
           (col (- pos (ash row bwl)))
           (mag 0))
      (dotimes (idx +sig-ref-diff-offset-num+)
        (let ((ref-row (+ row (aref *sig-ref-diff-offset* tx-class idx 0)))
              (ref-col (+ col (aref *sig-ref-diff-offset* tx-class idx 1))))
          (when (and (>= ref-row 0) (>= ref-col 0) (< ref-row height) (< ref-col width))
            (incf mag (min (abs (aref *quant* (+ (ash ref-row bwl) ref-col))) 3)))))
      (let ((ctx (min (ash (+ mag 1) -1) 4)))
        (if (= tx-class +tx-class-2d+)
            (if (and (= row 0) (= col 0))
                0
                (+ ctx (aref *coeff-base-ctx-offset* tx-sz (min row 4) (min col 4))))
            (+ ctx (aref *coeff-base-pos-ctx-offset*
                         (min (if (= tx-class +tx-class-vert+) row col) 2))))))))

(defun dc-sign-ctx (plane x4 y4 w4 h4)
  (multiple-value-bind (max-x4 max-y4) (max-x4-y4 plane)
    (let ((dc-sign 0))
      (flet ((count-sign (sign)
               (cond ((= sign 1) (decf dc-sign))
                     ((= sign 2) (incf dc-sign)))))
        (dotimes (k w4)
          (when (< (+ x4 k) max-x4)
            (count-sign (aref *above-dc-context* plane (+ x4 k)))))
        (dotimes (k h4)
          (when (< (+ y4 k) max-y4)
            (count-sign (aref *left-dc-context* plane (+ y4 k))))))
      (cond ((< dc-sign 0) 1) ((> dc-sign 0) 2) (t 0)))))

(defun coeff-br-ctx (tx-sz plane x4 y4 pos)
  (let* ((adj-tx-sz (aref *adjusted-tx-size* tx-sz))
         (bwl (aref *tx-width-log2* adj-tx-sz))
         (txw (aref *tx-width* adj-tx-sz))
         (txh (aref *tx-height* adj-tx-sz))
         (row (ash pos (- bwl)))
         (col (- pos (ash row bwl)))
         (mag 0)
         (tx-class (get-tx-class (compute-tx-type plane tx-sz x4 y4))))
    (dotimes (idx 3)
      (let ((ref-row (+ row (aref *mag-ref-offset-with-tx-class* tx-class idx 0)))
            (ref-col (+ col (aref *mag-ref-offset-with-tx-class* tx-class idx 1))))
        (when (and (>= ref-row 0) (>= ref-col 0) (< ref-row txh) (< ref-col (ash 1 bwl)))
          (incf mag (min (aref *quant* (+ (* ref-row txw) ref-col))
                         (+ +coeff-base-range+ +num-base-levels+ 1))))))
    (setf mag (min (ash (+ mag 1) -1) 6))
    (cond ((= pos 0) mag)
          ((= tx-class 0) (if (and (< row 2) (< col 2)) (+ mag 7) (+ mag 14)))
          ((= tx-class 1) (if (= col 0) (+ mag 7) (+ mag 14)))
          (t (if (= row 0) (+ mag 7) (+ mag 14))))))

;;; ------------------------------------------------------------- selection

(defun select-cdf (element &key c i idx dir comp set pos ptype plane scan
                                tx-sz tx-sz-ctx x4 y4 w4 h4 eob-pt b-size r
                                max-rect-tx-size row col prev-l prev-u prev-ul
                                sign-u sign-v bsize-ctx
                   &allow-other-keys)
  "The CDF for syntax ELEMENT (a keyword, use_intrabc is :use-intrabc), as
(values array offset n).  The keyword arguments are the local variables of the
calling syntax function."
  (ecase element
    (:use-intrabc (tile-ref :intrabc))
    (:intra-frame-y-mode
     (multiple-value-bind (abovemode leftmode) (intra-frame-y-mode-ctx)
       (tile-ref :intra-frame-y-mode abovemode leftmode)))
    (:y-mode (tile-ref :y-mode (aref *size-group* *mi-size*)))
    (:uv-mode (uv-mode-cdf))
    (:angle-delta-y (tile-ref :angle-delta (- *y-mode* +v-pred+)))
    (:angle-delta-uv (tile-ref :angle-delta (- *uv-mode* +v-pred+)))
    (:partition (partition-cdf b-size r c))
    (:split-or-horz
     (split-cdf b-size r c
                (list +partition-vert+ +partition-split+ +partition-horz-a+
                      +partition-vert-a+ +partition-vert-b+)
                +partition-vert-4+))
    (:split-or-vert
     (split-cdf b-size r c
                (list +partition-horz+ +partition-split+ +partition-horz-a+
                      +partition-horz-b+ +partition-vert-a+)
                +partition-horz-4+))
    (:tx-depth
     (let ((ctx (tx-depth-ctx max-rect-tx-size)))
       (tile-ref (case (aref *max-tx-depth* *mi-size*)
                   (4 :tx-64x64) (3 :tx-32x32) (2 :tx-16x16) (t :tx-8x8))
                 ctx)))
    (:txfm-split (tile-ref :txfm-split (txfm-split-ctx row col tx-sz)))
    (:segment-id (tile-ref :segment-id (segment-id-ctx prev-ul prev-u prev-l)))
    (:seg-id-predicted
     (tile-ref :segment-id-predicted
               (+ (aref *left-seg-pred-context* *mi-row*)
                  (aref *above-seg-pred-context* *mi-col*))))
    (:new-mv (tile-ref :new-mv *new-mv-context*))
    (:zero-mv (tile-ref :zero-mv *zero-mv-context*))
    (:ref-mv (tile-ref :ref-mv *ref-mv-context*))
    (:drl-mode (tile-ref :drl-mode (aref *drl-ctx-stack* idx)))
    (:is-inter (tile-ref :is-inter (is-inter-ctx)))
    (:use-filter-intra (tile-ref :filter-intra *mi-size*))
    (:filter-intra-mode (tile-ref :filter-intra-mode))
    (:comp-mode (tile-ref :comp-mode (comp-mode-ctx)))
    (:skip-mode
     (tile-ref :skip-mode
               (+ (if (flag *avail-u*) (aref *skip-modes* (1- *mi-row*) *mi-col*) 0)
                  (if (flag *avail-l*) (aref *skip-modes* *mi-row* (1- *mi-col*)) 0))))
    (:skip
     (tile-ref :skip
               (+ (if (flag *avail-u*) (aref *skips* (1- *mi-row*) *mi-col*) 0)
                  (if (flag *avail-l*) (aref *skips* *mi-row* (1- *mi-col*)) 0))))
    (:comp-ref (tile-ref :comp-ref (comp-ref-ctx) 0))
    (:comp-ref-p1 (tile-ref :comp-ref (comp-ref-p1-ctx) 1))
    (:comp-ref-p2 (tile-ref :comp-ref (comp-ref-p2-ctx) 2))
    (:comp-bwdref (tile-ref :comp-bwd-ref (comp-bwdref-ctx) 0))
    (:comp-bwdref-p1 (tile-ref :comp-bwd-ref (comp-bwdref-p1-ctx) 1))
    (:single-ref-p1 (tile-ref :single-ref (single-ref-p1-ctx) 0))
    (:single-ref-p2 (tile-ref :single-ref (comp-bwdref-ctx) 1))
    (:single-ref-p3 (tile-ref :single-ref (comp-ref-ctx) 2))
    (:single-ref-p4 (tile-ref :single-ref (comp-ref-p1-ctx) 3))
    (:single-ref-p5 (tile-ref :single-ref (comp-ref-p2-ctx) 4))
    (:single-ref-p6 (tile-ref :single-ref (comp-bwdref-p1-ctx) 5))
    (:compound-mode
     (tile-ref :compound-mode
               (aref *compound-mode-ctx-map* (ash *ref-mv-context* -1)
                     (min *new-mv-context* (1- +comp-newmv-ctxs+)))))
    (:interp-filter (tile-ref :interp-filter (interp-filter-ctx dir)))
    (:motion-mode (tile-ref :motion-mode *mi-size*))
    (:mv-joint (tile-ref :mv-joint *mv-ctx*))
    (:mv-sign (tile-ref :mv-sign *mv-ctx* comp))
    (:mv-class (tile-ref :mv-class *mv-ctx* comp))
    (:mv-class0-bit (tile-ref :mv-class0-bit *mv-ctx* comp))
    (:mv-class0-fr (tile-ref :mv-class0-fr *mv-ctx* comp *mv-class0-bit*))
    (:mv-class0-hp (tile-ref :mv-class0-hp *mv-ctx* comp))
    (:mv-fr (tile-ref :mv-fr *mv-ctx* comp))
    (:mv-hp (tile-ref :mv-hp *mv-ctx* comp))
    (:mv-bit (tile-ref :mv-bit *mv-ctx* comp i))
    (:all-zero (tile-ref :txb-skip tx-sz-ctx (all-zero-ctx plane tx-sz x4 y4 w4 h4)))
    ((:eob-pt-16 :eob-pt-32 :eob-pt-64 :eob-pt-128 :eob-pt-256)
     (tile-ref element ptype (eob-pt-ctx plane tx-sz x4 y4)))
    ((:eob-pt-512 :eob-pt-1024) (tile-ref element ptype))
    (:eob-extra (tile-ref :eob-extra tx-sz-ctx ptype (- eob-pt 3)))
    (:coeff-base
     (tile-ref :coeff-base tx-sz-ctx ptype
               (get-coeff-base-ctx tx-sz plane x4 y4 (aref scan c) c 0)))
    (:coeff-base-eob
     (tile-ref :coeff-base-eob tx-sz-ctx ptype
               (+ (- (get-coeff-base-ctx tx-sz plane x4 y4 (aref scan c) c 1)
                     +sig-coef-contexts+)
                  +sig-coef-contexts-eob+)))
    (:dc-sign (tile-ref :dc-sign ptype (dc-sign-ctx plane x4 y4 w4 h4)))
    (:coeff-br
     (tile-ref :coeff-br (min tx-sz-ctx +tx-32x32+) ptype
               (coeff-br-ctx tx-sz plane x4 y4 pos)))
    (:has-palette-y (tile-ref :palette-y-mode bsize-ctx (has-palette-y-ctx)))
    (:has-palette-uv (tile-ref :palette-uv-mode (if (> *palette-size-y* 0) 1 0)))
    (:palette-size-y-minus-2 (tile-ref :palette-y-size bsize-ctx))
    (:palette-size-uv-minus-2 (tile-ref :palette-uv-size bsize-ctx))
    (:palette-color-idx-y
     (tile-ref (nth (- *palette-size-y* 2) +palette-y-color-keys+)
               (aref *palette-color-context* *color-context-hash*)))
    (:palette-color-idx-uv
     (tile-ref (nth (- *palette-size-uv* 2) +palette-uv-color-keys+)
               (aref *palette-color-context* *color-context-hash*)))
    (:delta-q-abs (tile-ref :delta-q))
    (:delta-lf-abs
     (if (flag *delta-lf-multi*) (tile-ref :delta-lf-multi i) (tile-ref :delta-lf)))
    (:intra-tx-type
     (let ((intra-dir (if (flag *use-filter-intra*)
                          (aref *filter-intra-mode-to-intra-dir* *filter-intra-mode*)
                          *y-mode*)))
       (tile-ref (if (= set +tx-set-intra-1+) :intra-tx-type-set1 :intra-tx-type-set2)
                 (aref *tx-size-sqr* tx-sz) intra-dir)))
    (:inter-tx-type
     (cond ((= set +tx-set-inter-1+)
            (tile-ref :inter-tx-type-set1 (aref *tx-size-sqr* tx-sz)))
           ((= set +tx-set-inter-2+) (tile-ref :inter-tx-type-set2))
           (t (tile-ref :inter-tx-type-set3 (aref *tx-size-sqr* tx-sz)))))
    (:comp-ref-type (tile-ref :comp-ref-type (comp-ref-type-ctx)))
    (:uni-comp-ref (tile-ref :uni-comp-ref (single-ref-p1-ctx) 0))
    (:uni-comp-ref-p1 (tile-ref :uni-comp-ref (uni-comp-ref-p1-ctx) 1))
    (:uni-comp-ref-p2 (tile-ref :uni-comp-ref (comp-ref-p2-ctx) 2))
    (:comp-group-idx (tile-ref :comp-group-idx (comp-group-idx-ctx)))
    (:compound-idx (tile-ref :compound-idx (compound-idx-ctx)))
    (:compound-type (tile-ref :compound-type *mi-size*))
    (:interintra (tile-ref :inter-intra (1- (aref *size-group* *mi-size*))))
    (:interintra-mode (tile-ref :inter-intra-mode (1- (aref *size-group* *mi-size*))))
    (:wedge-index (tile-ref :wedge-index *mi-size*))
    (:wedge-interintra (tile-ref :wedge-inter-intra *mi-size*))
    (:use-obmc (tile-ref :use-obmc *mi-size*))
    (:cfl-alpha-signs (tile-ref :cfl-sign))
    (:cfl-alpha-u (tile-ref :cfl-alpha (+ (* 3 (- sign-u 1)) sign-v)))
    (:cfl-alpha-v (tile-ref :cfl-alpha (+ (* 3 (- sign-v 1)) sign-u)))
    (:use-wiener (tile-ref :use-wiener))
    (:use-sgrproj (tile-ref :use-sgrproj))
    (:restoration-type (tile-ref :restoration-type))))
