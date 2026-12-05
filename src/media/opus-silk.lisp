;;;; The SILK decoder of Opus (RFC 6716, section 4.2), ported from the
;;;; fixed-point decoder of libopus 1.5.2 (silk/dec_API.c, decode_frame.c,
;;;; decode_indices.c, decode_pulses.c, shell_coder.c, code_signs.c,
;;;; decode_parameters.c, decode_pitch.c, decode_core.c, NLSF_decode.c,
;;;; gain_quant.c, stereo_decode_pred.c, stereo_MS_to_LR.c,
;;;; decoder_set_fs.c), so that its output matches libopus to the bit.
;;;;
;;;; Only normal decoding is done (lostFlag 0): the packet loss concealment
;;;; and the comfort noise of libopus only update their own state when no
;;;; packet is lost, so they are left out.  The output is resampled to
;;;; 48 kHz.

(defpackage :clairn/media/opus-silk
  (:use :cl)
  (:import-from :clairn/media/opus-range #:ec-dec-icdf #:ec-dec-bit-logp)
  (:import-from :clairn/media/opus-silk-dsp
                #:s32 #:s16 #:sat16 #:limit #:smulwb #:smlawb #:smulww #:smulbb #:smlabb
                #:rshift-round #:add-sat32 #:lshift-sat32 #:div32-16
                #:inverse32-varq #:div32-varq #:silk-rand #:log2lin
                #:s16vec #:s32vec
                #:nlsf-stabilize #:nlsf2a #:lpc-analysis-filter
                #:make-resampler #:copy-resampler-state #:resampler-init #:resample)
  (:import-from :clairn/media/opus-silk-data
                #:+type-offset-vad-i-cdf+ #:+type-offset-no-vad-i-cdf+ #:+delta-gain-i-cdf+
                #:+gain-i-cdf+ #:+uniform3-i-cdf+ #:+uniform4-i-cdf+ #:+uniform5-i-cdf+
                #:+uniform6-i-cdf+ #:+uniform8-i-cdf+ #:+nlsf-ext-i-cdf+
                #:+nlsf-interpolation-factor-i-cdf+ #:+pitch-delta-i-cdf+ #:+pitch-lag-i-cdf+
                #:+pitch-contour-i-cdf+ #:+pitch-contour-nb-i-cdf+
                #:+pitch-contour-10-ms-i-cdf+ #:+pitch-contour-10-ms-nb-i-cdf+
                #:+ltp-per-index-i-cdf+ #:+ltp-gain-i-cdf-0+ #:+ltp-gain-i-cdf-1+
                #:+ltp-gain-i-cdf-2+ #:+ltpscale-i-cdf+ #:+ltp-gain-vq-0+ #:+ltp-gain-vq-1+
                #:+ltp-gain-vq-2+ #:+ltpscales-table-q14+ #:+rate-levels-i-cdf+
                #:+pulses-per-block-i-cdf+ #:+shell-code-table0+ #:+shell-code-table1+
                #:+shell-code-table2+ #:+shell-code-table3+ #:+shell-code-table-offsets+
                #:+sign-i-cdf+ #:+lsb-i-cdf+ #:+lbrr-flags-2-i-cdf+ #:+lbrr-flags-3-i-cdf+
                #:+stereo-pred-joint-i-cdf+ #:+stereo-pred-quant-q13+
                #:+stereo-only-code-mid-i-cdf+ #:+quantization-offsets-q10+
                #:+cb-lags-stage2+ #:+cb-lags-stage2-10-ms+ #:+cb-lags-stage3+
                #:+cb-lags-stage3-10-ms+
                #:+nlsf-cb1-nb-mb-q8+ #:+nlsf-cb1-wght-q9+ #:+nlsf-cb1-i-cdf-nb-mb+
                #:+nlsf-pred-nb-mb-q8+ #:+nlsf-cb2-select-nb-mb+ #:+nlsf-cb2-i-cdf-nb-mb+
                #:+nlsf-delta-min-nb-mb-q15+
                #:+nlsf-cb1-wb-q8+ #:+nlsf-cb1-wb-wght-q9+ #:+nlsf-cb1-i-cdf-wb+
                #:+nlsf-pred-wb-q8+ #:+nlsf-cb2-select-wb+ #:+nlsf-cb2-i-cdf-wb+
                #:+nlsf-delta-min-wb-q15+)
  (:export #:make-silk-decoder #:silk-reset #:silk-decode))
(in-package :clairn/media/opus-silk)

(defconstant +type-no-voice-activity+ 0)
(defconstant +type-voiced+ 2)
(defconstant +code-independently+ 0)
(defconstant +code-independently-no-ltp-scaling+ 1)
(defconstant +code-conditionally+ 2)
(defconstant +max-frame-length+ 320)
(defconstant +max-lpc-order+ 16)
(defconstant +ltp-order+ 5)

;;; ---- the NLSF codebooks (tables_NLSF_CB_*.c)

(defstruct (nlsf-cb (:constructor make-nlsf-cb
                        (n-vectors order quant-step-size-q16 cb1-nlsf-q8 cb1-wght-q9
                         cb1-icdf pred-q8 ec-sel ec-icdf delta-min-q15)))
  n-vectors order quant-step-size-q16 cb1-nlsf-q8 cb1-wght-q9 cb1-icdf pred-q8 ec-sel
  ec-icdf delta-min-q15)

(defparameter *nlsf-cb-nb-mb*
  (make-nlsf-cb 32 10 11796 +nlsf-cb1-nb-mb-q8+ +nlsf-cb1-wght-q9+ +nlsf-cb1-i-cdf-nb-mb+
                +nlsf-pred-nb-mb-q8+ +nlsf-cb2-select-nb-mb+ +nlsf-cb2-i-cdf-nb-mb+
                +nlsf-delta-min-nb-mb-q15+))

(defparameter *nlsf-cb-wb*
  (make-nlsf-cb 32 16 9830 +nlsf-cb1-wb-q8+ +nlsf-cb1-wb-wght-q9+ +nlsf-cb1-i-cdf-wb+
                +nlsf-pred-wb-q8+ +nlsf-cb2-select-wb+ +nlsf-cb2-i-cdf-wb+
                +nlsf-delta-min-wb-q15+))

(defparameter *ltp-gain-icdfs* (vector +ltp-gain-i-cdf-0+ +ltp-gain-i-cdf-1+ +ltp-gain-i-cdf-2+))
(defparameter *ltp-vq-q7* (vector +ltp-gain-vq-0+ +ltp-gain-vq-1+ +ltp-gain-vq-2+))

;;; ---- the state of a channel (silk_decoder_state)

(defstruct (channel (:constructor make-channel ()))
  (prev-gain-q16 65536)
  (exc-q14 (s32vec +max-frame-length+))
  (slpc-q14-buf (s32vec +max-lpc-order+))
  (out-buf (s16vec (+ +max-frame-length+ 160)))
  (lag-prev 0) (last-gain-index 0)
  (fs-khz 0) (fs-api-hz 0) (nb-subfr 0) (frame-length 0) (subfr-length 0)
  (ltp-mem-length 0) (lpc-order 0)
  (prev-nlsf-q15 (s16vec +max-lpc-order+))
  (first-frame-after-reset 1)
  (pitch-lag-low-bits-icdf nil) (pitch-contour-icdf nil) (nlsf-cb nil)
  (n-frames-decoded 0) (n-frames-per-packet 0)
  (ec-prev-signal-type 0) (ec-prev-lag-index 0)
  (vad-flags (make-array 3 :initial-element 0))
  (lbrr-flag 0)
  (lbrr-flags (make-array 3 :initial-element 0))
  (resampler (make-resampler))
  (prev-signal-type 0)
  ;; silk_decoder_control
  (gains-q16 (make-array 4 :initial-element 0))
  (pred-coef-q12 (vector (s16vec 16) (s16vec 16)))
  (ltp-coef-q14 (s16vec 20))
  (pitch-l (make-array 4 :initial-element 0))
  (ltp-scale-q14 0)
  ;; SideInfoIndices
  (signal-type 0) (quant-offset-type 0)
  (gains-indices (make-array 4 :initial-element 0))
  (nlsf-indices (make-array 17 :initial-element 0))
  (nlsf-interp-coef-q2 0) (lag-index 0) (contour-index 0) (per-index 0)
  (ltp-index (make-array 4 :initial-element 0))
  (ltp-scale-index 0) (seed 0))

(defstruct (silk-decoder (:constructor %make-silk-decoder))
  (channels (vector (make-channel) (make-channel)))
  (pred-prev-q13 (make-array 2 :initial-element 0))
  (s-mid (s16vec 2))
  (s-side (s16vec 2))
  (n-channels-api 0)
  (n-channels-internal 0)
  (prev-decode-only-middle 0)
  ;; samplesOut1_tmp of silk_Decode, per channel: 2 samples of history, then the frame
  (out1 (vector (s16vec (+ +max-frame-length+ 2)) (s16vec (+ +max-frame-length+ 2))))
  (resampled (s16vec (* 3 +max-frame-length+)))
  (pulses (s16vec +max-frame-length+)))

(defun make-silk-decoder ()
  "A SILK decoder for up to two channels, as silk_InitDecoder makes it."
  (%make-silk-decoder))

(defun silk-reset (decoder)
  "Resets DECODER as silk_ResetDecoder does (the numbers of channels stay)."
  (setf (silk-decoder-channels decoder) (vector (make-channel) (make-channel))
        (silk-decoder-pred-prev-q13 decoder) (make-array 2 :initial-element 0)
        (silk-decoder-s-mid decoder) (s16vec 2)
        (silk-decoder-s-side decoder) (s16vec 2)
        (silk-decoder-prev-decode-only-middle decoder) 0)
  decoder)

;;; ---- decoder_set_fs.c

(defun decoder-set-fs (ch fs-khz fs-api-hz)
  (setf (channel-subfr-length ch) (* 5 fs-khz))
  (let ((frame-length (* (channel-nb-subfr ch) (channel-subfr-length ch))))
    (when (or (/= (channel-fs-khz ch) fs-khz) (/= (channel-fs-api-hz ch) fs-api-hz))
      (resampler-init (channel-resampler ch) (* fs-khz 1000) fs-api-hz)
      (setf (channel-fs-api-hz ch) fs-api-hz))
    (when (or (/= (channel-fs-khz ch) fs-khz) (/= frame-length (channel-frame-length ch)))
      (setf (channel-pitch-contour-icdf ch)
            (if (= fs-khz 8)
                (if (= (channel-nb-subfr ch) 4) +pitch-contour-nb-i-cdf+ +pitch-contour-10-ms-nb-i-cdf+)
                (if (= (channel-nb-subfr ch) 4) +pitch-contour-i-cdf+ +pitch-contour-10-ms-i-cdf+)))
      (when (/= (channel-fs-khz ch) fs-khz)
        (setf (channel-ltp-mem-length ch) (* 20 fs-khz)
              (channel-lpc-order ch) (if (= fs-khz 16) 16 10)
              (channel-nlsf-cb ch) (if (= fs-khz 16) *nlsf-cb-wb* *nlsf-cb-nb-mb*)
              (channel-pitch-lag-low-bits-icdf ch)
              (ecase fs-khz (16 +uniform8-i-cdf+) (12 +uniform6-i-cdf+) (8 +uniform4-i-cdf+))
              (channel-first-frame-after-reset ch) 1
              (channel-lag-prev ch) 100
              (channel-last-gain-index ch) 10
              (channel-prev-signal-type ch) +type-no-voice-activity+)
        (fill (channel-out-buf ch) 0)
        (fill (channel-slpc-q14-buf ch) 0))
      (setf (channel-fs-khz ch) fs-khz
            (channel-frame-length ch) frame-length))))

;;; ---- NLSF_unpack.c, decode_indices.c

(defun nlsf-unpack (ec-ix pred-q8 cb cb1-index)
  (let* ((order (nlsf-cb-order cb))
         (sel (nlsf-cb-ec-sel cb))
         (pred (nlsf-cb-pred-q8 cb))
         (p (floor (* cb1-index order) 2)))
    (loop for i from 0 below order by 2
          do (let ((entry (aref sel p)))
               (incf p)
               (setf (aref ec-ix i) (* (logand (ash entry -1) 7) 9)
                     (aref pred-q8 i) (aref pred (+ i (* (logand entry 1) (1- order))))
                     (aref ec-ix (1+ i)) (* (logand (ash entry -5) 7) 9)
                     (aref pred-q8 (1+ i))
                     (aref pred (+ i (* (logand (ash entry -4) 1) (1- order)) 1)))))))

(defun decode-indices (ch rd frame-index decode-lbrr cond-coding)
  (let ((ix (if (or decode-lbrr (/= 0 (aref (channel-vad-flags ch) frame-index)))
                (+ (ec-dec-icdf rd +type-offset-vad-i-cdf+ 8) 2)
                (ec-dec-icdf rd +type-offset-no-vad-i-cdf+ 8)))
        (nb-subfr (channel-nb-subfr ch))
        (gains (channel-gains-indices ch))
        (cb (channel-nlsf-cb ch)))
    (setf (channel-signal-type ch) (ash ix -1)
          (channel-quant-offset-type ch) (logand ix 1))
    ;; gains
    (if (= cond-coding +code-conditionally+)
        (setf (aref gains 0) (ec-dec-icdf rd +delta-gain-i-cdf+ 8))
        (setf (aref gains 0)
              (+ (ash (ec-dec-icdf rd +gain-i-cdf+ 8 (* 8 (channel-signal-type ch))) 3)
                 (ec-dec-icdf rd +uniform8-i-cdf+ 8))))
    (loop for i from 1 below nb-subfr
          do (setf (aref gains i) (ec-dec-icdf rd +delta-gain-i-cdf+ 8)))
    ;; NLSFs
    (let ((nlsf (channel-nlsf-indices ch))
          (ec-ix (make-array 16 :initial-element 0))
          (pred-q8 (make-array 16 :initial-element 0)))
      (setf (aref nlsf 0) (ec-dec-icdf rd (nlsf-cb-cb1-icdf cb) 8
                                       (* (ash (channel-signal-type ch) -1) (nlsf-cb-n-vectors cb))))
      (nlsf-unpack ec-ix pred-q8 cb (aref nlsf 0))
      (dotimes (i (nlsf-cb-order cb))
        (let ((v (ec-dec-icdf rd (nlsf-cb-ec-icdf cb) 8 (aref ec-ix i))))
          (cond ((= v 0) (decf v (ec-dec-icdf rd +nlsf-ext-i-cdf+ 8)))
                ((= v 8) (incf v (ec-dec-icdf rd +nlsf-ext-i-cdf+ 8))))
          (setf (aref nlsf (1+ i)) (- v 4)))))
    (setf (channel-nlsf-interp-coef-q2 ch)
          (if (= nb-subfr 4) (ec-dec-icdf rd +nlsf-interpolation-factor-i-cdf+ 8) 4))
    (when (= (channel-signal-type ch) +type-voiced+)
      ;; pitch lags
      (let ((absolute t))
        (when (and (= cond-coding +code-conditionally+)
                   (= (channel-ec-prev-signal-type ch) +type-voiced+))
          (let ((delta (ec-dec-icdf rd +pitch-delta-i-cdf+ 8)))
            (when (> delta 0)
              (setf (channel-lag-index ch) (s16 (+ (channel-ec-prev-lag-index ch) (- delta 9)))
                    absolute nil))))
        (when absolute
          (setf (channel-lag-index ch)
                (s16 (+ (* (ec-dec-icdf rd +pitch-lag-i-cdf+ 8) (ash (channel-fs-khz ch) -1))
                        (ec-dec-icdf rd (channel-pitch-lag-low-bits-icdf ch) 8))))))
      (setf (channel-ec-prev-lag-index ch) (channel-lag-index ch)
            (channel-contour-index ch) (ec-dec-icdf rd (channel-pitch-contour-icdf ch) 8))
      ;; LTP gains
      (setf (channel-per-index ch) (ec-dec-icdf rd +ltp-per-index-i-cdf+ 8))
      (dotimes (k nb-subfr)
        (setf (aref (channel-ltp-index ch) k)
              (ec-dec-icdf rd (aref *ltp-gain-icdfs* (channel-per-index ch)) 8)))
      (setf (channel-ltp-scale-index ch)
            (if (= cond-coding +code-independently+)
                (ec-dec-icdf rd +ltpscale-i-cdf+ 8)
                0)))
    (setf (channel-ec-prev-signal-type ch) (channel-signal-type ch)
          (channel-seed ch) (ec-dec-icdf rd +uniform4-i-cdf+ 8))))

;;; ---- shell_coder.c, code_signs.c, decode_pulses.c

(defun decode-split (pulses i1 i2 rd p table)
  (if (> p 0)
      (let ((c1 (ec-dec-icdf rd table 8 (aref +shell-code-table-offsets+ p))))
        (setf (aref pulses i1) c1
              (aref pulses i2) (- p c1)))
      (setf (aref pulses i1) 0 (aref pulses i2) 0)))

(defun shell-decoder (pulses0 start rd pulses4)
  (let ((p3 (make-array 2)) (p2 (make-array 4)) (p1 (make-array 8))
        (t0 +shell-code-table0+) (t1 +shell-code-table1+)
        (t2 +shell-code-table2+) (t3 +shell-code-table3+))
    (decode-split p3 0 1 rd pulses4 t3)
    (decode-split p2 0 1 rd (aref p3 0) t2)
    (decode-split p1 0 1 rd (aref p2 0) t1)
    (decode-split pulses0 (+ start 0) (+ start 1) rd (aref p1 0) t0)
    (decode-split pulses0 (+ start 2) (+ start 3) rd (aref p1 1) t0)
    (decode-split p1 2 3 rd (aref p2 1) t1)
    (decode-split pulses0 (+ start 4) (+ start 5) rd (aref p1 2) t0)
    (decode-split pulses0 (+ start 6) (+ start 7) rd (aref p1 3) t0)
    (decode-split p2 2 3 rd (aref p3 1) t2)
    (decode-split p1 4 5 rd (aref p2 2) t1)
    (decode-split pulses0 (+ start 8) (+ start 9) rd (aref p1 4) t0)
    (decode-split pulses0 (+ start 10) (+ start 11) rd (aref p1 5) t0)
    (decode-split p1 6 7 rd (aref p2 3) t1)
    (decode-split pulses0 (+ start 12) (+ start 13) rd (aref p1 6) t0)
    (decode-split pulses0 (+ start 14) (+ start 15) rd (aref p1 7) t0)))

(defun decode-signs (rd pulses length signal-type quant-offset-type sum-pulses)
  (let ((icdf (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
        (base (* 7 (+ quant-offset-type (ash signal-type 1)))))
    (dotimes (i (ash (+ length 8) -4))
      (let ((p (aref sum-pulses i)) (q (* i 16)))
        (when (> p 0)
          (setf (aref icdf 0) (aref +sign-i-cdf+ (+ base (min (logand p #x1F) 6))))
          (dotimes (j 16)
            (when (> (aref pulses (+ q j)) 0)
              (setf (aref pulses (+ q j))
                    (* (aref pulses (+ q j)) (1- (ash (ec-dec-icdf rd icdf 8) 1)))))))))))

(defun decode-pulses (rd pulses signal-type quant-offset-type frame-length)
  (let* ((rate-level (ec-dec-icdf rd +rate-levels-i-cdf+ 8 (* 9 (ash signal-type -1))))
         (iter (ceiling frame-length 16))
         (sum-pulses (make-array iter :initial-element 0))
         (n-lshifts (make-array iter :initial-element 0)))
    (dotimes (i iter)
      (setf (aref sum-pulses i) (ec-dec-icdf rd +pulses-per-block-i-cdf+ 8 (* 18 rate-level)))
      (loop while (= (aref sum-pulses i) 17)
            do (incf (aref n-lshifts i))
               (setf (aref sum-pulses i)
                     (ec-dec-icdf rd +pulses-per-block-i-cdf+ 8
                                  (+ (* 18 9) (if (= (aref n-lshifts i) 10) 1 0))))))
    (dotimes (i iter)
      (if (> (aref sum-pulses i) 0)
          (shell-decoder pulses (* i 16) rd (aref sum-pulses i))
          (fill pulses 0 :start (* i 16) :end (* (1+ i) 16))))
    (dotimes (i iter)
      (let ((nls (aref n-lshifts i)))
        (when (> nls 0)
          (dotimes (k 16)
            (let ((abs-q (aref pulses (+ (* i 16) k))))
              (dotimes (j nls)
                (setf abs-q (+ (ash abs-q 1) (ec-dec-icdf rd +lsb-i-cdf+ 8))))
              (setf (aref pulses (+ (* i 16) k)) (s16 abs-q))))
          (setf (aref sum-pulses i) (logior (aref sum-pulses i) (ash nls 5))))))
    (decode-signs rd pulses frame-length signal-type quant-offset-type sum-pulses)))

;;; ---- gain_quant.c, NLSF_decode.c, decode_pitch.c, decode_parameters.c

(defun gains-dequant (ch conditional)
  (let ((ind (channel-gains-indices ch))
        (prev (channel-last-gain-index ch)))
    (dotimes (k (channel-nb-subfr ch))
      (if (and (= k 0) (not conditional))
          (setf prev (max (aref ind k) (- prev 16)))
          (let ((ind-tmp (+ (aref ind k) -4))
                (threshold (+ (- (* 2 36) 64) prev)))
            (if (> ind-tmp threshold)
                (incf prev (- (ash ind-tmp 1) threshold))
                (incf prev ind-tmp))))
      (setf prev (limit prev 0 63))
      (setf (aref (channel-gains-q16 ch) k)
            (log2lin (min (+ (smulwb 1907825 prev) 2090) 3967))))
    (setf (channel-last-gain-index ch) prev)))

(defun nlsf-decode (nlsf-q15 indices cb)
  (let ((order (nlsf-cb-order cb))
        (ec-ix (make-array 16 :initial-element 0))
        (pred-q8 (make-array 16 :initial-element 0))
        (res-q10 (make-array 16 :initial-element 0))
        (cb1 (aref indices 0))
        (step (nlsf-cb-quant-step-size-q16 cb)))
    (nlsf-unpack ec-ix pred-q8 cb cb1)
    ;; the predictive residual dequantizer
    (let ((out-q10 0))
      (loop for i from (1- order) downto 0
            do (let ((pred-q10 (ash (smulbb out-q10 (aref pred-q8 i)) -8)))
                 (setf out-q10 (ash (aref indices (1+ i)) 10))
                 (cond ((> out-q10 0) (setf out-q10 (s16 (- out-q10 102))))
                       ((< out-q10 0) (setf out-q10 (s16 (+ out-q10 102)))))
                 (setf out-q10 (smlawb pred-q10 out-q10 step))
                 (setf (aref res-q10 i) (s16 out-q10)))))
    (let ((cb-nlsf (nlsf-cb-cb1-nlsf-q8 cb))
          (cb-wght (nlsf-cb-cb1-wght-q9 cb))
          (base (* cb1 order)))
      (dotimes (i order)
        (let ((tmp (s32 (+ (div32-16 (ash (aref res-q10 i) 14) (aref cb-wght (+ base i)))
                           (ash (aref cb-nlsf (+ base i)) 7)))))
          (setf (aref nlsf-q15 i) (limit tmp 0 32767)))))
    (nlsf-stabilize nlsf-q15 (nlsf-cb-delta-min-q15 cb) order)))

(defun decode-pitch (lag-index contour-index pitch-lags fs-khz nb-subfr)
  (multiple-value-bind (cb cbk-size)
      (if (= fs-khz 8)
          (if (= nb-subfr 4) (values +cb-lags-stage2+ 11) (values +cb-lags-stage2-10-ms+ 3))
          (if (= nb-subfr 4) (values +cb-lags-stage3+ 34) (values +cb-lags-stage3-10-ms+ 12)))
    (let* ((min-lag (* 2 fs-khz)) (max-lag (* 18 fs-khz)) (lag (+ min-lag lag-index)))
      (dotimes (k nb-subfr)
        (setf (aref pitch-lags k)
              (limit (+ lag (aref cb (+ (* k cbk-size) contour-index))) min-lag max-lag))))))

(defun decode-parameters (ch cond-coding)
  (let ((order (channel-lpc-order ch))
        (nlsf (s16vec 16))
        (nlsf0 (s16vec 16))
        (pred (channel-pred-coef-q12 ch)))
    (gains-dequant ch (= cond-coding +code-conditionally+))
    (nlsf-decode nlsf (channel-nlsf-indices ch) (channel-nlsf-cb ch))
    (nlsf2a (aref pred 1) nlsf order)
    (when (= (channel-first-frame-after-reset ch) 1)
      (setf (channel-nlsf-interp-coef-q2 ch) 4))
    (if (< (channel-nlsf-interp-coef-q2 ch) 4)
        (let ((prev (channel-prev-nlsf-q15 ch)) (c (channel-nlsf-interp-coef-q2 ch)))
          (dotimes (i order)
            (setf (aref nlsf0 i)
                  (s16 (+ (aref prev i) (ash (* c (- (aref nlsf i) (aref prev i))) -2)))))
          (nlsf2a (aref pred 0) nlsf0 order))
        (replace (aref pred 0) (aref pred 1) :end2 order))
    (replace (channel-prev-nlsf-q15 ch) nlsf :end2 order)
    (if (= (channel-signal-type ch) +type-voiced+)
        (let ((cbk (aref *ltp-vq-q7* (channel-per-index ch))))
          (decode-pitch (channel-lag-index ch) (channel-contour-index ch) (channel-pitch-l ch)
                        (channel-fs-khz ch) (channel-nb-subfr ch))
          (dotimes (k (channel-nb-subfr ch))
            (let ((ix (aref (channel-ltp-index ch) k)))
              (dotimes (i +ltp-order+)
                (setf (aref (channel-ltp-coef-q14 ch) (+ (* k +ltp-order+) i))
                      (ash (aref cbk (+ (* ix +ltp-order+) i)) 7)))))
          (setf (channel-ltp-scale-q14 ch)
                (aref +ltpscales-table-q14+ (channel-ltp-scale-index ch))))
        (progn
          (fill (channel-pitch-l ch) 0)
          (fill (channel-ltp-coef-q14 ch) 0)
          (setf (channel-per-index ch) 0
                (channel-ltp-scale-q14 ch) 0)))))

;;; ---- decode_core.c

(defun decode-core (ch xq xq-start pulses)
  "The inverse NSQ: the excitation through the LTP and LPC filters into XQ."
  (let* ((ltp-mem-length (channel-ltp-mem-length ch))
         (frame-length (channel-frame-length ch))
         (subfr-length (channel-subfr-length ch))
         (order (channel-lpc-order ch))
         (out-buf (channel-out-buf ch))
         (exc (channel-exc-q14 ch))
         (s-ltp (s16vec ltp-mem-length))
         (s-ltp-q15 (s32vec (+ ltp-mem-length frame-length)))
         (res-q14 (s32vec subfr-length))
         (s-lpc (s32vec (+ subfr-length 16)))
         (signal-type (channel-signal-type ch))
         (offset-q10 (aref +quantization-offsets-q10+
                           (+ (* 2 (ash signal-type -1)) (channel-quant-offset-type ch))))
         (interp-flag (< (channel-nlsf-interp-coef-q2 ch) 4))
         (rand-seed (channel-seed ch))
         (lag 0))
    ;; the excitation
    (dotimes (i frame-length)
      (setf rand-seed (silk-rand rand-seed))
      (let ((e (ash (aref pulses i) 14)))
        (cond ((> e 0) (decf e 1280))
              ((< e 0) (incf e 1280)))
        (incf e (ash offset-q10 4))
        (when (< rand-seed 0) (setf e (- e)))
        (setf (aref exc i) e))
      (setf rand-seed (s32 (+ rand-seed (aref pulses i)))))
    (replace s-lpc (channel-slpc-q14-buf ch) :end2 16)
    (let ((pexc 0) (pxq xq-start) (s-ltp-buf-idx ltp-mem-length))
      (dotimes (k (channel-nb-subfr ch))
        (let* ((a-q12 (aref (channel-pred-coef-q12 ch) (ash k -1)))
               (b-q14 (channel-ltp-coef-q14 ch))
               (b-off (* k +ltp-order+))
               (gain-q16 (aref (channel-gains-q16 ch) k))
               (gain-q10 (ash gain-q16 -6))
               (inv-gain-q31 (inverse32-varq gain-q16 47))
               (gain-adj-q16 65536)
               (pres res-q14) (pres-off 0))
          (if (/= gain-q16 (channel-prev-gain-q16 ch))
              (progn
                (setf gain-adj-q16 (div32-varq (channel-prev-gain-q16 ch) gain-q16 16))
                (dotimes (i 16)
                  (setf (aref s-lpc i) (smulww gain-adj-q16 (aref s-lpc i)))))
              (setf gain-adj-q16 65536))
          (setf (channel-prev-gain-q16 ch) gain-q16)
          (when (= signal-type +type-voiced+)
            (setf lag (aref (channel-pitch-l ch) k))
            (if (or (= k 0) (and (= k 2) interp-flag))
                ;; re-whitening with the new LPC coefficients
                (let ((start-idx (- ltp-mem-length lag order 2)))
                  (when (= k 2)
                    (replace out-buf xq :start1 ltp-mem-length
                                        :start2 xq-start :end2 (+ xq-start (* 2 subfr-length))))
                  (lpc-analysis-filter s-ltp start-idx out-buf (+ start-idx (* k subfr-length))
                                       a-q12 (- ltp-mem-length start-idx) order)
                  (when (= k 0)
                    (setf inv-gain-q31
                          (s32 (ash (smulwb inv-gain-q31 (channel-ltp-scale-q14 ch)) 2))))
                  (dotimes (i (+ lag 2))
                    (setf (aref s-ltp-q15 (- s-ltp-buf-idx i 1))
                          (smulwb inv-gain-q31 (aref s-ltp (- ltp-mem-length i 1))))))
                (when (/= gain-adj-q16 65536)
                  (dotimes (i (+ lag 2))
                    (setf (aref s-ltp-q15 (- s-ltp-buf-idx i 1))
                          (smulww gain-adj-q16 (aref s-ltp-q15 (- s-ltp-buf-idx i 1))))))))
          ;; long-term prediction
          (if (= signal-type +type-voiced+)
              (let ((p (+ (- s-ltp-buf-idx lag) 2)))
                (dotimes (i subfr-length)
                  (let ((pred 2))
                    (setf pred (smlawb pred (aref s-ltp-q15 p) (aref b-q14 b-off))
                          pred (smlawb pred (aref s-ltp-q15 (- p 1)) (aref b-q14 (+ b-off 1)))
                          pred (smlawb pred (aref s-ltp-q15 (- p 2)) (aref b-q14 (+ b-off 2)))
                          pred (smlawb pred (aref s-ltp-q15 (- p 3)) (aref b-q14 (+ b-off 3)))
                          pred (smlawb pred (aref s-ltp-q15 (- p 4)) (aref b-q14 (+ b-off 4))))
                    (incf p)
                    (let ((r (s32 (+ (aref exc (+ pexc i)) (ash pred 1)))))
                      (setf (aref res-q14 i) r)
                      (setf (aref s-ltp-q15 s-ltp-buf-idx) (s32 (ash r 1)))
                      (incf s-ltp-buf-idx)))))
              (setf pres exc pres-off pexc))
          ;; short-term prediction
          (dotimes (i subfr-length)
            (let ((pred (ash order -1)))
              (dotimes (j order)
                (setf pred (smlawb pred (aref s-lpc (+ 16 i (- j) -1)) (aref a-q12 j))))
              (let ((v (add-sat32 (aref pres (+ pres-off i)) (lshift-sat32 pred 4))))
                (setf (aref s-lpc (+ 16 i)) v)
                (setf (aref xq (+ pxq i))
                      (sat16 (rshift-round (smulww v gain-q10) 8))))))
          (replace s-lpc s-lpc :start2 subfr-length :end2 (+ subfr-length 16))
          (incf pexc subfr-length)
          (incf pxq subfr-length))))
    (replace (channel-slpc-q14-buf ch) s-lpc :end2 16)))

;;; ---- decode_frame.c

(defun decode-frame (decoder ch rd out cond-coding)
  "Decodes a frame of the channel CH into OUT from 2; the number of samples."
  (let ((l (channel-frame-length ch))
        (pulses (silk-decoder-pulses decoder)))
    (setf (channel-ltp-scale-q14 ch) 0)
    (decode-indices ch rd (channel-n-frames-decoded ch) nil cond-coding)
    (decode-pulses rd pulses (channel-signal-type ch) (channel-quant-offset-type ch) l)
    (decode-parameters ch cond-coding)
    (decode-core ch out 2 pulses)
    (let ((mv-len (- (channel-ltp-mem-length ch) l))
          (out-buf (channel-out-buf ch)))
      (replace out-buf out-buf :start2 l :end2 (+ l mv-len))
      (replace out-buf out :start1 mv-len :start2 2 :end2 (+ 2 l)))
    (setf (channel-prev-signal-type ch) (channel-signal-type ch)
          (channel-first-frame-after-reset ch) 0
          (channel-lag-prev ch) (aref (channel-pitch-l ch) (1- (channel-nb-subfr ch))))
    l))

;;; ---- stereo_decode_pred.c, stereo_MS_to_LR.c

(defun stereo-decode-pred (rd pred-q13)
  (let ((n (ec-dec-icdf rd +stereo-pred-joint-i-cdf+ 8))
        (ix (make-array '(2 3) :initial-element 0)))
    (setf (aref ix 0 2) (floor n 5)
          (aref ix 1 2) (- n (* 5 (aref ix 0 2))))
    (dotimes (i 2)
      (setf (aref ix i 0) (ec-dec-icdf rd +uniform3-i-cdf+ 8)
            (aref ix i 1) (ec-dec-icdf rd +uniform5-i-cdf+ 8)))
    (dotimes (i 2)
      (incf (aref ix i 0) (* 3 (aref ix i 2)))
      (let* ((low (aref +stereo-pred-quant-q13+ (aref ix i 0)))
             (step (smulwb (- (aref +stereo-pred-quant-q13+ (1+ (aref ix i 0))) low) 6554)))
        (setf (aref pred-q13 i) (smlabb low step (1+ (* 2 (aref ix i 1)))))))
    (decf (aref pred-q13 0) (aref pred-q13 1))))

(defun stereo-ms-to-lr (decoder x1 x2 pred-q13 fs-khz frame-length)
  (let ((s-mid (silk-decoder-s-mid decoder))
        (s-side (silk-decoder-s-side decoder))
        (prev (silk-decoder-pred-prev-q13 decoder)))
    (replace x1 s-mid :end1 2)
    (replace x2 s-side :end1 2)
    (replace s-mid x1 :start2 frame-length :end2 (+ frame-length 2))
    (replace s-side x2 :start2 frame-length :end2 (+ frame-length 2))
    (let* ((pred0 (aref prev 0)) (pred1 (aref prev 1))
           (interp (* 8 fs-khz))
           (denom-q16 (div32-16 65536 interp))
           (delta0 (rshift-round (smulbb (- (aref pred-q13 0) (aref prev 0)) denom-q16) 16))
           (delta1 (rshift-round (smulbb (- (aref pred-q13 1) (aref prev 1)) denom-q16) 16)))
      (flet ((side (n p0 p1)
               (let* ((sum (s32 (ash (+ (aref x1 n) (aref x1 (+ n 2)) (ash (aref x1 (1+ n)) 1)) 9)))
                      (sum (smlawb (ash (aref x2 (1+ n)) 8) sum p0))
                      (sum (smlawb sum (ash (aref x1 (1+ n)) 11) p1)))
                 (setf (aref x2 (1+ n)) (sat16 (rshift-round sum 8))))))
        (dotimes (n interp)
          (incf pred0 delta0)
          (incf pred1 delta1)
          (side n pred0 pred1))
        (loop for n from interp below frame-length
              do (side n (aref pred-q13 0) (aref pred-q13 1))))
      (setf (aref prev 0) (aref pred-q13 0)
            (aref prev 1) (aref pred-q13 1)))
    (dotimes (n frame-length)
      (let ((a (aref x1 (1+ n))) (b (aref x2 (1+ n))))
        (setf (aref x1 (1+ n)) (sat16 (+ a b))
              (aref x2 (1+ n)) (sat16 (- a b)))))))

;;; ---- dec_API.c

(defun decode-lbrr-flags (decoder rd internal-channels)
  "Reads the VAD and LBRR flags of a packet and skips its LBRR frames."
  (let ((channels (silk-decoder-channels decoder))
        (ms-pred (make-array 2 :initial-element 0))
        (pulses (s16vec +max-frame-length+)))
    (dotimes (n internal-channels)
      (let ((ch (aref channels n)))
        (dotimes (i (channel-n-frames-per-packet ch))
          (setf (aref (channel-vad-flags ch) i) (if (ec-dec-bit-logp rd 1) 1 0)))
        (setf (channel-lbrr-flag ch) (if (ec-dec-bit-logp rd 1) 1 0))))
    (dotimes (n internal-channels)
      (let ((ch (aref channels n)))
        (fill (channel-lbrr-flags ch) 0)
        (when (= (channel-lbrr-flag ch) 1)
          (if (= (channel-n-frames-per-packet ch) 1)
              (setf (aref (channel-lbrr-flags ch) 0) 1)
              (let ((symbol (1+ (ec-dec-icdf rd (if (= (channel-n-frames-per-packet ch) 2)
                                                    +lbrr-flags-2-i-cdf+
                                                    +lbrr-flags-3-i-cdf+)
                                             8))))
                (dotimes (i (channel-n-frames-per-packet ch))
                  (setf (aref (channel-lbrr-flags ch) i) (logand (ash symbol (- i)) 1))))))))
    (dotimes (i (channel-n-frames-per-packet (aref channels 0)))
      (dotimes (n internal-channels)
        (let ((ch (aref channels n)))
          (when (= (aref (channel-lbrr-flags ch) i) 1)
            (when (and (= internal-channels 2) (= n 0))
              (stereo-decode-pred rd ms-pred)
              (when (= (aref (channel-lbrr-flags (aref channels 1)) i) 0)
                (ec-dec-icdf rd +stereo-only-code-mid-i-cdf+ 8)))
            (decode-indices ch rd i t
                            (if (and (> i 0) (= (aref (channel-lbrr-flags ch) (1- i)) 1))
                                +code-conditionally+
                                +code-independently+))
            (decode-pulses rd pulses (channel-signal-type ch) (channel-quant-offset-type ch)
                           (channel-frame-length ch))))))))

(defun silk-decode (decoder rd &key (api-channels 1) (internal-channels 1) (internal-rate 16000)
                                    (payload-ms 20) new-packet-p out (out-start 0))
  "Decodes one SILK frame of the packet that RD reads (silk_Decode with
lostFlag 0) into OUT from OUT-START, interleaved by API-CHANNELS at 48 kHz;
the number of samples per channel."
  (let* ((channels (silk-decoder-channels decoder))
         (ch0 (aref channels 0))
         (ms-pred (make-array 2 :initial-element 0))
         (decode-only-middle 0)
         (stereo-to-mono nil))
    (when new-packet-p
      (dotimes (n internal-channels)
        (setf (channel-n-frames-decoded (aref channels n)) 0)))
    (when (> internal-channels (silk-decoder-n-channels-internal decoder))
      (setf (aref channels 1) (make-channel)))
    (setf stereo-to-mono (and (= internal-channels 1)
                              (= (silk-decoder-n-channels-internal decoder) 2)
                              (= internal-rate (* 1000 (channel-fs-khz ch0)))))
    (when (= (channel-n-frames-decoded ch0) 0)
      (dotimes (n internal-channels)
        (let ((ch (aref channels n)))
          (multiple-value-bind (frames subfr)
              (ecase payload-ms (10 (values 1 2)) (20 (values 1 4)) (40 (values 2 4)) (60 (values 3 4)))
            (setf (channel-n-frames-per-packet ch) frames
                  (channel-nb-subfr ch) subfr))
          (decoder-set-fs ch (1+ (ash internal-rate -10)) 48000))))
    (when (and (= api-channels 2) (= internal-channels 2)
               (or (= (silk-decoder-n-channels-api decoder) 1)
                   (= (silk-decoder-n-channels-internal decoder) 1)))
      (fill (silk-decoder-pred-prev-q13 decoder) 0)
      (fill (silk-decoder-s-side decoder) 0)
      (copy-resampler-state (channel-resampler (aref channels 1)) (channel-resampler ch0)))
    (setf (silk-decoder-n-channels-api decoder) api-channels
          (silk-decoder-n-channels-internal decoder) internal-channels)
    (when (= (channel-n-frames-decoded ch0) 0)
      (decode-lbrr-flags decoder rd internal-channels))
    ;; the mid/side predictors
    (when (= internal-channels 2)
      (stereo-decode-pred rd ms-pred)
      (setf decode-only-middle
            (if (= (aref (channel-vad-flags (aref channels 1)) (channel-n-frames-decoded ch0)) 0)
                (ec-dec-icdf rd +stereo-only-code-mid-i-cdf+ 8)
                0)))
    (when (and (= internal-channels 2) (= decode-only-middle 0)
               (= (silk-decoder-prev-decode-only-middle decoder) 1))
      (let ((ch1 (aref channels 1)))
        (fill (channel-out-buf ch1) 0)
        (fill (channel-slpc-q14-buf ch1) 0)
        (setf (channel-lag-prev ch1) 100
              (channel-last-gain-index ch1) 10
              (channel-prev-signal-type ch1) +type-no-voice-activity+
              (channel-first-frame-after-reset ch1) 1)))
    (let ((out1 (silk-decoder-out1 decoder))
          (has-side (= decode-only-middle 0))
          (n-out-dec 0))
      (dotimes (n internal-channels)
        (let ((ch (aref channels n)))
          (if (or (= n 0) has-side)
              (let* ((frame-index (- (channel-n-frames-decoded ch0) n))
                     (cond-coding
                       (cond ((<= frame-index 0) +code-independently+)
                             ((and (> n 0) (= (silk-decoder-prev-decode-only-middle decoder) 1))
                              +code-independently-no-ltp-scaling+)
                             (t +code-conditionally+))))
                (setf n-out-dec (decode-frame decoder ch rd (aref out1 n) cond-coding)))
              (fill (aref out1 n) 0 :start 2 :end (+ 2 n-out-dec)))
          (incf (channel-n-frames-decoded ch))))
      (if (and (= api-channels 2) (= internal-channels 2))
          (stereo-ms-to-lr decoder (aref out1 0) (aref out1 1) ms-pred (channel-fs-khz ch0) n-out-dec)
          (let ((s-mid (silk-decoder-s-mid decoder)) (o (aref out1 0)))
            (replace o s-mid :end1 2)
            (replace s-mid o :start2 n-out-dec :end2 (+ n-out-dec 2))))
      (let ((n-out (floor (* n-out-dec 48000) (* (channel-fs-khz ch0) 1000)))
            (resampled (silk-decoder-resampled decoder)))
        (dotimes (n (min api-channels internal-channels))
          (if (= api-channels 2)
              (progn
                (resample (channel-resampler (aref channels n)) resampled 0 (aref out1 n) 1 n-out-dec)
                (dotimes (i n-out)
                  (setf (aref out (+ out-start n (* 2 i))) (aref resampled i))))
              (resample (channel-resampler (aref channels n)) out out-start (aref out1 n) 1 n-out-dec)))
        (when (and (= api-channels 2) (= internal-channels 1))
          (if stereo-to-mono
              (progn
                (resample (channel-resampler (aref channels 1)) resampled 0 (aref out1 0) 1 n-out-dec)
                (dotimes (i n-out)
                  (setf (aref out (+ out-start 1 (* 2 i))) (aref resampled i))))
              (dotimes (i n-out)
                (setf (aref out (+ out-start 1 (* 2 i))) (aref out (+ out-start (* 2 i)))))))
        (setf (silk-decoder-prev-decode-only-middle decoder) decode-only-middle)
        n-out))))
