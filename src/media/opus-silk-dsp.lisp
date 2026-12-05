;;;; The fixed-point arithmetic and signal processing of the SILK decoder of
;;;; Opus (RFC 6716, section 4.2), ported from the fixed-point silk/ code of
;;;; libopus 1.5.2 so that the output matches it to the bit: the macros of
;;;; SigProc_FIX.h, macros.h and Inlines.h, the conversion of NLSFs to LPC
;;;; coefficients (NLSF2A.c, NLSF_stabilize.c, LPC_fit.c,
;;;; LPC_inv_pred_gain.c, bwexpander*.c), log2lin.c, the LPC analysis filter
;;;; and the resampler from 8, 12 or 16 kHz to 48 kHz (resampler.c,
;;;; resampler_private_IIR_FIR.c, resampler_private_up2_HQ.c).
;;;;
;;;; C's 32-bit integers are Lisp integers here: where C wraps around (the
;;;; casts of 64-bit products to opus_int32, the _ovflw macros), S32 wraps.
;;;; 32-bit values are never declared fixnum, as clysm's fixnums have 31 bits.

(defpackage :clairn/media/opus-silk-dsp
  (:use :cl)
  (:import-from :clairn/media/opus-silk-data
                #:+lsfcos-tab-fix-q12+ #:+resampler-frac-fir-12+)
  (:export #:s32 #:s16 #:sat16 #:limit #:smulwb #:smlawb #:smulww #:smulbb #:smlabb
           #:rshift-round #:add-sat32 #:lshift-sat32 #:clz32 #:div32-16
           #:inverse32-varq #:div32-varq #:silk-rand #:log2lin
           #:s16vec #:s32vec
           #:nlsf-stabilize #:nlsf2a #:bwexpander #:lpc-analysis-filter
           #:resampler #:make-resampler #:copy-resampler-state #:resampler-init
           #:resample))
(in-package :clairn/media/opus-silk-dsp)

;;; ---- the macros of SigProc_FIX.h and macros.h

(declaim (inline s32 s16 sat16 limit smulwb smlawb smulww smlaww smulbb smlabb smmul
                 rshift-round add-sat32 sub-sat32 lshift-sat32 clz32 div32-16 silk-rand))

(defun s32 (x)
  "X wrapped to a signed 32-bit integer, as C's casts do."
  ;; (written so that SBCL's modular arithmetic does not take it apart,
  ;; which crashed its compiler)
  (let ((y (logand x #xFFFFFFFF)))
    (if (logbitp 31 y) (- y #x100000000) y)))

(defun s16 (x)
  "X cast to opus_int16."
  (let ((y (logand x #xFFFF)))
    (if (logbitp 15 y) (- y #x10000) y)))

(defun sat16 (x)
  (max -32768 (min 32767 x)))

(defun limit (a limit1 limit2)
  "silk_LIMIT: A clamped to the two limits, in either order."
  (if (> limit1 limit2)
      (cond ((> a limit1) limit1) ((< a limit2) limit2) (t a))
      (cond ((> a limit2) limit2) ((< a limit1) limit1) (t a))))

(defun smulwb (a b)
  "(A * (int16)B) >> 16."
  (s32 (ash (* a (s16 b)) -16)))

(defun smlawb (a b c)
  "A + ((B * (int16)C) >> 16), wrapping."
  (s32 (+ a (ash (* b (s16 c)) -16))))

(defun smulww (a b)
  "(A * B) >> 16, wrapping."
  (s32 (ash (* a b) -16)))

(defun smlaww (a b c)
  (s32 (+ a (ash (* b c) -16))))

(defun smulbb (a b)
  (* (s16 a) (s16 b)))

(defun smlabb (a b c)
  (s32 (+ a (* (s16 b) (s16 c)))))

(defun smmul (a b)
  "(A * B) >> 32."
  (ash (* a b) -32))

(defun rshift-round (a shift)
  (if (= shift 1)
      (+ (ash a -1) (logand a 1))
      (ash (1+ (ash a (- 1 shift))) -1)))

(defun add-sat32 (a b)
  (max #x-80000000 (min #x7FFFFFFF (+ a b))))

(defun sub-sat32 (a b)
  (max #x-80000000 (min #x7FFFFFFF (- a b))))

(defun lshift-sat32 (a shift)
  (s32 (ash (limit a (ash #x-80000000 (- shift)) (ash #x7FFFFFFF (- shift))) shift)))

(defun clz32 (x)
  "The leading zeros of the 32-bit X."
  (if (zerop x) 32 (- 32 (integer-length (logand x #xFFFFFFFF)))))

(defun div32-16 (a b)
  "C's division of integers, rounding towards zero."
  (values (truncate a b)))

(defun silk-rand (seed)
  (s32 (+ 907633515 (* seed 196314165))))

(defun s16vec (n)
  (make-array n :element-type '(signed-byte 16) :initial-element 0))

(defun s32vec (n)
  (make-array n :element-type '(signed-byte 32) :initial-element 0))

;;; ---- Inlines.h

(defun div32-varq (a32 b32 qres)
  "An approximation of (A32 << QRES) / B32."
  (let* ((a-headrm (1- (clz32 (abs a32))))
         (a32-nrm (s32 (ash a32 a-headrm)))
         (b-headrm (1- (clz32 (abs b32))))
         (b32-nrm (s32 (ash b32 b-headrm)))
         (b32-inv (div32-16 (ash #x7FFFFFFF -2) (ash b32-nrm -16)))
         (result (smulwb a32-nrm b32-inv)))
    (setf a32-nrm (s32 (- a32-nrm (ash (smmul b32-nrm result) 3))))
    (setf result (smlawb result a32-nrm b32-inv))
    (let ((lshift (- (+ 29 a-headrm) b-headrm qres)))
      (cond ((< lshift 0) (lshift-sat32 result (- lshift)))
            ((< lshift 32) (ash result (- lshift)))
            (t 0)))))

(defun inverse32-varq (b32 qres)
  "An approximation of (1 << QRES) / B32."
  (let* ((b-headrm (1- (clz32 (abs b32))))
         (b32-nrm (s32 (ash b32 b-headrm)))
         (b32-inv (div32-16 (ash #x7FFFFFFF -2) (ash b32-nrm -16)))
         (result (s32 (ash b32-inv 16)))
         (err-q32 (s32 (ash (- (ash 1 29) (smulwb b32-nrm b32-inv)) 3))))
    (setf result (smlaww result err-q32 b32-inv))
    (let ((lshift (- 61 b-headrm qres)))
      (cond ((<= lshift 0) (lshift-sat32 result (- lshift)))
            ((< lshift 32) (ash result (- lshift)))
            (t 0)))))

(defun log2lin (in-log-q7)
  "An approximation of 2^(IN-LOG-Q7/128)."
  (cond ((< in-log-q7 0) 0)
        ((>= in-log-q7 3967) #x7FFFFFFF)
        (t
         (let* ((out (ash 1 (ash in-log-q7 -7)))
                (frac-q7 (logand in-log-q7 #x7F))
                (poly (smlawb frac-q7 (smulbb frac-q7 (- 128 frac-q7)) -174)))
           (if (< in-log-q7 2048)
               (s32 (+ out (ash (* out poly) -7)))
               (s32 (+ out (* (ash out -7) poly))))))))

;;; ---- NLSF_stabilize.c

(defun nlsf-stabilize (nlsf delta-min l)
  "Moves the L NLSFs of NLSF apart by at least DELTA-MIN (L + 1 entries)."
  (let ((ii 0))
    (dotimes (loops 20
                    ;; the fall back: sort, then push the values apart
                    (progn
                      (loop for i from 1 below l
                            do (let ((value (aref nlsf i)) (j (1- i)))
                                 (loop while (and (>= j 0) (< value (aref nlsf j)))
                                       do (setf (aref nlsf (1+ j)) (aref nlsf j))
                                          (decf j))
                                 (setf (aref nlsf (1+ j)) value)))
                      (setf (aref nlsf 0) (max (aref nlsf 0) (aref delta-min 0)))
                      (loop for i from 1 below l
                            do (setf (aref nlsf i)
                                     (max (aref nlsf i)
                                          (s16 (sat16 (+ (aref nlsf (1- i)) (aref delta-min i)))))))
                      (setf (aref nlsf (1- l))
                            (min (aref nlsf (1- l)) (- 32768 (aref delta-min l))))
                      (loop for i from (- l 2) downto 0
                            do (setf (aref nlsf i)
                                     (min (aref nlsf i)
                                          (- (aref nlsf (1+ i)) (aref delta-min (1+ i))))))))
      (let ((min-diff (- (aref nlsf 0) (aref delta-min 0))))
        (setf ii 0)
        (loop for i from 1 to (1- l)
              do (let ((diff (- (aref nlsf i) (+ (aref nlsf (1- i)) (aref delta-min i)))))
                   (when (< diff min-diff) (setf min-diff diff ii i))))
        (let ((diff (- 32768 (+ (aref nlsf (1- l)) (aref delta-min l)))))
          (when (< diff min-diff) (setf min-diff diff ii l)))
        (when (>= min-diff 0)
          (return-from nlsf-stabilize nlsf))
        (cond ((= ii 0) (setf (aref nlsf 0) (aref delta-min 0)))
              ((= ii l) (setf (aref nlsf (1- l)) (- 32768 (aref delta-min l))))
              (t
               (let ((min-center 0) (max-center 32768))
                 (dotimes (k ii) (incf min-center (aref delta-min k)))
                 (incf min-center (ash (aref delta-min ii) -1))
                 (loop for k from l above ii do (decf max-center (aref delta-min k)))
                 (decf max-center (ash (aref delta-min ii) -1))
                 (let ((center (s16 (limit (rshift-round (+ (aref nlsf (1- ii)) (aref nlsf ii)) 1)
                                           min-center max-center))))
                   (setf (aref nlsf (1- ii)) (s16 (- center (ash (aref delta-min ii) -1)))
                         (aref nlsf ii) (s16 (+ (aref nlsf (1- ii)) (aref delta-min ii))))))))))
    nlsf))

;;; ---- bwexpander.c, bwexpander_32.c

(defun bwexpander (ar d chirp-q16)
  "Chirps the int16 AR filter AR of D coefficients."
  (let ((chirp-minus-one (- chirp-q16 65536)))
    (dotimes (i (1- d))
      (setf (aref ar i) (s16 (rshift-round (* chirp-q16 (aref ar i)) 16)))
      (incf chirp-q16 (rshift-round (* chirp-q16 chirp-minus-one) 16)))
    (setf (aref ar (1- d)) (s16 (rshift-round (* chirp-q16 (aref ar (1- d))) 16)))
    ar))

(defun bwexpander-32 (ar d chirp-q16)
  (let ((chirp-minus-one (- chirp-q16 65536)))
    (dotimes (i (1- d))
      (setf (aref ar i) (smulww chirp-q16 (aref ar i)))
      (incf chirp-q16 (rshift-round (s32 (* chirp-q16 chirp-minus-one)) 16)))
    (setf (aref ar (1- d)) (smulww chirp-q16 (aref ar (1- d))))
    ar))

;;; ---- LPC_fit.c

(defun lpc-fit (a-qout a-qin qout qin d)
  (let ((idx 0) (i 0) (shift (- qin qout)))
    (loop while (< i 10)
          do (let ((maxabs 0))
               (dotimes (k d)
                 (let ((absval (abs (aref a-qin k))))
                   (when (> absval maxabs) (setf maxabs absval idx k))))
               (setf maxabs (rshift-round maxabs shift))
               (if (> maxabs 32767)
                   (progn
                     (setf maxabs (min maxabs 163838))
                     (bwexpander-32 a-qin d
                                    (- 65470 (div32-16 (s32 (ash (- maxabs 32767) 14))
                                                       (ash (s32 (* maxabs (1+ idx))) -2))))
                     (incf i))
                   (return))))
    (if (= i 10)
        (dotimes (k d)
          (setf (aref a-qout k) (sat16 (rshift-round (aref a-qin k) shift))
                (aref a-qin k) (s32 (ash (aref a-qout k) shift))))
        (dotimes (k d)
          (setf (aref a-qout k) (s16 (rshift-round (aref a-qin k) shift)))))))

;;; ---- LPC_inv_pred_gain.c

(defconstant +a-limit+ 16773022)        ; 0.99975 in Q24
(defconstant +min-inv-gain-q30+ 107374) ; 1 / MAX_PREDICTION_POWER_GAIN in Q30

(defun lpc-inverse-pred-gain-qa (a order)
  (let ((inv-gain (ash 1 30)) (k (1- order)))
    (flet ((mul32-frac-q31 (x y) (s32 (rshift-round (* x y) 31))))
      (loop while (> k 0)
            do (when (or (> (aref a k) +a-limit+) (< (aref a k) (- +a-limit+)))
                 (return-from lpc-inverse-pred-gain-qa 0))
               (let* ((rc-q31 (- (s32 (ash (aref a k) 7))))
                      (rc-mult1 (- (ash 1 30) (smmul rc-q31 rc-q31))))
                 (setf inv-gain (s32 (ash (smmul inv-gain rc-mult1) 2)))
                 (when (< inv-gain +min-inv-gain-q30+)
                   (return-from lpc-inverse-pred-gain-qa 0))
                 (let* ((mult2q (- 32 (clz32 (abs rc-mult1))))
                        (rc-mult2 (inverse32-varq rc-mult1 (+ mult2q 30))))
                   (dotimes (n (ash (1+ k) -1))
                     (let* ((tmp1 (aref a n))
                            (tmp2 (aref a (- k n 1)))
                            (v1 (rshift-round (* (sub-sat32 tmp1 (mul32-frac-q31 tmp2 rc-q31)) rc-mult2)
                                              mult2q)))
                       (when (or (> v1 #x7FFFFFFF) (< v1 #x-80000000))
                         (return-from lpc-inverse-pred-gain-qa 0))
                       (setf (aref a n) v1)
                       (let ((v2 (rshift-round (* (sub-sat32 tmp2 (mul32-frac-q31 tmp1 rc-q31)) rc-mult2)
                                               mult2q)))
                         (when (or (> v2 #x7FFFFFFF) (< v2 #x-80000000))
                           (return-from lpc-inverse-pred-gain-qa 0))
                         (setf (aref a (- k n 1)) v2))))))
               (decf k)))
    (when (or (> (aref a 0) +a-limit+) (< (aref a 0) (- +a-limit+)))
      (return-from lpc-inverse-pred-gain-qa 0))
    (let* ((rc-q31 (- (s32 (ash (aref a 0) 7))))
           (rc-mult1 (- (ash 1 30) (smmul rc-q31 rc-q31))))
      (setf inv-gain (s32 (ash (smmul inv-gain rc-mult1) 2)))
      (if (< inv-gain +min-inv-gain-q30+) 0 inv-gain))))

(defun lpc-inverse-pred-gain (a-q12 order)
  "The inverse prediction gain of the Q12 coefficients A-Q12, 0 if unstable."
  (let ((a (s32vec order)) (dc-resp 0))
    (dotimes (k order)
      (incf dc-resp (aref a-q12 k))
      (setf (aref a k) (ash (aref a-q12 k) 12)))
    (if (>= dc-resp 4096) 0 (lpc-inverse-pred-gain-qa a order))))

;;; ---- NLSF2A.c

(defparameter *ordering16* #(0 15 8 7 4 11 12 3 2 13 10 5 6 9 14 1))
(defparameter *ordering10* #(0 9 6 3 4 5 8 1 2 7))

(defun nlsf2a-find-poly (out c-lsf start dd)
  "The polynomial of the interleaved 2cos(LSF) of C-LSF from START (Q16)."
  (setf (aref out 0) (ash 1 16)
        (aref out 1) (- (aref c-lsf start)))
  (loop for k from 1 below dd
        do (let ((ftmp (aref c-lsf (+ start (* 2 k)))))
             (setf (aref out (1+ k))
                   (s32 (- (ash (aref out (1- k)) 1) (rshift-round (* ftmp (aref out k)) 16))))
             (loop for n from k above 1
                   do (setf (aref out n)
                            (s32 (+ (aref out n)
                                    (- (aref out (- n 2)) (rshift-round (* ftmp (aref out (1- n))) 16))))))
             (setf (aref out 1) (s32 (- (aref out 1) ftmp))))))

(defun nlsf2a (a-q12 nlsf d)
  "The Q12 LPC coefficients (D of them, into A-Q12) of the Q15 NLSFs NLSF."
  (let ((ordering (if (= d 16) *ordering16* *ordering10*))
        (cos-lsf (s32vec 16)) (p (s32vec 9)) (q (s32vec 9)) (a32 (s32vec 16))
        (dd (ash d -1)))
    (dotimes (k d)
      (let* ((f-int (ash (aref nlsf k) -8))
             (f-frac (- (aref nlsf k) (ash f-int 8)))
             (cos-val (aref +lsfcos-tab-fix-q12+ f-int))
             (delta (- (aref +lsfcos-tab-fix-q12+ (1+ f-int)) cos-val)))
        (setf (aref cos-lsf (aref ordering k))
              (rshift-round (+ (ash cos-val 8) (* delta f-frac)) 4))))
    (nlsf2a-find-poly p cos-lsf 0 dd)
    (nlsf2a-find-poly q cos-lsf 1 dd)
    (dotimes (k dd)
      (let ((ptmp (s32 (+ (aref p (1+ k)) (aref p k))))
            (qtmp (s32 (- (aref q (1+ k)) (aref q k)))))
        (setf (aref a32 k) (s32 (- (- qtmp) ptmp))
              (aref a32 (- d k 1)) (s32 (- qtmp ptmp)))))
    (lpc-fit a-q12 a32 12 17 d)
    (loop for i from 0
          while (and (zerop (lpc-inverse-pred-gain a-q12 d)) (< i 16))
          do (bwexpander-32 a32 d (- 65536 (ash 2 i)))
             (dotimes (k d)
               (setf (aref a-q12 k) (s16 (rshift-round (aref a32 k) 5)))))
    a-q12))

;;; ---- LPC_analysis_filter.c

(defun lpc-analysis-filter (out out-start in in-start b len d)
  "Filters LEN samples of IN from IN-START by the MA coefficients B (Q12,
D of them) into OUT from OUT-START; the first D outputs are zero."
  (loop for ix from d below len
        do (let* ((p (+ in-start ix -1))
                  (acc (smulbb (aref in p) (aref b 0))))
             (loop for j from 1 below d
                   do (setf acc (s32 (+ acc (* (aref in (- p j)) (aref b j))))))
             (setf acc (s32 (- (ash (aref in (1+ p)) 12) acc)))
             (setf (aref out (+ out-start ix)) (sat16 (rshift-round acc 12)))))
  (dotimes (j d)
    (setf (aref out (+ out-start j)) 0)))

;;; ---- the resampler (resampler.c, IIR_FIR and up2_HQ): 8, 12, 16 -> 48 kHz

(defstruct (resampler (:constructor make-resampler ()))
  (siir (s32vec 6) :type (simple-array (signed-byte 32) (*)))
  (sfir (s16vec 8) :type (simple-array (signed-byte 16) (*)))
  (delay-buf (s16vec 48) :type (simple-array (signed-byte 16) (*)))
  (batch-size 0 :type fixnum)
  (inv-ratio-q16 0 :type integer)
  (fs-in-khz 0 :type fixnum)
  (fs-out-khz 0 :type fixnum)
  (input-delay 0 :type fixnum)
  (buf (s16vec (+ (* 2 160) 8)) :type (simple-array (signed-byte 16) (*))))

(defun copy-resampler-state (to from)
  "Copies the state of the resampler FROM into TO."
  (replace (resampler-siir to) (resampler-siir from))
  (replace (resampler-sfir to) (resampler-sfir from))
  (replace (resampler-delay-buf to) (resampler-delay-buf from))
  (setf (resampler-batch-size to) (resampler-batch-size from)
        (resampler-inv-ratio-q16 to) (resampler-inv-ratio-q16 from)
        (resampler-fs-in-khz to) (resampler-fs-in-khz from)
        (resampler-fs-out-khz to) (resampler-fs-out-khz from)
        (resampler-input-delay to) (resampler-input-delay from))
  to)

(defun resampler-init (s fs-in fs-out)
  "silk_resampler_init for the decoder, for FS-IN of 8000, 12000 or 16000
and FS-OUT of 48000."
  (fill (resampler-siir s) 0)
  (fill (resampler-sfir s) 0)
  (fill (resampler-delay-buf s) 0)
  (setf (resampler-input-delay s) (ecase fs-in (8000 0) (12000 4) (16000 7))
        (resampler-fs-in-khz s) (floor fs-in 1000)
        (resampler-fs-out-khz s) (floor fs-out 1000)
        (resampler-batch-size s) (* 10 (floor fs-in 1000)))
  ;; IIR_FIR: 2x upsampling, then FIR interpolation
  (let ((inv (ash (floor (ash fs-in 15) fs-out) 2)))
    (loop while (< (smulww inv fs-out) (ash fs-in 1)) do (incf inv))
    (setf (resampler-inv-ratio-q16 s) inv))
  s)

(defconstant +up2-hq-0-0+ 1746)
(defconstant +up2-hq-0-1+ 14986)
(defconstant +up2-hq-0-2+ (- 39083 65536))
(defconstant +up2-hq-1-0+ 6854)
(defconstant +up2-hq-1-1+ 25769)
(defconstant +up2-hq-1-2+ (- 55542 65536))

(defun up2-hq (s out out-start in in-start len)
  "Upsamples LEN samples by 2 with the allpass filters of state S (6)."
  (dotimes (k len)
    (let ((in32 (ash (aref in (+ in-start k)) 10)) y x out1 out2)
      ;; even output sample
      (setf y (s32 (- in32 (aref s 0))) x (smulwb y +up2-hq-0-0+)
            out1 (s32 (+ (aref s 0) x)) (aref s 0) (s32 (+ in32 x)))
      (setf y (s32 (- out1 (aref s 1))) x (smulwb y +up2-hq-0-1+)
            out2 (s32 (+ (aref s 1) x)) (aref s 1) (s32 (+ out1 x)))
      (setf y (s32 (- out2 (aref s 2))) x (smlawb y y +up2-hq-0-2+)
            out1 (s32 (+ (aref s 2) x)) (aref s 2) (s32 (+ out2 x)))
      (setf (aref out (+ out-start (* 2 k))) (sat16 (rshift-round out1 10)))
      ;; odd output sample
      (setf y (s32 (- in32 (aref s 3))) x (smulwb y +up2-hq-1-0+)
            out1 (s32 (+ (aref s 3) x)) (aref s 3) (s32 (+ in32 x)))
      (setf y (s32 (- out1 (aref s 4))) x (smulwb y +up2-hq-1-1+)
            out2 (s32 (+ (aref s 4) x)) (aref s 4) (s32 (+ out1 x)))
      (setf y (s32 (- out2 (aref s 5))) x (smlawb y y +up2-hq-1-2+)
            out1 (s32 (+ (aref s 5) x)) (aref s 5) (s32 (+ out2 x)))
      (setf (aref out (+ out-start (* 2 k) 1)) (sat16 (rshift-round out1 10))))))

(defun iir-fir-interpol (out out-pos buf max-index-q16 index-increment-q16)
  (let ((fir +resampler-frac-fir-12+))
    (loop for index-q16 from 0 below max-index-q16 by index-increment-q16
          do (let* ((ti (smulwb (logand index-q16 #xFFFF) 12))
                    (tj (- 11 ti))
                    (p (ash index-q16 -16))
                    (res (+ (* (aref buf p) (aref fir (* ti 4)))
                            (* (aref buf (+ p 1)) (aref fir (+ (* ti 4) 1)))
                            (* (aref buf (+ p 2)) (aref fir (+ (* ti 4) 2)))
                            (* (aref buf (+ p 3)) (aref fir (+ (* ti 4) 3)))
                            (* (aref buf (+ p 4)) (aref fir (+ (* tj 4) 3)))
                            (* (aref buf (+ p 5)) (aref fir (+ (* tj 4) 2)))
                            (* (aref buf (+ p 6)) (aref fir (+ (* tj 4) 1)))
                            (* (aref buf (+ p 7)) (aref fir (* tj 4))))))
               (setf (aref out out-pos) (sat16 (rshift-round (s32 res) 15)))
               (incf out-pos)))
    out-pos))

(defun iir-fir (s out out-pos in in-pos in-len)
  "silk_resampler_private_IIR_FIR; returns the next position of OUT."
  (let ((buf (resampler-buf s)) (n 0))
    (replace buf (resampler-sfir s))
    (loop
      (setf n (min in-len (resampler-batch-size s)))
      (up2-hq (resampler-siir s) buf 8 in in-pos n)
      (setf out-pos (iir-fir-interpol out out-pos buf (ash n 17) (resampler-inv-ratio-q16 s)))
      (incf in-pos n)
      (decf in-len n)
      (if (> in-len 0)
          (replace buf buf :start2 (* n 2) :end2 (+ (* n 2) 8))
          (return)))
    (replace (resampler-sfir s) buf :start2 (* n 2) :end2 (+ (* n 2) 8))
    out-pos))

(defun resample (s out out-start in in-start in-len)
  "silk_resampler: IN-LEN samples of IN from IN-START to OUT from OUT-START."
  (let* ((fs-in (resampler-fs-in-khz s))
         (delay (resampler-input-delay s))
         (n (- fs-in delay))
         (delay-buf (resampler-delay-buf s)))
    (replace delay-buf in :start1 delay :start2 in-start :end2 (+ in-start n))
    (iir-fir s out out-start delay-buf 0 fs-in)
    (iir-fir s out (+ out-start (resampler-fs-out-khz s)) in (+ in-start n) (- in-len fs-in))
    (replace delay-buf in :start2 (+ in-start (- in-len delay)) :end2 (+ in-start in-len))))
