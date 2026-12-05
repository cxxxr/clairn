;;;; H.264 / AVC video (ITU-T H.264): a decoder of the progressive frames of
;;;; the Constrained Baseline, Main and High profiles in 8-bit 4:2:0, with
;;;; CAVLC and CABAC, I, P and B slices, the 8x8 transform, the scaling
;;;; matrices, weighted prediction, the deblocking filter, the three kinds
;;;; of picture order count, the marking of reference pictures and the
;;;; output in picture order.  Field pictures and MBAFF frames (interlaced
;;;; video), FMO and ASO, the extended profile's slice data partitions and
;;;; SP/SI slices are errors.  A sample of MP4 (an access unit of NAL units
;;;; with a length before each) becomes RGBA octets.
;;;;
;;;; The planes are kept at the size of whole macroblocks.  Each picture
;;;; keeps the motion vectors and reference indexes of its 4x4 blocks, which
;;;; the B pictures after it read for direct prediction; the state that only
;;;; the macroblocks of the picture being decoded need (macroblock types,
;;;; coefficient counts, prediction modes, the motion vector differences of
;;;; CABAC) is the decoder's.  The deblocking filter runs over the whole
;;;; picture when its last slice is decoded.

(defpackage :clairn/media/h264
  (:use :cl :clairn/util :clairn/media/h264-tables)
  (:export #:make-h264-decoder #:h264-decode-frame #:h264-take-output #:h264-error
           #:+h264-max-pixels+))
(in-package :clairn/media/h264)

(define-condition h264-error (error)
  ((text :initarg :text :reader h264-error-text))
  (:report (lambda (c stream) (format stream "H.264: ~A" (h264-error-text c)))))

(defun h264-fail (text)
  (error 'h264-error :text text))

(defconstant +h264-max-pixels+ (* 8192 8192)
  "The most pixels a picture may have.  The levels of H.264 allow 139264
macroblocks (8192x4320); this decoder keeps the planes and the RGBA octets
in arrays whose offsets are fixnums (31 bits on clysm), so a sequence
parameter set that says more is an error.")

(deftype fixnum-vector () '(simple-array fixnum (*)))
(deftype s8-vector () '(simple-array (signed-byte 8) (*)))

(defun make-fixnums (n &optional (initial 0))
  (make-array n :element-type 'fixnum :initial-element initial))

(defun make-s8 (n &optional (initial 0))
  (make-array n :element-type '(signed-byte 8) :initial-element initial))

(declaim (inline clip1 clip3))
(defun clip1 (v)
  (declare (type fixnum v))
  (cond ((< v 0) 0) ((> v 255) 255) (t v)))

(defun clip3 (lo hi v)
  (declare (type fixnum lo hi v))
  (cond ((< v lo) lo) ((> v hi) hi) (t v)))

(defun median3 (a b c)
  (max (min a b) (min (max a b) c)))

(defun c-div (a b)
  "A / B rounded toward zero, as in C."
  (values (truncate a b)))

;;; ---- the bits of an RBSP

(defstruct (bits (:constructor %make-bits (data end stop)))
  (data (make-octets 0) :type octets)
  (pos 0 :type fixnum)                  ; the next bit
  (end 0 :type fixnum)                  ; the bits there are
  (stop 0 :type fixnum))                ; the rbsp_stop_one_bit

(defun nal-bits (octets start end)
  "The RBSP of the NAL unit in OCTETS from START to END (its header byte
included, so that its bits start at 8), without the
emulation_prevention_three_byte after each two zero bytes."
  (let ((out (make-octets (- end start)))
        (n 0) (zeros 0))
    (declare (type fixnum n zeros))
    (loop for i from start below end
          do (let ((b (aref octets i)))
               (if (and (>= zeros 2) (= b 3))
                   (setf zeros 0)
                   (progn
                     (setf (aref out n) b)
                     (incf n)
                     (if (zerop b) (incf zeros) (setf zeros 0))))))
    (let ((stop (* n 8)))
      ;; the stop bit: the last bit 1
      (loop for i downfrom (1- n) to 0
            unless (zerop (aref out i))
              do (let ((b (aref out i)))
                   (setf stop (+ (* i 8) 7 (- (loop for k from 0 when (logbitp k b) return k))))
                   (return)))
      (%make-bits out (* n 8) stop))))

(declaim (inline read-bit))
(defun read-bit (b)
  (declare (type bits b))
  (let ((p (bits-pos b)))
    (when (>= p (bits-end b)) (h264-fail "the data of a NAL unit end early"))
    (setf (bits-pos b) (1+ p))
    (logand (ash (aref (bits-data b) (ash p -3)) (- (logand p 7) 7)) 1)))

(defun read-bits (b n)
  (declare (type fixnum n))
  (let ((v 0))
    (declare (type fixnum v))
    (dotimes (i n v)
      (setf v (logior (ash v 1) (read-bit b))))))

(defun read-flag (b)
  (= (read-bit b) 1))

(defun peek-bits (b n)
  "The next N bits (zeros past the end), without reading them."
  (declare (type bits b) (type fixnum n))
  (let ((v 0) (p (bits-pos b)) (end (bits-end b)) (data (bits-data b)))
    (declare (type fixnum v p end))
    (dotimes (i n v)
      (setf v (logior (ash v 1)
                      (if (< p end)
                          (logand (ash (aref data (ash p -3)) (- (logand p 7) 7)) 1)
                          0)))
      (incf p))))

(defun skip-bits (b n)
  (when (> (+ (bits-pos b) n) (bits-end b)) (h264-fail "the data of a NAL unit end early"))
  (incf (bits-pos b) n))

(defun read-ue (b)
  "An Exp-Golomb code ue(v)."
  (let ((zeros 0))
    (declare (type fixnum zeros))
    (loop while (zerop (read-bit b))
          do (incf zeros)
             (when (> zeros 30) (h264-fail "an Exp-Golomb code is too long")))
    (+ (1- (ash 1 zeros)) (read-bits b zeros))))

(defun read-se (b)
  "A signed Exp-Golomb code se(v)."
  (let ((k (read-ue b)))
    (if (oddp k) (ash (1+ k) -1) (- (ash k -1)))))

(defun read-ue-max (b max what)
  (let ((v (read-ue b)))
    (when (> v max) (h264-fail (format nil "~A is ~D, more than ~D" what v max)))
    v))

(defun read-se-range (b lo hi what)
  (let ((v (read-se b)))
    (unless (<= lo v hi) (h264-fail (format nil "~A is ~D, not in ~D to ~D" what v lo hi)))
    v))

(defun more-rbsp-data-p (b)
  (< (bits-pos b) (bits-stop b)))

(defun byte-aligned-p (b)
  (zerop (logand (bits-pos b) 7)))

;;; ---- sequence parameter sets (7.3.2.1)

(defstruct sps
  (id 0 :type fixnum)
  (profile 0 :type fixnum)
  (level 0 :type fixnum)
  (log2-max-frame-num 4 :type fixnum)
  (poc-type 0 :type fixnum)
  (log2-max-poc-lsb 4 :type fixnum)
  (delta-poc-always-zero nil)
  (offset-non-ref 0 :type fixnum)
  (offset-top-bottom 0 :type fixnum)
  (offsets-ref #() :type simple-vector)
  (max-ref-frames 0 :type fixnum)
  (gaps-allowed nil)
  (mb-width 0 :type fixnum)
  (mb-height 0 :type fixnum)
  (direct-8x8 nil)
  (frame-mbs-only t)
  (crop-left 0 :type fixnum)
  (crop-right 0 :type fixnum)
  (crop-top 0 :type fixnum)
  (crop-bottom 0 :type fixnum)
  (scaling-present nil)
  (scaling nil)                         ; 8 lists, raster order
  (reorder nil))                        ; max_num_reorder_frames, or NIL

(defparameter *flat-16*
  (make-array 64 :element-type '(unsigned-byte 8) :initial-element 16))

(defun default-scaling (i)
  "Default_4x4_Intra, Default_4x4_Inter, Default_8x8_Intra or
Default_8x8_Inter for the list I (0 to 7)."
  (cond ((< i 3) (subseq *default-scaling-4* 0 16))
        ((< i 6) (subseq *default-scaling-4* 16 32))
        ((= i 6) (subseq *default-scaling-8* 0 64))
        (t (subseq *default-scaling-8* 64 128))))

(defun read-scaling-list (b size)
  "scaling_list(): the list in raster order, or :default."
  (let ((list (make-array size :element-type '(unsigned-byte 8)))
        (scan (if (= size 16) *zigzag-4x4* *zigzag-8x8*))
        (last 8) (next 8))
    (dotimes (j size list)
      (unless (zerop next)
        (let ((delta (read-se-range b -128 127 "delta_scale")))
          (setf next (mod (+ last delta 256) 256))
          (when (and (= j 0) (= next 0))
            (return :default))))
      (setf (aref list (aref scan j)) (if (zerop next) last next)
            last (aref list (aref scan j))))))

(defun read-scaling-matrix (b count fallback)
  "The scaling lists 0 to COUNT - 1 that follow (seq_ or
pic_scaling_list_present_flag and scaling_list() for each); a list not
present is FALLBACK of the list and the lists before it."
  (let ((lists (make-array 8 :initial-element nil)))
    (dotimes (i 8 lists)
      (setf (aref lists i)
            (let ((l (and (< i count) (read-flag b) (read-scaling-list b (if (< i 6) 16 64)))))
              (cond ((eq l :default) (default-scaling i))
                    (l l)
                    (t (funcall fallback i lists))))))))

(defun fallback-a (i lists)
  "Fall-back rule A (Table 7-2)."
  (if (member i '(0 3 6 7)) (default-scaling i) (aref lists (1- i))))

(defun skip-hrd-parameters (b)
  (let ((count (1+ (read-ue-max b 31 "cpb_cnt_minus1"))))
    (read-bits b 8)
    (dotimes (i count)
      (read-ue b) (read-ue b) (read-bit b))
    (read-bits b 20)))

(defun read-vui (b sps)
  "vui_parameters() (Annex E): only max_num_reorder_frames matters here."
  (when (read-flag b)                   ; aspect_ratio_info_present_flag
    (when (= (read-bits b 8) 255) (read-bits b 32)))
  (when (read-flag b) (read-bit b))     ; overscan
  (when (read-flag b)                   ; video_signal_type_present_flag
    (read-bits b 4)
    (when (read-flag b) (read-bits b 24)))
  (when (read-flag b) (read-ue b) (read-ue b)) ; chroma_loc_info
  (when (read-flag b) (read-bits b 32) (read-bits b 32) (read-bit b)) ; timing
  (let ((nal (read-flag b)) (vcl nil))
    (when nal (skip-hrd-parameters b))
    (setf vcl (read-flag b))
    (when vcl (skip-hrd-parameters b))
    (when (or nal vcl) (read-bit b)))   ; low_delay_hrd_flag
  (read-bit b)                          ; pic_struct_present_flag
  (when (read-flag b)                   ; bitstream_restriction_flag
    (read-bit b) (read-ue b) (read-ue b) (read-ue b) (read-ue b)
    (setf (sps-reorder sps) (read-ue-max b 16 "max_num_reorder_frames"))
    (read-ue b)))

(defun parse-sps (b)
  (skip-bits b 8)
  (let ((sps (make-sps))
        (profile (read-bits b 8)))
    (setf (sps-profile sps) profile)
    (read-bits b 8)                     ; constraint flags
    (setf (sps-level sps) (read-bits b 8)
          (sps-id sps) (read-ue-max b 31 "seq_parameter_set_id"))
    (when (member profile '(100 110 122 244 44 83 86 118 128 138 139 134 135))
      (unless (= (read-ue b) 1)
        (h264-fail "only 4:2:0 video is supported"))
      (unless (and (zerop (read-ue b)) (zerop (read-ue b)))
        (h264-fail "only 8-bit video is supported"))
      (when (read-flag b)
        (h264-fail "qpprime_y_zero_transform_bypass is not supported"))
      (when (read-flag b)
        (setf (sps-scaling-present sps) t
              (sps-scaling sps) (read-scaling-matrix b 8 #'fallback-a))))
    (setf (sps-log2-max-frame-num sps) (+ 4 (read-ue-max b 12 "log2_max_frame_num_minus4"))
          (sps-poc-type sps) (read-ue-max b 2 "pic_order_cnt_type"))
    (case (sps-poc-type sps)
      (0 (setf (sps-log2-max-poc-lsb sps) (+ 4 (read-ue-max b 12 "log2_max_pic_order_cnt_lsb_minus4"))))
      (1 (setf (sps-delta-poc-always-zero sps) (read-flag b)
               (sps-offset-non-ref sps) (read-se b)
               (sps-offset-top-bottom sps) (read-se b))
       (let ((n (read-ue-max b 255 "num_ref_frames_in_pic_order_cnt_cycle")))
         (setf (sps-offsets-ref sps) (coerce (loop repeat n collect (read-se b)) 'simple-vector)))))
    (setf (sps-max-ref-frames sps) (read-ue-max b 16 "max_num_ref_frames")
          (sps-gaps-allowed sps) (read-flag b)
          (sps-mb-width sps) (1+ (read-ue-max b 1023 "pic_width_in_mbs_minus1"))
          (sps-mb-height sps) (1+ (read-ue-max b 1023 "pic_height_in_map_units_minus1")))
    (unless (read-flag b)               ; frame_mbs_only_flag
      (setf (sps-frame-mbs-only sps) nil
            (sps-mb-height sps) (* 2 (sps-mb-height sps)))
      (when (read-flag b)
        (h264-fail "MBAFF (interlaced) video is not supported")))
    (when (> (* (sps-mb-width sps) (sps-mb-height sps) 256) +h264-max-pixels+)
      (h264-fail "the picture is too large"))
    (setf (sps-direct-8x8 sps) (read-flag b))
    (when (read-flag b)                 ; frame_cropping_flag
      (setf (sps-crop-left sps) (* 2 (read-ue b))
            (sps-crop-right sps) (* 2 (read-ue b))
            (sps-crop-top sps) (* (if (sps-frame-mbs-only sps) 2 4) (read-ue b))
            (sps-crop-bottom sps) (* (if (sps-frame-mbs-only sps) 2 4) (read-ue b)))
      (when (or (>= (+ (sps-crop-left sps) (sps-crop-right sps)) (* 16 (sps-mb-width sps)))
                (>= (+ (sps-crop-top sps) (sps-crop-bottom sps)) (* 16 (sps-mb-height sps))))
        (h264-fail "the cropping leaves no picture")))
    (when (read-flag b) (read-vui b sps))
    (unless (sps-scaling sps)
      (setf (sps-scaling sps) (make-array 8 :initial-element *flat-16*)))
    sps))

;;; ---- picture parameter sets (7.3.2.2)

(defstruct pps
  (id 0 :type fixnum)
  (sps-id 0 :type fixnum)
  (cabac nil)
  (bottom-poc-present nil)
  (num-ref-l0 1 :type fixnum)
  (num-ref-l1 1 :type fixnum)
  (weighted-pred nil)
  (weighted-bipred 0 :type fixnum)
  (init-qp 26 :type fixnum)
  (chroma-qp-offset 0 :type fixnum)
  (chroma-qp-offset2 0 :type fixnum)
  (deblock-control nil)
  (constrained-intra nil)
  (redundant-pic-cnt nil)
  (transform-8x8 nil)
  (scaling nil)                         ; lists of the PPS, or NIL: those of the SPS
  (dequant4 nil)                        ; 6 lists of 6 * 16 LevelScale4x4
  (dequant8 nil)                        ; 2 lists of 6 * 64 LevelScale8x8
  (dequant-sps nil))                    ; the SPS of those

(defun parse-pps (b spss)
  (skip-bits b 8)
  (let ((pps (make-pps)))
    (setf (pps-id pps) (read-ue-max b 255 "pic_parameter_set_id")
          (pps-sps-id pps) (read-ue-max b 31 "seq_parameter_set_id")
          (pps-cabac pps) (read-flag b)
          (pps-bottom-poc-present pps) (read-flag b))
    (unless (zerop (read-ue b))
      (h264-fail "slice groups (FMO) are not supported"))
    (setf (pps-num-ref-l0 pps) (1+ (read-ue-max b 31 "num_ref_idx_l0_default_active_minus1"))
          (pps-num-ref-l1 pps) (1+ (read-ue-max b 31 "num_ref_idx_l1_default_active_minus1"))
          (pps-weighted-pred pps) (read-flag b)
          (pps-weighted-bipred pps) (read-bits b 2)
          (pps-init-qp pps) (+ 26 (read-se-range b -26 25 "pic_init_qp_minus26")))
    (read-se b)                         ; pic_init_qs_minus26
    (setf (pps-chroma-qp-offset pps) (read-se-range b -12 12 "chroma_qp_index_offset")
          (pps-deblock-control pps) (read-flag b)
          (pps-constrained-intra pps) (read-flag b)
          (pps-redundant-pic-cnt pps) (read-flag b)
          (pps-chroma-qp-offset2 pps) (pps-chroma-qp-offset pps))
    (when (more-rbsp-data-p b)
      (setf (pps-transform-8x8 pps) (read-flag b))
      (when (read-flag b)
        (let ((sps (aref spss (pps-sps-id pps))))
          (setf (pps-scaling pps)
                (read-scaling-matrix
                 b (if (pps-transform-8x8 pps) 8 6)
                 (lambda (i lists)
                   (cond ((not (member i '(0 3 6 7))) (aref lists (1- i)))
                         ((and sps (sps-scaling-present sps)) (aref (sps-scaling sps) i))
                         (t (default-scaling i))))))))
      (setf (pps-chroma-qp-offset2 pps) (read-se-range b -12 12 "second_chroma_qp_index_offset")))
    pps))

(defparameter *norm-adjust-4*
  #(10 16 13 11 18 14 13 20 16 14 23 18 16 25 20 18 29 23))
(defparameter *norm-adjust-8*
  #(20 18 32 19 25 24 22 19 35 21 28 26 26 23 42 24 33 31
    28 25 45 26 35 33 32 28 51 30 40 38 36 32 58 34 46 43))

(defun norm-adjust-4 (m i j)
  (aref *norm-adjust-4*
        (+ (* m 3) (cond ((and (evenp i) (evenp j)) 0) ((and (oddp i) (oddp j)) 1) (t 2)))))

(defun norm-adjust-8 (m i j)
  (aref *norm-adjust-8*
        (+ (* m 6)
           (cond ((and (zerop (mod i 4)) (zerop (mod j 4))) 0)
                 ((and (oddp i) (oddp j)) 1)
                 ((and (= (mod i 4) 2) (= (mod j 4) 2)) 2)
                 ((or (and (zerop (mod i 4)) (oddp j)) (and (oddp i) (zerop (mod j 4)))) 3)
                 ((or (and (zerop (mod i 4)) (= (mod j 4) 2)) (and (= (mod i 4) 2) (zerop (mod j 4)))) 4)
                 (t 5)))))

(defun pps-dequant (pps sps)
  "Makes the LevelScale tables (8.5.9) of PPS with SPS."
  (unless (eq (pps-dequant-sps pps) sps)
    (let ((lists (or (pps-scaling pps) (sps-scaling sps))))
      (setf (pps-dequant4 pps)
            (coerce (loop for l below 6
                          collect (let ((v (make-fixnums 96)) (w (aref lists l)))
                                    (dotimes (m 6 v)
                                      (dotimes (p 16)
                                        (setf (aref v (+ (* m 16) p))
                                              (* (aref w p) (norm-adjust-4 m (ash p -2) (logand p 3))))))))
                    'simple-vector)
            (pps-dequant8 pps)
            (coerce (loop for l from 6 below 8
                          collect (let ((v (make-fixnums 384)) (w (aref lists l)))
                                    (dotimes (m 6 v)
                                      (dotimes (p 64)
                                        (setf (aref v (+ (* m 64) p))
                                              (* (aref w p) (norm-adjust-8 m (ash p -3) (logand p 7))))))))
                    'simple-vector)
            (pps-dequant-sps pps) sps))))

;;; ---- pictures

(defstruct (picture (:conc-name pic-))
  (id 0 :type fixnum)
  (y (make-octets 0) :type octets)
  (u (make-octets 0) :type octets)
  (v (make-octets 0) :type octets)
  (poc 0 :type fixnum)
  (frame-num 0 :type fixnum)
  (frame-num-wrap 0 :type fixnum)
  (ref nil)                             ; :short, :long or NIL
  (long-idx 0 :type fixnum)
  (sps nil)
  ;; for the direct prediction of the B pictures after it, by 4x4 block
  (mv0 (make-fixnums 0) :type fixnum-vector) ; x and y
  (mv1 (make-fixnums 0) :type fixnum-vector)
  (ref0 (make-s8 0) :type s8-vector)
  (ref1 (make-s8 0) :type s8-vector)
  (refid0 (make-fixnums 0) :type fixnum-vector) ; the id of the picture referred to
  (refid1 (make-fixnums 0) :type fixnum-vector)
  (intra (make-octets 0) :type octets)       ; by macroblock
  (mmco5 nil)
  (index 0 :type fixnum))               ; the sample it came from

(defun new-picture (sps id)
  (let* ((w (* 16 (sps-mb-width sps)))
         (h (* 16 (sps-mb-height sps)))
         (n4 (* (ash w -2) (ash h -2))))
    (make-picture :id id :sps sps
                  :y (make-octets (* w h)) :u (make-octets (* (ash w -1) (ash h -1)))
                  :v (make-octets (* (ash w -1) (ash h -1)))
                  :mv0 (make-fixnums (* 2 n4)) :mv1 (make-fixnums (* 2 n4))
                  :ref0 (make-s8 n4 -1) :ref1 (make-s8 n4 -1)
                  :refid0 (make-fixnums n4 -1) :refid1 (make-fixnums n4 -1)
                  :intra (make-octets (* (sps-mb-width sps) (sps-mb-height sps))))))

;;; ---- slice headers (7.3.3)

(defconstant +p+ 0)
(defconstant +b+ 1)
(defconstant +i+ 2)

(defstruct (slice (:conc-name sh-))
  (nal-type 1 :type fixnum)
  (ref-idc 0 :type fixnum)
  (first-mb 0 :type fixnum)
  (type 0 :type fixnum)
  (pps nil)
  (sps nil)
  (frame-num 0 :type fixnum)
  (idr-pic-id 0 :type fixnum)
  (poc-lsb 0 :type fixnum)
  (delta-poc-bottom 0 :type fixnum)
  (delta-poc0 0 :type fixnum)
  (delta-poc1 0 :type fixnum)
  (direct-spatial nil)
  (num-ref (vector 0 0))
  (mods (vector nil nil))               ; ref_pic_list_modification: (idc . value)
  (luma-log2 0 :type fixnum)
  (chroma-log2 0 :type fixnum)
  (weights nil)                         ; explicit: by list, fixnum vectors of 6 per index
  (no-output-prior nil)
  (long-term-ref nil)
  (mmcos nil)                           ; adaptive marking: (op a b)
  (cabac-init 0 :type fixnum)
  (qp 26 :type fixnum)
  (deblock 0 :type fixnum)              ; disable_deblocking_filter_idc
  (alpha-offset 0 :type fixnum)
  (beta-offset 0 :type fixnum)
  (lists (vector #() #()))              ; RefPicList0 and 1
  (implicit nil))                       ; implicit weights w0, by ref0 * 32 + ref1

(defun read-weights (b sh count)
  "The explicit weights of COUNT reference pictures of a list: by index,
luma weight and offset, then the weights and offsets of Cb and Cr."
  (let ((v (make-fixnums (* 6 count))))
    (dotimes (i count v)
      (let ((o (* 6 i)))
        (if (read-flag b)
            (setf (aref v o) (read-se-range b -128 127 "luma_weight")
                  (aref v (+ o 1)) (read-se-range b -128 127 "luma_offset"))
            (setf (aref v o) (ash 1 (sh-luma-log2 sh))))
        (if (read-flag b)
            (dotimes (j 2)
              (setf (aref v (+ o 2 (* 2 j))) (read-se-range b -128 127 "chroma_weight")
                    (aref v (+ o 3 (* 2 j))) (read-se-range b -128 127 "chroma_offset")))
            (setf (aref v (+ o 2)) (ash 1 (sh-chroma-log2 sh))
                  (aref v (+ o 4)) (ash 1 (sh-chroma-log2 sh))))))))

(defun parse-slice-header (b nal-type ref-idc spss ppss)
  (skip-bits b 8)
  (let ((sh (make-slice :nal-type nal-type :ref-idc ref-idc)))
    (setf (sh-first-mb sh) (read-ue b))
    (let ((type (mod (read-ue-max b 9 "slice_type") 5)))
      (setf (sh-type sh) (case type (0 +p+) (1 +b+) (2 +i+)
                           (t (h264-fail "SP and SI slices are not supported")))))
    (let* ((pps (or (aref ppss (read-ue-max b 255 "pic_parameter_set_id"))
                    (h264-fail "a slice refers to a missing PPS")))
           (sps (or (aref spss (pps-sps-id pps))
                    (h264-fail "a PPS refers to a missing SPS")))
           (type (sh-type sh)))
      (setf (sh-pps sh) pps (sh-sps sh) sps)
      (setf (sh-frame-num sh) (read-bits b (sps-log2-max-frame-num sps)))
      (unless (sps-frame-mbs-only sps)
        (when (read-flag b)
          (h264-fail "field pictures (interlaced video) are not supported")))
      (when (= nal-type 5) (setf (sh-idr-pic-id sh) (read-ue b)))
      (case (sps-poc-type sps)
        (0 (setf (sh-poc-lsb sh) (read-bits b (sps-log2-max-poc-lsb sps)))
         (when (pps-bottom-poc-present pps) (setf (sh-delta-poc-bottom sh) (read-se b))))
        (1 (unless (sps-delta-poc-always-zero sps)
             (setf (sh-delta-poc0 sh) (read-se b))
             (when (pps-bottom-poc-present pps) (setf (sh-delta-poc1 sh) (read-se b))))))
      (when (pps-redundant-pic-cnt pps)
        (unless (zerop (read-ue b))
          (h264-fail "redundant pictures are not supported")))
      (when (= type +b+) (setf (sh-direct-spatial sh) (read-flag b)))
      (setf (sh-num-ref sh) (vector (if (= type +i+) 0 (pps-num-ref-l0 pps))
                                    (if (= type +b+) (pps-num-ref-l1 pps) 0)))
      (when (/= type +i+)
        (when (read-flag b)             ; num_ref_idx_active_override_flag
          (setf (aref (sh-num-ref sh) 0) (1+ (read-ue-max b 31 "num_ref_idx_l0_active_minus1")))
          (when (= type +b+)
            (setf (aref (sh-num-ref sh) 1) (1+ (read-ue-max b 31 "num_ref_idx_l1_active_minus1")))))
        ;; ref_pic_list_modification()
        (dotimes (l (if (= type +b+) 2 1))
          (when (read-flag b)
            (setf (aref (sh-mods sh) l)
                  (loop for idc = (read-ue-max b 3 "modification_of_pic_nums_idc")
                        until (= idc 3)
                        collect (cons idc (read-ue b)))))))
      (when (or (and (pps-weighted-pred pps) (= type +p+))
                (and (= (pps-weighted-bipred pps) 1) (= type +b+)))
        (setf (sh-luma-log2 sh) (read-ue-max b 7 "luma_log2_weight_denom")
              (sh-chroma-log2 sh) (read-ue-max b 7 "chroma_log2_weight_denom")
              (sh-weights sh) (vector (read-weights b sh (aref (sh-num-ref sh) 0))
                                      (and (= type +b+) (read-weights b sh (aref (sh-num-ref sh) 1))))))
      (unless (zerop ref-idc)
        ;; dec_ref_pic_marking()
        (if (= nal-type 5)
            (setf (sh-no-output-prior sh) (read-flag b)
                  (sh-long-term-ref sh) (read-flag b))
            (when (read-flag b)
              (setf (sh-mmcos sh)
                    (loop for op = (read-ue-max b 6 "memory_management_control_operation")
                          until (zerop op)
                          collect (case op
                                    ((1 2 4 6) (list op (read-ue b)))
                                    (3 (list op (read-ue b) (read-ue b)))
                                    (5 (list op))))))))
      (when (and (pps-cabac pps) (/= type +i+))
        (setf (sh-cabac-init sh) (read-ue-max b 2 "cabac_init_idc")))
      (setf (sh-qp sh) (+ (pps-init-qp pps) (read-se b)))
      (unless (<= 0 (sh-qp sh) 51) (h264-fail "the slice QP is out of range"))
      (when (pps-deblock-control pps)
        (setf (sh-deblock sh) (read-ue-max b 2 "disable_deblocking_filter_idc"))
        (unless (= (sh-deblock sh) 1)
          (setf (sh-alpha-offset sh) (* 2 (read-se-range b -6 6 "slice_alpha_c0_offset_div2"))
                (sh-beta-offset sh) (* 2 (read-se-range b -6 6 "slice_beta_offset_div2")))))
      sh)))

;;; ---- the decoder

;; The kinds of macroblocks
(defconstant +k-inxn+ 0)                ; I_NxN: Intra_4x4 or Intra_8x8
(defconstant +k-i16+ 1)
(defconstant +k-pcm+ 2)
(defconstant +k-inter+ 3)               ; P and B macroblocks with partitions
(defconstant +k-pskip+ 4)
(defconstant +k-bskip+ 5)
(defconstant +k-direct+ 6)              ; B_Direct_16x16

(defstruct cabac
  (range 510 :type fixnum)
  (offset 0 :type fixnum)
  (states (make-octets 460) :type octets)) ; pStateIdx * 2 + valMPS

(defstruct (h264-decoder (:conc-name dec-) (:constructor %make-h264-decoder))
  (nal-length 4 :type fixnum)
  (spss (make-array 32 :initial-element nil))
  (ppss (make-array 256 :initial-element nil))
  (sps nil)                             ; of the arrays below
  (mbw 0 :type fixnum)
  (mbh 0 :type fixnum)
  ;; by macroblock
  (mb-kind (make-s8 0) :type s8-vector)
  (mb-slice (make-fixnums 0) :type fixnum-vector)
  (mb-qp (make-octets 0) :type octets)
  (mb-cbp (make-octets 0) :type octets)  ; luma in bits 0-3, chroma above
  (mb-t8 (make-octets 0) :type octets)
  (mb-cmode (make-octets 0) :type octets) ; intra_chroma_pred_mode
  (mb-cbfdc (make-octets 0) :type octets) ; coded_block_flag of the DC: luma, Cb, Cr
  (mb-direct8 (make-octets 0) :type octets) ; the 8x8 blocks predicted direct
  ;; by 4x4 block
  (tc (make-octets 0) :type octets)       ; total_coeff of luma
  (ctc (make-octets 0) :type octets)      ; of chroma: Cb, then Cr
  (i4mode (make-s8 0) :type s8-vector)    ; Intra4x4PredMode / Intra8x8PredMode
  (mvd (make-octets 0) :type octets)      ; |mvd| (at most 64) of l0 x, y, l1 x, y
  ;; the picture and the slice being decoded
  (cur nil)
  (sh nil)
  (slice-num 0 :type fixnum)
  (slices (make-array 8 :adjustable t :fill-pointer 0))
  (cabac-p nil)
  (bits nil)
  (cabac (make-cabac) :type cabac)
  (mbx 0 :type fixnum)
  (mby 0 :type fixnum)
  (mb 0 :type fixnum)
  (mba -1 :type fixnum)                 ; the macroblocks left, above, above right, above left
  (mbb -1 :type fixnum)
  (mbc -1 :type fixnum)
  (mbd -1 :type fixnum)
  (qp 0 :type fixnum)
  (last-qp-delta 0 :type fixnum)
  ;; the reference pictures and the order of pictures
  (dpb nil)
  (next-id 0 :type fixnum)
  (max-long-idx -1 :type fixnum)        ; -1: no long-term frame indexes
  (prev-poc-msb 0 :type fixnum)
  (prev-poc-lsb 0 :type fixnum)
  (prev-frame-num 0 :type fixnum)
  (prev-frame-num-offset 0 :type fixnum)
  (frame-num-offset 0 :type fixnum)
  (poc-msb 0 :type fixnum)
  (prev-mmco5 nil)
  ;; output in picture order
  (output-order nil)
  (pending nil)                         ; decoded, not yet output
  (ready nil)                           ; to output, in reverse
  (sample-index 0 :type fixnum)
  ;; coefficients of the macroblock being decoded, raster order in blocks
  (coef (make-fixnums 256) :type fixnum-vector) ; 16 4x4 (luma4x4BlkIdx) or 4 8x8
  (dc (make-fixnums 16) :type fixnum-vector)    ; Intra16x16DCLevel, raster
  (cdc (make-fixnums 8) :type fixnum-vector)    ; chroma DC of Cb and Cr
  (cac (make-fixnums 128) :type fixnum-vector)  ; chroma AC, 8 4x4
  (levels (make-fixnums 64) :type fixnum-vector) ; one block, scan order
  (pred (make-fixnums 768) :type fixnum-vector)) ; inter prediction of a block

(defun make-h264-decoder (avcc &key (start 0) (end (length avcc)) output-order)
  "A decoder of the stream that AVCC (an AVCDecoderConfigurationRecord, the
avcC box of MP4) from START to END describes.  With OUTPUT-ORDER, the
decoded pictures are also kept for h264-take-output."
  (let ((dec (%make-h264-decoder :output-order output-order)))
    (when (< (- end start) 7) (h264-fail "the avcC is too short"))
    (unless (= (aref avcc start) 1) (h264-fail "the avcC is not of version 1"))
    (setf (dec-nal-length dec) (1+ (logand (aref avcc (+ start 4)) 3)))
    (let ((p (+ start 5)))
      (flet ((sets (count)
               (dotimes (i count)
                 (when (> (+ p 2) end) (h264-fail "the avcC is too short"))
                 (let ((len (logior (ash (aref avcc p) 8) (aref avcc (+ p 1)))))
                   (incf p 2)
                   (when (> (+ p len) end) (h264-fail "the avcC is too short"))
                   (decode-nal dec avcc p (+ p len))
                   (incf p len)))))
        (sets (logand (aref avcc (1- (incf p))) 31))
        (when (< p end)
          (sets (aref avcc (1- (incf p)))))))
    dec))

(defun ensure-state (dec sps)
  "Makes the arrays by macroblock and by block for the size of SPS."
  (unless (and (dec-sps dec)
               (= (dec-mbw dec) (sps-mb-width sps))
               (= (dec-mbh dec) (sps-mb-height sps)))
    (let* ((mbw (sps-mb-width sps)) (mbh (sps-mb-height sps))
           (n (* mbw mbh)) (n4 (* 16 n)))
      (setf (dec-mbw dec) mbw (dec-mbh dec) mbh
            (dec-mb-kind dec) (make-s8 n) (dec-mb-slice dec) (make-fixnums n -1)
            (dec-mb-qp dec) (make-octets n) (dec-mb-cbp dec) (make-octets n)
            (dec-mb-t8 dec) (make-octets n) (dec-mb-cmode dec) (make-octets n)
            (dec-mb-cbfdc dec) (make-octets n) (dec-mb-direct8 dec) (make-octets n)
            (dec-tc dec) (make-octets n4) (dec-ctc dec) (make-octets (* 8 n))
            (dec-i4mode dec) (make-s8 n4) (dec-mvd dec) (make-octets (* 4 n4)))))
  (setf (dec-sps dec) sps))

;;; ---- neighbours (6.4)

(defun mb-at (dec mbx mby)
  "The macroblock at MBX, MBY when it is in the slice being decoded, else -1."
  (if (and (>= mbx 0) (>= mby 0) (< mbx (dec-mbw dec)) (< mby (dec-mbh dec)))
      (let ((m (+ mbx (* mby (dec-mbw dec)))))
        (if (= (aref (dec-mb-slice dec) m) (dec-slice-num dec)) m -1))
      -1))

(defun blk-at (dec gx gy)
  "The 4x4 block at GX, GY (in 4x4 blocks of the picture) when its
macroblock is in the slice being decoded, else -1."
  (if (and (>= gx 0) (>= gy 0) (< gx (* 4 (dec-mbw dec))))
      (if (>= (mb-at dec (ash gx -2) (ash gy -2)) 0)
          (+ gx (* gy 4 (dec-mbw dec)))
          -1)
      -1))

(defun blk-mb (dec blk)
  "The macroblock of the 4x4 block BLK."
  (let ((w4 (* 4 (dec-mbw dec))))
    (+ (ash (mod blk w4) -2) (* (ash (floor blk w4) -2) (dec-mbw dec)))))

(defparameter *blk-x* #(0 1 0 1 2 3 2 3 0 1 0 1 2 3 2 3)
  "The column of luma4x4BlkIdx in the macroblock, in 4x4 blocks.")
(defparameter *blk-y* #(0 0 1 1 0 0 1 1 2 2 3 3 2 2 3 3))

(defun blk-index (x y)
  "luma4x4BlkIdx of the 4x4 block at X, Y (in 4x4 blocks) of a macroblock."
  (+ (* 8 (ash y -1)) (* 4 (ash x -1)) (* 2 (logand y 1)) (logand x 1)))

(defun gblk (dec x y)
  "The 4x4 block at X, Y (4x4 blocks of the macroblock being decoded)."
  (+ (* 4 (dec-mbx dec)) x (* (+ (* 4 (dec-mby dec)) y) 4 (dec-mbw dec))))

(defun kind (dec m) (aref (dec-mb-kind dec) m))

(defun intra-kind-p (k) (<= k +k-pcm+))

;;; ---- CABAC (9.3)

(defun cabac-start (dec)
  "Initialises the contexts and the decoding engine for the slice (9.3.1)."
  (let* ((sh (dec-sh dec)) (b (dec-bits dec)) (cb (dec-cabac dec))
         (states (cabac-states cb))
         (qp (sh-qp sh))
         (base (* 920 (if (= (sh-type sh) +i+) 0 (1+ (sh-cabac-init sh))))))
    (loop until (byte-aligned-p b) do (read-bit b))
    (dotimes (i 460)
      (let* ((m (aref *cabac-init-mn* (+ base (* 2 i))))
             (n (aref *cabac-init-mn* (+ base (* 2 i) 1)))
             (pre (clip3 1 126 (+ (ash (* m (clip3 0 51 qp)) -4) n))))
        (setf (aref states i) (if (<= pre 63) (* 2 (- 63 pre)) (1+ (* 2 (- pre 64)))))))
    (cabac-engine-start dec)))

(defun cabac-engine-start (dec)
  (let ((cb (dec-cabac dec)))
    (setf (cabac-range cb) 510
          (cabac-offset cb) (read-bits (dec-bits dec) 9))
    (when (>= (cabac-offset cb) 510) (h264-fail "the CABAC data are corrupt"))))

(declaim (inline cabac-bit))
(defun cabac-bit (b)
  (if (< (bits-pos b) (bits-end b))
      (read-bit b)
      (progn (incf (bits-pos b)) 0)))

(defun decision (dec ctx)
  "DecodeDecision (9.3.3.2.1) with the context CTX."
  (declare (type fixnum ctx))
  (let* ((cb (dec-cabac dec)) (b (dec-bits dec))
         (states (cabac-states cb))
         (s (aref states ctx)) (p (ash s -1)) (mps (logand s 1))
         (range (cabac-range cb)) (offset (cabac-offset cb))
         (lps (aref *range-tab-lps* (+ (* p 4) (logand (ash range -6) 3))))
         (bin 0))
    (declare (type fixnum s p mps range offset lps bin))
    (decf range lps)
    (if (>= offset range)
        (progn
          (setf bin (- 1 mps) offset (- offset range) range lps)
          (when (zerop p) (setf mps (- 1 mps)))
          (setf p (aref *trans-idx-lps* p)))
        (progn
          (setf bin mps)
          (when (< p 62) (incf p))))
    (setf (aref states ctx) (logior (ash p 1) mps))
    (loop while (< range 256)
          do (setf range (ash range 1)
                   offset (logior (ash offset 1) (cabac-bit b))))
    (setf (cabac-range cb) range (cabac-offset cb) offset)
    bin))

(defun bypass (dec)
  "DecodeBypass (9.3.3.2.3)."
  (let* ((cb (dec-cabac dec))
         (offset (logior (ash (cabac-offset cb) 1) (cabac-bit (dec-bits dec)))))
    (declare (type fixnum offset))
    (if (>= offset (cabac-range cb))
        (progn (setf (cabac-offset cb) (- offset (cabac-range cb))) 1)
        (progn (setf (cabac-offset cb) offset) 0))))

(defun terminate (dec)
  "DecodeTerminate (9.3.3.2.2)."
  (let ((cb (dec-cabac dec)))
    (decf (cabac-range cb) 2)
    (if (>= (cabac-offset cb) (cabac-range cb))
        1
        (progn
          (loop while (< (cabac-range cb) 256)
                do (setf (cabac-range cb) (ash (cabac-range cb) 1)
                         (cabac-offset cb) (logior (ash (cabac-offset cb) 1)
                                                   (cabac-bit (dec-bits dec)))))
          0))))

(defun cabac-skip (dec)
  "mb_skip_flag."
  (flet ((cond-term (m) (if (and (>= m 0) (/= (kind dec m) +k-pskip+) (/= (kind dec m) +k-bskip+)) 1 0)))
    (= 1 (decision dec (+ (if (= (sh-type (dec-sh dec)) +b+) 24 11)
                          (cond-term (dec-mba dec)) (cond-term (dec-mbb dec)))))))

(defun cabac-intra-type (dec base intra-slice)
  "The mb_type of an intra macroblock (0 to 25) with the contexts from BASE."
  (let ((st base))
    (if intra-slice
        (flet ((cond-term (m) (if (and (>= m 0) (/= (kind dec m) +k-inxn+)) 1 0)))
          (when (zerop (decision dec (+ base (cond-term (dec-mba dec)) (cond-term (dec-mbb dec)))))
            (return-from cabac-intra-type 0))
          (incf st 2))
        (when (zerop (decision dec base))
          (return-from cabac-intra-type 0)))
    (when (= 1 (terminate dec))
      (return-from cabac-intra-type 25))
    (let ((type 1) (s (if intra-slice 1 0)))
      (incf type (* 12 (decision dec (+ st 1))))
      (when (= 1 (decision dec (+ st 2)))
        (incf type (+ 4 (* 4 (decision dec (+ st 2 s))))))
      (incf type (* 2 (decision dec (+ st 3 s))))
      (incf type (decision dec (+ st 3 s s)))
      type)))

(defun cabac-mb-type (dec)
  "mb_type: 0 to 25 in I slices, 0 to 30 in P slices, 0 to 48 in B slices."
  (let ((type (sh-type (dec-sh dec))))
    (cond
      ((= type +i+) (cabac-intra-type dec 3 t))
      ((= type +p+)
       (if (zerop (decision dec 14))
           (if (zerop (decision dec 15))
               (* 3 (decision dec 16))
               (- 2 (decision dec 17)))
           (+ 5 (cabac-intra-type dec 17 nil))))
      (t
       (flet ((cond-term (m)
                (if (and (>= m 0) (/= (kind dec m) +k-bskip+) (/= (kind dec m) +k-direct+)) 1 0)))
         (cond ((zerop (decision dec (+ 27 (cond-term (dec-mba dec)) (cond-term (dec-mbb dec)))))
                0)
               ((zerop (decision dec 30))
                (+ 1 (decision dec 32)))
               (t
                (let ((bits (logior (ash (decision dec 31) 3) (ash (decision dec 32) 2)
                                    (ash (decision dec 32) 1) (decision dec 32))))
                  (cond ((< bits 8) (+ bits 3))
                        ((= bits 13) (+ 23 (cabac-intra-type dec 32 nil)))
                        ((= bits 14) 11)
                        ((= bits 15) 22)
                        (t (- (logior (ash bits 1) (decision dec 32)) 4)))))))))))

(defun cabac-sub-type (dec)
  (if (= (sh-type (dec-sh dec)) +p+)
      (cond ((= 1 (decision dec 21)) 0)
            ((zerop (decision dec 22)) 1)
            ((= 1 (decision dec 23)) 2)
            (t 3))
      (cond ((zerop (decision dec 36)) 0)
            ((zerop (decision dec 37)) (+ 1 (decision dec 39)))
            (t (let ((type 3))
                 (when (= 1 (decision dec 38))
                   (when (= 1 (decision dec 39))
                     (return-from cabac-sub-type (+ 11 (decision dec 39))))
                   (incf type 4))
                 (incf type (* 2 (decision dec 39)))
                 (+ type (decision dec 39)))))))

(defun ref-cond (dec list gx gy)
  "condTermFlagN of ref_idx for the 4x4 block at GX, GY (9.3.3.1.1.6)."
  (let ((n (blk-at dec gx gy)))
    (if (< n 0)
        0
        (let* ((pic (dec-cur dec))
               (m (blk-mb dec n))
               (k (kind dec m)))
          (cond ((or (= k +k-pskip+) (= k +k-bskip+) (intra-kind-p k)) 0)
                ((<= (aref (if (= list 0) (pic-ref0 pic) (pic-ref1 pic)) n) 0) 0)
                ((and (= (sh-type (dec-sh dec)) +b+)
                      (logbitp (+ (ash (logand (mod n (* 4 (dec-mbw dec))) 3) -1)
                                  (* 2 (ash (logand (floor n (* 4 (dec-mbw dec))) 3) -1)))
                               (aref (dec-mb-direct8 dec) m)))
                 0)
                (t 1))))))

(defun cabac-ref (dec list x y)
  "ref_idx_lX of the partition whose first 4x4 block is X, Y."
  (let* ((gx (+ (* 4 (dec-mbx dec)) x)) (gy (+ (* 4 (dec-mby dec)) y))
         (ctx (+ (ref-cond dec list (1- gx) gy) (* 2 (ref-cond dec list gx (1- gy)))))
         (ref 0))
    (loop while (= 1 (decision dec (+ 54 ctx)))
          do (incf ref)
             (setf ctx (if (= ref 1) 4 5))
             (when (> ref 31) (h264-fail "ref_idx is out of range")))
    ref))

(defun mvd-abs (dec list comp gx gy)
  (let ((n (blk-at dec gx gy)))
    (if (< n 0) 0 (aref (dec-mvd dec) (+ (* 4 n) (* 2 list) comp)))))

(defun cabac-mvd-comp (dec ctxbase amvd)
  (when (zerop (decision dec (+ ctxbase (cond ((< amvd 3) 0) ((<= amvd 32) 1) (t 2)))))
    (return-from cabac-mvd-comp 0))
  (let ((mvd 1) (ctx (+ ctxbase 3)))
    (loop while (and (< mvd 9) (= 1 (decision dec ctx)))
          do (when (< mvd 4) (incf ctx))
             (incf mvd))
    (when (>= mvd 9)
      (let ((k 3))
        (loop while (= 1 (bypass dec))
              do (incf mvd (ash 1 k))
                 (incf k)
                 (when (> k 24) (h264-fail "an mvd is out of range")))
        (loop while (> k 0)
              do (decf k)
                 (incf mvd (ash (bypass dec) k)))))
    (if (= 1 (bypass dec)) (- mvd) mvd)))

(defun read-mvd (dec list x y)
  "mvd_lX of the partition whose first 4x4 block is X, Y: (values x y)."
  (if (dec-cabac-p dec)
      (let* ((gx (+ (* 4 (dec-mbx dec)) x)) (gy (+ (* 4 (dec-mby dec)) y))
             (mx (cabac-mvd-comp dec 40 (+ (mvd-abs dec list 0 (1- gx) gy) (mvd-abs dec list 0 gx (1- gy)))))
             (my (cabac-mvd-comp dec 47 (+ (mvd-abs dec list 1 (1- gx) gy) (mvd-abs dec list 1 gx (1- gy))))))
        (values mx my))
      (let* ((b (dec-bits dec)) (mx (read-se b)) (my (read-se b)))
        (values mx my))))

(defun read-ref (dec list x y)
  (let ((count (aref (sh-num-ref (dec-sh dec)) list)))
    (if (dec-cabac-p dec)
        (cabac-ref dec list x y)
        (if (= count 2)
            (- 1 (read-bit (dec-bits dec)))
            (read-ue (dec-bits dec))))))

(defun cabac-chroma-mode (dec)
  (flet ((cond-term (m)
           (if (and (>= m 0) (member (kind dec m) (list +k-inxn+ +k-i16+))
                    (/= 0 (aref (dec-mb-cmode dec) m)))
               1 0)))
    (let ((mode 0) (ctx (+ 64 (cond-term (dec-mba dec)) (cond-term (dec-mbb dec)))))
      (loop while (and (< mode 3) (= 1 (decision dec ctx)))
            do (incf mode) (setf ctx 67))
      mode)))

(defun cabac-cbp (dec)
  (let ((cbp 0) (mbx (dec-mbx dec)) (mby (dec-mby dec)))
    (flet ((luma-cond (m b8)
             ;; 1 when the 8x8 block B8 of M has no coefficients
             (if (or (< m 0) (= (kind dec m) +k-pcm+)) 0
                 (if (logbitp b8 (aref (dec-mb-cbp dec) m)) 0 1))))
      (dotimes (b8 4)
        (let ((a (if (oddp b8) (if (logbitp (1- b8) cbp) 0 1)
                     (luma-cond (mb-at dec (1- mbx) mby) (1+ b8))))
              (bb (if (>= b8 2) (if (logbitp (- b8 2) cbp) 0 1)
                      (luma-cond (mb-at dec mbx (1- mby)) (+ b8 2)))))
          (when (= 1 (decision dec (+ 73 a (* 2 bb))))
            (setf cbp (logior cbp (ash 1 b8)))))))
    (flet ((chroma (m) (if (< m 0) 0 (ash (aref (dec-mb-cbp dec) m) -4))))
      (let ((a (chroma (dec-mba dec))) (bb (chroma (dec-mbb dec))))
        (when (= 1 (decision dec (+ 77 (if (> a 0) 1 0) (if (> bb 0) 2 0))))
          (setf cbp (logior cbp (if (= 1 (decision dec (+ 81 (if (= a 2) 1 0) (if (= bb 2) 2 0))))
                                    32 16))))))
    cbp))

(defun read-qp-delta (dec)
  (if (dec-cabac-p dec)
      (let ((k 0) (ctx (+ 60 (if (zerop (dec-last-qp-delta dec)) 0 1))))
        (loop while (= 1 (decision dec ctx))
              do (incf k)
                 (setf ctx (if (= k 1) 62 63))
                 (when (> k 52) (h264-fail "mb_qp_delta is out of range")))
        (if (oddp k) (ash (1+ k) -1) (- (ash k -1))))
      (read-se-range (dec-bits dec) -26 25 "mb_qp_delta")))

(defun read-t8 (dec)
  (if (dec-cabac-p dec)
      (flet ((cond-term (m) (if (and (>= m 0) (= 1 (aref (dec-mb-t8 dec) m))) 1 0)))
        (= 1 (decision dec (+ 399 (cond-term (dec-mba dec)) (cond-term (dec-mbb dec))))))
      (read-flag (dec-bits dec))))

;;; ---- residual blocks of CABAC (7.3.5.3.3)

(defparameter *sig-8x8*
  #(0 1 2 3 4 5 5 4 4 3 3 4 4 4 5 5 4 4 4 4 3 3 6 7 7 7 8 9 10 9 8 7
    7 6 11 12 13 11 6 7 8 9 14 10 9 8 6 11 12 13 11 6 9 14 10 9 11 12 13 11 14 10 12))
(defparameter *last-8x8*
  #(0 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2
    3 3 3 3 3 3 3 3 4 4 4 4 4 4 4 4 5 5 5 5 6 6 6 6 7 7 7 7 8 8 8))
(defparameter *sig-base* #(105 120 134 149 152 402))
(defparameter *last-base* #(166 181 195 210 213 417))
(defparameter *abs-base* #(227 237 247 257 266 426))

(defun cabac-block (dec cat cbf-inc max)
  "A residual block of the category CAT with MAX coefficients into the
levels (scan order); CBF-INC is the ctxIdxInc of coded_block_flag, NIL
when there is none.  The number of coefficients."
  (let ((levels (dec-levels dec)))
    (fill levels 0)
    (when (and cbf-inc (zerop (decision dec (+ 85 (* 4 cat) cbf-inc))))
      (return-from cabac-block 0))
    (let ((sig (aref *sig-base* cat)) (last (aref *last-base* cat))
          (count 0) (num max)
          (sigmap (make-array 64 :element-type 'bit :initial-element 0)))
      (loop for i below (1- max)
            do (let ((si (cond ((= cat 5) (aref *sig-8x8* i)) ((= cat 3) (min i 2)) (t i)))
                     (li (cond ((= cat 5) (aref *last-8x8* i)) ((= cat 3) (min i 2)) (t i))))
                 (when (= 1 (decision dec (+ sig si)))
                   (setf (sbit sigmap i) 1)
                   (incf count)
                   (when (= 1 (decision dec (+ last li)))
                     (setf num (1+ i))
                     (return))))
            finally (setf (sbit sigmap (1- max)) 1)
                    (incf count))
      ;; levels, from the last
      (let ((abase (aref *abs-base* cat)) (eq1 0) (gt1 0))
        (loop for i downfrom (1- num) to 0
              when (= 1 (sbit sigmap i))
                do (let ((level 1))
                     (when (= 1 (decision dec (+ abase (if (/= gt1 0) 0 (min 4 (1+ eq1))))))
                       (let ((ctx (+ abase 5 (min (- 4 (if (= cat 3) 1 0)) gt1))))
                         (incf level)
                         (loop while (and (< level 15) (= 1 (decision dec ctx)))
                               do (incf level))
                         (when (= level 15)
                           ;; the suffix: Exp-Golomb of order 0, bypass
                           (let ((k 0))
                             (loop while (= 1 (bypass dec))
                                   do (incf level (ash 1 k)) (incf k)
                                      (when (> k 24) (h264-fail "a level is out of range")))
                             (loop while (> k 0)
                                   do (decf k) (incf level (ash (bypass dec) k)))))))
                     (if (= level 1) (incf eq1) (incf gt1))
                     (setf (aref levels i) (if (= 1 (bypass dec)) (- level) level)))))
      count)))

;;; ---- residual blocks of CAVLC (9.2)

(defun read-vlc (b lens codes base count)
  "The index (from BASE) of the code of LENS and CODES that the next bits are."
  (let ((peek (peek-bits b 16)))
    (dotimes (k count (h264-fail "an invalid VLC code"))
      (let ((len (aref lens (+ base k))))
        (when (and (> len 0) (= (ash peek (- len 16)) (aref codes (+ base k))))
          (skip-bits b len)
          (return k))))))

(defun cavlc-block (dec nc first max)
  "residual_block_cavlc into the levels from FIRST (scan order), with MAX
coefficients and the nC NC.  The total_coeff."
  (let* ((b (dec-bits dec)) (levels (dec-levels dec))
         (token (if (= nc -1)
                    (read-vlc b *chroma-dc-coeff-token-len* *chroma-dc-coeff-token-bits* 0 20)
                    (read-vlc b *coeff-token-len* *coeff-token-bits*
                              (* 68 (cond ((< nc 2) 0) ((< nc 4) 1) ((< nc 8) 2) (t 3))) 68)))
         (total (ash token -2)) (t1 (logand token 3))
         (vals (make-fixnums 16)))
    (fill levels 0)
    (when (zerop total) (return-from cavlc-block 0))
    (when (or (> total max) (> t1 total)) (h264-fail "an invalid coeff_token"))
    (let ((suffix-length (if (and (> total 10) (< t1 3)) 1 0)))
      (dotimes (i total)
        (if (< i t1)
            (setf (aref vals i) (if (= 1 (read-bit b)) -1 1))
            (let ((prefix 0) (code 0))
              (loop while (zerop (read-bit b))
                    do (incf prefix)
                       (when (> prefix 31) (h264-fail "level_prefix is too long")))
              (setf code (ash (min 15 prefix) suffix-length))
              (let ((size (cond ((and (= prefix 14) (= suffix-length 0)) 4)
                                ((>= prefix 15) (- prefix 3))
                                (t suffix-length))))
                (when (> size 0) (incf code (read-bits b size))))
              (when (and (>= prefix 15) (= suffix-length 0)) (incf code 15))
              (when (>= prefix 16) (incf code (- (ash 1 (- prefix 3)) 4096)))
              (when (and (= i t1) (< t1 3)) (incf code 2))
              (let ((level (if (evenp code) (ash (+ code 2) -1) (ash (- -1 code) -1))))
                (setf (aref vals i) level)
                (when (zerop suffix-length) (setf suffix-length 1))
                (when (and (> (abs level) (ash 3 (1- suffix-length))) (< suffix-length 6))
                  (incf suffix-length)))))))
    (let ((zeros (if (< total max)
                     (if (= max 4)
                         (read-vlc b *chroma-dc-total-zeros-len* *chroma-dc-total-zeros-bits*
                                   (* 4 (1- total)) 4)
                         (read-vlc b *total-zeros-len* *total-zeros-bits* (* 16 (1- total)) 16))
                     0))
          (runs (make-fixnums 16)))
      (when (> (+ zeros total) max) (h264-fail "an invalid total_zeros"))
      (dotimes (i (1- total))
        (if (> zeros 0)
            (let ((run (read-vlc b *run-len* *run-bits* (* 16 (1- (min zeros 7))) 16)))
              (when (> run zeros) (h264-fail "an invalid run_before"))
              (setf (aref runs i) run)
              (decf zeros run))
            (setf (aref runs i) 0)))
      (setf (aref runs (1- total)) zeros)
      (let ((pos -1))
        (loop for i downfrom (1- total) to 0
              do (incf pos (1+ (aref runs i)))
                 (setf (aref levels (+ first pos)) (aref vals i)))))
    total))

(defun luma-nc (dec gx gy)
  "nC of the luma 4x4 block at GX, GY (9.2.1)."
  (let ((a (blk-at dec (1- gx) gy)) (b (blk-at dec gx (1- gy))))
    (cond ((and (>= a 0) (>= b 0))
           (ash (+ (aref (dec-tc dec) a) (aref (dec-tc dec) b) 1) -1))
          ((>= a 0) (aref (dec-tc dec) a))
          ((>= b 0) (aref (dec-tc dec) b))
          (t 0))))

(defun cblk (dec comp cx cy)
  "The index in ctc of the chroma 4x4 block at CX, CY (in chroma 4x4 blocks
of the picture) of COMP when its macroblock is in the slice, else -1."
  (let ((w2 (* 2 (dec-mbw dec))))
    (if (and (>= cx 0) (>= cy 0) (< cx w2)
             (>= (mb-at dec (ash cx -1) (ash cy -1)) 0))
        (+ (* comp w2 2 (dec-mbh dec)) cx (* cy w2))
        -1)))

(defun chroma-nc (dec comp cx cy)
  (let ((a (cblk dec comp (1- cx) cy)) (b (cblk dec comp cx (1- cy))))
    (cond ((and (>= a 0) (>= b 0))
           (ash (+ (aref (dec-ctc dec) a) (aref (dec-ctc dec) b) 1) -1))
          ((>= a 0) (aref (dec-ctc dec) a))
          ((>= b 0) (aref (dec-ctc dec) b))
          (t 0))))

;;; ---- coded_block_flag (9.3.3.1.1.9)

(defun cbf-term (dec n intra test)
  "condTermFlagN for the macroblock N, where TEST says the flag of its block."
  (cond ((< n 0) (if intra 1 0))
        ((= (kind dec n) +k-pcm+) 1)
        ((funcall test) 1)
        (t 0)))

(defun luma-cbf-inc (dec gx gy intra)
  (flet ((term (bx by)
           (let ((n (blk-at dec bx by)))
             (cbf-term dec (if (< n 0) -1 (blk-mb dec n)) intra
                       (lambda () (> (aref (dec-tc dec) n) 0))))))
    (+ (term (1- gx) gy) (* 2 (term gx (1- gy))))))

(defun chroma-cbf-inc (dec comp cx cy intra)
  (flet ((term (bx by)
           (let ((n (cblk dec comp bx by)))
             (cbf-term dec (if (< n 0) -1 (mb-at dec (ash bx -1) (ash by -1))) intra
                       (lambda () (> (aref (dec-ctc dec) n) 0))))))
    (+ (term (1- cx) cy) (* 2 (term cx (1- cy))))))

(defun dc-cbf-inc (dec bit intra)
  "For the DC of luma (BIT 0, of Intra16x16 macroblocks) or of Cb or Cr."
  (flet ((term (m)
           (cbf-term dec m intra (lambda () (logbitp bit (aref (dec-mb-cbfdc dec) m))))))
    (+ (term (dec-mba dec)) (* 2 (term (dec-mbb dec))))))

;;; ---- residual() (7.3.5.3)

(defun store-4x4 (dec blk)
  "The levels into the coefficients of the luma 4x4 block BLK."
  (let ((coef (dec-coef dec)) (levels (dec-levels dec)) (o (* 16 blk)))
    (dotimes (k 16)
      (setf (aref coef (+ o (aref *zigzag-4x4* k))) (aref levels k)))))

(defun read-residual (dec kind cbp t8)
  (let ((cabac (dec-cabac-p dec))
         (intra (intra-kind-p kind))
         (mbx (dec-mbx dec)) (mby (dec-mby dec)) (m (dec-mb dec))
         (tc (dec-tc dec)) (levels (dec-levels dec)) (coef (dec-coef dec)))
    ;; luma
    (when (= kind +k-i16+)
      (let ((n (if cabac
                   (cabac-block dec 0 (dc-cbf-inc dec 0 intra) 16)
                   (cavlc-block dec (luma-nc dec (* 4 mbx) (* 4 mby)) 0 16))))
        (when (> n 0) (setf (aref (dec-mb-cbfdc dec) m) (logior 1 (aref (dec-mb-cbfdc dec) m))))
        (dotimes (k 16)
          (setf (aref (dec-dc dec) (aref *zigzag-4x4* k)) (aref levels k)))))
    (dotimes (b8 4)
      (when (logbitp b8 cbp)
        (if (and t8 cabac)
            (let ((n (cabac-block dec 5 nil 64)) (o (* 64 b8)))
              (dotimes (k 64)
                (setf (aref coef (+ o (aref *zigzag-8x8* k))) (aref levels k)))
              (dotimes (i 4)
                (let ((blk (+ (* 4 b8) i)))
                  (setf (aref tc (gblk dec (aref *blk-x* blk) (aref *blk-y* blk))) n))))
            (dotimes (i 4)
              (let* ((blk (+ (* 4 b8) i))
                     (x (aref *blk-x* blk)) (y (aref *blk-y* blk))
                     (gx (+ (* 4 mbx) x)) (gy (+ (* 4 mby) y))
                     (ac (= kind +k-i16+))
                     (n (if cabac
                            (cabac-block dec (if ac 1 2) (luma-cbf-inc dec gx gy intra) (if ac 15 16))
                            (cavlc-block dec (luma-nc dec gx gy) (if ac 1 0) (if ac 15 16)))))
                (when (and ac cabac)
                  ;; the AC levels start at scan position 1
                  (loop for k from 14 downto 0 do (setf (aref levels (1+ k)) (aref levels k)))
                  (setf (aref levels 0) 0))
                (setf (aref tc (gblk dec x y)) n)
                (if t8
                    ;; CAVLC 8x8: the 4x4 blocks interleave
                    (let ((o (* 64 b8)))
                      (dotimes (k 16)
                        (setf (aref coef (+ o (aref *zigzag-8x8* (+ (* 4 k) i)))) (aref levels k))))
                    (store-4x4 dec blk)))))))
    ;; chroma
    (let ((cc (ash cbp -4)))
      (when (> cc 0)
        (dotimes (comp 2)
          (let ((n (if cabac
                       (cabac-block dec 3 (dc-cbf-inc dec (1+ comp) intra) 4)
                       (cavlc-block dec -1 0 4))))
            (when (> n 0)
              (setf (aref (dec-mb-cbfdc dec) m) (logior (ash 1 (1+ comp)) (aref (dec-mb-cbfdc dec) m))))
            (dotimes (k 4)
              (setf (aref (dec-cdc dec) (+ (* 4 comp) k)) (aref levels k))))))
      (when (= cc 2)
        (dotimes (comp 2)
          (dotimes (blk 4)
            (let* ((cx (+ (* 2 mbx) (logand blk 1))) (cy (+ (* 2 mby) (ash blk -1)))
                   (n (if cabac
                          (cabac-block dec 4 (chroma-cbf-inc dec comp cx cy intra) 15)
                          (cavlc-block dec (chroma-nc dec comp cx cy) 1 15))))
              (when cabac
                (loop for k from 14 downto 0 do (setf (aref levels (1+ k)) (aref levels k)))
                (setf (aref levels 0) 0))
              (setf (aref (dec-ctc dec) (cblk dec comp cx cy)) n)
              (let ((o (* 16 (+ (* 4 comp) blk))))
                (dotimes (k 16)
                  (setf (aref (dec-cac dec) (+ o (aref *zigzag-4x4* k))) (aref levels k)))))))))))

;;; ---- motion vectors (8.4.1)

(defun mv-vector (pic list) (if (= list 0) (pic-mv0 pic) (pic-mv1 pic)))
(defun ref-vector (pic list) (if (= list 0) (pic-ref0 pic) (pic-ref1 pic)))
(defun refid-vector (pic list) (if (= list 0) (pic-refid0 pic) (pic-refid1 pic)))

(defun neighbour-motion (dec list x y)
  "The motion of LIST of the 4x4 block at X, Y (4x4 blocks from the
macroblock being decoded, -1 to 4): (values available refIdx mvx mvy)."
  (let ((n (blk-at dec (+ (* 4 (dec-mbx dec)) x) (+ (* 4 (dec-mby dec)) y))))
    (if (< n 0)
        (values nil -1 0 0)
        (let* ((pic (dec-cur dec))
               (ref (aref (ref-vector pic list) n))
               (mv (mv-vector pic list)))
          (if (< ref 0)
              (values t -1 0 0)
              (values t ref (aref mv (* 2 n)) (aref mv (1+ (* 2 n)))))))))

(defun neighbour-c (dec list x y w)
  "The motion of the partition C of the partition at X, Y of width W, or of
D when C is not available (8.4.1.3.2)."
  (let ((cx (+ x w)) (cy (1- y)))
    (if (and (< cx 4) (>= cy 0) (> (blk-index cx cy) (blk-index x y)))
        ;; inside the macroblock and not yet decoded
        (neighbour-motion dec list (1- x) (1- y))
        (multiple-value-bind (avail ref mx my) (neighbour-motion dec list cx cy)
          (if avail
              (values avail ref mx my)
              (neighbour-motion dec list (1- x) (1- y)))))))

(defun mv-pred (dec list ref x y w &optional shape (part 0))
  "mvpLX of the partition at X, Y (4x4 blocks) of width W (8.4.1.3).
SHAPE is :16x8 or :8x16 for those partitions."
  (multiple-value-bind (aa ra ax ay) (neighbour-motion dec list (1- x) y)
    (multiple-value-bind (ba rb bx by) (neighbour-motion dec list x (1- y))
      (multiple-value-bind (ca rc cx cy) (neighbour-c dec list x y w)
        (cond
          ((and (eq shape :16x8) (= part 0) (= rb ref)) (values bx by))
          ((and (eq shape :16x8) (= part 1) (= ra ref)) (values ax ay))
          ((and (eq shape :8x16) (= part 0) (= ra ref)) (values ax ay))
          ((and (eq shape :8x16) (= part 1) (= rc ref)) (values cx cy))
          (t
           (when (and aa (not ba) (not ca))
             (setf rb ra bx ax by ay rc ra cx ax cy ay))
           (let ((matches (+ (if (= ra ref) 1 0) (if (= rb ref) 1 0) (if (= rc ref) 1 0))))
             (cond ((/= matches 1) (values (median3 ax bx cx) (median3 ay by cy)))
                   ((= ra ref) (values ax ay))
                   ((= rb ref) (values bx by))
                   (t (values cx cy))))))))))

(defun fill-blocks (dec x y w h fn)
  "Calls FN with each 4x4 block (of the picture) of the rectangle X, Y, W,
H (4x4 blocks of the macroblock being decoded)."
  (loop for j from y below (+ y h)
        do (loop for i from x below (+ x w)
                 do (funcall fn (gblk dec i j)))))

(defun set-motion (dec list x y w h ref mx my)
  "Sets the reference index REF (-1: the list is not used) and the motion
vector of LIST of a rectangle of 4x4 blocks."
  (let* ((pic (dec-cur dec))
         (refs (ref-vector pic list)) (ids (refid-vector pic list)) (mvs (mv-vector pic list))
         (id (if (< ref 0)
                 -1
                 (let ((p (and (< ref (length (aref (sh-lists (dec-sh dec)) list)))
                               (aref (aref (sh-lists (dec-sh dec)) list) ref))))
                   (if p (pic-id p) (h264-fail "a reference picture is missing"))))))
    (fill-blocks dec x y w h
                 (lambda (n)
                   (setf (aref refs n) ref (aref ids n) id
                         (aref mvs (* 2 n)) (if (< ref 0) 0 mx)
                         (aref mvs (1+ (* 2 n))) (if (< ref 0) 0 my))))))

(defun set-mvd (dec list x y w h mx my)
  (let ((mvd (dec-mvd dec)) (ax (min 64 (abs mx))) (ay (min 64 (abs my))))
    (fill-blocks dec x y w h
                 (lambda (n)
                   (setf (aref mvd (+ (* 4 n) (* 2 list))) ax
                         (aref mvd (+ (* 4 n) (* 2 list) 1)) ay)))))

(defun p-skip-motion (dec)
  "The motion of P_Skip (8.4.1.1)."
  (multiple-value-bind (aa ra ax ay) (neighbour-motion dec 0 -1 0)
    (multiple-value-bind (ba rb bx by) (neighbour-motion dec 0 0 -1)
      (if (or (not aa) (not ba)
              (and (= ra 0) (= ax 0) (= ay 0))
              (and (= rb 0) (= bx 0) (= by 0)))
          (set-motion dec 0 0 0 4 4 0 0 0)
          (multiple-value-bind (mx my) (mv-pred dec 0 0 0 0 4)
            (set-motion dec 0 0 0 4 4 0 mx my))))))

(defun col-motion (dec x y)
  "The motion of the co-located 4x4 block of the 4x4 block X, Y of the
macroblock (8.4.1.2.1): (values mvx mvy refIdxCol id-of-its-reference)."
  (let* ((col (aref (aref (sh-lists (dec-sh dec)) 1) 0))
         (sps (sh-sps (dec-sh dec)))
         (cx (if (sps-direct-8x8 sps) (if (< x 2) 0 3) x))
         (cy (if (sps-direct-8x8 sps) (if (< y 2) 0 3) y))
         (n (gblk dec cx cy)))
    (cond ((/= 0 (aref (pic-intra col) (dec-mb dec))) (values 0 0 -1 -1))
          ((>= (aref (pic-ref0 col) n) 0)
           (values (aref (pic-mv0 col) (* 2 n)) (aref (pic-mv0 col) (1+ (* 2 n)))
                   (aref (pic-ref0 col) n) (aref (pic-refid0 col) n)))
          (t
           (values (aref (pic-mv1 col) (* 2 n)) (aref (pic-mv1 col) (1+ (* 2 n)))
                   (aref (pic-ref1 col) n) (aref (pic-refid1 col) n))))))

(defun min-positive (a b)
  (if (and (>= a 0) (>= b 0)) (min a b) (max a b)))

(defun spatial-direct (dec mask)
  "The spatial direct prediction (8.4.1.2.2) of the 8x8 blocks in MASK."
  (let ((refs (make-array 2)) (mvs (make-array 4)) (zero nil)
        (col (aref (aref (sh-lists (dec-sh dec)) 1) 0)))
    (dotimes (l 2)
      (multiple-value-bind (aa ra) (neighbour-motion dec l -1 0)
        (declare (ignore aa))
        (multiple-value-bind (ba rb) (neighbour-motion dec l 0 -1)
          (declare (ignore ba))
          (multiple-value-bind (ca rc) (neighbour-c dec l 0 0 4)
            (declare (ignore ca))
            (setf (aref refs l) (min-positive ra (min-positive rb rc)))))))
    (when (and (< (aref refs 0) 0) (< (aref refs 1) 0))
      (setf (aref refs 0) 0 (aref refs 1) 0 zero t))
    (dotimes (l 2)
      (if (and (not zero) (>= (aref refs l) 0))
          (multiple-value-bind (mx my) (mv-pred dec l (aref refs l) 0 0 4)
            (setf (aref mvs (* 2 l)) mx (aref mvs (1+ (* 2 l))) my))
          (setf (aref mvs (* 2 l)) 0 (aref mvs (1+ (* 2 l))) 0)))
    (dotimes (b8 4)
      (when (logbitp b8 mask)
        (dotimes (i 4)
          (let ((x (+ (* 2 (logand b8 1)) (logand i 1)))
                (y (+ (* 2 (ash b8 -1)) (ash i -1))))
            (multiple-value-bind (cmx cmy cref) (col-motion dec x y)
              (let ((col-zero (and (eq (pic-ref col) :short) (= cref 0)
                                   (<= -1 cmx 1) (<= -1 cmy 1))))
                (dotimes (l 2)
                  (let ((ref (aref refs l)))
                    (if (or zero (< ref 0) (and (= ref 0) col-zero))
                        (set-motion dec l x y 1 1 ref 0 0)
                        (set-motion dec l x y 1 1 ref (aref mvs (* 2 l)) (aref mvs (1+ (* 2 l)))))))))))))))

(defun temporal-direct (dec mask)
  "The temporal direct prediction (8.4.1.2.3) of the 8x8 blocks in MASK."
  (let* ((sh (dec-sh dec))
         (list0 (aref (sh-lists sh) 0))
         (pic1 (aref (aref (sh-lists sh) 1) 0))
         (cur-poc (pic-poc (dec-cur dec))))
    (dotimes (b8 4)
      (when (logbitp b8 mask)
        (dotimes (i 4)
          (let ((x (+ (* 2 (logand b8 1)) (logand i 1)))
                (y (+ (* 2 (ash b8 -1)) (ash i -1))))
            (multiple-value-bind (cmx cmy cref cid) (col-motion dec x y)
              (let* ((ref0 (if (< cref 0)
                               0
                               (or (position-if (lambda (p) (and p (= (pic-id p) cid))) list0) 0)))
                     (pic0 (aref list0 ref0)))
                (unless pic0 (h264-fail "a reference picture is missing"))
                (let ((td (clip3 -128 127 (- (pic-poc pic1) (pic-poc pic0)))))
                  (if (or (eq (pic-ref pic0) :long) (zerop td))
                      (progn
                        (set-motion dec 0 x y 1 1 ref0 cmx cmy)
                        (set-motion dec 1 x y 1 1 0 0 0))
                      (let* ((tb (clip3 -128 127 (- cur-poc (pic-poc pic0))))
                             (tx (c-div (+ 16384 (abs (c-div td 2))) td))
                             (dsf (clip3 -1024 1023 (ash (+ (* tb tx) 32) -6)))
                             (mx (ash (+ (* dsf cmx) 128) -8))
                             (my (ash (+ (* dsf cmy) 128) -8)))
                        (set-motion dec 0 x y 1 1 ref0 mx my)
                        (set-motion dec 1 x y 1 1 0 (- mx cmx) (- my cmy)))))))))))))

(defun direct-motion (dec mask)
  (setf (aref (dec-mb-direct8 dec) (dec-mb dec))
        (logior mask (aref (dec-mb-direct8 dec) (dec-mb dec))))
  (if (sh-direct-spatial (dec-sh dec))
      (spatial-direct dec mask)
      (temporal-direct dec mask)))

;;; ---- macroblock_layer() (7.3.5)

(defun start-mb (dec)
  "Makes the macroblock at MBX, MBY of the decoder the one being decoded."
  (let* ((mbx (dec-mbx dec)) (mby (dec-mby dec))
         (m (+ mbx (* mby (dec-mbw dec))))
         (pic (dec-cur dec)))
    (setf (dec-mb dec) m
          (aref (dec-mb-slice dec) m) (dec-slice-num dec)
          (dec-mba dec) (mb-at dec (1- mbx) mby)
          (dec-mbb dec) (mb-at dec mbx (1- mby))
          (dec-mbc dec) (mb-at dec (1+ mbx) (1- mby))
          (dec-mbd dec) (mb-at dec (1- mbx) (1- mby))
          (aref (dec-mb-cbp dec) m) 0
          (aref (dec-mb-t8 dec) m) 0
          (aref (dec-mb-cmode dec) m) 0
          (aref (dec-mb-cbfdc dec) m) 0
          (aref (dec-mb-direct8 dec) m) 0
          (aref (pic-intra pic) m) 0)
    (fill-blocks dec 0 0 4 4
                 (lambda (n)
                   (setf (aref (dec-tc dec) n) 0
                         (aref (dec-i4mode dec) n) 2
                         (aref (pic-ref0 pic) n) -1 (aref (pic-ref1 pic) n) -1
                         (aref (pic-refid0 pic) n) -1 (aref (pic-refid1 pic) n) -1)
                   (dotimes (k 4) (setf (aref (dec-mvd dec) (+ (* 4 n) k)) 0))
                   (dotimes (k 2)
                     (setf (aref (pic-mv0 pic) (+ (* 2 n) k)) 0
                           (aref (pic-mv1 pic) (+ (* 2 n) k)) 0))))
    (dotimes (comp 2)
      (dotimes (blk 4)
        (setf (aref (dec-ctc dec) (cblk dec comp (+ (* 2 mbx) (logand blk 1)) (+ (* 2 mby) (ash blk -1))))
              0)))
    (fill (dec-coef dec) 0) (fill (dec-dc dec) 0) (fill (dec-cdc dec) 0) (fill (dec-cac dec) 0)))

(defun skip-mb (dec)
  "A P_Skip or B_Skip macroblock."
  (let ((m (dec-mb dec)))
    (setf (aref (dec-mb-qp dec) m) (dec-qp dec)
          (dec-last-qp-delta dec) 0)
    (if (= (sh-type (dec-sh dec)) +p+)
        (progn (setf (aref (dec-mb-kind dec) m) +k-pskip+)
               (p-skip-motion dec))
        (progn (setf (aref (dec-mb-kind dec) m) +k-bskip+)
               (direct-motion dec 15)))
    (predict-inter dec)))

(defun read-mb-type (dec)
  (let ((type (sh-type (dec-sh dec))))
    (if (dec-cabac-p dec)
        (cabac-mb-type dec)
        (read-ue-max (dec-bits dec) (cond ((= type +i+) 25) ((= type +p+) 30) (t 48)) "mb_type"))))

(defun decode-mb (dec)
  (let* ((type (sh-type (dec-sh dec)))
         (mb-type (read-mb-type dec))
         (intra-base (cond ((= type +i+) 0) ((= type +p+) 5) (t 23))))
    (if (>= mb-type intra-base)
        (decode-intra-mb dec (- mb-type intra-base))
        (decode-inter-mb dec mb-type))))

(defun read-cbp (dec intra)
  (if (dec-cabac-p dec)
      (cabac-cbp dec)
      (aref (if intra *golomb-to-intra-cbp* *golomb-to-inter-cbp*)
            (read-ue-max (dec-bits dec) 47 "coded_block_pattern"))))

(defun read-qp-and-residual (dec kind cbp t8)
  "mb_qp_delta and residual() when there are coefficients."
  (let ((m (dec-mb dec)))
    (if (or (> cbp 0) (= kind +k-i16+))
        (let ((delta (read-qp-delta dec)))
          (setf (dec-last-qp-delta dec) delta
                (dec-qp dec) (mod (+ (dec-qp dec) delta 52) 52)
                (aref (dec-mb-qp dec) m) (dec-qp dec))
          (read-residual dec kind cbp t8))
        (setf (dec-last-qp-delta dec) 0
              (aref (dec-mb-qp dec) m) (dec-qp dec)))))

(defun predicted-intra-mode (dec x y)
  "predIntra4x4PredMode / predIntra8x8PredMode of the block whose first
4x4 block is X, Y (8.3.1.1, 8.3.2.1)."
  (let* ((gx (+ (* 4 (dec-mbx dec)) x)) (gy (+ (* 4 (dec-mby dec)) y))
         (a (blk-at dec (1- gx) gy)) (b (blk-at dec gx (1- gy)))
         (constrained (pps-constrained-intra (sh-pps (dec-sh dec)))))
    (flet ((mode (n)
             (let ((k (kind dec (blk-mb dec n))))
               (cond ((and constrained (not (intra-kind-p k))) nil)
                     ((= k +k-inxn+) (aref (dec-i4mode dec) n))
                     (t 2)))))
      (if (or (< a 0) (< b 0))
          2
          (let ((ma (mode a)) (mb (mode b)))
            (if (and ma mb) (min ma mb) 2))))))

(defun read-intra-mode (dec x y)
  (let* ((pred (predicted-intra-mode dec x y))
         (cabac (dec-cabac-p dec))
         (flag (if cabac (decision dec 68) (read-bit (dec-bits dec)))))
    (if (= flag 1)
        pred
        (let ((rem (if cabac
                       (+ (decision dec 69) (* 2 (decision dec 69)) (* 4 (decision dec 69)))
                       (read-bits (dec-bits dec) 3))))
          (if (< rem pred) rem (1+ rem))))))

(defun decode-pcm (dec)
  (let* ((b (dec-bits dec)) (m (dec-mb dec)) (pic (dec-cur dec))
         (w (* 16 (dec-mbw dec))) (cw (ash w -1))
         (x0 (* 16 (dec-mbx dec))) (y0 (* 16 (dec-mby dec))))
    (loop until (byte-aligned-p b) do (read-bit b))
    (dotimes (y 16)
      (dotimes (x 16)
        (setf (aref (pic-y pic) (+ x0 x (* (+ y0 y) w))) (read-bits b 8))))
    (dolist (plane (list (pic-u pic) (pic-v pic)))
      (dotimes (y 8)
        (dotimes (x 8)
          (setf (aref plane (+ (ash x0 -1) x (* (+ (ash y0 -1) y) cw))) (read-bits b 8)))))
    (setf (aref (dec-mb-kind dec) m) +k-pcm+
          (aref (dec-mb-qp dec) m) 0             ; the deblocking filter takes 0 (8.7.2.2)
          (aref (dec-mb-cbp dec) m) #x2F
          (aref (pic-intra pic) m) 1
          (dec-last-qp-delta dec) 0)
    (fill-blocks dec 0 0 4 4 (lambda (n) (setf (aref (dec-tc dec) n) 16)))
    (dotimes (comp 2)
      (dotimes (blk 4)
        (setf (aref (dec-ctc dec) (cblk dec comp (+ (* 2 (dec-mbx dec)) (logand blk 1))
                                        (+ (* 2 (dec-mby dec)) (ash blk -1))))
              16)))
    (when (dec-cabac-p dec) (cabac-engine-start dec))))

(defun decode-intra-mb (dec it)
  "An intra macroblock of the mb_type IT of I slices (Table 7-11)."
  (when (= it 25) (return-from decode-intra-mb (decode-pcm dec)))
  (let* ((m (dec-mb dec)) (pps (sh-pps (dec-sh dec)))
         (kind (if (= it 0) +k-inxn+ +k-i16+))
         (t8 (and (= it 0) (pps-transform-8x8 pps) (read-t8 dec))))
    (setf (aref (dec-mb-kind dec) m) kind
          (aref (pic-intra (dec-cur dec)) m) 1
          (aref (dec-mb-t8 dec) m) (if t8 1 0))
    (when (= it 0)
      (if t8
          (dotimes (b8 4)
            (let* ((x (* 2 (logand b8 1))) (y (* 2 (ash b8 -1)))
                   (mode (read-intra-mode dec x y)))
              (fill-blocks dec x y 2 2 (lambda (n) (setf (aref (dec-i4mode dec) n) mode)))))
          (dotimes (blk 16)
            (let ((x (aref *blk-x* blk)) (y (aref *blk-y* blk)))
              (setf (aref (dec-i4mode dec) (gblk dec x y)) (read-intra-mode dec x y))))))
    (setf (aref (dec-mb-cmode dec) m)
          (if (dec-cabac-p dec)
              (cabac-chroma-mode dec)
              (read-ue-max (dec-bits dec) 3 "intra_chroma_pred_mode")))
    (let ((cbp (if (= it 0)
                   (read-cbp dec t)
                   (logior (if (>= it 13) 15 0) (ash (mod (floor (1- it) 4) 3) 4)))))
      (setf (aref (dec-mb-cbp dec) m) cbp)
      (read-qp-and-residual dec kind cbp t8)
      (reconstruct-intra dec kind t8 (if (= it 0) 0 (mod (1- it) 4))))))

;; The partitions of the mb_type of B slices 1 to 21: the shape (0 16x16,
;; 1 16x8, 2 8x16) and the lists of each partition (1 L0, 2 L1, 3 both).
(defparameter *b-partitions*
  #((0 1) (0 2) (0 3)
    (1 1 1) (2 1 1) (1 2 2) (2 2 2) (1 1 2) (2 1 2) (1 2 1) (2 2 1)
    (1 1 3) (2 1 3) (1 2 3) (2 2 3) (1 3 1) (2 3 1) (1 3 2) (2 3 2) (1 3 3) (2 3 3)))

;; sub_mb_type of B slices 0 to 12: the shape (0 8x8, 1 8x4, 2 4x8, 3 4x4)
;; and the lists; direct is NIL.
(defparameter *b-sub-types*
  #(nil (0 1) (0 2) (0 3) (1 1) (2 1) (1 2) (2 2) (1 3) (2 3) (3 1) (3 2) (3 3)))

(defun sub-rects (shape)
  "The sub-macroblock partitions of SHAPE as (x y w h) in 4x4 blocks."
  (case shape
    (0 '((0 0 2 2)))
    (1 '((0 0 2 1) (0 1 2 1)))
    (2 '((0 0 1 2) (1 0 1 2)))
    (t '((0 0 1 1) (1 0 1 1) (0 1 1 1) (1 1 1 1)))))

(defun read-ref-checked (dec list x y)
  (let ((ref (read-ref dec list x y)))
    (unless (< ref (aref (sh-num-ref (dec-sh dec)) list))
      (h264-fail "ref_idx is out of range"))
    ref))

(defun decode-inter-mb (dec mb-type)
  (let* ((sh (dec-sh dec)) (m (dec-mb dec))
         (b-slice (= (sh-type sh) +b+))
         (sps (sh-sps sh)) (pps (sh-pps sh))
         (num-ref (sh-num-ref sh))
         (kind +k-inter+)
         (small nil))                   ; a partition smaller than 8x8
    (cond
      ((and b-slice (= mb-type 0))
       (setf kind +k-direct+
             (aref (dec-mb-kind dec) m) kind)
       (direct-motion dec 15)
       (unless (sps-direct-8x8 sps) (setf small t)))
      ((if b-slice (= mb-type 22) (>= mb-type 3))
       ;; 8x8 partitions
       (setf (aref (dec-mb-kind dec) m) kind)
       (let ((subs (make-array 4)) (direct 0) (ref0-only (and (not b-slice) (= mb-type 4))))
         (dotimes (i 4)
           (let ((st (if (dec-cabac-p dec)
                         (cabac-sub-type dec)
                         (read-ue-max (dec-bits dec) (if b-slice 12 3) "sub_mb_type"))))
             (setf (aref subs i) (if b-slice (aref *b-sub-types* st) (list st 1)))
             (unless (aref subs i) (setf direct (logior direct (ash 1 i))))))
         (when (> direct 0)
           (direct-motion dec direct)
           (unless (sps-direct-8x8 sps) (setf small t)))
         (dotimes (list 2)
           (dotimes (i 4)
             (let ((sub (aref subs i)) (x (* 2 (logand i 1))) (y (* 2 (ash i -1))))
               (when sub
                 (if (logbitp list (second sub))
                     (set-motion dec list x y 2 2
                                 (if (and (> (aref num-ref list) 1) (not ref0-only))
                                     (read-ref-checked dec list x y)
                                     0)
                                 0 0)
                     (set-motion dec list x y 2 2 -1 0 0))))))
         (dotimes (list 2)
           (dotimes (i 4)
             (let ((sub (aref subs i)) (x8 (* 2 (logand i 1))) (y8 (* 2 (ash i -1))))
               (when (and sub (logbitp list (second sub)))
                 (when (> (first sub) 0) (setf small t))
                 (let ((ref (aref (ref-vector (dec-cur dec) list) (gblk dec x8 y8))))
                   (dolist (r (sub-rects (first sub)))
                     (destructuring-bind (sx sy w h) r
                       (let ((x (+ x8 sx)) (y (+ y8 sy)))
                         (multiple-value-bind (dx dy) (read-mvd dec list x y)
                           (set-mvd dec list x y w h dx dy)
                           (multiple-value-bind (px py) (mv-pred dec list ref x y w)
                             (set-motion dec list x y w h ref (+ px dx) (+ py dy))))))))))))))
      (t
       (setf (aref (dec-mb-kind dec) m) kind)
       (destructuring-bind (shape &rest lists)
           (if b-slice (aref *b-partitions* (1- mb-type)) (list mb-type 1 1))
         (let ((rects (case shape
                        (0 '((0 0 4 4)))
                        (1 '((0 0 4 2) (0 2 4 2)))
                        (t '((0 0 2 4) (2 0 2 4)))))
               (hint (case shape (1 :16x8) (2 :8x16))))
           (when (= shape 0) (setf lists (list (first lists))))
           (dotimes (list 2)
             (loop for r in rects for l in lists
                   do (destructuring-bind (x y w h) r
                        (set-motion dec list x y w h
                                    (if (logbitp list l)
                                        (if (> (aref num-ref list) 1) (read-ref-checked dec list x y) 0)
                                        -1)
                                    0 0))))
           (dotimes (list 2)
             (loop for r in rects for l in lists for part from 0
                   do (when (logbitp list l)
                        (destructuring-bind (x y w h) r
                          (let ((ref (aref (ref-vector (dec-cur dec) list) (gblk dec x y))))
                            (multiple-value-bind (dx dy) (read-mvd dec list x y)
                              (set-mvd dec list x y w h dx dy)
                              (multiple-value-bind (px py) (mv-pred dec list ref x y w hint part)
                                (set-motion dec list x y w h ref (+ px dx) (+ py dy)))))))))))))
    (let* ((cbp (read-cbp dec nil))
           (t8 (and (> (logand cbp 15) 0) (pps-transform-8x8 pps) (not small)
                    (read-t8 dec))))
      (setf (aref (dec-mb-cbp dec) m) cbp
            (aref (dec-mb-t8 dec) m) (if t8 1 0))
      (read-qp-and-residual dec kind cbp t8)
      (predict-inter dec)
      (add-inter-residual dec t8))))

;;; ---- dequantisation and the inverse transforms (8.5.6 to 8.5.13)

(defparameter *chroma-qp*
  (let ((v (make-fixnums 52)))
    (dotimes (i 30) (setf (aref v i) i))
    (loop for i from 30 for q in '(29 30 31 32 32 33 34 34 35 35 36 36 37 37 37 38 38 38 39 39 39 39)
          do (setf (aref v i) q))
    v)
  "QPc by qPI (Table 8-15).")

(defun chroma-qp (qp offset)
  (aref *chroma-qp* (clip3 0 51 (+ qp offset))))

(defun idct4-add (d plane stride px py)
  "The inverse 4x4 transform of the scaled coefficients D (raster), added
to the samples of PLANE at PX, PY."
  (declare (type fixnum-vector d) (type octets plane) (type fixnum stride px py))
  (dotimes (i 4)
    (let* ((o (* 4 i))
           (d0 (aref d o)) (d1 (aref d (+ o 1))) (d2 (aref d (+ o 2))) (d3 (aref d (+ o 3)))
           (e (+ d0 d2)) (f (- d0 d2))
           (g (- (ash d1 -1) d3)) (h (+ d1 (ash d3 -1))))
      (declare (type fixnum d0 d1 d2 d3 e f g h))
      (setf (aref d o) (+ e h) (aref d (+ o 1)) (+ f g)
            (aref d (+ o 2)) (- f g) (aref d (+ o 3)) (- e h))))
  (dotimes (j 4)
    (let* ((d0 (aref d j)) (d1 (aref d (+ j 4))) (d2 (aref d (+ j 8))) (d3 (aref d (+ j 12)))
           (e (+ d0 d2)) (f (- d0 d2))
           (g (- (ash d1 -1) d3)) (h (+ d1 (ash d3 -1)))
           (p (+ px j (* py stride))))
      (declare (type fixnum d0 d1 d2 d3 e f g h p))
      (flet ((put (k v)
               (let ((q (+ p (* k stride))))
                 (setf (aref plane q) (clip1 (+ (aref plane q) (ash (+ v 32) -6)))))))
        (put 0 (+ e h)) (put 1 (+ f g)) (put 2 (- f g)) (put 3 (- e h))))))

(defun idct8-row (d o step)
  "The 1-D inverse 8x8 transform of D at O, O + STEP, ... in place."
  (declare (type fixnum-vector d) (type fixnum o step))
  (macrolet ((at (k) `(aref d (+ o (* ,k step)))))
    (let* ((d0 (at 0)) (d1 (at 1)) (d2 (at 2)) (d3 (at 3))
           (d4 (at 4)) (d5 (at 5)) (d6 (at 6)) (d7 (at 7))
           (a0 (+ d0 d4)) (a4 (- d0 d4))
           (a2 (- (ash d2 -1) d6)) (a6 (+ d2 (ash d6 -1)))
           (b0 (+ a0 a6)) (b2 (+ a4 a2)) (b4 (- a4 a2)) (b6 (- a0 a6))
           (a1 (- (+ (- d3) d5) d7 (ash d7 -1)))
           (a3 (- (+ d1 d7) d3 (ash d3 -1)))
           (a5 (+ (- d7 d1) d5 (ash d5 -1)))
           (a7 (+ d3 d5 d1 (ash d1 -1)))
           (b1 (+ a1 (ash a7 -2))) (b7 (- a7 (ash a1 -2)))
           (b3 (+ a3 (ash a5 -2))) (b5 (- (ash a3 -2) a5)))
      (declare (type fixnum d0 d1 d2 d3 d4 d5 d6 d7 a0 a1 a2 a3 a4 a5 a6 a7
                     b0 b1 b2 b3 b4 b5 b6 b7))
      (setf (at 0) (+ b0 b7) (at 1) (+ b2 b5) (at 2) (+ b4 b3) (at 3) (+ b6 b1)
            (at 4) (- b6 b1) (at 5) (- b4 b3) (at 6) (- b2 b5) (at 7) (- b0 b7)))))

(defun idct8-add (d plane stride px py)
  (declare (type fixnum-vector d) (type octets plane) (type fixnum stride px py))
  (dotimes (i 8) (idct8-row d (* 8 i) 1))
  (dotimes (j 8) (idct8-row d j 8))
  (dotimes (i 8)
    (dotimes (j 8)
      (let ((q (+ px j (* (+ py i) stride))))
        (setf (aref plane q) (clip1 (+ (aref plane q) (ash (+ (aref d (+ j (* 8 i))) 32) -6))))))))

(defun dequant4 (src o dst scale qp from)
  "Scales the 16 coefficients of SRC at O into DST (8.5.12.1), from the
position FROM (1 for the AC of blocks with a separate DC)."
  (declare (type fixnum-vector src dst scale) (type fixnum o qp from))
  (let ((m (* 16 (mod qp 6))) (e (floor qp 6)))
    (loop for i from from below 16
          do (let ((c (aref src (+ o i))))
               (setf (aref dst i)
                     (cond ((zerop c) 0)
                           ((>= qp 24) (ash (* c (aref scale (+ m i))) (- e 4)))
                           (t (ash (+ (* c (aref scale (+ m i))) (ash 1 (- 3 e))) (- e 4)))))))))

(defun dequant8 (src o dst scale qp)
  (declare (type fixnum-vector src dst scale) (type fixnum o qp))
  (let ((m (* 64 (mod qp 6))) (e (floor qp 6)))
    (dotimes (i 64)
      (let ((c (aref src (+ o i))))
        (setf (aref dst i)
              (cond ((zerop c) 0)
                    ((>= qp 36) (ash (* c (aref scale (+ m i))) (- e 6)))
                    (t (ash (+ (* c (aref scale (+ m i))) (ash 1 (- 5 e))) (- e 6)))))))))

(defun all-zero-p (v o n)
  (loop for i from o below (+ o n) always (zerop (aref v i))))

(defun luma-dc (dec scale qp)
  "The Intra16x16 DC: the inverse Hadamard transform and the scaling (8.5.10)."
  (let ((c (dec-dc dec)) (f (make-fixnums 16)))
    (dotimes (i 4)                      ; rows
      (let* ((o (* 4 i)) (c0 (aref c o)) (c1 (aref c (+ o 1))) (c2 (aref c (+ o 2))) (c3 (aref c (+ o 3))))
        (setf (aref f o) (+ c0 c1 c2 c3) (aref f (+ o 1)) (- (+ c0 c1) c2 c3)
              (aref f (+ o 2)) (+ (- c0 c1 c2) c3) (aref f (+ o 3)) (+ (- c0 c1) c2 (- c3)))))
    (dotimes (j 4)                      ; columns
      (let ((c0 (aref f j)) (c1 (aref f (+ j 4))) (c2 (aref f (+ j 8))) (c3 (aref f (+ j 12))))
        (setf (aref f j) (+ c0 c1 c2 c3) (aref f (+ j 4)) (- (+ c0 c1) c2 c3)
              (aref f (+ j 8)) (+ (- c0 c1 c2) c3) (aref f (+ j 12)) (+ (- c0 c1) c2 (- c3)))))
    (let ((ls (aref scale (* 16 (mod qp 6)))) (e (floor qp 6)))
      (dotimes (i 16)
        (setf (aref c i)
              (if (>= qp 36)
                  (ash (* (aref f i) ls) (- e 6))
                  (ash (+ (* (aref f i) ls) (ash 1 (- 5 e))) (- e 6))))))))

(defun luma-residual-4x4 (dec blk intra i16 qp)
  "Adds the residual of the luma 4x4 block BLK of the macroblock."
  (let ((coef (dec-coef dec)) (o (* 16 blk))
         (pic (dec-cur dec)) (stride (* 16 (dec-mbw dec)))
         (px (+ (* 16 (dec-mbx dec)) (* 4 (aref *blk-x* blk))))
         (py (+ (* 16 (dec-mby dec)) (* 4 (aref *blk-y* blk))))
         (dc (if i16 (aref (dec-dc dec) (+ (aref *blk-x* blk) (* 4 (aref *blk-y* blk)))) 0)))
    (unless (and (all-zero-p coef (+ o (if i16 1 0)) (if i16 15 16)) (zerop dc))
      (let ((d (make-fixnums 16)))
        (dequant4 coef o d (aref (pps-dequant4 (sh-pps (dec-sh dec))) (if intra 0 3)) qp (if i16 1 0))
        (when i16 (setf (aref d 0) dc))
        (idct4-add d (pic-y pic) stride px py)))))

(defun luma-residual-8x8 (dec b8 intra qp)
  (let ((coef (dec-coef dec)) (o (* 64 b8)))
    (unless (all-zero-p coef o 64)
      (let ((d (make-fixnums 64)))
        (dequant8 coef o d (aref (pps-dequant8 (sh-pps (dec-sh dec))) (if intra 0 1)) qp)
        (idct8-add d (pic-y (dec-cur dec)) (* 16 (dec-mbw dec))
                   (+ (* 16 (dec-mbx dec)) (* 8 (logand b8 1)))
                   (+ (* 16 (dec-mby dec)) (* 8 (ash b8 -1))))))))

(defun chroma-residual (dec intra)
  (let ((pps (sh-pps (dec-sh dec))) (pic (dec-cur dec))
         (stride (* 8 (dec-mbw dec))) (qp (dec-qp dec)))
    (dotimes (comp 2)
      (let* ((qpc (chroma-qp qp (if (= comp 0) (pps-chroma-qp-offset pps) (pps-chroma-qp-offset2 pps))))
             (scale (aref (pps-dequant4 pps) (+ (if intra 1 4) comp)))
             (cdc (dec-cdc dec)) (o (* 4 comp))
             (c0 (aref cdc o)) (c1 (aref cdc (+ o 1))) (c2 (aref cdc (+ o 2))) (c3 (aref cdc (+ o 3)))
             (f (vector (+ c0 c1 c2 c3) (- (+ c0 c2) c1 c3) (- (+ c0 c1) c2 c3) (+ (- c0 c1 c2) c3)))
             (ls (aref scale (* 16 (mod qpc 6))))
             (plane (if (= comp 0) (pic-u pic) (pic-v pic))))
        (dotimes (blk 4)
          (let ((dc (ash (ash (* (aref f blk) ls) (floor qpc 6)) -5))
                (ao (* 16 (+ o blk))))
            (unless (and (zerop dc) (all-zero-p (dec-cac dec) (1+ ao) 15))
              (let ((d (make-fixnums 16)))
                (dequant4 (dec-cac dec) ao d scale qpc 1)
                (setf (aref d 0) dc)
                (idct4-add d plane stride
                           (+ (* 8 (dec-mbx dec)) (* 4 (logand blk 1)))
                           (+ (* 8 (dec-mby dec)) (* 4 (ash blk -1))))))))))))

;;; ---- intra prediction (8.3)

(defun intra-mb-p (dec m)
  "Whether the samples of the macroblock M may be used for intra prediction."
  (and (>= m 0)
       (or (not (pps-constrained-intra (sh-pps (dec-sh dec))))
           (intra-kind-p (kind dec m)))))

(defun pred-nxn (plane stride px py n mode top-p left-p tl-p tr-p)
  "Intra_4x4 (N 4) or Intra_8x8 (N 8) prediction of the block at PX, PY
with the mode MODE into PLANE; TOP-P and so on say which neighbouring
samples are available."
  (let ((top (make-fixnums (* 2 n))) (left (make-fixnums n)) (q 0))
    (when top-p
      (dotimes (i (* 2 n))
        (setf (aref top i)
              (if (or (< i n) tr-p)
                  (aref plane (+ px i (* (1- py) stride)))
                  (aref plane (+ px (1- n) (* (1- py) stride)))))))
    (when left-p
      (dotimes (j n) (setf (aref left j) (aref plane (+ px -1 (* (+ py j) stride))))))
    (when tl-p (setf q (aref plane (+ px -1 (* (1- py) stride)))))
    (when (= n 8)
      ;; the filtering of the reference samples (8.3.2.2.1)
      (let ((ft (copy-seq top)) (fl (copy-seq left)) (fq q))
        (when tl-p
          (setf fq (cond ((and top-p left-p) (ash (+ (aref top 0) (* 2 q) (aref left 0) 2) -2))
                         (top-p (ash (+ (* 3 q) (aref top 0) 2) -2))
                         (left-p (ash (+ (* 3 q) (aref left 0) 2) -2))
                         (t q))))
        (when top-p
          (setf (aref ft 0) (if tl-p
                                (ash (+ q (* 2 (aref top 0)) (aref top 1) 2) -2)
                                (ash (+ (* 3 (aref top 0)) (aref top 1) 2) -2)))
          (loop for i from 1 below 15
                do (setf (aref ft i) (ash (+ (aref top (1- i)) (* 2 (aref top i)) (aref top (1+ i)) 2) -2)))
          (setf (aref ft 15) (ash (+ (aref top 14) (* 3 (aref top 15)) 2) -2)))
        (when left-p
          (setf (aref fl 0) (if tl-p
                                (ash (+ q (* 2 (aref left 0)) (aref left 1) 2) -2)
                                (ash (+ (* 3 (aref left 0)) (aref left 1) 2) -2)))
          (loop for j from 1 below 7
                do (setf (aref fl j) (ash (+ (aref left (1- j)) (* 2 (aref left j)) (aref left (1+ j)) 2) -2)))
          (setf (aref fl 7) (ash (+ (aref left 6) (* 3 (aref left 7)) 2) -2)))
        (setf top ft left fl q fq)))
    (let ((log2n (if (= n 4) 2 3)) (last (1- n)))
      (labels ((p (x y)
                 (cond ((>= y 0) (aref left y))
                       ((>= x 0) (aref top x))
                       (t q)))
               (avg2 (a b) (ash (+ a b 1) -1))
               (avg3 (a b c) (ash (+ a (* 2 b) c 2) -2))
               (value (x y)
                 (case mode
                   (0 (aref top x))
                   (1 (aref left y))
                   (2 (let ((st (loop for i below n sum (aref top i)))
                            (sl (loop for i below n sum (aref left i))))
                        (cond ((and top-p left-p) (ash (+ st sl n) (- (1+ log2n))))
                              (left-p (ash (+ sl (ash n -1)) (- log2n)))
                              (top-p (ash (+ st (ash n -1)) (- log2n)))
                              (t 128))))
                   (3 (if (and (= x last) (= y last))
                          (ash (+ (p (- (* 2 n) 2) -1) (* 3 (p (1- (* 2 n)) -1)) 2) -2)
                          (avg3 (p (+ x y) -1) (p (+ x y 1) -1) (p (+ x y 2) -1))))
                   (4 (cond ((> x y) (avg3 (p (- x y 2) -1) (p (- x y 1) -1) (p (- x y) -1)))
                            ((< x y) (avg3 (p -1 (- y x 2)) (p -1 (- y x 1)) (p -1 (- y x))))
                            (t (avg3 (p 0 -1) (p -1 -1) (p -1 0)))))
                   (5 (let ((z (- (* 2 x) y)) (xs (- x (ash y -1))))
                        (cond ((and (>= z 0) (evenp z)) (avg2 (p (1- xs) -1) (p xs -1)))
                              ((> z 0) (avg3 (p (- xs 2) -1) (p (1- xs) -1) (p xs -1)))
                              ((= z -1) (avg3 (p -1 0) (p -1 -1) (p 0 -1)))
                              (t (let ((k (- y (* 2 x))))
                                   (avg3 (p -1 (- k 1)) (p -1 (- k 2)) (p -1 (- k 3))))))))
                   (6 (let ((z (- (* 2 y) x)) (ys (- y (ash x -1))))
                        (cond ((and (>= z 0) (evenp z)) (avg2 (p -1 (1- ys)) (p -1 ys)))
                              ((> z 0) (avg3 (p -1 (- ys 2)) (p -1 (1- ys)) (p -1 ys)))
                              ((= z -1) (avg3 (p -1 0) (p -1 -1) (p 0 -1)))
                              (t (let ((k (- x (* 2 y))))
                                   (avg3 (p (- k 1) -1) (p (- k 2) -1) (p (- k 3) -1)))))))
                   (7 (let ((xs (+ x (ash y -1))))
                        (if (evenp y)
                            (avg2 (p xs -1) (p (1+ xs) -1))
                            (avg3 (p xs -1) (p (1+ xs) -1) (p (+ xs 2) -1)))))
                   (t (let ((z (+ x (* 2 y))) (ys (+ y (ash x -1))) (lim (- (* 2 n) 3)))
                        (cond ((and (< z lim) (evenp z)) (avg2 (p -1 ys) (p -1 (1+ ys))))
                              ((< z lim) (avg3 (p -1 ys) (p -1 (1+ ys)) (p -1 (+ ys 2))))
                              ((= z lim) (ash (+ (p -1 (- n 2)) (* 3 (p -1 last)) 2) -2))
                              (t (p -1 last))))))))
        (when (and (not top-p) (member mode '(0 3 4 5 6 7)))
          (h264-fail "an intra prediction mode needs samples above"))
        (when (and (not left-p) (member mode '(1 4 5 6 8)))
          (h264-fail "an intra prediction mode needs samples on the left"))
        (when (and (not tl-p) (member mode '(4 5 6)))
          (h264-fail "an intra prediction mode needs the sample above left"))
        (let ((out (make-fixnums (* n n))))
          ;; computed first: the DC and the others read the neighbours only
          (dotimes (y n)
            (dotimes (x n)
              (setf (aref out (+ x (* y n))) (value x y))))
          (dotimes (y n)
            (dotimes (x n)
              (setf (aref plane (+ px x (* (+ py y) stride))) (aref out (+ x (* y n)))))))))))

(defun pred-large (plane stride px py n mode top-p left-p tl-p)
  "Intra_16x16 (N 16) or chroma (N 8) prediction: MODE is 0 vertical, 1
horizontal, 2 DC, 3 plane (the chroma modes are mapped to these)."
  (flet ((top (i) (aref plane (+ px i (* (1- py) stride))))
         (left (j) (aref plane (+ px -1 (* (+ py j) stride))))
         (put (x y v) (setf (aref plane (+ px x (* (+ py y) stride))) v)))
    (case mode
      (0 (unless top-p (h264-fail "vertical prediction needs samples above"))
       (dotimes (y n) (dotimes (x n) (put x y (top x)))))
      (1 (unless left-p (h264-fail "horizontal prediction needs samples on the left"))
       (dotimes (y n) (dotimes (x n) (put x y (left y)))))
      (2 (if (= n 16)
             (let* ((st (if top-p (loop for i below 16 sum (top i)) 0))
                    (sl (if left-p (loop for i below 16 sum (left i)) 0))
                    (v (cond ((and top-p left-p) (ash (+ st sl 16) -5))
                             (left-p (ash (+ sl 8) -4))
                             (top-p (ash (+ st 8) -4))
                             (t 128))))
               (dotimes (y n) (dotimes (x n) (put x y v))))
             ;; chroma: by 4x4 block (8.3.4.1 to 8.3.4.3)
             (dotimes (blk 4)
               (let* ((bx (* 4 (logand blk 1))) (by (* 4 (ash blk -1)))
                      (st (and top-p (loop for i below 4 sum (top (+ bx i)))))
                      (sl (and left-p (loop for j below 4 sum (left (+ by j)))))
                      (v (cond ((or (= blk 0) (= blk 3))
                                (cond ((and st sl) (ash (+ st sl 4) -3))
                                      (sl (ash (+ sl 2) -2))
                                      (st (ash (+ st 2) -2))
                                      (t 128)))
                               ((= blk 1)
                                (cond (st (ash (+ st 2) -2)) (sl (ash (+ sl 2) -2)) (t 128)))
                               (t
                                (cond (sl (ash (+ sl 2) -2)) (st (ash (+ st 2) -2)) (t 128))))))
                 (dotimes (y 4) (dotimes (x 4) (put (+ bx x) (+ by y) v)))))))
      (t (unless (and top-p left-p tl-p) (h264-fail "plane prediction needs the samples around"))
       (let* ((half (ash n -1))
              (corner (aref plane (+ px -1 (* (1- py) stride))))
              (hh (loop for i below half
                        sum (* (1+ i) (- (top (+ half i)) (if (= (- half 2 i) -1) corner (top (- half 2 i)))))))
              (vv (loop for j below half
                        sum (* (1+ j) (- (left (+ half j)) (if (= (- half 2 j) -1) corner (left (- half 2 j)))))))
              (a (* 16 (+ (left (1- n)) (top (1- n)))))
              (k (if (= n 16) 5 34))
              (b (ash (+ (* k hh) 32) -6))
              (c (ash (+ (* k vv) 32) -6)))
         (dotimes (y n)
           (dotimes (x n)
             (put x y (clip1 (ash (+ a (* b (- x (1- half))) (* c (- y (1- half))) 16) -5))))))))))

(defun reconstruct-intra (dec kind t8 i16mode)
  (let* ((pic (dec-cur dec)) (plane (pic-y pic)) (stride (* 16 (dec-mbw dec)))
         (x0 (* 16 (dec-mbx dec))) (y0 (* 16 (dec-mby dec)))
         (a (intra-mb-p dec (dec-mba dec))) (b (intra-mb-p dec (dec-mbb dec)))
         (c (intra-mb-p dec (dec-mbc dec))) (d (intra-mb-p dec (dec-mbd dec)))
         (qp (dec-qp dec)))
    (flet ((avail (x y w)
             ;; the left, top, top-left and top-right samples of the block
             ;; at X, Y (4x4 blocks) of width W
             (values (if (> x 0) t a)
                     (if (> y 0) t b)
                     (cond ((and (> x 0) (> y 0)) t) ((> y 0) a) ((> x 0) b) (t d))
                     (cond ((> y 0) (and (< (+ x w) 4) (< (blk-index (+ x w) (1- y)) (blk-index x y))))
                           ((< (+ x w) 4) b)
                           (t c)))))
      (cond
        ((= kind +k-i16+)
         (pred-large plane stride x0 y0 16 i16mode b a d)
         (luma-dc dec (aref (pps-dequant4 (sh-pps (dec-sh dec))) 0) qp)
         (dotimes (blk 16) (luma-residual-4x4 dec blk t t qp)))
        (t8
         (dotimes (b8 4)
           (let ((x (* 2 (logand b8 1))) (y (* 2 (ash b8 -1))))
             (multiple-value-bind (l tp tl tr) (avail x y 2)
               (pred-nxn plane stride (+ x0 (* 4 x)) (+ y0 (* 4 y)) 8
                         (aref (dec-i4mode dec) (gblk dec x y)) tp l tl tr))
             (luma-residual-8x8 dec b8 t qp))))
        (t
         (dotimes (blk 16)
           (let ((x (aref *blk-x* blk)) (y (aref *blk-y* blk)))
             (multiple-value-bind (l tp tl tr) (avail x y 1)
               (pred-nxn plane stride (+ x0 (* 4 x)) (+ y0 (* 4 y)) 4
                         (aref (dec-i4mode dec) (gblk dec x y)) tp l tl tr))
             (luma-residual-4x4 dec blk t nil qp)))))
      ;; chroma: intra_chroma_pred_mode 0 DC, 1 horizontal, 2 vertical, 3 plane
      (let ((mode (aref #(2 1 0 3) (aref (dec-mb-cmode dec) (dec-mb dec)))))
        (dolist (plane (list (pic-u pic) (pic-v pic)))
          (pred-large plane (ash stride -1) (ash x0 -1) (ash y0 -1) 8 mode b a d)))
      (chroma-residual dec t))))

;;; ---- inter prediction (8.4.2)

(defun luma-mc (src w h bx by mvx mvy bw bh out)
  "The luma prediction (8.4.2.2.1) of the block BW x BH at BX, BY moved by
MVX, MVY (quarter samples) from SRC (W x H) into OUT."
  (declare (type octets src) (type fixnum w h bx by mvx mvy bw bh) (type fixnum-vector out))
  (let ((xf (logand mvx 3)) (yf (logand mvy 3))
        (x0 (+ bx (ash mvx -2))) (y0 (+ by (ash mvy -2)))
        (wm (1- w)) (hm (1- h)))
    (declare (type fixnum xf yf x0 y0 wm hm))
    (labels ((g (x y)
               (declare (type fixnum x y))
               (aref src (+ (clip3 0 wm x) (* w (clip3 0 hm y)))))
             (tap (a b c d e f)
               (declare (type fixnum a b c d e f))
               (+ (- a (* 5 b)) (* 20 c) (* 20 d) (- (* 5 e)) f))
             (b1 (x y) (tap (g (- x 2) y) (g (1- x) y) (g x y) (g (1+ x) y) (g (+ x 2) y) (g (+ x 3) y)))
             (h1 (x y) (tap (g x (- y 2)) (g x (1- y)) (g x y) (g x (1+ y)) (g x (+ y 2)) (g x (+ y 3))))
             (hb (x y) (clip1 (ash (+ (b1 x y) 16) -5)))
             (vh (x y) (clip1 (ash (+ (h1 x y) 16) -5)))
             (jj (x y)
               (clip1 (ash (+ (tap (b1 x (- y 2)) (b1 x (1- y)) (b1 x y)
                                   (b1 x (1+ y)) (b1 x (+ y 2)) (b1 x (+ y 3)))
                              512)
                           -10)))
             (avg (a b) (ash (+ a b 1) -1)))
      (dotimes (j bh)
        (dotimes (i bw)
          (let ((x (+ x0 i)) (y (+ y0 j)))
            (setf (aref out (+ i (* j bw)))
                  (case (+ xf (* 4 yf))
                    (0 (g x y))
                    (1 (avg (g x y) (hb x y)))
                    (2 (hb x y))
                    (3 (avg (g (1+ x) y) (hb x y)))
                    (4 (avg (g x y) (vh x y)))
                    (5 (avg (hb x y) (vh x y)))
                    (6 (avg (hb x y) (jj x y)))
                    (7 (avg (hb x y) (vh (1+ x) y)))
                    (8 (vh x y))
                    (9 (avg (vh x y) (jj x y)))
                    (10 (jj x y))
                    (11 (avg (jj x y) (vh (1+ x) y)))
                    (12 (avg (g x (1+ y)) (vh x y)))
                    (13 (avg (vh x y) (hb x (1+ y))))
                    (14 (avg (jj x y) (hb x (1+ y))))
                    (t (avg (vh (1+ x) y) (hb x (1+ y))))))))))))

(defun chroma-mc (src w h bx by mvx mvy bw bh out)
  "The chroma prediction (8.4.2.2.2); MVX, MVY in eighths of chroma samples."
  (declare (type octets src) (type fixnum w h bx by mvx mvy bw bh) (type fixnum-vector out))
  (let ((xf (logand mvx 7)) (yf (logand mvy 7))
        (x0 (+ bx (ash mvx -3))) (y0 (+ by (ash mvy -3)))
        (wm (1- w)) (hm (1- h)))
    (flet ((g (x y) (aref src (+ (clip3 0 wm x) (* w (clip3 0 hm y))))))
      (dotimes (j bh)
        (dotimes (i bw)
          (let ((x (+ x0 i)) (y (+ y0 j)))
            (setf (aref out (+ i (* j bw)))
                  (ash (+ (* (- 8 xf) (- 8 yf) (g x y)) (* xf (- 8 yf) (g (1+ x) y))
                          (* (- 8 xf) yf (g x (1+ y))) (* xf yf (g (1+ x) (1+ y))) 32)
                       -6))))))))

(defun weight-mode (sh)
  (let ((pps (sh-pps sh)))
    (cond ((and (= (sh-type sh) +p+) (pps-weighted-pred pps)) :explicit)
          ((and (= (sh-type sh) +b+) (= (pps-weighted-bipred pps) 1)) :explicit)
          ((and (= (sh-type sh) +b+) (= (pps-weighted-bipred pps) 2)) :implicit)
          (t nil))))

(defun combine (dst stride px py bw bh p0 p1 mode w0 w1 o0 o1 log2)
  "Writes the prediction from P0 and/or P1 (NIL when the list is not used)
weighted by MODE (8.4.2.3) into DST."
  (dotimes (j bh)
    (dotimes (i bw)
      (let* ((k (+ i (* j bw)))
             (v (cond
                  ((and p0 p1)
                   (if mode
                       (clip1 (+ (ash (+ (* (aref p0 k) w0) (* (aref p1 k) w1) (ash 1 log2)) (- (1+ log2)))
                                 (ash (+ o0 o1 1) -1)))
                       (ash (+ (aref p0 k) (aref p1 k) 1) -1)))
                  (t
                   (let ((p (if p0 (aref p0 k) (aref p1 k)))
                         (w (if p0 w0 w1)) (o (if p0 o0 o1)))
                     (cond ((not (eq mode :explicit)) p)
                           ((>= log2 1) (clip1 (+ (ash (+ (* p w) (ash 1 (1- log2))) (- log2)) o)))
                           (t (clip1 (+ (* p w) o)))))))))
        (setf (aref dst (+ px i (* (+ py j) stride))) v)))))

(defun predict-inter (dec)
  "The inter prediction of the macroblock from its motion, by 4x4 block."
  (let* ((sh (dec-sh dec)) (pic (dec-cur dec))
         (w (* 16 (dec-mbw dec))) (h (* 16 (dec-mbh dec)))
         (cw (ash w -1)) (ch (ash h -1))
         (mode (weight-mode sh))
         (lists (sh-lists sh))
         (l0 (make-fixnums 16)) (l1 (make-fixnums 16))
         (c0 (make-fixnums 4)) (c1 (make-fixnums 4)))
    (dotimes (y 4)
      (dotimes (x 4)
        (let* ((n (gblk dec x y))
               (r0 (aref (pic-ref0 pic) n)) (r1 (aref (pic-ref1 pic) n))
               (px (+ (* 16 (dec-mbx dec)) (* 4 x))) (py (+ (* 16 (dec-mby dec)) (* 4 y))))
          (when (and (< r0 0) (< r1 0)) (h264-fail "an inter block has no motion"))
          (flet ((ref-pic (l r)
                   (or (and (< r (length (aref lists l))) (aref (aref lists l) r))
                       (h264-fail "a reference picture is missing")))
                 (weights (comp)
                   ;; w0 w1 o0 o1 log2WD for the component (0 luma)
                   (case mode
                     (:explicit
                      (let ((v0 (and (>= r0 0) (aref (sh-weights sh) 0)))
                            (v1 (and (>= r1 0) (aref (sh-weights sh) 1))))
                        (values (if v0 (aref v0 (+ (* 6 r0) (* 2 comp))) 0)
                                (if v1 (aref v1 (+ (* 6 r1) (* 2 comp))) 0)
                                (if v0 (aref v0 (+ (* 6 r0) (* 2 comp) 1)) 0)
                                (if v1 (aref v1 (+ (* 6 r1) (* 2 comp) 1)) 0)
                                (if (= comp 0) (sh-luma-log2 sh) (sh-chroma-log2 sh)))))
                     (:implicit
                      (if (and (>= r0 0) (>= r1 0))
                          (let ((w0 (aref (sh-implicit sh) (+ (* 32 r0) r1))))
                            (values w0 (- 64 w0) 0 0 5))
                          (values 1 1 0 0 0)))
                     (t (values 1 1 0 0 0)))))
            (let ((p0 (and (>= r0 0) (ref-pic 0 r0)))
                  (p1 (and (>= r1 0) (ref-pic 1 r1)))
                  (m0x (aref (pic-mv0 pic) (* 2 n))) (m0y (aref (pic-mv0 pic) (1+ (* 2 n))))
                  (m1x (aref (pic-mv1 pic) (* 2 n))) (m1y (aref (pic-mv1 pic) (1+ (* 2 n)))))
              (when p0 (luma-mc (pic-y p0) w h px py m0x m0y 4 4 l0))
              (when p1 (luma-mc (pic-y p1) w h px py m1x m1y 4 4 l1))
              (let ((m (if (and (eq mode :implicit) (not (and p0 p1))) nil mode)))
                (multiple-value-bind (w0 w1 o0 o1 lg) (weights 0)
                  (combine (pic-y pic) w px py 4 4 (and p0 l0) (and p1 l1) m w0 w1 o0 o1 lg))
                (dotimes (comp 2)
                  (flet ((plane (p) (if (= comp 0) (pic-u p) (pic-v p))))
                    (when p0 (chroma-mc (plane p0) cw ch (ash px -1) (ash py -1) m0x m0y 2 2 c0))
                    (when p1 (chroma-mc (plane p1) cw ch (ash px -1) (ash py -1) m1x m1y 2 2 c1))
                    (multiple-value-bind (w0 w1 o0 o1 lg) (weights (1+ comp))
                      (combine (plane pic) cw (ash px -1) (ash py -1) 2 2
                               (and p0 c0) (and p1 c1) m w0 w1 o0 o1 lg))))))))))))

(defun add-inter-residual (dec t8)
  (let ((cbp (aref (dec-mb-cbp dec) (dec-mb dec))) (qp (dec-qp dec)))
    (dotimes (b8 4)
      (when (logbitp b8 cbp)
        (if t8
            (luma-residual-8x8 dec b8 nil qp)
            (dotimes (i 4) (luma-residual-4x4 dec (+ (* 4 b8) i) nil nil qp)))))
    (when (> (ash cbp -4) 0)
      (chroma-residual dec nil))))

;;; ---- the deblocking filter (8.7)

(defun nonzero-p (dec n)
  "Whether the luma 4x4 block N (or its 8x8 block when the macroblock uses
the 8x8 transform) has coefficients."
  (let ((m (blk-mb dec n)) (tc (dec-tc dec)))
    (if (= 1 (aref (dec-mb-t8 dec) m))
        (let* ((w4 (* 4 (dec-mbw dec)))
               (x (logandc2 (mod n w4) 1)) (y (logandc2 (floor n w4) 1))
               (o (+ x (* y w4))))
          (> (+ (aref tc o) (aref tc (1+ o)) (aref tc (+ o w4)) (aref tc (+ o w4 1))) 0))
        (> (aref tc n) 0))))

(defun boundary-strength (dec p q mb-edge)
  "bS (8.7.2.1) of the edge between the 4x4 blocks P and Q."
  (let ((mp (blk-mb dec p)) (mq (blk-mb dec q)) (pic (dec-cur dec)))
    (cond
      ((or (intra-kind-p (kind dec mp)) (intra-kind-p (kind dec mq))) (if mb-edge 4 3))
      ((or (nonzero-p dec p) (nonzero-p dec q)) 2)
      (t
       (let ((a0 (aref (pic-refid0 pic) p)) (a1 (aref (pic-refid1 pic) p))
             (b0 (aref (pic-refid0 pic) q)) (b1 (aref (pic-refid1 pic) q))
             (mv0 (pic-mv0 pic)) (mv1 (pic-mv1 pic)))
         (labels ((far (va i vb k)
                    (or (>= (abs (- (aref va (* 2 i)) (aref vb (* 2 k)))) 4)
                        (>= (abs (- (aref va (1+ (* 2 i))) (aref vb (1+ (* 2 k))))) 4))))
           (cond
             ((/= (+ (if (>= a0 0) 1 0) (if (>= a1 0) 1 0))
                  (+ (if (>= b0 0) 1 0) (if (>= b1 0) 1 0)))
              1)
             ((not (or (and (= a0 b0) (= a1 b1)) (and (= a0 b1) (= a1 b0)))) 1)
             ((< a1 0)                  ; one vector each: in l0, or in l1
              (if (if (>= b0 0) (far mv0 p mv0 q) (far mv0 p mv1 q)) 1 0))
             ((< a0 0)
              (if (if (>= b0 0) (far mv1 p mv0 q) (far mv1 p mv1 q)) 1 0))
             ((/= a0 a1)
              (if (if (= a0 b0)
                      (or (far mv0 p mv0 q) (far mv1 p mv1 q))
                      (or (far mv0 p mv1 q) (far mv1 p mv0 q)))
                  1 0))
             (t
              (if (and (or (far mv0 p mv0 q) (far mv1 p mv1 q))
                       (or (far mv0 p mv1 q) (far mv1 p mv0 q)))
                  1 0)))))))))

(defun filter-line (plane q0i step bs alpha beta index-a chroma)
  "Filters the samples across an edge at Q0I in PLANE; STEP is the distance
between the samples across the edge (8.7.2.3, 8.7.2.4)."
  (declare (type octets plane) (type fixnum q0i step bs alpha beta index-a))
  (let ((p0 (aref plane (- q0i step))) (p1 (aref plane (- q0i (* 2 step))))
        (q0 (aref plane q0i)) (q1 (aref plane (+ q0i step))))
    (when (and (< (abs (- p0 q0)) alpha) (< (abs (- p1 p0)) beta) (< (abs (- q1 q0)) beta))
      (if chroma
          (if (< bs 4)
              (let* ((tc (1+ (aref *tc0-table* (+ (* 4 index-a) bs))))
                     (delta (clip3 (- tc) tc (ash (+ (ash (- q0 p0) 2) (- p1 q1) 4) -3))))
                (setf (aref plane (- q0i step)) (clip1 (+ p0 delta))
                      (aref plane q0i) (clip1 (- q0 delta))))
              (setf (aref plane (- q0i step)) (ash (+ (* 2 p1) p0 q1 2) -2)
                    (aref plane q0i) (ash (+ (* 2 q1) q0 p1 2) -2)))
          (let* ((p2 (aref plane (- q0i (* 3 step)))) (q2 (aref plane (+ q0i (* 2 step))))
                 (ap (abs (- p2 p0))) (aq (abs (- q2 q0))))
            (if (< bs 4)
                (let* ((tc0 (aref *tc0-table* (+ (* 4 index-a) bs)))
                       (tc (+ tc0 (if (< ap beta) 1 0) (if (< aq beta) 1 0)))
                       (delta (clip3 (- tc) tc (ash (+ (ash (- q0 p0) 2) (- p1 q1) 4) -3))))
                  (setf (aref plane (- q0i step)) (clip1 (+ p0 delta))
                        (aref plane q0i) (clip1 (- q0 delta)))
                  (when (< ap beta)
                    (setf (aref plane (- q0i (* 2 step)))
                          (+ p1 (clip3 (- tc0) tc0 (ash (+ p2 (ash (+ p0 q0 1) -1) (- (* 2 p1))) -1)))))
                  (when (< aq beta)
                    (setf (aref plane (+ q0i step))
                          (+ q1 (clip3 (- tc0) tc0 (ash (+ q2 (ash (+ p0 q0 1) -1) (- (* 2 q1))) -1))))))
                (let ((p3 (aref plane (- q0i (* 4 step)))) (q3 (aref plane (+ q0i (* 3 step))))
                      (strong (< (abs (- p0 q0)) (+ (ash alpha -2) 2))))
                  (if (and strong (< ap beta))
                      (setf (aref plane (- q0i step)) (ash (+ p2 (* 2 p1) (* 2 p0) (* 2 q0) q1 4) -3)
                            (aref plane (- q0i (* 2 step))) (ash (+ p2 p1 p0 q0 2) -2)
                            (aref plane (- q0i (* 3 step))) (ash (+ (* 2 p3) (* 3 p2) p1 p0 q0 4) -3))
                      (setf (aref plane (- q0i step)) (ash (+ (* 2 p1) p0 q1 2) -2)))
                  (if (and strong (< aq beta))
                      (setf (aref plane q0i) (ash (+ p1 (* 2 p0) (* 2 q0) (* 2 q1) q2 4) -3)
                            (aref plane (+ q0i step)) (ash (+ p0 q0 q1 q2 2) -2)
                            (aref plane (+ q0i (* 2 step))) (ash (+ p0 q0 q1 (* 3 q2) (* 2 q3) 4) -3))
                      (setf (aref plane q0i) (ash (+ (* 2 q1) q0 p1 2) -2))))))))))

(defun deblock-picture (dec)
  (let* ((pic (dec-cur dec)) (mbw (dec-mbw dec)) (mbh (dec-mbh dec))
         (w (* 16 mbw)) (cw (* 8 mbw)) (w4 (* 4 mbw))
         (bs (make-fixnums 4)))
    (dotimes (mby mbh)
      (dotimes (mbx mbw)
        (let* ((m (+ mbx (* mby mbw))) (s (aref (dec-mb-slice dec) m)))
          (when (>= s 0)
            (let* ((sh (aref (dec-slices dec) s)) (pps (sh-pps sh))
                   (t8 (= 1 (aref (dec-mb-t8 dec) m))))
              (unless (= (sh-deblock sh) 1)
                (dotimes (dir 2)        ; 0: vertical edges, 1: horizontal
                  (dotimes (e 4)
                    (let* ((nm (cond ((> e 0) m)
                                     ((= dir 0) (if (> mbx 0) (1- m) -1))
                                     (t (if (> mby 0) (- m mbw) -1))))
                           (ok (and (>= nm 0)
                                    (>= (aref (dec-mb-slice dec) nm) 0)
                                    (not (and (= (sh-deblock sh) 2) (/= (aref (dec-mb-slice dec) nm) s)))
                                    (not (and t8 (oddp e))))))
                      (when ok
                        ;; bS of the 4 segments of the edge
                        (dotimes (k 4)
                          (let* ((qx (if (= dir 0) e k)) (qy (if (= dir 0) k e))
                                 (q (+ (* 4 mbx) qx (* (+ (* 4 mby) qy) w4)))
                                 (p (if (= dir 0) (1- q) (- q w4))))
                            (setf (aref bs k) (boundary-strength dec p q (= e 0)))))
                        (when (some #'plusp bs)
                          (let ((qpp (aref (dec-mb-qp dec) nm)) (qpq (aref (dec-mb-qp dec) m))
                                 (step (if (= dir 0) 1 w)))
                            (flet ((edge (plane stride len qpav chroma x0 y0)
                                     (let* ((ia (clip3 0 51 (+ qpav (sh-alpha-offset sh))))
                                            (ib (clip3 0 51 (+ qpav (sh-beta-offset sh))))
                                            (alpha (aref *alpha-table* ia))
                                            (beta (aref *beta-table* ib)))
                                       (dotimes (i len)
                                         (let ((b (aref bs (if chroma (ash i -1) (ash i -2)))))
                                           (when (> b 0)
                                             (filter-line plane
                                                          (if (= dir 0)
                                                              (+ x0 (* (+ y0 i) stride))
                                                              (+ x0 i (* y0 stride)))
                                                          (if (= dir 0) 1 (if chroma cw w))
                                                          b alpha beta ia chroma)))))))
                              (declare (ignorable step))
                              (edge (pic-y pic) w 16 (ash (+ qpp qpq 1) -1) nil
                                    (+ (* 16 mbx) (if (= dir 0) (* 4 e) 0))
                                    (+ (* 16 mby) (if (= dir 0) 0 (* 4 e))))
                              (when (evenp e)
                                (loop for plane in (list (pic-u pic) (pic-v pic))
                                      for off in (list (pps-chroma-qp-offset pps) (pps-chroma-qp-offset2 pps))
                                      do (edge plane cw 8
                                               (ash (+ (chroma-qp qpp off) (chroma-qp qpq off) 1) -1) t
                                               (+ (* 8 mbx) (if (= dir 0) (* 2 e) 0))
                                               (+ (* 8 mby) (if (= dir 0) 0 (* 2 e)))))))))))))))))))))

;;; ---- reference picture lists (8.2.4)

(defun frame-num-wrap (dec pic frame-num)
  (let ((max (ash 1 (sps-log2-max-frame-num (dec-sps dec)))))
    (declare (ignorable max))
    (if (> (pic-frame-num pic) frame-num)
        (- (pic-frame-num pic) (ash 1 (sps-log2-max-frame-num (dec-sps dec))))
        (pic-frame-num pic))))

;; (fresh lists: REMOVE-IF-NOT may share the DPB's conses, which SORT would break)
(defun short-refs (dec) (copy-list (remove-if-not (lambda (p) (eq (pic-ref p) :short)) (dec-dpb dec))))
(defun long-refs (dec)
  (sort (copy-list (remove-if-not (lambda (p) (eq (pic-ref p) :long)) (dec-dpb dec))) #'< :key #'pic-long-idx))

(defun init-lists (dec sh)
  "The initial reference picture lists of the slice SH (8.2.4.2)."
  (let ((shorts (short-refs dec)) (longs (long-refs dec))
        (cur (pic-poc (dec-cur dec))))
    (dolist (p shorts) (setf (pic-frame-num-wrap p) (frame-num-wrap dec p (sh-frame-num sh))))
    (if (= (sh-type sh) +p+)
        (list (append (sort (copy-list shorts) #'> :key #'pic-frame-num-wrap) longs) nil)
        (let* ((before (sort (remove-if-not (lambda (p) (< (pic-poc p) cur)) shorts) #'> :key #'pic-poc))
               (after (sort (remove-if-not (lambda (p) (> (pic-poc p) cur)) shorts) #'< :key #'pic-poc))
               (l0 (append before after longs))
               (l1 (append after before longs)))
          (when (and (> (length l1) 1) (equal l0 l1))
            (rotatef (first l1) (second l1)))
          (list l0 l1)))))

(defun modify-list (dec sh list-index initial)
  "RefPicListX of SH after ref_pic_list_modification() (8.2.4.3)."
  (let* ((count (aref (sh-num-ref sh) list-index))
         (v (make-array (1+ count) :initial-element nil))
         (max (ash 1 (sps-log2-max-frame-num (sh-sps sh))))
         (cur (sh-frame-num sh))
         (pred cur) (index 0))
    (loop for p in initial for i below count do (setf (aref v i) p))
    (dolist (m (aref (sh-mods sh) list-index))
      (destructuring-bind (idc . val) m
        (let ((pic
                (if (= idc 2)
                    (find-if (lambda (p) (and (eq (pic-ref p) :long) (= (pic-long-idx p) val)))
                             (dec-dpb dec))
                    (let ((no-wrap (if (= idc 0)
                                       (let ((x (- pred (1+ val)))) (if (< x 0) (+ x max) x))
                                       (let ((x (+ pred (1+ val)))) (if (>= x max) (- x max) x)))))
                      (setf pred no-wrap)
                      (let ((num (if (> no-wrap cur) (- no-wrap max) no-wrap)))
                        (find-if (lambda (p) (and (eq (pic-ref p) :short) (= (pic-frame-num-wrap p) num)))
                                 (dec-dpb dec)))))))
          (unless pic (h264-fail "a reference picture to reorder is missing"))
          (when (>= index count) (h264-fail "too many reference list modifications"))
          (loop for i downfrom count above index do (setf (aref v i) (aref v (1- i))))
          (setf (aref v index) pic)
          (incf index)
          (let ((n index))
            (loop for i from index to count
                  do (unless (eq (aref v i) pic)
                       (setf (aref v n) (aref v i))
                       (incf n)))))))
    (subseq v 0 count)))

(defun build-lists (dec sh)
  (if (= (sh-type sh) +i+)
      (setf (sh-lists sh) (vector #() #()))
      (let ((init (init-lists dec sh)))
        (setf (sh-lists sh)
              (vector (modify-list dec sh 0 (first init))
                      (if (= (sh-type sh) +b+) (modify-list dec sh 1 (second init)) #())))
        (when (and (= (sh-type sh) +b+) (not (aref (aref (sh-lists sh) 1) 0)))
          (h264-fail "a B slice has no reference picture in list 1"))
        (when (eq (weight-mode sh) :implicit)
          (let ((w (make-fixnums (* 32 32) 32)) (cur (pic-poc (dec-cur dec))))
            (dotimes (i (aref (sh-num-ref sh) 0))
              (dotimes (j (aref (sh-num-ref sh) 1))
                (let ((p0 (aref (aref (sh-lists sh) 0) i)) (p1 (aref (aref (sh-lists sh) 1) j)))
                  (when (and p0 p1 (not (eq (pic-ref p0) :long)) (not (eq (pic-ref p1) :long)))
                    (let ((td (clip3 -128 127 (- (pic-poc p1) (pic-poc p0)))))
                      (unless (zerop td)
                        (let* ((tb (clip3 -128 127 (- cur (pic-poc p0))))
                               (tx (c-div (+ 16384 (abs (c-div td 2))) td))
                               (dsf (ash (+ (* tb tx) 32) -8)))
                          (when (<= -64 dsf 128)
                            (setf (aref w (+ (* 32 i) j)) (- 64 dsf))))))))))
            (setf (sh-implicit sh) w))))))

;;; ---- marking of reference pictures (8.2.5)

(defun mark-references (dec sh)
  (let* ((pic (dec-cur dec)) (sps (sh-sps sh))
         (max (ash 1 (sps-log2-max-frame-num sps))))
    (flet ((unmark (p) (setf (pic-ref p) nil))
           (long-with (idx) (find-if (lambda (p) (and (eq (pic-ref p) :long) (= (pic-long-idx p) idx)))
                                     (dec-dpb dec)))
           (short-with (num)
             (find-if (lambda (p) (and (eq (pic-ref p) :short)
                                       (= (frame-num-wrap dec p (sh-frame-num sh)) num)))
                      (dec-dpb dec))))
      (declare (ignorable max))
      (cond
        ((= (sh-nal-type sh) 5)
         (mapc #'unmark (dec-dpb dec))
         (if (sh-long-term-ref sh)
             (setf (pic-ref pic) :long (pic-long-idx pic) 0 (dec-max-long-idx dec) 0)
             (setf (pic-ref pic) :short (dec-max-long-idx dec) -1)))
        ((sh-mmcos sh)
         (setf (pic-ref pic) :short)
         (dolist (op (sh-mmcos sh))
           (destructuring-bind (code &optional a b) op
             (case code
               (1 (let ((p (short-with (- (sh-frame-num sh) (1+ a))))) (when p (unmark p))))
               (2 (let ((p (long-with a))) (when p (unmark p))))
               (3 (let ((p (short-with (- (sh-frame-num sh) (1+ a)))))
                    (let ((old (long-with b))) (when (and old (not (eq old p))) (unmark old)))
                    (when p (setf (pic-ref p) :long (pic-long-idx p) b))))
               (4 (setf (dec-max-long-idx dec) (1- a))
                (dolist (p (dec-dpb dec))
                  (when (and (eq (pic-ref p) :long) (> (pic-long-idx p) (1- a))) (unmark p))))
               (5 (mapc #'unmark (dec-dpb dec))
                (setf (dec-max-long-idx dec) -1 (pic-mmco5 pic) t))
               (6 (let ((old (long-with a))) (when old (unmark old)))
                (setf (pic-ref pic) :long (pic-long-idx pic) a))))))
        (t
         (setf (pic-ref pic) :short)
         (let ((shorts (short-refs dec)))
           (when (>= (+ (length shorts) (length (long-refs dec))) (max 1 (sps-max-ref-frames sps)))
             (let ((oldest nil))
               (dolist (p shorts)
                 (when (or (null oldest)
                           (< (frame-num-wrap dec p (sh-frame-num sh))
                              (frame-num-wrap dec oldest (sh-frame-num sh))))
                   (setf oldest p)))
               (when oldest (unmark oldest))))))))
    (setf (dec-dpb dec) (remove-if-not #'pic-ref (dec-dpb dec)))
    (when (pic-ref pic) (push pic (dec-dpb dec)))))

;;; ---- picture order counts (8.2.1)

(defun compute-poc (dec sh)
  "The TopFieldOrderCnt and BottomFieldOrderCnt of the picture of SH."
  (let* ((sps (sh-sps sh)) (idr (= (sh-nal-type sh) 5))
         (max-frame (ash 1 (sps-log2-max-frame-num sps))))
    (if (= (sps-poc-type sps) 0)
        (let* ((max-lsb (ash 1 (sps-log2-max-poc-lsb sps)))
               (prev-msb (if idr 0 (dec-prev-poc-msb dec)))
               (prev-lsb (if idr 0 (dec-prev-poc-lsb dec)))
               (lsb (sh-poc-lsb sh))
               (msb (cond ((and (< lsb prev-lsb) (>= (- prev-lsb lsb) (ash max-lsb -1)))
                           (+ prev-msb max-lsb))
                          ((and (> lsb prev-lsb) (> (- lsb prev-lsb) (ash max-lsb -1)))
                           (- prev-msb max-lsb))
                          (t prev-msb)))
               (top (+ msb lsb)))
          (setf (dec-poc-msb dec) msb)
          (values top (+ top (sh-delta-poc-bottom sh))))
        (let* ((prev-offset (if (dec-prev-mmco5 dec) 0 (dec-prev-frame-num-offset dec)))
               (offset (cond (idr 0)
                             ((> (dec-prev-frame-num dec) (sh-frame-num sh)) (+ prev-offset max-frame))
                             (t prev-offset)))
               (ref (/= 0 (sh-ref-idc sh))))
          (setf (dec-frame-num-offset dec) offset)
          (if (= (sps-poc-type sps) 2)
              (let ((poc (cond (idr 0)
                               (ref (* 2 (+ offset (sh-frame-num sh))))
                               (t (1- (* 2 (+ offset (sh-frame-num sh))))))))
                (values poc poc))
              (let* ((cycle (sps-offsets-ref sps)) (n (length cycle))
                     (abs-num (if (> n 0) (+ offset (sh-frame-num sh)) 0)))
                (when (and (not ref) (> abs-num 0)) (decf abs-num))
                (let ((expected
                        (if (> abs-num 0)
                            (multiple-value-bind (cnt in) (floor (1- abs-num) n)
                              (+ (* cnt (reduce #'+ cycle))
                                 (loop for i to in sum (aref cycle i))))
                            0)))
                  (unless ref (incf expected (sps-offset-non-ref sps)))
                  (let ((top (+ expected (sh-delta-poc0 sh))))
                    (values top (+ top (sps-offset-top-bottom sps) (sh-delta-poc1 sh)))))))))))

;;; ---- pictures, slices and NAL units

(defun start-picture (dec sh)
  (let ((sps (sh-sps sh)))
    (when (> (* 256 (sps-mb-width sps) (sps-mb-height sps)) +h264-max-pixels+)
      (h264-fail "the picture is too large"))
    (ensure-state dec sps)
    (let ((pic (new-picture sps (incf (dec-next-id dec)))))
      (when (= (sh-nal-type sh) 5)
        (setf (dec-prev-mmco5 dec) nil))
      (multiple-value-bind (top bottom) (compute-poc dec sh)
        (setf (pic-poc pic) (min top bottom)
              (pic-frame-num pic) (sh-frame-num sh)
              (pic-index pic) (dec-sample-index dec)))
      (fill (dec-mb-slice dec) -1)
      (setf (fill-pointer (dec-slices dec)) 0
            (dec-cur dec) pic))))

(defun finish-picture (dec)
  (let ((pic (dec-cur dec)) (sh (aref (dec-slices dec) 0)))
    (deblock-picture dec)
    (unless (zerop (sh-ref-idc sh)) (mark-references dec sh))
    (let ((mmco5 (pic-mmco5 pic)))
      (when (and (= (sps-poc-type (sh-sps sh)) 0) (/= 0 (sh-ref-idc sh)))
        (if mmco5
            (setf (dec-prev-poc-msb dec) 0
                  (dec-prev-poc-lsb dec) (- (+ (dec-poc-msb dec) (sh-poc-lsb sh)) (pic-poc pic)))
            (setf (dec-prev-poc-msb dec) (dec-poc-msb dec)
                  (dec-prev-poc-lsb dec) (sh-poc-lsb sh))))
      (setf (dec-prev-frame-num-offset dec) (if mmco5 0 (dec-frame-num-offset dec))
            (dec-prev-frame-num dec) (if mmco5 0 (sh-frame-num sh))
            (dec-prev-mmco5 dec) mmco5)
      (when mmco5 (setf (pic-poc pic) 0 (pic-frame-num pic) 0)))
    (when (dec-output-order dec)
      (when (or (= (sh-nal-type sh) 5) (pic-mmco5 pic))
        (bump dec t))
      (push pic (dec-pending dec))
      (bump dec nil))
    (setf (dec-cur dec) nil)
    pic))

(defun reorder-depth (dec)
  (let ((sps (dec-sps dec)))
    (cond ((sps-reorder sps))
          ((= (sps-profile sps) 66) 0)
          (t (max 1 (sps-max-ref-frames sps))))))

(defun bump (dec all)
  "Moves the pictures to output (all of them with ALL) from those waiting."
  (loop while (and (dec-pending dec)
                   (or all (> (length (dec-pending dec)) (reorder-depth dec))))
        do (let ((first (reduce (lambda (a b) (if (<= (pic-poc b) (pic-poc a)) b a))
                                (dec-pending dec))))
             (setf (dec-pending dec) (remove first (dec-pending dec)))
             (push first (dec-ready dec)))))

(defun decode-slice (dec b nal-type ref-idc)
  (let ((sh (parse-slice-header b nal-type ref-idc (dec-spss dec) (dec-ppss dec))))
    (when (and (dec-cur dec) (= (sh-first-mb sh) 0))
      (finish-picture dec))
    (unless (dec-cur dec) (start-picture dec sh))
    (unless (eq (sh-sps sh) (dec-sps dec)) (h264-fail "the SPS changed inside a picture"))
    (vector-push-extend sh (dec-slices dec))
    (setf (dec-slice-num dec) (1- (fill-pointer (dec-slices dec)))
          (dec-sh dec) sh
          (dec-bits dec) b
          (dec-cabac-p dec) (pps-cabac (sh-pps sh))
          (dec-qp dec) (sh-qp sh)
          (dec-last-qp-delta dec) 0)
    (pps-dequant (sh-pps sh) (sh-sps sh))
    (build-lists dec sh)
    (when (dec-cabac-p dec) (cabac-start dec))
    (let ((total (* (dec-mbw dec) (dec-mbh dec)))
          (mb (sh-first-mb sh))
          (cabac (dec-cabac-p dec))
          (intra (= (sh-type sh) +i+)))
      (flet ((goto (n)
               (when (>= n total) (h264-fail "a slice has too many macroblocks"))
               (setf (dec-mbx dec) (mod n (dec-mbw dec)) (dec-mby dec) (floor n (dec-mbw dec)))
               (start-mb dec)))
        (loop
          (let ((skipped nil))
            (unless intra
              (if cabac
                  (progn (goto mb)
                         (when (cabac-skip dec) (skip-mb dec) (setf skipped t)))
                  (let ((run (read-ue b)))
                    (dotimes (i run)
                      (goto mb) (skip-mb dec) (incf mb))
                    (when (and (> run 0) (not (more-rbsp-data-p b)))
                      (return)))))
            (unless skipped
              (goto mb)
              (decode-mb dec))
            (incf mb)
            (if cabac
                (when (= 1 (terminate dec)) (return))
                (unless (more-rbsp-data-p b) (return)))
            (when (>= mb total) (h264-fail "a slice has too many macroblocks"))))))))

(defun decode-nal (dec octets start end)
  (when (< start end)
    (let* ((header (aref octets start))
           (type (logand header 31)) (ref-idc (ash header -5)))
      (case type
        (7 (let* ((b (nal-bits octets start end)) (sps (parse-sps b)))
             (setf (aref (dec-spss dec) (sps-id sps)) sps)))
        (8 (let* ((b (nal-bits octets start end)) (pps (parse-pps b (dec-spss dec))))
             (setf (aref (dec-ppss dec) (pps-id pps)) pps)))
        ((1 5) (decode-slice dec (nal-bits octets start end) type ref-idc))
        ((2 3 4) (h264-fail "data partitioning is not supported"))))))

(defun picture-rgba (pic)
  "The RGBA octets of the visible part of PIC, its width and its height."
  (let* ((sps (pic-sps pic))
         (w (* 16 (sps-mb-width sps)))
         (x0 (sps-crop-left sps)) (y0 (sps-crop-top sps))
         (vw (- w x0 (sps-crop-right sps)))
         (vh (- (* 16 (sps-mb-height sps)) y0 (sps-crop-bottom sps)))
         (out (make-octets (* 4 vw vh)))
         (yp (pic-y pic)) (up (pic-u pic)) (vp (pic-v pic)) (cw (ash w -1)))
    (when (or (<= vw 0) (<= vh 0)) (h264-fail "the cropping leaves no picture"))
    (dotimes (y vh)
      (dotimes (x vw)
        (let* ((sx (+ x0 x)) (sy (+ y0 y))
               (c (+ (ash sx -1) (* (ash sy -1) cw)))
               (l (* 76309 (- (aref yp (+ sx (* sy w))) 16)))
               (u (- (aref up c) 128)) (v (- (aref vp c) 128))
               (o (* 4 (+ x (* y vw)))))
          (flet ((clamp (n) (max 0 (min 255 (ash n -16)))))
            (setf (aref out o) (clamp (+ l (* 104597 v) 32768))
                  (aref out (+ o 1)) (clamp (- (+ l 32768) (* 25675 u) (* 53279 v)))
                  (aref out (+ o 2)) (clamp (+ l (* 132201 u) 32768))
                  (aref out (+ o 3)) 255)))))
    (values out vw vh)))

(defun decode-sample (dec octets start end)
  "Decodes the NAL units of a sample; the picture they made, or NIL."
  (let ((p start) (len (dec-nal-length dec)) (pic nil))
    (handler-bind ((error (lambda (e)
                            (declare (ignore e))
                            ;; a broken picture is dropped
                            (setf (dec-cur dec) nil))))
      (loop while (< p end)
            do (when (> (+ p len) end) (h264-fail "a NAL unit length is cut"))
               (let ((size 0))
                 (dotimes (i len) (setf size (logior (ash size 8) (aref octets (+ p i)))))
                 (incf p len)
                 (when (> (+ p size) end) (h264-fail "a NAL unit is cut"))
                 (decode-nal dec octets p (+ p size))
                 (incf p size)))
      (when (dec-cur dec) (setf pic (finish-picture dec))))
    (incf (dec-sample-index dec))
    pic))

(defun h264-decode-frame (dec octets &key (start 0) (end (length octets)))
  "Decodes the sample of OCTETS from START to END (NAL units with their
lengths, as in MP4).  The RGBA octets, width and height of the picture it
made, or NIL when it made none.  Signals h264-error when the data are
broken or use what is not supported."
  (let ((pic (decode-sample dec octets start end)))
    (and pic (picture-rgba pic))))

(defun h264-take-output (dec &key flush)
  "With OUTPUT-ORDER: the pictures ready to show, in their order, each as a
list of the RGBA octets, the width and the height.  FLUSH (at the end of
the stream) takes all the pictures still waiting."
  (when flush (bump dec t))
  (let ((ready (reverse (dec-ready dec))))
    (setf (dec-ready dec) nil)
    (mapcar (lambda (pic) (multiple-value-list (picture-rgba pic))) ready)))
