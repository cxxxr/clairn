;;;; AAC audio (ISO/IEC 14496-3): a decoder of the Low Complexity profile.
;;;; A packet is a raw_data_block of 1024 samples per channel: its single
;;;; channel, channel pair and LFE elements carry the individual channel
;;;; streams (section data, scale factors, pulses, TNS, the Huffman coded
;;;; spectrum), which become samples by the inverse quantisation, the
;;;; mid/side and intensity stereo, perceptual noise substitution, temporal
;;;; noise shaping and the filter bank (src/media/aac-filterbank.lisp).
;;;;
;;;; HE-AAC is decoded as its AAC-LC core: the SBR and PS data (in the fill
;;;; elements) are skipped, so the output has the core's sampling rate, half
;;;; of what SBR would make.  Coupling channel elements, the 960 frame and the
;;;; other object types are not supported (AAC-ERROR).
;;;;
;;;; The channels come out in the order of WAVE and the Web Audio API
;;;; (L R C LFE Ls Rs ...), as FFmpeg and Chrome give them; the samples are
;;;; floats of -1 to 1.

(defpackage :clairn/media/aac
  (:use :cl :clairn/util)
  (:import-from :clairn/media/aac-tables-data
                #:+scalefactor-codes+ #:+scalefactor-bits+ #:+spectrum-codes+ #:+spectrum-bits+
                #:+swb-offsets-long+ #:+swb-offsets-short+)
  (:import-from :clairn/media/container #:media-error)
  (:import-from :clairn/media/aac-filterbank
                #:make-filterbank #:filterbank-run #:filterbank-reset #:+eight-short+)
  (:export #:make-aac-decoder #:aac-decode-packet #:aac-decoder-reset #:aac-error
           #:aac-decoder-rate #:aac-decoder-channels
           #:parse-audio-specific-config #:audio-config-object-type #:audio-config-sample-rate
           #:audio-config-channels #:audio-config-sbr #:audio-config-ps))
(in-package :clairn/media/aac)

(deftype floats () '(simple-array single-float (*)))

(define-condition aac-error (media-error)
  ((text :initarg :text :reader aac-error-text))
  (:report (lambda (c stream) (format stream "AAC: ~A" (aac-error-text c)))))

(defun aac-fail (text) (error 'aac-error :text text))

(defun make-floats (n)
  (make-array n :element-type 'single-float :initial-element 0f0))

;;; ---- reading bits

(defstruct (bits (:constructor make-bits (data pos end)))
  (data nil :type octets)
  (pos 0 :type fixnum)                  ; in bits
  (end 0 :type fixnum))

(defun bits-of (data)
  "A reader of the bits of DATA, which must be short enough for their
positions to be fixnums on clysm (31 bits)."
  (when (> (length data) (ash 1 24)) (aac-fail "the data are too long"))
  (make-bits data 0 (* 8 (length data))))

(declaim (inline read-bit))
(defun read-bit (b)
  (let ((pos (bits-pos b)))
    (when (>= pos (bits-end b)) (aac-fail "the data end too soon"))
    (setf (bits-pos b) (1+ pos))
    (ldb (byte 1 (- 7 (logand pos 7))) (aref (bits-data b) (ash pos -3)))))

(defun read-bits (b n)
  (declare (fixnum n))
  (let ((v 0))
    (declare (fixnum v))
    (dotimes (i n v)
      (setf v (logior (ash v 1) (read-bit b))))))

(defun skip-bits (b n)
  (when (> (+ (bits-pos b) n) (bits-end b)) (aac-fail "the data end too soon"))
  (incf (bits-pos b) n))

(defun bits-left (b) (- (bits-end b) (bits-pos b)))

(defun byte-align (b start)
  "Skip to the next whole octet counted from the bit START."
  (let ((r (mod (- (bits-pos b) start) 8)))
    (unless (zerop r) (skip-bits b (- 8 r)))))

;;; ---- Huffman codebooks

(defstruct (codebook (:constructor %make-codebook))
  (nodes (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*))))

(defun make-codebook (codes bits)
  "A binary tree of the code: node i has its children at 2i and 2i+1 of
NODES, a positive value is the next node and a negative one -(index+1)."
  (let ((nodes (make-array (* 2 (length codes)) :element-type 'fixnum :initial-element 0))
        (next 1))
    (dotimes (index (length codes))
      (let ((code (svref codes index)) (len (svref bits index)) (node 0))
        (loop for i from (1- len) downto 0
              for bit = (ldb (byte 1 i) code)
              for slot = (+ (* 2 node) bit)
              do (if (zerop i)
                     (setf (aref nodes slot) (- (1+ index)))
                     (progn
                       (when (zerop (aref nodes slot))
                         (setf (aref nodes slot) next)
                         (incf next))
                       (setf node (aref nodes slot)))))))
    (%make-codebook :nodes nodes)))

(defun read-code (b book)
  (let ((nodes (codebook-nodes book)) (node 0))
    (declare (fixnum node))
    (loop
      (let ((v (aref nodes (+ (* 2 node) (read-bit b)))))
        (declare (fixnum v))
        (cond ((< v 0) (return (- -1 v)))
              ((zerop v) (aac-fail "a code that is not in the codebook"))
              (t (setf node v)))))))

(defvar *codebooks* nil)

(defun codebooks ()
  "#(scale-factor-book book1 ... book11)."
  (or *codebooks*
      (setf *codebooks*
            (let ((v (make-array 12)))
              (setf (svref v 0) (make-codebook +scalefactor-codes+ +scalefactor-bits+))
              (loop for i from 1 to 11
                    do (setf (svref v i) (make-codebook (svref +spectrum-codes+ i)
                                                        (svref +spectrum-bits+ i))))
              v))))

(defconstant +zero-hcb+ 0)
(defconstant +esc-hcb+ 11)
(defconstant +noise-hcb+ 13)
(defconstant +intensity-hcb2+ 14)
(defconstant +intensity-hcb+ 15)

;;; ---- AudioSpecificConfig

(defparameter +sample-rates+
  #(96000 88200 64000 48000 44100 32000 24000 22050 16000 12000 11025 8000 7350))

(defstruct audio-config
  (object-type 0)
  (sample-index 0)          ; of the core (an index of +sample-rates+)
  (sample-rate 0)
  (channel-config 0)
  (channels 0)
  (sbr nil)                 ; true when SBR is signalled
  (ps nil)
  (frame-length 1024))

(defun read-object-type (b)
  (let ((type (read-bits b 5)))
    (if (= type 31) (+ 32 (read-bits b 6)) type)))

(defun read-sample-rate (b)
  "The index and the rate."
  (let ((index (read-bits b 4)))
    (if (= index 15)
        (let ((rate (read-bits b 24)))
          (values (or (position-if (lambda (r) (<= r rate)) +sample-rates+) 12) rate))
        (values index (if (< index 13) (svref +sample-rates+ index) 0)))))

(defun read-program-config (b start)
  "Read a program_config_element; the number of channels it lays out."
  (read-bits b 4)                       ; element_instance_tag
  (read-bits b 2)                       ; object_type
  (read-bits b 4)                       ; sampling_frequency_index
  (let ((front (read-bits b 4)) (side (read-bits b 4)) (back (read-bits b 4))
        (lfe (read-bits b 2)) (assoc (read-bits b 3)) (cc (read-bits b 4))
        (channels 0))
    (when (= (read-bit b) 1) (read-bits b 4)) ; mono_mixdown
    (when (= (read-bit b) 1) (read-bits b 4)) ; stereo_mixdown
    (when (= (read-bit b) 1) (read-bits b 3)) ; matrix_mixdown
    (dotimes (i (+ front side back))
      (incf channels (if (= (read-bit b) 1) 2 1))
      (read-bits b 4))
    (dotimes (i lfe) (incf channels) (read-bits b 4))
    (dotimes (i assoc) (read-bits b 4))
    (dotimes (i cc) (read-bits b 5))
    (byte-align b start)
    (skip-bits b (* 8 (read-bits b 8)))  ; the comment
    channels))

(defparameter +config-channels+ #(0 1 2 3 4 5 6 8))

(defun parse-audio-specific-config (octets)
  "The AUDIO-CONFIG of the AudioSpecificConfig OCTETS (as in an MP4's esds)."
  (let* ((data (coerce octets 'octets))
         (b (bits-of data))
         (config (make-audio-config))
         (type (read-object-type b)))
    (multiple-value-bind (index rate) (read-sample-rate b)
      (setf (audio-config-sample-index config) index
            (audio-config-sample-rate config) rate))
    (setf (audio-config-channel-config config) (read-bits b 4))
    (when (member type '(5 29))
      ;; explicit (hierarchical) SBR: the extension's rate, then the core's type
      (setf (audio-config-sbr config) t (audio-config-ps config) (= type 29))
      (read-sample-rate b)
      (setf type (read-object-type b)))
    (setf (audio-config-object-type config) type)
    (unless (= type 2)
      (aac-fail (format nil "the object type ~D is not supported" type)))
    ;; GASpecificConfig
    (when (= (read-bit b) 1) (setf (audio-config-frame-length config) 960))
    (when (= (read-bit b) 1) (read-bits b 14)) ; coreCoderDelay
    (read-bit b)                               ; extensionFlag (0 for AAC-LC)
    (let ((cc (audio-config-channel-config config)))
      (setf (audio-config-channels config)
            (cond ((zerop cc) (read-program-config b 0))
                  ((< cc (length +config-channels+)) (svref +config-channels+ cc))
                  (t (aac-fail (format nil "the channel configuration ~D" cc))))))
    ;; the backward compatible signal of SBR and PS
    (when (and (not (audio-config-sbr config)) (>= (bits-left b) 16)
               (= (read-bits b 11) #x2B7))
      (when (and (= (read-object-type b) 5) (= (read-bit b) 1))
        (setf (audio-config-sbr config) t)
        (read-sample-rate b)
        (when (and (>= (bits-left b) 12) (= (read-bits b 11) #x548))
          (setf (audio-config-ps config) (= (read-bit b) 1)))))
    (unless (= (audio-config-frame-length config) 1024)
      (aac-fail "the frame of 960 samples is not supported"))
    (when (or (> (audio-config-sample-index config) 12) (zerop (audio-config-channels config)))
      (aac-fail "the sampling rate or the channels are not valid"))
    config))

;;; ---- the individual channel stream

(defconstant +max-bands+ 64)

(defstruct ics
  (sequence 0 :type fixnum)
  (shape 0 :type fixnum)
  (max-sfb 0 :type fixnum)
  (num-windows 1 :type fixnum)
  (num-groups 1 :type fixnum)
  (group-length (make-array 8 :element-type 'fixnum :initial-element 1)
   :type (simple-array fixnum (*)))
  (swb #() :type simple-vector)         ; the band offsets of a window
  (num-swb 0 :type fixnum)
  ;; by group * 64 + band: the codebook, the scale factor (or the intensity
  ;; position, or the noise energy) and the mid/side flag
  (codebook (make-array (* 8 +max-bands+) :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)))
  (scale (make-array (* 8 +max-bands+) :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)))
  (ms (make-array (* 8 +max-bands+) :element-type 'bit :initial-element 0)
   :type simple-bit-vector)
  (quant (make-array 1024 :element-type 'fixnum :initial-element 0)
   :type (simple-array fixnum (*)))
  (spec (make-floats 1024) :type floats)
  (pulses '())                          ; (offset . amplitude), absolute
  (tns '()))                            ; (window start end direction lpc)

(defun read-ics-info (b ics sample-index)
  (read-bit b)                          ; ics_reserved_bit
  (setf (ics-sequence ics) (read-bits b 2)
        (ics-shape ics) (read-bit b))
  (let ((groups (ics-group-length ics)))
    (cond ((= (ics-sequence ics) +eight-short+)
           (setf (ics-max-sfb ics) (read-bits b 4)
                 (ics-num-windows ics) 8
                 (ics-swb ics) (svref +swb-offsets-short+ sample-index))
           (let ((grouping (read-bits b 7)) (n 0))
             (fill groups 0)
             (setf (aref groups 0) 1)
             (loop for i from 6 downto 0
                   do (if (logbitp i grouping)
                          (incf (aref groups n))
                          (setf (aref groups (incf n)) 1)))
             (setf (ics-num-groups ics) (1+ n))))
          (t
           (setf (ics-max-sfb ics) (read-bits b 6)
                 (ics-num-windows ics) 1 (ics-num-groups ics) 1
                 (ics-swb ics) (svref +swb-offsets-long+ sample-index))
           (setf (aref groups 0) 1)
           (when (= (read-bit b) 1) (aac-fail "prediction is not of AAC-LC")))))
  (setf (ics-num-swb ics) (1- (length (ics-swb ics))))
  (when (> (ics-max-sfb ics) (ics-num-swb ics))
    (aac-fail "more scale factor bands than the window has")))

(defun read-section-data (b ics)
  (let* ((short (= (ics-sequence ics) +eight-short+))
         (bits (if short 3 5))
         (escape (1- (ash 1 bits)))
         (books (ics-codebook ics))
         (max-sfb (ics-max-sfb ics)))
    (dotimes (g (ics-num-groups ics))
      (let ((k 0))
        (loop while (< k max-sfb)
              do (let ((cb (read-bits b 4)) (len 0))
                   (when (= cb 12) (aac-fail "a reserved codebook"))
                   (loop (let ((incr (read-bits b bits)))
                           (incf len incr)
                           (unless (= incr escape) (return))))
                   (when (> (+ k len) max-sfb) (aac-fail "a section past the bands"))
                   (dotimes (i len)
                     (setf (aref books (+ (* g +max-bands+) k)) cb)
                     (incf k))))))))

(defun read-scale-factors (b ics global-gain)
  (let ((sf-book (svref (codebooks) 0))
        (scale global-gain) (position 0) (noise (- global-gain 90)) (first-noise t)
        (books (ics-codebook ics)) (scales (ics-scale ics)))
    (dotimes (g (ics-num-groups ics))
      (dotimes (sfb (ics-max-sfb ics))
        (let* ((i (+ (* g +max-bands+) sfb)) (cb (aref books i)))
          (setf (aref scales i)
                (cond ((= cb +zero-hcb+) 0)
                      ((or (= cb +intensity-hcb+) (= cb +intensity-hcb2+))
                       (incf position (- (read-code b sf-book) 60)))
                      ((= cb +noise-hcb+)
                       (if first-noise
                           (progn (setf first-noise nil)
                                  (incf noise (- (read-bits b 9) 256)))
                           (incf noise (- (read-code b sf-book) 60))))
                      (t
                       (incf scale (- (read-code b sf-book) 60))
                       (unless (<= 0 scale 255) (aac-fail "a scale factor out of range"))
                       scale))))))))

(defun read-pulse-data (b ics)
  (when (= (ics-sequence ics) +eight-short+) (aac-fail "pulses in a short window"))
  (let* ((count (1+ (read-bits b 2)))
         (start-sfb (read-bits b 6))
         (pos (if (< start-sfb (ics-num-swb ics))
                  (svref (ics-swb ics) start-sfb)
                  (aac-fail "pulses past the bands")))
         (pulses '()))
    (dotimes (i count)
      (incf pos (read-bits b 5))
      (when (>= pos 1024) (aac-fail "a pulse past the spectrum"))
      (push (cons pos (read-bits b 4)) pulses))
    (setf (ics-pulses ics) (nreverse pulses))))

(defparameter +tns-max-bands-long+ #(31 31 34 40 42 51 46 46 42 42 42 39 39))
(defparameter +tns-max-bands-short+ #(9 9 10 14 14 14 14 14 14 14 14 14 14))

(defun tns-lpc (coefs coef-res)
  "The coefficients a[1..order] of the all-pole filter of the quantised
reflection coefficients COEFS."
  (let* ((order (length coefs))
         (iqfac (/ (- (ash 1 (+ coef-res 2)) 0.5d0) (/ pi 2)))
         (iqfac-m (/ (+ (ash 1 (+ coef-res 2)) 0.5d0) (/ pi 2)))
         (k (map 'vector (lambda (c) (sin (/ c (if (>= c 0) iqfac iqfac-m)))) coefs))
         (a (make-array (1+ order) :initial-element 0d0))
         (tmp (make-array (1+ order) :initial-element 0d0)))
    (setf (aref a 0) 1d0)
    (loop for m from 1 to order
          do (loop for i from 1 below m
                   do (setf (aref tmp i) (+ (aref a i) (* (aref k (1- m)) (aref a (- m i))))))
             (loop for i from 1 below m do (setf (aref a i) (aref tmp i)))
             (setf (aref a m) (aref k (1- m))))
    (let ((lpc (make-floats order)))
      (dotimes (i order lpc)
        (setf (aref lpc i) (coerce (aref a (1+ i)) 'single-float))))))

(defun read-tns-data (b ics sample-index)
  (let* ((short (= (ics-sequence ics) +eight-short+))
         (max-bands (min (svref (if short +tns-max-bands-short+ +tns-max-bands-long+)
                                sample-index)
                         (ics-max-sfb ics)))
         (swb (ics-swb ics))
         (filters '()))
    (dotimes (w (ics-num-windows ics))
      (let ((n-filt (read-bits b (if short 1 2))) (top (ics-num-swb ics)) (coef-res 0))
        (when (plusp n-filt) (setf coef-res (read-bit b)))
        (dotimes (f n-filt)
          (let* ((len (read-bits b (if short 4 6)))
                 (order (read-bits b (if short 3 5)))
                 (bottom (max 0 (- top len))))
            (when (> order (if short 7 12)) (aac-fail "a TNS filter of too high an order"))
            (when (plusp order)
              (let* ((direction (read-bit b))
                     (compress (read-bit b))
                     (width (- (+ coef-res 3) compress))
                     (coefs (make-array order)))
                (dotimes (i order)
                  (let ((c (read-bits b width)))
                    (setf (svref coefs i) (if (logbitp (1- width) c) (- c (ash 1 width)) c))))
                (let ((start (svref swb (min bottom max-bands)))
                      (end (svref swb (min top max-bands))))
                  (when (> end start)
                    (push (list w start end direction (tns-lpc coefs coef-res)) filters)))))
            (setf top bottom)))))
    (setf (ics-tns ics) (nreverse filters))))

(defun read-spectral-data (b ics)
  (let ((quant (ics-quant ics)) (books (ics-codebook ics)) (codebooks (codebooks))
        (swb (ics-swb ics)) (window 0))
    (declare (type (simple-array fixnum (*)) quant) (fixnum window))
    (fill quant 0)
    (dotimes (g (ics-num-groups ics))
      (let ((group-windows (aref (ics-group-length ics) g)))
        (dotimes (sfb (ics-max-sfb ics))
          (let ((cb (aref books (+ (* g +max-bands+) sfb))))
            (when (<= 1 cb 11)
              (let* ((book (svref codebooks cb))
                     (quads (< cb 5))
                     (unsigned (not (member cb '(1 2 5 6))))
                     (modulo (case cb ((1 2 3 4) 3) ((5 6) 9) ((7 8) 8) ((9 10) 13) (t 17)))
                     (offset (if unsigned 0 (floor modulo 2)))
                     (start (svref swb sfb)) (end (svref swb (1+ sfb))))
                (dotimes (w group-windows)
                  (let ((base (* 128 (+ window w))))
                    (loop for k from start below end by (if quads 4 2)
                          do (let ((index (read-code b book))
                                   (dims (if quads 4 2)))
                               ;; the values, the first in the highest digit
                               (loop for d from (1- dims) downto 0
                                     do (setf (aref quant (+ base k d))
                                              (- (mod index modulo) offset)
                                              index (floor index modulo)))
                               (when unsigned
                                 (dotimes (d dims)
                                   (let ((p (+ base k d)))
                                     (when (and (/= (aref quant p) 0) (= (read-bit b) 1))
                                       (setf (aref quant p) (- (aref quant p)))))))
                               (when (= cb +esc-hcb+)
                                 (dotimes (d dims)
                                   (let ((p (+ base k d)))
                                     (when (= (abs (aref quant p)) 16)
                                       (let ((n 0))
                                         (loop while (= (read-bit b) 1)
                                               do (incf n)
                                                  (when (> n 8) (aac-fail "an escape too long")))
                                         (let ((v (+ (ash 1 (+ n 4)) (read-bits b (+ n 4)))))
                                           (setf (aref quant p)
                                                 (if (minusp (aref quant p)) (- v) v))))))))))))))))
        (incf window group-windows)))))

(defun read-ics (b ics common-window sample-index)
  "Read an individual_channel_stream into ICS (whose ics_info was read with
the channel pair's when COMMON-WINDOW)."
  (let ((global-gain (read-bits b 8)))
    (unless common-window (read-ics-info b ics sample-index))
    (read-section-data b ics)
    (read-scale-factors b ics global-gain)
    (setf (ics-pulses ics) '() (ics-tns ics) '())
    (when (= (read-bit b) 1) (read-pulse-data b ics))
    (when (= (read-bit b) 1) (read-tns-data b ics sample-index))
    (when (= (read-bit b) 1) (aac-fail "gain control is not of AAC-LC"))
    (read-spectral-data b ics)))

;;; ---- from the quantised values to the spectrum

(defvar *pow43* nil)

(defun pow43 (q)
  (declare (fixnum q))
  (let ((table (or *pow43*
                   (setf *pow43*
                         (let ((v (make-floats 8192)))
                           (dotimes (i 8192 v)
                             (setf (aref v i) (coerce (expt (coerce i 'double-float) 4/3)
                                                      'single-float))))))))
    (declare (type floats table))
    (let ((a (abs q)))
      (let ((v (if (< a 8192)
                   (aref table a)
                   (coerce (expt (coerce a 'double-float) 4/3) 'single-float))))
        (if (minusp q) (- v) v)))))

(defun band-gain (scale short)
  "2^((scale - 100)/4), with the 2/N of the inverse MDCT and 1/32768 of the
output (the standard's samples are of 16 bits)."
  (coerce (* (expt 2d0 (/ (- scale 100) 4d0)) (/ 1d0 (if short 128 1024) 32768))
          'single-float))

(defun band-ranges (ics fn)
  "Call FN with the group, the band, the window, the start and the end (in
SPEC) of each band of each window up to max_sfb."
  (let ((swb (ics-swb ics)) (window 0))
    (dotimes (g (ics-num-groups ics))
      (dotimes (w (aref (ics-group-length ics) g))
        (let ((base (* 128 (+ window w))))
          (dotimes (sfb (ics-max-sfb ics))
            (funcall fn g sfb (+ window w) (+ base (svref swb sfb)) (+ base (svref swb (1+ sfb)))))))
      (incf window (aref (ics-group-length ics) g)))))

(defvar *noise-state* 1)

(defun next-noise ()
  "A random float of -1 to 1 (a xorshift of 16 bits)."
  (let ((x *noise-state*))
    (setf x (logand #xFFFF (logxor x (ash x 7)))
          x (logxor x (ash x -9))
          x (logand #xFFFF (logxor x (ash x 8))))
    (setf *noise-state* (if (zerop x) 1 x))
    (- (/ x 32768f0) 1f0)))

(defun dequantise (ics)
  "Fill SPEC of ICS from the quantised values and the scale factors; the
bands of noise get random values of their energy, those of intensity zeros."
  (let ((quant (ics-quant ics)) (spec (ics-spec ics))
        (short (= (ics-sequence ics) +eight-short+)))
    (declare (type (simple-array fixnum (*)) quant) (type floats spec))
    (dolist (pulse (ics-pulses ics))
      (let ((p (car pulse)))
        (setf (aref quant p) (if (plusp (aref quant p))
                                 (+ (aref quant p) (cdr pulse))
                                 (- (aref quant p) (cdr pulse))))))
    (fill spec 0f0)
    (band-ranges
     ics
     (lambda (g sfb window start end)
       (declare (ignore window) (fixnum start end))
       (let* ((i (+ (* g +max-bands+) sfb))
              (cb (aref (ics-codebook ics) i)))
         (cond ((<= 1 cb 11)
                (let ((gain (band-gain (aref (ics-scale ics) i) short)))
                  (loop for k from start below end
                        do (let ((q (aref quant k)))
                             (unless (zerop q)
                               (setf (aref spec k) (* gain (pow43 q))))))))
               ((= cb +noise-hcb+)
                (let ((energy 0f0))
                  (loop for k from start below end
                        do (let ((r (next-noise)))
                             (setf (aref spec k) r)
                             (incf energy (* r r))))
                  (let ((scale (/ (band-gain (+ 100 (aref (ics-scale ics) i)) short)
                                  (sqrt (max energy 1f-30)))))
                    (loop for k from start below end
                          do (setf (aref spec k) (* scale (aref spec k)))))))))))))

(defun apply-tns (ics)
  (let ((spec (ics-spec ics)))
    (declare (type floats spec))
    (dolist (filter (ics-tns ics))
      (destructuring-bind (w start end direction lpc) filter
        (declare (type floats lpc))
        (let* ((base (* 128 w))
               (order (length lpc))
               (size (- end start))
               (inc (if (= direction 1) -1 1))
               (pos (+ base (if (= direction 1) (1- end) start))))
          (declare (fixnum base order size inc pos))
          (dotimes (m size)
            (loop for i from 1 to (min m order)
                  do (decf (aref spec pos) (* (aref spec (- pos (* i inc))) (aref lpc (1- i)))))
            (incf pos inc)))))))

(defun apply-stereo (left right ms-present)
  "Mid/side and intensity stereo of a channel pair (with a common window)."
  (let ((l (ics-spec left)) (r (ics-spec right)))
    (declare (type floats l r))
    (band-ranges
     right
     (lambda (g sfb window start end)
       (declare (ignore window))
       (let* ((i (+ (* g +max-bands+) sfb))
              (cb (aref (ics-codebook right) i))
              (ms (and (plusp ms-present) (= 1 (sbit (ics-ms left) i)))))
         (cond ((or (= cb +intensity-hcb+) (= cb +intensity-hcb2+))
                (let ((scale (* (if (= cb +intensity-hcb+) 1 -1)
                                (if (and ms (= ms-present 1)) -1 1)
                                (coerce (expt 0.5d0 (/ (aref (ics-scale right) i) 4d0))
                                        'single-float))))
                  (loop for k from start below end
                        do (setf (aref r k) (* scale (aref l k))))))
               ((= cb +noise-hcb+)
                ;; noise in both with mid/side: the same noise (of the right's energy)
                (when (and ms (= (aref (ics-codebook left) i) +noise-hcb+))
                  (let ((ratio (expt 2f0 (/ (- (aref (ics-scale right) i)
                                               (aref (ics-scale left) i))
                                            4f0))))
                    (loop for k from start below end
                          do (setf (aref r k) (* ratio (aref l k)))))))
               ((and ms (/= (aref (ics-codebook left) i) +noise-hcb+))
                (loop for k from start below end
                      do (let ((a (aref l k)) (b (aref r k)))
                           (setf (aref l k) (+ a b) (aref r k) (- a b)))))))))))

;;; ---- the decoder

(defstruct (aac-decoder (:constructor %make-aac-decoder))
  config
  (rate 0)
  (channels 0)
  (banks #() :type simple-vector)       ; a filter bank of each channel (in the stream's order)
  (order #() :type simple-vector)       ; the output channel of each of the stream's
  (ics-a (make-ics))
  (ics-b (make-ics)))

(defun output-order (config channels)
  "The output channel of each channel in the order of the elements."
  (let ((cc (audio-config-channel-config config)))
    (case cc
      ;; C L R -> L R C; C L R Cs; C L R Ls Rs; C L R Ls Rs LFE; C Lc Rc L R Ls Rs LFE
      (3 #(2 0 1))
      (4 #(2 0 1 3))
      (5 #(2 0 1 3 4))
      (6 #(2 0 1 4 5 3))
      (7 #(2 6 7 0 1 4 5 3))
      (t (let ((v (make-array channels)))
           (dotimes (i channels v) (setf (svref v i) i)))))))

(defun make-aac-decoder (config-octets)
  "A decoder of the AAC stream of the AudioSpecificConfig CONFIG-OCTETS;
signals AAC-ERROR when the stream is not one it can decode."
  (unless config-octets (aac-fail "no AudioSpecificConfig"))
  (let* ((config (parse-audio-specific-config config-octets))
         (channels (audio-config-channels config))
         (banks (make-array channels)))
    (dotimes (i channels) (setf (svref banks i) (make-filterbank)))
    (%make-aac-decoder :config config :rate (audio-config-sample-rate config)
                       :channels channels :banks banks
                       :order (output-order config channels))))

(defun aac-decoder-reset (decoder)
  "Forget the overlap of the last frame (after a seek)."
  (map nil #'filterbank-reset (aac-decoder-banks decoder)))

(defun decode-channel (decoder ics channel outputs)
  (let ((order (aac-decoder-order decoder)))
    (when (< channel (length order))
      (apply-tns ics)
      (filterbank-run (svref (aac-decoder-banks decoder) channel) (ics-spec ics)
                      (ics-sequence ics) (ics-shape ics)
                      (svref outputs (svref order channel)) 0))))

(defun aac-decode-packet (decoder octets &optional (start 0) (end (length octets)))
  "Decode the raw_data_block in OCTETS from START to END: a vector of the
channels' samples, (simple-array single-float (1024)) each, and the number
of samples."
  ;; a copy of the packet, so that the positions in bits stay small (clysm's
  ;; fixnums have 31 bits; a packet far into a file would not fit)
  (let* ((data (coerce (subseq octets start end) 'octets))
         (b (bits-of data))
         (index (audio-config-sample-index (aac-decoder-config decoder)))
         (channels (aac-decoder-channels decoder))
         (outputs (make-array channels))
         (channel 0))
    (dotimes (i channels) (setf (svref outputs i) (make-floats 1024)))
    (loop
      (let ((id (read-bits b 3)))
        (case id
          ((0 3)                        ; single channel, LFE
           (read-bits b 4)
           (let ((ics (aac-decoder-ics-a decoder)))
             (read-ics b ics nil index)
             (dequantise ics)
             (decode-channel decoder ics channel outputs)
             (incf channel)))
          (1                            ; channel pair
           (read-bits b 4)
           (let ((left (aac-decoder-ics-a decoder)) (right (aac-decoder-ics-b decoder))
                 (common (= (read-bit b) 1)) (ms-present 0))
             (when common
               (read-ics-info b left index)
               (copy-ics-info left right)
               (setf ms-present (read-bits b 2))
               (fill (ics-ms left) (if (= ms-present 2) 1 0))
               (when (= ms-present 1)
                 (dotimes (g (ics-num-groups left))
                   (dotimes (sfb (ics-max-sfb left))
                     (setf (sbit (ics-ms left) (+ (* g +max-bands+) sfb)) (read-bit b))))))
             (read-ics b left common index)
             (read-ics b right common index)
             (dequantise left)
             (dequantise right)
             (when common (apply-stereo left right ms-present))
             (decode-channel decoder left channel outputs)
             (decode-channel decoder right (1+ channel) outputs)
             (incf channel 2)))
          (2 (aac-fail "coupling channel elements are not supported"))
          (4                            ; data stream
           (read-bits b 4)
           (let ((align (read-bit b))
                 (count (read-bits b 8)))
             (when (= count 255) (incf count (read-bits b 8)))
             (when (= align 1) (byte-align b (* 8 start)))
             (skip-bits b (* 8 count))))
          (5 (read-program-config b (* 8 start)))
          (6                            ; fill (and the extensions: SBR...)
           (let ((count (read-bits b 4)))
             (when (= count 15) (incf count (1- (read-bits b 8))))
             (skip-bits b (* 8 count))))
          (7 (return)))))
    (values outputs 1024)))

(defun copy-ics-info (from to)
  (setf (ics-sequence to) (ics-sequence from)
        (ics-shape to) (ics-shape from)
        (ics-max-sfb to) (ics-max-sfb from)
        (ics-num-windows to) (ics-num-windows from)
        (ics-num-groups to) (ics-num-groups from)
        (ics-swb to) (ics-swb from)
        (ics-num-swb to) (ics-num-swb from))
  (replace (ics-group-length to) (ics-group-length from)))
