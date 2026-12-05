;;;; The Opus decoder (RFC 6716 with the changes of RFC 8251): the settings
;;;; of the OpusHead, the packets (the TOC byte and the four ways to pack
;;;; frames) and the frames of the three modes, SILK, CELT and both (hybrid),
;;;; with the CELT frames that make up for the delay at a change of mode
;;;; (redundancy).  The output is at 48 kHz, in floats in [-1, 1], with the
;;;; pre-skip of the OpusHead dropped and its output gain applied.
;;;;
;;;; Not done: concealing a lost packet (it becomes silence), the fades
;;;; between modes that need a concealed frame, and more than two channels
;;;; (channel mapping families other than 0).

(defpackage :clairn/media/opus
  (:use :cl :clairn/media/opus-range)
  (:import-from :clairn/media/opus-celt
                #:make-celt-decoder #:celt-reset #:celt-decode #:celt-output
                #:celt-start #:celt-end #:celt-stream-channels #:+celt-window+)
  (:import-from :clairn/media/opus-silk #:make-silk-decoder #:silk-reset #:silk-decode)
  (:export #:make-opus-decoder #:opus-decode-packet #:opus-decoder-channels
           #:opus-decoder-pre-skip #:opus-decoder-reset #:opus-packet-samples))
(in-package :clairn/media/opus)

(deftype floats () '(simple-array single-float (*)))

(defun make-floats (n)
  (make-array n :element-type 'single-float :initial-element 0f0))

(defstruct (opus-decoder (:constructor %make-opus-decoder))
  (channels 1)
  (pre-skip 0)
  (skip 0)                              ; samples still to drop
  (primed t)                            ; NIL: the next packet only primes
  (gain 1f0)
  celt silk
  (prev-mode nil)                       ; :silk, :hybrid, :celt or nil
  (prev-redundancy nil)
  (frame-size 960))

(defun u16le (octets i)
  (logior (aref octets i) (ash (aref octets (1+ i)) 8)))

(defun make-opus-decoder (head)
  "A decoder for the stream that the OpusHead octets HEAD describe (as in the
CodecPrivate of WebM or the first packet of Ogg)."
  (unless (and (>= (length head) 19)
               (string= (map 'string #'code-char (subseq head 0 8)) "OpusHead"))
    (error "Not an OpusHead"))
  (let ((channels (aref head 9))
        (gain (let ((g (u16le head 16))) (if (>= g 32768) (- g 65536) g))))
    (unless (<= 1 channels 2)
      (error "Opus streams of ~D channels are not supported" channels))
    (%make-opus-decoder :channels channels
                        :pre-skip (u16le head 10)
                        :skip (u16le head 10)
                        :gain (if (= gain 0)
                                  1f0
                                  (coerce (exp (* 0.6931471805599453d0 6.48814081d-4 gain))
                                          'single-float))
                        :celt (make-celt-decoder channels)
                        :silk (make-silk-decoder))))

;;; ---- packets

(defun toc-mode (toc)
  (cond ((logbitp 7 toc) :celt)
        ((= (logand toc #x60) #x60) :hybrid)
        (t :silk)))

(defun toc-bandwidth (toc)
  "0 narrow, 1 medium, 2 wide, 3 super wide, 4 full band."
  (let ((config (ash toc -3)))
    (ecase (toc-mode toc)
      (:silk (ash config -2))
      (:hybrid (if (< config 14) 3 4))
      (:celt (let ((b (+ 1 (logand (ash config -2) 3)))) (if (= b 1) 0 b))))))

(defun toc-frame-size (toc)
  "The samples per channel of a frame, at 48 kHz."
  (let ((config (ash toc -3)))
    (ecase (toc-mode toc)
      (:silk (aref #(480 960 1920 2880) (logand config 3)))
      (:hybrid (if (logbitp 0 config) 960 480))
      (:celt (ash 120 (logand config 3))))))

(defun parse-size (octets i end)
  "The size of a frame coded at I and the octets it takes."
  (cond ((>= i end) (error "Truncated Opus packet"))
        ((< (aref octets i) 252) (values (aref octets i) 1))
        ((>= (1+ i) end) (error "Truncated Opus packet"))
        (t (values (+ (* 4 (aref octets (1+ i))) (aref octets i)) 2))))

(defun split-packet (octets start end)
  "The frames of the packet as a list of (start . end)."
  (when (>= start end) (error "Empty Opus packet"))
  (let ((toc (aref octets start)) (p (1+ start)))
    (flet ((size-at ()
             (multiple-value-bind (size used) (parse-size octets p end)
               (incf p used)
               size)))
      (ecase (logand toc 3)
        (0 (list (cons p end)))
        (1 (let ((half (floor (- end p) 2)))
             (unless (evenp (- end p)) (error "Bad Opus packet"))
             (list (cons p (+ p half)) (cons (+ p half) end))))
        (2 (let ((size (size-at)))
             (when (> (+ p size) end) (error "Bad Opus packet"))
             (list (cons p (+ p size)) (cons (+ p size) end))))
        (3 (when (>= p end) (error "Bad Opus packet"))
         (let* ((ch (aref octets p)) (count (logand ch 63)) (padding 0))
           (incf p)
           (when (or (= count 0) (> (* count (toc-frame-size toc)) 5760))
             (error "Bad Opus packet"))
           (when (logbitp 6 ch)
             (loop (when (>= p end) (error "Bad Opus packet"))
                   (let ((b (aref octets p)))
                     (incf p)
                     (incf padding (if (= b 255) 254 b))
                     (unless (= b 255) (return)))))
           (let ((last (- end padding)) (frames '()))
             (when (< last p) (error "Bad Opus packet"))
             (if (logbitp 7 ch)
                 (let ((sizes (loop repeat (1- count) collect (size-at))))
                   (dolist (size sizes)
                     (push (cons p (+ p size)) frames)
                     (incf p size))
                   (when (> p last) (error "Bad Opus packet"))
                   (push (cons p last) frames))
                 (let ((size (floor (- last p) count)))
                   (unless (= (* size count) (- last p)) (error "Bad Opus packet"))
                   (dotimes (i count)
                     (push (cons (+ p (* i size)) (+ p (* (1+ i) size))) frames))))
             (nreverse frames))))))))

(defun packet-frames (octets start end)
  "The frames of the packet as a list of (start . end), none of more than
1275 octets (RFC 6716, section 3.4)."
  (let ((frames (split-packet octets start end)))
    (dolist (frame frames frames)
      (when (> (- (cdr frame) (car frame)) 1275)
        (error "Bad Opus packet")))))

(defun opus-packet-samples (octets &optional (start 0) (end (length octets)))
  "The samples per channel that the packet decodes to, at 48 kHz."
  (* (length (packet-frames octets start end)) (toc-frame-size (aref octets start))))

;;; ---- frames

(defun smooth-fade (in1 o1 in2 o2 out oo n)
  "OUT from OO = a fade from IN1 (from O1) to IN2 (from O2) over N samples."
  (let ((window +celt-window+))
    (dotimes (i n)
      (let ((w (* (aref window i) (aref window i))))
        (setf (aref out (+ oo i))
              (+ (* w (aref in2 (+ o2 i))) (* (- 1f0 w) (aref in1 (+ o1 i)))))))))

(defun decode-celt-alone (celt octets start end n)
  "Decode a CELT frame of N samples that has its own range coder (a frame of
redundancy, or silence); copies of its channels."
  (setf (celt-start celt) 0)
  (celt-decode celt (make-range-decoder octets start end) (- end start) n)
  (map 'vector (lambda (v) (subseq v 0 n)) (celt-output celt)))

(defparameter +silence-frame+
  (make-array 2 :element-type '(unsigned-byte 8) :initial-element 255))

(defun decode-frame (dec octets start end toc pcm)
  "Decode the frame from START to END into PCM (a vector of a float array per
channel, from 0); the samples per channel (opus_decode_frame)."
  (let ((channels (opus-decoder-channels dec))
         (mode (toc-mode toc)) (bandwidth (toc-bandwidth toc))
         (stream-channels (if (logbitp 2 toc) 2 1))
         (frame-size (toc-frame-size toc))
         (celt (opus-decoder-celt dec)) (silk (opus-decoder-silk dec))
         (prev-mode (opus-decoder-prev-mode dec))
         (len (- end start))
         (rd (make-range-decoder octets start end))
         (redundancy nil) (celt-to-silk nil) (redundancy-bytes 0) (redundant nil))
    (setf (opus-decoder-frame-size dec) frame-size)
    (dotimes (c channels) (fill (aref pcm c) 0f0 :end frame-size))
    (when (not (eq mode :celt))
      (when (eq prev-mode :celt) (silk-reset silk))
      (let ((out (make-array (* frame-size channels) :element-type '(signed-byte 16)))
            (done 0))
        (loop while (< done frame-size)
              do (incf done (silk-decode silk rd
                                         :api-channels channels
                                         :internal-channels stream-channels
                                         :internal-rate (if (eq mode :silk)
                                                            (aref #(8000 12000 16000) (min bandwidth 2))
                                                            16000)
                                         :payload-ms (max 10 (floor frame-size 48))
                                         :new-packet-p (= done 0)
                                         :out out :out-start (* done channels))))
        (dotimes (c channels)
          (let ((v (aref pcm c)))
            (dotimes (i frame-size)
              (setf (aref v i) (* (/ 1f0 32768) (aref out (+ c (* i channels))))))))))
    (when (and (not (eq mode :celt))
               (<= (+ (ec-tell rd) 17 (if (eq mode :hybrid) 20 0)) (* 8 len)))
      (setf redundancy (or (eq mode :silk) (ec-dec-bit-logp rd 12)))
      (when redundancy
        (setf celt-to-silk (ec-dec-bit-logp rd 1)
              redundancy-bytes (if (eq mode :hybrid)
                                   (+ 2 (ec-dec-uint rd 256))
                                   (- len (ash (+ (ec-tell rd) 7) -3))))
        (decf len redundancy-bytes)
        (if (< (* 8 len) (ec-tell rd))
            (setf len 0 redundancy-bytes 0 redundancy nil)
            (decf (rd-storage rd) redundancy-bytes))))
    (setf (celt-end celt) (aref #(13 17 17 19 21) bandwidth)
          (celt-stream-channels celt) stream-channels)
    (when (and redundancy celt-to-silk)
      (setf redundant (decode-celt-alone celt octets (+ start len) (+ start len redundancy-bytes) 240)))
    (setf (celt-start celt) (if (eq mode :celt) 0 17))
    (if (not (eq mode :silk))
        (let ((n (min 960 frame-size)))
          (when (and (not (eq mode prev-mode)) prev-mode (not (opus-decoder-prev-redundancy dec)))
            (celt-reset celt))
          (celt-decode celt rd len n)
          (dotimes (c channels)
            (let ((v (aref pcm c)) (o (aref (celt-output celt) c)))
              (dotimes (i n) (incf (aref v i) (aref o i))))))
        (when (and (eq prev-mode :hybrid)
                   (not (and redundancy celt-to-silk (opus-decoder-prev-redundancy dec))))
          (let ((s (decode-celt-alone celt +silence-frame+ 0 2 120)))
            (dotimes (c channels)
              (let ((v (aref pcm c)) (o (aref s c)))
                (dotimes (i 120) (incf (aref v i) (aref o i))))))))
    (when (and redundancy (not celt-to-silk))
      (celt-reset celt)
      (let ((r (decode-celt-alone celt octets (+ start len) (+ start len redundancy-bytes) 240)))
        (dotimes (c channels)
          (let ((v (aref pcm c)))
            (smooth-fade v (- frame-size 120) (aref r c) 120 v (- frame-size 120) 120)))))
    (when (and redundancy celt-to-silk (or (not (eq prev-mode :silk)) (opus-decoder-prev-redundancy dec)))
      (dotimes (c channels)
        (let ((v (aref pcm c)) (r (aref redundant c)))
          (replace v r :end1 120)
          (smooth-fade r 120 v 120 v 120 120))))
    (setf (opus-decoder-prev-mode dec) mode
          (opus-decoder-prev-redundancy dec) (and redundancy (not celt-to-silk)))
    frame-size))

;;; After a seek the decoder starts again from silence, and its first
;;; packet's samples are not yet those of the stream (the predictions of
;;; SILK and CELT's energies have no history): that packet is decoded but
;;; gives none, as Vorbis's first packet after a seek does.

(defun opus-decoder-reset (dec)
  "Forget the packets before (a seek): the next packet only primes the
decoder and gives no samples."
  (celt-reset (opus-decoder-celt dec))
  (silk-reset (opus-decoder-silk dec))
  (setf (opus-decoder-prev-mode dec) nil
        (opus-decoder-prev-redundancy dec) nil
        (opus-decoder-skip dec) 0
        (opus-decoder-primed dec) nil)
  dec)

(defun opus-decode-packet (dec octets &optional (start 0) (end (length octets)))
  "Decode the packet from START to END of OCTETS; a vector of a
(simple-array single-float (*)) per channel, and the samples per channel.
The pre-skip of the stream is dropped from the first samples.  A packet of
no octets is taken for a lost one and becomes silence."
  (let* ((channels (opus-decoder-channels dec))
         (frames (if (< start end) (packet-frames octets start end) '()))
         (frame-size (if frames (toc-frame-size (aref octets start)) (opus-decoder-frame-size dec)))
         (total (* (max 1 (length frames)) frame-size))
         (out (coerce (loop repeat channels collect (make-floats total)) 'vector))
         (pcm (coerce (loop repeat channels collect (make-floats frame-size)) 'vector))
         (pos 0))
    (dolist (frame frames)
      (let ((n (decode-frame dec octets (car frame) (cdr frame) (aref octets start) pcm)))
        (dotimes (c channels)
          (replace (aref out c) (aref pcm c) :start1 pos :end2 n))
        (incf pos n)))
    (let ((gain (opus-decoder-gain dec)))
      (unless (= gain 1f0)
        (loop for v across out do (dotimes (i total) (setf (aref v i) (* gain (aref v i)))))))
    (unless (opus-decoder-primed dec)
      (setf (opus-decoder-primed dec) t
            (opus-decoder-skip dec) total))
    (let ((skip (min total (opus-decoder-skip dec))))
      (decf (opus-decoder-skip dec) skip)
      (values (if (= skip 0) out (map 'vector (lambda (v) (subseq v skip)) out))
              (- total skip)))))
