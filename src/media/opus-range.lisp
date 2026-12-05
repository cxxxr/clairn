;;;; The range decoder of Opus (RFC 6716, section 4.1), after entdec.c of
;;;; the reference decoder.  SILK and CELT read their symbols from one
;;;; decoder over the bytes of a frame; the raw bits of CELT come from the
;;;; end of the frame backwards.
;;;;
;;;; The range and the value are below 2^31 and their products below 2^32:
;;;; they are integers, not fixnums, as clysm's fixnums have 31 bits.

(defpackage :clairn/media/opus-range
  (:use :cl)
  (:export #:make-range-decoder #:rd-octets #:rd-error
           #:ec-decode #:ec-decode-bin #:ec-dec-update #:ec-dec-bit-logp #:ec-dec-icdf
           #:ec-dec-uint #:ec-dec-bits #:ec-tell #:ec-tell-frac #:rd-storage
           #:ec-ilog #:rd-nbits-total #:rd-rng))
(in-package :clairn/media/opus-range)

(defconstant +code-top+ (ash 1 31))
(defconstant +code-bot+ (ash 1 23))

(defstruct (range-decoder (:constructor %make-range-decoder) (:conc-name rd-))
  (octets #() :type (simple-array (unsigned-byte 8) (*)))
  (start 0 :type fixnum)                ; the first byte of the frame
  (storage 0 :type fixnum)              ; the number of bytes of the frame
  (offs 0 :type fixnum)                 ; bytes read from the front
  (end-offs 0 :type fixnum)             ; bytes read from the back
  (end-window 0 :type (unsigned-byte 32))
  (nend-bits 0 :type fixnum)
  (nbits-total 0 :type fixnum)
  (rng 0 :type (unsigned-byte 32))
  (val 0 :type (unsigned-byte 32))
  (rem 0 :type fixnum)
  (ext 1 :type (unsigned-byte 32))     ; the scale of the last EC-DECODE
  (error nil))

(declaim (inline ec-ilog))
(defun ec-ilog (x)
  "The number of bits of X, 0 for 0."
  (integer-length x))

(defun read-byte-front (rd)
  (if (< (rd-offs rd) (rd-storage rd))
      (prog1 (aref (rd-octets rd) (+ (rd-start rd) (rd-offs rd)))
        (incf (rd-offs rd)))
      0))

(defun read-byte-back (rd)
  (if (< (rd-end-offs rd) (rd-storage rd))
      (progn (incf (rd-end-offs rd))
             (aref (rd-octets rd) (+ (rd-start rd) (- (rd-storage rd) (rd-end-offs rd)))))
      0))

(defun normalize (rd)
  (loop while (<= (rd-rng rd) +code-bot+)
        do (incf (rd-nbits-total rd) 8)
           (setf (rd-rng rd) (ash (rd-rng rd) 8))
           (let ((sym (rd-rem rd)))
             (setf (rd-rem rd) (read-byte-front rd))
             (setf sym (ash (logior (ash sym 8) (rd-rem rd)) -1))
             (setf (rd-val rd) (logand (+ (ash (rd-val rd) 8) (logand 255 (lognot sym)))
                                       (1- +code-top+))))))

(defun make-range-decoder (octets start end)
  "A range decoder over the bytes START to END of OCTETS."
  (let ((rd (%make-range-decoder :octets octets :start start :storage (- end start)
                                 :nbits-total 9 :rng 128)))
    (setf (rd-rem rd) (read-byte-front rd))
    (setf (rd-val rd) (- 127 (ash (rd-rem rd) -1)))
    (normalize rd)
    rd))

(defun ec-decode (rd ft)
  "The cumulative frequency of the next symbol of a distribution of total FT;
it is to be followed by EC-DEC-UPDATE."
  (let* ((ext (floor (rd-rng rd) ft))
         (s (floor (rd-val rd) ext)))
    (setf (rd-ext rd) ext)
    (- ft (min (1+ s) ft))))

(defun ec-decode-bin (rd bits)
  (let* ((ft (ash 1 bits))
         (ext (ash (rd-rng rd) (- bits)))
         (s (floor (rd-val rd) ext)))
    (setf (rd-ext rd) ext)
    (- ft (min (1+ s) ft))))

(defun ec-dec-update (rd fl fh ft)
  (let* ((ext (rd-ext rd))
         (s (* ext (- ft fh))))
    (decf (rd-val rd) s)
    (setf (rd-rng rd) (if (> fl 0) (* ext (- fh fl)) (- (rd-rng rd) s)))
    (normalize rd)))

(defun ec-dec-bit-logp (rd logp)
  "A bit whose probability of being 1 is 1/2^LOGP, as T or NIL."
  (let* ((r (rd-rng rd)) (d (rd-val rd)) (s (ash r (- logp))) (ret (< d s)))
    (unless ret (setf (rd-val rd) (- d s)))
    (setf (rd-rng rd) (if ret s (- r s)))
    (normalize rd)
    ret))

(defun ec-dec-icdf (rd icdf ftb &optional (offset 0))
  "The next symbol of the inverse cumulative distribution ICDF (from OFFSET)
of 2^FTB."
  (let* ((s (rd-rng rd)) (d (rd-val rd)) (r (ash s (- ftb))) (ret -1) (tt 0))
    (loop do (setf tt s)
             (incf ret)
             (setf s (* r (aref icdf (+ offset ret))))
          while (< d s))
    (setf (rd-val rd) (- d s)
          (rd-rng rd) (- tt s))
    (normalize rd)
    ret))

(defun ec-dec-bits (rd bits)
  "BITS raw bits from the end of the frame."
  (let ((window (rd-end-window rd)) (available (rd-nend-bits rd)))
    (when (< available bits)
      (loop do (setf window (logior window (ash (read-byte-back rd) available)))
               (incf available 8)
            while (<= available 24)))
    (let ((ret (logand window (1- (ash 1 bits)))))
      (setf (rd-end-window rd) (logand (ash window (- bits)) #xFFFFFFFF)
            (rd-nend-bits rd) (- available bits))
      (incf (rd-nbits-total rd) bits)
      ret)))

(defun ec-dec-uint (rd ft)
  "An integer below FT, of equal probabilities."
  (decf ft)
  (let ((ftb (ec-ilog ft)))
    (if (> ftb 8)
        (let* ((ftb (- ftb 8))
               (ft1 (1+ (ash ft (- ftb))))
               (s (ec-decode rd ft1)))
          (ec-dec-update rd s (1+ s) ft1)
          (let ((tt (logior (ash s ftb) (ec-dec-bits rd ftb))))
            (if (<= tt ft)
                tt
                (progn (setf (rd-error rd) t) ft))))
        (let* ((ft (1+ ft)) (s (ec-decode rd ft)))
          (ec-dec-update rd s (1+ s) ft)
          s))))

(defun ec-tell (rd)
  "The number of bits read so far, rounded up."
  (- (rd-nbits-total rd) (ec-ilog (rd-rng rd))))

(defparameter *tell-correction* #(35733 38967 42495 46340 50535 55109 60097 65535))

(defun ec-tell-frac (rd)
  "The number of bits read so far, in eighths of a bit."
  (let* ((nbits (* (rd-nbits-total rd) 8))
         (l (ec-ilog (rd-rng rd)))
         (r (ash (rd-rng rd) (- 16 l)))
         (b (- (ash r -12) 8)))
    (when (> r (aref *tell-correction* b)) (incf b))
    (- nbits (+ (* l 8) b))))
