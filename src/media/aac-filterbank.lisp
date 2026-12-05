;;;; The filter bank of AAC (ISO/IEC 14496-3, 4.6.11): the inverse MDCT of
;;;; the long (2048) and the short (256) windows, the window shapes (sine and
;;;; Kaiser-Bessel derived), the window sequences and the overlap and add of
;;;; the halves of consecutive frames.
;;;;
;;;; The inverse MDCT of N outputs is computed with a complex FFT of N/4
;;;; points, rotated before and after (the algorithm of FFmpeg's
;;;; ff_imdct_half); the tests check it against the sum of the definition.

(defpackage :clairn/media/aac-filterbank
  (:use :cl :clairn/util)
  (:export #:imdct #:make-filterbank #:filterbank-run #:filterbank-reset
           #:+only-long+ #:+long-start+ #:+eight-short+ #:+long-stop+))
(in-package :clairn/media/aac-filterbank)

(deftype floats () '(simple-array single-float (*)))

(defconstant +only-long+ 0)
(defconstant +long-start+ 1)
(defconstant +eight-short+ 2)
(defconstant +long-stop+ 3)

(defun make-floats (n)
  (make-array n :element-type 'single-float :initial-element 0f0))

;;; ---- the inverse MDCT

(defstruct (imdct-plan (:constructor %make-imdct-plan))
  (n 0 :type fixnum)
  (tcos (make-floats 0) :type floats)   ; the rotations, N/4 of them
  (tsin (make-floats 0) :type floats)
  (fft-cos (make-floats 0) :type floats) ; the twiddles of the FFT, N/8
  (fft-sin (make-floats 0) :type floats)
  (bitrev #() :type simple-vector)
  (re (make-floats 0) :type floats)     ; the FFT's work
  (im (make-floats 0) :type floats))

(defun make-imdct-plan (n)
  (let* ((n4 (floor n 4))
         (plan (%make-imdct-plan :n n :tcos (make-floats n4) :tsin (make-floats n4)
                                 :fft-cos (make-floats (floor n4 2))
                                 :fft-sin (make-floats (floor n4 2))
                                 :bitrev (make-array n4) :re (make-floats n4)
                                 :im (make-floats n4)))
         (bits (1- (integer-length n4))))
    (dotimes (i n4)
      (let ((alpha (/ (* 2 pi (+ i 1/8)) n)))
        (setf (aref (imdct-plan-tcos plan) i) (coerce (- (cos alpha)) 'single-float)
              (aref (imdct-plan-tsin plan) i) (coerce (- (sin alpha)) 'single-float)))
      (let ((r 0))
        (dotimes (b bits) (when (logbitp b i) (setf r (logior r (ash 1 (- bits 1 b))))))
        (setf (svref (imdct-plan-bitrev plan) i) r)))
    (dotimes (i (floor n4 2))
      (let ((angle (/ (* 2 pi i) n4)))
        (setf (aref (imdct-plan-fft-cos plan) i) (coerce (cos angle) 'single-float)
              (aref (imdct-plan-fft-sin plan) i) (coerce (sin angle) 'single-float))))
    plan))

(defun fft (plan)
  "The complex FFT, in place, of the RE and IM of PLAN (in bit-reversed order),
with the exponent positive: Z[k] = sum z[j] exp(2 pi i j k / n)."
  (let* ((re (imdct-plan-re plan)) (im (imdct-plan-im plan))
         (wc (imdct-plan-fft-cos plan)) (ws (imdct-plan-fft-sin plan))
         (n (length re)))
    (declare (type floats re im wc ws) (fixnum n))
    (let ((size 2))
      (declare (fixnum size))
      (loop while (<= size n)
            do (let ((half (ash size -1)) (step (floor n size)))
                 (declare (fixnum half step))
                 (loop for start of-type fixnum from 0 below n by size
                       do (dotimes (j half)
                            (let* ((c (aref wc (* j step))) (s (aref ws (* j step)))
                                   (a (+ start j)) (b (+ a half))
                                   (br (aref re b)) (bi (aref im b))
                                   (tr (- (* br c) (* bi s)))
                                   (ti (+ (* br s) (* bi c))))
                              (declare (single-float c s br bi tr ti) (fixnum a b))
                              (setf (aref re b) (- (aref re a) tr)
                                    (aref im b) (- (aref im a) ti)
                                    (aref re a) (+ (aref re a) tr)
                                    (aref im a) (+ (aref im a) ti)))))
                 (setf size (* size 2)))))))

(defun imdct (plan in in-start out)
  "The N outputs into OUT of the inverse MDCT of the N/2 coefficients of IN
from IN-START: out[n] = sum X[k] cos(2 pi/N (n + N/4 + 1/2)(k + 1/2)), without
the 2/N of the standard."
  (declare (type floats in out) (fixnum in-start))
  (let* ((n (imdct-plan-n plan)) (n2 (ash n -1)) (n4 (ash n -2)) (n8 (ash n -3))
         (tcos (imdct-plan-tcos plan)) (tsin (imdct-plan-tsin plan))
         (bitrev (imdct-plan-bitrev plan))
         (re (imdct-plan-re plan)) (im (imdct-plan-im plan)))
    (declare (fixnum n n2 n4 n8) (type floats tcos tsin re im))
    ;; rotate the pairs (X[N/2-1-2k], X[2k]) into the FFT's input
    (dotimes (k n4)
      (let ((x2 (aref in (+ in-start (- n2 1 (* 2 k)))))
            (x1 (aref in (+ in-start (* 2 k))))
            (c (aref tcos k)) (s (aref tsin k))
            (j (svref bitrev k)))
        (declare (single-float x1 x2 c s) (fixnum j))
        ;; (negated: the rotations of FFmpeg give the transform's negative)
        (setf (aref re j) (- (* x1 s) (* x2 c))
              (aref im j) (- (+ (* x2 s) (* x1 c))))))
    (fft plan)
    ;; rotate back; the middle half of the output (N/4 .. 3N/4) is the
    ;; real and imaginary parts in turn
    (dotimes (k n8)
      (let* ((a (- n8 k 1)) (b (+ n8 k))
             (ar (aref re a)) (ai (aref im a)) (br (aref re b)) (bi (aref im b))
             (r0 (- (* ai (aref tsin a)) (* ar (aref tcos a))))
             (i1 (+ (* ai (aref tcos a)) (* ar (aref tsin a))))
             (r1 (- (* bi (aref tsin b)) (* br (aref tcos b))))
             (i0 (+ (* bi (aref tcos b)) (* br (aref tsin b)))))
        (declare (fixnum a b) (single-float ar ai br bi r0 i1 r1 i0))
        (setf (aref out (+ n4 (* 2 a))) r0 (aref out (+ n4 (* 2 a) 1)) i0
              (aref out (+ n4 (* 2 b))) r1 (aref out (+ n4 (* 2 b) 1)) i1)))
    ;; the other quarters by the symmetries of the transform
    (dotimes (k n4)
      (setf (aref out k) (- (aref out (- n2 k 1)))
            (aref out (- n k 1)) (aref out (+ n2 k))))
    out))

;;; ---- the windows

(defun bessel-i0 (x)
  (let ((sum 1d0) (term 1d0) (q (/ x 2d0)))
    (loop for k from 1 to 60
          do (setf term (* term (/ q k)))
             (incf sum (* term term)))
    sum))

(defun rising-window (shape n)
  "The rising half (N/2 values) of the window of N of SHAPE (0 sine, 1 KBD)."
  (let ((w (make-floats (floor n 2))))
    (if (zerop shape)
        (dotimes (i (floor n 2))
          (setf (aref w i) (coerce (sin (* (/ pi n) (+ i 0.5d0))) 'single-float)))
        (let ((alpha (if (= n 2048) 4d0 6d0))
              (kernel (make-array (1+ (floor n 2))))
              (total 0d0) (sum 0d0))
          (dotimes (p (1+ (floor n 2)))
            (let ((r (/ (- p (/ n 4d0)) (/ n 4d0))))
              (setf (aref kernel p) (bessel-i0 (* pi alpha (sqrt (max 0d0 (- 1d0 (* r r)))))))
              (incf total (aref kernel p))))
          (dotimes (i (floor n 2))
            (incf sum (aref kernel i))
            (setf (aref w i) (coerce (sqrt (/ sum total)) 'single-float)))))
    w))

(defvar *windows* nil)

(defun windows ()
  "#(long-sine long-kbd short-sine short-kbd), the rising halves."
  (or *windows*
      (setf *windows* (vector (rising-window 0 2048) (rising-window 1 2048)
                              (rising-window 0 256) (rising-window 1 256)))))

(defvar *plans* nil)

(defun plans ()
  (or *plans* (setf *plans* (cons (make-imdct-plan 2048) (make-imdct-plan 256)))))

;;; ---- one channel

(defstruct (filterbank (:constructor make-filterbank ()))
  (overlap (make-floats 1024) :type floats)  ; the second half of the last frame
  (shape 0 :type fixnum)                     ; the window shape of the last frame
  (buffer (make-floats 2048) :type floats)
  (short (make-floats 256) :type floats))

(defun filterbank-reset (bank)
  (fill (filterbank-overlap bank) 0f0)
  (setf (filterbank-shape bank) 0))

(defun filterbank-run (bank spec sequence shape out out-start)
  "Turn the 1024 coefficients SPEC of a frame (the 8 short windows one after
another for an eight-short SEQUENCE) into 1024 samples at OUT-START of OUT;
the window's rising half has the shape of the last frame and its falling
half SHAPE."
  (declare (type floats spec out) (fixnum sequence shape out-start))
  (let* ((buf (filterbank-buffer bank)) (overlap (filterbank-overlap bank))
         (windows (windows))
         (prev (filterbank-shape bank))
         (long-rise (svref windows prev)) (long-fall (svref windows shape))
         (short-rise (svref windows (+ 2 prev))) (short-fall (svref windows (+ 2 shape)))
         (short-cur (svref windows (+ 2 shape))))
    (declare (type floats buf overlap long-rise long-fall short-rise short-fall short-cur))
    (if (= sequence +eight-short+)
        (let ((tmp (filterbank-short bank)) (plan (cdr (plans))))
          (declare (type floats tmp))
          (fill buf 0f0)
          (dotimes (w 8)
            (imdct plan spec (* w 128) tmp)
            (let ((rise (if (zerop w) short-rise short-cur))
                  (base (+ 448 (* 128 w))))
              (declare (type floats rise) (fixnum base))
              (dotimes (i 128)
                (incf (aref buf (+ base i)) (* (aref tmp i) (aref rise i)))
                (incf (aref buf (+ base 128 i))
                      (* (aref tmp (+ 128 i)) (aref short-fall (- 127 i))))))))
        (progn
          (imdct (car (plans)) spec 0 buf)
          ;; the rising half
          (if (= sequence +long-stop+)
              (dotimes (i 1024)
                (setf (aref buf i)
                      (cond ((< i 448) 0f0)
                            ((< i 576) (* (aref buf i) (aref short-rise (- i 448))))
                            (t (aref buf i)))))
              (dotimes (i 1024)
                (setf (aref buf i) (* (aref buf i) (aref long-rise i)))))
          ;; the falling half
          (if (= sequence +long-start+)
              (dotimes (i 1024)
                (let ((j (+ 1024 i)))
                  (setf (aref buf j)
                        (cond ((< i 448) (aref buf j))
                              ((< i 576) (* (aref buf j) (aref short-fall (- 575 i))))
                              (t 0f0)))))
              (dotimes (i 1024)
                (let ((j (+ 1024 i)))
                  (setf (aref buf j) (* (aref buf j) (aref long-fall (- 1023 i)))))))))
    (dotimes (i 1024)
      (setf (aref out (+ out-start i)) (+ (aref buf i) (aref overlap i))
            (aref overlap i) (aref buf (+ 1024 i))))
    (setf (filterbank-shape bank) shape)
    out))
