;;;; The AV1 decoder (AV1 Bitstream & Decoding Process Specification, with
;;;; its errata): Main profile, 8-bit 4:2:0.  The decoding itself is in
;;;; av1-decode.lisp and the files it uses; this file keeps the state of each
;;;; decoder and turns the frames it shows into RGBA.
;;;;
;;;; The specification's variables are specials (av1-state.lisp).  A decoder
;;;; holds their values between frames, and decoding a frame binds them with
;;;; PROGV, so that two decoders do not see each other's state.

(defpackage :clairn/media/av1
  (:use :cl :clairn/util)
  (:import-from :clairn/media/av1-common #:av1-error #:av1-fail)
  (:import-from :clairn/media/av1-state #:+av1-state-variables+
                #:*obu-type* #:*obu-has-size-field*
                #:*max-frame-width-minus-1* #:*max-frame-height-minus-1*
                #:*matrix-coefficients* #:*color-range* #:*mono-chrome*
                #:*subsampling-x* #:*subsampling-y*)
  (:import-from :clairn/media/av1-cdf #:start-bits #:get-position #:read-leb128
                #:*bit-position* #:*bit-end*)
  (:import-from :clairn/media/av1-decode #:allocate-decoder-arrays #:open-bitstream-unit
                #:obu-header #:sequence-header-obu #:*output-frame*
                #:+av1-decoder-variables+ #:+av1-max-pixels+)
  (:export #:make-av1-decoder #:av1-decode-frame #:av1-decode-planes #:av1-frame-size
           #:av1-error #:+av1-max-pixels+))
(in-package :clairn/media/av1)

(defvar *catch-errors* t
  "Whether errors other than av1-error become av1-error (nil to debug).")

(defun decoder-variables ()
  (remove-duplicates (append +av1-state-variables+ +av1-decoder-variables+)))

(defstruct (av1-decoder (:constructor %make-av1-decoder))
  (variables (decoder-variables))
  (values nil))

(defun make-av1-decoder ()
  (let ((decoder (%make-av1-decoder)))
    (setf (av1-decoder-values decoder)
          (let ((variables (av1-decoder-variables decoder)))
            (progv variables (make-list (length variables) :initial-element nil)
              (allocate-decoder-arrays)
              (mapcar #'symbol-value variables))))
    decoder))

(defmacro with-decoder-state ((decoder) &body body)
  "Runs BODY with the variables bound to the values DECODER holds, and keeps
the values they have when BODY returns."
  (let ((d (gensym)) (vars (gensym)))
    `(let* ((,d ,decoder)
            (,vars (av1-decoder-variables ,d)))
       (progv ,vars (av1-decoder-values ,d)
         (unwind-protect (progn ,@body)
           (setf (av1-decoder-values ,d) (mapcar #'symbol-value ,vars)))))))

(defun av1-decode-planes (decoder octets &key (start 0) (end (length octets)))
  "Decodes the temporal unit in OCTETS from START to END.  Returns the frame
it shows, as a vector of the Y, U and V planes (2D arrays indexed y x), its
width and its height; nil when it shows no frame.  Signals av1-error for data
it cannot decode."
  (with-decoder-state (decoder)
    (setf *output-frame* nil)
    (start-bits octets start end)
    (handler-bind ((error (lambda (e)
                            (when (and *catch-errors* (not (typep e 'av1-error)))
                              (av1-fail (format nil "bad AV1 data: ~A" e))))))
      (loop while (< (+ (get-position) 7) *bit-end*)
            do (open-bitstream-unit (- (floor *bit-end* 8) (floor (get-position) 8)))))
    (when *output-frame*
      (destructuring-bind (planes w h) *output-frame*
        (values planes w h)))))

(defun clamp-octet (v)
  (max 0 (min 255 v)))

(defun yuv-coefficients ()
  "The matrix of the sequence as 16.16 fixed point: (cr->r cb->g cr->g cb->b)."
  (case *matrix-coefficients*
    ((5 6) '(91881 22554 46802 116130))             ; BT.601
    (9 '(96649 10784 37448 123317))                 ; BT.2020
    (t '(103206 12276 30679 121609))))              ; BT.709

(defun planes-rgba (planes w h)
  (let ((out (make-array (* w h 4) :element-type '(unsigned-byte 8)))
        (yp (aref planes 0)) (up (aref planes 1)) (vp (aref planes 2))
        (sx *subsampling-x*) (sy *subsampling-y*)
        (full (eql *color-range* 1))
        (mono (eql *mono-chrome* 1)))
    (destructuring-bind (cr-r cb-g cr-g cb-b) (yuv-coefficients)
      (dotimes (y h out)
        (dotimes (x w)
          (let* ((l (if full
                        (* 65536 (aref yp y x))
                        (* 76309 (- (aref yp y x) 16))))
                 (u (if mono 0 (- (aref up (ash y (- sy)) (ash x (- sx))) 128)))
                 (v (if mono 0 (- (aref vp (ash y (- sy)) (ash x (- sx))) 128)))
                 (u (if full u (floor (* u 255) 224)))
                 (v (if full v (floor (* v 255) 224)))
                 (o (* 4 (+ x (* y w)))))
            (setf (aref out o) (clamp-octet (ash (+ l (* cr-r v) 32768) -16))
                  (aref out (+ o 1)) (clamp-octet (ash (- (+ l 32768) (* cb-g u) (* cr-g v)) -16))
                  (aref out (+ o 2)) (clamp-octet (ash (+ l (* cb-b u) 32768) -16))
                  (aref out (+ o 3)) 255)))))))

(defun av1-decode-frame (decoder octets &key (start 0) (end (length octets)))
  "Decodes the temporal unit in OCTETS from START to END.  Returns the RGBA
octets of the frame it shows, the width and the height; the octets are nil
when it shows no frame.  Signals av1-error for data it cannot decode."
  (multiple-value-bind (planes w h) (av1-decode-planes decoder octets :start start :end end)
    (if planes
        (values (with-decoder-state (decoder) (planes-rgba planes w h)) w h)
        (values nil 0 0))))

(defun av1-frame-size (octets &key (start 0) (end (length octets)))
  "The largest frame size of the sequence header in OCTETS from START to END,
as the width and the height; nil when there is none."
  (let ((variables (decoder-variables)))
    (progv variables (make-list (length variables) :initial-element nil)
      (allocate-decoder-arrays)
      (start-bits octets start end)
      (handler-case
          (loop while (< (+ (get-position) 15) *bit-end*)
                do (obu-header)
                   (let ((size (if (eql *obu-has-size-field* 1)
                                   (read-leb128)
                                   (return nil)))
                         (payload (get-position)))
                     (when (= *obu-type* 1)
                       (sequence-header-obu)
                       (return (values (1+ *max-frame-width-minus-1*)
                                       (1+ *max-frame-height-minus-1*))))
                     (setf *bit-position* (+ payload (* 8 size)))))
        (error () nil)))))
