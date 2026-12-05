;;;; The AV1 decoder.  The clips in tests/data/media/av1-*.ivf were encoded by
;;;; Chrome's VideoEncoder (codec av01.0.04M.08) from a canvas of moving
;;;; gradients, shapes and text; the sums are of the planes that Chrome's
;;;; VideoDecoder (dav1d) made of them, so the decoder has to match dav1d to
;;;; the bit.

(defpackage :clairn-tests/media/av1
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/platform #:read-file-octets)
  (:import-from :clairn/media/av1 #:make-av1-decoder #:av1-decode-frame #:av1-decode-planes
                #:av1-frame-size #:av1-error))

(in-package :clairn-tests/media/av1)

(defun ivf-frames (octets)
  "The frames of an IVF file, as (start . end) in OCTETS."
  (flet ((u32 (p) (logior (aref octets p) (ash (aref octets (+ p 1)) 8)
                          (ash (aref octets (+ p 2)) 16) (ash (aref octets (+ p 3)) 24))))
    (let ((p (logior (aref octets 6) (ash (aref octets 7) 8)))
          (frames '()))
      (loop while (< (+ p 12) (length octets))
            do (let ((size (u32 p)))
                 (push (cons (+ p 12) (+ p 12 size)) frames)
                 (setf p (+ p 12 size))))
      (nreverse frames))))

(defun planes-sum (planes w h)
  "An Adler-32 of the visible Y, U and V of PLANES, as (b a)."
  (let ((a 1) (b 0))
    (dotimes (i 3)
      (let ((pw (if (= i 0) w (ceiling w 2)))
            (ph (if (= i 0) h (ceiling h 2))))
        (dotimes (y ph)
          (dotimes (x pw)
            (setf a (mod (+ a (aref (aref planes i) y x)) 65521)
                  b (mod (+ b a) 65521))))))
    (list b a)))

(defun clip-sums (name)
  "The sums of the frames of the clip NAME, with the size of each."
  (let ((octets (read-file-octets (format nil "tests/data/media/~A.ivf" name)))
        (decoder (make-av1-decoder)))
    (loop for (start . end) in (ivf-frames octets)
          collect (multiple-value-bind (planes w h)
                      (av1-decode-planes decoder octets :start start :end end)
                    (list w h (and planes (planes-sum planes w h)))))))

(defun chrome-sums (w h sums)
  (mapcar (lambda (sum) (list w h sum)) sums))

(deftest av1-key-frames
  (is-equal (chrome-sums 64 48 '((53481 54924) (875 54348) (32623 48967)))
            (clip-sums "av1-key-64x48")))

(deftest av1-odd-size
  ;; 35x19: the frame ends inside a 4x4 block and the chroma planes are 18x10
  (is-equal (chrome-sums 35 19 '((17453 52196) (52257 7440)))
            (clip-sums "av1-key-odd-35x19")))

(deftest av1-inter-frames
  (is-equal (chrome-sums 170 126 '((29077 39337) (45622 50620) (11393 1866) (26580 29661)
                                   (23305 50388) (57809 11368) (31542 50145) (24559 8402)
                                   (3774 30127) (54207 46923)))
            (clip-sums "av1-inter-170x126")))

(deftest av1-screen-content
  ;; allow_screen_content_tools = 1 (palette and intra block copy may be used)
  (is-equal (chrome-sums 64 48 '((8224 54895) (51156 15784) (65478 47423)))
            (clip-sums "av1-screen-64x48")))

(deftest av1-rgba
  (let* ((octets (read-file-octets "tests/data/media/av1-key-64x48.ivf"))
         (frame (first (ivf-frames octets))))
    (multiple-value-bind (rgba w h)
        (av1-decode-frame (make-av1-decoder) octets :start (car frame) :end (cdr frame))
      (is-equal '(64 48) (list w h))
      (is-equal (* 64 48 4) (length rgba))
      (is (every (lambda (i) (= 255 (aref rgba (+ 3 (* 4 i))))) '(0 100 3071))))))

(deftest av1-sequence-frame-size
  (let* ((octets (read-file-octets "tests/data/media/av1-inter-170x126.ivf"))
         (frames (ivf-frames octets)))
    (is-equal '(170 126)
              (multiple-value-list
               (av1-frame-size octets :start (car (first frames)) :end (cdr (first frames)))))
    ;; an inter frame carries no sequence header
    (is-equal nil (av1-frame-size octets :start (car (second frames)) :end (cdr (second frames))))))

(deftest av1-bad-data
  (let* ((octets (read-file-octets "tests/data/media/av1-key-64x48.ivf"))
         (frame (first (ivf-frames octets))))
    ;; cut short
    (is (handler-case
            (progn (av1-decode-frame (make-av1-decoder) octets
                                     :start (car frame) :end (+ (car frame) 40))
                   nil)
          (av1-error () t)))
    ;; an inter frame without the sequence header and key frame before it
    (let* ((data (read-file-octets "tests/data/media/av1-inter-170x126.ivf"))
           (inter (ivf-frames data)))
      (is (handler-case
              (progn (av1-decode-frame (make-av1-decoder) data
                                       :start (car (second inter)) :end (cdr (second inter)))
                     nil)
            (av1-error () t))))))
