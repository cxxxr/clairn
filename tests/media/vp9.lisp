;;;; The VP9 decoder.  The clips were encoded by Chrome's VideoEncoder
;;;; (moving shapes, text and a checkerboard): vp9-98x66-key.ivf is 4 key
;;;; frames, vp9-170x126.ivf (and the same frames in vp9-170x126.webm) a key
;;;; frame and 7 inter frames with segmentation, switchable filters and
;;;; motion vectors of 1/8 pixel, and vp9-520x80.ivf has 2 tile columns.
;;;; The sums are of the planes that Chrome's VideoDecoder made of them, so
;;;; the decoder has to match libvpx to the bit.

(defpackage :clairn-tests/media/vp9
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/media/demux #:media-file)
  (:import-from :clairn-tests/media/vp8 #:ivf-frames)
  (:import-from :clairn/media #:media-frames)
  (:import-from :clairn/platform #:read-file-octets)
  (:import-from :clairn/media/container)
  (:import-from :clairn/media/vp9))

(in-package :clairn-tests/media/vp9)

(defun vp9-planes-sum (decoder)
  "An Adler-32 of the visible Y, U and V of the last frame, as (b a)."
  (let* ((img (clairn/media/vp9::dec-current decoder))
         (w (clairn/media/vp9::img-width img))
         (h (clairn/media/vp9::img-height img))
         (a 1) (b 0))
    (flet ((add (buf stride pw ph)
             (dotimes (y ph)
               (dotimes (x pw)
                 (setf a (mod (+ a (aref buf (+ (* y stride) x))) 65521)
                       b (mod (+ b a) 65521))))))
      (add (clairn/media/vp9::img-y img) (clairn/media/vp9::img-ys img) w h)
      (add (clairn/media/vp9::img-u img) (clairn/media/vp9::img-cs img) (ceiling w 2) (ceiling h 2))
      (add (clairn/media/vp9::img-v img) (clairn/media/vp9::img-cs img) (ceiling w 2) (ceiling h 2)))
    (list b a)))

(defun ivf-sums (name width height)
  "The sums of the frames of the IVF file NAME, checking the size of each."
  (let ((octets (read-file-octets (concatenate 'string "tests/data/media/" name)))
        (decoder (clairn/media:make-vp9-decoder)))
    (loop for (start . end) in (ivf-frames octets)
          collect (multiple-value-bind (rgba w h)
                      (clairn/media:vp9-decode-frame decoder octets :start start :end end)
                    (is-equal (list (* width height 4) width height) (list (length rgba) w h))
                    (vp9-planes-sum decoder)))))

(defparameter *vp9-170x126-sums*
  '((24195 6110) (36922 32203) (56380 62160) (57377 21307) (50851 47401) (16505 13253)
    (38777 50152) (57293 19278)))

(deftest vp9-key-frames-match-libvpx
  (is-equal '((29960 48791) (39764 52664) (32208 58739) (56730 821))
            (ivf-sums "vp9-98x66-key.ivf" 98 66)))

(deftest vp9-inter-frames-match-libvpx
  (is-equal *vp9-170x126-sums* (ivf-sums "vp9-170x126.ivf" 170 126)))

(deftest vp9-tiles-match-libvpx
  (is-equal '((44054 30373) (13261 51357) (37776 16159) (47638 56960))
            (ivf-sums "vp9-520x80.ivf" 520 80)))

(deftest vp9-webm
  ;; the frames of a WebM file, through the demuxer
  (let* ((m (media-file "vp9-170x126.webm"))
         (data (clairn/media/container::media-data m))
         (decoder (clairn/media:make-vp9-decoder))
         (frames (media-frames m)))
    (is-equal :vp9 (clairn/media:media-video-codec m))
    (is-equal 8 (length frames))
    (is (clairn/media:frame-key (aref frames 0)))
    (is-equal *vp9-170x126-sums*
              (map 'list (lambda (frame)
                           (let ((start (clairn/media:frame-offset frame)))
                             (clairn/media:vp9-decode-frame
                              decoder data :start start
                                           :end (+ start (clairn/media:frame-size frame)))
                             (vp9-planes-sum decoder)))
                   frames))))

(deftest vp9-key-frame-sizes
  ;; the size a key frame says, without decoding it; NIL for inter frames
  (let* ((octets (read-file-octets "tests/data/media/vp9-170x126.ivf"))
         (frames (ivf-frames octets)))
    (is-equal '(170 126)
              (multiple-value-list
               (clairn/media:vp9-key-frame-size octets :start (car (first frames))
                                                       :end (cdr (first frames)))))
    (is (null (clairn/media:vp9-key-frame-size octets :start (car (second frames))
                                                      :end (cdr (second frames)))))))

(deftest vp9-frame-size-limit
  ;; a key frame that says 65536x65536 is an error before anything is
  ;; allocated for it
  (let* ((octets (read-file-octets "tests/data/media/vp9-98x66-key.ivf"))
         (frame (first (ivf-frames octets)))
         (data (subseq octets (car frame) (cdr frame))))
    ;; the sizes less one are the 32 bits from bit 36
    (setf (aref data 4) (logior (aref data 4) #x0F)
          (aref data 5) #xFF (aref data 6) #xFF (aref data 7) #xFF
          (aref data 8) (logior (aref data 8) #xF0))
    (is (> (* 65536 65536) clairn/media:+vp9-max-pixels+))
    (is (handler-case (progn (clairn/media:vp9-decode-frame (clairn/media:make-vp9-decoder) data) nil)
          (clairn/media/vp9:vp9-error (e) (search "too large" (princ-to-string e)))))))

(deftest vp9-bad-data
  (flet ((fails-p (octets)
           (handler-case (progn (clairn/media:vp9-decode-frame (clairn/media:make-vp9-decoder) octets)
                                nil)
             (clairn/media/vp9:vp9-error () t))))
    (is (fails-p (make-array 0 :element-type '(unsigned-byte 8))))
    ;; no frame marker
    (is (fails-p (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; a key frame without its sync code
    (is (fails-p (make-array 20 :element-type '(unsigned-byte 8) :initial-element #x80)))
    ;; an inter frame before any key frame
    (is (fails-p (make-array 20 :element-type '(unsigned-byte 8) :initial-element #x86)))
    ;; a key frame cut short
    (let* ((octets (read-file-octets "tests/data/media/vp9-98x66-key.ivf"))
           (first-frame (first (ivf-frames octets))))
      (is (fails-p (subseq octets (car first-frame) (+ (car first-frame) 20)))))))
