;;;; The VP8 decoder.  vp8-170x126.ivf was encoded by Chrome's VideoEncoder
;;;; (a key frame and 29 inter frames of moving shapes, text and a
;;;; checkerboard); the sums are of the planes that Chrome's VideoDecoder
;;;; made of it, so the decoder has to match libvpx to the bit.

(defpackage :clairn-tests/media/vp8
  (:use :cl :clairn.util :clairn.test)
  (:import-from :clairn-tests/media/demux #:media-file)
  (:import-from :clairn/media #:media-frames)
  (:import-from :clairn/platform #:read-file-octets)
  (:import-from :clairn/media/container)
  (:import-from :clairn/media/vp8))

(in-package :clairn-tests/media/vp8)

(defun vp8-pixel (rgba width x y)
  (let ((o (* 4 (+ x (* y width)))))
    (list (aref rgba o) (aref rgba (+ o 1)) (aref rgba (+ o 2)) (aref rgba (+ o 3)))))

(defun near-colour-p (expected actual)
  (every (lambda (e a) (<= (abs (- e a)) 8)) expected actual))

(defun decode-webm (name)
  "The decoded frames of a WebM file, as lists (rgba width height)."
  (let* ((m (media-file name))
         (data (clairn/media/container::media-data m))
         (decoder (clairn.media:make-vp8-decoder)))
    (map 'list (lambda (frame)
                 (let ((start (clairn/media/container::frame-offset frame)))
                   (multiple-value-list
                    (clairn.media:vp8-decode-frame
                     decoder data :start start
                                  :end (+ start (clairn/media/container::frame-size frame))))))
         (media-frames m))))

(defun centre-colour (decoded)
  (destructuring-bind (rgba w h) decoded
    (vp8-pixel rgba w (floor w 2) (floor h 2))))

(deftest vp8-key-frames
  (let ((frames (decode-webm "rgb100.webm")))
    (is-equal '(100 100) (rest (first frames)))
    (is-equal (* 100 100 4) (length (first (first frames))))
    (is (near-colour-p '(255 0 0 255) (centre-colour (first frames))))
    (is (near-colour-p '(0 153 0 255) (centre-colour (second frames))))
    (is (near-colour-p '(0 0 255 255) (centre-colour (third frames)))))
  (let ((frames (decode-webm "2x2-green.webm")))
    (is-equal '(2 2) (rest (first frames)))
    (is (near-colour-p '(0 128 0 255) (centre-colour (first frames))))))

(deftest vp8-inter-frames
  (let ((frames (decode-webm "white.webm")))
    (is-equal 300 (length frames))
    (is (every (lambda (f) (near-colour-p '(255 255 255 255) (centre-colour f))) frames))))

(deftest vp8-size-change
  ;; red at 400x300, then a key frame of green at 200x150
  (let ((frames (decode-webm "400x300-red-resize-200x150-green.webm")))
    (is-equal '(400 300) (rest (first frames)))
    (is (near-colour-p '(255 0 0 255) (centre-colour (first frames))))
    (is-equal '(200 150) (rest (car (last frames))))
    (is (near-colour-p '(0 128 0 255) (centre-colour (car (last frames)))))))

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

(defun vp8-planes-sum (decoder)
  "An Adler-32 of the visible Y, U and V of the last frame, as (b a)."
  (let* ((img (clairn/media/vp8::dec-current decoder))
         (w (clairn/media/vp8::dec-width decoder))
         (h (clairn/media/vp8::dec-height decoder))
         (cw (ceiling w 2))
         (ch (ceiling h 2))
         (a 1) (b 0))
    (flet ((add (buf origin stride pw ph)
             (dotimes (y ph)
               (dotimes (x pw)
                 (setf a (mod (+ a (aref buf (+ origin (* y stride) x))) 65521)
                       b (mod (+ b a) 65521))))))
      (add (clairn/media/vp8::img-y img) (clairn/media/vp8::img-yo img)
           (clairn/media/vp8::img-ys img) w h)
      (add (clairn/media/vp8::img-u img) (clairn/media/vp8::img-co img)
           (clairn/media/vp8::img-cs img) cw ch)
      (add (clairn/media/vp8::img-v img) (clairn/media/vp8::img-co img)
           (clairn/media/vp8::img-cs img) cw ch))
    (list b a)))

(defparameter *vp8-chrome-sums*
  '((8725 15487) (39317 56366) (8597 21167) (29119 46582) (44097 6249) (14584 19984)
    (64163 59510) (39721 26518) (37539 42171) (14793 10624) (63759 48673) (27171 29071)
    (34602 26143) (40819 47252) (16019 29253) (61214 50320) (41237 49851) (62107 582)
    (37980 17204) (20876 11361) (57520 6533) (57528 4141) (41980 11140) (18076 57862)
    (5214 54599) (25693 45700) (35282 52290) (2307 53291) (5909 40346) (22970 29433)))

(deftest vp8-matches-libvpx
  (let* ((octets (read-file-octets "tests/data/media/vp8-170x126.ivf"))
         (decoder (clairn.media:make-vp8-decoder))
         (sums (loop for (start . end) in (ivf-frames octets)
                     collect (multiple-value-bind (rgba w h)
                                 (clairn.media:vp8-decode-frame decoder octets :start start :end end)
                               (is-equal (list (* 170 126 4) 170 126) (list (length rgba) w h))
                               (vp8-planes-sum decoder)))))
    (is-equal 30 (length sums))
    (is-equal *vp8-chrome-sums* sums)))

(deftest vp8-key-frame-sizes
  ;; the size a key frame says, without decoding it; NIL for inter frames
  (let* ((octets (read-file-octets "tests/data/media/vp8-170x126.ivf"))
         (frames (ivf-frames octets)))
    (is-equal '(170 126)
              (multiple-value-list
               (clairn.media:vp8-key-frame-size octets :start (car (first frames))
                                                       :end (cdr (first frames)))))
    (is (null (clairn.media:vp8-key-frame-size octets :start (car (second frames))
                                                      :end (cdr (second frames)))))))

(deftest vp8-frame-size-limit
  ;; a key frame that says 16383x16383 is an error before anything is
  ;; allocated for it
  (let* ((octets (read-file-octets "tests/data/media/vp8-170x126.ivf"))
         (frame (first (ivf-frames octets)))
         (data (subseq octets (car frame) (cdr frame))))
    (setf (aref data 6) #xFF (aref data 7) #x3F (aref data 8) #xFF (aref data 9) #x3F)
    (is (> (* 16383 16383) clairn.media:+vp8-max-pixels+))
    (is (handler-case (progn (clairn.media:vp8-decode-frame (clairn.media:make-vp8-decoder) data) nil)
          (clairn/media/vp8:vp8-error (e) (search "too large" (princ-to-string e)))))))

(deftest vp8-bad-data
  (flet ((fails-p (octets)
           (handler-case (progn (clairn.media:vp8-decode-frame (clairn.media:make-vp8-decoder) octets)
                                nil)
             (error () t))))
    (is (fails-p (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; a key frame without its start code
    (is (fails-p (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)))
    ;; an inter frame before any key frame
    (is (fails-p (make-array 20 :element-type '(unsigned-byte 8) :initial-element 1)))
    ;; a key frame cut short
    (let* ((octets (read-file-octets "tests/data/media/vp8-170x126.ivf"))
           (first-frame (first (ivf-frames octets))))
      (is (fails-p (subseq octets (car first-frame) (+ (car first-frame) 40)))))))
