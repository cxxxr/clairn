;;;; The H.264 decoder.  The .avc files are a u32 length and the avcC, then
;;;; a u32 length and each sample (decode order).  h264-baseline-170x126.avc
;;;; was encoded by Chrome's VideoEncoder (Constrained Baseline, CAVLC, P);
;;;; h264-high-320x240.avc is the samples of WPT's dummy_video.mp4 (x264,
;;;; High, CABAC, B frames, the 8x8 transform).  The sums are Adler-32 of the
;;;; visible Y, U and V planes that Chrome's VideoDecoder made of them, so the
;;;; decoder has to match FFmpeg to the bit.

(defpackage :clairn-tests/media/h264
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/platform #:read-file-octets)
  (:import-from :clairn/media/h264))

(in-package :clairn-tests/media/h264)

(defparameter *baseline-sums*
  '((58983 8694) (21281 42391) (52695 9043) (53152 34253) (33587 63097) (35085 27538) (638 58277) (42321 23826) (7578 53233) (39448 19481) (61491 30409) (64541 38538) (56659 44396) (11700 54178) (51017 60599) (46594 59132) (32084 12106) (24931 20907) (56743 30495) (22228 4016) (44937 41406) (42700 11951) (58273 55171) (26425 31874) (58562 8919) (7023 49705) (38363 49600) (25020 18053) (41959 42567) (18123 799) ))

(defparameter *high-sums*
  '((16280 58412) (46551 21763) (22603 29556) (36853 38506) (49580 44179) (9983 31669) (23390 64116) (44586 46919) (26739 63994) (64671 862) (12776 55150) (10635 62730) (30364 31376) (1761 7521) (39380 13953) (21493 13284) (26842 65019) (14323 33711) (18821 5081) (22457 29906) (4283 35114) (57559 33444) (5266 12238) (14535 22909) (17388 62480) (15415 11992) (58663 38780) (4089 24655) (49294 43675) (25351 45771) (33925 21166) (26410 49035) (64840 56836) (42614 1549) (18959 5407) (19228 59811) (8776 28440) (36595 10247) (45052 30256) (24534 31896) (63021 23568) (9308 31772) (41072 62996) (13057 42490) (59226 48595) (22719 48734) (53916 36240) (25443 2903) (14494 40917) (40203 3913) (40487 6889) (59411 9445) (7282 51271) (48845 57101) (35139 31650) (30867 45140) (2866 12879) (27141 11400) (6231 60037) (28917 32512) (47697 11543) (7750 57280) (9548 1893) (191 12886) (27066 18083) (43904 16947) (3582 6636) (37392 35193) (39456 6654) (13874 36141) (40254 36820) (57306 39880) (54052 48049) (20086 39829) (63614 30981) (51603 53984) (45125 6640) (63957 55571) (49270 10217) (39595 10552) (49537 38130) (42599 46941) (25006 13688) (2221 53764) (27252 63601) (36174 64960) (40565 50770) (58572 16431) (4400 15481) (33663 18350) ))

(defun be32 (v p)
  (logior (ash (aref v p) 24) (ash (aref v (+ p 1)) 16) (ash (aref v (+ p 2)) 8) (aref v (+ p 3))))

(defun plane-sums (pic)
  "Adler-32 (b a) of the visible planes of PIC."
  (let* ((sps (clairn/media/h264::pic-sps pic))
         (w (* 16 (clairn/media/h264::sps-mb-width sps)))
         (x0 (clairn/media/h264::sps-crop-left sps))
         (y0 (clairn/media/h264::sps-crop-top sps))
         (vw (- w x0 (clairn/media/h264::sps-crop-right sps)))
         (vh (- (* 16 (clairn/media/h264::sps-mb-height sps)) y0
                (clairn/media/h264::sps-crop-bottom sps)))
         (a 1) (b 0))
    (flet ((add (plane sx sy cw ch stride)
             (dotimes (y ch)
               (dotimes (x cw)
                 (setf a (mod (+ a (aref plane (+ sx x (* (+ sy y) stride)))) 65521)
                       b (mod (+ b a) 65521))))))
      (add (clairn/media/h264::pic-y pic) x0 y0 vw vh w)
      (add (clairn/media/h264::pic-u pic) (ash x0 -1) (ash y0 -1) (ceiling vw 2) (ceiling vh 2) (ash w -1))
      (add (clairn/media/h264::pic-v pic) (ash x0 -1) (ash y0 -1) (ceiling vw 2) (ceiling vh 2) (ash w -1)))
    (list b a)))

(defun decode-file (name)
  "The plane sums of the pictures decoded from each sample of NAME."
  (let* ((v (read-file-octets (concatenate 'string "tests/data/media/" name)))
         (n (be32 v 0))
         (dec (clairn/media/h264:make-h264-decoder v :start 4 :end (+ 4 n)))
         (p (+ 4 n))
         (out '()))
    (loop while (< p (length v))
          do (let ((len (be32 v p)))
               (let ((pic (clairn/media/h264::decode-sample dec v (+ p 4) (+ p 4 len))))
                 (push (and pic (plane-sums pic)) out))
               (incf p (+ 4 len))))
    (nreverse out)))

(deftest h264-baseline-cavlc
  (is (equal *baseline-sums* (decode-file "h264-baseline-170x126.avc"))))

(deftest h264-high-cabac-b-frames
  (is (equal *high-sums* (decode-file "h264-high-320x240.avc"))))

(deftest h264-rgba-and-errors
  (let* ((v (read-file-octets "tests/data/media/h264-baseline-170x126.avc"))
         (n (be32 v 0))
         (dec (clairn/media:make-h264-decoder v :start 4 :end (+ 4 n))))
    (multiple-value-bind (rgba w h)
        (clairn/media:h264-decode-frame dec v :start (+ 8 n) :end (+ 8 n (be32 v (+ 4 n))))
      (is (= w 170))
      (is (= h 126))
      (is (= (length rgba) (* 4 170 126)))))
  (is (handler-case (progn (clairn/media:make-h264-decoder (make-octets 3)) nil)
        (clairn/media:h264-error () t))))
