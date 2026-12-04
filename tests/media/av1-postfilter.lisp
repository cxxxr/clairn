;;;; The AV1 in-loop filters: properties that hold for any strength (a
;;;; constant frame stays constant, level 0 changes nothing) and the merged
;;;; loop restoration blocks giving the same output as the 4x4 blocks of the
;;;; specification.

(defpackage :clairn-tests/media/av1-postfilter
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/media/av1-state
                #:*curr-frame* #:*cdef-frame* #:*upscaled-cdef-frame*
                #:*upscaled-curr-frame* #:*lr-frame*
                #:*num-planes* #:*subsampling-x* #:*subsampling-y* #:*bit-depth*
                #:*mi-rows* #:*mi-cols* #:*frame-width* #:*frame-height*
                #:*upscaled-width* #:*use-superres* #:*superres-denom*
                #:*mi-sizes* #:*loopfilter-tx-sizes* #:*skips* #:*ref-frames*
                #:*y-modes* #:*segment-ids*
                #:*delta-lf-multi* #:*loop-filter-level* #:*loop-filter-sharpness*
                #:*loop-filter-delta-enabled* #:*loop-filter-ref-deltas*
                #:*loop-filter-mode-deltas*
                #:*segmentation-enabled* #:*feature-enabled* #:*feature-data*
                #:*cdef-idx* #:*cdef-damping* #:*cdef-y-pri-strength*
                #:*cdef-y-sec-strength* #:*cdef-uv-pri-strength*
                #:*cdef-uv-sec-strength*
                #:*uses-lr* #:*frame-restoration-type* #:*loop-restoration-size*
                #:*lr-type* #:*lr-wiener* #:*lr-sgr-set* #:*lr-sgr-xqd*
                #:*stripe-start-y* #:*stripe-end-y* #:*plane-end-x* #:*plane-end-y*)
  (:import-from :clairn/media/av1-common #:make-frame-planes)
  (:import-from :clairn/media/av1-postfilter
                #:*delta-lfs* #:postfilter-frame #:loop-filter-frame #:cdef-frame
                #:upscaling-process #:loop-restoration-frame #:loop-restore-block
                #:copy-frame))
(in-package :clairn-tests/media/av1-postfilter)

(defmacro with-frame-state ((&key (width 60) (height 56)) &body body)
  "Binds the state for a WIDTH x HEIGHT 8-bit 4:2:0 frame of 4x4 blocks,
every filter at full strength and loop restoration on."
  `(let* ((*num-planes* 3) (*subsampling-x* 1) (*subsampling-y* 1) (*bit-depth* 8)
          (*frame-width* ,width) (*frame-height* ,height)
          (*upscaled-width* ,width) (*use-superres* 0) (*superres-denom* 8)
          (*mi-cols* (* 2 (ceiling *frame-width* 8)))
          (*mi-rows* (* 2 (ceiling *frame-height* 8)))
          (*mi-sizes* (make-array '(64 64) :initial-element 0))
          (*loopfilter-tx-sizes* (make-array '(3 64 64) :initial-element 0))
          (*skips* (make-array '(64 64) :initial-element 0))
          (*ref-frames* (make-array '(64 64 2) :initial-element 0))
          (*y-modes* (make-array '(64 64) :initial-element 0))
          (*segment-ids* (make-array '(64 64) :initial-element 0))
          (*delta-lfs* (make-array '(64 64 4) :initial-element 0))
          (*delta-lf-multi* 0)
          (*loop-filter-level* (vector 63 63 63 63))
          (*loop-filter-sharpness* 0) (*loop-filter-delta-enabled* 1)
          (*loop-filter-ref-deltas* (vector 1 0 0 0 -1 0 -1 -1))
          (*loop-filter-mode-deltas* (vector 0 0))
          (*segmentation-enabled* 0)
          (*feature-enabled* (make-array '(8 8) :initial-element 0))
          (*feature-data* (make-array '(8 8) :initial-element 0))
          (*cdef-idx* (make-array '(64 64) :initial-element 0))
          (*cdef-damping* 6)
          (*cdef-y-pri-strength* (vector 15 4 0 0 0 0 0 0))
          (*cdef-y-sec-strength* (vector 4 2 0 0 0 0 0 0))
          (*cdef-uv-pri-strength* (vector 15 4 0 0 0 0 0 0))
          (*cdef-uv-sec-strength* (vector 4 1 0 0 0 0 0 0))
          (*uses-lr* 1) (*frame-restoration-type* (vector 3 3 3))
          (*loop-restoration-size* (vector 64 32 32))
          (*lr-type* (make-array '(3 8 8) :initial-element 1))
          (*lr-wiener* (make-array '(3 8 8 2 3) :initial-element 0))
          (*lr-sgr-set* (make-array '(3 8 8) :initial-element 0))
          (*lr-sgr-xqd* (make-array '(3 8 8 2) :initial-element 0))
          (*stripe-start-y* 0) (*stripe-end-y* 0) (*plane-end-x* 0) (*plane-end-y* 0)
          (*curr-frame* (make-frame-planes (* 128 (ceiling ,height 128))
                                           (* 128 (ceiling ,width 128)) 1 1))
          (*cdef-frame* nil) (*upscaled-cdef-frame* nil) (*upscaled-curr-frame* nil)
          (*lr-frame* nil))
     ;; Varied block sizes, transform sizes (4x4 to 32x32) and modes.
     (dotimes (r 64)
       (dotimes (c 64)
         (setf (aref *mi-sizes* r c) (mod (+ r (* 3 c)) 10)
               (aref *y-modes* r c) (mod (* r c) 20)
               (aref *ref-frames* r c 0) (mod (+ r c) 3)
               (aref *skips* r c) (mod r 2))
         (dotimes (p 3)
           (setf (aref *loopfilter-tx-sizes* p r c) (mod (floor (+ r c) 3) 4)))))
     (dotimes (p 3)
       (dotimes (i 8)
         (dotimes (j 8)
           (setf (aref *lr-sgr-set* p i j) (mod (+ i (* 5 j) p) 16)
                 (aref *lr-sgr-xqd* p i j 0) (- (mod (* 7 (+ i j)) 60) 30)
                 (aref *lr-sgr-xqd* p i j 1) (mod (* 11 (+ i j)) 50)
                 (aref *lr-type* p i j) (mod (+ i j p) 3))
           (dotimes (pass 2)
             (setf (aref *lr-wiener* p i j pass 0) (if (= p 0) (- (mod (+ i j) 9) 5) 0)
                   (aref *lr-wiener* p i j pass 1) (- (mod (* 3 (+ i j pass)) 39) 23)
                   (aref *lr-wiener* p i j pass 2) (- (mod (* 5 (+ i j pass)) 63) 17))))))
     ,@body))

(defun fill-frame (frame fn)
  (dotimes (p 3)
    (let ((plane (aref frame p)))
      (dotimes (y (array-dimension plane 0))
        (dotimes (x (array-dimension plane 1))
          (setf (aref plane y x) (funcall fn p y x)))))))

(defun random-fill (frame seed)
  (let ((s seed))
    (fill-frame frame (lambda (p y x)
                        (declare (ignore p y x))
                        (setf s (mod (+ (* s 1103515245) 12345) 2147483648))
                        (ldb (byte 8 16) s)))))

(defun visible-constant-p (frame value width height)
  "Whether every sample of FRAME inside the visible WIDTH x HEIGHT is VALUE."
  (loop for p below 3
        for w = (if (= p 0) width (ceiling width 2))
        for h = (if (= p 0) height (ceiling height 2))
        always (loop for y below h
                     always (loop for x below w
                                  always (= (aref (aref frame p) y x) value)))))

(defun frames-equal-p (a b)
  (every #'equalp a b))

(deftest av1-loop-filter-constant-frame
  (with-frame-state ()
    (fill-frame *curr-frame* (lambda (p y x) (declare (ignore p y x)) 77))
    (loop-filter-frame)
    (is (visible-constant-p *curr-frame* 77 60 56))))

(deftest av1-loop-filter-level-zero
  (with-frame-state ()
    (setf *loop-filter-level* (vector 0 0 0 0) *loop-filter-delta-enabled* 0)
    (random-fill *curr-frame* 1)
    (let ((before (copy-frame *curr-frame*)))
      (loop-filter-frame)
      (is (frames-equal-p before *curr-frame*)))))

(deftest av1-loop-filter-changes-a-step
  (with-frame-state ()
    (fill-frame *curr-frame* (lambda (p y x) (declare (ignore p y)) (if (< x 16) 100 104)))
    (loop-filter-frame)
    (is (/= (aref (aref *curr-frame* 0) 8 15) 100))))

(deftest av1-cdef-constant-frame
  (with-frame-state ()
    (fill-frame *curr-frame* (lambda (p y x) (declare (ignore p y x)) 200))
    (cdef-frame)
    (is (visible-constant-p *cdef-frame* 200 60 56))))

(deftest av1-cdef-off-copies
  (with-frame-state ()
    (random-fill *curr-frame* 2)
    (setf *cdef-idx* (make-array '(64 64) :initial-element -1))
    (cdef-frame)
    (is (visible-constant-p
         (map 'vector (lambda (a b)
                        (let ((d (make-array (array-dimensions a) :initial-element 0)))
                          (dotimes (i (array-total-size a) d)
                            (setf (row-major-aref d i)
                                  (if (= (row-major-aref a i) (row-major-aref b i)) 0 1)))))
              *curr-frame* *cdef-frame*)
         0 60 56))))

(deftest av1-wiener-constant-frame
  (with-frame-state ()
    (setf *lr-type* (make-array '(3 8 8) :initial-element 1))
    (fill-frame *curr-frame* (lambda (p y x) (declare (ignore p y x)) 31))
    (setf *upscaled-curr-frame* *curr-frame* *upscaled-cdef-frame* *curr-frame*)
    (loop-restoration-frame)
    (is (visible-constant-p *lr-frame* 31 60 56))))

(deftest av1-superres-constant-row
  (with-frame-state (:width 40)
    (setf *use-superres* 1 *superres-denom* 12 *upscaled-width* 60)
    (fill-frame *curr-frame* (lambda (p y x) (declare (ignore p x)) (+ 10 y)))
    (let ((up (upscaling-process *curr-frame*)))
      (is (loop for y below 56
                always (loop for x below 60
                             always (= (aref (aref up 0) y x) (+ 10 y)))))
      (is (= (aref (aref up 1) 27 29) 37)))))

(deftest av1-loop-restoration-merged-blocks
  ;; The merged blocks of loop-restoration-frame against the 4x4 blocks of
  ;; 7.17, with Wiener, self guided and no filtering mixed, over several
  ;; stripes and restoration units.
  (with-frame-state (:width 200 :height 150)
    (random-fill *curr-frame* 3)
    (cdef-frame)
    (setf *upscaled-curr-frame* *curr-frame* *upscaled-cdef-frame* *cdef-frame*)
    (let ((merged (copy-frame (loop-restoration-frame))))
      (setf *lr-frame* (copy-frame *upscaled-cdef-frame*))
      (loop for y from 0 below *frame-height* by 4
            do (loop for x from 0 below *upscaled-width* by 4
                     do (dotimes (plane 3)
                          (loop-restore-block plane (floor y 4) (floor x 4)))))
      (is (frames-equal-p merged *lr-frame*))
      (is (not (frames-equal-p merged *cdef-frame*))))))

(deftest av1-postfilter-whole-frame
  (with-frame-state ()
    (random-fill *curr-frame* 4)
    (let ((result (postfilter-frame)))
      (is (eq *lr-frame* result)))
    (is (eq *upscaled-cdef-frame* *cdef-frame*))))
