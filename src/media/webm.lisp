;;;; WebM (Matroska): the EBML elements of the segment's Info, Tracks and
;;;; Clusters.  The video frames are the SimpleBlocks and Blocks of the
;;;; first video track (without lacing, as video is stored), the audio
;;;; packets those of the first audio track (laced or not).

(defpackage :clairn/media/webm
  (:use :cl :clairn/util)
  (:import-from :clairn/media/container
                #:make-media #:make-frame #:read-be #:read-ieee-float
                #:media-error)
  (:export #:webm-p #:parse-webm))
(in-package :clairn/media/webm)

(defconstant +ebml+ #x1A45DFA3)
(defconstant +segment+ #x18538067)
(defconstant +info+ #x1549A966)
(defconstant +timecode-scale+ #x2AD7B1)
(defconstant +duration+ #x4489)
(defconstant +tracks+ #x1654AE6B)
(defconstant +track-entry+ #xAE)
(defconstant +track-number+ #xD7)
(defconstant +track-type+ #x83)
(defconstant +codec-id+ #x86)
(defconstant +codec-private+ #x63A2)
(defconstant +video+ #xE0)
(defconstant +pixel-width+ #xB0)
(defconstant +pixel-height+ #xBA)
(defconstant +cluster+ #x1F43B675)
(defconstant +timecode+ #xE7)
(defconstant +simple-block+ #xA3)
(defconstant +block-group+ #xA0)
(defconstant +block+ #xA1)
(defconstant +reference-block+ #xFB)

(defun webm-p (octets)
  "True when OCTETS start with an EBML header."
  (and (>= (length octets) 4) (= (read-be octets 0 4) +ebml+)))

(defun read-id (octets pos end)
  "The element ID at POS (its marker bits kept) and the position after it."
  (when (>= pos end) (error 'media-error))
  (let* ((b (aref octets pos))
         (len (cond ((>= b #x80) 1) ((>= b #x40) 2) ((>= b #x20) 3) ((>= b #x10) 4)
                    (t (error 'media-error)))))
    (when (> (+ pos len) end) (error 'media-error))
    (values (read-be octets pos len) (+ pos len))))

(defun read-vint (octets pos end)
  "The variable-length integer at POS (its marker bit removed), the
position after it, and true when all its bits are 1 (an unknown size)."
  (when (>= pos end) (error 'media-error))
  (let* ((b (aref octets pos))
         (len (loop for i from 1 to 8
                    when (logbitp (- 8 i) b) return i
                    finally (error 'media-error))))
    (when (> (+ pos len) end) (error 'media-error))
    (let ((value (logand b (1- (ash 1 (- 8 len))))))
      (loop for i from 1 below len
            do (setf value (+ (* value 256) (aref octets (+ pos i)))))
      (values value (+ pos len) (= value (1- (ash 1 (* 7 len))))))))

(defun read-element (octets pos end)
  "The ID, the start and the end of the data of the element at POS.  An
element of unknown size ends at END."
  (multiple-value-bind (id p) (read-id octets pos end)
    (multiple-value-bind (size data unknown) (read-vint octets p end)
      (values id data (if unknown end (min end (+ data size)))))))

(defmacro do-elements ((id start stop) (octets from to) &body body)
  "Run BODY for each child element between FROM and TO."
  (let ((pos (gensym)) (o (gensym)) (e (gensym)))
    `(let ((,pos ,from) (,o ,octets) (,e ,to))
       (loop while (< ,pos ,e)
             do (multiple-value-bind (,id ,start ,stop) (read-element ,o ,pos ,e)
                  (setf ,pos ,stop)
                  ,@body)))))

(defun codec-keyword (id)
  ;; a string element may be padded with zero octets
  (setf id (string-right-trim (list (code-char 0)) id))
  (cond ((string= id "V_VP8") :vp8) ((string= id "V_VP9") :vp9) ((string= id "V_AV1") :av1)
        ((string= id "V_MPEG4/ISO/AVC") :avc)
        ((string= id "A_OPUS") :opus) ((string= id "A_VORBIS") :vorbis)
        ((string-prefix-p "A_AAC" id) :aac)
        (t id)))

(defun laced-frames (octets flags-pos end)
  "The frames of the block whose flags are at FLAGS-POS, as (offset . size):
one, or those of its Xiph, fixed-size or EBML lacing."
  (let ((lacing (ldb (byte 2 1) (aref octets flags-pos)))
        (pos (1+ flags-pos)))
    (if (zerop lacing)
        (list (cons pos (- end pos)))
        (let ((count (1+ (aref octets pos)))
               (sizes '()))
          (incf pos)
          (case lacing
            (1 (dotimes (i (1- count))
                 (let ((size 0))
                   (loop (let ((b (aref octets pos)))
                           (incf pos) (incf size b)
                           (when (< b 255) (return))))
                   (push size sizes))))
            (3 (multiple-value-bind (first next) (read-vint octets pos end)
                 (setf pos next)
                 (push first sizes)
                 (loop repeat (- count 2)
                       do (let* ((b (aref octets pos))
                                 (len (loop for i from 1 to 8
                                            when (logbitp (- 8 i) b) return i
                                            finally (error 'media-error))))
                            (multiple-value-bind (raw next) (read-vint octets pos end)
                              ;; a signed difference from the size before
                              (let ((difference (- raw (1- (ash 1 (1- (* 7 len)))))))
                                (setf pos next)
                                (push (+ (first sizes) difference) sizes)))))))
            (t nil))
          (setf sizes (nreverse sizes))
          (when (= lacing 2)
            (setf sizes (make-list (1- count) :initial-element (floor (- end pos) count))))
          (let ((frames '()))
            (dolist (size sizes)
              (when (or (minusp size) (> (+ pos size) end)) (error 'media-error))
              (push (cons pos size) frames)
              (incf pos size))
            (push (cons pos (- end pos)) frames)
            (nreverse frames))))))

(defun parse-webm (octets)
  "The MEDIA of the WebM file OCTETS; signals MEDIA-ERROR when they are not
valid."
  (let ((scale 1000000) (duration nil) (width nil) (height nil)
        (video-codec nil) (audio-codec nil) (video-track nil) (private nil)
        (audio-track nil) (audio-private nil)
        (frames (make-array 0 :adjustable t :fill-pointer t))
        (audio-frames (make-array 0 :adjustable t :fill-pointer t))
        (end (length octets))
        (segment nil))
    (do-elements (id start stop) (octets 0 end)
      (when (= id +segment+) (setf segment (cons start stop)) (return)))
    (unless segment (error 'media-error))
    (labels ((track (start stop)
               (let ((number nil) (type nil) (codec nil) (w nil) (h nil) (priv nil))
                 (do-elements (id s e) (octets start stop)
                   (cond ((= id +track-number+) (setf number (read-be octets s (- e s))))
                         ((= id +track-type+) (setf type (read-be octets s (- e s))))
                         ((= id +codec-id+)
                          (setf codec (codec-keyword (octets-to-latin1 (subseq octets s e)))))
                         ((= id +codec-private+) (setf priv (subseq octets s e)))
                         ((= id +video+)
                          (do-elements (id s e) (octets s e)
                            (cond ((= id +pixel-width+) (setf w (read-be octets s (- e s))))
                                  ((= id +pixel-height+) (setf h (read-be octets s (- e s)))))))))
                 (cond ((and (eql type 1) (null video-track))
                        (setf video-track number video-codec codec width w height h private priv))
                       ((and (eql type 2) (null audio-codec))
                        (setf audio-codec codec audio-track number audio-private priv)))))
             (block-frame (s e cluster-time key-known key)
               (multiple-value-bind (track p) (read-vint octets s e)
                 (when (and (eql track audio-track) (<= (+ p 3) e))
                   (let* ((raw (read-be octets p 2))
                          (relative (if (>= raw 32768) (- raw 65536) raw))
                          (time (/ (* (+ cluster-time relative) scale) 1d9)))
                     (loop for (offset . size) in (laced-frames octets (+ p 2) e)
                           do (vector-push-extend
                               (make-frame :time time :offset offset :size size :key t)
                               audio-frames))))
                 (when (and (eql track video-track) (<= (+ p 3) e))
                   (let* ((raw (read-be octets p 2))
                          (relative (if (>= raw 32768) (- raw 65536) raw))
                          (flags (aref octets (+ p 2))))
                     ;; (laced video is not read)
                     (when (zerop (logand flags 6))
                       (vector-push-extend
                        (make-frame :time (/ (* (+ cluster-time relative) scale) 1d9)
                                    :offset (+ p 3) :size (- e p 3)
                                    :key (if key-known key (logbitp 7 flags)))
                        frames)))))))
      ;; The clusters are entered rather than skipped, their children read
      ;; as if they were the segment's (the IDs differ), so that a cluster
      ;; of unknown size (a live stream) ends where the next one starts.
      (let ((pos (car segment)) (stop (cdr segment)) (time 0))
        (handler-case
            (loop while (< pos stop)
                  do (multiple-value-bind (id s e) (read-element octets pos stop)
                       (setf pos e)
                       (cond
                         ((= id +cluster+) (setf pos s))
                         ((= id +timecode+) (setf time (read-be octets s (- e s))))
                         ((= id +simple-block+) (block-frame s e time nil nil))
                         ((= id +block-group+)
                          (let ((block nil) (referenced nil))
                            (do-elements (id s2 e2) (octets s e)
                              (cond ((= id +block+) (setf block (cons s2 e2)))
                                    ((= id +reference-block+) (setf referenced t))))
                            (when block
                              (block-frame (car block) (cdr block) time t (not referenced)))))
                         ((= id +info+)
                          (do-elements (id s e) (octets s e)
                            (cond ((= id +timecode-scale+) (setf scale (read-be octets s (- e s))))
                                  ((= id +duration+)
                                   (setf duration (and (member (- e s) '(4 8))
                                                       (read-ieee-float octets s (- e s))))))))
                         ((= id +tracks+)
                          (do-elements (id s e) (octets s e)
                            (when (= id +track-entry+) (track s e)))))))
          ;; a file cut short: what was read before
          (media-error () (unless video-track (when (zerop (length frames)) (error 'media-error)))))))
    (unless (or video-codec audio-codec) (error 'media-error))
    (make-media :duration (and duration (/ (* duration scale) 1d9))
                :width width :height height
                :video-codec video-codec :audio-codec audio-codec
                :codec-private private
                :frames (coerce frames 'simple-vector)
                :audio-private audio-private
                :audio-frames (coerce audio-frames 'simple-vector)
                :data octets)))
