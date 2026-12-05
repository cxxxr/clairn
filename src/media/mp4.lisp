;;;; MP4 (ISO base media file format): the boxes of the movie (moov) and of
;;;; its fragments (moof).  The video frames are the samples of the first
;;;; video track, from its sample tables or the runs of its fragments.

(defpackage :clairn/media/mp4
  (:use :cl :clairn/util)
  (:import-from :clairn/media/container
                #:make-media #:make-frame #:read-be #:media-error)
  (:export #:mp4-p #:parse-mp4 #:mp4-audio-track))
(in-package :clairn/media/mp4)

(defun box-type (octets pos)
  (octets-to-latin1 (subseq octets (+ pos 4) (+ pos 8))))

(defun mp4-p (octets)
  "True when OCTETS start with an MP4 box (ftyp, or a moov, a styp...)."
  (and (>= (length octets) 8)
       (member (box-type octets 0) '("ftyp" "moov" "styp" "free" "skip" "mdat" "wide")
               :test #'string=)
       t))

(defun read-box (octets pos end)
  "The type, the start and the end of the data of the box at POS."
  (when (> (+ pos 8) end) (error 'media-error))
  (let ((size (read-be octets pos 4))
        (type (box-type octets pos))
        (data (+ pos 8)))
    (cond ((= size 1)
           (when (> (+ pos 16) end) (error 'media-error))
           (setf size (read-be octets (+ pos 8) 8) data (+ pos 16)))
          ((zerop size) (setf size (- end pos))))
    (when (< size (- data pos)) (error 'media-error))
    (values type data (min end (+ pos size)))))

(defmacro do-boxes ((type start stop) (octets from to) &body body)
  (let ((pos (gensym)) (o (gensym)) (e (gensym)))
    `(let ((,pos ,from) (,o ,octets) (,e ,to))
       (loop while (< (+ ,pos 8) (1+ ,e))
             do (multiple-value-bind (,type ,start ,stop) (read-box ,o ,pos ,e)
                  (setf ,pos ,stop)
                  ,@body)))))

(defun find-box (octets start stop &rest path)
  "The start and the end of the data of the box at PATH (types) under the
box data from START to STOP, or NIL."
  (loop for type in path
        do (let ((found nil))
             (do-boxes (ty s e) (octets start stop)
               (when (and (null found) (string= ty type)) (setf found (cons s e))))
             (unless found (return-from find-box nil))
             (setf start (car found) stop (cdr found))))
  (values start stop))

(defstruct track
  id handler timescale codec width height private
  (shift 0)                     ; the media time that the edit list starts at
  (edit-duration nil)           ; the length of its edits, in the movie's timescale
  ;; the samples from the tables: (decode-time composition-offset offset size key)
  (samples '())
  ;; those of the fragments, newest first, and the decode time after them
  (fragment-samples '()) (next-time nil)
  (default-duration 0) (default-size 0) (default-flags 0))

(defun sample-entry-codec (type)
  (cond ((member type '("avc1" "avc3") :test #'string=) :avc)
        ((member type '("hvc1" "hev1") :test #'string=) :hevc)
        ((string= type "vp08") :vp8) ((string= type "vp09") :vp9) ((string= type "av01") :av1)
        ((string= type "mp4a") :aac) ((string= type "Opus") :opus) ((string= type ".mp3") :mp3)
        (t type)))

(defun full-box-version (octets start) (aref octets start))

(defun parse-trak (octets start stop)
  (let ((track (make-track)))
    (multiple-value-bind (s e) (find-box octets start stop "tkhd")
      (declare (ignore e))
      (when s
        (setf (track-id track)
              (read-be octets (+ s (if (= (full-box-version octets s) 1) 20 12)) 4))))
    (multiple-value-bind (s e) (find-box octets start stop "mdia" "mdhd")
      (declare (ignore e))
      (when s
        (setf (track-timescale track)
              (read-be octets (+ s (if (= (full-box-version octets s) 1) 20 12)) 4))))
    (multiple-value-bind (s e) (find-box octets start stop "mdia" "hdlr")
      (declare (ignore e))
      (when s (setf (track-handler track) (octets-to-latin1 (subseq octets (+ s 8) (+ s 12))))))
    (multiple-value-bind (s e) (find-box octets start stop "edts" "elst")
      (declare (ignore e))
      (when s
        ;; the first edit that is not empty
        (let ((v1 (= (full-box-version octets s) 1)))
          (dotimes (i (read-be octets (+ s 4) 4))
            (let* ((w (if v1 8 4))
                   (entry (+ s 8 (* i (if v1 20 12))))
                   (media-time (read-be octets (+ entry w) w)))
              (setf (track-edit-duration track)
                    (+ (or (track-edit-duration track) 0) (read-be octets entry w)))
              (when (and (zerop (track-shift track)) (/= media-time (1- (ash 1 (* 8 w)))))
                (setf (track-shift track) media-time)))))))
    (multiple-value-bind (s e) (find-box octets start stop "mdia" "minf" "stbl")
      (when s (parse-stbl octets s e track)))
    track))

(defun esds-decoder-config (octets start stop)
  "The DecoderSpecificInfo (for AAC, the AudioSpecificConfig) in the
ES_Descriptor from START to STOP, or NIL."
  (labels ((descriptor (pos)
             ;; the tag, the start and the end of the descriptor at POS
             (when (< pos stop)
               (let ((tag (aref octets pos)) (size 0) (p (1+ pos)))
                 (loop repeat 4
                       while (< p stop)
                       do (let ((b (aref octets p)))
                            (incf p)
                            (setf size (logior (ash size 7) (logand b 127)))
                            (when (< b 128) (loop-finish))))
                 (values tag p (min stop (+ p size)))))))
    (multiple-value-bind (tag s e) (descriptor start)
      (when (eql tag 3)
        (let ((flags (aref octets (+ s 2)))
              (p (+ s 3)))
          (when (logbitp 7 flags) (incf p 2))
          (when (logbitp 6 flags) (incf p (1+ (aref octets p))))
          (when (logbitp 5 flags) (incf p 2))
          (multiple-value-bind (tag s e2) (descriptor p)
            (declare (ignore e2))
            (when (eql tag 4)
              (multiple-value-bind (tag s e3) (descriptor (+ s 13))
                (when (and (eql tag 5) (<= e3 e))
                  (subseq octets s e3))))))))))

(defun parse-stbl (octets start stop track)
  (let ((stts '()) (ctts '()) (stss nil) (stsc '()) (sizes nil) (chunks nil))
    (do-boxes (type s e) (octets start stop)
      (cond
        ((string= type "stsd")
         ;; the first sample entry
         (when (> (read-be octets (+ s 4) 4) 0)
           (multiple-value-bind (ty es ee) (read-box octets (+ s 8) e)
             (setf (track-codec track) (sample-entry-codec ty))
             (when (string= (track-handler track) "vide")
               ;; VisualSampleEntry: width and height after 24 octets
               (setf (track-width track) (read-be octets (+ es 24) 2)
                     (track-height track) (read-be octets (+ es 26) 2))
               ;; its boxes (avcC...) after the 78 octets of the entry
               (do-boxes (cty cs ce) (octets (+ es 78) ee)
                 (when (member cty '("avcC" "vpcC" "av1C") :test #'string=)
                   (setf (track-private track) (subseq octets cs ce)))))
             (when (and (string= (track-handler track) "soun") (string= ty "mp4a"))
               ;; AudioSampleEntry: its boxes after 28 octets (more in the
               ;; QuickTime versions 1 and 2)
               (let ((version (read-be octets (+ es 8) 2)))
                 (do-boxes (cty cs ce) (octets (+ es (case version (1 44) (2 64) (t 28))) ee)
                   (when (string= cty "esds")
                     (setf (track-private track) (esds-decoder-config octets (+ cs 4) ce)))))))))
        ((string= type "stts")
         (dotimes (i (read-be octets (+ s 4) 4))
           (push (cons (read-be octets (+ s 8 (* i 8)) 4) (read-be octets (+ s 12 (* i 8)) 4)) stts))
         (setf stts (nreverse stts)))
        ((string= type "ctts")
         (let ((version (full-box-version octets s)))
           (declare (ignorable version))
           (dotimes (i (read-be octets (+ s 4) 4))
             (let ((offset (read-be octets (+ s 12 (* i 8)) 4)))
               ;; (signed in version 1; encoders write negative ones in 0 too)
               (when (>= offset #x80000000)
                 (setf offset (- offset #x100000000)))
               (push (cons (read-be octets (+ s 8 (* i 8)) 4) offset) ctts))))
         (setf ctts (nreverse ctts)))
        ((string= type "stss")
         (setf stss (make-hash-table))
         (dotimes (i (read-be octets (+ s 4) 4))
           (setf (gethash (1- (read-be octets (+ s 8 (* i 4)) 4)) stss) t)))
        ((string= type "stsc")
         (dotimes (i (read-be octets (+ s 4) 4))
           (push (list (read-be octets (+ s 8 (* i 12)) 4) (read-be octets (+ s 12 (* i 12)) 4))
                 stsc))
         (setf stsc (nreverse stsc)))
        ((string= type "stsz")
         (let ((size (read-be octets (+ s 4) 4))
               (count (read-be octets (+ s 8) 4)))
           (setf sizes (make-array count))
           (dotimes (i count)
             (setf (aref sizes i) (if (zerop size) (read-be octets (+ s 12 (* i 4)) 4) size)))))
        ((member type '("stco" "co64") :test #'string=)
         (let ((w (if (string= type "stco") 4 8))
               (count (read-be octets (+ s 4) 4)))
           (setf chunks (make-array count))
           (dotimes (i count)
             (setf (aref chunks i) (read-be octets (+ s 8 (* i w)) w)))))))
    (when (and sizes chunks)
      (let ((samples '()) (sample 0) (time 0)
            (stts stts) (stts-left (if stts (car (first stts)) 0))
            (ctts ctts) (ctts-left (if ctts (car (first ctts)) 0)))
        (dotimes (chunk (length chunks))
          ;; the samples per chunk: the last entry of stsc that starts at or before it
          (let ((per-chunk (or (second (find-if (lambda (entry) (<= (first entry) (1+ chunk)))
                                                stsc :from-end t))
                               0))
                (offset (aref chunks chunk)))
            (dotimes (k per-chunk)
              (when (< sample (length sizes))
                (let ((size (aref sizes sample))
                      (composition (if ctts (cdr (first ctts)) 0)))
                  (push (list time composition offset size (or (null stss) (gethash sample stss)))
                        samples)
                  (incf offset size)
                  (incf sample)
                  (when stts
                    (incf time (cdr (first stts)))
                    (when (<= (decf stts-left) 0)
                      (pop stts)
                      (setf stts-left (if stts (car (first stts)) 0))))
                  (when ctts
                    (when (<= (decf ctts-left) 0)
                      (pop ctts)
                      (setf ctts-left (if ctts (car (first ctts)) 0)))))))))
        (setf (track-samples track) (nreverse samples))))))

(defun parse-moof (octets start stop moof-start tracks)
  "Add the samples of the fragment to the TRACKS (by their ID)."
  (do-boxes (type s e) (octets start stop)
    (when (string= type "traf")
      (let ((track nil) (base moof-start) (time nil)
            (duration 0) (size 0) (flags 0))
        (do-boxes (ty ts te) (octets s e)
          (cond
            ((string= ty "tfhd")
             (let ((tf (read-be octets (+ ts 1) 3)) (p (+ ts 8)))
               (setf track (find (read-be octets (+ ts 4) 4) tracks :key #'track-id))
               (when track
                 (setf duration (track-default-duration track)
                       size (track-default-size track)
                       flags (track-default-flags track)))
               (when (logbitp 0 tf) (setf base (read-be octets p 8)) (incf p 8))
               (when (logbitp 1 tf) (incf p 4))
               (when (logbitp 3 tf) (setf duration (read-be octets p 4)) (incf p 4))
               (when (logbitp 4 tf) (setf size (read-be octets p 4)) (incf p 4))
               (when (logbitp 5 tf) (setf flags (read-be octets p 4)))))
            ((string= ty "tfdt")
             (setf time (read-be octets (+ ts 4) (if (= (full-box-version octets ts) 1) 8 4))))
            ((and (string= ty "trun") track)
             (let ((version (full-box-version octets ts))
                   (tf (read-be octets (+ ts 1) 3))
                   (count (read-be octets (+ ts 4) 4))
                   (p (+ ts 8))
                   (offset base)
                   (first-flags nil))
               (when (logbitp 0 tf)
                 (let ((d (read-be octets p 4)))
                   (incf offset (if (>= d #x80000000) (- d #x100000000) d)))
                 (incf p 4))
               (when (logbitp 2 tf) (setf first-flags (read-be octets p 4)) (incf p 4))
               (unless time
                 (setf time (or (track-next-time track)
                                (let ((last (car (last (track-samples track)))))
                                  (if last (first last) 0)))))
               (dotimes (i count)
                 (let ((d duration) (sz size) (fl (if (and first-flags (zerop i)) first-flags flags))
                       (cto 0))
                   (when (logbitp 8 tf) (setf d (read-be octets p 4)) (incf p 4))
                   (when (logbitp 9 tf) (setf sz (read-be octets p 4)) (incf p 4))
                   (when (logbitp 10 tf) (setf fl (read-be octets p 4)) (incf p 4))
                   (when (logbitp 11 tf)
                     (setf cto (read-be octets p 4))
                     (when (and (= version 1) (>= cto #x80000000)) (setf cto (- cto #x100000000)))
                     (incf p 4))
                   ;; (sample_is_non_sync_sample: bit 16)
                   (push (list time cto offset sz (not (logbitp 16 fl)))
                         (track-fragment-samples track))
                   (incf offset sz)
                   (incf time d)))
               (setf (track-next-time track) time)))))))))

(defun parse-tracks (octets)
  "The tracks of the MP4 file OCTETS, and the durations of its movie header:
the movie's, its timescale and the fragments'."
  (let ((end (length octets)) (tracks '()) (movie-duration nil) (movie-scale nil)
        (fragment-duration nil))
    (handler-case
        (do-boxes (type s e) (octets 0 end)
          (cond
            ((string= type "moov")
             (do-boxes (ty ms me) (octets s e)
               (cond
                 ((string= ty "mvhd")
                  (let ((v1 (= (full-box-version octets ms) 1)))
                    (setf movie-scale (read-be octets (+ ms (if v1 20 12)) 4)
                          movie-duration (read-be octets (+ ms (if v1 24 16)) (if v1 8 4)))))
                 ((string= ty "trak") (push (parse-trak octets ms me) tracks))
                 ((string= ty "mvex")
                  (do-boxes (xt xs xe) (octets ms me)
                    (cond ((string= xt "mehd")
                           (setf fragment-duration
                                 (read-be octets (+ xs 4) (if (= (full-box-version octets xs) 1) 8 4))))
                          ((string= xt "trex")
                           (let ((track (find (read-be octets (+ xs 4) 4) tracks :key #'track-id)))
                             (when track
                               (setf (track-default-duration track) (read-be octets (+ xs 12) 4)
                                     (track-default-size track) (read-be octets (+ xs 16) 4)
                                     (track-default-flags track) (read-be octets (+ xs 20) 4)))))))))))
            ((string= type "moof") (parse-moof octets s e (- s 8) tracks))))
      ;; a file cut short: what was read before
      (media-error () (unless tracks (error 'media-error))))
    (values tracks movie-duration movie-scale fragment-duration)))

(defun track-all-samples (track end)
  "The samples of TRACK, from its tables and fragments, that start before END."
  (remove-if (lambda (sample) (> (third sample) end))
             (append (track-samples track) (reverse (track-fragment-samples track)))))

(defun mp4-audio-track (octets)
  "The sound track of the MP4 file OCTETS: the codec (:aac...), its decoder
configuration (for AAC, the AudioSpecificConfig octets, or NIL), the samples
as a list of (decode-time offset size) in the TIMESCALE, the timescale and
the media time that the edit list starts at.  NIL without a sound track."
  (let ((end (length octets))
        (audio (find "soun" (parse-tracks octets) :key #'track-handler :test #'equal
                                                  :from-end t)))
    (when audio
      (values (track-codec audio) (track-private audio)
              (mapcar (lambda (sample)
                        (destructuring-bind (dts cto offset size key) sample
                          (declare (ignore cto key))
                          (list dts offset (max 0 (min size (- end offset))))))
                      (track-all-samples audio end))
              (track-timescale audio) (track-shift audio)))))

(defun parse-mp4 (octets)
  "The MEDIA of the MP4 file OCTETS; signals MEDIA-ERROR when they are not valid."
  (multiple-value-bind (tracks movie-duration movie-scale fragment-duration)
      (parse-tracks octets)
    (let ((end (length octets))
          (video (find "vide" tracks :key #'track-handler :test #'equal :from-end t))
          (audio (find "soun" tracks :key #'track-handler :test #'equal :from-end t)))
      (unless (or video audio) (error 'media-error))
      (let* ((scale (or (and video (track-timescale video)) 1))
             (frames
               (if video
                   (map 'simple-vector
                        (lambda (sample)
                          (destructuring-bind (dts cto offset size key) sample
                            (make-frame :time (/ (- (+ dts cto) (track-shift video))
                                                  (coerce (max scale 1) 'double-float))
                                        :offset offset
                                        :size (max 0 (min size (- end offset)))
                                        :key key)))
                        (track-all-samples video end))
                   #()))
             (edits (remove nil (mapcar #'track-edit-duration tracks)))
             (duration
               (cond ((and movie-scale (plusp movie-scale) edits (plusp (reduce #'max edits)))
                      ;; as Chrome: the longest track as its edits show it
                      (/ (reduce #'max edits) (coerce movie-scale 'double-float)))
                     ((and movie-scale (plusp movie-scale) movie-duration (plusp movie-duration)
                           (/= movie-duration #xFFFFFFFF))
                      (/ movie-duration (coerce movie-scale 'double-float)))
                     ((and movie-scale (plusp movie-scale) fragment-duration)
                      (/ fragment-duration (coerce movie-scale 'double-float)))
                     (t nil))))
        (make-media :duration duration
                    :width (and video (track-width video))
                    :height (and video (track-height video))
                    :video-codec (and video (track-codec video))
                    :audio-codec (and audio (track-codec audio))
                    :codec-private (and video (track-private video))
                    :frames frames
                    :data octets)))))
