;;;; The bit reader, the symbol decoder and the CDF arrays of AV1
;;;; (sections 4.10, 8.2 and the semantics of init_non_coeff_cdfs,
;;;; init_coeff_cdfs, load_cdfs and save_cdfs).
;;;;
;;;; A set of CDF arrays (the frame's, the tile's, the saved ones and the
;;;; ones kept with each reference slot) is a hash table from a keyword to an
;;;; array: YModeCdf is :y-mode, MvClass0BitCdf is :mv-class0-bit.  Every
;;;; array keeps the dimensions of the specification, the last one holding
;;;; the N + 1 values of one CDF (the last value counts the symbols read).

(defpackage :clairn/media/av1-cdf
  (:use :cl :clairn/util)
  (:import-from :clairn/media/av1-common #:av1-fail #:floor-log2)
  (:import-from :clairn/media/av1-state
                #:*symbol-value* #:*symbol-range* #:*disable-cdf-update*
                #:*base-q-idx*)
  (:import-from :clairn/media/av1-tables-data
                #:*default-intra-frame-y-mode-cdf*)
  (:export #:*bit-data* #:*bit-position* #:*bit-end*
           #:start-bits #:get-position #:read-f #:read-su #:read-le #:read-ns
           #:read-leb128 #:read-uvlc #:byte-alignment
           #:*symbol-max-bits* #:init-symbol #:exit-symbol-bits
           #:read-symbol-cdf #:read-bool #:read-l #:read-ns-symbol
           #:*frame-cdfs* #:*tile-cdfs* #:*saved-cdfs* #:*ref-cdfs*
           #:init-non-coeff-cdfs #:init-coeff-cdfs #:load-cdfs #:save-cdfs
           #:init-tile-cdfs #:save-tile-cdfs #:frame-end-update-cdf #:tile-cdf))
(in-package :clairn/media/av1-cdf)

;;; ------------------------------------------------------------ bits (4.10)

(defvar *bit-data* nil "The octets being read.")
(defvar *bit-position* 0 "The position of the next bit, counted from bit 0 of *BIT-DATA*.")
(defvar *bit-end* 0 "The bit position where the data ends.")

(defun start-bits (octets start end)
  (setf *bit-data* octets *bit-position* (* 8 start) *bit-end* (* 8 end)))

(defun get-position ()
  *bit-position*)

(defun read-bit ()
  (let ((p *bit-position*))
    (when (>= p *bit-end*) (av1-fail "read past the end of the data"))
    (setf *bit-position* (1+ p))
    (ldb (byte 1 (- 7 (logand p 7))) (aref *bit-data* (ash p -3)))))

(defun read-f (n)
  (let ((x 0))
    (dotimes (i n x)
      (setf x (logior (ash x 1) (read-bit))))))

(defun read-su (n)
  (let ((value (read-f n))
        (sign-mask (ash 1 (- n 1))))
    (if (/= 0 (logand value sign-mask)) (- value (* 2 sign-mask)) value)))

(defun read-le (n)
  (let ((x 0))
    (dotimes (i n x)
      (setf x (+ x (ash (read-f 8) (* 8 i)))))))

(defun read-ns (n)
  (let* ((w (+ (floor-log2 n) 1))
         (m (- (ash 1 w) n))
         (v (read-f (- w 1))))
    (if (< v m) v (+ (- (ash v 1) m) (read-f 1)))))

(defun read-leb128 ()
  (let ((value 0))
    (dotimes (i 8 value)
      (let ((byte (read-f 8)))
        (setf value (logior value (ash (logand byte #x7f) (* i 7))))
        (when (= 0 (logand byte #x80)) (return value))))))

(defun read-uvlc ()
  (let ((leading-zeros 0))
    (loop (when (/= 0 (read-f 1)) (return))
          (incf leading-zeros))
    (if (>= leading-zeros 32)
        (1- (ash 1 32))
        (+ (read-f leading-zeros) (1- (ash 1 leading-zeros))))))

(defun byte-alignment ()
  (loop while (/= 0 (logand *bit-position* 7)) do (read-f 1)))

;;; ------------------------------------------------------- symbol decoder (8.2)

(defvar *symbol-max-bits* 0 "SymbolMaxBits.")

(defun init-symbol (sz)
  (let* ((num-bits (min (* sz 8) 15))
         (buf (read-f num-bits))
         (padded-buf (ash buf (- 15 num-bits))))
    (setf *symbol-value* (logxor (1- (ash 1 15)) padded-buf)
          *symbol-range* (ash 1 15)
          *symbol-max-bits* (- (* 8 sz) 15))
    (init-tile-cdfs)))

(defun exit-symbol-bits ()
  "The bit part of the exit process: skip the padding of the tile."
  (setf *bit-position* (+ *bit-position* (max 0 *symbol-max-bits*))))

(defun read-symbol-cdf (cdf offset n)
  "Decode a symbol of N values with the CDF at OFFSET (row-major) in CDF and adapt it."
  (let ((cur *symbol-range*) (prev 0) (symbol -1)
        (value *symbol-value*) (range *symbol-range*))
    (declare (type fixnum cur prev symbol value range))
    (loop
      (incf symbol)
      (setf prev cur)
      (let ((f (- (ash 1 15) (row-major-aref cdf (+ offset symbol)))))
        (setf cur (+ (ash (* (ash range -8) (ash f -6)) -1)
                     (* 4 (- n symbol 1)))))
      (unless (< value cur) (return)))
    (let* ((rng (- prev cur))
           (bits (- 15 (floor-log2 rng)))
           (num-bits (min bits (max 0 *symbol-max-bits*)))
           (new-data (read-f num-bits))
           (padded (ash new-data (- bits num-bits))))
      (setf value (- value cur))
      (setf *symbol-range* (ash rng bits)
            *symbol-value* (logxor padded (1- (ash (+ value 1) bits)))
            *symbol-max-bits* (- *symbol-max-bits* bits)))
    (when (eql *disable-cdf-update* 0)
      (let* ((count (row-major-aref cdf (+ offset n)))
             (rate (+ 3 (if (> count 15) 1 0) (if (> count 31) 1 0)
                      (min (floor-log2 n) 2)))
             (tmp 0))
        (dotimes (i (- n 1))
          (when (= i symbol) (setf tmp (ash 1 15)))
          (let ((c (row-major-aref cdf (+ offset i))))
            (setf (row-major-aref cdf (+ offset i))
                  (if (< tmp c)
                      (- c (ash (- c tmp) (- rate)))
                      (+ c (ash (- tmp c) (- rate)))))))
        (when (< count 32)
          (setf (row-major-aref cdf (+ offset n)) (1+ count)))))
    symbol))

(defun read-bool ()
  (let ((cdf (make-array 3 :initial-contents (list (ash 1 14) (ash 1 15) 0)))
        (*disable-cdf-update* 1))
    (read-symbol-cdf cdf 0 2)))

(defun read-l (n)
  (let ((x 0))
    (dotimes (i n x)
      (setf x (+ (* 2 x) (read-bool))))))

(defun read-ns-symbol (n)
  (let* ((w (+ (floor-log2 n) 1))
         (m (- (ash 1 w) n))
         (v (read-l (- w 1))))
    (if (< v m) v (+ (- (ash v 1) m) (read-l 1)))))

;;; ------------------------------------------------------------- CDF arrays

(defvar *frame-cdfs* nil "The CDF arrays of the frame (no prefix in the specification).")
(defvar *tile-cdfs* nil "The CDF arrays of the tile being decoded (prefix Tile).")
(defvar *saved-cdfs* nil "The CDF arrays saved at the end of the context tile (prefix Saved).")
(defvar *ref-cdfs* nil "A vector of NUM_REF_FRAMES sets saved by save_cdfs.")

(defun default-table (key)
  (symbol-value (find-symbol (format nil "*DEFAULT-~A-CDF*" (symbol-name key))
                             :clairn/media/av1-tables-data)))

(defparameter +non-coeff-cdfs+
  ;; (key default-name extra-leading-dimensions)
  '((:y-mode) (:uv-mode-cfl-not-allowed) (:uv-mode-cfl-allowed) (:angle-delta)
    (:intrabc) (:partition-w8) (:partition-w16) (:partition-w32) (:partition-w64)
    (:partition-w128) (:segment-id) (:segment-id-predicted) (:tx-8x8) (:tx-16x16)
    (:tx-32x32) (:tx-64x64) (:txfm-split) (:filter-intra-mode) (:filter-intra)
    (:interp-filter) (:motion-mode) (:new-mv) (:zero-mv) (:ref-mv) (:compound-mode)
    (:drl-mode) (:is-inter) (:comp-mode) (:skip-mode) (:skip) (:comp-ref)
    (:comp-bwd-ref) (:single-ref)
    (:mv-joint nil (2)) (:mv-class nil (2)) (:mv-class0-bit nil (2 2))
    (:mv-fr nil (2)) (:mv-class0-fr nil (2)) (:mv-class0-hp nil (2 2))
    (:mv-sign nil (2 2)) (:mv-bit nil (2 2)) (:mv-hp nil (2 2))
    (:palette-y-mode) (:palette-uv-mode) (:palette-y-size) (:palette-uv-size)
    (:palette-size-2-y-color) (:palette-size-2-uv-color)
    (:palette-size-3-y-color) (:palette-size-3-uv-color)
    (:palette-size-4-y-color) (:palette-size-4-uv-color)
    (:palette-size-5-y-color) (:palette-size-5-uv-color)
    (:palette-size-6-y-color) (:palette-size-6-uv-color)
    (:palette-size-7-y-color) (:palette-size-7-uv-color)
    (:palette-size-8-y-color) (:palette-size-8-uv-color)
    (:delta-q) (:delta-lf) (:delta-lf-multi :delta-lf (4))
    (:intra-tx-type-set1) (:intra-tx-type-set2) (:inter-tx-type-set1)
    (:inter-tx-type-set2) (:inter-tx-type-set3) (:use-obmc) (:inter-intra)
    (:comp-ref-type) (:cfl-sign) (:uni-comp-ref) (:wedge-inter-intra)
    (:comp-group-idx) (:compound-idx) (:compound-type) (:inter-intra-mode)
    (:wedge-index) (:cfl-alpha) (:use-wiener) (:use-sgrproj) (:restoration-type))
  "The CDF arrays of init_non_coeff_cdfs.  MV_CONTEXTS is 2, FRAME_LF_COUNT 4.")

(defparameter +coeff-cdfs+
  '(:txb-skip :eob-pt-16 :eob-pt-32 :eob-pt-64 :eob-pt-128 :eob-pt-256 :eob-pt-512
    :eob-pt-1024 :eob-extra :dc-sign :coeff-base-eob :coeff-base :coeff-br))

(defun copy-cdf-array (a)
  (let ((b (make-array (array-dimensions a))))
    (dotimes (i (array-total-size a) b)
      (setf (row-major-aref b i) (row-major-aref a i)))))

(defun replicate (default extra)
  "An array of dimensions EXTRA followed by those of DEFAULT, each part a copy of DEFAULT."
  (let* ((size (array-total-size default))
         (b (make-array (append extra (array-dimensions default)))))
    (dotimes (i (array-total-size b) b)
      (setf (row-major-aref b i) (row-major-aref default (mod i size))))))

(defun slice (default idx)
  "DEFAULT[ idx ] as a new array."
  (let* ((dims (rest (array-dimensions default)))
         (b (make-array dims))
         (size (array-total-size b)))
    (dotimes (i size b)
      (setf (row-major-aref b i) (row-major-aref default (+ (* idx size) i))))))

(defun ensure-frame-cdfs ()
  (unless *frame-cdfs* (setf *frame-cdfs* (make-hash-table :test 'eq))))

(defun init-non-coeff-cdfs ()
  (ensure-frame-cdfs)
  (dolist (entry +non-coeff-cdfs+)
    (destructuring-bind (key &optional source extra) entry
      (setf (gethash key *frame-cdfs*)
            (replicate (default-table (or source key)) extra)))))

(defun init-coeff-cdfs ()
  (ensure-frame-cdfs)
  (let ((idx (cond ((<= *base-q-idx* 20) 0) ((<= *base-q-idx* 60) 1)
                   ((<= *base-q-idx* 120) 2) (t 3))))
    (dolist (key +coeff-cdfs+)
      (setf (gethash key *frame-cdfs*) (slice (default-table key) idx)))))

(defun copy-cdfs (table)
  (let ((new (make-hash-table :test 'eq)))
    (maphash (lambda (k v) (setf (gethash k new) (copy-cdf-array v))) table)
    new))

(defun clear-counts (table)
  (maphash (lambda (k a)
             (declare (ignore k))
             (let ((n (array-dimension a (1- (array-rank a)))))
               (loop for i from (1- n) below (array-total-size a) by n
                     do (setf (row-major-aref a i) 0))))
           table))

(defun load-cdfs (ctx)
  (let ((saved (and *ref-cdfs* (aref *ref-cdfs* ctx))))
    (unless saved (av1-fail "load_cdfs from an empty slot"))
    (setf *frame-cdfs* (copy-cdfs saved))
    (clear-counts *frame-cdfs*)))

(defun save-cdfs (ctx)
  (unless *ref-cdfs* (setf *ref-cdfs* (make-array 8 :initial-element nil)))
  (setf (aref *ref-cdfs* ctx) (copy-cdfs *frame-cdfs*)))

(defun init-tile-cdfs ()
  (setf *tile-cdfs* (copy-cdfs *frame-cdfs*))
  (setf (gethash :intra-frame-y-mode *tile-cdfs*)
        (copy-cdf-array *default-intra-frame-y-mode-cdf*)))

(defun save-tile-cdfs ()
  (setf *saved-cdfs* (copy-cdfs *tile-cdfs*))
  (remhash :intra-frame-y-mode *saved-cdfs*))

(defun frame-end-update-cdf ()
  (setf *frame-cdfs* (copy-cdfs *saved-cdfs*)))

(defun tile-cdf (key)
  "The Tile CDF array named KEY (TileYModeCdf is :y-mode)."
  (or (gethash key *tile-cdfs*) (av1-fail (format nil "no CDF ~A" key))))
