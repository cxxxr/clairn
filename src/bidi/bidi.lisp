;;;; The Unicode bidirectional algorithm (UAX #9): the embedding levels of
;;;; the characters of a paragraph, and the reordering of a line by them.
;;;;
;;;; BIDI-LEVELS resolves the levels of a vector of code points (the rules
;;;; P2-P3, X1-X10, W1-W7, N0-N2, I1-I2 and the part of L1 that does not
;;;; depend on the lines); BIDI-VISUAL-ORDER reorders the items of a line by
;;;; their levels (L2).  The paragraphs are cut at paragraph separators (B).

(defpackage :clairn/bidi/bidi
  (:use :cl)
  (:import-from :clairn/bidi/data #:*bidi-class-ranges* #:*bidi-mirrors* #:*bidi-brackets*)
  (:export #:bidi-class #:bidi-levels #:bidi-visual-order #:bidi-mirror
           #:bidi-may-need-levels-p #:bidi-rtl-free-p #:strong-direction #:rtl-runs #:reversed-run #:visual-string
           #:+bc-l+ #:+bc-r+ #:+bc-al+ #:+bc-en+ #:+bc-an+ #:+bc-nsm+ #:+bc-ws+ #:+bc-on+))
(in-package :clairn/bidi/bidi)

;;; the classes, as indexes of *BIDI-CLASS-NAMES*
(defconstant +bc-l+ 0)
(defconstant +bc-r+ 1)
(defconstant +bc-al+ 2)
(defconstant +bc-en+ 3)
(defconstant +bc-es+ 4)
(defconstant +bc-et+ 5)
(defconstant +bc-an+ 6)
(defconstant +bc-cs+ 7)
(defconstant +bc-nsm+ 8)
(defconstant +bc-bn+ 9)
(defconstant +bc-b+ 10)
(defconstant +bc-s+ 11)
(defconstant +bc-ws+ 12)
(defconstant +bc-on+ 13)
(defconstant +bc-lre+ 14)
(defconstant +bc-lro+ 15)
(defconstant +bc-rle+ 16)
(defconstant +bc-rlo+ 17)
(defconstant +bc-pdf+ 18)
(defconstant +bc-lri+ 19)
(defconstant +bc-rli+ 20)
(defconstant +bc-fsi+ 21)
(defconstant +bc-pdi+ 22)

(defconstant +bidi-max-depth+ 125)

(defun bidi-class (code)
  "The Bidi_Class of the code point CODE (an index of *BIDI-CLASS-NAMES*)."
  (declare (fixnum code))
  (let ((table *bidi-class-ranges*))
    (declare (simple-vector table))
    (if (< code #x41)
        ;; (the common case, without a search)
        (cond ((or (= code 9) (= code 11) (= code 31)) +bc-s+)
              ((or (= code 10) (= code 13) (<= 28 code 30)) +bc-b+)
              ((= code 12) +bc-ws+)
              ((= code 32) +bc-ws+)
              ((< code 32) +bc-bn+)
              ((<= 48 code 57) +bc-en+)
              ((or (= code 43) (= code 45)) +bc-es+)
              ((<= 35 code 37) +bc-et+)
              ((or (= code 44) (= code 46) (= code 47) (= code 58)) +bc-cs+)
              (t +bc-on+))
        (let ((lo 0) (hi (1- (floor (length table) 3))))
          (declare (fixnum lo hi))
          (loop
            (when (> lo hi) (return +bc-l+))
            (let* ((mid (floor (+ lo hi) 2))
                   (start (svref table (* mid 3)))
                   (end (svref table (+ (* mid 3) 1))))
              (declare (fixnum mid start end))
              (cond ((< code start) (setf hi (1- mid)))
                    ((> code end) (setf lo (1+ mid)))
                    (t (return (svref table (+ (* mid 3) 2)))))))))))

(defun pair-table-lookup (table code width)
  "In TABLE (records of WIDTH numbers sorted by the first), the index of
the record of CODE, or NIL."
  (declare (simple-vector table) (fixnum code width))
  (let ((lo 0) (hi (1- (floor (length table) width))))
    (declare (fixnum lo hi))
    (loop
      (when (> lo hi) (return nil))
      (let* ((mid (floor (+ lo hi) 2))
             (key (svref table (* mid width))))
        (declare (fixnum mid key))
        (cond ((< code key) (setf hi (1- mid)))
              ((> code key) (setf lo (1+ mid)))
              (t (return (* mid width))))))))

(defun bidi-mirror (code)
  "The mirrored glyph of CODE (Bidi_Mirroring_Glyph), or NIL."
  (let ((i (pair-table-lookup *bidi-mirrors* code 2)))
    (and i (svref *bidi-mirrors* (1+ i)))))

(defun bidi-bracket (code)
  "Of a paired bracket: its pair and :OPEN or :CLOSE.  NIL otherwise."
  (let ((i (pair-table-lookup *bidi-brackets* code 3)))
    (if i
        (values (svref *bidi-brackets* (1+ i))
                (if (zerop (svref *bidi-brackets* (+ i 2))) :open :close))
        nil)))

(defun strong-rtl-char-p (code)
  "Whether CODE is of the class R or AL."
  (and (>= code #x590)
       (let ((c (bidi-class code))) (or (= c +bc-r+) (= c +bc-al+)))))

(defun strong-direction (code)
  "Of a strong character (L, R or AL): :LTR or :RTL; NIL otherwise."
  (let ((c (bidi-class code)))
    (cond ((= c +bc-l+) :ltr)
          ((or (= c +bc-r+) (= c +bc-al+)) :rtl)
          (t nil))))

(defun bidi-may-need-levels-p (codes)
  "Whether the code points CODES may have a level other than 0 in a
left-to-right paragraph: they have right-to-left characters or controls."
  (let ((n (length codes)))
    (dotimes (i n nil)
      (let ((code (aref codes i)))
        (when (>= code #x590)
          (let ((c (bidi-class code)))
            (when (or (= c +bc-r+) (= c +bc-al+) (= c +bc-an+)
                      (<= +bc-lre+ c +bc-pdi+))
              (return t))))))))

(defun bidi-rtl-free-p (codes)
  "Whether the code points CODES have no right-to-left character and no
control that starts a right-to-left embedding, override or isolate: in a
left-to-right paragraph all their levels are then even (0, or 2 ... inside
left-to-right embeddings and isolates), and their order is that of CODES."
  (let ((n (length codes)))
    (dotimes (i n t)
      (let ((code (aref codes i)))
        (when (>= code #x590)
          (let ((c (bidi-class code)))
            (when (or (= c +bc-r+) (= c +bc-al+) (= c +bc-an+)
                      (= c +bc-rle+) (= c +bc-rlo+) (= c +bc-rli+))
              (return nil))))))))

(defun first-strong-direction (classes start end matching-pdi)
  "P2: 0 (L), 1 (R or AL) or NIL for the first strong character of
CLASSES in [START, END), skipping what isolates contain."
  (let ((i start))
    (loop
      (when (>= i end) (return nil))
      (let ((c (aref classes i)))
        (cond ((= c +bc-l+) (return 0))
              ((or (= c +bc-r+) (= c +bc-al+)) (return 1))
              ((or (= c +bc-lri+) (= c +bc-rli+) (= c +bc-fsi+))
               (let ((m (aref matching-pdi i)))
                 (if (< m 0) (return nil) (setf i m))))
              ((= c +bc-b+) (return nil))))
      (incf i))))

(defun isolate-initiator-p (c) (or (= c +bc-lri+) (= c +bc-rli+) (= c +bc-fsi+)))

(defun removed-by-x9-p (c)
  (or (= c +bc-bn+) (<= +bc-lre+ c +bc-pdf+)))

(defun bidi-levels (codes &optional paragraph-level)
  "The embedding levels (a vector of fixnums) of the code points CODES.
PARAGRAPH-LEVEL: 0 (ltr), 1 (rtl) or NIL (from the first strong
character, as for unicode-bidi: plaintext).  The second value is the
level of each paragraph's characters' paragraph (a vector)."
  (let* ((n (length codes))
         (classes (make-array n))
         (levels (make-array n :initial-element 0))
         (paragraph-levels (make-array n :initial-element 0))
         (matching-pdi (make-array n :initial-element -1))
         (start 0))
    (dotimes (i n)
      (setf (svref classes i) (bidi-class (aref codes i))))
    ;; BD9: the matching PDIs of the isolate initiators (within a paragraph)
    (let ((stack '()))
      (dotimes (i n)
        (let ((c (svref classes i)))
          (cond ((isolate-initiator-p c) (push i stack))
                ((= c +bc-pdi+) (when stack (setf (svref matching-pdi (pop stack)) i)))
                ((= c +bc-b+) (setf stack '()))))))
    (loop while (< start n)
          do (let ((end (or (position +bc-b+ classes :start start) (1- n))))
               ;; the paragraph is [START, END]: END is its separator or last character
               (let ((level (or paragraph-level
                                (first-strong-direction classes start (1+ end) matching-pdi)
                                0)))
                 (resolve-paragraph codes classes levels matching-pdi start (1+ end) level)
                 (loop for i from start to end do (setf (svref paragraph-levels i) level)))
               (setf start (1+ end))))
    (values levels paragraph-levels)))

(defun resolve-paragraph (codes classes levels matching-pdi start end paragraph-level)
  (let ((types (make-array (- end start)))
        (original (make-array (- end start))))
    (loop for i from start below end
          do (setf (svref types (- i start)) (svref classes i)
                   (svref original (- i start)) (svref classes i)))
    ;; ---- X1-X8: explicit levels and directions
    (let ((stack (list (list paragraph-level nil nil))) ; (level override isolate)
          (overflow-isolates 0) (overflow-embeddings 0) (valid-isolates 0))
      (flet ((next-level (rtl)
               (let ((current (first (first stack))))
                 (if rtl
                     (if (oddp current) (+ current 2) (+ current 1))
                     (if (oddp current) (+ current 1) (+ current 2)))))
             (apply-override (k)
               (let ((override (second (first stack))))
                 (when override
                   (setf (svref types k) (if (eq override :r) +bc-r+ +bc-l+))))))
        (loop for i from start below end
              for k = (- i start)
              for c = (svref classes i)
              do (cond
                   ((<= +bc-lre+ c +bc-rlo+)
                    (setf (svref levels i) (first (first stack)))
                    (let ((new (next-level (or (= c +bc-rle+) (= c +bc-rlo+)))))
                      (if (and (<= new +bidi-max-depth+)
                               (zerop overflow-isolates) (zerop overflow-embeddings))
                          (push (list new
                                      (cond ((= c +bc-lro+) :l) ((= c +bc-rlo+) :r))
                                      nil)
                                stack)
                          (when (zerop overflow-isolates) (incf overflow-embeddings)))))
                   ((isolate-initiator-p c)
                    (setf (svref levels i) (first (first stack)))
                    (apply-override k)
                    (let* ((rtl (cond ((= c +bc-rli+) t)
                                      ((= c +bc-lri+) nil)
                                      (t (eql 1 (first-strong-direction
                                                 classes (1+ i)
                                                 (let ((m (svref matching-pdi i)))
                                                   (if (< m 0) end m))
                                                 matching-pdi)))))
                           (new (next-level rtl)))
                      (if (and (<= new +bidi-max-depth+)
                               (zerop overflow-isolates) (zerop overflow-embeddings))
                          (progn (incf valid-isolates)
                                 (push (list new nil t) stack))
                          (incf overflow-isolates))))
                   ((= c +bc-pdi+)
                    (cond ((plusp overflow-isolates) (decf overflow-isolates))
                          ((zerop valid-isolates))
                          (t (setf overflow-embeddings 0)
                             (loop until (third (first stack)) do (pop stack))
                             (pop stack)
                             (decf valid-isolates)))
                    (setf (svref levels i) (first (first stack)))
                    (apply-override k))
                   ((= c +bc-pdf+)
                    (setf (svref levels i) (first (first stack)))
                    (cond ((plusp overflow-isolates))
                          ((plusp overflow-embeddings) (decf overflow-embeddings))
                          ((and (not (third (first stack))) (cdr stack)) (pop stack))))
                   ((= c +bc-b+) (setf (svref levels i) paragraph-level))
                   ((= c +bc-bn+) (setf (svref levels i) (first (first stack))))
                   (t (setf (svref levels i) (first (first stack)))
                      (apply-override k))))))
    ;; ---- X10: the isolating run sequences
    (let ((kept (loop for i from start below end
                      unless (removed-by-x9-p (svref classes i)) collect i))
          (runs '()))
      ;; level runs (of the characters that X9 keeps)
      (let ((run '()) (run-level nil))
        (dolist (i kept)
          (if (and run (eql (svref levels i) run-level))
              (push i run)
              (progn (when run (push (nreverse run) runs))
                     (setf run (list i) run-level (svref levels i)))))
        (when run (push (nreverse run) runs))
        (setf runs (nreverse runs)))
      ;; chain the runs: a run that ends with an isolate initiator goes on
      ;; with the run that begins with its matching PDI
      (let ((by-first (make-hash-table)) (matched (make-hash-table)) (sequences '()))
        (dolist (r runs) (setf (gethash (first r) by-first) r))
        (loop for i from start below end
              when (>= (svref matching-pdi i) 0)
                do (setf (gethash (svref matching-pdi i) matched) t))
        (dolist (r runs)
          (unless (and (= (svref classes (first r)) +bc-pdi+)
                       (gethash (first r) matched))
            ;; R does not continue another one: a sequence starts with it
            (let ((sequence '()) (current r))
              (loop
                (setf sequence (append sequence current))
                (let* ((last (car (last current)))
                       (m (and (isolate-initiator-p (svref classes last))
                               (svref matching-pdi last)))
                       (next (and m (>= m 0) (gethash m by-first))))
                  (if next (setf current next) (return))))
              (push sequence sequences))))
        (let ((embedding (copy-seq levels)))
          (dolist (sequence (nreverse sequences))
            (resolve-sequence codes (coerce sequence 'simple-vector) classes levels embedding
                              types original start end paragraph-level)))))
    ;; ---- L1 (the part that does not depend on lines): separators and the
    ;; white space before them and at the end of the paragraph
    (let ((reset t))
      (loop for i from (1- end) downto start
            for c = (svref classes i)
            do (cond ((or (= c +bc-s+) (= c +bc-b+))
                      (setf (svref levels i) paragraph-level reset t))
                     ((or (= c +bc-ws+) (isolate-initiator-p c) (= c +bc-pdi+)
                          (removed-by-x9-p c))
                      (when reset (setf (svref levels i) paragraph-level)))
                     (t (setf reset nil)))))
    ;; the characters that X9 removed take the level of the one before
    (loop for i from start below end
          when (and (removed-by-x9-p (svref classes i)) (> i start))
            do (setf (svref levels i) (svref levels (1- i))))))

(defun level-direction (level) (if (oddp level) +bc-r+ +bc-l+))

(defun resolve-sequence (codes seq classes levels embedding types original start end
                         paragraph-level)
  "W1-W7, N0-N2 and I1-I2 for the isolating run sequence SEQ (indexes).
EMBEDDING: the levels of X1-X8, which LEVELS was a copy of."
  (declare (simple-vector seq))
  (let* ((n (length seq))
         (level (svref levels (svref seq 0)))
         (first-i (svref seq 0))
         (last-i (svref seq (1- n)))
         (sos (let ((before (loop for i from (1- first-i) downto start
                                  unless (removed-by-x9-p (svref classes i))
                                    return (svref embedding i))))
                (level-direction (max level (or before paragraph-level)))))
         (eos (let ((after (and (not (isolate-initiator-p (svref classes last-i)))
                                (loop for i from (1+ last-i) below end
                                      unless (removed-by-x9-p (svref classes i))
                                        return (svref embedding i)))))
                (level-direction (max level (or after paragraph-level)))))
         (ty (make-array n)))
    (dotimes (k n) (setf (svref ty k) (svref types (- (svref seq k) start))))
    (flet ((strong-before (k &optional (en-an-as-r nil))
             ;; the first strong type before K (L, R or AL; or sos)
             (loop for j from (1- k) downto 0
                   for c = (svref ty j)
                   when (or (= c +bc-l+) (= c +bc-r+) (= c +bc-al+)
                            (and en-an-as-r (or (= c +bc-en+) (= c +bc-an+))))
                     return c
                   finally (return sos))))
      ;; W1
      (dotimes (k n)
        (when (= (svref ty k) +bc-nsm+)
          (setf (svref ty k)
                (if (zerop k)
                    sos
                    (let ((p (svref ty (1- k))))
                      (if (or (isolate-initiator-p p) (= p +bc-pdi+)) +bc-on+ p))))))
      ;; W2
      (dotimes (k n)
        (when (and (= (svref ty k) +bc-en+) (= (strong-before k) +bc-al+))
          (setf (svref ty k) +bc-an+)))
      ;; W3
      (dotimes (k n) (when (= (svref ty k) +bc-al+) (setf (svref ty k) +bc-r+)))
      ;; W4
      (loop for k from 1 below (1- n)
            for c = (svref ty k)
            for p = (svref ty (1- k))
            for q = (svref ty (1+ k))
            do (cond ((and (= c +bc-es+) (= p +bc-en+) (= q +bc-en+))
                      (setf (svref ty k) +bc-en+))
                     ((and (= c +bc-cs+) (= p q) (or (= p +bc-en+) (= p +bc-an+)))
                      (setf (svref ty k) p))))
      ;; W5
      (let ((k 0))
        (loop while (< k n)
              do (if (= (svref ty k) +bc-et+)
                     (let ((e k))
                       (loop while (and (< e n) (= (svref ty e) +bc-et+)) do (incf e))
                       (when (or (and (> k 0) (= (svref ty (1- k)) +bc-en+))
                                 (and (< e n) (= (svref ty e) +bc-en+)))
                         (loop for j from k below e do (setf (svref ty j) +bc-en+)))
                       (setf k e))
                     (incf k))))
      ;; W6
      (dotimes (k n)
        (let ((c (svref ty k)))
          (when (or (= c +bc-es+) (= c +bc-et+) (= c +bc-cs+))
            (setf (svref ty k) +bc-on+))))
      ;; W7
      (dotimes (k n)
        (when (and (= (svref ty k) +bc-en+) (= (strong-before k) +bc-l+))
          (setf (svref ty k) +bc-l+)))
      ;; N0: paired brackets
      (let ((pairs '()) (stack '()) (e (level-direction level)))
        (block find-pairs
          (dotimes (k n)
            (when (= (svref ty k) +bc-on+)
              (let ((code (aref codes (svref seq k))))
                (multiple-value-bind (pair kind) (bidi-bracket code)
                  (case kind
                    (:open
                     (when (>= (length stack) 63) (return-from find-pairs))
                     (push (cons pair k) stack))
                    (:close
                     (let ((entry (member-if (lambda (s)
                                               (or (= (car s) code)
                                                   ;; (canonical equivalents)
                                                   (and (= code #x232A) (= (car s) #x3009))
                                                   (and (= code #x3009) (= (car s) #x232A))))
                                             stack)))
                       (when entry
                         (push (cons (cdr (first entry)) k) pairs)
                         (setf stack (rest entry)))))))))))
        (setf pairs (sort pairs #'< :key #'car))
        (flet ((strong-of (c)
                 (cond ((= c +bc-l+) +bc-l+)
                       ((or (= c +bc-r+) (= c +bc-en+) (= c +bc-an+)) +bc-r+)
                       (t nil))))
          (dolist (pair pairs)
            (let ((open (car pair)) (close (cdr pair)) (found-e nil) (found-o nil))
              (loop for k from (1+ open) below close
                    for s = (strong-of (svref ty k))
                    do (cond ((null s))
                             ((= s e) (setf found-e t))
                             (t (setf found-o t))))
              (let ((new (cond (found-e e)
                               (found-o
                                (let ((before (loop for k from (1- open) downto 0
                                                    for s = (strong-of (svref ty k))
                                                    when s return s
                                                    finally (return sos))))
                                  (if (/= before e) before e)))
                               (t nil))))
                (when new
                  (dolist (k (list open close))
                    (setf (svref ty k) new)
                    ;; NSMs after a bracket take its type
                    (loop for j from (1+ k) below n
                          while (= (svref original (- (svref seq j) start)) +bc-nsm+)
                          do (setf (svref ty j) new)))))))))
      ;; N1, N2: runs of neutral and isolate formatting characters
      (flet ((ni-p (c) (or (= c +bc-b+) (= c +bc-s+) (= c +bc-ws+) (= c +bc-on+)
                           (isolate-initiator-p c) (= c +bc-pdi+)))
             (as-strong (c) (if (or (= c +bc-en+) (= c +bc-an+)) +bc-r+ c)))
        (let ((k 0) (e (level-direction level)))
          (loop while (< k n)
                do (if (ni-p (svref ty k))
                       (let ((j k))
                         (loop while (and (< j n) (ni-p (svref ty j))) do (incf j))
                         (let* ((before (if (zerop k) sos (as-strong (svref ty (1- k)))))
                                (after (if (= j n) eos (as-strong (svref ty j))))
                                (new (if (= before after) before e)))
                           (loop for m from k below j do (setf (svref ty m) new)))
                         (setf k j))
                       (incf k)))))
      ;; I1, I2
      (dotimes (k n)
        (let ((c (svref ty k)) (i (svref seq k)))
          (if (evenp level)
              (cond ((= c +bc-r+) (setf (svref levels i) (+ level 1)))
                    ((or (= c +bc-an+) (= c +bc-en+)) (setf (svref levels i) (+ level 2))))
              (when (or (= c +bc-l+) (= c +bc-en+) (= c +bc-an+))
                (setf (svref levels i) (+ level 1)))))))))

(defun bidi-visual-order (levels)
  "L2: the indexes of the items of a line whose levels are LEVELS (a
sequence), in visual order (left to right)."
  (let* ((n (length levels))
         (order (make-array n))
         (lv (coerce levels 'simple-vector)))
    (dotimes (i n) (setf (svref order i) i))
    (when (plusp n)
      (let ((highest (reduce #'max lv))
            (lowest-odd (let ((m (reduce #'min lv))) (if (oddp m) m (1+ m)))))
        (loop for level from highest downto lowest-odd
              do (let ((i 0))
                   (loop while (< i n)
                         do (if (>= (svref lv i) level)
                                (let ((j i))
                                  (loop while (and (< j n) (>= (svref lv j) level)) do (incf j))
                                  ;; reverse [i, j) of ORDER and LV
                                  (loop for a from i
                                        for b downfrom (1- j)
                                        while (< a b)
                                        do (rotatef (svref order a) (svref order b))
                                           (rotatef (svref lv a) (svref lv b)))
                                  (setf i j))
                                (incf i)))))))
    order))

;;; ---- drawing right-to-left text

(defun rtl-runs (string start end)
  "Cut STRING[START,END), text at a right-to-left level, into runs for
drawing: a list of (START END STRONG), where STRONG runs (right-to-left
letters and their marks) are drawn right to left by the font's shaping,
and the others (spaces, punctuation) must be reversed (REVERSED-RUN)."
  (let ((runs '()) (run-start start) (run-strong nil))
    (loop for i from start below end
          do (let* ((c (bidi-class (char-code (char string i))))
                    (strong (cond ((or (= c +bc-r+) (= c +bc-al+)) t)
                                  ((or (= c +bc-nsm+) (= c +bc-bn+)) (if (= i start) nil run-strong))
                                  (t nil))))
               (when (and (> i run-start) (not (eq strong run-strong)))
                 (push (list run-start i run-strong) runs)
                 (setf run-start i))
               (setf run-strong strong)))
    (when (> end run-start)
      (push (list run-start end run-strong) runs))
    (nreverse runs)))

(defun reversed-run (string start end)
  "STRING[START,END) in reverse order, with the mirrored glyphs of
characters that have them (a bracket faces the other way); a mark stays
after its base."
  (let ((out (make-string (- end start))) (o 0) (i (1- end)))
    (loop while (>= i start)
          do (let ((base i))
               ;; the marks after the base character
               (loop while (and (> base start)
                                (= (bidi-class (char-code (char string base))) +bc-nsm+))
                     do (decf base))
               (loop for j from base to i
                     do (let* ((code (char-code (char string j)))
                               (mirror (and (= j base) (bidi-mirror code))))
                          (setf (char out o) (if mirror (code-char mirror) (char string j)))
                          (incf o)))
               (setf i (1- base))))
    out))

(defun visual-string (string paragraph-level)
  "STRING (one line) in visual order in a paragraph of PARAGRAPH-LEVEL,
with the characters at right-to-left levels mirrored.  For short text
drawn on its own, such as a list marker."
  (let* ((codes (map 'vector #'char-code string))
         (levels (bidi-levels codes paragraph-level))
         (order (bidi-visual-order levels))
         (out (make-string (length string))))
    (dotimes (k (length string) out)
      (let* ((i (svref order k))
             (code (svref codes i))
             (mirror (and (oddp (svref levels i)) (bidi-mirror code))))
        (setf (char out k) (code-char (or mirror code)))))))
