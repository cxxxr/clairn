;;;; Character sets, Unicode properties and case mappings.
;;;;
;;;; A character set ("cset") is a list of conses (LO . HI), inclusive, in
;;;; increasing order, that neither overlap nor touch.

(defpackage :clairn/regex/unicode
  (:use :cl :clairn/util)
  (:import-from :clairn/regex/unicode-data
                #:*unicode-sets* #:*unicode-properties* #:*unicode-string-properties*
                #:*case-upper-data* #:*case-fold-data*)
  (:export #:regex-error #:regex-error-message #:regex-syntax-error
           #:regex-backtrack-limit-exceeded #:syntax-error #:cset-normalize #:cset-union
           #:cset-complement #:cset-intersection #:cset-difference #:cset-single #:canonicalize
           #:cset-close-case #:cset-fold #:fold-fixed-cset #:id-start-p #:id-continue-p
           #:property-names #:unicode-property-cset #:unicode-string-property))
(in-package :clairn/regex/unicode)

(define-condition regex-error (error)
  ((message :initarg :message :reader regex-error-message))
  (:report (lambda (c stream) (write-string (regex-error-message c) stream))))

(define-condition regex-syntax-error (regex-error) ())

(define-condition regex-backtrack-limit-exceeded (regex-error) ())

(defun syntax-error (control &rest args)
  (error 'regex-syntax-error
         :message (apply #'format nil control args)))

;;; ---- csets

(defun cset-normalize (ranges)
  "The cset of the conses RANGES, given in any order and overlapping."
  (let ((sorted (sort (copy-list ranges) #'< :key #'car))
        (result '()))
    (dolist (r sorted)
      (let ((last (car result)))
        (if (and last (<= (car r) (1+ (cdr last))))
            (when (> (cdr r) (cdr last))
              (setf (car result) (cons (car last) (cdr r))))
            (push (cons (car r) (cdr r)) result))))
    (nreverse result)))

(defun cset-union (a b)
  (cond ((null a) b)
        ((null b) a)
        (t
         ;; merge the two sorted lists, then join what touches
         (let ((result '()))
           (flet ((add (r)
                    (let ((last (car result)))
                      (if (and last (<= (car r) (1+ (cdr last))))
                          (when (> (cdr r) (cdr last))
                            (setf (car result) (cons (car last) (cdr r))))
                          (push r result)))))
             (loop
               (cond ((and (null a) (null b)) (return))
                     ((or (null b) (and a (<= (caar a) (caar b))))
                      (add (pop a)))
                     (t (add (pop b))))))
           (nreverse result)))))

(defun cset-complement (a max)
  "The characters 0..MAX that are not in A."
  (let ((result '()) (next 0))
    (dolist (r a)
      (when (> (car r) next)
        (push (cons next (1- (car r))) result))
      (setf next (1+ (cdr r))))
    (when (<= next max)
      (push (cons next max) result))
    (nreverse result)))

(defun cset-intersection (a b)
  (let ((result '()))
    (loop
      (when (or (null a) (null b)) (return))
      (let ((lo (max (caar a) (caar b)))
            (hi (min (cdar a) (cdar b))))
        (when (<= lo hi) (push (cons lo hi) result))
        (if (< (cdar a) (cdar b)) (pop a) (pop b))))
    (nreverse result)))

(defun cset-difference (a b)
  (cset-intersection a (cset-complement b #x10FFFF)))

(defun cset-member (c cset)
  (dolist (r cset nil)
    (when (< c (car r)) (return nil))
    (when (<= c (cdr r)) (return t))))

(defun cset-single (c) (list (cons c c)))

(defun cset-size (cset)
  (let ((n 0))
    (dolist (r cset n) (incf n (1+ (- (cdr r) (car r)))))))

;;; ---- the generated tables

(defun decode-numbers (string)
  "The list of numbers written in STRING (see unicode-data.lisp)."
  (declare (string string))
  (let ((result '()) (value 0) (scale 1))
    (dotimes (i (length string))
      (let* ((code (char-code (char string i)))
             (digit (cond ((<= 48 code 57) (- code 48))
                          ((<= 65 code 90) (- code 55))
                          ((<= 97 code 122) (- code 61))
                          ((= code 43) 62)
                          (t 63))))
        (cond ((< digit 32)
               (push (+ value (* digit scale)) result)
               (setf value 0 scale 1))
              (t
               (incf value (* (- digit 32) scale))
               (setf scale (* scale 32))))))
    (nreverse result)))

(defun decode-cset (string)
  (let ((numbers (decode-numbers string)) (prev 0) (result '()))
    (loop while numbers
          do (let* ((lo (+ prev (pop numbers)))
                    (hi (+ lo (pop numbers))))
               (push (cons lo hi) result)
               (setf prev hi)))
    (nreverse result)))

(defvar *decoded-sets* (make-hash-table #+sbcl :synchronized #+sbcl t)
  "index of *unicode-sets* -> cset")

(defun unicode-set (index)
  (or (gethash index *decoded-sets*)
      (setf (gethash index *decoded-sets*)
            (decode-cset (aref *unicode-sets* index)))))

(defvar *property-names* nil
  "A table from (kind . name) to the entry of *unicode-properties*; KIND is
:GC, :SCRIPT or :BINARY.")

(defun property-names ()
  (or *property-names*
      (let ((table (make-hash-table :test 'equal)))
        (dolist (entry *unicode-properties*)
          (dolist (name (second entry))
            (setf (gethash (cons (first entry) name) table) entry)))
        (setf *property-names* table))))

(defun unicode-property-cset (name value)
  "The cset of \\p{NAME=VALUE}, or of \\p{NAME} when VALUE is NIL.  NIL when
there is no such property."
  (let ((table (property-names)))
    (flet ((lookup (kind key) (gethash (cons kind key) table)))
      (cond ((null value)
             (let ((entry (or (lookup :gc name) (lookup :binary name))))
               (and entry (unicode-set (third entry)))))
            ((or (string= name "General_Category") (string= name "gc"))
             (let ((entry (lookup :gc value)))
               (and entry (unicode-set (third entry)))))
            ((or (string= name "Script") (string= name "sc"))
             (let ((entry (lookup :script value)))
               (and entry (unicode-set (third entry)))))
            ((or (string= name "Script_Extensions") (string= name "scx"))
             (let ((entry (lookup :script value)))
               (and entry (unicode-set (fourth entry)))))
            (t nil)))))

(defvar *string-properties* (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t)
  "name -> (cset . strings) of a property of strings")

(defun unicode-string-property (name)
  "The property of strings NAME (with the v flag): the cset of its single
code points and the list of its longer strings, each a list of code points.
NIL when there is no such property."
  (let ((known (gethash name *string-properties*)))
    (cond
      (known (values (car known) (cdr known) t))
      ((string= name "RGI_Emoji")
       (let ((cset '()) (strings '()))
         (dolist (entry *unicode-string-properties*)
           (multiple-value-bind (cs ss) (unicode-string-property (car entry))
             (setf cset (cset-union cset cs)
                   strings (append ss strings))))
         (setf (gethash name *string-properties*) (cons cset strings))
         (values cset strings t)))
      (t
       (let ((entry (assoc name *unicode-string-properties* :test #'string=)))
         (when entry
           (let ((numbers (decode-numbers (cdr entry)))
                 (prev 0) (singles '()) (strings '()))
             (loop while numbers
                   do (let ((seq '()))
                        (dotimes (i (pop numbers))
                          (let ((z (pop numbers)))
                            (setf prev (+ prev (if (evenp z) (floor z 2) (- (floor (1+ z) 2)))))
                            (push prev seq)))
                        (if (cdr seq)
                            (push (nreverse seq) strings)
                            (push (cons (car seq) (car seq)) singles))))
             (let ((cset (cset-normalize singles)))
               (setf (gethash name *string-properties*) (cons cset strings))
               (values cset strings t)))))))))

(defvar *id-start* nil)
(defvar *id-continue* nil)

(defun make-membership-vectors (cset)
  "CSET as a vector of its bounds, for a binary search."
  (let ((v (make-array (* 2 (length cset)))) (i 0))
    (dolist (r cset v)
      (setf (aref v i) (car r) (aref v (1+ i)) (cdr r))
      (incf i 2))))

(defun bounds-member (c v)
  (let ((lo 0) (hi (1- (floor (length v) 2))))
    (loop
      (when (> lo hi) (return nil))
      (let ((mid (floor (+ lo hi) 2)))
        (cond ((< c (aref v (* 2 mid))) (setf hi (1- mid)))
              ((> c (aref v (1+ (* 2 mid)))) (setf lo (1+ mid)))
              (t (return t)))))))

(defun id-start-p (c)
  (or (<= 97 c 122) (<= 65 c 90) (= c 36) (= c 95)
      (and (>= c 128)
           (bounds-member c (or *id-start*
                                (setf *id-start*
                                      (make-membership-vectors
                                       (unicode-property-cset "ID_Start" nil))))))))

(defun id-continue-p (c)
  (or (<= 97 c 122) (<= 65 c 90) (<= 48 c 57) (= c 36) (= c 95)
      (= c #x200C) (= c #x200D)
      (and (>= c 128)
           (bounds-member c (or *id-continue*
                                (setf *id-continue*
                                      (make-membership-vectors
                                       (unicode-property-cset "ID_Continue" nil))))))))

;;; ---- case
;;;
;;; Two mappings (ECMA-262 Canonicalize): without the u and v flags a code
;;; unit maps to its uppercase; with them a code point maps to its simple
;;; case folding.  A CASE-MAP holds one of them.

(defstruct case-map
  (table (make-hash-table) :type hash-table)   ; character -> its image, when it differs
  (special #() :type simple-vector)            ; sorted: every character that maps or is an image
  (partners #() :type simple-vector)           ; for each of SPECIAL, the others with its image
  (domain nil))                                ; cset of the characters that map

(defvar *upper-map* nil)
(defvar *fold-map* nil)

(defun decode-case-map (string)
  (let ((numbers (decode-numbers string))
        (map (make-case-map))
        (prev 0) (special '()) (domain '()))
    (loop while numbers
          do (let* ((from (+ prev (pop numbers)))
                    (z (pop numbers))
                    (to (+ from (if (evenp z) (floor z 2) (- (floor (1+ z) 2))))))
               (setf (gethash from (case-map-table map)) to)
               (push from special)
               (push to special)
               (push (cons from from) domain)
               (setf prev from)))
    (setf (case-map-special map)
          (coerce (remove-duplicates (sort special #'<)) 'simple-vector)
          (case-map-domain map) (cset-normalize domain))
    (let* ((special (case-map-special map))
           (table (case-map-table map))
           (classes (make-hash-table))
           (partners (make-array (length special))))
      (loop for s across special
            do (push s (gethash (gethash s table s) classes)))
      (loop for s across special
            for i from 0
            do (setf (svref partners i)
                     (remove s (gethash (gethash s table s) classes))))
      (setf (case-map-partners map) partners))
    map))

(defun the-case-map (unicode)
  (if unicode
      (or *fold-map* (setf *fold-map* (decode-case-map *case-fold-data*)))
      (or *upper-map* (setf *upper-map* (decode-case-map *case-upper-data*)))))

(defun canonicalize (c unicode)
  "Canonicalize of ECMA-262 for an ignore-case match."
  (declare (fixnum c))
  (cond ((< c 128)
         (if unicode
             (if (<= 65 c 90) (+ c 32) c)
             (if (<= 97 c 122) (- c 32) c)))
        (t (values (gethash c (case-map-table (the-case-map unicode)) c)))))

(defun cset-close-case (cset unicode)
  "Every character whose canonical form is that of a member of CSET."
  (let* ((map (the-case-map unicode))
         (special (case-map-special map))
         (partners (case-map-partners map))
         (count (length special))
         (added '()))
    (declare (simple-vector special partners) (fixnum count))
    (dolist (r cset)
      ;; the special characters within R: from the first one not below it
      (let ((lo 0) (hi count) (from (car r)) (to (cdr r)))
        (declare (fixnum lo hi from to))
        (loop while (< lo hi)
              do (let ((mid (floor (+ lo hi) 2)))
                   (if (< (the fixnum (svref special mid)) from)
                       (setf lo (1+ mid))
                       (setf hi mid))))
        (loop for i of-type fixnum from lo below count
              while (<= (the fixnum (svref special i)) to)
              do (dolist (m (svref partners i))
                   (declare (fixnum m))
                   (unless (<= from m to)
                     (push (cons m m) added))))))
    (if added
        (cset-union cset (cset-normalize added))
        cset)))

(defun cset-fold (cset)
  "The simple case foldings of the members of CSET (v flag with i)."
  (let* ((map (the-case-map t))
         (table (case-map-table map))
         (inside (cset-intersection cset (case-map-domain map))))
    (if (null inside)
        cset
        (let ((images '()))
          (dolist (r inside)
            (loop for c from (car r) to (cdr r)
                  do (let ((f (gethash c table)))
                       (push (cons f f) images))))
          (cset-union (cset-difference cset (case-map-domain map))
                      (cset-normalize images))))))

(defvar *fold-fixed-cset* nil)

(defun fold-fixed-cset ()
  "The code points that are their own simple case folding."
  (or *fold-fixed-cset*
      (setf *fold-fixed-cset*
            (cset-complement (case-map-domain (the-case-map t)) #x10FFFF))))
