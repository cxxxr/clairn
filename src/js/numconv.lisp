;;;; Numbers <-> strings for the JavaScript engine, exactly.
;;;;
;;;; A JavaScript number is a DOUBLE-FLOAT, or an integer below 2^29 in
;;;; magnitude (a "smi").  The functions here take both and return either
;;;; (never the integer 0 for -0).  Strings are simple strings.
;;;;
;;;; Everything is computed with integers: the doubles are taken apart with
;;;; INTEGER-DECODE-FLOAT and built with SCALE-FLOAT from a significand that
;;;; is already rounded, so nothing depends on how the host rounds or prints.
;;;; The only double arithmetic is where one IEEE operation is known to give
;;;; the exact answer.  Nothing here signals for NaN or the infinities, with
;;;; or without WITH-FLOAT-TRAPS-MASKED-PORTABLY.
;;;;
;;;; Needs float.lisp and JS-WHITESPACE-CHAR-P of unicode.lisp.

(defpackage :clairn/js/numconv
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:+-infinity+ #:+infinity+ #:+nan+ #:infinite-p #:nan-p)
  (:import-from :clairn/js/unicode #:js-whitespace-char-p)
  (:export #:%integer-to-decimal-string #:%ratio-to-double #:%round-to-double #:%shortest-digits
           #:bigint-to-js-string #:integer-to-double #:number-to-exponential #:number-to-fixed
           #:number-to-js-string #:number-to-precision #:number-to-radix-string #:parse-js-float
           #:parse-js-int #:scan-js-decimal #:string-to-js-bigint #:string-to-js-number))
(in-package :clairn/js/numconv)

;;; ---- powers of ten

(defvar *powers-of-ten* (make-array 360 :initial-element nil))

(defun %pow10 (k)
  "10^K, for an integer K >= 0."
  (declare (fixnum k))
  (let ((table *powers-of-ten*))
    (declare (simple-vector table))
    (if (< k (length table))
        (or (svref table k)
            (let ((p 1))
              ;; fill the table up to K (no recursion)
              (dotimes (i (1+ k) p)
                (if (svref table i)
                    (setf p (svref table i))
                    (setf (svref table i) (if (= i 0) 1 (setf p (* p 10))))))))
        (expt 10 k))))

;;; ---- integers -> doubles

(defun %round-to-double (m sticky e)
  "The double nearest to (M + s) * 2^E for the integer M >= 0, where s is 0
if STICKY is false, else some number in (0, 1); ties to even, overflow to
an infinity.  With STICKY, M must have at least 55 bits."
  (let* ((len (integer-length m))
         (top (+ e len -1))             ; the value is in [2^top, 2^(top+1))
         ;; the bits a double has for it: 53, fewer if denormalized
         (keep (if (>= top -1022) 53 (+ top 1075)))
         (drop (- len keep)))
    (if (<= drop 0)
        (if (zerop m) 0d0 (scale-float (float m 1d0) e))
        (let ((q (ash m (- drop))))
          (when (and (logbitp (1- drop) m)
                     (or sticky
                         (oddp q)
                         (and (> drop 1)
                              (logtest m (1- (ash 1 (1- drop)))))))
            (setf q (1+ q)))
          (cond ((zerop q) 0d0)
                ((> (+ (integer-length q) e drop) 1024) +infinity+)
                (t (scale-float (float q 1d0) (+ e drop))))))))

(defun integer-to-double (n)
  "The double nearest to the integer N (ties to even; an infinity beyond
the doubles)."
  (cond ((typep n 'fixnum) (float n 1d0))
        ((minusp n) (- (%round-to-double (- n) nil 0)))
        (t (%round-to-double n nil 0))))

(defun %ratio-to-double (num den)
  "The double nearest to NUM/DEN, for integers NUM, DEN > 0."
  ;; a quotient of 55 or 56 bits; the remainder only matters as nonzero
  (let ((s (- 55 (- (integer-length num) (integer-length den)))))
    (multiple-value-bind (q r)
        (if (>= s 0)
            (floor (ash num s) den)
            (floor num (ash den (- s))))
      (%round-to-double q (not (eql r 0)) (- s)))))

(declaim (type (simple-array double-float (23)) *exact-powers-of-ten*))
(defvar *exact-powers-of-ten*
  (let ((v (make-array 23 :element-type 'double-float :initial-element 0d0)))
    (dotimes (i 23 v)
      (setf (aref v i) (integer-to-double (expt 10 i)))))
  "10^0 ... 10^22, the powers of ten that are doubles exactly.")

(defun decimal-to-double (digits exponent)
  "The double nearest to DIGITS * 10^EXPONENT (ties to even; an infinity
beyond the doubles).  DIGITS is a non-negative integer, or a string of
decimal digits."
  (let ((d (if (stringp digits) (%parse-digit-string digits) digits))
        (e exponent))
    (declare (fixnum e))
    (cond ((eql d 0) 0d0)
          ((and (< d 9007199254740992) (<= -22 e 22))
           ;; both operands are exact, so the one operation rounds correctly
           (if (minusp e)
               (/ (float d 1d0) (aref *exact-powers-of-ten* (- e)))
               (* (float d 1d0) (aref *exact-powers-of-ten* e))))
          ((>= e 0)
           (if (> e 310)
               +infinity+
               (integer-to-double (* d (%pow10 e)))))
          ;; d < 2^len and 10^e < 2^(3e): below half the least double
          ((< (+ (integer-length d) (* 3 e)) -1080) 0d0)
          (t (%ratio-to-double d (%pow10 (- e)))))))

(defun %parse-digit-string (string)
  (let ((big 0) (acc 0) (nacc 0))
    (declare (fixnum acc nacc))
    (dotimes (i (length string))
      (setf acc (+ (* acc 10) (- (char-code (char string i)) 48)))
      (incf nacc)
      (when (= nacc 8)
        (setf big (+ (* big 100000000) acc) acc 0 nacc 0)))
    (if (eql big 0)
        acc
        (+ (* big (%pow10 nacc)) acc))))

;;; ---- scanning

(declaim (inline %digit-value))
(defun %digit-value (char radix)
  "The weight of the ASCII digit or letter CHAR in RADIX, or NIL."
  (declare (fixnum radix))
  (let* ((code (char-code char))
         (w (cond ((<= 48 code 57) (- code 48))
                  ((<= 97 code 122) (- code 87))
                  ((<= 65 code 90) (- code 55))
                  (t 99))))
    (declare (fixnum code w))
    (and (< w radix) w)))

(defun %skip-whitespace (string start end)
  (declare (simple-string string) (fixnum start end))
  (loop while (and (< start end) (js-whitespace-char-p (schar string start)))
        do (incf start))
  start)

(defun %skip-whitespace-back (string start end)
  (declare (simple-string string) (fixnum start end))
  (loop while (and (< start end) (js-whitespace-char-p (schar string (1- end))))
        do (decf end))
  end)

(defun %match-at (string start end literal)
  "The index after LITERAL if STRING has it at START, else NIL."
  (declare (simple-string string literal) (fixnum start end))
  (let ((n (length literal)))
    (and (<= (+ start n) end)
         (dotimes (i n t)
           (unless (char= (schar string (+ start i)) (schar literal i))
             (return nil)))
         (+ start n))))

(defun scan-js-decimal (string start end)
  "Read the longest unsigned decimal literal of STRING from START (below
END): digits [. digits] [e [+-] digits], or . digits [e [+-] digits].
Returns its value, correctly rounded, and the index after it; NIL and START
if there is none.  (No sign, no Infinity, no hex, no separators.)"
  (declare (simple-string string) (fixnum start end))
  (let ((i start)
        (acc 0) (nacc 0)                ; the last digits, at most 8
        (big 0)                         ; the digits before them
        (nsig 0)                        ; significant digits taken
        (exp10 0)
        (any nil) (sticky nil) (plain t))
    (declare (fixnum i acc nacc nsig exp10))
    (flet ((digit (d fraction)
             (declare (fixnum d))
             (cond ((and (= nsig 0) (= d 0))
                    (when fraction (decf exp10)))
                   ;; no boundary between two doubles has more than 767
                   ;; digits: the rest only matters as zero or not
                   ((< nsig 800)
                    (incf nsig)
                    (setf acc (+ (* acc 10) d))
                    (incf nacc)
                    (when (= nacc 8)
                      (setf big (+ (* big 100000000) acc) acc 0 nacc 0))
                    (when fraction (decf exp10)))
                   (t
                    (unless (= d 0) (setf sticky t))
                    (unless fraction (incf exp10))))))
      (declare (inline digit))
      (loop while (< i end)
            do (let ((d (- (char-code (schar string i)) 48)))
                 (if (<= 0 d 9)
                     (progn (digit d nil) (setf any t) (incf i))
                     (return))))
      (when (and (< i end) (char= (schar string i) #\.))
        (let ((j (1+ i)) (fraction-digits nil))
          (declare (fixnum j))
          (loop while (< j end)
                do (let ((d (- (char-code (schar string j)) 48)))
                     (if (<= 0 d 9)
                         (progn (digit d t) (setf fraction-digits t) (incf j))
                         (return))))
          (when (or any fraction-digits)
            (setf i j any t plain nil))))
      (unless any
        (return-from scan-js-decimal (values nil start)))
      (when (and (< i end)
                 (let ((c (schar string i))) (or (char= c #\e) (char= c #\E))))
        (let ((j (1+ i)) (negative nil) (ex 0) (digits nil))
          (declare (fixnum j ex))
          (when (< j end)
            (let ((c (schar string j)))
              (cond ((char= c #\+) (incf j))
                    ((char= c #\-) (setf negative t) (incf j)))))
          (loop while (< j end)
                do (let ((d (- (char-code (schar string j)) 48)))
                     (if (<= 0 d 9)
                         (progn (when (< ex 10000000) (setf ex (+ (* ex 10) d)))
                                (setf digits t)
                                (incf j))
                         (return))))
          (when digits
            (setf i j plain nil)
            (if negative (decf exp10 ex) (incf exp10 ex)))))
      (cond ((and plain (eql big 0))
             (values acc i))
            (t
             (let ((d (if (eql big 0)
                          acc
                          (+ (* big (%pow10 nacc)) acc))))
               (when sticky
                 (setf d (1+ (* d 10)))
                 (decf exp10))
               (values (decimal-to-double d exp10) i)))))))

(defun %scan-radix-integer (string start end radix)
  "Read digits of RADIX from START.  Returns the integer (:INFINITY when it
is beyond every double; NIL when there is no digit) and the index after."
  (declare (simple-string string) (fixnum start end radix))
  (let ((i start) (big 0) (acc 0) (mult 1) (nsig 0))
    (declare (fixnum i acc mult nsig))
    (loop while (< i end)
          do (let ((d (%digit-value (schar string i) radix)))
               (unless d (return))
               (incf i)
               (cond ((and (= nsig 0) (= d 0)))
                     ;; 1100 digits are more than 2^1024 in every radix
                     ((< nsig 1100)
                      (incf nsig)
                      (setf acc (+ (* acc radix) d)
                            mult (* mult radix))
                      (when (>= mult 262144)
                        (setf big (+ (* big mult) acc) acc 0 mult 1)))
                     (t (setf nsig 1101)))))
    (cond ((= i start) (values nil start))
          ((> nsig 1100) (values :infinity i))
          (t (values (if (eql big 0) acc (+ (* big mult) acc)) i)))))

(declaim (inline %integer-to-number %negate-number))
(defun %integer-to-number (n)
  (cond ((eq n :infinity) +infinity+)
        ((< n 536870912) n)
        (t (integer-to-double n))))

(defun %negate-number (x)
  (if (eql x 0) -0d0 (- x)))

;;; ---- strings -> numbers

(defun string-to-js-number (string)
  "StringToNumber of ECMAScript, what Number(\"...\") does: the number
STRING denotes, correctly rounded, or NaN."
  (declare (simple-string string))
  ;; the common case first: a few digits and nothing else
  (let ((n (length string)))
    (when (< 0 n 9)
      (let ((acc 0))
        (declare (fixnum acc))
        (dotimes (i n (return-from string-to-js-number acc))
          (let ((d (- (char-code (schar string i)) 48)))
            (if (<= 0 d 9)
                (setf acc (+ (* acc 10) d))
                (return)))))))
  (let* ((end (length string))
         (start (%skip-whitespace string 0 end))
         (negative nil))
    (declare (fixnum start end))
    (setf end (%skip-whitespace-back string start end))
    (when (= start end)
      (return-from string-to-js-number 0))
    (let ((c (schar string start)))
      (when (and (char= c #\0) (> (- end start) 2))
        (let* ((p (schar string (1+ start)))
               (radix (case p ((#\x #\X) 16) ((#\o #\O) 8) ((#\b #\B) 2) (t nil))))
          (when radix
            (multiple-value-bind (n pos)
                (%scan-radix-integer string (+ start 2) end radix)
              (return-from string-to-js-number
                (if (and n (= pos end)) (%integer-to-number n) +nan+))))))
      (cond ((char= c #\+) (incf start))
            ((char= c #\-) (setf negative t) (incf start)))
      (when (and (< start end) (char= (schar string start) #\I))
        (return-from string-to-js-number
          (cond ((not (eql (%match-at string start end "Infinity") end)) +nan+)
                (negative +-infinity+)
                (t +infinity+))))
      (multiple-value-bind (value pos) (scan-js-decimal string start end)
        (cond ((or (null value) (/= pos end)) +nan+)
              (negative (%negate-number value))
              (t value))))))

(defun parse-js-float (string)
  "The global parseFloat: the value of the longest prefix of STRING (after
leading white space) that is a decimal literal, or NaN."
  (declare (simple-string string))
  (let* ((end (length string))
         (start (%skip-whitespace string 0 end))
         (negative nil))
    (declare (fixnum start end))
    (when (< start end)
      (let ((c (schar string start)))
        (cond ((char= c #\+) (incf start))
              ((char= c #\-) (setf negative t) (incf start)))))
    (if (%match-at string start end "Infinity")
        (if negative +-infinity+ +infinity+)
        (let ((value (scan-js-decimal string start end)))
          (cond ((null value) +nan+)
                (negative (%negate-number value))
                (t value))))))

(defun parse-js-int (string radix)
  "The global parseInt.  RADIX is the second argument after ToInt32 (0 when
it is undefined)."
  (declare (simple-string string) (integer radix))
  (let* ((end (length string))
         (start (%skip-whitespace string 0 end))
         (negative nil)
         (strip-prefix t))
    (declare (fixnum start end))
    (when (< start end)
      (let ((c (schar string start)))
        (cond ((char= c #\+) (incf start))
              ((char= c #\-) (setf negative t) (incf start)))))
    (cond ((= radix 0) (setf radix 10))
          ((or (< radix 2) (> radix 36)) (return-from parse-js-int +nan+))
          ((/= radix 16) (setf strip-prefix nil)))
    (when (and strip-prefix
               (<= (+ start 2) end)
               (char= (schar string start) #\0)
               (let ((p (schar string (1+ start))))
                 (or (char= p #\x) (char= p #\X))))
      (incf start 2)
      (setf radix 16))
    (let ((n (%scan-radix-integer string start end radix)))
      (cond ((null n) +nan+)
            (negative (%negate-number (%integer-to-number n)))
            (t (%integer-to-number n))))))

(defun string-to-js-bigint (string)
  "StringToBigInt of ECMAScript: the integer STRING denotes, or NIL."
  (declare (simple-string string))
  (let* ((end (length string))
         (start (%skip-whitespace string 0 end))
         (negative nil)
         (radix 10))
    (declare (fixnum start end radix))
    (setf end (%skip-whitespace-back string start end))
    (when (= start end)
      (return-from string-to-js-bigint 0))
    (let ((c (schar string start)))
      (cond ((and (char= c #\0) (> (- end start) 2)
                  (case (schar string (1+ start))
                    ((#\x #\X) (setf radix 16))
                    ((#\o #\O) (setf radix 8))
                    ((#\b #\B) (setf radix 2))
                    (t nil)))
             (incf start 2))
            ((char= c #\+) (incf start))
            ((char= c #\-) (setf negative t) (incf start))))
    (and (< start end)
         (loop for i of-type fixnum from start below end
               always (%digit-value (schar string i) radix))
         (let ((n (parse-integer string :start start :end end :radix radix)))
           (if negative (- n) n)))))

;;; ---- digits of integers

(declaim (inline %count-digits))
(defun %count-digits (n)
  "The number of decimal digits of the integer N, 0 <= N < 10^8."
  (declare (fixnum n))
  (cond ((< n 10) 1) ((< n 100) 2) ((< n 1000) 3) ((< n 10000) 4)
        ((< n 100000) 5) ((< n 1000000) 6) ((< n 10000000) 7) (t 8)))

(declaim (inline %put-digits))
(defun %put-digits (string start n count)
  "Write the last COUNT decimal digits of N (< 10^8) into STRING at START."
  (declare (simple-string string) (fixnum start n count))
  (let ((i (+ start count)))
    (declare (fixnum i))
    (loop while (> i start)
          do (multiple-value-bind (q r) (floor n 10)
               (declare (fixnum q r))
               (decf i)
               (setf (schar string i) (code-char (+ 48 r))
                     n q))))
  string)

(defun %decimal-digits (n)
  "The decimal digits of the integer N >= 0, as a fresh string."
  (cond ((< n 100000000)
         (let ((len (%count-digits n)))
           (%put-digits (make-string len) 0 n len)))
        ((< n 10000000000000000)
         (multiple-value-bind (hi lo) (floor n 100000000)
           (let* ((len (%count-digits hi))
                  (s (make-string (+ len 8))))
             (%put-digits s 0 hi len)
             (%put-digits s len lo 8))))
        ((< n 1000000000000000000000000)
         (multiple-value-bind (hi rest) (floor n 10000000000000000)
           (multiple-value-bind (mid lo) (floor rest 100000000)
             (let* ((len (%count-digits hi))
                    (s (make-string (+ len 16))))
               (%put-digits s 0 hi len)
               (%put-digits s len mid 8)
               (%put-digits s (+ len 8) lo 8)))))
        (t (%big-integer-string n 10))))

(defun %big-integer-string (n radix)
  ;; the printer of the host, for integers only; the result is a string of
  ;; CHARACTERs like every other (SBCL prints into a base string)
  (let ((s (write-to-string n :base radix :radix nil :readably nil :pretty nil)))
    (coerce (if (> radix 10) (ascii-downcase s) s)
            '(simple-array character (*)))))

(defun %integer-to-decimal-string (n)
  "The decimal digits of the integer N, with - if it is negative."
  (cond ((and (<= 0 n) (< n 10))
         (string (code-char (+ 48 n))))
        ((minusp n)
         (let ((m (- n)))
           (if (< m 100000000)
               (let* ((len (%count-digits m))
                      (s (make-string (1+ len))))
                 (setf (schar s 0) #\-)
                 (%put-digits s 1 m len))
               (concatenate 'simple-string "-" (%decimal-digits m)))))
        (t (%decimal-digits n))))

(defun bigint-to-js-string (integer radix)
  "BigInt.prototype.toString: the digits of INTEGER in RADIX (2 to 36,
lower case)."
  (if (= radix 10)
      (%integer-to-decimal-string integer)
      (%big-integer-string integer radix)))

;;; ---- the shortest digits of a double

(defun %shortest-fast (a)
  "For a double A in [1e-7, 1e21): if 15 digits denote it, the integer of
those 15 digits D and M such that A is the double nearest to D * 10^-M.
Else NIL.  (Then no other decimal of 15 digits or fewer denotes A, so D
without its last zeros is the shortest.)"
  (declare (type (double-float 1d-7 1d21) a))
  (let ((powers *exact-powers-of-ten*)
        (k 0))
    (declare (fixnum k))
    ;; about the exponent: 10^k <= a < 10^(k+1) (corrected below)
    (if (>= a 1d0)
        (loop while (and (< k 20) (>= a (aref powers (1+ k))))
              do (incf k))
        (loop do (decf k)
              until (or (= k -8) (>= (* a (aref powers (- k))) 1d0))))
    (let ((m (- 14 k)))
      (declare (fixnum m))
      (dotimes (try 3 nil)
        (unless (<= -6 m 22) (return nil))
        (let* ((scaled (if (>= m 0)
                           (* a (aref powers m))
                           (/ a (aref powers (- m)))))
               ;; the error of SCALED is below 0.23, so that D is the
               ;; integer of 15 digits nearest to A * 10^M, if any is that near
               (d (if (< scaled 1d16)
                      (truncate (+ (the (double-float 0d0 1d16) scaled) 0.5d0))
                      (return nil))))
          (declare (double-float scaled))
          (cond ((>= d 1000000000000000) (decf m))
                ((< d 100000000000000) (incf m))
                (t
                 ;; D and the power are exact: one correctly rounded operation
                 (let ((back (if (>= m 0)
                                 (/ (float d 1d0) (aref powers m))
                                 (* (float d 1d0) (aref powers (- m))))))
                   (return (if (= back a) (values d m) nil))))))))))

(defun %shortest-general (a)
  "For a finite double A > 0: the integer S with the fewest digits and K
such that A is the double nearest to S * 10^K; of several S, the nearest to
A, then the even one."
  (declare (double-float a))
  (multiple-value-bind (f e) (integer-decode-float a)
    ;; a significand of 53 bits, or the exponent -1074 of the denormalized
    (cond ((< e -1074)
           (setf f (ash f (- e -1074)) e -1074))
          ((and (> e -1074) (< (integer-length f) 53))
           (let ((s (min (- 53 (integer-length f)) (+ e 1074))))
             (setf f (ash f s) e (- e s)))))
    (let* (;; the double below is nearer when A is a power of two
           (unequal (and (= f 4503599627370496) (> e -1074)))
           ;; the ends of the interval read back as A when F is even
           (inclusive (evenp f))
           ;; A = MID-R * 2^E2, the interval is (MID-R - 1, MID-R + UP) * 2^E2
           (mid-r (if unequal (* 4 f) (* 2 f)))
           (up (if unequal 2 1))
           (e2 (if unequal (- e 2) (- e 1)))
           ;; about floor(log10(A)); corrected below
           (k (floor (* (+ e (integer-length f) -1) 78913) 262144)))
      (declare (fixnum e2 k up))
      (loop
        ;; scale by 10^P so that A becomes a number of 17 digits
        (let* ((p (- 16 k))
               (unit (if (> p 0) (%pow10 p) 1))
               (unit (if (> e2 0) (ash unit e2) unit))
               (shift (if (< e2 0) (- e2) 0))
               (den (if (< p 0) (%pow10 (- p)) nil))
               (mid (* mid-r unit))
               (q 0) (r 0))
          (declare (fixnum p shift))
          (flet ((divide (x)
                   ;; X / (2^SHIFT * DEN): the quotient, and whether it is exact
                   (cond (den
                          (multiple-value-bind (q r) (floor x (ash den shift))
                            (values q (eql r 0))))
                         ((= shift 0) (values x t))
                         (t
                          (let ((q (ash x (- shift))))
                            (values q (= (ash q shift) x)))))))
            (if den
                (multiple-value-setq (q r) (floor mid (ash den shift)))
                (setf q (ash mid (- shift))
                      r (- mid (ash q shift))))
            (cond
              ((>= q 100000000000000000) (incf k))
              ((< q 10000000000000000) (decf k))
              (t
               (let ((low-n 0) (high-n 0))
                 ;; the integers in the interval are LOW-N ... HIGH-N
                 (multiple-value-bind (lq exact) (divide (- mid unit))
                   (setf low-n (if (and exact inclusive) lq (1+ lq))))
                 (multiple-value-bind (hq exact) (divide (+ mid (* up unit)))
                   (setf high-n (if (and exact (not inclusive)) (1- hq) hq)))
                 ;; the largest power of ten with a multiple among them
                 (let ((j 0) (pj 1))
                   (declare (fixnum j))
                   (loop
                     (let ((next (* pj 10)))
                       (if (>= (* (floor high-n next) next) low-n)
                           (setf j (1+ j) pj next)
                           (return))))
                   (if (= j 0)
                       (let* ((full (if den (ash den shift) (ash 1 shift)))
                              (twice (* 2 r))
                              (c (if (or (> twice full)
                                         (and (= twice full) (oddp q)))
                                     (1+ q)
                                     q)))
                         (cond ((> c high-n) (setf c q))
                               ((< c low-n) (setf c (1+ q))))
                         (return-from %shortest-general (values c (- p))))
                       ;; the multiples around A
                       (let* ((s1 (floor q pj))
                              (c1 (* s1 pj))
                              (in1 (>= c1 low-n))
                              (in2 (<= (+ c1 pj) high-n))
                              (twice (* 2 (- q c1))))
                         (return-from %shortest-general
                           (values (cond ((not in2) s1)
                                         ((not in1) (1+ s1))
                                         ((> twice pj) (1+ s1))
                                         ((< twice pj) s1)
                                         ((not (eql r 0)) (1+ s1))
                                         ((evenp s1) s1)
                                         (t (1+ s1)))
                                   (- j p)))))))))))))))

(defun %shortest-digits (a)
  "For a finite double A > 0: the shortest decimal digits that denote it,
as a string (which may have zeros after them), their number K, and N such
that A is 0.digits * 10^N."
  (declare (double-float a))
  (multiple-value-bind (d m)
      (if (and (>= a 1d-7) (< a 1d21)) (%shortest-fast a) nil)
    (if d
        (multiple-value-bind (hi lo) (floor d 100000000)
          (declare (fixnum hi lo))
          (let ((s (make-string 15)) (k 15))
            (declare (fixnum k))
            (%put-digits s 0 hi 7)
            (%put-digits s 7 lo 8)
            (loop while (char= (schar s (1- k)) #\0) do (decf k))
            (values s k (- 15 (the fixnum m)))))
        (multiple-value-bind (s exp10) (%shortest-general a)
          (let ((digits (%decimal-digits s)))
            (values digits (length digits) (+ (length digits) exp10)))))))

;;; ---- formatting

(defun %exponent-suffix (string start e)
  "Write e+E or e-E into STRING at START; the index after it."
  (declare (simple-string string) (fixnum start e))
  (setf (schar string start) #\e
        (schar string (1+ start)) (if (minusp e) #\- #\+))
  (let* ((m (abs e)) (len (%count-digits m)))
    (%put-digits string (+ start 2) m len)
    (+ start 2 len)))

(defun %format-exponential (negative digits k e)
  "d.ddde+E from the first K characters of DIGITS."
  (declare (simple-string digits) (fixnum k e))
  (let* ((sign (if negative 1 0))
         (s (make-string (+ sign k (if (> k 1) 1 0) 2 (%count-digits (abs e)))))
         (i sign))
    (declare (fixnum sign i))
    (when negative (setf (schar s 0) #\-))
    (setf (schar s i) (schar digits 0))
    (incf i)
    (when (> k 1)
      (setf (schar s i) #\.)
      (replace s digits :start1 (1+ i) :start2 1 :end2 k)
      (incf i k))
    (%exponent-suffix s i e)
    s))

(defun %format-positional (negative digits k n)
  "The first K characters of DIGITS as 0.digits * 10^N, without an exponent."
  (declare (simple-string digits) (fixnum k n))
  (let ((sign (if negative 1 0)))
    (declare (fixnum sign))
    (cond ((>= n k)
           ;; an integer: the digits, then zeros
           (let ((s (make-string (+ sign n) :initial-element #\0)))
             (when negative (setf (schar s 0) #\-))
             (replace s digits :start1 sign :end2 k)))
          ((> n 0)
           (let ((s (make-string (+ sign k 1))))
             (when negative (setf (schar s 0) #\-))
             (replace s digits :start1 sign :end2 n)
             (setf (schar s (+ sign n)) #\.)
             (replace s digits :start1 (+ sign n 1) :start2 n :end2 k)))
          (t
           (let ((s (make-string (+ sign 2 (- n) k) :initial-element #\0)))
             (when negative (setf (schar s 0) #\-))
             (setf (schar s (1+ sign)) #\.)
             (replace s digits :start1 (+ sign 2 (- n)) :end2 k))))))

(defun number-to-js-string (x)
  "Number::toString(x) of ECMAScript in radix 10: the shortest digits that
read back as X, in the notation JavaScript prints."
  (cond ((integerp x) (%integer-to-decimal-string x))
        ((nan-p x) "NaN")
        ((infinite-p x) (if (plusp x) "Infinity" "-Infinity"))
        ((zerop x) "0")
        (t
         (let* ((negative (minusp x))
                (a (if negative (- x) x)))
           (declare (double-float a))
           (or (and (< a 9007199254740992d0)
                    ;; an integer below 2^53: all of its digits
                    (multiple-value-bind (i fraction)
                        (truncate (the (double-float 0d0 9007199254740992d0) a))
                      (and (zerop fraction)
                           (%integer-to-decimal-string (if negative (- i) i)))))
               (multiple-value-bind (digits k n) (%shortest-digits a)
                 (declare (fixnum k n))
                 (if (and (< -6 n) (<= n 21))
                     (%format-positional negative digits k n)
                     (%format-exponential negative digits k (1- n)))))))))

;;; ---- toString(radix)

(defun number-to-radix-string (x radix)
  "Number.prototype.toString(RADIX), RADIX from 2 to 36.  The integer part
is exact; the fraction has the digits V8 writes: as many as tell the double
from its neighbours."
  (declare (fixnum radix))
  (cond ((= radix 10) (number-to-js-string x))
        ((integerp x) (%big-integer-string x radix))
        ((nan-p x) "NaN")
        ((infinite-p x) (if (plusp x) "Infinity" "-Infinity"))
        ((zerop x) "0")
        (t
         (let* ((negative (minusp x))
                (a (if negative (- x) x)))
           (declare (double-float a))
           (multiple-value-bind (integer fraction) (truncate a)
             (declare (double-float fraction))
             (if (zerop fraction)
                 (%big-integer-string (if negative (- integer) integer) radix)
                 (let* ((e (nth-value 1 (integer-decode-float a)))
                        ;; half the distance to the next double
                        (delta (scale-float 1d0 (max (1- e) -1074)))
                        (r (float radix 1d0))
                        (digits (make-array 64 :element-type 'character
                                               :adjustable t :fill-pointer 0)))
                   (declare (double-float delta r))
                   ;; A < 2^53 here, and the doubles below stay in [0, 2^1024)
                   (when (>= fraction delta)
                     (loop
                       (setf fraction (* fraction r)
                             delta (* delta r))
                       (let ((digit (truncate (the (double-float 0d0 36d0) fraction))))
                         (declare (fixnum digit))
                         (vector-push-extend (code-char digit) digits)
                         (setf fraction (- fraction digit))
                         (when (and (or (> fraction 0.5d0)
                                        (and (= fraction 0.5d0) (oddp digit)))
                                    (> (+ fraction delta) 1d0))
                           ;; round up, with the carry
                           (loop
                             (when (zerop (fill-pointer digits))
                               (incf integer)
                               (return))
                             (let ((last (char-code (vector-pop digits))))
                               (when (< (1+ last) radix)
                                 (vector-push-extend (code-char (1+ last)) digits)
                                 (return))))
                           (return)))
                       (unless (>= fraction delta) (return))))
                   (let* ((head (%big-integer-string integer radix))
                          (nd (fill-pointer digits))
                          (sign (if negative 1 0))
                          (s (make-string (+ sign (length head) (if (> nd 0) (1+ nd) 0))))
                          (i sign))
                     (declare (fixnum nd sign i))
                     (when negative (setf (schar s 0) #\-))
                     (replace s head :start1 i)
                     (incf i (length head))
                     (when (> nd 0)
                       (setf (schar s i) #\.)
                       (incf i)
                       (dotimes (j nd)
                         (let ((d (char-code (aref digits j))))
                           (setf (schar s (+ i j))
                                 (code-char (if (< d 10) (+ 48 d) (+ 87 d)))))))
                     s))))))))

;;; ---- toFixed, toExponential, toPrecision

(defun %decompose (x)
  "For a finite number X: whether it is negative, and integers F >= 0 and E
with |X| = F * 2^E."
  (if (integerp x)
      (values (minusp x) (abs x) 0)
      (multiple-value-bind (f e s) (integer-decode-float x)
        (values (and (minusp s) (not (zerop f))) f e))))

(defun %scaled-round (f e p)
  "floor(F * 2^E * 10^P + 1/2): the nearest integer, the larger of two."
  (declare (fixnum e p))
  (let ((num (if (> p 0) (* f (%pow10 p)) f)))
    (when (> e 0) (setf num (ash num e)))
    (cond ((< p 0)
           (let ((den (%pow10 (- p))))
             (when (< e 0) (setf den (ash den (- e))))
             (values (floor (+ (* 2 num) den) (* 2 den)))))
          ((< e 0)
           (ash (+ num (ash 1 (- (1+ e)))) e))
          (t num))))

(defun %scaled-floor (f e p)
  "floor(F * 2^E * 10^P)."
  (declare (fixnum e p))
  (let ((num (if (> p 0) (* f (%pow10 p)) f)))
    (when (> e 0) (setf num (ash num e)))
    (cond ((< p 0)
           (let ((den (%pow10 (- p))))
             (when (< e 0) (setf den (ash den (- e))))
             (values (floor num den))))
          ((< e 0) (ash num e))
          (t num))))

(defun %round-to-digits (f e count)
  "For F * 2^E > 0: the integer N of COUNT digits and K such that
N * 10^(K - COUNT + 1) is nearest to it (the larger N of two)."
  (declare (fixnum e count))
  (let ((k (floor (* (+ e (integer-length f) -1) 78913) 262144)))
    (declare (fixnum k))
    ;; K = floor(log10(F * 2^E)), exactly
    (loop
      (let ((lead (%scaled-floor f e (- k))))
        (cond ((>= lead 10) (incf k))
              ((< lead 1) (decf k))
              (t (return)))))
    (let ((n (%scaled-round f e (- count 1 k))))
      (if (>= n (%pow10 count))
          (values (%pow10 (1- count)) (1+ k))
          (values n k)))))

(defun number-to-fixed (x digits)
  "Number.prototype.toFixed: X with DIGITS (0 to 100) digits after the point."
  (declare (fixnum digits))
  (cond ((nan-p x) "NaN")
        ((or (infinite-p x) (>= (abs x) 1d21)) (number-to-js-string x))
        (t
         (multiple-value-bind (negative f e) (%decompose x)
           (let* ((n (%scaled-round f e digits))
                  (m (%decimal-digits n))
                  (k (length m))
                  (sign (if negative 1 0)))
             (declare (fixnum k sign))
             (cond ((= digits 0)
                    (if negative (concatenate 'simple-string "-" m) m))
                   ((> k digits)
                    (let ((s (make-string (+ sign k 1)))
                          (int (- k digits)))
                      (when negative (setf (schar s 0) #\-))
                      (replace s m :start1 sign :end2 int)
                      (setf (schar s (+ sign int)) #\.)
                      (replace s m :start1 (+ sign int 1) :start2 int)))
                   (t
                    (let ((s (make-string (+ sign 2 digits) :initial-element #\0)))
                      (when negative (setf (schar s 0) #\-))
                      (setf (schar s (1+ sign)) #\.)
                      (replace s m :start1 (+ sign 2 (- digits k)))))))))))

(defun number-to-exponential (x digits)
  "Number.prototype.toExponential: DIGITS (0 to 100) digits after the
point, or as many as needed when DIGITS is NIL."
  (cond ((nan-p x) "NaN")
        ((infinite-p x) (if (plusp x) "Infinity" "-Infinity"))
        ((zerop x)
         (%format-exponential nil (make-string (1+ (or digits 0)) :initial-element #\0)
                              (1+ (or digits 0)) 0))
        ((null digits)
         (let ((negative (minusp x))
               (a (float (abs x) 1d0)))
           (multiple-value-bind (m k n) (%shortest-digits a)
             (%format-exponential negative m k (1- n)))))
        (t
         (multiple-value-bind (negative f e) (%decompose x)
           (multiple-value-bind (n k) (%round-to-digits f e (1+ digits))
             (%format-exponential negative (%decimal-digits n) (1+ digits) k))))))

(defun number-to-precision (x precision)
  "Number.prototype.toPrecision with PRECISION (1 to 100) significant digits."
  (declare (fixnum precision))
  (cond ((nan-p x) "NaN")
        ((infinite-p x) (if (plusp x) "Infinity" "-Infinity"))
        ((zerop x)
         (%format-positional nil (make-string precision :initial-element #\0)
                             precision 1))
        (t
         (multiple-value-bind (negative f e) (%decompose x)
           (multiple-value-bind (n k) (%round-to-digits f e precision)
             (declare (fixnum k))
             (let ((m (%decimal-digits n)))
               (if (or (< k -6) (>= k precision))
                   (%format-exponential negative m precision k)
                   (%format-positional negative m precision (1+ k)))))))))
