;;;; The lexer of the JavaScript engine.
;;;;
;;;; The source is a string of UTF-16 code units.  The lexer keeps the current
;;;; token in special variables (no token objects); the parser asks for the
;;;; next one with LX-NEXT.  The lexer never decides between a division and
;;;; a regular expression, nor where a template continues: the parser asks
;;;; for those (LX-RESCAN-REGEX, LX-SCAN-TEMPLATE).  Strictness is not known
;;;; here either: a token only says whether it holds a legacy octal form
;;;; (*LX-TOCTAL*), and the parser complains.
;;;;
;;;; Names are interned in a table of the parse, so that equal identifier
;;;; and property names are EQ; the reserved words and the contextual
;;;; keywords are EQ to the global strings of *LX-WORDS*.

(defpackage :clairn/js/lexer
  (:use :cl :clairn/util)
  (:import-from :clairn/js/unicode-id #:id-continue-code-p #:id-start-code-p
                #:js-line-terminator-code-p #:js-whitespace-code-p)
  (:export #:*js-s-anonymous* #:*js-s-arguments* #:*js-s-async* #:*js-s-constructor*
           #:*js-s-default* #:*js-s-eval* #:*js-s-in* #:*js-s-proto* #:*js-s-prototype* #:*lx-end*
           #:*lx-last-end* #:*lx-line* #:*lx-pos* #:*lx-regex-flags* #:*lx-src* #:*lx-tend*
           #:*lx-tesc* #:*lx-tk* #:*lx-tline* #:*lx-tnl* #:*lx-toctal* #:*lx-tpl-cooked*
           #:*lx-tpl-error-pos* #:*lx-tpl-raw* #:*lx-tprec* #:*lx-tstart* #:*lx-tt* #:*lx-tv*
           #:js-reserved-word-p #:js-syntax-error #:js-syntax-error-line #:js-syntax-error-message
           #:lx-colon-follows-p #:lx-error #:lx-integer-string #:lx-intern #:lx-js-string
           #:lx-line-column #:lx-next #:lx-number-string #:lx-peek #:lx-rescan-regex
           #:lx-scan-template #:lx-skip-hashbang #:lx-with-source #:lx-word))
(in-package :clairn/js/lexer)

(deftype lx-string () '(simple-array character (*)))

(defun lx-js-string (string)
  (if (typep string 'lx-string) string (coerce string 'lx-string)))

;;; ---- errors

(define-condition js-syntax-error (error)
  ((message :initarg :message :reader js-syntax-error-message)
   (line :initarg :line :reader js-syntax-error-line)
   (column :initarg :column :reader js-syntax-error-column)
   (pos :initarg :pos :reader js-syntax-error-pos))
  (:report (lambda (condition stream)
             (write-string "SyntaxError: " stream)
             (write-string (js-syntax-error-message condition) stream)
             (write-string " (line " stream)
             (princ (js-syntax-error-line condition) stream)
             (write-string ", column " stream)
             (princ (js-syntax-error-column condition) stream)
             (write-string ")" stream))))

;;; ---- the state of the lexer

(declaim (type lx-string *lx-src*))
(defvar *lx-src* (lx-js-string "") "The source.")
(declaim (type fixnum *lx-pos* *lx-end* *lx-line*))
(defvar *lx-pos* 0 "Offset of the next character to read.")
(defvar *lx-end* 0 "Offset where the source ends.")
(defvar *lx-line* 1 "Line (1-based) of *LX-POS*.")
(defvar *lx-module* nil "True in a module: no HTML-like comments.")

;;; the current token
(defvar *lx-tt* :eof
  "Type of the current token: :EOF, :NAME (an identifier that is not a
reserved word), the keyword of a reserved word (:IF ...), :NUM, :BIGINT,
:STR, :REGEX, :PRIVATE-NAME, :BACKTICK or a punctuator.")
(defvar *lx-tv* nil
  "Value of the token: the name, the number, the string, the operator.")
(defvar *lx-tk* nil
  "For an identifier name written without escapes that is a reserved word
or a contextual keyword: its keyword (:IF, :LET, :ASYNC ...).")
(defvar *lx-tesc* nil
  "For an identifier name written with a unicode escape: the keyword
*LX-TK* would have, or T.")
(declaim (type fixnum *lx-tstart* *lx-tend* *lx-tline* *lx-tprec* *lx-last-end*))
(defvar *lx-tstart* 0)
(defvar *lx-tend* 0)
(defvar *lx-tline* 1)
(defvar *lx-tnl* nil "True when a line terminator precedes the token.")
(defvar *lx-tprec* 0 "Precedence of a binary operator punctuator, or 0.")
(defvar *lx-toctal* nil
  "True for a legacy octal (or 08-like) number and for a string with a
legacy octal escape or \\8 \\9: errors in strict code.")
(defvar *lx-last-end* 0 "Offset of the end of the token before.")
(defvar *lx-regex-flags* nil)
(defvar *lx-tpl-cooked* nil)
(defvar *lx-tpl-raw* nil)
(defvar *lx-tpl-error-pos* nil)

(defun lx-line-column (pos)
  "Line and column (1-based) of the offset POS of the source."
  (let ((src *lx-src*) (line 1) (line-start 0) (i 0)
        (pos (min pos (length *lx-src*))))
    (loop
      (when (>= i pos) (return))
      (let ((c (char-code (schar src i))))
        (incf i)
        (cond ((= c 13)
               (when (and (< i pos) (= (char-code (schar src i)) 10)) (incf i))
               (incf line) (setf line-start i))
              ((or (= c 10) (= c #x2028) (= c #x2029))
               (incf line) (setf line-start i)))))
    (values line (1+ (- pos line-start)))))

(defun lx-error (pos &rest parts)
  "Signal a JS-SYNTAX-ERROR at POS; PARTS are strings, concatenated."
  (multiple-value-bind (line column) (lx-line-column pos)
    (error 'js-syntax-error
           :message (lx-js-string (apply #'concatenate 'string parts))
           :line line :column column :pos pos)))

;;; ---- the table of names

(declaim (type simple-vector *lx-tab-keys* *lx-tab-types* *lx-tab-kinds*))
(defvar *lx-tab-keys* (make-array 1 :initial-element nil))
(defvar *lx-tab-types* (make-array 1 :initial-element nil))
(defvar *lx-tab-kinds* (make-array 1 :initial-element nil))
(declaim (type fixnum *lx-tab-count*))
(defvar *lx-tab-count* 0)

(defmacro lx-hash-step (hash code)
  `(logand (+ (* ,hash 31) ,code) #x3FFFFF))

;;; (the hashes of the short names of minified code are close together:
;;; mixed by a multiplication, they do not make long runs in the table)
(defmacro lx-slot (hash mask)
  `(logand (ash (* (the (unsigned-byte 22) ,hash) #x9E3779B1) -15) ,mask))

(defun lx-grow-table ()
  (let* ((old-keys *lx-tab-keys*) (old-types *lx-tab-types*) (old-kinds *lx-tab-kinds*)
         (size (* 2 (length old-keys)))
         (mask (1- size))
         (keys (make-array size :initial-element nil))
         (types (make-array size :initial-element :name))
         (kinds (make-array size :initial-element nil)))
    (declare (type fixnum size mask))
    (dotimes (j (length old-keys))
      (let ((key (svref old-keys j)))
        (when key
          (let ((h 0))
            (declare (type fixnum h))
            (dotimes (k (length (the lx-string key)))
              (setf h (lx-hash-step h (char-code (schar (the lx-string key) k)))))
            (let ((i (lx-slot h mask)))
              (declare (type fixnum i))
              (loop (when (null (svref keys i)) (return))
                    (setf i (logand (1+ i) mask)))
              (setf (svref keys i) key
                    (svref types i) (svref old-types j)
                    (svref kinds i) (svref old-kinds j)))))))
    (setf *lx-tab-keys* keys *lx-tab-types* types *lx-tab-kinds* kinds)))

(defun lx-intern-range (string start end hash)
  "Index in the table of the name STRING[START, END), whose hash is HASH."
  (declare (type lx-string string) (type fixnum start end hash)
           (optimize (speed 3) (safety 1)))
  (let* ((keys *lx-tab-keys*)
         (mask (1- (length keys)))
         (n (- end start))
         (i (lx-slot hash mask)))
    (declare (type fixnum mask n i))
    (loop
      (let ((key (svref keys i)))
        (cond ((null key)
               (setf (svref keys i) (subseq string start end))
               (incf *lx-tab-count*)
               (when (> (* 2 *lx-tab-count*) mask)
                 (lx-grow-table)
                 (return (lx-intern-range string start end hash)))
               (return i))
              ((and (= (length (the lx-string key)) n)
                    (let ((k 0) (p start))
                      (declare (type fixnum k p))
                      (loop
                        (when (= k n) (return t))
                        (unless (char= (schar (the lx-string key) k) (schar string p))
                          (return nil))
                        (incf k) (incf p))))
               (return i))
              (t (setf i (logand (1+ i) mask))))))))

(defun lx-intern-index (string)
  (declare (type lx-string string))
  (let ((h 0))
    (declare (type fixnum h))
    (dotimes (k (length string))
      (setf h (lx-hash-step h (char-code (schar string k)))))
    (lx-intern-range string 0 (length string) h)))

(defun lx-intern (string)
  "The string of the table of names that is equal to STRING."
  ;; the index first: interning may replace the table by a bigger one
  (let ((i (lx-intern-index (lx-js-string string))))
    (svref *lx-tab-keys* i)))

;;; The words: (name keyword reserved-p).  A reserved word is a token type of its
;;; own (:IF ...); a contextual keyword is a :NAME whose *LX-TK* says which.
(defparameter *lx-word-specs*
  '(("break" :break t) ("case" :case t) ("catch" :catch t) ("class" :class t)
    ("const" :const t) ("continue" :continue t) ("debugger" :debugger t)
    ("default" :default t) ("delete" :delete t) ("do" :do t) ("else" :else t)
    ("enum" :enum t) ("export" :export t) ("extends" :extends t) ("false" :false t)
    ("finally" :finally t) ("for" :for t) ("function" :function t) ("if" :if t)
    ("import" :import t) ("in" :in t) ("instanceof" :instanceof t) ("new" :new t)
    ("null" :null t) ("return" :return t) ("super" :super t) ("switch" :switch t)
    ("this" :this t) ("throw" :throw t) ("true" :true t) ("try" :try t) ("typeof" :typeof t)
    ("var" :var t) ("void" :void t) ("while" :while t) ("with" :with t) ("let" :let nil)
    ("static" :static nil) ("yield" :yield nil) ("await" :await nil) ("async" :async nil)
    ("of" :of nil) ("get" :get nil) ("set" :set nil) ("from" :from nil) ("as" :as nil)
    ("target" :target nil) ("meta" :meta nil) ("implements" :implements nil)
    ("interface" :interface nil) ("package" :package nil) ("private" :private nil)
    ("protected" :protected nil) ("public" :public nil) ("eval" :eval nil)
    ("arguments" :arguments nil) ("constructor" :constructor nil)
    ("prototype" :prototype nil) ("anonymous" :anonymous nil) ("__proto__" :proto nil)))

(defun lx-make-word-table ()
  (let ((*lx-tab-keys* (make-array 512 :initial-element nil))
        (*lx-tab-types* (make-array 512 :initial-element :name))
        (*lx-tab-kinds* (make-array 512 :initial-element nil))
        (*lx-tab-count* 0))
    (dolist (spec *lx-word-specs*)
      (let ((i (lx-intern-index (lx-js-string (first spec)))))
        (setf (svref *lx-tab-kinds* i) (second spec))
        (when (third spec) (setf (svref *lx-tab-types* i) (second spec)))))
    (list *lx-tab-keys* *lx-tab-types* *lx-tab-kinds* *lx-tab-count*)))

(defvar *lx-words* (lx-make-word-table)
  "The table of names every parse starts from: keys, types, kinds, count.")

(defun lx-word (name)
  "The global string of the word NAME (a reserved word or a contextual keyword)."
  (let ((*lx-tab-keys* (first *lx-words*)))
    (let ((key (svref *lx-tab-keys* (lx-intern-index (lx-js-string name)))))
      key)))

(defvar *js-s-eval* (lx-word "eval"))
(defvar *js-s-arguments* (lx-word "arguments"))
(defvar *js-s-constructor* (lx-word "constructor"))
(defvar *js-s-prototype* (lx-word "prototype"))
(defvar *js-s-proto* (lx-word "__proto__"))
(defvar *js-s-async* (lx-word "async"))
(defvar *js-s-default* (lx-word "default"))
(defvar *js-s-anonymous* (lx-word "anonymous"))
(defvar *js-s-in* (lx-word "in"))
(defvar *js-s-let* (lx-word "let"))

(defun lx-word-kind (string)
  "The keyword of STRING if it is a word of *LX-WORDS*, and whether it is reserved."
  (let ((keys (first *lx-words*)) (string (lx-js-string string)))
    (declare (type simple-vector keys))
    (let ((h 0) (mask (1- (length keys))))
      (declare (type fixnum h mask))
      (dotimes (k (length string))
        (setf h (lx-hash-step h (char-code (schar string k)))))
      (let ((i (lx-slot h mask)))
        (declare (type fixnum i))
        (loop
          (let ((key (svref keys i)))
            (cond ((null key) (return (values nil nil)))
                  ((string= key string)
                   (return (values (svref (third *lx-words*) i)
                                   (not (eq (svref (second *lx-words*) i) :name)))))
                  (t (setf i (logand (1+ i) mask))))))))))

(defun js-reserved-word-p (string &optional strict)
  "True when STRING is a reserved word (in strict code if STRICT)."
  (multiple-value-bind (kind reserved) (lx-word-kind string)
    (or reserved
        (and strict
             (member kind '(:let :static :yield :implements :interface :package
                            :private :protected :public))
             t))))

(defun lx-code-point-at (string pos end)
  "The code point at POS of STRING (a surrogate pair is one) and its length."
  (declare (type lx-string string) (type fixnum pos end))
  (let ((c (char-code (schar string pos))))
    (if (and (<= #xD800 c #xDBFF) (< (1+ pos) end))
        (let ((d (char-code (schar string (1+ pos)))))
          (if (<= #xDC00 d #xDFFF)
              (values (+ #x10000 (ash (- c #xD800) 10) (- d #xDC00)) 2)
              (values c 1)))
        (values c 1))))

(defun js-identifier-name-p (string)
  "True when STRING (UTF-16) is an IdentifierName."
  (let* ((string (lx-js-string string)) (n (length string)) (pos 0))
    (and (> n 0)
         (loop
           (when (>= pos n) (return t))
           (multiple-value-bind (code len) (lx-code-point-at string pos n)
             (unless (if (= pos 0) (id-start-code-p code) (id-continue-code-p code))
               (return nil))
             (incf pos len))))))

;;; ---- a buffer for the strings that cannot be taken from the source as they are

(declaim (type lx-string *lx-buf*))
(defvar *lx-buf* (make-string 256))
(declaim (type fixnum *lx-buf-len*))
(defvar *lx-buf-len* 0)

(defun lx-buf-push (code)
  (declare (type fixnum code))
  (let ((n *lx-buf-len*))
    (when (>= n (length *lx-buf*))
      (let ((new (make-string (* 2 (length *lx-buf*)))))
        (replace new *lx-buf*)
        (setf *lx-buf* new)))
    (setf (schar *lx-buf* n) (code-char code))
    (setf *lx-buf-len* (1+ n))))

(defun lx-buf-push-code-point (code)
  (declare (type fixnum code))
  (cond ((< code #x10000) (lx-buf-push code))
        (t (let ((c (- code #x10000)))
             (lx-buf-push (+ #xD800 (ash c -10)))
             (lx-buf-push (+ #xDC00 (logand c #x3FF)))))))

(defun lx-buf-push-range (string start end)
  (declare (type lx-string string) (type fixnum start end))
  (loop for i of-type fixnum from start below end
        do (lx-buf-push (char-code (schar string i)))))

(defun lx-buf-string ()
  (subseq *lx-buf* 0 *lx-buf-len*))

;;; ---- numbers

(defvar *js-infinity* nil)
(defvar *lx-huge-exponent* 1100
  "A power of two beyond the doubles (a variable, so that no compiler folds
the conversion that overflows).")

(defun js-infinity ()
  "The double-float positive infinity.  ANSI Common Lisp has no way to
write it: SBCL traps the overflow of an arithmetic operation and names the
value SB-EXT:DOUBLE-FLOAT-POSITIVE-INFINITY; clysm signals for arithmetic
too, but its FLOAT of an integer beyond the doubles is the infinity."
  (or *js-infinity*
      (setf *js-infinity*
            (or (let ((package (find-package "SB-EXT")))
                  (and package
                       (multiple-value-bind (symbol status)
                           (find-symbol "DOUBLE-FLOAT-POSITIVE-INFINITY" package)
                         (and status (boundp symbol) (symbol-value symbol)))))
                (handler-case (float (ash 1 *lx-huge-exponent*) 1d0) (error () nil))
                (error "cannot make a floating-point infinity")))))

(defun lx-ratio-to-double (n d)
  "The double nearest to N/D (ties to even), for positive integers N and D."
  (let ((shift (+ 55 (- (integer-length d) (integer-length n))))
        (q 0) (r 0))
    ;; q = floor(N/D * 2^shift) has 54 to 56 bits
    (if (>= shift 0)
        (multiple-value-setq (q r) (floor (ash n shift) d))
        (multiple-value-setq (q r) (floor n (ash d (- shift)))))
    (let* ((extra (- (integer-length q) 53))
           (e (- extra shift)))
      ;; the value is (q + r/d') * 2^-shift; keep 53 bits, fewer for a denormal
      (when (< e -1074)
        (setf extra (+ extra (- -1074 e)) e -1074))
      (let* ((m (ash q (- extra)))
             (low (- q (ash m extra)))
             (half (ash 1 (1- extra))))
        (when (or (> low half)
                  (and (= low half) (or (/= r 0) (oddp m))))
          (incf m))
        (cond ((zerop m) 0d0)
              ((> (+ (integer-length m) e) 1024) (js-infinity))
              (t (scale-float (float m 1d0) e)))))))

(defun lx-integer-to-number (n)
  "The value of a numeric literal that is the non-negative integer N."
  (cond ((< n 536870912) n)
        ((<= (integer-length n) 53) (float n 1d0))
        (t (lx-ratio-to-double n 1))))

(defvar *lx-powers-of-ten*
  (let ((v (make-array 23)))
    (dotimes (i 23 v) (setf (svref v i) (float (expt 10 i) 1d0)))))

(defun lx-decimal-to-number (m e)
  "The value of a numeric literal that is M * 10^E (M >= 0)."
  (cond ((zerop m) 0)
        ((>= e 0)
         (cond ((> (+ e (integer-length m)) 1100) (js-infinity))
               (t (lx-integer-to-number (* m (expt 10 e))))))
        ((< (+ e (integer-length m)) -400) 0d0)
        (t
         (let ((k (- e)))
           (cond ((and (<= k 22) (<= (integer-length m) 53))
                  ;; both exact doubles: the division rounds correctly
                  (multiple-value-bind (q r) (floor m (expt 10 k))
                    (if (and (zerop r) (< q 536870912))
                        q
                        (/ (float m 1d0) (the double-float (svref *lx-powers-of-ten* k))))))
                 (t
                  (let ((d (expt 10 k)))
                    (multiple-value-bind (q r) (floor m d)
                      (if (and (zerop r) (< q 536870912))
                          q
                          (lx-ratio-to-double m d))))))))))

(defun lx-integer-string (n)
  "The decimal digits of the non-negative integer N."
  (if (zerop n)
      (lx-js-string "0")
      (let ((digits '()))
        (loop (when (zerop n) (return))
              (multiple-value-bind (q r) (floor n 10)
                (push (code-char (+ 48 r)) digits)
                (setf n q)))
        (coerce digits 'lx-string))))

(defun lx-double-digits (v)
  "The shortest decimal digits that read back as the positive finite
double V, and the exponent K: V = 0.DIGITS * 10^K."
  (multiple-value-bind (f e) (integer-decode-float v)
    ;; normalize a denormal as SBCL and clysm give it: f * 2^e exactly
    (let* ((min-e -1074)
           (boundary (and (= f (ash 1 52)) (> e min-e)))
           (even (evenp f))
           r s m+ m-)
      (cond ((>= e 0)
             (if (not boundary)
                 (setf r (* f (ash 1 e) 2) s 2 m+ (ash 1 e) m- (ash 1 e))
                 (setf r (* f (ash 1 (1+ e)) 2) s 4 m+ (ash 1 (1+ e)) m- (ash 1 e))))
            (t
             (if (not boundary)
                 (setf r (* f 2) s (ash 1 (- 1 e)) m+ 1 m- 1)
                 (setf r (* f 4) s (ash 1 (- 2 e)) m+ 2 m- 1))))
      ;; estimate k = ceiling(log10 v), then fix it
      (let ((k (ceiling (* (+ e (integer-length f) -1) 30103) 100000)))
        (if (>= k 0)
            (setf s (* s (expt 10 k)))
            (let ((scale (expt 10 (- k))))
              (setf r (* r scale) m+ (* m+ scale) m- (* m- scale))))
        (flet ((high-p () (if even (>= (+ r m+) s) (> (+ r m+) s))))
          (loop (unless (high-p) (return))
                (setf s (* s 10)) (incf k))
          (loop
            (let ((r10 (* r 10)) (m+10 (* m+ 10)))
              (when (if even (>= (+ r10 m+10) s) (> (+ r10 m+10) s)) (return))
              (setf r r10 m+ m+10 m- (* m- 10)) (decf k))))
        (let ((digits '()))
          (loop
            (multiple-value-bind (d rest) (floor (* r 10) s)
              (setf r rest m+ (* m+ 10) m- (* m- 10))
              (let ((low (if even (<= r m-) (< r m-)))
                    (high (if even (>= (+ r m+) s) (> (+ r m+) s))))
                (cond ((and (not low) (not high)) (push d digits))
                      (t
                       (push (cond ((and low (not high)) d)
                                   ((and high (not low)) (1+ d))
                                   ((< (* r 2) s) d)
                                   (t (1+ d)))
                             digits)
                       (return))))))
          (values (coerce (mapcar (lambda (d) (code-char (+ 48 d))) (nreverse digits))
                          'lx-string)
                  k))))))

(defun lx-number-string (value)
  "Number::toString of the value of a numeric literal (never negative)."
  (cond ((integerp value) (lx-integer-string value))
        ((= value 0d0) (lx-js-string "0"))
        ((= value (js-infinity)) (lx-js-string "Infinity"))
        (t
         (multiple-value-bind (digits n) (lx-double-digits value)
           (let ((k (length digits)))
             (lx-js-string
              (cond ((and (<= k n) (<= n 21))
                     (concatenate 'string digits (make-string (- n k) :initial-element #\0)))
                    ((and (< 0 n) (<= n 21))
                     (concatenate 'string (subseq digits 0 n) "." (subseq digits n)))
                    ((and (< -6 n) (<= n 0))
                     (concatenate 'string "0." (make-string (- n) :initial-element #\0) digits))
                    (t
                     (let ((e (1- n)))
                       (concatenate 'string
                                    (subseq digits 0 1)
                                    (if (> k 1) "." "")
                                    (subseq digits 1)
                                    "e" (if (< e 0) "-" "+")
                                    (lx-integer-string (abs e))))))))))))

(defmacro lx-char-code (src pos)
  `(char-code (schar ,src ,pos)))

(defun lx-digit-value (code radix)
  "The value of the digit CODE in RADIX, or NIL."
  (declare (type fixnum code radix))
  (let ((v (cond ((<= 48 code 57) (- code 48))
                 ((<= 97 code 102) (- code 87))
                 ((<= 65 code 70) (- code 55))
                 (t 99))))
    (and (< v radix) v)))

(defun lx-scan-digits (pos radix)
  "Skip the digits of RADIX (with numeric separators) from POS; at least one."
  (declare (type fixnum pos radix))
  (let ((src *lx-src*) (end *lx-end*) (start pos) (last-digit nil))
    (declare (type lx-string src) (type fixnum end))
    (loop
      (when (>= pos end) (return))
      (let ((c (lx-char-code src pos)))
        (cond ((lx-digit-value c radix) (setf last-digit t) (incf pos))
              ((= c 95)
               (unless (and last-digit
                            (< (1+ pos) end)
                            (lx-digit-value (lx-char-code src (1+ pos)) radix))
                 (lx-error pos "Numeric separators are not allowed here"))
               (setf last-digit nil) (incf pos))
              (t (return)))))
    (when (= pos start)
      (lx-error pos "Invalid or unexpected token"))
    pos))

(defun lx-digits-value (start end radix)
  "The integer the digits of [START, END) are, the separators skipped."
  (declare (type fixnum start end radix))
  (let ((src *lx-src*) (n 0))
    (declare (type lx-string src))
    (loop for i of-type fixnum from start below end
          do (let ((v (lx-digit-value (lx-char-code src i) radix)))
               (when v (setf n (+ (* n radix) v)))))
    n))

(defun lx-finish-number (start pos type value)
  (declare (type fixnum start pos) (ignorable start))
  (let ((src *lx-src*) (end *lx-end*))
    (declare (type lx-string src) (type fixnum end))
    ;; no IdentifierStart nor digit right after a numeric literal
    (when (< pos end)
      (let ((c (lx-code-point-at src pos end)))
        (when (or (= c 92) (<= 48 c 57) (id-start-code-p c))
          (lx-error pos "Identifier starts immediately after numeric literal"))))
    (setf *lx-tt* type *lx-tv* value *lx-tend* pos *lx-pos* pos)
    nil))

(defun lx-scan-number (start)
  "Scan the numeric literal at START (a digit, or a dot before a digit)."
  (declare (type fixnum start))
  (let* ((src *lx-src*) (end *lx-end*)
         (c (lx-char-code src start))
         (d (if (< (1+ start) end) (lx-char-code src (1+ start)) 0)))
    (declare (type lx-string src) (type fixnum end c d))
    (cond
      ;; 0x 0o 0b
      ((and (= c 48) (or (= d 120) (= d 88) (= d 111) (= d 79) (= d 98) (= d 66)))
       (let* ((radix (cond ((or (= d 120) (= d 88)) 16) ((or (= d 111) (= d 79)) 8) (t 2)))
              (pos (lx-scan-digits (+ start 2) radix))
              (n (lx-digits-value (+ start 2) pos radix)))
         (if (and (< pos end) (= (lx-char-code src pos) 110))
             (lx-finish-number start (1+ pos) :bigint n)
             (lx-finish-number start pos :num (lx-integer-to-number n)))))
      ;; 017 (legacy octal), 089 (decimal with a leading zero)
      ((and (= c 48) (or (<= 48 d 57) (= d 95)))
       (when (= d 95)
         (lx-error (1+ start) "Numeric separator can not be used after leading 0"))
       (let ((pos (1+ start)) (octal t))
         (declare (type fixnum pos))
         (loop
           (when (>= pos end) (return))
           (let ((x (lx-char-code src pos)))
             (cond ((<= 48 x 55) (incf pos))
                   ((<= 56 x 57) (setf octal nil) (incf pos))
                   ((= x 95) (lx-error pos "Numeric separators are not allowed here"))
                   (t (return)))))
         (setf *lx-toctal* t)
         (if octal
             (lx-finish-number start pos :num
                               (lx-integer-to-number (lx-digits-value start pos 8)))
             (lx-scan-decimal-rest start pos t))))
      (t
       (lx-scan-decimal-rest start
                             (if (= c 46) start (lx-scan-digits start 10))
                             nil)))))

(defun lx-scan-decimal-rest (start pos legacy)
  "The integer part of a decimal literal is [START, POS): scan the rest."
  (declare (type fixnum start pos))
  (let ((src *lx-src*) (end *lx-end*)
        (int-end pos) (frac-start pos) (frac-end pos) (exponent 0) (float nil))
    (declare (type lx-string src) (type fixnum end int-end frac-start frac-end))
    (flet ((code-at (p) (if (< p end) (lx-char-code src p) 0)))
      ;; BigInt
      (when (and (= (code-at pos) 110) (not legacy))
        (return-from lx-scan-decimal-rest
          (lx-finish-number start (1+ pos) :bigint (lx-digits-value start pos 10))))
      (when (= (code-at pos) 46)
        (setf float t)
        (incf pos)
        (setf frac-start pos)
        (when (= (code-at pos) 95)
          (lx-error pos "Numeric separators are not allowed here"))
        (when (<= 48 (code-at pos) 57)
          (setf pos (lx-scan-digits pos 10)))
        (setf frac-end pos))
      (when (or (= (code-at pos) 101) (= (code-at pos) 69))
        (setf float t)
        (incf pos)
        (let ((negative nil))
          (cond ((= (code-at pos) 43) (incf pos))
                ((= (code-at pos) 45) (setf negative t) (incf pos)))
          (unless (<= 48 (code-at pos) 57)
            (lx-error pos "Invalid or unexpected token"))
          (let ((exp-start pos))
            (setf pos (lx-scan-digits pos 10))
            ;; an exponent beyond every double: clamp it
            (setf exponent (if (> (- pos exp-start) 8)
                               100000000
                               (lx-digits-value exp-start pos 10)))
            (when negative (setf exponent (- exponent))))))
      (cond ((not float)
             (lx-finish-number start pos :num
                               (if (<= (- int-end start) 8)
                                   (let ((n 0))
                                     (declare (type fixnum n))
                                     (loop for i of-type fixnum from start below int-end
                                           do (let ((x (lx-char-code src i)))
                                                (unless (= x 95)
                                                  (setf n (+ (* n 10) (- x 48))))))
                                     n)
                                   (lx-integer-to-number (lx-digits-value start int-end 10)))))
            (t
             ;; mantissa: the digits of both parts; drop the zeros that end the fraction
             (loop (unless (and (> frac-end frac-start)
                                (= (lx-char-code src (1- frac-end)) 48))
                     (return))
                   (decf frac-end))
             (let ((m (lx-digits-value start int-end 10)) (frac-digits 0))
               (loop for i of-type fixnum from frac-start below frac-end
                     do (let ((x (lx-char-code src i)))
                          (unless (= x 95)
                            (setf m (+ (* m 10) (- x 48)))
                            (incf frac-digits))))
               (lx-finish-number start pos :num
                                 (lx-decimal-to-number m (- exponent frac-digits)))))))))

;;; ---- escapes, strings, templates

(defun lx-hex-escape (pos count)
  "The value of the COUNT hex digits at POS, or NIL."
  (declare (type fixnum pos count))
  (let ((src *lx-src*) (end *lx-end*) (n 0))
    (declare (type lx-string src) (type fixnum end n))
    (dotimes (i count n)
      (let ((v (and (< (+ pos i) end)
                    (lx-digit-value (lx-char-code src (+ pos i)) 16))))
        (unless v (return nil))
        (setf n (+ (* n 16) v))))))

(defun lx-unicode-escape (pos)
  "Read what follows \\u at POS: XXXX or {X...}.  Returns the code point and
the offset after it, or NIL."
  (declare (type fixnum pos))
  (let ((src *lx-src*) (end *lx-end*))
    (declare (type lx-string src) (type fixnum end))
    (cond ((and (< pos end) (= (lx-char-code src pos) 123))
           (let ((n 0) (p (1+ pos)) (digits 0))
             (declare (type fixnum n p digits))
             (loop
               (when (>= p end) (return nil))
               (let* ((c (lx-char-code src p)) (v (lx-digit-value c 16)))
                 (cond (v (setf n (+ (* n 16) v)) (incf digits) (incf p)
                          (when (> n #x10FFFF) (return nil)))
                       ((and (= c 125) (> digits 0)) (return (values n (1+ p))))
                       (t (return nil)))))))
          (t (let ((n (lx-hex-escape pos 4)))
               (and n (values n (+ pos 4))))))))

(defun lx-read-escape (pos template)
  "POS is after a backslash in a string or template: push what the escape
means onto the buffer and return the offset after the escape.  An invalid
escape (or a legacy octal one in a template) returns NIL in a template and
signals in a string."
  (declare (type fixnum pos))
  (let ((src *lx-src*) (end *lx-end*))
    (declare (type lx-string src) (type fixnum end))
    (when (>= pos end)
      (lx-error pos "Invalid or unexpected token"))
    (let ((c (lx-char-code src pos)))
      (declare (type fixnum c))
      (flet ((bad (message)
               (if template
                   (return-from lx-read-escape nil)
                   (lx-error (1- pos) message))))
        (cond
          ((= c 110) (lx-buf-push 10) (1+ pos))
          ((= c 116) (lx-buf-push 9) (1+ pos))
          ((= c 114) (lx-buf-push 13) (1+ pos))
          ((= c 98) (lx-buf-push 8) (1+ pos))
          ((= c 102) (lx-buf-push 12) (1+ pos))
          ((= c 118) (lx-buf-push 11) (1+ pos))
          ((= c 120)
           (let ((n (lx-hex-escape (1+ pos) 2)))
             (unless n (bad "Invalid hexadecimal escape sequence"))
             (lx-buf-push n)
             (+ pos 3)))
          ((= c 117)
           (multiple-value-bind (n next) (lx-unicode-escape (1+ pos))
             (unless n (bad "Invalid Unicode escape sequence"))
             (lx-buf-push-code-point n)
             next))
          ((= c 13)
           (incf *lx-line*)
           (if (and (< (1+ pos) end) (= (lx-char-code src (1+ pos)) 10)) (+ pos 2) (1+ pos)))
          ((or (= c 10) (= c #x2028) (= c #x2029))
           (incf *lx-line*)
           (1+ pos))
          ((<= 48 c 55)
           (let ((d (if (< (1+ pos) end) (lx-char-code src (1+ pos)) 0)))
             (cond ((and (= c 48) (not (<= 48 d 57)))
                    (lx-buf-push 0) (1+ pos))
                   (template nil)
                   (t
                    ;; legacy octal: up to three digits, at most \377
                    (setf *lx-toctal* t)
                    (let ((n (- c 48)) (p (1+ pos)))
                      (declare (type fixnum n p))
                      (when (and (< p end) (<= 48 (lx-char-code src p) 55))
                        (setf n (+ (* n 8) (- (lx-char-code src p) 48)))
                        (incf p)
                        (when (and (<= c 51) (< p end) (<= 48 (lx-char-code src p) 55))
                          (setf n (+ (* n 8) (- (lx-char-code src p) 48)))
                          (incf p)))
                      (lx-buf-push n)
                      p)))))
          ((<= 56 c 57)
           (when template (return-from lx-read-escape nil))
           (setf *lx-toctal* t)
           (lx-buf-push c)
           (1+ pos))
          (t (lx-buf-push c) (1+ pos)))))))

(defun lx-scan-string (start quote)
  "Scan the string literal whose opening quote (the code QUOTE) is at START."
  (declare (type fixnum start quote) (optimize (speed 3) (safety 1)))
  (let ((src *lx-src*) (end *lx-end*) (pos (1+ start)))
    (declare (type lx-string src) (type fixnum end pos))
    ;; no escape (the usual case): the value is a piece of the source
    (loop
      (when (>= pos end) (lx-error start "Invalid or unexpected token"))
      (let ((c (lx-char-code src pos)))
        (cond ((= c quote)
               (setf *lx-tt* :str *lx-tv* (subseq src (1+ start) pos)
                     *lx-tend* (1+ pos) *lx-pos* (1+ pos))
               (return-from lx-scan-string nil))
              ((= c 92) (return))
              ((or (= c 10) (= c 13)) (lx-error start "Invalid or unexpected token"))
              (t (incf pos)))))
    (setf *lx-buf-len* 0)
    (lx-buf-push-range src (1+ start) pos)
    (loop
      (when (>= pos end) (lx-error start "Invalid or unexpected token"))
      (let ((c (lx-char-code src pos)))
        (cond ((= c quote)
               (setf *lx-tt* :str *lx-tv* (lx-buf-string)
                     *lx-tend* (1+ pos) *lx-pos* (1+ pos))
               (return nil))
              ((= c 92) (setf pos (lx-read-escape (1+ pos) nil)))
              ((or (= c 10) (= c 13)) (lx-error start "Invalid or unexpected token"))
              (t (lx-buf-push c) (incf pos)))))))

(defun lx-scan-template (raw-wanted)
  "Scan the characters of a template from *LX-POS* (after the backtick or
after the } that ends a substitution) to the next ${ or backtick, and skip
that.  Sets *LX-TPL-COOKED* (NIL for an invalid escape, at
*LX-TPL-ERROR-POS*) and, if RAW-WANTED, *LX-TPL-RAW*.  Returns true when
the template ends there."
  (let* ((src *lx-src*) (end *lx-end*) (start *lx-pos*) (pos start)
         (valid t) (cr nil) (tail nil) (text-end 0))
    (declare (type lx-string src) (type fixnum end start pos text-end))
    (setf *lx-buf-len* 0 *lx-tpl-error-pos* nil)
    (loop
      (when (>= pos end) (lx-error start "Unterminated template literal"))
      (let ((c (lx-char-code src pos)))
        (cond ((= c 96) (setf tail t text-end pos) (incf pos) (return))
              ((and (= c 36) (< (1+ pos) end) (= (lx-char-code src (1+ pos)) 123))
               (setf text-end pos) (incf pos 2) (return))
              ((= c 92)
               (when (and (< (1+ pos) end) (= (lx-char-code src (1+ pos)) 13))
                 (setf cr t))
               (let ((next (lx-read-escape (1+ pos) t)))
                 (cond (next (setf pos next))
                       (t (when valid (setf valid nil *lx-tpl-error-pos* pos))
                          ;; the raw string goes on after the backslash and one character
                          (setf pos (min end (+ pos 2)))))))
              ((= c 13)
               (setf cr t)
               (incf pos)
               (when (and (< pos end) (= (lx-char-code src pos) 10)) (incf pos))
               (incf *lx-line*)
               (lx-buf-push 10))
              ((or (= c 10) (= c #x2028) (= c #x2029))
               (incf *lx-line*) (lx-buf-push c) (incf pos))
              (t (lx-buf-push c) (incf pos)))))
    ;; the end of the template is the end of the token (for *LX-LAST-END*)
    (setf *lx-pos* pos *lx-tend* pos)
    (setf *lx-tpl-cooked* (and valid (lx-buf-string)))
    (when raw-wanted
      (setf *lx-tpl-raw*
            (if (not cr)
                (subseq src start text-end)
                (progn
                  (setf *lx-buf-len* 0)
                  (let ((i start))
                    (declare (type fixnum i))
                    (loop
                      (when (>= i text-end) (return))
                      (let ((c (lx-char-code src i)))
                        (cond ((= c 13)
                               (lx-buf-push 10)
                               (incf i)
                               (when (and (< i text-end) (= (lx-char-code src i) 10)) (incf i)))
                              (t (lx-buf-push c) (incf i))))))
                  (lx-buf-string)))))
    tail))

(defun lx-rescan-regex ()
  "The current token is / or /=, where an expression starts: make it the
:REGEX token (*LX-TV* the pattern, *LX-REGEX-FLAGS* the flags)."
  (let* ((src *lx-src*) (end *lx-end*) (start *lx-tstart*) (pos (1+ start))
         (in-class nil))
    (declare (type lx-string src) (type fixnum end start pos))
    (loop
      (when (>= pos end) (lx-error start "Invalid regular expression: missing /"))
      (let ((c (lx-char-code src pos)))
        (cond ((js-line-terminator-code-p c)
               (lx-error start "Invalid regular expression: missing /"))
              ((= c 92)
               (incf pos)
               (when (or (>= pos end) (js-line-terminator-code-p (lx-char-code src pos)))
                 (lx-error start "Invalid regular expression: missing /"))
               (incf pos))
              ((= c 91) (setf in-class t) (incf pos))
              ((= c 93) (setf in-class nil) (incf pos))
              ((and (= c 47) (not in-class)) (return))
              (t (incf pos)))))
    (let ((pattern (subseq src (1+ start) pos)) (flags-start (1+ pos)))
      (incf pos)
      (loop
        (when (>= pos end) (return))
        (multiple-value-bind (c len) (lx-code-point-at src pos end)
          (cond ((= c 92) (lx-error pos "Invalid regular expression flags"))
                ((id-continue-code-p c) (incf pos len))
                (t (return)))))
      (setf *lx-tt* :regex *lx-tv* pattern *lx-tprec* 0
            *lx-regex-flags* (subseq src flags-start pos)
            *lx-tend* pos *lx-pos* pos)
      nil)))

;;; ---- identifiers

(defun lx-scan-ident-slow (start)
  "Scan the identifier name at START, which has an escape or a character
beyond ASCII.  Sets the token."
  (declare (type fixnum start))
  (let ((src *lx-src*) (end *lx-end*) (pos start) (escaped nil) (first t))
    (declare (type lx-string src) (type fixnum end pos))
    (setf *lx-buf-len* 0)
    (loop
      (when (>= pos end) (return))
      (let ((c (lx-char-code src pos)))
        (cond ((= c 92)
               (unless (and (< (1+ pos) end) (= (lx-char-code src (1+ pos)) 117))
                 (lx-error pos "Invalid Unicode escape sequence"))
               (multiple-value-bind (code next) (lx-unicode-escape (+ pos 2))
                 (unless (and code (if first (id-start-code-p code) (id-continue-code-p code)))
                   (lx-error pos "Invalid Unicode escape sequence"))
                 (lx-buf-push-code-point code)
                 (setf escaped t pos next)))
              (t
               (multiple-value-bind (code len) (lx-code-point-at src pos end)
                 (unless (if first (id-start-code-p code) (id-continue-code-p code))
                   (return))
                 (lx-buf-push-code-point code)
                 (incf pos len)))))
      (setf first nil))
    (when first
      (lx-error start "Invalid or unexpected token"))
    (let ((buf *lx-buf*) (n *lx-buf-len*) (h 0))
      (declare (type fixnum h))
      (dotimes (k n)
        (setf h (lx-hash-step h (char-code (schar buf k)))))
      (let ((i (lx-intern-range buf 0 n h)))
        (setf *lx-tv* (svref *lx-tab-keys* i) *lx-tend* pos *lx-pos* pos)
        (cond (escaped
               (setf *lx-tt* :name *lx-tk* nil
                     *lx-tesc* (or (svref *lx-tab-kinds* i) t)))
              (t
               (setf *lx-tt* (svref *lx-tab-types* i)
                     *lx-tk* (svref *lx-tab-kinds* i))))
        nil))))

(defun lx-scan-ident (start)
  "Scan the identifier name at START.  Sets the token."
  (declare (type fixnum start) (optimize (speed 3) (safety 1)))
  (let ((src *lx-src*) (end *lx-end*) (pos start) (h 0))
    (declare (type lx-string src) (type fixnum end pos h))
    (loop
      (when (>= pos end) (return))
      (let ((c (lx-char-code src pos)))
        (cond ((or (<= 97 c 122) (<= 65 c 90) (<= 48 c 57) (= c 36) (= c 95))
               (setf h (lx-hash-step h c))
               (incf pos))
              ((or (= c 92) (>= c 128))
               (return-from lx-scan-ident (lx-scan-ident-slow start)))
              (t (return)))))
    (let ((i (lx-intern-range src start pos h)))
      (declare (type fixnum i))
      (setf *lx-tt* (svref *lx-tab-types* i)
            *lx-tv* (svref *lx-tab-keys* i)
            *lx-tk* (svref *lx-tab-kinds* i)
            *lx-tend* pos
            *lx-pos* pos)
      nil)))

;;; ---- white space and comments

(defun lx-skip-line (pos)
  "The offset of the line terminator that ends the line of POS."
  (declare (type fixnum pos) (optimize (speed 3) (safety 1)))
  (let ((src *lx-src*) (end *lx-end*))
    (declare (type lx-string src) (type fixnum end))
    (loop
      (when (>= pos end) (return pos))
      (let ((c (lx-char-code src pos)))
        (when (or (= c 10) (= c 13) (= c #x2028) (= c #x2029))
          (return pos)))
      (incf pos))))

(defun lx-skip-space (at-start)
  "Skip white space and comments from *LX-POS*.  True when a line
terminator was among them."
  (declare (optimize (speed 3) (safety 1)))
  (let ((src *lx-src*) (pos *lx-pos*) (end *lx-end*) (nl nil))
    (declare (type lx-string src) (type fixnum pos end))
    (loop
      (when (>= pos end) (return))
      (let ((c (lx-char-code src pos)))
        (cond ((= c 32) (incf pos))
              ((= c 10) (incf pos) (setf nl t) (incf *lx-line*))
              ((= c 13)
               (incf pos)
               (when (and (< pos end) (= (lx-char-code src pos) 10)) (incf pos))
               (setf nl t)
               (incf *lx-line*))
              ((or (= c 9) (= c 11) (= c 12)) (incf pos))
              ((= c 47)
               (let ((d (if (< (1+ pos) end) (lx-char-code src (1+ pos)) 0)))
                 (cond ((= d 47) (setf pos (lx-skip-line (+ pos 2))))
                       ((= d 42)
                        (let ((start pos))
                          (incf pos 2)
                          (loop
                            (when (>= pos end)
                              (lx-error start "Unterminated comment"))
                            (let ((x (lx-char-code src pos)))
                              (cond ((and (= x 42) (< (1+ pos) end)
                                          (= (lx-char-code src (1+ pos)) 47))
                                     (incf pos 2) (return))
                                    ((= x 13)
                                     (incf pos)
                                     (when (and (< pos end) (= (lx-char-code src pos) 10))
                                       (incf pos))
                                     (setf nl t) (incf *lx-line*))
                                    ((or (= x 10) (= x #x2028) (= x #x2029))
                                     (incf pos) (setf nl t) (incf *lx-line*))
                                    (t (incf pos)))))))
                       (t (return)))))
              ((< c 128)
               (cond ((and (= c 60) (not *lx-module*) (< (+ pos 3) end)
                           (= (lx-char-code src (+ pos 1)) 33)
                           (= (lx-char-code src (+ pos 2)) 45)
                           (= (lx-char-code src (+ pos 3)) 45))
                      (setf pos (lx-skip-line (+ pos 4))))
                     ((and (= c 45) (or nl at-start) (not *lx-module*) (< (+ pos 2) end)
                           (= (lx-char-code src (+ pos 1)) 45)
                           (= (lx-char-code src (+ pos 2)) 62))
                      (setf pos (lx-skip-line (+ pos 3))))
                     (t (return))))
              ((or (= c #x2028) (= c #x2029)) (incf pos) (setf nl t) (incf *lx-line*))
              ((js-whitespace-code-p c) (incf pos))
              (t (return)))))
    (setf *lx-pos* pos)
    nl))

;;; ---- tokens

(defmacro lx-punct (type length &optional value (prec 0))
  `(progn
     (setf *lx-tt* ,type
           *lx-tv* ,value
           *lx-tprec* ,prec
           *lx-tend* (+ start ,length)
           *lx-pos* (+ start ,length))
     nil))

(defun lx-next ()
  "Make the next token of the source the current one."
  (declare (optimize (speed 3) (safety 1)))
  (setf *lx-last-end* *lx-tend*)
  (setf *lx-tnl* (lx-skip-space (eq *lx-tt* :start)))
  (let ((src *lx-src*) (start *lx-pos*) (end *lx-end*))
    (declare (type lx-string src) (type fixnum start end))
    (setf *lx-tstart* start *lx-tline* *lx-line*
          *lx-tk* nil *lx-tesc* nil *lx-toctal* nil *lx-tprec* 0)
    (when (>= start end)
      (setf *lx-tt* :eof *lx-tv* nil *lx-tend* start)
      (return-from lx-next nil))
    (let ((c (lx-char-code src start)))
      (flet ((at (offset)
               (let ((p (+ start offset)))
                 (declare (type fixnum p))
                 (if (< p end) (lx-char-code src p) 0))))
        (declare (inline at))
        (cond
          ((or (<= 97 c 122) (<= 65 c 90) (= c 36) (= c 95))
           (lx-scan-ident start))
          ((<= 48 c 57) (lx-scan-number start))
          ((>= c 128) (lx-scan-ident-slow start))
          (t
           (case c
             (40 (lx-punct :lparen 1))
             (41 (lx-punct :rparen 1))
             (123 (lx-punct :lbrace 1))
             (125 (lx-punct :rbrace 1))
             (91 (lx-punct :lbracket 1))
             (93 (lx-punct :rbracket 1))
             (59 (lx-punct :semi 1))
             (44 (lx-punct :comma 1))
             (58 (lx-punct :colon 1))
             (46                        ; .
              (let ((d (at 1)))
                (cond ((<= 48 d 57) (lx-scan-number start))
                      ((and (= d 46) (= (at 2) 46)) (lx-punct :ellipsis 3))
                      (t (lx-punct :dot 1)))))
             ((34 39) (lx-scan-string start c))
             (61                        ; =
              (let ((d (at 1)))
                (cond ((= d 61)
                       (if (= (at 2) 61)
                           (lx-punct :binop 3 "===" 7)
                           (lx-punct :binop 2 "==" 7)))
                      ((= d 62) (lx-punct :arrow 2))
                      (t (lx-punct :assign 1 "=")))))
             (43                        ; +
              (let ((d (at 1)))
                (cond ((= d 43) (lx-punct :incdec 2 "++"))
                      ((= d 61) (lx-punct :assign-op 2 "+="))
                      (t (lx-punct :plus 1 "+" 10)))))
             (45                        ; -
              (let ((d (at 1)))
                (cond ((= d 45) (lx-punct :incdec 2 "--"))
                      ((= d 61) (lx-punct :assign-op 2 "-="))
                      (t (lx-punct :minus 1 "-" 10)))))
             (42                        ; *
              (let ((d (at 1)))
                (cond ((= d 42)
                       (if (= (at 2) 61)
                           (lx-punct :assign-op 3 "**=")
                           (lx-punct :starstar 2 "**" 12)))
                      ((= d 61) (lx-punct :assign-op 2 "*="))
                      (t (lx-punct :star 1 "*" 11)))))
             (47                        ; /
              (if (= (at 1) 61)
                  (lx-punct :assign-op 2 "/=")
                  (lx-punct :slash 1 "/" 11)))
             (37                        ; %
              (if (= (at 1) 61)
                  (lx-punct :assign-op 2 "%=")
                  (lx-punct :binop 1 "%" 11)))
             (60                        ; <
              (let ((d (at 1)))
                (cond ((= d 60)
                       (if (= (at 2) 61)
                           (lx-punct :assign-op 3 "<<=")
                           (lx-punct :binop 2 "<<" 9)))
                      ((= d 61) (lx-punct :binop 2 "<=" 8))
                      (t (lx-punct :binop 1 "<" 8)))))
             (62                        ; >
              (let ((d (at 1)))
                (cond ((= d 62)
                       (let ((e (at 2)))
                         (cond ((= e 62)
                                (if (= (at 3) 61)
                                    (lx-punct :assign-op 4 ">>>=")
                                    (lx-punct :binop 3 ">>>" 9)))
                               ((= e 61) (lx-punct :assign-op 3 ">>="))
                               (t (lx-punct :binop 2 ">>" 9)))))
                      ((= d 61) (lx-punct :binop 2 ">=" 8))
                      (t (lx-punct :binop 1 ">" 8)))))
             (33                        ; !
              (if (= (at 1) 61)
                  (if (= (at 2) 61)
                      (lx-punct :binop 3 "!==" 7)
                      (lx-punct :binop 2 "!=" 7))
                  (lx-punct :bang 1 "!")))
             (38                        ; &
              (let ((d (at 1)))
                (cond ((= d 38)
                       (if (= (at 2) 61)
                           (lx-punct :assign-op 3 "&&=")
                           (lx-punct :binop 2 "&&" 3)))
                      ((= d 61) (lx-punct :assign-op 2 "&="))
                      (t (lx-punct :binop 1 "&" 6)))))
             (124                       ; |
              (let ((d (at 1)))
                (cond ((= d 124)
                       (if (= (at 2) 61)
                           (lx-punct :assign-op 3 "||=")
                           (lx-punct :binop 2 "||" 2)))
                      ((= d 61) (lx-punct :assign-op 2 "|="))
                      (t (lx-punct :binop 1 "|" 4)))))
             (94                        ; ^
              (if (= (at 1) 61)
                  (lx-punct :assign-op 2 "^=")
                  (lx-punct :binop 1 "^" 5)))
             (63                        ; ?
              (let ((d (at 1)))
                (cond ((= d 63)
                       (if (= (at 2) 61)
                           (lx-punct :assign-op 3 "??=")
                           (lx-punct :binop 2 "??" 1)))
                      ((and (= d 46) (not (<= 48 (at 2) 57))) (lx-punct :qdot 2))
                      (t (lx-punct :question 1)))))
             (126 (lx-punct :tilde 1 "~"))
             (96 (lx-punct :backtick 1))
             (35                        ; #
              (let ((d (at 1)))
                (unless (or (= d 92) (>= d 128) (id-start-code-p d))
                  (lx-error start "Invalid or unexpected token"))
                (lx-scan-ident (1+ start))
                (when (or *lx-tesc*)
                  ;; an escape in a private name is fine: it is not a keyword
                  (setf *lx-tesc* nil))
                (setf *lx-tt* :private-name *lx-tk* nil)
                nil))
             (92 (lx-scan-ident-slow start)) ; \uXXXX starts an identifier
             (t (lx-error start "Invalid or unexpected token")))))))))

(defun lx-peek ()
  "The type, the keyword (*LX-TK*) and the line-terminator flag of the token
after the current one, which stays the current one."
  (let ((pos *lx-pos*) (line *lx-line*)
        (tt *lx-tt*) (tv *lx-tv*) (tk *lx-tk*) (tesc *lx-tesc*)
        (tstart *lx-tstart*) (tend *lx-tend*) (tline *lx-tline*) (tnl *lx-tnl*)
        (tprec *lx-tprec*) (toctal *lx-toctal*) (last-end *lx-last-end*))
    (lx-next)
    (multiple-value-prog1 (values *lx-tt* *lx-tk* *lx-tnl*)
      (setf *lx-pos* pos *lx-line* line
            *lx-tt* tt *lx-tv* tv *lx-tk* tk *lx-tesc* tesc
            *lx-tstart* tstart *lx-tend* tend *lx-tline* tline *lx-tnl* tnl
            *lx-tprec* tprec *lx-toctal* toctal *lx-last-end* last-end))))

(defun lx-colon-follows-p ()
  "True when the token after the current one is a colon."
  (let ((src *lx-src*) (pos *lx-pos*) (end *lx-end*))
    (declare (type lx-string src) (type fixnum pos end))
    (loop
      (when (>= pos end) (return nil))
      (let ((c (lx-char-code src pos)))
        (cond ((or (= c 32) (= c 9) (= c 10) (= c 13)) (incf pos))
              ((= c 58) (return t))
              ((or (= c 47) (>= c 128)) (return (eq (lx-peek) :colon)))
              (t (return nil)))))))

(defmacro lx-with-source ((source start end module) &body body)
  "Run BODY with a lexer on SOURCE[START, END) and a new table of names."
  `(let* ((*lx-src* (lx-js-string ,source))
          (*lx-pos* ,start) (*lx-end* ,end) (*lx-line* 1) (*lx-module* ,module)
          (*lx-tt* :start) (*lx-tv* nil) (*lx-tk* nil) (*lx-tesc* nil)
          (*lx-tstart* ,start) (*lx-tend* ,start) (*lx-tline* 1) (*lx-tnl* nil)
          (*lx-tprec* 0) (*lx-toctal* nil) (*lx-last-end* ,start)
          (*lx-regex-flags* nil) (*lx-tpl-cooked* nil) (*lx-tpl-raw* nil)
          (*lx-tpl-error-pos* nil)
          (*lx-tab-keys* (copy-seq (the simple-vector (first *lx-words*))))
          (*lx-tab-types* (copy-seq (the simple-vector (second *lx-words*))))
          (*lx-tab-kinds* (copy-seq (the simple-vector (third *lx-words*))))
          (*lx-tab-count* (fourth *lx-words*))
          (*lx-buf* (make-string 256)) (*lx-buf-len* 0))
     ,@body))

(defun lx-skip-hashbang ()
  "Skip a #! line at the start of the source."
  (let ((src *lx-src*) (pos *lx-pos*))
    (when (and (< (1+ pos) *lx-end*)
               (char= (schar src pos) #\#)
               (char= (schar src (1+ pos)) #\!))
      (setf *lx-pos* (lx-skip-line (+ pos 2))))))
