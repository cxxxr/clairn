;;;; Built-ins: String, String.prototype, the String iterators.
;;;;
;;;; The methods that take a regular expression (match, matchAll, replace,
;;;; replaceAll, search, split) only dispatch to the Symbol.* methods, which
;;;; are in builtins-regexp.lisp.

(defpackage :clairn/js/builtins-string
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:+nan+ #:finite-p #:nan-p)
  (:import-from :clairn/js/unicode #:code-point-at #:high-surrogate-code-p #:js-string-downcase
                #:js-string-locale-downcase #:js-string-locale-upcase #:js-string-normalize
                #:js-string-trim #:js-string-trim-end #:js-string-trim-start #:js-string-upcase
                #:low-surrogate-code-p #:utf16-to-well-formed #:utf16-well-formed-p)
  (:import-from :clairn/js/types #:*realm* #:*symbol-iterator* #:*symbol-match*
                #:*symbol-match-all* #:*symbol-replace* #:*symbol-search* #:*symbol-split*
                #:*symbol-to-string-tag* #:+attr-configurable+ #:+no-slots+ #:intern-key
                #:intrinsic #:iterobj-index #:iterobj-kind #:iterobj-target #:js-iterator-object-p
                #:js-object-p #:js-regexp-p #:js-string-p #:js-symbol-p #:js-wrapper-p #:key
                #:make-js-iterator-object #:realm #:realm-iterator-prototype
                #:realm-string-prototype #:rope-p #:wrapper-value)
  (:import-from :clairn/js/shapes #:get-slot-value #:make-array-object #:make-holes #:make-object
                #:put #:root-shape)
  (:import-from :clairn/js/objects #:call1 #:call2 #:call3 #:callable-p #:get-method #:js-get
                #:key-display)
  (:import-from :clairn/js/convert #:char-string #:flat #:flatten-rope #:integer-to-js-string
                #:js-concat #:js-string-compare #:js-string= #:length-of #:relative-index
                #:to-integer-or-infinity #:to-length #:to-number #:to-object #:to-string
                #:to-uint16 #:to-uint32 #:truthy)
  (:import-from :clairn/js/function #:%a0 #:%a1 #:%a2 #:%a3 #:%argc #:%rest #:&argc #:&args
                #:collect-args #:defnative #:get-prototype-from-constructor
                #:make-native-constructor #:make-native-function #:native #:throw-range-error
                #:throw-type-error)
  (:import-from :clairn/js/iteration #:make-iter-result)
  (:import-from :clairn/js/exotics #:make-string-wrapper-with-proto)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:export #:clamp-integer #:get-substitution #:index-key #:is-regexp #:js-substring #:make-sbuf
           #:sbuf-add #:sbuf-add-char #:sbuf-result #:vpush)
  ;; Forward declarations: this file calls these first; their definitions are in
  ;; builtins-regexp.lisp (which import them from here).
  (:export #:regexp-create))
(in-package :clairn/js/builtins-string)

;;; ---- a buffer to build strings

(defstruct (sbuf (:constructor %make-sbuf (string)))
  (string "" :type simple-string)
  (fill 0 :type fixnum))

(defconstant +max-string-length+ 536870000)

(defun make-sbuf (&optional (capacity 64))
  (%make-sbuf (make-string capacity)))

(defun sbuf-grow (buf needed)
  (when (>= needed +max-string-length+)
    (throw-range-error "Invalid string length"))
  (let* ((old (sbuf-string buf))
         (new (make-string (min +max-string-length+ (max needed (* 2 (length old)))))))
    (replace new old :end2 (sbuf-fill buf))
    (setf (sbuf-string buf) new)))

(defun sbuf-add (buf string &optional (start 0) (end (length string)))
  "Append the characters of the simple string STRING between START and END."
  (declare (optimize speed) (simple-string string) (fixnum start end))
  (let* ((fill (sbuf-fill buf))
         (new-fill (+ fill (- end start))))
    (declare (fixnum fill))
    (when (> new-fill (length (sbuf-string buf))) (sbuf-grow buf new-fill))
    (replace (sbuf-string buf) string :start1 fill :start2 start :end2 end)
    (setf (sbuf-fill buf) new-fill)
    buf))

(defun sbuf-add-char (buf char)
  (declare (optimize speed))
  (let ((fill (sbuf-fill buf)))
    (when (>= fill (length (sbuf-string buf))) (sbuf-grow buf (1+ fill)))
    (setf (schar (sbuf-string buf) fill) char)
    (setf (sbuf-fill buf) (1+ fill))
    buf))

(defun sbuf-result (buf)
  "The contents of BUF as a simple string (BUF must not be used afterwards)."
  (let ((s (sbuf-string buf)) (fill (sbuf-fill buf)))
    (cond ((= fill (length s)) s)
          ((= fill 0) "")
          (t (subseq s 0 fill)))))

;;; ---- growing vectors of array elements

(defun grow-holes (vector)
  (let ((new (make-holes (max 8 (* 2 (length vector))))))
    (replace new vector)
    new))

(defmacro vpush (value vector count)
  "Store VALUE at COUNT in the simple vector VECTOR (both variables),
growing it with holes."
  `(progn
     (when (= ,count (length (the simple-vector ,vector)))
       (setf ,vector (grow-holes ,vector)))
     (setf (svref ,vector ,count) ,value)
     (incf ,count)))

;;; ---- helpers

(defun this-string-slow (this name)
  (cond ((rope-p this) (flatten-rope this))
        ((or (eq this :undefined) (eq this :null))
         (throw-type-error "String.prototype.~A called on null or undefined" name))
        (t (to-string this))))

(declaim (inline this-string))
(defun this-string (this name)
  "ToString(RequireObjectCoercible(this)) as a simple string."
  (if (stringp this) this (this-string-slow this name)))

(defun require-coercible (this name)
  (when (or (eq this :undefined) (eq this :null))
    (throw-type-error "String.prototype.~A called on null or undefined" name)))

(defun this-string-value (this name realm)
  "thisStringValue.  REALM is the realm of the function that asks."
  (cond ((js-string-p this) this)
        ((and (js-wrapper-p this) (js-string-p (wrapper-value this))) (wrapper-value this))
        (t (let ((*realm* realm))
             (throw-type-error "String.prototype.~A requires that 'this' be a String" name)))))

(defun clamp-integer (n low high)
  "N, the result of TO-INTEGER-OR-INFINITY, clamped between LOW and HIGH."
  (cond ((integerp n) (max low (min n high)))
        ((> n 0) high)
        (t low)))

(declaim (inline clamp-position))
(defun clamp-position (value length)
  "ToIntegerOrInfinity(VALUE) clamped between 0 and LENGTH."
  (if (typep value 'fixnum)
      (cond ((< value 0) 0) ((> value length) length) (t value))
      (clamp-integer (to-integer-or-infinity value) 0 length)))

(defun index-key (i)
  "The property key of the non-negative integer I."
  (if (< i 4294967295) i (intern-key (integer-to-js-string i))))

(defun js-substring (s start end)
  "The characters of S from START below END, sharing what can be shared."
  (declare (optimize speed) (simple-string s) (fixnum start end))
  (let ((n (- end start)))
    (cond ((<= n 0) "")
          ((= n 1) (char-string (schar s start)))
          ((= n (length s)) s)
          (t (subseq s start end)))))

(defun string-index-of (s needle start)
  "The index of the first occurrence of NEEDLE in S at START or later, or -1."
  (declare (optimize speed) (simple-string s needle) (fixnum start))
  (let* ((n (length s))
         (m (length needle))
         (last (- n m)))
    (declare (fixnum n m last))
    (cond ((> start last) -1)
          ((= m 0) start)
          ((= m 1)
           (let ((c0 (schar needle 0)))
             (loop for i of-type fixnum from start to last
                   do (when (char= (schar s i) c0) (return i))
                   finally (return -1))))
          (t
           (let ((c0 (schar needle 0))
                 (c1 (schar needle 1)))
             (loop for i of-type fixnum from start to last
                   do (when (and (char= (schar s i) c0)
                                 (char= (schar s (1+ i)) c1)
                                 (let ((j 2))
                                   (declare (fixnum j))
                                   (loop
                                     (when (= j m) (return t))
                                     (unless (char= (schar s (+ i j)) (schar needle j))
                                       (return nil))
                                     (incf j))))
                        (return i))
                   finally (return -1)))))))

(defun string-last-index-of (s needle start)
  "The index of the last occurrence of NEEDLE in S at START or before, or -1."
  (declare (optimize speed) (simple-string s needle) (fixnum start))
  (let ((n (length s))
        (m (length needle)))
    (declare (fixnum n m))
    (loop for i of-type fixnum from (min start (- n m)) downto 0
          do (when (let ((j 0))
                     (declare (fixnum j))
                     (loop
                       (when (= j m) (return t))
                       (unless (char= (schar s (+ i j)) (schar needle j))
                         (return nil))
                       (incf j)))
               (return i))
          finally (return -1))))

(defun string-match-at-p (s needle start)
  "True when NEEDLE occurs in S at START."
  (declare (optimize speed) (simple-string s needle) (fixnum start))
  (let ((m (length needle)))
    (and (<= (+ start m) (length s))
         (dotimes (j m t)
           (unless (char= (schar s (+ start j)) (schar needle j))
             (return nil))))))

(defun is-regexp (value)
  "IsRegExp."
  (and (js-object-p value)
       (let ((matcher (js-get value *symbol-match*)))
         (if (eq matcher :undefined)
             (js-regexp-p value)
             (truthy matcher)))))

;;; ---- GetSubstitution

(defun get-substitution (buf template str position tail-pos matched m-start m-end
                         ncaps cap-fn named-fn)
  "Append to BUF the expansion of the replacement TEMPLATE.  The match is
MATCHED from M-START below M-END, found at POSITION of STR; what follows it
starts at TAIL-POS.  (funcall CAP-FN i) gives the capture I (from 1 to
NCAPS) as three values: a simple string or NIL, a start and an end.
NAMED-FN is NIL when there are no named captures, or a function of a group
name that returns the same three values."
  (declare (simple-string template str matched) (fixnum position ncaps))
  (let ((n (length template))
        (len (length str))
        (i 0))
    (declare (fixnum n len i))
    (loop
      (let ((d (position #\$ template :start i)))
        (when (null d)
          (sbuf-add buf template i n)
          (return buf))
        (sbuf-add buf template i d)
        (let ((c (if (< (1+ d) n) (schar template (1+ d)) nil)))
          (cond ((null c) (sbuf-add-char buf #\$) (setf i (1+ d)))
                ((char= c #\$) (sbuf-add-char buf #\$) (setf i (+ d 2)))
                ((char= c #\&) (sbuf-add buf matched m-start m-end) (setf i (+ d 2)))
                ((char= c #\`) (sbuf-add buf str 0 (min position len)) (setf i (+ d 2)))
                ((char= c #\')
                 (when (< tail-pos len) (sbuf-add buf str tail-pos len))
                 (setf i (+ d 2)))
                ((char<= #\0 c #\9)
                 (let* ((d1 (- (char-code c) 48))
                        (c2 (if (< (+ d 2) n) (schar template (+ d 2)) nil))
                        (index d1)
                        (count 1))
                   (when (and c2 (char<= #\0 c2 #\9))
                     (let ((two (+ (* 10 d1) (- (char-code c2) 48))))
                       (when (<= two ncaps) (setf index two count 2))))
                   (if (<= 1 index ncaps)
                       (multiple-value-bind (s a b) (funcall cap-fn index)
                         (when s (sbuf-add buf s a b)))
                       (sbuf-add buf template d (+ d 1 count)))
                   (setf i (+ d 1 count))))
                ((char= c #\<)
                 (let ((gt (and named-fn (position #\> template :start (+ d 2)))))
                   (cond ((null gt) (sbuf-add buf template d (+ d 2)) (setf i (+ d 2)))
                         (t (multiple-value-bind (s a b)
                                (funcall named-fn (subseq template (+ d 2) gt))
                              (when s (sbuf-add buf s a b)))
                            (setf i (1+ gt))))))
                (t (sbuf-add-char buf #\$) (setf i (1+ d)))))))))

(defun no-captures (index)
  (declare (ignore index))
  (values nil 0 0))

;;; ---- replace and split with strings

(defun string-replace-string (string search replace-value all)
  "String.prototype.replace and replaceAll when the pattern is the string
SEARCH; REPLACE-VALUE is a function or a simple string."
  (declare (simple-string string search))
  (let ((functional (callable-p replace-value))
        (m (length search))
        (n (length string))
        (pos (string-index-of string search 0)))
    (declare (fixnum m n pos))
    (cond
      ((< pos 0) string)
      ((and (not all) (not functional) (not (find #\$ (the simple-string replace-value))))
       ;; the plain case: exactly one allocation
       (let* ((r replace-value)
              (rn (length r))
              (total (+ (- n m) rn)))
         (declare (simple-string r))
         (when (>= total +max-string-length+) (throw-range-error "Invalid string length"))
         (let ((out (make-string total)))
           (replace out string :end2 pos)
           (replace out r :start1 pos)
           (replace out string :start1 (+ pos rn) :start2 (+ pos m))
           out)))
      (t
       (let ((buf (make-sbuf (+ n 16)))
             (end-of-last 0)
             (advance (max 1 m)))
         (declare (fixnum end-of-last))
         (loop
           (sbuf-add buf string end-of-last pos)
           (if functional
               (let ((r (to-string (call3 replace-value :undefined search pos string))))
                 (sbuf-add buf r))
               (get-substitution buf replace-value string pos (+ pos m) search 0 m
                                 0 #'no-captures nil))
           (setf end-of-last (+ pos m))
           (unless all (return))
           (setf pos (string-index-of string search (+ pos advance)))
           (when (< pos 0) (return)))
         (when (< end-of-last n) (sbuf-add buf string end-of-last n))
         (sbuf-result buf))))))

(defun string-split (s sep lim)
  "The Array of the pieces of S between the occurrences of SEP, at most LIM
 (which is not 0)."
  (declare (optimize speed) (simple-string s sep))
  (let ((n (length s))
        (m (length sep)))
    (declare (fixnum n m))
    (cond ((= m 0)
           (let* ((count (if (< n lim) n lim))
                  (v (make-array count)))
             (declare (fixnum count))
             (dotimes (i count) (setf (svref v i) (char-string (schar s i))))
             (make-array-object count v)))
          (t
           (let ((v (make-holes 8)) (count 0) (p 0))
             (declare (fixnum count p) (simple-vector v))
             (loop
               (let ((q (string-index-of s sep p)))
                 (declare (fixnum q))
                 (when (< q 0)
                   (vpush (js-substring s p n) v count)
                   (return))
                 (vpush (js-substring s p q) v count)
                 (when (>= count lim) (return))
                 (setf p (+ q m))))
             (make-array-object count v))))))

;;; ---- localeCompare

(defun collation-base (string)
  "STRING decomposed, without combining marks, in lower case."
  (let* ((d (js-string-normalize string :nfd))
         (stripped (if (find-if (lambda (c) (<= #x300 (char-code c) #x36F)) d)
                       (remove-if (lambda (c) (<= #x300 (char-code c) #x36F)) d)
                       d)))
    (js-string-downcase (coerce stripped 'simple-string))))

(defun locale-compare (a b)
  "A simple collation: canonically equivalent strings are equal; letters
that differ only by accents or case sort next to each other (accents count
more than case, lower case first)."
  (if (js-string= a b)
      0
      (let ((a (js-string-normalize a :nfc))
            (b (js-string-normalize b :nfc)))
        (if (js-string= a b)
            0
            (let ((c (js-string-compare (collation-base a) (collation-base b))))
              (if (/= c 0)
                  c
                  (let ((c (js-string-compare
                            (js-string-downcase (js-string-normalize a :nfd))
                            (js-string-downcase (js-string-normalize b :nfd)))))
                    (if (/= c 0)
                        c
                        (- (js-string-compare a b))))))))))

;;; ---- String iterators

(defun make-string-iterator (string)
  (make-js-iterator-object :shape (root-shape (intrinsic :string-iterator-prototype))
                           :slots +no-slots+
                           :kind :string :target string :index 0))

(defun string-iterator-next (iterator)
  (unless (and (js-iterator-object-p iterator) (eq (iterobj-kind iterator) :string))
    (throw-type-error "next method called on an object that is not a String Iterator"))
  (let ((s (iterobj-target iterator)))
    (if (null s)
        (make-iter-result :undefined t)
        (let ((i (iterobj-index iterator))
              (n (length (the simple-string s))))
          (declare (simple-string s) (fixnum i n))
          (cond ((>= i n)
                 (setf (iterobj-target iterator) nil)
                 (make-iter-result :undefined t))
                ((and (high-surrogate-code-p (char-code (schar s i)))
                      (< (1+ i) n)
                      (low-surrogate-code-p (char-code (schar s (1+ i)))))
                 (setf (iterobj-index iterator) (+ i 2))
                 (make-iter-result (subseq s i (+ i 2)) nil))
                (t
                 (setf (iterobj-index iterator) (1+ i))
                 (make-iter-result (char-string (schar s i)) nil)))))))

;;; ---- the definitions

(defmacro def-string-method (name length (s &rest lambda-list) &body body)
  "Define the method NAME of the variable PROTO; S is bound to the simple
string of `this`."
  `(defnative proto ,name ,length (this ,@lambda-list)
     (let ((,s (this-string this ,name)))
       (declare (simple-string ,s) (ignorable ,s))
       ,@body)))

(defun init-string-constructor (realm proto)
  (let ((ctor (make-native-constructor
               "String" 1
               (native (new-target value &argc argc)
                 (let ((s (cond ((= argc 0) "")
                                ((and (eq new-target :undefined) (js-symbol-p value))
                                 (key-display value))
                                (t (to-string value)))))
                   (if (eq new-target :undefined)
                       s
                       (make-string-wrapper-with-proto
                        s (get-prototype-from-constructor new-target :string)))))
               proto)))
    (setf (intrinsic :string realm) ctor)
    (defglobal "String" ctor)
    (defnative ctor "fromCharCode" 1 (this a &argc argc)
      (if (and (= argc 1) (typep a 'fixnum))
          (char-string (code-char (logand a #xFFFF)))
          (let ((args (collect-args %argc %a0 %a1 %a2 %a3 %rest))
                (out (make-string argc)))
            (dotimes (i argc out)
              (setf (schar out i) (code-char (to-uint16 (svref args i))))))))
    (defnative ctor "fromCodePoint" 1 (this &args args)
      (let ((buf (make-sbuf (max 1 (length args)))))
        (loop for a across args
              do (let ((n (to-number a)))
                   (unless (and (or (integerp n)
                                    (and (finite-p n) (= n (ffloor n))))
                                (<= 0 n #x10FFFF))
                     (throw-range-error "Invalid code point ~A" (to-string a)))
                   (let ((cp (if (integerp n) n (truncate n))))
                     (if (< cp #x10000)
                         (sbuf-add-char buf (code-char cp))
                         (let ((v (- cp #x10000)))
                           (sbuf-add-char buf (code-char (+ #xD800 (ash v -10))))
                           (sbuf-add-char buf (code-char (+ #xDC00 (logand v #x3FF)))))))))
        (sbuf-result buf)))
    (defnative ctor "raw" 1 (this template &args args)
      (let* ((cooked (to-object template))
             (literals (to-object (js-get cooked (key "raw"))))
             (count (length-of literals))
             (nsubs (max 0 (1- (length args)))))
        (if (<= count 0)
            ""
            (let ((buf (make-sbuf)) (i 0))
              (loop
                (sbuf-add buf (to-string (js-get literals (index-key i))))
                (when (= (1+ i) count) (return (sbuf-result buf)))
                (when (< i nsubs)
                  (sbuf-add buf (to-string (svref args (1+ i)))))
                (incf i))))))
    ctor))

(defun init-string-access (proto)
  (def-string-method "at" 1 (s index)
    (let ((len (length s))
          (rel (to-integer-or-infinity index)))
      (if (integerp rel)
          (let ((k (if (>= rel 0) rel (+ len rel))))
            (if (and (>= k 0) (< k len))
                (char-string (schar s k))
                :undefined))
          :undefined)))
  (def-string-method "charAt" 1 (s pos)
    (if (typep pos 'fixnum)
        (if (and (>= pos 0) (< pos (length s))) (char-string (schar s pos)) "")
        (let ((p (to-integer-or-infinity pos)))
          (if (and (integerp p) (<= 0 p) (< p (length s)))
              (char-string (schar s p))
              ""))))
  (def-string-method "charCodeAt" 1 (s pos)
    (if (typep pos 'fixnum)
        (if (and (>= pos 0) (< pos (length s))) (char-code (schar s pos)) +nan+)
        (let ((p (to-integer-or-infinity pos)))
          (if (and (integerp p) (<= 0 p) (< p (length s)))
              (char-code (schar s p))
              +nan+))))
  (def-string-method "codePointAt" 1 (s pos)
    (let ((p (to-integer-or-infinity pos)))
      (if (and (integerp p) (<= 0 p) (< p (length s)))
          (values (code-point-at s p))
          :undefined)))
  (defnative proto "concat" 1 (this &args args)
    (let ((r (this-string this "concat")))
      (loop for a across args
            do (setf r (js-concat r (to-string a))))
      r))
  (def-string-method "slice" 2 (s start end)
    (let* ((len (length s))
           (from (if (typep start 'fixnum)
                     (cond ((< start 0) (max 0 (+ len start))) ((> start len) len) (t start))
                     (relative-index start len 0)))
           (to (cond ((eq end :undefined) len)
                     ((typep end 'fixnum)
                      (cond ((< end 0) (max 0 (+ len end))) ((> end len) len) (t end)))
                     (t (relative-index end len len)))))
      (js-substring s from to)))
  (def-string-method "substring" 2 (s start end)
    (let* ((len (length s))
           (a (clamp-position start len))
           (b (if (eq end :undefined) len (clamp-position end len))))
      (if (<= a b) (js-substring s a b) (js-substring s b a))))
  (def-string-method "substr" 2 (s start length)
    (let* ((size (length s))
           (int-start (to-integer-or-infinity start))
           (from (cond ((not (integerp int-start)) (if (> int-start 0) size 0))
                       ((< int-start 0) (max 0 (+ size int-start)))
                       (t (min int-start size))))
           (int-length (if (eq length :undefined)
                           size
                           (clamp-integer (to-integer-or-infinity length) 0 size)))
           (to (min (+ from int-length) size)))
      (js-substring s from to)))
  (let ((realm *realm*))
    (defnative proto "toString" 0 (this) (this-string-value this "toString" realm))
    (defnative proto "valueOf" 0 (this) (this-string-value this "valueOf" realm)))
  (let ((iterator (def-string-method *symbol-iterator* 0 (s)
                    (make-string-iterator s))))
    (setf (intrinsic :string-iterator) iterator)))

(defun init-string-search (proto)
  (def-string-method "indexOf" 1 (s search position)
    (let ((needle (to-string search))
          (start (clamp-position position (length s))))
      (string-index-of s needle start)))
  (def-string-method "lastIndexOf" 1 (s search position)
    (let* ((needle (to-string search))
           (num (to-number position))
           (len (length s))
           (start (if (and (floatp num) (nan-p num))
                      len
                      (clamp-integer (to-integer-or-infinity num) 0 len))))
      (string-last-index-of s needle start)))
  (def-string-method "includes" 1 (s search position)
    (when (is-regexp search)
      (throw-type-error "First argument to String.prototype.includes must not be a regular expression"))
    (let ((needle (to-string search))
          (start (clamp-position position (length s))))
      (>= (string-index-of s needle start) 0)))
  (def-string-method "startsWith" 1 (s search position)
    (when (is-regexp search)
      (throw-type-error "First argument to String.prototype.startsWith must not be a regular expression"))
    (let ((needle (to-string search))
          (start (clamp-position position (length s))))
      (string-match-at-p s needle start)))
  (def-string-method "endsWith" 1 (s search end-position)
    (when (is-regexp search)
      (throw-type-error "First argument to String.prototype.endsWith must not be a regular expression"))
    (let* ((needle (to-string search))
           (len (length s))
           (end (if (eq end-position :undefined) len (clamp-position end-position len)))
           (start (- end (length needle))))
      (and (>= start 0) (string-match-at-p s needle start))))
  (def-string-method "localeCompare" 1 (s that)
    (locale-compare s (to-string that))))

(defun init-string-transform (proto)
  (def-string-method "isWellFormed" 0 (s) (and (utf16-well-formed-p s) t))
  (def-string-method "toWellFormed" 0 (s) (utf16-to-well-formed s))
  (def-string-method "normalize" 0 (s form)
    (let ((f (if (eq form :undefined) "NFC" (to-string form))))
      (js-string-normalize
       s (cond ((string= f "NFC") :nfc)
               ((string= f "NFD") :nfd)
               ((string= f "NFKC") :nfkc)
               ((string= f "NFKD") :nfkd)
               (t (throw-range-error "The normalization form should be one of NFC, NFD, NFKC, NFKD."))))))
  (flet ((pad (s max-length fill-string at-start)
           (declare (simple-string s))
           (let ((int-max (to-length max-length))
                 (len (length s)))
             (if (<= int-max len)
                 s
                 (let* ((filler (if (eq fill-string :undefined) " " (to-string fill-string)))
                        (fl (length filler)))
                   (declare (simple-string filler))
                   (cond ((= fl 0) s)
                         ((>= int-max +max-string-length+)
                          (throw-range-error "Invalid string length"))
                         (t
                          (let ((fill-len (- int-max len))
                                (out (make-string int-max)))
                            (cond (at-start
                                   (dotimes (i fill-len)
                                     (setf (schar out i) (schar filler (mod i fl))))
                                   (replace out s :start1 fill-len))
                                  (t
                                   (replace out s)
                                   (dotimes (i fill-len)
                                     (setf (schar out (+ len i)) (schar filler (mod i fl))))))
                            out))))))))
    (def-string-method "padEnd" 1 (s max-length fill-string)
      (pad s max-length fill-string nil))
    (def-string-method "padStart" 1 (s max-length fill-string)
      (pad s max-length fill-string t)))
  (def-string-method "repeat" 1 (s count)
    (let ((n (to-integer-or-infinity count))
          (len (length s)))
      (cond ((or (not (integerp n)) (< n 0))
             (throw-range-error "Invalid count value: ~A" (to-string count)))
            ((or (= n 0) (= len 0)) "")
            ((= n 1) s)
            ((>= (* n len) +max-string-length+)
             (throw-range-error "Invalid string length"))
            (t (let ((out (make-string (* n len))))
                 (if (= len 1)
                     (fill out (schar s 0))
                     (dotimes (i n)
                       (replace out s :start1 (* i len))))
                 out)))))
  (def-string-method "toLowerCase" 0 (s) (js-string-downcase s))
  (def-string-method "toUpperCase" 0 (s) (js-string-upcase s))
  (def-string-method "toLocaleLowerCase" 0 (s locale)
    (js-string-locale-downcase s (if (js-string-p locale) (flat locale) nil)))
  (def-string-method "toLocaleUpperCase" 0 (s locale)
    (js-string-locale-upcase s (if (js-string-p locale) (flat locale) nil)))
  (def-string-method "trim" 0 (s) (js-string-trim s))
  (let ((trim-start (def-string-method "trimStart" 0 (s) (js-string-trim-start s)))
        (trim-end (def-string-method "trimEnd" 0 (s) (js-string-trim-end s))))
    (put proto "trimLeft" trim-start)
    (put proto "trimRight" trim-end)))

(defun init-string-html (proto)
  (flet ((html (name tag attribute)
           (put proto name
                (make-native-function
                 name (if attribute 1 0)
                 (native (this value)
                   (let ((s (this-string this name))
                         (buf (make-sbuf)))
                     (sbuf-add-char buf #\<)
                     (sbuf-add buf tag)
                     (when attribute
                       (let ((v (to-string value)))
                         (sbuf-add-char buf #\Space)
                         (sbuf-add buf attribute)
                         (sbuf-add buf "=\"")
                         (loop for c across v
                               do (if (char= c #\")
                                      (sbuf-add buf "&quot;")
                                      (sbuf-add-char buf c)))
                         (sbuf-add-char buf #\")))
                     (sbuf-add-char buf #\>)
                     (sbuf-add buf s)
                     (sbuf-add buf "</")
                     (sbuf-add buf tag)
                     (sbuf-add-char buf #\>)
                     (sbuf-result buf)))))))
    (html "anchor" "a" "name")
    (html "big" "big" nil)
    (html "blink" "blink" nil)
    (html "bold" "b" nil)
    (html "fixed" "tt" nil)
    (html "fontcolor" "font" "color")
    (html "fontsize" "font" "size")
    (html "italics" "i" nil)
    (html "link" "a" "href")
    (html "small" "small" nil)
    (html "strike" "strike" nil)
    (html "sub" "sub" nil)
    (html "sup" "sup" nil)))

(defun flags-string-or-throw (regexp name)
  "The flags of REGEXP (for which IsRegExp is true), which must have g."
  (let ((flags (js-get regexp (key "flags"))))
    (when (or (eq flags :undefined) (eq flags :null))
      (throw-type-error "String.prototype.~A called with a RegExp whose flags are null or undefined" name))
    (unless (find #\g (the simple-string (to-string flags)))
      (throw-type-error "String.prototype.~A called with a non-global RegExp argument" name))))

(defun init-string-regexp (proto)
  (defnative proto "match" 1 (this regexp)
    (require-coercible this "match")
    (let ((matcher (if (js-object-p regexp) (get-method regexp *symbol-match*) :undefined)))
      (if (not (eq matcher :undefined))
          (call1 matcher regexp this)
          (let ((s (this-string this "match"))
                (rx (regexp-create regexp :undefined)))
            (call1 (js-get rx *symbol-match*) rx s)))))
  (defnative proto "matchAll" 1 (this regexp)
    (require-coercible this "matchAll")
    (let ((matcher (if (js-object-p regexp)
                       (progn
                         (when (is-regexp regexp) (flags-string-or-throw regexp "matchAll"))
                         (get-method regexp *symbol-match-all*))
                       :undefined)))
      (if (not (eq matcher :undefined))
          (call1 matcher regexp this)
          (let ((s (this-string this "matchAll"))
                (rx (regexp-create regexp "g")))
            (call1 (js-get rx *symbol-match-all*) rx s)))))
  (defnative proto "search" 1 (this regexp)
    (require-coercible this "search")
    (let ((searcher (if (js-object-p regexp) (get-method regexp *symbol-search*) :undefined)))
      (if (not (eq searcher :undefined))
          (call1 searcher regexp this)
          (let ((s (this-string this "search"))
                (rx (regexp-create regexp :undefined)))
            (call1 (js-get rx *symbol-search*) rx s)))))
  (defnative proto "replace" 2 (this search-value replace-value)
    (require-coercible this "replace")
    (let ((replacer (if (js-object-p search-value)
                        (get-method search-value *symbol-replace*)
                        :undefined)))
      (if (not (eq replacer :undefined))
          (call2 replacer search-value this replace-value)
          (let ((s (this-string this "replace"))
                (search (to-string search-value)))
            (string-replace-string
             s search
             (if (callable-p replace-value) replace-value (to-string replace-value))
             nil)))))
  (defnative proto "replaceAll" 2 (this search-value replace-value)
    (require-coercible this "replaceAll")
    (let ((replacer (if (js-object-p search-value)
                        (progn
                          (when (is-regexp search-value)
                            (flags-string-or-throw search-value "replaceAll"))
                          (get-method search-value *symbol-replace*))
                        :undefined)))
      (if (not (eq replacer :undefined))
          (call2 replacer search-value this replace-value)
          (let ((s (this-string this "replaceAll"))
                (search (to-string search-value)))
            (string-replace-string
             s search
             (if (callable-p replace-value) replace-value (to-string replace-value))
             t)))))
  (defnative proto "split" 2 (this separator limit)
    (require-coercible this "split")
    (let ((splitter (if (js-object-p separator)
                        (get-method separator *symbol-split*)
                        :undefined)))
      (if (not (eq splitter :undefined))
          (call2 splitter separator this limit)
          (let ((s (this-string this "split"))
                (lim (if (eq limit :undefined) 4294967295 (to-uint32 limit)))
                (r (to-string separator)))
            (cond ((= lim 0) (make-array-object 0 nil))
                  ((eq separator :undefined) (make-array-object 1 (vector s)))
                  (t (string-split s r lim))))))))

(define-realm-initializer init-string (realm)
  (let ((proto (realm-string-prototype realm)))
    (init-string-constructor realm proto)
    (init-string-access proto)
    (setf (intrinsic :string-char-code-at realm) (get-slot-value proto (key "charCodeAt")))
    (init-string-search proto)
    (init-string-transform proto)
    (init-string-regexp proto)
    (init-string-html proto)
    ;; %StringIteratorPrototype%
    (let ((iterator-proto (make-object (realm-iterator-prototype realm))))
      (setf (intrinsic :string-iterator-prototype realm) iterator-proto)
      (setf (intrinsic :string-iterator-next realm)
            (defnative iterator-proto "next" 0 (this) (string-iterator-next this)))
      (put iterator-proto *symbol-to-string-tag* "String Iterator" +attr-configurable+))))
