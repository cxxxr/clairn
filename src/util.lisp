;;;; Small utilities shared by every module.  Only ANSI Common Lisp here.

(defpackage :clairn.util
  (:use :cl)
  (:export #:octet #:octets #:make-octets #:index
           #:ascii-upper-p #:ascii-lower-p #:ascii-alpha-p #:ascii-digit-p
           #:ascii-alphanumeric-p #:ascii-hex-digit-p #:ascii-whitespace-p
           #:ascii-downcase-char #:ascii-upcase-char
           #:ascii-downcase #:ascii-upcase #:ascii-equal
           #:string-prefix-p #:string-suffix-p #:ascii-prefix-p
           #:strip-ascii-whitespace #:split-string #:split-ascii-whitespace
           #:collapse-ascii-whitespace
           #:string-to-utf8 #:ascii-to-octets #:octets-to-latin1
           #:with-string-builder #:hex-digit-value
           #:parse-decimal #:when-let #:if-let #:while
           #:search-octets #:concat #:empty-string-p #:join-strings
           #:hash-keys #:ensure-list #:lastcar
           #:make-buffer #:buffer-push #:buffer-string))

(in-package :clairn.util)

(deftype octet () '(unsigned-byte 8))
(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype index () '(integer 0 #.(1- array-dimension-limit)))

(defun make-octets (n &optional (initial 0))
  (make-array n :element-type 'octet :initial-element initial))

(defmacro when-let ((var form) &body body)
  `(let ((,var ,form)) (when ,var ,@body)))

(defmacro if-let ((var form) then &optional else)
  `(let ((,var ,form)) (if ,var ,then ,else)))

(defmacro while (test &body body)
  `(loop (unless ,test (return)) ,@body))

;;; ---- ASCII character classes (HTML and CSS want ASCII-only case folding)

(declaim (inline ascii-upper-p ascii-lower-p ascii-alpha-p ascii-digit-p
                 ascii-alphanumeric-p ascii-hex-digit-p ascii-whitespace-p
                 ascii-downcase-char ascii-upcase-char))

(defun ascii-upper-p (c) (char<= #\A c #\Z))
(defun ascii-lower-p (c) (char<= #\a c #\z))
(defun ascii-alpha-p (c) (or (ascii-upper-p c) (ascii-lower-p c)))
(defun ascii-digit-p (c) (char<= #\0 c #\9))
(defun ascii-alphanumeric-p (c) (or (ascii-alpha-p c) (ascii-digit-p c)))
(defun ascii-hex-digit-p (c)
  (or (ascii-digit-p c) (char<= #\a c #\f) (char<= #\A c #\F)))

(defun ascii-whitespace-p (c)
  "TAB, LF, FF, CR or SPACE."
  (let ((code (char-code c)))
    (or (= code 32) (= code 9) (= code 10) (= code 12) (= code 13))))

(defun ascii-downcase-char (c)
  (if (ascii-upper-p c) (code-char (+ (char-code c) 32)) c))

(defun ascii-upcase-char (c)
  (if (ascii-lower-p c) (code-char (- (char-code c) 32)) c))

(defun ascii-downcase (string)
  "STRING with A-Z lowered.  Returns STRING itself when nothing changes."
  (declare (string string))
  (if (find-if #'ascii-upper-p string)
      (map 'string #'ascii-downcase-char string)
      string))

(defun ascii-upcase (string)
  (declare (string string))
  (if (find-if #'ascii-lower-p string)
      (map 'string #'ascii-upcase-char string)
      string))

(defun ascii-equal (a b)
  "True when the strings A and B are equal, ignoring ASCII case only."
  (declare (string a b))
  (and (= (length a) (length b))
       (dotimes (i (length a) t)
         (unless (char= (ascii-downcase-char (char a i))
                        (ascii-downcase-char (char b i)))
           (return nil)))))

(defun hex-digit-value (c)
  (let ((code (char-code c)))
    (cond ((<= 48 code 57) (- code 48))
          ((<= 97 code 102) (- code 87))
          ((<= 65 code 70) (- code 55))
          (t nil))))

;;; ---- strings

(defun empty-string-p (s) (or (null s) (zerop (length s))))

(defun string-prefix-p (prefix string &key (start 0))
  (declare (string prefix string))
  (let ((end (+ start (length prefix))))
    (and (<= end (length string))
         (string= prefix string :start2 start :end2 end))))

(defun ascii-prefix-p (prefix string &key (start 0))
  "Like STRING-PREFIX-P, ignoring ASCII case."
  (declare (string prefix string))
  (let ((end (+ start (length prefix))))
    (and (<= end (length string))
         (dotimes (i (length prefix) t)
           (unless (char= (ascii-downcase-char (char prefix i))
                          (ascii-downcase-char (char string (+ start i))))
             (return nil))))))

(defun string-suffix-p (suffix string)
  (declare (string suffix string))
  (let ((start (- (length string) (length suffix))))
    (and (>= start 0) (string= suffix string :start2 start))))

(defun strip-ascii-whitespace (string)
  (declare (string string))
  (let ((start (position-if-not #'ascii-whitespace-p string))
        (end (position-if-not #'ascii-whitespace-p string :from-end t)))
    (cond ((null start) "")
          ((and (= start 0) (= end (1- (length string)))) string)
          (t (subseq string start (1+ end))))))

(defun split-string (string separator &key (omit-empty nil))
  "Split STRING at each character SEPARATOR."
  (declare (string string))
  (let ((result '()) (start 0))
    (loop
      (let ((pos (position separator string :start start)))
        (let ((piece (subseq string start (or pos (length string)))))
          (unless (and omit-empty (zerop (length piece)))
            (push piece result)))
        (if pos (setf start (1+ pos)) (return))))
    (nreverse result)))

(defun split-ascii-whitespace (string)
  (declare (string string))
  (let ((result '()) (i 0) (n (length string)))
    (loop
      (loop while (and (< i n) (ascii-whitespace-p (char string i))) do (incf i))
      (when (>= i n) (return))
      (let ((start i))
        (loop while (and (< i n) (not (ascii-whitespace-p (char string i)))) do (incf i))
        (push (subseq string start i) result)))
    (nreverse result)))

(defun collapse-ascii-whitespace (string)
  "Strip leading and trailing whitespace and make each inner run one space."
  (format nil "~{~A~^ ~}" (split-ascii-whitespace string)))

(defun join-strings (strings &optional (separator ""))
  (with-output-to-string (out)
    (let ((first t))
      (dolist (s strings)
        (if first (setf first nil) (write-string separator out))
        (write-string s out)))))

(defun concat (&rest strings)
  (apply #'concatenate 'string strings))

(defmacro with-string-builder ((stream) &body body)
  `(with-output-to-string (,stream) ,@body))

(defun parse-decimal (string &key (start 0) (end (length string)))
  "The non-negative integer written in decimal in STRING, or NIL."
  (declare (string string))
  (and (< start end)
       (let ((n 0))
         (loop for i from start below end
               for d = (digit-char-p (char string i))
               do (if d (setf n (+ (* n 10) d)) (return-from parse-decimal nil)))
         n)))

;;; ---- a growable string buffer (faster than string streams in hot loops)

(defun make-buffer (&optional (size 32))
  (make-array size :element-type 'character :adjustable t :fill-pointer 0))

(declaim (inline buffer-push))
(defun buffer-push (c buffer)
  (vector-push-extend c buffer))

(defun buffer-string (buffer)
  (coerce buffer 'simple-string))

;;; ---- octets

(defun ascii-to-octets (string)
  (declare (string string))
  (let ((v (make-octets (length string))))
    (dotimes (i (length string) v)
      (setf (aref v i) (logand (char-code (char string i)) 255)))))

(defun octets-to-latin1 (octets &key (start 0) (end (length octets)))
  (let ((s (make-string (- end start))))
    (loop for i from start below end
          do (setf (char s (- i start)) (code-char (aref octets i))))
    s))

(defun string-to-utf8 (string)
  "The UTF-8 encoding of STRING as an octet vector."
  (declare (string string))
  (let ((n 0))
    (declare (fixnum n))
    (dotimes (i (length string))
      (let ((c (char-code (char string i))))
        (incf n (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4)))))
    (let ((v (make-octets n)) (j 0))
      (declare (fixnum j))
      (flet ((put (b) (setf (aref v j) b) (incf j)))
        (declare (inline put))
        (dotimes (i (length string))
          (let ((c (char-code (char string i))))
            (cond ((< c #x80) (put c))
                  ((< c #x800)
                   (put (logior #xC0 (ash c -6)))
                   (put (logior #x80 (logand c #x3F))))
                  ((< c #x10000)
                   (put (logior #xE0 (ash c -12)))
                   (put (logior #x80 (logand (ash c -6) #x3F)))
                   (put (logior #x80 (logand c #x3F))))
                  (t
                   (put (logior #xF0 (ash c -18)))
                   (put (logior #x80 (logand (ash c -12) #x3F)))
                   (put (logior #x80 (logand (ash c -6) #x3F)))
                   (put (logior #x80 (logand c #x3F))))))))
      v)))

(defun search-octets (needle haystack &key (start 0) (end (length haystack)))
  "Position of the octet sequence NEEDLE in HAYSTACK, or NIL."
  (let ((n (length needle)))
    (loop for i from start to (- end n)
          do (when (dotimes (j n t)
                     (unless (= (aref needle j) (aref haystack (+ i j)))
                       (return nil)))
               (return i)))))

;;; ---- lists and tables

(defun ensure-list (x) (if (listp x) x (list x)))

(defun lastcar (list) (car (last list)))

(defun hash-keys (table)
  (let ((keys '()))
    (maphash (lambda (k v) (declare (ignore v)) (push k keys)) table)
    keys))
