;;;; Small utilities shared by every module.  Only ANSI Common Lisp here.

(defpackage :clairn/util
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
           #:hash-keys #:ensure-list #:lastcar #:text-clusters
           #:make-buffer #:buffer-push #:buffer-string
           #:*css-color-keyword-data*))

(in-package :clairn/util)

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
  (if (and (typep needle '(simple-array (unsigned-byte 8) (*)))
           (typep haystack '(simple-array (unsigned-byte 8) (*))))
      (search-simple-octets needle haystack start end)
      (let ((n (length needle)))
        (loop for i from start to (- end n)
              do (when (dotimes (j n t)
                         (unless (= (aref needle j) (aref haystack (+ i j)))
                           (return nil)))
                   (return i))))))

(defun search-simple-octets (needle haystack start end)
  ;; (the files of images are searched for the tags of SVG: megabytes)
  (declare (type (simple-array (unsigned-byte 8) (*)) needle haystack)
           (fixnum start end)
           (optimize (speed 3) (safety 0)))
  (let ((n (length needle))
        (end (min end (length haystack))))
    (if (zerop n)
        (and (<= start end) start)
        (let ((first (aref needle 0))
              (last (- end n)))
          (declare (fixnum last))
          (loop for i of-type fixnum from start to last
                do (when (and (= (aref haystack i) first)
                              (loop for j of-type fixnum from 1 below n
                                    always (= (aref needle j) (aref haystack (+ i j)))))
                     (return i)))))))

;;; ---- lists and tables

(defun ensure-list (x) (if (listp x) x (list x)))

(defun lastcar (list) (car (last list)))

(defun hash-keys (table)
  (let ((keys '()))
    (maphash (lambda (k v) (declare (ignore v)) (push k keys)) table)
    keys))

;;; ---- CSS color keywords

(defparameter *css-color-keyword-data*
  "aliceblue f0f8ff antiquewhite faebd7 aqua 00ffff aquamarine 7fffd4
azure f0ffff beige f5f5dc bisque ffe4c4 black 000000 blanchedalmond ffebcd
blue 0000ff blueviolet 8a2be2 brown a52a2a burlywood deb887 cadetblue 5f9ea0
chartreuse 7fff00 chocolate d2691e coral ff7f50 cornflowerblue 6495ed
cornsilk fff8dc crimson dc143c cyan 00ffff darkblue 00008b darkcyan 008b8b
darkgoldenrod b8860b darkgray a9a9a9 darkgreen 006400 darkgrey a9a9a9
darkkhaki bdb76b darkmagenta 8b008b darkolivegreen 556b2f darkorange ff8c00
darkorchid 9932cc darkred 8b0000 darksalmon e9967a darkseagreen 8fbc8f
darkslateblue 483d8b darkslategray 2f4f4f darkslategrey 2f4f4f
darkturquoise 00ced1 darkviolet 9400d3 deeppink ff1493 deepskyblue 00bfff
dimgray 696969 dimgrey 696969 dodgerblue 1e90ff firebrick b22222
floralwhite fffaf0 forestgreen 228b22 fuchsia ff00ff gainsboro dcdcdc
ghostwhite f8f8ff gold ffd700 goldenrod daa520 gray 808080 green 008000
greenyellow adff2f grey 808080 honeydew f0fff0 hotpink ff69b4
indianred cd5c5c indigo 4b0082 ivory fffff0 khaki f0e68c lavender e6e6fa
lavenderblush fff0f5 lawngreen 7cfc00 lemonchiffon fffacd lightblue add8e6
lightcoral f08080 lightcyan e0ffff lightgoldenrodyellow fafad2
lightgray d3d3d3 lightgreen 90ee90 lightgrey d3d3d3 lightpink ffb6c1
lightsalmon ffa07a lightseagreen 20b2aa lightskyblue 87cefa
lightslategray 778899 lightslategrey 778899 lightsteelblue b0c4de
lightyellow ffffe0 lime 00ff00 limegreen 32cd32 linen faf0e6 magenta ff00ff
maroon 800000 mediumaquamarine 66cdaa mediumblue 0000cd mediumorchid ba55d3
mediumpurple 9370db mediumseagreen 3cb371 mediumslateblue 7b68ee
mediumspringgreen 00fa9a mediumturquoise 48d1cc mediumvioletred c71585
midnightblue 191970 mintcream f5fffa mistyrose ffe4e1 moccasin ffe4b5
navajowhite ffdead navy 000080 oldlace fdf5e6 olive 808000 olivedrab 6b8e23
orange ffa500 orangered ff4500 orchid da70d6 palegoldenrod eee8aa
palegreen 98fb98 paleturquoise afeeee palevioletred db7093 papayawhip ffefd5
peachpuff ffdab9 peru cd853f pink ffc0cb plum dda0dd powderblue b0e0e6
purple 800080 rebeccapurple 663399 red ff0000 rosybrown bc8f8f
royalblue 4169e1 saddlebrown 8b4513 salmon fa8072 sandybrown f4a460
seagreen 2e8b57 seashell fff5ee sienna a0522d silver c0c0c0 skyblue 87ceeb
slateblue 6a5acd slategray 708090 slategrey 708090 snow fffafa
springgreen 00ff7f steelblue 4682b4 tan d2b48c teal 008080 thistle d8bfd8
tomato ff6347 turquoise 40e0d0 violet ee82ee wheat f5deb3 white ffffff
whitesmoke f5f5f5 yellow ffff00 yellowgreen 9acd32"
  "The CSS named colors: each name followed by its rrggbb in hex.")

;;; ---- the characters as the user sees them

(defun cluster-continues-p (code)
  "True when the character CODE stays with the one before it (a
combining mark, a joiner, a variation selector)."
  (or (<= #x300 code #x36F) (<= #x1AB0 code #x1AFF) (<= #x1DC0 code #x1DFF)
      (<= #x20D0 code #x20FF) (<= #xFE20 code #xFE2F) (<= #xFE00 code #xFE0F)
      (= code #x200C) (= code #x200D) (<= #xDC00 code #xDFFF) (<= #xE0100 code #xE01EF)))

(defun text-clusters (text &optional (from 0) (to (length text)))
  "The characters of TEXT[FROM,TO) that letter-spacing goes after:
(start . end)s."
  (let ((clusters '()) (start from))
    (loop for i from (1+ from) below to
          do (let ((code (char-code (char text i))))
               (unless (or (cluster-continues-p code)
                           (= (char-code (char text (1- i))) #x200D))
                 (push (cons start i) clusters)
                 (setf start i))))
    (when (< from to) (push (cons start to) clusters))
    (nreverse clusters)))
