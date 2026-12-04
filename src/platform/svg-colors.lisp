;;;; SVG text with its color keywords written as #rrggbb, for a rasterizer
;;;; that knows only a few names (nanosvg on SBCL draws the others gray).
;;;; Portable: only ANSI Common Lisp.

(defpackage :clairn/platform/svg-colors
  (:use :cl :clairn/util)
  (:export #:svg-with-hex-colors))

(in-package :clairn/platform/svg-colors)

(defparameter +svg-color-properties+
  '("fill" "stroke" "stop-color" "flood-color" "lighting-color" "color")
  "The SVG properties whose value can be a color.")

(defvar *svg-color-hex* nil
  "Color keyword (lower case) -> \"#rrggbb\", made when first needed.")

(defun svg-color-hex (name)
  "The \"#rrggbb\" of the CSS color keyword NAME (any case), or NIL."
  (unless *svg-color-hex*
    (let ((table (make-hash-table :test 'equal)))
      (loop for (keyword hex) on (split-ascii-whitespace *css-color-keyword-data*) by #'cddr
            do (setf (gethash keyword table) (concat "#" hex)))
      (setf *svg-color-hex* table)))
  (values (gethash (ascii-downcase name) *svg-color-hex*)))

(defun svg-color-value-with-hex (value property)
  "VALUE of the color PROPERTY (lower case) with every color keyword
written as #rrggbb (transparent: none for fill and stroke).  The inside of
url(...) and of strings, and names that are part of a longer word or of a
#hash, stay as they are."
  (let ((n (length value)) (i 0) (changed nil) (alpha nil))
    (let ((result
            (with-output-to-string (out)
              (loop
                (when (>= i n) (return))
                (let ((c (char value i)))
                  (cond
                    ((or (char= c #\") (char= c #\'))
                     (let ((end (or (position c value :start (1+ i)) (1- n))))
                       (write-string value out :start i :end (1+ end))
                       (setf i (1+ end))))
                    ((or (ascii-alpha-p c) (char= c #\-) (char= c #\_) (char= c #\#)
                         (char= c #\\) (ascii-digit-p c) (>= (char-code c) 128))
                     (let ((start i))
                       (incf i)
                       (loop while (and (< i n)
                                        (let ((d (char value i)))
                                          (or (ascii-alphanumeric-p d) (char= d #\-)
                                              (char= d #\_) (char= d #\\)
                                              (>= (char-code d) 128))))
                             do (incf i))
                       (let* ((word (subseq value start i))
                              (lower (ascii-downcase word)))
                         (cond
                           ((and (< i n) (char= (char value i) #\()
                                 (string= lower "url"))
                            ;; url(...) as it is
                            (let ((end (or (position #\) value :start i) (1- n))))
                              (write-string value out :start start :end (1+ end))
                              (setf i (1+ end))))
                           ((and (< i n) (char= (char value i) #\()
                                 (member lower '("rgb" "rgba" "hsl" "hsla") :test #'string=)
                                 (position #\) value :start i)
                                 (let ((arguments (subseq value (1+ i)
                                                          (position #\) value :start i))))
                                   ;; (nanosvg reads rgb(r,g,b) with integers or %)
                                   (not (and (string= lower "rgb")
                                             (find #\, arguments)
                                             (every (lambda (d) (or (digit-char-p d)
                                                                    (find d ", %")))
                                                    arguments)))))
                            (let ((end (position #\) value :start i)))
                              (multiple-value-bind (r g b a)
                                  (svg-color-function lower (subseq value (1+ i) end))
                                (cond
                                  ((null r) (write-string value out :start start :end (1+ end)))
                                  ((and (zerop a) (member property '("fill" "stroke")
                                                          :test #'string=))
                                   (setf changed t)
                                   (write-string "none" out))
                                  (t
                                   (setf changed t)
                                   (when (< a 1) (setf alpha (min (or alpha 1) a)))
                                   (write-string (svg-hex-of r g b) out))))
                              (setf i (1+ end))))
                           ((and (< i n) (char= (char value i) #\())
                            ;; a function name (rgb, ...)
                            (write-string word out))
                           ((and (string= lower "transparent")
                                 (member property '("fill" "stroke") :test #'string=))
                            (setf changed t)
                            (write-string "none" out))
                           ((and (ascii-alpha-p c) (svg-color-hex lower))
                            (setf changed t)
                            (write-string (svg-color-hex lower) out))
                           (t (write-string word out))))))
                    (t (write-char c out) (incf i))))))))
      (values (if changed result value) alpha))))

(defun svg-opacity-property (property)
  "The property that carries the opacity of the color PROPERTY, or NIL."
  (cdr (assoc property '(("fill" . "fill-opacity") ("stroke" . "stroke-opacity")
                         ("stop-color" . "stop-opacity") ("flood-color" . "flood-opacity"))
              :test #'string=)))

(defun svg-alpha-text (alpha)
  "ALPHA (0..1) as a decimal with three places."
  (let ((thousandths (round (* alpha 1000))))
    (multiple-value-bind (whole fraction) (floor thousandths 1000)
      (let ((digits (princ-to-string (+ 1000 fraction))))
        (concat (princ-to-string whole) "." (subseq digits 1))))))

;;; ---- rgb() and hsl() as #rrggbb (nanosvg reads only rgb(r,g,b))

(defun svg-scan-number (string start end)
  "The number written at START of STRING (before END) and the index after
it, or NIL."
  (let ((i start) (sign 1) (mantissa 0) (scale 0) (digits 0) (exponent 0))
    (when (and (< i end) (find (char string i) "+-"))
      (when (char= (char string i) #\-) (setf sign -1))
      (incf i))
    (loop while (and (< i end) (digit-char-p (char string i)))
          do (setf mantissa (+ (* mantissa 10) (digit-char-p (char string i))))
             (incf digits) (incf i))
    (when (and (< i end) (char= (char string i) #\.))
      (incf i)
      (loop while (and (< i end) (digit-char-p (char string i)))
            do (setf mantissa (+ (* mantissa 10) (digit-char-p (char string i))))
               (incf scale) (incf digits) (incf i)))
    (when (zerop digits) (return-from svg-scan-number nil))
    (when (and (< (1+ i) end) (char-equal (char string i) #\e)
               (or (digit-char-p (char string (1+ i)))
                   (and (find (char string (1+ i)) "+-") (< (+ i 2) end)
                        (digit-char-p (char string (+ i 2))))))
      (let ((esign 1))
        (incf i)
        (when (find (char string i) "+-")
          (when (char= (char string i) #\-) (setf esign -1))
          (incf i))
        (loop while (and (< i end) (digit-char-p (char string i)))
              do (setf exponent (+ (* exponent 10) (digit-char-p (char string i))))
                 (incf i))
        (setf exponent (* esign (min exponent 30)))))
    (values (* sign (/ (float mantissa 1d0) (expt 10d0 scale)) (expt 10d0 exponent))
            i)))

(defun svg-color-arguments (string)
  "The arguments of a color function (the text between its parentheses) as
a list of (NUMBER . UNIT) (UNIT: \"\", \"%\", \"deg\" ...), with :SLASH
before an alpha after /; NIL when an argument is not a number."
  (let ((i 0) (n (length string)) (result '()))
    (loop
      (loop while (and (< i n) (or (ascii-whitespace-p (char string i))
                                   (char= (char string i) #\,)))
            do (incf i))
      (when (>= i n) (return (nreverse result)))
      (cond
        ((char= (char string i) #\/) (push :slash result) (incf i))
        ((string-prefix-p "none" (ascii-downcase (subseq string i (min n (+ i 4)))))
         (push (cons 0d0 "") result) (incf i 4))
        (t
         (multiple-value-bind (number next) (svg-scan-number string i n)
           (unless number (return nil))
           (let ((unit-end next))
             (loop while (and (< unit-end n)
                              (or (ascii-alpha-p (char string unit-end))
                                  (char= (char string unit-end) #\%)))
                   do (incf unit-end))
             (push (cons number (ascii-downcase (subseq string next unit-end))) result)
             (setf i unit-end))))))))

(defun svg-hue-degrees (argument)
  (let ((v (car argument)) (unit (cdr argument)))
    (cond ((or (string= unit "") (string= unit "deg")) v)
          ((string= unit "turn") (* v 360))
          ((string= unit "rad") (/ (* v 180) pi))
          ((string= unit "grad") (* v 0.9d0))
          (t nil))))

(defun svg-color-function (name arguments)
  "The red, green, blue (0..255) and alpha (0..1) of the color function
NAME (lower case: rgb, rgba, hsl, hsla) with the text ARGUMENTS, or NIL."
  (let* ((parsed (svg-color-arguments arguments))
         (slash (position :slash parsed))
         (numbers (remove :slash parsed))
         (alpha 1d0))
    (unless (and (member (length numbers) '(3 4))
                 (or (null slash) (and (= slash 3) (= (length numbers) 4))))
      (return-from svg-color-function nil))
    (when (= (length numbers) 4)
      (let ((a (fourth numbers)))
        (setf alpha (cond ((string= (cdr a) "%") (/ (car a) 100))
                          ((string= (cdr a) "") (car a))
                          (t (return-from svg-color-function nil))))))
    (flet ((clamp (x lo hi) (max lo (min hi x))))
      (setf alpha (clamp alpha 0d0 1d0))
      (cond
        ((member name '("rgb" "rgba") :test #'string=)
         (let ((channels
                 (loop for (v . unit) in (subseq numbers 0 3)
                       collect (cond ((string= unit "%") (* v 2.55d0))
                                     ((string= unit "") v)
                                     (t (return-from svg-color-function nil))))))
           (values-list (append (mapcar (lambda (c) (round (clamp c 0 255))) channels)
                                (list alpha)))))
        ((member name '("hsl" "hsla") :test #'string=)
         (let ((h (svg-hue-degrees (first numbers)))
               (s (second numbers)) (l (third numbers)))
           (unless (and h (member (cdr s) '("" "%") :test #'string=)
                        (member (cdr l) '("" "%") :test #'string=))
             (return-from svg-color-function nil))
           (let* ((h (/ (mod h 360) 60d0))
                  (s (clamp (/ (car s) 100) 0d0 1d0))
                  (l (clamp (/ (car l) 100) 0d0 1d0))
                  (c (* (- 1 (abs (- (* 2 l) 1))) s))
                  (x (* c (- 1 (abs (- (mod h 2) 1)))))
                  (m (- l (/ c 2))))
             (destructuring-bind (r g b)
                 (case (min 5 (floor h))
                   (0 (list c x 0)) (1 (list x c 0)) (2 (list 0 c x))
                   (3 (list 0 x c)) (4 (list x 0 c)) (t (list c 0 x)))
               (values (round (clamp (* 255 (+ r m)) 0 255))
                       (round (clamp (* 255 (+ g m)) 0 255))
                       (round (clamp (* 255 (+ b m)) 0 255))
                       alpha)))))
        (t nil)))))

(defun svg-hex-of (r g b)
  (let ((digits "0123456789abcdef"))
    (with-output-to-string (out)
      (write-char #\# out)
      (dolist (v (list r g b))
        (write-char (char digits (floor v 16)) out)
        (write-char (char digits (mod v 16)) out)))))

(defun svg-declarations-with-hex (css)
  "The CSS text CSS (a style attribute or the content of <style>) with the
values of its color declarations written by SVG-COLOR-VALUE-WITH-HEX."
  (let ((n (length css)) (start 0))
    (with-output-to-string (out)
      ;; each piece between ; { and } is a declaration or a selector
      (loop
        (let* ((end (or (position-if (lambda (c) (find c ";{}")) css :start start) n))
               (colon (position #\: css :start start :end end))
               (property (and colon (ascii-downcase
                                     (strip-ascii-whitespace (subseq css start colon))))))
          (cond
            ((and property
                  (member property +svg-color-properties+ :test #'string=)
                  ;; (a selector such as "a:hover" is followed by "{")
                  (not (and (< end n) (char= (char css end) #\{))))
             (write-string css out :start start :end (1+ colon))
             (multiple-value-bind (text alpha)
                 (svg-color-value-with-hex (subseq css (1+ colon) end) property)
               (write-string text out)
               ;; a color with alpha: its opacity property as well
               (when (and alpha (svg-opacity-property property))
                 (write-string ";" out)
                 (write-string (svg-opacity-property property) out)
                 (write-string ":" out)
                 (write-string (svg-alpha-text alpha) out))))
            (t (write-string css out :start start :end end)))
          (when (>= end n) (return))
          (write-char (char css end) out)
          (setf start (1+ end)))))))

(defun svg-name-char-p (c)
  (or (ascii-alphanumeric-p c) (find c "-_:.") (>= (char-code c) 128)))

(defun svg-with-hex-colors (text)
  "The SVG (XML) TEXT with the color keywords of its presentation
attributes, style attributes and <style> elements written as #rrggbb.
Returns TEXT itself when nothing changes."
  (let ((n (length text)) (i 0) (changed nil))
    (let ((result
            (with-output-to-string (out)
              (labels ((copy-until (string)
                         ;; copy up to and including STRING (or to the end)
                         (let ((end (search string text :start2 i)))
                           (setf end (if end (+ end (length string)) n))
                           (write-string text out :start i :end end)
                           (setf i end)))
                       (emit (old new)
                         (unless (string= old new) (setf changed t))
                         (write-string new out))
                       (tag ()
                         ;; at "<name": the start tag, with its attributes
                         (let ((start i))
                           (incf i)
                           (loop while (and (< i n) (svg-name-char-p (char text i)))
                                 do (incf i))
                           (let ((name (ascii-downcase (subseq text (1+ start) i))))
                             (write-string text out :start start :end i)
                             (loop
                               (when (>= i n) (return))
                               (let ((c (char text i)))
                                 (cond
                                   ((char= c #\>)
                                    (write-char c out) (incf i)
                                    (when (and (string= name "style")
                                               (not (char= (char text (- i 2)) #\/)))
                                      (style-content))
                                    (return))
                                   ((svg-name-char-p c)
                                    (attribute))
                                   (t (write-char c out) (incf i))))))))
                       (attribute ()
                         (let ((start i) (extra nil))
                           (loop while (and (< i n) (svg-name-char-p (char text i)))
                                 do (incf i))
                           (let ((name (ascii-downcase (subseq text start i))))
                             (write-string text out :start start :end i)
                             ;; = and the quoted value
                             (loop while (and (< i n) (ascii-whitespace-p (char text i)))
                                   do (write-char (char text i) out) (incf i))
                             (when (and (< i n) (char= (char text i) #\=))
                               (write-char #\= out) (incf i)
                               (loop while (and (< i n) (ascii-whitespace-p (char text i)))
                                     do (write-char (char text i) out) (incf i))
                               (when (and (< i n) (find (char text i) "\"'"))
                                 (let* ((q (char text i))
                                        (end (or (position q text :start (1+ i)) n))
                                        (value (subseq text (1+ i) end)))
                                   (write-char q out)
                                   (cond
                                     ((member name +svg-color-properties+ :test #'string=)
                                      (multiple-value-bind (text alpha)
                                          (svg-color-value-with-hex value name)
                                        (emit value text)
                                        (when (and alpha (svg-opacity-property name))
                                          ;; a color with alpha: the opacity
                                          ;; attribute after this one
                                          (setf extra (concat " " (svg-opacity-property name)
                                                              "=\"" (svg-alpha-text alpha)
                                                              "\"")))))
                                     ((string= name "style")
                                      (emit value (svg-declarations-with-hex value)))
                                     (t (write-string value out)))
                                   (when (< end n) (write-char q out))
                                   (when extra (write-string extra out))
                                   (setf i (min n (1+ end)))))))))
                       (style-content ()
                         ;; the content of <style>, to </style
                         (let* ((end (or (search "</style" text :start2 i
                                                 :test #'char-equal)
                                         n))
                                (css (subseq text i end)))
                           (emit css (svg-declarations-with-hex css))
                           (setf i end))))
                (loop
                  (let ((lt (position #\< text :start i)))
                    (unless lt
                      (write-string text out :start i)
                      (return))
                    (write-string text out :start i :end lt)
                    (setf i lt)
                    (cond
                      ((string-prefix-p "<!--" text :start i) (copy-until "-->"))
                      ((string-prefix-p "<![CDATA[" text :start i) (copy-until "]]>"))
                      ((string-prefix-p "<?" text :start i) (copy-until "?>"))
                      ((string-prefix-p "<!" text :start i)
                       ;; a DOCTYPE, perhaps with an internal subset
                       (let ((bracket (position #\[ text :start i))
                             (close (position #\> text :start i)))
                         (if (and bracket close (< bracket close))
                             (copy-until "]>")
                             (copy-until ">"))))
                      ((and (< (1+ i) n) (ascii-alpha-p (char text (1+ i)))) (tag))
                      (t (write-char #\< out) (incf i)))))))))
      (if changed result text))))
