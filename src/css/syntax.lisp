;;;; CSS Syntax Module Level 3: the tokenizer, and the parser of style
;;;; sheets into rules.
;;;;
;;;; Tokens (elements of a simple-vector):
;;;;   :ws  :cdo  :cdc  :bad-string  :bad-url
;;;;   a character              a delimiter, or one of  : ; , { } ( ) [ ]
;;;;   (:ident . "name")        (:function . "name")     (:at . "name")
;;;;   (:hash . "name")         (:id . "name")   a hash that is an identifier
;;;;   (:string . "text")       (:url . "text")
;;;;   (:number . n)            (:percentage . n)        (:dimension n . "unit")
;;;;   (:urange . "0000-00FF")  a unicode-range
;;;; Numbers are integers when written as integers, else double-floats.
;;;;
;;;; Component values (what PARSE-COMPONENT-VALUES returns, a list): the
;;;; tokens above, except that blocks and functions are grouped:
;;;;   (:block #\{ . values)    (:fn "name" . values)

(defpackage :clairn/css/syntax
  (:use :cl :clairn.util)
  (:import-from :clairn.stages)
  (:import-from :clairn/url)
  (:export #:name-char-p #:css-whitespace-p #:tokenize #:parse-css-float #:ident-p #:ident-name
           #:ident-is #:fn-p #:fn-name #:fn-args #:token-number-p #:token-percentage-p
           #:token-dimension-p #:parse-component-values #:component-values-from-string #:strip-ws
           #:split-on-comma #:split-on-ws #:css-escape-ident #:serialize-number #:serialize-string
           #:serialize-component-values #:serialize-tokens #:stylesheet #:make-stylesheet
           #:stylesheet-rules #:stylesheet-url #:stylesheet-referrer #:stylesheet-origin
           #:stylesheet-tokens #:stylesheet-disabled #:stylesheet-media #:stylesheet-owner
           #:stylesheet-data #:rule #:rule-sheet #:rule-parent #:rule-order #:decl #:make-decl
           #:decl-name #:decl-value #:decl-important #:decl-text #:decl-parsed #:style-rule
           #:style-rule-p #:style-rule-parent #:style-rule-selector-tokens #:style-rule-selectors
           #:style-rule-body #:style-rule-%declarations #:style-rule-has-nested #:at-rule
           #:at-rule-p #:at-rule-name #:at-rule-prelude #:at-rule-prelude-texts
           #:at-rule-has-block #:at-rule-rules #:at-rule-body #:parse-rule-list
           #:style-rule-children #:style-rule-declarations #:at-rule-declarations
           #:parse-stylesheet #:parse-declaration-list))
(in-package :clairn/css/syntax)

;;; ---- tokenizer

(declaim (inline name-start-char-p name-char-p css-newline-p css-whitespace-p))

(defun name-start-char-p (c)
  (or (ascii-alpha-p c) (char= c #\_) (>= (char-code c) 128)))

(defun name-char-p (c)
  (or (name-start-char-p c) (ascii-digit-p c) (char= c #\-)))

(defun css-newline-p (c)
  (let ((code (char-code c))) (or (= code 10) (= code 13) (= code 12))))

(defun css-whitespace-p (c)
  (let ((code (char-code c)))
    (or (= code 32) (= code 9) (= code 10) (= code 13) (= code 12))))

(defun tokenize (source &key positions)
  "The tokens of the CSS text SOURCE, as a simple-vector.  POSITIONS: also
return a simple-vector of where each token starts in SOURCE, with the
length of SOURCE at the end."
  (let* ((s (coerce source 'simple-string))
         (n (length s))
         (i 0)
         (start 0)
         (tokens (make-array (max 16 (floor n 3)) :adjustable t :fill-pointer 0))
         (starts (and positions
                      (make-array (max 16 (floor n 3)) :adjustable t :fill-pointer 0)))
         (buf (make-array 64 :element-type 'character :adjustable t :fill-pointer 0)))
    (declare (simple-string s) (fixnum n i))
    (labels ((peek (&optional (k 0))
               (let ((j (+ i k)))
                 (if (< j n) (schar s j) #\Nul)))
             (emit (token)
               (vector-push-extend token tokens)
               (when starts (vector-push-extend start starts)))
             (valid-escape-p (k)
               ;; a backslash at I+K not followed by a newline
               (and (< (+ i k 1) n)
                    (char= (schar s (+ i k)) #\\)
                    (not (css-newline-p (schar s (+ i k 1))))))
             (would-start-ident-p (k)
               (let ((c (peek k)))
                 (cond ((char= c #\-)
                        (let ((d (peek (1+ k))))
                          (or (and (< (+ i k 1) n) (name-start-char-p d))
                              (char= d #\-)
                              (valid-escape-p (1+ k)))))
                       ((and (< (+ i k) n) (name-start-char-p c)) t)
                       ((char= c #\\) (valid-escape-p k))
                       (t nil))))
             (would-start-number-p (k)
               (let ((c (peek k)))
                 (cond ((or (char= c #\+) (char= c #\-))
                        (let ((d (peek (1+ k))))
                          (or (ascii-digit-p d)
                              (and (char= d #\.) (ascii-digit-p (peek (+ k 2)))))))
                       ((char= c #\.) (ascii-digit-p (peek (1+ k))))
                       (t (ascii-digit-p c)))))
             (consume-escape ()
               ;; I is just after the backslash
               (cond ((>= i n) (code-char #xFFFD))
                     ((hex-digit-value (schar s i))
                      (let ((value 0) (count 0))
                        (loop while (and (< i n) (< count 6) (hex-digit-value (schar s i)))
                              do (setf value (+ (* value 16) (hex-digit-value (schar s i))))
                                 (incf i) (incf count))
                        (when (and (< i n) (css-whitespace-p (schar s i)))
                          (when (and (char= (schar s i) #\Return)
                                     (< (1+ i) n) (char= (schar s (1+ i)) #\Newline))
                            (incf i))
                          (incf i))
                        (if (or (zerop value) (<= #xD800 value #xDFFF) (> value #x10FFFF))
                            (code-char #xFFFD)
                            (code-char value))))
                     (t (prog1 (schar s i) (incf i)))))
             (consume-name ()
               ;; fast path: no escapes
               (let ((start i))
                 (loop while (and (< i n) (name-char-p (schar s i))) do (incf i))
                 (if (and (< i n) (char= (schar s i) #\\) (valid-escape-p 0))
                     (progn
                       (setf (fill-pointer buf) 0)
                       (loop for j from start below i do (vector-push-extend (schar s j) buf))
                       (loop
                         (cond ((and (< i n) (name-char-p (schar s i)))
                                (vector-push-extend (schar s i) buf) (incf i))
                               ((valid-escape-p 0)
                                (incf i)
                                (vector-push-extend (consume-escape) buf))
                               (t (return))))
                       (coerce buf 'simple-string))
                     (subseq s start i))))
             (consume-number ()
               ;; returns the numeric value
               (let ((start i) (integer t))
                 (when (or (char= (peek) #\+) (char= (peek) #\-)) (incf i))
                 (loop while (ascii-digit-p (peek)) do (incf i))
                 (when (and (char= (peek) #\.) (ascii-digit-p (peek 1)))
                   (setf integer nil)
                   (incf i 2)
                   (loop while (ascii-digit-p (peek)) do (incf i)))
                 (when (and (or (char= (peek) #\e) (char= (peek) #\E))
                            (or (ascii-digit-p (peek 1))
                                (and (or (char= (peek 1) #\+) (char= (peek 1) #\-))
                                     (ascii-digit-p (peek 2)))))
                   (setf integer nil)
                   (incf i 2)
                   (loop while (ascii-digit-p (peek)) do (incf i)))
                 (if integer
                     (parse-integer s :start (if (char= (schar s start) #\+) (1+ start) start)
                                      :end i)
                     (parse-css-float s start i))))
             (consume-numeric ()
               (let ((value (consume-number)))
                 (cond ((would-start-ident-p 0)
                        (emit (list* :dimension value (consume-name))))
                       ((char= (peek) #\%)
                        (incf i)
                        (emit (cons :percentage value)))
                       (t (emit (cons :number value))))))
             (consume-string (quote)
               (setf (fill-pointer buf) 0)
               (loop
                 (when (>= i n) (return (emit (cons :string (coerce buf 'simple-string)))))
                 (let ((c (schar s i)))
                   (incf i)
                   (cond ((char= c quote)
                          (return (emit (cons :string (coerce buf 'simple-string)))))
                         ((css-newline-p c)
                          (decf i)
                          (return (emit :bad-string)))
                         ((char= c #\\)
                          (cond ((>= i n))
                                ((css-newline-p (schar s i))
                                 (when (and (char= (schar s i) #\Return)
                                            (< (1+ i) n) (char= (schar s (1+ i)) #\Newline))
                                   (incf i))
                                 (incf i))
                                (t (vector-push-extend (consume-escape) buf))))
                         (t (vector-push-extend c buf))))))
             (skip-ws ()
               (loop while (and (< i n) (css-whitespace-p (schar s i))) do (incf i)))
             (consume-bad-url ()
               (loop
                 (when (>= i n) (return))
                 (let ((c (schar s i)))
                   (incf i)
                   (cond ((char= c #\)) (return))
                         ((and (char= c #\\) (< i n)) (incf i)))))
               (emit :bad-url))
             (consume-url ()
               (skip-ws)
               (setf (fill-pointer buf) 0)
               (loop
                 (when (>= i n) (return (emit (cons :url (coerce buf 'simple-string)))))
                 (let ((c (schar s i)))
                   (incf i)
                   (cond ((char= c #\))
                          (return (emit (cons :url (coerce buf 'simple-string)))))
                         ((css-whitespace-p c)
                          (skip-ws)
                          (cond ((or (>= i n) (char= (schar s i) #\)))
                                 (when (< i n) (incf i))
                                 (return (emit (cons :url (coerce buf 'simple-string)))))
                                (t (return (consume-bad-url)))))
                         ((or (char= c #\") (char= c #\') (char= c #\())
                          (return (consume-bad-url)))
                         ((char= c #\\)
                          (if (and (< i n) (not (css-newline-p (schar s i))))
                              (vector-push-extend (consume-escape) buf)
                              (return (consume-bad-url))))
                         (t (vector-push-extend c buf))))))
             (consume-ident-like ()
               (let ((name (consume-name)))
                 (cond ((and (char= (peek) #\() (ascii-equal name "url"))
                        (incf i)
                        ;; url( followed by a quote is a function token
                        (let ((j i))
                          (loop while (and (< j n) (css-whitespace-p (schar s j))) do (incf j))
                          (if (and (< j n) (or (char= (schar s j) #\") (char= (schar s j) #\')))
                              (emit (cons :function name))
                              (consume-url))))
                       ((char= (peek) #\()
                        (incf i)
                        (emit (cons :function name)))
                       (t (emit (cons :ident name)))))))
      (loop while (< i n)
            do (let ((c (schar s i)))
                 (setf start i)
                 (cond
                   ((css-whitespace-p c)
                    (skip-ws)
                    (emit :ws))
                   ((and (char= c #\/) (char= (peek 1) #\*))
                    (let ((close (search "*/" s :start2 (+ i 2))))
                      (setf i (if close (+ close 2) n))))
                   ((or (char= c #\") (char= c #\'))
                    (incf i)
                    (consume-string c))
                   ((char= c #\#)
                    (cond ((or (and (< (1+ i) n) (name-char-p (peek 1)))
                               (valid-escape-p 1))
                           (incf i)
                           (let ((id (would-start-ident-p 0)))
                             (emit (cons (if id :id :hash) (consume-name)))))
                          (t (incf i) (emit c))))
                   ((ascii-digit-p c) (consume-numeric))
                   ((or (char= c #\+) (char= c #\.))
                    (if (would-start-number-p 0)
                        (consume-numeric)
                        (progn (incf i) (emit c))))
                   ((char= c #\-)
                    (cond ((would-start-number-p 0) (consume-numeric))
                          ((and (char= (peek 1) #\-) (char= (peek 2) #\>))
                           (incf i 3) (emit :cdc))
                          ((would-start-ident-p 0) (consume-ident-like))
                          (t (incf i) (emit c))))
                   ((char= c #\<)
                    (cond ((and (char= (peek 1) #\!) (char= (peek 2) #\-) (char= (peek 3) #\-))
                           (incf i 4) (emit :cdo))
                          (t (incf i) (emit c))))
                   ((char= c #\@)
                    (incf i)
                    (if (would-start-ident-p 0)
                        (emit (cons :at (consume-name)))
                        (emit c)))
                   ((char= c #\\)
                    (if (valid-escape-p 0)
                        (consume-ident-like)
                        (progn (incf i) (emit c))))
                   ((and (or (char= c #\u) (char= c #\U))
                         (char= (peek 1) #\+)
                         (or (hex-digit-value (peek 2)) (char= (peek 2) #\?)))
                    ;; a unicode-range: U+0000-00FF, U+4??
                    (let ((start (+ i 2)))
                      (incf i 2)
                      (loop while (and (< i n)
                                       (or (hex-digit-value (schar s i))
                                           (char= (schar s i) #\?)
                                           (and (char= (schar s i) #\-)
                                                (< (1+ i) n)
                                                (hex-digit-value (schar s (1+ i))))))
                            do (incf i))
                      (emit (cons :urange (subseq s start i)))))
                   ((name-start-char-p c) (consume-ident-like))
                   (t (incf i) (emit c))))))
    (if starts
        (progn (vector-push-extend n starts)
               (values (coerce tokens 'simple-vector) (coerce starts 'simple-vector)))
        (coerce tokens 'simple-vector))))

(defun parse-css-float (s start end)
  "The double-float written in S[START,END) in CSS number syntax."
  (let ((sign 1) (i start) (mantissa 0) (scale 0) (exponent 0) (exp-sign 1))
    (declare (fixnum i))
    (flet ((peek () (if (< i end) (schar s i) #\Nul)))
      (cond ((char= (peek) #\-) (setf sign -1) (incf i))
            ((char= (peek) #\+) (incf i)))
      (loop while (ascii-digit-p (peek))
            do (setf mantissa (+ (* mantissa 10) (digit-char-p (peek)))) (incf i))
      (when (char= (peek) #\.)
        (incf i)
        (loop while (ascii-digit-p (peek))
              do (setf mantissa (+ (* mantissa 10) (digit-char-p (peek))))
                 (incf scale) (incf i)))
      (when (or (char= (peek) #\e) (char= (peek) #\E))
        (incf i)
        (cond ((char= (peek) #\-) (setf exp-sign -1) (incf i))
              ((char= (peek) #\+) (incf i)))
        (loop while (ascii-digit-p (peek))
              do (setf exponent (+ (* exponent 10) (digit-char-p (peek)))) (incf i))))
    (let ((e (- (* exp-sign exponent) scale)))
      (cond ((zerop mantissa) 0d0)
            ((> e 300) (* sign 1d300))
            ((< e -300) 0d0)
            ;; exact rational arithmetic gives the correctly rounded double
            (t (* sign (coerce (* mantissa (expt 10 e)) 'double-float)))))))

;;; ---- token predicates

(declaim (inline ident-p fn-p))

(defun ident-p (token) (and (consp token) (eq (car token) :ident)))
(defun ident-name (token) (cdr token))
(defun ident-is (token name)
  "True when TOKEN is the identifier NAME (lowercase), ignoring ASCII case."
  (and (consp token) (eq (car token) :ident) (ascii-equal (cdr token) name)))

(defun fn-p (value) (and (consp value) (eq (car value) :fn)))
(defun fn-name (value) (cadr value))
(defun fn-args (value) (cddr value))

(defun token-number-p (token) (and (consp token) (eq (car token) :number)))
(defun token-percentage-p (token) (and (consp token) (eq (car token) :percentage)))
(defun token-dimension-p (token) (and (consp token) (eq (car token) :dimension)))

;;; ---- component values

(defun closing-char (open)
  (ecase open (#\{ #\}) (#\( #\)) (#\[ #\])))

(defun parse-component-values (tokens &optional (start 0) (end (length tokens)))
  "Group TOKENS[START,END) into a list of component values."
  (declare (simple-vector tokens) (fixnum start end))
  (let ((i start))
    (declare (fixnum i))
    (labels ((consume-until (closer)
               ;; values up to the token CLOSER (a character) or END
               (let ((values '()))
                 (loop
                   (when (>= i end) (return))
                   (let ((token (svref tokens i)))
                     (incf i)
                     (cond ((and closer (eql token closer)) (return))
                           ((or (eql token #\{) (eql token #\() (eql token #\[))
                            (push (list* :block token (consume-until (closing-char token)))
                                  values))
                           ((and (consp token) (eq (car token) :function))
                            (push (list* :fn (ascii-downcase (cdr token)) (consume-until #\)))
                                  values))
                           (t (push token values)))))
                 (nreverse values))))
      (consume-until nil))))

(defun component-values-from-string (string)
  (parse-component-values (tokenize string)))

(defun strip-ws (values)
  "VALUES without leading and trailing whitespace tokens."
  (loop while (eq (first values) :ws) do (pop values))
  (if (eq (lastcar values) :ws)
      (let ((copy (copy-list values)))
        (loop while (eq (lastcar copy) :ws) do (setf copy (nbutlast copy)))
        copy)
      values))

(defun split-on-comma (values)
  "Split the component values at top-level commas; each part is stripped."
  (let ((parts '()) (current '()))
    (dolist (v values)
      (if (eql v #\,)
          (progn (push (strip-ws (nreverse current)) parts) (setf current '()))
          (push v current)))
    (push (strip-ws (nreverse current)) parts)
    (nreverse parts)))

(defun split-on-ws (values)
  "The component values without whitespace tokens."
  (remove :ws values))

;;; ---- serialization

(defun css-escape-ident (name out)
  (loop for c across name
        for first = t then nil
        do (cond ((or (name-char-p c) (and first (char= c #\-)))
                  (if (and first (ascii-digit-p c))
                      (format out "\\~(~X~) " (char-code c))
                      (write-char c out)))
                 (t (write-char #\\ out) (write-char c out)))))

(defun serialize-number (n out)
  (cond ((integerp n) (format out "~D" n))
        ((= n (ffloor n))
         (if (< (abs n) 1d15) (format out "~D" (round n)) (format out "~F" n)))
        (t
         ;; up to 6 decimals, without trailing zeros
         (let* ((scaled (round (* (abs n) 1000000)))
                (int (floor scaled 1000000))
                (frac (mod scaled 1000000)))
           (when (minusp n) (write-char #\- out))
           (format out "~D" int)
           (when (plusp frac)
             (let ((digits (string-right-trim "0" (format nil "~6,'0D" frac))))
               (write-char #\. out)
               (write-string digits out)))))))

(defun serialize-string (string out)
  (write-char #\" out)
  (loop for c across string
        do (cond ((or (char= c #\") (char= c #\\)) (write-char #\\ out) (write-char c out))
                 ((char= c #\Newline) (write-string "\\a " out))
                 (t (write-char c out))))
  (write-char #\" out))

(defun serialize-component-values (values &optional out)
  "The CSS text of the component VALUES (a list)."
  (if (null out)
      (with-output-to-string (out) (serialize-component-values values out))
      (dolist (v values)
        (cond ((eq v :ws) (write-char #\Space out))
              ((characterp v) (write-char v out))
              ((eq v :cdo) (write-string "<!--" out))
              ((eq v :cdc) (write-string "-->" out))
              ((keywordp v))
              (t
               (ecase (car v)
                 (:ident (css-escape-ident (cdr v) out))
                 (:function (css-escape-ident (cdr v) out) (write-char #\( out))
                 (:at (write-char #\@ out) (css-escape-ident (cdr v) out))
                 (:id (write-char #\# out) (css-escape-ident (cdr v) out))
                 (:hash
                  ;; the name of a hash may start with a digit (#000)
                  (write-char #\# out)
                  (loop for c across (cdr v)
                        do (unless (name-char-p c) (write-char #\\ out))
                           (write-char c out)))
                 (:string (serialize-string (cdr v) out))
                 (:url (write-string "url(" out) (serialize-string (cdr v) out)
                  (write-char #\) out))
                 (:number (serialize-number (cdr v) out))
                 (:percentage (serialize-number (cdr v) out) (write-char #\% out))
                 (:dimension (serialize-number (cadr v) out) (write-string (cddr v) out))
                 (:urange (write-string "U+" out) (write-string (cdr v) out))
                 (:block
                  (write-char (cadr v) out)
                  (serialize-component-values (cddr v) out)
                  (write-char (closing-char (cadr v)) out))
                 (:fn
                  (write-string (cadr v) out) (write-char #\( out)
                  (serialize-component-values (cddr v) out)
                  (write-char #\) out))))))))

(defun serialize-tokens (tokens start end)
  (serialize-component-values (parse-component-values tokens start end)))

;;; ---- rules

(defstruct stylesheet
  (rules '())                ; list of rules, in order
  (url nil)                  ; base URL (a clairn.url:url) or NIL
  (referrer nil)             ; the URL string it was fetched from (the Referer
                             ; of the requests of its url()s), or NIL
  (origin :author)           ; :user-agent, :user or :author
  (tokens #() :type simple-vector)
  (source nil)               ; the text, and where each token starts in it
  (positions nil)            ; (for the text of custom properties)
  (disabled nil)
  (media nil)                ; media query list from <link media> or @import
  (owner nil)                ; the element that owns the sheet
  (order-counter 0 :type fixnum)
  (data nil))                ; cache for clairn.style

(defstruct rule
  (sheet nil)
  (parent nil)               ; the enclosing rule, or NIL
  (order 0 :type fixnum))    ; position in the sheet

(defstruct (decl (:constructor make-decl (name value important &optional text)))
  (name "" :type simple-string)   ; lowercase, or as written for --custom
  (value '())                     ; component values
  (important nil)
  (text nil)                      ; a custom property's value as written
  (parsed :unparsed))             ; cache for clairn.style

(defstruct (style-rule (:include rule))
  (selector-tokens nil)      ; (start . end) in the sheet's tokens
  (selectors :unparsed)      ; cache for the selector module
  (body nil)                 ; (start . end): the block's tokens, until parsed
  (%declarations :unparsed)
  (has-nested nil)           ; true when the block contains { }
  (%children '()))           ; nested rules

(defstruct (at-rule (:include rule))
  (name "" :type simple-string)   ; lowercase, without @
  (prelude '())                   ; component values
  (prelude-texts nil)             ; for @container: the contents of each ( ... )
                                  ; and function of the prelude as written
                                  ; (PRELUDE-TEXTS), or NIL
  (has-block nil)
  (rules '())                     ; child rules (@media, @supports, @layer ...)
  (body nil)
  (%declarations :unparsed))      ; declarations (@font-face, @page ...)

(defun find-block-end (tokens start end)
  "Index of the } that closes the block whose { is just before START, and
whether the block has blocks nested in it."
  (declare (simple-vector tokens) (fixnum start end))
  (let ((depth 0) (i start) (nested nil))
    (declare (fixnum depth i))
    (loop
      (when (>= i end) (return (values end nested)))
      (let ((token (svref tokens i)))
        (cond ((eql token #\{) (incf depth) (setf nested t))
              ((eql token #\})
               (when (zerop depth) (return (values i nested)))
               (decf depth))))
      (incf i))))

(defun skip-to-prelude-end (tokens start end)
  "From START: index of the next top-level { or ; (or END), skipping
parenthesized and bracketed groups."
  (declare (simple-vector tokens) (fixnum start end))
  (let ((depth 0) (i start))
    (declare (fixnum depth i))
    (loop
      (when (>= i end) (return end))
      (let ((token (svref tokens i)))
        (cond ((or (eql token #\() (eql token #\[)
                   (and (consp token) (eq (car token) :function)))
               (incf depth))
              ((or (eql token #\)) (eql token #\]))
               (when (plusp depth) (decf depth)))
              ((and (zerop depth) (or (eql token #\{) (eql token #\;)))
               (return i))
              ((and (zerop depth) (eql token #\}))
               (return i))))
      (incf i))))

(defparameter *rule-container-at-rules*
  '("media" "supports" "layer" "container" "scope" "document" "starting-style")
  "At-rules whose block holds rules.")

(defparameter *declaration-at-rules*
  '("font-face" "page" "counter-style" "property" "font-palette-values" "view-transition"
    "position-try")
  "At-rules whose block holds declarations.")

(defun parse-rule-list (sheet tokens start end parent nested)
  "Parse TOKENS[START,END) as a list of rules of SHEET.  NESTED: inside a
style rule or a grouping rule nested in one, so declarations may appear."
  (declare (simple-vector tokens) (fixnum start end))
  (let ((rules '()) (i start) (loose-declarations nil))
    (declare (fixnum i))
    (flet ((next-order ()
             (prog1 (stylesheet-order-counter sheet)
               (incf (stylesheet-order-counter sheet)))))
      (loop
        (when (>= i end) (return))
        (let ((token (svref tokens i)))
          (cond
            ((or (eq token :ws) (eql token #\;)) (incf i))
            ((or (eq token :cdo) (eq token :cdc))
             (incf i))
            ((and (consp token) (eq (car token) :at))
             (let* ((name (ascii-downcase (cdr token)))
                    (prelude-end (skip-to-prelude-end tokens (1+ i) end))
                    (rule (make-at-rule :sheet sheet :parent parent :name name
                                        :order (next-order)
                                        :prelude (strip-ws (parse-component-values
                                                            tokens (1+ i) prelude-end)))))
               (when (string= name "container")
                 (setf (at-rule-prelude-texts rule)
                       (prelude-texts (at-rule-prelude rule) tokens (1+ i) prelude-end)))
               (cond ((and (< prelude-end end) (eql (svref tokens prelude-end) #\{))
                      (let ((block-end (find-block-end tokens (1+ prelude-end) end)))
                        (setf (at-rule-has-block rule) t)
                        (cond ((member name *rule-container-at-rules* :test #'string=)
                               (setf (at-rule-rules rule)
                                     (parse-rule-list sheet tokens (1+ prelude-end) block-end
                                                      rule nested)))
                              ((member name *declaration-at-rules* :test #'string=)
                               (setf (at-rule-body rule) (cons (1+ prelude-end) block-end)))
                              (t
                               ;; @keyframes and unknown rules: keep the range
                               (setf (at-rule-body rule) (cons (1+ prelude-end) block-end))))
                        (setf i (min end (1+ block-end)))))
                     (t (setf i (min end (1+ prelude-end)))))
               (push rule rules)))
            (t
             ;; a qualified rule, or (when nested) maybe a declaration
             (let ((prelude-end (skip-to-prelude-end tokens i end)))
               (cond
                 ((and (< prelude-end end) (eql (svref tokens prelude-end) #\{)
                       (not (and nested (declaration-start-p tokens i prelude-end))))
                  (multiple-value-bind (block-end has-nested)
                      (find-block-end tokens (1+ prelude-end) end)
                    (push (make-style-rule :sheet sheet :parent parent
                                           :order (next-order)
                                           :selector-tokens (cons i prelude-end)
                                           :body (cons (1+ prelude-end) block-end)
                                           :has-nested has-nested)
                          rules)
                    (setf i (min end (1+ block-end)))))
                 (nested
                  ;; a declaration directly inside a nested grouping rule
                  (let ((decl-end (if (and (< prelude-end end)
                                           (eql (svref tokens prelude-end) #\{))
                                      (find-block-end tokens (1+ prelude-end) end)
                                      prelude-end)))
                    (push (cons i decl-end) loose-declarations)
                    (setf i (min end (1+ decl-end)))))
                 (t
                  ;; an invalid rule without a block: skip it
                  (setf i (min end (1+ prelude-end)))))))))))
    (when loose-declarations
      ;; declarations inside e.g. @media nested in a style rule apply to the
      ;; nearest enclosing style rule: wrap them in a rule with selector "&"
      (let ((rule (make-style-rule :sheet sheet :parent parent
                                   :order (prog1 (stylesheet-order-counter sheet)
                                            (incf (stylesheet-order-counter sheet)))
                                   :selector-tokens :nest)))
        (setf (style-rule-%declarations rule)
              (let ((decls '()))
                (dolist (range (reverse loose-declarations))
                  (let ((d (parse-declaration tokens (car range) (cdr range))))
                    (when d (push d decls))))
                (nreverse decls)))
        (push rule rules)))
    (nreverse rules)))

(defvar *decl-tokens* nil
  "The tokens whose text and positions *DECL-SOURCE* and *DECL-POSITIONS* are.")
(defvar *decl-source* nil)
(defvar *decl-positions* nil)

(defmacro with-sheet-source ((sheet) &body body)
  "BODY, with the declarations parsed from the tokens of SHEET keeping the
text of custom properties."
  (let ((s (gensym)))
    `(let* ((,s ,sheet)
            (*decl-tokens* (and ,s (stylesheet-positions ,s) (stylesheet-tokens ,s)))
            (*decl-source* (and ,s (stylesheet-source ,s)))
            (*decl-positions* (and ,s (stylesheet-positions ,s))))
       ,@body)))

;;; The contents of the blocks and functions of an at-rule's prelude as
;;; written, for the container queries' style(), which compares the values
;;; of custom properties as text.

(defun prelude-texts (values tokens start end)
  "A hash table (EQ) from the contents (the list after :block or :fn and
its name) of each ( ... ), [ ... ], { ... } and function in VALUES, the
component values of TOKENS[START,END), to its text in the style sheet, or
NIL when the text of TOKENS is not known."
  (declare (simple-vector tokens) (fixnum start end))
  (when (and (eq tokens *decl-tokens*) (< end (length *decl-positions*)))
    (let ((positions *decl-positions*)
          (spans '()) (open '()))
      ;; the openers in order, each with the index of its closer
      (loop for i from start below end
            for token = (svref tokens i)
            do (cond ((or (eql token #\() (eql token #\[) (eql token #\{)
                          (and (consp token) (eq (car token) :function)))
                      (let ((span (cons i end)))
                        (push span spans)
                        (push (cons (if (characterp token) (closing-char token) #\))
                                    span)
                              open)))
                     ((and open (eql token (car (first open))))
                      (setf (cdr (cdr (pop open))) i))))
      (setf spans (nreverse spans))
      (let ((table (make-hash-table :test 'eq))
            (stack (list values)))
        ;; the blocks and functions of VALUES in the same order (preorder)
        (loop while (and stack spans)
              do (let ((v (pop (first stack))))
                   (when (null (first stack)) (pop stack))
                   (when (and (consp v) (member (car v) '(:block :fn)))
                     (let ((span (pop spans)))
                       (setf (gethash (cddr v) table)
                             (subseq *decl-source* (svref positions (1+ (car span)))
                                     (svref positions (cdr span)))))
                     (when (cddr v) (push (cddr v) stack)))))
        table))))

(defun declaration-start-p (tokens start end)
  "Called for TOKENS[START,END) followed by a { block inside a style rule:
true when it is a declaration all the same (a custom property whose value
has a block); anything else that reaches a block is a nested rule."
  (declare (simple-vector tokens) (fixnum start end))
  (let ((token (and (< start end) (svref tokens start))))
    (and (consp token) (eq (car token) :ident)
         (string-prefix-p "--" (cdr token))
         (let ((j (1+ start)))
           (loop while (and (< j end) (eq (svref tokens j) :ws)) do (incf j))
           (and (< j end) (eql (svref tokens j) #\:))))))

(defun parse-declaration (tokens start end)
  "The declaration in TOKENS[START,END), or NIL when it is malformed."
  (declare (simple-vector tokens) (fixnum start end))
  (loop while (and (< start end) (eq (svref tokens start) :ws)) do (incf start))
  (let ((name-token (and (< start end) (svref tokens start))))
    (when (and (consp name-token) (eq (car name-token) :ident))
      (let ((i (1+ start)))
        (loop while (and (< i end) (eq (svref tokens i) :ws)) do (incf i))
        (when (and (< i end) (eql (svref tokens i) #\:))
          (incf i)
          ;; trailing whitespace and !important
          (loop while (and (> end i) (eq (svref tokens (1- end)) :ws)) do (decf end))
          (let ((important nil))
            (when (and (>= (- end i) 2)
                       (ident-is (svref tokens (1- end)) "important"))
              (let ((j (- end 2)))
                (loop while (and (> j i) (eq (svref tokens j) :ws)) do (decf j))
                (when (eql (svref tokens j) #\!)
                  (setf important t end j)
                  (loop while (and (> end i) (eq (svref tokens (1- end)) :ws))
                        do (decf end)))))
            (let* ((raw (cdr name-token))
                   (custom (string-prefix-p "--" raw))
                   (name (if custom
                             (coerce raw 'simple-string)
                             (coerce (ascii-downcase raw) 'simple-string))))
              (make-decl name
                         (strip-ws (parse-component-values tokens i end))
                         important
                         (and custom (eq tokens *decl-tokens*)
                              (let ((positions *decl-positions*))
                                (loop while (and (< i end) (eq (svref tokens i) :ws))
                                      do (incf i))
                                (and (< end (length positions))
                                     (subseq *decl-source* (svref positions i)
                                             (svref positions end)))))))))))))

(defun parse-block-contents (sheet tokens start end parent)
  "Parse the block of a style rule: declarations and nested rules.
Returns the declarations and the nested rules."
  (declare (simple-vector tokens) (fixnum start end))
  (let ((declarations '()) (rules '()) (i start))
    (declare (fixnum i))
    (loop
      (when (>= i end) (return))
      (let ((token (svref tokens i)))
        (cond
          ((or (eq token :ws) (eql token #\;)) (incf i))
          ((and (consp token) (eq (car token) :at))
           (let* ((prelude-end (skip-to-prelude-end tokens (1+ i) end))
                  (stop (if (and (< prelude-end end) (eql (svref tokens prelude-end) #\{))
                            (1+ (find-block-end tokens (1+ prelude-end) end))
                            (1+ prelude-end))))
             (when sheet
               (setf rules (nconc rules (parse-rule-list sheet tokens i (min stop end) parent t))))
             (setf i (min end stop))))
          (t
           (let ((prelude-end (skip-to-prelude-end tokens i end)))
             (cond
               ((and (< prelude-end end) (eql (svref tokens prelude-end) #\{)
                     (not (declaration-start-p tokens i prelude-end)))
                ;; a nested style rule
                (let ((stop (1+ (find-block-end tokens (1+ prelude-end) end))))
                  (when sheet
                    (setf rules (nconc rules (parse-rule-list sheet tokens i (min stop end)
                                                              parent t))))
                  (setf i (min end stop))))
               (t
                (let* ((decl-end (if (and (< prelude-end end)
                                          (eql (svref tokens prelude-end) #\{))
                                     ;; a value with a {} block (rare): skip past it
                                     (let ((close (find-block-end tokens (1+ prelude-end) end)))
                                       (skip-to-prelude-end tokens (min end (1+ close)) end))
                                     prelude-end))
                       (d (parse-declaration tokens i decl-end)))
                  (when d (push d declarations))
                  (setf i (min end (1+ decl-end))))))))))
      )
    (values (nreverse declarations) rules)))

(defun ensure-style-rule-parsed (rule)
  (when (eq (style-rule-%declarations rule) :unparsed)
    (let ((sheet (rule-sheet rule))
          (body (style-rule-body rule)))
      (multiple-value-bind (declarations children)
          (with-sheet-source (sheet)
            (parse-block-contents sheet (stylesheet-tokens sheet) (car body) (cdr body) rule))
        (setf (style-rule-%declarations rule) declarations
              (style-rule-%children rule) children)))))

(defun style-rule-children (rule)
  "The rules nested in RULE."
  (when (style-rule-has-nested rule) (ensure-style-rule-parsed rule))
  (style-rule-%children rule))

(defun style-rule-declarations (rule)
  "The declarations of RULE (parsed on first use)."
  (ensure-style-rule-parsed rule)
  (style-rule-%declarations rule))

(defun at-rule-declarations (rule)
  "The declarations of an at-rule such as @font-face."
  (when (eq (at-rule-%declarations rule) :unparsed)
    (setf (at-rule-%declarations rule)
          (let ((body (at-rule-body rule)))
            (if body
                (values (with-sheet-source ((rule-sheet rule))
                          (parse-block-contents (rule-sheet rule)
                                                (stylesheet-tokens (rule-sheet rule))
                                                (car body) (cdr body) rule)))
                '()))))
  (at-rule-%declarations rule))

(defun parse-stylesheet (source &rest args)
  "Parse the CSS text SOURCE into a STYLESHEET.  REFERRER: the URL string it
was fetched from (see STYLESHEET-REFERRER)."
  (clairn.stages:with-stage (:css)
    (apply #'parse-stylesheet-1 source args)))

(defun parse-stylesheet-1 (source &key url (origin :author) owner media referrer)
  (multiple-value-bind (tokens positions) (tokenize source :positions t)
    (let ((sheet (make-stylesheet :url url :origin origin :tokens tokens :referrer referrer
                                  :source (coerce source 'simple-string)
                                  :positions positions
                                  :owner owner :media media)))
      (setf (stylesheet-rules sheet)
            (with-sheet-source (sheet)
              (parse-rule-list sheet tokens 0 (length tokens) nil nil)))
      sheet)))

(defun parse-declaration-list (source)
  "The declarations of a style attribute's text."
  (multiple-value-bind (tokens positions) (tokenize source :positions t)
    (let ((*decl-tokens* tokens)
          (*decl-source* (coerce source 'simple-string))
          (*decl-positions* positions))
      (values (parse-block-contents nil tokens 0 (length tokens) nil)))))
