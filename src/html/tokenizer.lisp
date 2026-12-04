;;;; The HTML tokenizer (HTML Standard, 13.2.5 Tokenization).
;;;;
;;;; RUN-TOKENIZER is one loop over the states.  The states where pages spend
;;;; their bytes (data, RCDATA, RAWTEXT, script data, attribute values) scan
;;;; ahead and hand over whole runs of the input string; character
;;;; references and the end tags of RCDATA, RAWTEXT and script data are
;;;; recognized by looking ahead instead of by states of their own.

(defpackage :clairn/html/tokenizer
  (:use :cl :clairn/util)
  (:import-from :clairn/dom #:node #:doctype #:element-namespace #:intern-name #:make-attr
                #:attr-name)
  (:import-from :clairn/html/entities #:*entity-data* #:*legacy-entity-data*)
  (:import-from :clairn/html/parser #:chars #:to-chars #:sbuf #:sbuf-push #:sbuf-clear #:sbuf-equal
                #:sbuf-append #:sbuf-string #:token-type #:token-name #:token-attributes
                #:token-self-closing #:token-data #:token-start #:token-end #:token-public-id
                #:token-system-id #:token-force-quirks #:parser #:%make-parser #:parser-input
                #:parser-pos #:parser-end #:parser-state #:parser-handler #:parser-token
                #:parser-last-start-tag #:parser-name-buf #:parser-value-buf #:parser-temp-buf
                #:parser-ref1 #:parser-ref2 #:parser-tag-end-p #:parser-tag-name
                #:parser-tag-attributes #:parser-tag-self-closing #:parser-attr-pending
                #:parser-doctype-named #:parser-doctype-public #:parser-doctype-system
                #:parser-doctype-quirks #:parser-open #:parser-context #:preprocess-input
                #:parser-tail #:parser-pause)
  (:export #:lookup-entity #:st #:tokenizer-state #:*replacement-string* #:run-tokenizer
           #:make-tokenizer))
(in-package :clairn/html/tokenizer)

;;; ---- named character references

(defvar *entity-names* nil "Sorted vector of the names (without & and ;).")
(defvar *entity-values* nil "The replacement string of each name.")
(defvar *legacy-entity-names* nil "Sorted vector of the names valid without ;.")
(defvar *legacy-entity-values* nil)
(defvar *legacy-entity-max-length* 0)

(defun load-entities ()
  (let ((names '()) (values '()))
    (dolist (entry (split-ascii-whitespace *entity-data*))
      (let* ((colon (position #\: entry))
             (comma (position #\, entry :start colon))
             (first (parse-integer entry :start (1+ colon) :end comma :radix 16)))
        (push (to-chars (subseq entry 0 colon)) names)
        (push (if comma
                  (let ((s (make-string 2)))
                    (setf (schar s 0) (code-char first)
                          (schar s 1) (code-char (parse-integer entry :start (1+ comma) :radix 16)))
                    s)
                  (make-string 1 :initial-element (code-char first)))
              values)))
    (setf *entity-values* (coerce (nreverse values) 'simple-vector)
          *entity-names* (coerce (nreverse names) 'simple-vector))
    (let ((legacy (mapcar #'to-chars (split-ascii-whitespace *legacy-entity-data*))))
      (setf *legacy-entity-max-length* (reduce #'max legacy :key #'length)
            *legacy-entity-values*
            (coerce (mapcar (lambda (name)
                              (svref *entity-values*
                                     (search-names *entity-names* name 0 (length name))))
                            legacy)
                    'simple-vector)
            *legacy-entity-names* (coerce legacy 'simple-vector)))))

(defun search-names (names string start end)
  "Index in the sorted vector NAMES of the name equal to STRING from START
to END, or NIL."
  (declare (simple-vector names) (type chars string) (fixnum start end))
  (let ((low 0) (high (length names)) (n (- end start)))
    (declare (fixnum low high n))
    (loop
      (when (>= low high) (return nil))
      (let* ((mid (ash (+ low high) -1))
             (name (svref names mid))
             (m (length name))
             (order 0))
        (declare (fixnum mid m order) (type chars name))
        ;; compare STRING[start,end) with NAME
        (let ((i 0))
          (declare (fixnum i))
          (loop
            (cond ((= i n) (setf order (if (= i m) 0 -1)) (return))
                  ((= i m) (setf order 1) (return))
                  (t (let ((a (char-code (schar string (+ start i))))
                           (b (char-code (schar name i))))
                       (cond ((< a b) (setf order -1) (return))
                             ((> a b) (setf order 1) (return))
                             (t (incf i))))))))
        (cond ((zerop order) (return mid))
              ((minusp order) (setf high mid))
              (t (setf low (1+ mid))))))))

(defun lookup-entity (name)
  "The characters (a string of one or two) that the named character
reference &NAME; stands for, or NIL."
  (unless *entity-names* (load-entities))
  (let* ((name (to-chars name))
         (index (search-names *entity-names* name 0 (length name))))
    (and index (svref *entity-values* index))))

(defun numeric-reference-char (code)
  (declare (fixnum code))
  (cond ((or (zerop code) (> code #x10FFFF) (<= #xD800 code #xDFFF))
         (code-char #xFFFD))
        ((<= #x80 code #x9F)
         (code-char (svref #(#x20AC #x81 #x201A #x0192 #x201E #x2026 #x2020 #x2021
                             #x02C6 #x2030 #x0160 #x2039 #x0152 #x8D #x017D #x8F
                             #x90 #x2018 #x2019 #x201C #x201D #x2022 #x2013 #x2014
                             #x02DC #x2122 #x0161 #x203A #x0153 #x9D #x017E #x0178)
                           (- code #x80))))
        (t (code-char code))))

(defun consume-char-ref (input pos end in-attribute)
  "Read a character reference; POS is just after the \"&\".  Returns the
position after it and its one or two characters, or NIL when there is no
reference here (the \"&\" is then an ordinary character)."
  (declare (type chars input) (fixnum pos end))
  (when (>= pos end) (return-from consume-char-ref nil))
  (let ((c (schar input pos)))
    (cond
      ((char= c #\#)
       (let* ((i (1+ pos))
              (hex (and (< i end)
                        (let ((x (schar input i))) (or (char= x #\x) (char= x #\X)))))
              (code 0))
         (declare (fixnum i code))
         (when hex (incf i))
         (let ((start i))
           (loop
             (when (>= i end) (return))
             (let* ((ch (schar input i))
                    (d (if hex
                           (hex-digit-value ch)
                           (and (ascii-digit-p ch) (- (char-code ch) 48)))))
               (unless d (return))
               (when (< code #x110000)
                 (setf code (+ (* code (if hex 16 10)) (the fixnum d))))
               (incf i)))
           (cond ((= i start) nil)
                 (t (when (and (< i end) (char= (schar input i) #\;)) (incf i))
                    (values i (numeric-reference-char code) nil))))))
      ((ascii-alphanumeric-p c)
       (unless *entity-names* (load-entities))
       (let ((e pos))
         (declare (fixnum e))
         (loop while (and (< e end) (ascii-alphanumeric-p (schar input e)))
               do (incf e))
         (let ((index (and (< e end) (char= (schar input e) #\;)
                           (search-names *entity-names* input pos e))))
           (if index
               (let ((value (svref *entity-values* index)))
                 (declare (type chars value))
                 (values (1+ e) (schar value 0)
                         (if (= (length value) 2) (schar value 1) nil)))
               ;; the longest name that matches without ";"
               (let ((len (min (- e pos) (the fixnum *legacy-entity-max-length*))))
                 (declare (fixnum len))
                 (loop
                   (when (< len 2) (return nil))
                   (let ((index (search-names *legacy-entity-names* input pos (+ pos len))))
                     (when index
                       (let ((next (+ pos len)))
                         (when (and in-attribute (< next end)
                                    (let ((ch (schar input next)))
                                      (or (char= ch #\=) (ascii-alphanumeric-p ch))))
                           (return nil))
                         (let ((value (svref *legacy-entity-values* index)))
                           (declare (type chars value))
                           (return (values next (schar value 0)
                                           (if (= (length value) 2) (schar value 1) nil)))))))
                   (decf len)))))))
      (t nil))))

;;; ---- states

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *tokenizer-states*
    '(:data :tag-open :tag-name :before-attribute-name :attribute-name
      :after-attribute-name :before-attribute-value
      :attribute-value-double-quoted :attribute-value-single-quoted
      :attribute-value-unquoted :after-attribute-value-quoted
      :end-tag-open :self-closing-start-tag
      :rcdata :rawtext :script-data :plaintext
      :script-data-escape-start :script-data-escape-start-dash
      :script-data-escaped :script-data-escaped-dash :script-data-escaped-dash-dash
      :script-data-escaped-less-than-sign
      :script-data-double-escape-start :script-data-double-escaped
      :script-data-double-escaped-dash :script-data-double-escaped-dash-dash
      :script-data-double-escaped-less-than-sign :script-data-double-escape-end
      :bogus-comment :markup-declaration-open
      :comment-start :comment-start-dash :comment :comment-less-than-sign
      :comment-less-than-sign-bang :comment-less-than-sign-bang-dash
      :comment-less-than-sign-bang-dash-dash :comment-end-dash :comment-end
      :comment-end-bang
      :doctype :before-doctype-name :doctype-name :after-doctype-name
      :after-doctype-public-keyword :before-doctype-public-identifier
      :doctype-public-identifier-double-quoted :doctype-public-identifier-single-quoted
      :after-doctype-public-identifier :between-doctype-public-and-system-identifiers
      :after-doctype-system-keyword :before-doctype-system-identifier
      :doctype-system-identifier-double-quoted :doctype-system-identifier-single-quoted
      :after-doctype-system-identifier :bogus-doctype
      :cdata-section))

  (defun state-number (name)
    (or (position name *tokenizer-states*)
        (error "No tokenizer state ~S" name)))

  (defun code-case-keys (keys)
    (flet ((one (key)
             (cond ((eq key :eof) (list -1))
                   ((eq key :ws) (list 9 10 12 32))
                   ((characterp key) (list (char-code key)))
                   ((integerp key) (list key))
                   (t (error "Bad key ~S" key)))))
      (cond ((member keys '(t otherwise)) t)
            ((listp keys) (loop for key in keys append (one key)))
            (t (one keys))))))

(defmacro st (name)
  (state-number name))

(defmacro state-case (form &body clauses)
  `(case ,form
     ,@(mapcar (lambda (clause)
                 (cons (list (state-number (car clause))) (cdr clause)))
               clauses)))

(defmacro code-case (form &body clauses)
  "CASE on a character code; the keys are characters, codes, :EOF (-1) or
:WS (tab, LF, FF, space)."
  `(case ,form
     ,@(mapcar (lambda (clause)
                 (cons (code-case-keys (car clause)) (cdr clause)))
               clauses)))

(defun tokenizer-state (parser)
  "The state of the tokenizer of PARSER as a keyword; SETF-able."
  (nth (parser-state parser) *tokenizer-states*))

(defun (setf tokenizer-state) (name parser)
  (setf (parser-state parser) (state-number name))
  name)

(defvar *replacement-string* (make-string 1 :initial-element (code-char #xFFFD)))
(defvar *less-than-string* (to-chars "<"))
(defvar *less-than-solidus-string* (to-chars "</"))
(defvar *less-than-bang-string* (to-chars "<!"))
(defvar *cdata-string* (to-chars "[CDATA["))

;;; ---- emitting tokens

(defun emit-chars (p string start end)
  (declare (type parser p) (simple-string string) (fixnum start end))
  (let ((tok (parser-token p)))
    (setf (token-type tok) :characters
          (token-data tok) string
          (token-start tok) start
          (token-end tok) end)
    (funcall (the function (parser-handler p)) p tok)))

(defun emit-null (p)
  (let ((tok (parser-token p)))
    (setf (token-type tok) :null)
    (funcall (the function (parser-handler p)) p tok)))

(defun emit-eof (p)
  (let ((tok (parser-token p)))
    (setf (token-type tok) :eof)
    (funcall (the function (parser-handler p)) p tok)))

(defun begin-tag (p end-p)
  (setf (parser-tag-end-p p) end-p
        (parser-tag-name p) nil
        (parser-tag-attributes p) '()
        (parser-tag-self-closing p) nil
        (parser-attr-pending p) nil)
  (sbuf-clear (parser-name-buf p)))

(defun finish-attribute (p)
  "Add the attribute in the buffers to the tag, unless it is a duplicate."
  (when (parser-attr-pending p)
    (setf (parser-attr-pending p) nil)
    (unless (parser-tag-end-p p)
      (let* ((a (make-attr (sbuf-string (parser-name-buf p))
                           (sbuf-string (parser-value-buf p))))
             (name (attr-name a)))
        (unless (dolist (other (parser-tag-attributes p) nil)
                  (when (eq (attr-name other) name) (return t)))
          (push a (parser-tag-attributes p)))))))

(defun begin-attribute (p)
  (finish-attribute p)
  (sbuf-clear (parser-name-buf p))
  (sbuf-clear (parser-value-buf p))
  (setf (parser-attr-pending p) t))

(defun emit-tag (p)
  (finish-attribute p)
  (let ((tok (parser-token p))
        (name (parser-tag-name p)))
    (cond ((parser-tag-end-p p)
           (setf (token-type tok) :end-tag
                 (token-attributes tok) '()
                 (token-self-closing tok) nil))
          (t
           (setf (token-type tok) :start-tag
                 (token-attributes tok) (nreverse (parser-tag-attributes p))
                 (token-self-closing tok) (parser-tag-self-closing p)
                 (parser-last-start-tag p) name)))
    (setf (parser-tag-attributes p) '()
          (token-name tok) name)
    (funcall (the function (parser-handler p)) p tok)))

(defun emit-comment (p)
  (let ((tok (parser-token p)))
    (setf (token-type tok) :comment
          (token-data tok) (sbuf-string (parser-value-buf p)))
    (funcall (the function (parser-handler p)) p tok)))

(defun begin-doctype (p)
  (setf (parser-doctype-named p) nil
        (parser-doctype-public p) nil
        (parser-doctype-system p) nil
        (parser-doctype-quirks p) nil)
  (sbuf-clear (parser-name-buf p)))

(defun emit-doctype (p)
  (let ((tok (parser-token p)))
    (setf (token-type tok) :doctype
          (token-name tok) (and (parser-doctype-named p) (sbuf-string (parser-name-buf p)))
          (token-public-id tok) (parser-doctype-public p)
          (token-system-id tok) (parser-doctype-system p)
          (token-force-quirks tok) (parser-doctype-quirks p))
    (funcall (the function (parser-handler p)) p tok)))

;;; ---- helpers

;;; With PARSER-TAIL, the input that can be read now may end inside a
;;; character reference, an end tag or a keyword that more input
;;; (document.write) completes: these say so, and the tokenizer then waits
;;; before it (HTML: the tokenizer waits at the insertion point).

(defun char-ref-cut-p (input pos end)
  "True when the character reference after the \"&\" (at POS - 1) may go
on past END."
  (declare (type chars input) (fixnum pos end))
  (when (and (< pos end) (char= (schar input pos) #\#))
    (incf pos)
    (when (and (< pos end) (member (schar input pos) (quote (#\x #\X)))) (incf pos)))
  (loop (cond ((>= pos end) (return t))
              ((ascii-alphanumeric-p (schar input pos)) (incf pos))
              (t (return nil)))))

(defun end-tag-cut-p (input pos end name)
  "True when the input from POS (at \"<\") ends inside \"</NAME\" and the
character after it."
  (declare (type chars input) (fixnum pos end))
  (and name
       (let ((n (length name)))
         (and (<= end (+ pos 2 n))
              (loop for i from pos below end
                    for k from -2
                    always (char= (ascii-downcase-char (schar input i))
                                  (case k (-2 #\<) (-1 #\/) (t (schar name k)))))))))

(defun input-prefix-cut-p (input pos end prefix ignore-case)
  "True when the input from POS ends inside PREFIX."
  (declare (type chars input) (fixnum pos end) (simple-string prefix))
  (and (< (- end pos) (length prefix))
       (loop for i from pos below end
             for k from 0
             always (let ((c (schar input i)))
                      (char= (if ignore-case (ascii-downcase-char c) c) (schar prefix k))))))

(defun match-end-tag (input pos end name)
  "INPUT has \"</\" at POS.  When the appropriate end tag (the one named
NAME, the last start tag) follows, the position after its name."
  (declare (type chars input) (fixnum pos end))
  (and name
       (let* ((name name)
              (n (length name))
              (i (+ pos 2))
              (e (+ i n)))
         (declare (simple-string name) (fixnum n i e))
         (and (< e end)
              (dotimes (k n t)
                (unless (char= (ascii-downcase-char (schar input (+ i k))) (schar name k))
                  (return nil)))
              (let ((c (schar input e)))
                (or (char= c #\>) (char= c #\/) (char= c #\Space) (char= c #\Newline)
                    (char= c #\Tab) (char= c #\Page)))
              e))))

(defun input-prefix-p (input pos end prefix ignore-case)
  (declare (type chars input) (fixnum pos end) (simple-string prefix))
  (and (<= (+ pos (length prefix)) end)
       (dotimes (i (length prefix) t)
         (let ((c (schar input (+ pos i))))
           (unless (char= (if ignore-case (ascii-downcase-char c) c) (schar prefix i))
             (return nil))))))

(defun cdata-allowed-p (p)
  "True when <![CDATA[ starts a CDATA section: the adjusted current node is
not an HTML element."
  (let* ((open (parser-open p))
         (node (if (and (parser-context p) open (null (cdr open)))
                   (parser-context p)
                   (car open))))
    (and node (not (eq (element-namespace node) :html)))))

;;; ---- the tokenizer

(defun run-tokenizer (p)
  "Tokenize the input of P from its position to the end, calling the
handler with each token; the last one is the :EOF token.  With PARSER-TAIL,
it stops before the tail, without the :EOF token; and after a tag when the
handler set PARSER-PAUSE."
  (declare (type parser p))
  (let ((input (parser-input p))
        (pos (parser-pos p))
        (end (- (parser-end p) (or (parser-tail p) 0)))
        (state (parser-state p))
        (name-buf (parser-name-buf p))
        (value-buf (parser-value-buf p))
        (temp-buf (parser-temp-buf p)))
    (declare (type chars input) (type fixnum pos end state)
             (type sbuf name-buf value-buf temp-buf))
    (macrolet ((sync ()
                 `(setf (parser-pos p) pos (parser-state p) state))
               (reload ()
                 `(setf input (parser-input p) pos (parser-pos p)
                        end (- (parser-end p) (or (parser-tail p) 0))
                        state (parser-state p)))
               (suspend ()
                 ;; the end of what can be read now (PARSER-TAIL): the
                 ;; tokenizer goes on from here (the token begun is in the
                 ;; buffers of P) when the input has more
                 `(progn (sync) (return-from tokenize)))
               (wait-if (test)
                 ;; (see CHAR-REF-CUT-P)
                 `(when (and (parser-tail p) ,test) (suspend)))
               (go-to (name) `(setf state (st ,name)))
               (next-code ()
                 `(cond ((< pos end)
                         (prog1 (char-code (schar input pos)) (incf pos)))
                        ((parser-tail p) (suspend))
                        (t -1)))
               (reconsume-in (name)
                 ;; the code just read is in C
                 `(progn (unless (= c -1) (decf pos)) (setf state (st ,name))))
               (emit-text (string start end)
                 `(progn (sync) (emit-chars p ,string ,start ,end) (reload)))
               (emit-string (string)
                 `(let ((s ,string)) (emit-text s 0 (length s))))
               (emit-current ()
                 ;; the character just consumed
                 `(emit-text input (1- pos) pos))
               (emit-replacement ()
                 `(emit-string *replacement-string*))
               (finish-tag (&optional self-closing)
                 `(progn ,@(when self-closing '((setf (parser-tag-self-closing p) t)))
                         (go-to :data) (sync) (emit-tag p) (reload)
                         (when (parser-pause p)
                           (setf (parser-pause p) nil)
                           (return-from tokenize))))
               (finish-comment ()
                 `(progn (go-to :data) (sync) (emit-comment p) (reload)))
               (finish-doctype (&optional quirks)
                 `(progn ,@(when quirks '((setf (parser-doctype-quirks p) t)))
                         (go-to :data) (sync) (emit-doctype p) (reload)))
               (eof ()
                 `(progn (when (parser-tail p) (suspend))
                         (sync) (emit-eof p) (return-from tokenize)))
               (set-tag-name ()
                 `(setf (parser-tag-name p) (intern-name (sbuf-string name-buf))))
               (set-public-id ()
                 `(setf (parser-doctype-public p) (sbuf-string value-buf)))
               (set-system-id ()
                 `(setf (parser-doctype-system p) (sbuf-string value-buf)))
               (scan-until (&rest chars)
                 ;; move POS to the next of CHARS (or the end)
                 `(loop
                    (when (>= pos end) (return))
                    (let ((ch (schar input pos)))
                      (when (or ,@(mapcar (lambda (c) `(char= ch ,c)) chars))
                        (return)))
                    (incf pos)))
               (text-char-ref ()
                 ;; POS is at the "&"
                 `(progn
                   (wait-if (char-ref-cut-p input (1+ pos) end))
                   (multiple-value-bind (next c1 c2) (consume-char-ref input (1+ pos) end nil)
                    (cond ((null next)
                           (incf pos)
                           (emit-current))
                          (c2
                           (setf pos next)
                           (let ((s (parser-ref2 p)))
                             (setf (schar s 0) c1 (schar s 1) c2)
                             (emit-text s 0 2)))
                          (t
                           (setf pos next)
                           (let ((s (parser-ref1 p)))
                             (setf (schar s 0) c1)
                             (emit-text s 0 1)))))))
               (attribute-char-ref ()
                 ;; POS is after the "&"
                 `(multiple-value-bind (next c1 c2)
                      (progn (when (and (parser-tail p) (char-ref-cut-p input pos end))
                               (decf pos)
                               (suspend))
                             (consume-char-ref input pos end t))
                    (cond ((null next) (sbuf-push value-buf #\&))
                          (t (setf pos next)
                             (sbuf-push value-buf c1)
                             (when c2 (sbuf-push value-buf c2))))))
               (end-tag-here (e)
                 ;; an appropriate end tag: its name ends at E
                 `(progn (begin-tag p t)
                         (setf (parser-tag-name p) (parser-last-start-tag p)
                               pos ,e)
                         (go-to :before-attribute-name)))
               (quoted-attribute-value (quote)
                 `(let ((start pos))
                    (scan-until ,quote #\& (code-char 0))
                    (when (> pos start) (sbuf-append value-buf input start pos))
                    (let ((c (next-code)))
                      (declare (fixnum c))
                      (code-case c
                        (,quote (go-to :after-attribute-value-quoted))
                        (#\& (attribute-char-ref))
                        (0 (sbuf-push value-buf (code-char #xFFFD)))
                        (:eof (eof))))))
               (quoted-identifier (quote setter after)
                 `(let ((c (next-code)))
                    (declare (fixnum c))
                    (code-case c
                      (,quote (,setter) (go-to ,after))
                      (0 (sbuf-push value-buf (code-char #xFFFD)))
                      (#\> (,setter) (finish-doctype t))
                      (:eof (,setter) (finish-doctype t) (eof))
                      (t (sbuf-push value-buf (code-char c)))))))
      (block tokenize
       (loop
        (state-case state
          (:data
           (let ((start pos))
             (scan-until #\< #\& (code-char 0))
             (cond ((> pos start) (emit-text input start pos))
                   ((>= pos end) (eof))
                   (t (let ((ch (schar input pos)))
                        (cond ((char= ch #\<) (incf pos) (go-to :tag-open))
                              ((char= ch #\&) (text-char-ref))
                              (t (incf pos) (sync) (emit-null p) (reload))))))))

          (:tag-open
           (let ((c (next-code)))
             (declare (fixnum c))
             (cond ((or (<= 97 c 122) (<= 65 c 90))
                    (begin-tag p nil)
                    (reconsume-in :tag-name))
                   ((= c 47) (go-to :end-tag-open))
                   ((= c 33) (go-to :markup-declaration-open))
                   ((= c 63)
                    (sbuf-clear value-buf)
                    (reconsume-in :bogus-comment))
                   ((= c -1)
                    (emit-string *less-than-string*)
                    (eof))
                   (t (reconsume-in :data)
                      (emit-string *less-than-string*)))))

          (:tag-name
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws (set-tag-name) (go-to :before-attribute-name))
               (#\/ (set-tag-name) (go-to :self-closing-start-tag))
               (#\> (set-tag-name) (finish-tag))
               (0 (sbuf-push name-buf (code-char #xFFFD)))
               (:eof (eof))
               (t (sbuf-push name-buf (code-char (if (<= 65 c 90) (+ c 32) c)))))))

          (:before-attribute-name
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               ((#\/ #\> :eof) (reconsume-in :after-attribute-name))
               (#\= (begin-attribute p)
                    (sbuf-push name-buf #\=)
                    (go-to :attribute-name))
               (t (begin-attribute p)
                  (reconsume-in :attribute-name)))))

          (:attribute-name
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               ((:ws #\/ #\> :eof) (reconsume-in :after-attribute-name))
               (#\= (go-to :before-attribute-value))
               (0 (sbuf-push name-buf (code-char #xFFFD)))
               (t (sbuf-push name-buf (code-char (if (<= 65 c 90) (+ c 32) c)))))))

          (:after-attribute-name
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               (#\/ (go-to :self-closing-start-tag))
               (#\= (go-to :before-attribute-value))
               (#\> (finish-tag))
               (:eof (eof))
               (t (begin-attribute p)
                  (reconsume-in :attribute-name)))))

          (:before-attribute-value
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               (#\" (go-to :attribute-value-double-quoted))
               (#\' (go-to :attribute-value-single-quoted))
               (#\> (finish-tag))
               (t (reconsume-in :attribute-value-unquoted)))))

          (:attribute-value-double-quoted (quoted-attribute-value #\"))
          (:attribute-value-single-quoted (quoted-attribute-value #\'))

          (:attribute-value-unquoted
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws (go-to :before-attribute-name))
               (#\& (attribute-char-ref))
               (#\> (finish-tag))
               (0 (sbuf-push value-buf (code-char #xFFFD)))
               (:eof (eof))
               (t (sbuf-push value-buf (code-char c))))))

          (:after-attribute-value-quoted
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws (go-to :before-attribute-name))
               (#\/ (go-to :self-closing-start-tag))
               (#\> (finish-tag))
               (:eof (eof))
               (t (reconsume-in :before-attribute-name)))))

          (:end-tag-open
           (let ((c (next-code)))
             (declare (fixnum c))
             (cond ((or (<= 97 c 122) (<= 65 c 90))
                    (begin-tag p t)
                    (reconsume-in :tag-name))
                   ((= c 62) (go-to :data))
                   ((= c -1)
                    (emit-string *less-than-solidus-string*)
                    (eof))
                   (t (sbuf-clear value-buf)
                      (reconsume-in :bogus-comment)))))

          (:self-closing-start-tag
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\> (finish-tag t))
               (:eof (eof))
               (t (reconsume-in :before-attribute-name)))))

          (:rcdata
           (let ((start pos))
             (scan-until #\< #\& (code-char 0))
             (cond ((> pos start) (emit-text input start pos))
                   ((>= pos end) (eof))
                   (t (let ((ch (schar input pos)))
                        (cond ((char= ch #\&) (text-char-ref))
                              ((char= ch #\<)
                               (let ((e (progn (wait-if (end-tag-cut-p input pos end (parser-last-start-tag p)))
                                              (match-end-tag input pos end (parser-last-start-tag p)))))
                                 (cond (e (end-tag-here e))
                                       (t (incf pos) (emit-current)))))
                              (t (incf pos) (emit-replacement))))))))

          (:rawtext
           (let ((start pos))
             (scan-until #\< (code-char 0))
             (cond ((> pos start) (emit-text input start pos))
                   ((>= pos end) (eof))
                   (t (let ((ch (schar input pos)))
                        (cond ((char= ch #\<)
                               (let ((e (progn (wait-if (end-tag-cut-p input pos end (parser-last-start-tag p)))
                                              (match-end-tag input pos end (parser-last-start-tag p)))))
                                 (cond (e (end-tag-here e))
                                       (t (incf pos) (emit-current)))))
                              (t (incf pos) (emit-replacement))))))))

          (:script-data
           (let ((start pos))
             ;; stop at U+0000 and at "<" before "/" or "!"
             (loop
               (when (>= pos end) (return))
               (let ((ch (schar input pos)))
                 (when (or (char= ch (code-char 0))
                           (and (char= ch #\<)
                                (< (1+ pos) end)
                                (let ((next (schar input (1+ pos))))
                                  (or (char= next #\/) (char= next #\!))))
                           ;; (a "<" that more input may complete)
                           (and (char= ch #\<) (= (1+ pos) end) (parser-tail p)))
                   (return)))
               (incf pos))
             (cond ((> pos start) (emit-text input start pos))
                   ((>= pos end) (eof))
                   (t (let ((ch (schar input pos)))
                        (cond ((char= ch (code-char 0)) (incf pos) (emit-replacement))
                              ((= (1+ pos) end) (suspend))
                              ((char= (schar input (1+ pos)) #\!)
                               (incf pos 2)
                               (go-to :script-data-escape-start)
                               (emit-string *less-than-bang-string*))
                              (t
                               (let ((e (progn (wait-if (end-tag-cut-p input pos end (parser-last-start-tag p)))
                                              (match-end-tag input pos end (parser-last-start-tag p)))))
                                 (cond (e (end-tag-here e))
                                       (t (incf pos) (emit-current)))))))))))

          (:plaintext
           (let ((start pos))
             (scan-until (code-char 0))
             (cond ((> pos start) (emit-text input start pos))
                   ((>= pos end) (eof))
                   (t (incf pos) (emit-replacement)))))

          (:script-data-escape-start
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :script-data-escape-start-dash) (emit-current))
               (t (reconsume-in :script-data)))))

          (:script-data-escape-start-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :script-data-escaped-dash-dash) (emit-current))
               (t (reconsume-in :script-data)))))

          (:script-data-escaped
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :script-data-escaped-dash) (emit-current))
               (#\< (go-to :script-data-escaped-less-than-sign))
               (0 (emit-replacement))
               (:eof (eof))
               (t (emit-current)))))

          (:script-data-escaped-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :script-data-escaped-dash-dash) (emit-current))
               (#\< (go-to :script-data-escaped-less-than-sign))
               (0 (go-to :script-data-escaped) (emit-replacement))
               (:eof (eof))
               (t (go-to :script-data-escaped) (emit-current)))))

          (:script-data-escaped-dash-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (emit-current))
               (#\< (go-to :script-data-escaped-less-than-sign))
               (#\> (go-to :script-data) (emit-current))
               (0 (go-to :script-data-escaped) (emit-replacement))
               (:eof (eof))
               (t (go-to :script-data-escaped) (emit-current)))))

          (:script-data-escaped-less-than-sign
           ;; the "<" is at POS - 1 and has not been emitted
           (let ((c (next-code)))
             (declare (fixnum c))
             (cond ((= c 47)
                    (when (and (parser-tail p)
                               (end-tag-cut-p input (- pos 2) end (parser-last-start-tag p)))
                      (decf pos 2)
                      (go-to :script-data-escaped)
                      (suspend))
                    (let ((e (match-end-tag input (- pos 2) end (parser-last-start-tag p))))
                      (cond (e (end-tag-here e))
                            (t (decf pos)
                               (go-to :script-data-escaped)
                               (emit-string *less-than-string*)))))
                   ((or (<= 97 c 122) (<= 65 c 90))
                    (sbuf-clear temp-buf)
                    (reconsume-in :script-data-double-escape-start)
                    (emit-string *less-than-string*))
                   (t (reconsume-in :script-data-escaped)
                      (emit-string *less-than-string*)))))

          (:script-data-double-escape-start
           (let ((c (next-code)))
             (declare (fixnum c))
             (cond ((or (= c 9) (= c 10) (= c 12) (= c 32) (= c 47) (= c 62))
                    (if (sbuf-equal temp-buf "script")
                        (go-to :script-data-double-escaped)
                        (go-to :script-data-escaped))
                    (emit-current))
                   ((or (<= 97 c 122) (<= 65 c 90))
                    (sbuf-push temp-buf (code-char (if (<= 65 c 90) (+ c 32) c)))
                    (emit-current))
                   (t (reconsume-in :script-data-escaped)))))

          (:script-data-double-escaped
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :script-data-double-escaped-dash) (emit-current))
               (#\< (go-to :script-data-double-escaped-less-than-sign) (emit-current))
               (0 (emit-replacement))
               (:eof (eof))
               (t (emit-current)))))

          (:script-data-double-escaped-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :script-data-double-escaped-dash-dash) (emit-current))
               (#\< (go-to :script-data-double-escaped-less-than-sign) (emit-current))
               (0 (go-to :script-data-double-escaped) (emit-replacement))
               (:eof (eof))
               (t (go-to :script-data-double-escaped) (emit-current)))))

          (:script-data-double-escaped-dash-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (emit-current))
               (#\< (go-to :script-data-double-escaped-less-than-sign) (emit-current))
               (#\> (go-to :script-data) (emit-current))
               (0 (go-to :script-data-double-escaped) (emit-replacement))
               (:eof (eof))
               (t (go-to :script-data-double-escaped) (emit-current)))))

          (:script-data-double-escaped-less-than-sign
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\/ (sbuf-clear temp-buf)
                    (go-to :script-data-double-escape-end)
                    (emit-current))
               (t (reconsume-in :script-data-double-escaped)))))

          (:script-data-double-escape-end
           (let ((c (next-code)))
             (declare (fixnum c))
             (cond ((or (= c 9) (= c 10) (= c 12) (= c 32) (= c 47) (= c 62))
                    (if (sbuf-equal temp-buf "script")
                        (go-to :script-data-escaped)
                        (go-to :script-data-double-escaped))
                    (emit-current))
                   ((or (<= 97 c 122) (<= 65 c 90))
                    (sbuf-push temp-buf (code-char (if (<= 65 c 90) (+ c 32) c)))
                    (emit-current))
                   (t (reconsume-in :script-data-double-escaped)))))

          (:bogus-comment
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\> (finish-comment))
               (:eof (finish-comment) (eof))
               (0 (sbuf-push value-buf (code-char #xFFFD)))
               (t (sbuf-push value-buf (code-char c))))))

          (:markup-declaration-open
           (wait-if (or (input-prefix-cut-p input pos end "--" nil)
                        (input-prefix-cut-p input pos end "doctype" t)
                        (input-prefix-cut-p input pos end "[CDATA[" nil)))
           (cond ((input-prefix-p input pos end "--" nil)
                  (incf pos 2)
                  (sbuf-clear value-buf)
                  (go-to :comment-start))
                 ((input-prefix-p input pos end "doctype" t)
                  (incf pos 7)
                  (go-to :doctype))
                 ((input-prefix-p input pos end "[CDATA[" nil)
                  (incf pos 7)
                  (cond ((cdata-allowed-p p) (go-to :cdata-section))
                        (t (sbuf-clear value-buf)
                           (sbuf-append value-buf *cdata-string* 0 7)
                           (go-to :bogus-comment))))
                 (t (sbuf-clear value-buf)
                    (go-to :bogus-comment))))

          (:comment-start
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :comment-start-dash))
               (#\> (finish-comment))
               (t (reconsume-in :comment)))))

          (:comment-start-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :comment-end))
               (#\> (finish-comment))
               (:eof (finish-comment) (eof))
               (t (sbuf-push value-buf #\-)
                  (reconsume-in :comment)))))

          (:comment
           (let ((start pos))
             (scan-until #\< #\- (code-char 0))
             (when (> pos start) (sbuf-append value-buf input start pos))
             (let ((c (next-code)))
               (declare (fixnum c))
               (code-case c
                 (#\< (sbuf-push value-buf #\<)
                      (go-to :comment-less-than-sign))
                 (#\- (go-to :comment-end-dash))
                 (0 (sbuf-push value-buf (code-char #xFFFD)))
                 (:eof (finish-comment) (eof))))))

          (:comment-less-than-sign
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\! (sbuf-push value-buf #\!)
                    (go-to :comment-less-than-sign-bang))
               (#\< (sbuf-push value-buf #\<))
               (t (reconsume-in :comment)))))

          (:comment-less-than-sign-bang
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :comment-less-than-sign-bang-dash))
               (t (reconsume-in :comment)))))

          (:comment-less-than-sign-bang-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :comment-less-than-sign-bang-dash-dash))
               (t (reconsume-in :comment-end-dash)))))

          (:comment-less-than-sign-bang-dash-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (reconsume-in :comment-end)))

          (:comment-end-dash
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (go-to :comment-end))
               (:eof (finish-comment) (eof))
               (t (sbuf-push value-buf #\-)
                  (reconsume-in :comment)))))

          (:comment-end
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\> (finish-comment))
               (#\! (go-to :comment-end-bang))
               (#\- (sbuf-push value-buf #\-))
               (:eof (finish-comment) (eof))
               (t (sbuf-push value-buf #\-)
                  (sbuf-push value-buf #\-)
                  (reconsume-in :comment)))))

          (:comment-end-bang
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\- (sbuf-push value-buf #\-)
                    (sbuf-push value-buf #\-)
                    (sbuf-push value-buf #\!)
                    (go-to :comment-end-dash))
               (#\> (finish-comment))
               (:eof (finish-comment) (eof))
               (t (sbuf-push value-buf #\-)
                  (sbuf-push value-buf #\-)
                  (sbuf-push value-buf #\!)
                  (reconsume-in :comment)))))

          (:doctype
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws (go-to :before-doctype-name))
               (:eof (begin-doctype p) (finish-doctype t) (eof))
               (t (reconsume-in :before-doctype-name)))))

          (:before-doctype-name
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               (#\> (begin-doctype p) (finish-doctype t))
               (:eof (begin-doctype p) (finish-doctype t) (eof))
               (t (begin-doctype p)
                  (setf (parser-doctype-named p) t)
                  (sbuf-push name-buf (cond ((= c 0) (code-char #xFFFD))
                                            ((<= 65 c 90) (code-char (+ c 32)))
                                            (t (code-char c))))
                  (go-to :doctype-name)))))

          (:doctype-name
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws (go-to :after-doctype-name))
               (#\> (finish-doctype))
               (0 (sbuf-push name-buf (code-char #xFFFD)))
               (:eof (finish-doctype t) (eof))
               (t (sbuf-push name-buf (code-char (if (<= 65 c 90) (+ c 32) c)))))))

          (:after-doctype-name
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               (#\> (finish-doctype))
               (:eof (finish-doctype t) (eof))
               (t (decf pos)
                  (wait-if (or (input-prefix-cut-p input pos end "public" t)
                               (input-prefix-cut-p input pos end "system" t)))
                  (cond ((input-prefix-p input pos end "public" t)
                         (incf pos 6)
                         (go-to :after-doctype-public-keyword))
                        ((input-prefix-p input pos end "system" t)
                         (incf pos 6)
                         (go-to :after-doctype-system-keyword))
                        (t (setf (parser-doctype-quirks p) t)
                           (go-to :bogus-doctype)))))))

          (:after-doctype-public-keyword
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws (go-to :before-doctype-public-identifier))
               (#\" (sbuf-clear value-buf) (go-to :doctype-public-identifier-double-quoted))
               (#\' (sbuf-clear value-buf) (go-to :doctype-public-identifier-single-quoted))
               (#\> (finish-doctype t))
               (:eof (finish-doctype t) (eof))
               (t (setf (parser-doctype-quirks p) t)
                  (reconsume-in :bogus-doctype)))))

          (:before-doctype-public-identifier
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               (#\" (sbuf-clear value-buf) (go-to :doctype-public-identifier-double-quoted))
               (#\' (sbuf-clear value-buf) (go-to :doctype-public-identifier-single-quoted))
               (#\> (finish-doctype t))
               (:eof (finish-doctype t) (eof))
               (t (setf (parser-doctype-quirks p) t)
                  (reconsume-in :bogus-doctype)))))

          (:doctype-public-identifier-double-quoted
           (quoted-identifier #\" set-public-id :after-doctype-public-identifier))
          (:doctype-public-identifier-single-quoted
           (quoted-identifier #\' set-public-id :after-doctype-public-identifier))

          (:after-doctype-public-identifier
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws (go-to :between-doctype-public-and-system-identifiers))
               (#\> (finish-doctype))
               (#\" (sbuf-clear value-buf) (go-to :doctype-system-identifier-double-quoted))
               (#\' (sbuf-clear value-buf) (go-to :doctype-system-identifier-single-quoted))
               (:eof (finish-doctype t) (eof))
               (t (setf (parser-doctype-quirks p) t)
                  (reconsume-in :bogus-doctype)))))

          (:between-doctype-public-and-system-identifiers
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               (#\> (finish-doctype))
               (#\" (sbuf-clear value-buf) (go-to :doctype-system-identifier-double-quoted))
               (#\' (sbuf-clear value-buf) (go-to :doctype-system-identifier-single-quoted))
               (:eof (finish-doctype t) (eof))
               (t (setf (parser-doctype-quirks p) t)
                  (reconsume-in :bogus-doctype)))))

          (:after-doctype-system-keyword
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws (go-to :before-doctype-system-identifier))
               (#\" (sbuf-clear value-buf) (go-to :doctype-system-identifier-double-quoted))
               (#\' (sbuf-clear value-buf) (go-to :doctype-system-identifier-single-quoted))
               (#\> (finish-doctype t))
               (:eof (finish-doctype t) (eof))
               (t (setf (parser-doctype-quirks p) t)
                  (reconsume-in :bogus-doctype)))))

          (:before-doctype-system-identifier
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               (#\" (sbuf-clear value-buf) (go-to :doctype-system-identifier-double-quoted))
               (#\' (sbuf-clear value-buf) (go-to :doctype-system-identifier-single-quoted))
               (#\> (finish-doctype t))
               (:eof (finish-doctype t) (eof))
               (t (setf (parser-doctype-quirks p) t)
                  (reconsume-in :bogus-doctype)))))

          (:doctype-system-identifier-double-quoted
           (quoted-identifier #\" set-system-id :after-doctype-system-identifier))
          (:doctype-system-identifier-single-quoted
           (quoted-identifier #\' set-system-id :after-doctype-system-identifier))

          (:after-doctype-system-identifier
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (:ws)
               (#\> (finish-doctype))
               (:eof (finish-doctype t) (eof))
               (t (reconsume-in :bogus-doctype)))))

          (:bogus-doctype
           (let ((c (next-code)))
             (declare (fixnum c))
             (code-case c
               (#\> (finish-doctype))
               (:eof (finish-doctype) (eof))
               (t))))

          (:cdata-section
           (let ((start pos))
             (scan-until #\] (code-char 0))
             (cond ((> pos start) (emit-text input start pos))
                   ((>= pos end) (eof))
                   ((char= (schar input pos) (code-char 0))
                    (incf pos) (sync) (emit-null p) (reload))
                   ((progn (wait-if (input-prefix-cut-p input pos end "]]>" nil))
                           (input-prefix-p input pos end "]]>" nil))
                    (incf pos 3)
                    (go-to :data))
                   (t (incf pos) (emit-current)))))))))
    p))

(defun make-tokenizer (string handler &key (state :data) last-start-tag)
  "A parser that only tokenizes STRING: RUN-TOKENIZER calls HANDLER with
the parser and each token (the token object is reused).  STATE is the
initial state, LAST-START-TAG the name of the start tag assumed before."
  (let ((input (preprocess-input string)))
    (%make-parser :input input :end (length input)
                  :state (state-number state)
                  :handler handler
                  :last-start-tag (and last-start-tag (intern-name last-start-tag)))))
