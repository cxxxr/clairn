;;;; The state shared by the tokenizer and the tree builder.
;;;;
;;;; One PARSER holds both: the tokenizer reads PARSER-INPUT from PARSER-POS
;;;; and hands each token to PARSER-HANDLER (the tree builder, or a function
;;;; of the caller when the tokenizer runs alone).

(defpackage :clairn/html/parser
  (:use :cl :clairn.util)
  (:import-from :clairn.dom #:document)
  (:export #:chars #:to-chars #:sbuf #:sbuf-str #:sbuf-len #:sbuf-push #:sbuf-clear #:sbuf-append
           #:sbuf-equal
           #:sbuf-string #:token #:token-type #:token-name #:token-attributes #:token-self-closing
           #:token-data #:token-start #:token-end #:token-public-id #:token-system-id
           #:token-force-quirks #:token-text #:parser #:%make-parser #:parser-input #:parser-pos
           #:parser-end #:parser-state #:parser-handler #:parser-token #:parser-last-start-tag
           #:parser-name-buf #:parser-value-buf #:parser-temp-buf #:parser-ref1 #:parser-ref2
           #:parser-tag-end-p #:parser-tag-name #:parser-tag-attributes #:parser-tag-self-closing
           #:parser-attr-pending #:parser-doctype-named #:parser-doctype-public
           #:parser-doctype-system #:parser-doctype-quirks #:parser-stopped #:parser-document
           #:parser-scripting #:parser-shadow-roots #:parser-script-hook #:parser-mode
           #:parser-original-mode #:parser-template-modes #:parser-open #:parser-formatting
           #:parser-head #:parser-form #:parser-context #:parser-frameset-ok
           #:parser-foster-parenting #:parser-ignore-lf #:parser-table-text #:parser-text-node
           #:parser-text-buf #:parser-text-loaded #:preprocess-input #:insert-input #:parser-tail #:parser-pause
           #:parser-write-mark
           #:parser-line-column))
(in-package :clairn/html/parser)

(deftype chars () '(simple-array character (*)))

(defun to-chars (string)
  "STRING as a (SIMPLE-ARRAY CHARACTER (*)); STRING itself if it is one."
  (if (typep string 'chars)
      string
      (let ((new (make-string (length string))))
        (replace new string)
        new)))

;;; ---- a growable string

(defstruct (sbuf (:constructor make-sbuf ()) (:copier nil))
  (str (make-string 64) :type chars)
  (len 0 :type fixnum))

(defun sbuf-grow (b min)
  (declare (type sbuf b) (fixnum min))
  (let* ((old (sbuf-str b))
         (new (make-string (max min (* 2 (length old))))))
    (replace new old :end2 (sbuf-len b))
    (setf (sbuf-str b) new)))

(declaim (inline sbuf-push sbuf-clear))

(defun sbuf-push (b c)
  (declare (type sbuf b) (character c))
  (let ((len (sbuf-len b)) (str (sbuf-str b)))
    (declare (fixnum len))
    (when (= len (length str))
      (setf str (sbuf-grow b (1+ len))))
    (setf (schar str len) c
          (sbuf-len b) (1+ len))
    c))

(defun sbuf-clear (b)
  (setf (sbuf-len b) 0))

(defun sbuf-append (b string start end)
  "Append the characters of STRING from START to END."
  (declare (type sbuf b) (simple-string string) (fixnum start end))
  (let* ((len (sbuf-len b))
         (new-len (+ len (- end start)))
         (str (sbuf-str b)))
    (declare (fixnum len new-len))
    (when (> new-len (length str))
      (setf str (sbuf-grow b new-len)))
    (if (typep string 'chars)
        (replace str (the chars string) :start1 len :start2 start :end2 end)
        (replace str string :start1 len :start2 start :end2 end))
    (setf (sbuf-len b) new-len)
    b))

(defun sbuf-string (b)
  (declare (type sbuf b))
  (if (zerop (sbuf-len b))
      ""
      (subseq (sbuf-str b) 0 (sbuf-len b))))

(defun sbuf-equal (b string)
  (declare (type sbuf b) (simple-string string))
  (and (= (sbuf-len b) (length string))
       (let ((str (sbuf-str b)))
         (dotimes (i (length string) t)
           (unless (char= (schar str i) (schar string i)) (return nil))))))

;;; ---- tokens

(defstruct (token (:constructor make-token ()) (:copier nil))
  ;; :characters (a run without U+0000), :null (one U+0000), :start-tag,
  ;; :end-tag, :comment, :doctype or :eof
  (type :eof)
  (name nil)                   ; tag name (interned) or DOCTYPE name (or NIL)
  (attributes '())             ; list of CLAIRN.DOM:ATTR, in source order
  (self-closing nil)
  ;; :characters -- the run is DATA from START to END (DATA is only valid
  ;; during the call of the handler); :comment -- DATA is the text
  (data "" :type simple-string)
  (start 0 :type fixnum)
  (end 0 :type fixnum)
  (public-id nil)              ; DOCTYPE: a string, or NIL when missing
  (system-id nil)
  (force-quirks nil))

(defun token-text (token)
  "The characters of a :characters or :null token as a fresh string."
  (if (eq (token-type token) :null)
      (string (code-char 0))
      (subseq (token-data token) (token-start token) (token-end token))))

;;; ---- the parser

(defstruct (parser (:constructor %make-parser) (:copier nil))
  ;; -- tokenizer
  (input "" :type chars)
  (pos 0 :type fixnum)
  (end 0 :type fixnum)
  (state 0 :type fixnum)
  (handler nil)                ; function (parser token)
  (token (make-token) :type token)
  (last-start-tag nil)         ; name of the last start tag emitted (interned)
  (name-buf (make-sbuf) :type sbuf)
  (value-buf (make-sbuf) :type sbuf)
  (temp-buf (make-sbuf) :type sbuf)
  (ref1 (make-string 1) :type chars)   ; scratch for character references
  (ref2 (make-string 2) :type chars)
  (tag-end-p nil)              ; the tag being read is an end tag
  (tag-name nil)
  (tag-attributes '())         ; newest first
  (tag-self-closing nil)
  (attr-pending nil)           ; an attribute is in NAME-BUF and VALUE-BUF
  (doctype-named nil)
  (doctype-public nil)
  (doctype-system nil)
  (doctype-quirks nil)
  (stopped nil)
  ;; where the next document.write goes: (INPUT POS INDEX), valid while the
  ;; tokenizer has not moved on from POS in INPUT since the last write
  (write-mark nil)
  ;; NIL, or the number of characters at the end of the input that the
  ;; tokenizer does not reach yet: it stops before them (the insertion point
  ;; of document.write, or the end of the input of a parser that
  ;; document.open made) without the end of the file; a token not finished
  ;; there is read again from its start when it goes on
  (tail nil)
  ;; set (by the script hook) to have the tokenizer return after the token
  (pause nil)
  ;; -- tree builder
  (document nil)
  (scripting nil)
  (shadow-roots nil)           ; allow declarative shadow roots
  (script-hook nil)            ; function (script-element parser), or NIL
  (mode :initial)
  (original-mode nil)
  (template-modes '())
  (open '())                   ; the stack of open elements, current node first
  (formatting '())             ; active formatting elements, newest first
  (head nil)
  (form nil)
  (context nil)                ; the context element (fragment case)
  (frameset-ok t)
  (foster-parenting nil)
  (ignore-lf nil)              ; drop a newline that comes next (pre, textarea)
  (table-text (make-sbuf) :type sbuf)
  (aux-token (make-token) :type token)
  ;; the text node being filled: its data is in TEXT-BUF when TEXT-LOADED
  (text-node nil)
  (text-buf (make-sbuf) :type sbuf)
  (text-loaded nil)
  ;; the line and column (from 1, in UTF-16 code units) of LINE-POS in
  ;; LINE-INPUT, counted so far (see PARSER-LINE-COLUMN)
  (line-input nil)
  (line-pos 0 :type fixnum)
  (line 1 :type fixnum)
  (column 1 :type fixnum))

(defmethod print-object ((p parser) stream)
  (print-unreadable-object (p stream :type t :identity t)))

(defun preprocess-input (string)
  "The input stream of STRING: CR LF and lone CR become LF."
  (declare (string string))
  (if (find #\Return string)
      (let* ((n (length string))
             (out (make-string n))
             (j 0))
        (declare (fixnum n j))
        (dotimes (i n)
          (let ((c (char string i)))
            (cond ((char= c #\Return)
                   (unless (and (< (1+ i) n) (char= (char string (1+ i)) #\Newline))
                     (setf (schar out j) #\Newline)
                     (incf j)))
                  (t (setf (schar out j) c)
                     (incf j)))))
        (subseq out 0 j))
      (to-chars string)))

(defun parser-line-column (parser)
  "Two values: the line and column (from 1; the column in UTF-16 code units)
in the document of the current position of PARSER.  The text that
document.write inserted counts as if it were in the document."
  (let ((input (parser-input parser))
        (pos (parser-pos parser)))
    (unless (and (eq input (parser-line-input parser)) (<= (parser-line-pos parser) pos))
      (setf (parser-line-input parser) input
            (parser-line-pos parser) 0))
    (let ((line (parser-line parser))
          (column (parser-column parser)))
      (declare (fixnum line column))
      (loop for i of-type fixnum from (parser-line-pos parser) below (min pos (length input))
            do (let ((code (char-code (schar input i))))
                 (cond ((= code 10) (incf line) (setf column 1))
                       ((> code #xFFFF) (incf column 2))
                       (t (incf column)))))
      (setf (parser-line-pos parser) pos
            (parser-line parser) line
            (parser-column parser) column)
      (values line column))))

(defun insert-input (parser string)
  "Insert STRING into the input of PARSER at the insertion point: at the
current position, or after the text that the writes before it inserted while
the tokenizer has not moved on (the writes of one script, in order)."
  (let* ((new (preprocess-input string))
         (old (parser-input parser))
         (pos (parser-pos parser))
         (end (parser-end parser))
         (mark (parser-write-mark parser))
         (at (if (and mark (eq (first mark) old) (= (second mark) pos))
                 (third mark)
                 pos))
         (input (make-string (+ (length new) (- end pos)))))
    (declare (fixnum pos end at))
    (replace input old :start2 pos :end2 at)
    (replace input new :start1 (- at pos))
    (replace input old :start1 (+ (- at pos) (length new)) :start2 at :end2 end)
    (when (parser-line-input parser)
      ;; count up to here in the old input, then go on from the start of the new
      (parser-line-column parser)
      (setf (parser-line-input parser) input
            (parser-line-pos parser) 0))
    (setf (parser-input parser) input
          (parser-pos parser) 0
          (parser-end parser) (length input)
          (parser-write-mark parser) (list input 0 (+ (- at pos) (length new))))
    parser))
