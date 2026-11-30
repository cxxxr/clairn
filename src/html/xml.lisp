;;;; The XML parser: XML 1.0 with Namespaces, into a CLAIRN.DOM document.
;;;;
;;;; For XHTML, SVG and other XML documents, and DOMParser.  It is not
;;;; validating: of the DTD only the internal subset's general entities are
;;;; read, and an XHTML or MathML doctype brings the named character
;;;; references of HTML (as libxml2 does in Chrome, which knows those DTDs).
;;;; The first well-formedness error stops the parsing, as in Chrome; the
;;;; errors are given back as libxml2 words them (XML-PARSE-ERRORS), and
;;;; INSERT-XML-ERROR-REPORT puts the <parsererror> of Chrome into the
;;;; document.  The parsing is a loop over an explicit stack of open
;;;; elements (no recursion).

(defpackage :clairn/html/xml
  (:use :cl :clairn.util)
  (:import-from :clairn.dom #:node #:node-first-child #:node-last-child #:node-plist #:document
                #:make-document #:document-content-type #:document-element #:make-doctype
                #:element #:make-element #:element-local-name #:element-namespace #:element-prefix
                #:element-template-content #:text #:text-p #:make-text #:text-data
                #:make-comment #:cdata-section-p #:make-processing-instruction #:make-attr
                #:append-child #:insert-before #:remove-node)
  (:import-from :clairn/html/tokenizer #:lookup-entity)
  (:export #:parse-xml #:xml-error-messages #:insert-xml-error-report #:xml-declared-encoding))
(in-package :clairn/html/xml)

(defparameter *xml-namespaces*
  '(("http://www.w3.org/1999/xhtml" . :html) ("http://www.w3.org/2000/svg" . :svg)
    ("http://www.w3.org/1998/Math/MathML" . :mathml)
    ("http://www.w3.org/1999/xlink" . :xlink)
    ("http://www.w3.org/XML/1998/namespace" . :xml)
    ("http://www.w3.org/2000/xmlns/" . :xmlns))
  "The namespaces that CLAIRN.DOM names by a keyword.")

(defun xml-namespace-from-uri (uri)
  "The DOM namespace of URI: a keyword, the string itself, or NIL for none."
  (cond ((or (null uri) (string= uri "")) nil)
        ((cdr (assoc uri *xml-namespaces* :test #'string=)))
        (t uri)))

(define-condition xml-fatal (error)
  ((message :initarg :message :reader xml-fatal-message)
   (pos :initarg :pos :reader xml-fatal-pos)))

(defstruct (xml-parser (:conc-name xp-) (:constructor %make-xml-parser) (:copier nil))
  (input "" :type simple-string)
  (pos 0 :type fixnum)
  (document nil)
  ;; the open elements: a list of (element line . bindings), innermost first;
  ;; BINDINGS is the alist (prefix . uri) in scope in the element
  (open '())
  (entities nil)                        ; name -> replacement text (internal subset)
  (html-entities nil)                   ; an XHTML / MathML doctype: HTML's names
  (script-hook nil)
  (errors '()))                         ; (line column message), newest first

(defun xp-fail (p format &rest args)
  (error 'xml-fatal :message (apply #'format nil format args) :pos (xp-pos p)))

(defun xml-line-column (input pos)
  "The line and column (from 1) of the character at POS of INPUT."
  (let ((line 1) (start 0))
    (loop for i from 0 below (min pos (length input))
          do (when (char= (schar input i) #\Newline)
               (incf line)
               (setf start (1+ i))))
    (values line (1+ (- pos start)))))

(defun xp-line (p &optional (pos (xp-pos p)))
  (values (xml-line-column (xp-input p) pos)))

(defun xp-note-error (p pos message)
  (multiple-value-bind (line column) (xml-line-column (xp-input p) pos)
    (push (list line column message) (xp-errors p))))

(declaim (inline xp-peek xp-at-end-p))

(defun xp-at-end-p (p) (>= (xp-pos p) (length (xp-input p))))

(defun xp-peek (p &optional (offset 0))
  (let ((i (+ (xp-pos p) offset)))
    (and (< i (length (xp-input p))) (schar (xp-input p) i))))

(defun xp-looking-at (p string)
  (let ((input (xp-input p)) (pos (xp-pos p)))
    (and (<= (+ pos (length string)) (length input))
         (string= string input :start2 pos :end2 (+ pos (length string))))))

(defun xml-space-p (c)
  (and c (member c '(#\Space #\Tab #\Newline #\Return))))

(defun xp-skip-space (p)
  (loop while (xml-space-p (xp-peek p)) do (incf (xp-pos p))))

(defun xml-name-start-char-p (c)
  (let ((code (char-code c)))
    (or (ascii-alpha-p c) (char= c #\_) (char= c #\:)
        (<= #xC0 code #xD6) (<= #xD8 code #xF6) (<= #xF8 code #x2FF)
        (<= #x370 code #x37D) (<= #x37F code #x1FFF) (<= #x200C code #x200D)
        (<= #x2070 code #x218F) (<= #x2C00 code #x2FEF) (<= #x3001 code #xD7FF)
        (<= #xF900 code #xFDCF) (<= #xFDF0 code #xFFFD) (<= #x10000 code #xEFFFF))))

(defun xml-name-char-p (c)
  (let ((code (char-code c)))
    (or (xml-name-start-char-p c) (ascii-digit-p c) (char= c #\-) (char= c #\.)
        (= code #xB7) (<= #x300 code #x36F) (<= #x203F code #x2040))))

(defun xp-read-name (p)
  "The Name at the position (and move past it), or NIL."
  (let ((c (xp-peek p)) (start (xp-pos p)))
    (when (and c (xml-name-start-char-p c))
      (incf (xp-pos p))
      (loop for d = (xp-peek p)
            while (and d (xml-name-char-p d))
            do (incf (xp-pos p)))
      (subseq (xp-input p) start (xp-pos p)))))

(defun xp-skip-past (p string message)
  "Move past the next STRING; fail with MESSAGE when there is none."
  (let ((end (search string (xp-input p) :start2 (xp-pos p))))
    (unless end
      (setf (xp-pos p) (length (xp-input p)))
      (xp-fail p message))
    (prog1 (subseq (xp-input p) (xp-pos p) end)
      (setf (xp-pos p) (+ end (length string))))))

;;; ---- references

(defun xp-char-reference (p)
  "After \"&#\": the character of the reference (moves past the ;)."
  (let* ((hex (eql (xp-peek p) #\x))
         (start (progn (when hex (incf (xp-pos p))) (xp-pos p))))
    (loop for c = (xp-peek p)
          while (and c (if hex (ascii-hex-digit-p c) (ascii-digit-p c)))
          do (incf (xp-pos p)))
    (let ((code (and (> (xp-pos p) start)
                     (< (- (xp-pos p) start) 9)
                     (parse-integer (xp-input p) :start start :end (xp-pos p)
                                                 :radix (if hex 16 10)))))
      (unless (eql (xp-peek p) #\;)
        (xp-fail p "xmlParseCharRef: invalid decimal value"))
      (incf (xp-pos p))
      (unless (and code
                   (or (member code '(9 10 13)) (<= #x20 code #xD7FF)
                       (<= #xE000 code #xFFFD) (<= #x10000 code #x10FFFF)))
        (xp-fail p "xmlParseCharRef: invalid xmlChar value ~D" (or code 0)))
      (string (code-char code)))))

(defparameter *xml-predefined-entities*
  '(("lt" . "<") ("gt" . ">") ("amp" . "&") ("quot" . "\"") ("apos" . "'")))

(defun xp-reference (p)
  "At \"&\": the text the reference stands for (moves past it)."
  (incf (xp-pos p))
  (if (eql (xp-peek p) #\#)
      (progn (incf (xp-pos p)) (xp-char-reference p))
      (let ((name (xp-read-name p)))
        (unless name (xp-fail p "xmlParseEntityRef: no name"))
        (unless (eql (xp-peek p) #\;) (xp-fail p "EntityRef: expecting ';'"))
        (incf (xp-pos p))
        (or (cdr (assoc name *xml-predefined-entities* :test #'string=))
            (and (xp-entities p) (gethash name (xp-entities p)))
            (and (xp-html-entities p) (lookup-entity name))
            (xp-fail p "Entity '~A' not defined" name)))))

;;; ---- the DTD (the doctype and its internal subset)

(defun xp-quoted (p message)
  "A quoted literal at the position (moves past it); fail with MESSAGE."
  (let ((q (xp-peek p)))
    (unless (member q '(#\" #\'))
      (xp-fail p message))
    (incf (xp-pos p))
    (xp-skip-past p (string q) message)))

(defun xml-expand-character-references (string)
  "STRING with its character references replaced (an entity's value)."
  (if (not (search "&#" string))
      string
      (with-output-to-string (out)
        (let ((i 0) (n (length string)))
          (loop while (< i n)
                do (let ((semi (and (char= (char string i) #\&)
                                    (< (1+ i) n) (char= (char string (1+ i)) #\#)
                                    (position #\; string :start i))))
                     (if semi
                         (let* ((hex (and (< (+ i 2) n) (char= (char string (+ i 2)) #\x)))
                                (code (multiple-value-bind (value end)
                                          (parse-integer string :start (+ i (if hex 3 2)) :end semi
                                                                :radix (if hex 16 10) :junk-allowed t)
                                        (and (= end semi) value))))
                           (if (and code (< 0 code #x110000))
                               (progn (write-char (code-char code) out) (setf i (1+ semi)))
                               (progn (write-char #\& out) (incf i))))
                         (progn (write-char (char string i) out) (incf i)))))))))

(defun xp-internal-subset (p)
  "After the [ of a doctype: read the declarations up to ]; keep the
general entities with a literal value."
  (loop
    (xp-skip-space p)
    (cond ((xp-at-end-p p) (xp-fail p "xmlParseInternalSubset: error detected in Markup declaration"))
          ((eql (xp-peek p) #\]) (incf (xp-pos p)) (return))
          ((xp-looking-at p "<!--") (incf (xp-pos p) 4)
           (xp-skip-past p "-->" "Comment not terminated"))
          ((xp-looking-at p "<?") (incf (xp-pos p) 2)
           (xp-skip-past p "?>" "ParsePI: PI not terminated"))
          ((xp-looking-at p "<!ENTITY")
           (incf (xp-pos p) 8)
           (xp-skip-space p)
           (let ((parameter (when (eql (xp-peek p) #\%) (incf (xp-pos p)) (xp-skip-space p) t))
                 (name (or (xp-read-name p) (xp-fail p "xmlParseEntityDecl: no name"))))
             (xp-skip-space p)
             (if (member (xp-peek p) '(#\" #\'))
                 (let ((value (xp-quoted p "EntityValue: \" or ' expected")))
                   (unless parameter
                     (unless (xp-entities p)
                       (setf (xp-entities p) (make-hash-table :test 'equal)))
                     (unless (gethash name (xp-entities p))
                       (setf (gethash name (xp-entities p))
                             (xml-expand-character-references value)))))
                 ;; an external entity: not read
                 nil)
             (xp-skip-declaration p)))
          ((xp-looking-at p "<!") (xp-skip-declaration p))
          ((eql (xp-peek p) #\%)
           ;; a parameter entity reference
           (incf (xp-pos p))
           (xp-read-name p)
           (when (eql (xp-peek p) #\;) (incf (xp-pos p))))
          (t (xp-fail p "xmlParseInternalSubset: error detected in Markup declaration")))))

(defun xp-skip-declaration (p)
  "Move past the > that ends a markup declaration (quoted > do not end it)."
  (loop
    (let ((c (xp-peek p)))
      (cond ((null c) (xp-fail p "xmlParseInternalSubset: error detected in Markup declaration"))
            ((member c '(#\" #\'))
             (incf (xp-pos p))
             (xp-skip-past p (string c) "xmlParseInternalSubset: error detected in Markup declaration"))
            ((char= c #\>) (incf (xp-pos p)) (return))
            (t (incf (xp-pos p)))))))

(defun xp-doctype (p)
  "At \"<!DOCTYPE\": read it and append the doctype node."
  (incf (xp-pos p) 9)
  (xp-skip-space p)
  (let ((name (or (xp-read-name p) (xp-fail p "xmlParseDocTypeDecl : no DOCTYPE name !")))
        (public "") (system ""))
    (xp-skip-space p)
    (cond ((xp-looking-at p "PUBLIC")
           (incf (xp-pos p) 6) (xp-skip-space p)
           (setf public (xp-quoted p "Space required after 'PUBLIC'"))
           (xp-skip-space p)
           (when (member (xp-peek p) '(#\" #\'))
             (setf system (xp-quoted p "SystemLiteral \" or ' expected"))))
          ((xp-looking-at p "SYSTEM")
           (incf (xp-pos p) 6) (xp-skip-space p)
           (setf system (xp-quoted p "SystemLiteral \" or ' expected"))))
    (xp-skip-space p)
    (when (eql (xp-peek p) #\[)
      (incf (xp-pos p))
      (xp-internal-subset p)
      (xp-skip-space p))
    (unless (eql (xp-peek p) #\>)
      (xp-fail p "DOCTYPE improperly terminated"))
    (incf (xp-pos p))
    (when (or (string-prefix-p "-//W3C//DTD XHTML" public)
              (string-prefix-p "-//W3C//DTD MathML" public)
              (string-prefix-p "-//WAPFORUM//DTD XHTML Mobile" public)
              (string-prefix-p "-//W3C//ENTITIES" public))
      (setf (xp-html-entities p) t))
    (append-child (xp-document p) (make-doctype (xp-document p) name public system))))

;;; ---- tags

(defun xp-parent (p)
  "The node that new nodes go in: the open element (the content of a
template), else the document."
  (let ((top (first (xp-open p))))
    (if top
        (let ((e (first top)))
          (or (element-template-content e) e))
        (xp-document p))))

(defun xp-bindings (p)
  (let ((top (first (xp-open p))))
    (if top (cddr top) '(("xml" . "http://www.w3.org/XML/1998/namespace")))))

(defun xml-split-name (qname)
  "The prefix (or NIL) and the local name of QNAME."
  (let ((colon (position #\: qname)))
    (if (and colon (plusp colon) (< colon (1- (length qname))))
        (values (subseq qname 0 colon) (subseq qname (1+ colon)))
        (values nil qname))))

(defun xp-attribute-value (p)
  "A quoted attribute value, its references replaced and its whitespace
normalized (moves past it)."
  (let ((q (xp-peek p)))
    (unless (member q '(#\" #\'))
      (xp-fail p "AttValue: \" or ' expected"))
    (incf (xp-pos p))
    (let ((out (make-buffer)))
      (loop
        (let ((c (xp-peek p)))
          (cond ((null c) (xp-fail p "AttValue: ' expected"))
                ((char= c q) (incf (xp-pos p)) (return))
                ((char= c #\<) (xp-fail p "Unescaped '<' not allowed in attributes values"))
                ((char= c #\&)
                 (loop for d across (xp-reference p)
                       do (buffer-push (if (member d '(#\Tab #\Newline #\Return)) #\Space d)
                                       out)))
                ((member c '(#\Tab #\Newline #\Return))
                 (buffer-push #\Space out) (incf (xp-pos p)))
                (t (buffer-push c out) (incf (xp-pos p))))))
      (buffer-string out))))

(defun xp-start-tag (p)
  "At < and a name: read the start tag, make its element and open it (or
not, for an empty-element tag)."
  (let ((tag-pos (xp-pos p)))
    (incf (xp-pos p))
    (let ((qname (or (xp-read-name p) (xp-fail p "StartTag: invalid element name")))
          (raw '()))
      (loop
        (let ((had-space (xml-space-p (xp-peek p))))
          (xp-skip-space p)
          (let ((c (xp-peek p)))
            (cond ((null c)
                   (xp-fail p "Couldn't find end of Start Tag ~A line ~D" qname
                            (xp-line p tag-pos)))
                  ((or (char= c #\>) (and (char= c #\/) (eql (xp-peek p 1) #\>))) (return))
                  ((not had-space)
                   (xp-fail p "attributes construct error"))
                  (t
                   (let ((name (or (xp-read-name p) (xp-fail p "attributes construct error"))))
                     (xp-skip-space p)
                     (unless (eql (xp-peek p) #\=)
                       (xp-fail p "Specification mandates value for attribute ~A" name))
                     (incf (xp-pos p))
                     (xp-skip-space p)
                     (let ((value (xp-attribute-value p)))
                       (when (assoc name raw :test #'string=)
                         (xp-fail p "Attribute ~A redefined" name))
                         (push (cons name value) raw))))))))
      (setf raw (nreverse raw))
      (let ((empty (char= (xp-peek p) #\/))
            (bindings (xp-bindings p)))
        (incf (xp-pos p) (if empty 2 1))
        ;; the namespace declarations of the tag
        (dolist (a raw)
          (cond ((string= (car a) "xmlns") (push (cons nil (cdr a)) bindings))
                ((string-prefix-p "xmlns:" (car a))
                 (push (cons (subseq (car a) 6) (cdr a)) bindings))))
        (flet ((resolve (prefix what)
                 (let ((b (assoc prefix bindings :test #'equal)))
                   (cond ((and b (plusp (length (cdr b)))) (cdr b))
                         ((null prefix) nil)
                         (t (xp-note-error p (xp-pos p)
                                           (format nil "Namespace prefix ~A ~A is not defined"
                                                   prefix what))
                            nil)))))
          (multiple-value-bind (prefix local) (xml-split-name qname)
            (let* ((uri (resolve prefix (format nil "on ~A" local)))
                   (namespace (xml-namespace-from-uri uri))
                   (attributes
                     (mapcar (lambda (a)
                               (multiple-value-bind (aprefix alocal) (xml-split-name (car a))
                                 (cond ((string= (car a) "xmlns")
                                        (make-attr "xmlns" (cdr a) :xmlns nil "xmlns"))
                                       ((equal aprefix "xmlns")
                                        (make-attr (car a) (cdr a) :xmlns "xmlns" alocal))
                                       ((null aprefix) (make-attr (car a) (cdr a)))
                                       (t
                                        (let ((auri (resolve aprefix
                                                             (format nil "for ~A on ~A"
                                                                     alocal local))))
                                          (if auri
                                              (make-attr (car a) (cdr a)
                                                         (xml-namespace-from-uri auri)
                                                         aprefix alocal)
                                              (make-attr (car a) (cdr a))))))))
                             raw))
                   (element (make-element (xp-document p) (if uri local qname)
                                          :namespace namespace
                                          :prefix (and uri prefix)
                                          :attributes attributes)))
              (when (and (null (xp-open p)) (document-element (xp-document p)))
                (setf (xp-pos p) tag-pos)
                (xp-fail p "Extra content at the end of the document"))
              (append-child (xp-parent p) element)
              (if empty
                  (xp-element-closed p element)
                  (push (list* element (xp-line p tag-pos) bindings) (xp-open p))))))))))

(defun xp-element-closed (p element)
  "ELEMENT is complete: its script runs (the script hook)."
  (when (and (xp-script-hook p)
             (member (element-namespace element) '(:html :svg))
             (string= (element-local-name element) "script"))
    (funcall (xp-script-hook p) element nil)))

(defun xp-end-tag (p)
  "At \"</\": close the open element (its name must match)."
  (incf (xp-pos p) 2)
  (let ((name (or (xp-read-name p) (xp-fail p "xmlParseEndTag: '</' not found")))
        (top (first (xp-open p))))
    (xp-skip-space p)
    (unless (eql (xp-peek p) #\>)
      (xp-fail p "expected '>'"))
    (incf (xp-pos p))
    (unless top
      (xp-fail p "Extra content at the end of the document"))
    (let* ((element (first top))
           (qname (element-tag-qname element)))
      (unless (string= name qname)
        (xp-fail p "Opening and ending tag mismatch: ~A line ~D and ~A" qname (second top) name))
      (pop (xp-open p))
      (xp-element-closed p element))))

(defun element-tag-qname (element)
  (if (element-prefix element)
      (concat (element-prefix element) ":" (element-local-name element))
      (element-local-name element)))

;;; ---- the content

(defun xp-flush-text (p buffer)
  (when (plusp (length buffer))
    (if (xp-open p)
        (let* ((parent (xp-parent p))
               (last (node-last-child parent))
               (string (buffer-string buffer)))
          (if (and last (text-p last) (not (cdata-section-p last)))
              (setf (text-data last) (concat (text-data last) string))
              (append-child parent (make-text (xp-document p) string))))
        (unless (every #'xml-space-p buffer)
          (xp-fail p (if (document-element (xp-document p))
                         "Extra content at the end of the document"
                         "Start tag expected, '<' not found"))))
    (setf (fill-pointer buffer) 0)))

(defun xp-content (p)
  "Parse the document from the position to its end."
  (let ((text (make-buffer 256)))
    (loop
      (let ((c (xp-peek p)))
        (cond
          ((null c)
           (xp-flush-text p text)
           (return))
          ((char= c #\<)
           (xp-flush-text p text)
           (cond
             ((xp-looking-at p "</") (xp-end-tag p))
             ((xp-looking-at p "<!--")
              (incf (xp-pos p) 4)
              (let ((data (xp-skip-past p "-->" "Comment not terminated")))
                (when (search "--" data)
                  (xp-fail p "Double hyphen within comment"))
                (append-child (xp-parent p) (make-comment (xp-document p) data))))
             ((xp-looking-at p "<![CDATA[")
              (unless (xp-open p)
                (xp-fail p "StartTag: invalid element name"))
              (incf (xp-pos p) 9)
              (let ((node (make-text (xp-document p)
                                     (xp-skip-past p "]]>" "CData section not finished"))))
                (setf (clairn.dom::text-cdata node) t)
                (append-child (xp-parent p) node)))
             ((xp-looking-at p "<!DOCTYPE")
              (when (or (xp-open p) (document-element (xp-document p)))
                (xp-fail p "StartTag: invalid element name"))
              (xp-doctype p))
             ((xp-looking-at p "<?")
              (let ((start (xp-pos p)))
                (incf (xp-pos p) 2)
                (let ((target (or (xp-read-name p) (xp-fail p "xmlParsePI : no target name"))))
                  (when (string= (ascii-downcase target) "xml")
                    (setf (xp-pos p) start)
                    (xp-fail p "XML declaration allowed only at the start of the document"))
                  (let ((data (xp-skip-past p "?>" "ParsePI: PI ~A never end ...")))
                    (append-child (xp-parent p)
                                  (make-processing-instruction
                                   (xp-document p) target
                                   (string-left-trim '(#\Space #\Tab #\Newline #\Return)
                                                     data)))))))
             ((let ((d (xp-peek p 1))) (and d (xml-name-start-char-p d)))
              (xp-start-tag p))
             (t (incf (xp-pos p))
                (xp-fail p "StartTag: invalid element name"))))
          ((char= c #\&)
           (unless (xp-open p)
             (xp-fail p (if (document-element (xp-document p))
                            "Extra content at the end of the document"
                            "Start tag expected, '<' not found")))
           (loop for d across (xp-reference p) do (buffer-push d text)))
          ((and (char= c #\]) (xp-looking-at p "]]>"))
           (xp-fail p "Sequence ']]>' not allowed in content"))
          (t (buffer-push c text) (incf (xp-pos p))))))
    (let ((top (first (xp-open p))))
      (cond (top
             (xp-fail p "Premature end of data in tag ~A line ~D"
                      (element-tag-qname (first top)) (second top)))
            ((null (document-element (xp-document p)))
             (xp-fail p "Document is empty"))))))

(defun xml-normalize-newlines (string)
  "STRING with CR LF and CR as LF (XML 1.0, end-of-line handling)."
  (if (not (find #\Return string))
      (coerce string 'simple-string)
      (let ((out (make-buffer (length string))) (n (length string)))
        (loop for i from 0 below n
              do (let ((c (char string i)))
                   (if (char= c #\Return)
                       (unless (and (< (1+ i) n) (char= (char string (1+ i)) #\Newline))
                         (buffer-push #\Newline out))
                       (buffer-push c out))))
        (buffer-string out))))

(defun xp-declaration (p)
  "Move past the XML declaration, when the input starts with one."
  (when (and (xp-looking-at p "<?xml") (xml-space-p (xp-peek p 5)))
    (xp-skip-past p "?>" "parsing XML declaration: '?>' expected")))

(defun parse-xml (string &key url document script-hook (content-type "application/xml"))
  "Parse the XML document in STRING into DOCUMENT (a new one by default).
Returns the document, and the list of its errors, each (line column
message), in order (empty for a well-formed document; the parsing stops
at the first fatal one).  SCRIPT-HOOK is called with each HTML or SVG
script element (and NIL) when its end tag has been parsed."
  (let* ((input (xml-normalize-newlines string))
         (document (or document (make-document :url url :content-type content-type)))
         (p (%make-xml-parser :input input :document document :script-hook script-hook)))
    (setf (document-content-type document) content-type
          (getf (node-plist document) :xml) t)
    ;; (a byte order mark that the decoder left)
    (when (eql (xp-peek p) (code-char #xFEFF)) (incf (xp-pos p)))
    (handler-case (progn (xp-declaration p) (xp-content p))
      (xml-fatal (e)
        (xp-note-error p (xml-fatal-pos e) (xml-fatal-message e))))
    (values document (reverse (xp-errors p)))))

;;; ---- the error report

(defun xml-error-messages (errors)
  "The text of Chrome's report of ERRORS."
  (with-output-to-string (out)
    (loop for (line column message) in errors
          do (format out "error on line ~D at column ~D: ~A~%" line column message))))

(defun insert-xml-error-report (document errors)
  "As Chrome: put the <parsererror> that tells ERRORS at the start of the
document element (an SVG document element goes in the body of a new
XHTML document element; a document without one gets that)."
  (flet ((html (name &optional style)
           (make-element document name :namespace :html
                                       :attributes (and style (list (make-attr "style" style))))))
    (let ((root (document-element document)))
      (when (or (null root) (eq (element-namespace root) :svg))
        (let ((html (html "html")) (body (html "body")))
          (when root (remove-node root) (append-child body root))
          (append-child html body)
          (append-child document html)
          (setf root body)))
      (let ((report (make-element document "parsererror" :namespace :html
                                  :attributes (list (make-attr "style" "display: block; white-space: pre; border: 2px solid #c77; padding: 0 1em 0 1em; margin: 1em; background-color: #fdd; color: black"))))
            (h3 (html "h3"))
            (fixed (html "div" "font-family:monospace;font-size:12px"))
            (h3b (html "h3")))
        (append-child h3 (make-text document "This page contains the following errors:"))
        (append-child fixed (make-text document (xml-error-messages errors)))
        (append-child h3b (make-text document
                                     "Below is a rendering of the page up to the first error."))
        (append-child report h3)
        (append-child report fixed)
        (append-child report h3b)
        (insert-before root report (node-first-child root))
        report))))

(defun xml-declared-encoding (octets)
  "The encoding that the XML declaration at the start of OCTETS names, or NIL."
  (let ((n (min (length octets) 512)))
    (when (and (> n 5) (= (aref octets 0) 60) (= (aref octets 1) 63)
               (= (aref octets 2) 120) (= (aref octets 3) 109) (= (aref octets 4) 108))
      (let* ((head (map 'string #'code-char (subseq octets 0 n)))
             (end (or (search "?>" head) n))
             (pos (search "encoding" head :end2 end)))
        (when pos
          (let* ((sign (position #\= head :start pos :end end))
                 (q (and sign (position-if (lambda (c) (member c '(#\" #\'))) head
                                           :start sign :end end)))
                 (close (and q (position (char head q) head :start (1+ q) :end end))))
            (and close (subseq head (1+ q) close))))))))
