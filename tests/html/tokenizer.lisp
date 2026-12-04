;;;; The tokenizer against html5lib-tests/tokenizer/*.test.

(defpackage :clairn-tests/html/tokenizer
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/dom #:attr-name #:attr-value #:text)
  (:import-from :clairn/html #:lookup-entity #:make-tokenizer #:parser #:run-tokenizer
                            #:token-attributes #:token-data #:token-force-quirks #:token-name
                            #:token-public-id #:token-self-closing #:token-system-id #:token-text
                            #:token-type)
  (:import-from :clairn/encoding)
  (:import-from :clairn/json)
  (:import-from :clairn/platform)
  (:export #:read-test-file))

(in-package :clairn-tests/html/tokenizer)

(defparameter *html5lib* "third_party/html5lib-tests/")

(defun read-test-file (path)
  (clairn/encoding:decode-utf8
   (clairn/platform:read-file-octets (concat *html5lib* path))))

(defparameter *tokenizer-test-files*
  '("contentModelFlags" "domjs" "entities" "escapeFlag" "namedEntities" "numericEntities"
    "pendingSpecChanges" "test1" "test2" "test3" "test4" "unicodeChars"
    "unicodeCharsProblematic"))

(defun unescape-double (string)
  "Replace each \\uHHHH in STRING (a doubleEscaped test) with its character;
a pair of surrogates becomes one character."
  (let ((out (make-buffer)) (i 0) (n (length string)))
    (flet ((escape-at (i)
             (and (<= (+ i 6) n)
                  (char= (char string i) #\\)
                  (char= (char string (1+ i)) #\u)
                  (parse-integer string :start (+ i 2) :end (+ i 6) :radix 16))))
      (loop while (< i n)
            do (let ((code (escape-at i)))
                 (cond ((null code)
                        (buffer-push (char string i) out)
                        (incf i))
                       (t
                        (incf i 6)
                        (let ((low (and (<= #xD800 code #xDBFF) (escape-at i))))
                          (when (and low (<= #xDC00 low #xDFFF))
                            (setf code (+ #x10000 (ash (- code #xD800) 10) (- low #xDC00)))
                            (incf i 6)))
                        (buffer-push (code-char code) out))))))
    (buffer-string out)))

(defun unescape-tree (x)
  (cond ((stringp x) (unescape-double x))
        ((consp x) (cons (unescape-tree (car x)) (unescape-tree (cdr x))))
        (t x)))

(defun sort-attributes (alist)
  (sort (copy-list alist) #'string< :key #'car))

(defun normalize-expected (output)
  "The expected tokens, with the attributes sorted and adjacent Character
tokens joined."
  (let ((result '()))
    (dolist (tok output)
      (let ((kind (first tok)))
        (cond ((string= kind "StartTag")
               (push (list* kind (second tok) (sort-attributes (third tok))
                            (if (fourth tok) (list t) '()))
                     result))
              ((and (string= kind "Character") result
                    (string= (first (car result)) "Character"))
               (setf (car result)
                     (list kind (concat (second (car result)) (second tok)))))
              (t (push tok result)))))
    (nreverse result)))

(defun tokenize-for-test (input state last-start-tag)
  (let ((tokens '()) (text (make-buffer)))
    (flet ((flush ()
             (when (plusp (length text))
               (push (list "Character" (buffer-string text)) tokens)
               (setf (fill-pointer text) 0))))
      (run-tokenizer
       (make-tokenizer
        input
        (lambda (parser tok)
          (declare (ignore parser))
          (ecase (token-type tok)
            ((:characters :null)
             (loop for c across (token-text tok) do (buffer-push c text)))
            (:start-tag
             (flush)
             (push (list* "StartTag" (token-name tok)
                          (sort-attributes
                           (mapcar (lambda (a) (cons (attr-name a) (attr-value a)))
                                   (token-attributes tok)))
                          (if (token-self-closing tok) (list t) '()))
                   tokens))
            (:end-tag (flush) (push (list "EndTag" (token-name tok)) tokens))
            (:comment (flush) (push (list "Comment" (token-data tok)) tokens))
            (:doctype
             (flush)
             (push (list "DOCTYPE" (or (token-name tok) :null)
                         (or (token-public-id tok) :null)
                         (or (token-system-id tok) :null)
                         (not (token-force-quirks tok)))
                   tokens))
            (:eof (flush))))
        :state state :last-start-tag last-start-tag)))
    (nreverse tokens)))

(defun initial-state-keyword (name)
  (cond ((string= name "Data state") :data)
        ((string= name "PLAINTEXT state") :plaintext)
        ((string= name "RCDATA state") :rcdata)
        ((string= name "RAWTEXT state") :rawtext)
        ((string= name "Script data state") :script-data)
        ((string= name "CDATA section state") :cdata-section)
        (t (error "Unknown initial state ~S" name))))

(defun run-tokenizer-test-file (name)
  "Run the tests of one file; returns the numbers of runs and failures."
  (let ((json (clairn/json:parse-json (read-test-file (concat "tokenizer/" name ".test"))))
        (runs 0) (failures 0))
    (dolist (test (clairn/json:json-get json "tests"))
      (let ((double (eq (clairn/json:json-get test "doubleEscaped") t))
            (input (clairn/json:json-get test "input"))
            (output (clairn/json:json-get test "output"))
            (last-start-tag (clairn/json:json-get test "lastStartTag")))
        (when double
          (setf input (unescape-double input)
                output (unescape-tree output)))
        (let ((expected (normalize-expected output)))
          (dolist (state (or (clairn/json:json-get test "initialStates") '("Data state")))
            (incf runs)
            (let ((actual (handler-case
                              (tokenize-for-test input (initial-state-keyword state)
                                                 last-start-tag)
                            (error (e) (list :error (princ-to-string e))))))
              (unless (equal expected actual)
                (incf failures)
                (when (<= failures 3)
                  (format t "~&  ~A: ~A (~A)~%    input    ~S~%    expected ~S~%    got      ~S~%"
                          name (clairn/json:json-get test "description") state
                          input expected actual))))))))
    (format t "~&  tokenizer/~A: ~D/~D~%" name (- runs failures) runs)
    (values runs failures)))

(deftest html5lib-tokenizer
  (let ((total 0) (failed 0))
    (dolist (name *tokenizer-test-files*)
      (multiple-value-bind (runs failures) (run-tokenizer-test-file name)
        (incf total runs)
        (incf failed failures)
        (is-equal 0 failures)))
    (format t "~&tokenizer: ~D of ~D passed~%" (- total failed) total)))

(deftest named-character-references
  (is-equal "&" (lookup-entity "amp"))
  (is-equal (string (code-char #x2211)) (lookup-entity "sum"))
  (is-equal 2 (length (lookup-entity "NotEqualTilde")))
  (is-equal nil (lookup-entity "nosuchentity")))
