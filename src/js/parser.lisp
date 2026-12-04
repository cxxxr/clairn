;;;; The parser of the JavaScript engine: infrastructure, patterns and
;;;; expressions.  parser-stmt.lisp has functions, classes, statements,
;;;; modules and the entry points.  The AST is described in ast.lisp.
;;;;
;;;; A recursive-descent parser of one pass, without backtracking:
;;;;
;;;; * Binary operators are parsed with an explicit stack, member/call
;;;;   chains, comma lists, "else if" chains and a?b:c?d:e chains with loops,
;;;;   so that the Lisp stack only grows with real nesting (*PS-DEPTH*
;;;;   bounds it).
;;;;
;;;; * Cover grammars: ( ... ), [ ... ] and { ... } are parsed as
;;;;   expressions; when => or = follows, the nodes are turned into
;;;;   patterns (PS-TO-BINDING, PS-TO-ASSIGN-PATTERN).  What cannot be seen
;;;;   in the nodes is kept in three variables while an expression may still
;;;;   become a pattern:
;;;;     *PS-COVER-NEED*       offset of {a = 1} (or of a second __proto__),
;;;;                           an error unless the literal becomes a pattern;
;;;;     *PS-COVER-NO-ASSIGN*  offset of a parenthesized pattern or of a
;;;;                           comma after a rest element: an error if the
;;;;                           literal becomes a pattern;
;;;;     *PS-COVER-NO-BIND*    offset of any parenthesis: an error if the
;;;;                           literal becomes a binding pattern (arrow
;;;;                           parameters).
;;;;   PS-PARSE-ASSIGN parses an expression that cannot be a pattern (it
;;;;   settles the variables), PS-PARSE-ASSIGN-RAW one that still may.

(defpackage :clairn/js/parser
  (:use :cl :clairn/util)
  (:import-from :clairn/js/lexer #:*js-s-arguments* #:*js-s-async* #:*js-s-eval* #:*js-s-in*
                #:*js-s-proto* #:*lx-last-end* #:*lx-regex-flags* #:*lx-src* #:*lx-tend*
                #:*lx-tesc* #:*lx-tk* #:*lx-tline* #:*lx-tnl* #:*lx-toctal* #:*lx-tpl-cooked*
                #:*lx-tpl-error-pos* #:*lx-tpl-raw* #:*lx-tprec* #:*lx-tstart* #:*lx-tt* #:*lx-tv*
                #:js-reserved-word-p #:lx-error #:lx-integer-string #:lx-intern #:lx-next
                #:lx-number-string #:lx-peek #:lx-rescan-regex #:lx-scan-template #:lx-word)
  (:export #:*ps-arrow-no-in* #:*ps-arrow-node* #:*ps-arrow-start* #:*ps-await-ident-pos*
           #:*ps-await-pos* #:*ps-await-reserved* #:*ps-class-private* #:*ps-cover-need*
           #:*ps-cover-need-proto* #:*ps-cover-no-assign* #:*ps-cover-no-bind* #:*ps-depth*
           #:*ps-has-eval* #:*ps-in-async* #:*ps-in-function* #:*ps-in-generator* #:*ps-in-loop*
           #:*ps-in-module* #:*ps-in-params* #:*ps-in-switch* #:*ps-labels* #:*ps-new-target-ok*
           #:*ps-no-arguments* #:*ps-offsets* #:*ps-outer-private-names* #:*ps-strict*
           #:*ps-super-call-ok* #:*ps-super-prop-ok* #:*ps-yield-pos* #:+ps-max-depth+
           #:make-offset-log #:offset-log-count #:offset-log-entries #:offset-log-index-after
           #:ps-check-assign-target #:ps-check-ident #:ps-check-ident-kind #:ps-check-strict-name
           #:ps-collecting #:ps-cover-need-error #:ps-declare-private #:ps-expect #:ps-ident-kind
           #:ps-invalid-pattern #:ps-name-token-p #:ps-note #:ps-note-pattern #:ps-note-start
           #:ps-parse-assign #:ps-parse-assign-raw #:ps-parse-binding-element
           #:ps-parse-binding-ident #:ps-parse-binding-target #:ps-parse-expression
           #:ps-parse-primary #:ps-parse-property-key #:ps-parse-subscripts #:ps-semicolon
           #:ps-settle #:ps-to-assign-pattern #:ps-unexpected #:ps-with-depth #:ps-word-p)
  ;; Forward declarations: this file calls these first; their definitions are in parser-stmt.lisp
  ;; (which import them from here).
  (:export #:ps-parse-arrow-rest #:ps-parse-class #:ps-parse-function-expression
           #:ps-parse-function-rest))
(in-package :clairn/js/parser)

;;; ---- the context

(defvar *js-s-delete* (lx-word "delete"))
(defvar *js-s-await* (lx-word "await"))

(defvar *ps-strict* nil "True in strict code.")
(defvar *ps-in-function* nil "True where return is allowed.")
(defvar *ps-in-generator* nil "True where yield is an operator.")
(defvar *ps-in-async* nil "True where await is an operator.")
(defvar *ps-in-module* nil)
(defvar *ps-await-reserved* nil "True in a class static block.")
(defvar *ps-in-params* nil "True in the formal parameters of a function.")
(defvar *ps-new-target-ok* nil)
(defvar *ps-super-prop-ok* nil)
(defvar *ps-super-call-ok* nil)
(defvar *ps-no-arguments* nil "True in a class field initializer or static block.")
(defvar *ps-labels* '() "The labels in scope: (name . loop-p).")
(defvar *ps-in-loop* nil)
(defvar *ps-in-switch* nil)
;;; The positions of the nodes.  The parser appends (node, offset, end of
;;; the token before) to a log in the order the nodes are finished, which
;;; is also the order of the ends; a function node gets the range of the
;;; log its nodes are in (:LOG-START, :LOG-END), and the compiler makes a
;;; table of the nodes of a function (not of those inside the functions in
;;; it) when it compiles the function (see NODE-OFFSET).  Few functions of
;;; a page run: most never need theirs.

(defstruct (offset-log (:constructor make-offset-log ()))
  (entries (make-array 768) :type simple-vector)   ; node, offset, last end, ...
  (count 0 :type fixnum))                          ; the number of entries

(defvar *ps-offsets* nil
  "NIL, or the OFFSET-LOG that receives the offset where each statement
starts (and the expression body of each arrow function, and the
expressions that an exception names): see SOURCE-OFFSETS.")

(defun offset-log-add (log node offset)
  (let* ((n (offset-log-count log))
         (entries (offset-log-entries log))
         (i (* 3 n)))
    (declare (fixnum n i) (simple-vector entries))
    (when (>= (+ i 3) (length entries))
      (let ((new (make-array (* 2 (length entries)))))
        (replace new entries)
        (setf (offset-log-entries log) new entries new)))
    (setf (svref entries i) node
          (svref entries (+ i 1)) offset
          (svref entries (+ i 2)) *lx-last-end*
          (offset-log-count log) (1+ n))
    node))

(defun offset-log-index-after (log position)
  "The index of the first entry of LOG made after the token ending after
POSITION was read (the first entry of a function starting at POSITION)."
  (let ((entries (offset-log-entries log)) (lo 0) (hi (offset-log-count log)))
    (declare (simple-vector entries) (fixnum lo hi))
    (loop while (< lo hi)
          do (let ((mid (floor (+ lo hi) 2)))
               (if (> (the fixnum (svref entries (+ (* 3 mid) 2))) position)
                   (setf hi mid)
                   (setf lo (1+ mid)))))
    lo))

(defun offset-log-recent (log node)
  "The offset of NODE among the last entries of LOG, or NIL."
  (let ((entries (offset-log-entries log)) (n (offset-log-count log)))
    (loop for i from (1- n) downto (max 0 (- n 64))
          when (eq (svref entries (* 3 i)) node)
            return (let ((o (svref entries (1+ (* 3 i))))) (if (minusp o) (- -1 o) o)))))

(declaim (inline ps-note))
(defun ps-note (node offset)
  "Record OFFSET as the position of NODE (see *PS-OFFSETS*); returns NODE."
  (when *ps-offsets* (offset-log-add *ps-offsets* node offset))
  node)

(defun ps-note-start (node offset)
  "Record OFFSET, where the expression NODE starts, as its position unless it
has one (for an exception that names the expression); returns NODE."
  ;; (a negative offset: kept only when there is none for the node)
  (when *ps-offsets* (offset-log-add *ps-offsets* node (- -1 offset)))
  node)

(defun ps-note-pattern (pattern offset)
  "Record OFFSET as the position of PATTERN when it is a destructuring
pattern (where an exception taking a value apart is reported)."
  (let ((p (if (eq (car pattern) :default) (second pattern) pattern)))
    (when (member (car p) '(:array-pattern :object-pattern))
      (ps-note p offset)))
  pattern)

(defvar *ps-yield-pos* nil "Offset of a yield expression in what may be arrow parameters.")
(defvar *ps-await-pos* nil "Offset of an await expression, likewise.")
(defvar *ps-await-ident-pos* nil "Offset of the identifier await, likewise.")
(defvar *ps-cover-need* nil)
(defvar *ps-cover-need-proto* nil)
(defvar *ps-cover-no-assign* nil)
(defvar *ps-cover-no-bind* nil)
(declaim (type fixnum *ps-arrow-start* *ps-depth*))
(defvar *ps-arrow-start* -1
  "Offset where the assignment expression being parsed starts: an arrow
function can only start there.")
(defvar *ps-arrow-no-in* nil)
(defvar *ps-arrow-node* nil "The arrow function just parsed: no operator applies to it.")
(defvar *ps-depth* 0)
(defvar *ps-class-private* nil
  "In a class body: (DECLARED . REFERENCES), the private names declared so
far as (name kind static) and the references (name . offset) to check when
the class ends.")
(defvar *ps-outer-private-names* '() "The private names around the source (eval).")
(defvar *ps-has-eval* nil "True when the function being parsed has a direct eval.")

(defconstant +ps-max-depth+ 2500
  "Limit of the nesting of expressions, statements and patterns (a
function counts for three more): beyond it the source is a SyntaxError.
2500 nested parentheses or 600 nested functions fit the stacks of SBCL (its
binding stack is the tightest: a function binds some twenty variables) and,
by a wide margin, the Wasm stack under clysm.")

(defmacro ps-with-depth (&body body)
  `(progn
     (when (> (incf *ps-depth*) +ps-max-depth+)
       (lx-error *lx-tstart* "Too much nesting"))
     (multiple-value-prog1 (progn ,@body)
       (decf *ps-depth*))))

(defmacro ps-collecting ((collect) &body body)
  "Run BODY, where (COLLECT x) adds x to a list; returns the list."
  (let ((head (gensym "HEAD")) (tail (gensym "TAIL")))
    `(let* ((,head (list nil)) (,tail ,head))
       (macrolet ((,collect (x) `(setf ,',tail (setf (cdr ,',tail) (list ,x)))))
         ,@body)
       (cdr ,head))))

;;; ---- tokens

(defun ps-token-text ()
  (if (eq *lx-tt* :eof)
      "end of input"
      (subseq *lx-src* *lx-tstart* (min *lx-tend* (+ *lx-tstart* 40)))))

(defun ps-unexpected ()
  (if (eq *lx-tt* :eof)
      (lx-error *lx-tstart* "Unexpected end of input")
      (lx-error *lx-tstart* "Unexpected token " (ps-token-text))))

(defmacro ps-expect (type)
  `(if (eq *lx-tt* ,type) (lx-next) (ps-unexpected)))

(defmacro ps-name-token-p ()
  "True when the current token is an IdentifierName."
  `(or (eq *lx-tt* :name) *lx-tk*))

(defmacro ps-word-p (kind)
  "True when the current token is the contextual keyword KIND (unescaped)."
  `(and (eq *lx-tt* :name) (eq *lx-tk* ,kind)))

(defun ps-semicolon ()
  "The end of a statement, with automatic semicolon insertion."
  (cond ((eq *lx-tt* :semi) (lx-next))
        ((or *lx-tnl* (eq *lx-tt* :rbrace) (eq *lx-tt* :eof)) nil)
        (t (ps-unexpected))))

(defun ps-check-octal ()
  (when (and *lx-toctal* *ps-strict*)
    (lx-error *lx-tstart* "Octal literals and escapes are not allowed in strict mode")))

;;; ---- identifiers

(defun ps-ident-kind ()
  (or *lx-tk* (let ((e *lx-tesc*)) (and e (not (eq e t)) e))))

(defun ps-check-ident-kind (kind pos binding lexical)
  "Check that the identifier whose word is KIND may be used at POS, as a
reference or (BINDING) as a bound name or assignment target, of a let or
const declaration if LEXICAL."
  (case kind
    ((nil) nil)
    (:yield
     (when (or *ps-strict* *ps-in-generator*)
       (lx-error pos "Unexpected reserved word yield")))
    (:await
     (if (or *ps-in-async* *ps-in-module* *ps-await-reserved*)
         (lx-error pos "Unexpected reserved word await")
         (unless *ps-await-ident-pos* (setf *ps-await-ident-pos* pos))))
    (:let
     (when (or *ps-strict* lexical)
       (lx-error pos "let is disallowed as a lexically bound name")))
    ((:static :implements :interface :package :private :protected :public)
     (when *ps-strict*
       (lx-error pos "Unexpected strict mode reserved word")))
    ((:eval :arguments)
     (when (and binding *ps-strict*)
       (lx-error pos "Unexpected eval or arguments in strict mode")))
    ((:async :of :get :set :from :as :target :meta :constructor :prototype
      :anonymous :proto)
     nil)
    (t (lx-error pos "Unexpected reserved word"))))

(defun ps-check-ident (binding lexical)
  "Check that the current token is an identifier that may be used here and
return its name.  Does not consume the token."
  (unless (eq *lx-tt* :name) (ps-unexpected))
  (when (or *lx-tk* *lx-tesc*)
    (ps-check-ident-kind (ps-ident-kind) *lx-tstart* binding lexical))
  *lx-tv*)

(defun ps-parse-binding-ident (lexical)
  (let ((name (ps-check-ident t lexical)))
    (lx-next)
    name))

(defun ps-eval-or-arguments-p (name)
  (or (eq name *js-s-eval*) (eq name *js-s-arguments*)))

(defun ps-check-strict-name (name pos)
  "NAME was bound in code that turns out to be strict."
  (when (or (ps-eval-or-arguments-p name) (js-reserved-word-p name t))
    (lx-error pos "Unexpected eval, arguments or reserved word in strict mode")))

;;; ---- private names

(defun ps-reference-private (name pos)
  (cond (*ps-class-private*
         (push (cons name pos) (cdr *ps-class-private*)))
        ((member name *ps-outer-private-names* :test #'string=) nil)
        (t (lx-error pos "Private field must be declared in an enclosing class"))))

(defun ps-declare-private (name kind static pos)
  (when (string= name "constructor")
    (lx-error pos "Classes may not have a private field named #constructor"))
  (let ((seen (remove name (car *ps-class-private*) :key #'first :test-not #'eq)))
    (when seen
      (unless (and (null (cdr seen))
                   (let ((other (first seen)))
                     (and (eq (third other) static)
                          (or (and (eq kind :get) (eq (second other) :set))
                              (and (eq kind :set) (eq (second other) :get))))))
        (lx-error pos "Duplicate private name")))
    (push (list name kind static) (car *ps-class-private*))))

;;; ---- the cover grammar

(defun ps-cover-need-error ()
  (lx-error *ps-cover-need*
            (if *ps-cover-need-proto*
                "Duplicate __proto__ fields are not allowed in object literals"
                "Invalid shorthand property initializer")))

(defmacro ps-settle ()
  "The expression just parsed is used as an operand: it is not a pattern."
  `(progn
     (when *ps-cover-need* (ps-cover-need-error))
     (setf *ps-cover-no-assign* nil *ps-cover-no-bind* nil)))

(defun ps-simple-target-p (node)
  (case (car node)
    ((:id :member :index :private-member :super-member :super-index) t)
    (t nil)))

(defun ps-check-simple-target (node pos)
  "NODE is assigned to (not as a pattern): it must be a reference."
  (case (car node)
    (:id (when (and *ps-strict* (ps-eval-or-arguments-p (second node)))
           (lx-error pos "Unexpected eval or arguments in strict mode")))
    ((:member :index :private-member :super-member :super-index) nil)
    (t (lx-error pos "Invalid left-hand side in assignment"))))

(defun ps-check-assign-target (node pos)
  "Like PS-CHECK-SIMPLE-TARGET for =, the arithmetic assignments, ++, -- and
the head of for-in/of: in sloppy code a call is accepted there (web
compatibility; assigning to it is a ReferenceError at run time)."
  (unless (and (eq (car node) :call) (not *ps-strict*))
    (ps-check-simple-target node pos)))

(defun ps-invalid-pattern (pos)
  (lx-error pos "Invalid destructuring assignment target"))

(defun ps-to-assign-element (node pos)
  "NODE is an element of an array literal or a value of an object literal
that becomes an assignment pattern."
  (case (car node)
    (:assign
     (unless (string= (second node) "=") (ps-invalid-pattern pos))
     ;; the target was checked (and converted) when the assignment was parsed,
     ;; except the one of {a = 1}
     (when (eq (car (third node)) :id) (ps-check-simple-target (third node) pos))
     (list :default (third node) (fourth node)))
    ((:array :object) (ps-to-assign-pattern node pos))
    (t (ps-check-simple-target node pos) node)))

(defun ps-to-assign-pattern (node pos)
  "Turn the array or object literal NODE into an assignment pattern."
  (ps-with-depth
    (ecase (car node)
      (:array
       (list :array-pattern
             (ps-collecting (collect)
               (do ((elements (second node) (cdr elements)))
                   ((null elements))
                 (let ((element (car elements)))
                   (case (car element)
                     (:hole (collect element))
                     (:spread
                      (when (cdr elements) (lx-error pos "Rest element must be last element"))
                      (when (eq (car (second element)) :assign) (ps-invalid-pattern pos))
                      (collect (list :rest (ps-to-assign-element (second element) pos))))
                     (t (collect (ps-to-assign-element element pos)))))))))
      (:object
       (list :object-pattern
             (ps-collecting (collect)
               (do ((properties (second node) (cdr properties)))
                   ((null properties))
                 (let ((property (car properties)))
                   (case (car property)
                     (:prop (collect (list :prop (second property)
                                           (ps-to-assign-element (third property) pos))))
                     (:proto (collect (list :prop *js-s-proto*
                                            (ps-to-assign-element (second property) pos))))
                     (:spread
                      (when (cdr properties) (lx-error pos "Rest element must be last element"))
                      (ps-check-simple-target (second property) pos)
                      (collect (list :rest (second property))))
                     (t (ps-invalid-pattern pos)))))))))))

(defun ps-check-binding-name (name pos)
  (when (and *ps-strict* (ps-eval-or-arguments-p name))
    (lx-error pos "Unexpected eval or arguments in strict mode")))

(defun ps-to-binding (node pos)
  "Turn the expression NODE (or the assignment pattern it already became)
into a binding pattern: a parameter of an arrow function."
  (ps-with-depth
    (case (car node)
      (:id (ps-check-binding-name (second node) pos) node)
      (:assign
       (unless (string= (second node) "=") (ps-invalid-pattern pos))
       (list :default (ps-to-binding (third node) pos) (fourth node)))
      (:default (list :default (ps-to-binding (second node) pos) (third node)))
      ((:array :array-pattern)
       (list :array-pattern
             (ps-collecting (collect)
               (do ((elements (second node) (cdr elements)))
                   ((null elements))
                 (let ((element (car elements)))
                   (case (car element)
                     (:hole (collect element))
                     ((:spread :rest)
                      (when (cdr elements) (lx-error pos "Rest element must be last element"))
                      (when (member (car (second element)) '(:assign :default))
                        (ps-invalid-pattern pos))
                      (collect (list :rest (ps-to-binding (second element) pos))))
                     (t (collect (ps-to-binding element pos)))))))))
      ((:object :object-pattern)
       (list :object-pattern
             (ps-collecting (collect)
               (do ((properties (second node) (cdr properties)))
                   ((null properties))
                 (let ((property (car properties)))
                   (case (car property)
                     (:prop (collect (list :prop (second property)
                                           (ps-to-binding (third property) pos))))
                     (:proto (collect (list :prop *js-s-proto*
                                            (ps-to-binding (second property) pos))))
                     ((:spread :rest)
                      (when (cdr properties) (lx-error pos "Rest element must be last element"))
                      (unless (eq (car (second property)) :id) (ps-invalid-pattern pos))
                      (ps-check-binding-name (second (second property)) pos)
                      (collect (list :rest (second property))))
                     (t (ps-invalid-pattern pos))))))))
      (t (lx-error pos "Invalid destructuring target")))))

;;; ---- binding patterns (declarations, parameters, catch)

(defun ps-parse-binding-target (lexical)
  (case *lx-tt*
    (:lbracket (ps-with-depth (ps-parse-array-binding lexical)))
    (:lbrace (ps-with-depth (ps-parse-object-binding lexical)))
    (t (list :id (ps-parse-binding-ident lexical)))))

(defun ps-parse-binding-element (lexical)
  (let ((target (ps-parse-binding-target lexical)))
    (cond ((eq *lx-tt* :assign)
           (lx-next)
           (list :default target (ps-parse-assign nil)))
          (t target))))

(defun ps-parse-array-binding (lexical)
  (let ((start (prog1 *lx-tstart* (lx-next)))
        (elements
          (ps-collecting (collect)
            (loop
              (case *lx-tt*
                (:rbracket (return))
                (:comma (lx-next) (collect (list :hole)))
                (:ellipsis
                 (lx-next)
                 (collect (list :rest (ps-parse-binding-target lexical)))
                 (unless (eq *lx-tt* :rbracket)
                   (lx-error *lx-tstart* "Rest element must be last element"))
                 (return))
                (t
                 (collect (ps-parse-binding-element lexical))
                 (cond ((eq *lx-tt* :comma) (lx-next))
                       ((eq *lx-tt* :rbracket))
                       (t (ps-unexpected)))))))))
    (lx-next)
    (ps-note (list :array-pattern elements) start)))

(defun ps-parse-object-binding (lexical)
  (lx-next)
  (let ((properties
          (ps-collecting (collect)
            (loop
              (case *lx-tt*
                (:rbrace (return))
                (:ellipsis
                 (lx-next)
                 (collect (list :rest (list :id (ps-parse-binding-ident lexical))))
                 (unless (eq *lx-tt* :rbrace)
                   (lx-error *lx-tstart* "Rest element must be last element"))
                 (return))
                (t
                 (let ((identifier (eq *lx-tt* :name))
                       (kind (ps-ident-kind))
                       (pos *lx-tstart*))
                   (multiple-value-bind (key shape) (ps-parse-property-key)
                     (cond ((eq *lx-tt* :colon)
                            (lx-next)
                            (collect (list :prop key (ps-parse-binding-element lexical))))
                           ((and identifier (eq shape :ident))
                            (ps-check-ident-kind kind pos t lexical)
                            (cond ((eq *lx-tt* :assign)
                                   (lx-next)
                                   (collect (list :prop key
                                                  (list :default (list :id key)
                                                        (ps-parse-assign nil)))))
                                  (t (collect (list :prop key (list :id key))))))
                           (t (ps-unexpected)))))
                 (cond ((eq *lx-tt* :comma) (lx-next))
                       ((eq *lx-tt* :rbrace))
                       (t (ps-unexpected)))))))))
    (lx-next)
    (list :object-pattern properties)))

;;; ---- property names

(defun ps-parse-property-key ()
  "Parse a property name.  Returns the key (a string or (:computed expr))
and its shape: :IDENT, :STRING, :NUMBER or :COMPUTED."
  (let ((tt *lx-tt*))
    (cond ((or (eq tt :name) *lx-tk*)
           (let ((v *lx-tv*)) (lx-next) (values v :ident)))
          ((eq tt :str)
           (ps-check-octal)
           (let ((v (lx-intern *lx-tv*))) (lx-next) (values v :string)))
          ((eq tt :num)
           (ps-check-octal)
           (let ((v (lx-intern (lx-number-string *lx-tv*)))) (lx-next) (values v :number)))
          ((eq tt :bigint)
           (let ((v (lx-intern (lx-integer-string *lx-tv*)))) (lx-next) (values v :number)))
          ((eq tt :lbracket)
           (lx-next)
           (let ((e (ps-parse-assign nil)))
             (ps-expect :rbracket)
             (values (list :computed e) :computed)))
          (t (ps-unexpected)))))

;;; ---- expressions

(defun ps-parse-expression (no-in)
  "Parse an Expression (with the comma operator)."
  (let ((e (ps-parse-assign no-in)))
    (if (eq *lx-tt* :comma)
        (let ((items (list e)))
          (loop
            (unless (eq *lx-tt* :comma) (return))
            (lx-next)
            (let ((start *lx-tstart*))
              (push (ps-note-start (ps-parse-assign no-in) start) items)))
          (list :seq (nreverse items)))
        e)))

(defun ps-parse-assign (no-in)
  "Parse an AssignmentExpression that is not a pattern."
  (let ((need *ps-cover-need*) (no-assign *ps-cover-no-assign*) (no-bind *ps-cover-no-bind*))
    (setf *ps-cover-need* nil *ps-cover-no-assign* nil *ps-cover-no-bind* nil)
    (let ((e (ps-parse-assign-1 no-in)))
      (when *ps-cover-need* (ps-cover-need-error))
      (setf *ps-cover-need* need *ps-cover-no-assign* no-assign *ps-cover-no-bind* no-bind)
      e)))

(defun ps-parse-assign-raw (no-in)
  "Parse an AssignmentExpression that may become (a part of) a pattern:
what is pending about it is added to the cover variables."
  (let ((need *ps-cover-need*) (no-assign *ps-cover-no-assign*) (no-bind *ps-cover-no-bind*))
    (setf *ps-cover-need* nil *ps-cover-no-assign* nil *ps-cover-no-bind* nil)
    (let ((e (ps-parse-assign-1 no-in)))
      (when need (setf *ps-cover-need* need))
      (when no-assign (setf *ps-cover-no-assign* no-assign))
      (when no-bind (setf *ps-cover-no-bind* no-bind))
      e)))

(defun ps-parse-assign-1 (no-in)
  (when (> (incf *ps-depth*) +ps-max-depth+)
    (lx-error *lx-tstart* "Too much nesting"))
  (let ((pending '()) (result nil))
    ;; a ? b : c ? d : e ... is a loop: each turn parses what follows a colon
    (loop
      (when (and (eq *lx-tt* :name) (eq *lx-tk* :yield) *ps-in-generator*)
        (setf result (ps-parse-yield no-in))
        (return))
      (setf *ps-arrow-start* *lx-tstart* *ps-arrow-no-in* no-in)
      (let ((pos *lx-tstart*)
            (left (ps-parse-binary no-in)))
        (cond ((eq left *ps-arrow-node*)
               (setf *ps-arrow-node* nil result left)
               (return))
              ((eq *lx-tt* :question)
               (ps-settle)
               (lx-next)
               (let ((then (ps-parse-assign nil)))
                 (ps-expect :colon)
                 (push (cons left then) pending)))
              ((eq *lx-tt* :assign)
               (let ((target
                       (case (car left)
                         ((:array :object)
                          (when *ps-cover-no-assign*
                            (ps-invalid-pattern *ps-cover-no-assign*))
                          (ps-to-assign-pattern left pos))
                         (t (ps-check-assign-target left pos) left))))
                 (setf *ps-cover-need* nil *ps-cover-no-assign* nil)
                 (let ((at *lx-tstart*))
                   (lx-next)
                   (ps-note-pattern target at)
                   (setf result (ps-note (list :assign "=" target (ps-parse-assign no-in)) at))))
               (return))
              ((eq *lx-tt* :assign-op)
               (let ((op *lx-tv*))
                 (ps-settle)
                 (if (member op '("&&=" "||=" "??=") :test #'string=)
                     (ps-check-simple-target left pos)
                     (ps-check-assign-target left pos))
                 (let ((at *lx-tstart*))
                   (lx-next)
                   (setf result (ps-note (list :assign op left (ps-parse-assign no-in)) at))))
               (return))
              (t (setf result left) (return)))))
    (when pending
      (ps-settle)
      (dolist (p pending)
        (setf result (list :cond (car p) (cdr p) result))))
    (decf *ps-depth*)
    result))

(defun ps-parse-yield (no-in)
  (when *ps-in-params*
    (lx-error *lx-tstart* "Yield expression not allowed in formal parameter"))
  (unless *ps-yield-pos* (setf *ps-yield-pos* *lx-tstart*))
  (lx-next)
  (cond ((or *lx-tnl*
             (member *lx-tt* '(:rparen :rbracket :rbrace :comma :semi :colon :eof :in
                               :question :assign :assign-op :arrow)))
         (list :yield nil nil))
        ((eq *lx-tt* :star)
         (lx-next)
         (list :yield (ps-parse-assign no-in) t))
        (t (list :yield (ps-parse-assign no-in) nil))))

(defmacro ps-binop-prec (no-in)
  "Precedence of the current token as a binary operator, or 0."
  `(let ((p *lx-tprec*))
     (cond ((> p 0) p)
           ((eq *lx-tt* :instanceof) 8)
           ((and (eq *lx-tt* :in) (not ,no-in)) 8)
           (t 0))))

(defun ps-parse-binary (no-in)
  (let ((left (ps-parse-unary)))
    (if (eq left *ps-arrow-node*)
        left
        (let ((prec (ps-binop-prec no-in)))
          (declare (type fixnum prec))
          (if (= prec 0)
              left
              (ps-parse-binary-rest left prec no-in))))))

(defun ps-parse-binary-rest (left prec no-in)
  "LEFT is followed by a binary operator of precedence PREC: parse the
whole chain of operators with a stack of operands and one of operators."
  (declare (type fixnum prec))
  (ps-settle)
  (let ((operands (list left)) (ops '()) (precs '()) (coalesce nil) (logical nil))
    (macrolet ((reduce-top ()
                 `(let ((right (pop operands)) (left (pop operands))
                        (op (pop ops)) (p (pop precs)))
                    (declare (type fixnum p))
                    (when (eq (car right) :private-name) (ps-unexpected-private))
                    (push (cond ((<= p 3) (list :logical op left right))
                                ((eq (car left) :private-name)
                                 (unless (eq op *js-s-in*) (ps-unexpected-private))
                                 (list :private-in (second left) right))
                                (t (list :binary op left right)))
                          operands))))
      (loop
        (cond ((= prec 1) (setf coalesce t))
              ((<= prec 3) (setf logical t)))
        (loop
          (unless (and ops
                       (if (= prec 12)
                           (> (the fixnum (car precs)) prec)
                           (>= (the fixnum (car precs)) prec)))
            (return))
          (reduce-top))
        (push *lx-tv* ops)
        (push prec precs)
        (lx-next)
        (let ((right (ps-parse-unary)))
          (ps-settle)
          (push right operands))
        (setf prec (ps-binop-prec no-in))
        (when (= prec 0) (return)))
      (loop (unless ops (return)) (reduce-top)))
    (when (and coalesce logical)
      (lx-error *lx-tstart* "Cannot mix ?? with || or && without parentheses"))
    (let ((result (car operands)))
      (when (eq (car result) :private-name) (ps-unexpected-private))
      result)))

(defun ps-unexpected-private ()
  (lx-error *lx-tstart* "Unexpected private name"))

(defun ps-parse-unary ()
  (let ((tt *lx-tt*))
    (if (or (eq tt :plus) (eq tt :minus) (eq tt :bang) (eq tt :tilde)
            (eq tt :typeof) (eq tt :void) (eq tt :delete) (eq tt :incdec)
            (and (eq tt :name) (eq *lx-tk* :await) *ps-in-async*))
        (ps-parse-prefix-chain)
        (ps-parse-postfix))))

(defun ps-parse-prefix-chain ()
  "Parse a chain of prefix operators and its operand."
  (let ((ops '()))
    (loop
      (let ((tt *lx-tt*))
        (cond ((or (eq tt :plus) (eq tt :minus) (eq tt :bang) (eq tt :tilde)
                   (eq tt :typeof) (eq tt :void) (eq tt :delete))
               (push *lx-tv* ops)
               (lx-next))
              ((eq tt :incdec)
               (push (if (string= *lx-tv* "++") :inc :dec) ops)
               (lx-next))
              ((and (eq tt :name) (eq *lx-tk* :await) *ps-in-async*)
               (when *ps-in-params*
                 (lx-error *lx-tstart* "Await expression not allowed in formal parameter"))
               (unless *ps-await-pos* (setf *ps-await-pos* *lx-tstart*))
               (push :await ops)
               (lx-next))
              (t (return)))))
    (let ((pos *lx-tstart*)
          (e (ps-parse-postfix))
          (unary nil))
      (ps-settle)
      (when (eq (car e) :private-name) (ps-unexpected-private))
      (dolist (op ops)
        (cond ((eq op :inc)
               (ps-check-assign-target e pos)
               (setf e (list :update "++" t e) unary nil))
              ((eq op :dec)
               (ps-check-assign-target e pos)
               (setf e (list :update "--" t e) unary nil))
              ((eq op :await)
               (setf e (list :await e) unary t))
              (t
               (when (eq op *js-s-delete*)
                 (when (and *ps-strict* (eq (car e) :id))
                   (lx-error pos "Delete of an unqualified identifier in strict mode"))
                 (let ((x (if (eq (car e) :optional-chain) (second e) e)))
                   (when (member (car x) '(:private-member :optional-private-member))
                     (lx-error pos "Private fields can not be deleted"))))
               (setf e (list :unary op e) unary t))))
      (when (and unary (eq *lx-tt* :starstar))
        (lx-error *lx-tstart*
                  "Unary operator used immediately before exponentiation expression"))
      e)))

(defun ps-parse-postfix ()
  "Parse a LeftHandSideExpression and a postfix ++ or --."
  (let ((pos *lx-tstart*)
        (e (ps-parse-primary)))
    (cond ((eq e *ps-arrow-node*) e)
          (t
           (let ((tt *lx-tt*))
             (when (or (eq tt :dot) (eq tt :lparen) (eq tt :lbracket) (eq tt :qdot)
                       (eq tt :backtick))
               (ps-settle)
               (setf e (ps-parse-subscripts e nil pos))))
           (when (and (eq *lx-tt* :incdec) (not *lx-tnl*))
             (ps-settle)
             (ps-check-assign-target e pos)
             (setf e (ps-note (list :update *lx-tv* nil e) *lx-tstart*))
             (lx-next))
           e))))

(defun ps-parse-arguments ()
  "Parse ( arguments ); the current token is the parenthesis."
  (lx-next)
  (let ((args
          (ps-collecting (collect)
            (loop
              (when (eq *lx-tt* :rparen) (return))
              (cond ((eq *lx-tt* :ellipsis)
                     (lx-next)
                     (let ((start *lx-tstart*))
                       (collect (list :spread (ps-note-start (ps-parse-assign nil) start)))))
                    (t (collect (ps-parse-assign nil))))
              (cond ((eq *lx-tt* :comma) (lx-next))
                    ((eq *lx-tt* :rparen))
                    (t (ps-unexpected)))))))
    (lx-next)
    args))

(defun ps-parse-subscripts (e no-call &optional start)
  "Parse the member accesses, calls and templates that follow E.  With
NO-CALL (the callee of new), stop at a parenthesis.  START: where E starts.
The positions noted (*PS-OFFSETS*) are those where an exception is reported:
the name of a member, the bracket of an index, and for a call that of its
callee member, the start of its callee identifier or its parenthesis."
  (let ((chain nil)
        (first e)
        (member nil) (member-at nil))   ; the last :member made here, and its position
    (loop
      (case *lx-tt*
        (:dot
         (lx-next)
         (cond ((eq *lx-tt* :private-name)
                (ps-reference-private *lx-tv* *lx-tstart*)
                (setf e (list :private-member e *lx-tv*)))
               ((ps-name-token-p)
                (setf member-at *lx-tstart*
                      member (ps-note (list :member e *lx-tv*) *lx-tstart*)
                      e member))
               (t (ps-unexpected)))
         (lx-next))
        (:lparen
         (when no-call (return))
         (when (and (eq (car e) :id) (eq (second e) *js-s-eval*))
           (setf *ps-has-eval* t))
         (let ((at (cond ((and (eq e member) member-at))
                         ((and *ps-offsets* (eq (car e) :member))
                          (offset-log-recent *ps-offsets* e))
                         ((and start (eq e first) (eq (car e) :id)) start)
                         (t *lx-tstart*))))
           (setf e (ps-note (list :call e (ps-parse-arguments)) at))))
        (:lbracket
         (let ((at *lx-tstart*))
           (lx-next)
           (let ((index (ps-parse-expression nil)))
             (ps-expect :rbracket)
             (setf e (ps-note (list :index e index) at)))))
        (:qdot
         (when no-call
           (lx-error *lx-tstart* "Invalid optional chain from new expression"))
         (setf chain t)
         (lx-next)
         (case *lx-tt*
           (:lparen (setf e (list :optional-call e (ps-parse-arguments))))
           (:lbracket
            (lx-next)
            (let ((index (ps-parse-expression nil)))
              (ps-expect :rbracket)
              (setf e (list :optional-index e index))))
           (:private-name
            (ps-reference-private *lx-tv* *lx-tstart*)
            (setf e (list :optional-private-member e *lx-tv*))
            (lx-next))
           (:backtick
            (lx-error *lx-tstart* "Invalid tagged template on optional chain"))
           (t
            (unless (ps-name-token-p) (ps-unexpected))
            (setf e (list :optional-member e *lx-tv*))
            (lx-next))))
        (:backtick
         (when chain
           (lx-error *lx-tstart* "Invalid tagged template on optional chain"))
         (setf e (ps-parse-template e)))
        (t (return))))
    (if chain (list :optional-chain e) e)))

(defun ps-parse-template (tag)
  "Parse a template; the current token is its backtick."
  (let ((cooked '()) (raws '()) (exprs '()))
    (loop
      (let ((tail (lx-scan-template tag)))
        (when (and (null tag) (null *lx-tpl-cooked*))
          (lx-error *lx-tpl-error-pos* "Invalid escape sequence in template"))
        (push *lx-tpl-cooked* cooked)
        (when tag (push *lx-tpl-raw* raws))
        (when tail (return))
        (lx-next)
        (push (ps-parse-expression nil) exprs)
        (unless (eq *lx-tt* :rbrace) (ps-unexpected))))
    (lx-next)
    (if tag
        (list :tagged-template tag (nreverse cooked) (nreverse raws) (nreverse exprs))
        (list :template (nreverse cooked) (nreverse exprs)))))

(defun ps-parse-new ()
  (let ((pos *lx-tstart*))
    (lx-next)
    (cond ((eq *lx-tt* :dot)
           (lx-next)
           (unless (ps-word-p :target) (ps-unexpected))
           (unless *ps-new-target-ok*
             (lx-error pos "new.target expression is not allowed here"))
           (lx-next)
           (list :new-target))
          (t
           (when (and (eq *lx-tt* :import) (eq (lx-peek) :lparen))
             (lx-error *lx-tstart* "Cannot use new with import"))
           (let ((callee (ps-with-depth
                           (if (eq *lx-tt* :new) (ps-parse-new) (ps-parse-primary)))))
             (when (eq callee *ps-arrow-node*) (ps-unexpected))
             (ps-settle)
             (setf callee (ps-parse-subscripts callee t))
             (ps-note (list :new callee (if (eq *lx-tt* :lparen) (ps-parse-arguments) '()))
                      pos))))))

(defun ps-parse-primary ()
  (let ((tt *lx-tt*))
    (case tt
      (:name (ps-parse-identifier))
      (:num
       (ps-check-octal)
       (let ((v *lx-tv*)) (lx-next) (list :num v)))
      (:str
       (ps-check-octal)
       (let ((v *lx-tv*)) (lx-next) (list :str v)))
      (:lparen (ps-parse-paren))
      (:lbracket (ps-parse-array))
      (:lbrace (ps-parse-object))
      (:function
       (let ((start *lx-tstart*) (line *lx-tline*))
         (ps-parse-function-expression nil start line)))
      (:this (lx-next) (list :this))
      (:null (lx-next) (list :null))
      (:true (lx-next) (list :true))
      (:false (lx-next) (list :false))
      (:new (ps-parse-new))
      (:class (ps-parse-class nil nil))
      (:backtick (ps-parse-template nil))
      ((:slash :assign-op)
       (unless (or (eq tt :slash) (string= *lx-tv* "/=")) (ps-unexpected))
       (lx-rescan-regex)
       (let ((pattern *lx-tv*) (flags *lx-regex-flags*))
         (lx-next)
         (list :regex pattern flags)))
      (:bigint (let ((v *lx-tv*)) (lx-next) (list :bigint v)))
      (:super (ps-parse-super))
      (:import (ps-parse-import-expression))
      (:private-name
       (let ((name *lx-tv*))
         (ps-reference-private name *lx-tstart*)
         (lx-next)
         (unless (eq *lx-tt* :in) (ps-unexpected))
         (list :private-name name)))
      (t (ps-unexpected)))))

(defun ps-parse-super ()
  (let ((pos *lx-tstart*))
    (lx-next)
    (case *lx-tt*
      (:dot
       (unless *ps-super-prop-ok* (lx-error pos "'super' keyword unexpected here"))
       (lx-next)
       (unless (ps-name-token-p) (ps-unexpected))
       (let ((name *lx-tv*)) (lx-next) (list :super-member name)))
      (:lbracket
       (unless *ps-super-prop-ok* (lx-error pos "'super' keyword unexpected here"))
       (lx-next)
       (let ((e (ps-parse-expression nil)))
         (ps-expect :rbracket)
         (list :super-index e)))
      (:lparen
       (unless *ps-super-call-ok* (lx-error pos "'super' keyword unexpected here"))
       (list :super-call (ps-parse-arguments)))
      (t (lx-error pos "'super' keyword unexpected here")))))

(defun ps-parse-import-expression ()
  (let ((pos *lx-tstart*))
    (lx-next)
    (cond ((eq *lx-tt* :dot)
           (lx-next)
           (unless (ps-word-p :meta) (ps-unexpected))
           (unless *ps-in-module*
             (lx-error pos "Cannot use 'import.meta' outside a module"))
           (lx-next)
           (list :import-meta))
          ((eq *lx-tt* :lparen)
           (lx-next)
           ;; import(specifier) or, with import attributes, import(specifier, options)
           (let ((e (ps-parse-assign nil)) (options nil))
             (when (eq *lx-tt* :comma)
               (lx-next)
               (unless (eq *lx-tt* :rparen)
                 (setf options (ps-parse-assign nil))
                 (when (eq *lx-tt* :comma) (lx-next))))
             (ps-expect :rparen)
             (if options
                 (list :import-call e options)
                 (list :import-call e))))
          (t (lx-error pos "Cannot use import statement outside a module")))))

(defun ps-parse-identifier ()
  "Parse a primary expression that starts with an identifier: a reference,
an arrow function of one parameter, or something async."
  (let ((start *lx-tstart*) (line *lx-tline*) (name *lx-tv*))
    (when (or *lx-tk* *lx-tesc*)
      (ps-check-ident-kind (ps-ident-kind) start nil nil)
      (when (and *ps-no-arguments* (eq name *js-s-arguments*))
        (lx-error start "'arguments' is not allowed in class field initializer or static initialization block"))
      (when (eq *lx-tk* :async)
        (return-from ps-parse-identifier (ps-parse-async start line))))
    (lx-next)
    (cond ((and (eq *lx-tt* :arrow) (= start *ps-arrow-start*) (not *lx-tnl*))
           (ps-check-binding-name name start)
           (ps-parse-arrow-rest (list (list :id name)) nil start line nil))
          (t (ps-note (list :id name) start)))))

(defun ps-parse-async (start line)
  "The current token is the word async, at the start of a primary expression."
  (let ((arrow-ok (= start *ps-arrow-start*)))
    (lx-next)
    (cond ((and (eq *lx-tt* :function) (not *lx-tnl*))
           (ps-parse-function-expression t start line))
          ((and (eq *lx-tt* :name) (not *lx-tnl*) arrow-ok)
           ;; async x => ...
           (let ((pos *lx-tstart*)
                 (name (ps-check-ident t nil)))
             (when (eq name *js-s-await*)
               (lx-error pos "Unexpected reserved word await"))
             (lx-next)
             (unless (and (eq *lx-tt* :arrow) (not *lx-tnl*)) (ps-unexpected))
             (ps-parse-arrow-rest (list (list :id name)) t start line nil)))
          ((and (eq *lx-tt* :lparen) (not *lx-tnl*))
           (ps-parse-async-call arrow-ok start line))
          ((and (eq *lx-tt* :arrow) arrow-ok (not *lx-tnl*))
           (ps-parse-arrow-rest (list (list :id *js-s-async*)) nil start line nil))
          (t (list :id *js-s-async*)))))

(defun ps-parse-async-call (arrow-ok start line)
  "Parse async ( ... ): the call of a function named async or the
parameters of an async arrow function."
  (let ((need *ps-cover-need*) (no-assign *ps-cover-no-assign*) (no-bind *ps-cover-no-bind*)
        (yield-pos *ps-yield-pos*) (await-pos *ps-await-pos*)
        (await-ident-pos *ps-await-ident-pos*) (has-eval *ps-has-eval*)
        (pos *lx-tstart*) (rest-comma nil))
    (setf *ps-cover-need* nil *ps-cover-no-assign* nil *ps-cover-no-bind* nil
          *ps-yield-pos* nil *ps-await-pos* nil *ps-await-ident-pos* nil
          *ps-has-eval* nil)
    (lx-next)
    (let ((args
            (ps-collecting (collect)
              (loop
                (when (eq *lx-tt* :rparen) (return))
                (cond ((eq *lx-tt* :ellipsis)
                       (lx-next)
                       (collect (list :spread (ps-parse-assign-raw nil)))
                       (when (eq *lx-tt* :comma) (setf rest-comma t)))
                      (t (collect (ps-parse-assign-raw nil))))
                (cond ((eq *lx-tt* :comma) (lx-next))
                      ((eq *lx-tt* :rparen))
                      (t (ps-unexpected)))))))
      (lx-next)
      (cond ((and arrow-ok (eq *lx-tt* :arrow) (not *lx-tnl*))
             (when (or *ps-cover-no-bind* *ps-cover-no-assign* rest-comma)
               (lx-error (or *ps-cover-no-bind* *ps-cover-no-assign* pos)
                         "Invalid destructuring target"))
             (when (or *ps-yield-pos* *ps-await-pos* *ps-await-ident-pos*)
               (lx-error (or *ps-yield-pos* *ps-await-pos* *ps-await-ident-pos*)
                         "Yield or await expression not allowed in formal parameter"))
             (let ((params
                     (ps-collecting (collect)
                       (do ((items args (cdr items)))
                           ((null items))
                         (let ((item (car items)))
                           (cond ((eq (car item) :spread)
                                  (when (or (cdr items) (eq (car (second item)) :assign))
                                    (lx-error pos "Rest parameter must be last formal parameter"))
                                  (collect (list :rest (ps-to-binding (second item) pos))))
                                 (t (collect (ps-to-binding item pos))))))))
                   (param-eval *ps-has-eval*))
               (setf *ps-cover-need* need *ps-cover-no-assign* no-assign
                     *ps-cover-no-bind* no-bind
                     *ps-yield-pos* yield-pos *ps-await-pos* await-pos
                     *ps-await-ident-pos* await-ident-pos *ps-has-eval* has-eval)
               (ps-parse-arrow-rest params t start line param-eval)))
            (t
             (when *ps-cover-need* (ps-cover-need-error))
             (setf *ps-cover-need* need *ps-cover-no-assign* no-assign
                   *ps-cover-no-bind* no-bind
                   *ps-yield-pos* (or yield-pos *ps-yield-pos*)
                   *ps-await-pos* (or await-pos *ps-await-pos*)
                   *ps-await-ident-pos* (or await-ident-pos *ps-await-ident-pos*)
                   *ps-has-eval* (or has-eval *ps-has-eval*))
             (list :call (list :id *js-s-async*) args))))))

(defun ps-parse-paren ()
  "Parse ( ... ): a parenthesized expression or the parameters of an arrow
function."
  (let ((start *lx-tstart*) (line *lx-tline*)
        (arrow-ok (= *lx-tstart* *ps-arrow-start*))
        (need *ps-cover-need*) (no-assign *ps-cover-no-assign*) (no-bind *ps-cover-no-bind*)
        (yield-pos *ps-yield-pos*) (await-pos *ps-await-pos*) (has-eval *ps-has-eval*)
        (items '()) (rest nil) (trailing nil))
    (setf *ps-cover-need* nil *ps-cover-no-assign* nil *ps-cover-no-bind* nil
          *ps-yield-pos* nil *ps-await-pos* nil *ps-has-eval* nil)
    (lx-next)
    (loop
      (cond ((eq *lx-tt* :rparen) (return))
            ((eq *lx-tt* :ellipsis)
             (lx-next)
             (setf rest (list :rest (ps-parse-binding-target nil)))
             (unless (eq *lx-tt* :rparen)
               (lx-error *lx-tstart* "Rest parameter must be last formal parameter"))
             (return))
            (t
             (push (ps-parse-assign-raw nil) items)
             (setf trailing nil)
             (cond ((eq *lx-tt* :comma) (setf trailing *lx-tstart*) (lx-next))
                   ((eq *lx-tt* :rparen) (return))
                   (t (ps-unexpected))))))
    (let ((close *lx-tstart*))
      (lx-next)
      (cond ((and (eq *lx-tt* :arrow) arrow-ok (not *lx-tnl*))
             (when (or *ps-cover-no-bind* *ps-cover-no-assign*)
               (lx-error (or *ps-cover-no-bind* *ps-cover-no-assign*)
                         "Invalid destructuring target"))
             (when (or *ps-yield-pos* *ps-await-pos*)
               (lx-error (or *ps-yield-pos* *ps-await-pos*)
                         "Yield or await expression not allowed in formal parameter"))
             (let ((params '()) (param-eval *ps-has-eval*))
               (when rest (push rest params))
               (dolist (item items)
                 (push (ps-to-binding item start) params))
               (setf *ps-cover-need* need *ps-cover-no-assign* no-assign
                     *ps-cover-no-bind* no-bind
                     *ps-yield-pos* yield-pos *ps-await-pos* await-pos
                     *ps-has-eval* has-eval)
               (ps-parse-arrow-rest params nil start line param-eval)))
            (t
             (when (or rest trailing (null items))
               (if (eq *lx-tt* :eof)
                   (ps-unexpected)
                   (lx-error (or trailing close) "Unexpected token")))
             (when *ps-cover-need* (ps-cover-need-error))
             (let ((e (if (cdr items) (list :seq (nreverse items)) (car items))))
               (setf *ps-cover-need* need
                     *ps-cover-no-assign* (or no-assign
                                              (and (not (ps-simple-target-p e)) start))
                     *ps-cover-no-bind* (or no-bind start)
                     *ps-yield-pos* (or yield-pos *ps-yield-pos*)
                     *ps-await-pos* (or await-pos *ps-await-pos*)
                     *ps-has-eval* (or has-eval *ps-has-eval*))
               e))))))

(defun ps-parse-array ()
  (lx-next)
  (let ((elements
          (ps-collecting (collect)
            (loop
              (case *lx-tt*
                (:rbracket (return))
                (:comma (lx-next) (collect (list :hole)))
                (t
                 (cond ((eq *lx-tt* :ellipsis)
                        (lx-next)
                        (let ((start *lx-tstart*))
                          (collect (list :spread (ps-note-start (ps-parse-assign-raw nil) start))))
                        (when (and (eq *lx-tt* :comma) (not *ps-cover-no-assign*))
                          (setf *ps-cover-no-assign* *lx-tstart*)))
                       (t (collect (ps-parse-assign-raw nil))))
                 (cond ((eq *lx-tt* :comma) (lx-next))
                       ((eq *lx-tt* :rbracket))
                       (t (ps-unexpected)))))))))
    (lx-next)
    (list :array elements)))

(defun ps-parse-object ()
  (lx-next)
  (let* ((proto nil)
         (properties
           (ps-collecting (collect)
             (loop
               (when (eq *lx-tt* :rbrace) (return))
               (cond
                 ((eq *lx-tt* :ellipsis)
                  (lx-next)
                  (collect (list :spread (ps-parse-assign-raw nil)))
                  (when (and (eq *lx-tt* :comma) (not *ps-cover-no-assign*))
                    (setf *ps-cover-no-assign* *lx-tstart*)))
                 (t
                  (let ((start *lx-tstart*) (line *lx-tline*)
                        (async nil) (generator nil) (accessor nil)
                        (key nil) (shape nil)
                        (identifier nil) (kind nil))
                    (flet ((key-follows-p ()
                             (not (member *lx-tt* '(:lparen :colon :comma :rbrace :assign)))))
                      (cond ((eq *lx-tt* :star) (setf generator t) (lx-next))
                            ((ps-word-p :async)
                             (setf identifier t kind :async)
                             (lx-next)
                             (cond ((key-follows-p)
                                    (when *lx-tnl* (ps-unexpected))
                                    (setf async t identifier nil)
                                    (when (eq *lx-tt* :star) (setf generator t) (lx-next)))
                                   (t (setf key *js-s-async* shape :ident))))
                            ((or (ps-word-p :get) (ps-word-p :set))
                             (let ((word *lx-tk*) (name *lx-tv*))
                               (setf identifier t kind word)
                               (lx-next)
                               (cond ((key-follows-p) (setf accessor word identifier nil))
                                     (t (setf key name shape :ident))))))
                      (unless key
                        (setf identifier (eq *lx-tt* :name) kind (ps-ident-kind))
                        (multiple-value-setq (key shape) (ps-parse-property-key))))
                    (cond
                      ((or async generator accessor (eq *lx-tt* :lparen))
                       (unless (eq *lx-tt* :lparen) (ps-unexpected))
                       (let ((f (ps-parse-function-rest
                                 nil (case accessor (:get :getter) (:set :setter) (t :method))
                                 generator async start line)))
                         (collect (list (case accessor (:get :get) (:set :set) (t :method))
                                        key f))))
                      ((eq *lx-tt* :colon)
                       (lx-next)
                       (let ((value (ps-parse-assign-raw nil)))
                         (cond ((and (eq key *js-s-proto*) (not (eq shape :computed)))
                                (when (and proto (not *ps-cover-need*))
                                  (setf *ps-cover-need* start *ps-cover-need-proto* t))
                                (setf proto t)
                                (collect (list :proto value)))
                               (t (collect (list :prop key value))))))
                      ((and identifier (eq shape :ident))
                       ;; shorthand: {a} or, in a pattern only, {a = 1}
                       (ps-check-ident-kind kind start nil nil)
                       (when (and *ps-no-arguments* (eq key *js-s-arguments*))
                         (lx-error start "'arguments' is not allowed in class field initializer or static initialization block"))
                       (cond ((eq *lx-tt* :assign)
                              (unless *ps-cover-need*
                                (setf *ps-cover-need* *lx-tstart* *ps-cover-need-proto* nil))
                              (lx-next)
                              (collect (list :prop key
                                             (list :assign "=" (ps-note (list :id key) start)
                                                   (ps-parse-assign nil)))))
                             (t (collect (list :prop key (ps-note (list :id key) start))))))
                      (t (ps-unexpected))))))
               (cond ((eq *lx-tt* :comma) (lx-next))
                     ((eq *lx-tt* :rbrace))
                     (t (ps-unexpected)))))))
    (lx-next)
    (list :object properties)))
