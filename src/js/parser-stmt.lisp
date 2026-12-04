;;;; The parser of the JavaScript engine: functions, classes, statements,
;;;; modules and the entry points.  See parser.lisp.

(defpackage :clairn/js/parser-stmt
  (:use :cl :clairn.util)
  (:import-from :clairn/js/lexer #:*js-s-anonymous* #:*js-s-async* #:*js-s-constructor*
                #:*js-s-default* #:*js-s-prototype* #:*lx-end* #:*lx-last-end* #:*lx-line*
                #:*lx-pos* #:*lx-tend* #:*lx-tk* #:*lx-tline* #:*lx-tnl* #:*lx-toctal*
                #:*lx-tstart* #:*lx-tt* #:*lx-tv* #:lx-colon-follows-p #:lx-error #:lx-intern
                #:lx-js-string #:lx-line-column #:lx-next #:lx-peek #:lx-skip-hashbang
                #:lx-with-source)
  (:import-from :clairn/js/parser #:*ps-arrow-no-in* #:*ps-arrow-node* #:*ps-arrow-start*
                #:*ps-await-ident-pos* #:*ps-await-pos* #:*ps-await-reserved* #:*ps-class-private*
                #:*ps-cover-need* #:*ps-cover-need-proto* #:*ps-cover-no-assign*
                #:*ps-cover-no-bind* #:*ps-depth* #:*ps-has-eval* #:*ps-in-async*
                #:*ps-in-function* #:*ps-in-generator* #:*ps-in-loop* #:*ps-in-module*
                #:*ps-in-params* #:*ps-in-switch* #:*ps-labels* #:*ps-new-target-ok*
                #:*ps-no-arguments* #:*ps-offsets* #:*ps-outer-private-names* #:*ps-strict*
                #:*ps-super-call-ok* #:*ps-super-prop-ok* #:*ps-yield-pos* #:+ps-max-depth+
                #:offset-log-count #:offset-log-index-after #:ps-check-assign-target
                #:ps-check-ident #:ps-check-ident-kind #:ps-check-strict-name #:ps-collecting
                #:ps-cover-need-error #:ps-declare-private #:ps-expect #:ps-ident-kind
                #:ps-invalid-pattern #:ps-name-token-p #:ps-note #:ps-note-pattern #:ps-note-start
                #:ps-parse-arrow-rest #:ps-parse-assign #:ps-parse-assign-raw
                #:ps-parse-binding-element #:ps-parse-binding-ident #:ps-parse-binding-target
                #:ps-parse-class #:ps-parse-expression #:ps-parse-function-expression
                #:ps-parse-function-rest #:ps-parse-primary #:ps-parse-property-key
                #:ps-parse-subscripts #:ps-semicolon #:ps-settle #:ps-to-assign-pattern
                #:ps-unexpected #:ps-with-depth #:ps-word-p)
  (:export #:parse-function-constructor #:parse-module #:parse-script))
(in-package :clairn/js/parser-stmt)

;;; ---- functions

(defun ps-pattern-names (pattern names)
  "The names PATTERN binds, pushed onto NAMES."
  (case (car pattern)
    (:id (cons (second pattern) names))
    ((:default :rest) (ps-pattern-names (second pattern) names))
    (:array-pattern
     (dolist (element (second pattern) names)
       (unless (eq (car element) :hole)
         (setf names (ps-pattern-names element names)))))
    (:object-pattern
     (dolist (property (second pattern) names)
       (setf names (ps-pattern-names (if (eq (car property) :prop)
                                         (third property)
                                         (second property))
                                     names))))
    (t names)))

(defun ps-check-params (params simple strict outer-strict no-duplicates pos)
  "The early errors of the parameter list PARAMS of a function whose body is
parsed: duplicates where they are forbidden and, when a directive made the
function strict, the names that strict code may not bind."
  (when (and params (or strict no-duplicates (not simple)))
    (let ((names '()))
      (dolist (param params)
        (setf names (ps-pattern-names param names)))
      (if (< (length names) 32)
          (do ((rest names (cdr rest)))
              ((null rest))
            (when (member (car rest) (cdr rest) :test #'eq)
              (lx-error pos "Duplicate parameter name not allowed in this context")))
          (let ((table (make-hash-table :test 'equal)))
            (dolist (name names)
              (when (gethash name table)
                (lx-error pos "Duplicate parameter name not allowed in this context"))
              (setf (gethash name table) t))))
      (when (and strict (not outer-strict))
        (dolist (name names)
          (ps-check-strict-name name pos))))))

(defun ps-log-range (start)
  "The plist that gives a node starting at START its entries in the log of
the offsets (see OFFSET-LOG), or NIL."
  (let ((log *ps-offsets*))
    (and log
         (list :log log
               :log-start (offset-log-index-after log start)
               :log-end (offset-log-count log)))))

(defun ps-make-function (name params body kind generator async strict simple start end line)
  (list* :function name params body
         :kind kind :generator (and generator t) :async (and async t)
         :strict (and strict t) :simple (and simple t)
         :start start :end end :line line
         (append (if *ps-has-eval* (list :eval t) '()) (ps-log-range start))))

(defun ps-parse-formal-params (end)
  "Parse the formal parameters up to the token END (:RPAREN, after an
opening parenthesis that is the current token, or :EOF).  Returns the list
and whether it is simple."
  (let* ((paren *lx-tstart*)
         (simple t)
         (params
           (ps-collecting (collect)
             (when (eq end :rparen) (lx-next))
             (loop
               (cond ((eq *lx-tt* end) (return))
                     ((eq *lx-tt* :ellipsis)
                      (lx-next)
                      (setf simple nil)
                      (collect (list :rest (ps-note-pattern (ps-parse-binding-target nil) paren)))
                      (unless (eq *lx-tt* end)
                        (lx-error *lx-tstart* "Rest parameter must be last formal parameter"))
                      (return))
                     (t
                      (let ((param (ps-note-pattern (ps-parse-binding-element nil) paren)))
                        (unless (eq (car param) :id) (setf simple nil))
                        (collect param))
                      (cond ((eq *lx-tt* :comma) (lx-next))
                            ((eq *lx-tt* end))
                            (t (ps-unexpected)))))))))
    (when (eq end :rparen) (lx-next))
    (values params simple)))

(defun ps-parse-function-body (simple)
  (unless (eq *lx-tt* :lbrace) (ps-unexpected))
  (lx-next)
  (let ((body (ps-parse-statement-list :rbrace (if simple :simple :non-simple))))
    (lx-next)
    body))

(defmacro ps-with-function-context ((kind generator async) &body body)
  `(let ((*ps-depth* (+ *ps-depth* 3))
         (*ps-strict* *ps-strict*)
         (*ps-in-function* t)
         (*ps-in-generator* ,generator)
         (*ps-in-async* ,async)
         (*ps-await-reserved* nil)
         (*ps-in-params* t)
         (*ps-new-target-ok* t)
         (*ps-super-prop-ok* (not (eq ,kind :normal)))
         (*ps-super-call-ok* (eq ,kind :derived-constructor))
         (*ps-no-arguments* nil)
         (*ps-labels* '()) (*ps-in-loop* nil) (*ps-in-switch* nil)
         (*ps-yield-pos* nil) (*ps-await-pos* nil) (*ps-await-ident-pos* nil)
         (*ps-has-eval* nil))
     ,@body))

(defun ps-parse-function-rest (name kind generator async start line)
  "Parse the parameters and the body of a function; the current token is
the parenthesis.  Returns the :function node."
  (unless (eq *lx-tt* :lparen) (ps-unexpected))
  (let ((outer-strict *ps-strict*) (pos *lx-tstart*))
    (ps-with-function-context (kind generator async)
      (multiple-value-bind (params simple) (ps-parse-formal-params :rparen)
        (case kind
          (:getter
           (when params (lx-error pos "Getter must not have any formal parameters")))
          (:setter
           (unless (and params (null (cdr params)) (not (eq (car (first params)) :rest)))
             (lx-error pos "Setter must have exactly one formal parameter"))))
        (setf *ps-in-params* nil)
        (let ((body (ps-parse-function-body simple))
              (strict *ps-strict*))
          (ps-check-params params simple strict outer-strict (not (eq kind :normal)) pos)
          (when (and name strict (not outer-strict))
            (ps-check-strict-name name start))
          (ps-make-function name params body kind generator async strict simple
                            start *lx-last-end* line))))))

(defun ps-parse-arrow-rest (params async start line param-eval)
  "Parse => and the body of the arrow function whose parameters are PARAMS."
  (lx-next)
  (let ((outer-strict *ps-strict*)
        (no-in *ps-arrow-no-in*)
        (simple (every (lambda (p) (eq (car p) :id)) params))
        (node nil))
    (let ((*ps-depth* (+ *ps-depth* 3))
          (*ps-strict* *ps-strict*)
          (*ps-in-function* t)
          (*ps-in-generator* nil)
          (*ps-in-async* async)
          (*ps-await-reserved* nil)
          (*ps-in-params* nil)
          (*ps-labels* '()) (*ps-in-loop* nil) (*ps-in-switch* nil)
          (*ps-yield-pos* nil) (*ps-await-pos* nil) (*ps-await-ident-pos* nil)
          (*ps-has-eval* param-eval))
      (let ((body (if (eq *lx-tt* :lbrace)
                      (ps-parse-function-body simple)
                      (let ((start *lx-tstart*)
                            (ret (list :return (ps-parse-assign no-in))))
                        (ps-note ret start)
                        (list ret)))))
        (ps-check-params params simple *ps-strict* outer-strict t start)
        (setf node (ps-make-function nil params body :arrow nil async *ps-strict* simple
                                     start *lx-last-end* line))))
    (setf *ps-arrow-node* node)
    node))

(defun ps-parse-function-expression (async start line)
  "Parse a function expression; the current token is the word function."
  (lx-next)
  (let ((generator (when (eq *lx-tt* :star) (lx-next) t))
        (name nil))
    (when (eq *lx-tt* :name)
      (let ((*ps-in-generator* generator) (*ps-in-async* async) (*ps-await-reserved* nil))
        (setf name (ps-parse-binding-ident nil))))
    (ps-parse-function-rest name :normal generator async start line)))

(defun ps-parse-function-declaration (async start line default)
  "Parse a function declaration; the current token is the word function.
Returns the :function-declaration node and whether it is a generator."
  (lx-next)
  (let ((generator (when (eq *lx-tt* :star) (lx-next) t))
        (name nil))
    (cond ((eq *lx-tt* :name) (setf name (ps-parse-binding-ident nil)))
          ((not default) (ps-unexpected)))
    (values (list :function-declaration
                  (ps-parse-function-rest name :normal generator async start line))
            generator)))

;;; ---- classes

(defvar *ps-class-has-constructor* nil)
(defvar *ps-class-eval* nil)

(defun ps-parse-lhs ()
  "Parse a LeftHandSideExpression (the heritage of a class)."
  (let ((need *ps-cover-need*) (no-assign *ps-cover-no-assign*) (no-bind *ps-cover-no-bind*))
    (setf *ps-cover-need* nil *ps-cover-no-assign* nil *ps-cover-no-bind* nil
          *ps-arrow-start* -1)
    (let ((e (ps-parse-primary)))
      (ps-settle)
      (setf e (ps-parse-subscripts e nil))
      (setf *ps-cover-need* need *ps-cover-no-assign* no-assign *ps-cover-no-bind* no-bind)
      e)))

(defun ps-parse-field-initializer ()
  (let ((*ps-in-generator* nil) (*ps-in-async* nil) (*ps-await-reserved* nil)
        (*ps-in-params* nil)
        (*ps-new-target-ok* t) (*ps-super-prop-ok* t) (*ps-super-call-ok* nil)
        (*ps-no-arguments* t)
        (*ps-yield-pos* nil) (*ps-await-pos* nil) (*ps-await-ident-pos* nil)
        (*ps-has-eval* nil))
    (let ((e (ps-parse-assign nil)))
      (when *ps-has-eval* (setf *ps-class-eval* t))
      e)))

(defun ps-parse-static-block ()
  "Parse the body of a class static block; the current token is its brace."
  (lx-next)
  (let ((*ps-in-function* nil) (*ps-in-generator* nil) (*ps-in-async* nil)
        (*ps-await-reserved* t) (*ps-in-params* nil)
        (*ps-new-target-ok* t) (*ps-super-prop-ok* t) (*ps-super-call-ok* nil)
        (*ps-no-arguments* t)
        (*ps-labels* '()) (*ps-in-loop* nil) (*ps-in-switch* nil)
        (*ps-yield-pos* nil) (*ps-await-pos* nil) (*ps-await-ident-pos* nil)
        (*ps-has-eval* nil))
    (let ((body (ps-parse-statement-list :rbrace nil)))
      (when *ps-has-eval* (setf *ps-class-eval* t))
      (lx-next)
      body)))

(defun ps-parse-class-member (derived)
  (let ((start *lx-tstart*) (line *lx-tline*)
        (static nil) (async nil) (generator nil) (accessor nil)
        (key nil) (shape nil) (key-pos *lx-tstart*))
    (flet ((key-here-p ()
             ;; the word just read was the name of the member
             (member *lx-tt* '(:lparen :assign :semi :rbrace :eof))))
      (when (ps-word-p :static)
        (let ((name *lx-tv*))
          (lx-next)
          (cond ((key-here-p) (setf key name shape :ident))
                ((eq *lx-tt* :lbrace)
                 (return-from ps-parse-class-member
                   (list :member :static-block nil (ps-parse-static-block) t)))
                (t (setf static t start *lx-tstart* line *lx-tline* key-pos *lx-tstart*)))))
      (when (and (null key) (ps-word-p :async))
        (let ((name *lx-tv*))
          (lx-next)
          (if (or (key-here-p) *lx-tnl*)
              (setf key name shape :ident)
              (setf async t))))
      (unless key
        (when (eq *lx-tt* :star) (setf generator t) (lx-next))
        (when (and (not async) (not generator) (or (ps-word-p :get) (ps-word-p :set)))
          (let ((word *lx-tk*) (name *lx-tv*))
            (lx-next)
            (if (or (key-here-p) (eq *lx-tt* :star))
                (setf key name shape :ident)
                (setf accessor word))))
        (unless key
          (setf key-pos *lx-tstart*)
          (cond ((eq *lx-tt* :private-name)
                 (setf key (list :private *lx-tv*) shape :private)
                 (lx-next))
                (t (multiple-value-setq (key shape) (ps-parse-property-key)))))))
    (let ((plain (or (eq shape :ident) (eq shape :string))))
      (cond
        ((eq *lx-tt* :lparen)
         (when (eq shape :private)
           (ps-declare-private (second key) (or accessor :method) static key-pos))
         (cond ((and plain (not static) (eq key *js-s-constructor*))
                (when (or async generator accessor)
                  (lx-error key-pos "Class constructor may not be an accessor, generator or async"))
                (when *ps-class-has-constructor*
                  (lx-error key-pos "A class may only have one constructor"))
                (setf *ps-class-has-constructor* t)
                (list :member :constructor key
                      (ps-parse-function-rest
                       nil (if derived :derived-constructor :constructor) nil nil start line)
                      nil))
               (t
                (when (and plain static (eq key *js-s-prototype*))
                  (lx-error key-pos "Classes may not have a static property named prototype"))
                (list :member (case accessor (:get :get) (:set :set) (t :method)) key
                      (ps-parse-function-rest
                       nil (case accessor (:get :getter) (:set :setter) (t :method))
                       generator async start line)
                      static))))
        (t
         (when (or async generator accessor) (ps-unexpected))
         (when (and plain (or (eq key *js-s-constructor*)
                              (and static (eq key *js-s-prototype*))))
           (lx-error key-pos "Classes may not have a field named constructor or prototype"))
         (when (eq shape :private)
           (ps-declare-private (second key) :field static key-pos))
         (let ((init (when (eq *lx-tt* :assign)
                       (lx-next)
                       (ps-parse-field-initializer))))
           (ps-semicolon)
           (list :member :field key init static)))))))

(defun ps-parse-class (declaration default)
  "Parse a class; the current token is the word class.  Returns the :class
node."
  (ps-with-depth
    (let ((start *lx-tstart*) (name nil) (heritage nil)
          (outer *ps-class-private*)
          (record (cons '() '())))
      (lx-next)
      (let ((*ps-strict* t) (*ps-class-has-constructor* nil) (*ps-class-eval* nil))
        (cond ((eq *lx-tt* :name) (setf name (ps-parse-binding-ident nil)))
              ((and declaration (not default)) (ps-unexpected)))
        (when (eq *lx-tt* :extends)
          (lx-next)
          (setf heritage (ps-parse-lhs)))
        (unless (eq *lx-tt* :lbrace) (ps-unexpected))
        (lx-next)
        (let ((members
                (let ((*ps-class-private* record))
                  (ps-collecting (collect)
                    (loop
                      (case *lx-tt*
                        (:rbrace (return))
                        (:semi (lx-next))
                        (t (collect (ps-parse-class-member heritage)))))))))
          ;; the references to private names the class does not declare
          (dolist (reference (cdr record))
            (unless (member (car reference) (car record) :key #'first :test #'eq)
              (cond (outer (push reference (cdr outer)))
                    ((member (car reference) *ps-outer-private-names* :test #'string=))
                    (t (lx-error (cdr reference)
                                 "Private field must be declared in an enclosing class")))))
          (lx-next)
          (list* :class name heritage members
                 :start start :end *lx-last-end*
                 (if *ps-class-eval* (list :eval t) '())))))))

;;; ---- statements

(defun ps-parse-statement-list (end directives)
  "Parse statements up to the token END (not consumed).  DIRECTIVES is NIL,
or says that the list starts with a directive prologue: :PROGRAM, :SIMPLE
(a function with a simple parameter list) or :NON-SIMPLE."
  (let ((prologue directives) (octal-pos nil))
    (ps-collecting (collect)
      (loop
        (when (eq *lx-tt* end) (return))
        (when (eq *lx-tt* :eof) (ps-unexpected))
        (cond ((and prologue (eq *lx-tt* :str))
               (let ((pos *lx-tstart*)
                     (len (- *lx-tend* *lx-tstart*))
                     (octal *lx-toctal*)
                     (stmt (ps-parse-statement nil)))
                 (cond ((and (eq (car stmt) :expr) (eq (car (second stmt)) :str))
                        (when (and octal (not octal-pos)) (setf octal-pos pos))
                        (when (and (= len 12) (string= (second (second stmt)) "use strict"))
                          (when (eq directives :non-simple)
                            (lx-error pos "Illegal 'use strict' directive in function with non-simple parameter list"))
                          (when octal-pos
                            (lx-error octal-pos "Octal literals and escapes are not allowed in strict mode"))
                          (setf *ps-strict* t)))
                       (t (setf prologue nil)))
                 (collect stmt)))
              (t
               (setf prologue nil)
               (collect (ps-parse-statement nil))))))))

(defun ps-parse-block ()
  "Parse { statements }; returns the list of statements."
  (unless (eq *lx-tt* :lbrace) (ps-unexpected))
  (lx-next)
  (let ((body (ps-parse-statement-list :rbrace nil)))
    (lx-next)
    body))

(defun ps-parse-expression-statement ()
  (let ((e (ps-parse-expression nil)))
    (ps-semicolon)
    (list :expr e)))

(defun ps-parse-declarations (kind no-in for-head)
  "Parse the declarations of a var, let or const; returns the list of
(pattern init).  In the head of a for (FOR-HEAD), missing initializers are
the caller's business."
  (let ((lexical (not (eq kind :var))))
    (ps-collecting (collect)
      (loop
        (let* ((pos *lx-tstart*)
               (target (ps-parse-binding-target lexical))
              (init (when (eq *lx-tt* :assign)
                      (lx-next)
                      ;; an exception taking the value apart is reported
                      ;; where the initializer starts
                      (ps-note-pattern target *lx-tstart*)
                      (ps-parse-assign no-in))))
          (unless (or init for-head)
            (when (or (eq kind :const) (not (eq (car target) :id)))
              (lx-error pos "Missing initializer in declaration")))
          (collect (list target init)))
        (if (eq *lx-tt* :comma) (lx-next) (return))))))

(defun ps-parse-var-statement (kind)
  (lx-next)
  (let ((declarations (ps-parse-declarations kind nil nil)))
    (ps-semicolon)
    (list :var kind declarations)))

(defun ps-parse-if ()
  "Parse an if statement; an else-if chain is a loop."
  (let ((pairs '()) (else nil))
    (loop
      (lx-next)
      (ps-expect :lparen)
      (let ((test (ps-parse-expression nil)))
        (ps-expect :rparen)
        (push (cons test (ps-parse-statement :if)) pairs))
      (cond ((eq *lx-tt* :else)
             (lx-next)
             (unless (eq *lx-tt* :if)
               (setf else (ps-parse-statement :if))
               (return)))
            (t (return))))
    (dolist (pair pairs)
      (setf else (list :if (car pair) (cdr pair) else)))
    else))

(defun ps-parse-loop-body ()
  (let ((*ps-in-loop* t))
    (ps-parse-statement :sub)))

(defun ps-parse-for-in-of (left await)
  "Parse the rest of a for-in or for-of statement, from the word in or of."
  (cond ((eq *lx-tt* :in)
         (when await (ps-unexpected))
         (lx-next)
         (let ((right (ps-parse-expression nil)))
           (ps-expect :rparen)
           (list :for-in left right (ps-parse-loop-body))))
        (t
         (lx-next)
         (let* ((start *lx-tstart*)
                (right (ps-note-start (ps-parse-assign nil) start)))
           (ps-expect :rparen)
           (list :for-of left right (ps-parse-loop-body) await)))))

(defun ps-let-declaration-p ()
  "The current token is the word let: true when a declaration starts there."
  (let ((next (lx-peek)))
    (or (eq next :name) (eq next :lbracket) (eq next :lbrace))))

(defun ps-parse-for ()
  (lx-next)
  (let ((await nil) (init nil))
    (when (ps-word-p :await)
      (unless *ps-in-async* (ps-unexpected))
      (setf await t)
      (lx-next))
    (ps-expect :lparen)
    (let ((tt *lx-tt*))
      (cond
        ((eq tt :semi))
        ((or (eq tt :var) (eq tt :const)
             (and (ps-word-p :let) (ps-let-declaration-p)))
         (let ((kind (cond ((eq tt :var) :var) ((eq tt :const) :const) (t :let)))
               (pos *lx-tstart*))
           (lx-next)
           (let ((declarations (ps-parse-declarations kind t t)))
             (when (and (null (cdr declarations))
                        (or (ps-word-p :of) (eq *lx-tt* :in)))
               (let ((declaration (first declarations)))
                 (when (second declaration)
                   ;; Annex B: for (var x = 1 in o)
                   (unless (and (eq kind :var) (eq *lx-tt* :in) (not *ps-strict*)
                                (eq (car (first declaration)) :id))
                     (lx-error pos "for-in or for-of loop variable declaration may not have an initializer"))))
               (return-from ps-parse-for
                 (ps-parse-for-in-of (list :var kind declarations) await)))
             (dolist (declaration declarations)
               (unless (second declaration)
                 (when (or (eq kind :const) (not (eq (car (first declaration)) :id)))
                   (lx-error pos "Missing initializer in declaration"))))
             (setf init (list :var kind declarations)))))
        (t
         (let ((starts-with-let (ps-word-p :let))
               (pos *lx-tstart*)
               (need *ps-cover-need*) (no-assign *ps-cover-no-assign*)
               (no-bind *ps-cover-no-bind*))
           (setf *ps-cover-need* nil *ps-cover-no-assign* nil *ps-cover-no-bind* nil)
           (let ((e (if (and await (ps-word-p :async) (eq (nth-value 1 (lx-peek)) :of))
                        (progn (lx-next) (list :id *js-s-async*))
                        (ps-parse-assign-raw t))))
             (when (or (ps-word-p :of) (eq *lx-tt* :in))
               (when (and starts-with-let (not (eq *lx-tt* :in)))
                 (lx-error pos "The left-hand side of a for-of loop may not be 'let'"))
               (let ((left (case (car e)
                             ((:array :object)
                              (when *ps-cover-no-assign*
                                (ps-invalid-pattern *ps-cover-no-assign*))
                              (ps-to-assign-pattern e pos))
                             (t (ps-check-assign-target e pos) e))))
                 (setf *ps-cover-need* need *ps-cover-no-assign* no-assign
                       *ps-cover-no-bind* no-bind)
                 (return-from ps-parse-for (ps-parse-for-in-of left await))))
             (when *ps-cover-need* (ps-cover-need-error))
             (setf *ps-cover-need* need *ps-cover-no-assign* no-assign
                   *ps-cover-no-bind* no-bind)
             (when (eq *lx-tt* :comma)
               (let ((items (list e)))
                 (loop
                   (unless (eq *lx-tt* :comma) (return))
                   (lx-next)
                   (push (ps-parse-assign t) items))
                 (setf e (list :seq (nreverse items)))))
             (setf init e))))))
    (when await (ps-unexpected))
    (ps-expect :semi)
    (let ((test (if (eq *lx-tt* :semi) nil (ps-parse-expression nil))))
      (ps-expect :semi)
      (let ((update (if (eq *lx-tt* :rparen) nil (ps-parse-expression nil))))
        (ps-expect :rparen)
        (list :for init test update (ps-parse-loop-body))))))

(defun ps-parse-try ()
  (lx-next)
  (let ((body (ps-parse-block)) (handler nil) (finalizer nil))
    (when (eq *lx-tt* :catch)
      (lx-next)
      (let ((param (when (eq *lx-tt* :lparen)
                     (lx-next)
                     (prog1 (ps-parse-binding-target nil)
                       (ps-expect :rparen)))))
        (setf handler (cons param (ps-parse-block)))))
    (when (eq *lx-tt* :finally)
      (lx-next)
      (setf finalizer (cons :finally (ps-parse-block))))
    (unless (or handler finalizer)
      (lx-error *lx-tstart* "Missing catch or finally after try"))
    (list :try body handler finalizer)))

(defun ps-parse-switch ()
  (lx-next)
  (ps-expect :lparen)
  (let ((discriminant (ps-parse-expression nil)) (default nil))
    (ps-expect :rparen)
    (ps-expect :lbrace)
    (let ((cases
            (let ((*ps-in-switch* t))
              (ps-collecting (collect)
                (loop
                  (let ((test nil))
                    (case *lx-tt*
                      (:rbrace (return))
                      (:case (lx-next) (setf test (ps-parse-expression nil)))
                      (:default
                       (when default
                         (lx-error *lx-tstart* "More than one default clause in switch statement"))
                       (setf default t)
                       (lx-next))
                      (t (ps-unexpected)))
                    (ps-expect :colon)
                    (collect
                     (cons test
                           (ps-collecting (collect-statement)
                             (loop
                               (when (member *lx-tt* '(:case :default :rbrace)) (return))
                               (collect-statement (ps-parse-statement nil))))))))))))
      (lx-next)
      (list :switch discriminant cases))))

(defun ps-parse-labeled (ctx)
  "Parse a labelled statement; the current token is an identifier followed
by a colon."
  (let ((entries '()))
    (loop
      (let ((pos *lx-tstart*)
            (name (ps-check-ident nil nil)))
        (when (or (assoc name *ps-labels* :test #'eq) (assoc name entries :test #'eq))
          (lx-error pos "Label has already been declared"))
        (push (cons name nil) entries))
      (lx-next)
      (lx-next)
      (unless (and (eq *lx-tt* :name) (lx-colon-follows-p)) (return)))
    (when (member *lx-tt* '(:for :while :do))
      (dolist (entry entries) (setf (cdr entry) t)))
    (let ((body
            (let ((*ps-labels* (append entries *ps-labels*)))
              (cond ((eq *lx-tt* :function)
                     (when (or ctx *ps-strict*)
                       (lx-error *lx-tstart* "In strict mode code or as the body of a statement, functions can not be labelled"))
                     (multiple-value-bind (declaration generator)
                         (ps-parse-function-declaration nil *lx-tstart* *lx-tline* nil)
                       (when generator
                         (lx-error *lx-tstart* "Generators can not be labelled"))
                       declaration))
                    (t (ps-parse-statement (or ctx :sub)))))))
      (dolist (entry entries)
        (setf body (list :labeled (car entry) body)))
      body)))

(defun ps-parse-break-continue (continue)
  (let ((pos *lx-tstart*) (label nil))
    (lx-next)
    (cond ((and (eq *lx-tt* :name) (not *lx-tnl*))
           (setf label *lx-tv*)
           (let ((entry (assoc label *ps-labels* :test #'eq)))
             (unless entry (lx-error *lx-tstart* "Undefined label"))
             (when (and continue (not (cdr entry)))
               (lx-error *lx-tstart* "Illegal continue statement: the label does not denote an iteration statement")))
           (lx-next))
          (continue
           (unless *ps-in-loop* (lx-error pos "Illegal continue statement")))
          (t
           (unless (or *ps-in-loop* *ps-in-switch*) (lx-error pos "Illegal break statement"))))
    (ps-semicolon)
    (list (if continue :continue :break) label)))

(defun ps-parse-statement (ctx)
  "Parse a statement.  CTX is NIL for an item of a statement list (where
declarations are allowed), :IF for the body of an if, :SUB for another
single-statement body."
  (when (> (incf *ps-depth*) +ps-max-depth+)
    (lx-error *lx-tstart* "Too much nesting"))
  (let ((start *lx-tstart*)
        (node
          (prog1
      (case *lx-tt*
        (:lbrace (list :block (ps-parse-block)))
        (:semi (lx-next) (list :empty))
        (:var (ps-parse-var-statement :var))
        (:const
         (when ctx (lx-error *lx-tstart* "Lexical declaration cannot appear in a single-statement context"))
         (ps-parse-var-statement :const))
        (:if (ps-parse-if))
        (:for (ps-parse-for))
        (:while
         (lx-next)
         (ps-expect :lparen)
         (let ((test (ps-parse-expression nil)))
           (ps-expect :rparen)
           (list :while test (ps-parse-loop-body))))
        (:do
         (lx-next)
         (let ((body (ps-parse-loop-body)))
           (ps-expect :while)
           (ps-expect :lparen)
           (let ((test (ps-parse-expression nil)))
             (ps-expect :rparen)
             (when (eq *lx-tt* :semi) (lx-next))
             (list :do-while body test))))
        (:return
         (unless *ps-in-function* (lx-error *lx-tstart* "Illegal return statement"))
         (lx-next)
         (let ((e (if (or *lx-tnl* (member *lx-tt* '(:semi :rbrace :eof)))
                      nil
                      (ps-parse-expression nil))))
           (ps-semicolon)
           (list :return e)))
        (:break (ps-parse-break-continue nil))
        (:continue (ps-parse-break-continue t))
        (:throw
         (lx-next)
         (when *lx-tnl* (lx-error *lx-tstart* "Illegal newline after throw"))
         (let ((e (ps-parse-expression nil)))
           (ps-semicolon)
           (list :throw e)))
        (:try (ps-parse-try))
        (:switch (ps-parse-switch))
        (:with
         (when *ps-strict* (lx-error *lx-tstart* "Strict mode code may not include a with statement"))
         (lx-next)
         (ps-expect :lparen)
         (let ((object (ps-parse-expression nil)))
           (ps-expect :rparen)
           (list :with object (ps-parse-statement :sub))))
        (:debugger (lx-next) (ps-semicolon) (list :debugger))
        (:function
         (let ((start *lx-tstart*) (line *lx-tline*))
           (cond ((null ctx) (values (ps-parse-function-declaration nil start line nil)))
                 ((and (eq ctx :if) (not *ps-strict*))
                  (multiple-value-bind (declaration generator)
                      (ps-parse-function-declaration nil start line nil)
                    (when generator
                      (lx-error start "Generator declarations are not allowed here"))
                    (list :block (list declaration))))
                 (t (lx-error start "Function declarations are not allowed in a single-statement context")))))
        (:class
         (when ctx (lx-error *lx-tstart* "Class declaration cannot appear in a single-statement context"))
         (list :class-declaration (ps-parse-class t nil)))
        (:name
         (cond ((lx-colon-follows-p) (ps-parse-labeled ctx))
               ((eq *lx-tk* :let)
                (let ((next (lx-peek)))
                  (cond ((null ctx)
                         (if (or (eq next :name) (eq next :lbracket) (eq next :lbrace))
                             (ps-parse-var-statement :let)
                             (ps-parse-expression-statement)))
                        ((eq next :lbracket)
                         (lx-error *lx-tstart* "Lexical declaration cannot appear in a single-statement context"))
                        (t (ps-parse-expression-statement)))))
               ((eq *lx-tk* :async)
                (multiple-value-bind (next kind newline) (lx-peek)
                  (declare (ignore kind))
                  (cond ((and (eq next :function) (not newline))
                         (when ctx
                           (lx-error *lx-tstart* "Async functions can only be declared at the top level or inside a block"))
                         (let ((start *lx-tstart*) (line *lx-tline*))
                           (lx-next)
                           (values (ps-parse-function-declaration t start line nil))))
                        (t (ps-parse-expression-statement)))))
               (t (ps-parse-expression-statement))))
        (:import
         (let ((next (lx-peek)))
           (if (or (eq next :lparen) (eq next :dot))
               (ps-parse-expression-statement)
               (lx-error *lx-tstart* "Cannot use import statement outside the top level of a module"))))
        (:export
         (lx-error *lx-tstart* "Unexpected token export"))
        (t (ps-parse-expression-statement)))
    (decf *ps-depth*))))
    (ps-note node start)))

;;; ---- modules

(defun ps-well-formed-p (string)
  "True when the UTF-16 STRING has no lone surrogate."
  (let ((n (length string)) (i 0))
    (loop
      (when (>= i n) (return t))
      (let ((c (char-code (char string i))))
        (cond ((<= #xD800 c #xDBFF)
               (unless (and (< (1+ i) n) (<= #xDC00 (char-code (char string (1+ i))) #xDFFF))
                 (return nil))
               (incf i 2))
              ((<= #xDC00 c #xDFFF) (return nil))
              (t (incf i)))))))

(defun ps-parse-module-export-name ()
  "Parse an IdentifierName or a string.  Returns the name, its keyword if
it may not be used as an identifier reference (T for a string), and its
offset."
  (let ((pos *lx-tstart*))
    (cond ((eq *lx-tt* :str)
           (let ((name (lx-intern *lx-tv*)))
             (unless (ps-well-formed-p name)
               (lx-error pos "Invalid module export name: lone surrogate"))
             (lx-next)
             (values name t pos)))
          ((ps-name-token-p)
           (let ((name *lx-tv*)
                 (kind (if (eq *lx-tt* :name) (ps-ident-kind) :reserved)))
             (lx-next)
             (values name kind pos)))
          (t (ps-unexpected)))))

(defun ps-parse-module-specifier ()
  (unless (eq *lx-tt* :str) (ps-unexpected))
  (let ((specifier *lx-tv*))
    (lx-next)
    ;; import attributes: with { type: "json" }, parsed and dropped
    (when (eq *lx-tt* :with)
      (lx-next)
      (ps-expect :lbrace)
      (let ((keys '()))
        (loop
          (when (eq *lx-tt* :rbrace) (return))
          (let ((key (cond ((eq *lx-tt* :str) *lx-tv*)
                           ((ps-name-token-p) *lx-tv*)
                           (t (ps-unexpected)))))
            (when (member key keys :test #'string=)
              (lx-error *lx-tstart* "Duplicate import attribute"))
            (push key keys))
          (lx-next)
          (ps-expect :colon)
          (unless (eq *lx-tt* :str) (ps-unexpected))
          (lx-next)
          (cond ((eq *lx-tt* :comma) (lx-next))
                ((eq *lx-tt* :rbrace))
                (t (ps-unexpected)))))
      (lx-next))
    specifier))

(defun ps-expect-from ()
  (unless (ps-word-p :from) (ps-unexpected))
  (lx-next))

(defun ps-parse-import ()
  "Parse an import declaration; the current token is the word import."
  (lx-next)
  (cond
    ((eq *lx-tt* :str)
     (let ((specifier (ps-parse-module-specifier)))
       (ps-semicolon)
       (list :import specifier '())))
    (t
     (let ((bindings '()) (more t))
       (when (eq *lx-tt* :name)
         (push (list *js-s-default* (ps-parse-binding-ident t)) bindings)
         (if (eq *lx-tt* :comma) (lx-next) (setf more nil)))
       (when more
         (cond
           ((eq *lx-tt* :star)
            (lx-next)
            (unless (ps-word-p :as) (ps-unexpected))
            (lx-next)
            (push (list :namespace (ps-parse-binding-ident t)) bindings))
           ((eq *lx-tt* :lbrace)
            (lx-next)
            (loop
              (when (eq *lx-tt* :rbrace) (return))
              (multiple-value-bind (imported kind pos) (ps-parse-module-export-name)
                (cond ((ps-word-p :as)
                       (lx-next)
                       (push (list imported (ps-parse-binding-ident t)) bindings))
                      (t
                       (when (eq kind t) (lx-error pos "Unexpected string"))
                       (when (eq kind :reserved) (lx-error pos "Unexpected reserved word"))
                       (ps-check-ident-kind kind pos t t)
                       (push (list imported imported) bindings))))
              (cond ((eq *lx-tt* :comma) (lx-next))
                    ((eq *lx-tt* :rbrace))
                    (t (ps-unexpected))))
            (lx-next))
           (t (ps-unexpected))))
       (ps-expect-from)
       (let ((specifier (ps-parse-module-specifier)))
         (ps-semicolon)
         (list :import specifier (nreverse bindings)))))))

(defun ps-parse-export ()
  "Parse an export declaration; the current token is the word export."
  (lx-next)
  (case *lx-tt*
    (:star
     (lx-next)
     (let ((exported nil))
       (when (ps-word-p :as)
         (lx-next)
         (setf exported (ps-parse-module-export-name)))
       (ps-expect-from)
       (let ((specifier (ps-parse-module-specifier)))
         (ps-semicolon)
         (list :export-all specifier exported))))
    (:lbrace
     (lx-next)
     (let ((bindings '()) (locals '()))
       (loop
         (when (eq *lx-tt* :rbrace) (return))
         (multiple-value-bind (local kind pos) (ps-parse-module-export-name)
           (push (cons kind pos) locals)
           (cond ((ps-word-p :as)
                  (lx-next)
                  (push (list local (values (ps-parse-module-export-name))) bindings))
                 (t (push (list local local) bindings))))
         (cond ((eq *lx-tt* :comma) (lx-next))
               ((eq *lx-tt* :rbrace))
               (t (ps-unexpected))))
       (lx-next)
       (cond ((ps-word-p :from)
              (lx-next)
              (let ((specifier (ps-parse-module-specifier)))
                (ps-semicolon)
                (list :export-named (nreverse bindings) specifier)))
             (t
              ;; the local names are references
              (dolist (local locals)
                (let ((kind (car local)) (pos (cdr local)))
                  (when (eq kind t) (lx-error pos "Unexpected string"))
                  (when (eq kind :reserved) (lx-error pos "Unexpected reserved word"))
                  (ps-check-ident-kind kind pos nil nil)))
              (ps-semicolon)
              (list :export-named (nreverse bindings) nil)))))
    (:default
     (lx-next)
     (let ((start *lx-tstart*) (line *lx-tline*))
       (cond ((eq *lx-tt* :function)
              (list :export-default
                    (values (ps-parse-function-declaration nil start line t))))
             ((and (ps-word-p :async)
                   (multiple-value-bind (next kind newline) (lx-peek)
                     (declare (ignore kind))
                     (and (eq next :function) (not newline))))
              (lx-next)
              (list :export-default
                    (values (ps-parse-function-declaration t start line t))))
             ((eq *lx-tt* :class)
              (list :export-default (list :class-declaration (ps-parse-class t t))))
             (t
              (let ((e (ps-parse-assign nil)))
                (ps-semicolon)
                (list :export-default e))))))
    (t
     (let ((pos *lx-tstart*)
           (stmt (ps-parse-statement nil)))
       (unless (member (car stmt) '(:var :function-declaration :class-declaration))
         (lx-error pos "Unexpected token after export"))
       (list :export-declaration stmt)))))

;;; ---- entry points

(defmacro ps-with-parser ((source start end module) &body body)
  `(lx-with-source (,source ,start ,end ,module)
     (let ((*ps-strict* nil) (*ps-in-function* nil) (*ps-in-generator* nil)
           (*ps-in-async* nil) (*ps-in-module* ,module) (*ps-await-reserved* nil)
           (*ps-in-params* nil) (*ps-new-target-ok* nil) (*ps-super-prop-ok* nil)
           (*ps-super-call-ok* nil) (*ps-no-arguments* nil)
           (*ps-labels* '()) (*ps-in-loop* nil) (*ps-in-switch* nil)
           (*ps-yield-pos* nil) (*ps-await-pos* nil) (*ps-await-ident-pos* nil)
           (*ps-cover-need* nil) (*ps-cover-need-proto* nil)
           (*ps-cover-no-assign* nil) (*ps-cover-no-bind* nil)
           (*ps-arrow-start* -1) (*ps-arrow-no-in* nil) (*ps-arrow-node* nil)
           (*ps-depth* 0) (*ps-class-private* nil) (*ps-outer-private-names* '())
           (*ps-has-eval* nil)
           (*ps-class-has-constructor* nil) (*ps-class-eval* nil))
       ,@body)))

(defun parse-script (source &key strict in-function in-method in-derived-constructor
                                 in-class-field-init private-names eval-p)
  "Parse SOURCE (a string of UTF-16 code units) as a Script.  Returns
(:program body :strict bool) or signals a JS-SYNTAX-ERROR."
  (declare (ignore eval-p))
  (let ((source (lx-js-string source)))
    (ps-with-parser (source 0 (length source) nil)
      (setf *ps-strict* (and strict t)
            *ps-new-target-ok* in-function
            *ps-super-prop-ok* in-method
            *ps-super-call-ok* in-derived-constructor
            *ps-no-arguments* in-class-field-init
            *ps-outer-private-names* private-names)
      (lx-skip-hashbang)
      (lx-next)
      (let ((body (ps-parse-statement-list :eof :program)))
        (list* :program body :strict *ps-strict*
               (append (if *ps-has-eval* (list :eval t) '()) (ps-log-range 0)))))))

(defun parse-module (source)
  "Parse SOURCE as a Module.  Returns (:program body :strict t :module t)."
  (let ((source (lx-js-string source)))
    (ps-with-parser (source 0 (length source) t)
      (setf *ps-strict* t *ps-in-async* t)
      (lx-skip-hashbang)
      (lx-next)
      (let ((body
              (ps-collecting (collect)
                (loop
                  (case *lx-tt*
                    (:eof (return))
                    (:import
                     (let ((next (lx-peek)))
                       (collect (if (or (eq next :lparen) (eq next :dot))
                                    (ps-parse-statement nil)
                                    (ps-parse-import)))))
                    (:export (collect (ps-parse-export)))
                    (t (collect (ps-parse-statement nil))))))))
        (list* :program body :strict t :module t
               (append (if *ps-has-eval* (list :eval t) '()) (ps-log-range 0)))))))

(defun parse-function-constructor (kind params-source body-source)
  "CreateDynamicFunction: parse PARAMS-SOURCE as formal parameters and
BODY-SOURCE as a function body, separately.  KIND is :NORMAL, :GENERATOR,
:ASYNC or :ASYNC-GENERATOR.  Returns the :function node (named anonymous)
and the source text its :start and :end refer to."
  (let* ((generator (and (member kind '(:generator :async-generator)) t))
         (async (and (member kind '(:async :async-generator)) t))
         (prefix (ecase kind
                   (:normal "function anonymous(")
                   (:generator "function* anonymous(")
                   (:async "async function anonymous(")
                   (:async-generator "async function* anonymous(")))
         (newline (string (code-char 10)))
         (source (lx-js-string
                  (concatenate 'string prefix params-source newline ") {" newline
                               body-source newline "}")))
         (params-start (length prefix))
         (params-end (+ params-start (length params-source)))
         (body-start (+ params-end 5))
         (body-end (+ body-start (length body-source))))
    (ps-with-parser (source params-start params-end nil)
      (ps-with-function-context (:normal generator async)
        (lx-next)
        (multiple-value-bind (params simple) (ps-parse-formal-params :eof)
          (setf *ps-in-params* nil)
          ;; the body, with the same table of names
          (setf *lx-pos* body-start *lx-end* body-end
                *lx-line* (lx-line-column body-start)
                *lx-tt* :start *lx-tend* body-start *lx-last-end* body-start)
          (lx-next)
          (let ((body (ps-parse-statement-list :eof (if simple :simple :non-simple))))
            (ps-check-params params simple *ps-strict* nil nil params-start)
            (values (ps-make-function *js-s-anonymous* params body :normal generator async
                                      *ps-strict* simple 0 (length source) 1)
                    source)))))))
