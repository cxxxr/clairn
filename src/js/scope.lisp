;;;; Scope analysis: every identifier is resolved to a variable at compile
;;;; time, and every variable gets a slot of an environment vector.
;;;;
;;;; The analysis walks the whole tree of a script once, eagerly (the
;;;; compilation to closures is lazy, function by function).  It writes its
;;;; results into the tree:
;;;;
;;;;   (:id NAME . VAR)                  VAR: a VAR structure, or NIL (global)
;;;;   (:id NAME VAR CHECK DYNAMICS)     when a TDZ check is needed (CHECK) or
;;;;                                     the lookup passes `with` scopes or
;;;;                                     functions with a sloppy direct eval
;;;;   (:block STMTS SCOPE)              and likewise an added last element
;;;;                                     for :for :for-in :for-of :switch :with
;;;;   (:try BLOCK HANDLER FINALIZER BLOCK-SCOPE CATCH-SCOPE FINALLY-SCOPE)
;;;;   (:function ... :code CODE)        the CODE structure, with its scope
;;;;   (:class ... :scope SCOPE)
;;;;   (:call (:id "eval") ARGS) becomes (:call-eval CALLEE ARGS SCOPE STRICT)
;;;;
;;;; Environments at run time are simple vectors whose element 0 is the
;;;; enclosing environment.  A function has one (its frame).  A block has
;;;; one of its own only when a closure captures one of its variables and the
;;;; block can run several times in one activation (it is in a loop);
;;;; otherwise its variables live in the enclosing environment.

(defpackage :clairn/js/scope
  (:use :cl :clairn/util)
  (:import-from :clairn/js/lexer #:js-syntax-error)
  (:import-from :clairn/js/types #:%make-code #:code #:code-uses-new-target #:intern-key #:key
                #:pkey-name #:source)
  (:import-from :clairn/js/regex-adapter #:regex-compile-or-syntax-error)
  (:import-from :clairn/js/lift #:analysis-error #:lift-function-body #:pattern-names)
  (:export #:%make-scope #:*current-source* #:*loop-depth* #:*scope* #:*shared-code*
           #:analysis-error #:analyze-function #:analyze-program #:annotate-id #:function-like-p
           #:function-node-code #:id-check #:id-dynamics #:id-var #:layout-function
           #:lexical-kind-p #:name-key #:pattern-names #:resolve-private #:scope
           #:scope-annexb-names #:scope-annexb-skipped #:scope-arrow #:scope-body-copies
           #:scope-body-scope #:scope-children #:scope-code #:scope-contains-eval #:scope-depth
           #:scope-dynamic-slot #:scope-env-scope
           #:scope-exports #:scope-find #:scope-fname #:scope-function #:scope-functions
           #:scope-global-functions #:scope-global-vars #:scope-has-env #:scope-imports
           #:scope-indirect-exports #:scope-kind #:scope-node #:scope-offsets
           #:scope-param-count #:scope-parent #:scope-size #:scope-star-exports #:scope-strict
           #:scope-tdz-slots #:scope-vars #:special-var #:var #:var-cell #:var-data #:var-depth
           #:var-index #:var-kind #:var-name #:var-scope))
(in-package :clairn/js/scope)

(defstruct (scope (:constructor %make-scope (kind parent)))
  kind                  ; :function :script :module :eval :block :catch :class :with :switch :for
  parent
  (function nil)        ; the enclosing function-like scope (itself for one)
  (vars nil)            ; list of VARs, newest first
  (table nil)           ; name -> VAR, when there are many
  (children nil)
  (strict nil)
  (loop-depth 0)        ; loops around this scope inside its function
  (has-env nil)
  (env-scope nil)       ; the scope whose environment holds the variables of this one
  (size 1)              ; the length of its environment vector
  (contains-eval nil)   ; a direct eval inside, at any depth
  (functions nil)       ; list of (VAR . function-node) to instantiate on entry
  (tdz-slots nil)       ; slots to set to %TDZ on entry
  ;; function-like scopes
  (node nil)
  (arrow nil)
  (hoisted nil)         ; a function declaration: callable before its text is reached
  (dynamic-vars nil)    ; a sloppy direct eval may add variables to this function
  (dynamic-slot nil)
  (fname nil)           ; the name of a named function expression
  (param-count 0)
  (global-vars nil)     ; scripts and sloppy evals: names (PKEYs) of the top-level vars
  (global-functions nil) ; and (name . function-node) of the top-level functions
  (imports nil) (exports nil) (star-exports nil) (indirect-exports nil)
  (temps nil)
  (annexb-names nil)    ; scripts, evals: the vars that exist only for Annex B block functions
  (annexb-skipped nil)  ; and those of them that could not be declared
  (body-scope nil)      ; functions with parameter expressions: the scope of the body
  (body-copies nil)     ; and its vars named like a parameter: list of (var . parameter)
  (code nil)
  (offsets nil)         ; function-like scopes: node -> offset, once made (NODE-OFFSET)
  (global-index nil))   ; scripts, sloppy evals: a table of GLOBAL-VARS and GLOBAL-FUNCTIONS

;;; (the lists of the top-level names of a script can be long: the table
;;; answers whether a name is among them)
(defun global-index (scope)
  (or (scope-global-index scope)
      (setf (scope-global-index scope) (make-hash-table :test 'eq))))

(defun global-var-p (scope key)
  (logbitp 0 (gethash key (global-index scope) 0)))

(defun global-function-p (scope key)
  (logbitp 1 (gethash key (global-index scope) 0)))

(defun add-global-var (scope key)
  (let ((index (global-index scope)))
    (unless (logbitp 0 (gethash key index 0))
      (setf (gethash key index) (logior (gethash key index 0) 1))
      (push key (scope-global-vars scope)))))

(defun note-global-function (scope key)
  (let ((index (global-index scope)))
    (setf (gethash key index) (logior (gethash key index 0) 2))))

(defun append-replacing (list new key)
  "LIST followed by NEW, where an element replaces an earlier one whose KEY
is the same: the elements stay in the order of their last occurrences."
  (if (null new)
      list
      (let* ((all (append list new))
             (seen (and (> (length all) 16) (make-hash-table :test 'eq)))
             (out '()))
        (dolist (e (reverse all) out)
          (let ((k (funcall key e)))
            (unless (if seen (gethash k seen) (member k out :key key))
              (when seen (setf (gethash k seen) t))
              (push e out)))))))

(defstruct (var (:constructor %make-var (name kind scope)))
  name                  ; a PKEY
  kind                  ; :var :param :let :const :class :function :catch :catch-pattern :fname
                        ; :arguments :this :new-target :fn :temp :private :import :global-lexical
  scope
  (captured nil)
  (index nil)
  (initialized nil)     ; during the analysis: the declaration has been passed
  (cell nil)            ; :global-lexical: the BINDING; :import: (specifier . name), then the
                        ; resolved (module . var)
  (data nil))

(defmethod print-object ((v var) stream)
  (print-unreadable-object (v stream)
    (format stream "var ~A ~A" (pkey-name (var-name v)) (var-kind v))))
(defmethod print-object ((s scope) stream)
  (print-unreadable-object (s stream)
    (format stream "scope ~A" (scope-kind s))))

(defvar *scope* nil)
(defvar *loop-depth* 0)
(defvar *current-source* nil)

(defvar *shared-code* nil
  "True while a program for the cache of scripts is analyzed: its codes are
CODE-SHARED (compiled for each realm).")

(defun analysis-error (control &rest args)
  (error 'js-syntax-error :message (apply #'format nil control args)
                          :line 0 :column 0 :pos 0))

(defun function-like-p (scope)
  (member (scope-kind scope) '(:function :script :module :eval)))

(defun make-scope (kind parent &key strict)
  (let ((s (%make-scope kind parent)))
    (setf (scope-strict s) (or strict (and parent (scope-strict parent))))
    (setf (scope-function s)
          (if (function-like-p s) s (and parent (scope-function parent))))
    (setf (scope-loop-depth s) *loop-depth*)
    (when parent (push s (scope-children parent)))
    s))

(declaim (inline name-key))
(defun name-key (name)
  (if (stringp name) (intern-key name) name))

(defun scope-find (scope key)
  (let ((table (scope-table scope)))
    (if table
        (gethash key table)
        (dolist (v (scope-vars scope) nil)
          (when (eq (var-name v) key) (return v))))))

(defun scope-add (scope key kind)
  (let ((v (%make-var key kind scope)))
    (push v (scope-vars scope))
    (let ((table (scope-table scope)))
      (cond (table (setf (gethash key table) v))
            ((> (length (scope-vars scope)) 12)
             (let ((table (make-hash-table :test 'eq)))
               (dolist (x (scope-vars scope)) (setf (gethash (var-name x) table) x))
               (setf (scope-table scope) table)))))
    v))

(defvar *declaring-plain-function* nil)

(defun lexical-kind-p (kind)
  (member kind '(:let :const :class :block-function :global-lexical :catch-pattern :import)))

(defun declare-var (scope name kind)
  "Declare NAME in SCOPE; checks the redeclaration rules."
  (let* ((key (name-key name))
         (existing (scope-find scope key)))
    (cond
      ((null existing) (scope-add scope key kind))
      ((member kind '(:var :function))
       (cond ((lexical-kind-p (var-kind existing))
              (analysis-error "Identifier '~A' has already been declared" (pkey-name key)))
             (t (when (and (eq kind :function)
                           (member (var-kind existing) '(:var :fname :arguments)))
                  (setf (var-kind existing) :function))
                existing)))
      ((eq kind :param) existing)
      ((and (eq kind :block-function) (eq (var-kind existing) :block-function)
            (not (scope-strict scope))
            (eq (var-data existing) :plain) *declaring-plain-function*)
       existing)
      ((member (var-kind existing) '(:fname :arguments))
       ;; the implicit bindings give way
       (setf (var-kind existing) kind)
       existing)
      (t (analysis-error "Identifier '~A' has already been declared" (pkey-name key))))))

;;; ---- the names a pattern binds

(defun pattern-names (pattern)
  "The identifier nodes bound by the binding pattern PATTERN."
  (let ((result '()))
    (labels ((walk (p)
               (when p
                 (ecase (car p)
                   (:id (push p result))
                   (:default (walk (second p)))
                   (:rest (walk (second p)))
                   (:hole)
                   (:array-pattern (mapc #'walk (second p)))
                   (:object-pattern
                    (dolist (prop (second p))
                      (if (eq (car prop) :rest)
                          (walk (second prop))
                          (walk (third prop)))))))))
      (walk pattern))
    (nreverse result)))

;;; ---- hoisting: the var declarations of a function body

(defun direct-lexical-names (stmts)
  "The names declared by let, const, class and function directly in STMTS."
  (let ((names '()))
    (dolist (s stmts names)
      (let ((s (if (member (car s) '(:export-declaration :export-default)) (second s) s)))
        (case (car s)
          (:var (unless (eq (second s) :var)
                  (dolist (d (third s))
                    (dolist (id (pattern-names (first d))) (push (second id) names)))))
          (:%declare (dolist (n (third s)) (push n names)))
          (:class-declaration (when (second (second s)) (push (second (second s)) names)))
          (:function-declaration (push (second (second s)) names)))))))

(defun head-lexical-names (head)
  "The names that the head of a for statement declares with let or const."
  (if (and head (eq (car head) :var) (not (eq (second head) :var)))
      (loop for d in (third head)
            append (mapcar #'second (pattern-names (first d))))
      '()))

(defun collect-var-declarations (stmts fscope top-level)
  "Declare in the function-like FSCOPE the names of the var declarations
in STMTS and in the statements nested in them, and the Annex B functions."
  (let ((sloppy (not (scope-strict fscope))))
    (labels ((declare-name (name)
               (ecase (scope-kind fscope)
                 ((:function :module :body) (declare-var fscope name :var))
                 (:script (add-global-var fscope (name-key name))
                  (let ((existing (scope-find fscope (name-key name))))
                    (when (and existing (lexical-kind-p (var-kind existing)))
                      (analysis-error "Identifier '~A' has already been declared" name))))
                 (:eval (if (scope-strict fscope)
                            (declare-var fscope name :var)
                            (add-global-var fscope (name-key name))))))
             (walk-list (stmts enclosing top)
               (let ((own (if top '() (direct-lexical-names stmts))))
                 (dolist (s stmts)
                   (walk s (if top enclosing (append own enclosing)) top))))
             (walk (s enclosing top)
               (case (car s)
                 (:var (when (eq (second s) :var)
                         (dolist (d (third s))
                           (dolist (id (pattern-names (first d)))
                             (declare-name (second id))))))
                 (:export-declaration (walk (second s) enclosing top))
                 (:function-declaration
                  (when (and (not top) sloppy)
                    (let* ((fn (second s))
                           (name (second fn))
                           (plist (cddddr fn)))
                      (when (and (not (getf plist :generator)) (not (getf plist :async))
                                 (progn
                                   (when (member (scope-kind fscope) '(:eval :script))
                                     (pushnew (name-key name) (scope-annexb-names fscope)))
                                   t)
                                 ;; ENCLOSING holds the names of the block itself too:
                                 ;; one occurrence is this function
                                 (<= (count name enclosing :test #'string=) 1)
                                 (let ((existing (scope-find fscope (name-key name))))
                                   (or (null existing)
                                       (member (var-kind existing) '(:var :function :fname :arguments)))))
                        (declare-name name)
                        (setf (cddddr fn) (list* :annexb t plist))))))
                 (:block (walk-list (second s) enclosing nil))
                 (:if (walk-sub (third s) enclosing) (when (fourth s) (walk-sub (fourth s) enclosing)))
                 (:for (let ((init (second s)))
                         (when (and init (eq (car init) :var)) (walk init enclosing nil))
                         (walk-sub (fifth s) (append (head-lexical-names init) enclosing))))
                 ((:for-in :for-of)
                  (let ((left (second s)))
                    (when (eq (car left) :var) (walk left enclosing nil))
                    (walk-sub (fourth s) (append (head-lexical-names left) enclosing))))
                 (:while (walk-sub (third s) enclosing))
                 (:do-while (walk-sub (second s) enclosing))
                 (:try (walk-list (second s) enclosing nil)
                  (when (third s)
                    ;; the catch parameter stands in the way of Annex B functions
                    (walk-list (cdr (third s))
                               (append (and (car (third s))
                                            ;; (a plain name does not: B.3.5)
                                            (not (eq (car (car (third s))) :id))
                                            (mapcar #'second (pattern-names (car (third s)))))
                                       enclosing)
                               nil))
                  (when (fourth s) (walk-list (cdr (fourth s)) enclosing nil)))
                 (:switch (let ((all (loop for c in (third s) append (cdr c))))
                            (walk-list all enclosing nil)))
                 (:labeled (walk-sub (third s) enclosing))
                 (:with (walk-sub (third s) enclosing))
                 ((:%loop) (walk-list (second s) enclosing nil)
                  (walk-sub (sixth s) enclosing))
                 ((:%stmts) (dolist (x (second s)) (walk x enclosing top)))))
             (walk-sub (s enclosing)
               ;; a statement in the position of a single statement
               (if (eq (car s) :function-declaration)
                   (walk-list (list s) enclosing nil)
                   (walk s enclosing nil))))
      ;; at the top level of a function or script, function declarations
      ;; are not lexical
      (walk-list stmts
                 (if top-level
                     (direct-lexical-names
                      (remove-if (lambda (s)
                                   (eq (car (if (eq (car s) :export-declaration) (second s) s))
                                       :function-declaration))
                                 stmts))
                     '())
                 t))))

(defun declare-lexicals (stmts scope top-level)
  "Declare the let, const, class and (block-level) function declarations
that are directly in STMTS."
  (let ((functions '()) (global-functions '()))
  (dolist (s stmts)
    (let ((s (if (member (car s) '(:export-declaration :export-default)) (second s) s)))
      (case (car s)
        (:var (let ((kind (second s)))
                (unless (eq kind :var)
                  (dolist (d (third s))
                    (dolist (id (pattern-names (first d)))
                      (declare-lexical scope (second id) kind))))))
        (:%declare (dolist (n (third s)) (declare-lexical scope n (second s))))
        (:class-declaration
         (when (second (second s))
           (declare-lexical scope (second (second s)) :class)))
        (:function-declaration
         (let* ((fn (second s))
                (name (second fn)))
           (when name
             (if top-level
                 (case (scope-kind scope)
                   ((:function :module :body)
                    (when (and (eq (scope-kind scope) :module)
                               (scope-find scope (name-key name)))
                      (analysis-error "Identifier '~A' has already been declared" name))
                    (let ((v (declare-var scope name :function)))
                      (setf (var-initialized v) t)
                      (push (cons v fn) functions)))
                   (t                   ; :script, :eval
                    (if (and (eq (scope-kind scope) :eval) (scope-strict scope))
                        (let ((v (declare-var scope name :function)))
                          (setf (var-initialized v) t)
                          (push (cons v fn) functions))
                        (let ((existing (scope-find scope (name-key name))))
                          (when (and existing (lexical-kind-p (var-kind existing)))
                            (analysis-error "Identifier '~A' has already been declared" name))
                          (note-global-function scope (name-key name))
                          (push (cons (name-key name) fn) global-functions)))))
                 (let ((v (let ((*declaring-plain-function*
                                  (let ((plist (cddddr fn)))
                                    (not (or (getf plist :generator) (getf plist :async))))))
                            (let ((v (declare-var scope name :block-function)))
                              (setf (var-data v) (if *declaring-plain-function* :plain nil))
                              v))))
                   (setf (var-initialized v) t)
                   (push (cons v fn) functions)))))))))
  (setf (scope-functions scope)
        (append-replacing (scope-functions scope) (nreverse functions) #'car))
  (setf (scope-global-functions scope)
        (append-replacing (scope-global-functions scope) (nreverse global-functions) #'car))))

(defun declare-lexical (scope name kind)
  (when (and (member (scope-kind scope) '(:script))
             (global-var-p scope (name-key name)))
    (analysis-error "Identifier '~A' has already been declared" name))
  (when (and (eq (scope-kind scope) :eval) (not (scope-strict scope))
             (global-var-p scope (name-key name)))
    (analysis-error "Identifier '~A' has already been declared" name))
  (when (and (member (scope-kind scope) '(:script :eval))
             (global-function-p scope (name-key name)))
    (analysis-error "Identifier '~A' has already been declared" name))
  (declare-var scope name (if (eq (scope-kind scope) :script) :global-lexical kind)))

(defun has-lexical-declarations (stmts)
  (dolist (s stmts nil)
    (case (car s)
      (:var (unless (eq (second s) :var) (return t)))
      ((:class-declaration :function-declaration :%declare) (return t)))))

;;; ---- resolving references

(defun special-var (which &optional (scope *scope*) (mark t))
  "The variable of this, new.target, the active function or arguments that
code in SCOPE sees; NIL for `this` at the top level of a script.  WHICH is
:this :new-target :fn or :arguments."
  (let ((key (ecase which
               (:this (key "%this")) (:new-target (key "%new.target"))
               (:fn (key "%fn")) (:arguments (key "arguments"))))
        (crossed nil)
        (s scope))
    (loop
      (when (null s) (return nil))
      (cond ((and (eq (scope-kind s) :function) (not (scope-arrow s)))
             (let ((v (or (scope-find s key)
                          (and mark (scope-add s key which)))))
               (when (and v crossed mark) (setf (var-captured v) t))
               (return v)))
            ((eq (scope-kind s) :module)
             (return nil))
            ((eq (scope-kind s) :function) (setf crossed t)))
      (setf s (scope-parent s)))))

(defun resolve-name (key scope)
  "Three values: the VAR (NIL: a global), whether a TDZ check is needed,
and the scopes on the way whose run-time contents must be asked first."
  (let ((s scope) (crossed nil) (crossed-hoisted nil) (dynamics '()))
    (loop
      (when (null s) (return (values nil nil (nreverse dynamics))))
      (let ((v (scope-find s key)))
        (when (and (null v) (eq (scope-kind s) :function))
          (cond ((and (eq key (key "arguments")) (not (scope-arrow s)))
                 (setf v (scope-add s key :arguments)))
                ((and (scope-fname s) (eq key (scope-fname s)))
                 (setf v (scope-add s key :fname)))))
        (when v
          (when crossed (setf (var-captured v) t))
          (return
            (values v
                    (and (or (member (var-kind v) '(:let :const :class :global-lexical :import
                                                    :this-derived))
                             (and (eq (var-kind v) :param) (eq (var-data v) :tdz)))
                         (or (not (var-initialized v))
                             crossed-hoisted
                             (eq (scope-kind (var-scope v)) :switch)
                             (member (var-kind v) '(:global-lexical :import :this-derived))))
                    (nreverse dynamics)))))
      (when (or (eq (scope-kind s) :with) (scope-dynamic-vars s))
        (push s dynamics))
      (when (function-like-p s)
        (setf crossed t)
        (when (scope-hoisted s) (setf crossed-hoisted t)))
      (setf s (scope-parent s)))))

(defun annotate-id (node)
  (let ((key (name-key (second node))))
    (multiple-value-bind (var check dynamics) (resolve-name key *scope*)
      (setf (cddr node)
            (if (or check dynamics) (list var check dynamics) var))
      var)))

(declaim (inline id-var id-check id-dynamics))
(defun id-var (node) (let ((x (cddr node))) (if (consp x) (car x) x)))
(defun id-check (node) (let ((x (cddr node))) (and (consp x) (cadr x))))
(defun id-dynamics (node) (let ((x (cddr node))) (and (consp x) (caddr x))))

(defun private-key (name) (intern-key (concatenate 'string "#" name)))

(defun resolve-private (name &optional (scope *scope*) (mark t))
  (let ((key (private-key name)) (s scope) (crossed nil))
    (loop
      (when (null s) (analysis-error "Private field '#~A' must be declared in an enclosing class" name))
      (let ((v (scope-find s key)))
        (when v
          (when (and crossed mark) (setf (var-captured v) t))
          (return v)))
      (when (function-like-p s) (setf crossed t))
      (setf s (scope-parent s)))))

;;; ---- the walk

(defun walk-exprs (list) (dolist (e list) (walk-expr e)))

(defun walk-arguments (args)
  (dolist (a args)
    (if (eq (car a) :spread) (walk-expr (second a)) (walk-expr a))))

(defun walk-property-key (key)
  (when (and (consp key) (eq (car key) :computed))
    (walk-expr (second key))))

(defun mark-contains-eval ()
  (loop for s = *scope* then (scope-parent s)
        while s
        do (setf (scope-contains-eval s) t)))

(defun walk-expr (node)
  (case (car node)
    ((:num :str :bigint :true :false :null :hole :import-meta :%undefined) nil)
    (:new-target (special-var :new-target))
    (:regex (unless (cdddr node)
              (setf (cdddr node)
                    (list (regex-compile-or-syntax-error (second node) (third node))))))
    (:id (annotate-id node))
    (:this (special-var :this))
    (:template (walk-exprs (third node)))
    (:tagged-template (walk-expr (second node)) (walk-exprs (fifth node)))
    (:array (walk-arguments (second node)))
    (:object
     (dolist (p (second node))
       (ecase (car p)
         (:prop (walk-property-key (second p)) (walk-expr (third p)))
         ((:method :get :set) (walk-property-key (second p)) (walk-expr (third p)))
         ((:spread :proto) (walk-expr (second p))))))
    (:function (analyze-function node))
    (:class (analyze-class node))
    (:unary (walk-expr (third node)))
    (:update (walk-expr (fourth node)))
    ((:binary :logical)
     ;; a long chain a + b + c ... leans to the left: no recursion along it
     (let ((rights '()) (n node))
       (loop while (member (car n) '(:binary :logical))
             do (push (fourth n) rights)
                (setf n (third n)))
       (walk-expr n)
       (dolist (r rights) (walk-expr r))))
    (:assign (walk-target (third node)) (walk-expr (fourth node)))
    (:cond (walk-expr (second node)) (walk-expr (third node)) (walk-expr (fourth node)))
    (:call
     (let ((callee (second node)))
       (walk-expr callee)
       (walk-arguments (third node))
       (when (and (eq (car callee) :id) (equal (second callee) "eval"))
         (mark-contains-eval)
         ;; eval code may use these
         (special-var :this) (special-var :new-target) (special-var :fn)
         (let ((args (special-var :arguments)))
           (declare (ignorable args)))
         (setf (car node) :call-eval)
         (setf (cdddr node) (list *scope* (scope-strict *scope*))))))
    ((:optional-call :new) (walk-expr (second node)) (walk-arguments (third node)))
    ((:member :optional-member) (walk-expr (second node)))
    ((:index :optional-index) (walk-expr (second node)) (walk-expr (third node)))
    ((:private-member :optional-private-member)
     (walk-expr (second node))
     (resolve-private (third node)))
    (:private-in (resolve-private (second node)) (walk-expr (third node)))
    (:optional-chain (walk-expr (second node)))
    (:super-member (special-var :this) (special-var :fn))
    (:super-index (special-var :this) (special-var :fn) (walk-expr (second node)))
    (:super-call (special-var :this) (special-var :fn) (special-var :new-target)
     (walk-arguments (second node)))
    (:seq (walk-exprs (second node)))
    (:spread (walk-expr (second node)))
    (:import-call (walk-expr (second node)))
    ((:array-pattern :object-pattern) (walk-target node))
    ;; made by the lifting pass
    (:%call-this (walk-expr (second node)) (walk-expr (third node)) (walk-arguments (fourth node)))
    ((:%nullish :%iter-open :%iter-step :%iter-rest :%iter-close :%iter-close-quiet
      :%require-coercible :%to-key)
     (walk-expr (second node)))
    (:%object-rest (walk-exprs (cdr node)))
    (:%do (walk-statements (second node)) (walk-expr (third node)))
    ((:yield :await)
     (analysis-error "~A is only valid in ~A functions"
                     (if (eq (car node) :yield) "yield" "await")
                     (if (eq (car node) :yield) "generator" "async")))
    (t (error "walk-expr: unknown node ~S" (car node)))))

(defun walk-target (node)
  "Walk an assignment target or pattern."
  (case (car node)
    (:array-pattern
     (dolist (e (second node))
       (case (car e)
         (:hole)
         (:default (walk-target (second e)) (walk-expr (third e)))
         (:rest (walk-target (second e)))
         (t (walk-target e)))))
    (:object-pattern
     (dolist (p (second node))
       (cond ((eq (car p) :rest) (walk-target (second p)))
             (t (walk-property-key (second p))
                (let ((v (third p)))
                  (if (eq (car v) :default)
                      (progn (walk-target (second v)) (walk-expr (third v)))
                      (walk-target v)))))))
    (:default (walk-target (second node)) (walk-expr (third node)))
    (:rest (walk-target (second node)))
    (t (walk-expr node))))

(defun mark-initialized (pattern)
  (dolist (id (pattern-names pattern))
    (let ((v (id-var id)))
      (when v (setf (var-initialized v) t)))))

(defun check-var-conflict (name)
  "A var declaration of NAME inside blocks: no enclosing block may declare
NAME lexically."
  (let ((key (name-key name)))
    (loop for s = *scope* then (scope-parent s)
          until (or (null s) (function-like-p s))
          do (let ((v (scope-find s key)))
               (when (and v (member (var-kind v) '(:let :const :class :block-function :catch-pattern)))
                 (analysis-error "Identifier '~A' has already been declared" name))))))

(defmacro with-scope ((scope) &body body)
  `(let ((*scope* ,scope)) ,@body))

(defun walk-statements (stmts)
  (dolist (s stmts) (walk-stmt s)))

(defun walk-block (node stmts-position &optional (kind :block))
  "Walk a list of statements that is a block; returns its scope or NIL."
  (let ((stmts (nth stmts-position node)))
    (if (has-lexical-declarations stmts)
        (let ((scope (make-scope kind *scope*)))
          (with-scope (scope)
            (declare-lexicals stmts scope nil)
            (walk-statements stmts))
          scope)
        (progn (walk-statements stmts) nil))))

(defun walk-loop-body (stmt)
  (let ((*loop-depth* (1+ *loop-depth*)))
    (walk-sub-statement stmt)))

(defun walk-sub-statement (stmt)
  ;; a lone function declaration (Annex B) acts as a block
  (if (eq (car stmt) :function-declaration)
      (progn
        (setf (cdr stmt) (list (list (list :function-declaration (second stmt)))))
        (setf (car stmt) :block)
        (walk-stmt stmt))
      (walk-stmt stmt)))

(defun walk-stmt (node)
  (case (car node)
    (:var
     (let ((kind (second node)))
       (dolist (d (third node))
         (when (eq kind :var)
           (dolist (id (pattern-names (first d))) (check-var-conflict (second id))))
         (when (second d) (walk-expr (second d)))
         (walk-target (first d))
         (unless (eq kind :var) (mark-initialized (first d))))))
    (:function-declaration (analyze-function (second node) :declaration t))
    (:class-declaration
     (analyze-class (second node))
     (let ((name (second (second node))))
       (when name
         (let ((v (scope-find *scope* (name-key name))))
           (when v (setf (var-initialized v) t))))))
    (:expr (walk-expr (second node)))
    (:block (let ((scope (walk-block node 1)))
              (setf (cddr node) (list scope))))
    ((:empty :debugger :break :continue :%declare) nil)
    (:if (walk-expr (second node))
     (walk-sub-statement (third node))
     (when (fourth node) (walk-sub-statement (fourth node))))
    (:for
     (destructuring-bind (init test update body) (cdr node)
       (let ((scope (and init (eq (car init) :var) (not (eq (second init) :var))
                         (make-scope :for *scope*))))
         (with-scope ((or scope *scope*))
           (when scope
             (dolist (d (third init))
               (dolist (id (pattern-names (first d)))
                 (declare-var scope (second id) (second init)))))
           (when init (if (eq (car init) :var) (walk-stmt init) (walk-expr init)))
           (let ((*loop-depth* (1+ *loop-depth*)))
             (when test (walk-expr test))
             (when update (walk-expr update))
             (walk-sub-statement body)))
         (setf (cdr (last node)) (list scope)))))
    ((:for-in :for-of)
     (destructuring-bind (left right body &rest more) (cdr node)
       (let* ((lexical (and (eq (car left) :var) (not (eq (second left) :var))))
              (scope (and lexical (make-scope :for *scope*))))
         (with-scope ((or scope *scope*))
           (when scope
             (dolist (id (pattern-names (first (first (third left)))))
               (declare-var scope (second id) (second left))))
           (walk-expr right)
           (cond ((eq (car left) :var)
                  (let ((d (first (third left))))
                    (when (eq (second left) :var)
                      (dolist (id (pattern-names (first d))) (check-var-conflict (second id))))
                    (when (second d) (walk-expr (second d)))
                    (walk-target (first d))
                    (mark-initialized (first d))))
                 (t (walk-target left)))
           (walk-loop-body body))
         (setf (cdr (last node)) (list scope))
         more)))
    (:while (let ((*loop-depth* (1+ *loop-depth*)))
              (walk-expr (second node))
              (walk-sub-statement (third node))))
    (:do-while (let ((*loop-depth* (1+ *loop-depth*)))
                 (walk-sub-statement (second node))
                 (walk-expr (third node))))
    ((:return) (when (second node) (walk-expr (second node))))
    (:throw (walk-expr (second node)))
    (:try
     (destructuring-bind (block handler finalizer) (cdr node)
       (declare (ignore block))
       (let ((block-scope (walk-block node 1))
             (catch-scope nil) (finally-scope nil))
         (when handler
           (setf catch-scope (make-scope :catch *scope*))
           (with-scope (catch-scope)
             (let ((param (car handler)))
               (when param
                 (dolist (id (pattern-names param))
                   (let ((v (declare-var catch-scope (second id)
                                         (if (eq (car param) :id) :catch :catch-pattern))))
                     (setf (var-initialized v) t)))
                 (walk-target param)))
             (declare-lexicals (cdr handler) catch-scope nil)
             (walk-statements (cdr handler))))
         (when finalizer
           (let ((stmts (cdr finalizer)))
             (if (has-lexical-declarations stmts)
                 (progn
                   (setf finally-scope (make-scope :block *scope*))
                   (with-scope (finally-scope)
                     (declare-lexicals stmts finally-scope nil)
                     (walk-statements stmts)))
                 (walk-statements stmts))))
         (setf (cdr (last node)) (list block-scope catch-scope finally-scope)))))
    (:switch
     (walk-expr (second node))
     (let* ((cases (third node))
            (all (loop for c in cases append (cdr c)))
            (scope (and (has-lexical-declarations all) (make-scope :switch *scope*))))
       (with-scope ((or scope *scope*))
         (when scope (declare-lexicals all scope nil))
         (dolist (c cases)
           (when (car c) (walk-expr (car c)))
           (walk-statements (cdr c))))
       (setf (cdddr node) (list scope))))
    (:labeled (walk-sub-statement (third node)))
    (:with
     (walk-expr (second node))
     (let ((scope (make-scope :with *scope*)))
       (with-scope (scope) (walk-sub-statement (third node)))
       (setf (cdddr node) (list scope))))
    ;; module items
    ((:import :export-named :export-all) nil)
    (:export-declaration (walk-stmt (second node)))
    (:export-default
     (let ((x (second node)))
       (case (car x)
         ((:function-declaration :class-declaration) (walk-stmt x))
         (t (walk-expr x)))))
    ;; made by the lifting pass
    (:%yield (when (second node) (walk-expr (second node)))
     (when (third node) (walk-expr (third node))))
    (:%await (when (second node) (walk-expr (second node)))
     (walk-expr (third node)))
    (:%stmts (walk-statements (second node)))
    (:%init (walk-expr (third node)) (walk-target (second node))
     (mark-initialized-target (second node)))
    (:%loop
     (destructuring-bind (init test-stmts test update-stmts body) (cdr node)
       (walk-statements init)
       (let ((*loop-depth* (1+ *loop-depth*)))
         (walk-statements test-stmts)
         (when test (walk-expr test))
         (walk-statements update-stmts)
         (walk-sub-statement body))))
    (t (error "walk-stmt: unknown node ~S" (car node)))))

(defun mark-initialized-target (target)
  (when (eq (car target) :id)
    (let ((v (id-var target)))
      (when v (setf (var-initialized v) t)))))

;;; ---- functions

(defvar *code-counter* 0)

(defun analyze-function (node &key declaration)
  "Analyze the :function NODE, whose enclosing scope is *SCOPE*."
  (destructuring-bind (name params body &rest plist) (cdr node)
    (let* ((kind (getf plist :kind :normal))
           (strict (getf plist :strict))
           (scope (make-scope :function *scope* :strict strict))
           (resumable (or (getf plist :generator) (getf plist :async)))
           (*loop-depth* 0))
      (setf (scope-node scope) node
            (scope-arrow scope) (eq kind :arrow)
            (scope-hoisted scope) (or declaration (scope-hoisted (scope-function *scope*))
                                      (and (scope-hoisted *scope*) t))
            (scope-strict scope) strict)
      (when (and name (not declaration) (member kind '(:normal)))
        (setf (scope-fname scope) (name-key name)))
      (when (and (getf plist :eval) (not strict))
        (setf (scope-dynamic-vars scope) t))
      (when resumable
        (multiple-value-bind (new-body temps) (lift-function-body body)
          (setf body new-body)
          (setf (fourth node) new-body)
          (setf (scope-temps scope) temps)))
      (with-scope (scope)
        ;; parameters
        (let ((n 0)
              (simple (every (lambda (p) (eq (car p) :id)) params)))
          (dolist (p params)
            (unless (eq (car p) :rest) (incf n))
            (dolist (id (pattern-names p))
              (let ((v (declare-var scope (second id) :param)))
                (if simple
                    (setf (var-initialized v) t)
                    ;; in the temporal dead zone until its turn comes
                    (setf (var-data v) :tdz)))))
          (setf (scope-param-count scope) n))
        (when (eq kind :derived-constructor)
          (let ((v (scope-add scope (key "%this") :this-derived)))
            (declare (ignorable v))))
        (dolist (temp (scope-temps scope))
          (scope-add scope temp :temp))
        ;; With parameter expressions, the vars and functions of the body
        ;; are in a scope of their own: a closure made by a parameter
        ;; initializer does not see them.
        (let ((bscope (if (every (lambda (p) (eq (car p) :id)) params)
                          scope
                          (setf (scope-body-scope scope) (make-scope :body scope :strict strict)))))
          (collect-var-declarations body bscope t)
          (declare-lexicals body bscope t)
          (unless (eq bscope scope)
            (dolist (v (scope-vars bscope))
              (let ((outer (scope-find scope (var-name v))))
                (cond ((and outer (lexical-kind-p (var-kind v)))
                       (when (eq (var-kind outer) :param)
                         (analysis-error "Identifier '~A' has already been declared"
                                         (pkey-name (var-name v)))))
                      ((and (eq (var-kind v) :var)
                            (or outer
                                (and (eq (var-name v) (key "arguments"))
                                     (not (scope-arrow scope))
                                     (setf outer (special-var :arguments)))))
                       ;; starts with the value of the parameter of the same name
                       (push (cons v outer) (scope-body-copies scope)))))))
          (when (getf plist :eval)
            (special-var :this) (special-var :new-target) (special-var :fn)
            (special-var :arguments))
          (dolist (p params)
            (walk-target p)
            (mark-initialized p))
          (with-scope (bscope)
            (walk-statements body))))
      (layout-function scope)
      (let ((code (%make-code :name (or name (if (getf plist :default-name) "default" ""))
                              :node node :scope scope :kind kind
                              :strict strict :generator (getf plist :generator)
                              :async (getf plist :async)
                              :param-count (expected-argument-count params)
                              :source *current-source* :shared *shared-code*
                              :start (getf plist :start 0) :end (getf plist :end 0)
                              :line (getf plist :line 0))))
        (setf (scope-code scope) code)
        (setf (code-uses-new-target code)
              (and (or (scope-find scope (key "%new.target"))
                       (member kind '(:constructor :derived-constructor)))
                   t))
        (setf (cddddr node) (list* :code code (cddddr node)))
        code))))

(defun expected-argument-count (params)
  "The length property: the parameters before the first with a default or rest."
  (let ((n 0))
    (dolist (p params n)
      (if (member (car p) '(:default :rest))
          (return n)
          (incf n)))))

(defun function-node-code (node) (getf (cddddr node) :code))

;;; ---- classes

(defun analyze-class (node)
  (destructuring-bind (name heritage members &rest plist) (cdr node)
    (let ((scope (make-scope :class *scope* :strict t)))
      (with-scope (scope)
        (when name
          (declare-var scope name :const))
        ;; private names
        (dolist (m members)
          (destructuring-bind (kind key value static) (cdr m)
            (declare (ignore value))
            (when (and (consp key) (eq (car key) :private))
              (let* ((pk (private-key (second key)))
                     (existing (scope-find scope pk)))
                (cond ((null existing)
                       (let ((v (scope-add scope pk :private)))
                         (setf (var-initialized v) t)
                         (setf (var-data v) (list kind static))))
                      ((and (member kind '(:get :set))
                            (member (first (var-data existing)) '(:get :set))
                            (not (eq kind (first (var-data existing))))
                            (eq static (second (var-data existing))))
                       (setf (first (var-data existing)) :accessor))
                      (t (analysis-error "Identifier '#~A' has already been declared"
                                         (second key))))))))
        (when heritage (walk-expr heritage))
        (dolist (m members)
          (destructuring-bind (kind key value static) (cdr m)
            (declare (ignorable static))
            (walk-property-key key)
            (ecase kind
              ((:constructor :method :get :set) (analyze-function value))
              (:field
               ;; the initializer becomes a function called with the instance as this
               (let ((fn (list* :function nil '()
                                (list (list :return (or value (list :%undefined))))
                                :kind :field-init :strict t
                                (if (getf plist :eval) (list :eval t) nil))))
                 (setf (fourth m) fn)
                 (analyze-function fn)))
              (:static-block
               (let ((fn (list* :function nil '() value :kind :field-init :strict t
                                (if (getf plist :eval) (list :eval t) nil))))
                 (setf (fourth m) fn)
                 (analyze-function fn))))))
        (when name
          (setf (var-initialized (scope-find scope (name-key name))) t)))
      (setf (cddddr node) (list* :scope scope (cddddr node)))
      scope)))

;;; ---- the layout of environments

(defun scope-needs-env (scope)
  (case (scope-kind scope)
    ((:function :script :module :eval :with) t)
    (t (and (or (scope-contains-eval scope)
                (some #'var-captured (scope-vars scope)))
            (or (eq (scope-kind scope) :for)
                (> (scope-loop-depth scope) 0)
                ;; generators and async functions keep their frames alive
                ;; across suspensions, which changes nothing here
                nil)))))

(defun layout-scope (scope env-scope)
  (cond ((scope-needs-env scope)
         (setf (scope-has-env scope) t
               (scope-env-scope scope) scope
               env-scope scope)
         (when (eq (scope-kind scope) :with)
           (setf (scope-size scope) 2)))
        (t (setf (scope-env-scope scope) env-scope)))
  (when (function-like-p scope)
    ;; the arguments first: slots 1 .. n
    (setf (scope-size scope) (1+ (scope-param-count scope)))
    (let ((node (scope-node scope)))
      (when (and node (eq (car node) :function))
        (let ((i 1))
          (when (every (lambda (p) (eq (car p) :id)) (third node))
            (dolist (p (third node))
              (let ((v (id-var p)))
                ;; a repeated name: the last one wins
                (when v (setf (var-index v) i)))
              (incf i))))))
    (when (scope-dynamic-vars scope)
      (setf (scope-dynamic-slot scope) (scope-size scope))
      (incf (scope-size scope))))
  (dolist (v (reverse (scope-vars scope)))
    (unless (or (var-index v) (member (var-kind v) '(:global-lexical)))
      (setf (var-index v) (scope-size env-scope))
      (incf (scope-size env-scope)))
    (when (or (and (member (var-kind v) '(:let :const :class :this-derived))
                   (not (eq (scope-kind scope) :class)))
              (and (eq (var-kind v) :param) (eq (var-data v) :tdz)))
      (push (var-index v) (scope-tdz-slots scope))))
  (when (eq (scope-kind scope) :class)
    (dolist (v (scope-vars scope))
      (when (eq (var-kind v) :const) (push (var-index v) (scope-tdz-slots scope)))))
  (dolist (child (reverse (scope-children scope)))
    (unless (function-like-p child)
      (layout-scope child env-scope))))

(defun layout-function (scope)
  (layout-scope scope scope))

(defun var-depth (var from-scope)
  "The number of environments between the one of FROM-SCOPE and the one
that holds VAR."
  (let ((target (scope-env-scope (var-scope var)))
        (s (scope-env-scope from-scope))
        (depth 0))
    (declare (fixnum depth))
    (loop
      (when (eq s target) (return depth))
      (incf depth)
      (let ((parent (scope-parent s)))
        (when (null parent)
          (error "var-depth: ~S is not visible from ~S" var from-scope))
        (setf s (scope-env-scope parent))))))

(defun scope-depth (scope from-scope)
  "The number of environments between the one of FROM-SCOPE and the one of
SCOPE (which has an environment)."
  (let ((s (scope-env-scope from-scope))
        (depth 0))
    (loop
      (when (eq s scope) (return depth))
      (incf depth)
      (setf s (scope-env-scope (scope-parent s))))))

;;; ---- programs

(defun analyze-program (program kind &key parent source)
  "Analyze the :program node PROGRAM.  KIND is :script, :module or :eval;
for :eval PARENT is the scope of the call.  Returns the top scope."
  (destructuring-bind (body &rest plist) (cdr program)
    (let* ((*current-source* source)
           (*loop-depth* 0)
           (strict (or (getf plist :strict) (and parent (scope-strict parent)) nil))
           (scope (let ((*scope* parent)) (make-scope kind parent :strict strict))))
      ;; the scope of an eval must not stay among the children of the scope
      ;; of its call, whose layout is done
      (when parent
        (setf (scope-children parent) (delete scope (scope-children parent))))
      (setf (scope-strict scope) strict
            (scope-node scope) program)
      (when (and (getf plist :eval) (not strict) (eq kind :eval))
        ;; vars made by a nested sloppy eval go to the same place as ours
        nil)
      (when (eq kind :module)
        (multiple-value-bind (new-body temps) (lift-function-body body :module t)
          (setf body new-body (second program) new-body)
          (setf (scope-temps scope) temps)))
      (with-scope (scope)
        (dolist (temp (scope-temps scope)) (scope-add scope temp :temp))
        (when (eq kind :module) (declare-module-items body scope))
        (collect-var-declarations body scope t)
        (declare-lexicals body scope t)
        (walk-statements body))
      (when (eq kind :module) (check-module-exports scope))
      (layout-function scope)
      scope)))

;;; ---- modules

(defun declare-module-items (body scope)
  (dolist (item body)
    (case (car item)
      (:import
       (destructuring-bind (specifier bindings) (cdr item)
         (pushnew specifier (scope-imports scope) :test #'string=)
         (dolist (b bindings)
           (let ((v (declare-var scope (second b) :import)))
             (setf (var-initialized v) t)
             (setf (var-cell v) (cons specifier (first b)))))))
      (:export-named
       (destructuring-bind (bindings specifier) (cdr item)
         (if specifier
             (progn
               (pushnew specifier (scope-imports scope) :test #'string=)
               (dolist (b bindings)
                 (add-export scope (second b) nil)
                 (push (list (second b) specifier (first b)) (scope-indirect-exports scope))))
             (dolist (b bindings)
               (add-export scope (second b) (first b))))))
      (:export-all
       (destructuring-bind (specifier exported) (cdr item)
         (pushnew specifier (scope-imports scope) :test #'string=)
         (if exported
             (progn (add-export scope exported nil)
                    (push (list exported specifier :namespace) (scope-indirect-exports scope)))
             (push specifier (scope-star-exports scope)))))
      (:export-declaration
       (let ((d (second item)))
         (ecase (car d)
           (:var (dolist (decl (third d))
                   (dolist (id (pattern-names (first decl)))
                     (add-export scope (second id) (second id)))))
           (:function-declaration (add-export scope (second (second d)) (second (second d))))
           (:class-declaration (add-export scope (second (second d)) (second (second d)))))))
      (:export-default
       (let* ((x (second item))
              (name (and (member (car x) '(:function-declaration :class-declaration))
                         (second (second x)))))
         (cond (name (add-export scope "default" name))
               ((eq (car x) :function-declaration)
                ;; an anonymous function declaration: hoisted like the others
                (let ((v (declare-var scope "*default*" :function))
                      (fn (second x)))
                  (setf (var-initialized v) t)
                  (setf (cddddr fn) (list* :default-name t (cddddr fn)))
                  (push (cons v fn) (scope-functions scope))
                  (add-export scope "default" "*default*")))
               (t (declare-var scope "*default*" :let)
                  (add-export scope "default" "*default*"))))))))

(defun add-export (scope exported local)
  (when (assoc exported (scope-exports scope) :test #'string=)
    (analysis-error "Duplicate export of '~A'" exported))
  (push (cons exported local) (scope-exports scope)))

(defun check-module-exports (scope)
  (dolist (e (scope-exports scope))
    (when (and (cdr e) (null (scope-find scope (name-key (cdr e)))))
      (analysis-error "Export '~A' is not defined in module" (cdr e))))
  (setf (scope-exports scope) (nreverse (scope-exports scope))))
