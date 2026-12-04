;;;; Lifting yield and await out of expressions.
;;;;
;;;; Generators and async functions run without threads: their bodies are
;;;; compiled in a resumable form (compile-resumable.lisp).  To keep that
;;;; form to statements only, this pass rewrites the body of such a function
;;;; so that yield and await occur only as the statements
;;;;
;;;;     (:%yield TARGET expr DELEGATE)      TARGET = yield expr
;;;;     (:%await TARGET expr)               TARGET = await expr
;;;;
;;;; where TARGET is NIL or an (:id ...) node (a temporary or a variable) and
;;;; expr contains no yield or await.  An expression that contains a yield
;;;; is taken apart: what must be evaluated before the yield goes to
;;;; temporaries.  For example  f(a, yield b)  becomes
;;;;
;;;;     t1 = f; t2 = a; (:%yield t3 b); t1(t2, t3)
;;;;
;;;; Other nodes made here: (:%call-this f this ARGS) calls F with an
;;;; explicit this; (:%nullish e) is e == null without document.all;
;;;; (:%loop INIT TEST-STMTS test UPDATE-STMTS body) is a for loop whose
;;;; test and update are preceded by statements; (:%stmts STMTS) is a
;;;; sequence of statements without a scope; (:%init target expr)
;;;; initializes a binding.  Temporaries are (:id PKEY) with an uninterned
;;;; PKEY as name; they become variables of the function.

(defpackage :clairn/js/lift
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:%make-pkey #:key #:next-key-hash #:pkey-p #:source)
  (:export #:lift-function-body)
  ;; Forward declarations: this file calls these first; their definitions are in scope.lisp
  ;; (which import them from here).
  (:export #:analysis-error #:pattern-names))
(in-package :clairn/js/lift)

(defvar *lift-temps* nil)
(defvar *lift-memo* nil)
(defvar *lift-counter* 0)

(defun contains-yield-p (node)
  "True when NODE contains a yield or await of the function being lifted."
  (cond ((atom node) nil)
        ((not (keywordp (car node)))
         ;; a list of nodes (or a case, a declaration ...)
         (or (and (consp (car node)) (contains-yield-p (car node)))
             (contains-yield-p (cdr node))))
        (t (case (car node)
             ((:yield :await :%yield :%await) t)
             ((:function :num :str :id :regex :bigint) nil)
             (:for-of (or (fifth node) (contains-yield-in-list (cdr node))))
             (t (multiple-value-bind (value found) (gethash node *lift-memo*)
                  (if found
                      value
                      (setf (gethash node *lift-memo*)
                            (contains-yield-in-list (cdr node))))))))))

(defun contains-yield-in-list (list)
  (loop for x on list
        do (when (atom x) (return nil))
           (when (and (consp (car x)) (contains-yield-p (car x))) (return t))))

(defun new-temp ()
  (let ((k (%make-pkey (format nil "%t~D" (incf *lift-counter*)) (next-key-hash))))
    (push k *lift-temps*)
    k))

(defun temp-ref (temp) (list :id temp))

(defun temp-assign (temp expr)
  (list :expr (list :assign "=" (temp-ref temp) expr)))

(defun trivial-expr-p (e)
  (or (member (car e) '(:num :str :true :false :null :%undefined :function :this :bigint))
      (and (eq (car e) :id) (pkey-p (second e)))))

(defun lift-function-body (body &key module)
  "Two values: the lifted BODY (a list of statements) and the temporaries."
  (declare (ignorable module))
  (let ((*lift-temps* '())
        (*lift-memo* (make-hash-table :test 'eq)))
    (let ((new (lift-stmts body)))
      (values new (nreverse *lift-temps*)))))

(defun lift-stmts (stmts)
  (if (contains-yield-in-list stmts)
      (loop for s in stmts append (lift-stmt s))
      stmts))

(defun lift-sub (stmt)
  (let ((r (lift-stmt stmt)))
    (if (and r (null (cdr r))) (car r) (list :%stmts r))))

(defun lift-opt (expr)
  (if expr (lift-expr expr) (values nil nil)))

(defun lift-unsupported (what)
  (analysis-error "yield or await in ~A is not supported" what))

(defun lift-stmt (s)
  "The statements that replace S."
  (if (not (contains-yield-p s))
      (list s)
      (ecase (car s)
        (:expr
         (let ((e (second s)))
           (cond ((eq (car e) :yield)
                  (multiple-value-bind (pre arg) (lift-opt (second e))
                    (append pre (list (list :%yield nil arg (third e))))))
                 ((eq (car e) :await)
                  (multiple-value-bind (pre arg) (lift-expr (second e))
                    (append pre (list (list :%await nil arg)))))
                 ((and (eq (car e) :assign) (equal (second e) "=")
                       (eq (car (third e)) :id)
                       (member (car (fourth e)) '(:yield :await)))
                  (let ((y (fourth e)))
                    (multiple-value-bind (pre arg) (lift-opt (second y))
                      (append pre
                              (list (if (eq (car y) :yield)
                                        (list :%yield (third e) arg (third y))
                                        (list :%await (third e) arg)))))))
                 (t (multiple-value-bind (pre e2) (lift-expr e)
                      (append pre (list (list :expr e2))))))))
        (:var
         (let ((kind (second s)))
           (loop for (pattern init) in (third s)
                 append (cond ((contains-yield-p pattern)
                               (multiple-value-bind (pre value) (lift-to-temp-always init)
                                 (append pre
                                         (if (eq kind :var)
                                             (cons (list :var :var
                                                         (mapcar (lambda (id)
                                                                   (list (list :id (second id)) nil))
                                                                 (pattern-names pattern)))
                                                   (lift-destructure pattern value :assign))
                                             (cons (list :%declare kind
                                                         (mapcar #'second (pattern-names pattern)))
                                                   (lift-destructure pattern value :init))))))
                              ((and init (contains-yield-p init))
                               (multiple-value-bind (pre init2) (lift-expr init)
                                 (append pre (list (list :var kind (list (list pattern init2)))))))
                              (t (list (list :var kind (list (list pattern init)))))))))
        (:return (multiple-value-bind (pre e) (lift-expr (second s))
                   (append pre (list (list :return e)))))
        (:throw (multiple-value-bind (pre e) (lift-expr (second s))
                  (append pre (list (list :throw e)))))
        (:if (multiple-value-bind (pre test) (lift-expr (second s))
               (append pre (list (list :if test (lift-sub (third s))
                                       (and (fourth s) (lift-sub (fourth s))))))))
        (:block (list (list :block (lift-stmts (second s)))))
        (:%stmts (list (list :%stmts (lift-stmts (second s)))))
        (:for
         (destructuring-bind (init test update body) (cdr s)
           (if (or (contains-yield-p init) (contains-yield-p test) (contains-yield-p update))
               (let ((init-stmts (cond ((null init) nil)
                                       ((eq (car init) :var) (lift-stmt init))
                                       (t (lift-stmt (list :expr init))))))
                 (multiple-value-bind (test-pre test2) (lift-opt test)
                   (let ((update-stmts (and update (lift-stmt (list :expr update)))))
                     (let ((loop-node (list :%loop nil test-pre test2 update-stmts
                                            (lift-sub body))))
                       (if (and init (eq (car init) :var) (not (eq (second init) :var)))
                           (list (list :block (append init-stmts (list loop-node))))
                           (append init-stmts (list loop-node)))))))
               (list (list :for init test update (lift-sub body))))))
        (:for-in
         (destructuring-bind (left right body) (cdr s)
           (multiple-value-bind (pre right2) (lift-expr right)
             (multiple-value-bind (left2 body2) (lift-for-head left body)
               (append pre (list (list :for-in left2 right2 body2)))))))
        (:for-of
         (destructuring-bind (left right body await) (cdr s)
           (multiple-value-bind (pre right2) (lift-expr right)
             (multiple-value-bind (left2 body2) (lift-for-head left body)
               (append pre (list (list :for-of left2 right2 body2 await)))))))
        (:while
         (destructuring-bind (test body) (cdr s)
           (if (contains-yield-p test)
               (multiple-value-bind (pre test2) (lift-expr test)
                 (list (list :%loop nil pre test2 nil (lift-sub body))))
               (list (list :while test (lift-sub body))))))
        (:do-while
         (destructuring-bind (body test) (cdr s)
           (if (contains-yield-p test)
               (multiple-value-bind (pre test2) (lift-expr test)
                 (list (list :%loop nil nil nil
                             (append pre
                                     (list (list :if (list :unary "!" test2)
                                                 (list :break nil) nil)))
                             (lift-sub body))))
               (list (list :do-while (lift-sub body) test)))))
        (:try
         (destructuring-bind (block handler finalizer) (cdr s)
           (when (and handler (car handler) (contains-yield-p (car handler)))
             (lift-unsupported "a catch parameter"))
           (list (list :try (lift-stmts block)
                       (and handler (cons (car handler) (lift-stmts (cdr handler))))
                       (and finalizer (cons :finally (lift-stmts (cdr finalizer))))))))
        (:switch
         (destructuring-bind (disc cases) (cdr s)
           (multiple-value-bind (pre disc2) (lift-expr disc)
             (append pre
                     (list (list :switch disc2
                                 (loop for c in cases
                                       do (when (and (car c) (contains-yield-p (car c)))
                                            (lift-unsupported "a case expression"))
                                       collect (cons (car c) (lift-stmts (cdr c))))))))))
        (:labeled
         (let ((r (lift-stmt (third s))))
           (append (butlast r) (list (list :labeled (second s) (car (last r)))))))
        (:with (multiple-value-bind (pre object) (lift-expr (second s))
                 (append pre (list (list :with object (lift-sub (third s)))))))
        (:class-declaration
         (multiple-value-bind (pre class) (lift-expr (second s))
           (append pre (list (list :class-declaration class)))))
        (:export-declaration
         (loop for x in (lift-stmt (second s))
               collect (if (member (car x) '(:var :class-declaration :function-declaration))
                           (list :export-declaration x)
                           x)))
        (:export-default
         (if (eq (car (second s)) :class-declaration)
             (multiple-value-bind (pre class) (lift-expr (second (second s)))
               (append pre (list (list :export-default (list :class-declaration class)))))
             (multiple-value-bind (pre e) (lift-expr (second s))
               (append pre (list (list :export-default e)))))))))

;;; ---- expressions

(defun lift-sequence (exprs)
  "EXPRS are evaluated in order.  Two values: the statements to run first
and the expressions that replace EXPRS."
  (let ((last (position-if #'contains-yield-p exprs :from-end t))
        (pre '()) (out '()) (i 0))
    (if (null last)
        (values nil exprs)
        (progn
          (dolist (x exprs)
            (cond ((> i last) (push x out))
                  ((eq (car x) :hole) (push x out))
                  ((eq (car x) :spread)
                   (multiple-value-bind (p e2) (lift-expr (second x))
                     (setf pre (append pre p))
                     (if (< i last)
                         (let ((temp (new-temp)))
                           (setf pre (append pre (list (temp-assign temp (list :array (list (list :spread e2)))))))
                           (push (list :spread (temp-ref temp)) out))
                         (push (list :spread e2) out))))
                  (t
                   (multiple-value-bind (p e2) (lift-expr x)
                     (setf pre (append pre p))
                     (if (and (< i last) (not (trivial-expr-p e2)))
                         (let ((temp (new-temp)))
                           (setf pre (append pre (list (temp-assign temp e2))))
                           (push (temp-ref temp) out))
                         (push e2 out)))))
            (incf i))
          (values pre (nreverse out))))))

(defun lift-to-temp (expr)
  "Two values: statements, and a temporary reference holding EXPR's value."
  (multiple-value-bind (pre e2) (lift-expr expr)
    (if (trivial-expr-p e2)
        (values pre e2)
        (let ((temp (new-temp)))
          (values (append pre (list (temp-assign temp e2))) (temp-ref temp))))))

(defun lift-conditional (pre-test test-form then-expr else-expr result-temp)
  "if (TEST-FORM) RESULT = THEN-EXPR [else RESULT = ELSE-EXPR]"
  (flet ((branch (e)
           (and e
                (multiple-value-bind (p e2) (lift-expr e)
                  (list :%stmts (append p (list (temp-assign result-temp e2))))))))
    (append pre-test
            (list (list :if test-form (branch then-expr) (branch else-expr))))))

(defun lift-reference (target)
  "For an assignment target or the callee of a call that contains a yield
or precedes one.  Three values: statements, the new target (whose own
subexpressions are temporaries), and the temporary of the base object (or
NIL)."
  (ecase (car target)
    (:id (values nil target nil))
    ((:member :private-member)
     (multiple-value-bind (pre obj) (lift-to-temp (second target))
       (values pre (list (car target) obj (third target)) obj)))
    (:index
     (multiple-value-bind (pre1 obj) (lift-to-temp (second target))
       (multiple-value-bind (pre2 prop) (lift-to-temp (third target))
         (values (append pre1 pre2) (list :index obj prop) obj))))
    (:super-member (values nil target (list :this)))
    (:super-index
     (multiple-value-bind (pre prop) (lift-to-temp (second target))
       (values pre (list :super-index prop) (list :this))))))

(defun lift-expr (e)
  "Two values: the statements to run first, and the expression (without
yield) that then gives the value of E."
  (if (not (contains-yield-p e))
      (values nil e)
      (ecase (car e)
        (:yield
         (multiple-value-bind (pre arg) (lift-opt (second e))
           (let ((temp (new-temp)))
             (values (append pre (list (list :%yield (temp-ref temp) arg (third e))))
                     (temp-ref temp)))))
        (:await
         (multiple-value-bind (pre arg) (lift-expr (second e))
           (let ((temp (new-temp)))
             (values (append pre (list (list :%await (temp-ref temp) arg)))
                     (temp-ref temp)))))
        (:binary
         (multiple-value-bind (pre ops) (lift-sequence (list (third e) (fourth e)))
           (values pre (list :binary (second e) (first ops) (second ops)))))
        (:unary
         (let ((arg (third e)))
           (if (and (equal (second e) "delete")
                    (member (car arg) '(:member :index :super-member :super-index)))
               (multiple-value-bind (pre target) (lift-reference arg)
                 (values pre (list :unary "delete" target)))
               (multiple-value-bind (pre a) (lift-expr arg)
                 (values pre (list :unary (second e) a))))))
        (:update
         (multiple-value-bind (pre target) (lift-reference (fourth e))
           (values pre (list :update (second e) (third e) target))))
        (:logical
         (destructuring-bind (op left right) (cdr e)
           (if (contains-yield-p right)
               (multiple-value-bind (pre l) (lift-expr left)
                 (let ((temp (new-temp)))
                   (values
                    (lift-conditional
                     (append pre (list (temp-assign temp l)))
                     (cond ((string= op "&&") (temp-ref temp))
                           ((string= op "||") (list :unary "!" (temp-ref temp)))
                           (t (list :%nullish (temp-ref temp))))
                     right nil temp)
                    (temp-ref temp))))
               (multiple-value-bind (pre l) (lift-expr left)
                 (values pre (list :logical op l right))))))
        (:cond
         (destructuring-bind (test then else) (cdr e)
           (multiple-value-bind (pre test2) (lift-expr test)
             (if (or (contains-yield-p then) (contains-yield-p else))
                 (let ((temp (new-temp)))
                   (values (lift-conditional pre test2 then else temp) (temp-ref temp)))
                 (values pre (list :cond test2 then else))))))
        (:seq
         (let ((pre '()) (exprs (second e)))
           (loop for (x . more) on exprs
                 do (multiple-value-bind (p x2) (lift-expr x)
                      (setf pre (append pre p))
                      (if more
                          (unless (trivial-expr-p x2)
                            (setf pre (append pre (list (list :expr x2)))))
                          (return (values pre x2)))))))
        (:assign (lift-assign e))
        ((:call :new)
         (destructuring-bind (callee args) (cdr e)
           (cond ((and (eq (car e) :call)
                       (member (car callee) '(:member :index :super-member :super-index
                                              :private-member))
                       (contains-yield-in-list args))
                  (multiple-value-bind (pre target base) (lift-reference callee)
                    (let ((f (new-temp)))
                      (multiple-value-bind (pre2 args2) (lift-sequence args)
                        (values (append pre (list (temp-assign f target)) pre2)
                                (list :%call-this (temp-ref f) base args2))))))
                 ((and (eq (car callee) :id) (eq (car e) :call))
                  (multiple-value-bind (pre args2) (lift-sequence args)
                    (values pre (list :call callee args2))))
                 (t
                  (multiple-value-bind (pre ops) (lift-sequence (cons callee args))
                    (values pre (list (car e) (car ops) (cdr ops))))))))
        (:super-call
         (multiple-value-bind (pre args) (lift-sequence (second e))
           (values pre (list :super-call args))))
        ((:member :private-member)
         (multiple-value-bind (pre obj) (lift-expr (second e))
           (values pre (list (car e) obj (third e)))))
        (:index
         (multiple-value-bind (pre ops) (lift-sequence (list (second e) (third e)))
           (values pre (list :index (first ops) (second ops)))))
        (:super-index
         (multiple-value-bind (pre prop) (lift-expr (second e))
           (values pre (list :super-index prop))))
        (:array
         (multiple-value-bind (pre elements) (lift-sequence (second e))
           (values pre (list :array elements))))
        (:object (lift-object e))
        (:template
         (multiple-value-bind (pre exprs) (lift-sequence (third e))
           (values pre (list :template (second e) exprs))))
        (:tagged-template
         (destructuring-bind (tag cooked raw exprs) (cdr e)
           (if (and (member (car tag) '(:member :index)) (contains-yield-in-list exprs))
               (multiple-value-bind (pre target) (lift-reference tag)
                 (multiple-value-bind (pre2 exprs2) (lift-sequence exprs)
                   (values (append pre pre2) (list :tagged-template target cooked raw exprs2))))
               (multiple-value-bind (pre ops) (lift-sequence (cons tag exprs))
                 (values pre (list :tagged-template (car ops) cooked raw (cdr ops)))))))
        (:spread
         (multiple-value-bind (pre x) (lift-expr (second e))
           (values pre (list :spread x))))
        ((:import-call :%nullish)
         (multiple-value-bind (pre x) (lift-expr (second e))
           (values pre (list (car e) x))))
        (:private-in
         (multiple-value-bind (pre x) (lift-expr (third e))
           (values pre (list :private-in (second e) x))))
        (:class (lift-class e))
        (:optional-chain (lift-optional-chain e)))))

(defun lift-assign (e)
  (destructuring-bind (op target value) (cdr e)
    (cond
      ((member (car target) '(:array-pattern :object-pattern))
       (if (contains-yield-p target)
           (multiple-value-bind (pre v) (lift-to-temp-always value)
             (values (append pre (lift-destructure target v :assign)) v))
           (multiple-value-bind (pre v) (lift-expr value)
             (values pre (list :assign op target v)))))
      ((not (contains-yield-p value))
       ;; the yield is in the target
       (multiple-value-bind (pre target2) (lift-reference target)
         (values pre (list :assign op target2 value))))
      ((string= op "=")
       (multiple-value-bind (pre target2) (lift-reference target)
         (multiple-value-bind (pre2 v) (lift-expr value)
           (values (append pre pre2) (list :assign "=" target2 v)))))
      ((member op '("&&=" "||=" "??=") :test #'string=)
       (multiple-value-bind (pre target2) (lift-reference target)
         (let ((temp (new-temp)))
           (multiple-value-bind (pre2 v) (lift-expr value)
             (values
              (append pre
                      (list (temp-assign temp target2))
                      (list (list :if
                                  (cond ((string= op "&&=") (temp-ref temp))
                                        ((string= op "||=") (list :unary "!" (temp-ref temp)))
                                        (t (list :%nullish (temp-ref temp))))
                                  (list :%stmts
                                        (append pre2
                                                (list (temp-assign
                                                       temp
                                                       (list :assign "=" (copy-tree-shallow target2) v)))))
                                  nil)))
              (temp-ref temp))))))
      (t
       (multiple-value-bind (pre target2) (lift-reference target)
         (let ((temp (new-temp)))
           (multiple-value-bind (pre2 v) (lift-expr value)
             (values (append pre (list (temp-assign temp target2)) pre2)
                     (list :assign "=" (copy-tree-shallow target2)
                           (list :binary (subseq op 0 (1- (length op))) (temp-ref temp) v))))))))))

(defun copy-tree-shallow (node)
  "A copy of a small node made of temporaries (no node may occur twice in
the tree: the analysis writes into nodes)."
  (cond ((atom node) node)
        ((and (eq (car node) :id) (stringp (second node))) (list :id (second node)))
        (t (mapcar #'copy-tree-shallow node))))

(defun lift-object (e)
  (let ((ops '()))
    (dolist (p (second e))
      (ecase (car p)
        (:prop (when (consp (second p)) (push (second (second p)) ops))
         (push (third p) ops))
        ((:method :get :set) (when (consp (second p)) (push (second (second p)) ops)))
        ((:spread :proto) (push (second p) ops))))
    (multiple-value-bind (pre new) (lift-sequence (nreverse ops))
      (flet ((key (k) (if (consp k) (list :computed (pop new)) k)))
        (values pre
                (list :object
                      (loop for p in (second e)
                            collect (ecase (car p)
                                      (:prop (let ((k (key (second p))))
                                               (list :prop k (pop new))))
                                      ((:method :get :set)
                                       (list (car p) (key (second p)) (third p)))
                                      ((:spread :proto) (list (car p) (pop new)))))))))))

(defun lift-class (e)
  (destructuring-bind (name heritage members &rest plist) (cdr e)
    (let ((ops '()))
      (when heritage (push heritage ops))
      (dolist (m members)
        (let ((key (third m)))
          (when (and (consp key) (eq (car key) :computed)) (push (second key) ops))))
      (multiple-value-bind (pre new) (lift-sequence (nreverse ops))
        (values pre
                (list* :class name (and heritage (pop new))
                       (loop for m in members
                             collect (let ((key (third m)))
                                       (if (and (consp key) (eq (car key) :computed))
                                           (list :member (second m) (list :computed (pop new))
                                                 (fourth m) (fifth m))
                                           m)))
                       plist))))))

(defun lift-optional-chain (e)
  "Take the chain apart: each link is evaluated into a temporary."
  (let ((result (new-temp))
        (pre '()))
    ;; Evaluate a link; returns the statements (in order) that leave its
    ;; value in a temporary, with an early exit expressed by nesting.
    (labels ((link (node k)
               ;; K is called with (expr this-expr) and returns statements
               (case (car node)
                 ((:optional-member :optional-index :optional-call :optional-private-member)
                  (link-base
                   (second node)
                   (lambda (base this)
                     (let ((b (new-temp)))
                       (list (temp-assign b base)
                             (list :if (list :%nullish (temp-ref b))
                                   (temp-assign result (list :%undefined))
                                   (list :%stmts
                                         (rest-of-link node (temp-ref b) this k))))))))
                 ((:member :index :call :private-member)
                  (link-base
                   (second node)
                   (lambda (base this)
                     (rest-of-link node base this k))))
                 (t (multiple-value-bind (p x) (lift-expr node)
                      (append p (funcall k x nil))))))
             (link-base (node k)
               (if (member (car node) '(:optional-member :optional-index :optional-call
                                        :optional-private-member :member :index :call
                                        :private-member))
                   (link node k)
                   (multiple-value-bind (p x) (lift-expr node)
                     (append p (funcall k x nil)))))
             (rest-of-link (node base this k)
               (ecase (car node)
                 ((:optional-member :member)
                  (let ((o (new-temp)))
                    (cons (temp-assign o base)
                          (funcall k (list :member (temp-ref o) (third node)) (temp-ref o)))))
                 ((:optional-private-member :private-member)
                  (let ((o (new-temp)))
                    (cons (temp-assign o base)
                          (funcall k (list :private-member (temp-ref o) (third node)) (temp-ref o)))))
                 ((:optional-index :index)
                  (let ((o (new-temp)))
                    (multiple-value-bind (p prop) (lift-to-temp (third node))
                      (append (list (temp-assign o base)) p
                              (funcall k (list :index (temp-ref o) prop) (temp-ref o))))))
                 ((:optional-call :call)
                  (let ((f (new-temp)))
                    (multiple-value-bind (p args) (lift-sequence (third node))
                      (append (list (temp-assign f base)) p
                              (funcall k (list :%call-this (temp-ref f)
                                               (or this (list :%undefined)) args)
                                       nil))))))))
      (setf pre (link (second e)
                      (lambda (expr this)
                        (declare (ignore this))
                        (list (temp-assign result expr)))))
      (values pre (temp-ref result)))))

;;; ---- destructuring with yields inside the pattern
;;;
;;; The pattern is taken apart into statements.  Made here: the statement
;;; (:%declare KIND NAMES), which declares let/const names that the
;;; following (:%init ...) statements initialize, and the expressions
;;; (:%iter-open e) (an iterator record), (:%iter-step r), (:%iter-rest r),
;;; (:%iter-close r), (:%iter-close-quiet r), (:%require-coercible e),
;;; (:%to-key e) and (:%object-rest source KEYS).

(defun lift-to-temp-always (expr)
  "Like LIFT-TO-TEMP, but the result is always a fresh temporary."
  (multiple-value-bind (pre e2) (lift-expr expr)
    (let ((temp (new-temp)))
      (values (append pre (list (temp-assign temp e2))) (temp-ref temp)))))

(defun lift-for-head (left body)
  "Two values: the new head and body of a for-in/for-of loop."
  (if (not (contains-yield-p left))
      (values left (lift-sub body))
      (let ((temp (new-temp)))
        (values (temp-ref temp)
                (list :block
                      (append
                       (if (eq (car left) :var)
                           (let ((kind (second left))
                                 (pattern (first (first (third left)))))
                             (if (eq kind :var)
                                 (lift-destructure pattern (temp-ref temp) :assign)
                                 (cons (list :%declare kind
                                             (mapcar #'second (pattern-names pattern)))
                                       (lift-destructure pattern (temp-ref temp) :init))))
                           (lift-destructure left (temp-ref temp) :assign))
                       (lift-stmt body)))))))

(defun lift-destructure (pattern source mode)
  "The statements that destructure SOURCE (a temporary or a trivial
expression; it is evaluated several times) into PATTERN.  MODE: :assign or :init."
  (flet ((fresh (expr)
           (let ((temp (new-temp)))
             (values (temp-ref temp) (temp-assign temp expr)))))
    (case (car pattern)
      (:default
       (multiple-value-bind (value assign) (fresh source)
         (multiple-value-bind (pre e2) (lift-expr (third pattern))
           (append (list assign
                         (list :if (list :binary "===" (copy-tree-shallow value) (list :%undefined))
                               (list :%stmts
                                     (append pre
                                             (list (list :expr
                                                         (list :assign "=" (copy-tree-shallow value)
                                                               e2)))))
                               nil))
                   (lift-destructure (second pattern) (copy-tree-shallow value) mode)))))
      (:object-pattern
       (let ((stmts (list (list :expr (list :%require-coercible (copy-tree-shallow source)))))
             (keys '()))
         (dolist (p (second pattern))
           (cond
             ((eq (car p) :rest)
              (multiple-value-bind (value assign)
                  (fresh (list* :%object-rest (copy-tree-shallow source) (reverse keys)))
                (setf stmts (append stmts (list assign)
                                    (lift-destructure (second p) value mode)))))
             (t
              (let ((key (second p)))
                (multiple-value-bind (key-expr key-pre)
                    (if (consp key)
                        (multiple-value-bind (pre k2) (lift-expr (second key))
                          (multiple-value-bind (kv assign) (fresh (list :%to-key k2))
                            (values kv (append pre (list assign)))))
                        (values (list :str key) nil))
                  (push (copy-tree-shallow key-expr) keys)
                  (multiple-value-bind (value assign)
                      (fresh (list :index (copy-tree-shallow source) key-expr))
                    (setf stmts (append stmts key-pre (list assign)
                                        (lift-destructure (third p) value mode)))))))))
         stmts))
      (:array-pattern
       (multiple-value-bind (record open) (fresh (list :%iter-open (copy-tree-shallow source)))
         (let ((body '())
               (e (new-temp)))
           (dolist (element (second pattern))
             (case (car element)
               (:hole (setf body (append body (list (list :expr (list :%iter-step
                                                                        (copy-tree-shallow record)))))))
               (:rest
                (multiple-value-bind (value assign)
                    (fresh (list :%iter-rest (copy-tree-shallow record)))
                  (setf body (append body (list assign)
                                     (lift-destructure (second element) value mode)))))
               (t
                ;; a property reference as target is evaluated before the step
                (let* ((default (and (eq (car element) :default) (third element)))
                       (target (if default (second element) element))
                       (pre '()))
                  (when (and (eq mode :assign)
                             (member (car target) '(:member :index :private-member
                                                    :super-member :super-index)))
                    (multiple-value-bind (p target2) (lift-reference target)
                      (setf pre p
                            element (if default (list :default target2 default) target2))))
                  (multiple-value-bind (value assign)
                      (fresh (list :%iter-step (copy-tree-shallow record)))
                    (setf body (append body pre (list assign)
                                       (lift-destructure element value mode))))))))
           (list open
                 (list :try body
                       (list (temp-ref e)
                             (list :expr (list :%iter-close-quiet (copy-tree-shallow record)))
                             (list :throw (temp-ref e)))
                       (list :finally
                             (list :expr (list :%iter-close (copy-tree-shallow record)))))))))
      (t
       (cond ((eq mode :init) (list (list :%init pattern source)))
             ((contains-yield-p pattern)
              (multiple-value-bind (pre target) (lift-reference pattern)
                (append pre (list (list :expr (list :assign "=" target source))))))
             (t (list (list :expr (list :assign "=" pattern source)))))))))
