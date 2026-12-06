;;;; Running scripts; direct and indirect eval; the Function constructor.

(defpackage :clairn/js/eval
  (:use :cl :clairn/util)
  (:import-from :clairn/js/lexer #:js-syntax-error #:js-syntax-error-line #:js-syntax-error-message)
  (:import-from :clairn/js/parser #:*ps-offsets* #:make-offset-log)
  (:import-from :clairn/js/parser-stmt #:parse-function-constructor #:parse-script)
  (:import-from :clairn/js/types #:*realm* #:+attr-accessor+ #:+attr-configurable+
                #:+attr-enumerable+ #:+attr-writable+ #:binding-value #:code #:fn-realm
                #:js-string-p #:key #:make-binding #:make-descriptor #:make-source-with-offsets
                #:obj-shape #:pkey-name #:realm #:realm-global #:realm-lexicals #:shape-proto
                #:code-shared #:source-realm
                #:source #:source-column-offset #:source-line-offset #:source-offsets)
  (:import-from :clairn/js/shapes #:replace-dictionary-shape #:set-object-shape-proto)
  (:import-from :clairn/js/objects #:has-own-property #:js-define-own-property #:js-is-extensible
                #:js-put #:own-property)
  (:import-from :clairn/js/convert #:flat #:to-string)
  (:import-from :clairn/js/function #:get-prototype-from-constructor #:make-closure
                #:throw-syntax-error #:throw-type-error)
  (:import-from :clairn/js/scope #:%make-scope #:*current-source* #:*loop-depth* #:*scope*
                #:*shared-code* #:scope-children #:scope-code #:scope-contains-eval
                #:analyze-function #:analyze-program #:function-like-p #:function-node-code
                #:layout-function #:lexical-kind-p #:name-key #:pattern-names #:scope
                #:scope-annexb-names #:scope-annexb-skipped #:scope-arrow #:scope-body-scope
                #:scope-depth #:scope-dynamic-slot #:scope-find #:scope-function #:scope-functions
                #:scope-global-functions #:scope-global-vars #:scope-kind #:scope-node
                #:scope-parent #:scope-size #:scope-strict #:scope-tdz-slots #:scope-vars #:var
                #:var-data #:var-index #:var-kind #:var-name #:var-scope)
  (:import-from :clairn/js/compile-core #:%make-ctx #:%tdz #:*cscope* #:*ctx* #:*labels*
                #:*pending-labels* #:compile-statements #:env-up)
  (:import-from :clairn/js/compile-expr #:concat-strings #:direct-eval)
  (:export #:compile-top-level #:create-dynamic-function #:indirect-eval #:parse-and-analyze
           #:run-script
           #:syntax-error-to-js #:with-syntax-errors))
(in-package :clairn/js/eval)

(defun syntax-error-to-js (condition)
  "Throw the SyntaxError object for a JS-SYNTAX-ERROR condition."
  (let ((line (js-syntax-error-line condition)))
    ;; (the line in the file of the source, for an inline script)
    (when (and line (> line 0) *current-source*)
      (incf line (source-line-offset *current-source*)))
    (throw-syntax-error "~A~A" (js-syntax-error-message condition)
                        (if (and line (> line 0))
                            (format nil " (line ~D)" line)
                            ""))))

(defmacro with-syntax-errors (&body body)
  "Evaluate BODY; a syntax error of the parser or of the analysis is thrown
as a JavaScript SyntaxError."
  `(handler-case (progn ,@body)
     (js-syntax-error (c) (syntax-error-to-js c))))

(defun compile-top-level (scope body kind)
  "Compile the statements BODY of a script, eval or module whose scope is
SCOPE.  Two values: a (lambda (env)) that runs them and returns the
completion value, and the prologue (lambda (env)) that prepares ENV."
  (let* ((cell (if (eq kind :module) nil (list :undefined)))
         (*ctx* (%make-ctx :fscope scope :strict (scope-strict scope) :realm *realm*
                           :ret (list nil) :completion cell
                           :source *current-source*))
         (*cscope* scope)
         (*labels* nil)
         (*pending-labels* nil)
         (tdz (remove-duplicates (scope-tdz-slots scope)))
         (functions (loop for (var . node) in (scope-functions scope)
                          collect (cons (var-index var) (function-node-code node))))
         (stmts (compile-statements body)))
    (declare (function stmts))
    (values
     (lambda (env)
       (when cell (setf (car cell) :undefined))
       (funcall stmts env)
       (if cell (car cell) :undefined))
     (lambda (env)
       (dolist (i tdz) (setf (svref env i) '%tdz))
       (dolist (f functions)
         (setf (svref env (car f)) (make-closure (cdr f) env)))))))

;;; ---- scripts

(defun can-declare-global-function (global key)
  (multiple-value-bind (value attrs) (own-property global key)
    (declare (ignore value))
    (cond ((null attrs) (js-is-extensible global))
          ((logtest attrs +attr-configurable+) t)
          ((and (not (logtest attrs +attr-accessor+))
                (logtest attrs +attr-writable+) (logtest attrs +attr-enumerable+))
           t)
          (t nil))))

(defun create-global-function-binding (global key function deletable)
  (multiple-value-bind (value attrs) (own-property global key)
    (declare (ignore value))
    (if (or (null attrs) (logtest attrs +attr-configurable+))
        (js-define-own-property
         global key
         (make-descriptor :value function :writable t :enumerable t :configurable deletable)
         t)
        (js-define-own-property global key (make-descriptor :value function) t))
    (js-put global key function)))

(defun create-global-var-binding (global key deletable)
  (when (and (not (has-own-property global key)) (js-is-extensible global))
    (js-define-own-property
     global key
     (make-descriptor :value :undefined :writable t :enumerable t :configurable deletable)
     t)))

(defun global-declaration-instantiation (realm scope env)
  "GlobalDeclarationInstantiation for the script whose scope is SCOPE."
  (let ((global (realm-global realm))
        (lexicals (realm-lexicals realm)))
    ;; Annex B: a function in a block makes a var only when it could be declared
    (dolist (key (scope-annexb-names scope))
      (when (and (member key (scope-global-vars scope))
                 (not (var-declared-in-body-p (scope-node scope) key))
                 (or (gethash key lexicals)
                     (not (can-declare-global-function global key))))
        (push key (scope-annexb-skipped scope))
        (setf (scope-global-vars scope) (remove key (scope-global-vars scope)))))
    ;; checks
    (dolist (v (scope-vars scope))
      (when (eq (var-kind v) :global-lexical)
        (let ((key (var-name v)))
          (when (gethash key lexicals)
            (throw-syntax-error "Identifier '~A' has already been declared" (pkey-name key)))
          (multiple-value-bind (value attrs) (own-property global key)
            (declare (ignore value))
            (when (and attrs (not (logtest attrs +attr-configurable+)))
              (throw-syntax-error "Identifier '~A' has already been declared"
                                  (pkey-name key)))))))
    (dolist (key (scope-global-vars scope))
      (when (gethash key lexicals)
        (throw-syntax-error "Identifier '~A' has already been declared" (pkey-name key))))
    (dolist (f (scope-global-functions scope))
      (when (gethash (car f) lexicals)
        (throw-syntax-error "Identifier '~A' has already been declared" (pkey-name (car f))))
      (unless (can-declare-global-function global (car f))
        (throw-type-error "Cannot declare global function '~A'" (pkey-name (car f)))))
    (dolist (key (scope-global-vars scope))
      (unless (or (has-own-property global key) (js-is-extensible global))
        (throw-type-error "Cannot declare global variable '~A'" (pkey-name key))))
    ;; bindings
    (let ((new-lexical nil))
      (dolist (v (scope-vars scope))
        (when (eq (var-kind v) :global-lexical)
          ;; (the compiler finds the cell there: GLOBAL-LEXICAL-CELL)
          (let ((cell (make-binding '%tdz (not (eq (var-data v) :const)))))
            (setf (gethash (var-name v) lexicals) cell)
            (setf new-lexical t))))
      (when new-lexical
        ;; the inline caches of global variables must look again
        (replace-dictionary-shape global)))
    (dolist (f (scope-global-functions scope))
      (create-global-function-binding
       global (car f) (make-closure (function-node-code (cdr f)) env) nil))
    (dolist (key (reverse (scope-global-vars scope)))
      (create-global-var-binding global key nil))))

(defun mark-const-lexicals (scope body)
  "Remember which global lexical bindings of SCOPE are constants."
  (dolist (s body)
    (when (and (eq (car s) :var) (eq (second s) :const))
      (dolist (d (third s))
        (dolist (id (pattern-names (first d)))
          (let ((v (scope-find scope (name-key (second id)))))
            (when v (setf (var-data v) :const))))))))

(defvar *script-cache* (make-hash-table :test 'equal)
  "The parsed and analyzed scripts, for the next run of the same text (a page
loaded again, the frames of a page): text -> list of SCRIPT-CACHE-ENTRY.")

(defvar *script-cache-units* 0 "The code units of the texts in *SCRIPT-CACHE*.")

(defparameter *script-cache-limit* (* 8 1024 1024)
  "At most this many code units of text are kept in *SCRIPT-CACHE*.")

(defstruct (script-cache-entry
            (:constructor make-script-cache-entry (kind name line column scope body source)))
  kind name line column scope body source)

(defun cached-script (kind text name line column)
  (find-if (lambda (e) (and (eq (script-cache-entry-kind e) kind)
                            (equal (script-cache-entry-name e) name)
                            (eql (script-cache-entry-line e) line)
                            (eql (script-cache-entry-column e) column)))
           (gethash text *script-cache*)))

(defun cache-script (text entry)
  (when (> (+ *script-cache-units* (length text)) *script-cache-limit*)
    (clrhash *script-cache*)
    (setf *script-cache-units* 0))
  (unless (gethash text *script-cache*)
    (incf *script-cache-units* (length text)))
  (push entry (gethash text *script-cache*)))

(defun parse-and-analyze (kind text name line column parse)
  "The analyzed scope, the body and the source of the program TEXT (KIND:
:script or :module; PARSE: the function that parses TEXT): from the cache,
or parsed (and kept there when its analysis is the same in every realm)."
  (let ((entry (cached-script kind text name line column)))
    (if entry
        (values (script-cache-entry-scope entry) (script-cache-entry-body entry)
                (script-cache-entry-source entry))
        ;; (the source of a program that may be cached belongs to no realm:
        ;; its code is compiled for the realm of each closure)
        (let* ((source (let ((s (make-source-with-offsets text name)))
                         (setf (source-realm s) nil
                               (source-line-offset s) (1- line)
                               (source-column-offset s) (1- column))
                         s))
               (*current-source* source)
               (*shared-code* t))
          (multiple-value-bind (scope body)
              (with-syntax-errors
                (let* ((program (let ((*ps-offsets* (source-offsets source)))
                                  (funcall parse text)))
                       (scope (analyze-program program kind :source source)))
                  (values scope (second program))))
            (when (eq kind :script) (mark-const-lexicals scope body))
            ;; a direct eval adds to the scopes as it runs, and the Annex B
            ;; functions are declared or not by what the realm has: those
            ;; programs are not kept
            (if (or (scope-contains-eval scope) (scope-annexb-names scope))
                (progn (setf (source-realm source) *realm*)
                       (unshare-codes scope))
                (cache-script text (make-script-cache-entry kind name line column
                                                            scope body source)))
            (values scope body source))))))

(defun unshare-codes (scope)
  "Make the codes of the functions under SCOPE those of the realm of the
script (not CODE-SHARED)."
  ;; (a list of the scopes to visit, not a recursion: the scopes may nest deeply)
  (let ((pending (list scope)))
    (loop while pending
          do (let* ((s (pop pending))
                    (code (scope-code s)))
               (when code (setf (code-shared code) nil))
               (dolist (child (scope-children s))
                 (push child pending))))))

(defun run-script (text &key (name "script") (realm *realm*) (line 1) (column 1))
  "Evaluate the script TEXT (a UTF-16 string) in REALM; returns its
completion value.  Throws JavaScript exceptions (also for syntax errors).
LINE and COLUMN: where TEXT starts in its file."
  (let ((*realm* realm))
    (multiple-value-bind (scope body source)
        (parse-and-analyze :script text name line column #'parse-script)
      (let ((*current-source* source)
            (env (make-array (scope-size scope) :initial-element :undefined)))
        (setf (svref env 0) nil)
        (global-declaration-instantiation realm scope env)
        (multiple-value-bind (run prepare) (compile-top-level scope body :script)
          (funcall (the function prepare) env)
          (funcall (the function run) env))))))

;;; ---- eval

(defun eval-context-options (scope)
  "The parser options for an eval whose call is in SCOPE."
  (let ((in-function nil) (in-method nil) (in-derived nil) (in-field nil)
        (private-names '()))
    (loop for s = scope then (scope-parent s)
          while s
          do (when (eq (scope-kind s) :class)
               (dolist (v (scope-vars s))
                 (when (eq (var-kind v) :private)
                   (push (subseq (pkey-name (var-name v)) 1) private-names))))
             (when (and (eq (scope-kind s) :function) (not (scope-arrow s)))
               (let* ((node (scope-node s))
                      (kind (getf (cddddr node) :kind :normal)))
                 (unless in-function
                   (setf in-function t)
                   (when (member kind '(:method :getter :setter :constructor
                                        :derived-constructor :field-init))
                     (setf in-method t))
                   (when (eq kind :derived-constructor) (setf in-derived t))
                   (when (eq kind :field-init) (setf in-field t))))))
    (list :in-function in-function :in-method in-method
          :in-derived-constructor in-derived :in-class-field-init in-field
          :private-names private-names)))

(defun eval-var-scope (scope)
  "The function-like scope that receives the vars of a sloppy eval whose
scope is SCOPE: the nearest that is not itself a sloppy eval."
  (loop for s = (scope-parent scope) then (scope-parent s)
        do (cond ((null s) (return nil))
                 ((and (function-like-p s)
                       (not (and (eq (scope-kind s) :eval) (not (scope-strict s)))))
                  (return s)))))

(defun var-declared-in-body-p (program key)
  "True when the program declares KEY with a var statement or a top-level
function (and not only through a function in a block)."
  (let ((found nil))
    (labels ((walk (s top)
               (case (car s)
                 (:var (when (eq (second s) :var)
                         (dolist (d (third s))
                           (dolist (id (pattern-names (first d)))
                             (when (eq (name-key (second id)) key) (setf found t))))))
                 (:function-declaration
                  (when (and top (eq (name-key (second (second s))) key)) (setf found t)))
                 (:block (dolist (x (second s)) (walk x nil)))
                 (:if (walk (third s) nil) (when (fourth s) (walk (fourth s) nil)))
                 (:for (when (and (second s) (eq (car (second s)) :var)) (walk (second s) nil))
                  (walk (fifth s) nil))
                 ((:for-in :for-of) (when (eq (car (second s)) :var) (walk (second s) nil))
                  (walk (fourth s) nil))
                 (:while (walk (third s) nil))
                 (:do-while (walk (second s) nil))
                 (:try (dolist (x (second s)) (walk x nil))
                  (when (third s) (dolist (x (cdr (third s))) (walk x nil)))
                  (when (fourth s) (dolist (x (cdr (fourth s))) (walk x nil))))
                 (:switch (dolist (c (third s)) (dolist (x (cdr c)) (walk x nil))))
                 ((:labeled :with) (walk (third s) nil)))))
      (dolist (s (second program)) (walk s t)))
    found))

(defun eval-declaration-instantiation (realm scope env parent-env)
  "EvalDeclarationInstantiation for the sloppy eval code of SCOPE."
  (let ((var-scope (eval-var-scope scope))
        (global (realm-global realm))
        (names (scope-global-vars scope))
        (functions (scope-global-functions scope)))
    ;; Annex B: a function in a block makes a var only when that var
    ;; could be declared
    (dolist (key (scope-annexb-names scope))
      (when (and (member key names)
                 (not (var-declared-in-body-p (scope-node scope) key))
                 (or (loop for s = (scope-parent scope) then (scope-parent s)
                           until (or (null s) (eq s var-scope))
                           thereis (let ((v (scope-find s key)))
                                     (and v (member (var-kind v) '(:let :const :class :block-function
                                                                   :catch-pattern)))))
                     (and var-scope
                          (let ((v (scope-find var-scope key)))
                            (and v (member (var-kind v) '(:let :const :class :global-lexical)))))
                     (and (or (null var-scope) (not (eq (scope-kind var-scope) :function)))
                          (or (gethash key (realm-lexicals realm))
                              (not (can-declare-global-function global key))))))
        (push key (scope-annexb-skipped scope))
        (setf names (remove key names))))
    ;; a var may not hop over a lexical declaration of the same name
    (dolist (key (append names (mapcar #'car functions)))
      (loop for s = (scope-parent scope) then (scope-parent s)
            until (or (null s) (eq s var-scope))
            do (let ((v (scope-find s key)))
                 (when (and v (member (var-kind v) '(:let :const :class :block-function
                                                     :catch-pattern)))
                   (throw-syntax-error "Identifier '~A' has already been declared"
                                       (pkey-name key)))))
      (when var-scope
        (let ((v (scope-find var-scope key)))
          (when (and v (member (var-kind v) '(:let :const :class :global-lexical)))
            (throw-syntax-error "Identifier '~A' has already been declared" (pkey-name key))))))
    (cond
      ((and var-scope (eq (scope-kind var-scope) :function))
       ;; into the table of the function
       (let ((frame (env-up parent-env (scope-depth var-scope (scope-parent scope))))
             (slot (scope-dynamic-slot var-scope)))
         ;; an eval in a parameter initializer may not declare a var named
         ;; like a parameter
         (when (and (scope-body-scope var-scope)
                    (loop for s = (scope-parent scope) then (scope-parent s)
                          until (or (null s) (eq s var-scope))
                          never (eq (scope-kind s) :body)))
           (dolist (key (append names (mapcar #'car functions)))
             (let ((v (scope-find var-scope key)))
               (when (or (and v (member (var-kind v) '(:param :arguments)))
                         (and (eq key (key "arguments")) (not (scope-arrow var-scope))))
                 (throw-syntax-error "Identifier '~A' has already been declared"
                                     (pkey-name key))))))
         (flet ((declare-name (key value function-p)
                  (let ((static (or (and (scope-body-scope var-scope)
                                         (loop for s = (scope-parent scope) then (scope-parent s)
                                               until (or (null s) (eq s var-scope))
                                               thereis (eq (scope-kind s) :body))
                                         (scope-find (scope-body-scope var-scope) key))
                                    (scope-find var-scope key))))
                    (cond ((and static (not (lexical-kind-p (var-kind static))))
                           (when function-p
                             (setf (svref frame (var-index static)) value)))
                          ((null slot)
                           (error "eval: the function has no table for new variables"))
                          (t
                           (let ((table (or (svref frame slot)
                                            (setf (svref frame slot)
                                                  (make-hash-table :test 'eq)))))
                             (let ((b (gethash key table)))
                               (cond ((null b)
                                      (setf (gethash key table) (make-binding value)))
                                     (function-p (setf (binding-value b) value))))))))))
           (dolist (f functions)
             (declare-name (car f) (make-closure (function-node-code (cdr f)) env) t))
           (dolist (key (reverse names))
             (declare-name key :undefined nil)))))
      (t
       ;; global code
       (let ((lexicals (realm-lexicals realm)))
         (dolist (key (append names (mapcar #'car functions)))
           (when (gethash key lexicals)
             (throw-syntax-error "Identifier '~A' has already been declared" (pkey-name key))))
         (dolist (f functions)
           (unless (can-declare-global-function global (car f))
             (throw-type-error "Cannot declare global function '~A'" (pkey-name (car f)))))
         (dolist (key names)
           (unless (or (has-own-property global key) (js-is-extensible global))
             (throw-type-error "Cannot declare global variable '~A'" (pkey-name key))))
         (dolist (f functions)
           (create-global-function-binding
            global (car f) (make-closure (function-node-code (cdr f)) env) t))
         (dolist (key (reverse names))
           (create-global-var-binding global key t)))))))

(defun perform-eval (text parent-scope parent-env strict)
  (let* ((source (make-source-with-offsets text "eval"))
         (*current-source* source)
         (realm *realm*))
    (multiple-value-bind (scope body)
        (with-syntax-errors
          (let* ((program (let ((*ps-offsets* (source-offsets source)))
                            (apply #'parse-script text :strict strict :eval-p t
                                 (if parent-scope (eval-context-options parent-scope) nil))))
                 (scope (analyze-program program :eval :parent parent-scope :source source)))
            (values scope (second program))))
      (let ((env (make-array (scope-size scope) :initial-element :undefined)))
        (setf (svref env 0) parent-env)
        (when (scope-dynamic-slot scope)
          (setf (svref env (scope-dynamic-slot scope)) nil))
        (unless (scope-strict scope)
          (eval-declaration-instantiation realm scope env parent-env))
        (multiple-value-bind (run prepare) (compile-top-level scope body :eval)
          (funcall (the function prepare) env)
          (funcall (the function run) env))))))

(defun direct-eval (argument scope env strict)
  "eval(ARGUMENT) called directly in SCOPE with the environment ENV."
  (if (js-string-p argument)
      (perform-eval (flat argument) scope env strict)
      argument))

(defun indirect-eval (argument)
  (if (js-string-p argument)
      (perform-eval (flat argument) nil nil nil)
      argument))

;;; ---- the Function constructor

(defun create-dynamic-function (kind args new-target)
  "CreateDynamicFunction.  KIND: :normal :generator :async :async-generator.
ARGS: a simple vector of the arguments of the constructor."
  (let* ((n (length args))
         (params (if (<= n 1)
                     ""
                     (let ((parts '()))
                       (dotimes (i (1- n))
                         (when (> i 0) (push "," parts))
                         (push (to-string (svref args i)) parts))
                       (concat-strings (nreverse parts)))))
         (body (if (= n 0) "" (to-string (svref args (1- n)))))
         (realm *realm*))
    (multiple-value-bind (node text offsets)
        (let ((*ps-offsets* (make-offset-log)))
          (multiple-value-bind (node text)
              (with-syntax-errors (parse-function-constructor kind params body))
            (values node text *ps-offsets*)))
      (let* ((source (make-source-with-offsets text "anonymous" offsets))
             (*current-source* source)
             (scope (%make-scope :script nil)))
        (setf (scope-function scope) scope)
        (let ((code (with-syntax-errors
                      (let ((*scope* scope) (*loop-depth* 0))
                        (prog1 (analyze-function node)
                          (layout-function scope))))))
          (let ((f (make-closure code (vector nil))))
            (unless (or (eq new-target :undefined) (null new-target))
              (let ((proto (get-prototype-from-constructor
                            new-target
                            (ecase kind
                              (:normal :function)
                              (:generator :generator-function-prototype)
                              (:async :async-function-prototype)
                              (:async-generator :async-generator-function-prototype)))))
                (unless (eq proto (shape-proto (obj-shape f)))
                  (set-object-shape-proto f proto))))
            (setf (fn-realm f) realm)
            f))))))
