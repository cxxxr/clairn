;;;; The compiler, part 4: statements.

(defpackage :clairn/js/compile-stmt
  (:use :cl :clairn/util)
  (:import-from :clairn/js/compile-hot)
  (:import-from :clairn/js/parser #:offset-log-entries)
  (:import-from :clairn/js/types #:*realm* #:*vm* #:+attr-enumerable+ #:intrinsic #:js-array-length
                #:js-array-p #:js-symbol-p #:js-typed-array-p #:key #:obj-elements #:obj-shape
                #:pkey-name #:realm #:realm-string-prototype #:ta-kind #:vm-max-depth
                #:realm-global #:realm-object-prototype #:shape-vtable #:source #:vm #:vm-budget
                #:vm-depth #:vm-exception #:vm-positions #:vm-proto-epoch)
  (:import-from :clairn/js/shapes #:get-slot-value #:obj-proto)
  (:import-from :clairn/js/objects #:%js-throw #:%thrown #:js-get-prototype-of #:js-own-keys
                #:js-set #:js-throw #:key-to-value #:mark-position-if #:own-enumerable-string-keys
                #:own-property)
  (:import-from :clairn/js/convert #:js-strict-equal #:to-object #:truthy)
  (:import-from :clairn/js/function #:run-interrupt-hook)
  (:import-from :clairn/js/iteration #:array-iteration-pristine-p #:get-iterator #:iterator-close
                #:iterator-close-quietly #:iterator-step)
  (:import-from :clairn/js/scope #:*scope* #:analysis-error #:annotate-id #:function-like-p
                #:id-var #:name-key #:scope #:scope-annexb-skipped #:scope-body-scope
                #:scope-children #:scope-find #:scope-function #:scope-has-env #:scope-kind
                #:scope-node #:scope-offsets #:scope-parent #:scope-size #:var #:var-depth
                #:var-index #:var-kind)
  (:import-from :clairn/js/compile-core #:%return #:*cscope* #:*ctx* #:*labels* #:*pending-labels*
                #:anonymous-function-definition-p #:compile-block #:compile-class
                #:compile-function-expression #:compile-global-set #:compile-id-set
                #:compile-named-expr #:compile-statements #:compile-stmt #:compile-var-get
                #:compile-var-set #:ctx-completion #:ctx-realm #:ctx-ret #:ctx-source #:label
                #:label-continue-marker #:make-label #:node-position #:scope-entry-actions
                #:sequence-closure #:statement-position #:with-compile-scope)
  (:import-from :clairn/js/compile-expr #:compile-expr #:compile-simple-assign #:index-load
                #:local-slot #:typed-array-set)
  (:import-from :clairn/js/compile-pattern #:*pattern-initializer* #:compile-binding-pattern
                #:iterable-site)
  (:export #:%break #:%continue #:compile-for-head #:compile-stmt #:continue-markers
           #:for-in-key-present-p #:for-in-keys #:node-position #:noop-statement
           #:with-iteration-env))
(in-package :clairn/js/compile-stmt)

(defmacro completion-reset ()
  "In a script or eval: a closure prefix that sets the completion value to
undefined (compound statements start that way)."
  `(ctx-completion *ctx*))

(defun node-position (node)
  "The position (SOURCE . offset) that the parser recorded for NODE (see
*PS-OFFSETS*), or NIL."
  (statement-position node))

(defun statement-position (node)
  "The position (SOURCE . offset) where the statement NODE starts, or NIL
when the parser did not record it."
  (let* ((source (ctx-source *ctx*))
         (offset (and source (node-offset node))))
    (and offset (cons source offset))))

(defun scope-offset-table (scope)
  "The table node -> offset of the nodes of the function-like SCOPE but
those of the functions in it (from the log of the parser: see
OFFSET-LOG), or NIL when its node has no entries."
  (or (scope-offsets scope)
      (let* ((node (scope-node scope))
             (plist (case (car node)
                      (:function (nthcdr 4 node))
                      (:program (cddr node)))))
        (let ((log (getf plist :log)))
          (when log
            (setf (scope-offsets scope)
                  (make-offset-table log (getf plist :log-start) (getf plist :log-end)
                                     (inner-function-ranges scope log))))))))

(defun inner-function-ranges (scope log)
  "The ranges (start . end) of the entries of LOG of the functions directly
in SCOPE (in the scopes in it that are not function-like), in order."
  (let ((ranges '()) (stack (copy-list (scope-children scope))))
    (loop while stack
          do (let ((s (pop stack)))
               (if (function-like-p s)
                   (let* ((node (scope-node s))
                          (plist (and (eq (car node) :function) (nthcdr 4 node))))
                     (when (eq (getf plist :log) log)
                       (push (cons (getf plist :log-start) (getf plist :log-end)) ranges)))
                   (dolist (c (scope-children s)) (push c stack)))))
    (sort ranges #'< :key #'car)))

(defun make-offset-table (log start end skip)
  "The table node -> offset of the entries START to END of LOG but those in
the ranges SKIP."
  (let* ((count (let ((n (- end start)))
                  (declare (fixnum n))
                  (dolist (range skip n)
                    (decf n (- (min end (the fixnum (cdr range)))
                               (max start (the fixnum (car range))))))))
         ;; (sized for them all: no growing on the way)
         (table (make-hash-table :test 'eq :size (max 8 count)))
         (entries (offset-log-entries log))
         (i start))
    (declare (fixnum i end) (simple-vector entries))
    (loop while (< i end)
          do (if (and skip (>= i (the fixnum (car (first skip)))))
                 (setf i (max i (the fixnum (cdr (pop skip)))))
                 (let ((node (svref entries (* 3 i)))
                       (offset (svref entries (1+ (* 3 i)))))
                   (declare (fixnum offset))
                   (if (minusp offset)
                       (unless (nth-value 1 (gethash node table))
                         (setf (gethash node table) (- -1 offset)))
                       (setf (gethash node table) offset))
                   (incf i))))
    table))

(defun node-offset (node)
  "The offset that the parser recorded for NODE (see *PS-OFFSETS*), or NIL:
in the tables of the function-like scopes around the code being compiled."
  (do ((s *cscope* (scope-parent s)))
      ((null s) nil)
    (when (function-like-p s)
      (let ((table (scope-offset-table s)))
        (when table
          (multiple-value-bind (offset found) (gethash node table)
            (when found (return offset))))))))

(defun compile-stmt (node)
  "The statement closure of NODE, or NIL when the statement does nothing.
A statement that can throw first records its position for the call that
runs it (VM-POSITIONS): that is the place of an exception it throws."
  (let ((f (compile-stmt-1 node)))
    (if (and f (member (car node) '(:var :expr :if :return :throw :switch :with
                                    :class-declaration :for :for-in :for-of :while
                                    :do-while :export-default)))
        (let ((position (statement-position node)))
          (if position
              (locally (declare (function f))
                (lambda (env)
                  (let ((vm *vm*))
                    (setf (svref (vm-positions vm) (vm-depth vm)) position))
                  (funcall f env)))
              f))
        f)))

(defun compile-stmt-1 (node)
  (let ((mine *pending-labels*)
        (*pending-labels* nil))
    (ecase (car node)
      (:var (compile-var-statement node))
      (:function-declaration (compile-function-declaration node))
      (:class-declaration
       (let* ((class (second node))
              (name (second class)))
         (if name
             (let ((make (compile-class class name))
                   (set (compile-var-set-by-name name t)))
               (declare (function make set))
               (lambda (env) (funcall set env (funcall make env)) nil))
             (let ((make (compile-class class "default")))
               (declare (function make))
               (lambda (env) (funcall make env) nil)))))
      (:expr
       (let* ((e (second node))
              (cell (ctx-completion *ctx*))
              (slot (and (null cell) (eq (car e) :assign) (equal (second e) "=")
                         (not (anonymous-function-definition-p (fourth e)))
                         (let ((target (third e)))
                           (and (eq (car target) :id)
                                (let ((var (id-var target)))
                                  (and var (member (var-kind var) '(:var :param :let :temp))))
                                (local-slot target))))))
         (if slot
             ;; local = value;
             (let ((value (compile-expr (fourth e))))
               (declare (function value) (fixnum slot))
               (lambda (env) (setf (svref env slot) (funcall value env)) nil))
             (let ((f (compile-expr e)))
               (declare (function f))
               (if cell
                   (lambda (env) (setf (car cell) (funcall f env)) nil)
                   (lambda (env) (funcall f env) nil))))))
      (:block (compile-block (second node) (third node)))
      (:%stmts (compile-statements (second node)))
      ((:empty :debugger :%declare) nil)
      (:if
       (let ((test (compile-expr (second node)))
             (then (or (compile-stmt (third node)) (lambda (env) (declare (ignore env)) nil)))
             (else (and (fourth node) (compile-stmt (fourth node))))
             (cell (ctx-completion *ctx*)))
         (declare (function test then))
         (cond (cell
                (lambda (env)
                  (let ((v (truthy (funcall test env))))
                    (setf (car cell) :undefined)
                    (if v
                        (funcall then env)
                        (and else (funcall (the function else) env))))))
               (else
                (lambda (env)
                  (if (truthy (funcall test env))
                      (funcall then env)
                      (funcall (the function else) env))))
               (t
                (lambda (env)
                  (if (truthy (funcall test env))
                      (funcall then env)
                      nil))))))
      (:for (compile-for node mine))
      (:for-in (compile-for-in node mine))
      (:for-of (compile-for-of node mine))
      (:while (compile-while node mine))
      (:do-while (compile-do-while node mine))
      (:%loop (compile-general-loop node mine))
      (:return
        (let ((ret (ctx-ret *ctx*)))
          (if (second node)
              (let ((f (compile-expr (second node))))
                (declare (function f))
                (lambda (env) (setf (car ret) (funcall f env)) '%return))
              (lambda (env) (declare (ignore env)) (setf (car ret) :undefined) '%return))))
      (:break
       (let ((label (second node)))
         (if label
             (let ((l (cdr (assoc label *labels* :test #'string=))))
               (unless l (analysis-error "Undefined label '~A'" label))
               (lambda (env) (declare (ignore env)) l))
             (lambda (env) (declare (ignore env)) '%break))))
      (:continue
       (let ((label (second node)))
         (if label
             (let* ((l (cdr (assoc label *labels* :test #'string=)))
                    (marker (progn
                              (unless l (analysis-error "Undefined label '~A'" label))
                              (or (label-continue-marker l)
                                  (setf (label-continue-marker l) (cons :continue l))))))
               (lambda (env) (declare (ignore env)) marker))
             (lambda (env) (declare (ignore env)) '%continue))))
      (:throw
       ;; (reported where the statement starts, not at a call in its expression)
       (let ((f (compile-expr (second node)))
             (position (statement-position node)))
         (declare (function f))
         (lambda (env)
           (let ((value (funcall f env)))
             (mark-position-if position)
             (js-throw value)))))
      (:try (compile-try node))
      (:switch (compile-switch node))
      (:labeled
       (let* ((label (make-label (second node)))
              (*labels* (acons (second node) label *labels*))
              (*pending-labels* (cons label mine))
              (body (or (compile-stmt (third node)) (lambda (env) (declare (ignore env)) nil))))
         (declare (function body))
         (lambda (env)
           (let ((c (funcall body env)))
             (if (eq c label) nil c)))))
      (:with
       (destructuring-bind (object body scope) (cdr node)
         (let ((o (compile-expr object))
               (b (with-compile-scope (scope)
                    (or (compile-stmt body) (lambda (env) (declare (ignore env)) nil))))
               (cell (ctx-completion *ctx*))
               (size (scope-size scope)))
           (declare (function o b))
           (lambda (env)
             (let ((obj (to-object (funcall o env)))
                   (new (make-array size :initial-element :undefined)))
               (when cell (setf (car cell) :undefined))
               ;; the variables of the blocks inside live here too
               (setf (svref new 0) env (svref new 1) obj)
               (funcall b new))))))
      ((:import :export-named :export-all) nil)
      (:export-declaration (compile-stmt (second node)))
      (:export-default (compile-export-default node))
      (:%init
       (let ((set (compile-binding-pattern (second node) :init))
             (value (compile-expr (third node))))
         (declare (function set value))
         (lambda (env) (funcall set env (funcall value env)) nil)))
      ((:%yield :%await)
       (error "compile-stmt: ~S outside a resumable context" (car node))))))

(defun compile-var-set-by-name (name init)
  "A setter for the binding NAME visible from the current scope."
  (let ((key (name-key name)) (s *cscope*))
    (loop
      (when (null s) (return (compile-global-set key)))
      (let ((v (scope-find s key)))
        (when v
          (return (compile-var-set v (var-depth v *cscope*) nil init))))
      (setf s (scope-parent s)))))

(defun compile-export-default (node)
  (let ((x (second node)))
    (case (car x)
      (:function-declaration
       (if (or (second (second x)) (getf (cddddr (second x)) :default-name))
           nil                          ; hoisted like any function declaration
           (let ((make (compile-function-expression (second x) "default"))
                 (set (compile-var-set-by-name "*default*" t)))
             (declare (function make set))
             (lambda (env) (funcall set env (funcall make env)) nil))))
      (:class-declaration
       (if (second (second x))
           (compile-stmt x)
           (let ((make (compile-class (second x) "default"))
                 (set (compile-var-set-by-name "*default*" t)))
             (declare (function make set))
             (lambda (env) (funcall set env (funcall make env)) nil))))
      (t
       (let ((value (compile-named-expr x "default"))
             (set (compile-var-set-by-name "*default*" t)))
         (declare (function value set))
         (lambda (env) (funcall set env (funcall value env)) nil))))))

(defun compile-var-statement (node)
  (destructuring-bind (kind declarations) (cdr node)
    (let ((fns '()))
      (dolist (d declarations)
        (destructuring-bind (target init) d
          (cond
            ((eq kind :var)
             (when init
               (if (eq (car target) :id)
                   (let ((f (compile-simple-assign target init)))
                     (declare (function f))
                     (push (lambda (env) (funcall f env) nil) fns))
                   (let ((bind (let ((*pattern-initializer* init))
                                 (compile-binding-pattern target :assign)))
                         (value (compile-expr init)))
                     (declare (function bind value))
                     (push (lambda (env) (funcall bind env (funcall value env)) nil) fns)))))
            ((eq (car target) :id)
             (let ((var (id-var target))
                   (value (if init
                              (compile-named-expr init (if (stringp (second target))
                                                           (second target) ""))
                              (lambda (env) (declare (ignore env)) :undefined))))
               (declare (function value))
               (if (and var (member (var-kind var) '(:let :const))
                        (= (var-depth var *cscope*) 0))
                   (let ((i (var-index var)))
                     (declare (fixnum i))
                     (push (lambda (env) (setf (svref env i) (funcall value env)) nil) fns))
                   (let ((set (compile-id-set target t)))
                     (declare (function set))
                     (push (lambda (env) (funcall set env (funcall value env)) nil) fns)))))
            (t
             (let ((bind (let ((*pattern-initializer* init))
                           (compile-binding-pattern target :init)))
                   (value (compile-expr init)))
               (declare (function bind value))
               (push (lambda (env) (funcall bind env (funcall value env)) nil) fns))))))
      (if fns
          (sequence-closure (nreverse fns))
          nil))))

(defun compile-function-declaration (node)
  (let* ((fn (second node))
         (plist (cddddr fn)))
    (when (getf plist :annexb)
      ;; Annex B: a function declared in a block is also assigned to the
      ;; var of the same name of the function when the declaration is reached
      (let* ((key (name-key (second fn)))
             (block-var (loop for s = *cscope* then (scope-parent s)
                              while s
                              do (let ((v (scope-find s key)))
                                   (when (and v (eq (var-kind v) :block-function))
                                     (return v)))
                                 (when (function-like-p s) (return nil)))))
        (when block-var
          (let* ((get (compile-var-get block-var (var-depth block-var *cscope*) nil))
                 (fscope (scope-function *cscope*))
                 (target (or (and (scope-body-scope fscope)
                                  (scope-find (scope-body-scope fscope) key))
                             (scope-find fscope key)))
                 (set (cond ((and target (not (eq target block-var)))
                             (compile-var-set target (var-depth target *cscope*) nil nil))
                            (target nil)
                            (t (annexb-outer-setter key fscope)))))
            (declare (function get))
            (when set
              (lambda (env)
                (funcall (the function set) env (funcall get env))
                nil))))))))

(defun annexb-outer-setter (key fscope)
  "The setter of the var KEY that an Annex B function declaration in a
script or a sloppy eval assigns."
  (ecase (scope-kind fscope)
    (:script (let ((realm (ctx-realm *ctx*)))
               (when (member key (scope-annexb-skipped fscope))
                 (return-from annexb-outer-setter nil))
               (lambda (env value) (declare (ignore env))
                 (let ((global (realm-global realm)))
                   (js-set global key value global))
                 value)))
    (:eval
     (when (member key (scope-annexb-skipped fscope))
       (return-from annexb-outer-setter nil))
     (let ((node (list :id (pkey-name key))))
       (let ((*scope* fscope)) (annotate-id node))
       (let ((*cscope* *cscope*))
         (compile-id-set node))))
    ((:function :module) nil)))

;;; ---- loops

(defmacro loop-body-completion (c continue-markers &key on-break on-abrupt)
  "Handle the completion C of the body of a loop: nothing for normal and
continue; ON-BREAK for break; ON-ABRUPT (with C) otherwise."
  `(when ,c
     (cond ((eq ,c '%continue))
           ((eq ,c '%break) ,on-break)
           ((and ,continue-markers (member ,c ,continue-markers)))
           (t ,on-abrupt))))

(defun continue-markers (labels)
  "The continue markers of LABELS, made now so that the body can use them."
  (mapcar (lambda (l)
            (or (label-continue-marker l)
                (setf (label-continue-marker l) (cons :continue l))))
          labels))

(defun noop-statement () (lambda (env) (declare (ignore env)) nil))

(defun compile-while (node labels)
  (let ((markers (continue-markers labels))
        (test (compile-expr (second node)))
        (body (or (compile-stmt (third node)) (noop-statement)))
        (vm *vm*)
        (cell (ctx-completion *ctx*)))
    (declare (function test body))
    (lambda (env)
      (when cell (setf (car cell) :undefined))
      (loop
        (unless (truthy (funcall test env)) (return nil))
        (let ((c (funcall body env)))
          (loop-body-completion c markers :on-break (return nil) :on-abrupt (return c)))
        (when (< (the fixnum (setf (vm-budget vm) (1- (the fixnum (vm-budget vm))))) 0) (run-interrupt-hook))))))

(defun compile-do-while (node labels)
  (let ((markers (continue-markers labels))
        (body (or (compile-stmt (second node)) (noop-statement)))
        (test (compile-expr (third node)))
        (vm *vm*)
        (cell (ctx-completion *ctx*)))
    (declare (function test body))
    (lambda (env)
      (when cell (setf (car cell) :undefined))
      (loop
        (let ((c (funcall body env)))
          (loop-body-completion c markers :on-break (return nil) :on-abrupt (return c)))
        (unless (truthy (funcall test env)) (return nil))
        (when (< (the fixnum (setf (vm-budget vm) (1- (the fixnum (vm-budget vm))))) 0) (run-interrupt-hook))))))

(defun copy-code-units (env vm i src dst end)
  "Copy while no user code can run. After each interrupt recheck all
guards, leaving the induction variable ready to resume the normal loop."
  (declare (simple-vector env) (fixnum i src dst) (optimize speed))
  (loop
    (let ((s (svref env src)) (a (svref env dst)) (start (svref env i)))
      (unless (and (simple-string-p s) (js-typed-array-p a)
                   (member (ta-kind a) '(:uint8 :int8 :uint16 :int16))
                   (typep start 'fixnum) (<= 0 start)
                   (< (vm-depth vm) (vm-max-depth vm))
                   (eq (get-slot-value (realm-string-prototype *realm*) (key "charCodeAt"))
                       (intrinsic :string-char-code-at)))
        (return))
      (let ((n (if end (svref env end) (length s))))
        (unless (and (typep n 'fixnum) (< start n) (<= n (length s))) (return))
        (loop for k of-type fixnum from start below n
              do (typed-array-set a k (char-code (schar s k)))
                 (when (minusp (decf (vm-budget vm)))
                   (setf (svref env i) (1+ k))
                   (run-interrupt-hook)
                   (return))
              finally (setf (svref env i) n)
                      (return-from copy-code-units nil))))))

(defun compile-code-unit-copy (test update body)
  "Recognize i < n (or i < s.length), i++, a[i] = s.charCodeAt(i).
Only unchecked locals qualify. Leave the ordinary loop in place for
non-string sources, modified methods, and limits past the string."
  (when (and (eq (car test) :binary) (equal (second test) "<")
             (eq (car update) :update) (equal (second update) "++")
             (eq (car body) :expr) (eq (car (second body)) :assign)
             (equal (second (second body)) "="))
    (let ((i (local-slot (third test)))
          (limit (fourth test))
          (target (third (second body)))
          (call (fourth (second body))))
      (when (and i (eql i (local-slot (fourth update)))
                 (eq (car (third test)) :id)
                 (member (var-kind (id-var (third test))) '(:var :param :let))
                 (eq (car target) :index) (eql i (local-slot (third target)))
                 (eq (car call) :call) (eq (car (second call)) :member)
                 (eq (name-key (third (second call))) (key "charCodeAt"))
                 (= (length (third call)) 1) (eql i (local-slot (first (third call)))))
        (let ((src (local-slot (second (second call))))
              (dst (local-slot (second target)))
              (end (local-slot limit)))
          (when (and src dst (not (eql i end))
                     (or end (and (eq (car limit) :member)
                                  (eq (name-key (third limit)) (key "length"))
                                  (eql src (local-slot (second limit))))))
            (lambda (env vm) (copy-code-units env vm i src dst end))))))))

(defun compile-for (node labels)
  (destructuring-bind (init test update body scope) (cdr node)
    (with-compile-scope (scope)
      (let ((markers (continue-markers labels))
            (init-fn (and init (if (eq (car init) :var)
                                   (compile-stmt init)
                                   (let ((f (compile-expr init)))
                                     (declare (function f))
                                     (lambda (env) (funcall f env) nil)))))
            (test-fn (and test (compile-expr test)))
            (update-fn (and update (compile-expr update)))
            (body-fn (or (compile-stmt body) (noop-statement)))
            (per-iteration (and scope (scope-has-env scope)))
            (copy (unless (or (ctx-completion *ctx*) (and scope (scope-has-env scope)))
                    (compile-code-unit-copy test update body)))
            (size (if scope (scope-size scope) 0))
            (actions (and scope (scope-entry-actions scope)))
            (vm *vm*)
            (cell (ctx-completion *ctx*)))
        (declare (function body-fn))
        (lambda (env)
          (when cell (setf (car cell) :undefined))
          (let ((e (if per-iteration
                       (let ((new (make-array size :initial-element :undefined)))
                         (setf (svref new 0) env)
                         new)
                       env)))
            (when actions (funcall (the function actions) e))
            (when init-fn (funcall (the function init-fn) e))
            (when copy (funcall (the function copy) e vm))
            (loop
              (when test-fn
                (unless (truthy (funcall (the function test-fn) e)) (return nil)))
              (let ((c (funcall body-fn e)))
                (loop-body-completion c markers :on-break (return nil) :on-abrupt (return c)))
              (when per-iteration (setf e (copy-seq e)))
              (when update-fn (funcall (the function update-fn) e))
              (when (< (the fixnum (setf (vm-budget vm) (1- (the fixnum (vm-budget vm))))) 0) (run-interrupt-hook)))))))))

(defun compile-general-loop (node labels)
  "(:%loop INIT TEST-STMTS test UPDATE-STMTS body), without yields inside."
  (destructuring-bind (init test-stmts test update-stmts body) (cdr node)
    (let ((markers (continue-markers labels))
          (init-fn (compile-statements init))
          (test-pre (compile-statements test-stmts))
          (test-fn (and test (compile-expr test)))
          (update-fn (compile-statements update-stmts))
          (body-fn (or (compile-stmt body) (noop-statement))))
      (declare (function init-fn test-pre update-fn body-fn))
      (lambda (env)
        (let ((c (funcall init-fn env)))
          (if c
              c
              (loop
                (let ((c (funcall test-pre env)))
                  (when c (return c)))
                (when test-fn
                  (unless (truthy (funcall (the function test-fn) env)) (return nil)))
                (let ((c (funcall body-fn env)))
                  (loop-body-completion c markers :on-break (return nil) :on-abrupt (return c)))
                (let ((c (funcall update-fn env)))
                  (when c (return (if (eq c '%break) nil c)))))))))))

(defun for-in-keys (value)
  "The keys a for-in loop over VALUE visits: a list of (key . string)."
  (if (or (eq value :undefined) (eq value :null))
      '()
      (let ((object (to-object value))
            (seen nil)
            (result '()))
        ;; the common case: only the object itself has enumerable properties
        (when (and (null (shape-vtable (obj-shape object)))
                   (let ((p (obj-proto object))
                         (realm *realm*))
                     (and (eq p (realm-object-prototype realm))
                          (null (obj-elements p))
                          (or (eql (intrinsic :object-prototype-plain-epoch realm)
                                   (vm-proto-epoch *vm*))
                              (and (null (own-enumerable-string-keys p))
                                   (setf (intrinsic :object-prototype-plain-epoch realm)
                                         (vm-proto-epoch *vm*)))))))
          (return-from for-in-keys (own-enumerable-string-keys object)))
        (setf seen (make-hash-table :test 'eql))
        (loop
          (dolist (k (js-own-keys object))
            (unless (js-symbol-p k)
              (unless (gethash k seen)
                (setf (gethash k seen) t)
                (multiple-value-bind (v attrs) (own-property object k)
                  (declare (ignore v))
                  (when (and attrs (logtest attrs +attr-enumerable+))
                    (push k result))))))
          (let ((p (js-get-prototype-of object)))
            (when (eq p :null) (return))
            (setf object p)))
        (nreverse result))))

(defun for-in-key-present-p (object key)
  "True when OBJECT or one of its prototypes still has the property KEY
 (a for-in loop skips the properties deleted during the iteration)."
  (let ((o object))
    (loop
      (when (nth-value 1 (own-property o key)) (return t))
      (setf o (js-get-prototype-of o))
      (when (eq o :null) (return nil)))))

(defun compile-for-head (left scope)
  "For for-in and for-of.  A (lambda (env value)) that assigns VALUE to the
left-hand side LEFT, compiled in SCOPE."
  (declare (ignorable scope))
  (cond ((eq (car left) :var)
         (let ((kind (second left))
               (target (first (first (third left)))))
           (compile-binding-pattern target (if (eq kind :var) :assign :init))))
        (t (compile-binding-pattern left :assign))))

(defmacro with-iteration-env ((e env scope size actions) &body body)
  "Bind E to the environment of one iteration of a for-in/for-of loop."
  `(let ((,e (if (and ,scope (scope-has-env ,scope))
                 (let ((new (make-array ,size :initial-element :undefined)))
                   (setf (svref new 0) ,env)
                   new)
                 ,env)))
     (when ,actions (funcall (the function ,actions) ,e))
     ,@body))

(defun compile-for-in (node labels)
  (destructuring-bind (left right body scope) (cdr node)
    (let ((markers (continue-markers labels))
          (annexb-init (and (eq (car left) :var) (second (first (third left)))
                            (compile-stmt (list :var :var (third left)))))
          (right-fn (with-compile-scope (scope) (compile-expr right)))
          (bind (with-compile-scope (scope) (compile-for-head left scope)))
          (body-fn (with-compile-scope (scope) (or (compile-stmt body) (noop-statement))))
          (size (if scope (scope-size scope) 0))
          (actions (and scope (with-compile-scope (scope) (scope-entry-actions scope))))
          (cell (ctx-completion *ctx*)))
      (declare (function right-fn bind body-fn))
      (lambda (env)
        (when annexb-init (funcall (the function annexb-init) env))
        (when cell (setf (car cell) :undefined))
        (let* ((value (with-iteration-env (e env scope size actions) (funcall right-fn e)))
               (keys (for-in-keys value))
               (object (if keys (to-object value) nil)))
          (dolist (k keys nil)
            (when (for-in-key-present-p object k)
              (with-iteration-env (e env scope size actions)
                (funcall bind e (key-to-value k))
                (let ((c (funcall body-fn e)))
                  (loop-body-completion c markers :on-break (return nil)
                                                  :on-abrupt (return c)))))))))))

(defun compile-for-of (node labels)
  (destructuring-bind (left right body await scope) (cdr node)
    (when await (error "for await outside a resumable context"))
    (let ((markers (continue-markers labels))
          (right-fn (with-compile-scope (scope) (compile-expr right)))
          (site (iterable-site right))
          (bind (with-compile-scope (scope) (compile-for-head left scope)))
          (body-fn (with-compile-scope (scope) (or (compile-stmt body) (noop-statement))))
          (size (if scope (scope-size scope) 0))
          (actions (and scope (with-compile-scope (scope) (scope-entry-actions scope))))
          (vm *vm*)
          (cell (ctx-completion *ctx*)))
      (declare (function right-fn bind body-fn))
      (lambda (env)
        (when cell (setf (car cell) :undefined))
        (let ((iterable (with-iteration-env (e env scope size actions) (funcall right-fn e))))
          (if (and (js-array-p iterable) (array-iteration-pristine-p iterable))
              (let ((i 0))
                (declare (fixnum i))
                (loop
                  (when (>= i (js-array-length iterable)) (return nil))
                  (let ((value (index-load iterable i)))
                    (incf i)
                    (with-iteration-env (e env scope size actions)
                      (funcall bind e value)
                      (let ((c (funcall body-fn e)))
                        (loop-body-completion c markers :on-break (return nil)
                                                        :on-abrupt (return c)))))
                  (when (< (the fixnum (setf (vm-budget vm) (1- (the fixnum (vm-budget vm))))) 0) (run-interrupt-hook))))
              (multiple-value-bind (iterator next) (get-iterator iterable nil site)
                (loop
                  (multiple-value-bind (value done) (iterator-step iterator next)
                    (when done (return nil))
                    (let ((depth (vm-depth vm))
                          (c (catch '%js-throw
                               (with-iteration-env (e env scope size actions)
                                 (funcall bind e value)
                                 (funcall body-fn e)))))
                      (cond ((eq c '%thrown)
                             (let ((exception (vm-exception vm)))
                               (setf (vm-depth vm) depth)
                               (iterator-close-quietly iterator)
                               (js-throw exception)))
                            (t
                             (loop-body-completion
                              c markers
                              :on-break (progn (iterator-close iterator) (return nil))
                              :on-abrupt (progn (iterator-close iterator) (return c)))))))
                  (when (< (the fixnum (setf (vm-budget vm) (1- (the fixnum (vm-budget vm))))) 0)
                    (run-interrupt-hook))))))))))

;;; ---- try

(defun compile-catch-clause (handler catch-scope)
  "A (lambda (env exception)) running the catch clause HANDLER."
  (with-compile-scope (catch-scope)
    (let* ((param (car handler))
           (bind (and param (compile-binding-pattern param :init)))
           (body (compile-statements (cdr handler)))
           (size (scope-size catch-scope))
           (has-env (scope-has-env catch-scope))
           (actions (scope-entry-actions catch-scope)))
      (declare (function body))
      (lambda (env exception)
        (let ((e (if has-env
                     (let ((new (make-array size :initial-element :undefined)))
                       (setf (svref new 0) env)
                       new)
                     env)))
          (when actions (funcall (the function actions) e))
          (when bind (funcall (the function bind) e exception))
          (funcall body e))))))

(defun compile-try (node)
  (destructuring-bind (block handler finalizer block-scope catch-scope finally-scope) (cdr node)
    (let* ((block-fn (compile-block block block-scope))
           (catch-fn (and handler (compile-catch-clause handler catch-scope)))
           (finally-fn (and finalizer (compile-block (cdr finalizer) finally-scope)))
           (ret (ctx-ret *ctx*))
           (cell (ctx-completion *ctx*))
           (vm *vm*)
           (protected
             (if catch-fn
                 (lambda (env)
                   (let ((depth (vm-depth vm))
                         (c (catch '%js-throw (funcall (the function block-fn) env))))
                     (if (eq c '%thrown)
                         (let ((exception (vm-exception vm)))
                           (setf (vm-depth vm) depth)
                           (funcall (the function catch-fn) env exception))
                         c)))
                 block-fn)))
      (declare (function protected))
      (if finally-fn
          (lambda (env)
            (when cell (setf (car cell) :undefined))
            (let ((depth (vm-depth vm))
                  (c (catch '%js-throw (funcall protected env))))
              (if (eq c '%thrown)
                  (let ((exception (vm-exception vm)))
                    (setf (vm-depth vm) depth)
                    (let ((fc (funcall (the function finally-fn) env)))
                      (or fc (js-throw exception))))
                  (let ((saved (car ret))
                        (saved-completion (and cell (car cell)))
                        (fc (funcall (the function finally-fn) env)))
                    (cond (fc fc)
                          (t (setf (car ret) saved)
                             (when cell (setf (car cell) saved-completion))
                             c))))))
          (if cell
              (lambda (env)
                (setf (car cell) :undefined)
                (funcall protected env))
              protected)))))

;;; ---- switch

(defun compile-switch (node)
  (destructuring-bind (discriminant cases scope) (cdr node)
    (let* ((disc (compile-expr discriminant))
           (n (length cases))
           (tests (make-array n))
           (bodies (make-array n))
           (default nil)
           (cell (ctx-completion *ctx*)))
      (declare (function disc))
      (with-compile-scope (scope)
        (let ((i 0))
          (dolist (c cases)
            (setf (svref tests i) (and (car c) (compile-expr (car c))))
            (unless (car c) (setf default i))
            (setf (svref bodies i) (compile-statements (cdr c)))
            (incf i))))
      (let ((run
              (lambda (env value)
                (let ((start nil))
                  (dotimes (i n)
                    (let ((test (svref tests i)))
                      (when (and test (js-strict-equal value (funcall (the function test) env)))
                        (setf start i)
                        (return))))
                  (unless start (setf start default))
                  (when start
                    (loop for i from start below n
                          do (let ((c (funcall (the function (svref bodies i)) env)))
                               (when c
                                 (return (if (eq c '%break) nil c))))))))))
        (if scope
            (let ((actions (with-compile-scope (scope) (scope-entry-actions scope)))
                  (size (scope-size scope))
                  (has-env (scope-has-env scope)))
              (lambda (env)
                (let ((value (funcall disc env)))
                  (when cell (setf (car cell) :undefined))
                  (let ((e (if has-env
                               (let ((new (make-array size :initial-element :undefined)))
                                 (setf (svref new 0) env)
                                 new)
                               env)))
                    (when actions (funcall (the function actions) e))
                    (funcall run e value)))))
            (lambda (env)
              (let ((value (funcall disc env)))
                (when cell (setf (car cell) :undefined))
                (funcall run env value))))))))
