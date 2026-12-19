;;;; Lower small functions with frame-local variables to a single native body.
;;;; No generated form refers to a JS name. Unsupported trees keep the ordinary
;;;; closure compiler, including any function needing an observable environment.

(defpackage :clairn/js/compile-hot
  (:use :cl :clairn/util)
  (:import-from :clairn/js/compile-core #:compile-id-get #:hot-body-form #:statement-position #:node-position)
  (:import-from :clairn/js/compile-expr #:cached-string-get #:+index-key-cache-size+
                #:strict-equal-inline #:index-load #:local-slot #:ic-load #:make-ic-at
                #:throw-not-callable-node)
  (:import-from :clairn/js/types #:%absent #:%make-array #:*realm* #:+no-slots+ #:realm-array-shape
                #:fn-call #:js-function-p #:smi-p #:js-object-p #:vm-budget)
  (:import-from :clairn/js/float #:f64+ #:f64- #:f64*)
  (:import-from :clairn/js/function #:run-interrupt-hook)
  (:import-from :clairn/js/objects #:mark-position #:mark-position-if)
  (:import-from :clairn/js/scope #:id-dynamics #:name-key #:scope-has-env #:id-var #:var-kind)
  (:import-from :clairn/js/convert #:truthy #:js-loose-equal #:js-typeof #:js-type-tag #:typeof-tag #:to-numeric)
  (:import-from :clairn/js/operators #:js-add #:js-sub #:js-mul #:js-rem #:js-less
                #:js-less-equal #:js-greater #:js-greater-equal #:js-bitand #:js-bitor
                #:js-bitxor #:js-increment))
(in-package :clairn/js/compile-hot)

(defun binary-form (op left right)
  (cond ((equal op "===") `(strict-equal-inline ,left ,right))
        ((equal op "!==") `(not (strict-equal-inline ,left ,right)))
        ((equal op "%")
         `(let ((a ,left) (b ,right))
            (if (and (smi-p a) (smi-p b) (>= a 0) (> b 0))
                (rem a b)
                (js-rem a b))))
        (t (let ((fn (second (assoc op '(("+" js-add) ("-" js-sub) ("*" js-mul)
                                         ("<" js-less) (">" js-greater) ("==" js-loose-equal)
                                         ("<=" js-less-equal) (">=" js-greater-equal)
                                         ("&" js-bitand) ("|" js-bitor) ("^" js-bitxor))
                                    :test #'equal))))
             (and fn `(,fn ,left ,right))))))

(defun lower-body (body size nparams numeric &optional fast import-mode)
  "Return a maker for a native function or NIL. Bound both recursion and
compiler work, even for inputs with very long expression chains."
  (let* ((budget (if import-mode 32 48))
         (args '(a0 a1 a2 a3))
         (locals (loop for i from (1+ nparams) below size collect (gensym "LOCAL")))
         (slots (list* nil (append (subseq args 0 nparams) locals)))
         (caches nil)
         (initialized (subseq args 0 nparams))
         (in-loop nil)
         (can-retry nil)
         (retry nil))
    (labels
        ((skip ()
           (if can-retry
               (throw 'unsupported-default nil)
               (return-from lower-body nil)))
         (count-node () (when (minusp (decf budget)) (skip)))
         (slot (node)
           (let ((index (and (eq (car node) :id) (local-slot node))))
             (or (and index (member (var-kind (id-var node)) '(:var :param))
                      (nth index slots))
                 (skip))))
         (call-form (node)
           ;; Resolve the callee before evaluating the arguments. Keep the
           ;; receiver even if an argument reassigns the original variable.
           (destructuring-bind (callee args) (cdr node)
             (when (> (length args) 4) (skip))
             (let* ((position (node-position node))
                    (receiver (gensym "THIS"))
                    (values (loop repeat (length args) collect (gensym "ARG")))
                    (target
                      (case (car callee)
                        (:member
                         (let ((cache (gensym "IC")))
                           (push `(,cache (make-ic-at ',(name-key (third callee))
                                                      ',(node-position callee))) caches)
                           `((,receiver ,(expr (second callee)))
                             (fn (ic-load ,cache ,receiver vm)))))
                        (:id
                         (when (id-dynamics callee) (skip))
                         ;; Only an unresolved global can use a getter with
                         ;; no environment. Captured bindings stay on the
                         ;; ordinary compiler path.
                         `((,receiver :undefined)
                           (fn ,(if (id-var callee) (slot callee)
                                    `(funcall ',(compile-id-get callee) nil)))))
                        (t (skip)))))
               `(let* (,@target
                       ,@(loop for name in values for arg in args collect `(,name ,(expr arg))))
                  ,@(when position `((mark-position vm ',position)))
                  (let ((entry (and (js-function-p fn) (fn-call fn))))
                    (if entry
                        (funcall (the function entry) fn ,receiver ,(length args)
                                 ,@values ,@(make-list (- 4 (length args)) :initial-element :undefined) nil)
                        (throw-not-callable-node fn ',callee)))))))
         (expr (node)
           (count-node)
           ;; A frame can only be omitted if nothing here can call JS,
           ;; throw, or invoke the interrupt hook. In particular even a
           ;; simple indexed read can reach a getter or Proxy.
           (when (eq import-mode :pure)
             (unless (or (member (car node) '(:num :str :true :false :null :%undefined
                                               :id :logical :unary :cond))
                         (and (eq (car node) :array) (null (second node)))
                         (and (eq (car node) :binary)
                              (member (second node) '("===" "!==") :test #'equal)))
               (skip)))
           (when numeric
             (return-from expr
               (case (car node)
                 (:num (float (second node) 1d0))
                 (:id (let ((place (slot node)))
                        (if (member place initialized) place (skip))))
                 (:binary
                  (let ((fn (second (assoc (second node)
                                           '(("+" f64+) ("-" f64-) ("*" f64*)) :test #'equal))))
                    (unless fn (skip))
                    `(,fn ,(expr (third node)) ,(expr (fourth node)))))
                 (:assign
                  (unless (equal (second node) "=") (skip))
                  `(setf ,(expr (third node)) ,(expr (fourth node))))
                 (:update
                  (let ((place (expr (fourth node)))
                        (delta (if (equal (second node) "++") 1d0 -1d0)))
                    (if (third node)
                        `(setf ,place (f64+ ,place ,delta))
                        `(prog1 ,place (setf ,place (f64+ ,place ,delta))))))
                 (t (skip)))))
           (case (car node)
             ((:num :str) `(quote ,(second node)))
             (:true t)
             (:false nil)
             (:null :null)
             (:%undefined :undefined)
             (:id (slot node))
             (:array
              (when (second node) (skip))
              '(%make-array (realm-array-shape *realm*) +no-slots+ nil 0))
             (:call (call-form node))
             (:binary (or (binary-form (second node) (expr (third node)) (expr (fourth node)))
                          (skip)))
             (:logical
              (let ((op (second node)))
                `(let ((value ,(expr (third node))))
                   (if ,(cond ((equal op "||") '(truthy value))
                              ((equal op "&&") '(not (truthy value)))
                              (t (skip)))
                       value ,(expr (fourth node))))))
             (:unary
              (let ((op (second node)) (value (expr (third node))))
                (cond ((equal op "void") `(progn ,value :undefined))
                      ((equal op "typeof") `(js-typeof ,value))
                      ((equal op "!") `(not (truthy ,value)))
                      (t (skip)))))
             (:cond `(if (truthy ,(expr (second node)))
                         ,(expr (third node)) ,(expr (fourth node))))
             (:index
              (let ((cache (gensym "CACHE")))
                (push `(,cache (make-array ,(* 2 +index-key-cache-size+) :initial-element nil))
                      caches)
                `(let ((o ,(expr (second node))) (k ,(expr (third node))))
                   (when (or (eq o :undefined) (eq o :null))
                     (mark-position-if ',(node-position node)))
                   (if (and (simple-string-p k) (or (js-object-p o) (stringp o)))
                       (cached-string-get ,cache o k vm)
                       (index-load o k)))))
             (:assign
              (unless (equal (second node) "=") (skip))
              `(setf ,(slot (third node)) ,(expr (fourth node))))
             (:update
              (let ((place (slot (fourth node))) (delta (if (equal (second node) "++") 1 -1)))
                `(let ((old (if (smi-p ,place) ,place (to-numeric ,place))))
                   (setf ,place (if (smi-p old)
                                    (let ((r (+ old ,delta))) (if (smi-p r) r (float r 1d0)))
                                    (js-increment old ,delta)))
                   ,(if (third node) place 'old))))
             (t (skip))))
         (condition-form (test)
           (if numeric
               (let ((fn (and (eq (car test) :binary)
                              (second (assoc (second test) '(("<" <) (">" >) ("<=" <=) (">=" >=))
                                             :test #'equal)))))
                 (unless fn (skip))
                 `(,fn ,(expr (third test)) ,(expr (fourth test))))
               `(truthy ,(expr test))))
         (iteration (test update inner)
           (when import-mode (skip))
           (setf in-loop t)
           `(loop while ,(if test (condition-form test) t)
                  do ,(stmt inner)
                     ,@(when update (list (expr update)))
                     (when (minusp (the fixnum (setf (vm-budget vm)
                                                     (1- (the fixnum (vm-budget vm))))))
                       (run-interrupt-hook))))
         (default-arm (node)
           ;; A pure prefix can be replayed from the start, using the
           ;; original arguments, even if the default needs a full closure.
           (if (eq import-mode :pure)
               (progn
                 (setf can-retry t)
                 (let ((form (catch 'unsupported-default (stmt node))))
                   (setf can-retry nil)
                   (or form (progn
                              (setf retry t)
                              '(return-from result '%absent)))))
               (stmt node)))
         (switch-form (disc cases scope)
           (when (or numeric (and scope (scope-has-env scope))) (skip))
           (let* ((tags (and (eq (car disc) :unary) (equal (second disc) "typeof")
                             (every (lambda (c) (or (null (car c)) (eq (caar c) :str))) cases)))
                  (key (if tags `(js-type-tag ,(expr (third disc))) (expr disc))))
             `(let ((key ,key))
                (cond ,@(loop for (clause . rest) on cases
                              for test = (first clause)
                              unless (and (or test (null rest))
                                          (null (cddr clause))
                                          (eq (car (second clause)) :return))
                                do (skip)
                              collect
                              (cond ((null test) `(t ,(default-arm (second clause))))
                                    (tags `((eql key ,(typeof-tag (second test)))
                                            ,(stmt (second clause))))
                                    (t `((strict-equal-inline key ,(expr test))
                                         ,(stmt (second clause))))))))))
         (stmt (node)
           (count-node)
           (when (eq (car node) :block)
             (when (and (third node) (scope-has-env (third node))) (skip))
             (return-from stmt `(progn ,@(mapcar #'stmt (second node)))))
           (let ((position (unless (eq import-mode :pure) (statement-position node)))
                 (form
                   (case (car node)
                     (:return `(return-from result ,(if (second node) (expr (second node)) :undefined)))
                     (:expr (expr (second node)))
                     (:if `(if ,(condition-form (second node)) ,(stmt (third node))
                               ,(when (fourth node) (stmt (fourth node)))))
                     (:switch (switch-form (second node) (third node) (fourth node)))
                     (:var
                      (unless (eq (second node) :var) (skip))
                      `(progn ,@(loop for (target init) in (third node)
                                      for place = (slot target)
                                      do (count-node)
                                      when init collect
                                        (let ((value (expr init)))
                                          (when (and numeric (not in-loop))
                                            (pushnew place initialized))
                                          `(setf ,place ,value)))))
                     (:while (iteration (second node) nil (third node)))
                     (:for
                      (destructuring-bind (init test update inner scope) (cdr node)
                        (when (and scope (scope-has-env scope)) (skip))
                        `(progn ,(when init (if (eq (car init) :var) (stmt init) (expr init)))
                                ,(iteration test update inner))))
                     (t (skip)))))
             (if position `(progn (mark-position vm ',position) ,form) form))))
      ;; Numeric locals must be initialized unconditionally, before the
      ;; first loop. No branch can contribute to definite assignment.
      (when (and numeric
                 (not (member (car (find-if-not (lambda (n) (eq (car n) :var)) body)) '(:while :for))))
        (skip))
      (let ((forms (mapcar #'stmt body)))
        (when import-mode
          ;; Each compiled call site owns its caches. No object from the
          ;; compiler thread is used as mutable literal data.
          (return-from lower-body
            (list (if retry :retry import-mode)
                  `(lambda (vm ,@args)
                     (declare (ignorable vm ,@args))
                     (let ,(loop for (name init) in caches
                                 collect `(,name (load-time-value ,init)))
                       (block result ,@forms :undefined))))))
        (when numeric
          (unless (and in-loop (subsetp locals initialized)) (skip))
          (return-from lower-body
            `(let (,@(loop for name in (subseq args 0 nparams)
                          collect `(,name (float ,name 1d0)))
                   ,@(loop for name in locals collect `(,name 0d0)))
               (block result ,@forms :undefined))))
        `(lambda ()
           (let ,caches
             (lambda (vm ,@args)
               (declare (ignorable vm ,@args) (optimize (speed 3) (debug 0)))
               ,(let ((ordinary `(let ,(loop for name in locals collect `(,name :undefined))
                                   (block result ,@forms :undefined))))
                  (if fast
                      `(if (and ,@(loop for arg in (subseq args 0 nparams)
                                        collect `(numberp ,arg)))
                           ,fast ,ordinary)
                      ordinary)))))))))

(defun hot-body-form (body size nparams &optional for-import)
  (when (and (plusp size) (<= (length body) 48))
    (if for-import
        (or (lower-body body size nparams nil nil :pure)
            (lower-body body size nparams nil nil :framed))
        (lower-body body size nparams nil (lower-body body size nparams t)))))
