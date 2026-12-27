;;;; Modules: loading, linking, evaluation; import(), import.meta and module
;;;; namespace objects.
;;;;
;;;; The embedder supplies the source of modules: (realm-module-loader realm)
;;;; is a function (lambda (specifier referrer-name)) returning two values,
;;;; the source text (a Lisp string; UTF-16 or code points) and the resolved
;;;; name of the module (a string that identifies it: its URL).  It may throw
;;;; a JavaScript exception or signal a Lisp error when there is no such
;;;; module.
;;;;
;;;; The top-level variables of a module live in its environment vector; an
;;;; import is compiled to a read of the slot of the exporting module, so
;;;; bindings are live.

(defpackage :clairn/js/module
  (:use :cl :clairn/util)
  (:import-from :clairn/js/unicode #:lisp-string-to-utf16 #:utf16-to-lisp-string)
  (:import-from :clairn/js/lexer #:js-syntax-error)
  (:import-from :clairn/js/parser-stmt #:parse-module)
  (:import-from :clairn/js/types #:%absent #:*realm* #:*symbol-to-string-tag* #:+attr-none+
                #:+no-slots+ #:accessor-descriptor-p #:desc-configurable #:desc-enumerable
                #:desc-value #:desc-writable #:js-promise-p #:js-symbol-p #:key #:make-descriptor
                #:make-js-module-namespace #:make-vtable
                #:namespace-exports #:pkey-name #:pkey-p #:present-p #:promise-handled
                #:promise-result #:promise-state #:realm #:realm-hooks #:realm-module-loader
                #:realm-modules #:realm-scope-modules #:source #:source-name)
  (:import-from :clairn/js/shapes #:add-property #:make-dictionary-shape #:make-object)
  (:import-from :clairn/js/objects #:create-data-property #:descriptor-from #:js-throw #:js-try
                #:ordinary-define-own-property #:ordinary-delete #:ordinary-own #:ordinary-own-keys)
  (:import-from :clairn/js/convert #:js-string< #:same-value #:string-to-key #:to-string)
  (:import-from :clairn/js/function #:make-closure #:throw-syntax-error #:throw-type-error)
  (:import-from :clairn/js/promise #:new-promise #:promise-then-native #:reject-promise
                #:resolve-promise)
  (:import-from :clairn/js/scope #:*current-source* #:function-node-code
                #:name-key #:scope #:scope-exports #:scope-find #:scope-functions #:scope-imports
                #:scope-indirect-exports #:scope-size #:scope-star-exports
                #:scope-tdz-slots #:scope-vars #:var #:var-cell #:var-index #:var-kind #:var-scope)
  (:import-from :clairn/js/compile-core #:%make-ctx #:%tdz #:*cscope* #:*ctx* #:*labels*
                #:*pending-labels* #:ctx-realm #:ctx-source #:outermost-scope #:resolve-import-var
                #:throw-tdz)
  (:import-from :clairn/js/compile-expr #:compile-expr #:compile-import-call #:compile-import-meta)
  (:import-from :clairn/js/compile-resumable #:*suspend-memo* #:async-step #:co-object #:co-ret
                #:compile-rstatements #:contains-suspend-in-list #:make-body-starter
                #:make-coroutine)
  (:import-from :clairn/js/eval #:compile-top-level #:parse-and-analyze #:syntax-error-to-js)
  (:export #:module-namespace-object #:run-module))
(in-package :clairn/js/module)

(defstruct (module-record (:conc-name module-) (:constructor %make-module-record))
  name
  realm
  scope
  body
  env
  (status :new)                 ; :new :linked :evaluating :evaluated :errored
  (error nil)
  (requested nil)               ; alist specifier -> MODULE-RECORD
  (namespace nil)
  (promise nil)                 ; of an evaluation that has to wait
  (meta nil)
  (run nil)
  (source nil))

(defmethod print-object ((m module-record) stream)
  (print-unreadable-object (m stream)
    (format stream "module ~A ~A" (module-name m) (module-status m))))

;;; ---- loading

(defun make-module-from-source (text name realm &optional (line 1) (column 1))
  "Parse and analyze the module TEXT (UTF-16) named NAME.  LINE and COLUMN:
where TEXT starts in its file."
  (multiple-value-bind (scope body source)
      (let ((*realm* realm))
        (parse-and-analyze :module text name line column #'parse-module))
    (let ((m (%make-module-record :name name :realm realm :scope scope
                                  :body body :source source)))
      ;; (the scope of a cached module is that of a record in each realm)
      (setf (gethash scope (or (realm-scope-modules realm)
                               (setf (realm-scope-modules realm) (make-hash-table :test 'eq))))
            m)
      (setf (gethash name (realm-modules realm)) m)
      m)))

(defun scope-module-record (scope realm)
  "The module record of REALM whose scope is the module SCOPE."
  (let ((table (realm-scope-modules realm)))
    (and table (gethash scope table))))

(defun load-module (realm specifier referrer-name)
  "The module record for SPECIFIER imported from the module REFERRER-NAME,
with all the modules it requests (not linked yet)."
  (let ((loader (realm-module-loader realm)))
    (unless loader
      (throw-type-error "Cannot find module '~A': no module loader" specifier))
    (multiple-value-bind (text name)
        (handler-case (funcall loader (utf16-to-lisp-string specifier) referrer-name)
          (js-syntax-error (c) (syntax-error-to-js c))
          (error (c)
            (throw-type-error "Cannot find module '~A': ~A" specifier c)))
      (unless (stringp text)
        (throw-type-error "Cannot find module '~A'" specifier))
      (let* ((name (or name (utf16-to-lisp-string specifier)))
             (existing (gethash name (realm-modules realm))))
        (or existing
            (let ((m (make-module-from-source (lisp-string-to-utf16 text) name realm)))
              (load-requested-modules m)
              m))))))

(defun load-requested-modules (m)
  (dolist (specifier (reverse (scope-imports (module-scope m))))
    (unless (assoc specifier (module-requested m) :test #'string=)
      (push (cons specifier (load-module (module-realm m) specifier (module-name m)))
            (module-requested m)))))

(defun requested-module (m specifier)
  (or (cdr (assoc specifier (module-requested m) :test #'string=))
      (error "module ~A: ~A was not loaded" (module-name m) specifier)))

;;; ---- exports

(defun module-local-export (m name)
  "The VAR of the local binding that M exports as NAME, or NIL."
  (let ((entry (assoc name (scope-exports (module-scope m)) :test #'string=)))
    (and entry (cdr entry)
         (scope-find (module-scope m) (name-key (cdr entry))))))

(defun resolve-export (m name &optional seen)
  "ResolveExport: (module . var) for a binding, (:namespace . module) for a
namespace, NIL when there is none, :ambiguous."
  (when (member (cons m name) seen :test #'equal)
    (return-from resolve-export nil))
  (let ((seen (cons (cons m name) seen))
        (scope (module-scope m)))
    (let ((var (module-local-export m name)))
      (when var
        (return-from resolve-export
          (if (eq (var-kind var) :import)
              ;; an import exported again
              (let ((target (var-cell var)))
                (resolve-import-target m (car target) (cdr target) seen))
              (cons m var)))))
    (let ((indirect (find name (scope-indirect-exports scope) :key #'first :test #'string=)))
      (when indirect
        (return-from resolve-export
          (resolve-import-target m (second indirect) (third indirect) seen))))
    (when (string= name "default")
      (return-from resolve-export nil))
    (let ((found nil))
      (dolist (specifier (scope-star-exports scope) found)
        (let ((r (resolve-export (requested-module m specifier) name seen)))
          (cond ((eq r :ambiguous) (return :ambiguous))
                ((null r))
                ((null found) (setf found r))
                ((not (and (eq (car r) (car found)) (eq (cdr r) (cdr found))))
                 (return :ambiguous))))))))

(defun resolve-import-target (m specifier imported seen)
  (let ((target (requested-module m specifier)))
    (if (eq imported :namespace)
        (cons :namespace target)
        (resolve-export target imported seen))))

(defun module-export-names (m &optional seen)
  (if (member m seen)
      '()
      (let* ((scope (module-scope m))
             (names (mapcar #'car (scope-exports scope))))
        (dolist (specifier (scope-star-exports scope))
          (dolist (n (module-export-names (requested-module m specifier) (cons m seen)))
            (unless (or (string= n "default") (member n names :test #'string=))
              (push n names))))
        names)))

(defun resolve-import-var (var &optional (realm (if *ctx* (ctx-realm *ctx*) *realm*)))
  "For the compiler: where the import binding VAR (of a module of REALM)
reads its value.  Two values: an environment vector and a slot index; or
:namespace and the namespace object."
  (let* ((m (scope-module-record (var-scope var) realm))
         (target (var-cell var))
         (r (resolve-import-target m (car target) (cdr target) nil)))
    (cond ((or (null r) (eq r :ambiguous))
           (throw-syntax-error "The requested module '~A' does not provide an export named '~A'"
                               (car target) (cdr target)))
          ((eq (car r) :namespace)
           (values :namespace (module-namespace-object (cdr r))))
          (t (values (module-env (car r)) (var-index (cdr r)))))))

;;; ---- linking

(defun link-module (m)
  "Create the environments of M and of the modules it needs, and check its imports."
  (unless (eq (module-status m) :new)
    (return-from link-module m))
  (setf (module-status m) :linked)
  (let* ((scope (module-scope m))
         (env (make-array (scope-size scope) :initial-element :undefined)))
    (setf (svref env 0) nil)
    (setf (module-env m) env)
    (dolist (entry (module-requested m))
      (link-module (cdr entry)))
    ;; the imports must exist
    (dolist (v (scope-vars scope))
      (when (eq (var-kind v) :import)
        (resolve-import-var v (module-realm m))))
    (dolist (indirect (scope-indirect-exports scope))
      (let ((r (resolve-import-target m (second indirect) (third indirect) nil)))
        (when (or (null r) (eq r :ambiguous))
          (throw-syntax-error "The requested module '~A' does not provide an export named '~A'"
                              (second indirect) (third indirect)))))
    (let ((*current-source* (module-source m))
          (*realm* (module-realm m)))
      (multiple-value-bind (run prepare) (compile-module-body m)
        (setf (module-run m) run)
        (funcall (the function prepare) env))))
  m)

(defun compile-module-body (m)
  "Two values: a (lambda (env)) that runs the body of M — it returns
:undefined, or a promise when the body has a top-level await — and the
function that prepares the environment."
  (let ((scope (module-scope m))
        (body (module-body m))
        (*suspend-memo* (make-hash-table :test 'eq)))
    (if (not (contains-suspend-in-list body))
        (compile-top-level scope body :module)
        (let* ((ret (list nil))
               (*ctx* (%make-ctx :fscope scope :strict t :realm *realm* :ret ret
                                 :resumable t :source *current-source*))
               (*cscope* scope)
               (*labels* nil)
               (*pending-labels* nil)
               (tdz (remove-duplicates (scope-tdz-slots scope)))
               (functions (loop for (var . node) in (scope-functions scope)
                                collect (cons (var-index var) (function-node-code node)))))
          (multiple-value-bind (body-fn resumable) (compile-rstatements body)
            (values
             (lambda (env)
               (let ((promise (new-promise))
                     (co (make-coroutine :async)))
                 (setf (co-object co) promise
                       (co-ret co) ret)
                 (async-step co (make-body-starter co body-fn resumable env ret))
                 promise))
             (lambda (env)
               (dolist (i tdz) (setf (svref env i) '%tdz))
               (dolist (f functions)
                 (setf (svref env (car f)) (make-closure (cdr f) env))))))))))

;;; ---- evaluation

(defun module-evaluate (m)
  "Evaluate M after the modules it requests.  Returns :done, or a promise
when the evaluation has to wait for a top-level await.  Throws what the
body of a module throws."
  (case (module-status m)
    (:evaluated (or (module-promise m) :done))
    (:evaluating (or (module-promise m) :done)) ; a cycle
    (:errored (js-throw (module-error m)))
    (t
     (setf (module-status m) :evaluating)
     (let ((pending (mapcar #'cdr (reverse (module-requested m)))))
       (labels ((fail (e)
                  (setf (module-status m) :errored
                        (module-error m) e))
                (run-body ()
                  (let ((r (js-try (funcall (the function (module-run m)) (module-env m))
                                   (e) (progn (fail e) (js-throw e)))))
                    (setf (module-status m) :evaluated)
                    (if (js-promise-p r)
                        (progn
                          (promise-then-native r (lambda (v) (declare (ignore v)) nil)
                                               (lambda (e) (fail e)))
                          (setf (module-promise m) r)
                          r)
                        :done)))
                (continue-with (deps)
                  ;; returns :done or a promise
                  (loop
                    (when (null deps) (return (run-body)))
                    (let ((r (js-try (module-evaluate (pop deps))
                                     (e) (progn (fail e) (js-throw e)))))
                      (when (and (js-promise-p r) (eq (promise-state r) :rejected))
                        (fail (promise-result r))
                        (setf (promise-handled r) t)
                        (js-throw (promise-result r)))
                      (when (and (js-promise-p r) (eq (promise-state r) :pending))
                        (let ((mine (new-promise))
                              (rest deps))
                          (setf (module-promise m) mine)
                          (promise-then-native
                           r
                           (lambda (v)
                             (declare (ignore v))
                             (js-try
                              (let ((x (continue-with rest)))
                                (if (js-promise-p x)
                                    (promise-then-native
                                     x
                                     (lambda (v) (declare (ignore v))
                                       (resolve-promise mine :undefined))
                                     (lambda (e) (reject-promise mine e)))
                                    (resolve-promise mine :undefined)))
                              (e) (reject-promise mine e)))
                           (lambda (e)
                             (fail e)
                             (reject-promise mine e)))
                          (return mine)))))))
         (let ((r (continue-with pending)))
           (when (and (js-promise-p r) (null (module-promise m)))
             (setf (module-promise m) r))
           r))))))

(defun run-module (text &key (name "module") (realm *realm*) (line 1) (column 1))
  "Load, link and evaluate the module TEXT (UTF-16).  Returns its record;
the second value is :done or the promise of its evaluation."
  (let* ((*realm* realm)
         (m (make-module-from-source text name realm line column)))
    (load-requested-modules m)
    (link-module m)
    (values m (module-evaluate m))))

;;; ---- namespace objects

(defun namespace-binding (namespace key)
  "The value of the export KEY (a PKEY) of NAMESPACE, or %ABSENT."
  (let ((entry (and (pkey-p key) (not (js-symbol-p key))
                    (assoc (pkey-name key) (namespace-exports namespace) :test #'string=))))
    (if (null entry)
        '%absent
        (let ((r (cdr entry)))
          (if (eq (car r) :namespace)
              (module-namespace-object (cdr r))
              (let ((v (svref (module-env (car r)) (var-index (cdr r)))))
                (if (eq v '%tdz)
                    (throw-tdz (pkey-name key))
                    v)))))))

(defvar *namespace-vtable*
  (make-vtable
   :name "Module"
   :get-own-property
   (lambda (object key)
     (if (js-symbol-p key)
         (multiple-value-bind (value attrs) (ordinary-own object key)
           (and attrs (descriptor-from value attrs)))
         (let ((v (namespace-binding object key)))
           (if (eq v '%absent)
               nil
               (make-descriptor :value v :writable t :enumerable t :configurable nil)))))
   :define-own-property
   (lambda (object key desc)
     (if (js-symbol-p key)
         (ordinary-define-own-property object key desc)
         (let ((v (namespace-binding object key)))
           (and (not (eq v '%absent))
                (not (eq (desc-configurable desc) t))
                (not (and (present-p (desc-enumerable desc)) (not (desc-enumerable desc))))
                (not (accessor-descriptor-p desc))
                (not (and (present-p (desc-writable desc)) (not (desc-writable desc))))
                (or (not (present-p (desc-value desc)))
                    (same-value (desc-value desc) v))))))
   :has-property
   (lambda (object key)
     (if (js-symbol-p key)
         (and (nth-value 1 (ordinary-own object key)) t)
         (and (pkey-p key)
              (assoc (pkey-name key) (namespace-exports object) :test #'string=)
              t)))
   :get
   (lambda (object key receiver)
     (declare (ignore receiver))
     (if (js-symbol-p key)
         (multiple-value-bind (value attrs) (ordinary-own object key)
           (if attrs value :undefined))
         (let ((v (namespace-binding object key)))
           (if (eq v '%absent) :undefined v))))
   :set (lambda (object key value receiver)
          (declare (ignore object key value receiver))
          nil)
   :delete
   (lambda (object key)
     (if (js-symbol-p key)
         (ordinary-delete object key)
         (not (and (pkey-p key)
                   (assoc (pkey-name key) (namespace-exports object) :test #'string=)))))
   :own-keys
   (lambda (object)
     (append (mapcar (lambda (e) (string-to-key (car e))) (namespace-exports object))
             (remove-if-not #'js-symbol-p (ordinary-own-keys object))))
   :get-prototype-of (lambda (object) (declare (ignore object)) :null)
   :set-prototype-of (lambda (object proto) (declare (ignore object)) (eq proto :null))
   :is-extensible (lambda (object) (declare (ignore object)) nil)
   :prevent-extensions (lambda (object) (declare (ignore object)) t)))

(defun module-namespace-object (m)
  (or (module-namespace m)
      (let* ((names (sort (copy-list (module-export-names m))
                          (lambda (a b) (js-string< a b))))
             (exports (loop for n in names
                            for r = (resolve-export m n)
                            unless (or (null r) (eq r :ambiguous))
                              collect (cons n r)))
             (ns (make-js-module-namespace
                  :shape (make-dictionary-shape :null :vtable *namespace-vtable* :extensible nil)
                  :slots +no-slots+ :module m :exports exports)))
        (add-property ns *symbol-to-string-tag* "Module" +attr-none+)
        (setf (module-namespace m) ns))))

;;; ---- import() and import.meta

(defun current-module-name ()
  "The name of the module or script being compiled."
  (let ((source (or (and *ctx* (ctx-source *ctx*)) *current-source*)))
    (if source (source-name source) nil)))

(defun dynamic-import (specifier referrer-name realm)
  "The promise of import(SPECIFIER).  The hook :QUEUE-MODULE-TASK of REALM
may put the loading off to a task of the embedder."
  (let ((promise (new-promise)))
    (js-try
     (let* ((*realm* realm)
            (name (to-string specifier))
            (allowed (getf (realm-hooks realm) :dynamic-import))
            (queue (getf (realm-hooks realm) :queue-module-task)))
       (unless (or (null allowed) (funcall allowed))
         (throw-type-error "import() is disallowed here: '~A'" (utf16-to-lisp-string name)))
       (if queue
           (funcall queue name referrer-name
                    (lambda () (import-module-for promise name referrer-name realm)))
           (import-module-for promise name referrer-name realm)))
     (e) (reject-promise promise e))
    promise))

(defun import-module-for (promise name referrer-name realm)
  "Load and evaluate the module NAME, and settle PROMISE, that of its import()."
  (js-try
     (let* ((*realm* realm)
            (m (load-module realm name referrer-name)))
       (link-module m)
       (let ((r (module-evaluate m)))
         (if (js-promise-p r)
             (promise-then-native
              r
              (lambda (v) (declare (ignore v))
                (js-try (resolve-promise promise (module-namespace-object m))
                        (e) (reject-promise promise e)))
              (lambda (e) (reject-promise promise e)))
             (resolve-promise promise (module-namespace-object m)))))
     (e) (reject-promise promise e)))

(defun compile-import-call (node)
  (let ((specifier (compile-expr (second node)))
        (options (and (third node) (compile-expr (third node))))
        (referrer (current-module-name))
        (realm (ctx-realm *ctx*)))
    (declare (function specifier))
    (lambda (env)
      (let ((s (funcall specifier env)))
        (when options (funcall (the function options) env))
        (dynamic-import s referrer realm)))))

(defun compile-import-meta (node)
  (declare (ignore node))
  (let* ((scope (outermost-scope *cscope*))
         (realm (ctx-realm *ctx*))
         (m (scope-module-record scope realm)))
    (lambda (env)
      (declare (ignore env))
      (or (and m (module-meta m))
          (let ((meta (make-object :null)))
            (when m
              (setf (module-meta m) meta)
              (let ((hook (getf (realm-hooks realm) :import-meta)))
                (if hook
                    (funcall hook meta (module-name m))
                    (create-data-property meta (key "url")
                                          (lisp-string-to-utf16 (module-name m))))))
            meta)))))
