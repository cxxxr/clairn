;;;; The test262 runner of the JavaScript engine.  Loaded after the engine
;;;; (scripts/js-build.lisp); see scripts/test262-sbcl for the command line.
;;;;
;;;; Each test file runs in a fresh realm, in sloppy and in strict mode
;;;; (unless its flags say otherwise), after the harness files it includes.
;;;; A step budget (and, on SBCL, a timer) stops the tests that hang.

(defpackage :clairn.js.test262
  (:use :cl)
  (:export #:run-paths #:run-file #:*test262-root* #:*verbose*))

(in-package :clairn.js.test262)

(defvar *test262-root* "/tmp/claude-1000/-home-user-src-clairn/bf8b5009-1a0c-40ca-b048-ab7b37296f0e/scratchpad/js/test262/")
(defvar *verbose* nil)
(defvar *step-budget* 30000000 "steps (calls and loop iterations) allowed per test run")
(defvar *timeout-seconds* 20)

;;; Features that the engine does not aim at (proposals after ES2023 that
;;; are not implemented, and the parts excluded from the goals).
(defvar *excluded-features*
  '(;; excluded from the goals of the engine
    "Temporal" "Atomics" "SharedArrayBuffer" "Atomics.waitAsync" "Atomics.pause"
    "ShadowRealm" "IsHTMLDDA" "tail-call-optimization" "host-gc-required"
    ;; proposals after ES2023 that are not implemented
    "decorators" "explicit-resource-management"
    "import-defer" "source-phase-imports" "source-phase-imports-module-source"
    "import-assertions" "import-attributes" "json-modules" "import-text" "import-bytes"
    "uint8array-base64" "Math.sumPrecise" "Error.isError" "json-parse-with-source"
    "immutable-arraybuffer" "nonextensible-applies-to-private" "await-dictionary"
    "joint-iteration" "iterator-chunking" "iterator-includes" "Iterator.prototype.join"
    "Intl.Era-monthcode" "error-stack-accessor"))

(defun read-file-text (path)
  "The contents of the UTF-8 file PATH as a UTF-16 string of the engine."
  (clairn/js/unicode::utf8-decode-to-utf16-lenient (clairn.platform:read-file-octets path)))

(defun split-string (string separator)
  (let ((result '()) (start 0))
    (loop
      (let ((pos (position separator string :start start)))
        (push (subseq string start (or pos (length string))) result)
        (if pos (setf start (1+ pos)) (return))))
    (nreverse result)))

(defun string-suffix-p (string suffix)
  (let ((start (- (length string) (length suffix))))
    (and (>= start 0) (string= suffix string :start2 start))))

;;; ---- the front matter

(defstruct meta
  (flags '()) (includes '()) (features '())
  (negative-phase nil) (negative-type nil))

(defun trim (s) (string-trim '(#\Space #\Tab #\Return #\Newline) s))

(defun parse-list-value (text)
  "The items of a YAML flow list like [a, b]."
  (let ((open (position #\[ text)) (close (position #\] text :from-end t)))
    (if (and open close)
        (remove "" (mapcar #'trim (split-string (subseq text (1+ open) close) #\,))
                :test #'string=)
        '())))

(defun parse-meta (source)
  (let* ((meta (make-meta))
         (start (search "/*---" source))
         (end (and start (search "---*/" source :start2 start))))
    (when (and start end)
      (let ((lines (split-string (subseq source (+ start 5) end) #\Newline))
            (current nil))
        (dolist (raw lines)
          (let* ((line (string-right-trim '(#\Return #\Space) raw))
                 (stripped (trim line)))
            (cond ((zerop (length stripped)))
                  ((and (> (length line) 0) (not (member (char line 0) '(#\Space #\Tab #\-))))
                   ;; a top-level key
                   (let* ((colon (position #\: line))
                          (key (and colon (subseq line 0 colon)))
                          (value (and colon (trim (subseq line (1+ colon))))))
                     (setf current key)
                     (cond ((equal key "flags") (setf (meta-flags meta) (parse-list-value value)))
                           ((equal key "includes")
                            (setf (meta-includes meta) (parse-list-value value)))
                           ((equal key "features")
                            (setf (meta-features meta) (parse-list-value value))))))
                  ((and (> (length stripped) 1) (char= (char stripped 0) #\-))
                   ;; an item of a block list
                   (let ((item (trim (subseq stripped 1))))
                     (cond ((equal current "includes")
                            (setf (meta-includes meta) (append (meta-includes meta) (list item))))
                           ((equal current "features")
                            (setf (meta-features meta) (append (meta-features meta) (list item))))
                           ((equal current "flags")
                            (setf (meta-flags meta) (append (meta-flags meta) (list item)))))))
                  ((equal current "negative")
                   (let* ((colon (position #\: stripped))
                          (key (and colon (subseq stripped 0 colon)))
                          (value (and colon (trim (subseq stripped (1+ colon))))))
                     (cond ((equal key "phase") (setf (meta-negative-phase meta) value))
                           ((equal key "type") (setf (meta-negative-type meta) value)))))))))
      meta)
    meta))

;;; ---- the host object $262

(defvar *prints* nil)
(defvar *harness-cache* (make-hash-table :test 'equal))

(defun harness-text (name)
  (or (gethash name *harness-cache*)
      (setf (gethash name *harness-cache*)
            (read-file-text (concatenate 'string *test262-root* "harness/" name)))))

(defun js-string (s) (clairn/js/unicode::lisp-string-to-utf16 s))

(defun install-host (realm)
  (let* ((clairn/js/types::*realm* realm)
         (global (clairn/js/types::realm-global realm))
         (host (clairn/js/shapes::make-object)))
    (clairn/js/shapes::put global "print"
                    (clairn/js/function::make-native-function
                     "print" 1
                     (clairn/js/function::native (this x)
                       (push (clairn/js/unicode::utf16-to-lisp-string
                              (clairn/js/objects::js-try (clairn/js/convert::to-string x)
                                                 (e) (declare (ignore e)) "?"))
                             *prints*)
                       :undefined)))
    (clairn/js/shapes::put global "$262" host)
    (clairn/js/shapes::put host "global" global)
    (clairn/js/shapes::put host "evalScript"
                    (clairn/js/function::make-native-function
                     "evalScript" 1
                     (clairn/js/function::native (this code)
                       (clairn/js/eval::run-script (clairn/js/convert::to-string code) :realm realm))))
    (clairn/js/shapes::put host "createRealm"
                    (clairn/js/function::make-native-function
                     "createRealm" 0
                     (clairn/js/function::native (this)
                       (let ((new (clairn/js/realm::make-realm)))
                         (install-host new)))))
    (clairn/js/shapes::put host "detachArrayBuffer"
                    (clairn/js/function::make-native-function
                     "detachArrayBuffer" 1
                     (clairn/js/function::native (this buffer)
                       (if (fboundp 'clairn/js/builtins-typedarray::detach-array-buffer)
                           (progn (funcall 'clairn/js/builtins-typedarray::detach-array-buffer buffer) :null)
                           (clairn/js/function::throw-type-error "detachArrayBuffer is not available")))))
    (clairn/js/shapes::put host "gc"
                    (clairn/js/function::make-native-function "gc" 0 (clairn/js/function::native (this) :undefined)))
    (let ((agent (clairn/js/shapes::make-object)))
      (clairn/js/shapes::put host "agent" agent))
    host))

;;; ---- running one test

(defun module-file-loader (specifier referrer)
  "Load the module SPECIFIER relative to the file REFERRER."
  (let* ((slash (position #\/ referrer :from-end t))
         (parts (split-string (concatenate 'string (subseq referrer 0 (1+ slash)) specifier) #\/))
         (out '()))
    (dolist (p parts)
      (cond ((string= p "."))
            ((string= p "..") (pop out))
            (t (push p out))))
    (let ((path (format nil "~{~A~^/~}" (reverse out))))
      (values (read-file-text path) path))))

(defun run-module-test (text path realm)
  (setf (clairn/js/types::realm-module-loader realm) #'module-file-loader)
  (multiple-value-bind (m result)
      (clairn/js/module::run-module text :name path :realm realm)
    (declare (ignore m))
    (clairn/js/promise::run-microtasks realm)
    (when (and (clairn/js/types::js-promise-p result)
               (eq (clairn/js/types::promise-state result) :rejected))
      (clairn/js/objects::js-throw (clairn/js/types::promise-result result)))
    :undefined))

(define-condition test-timeout (error) ())

(defun exception-type-name (value)
  (clairn/js/objects::js-try
   (if (clairn/js/types::js-object-p value)
       (let ((ctor (clairn/js/objects::js-get value (clairn/js/types::key "constructor"))))
         (if (clairn/js/types::js-object-p ctor)
             (clairn/js/unicode::utf16-to-lisp-string
              (clairn/js/convert::to-string (clairn/js/objects::js-get ctor (clairn/js/types::key "name"))))
             "?"))
       "?")
   (e) (declare (ignore e)) "?"))

(defun describe-thrown (value)
  (multiple-value-bind (message stack) (clairn/js/realm::describe-exception value)
    (declare (ignore stack))
    message))

(defun run-once (source meta strict path)
  "Run the test SOURCE once.  Returns NIL when it passes, or a string saying
why it fails."
  (let* ((realm (clairn/js/realm::make-realm))
         (vm clairn/js/types::*vm*)
         (*prints* '())
         (flags (meta-flags meta))
         (raw (member "raw" flags :test #'string=))
         (async (member "async" flags :test #'string=))
         (module (member "module" flags :test #'string=))
         (negative (meta-negative-type meta))
         (thrown nil) (threw nil))
    (setf (clairn/js/types::vm-depth vm) 0
          (clairn/js/types::vm-coroutine vm) nil
          (clairn/js/types::vm-budget vm) *step-budget*
          (clairn/js/types::vm-interrupt-hook vm) (lambda () (error 'test-timeout)))
    (install-host realm)
    (setf (clairn/js/types::realm-module-loader realm) #'module-file-loader)
    (handler-case
        (clairn/js/realm::with-realm (realm)
          (flet ((run (text name)
                   (if (and module (string= name "test"))
                       (run-module-test text path realm)
                       (clairn/js/eval::run-script text :name (if (string= name "test") path name)
                                                   :realm realm))))
            ;; the harness
            (unless raw
              (dolist (name (append '("assert.js" "sta.js")
                                    (if async '("doneprintHandle.js") '())
                                    (meta-includes meta)))
                (run (harness-text name) name)))
            (let ((depth (clairn/js/types::vm-depth vm))
                  (r (catch 'clairn/js/objects::%js-throw
                       (run (if (and strict (not raw))
                                (concatenate 'string (js-string (format nil "\"use strict\";~%")) source)
                                source)
                            "test")
                       (clairn/js/promise::run-microtasks realm)
                       nil)))
              (when (eq r 'clairn/js/objects::%thrown)
                (setf (clairn/js/types::vm-depth vm) depth)
                (setf threw t thrown (clairn/js/types::vm-exception vm))))
            (cond
              (negative
               (cond ((not threw) (format nil "expected ~A, but nothing was thrown" negative))
                     ((string= (exception-type-name thrown) negative) nil)
                     (t (format nil "expected ~A, got ~A" negative (describe-thrown thrown)))))
              (threw (format nil "~A" (describe-thrown thrown)))
              (async
               (let ((line (find-if (lambda (p) (search "Test262:Async" p)) *prints*)))
                 (cond ((null line) "async test did not call $DONE")
                       ((search "Test262:AsyncTestComplete" line) nil)
                       (t line))))
              (t nil))))
      (clairn/js/realm::js-condition (c)
        (format nil "harness: ~A" (clairn/js/realm::js-condition-message c)))
      (test-timeout () "TIMEOUT (step budget)")
      #+sbcl (sb-ext:timeout () "TIMEOUT")
      #+sbcl (sb-sys:interactive-interrupt () (error "interrupted"))
      (storage-condition (c) (format nil "LISP STORAGE: ~A" (type-of c)))
      (error (c)
        (let ((text (handler-case (princ-to-string c) (error () "?"))))
          (format nil "LISP ERROR: ~A"
                  (substitute #\Space #\Newline (subseq text 0 (min 200 (length text))))))))))

(defun excluded-feature (meta)
  (find-if (lambda (f) (member f *excluded-features* :test #'string=)) (meta-features meta)))

(defun run-file (path)
  "Run the test file PATH.  Returns a list of results: (mode . NIL-or-reason),
or (:skip . reason)."
  (let* ((source (read-file-text path))
         (meta (parse-meta source))
         (flags (meta-flags meta)))
    (cond
      ((excluded-feature meta) (list (cons :skip (excluded-feature meta))))
      ((member "CanBlockIsFalse" flags :test #'string=) (list (cons :skip "flag")))
      ((member "CanBlockIsTrue" flags :test #'string=) (list (cons :skip "flag")))
      (t
       (let ((modes (cond ((member "raw" flags :test #'string=) '(:sloppy))
                          ((member "module" flags :test #'string=) '(:strict))
                          ((member "onlyStrict" flags :test #'string=) '(:strict))
                          ((member "noStrict" flags :test #'string=) '(:sloppy))
                          (t '(:sloppy :strict)))))
         (mapcar (lambda (mode)
                   (cons mode
                         #+sbcl
                         (handler-case
                             (sb-ext:with-timeout *timeout-seconds*
                               (run-once source meta (eq mode :strict) path))
                           (sb-ext:timeout () "TIMEOUT"))
                         #-sbcl
                         (run-once source meta (eq mode :strict) path)))
                 modes))))))

;;; ---- running many

(defun relative-name (path)
  (let ((p (search "/test/" path)))
    (if p (subseq path (+ p 6)) path)))

(defun group-of (path)
  "The directory of PATH two levels below test/."
  (let* ((rel (relative-name path))
         (parts (split-string rel #\/)))
    (format nil "~{~A~^/~}" (subseq parts 0 (min 2 (max 1 (1- (length parts))))))))

(defun run-paths (files &key (stream *standard-output*))
  "Run the test FILES (a list of path strings); print a line for each
failure and a line RESULT for each file run:
  RESULT pass|fail|skip <relative path> <mode> [reason]"
  (dolist (file files)
    (unless (or (search "_FIXTURE" file) (not (string-suffix-p file ".js")))
      (dolist (result (run-file file))
        (destructuring-bind (mode . reason) result
          (cond ((eq mode :skip)
                 (format stream "RESULT skip ~A - ~A~%" (relative-name file) reason))
                ((null reason)
                 (format stream "RESULT pass ~A ~(~A~)~%" (relative-name file) mode))
                (t
                 (format stream "RESULT fail ~A ~(~A~) ~A~%" (relative-name file) mode
                         (substitute #\Space #\Newline
                                     (subseq reason 0 (min 300 (length reason)))))))))
      (finish-output stream))))

(defun main ()
  "The entry of a worker: the files come one per line on standard input."
  (let ((files (loop for line = (read-line *standard-input* nil)
                     while line
                     when (> (length line) 0) collect line)))
    (run-paths files)))

(defun main-from-list-file ()
  "The entry on clysm: the last command line argument names a file with
the test files, one per line; the one before it is the root of test262."
  (let* ((args (clairn.platform:command-line-arguments))
         (list-file (first (last args)))
         (root (first (last args 2)))
         (text (clairn/js/unicode::utf16-to-lisp-string (read-file-text list-file))))
    (setf *test262-root* root)
    (run-paths (remove "" (split-string text #\Newline) :test #'string=))))
