;;;; A minimal test harness that behaves the same on clysm and SBCL.

(defpackage :clairn/test
  (:nicknames :clairn.test)
  (:use :cl)
  (:export #:deftest #:is #:is-equal #:run-tests #:run-tests-and-exit #:*tests* #:exit))

(in-package :clairn/test)

(defvar *tests* '() "Names of the defined tests, newest first.")
(defvar *failures* 0)
(defvar *checks* 0)
(defvar *current-test* nil)

(defmacro deftest (name &body body)
  `(progn
     (defun ,name () ,@body)
     (pushnew ',name *tests*)
     ',name))

(defun report-failure (form &optional details)
  (incf *failures*)
  (format t "~&  FAIL ~A: ~S~@[~%    ~A~]~%" *current-test* form details))

(defmacro is (form)
  `(progn
     (incf *checks*)
     (unless ,form (report-failure ',form))))

(defmacro is-equal (expected form)
  (let ((e (gensym)) (v (gensym)))
    `(let ((,e ,expected) (,v ,form))
       (incf *checks*)
       (unless (equalp ,e ,v)
         (report-failure ',form (format nil "expected ~S~%    got      ~S" ,e ,v))))))

(defun run-tests (&key (package nil) (shard 0) (shards 1))
  "Run the tests (those whose name is in PACKAGE, if given).  True if all pass.
With SHARDS above 1, only every SHARDS-th test from the SHARD-th (counting
from 0): scripts/test-sbcl runs the shards in processes side by side."
  (let ((*failures* 0) (*checks* 0) (count 0) (index -1))
    (dolist (name (reverse *tests*))
      (when (and (or (null package) (eq (symbol-package name) (find-package package)))
                 (= (mod (incf index) shards) shard))
        (incf count)
        (let ((*current-test* name))
          (handler-case (funcall name)
            (error (e)
              (incf *failures*)
              (format t "~&  ERROR ~A: ~A~%" name e))))))
    (format t "~&~D tests, ~D checks, ~D failures~%" count *checks* *failures*)
    (zerop *failures*)))

(defun exit (code)
  (finish-output)
  #+sbcl (sb-ext:exit :code code :abort t)
  #+(and clysm (not clysm-native)) (js:call (js:global "process") "exit" code)
  #+clysm-native (progn (finish-output) (sys::%exit code))
  #-(or sbcl clysm) (error "exit ~D" code))

(defun shard-variable ()
  "The value of CLAIRN_TEST_SHARD, or NIL."
  #+sbcl (sb-ext:posix-getenv "CLAIRN_TEST_SHARD")
  #+(and clysm (not clysm-native))
  (let ((value (js:get (js:get (js:global "process") "env") "CLAIRN_TEST_SHARD")))
    (and (stringp value) value))
  #+clysm-native (sys::%getenv "CLAIRN_TEST_SHARD")
  #-(or sbcl clysm) nil)

(defun environment-shard ()
  "The shard of the tests this process runs, from CLAIRN_TEST_SHARD (\"I/N\",
set by scripts/run-shards): (values I N), or NIL."
  (let* ((text (shard-variable))
         (slash (and text (position #\/ text))))
    (when slash
      (values (parse-integer text :end slash) (parse-integer text :start (1+ slash))))))

(defun run-tests-and-exit (&rest args)
  (multiple-value-bind (shard shards) (environment-shard)
    (when (and shards (not (getf args :shards)))
      (setf args (list* :shard shard :shards shards args))))
  (exit (if (apply #'run-tests args) 0 1)))
