;;;; The iteration protocol, used by the compiler and the built-ins.

(defpackage :clairn/js/iteration
  (:use :cl :clairn/util)
  (:import-from :clairn/js/types #:%make-object #:*depth* #:*exception* #:*realm*
                #:*symbol-async-iterator* #:*symbol-iterator* #:+attr-default+ #:arguments-env
                #:arguments-map #:intrinsic #:js-arguments-p #:js-array-length #:js-array-p
                #:js-object-p #:key #:obj-elements #:realm #:realm-array-iterator-prototype
                #:realm-object-shape #:shape)
  (:import-from :clairn/js/shapes #:%hole #:array-dense-p #:get-slot-value #:shape-extend)
  (:import-from :clairn/js/objects #:%js-throw #:%thrown #:call0 #:callable-p #:get-method
                #:get-named #:js-get #:js-throw #:js-try #:mark-position-if)
  (:import-from :clairn/js/convert #:display #:js-typeof #:length-of #:truthy)
  (:import-from :clairn/js/function #:apply-vector #:throw-type-error)
  (:export #:%done #:apply-array-like #:array-iteration-pristine-p #:array-to-vector #:do-iterator #:get-iterator
           #:get-iterator-from-method #:iterable-to-list #:iterator-close #:iterator-close-quietly
           #:iterator-step #:make-iter-result)
  ;; Forward declarations: this file calls these first; their definitions are in compile-expr.lisp,
  ;; builtins-iterator.lisp (which import them from here).
  (:export #:iterate-to-vector #:make-async-from-sync-iterator))
(in-package :clairn/js/iteration)

(defun make-iter-result (value done)
  "CreateIterResultObject."
  (let* ((realm *realm*)
         (shape (or (intrinsic :iter-result-shape realm)
                    (setf (intrinsic :iter-result-shape realm)
                          (shape-extend
                           (shape-extend (realm-object-shape realm) (key "value") +attr-default+)
                           (key "done") +attr-default+)))))
    (%make-object shape (vector value (and done t)))))

(defun default-call-site (value)
  "How V8 names VALUE in a message when it cannot show the expression:
its type and, for a primitive, the value (\"number 5\", \"object\")."
  (let ((type (js-typeof value)))
    (cond ((eq value :undefined) type)
          ((eq value :null) "object null")
          ((js-object-p value) type)
          (t (concatenate 'string type " " (display value))))))

(defun throw-not-iterable (value site async)
  "Throw the TypeError for VALUE, which is not (ASYNC) iterable.  SITE: NIL
or (position . message) for the expression that gave VALUE: the position
(SOURCE . offset) where V8 reports it, and the message, or NIL to make one
that does not show the expression."
  (let ((message (cdr site)))
    (mark-position-if (car site))
    (throw-type-error "~A"
                      (cond (message message)
                            (async (format nil "~A is not async iterable" (display value)))
                            ((and site (or (eq value :undefined) (eq value :null)))
                             (format nil "~A is not iterable" (display value)))
                            (t (format nil "~A is not iterable (cannot read property Symbol(Symbol.iterator))"
                                       (default-call-site value)))))))

(defun get-iterator (value &optional async site)
  "GetIterator: two values, the iterator object and its next method.  SITE:
see THROW-NOT-ITERABLE."
  (let ((method (if async
                    (let ((m (get-method-of value *symbol-async-iterator*)))
                      (if (eq m :undefined)
                          (let ((sync (get-method-of value *symbol-iterator*)))
                            (when (eq sync :undefined)
                              (throw-not-iterable value site t))
                            (return-from get-iterator
                              (multiple-value-bind (iterator next)
                                  (get-iterator-from-method value sync)
                                (let ((wrapped (make-async-from-sync-iterator iterator next)))
                                  (values wrapped (js-get wrapped (key "next")))))))
                          m))
                    (get-method-of value *symbol-iterator*))))
    (when (eq method :undefined)
      (throw-not-iterable value site nil))
    (get-iterator-from-method value method)))

(defun get-method-of (value key)
  (if (or (eq value :undefined) (eq value :null))
      :undefined
      (get-method value key)))

(defun get-iterator-from-method (value method)
  (let ((iterator (call0 method value)))
    (unless (js-object-p iterator)
      (throw-type-error "Result of the Symbol.iterator method is not an object"))
    (values iterator (js-get iterator (key "next")))))

(defun iterator-step (iterator next)
  "Two values: the next value and whether the iterator is done."
  (let ((result (call0 next iterator)))
    (unless (js-object-p result)
      (throw-type-error "Iterator result ~A is not an object" (display result)))
    (if (truthy (js-get result (key "done")))
        (values :undefined t)
        (values (js-get result (key "value")) nil))))

(defun iterator-close (iterator)
  "IteratorClose for a normal completion: errors of return() propagate."
  (let ((return-method (get-method iterator (key "return"))))
    (unless (eq return-method :undefined)
      (let ((result (call0 return-method iterator)))
        (unless (js-object-p result)
          (throw-type-error "Iterator result ~A is not an object" (display result)))))
    nil))

(defun iterator-close-quietly (iterator)
  "IteratorClose for a throw completion: errors of return() are dropped."
  (js-try (let ((return-method (js-get iterator (key "return"))))
            (when (callable-p return-method)
              (call0 return-method iterator))
            nil)
          (e) (declare (ignore e)) nil))

(defmacro do-iterator ((var iterable &optional site) &body body)
  "Evaluate BODY for each value of ITERABLE.  The iterator is closed when
BODY throws; BODY may also leave with (RETURN) after closing it itself, or
call (iterator-close %iterator).  SITE: see THROW-NOT-ITERABLE."
  `(multiple-value-bind (%iterator %next) (get-iterator ,iterable nil ,site)
     (loop
       (multiple-value-bind (,var %done) (iterator-step %iterator %next)
         (when %done (return nil))
         (let ((%depth *depth*)
               (%r (catch '%js-throw (progn ,@body nil))))
           (when (eq %r '%thrown)
             (let ((%e *exception*))
               (setf *depth* %depth)
               (iterator-close-quietly %iterator)
               (js-throw %e))))))))

(defun array-iteration-pristine-p (array)
  "True when iterating ARRAY with the iteration protocol would just visit
its elements in order: nobody replaced the iterator methods."
  (let ((realm *realm*))
    (and (eq (get-named array *symbol-iterator* array) (intrinsic :array-values realm))
         (eq (get-slot-value (realm-array-iterator-prototype realm) (key "next"))
             (intrinsic :array-iterator-next realm)))))

(defun iterable-to-list (iterable)
  "The values of ITERABLE as a fresh list."
  (let ((out (make-array 8 :adjustable t :fill-pointer 0)))
    (iterate-to-vector iterable out)
    (coerce out 'list)))

(defun array-to-vector (array)
  "The elements of the Array-like object ARRAY as a fresh simple vector
 (CreateListFromArrayLike)."
  (unless (js-object-p array)
    (throw-type-error "CreateListFromArrayLike called on non-object"))
  (cond
    ((and (js-array-p array) (array-dense-p array))
     (let ((n (js-array-length array)))
       (if (eql n 0) (vector) (subseq (obj-elements array) 0 n))))
    ((and (js-arguments-p array)
          (or (null (obj-elements array)) (simple-vector-p (obj-elements array))))
     ;; an arguments object: its elements, the mapped ones from the frame
     (let* ((n (length-of array))
            (e (obj-elements array))
            (map (arguments-map array))
            (env (arguments-env array))
            (v (make-array n)))
       (dotimes (i n v)
         (setf (svref v i)
               (let ((slot (and map (< i (length map)) (svref map i))))
                 (cond (slot (svref env slot))
                       ((and e (< i (length e)) (not (eq (svref e i) '%hole))) (svref e i))
                       (t (js-get array i array))))))))
    (t
     (let* ((n (length-of array))
            (v (make-array n)))
       (dotimes (i n v)
         (setf (svref v i) (js-get array i array)))))))

(defun apply-array-like (target this array)
  "Call TARGET with the elements of ARRAY. APPLY-VECTOR reads the first
four arguments and copies the rest before entering the callee, so a dense
array needs no intermediate copy, even if the callee changes it."
  (if (and (js-array-p array) (array-dense-p array))
      (let ((n (js-array-length array)))
        (if (eql n 0)
            (call0 target this)
            (apply-vector target this (obj-elements array) 0 n)))
      (apply-vector target this (array-to-vector array))))
