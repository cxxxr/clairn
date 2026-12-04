;;;; The core of promises and the queue of microtasks.  (The Promise
;;;; constructor and its methods are in builtins-promise.lisp.)

(defpackage :clairn/js/promise
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:*realm* #:+no-slots+ #:js-object-p #:js-promise-p #:key
                #:make-js-promise #:promise-fulfill-reactions #:promise-handled
                #:promise-reject-reactions #:promise-result #:promise-state #:realm #:realm-hooks
                #:realm-microtasks-head #:realm-microtasks-tail #:realm-promise-constructor
                #:realm-promise-prototype)
  (:import-from :clairn/js/shapes #:root-shape)
  (:import-from :clairn/js/objects #:call1 #:call2 #:callable-p #:js-get #:js-try)
  (:import-from :clairn/js/function #:call-in-realm #:make-js-error-of #:make-native-function
                #:native)
  (:export #:enqueue-microtask #:make-resolving-functions #:new-promise #:promise-resolve-value
           #:promise-then-native #:reject-promise #:resolve-promise #:run-microtasks))
(in-package :clairn/js/promise)

;;; ---- microtasks

(defun enqueue-microtask (thunk &optional (realm *realm*))
  "Queue the Lisp function THUNK (no arguments) as a microtask.  A realm
with the hook :microtask-realm (another realm) queues it there (the frames
of a page share the queue of its top realm; a removed frame queues in the
realm of the page); the job then runs in its own realm all the same."
  (let ((origin realm))
    (loop repeat 8
          for next = (getf (realm-hooks realm) :microtask-realm)
          while next do (setf realm next))
    (unless (eq realm origin)
      (let ((job thunk))
        (declare (function job))
        (setf thunk (lambda ()
                      (if (eq *realm* origin)
                          (funcall job)
                          (call-in-realm origin job)))))))
  (let ((cell (list thunk)))
    (if (realm-microtasks-tail realm)
        (setf (cdr (realm-microtasks-tail realm)) cell)
        (setf (realm-microtasks-head realm) cell))
    (setf (realm-microtasks-tail realm) cell)
    nil))

(defun run-microtasks (&optional (realm *realm*))
  "Run the microtasks of REALM until none is left.  Returns their number."
  (let ((count 0))
    (loop
      (let ((cell (realm-microtasks-head realm)))
        (when (null cell) (return count))
        (setf (realm-microtasks-head realm) (cdr cell))
        (when (null (cdr cell)) (setf (realm-microtasks-tail realm) nil))
        (incf count)
        (js-try (funcall (the function (car cell)))
                (e)
                (let ((hook (getf (realm-hooks realm) :uncaught-exception)))
                  (when hook (funcall hook e))))))))

;;; ---- promises

(defun new-promise (&optional (proto (realm-promise-prototype *realm*)))
  (make-js-promise :shape (root-shape proto) :slots +no-slots+))

(defun promise-rejection-tracker (promise operation)
  (let ((hook (getf (realm-hooks *realm*) :promise-rejection)))
    (when hook (funcall hook promise operation))))

(defun settle-promise (promise state value)
  (let ((reactions (if (eq state :fulfilled)
                       (promise-fulfill-reactions promise)
                       (promise-reject-reactions promise))))
    (setf (promise-state promise) state
          (promise-result promise) value
          (promise-fulfill-reactions promise) nil
          (promise-reject-reactions promise) nil)
    (when (and (eq state :rejected) (not (promise-handled promise)))
      (promise-rejection-tracker promise :reject))
    (dolist (reaction (reverse reactions))
      (let ((f reaction))
        (enqueue-microtask (lambda () (funcall (the function f) value)))))
    promise))

(defun fulfill-promise (promise value)
  (when (eq (promise-state promise) :pending)
    (settle-promise promise :fulfilled value)))

(defun reject-promise (promise reason)
  (when (eq (promise-state promise) :pending)
    (settle-promise promise :rejected reason)))

(defun resolve-promise (promise resolution)
  "What the resolve function of PROMISE does with RESOLUTION."
  (cond ((not (eq (promise-state promise) :pending)) nil)
        ((eq resolution promise)
         (reject-promise promise (make-js-error-of :type-error
                                                   "Chaining cycle detected for promise")))
        ((not (js-object-p resolution)) (fulfill-promise promise resolution))
        (t
         (let ((then (js-try (js-get resolution (key "then"))
                             (e)
                             (progn (reject-promise promise e)
                                    (return-from resolve-promise nil)))))
           (if (not (callable-p then))
               (fulfill-promise promise resolution)
               ;; the promise stays pending; a job calls then
               (let ((realm *realm*))
                 (enqueue-microtask
                  (lambda ()
                    (multiple-value-bind (resolve reject) (make-resolving-functions promise)
                      (js-try (call2 then resolution resolve reject)
                              (e) (call1 reject :undefined e))))
                  realm)))))))

(defun make-resolving-functions (promise)
  "Two function objects: the resolve and reject functions of PROMISE."
  (let ((already nil))
    (values
     (make-native-function "" 1 (native (this value)
                                  (unless already
                                    (setf already t)
                                    (resolve-promise promise value))
                                  :undefined))
     (make-native-function "" 1 (native (this reason)
                                  (unless already
                                    (setf already t)
                                    (reject-promise promise reason))
                                  :undefined)))))

(defun promise-then-native (promise on-fulfilled on-rejected)
  "PerformPromiseThen with Lisp functions of one argument as reactions."
  (ecase (promise-state promise)
    (:pending
     (push on-fulfilled (promise-fulfill-reactions promise))
     (push on-rejected (promise-reject-reactions promise)))
    (:fulfilled
     (let ((value (promise-result promise)))
       (enqueue-microtask (lambda () (funcall (the function on-fulfilled) value)))))
    (:rejected
     (let ((reason (promise-result promise)))
       (unless (promise-handled promise)
         (promise-rejection-tracker promise :handle))
       (enqueue-microtask (lambda () (funcall (the function on-rejected) reason))))))
  (setf (promise-handled promise) t)
  nil)

(defun promise-resolve-value (value)
  "PromiseResolve(%Promise%, value): VALUE itself when it is a promise made
by the intrinsic constructor, otherwise a new promise resolved with it."
  (if (and (js-promise-p value)
           (eq (js-get value (key "constructor")) (realm-promise-constructor *realm*)))
      value
      (let ((p (new-promise)))
        (resolve-promise p value)
        p)))
