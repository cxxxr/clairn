;;;; Built-ins: the global object's own functions and the default console.

(defpackage :clairn/js/builtins-global
  (:use :cl :clairn.util)
  (:import-from :clairn/js/float #:+infinity+ #:+nan+)
  (:import-from :clairn/js/unicode #:utf16-to-lisp-string)
  (:import-from :clairn/js/types #:*realm* #:+attr-accessor+ #:+attr-enumerable+ #:+attr-hidden+
                #:+attr-none+ #:intrinsic #:js-array-length #:js-array-p #:js-bigint-p
                #:js-bigint-value #:js-error-p #:js-object-p #:js-string-p #:js-symbol-p #:realm
                #:realm-global)
  (:import-from :clairn/js/shapes #:make-object #:put)
  (:import-from :clairn/js/objects #:call0 #:callable-p #:js-get #:js-own-keys #:js-try
                #:key-display #:own-property)
  (:import-from :clairn/js/convert #:flat #:is-array #:to-string #:truthy)
  (:import-from :clairn/js/function #:&args #:defnative #:error-stack-string #:function-name-string
                #:throw-type-error)
  (:import-from :clairn/js/promise #:enqueue-microtask)
  (:import-from :clairn/js/realm #:define-realm-initializer)
  (:import-from :clairn/js/eval #:indirect-eval)
  (:export #:*console-output* #:inspect-value))
(in-package :clairn/js/builtins-global)

(defun inspect-value (value &optional (depth 0))
  "A Lisp string showing VALUE, as a console would."
  (flet ((str (s) (utf16-to-lisp-string s)))
    (cond ((js-string-p value)
           (if (= depth 0) (str (flat value)) (format nil "'~A'" (str (flat value)))))
          ((js-symbol-p value) (str (key-display value)))
          ((js-bigint-p value) (format nil "~Dn" (js-bigint-value value)))
          ((not (js-object-p value)) (str (to-string value)))
          ((> depth 2) (if (is-array value) "[Array]" "[Object]"))
          ((js-error-p value)
           (js-try (str (error-stack-string value)) (e) (declare (ignore e)) "[Error]"))
          ((callable-p value)
           (format nil "[Function: ~A]" (str (function-name-string value))))
          ((js-array-p value)
           (with-output-to-string (out)
             (write-string "[ " out)
             (let ((n (min (js-array-length value) 100)))
               (dotimes (i n)
                 (when (> i 0) (write-string ", " out))
                 (write-string (js-try (inspect-value (js-get value i) (1+ depth))
                                       (e) (declare (ignore e)) "<error>")
                               out))
               (when (> (js-array-length value) n) (write-string ", ..." out)))
             (write-string " ]" out)))
          (t
           (with-output-to-string (out)
             (write-string "{ " out)
             (let ((first t))
               (dolist (k (js-try (js-own-keys value) (e) (declare (ignore e)) '()))
                 (destructuring-bind (v attrs)
                     (js-try (multiple-value-list (own-property value k))
                             (e) (declare (ignore e)) (list nil nil))
                   (when (and attrs (logtest attrs +attr-enumerable+))
                     (if first (setf first nil) (write-string ", " out))
                     (write-string (str (key-display k)) out)
                     (write-string ": " out)
                     (write-string (if (logtest attrs +attr-accessor+)
                                       "[Getter/Setter]"
                                       (inspect-value v (1+ depth)))
                                   out)))))
             (write-string " }" out))))))

(defvar *console-output* nil
  "A function of two arguments (a level keyword and a Lisp string) that the
default console calls; NIL prints to *STANDARD-OUTPUT*.")

(defun console-write (level args)
  (let ((text (with-output-to-string (out)
                (let ((first t))
                  (loop for a across args
                        do (if first (setf first nil) (write-char #\Space out))
                           (write-string (inspect-value a) out))))))
    (if *console-output*
        (funcall *console-output* level text)
        (progn (write-line text) (finish-output)))
    :undefined))

(define-realm-initializer init-global (realm)
  (let ((global (realm-global realm)))
    (put global "globalThis" global +attr-hidden+)
    (put global "undefined" :undefined +attr-none+)
    (put global "NaN" +nan+ +attr-none+)
    (put global "Infinity" +infinity+ +attr-none+)
    (setf (intrinsic :eval realm)
          (defnative global "eval" 1 (this x)
            (if (eq realm *realm*)
                (indirect-eval x)
                (let ((*realm* realm)) (indirect-eval x)))))
    (defnative global "queueMicrotask" 1 (this callback)
      (unless (callable-p callback)
        (throw-type-error "The callback argument must be a function"))
      (enqueue-microtask (lambda () (call0 callback :undefined)))
      :undefined)
    (let ((console (make-object)))
      (put global "console" console)
      (dolist (name '("log" "info" "debug" "warn" "error" "trace" "dir" "table" "group"
                      "groupCollapsed"))
        (let ((level (intern (string-upcase name) :keyword)))
          (defnative console name 0 (this &args args) (console-write level args))))
      (dolist (name '("groupEnd" "time" "timeEnd" "timeLog" "count" "countReset" "clear"
                      "profile" "profileEnd" "timeStamp"))
        (defnative console name 0 (this) :undefined))
      (defnative console "assert" 0 (this condition &args args)
        (unless (truthy condition)
          (console-write :error (concatenate 'simple-vector (vector "Assertion failed:")
                                             (if (> (length args) 1) (subseq args 1) (vector)))))
        :undefined))))
