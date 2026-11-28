;;;; Temporary definitions of functions that later files replace.

(in-package :clairn.js)

(defun typed-array-get (array index) (declare (ignore array index)) :undefined)
(defun typed-array-set (array index value) (declare (ignore array index)) value)
(defun typed-array-length-or-throw (array) (declare (ignore array)) 0)
(defun make-regexp-from-literal (pattern flags compiled)
  (declare (ignore pattern flags compiled))
  (throw-type-error "RegExp is not available"))
(defun resolve-import-var (var) (declare (ignore var)) (error "modules are not available"))
(defun compile-import-call (node) (declare (ignore node)) (error "modules are not available"))
(defun compile-import-meta (node) (declare (ignore node)) (error "modules are not available"))
