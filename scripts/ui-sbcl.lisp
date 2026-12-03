;;;; Run a program of Stele's framework drawn by Clairn on SBCL (scripts/ui-sbcl):
;;;; the same as scripts/ui-build makes natively, without its build — a
;;;; measurement or a look in seconds (and sb-sprof).

(load (merge-pathnames "sbcl-load.lisp" *load-truename*))
(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream)))
    (ql:quickload "clairn/stele" :silent t)))
