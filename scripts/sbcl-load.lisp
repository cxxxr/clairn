;;; Load Clairn into SBCL:  sbcl --script-ish; see scripts/clairn-sbcl
(load "~/quicklisp/setup.lisp")
(push (truename (merge-pathnames "../" (directory-namestring *load-truename*)))
      asdf:*central-registry*)
(let ((*standard-output* (make-broadcast-stream)))
  (ql:quickload "clairn/core" :silent t))
