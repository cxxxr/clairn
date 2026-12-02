;;;; Run a program of clysm's ui drawn by Clairn on SBCL (scripts/ui-sbcl):
;;;; the same as scripts/ui-build makes natively, without its build — a
;;;; measurement or a look in seconds (and sb-sprof).  clysm's ui is written
;;;; for clysm: its MOP and its Gray streams are SBCL's here.

(load (merge-pathnames "sbcl-load.lisp" *load-truename*))
;; (CLYSM_UI: another directory of clysm's ui, as a branch's)
(push (let ((dir (sb-ext:posix-getenv "CLYSM_UI")))
        (if (and dir (plusp (length dir)))
            (pathname (if (char= (char dir (1- (length dir))) #\/) dir (concatenate 'string dir "/")))
            (merge-pathnames "src/clysm/ui/" (user-homedir-pathname))))
      asdf:*central-registry*)
(sb-ext:without-package-locks
  (unless (find-package "CLYSM-MOP")
    (rename-package "SB-MOP" "SB-MOP" (list* "CLYSM-MOP" (package-nicknames "SB-MOP"))))
  (unless (find-package "GRAY")
    (rename-package "SB-GRAY" "SB-GRAY" (list* "GRAY" (package-nicknames "SB-GRAY")))))
(handler-bind ((warning #'muffle-warning))
  (let ((*standard-output* (make-broadcast-stream)))
    (ql:quickload "clairn/ui-backend" :silent t)))
