;;;; Clairn: a web browser written from scratch in Common Lisp.
;;;; The core runs on both clysm and SBCL; src/platform/ holds what differs.

(defsystem "clairn"
  :description "A web browser written from scratch in Common Lisp"
  :license "MIT"
  :depends-on ("chipz"
               (:feature :sbcl "cl+ssl")
               (:feature :sbcl "sb-bsd-sockets"))
  :pathname "src/"
  :serial t
  :components ((:file "util")
               (:file "test")
               (:file "url")
               (:file "json")
               (:module "encoding"
                :serial t
                :components ((:file "package")
                             (:file "tables")
                             (:file "labels")
                             (:file "decode")))
               (:module "platform"
                :serial t
                :components ((:file "package")
                             (:file "sbcl" :if-feature :sbcl)
                             (:file "clysm" :if-feature :clysm)))
               (:module "net"
                :serial t
                :components ((:file "http")
                             (:file "fetch")))
               (:file "main")))

(defsystem "clairn/tests"
  :depends-on ("clairn")
  :pathname "tests/"
  :serial t
  :components ((:file "url")
               (:file "encoding")
               (:file "http")))
