;;;; What differs between hosts.  Each function here is defined once for SBCL
;;;; (sbcl.lisp: native libraries) and once for clysm (clysm.lisp: the
;;;; JavaScript host).  The rest of Clairn calls only these.

(defpackage :clairn.platform
  (:use :cl :clairn.util)
  (:export #:exchange #:run-main #:exit #:getenv #:command-line-arguments
           #:read-file-octets #:write-file-octets #:current-time-ms #:pmap
           #:network-error #:network-error-message))

(in-package :clairn.platform)

(define-condition network-error (error)
  ((message :initarg :message :reader network-error-message))
  (:report (lambda (c stream)
             (format stream "Network error: ~A" (network-error-message c)))))
