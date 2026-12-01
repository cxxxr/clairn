;;; Load Clairn into SBCL:  sbcl --script-ish; see scripts/clairn-sbcl
(load "~/quicklisp/setup.lisp")
;; macOS: the OpenSSL of Homebrew.  Without it cl+ssl may load the system's
;; libraries (LibreSSL), which have no ASN1_STRING_data: every HTTPS fetch
;; failed with "The alien function "ASN1_STRING_data" is undefined".
#+darwin
(let ((dir (find-if (lambda (dir) (probe-file (concatenate 'string dir "libssl.3.dylib")))
                    '("/opt/homebrew/opt/openssl@3/lib/" "/usr/local/opt/openssl@3/lib/"))))
  (when dir
    (let ((*standard-output* (make-broadcast-stream)))
      (ql:quickload "cl+ssl/config" :silent t))
    (eval (list (find-symbol "DEFINE-LIBSSL-PATH" "CL+SSL/CONFIG")
                (concatenate 'string dir "libssl.3.dylib")))
    (eval (list (find-symbol "DEFINE-LIBCRYPTO-PATH" "CL+SSL/CONFIG")
                (concatenate 'string dir "libcrypto.3.dylib")))))
(push (truename (merge-pathnames "../" (directory-namestring *load-truename*)))
      asdf:*central-registry*)
(let ((*standard-output* (make-broadcast-stream)))
  (ql:quickload "clairn/core" :silent t))
