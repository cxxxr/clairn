;;;; The HTML parser: tokenizer and tree construction (WHATWG HTML Standard).

(defpackage :clairn.html
  (:use :cl :clairn.util :clairn.dom)
  (:export #:parse-html #:parse-html-fragment))
