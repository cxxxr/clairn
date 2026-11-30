;;;; The HTML parser: tokenizer and tree construction (WHATWG HTML Standard).

(defpackage :clairn.html
  (:use :cl :clairn.util :clairn.dom)
  (:export
   ;; parsing
   #:parse-html #:parse-html-fragment
   ;; XML
   #:parse-xml #:insert-xml-error-report #:xml-error-messages #:xml-declared-encoding
   ;; the parser object, for callers that drive it themselves (scripts)
   #:parser #:make-parser #:make-fragment-parser #:run-parser #:insert-input
   #:parser-document #:parser-scripting #:parser-script-hook
   ;; the tokenizer alone
   #:make-tokenizer #:run-tokenizer #:tokenizer-state
   #:parser-last-start-tag #:parser-handler
   #:token #:token-type #:token-name #:token-attributes #:token-self-closing
   #:token-data #:token-start #:token-end #:token-text
   #:token-public-id #:token-system-id #:token-force-quirks
   ;; named character references
   #:lookup-entity))
