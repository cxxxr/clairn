;;;; The HTML parser: tokenizer and tree construction (WHATWG HTML Standard),
;;;; and the XML parser.  The entry of src/html/, which re-exports the names
;;;; the other parts use.  The nickname clairn.html is the name the callers
;;;; have used.

(defpackage :clairn/html
  (:nicknames :clairn.html)
  (:use)
  (:import-from :clairn/html/parser
                #:parser #:insert-input #:parser-pause #:parser-write-mark #:parser-document #:parser-scripting #:parser-script-hook
                #:parser-last-start-tag #:parser-handler
                #:token #:token-type #:token-name #:token-attributes #:token-self-closing
                #:token-data #:token-start #:token-end #:token-text
                #:token-public-id #:token-system-id #:token-force-quirks)
  (:import-from :clairn/html/tokenizer
                #:make-tokenizer #:run-tokenizer #:tokenizer-state #:lookup-entity)
  (:import-from :clairn/html/tree
                #:parse-html #:parse-html-fragment #:make-parser #:make-fragment-parser #:run-parser
                #:run-parser-partly #:parse-written-input)
  (:import-from :clairn/html/xml
                #:parse-xml #:insert-xml-error-report #:xml-error-messages #:xml-declared-encoding)
  (:export
   ;; parsing
   #:parse-html #:parse-html-fragment
   ;; XML
   #:parse-xml #:insert-xml-error-report #:xml-error-messages #:xml-declared-encoding
   ;; the parser object, for callers that drive it themselves (scripts)
   #:parser #:make-parser #:make-fragment-parser #:run-parser #:insert-input
   #:run-parser-partly #:parse-written-input #:parser-pause #:parser-write-mark
   #:parser-document #:parser-scripting #:parser-script-hook
   ;; the tokenizer alone
   #:make-tokenizer #:run-tokenizer #:tokenizer-state
   #:parser-last-start-tag #:parser-handler
   #:token #:token-type #:token-name #:token-attributes #:token-self-closing
   #:token-data #:token-start #:token-end #:token-text
   #:token-public-id #:token-system-id #:token-force-quirks
   ;; named character references
   #:lookup-entity))
