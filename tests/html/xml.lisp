;;;; The XML parser.

(defpackage :clairn-tests/html/xml
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/dom #:attr-local-name #:attr-namespace #:cdata-section-p #:children
                           #:comment-p #:doctype-name #:doctype-p #:document-body
                           #:document-content-type #:document-element #:document-title #:element
                           #:element-local-name #:element-namespace #:element-prefix
                           #:element-template-content #:find-attr #:first-element-child
                           #:get-attribute #:html-element-p #:last-element-child
                           #:next-element-sibling #:node-first-child #:processing-instruction-p
                           #:processing-instruction-target #:text #:text-content #:text-data)
  (:import-from :clairn/html #:insert-xml-error-report #:parse-xml #:parser #:xml-declared-encoding))

(in-package :clairn-tests/html/xml)

(deftest xml-parser-tree
  (multiple-value-bind (doc errors)
      (parse-xml (concat "<?xml version=\"1.0\"?>" (string #\Return) (string #\Newline)
                         "<!DOCTYPE r [<!ENTITY who \"w&#111;rld\">]>"
                         "<r xmlns=\"urn:a\" xmlns:s=\"http://www.w3.org/2000/svg\" "
                         "xmlns:x=\"http://www.w3.org/1999/xlink\" a=\"1&lt;2\">"
                         "<?pi data?><!--c--><s:svg x:href=\"#i\"/>hi &who; &#x41;"
                         "<![CDATA[<b>]]><Q/></r>"))
    (is (null errors))
    (let ((root (document-element doc)))
      (is-equal "r" (element-local-name root))
      (is-equal "urn:a" (element-namespace root))
      (is-equal "1<2" (get-attribute root "a"))
      (is (doctype-p (node-first-child doc)))
      (is-equal "r" (doctype-name (node-first-child doc)))
      (let ((kids (children root)))
        (is-equal 6 (length kids))
        (is (processing-instruction-p (first kids)))
        (is-equal "pi" (processing-instruction-target (first kids)))
        (is (comment-p (second kids)))
        (let ((svg (third kids)))
          (is-equal "svg" (element-local-name svg))
          (is-equal :svg (element-namespace svg))
          (is-equal "s" (element-prefix svg))
          (let ((a (find-attr svg "x:href")))
            (is-equal :xlink (attr-namespace a))
            (is-equal "href" (attr-local-name a))))
        (is-equal "hi world A" (text-data (fourth kids)))
        (is (cdata-section-p (fifth kids)))
        (is-equal "<b>" (text-data (fifth kids)))
        ;; names keep their case
        (is-equal "Q" (element-local-name (sixth kids)))))))

(deftest xml-parser-xhtml
  (let ((doc (parse-xml (concat "<!DOCTYPE html PUBLIC \"-//W3C//DTD XHTML 1.0 Strict//EN\" "
                                "\"http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd\">"
                                "<html xmlns=\"http://www.w3.org/1999/xhtml\"><head><title>T</title>"
                                "</head><body><p>a&nbsp;b</p><template><i>x</i></template></body></html>")
                        :content-type "application/xhtml+xml")))
    (is-equal "T" (document-title doc))
    (is (html-element-p (document-body doc)))
    (is-equal "application/xhtml+xml" (document-content-type doc))
    (let ((p (first-element-child (document-body doc))))
      (is-equal (format nil "a~Cb" (code-char 160)) (text-content p))
      (let ((template (next-element-sibling p)))
        (is (null (node-first-child template)))
        (is-equal "i" (element-local-name
                       (node-first-child (element-template-content template))))))))

(deftest xml-parser-errors
  (flet ((first-error (text)
           (third (first (nth-value 1 (parse-xml text))))))
    (is-equal "Opening and ending tag mismatch: b line 1 and a" (first-error "<a><b></a>"))
    (is-equal "Premature end of data in tag a line 1" (first-error "<a>"))
    (is-equal "Extra content at the end of the document" (first-error "<a/><b/>"))
    (is-equal "Document is empty" (first-error ""))
    (is-equal "Entity 'nbsp' not defined" (first-error "<a>&nbsp;</a>"))
    (is-equal "Specification mandates value for attribute b" (first-error "<a b></a>"))
    (is-equal "Start tag expected, '<' not found" (first-error "hello")))
  ;; the parsing stops at the error: what came before stays
  (multiple-value-bind (doc errors) (parse-xml (format nil "<a>~%<b>x</b><c></a>"))
    (is-equal '((2 16 "Opening and ending tag mismatch: c line 2 and a")) errors)
    (let ((report (insert-xml-error-report doc errors)))
      (is (eq report (node-first-child (document-element doc))))
      (is-equal "parsererror" (element-local-name report))
      (is (search "error on line 2 at column 16" (text-content report)))
      (is-equal "x" (text-content (next-element-sibling report)))))
  ;; an SVG document element goes in an XHTML body
  (multiple-value-bind (doc errors)
      (parse-xml "<svg xmlns=\"http://www.w3.org/2000/svg\"><rect></svg>")
    (insert-xml-error-report doc errors)
    (is-equal "html" (element-local-name (document-element doc)))
    (is-equal :svg (element-namespace (last-element-child (document-body doc))))))

(deftest xml-script-hook
  (let ((seen '()))
    (parse-xml (concat "<html xmlns=\"http://www.w3.org/1999/xhtml\"><body>"
                       "<script>1</script><svg xmlns=\"http://www.w3.org/2000/svg\">"
                       "<script>2</script></svg><script xmlns=\"\">3</script></body></html>")
               :script-hook (lambda (element parser)
                              (declare (ignore parser))
                              (push (text-content element) seen)))
    (is-equal '("1" "2") (reverse seen))))

(deftest xml-declared-encoding-name
  (is-equal "Shift_JIS" (xml-declared-encoding
                         (string-to-utf8 "<?xml version=\"1.0\" encoding=\"Shift_JIS\"?><a/>")))
  (is (null (xml-declared-encoding (string-to-utf8 "<a/>")))))
