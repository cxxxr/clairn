;;;; XHTML, SVG and XML documents: read by the XML parser, shown as Chrome
;;;; shows them.

(defpackage :clairn-tests/browser/xml-documents
  (:use :cl :clairn.test)
  (:import-from :clairn/browser)
  (:import-from :clairn/browser/loader)
  (:import-from :clairn/dom)
  (:import-from :clairn/layout)
  (:import-from :clairn/net)
  (:import-from :clairn/script)
  (:import-from :clairn/util))

(in-package :clairn-tests/browser/xml-documents)

(defun xml-test-page (type text &key scripting)
  (clairn.browser:load-page (format nil "data:~A,~{~A~^%23~}" type
                                    (clairn.util:split-string text #\#))
                            :width 800 :height 600 :scripting scripting))

(deftest xhtml-document-is-read-as-xml
  ;; (scripts need the canvas of the Electron shell on clysm)
  (dolist (scripting '(nil #-(and clysm (not clysm-native)) t))
    (let* ((page (xml-test-page "application/xhtml+xml"
                                (clairn.util:concat "<html xmlns=\"http://www.w3.org/1999/xhtml\"><head><title>t</title></head>"
                                        "<body><P>upper</P><p>lower</p>"
                                        "<script>document.title = document.contentType</script></body></html>")
                                :scripting scripting))
           (document (clairn.browser:page-document page))
           (body (clairn.dom:document-body document)))
      (is-equal "application/xhtml+xml" (clairn.dom:document-content-type document))
      ;; names keep their case: <P> is not a p
      (is-equal "P" (clairn.dom:element-local-name (clairn.dom:first-element-child body)))
      (is-equal (if scripting "application/xhtml+xml" "t") (clairn.dom:document-title document)))))

(deftest svg-document-fills-the-viewport
  (let* ((page (xml-test-page "image/svg+xml"
                              (clairn.util:concat "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 10 5\">"
                                      "<title>Box</title><rect width=\"10\" height=\"5\"/></svg>")))
         (document (clairn.browser:page-document page))
         (root (clairn.dom:document-element document)))
    (is-equal :svg (clairn.dom:element-namespace root))
    (is-equal "Box" (clairn.dom:document-title document))
    (clairn.browser:layout-page page)
    (let ((box (clairn.dom:element-box root)))
      (is-equal 800 (round (clairn.layout:box-width box)))
      (is-equal 600 (round (clairn.layout:box-height box))))))

(deftest xml-document-is-shown-as-its-tree
  (let* ((page (xml-test-page "text/xml" "<?xml version=\"1.0\"?><list><item n=\"1\">a</item><item/></list>"))
         (text (clairn.dom:text-content (clairn.dom:document-body (clairn.browser:page-document page)))))
    (is (search "does not appear to have any style information" text))
    (is (search "<list>" text))
    (is (search "<item n=\"1\">a</item>" text))
    (is (search "<item/>" text)))
  ;; an error: the report, and the document up to the error
  (let* ((page (xml-test-page "application/xml" "<list><item>a</list>"))
         (root (clairn.dom:document-element (clairn.browser:page-document page))))
    (is-equal "list" (clairn.dom:element-local-name root))
    (is-equal "parsererror" (clairn.dom:element-local-name (clairn.dom:first-element-child root)))
    (is (search "Opening and ending tag mismatch: item line 1 and list"
                (clairn.dom:text-content root)))))

(deftest xml-document-in-a-frame-is-shown-as-itself
  (flet ((frame-text (type text)
           (multiple-value-list
            (clairn/browser/loader::response-document-text
             (clairn.net:make-response :status 200 :url "http://example.com/a"
                                       :headers (list (cons "content-type" type))
                                       :body (clairn.util:string-to-utf8 text))
             :frame t))))
    ;; the text, for the XML parser
    (destructuring-bind (text encoding type xml)
        (frame-text "image/svg+xml" "<svg xmlns=\"http://www.w3.org/2000/svg\"><rect/></svg>")
      (is (search "<svg" text))
      (is-equal "UTF-8" encoding)
      (is-equal "image/svg+xml" type)
      (is xml))
    ;; not as its tree
    (is (null (search "style information" (first (frame-text "text/xml" "<a><b>x</b></a>")))))))

(deftest xml-document-in-a-frame-keeps-its-xml-dom
  ;; the document of the frame is read by the XML parser: names keep their
  ;; case, <title> stays where it is, the content type is the response's
  (dolist (scripting '(nil #-(and clysm (not clysm-native)) t))
    (let* ((page (clairn.browser:load-page
                  "data:text/html,<iframe src='data:text/xml,<Note><title>t</title><Text/></Note>'></iframe>"
                  :width 800 :height 600 :scripting scripting))
           (iframe (clairn.dom:find-element (clairn.browser:page-document page)
                                            (lambda (e) (string= (clairn.dom:element-local-name e)
                                                                 "iframe")))))
      (when scripting (clairn.browser::run-page-loop page))
      (let* ((document (if scripting
                           (clairn.script:window-document
                            (getf (clairn.dom:node-plist iframe) :content-window))
                           (clairn.browser:page-document (clairn.browser::frame-page iframe))))
             (root (clairn.dom:document-element document)))
        (is-equal "text/xml" (clairn.dom:document-content-type document))
        (is-equal "Note" (clairn.dom:element-local-name root))
        (is-equal nil (clairn.dom:element-namespace root))
        (is-equal "title" (clairn.dom:element-local-name (clairn.dom:first-element-child root)))
        (is-equal "Text" (clairn.dom:element-local-name
                          (clairn.dom:node-next-sibling (clairn.dom:first-element-child root))))))))

(deftest xml-stylesheet-of-xslt-is-not-run
  ;; As Chrome, which no longer runs XSLT: a document whose only style
  ;; sheet is an XSLT one (or one of an unknown type) is shown as its tree,
  ;; under a header that says that it uses XSLT; one with a sheet of the CSS
  ;; type is shown as itself, even when that sheet is malformed or an
  ;; alternate, or comes after the document element.  A sheet inside the
  ;; document element is not one.
  (flet ((view (prolog &optional (epilog "") (root "<r><n>3</n></r>"))
           (let ((text (clairn.dom:text-content
                        (clairn.browser:page-document
                         (xml-test-page "text/xml" (clairn.util:concat
                                                    "<?xml version=\"1.0\"?>" prolog
                                                    root epilog))))))
             (cond ((search "It uses XSLT, which the browser does not support" text) :xslt)
                   ((search "does not appear to have any style information" text) :tree)))))
    (is-equal :xslt (view "<?xml-stylesheet type=\"text/xsl\" href=\"data:text/xsl,x\"?>"))
    (is-equal :xslt (view "<?xml-stylesheet type=\"text/foo\" href=\"x.css\"?>"))
    (is-equal :xslt (view "<?xml-stylesheet type=\"TEXT/CSS\" href=\"x.css\"?>"))
    (is-equal :tree (view "" "" "<r><?xml-stylesheet type=\"text/xsl\" href=\"a\"?></r>"))
    (is-equal nil (view "<?xml-stylesheet href=\"x.css\" alternate=\"yes\"?>"))
    (is-equal nil (view "<?xml-stylesheet garbage?>"))
    (is-equal nil (view "" "<?xml-stylesheet href=\"x.css\"?>"))))

(deftest xml-stylesheet-pseudo-attributes-are-read
  (is-equal '(("type" . "text/css") ("href" . "a&b.css") ("title" . "x<y"))
            (clairn/browser/loader::xml-stylesheet-pseudo-attributes
             " type=\"text/css\"  href='a&amp;b.css' title=\"x&#60;y\""))
  (is-equal nil (clairn/browser/loader::xml-stylesheet-pseudo-attributes "href=a.css")))

(deftest xml-stylesheet-of-css-styles-the-document
  ;; (the sheets are data: URLs; an alternate sheet and one for print do
  ;; not apply)
  (dolist (scripting '(nil #-(and clysm (not clysm-native)) t))
    (let* ((page (xml-test-page
                  "text/xml"
                  (clairn.util:concat
                   "<?xml version=\"1.0\"?>"
                   "<?xml-stylesheet type=\"text/css\" href=\"data:text/css,r{display:block}b{display:block;height:50px}\"?>"
                   "<?xml-stylesheet href=\"data:text/css,b{height:7px}\" alternate=\"yes\" title=\"t\"?>"
                   "<?xml-stylesheet href=\"data:text/css,b{height:9px}\" media=\"print\"?>"
                   "<?xml-stylesheet type=\"text/plain\" href=\"data:text/css,b{height:11px}\"?>"
                   "<r><b/><b/></r>")
                  :scripting scripting))
           (root (clairn.dom:document-element (clairn.browser:page-document page))))
      (clairn.browser:layout-page page)
      (is-equal 50 (round (clairn.layout:box-height
                           (clairn.dom:element-box (clairn.dom:first-element-child root)))))
      (is-equal 100 (round (clairn.layout:box-height (clairn.dom:element-box root)))))))
