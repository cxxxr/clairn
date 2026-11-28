;;;; Loading a page: fetch the document, parse it, fetch its style sheets
;;;; and compute styles.

(defpackage :clairn.browser
  (:use :cl :clairn.util)
  (:export #:page #:page-p #:page-url #:page-document #:page-engine #:page-response
           #:page-encoding #:page-width #:page-height #:page-scripting #:page-data
           #:load-page #:load-page-from-string #:document-base-url #:resolve-url
           #:fetch-resource #:clear-resource-cache #:restyle-page #:collect-stylesheets
           #:*log-fetches*))

(in-package :clairn.browser)

(defstruct page
  url                        ; the URL of the document (after redirects)
  document
  engine                     ; the clairn.css style engine
  response
  encoding
  (width 1280)
  (height 720)
  (scripting nil)
  (data nil))                ; a plist for other modules

(defvar *log-fetches* nil "When true, each fetched URL is written to *error-output*.")

;;; ---- resources

(defvar *resource-cache* (make-hash-table :test 'equal)
  "URL string -> response, for the GET requests of this session.")

(defun clear-resource-cache () (clrhash *resource-cache*))

(defun fetch-resource (url &key referrer)
  "The response for URL (a string or URL), from the cache when there.
NIL when the request fails."
  (let* ((url (if (stringp url) (clairn.url:parse-url url) url))
         (key (and url (clairn.url:url-string url :fragment nil))))
    (and url
         (or (gethash key *resource-cache*)
             (let ((response
                     (handler-case
                         (progn
                           (when *log-fetches*
                             (format *error-output* "~&; fetch ~A~%" key))
                           (clairn.net:fetch url :referrer referrer))
                       (error (e)
                         (when *log-fetches*
                           (format *error-output* "~&; fetch failed ~A: ~A~%" key e))
                         nil))))
               (when (and response (< (clairn.net:response-status response) 400))
                 (setf (gethash key *resource-cache*) response))
               response)))))

(defun document-base-url (document)
  "The URL that relative URLs in DOCUMENT are resolved against."
  (let ((base (clairn.dom:find-element
               document
               (lambda (e) (and (string= (clairn.dom:element-local-name e) "base")
                                (clairn.dom:get-attribute e "href"))))))
    (or (and base
             (clairn.url:parse-url (clairn.dom:get-attribute base "href")
                                   (clairn.dom:document-url document)))
        (clairn.dom:document-url document))))

(defun resolve-url (document string)
  "STRING resolved against DOCUMENT's base URL: a URL, or NIL."
  (clairn.url:parse-url (strip-ascii-whitespace string) (document-base-url document)))

;;; ---- style sheets

(defun css-charset-rule (octets)
  "The encoding named by an @charset rule at the very start of OCTETS."
  (let ((prefix (map 'vector #'char-code "@charset \"")))
    (and (> (length octets) (length prefix))
         (dotimes (i (length prefix) t)
           (unless (= (aref octets i) (aref prefix i)) (return nil)))
         (let ((end (position 34 octets :start (length prefix)
                                        :end (min (length octets) 200))))
           (and end
                (clairn.encoding:get-encoding
                 (octets-to-latin1 octets :start (length prefix) :end end)))))))

(defun decode-css (response fallback)
  (let ((body (clairn.net:response-body response)))
    (multiple-value-bind (bom length) (clairn.encoding:sniff-bom body)
      (let ((encoding (or bom
                          (clairn.encoding:get-encoding
                           (clairn.net:content-type-charset
                            (clairn.net:response-header response "content-type")))
                          (css-charset-rule body)
                          fallback
                          "UTF-8")))
        (clairn.encoding:decode body encoding :start (if bom length 0))))))

(defun stylesheet-link-p (element)
  (and (string= (clairn.dom:element-local-name element) "link")
       (eq (clairn.dom:element-namespace element) :html)
       (let ((rel (clairn.dom:get-attribute element "rel")))
         (and rel
              (let ((tokens (mapcar #'ascii-downcase (split-ascii-whitespace rel))))
                (and (member "stylesheet" tokens :test #'string=)
                     (not (member "alternate" tokens :test #'string=))))))
       (clairn.dom:get-attribute element "href")
       (not (clairn.dom:has-attribute element "disabled"))))

(defun style-element-p (element)
  (and (string= (clairn.dom:element-local-name element) "style")
       (eq (clairn.dom:element-namespace element) :html)
       (let ((type (clairn.dom:get-attribute element "type")))
         (or (null type) (string= type "") (ascii-equal (strip-ascii-whitespace type) "text/css")))))

(defun media-attribute (element)
  (let ((media (clairn.dom:get-attribute element "media")))
    (and media (clairn.css:component-values-from-string media))))

(defun load-imports (sheet encoding depth)
  "Fetch the style sheets that SHEET imports and put their rules in the
@import rules."
  (when (< depth 6)
    (let* ((imports (clairn.css:stylesheet-import-rules sheet))
           (base (clairn.css:stylesheet-url sheet))
           (loaded
             (clairn.platform:pmap
              (lambda (import)
                (let* ((url (clairn.url:parse-url (cdr import) base))
                       (response (and url (fetch-resource url))))
                  (and response
                       (< (clairn.net:response-status response) 400)
                       (let* ((clairn.css:*base-url* url)
                              (imported (clairn.css:parse-stylesheet
                                         (decode-css response encoding) :url url)))
                         imported))))
              imports)))
      (loop for import in imports
            for imported in loaded
            do (when imported
                 (load-imports imported encoding (1+ depth))
                 (setf (clairn.css:at-rule-rules (car import))
                       (clairn.css:stylesheet-rules imported)))))))

(defun collect-stylesheets (document)
  "The author style sheets of DOCUMENT, in tree order.  Linked sheets are
fetched (several at a time)."
  (let* ((base (document-base-url document))
         (encoding (clairn.dom:document-encoding document))
         (owners (clairn.dom:find-elements
                  document
                  (lambda (e) (or (stylesheet-link-p e) (style-element-p e)))))
         (links (remove-if-not #'stylesheet-link-p owners))
         (responses (make-hash-table :test 'eq)))
    (loop for link in links
          for response in (clairn.platform:pmap
                           (lambda (link)
                             (let ((url (clairn.url:parse-url
                                         (strip-ascii-whitespace
                                          (clairn.dom:get-attribute link "href"))
                                         base)))
                               (and url (fetch-resource url))))
                           links)
          do (setf (gethash link responses) response))
    (let ((sheets '()))
      (dolist (owner owners)
        (let ((sheet
                (cond
                  ((style-element-p owner)
                   (let ((clairn.css:*base-url* base))
                     (clairn.css:parse-stylesheet (clairn.dom:text-content owner)
                                                  :url base :owner owner
                                                  :media (media-attribute owner))))
                  (t
                   (let ((response (gethash owner responses)))
                     (and response
                          (< (clairn.net:response-status response) 400)
                          (let* ((url (clairn.net:response-url response))
                                 (clairn.css:*base-url* url))
                            (clairn.css:parse-stylesheet
                             (decode-css response
                                         (or (clairn.encoding:get-encoding
                                              (clairn.dom:get-attribute owner "charset"))
                                             encoding))
                             :url url :owner owner
                             :media (media-attribute owner)))))))))
          (when sheet
            (load-imports sheet encoding 0)
            (push sheet sheets))))
      (nreverse sheets))))

;;; ---- pages

(defun restyle-page (page)
  "Compute the styles of PAGE's document again."
  (clairn.css:style-document (page-engine page))
  page)

(defun finish-page (page)
  (let* ((document (page-document page))
         (sheets (collect-stylesheets document)))
    (setf (page-engine page)
          (clairn.css:make-style-engine document :author-sheets sheets
                                                 :width (page-width page)
                                                 :height (page-height page)
                                                 :scripting (page-scripting page)))
    (restyle-page page)))

(defun load-page-from-string (html &key (url "about:blank") (width 1280) (height 720)
                                     scripting)
  "A page for the HTML text (style sheets it links to are fetched)."
  (let* ((url (if (stringp url) (clairn.url:parse-url url) url))
         (document (clairn.html:parse-html html :url url :scripting scripting))
         (page (make-page :url url :document document :width width :height height
                          :scripting scripting :encoding "UTF-8")))
    (setf (clairn.dom:document-url document) url)
    (finish-page page)))

(defun load-page (url &key (width 1280) (height 720) scripting)
  "Fetch URL and make a PAGE of it: the document parsed and styled."
  (let* ((response (clairn.net:fetch url))
         (final (clairn.net:response-url response)))
    (multiple-value-bind (text encoding) (clairn.net:decode-document response)
      (let* ((document (clairn.html:parse-html text :url final :scripting scripting
                                                    :encoding encoding))
             (page (make-page :url final :document document :response response
                              :encoding encoding :width width :height height
                              :scripting scripting)))
        (setf (clairn.dom:document-url document) final
              (clairn.dom:document-encoding document) encoding)
        (finish-page page)))))
