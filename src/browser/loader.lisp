;;;; Loading a page: fetch the document, parse it, fetch its style sheets
;;;; and compute styles.

(defpackage :clairn/browser/loader
  (:use :cl :clairn/util)
  (:import-from :clairn/css)
  (:import-from :clairn/dom)
  (:import-from :clairn/encoding)
  (:import-from :clairn/html)
  (:import-from :clairn/layout)
  (:import-from :clairn/layout/block)
  (:import-from :clairn/net)
  (:import-from :clairn/net/fetch)
  (:import-from :clairn/paint)
  (:import-from :clairn/platform)
  (:import-from :clairn/script)
  (:import-from :clairn/stages)
  (:import-from :clairn/url)
  (:export #:*base-url-cache* #:*document-referrer* #:*image-cache* #:*log-fetches* #:*page-context*
           #:*svg-css-engine* #:*svg-root-box* #:*trace-partial-layout* #:*verify-reused-paint*
           #:cached-image #:clear-resource-cache #:collect-stylesheets #:controlled-response
           #:cors-request-mode #:document-base-url #:document-site-for-cookies #:download-response
           #:download-response-filename #:download-response-response #:element-image-items
           #:no-content-response
           #:element-image-url #:fetch-image #:fetch-image-resource #:fetch-resource #:finish-page
           #:layout-page #:load-images #:load-page #:load-page-from-string #:make-page
           #:note-client-window #:note-scroll-anchor #:page #:page-boxes #:page-data
           #:page-display-list #:page-document #:page-encoding #:page-engine #:page-flushing
           #:page-height #:page-hooks #:page-image #:page-layout-dirty #:page-loop #:page-p
           #:page-paint-dirty #:page-response #:page-scripting #:page-scroll-x #:page-scroll-y
           #:page-sheets-dirty #:page-style-dirty #:page-url #:page-width #:page-window #:paint-page
           #:refresh-scroll-states #:resolve-url #:response-document-text #:response-mime-type
           #:restyle-page #:save-download #:svg-element-image #:svg-file-target #:svg-image-at-scale
           #:timeline-progress #:with-cv-selection #:xml-response-text)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; scripting.lisp, native.lisp, fonts.lisp, media.lisp, svg-text.lisp, svg-image.lisp
  ;; (which import them from here).
  (:export #:*viewport-for-images* #:add-svg-file-images #:add-svg-file-text
           #:draw-svg-image-element #:draw-svg-images #:draw-svg-text-placement
           #:element-image-source #:ensure-animation-hook #:expand-svg-file #:frame-page-laid-out
           #:install-native-hook #:load-page-with-scripts #:load-static-frames #:load-web-fonts
           #:note-scroll-timelines #:page-flush #:restore-scriptless-form-state
           #:schedule-animation-tick #:svg-css-mask #:svg-file-viewports-image #:svg-has-image-p
           #:svg-file-document #:svg-file-proportions #:svg-image-href #:svg-image-url #:svg-markup #:svg-multiply #:svg-octets-search #:svg-scale-clip
           #:svg-segments-affordable-p #:svg-segments-image))
(in-package :clairn/browser/loader)

(defstruct page
  url                        ; the URL of the document (after redirects)
  document
  engine                     ; the clairn/css style engine
  response
  encoding
  (width 1280)
  (height 720)
  (scripting nil)
  (data nil)                 ; a plist for other modules
  ;; -- scripting
  (window nil)               ; the clairn/script window, when scripts run
  (loop nil)                 ; its event loop
  (sheets-dirty nil)         ; the set of style sheets changed
  (style-dirty nil)          ; styles must be computed again
  (layout-dirty nil)         ; layout must be done again
  (paint-dirty nil)          ; the display list is stale
  (flushing nil)
  (scroll-x 0d0)             ; the scroll position, for scripts (the window keeps it up to date)
  (scroll-y 0d0)
  (hooks '()))               ; a plist of functions of the window controller:
                             ; :navigate :scroll-to :history-push :history-go
                             ; :history-length :title-changed :redraw

(defvar *log-fetches* nil "When true, each fetched URL is written to *error-output*.")

(defvar *plain-user-agent* clairn/net:*user-agent*
  "The User-Agent header for pages whose scripts do not run.")

(defvar *script-user-agent* (clairn/script:host-user-agent (clairn/script:make-host))
  "The User-Agent header for pages whose scripts run: what navigator.userAgent says.")

;;; ---- resources

(defvar *resource-cache* (make-hash-table :test 'equal)
  "URL string -> response, for the GET requests of this session.")

(defun clear-resource-cache () (clrhash *resource-cache*))

(defun fetch-resource (url &key referrer headers site-for-cookies (destination :document))
  "The response for URL (a string or URL), from the cache when there.
NIL when the request fails.  HEADERS (an alist) are sent and are part of the key.
REFERRER and DESTINATION are as for clairn/net:fetch.  SITE-FOR-COOKIES is as
for clairn/net:fetch (part of the key when of another site)."
  (let* ((url (if (stringp url) (clairn/url:parse-url url) url))
         (key (and url (clairn/url:url-string url :fragment nil))))
    (when (and key headers)
      (dolist (header headers)
        (setf key (concat key " " (car header) ":" (cdr header)))))
    (when (and key (clairn/net:cross-site-p url site-for-cookies))
      (setf key (concat key " cross-site:" (if (eq site-for-cookies :opaque)
                                               "opaque"
                                               (clairn/url:url-origin
                                                (clairn/net/fetch::as-url site-for-cookies))))))
    (and url
         (or (clairn/platform:with-global-lock (gethash key *resource-cache*))
             (let ((response
                     (handler-case
                         (progn
                           (when *log-fetches*
                             (format *error-output* "~&; fetch ~A~%" key))
                           (clairn/net:fetch url :referrer referrer :headers headers
                                                    :site-for-cookies site-for-cookies
                                                    :destination destination))
                       (error (e)
                         (when *log-fetches*
                           (format *error-output* "~&; fetch failed ~A: ~A~%" key e))
                         nil))))
               (when (and response (< (clairn/net:response-status response) 400)
                          ;; (a blob: URL can be revoked)
                          (string/= (clairn/url:url-scheme url) "blob")
                          ;; (HTTP caching: a response sent with
                          ;; Cache-Control: no-store is not stored)
                          (let ((control (clairn/net:response-header response "cache-control")))
                            (not (and control (search "no-store" (ascii-downcase control))))))
                 (clairn/platform:with-global-lock
                   (setf (gethash key *resource-cache*) response)))
               response)))))

;;; The subresources of a document that a service worker controls (its
;;; style sheets, images and fonts) go to the fetch event of the worker
;;; first (clairn/script:service-worker-subresource-response), in the main
;;; flow; the response that the worker gives is the document's own (not
;;; in *RESOURCE-CACHE*), each URL asked once.  The document knows the
;;; window it is shown in from :CLIENT-WINDOW of its plist.

(defun note-client-window (document window)
  "DOCUMENT is shown in the script WINDOW (whose controller its subresources go to)."
  (setf (getf (clairn/dom:node-plist document) :client-window) window))

(defun cors-request-mode (element)
  "The mode and credentials mode of the request of ELEMENT's resource (an
img, a link): by its crossorigin attribute, as HTML's CORS settings."
  (let ((value (and element (clairn/dom:element-p element)
                    (clairn/dom:get-attribute element "crossorigin"))))
    (cond ((null value) (values "no-cors" "include"))
          ((string= (ascii-downcase value) "use-credentials") (values "cors" "include"))
          (t (values "cors" "same-origin")))))

(defun controlled-response (document url destination &key element referrer
                                                          (mode nil mode-p) credentials)
  "When a service worker controls DOCUMENT and answers the request of URL
(a string or URL) for DESTINATION (\"image\", \"style\", \"font\"): its
response (NIL for a network error) and T; else NIL and NIL (the request
goes to the network).  The mode is that of ELEMENT's crossorigin, or MODE
and CREDENTIALS.  In the main flow only."
  (let* ((window (and document (getf (clairn/dom:node-plist document) :client-window)))
         (url (if (stringp url) (clairn/url:parse-url url) url))
         (key (and window url (clairn/url:url-string url :fragment nil))))
    (unless (and key (member (clairn/url:url-scheme url) '("http" "https") :test #'string=))
      (return-from controlled-response (values nil nil)))
    (let* ((table (or (getf (clairn/dom:node-plist document) :controlled-responses)
                      (setf (getf (clairn/dom:node-plist document) :controlled-responses)
                            (make-hash-table :test 'equal))))
           ;; (one answer per request: its URL, mode and credentials mode)
           (request (multiple-value-bind (element-mode element-credentials)
                        (cors-request-mode element)
                      (list key (if mode-p mode element-mode)
                            (or credentials element-credentials))))
           (known (gethash request table)))
      (when known
        (return-from controlled-response
          (case known
            (:fallback (values nil nil))
            (:error (values nil t))
            (t (values known t)))))
      (multiple-value-bind (element-mode element-credentials) (cors-request-mode element)
        (let* ((result (clairn/script:service-worker-subresource-response
                        window key :destination destination
                                   :mode (if mode-p mode element-mode)
                                   :credentials (or credentials element-credentials)
                                   :referrer referrer
                                   :integrity (or (and element (clairn/dom:element-p element)
                                                       (clairn/dom:get-attribute element "integrity"))
                                                  "")))
               (response (and (consp result)
                              (destructuring-bind (status reason headers body final
                                                   &optional type &rest more)
                                  result
                                (declare (ignore more))
                                (let ((response (clairn/net:make-response
                                                 :status status :reason reason :headers headers
                                                 :body (or body (make-octets 0))
                                                 :url (or (clairn/url:parse-url final) url))))
                                  (when (stringp type)
                                    (setf (clairn/net:response-type response) type))
                                  response)))))
          (setf (gethash request table) (cond ((eq result :fallback) :fallback)
                                          ((null result) :error)
                                          (t response)))
          (if (eq result :fallback)
              (values nil nil)
              (values response t)))))))

(defun document-site-for-cookies (document)
  "The site for cookies of the requests of DOCUMENT (clairn/net:cross-site-p):
the URL of the top-level document, or :opaque in a frame under a frame of
another site.  A frame's document has it in its plist (MAKE-FRAME-PAGE-HOST)."
  (let ((plist (clairn/dom:node-plist document)))
    (if (getf plist :site-for-cookies)
        (getf plist :site-for-cookies)
        (clairn/dom:document-url document))))

(defvar *base-url-cache* nil
  "(document . base URL) while the tree of the document does not change
(images are found and laid out): finding the base element walks the tree.")

(defun document-base-url (document)
  "The URL that relative URLs in DOCUMENT are resolved against."
  (when (and *base-url-cache* (eq (car *base-url-cache*) document))
    (return-from document-base-url (cdr *base-url-cache*)))
  (let ((base (clairn/dom:document-base-element document)))
    (or (and base
             (clairn/url:parse-url (clairn/dom:get-attribute base "href")
                                   (clairn/dom:document-url document)))
        (let ((url (clairn/dom:document-url document)))
          (if (and url (not (stringp url)) (string/= (clairn/url:url-scheme url) "about"))
              url
              ;; an iframe from srcdoc or about:blank: the base URL of its parent
              (or (getf (clairn/dom:node-plist document) :fallback-base) url))))))

(defun resolve-url (document string)
  "STRING resolved against DOCUMENT's base URL: a URL, or NIL."
  (clairn/url:parse-url (strip-ascii-whitespace string) (document-base-url document)))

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
                (clairn/encoding:get-encoding
                 (octets-to-latin1 octets :start (length prefix) :end end)))))))

(defun decode-css (response fallback)
  (let ((body (clairn/net:response-body response)))
    (multiple-value-bind (bom length) (clairn/encoding:sniff-bom body)
      (let ((encoding (or bom
                          (clairn/encoding:get-encoding
                           (clairn/net:content-type-charset
                            (clairn/net:response-header response "content-type")))
                          (css-charset-rule body)
                          fallback
                          "UTF-8")))
        (clairn/encoding:decode body encoding :start (if bom length 0))))))

(defun stylesheet-link-p (element)
  (and (string= (clairn/dom:element-local-name element) "link")
       (eq (clairn/dom:element-namespace element) :html)
       (let ((rel (clairn/dom:get-attribute element "rel")))
         (and rel
              (let ((tokens (mapcar #'ascii-downcase (split-ascii-whitespace rel))))
                (and (member "stylesheet" tokens :test #'string=)
                     (not (member "alternate" tokens :test #'string=))))))
       (clairn/dom:get-attribute element "href")
       (not (clairn/dom:has-attribute element "disabled"))))

(defun style-element-p (element)
  ;; (the <style> of an inline <svg> styles the whole document, as in Chrome)
  (and (string= (clairn/dom:element-local-name element) "style")
       (member (clairn/dom:element-namespace element) '(:html :svg))
       (let ((type (clairn/dom:get-attribute element "type")))
         (or (null type) (string= type "") (ascii-equal (strip-ascii-whitespace type) "text/css")))))

(defun media-attribute (element)
  (let ((media (if (clairn/dom:processing-instruction-p element)
                   (xml-stylesheet-attribute element "media")
                   (clairn/dom:get-attribute element "media"))))
    (and media (clairn/css:component-values-from-string media))))

;;; <?xml-stylesheet?> (Associating Style Sheets with XML documents): a
;;; processing instruction that is a child of the document, with
;;; pseudo-attributes as those of a start tag (href, type, media, title,
;;; alternate, charset).

(defun xml-stylesheet-pseudo-attributes (data)
  "The pseudo-attributes of the DATA of an xml-stylesheet processing
instruction, an alist of (NAME . VALUE); NIL when DATA is malformed."
  (let ((i 0) (n (length data)) (attributes '()))
    (flet ((skip-space ()
             (loop while (and (< i n) (member (char data i) '(#\Space #\Tab #\Newline #\Return)))
                   do (incf i))))
      (loop
        (skip-space)
        (when (>= i n) (return (nreverse attributes)))
        (let ((start i))
          (loop while (and (< i n) (not (member (char data i)
                                                '(#\= #\Space #\Tab #\Newline #\Return))))
                do (incf i))
          (let ((name (subseq data start i)))
            (skip-space)
            (unless (and (< i n) (char= (char data i) #\=) (plusp (length name)))
              (return nil))
            (incf i)
            (skip-space)
            (unless (and (< i n) (member (char data i) '(#\" #\')))
              (return nil))
            (let* ((quote (char data i))
                   (end (position quote data :start (1+ i))))
              (unless end (return nil))
              (push (cons name (pseudo-attribute-value (subseq data (1+ i) end)))
                    attributes)
              (setf i (1+ end)))))))))

(defun pseudo-attribute-value (string)
  "STRING with its character references and predefined entities (&amp;
&lt; &gt; &quot; &apos;) replaced."
  (if (not (find #\& string))
      string
      (with-output-to-string (out)
        (let ((i 0) (n (length string)))
          (loop while (< i n)
                do (let* ((semi (and (char= (char string i) #\&) (position #\; string :start i)))
                          (name (and semi (subseq string (1+ i) semi)))
                          (char (and name (plusp (length name))
                                     (if (char= (char name 0) #\#)
                                         (let* ((hex (and (> (length name) 1)
                                                          (char= (char name 1) #\x)))
                                                (code (multiple-value-bind (value end)
                                                          (parse-integer name :start (if hex 2 1)
                                                                              :radix (if hex 16 10)
                                                                              :junk-allowed t)
                                                        (and (= end (length name)) value))))
                                           (and code (< 0 code #x110000) (code-char code)))
                                         (cdr (assoc name '(("amp" . #\&) ("lt" . #\<) ("gt" . #\>)
                                                            ("quot" . #\") ("apos" . #\'))
                                                     :test #'string=))))))
                     (cond (char (write-char char out) (setf i (1+ semi)))
                           (t (write-char (char string i) out) (incf i)))))))))

(defun xml-stylesheet-attribute (instruction name)
  (cdr (assoc name (xml-stylesheet-pseudo-attributes (clairn/dom:processing-instruction-data instruction))
              :test #'string=)))

(defun xml-stylesheet-kind (instruction)
  "For a processing instruction INSTRUCTION that is a child of its document: :CSS
when it is a <?xml-stylesheet?> of a CSS style sheet, :XSLT when of an
XSLT one (as Chrome takes them), else NIL."
  (when (and (clairn/dom:processing-instruction-p instruction)
             (string= (clairn/dom:processing-instruction-target instruction) "xml-stylesheet")
             (clairn/dom:document-p (clairn/dom:node-parent instruction)))
    (let* ((attributes (xml-stylesheet-pseudo-attributes
                        (clairn/dom:processing-instruction-data instruction)))
           (type (cdr (assoc "type" attributes :test #'string=)))
           (href (cdr (assoc "href" attributes :test #'string=))))
      (and href
           ;; (an alternate sheet is not applied)
           (not (equal (cdr (assoc "alternate" attributes :test #'string=)) "yes"))
           (cond ((or (null type) (string= type "") (string= type "text/css")) :css)
                 ((member type '("text/xml" "text/xsl" "application/xml" "application/xhtml+xml"
                                 "application/rss+xml" "application/atom+xml")
                          :test #'string=)
                  :xslt))))))

(defun xml-stylesheet-owners (document)
  "The <?xml-stylesheet?> processing instructions of CSS style sheets of
DOCUMENT, before and after its document element."
  (let ((before '()) (after '()) (seen-root nil))
    (loop for n = (clairn/dom:node-first-child document) then (clairn/dom:node-next-sibling n)
          while n
          do (cond ((clairn/dom:element-p n) (setf seen-root t))
                   ((eq (xml-stylesheet-kind n) :css)
                    (if seen-root (push n after) (push n before)))))
    (values (nreverse before) (nreverse after))))

(defun load-imports (sheet encoding depth document)
  "Fetch the style sheets that SHEET (of DOCUMENT) imports and put their
rules in the @import rules.  True when all of them could be loaded."
  (when (>= depth 6)
    (return-from load-imports t))
  (let* ((imports (clairn/css:stylesheet-import-rules sheet))
         (base (clairn/css:stylesheet-url sheet))
         ;; (the Referer: the URL of the sheet, or the document's for a <style>)
         (referrer (or (clairn/css:stylesheet-referrer sheet)
                       (clairn/dom:document-url document)))
         (site (document-site-for-cookies document))
         ;; (those that the service worker of the document answers, first)
         (answered (mapcar (lambda (import)
                             (let ((url (clairn/url:parse-url (cdr import) base)))
                               (if url
                                   (multiple-value-bind (response handled)
                                       (controlled-response document url "style"
                                                            :referrer referrer)
                                     (if handled (list response) :network))
                                   :network)))
                           imports))
         (loaded
           (clairn/platform:pmap
            (lambda (import)
              (let* ((url (clairn/url:parse-url (cdr import) base))
                     (known (nth (position import imports) answered))
                     (response (cond ((consp known) (first known))
                                     (url (fetch-resource url :referrer referrer
                                                              :site-for-cookies site
                                                              :destination :style)))))
                (and response
                     (< (clairn/net:response-status response) 400)
                     (let* ((clairn/css:*base-url* url)
                            (clairn/css:*url-referrer* (clairn/url:url-string url :fragment nil))
                            (imported (clairn/css:parse-stylesheet
                                       (decode-css response encoding)
                                       :url url :referrer clairn/css:*url-referrer*)))
                       imported))))
            imports)))
    (let ((complete t))
      (loop for import in imports
            for imported in loaded
            do (cond (imported
                      (unless (load-imports imported encoding (1+ depth) document)
                        (setf complete nil))
                      (setf (clairn/css:at-rule-rules (car import))
                            (clairn/css:stylesheet-rules imported)))
                     (t (setf complete nil))))
      complete)))

(defun collect-stylesheets (document)
  "The author style sheets of DOCUMENT, in tree order.  Linked sheets are
fetched (several at a time)."
  (let* ((base (document-base-url document))
         (encoding (clairn/dom:document-encoding document))
         (owners (multiple-value-bind (before after) (xml-stylesheet-owners document)
                   (append before
                           (clairn/dom:find-elements
                            document
                            (lambda (e) (or (stylesheet-link-p e) (style-element-p e))))
                           after)))
         (links (remove-if-not #'linked-sheet-owner-p owners))
         (site (document-site-for-cookies document))
         (responses (make-hash-table :test 'eq)))
    ;; (those that the service worker of the document answers, first)
    (setf links (remove-if (lambda (link)
                             (let ((url (link-url link base)))
                               (and url
                                    (not (cached-link-sheet link url))
                                    (multiple-value-bind (response handled)
                                        (controlled-response document url "style" :element link)
                                      (when handled
                                        (setf (gethash link responses) response))
                                      handled))))
                           links))
    (loop for link in links
          for response in (clairn/platform:pmap
                           (lambda (link)
                             (let ((url (link-url link base)))
                               (and url
                                    (not (cached-link-sheet link url))
                                    (fetch-resource url :referrer (clairn/dom:document-url document)
                                                        :site-for-cookies site
                                                        :destination :style))))
                           links)
          do (setf (gethash link responses) response))
    (let ((sheets '()))
      (dolist (owner owners)
        (let ((sheet
                (cond
                  ((and (clairn/dom:element-p owner) (style-element-p owner))
                   ;; parsed once, as long as the text stays the same: the
                   ;; rules that scripts insert (CSSOM) live in the sheet
                   (let ((cache (getf (clairn/dom:node-plist owner) :sheet-cache))
                          (sheet (clairn/script:element-stylesheet owner)))
                     (unless (and cache (eq (cdr cache) sheet))
                       (load-imports sheet encoding 0 document))
                     sheet))
                  ((cached-link-sheet owner (link-url owner base)))
                  (t
                   (let ((response (gethash owner responses))
                         (key (link-url owner base)))
                     ;; (for the load or error event of the link: style.lisp)
                     (setf (getf (clairn/dom:node-plist owner) :sheet-failed) t)
                     (and response
                          (< (clairn/net:response-status response) 400)
                          (let* ((url (clairn/net:response-url response))
                                 (clairn/css:*base-url* url)
                                 ;; (as Chrome: a no-cors sheet that a redirect took
                                 ;; to another origin gives the URL it was asked by,
                                 ;; which does not show where it went)
                                 (clairn/css:*url-referrer*
                                   (clairn/url:url-string
                                    (if (hidden-redirect-p owner key (clairn/net/fetch::as-url url) document)
                                        key
                                        (clairn/net/fetch::as-url url))
                                    :fragment nil))
                                 (sheet (clairn/css:parse-stylesheet
                                         (decode-css response
                                                     (or (clairn/encoding:get-encoding
                                                          (if (clairn/dom:processing-instruction-p owner)
                                                              (xml-stylesheet-attribute owner "charset")
                                                              (clairn/dom:get-attribute owner "charset")))
                                                         encoding))
                                         :url url :owner owner
                                         :referrer clairn/css:*url-referrer*
                                         :media (media-attribute owner))))
                            (when (load-imports sheet encoding 0 document)
                              (remf (clairn/dom:node-plist owner) :sheet-failed))
                            (setf (getf (clairn/dom:node-plist owner) :sheet-cache)
                                  (cons (and key (clairn/url:url-string key)) sheet))
                            sheet)))))))
          (when sheet
            (setf (clairn/css:stylesheet-media sheet) (media-attribute owner))
            (push sheet sheets))))
      (nreverse sheets))))

(defun hidden-redirect-p (owner key url document)
  "True when the style sheet of OWNER, asked by the URL KEY, came from URL of
another origin than DOCUMENT through a redirect, without CORS (no-cors)."
  (let ((document-url (clairn/dom:document-url document)))
    (and key (clairn/dom:element-p owner)
         (null (clairn/dom:get-attribute owner "crossorigin"))
         (not (clairn/url:url-equal key url))
         (clairn/url:url-p document-url)
         (string/= (clairn/url:url-origin url) (clairn/url:url-origin document-url)))))

(defun linked-sheet-owner-p (owner)
  "True for a <link> of a style sheet or an <?xml-stylesheet?>."
  (or (clairn/dom:processing-instruction-p owner) (stylesheet-link-p owner)))

(defun link-url (link base)
  (clairn/url:parse-url (strip-ascii-whitespace
                         (if (clairn/dom:processing-instruction-p link)
                             (xml-stylesheet-attribute link "href")
                             (clairn/dom:get-attribute link "href")))
                        base))

(defun cached-link-sheet (link url)
  "The style sheet already loaded for LINK, when it is still the one for URL."
  (let ((cache (getf (clairn/dom:node-plist link) :sheet-cache)))
    (and cache url (equal (car cache) (clairn/url:url-string url))
         (cdr cache))))

;;; ---- what a response is
;;;
;;; As Chrome: an HTML response is parsed; an image is shown alone (an
;;; image document), text (text/plain, JSON, JavaScript ...) is shown in a
;;; <pre>; anything else, or a response sent as an attachment, is saved to
;;; the downloads directory and the page that was shown stays.

(define-condition download-response (error)
  ((response :initarg :response :reader download-response-response)
   ;; the download attribute of the link followed, or NIL
   (filename :initarg :filename :initform nil :reader download-response-filename))
  (:report (lambda (c stream)
             (format stream "~A is a download"
                     (let ((url (clairn/net:response-url (download-response-response c))))
                       (if (stringp url) url (and url (clairn/url:url-string url))))))))

(define-condition no-content-response (error)
  ((status :initarg :status :reader no-content-response-status))
  (:report (lambda (c stream)
             (format stream "the response is ~D (no content)" (no-content-response-status c))))
  (:documentation "LOAD-PAGE got a 204 or 205 response: HTML says it is no
document, the navigation ends and the page that was shown stays."))

(defparameter *image-types*
  '("image/png" "image/jpeg" "image/pjpeg" "image/jpg" "image/gif" "image/webp" "image/bmp"
    "image/x-icon" "image/vnd.microsoft.icon" "image/avif" "image/apng")
  "The types of the images that are shown as an image document.")

(defparameter *text-types*
  '("application/json" "application/javascript" "application/x-javascript"
    "application/ecmascript" "application/ld+json" "application/manifest+json"
    "application/x-sh" "application/x-httpd-php")
  "The types other than text/* that are shown as plain text.")

(defparameter *extension-types*
  '(("html" . "text/html") ("htm" . "text/html") ("xhtml" . "application/xhtml+xml")
    ("shtml" . "text/html") ("txt" . "text/plain") ("text" . "text/plain")
    ("css" . "text/css") ("js" . "text/javascript") ("mjs" . "text/javascript")
    ("json" . "application/json") ("xml" . "text/xml") ("csv" . "text/csv") ("md" . "text/plain")
    ("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg") ("gif" . "image/gif")
    ("webp" . "image/webp") ("bmp" . "image/bmp") ("ico" . "image/x-icon")
    ("svg" . "image/svg+xml") ("avif" . "image/avif")
    ("zip" . "application/zip") ("gz" . "application/gzip") ("pdf" . "application/pdf"))
  "The types of local files, by their extension (file: has no Content-Type).")

(defun url-file-name (url)
  "The last segment of the path of URL, decoded (\"\" when there is none)."
  (let* ((path (if (and (clairn/url:url-p url)
                        (not (string= (clairn/url:url-scheme url) "data")))
                   (clairn/url:url-path-string url)
                   ""))
         (slash (position #\/ path :from-end t)))
    (clairn/url:percent-decode-to-string (if slash (subseq path (1+ slash)) path))))

(defun response-url-object (response)
  (let ((url (clairn/net:response-url response)))
    (if (stringp url) (clairn/url:parse-url url) url)))

(defun sniff-octets-type (octets)
  "The type of a body that came without one, as the MIME sniffing standard
says for an unknown type: HTML, an image, binary (application/octet-stream)
or text/plain."
  (let ((end (min (length octets) 1445)))
    (flet ((starts (&rest bytes)
             (and (>= (length octets) (length bytes))
                  (loop for b in bytes for i from 0
                        always (or (null b) (= b (aref octets i)))))))
      (cond
        ((starts #x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A) "image/png")
        ((starts #xFF #xD8 #xFF) "image/jpeg")
        ((starts #x47 #x49 #x46 #x38) "image/gif")
        ((starts #x52 #x49 #x46 #x46 nil nil nil nil #x57 #x45 #x42 #x50) "image/webp")
        ((starts #x42 #x4D) "image/bmp")
        ((starts 0 0 1 0) "image/x-icon")
        ((let ((start (or (position-if-not (lambda (b) (member b '(9 10 12 13 32))) octets
                                           :end end)
                          end)))
           (some (lambda (tag)
                   (let ((tag-end (+ start (length tag))))
                     (and (< tag-end end)
                          (loop for c across tag for i from start
                                always (= (char-code c)
                                          (let ((b (aref octets i)))
                                            (if (<= 97 b 122) (- b 32) b))))
                          (let ((b (aref octets tag-end)))
                            (or (= b 32) (= b 62)
                                (and (string= tag "<!--") t))))))
                 '("<!DOCTYPE HTML" "<HTML" "<HEAD" "<SCRIPT" "<IFRAME" "<H1" "<DIV" "<FONT"
                   "<TABLE" "<A" "<STYLE" "<TITLE" "<B" "<BODY" "<BR" "<P" "<!--" "<?XML")))
         "text/html")
        ((clairn/encoding:sniff-bom octets) "text/plain")
        ((loop for i from 0 below end
               thereis (let ((b (aref octets i)))
                         (or (<= b 8) (= b 11) (<= 14 b 26) (<= 28 b 31))))
         "application/octet-stream")
        (t "text/plain")))))

(defun response-mime-type (response)
  "The type of RESPONSE's body: its Content-Type, or the type of its file
name (a local file), or what its bytes look like."
  (or (clairn/net:content-type-mime (clairn/net:response-header response "content-type"))
      (let* ((name (url-file-name (response-url-object response)))
             (dot (position #\. name :from-end t)))
        (and dot (cdr (assoc (ascii-downcase (subseq name (1+ dot))) *extension-types*
                             :test #'string=))))
      (sniff-octets-type (or (clairn/net:response-body response) (make-octets 0)))))

(defun attachment-file-name (response)
  "When the Content-Disposition of RESPONSE says attachment: the file name
it gives, or \"\"; NIL otherwise."
  (let* ((value (clairn/net:response-header response "content-disposition"))
         (lower (and value (ascii-downcase value))))
    (when (and lower (string-prefix-p "attachment" (strip-ascii-whitespace lower)))
      (let ((pos (search "filename=" lower)))
        (if pos
            (let* ((start (+ pos 9))
                   (quoted (and (< start (length value)) (char= (char value start) #\")))
                   (from (if quoted (1+ start) start))
                   (to (or (position (if quoted #\" #\;) value :start from) (length value))))
              (strip-ascii-whitespace (subseq value from to)))
            "")))))

(defun xml-mime-type-p (type)
  "True when TYPE is an XML MIME type (MIME Sniffing): the document is XML."
  (or (string= type "text/xml") (string= type "application/xml")
      (string-suffix-p "+xml" type)))

(defun response-kind (response)
  ":html, :xml, :image, :json, :text or :download: how the browser shows RESPONSE."
  (let ((type (response-mime-type response)))
    (cond ((attachment-file-name response) :download)
          ((string= type "text/html") :html)
          ((xml-mime-type-p type) :xml)
          ((member type *image-types* :test #'string=) :image)
          ((clairn/css:json-mime-type-p type) :json)
          ((or (string-prefix-p "text/" type)
               (member type *text-types* :test #'string=)
               (string-suffix-p "+json" type))
           :text)
          ;; an error page of the server comes in whatever type
          ((>= (clairn/net:response-status response) 400) :text)
          (t :download))))

(defun escaped-html (string)
  (with-output-to-string (out) (clairn/dom:escape-html-text string out)))

(defun image-document-html (response &optional frame)
  "As Chrome: the document that shows the image of RESPONSE alone, in the
middle of the viewport on a dark background, its title the file name and size.
FRAME: the document is that of an iframe; as Chrome, the image is then at
the top left, on no background."
  (let* ((url (response-url-object response))
         (key (clairn/url:url-string url :fragment nil))
         (src (clairn/url:url-string url)))
    (clairn/platform:with-global-lock
      (setf (gethash key *resource-cache*) response))
    (let* ((image (fetch-image key))
           (name (let ((name (url-file-name url)))
                   (if (plusp (length name)) name (or (clairn/url:url-host url) ""))))
           (title (if image
                      (format nil "~A (~D~A~D)" name (clairn/platform:image-width image)
                              (code-char 215) (clairn/platform:image-height image))
                      name)))
      (concat "<html style=\"height: 100%;\"><head><meta name=\"viewport\" content=\"width=device-width, minimum-scale=0.1\"><title>"
              (escaped-html title)
              (if frame
                  "</title></head><body style=\"margin: 0px; height: 100%;\"><img style=\"display: block;-webkit-user-select: none;\" src=\""
                  "</title></head><body style=\"margin: 0px; height: 100%; background-color: rgb(14, 14, 14);\"><img style=\"display: block;-webkit-user-select: none;margin: auto;background-color: hsl(0, 0%, 90%);transition: background-color 300ms;position: absolute;top: 0;right: 0;bottom: 0;left: 0;max-width: 100%;max-height: 100%;\" src=\"")
              (with-output-to-string (out) (clairn/dom:escape-html-text src out t))
              "\"></body></html>"))))

(defun text-document-html (response)
  "As Chrome: the document that shows the text of RESPONSE as it is."
  (let ((text (clairn/net:decode-document response :default "UTF-8")))
    (concat "<html><head><meta name=\"color-scheme\" content=\"light dark\"></head><body><pre style=\"word-wrap: break-word; white-space: pre-wrap;\">"
            (escaped-html text)
            "</pre></body></html>")))

(defun json-document-html (response)
  "As Chrome's JSON viewer: the document that shows the text of the JSON
RESPONSE in a <pre>, under a bar with the Pretty-print checkbox (in a closed
shadow root, as Chrome's is a user-agent one; the user-agent sheet
CLAIRN/CSS:*JSON-DOCUMENT-SOURCE* places them).  The document's content
type is the response's, which gives it that sheet."
  (let ((text (clairn/net:decode-document response :default "UTF-8")))
    (concat "<html><head><meta name=\"color-scheme\" content=\"light dark\"><meta charset=\"utf-8\"></head><body><pre>"
            (escaped-html text)
            "</pre><div class=\"json-formatter-container\"><template shadowrootmode=\"closed\"><form autocomplete=\"off\"><label>Pretty-print<input type=\"checkbox\" aria-label=\"Pretty-print\"></label></form></template></div></body></html>")))

(defun response-document-text (response &key frame)
  "The HTML text of the document that shows RESPONSE, its encoding, and
its content type when it is not text/html (a JSON or text response).
FRAME: the document is that of an iframe; then an XML document is shown
as itself (as Chrome does), not as its tree: the values are its text, its
encoding, its MIME type and T (the text is to be read by the XML parser).
Signals DOWNLOAD-RESPONSE when it is a file to save.  (An XML document
shown as itself at the top level does not come here: see LOAD-PAGE.)"
  (ecase (response-kind response)
    (:html (clairn/net:decode-document response))
    (:xml (if frame
              (multiple-value-bind (text encoding) (xml-response-text response)
                (values text encoding (response-mime-type response) t))
              (multiple-value-bind (document errors encoding) (xml-response-document response)
                (declare (ignore errors))
                (values (xml-tree-view-html document) encoding))))
    (:image (values (image-document-html response frame) "UTF-8"))
    (:json (multiple-value-bind (text encoding)
               (clairn/net:decode-document response :default "UTF-8")
             (declare (ignore text))
             (values (json-document-html response) encoding (response-mime-type response))))
    (:text (multiple-value-bind (text encoding)
               (clairn/net:decode-document response :default "UTF-8")
             (declare (ignore text))
             ;; (document.contentType is that of the response: text/plain ...)
             (values (text-document-html response) encoding (response-mime-type response))))
    (:download (error 'download-response :response response))))

;;; ---- XML documents
;;;
;;; An XML response (XHTML, SVG, any other XML) is parsed by the XML parser.
;;; As in Chrome, a document with no element of XHTML, SVG or MathML, no
;;; style sheet and no error is shown as its tree (XML-TREE-VIEW-HTML);
;;; any other is shown as itself, with the report of its first error.

(defun xml-response-text (response)
  "The text of the XML RESPONSE, and its encoding: by its byte order mark,
else the charset of its Content-Type, else its XML declaration, else UTF-8."
  (let* ((body (or (clairn/net:response-body response) (make-octets 0)))
         (encoding (multiple-value-bind (encoding source)
                       (clairn/net:response-encoding response :default nil)
                     (if (member source '(:bom :http))
                         encoding
                         (or (clairn/encoding:get-encoding
                              (clairn/html:xml-declared-encoding body))
                             "UTF-8")))))
    (values (clairn/encoding:decode body encoding
                                    :start (or (nth-value 1 (clairn/encoding:sniff-bom body)) 0))
            encoding)))

(defun xml-response-document (response &key document script-hook)
  "Parse the XML RESPONSE (into DOCUMENT, a new one by default): the
document, its errors (CLAIRN/HTML:PARSE-XML) and its encoding."
  (multiple-value-bind (text encoding) (xml-response-text response)
    (let ((url (response-url-object response)))
      (multiple-value-bind (document errors)
          (clairn/html:parse-xml text :url url :document document :script-hook script-hook
                                      :content-type (response-mime-type response))
        (setf (clairn/dom:document-url document) url
              (clairn/dom:document-encoding document) encoding)
        (values document errors encoding)))))

(defun xml-tree-view-p (document errors)
  "True when the XML DOCUMENT is shown as its tree (Chrome's XML viewer):
no error, no element of XHTML, SVG or MathML, no <?xml-stylesheet?> of
the CSS type among the children of the document.  As Chrome (which no
longer runs XSLT), a <?xml-stylesheet?> of an XSLT style sheet or of an
unknown type does not count; one of the CSS type does even when it has no
href, is an alternate or is malformed (it has no type then)."
  (and (null errors)
       (clairn/dom:document-element document)
       (not (clairn/dom:find-element
             document (lambda (e) (member (clairn/dom:element-namespace e) '(:html :svg :mathml)))))
       (not (loop for n = (clairn/dom:node-first-child document) then (clairn/dom:node-next-sibling n)
                  while n
                  thereis (and (clairn/dom:processing-instruction-p n)
                               (string= (clairn/dom:processing-instruction-target n)
                                        "xml-stylesheet")
                               (member (xml-stylesheet-attribute n "type") '(nil "" "text/css")
                                       :test #'equal))))))

(defparameter *xml-tree-view-style*
  "body{margin:0}
.header{border-bottom:2px solid black;padding-bottom:5px;margin:10px}
.pretty-print{margin-top:1em;margin-left:20px;font-family:monospace;font-size:13px}
.opened{margin-left:1em}
.comment{white-space:pre}
.html-tag{color:rgb(136,18,128)}
.html-attribute-name{color:rgb(153,69,0)}
.html-attribute-value{color:rgb(26,26,166)}
.html-comment{color:rgb(35,110,37)}
details>summary{display:block;list-style:none}
.folder-button{user-select:none;cursor:pointer;display:inline-block;margin-left:-10px;width:10px;height:10px;background-repeat:no-repeat;background-position:left top;vertical-align:bottom;background-image:url(\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' fill='%23909090' width='10' height='10'><path d='M0 0 L8 0 L4 7 Z'/></svg>\")}
details:not([open])>summary>.folder-button{background-image:url(\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' fill='%23909090' width='10' height='10'><path d='M0 0 L0 8 L7 4 Z'/></svg>\")}
details[open]>summary>.folded{display:none}"
  "The style of the tree view (as Chrome's XML viewer).")

(defun xml-qualified-name (element)
  (let ((prefix (clairn/dom:element-prefix element)))
    (if prefix
        (concat prefix ":" (clairn/dom:element-local-name element))
        (clairn/dom:element-local-name element))))

(defun write-xml-view-tag (element out &key end empty)
  "The start (or END) tag of ELEMENT in the tree view; EMPTY: <name/>."
  (flet ((text (string) (clairn/dom:escape-html-text string out)))
    (write-string "<span class=\"html-tag\">&lt;" out)
    (when end (write-char #\/ out))
    (text (xml-qualified-name element))
    (unless end
      (dolist (a (clairn/dom:element-attributes element))
        (write-string " <span class=\"html-attribute-name\">" out)
        (text (clairn/dom:attr-name a))
        (write-string "</span>=\"<span class=\"html-attribute-value\">" out)
        (text (clairn/dom:attr-value a))
        (write-string "</span>\"" out)))
    (when empty (write-char #\/ out))
    (write-string "&gt;</span>" out)))

(defun xml-view-folder-p (node)
  "True when the element NODE is shown with its children on lines of their
own (it has children, and not a single text)."
  (and (clairn/dom:element-p node)
       (let ((first (clairn/dom:node-first-child node)))
         (and first
              (not (and (clairn/dom:text-p first) (not (clairn/dom:cdata-section-p first))
                        (null (clairn/dom:node-next-sibling first))))))))

(defun write-xml-view-leaf (node out)
  "The line of NODE (not a folder) in the tree view."
  (flet ((text (string) (clairn/dom:escape-html-text string out))
         (line (class) (format out "<div class=\"line~@[ ~A~]\">" class)))
    (typecase node
      (clairn/dom:element
       (line nil)
       (let ((child (clairn/dom:node-first-child node)))
         (if child
             (progn (write-xml-view-tag node out)
                    (text (clairn/dom:text-data child))
                    (write-xml-view-tag node out :end t))
             (write-xml-view-tag node out :empty t)))
       (write-string "</div>" out))
      (clairn/dom:comment
       (line "html-comment comment")
       (text (concat "<!-- " (clairn/dom:comment-data node) " -->"))
       (write-string "</div>" out))
      (clairn/dom:processing-instruction
       (line "html-comment comment")
       (text (format nil "<?~A ~A?>" (clairn/dom:processing-instruction-target node)
                     (clairn/dom:processing-instruction-data node)))
       (write-string "</div>" out))
      (clairn/dom:text
       (let ((data (if (clairn/dom:cdata-section-p node)
                       (concat "<![CDATA[ " (clairn/dom:text-data node) " ]]>")
                       (strip-ascii-whitespace (clairn/dom:text-data node)))))
         (when (plusp (length data))
           (line nil) (text data) (write-string "</div>" out)))))))

(defun xml-tree-view-html (document)
  "As Chrome's XML viewer: the HTML text of the document that shows the
tree of the XML DOCUMENT, each element with children in a <details>."
  (with-output-to-string (out)
    (format out "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><style>~A</style></head><body><div class=\"header\"><span>~A</span><br></div><div class=\"pretty-print\">"
            *xml-tree-view-style*
            ;; (as Chrome, which no longer runs XSLT: a document with a
            ;; style sheet that is not CSS is taken for one that uses XSLT)
            (if (loop for n = (clairn/dom:node-first-child document)
                        then (clairn/dom:node-next-sibling n)
                      while n
                      thereis (and (clairn/dom:processing-instruction-p n)
                                   (string= (clairn/dom:processing-instruction-target n)
                                            "xml-stylesheet")))
                "This document cannot be formatted as intended. It uses XSLT, which the browser does not support. You might be able to <a target=\"_blank\" rel=\"noopener noreferrer\" href=\"https://chromewebstore.google.com/search/XSLT%20Polyfill\">install a browser extension</a> that allows you to view it."
                "This XML file does not appear to have any style information associated with it. The document tree is shown below."))
    ;; the nodes in tree order (a loop: no recursion)
    (let ((stack '()) (node (clairn/dom:node-first-child document)))
      (loop
        (cond (node
               (cond ((xml-view-folder-p node)
                      (write-string "<details open><summary class=\"line\"><span class=\"folder-button\"></span>" out)
                      (write-xml-view-tag node out)
                      (write-string "<span class=\"folded\">...</span><span class=\"folded\">" out)
                      (write-xml-view-tag node out :end t)
                      (write-string "</span></summary><div class=\"opened\">" out)
                      (push node stack)
                      (setf node (clairn/dom:node-first-child node)))
                     (t
                      (unless (clairn/dom:doctype-p node) (write-xml-view-leaf node out))
                      (setf node (clairn/dom:node-next-sibling node)))))
              ((null stack) (return))
              (t (let ((parent (pop stack)))
                   (write-string "</div><div class=\"line\">" out)
                   (write-xml-view-tag parent out :end t)
                   (write-string "</div></details>" out)
                   (setf node (clairn/dom:node-next-sibling parent)))))))
    (write-string "</div></body></html>" out)))

;;; ---- downloads

(defun safe-file-name (name)
  "NAME without what cannot be in a file name (directories, a leading dot)."
  (let ((name (strip-ascii-whitespace
               (map 'string (lambda (c) (if (or (member c '(#\/ #\\ #\:)) (< (char-code c) 32))
                                            #\_ c))
                    name))))
    (string-left-trim "." name)))

(defparameter *download-extensions*
  '(("application/gzip" "gz" "tgz") ("application/json" "json")
    ("application/javascript" "js" "mjs") ("application/msword" "doc" "dot")
    ("application/pdf" "pdf") ("application/rtf" "rtf")
    ("application/vnd.android.package-archive" "apk")
    ("application/vnd.ms-excel" "xls") ("application/vnd.ms-powerpoint" "ppt")
    ("application/vnd.openxmlformats-officedocument.presentationml.presentation" "pptx")
    ("application/vnd.openxmlformats-officedocument.spreadsheetml.sheet" "xlsx")
    ("application/vnd.openxmlformats-officedocument.wordprocessingml.document" "docx")
    ("application/wasm" "wasm") ("application/x-gzip" "gz" "tgz") ("application/x-tar" "tar")
    ("application/zip" "zip")
    ("audio/flac" "flac") ("audio/mpeg" "mp3") ("audio/ogg" "ogg" "oga" "opus")
    ("audio/wav" "wav") ("audio/webm" "webm")
    ("image/apng" "png" "apng") ("image/avif" "avif") ("image/bmp" "bmp") ("image/gif" "gif")
    ("image/jpeg" "jpeg" "jpg" "jpe" "jfif" "pjpeg" "pjp") ("image/png" "png")
    ("image/tiff" "tiff" "tif") ("image/vnd.microsoft.icon" "ico") ("image/webp" "webp")
    ("image/x-icon" "ico")
    ("text/calendar" "ics") ("text/css" "css") ("text/csv" "csv")
    ("text/html" "html" "htm" "shtml" "shtm") ("text/javascript" "js" "mjs")
    ("text/markdown" "md" "markdown") ("text/plain" "txt" "text") ("text/vtt" "vtt")
    ("text/xml" "xml")
    ("video/mp4" "mp4" "m4v") ("video/mpeg" "mpeg" "mpg") ("video/ogg" "ogv")
    ("video/webm" "webm"))
  "The extensions of the file of a download, by its MIME type, the one that
Chrome adds first (as Chrome on Linux gives them; a type not here gets none).")

(defun download-file-name (response suggested)
  "The name of the file that the download RESPONSE is saved to, as Chrome:
the file name of its Content-Disposition as it is; else SUGGESTED (the
download attribute of the link), else the name in its URL (\"download\"
when there is none), with the extension of its type when it has none.  The
extension of a name from a URL with a query says little (download.php?id=3):
that of the type replaces it."
  (let* ((attachment (attachment-file-name response))
         (url (response-url-object response))
         (from-url (not (or (plusp (length attachment)) (plusp (length suggested)))))
         (name (safe-file-name (cond ((plusp (length attachment)) attachment)
                                     ((plusp (length suggested)) suggested)
                                     (t (url-file-name url)))))
         (name (if (plusp (length name)) name "download")))
    (if (plusp (length attachment))
        name
        (let* ((type (clairn/net:content-type-mime
                      (clairn/net:response-header response "content-type")))
               (extensions (and type (cdr (assoc type *download-extensions* :test #'string=))))
               (dot (let ((p (position #\. name :from-end t))) (and p (plusp p) p)))
               (extension (and dot (ascii-downcase (subseq name (1+ dot))))))
          (cond ((null extensions) name)
                ((null dot) (concat name "." (first extensions)))
                ((and from-url (clairn/url:url-p url) (clairn/url:url-query url)
                      (not (member extension extensions :test #'string=)))
                 (concat (subseq name 0 dot) "." (first extensions)))
                (t name))))))

(defun save-download (response directory &optional suggested)
  "Save the body of RESPONSE in DIRECTORY (a string ending in /; the
application chooses it) as DOWNLOAD-FILE-NAME (SUGGESTED: the download
attribute of the link); as Chrome, \"name (1).ext\" when the name is
taken.  The path saved to."
  (let* ((name (download-file-name response suggested))
         (dir (clairn/platform:ensure-directory directory))
         (dot (let ((p (position #\. name :from-end t))) (and p (plusp p) p)))
         (path (concat dir name)))
    (loop for i from 1
          while (clairn/platform:file-exists-p path)
          do (setf path (concat dir (if dot
                                        (format nil "~A (~D)~A" (subseq name 0 dot) i
                                                (subseq name dot))
                                        (format nil "~A (~D)" name i)))))
    (clairn/platform:write-file-octets path (or (clairn/net:response-body response)
                                                (make-octets 0)))
    path))

;;; ---- pages

(defun restyle-page (page)
  "Compute the styles of PAGE's document again."
  (ensure-animation-hook page)
  (clairn/css:style-document (page-engine page))
  page)

(defun finish-page (page)
  (let* ((document (page-document page))
         (sheets (collect-stylesheets document)))
    (setf (page-engine page)
          (clairn/css:make-style-engine document :author-sheets sheets
                                                 :width (page-width page)
                                                 :height (page-height page)
                                                 :scripting (page-scripting page)))
    (restyle-page page)))

(defun load-page-from-string (html &key (url "about:blank") (width 1280) (height 720)
                                     scripting)
  "A page for the HTML text (style sheets it links to are fetched)."
  (let* ((url (if (stringp url) (clairn/url:parse-url url) url))
         (document (clairn/html:parse-html html :url url :scripting scripting))
         (page (make-page :url url :document document :width width :height height
                          :scripting scripting :encoding "UTF-8")))
    (setf (clairn/dom:document-url document) url)
    (finish-page page)
    ;; (without scripts, the documents of the iframes are loaded now)
    (if scripting page (load-static-frames page))))

(defvar *page-context* nil
  "While BROWSER-LOAD makes the page of a BROWSER: its browsing context
(clairn/script), which the window of the page (not those of its frames) gets.")

(defvar *document-referrer* nil
  "While LOAD-PAGE makes its page: the Referer that the request for the
document had (document.referrer), or NIL.")

(defvar *service-worker-redirects* 0
  "How many redirects of service workers the navigation that LOAD-PAGE makes
has followed.")

(defun load-page (url &key (width 1280) (height 720) scripting method body content-type
                          download referrer referrer-policy reload history)
  "Fetch URL and make a PAGE of it: the document parsed and styled.  With
SCRIPTING its scripts run (see scripting.lisp); the caller then drives the
event loop of the page (RUN-PAGE-LOOP, or the ticks of the window).
Signals DOWNLOAD-RESPONSE when the response is a file to save, or when
DOWNLOAD (a link's download attribute: T or a file name) says so, and
NO-CONTENT-RESPONSE when it is a 204 or 205.
REFERRER: the URL of the page that navigates (a link, a form, a script),
NIL for a URL that the user gave; REFERRER-POLICY: the referrer policy of
that page.  RELOAD: the navigation reloads the page;
HISTORY: it goes to an entry of the session history (what the fetch event
of a service worker sees)."
  ;; pages that run scripts are fetched the way scripts see the browser
  ;; (navigator.userAgent): sites choose what they send by it
  (setf clairn/net:*user-agent* (if scripting *script-user-agent* *plain-user-agent*))
  (let* ((controller (and scripting (not download)
                          (clairn/script:service-worker-for-navigation
                           (if (stringp url) url (clairn/url:url-string url)))))
         (clairn/script:*navigation-controller* controller)
         ;; (the id of the client that the page will be: the
         ;; resultingClientId of the fetch event)
         (clairn/script:*navigation-client-id*
           (and controller
                (clairn/script:navigation-client-id
                 *page-context* (if (stringp url) url (clairn/url:url-string url)))))
         (response (or
                    ;; (the fetch event of the service worker whose scope the
                    ;; URL is under; it controls the page)
                    (and controller
                         (clairn/script:service-worker-navigation-response
                          controller (if (stringp url) url (clairn/url:url-string url))
                          :method (or method "GET") :body body
                          :headers (and content-type
                                        (list (cons "Content-Type" content-type)))
                          :reload reload :history history
                          :referrer (and referrer
                                         (clairn/net:request-referrer
                                          referrer url referrer-policy))
                          :referrer-policy referrer-policy
                          :resulting-client-id clairn/script:*navigation-client-id*))
                    (if (or body (and method (string/= method "GET")))
                        (clairn/net:fetch url :method method :body body :referrer referrer
                                              :initiator referrer
                                              :referrer-policy referrer-policy
                                              :headers (and content-type
                                                            (list (cons "Content-Type"
                                                                        content-type))))
                        (clairn/net:fetch url :referrer referrer :initiator referrer
                                              :referrer-policy referrer-policy))))
         (final (clairn/net:response-url response))
         (*document-referrer* (and referrer final
                                   (clairn/net:request-referrer referrer final
                                                                referrer-policy))))
    ;; (a redirect that the service worker gave, an opaqueredirect
    ;; response: the navigation goes on to its Location)
    (let ((location (clairn/net:response-header response "location"))
          (status (clairn/net:response-status response)))
      (when (and controller location (<= 301 status 308) (< *service-worker-redirects* 20))
        (let ((next (clairn/url:parse-url location (clairn/net:response-url response)))
              (keep (not (or (= status 303)
                             (and (<= status 302) (equal method "POST")))))
              (*service-worker-redirects* (1+ *service-worker-redirects*)))
          (when next
            (return-from load-page
              (load-page next :width width :height height :scripting scripting
                              :method (and keep method) :body (and keep body)
                              :content-type (and keep content-type) :download download
                              :referrer referrer :referrer-policy referrer-policy
                              :reload reload :history history))))))
    ;; (HTML: a 204 or 205 response is no document; the navigation ends)
    (when (member (clairn/net:response-status response) '(204 205))
      (error 'no-content-response :status (clairn/net:response-status response)))
    (when download
      (error 'download-response
             :response response
             ;; (the file name of a Content-Disposition comes first:
             ;; DOWNLOAD-FILE-NAME)
             :filename (and (stringp download) (plusp (length download)) download)))
    (when (eq (response-kind response) :xml)
      (multiple-value-bind (document errors encoding) (xml-response-document response)
        (unless (xml-tree-view-p document errors)
          (return-from load-page
            (if scripting
                (load-page-with-scripts response width height :xml t)
                (load-xml-page response document errors encoding width height))))))
    (when scripting
      (return-from load-page (load-page-with-scripts response width height)))
    (multiple-value-bind (text encoding content-type) (response-document-text response)
      (let* ((document (clairn/html:parse-html text :url final :scripting scripting
                                                    :encoding encoding))
             (page (make-page :url final :document document :response response
                              :encoding encoding :width width :height height
                              :scripting scripting)))
        (setf (clairn/dom:document-url document) final
              (clairn/dom:document-encoding document) encoding)
        (when content-type
          ;; (a JSON document: in no-quirks mode, as Chrome's)
          (setf (clairn/dom:document-content-type document) content-type
                (clairn/dom:document-mode document) :no-quirks))
        (when *document-referrer*
          (setf (getf (clairn/dom:node-plist document) :referrer) *document-referrer*))
        (finish-page page)
        ;; (the scripts do not run, but the documents of the iframes are
        ;; loaded and shown, as Chrome does with JavaScript off)
        (load-static-frames page)
        (restore-scriptless-form-state page)
        page))))

(defun load-xml-page (response document errors encoding width height)
  "The PAGE that shows the XML DOCUMENT itself (its scripts do not run)."
  (when errors (clairn/html:insert-xml-error-report document errors))
  (let ((page (make-page :url (clairn/net:response-url response) :document document
                         :response response :encoding encoding :width width :height height)))
    (when *document-referrer*
      (setf (getf (clairn/dom:node-plist document) :referrer) *document-referrer*))
    (finish-page page)))

;;; ---- layout

(defun page-boxes (page)
  "The :viewport box of PAGE's box tree (after LAYOUT-PAGE)."
  (getf (page-data page) :boxes))

(defun container-box-size (element)
  "The size of the content box of ELEMENT's box, (width . height), or NIL."
  (let ((box (clairn/dom:element-box element)))
    (and box
         (not (member (clairn/layout:box-kind box) '(:inline :text :br)))
         (cons (clairn/layout:box-content-width box)
               (clairn/layout:box-content-height box)))))

(defun container-scroll-state (page element)
  "The scroll state of the scroll-state container ELEMENT, as
clairn/css:update-container-scroll-states takes it: the edges toward which
it can be scrolled (the root element: the viewport), and those it sticks to
(position: sticky).  NIL when neither."
  (let ((box (clairn/dom:element-box element))
        (root (eq element (clairn/dom:document-element (page-document page))))
        (scrollable '())
        (stuck '()))
    (flet ((edges (x y max-x max-y)
             (let ((edges '()))
               (when (> y 0.5d0) (push :top edges))
               (when (< y (- max-y 0.5d0)) (push :bottom edges))
               (when (> x 0.5d0) (push :left edges))
               (when (< x (- max-x 0.5d0)) (push :right edges))
               edges)))
      (cond (root
             (let ((boxes (page-boxes page)))
               (when boxes
                 (setf scrollable
                       ;; (x from the left edge: a vertical-rl page is
                       ;; scrolled to the left of 0)
                       (edges (- (page-scroll-x page) (clairn/layout:viewport-min-scroll-x boxes))
                              (page-scroll-y page)
                              (- (clairn/layout:box-scroll-width boxes) (page-width page))
                              (- (clairn/layout:box-scroll-height boxes) (page-height page)))))))
            ((and box (clairn/layout:box-style box)
                  (not (member (clairn/layout:box-kind box) '(:inline :text :br)))
                  (not (member (svref (clairn/layout:box-style box) clairn/css:+overflow-x+)
                               '(:visible :clip))))
             (let ((client-width (- (clairn/layout:box-width box)
                                    (clairn/layout:box-border-left box)
                                    (clairn/layout:box-border-right box)))
                   (client-height (- (clairn/layout:box-height box)
                                     (clairn/layout:box-border-top box)
                                     (clairn/layout:box-border-bottom box))))
               (multiple-value-bind (x y) (clairn/layout:box-scroll-offset box)
                 (multiple-value-bind (extent-x extent-y) (clairn/layout:box-scroll-extent box)
                   (setf scrollable
                         (edges (- x (clairn/layout:box-min-scroll-x box))
                                (- y (clairn/layout:box-min-scroll-y box))
                                (- (max client-width (clairn/layout:box-scroll-width box) extent-x)
                                   client-width)
                                (- (max client-height (clairn/layout:box-scroll-height box)
                                        extent-y)
                                   client-height))))))))
      (when (and box (clairn/layout:box-style box)
                 (eq (svref (clairn/layout:box-style box) clairn/css:+position+) :sticky))
        (let ((dy (getf (clairn/layout:box-plist box) :sticky-dy 0d0))
              (dx (getf (clairn/layout:box-plist box) :sticky-dx 0d0)))
          (when (> dy 0.01d0) (push :top stuck))
          (when (< dy -0.01d0) (push :bottom stuck))
          (when (> dx 0.01d0) (push :left stuck))
          (when (< dx -0.01d0) (push :right stuck)))))
    (append (and scrollable (list :scrollable scrollable))
            (and stuck (list :stuck stuck)))))

(defun page-container-changes (page)
  "The query containers of PAGE whose size or scroll state changed since
they were last recorded, and that container queries look at."
  (let ((engine (page-engine page)))
    (append (clairn/css:update-container-sizes engine #'container-box-size)
            (clairn/css:update-container-scroll-states
             engine (lambda (element) (container-scroll-state page element))))))

(defun refresh-scroll-states (page)
  "After PAGE was scrolled: when that changes what the scroll-state()
queries of its containers say, compute the styles again and lay out the
page again.  True when it did."
  (let ((engine (page-engine page)))
    (when (and engine (page-boxes page)
               (plusp (hash-table-count (clairn/css:engine-containers engine))))
      (let ((changed (clairn/css:update-container-scroll-states
                      engine (lambda (element) (container-scroll-state page element)))))
        (when (and changed (clairn/css:restyle-containers engine changed))
          (layout-page page)
          t)))))

;;; ---- scroll and view progress timelines (animation-timeline: scroll(),
;;; view(), the names of scroll-timeline and view-timeline; animation-range)

(defun scroll-container-element-p (element)
  (let ((style (clairn/dom:element-style element)))
    (and style
         (not (member (svref style clairn/css:+overflow-x+) '(:visible :clip)))
         (not (member (svref style clairn/css:+overflow-y+) '(:visible :clip))))))

(defun timeline-parent (node)
  "The parent element of NODE, through the hosts of shadow trees."
  (let ((p (clairn/dom:node-parent node)))
    (cond ((clairn/dom:element-p p) p)
          ((clairn/dom:document-fragment-p p) (clairn/dom:document-fragment-host p))
          (t nil))))

(defun scroll-timeline-source (element scroller)
  "The element whose scrolling the scroll() timeline of ELEMENT follows,
or :ROOT for the page's."
  (let ((root (clairn/dom:document-element (clairn/dom:node-document element))))
    (ecase scroller
      (:root :root)
      (:self (if (eq element root) :root element))
      (:nearest (loop for p = (timeline-parent element) then (timeline-parent p)
                      while (and p (not (eq p root)))
                      when (scroll-container-element-p p) return p
                      finally (return :root))))))

(defun nth-item (list i default)
  (if (consp list) (nth (mod i (length list)) list) default))

(defun declared-timeline (element name)
  "The timeline that ELEMENT names NAME: (:scroll SOURCE AXIS) for its
scroll-timeline-name, (:view AXIS INSET) for its view-timeline-name; or NIL."
  (let ((style (clairn/dom:element-style element)))
    (when style
      (let ((i (position name (svref style clairn/css:+scroll-timeline-name+)
                         :test #'equal)))
        (when i
          (return-from declared-timeline
            (list :scroll element
                  (nth-item (svref style clairn/css:+scroll-timeline-axis+) i :block)))))
      (let ((i (position name (svref style clairn/css:+view-timeline-name+) :test #'equal)))
        (when i
          (list :view (nth-item (svref style clairn/css:+view-timeline-axis+) i :block)
                (nth-item (svref style clairn/css:+view-timeline-inset+) i '(:auto :auto))))))))

(defun named-timeline (element name)
  "The timeline named NAME for ELEMENT and the element that declares it:
that of ELEMENT or of its nearest ancestor that names one so, or that of
the one element under the nearest ancestor whose timeline-scope has NAME."
  (loop for p = element then (timeline-parent p)
        while p
        do (let ((timeline (declared-timeline p name)))
             (when timeline (return (values timeline p))))
           (let ((style (clairn/dom:element-style p)))
             (when (and style (member name (let ((scope (svref style clairn/css:+timeline-scope+)))
                                             (and (consp scope) scope))
                                      :test #'equal))
               (let ((found '()))
                 (clairn/dom:do-descendants (d p)
                   (when (and (clairn/dom:element-p d) (declared-timeline d name))
                     (push d found)))
                 (return (and found (null (rest found))
                              (values (declared-timeline (first found) name) (first found)))))))))

(defun scroller-geometry (page source across)
  "How far SOURCE (an element or :ROOT) is scrolled along the axis (ACROSS:
horizontally), how far it can be scrolled, the size of its scrollport and
where its content starts on the page (scrolled); NIL when it is not a
scroll container."
  (if (eq source :root)
      (let ((viewport (page-boxes page)))
        (and viewport
             (if across
                 (values (page-scroll-x page)
                         (- (clairn/layout:box-scroll-width viewport) (page-width page))
                         (page-width page) 0d0)
                 (values (page-scroll-y page)
                         (- (clairn/layout:box-scroll-height viewport) (page-height page))
                         (page-height page) 0d0))))
      (let ((box (clairn/dom:element-box source)))
        (and box (scroll-container-element-p source)
             (not (member (clairn/layout:box-kind box) '(:inline :text :br)))
             (multiple-value-bind (content-width content-height)
                 (clairn/layout:box-scroll-extent box)
               (multiple-value-bind (sx sy) (clairn/layout:box-scroll-offset box)
                 (multiple-value-bind (x y)
                     (clairn/layout:element-rect source :scroll-x (page-scroll-x page)
                                                        :scroll-y (page-scroll-y page)
                                                        :transforms nil)
                   (if across
                       (let ((port (- (clairn/layout:box-width box)
                                      (clairn/layout:box-border-left box)
                                      (clairn/layout:box-border-right box))))
                         (values sx (- content-width port) port
                                 (- (+ x (clairn/layout:box-border-left box)) sx)))
                       (let ((port (- (clairn/layout:box-height box)
                                      (clairn/layout:box-border-top box)
                                      (clairn/layout:box-border-bottom box))))
                         (values sy (- content-height port) port
                                 (- (+ y (clairn/layout:box-border-top box)) sy)))))))))))

(defun view-range (name pos size port)
  "The scroll offsets where the range NAME of a view timeline starts and
ends, for a subject at POS (in the content of its scroll container) of
SIZE in a scrollport of PORT."
  (let ((contain-start (min (- (+ pos size) port) pos))
        (contain-end (max pos (- (+ pos size) port))))
    (ecase name
      ((nil :cover) (values (- pos port) (+ pos size)))
      (:contain (values contain-start contain-end))
      (:entry (values (- pos port) contain-start))
      (:exit (values contain-end (+ pos size)))
      (:entry-crossing (values (- pos port) (+ (- pos port) size)))
      (:exit-crossing (values pos (+ pos size))))))

(defun range-offset (boundary end-p range-fn)
  "The scroll offset of BOUNDARY (an item of animation-range-start, or of
-end with END-P), RANGE-FN giving the offsets of a named range."
  (if (eq boundary :normal)
      (nth-value (if end-p 1 0) (funcall range-fn nil))
      (destructuring-bind (name offset) boundary
        (multiple-value-bind (from to) (funcall range-fn name)
          (let ((offset (or offset (list :pct (if end-p 100 0)))))
            (+ from (clairn/css:timeline-offset-px offset (- to from))))))))

(defun timeline-progress (page element timeline range)
  "How far TIMELINE of ELEMENT (an item of animation-timeline) is in RANGE
(START . END): 0 at its start, 1 at its end; NIL when the timeline is
inactive, :UNRESOLVED for a name that no timeline has.  From the last
layout."
  (multiple-value-bind (timeline owner)
      (if (stringp timeline) (named-timeline element timeline) (values timeline element))
    (unless timeline
      (return-from timeline-progress :unresolved))
    (when (and (consp timeline) (eq (first timeline) :scroll))
      ;; (scroll(): its scroller; a named one: the element that names it)
      (let ((source (second timeline)))
        (setf timeline (list :scroll (if (keywordp source)
                                         (scroll-timeline-source owner source)
                                         (scroll-timeline-source source :self))
                             (third timeline)))))
    (when (consp timeline)
      (let* ((view (eq (first timeline) :view))
             (across (member (if view (second timeline) (third timeline)) '(:inline :x)))
             (source (if view (scroll-timeline-source owner :nearest) (second timeline))))
        (multiple-value-bind (offset max port start) (scroller-geometry page source across)
          (when (and offset (if view (>= max 0d0) (>= max 1d0)))
            (let ((range-fn
                    (if view
                        (multiple-value-bind (x y w h)
                            (clairn/layout:element-rect owner :scroll-x (page-scroll-x page)
                                                              :scroll-y (page-scroll-y page)
                                                              :transforms nil)
                          ;; (where the subject is in the content of the
                          ;; scroll container, the scrollport less the insets)
                          ;; (an inset auto: the scroll container's scroll-padding)
                          (let* ((inset (third timeline))
                                 (paddings (multiple-value-list
                                            (clairn/layout:element-scroll-paddings
                                             (if (eq source :root)
                                                 (clairn/dom:document-element
                                                  (page-document page))
                                                 source)
                                             port port)))
                                 (inset-start (inset-px (first inset) port
                                                        (nth (if across 3 0) paddings)))
                                 (inset-end (inset-px (second inset) port
                                                      (nth (if across 1 2) paddings)))
                                 (pos (- (if across x y) start inset-start))
                                 (size (if across w h))
                                 (port (- port inset-start inset-end)))
                            (lambda (name) (view-range name pos size port))))
                        (lambda (name) (declare (ignore name)) (values 0d0 max)))))
              (let ((from (range-offset (car range) nil range-fn))
                    (to (range-offset (cdr range) t range-fn)))
                (and (> (- to from) 1d-6)
                     (/ (- offset from) (- to from)))))))))))

(defun inset-px (inset port auto)
  "The px of an INSET of a view timeline in PORT; AUTO for auto."
  (cond ((eq inset :auto) auto)
        (t (clairn/css:timeline-offset-px inset port))))

(defparameter *container-query-passes* 4
  "How many times a page is laid out again because the sizes of its query
containers changed the styles of their contents.")

(defvar *partial-layout* t
  "When true, a page whose changes are in a few blocks has only those laid
out again (CLAIRN/LAYOUT:RELAYOUT-PARTS).")

(defvar *verify-partial-layout* (and (clairn/platform:getenv "CLAIRN_VERIFY_PARTIAL") t)
  "When true, each layout of parts is checked against a layout of the whole
document (which is then kept): the elements whose boxes differ are
printed.  (CLAIRN_VERIFY_PARTIAL in the environment.)")

(defun element-rects (document)
  (let ((rects '()))
    (clairn/dom:do-descendants (node document)
      (when (clairn/dom:element-p node)
        (push (cons node (multiple-value-list (clairn/layout:element-rect node))) rects)))
    (nreverse rects)))

(defun verify-partial-layout (page viewport)
  "The whole document of PAGE laid out again, compared with VIEWPORT (where
its parts were laid out): the elements placed otherwise are printed."
  (let* ((document (page-document page))
         (partial (element-rects document))
         (whole (clairn/layout:layout-document document (page-engine page)
                                               :width (page-width page)
                                               :height (page-height page)
                                               :scroll-x (page-scroll-x page)
                                               :scroll-y (page-scroll-y page)))
         (differ (loop for (node . rect) in partial
                       for again = (multiple-value-list (clairn/layout:element-rect node))
                       unless (every (lambda (a b) (or (and (null a) (null b))
                                                       (and a b (< (abs (- a b)) 0.01))))
                                     rect again)
                         collect (list node rect again))))
    (declare (ignore viewport))
    (when differ
      (format *error-output* "~&; partial layout of ~A differs in ~D elements~%"
              (clairn/url:url-string (page-url page)) (length differ))
      (loop for (node rect again) in differ
            repeat 5
            do (format *error-output* ";   ~A ~A: ~{~,1F~^ ~} instead of ~{~,1F~^ ~}~%"
                       (clairn/dom:element-local-name node)
                       (or (clairn/dom:get-attribute node "class") "")
                       rect again)))
    whole))

(defvar *reuse-paint* t
  "When true, the boxes that did not change paint the items they painted
before (see CLAIRN/PAINT::PAINT-CHILD-KEPT).")

(defvar *verify-reused-paint* (and (clairn/platform:getenv "CLAIRN_VERIFY_PAINT") t)
  "When true, each painting that used items of the last one is checked
against one that does not: a difference is printed.  (CLAIRN_VERIFY_PAINT
in the environment.)")

(defun verify-reused-paint (page items)
  (let ((fresh (let ((clairn/paint:*reuse-paint* nil))
                 (clairn/paint:paint-document (page-boxes page)))))
    (unless (equalp items fresh)
      (let ((at (mismatch items fresh :test #'equalp)))
        (format *error-output* "~&; painting with kept items of ~A differs at item ~D of ~D (~D): ~S instead of ~S~%"
                (clairn/url:url-string (page-url page)) at (length items) (length fresh)
                (and at (< at (length items))
                     (let ((item (aref items at))) (subseq item 0 (min 8 (length item)))))
                (and at (< at (length fresh))
                     (let ((item (aref fresh at))) (subseq item 0 (min 8 (length item))))))))))

(defvar *trace-partial-layout* (and (clairn/platform:getenv "CLAIRN_TRACE_PARTIAL") t)
  "When true, why a page is laid out whole instead of in parts is printed.
(CLAIRN_TRACE_PARTIAL in the environment.)")

(defun trace-whole-layout (reason)
  (when *trace-partial-layout*
    (format *error-output* "~&; partial layout given up: ~(~A~)~%" reason))
  nil)

(defun layout-page (page)
  "Lay out PAGE for its viewport.  Returns the :viewport box.  When the
sizes of query containers change what their container queries (and cq
units) say, the styles under them are computed again and the page is laid
out again (a few times at most)."
  (clairn/stages:with-stage (:layout)
    (layout-page-1 page)))

(defmacro with-cv-selection ((page) &body body)
  "Run BODY with the layout knowing where the selection of PAGE is (an
element with content-visibility: auto around it is relevant to the user)."
  (let ((p (gensym "PAGE")))
    `(let* ((,p ,page)
            (clairn/layout:*cv-selection-test*
              (and (page-window ,p)
                   (lambda (document)
                     (declare (ignore document))
                     (clairn/script:selection-intersection-test (page-window ,p))))))
       ,@body)))

(defun layout-page-1 (page)
  (install-native-hook page)            ; (native.lisp)
  (with-cv-selection (page)
    (layout-page-2 page)))

(defun layout-page-2 (page)
  (let* ((clairn/layout:*image-source* (lambda (element) (page-image page element)))
         (engine (page-engine page))
         (nodes (getf (page-data page) :layout-dirty-nodes))
         (old (page-boxes page))
         (viewport (if (and *partial-layout* old
                            (or (listp nodes) (trace-whole-layout :all-nodes))
                            (or (equal (getf (page-data page) :laid-out-size)
                                       (cons (page-width page) (page-height page)))
                                (trace-whole-layout :size))
                            (or (zerop (hash-table-count (clairn/css:engine-containers engine)))
                                (trace-whole-layout :container-queries))
                            (let ((clairn/layout/block::*trace-partial-layout* *trace-partial-layout*))
                              (clairn/layout:relayout-parts old engine nodes)))
                       (progn (incf (getf (page-data page) :partial-layouts 0))
                              (if *verify-partial-layout*
                                  (verify-partial-layout page old)
                                  old))
                       (clairn/layout:layout-document (page-document page) engine
                                                      :width (page-width page)
                                                      :height (page-height page)
                                                      :scroll-x (page-scroll-x page)
                                                      :scroll-y (page-scroll-y page)))))
    (remf (page-data page) :layout-dirty-nodes)
    (remf (page-data page) :layout-dirty-table)
    (remf (page-data page) :image-dirty-nodes)
    (loop repeat *container-query-passes*
          do (let* ((changed
                      (when (plusp (hash-table-count (clairn/css:engine-containers engine)))
                        ;; (the scroll state of a sticky box is where it sticks)
                        (setf (getf (page-data page) :boxes) viewport)
                        (clairn/layout:apply-sticky-positions
                         viewport (page-scroll-y page) (page-scroll-x page))
                        (page-container-changes page)))
                    (restyled (and changed (clairn/css:restyle-containers engine changed)))
                    ;; (animations on scroll() timelines: their scroll
                    ;; containers have been laid out)
                    (moved (progn (setf (getf (page-data page) :boxes) viewport)
                                  (clairn/css:scroll-timeline-changes engine))))
               (unless (or restyled (and moved (clairn/css:restyle-containers engine moved)))
                 (return))
               (load-images page)
               (setf viewport (clairn/layout:layout-document (page-document page) engine
                                                             :width (page-width page)
                                                             :height (page-height page)
                                                             :scroll-x (page-scroll-x page)
                                                             :scroll-y (page-scroll-y page)))))
    ;; (the elements with content-visibility: auto judged again: a layout of
    ;; parts does not)
    (setf viewport (clairn/layout:settle-content-visibility
                    viewport engine :scroll-x (page-scroll-x page) :scroll-y (page-scroll-y page)))
    ;; the layout puts boxes with position: sticky where they are at the
    ;; top of the page: put them where they stick at the current scrolling
    ;; (a page laid out again while scrolled must not move them back)
    (setf (getf (page-data page) :boxes) viewport
          (getf (page-data page) :laid-out-size) (cons (page-width page) (page-height page)))
    ;; (a new box tree: its scroll containers found now, with the layout of
    ;; the whole page, and not by the next frame, which may change one
    ;; line: NOTE-SCROLL-ANCHOR asks for them)
    (unless (eq viewport old)
      (scrollable-boxes viewport))
    (adjust-scroll-anchor page)
    ;; (and the scroll containers to where they are scrolled)
    (clairn/layout:apply-sticky-positions viewport (page-scroll-y page) (page-scroll-x page))
    viewport))

;;; ---- scroll anchoring
;;;
;;; As CSS Scroll Anchoring, for the page: before the styles and the layout
;;; are done again, an anchor is chosen among the boxes in view; when the
;;; new layout moves it (content above it grew, the window was resized),
;;; the page is scrolled by as much, so that what is read stays in place.
;;; The window takes up the new scroll (ADOPT-ANCHORED-SCROLL).  So for each
;;; scroll container scrolled down, with an anchor in its scrollport.  As
;;; Chrome, only in the block axis (vertically: the layout knows only
;;; horizontal writing modes).

(defparameter *anchor-suppressing-properties*
  (list clairn/css:+top+ clairn/css:+right+ clairn/css:+bottom+ clairn/css:+left+
        clairn/css:+position+ clairn/css:+transform+
        clairn/css:+width+ clairn/css:+height+
        clairn/css:+min-width+ clairn/css:+min-height+
        clairn/css:+max-width+ clairn/css:+max-height+
        clairn/css:+margin-top+ clairn/css:+margin-right+
        clairn/css:+margin-bottom+ clairn/css:+margin-left+
        clairn/css:+padding-top+ clairn/css:+padding-right+
        clairn/css:+padding-bottom+ clairn/css:+padding-left+)
  "A change of these on the anchor or around it suppresses the adjustment
(the suppression triggers): the page itself moved it.")

(defun anchor-style-values (node &optional scroller)
  "The values of *ANCHOR-SUPPRESSING-PROPERTIES* on NODE and the elements
around it (up to the element SCROLLER, when given)."
  (let ((values '()))
    (do ((e node (clairn/dom:node-parent e)))
        ((null e))
      (when (clairn/dom:element-p e)
        (let ((style (clairn/dom:element-style e)))
          (push (and style
                     (mapcar (lambda (index) (svref style index))
                             *anchor-suppressing-properties*))
                values)))
      (when (eq e scroller) (return)))
    values))

(defun anchor-candidate (box vx vy vw vh)
  "What the anchor node selection does with BOX: :skip it, :continue into
its children (an inline or anonymous box), :constrain (it is partly in
view: an anchor among its children, else BOX), or :return it (in view)."
  (let ((style (clairn/layout:box-style box))
        (kind (clairn/layout:box-kind box))
        (node (clairn/layout:box-node box)))
    (cond
      ((member kind '(:br :marker)) :skip)
      ((and style (member (svref style clairn/css:+position+) '(:fixed :sticky :-webkit-sticky)))
       :skip)
      ((and style (not (eq kind :text))
            (eq (svref style clairn/css:+overflow-anchor+) :none))
       :skip)
      ((or (null node) (clairn/layout:box-pseudo box)) :continue)
      ((eq kind :inline) :continue)
      (t
       (multiple-value-bind (x y w h) (clairn/layout:box-absolute-rect box)
         (cond ((not (and (plusp w) (plusp h)))
                ;; (an empty box whose content overflows it)
                (if (and (not (eq kind :text)) (clairn/layout:box-children box)
                         (not (clairn/layout:box-clips-p box)))
                    :continue
                    :skip))
               ((or (>= x (+ vx vw)) (<= (+ x w) vx) (>= y (+ vy vh)) (<= (+ y h) vy)) :skip)
               ((or (eq kind :text)
                    (clairn/layout:box-scrollable-p box)
                    (and (>= x vx) (>= y vy) (<= (+ x w) (+ vx vw)) (<= (+ y h) (+ vy vh))))
                :return)
               (t :constrain)))))))

(defun find-scroll-anchor (viewport vx vy vw vh)
  "The box of the anchor node among the boxes of VIEWPORT shown in the
view VX, VY, VW, VH (page coordinates), or NIL."
  ;; (a loop, not a recursion: frames of (constraining box . children left))
  (let ((stack (list (cons nil (clairn/layout:box-children viewport)))))
    (loop
      (when (null stack) (return nil))
      (let ((frame (car stack)))
        (if (null (cdr frame))
            (progn (pop stack)
                   (when (car frame) (return (car frame))))
            (let ((box (pop (cdr frame))))
              (ecase (anchor-candidate box vx vy vw vh)
                (:return (return box))
                (:continue (push (cons nil (clairn/layout:box-children box)) stack))
                (:constrain (push (cons box (clairn/layout:box-children box)) stack))
                (:skip nil))))))))

(defun scroll-anchor-excluded-p (node &optional scroller)
  "True when NODE cannot be the anchor with the new styles: it or an
element around it (up to the element SCROLLER, when given) has
overflow-anchor: none, or is fixed or sticky."
  (do ((e node (clairn/dom:node-parent e)))
      ((null e) nil)
    (when (clairn/dom:element-p e)
      (let ((style (clairn/dom:element-style e)))
        (when (and style
                   (or (eq (svref style clairn/css:+overflow-anchor+) :none)
                       (and (not (eq e scroller))
                            (member (svref style clairn/css:+position+)
                                    '(:fixed :sticky :-webkit-sticky)))))
          (return t))))
    (when (eq e scroller) (return nil))))

(defun scroller-view (box)
  "The scrollport of the scroll container BOX in page coordinates: x, y,
width, height (its padding box)."
  (multiple-value-bind (x y w h) (clairn/layout:box-absolute-rect box)
    (values (+ x (clairn/layout:box-border-left box)) (+ y (clairn/layout:box-border-top box))
            (- w (clairn/layout:box-border-left box) (clairn/layout:box-border-right box))
            (- h (clairn/layout:box-border-top box) (clairn/layout:box-border-bottom box)))))

(defun scrollable-boxes (viewport)
  "The scroll containers among the boxes of VIEWPORT (laid out), found once."
  (let ((cached (getf (clairn/layout:box-plist viewport) :scrollers)))
    (if (and cached (eql (car cached) clairn/layout:*box-styles-generation*))
        (cdr cached)
        (let ((boxes '()))
          (clairn/layout:do-boxes (box viewport)
            (when (clairn/layout:box-scrollable-p box)
              (push box boxes)))
          (setf boxes (nreverse boxes))
          (setf (getf (clairn/layout:box-plist viewport) :scrollers)
                (cons clairn/layout:*box-styles-generation* boxes))
          boxes))))

(defun note-scroller-anchors (viewport)
  "The anchors of the scroll containers among the boxes of VIEWPORT that
are scrolled away from the start of their block axis: a list of
(element node position styles axis), POSITION the anchor's top (AXIS :y)
or, in a vertical writing mode, its left (:x) relative to the scroll
container's."
  (let ((anchors '()))
    (dolist (box (scrollable-boxes viewport))
      (when (and (multiple-value-bind (sx sy) (clairn/layout:box-scroll-offset box)
                   (if (vertical-box-p box) (/= 0 sx) (plusp sy)))
                 (not (eq (svref (clairn/layout:box-style box) clairn/css:+overflow-anchor+)
                          :none)))
        (multiple-value-bind (vx vy vw vh) (scroller-view box)
          (let ((anchor (and (plusp vw) (plusp vh)
                             (find-scroll-anchor box vx vy vw vh))))
            (when (and anchor (clairn/layout:box-node anchor))
              (let ((element (clairn/layout:box-node box))
                    (node (clairn/layout:box-node anchor)))
                (push (list element node
                            (anchor-offset anchor box (if (vertical-box-p box) :x :y))
                            (anchor-style-values node element)
                            (if (vertical-box-p box) :x :y))
                      anchors)))))))
    anchors))

(defun vertical-box-p (box)
  "True when BOX is in a vertical writing mode: its block axis is across."
  (let ((style (clairn/layout:box-style box)))
    (and style (clairn/css:vertical-writing-mode-p (svref style clairn/css:+writing-mode+)))))

(defun anchor-offset (anchor box axis)
  "Where ANCHOR is in BOX along AXIS (:x or :y), in px."
  (multiple-value-bind (ax ay) (clairn/layout:box-absolute-rect anchor)
    (multiple-value-bind (bx by) (clairn/layout:box-absolute-rect box)
      (if (eq axis :x) (- ax bx) (- ay by)))))

(defun adjust-scroller-anchors (page anchors)
  "After the layout of PAGE: scroll each scroll container of ANCHORS (of
NOTE-SCROLLER-ANCHORS) by as much as its anchor moved in it."
  (loop for (element node old styles axis) in anchors
        do (let ((box (and (clairn/dom:connected-p element) (clairn/dom:element-box element)))
                 (anchor (and (clairn/dom:connected-p node) (node-box node))))
             (when (and box anchor (clairn/layout:box-scrollable-p box)
                        (not (eq (svref (clairn/layout:box-style box) clairn/css:+overflow-anchor+)
                                 :none))
                        (equalp styles (anchor-style-values node element))
                        (not (scroll-anchor-excluded-p node element))
                        ;; (the anchor is still in the scroll container)
                        (do ((b anchor (clairn/layout:box-parent b)))
                            ((null b) nil)
                          (when (eq b box) (return t))))
               (let ((delta (- (anchor-offset anchor box axis) old)))
                 (when (and (> (abs delta) 0.01d0)
                            (if (eq axis :x)
                                (clairn/layout:scroll-box-by box delta 0d0)
                                (clairn/layout:scroll-box-by box 0d0 delta))
                            (page-window page))
                   (clairn/script:note-element-scroll element (page-window page))))))))

(defun note-scroll-anchor (page)
  "Before PAGE is styled and laid out again: choose the anchor (when the
page is scrolled down), and keep where it is and the styles around it."
  (remf (page-data page) :scroll-anchor)
  (remf (page-data page) :scroller-anchors)
  (let ((viewport (page-boxes page))
        (size (getf (page-data page) :laid-out-size)))
    (when (and viewport size)
      (let ((anchors (note-scroller-anchors viewport)))
        (when anchors
          (setf (getf (page-data page) :scroller-anchors) anchors))))
    (when (and viewport size
               (if (vertical-page-p viewport)
                   (/= 0 (page-scroll-x page))
                   (plusp (page-scroll-y page))))
      (let ((box (find-scroll-anchor viewport (page-scroll-x page) (page-scroll-y page)
                                     (car size) (cdr size))))
        (when (and box (clairn/layout:box-node box))
          (let ((node (clairn/layout:box-node box)))
            (multiple-value-bind (x y) (clairn/layout:box-absolute-rect box)
              (setf (getf (page-data page) :scroll-anchor)
                    (if (vertical-page-p viewport)
                        (list node x (anchor-style-values node) :x)
                        (list node y (anchor-style-values node) :y))))))))))

(defun vertical-page-p (viewport)
  "True when the root element of VIEWPORT is in a vertical writing mode:
its block axis, along which the page is anchored (as Chrome), is across."
  (let ((root (first (clairn/layout:box-children viewport))))
    (and root (vertical-box-p root))))

(defun node-box (node)
  "The box of the element or text NODE, or NIL."
  (if (clairn/dom:element-p node)
      (clairn/dom:element-box node)
      (let ((parent (do ((p (clairn/dom:node-parent node) (clairn/dom:node-parent p)))
                        ((or (null p) (clairn/dom:element-p p)) p))))
        (and parent (clairn/dom:element-box parent)
             (let ((stack (list (clairn/dom:element-box parent))))
               (loop
                 (when (null stack) (return nil))
                 (let ((b (pop stack)))
                   (when (and (eq (clairn/layout:box-node b) node)
                              (eq (clairn/layout:box-kind b) :text))
                     (return b))
                   (setf stack (append (clairn/layout:box-children b) stack)))))))))

(defun adjust-scroll-anchor (page)
  "After the layout of PAGE: scroll it by as much as the anchor moved,
unless the anchor went or the styles around it changed."
  (let ((anchor (getf (page-data page) :scroll-anchor))
        (scroller-anchors (getf (page-data page) :scroller-anchors)))
    (remf (page-data page) :scroll-anchor)
    (remf (page-data page) :scroller-anchors)
    (setf (getf (page-data page) :laid-out-size) (cons (page-width page) (page-height page)))
    (when scroller-anchors
      (adjust-scroller-anchors page scroller-anchors))
    (when anchor
      (destructuring-bind (node old styles axis) anchor
        (let ((box (and (clairn/dom:connected-p node) (node-box node))))
          (when (and box (equalp styles (anchor-style-values node))
                     (not (scroll-anchor-excluded-p node)))
            (multiple-value-bind (x y) (clairn/layout:box-absolute-rect box)
              (let ((delta (- (if (eq axis :x) x y) old)))
                (when (> (abs delta) 0.01d0)
                  (if (eq axis :x)
                      (let* ((viewport (page-boxes page))
                             (min-x (clairn/layout:viewport-min-scroll-x viewport))
                             (max-x (+ min-x (max 0d0 (- (clairn/layout:box-scroll-width viewport)
                                                         (page-width page))))))
                        (setf (page-scroll-x page)
                              (max min-x (min max-x (+ (page-scroll-x page) delta)))))
                      (setf (page-scroll-y page) (max 0d0 (+ (page-scroll-y page) delta))))
                  (setf (getf (page-data page) :scroll-anchored) t))))))))))

;;; ---- images

(defvar *image-cache* (make-hash-table :test 'equal)
  "URL string -> decoded image, or :failed.")

(defun fetch-image-resource (url-string referrer &optional site-for-cookies)
  "The response for the image at URL-STRING, requested by the document (or
style sheet) at REFERRER, under SITE-FOR-COOKIES (see fetch-resource)."
  (fetch-resource url-string :referrer referrer :site-for-cookies site-for-cookies
                             :destination :image))

(defun fetch-image (url-string &key referrer site-for-cookies (response nil response-p))
  "The decoded image at URL-STRING (cached), or NIL.  REFERRER: the URL of
the document (or style sheet) that shows it; SITE-FOR-COOKIES: as for
fetch-resource.  RESPONSE: the response to decode (of a service worker:
CONTROLLED-RESPONSE), not fetched; NIL for a network error."
  (let ((cached (and (not response-p) (gethash url-string *image-cache*))))
    (cond ((eq cached :failed) nil)
          (cached cached)
          (t
           (let* ((response (if response-p
                                response
                                (fetch-image-resource url-string referrer site-for-cookies)))
                  (image (and response
                              (< (clairn/net:response-status response) 400)
                              (handler-case
                               (let ((body (clairn/net:response-body response)))
                                 ;; (svg-text.lisp, svg-image.lisp)
                                 (add-svg-file-text
                                  (add-svg-file-images
                                   (or (svg-file-viewports-image body) ; (media.lisp)
                                       (clairn/platform:decode-image (expand-svg-file body)))
                                   body)
                                  body)) (error () nil)))))
             (setf (gethash url-string *image-cache*) (or image :failed))
             (when (and image (svg-octets-search "<svg" (clairn/net:response-body response)))
               (note-svg-source image (clairn/net:response-body response)))
             image)))))

(defvar *svg-sources* (make-hash-table :test 'eq)
  "Decoded image -> the octets of the SVG file it was rasterized from.")

(defvar *svg-scaled-cache* (make-hash-table :test 'equal)
  "(image width height) -> that image's SVG file rasterized at the size.")

(defvar *svg-proportions* (make-hash-table :test 'eq)
  "Decoded image -> the values of SVG-FILE-PROPORTIONS for its SVG file.")

(defun note-svg-source (image octets)
  (when (> (hash-table-count *svg-sources*) 2000)
    (clrhash *svg-sources*)
    (clrhash *svg-proportions*))
  (setf (gethash image *svg-sources*) octets))

(defun svg-image-proportions (image)
  "The values of SVG-FILE-PROPORTIONS for the SVG file that IMAGE was
decoded from; NIL when it is not of one."
  (let ((octets (gethash image *svg-sources*)))
    (when octets
      (multiple-value-bind (known found) (gethash image *svg-proportions*)
        (values-list (if found
                         known
                         (setf (gethash image *svg-proportions*)
                               (multiple-value-list (svg-file-proportions octets))))))))) ; (media.lisp)

(defvar *svg-file-cache* (make-hash-table :test 'equal)
  "URL string (without a fragment) -> the document of the SVG file that a
<use> refers to, or :FAILED.")

(defun svg-file-url (element href)
  "The URL (with its fragment) of the element of another file that HREF of
the <use> ELEMENT names, or NIL.  As Chrome: only a file of the same origin."
  (unless (or (zerop (length href)) (char= (char href 0) #\#))
    (let* ((document (clairn/dom:node-document element))
           (url (resolve-url document href))
           (own (clairn/dom:document-url document)))
      (and url (clairn/url:url-p own)
           (member (clairn/url:url-scheme url) '("http" "https") :test #'string=)
           (string= (clairn/url:url-origin url) (clairn/url:url-origin own))
           (plusp (length (clairn/url:url-fragment url)))
           url))))

(defun svg-file-target (element href)
  "The element of another SVG file that HREF of the <use> ELEMENT names,
when the file is loaded (LOAD-SVG-FILES); or NIL."
  (let* ((url (svg-file-url element href))
         (document (and url (gethash (clairn/url:url-string url :fragment nil)
                                     *svg-file-cache*))))
    (and document (not (eq document :failed))
         (clairn/dom:get-element-by-id document (clairn/url:url-fragment url)))))

(defun load-svg-files (document urls)
  "Fetch and parse the SVG files at URLS (strings) that <use> elements of
DOCUMENT refer to, those not loaded yet."
  (dolist (url (remove-if (lambda (url) (gethash url *svg-file-cache*)) urls))
    (let ((response (multiple-value-bind (response handled)
                        (controlled-response document url "image")
                      (if handled
                          response
                          (fetch-image-resource url (clairn/dom:document-url document)
                                                (document-site-for-cookies document))))))
      (setf (gethash url *svg-file-cache*)
            (or (and response
                     (< (clairn/net:response-status response) 400)
                     (svg-file-document (clairn/net:response-body response) url))
                :failed)))))

(defun svg-image-at-scale (image width height)
  "The SVG file that IMAGE was decoded from rasterized at WIDTH x HEIGHT
px (cached), as it is drawn; NIL when IMAGE is not of an SVG file or is
of that size already.  (A file drawn piece by piece, SVG-FILE-VIEWPORTS-
IMAGE, is drawn so again at the size.)"
  (let ((octets (gethash image *svg-sources*))
        (w (max 1 (round width))) (h (max 1 (round height))))
    (when (and octets
               (or (> (abs (- w (clairn/platform:image-width image))) 1)
                   (> (abs (- h (clairn/platform:image-height image))) 1))
               (<= (* w h) 16000000))
      (let ((key (list image w h)))
        (multiple-value-bind (cached found) (gethash key *svg-scaled-cache*)
          (if found
              cached
              (progn
                (when (> (hash-table-count *svg-scaled-cache*) 200)
                  (clrhash *svg-scaled-cache*))
                (setf (gethash key *svg-scaled-cache*)
                      (handler-case
                          (let ((pieces (svg-file-viewports-image octets w h))) ; (media.lisp)
                            (unless (eq pieces :too-costly)
                              (add-svg-file-text
                               (add-svg-file-images
                                (or pieces
                                    (clairn/platform:decode-svg (expand-svg-file octets) w h))
                                octets)
                               octets)))
                        (error () nil))))))))))

(defun element-image-url (document element)
  "The URL string of the image that ELEMENT (img, input type=image, the
poster of a video) shows, and its density (image px per CSS px: a srcset
candidate's)."
  (multiple-value-bind (src density)
      (if (and (eq (clairn/dom:element-namespace element) :html)
               (string= (clairn/dom:element-local-name element) "video"))
          ;; the video itself is not decoded: its poster frame is shown
          (values (clairn/dom:get-attribute element "poster") 1d0)
          ;; (media.lisp: srcset, <picture>; as Chrome, a candidate of a
          ;; higher density that is loaded is kept)
          (element-image-source
           element
           (lambda (src)
             (let* ((url (element-src-url document src))
                    (image (and url (gethash url *image-cache*))))
               (and image (not (eq image :failed)))))))
    (values (element-src-url document src) density)))

(defun element-src-url (document src)
  (let ((url (and src (plusp (length (strip-ascii-whitespace src)))
                  (resolve-url document src))))
    (when (and url (string= (clairn/url:url-scheme url) "http")
               (clairn/dom:document-url document)
               (string= (clairn/url:url-scheme (clairn/dom:document-url document)) "https"))
      ;; mixed content: an image of a secure page is fetched securely
      (setf url (clairn/url:copy-url url))
      (setf (clairn/url:url-scheme url) "https"))
    (and url (clairn/url:url-string url))))

(defun style-image-urls (style)
  "The images that the computed STYLE refers to: a list of (URL-string
. referrer), the referrer the URL string of the style sheet they are from,
or NIL (the document's)."
  (let ((urls '()))
    (flet ((add (image)
             (when (and (clairn/css:css-url-p image)
                        ;; (not url(#id): an element of the document)
                        (not (string-prefix-p "#" (clairn/css:css-url-string image))))
               (push (cons (clairn/css:css-url-string image) (clairn/css:css-url-referrer image))
                     urls))))
      (dolist (image (svref style clairn/css:+background-image+)) (add image))
      (dolist (image (svref style clairn/css:+mask-image+)) (add image))
      (add (svref style clairn/css:+list-style-image+)))
    urls))

(defun load-images (page &optional parts)
  "Fetch and decode the images of PAGE (several at a time), so that
layout knows their sizes.  PARTS: the nodes under which the tree or the
styles changed since the last time (the parts of a partial layout), only
whose subtrees are looked at; :NONE for none of them; NIL for all of the
document."
  (clairn/stages:with-stage (:images)
    (load-images-1 page parts)))

(defun image-search-roots (document parts)
  "The roots of the trees LOAD-IMAGES looks at: DOCUMENT, or the elements
of PARTS in it that are not inside another (a node of a shadow tree counts
as its host, whose shadow tree is looked at with it).  A part (:ONLY
. ELEMENT) is ELEMENT without its descendants: the second value lists those
not inside a root."
  (if (null parts)
      (list document)
      (let ((parts (if (eq parts :none) '() parts))
            (table (make-hash-table :test 'eq)) (elements '()) (singles '()))
        (dolist (part parts)
          (let ((node (if (consp part) (cdr part) part)))
            (loop while (and node (not (eq (clairn/dom:node-root node) document)))
                  do (let ((root (clairn/dom:node-root node)))
                       (setf node (and (clairn/dom:document-fragment-p root)
                                       (clairn/dom:document-fragment-host root)))))
            (when (clairn/dom:element-p node)
              (if (and (consp part) (eq node (cdr part)))
                  (push node singles)
                  (unless (gethash node table)
                    (setf (gethash node table) t)
                    (push node elements))))))
        (flet ((inside (element)
                 ;; (under one of the roots)
                 (loop for parent = (clairn/dom:node-parent element)
                         then (clairn/dom:node-parent parent)
                       while parent
                       thereis (gethash parent table))))
          (values (remove-if #'inside elements)
                  (let ((seen (make-hash-table :test 'eq)))
                    (remove-if (lambda (element)
                                 (or (gethash element table) (gethash element seen)
                                     (progn (setf (gethash element seen) t) nil)
                                     (inside element)))
                               singles)))))))

(defun load-images-1 (page &optional parts)
  (load-web-fonts page)                 ; (fonts.lisp) layout needs them too
  (setf *viewport-for-images* (cons (coerce (page-width page) 'double-float)
                                    (coerce (page-height page) 'double-float)))
  (let ((document (page-document page))
        (urls '())                    ; (URL-string . referrer or NIL)
        (svg-files '())               ; the URLs of the files <use> refers to
        ;; the document, then the shadow trees found in it (their elements
        ;; are not its descendants)
        (roots '()) (singles '())
        ;; (the images of the last style seen: many elements share theirs)
        (last-style nil) (last-urls '()))
   (flet ((visit (node)
      (let ((shadow (and (clairn/dom:element-p node)
                         (getf (clairn/dom:node-plist node) :shadow-root))))
        (when shadow (push shadow roots)))
      (when (and (clairn/dom:element-p node) (clairn/dom:element-style node))
        (when (and (eq (clairn/dom:element-namespace node) :html)
                   (let ((name (clairn/dom:element-local-name node)))
                     (or (eq name (load-time-value (clairn/dom:intern-name "img")))
                         (eq name (load-time-value (clairn/dom:intern-name "input")))
                         (eq name (load-time-value (clairn/dom:intern-name "video")))))
                   ;; (a lazy image waits to come near the viewport: style.lisp)
                   (not (getf (clairn/dom:node-plist node) :lazy-deferred)))
          (let ((url (element-image-url document node)))
            (when url (pushnew (list url) urls :test #'string= :key #'car))))
        (when (and (eq (clairn/dom:element-namespace node) :svg)
                   (string= (clairn/dom:element-local-name node) "image")
                   (not (clairn/platform:svg-image-supported-p)))
          ;; (svg-image.lisp: drawn on the picture of the <svg>)
          (let ((url (svg-image-url node document)))
            (when url (pushnew (list url) urls :test #'string= :key #'car))))
        (when (and (eq (clairn/dom:element-namespace node) :svg)
                   (string= (clairn/dom:element-local-name node) "use"))
          (let ((url (svg-file-url node (or (svg-image-href node) ""))))
            (when url
              (pushnew (clairn/url:url-string url :fragment nil) svg-files
                       :test #'string=))))
        (let ((style (clairn/dom:element-style node)))
          (unless (eq style last-style)
            (setf last-style style
                  last-urls (style-image-urls style))
            (dolist (url last-urls)
              (pushnew url urls :test #'string= :key #'car))))
        ;; (and the images of its pseudo-elements)
        (when (getf (clairn/dom:node-plist node) :pseudo-entries)
          (dolist (pseudo '(:before :after :marker))
            (let ((style (and (clairn/css:pseudo-may-show-images-p node pseudo)
                              (clairn/css:pseudo-style (page-engine page) node pseudo))))
              (when style
                (dolist (url (style-image-urls style))
                  (pushnew url urls :test #'string= :key #'car)))))))))
     (multiple-value-setq (roots singles) (image-search-roots document parts))
     (dolist (element singles) (visit element))
     (loop while roots
           do (let ((root (pop roots)))
                ;; (a part is looked at itself too)
                (when (clairn/dom:element-p root) (visit root))
                (clairn/dom:do-descendants (node root) (visit node)))))
    (load-svg-files document svg-files)
    (let ((new (remove-if (lambda (url)
                            (or (gethash (car url) *image-cache*)
                                ;; (the service worker of the document answers it)
                                (multiple-value-bind (response handled)
                                    (controlled-response document (car url) "image"
                                                         :referrer (cdr url))
                                  (when handled
                                    (fetch-image (car url) :response response))
                                  handled)))
                          urls)))
      ;; the files are fetched several at a time, then decoded one by one;
      ;; as Chrome, the Referer of an image of a style sheet is the sheet's URL
      (let ((referrer (clairn/dom:document-url document))
            (site (document-site-for-cookies document)))
        (clairn/platform:pmap (lambda (url)
                                (fetch-image-resource (car url) (or (cdr url) referrer) site))
                              new)
        (dolist (url new)
          (fetch-image (car url) :referrer (or (cdr url) referrer) :site-for-cookies site))))
    page))

(defun page-image (page element)
  "The decoded image of ELEMENT, when it is loaded, and its density (image
px per CSS px)."
  (multiple-value-bind (url density)
      (and (not (getf (clairn/dom:node-plist element) :lazy-deferred))
           (element-image-url (page-document page) element))
    (let ((image (and url (gethash url *image-cache*))))
      (and image (not (eq image :failed)) (values image density)))))

(defun cached-image (url-string)
  (let ((image (gethash url-string *image-cache*)))
    (and image (not (eq image :failed)) image)))

;;; ---- paint

(defun page-display-list (page) (getf (page-data page) :display-list))

(defvar *svg-css-engine* nil
  "The style engine whose author rules apply to the SVG being drawn: the
page's for an inline <svg>, one made of the <style> elements of an SVG
file; NIL for none (svg-paint.lisp).")

(defvar *svg-cache* (make-hash-table :test 'equal)
  "SVG text and size -> image.")

;;; True while the markup of an <svg> that has a box is written: the box
;;; is Clairn's, with the opacity of the root (its opacity attribute is a
;;; presentation attribute, ua.lisp), which the rasterizer would apply
;;; again (svg-markup, media.lisp).
(defvar *svg-root-box* nil)

;;; The text of an inline <svg> inherits the font of the page: for a
;;; rasterizer that draws the text (clysm), the root's attributes say it.
(defun svg-root-font-attributes (element style)
  (let ((families (remove :standard (svref style clairn/css:+font-family+)))
        (size (svref style clairn/css:+font-size+)))
    (concat
     (if (and families (not (clairn/dom:get-attribute element "font-family")))
         (format nil " font-family=\"~{~A~^, ~}\""
                 (mapcar (lambda (f)
                           (if (keywordp f)
                               (ascii-downcase (symbol-name f))
                               ;; a string in quotes (the quote is
                               ;; (code-char 39), a CSS escape inside)
                               (with-output-to-string (out)
                                 (write-char (code-char 39) out)
                                 (loop for c across f
                                       do (cond ((= (char-code c) 39) (write-string "\\27 " out))
                                                ((char= c #\&) (write-string "&amp;" out))
                                                ((char= c #\<) (write-string "&lt;" out))
                                                ((= (char-code c) 34) (write-string "&quot;" out))
                                                (t (write-char c out))))
                                 (write-char (code-char 39) out))))
                         families))
         "")
     (if (and (realp size) (not (clairn/dom:get-attribute element "font-size")))
         (format nil " font-size=\"~Fpx\"" (float size 1d0))
         ""))))

(defun svg-element-image (element style width height)
  "The inline <svg> ELEMENT rasterized at WIDTH x HEIGHT px (cached), or
at that size in device px when the page is zoomed."
  (let ((*svg-root-box* t))
    (let* ((zoom (let ((ratio clairn/css:*device-pixel-ratio*))
                   (if (<= (* width height ratio ratio) 16000000) ratio 1)))
           (zoomed-width (* width zoom)) (zoomed-height (* height zoom))
           (color (clairn/css:color-string (svref style clairn/css:+color+)))
           (fill (svref style clairn/css:+fill+)))
      (labels ((prepared (text)
                 ;; the root needs the namespace; colors come from CSS
                 (let* ((close (position #\> text))
                        (text (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                                      (if (search "xmlns:xlink" text) ""
                                          " xmlns:xlink=\"http://www.w3.org/1999/xlink\"")
                                      (if (and (clairn/css:color-p fill)
                                               (not (clairn/dom:get-attribute element "fill")))
                                          (format nil " fill=\"~A\"" (clairn/css:color-string fill))
                                          "")
                                      (format nil " color=\"~A\"" color)
                                      (svg-root-font-attributes element style)
                                      (subseq text 4 close)
                                      (subseq text close)))
                        (out (make-string-output-stream)) (start 0))
                   ;; currentColor is not known to every rasterizer
                   (loop
                     (let ((pos (search "currentColor" text :start2 start :test #'char-equal)))
                       (write-string text out :start start :end (or pos (length text)))
                       (if pos
                           (progn (write-string color out) (setf start (+ pos 12)))
                           (return))))
                   (get-output-stream-string out)))
               (rasterize (text)
                 (clairn/platform:decode-svg (string-to-utf8 text) zoomed-width zoomed-height))
               (zoomed-overlay (o)
                 (list* (first o) (second o)
                        (svg-multiply (list zoom 0d0 0d0 zoom 0d0 0d0) (third o))
                        (cdddr o)))
               (zoomed (segment)
                 ;; (a segment of SVG-MARKUP, its clips in device px)
                 (destructuring-bind (clip shapes &optional op overlays) segment
                   (list (svg-scale-clip clip zoom)
                         shapes
                         (if (eq (first op) :pop)
                             (cons :pop
                                   (mapcar (lambda (e)
                                             (if (eq (first e) :filter)
                                                 (list :filter (second e)
                                                       (svg-multiply
                                                        (list zoom 0d0 0d0 zoom 0d0 0d0)
                                                        (third e)))
                                                 e))
                                           (rest op)))
                             op)
                         (mapcar #'zoomed-overlay overlays))))
               (draw-overlay (layer o &optional clip)
                 (destructuring-bind (kind node matrix opacity &optional path viewport) o
                   (if (eq kind :image)
                       (draw-svg-image-element layer node matrix opacity
                                               (clairn/dom:node-document element) clip nil)
                       (draw-svg-text-placement
                        layer node matrix opacity path viewport
                        :fill (if (clairn/css:color-p fill) fill nil)
                        :color (svref style clairn/css:+color+)
                        :families (svref style clairn/css:+font-family+)
                        :size (svref style clairn/css:+font-size+))))))
        ;; (media.lisp: <use> is expanded, and the root is WIDTH x HEIGHT px
        ;; with its viewBox applied)
        (multiple-value-bind (markup segments late) (svg-markup element width height)
          (let* ((text (prepared markup))
                 ;; (TEXT has the font and the color that the text drawn over
                 ;; the picture inherits)
                 (key (list text (round zoomed-width) (round zoomed-height))))
            (multiple-value-bind (cached found) (gethash key *svg-cache*)
              (if found
                  cached
                  (progn
                    (when (> (hash-table-count *svg-cache*) 2000) (clrhash *svg-cache*))
                    (setf (gethash key *svg-cache*)
                          (handler-case
                              (let* ((document (clairn/dom:node-document element))
                                     (segmented (and (not (clairn/platform:svg-clip-supported-p))
                                                     (svg-segments-affordable-p
                                                      segments zoomed-width zoomed-height markup)))
                                     ;; the images drawn with the segments
                                     (overlaid (and segmented
                                                    (loop for s across segments
                                                          append (mapcar #'second (fourth s)))))
                                     (image
                                       (if segmented
                                           ;; the rasterizer does not clip: each
                                           ;; segment on its own, clipped here,
                                           ;; with the images and text in it
                                           ;; drawn over it
                                           (svg-segments-image
                                            (if (= zoom 1) segments (map 'vector #'zoomed segments))
                                            zoomed-width zoomed-height
                                            (lambda (i)
                                              (rasterize (prepared (svg-markup element width
                                                                               height i))))
                                            (lambda (layer overlays clip)
                                              (dolist (o overlays)
                                                (draw-overlay layer o clip))))
                                           (rasterize text))))
                                (when (and image (not (clairn/platform:svg-image-supported-p))
                                           (svg-has-image-p element))
                                  (draw-svg-images image element document overlaid))
                                (when image
                                  ;; the texts drawn over the picture (all of
                                  ;; them when it is in one piece)
                                  (dolist (o (append
                                              (and (not segmented)
                                                   (loop for s across segments
                                                         append (remove :image (reverse (fourth s))
                                                                        :key #'first)))
                                              late))
                                    (draw-overlay image (if (= zoom 1) o (zoomed-overlay o)))))
                                image)
                            (error () nil))))))))))))

(setf clairn/layout:*frame-hit-test*
      (lambda (element x y)
        (let ((page (handler-case (frame-page-laid-out element) (error () nil))))
          (and page (page-boxes page)
               ;; (X, Y in its viewport: the document may be scrolled)
               (clairn/layout:hit-test (page-boxes page) (+ x (page-scroll-x page))
                                       (+ y (page-scroll-y page))
                                       :scroll-x (page-scroll-x page)
                                       :scroll-y (page-scroll-y page))))))

(defvar *frame-depth* 0)

(defun frame-display-list (element)
  "The display list of the document in the iframe ELEMENT, or NIL; how far
it is scrolled, across and down, as two more values."
  (when (< *frame-depth* 3)
    (let ((*frame-depth* (1+ *frame-depth*)))
      (handler-case
       (let ((page (frame-page-laid-out element)))
         (and page (page-boxes page)
              (let ((items (paint-page page)))
                (and (plusp (length items))
                     (values items (page-scroll-x page) (page-scroll-y page))))))
        (error () nil)))))

(defun paint-page (page)
  "Lay out PAGE if needed and make its display list."
  (clairn/stages:with-stage (:paint)
    (paint-page-1 page)))

(defmacro with-paint-hooks ((page live) &body body)
  "Evaluate BODY with what painting PAGE needs (its images, frames,
canvases...); LIVE is bound to whether its animations move."
  `(let* ((,live (and (page-engine ,page)
                      (clairn/css:engine-animations-live (page-engine ,page))))
          (clairn/paint:*reuse-paint* *reuse-paint*)
          (clairn/paint:*image-for-url* #'cached-image)
          (clairn/paint:*svg-image* #'svg-element-image)
          (clairn/paint:*svg-mask* #'svg-css-mask)
          (clairn/paint:*image-at-scale* #'svg-image-at-scale)
          (clairn/paint:*svg-proportions* #'svg-image-proportions)
          (*svg-css-engine* (page-engine ,page))   ; (svg-paint.lisp)
          (clairn/paint:*frame-items* #'frame-display-list)
          (clairn/paint:*canvas-image* #'clairn/script:element-canvas-image)
          (clairn/paint:*video-image* #'clairn/script:element-video-image)
          (clairn/paint:*progress-phase* (and ,live (progress-phase)))
          (clairn/paint:*painted-indeterminate-progress* nil))
     ,@body))

(defun element-image-items (page element)
  "The display list of ELEMENT of PAGE alone (with what is in it), where
it is on the page: the picture of a dragged element.  NIL when it has no box."
  (let ((box (clairn/dom:element-box element)))
    (when (and box (page-boxes page))
      (with-paint-hooks (page live)
        (declare (ignorable live))
        (clairn/paint:paint-box-image box)))))

(defun paint-page-1 (page)
  ;; (a scroll container may have been scrolled: the animations on its
  ;; scroll() timeline follow)
  (when (or (note-scroll-timelines page) (page-window page))
    (page-flush page))
  (unless (page-boxes page) (layout-page page))
  ;; a scroll container may have scrolled: the sticky boxes in it follow
  (clairn/layout:apply-sticky-positions (page-boxes page) (page-scroll-y page) (page-scroll-x page))
  ;; (and what scroll-state() says)
  (refresh-scroll-states page)
  (setf (page-paint-dirty page) nil)
  (with-paint-hooks (page live)
    (prog1 (setf (getf (page-data page) :display-list)
                 (let ((items (clairn/paint:paint-document (page-boxes page))))
                   (when (and *verify-reused-paint* *reuse-paint*)
                     (verify-reused-paint page items))
                   items))
      ;; an indeterminate progress bar moves: paint again in a moment
      (setf (getf (page-data page) :moving-progress)
            (and live clairn/paint:*painted-indeterminate-progress*))
      (when (getf (page-data page) :moving-progress)
        (schedule-animation-tick page 40)))))

(defun progress-phase ()
  "Where the piece of an indeterminate progress bar is now: from 0 to 1
and back in 2 s."
  (let ((p (/ (mod (clairn/platform:current-time-ms) 2000) 1000d0)))
    (if (> p 1) (- 2 p) p)))
