;;;; Default actions (links, forms, check boxes, focus) and the events of
;;;; the user's input, which the window controller of the browser feeds in.

(defpackage :clairn/script/interaction
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host #:host-element-metric #:host-element-rect
                #:host-flush-layout #:host-reveal #:host-row-edge-caret
                #:host-scroll-position #:host-vertical-caret #:wdata #:window #:window-data
                #:window-closed #:window-document #:window-focus #:window-host #:window-js)
  (:import-from :clairn/script/binding #:call-helper #:frame-tree-windows #:jbool #:jnum #:js-entry
                #:js-list #:jstr #:str #:target #:unwrap #:unwrap-node #:with-window #:wrap)
  (:import-from :clairn/script/events #:*activation-hooks* #:dispatch-event #:event #:event-field
                #:event-target #:event-trusted #:fire-event #:lisp-value #:make-js-event #:now-ms
                #:type-listened-p)
  (:import-from :clairn/script/node #:cd-replace #:cd-units #:create-element #:document-window
                #:focus-element-1 #:focused-window #:in-main-document-p #:invalidate #:node-owner
                #:resolve-url #:set-focus-ancestors #:shadow-connected-p #:split-text #:window-active-element
                #:window-inside-p)
  (:import-from :clairn/script/element #:element-client-rect #:element-set-attribute #:flush-layout
                #:focused-element #:metric #:note-element-scroll #:queue-task
                #:release-pointer-capture #:request-rendering-update #:retarget-to-root #:round-px
                #:schedule-lazy-image-check #:top-window)
  (:import-from :clairn/script/html #:button-type #:close-dialog #:control-checked-p
                #:control-disabled-p #:control-form #:control-selection-changed #:control-value
                #:dialog-cancel #:element-draggable-p #:file-input-value
                #:focus-if-focusable #:focusable-p #:form-controls #:html-named-p #:input-file-list
                #:input-type #:label-control #:light-dismiss-pending-p #:opaque-ranges-value-set
                #:option-select #:option-selected-p #:option-text #:option-value
                #:popover-close-request #:popover-light-dismiss #:popover-pointer-target
                #:popover-target-activation #:radio-group #:request-submit #:reset-form
                #:sanitized-range-value #:select-options #:select-selected-option #:selection-range
                #:set-control-checked #:set-control-value #:set-input-files #:set-option-selected
                #:submit-form #:synthetic-click)
  (:import-from :clairn/script/style #:computed-longhand #:computed-style-vector #:entries-to-text
                #:make-style-decl #:parse-entries #:style-set-property)
  (:import-from :clairn/script/context #:context-link-click-fn #:current-url-string
                #:element-target #:follow-hyperlink #:link-open-flags #:navigate-target
                #:*navigation-source* #:*user-activation* #:navigate-to #:note-user-activation #:sandboxed-p #:target-self-p #:top-context)
  (:import-from :clairn/script/window #:focus-fragment-target #:focus-frame-from-script
                #:form-encode #:notify-popstate
                #:run-javascript-url #:set-current-url)
  (:import-from :clairn/script/range #:char-offset-units #:contained-p #:control-selected-text
                #:dom-range-end-node #:dom-range-end-offset #:dom-range-start-node
                #:dom-range-start-offset #:make-live-range #:partially-contained-p #:point-compare
                #:range-collapsed-p #:range-common-ancestor #:range-contents
                #:selection-enter-control #:selection-object #:selection-set
                #:selection-state-range #:selection-string #:units-offset-chars #:user-select-all
                #:word-bounds)
  (:import-from :clairn/script/opaque-range #:opaque-ranges-value-changed)
  (:import-from :clairn/script/net #:octets-object)
  (:import-from :clairn/script/loader #:restore-form-state)
  (:import-from :clairn/script/worker #:window-parent-window)
  (:import-from :clairn/dom #:blocking-modal #:child-elements #:children #:clone-node #:connected-p
                #:contains-p #:do-descendants #:document #:document-body #:document-content-type
                #:document-element #:document-fragment-host #:document-fragment-p #:document-p
                #:element #:element-box #:element-local-name #:element-namespace #:element-p
                #:element-state #:element-style #:find-element #:find-elements #:get-attribute
                #:has-attribute #:inert-p #:insert-before #:intern-name #:make-text #:node
                #:node-document #:node-first-child #:node-index #:node-next-sibling #:node-p
                #:node-parent #:node-plist #:node-root #:remove-attribute #:remove-node
                #:set-attribute #:set-text-content #:shadow-root-host #:text #:text-content
                #:text-data #:text-p)
  (:import-from :clairn/js #:js-array-to-list #:js-array-to-vector #:js-string #:lisp-string
                #:property)
  (:import-from :clairn/css)
  (:import-from :clairn/encoding)
  (:import-from :clairn/platform)
  (:import-from :clairn/url)
  (:export #:blur-focused #:caret-step #:choose-select-option #:close-select #:dispatch-key-event
           #:dispatch-mouse-event #:dispatch-simple-event #:file-paths #:fire-input-event
           #:focus-element #:focus-start #:keyboard-input #:manual-scroll-restoration-p
           #:navigation-focus-reset
           #:notify-layout-done #:notify-resize #:notify-scroll #:open-select #:pressed-node #:replace-selection
           #:run-animation-frames #:save-form-state #:select-option-labels #:set-caret
           #:set-hover-target #:take-hover-stale #:text-control-p #:user-choose-files #:user-click
           #:user-clipboard-key #:user-control-select-at #:user-control-select-to
           #:user-drag-cancel #:user-drag-image #:user-drag-outside-leave #:user-drag-outside-over
           #:user-drag-over #:user-drag-start #:user-draggable-at #:user-drop #:user-drop-files
           #:user-drop-text #:user-element-drag-start #:user-focus-window #:user-key
           #:user-mouse-down #:user-mouse-up #:user-point-in-control-selection-p
           #:user-resize-element
           #:user-point-in-selection-p #:user-type-text #:user-wheel #:window-frame-element
           #:word-end-after #:word-start-before)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; navigation.lisp, editing.lisp, composition.lisp (which import them from here).
  (:export #:block-element-p #:delete-edit-selection #:edit-host-input #:edit-selection
           #:editing-host-p #:editing-key #:editing-type #:find-editing-host #:finish-composition
           #:focus-editing-host #:insert-text-at-caret #:leaf-after #:leaf-before #:logical-arrow
           #:navigation-traverse #:navigation-traverse-commit #:placeholder-br-p
           #:set-edit-selection #:user-cancel-composition #:user-commit-composition
           #:window-composition))
(in-package :clairn/script/interaction)

;;; ---- activation behavior

(defun html-named-p (element &rest names)
  (and (element-p element) (eq (element-namespace element) :html)
       (member (element-local-name element) names :test #'string=)))

(defun summary-details (element)
  "The details element that the summary ELEMENT toggles, or NIL."
  (let ((parent (node-parent element)))
    (and (html-named-p element "summary")
         (html-named-p parent "details")
         (eq element (find-if (lambda (c) (html-named-p c "summary")) (child-elements parent)))
         parent)))

(defun svg-link-p (element)
  "True for an SVG a element (SVG: its href, or xlink:href, is a link)."
  (and (element-p element) (eq (element-namespace element) :svg)
       (string= (element-local-name element) "a")))

(defun link-href (element)
  "The URL that the link ELEMENT goes to, as written, or NIL."
  (or (get-attribute element "href")
      (and (svg-link-p element) (get-attribute element "xlink:href"))))

(defun activation-target-p (element)
  (cond ((or (html-named-p element "a" "area") (svg-link-p element))
         (and (link-href element) t))
        ((html-named-p element "button") (not (control-disabled-p element)))
        ((html-named-p element "input")
         ;; a dispatched click toggles a check box even when it is disabled
         (let ((type (input-type element)))
           (or (member type '("checkbox" "radio") :test #'string=)
               (and (not (control-disabled-p element))
                    (member type '("submit" "reset" "button" "image") :test #'string=)))))
        ((html-named-p element "label") t)
        ((html-named-p element "summary") (summary-details element))
        (t nil)))

(defun pre-activate (element)
  "The legacy-pre-activation behavior: a check box changes before the click
is dispatched.  Returns what CANCEL-ACTIVATION needs to undo it."
  (when (html-named-p element "input")
    (let ((type (input-type element)))
      (cond ((string= type "checkbox")
             (let ((old (control-checked-p element)))
               (set-control-checked element (not old))
               (list :checkbox old)))
            ((string= type "radio")
             (let ((old (find-if #'control-checked-p (radio-group element)))
                   (was (control-checked-p element)))
               (set-control-checked element t)
               (list :radio old was)))))))

(defun cancel-activation (element state)
  (case (first state)
    (:checkbox (set-control-checked element (second state)))
    (:radio
     (unless (third state) (set-control-checked element nil))
     (when (second state) (set-control-checked (second state) t)))))

(defun follow-link (element &optional user-new-context)
  "Follow the link ELEMENT in its target (context.lisp).  USER-NEW-CONTEXT:
the user asked for a new browsing context (:background, :foreground) with
a modifier key or the middle button (LINK-CLICK-NEW-CONTEXT)."
  ;; (the link is followed from the window of its document: one in a frame,
  ;; also when a script of the parent clicks it; its URL is resolved there,
  ;; and the frame's document is the referrer)
  (let ((href (link-href element))
        (download (and (not (svg-link-p element)) (get-attribute element "download")))
        (*window* (or (document-window (node-document element)) *window*)))
    (when href
      (if (and download (not user-new-context))
          ;; the browser saves the file; the page stays
          (let ((*navigation-source* (list :source element :user *user-activation*)))
            (navigate-to href :download download))
          (let ((url (resolve-url href (node-owner element))))
            (when url
              (follow-hyperlink element url :user-new-context user-new-context)))))))

(defun link-click-new-context (window &key middle ctrl shift alt meta)
  "How a link of WINDOW that the user clicked with the middle button
(MIDDLE) or modifier keys opens: NIL (as a click; a middle click: not at
all), :background or :foreground (a new browsing context).  The
application decides (the LINK-CLICK-FN of the browsing context)."
  (let ((context (top-context window)))
    (and context (or middle ctrl shift alt meta)
         (funcall (context-link-click-fn context)
                  :middle middle :ctrl ctrl :shift shift :alt alt :meta meta))))

(defun link-click-modifiers (element event)
  "The new browsing context that the trusted click EVENT on the link
ELEMENT asks for with its modifier keys (LINK-CLICK-NEW-CONTEXT), or NIL."
  (flet ((key (name) (eq (event-field event name nil) t)))
    (and (event-trusted event)
         (link-click-new-context (or (document-window (node-document element)) *window*)
                                 :ctrl (key "ctrlKey") :shift (key "shiftKey")
                                 :alt (key "altKey") :meta (key "metaKey")))))

(defun button-type (element)
  (if (html-named-p element "input")
      (input-type element)
      (let ((type (ascii-downcase (or (get-attribute element "type") "submit"))))
        (if (member type '("submit" "reset" "button") :test #'string=) type "submit"))))

;;; ---- the JSON viewer
;;;
;;; As Chrome, a JSON response is shown in a <pre>, under a bar with the
;;; Pretty-print checkbox in a closed shadow root (CLAIRN/BROWSER's
;;; JSON-DOCUMENT-HTML).  Checking it puts the pretty-printed JSON in the
;;; <pre> (the helper prettyJSON of the prelude); unchecking it, the text of
;;; the response again.

(defun json-viewer-checkbox-p (element)
  (let ((root (node-root element)))
    (and (document-fragment-p root)
         (let ((host (document-fragment-host root))
               (document (node-owner element)))
           (and (element-p host)
                (equal (get-attribute host "class") "json-formatter-container")
                (document-p document)
                (eq (node-parent host) (document-body document))
                (clairn/css:json-mime-type-p (document-content-type document)))))))

(defun json-viewer-pretty-print (checkbox)
  (let ((pre (find-if (lambda (e) (html-named-p e "pre"))
                      (child-elements (document-body (node-owner checkbox))))))
    (when pre
      (let* ((source (or (getf (node-plist pre) :json-source)
                         (setf (getf (node-plist pre) :json-source) (text-content pre))))
             (pretty (if (control-checked-p checkbox)
                         (call-helper "prettyJSON" (js-string source))
                         :null)))
        ;; (null when the text is not JSON)
        (set-text-content pre (if (eq pretty :null) source (lisp-string pretty)))))))

(defun activate (element event)
  (let ((*user-activation* (event-trusted event)))
    (activate-1 element event)))

(defun activate-1 (element event)
  (cond
    ((or (html-named-p element "a" "area") (svg-link-p element))
     ;; modifier keys with the click: the link may open in another browsing
     ;; context (the application decides); this window stays where it is
     (follow-link element (link-click-modifiers element event)))
    ((html-named-p element "input" "button")
     (let ((type (button-type element)))
       (cond ((member type '("checkbox" "radio") :test #'string=)
              (when (shadow-connected-p element)
                (fire-event element "input" :bubbles t :composed t)
                (fire-event element "change" :bubbles t))
              (when (json-viewer-checkbox-p element)
                (json-viewer-pretty-print element)))
             ((control-disabled-p element))   ; a listener may have disabled it
             ((member type '("submit" "image") :test #'string=)
              (let ((form (control-form element)))
                (when form (request-submit form element))))
             ((string= type "reset")
              (let ((form (control-form element)))
                (when (and form (fire-event form "reset" :bubbles t :cancelable t))
                  (reset-form form)))))
       (unless (member type '("checkbox" "radio") :test #'string=)
         (popover-target-activation element (event-target event)))))
    ((html-named-p element "label")
     (let ((control (label-control element))
           (target (event-target event)))
       (when (and control (not (control-disabled-p control))
                  (not (and (node-p target) (contains-p control target)))
                  ;; a click on a link or a button inside the label is theirs
                  (not (and (node-p target)
                            (do ((n target (node-parent n)))
                                ((or (null n) (eq n element)) nil)
                              (when (html-named-p n "a" "button" "input" "select" "textarea")
                                (return t))))))
         ;; (one that is not rendered, a checkbox with display: none, cannot
         ;; be focused)
         (when (and (html-named-p control "input" "textarea" "select" "button")
                    (focus-rendered-p control))
           (focus-element-1 control))
         (synthetic-click control))))
    ((html-named-p element "summary")
     (let ((details (summary-details element)))
       (when details
         ;; (the toggle event: DETAILS-ATTRIBUTE-CHANGED)
         (if (has-attribute details "open")
             (remove-attribute details "open")
             (set-attribute details "open" "")))))))

(setf *activation-hooks*
      (list #'activation-target-p #'pre-activate #'activate #'cancel-activation))

(defun mouse-fields (x y &key (button 0) (buttons 0) (detail 0) related ctrl shift alt meta
                            (view *window*) (screen-x x) (screen-y y))
  (list "clientX" (jnum x) "clientY" (jnum y) "screenX" (jnum screen-x) "screenY" (jnum screen-y)
        "button" button "buttons" buttons "detail" detail
        "view" (window-js view) "relatedTarget" (if related (wrap related) :null)
        "ctrlKey" (jbool ctrl) "shiftKey" (jbool shift) "altKey" (jbool alt)
        "metaKey" (jbool meta)))

(defun synthetic-click (element)
  "element.click()"
  (dispatch-event element
                  (make-js-event "PointerEvent" "click" :bubbles t :cancelable t :composed t
                                                        :trusted nil
                                                        :fields (mouse-fields 0 0 :detail 1))))

;;; ---- forms

(defstruct (form-file (:constructor make-form-file (name type bytes)))
  "A file in the entries of a form: its name, content type and octets."
  name type bytes)

(defun form-entries (form submitter)
  "The entries of FORM as a list of (name . value); the value is a string
or a FORM-FILE."
  (let ((array (call-helper "formEntries" (wrap form) (wrap submitter))))
    (mapcar (lambda (pair)
              (let ((v (js-array-to-vector pair)))
                (cons (str (svref v 0))
                      (if (> (length v) 2)
                          (make-form-file (str (svref v 1)) (str (svref v 3))
                                          (coerce (or (clairn/js:buffer-source-bytes (svref v 2))
                                                      (make-octets 0))
                                                  'octets))
                          (str (svref v 1))))))
            (js-array-to-list array))))

(defun newlines-to-crlf (string)
  "STRING with each line break (CR LF, a lone CR or a lone LF) made CR LF."
  (if (not (or (find #\Newline string) (find #\Return string)))
      string
      (with-output-to-string (out)
        (let ((n (length string)))
          (dotimes (i n)
            (let ((c (char string i)))
              (cond ((char= c #\Return)
                     (write-char #\Return out) (write-char #\Newline out)
                     (when (and (< (1+ i) n) (char= (char string (1+ i)) #\Newline))
                       (incf i)))
                    ((char= c #\Newline)
                     (write-char #\Return out) (write-char #\Newline out))
                    (t (write-char c out)))))))))

(defun multipart-name (name)
  "NAME in the Content-Disposition header of a multipart/form-data part."
  (with-output-to-string (out)
    (loop for c across name
          do (case c
               (#\Newline (write-string "%0A" out))
               (#\Return (write-string "%0D" out))
               (#\" (write-string "%22" out))
               (t (write-char c out))))))

(defun join-octets (chunks)
  "The octet vectors CHUNKS one after another in one vector."
  (let ((out (make-octets (reduce #'+ chunks :key #'length)))
        (i 0))
    (dolist (c chunks out)
      (replace out c :start1 i)
      (incf i (length c)))))

(defun encode-form-body (entries enctype)
  "The body (octets) of a form submitted with POST, and its content type.
ENTRIES have CR LF line breaks; a value is a string or a FORM-FILE."
  (cond
    ((string= enctype "multipart/form-data")
     (let ((boundary (format nil "----ClairnFormBoundary~36R~36R"
                             (random 100000000) (random 100000000)))
           (chunks '()))
       (flet ((text (string) (push (clairn/encoding:encode-utf8 string) chunks)))
         (dolist (entry entries)
           (let ((value (cdr entry)))
             (text (format nil "--~A~C~CContent-Disposition: form-data; name=\"~A\""
                           boundary #\Return #\Newline (multipart-name (car entry))))
             (cond ((form-file-p value)
                    ;; (HTML: multipart/form-data encoding) a file's part has
                    ;; its name and its type
                    (text (format nil "; filename=\"~A\"~C~CContent-Type: ~A~C~C~C~C"
                                  (multipart-name (form-file-name value)) #\Return #\Newline
                                  (form-file-type value) #\Return #\Newline #\Return #\Newline))
                    (push (form-file-bytes value) chunks)
                    (text (format nil "~C~C" #\Return #\Newline)))
                   (t
                    (text (format nil "~C~C~C~C~A~C~C" #\Return #\Newline #\Return #\Newline
                                  value #\Return #\Newline))))))
         (text (format nil "--~A--~C~C" boundary #\Return #\Newline)))
       (values (join-octets (nreverse chunks))
               (concat "multipart/form-data; boundary=" boundary))))
    ((string= enctype "text/plain")
     (values (clairn/encoding:encode-utf8
              (with-output-to-string (out)
                (dolist (entry entries)
                  (format out "~A=~A~C~C" (car entry) (cdr entry) #\Return #\Newline))))
             "text/plain"))
    (t (values (clairn/encoding:encode-utf8 (form-encode entries))
               "application/x-www-form-urlencoded"))))

(defun submit-form (form submitter &optional from-submit-button)
  (declare (ignorable from-submit-button))
  (let* ((window *window*)
         (action (or (and submitter (get-attribute submitter "formaction"))
                     (get-attribute form "action")
                     ""))
         (method (ascii-downcase (or (and submitter (get-attribute submitter "formmethod"))
                                     (get-attribute form "method")
                                     "get")))
         (enctype (ascii-downcase (or (and submitter (get-attribute submitter "formenctype"))
                                      (get-attribute form "enctype")
                                      "")))
         (url-string (resolve-url action (node-owner form)))
         (url (and url-string (clairn/url:parse-url url-string))))
    (cond
      ;; (HTML: a document sandboxed without allow-forms submits nothing)
      ((sandboxed-p :forms (document-window (node-owner form))))
      ;; (nor does a form whose document is not that of a window: it cannot
      ;; navigate, as a form of a document made by createHTMLDocument)
      ((let ((w (document-window (node-owner form))))
         (or (null w) (not (eq (window-document w) (node-owner form))))))
      ((string= method "dialog")
       (do ((p (node-parent form) (node-parent p)))
           ((null p))
         (when (html-named-p p "dialog")
           ;; closed with the value of the button that submitted the form
           (close-dialog p (and submitter (get-attribute submitter "value")))
           (return))))
      ((null url))
      ((string= (clairn/url:url-scheme url) "javascript")
       (queue-task (lambda () (run-javascript-url url-string))))
      (t
       ;; (HTML: the line breaks of names and values are CR LF when they are sent)
       ;; (HTML: other than multipart/form-data, a file is sent as its name)
       (let ((entries (mapcar (lambda (entry)
                                (let ((value (cdr entry)))
                                  (cons (newlines-to-crlf (car entry))
                                        (cond ((not (form-file-p value))
                                               (newlines-to-crlf value))
                                              ((and (string= method "post")
                                                    (string= enctype "multipart/form-data"))
                                               value)
                                              (t (newlines-to-crlf (form-file-name value)))))))
                              (form-entries form submitter))))
         (flet ((send (url &rest request)
                  ;; in the form's target (context.lisp): this window, a
                  ;; frame, another browsing context or a new one
                  (let* ((target (element-target form submitter))
                         ;; (the navigate event: the submitter or the form,
                         ;; and for a POST the data)
                         (source
                           (list :source (or submitter form) :form t :user *user-activation*
                                 ;; (whether the document had completely
                                 ;; loaded when it submitted itself)
                                 :loaded (and (target-self-p window target)
                                              (if (wdata :load-event-finished window) :yes :no))
                                 :form-data (if (and (string= method "post")
                                                     (not (wdata :scripts-off window)))
                                                (call-helper "formDataOf" (wrap form) (wrap submitter))
                                                :null)))
                         (plan (list :planned)))
                    ;; (HTML, plan to navigate: the navigation is done from
                    ;; a task; a later submission of the form replaces it)
                    (setf (getf (node-plist form) :planned-navigation) plan)
                    (queue-task
                     (lambda ()
                       (when (eq (getf (node-plist form) :planned-navigation) plan)
                         (remf (node-plist form) :planned-navigation)
                         (let ((*navigation-source* source))
                           (if (target-self-p window target)
                               (navigate-to url :request request)
                               (multiple-value-bind (noopener noreferrer)
                                   (link-open-flags form target)
                                 (apply #'navigate-target window target url
                                        :noopener noopener :noreferrer noreferrer request))))))
                     window))))
           (cond ((string= method "post")
                  (multiple-value-bind (body content-type) (encode-form-body entries enctype)
                    (send url-string :method "POST" :body body :content-type content-type)))
                 (t
                  (let ((copy (clairn/url:copy-url url)))
                    (setf (clairn/url:url-query copy) (form-encode entries))
                    (send (clairn/url:url-string copy)))))))))))

(defun request-submit (form submitter)
  "Submit FORM as the user does: the submit event first."
  (when (and (connected-p form)
             (fire-event form "submit" :iface "SubmitEvent" :bubbles t :cancelable t
                                       :fields (list "submitter" (wrap submitter))))
    (submit-form form submitter t)))

(defun reset-form (form)
  (dolist (control (form-controls form))
    (when (getf (node-plist control) :opaque-ranges)
      (opaque-ranges-value-set control))
    (remf (node-plist control) :value)
    (remf (node-plist control) :dirty-value)
    (when (getf (node-plist control) :checked)
      (remf (node-plist control) :checked)
      (setf (element-state control)
            (if (has-attribute control "checked")
                (logior (element-state control) clairn/css:+state-checked+)
                (logandc2 (element-state control) clairn/css:+state-checked+))))
    (when (html-named-p control "select")
      (dolist (o (select-options control)) (remf (node-plist o) :selected)))
    (when (getf (node-plist control) :files)
      (set-input-files control '()))
    (invalidate :control control)))

;;; ---- the files of <input type=file>
;;;
;;; The files an input has are JavaScript File objects, kept on the element
;;; (:files); the names (:file-names) are what the layout shows.  The user
;;; gives them with USER-CHOOSE-FILES (what an application's file chooser
;;; calls; the commands and the tests too) or by dropping them
;;; (USER-DROP-FILES).

(defparameter *file-name-types*
  '(("txt" . "text/plain") ("text" . "text/plain") ("html" . "text/html") ("htm" . "text/html")
    ("css" . "text/css") ("js" . "text/javascript") ("mjs" . "text/javascript")
    ("json" . "application/json") ("xml" . "text/xml") ("csv" . "text/csv")
    ("md" . "text/markdown") ("svg" . "image/svg+xml") ("png" . "image/png")
    ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg") ("gif" . "image/gif")
    ("webp" . "image/webp") ("avif" . "image/avif") ("bmp" . "image/bmp")
    ("ico" . "image/vnd.microsoft.icon") ("pdf" . "application/pdf")
    ("zip" . "application/zip") ("gz" . "application/gzip") ("wasm" . "application/wasm")
    ("mp3" . "audio/mpeg") ("wav" . "audio/wav") ("ogg" . "audio/ogg")
    ("mp4" . "video/mp4") ("webm" . "video/webm"))
  "The type of a file by the extension of its name, as Chrome gives File.type.")

(defun file-name-type (name)
  "The MIME type of a file named NAME, or \"\" when its extension is not known."
  (let ((dot (position #\. name :from-end t)))
    (or (and dot (cdr (assoc (ascii-downcase (subseq name (1+ dot))) *file-name-types*
                             :test #'string=)))
        "")))

(defun path-file (path)
  "A File of the file at PATH (a string), or NIL when it cannot be read."
  (let ((bytes (handler-case (clairn/platform:read-file-octets path) (error () nil))))
    (when bytes
      (let ((name (subseq path (1+ (or (position #\/ path :from-end t) -1)))))
        (call-helper "makeFile" (js-string name) (octets-object bytes)
                     (js-string (file-name-type name)) (js-string path))))))

(defun file-input-p (element)
  (and (html-named-p element "input") (string= (input-type element) "file")))

(defun set-input-files (element files)
  "Give the file input ELEMENT the list of Files FILES (no event)."
  (let ((plist (node-plist element)))
    (setf (getf plist :files) files
          (getf plist :file-list) nil
          (getf plist :file-names) (mapcar (lambda (f) (str (property f "name"))) files))
    (setf (node-plist element) plist))
  (invalidate :control element))

(defun input-file-list (element)
  "The FileList of the file input ELEMENT: the same object until its files change."
  (or (getf (node-plist element) :file-list)
      (setf (getf (node-plist element) :file-list)
            (call-helper "fileList" (js-list (getf (node-plist element) :files))))))

(defun file-input-value (element)
  "The value of a file input: the name of its first file after C:\\fakepath\\ (as browsers)."
  (let ((name (first (getf (node-plist element) :file-names))))
    (if name (concat "C:\\fakepath\\" name) "")))

(defun files-for-input (element files)
  "Of FILES, those that the file input ELEMENT takes: one unless it is multiple."
  (if (has-attribute element "multiple") files (and files (list (first files)))))

(defun choose-files (element files)
  "The user gave FILES to the file input ELEMENT: its files, then input and change."
  (set-input-files element (files-for-input element files))
  (fire-event element "input" :bubbles t :composed t)
  (fire-event element "change" :bubbles t))

(defun user-choose-files (window element paths)
  "The user chose the files at PATHS (strings) for the file input ELEMENT
of WINDOW, as with a file chooser (which an application shows; the
commands and the tests call this): its files, then input and change.
True when ELEMENT is a file input that is not disabled."
  (with-window (window)
    (when (and (file-input-p element) (not (control-disabled-p element)))
      (choose-files element (remove nil (mapcar #'path-file paths)))
      t)))

(defun user-drop-files (window node x y paths)
  "Files from outside the page (PATHS) are dropped on NODE (viewport
coordinates X, Y): drop when the last dragover was canceled or NODE is a
file input, whose files they become unless the drop is canceled (and
first dragenter and dragover, when they were not dragged over the page
before: USER-DRAG-OUTSIDE-OVER).  First value true when the page took
them; the second, when nothing there takes them, the path of the file to
open instead (as Chrome does)."
  (with-window (window)
    (let ((target (event-target-element node))
          (files (remove nil (mapcar #'path-file paths))))
      (cond
        ((or (null target) (null files))
         (user-drag-outside-leave window x y)
         (values nil nil))
        ((drop-outside window node x y files nil) (values t nil))
        (t (values nil (first paths)))))))

(defun user-drop-text (window node x y text &key index text-node offset)
  "TEXT from another application is dropped on NODE (viewport coordinates
X, Y): drop when the last dragover was canceled or NODE is editable,
where it goes unless the drop is canceled (INDEX: the character of the
value of the text control at the pointer; TEXT-NODE, OFFSET: those of
the editing host).  True when the page took it."
  (with-window (window)
    (drop-outside window node x y '() text :index index :text-node text-node :offset offset)))

(defun file-paths (window data)
  "The paths of the files of the DataTransfer DATA (of a drop): what the
application reads (a list of strings)."
  (with-window (window)
    (mapcar #'lisp-value (js-array-to-list (call-helper "filePaths" data)))))

;;; ---- the state of the form controls in the session history

;;; As Chrome: when a page is left, the values that the user (or a script)
;;; gave its form controls are kept with its history entry; going back to
;;; the entry loads the page again and gives them back, in a task after
;;; DOMContentLoaded and without events.  Not for passwords, hidden inputs
;;; and file inputs, nor with autocomplete=off.  The controls are matched as
;;; Chrome's FormController does: by the signature of their form (not its
;;; position, so that a form that the page has more or less the next time
;;; does not shift the others), their name and type, and their order.

(defun form-state-control-p (element)
  (and (html-named-p element "input" "select" "textarea")
       (not (and (html-named-p element "input")
                 (member (input-type element)
                         '("password" "hidden" "file" "submit" "reset" "button" "image")
                         :test #'string=)))
       (let ((autocomplete (or (get-attribute element "autocomplete")
                               (let ((form (control-form element)))
                                 (and form (get-attribute form "autocomplete"))))))
         (not (and autocomplete (ascii-equal (strip-ascii-whitespace autocomplete) "off"))))))

(defun form-state-control-type (element)
  "The type of ELEMENT as the state of the form controls names it (as the
type IDL attribute): an input's type, select-one, select-multiple, textarea."
  (cond ((html-named-p element "input") (input-type element))
        ((html-named-p element "select")
         (if (has-attribute element "multiple") "select-multiple" "select-one"))
        (t (element-local-name element))))

(defun form-signature (form)
  "As Chrome (FormSignature): the action URL of FORM without its query, and
the names of its first two named controls whose state is kept."
  (let* ((action (get-attribute form "action"))
         (url (and action (resolve-url action (node-owner form))))
         (parsed (and url (clairn/url:parse-url url)))
         (names (loop with count = 0
                      for control in (form-controls form)
                      for name = (get-attribute control "name")
                      while (< count 2)
                      when (and name (plusp (length name)) (form-state-control-p control))
                        collect name and do (incf count))))
    (when parsed (setf (clairn/url:url-query parsed) nil))
    (with-output-to-string (out)
      (when parsed (write-string (clairn/url:url-string parsed) out))
      (write-string " [" out)
      (dolist (name names) (write-string name out) (write-char #\Space out))
      (write-string "]" out))))

(defun form-state-controls (document)
  "The controls of DOCUMENT whose state is kept, each with its key, as
Chrome matches them: the key of its form (its signature and how many forms
before it had the same, or \"No owner\"), its name, its type and how many
came before it with the same of these."
  (let ((form-keys '()) (signatures '()) (counts '()) (result '()))
    (flet ((form-key (form)
             (cond ((null form) "No owner")
                   ((cdr (assoc form form-keys)))
                   (t (let* ((signature (form-signature form))
                             (entry (or (assoc signature signatures :test #'string=)
                                        (car (push (cons signature 0) signatures))))
                             (key (format nil "~A #~D" signature (cdr entry))))
                        (incf (cdr entry))
                        (push (cons form key) form-keys)
                        key)))))
      (do-descendants (d document)
        (when (and (element-p d) (form-state-control-p d))
          (let* ((key (list (form-key (control-form d))
                            (or (get-attribute d "name") "")
                            (form-state-control-type d)))
                 (entry (or (assoc key counts :test #'equal)
                            (car (push (cons key 0) counts)))))
            (push (cons (append key (list (cdr entry))) d) result)
            (incf (cdr entry))))))
    (nreverse result)))

(defun control-state (element)
  "What is kept of ELEMENT, or NIL when it has its first state."
  (let ((plist (node-plist element)))
    (cond ((html-named-p element "select")
           (when (some (lambda (o) (getf (node-plist o) :selected)) (select-options element))
             (list :selected (loop for o in (select-options element)
                                   for i from 0
                                   when (option-selected-p o) collect i))))
          ((member (input-type element) '("checkbox" "radio") :test #'string=)
           (when (getf plist :checked)
             (list :checked (control-checked-p element))))
          ((getf plist :value)
           (list :value (control-value element))))))

(defun save-form-state (window)
  "The state of the form controls of WINDOW's document, for its history entry."
  (with-window (window)
    (loop for (key . element) in (form-state-controls (window-document window))
          for state = (control-state element)
          when state collect (cons key state))))

(defun restore-form-state (window state)
  (with-window (window)
    (loop for (key . element) in (form-state-controls (window-document window))
          for saved = (cdr (assoc key state :test #'equal))
          when saved
            do (case (first saved)
                 (:value (set-control-value element (second saved)))
                 (:checked (set-control-checked element (second saved)))
                 (:selected
                  (loop for o in (select-options element)
                        for i from 0
                        do (setf (getf (node-plist o) :selected)
                                 (if (member i (second saved)) :yes :no)))
                  (when (in-main-document-p element) (invalidate :control element)))))))

;;; ---- focus

(defun tabindex-value (element)
  "The integer of the tabindex attribute of ELEMENT, or NIL (none, or not
an integer)."
  (let ((value (get-attribute element "tabindex")))
    (and value (parse-integer value :junk-allowed t))))

(defun focusable-p (element)
  "True when ELEMENT can be focused (focus(), a dialog, a fragment): by its
markup, or as a scroll container whose content overflows it."
  (or (focusable-by-markup-p element)
      (and (element-p element) (not (inert-p element))
           (scroll-container-focusable-p element))))

(defun scroll-container-focusable-p (element)
  "True when ELEMENT is a scroll container whose content overflows it in a
direction in which it scrolls (overflow auto or scroll), as Chrome (keyboard
focusable scrollers): it can be focused though it has no tabindex.  Not the
root and the body (the viewport scrolls for them)."
  (let ((document (node-owner element)))
    (and (not (eq element (document-element document)))
         (not (eq element (document-body document)))
         (let ((style (element-style element)))
           (and style
                (or (member (svref style clairn/css:+overflow-x+) '(:auto :scroll))
                    (member (svref style clairn/css:+overflow-y+) '(:auto :scroll)))
                (progn (flush-layout) (element-box element))
                (let ((style (element-style element)))
                  (flet ((scrolls (property scroll client)
                           (and (member (svref style property) '(:auto :scroll))
                                (> (round-px (metric element scroll))
                                   (round-px (metric element client))))))
                    (or (scrolls clairn/css:+overflow-x+ :scroll-width :client-width)
                        (scrolls clairn/css:+overflow-y+ :scroll-height :client-height)))))))))

(defun focusable-by-markup-p (element)
  "True when ELEMENT can be focused by what it is (a control, a link, a
tabindex, contenteditable, a summary, an iframe)."
  (and (element-p element)
       (not (inert-p element))
       (or (and (html-named-p element "input" "select" "textarea" "button")
                (not (control-disabled-p element))
                (not (and (html-named-p element "input") (string= (input-type element) "hidden"))))
           (and (html-named-p element "a" "area") (has-attribute element "href"))
           (tabindex-value element)
           (let ((v (get-attribute element "contenteditable")))
             (and v (not (ascii-equal v "false"))))
           (summary-details element)
           (html-named-p element "iframe"))))

(defun in-skipped-contents-p (element)
  "True when ELEMENT has no box because it is in the contents of an element
with content-visibility: auto that are skipped (the layout of CLAIRN/LAYOUT
keeps :cv-state on it): focused, that element is relevant to the user and
they are laid out."
  (do ((n (node-parent element) (node-parent n)))
      ((not (element-p n)) nil)
    (let ((style (element-style n)))
      (cond ((or (null style) (eq (svref style clairn/css:+display+) :none))
             (return nil))
            ((and (eq (svref style clairn/css:+content-visibility+) :auto)
                  (not (eq (getf (node-plist n) :cv-state) :relevant))
                  (element-box n))
             (return t))
            ((element-box n) (return nil))))))

(defun focus-rendered-p (element)
  "True when the user can reach ELEMENT to focus it: it is rendered (it has
a box and is visible) and not inert.  Without a layout (a window with no
browser), only display: none counts."
  (flush-layout)
  (and (not (inert-p element))
       (let ((style (element-style element))
             (root (document-element (node-owner element))))
         (cond ((html-named-p element "area") t)
               ((and root (element-box root))
                (and (or (element-box element) (in-skipped-contents-p element))
                     style
                     (not (eq (svref style clairn/css:+display+) :none))
                     (eq (svref style clairn/css:+visibility+) :visible)))
               (t (or (null style) (not (eq (svref style clairn/css:+display+) :none))))))))

(defun text-control-p (element)
  "True when the user can type into ELEMENT."
  (or (and (html-named-p element "textarea") (not (has-attribute element "readonly"))
           (not (control-disabled-p element)))
      (and (html-named-p element "input")
           (not (has-attribute element "readonly"))
           (not (control-disabled-p element))
           (member (input-type element)
                   '("text" "search" "tel" "url" "email" "password" "number" "date" "month"
                     "week" "time" "datetime-local")
                   :test #'string=))))

(defun selection-control-p (element)
  "True when ELEMENT is a text field or a textarea (read-only ones too): when
it has the focus, the selection of the document is in it."
  (or (html-named-p element "textarea")
      (and (html-named-p element "input")
           (member (input-type element)
                   '("text" "search" "tel" "url" "email" "password" "number")
                   :test #'string=))))

(defun commit-change (element)
  "Fire change on the text control ELEMENT when its value changed since the last commit."
  (when (and (text-control-p element) (connected-p element))
    (let ((value (control-value element))
          (before (getf (node-plist element) :committed-value :none)))
      (unless (or (eq before :none) (string= before value))
        (setf (getf (node-plist element) :committed-value) value)
        (fire-event element "change" :bubbles t)))))

(defun focus-element-1 (element &key scroll (visible :auto))
  "Move the focus to ELEMENT (NIL: nowhere), with the focus events.
SCROLL: ELEMENT is scrolled into view if it is not (Tab, focus()).
VISIBLE: whether ELEMENT matches :focus-visible (it shows a focus ring).
:AUTO, as Chrome: a text control does; another element does unless the
user last focused something with the pointer (and pressed no key since)."
  (when (and scroll element (connected-p element))
    (funcall (host-reveal (window-host *window*)) element))
  (let* ((window *window*)
         (old (window-focus window))
         (visible (if (eq visible :auto)
                      (or (and element (text-control-p element))
                          (not (wdata :pointer-focus window)))
                      visible)))
    (when (and (eq old element) element visible
               (not (logtest (element-state element) clairn/css:+state-focus-visible+)))
      (setf (element-state element)
            (logior (element-state element) clairn/css:+state-focus-visible+))
      (invalidate :state element :focus))
    (unless (eq old element)
      ;; (the Navigation API asks whether the focus moved during a navigation)
      (setf (wdata :focus-changes window) (1+ (or (wdata :focus-changes window) 0)))
      ;; (what is composed with an input method stays, as Chrome)
      (when (wdata :composition window)
        (finish-composition window))
      (when old
        (setf (element-state old)
              (logandc2 (element-state old)
                        (logior clairn/css:+state-focus+ clairn/css:+state-focus-visible+)))
        (when (in-main-document-p old) (invalidate :state old :focus))
        (set-focus-ancestors window nil)
        ;; as Chrome: a text field that loses the focus shows the start of
        ;; its value again
        (when (and (text-control-p old) (string= (element-local-name old) "input"))
          (remf (node-plist old) :scroll))
        (setf (window-focus window) nil)
        (when (connected-p old)
          (commit-change old)
          (fire-event old "blur" :iface "FocusEvent" :composed t
                                 :fields (list "relatedTarget" (wrap element)))
          (fire-event old "focusout" :iface "FocusEvent" :bubbles t :composed t
                                     :fields (list "relatedTarget" (wrap element)))))
      (when (and element (null (window-focus window)) (connected-p element))
        (setf (window-focus window) element)
        (set-focus-start element)
        (setf (element-state element)
              (logior (element-state element) clairn/css:+state-focus+
                      (if visible clairn/css:+state-focus-visible+ 0)))
        (set-focus-ancestors window element)
        (when (text-control-p element)
          (setf (getf (node-plist element) :committed-value) (control-value element)))
        (when (selection-control-p element)
          (selection-enter-control element))
        (when (editing-host-p element)
          (focus-editing-host element (wdata :pointer-focus window)))
        (invalidate :state element :focus)
        (fire-event element "focus" :iface "FocusEvent" :composed t
                                    :fields (list "relatedTarget" (wrap old)))
        (fire-event element "focusin" :iface "FocusEvent" :bubbles t :composed t
                                      :fields (list "relatedTarget" (wrap old)))))))

(defun shadow-hosts (node)
  "The hosts of the shadow trees that NODE is in, innermost first."
  (let ((hosts '()))
    (loop for host = (shadow-root-host (node-root node))
          while host
          do (push host hosts)
             (setf node host))
    (nreverse hosts)))

(defun set-focus-ancestors (window element)
  "The focus is on ELEMENT now (NIL: nowhere): as Chrome (CSS Scoping), the
hosts of the shadow trees that it is in match :focus, and it and its
ancestors in the flat tree :focus-within."
  (let ((old-hosts (wdata :focus-hosts window))
        (old-chain (wdata :focus-chain window))
        (hosts (and element (shadow-hosts element)))
        (chain (and element (flat-tree-element-chain element))))
    (flet ((change (e bit on)
             (unless (eq (logtest (element-state e) bit) on)
               (setf (element-state e) (if on
                                           (logior (element-state e) bit)
                                           (logandc2 (element-state e) bit)))
               (when (in-main-document-p e)
                 ;; (:focus-within: that state alone, which few rules look at)
                 (invalidate :state e (and (= bit clairn/css:+state-focus-within+)
                                           :focus-within))))))
      (dolist (e old-hosts)
        (unless (member e hosts) (change e clairn/css:+state-focus+ nil)))
      (dolist (e old-chain)
        (unless (member e chain) (change e clairn/css:+state-focus-within+ nil)))
      (dolist (e hosts) (change e clairn/css:+state-focus+ t))
      (dolist (e chain) (change e clairn/css:+state-focus-within+ t)))
    (setf (wdata :focus-hosts window) hosts
          (wdata :focus-chain window) chain)))

(defun retarget-to-root (node root)
  "NODE retargeted against ROOT (DOM): NODE, or the host of the shadow tree
that it is in, of the tree of ROOT; NIL when none is."
  (loop while node
        do (let ((r (node-root node)))
             (when (eq r root) (return node))
             (setf node (shadow-root-host r)))))

(defun set-focus-start (node)
  "The sequential focus navigation starting point is NODE now (HTML): Tab
goes on from there when nothing is focused."
  (setf (wdata :focus-start *window*) node))

(defun focus-start (window)
  "The sequential focus navigation starting point of WINDOW, or NIL."
  (let ((node (wdata :focus-start window)))
    (and node (connected-p node) node)))

(defun pressed-node (window)
  "What the user pressed last in WINDOW, or NIL: the keys that scroll start
from it when nothing is focused (as Chrome, also after a navigation to a
fragment moved the starting point of Tab)."
  (let ((node (wdata :pressed-node window)))
    (and node (connected-p node) node)))

(defun focus-fragment-target (window element)
  "A navigation to a fragment went to ELEMENT (as HTML and Chrome): it is
focused when it can be; otherwise nothing is, and Tab goes on from it."
  (with-window (window)
    (cond ((and (focusable-p element) (focus-rendered-p element))
           (focus-element-1 element))
          (t
           (focus-element-1 nil)
           (set-focus-start element)))))

;; (HTML, potentially reset the focus: after a navigation that the scripts
;; of the Navigation API intercepted)
(defun navigation-focus-reset (window)
  "Move the focus of WINDOW to the autofocus delegate of its document, or
its body, or its document element (the viewport when that cannot be
focused); Tab goes on from there."
  (with-window (window)
    (let* ((document (window-document window))
           (root (document-element document))
           (target (or (and root
                            (find-element root (lambda (e) (and (has-attribute e "autofocus")
                                                                 (focusable-p e)))))
                       (document-body document)
                       root)))
      (if (and target (focusable-p target) (focus-rendered-p target))
          (focus-element-1 target)
          (focus-element-1 nil))
      (when target (set-focus-start target)))))

(defun focus-if-focusable (element &optional (scroll t))
  "element.focus(): nothing happens when ELEMENT cannot be focused."
  (when (and (focusable-p element) (focus-rendered-p element))
    (let ((frame (and (member (element-local-name element) '("iframe" "frame") :test #'string=)
                      (getf (node-plist element) :content-window))))
      ;; (as Chrome: the focus goes into the frame, whose document has it;
      ;; the iframe is the activeElement of its own document)
      (if (and frame (not (window-closed frame)))
          (user-focus-window frame)
          (focus-element-1 element :scroll scroll)))))

(defun focus-lost-p (element)
  "True when the focused ELEMENT can no longer have the focus: it is not
rendered any more, or it is a control that was disabled."
  (or (control-disabled-p element) (not (focus-rendered-p element))))

(defun schedule-focus-fixup (window)
  "HTML (focus fixup): when the focused element of WINDOW can no longer have
the focus, it loses it, with the events as in Chrome.  In a task: not
while a script that asked for the layout runs."
  (let ((focus (focused-element window)))
    (when (and focus (not (wdata :focus-fixup window)) (focus-lost-p focus))
      (setf (wdata :focus-fixup window) t)
      (queue-task
       (lambda ()
         (setf (wdata :focus-fixup window) nil)
         (when (and (eq focus (focused-element window)) (focus-lost-p focus))
           (focus-element-1 nil)))))))

(defun keyboard-input (window)
  "The user pressed a key: as Chrome, the focused element shows its focus
ring now, and so do those that scripts focus."
  (setf (wdata :pointer-focus window) nil)
  (let ((focus (focused-element window)))
    (when (and focus (not (logtest (element-state focus) clairn/css:+state-focus-visible+)))
      (setf (element-state focus) (logior (element-state focus) clairn/css:+state-focus-visible+))
      (when (in-main-document-p focus) (invalidate :state focus :focus)))))

(defun focus-element (window element)
  (with-window (window) (focus-if-focusable element)))

(defun blur-focused (window)
  (with-window (window) (focus-element-1 nil)))

(defun focused-element (window)
  (let ((focus (window-focus window)))
    (and focus (connected-p focus) focus)))

;;; Of the windows of a top-level browsing context (the page and its
;;; frames) one has the focus: the keys go to it (as Chrome's focused frame).  A click moves it to the
;;; window of what is clicked, Tab to the frame it goes into or out to.

(defun window-parent-window (window)
  "The window of the document that the frame WINDOW is in, or NIL (the page)."
  (wdata :parent-window window))

(defun window-frame-element (window)
  "The iframe that shows the frame WINDOW, or NIL."
  (wdata :frame-element window))

(defun frame-window-shown-p (window)
  "True when WINDOW is the page, or a frame that its iframe still shows, in
a frame shown so (up to the page)."
  (do ((w window (wdata :parent-window w)))
      ((null (wdata :parent-window w)) t)
    (let ((element (wdata :frame-element w))
          (parent (wdata :parent-window w)))
      (unless (and element (connected-p element)
                   (eq (getf (node-plist element) :content-window) w)
                   (eq (node-owner element) (window-document parent)))
        (return nil)))))

(defun focused-window (window)
  "The window that has the focus in the top-level browsing context of
WINDOW: the page, or a frame."
  (let* ((top (top-window window))
         (focused (wdata :focused-window top)))
    (if (and focused (frame-window-shown-p focused)) focused top)))

(defun window-inside-p (inner outer)
  "True when the window INNER is OUTER or a frame in it (at any depth)."
  (do ((w inner (wdata :parent-window w)))
      ((null w) nil)
    (when (eq w outer) (return t))))

(defun window-active-element (window)
  "document.activeElement of the document of WINDOW: its focused element;
the iframe that the window with the focus is in; or the body."
  (or (let ((focus (focused-element window)))
        (and focus (retarget-to-root focus (window-document window))))
      (let ((focused (focused-window window)))
        (and (not (eq focused window)) (window-inside-p focused window)
             (do ((w focused (wdata :parent-window w)))
                 ((null w) nil)
               (when (eq (wdata :parent-window w) window)
                 (return (wdata :frame-element w))))))
      (document-body (window-document window))))

(defvar *focus-count* 0
  "How many times a window got the focus: the last time a window and the
windows it is in got it (their :focus-order) orders the clients of service
workers (Service Workers: Clients.matchAll()).")

(defun focus-frame-from-script (window)
  "window.focus() of the frame WINDOW from the script of its page: as Chrome,
the frame gets the focus."
  (user-focus-window window))

(defun user-focus-window (window)
  "The focus moves to WINDOW (the user pressed in it, or Tab went there):
as Chrome, the element focused in the window that had it is blurred, that
window gets blur and WINDOW focus."
  (let* ((top (top-window window))
         (old (focused-window top)))
    (unless (eq old window)
      (with-window (old)
        (focus-element-1 nil)
        (fire-event old "blur" :iface "FocusEvent"))
      (setf (wdata :focused-window top) (if (eq window top) nil window))
      (let ((count (incf *focus-count*)))
        (do ((w window (wdata :parent-window w)))
            ((null w))
          (setf (wdata :focus-order w) count)))
      (with-window (window)
        (fire-event window "focus" :iface "FocusEvent")))))

;;; ---- the mouse

(defun event-target-element (node)
  (loop while (and node (not (element-p node)))
        do (setf node (or (shadow-root-host node) (node-parent node))))
  node)

(defun assigned-slot (root node)
  "The slot of the shadow tree under ROOT that the child NODE of its host is
assigned to (the first slot of its name), or NIL."
  (let ((name (or (and (element-p node) (get-attribute node "slot")) "")))
    (do-descendants (d root nil)
      (when (and (html-named-p d "slot")
                 (string= (or (get-attribute d "name") "") name))
        (return d)))))

(defun flat-tree-parent-element (node)
  "The parent element of NODE in the flat tree: the slot it is assigned to,
the host of the shadow root it is in, or its parent element."
  (let ((parent (node-parent node)))
    (cond ((null parent) nil)
          ((shadow-root-host parent))
          ((not (element-p parent)) nil)
          ((let ((root (getf (node-plist parent) :shadow-root)))
             (and root (assigned-slot root node))))
          (t parent))))

(defun flat-tree-element-chain (element)
  "ELEMENT and its ancestors in the flat tree (as Chrome's :hover and :active)."
  (loop for n = element then (flat-tree-parent-element n)
        while (element-p n) collect n))

(defun node-frame-window (node)
  "The window (of the frame tree of the current one) whose document NODE is
in, or the current one."
  (let ((document (node-owner node)))
    (or (find document (frame-tree-windows *window*) :key #'window-document)
        *window*)))

(defun window-viewport-origin (window)
  "Where the viewport of WINDOW is in that of its top-level window: x y
(those of the content box of the iframe of each frame up to the page)."
  (let ((x 0) (y 0))
    (loop for w = window then parent
          for parent = (wdata :parent-window w)
          for element = (wdata :frame-element w)
          repeat 16
          while (and parent element (connected-p element))
          do (let ((host (window-host parent)))
               (funcall (host-flush-layout host))
               (multiple-value-bind (ex ey) (funcall (host-element-rect host) element)
                 (multiple-value-bind (sx sy) (funcall (host-scroll-position host))
                   (let ((offset (funcall (host-element-metric host) element :content-offset)))
                     (incf x (+ (- ex sx) (if (consp offset) (first offset) 0)))
                     (incf y (+ (- ey sy) (if (consp offset) (second offset) 0))))))))
    (values x y)))

(defun mouse-event-fields (node x y &rest keys)
  "MOUSE-FIELDS of an event at NODE where the pointer is at X, Y of the
viewport of the top-level window: as Chrome, clientX and clientY are in
the viewport of the frame whose document NODE is in, and view is its
window."
  (let ((window (node-frame-window node)))
    (multiple-value-bind (ox oy) (if (wdata :parent-window window)
                                     (window-viewport-origin window)
                                     (values 0 0))
      (apply #'mouse-fields (- x ox) (- y oy) :view window :screen-x x :screen-y y keys))))

(defun node-client-x (node x)
  "X of the viewport of the top-level window in that of the frame whose
document NODE is in."
  (let ((window (node-frame-window node)))
    (if (wdata :parent-window window)
        (- x (nth-value 0 (window-viewport-origin window)))
        x)))

(defun dispatch-mouse-event (window type node x y &key (button 0) (buttons 0) (detail 0)
                                                    related (bubbles t) (cancelable t)
                                                    ctrl shift alt meta)
  "Dispatch a trusted mouse event of TYPE at NODE.  True unless canceled."
  (with-window (window)
    (let ((target (event-target-element node)))
      (if (null target)
          t
          (let ((pointer (or (string-prefix-p "pointer" type) (string= type "click")
                             (string= type "auxclick") (string= type "contextmenu"))))
            (dispatch-event
             target
             (make-js-event (if pointer "PointerEvent" "MouseEvent") type
                            :bubbles bubbles :cancelable cancelable :composed t
                            :fields (append
                                     (mouse-event-fields target x y :button button :buttons buttons
                                                       :detail detail :related related
                                                       :ctrl ctrl :shift shift :alt alt
                                                       :meta meta)
                                     (and pointer
                                          (list "pointerId" 1 "pointerType" (js-string "mouse")
                                                "isPrimary" t))))))))))

(defun dom-button-bit (button)
  "The bit of BUTTON (0 main, 1 middle, 2 secondary, 3 back, 4 forward) in `buttons`."
  (case button (0 1) (1 4) (2 2) (3 8) (4 16) (t 0)))

(defun disabled-control-around-p (target)
  "True when TARGET is in a disabled control: the user's clicks do not reach it."
  (do ((n target (node-parent n)))
      ((not (element-p n)) nil)
    (when (and (html-named-p n "button" "input" "select" "textarea")
               (control-disabled-p n))
      (return t))))

(defun pointer-capture-target (window)
  "The element that has captured the pointer (setPointerCapture), or NIL."
  (let ((e (wdata :pointer-capture window)))
    (and e (connected-p e) e)))

(defun fire-pending-capture (window)
  "As Pointer Events: gotpointercapture fires before the next pointer event
after setPointerCapture."
  (let ((pending (wdata :pending-capture window)))
    (when pending
      (setf (wdata :pending-capture window) nil)
      (let ((old (wdata :pointer-capture window)))
        (unless (eq old pending)
          (when (and old (connected-p old))
            (dispatch-mouse-event window "lostpointercapture" old 0 0 :cancelable nil))
          (setf (wdata :pointer-capture window) (and (connected-p pending) pending))
          (when (connected-p pending)
            (dispatch-mouse-event window "gotpointercapture" pending 0 0 :cancelable nil)))))))

(defun release-pointer-capture (window)
  (setf (wdata :pending-capture window) nil)
  (let ((old (wdata :pointer-capture window)))
    (setf (wdata :pointer-capture window) nil)
    (when (and old (connected-p old))
      (dispatch-mouse-event window "lostpointercapture" old 0 0 :cancelable nil))))

(defun focus-on-press (window target)
  "A press of the main button at TARGET: the nearest focusable ancestor is
focused (in a modal dialog or on its backdrop, the dialog itself)."
  (let ((focusable (do ((n target (node-parent n)))
                       ((not (element-p n)) nil)
                     ;; (as Chrome, a press does not focus a scroll container)
                     (when (focusable-by-markup-p n) (return n))))
        (modal (blocking-modal (window-document window))))
    ;; a ring only on what the keyboard types into
    (when focusable (setf (wdata :pointer-focus window) t))
    (let ((element (or focusable
                       (and modal (contains-p modal target) modal))))
      (focus-element-1 element :visible (and element (text-control-p element))))))

(defun user-mouse-down (window node x y &key (button 0) (count 1) ctrl shift alt meta resizer)
  "The user pressed BUTTON (DOM numbering: 0 main, 1 middle, 2 secondary)
at NODE (viewport coordinates X, Y): pointerdown and mousedown, the focus,
and for the secondary button contextmenu (as Chrome on Linux: on the
press).  True when the page let the press have its default action (the
browser may then start a selection).  RESIZER: the main button is on the
resize handle of an element; its default action is to resize it (as
Chrome: the focus does not move)."
  (note-user-activation window)
  (with-window (window)
    (let ((target (event-target-element node))
          (buttons (logior (or (wdata :buttons window) 0) (dom-button-bit button))))
      (setf (wdata :buttons window) buttons)
      (cond
        ((or (null target) (inert-p target))
         (setf (wdata :press window) nil)
         nil)
        (t
         (setf (wdata :press window) (list target button)
               (wdata :pressed-node window) target)
         (flet ((mouse (type &rest args)
                  (apply #'dispatch-mouse-event window type target x y :button button
                         :ctrl ctrl :shift shift :alt alt :meta meta args)))
           (when (= button 0)
             (set-active-chain window target)
             (set-focus-start target))
           ;; light dismiss: the popover that the press keeps open
           (let ((document (window-document window)))
             (setf (wdata :popover-down window)
                   (and (light-dismiss-pending-p document)
                        (popover-pointer-target document target))))
           (mouse "pointerdown" :buttons buttons)
           (let ((proceed (mouse "mousedown" :buttons buttons :detail count)))
             (when (and proceed (= button 0) resizer)
               (setf (wdata :range-drag window) nil)
               (return-from user-mouse-down t))
             (when (and proceed (member button '(0 2)))
               (focus-on-press window target))
             (when (and proceed (= button 0))
               ;; a range field takes the value under the pointer
               (range-click target (node-client-x target x)))
             (when (= button 0)
               (if proceed (range-press window target) (setf (wdata :range-drag window) nil)))
             (when (= button 2)
               (setf proceed (and (mouse "contextmenu" :buttons buttons :detail 0)
                                  proceed)))
             proceed)))))))

(defun user-resize-element (window element width height)
  "The user dragged the resize handle of ELEMENT: as Chrome, its inline
style gets WIDTH and HEIGHT (integers, px; NIL leaves that one as it is)."
  (with-window (window)
    (let ((sd (make-style-decl :kind :inline :owner element)))
      (when width (style-set-property sd "width" (format nil "~Dpx" width)))
      (when height (style-set-property sd "height" (format nil "~Dpx" height))))))

(defun user-wheel (window node x y dx dy &key ctrl shift alt meta)
  "The user turned the wheel by DX, DY (px; positive DY is down) with the
pointer at NODE (viewport coordinates X, Y): a wheel event there, which
bubbles and which the page may cancel (as Chrome: then nothing scrolls).
True unless canceled."
  (with-window (window)
    (let ((target (event-target-element node)))
      (or (null target) (inert-p target)
          (dispatch-event
           target
           (make-js-event "WheelEvent" "wheel"
                          :bubbles t :cancelable t :composed t
                          :fields (append (mouse-event-fields target x y :ctrl ctrl :shift shift
                                                              :alt alt :meta meta)
                                          (list "deltaX" (jnum dx) "deltaY" (jnum dy)
                                                "deltaZ" 0 "deltaMode" 0))))))))

(defun common-inclusive-ancestor (a b)
  "The nearest element that is A or an ancestor of A and B or an ancestor of B."
  (let ((chain (loop for n = a then (node-parent n) while n collect n)))
    (do ((n b (node-parent n)))
        ((null n) nil)
      (when (and (member n chain) (element-p n)) (return n)))))

(defun user-mouse-up (window node x y &key (button 0) (count 1) ctrl shift alt meta)
  "The user released BUTTON at NODE: pointerup and mouseup, then click (the
main button) or auxclick (the others) at the nearest common ancestor of
where it was pressed and where it is released."
  (note-user-activation window)
  (with-window (window)
    (let* ((capture (pointer-capture-target window))
           (target (or capture (event-target-element node)))
           (press (wdata :press window))
           (buttons (logandc2 (or (wdata :buttons window) 0) (dom-button-bit button))))
      (setf (wdata :buttons window) buttons)
      (when (eql (second press) button)
        (setf (wdata :press window) nil))
      (when (= button 0) (clear-active-chain window))
      (when (and target (not (inert-p target)))
        (flet ((mouse (type at &rest args)
                 (apply #'dispatch-mouse-event window type at x y :button button
                        :ctrl ctrl :shift shift :alt alt :meta meta args)))
          (fire-pending-capture window)
          (mouse "pointerup" target :buttons buttons)
          ;; light dismiss: the auto popovers above the one pressed close
          (let ((document (window-document window)))
            (when (light-dismiss-pending-p document)
              (popover-light-dismiss document (wdata :popover-down window)
                                     (popover-pointer-target document target))))
          (mouse "mouseup" target :buttons buttons :detail count)
          (when (= button 0) (range-release window))
          (when (pointer-capture-target window) (release-pointer-capture window))
          (let ((at (and press (eql (second press) button)
                         (shadow-connected-p (first press))
                         (common-inclusive-ancestor (first press) target))))
            (when (and at (shadow-connected-p at) (not (inert-p at)))
              (cond
                ((/= button 0)
                 ;; a middle click on a link may open it in another
                 ;; browsing context (the application decides; unless the
                 ;; page cancels auxclick)
                 (when (and (mouse "auxclick" at :buttons buttons :detail count)
                            (= button 1))
                   (let ((link (do ((n at (node-parent n)))
                                   ((null n) nil)
                                 (when (and (element-p n) (html-named-p n "a" "area")
                                            (has-attribute n "href"))
                                   (return n)))))
                     (let ((new-context
                             (and link
                                  (link-click-new-context window :middle t :ctrl ctrl
                                                                 :shift shift :alt alt
                                                                 :meta meta))))
                       (when new-context
                         (follow-link link new-context))))))
                ;; a disabled control gets no click from the user
                ((disabled-control-around-p at) nil)
                (t
                 (when (mouse "click" at :buttons buttons :detail count)
                   (toggle-select-list window at :ctrl (or ctrl meta) :shift shift))
                 (when (= count 2) (mouse "dblclick" at :buttons buttons :detail count)))))))))))

(defun list-box-p (select)
  "True when SELECT is shown as a list box (multiple, or a size above 1)."
  (or (has-attribute select "multiple")
      (let ((size (get-attribute select "size")))
        (and size (let ((n (parse-integer size :junk-allowed t))) (and n (> n 1)))))))

(defun toggle-select-list (window target &key ctrl shift)
  "A click at TARGET: the drop-down list of the select element around it
opens (the browser shows it: OPEN-SELECT), or the open one closes.  In a
list box, the option clicked is chosen; with CTRL in a multiple one, it
is added or taken away, and with SHIFT, the options from the last one
clicked to it are chosen."
  (let ((select (do ((n target (node-parent n)))
                    ((not (element-p n)) nil)
                  (when (html-named-p n "select") (return n))))
        (open (wdata :open-select window)))
    ;; the open list closes: what the keys highlighted is chosen (a click on
    ;; its select closes it too, and does not open it again)
    (when open (close-select-1 window))
    (when (and select (list-box-p select))
      (setf (wdata :open-select window) nil)
      ;; a list box: the option clicked is chosen (the only one chosen)
      (let ((option (do ((n target (node-parent n)))
                        ((or (not (element-p n)) (eq n select)) nil)
                      (when (html-named-p n "option") (return n)))))
        (when (and option (not (control-disabled-p select))
                   (not (has-attribute option "disabled")))
          (let* ((options (select-options select))
                 (before (mapcar #'option-selected-p options))
                 (multiple (has-attribute select "multiple"))
                 (anchor (let ((a (getf (node-plist select) :anchor)))
                           (if (and a (member a options)) a
                               (or (find-if #'option-selected-p options) option)))))
            (cond
              ((and multiple shift)
               ;; from the anchor to OPTION (with CTRL, added to what is chosen)
               (let* ((i (position anchor options)) (j (position option options))
                      (from (min i j)) (to (max i j)))
                 (loop for o in options for k from 0
                       do (cond ((and (<= from k to) (not (has-attribute o "disabled")))
                                 (set-option-selected o t))
                                ((not ctrl) (set-option-selected o nil))))))
              ((and multiple ctrl)
               (set-option-selected option (not (option-selected-p option)))
               (setf (getf (node-plist select) :anchor) option))
              (t
               (dolist (o options)
                 (unless (eq o option) (set-option-selected o nil)))
               (set-option-selected option t)
               (setf (getf (node-plist select) :anchor) option)))
            (when (notevery #'eq before (mapcar #'option-selected-p options))
              (fire-event select "input" :bubbles t :composed t)
              (fire-event select "change" :bubbles t)))))
      (return-from toggle-select-list nil))
    (setf (wdata :open-select window)
          (and select (not (eq select open))
               (not (control-disabled-p select))
               (not (has-attribute select "multiple"))
               select))
    (when (wdata :open-select window) (invalidate :control select))))

(defun user-click (window node x y &key (count 1) ctrl shift alt meta)
  "The user pressed and released the main button at NODE (viewport
coordinates X, Y).  Dispatches the events and runs the default actions."
  (user-mouse-down window node x y :count count :ctrl ctrl :shift shift :alt alt :meta meta)
  (user-mouse-up window node x y :count count :ctrl ctrl :shift shift :alt alt :meta meta))

(defun set-active-chain (window target)
  "TARGET and its ancestors are :active while the button is down."
  (clear-active-chain window)
  (let ((chain (flat-tree-element-chain target)))
    (dolist (e chain)
      (setf (element-state e) (logior (element-state e) clairn/css:+state-active+)))
    (setf (wdata :active-chain window) chain)
    (dolist (e chain) (invalidate :state e :active))))

(defun clear-active-chain (window)
  (let ((chain (wdata :active-chain window)))
    (when chain
      (dolist (e chain)
        (setf (element-state e) (logandc2 (element-state e) clairn/css:+state-active+)))
      (setf (wdata :active-chain window) nil)
      (dolist (e chain)
        (when (connected-p e) (invalidate :state e :active))))))

(defun choose-option (select option)
  "The user chooses OPTION of SELECT: input and change when it is another one."
  (let ((current (select-selected-option select)))
    (when (and option (not (eq option current)) (not (has-attribute option "disabled")))
      (set-option-selected option t)
      (fire-event select "input" :bubbles t :composed t)
      (fire-event select "change" :bubbles t))))

(defun select-highlight (select)
  "The option that the open list of SELECT shows as the one the keys are
on: the one chosen with the keys while the list is open, else the
selected one."
  (let ((option (getf (node-plist select) :highlight)))
    (if (and option (eq (option-select option) select))
        option
        (select-selected-option select))))

(defun set-select-highlight (select option)
  (if option
      (setf (getf (node-plist select) :highlight) option)
      (remf (node-plist select) :highlight))
  (invalidate :control select))

(defun next-valid-option (options index direction skip)
  "As Chrome (NextValidIndex): from the option at INDEX of OPTIONS (it may
be -1 or the length), going by DIRECTION (1 or -1), the last option not
disabled before SKIP steps are done (disabled ones count as steps); the
one at INDEX when there is none."
  (let ((size (length options))
        (good index))
    (loop for i = (+ index direction) then (+ i direction)
          while (and (>= i 0) (< i size))
          do (decf skip)
             (unless (has-attribute (nth i options) "disabled")
               (setf good i)
               (when (<= skip 0) (return))))
    (and (>= good 0) (< good size) (nth good options))))

(defun type-ahead-option (select options current char)
  "The option that typing CHAR goes to (as Chrome's type-ahead find): the
letters typed within a second make a prefix; one letter, or the same
letter again, goes to the next option that begins with it, going round.
NIL when it finds nothing, or a disabled option."
  (let* ((now (now-ms))
         (state (getf (node-plist select) :type-ahead))
         (buffer (if (and state (< (- now (first state)) 1000))
                     (concat (second state) (string char))
                     (string char)))
         (cycle (every (lambda (c) (char= (ascii-downcase-char c) (ascii-downcase-char char))) buffer))
         (prefix (if cycle (string char) buffer))
         (size (length options))
         (start (mod (+ (or (position current options) 0) (if (or cycle (= (length buffer) 1)) 1 0))
                     (max size 1))))
    (setf (getf (node-plist select) :type-ahead) (list now buffer))
    (loop for i from 0 below size
          for option = (nth (mod (+ start i) size) options)
          when (ascii-prefix-p prefix (option-label option))
            return (and (not (has-attribute option "disabled")) option))))

(defun option-label (option)
  (strip-ascii-whitespace (or (get-attribute option "label") (option-text option))))

(defun select-key-option (select key current)
  "The option that KEY moves to from CURRENT in the drop-down SELECT, or NIL."
  (let* ((options (select-options select))
         (index (or (position current options) -1)))
    (case key
      (:up (next-valid-option options index -1 1))
      (:down (next-valid-option options index 1 1))
      (:home (next-valid-option options -1 1 1))
      (:end (next-valid-option options (length options) -1 1))
      (:page-up (next-valid-option options index -1 3))
      (:page-down (next-valid-option options index 1 3))
      (t (let ((c (key-character key)))
           (when c (type-ahead-option select options current c)))))))

(defun key-character (key)
  "The letter or digit of KEY (a keyword such as :c, or a character), or NIL."
  (let ((c (cond ((characterp key) key)
                 ((and (keywordp key) (= (length (symbol-name key)) 1))
                  (ascii-downcase-char (char (symbol-name key) 0))))))
    (and c (ascii-alphanumeric-p c) c)))

(defun select-navigation-key-p (key)
  (or (member key '(:up :down :home :end :page-up :page-down))
      (key-character key)))

(defun select-key (window select key)
  "A key on the focused drop-down SELECT (as Chrome).  Closed, the keys
that move choose an option at once (input and change).  Open, they only
move the highlight of the list; Enter or Space chooses it and closes the
list, and so do Escape and Tab.  True when the key was for the select."
  (let ((open (eq (open-select window) select)))
    (cond ((select-navigation-key-p key)
           (when (keywordp key)
             ;; (the window may send the same letter again as text)
             (setf (wdata :select-typed window) (key-character key)))
           (if open
               (let ((next (select-key-option select key (select-highlight select))))
                 (when next (set-select-highlight select next)))
               (let ((next (select-key-option select key (select-selected-option select))))
                 (remf (node-plist select) :highlight)
                 (when next (choose-option select next))))
           t)
          ((member key '(:return :enter :space :escape :tab))
           (cond (open
                  (let ((option (select-highlight select)))
                    (setf (wdata :open-select window) nil)
                    (set-select-highlight select nil)
                    (choose-option select option)))
                 ((member key '(:return :enter :space))
                  (setf (wdata :open-select window) select)
                  (set-select-highlight select nil)))
           (or open (member key '(:return :enter :space))))
          (t nil))))

(defun open-select (window)
  "The select element whose list of options is open, or NIL."
  (let ((select (gethash :open-select (window-data window))))
    (and select (connected-p select) select)))

(defun close-select (window)
  "The list closes without a click on an entry: what the keys highlighted
is chosen (as Chrome)."
  (with-window (window)
    (close-select-1 window)))

(defun close-select-1 (window)
  (let ((select (wdata :open-select window)))
    (when select
      (setf (wdata :open-select window) nil)
      (let ((option (getf (node-plist select) :highlight)))
        (set-select-highlight select nil)
        (when (and option (connected-p select) (eq (option-select option) select))
          (choose-option select option))))))

(defun select-option-labels (select)
  "What the open list of SELECT shows: a list of (label selected-p disabled-p);
selected-p is true for the highlighted option."
  (let ((current (select-highlight select)))
    (mapcar (lambda (o)
              (list (or (get-attribute o "label") (option-text o))
                    (eq o current)
                    (and (has-attribute o "disabled") t)))
            (select-options select))))

(defun choose-select-option (window select chosen)
  "The user chose an option of SELECT: CHOSEN is its index in the list, or
its value (a string).  The list closes.  True when there is such an option."
  (with-window (window)
    (let* ((options (select-options select))
           (option (if (integerp chosen)
                       (and (>= chosen 0) (nth chosen options))
                       (find chosen options :key #'option-value :test #'string=))))
      (setf (wdata :open-select window) nil)
      (set-select-highlight select nil)
      (when option
        (choose-option select option)
        t))))

(defun hover-targets (element)
  "As Chrome, what the pointer is over in each document when it is over
ELEMENT: (window . element) from the page down to the frame whose document
ELEMENT is in; in each document above, the iframe (when ELEMENT is NIL:
none)."
  (when element
    (let* ((window (node-frame-window element))
           (targets (list (cons window element))))
      (loop for w = window then parent
            for parent = (wdata :parent-window w)
            for frame = (wdata :frame-element w)
            repeat 16
            while (and parent frame (connected-p frame))
            do (push (cons parent frame) targets))
      targets)))

(defun change-hover (window new x y)
  "The pointer is over NEW (or no element) in the document of WINDOW now:
its hover state and the mouseout, mouseover, mouseleave and mouseenter
events of WINDOW (as Chrome, the relatedTarget is in the same document;
mouseenter and mouseleave go to the document too when the pointer comes
into it or leaves it).  True when the hover state of an element changed."
  (with-window (window)
    (let ((old (wdata :hover window))
          (changed nil))
      (when (and old (not (connected-p old))) (setf old nil))
      (unless (eq new old)
        (let ((old-chain (and old (flat-tree-element-chain old)))
              (new-chain (and new (flat-tree-element-chain new))))
          (dolist (e old-chain)
            (unless (member e new-chain)
              (setf (element-state e) (logandc2 (element-state e) clairn/css:+state-hover+))
              (push e changed)))
          (dolist (e new-chain)
            (unless (logtest (element-state e) clairn/css:+state-hover+)
              (setf (element-state e) (logior (element-state e) clairn/css:+state-hover+))
              (push e changed)))
          (setf (wdata :hover window) new)
          ;; each element whose state changed (:hover: only that state
          ;; changed, not the focus)
          (dolist (e changed)
            (when (connected-p e) (invalidate :state e :hover)))
          (flet ((boundary (type e related bubbles)
                   (dispatch-mouse-event window type e x y :related related :bubbles bubbles
                                                           :cancelable bubbles))
                 (document-boundary (type e related)
                   ;; (at the document: no element to say where it is)
                   (let ((document (node-owner e)))
                     (when (document-p document)
                       (dispatch-event document
                                       (make-js-event "MouseEvent" type
                                                      :composed t
                                                      :fields (mouse-event-fields
                                                               e x y :related related)))))))
            (when old
              (boundary "pointerout" old new t)
              (boundary "mouseout" old new t)
              (dolist (e old-chain)
                (unless (member e new-chain)
                  (boundary "mouseleave" e new nil)))
              (unless new (document-boundary "mouseleave" old new)))
            (when new
              (boundary "pointerover" new old t)
              (boundary "mouseover" new old t)
              (unless old (document-boundary "mouseenter" new old))
              (dolist (e (reverse new-chain))
                (unless (member e old-chain)
                  (boundary "mouseenter" e old nil)))))))
      changed)))

(defun tree-listened-p (window type)
  "True when a listener for TYPE may be in the frame tree of WINDOW (a
script of a window adds those of the documents of the others too)."
  (let ((name (intern-name type)))
    (some (lambda (w) (let ((*window* w)) (type-listened-p name)))
          (frame-tree-windows window))))

(defun set-hover-target (window node x y &key ctrl shift alt meta (move t))
  "The pointer is over NODE now (of the document of WINDOW or of a frame
in it): hover state and the mouse events of moving (with the buttons that
are held: a drag).  MOVE false: the pointer did not move (what is under it
did: a scroll), the mousemove events do not come.  While an element has
captured the pointer, the events go to it and the hover state stays.  As
Chrome, each document has what the pointer is over: in those above the
frame, its iframe; the documents that the pointer leaves have their
events first, those it comes into after, from the page down.  True when
the hover state of an element changed."
  (with-window (window)
    (fire-pending-capture window)
    (let* ((buttons (or (wdata :buttons window) 0))
           ;; (as Chrome, a range field whose thumb is dragged keeps the pointer)
           (capture (or (pointer-capture-target window)
                        (and (logtest buttons 1) (first (wdata :range-drag window)))))
           (new (or capture
                    (let ((e (event-target-element node)))
                      (and e (not (inert-p e)) e))))
           (targets (hover-targets new))
           (changed nil))
      ;; (the frames left, the innermost first)
      (dolist (w (reverse (frame-tree-windows window)))
        (when (and (wdata :hover w) (not (assoc w targets)))
          (when (change-hover w nil x y) (setf changed t))))
      (dolist (target targets)
        (when (change-hover (car target) (cdr target) x y) (setf changed t)))
      (when (and new move)
        (let ((w (node-frame-window new)))
          (with-window (w)
            (when (tree-listened-p w "pointermove")
              (dispatch-mouse-event w "pointermove" new x y :button -1 :buttons buttons
                                                              :ctrl ctrl :shift shift :alt alt
                                                              :meta meta))
            (when (tree-listened-p w "mousemove")
              (dispatch-mouse-event w "mousemove" new x y :buttons buttons
                                                          :ctrl ctrl :shift shift :alt alt
                                                          :meta meta)))))
      (when (and move (logtest buttons 1) (wdata :range-drag window))
        (range-drag window x))
      changed)))

(defun take-hover-stale (window)
  "True once after a viewport or a scroll container of the frame tree of
WINDOW scrolled (NOTE-ELEMENT-SCROLL): what is under the pointer may have
changed."
  (let ((top (top-window window)))
    (when (wdata :hover-stale top)
      (setf (wdata :hover-stale top) nil)
      t)))

;;; ---- the keyboard

(defparameter *key-names*
  ;; keyword -> key, code, keyCode
  '((:return "Enter" "Enter" 13) (:enter "Enter" "Enter" 13) (:backspace "Backspace" "Backspace" 8)
    (:tab "Tab" "Tab" 9) (:escape "Escape" "Escape" 27) (:space " " "Space" 32)
    (:delete "Delete" "Delete" 46) (:left "ArrowLeft" "ArrowLeft" 37)
    (:up "ArrowUp" "ArrowUp" 38) (:right "ArrowRight" "ArrowRight" 39)
    (:down "ArrowDown" "ArrowDown" 40) (:home "Home" "Home" 36) (:end "End" "End" 35)
    (:page-up "PageUp" "PageUp" 33) (:page-down "PageDown" "PageDown" 34)))

(defun key-description (key)
  "key, code and keyCode for KEY: a keyword of the window (:return, :a ...) or a character."
  (cond ((characterp key)
         (let ((code (char-code (ascii-upcase-char key))))
           (values (string key)
                   (cond ((ascii-alpha-p key) (format nil "Key~A" (ascii-upcase-char key)))
                         ((ascii-digit-p key) (format nil "Digit~A" key))
                         ((char= key #\Space) "Space")
                         (t ""))
                   (if (< code 128) code 0))))
        ((assoc key *key-names*)
         (destructuring-bind (k c n) (rest (assoc key *key-names*)) (values k c n)))
        (t
         (let ((name (string-downcase (symbol-name key))))
           (if (= (length name) 1)
               (key-description (char name 0))
               (values (string-capitalize name) (string-capitalize name) 0)))))) ; unicode-case (a symbol name)

(defun dispatch-key-event (window type key &key ctrl shift alt meta target)
  "Dispatch a trusted keyboard event at the focused element (or the body).
True unless canceled."
  (with-window (window)
    (multiple-value-bind (key-name code key-code) (key-description key)
      (let ((target (or target (focused-element window)
                        (document-body (window-document window))
                        (document-element (window-document window)))))
        (if (null target)
            t
            (dispatch-event
             target
             (make-js-event "KeyboardEvent" type :bubbles t :cancelable t :composed t
                            :fields (list "key" (js-string key-name) "code" (js-string code)
                                          "keyCode" (if (and (string= type "keypress")
                                                             (characterp key))
                                                        (char-code key)
                                                        key-code)
                                          "charCode" (if (and (string= type "keypress")
                                                              (characterp key))
                                                         (char-code key)
                                                         (if (and (string= type "keypress")
                                                                  (eql key-code 13))
                                                             13 0))
                                          "view" (window-js window)
                                          "ctrlKey" (jbool ctrl) "shiftKey" (jbool shift)
                                          "altKey" (jbool alt) "metaKey" (jbool meta)))))))))

(defun fire-input-event (element type input-type data &optional transfer)
  (fire-event element type :iface "InputEvent" :bubbles t :composed t
                           :cancelable (string= type "beforeinput")
                           :fields (list* "inputType" (js-string input-type)
                                          "data" (jstr data)
                                          (and transfer (list "dataTransfer" transfer)))))

(defun set-caret (element position &optional (end position))
  "Put the caret of the text control ELEMENT at POSITION (UTF-16 units), or select up to END."
  (setf (getf (node-plist element) :selection-start) position
        (getf (node-plist element) :selection-end) end)
  (remf (node-plist element) :selection-direction)
  (remf (node-plist element) :goal-column)
  (remf (node-plist element) :caret-upstream)
  ;; the user moved the caret: a textarea scrolls to show it (once laid out)
  (setf (getf (node-plist element) :reveal-caret) t)
  (control-selection-changed element)
  (invalidate :control element))

(defun extend-selection (element anchor moving)
  "Select from ANCHOR to MOVING in the text control ELEMENT (Shift and a
key that moves the caret): the selection is backward when MOVING is before."
  (set-caret element (min anchor moving) (max anchor moving))
  (when (< moving anchor)
    (setf (getf (node-plist element) :selection-direction) :backward)))

(defun caret-step (units position direction)
  "The position next to POSITION in the UTF-16 string UNITS: a surrogate pair is one step."
  (flet ((high-p (i) (<= #xD800 (char-code (char units i)) #xDBFF))
         (low-p (i) (<= #xDC00 (char-code (char units i)) #xDFFF)))
    (if (eq direction :back)
        (cond ((<= position 0) 0)
              ((and (>= position 2) (low-p (1- position)) (high-p (- position 2)))
               (- position 2))
              (t (1- position)))
        (cond ((>= position (length units)) (length units))
              ((and (< (1+ position) (length units)) (high-p position) (low-p (1+ position)))
               (+ position 2))
              (t (1+ position))))))

;;; number and range fields: the keys step the value (as Chrome)

(defun parse-html-float (string)
  "The number of STRING when it is a valid floating-point number of HTML
(\"-1.5e3\"), a double-float; else NIL."
  (let ((n (length string)) (i 0) (negative nil) (mantissa 0) (exponent 0) (digits 0))
    (when (and (< i n) (char= (char string i) #\-)) (setf negative t) (incf i))
    (loop while (and (< i n) (ascii-digit-p (char string i)))
          do (setf mantissa (+ (* mantissa 10) (digit-char-p (char string i))))
             (incf digits) (incf i))
    (when (and (< i n) (char= (char string i) #\.))
      (incf i)
      (let ((fraction 0))
        (loop while (and (< i n) (ascii-digit-p (char string i)))
              do (setf mantissa (+ (* mantissa 10) (digit-char-p (char string i))))
                 (decf exponent) (incf digits) (incf fraction) (incf i))
        (when (zerop fraction) (return-from parse-html-float nil))))
    (when (zerop digits) (return-from parse-html-float nil))
    (when (and (< i n) (char= (ascii-downcase-char (char string i)) #\e))
      (incf i)
      (let ((sign 1) (e 0) (seen nil))
        (when (and (< i n) (member (char string i) '(#\+ #\-)))
          (when (char= (char string i) #\-) (setf sign -1))
          (incf i))
        (loop while (and (< i n) (ascii-digit-p (char string i)) (< e 400))
              do (setf e (+ (* e 10) (digit-char-p (char string i))) seen t) (incf i))
        (unless seen (return-from parse-html-float nil))
        (incf exponent (* sign e))))
    (when (< i n) (return-from parse-html-float nil))
    (let ((value (* (float mantissa 1d0) (expt 10d0 exponent))))
      (if negative (- value) value))))

(defun decimal-places (string)
  "How many digits STRING (a number) has after its point."
  (let ((point (and string (position #\. string))))
    (if point
        (- (or (position-if-not #'ascii-digit-p string :start (1+ point)) (length string))
           (1+ point))
        0)))

(defun step-parameters (element)
  "step, minimum (or NIL), maximum (or NIL), step base and the places of
decimals of the number or range field ELEMENT."
  (let* ((range (string= (input-type element) "range"))
         (step-text (get-attribute element "step"))
         (step (let ((s (and step-text (parse-html-float step-text))))
                 (if (and s (plusp s)) s 1d0)))
         (min-text (get-attribute element "min"))
         (min (or (and min-text (parse-html-float min-text)) (and range 0d0)))
         (max-text (get-attribute element "max"))
         (max (or (and max-text (parse-html-float max-text)) (and range 100d0)))
         (value-text (get-attribute element "value"))
         (base (or (and min-text (parse-html-float min-text))
                   (and value-text (parse-html-float value-text))
                   (and range min)
                   0d0)))
    (when (and range (< max min)) (setf max min))
    (values step min max base
            (max (decimal-places step-text) (decimal-places min-text)
                 (if (and (null min-text) value-text) (decimal-places value-text) 0)))))

(defun round-places (x places)
  (let ((scale (expt 10d0 places)))
    (/ (fround (* x scale)) scale)))

(defun format-step-value (x)
  (let ((x (if (zerop x) 0d0 x)))
    (if (and (= x (ftruncate x)) (< (abs x) 1d15))
        (format nil "~D" (truncate x))
        (str (jnum x)))))

(defun aligned-value (value step min max base mode)
  "VALUE on the steps from BASE (MODE :up, :down or :nearest), within MIN and MAX."
  (flet ((steps (v mode)
           (let ((q (/ (- v base) step)))
             (+ base (* step (ecase mode
                               (:up (fceiling (- q 1d-9)))
                               (:down (ffloor (+ q 1d-9)))
                               (:nearest (fround q))))))))
    (let ((v (steps value mode)))
      (when (and max (> v max)) (setf v (steps max :down)))
      (when (and min (< v min)) (setf v (steps min :up)))
      v)))

;; html.lisp's control-value calls this before the file defines it
(defun sanitized-range-value (element text)
  "The value of the range field ELEMENT whose value is TEXT (or NIL), as
Chrome sanitizes it: a number within min and max on the steps (the
nearest, the upper one of two), else the one in the middle."
  (multiple-value-bind (step min max base places) (step-parameters element)
    (let* ((number (and text (parse-html-float text)))
           (v (or number (+ min (/ (- max min) 2))))
           (q (/ (- (max min (min max v)) base) step))
           (aligned (+ base (* step (ffloor (+ q 1/2 1d-9))))))
      (when (> aligned max) (setf aligned (- aligned step)))
      (when (< aligned min) (setf aligned (+ aligned step)))
      (format-step-value (round-places aligned places)))))

(defun current-step-value (element)
  "The number of the value of the number or range field ELEMENT, or NIL
(a range field's value is always a number)."
  (parse-html-float (control-value element)))

(defun stepped-value (element key)
  "The value that KEY gives the number or range field ELEMENT (Up and
Down on a number field; the arrows, Home, End, PageUp and PageDown on a
range), or NIL."
  (multiple-value-bind (step min max base places) (step-parameters element)
    (let* ((range (string= (input-type element) "range"))
           (current (or (current-step-value element) 0d0))
           (delta (case key
                    ((:up :right) step)
                    ((:down :left) (- step))
                    (:page-up (if range (max step (/ (- max min) 10)) nil))
                    (:page-down (if range (- (max step (/ (- max min) 10))) nil))))
           (new (cond ((and range (eq key :home)) (aligned-value min step min max base :up))
                      ((and range (eq key :end)) (aligned-value max step min max base :down))
                      ((null delta) nil)
                      (range (aligned-value (+ current delta) step min max base :nearest))
                      ((and (plusp delta) min (< current min))
                       (aligned-value min step min max base :up))
                      ((and (minusp delta) max (> current max))
                       (aligned-value max step min max base :down))
                      ((/= (round-places (/ (- current base) step) 9)
                           (fround (/ (- current base) step)))
                       ;; off the steps: to the step next to it
                       (aligned-value current step min max base (if (plusp delta) :up :down)))
                      (t (aligned-value (+ current delta) step min max base
                                        (if (plusp delta) :down :up))))))
      (and new (format-step-value (round-places new places))))))

(defun set-value-by-user (element value)
  "The user changed the value of the number or range field ELEMENT to
VALUE: input and change, as Chrome."
  (unless (string= value (control-value element))
    (set-control-value element value)
    (setf (getf (node-plist element) :committed-value) value)
    (invalidate :control element)
    (fire-event element "input" :bubbles t :composed t)
    (fire-event element "change" :bubbles t)))

(defun field-key (element key)
  "KEY on the focused input ELEMENT when the field takes it: a number or a
range steps, Escape empties a search field.  True when it did."
  (let ((type (input-type element)))
    (cond ((or (control-disabled-p element) (has-attribute element "readonly")) nil)
          ((or (and (string= type "number") (member key '(:up :down)))
               (and (string= type "range")
                    (member key '(:up :down :left :right :home :end :page-up :page-down))))
           (let ((value (stepped-value element key)))
             (when value (set-value-by-user element value))
             t))
          ((and (string= type "search") (eq key :escape)
                (plusp (length (control-value element))))
           (set-control-value element "")
           (invalidate :control element)
           (fire-event element "input" :bubbles t :composed t)
           (fire-event element "search" :bubbles t)
           t))))

(defun range-click (element x)
  "A press on the range field ELEMENT at X (in the viewport): the value is
the one at X, unless X is on the thumb (as Chrome, whose thumb is 16 px
wide and moves between the ends of the field)."
  (when (and (html-named-p element "input") (string= (input-type element) "range")
             (not (control-disabled-p element)))
    (multiple-value-bind (left top width) (element-client-rect element)
      (declare (ignore top))
      (when (> width 16)
        (multiple-value-bind (step min max base places) (step-parameters element)
          (let* ((current (or (current-step-value element) min))
                 (track (- width 16))
                 (thumb (+ left 8 (* track (if (> max min) (/ (- current min) (- max min)) 0)))))
            (unless (<= (- thumb 8) x (+ thumb 8))
              (let* ((fraction (max 0 (min 1 (/ (- x left 8) track))))
                     (value (aligned-value (+ min (* fraction (- max min))) step min max base
                                           :nearest)))
                (set-value-by-user element (format-step-value (round-places value places)))))))))))

;;; where the keys move the caret of a text control (as Chrome on Linux)

(defun word-unit-p (c)
  "True for what words are made of: letters, digits, _ and the characters beyond ASCII."
  (or (ascii-alphanumeric-p c) (char= c #\_)
      (and (> (char-code c) 127) (not (member (char-code c) '(#xA0 #x3000))))))

(defun word-start-before (units position)
  "Ctrl+Left: past the white space, to the start of the word before (a
punctuation character is a word of its own)."
  (loop while (and (> position 0) (ascii-whitespace-p (char units (1- position))))
        do (decf position))
  (cond ((zerop position) 0)
        ((word-unit-p (char units (1- position)))
         (loop while (and (> position 0) (word-unit-p (char units (1- position))))
               do (decf position))
         position)
        (t (1- position))))

(defun word-end-after (units position)
  "Ctrl+Right: past the white space, to the end of the word after."
  (let ((n (length units)))
    (loop while (and (< position n) (ascii-whitespace-p (char units position)))
          do (incf position))
    (cond ((= position n) n)
          ((word-unit-p (char units position))
           (loop while (and (< position n) (word-unit-p (char units position)))
                 do (incf position))
           position)
          (t (1+ position)))))

(defun line-start (units position)
  (let ((newline (position #\Newline units :end position :from-end t)))
    (if newline (1+ newline) 0)))

(defun line-end (units position)
  (or (position #\Newline units :start position) (length units)))

(defun vertical-caret (element units position direction)
  "Up or Down (DIRECTION :up, :down) from POSITION: as Chrome, the row
(the line as drawn) above or below, nearest to the x of the caret, or the
start (the end) from the first (the last) row.  The x of the first of the
moves that follow each other is kept.  Second value: what to keep for
the next move, (:x X) or (:column COLUMN); third: true when the caret
belongs to the end of the row it went to (the line wraps there)."
  (let* ((host (window-host *window*))
         (goal (getf (node-plist element) :goal-column))
         (goal (and goal (eql (cdr goal) position) (car goal))))
    (funcall (host-flush-layout host))
    (multiple-value-bind (to x upstream)
        (funcall (host-vertical-caret host) element position direction
                 (and (eq (first goal) :x) (second goal)))
      (if to
          (values (max 0 (min to (length units))) (list :x x) upstream)
          ;; (no layout: by the lines of the text)
          (multiple-value-bind (to column)
              (logical-vertical-caret units position direction
                                      (and (eq (first goal) :column) (second goal)))
            (values to (list :column column) nil))))))

(defun row-edge-caret (element units position direction)
  "Home or End (DIRECTION :home, :end) from POSITION: as Chrome, the start
or the end of the row (the line as drawn) of the caret.  Second value:
true when the caret belongs to the end of that row (the line wraps
there)."
  (let ((host (window-host *window*)))
    (funcall (host-flush-layout host))
    (multiple-value-bind (to upstream) (funcall (host-row-edge-caret host) element position direction)
      (if to
          (values (max 0 (min to (length units))) upstream)
          ;; (no layout: the line of the text)
          (values (if (eq direction :home)
                      (line-start units position)
                      (line-end units position))
                  nil)))))

(defun logical-vertical-caret (units position direction goal-column)
  "Up or Down (DIRECTION :up, :down) from POSITION by the lines of the
text: the column GOAL-COLUMN (else the caret's) on the line before or
after, or the start (the end) on the first (the last) line.  Second
value: that column."
  (let* ((start (line-start units position))
         (column (or goal-column (- position start))))
    (values (if (eq direction :up)
                (if (zerop start)
                    0
                    (min (+ (line-start units (1- start)) column) (1- start)))
                (let ((end (line-end units position)))
                  (if (= end (length units))
                      end
                      (min (+ end 1 column) (line-end units (1+ end))))))
            column)))

(defun move-text-caret (element key &key shift ctrl)
  "An arrow key, Home or End in the text control ELEMENT: the caret moves
(Ctrl: by word, or to the start or end of all the text), or with Shift
the selection grows or shrinks at its moving end."
  (multiple-value-bind (start end) (selection-range element)
    (let* ((units (js-string (control-value element)))
           (backward (eq (getf (node-plist element) :selection-direction) :backward))
           (anchor (if backward end start))
           (moving (if backward start end))
           (collapsed (= start end))
           (column nil) (upstream nil)
           (to (ecase key
                 (:left (cond (ctrl (word-start-before units (if (or shift collapsed) moving start)))
                              ((or shift collapsed) (caret-step units moving :back))
                              (t (min start end))))
                 (:right (cond (ctrl (word-end-after units (if (or shift collapsed) moving end)))
                               ((or shift collapsed) (caret-step units moving :forward))
                               (t (max start end))))
                 ((:home :end)
                  (cond ((and ctrl (eq key :home)) 0)
                        (ctrl (length units))
                        (t (multiple-value-bind (to u) (row-edge-caret element units moving key)
                             (setf upstream u)
                             to))))
                 ((:up :down)
                  (multiple-value-bind (to c u) (vertical-caret element units moving key)
                    (setf column c upstream u)
                    to)))))
      (if shift
          (extend-selection element anchor to)
          (set-caret element to))
      (when column
        (setf (getf (node-plist element) :goal-column) (cons column to)))
      (when upstream
        (setf (getf (node-plist element) :caret-upstream) to)))))

(defun replace-selection (element text input-type data &key delete)
  "The user types TEXT over the selection of ELEMENT (or at its caret).
DELETE: :back or :forward removes the character next to a collapsed caret,
:word-back or :word-forward the word (Ctrl+Backspace, Ctrl+Delete)."
  (multiple-value-bind (start end) (selection-range element)
    (when (> start end) (rotatef start end))
    (let ((units (js-string (control-value element))))
      (when (and delete (= start end))
        (ecase delete
          (:back (setf start (caret-step units start :back)))
          (:forward (setf end (caret-step units end :forward)))
          (:word-back (setf start (word-start-before units start)))
          (:word-forward (setf end (word-end-after units end)))))
      (let ((text-units (js-string text)))
        (edit-control-value element
                            (lisp-string (concat (subseq units 0 start) text-units
                                                 (subseq units end)))
                            input-type data
                            (+ start (length text-units))
                            start end)))))

(defun edit-control-value (element new-value input-type data &optional caret from to)
  "The user changes the value of the text control ELEMENT; the caret goes to
CARET.  FROM and TO, when known: the units of the old value that were
replaced (its OpaqueRanges move by them)."
  (when (fire-input-event element "beforeinput" input-type data)
    (let ((max (let ((s (get-attribute element "maxlength")))
                 (and s (parse-integer s :junk-allowed t)))))
      (when (and max (>= max 0) (> (length new-value) max)
                 (> (length new-value) (length (control-value element))))
        (setf new-value (subseq new-value 0 (max max (length (control-value element)))))))
    (cond ((string= new-value (control-value element))
           (when caret (set-caret element (min caret (length (js-string new-value))))))
          (t
           (let ((old (control-value element)))
             (setf (getf (node-plist element) :value) new-value
                   (getf (node-plist element) :dirty-value) t)
             (opaque-ranges-value-changed element old new-value from to))
           (if caret
               (set-caret element (min caret (length (js-string new-value))))
               (progn (remf (node-plist element) :selection-start)
                      (remf (node-plist element) :selection-end)))
           (invalidate :control element)
           (fire-input-event element "input" input-type data)))))

(defun user-type-text (window text)
  "The user typed TEXT.  True when a control (or a key handler) took it.
While text is composed, TEXT is what the input method commits in its
place (COMPOSITION)."
  (when (window-composition window)
    (return-from user-type-text (user-commit-composition window text)))
  (with-window (window)
    (keyboard-input window)
    (let ((handled nil))
      (loop for c across text
            do (let ((target (focused-element window)))
                 (when (and (dispatch-key-event window "keydown" c)
                            (dispatch-key-event window "keypress" c))
                   (let ((target (focused-element window)))
                     (cond ((and target (text-control-p target))
                            (setf handled t)
                            (replace-selection target (string c) "insertText" (string c)))
                           ((and target (editing-host-p target))
                            (setf handled t)
                            (editing-type target (string c)))
                           ((and target (html-named-p target "select")
                                 (not (has-attribute target "multiple"))
                                 (not (control-disabled-p target)) (key-character c))
                            ;; type-ahead, unless the key already did it
                            (setf handled t)
                            (if (eql (wdata :select-typed window) (ascii-downcase-char c))
                                (setf (wdata :select-typed window) nil)
                                (select-key window target c))))))
                 (when target (setf handled (or handled (text-control-p target)
                                                (editing-host-p target))))
                 (dispatch-key-event window "keyup" c)))
      handled)))

(defun implicit-submission-field-p (element)
  "True for the fields from which Enter submits the form, which also block
implicit submission when the form has no submit button.  As in Chrome: the
text fields and number, not the date and time fields."
  (and (html-named-p element "input")
       (member (input-type element) '("text" "search" "tel" "url" "email" "password" "number")
               :test #'string=)))

(defun implicit-submission (element trigger)
  "The user pressed Enter in ELEMENT (HTML: implicit submission).  The form's
default button, its first submit button, gets a click; when it is disabled,
the form is not submitted.  Without one, the form is submitted when it has
only one field that blocks implicit submission.  TRIGGER is false for the
controls that are not such fields (check boxes, date fields): as in Chrome,
the first submit button that is not disabled gets the click, and a form
without one is not submitted."
  (let ((form (control-form element)))
    (when form
      (let ((fields 0))
        (do-descendants (d (if (has-attribute form "id") (node-root form) form))
          (when (and (html-named-p d "input" "button") (eq (control-form d) form))
            (cond ((member (button-type d) '("submit" "image") :test #'string=)
                   (cond ((not (control-disabled-p d))
                          (synthetic-click d)
                          (return-from implicit-submission))
                         (trigger (return-from implicit-submission))))
                  ((implicit-submission-field-p d) (incf fields)))))
        (when (and trigger (= fields 1))
          (request-submit form nil))))))

(defun tab-focusable-p (element)
  "True when ELEMENT is focusable and rendered, and its tabindex is not negative."
  (and (focusable-p element)
       (let ((index (tabindex-value element))) (or (null index) (>= index 0)))
       (focus-rendered-p element)))

(defun sequential-focus-p (element)
  "True when Tab can go to ELEMENT: it is focusable and rendered, and its
tabindex is not negative.  A scroll container that is focusable only as one,
as Chrome, only when Tab goes to nothing in it (a scroll container in it
that is TAB-FOCUSABLE-P is one Tab goes to, or has one in it)."
  (and (tab-focusable-p element)
       (or (focusable-by-markup-p element)
           (do-descendants (d element t)
             (when (and (element-p d) (tab-focusable-p d))
               (return nil))))))

(defun radio-stop-p (element current)
  "False for a radio button that Tab passes by, the focus being on CURRENT
(as Chrome): another radio button of the group of CURRENT; in a group, the
checked button, or the first one when none is, is the only stop."
  (or (not (and (html-named-p element "input") (string= (input-type element) "radio")))
      (let ((group (radio-group element)))
        (and (not (member current group))
             (cond ((control-checked-p element) t)
                   ((some #'control-checked-p group) nil)
                   (t (eq element
                          (find-element (or (control-form element) (node-root element))
                                        (lambda (e) (or (eq e element) (member e group)))))))))))

(defun positive-tabindex-p (element)
  (plusp (or (tabindex-value element) 0)))

(defun focus-order (document &optional current)
  "The elements that Tab goes to in DOCUMENT, in their order (HTML: the
sequential navigation order): those with a positive tabindex by it, then
the others in tree order.  CURRENT (the focused element) is in it too."
  (flush-layout)
  (let* ((all (find-elements document
                             (lambda (e)
                               (or (eq e current)
                                   (and (sequential-focus-p e) (radio-stop-p e current))))))
         (positive (stable-sort (remove-if-not #'positive-tabindex-p all) #'<
                                :key #'tabindex-value)))
    (append positive (remove-if #'positive-tabindex-p all))))

(defun next-focus (document current start backward)
  "Where Tab (BACKWARD: Shift+Tab) goes from START, the focused element
CURRENT or the sequential focus navigation starting point, or NIL.  After
the last one, :NONE (as Chrome, the focus leaves the page for the browser's
controls); from there it goes round to the first."
  (let* ((order (focus-order document current))
         (order (if backward (reverse order) order))
         (tail (and start (member start order))))
    (cond ((null order) nil)
          (tail (or (second tail) :none))
          ((null start) (first order))
          (t
           ;; a starting point that is not in the order: the next one after
           ;; it (before it) in tree order, among those of tabindex 0
           (let ((index (make-hash-table :test 'eq))
                 (i 0)
                 (element (event-target-element start)))
             (do-descendants (e document)
               (when (element-p e) (setf (gethash e index) (incf i))))
             (let ((at (gethash element index)))
               (cond ((null at) (first order))
                     ((find-if (lambda (e)
                                 (and (not (positive-tabindex-p e))
                                      (if backward
                                          (< (gethash e index) at)
                                          (> (gethash e index) at))))
                               order))
                     ;; nothing after it: as after the last one (Chrome)
                     (t :none))))))))

(defun frame-tab-window (element window)
  "The window of the frame that the iframe ELEMENT of WINDOW shows, or NIL."
  (and (html-named-p element "iframe")
       (let ((frame (getf (node-plist element) :content-window)))
         (and frame (eq (wdata :parent-window frame) window)
              (eq (wdata :frame-element frame) element)
              frame))))

(defun tab-destination (window current start backward)
  "Where Tab (BACKWARD: Shift+Tab) goes from START (CURRENT focused) in
WINDOW, across the frames as Chrome: (values window element), the element
NIL for a frame with nothing to focus (its document has the focus); :NONE
after the last one of the page; NIL when there is nothing."
  (let ((entering nil))
    (dotimes (i 64 nil)
      (let ((next (next-focus (window-document window) current start backward)))
        (cond ((and (member next '(nil :none)) entering)
               ;; went into a frame that has nothing to focus
               (return (values window nil)))
              ((member next '(nil :none))
               (let ((parent (wdata :parent-window window))
                     (element (wdata :frame-element window)))
                 (if (and parent element (connected-p element))
                     ;; out of the frame: on in the parent from its iframe
                     (setf current element start element window parent)
                     (return next))))
              ((frame-tab-window next window)
               (setf window (frame-tab-window next window)
                     current nil start nil entering t))
              (t (return (values window next))))))))

(defun radio-p (element)
  (and (html-named-p element "input") (string= (input-type element) "radio")))

(defun move-radio (radio backward)
  "An arrow key on the radio button RADIO, as Chrome: the next (BACKWARD:
the previous) button of its group that the user can reach, going round,
is focused and clicked (it is checked, with input and change).  True when
there is one."
  (let* ((others (radio-group radio))
         (group (and others
                     (find-elements (or (control-form radio) (node-root radio))
                                    (lambda (e) (or (eq e radio) (member e others))))))
         (group (if backward (reverse group) group))
         (next (find-if (lambda (e)
                          (and (not (control-disabled-p e)) (focus-rendered-p e)))
                        (append (rest (member radio group)) (ldiff group (member radio group))))))
    (when next
      (focus-element-1 next :scroll t :visible t)
      (dispatch-event next (make-js-event "PointerEvent" "click" :bubbles t :cancelable t
                                                                :composed t
                                                                :fields (mouse-fields 0 0)))
      t)))

(defun user-key (window key &key ctrl shift alt meta)
  "The user pressed KEY (a keyword such as :return, :backspace, :tab).
True when the page took the key (the window should not use it)."
  (when (window-composition window)
    ;; (while text is composed the input method has the keys: Escape
    ;; takes away what is composed, the others do nothing here)
    (return-from user-key
      (if (eq key :escape) (user-cancel-composition window) t)))
  (unless (eq key :escape) (note-user-activation window))
  (with-window (window)
    (keyboard-input window)
    (setf (wdata :select-typed window) nil)
    (let* ((target (focused-element window))
           (proceed (dispatch-key-event window "keydown" key :ctrl ctrl :shift shift
                                                              :alt alt :meta meta))
           (handled (not proceed)))
      (when proceed
        (let ((target (focused-element window)))
          (when (and target (html-named-p target "select") (not (has-attribute target "multiple"))
                     (not (control-disabled-p target)) (not (or ctrl alt meta))
                     (member key '(:return :enter :space))
                     (not (eq (open-select window) target)))
            (dispatch-key-event window "keypress" key))
          (if (or (and target (html-named-p target "select")
                       (not (has-attribute target "multiple"))
                       (not (control-disabled-p target)) (not (or ctrl alt meta))
                       (select-key window target key))
                  (and target (html-named-p target "input") (not (or ctrl alt meta shift))
                       (field-key target key))
                  (and target (editing-host-p target) (not (or alt meta))
                       (cond ((member key '(:return :enter))
                              (dispatch-key-event window "keypress" key :shift shift)
                              (editing-key target key :ctrl ctrl :shift shift))
                             ((and (eq key :space) (not ctrl))
                              (when (dispatch-key-event window "keypress" #\Space)
                                (editing-type target " "))
                              t)
                             (t (editing-key target key :ctrl ctrl :shift shift)))))
              (setf handled t)
              (case key
                ((:return :enter)
                 (when target
                   (dispatch-key-event window "keypress" key)
                   (cond ((html-named-p target "textarea")
                          (when (text-control-p target)
                            (replace-selection target (string #\Newline) "insertLineBreak" nil))
                          (setf handled t))
                         ((and (html-named-p target "select") (has-attribute target "multiple"))
                          ;; a list box submits, as in Chrome
                          (implicit-submission target nil)
                          (setf handled t))
                         ((implicit-submission-field-p target)
                          (commit-change target)
                          (implicit-submission target t)
                          (when (string= (input-type target) "search")
                            (fire-event target "search" :bubbles t))
                          (setf handled t))
                         ((text-control-p target)     ; the date and time fields
                          (commit-change target)
                          (implicit-submission target nil)
                          (setf handled t))
                         ((or (html-named-p target "a" "button" "summary")
                              (and (html-named-p target "input")
                                   (member (input-type target) '("submit" "button" "reset" "image")
                                           :test #'string=)))
                          (synthetic-click target)
                          (setf handled t))
                         ((html-named-p target "input" "select")
                          ;; check boxes, radio buttons and the date fields
                          ;; submit with a submit button (as in Chrome; the
                          ;; others open a chooser there)
                          (when (and (html-named-p target "input")
                                     (not (member (input-type target) '("color" "file" "hidden")
                                                  :test #'string=)))
                            (implicit-submission target nil))
                          (setf handled t)))))
                (:backspace
                 (when (and target (text-control-p target))
                   (multiple-value-bind (start end) (selection-range target)
                     (when (or (/= start end) (plusp start))
                       (if ctrl
                           (replace-selection target "" "deleteWordBackward" nil :delete :word-back)
                           (replace-selection target "" "deleteContentBackward" nil
                                              :delete :back))))
                   (setf handled t)))
                (:delete
                 (when (and target (text-control-p target))
                   (multiple-value-bind (start end) (selection-range target)
                     (when (or (/= start end)
                               (< end (length (js-string (control-value target)))))
                       (if ctrl
                           (replace-selection target "" "deleteWordForward" nil :delete :word-forward)
                           (replace-selection target "" "deleteContentForward" nil
                                              :delete :forward))))
                   (setf handled t)))
                ((:left :right :home :end :up :down)
                 (cond ((and target (member key '(:left :right :up :down)) (radio-p target)
                             (move-radio target (member key '(:left :up))))
                        (setf handled t))
                       ((and target (text-control-p target))
                        (move-text-caret target (logical-arrow target key) :shift shift :ctrl ctrl)
                        (setf handled t))))
                (:space
                 (cond ((and target (text-control-p target))
                        (when (dispatch-key-event window "keypress" #\Space)
                          (replace-selection target " " "insertText" " "))
                        (setf handled t))
                       ((and target (or (html-named-p target "button" "summary")
                                        (html-named-p target "input")))
                        (synthetic-click target)
                        (setf handled t))))
                (:tab
                 (multiple-value-bind (to next)
                     (tab-destination window target (or target (focus-start window)) shift)
                   (cond ((eq to :none)
                          ;; the focus leaves the page: the next Tab starts again
                          (user-focus-window (top-window window))
                          (with-window ((top-window window))
                            (focus-element-1 nil)
                            (set-focus-start nil))
                          (setf handled t))
                         (to
                          (user-focus-window to)
                          (with-window (to)
                            (if next
                                (focus-element-1 next :scroll t :visible t)
                                (set-focus-start nil)))
                          (setf handled t)))))
                (:a
                 ;; Ctrl+A: all the text of the control
                 (when (and ctrl target (text-control-p target))
                   (set-caret target 0 (length (js-string (control-value target))))
                   (setf handled t)))
                (:escape
                 (let ((modal (blocking-modal (window-document window))))
                   (cond ((wdata :open-select window)
                          (close-select window)
                          (setf handled t))
                         ;; a close request: the topmost auto popover is hidden,
                         ;; or the topmost modal dialog is canceled
                         ((popover-close-request (window-document window))
                          (setf handled t))
                         (modal
                          (dialog-cancel modal)
                          (setf handled t))
                         ((and target (text-control-p target))
                          (setf handled t)))))
                (t nil)))))
      (dispatch-key-event window "keyup" key :ctrl ctrl :shift shift :alt alt :meta meta
                                             :target (or (focused-element window) target))
      handled)))

;;; ---- other notifications from the browser

(defun dispatch-simple-event (window node type &key bubbles cancelable)
  (with-window (window)
    (fire-event (or node window) type :bubbles bubbles :cancelable cancelable)))

(defun notify-scroll (window)
  "The viewport of WINDOW was scrolled: scroll at its document in a task,
with those of its scroll containers (NOTE-ELEMENT-SCROLL)."
  (note-element-scroll (window-document window) window))

(defun notify-resize (window)
  "The viewport of WINDOW changed its size: as Chrome, resize fires at the
next frame (the resize steps of UPDATE-THE-RENDERING), the media queries
are looked at then."
  (setf (wdata :resize-pending window) t)
  (request-rendering-update window))

(defun notify-layout-done (window)
  "Layout was done again: the observers of sizes and intersections look."
  (with-window (window)
    (schedule-focus-fixup window)
    (schedule-lazy-image-check window)
    (js-entry (call-helper "layoutChanged"))))

(defun manual-scroll-restoration-p (window)
  "history.scrollRestoration of WINDOW is \"manual\": going back or forward
in its document leaves the scroll where it is."
  (equal (wdata :scroll-restoration window) "manual"))

(defun notify-popstate (window url-string state &optional nav-target)
  "The user went back or forward to an entry of this document (NAV-TARGET:
its NAV-ENTRY).  As HTML (traverse the history): the navigate event first,
which may cancel it (then NIL) or take it over (then :INTERCEPTED);
popstate fires now, before the window restores the scroll; hashchange is
a task, so it sees the restored scroll."
  (unless (navigation-traverse window nav-target)
    ;; (the microtasks of the event (its precommit handlers, the promises
    ;; of a canceled traversal) run in a task, after the browser has put
    ;; the history back)
    (with-window (window) (queue-task (lambda () nil)))
    (return-from notify-popstate nil))
  (with-window (window)
    (let ((old (current-url-string)))
      (set-current-url url-string)
      (setf (wdata :history-state window) (or state :null))
      (navigation-traverse-commit window nav-target)
      ;; (as Chrome: when the scripts took the traversal over, popstate is
      ;; a task, after the promise of a handler that does nothing settles;
      ;; WPT intercept-popstate-no-handler)
      (if (wdata :nav-traverse-intercepted window)
          (queue-task
           (lambda ()
             (fire-event *window* "popstate" :iface "PopStateEvent"
                                             :fields (list "state" (or state :null)))))
          (fire-event window "popstate" :iface "PopStateEvent"
                                        :fields (list "state" (or state :null))))
      ;; hashchange: as Chrome, when only the fragment differs (from an
      ;; entry of pushState with another URL, none)
      (flet ((without-fragment (s) (subseq s 0 (or (position #\# s) (length s)))))
        (when (and (string= (without-fragment old) (without-fragment url-string))
                   (string/= old url-string))
          (queue-task
           (lambda ()
             (fire-event *window* "hashchange" :iface "HashChangeEvent"
                                               :fields (list "oldURL" (js-string old)
                                                             "newURL" (js-string url-string)))))))))
  ;; (:INTERCEPTED: the scripts took the traversal over; the window does not
  ;; restore the scroll now: NAVIGATION-SCROLL-RESTORER)
  (if (shiftf (wdata :nav-traverse-intercepted window) nil) :intercepted t))

(defun run-animation-frames (window)
  (declare (ignore window))
  nil)

;;; ---- dragging the thumb of a range field

(defun range-value-at (element x)
  "The value of the range field ELEMENT whose thumb is under X (in the
viewport), as a string.  As Chrome: the thumb is 16 px wide and moves
between the ends of the field (as RANGE-CLICK); the value is the step
nearest to it (a half step goes up)."
  (multiple-value-bind (left top width) (element-client-rect element)
    (declare (ignore top))
    (multiple-value-bind (step min max base places) (step-parameters element)
      (let* ((track (max 1 (- width 16)))
             (fraction (max 0 (min 1 (/ (- x left 8) track))))
             (wanted (+ min (* fraction (- max min))))
             (on-step (+ base (* step (ffloor (+ (/ (- wanted base) step) 1/2)))))
             (value (aligned-value on-step step min max base :nearest)))
        (format-step-value (round-places value places))))))

(defun range-press (window target)
  "The main button was pressed on TARGET: on a range field, dragging moves
its thumb until the release."
  (setf (wdata :range-drag window)
        (and (html-named-p target "input") (string= (input-type target) "range")
             (not (control-disabled-p target))
             (list target (control-value target)))))

(defun range-drag (window x)
  "The pointer moved to X with the main button held after a press on a
range field: its value follows (input; change comes with the release)."
  (let* ((drag (wdata :range-drag window))
         (element (first drag)))
    (when (and element (connected-p element))
      (let ((value (range-value-at element (node-client-x element x))))
        (unless (string= value (control-value element))
          (set-control-value element value)
          (invalidate :control element)
          (fire-event element "input" :bubbles t :composed t))))))

(defun range-release (window)
  "The main button was released after a press on a range field: change
when the drag changed its value."
  (let ((drag (wdata :range-drag window)))
    (setf (wdata :range-drag window) nil)
    (destructuring-bind (&optional element before) drag
      (when (and element (connected-p element)
                 (not (string= before (control-value element))))
        (fire-event element "change" :bubbles t)))))

;;; ---- the clipboard: Ctrl+C, Ctrl+X, Ctrl+V and Ctrl+A

(defun control-selected-text (element)
  "The text selected in the text control ELEMENT (\"\" for a password)."
  (if (and (html-named-p element "input") (string= (input-type element) "password"))
      ""
      (multiple-value-bind (start end) (selection-range element)
        (lisp-string (subseq (js-string (control-value element)) (min start end)
                             (max start end))))))

(defun clipboard-event-target (window control)
  "Where copy, cut and paste go: the focused text control, else the element
where the selection starts, else the body."
  (or control
      (let* ((object (wdata :selection window))
             (r (and object (selection-state-range (unwrap object))))
             (node (and r (dom-range-start-node r))))
        (loop while (and node (not (element-p node)))
              do (setf node (node-parent node)))
        (and node (connected-p node) node))
      (document-body (window-document window))
      (document-element (window-document window))))

(defun fire-clipboard-event (target type text)
  "Dispatch the ClipboardEvent TYPE at TARGET with a clipboardData that has
TEXT (or nothing).  The event (canceled or not) and its clipboardData."
  (let* ((data (call-helper "makeClipboardData" (if text (js-string text) :null)))
         (event (make-js-event "ClipboardEvent" type :bubbles t :cancelable t :composed t
                                                     :fields (list "clipboardData" data))))
    (values (dispatch-event target event) data)))

(defun user-clipboard-key (window key)
  "Ctrl and KEY (:c copy, :x cut, :v paste, :a select all) that the page
did not take: copy, cut and paste fire, and unless the page cancels them,
the selection (of the focused text control, else of the document) goes
to the clipboard, is cut from the control, or the clipboard is pasted
into it; a canceled copy puts on the clipboard what the page set with
clipboardData.setData.  True when something was done."
  (with-window (window)
    (let* ((focus (focused-element window))
           (control (and focus (html-named-p focus "input" "textarea") focus))
           (editable (and control (text-control-p control)))
           ;; contenteditable: the document's selection is edited in it
           (host (and focus (not control) (find-editing-host focus))))
      (case key
        ((:c :x)
         (let ((text (if control (control-selected-text control) (selection-string window)))
               (type (if (eq key :c) "copy" "cut")))
           (multiple-value-bind (proceed data)
               (fire-clipboard-event (clipboard-event-target window control) type nil)
             (cond ((not proceed)
                    (let ((set (call-helper "clipboardDataText" data)))
                      (when (stringp set)
                        (clairn/platform:set-clipboard-text (lisp-string set)))))
                   ((plusp (length text))
                    (clairn/platform:set-clipboard-text text)
                    (when (eq key :x)
                      (cond (editable (replace-selection control "" "deleteByCut" nil))
                            ((and host (connected-p host))
                             (edit-host-input host "deleteByCut" nil
                                              (lambda () (delete-edit-selection host)))))))))
           t))
        (:v
         (let* ((text (clairn/platform:clipboard-text))
                (proceed (fire-clipboard-event (clipboard-event-target window control)
                                               "paste" text)))
           (when (and proceed host (connected-p host) (plusp (length text)))
             (edit-host-input host "insertFromPaste" text
                              (lambda () (insert-text-at-caret host text))))
           (when (and proceed editable (connected-p control))
             (let ((text (if (html-named-p control "input")
                             ;; (a line of text: no line breaks)
                             (remove-if (lambda (c) (member (char-code c) '(10 13))) text)
                             text)))
               (when (plusp (length text))
                 (replace-selection control text "insertFromPaste" text))))
           t))
        (:a
         (unless control
           (user-select-all window)
           t))))))

;;; ---- dragging the selected text (as Chrome)
;;;
;;; A press on the selected text does not collapse the selection: moving
;;; the pointer drags it (dragstart at the text pressed, dragenter,
;;; dragleave and dragover at the elements under the pointer, drop where it
;;; is let go when the last dragover was canceled or it is editable, then
;;; dragend).  A drop into a text control or an editing host inserts the
;;; text (insertFromDrop); from an editing host it is moved (deleteByDrag).

(defun user-point-in-selection-p (window node offset)
  "True when the character OFFSET of the text NODE is in the selection of
WINDOW (a press there may drag it)."
  (with-window (window)
    (let ((r (selection-state-range (unwrap (selection-object)))))
      (and r (not (range-collapsed-p r))
           (let ((units (char-offset-units node offset)))
             (and (<= (point-compare (dom-range-start-node r) (dom-range-start-offset r)
                                     node units)
                      0)
                  (< (point-compare node units (dom-range-end-node r) (dom-range-end-offset r))
                     0)))))))

(defun user-point-in-control-selection-p (window control chars)
  "True when the character CHARS of the value of the focused text CONTROL
is in its selection (a press there may drag it)."
  (with-window (window)
    (and (eq (focused-element window) control)
         (multiple-value-bind (start end) (selection-range control)
           (let ((at (control-units-offset control chars)))
             (and (< start end) (<= start at) (< at end)))))))

;;; The drag (as Chrome's DragController and EventHandler): (wdata :drag
;;; window) of the window the drag started in (or the top-level window for
;;; one from outside the page), a plist:
;;;   :kind      :selection, :control (the selection of a text control),
;;;              :element (a draggable element, a link, an image) or
;;;              :outside (files or text from another application)
;;;   :data      the DataTransfer
;;;   :source    the node dragged (NIL from outside)
;;;   :allowed   the effectAllowed the source left in dragstart
;;;   :target    the element under the pointer at the last step
;;;   :over-only true when the next step fires only dragover (Chrome fires
;;;              dragenter, without dragover, at the step that changes the
;;;              target, then dragover from the next one)
;;;   :operation what a drop there would do, from the last dragenter or
;;;              dragover: "copy", "move", "link" or NIL (no drop)
;;;   :canceled  true when the page canceled that event
;;;   :range :host  what a dragged selection is (it is moved from an
;;;              editing host or a text control)
;;;   :files     the Files dragged from outside

(defun drag-event (target type data x y &key (buttons 1))
  "Dispatch the DragEvent TYPE at the node TARGET.  True unless canceled."
  (let ((cancelable (not (member type '("dragleave" "dragend") :test #'string=))))
    (dispatch-event target
                    (make-js-event "DragEvent" type :bubbles t :cancelable cancelable :composed t
                                   :fields (append (mouse-event-fields target x y :buttons buttons)
                                                   (list "dataTransfer" data))))))

(defun drag-state (data mode effect-allowed drop-effect &optional target)
  "Make DATA what the next drag event sees: its MODE, effectAllowed and
dropEffect; TARGET true for an event at the target (not at the source)."
  (call-helper "setDragState" data (js-string mode) (js-string effect-allowed)
               (js-string drop-effect) (and target t)))

(defun drop-target-editable (element)
  "What a drop at ELEMENT inserts into: a text control, an editing host, or NIL."
  (cond ((null element) nil)
        ((text-control-p element) element)
        (t (find-editing-host element))))

(defun effect-operations (allowed)
  "The operations that the effectAllowed ALLOWED lets a drop do."
  (cond ((member allowed '("uninitialized" "all") :test #'string=) '("copy" "link" "move"))
        ((string= allowed "copyLink") '("copy" "link"))
        ((string= allowed "copyMove") '("copy" "move"))
        ((string= allowed "linkMove") '("link" "move"))
        ((member allowed '("copy" "link" "move") :test #'string=) (list allowed))
        (t '())))

(defun default-operation (allowed)
  "The drop effect of dragenter and dragover, and the operation when the
page canceled them without setting it (Chrome's DefaultOperationForDrag)."
  (let ((ops (effect-operations allowed)))
    (cond ((null ops) "none")
          ((= (length ops) 3) "copy")
          ((member "move" ops :test #'string=) "move")
          (t (first ops)))))

(defun drag-text (data)
  "The text that a drop of DATA puts into a text control or an editing
host, or NIL."
  (lisp-value (call-helper "dragText" data)))

(defun drag-files-p (drag)
  (and (eq (getf drag :kind) :outside) (getf drag :files) t))

(defun drag-default-into (drag target)
  "What takes a drop of DRAG at TARGET when the page does not: the text
control or the editing host the text goes into, the file input that
takes the files, or NIL."
  (cond ((null target) nil)
        ((and (eq (getf drag :kind) :outside) (not (drag-text (getf drag :data))))
         ;; (files, or what is not known yet)
         (and (file-input-p target) (not (control-disabled-p target)) target))
        ((drag-text (getf drag :data)) (drop-target-editable target))))

(defun drag-operation (drag target canceled)
  "The operation of a drop at TARGET after its dragenter or dragover
(CANCELED: the page canceled it), or NIL."
  (if canceled
      (destructuring-bind (allowed effect set)
          (mapcar #'lisp-value (js-array-to-list (call-helper "dragResult" (getf drag :data))))
        (declare (ignore allowed))
        (let ((allowed (getf drag :allowed)))
          (cond ((not set) (let ((op (default-operation allowed)))
                             (and (string/= op "none") op)))
                ((member effect (effect-operations allowed) :test #'equal) effect)
                (t nil))))
      (let ((into (drag-default-into drag target)))
        (cond ((null into) nil)
              ((and (getf drag :host) (connected-p (getf drag :host))
                    (not (file-input-p into)))
               "move")
              (t "copy")))))

(defun shown-allowed (allowed)
  "The effectAllowed that dragenter, dragover and dragleave show: the
source's, or all (as Chrome, when the source left it uninitialized)."
  (if (string= allowed "uninitialized") "all" allowed))

(defun fire-source-drag (drag x y &key (buttons 1))
  "The drag event at the source of DRAG (dragged from the page)."
  (let ((source (getf drag :source)))
    (when (and source (connected-p source))
      (drag-state (getf drag :data) "protected" (getf drag :allowed) "none")
      (drag-event source "drag" (getf drag :data) x y :buttons buttons))))

(defun drag-step (window node x y)
  "One step of the drag of WINDOW, the pointer at NODE (viewport
coordinates X, Y), as Chrome: when the element under it changed, drag
at the source, dragenter there and dragleave at the one it left;
otherwise drag and dragover.  Two values: true when a drop there would
be taken, and what would take it when the page does not (DRAG-DEFAULT-INTO)."
  (let* ((drag (wdata :drag window))
         (data (getf drag :data))
         (target (event-target-element node))
         (old (getf drag :target))
         (allowed (shown-allowed (getf drag :allowed)))
         (fired nil) (canceled nil))
    (cond
      ((not (eq target old))
       (fire-source-drag drag x y)
       (when target
         (drag-state data "protected" allowed (default-operation (getf drag :allowed)) t)
         (setf fired t
               canceled (not (drag-event target "dragenter" data x y))))
       (let ((operation (and fired (drag-operation drag target canceled))))
         (when (and old (connected-p old))
           (drag-state data "protected" allowed "none" t)
           (drag-event old "dragleave" data x y))
         (setf (getf drag :target) target
               (getf drag :over-only) (and target t)
               (getf drag :operation) operation
               (getf drag :canceled) canceled)))
      (target
       (unless (getf drag :over-only) (fire-source-drag drag x y))
       (drag-state data "protected" allowed (default-operation (getf drag :allowed)) t)
       (setf canceled (not (drag-event target "dragover" data x y))
             (getf drag :over-only) nil
             (getf drag :operation) (drag-operation drag target canceled)
             (getf drag :canceled) canceled))
      (t (setf (getf drag :operation) nil)))
    (setf (wdata :drag window) drag)
    (values (and (getf drag :operation) t)
            (and (not canceled) (drag-default-into drag (getf drag :target))))))

(defun begin-drag (window kind source data &rest more)
  "dragstart was not canceled: the drag of SOURCE (KIND) with DATA begins."
  (setf (wdata :drag window)
        (list* :kind kind :data data :source source :target nil :operation nil
               :allowed (or (lisp-value (first (js-array-to-list (call-helper "dragResult" data))))
                            "uninitialized")
               more))
  t)

(defun user-drag-start (window node x y)
  "The user drags the selection of WINDOW, pressed at the text NODE
(viewport coordinates X, Y): dragstart.  True when the page let the drag
begin."
  (with-window (window)
    (when (text-control-p node)
      (return-from user-drag-start (control-drag-start window node x y)))
    (let* ((r (selection-state-range (unwrap (selection-object))))
           (text (selection-string window))
           (data (call-helper "makeDragData" (js-string text))))
      (when (and r (not (range-collapsed-p r)) (drag-event node "dragstart" data x y))
        (begin-drag window :selection node data
                    :range (make-live-range (dom-range-start-node r) (dom-range-start-offset r)
                                            (dom-range-end-node r) (dom-range-end-offset r))
                    :host (let ((parent (node-parent node)))
                            (and (element-p parent) (find-editing-host parent))))))))

(defun control-drag-start (window control x y)
  "The user drags the selected text of the text CONTROL: dragstart at it.
(A drop moves it: the control is editable.)"
  (multiple-value-bind (start end) (selection-range control)
    (let* ((units (js-string (control-value control)))
           (text (lisp-string (subseq units start end)))
           (data (call-helper "makeClipboardData" (js-string text))))
      (drag-state data "rw" "uninitialized" "none")
      (when (and (< start end) (drag-event control "dragstart" data x y))
        (begin-drag window :control control data :range (list start end) :host control)))))

;;; ---- dragging an element (as Chrome)
;;;
;;; A press of the main button on an element with draggable="true", a link
;;; or an image does not select: moved 4 px (Chrome's drag threshold) it
;;; drags the element (dragstart there, at the place pressed; canceled, the
;;; mouse events go on and nothing is selected).  A link carries its URL
;;; and its markup, an image its URL and its markup; the page gives the
;;; data of the others in dragstart (setData).

(defun element-draggable-p (element)
  "The IDL attribute draggable of ELEMENT: its attribute draggable says
\"true\" or \"false\", else links (with href) and images are."
  (let ((value (get-attribute element "draggable")))
    (cond ((and value (ascii-equal value "true")) t)
          ((and value (ascii-equal value "false")) nil)
          ((html-named-p element "img") t)
          ((html-named-p element "a") (has-attribute element "href"))
          (t nil))))

(defun user-draggable-at (window node)
  "What a press at NODE of WINDOW drags when the pointer moves (Chrome's
DraggableNode): the element and :image (an image), :element
(draggable=\"true\") or :link (a link), or NIL when the press selects
instead (it is in a text control or an editing host, or nothing around
it is draggable)."
  (declare (ignore window))
  (let* ((node (event-target-element node))
         (editable (and node (or (text-control-p node) (find-editing-host node)))))
    (do ((n node (node-parent n)))
        ((not (element-p n)) nil)
      (let ((value (get-attribute n "draggable")))
        (cond
          ;; draggable="false": not this one (but what is around it)
          ((and value (ascii-equal value "false")))
          ((and (html-named-p n "img") (element-box n))
           (return (values n :image)))
          ;; (an editable element: the text there is selected)
          (editable (return nil))
          ((and value (ascii-equal value "true"))
           (return (values n :element)))
          ((and (html-named-p n "a") (has-attribute n "href"))
           (return (values n :link))))))))

(defun user-element-drag-start (window element kind x y)
  "The user drags ELEMENT of WINDOW (KIND, from USER-DRAGGABLE-AT),
pressed at X, Y (viewport coordinates): dragstart there.  True when the
page let the drag begin."
  (with-window (window)
    (when (connected-p element)
      (let ((data (call-helper "makeElementDragData"
                               (js-string (string-downcase (symbol-name kind))) (wrap element))))
        (drag-state data "rw" "uninitialized" "none")
        (when (drag-event element "dragstart" data x y)
          (begin-drag window :element element data))))))

(defun user-drag-image (window)
  "The element that the page gave for the picture of the drag
(setDragImage in dragstart) and where the pointer is on it: element, x,
y.  NIL when it gave none (or it is not shown)."
  (with-window (window)
    (let* ((drag (wdata :drag window))
           (image (and drag (call-helper "dragImage" (getf drag :data)))))
      (when (and image (not (member image '(:null :undefined))))
        (destructuring-bind (element x y) (js-array-to-list image)
          (let ((element (unwrap-node element)))
            (when (and (element-p element) (connected-p element) (element-box element))
              (values element x y))))))))

(defun user-drag-over (window node x y)
  "The dragged selection or element is over NODE: one step of the drag
(DRAG-STEP).  True when a drop there would be taken.  Second value: the
text control or the editing host the text would go into (the page did
not cancel dragover: the browser shows where it goes), or NIL."
  (with-window (window)
    (when (wdata :drag window)
      (multiple-value-bind (accept into) (drag-step window node x y)
        (values accept (and into (not (file-input-p into)) into))))))

(defun finish-drag (window node x y &key index text offset)
  "The drag of WINDOW ends at NODE: drop when a drop there is taken, and
unless the page cancels it the text goes into the text control or the
editing host there (INDEX, TEXT, OFFSET: see USER-DROP) or the files into
the file input; otherwise drag and dragleave.  Then dragend at the
source.  True when it was dropped."
  (let ((drag (wdata :drag window)))
    (unless (eq (event-target-element node) (getf drag :target))
      ;; (the pointer is somewhere else than at the last step)
      (drag-step window node x y)
      (setf drag (wdata :drag window)))
    (setf (wdata :drag window) nil)
    (let* ((data (getf drag :data))
           (source (getf drag :source))
           (target (getf drag :target))
           (operation (getf drag :operation))
           (into (drag-default-into drag target))
           (host (getf drag :host))
           (dropped (and target (connected-p target) operation)))
      (cond
        (dropped
         (drag-state data "ro" (getf drag :allowed) operation t)
         (when (and (drag-event target "drop" data x y) into)
           (if (file-input-p into)
               (when (getf drag :files)
                 (choose-files into (files-for-input into (getf drag :files))))
               (let ((string (or (drag-text data) ""))
                     (range (getf drag :range))
                     (move (and (string= operation "move") host (connected-p host))))
                 (cond
                   ((zerop (length string)))
                   ((and (text-control-p into) index)
                    (drop-into-control into index string (and move (list host range))))
                   ((and text (not (text-control-p into)) (contains-p into text))
                    (drop-into-host into text offset string (and move host) range)))))))
        (t
         ;; (as Chrome, this dragleave has the source's effectAllowed)
         (fire-source-drag drag x y :buttons 0)
         (when (and target (connected-p target))
           (drag-state data "protected" (getf drag :allowed) "none" t)
           (drag-event target "dragleave" data x y :buttons 0))))
      (when (and source (connected-p source))
        (drag-state data "protected" (getf drag :allowed) (if dropped operation "none"))
        (drag-event source "dragend" data x y :buttons 0))
      (and dropped t))))

(defun user-drop (window node x y &key index text offset)
  "The dragged selection or element is let go at NODE: drop, when the
last dragover took it; unless the page cancels it, the text goes into
the text control there (INDEX: the character of its value at the
pointer) or into the editing host (TEXT, OFFSET: the character there).
Then dragend.  (No mouseup or click follows a drag.)"
  (with-window (window)
    (let ((drag (wdata :drag window)))
      (setf (wdata :press window) nil
            (wdata :buttons window) 0)
      (clear-active-chain window)
      (when drag
        (finish-drag window node x y :index index :text text :offset offset)
        t))))

(defun user-drag-cancel (window x y)
  "The user canceled the drag (Escape): as Chrome, drag at the source,
dragleave at the element under it and dragend, both with dropEffect
none, and nothing is dropped.  (No mouseup or click follows.)"
  (with-window (window)
    (let ((drag (wdata :drag window)))
      (setf (wdata :drag window) nil
            (wdata :press window) nil
            (wdata :buttons window) 0)
      (clear-active-chain window)
      (when drag
        (let ((data (getf drag :data))
              (target (getf drag :target))
              (source (getf drag :source)))
          (fire-source-drag drag x y :buttons 0)
          (drag-state data "protected" (getf drag :allowed) "none" t)
          (when (and target (connected-p target))
            (drag-event target "dragleave" data x y :buttons 0))
          (when (and source (connected-p source))
            (drag-state data "protected" (getf drag :allowed) "none")
            (drag-event source "dragend" data x y :buttons 0))
          t)))))

;;; ---- dragging from outside the page (files, text)
;;;
;;; What another application drags over the window: the page gets
;;; dragenter, dragover and dragleave (with the types only: "Files" while
;;; it is not known what comes), then drop with the files or the text.
;;; A file input takes the files, a text control or an editing host the
;;; text, unless the page cancels the drop.

(defun outside-data (files text)
  (call-helper "makeOutsideDragData"
               (if (or files (null text)) (js-list files) :null)
               (if text (js-string text) :null)))

(defun outside-drag (window files text)
  "The drag from outside of WINDOW, begun with FILES (Files) or TEXT when
there is none yet."
  (or (let ((drag (wdata :drag window)))
        (and drag (eq (getf drag :kind) :outside) drag))
      (setf (wdata :drag window)
            (list :kind :outside :source nil :target nil :operation nil :allowed "all"
                  :files files :data (outside-data files text)))))

(defun outside-step (window node x y)
  "A step of the drag from outside: the first one is two (dragenter, then
dragover, as Chrome gets them)."
  (let ((first (null (getf (wdata :drag window) :target))))
    (multiple-value-bind (accept into) (drag-step window node x y)
      (if (and first (getf (wdata :drag window) :over-only))
          (drag-step window node x y)
          (values accept into)))))

(defun user-drag-outside-over (window node x y)
  "Something from another application is dragged over NODE of WINDOW
(viewport coordinates X, Y): dragenter, dragover and dragleave as the
pointer moves.  True when a drop there would be taken."
  (with-window (window)
    (let ((drag (wdata :drag window)))
      (when (or (null drag) (eq (getf drag :kind) :outside))
        (outside-drag window '() nil)
        (values (outside-step window node x y))))))

(defun user-drag-outside-leave (window x y)
  "What another application dragged left the window (or was dropped
elsewhere): dragleave at the element it was over.  True when it was
dragged over the page."
  (with-window (window)
    (let ((drag (wdata :drag window)))
      (when (and drag (eq (getf drag :kind) :outside))
        (setf (wdata :drag window) nil)
        (let ((target (getf drag :target)))
          (when (and target (connected-p target))
            (drag-state (getf drag :data) "protected" "all" "none" t)
            (drag-event target "dragleave" (getf drag :data) x y :buttons 0)))
        t))))

(defun drop-outside (window node x y files text &key index text-node offset)
  "FILES or TEXT from outside are dropped at NODE: FINISH-DRAG.  True when
the page took them."
  (let ((drag (wdata :drag window)))
    (cond
      ((and drag (not (eq (getf drag :kind) :outside)))
       (return-from drop-outside nil))
      (drag
       ;; (what comes is known now: what takes it when the page does not)
       (setf (getf drag :files) files
             (getf drag :data) (outside-data files text))
       (unless (getf drag :canceled)
         (setf (getf drag :operation) (drag-operation drag (getf drag :target) nil)))
       (setf (wdata :drag window) drag))
      (t
       (outside-drag window files text)
       (outside-step window node x y)))
    (finish-drag window node x y :index index :text text-node :offset offset)))

(defun delete-dragged (host range)
  "Moving the dragged text: it is taken from the editing host HOST (or the
text control: RANGE is then the start and end of its value)."
  (when (text-control-p host)
    (set-caret host (first range) (second range))
    (replace-selection host "" "deleteByDrag" nil)
    (return-from delete-dragged t))
  (let ((s (unwrap (selection-object))))
    (selection-set s (dom-range-start-node range) (dom-range-start-offset range)
                   (dom-range-end-node range) (dom-range-end-offset range))
    (edit-host-input host "deleteByDrag" nil (lambda () (delete-edit-selection host)))))

(defun drop-into-control (control index string source)
  "The dropped STRING goes into the text CONTROL at the character INDEX of
its value, and is selected there.  SOURCE: (host range), where it is moved
from."
  (let ((string (if (html-named-p control "input")
                    (remove-if (lambda (c) (member (char-code c) '(10 13))) string)
                    string)))
    (let ((at (control-units-offset control index))
          (from (and source (eq (first source) control) (second source))))
      ;; (moved in the same control: not into itself, and the place
      ;; goes back by what is taken before it)
      (when (and from (< (first from) at (second from)))
        (return-from drop-into-control nil))
      (when source (delete-dragged (first source) (second source)))
      (when (and from (>= at (second from)))
        (decf at (- (second from) (first from))))
      (focus-element-1 control)
      (setf at (min at (length (js-string (control-value control)))))
      (set-caret control at)
      (replace-selection control string "insertFromDrop" string)
      (set-caret control at (min (+ at (length (js-string string)))
                                 (length (js-string (control-value control))))))))

(defun smart-replace-exempt-p (char previous)
  "True when no space is put between CHAR and text dropped next to it
(PREVIOUS: CHAR is before it), as Chrome's smart replace
(IsCharacterSmartReplaceExempt)."
  (let ((code (char-code char)))
    (or (member code '(9 10 12 13 32 160))
        (<= #x1100 code #x1200) (<= #x2E80 code #x2FE0) (<= #x2FF0 code #x31C0)
        (<= #x3200 code #xA4D0) (<= #xAC00 code #xD7AF) (<= #xF900 code #xFA60)
        (<= #xFE30 code #xFE50) (<= #xFF00 code #xFFF0)
        (<= #x20000 code #x2A6D7) (<= #x2F800 code #x2FA1E)
        (find char (if previous "([\"'#$/-`{" ")].,;:?'!\"%*-/}"))
        ;; (after it: any punctuation)
        (and (not previous) (find char "!\"#%&'()*,-./:;?@[\\]_{}")))))

(defun char-beside-text (host text offset previous)
  "The character before (PREVIOUS) or after the character OFFSET of the
text node TEXT, also in the text beside it in the same line of HOST;
NIL at the edge of the line."
  (let ((data (text-data text)))
    (if (if previous (plusp offset) (< offset (length data)))
        (char data (if previous (1- (min offset (length data))) offset))
        (multiple-value-bind (leaf crossed)
            (if previous
                (leaf-before host text 0)
                (leaf-after host text (length (cd-units text))))
          (and leaf (not crossed) (text-p leaf) (plusp (length (text-data leaf)))
               (let ((d (text-data leaf)))
                 (char d (if previous (1- (length d)) 0))))))))

(defun smart-drop-string (host text offset string)
  "STRING dropped at the character OFFSET of the text node TEXT, with a
space before and after it where Chrome puts one (smart replace: a
dragged text is not run into the words beside it); second and third
values: true when it has the one before, the one after."
  (let ((before (char-beside-text host text offset t))
        (after (char-beside-text host text offset nil)))
    (let ((lead (and before (not (smart-replace-exempt-p before t))))
          (trail (and after (not (smart-replace-exempt-p after nil)))))
      (values (concat (if lead " " "") string (if trail " " ""))
              lead trail))))

(defun drop-into-host (host text offset string source range)
  "The dropped STRING goes into the editing HOST at the character OFFSET of
the text node TEXT, and is selected there.  SOURCE: the host it is moved
from (the dragged RANGE)."
  (multiple-value-bind (text units) (drop-point host text (char-offset-units text offset))
    (let ((point (make-live-range text units)))
      ;; (not into what is dragged itself)
      (unless (and (not (listp range))
                   (<= (point-compare (dom-range-start-node range) (dom-range-start-offset range)
                                      text units)
                       0)
                   (<= (point-compare text units (dom-range-end-node range)
                                      (dom-range-end-offset range))
                       0))
        (let ((style (dragged-text-style host range))
              (fragment (dragged-fragment host range)))
        (when source (delete-dragged source range))
        (let ((s (unwrap (selection-object)))
              (node (dom-range-start-node point))
              (at (dom-range-start-offset point)))
          (focus-element-1 host)
          (selection-set s node at node at)
          (multiple-value-bind (smart lead trail)
              (if (text-p node)
                  (smart-drop-string host node (units-offset-chars node at) string)
                  (values string t t))
            (let ((transfer (call-helper "makeClipboardData" (js-string string)))
                  (start nil))
              ;; (as Chrome: the input events have the text in dataTransfer)
              (drag-state transfer "ro" "uninitialized" "none")
              (edit-host-input host "insertFromDrop" nil
                               (lambda ()
                                 (setf start (drop-text-at-caret
                                              host smart lead trail style
                                              ;; (the spaces smart replace put)
                                              (and fragment
                                                   (list fragment (and (text-p node) lead)
                                                         (and (text-p node) trail))))))
                               transfer)
              (multiple-value-bind (end-node end-offset) (edit-selection host)
                (when (and start (connected-p (first start)) end-node)
                  (selection-set s (first start) (second start) end-node end-offset
                                 "forward")))))))))))

;;; ---- the style of dropped text (as Chrome: it keeps the look it had)

(defparameter *editing-style-properties*
  '("color" "font-family" "font-size" "font-style" "font-variant-caps" "font-weight"
    "letter-spacing" "text-align" "text-indent" "text-transform" "white-space"
    "word-spacing")
  "The inherited properties Chrome carries with dropped text, in the order it writes them.")

(defun computed-property (element name)
  "The value of the property NAME that getComputedStyle gives for ELEMENT (a string)."
  (let ((style (computed-style-vector element)))
    (or (and style
             (computed-longhand (make-style-decl :kind :computed :owner element) style name))
        "")))

(defun editing-style (element)
  "The style of the text in ELEMENT that a drop carries, an alist of
property names and values: the inherited properties, the background
color in effect (that of the nearest ancestor that has one) and the
text decorations in effect."
  (let ((style (mapcar (lambda (name) (cons name (computed-property element name)))
                       *editing-style-properties*))
        (background nil)
        (lines '()))
    (do ((e element (node-parent e)))
        ((not (element-p e)))
      (unless background
        (let ((b (computed-property e "background-color")))
          (unless (or (string= b "") (string= b "rgba(0, 0, 0, 0)") (string= b "transparent"))
            (setf background b))))
      (let ((line (computed-property e "text-decoration-line")))
        (dolist (word '("underline" "overline" "line-through"))
          (when (and (search word line) (not (member word lines :test #'string=)))
            (push word lines)))))
    (append style
            (list (cons "background-color" background)
                  (cons "text-decoration"
                        (and lines
                             (let ((ordered (remove-if-not (lambda (w) (member w lines :test #'string=))
                                                           '("underline" "overline" "line-through"))))
                               (format nil "~{~A~^ ~}" ordered))))))))

(defun dragged-text-style (host range)
  "The style of the dragged RANGE (that of the element its text starts
in), when it is a range of the document of the editing HOST; or NIL."
  (when (and range (not (listp range)))
    (let* ((node (dom-range-start-node range))
           (element (if (element-p node) node (node-parent node))))
      (and (element-p element) (connected-p element)
           (eq (node-document element) (node-document host))
           (editing-style element)))))

;;; (a list, not a structure: the copy is in it)
(defun make-dragged-fragment (style items) (list style items))
(defun dragged-fragment-style (fragment) (first fragment))
(defun dragged-fragment-items (fragment) (second fragment))

(defun drop-inline-node-p (node)
  "True for a node a drop carries in the line: a text, a line break, or an
inline element with no block inside."
  (or (text-p node)
      (and (element-p node)
           (or (html-named-p node "br")
               (and (let ((style (element-style node)))
                      (and style (eq (svref style clairn/css:+display+) :inline)))
                    (do-descendants (d node t)
                      (when (block-element-p d) (return nil))))))))

(defun drop-block-node-p (node)
  "True for an element a drop carries as a block (a p, a div, a list...)."
  (and (element-p node)
       (not (member (element-local-name node) '("li" "dt" "dd" "tr" "td" "th" "tbody" "thead"
                                                "tfoot" "caption" "summary" "figcaption")
                    :test #'string=))
       (let ((style (element-style node)))
         (and style (member (svref style clairn/css:+display+) '(:block :table :flex :grid))))))

(defun drop-mergeable-block-p (node)
  "True for a block whose line joins the line of the drop at the edge of
the dropped range (as Chrome's ReplaceSelectionCommand merges the first
and the last paragraph): one with only text and inline content, not a
heading."
  (and (eq (svref (element-style node) clairn/css:+display+) :block)
       (not (member (element-local-name node) '("hr" "pre" "h1" "h2" "h3" "h4" "h5" "h6")
                    :test #'string=))
       (do-descendants (d node t)
         (when (and (element-p d) (or (block-element-p d) (not (drop-inline-node-p d))))
           (return nil)))))

(defun range-children (node sn so en eo)
  "The children of NODE that the range (SN SO EN EO) has in part or whole."
  (remove-if-not (lambda (c) (or (partially-contained-p c sn en) (contained-p c sn so en eo)))
                 (children node)))

(defun dragged-items (originals copies sn so en eo)
  "The items of a dragged fragment (dragged-fragment) for the nodes
ORIGINALS of the range (SN SO EN EO) and their COPIES; :fail when one is
not carried."
  (if (/= (length originals) (length copies))
      :fail
      (let ((items '()))
        (loop for original in originals
              for copy in copies
              do (cond
                   ((text-p original) (push (text-data copy) items))
                   ((not (element-p original)) (return-from dragged-items :fail))
                   (t
                    (let ((values (mapcar (lambda (name) (computed-property original name))
                                          *editing-style-properties*))
                          (own (get-attribute original "style")))
                      (cond
                        ((drop-inline-node-p original)
                         (push (list :inline copy values own) items))
                        ((drop-block-node-p original)
                         (let ((lines (and (drop-mergeable-block-p original)
                                           (dragged-items (range-children original sn so en eo)
                                                          (children copy) sn so en eo))))
                           (push (list :block copy values own
                                       (and lines (not (eq lines :fail))
                                            (list (editing-style original) lines)))
                                 items)))
                        (t (return-from dragged-items :fail)))))))
        (nreverse items))))

(defun dragged-fragment (host range)
  "As Chrome (its StyledMarkupSerializer), what a drop of the dragged
RANGE carries when it crosses elements of the document of the editing
HOST (an <i>, an <a href>, a <p>...): the style of its text (editing-style
of the element the range is in) and, for each node of the range in that
element, a string for a text, (:inline COPY VALUES OWN) for an inline
element or a line break (its copy, with the part of its contents in the
range, the values of *editing-style-properties* it had and its style
attribute) and (:block COPY VALUES OWN LINES) for a block, where LINES,
for a block of text and inline elements whose line can join the line of
the drop, is the style of its text and its items.  NIL for a range in one
text, which goes as text."
  (when (and range (not (listp range)))
    (let* ((sn (dom-range-start-node range)) (so (dom-range-start-offset range))
           (en (dom-range-end-node range)) (eo (dom-range-end-offset range))
           (common (range-common-ancestor sn en)))
      (when (and (element-p common) (connected-p common) (element-style common)
                 (eq (node-document common) (node-document host)))
        (let ((originals (range-children common sn so en eo)))
          (when (some #'element-p originals)
            (let ((items (dragged-items originals (children (range-contents sn so en eo :clone))
                                        sn so en eo)))
              (unless (eq items :fail)
                (make-dragged-fragment (editing-style common) items)))))))))

(defun bold-weight-p (value)
  "True when the font-weight VALUE (a string) is bold (600 or more)."
  (let ((n (and value (parse-integer value :junk-allowed t))))
    (and n (>= n 600) t)))

(defun style-differences (style element)
  "The declarations of STYLE (from editing-style) that the text in
ELEMENT does not have already, as a style attribute (\"color: red;\"), or NIL."
  (let ((here (editing-style element))
        (parts '()))
    (dolist (cell style)
      (let ((value (cdr cell)))
        (when (and value
                   (let ((there (cdr (assoc (car cell) here :test #'string=))))
                     (if (string= (car cell) "font-weight")
                         ;; (as Chrome: a weight is bold or not)
                         (not (eq (bold-weight-p value) (bold-weight-p there)))
                         (not (equal value there)))))
          (push (format nil "~A: ~A;" (car cell) value) parts))))
    (and parts (format nil "~{~A~^ ~}" (nreverse parts)))))

(defun drop-styled-text (host string style)
  "Insert STRING at the caret of HOST in a span with the declarations of
STYLE that differ there.  As Chrome, a drop at the end of an inline
element goes after it.  Returns the start of the text (a node and an
offset), or NIL when it is to go at the caret as it is (nothing is
inserted)."
  (multiple-value-bind (parent before split moved node offset) (drop-place host)
      (let ((declarations (and (element-p parent) (style-differences style parent))))
        (when (or declarations moved)
          (setf before (open-drop-place node offset before split))
          (let* ((document (node-document host))
                 (text (make-text document string)))
            (if declarations
                (let ((span (create-element document "span")))
                  (element-set-attribute span "style" declarations)
                  (insert-before span text nil)
                  (insert-before parent span before))
                (insert-before parent text before))
            (set-edit-selection text (length (cd-units text)))
            (list text 0))))))

(defun drop-place (host)
  "Where a drop at the caret of HOST inserts nodes: the parent, the node
to insert before, whether the text at the caret is to be split (the
caret is inside it) and whether the place moved out of the end of an
inline element (as Chrome, a drop there goes after it); fifth and sixth
values: the caret."
  (multiple-value-bind (node offset) (edit-selection host)
    (let (parent before split moved)
      (cond ((not (text-p node))
             (setf parent node before (nth offset (children node))))
            ((zerop offset) (setf parent (node-parent node) before node))
            ((= offset (length (cd-units node)))
             (setf parent (node-parent node) before (node-next-sibling node)))
            (t (setf parent (node-parent node) split t)))
      (loop while (and (null before) (not split) (element-p parent) (not (eq parent host))
                       (contains-p host parent) (not (block-element-p parent)))
            do (setf before (node-next-sibling parent) parent (node-parent parent) moved t))
      (values parent before split moved node offset))))

(defun open-drop-place (node offset before split)
  "Make the place of drop-place ready for the insertion: split the text
NODE at OFFSET (SPLIT) and take away a placeholder <br> there.  Returns
the node to insert before."
  (when split (setf before (split-text node offset)))
  (when (and before (html-named-p before "br") (placeholder-br-p before))
    (let ((next (node-next-sibling before)))
      (remove-node before)
      (setf before next)))
  before)

(defun dropped-element-style (copy values own)
  "The style attribute of the dropped element COPY (in its place): the
properties of VALUES (what it had, of *editing-style-properties*) it does
not have there, then its own style attribute OWN (written as Chrome
writes it); NIL when there is nothing."
  (let ((parts '()))
    (loop for name in *editing-style-properties*
          for value in values
          do (let ((there (computed-property copy name)))
               (when (if (string= name "font-weight")
                         (not (eq (bold-weight-p value) (bold-weight-p there)))
                         (not (equal value there)))
                 (push (format nil "~A: ~A;" name value) parts))))
    (let ((own (and own (entries-to-text (parse-entries own)))))
      (when (or parts (plusp (length own)))
        (format nil "~{~A~^ ~}~:[~; ~]~@[~A~]" (nreverse parts)
                (and parts (plusp (length own)))
                (and (plusp (length own)) own))))))

(defun first-text-in (node from-end)
  "NODE when it is a text, or its first (FROM-END: last) descendant text."
  (if (text-p node)
      node
      (let ((found nil))
        (do-descendants (d node)
          (when (text-p d)
            (setf found d)
            (unless from-end (return))))
        found)))

(defun insert-dropped-element (parent before copy values own)
  "Insert the dropped element COPY (with VALUES and OWN: dragged-fragment)
into PARENT before BEFORE, with the properties it had that it does not
have there put before its own style attribute."
  (insert-before parent copy before)
  ;; (the markup Chrome makes writes the style attributes again)
  (do-descendants (d copy)
    (when (and (element-p d) (get-attribute d "style"))
      (element-set-attribute d "style" (entries-to-text (parse-entries (get-attribute d "style"))))))
  (let ((style (dropped-element-style copy values own)))
    (when style (element-set-attribute copy "style" style)))
  copy)

(defun insert-dropped-line (parent before items style)
  "Insert the ITEMS of a dragged fragment that go in a line into PARENT
before BEFORE: each text in a span with the declarations of STYLE (the
style of the text where it was) that differ there, each element as
insert-dropped-element.  Returns the inserted nodes."
  (let ((document (node-document parent))
        (declarations (and (element-p parent) (style-differences style parent)))
        (inserted '()))
    (dolist (item items)
      (if (stringp item)
          (let ((text (make-text document item)))
            (if declarations
                (let ((span (create-element document "span")))
                  (element-set-attribute span "style" declarations)
                  (insert-before span text nil)
                  (insert-before parent span before)
                  (push span inserted))
                (progn (insert-before parent text before)
                       (push text inserted))))
          (destructuring-bind (copy values own &rest lines) (rest item)
            (declare (ignore lines))
            (push (insert-dropped-element parent before copy values own) inserted))))
    (nreverse inserted)))

(defun dropped-groups (fragment)
  "The items of the dragged FRAGMENT in groups: (:line STYLE ITEMS) for
those that go in a line, (:merge STYLE ITEMS BLOCK) for a block whose
line can join the line beside it, (:block ITEM) for another block."
  (let ((groups '()) (line '()))
    (flet ((end-line ()
             (when line
               (push (list :line (dragged-fragment-style fragment) (reverse line)) groups)
               (setf line '()))))
      (dolist (item (dragged-fragment-items fragment))
        (if (and (consp item) (eq (first item) :block))
            (progn (end-line)
                   (push (let ((lines (fifth item)))
                           (if lines
                               (list :merge (first lines) (second lines) item)
                               (list :block item)))
                         groups))
            (push item line)))
      (end-line))
    (nreverse groups)))

(defun move-children-from (node into)
  "Move NODE and the siblings after it to the end of INTO."
  (loop for n = node then next
        for next = (and n (node-next-sibling n))
        while n do (insert-before into n nil)))

(defun split-to-container (host parent before)
  "Split the inline elements from the place (PARENT, BEFORE) up to the
block that holds it in HOST (or HOST).  Returns that block and the node
of it to insert before."
  (loop until (or (eq parent host) (block-element-p parent) (not (element-p (node-parent parent))))
        do (let ((up (node-parent parent)))
             (cond ((null before) (setf before (node-next-sibling parent)))
                   ((eq before (node-first-child parent)) (setf before parent))
                   (t (let ((clone (clone-node parent nil)))
                        (move-children-from before clone)
                        (insert-before up clone (node-next-sibling parent))
                        (setf before clone))))
             (setf parent up)))
  (values parent before))

(defun line-content-after-p (node)
  "True when NODE or a node after it shows something before the next block
or line break."
  (loop for n = node then (node-next-sibling n)
        while (and n (not (block-element-p n)) (not (html-named-p n "br")))
        thereis (not (and (text-p n) (every #'ascii-whitespace-p (cd-units n))))))

(defun insert-dropped-paragraphs (host parent before groups)
  "Insert the GROUPS (dropped-groups) of a dragged fragment with blocks at
(PARENT, BEFORE) in HOST, as Chrome's ReplaceSelectionCommand: the line of
the first goes on the line of the drop; the line of the last, when the
line of the drop goes on after the place, goes before the rest of it; the
others are blocks between.  The block that holds the place is split in
two there.  Returns the inserted nodes of each group, and whether the
first and the last went in a line."
  (multiple-value-bind (container before) (split-to-container host parent before)
    (let* ((tail (and (not (eq container host))
                      (let ((clone (clone-node container nil)))
                        (move-children-from before clone)
                        (insert-before (node-parent container) clone (node-next-sibling container))
                        clone)))
           (content-after (line-content-after-p (if tail (node-first-child tail) before)))
           (count (length groups))
           (previous-in-line nil)
           (results '())
           (first-in-line nil)
           (last-in-line nil))
      (loop for group in groups
            for i from 0
            do (let* ((first (zerop i))
                      (last (and (= i (1- count)) (not first)))
                      (in-line (case (first group)
                                 (:line t)
                                 (:merge (or first (and last content-after)))
                                 (t nil)))
                      (place-parent (cond ((not tail) container)
                                          ((and in-line first) container)
                                          ((and in-line last) tail)
                                          (t (node-parent container))))
                      (place-before (cond ((not tail) before)
                                          ((and in-line first) nil)
                                          ((and in-line last) (node-first-child tail))
                                          (t tail))))
                 ;; (two lines one after the other in the same block: a
                 ;; line break at the end of the first, as Chrome puts it)
                 (when (and in-line previous-in-line (not tail))
                   (let* ((end (car (last previous-in-line)))
                          (text (first-text-in end t))
                          (br (create-element (node-document host) "br")))
                     (if (and text (not (eq text end)))
                         (insert-before (node-parent text) br (node-next-sibling text))
                         (insert-before place-parent br place-before))))
                 (let ((nodes (if in-line
                                  (insert-dropped-line place-parent place-before
                                                       (third group) (second group))
                                  (destructuring-bind (copy values own &rest lines)
                                      (rest (if (eq (first group) :merge)
                                                (fourth group)
                                                (second group)))
                                    (declare (ignore lines))
                                    (list (insert-dropped-element place-parent place-before
                                                                  copy values own))))))
                   (push nodes results)
                   (setf previous-in-line (and in-line nodes))
                   (when first (setf first-in-line in-line))
                   (when (= i (1- count)) (setf last-in-line in-line)))))
      (when (and tail (null (node-first-child tail))) (remove-node tail))
      (when (and tail (null (node-first-child container))) (remove-node container))
      (values (nreverse results) first-in-line last-in-line))))

(defun drop-fragment (host fragment lead trail)
  "Insert the dragged FRAGMENT (dragged-fragment) at the caret of HOST, as
Chrome (ReplaceSelectionCommand): each text in a span with the style of
the dragged text where it differs there, each element with the
properties it had that it does not have there put before its own style
attribute; blocks as insert-dropped-paragraphs.  LEAD, TRAIL: a space
goes before or after it (smart replace), into its first or last text,
where that goes in the line of the drop.  Returns the start of what is
inserted (a node and an offset); the caret goes to its end."
  (multiple-value-bind (parent before split moved node offset) (drop-place host)
    (declare (ignore moved))
    (setf before (open-drop-place node offset before split))
    (let ((groups (dropped-groups fragment))
          (inserted '()))
      ;; (one block alone joins the line as its text)
      (when (and (= (length groups) 1) (eq (first (first groups)) :merge))
        (setf groups (list (list :line (second (first groups)) (third (first groups))))))
      (if (every (lambda (g) (eq (first g) :line)) groups)
          (setf inserted (insert-dropped-line parent before (third (first groups))
                                              (second (first groups))))
          (multiple-value-bind (results first-in-line last-in-line)
              (insert-dropped-paragraphs host parent before groups)
            (setf inserted (reduce #'append results))
            (unless first-in-line (setf lead nil))
            (unless last-in-line (setf trail nil))))
      (let ((start-text (and lead (some (lambda (n) (first-text-in n nil)) inserted)))
            (end-text (some (lambda (n) (first-text-in n t)) (reverse inserted))))
        ;; (not beside a space it has: the place is after or before it)
        (when (and lead start-text
                   (not (and (plusp (length (text-data start-text)))
                             (collapsible-space-p (char (text-data start-text) 0)))))
          (cd-replace start-text 0 0 " "))
        (when (and trail end-text
                   (not (and (plusp (length (text-data end-text)))
                             (collapsible-space-p (char (text-data end-text)
                                                        (1- (length (text-data end-text))))))))
          (cd-replace end-text (length (cd-units end-text)) 0 " "))
        (let ((end (car (last inserted))))
          (if end-text
              (set-edit-selection end-text (length (cd-units end-text)))
              (set-edit-selection (node-parent end) (1+ (node-index end)))))
        (let ((start-text (some (lambda (n) (first-text-in n nil)) inserted)))
          (if start-text
              (list start-text 0)
              (list (node-parent (first inserted)) (node-index (first inserted)))))))))

(defun collapsible-space-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return)))

(defun drop-white-p (char)
  (or (collapsible-space-p char) (char= char (code-char #xA0))))

(defun collapses-spaces-p (text)
  "True when the spaces of the text node TEXT collapse (its white-space)."
  (let* ((parent (node-parent text))
         (style (and (element-p parent) (element-style parent))))
    (not (and style (member (svref style clairn/css:+white-space+)
                            '(:pre :pre-wrap :pre-line :break-spaces))))))

(defun line-edge-p (host text before)
  "True when nothing is shown before (BEFORE) or after the text node TEXT
in its line of HOST."
  (multiple-value-bind (leaf crossed)
      (if before
          (leaf-before host text 0)
          (leaf-after host text (length (cd-units text))))
    (or (null leaf) crossed (html-named-p leaf "br"))))

(defun drop-point (host text units)
  "Where a drop at the UTF-16 offset UNITS of the text node TEXT of HOST
goes (a text node and an offset in it): as Chrome, at the end of the
text before it in the line rather than at the start of this one, out of
the end of an inline element into the text after it, and after the
spaces there that collapse away."
  (when (zerop units)
    (multiple-value-bind (leaf crossed) (leaf-before host text 0)
      (when (and leaf (not crossed) (text-p leaf) (plusp (length (cd-units leaf))))
        (setf text leaf units (length (cd-units leaf))))))
  (when (= units (length (cd-units text)))
    (let ((node text))
      (loop while (and (null (node-next-sibling node))
                       (element-p (node-parent node)) (not (eq (node-parent node) host))
                       (not (block-element-p (node-parent node))))
            do (setf node (node-parent node)))
      (let ((next (node-next-sibling node)))
        (when (and (not (eq node text)) (text-p next))
          (setf text next units 0)))))
  (let ((data (cd-units text)))
    (when (collapses-spaces-p text)
      (loop while (and (< units (length data)) (collapsible-space-p (char data units))
                       (if (plusp units)
                           (drop-white-p (char data (1- units)))
                           (line-edge-p host text t)))
            do (incf units)))
    (values text units)))

(defun drop-text-at-caret (host string lead trail &optional style fragment)
  "Insert the dropped STRING at the caret of HOST; LEAD, TRAIL: it starts
or ends with a space put for smart replace.  As Chrome, where it has not
one, the spaces beside it in the text node are rebalanced: those before
it are one space (none at the start of the line), the first of those
after it is a no-break space (none at the end of the line).  Returns
the start of the inserted text (a node and an offset).  STYLE: the style
of the dragged text (editing-style), which it keeps where it differs.
FRAGMENT: the elements it crosses (dragged-fragment), which it carries,
and whether smart replace put a space before and after it."
  (multiple-value-bind (node offset) (edit-selection host)
    (when (and (text-p node) (collapses-spaces-p node))
      (let* ((data (cd-units node))
             (length (length data))
             (end (or (position-if-not #'drop-white-p data :start offset) length)))
        (when (and (not trail) (< offset end))
          (cond ((and (= end length) (line-edge-p host node nil))
                 (cd-replace node offset (- end offset) ""))
                ((collapsible-space-p (char data offset))
                 (cd-replace node offset 1 (string (code-char #xA0)))))))
      (let* ((data (cd-units node))
             (start (let ((p (position-if-not #'drop-white-p data :end offset :from-end t)))
                      (if p (1+ p) 0))))
        (when (and (not lead) (< start offset))
          (if (and (zerop start) (line-edge-p host node t))
              (progn (cd-replace node 0 offset "") (setf offset 0))
              (progn (cd-replace node start (- offset start) " ") (setf offset (1+ start))))))
      (set-edit-selection node offset))
    (or (and fragment (apply #'drop-fragment host fragment))
        (and style (drop-styled-text host string style))
        (multiple-value-bind (node offset) (edit-selection host)
          (insert-text-at-caret host string :raw t)
          (list node offset)))))

;;; ---- the caret and the selection of a text control, with the mouse

(defun control-units-offset (element chars)
  "The UTF-16 offset of the character CHARS of the value of ELEMENT."
  (let ((value (control-value element)))
    (length (js-string (subseq value 0 (min chars (length value)))))))

(defun user-control-select-at (window element chars &key extend word paragraph)
  "The user pressed the main button at the character CHARS of the value of
the text control ELEMENT: the caret goes there (EXTEND, Shift: the
selection goes from its anchor to there; WORD, a double click: the word
there is selected; PARAGRAPH, a triple click: the line there, with its
line break)."
  (with-window (window)
    (let ((at (control-units-offset element chars)))
      (multiple-value-bind (start end) (selection-range element)
        (cond
          (extend
           (let ((anchor (if (eq (getf (node-plist element) :selection-direction) :backward)
                             end start)))
             (setf (wdata :control-anchor window) (cons element anchor))
             (extend-selection element anchor at)))
          (paragraph
           (let* ((value (control-value element))
                  (chars (min chars (length value)))
                  (ls (let ((p (position #\Newline value :end chars :from-end t)))
                        (if p (1+ p) 0)))
                  (le (let ((p (position #\Newline value :start chars)))
                        (if p (1+ p) (length value)))))
             (set-caret element (control-units-offset element ls)
                        (control-units-offset element le))
             (setf (wdata :control-anchor window)
                   (cons element (control-units-offset element ls)))))
          (word
           (let ((value (control-value element)))
             (multiple-value-bind (ws we) (word-bounds value chars)
               (set-caret element (control-units-offset element ws)
                          (control-units-offset element we))
               (setf (wdata :control-anchor window)
                     (cons element (control-units-offset element ws))))))
          (t
           (setf (wdata :control-anchor window) (cons element at))
           (set-caret element at)))
        (fire-event element "selectionchange" :bubbles t)))))

(defun user-control-select-to (window element chars)
  "The pointer moved with the button held after a press in the text
control ELEMENT: the selection goes from where it was pressed to the
character CHARS."
  (with-window (window)
    (let ((anchor (wdata :control-anchor window)))
      (when (and anchor (eq (car anchor) element))
        (let ((at (control-units-offset element chars)))
          (multiple-value-bind (start end) (selection-range element)
            (extend-selection element (cdr anchor) at)
            (multiple-value-bind (new-start new-end) (selection-range element)
              (unless (and (= start new-start) (= end new-end))
                (fire-event element "selectionchange" :bubbles t)))))))))
