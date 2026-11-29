;;;; Default actions (links, forms, check boxes, focus) and the events of
;;;; the user's input, which the window controller of the browser feeds in.

(in-package :clairn.script)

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

(defun activation-target-p (element)
  (cond ((html-named-p element "a" "area") (has-attribute element "href"))
        ((html-named-p element "button") (not (control-disabled-p element)))
        ((html-named-p element "input")
         (and (not (control-disabled-p element))
              (member (input-type element) '("checkbox" "radio" "submit" "reset" "button" "image")
                      :test #'string=)))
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

(defun follow-link (element)
  (let ((href (get-attribute element "href")))
    (when href (navigate-to href))))

(defun button-type (element)
  (if (html-named-p element "input")
      (input-type element)
      (let ((type (ascii-downcase (or (get-attribute element "type") "submit"))))
        (if (member type '("submit" "reset" "button") :test #'string=) type "submit"))))

(defun activate (element event)
  (cond
    ((html-named-p element "a" "area") (follow-link element))
    ((html-named-p element "input" "button")
     (let ((type (button-type element)))
       (cond ((member type '("checkbox" "radio") :test #'string=)
              (when (connected-p element)
                (fire-event element "input" :bubbles t :composed t)
                (fire-event element "change" :bubbles t)))
             ((member type '("submit" "image") :test #'string=)
              (let ((form (control-form element)))
                (when form (request-submit form element))))
             ((string= type "reset")
              (let ((form (control-form element)))
                (when (and form (fire-event form "reset" :bubbles t :cancelable t))
                  (reset-form form)))))))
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
         (when (html-named-p control "input" "textarea" "select" "button")
           (focus-element-1 control))
         (synthetic-click control))))
    ((html-named-p element "summary")
     (let ((details (summary-details element)))
       (when details
         (if (has-attribute details "open")
             (remove-attribute details "open")
             (set-attribute details "open" ""))
         (queue-task (lambda () (fire-event details "toggle"))))))))

(setf *activation-hooks*
      (list #'activation-target-p #'pre-activate #'activate #'cancel-activation))

(defun mouse-fields (x y &key (button 0) (buttons 0) (detail 0) related ctrl shift alt meta)
  (list "clientX" (jnum x) "clientY" (jnum y) "screenX" (jnum x) "screenY" (jnum y)
        "button" button "buttons" buttons "detail" detail
        "view" (window-js *window*) "relatedTarget" (if related (wrap related) :null)
        "ctrlKey" (jbool ctrl) "shiftKey" (jbool shift) "altKey" (jbool alt)
        "metaKey" (jbool meta)))

(defun synthetic-click (element)
  "element.click()"
  (dispatch-event element
                  (make-js-event "PointerEvent" "click" :bubbles t :cancelable t :composed t
                                                        :trusted nil
                                                        :fields (mouse-fields 0 0 :detail 1))))

;;; ---- forms

(defun form-entries (form submitter)
  "The entries of FORM as a list of (name . value)."
  (let ((array (call-helper "formEntries" (wrap form) (wrap submitter))))
    (mapcar (lambda (pair)
              (let ((v (js-array-to-vector pair)))
                (cons (str (svref v 0)) (str (svref v 1)))))
            (js-array-to-list array))))

(defun submit-form (form submitter &optional from-submit-button)
  (declare (ignorable from-submit-button))
  (let* ((window *window*)
         (action (or (and submitter (get-attribute submitter "formaction"))
                     (get-attribute form "action")
                     ""))
         (method (ascii-downcase (or (and submitter (get-attribute submitter "formmethod"))
                                     (get-attribute form "method")
                                     "get")))
         (url-string (resolve-url action (node-owner form)))
         (url (and url-string (clairn.url:parse-url url-string))))
    (cond
      ((string= method "dialog")
       (do ((p (node-parent form) (node-parent p)))
           ((null p))
         (when (html-named-p p "dialog") (remove-attribute p "open") (return))))
      ((null url))
      ((string= (clairn.url:url-scheme url) "javascript")
       (queue-task (lambda () (run-javascript-url url-string))))
      (t
       (let ((entries (form-entries form submitter)))
         (cond ((string= method "post")
                (funcall (host-navigate (window-host window)) url-string
                         :method "POST" :body (form-encode entries)
                         :content-type "application/x-www-form-urlencoded"))
               (t
                (let ((copy (clairn.url:copy-url url)))
                  (setf (clairn.url:url-query copy) (form-encode entries))
                  (funcall (host-navigate (window-host window))
                           (clairn.url:url-string copy))))))))))

(defun request-submit (form submitter)
  "Submit FORM as the user does: the submit event first."
  (when (and (connected-p form)
             (fire-event form "submit" :iface "SubmitEvent" :bubbles t :cancelable t
                                       :fields (list "submitter" (wrap submitter))))
    (submit-form form submitter t)))

(defun reset-form (form)
  (dolist (control (form-controls form))
    (remf (node-plist control) :value)
    (remf (node-plist control) :dirty-value)
    (when (getf (node-plist control) :checked)
      (remf (node-plist control) :checked)
      (setf (element-state control)
            (if (has-attribute control "checked")
                (logior (element-state control) clairn.css:+state-checked+)
                (logandc2 (element-state control) clairn.css:+state-checked+))))
    (when (html-named-p control "select")
      (dolist (o (select-options control)) (remf (node-plist o) :selected)))
    (invalidate :control control)))

;;; ---- focus

(defun focusable-p (element)
  (and (element-p element)
       (or (and (html-named-p element "input" "select" "textarea" "button")
                (not (control-disabled-p element))
                (not (and (html-named-p element "input") (string= (input-type element) "hidden"))))
           (and (html-named-p element "a" "area") (has-attribute element "href"))
           (has-attribute element "tabindex")
           (let ((v (get-attribute element "contenteditable")))
             (and v (not (ascii-equal v "false"))))
           (summary-details element)
           (html-named-p element "iframe"))))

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

(defun commit-change (element)
  "Fire change on the text control ELEMENT when its value changed since the last commit."
  (when (and (text-control-p element) (connected-p element))
    (let ((value (control-value element))
          (before (getf (node-plist element) :committed-value :none)))
      (unless (or (eq before :none) (string= before value))
        (setf (getf (node-plist element) :committed-value) value)
        (fire-event element "change" :bubbles t)))))

(defun focus-element-1 (element)
  "Move the focus to ELEMENT (NIL: nowhere), with the focus events."
  (let* ((window *window*)
         (old (window-focus window)))
    (unless (eq old element)
      (when old
        (setf (element-state old)
              (logandc2 (element-state old)
                        (logior clairn.css:+state-focus+ clairn.css:+state-focus-visible+)))
        (when (in-main-document-p old) (invalidate :state old))
        (setf (window-focus window) nil)
        (when (connected-p old)
          (commit-change old)
          (fire-event old "blur" :iface "FocusEvent" :composed t
                                 :fields (list "relatedTarget" (wrap element)))
          (fire-event old "focusout" :iface "FocusEvent" :bubbles t :composed t
                                     :fields (list "relatedTarget" (wrap element)))))
      (when (and element (null (window-focus window)) (connected-p element))
        (setf (window-focus window) element)
        (setf (element-state element)
              (logior (element-state element) clairn.css:+state-focus+
                      (if (text-control-p element) clairn.css:+state-focus-visible+ 0)))
        (when (text-control-p element)
          (setf (getf (node-plist element) :committed-value) (control-value element)))
        (invalidate :state element)
        (fire-event element "focus" :iface "FocusEvent" :composed t
                                    :fields (list "relatedTarget" (wrap old)))
        (fire-event element "focusin" :iface "FocusEvent" :bubbles t :composed t
                                      :fields (list "relatedTarget" (wrap old)))))))

(defun focus-element (window element)
  (with-window (window) (focus-element-1 element)))

(defun blur-focused (window)
  (with-window (window) (focus-element-1 nil)))

(defun focused-element (window)
  (let ((focus (window-focus window)))
    (and focus (connected-p focus) focus)))

;;; ---- the mouse

(defun event-target-element (node)
  (loop while (and node (not (element-p node)))
        do (setf node (node-parent node)))
  node)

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
                                     (mouse-fields x y :button button :buttons buttons
                                                       :detail detail :related related
                                                       :ctrl ctrl :shift shift :alt alt
                                                       :meta meta)
                                     (and pointer
                                          (list "pointerId" 1 "pointerType" (js-string "mouse")
                                                "isPrimary" t))))))))))

(defun user-click (window node x y &key (count 1) ctrl shift alt meta)
  "The user pressed and released the main button at NODE (viewport
coordinates X, Y).  Dispatches the events and runs the default actions."
  (with-window (window)
    (let ((target (event-target-element node)))
      (when target
        (flet ((mouse (type &rest args)
                 (apply #'dispatch-mouse-event window type target x y
                        :ctrl ctrl :shift shift :alt alt :meta meta args)))
          (mouse "pointerdown" :buttons 1)
          (when (mouse "mousedown" :buttons 1 :detail count)
            ;; focus the nearest focusable ancestor
            (let ((focusable (do ((n target (node-parent n)))
                                 ((not (element-p n)) nil)
                               (when (focusable-p n) (return n)))))
              (focus-element-1 focusable)))
          (mouse "pointerup")
          (mouse "mouseup" :detail count)
          (when (connected-p target)
            (when (mouse "click" :detail count)
              ;; a drop-down list without a list to drop: the next option is chosen
              (let ((select (do ((n target (node-parent n)))
                                ((not (element-p n)) nil)
                              (when (html-named-p n "select") (return n)))))
                (when (and select (not (control-disabled-p select))
                           (not (has-attribute select "multiple")))
                  (choose-next-option select))))
            (when (= count 2) (mouse "dblclick" :detail count))))))))

(defun choose-next-option (select)
  (let* ((options (remove-if (lambda (o) (has-attribute o "disabled")) (select-options select)))
         (current (select-selected-option select))
         (next (or (second (member current options)) (first options))))
    (when (and next (not (eq next current)))
      (set-option-selected next t)
      (fire-event select "input" :bubbles t :composed t)
      (fire-event select "change" :bubbles t))))

(defun set-hover-target (window node x y)
  "The pointer is over NODE now: hover state and the mouse events of
moving.  True when the hover state of an element changed."
  (with-window (window)
    (let* ((new (event-target-element node))
           (old (wdata :hover window))
           (changed nil))
      (when (and old (not (connected-p old))) (setf old nil))
      (unless (eq new old)
        (let ((old-chain (and old (loop for n = old then (node-parent n)
                                        while (element-p n) collect n)))
              (new-chain (and new (loop for n = new then (node-parent n)
                                        while (element-p n) collect n))))
          (dolist (e old-chain)
            (unless (member e new-chain)
              (setf (element-state e) (logandc2 (element-state e) clairn.css:+state-hover+))
              (setf changed t)))
          (dolist (e new-chain)
            (unless (logtest (element-state e) clairn.css:+state-hover+)
              (setf (element-state e) (logior (element-state e) clairn.css:+state-hover+))
              (setf changed t)))
          (setf (wdata :hover window) new)
          (when changed (invalidate :state (or new old)))
          (when old
            (dispatch-mouse-event window "pointerout" old x y :related new)
            (dispatch-mouse-event window "mouseout" old x y :related new)
            (dolist (e old-chain)
              (unless (member e new-chain)
                (dispatch-mouse-event window "mouseleave" e x y :related new :bubbles nil
                                                                :cancelable nil))))
          (when new
            (dispatch-mouse-event window "pointerover" new x y :related old)
            (dispatch-mouse-event window "mouseover" new x y :related old)
            (dolist (e (reverse new-chain))
              (unless (member e old-chain)
                (dispatch-mouse-event window "mouseenter" e x y :related old :bubbles nil
                                                                :cancelable nil))))))
      (when (and new (type-listened-p (intern-name "mousemove")))
        (dispatch-mouse-event window "mousemove" new x y))
      (when (and new (type-listened-p (intern-name "pointermove")))
        (dispatch-mouse-event window "pointermove" new x y))
      changed)))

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
               (values (string-capitalize name) (string-capitalize name) 0))))))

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

(defun fire-input-event (element type input-type data)
  (fire-event element type :iface "InputEvent" :bubbles t :composed t
                           :cancelable (string= type "beforeinput")
                           :fields (list "inputType" (js-string input-type)
                                         "data" (jstr data))))

(defun edit-control-value (element new-value input-type data)
  "The user changes the value of the text control ELEMENT."
  (when (fire-input-event element "beforeinput" input-type data)
    (let ((max (let ((s (get-attribute element "maxlength")))
                 (and s (parse-integer s :junk-allowed t)))))
      (when (and max (>= max 0) (> (length new-value) max)
                 (> (length new-value) (length (control-value element))))
        (setf new-value (subseq new-value 0 (max max (length (control-value element)))))))
    (unless (string= new-value (control-value element))
      (setf (getf (node-plist element) :value) new-value
            (getf (node-plist element) :dirty-value) t)
      (invalidate :control element)
      (fire-input-event element "input" input-type data))))

(defun user-type-text (window text)
  "The user typed TEXT.  True when a control (or a key handler) took it."
  (with-window (window)
    (let ((handled nil))
      (loop for c across text
            do (let ((target (focused-element window)))
                 (when (and (dispatch-key-event window "keydown" c)
                            (dispatch-key-event window "keypress" c))
                   (let ((target (focused-element window)))
                     (when (and target (text-control-p target))
                       (setf handled t)
                       (edit-control-value target (concat (control-value target) (string c))
                                           "insertText" (string c)))))
                 (when target (setf handled (or handled (text-control-p target))))
                 (dispatch-key-event window "keyup" c)))
      handled)))

(defun implicit-submission (element)
  (let ((form (control-form element)))
    (when form
      (let ((button (find-if (lambda (c)
                               (and (html-named-p c "button" "input")
                                    (member (button-type c) '("submit" "image") :test #'string=)
                                    (not (control-disabled-p c))))
                             (form-controls form))))
        (if button
            (synthetic-click button)
            (request-submit form nil))))))

(defun focus-order (document)
  (find-elements document
                 (lambda (e)
                   (and (focusable-p e)
                        (not (equal (get-attribute e "tabindex") "-1"))
                        (element-style e)))))

(defun user-key (window key &key ctrl shift alt meta)
  "The user pressed KEY (a keyword such as :return, :backspace, :tab).
True when the page took the key (the window should not use it)."
  (with-window (window)
    (let* ((target (focused-element window))
           (proceed (dispatch-key-event window "keydown" key :ctrl ctrl :shift shift
                                                              :alt alt :meta meta))
           (handled (not proceed)))
      (when proceed
        (let ((target (focused-element window)))
          (case key
            ((:return :enter)
             (when target
               (dispatch-key-event window "keypress" key)
               (cond ((html-named-p target "textarea")
                      (when (text-control-p target)
                        (edit-control-value target
                                            (concat (control-value target) (string #\Newline))
                                            "insertLineBreak" nil))
                      (setf handled t))
                     ((text-control-p target)
                      (commit-change target)
                      (implicit-submission target)
                      (setf handled t))
                     ((or (html-named-p target "a" "button" "summary")
                          (and (html-named-p target "input")
                               (member (input-type target) '("submit" "button" "reset" "image")
                                       :test #'string=)))
                      (synthetic-click target)
                      (setf handled t))
                     ((html-named-p target "input" "select")
                      (implicit-submission target)
                      (setf handled t)))))
            (:backspace
             (when (and target (text-control-p target))
               (let ((value (control-value target)))
                 (when (plusp (length value))
                   (edit-control-value target (subseq value 0 (1- (length value)))
                                       "deleteContentBackward" nil)))
               (setf handled t)))
            (:space
             (cond ((and target (text-control-p target))
                    (when (dispatch-key-event window "keypress" #\Space)
                      (edit-control-value target (concat (control-value target) " ")
                                          "insertText" " "))
                    (setf handled t))
                   ((and target (or (html-named-p target "button" "summary")
                                    (html-named-p target "input")))
                    (synthetic-click target)
                    (setf handled t))))
            (:tab
             (let* ((order (focus-order (window-document window)))
                    (order (if shift (reverse order) order))
                    (next (or (and target (second (member target order))) (first order))))
               (when next
                 (focus-element-1 next)
                 (setf handled t))))
            (:escape
             (when (and target (text-control-p target))
               (setf handled t)))
            (t
             (when (and target (text-control-p target)
                        (member key '(:left :right :up :down :home :end :delete)))
               (setf handled t))))))
      (dispatch-key-event window "keyup" key :ctrl ctrl :shift shift :alt alt :meta meta
                                             :target (or (focused-element window) target))
      handled)))

;;; ---- other notifications from the browser

(defun dispatch-simple-event (window node type &key bubbles cancelable)
  (with-window (window)
    (fire-event (or node window) type :bubbles bubbles :cancelable cancelable)))

(defun notify-scroll (window)
  (with-window (window)
    (fire-event (window-document window) "scroll" :bubbles t)
    (js-entry (call-helper "layoutChanged"))))

(defun notify-resize (window)
  (with-window (window)
    (fire-event window "resize")
    (js-entry (call-helper "viewportChanged"))
    (js-entry (call-helper "layoutChanged"))))

(defun notify-layout-done (window)
  "Layout was done again: the observers of sizes and intersections look."
  (with-window (window)
    (js-entry (call-helper "layoutChanged"))))

(defun notify-popstate (window url-string state)
  "The user went back or forward to an entry of this document."
  (with-window (window)
    (let ((old (current-url-string)))
      (set-current-url url-string)
      (setf (wdata :history-state window) (or state :null))
      (fire-event window "popstate" :iface "PopStateEvent"
                                    :fields (list "state" (or state :null)))
      (let ((old-url (clairn.url:parse-url old))
            (new-url (clairn.url:parse-url url-string)))
        (when (and old-url new-url
                   (not (equal (clairn.url:url-fragment old-url)
                               (clairn.url:url-fragment new-url))))
          (fire-event window "hashchange" :iface "HashChangeEvent"
                                          :fields (list "oldURL" (js-string old)
                                                        "newURL" (js-string url-string))))))))

(defun run-animation-frames (window)
  (declare (ignore window))
  nil)
