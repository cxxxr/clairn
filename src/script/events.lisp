;;;; Events: Event and its subclasses, EventTarget, and the dispatch of the
;;;; DOM Standard (capture, target, bubble; activation behavior).

(defpackage :clairn/script/events
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:host-element-rect #:host-scroll-position #:wdata
                #:window #:window-document #:window-host #:window-js #:window-listeners #:window-p
                #:window-start-time)
  (:import-from :clairn/script/binding #:%this #:*entry-window* #:add-member #:arg #:call-helper
                #:definterface #:dict-bool #:dict-get #:dom-throw #:exception-position
                #:fire-error-event #:frame-tree-windows #:iface #:illegal-invocation #:instance-for
                #:int #:js-entry #:js-list #:js-object #:js-type-error #:make-target #:nullish #:num
                #:str #:target #:target-js #:target-listeners #:target-p #:target-plist #:this-data
                #:unwrap #:unwrap-node #:wclass #:with-window #:wrap #:wrap-target)
  (:import-from :clairn/dom #:document #:document-body #:document-element #:document-fragment
                #:document-fragment-host #:document-fragment-p #:document-p #:element
                #:element-attributes #:element-local-name #:element-namespace #:element-p
                #:get-attribute #:intern-name #:node #:node-document #:node-p #:node-parent
                #:node-plist #:node-root #:text)
  (:import-from :clairn/js #:call-function #:callable-p #:catching-js-exceptions #:invoke-method
                #:js-number #:js-object-p #:js-string #:lisp-string #:make-function
                #:make-host-object #:property #:realm-hook #:value-to-boolean #:value-to-number
                #:value-to-string)
  (:import-from :clairn/js/function)
  (:import-from :clairn/js/types)
  (:import-from :clairn/platform)
  (:export #:*activation-hooks* #:*forwarding-element* #:add-lisp-listener
           #:body-handler-attribute-changed #:create-legacy-event #:define-event-handlers
           #:dispatch-event #:dom-call #:dom-property #:event #:event-canceled
           #:event-current-target #:event-dispatching #:event-field #:event-js #:event-p
           #:event-prevent-default #:event-property #:event-stop-propagation #:event-target
           #:event-target-data #:event-trusted #:event-type #:fire-event #:get-handler #:lisp-value
           #:has-listener-p #:listeners-of #:make-js-event #:now-ms #:remove-lisp-listener #:retarget
           #:set-dom-property #:set-handler #:type-listened-p)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; node.lisp (which import them from here).
  (:export #:node-host))
(in-package :clairn/script/events)

(defstruct (event (:constructor %make-event))
  (type "" :type string)     ; interned (clairn/dom:intern-name)
  (iface "Event")
  (target nil)               ; the data of the target (a node, a window, a TARGET)
  (current-target nil)
  (phase 0)
  (bubbles nil) (cancelable nil) (composed nil)
  (canceled nil) (stop nil) (stop-now nil)
  (dispatching nil) (trusted nil) (initialized t)
  (in-passive nil)
  (time 0)
  (js nil)
  (path '())
  ;; (HTML, the legacy target override flag: an event of the window that
  ;; scripts see with the document as its target, as load and unload)
  (legacy-target nil)
  (fields '()))              ; alist: name -> JavaScript value

(defvar *event-fields* (make-hash-table :test 'equal)
  "Interface name -> (parent . fields); a field is (name type default).")

(defun all-event-fields (iface)
  (let ((entry (gethash iface *event-fields*)))
    (and entry
         (append (all-event-fields (car entry)) (cdr entry)))))

(defun event-field (event name default)
  (let ((cell (assoc name (event-fields event) :test #'string=)))
    (if cell (cdr cell) default)))

(defun (setf event-field) (value event name)
  (let ((cell (assoc name (event-fields event) :test #'string=)))
    (if cell
        (setf (cdr cell) value)
        (push (cons name value) (event-fields event)))
    value))

(defun convert-field (type value)
  (ecase type
    (:any value)
    (:num (let ((n (value-to-number value))) n))
    (:bool (value-to-boolean value))
    (:str (value-to-string value))))

(defun now-ms () (clairn/platform:current-time-ms))

(defun event-timestamp ()
  (let ((window *window*))
    (js-number (- (now-ms) (if window (window-start-time window) 0)))))

(defun construct-event (iface new-target args)
  (when (zerop (length args))
    (js-type-error "Failed to construct '~A': 1 argument required" iface))
  (let* ((init (arg args 1))
         (event (%make-event :type (intern-name (str (arg args 0))) :iface iface
                             :bubbles (dict-bool init "bubbles")
                             :cancelable (dict-bool init "cancelable")
                             :composed (dict-bool init "composed")
                             :time (event-timestamp))))
    (when (js-object-p init)
      (dolist (field (all-event-fields iface))
        (let ((v (property init (first field))))
          (unless (eq v :undefined)
            (push (cons (first field) (convert-field (second field) v))
                  (event-fields event))))))
    (setf (event-js event) (instance-for new-target iface event))))

(defun make-js-event (iface type &key bubbles cancelable composed (trusted t) fields
                                      legacy-target)
  "A new event made by the browser.  FIELDS: a plist of name and JavaScript
value.  LEGACY-TARGET: the target that scripts see (a document)."
  (let ((event (%make-event :type (intern-name type) :iface iface :bubbles bubbles
                            :cancelable cancelable :composed composed :trusted trusted
                            :legacy-target legacy-target
                            :time (event-timestamp)
                            :fields (loop for (name value) on fields by #'cddr
                                          collect (cons name value)))))
    (setf (event-js event) (make-host-object (wclass iface) event))
    event))

(defmacro define-event-interface (name parent &rest fields)
  "An interface of events with the FIELDS (name type default) of its init dictionary."
  `(progn
     (setf (gethash ,name *event-fields*) (cons ,parent ',fields))
     (definterface ,name (:parent ,parent :type event :length 1
                          :constructor (lambda (new-target args)
                                         (construct-event ,name new-target args)))
       ,@(loop for (fname ftype default) in fields
               collect `(:get ,fname :any (e)
                          (event-field e ,fname ,(if (stringp default)
                                                     `(js-string ,default)
                                                     default)))))))

(definterface "Event" (:type event :length 1
                       :constructor (lambda (new-target args)
                                      (construct-event "Event" new-target args)))
  (:const "NONE" 0) (:const "CAPTURING_PHASE" 1) (:const "AT_TARGET" 2)
  (:const "BUBBLING_PHASE" 3)
  (:get "type" :str (e) (event-type e))
  (:get "target" :any (e) (wrap-target (visible-target e)))
  (:get "srcElement" :any (e) (wrap-target (visible-target e)))
  (:get "currentTarget" :any (e) (wrap-target (event-current-target e)))
  (:get "eventPhase" :num (e) (event-phase e))
  (:get "bubbles" :bool (e) (event-bubbles e))
  (:get "cancelable" :bool (e) (event-cancelable e))
  (:get "composed" :bool (e) (event-composed e))
  (:get "defaultPrevented" :bool (e) (event-canceled e))
  (:get "isTrusted" :bool (e) (event-trusted e))
  (:get "timeStamp" :any (e) (event-time e))
  (:get "returnValue" :bool (e) (not (event-canceled e)))
  (:set "returnValue" (e (v :bool)) (unless v (event-prevent-default e)))
  (:get "cancelBubble" :bool (e) (event-stop e))
  (:set "cancelBubble" (e (v :bool)) (when v (setf (event-stop e) t)))
  (:method "stopPropagation" :void (e) (setf (event-stop e) t))
  (:method "stopImmediatePropagation" :void (e)
    (setf (event-stop e) t (event-stop-now e) t))
  (:method "preventDefault" :void (e) (event-prevent-default e))
  (:method "composedPath" :any (e)
    (js-list (if (event-dispatching e)
                 (let ((current (event-current-target e)))
                   (loop for p in (event-path e)
                         unless (hidden-from-p p current)
                           collect (wrap-target p)))
                 '())))
  (:method "initEvent" :void (e (type :str) &optional (bubbles :bool) (cancelable :bool))
    (unless (event-dispatching e)
      (setf (event-type e) (intern-name type) (event-bubbles e) bubbles
            (event-cancelable e) cancelable (event-initialized e) t
            (event-canceled e) nil (event-stop e) nil (event-stop-now e) nil
            (event-trusted e) nil (event-target e) nil))))

(defun shadow-root-of (node)
  "The shadow root in whose tree the node NODE is, or NIL."
  (and (node-p node)
       (let ((root (node-root node)))
         (and (document-fragment-p root) (document-fragment-host root) root))))

(defun shadow-including-ancestor-p (ancestor node)
  "True when ANCESTOR is NODE or an ancestor of it, going on from shadow roots to their hosts."
  (loop while node
        do (when (eq node ancestor) (return t))
           (setf node (or (node-parent node)
                          (and (document-fragment-p node) (document-fragment-host node))))))

(defun retarget (target against)
  "The DOM Standard's retargeting: TARGET as it is seen from AGAINST (the
host, when TARGET is inside a shadow tree that AGAINST is not in)."
  (if (node-p target)
      (loop
        (let ((root (shadow-root-of target)))
          (when (or (null root)
                    (and (node-p against) (shadow-including-ancestor-p root against)))
            (return target))
          (setf target (document-fragment-host root))))
      target))

(defun visible-target (event)
  (let ((target (or (event-legacy-target event) (event-target event))))
    (if (event-dispatching event)
        (retarget target (event-current-target event))
        (retarget target nil))))

(defun hidden-from-p (node current)
  "True when NODE is inside a closed shadow tree that CURRENT is not in."
  (and (node-p node)
       (loop for root = (shadow-root-of node) then (shadow-root-of (document-fragment-host root))
             while root
             do (when (and (equal (getf (node-plist root) :shadow-mode) "closed")
                           (not (and (node-p current)
                                     (shadow-including-ancestor-p root current))))
                  (return t)))))

(defun event-prevent-default (event)
  (when (and (event-cancelable event) (not (event-in-passive event)))
    (setf (event-canceled event) t)))

(define-event-interface "CustomEvent" "Event" ("detail" :any :null))
(definterface "CustomEvent" ()
  (:method "initCustomEvent" :void (e (type :str) &optional (bubbles :bool) (cancelable :bool)
                                      detail)
    (unless (event-dispatching e)
      (setf (event-type e) (intern-name type) (event-bubbles e) bubbles
            (event-cancelable e) cancelable (event-initialized e) t
            (event-field e "detail") (if (eq detail :undefined) :null detail)))))

(define-event-interface "UIEvent" "Event" ("view" :any :null) ("detail" :num 0))
(definterface "UIEvent" ()
  (:get "which" :any (e)
    (cond ((assoc "keyCode" (event-fields e) :test #'string=)
           (event-field e "keyCode" 0))
          ((member (event-iface e) '("MouseEvent" "PointerEvent" "WheelEvent") :test #'string=)
           (js-number (1+ (int (event-field e "button" 0)))))
          (t 0)))
  (:method "initUIEvent" :void (e (type :str) &optional (bubbles :bool) (cancelable :bool)
                                  view detail)
    (unless (event-dispatching e)
      (setf (event-type e) (intern-name type) (event-bubbles e) bubbles
            (event-cancelable e) cancelable (event-initialized e) t
            (event-field e "view") view
            (event-field e "detail") (js-number (int detail))))))

(define-event-interface "MouseEvent" "UIEvent"
  ("screenX" :num 0) ("screenY" :num 0) ("clientX" :num 0) ("clientY" :num 0)
  ("ctrlKey" :bool nil) ("shiftKey" :bool nil) ("altKey" :bool nil) ("metaKey" :bool nil)
  ("button" :num 0) ("buttons" :num 0) ("relatedTarget" :any :null)
  ("movementX" :num 0) ("movementY" :num 0))

(defun event-page-offset (&optional e)
  "The scroll position of the window that is the view of the mouse event E
(of a frame: its own), else of the current one."
  (let* ((view (and e (event-field e "view" nil)))
         (window (or (and view (find view (frame-tree-windows *window*) :key #'window-js))
                     *window*)))
    (multiple-value-bind (x y) (funcall (host-scroll-position (window-host window)))
      (values x y))))

(definterface "MouseEvent" ()
  (:get "x" :any (e) (event-field e "clientX" 0))
  (:get "y" :any (e) (event-field e "clientY" 0))
  (:get "pageX" :num (e)
    (+ (num (event-field e "clientX" 0)) (nth-value 0 (event-page-offset e))))
  (:get "pageY" :num (e)
    (+ (num (event-field e "clientY" 0)) (nth-value 1 (event-page-offset e))))
  (:get "offsetX" :num (e) (mouse-offset e 0))
  (:get "offsetY" :num (e) (mouse-offset e 1))
  (:get "layerX" :any (e) (event-field e "clientX" 0))
  (:get "layerY" :any (e) (event-field e "clientY" 0))
  (:method "getModifierState" :bool (e (key :str))
    (cond ((string= key "Control") (event-field e "ctrlKey" nil))
          ((string= key "Shift") (event-field e "shiftKey" nil))
          ((string= key "Alt") (event-field e "altKey" nil))
          ((string= key "Meta") (event-field e "metaKey" nil))
          (t nil)))
  (:method "initMouseEvent" :void (e (type :str) &optional (bubbles :bool) (cancelable :bool)
                                     view detail sx sy cx cy (ctrl :bool) (alt :bool)
                                     (shift :bool) (meta :bool) button related)
    (unless (event-dispatching e)
      (setf (event-type e) (intern-name type) (event-bubbles e) bubbles
            (event-cancelable e) cancelable (event-initialized e) t)
      (loop for (name value) on (list "view" view "detail" (js-number (int detail))
                                      "screenX" (js-number (int sx)) "screenY" (js-number (int sy))
                                      "clientX" (js-number (int cx)) "clientY" (js-number (int cy))
                                      "ctrlKey" ctrl "altKey" alt "shiftKey" shift "metaKey" meta
                                      "button" (js-number (int button))
                                      "relatedTarget" (if (eq related :undefined) :null related))
            by #'cddr
            do (setf (event-field e name) value)))))

(defun mouse-offset (event axis)
  (let ((target (event-target event))
        (client (num (event-field event (if (= axis 0) "clientX" "clientY") 0))))
    (if (element-p target)
        (multiple-value-bind (x y) (funcall (host-element-rect (node-host target)) target)
          (multiple-value-bind (sx sy) (event-page-offset event)
            (if (= axis 0) (- (+ client sx) x) (- (+ client sy) y))))
        client)))

(defun visible-related-target (event)
  (let* ((value (event-field event "relatedTarget" :null))
         (node (unwrap-node value)))
    (if (and node (event-dispatching event))
        (wrap (retarget node (event-current-target event)))
        value)))

(definterface "MouseEvent" ()
  (:get "relatedTarget" :any (e) (visible-related-target e)))

(define-event-interface "PointerEvent" "MouseEvent"
  ("pointerId" :num 0) ("width" :num 1) ("height" :num 1) ("pressure" :num 0)
  ("tangentialPressure" :num 0) ("tiltX" :num 0) ("tiltY" :num 0) ("twist" :num 0)
  ("pointerType" :str "") ("isPrimary" :bool nil))
(definterface "PointerEvent" ()
  (:method "getCoalescedEvents" :any (e) (js-list '()))
  (:method "getPredictedEvents" :any (e) (js-list '())))

(define-event-interface "WheelEvent" "MouseEvent"
  ("deltaX" :num 0) ("deltaY" :num 0) ("deltaZ" :num 0) ("deltaMode" :num 0))
(define-event-interface "DragEvent" "MouseEvent" ("dataTransfer" :any :null))

(define-event-interface "KeyboardEvent" "UIEvent"
  ("key" :str "") ("code" :str "") ("location" :num 0)
  ("ctrlKey" :bool nil) ("shiftKey" :bool nil) ("altKey" :bool nil) ("metaKey" :bool nil)
  ("repeat" :bool nil) ("isComposing" :bool nil) ("keyCode" :num 0) ("charCode" :num 0))
(definterface "KeyboardEvent" ()
  (:const "DOM_KEY_LOCATION_STANDARD" 0)
  (:method "getModifierState" :bool (e (key :str))
    (cond ((string= key "Control") (event-field e "ctrlKey" nil))
          ((string= key "Shift") (event-field e "shiftKey" nil))
          ((string= key "Alt") (event-field e "altKey" nil))
          ((string= key "Meta") (event-field e "metaKey" nil))
          (t nil))))

(define-event-interface "InputEvent" "UIEvent"
  ("data" :any :null) ("inputType" :str "") ("isComposing" :bool nil)
  ("dataTransfer" :any :null))
(definterface "InputEvent" ()
  (:method "getTargetRanges" :any (e) (js-list '())))
(define-event-interface "FocusEvent" "UIEvent" ("relatedTarget" :any :null))
(definterface "FocusEvent" ()
  (:get "relatedTarget" :any (e) (visible-related-target e)))
(define-event-interface "CompositionEvent" "UIEvent" ("data" :str ""))
(define-event-interface "TouchEvent" "UIEvent"
  ("touches" :any :null) ("targetTouches" :any :null) ("changedTouches" :any :null)
  ("ctrlKey" :bool nil) ("shiftKey" :bool nil) ("altKey" :bool nil) ("metaKey" :bool nil))
(define-event-interface "ErrorEvent" "Event"
  ("message" :str "") ("filename" :str "") ("lineno" :num 0) ("colno" :num 0)
  ("error" :any :undefined))
(define-event-interface "PromiseRejectionEvent" "Event"
  ("promise" :any :undefined) ("reason" :any :undefined))
(define-event-interface "HashChangeEvent" "Event" ("oldURL" :str "") ("newURL" :str ""))
(define-event-interface "PopStateEvent" "Event" ("state" :any :null))
(define-event-interface "PageTransitionEvent" "Event" ("persisted" :bool nil))
(define-event-interface "MessageEvent" "Event"
  ("data" :any :null) ("origin" :str "") ("lastEventId" :str "") ("source" :any :null)
  ("ports" :any :undefined))
(define-event-interface "ProgressEvent" "Event"
  ("lengthComputable" :bool nil) ("loaded" :num 0) ("total" :num 0))
(define-event-interface "StorageEvent" "Event"
  ("key" :any :null) ("oldValue" :any :null) ("newValue" :any :null) ("url" :str "")
  ("storageArea" :any :null))
(define-event-interface "SubmitEvent" "Event" ("submitter" :any :null))
(define-event-interface "FormDataEvent" "Event" ("formData" :any :null))
(define-event-interface "CloseEvent" "Event"
  ("wasClean" :bool nil) ("code" :num 0) ("reason" :str ""))
(define-event-interface "TransitionEvent" "Event"
  ("propertyName" :str "") ("elapsedTime" :num 0) ("pseudoElement" :str ""))
(define-event-interface "AnimationEvent" "Event"
  ("animationName" :str "") ("elapsedTime" :num 0) ("pseudoElement" :str ""))
(define-event-interface "ToggleEvent" "Event" ("oldState" :str "") ("newState" :str ""))
(define-event-interface "ContentVisibilityAutoStateChangeEvent" "Event" ("skipped" :bool nil))
(define-event-interface "BeforeUnloadEvent" "Event")
(define-event-interface "ClipboardEvent" "Event" ("clipboardData" :any :null))
(define-event-interface "MediaQueryListEvent" "Event" ("media" :str "") ("matches" :bool nil))
(define-event-interface "CommandEvent" "Event" ("source" :any :null) ("command" :str ""))
(define-event-interface "ContentVisibilityAutoStateChangeEvent" "Event" ("skipped" :bool nil))
(define-event-interface "IDBVersionChangeEvent" "Event" ("oldVersion" :num 0) ("newVersion" :any :null))

(defparameter *legacy-event-interfaces*
  '(("event" . "Event") ("events" . "Event") ("htmlevents" . "Event")
    ("customevent" . "CustomEvent") ("uievent" . "UIEvent") ("uievents" . "UIEvent")
    ("mouseevent" . "MouseEvent") ("mouseevents" . "MouseEvent")
    ("keyboardevent" . "KeyboardEvent") ("focusevent" . "FocusEvent")
    ("messageevent" . "MessageEvent") ("hashchangeevent" . "HashChangeEvent")
    ("compositionevent" . "CompositionEvent") ("storageevent" . "StorageEvent")
    ("beforeunloadevent" . "BeforeUnloadEvent") ("dragevent" . "DragEvent")
    ("textevent" . "CompositionEvent") ("touchevent" . "TouchEvent")
    ("svgevents" . "Event") ("devicemotionevent" . "Event")
    ("deviceorientationevent" . "Event"))
  "The names document.createEvent accepts.")

(defun create-legacy-event (name)
  (let ((iface (cdr (assoc (ascii-downcase name) *legacy-event-interfaces* :test #'string=))))
    (unless iface
      (dom-throw "NotSupportedError" "The event interface ~A is not supported" name))
    (let ((event (%make-event :type (intern-name "") :iface iface :initialized nil
                              :time (event-timestamp))))
      (setf (event-js event) (make-host-object (wclass iface) event)))))

;;; ---- listeners

(defstruct (listener (:constructor make-listener (type callback capture once passive handler)))
  type callback capture once passive handler (removed nil))

(defun listeners-of (data)
  (typecase data
    (node (getf (node-plist data) :listeners))
    (target (target-listeners data))
    (window (window-listeners data))
    (t nil)))

(defun (setf listeners-of) (list data)
  (typecase data
    (node (setf (getf (node-plist data) :listeners) list))
    (target (setf (target-listeners data) list))
    (window (setf (window-listeners data) list)))
  list)

(defun event-target-data (this)
  "The data of THIS when it is an event target."
  (let ((d (this-data this)))
    (if (or (node-p d) (target-p d) (window-p d))
        d
        (illegal-invocation))))

(defun note-listened (type)
  (setf (gethash type (or (wdata :listened)
                          (setf (wdata :listened) (make-hash-table :test 'eq))))
        t))

(defun type-listened-p (type)
  "False when no listener for TYPE (interned) was ever added in this window
through addEventListener or an on* property."
  (let ((table (wdata :listened)))
    (and table (gethash type table))))

(defun add-listener (data type callback capture once passive &optional signal)
  (let ((type (intern-name type)))
    (unless (or (nullish callback)
                (find-if (lambda (l)
                           (and (eq (listener-type l) type)
                                (eq (listener-callback l) callback)
                                (eq (listener-capture l) capture)
                                (not (listener-handler l))))
                         (listeners-of data))
                (and (js-object-p signal) (value-to-boolean (property signal "aborted"))))
      (let ((listener (make-listener type callback capture once passive nil)))
        (note-listened type)
        ;; the handler of an on* attribute set before has its place before this listener
        (when (element-p data) (ensure-attribute-handler data type))
        (setf (listeners-of data) (append (listeners-of data) (list listener)))
        (when (js-object-p signal)
          (invoke-method signal "addEventListener" (js-string "abort")
                         (make-function "" 0
                                        (lambda (this args)
                                          (declare (ignore this args))
                                          (remove-listener-object data listener)
                                          :undefined))
                         (js-object "once" t)))))))

(defun remove-listener-object (data listener)
  (setf (listener-removed listener) t)
  (setf (listeners-of data) (remove listener (listeners-of data))))

(defun remove-listener (data type callback capture)
  (let* ((type (intern-name type))
         (l (find-if (lambda (l)
                       (and (eq (listener-type l) type)
                            (eq (listener-callback l) callback)
                            (eq (listener-capture l) capture)
                            (not (listener-handler l))))
                     (listeners-of data))))
    (when l (remove-listener-object data l))))

(defun handler-listener (data type)
  (find-if (lambda (l) (and (listener-handler l) (eq (listener-type l) type)))
           (listeners-of data)))

(defun has-listener-p (data type)
  "Whether DATA has a listener (or an event handler) for events of TYPE."
  (let ((type (intern-name type)))
    (some (lambda (l) (and (eq (listener-type l) type) (not (listener-removed l))))
          (listeners-of data))))

(defvar *forwarding-element* nil
  "The body or frameset element through which a handler of the window is
being read or set (its content attribute is the one to compile).")

(defun set-handler (data type value)
  "Set the event handler (the on* property) of DATA for TYPE."
  (setf *forwarding-element* nil)
  (let* ((type (intern-name type))
         (l (handler-listener data type)))
    (cond ((callable-p value)
           (note-listened type)
           (if l
               (setf (listener-callback l) value (listener-handler l) t)
               (setf (listeners-of data)
                     (append (listeners-of data)
                             (list (make-listener type value nil nil nil t))))))
          (l (remove-listener-object data l)))
    ;; the handler no longer comes from the content attribute
    (when (element-p data)
      (setf (getf (node-plist data) :attr-handlers)
            (remove type (getf (node-plist data) :attr-handlers) :key #'car)))))

(defun compile-handler-attribute (source)
  "The function of the body of an event handler attribute, or NIL (also
when the scripts of the window do not run)."
  (unless (wdata :scripts-off)
    (let ((f (js-entry (call-helper "compileHandler" (js-string source)))))
      (and (callable-p f) f))))

(defparameter *window-reflecting-handlers*
  '("load" "resize" "scroll" "hashchange" "popstate" "beforeunload" "unload" "error"
    "message" "pageshow" "pagehide" "focus" "blur" "storage" "online" "offline")
  "The handlers that an attribute of body sets on the window.")

(defun ensure-attribute-handler (data type)
  "Compile the on* content attribute of the element DATA for TYPE, when it
has one that is not compiled yet."
  (let ((element (cond ((element-p data)
                        ;; (onload of body is the window's: not the body's own)
                        (unless (and (eq (element-namespace data) :html)
                                     (member (element-local-name data) '("body" "frameset")
                                             :test #'string=)
                                     (member type *window-reflecting-handlers* :test #'string=))
                          data))
                       ((and (window-p data)
                             (member type *window-reflecting-handlers* :test #'string=))
                        (or (shiftf *forwarding-element* nil)
                            (let ((doc (window-document data)))
                              (and doc (document-body doc)))))
                       (t nil))))
    (when (and element (element-attributes element))
      (let ((source (get-attribute element (concat "on" type))))
        (when source
          (let ((known (assoc type (getf (node-plist element) :attr-handlers))))
            (unless (and known (eq (cdr known) source))
              (let ((f (compile-handler-attribute source)))
                (set-handler data type (or f :null))
                (push (cons type source) (getf (node-plist element) :attr-handlers))))))))))

(defun body-handler-attribute-changed (element name new)
  "An on* attribute of a body or frameset element was set or removed: the
handlers that belong to the window follow at once."
  (let ((type (subseq name 2))
        (window *window*))
    (when (member type *window-reflecting-handlers* :test #'string=)
      (cond (new
             (setf *forwarding-element* element)
             (ensure-attribute-handler window (intern-name type)))
            (t (set-handler window type :null))))))

(defun get-handler (data type)
  (let ((type (intern-name type)))
    (ensure-attribute-handler data type)
    (let ((l (handler-listener data type)))
      (if l (listener-callback l) :null))))

(defun define-event-handlers (iface types &optional (data-function #'event-target-data))
  "Give the interface IFACE the on* properties for TYPES."
  (dolist (type types)
    (let ((type (intern-name type)))
      (add-member iface :getter (concat "on" type)
                  (lambda (this) (get-handler (funcall data-function this) type)))
      (add-member iface :setter (concat "on" type)
                  (lambda (this value)
                    (set-handler (funcall data-function this) type value)
                    :undefined)))))

(defun listener-options (options)
  "capture, once, passive, signal of the third argument of addEventListener."
  (if (js-object-p options)
      (values (dict-bool options "capture") (dict-bool options "once")
              (dict-bool options "passive") (dict-get options "signal"))
      (values (value-to-boolean options) nil nil :undefined)))

(definterface "EventTarget" (:constructor (lambda (new-target args)
                                            (declare (ignore args))
                                            (let ((target (make-target)))
                                              (setf (target-js target)
                                                    (instance-for new-target "EventTarget"
                                                                  target)))))
  (:method "addEventListener" :void (this (type :str) &optional callback options)
    (let ((data (event-target-data %this)))
      (multiple-value-bind (capture once passive signal) (listener-options options)
        (when (eq signal :null)
          (js-type-error "addEventListener: the signal is not an AbortSignal"))
        ;; scrolling must not wait for these: passive unless the page says otherwise
        (when (and (not (and (js-object-p options)
                             (not (eq (property options "passive") :undefined))))
                   (member type '("touchstart" "touchmove" "wheel" "mousewheel") :test #'string=)
                   (or (window-p data) (document-p data)
                       (and (element-p data)
                            (let ((doc (node-document data)))
                              (and doc (or (eq data (document-element doc))
                                           (eq data (document-body doc))))))))
          (setf passive t))
        (add-listener data type callback capture once passive signal))))
  (:method "removeEventListener" :void (this (type :str) &optional callback options)
    (let ((data (event-target-data %this)))
      (remove-listener data type callback
                       (if (js-object-p options)
                           (dict-bool options "capture")
                           (value-to-boolean options)))))
  (:method "dispatchEvent" :bool (this event)
    (let ((data (event-target-data %this))
          (event (let ((e (unwrap event)))
                   (if (event-p e) e (js-type-error "dispatchEvent: the argument is not an Event")))))
      (when (or (event-dispatching event) (not (event-initialized event)))
        (dom-throw "InvalidStateError" "The event is already being dispatched"))
      (setf (event-trusted event) nil)
      (dispatch-event data event))))

;;; ---- dispatch

(defun event-parent (data event)
  "The next target after DATA on the path of EVENT."
  (typecase data
    (document
     (let ((window *window*))
       (and (eq data (window-document window))
            (not (eq (event-type event) (load-time-value (intern-name "load"))))
            window)))
    (document-fragment
     (and (event-composed event) (document-fragment-host data)))
    (node (node-parent data))
    ;; (the request, the transaction and the database of IndexedDB)
    (target (getf (target-plist data) :event-parent))
    (t nil)))

(defun invoke-listeners (data event phase &optional at-target)
  (let ((type (event-type event)))
    (when (or (element-p data) (window-p data))
      (ensure-attribute-handler data type))
    (let ((listeners (listeners-of data)))
      (when listeners
        (setf (event-current-target event) data
              (event-phase event) (if (or at-target (eq phase :target))
                                      2
                                      (if (eq phase :capture) 1 3)))
        (dolist (l listeners)
          (when (and (eq (listener-type l) type)
                     (not (listener-removed l))
                     (ecase phase
                       (:capture (listener-capture l))
                       (:bubble (not (listener-capture l)))
                       (:target t)))
            (when (listener-once l) (remove-listener-object data l))
            (call-listener data l event)
            (when (event-stop-now event) (return))))))))

(defun host-of-target-p (node target)
  "True when NODE is a shadow host for which TARGET is retargeted to NODE itself."
  (and (element-p node) (node-p target)
       (getf (node-plist node) :shadow-root)
       (eq (retarget target node) node)))

(defun call-listener (data listener event)
  (let ((callback (listener-callback listener))
        (this (wrap-target data))
        (window *window*))
    (setf (event-in-passive event) (listener-passive listener))
    (let ((*entry-window* (or (and (not (functionp callback)) (callable-p callback)
                                   (realm-hook (clairn/js/function::function-realm callback) :window))
                              window)))
      (js-entry
        (let ((previous (wdata :current-event window)))
          ;; window.event is undefined for the listeners inside shadow trees
          (setf (wdata :current-event window) (if (shadow-root-of data) nil event))
          (unwind-protect
               (cond
                 ((and (listener-handler listener) (window-p data)
                       (string= (event-iface event) "ErrorEvent"))
                  ;; window.onerror(message, source, lineno, colno, error)
                  (let ((r (call-function callback this
                                          (event-field event "message" (js-string ""))
                                          (event-field event "filename" (js-string ""))
                                          (event-field event "lineno" 0)
                                          (event-field event "colno" 0)
                                          (event-field event "error" :undefined))))
                    (when (eq r t) (setf (event-canceled event) t))))
                 ;; a listener of Lisp (ADD-LISP-LISTENER): called with the
                 ;; event itself, also when the scripts of the page do not run
                 ((functionp callback)
                  (funcall callback event))
                 ((callable-p callback)
                  (let ((r (call-function callback this (event-js event))))
                    (when (and (listener-handler listener) (eq r nil))
                      (event-prevent-default event))))
                 ((js-object-p callback)
                  (let ((f (property callback "handleEvent")))
                    (if (callable-p f)
                        (call-function f callback (event-js event))
                        (js-type-error "handleEvent is not a function")))))
            (setf (wdata :current-event window) previous)))))
    (setf (event-in-passive event) nil)))

;;; ---- listeners of Lisp
;;;
;;; A program that builds the document in Lisp (a GUI drawn by Clairn,
;;; Stele) listens to its events with Lisp functions.  They go
;;; through the same dispatch as those of the scripts (capture, target,
;;; bubble, default actions), also in a window whose scripts do not run.

(defun add-lisp-listener (window target type function &key capture)
  "Call FUNCTION with the EVENT when an event of TYPE (a string, as
\"click\") is dispatched at TARGET (a node of the document of WINDOW, or
WINDOW) or passes it.  FUNCTION is a Lisp function of one argument; it
reads the event with EVENT-PROPERTY, and EVENT-PREVENT-DEFAULT and
EVENT-STOP-PROPAGATION act on it.  Returns FUNCTION."
  (let ((*window* window))
    (add-listener target type function capture nil nil))
  function)

(defun remove-lisp-listener (window target type function &key capture)
  "Undo ADD-LISP-LISTENER."
  (let ((*window* window)
        (type (intern-name type)))
    (dolist (l (listeners-of target))
      (when (and (eq (listener-type l) type) (eq (listener-callback l) function)
                 (eq (listener-capture l) capture))
        (remove-listener-object target l)))))

(defun lisp-value (value)
  "VALUE of JavaScript as Lisp: a string as a Lisp string, null and
undefined as NIL, false as NIL; numbers, true and objects as they are."
  (cond ((member value '(:null :undefined)) nil)
        ((or (stringp value) (clairn/js/types::rope-p value)) (lisp-string value))
        (t value)))

(defun event-property (event name)
  "The property NAME (a string: \"type\", \"key\", \"clientX\",
\"shiftKey\", \"button\"...) of EVENT as a Lisp value, NIL when it has none.
\"target\" and \"currentTarget\" are the nodes."
  (cond ((string= name "type") (event-type event))
        ((string= name "target") (event-target event))
        ((string= name "currentTarget") (event-current-target event))
        ((string= name "defaultPrevented") (event-canceled event))
        (t (lisp-value (event-field event name nil)))))

(defun js-argument (value)
  "The JavaScript value of the Lisp VALUE: a string as a JavaScript string,
a node as its object; others as they are."
  (cond ((stringp value) (js-string value))
        ((node-p value) (wrap value))
        (t value)))

(defun dom-call (window target method &rest arguments)
  "Call the method METHOD (a string: \"focus\", \"showModal\",
\"scrollIntoView\"...) of the DOM interface of TARGET (a node of the
document of WINDOW) as a script would, also when the scripts of the page do
not run.  ARGUMENTS are Lisp values (JS-ARGUMENT).  Its value as Lisp."
  (with-window (window)
    (lisp-value (js-entry (apply #'invoke-method (wrap-target target) method
                                 (mapcar #'js-argument arguments))))))

(defun dom-property (window target name)
  "The property NAME (a string: \"value\", \"checked\", \"selectedIndex\"...)
of the DOM interface of TARGET, as Lisp (LISP-VALUE)."
  (with-window (window)
    (lisp-value (js-entry (property (wrap-target target) name)))))

(defun set-dom-property (window target name value)
  "Set the property NAME of the DOM interface of TARGET to the Lisp VALUE
(JS-ARGUMENT; NIL is false), as a script would."
  (with-window (window)
    (js-entry (setf (property (wrap-target target) name) (js-argument value))))
  value)

(defun event-stop-propagation (event)
  "No listener of the following targets of EVENT is called, nor any other of this one."
  (setf (event-stop event) t (event-stop-now event) t))

(defvar *activation-hooks* nil
  "Set by interaction.lisp: a list (activation-target-p pre-activate activate cancel).")

(defun dispatch-event (target event)
  "Dispatch EVENT at TARGET (data).  True unless it was canceled."
  (let ((path (list target))
        (activation nil) (pre-state nil)
        (click (and (eq (event-type event) (load-time-value (intern-name "click")))
                    *activation-hooks*
                    (member (event-iface event) '("MouseEvent" "PointerEvent") :test #'string=))))
    (setf (event-target event) target
          (event-dispatching event) t)
    (do ((p (event-parent target event) (event-parent p event)))
        ((null p))
      (push p path))
    (setf path (nreverse path))
    (setf (event-path event) path)
    (when click
      (dolist (p (if (event-bubbles event) path (list target)))
        (when (and (element-p p) (funcall (first *activation-hooks*) p))
          (setf activation p)
          (return)))
      (when activation
        (setf pre-state (funcall (second *activation-hooks*) activation))))
    ;; capture
    (when (rest path)
      (dolist (p (reverse (rest path)))
        (when (event-stop event) (return))
        (invoke-listeners p event :capture (host-of-target-p p target))))
    (unless (event-stop event)
      (invoke-listeners target event :target))
    ;; a host of the target's shadow tree is a target too: its listeners
    ;; run also when the event does not bubble
    (dolist (p (rest path))
      (when (event-stop event) (return))
      (cond ((host-of-target-p p target) (invoke-listeners p event :bubble t))
            ((event-bubbles event) (invoke-listeners p event :bubble))))
    (setf (event-phase event) 0
          (event-current-target event) nil
          (event-dispatching event) nil
          (event-stop event) nil
          (event-stop-now event) nil)
    (when activation
      (if (event-canceled event)
          (funcall (fourth *activation-hooks*) activation pre-state)
          (funcall (third *activation-hooks*) activation event)))
    (not (event-canceled event))))

(defun fire-event (target type &key (iface "Event") bubbles cancelable composed fields
                                   legacy-target)
  "Make a trusted event and dispatch it at TARGET (data).  True unless canceled."
  (dispatch-event target (make-js-event iface type :bubbles bubbles :cancelable cancelable
                                                    :composed composed :fields fields
                                                    :legacy-target legacy-target)))

(defun syntax-error-line (value)
  "The line of a SyntaxError VALUE, whose message ends with \"(line N)\", or NIL."
  (catching-js-exceptions
      ((and (js-object-p value)
            (let ((message (property value "message")))
              (and (stringp message)
                   (let* ((m (lisp-string message))
                          (at (search "(line " m :from-end t)))
                     (and at (string-suffix-p ")" m)
                          (parse-integer m :start (+ at 6) :end (1- (length m))
                                           :junk-allowed t)))))))
    (lambda (e) (declare (ignore e)) nil)))

(defun exception-position (value)
  "Three values: the line and column (1-based) where the exception VALUE was
thrown, as far as the engine tells it, or 0 and 0, and the name (URL) of its
script or \"\".  For a SyntaxError of a script, the line of the error (and
column 0)."
  (let ((line (syntax-error-line value)))
    (if line
        (values line 0 "")
        (multiple-value-bind (line column name) (clairn/js:exception-location value)
          (if line (values line column (or name "")) (values 0 0 ""))))))

(defun fire-error-event (window value text &optional (line 0) (column 0) (filename ""))
  (dispatch-event window
                  (make-js-event "ErrorEvent" "error" :cancelable t
                                 :fields (list "message" (js-string text)
                                               "filename" (js-string filename)
                                               "lineno" line "colno" column
                                               "error" value))))
