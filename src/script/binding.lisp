;;;; The machinery of the bindings: conversions between JavaScript values
;;;; and Lisp ones, interfaces (DEFINTERFACE), wrappers, and entering
;;;; JavaScript from Lisp.

(defpackage :clairn/script/binding
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*console-to-stderr* #:*window* #:wdata #:window
                #:window-classes #:window-closed #:window-console-hook #:window-data
                #:window-deadline #:window-depth #:window-document #:window-errors #:window-helpers
                #:window-js #:window-loop #:window-p #:window-realm #:window-tag-classes)
  (:import-from :clairn/dom #:cdata-section-p #:comment #:doctype #:document #:document-fragment
                #:document-p #:element #:element-local-name #:element-namespace #:element-p
                #:make-document-fragment #:node #:node-js #:node-p #:node-plist
                #:processing-instruction #:text)
  (:import-from :clairn/js #:call-function #:callable-p #:catching-js-exceptions #:construct
                #:define-accessor #:define-host-class #:define-method #:define-property
                #:delete-property #:host-class-constructor #:host-class-prototype #:host-instance-p #:host-object-data
                #:host-object-p
                #:interrupt-hook #:invoke-method #:js-array-to-vector #:js-condition
                #:js-condition-message #:js-condition-stack #:js-condition-value #:js-number
                #:js-object-p #:js-string #:lisp-string #:make-host-object #:make-js-array
                #:make-js-object #:property #:realm-hook #:step-budget #:throw-js-error
                #:throw-js-value #:value-to-boolean #:value-to-number #:with-realm)
  (:import-from :clairn/js/builtins-intl)
  (:import-from :clairn/js/realm)
  (:import-from :clairn/js/types)
  (:import-from :clairn/loop)
  (:import-from :clairn/platform)
  (:import-from :clairn/stages)
  ;; The variables that the methods DEFINTERFACE makes bind (%THIS, %ARGS)
  ;; and the marker of the rest of the arguments in its parameter lists.
  (:export #:%args #:%this #:&args #:check-brand)
  (:export #:*accessing-window* #:*agent-windows* #:*calling-window* #:*element-interface-function* #:*entry-window*
           #:*iface-types* #:*ifaces* #:*method-window* #:*reported-exceptions* #:*script-entries*
           #:add-member #:arg #:arm-watchdog #:call-helper #:call-reporting #:console-output
           #:definterface #:describe-exception #:dict-bool #:dict-get #:dom-throw #:iface
           #:iface-get #:iface-members #:illegal-invocation #:install-interfaces #:instance-for
           #:int #:javascript-running-p #:jbool #:jnum #:js-entry #:js-list #:js-object
           #:js-type-error #:jstr #:lstr #:make-target #:make-wrapper #:microtask-checkpoint
           #:nan-p #:new-promise #:nullish #:num #:parse-params #:report-exception
           #:report-js-condition #:resolved-promise #:str #:target #:target-js #:target-listeners
           #:target-p #:target-plist #:this-data #:unwrap #:unwrap-node #:wclass #:with-window
           #:wrap #:wrap-target)
  ;; Forward declarations: this file uses these first; their definitions are in
  ;; events.lisp, node.lisp, collections.lisp, context.lisp, worker.lisp (which import them from here).
  (:export #:attr-ref #:define-document-location #:document-realm-window #:exception-position
           #:exception-text
           #:fire-error-event #:frame-tree-windows #:node-window #:proxy-window #:watch-document
           #:worker-error-to-parent))
(in-package :clairn/script/binding)

;;; ---- conversions

(declaim (inline nullish jstr this-data arg))

(defun nullish (v) (or (eq v :undefined) (eq v :null)))

(defun jstr (s)
  "The JavaScript string of the Lisp string S; null for NIL."
  (if s (js-string s) :null))

(defun str (v) (lisp-string v))
(defun str? (v) (if (nullish v) nil (lisp-string v)))
(defun lstr (v) (if (eq v :null) "" (lisp-string v)))

(defun num (v)
  "ToNumber of V as a double-float (NaN stays NaN)."
  (let ((n (value-to-number v)))
    (if (integerp n) (coerce n 'double-float) n)))

(defun nan-p (n) (and (floatp n) (/= n n)))

(defun int (v &optional (default 0))
  "V converted to an integer the way WebIDL long does (NaN and infinities: DEFAULT)."
  (let ((n (if (integerp v) v (value-to-number v))))
    (cond ((integerp n) n)
          ((nan-p n) default)
          ((> n 2147483647d0) (if (> n 1d300) default 2147483647))
          ((< n -2147483648d0) (if (< n -1d300) default -2147483648))
          (t (values (truncate n))))))

(defun jnum (x)
  (cond ((null x) :null)
        ((integerp x) (js-number x))
        ((rationalp x) (js-number (coerce x 'double-float)))
        (t (js-number x))))

(defun jbool (x) (if x t nil))

(defun arg (args i)
  (declare (simple-vector args) (fixnum i))
  (if (< i (length args)) (svref args i) :undefined))

(defun this-data (this)
  "The Lisp object behind the this value: the data of a host object; the
window for the global object (and for undefined)."
  (cond ((host-object-p this) (host-object-data this))
        ((or (not (js-object-p this)) (eq this (window-js *window*))) *window*)
        (t (other-window this))))

(defun other-window (global)
  "The window whose global object is GLOBAL (a frame of the current window,
or its parent); else the current window."
  (let* ((window *window*)
         (parent (gethash :parent-window (window-data window))))
    (cond ((and parent (eq global (window-js parent))) parent)
          ((find global (gethash :frames (window-data window)) :key #'window-js))
          ;; the WindowProxy of a browsing context (context.lisp), or the
          ;; window (a frame) that opened this one
          ((proxy-window global))
          ((let ((opener (gethash :opener (window-data window))))
             (and opener (eq global (window-js opener)) opener)))
          ;; a frame further away in the tree (frames[0] of a frame)
          ((find global (frame-tree-windows window) :key #'window-js))
          (t window))))

(defun js-type-error (control &rest args)
  (apply #'throw-js-error :type-error control args))

(defun illegal-invocation () (js-type-error "Illegal invocation"))

(defun dict-get (object name &optional (default :undefined))
  "The member NAME of the dictionary OBJECT (any value), or DEFAULT."
  (if (js-object-p object)
      (let ((v (property object name)))
        (if (eq v :undefined) default v))
      default))

(defun dict-bool (object name &optional default)
  (let ((v (dict-get object name)))
    (if (eq v :undefined) default (value-to-boolean v))))

(defun js-list (list) (make-js-array list))

(defun js-object (&rest plist)
  "A new ordinary object with the properties of PLIST (name value ...)."
  (let ((o (make-js-object)))
    (loop for (name value) on plist by #'cddr
          do (setf (property o name) value))
    o))

;;; ---- interfaces

(defstruct iface
  name parent type (members '()) constructor
  get set has delete own-keys override get-prototype-of set-prototype-of prevent-extensions
  (global t) (length 0))

(defvar *ifaces* (make-hash-table :test 'equal))
(defvar *iface-types* (make-hash-table :test 'equal)
  "Interface name -> the Lisp type of its data; known while compiling.")
(defvar *iface-order* '() "Names of the interfaces, newest first.")

(defun ensure-iface (name &rest options &key parent &allow-other-keys)
  (let ((iface (gethash name *ifaces*)))
    (unless iface
      (setf iface (make-iface :name name))
      (setf (gethash name *ifaces*) iface)
      (push name *iface-order*))
    (when parent
      (assert (gethash parent *ifaces*) () "The interface ~A is not defined" parent))
    (loop for (key value) on options by #'cddr
          do (when value
               (ecase key
                 (:parent (setf (iface-parent iface) value))
                 (:type (setf (iface-type iface) value))
                 (:constructor (setf (iface-constructor iface) value))
                 (:get (setf (iface-get iface) value))
                 (:set (setf (iface-set iface) value))
                 (:has (setf (iface-has iface) value))
                 (:delete (setf (iface-delete iface) value))
                 (:own-keys (setf (iface-own-keys iface) value))
                 (:override (setf (iface-override iface) value))
                 (:get-prototype-of (setf (iface-get-prototype-of iface) value))
                 (:set-prototype-of (setf (iface-set-prototype-of iface) value))
                 (:prevent-extensions (setf (iface-prevent-extensions iface) value))
                 (:length (setf (iface-length iface) value))
                 (:hidden (setf (iface-global iface) nil)))))
    iface))

(defun add-member (iface-name kind name &rest values)
  "Add (or replace) a member.  KIND: :getter :setter :method :static :const :static-get."
  (let* ((iface (gethash iface-name *ifaces*))
         (group (if (member kind '(:getter :setter)) :prop kind))
         (m (find-if (lambda (m) (and (eq (first m) group) (string= (second m) name)))
                     (iface-members iface))))
    (unless m
      (setf m (list group name nil nil))
      (setf (iface-members iface) (nconc (iface-members iface) (list m))))
    (ecase kind
      (:getter (setf (third m) (first values)))
      (:setter (setf (fourth m) (first values)))
      ((:method :static) (setf (third m) (first values) (fourth m) (second values)))
      ((:const :static-get) (setf (third m) (first values))))
    name))

(defun convert-arg-form (type form)
  (ecase type
    ((:any nil) form)
    (:str `(str ,form))
    (:str? `(str? ,form))
    (:lstr `(lstr ,form))
    (:int `(int ,form))
    (:num `(num ,form))
    (:bool `(value-to-boolean ,form))
    (:node `(unwrap-node ,form))
    (:node! `(unwrap-node! ,form))
    (:range-node `(range-boundary-node ,form))
    (:fn `(let ((f ,form)) (if (callable-p f) f nil)))))

(defun convert-ret-form (type form)
  (ecase type
    (:any form)
    (:str `(jstr ,form))
    (:node `(wrap ,form))
    (:bool `(jbool ,form))
    (:num `(jnum ,form))
    (:void `(progn ,form :undefined))))

(defun parse-params (params args-var)
  "Bindings for PARAMS taken from the vector ARGS-VAR; second value: the
number of required arguments."
  (let ((bindings '()) (required 0) (optional nil) (i 0))
    (loop while params
          do (let ((p (pop params)))
               (cond ((eq p '&optional) (setf optional t))
                     ((eq p '&rest)
                      (push `(,(pop params) (coerce (subseq ,args-var (min ,i (length ,args-var))) 'list))
                            bindings))
                     ((eq p '&args) (push `(,(pop params) ,args-var) bindings))
                     (t
                      (let ((var (if (consp p) (first p) p))
                            (type (if (consp p) (second p) :any)))
                        (push `(,var ,(convert-arg-form type `(arg ,args-var ,i))) bindings)
                        (unless optional (incf required))
                        (incf i))))))
    (values (nreverse bindings) required)))

(defvar *calling-window* nil
  "The window whose script called a member of another window (a frame, its parent).")

(defvar *accessing-window* nil
  "The window whose script went into the realm of another window through a
function of it that is not built in, as the trap of a WindowProxy that the
other made (one WindowProxy for each frame, whichever realm made it): the
window that accesses the WindowProxy, of which its checks of the origin
ask.  NIL in the realm that the script runs in.")

(defvar *entry-window* nil
  "While an event listener runs: the window of the realm of the listener
(HTML: the entry settings object; a listener of the parent on an event of
its frame resolves the URLs of location.href in the parent).  NIL in a
script that the document runs.")

(defun in-window-form (this-var type form)
  "FORM, run inside the window THIS-VAR when the interface is that of windows
and the call came from another window (a frame and its parent)."
  (if (eq type 'window)
      `(if (eq ,this-var *window*)
           ,form
           (let ((*calling-window* *window*))
             (with-window (,this-var) ,form)))
      form))

(defun check-brand (this data iface)
  "Throw unless THIS, whose data is DATA (THIS-DATA), is an instance of the
interface IFACE of the window DATA."
  (unless (and (window-p data) (host-instance-p this (wclass iface data)))
    (illegal-invocation)))

(defun this-binding (this-var type &optional brand)
  `(,this-var (let ((d (this-data %this)))
                ,@(and brand `((check-brand %this d ,brand)))
                ,@(and type (not (eq type t))
                       `((unless (typep d ',type) (illegal-invocation))))
                d)))

(defun expand-member (iface type member &optional brand)
  (destructuring-bind (kind name &rest rest) member
    (ecase kind
      (:get
       (destructuring-bind (ret (this) &body body) rest
         `(add-member ,iface :getter ,name
                      (lambda (%this)
                        (let (,(this-binding this type brand))
                          (declare (ignorable ,this))
                          ,(in-window-form this type
                                           (convert-ret-form ret `(progn ,@body))))))))
      (:set
       (destructuring-bind ((this value) &body body) rest
         (let ((var (if (consp value) (first value) value))
               (vtype (if (consp value) (second value) :any)))
           `(add-member ,iface :setter ,name
                        (lambda (%this %value)
                          (let* (,(this-binding this type brand)
                                 (,var ,(convert-arg-form vtype '%value)))
                            (declare (ignorable ,this ,var))
                            ,(in-window-form this type `(progn ,@body))
                            :undefined))))))
      (:method
       (destructuring-bind (ret (this &rest params) &body body) rest
         (multiple-value-bind (bindings required) (parse-params params '%args)
           `(add-member ,iface :method ,name
                        (lambda (%this %args)
                          (declare (ignorable %this %args) (simple-vector %args))
                          ,@(and (plusp required)
                                 `((when (< (length %args) ,required)
                                     (js-type-error "~A: ~D argument~:P required, but only ~D present"
                                                 ,name ,required (length %args)))))
                          (let* (,(this-binding this type brand) ,@bindings)
                            (declare (ignorable ,this ,@(mapcar #'first bindings)))
                            ,(in-window-form this type
                                             (convert-ret-form ret `(progn ,@body)))))
                        ,required))))
      (:static
       (destructuring-bind (ret (&rest params) &body body) rest
         (multiple-value-bind (bindings required) (parse-params params '%args)
           `(add-member ,iface :static ,name
                        (lambda (%this %args)
                          (declare (ignorable %this %args) (simple-vector %args))
                          (let* (,@bindings)
                            (declare (ignorable ,@(mapcar #'first bindings)))
                            ,(convert-ret-form ret `(progn ,@body))))
                        ,required))))
      (:const
       `(add-member ,iface :const ,name ,(first rest))))))

(defmacro definterface (name (&rest options &key type brand &allow-other-keys) &body members)
  "Define (or extend) the interface NAME.  OPTIONS: :parent NAME, :type
LISP-TYPE (of the data of its instances; checked on each call),
:constructor (lambda (new-target args)), the hooks :get :set :has :delete
:own-keys :override :get-prototype-of :set-prototype-of and :prevent-extensions of
DEFINE-HOST-CLASS, :length N (of the constructor), :hidden T (no global), :brand T (with :type window: a
member called on anything but an instance throws, as on the global object,
whose data is also the window: the members of Location).
MEMBERS:
  (:get NAME RET (THIS) BODY...)        RET: :any :str :node :bool :num :void
  (:set NAME (THIS (VALUE TYPE)) BODY...)
  (:method NAME RET (THIS PARAM...) BODY...)
       PARAM: VAR, (VAR TYPE), &optional, &rest VAR (a list), &args VAR (the vector)
       TYPE: :any :str :str? :lstr :int :num :bool :node :node! :fn
  (:static NAME RET (PARAM...) BODY...)
  (:const NAME VALUE)"
  (let ((type (or type (gethash name *iface-types*))))
    `(progn
       ,@(and type `((eval-when (:compile-toplevel :load-toplevel :execute)
                       (setf (gethash ,name *iface-types*) ',type))))
       (ensure-iface ,name ,@(loop for (k v) on options by #'cddr
                                   unless (eq k :brand)
                                     append (list k (if (eq k :type) `',v v))))
       ,@(mapcar (lambda (m) (expand-member name type m (and brand name))) members)
       ,name)))

(defvar *method-window* nil
  "The window whose interface member is running: the realm of the
DOMExceptions it throws (a frame's Range called by its parent throws the
frame's DOMException).")

(defun in-realm-of (window function &optional (arity 2))
  "FUNCTION (a member of an interface of ARITY arguments, NIL: none), run
with *METHOD-WINDOW* WINDOW."
  (cond ((null function) nil)
        ((= arity 1)
         (lambda (this)
           (let ((*method-window* window)) (funcall function this))))
        (t
         (lambda (this x)
           (let ((*method-window* window)) (funcall function this x))))))

(defun install-interfaces (window)
  "Make the host classes of all the interfaces in WINDOW's realm."
  (let ((realm (window-realm window))
        (global (window-js window))
        (classes (window-classes window)))
    (dolist (name (reverse *iface-order*))
      (let* ((iface (gethash name *ifaces*))
             (class (define-host-class realm name
                      :parent (and (iface-parent iface) (gethash (iface-parent iface) classes))
                      :constructor (iface-constructor iface)
                      :get (iface-get iface) :set (iface-set iface)
                      :has (iface-has iface) :delete (iface-delete iface)
                      :own-keys (iface-own-keys iface) :override (iface-override iface)
                      :get-prototype-of (iface-get-prototype-of iface)
                      :set-prototype-of (iface-set-prototype-of iface)
                      :prevent-extensions (iface-prevent-extensions iface)
                      :length (iface-length iface)))
             (proto (host-class-prototype class))
             (ctor (host-class-constructor class)))
        (setf (gethash name classes) class)
        (when (iface-global iface)
          (define-property global name ctor))
        (dolist (m (iface-members iface))
          (destructuring-bind (kind mname a b) m
            (ecase kind
              (:prop (define-accessor proto mname (in-realm-of window a 1) (in-realm-of window b)))
              (:method (define-method proto mname b (in-realm-of window a)))
              (:static (define-method ctor mname b (in-realm-of window a)))
              (:static-get (define-accessor ctor mname a))
              (:const
               (define-property ctor mname a :writable nil :enumerable t :configurable nil)
               (define-property proto mname a :writable nil :enumerable t :configurable nil)))))))))

(defun wclass (name &optional (window *window*))
  (or (gethash name (window-classes window))
      (error "No interface ~A" name)))

(defun instance-for (new-target class-name data)
  "A host object of the class CLASS-NAME for a constructor called with
NEW-TARGET (a subclass gets its own prototype)."
  (let ((class (wclass class-name))
        (proto (if (js-object-p new-target) (property new-target "prototype") nil)))
    (make-host-object class data
                      (if (js-object-p proto) proto (host-class-prototype class)))))

;;; ---- event targets that are not nodes

(defstruct target
  (js nil)                   ; the wrapper
  (listeners '())
  (kind nil)
  (plist '()))

(defun make-wrapper (class-name data)
  "A wrapper of DATA (a TARGET, whose JS slot it fills, or anything else)."
  (let ((o (make-host-object (wclass class-name) data)))
    (when (target-p data) (setf (target-js data) o))
    o))

;;; ---- wrappers of nodes

(defvar *element-interface-function* nil
  "A function (element) -> the name of the interface of ELEMENT; set by html.lisp.")

(defun node-interface-name (node)
  (etypecase node
    (element (if *element-interface-function*
                 (funcall *element-interface-function* node)
                 "Element"))
    (text (if (cdata-section-p node) "CDATASection" "Text"))
    (comment "Comment")
    (document (if (getf (node-plist node) :xml) "XMLDocument" "HTMLDocument"))
    (doctype "DocumentType")
    (document-fragment (if (getf (node-plist node) :shadow-mode) "ShadowRoot" "DocumentFragment"))
    (processing-instruction "ProcessingInstruction")))

(defun make-node-wrapper (node)
  ;; (in the realm of the window of NODE's document: a frame's node read
  ;; first by its parent has the frame's prototypes; a node adopted before
  ;; it had an object, that of the document it was made in)
  (let* ((window (let ((creation (getf (node-plist node) :creation-document)))
                   (if creation (document-realm-window creation) (node-window node))))
         (class (if (element-p node)
                    (let ((name (element-local-name node)))
                      (if (and (eq (element-namespace node) :html)
                               (not (getf (node-plist node) :custom)))
                          (or (gethash name (window-tag-classes window))
                              (setf (gethash name (window-tag-classes window))
                                    (wclass (node-interface-name node) window)))
                          (wclass (node-interface-name node) window)))
                    (wclass (node-interface-name node) window)))
         (custom (and (element-p node) (getf (node-plist node) :custom-prototype)))
         (o (if custom
                (make-host-object class node custom)
                (make-host-object class node))))
    (when (document-p node)
      (watch-document window node)
      (define-document-location o window))
    (setf (node-js node) o)))

(defun define-document-location (o window)
  "Give the document object O its location: [LegacyUnforgeable], an own
accessor of every document that cannot be configured, with the getter and
setter of all the documents of WINDOW's realm (moved off Document.prototype
the first time)."
  (let ((object (property (window-js window) "Object")))
    (invoke-method object "defineProperty" o "location"
                   (or (wdata :document-location window)
                       (setf (wdata :document-location window)
                             (let* ((prototype (host-class-prototype (wclass "Document" window)))
                                    (descriptor (invoke-method object "getOwnPropertyDescriptor"
                                                               prototype "location")))
                               (delete-property prototype "location")
                               (setf (property descriptor "configurable") nil)
                               descriptor))))))

(declaim (inline wrap))
(defun wrap (node)
  "The JavaScript object of NODE (made on first use); null for NIL."
  (cond ((null node) :null)
        ((node-js node))
        (t (make-node-wrapper node))))

(defun unwrap-node (value)
  "The node behind the JavaScript VALUE, or NIL."
  (and (host-object-p value)
       (let ((d (host-object-data value)))
         (and (node-p d) d))))

(defun unwrap-node! (value)
  (or (unwrap-node value)
      (js-type-error "The argument is not a Node")))

(defun range-boundary-node (value)
  "The node that VALUE is as a boundary point of a range.  An Attr is not
a node here: it is stood for by an empty, parentless fragment whose
JavaScript object is the Attr (its length is 0 and it has no parent, as
the DOM Standard says of attributes)."
  (or (unwrap-node value)
      (let ((data (and (host-object-p value) (host-object-data value))))
        (if (and data (typep data 'attr-ref))
            (let ((table (or (gethash :attr-proxies (window-data *window*))
                             (setf (gethash :attr-proxies (window-data *window*))
                                   (make-hash-table :test 'eq)))))
              (or (gethash data table)
                  (let ((proxy (make-document-fragment (window-document *window*))))
                    (setf (node-js proxy) value)
                    (setf (gethash data table) proxy))))
            (js-type-error "The argument is not a Node")))))

(defun unwrap (value)
  "The Lisp object behind VALUE: the data of a host object, the window for
the global object, else NIL."
  (cond ((host-object-p value) (host-object-data value))
        ((and *window* (eq value (window-js *window*))) *window*)
        (t nil)))

(defun wrap-target (data)
  "The JavaScript object of the event target DATA."
  (cond ((null data) :null)
        ((node-p data) (wrap data))
        ((window-p data) (window-js data))
        ((target-p data) (or (target-js data) :null))
        ;; (an object of JavaScript that a DOM method gave: DOM-PROPERTY
        ;; reads it, as the rect of getBoundingClientRect)
        ((clairn/js/types::js-object-p data) data)
        (t :null)))

;;; ---- DOMException

(defun dom-throw (name control &rest args)
  "Throw a DOMException named NAME."
  (let ((ctor (property (window-js (or *method-window* *window*)) "DOMException")))
    (throw-js-value (construct ctor (js-string (apply #'format nil control args))
                               (js-string name)))))

;;; ---- helpers of the prelude

(defun helper (name)
  "The JavaScript helper NAME of the prelude."
  (property (window-helpers *window*) name))

(defun call-helper (name &rest args)
  (apply #'call-function (helper name) :undefined args))

(defun new-promise ()
  "Three values: a new promise, its resolve function and its reject function."
  (let ((v (js-array-to-vector (call-helper "newPromise"))))
    (values (svref v 0) (svref v 1) (svref v 2))))

(defun resolved-promise (&optional (value :undefined))
  (invoke-method (property (window-js *window*) "Promise") "resolve" value))

;;; ---- entering JavaScript

(defvar *default-locale* "ja-JP"
  "The locale of the user: the default of Intl and of toLocaleString.")

(defvar *script-time-limit-ms* 10000
  "A script that runs longer than this in one go is stopped.")

(defvar *runaway-time-limit-ms* 1000
  "The limit for the scripts of a window one of whose scripts was stopped already.")

(defvar *debug-internal-errors* nil
  "When true, a Lisp error inside a binding is described on *ERROR-OUTPUT*.")

(defun lisp-error-to-js (condition)
  (unless (typep condition 'js-condition)
    (when *debug-internal-errors*
      (format *error-output* "~&; internal error: ~A~%" condition)
      #+sbcl (sb-debug:print-backtrace :count 25 :stream *error-output*))
    (throw-js-error :error "Internal error: ~A" condition)))

(defun console-output (level text)
  (let* ((window *window*)
         (hook (and window (window-console-hook window))))
    (cond (hook (funcall hook level text))
          (*console-to-stderr*
           (format *error-output* "~&[~(~A~)] ~A~%" level (lisp-string text))))))

(defun watchdog ()
  ;; the engine has put the budget back to its maximum: look again soon
  (setf (step-budget) 200000)
  (let ((window *window*))
    (when (and window (window-deadline window)
               (> (clairn/platform:current-time-ms) (window-deadline window)))
      ;; give the handlers of the script a little time, then stop it again
      (setf (window-deadline window) (+ (clairn/platform:current-time-ms) 300))
      (incf (gethash :terminations (window-data window) 0))
      (throw-js-error :error "Script terminated: it ran too long"))))

(defun call-with-window (window function)
  (if (eq window *window*)
      (funcall function)
      (let ((*window* window)
            (clairn/loop:*loop* (window-loop window))
            (clairn/js:*console-output* #'console-output)
            ;; what navigator.language says (the prelude): the default locale of Intl
            (clairn/js/builtins-intl::*intl-default-locale* *default-locale*))
        (flet ((run ()
                 (with-realm ((window-realm window))
                   (handler-bind ((error #'lisp-error-to-js))
                     (funcall function)))))
          (if clairn/js/realm::*in-javascript*
              ;; called from the script of another window (a frame and its
              ;; parent): an exception goes on to the caller
              (handler-case (run)
                (js-condition (c) (throw-js-value (js-condition-value c))))
              (run))))))

(defmacro with-window ((window) &body body)
  "Evaluate BODY with WINDOW current: its realm, its loop.  JavaScript can
be called inside (see JS-ENTRY)."
  `(call-with-window ,window (lambda () ,@body)))

(defvar *draining-frames* nil)

(defvar *agent-windows* (lambda (window) (declare (ignore window)) '())
  "A function: WINDOW -> windows of other pages whose scripts share its event
loop (its opener's: clairn/script/context sets it).  HTML: the windows of
an agent share one microtask queue; a promise of the opener that a task of
WINDOW resolves runs its reactions at that task's checkpoint.")

(defun queue-window (window)
  "The window whose realm holds the microtask queue of WINDOW: the top
window of its page (see MAKE-WINDOW)."
  (let ((w window))
    (loop while (and (wdata :parent-window w)
                     (realm-hook (window-realm w) :microtask-realm))
          do (setf w (wdata :parent-window w)))
    w))

(defun microtask-checkpoint (window)
  "Run the microtasks of the page of WINDOW (its windows share one queue),
then those that windows of the page whose realm keeps its own queue (a
removed frame) queued meanwhile."
  (let ((top (queue-window window)))
    (if (or (eq top window) (window-closed top))
        (%microtask-checkpoint window)
        (progn
          (with-window (top) (%microtask-checkpoint top))
          ;; (the cleanups that a frame sharing the queue asked for: its
          ;; IndexedDB transactions become inactive)
          (dolist (w (page-windows top))
            (when (and (not (eq w top)) (not (window-closed w))
                       (wdata :checkpoint-cleanups w))
              (with-window (w) (run-checkpoint-cleanups w)))))))
  (unless *draining-frames*
    (let ((*draining-frames* t))
      (loop repeat 1000
            for found = nil
            do (dolist (w (append (page-windows window)
                                  (mapcan #'page-windows (funcall *agent-windows* window))))
                 (when (and (not (window-closed w))
                            (clairn/js/types::realm-microtasks-head (window-realm w))
                            (not (wdata :in-checkpoint w)))
                   (setf found t)
                   (with-window (w) (%microtask-checkpoint w))))
            while found))))

(defun page-windows (window)
  "WINDOW's top window and all the frames under it."
  (let ((top window))
    (loop while (wdata :parent-window top)
          do (setf top (wdata :parent-window top)))
    (let ((result '()) (todo (list top)))
      (loop while todo
            do (let ((w (pop todo)))
                 (push w result)
                 (dolist (f (wdata :frames w)) (push f todo))))
      (nreverse result))))

(defun %microtask-checkpoint (window)
  (unless (wdata :in-checkpoint window)
    (setf (wdata :in-checkpoint window) t)
    ;; microtasks that keep queuing microtasks are stopped like a long script
    (setf (window-deadline window)
          (max (or (window-deadline window) 0)
               (+ (clairn/platform:current-time-ms) *runaway-time-limit-ms*)))
    (setf (step-budget) 200000
          (interrupt-hook) #'watchdog)
    (unwind-protect (progn (run-jobs-bounded window)
                           (run-checkpoint-cleanups window))
      (setf (wdata :in-checkpoint window) nil))))

(defun run-checkpoint-cleanups (window)
  "The functions that asked to run once the microtasks are done (HTML's
\"cleanup Indexed Database transactions\" of a microtask checkpoint)."
  (let ((functions (wdata :checkpoint-cleanups window)))
    (when functions
      (setf (wdata :checkpoint-cleanups window) nil)
      (dolist (f (reverse functions))
        (catching-js-exceptions ((call-function f :undefined))
          (lambda (e) (report-exception e)))))))

(defun run-jobs-bounded (window)
  "RUN-JOBS of the engine, but microtasks that queue microtasks without end
are dropped when the deadline of the window has passed.  (The step budget
of the engine counts loop iterations only, so it does not see them; this
uses the queue of the realm directly: see docs/js-engine-requests.md.)"
  (let ((realm (window-realm window))
        (count 0))
    (loop
      (let ((cell (clairn/js/types::realm-microtasks-head realm)))
        (when (null cell) (return count))
        (setf (clairn/js/types::realm-microtasks-head realm) (cdr cell))
        (when (null (cdr cell)) (setf (clairn/js/types::realm-microtasks-tail realm) nil))
        (incf count)
        (catching-js-exceptions ((funcall (the function (car cell))))
          (lambda (e) (report-exception e)))
        (when (and (zerop (mod count 1000))
                   (> (clairn/platform:current-time-ms) (window-deadline window)))
          (setf (clairn/js/types::realm-microtasks-head realm) nil
                (clairn/js/types::realm-microtasks-tail realm) nil)
          (incf (gethash :terminations (window-data window) 0))
          (console-output :error "Microtasks terminated: they kept queuing microtasks")
          (return count))))))

(defun arm-watchdog (window)
  "A script of WINDOW starts to run: it is stopped when it runs too long."
  (setf (window-deadline window)
        (+ (clairn/platform:current-time-ms)
           (if (gethash :terminations (window-data window))
               *runaway-time-limit-ms*
               *script-time-limit-ms*)))
  (setf (step-budget) 200000
        (interrupt-hook) #'watchdog))

(defvar *script-entries* 0
  "The scripts and callbacks running (JS-ENTRY), of any window: a frame's
callback that the script of the page calls (or the reverse) is not the end
of a script, and the shared microtask queue waits for the outer one.")

(defun javascript-running-p ()
  (plusp *script-entries*))

(defun call-js-entry (function)
  (clairn/stages:with-stage (:script)
    (let ((window *window*)
          (outer *script-entries*))
      (when (zerop (window-depth window)) (arm-watchdog window))
      (incf (window-depth window))
      (let ((result
              (let ((*script-entries* (1+ outer)))
                (unwind-protect
                     (catching-js-exceptions ((funcall function))
                       (lambda (e) (report-exception e) :undefined))
                  (decf (window-depth window))))))
        (when (and (zerop (window-depth window)) (zerop outer))
          (microtask-checkpoint window))
        result))))

(defmacro js-entry (&body body)
  "Run BODY, which calls JavaScript.  An exception it throws is reported
(not propagated) and the value is then undefined.  When this is the
outermost entry, the microtasks run afterwards."
  `(call-js-entry (lambda () ,@body)))

(defun call-reporting (function this &rest args)
  "Call the JavaScript FUNCTION; exceptions are reported."
  (js-entry (apply #'call-function function this args)))

(defun describe-exception (value)
  "A Lisp string describing the thrown VALUE, with its stack when it has one."
  (catching-js-exceptions
      ((let ((text (lisp-string value)))
         (when (js-object-p value)
           (let ((stack (property value "stack")))
             (when (and (stringp stack) (plusp (length stack)))
               (let ((stack (lisp-string stack)))
                 (setf text (if (search text stack)
                                stack
                                (concat text (string #\Newline) stack)))))))
         text))
    (lambda (e) (declare (ignore e)) "(an exception that cannot be described)")))

(defvar *reporting-exception* nil)

(defvar *reported-exceptions* 0
  "How many uncaught exceptions were reported (indexeddb.lisp: did a listener throw).")

(defun report-exception (value)
  "An uncaught exception: remember it, tell the console, fire `error` on the window."
  (multiple-value-bind (line column filename) (exception-position value) ; (before running more code)
    (report-exception-at value line column filename)))

(defun report-exception-at (value line column &optional (filename ""))
  (let ((window *window*)
        (text (describe-exception value)))
    (incf *reported-exceptions*)
    (push text (window-errors window))
    (console-output :error (concat "Uncaught " text))
    (unless *reporting-exception*
      (let ((*reporting-exception* t))
        ;; in a worker, an error that its global did not cancel goes on to
        ;; the Worker object of the page (worker.lisp)
        (when (and (fire-error-event window value (concat "Uncaught " (exception-text value))
                                      line column filename) (wdata :worker window))
          (worker-error-to-parent (wdata :worker window) value line column))))
    nil))

(defun report-js-condition (condition)
  (let ((window *window*)
        (text (if (plusp (length (js-condition-stack condition)))
                  (js-condition-stack condition)
                  (js-condition-message condition))))
    (push text (window-errors window))
    (console-output :error (concat "Uncaught " text))
    (when (wdata :worker window)
      (multiple-value-bind (line column) (exception-position (js-condition-value condition))
        (worker-error-to-parent (wdata :worker window) (js-condition-value condition)
                                line column)))
    nil))
